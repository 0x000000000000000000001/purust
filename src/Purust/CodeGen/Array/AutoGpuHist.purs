-- | Phase 9.6B: 3-tier shared-memory atomic histograms (`1c O(N) mutable Vec` ->
-- | `14c CPU thread-local merge` -> `Metal GPU var<workgroup> array<atomic<u32>, 256>`).
-- | Recognizes both:
-- |   1. Functional `foldl (\acc x -> fromMaybe acc (Array.modifyAt (bucket x) (_ + w) acc)) (Array.replicate nb 0) xs`
-- |   2. Imperative pure `ST.run do arr <- STArray.unsafeThaw (Array.replicate nb 0); ST.foreach xs \x -> void (STArray.modify (bucket x) (_ + w) arr); STArray.unsafeFreeze arr`
module Purust.CodeGen.Array.AutoGpuHist
  ( tryEmitFoldHistogram
  , tryEmitSTHistogram
  ) where

import Prelude

import Data.Array as Array
import Data.Array.NonEmpty (NonEmptyArray)
import Data.Array.NonEmpty as NonEmptyArray
import Data.Either (Either(..))
import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (Maybe(..), isJust, isNothing, maybe)
import Data.Set (Set)
import Data.Set as Set
import Data.String as String
import Data.Tuple (Tuple(..))
import PureScript.Backend.Optimizer.CoreFn (ConstructorType(..), ExprType(..), Ident(..), Literal(..), ModuleName(..), ProperName(..), Qualified(..))
import PureScript.Backend.Optimizer.Semantics (NeutralExpr(..))
import PureScript.Backend.Optimizer.Syntax (BackendAccessor(..), BackendOperator(..), BackendOperator2(..), BackendOperatorNum(..), BackendSyntax(..), Level, Pair(..))
import Purust.Cache.Bin as Bin
import Purust.CodeGen.Array.AutoGpu (collectFreeLocals, gpuMinLenForCost, gpuWorthTrying, lookupBinder, prepareCaptures, rustRawWgsl, verifyParamsStructLayout)
import Purust.CodeGen.Array.AutoGpuClosure (buildClosureModulesAndTypes, hasLargeConstIntMulAcross)
import Purust.CodeGen.Array.AutoPar (ParOpKind(..), analyzeParBody)
import Purust.CodeGen.Array.EmitFoldTypes (FoldCtx)
import Purust.CodeGen.Ir.Analysis (matchFusedOptCall)
import Purust.CodeGen.Ir.Core (enterClosureScope, extractPeekImplCall, inferTypeExpr, shadowReuseVars)
import Purust.CodeGen.TypeRepr (boxUnbox, directCallName, extractDirectAbsParams, freeVariables, localIdentOf, localVarName, stripCodegenWrappers, unwrapType)
import Purust.CodeGen.Types (EmitExprFn, FusedOptCall(..), LoopContext, ReuseContext)
import Purust.DataLayout (ValueEnums)
import Purwgsl.Kernel as Kernel

data StepWrap
  = WLet (Maybe Ident) Level NeutralExpr
  | WLetRec Level (NonEmptyArray (Tuple Ident NeutralExpr))

type HistPattern =
  { numBucketsExpr :: NeutralExpr
  , arrExpr :: NeutralExpr
  , elParam :: String
  , wraps :: Array StepWrap
  , bucketExpr :: NeutralExpr
  , weightExpr :: Maybe NeutralExpr -- Nothing means constant weight 1
  }

stripEff :: NeutralExpr -> NeutralExpr
stripEff expr = case stripCodegenWrappers expr of
  NeutralExpr (EffectDefer inner) -> stripEff inner
  NeutralExpr (UncurriedEffectAbs ps inner)
    | Array.all (\(Tuple mbId lvl) -> not (Set.member (localIdentOf mbId lvl) (freeVariables inner))) ps -> stripEff inner
  NeutralExpr (Abs ps inner)
    | Array.all (\(Tuple mbId lvl) -> not (Set.member (localIdentOf mbId lvl) (freeVariables inner))) (NonEmptyArray.toArray ps) -> stripEff inner
  e -> e

extractEffCb1 :: NeutralExpr -> Maybe (Tuple String NeutralExpr)
extractEffCb1 expr = case stripCodegenWrappers expr of
  NeutralExpr (Abs ps body) | [ Tuple mbId lvl ] <- NonEmptyArray.toArray ps ->
    Just (Tuple (localIdentOf mbId lvl) body)
  NeutralExpr (UncurriedAbs [ Tuple mbId lvl ] body) ->
    Just (Tuple (localIdentOf mbId lvl) body)
  NeutralExpr (UncurriedEffectAbs [ Tuple mbId lvl ] body) ->
    Just (Tuple (localIdentOf mbId lvl) body)
  _ -> Nothing

pruneWraps :: Array StepWrap -> NeutralExpr -> NeutralExpr
pruneWraps wraps leaf =
  let
    step w acc = case w of
      WLet mbId lvl val ->
        let nm = localIdentOf mbId lvl
        in if Set.member nm acc.used then
             { expr: NeutralExpr (Let mbId lvl val acc.expr)
             , used: Set.union (Set.delete nm acc.used) (freeVariables val)
             }
           else acc
      WLetRec lvl bs ->
        let names = map (\(Tuple (Ident n) _) -> localIdentOf (Just (Ident n)) lvl) (NonEmptyArray.toArray bs)
        in if Array.any (\nm -> Set.member nm acc.used) names then
             let bFree = Array.foldl (\s (Tuple _ bE) -> Set.union s (freeVariables bE)) Set.empty (NonEmptyArray.toArray bs)
                 used' = Array.foldl (\s nm -> Set.delete nm s) (Set.union acc.used bFree) names
             in { expr: NeutralExpr (LetRec lvl bs acc.expr), used: used' }
           else acc
  in (Array.foldr step { expr: leaf, used: freeVariables leaf } wraps).expr

isLitInt :: Int -> NeutralExpr -> Boolean
isLitInt target e = case stripCodegenWrappers e of
  NeutralExpr (Lit (LitInt n)) -> n == target
  _ -> false

sameSimple :: NeutralExpr -> NeutralExpr -> Boolean
sameSimple a b = case stripCodegenWrappers a, stripCodegenWrappers b of
  NeutralExpr (Lit (LitInt x)), NeutralExpr (Lit (LitInt y)) -> x == y
  NeutralExpr (Local _ _), NeutralExpr (Local _ _) -> localVarName a == localVarName b
  _, _ -> false

-- | Match `Array.replicate nb 0` (handles `replicateImpl`, `replicate`, `Data_Unfoldable_replicate`).
matchReplicateZero :: String -> NeutralExpr -> Maybe NeutralExpr
matchReplicateZero currentMod e = case stripCodegenWrappers e of
  NeutralExpr (UncurriedApp fn [ nb, v ])
    | directCallName currentMod fn == Just "Data_Array_replicateImpl", isLitInt 0 v -> Just nb
  NeutralExpr (App fn args) -> case directCallName currentMod fn, NonEmptyArray.toArray args of
    Just "Data_Array_replicateImpl", [ nb, v ] | isLitInt 0 v -> Just nb
    Just "Data_Array_replicate", [ nb, v ] | isLitInt 0 v -> Just nb
    Just "Data_Unfoldable_replicate", [ _, nb, v ] | isLitInt 0 v -> Just nb
    _, _ -> Nothing
  _ -> Nothing

-- | Match `c + w` or `w + c` where `c` matches `isOldVal`. Returns `Just Nothing` for `+ 1` or `Just (Just w)`.
matchAddToOld :: String -> (NeutralExpr -> Boolean) -> NeutralExpr -> Maybe (Maybe NeutralExpr)
matchAddToOld currentMod isOldVal expr = do
  Tuple a b <- case stripCodegenWrappers expr of
    NeutralExpr (PrimOp (Op2 (OpIntNum OpAdd) x y)) -> Just (Tuple x y)
    NeutralExpr (App f as)
      | directCallName currentMod f == Just "Data_Semiring_intAdd"
      , [ x, y ] <- NonEmptyArray.toArray as -> Just (Tuple x y)
    _ -> Nothing
  wExpr <-
    if isOldVal a then Just b
    else if isOldVal b then Just a
    else Nothing
  if isLitInt 1 wExpr then Just Nothing else Just (Just wExpr)

-- | Match an increment function `\c -> c + w` or `\c -> w + c`.
matchAddWeightFn :: String -> NeutralExpr -> Maybe (Maybe NeutralExpr)
matchAddWeightFn currentMod fn = do
  Tuple params body <- extractDirectAbsParams 1 fn
  cParam <- Array.index params 0
  wMb <- matchAddToOld currentMod (\e -> localVarName e == Just cParam) body
  case wMb of
    Just w | Set.member cParam (freeVariables w) -> Nothing
    other -> Just other

matchInlinedUpdateAt :: String -> String -> String -> NeutralExpr -> NeutralExpr -> Maybe { bucketExpr :: NeutralExpr, weightExpr :: Maybe NeutralExpr }
matchInlinedUpdateAt currentMod accParam optNm bE inner = case stripCodegenWrappers inner of
  NeutralExpr (Branch bs def) ->
    let arms = map (\(Pair _ rhs) -> rhs) (NonEmptyArray.toArray bs) <> [ def ]
    in Array.findMap (matchUpdateCall Nothing) arms
  _ -> Nothing
  where
  isOldField cNmMb e = case stripCodegenWrappers e of
    NeutralExpr (Accessor base (GetCtorField _ _ _ _ _ 0)) -> localVarName base == Just optNm
    _ -> case cNmMb of
      Just cNm -> localVarName e == Just cNm
      Nothing -> false

  matchUpdateCall cNmMb e = case stripCodegenWrappers e of
    NeutralExpr (Let mbId lvl val body) -> case stripCodegenWrappers val of
      NeutralExpr (Accessor base (GetCtorField _ _ _ _ _ 0))
        | localVarName base == Just optNm -> matchUpdateCall (Just (localIdentOf mbId lvl)) body
      _ -> Nothing
    NeutralExpr (UncurriedApp fn [ _, _, b2, newVal, a2 ])
      | directCallName currentMod fn == Just "Data_Array__updateAt"
      , localVarName a2 == Just accParam
      , sameSimple bE b2 -> do
          wMb <- matchAddToOld currentMod (isOldField cNmMb) newVal
          Just { bucketExpr: bE, weightExpr: wMb }
    NeutralExpr (App fn args)
      | directCallName currentMod fn == Just "Data_Array__updateAt"
      , [ _, _, b2, newVal, a2 ] <- NonEmptyArray.toArray args
      , localVarName a2 == Just accParam
      , sameSimple bE b2 -> do
          wMb <- matchAddToOld currentMod (isOldField cNmMb) newVal
          Just { bucketExpr: bE, weightExpr: wMb }
    _ -> Nothing

-- | Match PBO-inlined `Array.modifyAt`:
-- | `let opt = indexImpl Just Nothing acc b in case opt of Just v -> _updateAt Just Nothing b (v + w) acc; Nothing -> Nothing`
-- | OR direct `Data_Array_modifyAt b (\c -> c + w) acc`.
matchModifyAt :: String -> String -> NeutralExpr -> Maybe { bucketExpr :: NeutralExpr, weightExpr :: Maybe NeutralExpr }
matchModifyAt currentMod accParam expr = case stripCodegenWrappers expr of
  NeutralExpr (App fn args)
    | directCallName currentMod fn == Just "Data_Array_modifyAt"
    , [ bE, fE, aE ] <- NonEmptyArray.toArray args
    , localVarName aE == Just accParam -> do
        wMb <- matchAddWeightFn currentMod fE
        Just { bucketExpr: bE, weightExpr: wMb }
  NeutralExpr (App fn args)
    | directCallName currentMod fn == Just "Data_Array_modifyAtImpl"
    , [ _, _, bE, fE, aE ] <- NonEmptyArray.toArray args
    , localVarName aE == Just accParam -> do
        wMb <- matchAddWeightFn currentMod fE
        Just { bucketExpr: bE, weightExpr: wMb }
  NeutralExpr (Let mbId lvl val inner)
    | Just (OptArrayIndex aE bE) <- matchFusedOptCall currentMod val
    , localVarName aE == Just accParam ->
        let optNm = localIdentOf mbId lvl
        in matchInlinedUpdateAt currentMod accParam optNm bE inner
  _ -> Nothing

-- | Match `fromMaybe acc (Array.modifyAt ...)` (preserving outer `Let`/`LetRec` wrappers,
-- | handling both nested `Let` and ANF-flattened sequential `Let` forms from PBO).
matchFoldModifyBody :: String -> String -> NeutralExpr -> Maybe { bucketExpr :: NeutralExpr, weightExpr :: Maybe NeutralExpr, wraps :: Array StepWrap }
matchFoldModifyBody currentMod accParam = peel []
  where
  peel wraps e = case stripCodegenWrappers e of
    NeutralExpr (Let mbId lvl val inner) ->
      let nm = localIdentOf mbId lvl
      in case matchFusedOptCall currentMod val of
        -- ANF-flattened: `let opt = indexImpl acc b in let upd = case opt of { Just v -> _updateAt b (v+w) acc; Nothing -> Nothing } in case upd of { Nothing -> acc; Just a' -> a' }`
        Just (OptArrayIndex aE bE) | localVarName aE == Just accParam ->
          case stripCodegenWrappers inner of
            NeutralExpr (Let mbUpd updLvl updVal updCont)
              | Just m <- matchInlinedUpdateAt currentMod accParam nm bE updVal
              , isJustCaseReturning (localIdentOf mbUpd updLvl) accParam updCont ->
                  Just { bucketExpr: m.bucketExpr, weightExpr: m.weightExpr, wraps }
            _ -> Nothing
        _ -> case matchModifyAt currentMod accParam val of
          Just m | isJustCaseReturning nm accParam inner ->
            Just { bucketExpr: m.bucketExpr, weightExpr: m.weightExpr, wraps }
          _ | not (Set.member accParam (freeVariables val)) ->
            peel (Array.snoc wraps (WLet mbId lvl val)) inner
          _ -> Nothing
    NeutralExpr (LetRec lvl bs inner)
      | Array.all (\(Tuple _ bExpr) -> not (Set.member accParam (freeVariables bExpr))) (NonEmptyArray.toArray bs) ->
          peel (Array.snoc wraps (WLetRec lvl bs)) inner
    NeutralExpr (App fn args)
      | directCallName currentMod fn == Just "Data_Maybe_fromMaybe"
      , [ dflt, opt ] <- NonEmptyArray.toArray args
      , localVarName dflt == Just accParam ->
          map (\m -> { bucketExpr: m.bucketExpr, weightExpr: m.weightExpr, wraps }) (matchModifyAt currentMod accParam opt)
    _ -> Nothing

  isJustCaseReturning tmpNm dfltNm inner = case stripCodegenWrappers inner of
    NeutralExpr (Branch bs def) ->
      let arms = map (\(Pair _ rhs) -> rhs) (NonEmptyArray.toArray bs) <> [ def ]
      in Array.any (\r -> localVarName r == Just dfltNm) arms
           && Array.any (isJustUnwrap tmpNm) arms
    _ -> false

  isJustUnwrap nm e = case stripCodegenWrappers e of
    NeutralExpr (Accessor base (GetCtorField _ _ _ _ _ 0)) -> localVarName base == Just nm
    NeutralExpr (Let _ _ val body) -> case stripCodegenWrappers val of
      NeutralExpr (Accessor base (GetCtorField _ _ _ _ _ 0)) ->
        localVarName base == Just nm && isJust (localVarName body)
      _ -> false
    _ -> false

-- | Shared 3-tier histogram code emitter (`1c O(N) Vec<i32>` -> `14c par_histogram_i32_slice`
-- | -> `Metal GPU var<workgroup> array<atomic<u32>, 256>`).
emitHistogram3Tier
  :: { emitExpr :: EmitExprFn
     , renames :: Map String String
     , valueEnums :: ValueEnums
     , currentMod :: String
     , allZeroArity :: Set String
     , baseCtx :: ReuseContext
     , argLoop :: Maybe LoopContext
     , aritiesMap :: Map String ExprType
     , globalClassFields :: Map String (Array (Tuple String ExprType))
     , bound :: Map String ExprType
     , alive :: Set String
     , hist :: HistPattern
     }
  -> Maybe String
emitHistogram3Tier c =
  let
    { hist } = c
    bWrapped = pruneWraps hist.wraps hist.bucketExpr
    wWrapped = map (pruneWraps hist.wraps) hist.weightExpr
    bVars = freeVariables bWrapped
    wVars = maybe Set.empty freeVariables wWrapped
    elParam = hist.elParam
    loopBound = if elParam /= "_" then Map.insert elParam Int c.bound else c.bound
    outerFree = Set.delete elParam (Set.union bVars wVars)
    loopAlive = Set.delete elParam (Set.union c.alive outerFree)
    boxOuter targetTy curAlive expr =
      let raw = c.emitExpr c.renames c.valueEnums c.currentMod c.allZeroArity c.baseCtx c.argLoop c.aritiesMap c.globalClassFields c.bound curAlive false expr
      in boxUnbox c.renames c.valueEnums c.globalClassFields c.currentMod targetTy (inferTypeExpr c.currentMod c.aritiesMap c.globalClassFields c.bound expr) raw
    nbCode = boxOuter Int (Set.union c.alive (Set.union (freeVariables hist.arrExpr) outerFree)) hist.numBucketsExpr
    arrCode = boxOuter Any (Set.union c.alive outerFree) hist.arrExpr
    -- Emit body for 1c and 14c CPU
    cpuReuse = shadowReuseVars [ elParam ] c.baseCtx
    emitInLoop rCtx aSet e =
      let raw = c.emitExpr c.renames c.valueEnums c.currentMod c.allZeroArity rCtx Nothing c.aritiesMap c.globalClassFields loopBound aSet false e
      in boxUnbox c.renames c.valueEnums c.globalClassFields c.currentMod Int (inferTypeExpr c.currentMod c.aritiesMap c.globalClassFields loopBound e) raw
    bSeqCode = emitInLoop cpuReuse (Set.union loopAlive wVars) bWrapped
    wSeqCode = maybe "1i64" (emitInLoop cpuReuse loopAlive) wWrapped
    elBindSeq = if elParam == "_" then "" else "                let mut " <> elParam <> ": i64 = __hs_el;\n"
    seqArm =
      "        let mut __hs_out: std::vec::Vec<i32> = std::vec![0i32; __hs_nb];\n"
        <> "        match purust_core::IntItemsRef::from(&__hs_arr) {\n"
        <> "            purust_core::IntItemsRef::Ints32(__hs_sl) => {\n"
        <> "                for &__hs_el32 in __hs_sl.iter() {\n"
        <> "                    let __hs_el: i64 = __hs_el32 as i64;\n" <> elBindSeq
        <> "                    let __hs_b: i64 = " <> bSeqCode <> ";\n"
        <> "                    if __hs_b >= 0 && (__hs_b as usize) < __hs_nb {\n"
        <> "                        let __hs_w: i32 = (" <> wSeqCode <> ") as i32;\n"
        <> "                        __hs_out[__hs_b as usize] = __hs_out[__hs_b as usize].wrapping_add(__hs_w);\n"
        <> "                    }\n"
        <> "                }\n"
        <> "            }\n"
        <> "            purust_core::IntItemsRef::Ints(__hs_sl) => {\n"
        <> "                for &__hs_el in __hs_sl.iter() {\n" <> elBindSeq
        <> "                    let __hs_b: i64 = " <> bSeqCode <> ";\n"
        <> "                    if __hs_b >= 0 && (__hs_b as usize) < __hs_nb {\n"
        <> "                        let __hs_w: i32 = (" <> wSeqCode <> ") as i32;\n"
        <> "                        __hs_out[__hs_b as usize] = __hs_out[__hs_b as usize].wrapping_add(__hs_w);\n"
        <> "                    }\n"
        <> "                }\n"
        <> "            }\n"
        <> "            _ => {\n"
        <> "                for __hs_v in __hs_arr.array_iter() {\n"
        <> "                    let __hs_el: i64 = __hs_v.into_int();\n" <> elBindSeq
        <> "                    let __hs_b: i64 = " <> bSeqCode <> ";\n"
        <> "                    if __hs_b >= 0 && (__hs_b as usize) < __hs_nb {\n"
        <> "                        let __hs_w: i32 = (" <> wSeqCode <> ") as i32;\n"
        <> "                        __hs_out[__hs_b as usize] = __hs_out[__hs_b as usize].wrapping_add(__hs_w);\n"
        <> "                    }\n"
        <> "                }\n"
        <> "            }\n"
        <> "        }\n"
        <> "        crate::mk_int32_array(__hs_out)"
    -- Combined expression for purity & cost analysis (wraps shared ONCE!)
    tupleIntIntTy = ADT "Data.Tuple.Tuple" [ "Data", "Tuple", "Tuple" ] [ Int, Int ]
    combinedLeaf = case hist.weightExpr of
      Nothing -> hist.bucketExpr
      Just wE -> NeutralExpr (Typed tupleIntIntTy (NeutralExpr (CtorSaturated (Qualified (Just (ModuleName "Data.Tuple")) (Ident "Tuple")) ProductType (ProperName "Tuple") (Ident "Tuple") [ Tuple "value0" hist.bucketExpr, Tuple "value1" wE ])))
    combinedBody = pruneWraps hist.wraps combinedLeaf
    parPlanMb =
      if c.baseCtx.autoPar && isNothing c.baseCtx.activeArena && isNothing c.baseCtx.activeScopedEnv then
        analyzeParBody c.valueEnums c.currentMod c.baseCtx c.bound [ elParam ] ParMap combinedBody
      else Nothing
    cpu2Tier = case parPlanMb of
      Nothing -> seqArm
      Just plan ->
        let
          parReuse = enterClosureScope [ elParam ] c.baseCtx
          bParCode = emitInLoop parReuse (Set.union loopAlive (Set.union outerFree wVars)) bWrapped
          wParCode = maybe "1i64" (emitInLoop parReuse (Set.union loopAlive outerFree)) wWrapped
        in
          "        let __hs_par: std::option::Option<crate::UnknownType> = if __hs_nb <= 4096usize {\n"
            <> "            match purust_core::IntItemsRef::from(&__hs_arr) {\n"
            <> "                purust_core::IntItemsRef::Ints32(__hs_sl) if __hs_sl.len() >= " <> show plan.minLen <> "usize => {\n"
            <> "                    std::option::Option::Some(crate::mk_int32_array(purust_core::purust_par::par_histogram_i32_slice(__hs_sl, __hs_nb, " <> show plan.minChunk <> "usize, |__hs_el32| {\n"
            <> "                        let __hs_el: i64 = (*__hs_el32) as i64;\n" <> elBindSeq
            <> "                        (" <> bParCode <> ", (" <> wParCode <> ") as i32)\n"
            <> "                    })))\n"
            <> "                }\n"
            <> "                _ => std::option::Option::None,\n"
            <> "            }\n"
            <> "        } else { std::option::Option::None };\n"
            <> "        if let std::option::Option::Some(__hs_pv) = __hs_par { __hs_pv } else {\n"
            <> seqArm <> "\n        }"
    gpuPlanMb = do
      plan <- parPlanMb
      backendMod <- c.baseCtx.gpuCtx
      if not (gpuWorthTrying plan) then Nothing
      else if hasLargeConstIntMulAcross c.currentMod c.baseCtx.extGpuMods backendMod combinedBody then Nothing
      else do
        cap <- prepareCaptures c.baseCtx c.bound [ elParam ] combinedBody
        let freeLocals = collectFreeLocals combinedBody
            elB = lookupBinder freeLocals elParam (-91)
            bindersArr = cap.capBinders <> [ elB ]
            argTypes = cap.capTypes <> [ Int ]
        bindersNe <- NonEmptyArray.fromArray bindersArr
        let outTy = if isJust hist.weightExpr then tupleIntIntTy else Int
            entryTy = Func argTypes outTy
            entryExpr = NeutralExpr (Typed entryTy (NeutralExpr (Abs bindersNe (cap.wrapBody combinedBody))))
            entryIdent = Ident "__purust_gpu_hist"
        ctx <- buildClosureModulesAndTypes c.currentMod c.aritiesMap c.baseCtx.extGpuMods backendMod entryIdent entryTy entryExpr
        let spec =
              { mainModule: backendMod.name
              , bucketFn: ctx.entryQual
              , hasParams: cap.hasParams
              , maxBuckets: 256
              }
        case Kernel.tryCompileHistogramKernel Kernel.defaultKernelOptions spec ctx.rawTypes ctx.newtypeInfo ctx.modules of
          Left _ -> Nothing
          Right art ->
            if not (verifyParamsStructLayout cap art) then Nothing
            else
              let kernelId = "gpu_hist_" <> String.take 16 (Bin.sha256Utf8 art.wgsl)
                  minLen = gpuMinLenForCost plan.estimatedOps art.cost.estimatedOps
              in Just { kernelId, wgsl: art.wgsl, wgSize: art.workgroupSize, minLen, paramsSetup: cap.paramsSetup, paramsOpt: cap.paramsOpt }
    body3Tier = case gpuPlanMb of
      Nothing -> cpu2Tier
      Just g ->
        "        let __hs_gpu: std::option::Option<crate::UnknownType> = if __hs_nb >= 1usize && __hs_nb <= 256usize && (__hs_arr.array_len() >= purust_gpu::effective_gpu_min_len(" <> show g.minLen <> "usize, true) || (__hs_arr.array_len() >= 1024usize && purust_gpu::is_gpu_resident_i32(&__hs_arr))) {\n"
          <> "            const __GPU_WGSL: &str = " <> rustRawWgsl g.wgsl <> ";\n"
          <> "            " <> g.paramsSetup
          <> "            purust_gpu::try_histogram_i32_resident(" <> show g.kernelId <> ", __GPU_WGSL, " <> show g.wgSize <> "u32, __hs_nb, &__hs_arr, " <> g.paramsOpt <> ")\n"
          <> "        } else { std::option::Option::None };\n"
          <> "        if let std::option::Option::Some(__hs_gv) = __hs_gpu { __hs_gv } else {\n"
          <> cpu2Tier <> "\n        }"
  in Just $
    "{\n    let __hs_nb_i64: i64 = " <> nbCode <> ";\n"
      <> "    let __hs_arr = " <> arrCode <> ";\n"
      <> "    if __hs_nb_i64 <= 0 {\n"
      <> "        crate::mk_int32_array(std::vec::Vec::new())\n"
      <> "    } else {\n"
      <> "        let __hs_nb: usize = __hs_nb_i64 as usize;\n"
      <> body3Tier <> "\n"
      <> "    }\n}"

-- | Form 1: Functional `foldl (\acc x -> fromMaybe acc (Array.modifyAt (bucket x) (_ + w) acc)) (Array.replicate nb 0) xs`.
tryEmitFoldHistogram :: FoldCtx -> Maybe String
tryEmitFoldHistogram fc
  | fc.isRight || fc.accParam == "_" || unwrapType fc.elTy /= Int = Nothing
  | otherwise = do
      nbExpr <- matchReplicateZero fc.currentMod fc.init
      m <- matchFoldModifyBody fc.currentMod fc.accParam fc.body
      let bCheck = pruneWraps m.wraps m.bucketExpr
          wCheck = map (pruneWraps m.wraps) m.weightExpr
      if Set.member fc.accParam (freeVariables bCheck) || maybe false (\w -> Set.member fc.accParam (freeVariables w)) wCheck then Nothing
      else emitHistogram3Tier
        { emitExpr: fc.emitExpr
        , renames: fc.renames
        , valueEnums: fc.valueEnums
        , currentMod: fc.currentMod
        , allZeroArity: fc.allZeroArity
        , baseCtx: fc.reuseContext { targetArrayPush = Nothing, targetUnboxedRet = Nothing }
        , argLoop: Nothing
        , aritiesMap: fc.aritiesMap
        , globalClassFields: fc.globalClassFields
        , bound: fc.bound
        , alive: fc.alive
        , hist: { numBucketsExpr: nbExpr, arrExpr: fc.arr, elParam: fc.elParam, wraps: m.wraps, bucketExpr: m.bucketExpr, weightExpr: m.weightExpr }
        }

-- | Form 2: Pure imperative `ST.run do arr <- STArray.unsafeThaw (Array.replicate nb 0); ST.foreach xs \x -> void (STArray.modify (bucket x) (_ + w) arr); STArray.unsafeFreeze arr`
-- | (also matches PBO-inlined `STArray.peekImpl` + `STArray.pokeImpl`!).
tryEmitSTHistogram
  :: EmitExprFn
  -> Map String String
  -> ValueEnums
  -> String
  -> Set String
  -> ReuseContext
  -> Map String ExprType
  -> Map String (Array (Tuple String ExprType))
  -> Map String ExprType
  -> Set String
  -> NeutralExpr
  -> Maybe String
tryEmitSTHistogram emitExpr renames valueEnums currentMod allZeroArity baseCtx aritiesMap globalClassFields bound alive action = do
  let
    peelOuterLets env e = case stripEff e of
      NeutralExpr (Let mbId lvl val next) ->
        let nm = localIdentOf mbId lvl
        in peelOuterLets (if nm == "_" then env else Map.insert nm val env) next
      other -> { env, core: other }
    resolveOuter env e = case localVarName e >>= \nm -> Map.lookup nm env of
      Just v -> v
      Nothing -> e
    outer = peelOuterLets Map.empty action
  { stArrName, nbExpr, rest1 } <- case outer.core of
    NeutralExpr (EffectBind mbId lvl val next) -> do
      let nm = localIdentOf mbId lvl
      repArg <- case stripEff val of
        NeutralExpr (App fn args)
          | Just fNm <- directCallName currentMod fn
          , fNm == "Data_Array_ST_unsafeThaw" || fNm == "Data_Array_ST_unsafeThawImpl" || fNm == "Data_Array_ST_thaw" || fNm == "Data_Array_ST_thawImpl"
          , [ a0 ] <- NonEmptyArray.toArray args -> Just a0
        NeutralExpr (UncurriedEffectApp fn [ a0 ])
          | Just fNm <- directCallName currentMod fn
          , fNm == "Data_Array_ST_unsafeThaw" || fNm == "Data_Array_ST_unsafeThawImpl" || fNm == "Data_Array_ST_thaw" || fNm == "Data_Array_ST_thawImpl" -> Just a0
        _ -> Nothing
      nb <- matchReplicateZero currentMod (resolveOuter outer.env repArg)
      Just { stArrName: nm, nbExpr: nb, rest1: next }
    _ -> Nothing
  { xsExpr, elParam, wraps, bExpr, wExpr, rest2 } <- case stripEff rest1 of
    NeutralExpr (EffectBind _ _ val next) -> do
      Tuple xsExpr cbExpr <- case stripEff val of
        NeutralExpr (App fn args)
          | directCallName currentMod fn == Just "Control_Monad_ST_Internal_foreach"
          , [ xs, cb ] <- NonEmptyArray.toArray args -> Just (Tuple xs cb)
        NeutralExpr (UncurriedEffectApp fn [ xs, cb ])
          | directCallName currentMod fn == Just "Control_Monad_ST_Internal_foreach" -> Just (Tuple xs cb)
        _ -> Nothing
      Tuple elP cbBody <- extractEffCb1 cbExpr
      { wraps, bExpr, wExpr } <- matchStModifyStep stArrName cbBody
      Just { xsExpr, elParam: elP, wraps, bExpr, wExpr, rest2: next }
    _ -> Nothing
  let isFreezeOfArr e = case stripEff e of
        NeutralExpr (App fn args)
          | Just fNm <- directCallName currentMod fn
          , fNm == "Data_Array_ST_unsafeFreeze" || fNm == "Data_Array_ST_freeze" || fNm == "Data_Array_ST_unsafeFreezeImpl" || fNm == "Data_Array_ST_freezeImpl"
          , [ a0 ] <- NonEmptyArray.toArray args -> localVarName a0 == Just stArrName
        NeutralExpr (UncurriedEffectApp fn [ a0 ])
          | Just fNm <- directCallName currentMod fn
          , fNm == "Data_Array_ST_unsafeFreeze" || fNm == "Data_Array_ST_freeze" || fNm == "Data_Array_ST_unsafeFreezeImpl" || fNm == "Data_Array_ST_freezeImpl" ->
              localVarName a0 == Just stArrName
        _ -> false
      bCheck = pruneWraps wraps bExpr
      wCheck = map (pruneWraps wraps) wExpr
  if not (isFreezeOfArr rest2) then Nothing
  else if unwrapType (inferTypeExpr currentMod aritiesMap globalClassFields bound xsExpr) /= Array Int then Nothing
  else if Set.member stArrName (freeVariables bCheck) || maybe false (\w -> Set.member stArrName (freeVariables w)) wCheck then Nothing
  else emitHistogram3Tier
    { emitExpr, renames, valueEnums, currentMod, allZeroArity, baseCtx, argLoop: Nothing, aritiesMap, globalClassFields, bound, alive
    , hist: { numBucketsExpr: nbExpr, arrExpr: xsExpr, elParam, wraps, bucketExpr: bExpr, weightExpr: wExpr }
    }
  where
  matchPeekCall arrNm e = case extractPeekImplCall currentMod (stripEff e) of
    Just pc | localVarName pc.arr == Just arrNm -> Just pc.idx
    _ -> Nothing

  matchPokeArm arrNm optNm bE = goArm Nothing
    where
    isOldVal cNmMb e = case stripCodegenWrappers e of
      NeutralExpr (Accessor base (GetCtorField _ _ _ _ _ 0)) -> localVarName base == Just optNm
      _ -> case cNmMb of
        Just cNm -> localVarName e == Just cNm
        Nothing -> false
    goArm cNmMb e = case stripEff e of
      NeutralExpr (Let mbId lvl val body) -> case stripCodegenWrappers val of
        NeutralExpr (Accessor base (GetCtorField _ _ _ _ _ 0))
          | localVarName base == Just optNm -> goArm (Just (localIdentOf mbId lvl)) body
        _ -> Nothing
      NeutralExpr (UncurriedEffectApp fn [ b2, newVal, a2 ])
        | Just fNm <- directCallName currentMod fn
        , fNm == "Data_Array_ST_pokeImpl" || fNm == "Data_Array_ST_poke"
        , localVarName a2 == Just arrNm
        , sameSimple bE b2 -> matchAddToOld currentMod (isOldVal cNmMb) newVal
      NeutralExpr (App fn args)
        | Just fNm <- directCallName currentMod fn
        , fNm == "Data_Array_ST_pokeImpl" || fNm == "Data_Array_ST_poke"
        , [ b2, newVal, a2 ] <- NonEmptyArray.toArray args
        , localVarName a2 == Just arrNm
        , sameSimple bE b2 -> matchAddToOld currentMod (isOldVal cNmMb) newVal
      _ -> Nothing

  matchStModifyStep arrNm = go []
    where
    extractBranchFrom inner = case stripEff inner of
      NeutralExpr (Branch bs def) -> Just (map (\(Pair _ rhs) -> rhs) (NonEmptyArray.toArray bs) <> [ def ])
      NeutralExpr (EffectBind _ _ brVal cont) -> case stripEff cont of
        NeutralExpr (EffectPure _) -> extractBranchFrom brVal
        _ -> Nothing
      _ -> Nothing
    go wraps e = case stripEff e of
      NeutralExpr (Let mbId lvl val inner) -> go (Array.snoc wraps (WLet mbId lvl val)) inner
      NeutralExpr (LetRec lvl bs inner) -> go (Array.snoc wraps (WLetRec lvl bs)) inner
      NeutralExpr (EffectBind mbId lvl val inner) ->
        case matchPeekCall arrNm val of
          Just bE ->
            let optNm = localIdentOf mbId lvl
            in do
              arms <- extractBranchFrom inner
              wMb <- Array.findMap (matchPokeArm arrNm optNm bE) arms
              Just { wraps, bExpr: bE, wExpr: wMb }
          Nothing -> case stripEff inner of
            NeutralExpr (EffectPure _) -> go wraps val
            _ -> Nothing
      NeutralExpr (App fn args) -> case directCallName currentMod fn, NonEmptyArray.toArray args of
        Just "Data_Functor_void", [ _, inner ] -> go wraps inner
        Just "Data_Array_ST_modify", [ bE, fE, aE ]
          | localVarName aE == Just arrNm -> do
              wMb <- matchAddWeightFn currentMod fE
              Just { wraps, bExpr: bE, wExpr: wMb }
        Just "Data_Array_ST_modifyImpl", [ bE, fE, aE ]
          | localVarName aE == Just arrNm -> do
              wMb <- matchAddWeightFn currentMod fE
              Just { wraps, bExpr: bE, wExpr: wMb }
        _, _ -> Nothing
      NeutralExpr (UncurriedEffectApp fn args) -> case directCallName currentMod fn, args of
        Just "Data_Array_ST_modify", [ bE, fE, aE ]
          | localVarName aE == Just arrNm -> do
              wMb <- matchAddWeightFn currentMod fE
              Just { wraps, bExpr: bE, wExpr: wMb }
        Just "Data_Array_ST_modifyImpl", [ bE, fE, aE ]
          | localVarName aE == Just arrNm -> do
              wMb <- matchAddWeightFn currentMod fE
              Just { wraps, bExpr: bE, wExpr: wMb }
        _, _ -> Nothing
      _ -> Nothing
