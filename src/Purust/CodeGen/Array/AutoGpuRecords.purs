-- | General 3-tier CPU/GPU routing for flat closed `Int`-field records (`1 <= K <= 16`)
-- | in `Data.Array.map`/`mapWithIndex` and associative `Data.Array.foldl` over ranges.
module Purust.CodeGen.Array.AutoGpuRecords
  ( GpuMapIntRecPlan
  , GpuFoldIntRecPlan
  , FlatIntRecStruct
  , matchFlatIntRecordFields
  , resolveFlatIntRecStruct
  , emitBuildFlatIntRec
  , emitReadFlatIntRecToArr
  , resolveOutRecWordIdxs
  , matchAssocIntRecordFold
  , isHeavyFlatIntRecRangeFold
  , tryEmitFlatIntRecMap
  , tryEmitFlatIntRecRangeFold
  ) where

import Prelude

import Data.Array as Array
import Data.Array.NonEmpty as NonEmptyArray
import Data.Either (Either(..))
import Data.Foldable (foldr)
import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe, isJust, maybe)
import Data.Set (Set)
import Data.Set as Set
import Data.String as String
import Data.Tuple (Tuple(..))
import PureScript.Backend.Optimizer.CoreFn (ExprType(..), Ident(..), Literal(..), Prop(..))
import PureScript.Backend.Optimizer.Semantics (NeutralExpr(..))
import PureScript.Backend.Optimizer.Syntax (BackendAccessor(..), BackendOperator(..), BackendOperator2(..), BackendOperatorNum(..), BackendOperatorOrd(..), BackendSyntax(..), Pair(..))
import Purust.Analysis.RecordLayouts (RecordFieldKind(..), lookupRecordFieldKind)
import Purust.Cache.Bin as Bin
import Purust.CodeGen.Array.AutoGpu (buildModuleAndTypes, collectFreeLocals, emptyNewtypeInfo, foldAssocOpTag, gpuMinLenForCost, gpuWorthTrying, hasLargeConstIntMul, lookupBinder, prepareCaptures, rustRawWgsl, toWgslFoldOp, verifyParamsStructLayout)
import Purust.CodeGen.Array.AutoPar (FoldAssocOp(..), ParOpKind(..), ParPlan, analyzeParBody)
import Purust.CodeGen.Ir.Core (enterClosureScope, inferTypeExpr)
import Purust.CodeGen.Ir.Int32 (exprSmallIntBound)
import Purust.CodeGen.TypeRepr (arrayIntrinsicCall, boxUnbox, closedRecordStruct, directCallName, freeVariables, localIdentOf, localVarName, recordFieldIdent, stripCodegenWrappers, unwrapType)
import Purust.CodeGen.Types (ArrayIntrinsic(..), EmitExprFn, ReuseContext)
import Purust.DataLayout (ValueEnums)
import Purwgsl.Kernel as Kernel
import Purwgsl.WgslAst (WgslType(..))

type GpuMapIntRecPlan =
  { kernelId :: String
  , wgsl :: String
  , wgSize :: Int
  , minLen :: Int
  , outWords :: Int
  , fieldWordIdxs :: Array Int
  , paramsSetup :: String
  , paramsOpt :: String
  }

type GpuFoldIntRecPlan =
  { kernelId :: String
  , wgsl :: String
  , wgSize :: Int
  , minLen :: Int
  , paramsSetup :: String
  , paramsOpt :: String
  }

type FlatIntRecStruct =
  { structName :: String
  , fieldKinds :: Array (Tuple String (Maybe RecordFieldKind))
  }

type AssocIntRecFoldMatch =
  { fieldOps :: Array { field :: String, op :: FoldAssocOp }
  , elemRecExpr :: NeutralExpr
  }

-- | Match a closed record type with `1 <= K <= 16` unique `Int` fields.
-- | Returns field names sorted alphabetically (matching both `purust` and `purwgsl`).
matchFlatIntRecordFields :: ExprType -> Maybe (Array String)
matchFlatIntRecordFields ty = case unwrapType ty of
  Record (Row rowFields Nothing) ->
    let
      sorted = Array.sortWith (\(Tuple fld _) -> fld) rowFields
      labels = map (\(Tuple fld _) -> fld) sorted
      k = Array.length labels
    in
      if k >= 1 && k <= 16
        && Array.length (Array.nub labels) == k
        && Array.all (\(Tuple _ ft) -> unwrapType ft == Int) sorted
      then Just labels
      else Nothing
  _ -> Nothing

resolveFlatIntRecStruct :: ReuseContext -> Map String String -> ExprType -> Array String -> Maybe FlatIntRecStruct
resolveFlatIntRecStruct reuseContext renames recTy sortedFields = do
  rec <- closedRecordStruct reuseContext.typedRecordLayouts renames reuseContext.knownRecordShapes recTy
  fieldKinds <- Array.foldM (\acc k ->
    case lookupRecordFieldKind reuseContext.typedRecordLayouts rec.structName k of
      Just FieldInt -> Just (Array.snoc acc (Tuple k (Just FieldInt)))
      Nothing -> Just (Array.snoc acc (Tuple k Nothing))
      Just _ -> Nothing
  ) [] sortedFields
  Just { structName: rec.structName, fieldKinds }

emitBuildFlatIntRec :: Map String String -> FlatIntRecStruct -> (Int -> String) -> String
emitBuildFlatIntRec renames rec valAt =
  let
    fieldInits = Array.mapWithIndex (\i (Tuple k mbFk) ->
      let rf = recordFieldIdent renames k
      in case mbFk of
        Just FieldInt -> rf <> ": " <> valAt i
        _ -> rf <> ": std::option::Option::Some(crate::mk_int((" <> valAt i <> ") as i64))"
    ) rec.fieldKinds
  in
    "purust_core::" <> rec.structName <> "::into_value(purust_core::" <> rec.structName
      <> " { " <> String.joinWith ", " fieldInits <> ", ..Default::default() })"

emitReadFlatIntRecToArr :: Map String String -> FlatIntRecStruct -> String -> String
emitReadFlatIntRecToArr renames rec valExpr =
  let
    fastElems = map (\(Tuple k mbFk) ->
      let rf = recordFieldIdent renames k
      in case mbFk of
        Just FieldInt -> "__rr." <> rf
        _ -> "(__rr." <> rf <> ".as_ref().unwrap().unwrap_int() as i32)"
    ) rec.fieldKinds
    slowElems = map (\(Tuple k _) ->
      "((&*__rec_v.__purust_field_borrow(" <> show k <> ").unwrap()).unwrap_int() as i32)"
    ) rec.fieldKinds
  in
    "{ let __rec_v: crate::UnknownType = " <> valExpr <> "; "
      <> "if let std::option::Option::Some(__rr) = purust_core::" <> rec.structName <> "::borrow_from_value(&__rec_v) { "
      <> "[" <> String.joinWith ", " fastElems <> "] "
      <> "} else { [" <> String.joinWith ", " slowElems <> "] } }"

emitCheckedInitArrOpt :: Map String String -> FlatIntRecStruct -> String -> String
emitCheckedInitArrOpt renames rec accVar =
  let
    allUnboxed = Array.all (\(Tuple _ mbFk) -> mbFk == Just FieldInt) rec.fieldKinds
    fastBody =
      if allUnboxed then
        let elems = map (\(Tuple k _) -> "__rr." <> recordFieldIdent renames k) rec.fieldKinds
        in "std::option::Option::Some([" <> String.joinWith ", " elems <> "])"
      else
        let
          decls = Array.mapWithIndex (\i (Tuple k mbFk) ->
            let rf = recordFieldIdent renames k
            in case mbFk of
              Just FieldInt -> "let __iv_" <> show i <> ": i64 = __rr." <> rf <> " as i64;"
              _ -> "let __iv_" <> show i <> ": i64 = __rr." <> rf <> ".as_ref().unwrap().unwrap_int();"
          ) rec.fieldKinds
          checks = Array.mapWithIndex (\i _ -> "((__iv_" <> show i <> " as i32) as i64) == __iv_" <> show i) rec.fieldKinds
          casts = Array.mapWithIndex (\i _ -> "__iv_" <> show i <> " as i32") rec.fieldKinds
        in "{ " <> String.joinWith " " decls <> " if " <> String.joinWith " && " checks <> " { std::option::Option::Some([" <> String.joinWith ", " casts <> "]) } else { std::option::Option::None } }"
    slowDecls = Array.mapWithIndex (\i (Tuple k _) ->
      "let __iv_" <> show i <> ": i64 = (&*" <> accVar <> ".__purust_field_borrow(" <> show k <> ").unwrap()).unwrap_int();"
    ) rec.fieldKinds
    slowChecks = Array.mapWithIndex (\i _ -> "((__iv_" <> show i <> " as i32) as i64) == __iv_" <> show i) rec.fieldKinds
    slowCasts = Array.mapWithIndex (\i _ -> "__iv_" <> show i <> " as i32") rec.fieldKinds
    slowBody = "{ " <> String.joinWith " " slowDecls <> " if " <> String.joinWith " && " slowChecks <> " { std::option::Option::Some([" <> String.joinWith ", " slowCasts <> "]) } else { std::option::Option::None } }"
  in
    "if let std::option::Option::Some(__rr) = purust_core::" <> rec.structName <> "::borrow_from_value(&" <> accVar <> ") { "
      <> fastBody <> " } else { " <> slowBody <> " }"

foldAssocElemCombineRust :: FoldAssocOp -> Int -> String
foldAssocElemCombineRust op j =
  let a = "__pa[" <> show j <> "]"
      b = "__pb[" <> show j <> "]"
  in case op of
    FoldAddI32 -> a <> ".wrapping_add(" <> b <> ")"
    FoldMulI32 -> a <> ".wrapping_mul(" <> b <> ")"
    FoldBitAndI32 -> a <> " & " <> b
    FoldBitOrI32 -> a <> " | " <> b
    FoldBitXorI32 -> a <> " ^ " <> b
    FoldMinI32 -> a <> ".min(" <> b <> ")"
    FoldMaxI32 -> a <> ".max(" <> b <> ")"

resolveOutRecWordIdxs :: Array String -> Kernel.KernelArtifact -> Maybe (Array Int)
resolveOutRecWordIdxs sortedFields art =
  let k = Array.length sortedFields
  in case art.outStorageType of
    TStruct outSn -> do
      st <- Map.lookup outSn art.layoutBundle.layouts
      if st.size == k * 4
        && st.align == 4
        && Array.length st.fields == k
        && Array.all (\(Tuple idx f) -> f.offset == idx * 4) (Array.mapWithIndex Tuple st.fields)
      then
        let byName = Map.fromFoldable (Array.mapWithIndex (\idx f -> Tuple f.psName idx) st.fields)
        in Array.foldM (\acc nm -> map (Array.snoc acc) (Map.lookup nm byName)) [] sortedFields
      else Nothing
    _ -> Nothing

tryPlanGpuMapIntRec
  :: String
  -> Map String ExprType
  -> ReuseContext
  -> Map String ExprType
  -> ParPlan
  -> Boolean
  -> String
  -> String
  -> ExprType
  -> ExprType
  -> Array String
  -> NeutralExpr
  -> Maybe GpuMapIntRecPlan
tryPlanGpuMapIntRec currentMod aritiesMap reuseContext bound plan withIndex idxParam elParam elTy0 outTy0 sortedFields body
  | not (gpuWorthTrying plan) = Nothing
  | isJust reuseContext.activeArena || isJust reuseContext.activeScopedEnv = Nothing
  | otherwise = do
      backendMod <- reuseContext.gpuCtx
      let elTy = unwrapType elTy0
          outTy = unwrapType outTy0
          k = Array.length sortedFields
      if elTy /= Int || hasLargeConstIntMul currentMod backendMod body then Nothing
      else do
        let localParams = if withIndex then [ idxParam, elParam ] else [ elParam ]
        cap <- prepareCaptures reuseContext bound localParams body
        let freeLocals = collectFreeLocals body
            elBinder = lookupBinder freeLocals elParam (-91)
            idxBinder = lookupBinder freeLocals idxParam (-92)
            bindersArr = cap.capBinders <> (if withIndex then [ idxBinder, elBinder ] else [ elBinder ])
            argTypes = cap.capTypes <> (if withIndex then [ Int, elTy ] else [ elTy ])
        bindersNe <- NonEmptyArray.fromArray bindersArr
        let entryTy = Func argTypes outTy
            entryExpr = NeutralExpr (Typed entryTy (NeutralExpr (Abs bindersNe (cap.wrapBody body))))
            entryIdent = Ident "__purust_gpu_map_rec"
            ctx = buildModuleAndTypes currentMod aritiesMap backendMod entryIdent entryTy entryExpr
            spec =
              { mainModule: backendMod.name
              , targetFn: ctx.entryQual
              , withIndex
              , hasParams: cap.hasParams
              }
        case Kernel.tryCompileMapKernel Kernel.defaultKernelOptions spec ctx.rawTypes emptyNewtypeInfo ctx.modules of
          Left _ -> Nothing
          Right art ->
            if not (verifyParamsStructLayout cap art) then Nothing
            else do
              fieldWordIdxs <- resolveOutRecWordIdxs sortedFields art
              let kernelId = "gpu_" <> String.take 16 (Bin.sha256Utf8 art.wgsl)
                  minLen = gpuMinLenForCost plan.estimatedOps art.cost.estimatedOps
              Just
                { kernelId
                , wgsl: art.wgsl
                , wgSize: art.workgroupSize
                , minLen
                , outWords: k
                , fieldWordIdxs
                , paramsSetup: cap.paramsSetup
                , paramsOpt: cap.paramsOpt
                }

-- | Emit 3-tier (1c -> N-core CPU -> Metal GPU) routing for `map`/`mapWithIndex`
-- | returning a flat closed `Int` record (`1 <= K <= 16`).
tryEmitFlatIntRecMap
  :: { emitExpr :: EmitExprFn
     , renames :: Map String String
     , valueEnums :: ValueEnums
     , currentMod :: String
     , allZeroArity :: Set String
     , baseCtx :: ReuseContext
     , aritiesMap :: Map String ExprType
     , globalClassFields :: Map String (Array (Tuple String ExprType))
     , bound :: Map String ExprType
     , loopBound :: Map String ExprType
     , loopAlive :: Set String
     , outerFree :: Set String
     , parPlanMb :: Maybe ParPlan
     , withIndex :: Boolean
     , idxParam :: String
     , elParam :: String
     , elTy :: ExprType
     , outBodyTy :: ExprType
     , body :: NeutralExpr
     , arrCode :: String
     , bindIdx :: String
     , bindElInt :: String
     , bindElNum :: String
     , seqBody :: String
     }
  -> Maybe String
tryEmitFlatIntRecMap c = do
  plan <- c.parPlanMb
  sortedFields <- matchFlatIntRecordFields c.outBodyTy
  rec <- resolveFlatIntRecStruct c.baseCtx c.renames c.outBodyTy sortedFields
  let uElTy = unwrapType c.elTy
      canRoute = uElTy == Int || uElTy == Number || uElTy == Any || c.baseCtx.threadedMode
  if not canRoute then Nothing
  else
    let
      k = Array.length sortedFields
      parReuse = enterClosureScope (if c.withIndex then [ c.elParam, c.idxParam ] else [ c.elParam ]) c.baseCtx
      parRaw = c.emitExpr c.renames c.valueEnums c.currentMod c.allZeroArity parReuse Nothing c.aritiesMap c.globalClassFields c.loopBound (Set.union c.loopAlive c.outerFree) false c.body
      parBoxed = boxUnbox c.renames c.valueEnums c.globalClassFields c.currentMod Any (inferTypeExpr c.currentMod c.aritiesMap c.globalClassFields c.loopBound c.body) parRaw
      pArrExpr = emitReadFlatIntRecToArr c.renames rec parBoxed
      parFn = if c.withIndex then "par_map_indexed_slice" else "par_map_slice"
      wrapParVec v =
        "crate::mk_array(" <> v <> ".into_iter().map(|__rw: [i32; " <> show k <> "]| "
          <> emitBuildFlatIntRec c.renames rec (\i -> "__rw[" <> show i <> "]")
          <> ").collect())"
      mkCall sl pat b =
        wrapParVec ("purust_core::purust_par::" <> parFn <> "(" <> sl <> ", " <> show plan.minChunk <> "usize, "
          <> (if c.withIndex then "|__map_i, " <> pat <> "|" else "|" <> pat <> "|")
          <> " -> [i32; " <> show k <> "] {\n" <> b <> "\n                })")
      i32Cpu = mkCall "__map_ints" "&__map_el32" ("                    let __map_el: i64 = __map_el32 as i64;\n" <> c.bindIdx <> c.bindElInt <> "                    " <> pArrExpr)
      gpuMb =
        if uElTy == Int || uElTy == Any then
          tryPlanGpuMapIntRec c.currentMod c.aritiesMap c.baseCtx c.bound plan c.withIndex c.idxParam c.elParam Int c.outBodyTy sortedFields c.body
        else Nothing
      outerMinLen = min plan.minLen (maybe plan.minLen _.minLen gpuMb)
      i32ArmExpr = case gpuMb of
        Nothing ->
          "if __map_ints.len() >= " <> show plan.minLen <> "usize { std::option::Option::Some(" <> i32Cpu <> ") } else { std::option::Option::None }"
        Just g ->
          let
            buildFromGpu =
              "{ let mut __gv: std::vec::Vec<crate::UnknownType> = std::vec::Vec::with_capacity(__map_ints.len()); "
                <> "for __rc in __gw.chunks_exact(" <> show g.outWords <> "usize) { "
                <> "__gv.push(" <> emitBuildFlatIntRec c.renames rec (\i -> "__rc[" <> show (fromMaybe i (Array.index g.fieldWordIdxs i)) <> "]") <> "); } "
                <> "crate::mk_array(__gv) }"
            cpuFallback =
              "if __map_ints.len() >= " <> show plan.minLen <> "usize { std::option::Option::Some(" <> i32Cpu <> ") } else { std::option::Option::None }"
          in
            "{\n"
              <> "                    let __gpu_res: std::option::Option<crate::UnknownType> = if __map_ints.len() >= " <> show g.minLen <> "usize {\n"
              <> "                        const __GPU_WGSL: &str = " <> rustRawWgsl g.wgsl <> ";\n"
              <> "                        " <> g.paramsSetup
              <> "                        purust_gpu::try_map_i32_to_words(" <> show g.kernelId <> ", __GPU_WGSL, " <> show g.wgSize <> "u32, __map_ints, " <> g.paramsOpt <> ", " <> show g.outWords <> "usize).map(|__gw| " <> buildFromGpu <> ")\n"
              <> "                    } else { std::option::Option::None };\n"
              <> "                    if __gpu_res.is_some() { __gpu_res } else { " <> cpuFallback <> " }\n"
              <> "                }"
      intArms =
        if uElTy == Int || uElTy == Any then
          "                purust_core::IntItemsRef::Ints32(__map_ints) => " <> i32ArmExpr <> ",\n"
            <> "                purust_core::IntItemsRef::Ints(__map_ints) => if __map_ints.len() >= " <> show plan.minLen <> "usize { std::option::Option::Some(" <> mkCall "__map_ints" "&__map_el" (c.bindIdx <> c.bindElInt <> "                    " <> pArrExpr) <> ") } else { std::option::Option::None },\n"
        else ""
      numArm =
        if uElTy == Number || uElTy == Any then
          "                purust_core::IntItemsRef::Numbers(__map_nums) => if __map_nums.len() >= " <> show plan.minLen <> "usize { std::option::Option::Some(" <> mkCall "__map_nums" "&__map_el" (c.bindIdx <> c.bindElNum <> "                    " <> pArrExpr) <> ") } else { std::option::Option::None },\n"
        else ""
      boxBind =
        if c.elParam == "_" then ""
        else "                    let mut " <> c.elParam <> " = " <> boxUnbox c.renames c.valueEnums c.globalClassFields c.currentMod c.elTy Any "__map_ref.clone()" <> ";\n"
      boxArm =
        if c.baseCtx.threadedMode then
          "                purust_core::IntItemsRef::Boxed(__map_vals) => if __map_vals.len() >= " <> show plan.minLen <> "usize { std::option::Option::Some(" <> mkCall "__map_vals" "__map_ref" (c.bindIdx <> boxBind <> "                    " <> pArrExpr) <> ") } else { std::option::Option::None },\n"
        else ""
    in Just $
      "{\n    let mut __map_arr = " <> c.arrCode <> ";\n"
        <> "    let __par_res: std::option::Option<crate::UnknownType> = if __map_arr.array_len() >= " <> show outerMinLen <> "usize {\n"
        <> "        match purust_core::IntItemsRef::from(&__map_arr) {\n"
        <> intArms <> numArm <> boxArm
        <> "            _ => std::option::Option::None,\n"
        <> "        }\n    } else { std::option::Option::None };\n"
        <> "    if let std::option::Option::Some(__par_v) = __par_res { __par_v } else {\n"
        <> c.seqBody <> "\n    }\n}"

-- | Match an associative per-field 32-bit `Int` fold over a closed flat `Int` record:
-- | e.g. `let h = f idx in { h0: acc.h0 + h.h0, ..., h7: acc.h7 + h.h7 }`
-- | or `acc { sum = acc.sum + f idx, mx = max acc.mx (g idx) }`.
matchAssocIntRecordFold
  :: String
  -> Map String ExprType
  -> Map String (Array (Tuple String ExprType))
  -> Map String ExprType
  -> String
  -> ExprType
  -> Array String
  -> NeutralExpr
  -> Maybe AssocIntRecFoldMatch
matchAssocIntRecordFold currentMod aritiesMap globalClassFields loopBound accParam accTy sortedFields rawBody
  | accParam == "_" = Nothing
  | otherwise = peelOuter [] Map.empty loopBound rawBody
  where
  usesAny :: Set String -> NeutralExpr -> Boolean
  usesAny banned e =
    let fvs = freeVariables e
    in Array.any (\v -> Set.member v fvs) (Array.fromFoldable banned)

  peelOuter lets aliases curBound e = case stripCodegenWrappers e of
    NeutralExpr (Let mbId lvl val inner) ->
      let
        nm = localIdentOf mbId lvl
        banned = Set.insert accParam (Set.fromFoldable (Map.keys aliases))
      in
        if nm == accParam || nm == "_" then Nothing
        else case stripCodegenWrappers val of
          NeutralExpr (Accessor base (GetProp fk))
            | localVarName base == Just accParam && Array.elem fk sortedFields ->
                peelOuter lets (Map.insert nm fk aliases) curBound inner
          _ | not (usesAny banned val) ->
                let valTy = inferTypeExpr currentMod aritiesMap globalClassFields curBound val
                in peelOuter (Array.snoc lets { mbId, lvl, val }) aliases (Map.insert nm valTy curBound) inner
          _ -> Nothing
    NeutralExpr (Lit (LitRecord props)) ->
      finish lets aliases curBound props
    NeutralExpr (Update target props)
      | localVarName target == Just accParam ->
          finish lets aliases curBound props
    _ -> Nothing

  finish lets aliases curBound props =
    let
      propMap = Map.fromFoldable (map (\(Prop fld v) -> Tuple fld v) props)
      k = Array.length sortedFields
    in
      if Array.length props /= k then Nothing
      else do
        matches <- Array.foldM (\acc field -> do
          rhs <- Map.lookup field propMap
          m <- matchFieldAssoc aliases field rhs
          Just (Array.snoc acc { field, op: m.op, elemExpr: m.elemExpr })
        ) [] sortedFields
        let
          fieldOps = map (\m -> { field: m.field, op: m.op }) matches
          elemRecExpr = buildElemRecExpr lets curBound matches
        Just { fieldOps, elemRecExpr }

  buildElemRecExpr lets curBound matches =
    let
      isSameProj = case Array.head matches of
        Nothing -> Nothing
        Just first -> case stripCodegenWrappers first.elemExpr of
          NeutralExpr (Accessor base (GetProp fk))
            | fk == first.field
            , Just v <- localVarName base
            , Array.all (\m -> case stripCodegenWrappers m.elemExpr of
                NeutralExpr (Accessor b2 (GetProp fk2)) -> fk2 == m.field && localVarName b2 == Just v
                _ -> false) matches -> Just v
          _ -> Nothing
      wrapLets ls inner = foldr (\l acc -> NeutralExpr (Let l.mbId l.lvl l.val acc)) inner ls
    in case isSameProj, Array.last lets of
      Just v, Just lastLet
        | localIdentOf lastLet.mbId lastLet.lvl == v
        , matchFlatIntRecordFields (fromMaybe Any (Map.lookup v curBound)) == Just sortedFields ->
            wrapLets (Array.dropEnd 1 lets) lastLet.val
      _, _ ->
        let litRec = NeutralExpr (Typed accTy (NeutralExpr (Lit (LitRecord (map (\m -> Prop m.field m.elemExpr) matches)))))
        in wrapLets lets litRec

  matchFieldAssoc outerAliases field = go outerAliases
    where
    isAccF als e = case stripCodegenWrappers e of
      NeutralExpr (Accessor base (GetProp fk)) -> fk == field && localVarName base == Just accParam
      _ -> case localVarName e of
        Just nm -> Map.lookup nm als == Just field
        Nothing -> false

    bannedSet als = Set.insert accParam (Set.fromFoldable (Map.keys als))

    splitSym als a b =
      let banned = bannedSet als
      in if isAccF als a && not (usesAny banned b) then Just b
         else if isAccF als b && not (usesAny banned a) then Just a
         else Nothing

    sameSimpleExpr x y = case stripCodegenWrappers x, stripCodegenWrappers y of
      NeutralExpr (Local _ _), NeutralExpr (Local _ _) -> localVarName x == localVarName y
      NeutralExpr (Lit (LitInt a)), NeutralExpr (Lit (LitInt b)) -> a == b
      NeutralExpr (Accessor b1 (GetProp f1)), NeutralExpr (Accessor b2 (GetProp f2)) ->
        f1 == f2 && sameSimpleExpr b1 b2
      _, _ -> false

    go als e = case stripCodegenWrappers e of
      NeutralExpr (PrimOp (Op2 (OpIntNum OpAdd) a b)) ->
        map (\elemExpr -> { op: FoldAddI32, elemExpr }) (splitSym als a b)
      NeutralExpr (PrimOp (Op2 (OpIntNum OpMultiply) a b)) ->
        case splitSym als a b of
          Just elemExpr | isJust (exprSmallIntBound elemExpr) -> Just { op: FoldMulI32, elemExpr }
          _ -> Nothing
      NeutralExpr (PrimOp (Op2 OpIntBitAnd a b)) ->
        map (\elemExpr -> { op: FoldBitAndI32, elemExpr }) (splitSym als a b)
      NeutralExpr (PrimOp (Op2 OpIntBitOr a b)) ->
        map (\elemExpr -> { op: FoldBitOrI32, elemExpr }) (splitSym als a b)
      NeutralExpr (PrimOp (Op2 OpIntBitXor a b)) ->
        map (\elemExpr -> { op: FoldBitXorI32, elemExpr }) (splitSym als a b)
      NeutralExpr (App fn args) -> matchCall als fn (NonEmptyArray.toArray args)
      NeutralExpr (UncurriedApp fn args) -> matchCall als fn args
      NeutralExpr (Let mbId lvl val inner) ->
        let nm = localIdentOf mbId lvl
        in if nm == accParam || nm == "_" then Nothing
           else if isAccF als val then
             go (Map.insert nm field als) inner
           else if not (usesAny (bannedSet als) val) then
             map (\m -> m { elemExpr = NeutralExpr (Let mbId lvl val m.elemExpr) }) (go als inner)
           else Nothing
      NeutralExpr (Branch branches def) -> case NonEmptyArray.toArray branches of
        [ Pair cond arm ] -> matchMinMax als cond arm def
        _ -> Nothing
      _ -> Nothing

    matchCall als fn args = case directCallName currentMod fn, args of
      Just "Data_Int_Bits_and", [ a, b ] -> map (\elemExpr -> { op: FoldBitAndI32, elemExpr }) (splitSym als a b)
      Just "Data_Int_Bits_or", [ a, b ] -> map (\elemExpr -> { op: FoldBitOrI32, elemExpr }) (splitSym als a b)
      Just "Data_Int_Bits_xor", [ a, b ] -> map (\elemExpr -> { op: FoldBitXorI32, elemExpr }) (splitSym als a b)
      Just "Data_Ord_min", [ dict, a, b ]
        | directCallName currentMod dict == Just "Data_Ord_ordInt" ->
            map (\elemExpr -> { op: FoldMinI32, elemExpr }) (splitSym als a b)
      Just "Data_Ord_max", [ dict, a, b ]
        | directCallName currentMod dict == Just "Data_Ord_ordInt" ->
            map (\elemExpr -> { op: FoldMaxI32, elemExpr }) (splitSym als a b)
      _, _ -> Nothing

    matchMinMax als cond arm def = case stripCodegenWrappers cond of
      NeutralExpr (PrimOp (Op2 (OpIntOrd ordOp) lhs rhs)) ->
        let
          checkWith other isLtLike accOnTrue =
            if usesAny (bannedSet als) other then Nothing
            else Just { op: if isLtLike == accOnTrue then FoldMinI32 else FoldMaxI32, elemExpr: other }
          ltLike = ordOp == OpLt || ordOp == OpLte
          gtLike = ordOp == OpGt || ordOp == OpGte
        in
          if not (ltLike || gtLike) then Nothing
          else if isAccF als lhs && isAccF als arm && sameSimpleExpr rhs def then checkWith rhs ltLike true
          else if isAccF als lhs && isAccF als def && sameSimpleExpr rhs arm then checkWith rhs ltLike false
          else if isAccF als rhs && isAccF als arm && sameSimpleExpr lhs def then checkWith lhs gtLike true
          else if isAccF als rhs && isAccF als def && sameSimpleExpr lhs arm then checkWith lhs gtLike false
          else Nothing
      _ -> Nothing

tryPlanGpuFoldRangeIntRec
  :: String
  -> Map String ExprType
  -> ReuseContext
  -> Map String ExprType
  -> ParPlan
  -> ExprType
  -> Array { field :: String, op :: FoldAssocOp }
  -> String
  -> NeutralExpr
  -> Maybe GpuFoldIntRecPlan
tryPlanGpuFoldRangeIntRec currentMod aritiesMap reuseContext bound plan accTy fieldOps elParam elemRecExpr
  | not (gpuWorthTrying plan) = Nothing
  | isJust reuseContext.activeArena || isJust reuseContext.activeScopedEnv = Nothing
  | otherwise = do
      backendMod <- reuseContext.gpuCtx
      if hasLargeConstIntMul currentMod backendMod elemRecExpr then Nothing
      else do
        cap <- prepareCaptures reuseContext bound [ elParam ] elemRecExpr
        let freeLocals = collectFreeLocals elemRecExpr
            elBinder = lookupBinder freeLocals elParam (-91)
            bindersArr = cap.capBinders <> [ elBinder ]
            argTypes = cap.capTypes <> [ Int ]
        bindersNe <- NonEmptyArray.fromArray bindersArr
        let entryTy = Func argTypes (unwrapType accTy)
            entryExpr = NeutralExpr (Typed entryTy (NeutralExpr (Abs bindersNe (cap.wrapBody elemRecExpr))))
            entryIdent = Ident "__purust_gpu_range_rec_el"
            ctx = buildModuleAndTypes currentMod aritiesMap backendMod entryIdent entryTy entryExpr
            spec =
              { mainModule: backendMod.name
              , fieldOps: map (\f -> { psName: f.field, assocOp: toWgslFoldOp f.op }) fieldOps
              , mapFn: ctx.entryQual
              , hasParams: cap.hasParams
              }
        case Kernel.tryCompileRecordRangeFoldKernel Kernel.defaultKernelOptions spec ctx.rawTypes emptyNewtypeInfo ctx.modules of
          Left _ -> Nothing
          Right art ->
            if not (verifyParamsStructLayout cap art) then Nothing
            else
              let kernelId = "gpu_" <> String.take 16 (Bin.sha256Utf8 art.wgsl)
                  minLen = gpuMinLenForCost plan.estimatedOps art.cost.estimatedOps
              in Just
                { kernelId
                , wgsl: art.wgsl
                , wgSize: art.workgroupSize
                , minLen
                , paramsSetup: cap.paramsSetup
                , paramsOpt: cap.paramsOpt
                }

-- | Fast check used in `EmitFold` so heavy associative flat-`Int`-record folds over
-- | a virtual `range` go to `EmitFoldVirtual` (3-tier CPU/GPU) instead of `EmitFoldRecAcc`
-- | (which would materialize `Array.range` on the heap and stay single-threaded).
isHeavyFlatIntRecRangeFold
  :: ValueEnums
  -> String
  -> Map String ExprType
  -> Map String (Array (Tuple String ExprType))
  -> ReuseContext
  -> Map String String
  -> Map String ExprType
  -> Map String ExprType
  -> String
  -> String
  -> ExprType
  -> NeutralExpr
  -> NeutralExpr
  -> Boolean
isHeavyFlatIntRecRangeFold valueEnums currentMod aritiesMap globalClassFields cleanedReuse renames bound loopBound accParam elParam accTy arr body =
  let
    isRangeProd = case stripCodegenWrappers arr of
      NeutralExpr (UncurriedApp pFn [ _, _ ]) ->
        directCallName currentMod pFn == Just "Data_Array_rangeImpl"
          || case arrayIntrinsicCall currentMod false pFn [ arr, arr ] of
               Just (EnumFromToIntArray _ _) -> true
               _ -> false
      NeutralExpr (App pFn pArgs)
        | [ a0, a1 ] <- NonEmptyArray.toArray pArgs ->
            directCallName currentMod pFn == Just "Data_Array_range"
              || case arrayIntrinsicCall currentMod false pFn [ a0, a1 ] of
                   Just (EnumFromToIntArray _ _) -> true
                   _ -> false
      _ -> false
  in
    if not isRangeProd then false
    else isJust do
      sortedFields <- matchFlatIntRecordFields accTy
      _ <- resolveFlatIntRecStruct cleanedReuse renames accTy sortedFields
      matched <- matchAssocIntRecordFold currentMod aritiesMap globalClassFields loopBound accParam accTy sortedFields body
      plan <- analyzeParBody valueEnums currentMod cleanedReuse bound [ elParam ] ParFold matched.elemRecExpr
      if plan.hasLoop || plan.estimatedOps >= 16 then Just unit else Nothing

-- | Emit 3-tier (1c -> N-core CPU -> Metal GPU) routing for associative `foldl`
-- | over `range lo hi` accumulating into a flat closed `Int` record (`1 <= K <= 16`).
tryEmitFlatIntRecRangeFold
  :: { emitExpr :: EmitExprFn
     , renames :: Map String String
     , valueEnums :: ValueEnums
     , currentMod :: String
     , allZeroArity :: Set String
     , cleanedReuse :: ReuseContext
     , aritiesMap :: Map String ExprType
     , globalClassFields :: Map String (Array (Tuple String ExprType))
     , bound :: Map String ExprType
     , loopBound :: Map String ExprType
     , loopAlive :: Set String
     , accParam :: String
     , elParam :: String
     , accTy :: ExprType
     , bidir :: Boolean
     , elBind64 :: String
     , body :: NeutralExpr
     , loopBody :: String
     }
  -> Maybe String
tryEmitFlatIntRecRangeFold c = do
  sortedFields <- matchFlatIntRecordFields c.accTy
  rec <- resolveFlatIntRecStruct c.cleanedReuse c.renames c.accTy sortedFields
  matched <- matchAssocIntRecordFold c.currentMod c.aritiesMap c.globalClassFields c.loopBound c.accParam c.accTy sortedFields c.body
  plan <- analyzeParBody c.valueEnums c.currentMod c.cleanedReuse c.bound [ c.elParam ] ParFold matched.elemRecExpr
  let
    k = Array.length sortedFields
    pReuse = enterClosureScope [ c.accParam, c.elParam ] c.cleanedReuse
    pAlive = Set.union c.loopAlive (Set.delete c.elParam (freeVariables matched.elemRecExpr))
    pRaw = c.emitExpr c.renames c.valueEnums c.currentMod c.allZeroArity pReuse Nothing c.aritiesMap c.globalClassFields c.loopBound pAlive false matched.elemRecExpr
    pBoxed = boxUnbox c.renames c.valueEnums c.globalClassFields c.currentMod Any (inferTypeExpr c.currentMod c.aritiesMap c.globalClassFields c.loopBound matched.elemRecExpr) pRaw
    pArrExpr = emitReadFlatIntRecToArr c.renames rec pBoxed
    combineBody = "[" <> String.joinWith ", " (Array.mapWithIndex (\j f -> foldAssocElemCombineRust f.op j) matched.fieldOps) <> "]"
    bidirStr = if c.bidir then "true" else "false"
    lenExpr =
      if c.bidir then
        "if __rf_lo <= __rf_hi { (__rf_hi as i128 - __rf_lo as i128 + 1) as u64 } else { (__rf_lo as i128 - __rf_hi as i128 + 1) as u64 }"
      else
        "if __rf_lo <= __rf_hi { (__rf_hi as i128 - __rf_lo as i128 + 1) as u64 } else { 0u64 }"
    gpuMb = tryPlanGpuFoldRangeIntRec c.currentMod c.aritiesMap c.cleanedReuse c.bound plan c.accTy matched.fieldOps c.elParam matched.elemRecExpr
    outerMinLen = min plan.minLen (maybe plan.minLen _.minLen gpuMb)
    cpuArm =
      "            if __rf_par_len >= " <> show plan.minLen <> "u64 {\n"
        <> "                let __par_out = purust_core::purust_par::par_foldl_range_arr::<" <> show k <> ", _, _>(__rf_lo, __rf_hi, " <> bidirStr <> ", __init_arr, " <> show plan.minChunk <> "usize, |__rf_i: i64| -> [i32; " <> show k <> "] {\n"
        <> c.elBind64 <> "                    " <> pArrExpr <> "\n"
        <> "                }, |__pa: [i32; " <> show k <> "], __pb: [i32; " <> show k <> "]| " <> combineBody <> ");\n"
        <> "                __fl_acc = " <> emitBuildFlatIntRec c.renames rec (\i -> "__par_out[" <> show i <> "]") <> ";\n"
        <> "            } else {\n"
        <> c.loopBody
        <> "            }\n"
    dispatched = case gpuMb of
      Nothing -> cpuArm
      Just g ->
        let
          opTags = String.joinWith ", " (map (\f -> show (foldAssocOpTag f.op) <> "u8") matched.fieldOps)
        in
          "            let __gpu_res: std::option::Option<std::vec::Vec<i32>> = if __rf_par_len >= " <> show g.minLen <> "u64 {\n"
            <> "                const __GPU_WGSL: &str = " <> rustRawWgsl g.wgsl <> ";\n"
            <> "                " <> g.paramsSetup
            <> "                purust_gpu::try_fold_range_i32_vec(" <> show g.kernelId <> ", __GPU_WGSL, " <> show g.wgSize <> "u32, __rf_lo, __rf_hi, " <> bidirStr <> ", " <> g.paramsOpt <> ", &__init_arr[..], &[" <> opTags <> "])\n"
            <> "            } else { std::option::Option::None };\n"
            <> "            if let std::option::Option::Some(__gv) = __gpu_res {\n"
            <> "                __fl_acc = " <> emitBuildFlatIntRec c.renames rec (\i -> "__gv[" <> show i <> "]") <> ";\n"
            <> "            } else {\n"
            <> cpuArm
            <> "            }\n"
  Just $
    "    let __rf_par_len: u64 = " <> lenExpr <> ";\n"
      <> "    if __rf_par_len >= " <> show outerMinLen <> "u64 {\n"
      <> "        if let std::option::Option::Some(__init_arr) = " <> emitCheckedInitArrOpt c.renames rec "__fl_acc" <> " {\n"
      <> dispatched
      <> "        } else {\n"
      <> c.loopBody
      <> "        }\n"
      <> "    } else {\n"
      <> c.loopBody
      <> "    }\n"
