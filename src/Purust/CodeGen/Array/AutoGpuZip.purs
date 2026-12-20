-- | Phase 9.1 3-tier CPU/GPU routing for `Data.Array.zipWith` and fused
-- | `Data.Array.foldl op init (Data.Array.zipWith f a b)`.
module Purust.CodeGen.Array.AutoGpuZip
  ( GpuZipPlan
  , tryPlanGpuZipWith
  , tryPlanGpuZipFold
  , wrapGpu3TierZipWithI32
  , wrapGpu3TierZipWithBool
  , tryEmitZipFoldVirtual
  ) where

import Prelude

import Data.Array as Array
import Data.Array.NonEmpty as NonEmptyArray
import Data.Either (Either(..))
import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe, isJust)
import Data.Set (Set)
import Data.Set as Set
import Data.String as String
import Data.Tuple (Tuple(..))
import PureScript.Backend.Optimizer.CoreFn (ExprType(..), Ident(..))
import PureScript.Backend.Optimizer.Semantics (NeutralExpr(..))
import PureScript.Backend.Optimizer.Syntax (BackendSyntax(..), Level(..))
import Purust.Cache.Bin as Bin
import Purust.CodeGen.Array.AutoGpu (collectFreeLocals, gpuMinLenForCost, gpuWorthTrying, lookupBinder, prepareCaptures, rustRawWgsl, toWgslFoldOp, verifyParamsStructLayout)
import Purust.CodeGen.Array.AutoGpuClosure (buildClosureModulesAndTypes, hasLargeConstIntMulAcross)
import Purust.CodeGen.Array.AutoPar (FoldAssocOp, ParOpKind(..), ParPlan, analyzeParBody, foldAssocCombineRust, matchAssocIntFold, planFromCost)
import Purust.CodeGen.Array.ExplainRouting (explainFoldSite)
import Purust.CodeGen.Ir.Core (enterClosureScope, inferTypeExpr)
import Purust.CodeGen.TypeRepr (boxUnbox, directCallName, extractAllArgTypes, extractDirectAbsParams, freeVariables, localVarName, stripCodegenWrappers, unwrapType)
import Purust.CodeGen.Types (EmitExprFn, ReuseContext)
import Purust.DataLayout (ValueEnums)
import Purwgsl.Kernel as Kernel

type GpuZipPlan =
  { kernelId :: String
  , wgsl :: String
  , wgSize :: Int
  , minLen :: Int
  , paramsSetup :: String
  , paramsOpt :: String
  }

residentZipMinLen :: Int
residentZipMinLen = 1024

-- | Attempt to plan a WGSL compute kernel for `Data.Array.zipWith` (`Int -> Int -> Int|Boolean`).
tryPlanGpuZipWith
  :: String
  -> Map String ExprType
  -> ReuseContext
  -> Map String ExprType
  -> ParPlan
  -> String
  -> String
  -> ExprType
  -> ExprType
  -> ExprType
  -> NeutralExpr
  -> Maybe GpuZipPlan
tryPlanGpuZipWith currentMod aritiesMap reuseContext bound plan p0 p1 t0 t1 outTy0 body
  | isJust reuseContext.activeArena || isJust reuseContext.activeScopedEnv = Nothing
  | not (gpuWorthTrying plan) = Nothing
  | otherwise = do
      backendMod <- reuseContext.gpuCtx
      let
        inA = unwrapType t0
        inB = unwrapType t1
        outTy = unwrapType outTy0
      if (inA /= Int && inA /= Any) || (inB /= Int && inB /= Any) || (outTy /= Int && outTy /= Boolean) then Nothing
      else if hasLargeConstIntMulAcross currentMod reuseContext.extGpuMods backendMod body then Nothing
      else do
        cap <- prepareCaptures reuseContext bound [ p0, p1 ] body
        let
          freeLocals = collectFreeLocals body
          b0 = lookupBinder freeLocals p0 (-93)
          b1 = lookupBinder freeLocals p1 (-94)
          bindersArr = cap.capBinders <> [ b0, b1 ]
          argTypes = cap.capTypes <> [ Int, Int ]
        bindersNe <- NonEmptyArray.fromArray bindersArr
        let
          entryTy = Func argTypes outTy
          entryExpr = NeutralExpr (Typed entryTy (NeutralExpr (Abs bindersNe (cap.wrapBody body))))
          entryIdent = Ident "__purust_gpu_zip_with"
        ctx <- buildClosureModulesAndTypes currentMod aritiesMap reuseContext.extGpuMods backendMod entryIdent entryTy entryExpr
        let
          spec =
            { mainModule: backendMod.name
            , targetFn: ctx.entryQual
            , hasParams: cap.hasParams
            }
        case Kernel.tryCompileZipWithKernel Kernel.defaultKernelOptions spec ctx.rawTypes ctx.newtypeInfo ctx.modules of
          Left _ -> Nothing
          Right art ->
            if not (verifyParamsStructLayout cap art) then Nothing
            else
              let
                kernelId = "gpu_" <> String.take 16 (Bin.sha256Utf8 art.wgsl)
                minLen = gpuMinLenForCost plan.estimatedOps art.cost.estimatedOps
              in
                Just
                  { kernelId
                  , wgsl: art.wgsl
                  , wgSize: art.workgroupSize
                  , minLen
                  , paramsSetup: cap.paramsSetup
                  , paramsOpt: cap.paramsOpt
                  }

-- | Attempt to plan a fused WGSL workgroup tree-reduction kernel for
-- | `foldl assocOp init (zipWith f a b)`.
tryPlanGpuZipFold
  :: String
  -> Map String ExprType
  -> ReuseContext
  -> Map String ExprType
  -> ParPlan
  -> FoldAssocOp
  -> String
  -> String
  -> ExprType
  -> ExprType
  -> NeutralExpr
  -> Maybe GpuZipPlan
tryPlanGpuZipFold currentMod aritiesMap reuseContext bound plan assocOp p0 p1 t0 t1 body
  | isJust reuseContext.activeArena || isJust reuseContext.activeScopedEnv = Nothing
  | not (gpuWorthTrying plan) = Nothing
  | otherwise = do
      backendMod <- reuseContext.gpuCtx
      let
        inA = unwrapType t0
        inB = unwrapType t1
      if (inA /= Int && inA /= Any) || (inB /= Int && inB /= Any) then Nothing
      else if hasLargeConstIntMulAcross currentMod reuseContext.extGpuMods backendMod body then Nothing
      else do
        cap <- prepareCaptures reuseContext bound [ p0, p1 ] body
        let
          freeLocals = collectFreeLocals body
          b0 = lookupBinder freeLocals p0 (-93)
          b1 = lookupBinder freeLocals p1 (-94)
          bindersArr = cap.capBinders <> [ b0, b1 ]
          argTypes = cap.capTypes <> [ Int, Int ]
        bindersNe <- NonEmptyArray.fromArray bindersArr
        let
          entryTy = Func argTypes Int
          entryExpr = NeutralExpr (Typed entryTy (NeutralExpr (Abs bindersNe (cap.wrapBody body))))
          entryIdent = Ident "__purust_gpu_zip_fold"
        ctx <- buildClosureModulesAndTypes currentMod aritiesMap reuseContext.extGpuMods backendMod entryIdent entryTy entryExpr
        let
          spec =
            { mainModule: backendMod.name
            , assocOp: toWgslFoldOp assocOp
            , mapFn: ctx.entryQual
            , hasParams: cap.hasParams
            }
        case Kernel.tryCompileZipFoldKernel Kernel.defaultKernelOptions spec ctx.rawTypes ctx.newtypeInfo ctx.modules of
          Left _ -> Nothing
          Right art ->
            if not (verifyParamsStructLayout cap art) then Nothing
            else
              let
                kernelId = "gpu_" <> String.take 16 (Bin.sha256Utf8 art.wgsl)
                minLen = gpuMinLenForCost plan.estimatedOps art.cost.estimatedOps
              in
                Just
                  { kernelId
                  , wgsl: art.wgsl
                  , wgSize: art.workgroupSize
                  , minLen
                  , paramsSetup: cap.paramsSetup
                  , paramsOpt: cap.paramsOpt
                  }

zipGpuGuard :: Int -> String -> String -> String -> String
zipGpuGuard minLen nVar aVar bVar =
  "(" <> nVar <> " >= purust_gpu::effective_gpu_min_len(" <> show minLen <> "usize, true) || (" <> nVar <> " >= " <> show residentZipMinLen
    <> "usize && purust_gpu::either_is_gpu_resident(&" <> aVar <> ", &" <> bVar <> ")))"

wrapGpu3TierZipWithI32 :: GpuZipPlan -> String -> String -> String -> String -> String
wrapGpu3TierZipWithI32 g nVar aVar bVar fallbackExpr =
  "{\n"
    <> "    let __gpu_res: std::option::Option<crate::UnknownType> = if " <> zipGpuGuard g.minLen nVar aVar bVar <> " {\n"
    <> "        const __GPU_WGSL: &str = " <> rustRawWgsl g.wgsl <> ";\n"
    <> "        " <> g.paramsSetup
    <> "        purust_gpu::try_zip_with_i32_resident(" <> show g.kernelId <> ", __GPU_WGSL, " <> show g.wgSize <> "u32, &" <> aVar <> ", &" <> bVar <> ", " <> g.paramsOpt <> ")\n"
    <> "    } else { std::option::Option::None };\n"
    <> "    if let std::option::Option::Some(__gpu_v) = __gpu_res { __gpu_v } else {\n"
    <> fallbackExpr <> "\n"
    <> "    }\n}"

wrapGpu3TierZipWithBool :: GpuZipPlan -> String -> String -> String -> String -> String
wrapGpu3TierZipWithBool g nVar aVar bVar fallbackExpr =
  "{\n"
    <> "    let __gpu_res: std::option::Option<crate::UnknownType> = if " <> zipGpuGuard g.minLen nVar aVar bVar <> " {\n"
    <> "        const __GPU_WGSL: &str = " <> rustRawWgsl g.wgsl <> ";\n"
    <> "        " <> g.paramsSetup
    <> "        purust_gpu::try_zip_with_i32_to_bool(" <> show g.kernelId <> ", __GPU_WGSL, " <> show g.wgSize <> "u32, &" <> aVar <> ", &" <> bVar <> ", " <> g.paramsOpt <> ").map(|__gv| crate::mk_array(__gv.into_iter().map(crate::mk_bool).collect()))\n"
    <> "    } else { std::option::Option::None };\n"
    <> "    if let std::option::Option::Some(__gpu_v) = __gpu_res { __gpu_v } else {\n"
    <> fallbackExpr <> "\n"
    <> "    }\n}"

etaExpandZipFn :: String -> Map String ExprType -> NeutralExpr -> Maybe NeutralExpr
etaExpandZipFn currentMod aritiesMap f
  | isJust (extractDirectAbsParams 2 f) = Just f
  | Just _ <- directCallName currentMod f =
      let p0Id = Just (Ident "__purust_zf_el0")
          p1Id = Just (Ident "__purust_zf_el1")
          p0Lvl = Level (-95)
          p1Lvl = Level (-96)
          eta = NeutralExpr (Abs (NonEmptyArray.cons' (Tuple p0Id p0Lvl) [ Tuple p1Id p1Lvl ])
            (NeutralExpr (App f (NonEmptyArray.cons' (NeutralExpr (Local p0Id p0Lvl)) [ NeutralExpr (Local p1Id p1Lvl) ]))))
      in Just case f of
        NeutralExpr (Typed ty _) -> NeutralExpr (Typed ty eta)
        _ -> eta
  | NeutralExpr (App g pArgs) <- stripCodegenWrappers f
  , Just gName <- directCallName currentMod g
  , Just gTy <- Map.lookup gName aritiesMap
  , Array.length (extractAllArgTypes gTy) == NonEmptyArray.length pArgs + 2 =
      let p0Id = Just (Ident "__purust_zf_el0")
          p1Id = Just (Ident "__purust_zf_el1")
          p0Lvl = Level (-95)
          p1Lvl = Level (-96)
          fullArgs = NonEmptyArray.snoc (NonEmptyArray.snoc pArgs (NeutralExpr (Local p0Id p0Lvl))) (NeutralExpr (Local p1Id p1Lvl))
          eta = NeutralExpr (Abs (NonEmptyArray.cons' (Tuple p0Id p0Lvl) [ Tuple p1Id p1Lvl ])
            (NeutralExpr (App g fullArgs)))
      in Just case f of
        NeutralExpr (Typed ty _) -> NeutralExpr (Typed ty eta)
        _ -> eta
  | otherwise = Nothing

matchZipWithProd :: String -> Map String ExprType -> NeutralExpr -> Maybe { fn :: NeutralExpr, xs :: NeutralExpr, ys :: NeutralExpr }
matchZipWithProd currentMod aritiesMap e = case stripCodegenWrappers e of
  NeutralExpr (App fn args)
    | (directCallName currentMod fn == Just "Data_Array_zipWith" || directCallName currentMod fn == Just "Data_Array_zipWithImpl")
    , [ f, xs, ys ] <- NonEmptyArray.toArray args
    , Just f' <- etaExpandZipFn currentMod aritiesMap f -> Just { fn: f', xs, ys }
  NeutralExpr (UncurriedApp fn [ f, xs, ys ])
    | (directCallName currentMod fn == Just "Data_Array_zipWith" || directCallName currentMod fn == Just "Data_Array_zipWithImpl")
    , Just f' <- etaExpandZipFn currentMod aritiesMap f -> Just { fn: f', xs, ys }
  _ -> Nothing

-- | Fuse `foldl op init (zipWith f a b)` across 3 tiers (1c -> 14c CPU -> Metal GPU)
-- | with zero intermediate array allocation and zero-copy resident VRAM inputs.
tryEmitZipFoldVirtual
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
     , alive :: Set String
     , loopAlive :: Set String
     , isRight :: Boolean
     , accParam :: String
     , elParam :: String
     , accTy :: ExprType
     , accTyStr :: String
     , elTy :: ExprType
     , initCode :: String
     , fExpr :: NeutralExpr
     , body :: NeutralExpr
     , arr :: NeutralExpr
     , bindAcc :: String
     , mkStepBody :: Unit -> String
     , boxToWithAlive :: ExprType -> Map String ExprType -> Set String -> NeutralExpr -> String
     }
  -> Maybe String
tryEmitZipFoldVirtual c
  | c.isRight = Nothing
  | otherwise = do
      zp <- matchZipWithProd c.currentMod c.aritiesMap c.arr
      Tuple ps zBody <- extractDirectAbsParams 2 zp.fn
      p0 <- Array.index ps 0
      p1 <- Array.index ps 1
      _ <- if p0 /= "_" && p0 == p1 then Nothing else Just unit
      let
        zArgTys = extractAllArgTypes (inferTypeExpr c.currentMod c.aritiesMap c.globalClassFields c.bound zp.fn)
        t0 = fromMaybe Any (Array.index zArgTys 0)
        t1 = fromMaybe Any (Array.index zArgTys 1)
        bothInt = (unwrapType t0 == Int || unwrapType t0 == Any) && (unwrapType t1 == Int || unwrapType t1 == Any)
        bothNum = (unwrapType t0 == Number || unwrapType t0 == Any) && (unwrapType t1 == Number || unwrapType t1 == Any)
        zBound0 = if p0 /= "_" then Map.insert p0 t0 c.bound else c.bound
        zBound = if p1 /= "_" then Map.insert p1 t1 zBound0 else zBound0
        zFvs = Set.delete p0 (Set.delete p1 (freeVariables zBody))
        foldFvs = Set.union c.alive (freeVariables c.fExpr)
        xsCode = c.boxToWithAlive Any c.bound (Set.unions [ foldFvs, zFvs, freeVariables zp.ys ]) zp.xs
        ysCode = c.boxToWithAlive Any c.bound (Set.union foldFvs zFvs) zp.ys
        zRaw = c.emitExpr c.renames c.valueEnums c.currentMod c.allZeroArity c.cleanedReuse Nothing c.aritiesMap c.globalClassFields zBound (Set.union foldFvs zFvs) false zBody
        zValExpr = boxUnbox c.renames c.valueEnums c.globalClassFields c.currentMod c.elTy (inferTypeExpr c.currentMod c.aritiesMap c.globalClassFields zBound zBody) zRaw
        bindP0Int = if p0 /= "_" then if unwrapType t0 == Int then "let mut " <> p0 <> ": i64 = __zf_x; " else "let mut " <> p0 <> " = " <> boxUnbox c.renames c.valueEnums c.globalClassFields c.currentMod t0 Any "crate::mk_int(__zf_x)" <> "; " else ""
        bindP1Int = if p1 /= "_" then if unwrapType t1 == Int then "let mut " <> p1 <> ": i64 = __zf_y; " else "let mut " <> p1 <> " = " <> boxUnbox c.renames c.valueEnums c.globalClassFields c.currentMod t1 Any "crate::mk_int(__zf_y)" <> "; " else ""
        bindP0Num = if p0 /= "_" then if unwrapType t0 == Number then "let mut " <> p0 <> ": f64 = __zf_x; " else "let mut " <> p0 <> " = " <> boxUnbox c.renames c.valueEnums c.globalClassFields c.currentMod t0 Any "crate::mk_number(__zf_x)" <> "; " else ""
        bindP1Num = if p1 /= "_" then if unwrapType t1 == Number then "let mut " <> p1 <> ": f64 = __zf_y; " else "let mut " <> p1 <> " = " <> boxUnbox c.renames c.valueEnums c.globalClassFields c.currentMod t1 Any "crate::mk_number(__zf_y)" <> "; " else ""
        bindP0Gen = if p0 /= "_" then "let mut " <> p0 <> " = " <> boxUnbox c.renames c.valueEnums c.globalClassFields c.currentMod t0 Any "__zf_a.array_get(__zf_i)" <> "; " else ""
        bindP1Gen = if p1 /= "_" then "let mut " <> p1 <> " = " <> boxUnbox c.renames c.valueEnums c.globalClassFields c.currentMod t1 Any "__zf_b.array_get(__zf_i)" <> "; " else ""
        elBindFrom b0 b1 =
          if c.elParam /= "_" then "            let mut " <> c.elParam <> " = { " <> b0 <> b1 <> zValExpr <> " };\n"
          else "            drop({ " <> b0 <> b1 <> zValExpr <> " });\n"
        stepExpr = c.mkStepBody unit
        seqI32 = "            for (&__zf_x32, &__zf_y32) in __zf_ai[..__zf_n].iter().zip(__zf_bi[..__zf_n].iter()) {\n                let __zf_x: i64 = __zf_x32 as i64;\n                let __zf_y: i64 = __zf_y32 as i64;\n" <> elBindFrom bindP0Int bindP1Int <> c.bindAcc <> "                __fl_acc = " <> stepExpr <> ";\n            }"
        seqI64 = "            for (&__zf_x, &__zf_y) in __zf_ai[..__zf_n].iter().zip(__zf_bi[..__zf_n].iter()) {\n" <> elBindFrom bindP0Int bindP1Int <> c.bindAcc <> "                __fl_acc = " <> stepExpr <> ";\n            }"
        seqNum = "            for (&__zf_x, &__zf_y) in __zf_an[..__zf_n].iter().zip(__zf_bn[..__zf_n].iter()) {\n" <> elBindFrom bindP0Num bindP1Num <> c.bindAcc <> "                __fl_acc = " <> stepExpr <> ";\n            }"
        seqGen = "            for __zf_i in 0..__zf_n {\n" <> elBindFrom bindP0Gen bindP1Gen <> c.bindAcc <> "                __fl_acc = " <> stepExpr <> ";\n            }"
        fusedParMb =
          if unwrapType c.accTy == Int then
            matchAssocIntFold c.currentMod c.accParam c.body >>= \m ->
              analyzeParBody c.valueEnums c.currentMod c.cleanedReuse c.bound [ p0, p1 ] ParFold zBody >>= \zPlan ->
                analyzeParBody c.valueEnums c.currentMod c.cleanedReuse c.loopBound [ c.elParam ] ParFold m.elemExpr <#> \ePlan ->
                  let
                    plan = planFromCost ParFold (zPlan.estimatedOps + ePlan.estimatedOps) (zPlan.hasLoop || ePlan.hasLoop)
                    pzReuse = enterClosureScope [ p0, p1 ] c.cleanedReuse
                    pzRaw = c.emitExpr c.renames c.valueEnums c.currentMod c.allZeroArity pzReuse Nothing c.aritiesMap c.globalClassFields zBound (Set.union foldFvs zFvs) false zBody
                    pzVal = boxUnbox c.renames c.valueEnums c.globalClassFields c.currentMod c.elTy (inferTypeExpr c.currentMod c.aritiesMap c.globalClassFields zBound zBody) pzRaw
                    peReuse = enterClosureScope [ c.accParam, c.elParam ] c.cleanedReuse
                    peRaw = c.emitExpr c.renames c.valueEnums c.currentMod c.allZeroArity peReuse Nothing c.aritiesMap c.globalClassFields c.loopBound (Set.union c.loopAlive (Set.delete c.elParam (freeVariables m.elemExpr))) false m.elemExpr
                    peExpr = "(" <> boxUnbox c.renames c.valueEnums c.globalClassFields c.currentMod Int (inferTypeExpr c.currentMod c.aritiesMap c.globalClassFields c.loopBound m.elemExpr) peRaw <> ") as i32"
                    mkParStep b0 b1 =
                      (if c.elParam /= "_" then "                    let mut " <> c.elParam <> " = { " <> b0 <> b1 <> pzVal <> " };\n" else "                    drop({ " <> b0 <> b1 <> pzVal <> " });\n")
                        <> "                    " <> peExpr
                  in { plan, op: m.op, elemExpr: m.elemExpr, mkParStep }
          else Nothing
        gpuZipFoldMb = fusedParMb >>= \fp ->
          if bothInt && localVarName fp.elemExpr == Just c.elParam && unwrapType c.elTy == Int then
            tryPlanGpuZipFold c.currentMod c.aritiesMap c.cleanedReuse c.bound fp.plan fp.op p0 p1 t0 t1 zBody <#> \g -> { g, fp }
          else Nothing
        cpuArmI32 = case fusedParMb of
          Just fp ->
            let comb = foldAssocCombineRust fp.op
            in "            if __zf_n >= " <> show fp.plan.minLen <> "usize && ((__fl_acc as i32) as i64) == __fl_acc {\n"
                 <> "                let __zf_idx_sl = &__zf_ai[..__zf_n];\n"
                 <> "                let __zf_b_sl = &__zf_bi[..__zf_n];\n"
                 <> "                __fl_acc = purust_core::purust_par::par_foldl_i32_slice(__zf_idx_sl, __fl_acc as i32, " <> show fp.plan.minChunk <> "usize, |__zf_i, &__zf_x32| {\n"
                 <> "                    let __zf_x: i64 = __zf_x32 as i64;\n"
                 <> "                    let __zf_y: i64 = __zf_b_sl[__zf_i] as i64;\n"
                 <> fp.mkParStep bindP0Int bindP1Int <> "\n"
                 <> "                }, " <> comb <> ") as i64;\n"
                 <> "            } else {\n" <> seqI32 <> "\n            }"
          Nothing -> seqI32
        cpuArmI64 = case fusedParMb of
          Just fp ->
            let comb = foldAssocCombineRust fp.op
            in "            if __zf_n >= " <> show fp.plan.minLen <> "usize && ((__fl_acc as i32) as i64) == __fl_acc {\n"
                 <> "                let __zf_idx_sl = &__zf_ai[..__zf_n];\n"
                 <> "                let __zf_b_sl = &__zf_bi[..__zf_n];\n"
                 <> "                __fl_acc = purust_core::purust_par::par_foldl_i32_slice(__zf_idx_sl, __fl_acc as i32, " <> show fp.plan.minChunk <> "usize, |__zf_i, &__zf_x| {\n"
                 <> "                    let __zf_y: i64 = __zf_b_sl[__zf_i];\n"
                 <> fp.mkParStep bindP0Int bindP1Int <> "\n"
                 <> "                }, " <> comb <> ") as i64;\n"
                 <> "            } else {\n" <> seqI64 <> "\n            }"
          Nothing -> seqI64
        cpuArmNum = case fusedParMb of
          Just fp ->
            let comb = foldAssocCombineRust fp.op
            in "            if __zf_n >= " <> show fp.plan.minLen <> "usize && ((__fl_acc as i32) as i64) == __fl_acc {\n"
                 <> "                let __zf_idx_sl = &__zf_an[..__zf_n];\n"
                 <> "                let __zf_b_sl = &__zf_bn[..__zf_n];\n"
                 <> "                __fl_acc = purust_core::purust_par::par_foldl_i32_slice(__zf_idx_sl, __fl_acc as i32, " <> show fp.plan.minChunk <> "usize, |__zf_i, &__zf_x| {\n"
                 <> "                    let __zf_y: i64 = __zf_b_sl[__zf_i];\n"
                 <> fp.mkParStep bindP0Num bindP1Num <> "\n"
                 <> "                }, " <> comb <> ") as i64;\n"
                 <> "            } else {\n" <> seqNum <> "\n            }"
          Nothing -> seqNum
        cpuMatch =
          "    match (purust_core::IntItemsRef::from(&__zf_a), purust_core::IntItemsRef::from(&__zf_b)) {\n"
            <> (if bothInt then
                  "        (purust_core::IntItemsRef::Ints32(__zf_ai), purust_core::IntItemsRef::Ints32(__zf_bi)) => {\n" <> cpuArmI32 <> "\n        }\n"
                  <> "        (purust_core::IntItemsRef::Ints(__zf_ai), purust_core::IntItemsRef::Ints(__zf_bi)) => {\n" <> cpuArmI64 <> "\n        }\n"
                else "")
            <> (if bothNum then
                  "        (purust_core::IntItemsRef::Numbers(__zf_an), purust_core::IntItemsRef::Numbers(__zf_bn)) => {\n" <> cpuArmNum <> "\n        }\n"
                else "")
            <> "        _ => {\n" <> seqGen <> "\n        }\n    }\n"
        bodyWithGpu = case gpuZipFoldMb of
          Nothing -> cpuMatch
          Just { g, fp } ->
            let comb = foldAssocCombineRust fp.op
            in "    let __gpu_zf: std::option::Option<i32> = if " <> zipGpuGuard g.minLen "__zf_n" "__zf_a" "__zf_b" <> " && ((__fl_acc as i32) as i64) == __fl_acc {\n"
                 <> "        const __GPU_WGSL: &str = " <> rustRawWgsl g.wgsl <> ";\n"
                 <> "        " <> g.paramsSetup
                 <> "        purust_gpu::try_zip_fold_i32(" <> show g.kernelId <> ", __GPU_WGSL, " <> show g.wgSize <> "u32, __fl_acc as i32, &__zf_a, &__zf_b, " <> g.paramsOpt <> ", " <> comb <> ")\n"
                 <> "    } else { std::option::Option::None };\n"
                 <> "    if let std::option::Option::Some(__gv) = __gpu_zf {\n"
                 <> "        __fl_acc = __gv as i64;\n"
                 <> "    } else {\n" <> cpuMatch <> "    }\n"
      Just $ explainFoldSite c.valueEnums c.currentMod c.cleanedReuse c.bound false c.accTy t0 [ p0, p1 ] zBody (map _.plan fusedParMb) (map (_.g >>> _.minLen) gpuZipFoldMb) $
        "{\n    let mut __fl_acc: " <> c.accTyStr <> " = " <> c.initCode <> ";\n"
          <> "    let __zf_a = " <> xsCode <> ";\n"
          <> "    let __zf_b = " <> ysCode <> ";\n"
          <> "    let __zf_n = __zf_a.array_len().min(__zf_b.array_len());\n"
          <> bodyWithGpu
          <> "    __fl_acc\n}"
