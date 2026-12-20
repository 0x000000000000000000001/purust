-- | Phase 6.1 & 6.2 GPU/CPU codegen: zero-upload `map[WithIndex] f (range lo hi)`
-- | and read-only `Array Int` storage-buffer captures (0..4, with zero-copy 4A VRAM reuse).
module Purust.CodeGen.Array.AutoGpuCaps
  ( GpuMapCapsPlan
  , matchRangeProd
  , tryPlanGpuMapWithCaps
  , tryPlanGpuRangeMap
  , wrapGpu3TierMapI32WithCaps
  , wrapGpuResidentMapI32OptWithCaps
  , wrapGpuResidentMapI32NativeWithCaps
  , wrapGpu3TierMapI32ToBoolWithCaps
  , tryEmitMapRange
  ) where

import Prelude

import Data.Array as Array
import Data.Array.NonEmpty as NonEmptyArray
import Data.Either (Either(..))
import Data.Foldable (foldl, foldr)
import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe, isJust, isNothing, maybe)
import Data.Set (Set)
import Data.Set as Set
import Data.String as String
import Data.Tuple (Tuple(..))
import PureScript.Backend.Optimizer.CoreFn (ExprType(..), Ident(..), Literal(..))
import PureScript.Backend.Optimizer.Semantics (NeutralExpr(..))
import PureScript.Backend.Optimizer.Syntax (BackendAccessor(..), BackendSyntax(..), Level(..))
import Purust.Cache.Bin as Bin
import Purust.CodeGen.Array.AutoGpu (collectFreeLocals, gpuMinLenForCost, lookupBinder, rustRawWgsl)
import Purust.CodeGen.Array.AutoGpuClosure (buildClosureModulesAndTypes, hasLargeConstIntMulAcross)
import Purust.CodeGen.Array.AutoGpuFloat (tryPlanGpuRangeMapFloat, wrapGpu3TierRangeMapFloat)
import Purust.CodeGen.Array.AutoGpuRecords (emitBuildFlatIntRec, emitReadFlatIntRecToArr, matchFlatIntRecordFields, resolveFlatIntRecStruct, resolveOutRecWordIdxs)
import Purust.CodeGen.Array.AutoGpuTile (tryEmitTiledMatMulRange, tryExpandReadOnlyArrHelper)
import Purust.CodeGen.Array.AutoGpuWords (tryPlanRangeMapWords)
import Purust.CodeGen.Array.FlatRecords (resolveFlatRec)
import Purust.CodeGen.Array.ExplainRouting (explainRangeMapSite)
import Purust.CodeGen.Array.AutoPar (ParOpKind(..), ParPlan, hasSpecialLocalCapture, hasSpecialLocalCaptureExceptSlices, parOutKind)
import Purust.CodeGen.Array.AutoParCaps (analyzeParBodyWithCaps, applyParSliceCaps, wrapParMapRange)
import Purust.CodeGen.Array.IntSliceCaps (onlyUsedAsIntArraySlice)
import Purust.CodeGen.Ir.Core (enterClosureScope, inferTypeExpr, shadowReuseVars)
import Purust.CodeGen.TypeRepr (arrayIntrinsicCall, boxUnbox, directCallName, freeVariables, stripCodegenWrappers, unwrapType)
import Purust.CodeGen.TypeRepr.Render (float32ExprType, isFloat32Type)
import Purust.CodeGen.Types (ArrayIntrinsic(..), EmitExprFn, LoopContext, ReuseContext, UnboxedRetKind(..))
import Purust.DataLayout (ValueEnums)
import Purwgsl.Kernel as Kernel

type GpuMapCapsPlan =
  { kernelId :: String
  , wgsl :: String
  , wgSize :: Int
  , minLen :: Int
  , paramsSetup :: String
  , paramsOpt :: String
  , arrayCapRefExprs :: Array String
  , outRecWords :: Maybe { outWords :: Int, fieldWordIdxs :: Array Int }
  }

type PreparedCapsWithArrays =
  { hasParams :: Boolean
  , capBinders :: Array (Tuple (Maybe Ident) Level)
  , capTypes :: Array ExprType
  , arrayCapRefExprs :: Array String
  , wrapBody :: NeutralExpr -> NeutralExpr
  , paramsSetup :: String
  , paramsOpt :: String
  , expectedStructSize :: Maybe Int
  , expectedFieldNames :: Array String
  }

-- | Resident-stay minimum length: when an input or captured `Array Int` is already a 4A
-- | `GpuResidentI32` in VRAM, staying on GPU avoids a full GPU sync + host readback.
-- | Tiny tails (`< 1024`, <= 4 KB) finish faster on 1-core CPU.
residentMinLen :: Int
residentMinLen = 1024

-- | Fast gate: 0-capture kernels use the exact Phase 3 threshold (`hasLoop || ops >= 32`)
-- | so simple scalar maps (`_ + 1`) never trigger `wgpu`. Kernels with 1..4 read-only
-- | `Array Int` captures (stencils, LUTs, MatMul, tree levels) allow `ops >= 12`.
gpuWorthTryingWithCaps :: ParPlan -> Int -> Boolean
gpuWorthTryingWithCaps plan capCount =
  if capCount == 0 then plan.hasLoop || plan.estimatedOps >= 32
  else plan.hasLoop || plan.estimatedOps >= 12

pad2 :: Int -> String
pad2 n = if n < 10 then "p0" <> show n else "p" <> show n

-- | Match `Array.range lo hi`, `Data.Array.rangeImpl lo hi`, or `enumFromTo lo hi`.
matchRangeProd :: String -> NeutralExpr -> Maybe { lo :: NeutralExpr, hi :: NeutralExpr, bidir :: Boolean }
matchRangeProd currentMod e = case stripCodegenWrappers e of
  NeutralExpr (UncurriedApp pFn pArgs)
    | directCallName currentMod pFn == Just "Data_Array_rangeImpl", [ lo, hi ] <- pArgs ->
        Just { lo, hi, bidir: true }
  NeutralExpr (App pFn pArgs)
    | directCallName currentMod pFn == Just "Data_Array_range", [ lo, hi ] <- NonEmptyArray.toArray pArgs ->
        Just { lo, hi, bidir: true }
  NeutralExpr (App pFn pArgs) -> case arrayIntrinsicCall currentMod false pFn (NonEmptyArray.toArray pArgs) of
    Just (EnumFromToIntArray lo hi) -> Just { lo, hi, bidir: false }
    _ -> Nothing
  NeutralExpr (UncurriedApp pFn pArgs) -> case arrayIntrinsicCall currentMod false pFn pArgs of
    Just (EnumFromToIntArray lo hi) -> Just { lo, hi, bidir: false }
    _ -> Nothing
  _ -> Nothing

prepareCapturesWithArrays
  :: String
  -> ReuseContext
  -> Map String ExprType
  -> Array String
  -> NeutralExpr
  -> Maybe PreparedCapsWithArrays
prepareCapturesWithArrays currentMod reuseContext bound localParams body =
  let
    paramSet = Set.fromFoldable (Array.filter (_ /= "_") localParams)
    outerFvs = Array.sort (Array.fromFoldable (Set.difference (freeVariables body) paramSet))
    freeLocals = collectFreeLocals body
    classify acc nm = do
      st <- acc
      rawTy <- Map.lookup nm bound
      let uTy = unwrapType rawTy
      if (uTy == Int || uTy == Boolean) && not (hasSpecialLocalCapture reuseContext nm) then do
        Tuple mbId lvl <- Map.lookup nm freeLocals
        Just (st { scalars = Array.snoc st.scalars { name: nm, mbId, lvl, ty: uTy } })
      else case uTy of
        Array elTy
          | unwrapType elTy == Int
          , not (hasSpecialLocalCaptureExceptSlices reuseContext nm)
          , not (Set.member nm reuseContext.sliceOnlyIntVars)
          , onlyUsedAsIntArraySlice currentMod nm body -> do
              Tuple mbId lvl <- Map.lookup nm freeLocals
              Just (st { arrs = Array.snoc st.arrs { name: nm, mbId, lvl } })
        _ -> Nothing
  in case foldl classify (Just { scalars: [], arrs: [] }) outerFvs of
    Nothing -> Nothing
    Just { scalars, arrs }
      | Array.length scalars > 16 || Array.length arrs > 4 -> Nothing
      | otherwise ->
          let
            arrBinders = map (\a -> Tuple a.mbId a.lvl) arrs
            arrTypes = map (\_ -> Array Int) arrs
            arrRefExprs = map (\a -> if Set.member a.name reuseContext.borrowedRefValVars then a.name else "&" <> a.name) arrs
          in case scalars of
            [] -> Just
              { hasParams: false
              , capBinders: arrBinders
              , capTypes: arrTypes
              , arrayCapRefExprs: arrRefExprs
              , wrapBody: identity
              , paramsSetup: ""
              , paramsOpt: "std::option::Option::None"
              , expectedStructSize: Nothing
              , expectedFieldNames: []
              }
            [ c0 ] ->
              let
                wordExpr =
                  if c0.ty == Int then "(" <> c0.name <> " as i32).to_le_bytes()"
                  else "(if " <> c0.name <> " { 1u32 } else { 0u32 }).to_le_bytes()"
              in Just
                { hasParams: true
                , capBinders: Array.cons (Tuple c0.mbId c0.lvl) arrBinders
                , capTypes: Array.cons c0.ty arrTypes
                , arrayCapRefExprs: arrRefExprs
                , wrapBody: identity
                , paramsSetup: "let __gpu_p0 = " <> wordExpr <> ";\n"
                , paramsOpt: "std::option::Option::Some(&__gpu_p0[..])"
                , expectedStructSize: Nothing
                , expectedFieldNames: []
                }
            caps ->
              let
                k = Array.length caps
                pId = Just (Ident "__gpu_p")
                pLvl = Level (-90)
                fields = Array.mapWithIndex (\i c -> Tuple (pad2 i) c.ty) caps
                pRecTy = Record (Row fields Nothing)
                pRef = NeutralExpr (Typed pRecTy (NeutralExpr (Local pId pLvl)))
                indexed = Array.mapWithIndex (\i c -> { i, c }) caps
                wrapBody inner = foldr (\{ i, c } acc ->
                  let proj = NeutralExpr (Typed c.ty (NeutralExpr (Accessor pRef (GetProp (pad2 i)))))
                  in NeutralExpr (Let c.mbId c.lvl proj acc)
                ) inner indexed
                packLines = Array.mapWithIndex (\i c ->
                  let off = i * 4
                      wExpr =
                        if c.ty == Int then "(" <> c.name <> " as i32).to_le_bytes()"
                        else "(if " <> c.name <> " { 1u32 } else { 0u32 }).to_le_bytes()"
                  in "__gpu_pb[" <> show off <> ".." <> show (off + 4) <> "].copy_from_slice(&" <> wExpr <> ");\n"
                ) caps
              in Just
                { hasParams: true
                , capBinders: Array.cons (Tuple pId pLvl) arrBinders
                , capTypes: Array.cons pRecTy arrTypes
                , arrayCapRefExprs: arrRefExprs
                , wrapBody
                , paramsSetup: "let mut __gpu_pb = [0u8; " <> show (k * 4) <> "];\n" <> String.joinWith "" packLines
                , paramsOpt: "std::option::Option::Some(&__gpu_pb[..])"
                , expectedStructSize: Just (k * 4)
                , expectedFieldNames: Array.mapWithIndex (\i _ -> pad2 i) caps
                }

verifyCapsParamsLayout :: PreparedCapsWithArrays -> Kernel.KernelArtifact -> Boolean
verifyCapsParamsLayout cap art = case cap.expectedStructSize of
  Nothing -> true
  Just expectedSz -> case Map.lookup "KernelParams" art.layoutBundle.layouts of
    Nothing -> false
    Just st ->
      st.size == expectedSz
        && Array.length st.fields == Array.length cap.expectedFieldNames
        && Array.all (\(Tuple idx f) ->
            Array.index cap.expectedFieldNames idx == Just f.psName && f.offset == idx * 4
          ) (Array.mapWithIndex Tuple st.fields)

-- | Compile a `MapArray` / `mapWithIndex` body with 0..4 read-only `Array Int` captures
-- | into a bit-exact WGSL compute kernel.
tryPlanGpuMapWithCaps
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
  -> NeutralExpr
  -> Maybe GpuMapCapsPlan
tryPlanGpuMapWithCaps currentMod aritiesMap reuseContext bound plan withIndex idxParam elParam elTy0 outTy0 body
  | isJust reuseContext.activeArena || isJust reuseContext.activeScopedEnv = Nothing
  | otherwise = do
      backendMod <- reuseContext.gpuCtx
      let elTy = unwrapType elTy0
          outTy = unwrapType outTy0
          recFieldsMb = matchFlatIntRecordFields outTy
      if (elTy /= Int && elTy /= Boolean) || (outTy /= Int && outTy /= Boolean && isNothing recFieldsMb) then Nothing
      else if hasLargeConstIntMulAcross currentMod reuseContext.extGpuMods backendMod body then Nothing
      else do
        let localParams = if withIndex then [ idxParam, elParam ] else [ elParam ]
        cap <- prepareCapturesWithArrays currentMod reuseContext bound localParams body
        let capCount = Array.length cap.arrayCapRefExprs
        if not (gpuWorthTryingWithCaps plan capCount) then Nothing
        else do
          let freeLocals = collectFreeLocals body
              elBinder = lookupBinder freeLocals elParam (-91)
              idxBinder = lookupBinder freeLocals idxParam (-92)
              bindersArr = cap.capBinders <> (if withIndex then [ idxBinder, elBinder ] else [ elBinder ])
              argTypes = cap.capTypes <> (if withIndex then [ Int, elTy ] else [ elTy ])
          bindersNe <- NonEmptyArray.fromArray bindersArr
          let entryTy = Func argTypes outTy
              entryExpr = NeutralExpr (Typed entryTy (NeutralExpr (Abs bindersNe (cap.wrapBody body))))
              entryIdent = Ident "__purust_gpu_map"
          ctx <- buildClosureModulesAndTypes currentMod aritiesMap reuseContext.extGpuMods backendMod entryIdent entryTy entryExpr
          let spec =
                { mainModule: backendMod.name
                , targetFn: ctx.entryQual
                , withIndex
                , hasParams: cap.hasParams
                , arrayCapCount: capCount
                }
          case Kernel.tryCompileMapWithCapsKernel Kernel.defaultKernelOptions spec ctx.rawTypes ctx.newtypeInfo ctx.modules of
            Left _ -> Nothing
            Right art ->
              if not (verifyCapsParamsLayout cap art) then Nothing
              else do
                outRecWords <- case recFieldsMb of
                  Nothing -> Just Nothing
                  Just fields -> map (\idxs -> Just { outWords: Array.length fields, fieldWordIdxs: idxs }) (resolveOutRecWordIdxs fields art)
                let kernelId = "gpu_" <> String.take 16 (Bin.sha256Utf8 art.wgsl)
                    minLen = gpuMinLenForCost plan.estimatedOps art.cost.estimatedOps
                Just
                  { kernelId
                  , wgsl: art.wgsl
                  , wgSize: art.workgroupSize
                  , minLen
                  , paramsSetup: cap.paramsSetup
                  , paramsOpt: cap.paramsOpt
                  , arrayCapRefExprs: cap.arrayCapRefExprs
                  , outRecWords
                  }

-- | Compile a zero-upload `map[WithIndex] f (range lo hi)` body with 0..4 read-only
-- | `Array Int` captures into a bit-exact WGSL range-map kernel.
tryPlanGpuRangeMap
  :: String
  -> Map String ExprType
  -> ReuseContext
  -> Map String ExprType
  -> ParPlan
  -> Boolean
  -> String
  -> String
  -> ExprType
  -> NeutralExpr
  -> Maybe GpuMapCapsPlan
tryPlanGpuRangeMap currentMod aritiesMap reuseContext bound plan withIndex idxParam elParam outTy0 body
  | isJust reuseContext.activeArena || isJust reuseContext.activeScopedEnv = Nothing
  | otherwise = do
      backendMod <- reuseContext.gpuCtx
      let outTy = unwrapType outTy0
          recFieldsMb = matchFlatIntRecordFields outTy
      if outTy /= Int && outTy /= Boolean && isNothing recFieldsMb then Nothing
      else if hasLargeConstIntMulAcross currentMod reuseContext.extGpuMods backendMod body then Nothing
      else do
        let localParams = if withIndex then [ idxParam, elParam ] else [ elParam ]
        cap <- prepareCapturesWithArrays currentMod reuseContext bound localParams body
        let capCount = Array.length cap.arrayCapRefExprs
        if not (gpuWorthTryingWithCaps plan capCount) then Nothing
        else do
          let freeLocals = collectFreeLocals body
              elBinder = lookupBinder freeLocals elParam (-91)
              idxBinder = lookupBinder freeLocals idxParam (-92)
              bindersArr = cap.capBinders <> (if withIndex then [ idxBinder, elBinder ] else [ elBinder ])
              argTypes = cap.capTypes <> (if withIndex then [ Int, Int ] else [ Int ])
          bindersNe <- NonEmptyArray.fromArray bindersArr
          let entryTy = Func argTypes outTy
              entryExpr = NeutralExpr (Typed entryTy (NeutralExpr (Abs bindersNe (cap.wrapBody body))))
              entryIdent = Ident "__purust_gpu_range_map"
          ctx <- buildClosureModulesAndTypes currentMod aritiesMap reuseContext.extGpuMods backendMod entryIdent entryTy entryExpr
          let spec =
                { mainModule: backendMod.name
                , targetFn: ctx.entryQual
                , withIndex
                , hasParams: cap.hasParams
                , arrayCapCount: capCount
                }
          case Kernel.tryCompileRangeMapKernel Kernel.defaultKernelOptions spec ctx.rawTypes ctx.newtypeInfo ctx.modules of
            Left _ -> Nothing
            Right art ->
              if not (verifyCapsParamsLayout cap art) then Nothing
              else do
                outRecWords <- case recFieldsMb of
                  Nothing -> Just Nothing
                  Just fields -> map (\idxs -> Just { outWords: Array.length fields, fieldWordIdxs: idxs }) (resolveOutRecWordIdxs fields art)
                let kernelId = "gpu_" <> String.take 16 (Bin.sha256Utf8 art.wgsl)
                    minLen = gpuMinLenForCost plan.estimatedOps art.cost.estimatedOps
                Just
                  { kernelId
                  , wgsl: art.wgsl
                  , wgSize: art.workgroupSize
                  , minLen
                  , paramsSetup: cap.paramsSetup
                  , paramsOpt: cap.paramsOpt
                  , arrayCapRefExprs: cap.arrayCapRefExprs
                  , outRecWords
                  }

capsSliceExpr :: Array String -> String
capsSliceExpr refExprs =
  if Array.null refExprs then "&[]"
  else "&[" <> String.joinWith ", " refExprs <> "]"

gpuEntryGuard :: String -> String -> Boolean -> Int -> Array String -> String
gpuEntryGuard lenExpr suf hasUpload minLen capRefs =
  let
    hasUploadStr = if hasUpload || not (Array.null capRefs) then "true" else "false"
    effMin = "(purust_gpu::effective_gpu_min_len(" <> show minLen <> "usize, " <> hasUploadStr <> ") as " <> suf <> ")"
  in
    if Array.null capRefs then lenExpr <> " >= " <> effMin
    else "(" <> lenExpr <> " >= " <> effMin
           <> " || (" <> lenExpr <> " >= " <> show residentMinLen <> suf
           <> " && purust_gpu::any_cap_is_gpu_resident(" <> capsSliceExpr capRefs <> ")))"

wrapGpu3TierMapI32WithCaps :: GpuMapCapsPlan -> String -> String -> String
wrapGpu3TierMapI32WithCaps gpu sliceVar cpu2TierArm =
  let
    guardCond = gpuEntryGuard (sliceVar <> ".len()") "usize" true gpu.minLen gpu.arrayCapRefExprs
    callExpr =
      if Array.null gpu.arrayCapRefExprs then
        "purust_gpu::try_map_i32_resident(" <> show gpu.kernelId <> ", __GPU_WGSL, " <> show gpu.wgSize <> "u32, " <> sliceVar <> ", " <> gpu.paramsOpt <> ")"
      else
        "purust_gpu::try_map_i32_resident_with_caps(" <> show gpu.kernelId <> ", __GPU_WGSL, " <> show gpu.wgSize <> "u32, " <> sliceVar <> ", " <> gpu.paramsOpt <> ", " <> capsSliceExpr gpu.arrayCapRefExprs <> ")"
  in
    "{\n"
      <> "            let __gpu_res: std::option::Option<crate::UnknownType> = if " <> guardCond <> " {\n"
      <> "                const __GPU_WGSL: &str = " <> rustRawWgsl gpu.wgsl <> ";\n"
      <> "                " <> gpu.paramsSetup
      <> "                " <> callExpr <> "\n"
      <> "            } else { std::option::Option::None };\n"
      <> "            if let std::option::Option::Some(__gpu_v) = __gpu_res { __gpu_v } else {\n"
      <> cpu2TierArm <> "\n"
      <> "            }\n"
      <> "        }"

wrapGpuResidentMapI32OptWithCaps :: GpuMapCapsPlan -> String -> String
wrapGpuResidentMapI32OptWithCaps gpu nativeVar =
  let
    callExpr =
      if Array.null gpu.arrayCapRefExprs then
        "purust_gpu::try_map_i32_from_native(" <> show gpu.kernelId <> ", __GPU_WGSL, " <> show gpu.wgSize <> "u32, " <> nativeVar <> ", " <> gpu.paramsOpt <> ")"
      else
        "if " <> nativeVar <> ".len() >= " <> show residentMinLen <> "usize { purust_gpu::try_map_i32_from_native_with_caps(" <> show gpu.kernelId <> ", __GPU_WGSL, " <> show gpu.wgSize <> "u32, " <> nativeVar <> ", " <> gpu.paramsOpt <> ", " <> capsSliceExpr gpu.arrayCapRefExprs <> ") } else { std::option::Option::None }"
  in
    "{\n"
      <> "                const __GPU_WGSL: &str = " <> rustRawWgsl gpu.wgsl <> ";\n"
      <> "                " <> gpu.paramsSetup
      <> "                " <> callExpr <> "\n"
      <> "            }"

wrapGpuResidentMapI32NativeWithCaps :: GpuMapCapsPlan -> String -> String -> String
wrapGpuResidentMapI32NativeWithCaps gpu nativeVar fallbackArm =
  "{\n"
    <> "            let __gpu_res: std::option::Option<crate::UnknownType> = " <> wrapGpuResidentMapI32OptWithCaps gpu nativeVar <> ";\n"
    <> "            if let std::option::Option::Some(__gpu_v) = __gpu_res { __gpu_v } else {\n"
    <> fallbackArm <> "\n"
    <> "            }\n"
    <> "        }"

wrapGpu3TierMapI32ToBoolWithCaps :: GpuMapCapsPlan -> String -> String -> String
wrapGpu3TierMapI32ToBoolWithCaps gpu sliceVar cpu2TierArm =
  let
    guardCond = gpuEntryGuard (sliceVar <> ".len()") "usize" true gpu.minLen gpu.arrayCapRefExprs
    callExpr =
      if Array.null gpu.arrayCapRefExprs then
        "purust_gpu::try_map_i32_to_bool(" <> show gpu.kernelId <> ", __GPU_WGSL, " <> show gpu.wgSize <> "u32, " <> sliceVar <> ", " <> gpu.paramsOpt <> ")"
      else
        "purust_gpu::try_map_i32_to_bool_with_caps(" <> show gpu.kernelId <> ", __GPU_WGSL, " <> show gpu.wgSize <> "u32, " <> sliceVar <> ", " <> gpu.paramsOpt <> ", " <> capsSliceExpr gpu.arrayCapRefExprs <> ")"
  in
    "{\n"
      <> "            let __gpu_res: std::option::Option<crate::UnknownType> = if " <> guardCond <> " {\n"
      <> "                const __GPU_WGSL: &str = " <> rustRawWgsl gpu.wgsl <> ";\n"
      <> "                " <> gpu.paramsSetup
      <> "                " <> callExpr <> ".map(|__gv| crate::mk_array(__gv.into_iter().map(crate::mk_bool).collect()))\n"
      <> "            } else { std::option::Option::None };\n"
      <> "            if let std::option::Option::Some(__gpu_v) = __gpu_res { __gpu_v } else {\n"
      <> cpu2TierArm <> "\n"
      <> "            }\n"
      <> "        }"

-- | Emit zero-upload 3-tier (1c sequential range -> N-core `par_map_range` -> Metal GPU
-- | `try_map_range_i32_*` with lazy 4A `GpuResidentI32`) for `map[WithIndex] f (range lo hi)`.
tryEmitMapRange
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
     , loopBound :: Map String ExprType
     , alive :: Set String
     , loopAlive :: Set String
     , outerFree :: Set String
     , withIndex :: Boolean
     , idxParam :: String
     , elParam :: String
     , elTy :: ExprType
     , outBodyTy :: ExprType
     , body :: NeutralExpr
     , arr :: NeutralExpr
     , bindIdx :: String
     , bindElInt :: String
     , boxToWithAlive :: ExprType -> Map String ExprType -> Set String -> NeutralExpr -> String
     }
  -> Maybe String
tryEmitMapRange c = do
  if isJust c.baseCtx.targetArrayPush || (unwrapType c.elTy /= Int && unwrapType c.elTy /= Any) then Nothing
  else do
    { lo, hi, bidir } <- matchRangeProd c.currentMod c.arr
    let
      loCode = c.boxToWithAlive Int c.bound (Set.unions [ c.alive, c.outerFree, freeVariables hi ]) lo
      hiCode = c.boxToWithAlive Int c.bound (Set.union c.alive c.outerFree) hi
      outIsInt = c.outBodyTy == Int
      outIsNum = c.outBodyTy == Number
      outIsF32 = isFloat32Type c.outBodyTy
      mbFlatOutRec = if outIsInt || outIsNum || outIsF32 then Nothing else resolveFlatRec c.baseCtx c.renames c.outBodyTy
      outElemTy = if outIsInt then Int else if outIsNum then Number else if outIsF32 then float32ExprType else Any
      outDecl = case mbFlatOutRec of
        Just outRec -> "std::vec::Vec<purust_core::" <> outRec.structName <> ">"
        Nothing -> if outIsInt then "std::vec::Vec<i32>" else if outIsNum then "std::vec::Vec<f64>" else if outIsF32 then "std::vec::Vec<f32>" else "std::vec::Vec<crate::UnknownType>"
      outWrap = case mbFlatOutRec of
        Just _ -> "purust_core::mk_flat_records(__map_out)"
        Nothing -> if outIsInt then "crate::mk_int32_array(__map_out)" else if outIsNum then "crate::mk_number_array(__map_out)" else if outIsF32 then "crate::mk_float32_array(__map_out)" else "crate::mk_array(__map_out)"
      emptyWrap = case mbFlatOutRec of
        Just outRec -> "purust_core::mk_flat_records::<purust_core::" <> outRec.structName <> ">(std::vec::Vec::new())"
        Nothing -> if outIsInt then "crate::mk_int32_array(std::vec::Vec::new())" else if outIsNum then "crate::mk_number_array(std::vec::Vec::new())" else if outIsF32 then "crate::mk_float32_array(std::vec::Vec::new())" else "crate::mk_array(std::vec::Vec::new())"
      bodyReuse0 = shadowReuseVars (if c.withIndex then [ c.elParam, c.idxParam ] else [ c.elParam ]) c.baseCtx
      bodyReuse = case mbFlatOutRec of
        Just outRec -> bodyReuse0 { targetUnboxedRet = Just (UnboxedClosedRecord outRec.structName) }
        Nothing -> bodyReuse0
      bodyRaw = c.emitExpr c.renames c.valueEnums c.currentMod c.allZeroArity bodyReuse c.argLoop c.aritiesMap c.globalClassFields c.loopBound c.loopAlive false c.body
      bodyCode = case mbFlatOutRec of
        Just _ -> bodyRaw
        Nothing -> boxUnbox c.renames c.valueEnums c.globalClassFields c.currentMod outElemTy (inferTypeExpr c.currentMod c.aritiesMap c.globalClassFields c.loopBound c.body) bodyRaw
      outElemPush = if outIsInt then "(" <> bodyCode <> ") as i32" else bodyCode
      seqRangeArm =
        "if __mr_len == 0u64 {\n            " <> emptyWrap <> "\n        } else {\n"
          <> "            let __mr_step: i64 = if __mr_lo <= __mr_hi { 1i64 } else { -1i64 };\n"
          <> "            let mut __map_out: " <> outDecl <> " = std::vec::Vec::with_capacity(__mr_len as usize);\n"
          <> "            for __map_i in 0..(__mr_len as usize) {\n"
          <> "                let __map_el: i64 = __mr_lo + (__map_i as i64) * __mr_step;\n"
          <> c.bindIdx <> c.bindElInt
          <> "                __map_out.push(" <> outElemPush <> ");\n"
          <> "            }\n"
          <> "            " <> outWrap <> "\n"
          <> "        }"
      localParams = if c.withIndex then [ c.elParam, c.idxParam ] else [ c.elParam ]
      expandedHelperMb =
        if c.baseCtx.autoPar then
          tryExpandReadOnlyArrHelper c.currentMod c.baseCtx c.bound c.body >>= \ex ->
            map (\_ -> ex) (analyzeParBodyWithCaps c.valueEnums c.currentMod c.baseCtx c.bound localParams ParMap ex)
        else Nothing
      effBody = fromMaybe c.body expandedHelperMb
      effOuterFree = Set.difference (freeVariables effBody) (Set.fromFoldable (Array.filter (_ /= "_") localParams))
      parCapMb = analyzeParBodyWithCaps c.valueEnums c.currentMod c.baseCtx c.bound localParams ParMap effBody
      flatRecMb = matchFlatIntRecordFields c.outBodyTy >>= \fs ->
        map (\rec -> { fields: fs, rec }) (resolveFlatIntRecStruct c.baseCtx c.renames c.outBodyTy fs)
      cpu2TierArm = case parCapMb of
        Nothing -> seqRangeArm
        Just capPlan -> case parOutKind c.baseCtx.threadedMode c.valueEnums c.currentMod c.outBodyTy of
          Just out ->
            let
              parReuse = applyParSliceCaps capPlan.sliceCaps (enterClosureScope localParams c.baseCtx)
              parRaw = c.emitExpr c.renames c.valueEnums c.currentMod c.allZeroArity parReuse Nothing c.aritiesMap c.globalClassFields c.loopBound (Set.union c.loopAlive effOuterFree) false effBody
              parBoxed = boxUnbox c.renames c.valueEnums c.globalClassFields c.currentMod out.elemTy (inferTypeExpr c.currentMod c.aritiesMap c.globalClassFields c.loopBound effBody) parRaw
              parExpr = out.elemWrap (if out.isInt32 then "(" <> parBoxed <> ") as i32" else parBoxed)
            in wrapParMapRange capPlan bidir c.withIndex "__map_el" (c.bindIdx <> c.bindElInt <> "                " <> parExpr) out.wrap seqRangeArm
          Nothing -> case flatRecMb of
            Just { rec } ->
              let
                parReuse = applyParSliceCaps capPlan.sliceCaps (enterClosureScope localParams c.baseCtx)
                parRaw = c.emitExpr c.renames c.valueEnums c.currentMod c.allZeroArity parReuse Nothing c.aritiesMap c.globalClassFields c.loopBound (Set.union c.loopAlive effOuterFree) false effBody
                parVal = boxUnbox c.renames c.valueEnums c.globalClassFields c.currentMod Any (inferTypeExpr c.currentMod c.aritiesMap c.globalClassFields c.loopBound effBody) parRaw
                parArrExpr = emitReadFlatIntRecToArr c.renames rec parVal
                recBuild = emitBuildFlatIntRec c.renames rec (\i -> "__mr_w[" <> show i <> "]")
                wrapRecVec v = "crate::mk_array(" <> v <> ".into_iter().map(|__mr_w| " <> recBuild <> ").collect())"
              in wrapParMapRange capPlan bidir c.withIndex "__map_el" (c.bindIdx <> c.bindElInt <> "                " <> parArrExpr) wrapRecVec seqRangeArm
            Nothing -> seqRangeArm
      constRangeLenMb = case stripCodegenWrappers lo, stripCodegenWrappers hi of
        NeutralExpr (Lit (LitInt loN)), NeutralExpr (Lit (LitInt hiN)) ->
          if bidir then Just (if loN <= hiN then hiN - loN + 1 else loN - hiN + 1)
          else Just (if loN <= hiN then hiN - loN + 1 else 0)
        _, _ -> Nothing
      gpuLenPossible minLen hasCaps = case constRangeLenMb of
        Nothing -> true
        Just kLen -> kLen >= minLen || (hasCaps && kLen >= 1024)
      gpuPlanRaw = parCapMb >>= \capPlan ->
        tryPlanGpuRangeMap c.currentMod c.aritiesMap c.baseCtx c.bound capPlan.plan c.withIndex c.idxParam c.elParam c.outBodyTy effBody
      gpuPlanMb = gpuPlanRaw >>= \g ->
        if gpuLenPossible g.minLen (not (Array.null g.arrayCapRefExprs)) then Just g else Nothing
      gpuFloatPlanMb =
        if isJust gpuPlanRaw then Nothing
        else parCapMb >>= \capPlan ->
          tryPlanGpuRangeMapFloat c.currentMod c.aritiesMap c.baseCtx c.bound capPlan.plan c.withIndex c.idxParam c.elParam c.outBodyTy effBody >>= \gf ->
            if isJust gf.dynTripRust || gpuLenPossible gf.minLen gf.hasArrayCaps then Just gf else Nothing
      rangeWordsRaw =
        if c.outBodyTy /= Int && c.outBodyTy /= Boolean && not outIsF32 && not outIsNum && maybe true (\g -> Array.null g.arrayCapRefExprs) gpuPlanRaw then
          tryPlanRangeMapWords c.valueEnums c.currentMod c.renames c.aritiesMap c.baseCtx c.bound c.withIndex c.idxParam c.elParam c.outBodyTy effBody
        else Nothing
      rangeWordsMb = rangeWordsRaw >>= \rw ->
        if gpuLenPossible rw.minLen false then Just rw else Nothing
      bidirStr = if bidir then "true" else "false"
      body3Tier = case rangeWordsMb of
        Just rw ->
          "let __gpu_res: std::option::Option<crate::UnknownType> = if __mr_len >= (purust_gpu::effective_gpu_min_len(" <> show rw.minLen <> "usize, false) as u64) {\n"
            <> "            const __GPU_WGSL: &str = " <> rustRawWgsl rw.wgsl <> ";\n"
            <> "            " <> rw.paramsSetup
            <> "            " <> rw.outSpec.unpackFnDef <> "\n"
            <> "            purust_gpu::try_map_range_to_words_resident(" <> show rw.kernelId <> ", __GPU_WGSL, " <> show rw.wgSize <> "u32, __mr_lo, __mr_hi, " <> bidirStr <> ", " <> rw.paramsOpt <> ", " <> show rw.outSpec.strideWords <> "usize, " <> rw.outSpec.layoutHashLit <> ", " <> rw.outSpec.unpackFnName <> ")\n"
            <> "        } else { std::option::Option::None };\n"
            <> "        if let std::option::Option::Some(__gpu_v) = __gpu_res { __gpu_v } else {\n"
            <> cpu2TierArm <> "\n"
            <> "        }"
        Nothing -> case gpuFloatPlanMb of
          Just gf -> wrapGpu3TierRangeMapFloat gf bidir cpu2TierArm
          Nothing -> case gpuPlanMb of
            Nothing -> cpu2TierArm
            Just g ->
              let
                guardCond = gpuEntryGuard "__mr_len" "u64" false g.minLen g.arrayCapRefExprs
                capsArg = capsSliceExpr g.arrayCapRefExprs
                gpuCallMb =
                  if c.outBodyTy == Int then
                    Just ("purust_gpu::try_map_range_i32_resident(" <> show g.kernelId <> ", __GPU_WGSL, " <> show g.wgSize <> "u32, __mr_lo, __mr_hi, " <> bidirStr <> ", " <> g.paramsOpt <> ", " <> capsArg <> ")")
                  else if c.outBodyTy == Boolean then
                    Just ("purust_gpu::try_map_range_i32_to_bool(" <> show g.kernelId <> ", __GPU_WGSL, " <> show g.wgSize <> "u32, __mr_lo, __mr_hi, " <> bidirStr <> ", " <> g.paramsOpt <> ", " <> capsArg <> ").map(|__gv| crate::mk_array(__gv.into_iter().map(crate::mk_bool).collect()))")
                  else case g.outRecWords, flatRecMb of
                    Just rw, Just { rec } ->
                      let recBuild = emitBuildFlatIntRec c.renames rec (\i -> "__gw[" <> show (fromMaybe i (Array.index rw.fieldWordIdxs i)) <> "]")
                      in Just ("purust_gpu::try_map_range_i32_to_words(" <> show g.kernelId <> ", __GPU_WGSL, " <> show g.wgSize <> "u32, __mr_lo, __mr_hi, " <> bidirStr <> ", " <> g.paramsOpt <> ", " <> capsArg <> ", " <> show rw.outWords <> "usize).map(|__gws| crate::mk_array(__gws.chunks_exact(" <> show rw.outWords <> "usize).map(|__gw| " <> recBuild <> ").collect()))")
                    _, _ -> Nothing
              in case gpuCallMb of
                Nothing -> cpu2TierArm
                Just gpuCall ->
                  "let __gpu_res: std::option::Option<crate::UnknownType> = if " <> guardCond <> " {\n"
                    <> "            const __GPU_WGSL: &str = " <> rustRawWgsl g.wgsl <> ";\n"
                    <> "            " <> g.paramsSetup
                    <> "            " <> gpuCall <> "\n"
                    <> "        } else { std::option::Option::None };\n"
                    <> "        if let std::option::Option::Some(__gpu_v) = __gpu_res { __gpu_v } else {\n"
                    <> cpu2TierArm <> "\n"
                    <> "        }"
      lenExpr =
        if bidir then
          "if __mr_lo <= __mr_hi { (__mr_hi as i128 - __mr_lo as i128 + 1) as u64 } else { (__mr_lo as i128 - __mr_hi as i128 + 1) as u64 }"
        else
          "if __mr_lo <= __mr_hi { (__mr_hi as i128 - __mr_lo as i128 + 1) as u64 } else { 0u64 }"
      finalBody = fromMaybe body3Tier (tryEmitTiledMatMulRange
        { emitExpr: c.emitExpr, renames: c.renames, valueEnums: c.valueEnums, currentMod: c.currentMod, allZeroArity: c.allZeroArity
        , baseCtx: c.baseCtx, argLoop: c.argLoop, aritiesMap: c.aritiesMap, globalClassFields: c.globalClassFields
        , bound: c.bound, alive: c.alive, lo, bidir, withIndex: c.withIndex, elParam: c.elParam, outBodyTy: c.outBodyTy, body: c.body, fallbackArm: body3Tier
        })
    Just $ explainRangeMapSite c.valueEnums c.currentMod c.baseCtx c.bound c.withIndex localParams c.outBodyTy c.body (map _.plan parCapMb) (maybe (maybe (map _.minLen gpuPlanMb) (\gf -> Just gf.minLen) gpuFloatPlanMb) (\rw -> Just rw.minLen) rangeWordsMb) $
      "{\n    let __mr_lo: i64 = " <> loCode <> ";\n"
        <> "    let __mr_hi: i64 = " <> hiCode <> ";\n"
        <> "    let __mr_len: u64 = " <> lenExpr <> ";\n"
        <> "    " <> finalBody <> "\n}"
