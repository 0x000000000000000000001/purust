-- | 3-tier adaptive GPU WGSL kernel compilation and routing bridge (via `Purwgsl.Kernel`).
module Purust.CodeGen.Array.AutoGpu
  ( GpuMapPlan
  , GpuFoldPlan
  , tryPlanGpuMap
  , tryPlanGpuFoldSlice
  , tryPlanGpuFoldRange
  , wrapGpu3TierMapI32
  , wrapGpuResidentMapI32Native
  , wrapGpuResidentMapI32Opt
  , wrapGpu3TierMapI32ToBool
  , wrapGpu3TierMapBoolToI32
  , wrapGpu3TierFoldI32Slice
  , wrapGpuResidentFoldI32Native
  , wrapLazyFoldI32Native
  , wrapGpu3TierFoldI32Range
  , foldAssocOpTag
  , gpuWorthTrying
  , gpuMinLenForCost
  , hasLargeConstIntMul
  , prepareCaptures
  , verifyParamsStructLayout
  , buildModuleAndTypes
  , collectFreeLocals
  , lookupBinder
  , rustRawWgsl
  , emptyNewtypeInfo
  , toWgslFoldOp
  ) where

import Prelude

import Data.Array as Array
import Data.Array.NonEmpty as NonEmptyArray
import Data.Either (Either(..))
import Data.Foldable (foldl, foldr)
import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe, isJust)
import Data.Set (Set)
import Data.Set as Set
import Data.String as String
import Data.String.Pattern (Pattern(..))
import Data.Tuple (Tuple(..))
import PureScript.Backend.Optimizer.Convert (BackendModule)
import PureScript.Backend.Optimizer.CoreFn (ExprType(..), Ident(..), Literal(..), Prop(..), Qualified(..))
import PureScript.Backend.Optimizer.Semantics (NeutralExpr(..))
import PureScript.Backend.Optimizer.Syntax (BackendAccessor(..), BackendOperator(..), BackendOperator2(..), BackendOperatorNum(..), BackendSyntax(..), Level(..), Pair(..))
import Purust.Cache.Bin as Bin
import Purust.CodeGen.Array.AutoGpuClosure (buildClosureModulesAndTypes, hasLargeConstIntMulAcross)
import Purust.CodeGen.Array.AutoPar (FoldAssocOp(..), ParPlan, foldAssocCombineRust, hasSpecialLocalCapture)
import Purust.CodeGen.TypeRepr (directCallName, freeVariables, localIdentOf, sanitizeIdent, stripCodegenWrappers, unwrapType)
import Purust.CodeGen.TypeRepr.Render (float32ExprType, isFloat32Type)
import Purust.CodeGen.Types (ReuseContext)
import Purwgsl.Kernel as Kernel

type GpuMapPlan =
  { kernelId :: String
  , wgsl :: String
  , wgSize :: Int
  , minLen :: Int
  , paramsSetup :: String
  , paramsOpt :: String
  }

type GpuFoldPlan =
  { kernelId :: String
  , wgsl :: String
  , wgSize :: Int
  , minLen :: Int
  , paramsSetup :: String
  , paramsOpt :: String
  }

type PreparedCaptures =
  { hasParams :: Boolean
  , capBinders :: Array (Tuple (Maybe Ident) Level)
  , capTypes :: Array ExprType
  , wrapBody :: NeutralExpr -> NeutralExpr
  , paramsSetup :: String
  , paramsOpt :: String
  , expectedStructSize :: Maybe Int
  , expectedFieldNames :: Array String
  }

-- | Fast gate: GPU dispatch is only profitable for heavy bit-exact kernels
-- | (`N * ops >= 120_000_000`, `N >= 16_384`). Skipping light kernels keeps
-- | compile time at 0 overhead on standard projects without GPU workloads.
gpuWorthTrying :: ParPlan -> Boolean
gpuWorthTrying plan = plan.hasLoop || plan.estimatedOps >= 32

-- | Calibrated Phase 0/3 threshold on Apple M4 Pro Metal (`~1.36-1.6 ms` warm roundtrip)
-- | vs 14-core CPU pool (`~1.3 ms` at `100M` integer ops).
gpuMinLenForCost :: Int -> Int -> Int
gpuMinLenForCost cpuEstOps wgslEstOps =
  let effOps = max 1 (max cpuEstOps wgslEstOps)
  in max 16384 ((120000000 + effOps - 1) / effOps)

-- | Convert `AutoPar.FoldAssocOp` to `Purwgsl.Kernel.FoldAssocOp`.
toWgslFoldOp :: FoldAssocOp -> Kernel.FoldAssocOp
toWgslFoldOp = case _ of
  FoldAddI32 -> Kernel.FoldAddI32
  FoldMulI32 -> Kernel.FoldMulI32
  FoldBitAndI32 -> Kernel.FoldBitAndI32
  FoldBitOrI32 -> Kernel.FoldBitOrI32
  FoldBitXorI32 -> Kernel.FoldBitXorI32
  FoldMinI32 -> Kernel.FoldMinI32
  FoldMaxI32 -> Kernel.FoldMaxI32

-- | Collect free `Local` binders (sanitized name -> `(Maybe Ident, Level)`) in `expr`.
collectFreeLocals :: NeutralExpr -> Map String (Tuple (Maybe Ident) Level)
collectFreeLocals = go Set.empty Map.empty
  where
  go boundLvls acc expr = case stripCodegenWrappers expr of
    NeutralExpr (Local mbId lvl) ->
      if Set.member lvl boundLvls then acc
      else
        let nm = localIdentOf mbId lvl
        in if Map.member nm acc then acc else Map.insert nm (Tuple mbId lvl) acc
    NeutralExpr (App fn args) ->
      foldl (go boundLvls) (go boundLvls acc fn) (NonEmptyArray.toArray args)
    NeutralExpr (UncurriedApp fn args) ->
      foldl (go boundLvls) (go boundLvls acc fn) args
    NeutralExpr (PrimOp op) -> case op of
      Op1 _ a -> go boundLvls acc a
      Op2 _ a b -> go boundLvls (go boundLvls acc a) b
    NeutralExpr (Accessor target _) -> go boundLvls acc target
    NeutralExpr (Update target props) ->
      foldl (\a (Prop _ e) -> go boundLvls a e) (go boundLvls acc target) props
    NeutralExpr (CtorSaturated _ _ _ _ fields) ->
      foldl (\a (Tuple _ e) -> go boundLvls a e) acc fields
    NeutralExpr (Lit lit) -> case lit of
      LitArray es -> foldl (go boundLvls) acc es
      LitRecord ps -> foldl (\a (Prop _ e) -> go boundLvls a e) acc ps
      _ -> acc
    NeutralExpr (Let _ lvl val body) ->
      let acc1 = go boundLvls acc val
      in go (Set.insert lvl boundLvls) acc1 body
    NeutralExpr (LetRec lvl binds body) ->
      let bLvls = Set.insert lvl boundLvls
          acc1 = foldl (\a (Tuple _ rhs) -> go bLvls a rhs) acc (NonEmptyArray.toArray binds)
      in go bLvls acc1 body
    NeutralExpr (Abs binders body) ->
      let bLvls = foldl (\s (Tuple _ l) -> Set.insert l s) boundLvls (NonEmptyArray.toArray binders)
      in go bLvls acc body
    NeutralExpr (UncurriedAbs binders body) ->
      let bLvls = foldl (\s (Tuple _ l) -> Set.insert l s) boundLvls binders
      in go bLvls acc body
    NeutralExpr (Branch branches fallback) ->
      let acc1 = foldl (\a (Pair c b) -> go boundLvls (go boundLvls a c) b) acc (NonEmptyArray.toArray branches)
      in go boundLvls acc1 fallback
    _ -> acc

-- | Reject kernels that multiply by a large integer literal (`|k| > 2^21`),
-- | where JS f64 `int_mul` rounding can diverge from exact 32-bit WGSL `i32 * i32`.
hasLargeConstIntMul :: String -> BackendModule -> NeutralExpr -> Boolean
hasLargeConstIntMul currentMod backendMod root =
  let
    localExprs :: Map String NeutralExpr
    localExprs = Map.fromFoldable $ Array.concatMap
      (\g -> map (\(Tuple (Ident n) e) -> Tuple (currentMod <> "_" <> sanitizeIdent n) e) g.bindings)
      backendMod.bindings
    isLargeLit e = case stripCodegenWrappers e of
      NeutralExpr (Lit (LitInt k)) -> k > 2097152 || k < (-2097152)
      _ -> false
    go visited expr = case stripCodegenWrappers expr of
      NeutralExpr (PrimOp (Op2 (OpIntNum OpMultiply) a b)) ->
        isLargeLit a || isLargeLit b || go visited a || go visited b
      NeutralExpr (PrimOp (Op1 _ a)) -> go visited a
      NeutralExpr (PrimOp (Op2 _ a b)) -> go visited a || go visited b
      NeutralExpr (App fn args) ->
        go visited fn || Array.any (go visited) (NonEmptyArray.toArray args)
      NeutralExpr (UncurriedApp fn args) ->
        go visited fn || Array.any (go visited) args
      NeutralExpr (Var _) -> case directCallName currentMod expr of
        Just nm | not (Set.member nm visited) -> case Map.lookup nm localExprs of
          Just rhs -> go (Set.insert nm visited) rhs
          Nothing -> false
        _ -> false
      NeutralExpr (Let _ _ val body) -> go visited val || go visited body
      NeutralExpr (LetRec _ binds body) ->
        Array.any (\(Tuple _ rhs) -> go visited rhs) (NonEmptyArray.toArray binds) || go visited body
      NeutralExpr (Abs _ body) -> go visited body
      NeutralExpr (UncurriedAbs _ body) -> go visited body
      NeutralExpr (Branch branches fb) ->
        Array.any (\(Pair c b) -> go visited c || go visited b) (NonEmptyArray.toArray branches) || go visited fb
      NeutralExpr (Accessor t _) -> go visited t
      NeutralExpr (Update t ps) -> go visited t || Array.any (\(Prop _ e) -> go visited e) ps
      NeutralExpr (CtorSaturated _ _ _ _ fs) -> Array.any (\(Tuple _ e) -> go visited e) fs
      _ -> false
  in go Set.empty root

pad2 :: Int -> String
pad2 n = if n < 10 then "p0" <> show n else "p" <> show n

prepareCaptures
  :: ReuseContext
  -> Map String ExprType
  -> Array String
  -> NeutralExpr
  -> Maybe PreparedCaptures
prepareCaptures reuseContext bound localParams body =
  let
    paramSet = Set.fromFoldable (Array.filter (_ /= "_") localParams)
    outerFvs = Array.sort (Array.fromFoldable (Set.difference (freeVariables body) paramSet))
    freeLocals = collectFreeLocals body
    resolveCap nm =
      if hasSpecialLocalCapture reuseContext nm then Nothing
      else do
        rawTy <- Map.lookup nm bound
        let uTy = unwrapType rawTy
            capTyMb =
              if uTy == Int then Just Int
              else if uTy == Boolean then Just Boolean
              else if isFloat32Type rawTy then Just float32ExprType
              else Nothing
        capTy <- capTyMb
        Tuple mbId lvl <- Map.lookup nm freeLocals
        Just { name: nm, mbId, lvl, ty: capTy }
    capWordExpr c =
      if c.ty == Int then "(" <> c.name <> " as i32).to_le_bytes()"
      else if isFloat32Type c.ty then "(" <> c.name <> " as f32).to_le_bytes()"
      else "(if " <> c.name <> " { 1u32 } else { 0u32 }).to_le_bytes()"
  in
    if Array.length outerFvs > 16 then Nothing
    else case Array.foldl (\acc nm -> acc >>= \arr -> map (Array.snoc arr) (resolveCap nm)) (Just []) outerFvs of
      Nothing -> Nothing
      Just [] -> Just
        { hasParams: false
        , capBinders: []
        , capTypes: []
        , wrapBody: identity
        , paramsSetup: ""
        , paramsOpt: "std::option::Option::None"
        , expectedStructSize: Nothing
        , expectedFieldNames: []
        }
      Just [ c0 ] ->
        let
          wordExpr = capWordExpr c0
        in Just
          { hasParams: true
          , capBinders: [ Tuple c0.mbId c0.lvl ]
          , capTypes: [ c0.ty ]
          , wrapBody: identity
          , paramsSetup: "let __gpu_p0 = " <> wordExpr <> ";\n"
          , paramsOpt: "std::option::Option::Some(&__gpu_p0[..])"
          , expectedStructSize: Nothing
          , expectedFieldNames: []
          }
      Just caps ->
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
                wExpr = capWordExpr c
            in "__gpu_pb[" <> show off <> ".." <> show (off + 4) <> "].copy_from_slice(&" <> wExpr <> ");\n"
          ) caps
        in Just
          { hasParams: true
          , capBinders: [ Tuple pId pLvl ]
          , capTypes: [ pRecTy ]
          , wrapBody
          , paramsSetup: "let mut __gpu_pb = [0u8; " <> show (k * 4) <> "];\n" <> String.joinWith "" packLines
          , paramsOpt: "std::option::Option::Some(&__gpu_pb[..])"
          , expectedStructSize: Just (k * 4)
          , expectedFieldNames: Array.mapWithIndex (\i _ -> pad2 i) caps
          }

verifyParamsStructLayout :: PreparedCaptures -> Kernel.KernelArtifact -> Boolean
verifyParamsStructLayout cap art = case cap.expectedStructSize of
  Nothing -> true
  Just expectedSz ->
    case Map.lookup "KernelParams" art.layoutBundle.layouts of
      Nothing -> false
      Just st ->
        st.size == expectedSz
          && Array.length st.fields == Array.length cap.expectedFieldNames
          && Array.all (\(Tuple idx f) ->
              Array.index cap.expectedFieldNames idx == Just f.psName && f.offset == idx * 4
            ) (Array.mapWithIndex Tuple st.fields)

buildModuleAndTypes
  :: String
  -> Map String ExprType
  -> BackendModule
  -> Ident
  -> ExprType
  -> NeutralExpr
  -> { modules :: Array BackendModule, rawTypes :: Map (Qualified Ident) ExprType, entryQual :: Qualified Ident }
buildModuleAndTypes currentMod aritiesMap backendMod entryIdent entryTy entryExpr =
  let
    modName = backendMod.name
    entryQual = Qualified (Just modName) entryIdent
    modTypes = foldl (\acc g ->
      foldl (\m (Tuple id@(Ident n) _) ->
        case Map.lookup (currentMod <> "_" <> sanitizeIdent n) aritiesMap of
          Just ty -> Map.insert (Qualified (Just modName) id) ty m
          Nothing -> m
      ) acc g.bindings
    ) Map.empty backendMod.bindings
    rawTypes = Map.insert entryQual entryTy modTypes
    augMod = backendMod
      { bindings = Array.snoc backendMod.bindings
          { recursive: false
          , bindings: [ Tuple entryIdent entryExpr ]
          }
      }
  in { modules: [ augMod ], rawTypes, entryQual }

lookupBinder :: Map String (Tuple (Maybe Ident) Level) -> String -> Int -> Tuple (Maybe Ident) Level
lookupBinder freeLocals paramName fallbackLvl =
  if paramName == "_" then Tuple Nothing (Level fallbackLvl)
  else fromMaybe (Tuple (Just (Ident paramName)) (Level fallbackLvl)) (Map.lookup paramName freeLocals)

rustRawWgsl :: String -> String
rustRawWgsl wgsl =
  if not (String.contains (Pattern "\"####") wgsl) then
    "r####\"" <> wgsl <> "\"####"
  else
    show wgsl

emptyNewtypeInfo :: { newtypeCtors :: Set String, newtypeTypes :: Set String }
emptyNewtypeInfo = { newtypeCtors: Set.empty, newtypeTypes: Set.empty }

-- | Attempt to compile a `MapArray` / `mapWithIndex` body into a bit-exact WGSL GPU kernel.
tryPlanGpuMap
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
  -> Maybe GpuMapPlan
tryPlanGpuMap currentMod aritiesMap reuseContext bound plan withIndex idxParam elParam elTy0 outTy0 body
  | not (gpuWorthTrying plan) = Nothing
  | isJust reuseContext.activeArena || isJust reuseContext.activeScopedEnv = Nothing
  | otherwise = do
      backendMod <- reuseContext.gpuCtx
      let elTy = unwrapType elTy0
          outTy = unwrapType outTy0
      if (elTy /= Int && elTy /= Boolean) || (outTy /= Int && outTy /= Boolean) then Nothing
      else if hasLargeConstIntMulAcross currentMod reuseContext.extGpuMods backendMod body then Nothing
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
            entryIdent = Ident "__purust_gpu_map"
        ctx <- buildClosureModulesAndTypes currentMod aritiesMap reuseContext.extGpuMods backendMod entryIdent entryTy entryExpr
        let spec =
              { mainModule: backendMod.name
              , targetFn: ctx.entryQual
              , withIndex
              , hasParams: cap.hasParams
              }
        case Kernel.tryCompileMapKernel Kernel.defaultKernelOptions spec ctx.rawTypes ctx.newtypeInfo ctx.modules of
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

-- | Attempt to compile a direct or fused `foldl op init (map[WithIndex] f xs)` into a WGSL GPU fold kernel.
tryPlanGpuFoldSlice
  :: String
  -> Map String ExprType
  -> ReuseContext
  -> Map String ExprType
  -> ParPlan
  -> FoldAssocOp
  -> Boolean
  -> String
  -> String
  -> ExprType
  -> NeutralExpr
  -> Maybe GpuFoldPlan
tryPlanGpuFoldSlice currentMod aritiesMap reuseContext bound plan assocOp withIndex idxParam elParam elTy0 elemBody
  | not (gpuWorthTrying plan) = Nothing
  | isJust reuseContext.activeArena || isJust reuseContext.activeScopedEnv = Nothing
  | otherwise = do
      backendMod <- reuseContext.gpuCtx
      let elTy = unwrapType elTy0
      if elTy /= Int && elTy /= Boolean then Nothing
      else if hasLargeConstIntMulAcross currentMod reuseContext.extGpuMods backendMod elemBody then Nothing
      else do
        let localParams = if withIndex then [ idxParam, elParam ] else [ elParam ]
        cap <- prepareCaptures reuseContext bound localParams elemBody
        let freeLocals = collectFreeLocals elemBody
            elBinder = lookupBinder freeLocals elParam (-91)
            idxBinder = lookupBinder freeLocals idxParam (-92)
            bindersArr = cap.capBinders <> (if withIndex then [ idxBinder, elBinder ] else [ elBinder ])
            argTypes = cap.capTypes <> (if withIndex then [ Int, elTy ] else [ elTy ])
        bindersNe <- NonEmptyArray.fromArray bindersArr
        let entryTy = Func argTypes Int
            entryExpr = NeutralExpr (Typed entryTy (NeutralExpr (Abs bindersNe (cap.wrapBody elemBody))))
            entryIdent = Ident "__purust_gpu_fold_el"
        ctx <- buildClosureModulesAndTypes currentMod aritiesMap reuseContext.extGpuMods backendMod entryIdent entryTy entryExpr
        let spec =
              { mainModule: backendMod.name
              , assocOp: toWgslFoldOp assocOp
              , mapFn: Just ctx.entryQual
              , withIndex
              , hasParams: cap.hasParams
              }
        case Kernel.tryCompileFoldKernel Kernel.defaultKernelOptions spec ctx.rawTypes ctx.newtypeInfo ctx.modules of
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

-- | Attempt to compile a fused `foldl op init (map f (range lo hi))` into a zero-upload WGSL range-fold kernel.
tryPlanGpuFoldRange
  :: String
  -> Map String ExprType
  -> ReuseContext
  -> Map String ExprType
  -> ParPlan
  -> FoldAssocOp
  -> String
  -> NeutralExpr
  -> Maybe GpuFoldPlan
tryPlanGpuFoldRange currentMod aritiesMap reuseContext bound plan assocOp elParam elemBody
  | not (gpuWorthTrying plan) = Nothing
  | isJust reuseContext.activeArena || isJust reuseContext.activeScopedEnv = Nothing
  | otherwise = do
      backendMod <- reuseContext.gpuCtx
      if hasLargeConstIntMulAcross currentMod reuseContext.extGpuMods backendMod elemBody then Nothing
      else do
        cap <- prepareCaptures reuseContext bound [ elParam ] elemBody
        let freeLocals = collectFreeLocals elemBody
            elBinder = lookupBinder freeLocals elParam (-91)
            bindersArr = cap.capBinders <> [ elBinder ]
            argTypes = cap.capTypes <> [ Int ]
        bindersNe <- NonEmptyArray.fromArray bindersArr
        let entryTy = Func argTypes Int
            entryExpr = NeutralExpr (Typed entryTy (NeutralExpr (Abs bindersNe (cap.wrapBody elemBody))))
            entryIdent = Ident "__purust_gpu_range_el"
        ctx <- buildClosureModulesAndTypes currentMod aritiesMap reuseContext.extGpuMods backendMod entryIdent entryTy entryExpr
        let spec =
              { mainModule: backendMod.name
              , assocOp: toWgslFoldOp assocOp
              , mapFn: ctx.entryQual
              , hasParams: cap.hasParams
              }
        case Kernel.tryCompileRangeFoldKernel Kernel.defaultKernelOptions spec ctx.rawTypes ctx.newtypeInfo ctx.modules of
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

foldAssocOpTag :: FoldAssocOp -> Int
foldAssocOpTag = case _ of
  FoldAddI32 -> 0
  FoldMulI32 -> 1
  FoldBitAndI32 -> 2
  FoldBitOrI32 -> 3
  FoldBitXorI32 -> 4
  FoldMinI32 -> 5
  FoldMaxI32 -> 6

wrapGpu3TierMapI32 :: GpuMapPlan -> String -> String -> String
wrapGpu3TierMapI32 gpu sliceVar cpu2TierArm =
  "{\n"
    <> "            let __gpu_res: std::option::Option<crate::UnknownType> = if " <> sliceVar <> ".len() >= purust_gpu::effective_gpu_min_len(" <> show gpu.minLen <> "usize, true) {\n"
    <> "                const __GPU_WGSL: &str = " <> rustRawWgsl gpu.wgsl <> ";\n"
    <> "                " <> gpu.paramsSetup
    <> "                purust_gpu::try_map_i32_resident(" <> show gpu.kernelId <> ", __GPU_WGSL, " <> show gpu.wgSize <> "u32, " <> sliceVar <> ", " <> gpu.paramsOpt <> ")\n"
    <> "            } else { std::option::Option::None };\n"
    <> "            if let std::option::Option::Some(__gpu_v) = __gpu_res { __gpu_v } else {\n"
    <> cpu2TierArm <> "\n"
    <> "            }\n"
    <> "        }"

wrapGpuResidentMapI32Opt :: GpuMapPlan -> String -> String
wrapGpuResidentMapI32Opt gpu nativeVar =
  "{\n"
    <> "                const __GPU_WGSL: &str = " <> rustRawWgsl gpu.wgsl <> ";\n"
    <> "                " <> gpu.paramsSetup
    <> "                purust_gpu::try_map_i32_from_native(" <> show gpu.kernelId <> ", __GPU_WGSL, " <> show gpu.wgSize <> "u32, " <> nativeVar <> ", " <> gpu.paramsOpt <> ")\n"
    <> "            }"

wrapGpuResidentMapI32Native :: GpuMapPlan -> String -> String -> String
wrapGpuResidentMapI32Native gpu nativeVar fallbackArm =
  "{\n"
    <> "            let __gpu_res: std::option::Option<crate::UnknownType> = {\n"
    <> "                const __GPU_WGSL: &str = " <> rustRawWgsl gpu.wgsl <> ";\n"
    <> "                " <> gpu.paramsSetup
    <> "                purust_gpu::try_map_i32_from_native(" <> show gpu.kernelId <> ", __GPU_WGSL, " <> show gpu.wgSize <> "u32, " <> nativeVar <> ", " <> gpu.paramsOpt <> ")\n"
    <> "            };\n"
    <> "            if let std::option::Option::Some(__gpu_v) = __gpu_res { __gpu_v } else {\n"
    <> fallbackArm <> "\n"
    <> "            }\n"
    <> "        }"

wrapGpu3TierMapI32ToBool :: GpuMapPlan -> String -> String -> String
wrapGpu3TierMapI32ToBool gpu sliceVar cpu2TierArm =
  "{\n"
    <> "            let __gpu_res: std::option::Option<crate::UnknownType> = if " <> sliceVar <> ".len() >= purust_gpu::effective_gpu_min_len(" <> show gpu.minLen <> "usize, true) {\n"
    <> "                const __GPU_WGSL: &str = " <> rustRawWgsl gpu.wgsl <> ";\n"
    <> "                " <> gpu.paramsSetup
    <> "                purust_gpu::try_map_i32_to_bool(" <> show gpu.kernelId <> ", __GPU_WGSL, " <> show gpu.wgSize <> "u32, " <> sliceVar <> ", " <> gpu.paramsOpt <> ").map(|__gv| crate::mk_array(__gv.into_iter().map(crate::mk_bool).collect()))\n"
    <> "            } else { std::option::Option::None };\n"
    <> "            if let std::option::Option::Some(__gpu_v) = __gpu_res { __gpu_v } else {\n"
    <> cpu2TierArm <> "\n"
    <> "            }\n"
    <> "        }"

wrapGpu3TierMapBoolToI32 :: GpuMapPlan -> String -> String -> String
wrapGpu3TierMapBoolToI32 gpu sliceVar cpu2TierArm =
  "{\n"
    <> "            let __gpu_res: std::option::Option<crate::UnknownType> = if " <> sliceVar <> ".len() >= purust_gpu::effective_gpu_min_len(" <> show gpu.minLen <> "usize, true) {\n"
    <> "                const __GPU_WGSL: &str = " <> rustRawWgsl gpu.wgsl <> ";\n"
    <> "                " <> gpu.paramsSetup
    <> "                purust_gpu::try_map_bool_to_i32(" <> show gpu.kernelId <> ", __GPU_WGSL, " <> show gpu.wgSize <> "u32, " <> sliceVar <> ", " <> gpu.paramsOpt <> ").map(crate::mk_int32_array)\n"
    <> "            } else { std::option::Option::None };\n"
    <> "            if let std::option::Option::Some(__gpu_v) = __gpu_res { __gpu_v } else {\n"
    <> cpu2TierArm <> "\n"
    <> "            }\n"
    <> "        }"

wrapGpu3TierFoldI32Slice :: GpuFoldPlan -> FoldAssocOp -> String -> String -> String
wrapGpu3TierFoldI32Slice gpu assocOp sliceVar cpu2TierArm =
  "{\n"
    <> "            let __gpu_res: std::option::Option<i32> = if " <> sliceVar <> ".len() >= purust_gpu::effective_gpu_min_len(" <> show gpu.minLen <> "usize, true) && ((__fl_acc as i32) as i64) == __fl_acc {\n"
    <> "                const __GPU_WGSL: &str = " <> rustRawWgsl gpu.wgsl <> ";\n"
    <> "                " <> gpu.paramsSetup
    <> "                purust_gpu::try_fold_i32(" <> show gpu.kernelId <> ", __GPU_WGSL, " <> show gpu.wgSize <> "u32, __fl_acc as i32, " <> sliceVar <> ", " <> gpu.paramsOpt <> ", " <> foldAssocCombineRust assocOp <> ")\n"
    <> "            } else { std::option::Option::None };\n"
    <> "            if let std::option::Option::Some(__gpu_acc) = __gpu_res {\n"
    <> "                __fl_acc = __gpu_acc as i64;\n"
    <> "            } else {\n"
    <> cpu2TierArm <> "\n"
    <> "            }\n"
    <> "        }"

wrapGpuResidentFoldI32Native :: GpuFoldPlan -> FoldAssocOp -> String -> String -> String
wrapGpuResidentFoldI32Native gpu assocOp nativeVar fallbackArm =
  "{\n"
    <> "            let __gpu_res: std::option::Option<i32> = if ((__fl_acc as i32) as i64) == __fl_acc {\n"
    <> "                const __GPU_WGSL: &str = " <> rustRawWgsl gpu.wgsl <> ";\n"
    <> "                " <> gpu.paramsSetup
    <> "                purust_gpu::try_fold_i32_from_native(" <> show gpu.kernelId <> ", __GPU_WGSL, " <> show gpu.wgSize <> "u32, __fl_acc as i32, " <> nativeVar <> ", " <> gpu.paramsOpt <> ", " <> foldAssocCombineRust assocOp <> ")\n"
    <> "            } else { std::option::Option::None };\n"
    <> "            if let std::option::Option::Some(__gpu_acc) = __gpu_res {\n"
    <> "                __fl_acc = __gpu_acc as i64;\n"
    <> "            } else {\n"
    <> fallbackArm <> "\n"
    <> "            }\n"
    <> "        }"

wrapLazyFoldI32Native :: FoldAssocOp -> String -> String -> String
wrapLazyFoldI32Native assocOp nativeVar fallbackArm =
  "{\n"
    <> "            if ((__fl_acc as i32) as i64) == __fl_acc {\n"
    <> "                if let std::option::Option::Some(__gpu_acc) = " <> nativeVar <> ".try_fold_lazy_i32(" <> show (foldAssocOpTag assocOp) <> "u8, __fl_acc as i32) {\n"
    <> "                    __fl_acc = __gpu_acc as i64;\n"
    <> "                } else {\n"
    <> fallbackArm <> "\n"
    <> "                }\n"
    <> "            } else {\n"
    <> fallbackArm <> "\n"
    <> "            }\n"
    <> "        }"

wrapGpu3TierFoldI32Range :: GpuFoldPlan -> FoldAssocOp -> Boolean -> String -> String
wrapGpu3TierFoldI32Range gpu assocOp bidir cpu2TierArm =
  let
    bidirStr = if bidir then "true" else "false"
    lenExpr =
      if bidir then
        "if __rf_lo <= __rf_hi { (__rf_hi as i128 - __rf_lo as i128 + 1) as u64 } else { (__rf_lo as i128 - __rf_hi as i128 + 1) as u64 }"
      else
        "if __rf_lo <= __rf_hi { (__rf_hi as i128 - __rf_lo as i128 + 1) as u64 } else { 0u64 }"
  in
    "{\n"
      <> "        let __rg_gpu_len: u64 = " <> lenExpr <> ";\n"
      <> "        let __gpu_res: std::option::Option<i32> = if __rg_gpu_len >= (purust_gpu::effective_gpu_min_len(" <> show gpu.minLen <> "usize, false) as u64) && ((__fl_acc as i32) as i64) == __fl_acc {\n"
      <> "            const __GPU_WGSL: &str = " <> rustRawWgsl gpu.wgsl <> ";\n"
      <> "            " <> gpu.paramsSetup
      <> "            purust_gpu::try_fold_range_i32(" <> show gpu.kernelId <> ", __GPU_WGSL, " <> show gpu.wgSize <> "u32, __fl_acc as i32, __rf_lo, __rf_hi, " <> bidirStr <> ", " <> gpu.paramsOpt <> ", " <> foldAssocCombineRust assocOp <> ")\n"
      <> "        } else { std::option::Option::None };\n"
      <> "        if let std::option::Option::Some(__gpu_acc) = __gpu_res {\n"
      <> "            __fl_acc = __gpu_acc as i64;\n"
      <> "        } else {\n"
      <> cpu2TierArm <> "\n"
      <> "        }\n"
      <> "    }\n"
