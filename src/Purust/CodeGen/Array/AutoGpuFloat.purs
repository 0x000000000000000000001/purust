-- | Phase 11.1 (`SHADER_F64` conditional native FP64) and Phase 11.2 (`Data.Float32`
-- | explicit FP32) 3-tier CPU/GPU planning and Rust wrapper emission.
-- | Strictly preserves 0 `wgpu` references on light `Number` kernels (such as `f64-wave`
-- | and `Stable` benchmarks) and never parallelizes non-associative floating-point folds.
module Purust.CodeGen.Array.AutoGpuFloat
  ( GpuFloatPlan
  , tryPlanGpuMapFloat
  , tryPlanGpuRangeMapFloat
  , tryPlanGpuZipWithFloat
  , wrapGpu3TierMapF32
  , wrapGpuResidentMapF32Opt
  , wrapGpu3TierMapF64
  , wrapGpu3TierRangeMapFloat
  , wrapGpu3TierZipWithFloat
  ) where

import Prelude

import Data.Array as Array
import Data.Array.NonEmpty as NonEmptyArray
import Data.Either (Either(..))
import Data.Foldable (foldl, foldr)
import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (Maybe(..), isJust)
import Data.Set as Set
import Data.String as String
import Data.Tuple (Tuple(..))
import PureScript.Backend.Optimizer.Convert (BackendModule)
import PureScript.Backend.Optimizer.CoreFn (ExprType(..), Ident(..), Literal(..))
import PureScript.Backend.Optimizer.Semantics (NeutralExpr(..))
import PureScript.Backend.Optimizer.Syntax (BackendAccessor(..), BackendOperator(..), BackendOperator1(..), BackendOperator2(..), BackendOperatorNum(..), BackendSyntax(..), Level(..), Pair(..))
import Purust.Cache.Bin as Bin
import Purust.CodeGen.Array.AutoGpu (collectFreeLocals, gpuMinLenForCost, lookupBinder, rustRawWgsl)
import Purust.CodeGen.Array.AutoGpuClosure (buildClosureModulesAndTypes, hasLargeConstIntMulAcross)
import Purust.CodeGen.Array.AutoPar (ParPlan, hasSpecialLocalCapture, hasSpecialLocalCaptureExceptSlices)
import Purust.CodeGen.Array.IntSliceCaps (onlyUsedAsIntArraySlice)
import Purust.CodeGen.TypeRepr (directCallName, freeVariables, localIdentOf, localVarName, sanitizeIdent, stripCodegenWrappers, unwrapType)
import Purust.CodeGen.TypeRepr.Render (float32ExprType, isFloat32Type)
import Purust.CodeGen.Types (ReuseContext)
import Purwgsl.Kernel as Kernel

type GpuFloatPlan =
  { kernelId :: String
  , wgsl :: String
  , wgSize :: Int
  , minLen :: Int
  , dynTripRust :: Maybe { tripExpr :: String, workThreshold :: Int }
  , paramsSetup :: String
  , paramsOpt :: String
  , mixedCapsExpr :: String
  , hasArrayCaps :: Boolean
  , isF64Native :: Boolean
  , outIsF32 :: Boolean
  , outIsF64 :: Boolean
  }

type PreparedFloatCaps =
  { hasParams :: Boolean
  , capBinders :: Array (Tuple (Maybe Ident) Level)
  , capTypes :: Array ExprType
  , mixedCapsExpr :: String
  , arrayCapCount :: Int
  , hasF32ArrayCap :: Boolean
  , hasF64ArrayCap :: Boolean
  , wrapBody :: NeutralExpr -> NeutralExpr
  , paramsSetup :: String
  , paramsOpt :: String
  , expectedStructSize :: Maybe Int
  , expectedFieldNames :: Array String
  }

pad2 :: Int -> String
pad2 n = if n < 10 then "p0" <> show n else "p" <> show n

-- | Recover a runtime loop trip-count expression when a `LetRec` inner loop
-- | compares against a captured `Int` variable or `Array.length capArr`,
-- | so GPU dispatch scales dynamically with `len * trip` instead of a fixed `16`.
extractDynamicTripBound
  :: String
  -> ReuseContext
  -> Map String ExprType
  -> BackendModule
  -> NeutralExpr
  -> Int
  -> Maybe { tripExpr :: String, workThreshold :: Int }
extractDynamicTripBound currentMod reuseContext bound backendMod root perIterOps =
  let
    resolveOuterVar depth paramToArg nm
      | depth <= 0 = Nothing
      | otherwise = case Map.lookup nm paramToArg of
          Just argE -> resolveBoundExpr (depth - 1) paramToArg argE
          Nothing ->
            if not (hasSpecialLocalCapture reuseContext nm) && (map unwrapType (Map.lookup nm bound) == Just Int) then
              Just ("((" <> nm <> ").max(1) as u64)")
            else Nothing
    arrLenExpr depth paramToArg arrE = localVarName arrE >>= \nm ->
      case Map.lookup nm paramToArg of
        Just mapped | depth > 0 -> arrLenExpr (depth - 1) paramToArg mapped
        _ -> case map unwrapType (Map.lookup nm bound) of
          Just (Array _) | not (hasSpecialLocalCaptureExceptSlices reuseContext nm) ->
            let refE = if Set.member nm reuseContext.borrowedRefValVars then nm else "(&" <> nm <> ")"
            in Just ("((" <> refE <> ".array_len()).max(1) as u64)")
          _ -> Nothing
    divArrLen depth paramToArg numE denE = case stripCodegenWrappers denE of
      NeutralExpr (Lit (LitInt d)) | d > 0 ->
        resolveBoundExpr (depth - 1) paramToArg numE <#> \numCode ->
          "((" <> numCode <> " / " <> show d <> "u64).max(1))"
      _ -> Nothing
    findCmpIn paramToArg lpSet e = case stripCodegenWrappers e of
      NeutralExpr (PrimOp (Op2 (OpIntOrd _) a b)) ->
        case localVarName a, localVarName b of
          Just na, Just nb | Set.member na lpSet && not (Set.member nb lpSet) -> resolveOuterVar 8 paramToArg nb
          Just na, Just nb | Set.member nb lpSet && not (Set.member na lpSet) -> resolveOuterVar 8 paramToArg na
          Just na, Just nb | Set.member na lpSet && Set.member nb lpSet ->
            case resolveOuterVar 8 paramToArg nb of
              Just r -> Just r
              Nothing -> resolveOuterVar 8 paramToArg na
          Just na, _ | Set.member na lpSet -> resolveBoundExpr 8 paramToArg b
          _, Just nb | Set.member nb lpSet -> resolveBoundExpr 8 paramToArg a
          _, _ -> Nothing
      NeutralExpr (PrimOp (Op2 OpBooleanAnd a b)) -> case findCmpIn paramToArg lpSet a of
        Just r -> Just r
        Nothing -> findCmpIn paramToArg lpSet b
      NeutralExpr (PrimOp (Op2 OpBooleanOr a b)) -> case findCmpIn paramToArg lpSet a of
        Just r -> Just r
        Nothing -> findCmpIn paramToArg lpSet b
      _ -> Nothing
    resolveBoundExpr depth paramToArg e
      | depth <= 0 = Nothing
      | otherwise = case stripCodegenWrappers e of
          NeutralExpr (Local _ _) -> localVarName e >>= resolveOuterVar (depth - 1) paramToArg
          NeutralExpr (PrimOp (Op1 OpArrayLength arrE)) -> arrLenExpr (depth - 1) paramToArg arrE
          NeutralExpr (App fn args)
            | directCallName currentMod fn == Just "Data_Array_length"
            , [ arrE ] <- NonEmptyArray.toArray args -> arrLenExpr (depth - 1) paramToArg arrE
            | directCallName currentMod fn == Just "Data_EuclideanRing_intDiv"
            , [ numE, denE ] <- NonEmptyArray.toArray args -> divArrLen depth paramToArg numE denE
          NeutralExpr (PrimOp (Op2 (OpIntNum OpDivide) numE denE)) -> divArrLen depth paramToArg numE denE
          _ -> Nothing
    peelParams ps e = case stripCodegenWrappers e of
      NeutralExpr (Abs bs b) -> peelParams (ps <> map (\(Tuple m l) -> localIdentOf m l) (NonEmptyArray.toArray bs)) b
      NeutralExpr (UncurriedAbs bs b) -> peelParams (ps <> map (\(Tuple m l) -> localIdentOf m l) bs) b
      _ -> { ps, body: e }
    collectInitArgs recNm e = case stripCodegenWrappers e of
      NeutralExpr (App fn args) | localVarName fn == Just recNm -> Just (NonEmptyArray.toArray args)
      NeutralExpr (UncurriedApp fn args) | localVarName fn == Just recNm -> Just args
      NeutralExpr (Let _ _ _ b) -> collectInitArgs recNm b
      _ -> Nothing
    findInLetRec paramToArg e = case stripCodegenWrappers e of
      NeutralExpr (Let mbId lvl val b) ->
        let nm = localIdentOf mbId lvl
            env' = if nm == "_" then paramToArg else Map.insert nm val paramToArg
        in findInLetRec env' b
      NeutralExpr (LetRec lvl bs b) ->
        let fromBinds = Array.findMap (\(Tuple (Ident rNm) rhs) ->
              let { ps, body: rBody } = peelParams [] rhs
                  recLocal = localIdentOf (Just (Ident rNm)) lvl
                  initMap = case collectInitArgs recLocal b of
                    Just iArgs | Array.length iArgs == Array.length ps ->
                      Array.foldl (\m (Tuple pn ia) -> Map.insert pn ia m) paramToArg (Array.zip ps iArgs)
                    _ -> paramToArg
                  lpSet = Set.fromFoldable ps
              in findBranchCmp initMap lpSet rBody
            ) (NonEmptyArray.toArray bs)
        in case fromBinds of
          Just r -> Just r
          Nothing -> findInLetRec paramToArg b
      NeutralExpr (Branch bs fb) ->
        case Array.findMap (\(Pair _ a) -> findInLetRec paramToArg a) (NonEmptyArray.toArray bs) of
          Just r -> Just r
          Nothing -> findInLetRec paramToArg fb
      _ -> Nothing
    findBranchCmp paramToArg lpSet e = case stripCodegenWrappers e of
      NeutralExpr (Let _ _ _ b) -> findBranchCmp paramToArg lpSet b
      NeutralExpr (Branch bs _) ->
        Array.findMap (\(Pair c _) -> findCmpIn paramToArg lpSet c) (NonEmptyArray.toArray bs)
      _ -> Nothing
    findInHelperCall e = case stripCodegenWrappers e of
      NeutralExpr (App fn args) -> tryHelper fn (NonEmptyArray.toArray args)
      NeutralExpr (UncurriedApp fn args) -> tryHelper fn args
      NeutralExpr (Let _ _ _ b) -> findInHelperCall b
      _ -> Nothing
    tryHelper fn args = do
      fnNm <- directCallName currentMod fn
      rhs <- Array.findMap (\bg ->
        Array.findMap (\(Tuple (Ident n) ex) ->
          if currentMod <> "_" <> sanitizeIdent n == fnNm then Just ex else Nothing
        ) bg.bindings
      ) backendMod.bindings
      let { ps, body: hBody } = peelParams [] rhs
      if Array.length ps /= Array.length args then Nothing
      else
        let pMap = Map.fromFoldable (Array.zip ps args)
        in findInLetRec pMap hBody
    tripMb = case findInLetRec Map.empty root of
      Just r -> Just r
      Nothing -> findInHelperCall root
  in map (\tripExpr ->
    let effIter = max 8 (min 200 perIterOps)
        workThreshold = max 4000000 (600000000 / effIter)
    in { tripExpr, workThreshold }
  ) tripMb

scalarWord4Expr :: ExprType -> String -> String
scalarWord4Expr ty nm
  | ty == Int = "(" <> nm <> " as i32).to_le_bytes()"
  | ty == Boolean = "(if " <> nm <> " { 1u32 } else { 0u32 }).to_le_bytes()"
  | otherwise = "(" <> nm <> ").to_le_bytes()"

prepareFloatCaptures
  :: String
  -> ReuseContext
  -> Map String ExprType
  -> Boolean
  -> Array String
  -> NeutralExpr
  -> Maybe PreparedFloatCaps
prepareFloatCaptures currentMod reuseContext bound emitF64 localParams body =
  let
    paramSet = Set.fromFoldable (Array.filter (_ /= "_") localParams)
    outerFvs = Array.sort (Array.fromFoldable (Set.difference (freeVariables body) paramSet))
    freeLocals = collectFreeLocals body
    classify acc nm = do
      st <- acc
      rawTy <- Map.lookup nm bound
      let uTy = unwrapType rawTy
      if (uTy == Int || uTy == Boolean || isFloat32Type uTy || (emitF64 && uTy == Number))
           && not (hasSpecialLocalCapture reuseContext nm) then do
        Tuple mbId lvl <- Map.lookup nm freeLocals
        Just (st { scalars = Array.snoc st.scalars { name: nm, mbId, lvl, ty: uTy } })
      else case uTy of
        Array elTy
          | not (hasSpecialLocalCaptureExceptSlices reuseContext nm)
          , not (Set.member nm reuseContext.sliceOnlyIntVars)
          , onlyUsedAsIntArraySlice currentMod nm body ->
              let elU = unwrapType elTy
              in if elU == Int then do
                   Tuple mbId lvl <- Map.lookup nm freeLocals
                   Just (st { arrs = Array.snoc st.arrs { name: nm, mbId, lvl, elTy: Int, kindTag: "0u8" } })
                 else if isFloat32Type elU then do
                   Tuple mbId lvl <- Map.lookup nm freeLocals
                   Just (st { arrs = Array.snoc st.arrs { name: nm, mbId, lvl, elTy: float32ExprType, kindTag: "1u8" } })
                 else if emitF64 && elU == Number then do
                   Tuple mbId lvl <- Map.lookup nm freeLocals
                   Just (st { arrs = Array.snoc st.arrs { name: nm, mbId, lvl, elTy: Number, kindTag: "2u8" } })
                 else Nothing
        _ -> Nothing
  in case foldl classify (Just { scalars: [], arrs: [] }) outerFvs of
    Nothing -> Nothing
    Just { scalars, arrs }
      | Array.length scalars > 16 || Array.length arrs > 4 -> Nothing
      | Array.length scalars > 1 && Array.any (\s -> s.ty == Number) scalars -> Nothing
      | otherwise ->
          let
            arrBinders = map (\a -> Tuple a.mbId a.lvl) arrs
            arrTypes = map (\a -> Array a.elTy) arrs
            arrPairs = map (\a ->
              let refE = if Set.member a.name reuseContext.borrowedRefValVars then a.name else "&" <> a.name
              in "(" <> refE <> ", " <> a.kindTag <> ")"
            ) arrs
            mixedCapsExpr = if Array.null arrPairs then "&[]" else "&[" <> String.joinWith ", " arrPairs <> "]"
            arrayCapCount = Array.length arrs
            hasF32ArrayCap = Array.any (\a -> a.kindTag == "1u8") arrs
            hasF64ArrayCap = Array.any (\a -> a.kindTag == "2u8") arrs
          in case scalars of
            [] -> Just
              { hasParams: false
              , capBinders: arrBinders
              , capTypes: arrTypes
              , mixedCapsExpr
              , arrayCapCount
              , hasF32ArrayCap
              , hasF64ArrayCap
              , wrapBody: identity
              , paramsSetup: ""
              , paramsOpt: "std::option::Option::None"
              , expectedStructSize: Nothing
              , expectedFieldNames: []
              }
            [ c0 ] ->
              let wExpr = scalarWord4Expr c0.ty c0.name
              in Just
                { hasParams: true
                , capBinders: Array.cons (Tuple c0.mbId c0.lvl) arrBinders
                , capTypes: Array.cons c0.ty arrTypes
                , mixedCapsExpr
                , arrayCapCount
                , hasF32ArrayCap
                , hasF64ArrayCap
                , wrapBody: identity
                , paramsSetup: "let __gpu_p0 = " <> wExpr <> ";\n"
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
                      wExpr = scalarWord4Expr c.ty c.name
                  in "__gpu_pb[" <> show off <> ".." <> show (off + 4) <> "].copy_from_slice(&" <> wExpr <> ");\n"
                ) caps
              in Just
                { hasParams: true
                , capBinders: Array.cons (Tuple pId pLvl) arrBinders
                , capTypes: Array.cons pRecTy arrTypes
                , mixedCapsExpr
                , arrayCapCount
                , hasF32ArrayCap
                , hasF64ArrayCap
                , wrapBody
                , paramsSetup: "let mut __gpu_pb = [0u8; " <> show (k * 4) <> "];\n" <> String.joinWith "" packLines
                , paramsOpt: "std::option::Option::Some(&__gpu_pb[..])"
                , expectedStructSize: Just (k * 4)
                , expectedFieldNames: Array.mapWithIndex (\i _ -> pad2 i) caps
                }

verifyFloatParamsLayout :: PreparedFloatCaps -> Kernel.KernelArtifact -> Boolean
verifyFloatParamsLayout cap art = case cap.expectedStructSize of
  Nothing -> true
  Just expectedSz -> case Map.lookup "KernelParams" art.layoutBundle.layouts of
    Nothing -> false
    Just st ->
      st.size == expectedSz
        && Array.length st.fields == Array.length cap.expectedFieldNames
        && Array.all (\(Tuple idx f) ->
            Array.index cap.expectedFieldNames idx == Just f.psName && f.offset == idx * 4
          ) (Array.mapWithIndex Tuple st.fields)

-- | Compile `map[WithIndex]` on `Array Float32` (Phase 11.2) or heavy `Array Number`
-- | (Phase 11.1 `SHADER_F64`, strictly gated by `hasLoop || ops >= 32`).
tryPlanGpuMapFloat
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
  -> Maybe GpuFloatPlan
tryPlanGpuMapFloat currentMod aritiesMap reuseContext bound plan withIndex idxParam elParam elTy0 outTy0 body
  | isJust reuseContext.activeArena || isJust reuseContext.activeScopedEnv = Nothing
  | otherwise = do
      backendMod <- reuseContext.gpuCtx
      let elTy = unwrapType elTy0
          outTy = unwrapType outTy0
          isF32In = isFloat32Type elTy
          isF64In = elTy == Number
          outIsF32 = isFloat32Type outTy
          outIsF64 = outTy == Number
          okPair =
            (isF32In && (outIsF32 || outTy == Int))
              || (isF64In && outIsF64 && (plan.hasLoop || plan.estimatedOps >= 32))
      if not okPair then Nothing
      else if hasLargeConstIntMulAcross currentMod reuseContext.extGpuMods backendMod body then Nothing
      else do
        let localParams = if withIndex then [ idxParam, elParam ] else [ elParam ]
        cap <- prepareFloatCaptures currentMod reuseContext bound isF64In localParams body
        let worthIt =
              if isF64In then cap.arrayCapCount == 0 && (plan.hasLoop || plan.estimatedOps >= 32)
              else if cap.arrayCapCount == 0 then plan.hasLoop || plan.estimatedOps >= 16
              else plan.hasLoop || plan.estimatedOps >= 12
        if not worthIt then Nothing
        else do
          let freeLocals = collectFreeLocals body
              elBinder = lookupBinder freeLocals elParam (-91)
              idxBinder = lookupBinder freeLocals idxParam (-92)
              bindersArr = cap.capBinders <> (if withIndex then [ idxBinder, elBinder ] else [ elBinder ])
              argTypes = cap.capTypes <> (if withIndex then [ Int, elTy ] else [ elTy ])
          bindersNe <- NonEmptyArray.fromArray bindersArr
          let entryTy = Func argTypes outTy
              entryExpr = NeutralExpr (Typed entryTy (NeutralExpr (Abs bindersNe (cap.wrapBody body))))
              entryIdent = Ident "__purust_gpu_map_flt"
          ctx <- buildClosureModulesAndTypes currentMod aritiesMap reuseContext.extGpuMods backendMod entryIdent entryTy entryExpr
          let opts = Kernel.defaultKernelOptions { emitNativeF64 = isF64In }
              compiled =
                if cap.arrayCapCount > 0 then
                  Kernel.tryCompileMapWithCapsKernel opts
                    { mainModule: backendMod.name, targetFn: ctx.entryQual, withIndex, hasParams: cap.hasParams, arrayCapCount: cap.arrayCapCount }
                    ctx.rawTypes ctx.newtypeInfo ctx.modules
                else
                  Kernel.tryCompileMapKernel opts
                    { mainModule: backendMod.name, targetFn: ctx.entryQual, withIndex, hasParams: cap.hasParams }
                    ctx.rawTypes ctx.newtypeInfo ctx.modules
          case compiled of
            Left _ -> Nothing
            Right art ->
              if not (verifyFloatParamsLayout cap art) then Nothing
              else
                let kernelId = "gpu_" <> String.take 16 (Bin.sha256Utf8 art.wgsl)
                    minLen = gpuMinLenForCost plan.estimatedOps art.cost.estimatedOps
                    dynTripRust = if plan.hasLoop then extractDynamicTripBound currentMod reuseContext bound backendMod body (max 8 (art.cost.estimatedOps / 16)) else Nothing
                in Just
                  { kernelId
                  , wgsl: art.wgsl
                  , wgSize: art.workgroupSize
                  , minLen
                  , dynTripRust
                  , paramsSetup: cap.paramsSetup
                  , paramsOpt: cap.paramsOpt
                  , mixedCapsExpr: cap.mixedCapsExpr
                  , hasArrayCaps: cap.arrayCapCount > 0
                  , isF64Native: isF64In
                  , outIsF32
                  , outIsF64
                  }

-- | Compile `map[WithIndex] f (range lo hi)` producing `Array Float32` / `Array Int`
-- | (with read-only `Array Float32`/`Array Int` captures) or heavy `SHADER_F64` `Array Number`.
tryPlanGpuRangeMapFloat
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
  -> Maybe GpuFloatPlan
tryPlanGpuRangeMapFloat currentMod aritiesMap reuseContext bound plan withIndex idxParam elParam outTy0 body
  | isJust reuseContext.activeArena || isJust reuseContext.activeScopedEnv = Nothing
  | otherwise = do
      backendMod <- reuseContext.gpuCtx
      let outTy = unwrapType outTy0
          outIsF32 = isFloat32Type outTy
          outIsF64 = outTy == Number
          emitF64 = outIsF64 || (outTy == Int && (plan.hasLoop || plan.estimatedOps >= 32))
      if not outIsF32 && not outIsF64 && outTy /= Int then Nothing
      else if hasLargeConstIntMulAcross currentMod reuseContext.extGpuMods backendMod body then Nothing
      else do
        let localParams = if withIndex then [ idxParam, elParam ] else [ elParam ]
            -- Prefer FP32 first; only try SHADER_F64 when output is Number or an Array Number capture is present
            capMb = case prepareFloatCaptures currentMod reuseContext bound false localParams body of
              Just c | outIsF32 || c.hasF32ArrayCap -> Just { cap: c, isF64: false }
              _ ->
                if emitF64 && (plan.hasLoop || plan.estimatedOps >= 32) then
                  prepareFloatCaptures currentMod reuseContext bound true localParams body >>= \c ->
                    if outIsF64 || c.hasF64ArrayCap then Just { cap: c, isF64: true } else Nothing
                else Nothing
        { cap, isF64 } <- capMb
        let worthIt =
              if isF64 then plan.hasLoop || plan.estimatedOps >= 32
              else if cap.arrayCapCount == 0 then plan.hasLoop || plan.estimatedOps >= 16
              else plan.hasLoop || plan.estimatedOps >= 12
        if not worthIt then Nothing
        else do
          let freeLocals = collectFreeLocals body
              elBinder = lookupBinder freeLocals elParam (-91)
              idxBinder = lookupBinder freeLocals idxParam (-92)
              bindersArr = cap.capBinders <> (if withIndex then [ idxBinder, elBinder ] else [ elBinder ])
              argTypes = cap.capTypes <> (if withIndex then [ Int, Int ] else [ Int ])
          bindersNe <- NonEmptyArray.fromArray bindersArr
          let entryTy = Func argTypes outTy
              entryExpr = NeutralExpr (Typed entryTy (NeutralExpr (Abs bindersNe (cap.wrapBody body))))
              entryIdent = Ident "__purust_gpu_range_flt"
          ctx <- buildClosureModulesAndTypes currentMod aritiesMap reuseContext.extGpuMods backendMod entryIdent entryTy entryExpr
          let opts = Kernel.defaultKernelOptions { emitNativeF64 = isF64 }
              spec =
                { mainModule: backendMod.name
                , targetFn: ctx.entryQual
                , withIndex
                , hasParams: cap.hasParams
                , arrayCapCount: cap.arrayCapCount
                }
          case Kernel.tryCompileRangeMapKernel opts spec ctx.rawTypes ctx.newtypeInfo ctx.modules of
            Left _ -> Nothing
            Right art ->
              if not (verifyFloatParamsLayout cap art) then Nothing
              else
                let kernelId = "gpu_" <> String.take 16 (Bin.sha256Utf8 art.wgsl)
                    -- Zero-upload range FP32 kernels (e.g. N-body/raytrace/k-means) have O(N*M) work
                    minLen = gpuMinLenForCost plan.estimatedOps art.cost.estimatedOps
                    dynTripRust = if plan.hasLoop then extractDynamicTripBound currentMod reuseContext bound backendMod body (max 8 (art.cost.estimatedOps / 16)) else Nothing
                in Just
                  { kernelId
                  , wgsl: art.wgsl
                  , wgSize: art.workgroupSize
                  , minLen
                  , dynTripRust
                  , paramsSetup: cap.paramsSetup
                  , paramsOpt: cap.paramsOpt
                  , mixedCapsExpr: cap.mixedCapsExpr
                  , hasArrayCaps: cap.arrayCapCount > 0
                  , isF64Native: isF64
                  , outIsF32
                  , outIsF64
                  }

-- | Compile `zipWith` on `Array Float32` (Phase 11.2) or heavy `Array Number` (Phase 11.1 `SHADER_F64`).
tryPlanGpuZipWithFloat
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
  -> Maybe GpuFloatPlan
tryPlanGpuZipWithFloat currentMod aritiesMap reuseContext bound plan p0 p1 t0 t1 outTy0 body
  | isJust reuseContext.activeArena || isJust reuseContext.activeScopedEnv = Nothing
  | otherwise = do
      backendMod <- reuseContext.gpuCtx
      let aTy = unwrapType t0
          bTy = unwrapType t1
          outTy = unwrapType outTy0
          isF32 = isFloat32Type aTy && isFloat32Type bTy && isFloat32Type outTy && (plan.hasLoop || plan.estimatedOps >= 16)
          isF64 = aTy == Number && bTy == Number && outTy == Number && (plan.hasLoop || plan.estimatedOps >= 32)
      if not isF32 && not isF64 then Nothing
      else if hasLargeConstIntMulAcross currentMod reuseContext.extGpuMods backendMod body then Nothing
      else do
        cap <- prepareFloatCaptures currentMod reuseContext bound isF64 [ p0, p1 ] body
        if cap.arrayCapCount > 0 then Nothing
        else do
          let freeLocals = collectFreeLocals body
              b0 = lookupBinder freeLocals p0 (-93)
              b1 = lookupBinder freeLocals p1 (-94)
              bindersArr = cap.capBinders <> [ b0, b1 ]
              argTypes = cap.capTypes <> [ aTy, bTy ]
          bindersNe <- NonEmptyArray.fromArray bindersArr
          let entryTy = Func argTypes outTy
              entryExpr = NeutralExpr (Typed entryTy (NeutralExpr (Abs bindersNe (cap.wrapBody body))))
              entryIdent = Ident "__purust_gpu_zip_flt"
          ctx <- buildClosureModulesAndTypes currentMod aritiesMap reuseContext.extGpuMods backendMod entryIdent entryTy entryExpr
          let opts = Kernel.defaultKernelOptions { emitNativeF64 = isF64 }
              spec = { mainModule: backendMod.name, targetFn: ctx.entryQual, hasParams: cap.hasParams }
          case Kernel.tryCompileZipWithKernel opts spec ctx.rawTypes ctx.newtypeInfo ctx.modules of
            Left _ -> Nothing
            Right art ->
              if not (verifyFloatParamsLayout cap art) then Nothing
              else
                let kernelId = "gpu_" <> String.take 16 (Bin.sha256Utf8 art.wgsl)
                    minLen = gpuMinLenForCost plan.estimatedOps art.cost.estimatedOps
                in Just
                  { kernelId
                  , wgsl: art.wgsl
                  , wgSize: art.workgroupSize
                  , minLen
                  , dynTripRust: Nothing
                  , paramsSetup: cap.paramsSetup
                  , paramsOpt: cap.paramsOpt
                  , mixedCapsExpr: "&[]"
                  , hasArrayCaps: false
                  , isF64Native: isF64
                  , outIsF32: isF32
                  , outIsF64: isF64
                  }

wrapGpu3TierMapF32 :: GpuFloatPlan -> String -> String -> String
wrapGpu3TierMapF32 g sliceVar cpu2TierArm =
  let
    baseGuard = case g.dynTripRust of
      Just dt ->
        "(" <> sliceVar <> ".len() >= 4096usize && (" <> sliceVar <> ".len() as u128) * (" <> dt.tripExpr <> " as u128) >= (purust_gpu::effective_gpu_min_len(" <> show dt.workThreshold <> "usize, true) as u128))"
      Nothing ->
        sliceVar <> ".len() >= purust_gpu::effective_gpu_min_len(" <> show g.minLen <> "usize, true)"
    guardCond =
      if g.hasArrayCaps then
        "(" <> baseGuard <> " || (" <> sliceVar <> ".len() >= 1024usize && purust_gpu::any_mixed_cap_is_gpu_resident(" <> g.mixedCapsExpr <> ")))"
      else baseGuard
    fnName = if g.outIsF32 then "try_map_f32_resident_with_caps" else "try_map_f32_to_i32_resident"
  in
    "{\n"
      <> "            let __gpu_res: std::option::Option<crate::UnknownType> = if " <> guardCond <> " {\n"
      <> "                const __GPU_WGSL: &str = " <> rustRawWgsl g.wgsl <> ";\n"
      <> "                " <> g.paramsSetup
      <> "                purust_gpu::" <> fnName <> "(" <> show g.kernelId <> ", __GPU_WGSL, " <> show g.wgSize <> "u32, " <> sliceVar <> ", " <> g.paramsOpt <> ", " <> g.mixedCapsExpr <> ")\n"
      <> "            } else { std::option::Option::None };\n"
      <> "            if let std::option::Option::Some(__gpu_v) = __gpu_res { __gpu_v } else {\n"
      <> cpu2TierArm <> "\n"
      <> "            }\n"
      <> "        }"

wrapGpuResidentMapF32Opt :: GpuFloatPlan -> String -> String
wrapGpuResidentMapF32Opt g nativeVar =
  "{\n"
    <> "                const __GPU_WGSL: &str = " <> rustRawWgsl g.wgsl <> ";\n"
    <> "                " <> g.paramsSetup
    <> "                if " <> nativeVar <> ".len() >= 1024usize { purust_gpu::try_map_f32_from_native_with_caps(" <> show g.kernelId <> ", __GPU_WGSL, " <> show g.wgSize <> "u32, " <> nativeVar <> ", " <> g.paramsOpt <> ", " <> g.mixedCapsExpr <> ") } else { std::option::Option::None }\n"
    <> "            }"

wrapGpu3TierMapF64 :: GpuFloatPlan -> String -> String -> String
wrapGpu3TierMapF64 g sliceVar cpu2TierArm =
  "{\n"
    <> "            let __gpu_res: std::option::Option<crate::UnknownType> = if " <> sliceVar <> ".len() >= purust_gpu::effective_gpu_min_len(" <> show g.minLen <> "usize, true) && purust_gpu::has_shader_f64() {\n"
    <> "                const __GPU_WGSL: &str = " <> rustRawWgsl g.wgsl <> ";\n"
    <> "                " <> g.paramsSetup
    <> "                purust_gpu::try_map_f64_to_f64(" <> show g.kernelId <> ", __GPU_WGSL, " <> show g.wgSize <> "u32, " <> sliceVar <> ", " <> g.paramsOpt <> ").map(crate::mk_number_array)\n"
    <> "            } else { std::option::Option::None };\n"
    <> "            if let std::option::Option::Some(__gpu_v) = __gpu_res { __gpu_v } else {\n"
    <> cpu2TierArm <> "\n"
    <> "            }\n"
    <> "        }"

wrapGpu3TierRangeMapFloat :: GpuFloatPlan -> Boolean -> String -> String
wrapGpu3TierRangeMapFloat g bidir cpu2TierArm =
  let
    bidirStr = if bidir then "true" else "false"
    hasUploadStr = if g.hasArrayCaps then "true" else "false"
    baseGuard = case g.dynTripRust of
      Just dt ->
        "(__mr_len >= 4096u64 && (__mr_len as u128) * (" <> dt.tripExpr <> " as u128) >= (purust_gpu::effective_gpu_min_len(" <> show dt.workThreshold <> "usize, " <> hasUploadStr <> ") as u128))"
      Nothing ->
        "__mr_len >= (purust_gpu::effective_gpu_min_len(" <> show g.minLen <> "usize, " <> hasUploadStr <> ") as u64)"
    guardCond =
      if g.isF64Native then
        baseGuard <> " && purust_gpu::has_shader_f64()"
      else if g.hasArrayCaps then
        "(" <> baseGuard <> " || (__mr_len >= 1024u64 && purust_gpu::any_mixed_cap_is_gpu_resident(" <> g.mixedCapsExpr <> ")))"
      else baseGuard
    gpuCall =
      if g.isF64Native then
        "purust_gpu::try_map_range_f64(" <> show g.kernelId <> ", __GPU_WGSL, " <> show g.wgSize <> "u32, __mr_lo, __mr_hi, " <> bidirStr <> ", " <> (if g.outIsF64 then "true" else "false") <> ", " <> g.paramsOpt <> ", " <> g.mixedCapsExpr <> ")"
      else
        "purust_gpu::try_map_range_mixed_resident(" <> show g.kernelId <> ", __GPU_WGSL, " <> show g.wgSize <> "u32, __mr_lo, __mr_hi, " <> bidirStr <> ", " <> (if g.outIsF32 then "true" else "false") <> ", " <> g.paramsOpt <> ", " <> g.mixedCapsExpr <> ")"
  in
    "let __gpu_res: std::option::Option<crate::UnknownType> = if " <> guardCond <> " {\n"
      <> "            const __GPU_WGSL: &str = " <> rustRawWgsl g.wgsl <> ";\n"
      <> "            " <> g.paramsSetup
      <> "            " <> gpuCall <> "\n"
      <> "        } else { std::option::Option::None };\n"
      <> "        if let std::option::Option::Some(__gpu_v) = __gpu_res { __gpu_v } else {\n"
      <> cpu2TierArm <> "\n"
      <> "        }"

wrapGpu3TierZipWithFloat :: GpuFloatPlan -> String -> String -> String -> String -> String
wrapGpu3TierZipWithFloat g nVar aVar bVar fallbackExpr =
  if g.isF64Native then
    "{\n"
      <> "    let __gpu_res: std::option::Option<crate::UnknownType> = if " <> nVar <> " >= purust_gpu::effective_gpu_min_len(" <> show g.minLen <> "usize, true) && purust_gpu::has_shader_f64() {\n"
      <> "        if let (purust_core::IntItemsRef::Numbers(__ga), purust_core::IntItemsRef::Numbers(__gb)) = (purust_core::IntItemsRef::from(&" <> aVar <> "), purust_core::IntItemsRef::from(&" <> bVar <> ")) {\n"
      <> "            const __GPU_WGSL: &str = " <> rustRawWgsl g.wgsl <> ";\n"
      <> "            " <> g.paramsSetup
      <> "            purust_gpu::try_zip_with_f64(" <> show g.kernelId <> ", __GPU_WGSL, " <> show g.wgSize <> "u32, __ga.as_slice(), __gb.as_slice(), " <> g.paramsOpt <> ").map(crate::mk_number_array)\n"
      <> "        } else { std::option::Option::None }\n"
      <> "    } else { std::option::Option::None };\n"
      <> "    if let std::option::Option::Some(__gpu_v) = __gpu_res { __gpu_v } else {\n"
      <> fallbackExpr <> "\n"
      <> "    }\n}"
  else
    "{\n"
      <> "    let __gpu_res: std::option::Option<crate::UnknownType> = if " <> nVar <> " >= purust_gpu::effective_gpu_min_len(" <> show g.minLen <> "usize, true) || (" <> nVar <> " >= 1024usize && purust_gpu::either_f32_is_gpu_resident(&" <> aVar <> ", &" <> bVar <> ")) {\n"
      <> "        const __GPU_WGSL: &str = " <> rustRawWgsl g.wgsl <> ";\n"
      <> "        " <> g.paramsSetup
      <> "        purust_gpu::try_zip_with_f32_resident(" <> show g.kernelId <> ", __GPU_WGSL, " <> show g.wgSize <> "u32, &" <> aVar <> ", &" <> bVar <> ", " <> g.paramsOpt <> ")\n"
      <> "    } else { std::option::Option::None };\n"
      <> "    if let std::option::Option::Some(__gpu_v) = __gpu_res { __gpu_v } else {\n"
      <> fallbackExpr <> "\n"
      <> "    }\n}"
