-- | Phase 9.2 3-tier CPU/GPU routing for `Data.Array.filter` and
-- | `Data.Array.mapMaybe` via 2-pass order-preserving WGSL stream compaction.
module Purust.CodeGen.Array.AutoGpuCompact
  ( GpuCompactPlan
  , tryPlanGpuFilter
  , tryPlanGpuMapMaybe
  , wrapGpu3TierFilterI32
  , wrapGpu3TierMapMaybeI32
  ) where

import Prelude

import Data.Array.NonEmpty as NonEmptyArray
import Data.Either (Either(..))
import Data.Map (Map)
import Data.Maybe (Maybe(..), isJust)
import Data.String as String
import PureScript.Backend.Optimizer.CoreFn (ExprType(..), Ident(..))
import PureScript.Backend.Optimizer.Semantics (NeutralExpr(..))
import PureScript.Backend.Optimizer.Syntax (BackendSyntax(..))
import Purust.Cache.Bin as Bin
import Purust.CodeGen.Array.AutoGpu (collectFreeLocals, gpuMinLenForCost, gpuWorthTrying, lookupBinder, prepareCaptures, rustRawWgsl, verifyParamsStructLayout)
import Purust.CodeGen.Array.AutoGpuClosure (buildClosureModulesAndTypes, hasLargeConstIntMulAcross)
import Purust.CodeGen.Array.AutoPar (ParPlan)
import Purust.CodeGen.TypeRepr (unwrapType)
import Purust.CodeGen.Types (ReuseContext)
import Purwgsl.Kernel as Kernel

type GpuCompactPlan =
  { kernelId :: String
  , wgsl :: String
  , wgSize :: Int
  , minLen :: Int
  , paramsSetup :: String
  , paramsOpt :: String
  }

tryPlanGpuFilter
  :: String
  -> Map String ExprType
  -> ReuseContext
  -> Map String ExprType
  -> ParPlan
  -> String
  -> ExprType
  -> NeutralExpr
  -> Maybe GpuCompactPlan
tryPlanGpuFilter currentMod aritiesMap reuseContext bound plan elParam elTy0 body
  | isJust reuseContext.activeArena || isJust reuseContext.activeScopedEnv = Nothing
  | isJust reuseContext.targetArrayPush = Nothing
  | not (gpuWorthTrying plan) = Nothing
  | otherwise = do
      backendMod <- reuseContext.gpuCtx
      let inTy = unwrapType elTy0
      if inTy /= Int && inTy /= Any then Nothing
      else if hasLargeConstIntMulAcross currentMod reuseContext.extGpuMods backendMod body then Nothing
      else do
        cap <- prepareCaptures reuseContext bound [ elParam ] body
        let
          freeLocals = collectFreeLocals body
          elB = lookupBinder freeLocals elParam (-91)
          bindersArr = cap.capBinders <> [ elB ]
          argTypes = cap.capTypes <> [ Int ]
        bindersNe <- NonEmptyArray.fromArray bindersArr
        let
          entryTy = Func argTypes Boolean
          entryExpr = NeutralExpr (Typed entryTy (NeutralExpr (Abs bindersNe (cap.wrapBody body))))
          entryIdent = Ident "__purust_gpu_filter"
        ctx <- buildClosureModulesAndTypes currentMod aritiesMap reuseContext.extGpuMods backendMod entryIdent entryTy entryExpr
        let
          spec =
            { mainModule: backendMod.name
            , predFn: ctx.entryQual
            , hasParams: cap.hasParams
            }
        case Kernel.tryCompileFilterKernel Kernel.defaultKernelOptions spec ctx.rawTypes ctx.newtypeInfo ctx.modules of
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

tryPlanGpuMapMaybe
  :: String
  -> Map String ExprType
  -> ReuseContext
  -> Map String ExprType
  -> ParPlan
  -> String
  -> ExprType
  -> NeutralExpr
  -> Maybe GpuCompactPlan
tryPlanGpuMapMaybe currentMod aritiesMap reuseContext bound plan elParam elTy0 body
  | isJust reuseContext.activeArena || isJust reuseContext.activeScopedEnv = Nothing
  | isJust reuseContext.targetArrayPush = Nothing
  | not (gpuWorthTrying plan) = Nothing
  | otherwise = do
      backendMod <- reuseContext.gpuCtx
      let inTy = unwrapType elTy0
      if inTy /= Int && inTy /= Any then Nothing
      else if hasLargeConstIntMulAcross currentMod reuseContext.extGpuMods backendMod body then Nothing
      else do
        cap <- prepareCaptures reuseContext bound [ elParam ] body
        let
          freeLocals = collectFreeLocals body
          elB = lookupBinder freeLocals elParam (-91)
          bindersArr = cap.capBinders <> [ elB ]
          argTypes = cap.capTypes <> [ Int ]
        bindersNe <- NonEmptyArray.fromArray bindersArr
        let
          maybeIntTy = ADT "Data.Maybe.Maybe" [ "Data", "Maybe" ] [ Int ]
          entryTy = Func argTypes maybeIntTy
          entryExpr = NeutralExpr (Typed entryTy (NeutralExpr (Abs bindersNe (cap.wrapBody body))))
          entryIdent = Ident "__purust_gpu_map_maybe"
        ctx <- buildClosureModulesAndTypes currentMod aritiesMap reuseContext.extGpuMods backendMod entryIdent entryTy entryExpr
        let
          spec =
            { mainModule: backendMod.name
            , mapFn: ctx.entryQual
            , hasParams: cap.hasParams
            }
        case Kernel.tryCompileMapMaybeKernel Kernel.defaultKernelOptions spec ctx.rawTypes ctx.newtypeInfo ctx.modules of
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

wrapGpu3TierCompact :: String -> Maybe GpuCompactPlan -> String -> String -> String
wrapGpu3TierCompact _ Nothing _ cpuBody = cpuBody
wrapGpu3TierCompact fnName (Just g) arrVar cpuBody =
  "    let __gpu_cmp_n = " <> arrVar <> ".array_len();\n"
    <> "    let __gpu_cmp: std::option::Option<crate::UnknownType> = if __gpu_cmp_n >= purust_gpu::effective_gpu_min_len(" <> show g.minLen <> "usize, true) || (__gpu_cmp_n >= 1024usize && purust_gpu::is_gpu_resident_i32(&" <> arrVar <> ")) {\n"
    <> "        const __GPU_WGSL: &str = " <> rustRawWgsl g.wgsl <> ";\n"
    <> "        " <> g.paramsSetup
    <> "        purust_gpu::" <> fnName <> "(" <> show g.kernelId <> ", __GPU_WGSL, " <> show g.wgSize <> "u32, &" <> arrVar <> ", " <> g.paramsOpt <> ")\n"
    <> "    } else { std::option::Option::None };\n"
    <> "    if let std::option::Option::Some(__gpu_v) = __gpu_cmp { __gpu_v } else {\n"
    <> cpuBody <> "\n"
    <> "    }"

wrapGpu3TierFilterI32 :: Maybe GpuCompactPlan -> String -> String -> String
wrapGpu3TierFilterI32 = wrapGpu3TierCompact "try_filter_i32_resident"

wrapGpu3TierMapMaybeI32 :: Maybe GpuCompactPlan -> String -> String -> String
wrapGpu3TierMapMaybeI32 = wrapGpu3TierCompact "try_map_maybe_i32_resident"
