-- | Shared Phase 8 cross-module purity, GPU closure, and routing-explanation types.
module Purust.CodeGen.Array.RoutingTypes
  ( PureFnInfo
  , GpuExportMod
  , CrossModuleRouting
  , emptyCrossModuleRouting
  ) where

import Data.Map (Map)
import Data.Map as Map
import Data.Set (Set)
import Data.Tuple (Tuple)
import PureScript.Backend.Optimizer.CoreFn (DataDecl, ExprType, Ident, ModuleName)
import PureScript.Backend.Optimizer.Semantics (NeutralExpr)

-- | Compact per-function purity and cost summary propagated across modules
-- | and persisted in `.purust-cache` metadata.
type PureFnInfo =
  { cost :: Int
  , hasLoop :: Boolean
  , sendSyncRc :: Boolean
  , sendSyncArc :: Boolean
  , wgslEligible :: Boolean
  }

-- | Minimal GPU-eligible slice of an upstream module (only `wgslEligible`
-- | bindings, flat GPU-compatible `dataDecls`, and newtype erasure sets).
type GpuExportMod =
  { name :: ModuleName
  , dataDecls :: Array DataDecl
  , bindings :: Array (Tuple Ident NeutralExpr)
  , arities :: Map String ExprType
  , newtypeTypes :: Set String
  , newtypeCtors :: Set String
  }

-- | Cross-module routing context passed into per-module Rust codegen.
type CrossModuleRouting =
  { externalPureFns :: Map String PureFnInfo
  , externalGpuMods :: Map String GpuExportMod
  , explainRouting :: Boolean
  }

emptyCrossModuleRouting :: CrossModuleRouting
emptyCrossModuleRouting =
  { externalPureFns: Map.empty
  , externalGpuMods: Map.empty
  , explainRouting: false
  }
