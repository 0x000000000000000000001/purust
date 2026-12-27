-- | Shared Phase 8 cross-module purity, GPU closure, ST worker, and routing-explanation types.
module Purust.CodeGen.Array.RoutingTypes
  ( PureFnInfo
  , GpuExportMod
  , STArrElemKind(..)
  , STWorkerRetKind(..)
  , STWorkerParam
  , STWorkerSpec
  , StringIntoSpec
  , CrossModuleRouting
  , emptyCrossModuleRouting
  ) where

import Prelude
import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (Maybe)
import Data.Set (Set)
import Data.Tuple (Tuple)
import PureScript.Backend.Optimizer.CoreFn (DataDecl, ExprType, Ident, ModuleName)
import PureScript.Backend.Optimizer.Semantics (NeutralExpr)

data STArrElemKind
  = STArrInt
  | STArrNumber
  | STArrBool
  | STArrAdt String (Array String) String
  | STArrBoxed

derive instance eqSTArrElemKind :: Eq STArrElemKind
derive instance ordSTArrElemKind :: Ord STArrElemKind

data STWorkerRetKind
  = STRetBoxed
  | STRetScalar ExprType
  | STRetRecord (Array (Tuple String ExprType))

derive instance eqSTWorkerRetKind :: Eq STWorkerRetKind

type STWorkerParam = { paramIdx :: Int, elemKind :: STArrElemKind, readOnly :: Boolean }

type STWorkerSpec =
  { workerName :: String
  , arity :: Int
  , captures :: Array String
  , borrowedRefCaps :: Set String
  , borrowedRefParams :: Set Int
  , stParams :: Array STWorkerParam
  , borrowedAdtParam :: Maybe { paramIdx :: Int, adtRepr :: String, innerAdt :: String }
  , retKind :: STWorkerRetKind
  }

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

type StringIntoSpec =
  { arity :: Int
  , fnPath :: String
  , isPublic :: Boolean
  , adtBorrow :: Maybe { paramIdx :: Int, adtRepr :: String, innerAdt :: String }
  , strBorrow :: Maybe (Set Int)
  , asciiIdxs :: Array Int
  }

-- | Cross-module routing context passed into per-module Rust codegen.
type CrossModuleRouting =
  { externalPureFns :: Map String PureFnInfo
  , externalGpuMods :: Map String GpuExportMod
  , externalStringInto :: Map String StringIntoSpec
  , explainRouting :: Boolean
  }

emptyCrossModuleRouting :: CrossModuleRouting
emptyCrossModuleRouting =
  { externalPureFns: Map.empty
  , externalGpuMods: Map.empty
  , externalStringInto: Map.empty
  , explainRouting: false
  }
