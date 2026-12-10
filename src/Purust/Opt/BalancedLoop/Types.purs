-- | Shared specification and environment types for balanced binary-tree slab specialization.
module Purust.Opt.BalancedLoop.Types
  ( BalancedEnv
  , BalancedSlabPair
  , BalancedResult
  , TreeLayout
  , FnDef
  , RotFieldVal(..)
  , RotationCase
  , BalancerSpec
  , DescentAction(..)
  , DescentTree(..)
  , InserterSpec
  , NormalizerSpec
  , BuildStep(..)
  , BuildTree(..)
  , BuilderSpec
  , ConsumerSpec
  ) where

import Prelude
import Data.Map (Map)
import Data.Set (Set)
import Data.Tuple (Tuple)
import PureScript.Backend.Optimizer.Convert (BackendBindingGroup)
import PureScript.Backend.Optimizer.CoreFn (DataDecl, ExprType, Ident, ModuleName)
import PureScript.Backend.Optimizer.Semantics (NeutralExpr)

type BalancedEnv =
  { modName :: ModuleName
  , modNameStr :: String
  , dataDecls :: Array DataDecl
  , namedGroups :: Array (BackendBindingGroup Ident NeutralExpr)
  , plainTrees :: Set String
  , closedCalls :: Set String
  , representation :: ExprType -> String
  , copyScalar :: ExprType -> Boolean
  , copyEnum :: ExprType -> Boolean
  , sanitizeIdent :: String -> String
  , inferType :: NeutralExpr -> ExprType
  , extractArgs :: ExprType -> Array ExprType
  , extractRet :: ExprType -> ExprType
  , emitExpr :: Map String ExprType -> NeutralExpr -> String
  , freeVars :: NeutralExpr -> Set String
  }

type BalancedSlabPair =
  { consumer :: String
  , consumerSlab :: String
  , consumerTreeArgIdx :: Int
  , builder :: String
  , builderSlab :: String
  , builderTreeArgIdx :: Int
  , builderScalarArgTypes :: Array ExprType
  , consumerOtherArgTypes :: Array ExprType
  , consumerRetType :: ExprType
  , emptyCtorName :: String
  , treeTypeName :: String
  }

type BalancedResult =
  { code :: String
  , pairs :: Array BalancedSlabPair
  }

type TreeLayout =
  { typeName :: String
  , emptyCtor :: String
  , nodeCtor :: String
  , fields :: Array ExprType
  , selfRepr :: String
  , leftIdx :: Int
  , rightIdx :: Int
  }

type FnDef =
  { ident :: String
  , fullName :: String
  , params :: Array String
  , argTypes :: Array ExprType
  , retType :: ExprType
  , body :: NeutralExpr
  , recursive :: Boolean
  }

data RotFieldVal
  = RFSubtree (Array Int)
  | RFScalar (Array Int)
  | RFEnum String
  | RFCell String

derive instance Eq RotFieldVal

type RotationCase =
  { childSlot :: Int
  , grandSlot :: Int
  , rootFields :: Array RotFieldVal
  , leftFields :: Array RotFieldVal
  , rightFields :: Array RotFieldVal
  }

type BalancerSpec =
  { fn :: FnDef
  , layout :: TreeLayout
  , fieldParams :: Array Int
  , tagIdx :: Int
  , tagTypeRepr :: String
  , guardTag :: String
  , triggerTag :: String
  , rotations :: Array RotationCase
  }

data DescentAction
  = DescendLeft
  | DescendRight
  | KeepUnchanged

data DescentTree
  = DescentLeaf DescentAction
  | DescentBranch NeutralExpr DescentTree DescentTree
  | DescentLet String NeutralExpr DescentTree

type InserterSpec =
  { fn :: FnDef
  , bal :: BalancerSpec
  , treeArgIdx :: Int
  , scalarIndices :: Array Int
  , leafScalars :: Array (Tuple Int NeutralExpr)
  , descent :: DescentTree
  }

type NormalizerSpec =
  { fn :: FnDef
  , ins :: InserterSpec
  , treeArgIdx :: Int
  , scalarIndices :: Array Int
  , insScalarArgs :: Array NeutralExpr
  }

data BuildStep
  = BuildDone Boolean
  | BuildRecurse (Array NeutralExpr) (Array NeutralExpr)

data BuildTree
  = BuildLeaf BuildStep
  | BuildBranch NeutralExpr BuildTree BuildTree
  | BuildLet String NeutralExpr BuildTree

type BuilderSpec =
  { fn :: FnDef
  , norm :: NormalizerSpec
  , treeArgIdx :: Int
  , scalarIndices :: Array Int
  , body :: BuildTree
  }

type ConsumerSpec =
  { fn :: FnDef
  , layout :: TreeLayout
  , treeArgIdx :: Int
  , otherIndices :: Array Int
  }
