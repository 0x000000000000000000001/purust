-- | Shared context record passed across specialized FoldArray sub-emitters.
module Purust.CodeGen.Array.EmitFoldTypes
  ( FoldCtx
  ) where

import Prelude
import Data.Map as Map
import Data.Maybe (Maybe)
import Data.Set as Set
import Data.Tuple (Tuple)
import PureScript.Backend.Optimizer.CoreFn (ExprType)
import PureScript.Backend.Optimizer.Semantics (NeutralExpr)
import Purust.CodeGen.Types (EmitExprFn, ReuseContext)
import Purust.DataLayout (ValueEnums)
import Purust.MapIntrinsics (MapCall)

type FoldCtx =
  { emitExpr :: EmitExprFn
  , renames :: Map.Map String String
  , valueEnums :: ValueEnums
  , currentMod :: String
  , allZeroArity :: Set.Set String
  , reuseContext :: ReuseContext
  , aritiesMap :: Map.Map String ExprType
  , globalClassFields :: Map.Map String (Array (Tuple String ExprType))
  , bound :: Map.Map String ExprType
  , alive :: Set.Set String
  , isRight :: Boolean
  , fExpr :: NeutralExpr
  , init :: NeutralExpr
  , arr :: NeutralExpr
  , boxToWithAlive :: ExprType -> Map.Map String ExprType -> Set.Set String -> NeutralExpr -> String
  , accTy :: ExprType
  , elTy :: ExprType
  , accTyStr :: String
  , initCode :: String
  , arrCode :: String
  , body :: NeutralExpr
  , accParam :: String
  , elParam :: String
  , borrowStrEl :: Boolean
  , borrowAdtTy :: Maybe String
  , borrowScalarSliceMethod :: Maybe String
  , borrowRecordEl :: Boolean
  , cleanedReuse :: ReuseContext
  , stepReuseContext :: ReuseContext
  , loopBound :: Map.Map String ExprType
  , loopAlive :: Set.Set String
  , bindAcc :: String
  , mkStepBody :: Unit -> String
  , mkBoxedIter :: String -> String
  , boxedBindEl :: String
  , sliceBindEl :: String
  , refOwnedBindEl :: String
  , strSliceBindEl :: String
  , strOwnedBindEl :: String
  , intBindEl :: String
  , numBindEl :: String
  , mapPrefix :: String
  , tupleRust :: String
  , hasMapAdt :: Boolean
  , mapRustRepr :: String
  , isMapAcc :: Boolean
  , bodyMapCall :: Maybe MapCall
  }
