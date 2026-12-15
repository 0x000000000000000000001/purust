-- | Array intrinsic dispatcher delegating to basic, mapMaybe, unfold, traverse, fold, and sort emitters.
module Purust.CodeGen.Array.Emit
  ( emitArrayIntrinsic
  ) where

import Data.Map as Map
import Data.Maybe (Maybe)
import Data.Set as Set
import Data.Tuple (Tuple)
import PureScript.Backend.Optimizer.CoreFn (ExprType)
import Purust.CodeGen.Array.EmitBasic (emitArrayBasic)
import Purust.CodeGen.Array.EmitFold (emitFoldArray)
import Purust.CodeGen.Array.EmitMapMaybe (emitArrayMapMaybe)
import Purust.CodeGen.Array.EmitSort (emitArraySort)
import Purust.CodeGen.Array.EmitUnfold (emitArrayUnfold)
import Purust.CodeGen.Array.TraverseEmit (emitArrayTraverseOrFoldM)
import Purust.CodeGen.Types (ArrayIntrinsic(..), EmitExprFn, LoopContext, ReuseContext)
import Purust.DataLayout (ValueEnums)

emitArrayIntrinsic ::
  EmitExprFn ->
  Map.Map String String ->
  ValueEnums ->
  String ->
  Set.Set String ->
  ReuseContext ->
  Maybe LoopContext ->
  Map.Map String ExprType ->
  Map.Map String (Array (Tuple String ExprType)) ->
  Map.Map String ExprType ->
  Set.Set String ->
  ExprType ->
  ArrayIntrinsic ->
  String
emitArrayIntrinsic emitExpr renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound alive appTy spec =
  case spec of
    SnocArray _ -> emitArrayBasic emitExpr renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound alive appTy spec
    EnumFromToIntArray _ _ -> emitArrayBasic emitExpr renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound alive appTy spec
    UnzipArray _ -> emitArrayBasic emitExpr renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound alive appTy spec
    MapArray _ -> emitArrayBasic emitExpr renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound alive appTy spec
    FilterArray _ -> emitArrayBasic emitExpr renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound alive appTy spec
    AnyAllArray _ -> emitArrayBasic emitExpr renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound alive appTy spec
    MapMaybeArray _ -> emitArrayMapMaybe emitExpr renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound alive appTy spec
    ArrayBindArray _ -> emitArrayMapMaybe emitExpr renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound alive appTy spec
    PartitionArray _ -> emitArrayMapMaybe emitExpr renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound alive appTy spec
    SpanArray _ -> emitArrayMapMaybe emitExpr renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound alive appTy spec
    ZipWithArray _ -> emitArrayMapMaybe emitExpr renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound alive appTy spec
    NubArray _ -> emitArrayMapMaybe emitExpr renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound alive appTy spec
    EqArray _ -> emitArrayMapMaybe emitExpr renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound alive appTy spec
    FromFoldableIdentityArray _ -> emitArrayUnfold emitExpr renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound alive appTy spec
    FromFoldableMapValuesArray _ -> emitArrayUnfold emitExpr renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound alive appTy spec
    UnfoldrArray _ -> emitArrayUnfold emitExpr renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound alive appTy spec
    FoldWithIndexArrayPartial _ -> emitArrayUnfold emitExpr renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound alive appTy spec
    TraverseArray _ -> emitArrayTraverseOrFoldM emitExpr renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound alive appTy spec
    FoldMArray _ -> emitArrayTraverseOrFoldM emitExpr renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound alive appTy spec
    FoldWithIndexArray _ -> emitArrayTraverseOrFoldM emitExpr renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound alive appTy spec
    FoldArray foldSpec -> emitFoldArray emitExpr renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound alive appTy foldSpec
    FoldMapStringArray _ -> emitArraySort emitExpr renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound alive appTy spec
    JoinWithMapArray _ -> emitArraySort emitExpr renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound alive appTy spec
    SortArray _ -> emitArraySort emitExpr renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound alive appTy spec
    SortWithArray _ -> emitArraySort emitExpr renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound alive appTy spec
