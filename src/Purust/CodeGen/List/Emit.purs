-- | Data.List intrinsic emission entry point and submodule re-export hub.
module Purust.CodeGen.List.Emit
  ( emitListIntrinsicCall
  , module EmitProducerReExport
  , module EmitFoldsReExport
  , module EmitQueueReExport
  , module EmitSpecialFoldsReExport
  ) where

import Prelude
import Data.Array as Array
import Data.Map as Map
import Data.Maybe (Maybe(..))
import Data.Set as Set
import Data.Tuple (Tuple)
import PureScript.Backend.Optimizer.CoreFn (ExprType)
import PureScript.Backend.Optimizer.Semantics (NeutralExpr)
import Purust.CodeGen.List.EmitFolds (emitListCallWithTransforms) as EmitFoldsReExport
import Purust.CodeGen.List.EmitProducer (emitDeforestedConsumer, emitProducerToVec, emitProducerToVecWith) as EmitProducerReExport
import Purust.CodeGen.List.EmitQueue (emitStackListUpdate, emitTwoListQueueUpdate) as EmitQueueReExport
import Purust.CodeGen.List.EmitSpecialFolds (emitTrmcListFilter, tryEmitEndoListFold, tryEmitRevAccListFold) as EmitSpecialFoldsReExport
import Purust.CodeGen.TypeRepr (directCallName)
import Purust.CodeGen.Types (EmitExprFn, LoopContext, ReuseContext)
import Purust.DataLayout (ValueEnums)
import Purust.ListIntrinsics (ListCall(..))
import Purust.ListIntrinsics as ListIntrinsics

emitListIntrinsicCall
  :: EmitExprFn -> Map.Map String String
  -> ValueEnums
  -> String
  -> Set.Set String
  -> ReuseContext
  -> Maybe LoopContext
  -> Map.Map String ExprType
  -> Map.Map String (Array (Tuple String ExprType))
  -> Map.Map String ExprType
  -> Set.Set String
  -> ExprType
  -> NeutralExpr
  -> Array NeutralExpr
  -> Maybe String
emitListIntrinsicCall emitExpr renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound alive appTy fn argsArr =
  let
    hasListTypes = Map.member "Data_List_Types_Cons" aritiesMap
    hasListMod = hasListTypes && Map.member "Data_NonEmpty_NonEmpty" aritiesMap && Map.member "Data_List_length" aritiesMap
    tryDeforestConsumer = case directCallName currentMod fn >>= \nm -> Map.lookup nm reuseContext.tcoListConsumers of
      Nothing -> Nothing
      Just cons | Array.length argsArr == Array.length cons.accParams + 1 -> do
        listArg <- Array.index argsArr cons.listIndex
        matched <- ListIntrinsics.matchListProducerExpr currentMod reuseContext.tcoListProducers listArg
        let initAccs = Array.mapMaybe (\idx -> Array.index argsArr idx) cons.accIndices
        if Array.length initAccs /= Array.length cons.accParams
          || matched.producer.adtMod /= cons.adtMod
          || matched.producer.adtType /= cons.adtType
          || matched.producer.consCtor /= cons.consCtor
          || matched.nilCtor /= cons.nilCtor
        then Nothing
        else Just (EmitProducerReExport.emitDeforestedConsumer emitExpr renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound alive appTy cons initAccs matched)
      _ -> Nothing
  in case tryDeforestConsumer of
    Just code -> Just code
    Nothing -> case ListIntrinsics.matchListIntrinsicCall currentMod hasListTypes hasListMod fn argsArr of
      Nothing -> Nothing
      Just call ->
        case call of
          ListFoldl { foldFn, init, list } ->
            let peeled = ListIntrinsics.peelListTransforms currentMod reuseContext.localListMapAliases reuseContext.localListFilterAliases list
            in EmitFoldsReExport.emitListCallWithTransforms emitExpr renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound alive appTy peeled.transforms (ListFoldl { foldFn, init, list: peeled.source })
          ListAnyAll { isAll, pred, list } ->
            let peeled = ListIntrinsics.peelListTransforms currentMod reuseContext.localListMapAliases reuseContext.localListFilterAliases list
            in EmitFoldsReExport.emitListCallWithTransforms emitExpr renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound alive appTy peeled.transforms (ListAnyAll { isAll, pred, list: peeled.source })
          ListToArray { list, reversed } ->
            let peeled = ListIntrinsics.peelListTransforms currentMod reuseContext.localListMapAliases reuseContext.localListFilterAliases list
            in EmitFoldsReExport.emitListCallWithTransforms emitExpr renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound alive appTy peeled.transforms (ListToArray { list: peeled.source, reversed })
          _ -> EmitFoldsReExport.emitListCallWithTransforms emitExpr renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound alive appTy [] call
