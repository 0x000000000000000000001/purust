-- | Let-binding reuse shadowing, dead-cell ownership transfers, and linear-map/queue let lowering.
module Purust.CodeGen.Expr.LetUnboxedPrep
  ( shadowLetReuseContext
  , tryEmitDeadCellTransfer
  , tryEmitLinearOrQueueLet
  ) where

import Prelude
import Control.Alternative (guard)
import Data.Array as Array
import Data.Map as Map
import Data.Maybe (Maybe(..), isJust, isNothing, maybe)
import Data.Set as Set
import Data.Tuple (Tuple(..))
import PureScript.Backend.Optimizer.CoreFn (ExprType(..), Ident(..), ProperName(..), Qualified(..))
import PureScript.Backend.Optimizer.Semantics (NeutralExpr)
import Purust.Analysis.OwnedFields (projectionChain)
import Purust.Analysis.ReturnCells (reuseNestedConstructor)
import Purust.CodeGen.Array.EmitConstTraverse (isPureConstDictRecord)
import Purust.CodeGen.Expr.AppPreludeEmit (isKnownPreludeDict)
import Purust.CodeGen.Ir.Analysis (argLoopContext, bindOwnedFields, matchBoundedLocalExpr, ownedFieldsPattern, resolveAffineOffset, resolveBoundedRoIdx, resolveCountedOffset)
import Purust.CodeGen.EnumFields (ownedFieldsHasUnboxed)
import Purust.CodeGen.Ir.Core (hasTailSelfCall, matchLinearLetUpdate)
import Purust.CodeGen.List.Analysis (matchTwoListQueueLetUpdate)
import Purust.CodeGen.List.Emit (emitTwoListQueueUpdate)
import Purust.CodeGen.Loop.Analysis (ownedFieldSources, rewriteOwnedFields)
import Purust.CodeGen.Loop.SliceBceAnalysis (updateSliceBceForLet)
import Purust.CodeGen.Map.BatchEmit (emitLinearMapUpdate)
import Purust.CodeGen.TypeRepr (codegenExprTypeWithValueEnums, freeVariables, getTyPrefix, localVarName)
import Purust.CodeGen.Types (CountedAffineIdx(..), ExprCtx, LinearLoopMapKind(..), LoopContext, ReuseContext)

shadowLetReuseContext :: String -> String -> NeutralExpr -> Maybe LoopContext -> ReuseContext -> ReuseContext
shadowLetReuseContext currentMod name val newMbLoop reuseContext =
  let
    hasConstDictShadow = not (Map.isEmpty reuseContext.localConstDicts)
      && (Map.member name reuseContext.localConstDicts
            || Array.any (\d -> Set.member name d.fvs) (Array.fromFoldable (Map.values reuseContext.localConstDicts)))
    addConstDict r =
      if not reuseContext.devMode && (isPureConstDictRecord val || isKnownPreludeDict currentMod val) then
        r { localConstDicts = Map.insert name { expr: val, fvs: freeVariables val } r.localConstDicts }
      else r
  in addConstDict $
    if Set.member name reuseContext.borrowedStrVars
    || Set.member name reuseContext.stackStrVars
    || Set.member name reuseContext.borrowedAdtVars
    || Set.member name reuseContext.borrowedRcAdtVars
    || Set.member name reuseContext.borrowedRefValVars
    || Map.member name reuseContext.borrowedTupleVars || Map.member name reuseContext.directRecPtrVars || Map.member name reuseContext.ownedDirectRecVars
    || Map.member name reuseContext.flatMapVars
    || Map.member name reuseContext.linearLoopMaps
    || Map.member name reuseContext.stackListParams
    || Map.member name reuseContext.twoListQueues
    || Map.member name reuseContext.unboxedVars
    || Map.member name reuseContext.unboxedRecStateVars
    || Map.member name reuseContext.intRefVars
    || Map.member name reuseContext.valRefVars
    || Map.member name reuseContext.intSTArrVars
    || Map.member name reuseContext.intArraySliceVars
    || Map.member name reuseContext.numArraySliceVars
    || Map.member name reuseContext.f32ArraySliceVars
    || Map.member name reuseContext.boxedArraySliceVars
    || Map.member name reuseContext.borrowedFrozenSTArrs
    || Map.member name reuseContext.flatRecSliceVars
    || Map.member name reuseContext.adtArraySliceVars
    || isJust reuseContext.countedLoopBounds
    || isJust reuseContext.sliceBce
    || Map.member name reuseContext.downcastAdtVars
    || Map.member name reuseContext.downcastMaybeAdtVars
    || not (Map.isEmpty reuseContext.hoistedCtorFields)
    || Map.member name reuseContext.scalarizedRecExitVars
    || Map.member name reuseContext.hoParamVars
    || Map.member name reuseContext.knownValPayloadTys
    || Map.member name reuseContext.localDirectFns
    || Array.any (\lf -> Array.elem name lf.captures) (Array.fromFoldable (Map.values reuseContext.localDirectFns))
    || Map.member name reuseContext.stWorkerSpecs
    || Array.any (\sw -> Array.elem name sw.captures) (Array.fromFoldable (Map.values reuseContext.stWorkerSpecs))
    || not (Map.isEmpty reuseContext.deadCellCandidates)
    || not (Map.isEmpty reuseContext.provenIntCtorVars)
    || Map.member name reuseContext.loopAlwaysOkCtor
    || (isJust reuseContext.altFailJoin && isNothing newMbLoop)
    || isJust reuseContext.activeArena
    || Map.member name reuseContext.localArenaRecLoops
    || Set.member name reuseContext.localInt32Vars
    || Set.member name reuseContext.smallMulIntVars
    || Set.member name reuseContext.smallMulMaybeIntVars
    || hasConstDictShadow
    || maybe false (\ase -> ase.envParam == name) reuseContext.activeScopedEnv then
    let valFvsForDead = Set.insert name (freeVariables val)
    in reuseContext
      { borrowedStrVars = Set.delete name reuseContext.borrowedStrVars
      , stackStrVars = Set.delete name reuseContext.stackStrVars
      , knownAsciiStrVars = Map.delete name reuseContext.knownAsciiStrVars
      , borrowedAdtVars = Set.delete name reuseContext.borrowedAdtVars
      , borrowedRcAdtVars = Set.delete name reuseContext.borrowedRcAdtVars
      , borrowedRefValVars = Set.delete name reuseContext.borrowedRefValVars
      , borrowedTupleVars = Map.delete name reuseContext.borrowedTupleVars
      , flatMapVars = Map.delete name reuseContext.flatMapVars
      , linearLoopMaps = Map.delete name reuseContext.linearLoopMaps
      , stackListParams = Map.delete name reuseContext.stackListParams
      , twoListQueues = Map.delete name reuseContext.twoListQueues
      , unboxedVars = Map.delete name reuseContext.unboxedVars
      , unboxedRecStateVars = Map.delete name reuseContext.unboxedRecStateVars
      , intRefVars = Map.delete name reuseContext.intRefVars
      , valRefVars = Map.delete name reuseContext.valRefVars
      , intSTArrVars = Map.delete name reuseContext.intSTArrVars
      , intArraySliceVars = Map.delete name reuseContext.intArraySliceVars
      , int32SliceVars = Set.delete name reuseContext.int32SliceVars
      , byteSliceVars = Set.delete name reuseContext.byteSliceVars
      , polyIntSliceVars = Set.delete name reuseContext.polyIntSliceVars
      , sliceOnlyIntVars = Set.delete name reuseContext.sliceOnlyIntVars
      , numArraySliceVars = Map.delete name reuseContext.numArraySliceVars
      , f32ArraySliceVars = Map.delete name reuseContext.f32ArraySliceVars
      , boxedArraySliceVars = Map.delete name reuseContext.boxedArraySliceVars
      , borrowedFrozenSTArrs = Map.delete name reuseContext.borrowedFrozenSTArrs
      , flatRecSliceVars = Map.delete name reuseContext.flatRecSliceVars
      , adtArraySliceVars = Map.delete name reuseContext.adtArraySliceVars
      , countedLoopBounds = reuseContext.countedLoopBounds >>= \clb ->
          if name == clb.idxVar then Nothing
          else
            let cleanInv = Set.delete name clb.invariantIntVars
                cleanAliases = Map.filter (\co -> co.base /= Just name) (Map.delete name clb.idxAliases)
                cleanAff = Map.filter (\aff -> case aff of
                  AffRowMajor x -> x.rowVar /= name && x.strideVar /= name
                  AffColMajor x -> x.strideVar /= name && x.colVar /= name
                ) (Map.delete name clb.affineAliases)
                nextIdx = case resolveCountedOffset clb val of
                  Just co | co.base /= Just name -> Map.insert name co cleanAliases
                  _ -> cleanAliases
                nextAff = case resolveAffineOffset currentMod clb val of
                  Just aff -> Map.insert name aff cleanAff
                  Nothing -> cleanAff
                nextBV =
                  if Set.member name clb.boundedRoVars && isJust (matchBoundedLocalExpr clb.idxVar clb.invariantIntVars val) then clb.boundedRoVars
                  else Set.delete name clb.boundedRoVars
                cleanBA = Map.filter (\br -> br.base /= Just name && br.local /= name) (Map.delete name clb.boundedRoIdxAliases)
                nextBA = case resolveBoundedRoIdx clb val of
                  Just br | br.base /= Just name && br.local /= name -> Map.insert name br cleanBA
                  _ -> cleanBA
            in Just (clb { invariantIntVars = cleanInv, idxAliases = nextIdx, affineAliases = nextAff, boundedRoVars = nextBV, boundedRoIdxAliases = nextBA, guardedInvIntReads = Set.filter (\(Tuple arrNm (Tuple bv _)) -> arrNm /= name && bv /= name) clb.guardedInvIntReads })
      , sliceBce = reuseContext.sliceBce >>= updateSliceBceForLet currentMod name val
      , downcastAdtVars = Map.delete name reuseContext.downcastAdtVars
      , downcastMaybeAdtVars = Map.delete name reuseContext.downcastMaybeAdtVars
      , hoistedCtorFields = Map.filter (\hf -> hf.baseVar /= name) reuseContext.hoistedCtorFields
      , scalarizedRecExitVars = Map.delete name reuseContext.scalarizedRecExitVars
      , directRecPtrVars = Map.delete name reuseContext.directRecPtrVars, ownedDirectRecVars = Map.delete name reuseContext.ownedDirectRecVars
      , hoParamVars = Map.delete name reuseContext.hoParamVars
      , knownValPayloadTys = Map.delete name reuseContext.knownValPayloadTys
      , localDirectFns = Map.filter (\lf -> not (Array.elem name lf.captures)) (Map.delete name reuseContext.localDirectFns)
      , tailLocalFnCaps = Map.mapMaybe (\cs -> let cs' = Set.delete name cs in if Set.isEmpty cs' then Nothing else Just cs') (Map.delete name reuseContext.tailLocalFnCaps)
      , stWorkerSpecs = Map.filter (\sw -> not (Array.elem name sw.captures)) (Map.delete name reuseContext.stWorkerSpecs)
      , deadCellCandidates = Map.filter (\nm -> not (Set.member nm valFvsForDead)) reuseContext.deadCellCandidates
      , provenIntCtorVars = Map.filter (\p -> not (Set.member p.varName valFvsForDead)) reuseContext.provenIntCtorVars
      , loopAlwaysOkCtor = Map.delete name reuseContext.loopAlwaysOkCtor
      , altFailJoin = if isNothing newMbLoop then Nothing else reuseContext.altFailJoin
      , activeArena = map (\ar -> ar { localArenaVars = Set.delete name ar.localArenaVars, rcInParams = Set.delete name ar.rcInParams }) reuseContext.activeArena
      , localArenaRecLoops = Map.delete name reuseContext.localArenaRecLoops
      , localInt32Vars = Set.delete name reuseContext.localInt32Vars
      , smallMulIntVars = Set.delete name reuseContext.smallMulIntVars
      , smallMulMaybeIntVars = Set.delete name reuseContext.smallMulMaybeIntVars
      , localConstDicts = if Map.isEmpty reuseContext.localConstDicts then reuseContext.localConstDicts else Map.filter (\d -> not (Set.member name d.fvs)) (Map.delete name reuseContext.localConstDicts)
      , activeScopedEnv = reuseContext.activeScopedEnv >>= \ase -> if ase.envParam == name then Nothing else Just ase
      }
    else reuseContext

tryEmitDeadCellTransfer :: ExprCtx -> NeutralExpr -> Maybe String
tryEmitDeadCellTransfer { emitExpr, renames, valueEnums, currentMod, allZeroArity, reuseContext, mbLoop, aritiesMap, globalClassFields, bound, alive, inEffectBlock, expr } val =
  let helperFor qualified@(Qualified _ (Ident ctor)) (ProperName typeName) = do
        helper <- Map.lookup (getTyPrefix currentMod qualified <> ctor) reuseContext.constructors
        if helper.typeName == typeName then Just { name: helper.name, resultType: helper.resultType } else Nothing
      isBuilder qualified = Array.any (\helper -> helper.name == qualified) (Array.fromFoldable (Map.values reuseContext.constructors))
      representation = codegenExprTypeWithValueEnums valueEnums currentMod false
      candidates =
        let rawCands = Array.filter (not <<< ownedFieldsHasUnboxed reuseContext renames valueEnums aritiesMap globalClassFields currentMod) (ownedFieldSources valueEnums currentMod aritiesMap globalClassFields bound (Set.unions [ alive, reuseContext.borrowedAdtVars, reuseContext.borrowedRcAdtVars, Map.keys reuseContext.stackListParams, Map.keys reuseContext.unboxedVars, Map.keys reuseContext.borrowedTupleVars ]) (projectionChain val))
        in case reuseContext.activeArena of
          Just ar -> Array.filter (\f -> f.nativeType /= "crate::" <> ar.adt.rustEnumName) rawCands
          Nothing -> rawCands
      transfer fields = do
        guard (not (hasTailSelfCall currentMod mbLoop expr))
        rewritten <- rewriteOwnedFields valueEnums currentMod aritiesMap globalClassFields bound fields expr
        reused <- reuseNestedConstructor representation helperFor isBuilder ("std::rc::Rc<" <> fields.nativeType <> ">") fields.source rewritten
        pure { fields, reused }
  in map (\{ fields, reused } ->
    let takenReuse = reuseContext { deadCellCandidates = Map.filter (_ /= fields.source) reuseContext.deadCellCandidates }
    in "{ let mut " <> fields.source <> " = " <> fields.source <> "; " <>
       "let _taken = std::rc::Rc::get_mut(&mut " <> fields.source <> ").and_then(|node| node.__purust_take()); " <>
       "match _taken { std::option::Option::Some(" <> ownedFieldsPattern fields <> ") => " <>
       emitExpr renames valueEnums currentMod allZeroArity takenReuse mbLoop aritiesMap globalClassFields (bindOwnedFields fields bound) alive inEffectBlock reused <>
       ", std::option::Option::None => " <>
       emitExpr renames valueEnums currentMod allZeroArity takenReuse mbLoop aritiesMap globalClassFields bound (Set.insert fields.source alive) inEffectBlock expr <>
       ", _ => unreachable!() } }"
  ) (Array.head (Array.mapMaybe transfer candidates))

tryEmitLinearOrQueueLet
  :: ExprCtx -> String -> Map.Map String ExprType -> Maybe LoopContext -> (Unit -> Set.Set String) -> String -> NeutralExpr -> NeutralExpr -> Maybe String
tryEmitLinearOrQueueLet { emitExpr, renames, valueEnums, currentMod, allZeroArity, reuseContext, boxCtx, mbLoop, aritiesMap, globalClassFields, bound, alive, inEffectBlock } name newBound newMbLoop aliveForValOf deadCode val body =
  case matchLinearLetUpdate currentMod reuseContext.localOrdKinds reuseContext.linearLoopMaps val body, matchTwoListQueueLetUpdate currentMod reuseContext.twoListQueues val body, localVarName val of
    Just lu, _, _ ->
      let aliveForVal = aliveForValOf unit
          nextReuse = reuseContext { linearLoopMaps = Map.insert name lu.lm reuseContext.linearLoopMaps }
      in Just $ case emitLinearMapUpdate emitExpr renames valueEnums currentMod allZeroArity boxCtx (argLoopContext mbLoop) aritiesMap globalClassFields bound aliveForVal lu.lm ("let_" <> name) val of
        Just upd -> "{\n    " <> upd.prep <> upd.apply <> "\n    " <> emitExpr renames valueEnums currentMod allZeroArity nextReuse newMbLoop aritiesMap globalClassFields newBound alive inEffectBlock body <> "\n}"
        Nothing -> "{\n    let mut " <> name <> " = " <> emitExpr renames valueEnums currentMod allZeroArity boxCtx (argLoopContext mbLoop) aritiesMap globalClassFields bound aliveForVal false val <> ";\n" <> deadCode <> "    " <> emitExpr renames valueEnums currentMod allZeroArity reuseContext newMbLoop aritiesMap globalClassFields newBound alive inEffectBlock body <> "\n}"
    Nothing, Just qu, _ ->
      let aliveForVal = aliveForValOf unit
          nextReuse = reuseContext { twoListQueues = Map.insert name qu.ql reuseContext.twoListQueues }
      in Just $ case emitTwoListQueueUpdate emitExpr renames valueEnums currentMod allZeroArity boxCtx (argLoopContext mbLoop) aritiesMap globalClassFields bound aliveForVal qu.ql ("let_" <> name) val of
        Just upd -> "{\n    " <> upd.prep <> upd.apply <> "\n    " <> emitExpr renames valueEnums currentMod allZeroArity nextReuse newMbLoop aritiesMap globalClassFields newBound alive inEffectBlock body <> "\n}"
        Nothing -> "{\n    let mut " <> name <> " = " <> emitExpr renames valueEnums currentMod allZeroArity boxCtx (argLoopContext mbLoop) aritiesMap globalClassFields bound aliveForVal false val <> ";\n" <> deadCode <> "    " <> emitExpr renames valueEnums currentMod allZeroArity reuseContext newMbLoop aritiesMap globalClassFields newBound alive inEffectBlock body <> "\n}"
    Nothing, Nothing, Just v | Just stInfo <- Map.lookup v reuseContext.intSTArrVars ->
      let nextReuse = reuseContext
            { intSTArrVars = Map.insert name stInfo reuseContext.intSTArrVars
            , borrowedStrVars = Set.delete name reuseContext.borrowedStrVars
            , borrowedAdtVars = Set.delete name reuseContext.borrowedAdtVars
            , borrowedRcAdtVars = Set.delete name reuseContext.borrowedRcAdtVars
            , unboxedVars = Map.delete name reuseContext.unboxedVars
            , hoParamVars = Map.delete name reuseContext.hoParamVars
            }
      in Just (emitExpr renames valueEnums currentMod allZeroArity nextReuse newMbLoop aritiesMap globalClassFields newBound alive inEffectBlock body)
    Nothing, Nothing, Just v | Set.member v reuseContext.borrowedStrVars ->
      let nextAscii = case Map.lookup v reuseContext.knownAsciiStrVars of
            Just av -> Map.insert name av reuseContext.knownAsciiStrVars
            Nothing -> Map.delete name reuseContext.knownAsciiStrVars
          nextReuse = reuseContext { borrowedStrVars = Set.insert name reuseContext.borrowedStrVars, knownAsciiStrVars = nextAscii, unboxedVars = Map.delete name reuseContext.unboxedVars }
      in Just ("{\n    let mut " <> name <> ": &str = " <> v <> ";\n    " <> emitExpr renames valueEnums currentMod allZeroArity nextReuse newMbLoop aritiesMap globalClassFields (Map.insert name String bound) alive inEffectBlock body <> "\n}")
    Nothing, Nothing, Just v | Just lm <- Map.lookup v reuseContext.linearLoopMaps, lm.kind == LinearRoStrHashMap || lm.kind == LinearRoDenseIntMap ->
      let nextReuse = reuseContext { linearLoopMaps = Map.insert name lm reuseContext.linearLoopMaps }
      in Just (emitExpr renames valueEnums currentMod allZeroArity nextReuse newMbLoop aritiesMap globalClassFields newBound alive inEffectBlock body)
    _, _, _ -> Nothing
