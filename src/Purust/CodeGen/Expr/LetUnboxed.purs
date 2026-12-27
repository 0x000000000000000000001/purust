-- | Let-binding reuse shadowing, linear/queue/string-slice/unboxed/borrowed-ADT/direct-record lowering.
module Purust.CodeGen.Expr.LetUnboxed
  ( shadowLetReuseContext
  , tryEmitDeadCellTransfer
  , tryEmitLinearOrQueueLet
  , tryEmitCuSliceOrStackStrLet
  , tryEmitUnboxedLet
  , tryEmitUnboxedFieldLet
  , tryEmitDeferredDirectEffLet
  , tryEmitBorrowedRefOrAdtLet
  , tryEmitRecDeltaOrDirectRecLet
  ) where

import Prelude
import Control.Alternative (guard)
import Data.Array as Array
import Data.Array.NonEmpty as NonEmptyArray
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe, isJust, isNothing, maybe)
import Data.Set as Set
import Data.String as String
import Data.String.CodeUnits as SCU
import Data.String.Pattern (Pattern(..), Replacement(..))
import Data.Tuple (Tuple(..))
import PureScript.Backend.Optimizer.CoreFn (ExprType(..), Ident(..), Literal(..), ModuleName(..), ProperName(..), Qualified(..))
import PureScript.Backend.Optimizer.Semantics (NeutralExpr(..))
import PureScript.Backend.Optimizer.Syntax (BackendAccessor(..), BackendOperator(..), BackendOperator1(..), BackendOperator2(..), BackendSyntax(..), Level(..))
import PureScript.Backend.Optimizer.Syntax as Syn
import Purust.Analysis.OwnedFields (projectionChain)
import Purust.Analysis.RecordLayouts (RecordRefFieldKind(..), lookupRecordFieldKind, lookupRecordRefFieldKind)
import Purust.Analysis.ReturnCells (reuseNestedConstructor)
import Purust.CodeGen.Array.EmitConstTraverse (isPureConstDictRecord)
import Purust.CodeGen.Expr.AppPreludeEmit (isKnownPreludeDict)
import Purust.CodeGen.Expr.LetFlatChain (matchDeferredDirectEffLet)
import Purust.CodeGen.Expr.PrimEmit (emitFusedOptExpr, tryEmitStackStrAppend)
import Purust.CodeGen.TypeRepr.Render (isFloat32Type)
import Purust.CodeGen.Ir.Analysis (argLoopContext, bindOwnedFields, continuesLoop, copyScalarType, countedUsizeExpr, matchBoundedLocalExpr, matchFusedOptCall, matchUnboxedVarAccess, ownedFieldsPattern, resolveAffineOffset, resolveBoundedRoIdx, resolveCountedOffset, resolveInvariantOffsetWith, unboxedAccessFieldTy, varUsesTagOrField)
import Purust.CodeGen.Ir.Core (allDirectRecPropsValid, alwaysDiverges, countDirectPropReads, hasLitRecordMentioning, hasTailSelfCall, inferTypeExpr, matchLinearLetUpdate, shadowReuseVars, shouldUseStackStr, varUsedOnlyAsOrdTupleIntIntKey)
import Purust.CodeGen.Ir.TailJoin (matchTailUnitJoin)
import Purust.CodeGen.List.Analysis (matchTwoListQueueLetUpdate)
import Purust.CodeGen.List.Emit (emitTwoListQueueUpdate)
import Purust.CodeGen.Loop.Analysis (detectCompoundUnboxedLetKind, detectUnboxedLetKind, emitUnboxedVarAs, onlyBorrowedRefPropUsesInEff, ownedFieldSources, rewriteOwnedFields)
import Purust.CodeGen.Loop.TcoRecordParam (matchTcoRecValCall, substRecordDeltaReads)
import Purust.CodeGen.Map.BatchEmit (emitLinearMapUpdate)
import Purust.CodeGen.TypeRepr (arrayIntrinsicCall, boxUnbox, closedRecordStruct, codegenExprTypeWithValueEnums, directCallName, exprBindsName, exprChildren, exprMentionsVar, extractAbsParams, extractAllArgTypes, extractDirectAbsParams, extractFoldStep2, fieldBase, freeVariables, getTyPrefix, isEffectNode, localIdentOf, localVarName, recordFieldIdent, sanitizeIdent, stripCodegenWrappers, unboxedRetRustType, unwrapType)
import Purust.CodeGen.Types (ArrayIntrinsic(..), CountedAffineIdx(..), ExprCtx, FusedOptCall(..), LinearLoopMapKind(..), LoopContext, ReuseContext, UnboxedRetKind(..))
import Purust.Opt.LoopVecOpt (onlyBorrowingArrayReads)
import Purust.Opt.ArenaRegion.Analysis (codegenTypeInArena, unboxedRetRustTypeInArena)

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
        let rawCands = ownedFieldSources valueEnums currentMod aritiesMap globalClassFields bound (Set.unions [ alive, reuseContext.borrowedAdtVars, reuseContext.borrowedRcAdtVars, Map.keys reuseContext.stackListParams, Map.keys reuseContext.unboxedVars, Map.keys reuseContext.borrowedTupleVars ]) (projectionChain val)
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

tryEmitCuSliceOrStackStrLet
  :: ExprCtx -> String -> Maybe LoopContext -> Boolean -> (Unit -> Set.Set String) -> NeutralExpr -> NeutralExpr -> Maybe String
tryEmitCuSliceOrStackStrLet { emitExpr, renames, valueEnums, currentMod, allZeroArity, reuseContext, boxCtx, mbLoop, aritiesMap, globalClassFields, bound, alive, inEffectBlock } name newMbLoop usedInBody aliveForValOf val body =
  let isKnownAscii sE = (localVarName sE >>= \nm -> Map.lookup nm reuseContext.knownAsciiStrVars) == Just "true"
      matchCu e = case stripCodegenWrappers e of
        NeutralExpr (App cFn cArgs) -> case directCallName currentMod cFn, NonEmptyArray.toArray cArgs of
          Just "Data_String_CodeUnits_take", [ nE, sE ] -> Just { base: "purust_core::str_cu_take_slice", isAscii: isKnownAscii sE, nE, sE }
          Just "Data_String_CodeUnits_drop", [ nE, sE ] -> Just { base: "purust_core::str_cu_drop_slice", isAscii: isKnownAscii sE, nE, sE }
          _, _ -> Nothing
        NeutralExpr (UncurriedApp cFn cArgs) -> case directCallName currentMod cFn, cArgs of
          Just "Data_String_CodeUnits_take", [ nE, sE ] -> Just { base: "purust_core::str_cu_take_slice", isAscii: isKnownAscii sE, nE, sE }
          Just "Data_String_CodeUnits_drop", [ nE, sE ] -> Just { base: "purust_core::str_cu_drop_slice", isAscii: isKnownAscii sE, nE, sE }
          _, _ -> Nothing
        _ -> Nothing
      tcoParams = case mbLoop of
        Just l | l.tco -> Set.fromFoldable l.params
        _ -> Set.empty
      capturedByClosure target = goC
        where
        checkFn mbExtracted fE = case mbExtracted of
          Just (Tuple ps b) -> not (Array.elem target ps) && goC b
          Nothing -> exprMentionsVar target fE
        checkArrayIntr intr = case intr of
          MapArray { fn: fE, arr: arE } -> goC arE || checkFn (extractDirectAbsParams 1 fE) fE
          FilterArray { pred: fE, arr: arE } -> goC arE || checkFn (extractDirectAbsParams 1 fE) fE
          MapMaybeArray { fn: fE, arr: arE } -> goC arE || checkFn (extractDirectAbsParams 1 fE) fE
          ArrayBindArray { fn: fE, arr: arE } -> goC arE || checkFn (extractDirectAbsParams 1 fE) fE
          FoldArray { fn: fE, init: iE, arr: arE } -> goC iE || goC arE || checkFn (extractFoldStep2 fE) fE
          FoldWithIndexArray { fn: fE, init: iE, arr: arE } -> goC iE || goC arE || checkFn (extractAbsParams 3 fE) fE
          _ -> true
        goC e =
          if isEffectNode e then exprMentionsVar target e
          else case stripCodegenWrappers e of
            NeutralExpr (App aFn aArgs) -> case arrayIntrinsicCall currentMod false aFn (NonEmptyArray.toArray aArgs) of
              Just intr@(MapArray _) -> checkArrayIntr intr
              Just intr@(FilterArray _) -> checkArrayIntr intr
              Just intr@(MapMaybeArray _) -> checkArrayIntr intr
              Just intr@(ArrayBindArray _) -> checkArrayIntr intr
              Just intr@(FoldArray _) -> checkArrayIntr intr
              Just intr@(FoldWithIndexArray _) -> checkArrayIntr intr
              _ -> goC aFn || Array.any goC (NonEmptyArray.toArray aArgs)
            NeutralExpr (UncurriedApp aFn aArgs) -> case arrayIntrinsicCall currentMod false aFn aArgs of
              Just intr@(MapArray _) -> checkArrayIntr intr
              Just intr@(FilterArray _) -> checkArrayIntr intr
              Just intr@(MapMaybeArray _) -> checkArrayIntr intr
              Just intr@(ArrayBindArray _) -> checkArrayIntr intr
              Just intr@(FoldArray _) -> checkArrayIntr intr
              Just intr@(FoldWithIndexArray _) -> checkArrayIntr intr
              _ -> goC aFn || Array.any goC aArgs
            NeutralExpr (Let mbId lvl v b) ->
              goC v || (localIdentOf mbId lvl /= target && goC b)
            NeutralExpr (Abs _ _) -> exprMentionsVar target e
            NeutralExpr (UncurriedAbs _ _) -> exprMentionsVar target e
            NeutralExpr (UncurriedEffectAbs _ _) -> exprMentionsVar target e
            NeutralExpr (LetRec _ _ _) -> exprMentionsVar target e
            _ -> Array.any goC (exprChildren e)
      mbCuSliceBorrow = do
        cs <- matchCu val
        sNm <- localVarName cs.sE
        guard (sNm /= name)
        let sIsBorrowed = Set.member sNm reuseContext.borrowedStrVars
            sIsStackStr = Set.member sNm reuseContext.stackStrVars
            sIsOwnedStr = map unwrapType (Map.lookup sNm bound) == Just String
        guard (sIsBorrowed || sIsStackStr || sIsOwnedStr)
        guard ((sIsBorrowed || not (Set.member sNm tcoParams)) && not (exprBindsName sNm body) && not (capturedByClosure name body))
        pure { base: cs.base, isAscii: cs.isAscii, nE: cs.nE, sNm, sRef: if sIsBorrowed then sNm else sNm <> ".as_str()" }
  in case mbCuSliceBorrow of
    Just cs ->
      let nRaw = emitExpr renames valueEnums currentMod allZeroArity boxCtx (argLoopContext mbLoop) aritiesMap globalClassFields bound (Set.insert cs.sNm (aliveForValOf unit)) false cs.nE
          nCode = boxUnbox renames valueEnums globalClassFields currentMod Int (inferTypeExpr currentMod aritiesMap globalClassFields bound cs.nE) nRaw
          callCode =
            if cs.isAscii then "unsafe { " <> cs.base <> "_ascii_unchecked(" <> nCode <> ", " <> cs.sRef <> ") }"
            else cs.base <> "(" <> nCode <> ", " <> cs.sRef <> ")"
          nextAscii = if cs.isAscii then Map.insert name "true" reuseContext.knownAsciiStrVars else Map.delete name reuseContext.knownAsciiStrVars
          pinnedCaps = Map.mapMaybe (\s -> let s' = Set.delete cs.sNm s in if Set.isEmpty s' then Nothing else Just s') reuseContext.tailLocalFnCaps
          nextReuse = reuseContext { borrowedStrVars = Set.insert name reuseContext.borrowedStrVars, stackStrVars = Set.delete name reuseContext.stackStrVars, knownAsciiStrVars = nextAscii, unboxedVars = Map.delete name reuseContext.unboxedVars, tailLocalFnCaps = pinnedCaps }
      in Just ("{\n    let mut " <> name <> ": &str = " <> callCode <> ";\n    " <> emitExpr renames valueEnums currentMod allZeroArity nextReuse newMbLoop aritiesMap globalClassFields (Map.insert name String bound) (Set.insert cs.sNm alive) inEffectBlock body <> "\n}")
    Nothing ->
      let isStrAppendVal = case stripCodegenWrappers val of
            NeutralExpr (PrimOp (Op2 OpStringAppend _ _)) -> true
            _ -> false
      in if not isStrAppendVal || not usedInBody || not (shouldUseStackStr currentMod aritiesMap reuseContext.strBorrowFns name body) then Nothing
      else map (\ssCode ->
        let nextReuse = reuseContext { stackStrVars = Set.insert name reuseContext.stackStrVars, borrowedStrVars = Set.delete name reuseContext.borrowedStrVars, knownAsciiStrVars = Map.delete name reuseContext.knownAsciiStrVars, unboxedVars = Map.delete name reuseContext.unboxedVars }
        in "{\n    let mut " <> name <> " = " <> ssCode <> ";\n    " <> emitExpr renames valueEnums currentMod allZeroArity nextReuse newMbLoop aritiesMap globalClassFields (Map.insert name String bound) alive inEffectBlock body <> "\n}"
      ) (tryEmitStackStrAppend emitExpr renames valueEnums currentMod allZeroArity boxCtx (argLoopContext mbLoop) aritiesMap globalClassFields bound (aliveForValOf unit) val)

tryEmitUnboxedLet
  :: ExprCtx -> ReuseContext -> String -> Map.Map String ExprType -> Maybe LoopContext -> (Unit -> Set.Set String) -> String -> NeutralExpr -> NeutralExpr -> Maybe String
tryEmitUnboxedLet { emitExpr, renames, valueEnums, currentMod, allZeroArity, reuseContext, boxCtx, mbLoop, aritiesMap, globalClassFields, bound, alive, inEffectBlock } bodyReuse name newBound newMbLoop aliveForValOf deadCode val body =
  let isLeftTagOf targetVar cond = case stripCodegenWrappers cond of
        NeutralExpr (PrimOp (Op1 (OpIsTag (Qualified mbM (Ident cn))) a)) ->
          localVarName a == Just targetVar
            && (mbM == Just (ModuleName "Data.Either") || (isNothing mbM && currentMod == "Data_Either"))
            && sanitizeIdent cn == "Left"
        _ -> false
      isLeftFailJoinArm targetVar arm = case stripCodegenWrappers arm of
        NeutralExpr (CtorSaturated (Qualified mbM _) _ _ (Ident cn) _) ->
          (mbM == Just (ModuleName "Data.Either") || (isNothing mbM && currentMod == "Data_Either"))
            && sanitizeIdent cn == "Left"
        _ -> localVarName arm == Just targetVar
      isAltFailLeft = maybe false (\aj -> aj.failCtor == "Left" && aj.okCtor == "Right") reuseContext.altFailJoin
      onlyTagOrRightUses targetVar = go
        where
        go e = case stripCodegenWrappers e of
          NeutralExpr (PrimOp (Op1 (OpIsTag _) a)) | localVarName a == Just targetVar -> true
          NeutralExpr (Accessor base (GetCtorField (Qualified mbM _) _ _ (Ident cn) _ 0))
            | localVarName base == Just targetVar
            , (mbM == Just (ModuleName "Data.Either") || (isNothing mbM && currentMod == "Data_Either"))
            , sanitizeIdent cn == "Right" -> true
          NeutralExpr (Branch bs def) | isAltFailLeft ->
            Array.all (\(Syn.Pair c a) ->
              if isLeftTagOf targetVar c && isLeftFailJoinArm targetVar a then true
              else go c && go a
            ) (NonEmptyArray.toArray bs) && go def
          NeutralExpr (Local mbId (Level lvl)) ->
            let nm = case mbId of
                  Just (Ident n) -> sanitizeIdent n
                  Nothing -> "lvl_" <> show lvl
            in nm /= targetVar
          NeutralExpr (Let mbId (Level lvl) lVal lBody) ->
            let nm = case mbId of
                  Just (Ident n) -> sanitizeIdent n
                  Nothing -> "lvl_" <> show lvl
            in go lVal && (nm == targetVar || go lBody)
          _ -> Array.all go (exprChildren e)
      onlyRecordFieldReads fs targetVar = go
        where
        fieldSet = Set.fromFoldable (map (\(Tuple k _) -> k) fs)
        go e@(NeutralExpr syn') =
          if not (Set.member targetVar (freeVariables e)) then true
          else case syn' of
            Typed _ inner -> go inner
            Syn.TypeApp inner _ -> go inner
            Accessor base (GetProp k) | localVarName base == Just targetVar -> Set.member k fieldSet
            Local _ _ -> false
            Let mbId (Level lvl) lVal lBody ->
              let nm = case mbId of
                    Just (Ident n) -> sanitizeIdent n
                    Nothing -> "lvl_" <> show lvl
              in go lVal && (nm == targetVar || go lBody)
            _ -> Array.all go (exprChildren e)
      shrinkUnusedLeft uk = case uk of
        UnboxedEither lTy rTy | unwrapType lTy /= Unit && onlyTagOrRightUses name body -> UnboxedEither Unit rTy
        UnboxedEitherTuple lTy t0 t1 | unwrapType lTy /= Unit && onlyTagOrRightUses name body -> UnboxedEitherTuple Unit t0 t1
        _ -> uk
      isBorrowedUnboxed = case _ of
        UnboxedMaybeRef -> true
        UnboxedMaybeStrRef -> true
        UnboxedMaybeAdtRef _ -> true
        _ -> false
      tailJoinAllowed = isNothing reuseContext.altFailJoin
        && isNothing reuseContext.targetArrayPush
        && isNothing reuseContext.targetUnboxedEffScalar
        && isNothing reuseContext.targetStrOut
        && not reuseContext.targetCowStr
      capturedInClosure target = goC
        where
        goC e@(NeutralExpr syn') =
          if not (Set.member target (freeVariables e)) then false
          else case syn' of
            Let lMbId lLvl lVal lBody
              | tailJoinAllowed
              , lNm <- localIdentOf lMbId lLvl
              , Just jb <- matchTailUnitJoin lNm lVal lBody ->
                  goC jb || (lNm /= target && goC lBody)
            Abs _ _ -> true
            UncurriedAbs _ _ -> true
            UncurriedEffectAbs _ _ -> true
            EffectDefer _ -> true
            LetRec _ _ _ -> true
            _ -> Array.any goC (exprChildren e)
      mbUnboxedVal = map shrinkUnusedLeft $ case detectUnboxedLetKind valueEnums currentMod reuseContext aritiesMap globalClassFields bound val of
        Just UnboxedStrArray -> if onlyBorrowingArrayReads currentMod name body then Just UnboxedStrArray else Nothing
        Just uk | varUsesTagOrField name body ->
          if not (isBorrowedUnboxed uk) || not (capturedInClosure name body) then Just uk
          else case uk of
            UnboxedMaybeRef -> Just (UnboxedMaybe Any)
            UnboxedMaybeStrRef -> Just (UnboxedMaybe String)
            UnboxedMaybeAdtRef _ -> Just (UnboxedMaybe Any)
            _ -> Nothing
        _ -> case detectCompoundUnboxedLetKind renames valueEnums currentMod reuseContext aritiesMap globalClassFields bound val of
          Just uk@(UnboxedRecord fs) ->
            if varUsesTagOrField name body && onlyRecordFieldReads fs name body then Just uk else Nothing
          Just uk | varUsesTagOrField name body -> Just uk
          _ -> case stripCodegenWrappers val of
            NeutralExpr (CtorSaturated (Qualified mbMod _) _ _ (Ident cn) [ Tuple _ _, Tuple _ _ ])
              | (mbMod == Just (ModuleName "Data.Tuple") || (isNothing mbMod && currentMod == "Data_Tuple"))
              , sanitizeIdent cn == "Tuple"
              , Map.member "Data_Map_Internal_Node" aritiesMap
              , varUsedOnlyAsOrdTupleIntIntKey currentMod reuseContext.localOrdKinds name body ->
                  Just (UnboxedTuple Int Int)
            _ -> Nothing
  in map (\uk ->
    let aliveForVal = aliveForValOf unit
        emitIdx idxExpr =
          let idxRaw = emitExpr renames valueEnums currentMod allZeroArity boxCtx (argLoopContext mbLoop) aritiesMap globalClassFields bound aliveForVal false idxExpr
          in boxUnbox renames valueEnums globalClassFields currentMod Int (inferTypeExpr currentMod aritiesMap globalClassFields bound idxExpr) idxRaw
        Tuple isSmallMulMaybe (Tuple optPre optValCode) = case uk, matchFusedOptCall currentMod val of
          UnboxedMaybe Int, Just (OptArrayIndex arrExpr idxExpr)
            | Just arrNm <- localVarName arrExpr
            , Just sv <- Map.lookup arrNm reuseContext.intArraySliceVars ->
                let isI32 = Set.member arrNm reuseContext.int32SliceVars
                    proven = reuseContext.countedLoopBounds >>= \clb ->
                      let direct1d = do
                            ps <- Map.lookup arrNm clb.provenIntSlices
                            co <- resolveCountedOffset clb idxExpr
                            guard (co.base == ps.base && co.off >= ps.minOff && co.off <= ps.maxOff)
                            let elem = ps.sliceVar <> "[" <> countedUsizeExpr clb co.off <> "]"
                            pure (Tuple false ("std::option::Option::Some(" <> (if isI32 then "(" <> elem <> " as i64)" else elem) <> ")"))
                          directInv = do
                            iv <- resolveInvariantOffsetWith clb.invariantIntVars idxExpr
                            let k = Tuple arrNm (Tuple iv.baseVar iv.off)
                            hv <- Map.lookup k clb.provenInvIntReads
                            pure (Tuple (Set.member k clb.guardedInvIntReads) ("std::option::Option::Some(" <> hv <> ")"))
                      in case direct1d of
                        Just d -> Just d
                        Nothing -> directInv
                in case proven of
                  Just (Tuple isSmall direct) -> Tuple isSmall (Tuple "" direct)
                  Nothing -> Tuple false (Tuple "" ("{ let __ia_i: i64 = " <> emitIdx idxExpr <> "; if __ia_i >= 0 { " <> sv <> ".get(__ia_i as usize)" <> (if isI32 then ".copied().map(|__x| __x as i64)" else ".copied()") <> " } else { std::option::Option::None } }"))
          UnboxedMaybe Number, Just (OptArrayIndex arrExpr idxExpr)
            | Just arrNm <- localVarName arrExpr
            , Just sv <- Map.lookup arrNm reuseContext.numArraySliceVars ->
                let proven = reuseContext.countedLoopBounds >>= \clb ->
                      let direct1d = do
                            ps <- Map.lookup arrNm clb.provenNumSlices
                            co <- resolveCountedOffset clb idxExpr
                            guard (co.base == ps.base && co.off >= ps.minOff && co.off <= ps.maxOff)
                            pure ("std::option::Option::Some(" <> ps.sliceVar <> "[" <> countedUsizeExpr clb co.off <> "])")
                          directInv = do
                            iv <- resolveInvariantOffsetWith clb.invariantIntVars idxExpr
                            hv <- Map.lookup (Tuple arrNm (Tuple iv.baseVar iv.off)) clb.provenInvNumReads
                            pure ("std::option::Option::Some(" <> hv <> ")")
                      in case direct1d of
                        Just d -> Just d
                        Nothing -> directInv
                in case proven of
                  Just direct -> Tuple false (Tuple "" direct)
                  Nothing -> Tuple false (Tuple "" ("{ let __na_i: i64 = " <> emitIdx idxExpr <> "; if __na_i >= 0 { " <> sv <> ".get(__na_i as usize).copied() } else { std::option::Option::None } }"))
          UnboxedMaybe fTy, Just (OptArrayIndex arrExpr idxExpr)
            | isFloat32Type fTy
            , Just arrNm <- localVarName arrExpr
            , Just sv <- Map.lookup arrNm reuseContext.f32ArraySliceVars ->
                Tuple false (Tuple "" ("{ let __fa_i: i64 = " <> emitIdx idxExpr <> "; if __fa_i >= 0 { " <> sv <> ".get(__fa_i as usize).copied() } else { std::option::Option::None } }"))
          UnboxedMaybeRef, Just (OptArrayIndex arrExpr idxExpr)
            | Just arrNm <- localVarName arrExpr
            , Just sv <- Map.lookup arrNm reuseContext.boxedArraySliceVars ->
                Tuple false (Tuple "" ("{ let __ba_i: i64 = " <> emitIdx idxExpr <> "; if __ba_i >= 0 { " <> sv <> ".get(__ba_i as usize) } else { std::option::Option::None } }"))
          UnboxedMaybeStrRef, Just (OptArrayIndex arrExpr idxExpr)
            | Just arrNm <- localVarName arrExpr
            , Map.lookup arrNm reuseContext.unboxedVars == Just UnboxedStrArray ->
                Tuple false (Tuple "" (arrNm <> ".get_str(" <> emitIdx idxExpr <> ")"))
          UnboxedMaybeAdtRef _, Just (OptArrayIndex arrExpr idxExpr)
            | Just arrNm <- localVarName arrExpr
            , Just ai <- Map.lookup arrNm reuseContext.adtArraySliceVars ->
                let getExpr = if ai.isScalarAdt then ai.sliceVar <> ".get(__ba_i as usize)" else ai.sliceVar <> ".get(__ba_i as usize).copied()"
                in Tuple false (Tuple "" ("{ let __ba_i: i64 = " <> emitIdx idxExpr <> "; if __ba_i >= 0 { " <> getExpr <> " } else { std::option::Option::None } }"))
          UnboxedMaybe _, Just optCall ->
            Tuple false (emitFusedOptExpr emitExpr renames valueEnums currentMod allZeroArity boxCtx (argLoopContext mbLoop) aritiesMap globalClassFields bound aliveForVal optCall)
          _, _ ->
            let mbCowCall = case uk, stripCodegenWrappers val of
                  UnboxedTuple t0 t1, NeutralExpr (App cFn cArgs)
                    | Just fnNm <- directCallName currentMod cFn
                    , Just cs <- Map.lookup fnNm reuseContext.cowStrTupleFns
                    , Just sArg <- Array.index (NonEmptyArray.toArray cArgs) cs.strParamIdx
                    , (case stripCodegenWrappers sArg of
                        NeutralExpr (Lit (LitString _)) -> true
                        _ -> maybe false (\v -> Set.member v reuseContext.borrowedStrVars) (localVarName sArg)) ->
                        let isTupleAcc slot e = case stripCodegenWrappers e of
                              NeutralExpr (Accessor b (GetCtorField (Qualified mbM _) _ _ (Ident cn) _ fi))
                                | localVarName b == Just name
                                , (mbM == Just (ModuleName "Data.Tuple") || (isNothing mbM && currentMod == "Data_Tuple"))
                                , sanitizeIdent cn == "Tuple" && fi == slot -> true
                              _ -> false
                            onlyCowUses e = case stripCodegenWrappers e of
                              NeutralExpr (CtorSaturated (Qualified mbM _) _ (ProperName tyNm) (Ident cn) fs)
                                | Just ar <- reuseContext.activeArena
                                , (case mbM of
                                    Just (ModuleName mn) -> String.replaceAll (Pattern ".") (Replacement "_") mn
                                    Nothing -> currentMod) == currentMod
                                , sanitizeIdent tyNm == ar.adt.rustEnumName ->
                                    let sSet = fromMaybe Set.empty (Map.lookup (sanitizeIdent cn) ar.adt.strFieldMap)
                                    in Array.all (\(Tuple fi (Tuple _ fv)) -> (Set.member fi sSet && isTupleAcc cs.strSlot fv) || onlyCowUses fv) (Array.mapWithIndex Tuple fs)
                              NeutralExpr (PrimOp (Op2 (OpStringOrd _) a b)) ->
                                (isTupleAcc cs.strSlot a || onlyCowUses a) && (isTupleAcc cs.strSlot b || onlyCowUses b)
                              _ | isTupleAcc (1 - cs.strSlot) e -> true
                              NeutralExpr (Local mbId (Level lvl)) ->
                                let nm = case mbId of
                                      Just (Ident n) -> sanitizeIdent n
                                      Nothing -> "lvl_" <> show lvl
                                in nm /= name
                              NeutralExpr (Let mbId (Level lvl) lV lB) ->
                                let nm = case mbId of
                                      Just (Ident n) -> sanitizeIdent n
                                      Nothing -> "lvl_" <> show lvl
                                in onlyCowUses lV && (nm == name || onlyCowUses lB)
                              _ -> Array.all onlyCowUses (exprChildren e)
                        in if onlyCowUses body then
                             let ty0 = if cs.strSlot == 0 then "std::borrow::Cow<'_, str>" else codegenTypeInArena reuseContext.activeArena valueEnums currentMod true t0
                                 ty1 = if cs.strSlot == 1 then "std::borrow::Cow<'_, str>" else codegenTypeInArena reuseContext.activeArena valueEnums currentMod true t1
                             in Just { tyStr: "(" <> ty0 <> ", " <> ty1 <> ")", code: emitExpr renames valueEnums currentMod allZeroArity (boxCtx { targetUnboxedRet = Just uk, targetCowStr = true }) (argLoopContext mbLoop) aritiesMap globalClassFields bound aliveForVal false val }
                           else Nothing
                  _, _ -> Nothing
            in case mbCowCall of
              Just cw -> Tuple false (Tuple ("__COW_TY:" <> cw.tyStr <> "\n") cw.code)
              Nothing -> Tuple false (Tuple "" (emitExpr renames valueEnums currentMod allZeroArity (boxCtx { targetUnboxedRet = Just uk }) (argLoopContext mbLoop) aritiesMap globalClassFields bound aliveForVal false val))
        nextSmallMaybe = if isSmallMulMaybe then Set.insert name bodyReuse.smallMulMaybeIntVars else bodyReuse.smallMulMaybeIntVars
        Tuple declOptPre declTyStr = case String.stripPrefix (Pattern "__COW_TY:") optPre of
          Just rest -> Tuple "" (String.trim rest)
          Nothing -> Tuple optPre (unboxedRetRustTypeInArena reuseContext.activeArena valueEnums currentMod uk)
    in "{\n    " <> declOptPre <> "let mut " <> name <> ": " <> declTyStr <> " = " <> optValCode <> ";\n" <>
       deadCode <> "    " <> emitExpr renames valueEnums currentMod allZeroArity (bodyReuse { unboxedVars = Map.insert name uk bodyReuse.unboxedVars, smallMulMaybeIntVars = nextSmallMaybe }) newMbLoop aritiesMap globalClassFields newBound alive inEffectBlock body <> "\n}"
  ) mbUnboxedVal

tryEmitUnboxedFieldLet
  :: ExprCtx -> ReuseContext -> String -> Map.Map String ExprType -> Maybe LoopContext -> Boolean -> (Unit -> Set.Set String) -> NeutralExpr -> NeutralExpr -> Maybe String
tryEmitUnboxedFieldLet { emitExpr, renames, valueEnums, currentMod, allZeroArity, reuseContext, aritiesMap, globalClassFields, bound, alive, inEffectBlock } bodyReuse name newBound newMbLoop usedInBody aliveForValOf val body = do
  guard usedInBody
  acc <- matchUnboxedVarAccess currentMod reuseContext.unboxedVars val
  fTy <- unboxedAccessFieldTy acc
  let identOf' mbId (Level lvl) = case mbId of
        Just (Ident s) -> sanitizeIdent s
        Nothing -> "lvl_" <> show lvl
      onlyTupleSlotUsed targetVar otherIdx = go
        where
        go e@(NeutralExpr syn') =
          if not (Set.member targetVar (freeVariables e)) then true
          else case syn' of
            Typed _ inner -> go inner
            Syn.TypeApp inner _ -> go inner
            Accessor base (GetCtorField (Qualified mbM _) _ _ (Ident cn) _ idx)
              | localVarName base == Just targetVar ->
                  let cMod = case mbM of
                        Just (ModuleName mn) -> String.replaceAll (Pattern ".") (Replacement "_") mn
                        Nothing -> currentMod
                  in cMod == "Data_Tuple" && sanitizeIdent cn == "Tuple" && idx == otherIdx
            Local mbId lvl -> identOf' mbId lvl /= targetVar
            Let mbId lvl lVal lBody -> go lVal && (identOf' mbId lvl == targetVar || go lBody)
            EffectBind mbId lvl lVal lBody -> go lVal && (identOf' mbId lvl == targetVar || go lBody)
            Abs _ _ -> false
            UncurriedAbs _ _ -> false
            UncurriedEffectAbs _ _ -> false
            EffectDefer _ -> false
            LetRec _ _ _ -> false
            _ -> Array.all go (exprChildren e)
      partialMoveSlot = case acc.kind, acc.path of
        UnboxedTuple _ _, "t0" -> Just { tupExpr: acc.varName, slot: 0 }
        UnboxedTuple _ _, "t1" -> Just { tupExpr: acc.varName, slot: 1 }
        UnboxedRightTupleUnpacked tv _ _, "t0" -> Just { tupExpr: tv, slot: 0 }
        UnboxedRightTupleUnpacked tv _ _, "t1" -> Just { tupExpr: tv, slot: 1 }
        _, _ -> Nothing
      canPartialMove = case partialMoveSlot of
        Just s ->
          not (Set.member acc.varName alive)
            && not (copyScalarType valueEnums currentMod fTy)
            && onlyTupleSlotUsed acc.varName (1 - s.slot) body
        Nothing -> false
  if unwrapType fTy == Any then do
    guard canPartialMove
    s <- partialMoveSlot
    let valTy = inferTypeExpr currentMod aritiesMap globalClassFields bound val
        moveCode = boxUnbox renames valueEnums globalClassFields currentMod valTy fTy (s.tupExpr <> "." <> show s.slot)
        rawBody = emitExpr renames valueEnums currentMod allZeroArity bodyReuse newMbLoop aritiesMap globalClassFields newBound alive inEffectBlock body
    pure ("{\n    let mut " <> name <> " = " <> moveCode <> ";\n    " <> rawBody <> "\n}")
  else do
    let effAlive = if canPartialMove then Set.delete acc.varName (aliveForValOf unit) else aliveForValOf unit
    uCode <- emitUnboxedVarAs renames valueEnums currentMod globalClassFields reuseContext.unboxedVars effAlive fTy val
    let refinedBound = Map.insert name fTy bound
        fieldBodyReuse = case bodyReuse.activeArena of
          Just ar | codegenExprTypeWithValueEnums valueEnums currentMod false fTy == ar.adt.rcRepr ->
            bodyReuse { activeArena = Just (ar { localArenaVars = Set.insert name ar.localArenaVars, rcInParams = Set.delete name ar.rcInParams }) }
          _ -> bodyReuse
        origBodyTy = inferTypeExpr currentMod aritiesMap globalClassFields newBound body
        refinedBodyTy = inferTypeExpr currentMod aritiesMap globalClassFields refinedBound body
        rawBody = emitExpr renames valueEnums currentMod allZeroArity fieldBodyReuse newMbLoop aritiesMap globalClassFields refinedBound alive inEffectBlock body
        finalBody =
          if inEffectBlock || isJust reuseContext.targetUnboxedRet || isJust reuseContext.altFailJoin || continuesLoop currentMod newMbLoop body || alwaysDiverges body then rawBody
          else boxUnbox renames valueEnums globalClassFields currentMod origBodyTy refinedBodyTy rawBody
    pure ("{\n    let mut " <> name <> ": " <> codegenTypeInArena bodyReuse.activeArena valueEnums currentMod true fTy <> " = " <> uCode <> ";\n    " <> finalBody <> "\n}")

tryEmitDeferredDirectEffLet
  :: ExprCtx -> ReuseContext -> String -> Map.Map String ExprType -> Maybe LoopContext -> (Unit -> Set.Set String) -> NeutralExpr -> NeutralExpr -> Maybe String
tryEmitDeferredDirectEffLet ctx@{ emitExpr, renames, valueEnums, currentMod, allZeroArity, boxCtx, mbLoop, aritiesMap, globalClassFields, bound, alive, inEffectBlock } bodyReuse name newBound newMbLoop aliveForValOf val body =
  map (\{ effInfo, args: dArgsArr } ->
    let aliveForVal = aliveForValOf unit
        dArgsFree = map freeVariables dArgsArr
        dArgCodes = Array.mapWithIndex (\i arg ->
          let aliveForArg = Set.union aliveForVal (Array.foldl Set.union Set.empty (Array.drop (i + 1) dArgsFree))
              argRaw = emitExpr renames valueEnums currentMod allZeroArity boxCtx (argLoopContext mbLoop) aritiesMap globalClassFields bound aliveForArg false arg
              argTy = inferTypeExpr currentMod aritiesMap globalClassFields bound arg
          in boxUnbox renames valueEnums globalClassFields currentMod (fromMaybe Any (Array.index effInfo.argTypes i)) argTy argRaw
        ) dArgsArr
        bindExpr = case dArgCodes of
          [] -> "()"
          [ a0 ] -> a0
          many -> "(" <> String.joinWith ", " many <> ")"
        defPayloadTys = case dArgsArr, effInfo.argTypes of
          [ arg0 ], [ effArgTy ]
            | codegenExprTypeWithValueEnums valueEnums currentMod false effArgTy == "crate::UnknownType" ->
                let a0Ty = inferTypeExpr currentMod aritiesMap globalClassFields bound arg0
                    mbPayload = case unwrapType a0Ty of
                      Any -> localVarName arg0 >>= flip Map.lookup ctx.reuseContext.knownValPayloadTys
                      TypeVar _ -> localVarName arg0 >>= flip Map.lookup ctx.reuseContext.knownValPayloadTys
                      _ -> Just a0Ty
                in case mbPayload of
                  Just pTy -> Map.insert name pTy bodyReuse.knownValPayloadTys
                  Nothing -> bodyReuse.knownValPayloadTys
          _, _ -> bodyReuse.knownValPayloadTys
        defReuse = bodyReuse
          { deferredDirectEffVars = Map.insert name { effName: effInfo.effName, arity: Array.length effInfo.argTypes, isST: effInfo.isST } bodyReuse.deferredDirectEffVars
          , knownValPayloadTys = defPayloadTys
          }
    in "{\n    let mut " <> name <> " = " <> bindExpr <> ";\n    " <> emitExpr renames valueEnums currentMod allZeroArity defReuse newMbLoop aritiesMap globalClassFields newBound alive inEffectBlock body <> "\n}"
  ) (matchDeferredDirectEffLet ctx name val body)

tryEmitBorrowedRefOrAdtLet
  :: ExprCtx -> ReuseContext -> String -> Map.Map String ExprType -> Maybe LoopContext -> Boolean -> NeutralExpr -> NeutralExpr -> Maybe String
tryEmitBorrowedRefOrAdtLet { emitExpr, renames, valueEnums, currentMod, allZeroArity, reuseContext, aritiesMap, globalClassFields, bound, alive, inEffectBlock } bodyReuse name newBound newMbLoop usedInBody val body =
  case localVarName val of
    Just srcNm | Set.member srcNm reuseContext.borrowedRefValVars && usedInBody && onlyBorrowedRefPropUsesInEff inEffectBlock name body ->
      Just ("{\n    let " <> name <> " = " <> srcNm <> ";\n    " <> emitExpr renames valueEnums currentMod allZeroArity (bodyReuse { borrowedRefValVars = Set.insert name bodyReuse.borrowedRefValVars }) newMbLoop aritiesMap globalClassFields newBound alive inEffectBlock body <> "\n}")
    Just srcNm | Set.member srcNm reuseContext.borrowedAdtVars && usedInBody ->
      Just ("{\n    let " <> name <> " = " <> srcNm <> ";\n    " <> emitExpr renames valueEnums currentMod allZeroArity (bodyReuse { borrowedAdtVars = Set.insert name bodyReuse.borrowedAdtVars }) newMbLoop aritiesMap globalClassFields newBound alive inEffectBlock body <> "\n}")
    _ ->
      let onlyBorrowedAdtUse fRepr = goBA
            where
            borrowIdxFor fnExpr arity =
              (case localVarName fnExpr of
                Just ln -> Just ln
                Nothing -> directCallName currentMod fnExpr) >>= \cn ->
                case Map.lookup cn bodyReuse.stWorkerSpecs of
                  Just sp | sp.arity == arity, Just ab <- sp.borrowedAdtParam, ab.adtRepr == fRepr -> Just ab.paramIdx
                  _ -> case Map.lookup cn bodyReuse.localAdtBorrowLoops of
                    Just ab | ab.adtRepr == fRepr -> Just ab.paramIdx
                    _ -> case Map.lookup cn bodyReuse.adtBorrowFns of
                      Just ab | not ab.rcBorrow && ab.adtRepr == fRepr -> Just ab.paramIdx
                      _ -> Nothing
            goBA e@(NeutralExpr syn') =
              if not (Set.member name (freeVariables e)) then true
              else case syn' of
                Typed _ inner -> goBA inner
                Syn.TypeApp inner _ -> goBA inner
                EffectDefer _ -> false
                PrimOp (Op1 (OpIsTag _) a) | localVarName a == Just name -> true
                Accessor b' (GetCtorField _ _ _ _ _ _) | localVarName b' == Just name -> true
                App fnE as ->
                  let aArr = NonEmptyArray.toArray as
                      mbIdx = borrowIdxFor fnE (Array.length aArr)
                  in not (Set.member name (freeVariables fnE)) && Array.all (\(Tuple idx a) -> (mbIdx == Just idx && localVarName a == Just name) || goBA a) (Array.mapWithIndex Tuple aArr)
                UncurriedApp fnE as ->
                  let mbIdx = borrowIdxFor fnE (Array.length as)
                  in not (Set.member name (freeVariables fnE)) && Array.all (\(Tuple idx a) -> (mbIdx == Just idx && localVarName a == Just name) || goBA a) (Array.mapWithIndex Tuple as)
                Local _ _ -> localVarName e /= Just name
                Let lId _ lVal lBody -> goBA lVal && (case lId of
                  Just (Ident ln) | sanitizeIdent ln == name -> true
                  _ -> goBA lBody)
                EffectBind lId _ lVal lBody -> goBA lVal && (case lId of
                  Just (Ident ln) | sanitizeIdent ln == name -> true
                  _ -> goBA lBody)
                Abs _ _ -> false
                UncurriedAbs _ _ -> false
                UncurriedEffectAbs _ _ -> false
                LetRec _ _ _ -> false
                _ -> Array.all goBA (exprChildren e)
          onlyBorrowedValRefUse isUnknownVal = goBV
            where
            isSafeCall fnE args =
              let callAllowed = case localVarName fnE of
                    Just gNm | Just lf <- Map.lookup gNm bodyReuse.localDirectFns ->
                      let notSelfTco = maybe true (\lp -> lp.name /= gNm) newMbLoop
                      in Array.all (\(Tuple idx a) ->
                           if localVarName a /= Just name then goBV a
                           else (isUnknownVal && Set.member idx lf.borrowedRefParams)
                             || (notSelfTco && Map.member idx lf.borrowedRcParams)
                         ) (Array.mapWithIndex Tuple args)
                    _ -> case directCallName currentMod fnE of
                      Just fqn | isUnknownVal, Just vSet <- Map.lookup fqn bodyReuse.valBorrowFns ->
                        Array.all (\(Tuple idx a) -> (Set.member idx vSet && localVarName a == Just name) || goBV a) (Array.mapWithIndex Tuple args)
                      Just fqn | isUnknownVal && (fqn == "Data_Array_index" || fqn == "Data_Array_indexImpl" || fqn == "Data_Array_length" || fqn == "Data_Array_slice" || fqn == "Data_Array_unsafeIndexImpl") ->
                        Array.all (\a -> localVarName a == Just name || goBV a) args
                      _ -> false
              in not (Set.member name (freeVariables fnE)) && (callAllowed || Array.all goBV args)
            goBV e@(NeutralExpr syn') =
              if not (Set.member name (freeVariables e)) then true
              else case syn' of
                Typed _ inner -> goBV inner
                Syn.TypeApp inner _ -> goBV inner
                EffectDefer _ -> false
                Accessor b' (GetProp _) | isUnknownVal && localVarName b' == Just name -> true
                PrimOp (Op1 (OpIsTag _) a) | localVarName a == Just name -> true
                Accessor b' (GetCtorField _ _ _ _ _ _) | localVarName b' == Just name -> true
                PrimOp (Op1 OpArrayLength a) | isUnknownVal && localVarName a == Just name -> true
                PrimOp (Op2 OpArrayIndex a b) | isUnknownVal && localVarName a == Just name -> goBV b
                App fnE as -> isSafeCall fnE (NonEmptyArray.toArray as)
                UncurriedApp fnE as -> isSafeCall fnE as
                Local _ _ -> localVarName e /= Just name
                Update b' _ | localVarName b' == Just name -> false
                Let lId _ lVal lBody -> goBV lVal && (case lId of
                  Just (Ident ln) | sanitizeIdent ln == name -> true
                  _ -> goBV lBody)
                EffectBind lId _ lVal lBody -> goBV lVal && (case lId of
                  Just (Ident ln) | sanitizeIdent ln == name -> true
                  _ -> goBV lBody)
                Abs _ _ -> false
                UncurriedAbs _ _ -> false
                UncurriedEffectAbs _ _ -> false
                LetRec _ _ _ -> false
                _ -> Array.all goBV (exprChildren e)
          borrowedAdtBaseRef base bEnum = case stripCodegenWrappers base of
            NeutralExpr (Local _ _) ->
              case localVarName base of
                Just bNm | bNm /= name && not (exprBindsName bNm body) && not (Map.member bNm reuseContext.unboxedVars) ->
                  if Set.member bNm reuseContext.borrowedAdtVars then Just bNm
                  else if Set.member bNm reuseContext.borrowedRcAdtVars then Just ("(" <> bNm <> ").as_ref()")
                  else Nothing
                _ -> Nothing
            NeutralExpr (Accessor rBase (GetProp k)) ->
              case localVarName rBase of
                Just rNm | rNm /= name && not (exprBindsName rNm body)
                         , Just dr <- Map.lookup rNm reuseContext.directRecPtrVars
                         , Set.member k dr.fieldSet
                         , isNothing (lookupRecordFieldKind reuseContext.typedRecordLayouts dr.structName k) ->
                  case lookupRecordRefFieldKind reuseContext.typedRecordLayouts dr.structName k of
                    Just FieldPerceus -> Just (dr.ptrVar <> "." <> recordFieldIdent renames k <> ".as_ref().unwrap().downcast_ref::<" <> bEnum <> ">().unwrap()")
                    Nothing -> Just (dr.ptrVar <> "." <> recordFieldIdent renames k <> ".as_ref().unwrap().unwrap_class::<" <> bEnum <> ">()")
                    _ -> Nothing
                _ -> Nothing
            _ -> Nothing
      in case stripCodegenWrappers val of
        NeutralExpr (Accessor mbBase (GetCtorField (Qualified mbMod _) _ (ProperName "Maybe") (Ident "Just") _ 0))
          | usedInBody
          , (mbMod == Just (ModuleName "Data.Maybe") || (isNothing mbMod && currentMod == "Data_Maybe"))
          , Just mbNm <- localVarName mbBase
          , mbNm /= name && not (exprBindsName mbNm body)
          , Map.lookup mbNm reuseContext.unboxedVars == Just UnboxedMaybeRef ->
              let valTy = inferTypeExpr currentMod aritiesMap globalClassFields bound val
                  valRepr = codegenExprTypeWithValueEnums valueEnums currentMod false valTy
                  isUnk = valRepr == "crate::UnknownType"
                  isAdt = String.indexOf (Pattern "std::rc::Rc<") valRepr == Just 0 && SCU.takeRight 1 valRepr == ">"
              in if (isUnk || isAdt) && onlyBorrowedValRefUse isUnk body then
                   let brReuse = bodyReuse { borrowedRefValVars = Set.insert name bodyReuse.borrowedRefValVars }
                   in Just ("{\n    let " <> name <> ": &crate::UnknownType = match " <> mbNm <> " { std::option::Option::Some(__uf) => __uf, _ => unreachable!() };\n    " <> emitExpr renames valueEnums currentMod allZeroArity brReuse newMbLoop aritiesMap globalClassFields newBound alive inEffectBlock body <> "\n}")
                 else Nothing
        NeutralExpr (Accessor rBase (GetProp k))
          | usedInBody
          , Just rNm <- localVarName rBase
          , rNm /= name && not (exprBindsName rNm body)
          , Just dr <- Map.lookup rNm reuseContext.directRecPtrVars
          , Set.member k dr.fieldSet
          , isNothing (lookupRecordFieldKind reuseContext.typedRecordLayouts dr.structName k) ->
              let valTy = inferTypeExpr currentMod aritiesMap globalClassFields bound val
                  valRepr = codegenExprTypeWithValueEnums valueEnums currentMod false valTy
                  fIdent = recordFieldIdent renames k
                  mbRefK = lookupRecordRefFieldKind reuseContext.typedRecordLayouts dr.structName k
              in if String.indexOf (Pattern "std::rc::Rc<") valRepr == Just 0 && SCU.takeRight 1 valRepr == ">" && onlyBorrowedAdtUse valRepr body then
                   let innerAdt = SCU.dropRight 1 (SCU.drop 12 valRepr)
                       baReuse = bodyReuse { borrowedAdtVars = Set.insert name bodyReuse.borrowedAdtVars }
                   in case mbRefK of
                     Just FieldPerceus ->
                       Just ("{\n    let " <> name <> ": &" <> innerAdt <> " = " <> dr.ptrVar <> "." <> fIdent <> ".as_ref().unwrap().downcast_ref::<" <> innerAdt <> ">().unwrap();\n    " <> emitExpr renames valueEnums currentMod allZeroArity baReuse newMbLoop aritiesMap globalClassFields newBound alive inEffectBlock body <> "\n}")
                     Nothing ->
                       Just ("{\n    let " <> name <> ": &" <> innerAdt <> " = " <> dr.ptrVar <> "." <> fIdent <> ".as_ref().unwrap().unwrap_class::<" <> innerAdt <> ">();\n    " <> emitExpr renames valueEnums currentMod allZeroArity baReuse newMbLoop aritiesMap globalClassFields newBound alive inEffectBlock body <> "\n}")
                     _ -> Nothing
                 else if valRepr == "crate::UnknownType" && isNothing mbRefK && onlyBorrowedValRefUse true body then
                   let brReuse = bodyReuse { borrowedRefValVars = Set.insert name bodyReuse.borrowedRefValVars }
                   in Just ("{\n    let " <> name <> ": &crate::UnknownType = " <> dr.ptrVar <> "." <> fIdent <> ".as_ref().unwrap();\n    " <> emitExpr renames valueEnums currentMod allZeroArity brReuse newMbLoop aritiesMap globalClassFields newBound alive inEffectBlock body <> "\n}")
                 else Nothing
        NeutralExpr (Accessor base (GetCtorField (Qualified mbMod _) _ (ProperName bTy) (Ident bCn) _ fIdx))
          | usedInBody ->
              let bMod = maybe currentMod (\(ModuleName mn) -> String.replaceAll (Pattern ".") (Replacement "_") mn) mbMod
                  bCtor = sanitizeIdent bCn
                  bEnum = if bMod == currentMod then "crate::" <> sanitizeIdent bTy else "Purs_" <> bMod <> "::" <> sanitizeIdent bTy
                  fTy = case Map.lookup (bMod <> "_" <> bCtor) aritiesMap of
                    Just cTy -> fromMaybe Any (Array.index (extractAllArgTypes cTy) fIdx)
                    Nothing -> Any
                  fRepr = codegenExprTypeWithValueEnums valueEnums currentMod false fTy
                  matchPats = String.joinWith ", " (map (\idx -> if idx == fIdx then "ref __bf" else "_") (Array.range 0 fIdx)) <> ", .."
              in case borrowedAdtBaseRef base bEnum of
                Nothing -> Nothing
                Just bRef ->
                  if not (bMod == "Data_Map_Internal" && sanitizeIdent bTy == "Map") && String.indexOf (Pattern "std::rc::Rc<") fRepr == Just 0 && SCU.takeRight 1 fRepr == ">" && onlyBorrowedAdtUse fRepr body then
                    let innerAdt = SCU.dropRight 1 (SCU.drop 12 fRepr)
                        baReuse = bodyReuse { borrowedAdtVars = Set.insert name bodyReuse.borrowedAdtVars }
                    in Just ("{\n    let mut " <> name <> ": &" <> innerAdt <> " = { match " <> bRef <> " { " <> bEnum <> "::" <> bCtor <> "(" <> matchPats <> ") => __bf.as_ref(), _ => unreachable!() } };\n    " <> emitExpr renames valueEnums currentMod allZeroArity baReuse newMbLoop aritiesMap globalClassFields newBound alive inEffectBlock body <> "\n}")
                  else if not (bMod == "Data_Map_Internal" && sanitizeIdent bTy == "Map") && (fRepr == "crate::UnknownType" || fRepr == "purust_core::Value") && onlyBorrowedValRefUse true body then
                    let brReuse = bodyReuse { borrowedRefValVars = Set.insert name bodyReuse.borrowedRefValVars }
                    in Just ("{\n    let " <> name <> ": &crate::UnknownType = { match " <> bRef <> " { " <> bEnum <> "::" <> bCtor <> "(" <> matchPats <> ") => __bf, _ => unreachable!() } };\n    " <> emitExpr renames valueEnums currentMod allZeroArity brReuse newMbLoop aritiesMap globalClassFields newBound alive inEffectBlock body <> "\n}")
                  else Nothing
        _ -> Nothing

tryEmitRecDeltaOrDirectRecLet
  :: ExprCtx -> ReuseContext -> String -> Map.Map String ExprType -> Maybe LoopContext -> Boolean -> (Unit -> Set.Set String) -> NeutralExpr -> NeutralExpr -> Maybe String
tryEmitRecDeltaOrDirectRecLet { emitExpr, renames, valueEnums, currentMod, allZeroArity, reuseContext, boxCtx, mbLoop, aritiesMap, globalClassFields, bound, alive, inEffectBlock } bodyReuse name newBound newMbLoop usedInBody aliveForValOf val body =
  let mbRecValCall = matchTcoRecValCall currentMod reuseContext.tcoRecValFns val
      mbRecDeltaLet = do
        guard usedInBody
        m <- mbRecValCall
        dfs <- m.deltaFields
        recArg <- Array.index m.args m.recIdx
        rInNm <- localVarName recArg
        guard (rInNm /= name && not (exprBindsName rInNm body) && onlyBorrowedRefPropUsesInEff inEffectBlock name body)
        pure { dfs, recArg }
      mbDirectRecLet = do
        guard usedInBody
        let vTy = inferTypeExpr currentMod aritiesMap globalClassFields bound val
        rec <- closedRecordStruct reuseContext.typedRecordLayouts renames reuseContext.knownRecordShapes vTy
        guard (rec.structName /= "Record_a" && codegenExprTypeWithValueEnums valueEnums currentMod false vTy == "crate::UnknownType")
        guard (onlyBorrowedRefPropUsesInEff inEffectBlock name body && allDirectRecPropsValid name rec.fieldSet body && not (hasLitRecordMentioning name body))
        let matchFlatRecFn args fn = case directCallName currentMod fn >>= flip Map.lookup reuseContext.flatRecFns of
              Just spec ->
                spec.retStruct == Just rec.structName
                  && Array.length args == spec.arity
                  && Array.all (\p ->
                       if p.kind /= "slice" then true
                       else case Array.index args p.idx >>= localVarName >>= flip Map.lookup reuseContext.flatRecSliceVars of
                         Just fr -> fr.structName == p.structName
                         Nothing -> false
                     ) spec.params
              Nothing -> false
            isFlatRecCall = case stripCodegenWrappers val of
              NeutralExpr (App fn args) -> matchFlatRecFn (NonEmptyArray.toArray args) fn
              NeutralExpr (UncurriedApp fn args) -> matchFlatRecFn args fn
              _ -> false
            isRv = maybe false (\m -> isNothing m.deltaFields && m.structName == Just rec.structName) mbRecValCall || isFlatRecCall
        guard (countDirectPropReads name body >= (if isRv then 1 else 2))
        pure { rec, isRv }
  in case mbRecDeltaLet of
    Just { dfs, recArg } ->
      let deltaSpecs = Array.mapWithIndex (\i (Tuple prop ty) -> { prop, ty, varName: "__purust_rf_" <> name <> "_" <> fieldBase renames prop, lvl: Level (-790 - i) }) dfs
          deltaMap = Map.fromFoldable (map (\s -> Tuple s.prop { varName: s.varName, ty: s.ty, lvl: s.lvl }) deltaSpecs)
          rwBody = substRecordDeltaReads name recArg deltaMap body
          pat = case deltaSpecs of
            [ s ] -> "mut " <> s.varName
            _ -> "(" <> String.joinWith ", " (map (\s -> "mut " <> s.varName) deltaSpecs) <> ")"
          retTyStr = unboxedRetRustType valueEnums currentMod (UnboxedScalarDelta dfs)
          valExpr = emitExpr renames valueEnums currentMod allZeroArity (boxCtx { targetUnboxedRet = Just (UnboxedScalarDelta dfs) }) (argLoopContext mbLoop) aritiesMap globalClassFields bound (Set.union alive (freeVariables rwBody)) false val
          deltaBound = Array.foldl (\b s -> Map.insert s.varName s.ty b) bound deltaSpecs
          deltaReuse0 = shadowReuseVars (map _.varName deltaSpecs) bodyReuse
          mbHoistRecArg = do
            rInNm <- localVarName recArg
            guard (not (Map.member rInNm deltaReuse0.directRecPtrVars))
            let rTy = case Map.lookup rInNm bound of
                  Just t | unwrapType t /= Any -> t
                  _ -> fromMaybe Any (Map.lookup rInNm reuseContext.knownValPayloadTys)
            rec <- closedRecordStruct reuseContext.typedRecordLayouts renames reuseContext.knownRecordShapes rTy
            guard (rec.structName /= "Record_a" && codegenExprTypeWithValueEnums valueEnums currentMod false rTy == "crate::UnknownType")
            guard (onlyBorrowedRefPropUsesInEff inEffectBlock rInNm rwBody && allDirectRecPropsValid rInNm rec.fieldSet rwBody)
            guard (not (hasLitRecordMentioning rInNm rwBody) && countDirectPropReads rInNm rwBody >= 2)
            pure { rInNm, rec }
      in Just $ case mbHoistRecArg of
        Just { rInNm, rec } ->
          let ptrVar = "__purust_dr_" <> rInNm
              slowVar = "__purust_dr_slow_" <> rInNm
              isBorrowed = Set.member rInNm reuseContext.borrowedRefValVars
              refExpr = if isBorrowed then rInNm else "&" <> rInNm
              drReuse = deltaReuse0 { directRecPtrVars = Map.insert rInNm { structName: rec.structName, fieldSet: rec.fieldSet, ptrVar, isMut: false, stSlot: Nothing } deltaReuse0.directRecPtrVars }
              bodyCode = emitExpr renames valueEnums currentMod allZeroArity drReuse newMbLoop aritiesMap globalClassFields deltaBound alive inEffectBlock rwBody
          in "{\n    let " <> pat <> ": " <> retTyStr <> " = " <> valExpr <> ";\n    let mut " <> slowVar <> ": std::option::Option<Box<" <> rec.structName <> ">> = std::option::Option::None;\n    let " <> ptrVar <> ": &" <> rec.structName <> " = if let std::option::Option::Some(__r) = purust_core::" <> rec.structName <> "::borrow_from_value(" <> refExpr <> ") { __r } else { " <> slowVar <> " = std::option::Option::Some((" <> refExpr <> ").clone().__purust_materialize_" <> rec.structName <> "()); " <> slowVar <> ".as_deref().unwrap() };\n    " <> bodyCode <> "\n}"
        Nothing -> "{\n    let " <> pat <> ": " <> retTyStr <> " = " <> valExpr <> ";\n    " <> emitExpr renames valueEnums currentMod allZeroArity deltaReuse0 newMbLoop aritiesMap globalClassFields deltaBound alive inEffectBlock rwBody <> "\n}"
    Nothing -> map (\{ rec, isRv } ->
      let ptrVar = "__purust_dr_" <> name
          valVar = "__purust_dr_val_" <> name
          slowVar = "__purust_dr_slow_" <> name
          drReuse = bodyReuse { directRecPtrVars = Map.insert name { structName: rec.structName, fieldSet: rec.fieldSet, ptrVar, isMut: false, stSlot: Nothing } bodyReuse.directRecPtrVars }
      in if isRv then
        let valExpr = emitExpr renames valueEnums currentMod allZeroArity (boxCtx { targetUnboxedRet = Just (UnboxedClosedRecord rec.structName) }) (argLoopContext mbLoop) aritiesMap globalClassFields bound (aliveForValOf unit) false val
        in "{\n    let " <> valVar <> ": " <> rec.structName <> " = " <> valExpr <> ";\n    let " <> ptrVar <> ": &" <> rec.structName <> " = &" <> valVar <> ";\n    " <> emitExpr renames valueEnums currentMod allZeroArity drReuse newMbLoop aritiesMap globalClassFields newBound alive inEffectBlock body <> "\n}"
      else
        let mbBorrowedValRef = case stripCodegenWrappers val of
              NeutralExpr (Local _ _)
                | Just vNm <- localVarName val
                , vNm /= name && not (exprBindsName vNm body)
                , Set.member vNm reuseContext.borrowedRefValVars || not (Set.member vNm (freeVariables body))
                , not (Map.member vNm reuseContext.unboxedVars)
                , not (Map.member vNm reuseContext.directRecPtrVars)
                , not (Map.member vNm reuseContext.ownedDirectRecVars) ->
                  Just (if Set.member vNm reuseContext.borrowedRefValVars then vNm else "&(" <> vNm <> ")")
              NeutralExpr (Accessor mbBase (GetCtorField (Qualified mbMod _) _ (ProperName "Maybe") (Ident "Just") _ 0))
                | (mbMod == Just (ModuleName "Data.Maybe") || (isNothing mbMod && currentMod == "Data_Maybe"))
                , Just mbNm <- localVarName mbBase
                , mbNm /= name && not (exprBindsName mbNm body)
                , Map.lookup mbNm reuseContext.unboxedVars == Just UnboxedMaybeRef ->
                  Just ("match " <> mbNm <> " { std::option::Option::Some(__uf) => __uf, _ => unreachable!() }")
              NeutralExpr (Accessor base (GetCtorField (Qualified mbMod _) _ (ProperName bTy) (Ident bCn) _ fIdx))
                | Just bNm <- localVarName base
                , bNm /= name && not (exprBindsName bNm body)
                , Set.member bNm reuseContext.borrowedAdtVars || Set.member bNm reuseContext.borrowedRcAdtVars
                , not (Map.member bNm reuseContext.unboxedVars) ->
                  let bMod = maybe currentMod (\(ModuleName mn) -> String.replaceAll (Pattern ".") (Replacement "_") mn) mbMod
                      bCtor = sanitizeIdent bCn
                      bEnum = if bMod == currentMod then "crate::" <> sanitizeIdent bTy else "Purs_" <> bMod <> "::" <> sanitizeIdent bTy
                      fRepr = case Map.lookup (bMod <> "_" <> bCtor) aritiesMap >>= \cTy -> Array.index (extractAllArgTypes cTy) fIdx of
                        Just fTy -> codegenExprTypeWithValueEnums valueEnums currentMod false fTy
                        Nothing -> ""
                  in if not (bMod == "Data_Map_Internal" && sanitizeIdent bTy == "Map") && (fRepr == "crate::UnknownType" || fRepr == "purust_core::Value") then
                       let bRef = if Set.member bNm reuseContext.borrowedAdtVars then bNm else "(" <> bNm <> ").as_ref()"
                           matchPats = String.joinWith ", " (map (\idx -> if idx == fIdx then "ref __bf" else "_") (Array.range 0 fIdx)) <> ", .."
                       in Just ("match " <> bRef <> " { " <> bEnum <> "::" <> bCtor <> "(" <> matchPats <> ") => __bf, _ => unreachable!() }")
                     else Nothing
              _ -> Nothing
            bodyCode = emitExpr renames valueEnums currentMod allZeroArity drReuse newMbLoop aritiesMap globalClassFields newBound alive inEffectBlock body
        in case mbBorrowedValRef of
          Just bValExpr ->
            "{\n    let " <> valVar <> ": &crate::UnknownType = " <> bValExpr <> ";\n    let mut " <> slowVar <> ": std::option::Option<Box<" <> rec.structName <> ">> = std::option::Option::None;\n    let " <> ptrVar <> ": &" <> rec.structName <> " = if let std::option::Option::Some(__r) = purust_core::" <> rec.structName <> "::borrow_from_value(" <> valVar <> ") { __r } else { " <> slowVar <> " = std::option::Option::Some((*(" <> valVar <> ")).clone().__purust_materialize_" <> rec.structName <> "()); " <> slowVar <> ".as_deref().unwrap() };\n    " <> bodyCode <> "\n}"
          Nothing ->
            let valExpr = emitExpr renames valueEnums currentMod allZeroArity boxCtx (argLoopContext mbLoop) aritiesMap globalClassFields bound (aliveForValOf unit) false val
            in "{\n    let " <> valVar <> " = " <> valExpr <> ";\n    let mut " <> slowVar <> ": std::option::Option<Box<" <> rec.structName <> ">> = std::option::Option::None;\n    let " <> ptrVar <> ": &" <> rec.structName <> " = if let std::option::Option::Some(__r) = purust_core::" <> rec.structName <> "::borrow_from_value(&" <> valVar <> ") { __r } else { " <> slowVar <> " = std::option::Option::Some(" <> valVar <> ".clone().__purust_materialize_" <> rec.structName <> "()); " <> slowVar <> ".as_deref().unwrap() };\n    " <> bodyCode <> "\n}"
    ) mbDirectRecLet
