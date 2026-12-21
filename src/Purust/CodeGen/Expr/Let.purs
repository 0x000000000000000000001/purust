-- | Let-binding arm dispatcher orchestrating fused lookup/branch/chain/unboxed let lowering.
module Purust.CodeGen.Expr.Let
  ( emitLetArm
  ) where

import Prelude
import Data.Array as Array
import Data.Array.NonEmpty as NonEmptyArray
import Data.Map as Map
import Data.Maybe (Maybe(..), isJust)
import Data.Set as Set
import Data.Tuple (Tuple(..))
import PureScript.Backend.Optimizer.CoreFn (ExprType(..), Ident, Literal(..), Prop(..))
import PureScript.Backend.Optimizer.Semantics (NeutralExpr(..))
import PureScript.Backend.Optimizer.Syntax (BackendOperator(..), BackendSyntax(..), Level, Pair(..))
import Purust.CodeGen.Array.Analysis (executesInEffectBlockWith, inlineEffectLetWith)
import Purust.CodeGen.Array.EmitConstTraverse (isPureConstDictRecord)
import Purust.CodeGen.Expr.AppPreludeEmit (isKnownPreludeDict)
import Purust.CodeGen.Array.EmitTraverseCow (tryEmitCowTraverseMaybe)
import Purust.CodeGen.Effect.Emit (emitTailRecEffect)
import Purust.CodeGen.Expr.AbsEmit (emitInt32Expr)
import Purust.CodeGen.Expr.LetFlatChain (sinkShortCircuitLets, tryEmitAltJoinTco, tryEmitFlatLetChain, tryEmitFlatMapLet, tryEmitFusedListOrScalarRecLet, tryEmitTwoListPopLet)
import Purust.CodeGen.Expr.LetScope (floatLetRhsLambda, sinkPureAbsIntoBranch, tightenDeadClosureLet)
import Purust.CodeGen.Expr.LetFusedBranches (tryEmitFusedMapFindMinMax, tryEmitFusedRegexMatchLenBranch, tryEmitFusedSplitFold, tryEmitFusedUnconsBranch)
import Purust.CodeGen.Expr.LetMapLookup (tryEmitFusedMapLookup)
import Purust.CodeGen.Expr.LetOptBranch (tryEmitFusedOptBranch)
import Purust.CodeGen.Expr.LetRecGroup (tryEmitDirectLetFn)
import Purust.CodeGen.Expr.LetTailJoin (tryEmitTailJoinBlock)
import Purust.CodeGen.Expr.LetUnboxed (shadowLetReuseContext, tryEmitBorrowedRefOrAdtLet, tryEmitCuSliceOrStackStrLet, tryEmitDeadCellTransfer, tryEmitDeferredDirectEffLet, tryEmitLinearOrQueueLet, tryEmitRecDeltaOrDirectRecLet, tryEmitUnboxedFieldLet, tryEmitUnboxedLet)
import Purust.CodeGen.Ir.Analysis (activeInt32Vars, argLoopContext, canHitFailCtor, continuesLoop, evalEffectCode, extractFusedPeekBranch, extractFusedPeekLet, extractTailRecCallback, resolveAffineOffset, resolveBoundedRoIdx, resolveCountedOffset, tailRecEffectCall)
import Purust.CodeGen.Ir.Core (alwaysDiverges, boxedTyForUnboxed, containsIdentifier, extractPeekImplCall, inferTypeExpr, isDeadPureNullary, isNativeInt32ExprWith, shadowReuseVars, unboxRet)
import Purust.CodeGen.Ir.Simplify (expandLocalFnCaptures, inlineLocalCtorHelperLet, inlineSingleStateTraverseLet, inlineSingleUseLazyLet, inlineVirtualRecordLet)
import Purust.CodeGen.ReuseContextOps (firstLazyOr)
import Purust.CodeGen.TypeRepr (boundNames, boxUnbox, directCallName, exprChildren, exprMentionsVar, freeVariables, inlineBranchAppLet, inlineCtorBranchLet, inlineJoinThunk, inlinePartialAppLet, isEffectNode, localIdentOf, localVarName, stripCodegenWrappers, unwrapType)
import Purust.CodeGen.Types (ExprCtx)
import Purust.Opt.ArenaRegion.Analysis (letValProducesArena)
import Purust.Opt.LocalSTArrayOpt (inlineReplicateIntoThawLet)
import Purust.Opt.UnboxedRecState (withMovableRecStateVars)

emitLetArm :: ExprCtx -> Maybe Ident -> Level -> NeutralExpr -> NeutralExpr -> String
emitLetArm exprCtx@{ emitExpr, renames, valueEnums, currentMod, allZeroArity, reuseContext, boxCtx, mbLoop, aritiesMap, globalClassFields, bound, alive, inEffectBlock, expr } mbId lvl val body =
  let
    name = localIdentOf mbId lvl
    usedInBody = exprMentionsVar name body
    baseAlive = case reuseContext.altFailJoin of
      Just aj | canHitFailCtor aj.failCtor body -> Set.union alive aj.fbAlive
      _ -> alive
    aliveForValOf _ =
      if Map.isEmpty reuseContext.stWorkerSpecs && Map.isEmpty reuseContext.directRecPtrVars then
        let targets = Set.difference (expandLocalFnCaptures reuseContext.localDirectFns (freeVariables val)) baseAlive
        in if Set.isEmpty targets then baseAlive
           else if Set.size targets <= 4 then Set.union baseAlive (Set.filter (\v -> exprMentionsVar v body) targets)
           else Set.union baseAlive (freeVariables body)
      else Set.union baseAlive (freeVariables body)
    valTy = inferTypeExpr currentMod aritiesMap globalClassFields bound val
    newBound = Map.insert name valTy bound
    isDeadPureValue :: NeutralExpr -> Boolean
    isDeadPureValue e = case stripCodegenWrappers e of
      NeutralExpr (Local _ _) -> true
      NeutralExpr (Lit (LitArray xs)) -> Array.all isDeadPureValue xs
      NeutralExpr (Lit (LitRecord ps)) -> Array.all (\(Prop _ v) -> isDeadPureValue v) ps
      NeutralExpr (Lit _) -> true
      NeutralExpr (Abs _ _) -> true
      NeutralExpr (UncurriedAbs _ _) -> true
      NeutralExpr (UncurriedEffectAbs _ _) -> true
      NeutralExpr (CtorDef _ _ _ _) -> true
      NeutralExpr PrimUndefined -> true
      NeutralExpr (Accessor base _) -> isDeadPureValue base
      NeutralExpr (PrimOp (Op1 _ a)) -> isDeadPureValue a
      NeutralExpr (PrimOp (Op2 _ a b)) -> isDeadPureValue a && isDeadPureValue b
      NeutralExpr (CtorSaturated _ _ _ _ fields) -> Array.all (\(Tuple _ v) -> isDeadPureValue v) fields
      _ -> false
    deadCode = if usedInBody then "" else "    drop(" <> name <> ");\n"
    newMbLoop = case mbLoop of
      Just l | l.name == name -> Nothing
      _ -> mbLoop
    noUnboxedOrPush = not (isJust reuseContext.targetUnboxedRet || isJust reuseContext.targetArrayPush)
    reEmitInCtx = emitExpr renames valueEnums currentMod allZeroArity reuseContext newMbLoop aritiesMap globalClassFields bound alive inEffectBlock
    inlineTailRecInLet _ =
      if isJust reuseContext.targetArrayPush then Nothing
      else case stripCodegenWrappers body of
        NeutralExpr (App fn args)
          | Just trCall <- tailRecEffectCall currentMod fn (NonEmptyArray.toArray args)
          , localVarName trCall.callback == Just name
          , not (exprMentionsVar name trCall.seed)
          , not (exprMentionsVar name val)
          , isJust (extractTailRecCallback currentMod reuseContext.directEffFns aritiesMap globalClassFields bound val) ->
              let trCode = emitTailRecEffect emitExpr renames valueEnums currentMod allZeroArity boxCtx aritiesMap globalClassFields bound alive inEffectBlock val trCall.seed
              in Just $ case reuseContext.targetUnboxedRet of
                Just uk -> unboxRet renames valueEnums globalClassFields currentMod uk (boxUnbox renames valueEnums globalClassFields currentMod (boxedTyForUnboxed uk) (inferTypeExpr currentMod aritiesMap globalClassFields bound expr) trCode)
                Nothing -> trCode
        _ -> Nothing
    reEmitInlined inlined =
      let origTy = inferTypeExpr currentMod aritiesMap globalClassFields newBound body
          inlinedTy = inferTypeExpr currentMod aritiesMap globalClassFields bound inlined
          raw = reEmitInCtx inlined
      in if inEffectBlock || isJust reuseContext.targetUnboxedRet || isJust reuseContext.targetArrayPush || continuesLoop currentMod newMbLoop inlined || alwaysDiverges inlined
         then raw
         else boxUnbox renames valueEnums globalClassFields currentMod origTy inlinedTy raw
    tryInlinePartialApp _ = map reEmitInlined (inlinePartialAppLet currentMod aritiesMap bound name val body)
    emitAfterBodyReuse _ =
      let bodyReuse0 = shadowLetReuseContext currentMod name val newMbLoop reuseContext
          inferredPayloadTy = case unwrapType valTy of
            Any -> case localVarName val >>= flip Map.lookup reuseContext.knownValPayloadTys of
              Just pTy -> Just pTy
              Nothing ->
                let innerTy = inferTypeExpr currentMod aritiesMap globalClassFields bound (stripCodegenWrappers val)
                in case unwrapType innerTy of
                  Any -> Nothing
                  TypeVar _ -> Nothing
                  _ -> Just innerTy
            TypeVar _ -> localVarName val >>= flip Map.lookup reuseContext.knownValPayloadTys
            _ -> Nothing
          bodyReuse = case inferredPayloadTy of
            Just pTy -> bodyReuse0 { knownValPayloadTys = Map.insert name pTy bodyReuse0.knownValPayloadTys }
            Nothing -> bodyReuse0
          stripEffectDeferLet e@(NeutralExpr syn') = case syn' of
            EffectDefer inner -> stripEffectDeferLet inner
            Abs _ inner -> stripEffectDeferLet inner
            UncurriedEffectAbs _ inner -> stripEffectDeferLet inner
            Typed _ inner -> stripEffectDeferLet inner
            _ -> e
          onlyUsedInProvenCountedIdx clb' = goIdx
            where
            isProvenPeek arrNm idxE =
              (case Map.lookup arrNm clb'.provenSTArrs, resolveCountedOffset clb' idxE of
                Just ps, Just co -> co.base == ps.base && co.off >= ps.minOff && co.off <= ps.maxOff
                _, _ -> false)
              || (case resolveCountedOffset clb' idxE of
                Just co -> case Map.lookup (Tuple arrNm co.base) clb'.provenSTRoSlices of
                  Just ps -> co.off >= ps.minOff && co.off <= ps.maxOff
                  Nothing -> false
                Nothing -> false)
              || (case resolveBoundedRoIdx clb' idxE of
                Just br ->
                  (case Map.lookup (Tuple arrNm br.base) clb'.provenSTRoSlices of
                    Just ps -> ps.minOff <= 0 && ps.maxOff >= 0
                    Nothing -> false)
                  || (case Map.lookup arrNm clb'.provenSTArrs of
                    Just ps -> ps.readOnly && ps.base == br.base && ps.minOff <= 0 && ps.maxOff >= 0
                    Nothing -> false)
                Nothing -> false)
              || (case resolveAffineOffset currentMod clb' idxE of
                Just aff -> Map.member (Tuple arrNm aff) clb'.provenSTAffine
                Nothing -> false)
            isProvenPoke arrNm idxE =
              case Map.lookup arrNm clb'.provenSTArrs, resolveCountedOffset clb' idxE of
                Just ps, Just co -> not ps.readOnly && co.base == ps.base && co.off >= ps.minOff && co.off <= ps.maxOff
                _, _ -> false
            goIdx e = case stripCodegenWrappers e of
              NeutralExpr (EffectDefer inner) -> goIdx inner
              NeutralExpr (EffectBind ebId ebLvl ebVal ebRest) ->
                let ebNm = localIdentOf ebId ebLvl
                    realEbVal = stripEffectDeferLet ebVal
                    fv = "__purust_peek_" <> ebNm
                    isFused = case extractPeekImplCall currentMod realEbVal of
                      Just _ ->
                        isJust (extractFusedPeekBranch ebNm fv ebRest)
                          || (case extractFusedPeekLet ebNm fv ebRest of
                                Just pl -> not (isEffectNode pl.justVal) && not (isEffectNode pl.nothingVal)
                                Nothing -> false)
                      Nothing -> false
                in case isFused, extractPeekImplCall currentMod realEbVal of
                  true, Just pk
                    | localVarName pk.idx == Just name
                    , Just arrNm <- localVarName pk.arr
                    , isProvenPeek arrNm pk.idx ->
                        ebNm == name || goIdx ebRest
                  _, _ -> goIdx realEbVal && (ebNm == name || goIdx ebRest)
              NeutralExpr (Let lId lLvl lVal lRest) ->
                let lNm = localIdentOf lId lLvl
                in goIdx lVal && (lNm == name || goIdx lRest)
              NeutralExpr (Branch bs fb) ->
                goIdx fb && Array.all (\(Pair c arm) -> goIdx c && goIdx arm) (NonEmptyArray.toArray bs)
              NeutralExpr (App fn args) -> case directCallName currentMod fn, NonEmptyArray.toArray args of
                Just "Data_Array_ST_poke", [ idxE, valE, arrE ]
                  | localVarName idxE == Just name
                  , Just arrNm <- localVarName arrE
                  , isProvenPoke arrNm idxE -> goIdx valE
                _, _ -> not (exprMentionsVar name e)
              NeutralExpr (UncurriedEffectApp fn args) -> case directCallName currentMod fn, args of
                Just "Data_Array_ST_pokeImpl", [ idxE, valE, arrE ]
                  | localVarName idxE == Just name
                  , Just arrNm <- localVarName arrE
                  , isProvenPoke arrNm idxE -> goIdx valE
                _, _ -> not (exprMentionsVar name e)
              _ -> not (exprMentionsVar name e)
          skipDeadCountedIdxLet = case reuseContext.countedLoopBounds, bodyReuse.countedLoopBounds of
            Just clb, Just clb'
              | (isJust (resolveCountedOffset clb val) || isJust (resolveBoundedRoIdx clb val) || isJust (resolveAffineOffset currentMod clb val))
              , onlyUsedInProvenCountedIdx clb' body ->
                  Just (emitExpr renames valueEnums currentMod allZeroArity bodyReuse newMbLoop aritiesMap globalClassFields newBound alive inEffectBlock body)
            _, _ -> Nothing
          varCapturedByClosure target = goCap
            where
            goCap e = case stripCodegenWrappers e of
              NeutralExpr (EffectBind ebId ebLvl ebVal ebRest) ->
                goCap (stripEffectDeferLet ebVal) || (localIdentOf ebId ebLvl /= target && goCap ebRest)
              NeutralExpr (Let lId lLvl lVal lRest) ->
                goCap lVal || (localIdentOf lId lLvl /= target && goCap lRest)
              NeutralExpr (Branch bs fb) ->
                goCap fb || Array.any (\(Pair c arm) -> goCap c || goCap arm) (NonEmptyArray.toArray bs)
              NeutralExpr (Abs _ _) -> exprMentionsVar target e
              NeutralExpr (UncurriedAbs _ _) -> exprMentionsVar target e
              NeutralExpr (UncurriedEffectAbs _ _) -> exprMentionsVar target e
              NeutralExpr (EffectDefer _) -> exprMentionsVar target e
              NeutralExpr (LetRec _ _ _) -> exprMentionsVar target e
              _ -> Array.any goCap (exprChildren e)
          emitPlainFallback _ = case skipDeadCountedIdxLet of
            Just skipped -> skipped
            Nothing ->
              let emitPlainBody r =
                    if inEffectBlock && not (executesInEffectBlockWith r currentMod body) && not (continuesLoop currentMod newMbLoop body) && not (alwaysDiverges body) then
                      let raw = emitExpr renames valueEnums currentMod allZeroArity r newMbLoop aritiesMap globalClassFields newBound alive false body
                      in evalEffectCode (boxUnbox renames valueEnums globalClassFields currentMod Any (inferTypeExpr currentMod aritiesMap globalClassFields newBound body) raw)
                    else
                      emitExpr renames valueEnums currentMod allZeroArity r newMbLoop aritiesMap globalClassFields newBound alive inEffectBlock body
                  int32s = activeInt32Vars reuseContext mbLoop
                  canNarrowLetI32 =
                    not (Set.isEmpty int32s)
                      && unwrapType valTy == Int
                      && usedInBody
                      && name /= "_"
                      && not (Set.member name (boundNames body))
                      && not (varCapturedByClosure name body)
                      && isNativeInt32ExprWith reuseContext.smallMulIntVars reuseContext.smallMulMaybeIntVars int32s val
              in if canNarrowLetI32 then
                let i32ValCode = emitInt32Expr emitExpr renames valueEnums currentMod allZeroArity boxCtx mbLoop aritiesMap globalClassFields bound (aliveForValOf unit) val
                    i32BodyReuse = bodyReuse { localInt32Vars = Set.insert name bodyReuse.localInt32Vars }
                in "{\n    let mut " <> name <> ": i32 = " <> i32ValCode <> ";\n" <>
                   "    " <> emitPlainBody i32BodyReuse <> "\n}"
              else
                let plainBodyReuse = case bodyReuse.activeArena of
                      Just ar | letValProducesArena ar valueEnums currentMod reuseContext aritiesMap globalClassFields bound val ->
                        bodyReuse { activeArena = Just (ar { localArenaVars = Set.insert name ar.localArenaVars, rcInParams = Set.delete name ar.rcInParams }) }
                      _ -> bodyReuse
                    plainBodyCode = emitPlainBody plainBodyReuse
                in if not reuseContext.devMode && (isPureConstDictRecord val || isKnownPreludeDict currentMod val || isDeadPureValue val) && not (containsIdentifier name plainBodyCode) then
                     plainBodyCode
                   else
                     let valBoxCtx = withMovableRecStateVars boxCtx baseAlive val [ body ]
                     in "{\n    let mut " <> name <> " = " <> emitExpr renames valueEnums currentMod allZeroArity valBoxCtx (argLoopContext mbLoop) aritiesMap globalClassFields bound (aliveForValOf unit) false val <> ";\n" <>
                     deadCode <>
                     "    " <> plainBodyCode <> "\n}"
      in firstLazyOr
        [ \_ -> tryEmitUnboxedLet exprCtx bodyReuse name newBound newMbLoop aliveForValOf deadCode val body
        , \_ -> tryEmitUnboxedFieldLet exprCtx bodyReuse name newBound newMbLoop usedInBody aliveForValOf val body
        , \_ -> tryEmitDeferredDirectEffLet exprCtx bodyReuse name newBound newMbLoop aliveForValOf val body
        , \_ -> tryEmitBorrowedRefOrAdtLet exprCtx bodyReuse name newBound newMbLoop usedInBody val body
        , \_ -> tryEmitRecDeltaOrDirectRecLet exprCtx bodyReuse name newBound newMbLoop usedInBody aliveForValOf val body
        , \_ -> if usedInBody then tryEmitDirectLetFn exprCtx name val newMbLoop body else Nothing
        , \_ -> tryEmitFlatLetChain exprCtx newBound
        ] emitPlainFallback
  in firstLazyOr
    [ inlineTailRecInLet
    , \_ -> tryEmitFusedMapLookup exprCtx name newBound newMbLoop val body
    , \_ -> if isJust reuseContext.targetArrayPush then Nothing else tryEmitFusedMapFindMinMax exprCtx name newBound newMbLoop val body
    , \_ -> if isJust reuseContext.targetArrayPush then Nothing else tryEmitFusedOptBranch exprCtx name newBound newMbLoop val body
    , \_ -> if isJust reuseContext.targetArrayPush then Nothing else tryEmitCowTraverseMaybe exprCtx name newBound newMbLoop val body
    , \_ -> if noUnboxedOrPush then tryEmitFusedUnconsBranch exprCtx name newBound newMbLoop val body else Nothing
    , \_ -> if noUnboxedOrPush then tryEmitFusedRegexMatchLenBranch exprCtx name newBound newMbLoop val body else Nothing
    , \_ -> if noUnboxedOrPush then tryEmitFusedSplitFold exprCtx name newBound val body else Nothing
    , \_ -> tryEmitFlatMapLet exprCtx name newBound newMbLoop aliveForValOf val body
    , \_ -> tryEmitFusedListOrScalarRecLet exprCtx name newBound newMbLoop val body
    , \_ -> if inEffectBlock then map (emitExpr renames valueEnums currentMod allZeroArity reuseContext newMbLoop aritiesMap globalClassFields bound alive true) (inlineReplicateIntoThawLet currentMod name val body) else Nothing
    , \_ -> if inEffectBlock then map (emitExpr renames valueEnums currentMod allZeroArity reuseContext newMbLoop aritiesMap globalClassFields bound alive true) (inlineEffectLetWith reuseContext currentMod name val body) else Nothing
    , \_ -> map reEmitInlined (inlineJoinThunk name val body)
    , \_ -> if isJust reuseContext.altFailJoin || isJust reuseContext.targetArrayPush || isJust reuseContext.targetUnboxedRet then Nothing else map reEmitInlined (floatLetRhsLambda reuseContext.localDirectFns mbId lvl val body)
    , \_ -> map reEmitInlined (inlineBranchAppLet name val body)
    , tryInlinePartialApp
    , \_ -> if inEffectBlock || isJust reuseContext.altFailJoin then Nothing else map reEmitInlined (sinkShortCircuitLets mbId lvl val body)
    , \_ -> if isJust reuseContext.altFailJoin || isJust reuseContext.targetArrayPush || isJust reuseContext.targetUnboxedRet then Nothing else map reEmitInlined (sinkPureAbsIntoBranch reuseContext.localDirectFns mbId lvl val body)
    , \_ -> if isJust reuseContext.altFailJoin || isJust reuseContext.targetArrayPush || isJust reuseContext.targetUnboxedRet then Nothing else map reEmitInlined (tightenDeadClosureLet reuseContext.localDirectFns mbId lvl val body)
    , \_ -> map reEmitInlined (inlineSingleStateTraverseLet currentMod reuseContext name val body)
    , \_ -> map reEmitInlined (inlineVirtualRecordLet currentMod name val body)
    , \_ -> map reEmitInlined (inlineSingleUseLazyLet currentMod name val body)
    , \_ -> tryEmitTwoListPopLet exprCtx name newBound newMbLoop val body
    , \_ -> map reEmitInlined (inlineLocalCtorHelperLet currentMod reuseContext.localCtorHelpers name mbId lvl val body)
    , \_ -> map reEmitInlined (inlineCtorBranchLet name mbId lvl val body)
    , \_ -> tryEmitAltJoinTco exprCtx name lvl newBound newMbLoop val body
    , \_ -> tryEmitTailJoinBlock exprCtx name lvl newBound newMbLoop val body
    , \_ -> tryEmitDeadCellTransfer exprCtx val
    , \_ -> tryEmitLinearOrQueueLet exprCtx name newBound newMbLoop aliveForValOf deadCode val body
    , \_ -> tryEmitCuSliceOrStackStrLet exprCtx name newMbLoop usedInBody aliveForValOf val body
    , \_ -> case localVarName val >>= \orig -> Map.lookup orig reuseContext.intSTArrVars of
        Just stInfo ->
          let shadowed = shadowReuseVars [ name ] reuseContext
              aliasReuse = shadowed { intSTArrVars = Map.insert name stInfo shadowed.intSTArrVars }
          in Just (emitExpr renames valueEnums currentMod allZeroArity aliasReuse newMbLoop aritiesMap globalClassFields newBound alive inEffectBlock body)
        Nothing -> Nothing
    , \_ -> if not usedInBody && (isDeadPureNullary val || isDeadPureValue val) then Just (reEmitInCtx body) else Nothing
    , \_ -> if isJust reuseContext.targetUnboxedRet && localVarName body == Just name then Just (reEmitInCtx val) else Nothing
    ] emitAfterBodyReuse
