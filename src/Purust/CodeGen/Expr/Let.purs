-- | Let-binding arm for expression emission (fused map lookups, opt/uncons/regex branches, let chains).
module Purust.CodeGen.Expr.Let
  ( emitLetArm
  ) where

import Prelude
import Control.Alternative (guard)
import PureScript.Backend.Optimizer.Syntax (BackendSyntax(..), BackendAccessor(..), BackendOperator(..), BackendOperator1(..), Pair(..), Level(..))
import PureScript.Backend.Optimizer.Syntax as Syn
import PureScript.Backend.Optimizer.Semantics (NeutralExpr(..))
import Purust.ReturnCells (reuseNestedConstructor)
import Purust.OwnedFields (projectionChain)
import Purust.RecordLayouts (fieldKindUnwrapMethod, lookupRecordFieldKind)
import Purust.ListIntrinsics (ListCall(..))
import Purust.ListIntrinsics as ListIntrinsics
import Purust.MapIntrinsics (KeyOrd(..), MapCall(..))
import Purust.MapIntrinsics as MapIntrinsics
import Purust.Utf16 (rustStrLiteral)
import PureScript.Backend.Optimizer.CoreFn (ExprType(..), Ident(..), Literal(..), ModuleName(..), ProperName(..), Prop(..), Qualified(..))
import PureScript.Backend.Optimizer.CoreFn as CoreFn
import Data.String as String
import Data.Array as Array
import Data.Array.NonEmpty as NonEmptyArray
import Data.Traversable (traverse)
import Data.Newtype (unwrap)
import Data.Tuple (Tuple(..))
import Data.Set as Set
import Data.Map as Map
import Data.String.Pattern (Pattern(..), Replacement(..))
import Data.Maybe (Maybe(..), fromMaybe, isJust, isNothing)
import Data.Either (Either(..))
import Purust.CodeGen.Types (FlatMapKind(..), LinearLoopMapKind(..), QueueElemKind(..), UnboxedRetKind(..), ArrayIntrinsic(..), FusedOptCall(..), ExprCtx)
import Purust.CodeGen.TypeRepr (closedRecordStruct, unwrapType, codegenExprTypeWithValueEnums, exprMentionsVar, boxUnbox, extractAllArgTypes, extractAbsParams, getTyPrefix, exprChildren, boundNames, stripCodegenWrappers, directCallName, isEffectNode, inlineJoinThunk, extractDirectAbsParams, arrayIntrinsicCall, localVarName, extractFoldStep2, freeVariables, fieldBase, recordFieldIdent, sanitizeIdent, inlinePartialAppLet, inlineCtorBranchLet, strVarIsBorrowSafe, onlyReadsOtherRecordFields, extractFusedUnconsBranch, sharedAdtUnboxInner, unboxedRetRustType)
import Purust.CodeGen.IrCore (alwaysDiverges, hasTailSelfCall, matchAltJoinBody, checkAltJoinTree, shouldUseStackStr, keyOrdTupleRefCmpBody, emitStackTupleKeyPart, inferTypeExpr, eqPureKeyExpr, matchLinearLetUpdate, boxedTyForUnboxed, unboxRet, varUsedOnlyAsOrdTupleIntIntKey, shadowReuseVars, isDeadPureNullary)
import Purust.CodeGen.IrAnalysis (continuesLoop, argLoopContext, bindOwnedFields, ownedFieldsPattern, stripEffectWrappers, resolveCountedOffset, countedUsizeExpr, extractFusedPeekBranch, canHitFailCtor, extractFusedPeekLet, extractFusedPeekBranchGuarded, evalEffectCode, tailRecEffectCall, extractTailRecCallback, matchFusedOptCall, extractTupleCtorArgs, varUsesTagOrField, matchUnboxedVarAccess, unboxedAccessFieldTy)
import Purust.CodeGen.IrSimplify (inlineVirtualRecordLet, inlineSingleStateTraverseLet, inlineSingleUseLazyLet, inlineLocalCtorHelperLet)
import Purust.CodeGen.ArrayAnalysis (maySetFastExnWith, inlineEffectLetWith, executesInEffectBlockWith, inferEffectScalarLeafTyWith)
import Purust.CodeGen.MapAnalysis (matchFlatMapLet)
import Purust.CodeGen.ListAnalysis (matchTwoListPopLet, matchTwoListQueueLetUpdate)
import Purust.CodeGen.LoopAnalysis (ownedFieldSources, rewriteOwnedFields, onlyBorrowedRefPropUses, extractFusedRegexMatchFirstLenBranch, detectUnboxedLetKind, emitUnboxedVarAs)
import Purust.CodeGen.PrimEmit (tryEmitStackStrAppend, emitFusedOptExpr)
import Purust.CodeGen.ListEmit (emitListCallWithTransforms, emitTwoListQueueUpdate)
import Purust.CodeGen.MapEmit (emitScalarizedFoldRecordLet, emitFlatMapProducer, emitLinearMapUpdate)
import Purust.CodeGen.EffectEmit (emitTailRecEffect)

emitLetArm :: ExprCtx -> Maybe Ident -> Level -> NeutralExpr -> NeutralExpr -> String
emitLetArm { emitExpr, renames, valueEnums, currentMod, allZeroArity, reuseContext, boxCtx, mbLoop, aritiesMap, globalClassFields, bound, alive, inEffectBlock, expr } mbId lvl val body =
    let
      name = case mbId of
        Just (Ident nameRaw) -> sanitizeIdent nameRaw
        Nothing -> "lvl_" <> show (unwrap lvl)
      bodyVars = freeVariables body
      aliveForVal = Set.union alive (case reuseContext.altFailJoin of
        Just aj | canHitFailCtor aj.failCtor body -> Set.union bodyVars aj.fbAlive
        _ -> bodyVars)
      valTy = inferTypeExpr currentMod aritiesMap globalClassFields bound val
      newBound = Map.insert name valTy bound
      -- if name is not in bodyVars, it's dead immediately
      deadCode = if Set.member name bodyVars then "" else "    drop(" <> name <> ");\n"
      newMbLoop = case mbLoop of
        Just l | l.name == name -> Nothing
        _ -> mbLoop
      -- Deep chains of plain lets (effect sequences, dictionary cascades) used
      -- to nest one Rust block per binding, so rustc's parser recursed once per
      -- binding and overflowed its stack on large modules. Emit consecutive
      -- plain lets as a single block of `let` statements instead. The chain is
      -- generated lazily from the shape analysis: both the flat and the plain
      -- branch generate the body, so building them eagerly would duplicate
      -- every continuation and blow up exponentially.
      collectLetChain acc e =
        if isJust reuseContext.targetUnboxedRet || isJust reuseContext.altFailJoin then Nothing
        else case stripCodegenWrappers e of
        NeutralExpr (Let chainIdent chainLevel chainValue chainBody)
          | Array.null (projectionChain chainValue)
          , cName <- fromMaybe ("lvl_" <> show (unwrap chainLevel)) (map (\(Ident n) -> sanitizeIdent n) chainIdent)
          , not (inEffectBlock && isJust (inlineEffectLetWith reuseContext currentMod cName chainValue chainBody))
          , isNothing (inlineJoinThunk cName chainValue chainBody)
          , isNothing (inlinePartialAppLet currentMod aritiesMap cName chainValue chainBody)
          , isNothing (inlineSingleStateTraverseLet currentMod reuseContext cName chainValue chainBody)
          , isNothing (inlineVirtualRecordLet currentMod cName chainValue chainBody)
          , isNothing (inlineSingleUseLazyLet currentMod cName chainValue chainBody)
          , isNothing (inlineLocalCtorHelperLet currentMod reuseContext.localCtorHelpers cName chainIdent chainLevel chainValue chainBody)
          , isNothing (matchTwoListPopLet currentMod reuseContext.localCtorHelpers reuseContext.twoListQueues cName chainValue chainBody)
          , isNothing (inlineCtorBranchLet cName chainIdent chainLevel chainValue chainBody)
          , not (not inEffectBlock && case mbLoop of
              Just l | l.tco && l.name /= cName -> isJust (matchAltJoinBody currentMod cName chainBody)
              _ -> false)
          , not (isMapLookupExpr chainValue && (isJust (extractFusedPeekBranch cName ("__purust_mlookup_" <> cName) chainBody) || isJust (extractFusedPeekLet cName ("__purust_mlookup_" <> cName) chainBody)))
          , not (isMapFindMinMaxExpr chainValue && isJust (extractFusedPeekBranch cName ("__purust_fmm_" <> cName) chainBody))
          , not (isFusableOptLet cName chainValue chainBody)
          , not (isFusableUnconsLet cName chainValue chainBody)
          , not (isFusableRegexMatchLenLet cName chainValue chainBody)
          , not (isFusableSplitFoldLet cName chainValue chainBody)
          , not (isFusableScalarRecFoldLet cName chainValue chainBody)
          , not (isFusableFlatMapLet cName chainValue chainBody)
          , isNothing (detectUnboxedLetKind valueEnums currentMod reuseContext aritiesMap globalClassFields bound chainValue)
          , isNothing (matchUnboxedVarAccess currentMod reuseContext.unboxedVars chainValue >>= unboxedAccessFieldTy >>= \t -> if unwrapType t /= Any then Just t else Nothing)
          , not (Map.member cName reuseContext.unboxedVars)
          , isNothing (reuseContext.countedLoopBounds >>= \clb -> resolveCountedOffset clb chainValue)
          , not (not (Set.member cName (freeVariables chainBody)) && isDeadPureNullary chainValue)
          , not (case localVarName chainValue of
              Just v -> Set.member v reuseContext.borrowedStrVars
              Nothing -> false) ->
              let entry = { ident: chainIdent, level: chainLevel, value: chainValue, body: chainBody } in
              case stripCodegenWrappers chainBody of
                NeutralExpr (Let _ _ _ _) -> collectLetChain (Array.snoc acc entry) chainBody
                _ -> Just { lets: Array.snoc acc entry, body: chainBody }
        _ -> Nothing
      isFusableOptLet cName cVal cBody = case matchFusedOptCall currentMod cVal of
        Nothing -> false
        Just _ ->
          let fv = "__purust_opt_" <> cName
          in isJust (extractFusedPeekBranchGuarded cName fv cBody) || case stripCodegenWrappers cBody of
            NeutralExpr (Let _ _ nextVal nextBody) ->
              not (Set.member cName (freeVariables nextBody)) && isJust (extractFusedPeekBranchGuarded cName fv nextVal)
            _ -> false
      matchUnconsVal cVal = case stripCodegenWrappers cVal of
        NeutralExpr (App uFn uArgs)
          | directCallName currentMod uFn == Just "Data_String_CodeUnits_uncons"
          , [ sArg ] <- NonEmptyArray.toArray uArgs -> Just sArg
        _ -> Nothing
      isFusableUnconsLet cName cVal cBody = case matchUnconsVal cVal of
        Nothing -> false
        Just _ -> isJust (extractFusedUnconsBranch cName ("__purust_uc_h_" <> cName) ("__purust_uc_t_" <> cName) cBody)
      matchRegexMatchVal cVal = case stripCodegenWrappers cVal of
        NeutralExpr (App mFn mArgs) -> case directCallName currentMod mFn, NonEmptyArray.toArray mArgs of
          Just "Data_String_Regex_match", [ rArg, sArg ] -> Just { rArg, sArg }
          Just "Data_String_Regex__match", [ jArg, nArg, rArg, sArg ]
            | directCallName currentMod jArg == Just "Data_Maybe_Just"
            , directCallName currentMod nArg == Just "Data_Maybe_Nothing" -> Just { rArg, sArg }
          _, _ -> Nothing
        _ -> Nothing
      isFusableRegexMatchLenLet cName cVal cBody = case matchRegexMatchVal cVal of
        Nothing -> false
        Just _ -> isJust (extractFusedRegexMatchFirstLenBranch currentMod cName ("__purust_re_len_" <> cName) cBody)
      matchSplitFoldLet cName cVal cBody =
        let matchSplit = case stripCodegenWrappers cVal of
              NeutralExpr (App sFn sArgs)
                | directCallName currentMod sFn == Just "Data_String_Common_split"
                , [ sepE, textE ] <- NonEmptyArray.toArray sArgs -> Just { sep: sepE, text: textE }
              _ -> Nothing
            matchFoldTarget targetExpr isEffPure = case stripCodegenWrappers targetExpr of
              NeutralExpr (App fFn fArgs)
                | Just (FoldArray { isRight: false, fn: fExpr, init, arr }) <- arrayIntrinsicCall currentMod false fFn (NonEmptyArray.toArray fArgs)
                , localVarName arr == Just cName
                , not (Set.member cName (freeVariables fExpr))
                , Just (Tuple params stepBody) <- extractFoldStep2 fExpr
                , fnArgTys <- extractAllArgTypes (inferTypeExpr currentMod aritiesMap globalClassFields newBound fExpr)
                , accTy <- fromMaybe Any (Array.index fnArgTys 0)
                , elTy <- fromMaybe Any (Array.index fnArgTys 1)
                , unwrapType elTy == String
                , accParam <- fromMaybe "_" (Array.index params 0)
                , elParam <- fromMaybe "_" (Array.index params 1)
                , elParam /= "_"
                , strVarIsBorrowSafe currentMod aritiesMap reuseContext.strBorrowFns Nothing elParam stepBody ->
                    let lenVarName = "__purust_sp_len_" <> cName
                        replaceLen e@(NeutralExpr synL) = case stripCodegenWrappers e of
                          NeutralExpr (PrimOp (Op1 OpArrayLength a)) | localVarName a == Just cName ->
                            Just { used: true, expr: NeutralExpr (Typed Int (NeutralExpr (Local (Just (Ident lenVarName)) (Level (-930))))) }
                          NeutralExpr (App lFn lArgs)
                            | directCallName currentMod lFn == Just "Data_Array_length"
                            , [ a ] <- NonEmptyArray.toArray lArgs
                            , localVarName a == Just cName ->
                                Just { used: true, expr: NeutralExpr (Typed Int (NeutralExpr (Local (Just (Ident lenVarName)) (Level (-930))))) }
                          _ -> case synL of
                            Local mbL lv ->
                              let ln = case mbL of
                                    Just (Ident n) -> sanitizeIdent n
                                    Nothing -> "lvl_" <> show (unwrap lv)
                              in if ln == cName then Nothing else Just { used: false, expr: e }
                            Typed t inner -> map (\r -> { used: r.used, expr: NeutralExpr (Typed t r.expr) }) (replaceLen inner)
                            Syn.TypeApp inner t -> map (\r -> { used: r.used, expr: NeutralExpr (Syn.TypeApp r.expr t) }) (replaceLen inner)
                            PrimOp (Op1 op1 a) -> map (\r -> { used: r.used, expr: NeutralExpr (PrimOp (Op1 op1 r.expr)) }) (replaceLen a)
                            PrimOp (Op2 op2 a b) -> do
                              ra <- replaceLen a
                              rb <- replaceLen b
                              pure { used: ra.used || rb.used, expr: NeutralExpr (PrimOp (Op2 op2 ra.expr rb.expr)) }
                            App h as -> do
                              rh <- replaceLen h
                              ras <- traverse replaceLen as
                              pure { used: rh.used || Array.any _.used (NonEmptyArray.toArray ras), expr: NeutralExpr (App rh.expr (map _.expr ras)) }
                            _ -> if Set.member cName (freeVariables e) then Nothing else Just { used: false, expr: e }
                    in map (\ri -> \sep text -> { sep, text, accTy, accParam, elParam, stepBody, initExpr: ri.expr, needsLen: ri.used, lenVarName, resTy: inferTypeExpr currentMod aritiesMap globalClassFields newBound targetExpr, isEffPure }) (replaceLen init)
              _ -> Nothing
        in case matchSplit of
          Nothing -> Nothing
          Just sp -> case stripCodegenWrappers cBody of
            NeutralExpr (EffectPure inner) | inEffectBlock -> map (\f -> f sp.sep sp.text) (matchFoldTarget inner true)
            _ -> map (\f -> f sp.sep sp.text) (matchFoldTarget cBody false)
      isFusableSplitFoldLet cName cVal cBody = isJust (matchSplitFoldLet cName cVal cBody)
      matchScalarRecFoldLet cName cVal cBody =
        let foldMb = case stripCodegenWrappers cVal of
              NeutralExpr (App fFn fArgs) -> case arrayIntrinsicCall currentMod false fFn (NonEmptyArray.toArray fArgs) of
                Just (FoldArray r) | not r.isRight -> Just r
                _ -> Nothing
              NeutralExpr (UncurriedApp fFn fArgs) -> case arrayIntrinsicCall currentMod false fFn fArgs of
                Just (FoldArray r) | not r.isRight -> Just r
                _ -> Nothing
              _ -> Nothing
        in case foldMb of
          Just fSpec -> case stripCodegenWrappers fSpec.init of
            NeutralExpr (Lit (LitRecord initProps))
              | Array.length initProps >= 1 && Array.length initProps <= 8 ->
                  let keys = Set.fromFoldable (map (\(Prop k _) -> k) initProps)
                      identNameOf' m l = case m of
                        Just (Ident n) -> sanitizeIdent n
                        Nothing -> "lvl_" <> show (unwrap l)
                      onlyReadsRecProps e@(NeutralExpr syn') = case syn' of
                        Typed _ inner -> onlyReadsRecProps inner
                        Syn.TypeApp inner _ -> onlyReadsRecProps inner
                        Accessor base (GetProp k) | localVarName base == Just cName -> Set.member k keys
                        Local mbId' lvl' -> identNameOf' mbId' lvl' /= cName
                        Let mbId' lvl' v b -> onlyReadsRecProps v && (identNameOf' mbId' lvl' == cName || onlyReadsRecProps b)
                        EffectBind mbId' lvl' v b -> onlyReadsRecProps v && (identNameOf' mbId' lvl' == cName || onlyReadsRecProps b)
                        Abs ps b -> Array.any (\(Tuple m l) -> identNameOf' m l == cName) (NonEmptyArray.toArray ps) || onlyReadsRecProps b
                        UncurriedAbs ps b -> Array.any (\(Tuple m l) -> identNameOf' m l == cName) ps || onlyReadsRecProps b
                        UncurriedEffectAbs ps b -> Array.any (\(Tuple m l) -> identNameOf' m l == cName) ps || onlyReadsRecProps b
                        LetRec _ bs b ->
                          Array.any (\(Tuple (Ident n) _) -> sanitizeIdent n == cName) (NonEmptyArray.toArray bs)
                            || (Array.all (\(Tuple _ v) -> onlyReadsRecProps v) (NonEmptyArray.toArray bs) && onlyReadsRecProps b)
                        _ -> Array.all onlyReadsRecProps (exprChildren e)
                  in if exprMentionsVar cName cBody && onlyReadsRecProps cBody then Just fSpec else Nothing
            _ -> Nothing
          Nothing -> Nothing
      isFusableScalarRecFoldLet cName cVal cBody = isJust (matchScalarRecFoldLet cName cVal cBody)
      isFusableFlatMapLet cName cVal cBody = isJust (matchFlatMapLet currentMod reuseContext aritiesMap cName cVal cBody)
      isMapLookupExpr v =
        let hasMapAdt = Map.member "Data_Map_Internal_Node" aritiesMap
              && Map.member "Data_Tuple_Tuple" aritiesMap
              && Map.member "Data_Maybe_Just" aritiesMap
              && Map.member "Data_Ord_ordInt" aritiesMap
        in case stripCodegenWrappers v of
          NeutralExpr (App lFn lArgs) ->
            case MapIntrinsics.matchMapIntrinsicCall currentMod reuseContext.localOrdKinds hasMapAdt true lFn (NonEmptyArray.toArray lArgs) of
              Just (MapLookup _) -> true
              _ -> false
          NeutralExpr (UncurriedApp lFn lArgs) ->
            case MapIntrinsics.matchMapIntrinsicCall currentMod reuseContext.localOrdKinds hasMapAdt true lFn lArgs of
              Just (MapLookup _) -> true
              _ -> false
          _ -> false
      isMapFindMinMaxExpr v =
        let hasMapAdt = Map.member "Data_Map_Internal_Node" aritiesMap
              && Map.member "Data_Maybe_Just" aritiesMap
        in case stripCodegenWrappers v of
          NeutralExpr (App lFn lArgs) ->
            case MapIntrinsics.matchMapIntrinsicCall currentMod reuseContext.localOrdKinds hasMapAdt true lFn (NonEmptyArray.toArray lArgs) of
              Just (MapFindMin _) -> true
              Just (MapFindMax _) -> true
              _ -> false
          NeutralExpr (UncurriedApp lFn lArgs) ->
            case MapIntrinsics.matchMapIntrinsicCall currentMod reuseContext.localOrdKinds hasMapAdt true lFn lArgs of
              Just (MapFindMin _) -> true
              Just (MapFindMax _) -> true
              _ -> false
          _ -> false
      chainInfo = collectLetChain [] expr
      inlineTailRecInLet :: String -> NeutralExpr -> NeutralExpr -> Maybe { callback :: NeutralExpr, seed :: NeutralExpr }
      inlineTailRecInLet letName letVal letBody = case stripCodegenWrappers letBody of
        NeutralExpr (App fn args)
          | Just trCall <- tailRecEffectCall currentMod fn (NonEmptyArray.toArray args)
          , Just cbLocal <- localVarName trCall.callback
          , cbLocal == letName
          , not (Set.member letName (freeVariables trCall.seed))
          , not (Set.member letName (freeVariables letVal))
          , isJust (extractTailRecCallback currentMod reuseContext.directEffFns aritiesMap globalClassFields bound letVal) ->
              Just { callback: letVal, seed: trCall.seed }
        _ -> Nothing
      genFlatChain chain =
          let
            lastInlined = case Array.last chain.lets of
              Just lastLet ->
                let lastName = case lastLet.ident of
                      Just (Ident nameRaw) -> sanitizeIdent nameRaw
                      Nothing -> "lvl_" <> show (unwrap lastLet.level)
                in case stripCodegenWrappers chain.body of
                  NeutralExpr (App fn args)
                    | Just trCall <- tailRecEffectCall currentMod fn (NonEmptyArray.toArray args)
                    , Just cbLocal <- localVarName trCall.callback
                    , cbLocal == lastName
                    , not (Set.member lastName (freeVariables trCall.seed))
                    , not (Set.member lastName (freeVariables lastLet.value)) ->
                        Just (Left { prefix: Array.dropEnd 1 chain.lets, callback: lastLet.value, seed: trCall.seed })
                  _ ->
                    if inEffectBlock then
                      map (\inlined -> Right { prefix: Array.dropEnd 1 chain.lets, expr: inlined })
                        (inlineEffectLetWith reuseContext currentMod lastName lastLet.value chain.body)
                    else Nothing
              Nothing -> Nothing
            step st chainLet =
              let
                chainName = case chainLet.ident of
                  Just (Ident nameRaw) -> sanitizeIdent nameRaw
                  Nothing -> "lvl_" <> show (unwrap chainLet.level)
                chainBodyVars = freeVariables chainLet.body
                chainAliveForVal = Set.union alive chainBodyVars
                chainValCode = emitExpr renames valueEnums currentMod allZeroArity boxCtx (argLoopContext st.mbLoop) aritiesMap globalClassFields st.bound chainAliveForVal false chainLet.value
                chainValTy = inferTypeExpr currentMod aritiesMap globalClassFields st.bound chainLet.value
                chainDead = if Set.member chainName chainBodyVars then "" else "    drop(" <> chainName <> ");\n"
                chainMbLoop = case st.mbLoop of
                  Just l | l.name == chainName -> Nothing
                  _ -> st.mbLoop
              in { code: st.code <> "    let mut " <> chainName <> " = " <> chainValCode <> ";\n" <> chainDead
                 , bound: Map.insert chainName chainValTy st.bound
                 , mbLoop: chainMbLoop
                 }
            chainBodyReuse letsToFilter =
              if Map.isEmpty reuseContext.deadCellCandidates then reuseContext
              else
                let killed = Array.foldl (\acc cl ->
                      let cn = case cl.ident of
                            Just (Ident nameRaw) -> sanitizeIdent nameRaw
                            Nothing -> "lvl_" <> show (unwrap cl.level)
                      in Set.insert cn (Set.union acc (freeVariables cl.value))) Set.empty letsToFilter
                in reuseContext { deadCellCandidates = Map.filter (\nm -> not (Set.member nm killed)) reuseContext.deadCellCandidates }
          in case lastInlined of
            Just (Left info) ->
              let folded = Array.foldl step { code: "", bound, mbLoop } info.prefix
              in case extractTailRecCallback currentMod reuseContext.directEffFns aritiesMap globalClassFields folded.bound info.callback of
                Just _ ->
                  let tailCode = emitTailRecEffect emitExpr renames valueEnums currentMod allZeroArity (reuseContext { deadCellCandidates = Map.empty }) aritiesMap globalClassFields folded.bound alive inEffectBlock info.callback info.seed
                  in "{\n" <> folded.code <> "    " <> tailCode <> "\n}"
                Nothing ->
                  let foldedAll = Array.foldl step { code: "", bound, mbLoop } chain.lets
                      chainBodyCode = emitExpr renames valueEnums currentMod allZeroArity (chainBodyReuse chain.lets) foldedAll.mbLoop aritiesMap globalClassFields foldedAll.bound alive inEffectBlock chain.body
                  in "{\n" <> foldedAll.code <> "    " <> chainBodyCode <> "\n}"
            Just (Right info) ->
              let folded = Array.foldl step { code: "", bound, mbLoop } info.prefix
                  chainBodyCode = emitExpr renames valueEnums currentMod allZeroArity (chainBodyReuse info.prefix) folded.mbLoop aritiesMap globalClassFields folded.bound alive true info.expr
              in "{\n" <> folded.code <> "    " <> chainBodyCode <> "\n}"
            Nothing ->
              let folded = Array.foldl step { code: "", bound, mbLoop } chain.lets
                  chainBodyCode = emitExpr renames valueEnums currentMod allZeroArity (chainBodyReuse chain.lets) folded.mbLoop aritiesMap globalClassFields folded.bound alive inEffectBlock chain.body
              in "{\n" <> folded.code <> "    " <> chainBodyCode <> "\n}"
      helperFor qualified@(Qualified _ (Ident ctor)) (ProperName typeName) = do
        helper <- Map.lookup (getTyPrefix currentMod qualified <> ctor) reuseContext.constructors
        if helper.typeName == typeName then Just { name: helper.name, resultType: helper.resultType } else Nothing
      isBuilder qualified = Array.any (\helper -> helper.name == qualified) (Array.fromFoldable (Map.values reuseContext.constructors))
      representation = codegenExprTypeWithValueEnums valueEnums currentMod false
      candidates = ownedFieldSources valueEnums currentMod aritiesMap globalClassFields bound (Set.unions [ alive, reuseContext.borrowedAdtVars, reuseContext.borrowedRcAdtVars, Map.keys reuseContext.stackListParams, Map.keys reuseContext.unboxedVars ]) (projectionChain val)
      transfer fields = do
        guard (not (hasTailSelfCall currentMod mbLoop expr))
        rewritten <- rewriteOwnedFields valueEnums currentMod aritiesMap globalClassFields bound fields expr
        reused <- reuseNestedConstructor representation helperFor isBuilder ("std::rc::Rc<" <> fields.nativeType <> ">") fields.source rewritten
        pure { fields, reused }
      fusedMapLookup :: Maybe { ord :: NeutralExpr, keyKind :: Maybe KeyOrd, key :: NeutralExpr, mp :: NeutralExpr, fieldVar :: String, justArm :: NeutralExpr, nothingArm :: NeutralExpr, continuation :: Maybe { letName :: String, rest :: NeutralExpr } }
      fusedMapLookup =
        let hasMapAdt = Map.member "Data_Map_Internal_Node" aritiesMap
              && Map.member "Data_Tuple_Tuple" aritiesMap
              && Map.member "Data_Maybe_Just" aritiesMap
              && Map.member "Data_Ord_ordInt" aritiesMap
            lookupCall = case stripCodegenWrappers val of
              NeutralExpr (App lFn lArgs) ->
                MapIntrinsics.matchMapIntrinsicCall currentMod reuseContext.localOrdKinds hasMapAdt true lFn (NonEmptyArray.toArray lArgs)
              NeutralExpr (UncurriedApp lFn lArgs) ->
                MapIntrinsics.matchMapIntrinsicCall currentMod reuseContext.localOrdKinds hasMapAdt true lFn lArgs
              _ -> Nothing
        in case lookupCall of
          Just (MapLookup { ord, keyKind, key, map: mp }) ->
            let fieldVar = "__purust_mlookup_" <> name
            in case extractFusedPeekBranch name fieldVar body of
              Just br -> Just { ord, keyKind, key, mp, fieldVar, justArm: br.justArm, nothingArm: br.nothingArm, continuation: Nothing }
              Nothing -> case extractFusedPeekLet name fieldVar body of
                Just pl | not (isEffectNode pl.justVal) && not (isEffectNode pl.nothingVal) ->
                  Just { ord, keyKind, key, mp, fieldVar, justArm: pl.justVal, nothingArm: pl.nothingVal, continuation: Just { letName: pl.letName, rest: pl.rest } }
                _ -> Nothing
          _ -> Nothing
      emitFusedMapLookup info =
        let mapPrefix = if currentMod == "Data_Map_Internal" then "crate::" else "Purs_Data_Map_Internal::"
            tupleRust = if currentMod == "Data_Tuple" then "crate::Tuple" else "Purs_Data_Tuple::Tuple"
            mapTy = ADT "Map" [ "Data", "Map", "Internal", "Map" ] []
            ordTy = ADT "Ord" [ "Data", "Ord", "Ord" ] []
            tupleTy = ADT "Tuple" [ "Data", "Tuple", "Tuple" ] []
            mapRustRepr = codegenExprTypeWithValueEnums valueEnums currentMod false mapTy
            contVars = case info.continuation of
              Just c -> freeVariables c.rest
              Nothing -> Set.empty
            branchVars = Set.union contVars (Set.union (freeVariables info.justArm) (freeVariables info.nothingArm))
            aliveAfterLookup = Set.union alive branchVars
            branchAlive = Set.union alive contVars
            emitBoxed expectedTy argAlive e =
              let actualTy = inferTypeExpr currentMod aritiesMap globalClassFields bound e
                  isScalarExpected = expectedTy == Int || expectedTy == Number || expectedTy == Boolean || expectedTy == Char
                  useTyped = isScalarExpected && unwrapType actualTy == Any
                  effExpr = if useTyped then NeutralExpr (Typed expectedTy e) else e
                  raw = emitExpr renames valueEnums currentMod allZeroArity boxCtx (argLoopContext mbLoop) aritiesMap globalClassFields bound argAlive false effExpr
                  effActualTy = if useTyped then expectedTy else actualTy
              in boxUnbox renames valueEnums globalClassFields currentMod expectedTy effActualTy raw
            emitBorrowedMap argAlive e = case stripCodegenWrappers e of
              NeutralExpr (Local (Just (Ident n)) _) ->
                let nSan = sanitizeIdent n
                    localTy = fromMaybe Any (Map.lookup nSan bound)
                    localRepr = codegenExprTypeWithValueEnums valueEnums currentMod false localTy
                in if localRepr == mapRustRepr then
                     Tuple "" (nSan <> ".as_ref()")
                   else if localRepr == "crate::UnknownType" then
                     Tuple "" (nSan <> ".unwrap_class::<" <> mapPrefix <> "Map>()")
                   else
                     Tuple ("let __mk_m = " <> emitBoxed mapTy argAlive e <> "; ") "__mk_m.as_ref()"
              NeutralExpr (Accessor recBase (GetProp k))
                | Just bNm <- localVarName recBase
                , Just bTy <- Map.lookup bNm bound
                , codegenExprTypeWithValueEnums valueEnums currentMod false bTy == "crate::UnknownType"
                , Just rec <- closedRecordStruct renames reuseContext.knownRecordShapes bTy
                , Set.member k rec.fieldSet ->
                    let refE = if Set.member bNm reuseContext.borrowedRefValVars then bNm else "&(" <> bNm <> ")"
                    in Tuple ("let __mk_m_cow: std::borrow::Cow<'_, crate::UnknownType> = match " <> refE <> " { purust_core::Value::" <> rec.structName <> "(ref __rr) => std::borrow::Cow::Borrowed(__rr." <> recordFieldIdent renames k <> ".as_ref().unwrap()), __rb => std::borrow::Cow::Owned(__rb.get_" <> fieldBase renames k <> "()) }; ") ("__mk_m_cow.unwrap_class::<" <> mapPrefix <> "Map>()")
              _ -> Tuple ("let __mk_m = " <> emitBoxed mapTy argAlive e <> "; ") "__mk_m.as_ref()"
            emitBorrowedStr argAlive e =
              let actualTy = inferTypeExpr currentMod aritiesMap globalClassFields bound e
              in case stripCodegenWrappers e of
                NeutralExpr (Lit (LitString s)) -> Tuple "" (rustStrLiteral s)
                NeutralExpr (Local (Just (Ident n)) _) ->
                  let nSan = sanitizeIdent n
                      localTy = fromMaybe Any (Map.lookup nSan bound)
                  in if Set.member nSan reuseContext.borrowedStrVars then Tuple "" nSan
                     else if unwrapType localTy == String then Tuple "" (nSan <> ".as_str()")
                     else if codegenExprTypeWithValueEnums valueEnums currentMod false localTy == "crate::UnknownType" then Tuple "" (nSan <> ".unwrap_string_ref()")
                     else Tuple ("let __mk_ks = " <> emitBoxed String argAlive e <> "; ") "__mk_ks.as_str()"
                NeutralExpr (Accessor base (GetCtorField (Qualified mbMod _) _ (ProperName _) (Ident ctorName) _ fieldIdx))
                  | Just bNm <- localVarName base
                  , Just tv <- Map.lookup bNm reuseContext.borrowedTupleVars
                  , modName <- case mbMod of
                      Just (ModuleName mn) -> String.replaceAll (Pattern ".") (Replacement "_") mn
                      Nothing -> currentMod
                  , modName == "Data_Tuple" && sanitizeIdent ctorName == "Tuple" && (fieldIdx == 0 || fieldIdx == 1) ->
                      Tuple "" ("(" <> (if fieldIdx == 0 then tv.kVar else tv.vVar) <> ").unwrap_string_ref()")
                NeutralExpr (Accessor base (GetCtorField (Qualified mbMod _) _ (ProperName tyNameStr) (Ident ctorName) _ fieldIdx))
                  | Just bNm <- localVarName base
                  , not (Map.member bNm reuseContext.unboxedVars)
                  , Just bTy <- Map.lookup bNm bound ->
                      let modName = case mbMod of
                            Just (ModuleName mn) -> String.replaceAll (Pattern ".") (Replacement "_") mn
                            Nothing -> currentMod
                          enumName = if modName == currentMod then "crate::" <> sanitizeIdent tyNameStr else "Purs_" <> modName <> "::" <> sanitizeIdent tyNameStr
                          cName = sanitizeIdent ctorName
                          ctorFqn = modName <> "_" <> cName
                          fieldTy = case Map.lookup ctorFqn aritiesMap of
                            Just cTy -> fromMaybe Any (Array.index (extractAllArgTypes cTy) fieldIdx)
                            Nothing -> Any
                          fieldRepr = codegenExprTypeWithValueEnums valueEnums currentMod false fieldTy
                          bRepr = codegenExprTypeWithValueEnums valueEnums currentMod false bTy
                          isRc = bRepr == ("std::rc::Rc<" <> enumName <> ">")
                          isBorrowed = Set.member bNm reuseContext.borrowedAdtVars
                          isBorrowedRc = Set.member bNm reuseContext.borrowedRcAdtVars
                          fExpr = if fieldRepr == "String" then "__f.as_str()"
                                  else if fieldRepr == "crate::UnknownType" || fieldRepr == "purust_core::Value" then "__f.unwrap_string_ref()"
                                  else ""
                      in if fExpr /= "" && (isRc || isBorrowed || isBorrowedRc) then
                           let matchArgs = String.joinWith ", " (map (\idx -> if idx == fieldIdx then "ref __f" else "_") (Array.range 0 fieldIdx)) <> ", .."
                               baseRef = if isBorrowed then bNm else "(" <> bNm <> ").as_ref()"
                           in Tuple "" ("{ match " <> baseRef <> " { " <> enumName <> "::" <> cName <> "(" <> matchArgs <> ") => " <> fExpr <> ", _ => unreachable!() } }")
                         else if unwrapType actualTy == String then
                           Tuple ("let __mk_ks = " <> emitBoxed String argAlive e <> "; ") "__mk_ks.as_str()"
                         else
                           Tuple ("let __mk_ks = " <> emitBoxed Any argAlive e <> "; ") "__mk_ks.unwrap_string_ref()"
                _ ->
                  if unwrapType actualTy == String then
                    Tuple ("let __mk_ks = " <> emitBoxed String argAlive e <> "; ") "__mk_ks.as_str()"
                  else
                    Tuple ("let __mk_ks = " <> emitBoxed Any argAlive e <> "; ") "__mk_ks.unwrap_string_ref()"
            afterKeyAlive = Set.union aliveAfterLookup (freeVariables info.mp)
            kc = case info.keyKind of
              Just OrdInt ->
                let kCode = emitBoxed Int afterKeyAlive info.key
                in { bind: "let __mk_k: i64 = " <> kCode <> "; ", cmpExpr: "|__k: &i64, __mk: &crate::UnknownType| __k.cmp(&__mk.unwrap_int())", keyRef: "&__mk_k" }
              Just OrdString ->
                let Tuple kBind kRef = emitBorrowedStr afterKeyAlive info.key
                in { bind: kBind, cmpExpr: "|__k: &str, __mk: &crate::UnknownType| __k.cmp(__mk.unwrap_string_ref())", keyRef: kRef }
              Just OrdNumber ->
                let kCode = emitBoxed Number afterKeyAlive info.key
                in { bind: "let __mk_k: f64 = " <> kCode <> "; ", cmpExpr: "|__k: &f64, __mk: &crate::UnknownType| { let __y = __mk.unwrap_number(); if *__k < __y { std::cmp::Ordering::Less } else if *__k == __y { std::cmp::Ordering::Equal } else { std::cmp::Ordering::Greater } }", keyRef: "&__mk_k" }
              Just OrdTupleIntStr ->
                let cmpS = "|__k: &" <> tupleRust <> ", __mk: &crate::UnknownType| { let " <> tupleRust <> "::Tuple(ref __a0, ref __a1) = *__k; let " <> tupleRust <> "::Tuple(ref __b0, ref __b1) = *__mk.unwrap_class::<" <> tupleRust <> ">(); __a0.unwrap_int().cmp(&__b0.unwrap_int()).then_with(|| __a1.unwrap_string_ref().cmp(__b1.unwrap_string_ref())) }"
                in case localVarName info.key of
                  Just nm | Set.member nm reuseContext.borrowedAdtVars ->
                    { bind: "", cmpExpr: cmpS, keyRef: nm }
                  _ ->
                    let kCode = emitBoxed tupleTy afterKeyAlive info.key
                    in { bind: "let __mk_kt = " <> kCode <> "; ", cmpExpr: cmpS, keyRef: "__mk_kt.as_ref()" }
              Just (OrdTuple ka kb) ->
                case extractTupleCtorArgs currentMod info.key of
                  Just (Tuple e0 e1) ->
                    let part0 = emitStackTupleKeyPart tupleRust emitBoxed ka "__mk_k0" "__k.0" "__b0" (Set.union afterKeyAlive (freeVariables e1)) e0
                        part1 = emitStackTupleKeyPart tupleRust emitBoxed kb "__mk_k1" "__k.1" "__b1" afterKeyAlive e1
                        cmpS = "|__k: &(" <> part0.tyStr <> ", " <> part1.tyStr <> "), __mk: &crate::UnknownType| { let " <> tupleRust <> "::Tuple(ref __b0, ref __b1) = *__mk.unwrap_class::<" <> tupleRust <> ">(); (" <> part0.cmpExpr <> ").then_with(|| " <> part1.cmpExpr <> ") }"
                    in { bind: part0.bind <> part1.bind <> "let __mk_kt = (__mk_k0, __mk_k1); ", cmpExpr: cmpS, keyRef: "&__mk_kt" }
                  Nothing ->
                    case ka, kb, localVarName info.key >>= \nm -> map (Tuple nm) (Map.lookup nm reuseContext.unboxedVars) of
                      OrdInt, OrdInt, Just (Tuple nm (UnboxedTuple Int Int)) ->
                        let cmpS = "|__k: &(i64, i64), __mk: &crate::UnknownType| { let " <> tupleRust <> "::Tuple(ref __b0, ref __b1) = *__mk.unwrap_class::<" <> tupleRust <> ">(); __k.0.cmp(&__b0.unwrap_int()).then_with(|| __k.1.cmp(&__b1.unwrap_int())) }"
                        in { bind: "", cmpExpr: cmpS, keyRef: "&" <> nm }
                      _, _, _ ->
                        let cmpS = "|__k: &" <> tupleRust <> ", __mk: &crate::UnknownType| " <> keyOrdTupleRefCmpBody tupleRust ka kb "__k" "__mk"
                        in case localVarName info.key of
                          Just nm | Set.member nm reuseContext.borrowedAdtVars ->
                            { bind: "", cmpExpr: cmpS, keyRef: nm }
                          _ ->
                            let kCode = emitBoxed tupleTy afterKeyAlive info.key
                            in { bind: "let __mk_kt = " <> kCode <> "; ", cmpExpr: cmpS, keyRef: "__mk_kt.as_ref()" }
              Nothing ->
                let ordCode = emitBoxed ordTy (Set.union afterKeyAlive (freeVariables info.key)) info.ord
                    kCode = emitBoxed Any afterKeyAlive info.key
                in { bind: "let __mk_ord = " <> ordCode <> "; let __mk_cmp = " <> mapPrefix <> "__purust_map_ord_cmp(&__mk_ord); let __mk_k = " <> kCode <> "; ", cmpExpr: "__mk_cmp", keyRef: "&__mk_k" }
            linearLookupVar = case info.keyKind, localVarName info.mp >>= \nm -> Map.lookup nm reuseContext.linearLoopMaps of
              Just OrdInt, Just lm | lm.kind == LinearIntMap || lm.kind == LinearIntFlagMap || lm.kind == LinearRoDenseIntMap ->
                Just { varName: lm.varName, isFlagMap: lm.kind == LinearIntFlagMap }
              _, _ -> Nothing
            lookupExprCode = case linearLookupVar of
              Just lv | not lv.isFlagMap ->
                "let __purust_mlookup_opt = " <> lv.varName <> ".get(&__mk_k).cloned();\n"
              _ -> case info.keyKind, localVarName info.mp >>= \nm -> Map.lookup nm reuseContext.linearLoopMaps of
                Just OrdString, Just lm | lm.kind == LinearStringMap || lm.kind == LinearRoStrHashMap ->
                  "let __purust_mlookup_opt = " <> lm.varName <> ".get(" <> kc.keyRef <> ").cloned();\n"
                Just OrdTupleIntStr, Just lm | lm.kind == LinearTupleIntStrMap ->
                  "let " <> tupleRust <> "::Tuple(ref __lk0, ref __lk1) = *" <> kc.keyRef <> "; let __purust_mlookup_opt = " <> lm.varName <> ".get(&(__lk0.unwrap_int(), " <> mapPrefix <> "__PurustFlatStrKey::from_str(__lk1.unwrap_string_ref()))).map(|__e| __e.1.clone());\n"
                Just OrdTupleIntStr, Just lm | lm.kind == LinearTupleIntStrMapFlat ->
                  "let " <> tupleRust <> "::Tuple(ref __lk0, ref __lk1) = *" <> kc.keyRef <> "; let __purust_mlookup_opt = " <> lm.varName <> ".get(&(__lk0.unwrap_int(), " <> mapPrefix <> "__PurustFlatStrKey::from_str(__lk1.unwrap_string_ref()))).cloned();\n"
                Just OrdTupleIntStr, Just lm | lm.kind == LinearTupleIntStrMapBorrowedInt ->
                  "let " <> tupleRust <> "::Tuple(ref __lk0, ref __lk1) = *" <> kc.keyRef <> "; let __purust_mlookup_opt = " <> lm.varName <> ".get(&(__lk0.unwrap_int(), __lk1.unwrap_string_ref())).copied();\n"
                _, _ -> case info.keyKind, localVarName info.mp >>= \nm -> map (Tuple nm) (Map.lookup nm reuseContext.flatMapVars) of
                  Just OrdInt, Just (Tuple fmNm FlatIntHashMap) ->
                    "let __purust_mlookup_opt = " <> fmNm <> ".get(&__mk_k).cloned();\n"
                  Just OrdString, Just (Tuple fmNm FlatStrHashMap) ->
                    "let __purust_mlookup_opt = " <> fmNm <> ".get(" <> kc.keyRef <> ").cloned();\n"
                  Just OrdString, Just (Tuple fmNm FlatStrBorrowedHashMap) ->
                    "let __purust_mlookup_opt = " <> fmNm <> ".get(" <> kc.keyRef <> ").cloned();\n"
                  Just OrdString, Just (Tuple fmNm FlatStrIntBorrowedHashMap) ->
                    "let __purust_mlookup_opt = " <> fmNm <> ".get(" <> kc.keyRef <> ").copied();\n"
                  Just OrdTupleIntStr, Just (Tuple fmNm FlatTupleHashMap) ->
                    "let " <> tupleRust <> "::Tuple(ref __lk0, ref __lk1) = *" <> kc.keyRef <> "; let __purust_mlookup_opt = " <> fmNm <> ".get(&(__lk0.unwrap_int(), " <> mapPrefix <> "__PurustFlatStrKey::from_str(__lk1.unwrap_string_ref()))).cloned();\n"
                  Just OrdTupleIntStr, Just (Tuple fmNm FlatTupleBorrowedIntHashMap) ->
                    "let " <> tupleRust <> "::Tuple(ref __lk0, ref __lk1) = *" <> kc.keyRef <> "; let __purust_mlookup_opt = " <> fmNm <> ".get(&(__lk0.unwrap_int(), __lk1.unwrap_string_ref())).copied();\n"
                  _, Just (Tuple fmNm FlatSortedMap) ->
                    "let __purust_mlookup_opt = " <> mapPrefix <> "__purust_mapvec_lookup_ref_by(" <> kc.cmpExpr <> ", " <> kc.keyRef <> ", " <> fmNm <> ".as_slice()).cloned();\n"
                  _, _ ->
                    let Tuple mBind mRef = emitBorrowedMap aliveAfterLookup info.mp
                    in mBind <> "let __purust_mlookup_opt = " <> mapPrefix <> "__purust_map_lookup_ref_by(" <> kc.cmpExpr <> ", " <> kc.keyRef <> ", " <> mRef <> ").cloned();\n"
            lookupValIsInt =
              case info.keyKind, localVarName info.mp >>= \nm -> Map.lookup nm reuseContext.linearLoopMaps of
                Just OrdTupleIntStr, Just lm | lm.kind == LinearTupleIntStrMapBorrowedInt -> true
                _, _ -> case info.keyKind, localVarName info.mp >>= \nm -> Map.lookup nm reuseContext.flatMapVars of
                  Just OrdString, Just FlatStrIntBorrowedHashMap -> true
                  Just OrdTupleIntStr, Just FlatTupleBorrowedIntHashMap -> true
                  _, _ -> false
            stripForAll (ForAll _ inner) = stripForAll inner
            stripForAll t = t
            extractMaybePayloadTy ty = case stripForAll ty of
              ADT "Maybe" _ [ el ] -> Just el
              CoreFn.TypeApp f [ el ] -> case unwrapType f of
                ADT "Maybe" _ _ -> Just el
                _ -> Nothing
              _ -> Nothing
            extractMapValPayloadTy ty = case stripForAll ty of
              ADT "Map" _ [ _, el ] -> Just el
              CoreFn.TypeApp f [ _, el ] -> case unwrapType f of
                ADT "Map" _ _ -> Just el
                _ -> Nothing
              CoreFn.TypeApp f [ el ] -> case stripForAll f of
                CoreFn.TypeApp g _ -> case unwrapType g of
                  ADT "Map" _ _ -> Just el
                  _ -> Nothing
                ADT "Map" _ _ -> Just el
                _ -> Nothing
              _ -> Nothing
            extractLookupValTypeApp e = case e of
              NeutralExpr (Typed _ inner) -> extractLookupValTypeApp inner
              NeutralExpr (Syn.TypeApp inner _) -> extractLookupValTypeApp inner
              NeutralExpr (App fn _) -> peelTypeApps fn
              NeutralExpr (UncurriedApp fn _) -> peelTypeApps fn
              _ -> Nothing
              where
              peelTypeApps x = case collect [] x of
                [ _, vTy ] -> Just vTy
                _ -> Nothing
              collect acc (NeutralExpr (Typed _ inner)) = collect acc inner
              collect acc (NeutralExpr (Syn.TypeApp inner tyArg)) = collect (Array.cons tyArg acc) inner
              collect acc _ = acc
            extractRecordPropTy mp = case stripCodegenWrappers mp of
              NeutralExpr (Accessor b (GetProp f)) -> case unwrapType (inferTypeExpr currentMod aritiesMap globalClassFields bound b) of
                Record (Row fs _) -> map (\(Tuple _ t) -> t) (Array.find (\(Tuple k _) -> k == f) fs)
                _ -> Nothing
              _ -> Nothing
            lookupPayloadTy = case extractMaybePayloadTy (inferTypeExpr currentMod aritiesMap globalClassFields bound val) of
              Just t | unwrapType t /= Any -> Just t
              _ -> case extractLookupValTypeApp val of
                Just t | unwrapType t /= Any -> Just t
                _ -> case extractMapValPayloadTy (inferTypeExpr currentMod aritiesMap globalClassFields bound info.mp) of
                  Just t | unwrapType t /= Any -> Just t
                  _ -> case extractRecordPropTy info.mp >>= extractMapValPayloadTy of
                    Just t | unwrapType t /= Any -> Just t
                    _ -> Nothing
            lookupClosedRecTy = lookupPayloadTy >>= \t ->
              if isJust (closedRecordStruct renames reuseContext.knownRecordShapes t) then Just t else Nothing
            justBound = Map.insert info.fieldVar (if lookupValIsInt then Int else fromMaybe Any lookupClosedRecTy) bound
            justReuse = case lookupPayloadTy of
              Just pTy | not lookupValIsInt && isNothing lookupClosedRecTy ->
                reuseContext { knownValPayloadTys = Map.insert info.fieldVar pTy reuseContext.knownValPayloadTys }
              _ -> reuseContext
            isSimpleValTy t = case unwrapType t of
              Int -> true
              Number -> true
              Boolean -> true
              Char -> true
              String -> true
              _ -> false
            bodyTy = case info.continuation of
              Nothing -> inferTypeExpr currentMod aritiesMap globalClassFields newBound body
              Just _ ->
                let jTy = inferTypeExpr currentMod aritiesMap globalClassFields justBound info.justArm
                    nTy = inferTypeExpr currentMod aritiesMap globalClassFields bound info.nothingArm
                in if codegenExprTypeWithValueEnums valueEnums currentMod true jTy == codegenExprTypeWithValueEnums valueEnums currentMod true nTy then jTy
                   else if unwrapType jTy == Any && isSimpleValTy nTy then nTy
                   else if unwrapType nTy == Any && isSimpleValTy jTy then jTy
                   else Any
            armMbLoop = case info.continuation of
              Just _ -> argLoopContext newMbLoop
              Nothing -> newMbLoop
            armInEff = case info.continuation of
              Just _ -> false
              Nothing -> inEffectBlock
            genArmWith armReuse armBound armExpr =
              if continuesLoop currentMod armMbLoop armExpr || alwaysDiverges armExpr || (isNothing info.continuation && isJust armReuse.targetUnboxedRet) then
                emitExpr renames valueEnums currentMod allZeroArity armReuse armMbLoop aritiesMap globalClassFields armBound branchAlive armInEff armExpr
              else if armInEff then
                if executesInEffectBlockWith armReuse currentMod armExpr then
                  emitExpr renames valueEnums currentMod allZeroArity armReuse armMbLoop aritiesMap globalClassFields armBound branchAlive true armExpr
                else
                  let raw = emitExpr renames valueEnums currentMod allZeroArity armReuse armMbLoop aritiesMap globalClassFields armBound branchAlive false armExpr
                      boxed = boxUnbox renames valueEnums globalClassFields currentMod Any (inferTypeExpr currentMod aritiesMap globalClassFields armBound armExpr) raw
                  in evalEffectCode boxed
              else
                let raw = emitExpr renames valueEnums currentMod allZeroArity (if isJust info.continuation then boxCtx else armReuse) armMbLoop aritiesMap globalClassFields armBound branchAlive false armExpr
                in boxUnbox renames valueEnums globalClassFields currentMod bodyTy (inferTypeExpr currentMod aritiesMap globalClassFields armBound armExpr) raw
            genArm = genArmWith reuseContext
            borrowedGuardPlan = do
              guard (isNothing info.continuation)
              lv <- linearLookupVar
              case stripCodegenWrappers info.justArm of
                NeutralExpr (Branch bs elseArm) | [ Pair guardCond thenArm ] <- NonEmptyArray.toArray bs ->
                  let isBorrowedOnly vName = go
                        where
                        go e@(NeutralExpr syn') = case syn' of
                          Typed _ inner -> go inner
                          Syn.TypeApp inner _ -> go inner
                          PrimOp (Op1 (OpIsTag _) a) | localVarName a == Just vName -> true
                          Accessor a (GetCtorField _ _ _ _ _ _) | localVarName a == Just vName -> true
                          Accessor a (GetProp _) | localVarName a == Just vName -> true
                          Local mbId' lvl' ->
                            let nm' = case mbId' of
                                  Just (Ident s) -> sanitizeIdent s
                                  Nothing -> "lvl_" <> show (unwrap lvl')
                            in nm' /= vName
                          Abs _ _ -> not (exprMentionsVar vName e)
                          UncurriedAbs _ _ -> not (exprMentionsVar vName e)
                          UncurriedEffectAbs _ _ -> not (exprMentionsVar vName e)
                          LetRec _ _ _ -> not (exprMentionsVar vName e)
                          _ -> Array.all go (exprChildren e)
                      mpFree = freeVariables info.mp
                  in if not (Set.member info.fieldVar (freeVariables elseArm))
                        && Set.isEmpty (Set.intersection mpFree (freeVariables guardCond))
                        && isBorrowedOnly info.fieldVar guardCond
                     then Just { lv, guardCond, thenArm, elseArm }
                     else Nothing
                _ -> Nothing
            nothingCode = genArm bound info.nothingArm
            -- Single-traversal in-place Map update fusion:
            --   Pattern A: `case Map.lookup k m of { Just v -> Map.insert k v' m; Nothing -> m | Map.insert k v0 m }`
            --   Pattern B: `case Map.lookup k base.f of { Just v -> <lets+guard> base { f = Map.insert k v' base.f, ... }; Nothing -> base }`
            --   Pattern B2: `let x = fromMaybe d (Map.lookup k base.f) in if c then base { other... } else base { f = Map.insert k v' base.f, ... }`
            fusedInPlaceMapUpdate =
              let hasMapAdt' = Map.member "Data_Map_Internal_Node" aritiesMap
                    && Map.member "Data_Tuple_Tuple" aritiesMap
                    && Map.member "Data_Maybe_Just" aritiesMap
                    && Map.member "Data_Ord_ordInt" aritiesMap
                  matchInsExpr e = case stripCodegenWrappers e of
                    NeutralExpr (App f as) -> case MapIntrinsics.matchMapIntrinsicCall currentMod reuseContext.localOrdKinds hasMapAdt' true f (NonEmptyArray.toArray as) of
                      Just (MapInsert r) -> Just r
                      _ -> Nothing
                    NeutralExpr (UncurriedApp f as) -> case MapIntrinsics.matchMapIntrinsicCall currentMod reuseContext.localOrdKinds hasMapAdt' true f as of
                      Just (MapInsert r) -> Just r
                      _ -> Nothing
                    _ -> Nothing
                  canBorrowKey = case info.keyKind of
                    Just OrdInt -> true
                    Just OrdString -> true
                    Just OrdNumber -> true
                    Just OrdTupleIntStr -> true
                    Just (OrdTuple _ _) -> true
                    Nothing -> false
                  emitKeySetup argAlive = case info.keyKind of
                    Just OrdInt ->
                      let kCode = emitBoxed Int argAlive info.key
                      in { bind: "let __mk_k: i64 = " <> kCode <> "; ", cmpExpr: "|__k: &i64, __mk: &crate::UnknownType| __k.cmp(&__mk.unwrap_int())", keyRef: "&__mk_k", mkKey: "&|| crate::mk_int(__mk_k)", keepExisting: "true" }
                    Just OrdString ->
                      let Tuple kBind kRef = emitBorrowedStr argAlive info.key
                      in { bind: kBind <> "let __mk_k: &str = " <> kRef <> "; ", cmpExpr: "|__k: &str, __mk: &crate::UnknownType| __k.cmp(__mk.unwrap_string_ref())", keyRef: "__mk_k", mkKey: "&|| purust_core::Value::String(__mk_k.to_owned())", keepExisting: "true" }
                    Just OrdNumber ->
                      let kCode = emitBoxed Number argAlive info.key
                      in { bind: "let __mk_k: f64 = " <> kCode <> "; ", cmpExpr: "|__k: &f64, __mk: &crate::UnknownType| { let __y = __mk.unwrap_number(); if *__k < __y { std::cmp::Ordering::Less } else if *__k == __y { std::cmp::Ordering::Equal } else { std::cmp::Ordering::Greater } }", keyRef: "&__mk_k", mkKey: "&|| purust_core::Value::Number(__mk_k)", keepExisting: "true" }
                    Just OrdTupleIntStr ->
                      let cmpS = "|__k: &" <> tupleRust <> ", __mk: &crate::UnknownType| { let " <> tupleRust <> "::Tuple(ref __a0, ref __a1) = *__k; let " <> tupleRust <> "::Tuple(ref __b0, ref __b1) = *__mk.unwrap_class::<" <> tupleRust <> ">(); __a0.unwrap_int().cmp(&__b0.unwrap_int()).then_with(|| __a1.unwrap_string_ref().cmp(__b1.unwrap_string_ref())) }"
                          kCode = emitBoxed tupleTy argAlive info.key
                      in { bind: "let __mk_kt = " <> kCode <> "; ", cmpExpr: cmpS, keyRef: "__mk_kt.as_ref()", mkKey: "&|| purust_core::Value::ClassShared(__mk_kt.clone())", keepExisting: "true" }
                    Just (OrdTuple ka kb) ->
                      case ka, kb, localVarName info.key >>= \nm -> map (Tuple nm) (Map.lookup nm reuseContext.unboxedVars) of
                        OrdInt, OrdInt, Just (Tuple nm (UnboxedTuple Int Int)) ->
                          let cmpS = "|__k: &(i64, i64), __mk: &crate::UnknownType| { let " <> tupleRust <> "::Tuple(ref __b0, ref __b1) = *__mk.unwrap_class::<" <> tupleRust <> ">(); __k.0.cmp(&__b0.unwrap_int()).then_with(|| __k.1.cmp(&__b1.unwrap_int())) }"
                              mkKey = "&|| purust_core::Value::ClassShared(std::rc::Rc::new(" <> tupleRust <> "::Tuple(crate::mk_int(__mk_kt.0), crate::mk_int(__mk_kt.1))))"
                          in { bind: "let __mk_kt: (i64, i64) = " <> nm <> "; ", cmpExpr: cmpS, keyRef: "&__mk_kt", mkKey, keepExisting: "true" }
                        _, _, _ -> case ka, kb, extractTupleCtorArgs currentMod info.key of
                          OrdInt, OrdInt, Just (Tuple e0 e1) ->
                            let k0Code = emitBoxed Int (Set.union argAlive (freeVariables e1)) e0
                                k1Code = emitBoxed Int argAlive e1
                                cmpS = "|__k: &(i64, i64), __mk: &crate::UnknownType| { let " <> tupleRust <> "::Tuple(ref __b0, ref __b1) = *__mk.unwrap_class::<" <> tupleRust <> ">(); __k.0.cmp(&__b0.unwrap_int()).then_with(|| __k.1.cmp(&__b1.unwrap_int())) }"
                                mkKey = "&|| purust_core::Value::ClassShared(std::rc::Rc::new(" <> tupleRust <> "::Tuple(crate::mk_int(__mk_kt.0), crate::mk_int(__mk_kt.1))))"
                            in { bind: "let __mk_kt: (i64, i64) = (" <> k0Code <> ", " <> k1Code <> "); ", cmpExpr: cmpS, keyRef: "&__mk_kt", mkKey, keepExisting: "true" }
                          _, _, _ ->
                            let cmpS = "|__k: &" <> tupleRust <> ", __mk: &crate::UnknownType| " <> keyOrdTupleRefCmpBody tupleRust ka kb "__k" "__mk"
                                kCode = emitBoxed tupleTy argAlive info.key
                            in { bind: "let __mk_kt = " <> kCode <> "; ", cmpExpr: cmpS, keyRef: "__mk_kt.as_ref()", mkKey: "&|| purust_core::Value::ClassShared(__mk_kt.clone())", keepExisting: "true" }
                    Nothing ->
                      let kCode = emitBoxed Any argAlive info.key
                      in { bind: "let __mk_k = " <> kCode <> "; ", cmpExpr: "", keyRef: "&__mk_k", mkKey: "&|| __mk_k.clone()", keepExisting: "false" }
                  peelLets acc e = case stripCodegenWrappers e of
                    NeutralExpr (Let lMbId lLvl lVal lBody) ->
                      let lNm = case lMbId of
                            Just (Ident s) -> sanitizeIdent s
                            Nothing -> "lvl_" <> show (unwrap lLvl)
                      in peelLets (Array.snoc acc { nm: lNm, val: lVal }) lBody
                    _ -> Tuple acc e
                  -- Pattern A: direct `case Map.lookup k m of { Just v -> Map.insert k v' m; Nothing -> m | Map.insert k v0 m }`
                  patternA = do
                    guard (isNothing info.continuation && isNothing linearLookupVar && canBorrowKey && not inEffectBlock && isNothing reuseContext.targetUnboxedRet && isNothing reuseContext.targetUnboxedEffScalar)
                    mpNm <- localVarName info.mp
                    guard (not (Map.member mpNm reuseContext.flatMapVars) && not (Map.member mpNm reuseContext.linearLoopMaps))
                    jIns <- matchInsExpr info.justArm
                    guard (jIns.keyKind == info.keyKind && eqPureKeyExpr jIns.key info.key && localVarName jIns.map == Just mpNm && not (Set.member mpNm (freeVariables jIns.val)))
                    nValMb <- if localVarName info.nothingArm == Just mpNm then Just Nothing
                      else do
                        nIns <- matchInsExpr info.nothingArm
                        guard (nIns.keyKind == info.keyKind && eqPureKeyExpr nIns.key info.key && localVarName nIns.map == Just mpNm && not (Set.member mpNm (freeVariables nIns.val)))
                        pure (Just nIns.val)
                    let usedInClosure = Set.union (Set.delete info.fieldVar (freeVariables jIns.val)) (fromMaybe Set.empty (map freeVariables nValMb))
                        aliveForKey = Set.unions [ alive, usedInClosure, Set.singleton mpNm ]
                        ks = emitKeySetup aliveForKey
                        jAlive = Set.delete info.fieldVar (Set.union alive usedInClosure)
                        jRaw = emitExpr renames valueEnums currentMod allZeroArity boxCtx Nothing aritiesMap globalClassFields justBound jAlive false jIns.val
                        jCode = boxUnbox renames valueEnums globalClassFields currentMod Any (inferTypeExpr currentMod aritiesMap globalClassFields justBound jIns.val) jRaw
                        nCode = case nValMb of
                          Nothing -> "(std::option::Option::None, ())"
                          Just nv ->
                            let nAlive = Set.union alive usedInClosure
                                nRaw = emitExpr renames valueEnums currentMod allZeroArity boxCtx Nothing aritiesMap globalClassFields bound nAlive false nv
                                nBox = boxUnbox renames valueEnums globalClassFields currentMod Any (inferTypeExpr currentMod aritiesMap globalClassFields bound nv) nRaw
                            in "(std::option::Option::Some(" <> nBox <> "), ())"
                        mCode = emitBoxed mapTy (Set.union alive usedInClosure) info.mp
                        resRaw = "{ " <> ks.bind <> "let __mk_cmp = " <> ks.cmpExpr <> "; " <> mapPrefix <> "__purust_map_alter_in_place_key_by(&__mk_cmp, " <> ks.keyRef <> ", " <> ks.mkKey <> ", " <> ks.keepExisting <> ", |__purust_hit| match __purust_hit { std::option::Option::Some(mut " <> info.fieldVar <> ") => (std::option::Option::Some(" <> jCode <> "), ()), std::option::Option::None => " <> nCode <> " }, " <> mCode <> ").0 }"
                    pure (boxUnbox renames valueEnums globalClassFields currentMod bodyTy mapTy resRaw)
                  -- Pattern B: record-field `case Map.lookup k base.f of { Just v -> <lets+guard> base { f = Map.insert k v' base.f, ... }; Nothing -> base }`
                  patternB = do
                    guard (isNothing info.continuation && isNothing linearLookupVar && canBorrowKey && not inEffectBlock && isNothing reuseContext.targetUnboxedRet && isNothing reuseContext.targetUnboxedEffScalar)
                    Tuple baseNm mapField <- case stripCodegenWrappers info.mp of
                      NeutralExpr (Accessor b (GetProp f)) -> map (\bn -> Tuple bn f) (localVarName b)
                      _ -> Nothing
                    guard (localVarName info.nothingArm == Just baseNm)
                    baseTy <- Map.lookup baseNm bound
                    guard (codegenExprTypeWithValueEnums valueEnums currentMod false baseTy == "crate::UnknownType")
                    rec <- closedRecordStruct renames reuseContext.knownRecordShapes baseTy
                    guard (Set.member mapField rec.fieldSet)
                    let Tuple lets afterLets = peelLets [] info.justArm
                    guard (not (Array.any (\l -> l.nm == baseNm || l.nm == info.fieldVar) lets))
                    let Tuple mbGuard updExpr = case stripCodegenWrappers afterLets of
                          NeutralExpr (Branch bs elseA)
                            | [ Pair gCond thenA ] <- NonEmptyArray.toArray bs ->
                                if localVarName thenA == Just baseNm then Tuple (Just { cond: gCond, noopWhenTrue: true }) elseA
                                else if localVarName elseA == Just baseNm then Tuple (Just { cond: gCond, noopWhenTrue: false }) thenA
                                else Tuple Nothing afterLets
                          _ -> Tuple Nothing afterLets
                    props <- case stripCodegenWrappers updExpr of
                      NeutralExpr (Update uBase ps) | localVarName uBase == Just baseNm -> Just ps
                      _ -> Nothing
                    mapProp <- Array.find (\(Prop pk _) -> pk == mapField) props
                    let Prop _ mapInsExpr = mapProp
                    jIns <- matchInsExpr mapInsExpr
                    guard (jIns.keyKind == info.keyKind && eqPureKeyExpr jIns.key info.key && eqPureKeyExpr jIns.map info.mp && not (exprMentionsVar baseNm jIns.val))
                    let otherProps = Array.filter (\(Prop pk _) -> pk /= mapField) props
                    guard (Array.all (\(Prop pk _) -> Set.member pk rec.fieldSet) otherProps)
                    let okOther e = onlyReadsOtherRecordFields baseNm mapField e
                    guard (Array.all (\l -> okOther l.val) lets)
                    guard (fromMaybe true (map (\g -> okOther g.cond) mbGuard))
                    guard (Array.all (\(Prop _ pv) -> okOther pv) otherProps)
                    let closureFvs = Set.delete info.fieldVar (freeVariables info.justArm)
                        aliveForKey = Set.unions [ alive, closureFvs, Set.singleton baseNm ]
                        ks = emitKeySetup aliveForKey
                        baseMove = if Set.member baseNm alive then baseNm <> ".clone()" else baseNm
                        mapFldId = recordFieldIdent renames mapField
                        mapFldBase = fieldBase renames mapField
                        detachCode = "let mut _base = " <> baseMove <> "; let mut __purust_upd_map = if let purust_core::Value::" <> rec.structName <> "(ref mut __rr) = _base { let __rm = perceus_ptr::PerceusPtr::make_mut(__rr); std::mem::replace(&mut __rm." <> mapFldId <> ", std::option::Option::Some(purust_core::Value::Unit)).unwrap() } else { let __d0 = _base.get_" <> mapFldBase <> "(); _base.set_" <> mapFldBase <> "(purust_core::Value::Unit); __d0 }; "
                        -- Inside closure, `baseNm` is bound as `&_base` (borrowedRefValVars)
                        closReuse = boxCtx { borrowedRefValVars = Set.insert baseNm boxCtx.borrowedRefValVars }
                        letNames = Set.fromFoldable (map _.nm lets)
                        baseClosureAlive = Set.union (Set.delete baseNm (Set.delete info.fieldVar (Set.difference alive letNames))) (Set.delete baseNm (Set.delete info.fieldVar closureFvs))
                        emitLetStep st (Tuple idx l) =
                          let remLets = Array.drop (idx + 1) lets
                              remFvs = Array.foldl (\s rl -> Set.union s (freeVariables rl.val)) (Set.union (fromMaybe Set.empty (map (freeVariables <<< _.cond) mbGuard)) (freeVariables updExpr)) remLets
                              lAlive = Set.union baseClosureAlive remFvs
                              lRaw = emitExpr renames valueEnums currentMod allZeroArity closReuse Nothing aritiesMap globalClassFields st.b lAlive false l.val
                              lTy = inferTypeExpr currentMod aritiesMap globalClassFields st.b l.val
                          in { code: st.code <> "let mut " <> l.nm <> " = " <> lRaw <> "; ", b: Map.insert l.nm lTy st.b }
                        letsRes = Array.foldl emitLetStep { code: "", b: justBound } (Array.mapWithIndex Tuple lets)
                        -- Compute otherProps FIRST while `info.fieldVar` is still alive, then move `info.fieldVar` into `jIns.val`!
                        valFvs = freeVariables jIns.val
                        otherCodes = Array.mapWithIndex (\oi (Prop _ pv) ->
                          let remOther = Array.drop (oi + 1) otherProps
                              remFvs = Array.foldl (\s (Prop _ rv) -> Set.union s (freeVariables rv)) valFvs remOther
                              oAlive = Set.union baseClosureAlive remFvs
                              oRaw = emitExpr renames valueEnums currentMod allZeroArity closReuse Nothing aritiesMap globalClassFields letsRes.b oAlive false pv
                              oTy = inferTypeExpr currentMod aritiesMap globalClassFields letsRes.b pv
                          in boxUnbox renames valueEnums globalClassFields currentMod Any oTy oRaw
                        ) otherProps
                        jAlive = Set.delete info.fieldVar baseClosureAlive
                        jRaw = emitExpr renames valueEnums currentMod allZeroArity closReuse Nothing aritiesMap globalClassFields letsRes.b jAlive false jIns.val
                        jCode = boxUnbox renames valueEnums globalClassFields currentMod Any (inferTypeExpr currentMod aritiesMap globalClassFields letsRes.b jIns.val) jRaw
                        otherBinds = String.joinWith " " (Array.mapWithIndex (\oi oc -> "let __purust_ex_" <> show oi <> " = " <> oc <> ";") otherCodes)
                        extraTuple = if Array.null otherProps then "()" else "(" <> String.joinWith ", " (Array.mapWithIndex (\oi _ -> "__purust_ex_" <> show oi) otherProps) <> ",)"
                        doUpdateBody = "{ " <> otherBinds <> " let __purust_nv = " <> jCode <> "; (std::option::Option::Some(__purust_nv), std::option::Option::Some(" <> extraTuple <> ")) }"
                        someBody = case mbGuard of
                          Nothing -> "{ let " <> baseNm <> " = &_base; " <> letsRes.code <> doUpdateBody <> " }"
                          Just g ->
                            let gAlive = Set.unions [ baseClosureAlive, freeVariables updExpr, Set.singleton info.fieldVar ]
                                gRaw = emitExpr renames valueEnums currentMod allZeroArity closReuse Nothing aritiesMap globalClassFields letsRes.b gAlive false g.cond
                                gCode = boxUnbox renames valueEnums globalClassFields currentMod Boolean (inferTypeExpr currentMod aritiesMap globalClassFields letsRes.b g.cond) gRaw
                                noopRes = "(std::option::Option::Some(" <> info.fieldVar <> "), std::option::Option::None)"
                            in if g.noopWhenTrue
                               then "{ let " <> baseNm <> " = &_base; " <> letsRes.code <> "if " <> gCode <> " { " <> noopRes <> " } else " <> doUpdateBody <> " }"
                               else "{ let " <> baseNm <> " = &_base; " <> letsRes.code <> "if " <> gCode <> " " <> doUpdateBody <> " else { " <> noopRes <> " } }"
                        writeBackFast =
                          if Array.null otherProps then
                            "__rm." <> mapFldId <> " = std::option::Option::Some(purust_core::Value::ClassShared(__purust_new_map));"
                          else
                            let pat = "(" <> String.joinWith ", " (Array.mapWithIndex (\oi _ -> "__purust_ex_" <> show oi) otherProps) <> ",)"
                                assigns = String.joinWith " " (Array.mapWithIndex (\oi (Prop pk _) -> case lookupRecordFieldKind reuseContext.typedRecordLayouts rec.structName pk of
                                  Just fk -> "__rm." <> recordFieldIdent renames pk <> " = (__purust_ex_" <> show oi <> ")." <> fieldKindUnwrapMethod fk <> "();"
                                  Nothing -> "__rm." <> recordFieldIdent renames pk <> " = std::option::Option::Some(__purust_ex_" <> show oi <> ");") otherProps)
                            in "__rm." <> mapFldId <> " = std::option::Option::Some(purust_core::Value::ClassShared(__purust_new_map)); if let std::option::Option::Some(" <> pat <> ") = __purust_extra { " <> assigns <> " }"
                        writeBackSlow =
                          if Array.null otherProps then
                            "_base.set_" <> mapFldBase <> "(purust_core::Value::ClassShared(__purust_new_map));"
                          else
                            let pat = "(" <> String.joinWith ", " (Array.mapWithIndex (\oi _ -> "__purust_ex_" <> show oi) otherProps) <> ",)"
                                assigns = String.joinWith " " (Array.mapWithIndex (\oi (Prop pk _) -> "_base.set_" <> fieldBase renames pk <> "(__purust_ex_" <> show oi <> ");") otherProps)
                            in "_base.set_" <> mapFldBase <> "(purust_core::Value::ClassShared(__purust_new_map)); if let std::option::Option::Some(" <> pat <> ") = __purust_extra { " <> assigns <> " }"
                        resRaw = "{ " <> ks.bind <> detachCode <> "let __mk_cmp = " <> ks.cmpExpr <> "; let (__purust_new_map, __purust_extra) = " <> mapPrefix <> "__purust_map_alter_in_place_key_by(&__mk_cmp, " <> ks.keyRef <> ", " <> ks.mkKey <> ", " <> ks.keepExisting <> ", |__purust_hit| match __purust_hit { std::option::Option::Some(mut " <> info.fieldVar <> ") => " <> someBody <> ", std::option::Option::None => (std::option::Option::None, std::option::Option::None) }, (__purust_upd_map).into_class_shared::<" <> mapPrefix <> "Map>()); if let purust_core::Value::" <> rec.structName <> "(ref mut __rr) = _base { let __rm = perceus_ptr::PerceusPtr::make_mut(__rr); " <> writeBackFast <> " } else { " <> writeBackSlow <> " } _base }"
                    pure (boxUnbox renames valueEnums globalClassFields currentMod bodyTy baseTy resRaw)
                  -- Pattern B2: continuation `let x = fromMaybe d (Map.lookup k base.f) in if c then base { other... } else base { f = Map.insert k v' base.f, ... }`
                  patternB2 = do
                    c <- info.continuation
                    guard (isNothing linearLookupVar && canBorrowKey && not inEffectBlock && isNothing reuseContext.targetUnboxedRet && isNothing reuseContext.targetUnboxedEffScalar)
                    Tuple baseNm mapField <- case stripCodegenWrappers info.mp of
                      NeutralExpr (Accessor b (GetProp f)) -> map (\bn -> Tuple bn f) (localVarName b)
                      _ -> Nothing
                    guard (not (exprMentionsVar baseNm info.justArm) && not (exprMentionsVar baseNm info.nothingArm))
                    baseTy <- Map.lookup baseNm bound
                    guard (codegenExprTypeWithValueEnums valueEnums currentMod false baseTy == "crate::UnknownType")
                    rec <- closedRecordStruct renames reuseContext.knownRecordShapes baseTy
                    guard (Set.member mapField rec.fieldSet)
                    { gCond, rejArm, accArm } <- case stripCodegenWrappers c.rest of
                      NeutralExpr (Branch bs elseA) | [ Pair gc ta ] <- NonEmptyArray.toArray bs -> Just { gCond: gc, rejArm: ta, accArm: elseA }
                      _ -> Nothing
                    guard (not (exprMentionsVar baseNm gCond))
                    rejProps <- case stripCodegenWrappers rejArm of
                      NeutralExpr (Update uBase ps) | localVarName uBase == Just baseNm -> Just ps
                      _ -> Nothing
                    guard (Array.all (\(Prop pk pv) -> pk /= mapField && Set.member pk rec.fieldSet && onlyReadsOtherRecordFields baseNm mapField pv) rejProps)
                    accProps <- case stripCodegenWrappers accArm of
                      NeutralExpr (Update uBase ps) | localVarName uBase == Just baseNm -> Just ps
                      _ -> Nothing
                    mapProp <- Array.find (\(Prop pk _) -> pk == mapField) accProps
                    let Prop _ mapInsExpr = mapProp
                    aIns <- matchInsExpr mapInsExpr
                    guard (aIns.keyKind == info.keyKind && eqPureKeyExpr aIns.key info.key && eqPureKeyExpr aIns.map info.mp && not (exprMentionsVar baseNm aIns.val))
                    let accOtherProps = Array.filter (\(Prop pk _) -> pk /= mapField) accProps
                    guard (Array.all (\(Prop pk pv) -> Set.member pk rec.fieldSet && onlyReadsOtherRecordFields baseNm mapField pv) accOtherProps)
                    let closureFvs = Set.unions [ Set.delete info.fieldVar (freeVariables info.justArm), freeVariables info.nothingArm, Set.delete c.letName (freeVariables c.rest) ]
                        aliveForKey = Set.unions [ alive, closureFvs, Set.singleton baseNm ]
                        ks = emitKeySetup aliveForKey
                        baseMove = if Set.member baseNm alive then baseNm <> ".clone()" else baseNm
                        mapFldId = recordFieldIdent renames mapField
                        mapFldBase = fieldBase renames mapField
                        detachCode = "let mut _base = " <> baseMove <> "; let mut __purust_upd_map = if let purust_core::Value::" <> rec.structName <> "(ref mut __rr) = _base { let __rm = perceus_ptr::PerceusPtr::make_mut(__rr); std::mem::replace(&mut __rm." <> mapFldId <> ", std::option::Option::Some(purust_core::Value::Unit)).unwrap() } else { let __d0 = _base.get_" <> mapFldBase <> "(); _base.set_" <> mapFldBase <> "(purust_core::Value::Unit); __d0 }; "
                        closReuse = boxCtx { borrowedRefValVars = Set.insert baseNm boxCtx.borrowedRefValVars }
                        baseClosureAlive = Set.union (Set.delete baseNm (Set.delete c.letName alive)) (Set.delete baseNm closureFvs)
                        valAlive = Set.union baseClosureAlive (Set.delete c.letName (freeVariables c.rest))
                        -- When `justArm` only reads scalar (e.g. Int) from `info.fieldVar`, keep `__purust_hit_old` intact for the reject path!
                        jRaw = emitExpr renames valueEnums currentMod allZeroArity boxCtx Nothing aritiesMap globalClassFields justBound (Set.insert info.fieldVar valAlive) false info.justArm
                        jCode = boxUnbox renames valueEnums globalClassFields currentMod bodyTy (inferTypeExpr currentMod aritiesMap globalClassFields justBound info.justArm) jRaw
                        nRaw = emitExpr renames valueEnums currentMod allZeroArity boxCtx Nothing aritiesMap globalClassFields bound valAlive false info.nothingArm
                        nCode = boxUnbox renames valueEnums globalClassFields currentMod bodyTy (inferTypeExpr currentMod aritiesMap globalClassFields bound info.nothingArm) nRaw
                        contBound = Map.insert c.letName bodyTy bound
                        contTyStr = codegenExprTypeWithValueEnums valueEnums currentMod true bodyTy
                        gRaw = emitExpr renames valueEnums currentMod allZeroArity closReuse Nothing aritiesMap globalClassFields contBound (Set.union baseClosureAlive (Set.union (freeVariables rejArm) (freeVariables accArm))) false gCond
                        gCode = boxUnbox renames valueEnums globalClassFields currentMod Boolean (inferTypeExpr currentMod aritiesMap globalClassFields contBound gCond) gRaw
                        emitProps pList extraAlive = Array.mapWithIndex (\pi (Prop _ pv) ->
                          let remP = Array.drop (pi + 1) pList
                              remFvs = Array.foldl (\s (Prop _ rv) -> Set.union s (freeVariables rv)) extraAlive remP
                              pRaw = emitExpr renames valueEnums currentMod allZeroArity closReuse Nothing aritiesMap globalClassFields contBound (Set.union baseClosureAlive remFvs) false pv
                              pTy = inferTypeExpr currentMod aritiesMap globalClassFields contBound pv
                          in boxUnbox renames valueEnums globalClassFields currentMod Any pTy pRaw
                        ) pList
                        rejCodes = emitProps rejProps Set.empty
                        rejBinds = String.joinWith " " (Array.mapWithIndex (\pi pc -> "let __purust_rj_" <> show pi <> " = " <> pc <> ";") rejCodes)
                        rejTuple = if Array.null rejProps then "()" else "(" <> String.joinWith ", " (Array.mapWithIndex (\pi _ -> "__purust_rj_" <> show pi) rejProps) <> ",)"
                        accCodes = emitProps accOtherProps (freeVariables aIns.val)
                        accBinds = String.joinWith " " (Array.mapWithIndex (\pi pc -> "let __purust_ac_" <> show pi <> " = " <> pc <> ";") accCodes)
                        accTuple = if Array.null accOtherProps then "()" else "(" <> String.joinWith ", " (Array.mapWithIndex (\pi _ -> "__purust_ac_" <> show pi) accOtherProps) <> ",)"
                        nvRaw = emitExpr renames valueEnums currentMod allZeroArity closReuse Nothing aritiesMap globalClassFields contBound baseClosureAlive false aIns.val
                        nvCode = boxUnbox renames valueEnums globalClassFields currentMod Any (inferTypeExpr currentMod aritiesMap globalClassFields contBound aIns.val) nvRaw
                        rejPat = if Array.null rejProps then "()" else "(" <> String.joinWith ", " (Array.mapWithIndex (\pi _ -> "__purust_rj_" <> show pi) rejProps) <> ",)"
                        accPat = if Array.null accOtherProps then "()" else "(" <> String.joinWith ", " (Array.mapWithIndex (\pi _ -> "__purust_ac_" <> show pi) accOtherProps) <> ",)"
                        wbFastRej = String.joinWith " " (Array.mapWithIndex (\pi (Prop pk _) -> case lookupRecordFieldKind reuseContext.typedRecordLayouts rec.structName pk of
                          Just fk -> "__rm." <> recordFieldIdent renames pk <> " = (__purust_rj_" <> show pi <> ")." <> fieldKindUnwrapMethod fk <> "();"
                          Nothing -> "__rm." <> recordFieldIdent renames pk <> " = std::option::Option::Some(__purust_rj_" <> show pi <> ");") rejProps)
                        wbSlowRej = String.joinWith " " (Array.mapWithIndex (\pi (Prop pk _) -> "_base.set_" <> fieldBase renames pk <> "(__purust_rj_" <> show pi <> ");") rejProps)
                        wbFastAcc = String.joinWith " " (Array.mapWithIndex (\pi (Prop pk _) -> case lookupRecordFieldKind reuseContext.typedRecordLayouts rec.structName pk of
                          Just fk -> "__rm." <> recordFieldIdent renames pk <> " = (__purust_ac_" <> show pi <> ")." <> fieldKindUnwrapMethod fk <> "();"
                          Nothing -> "__rm." <> recordFieldIdent renames pk <> " = std::option::Option::Some(__purust_ac_" <> show pi <> ");") accOtherProps)
                        wbSlowAcc = String.joinWith " " (Array.mapWithIndex (\pi (Prop pk _) -> "_base.set_" <> fieldBase renames pk <> "(__purust_ac_" <> show pi <> ");") accOtherProps)
                        resRaw = "{ " <> ks.bind <> detachCode <> "let __mk_cmp = " <> ks.cmpExpr <> "; let (__purust_new_map, __purust_extra) = " <> mapPrefix <> "__purust_map_alter_in_place_key_by(&__mk_cmp, " <> ks.keyRef <> ", " <> ks.mkKey <> ", " <> ks.keepExisting <> ", |__purust_hit| { let " <> baseNm <> " = &_base; let (mut " <> c.letName <> ", __purust_hit_keep): (" <> contTyStr <> ", std::option::Option<crate::UnknownType>) = match __purust_hit { std::option::Option::Some(mut " <> info.fieldVar <> ") => { let __v_out = " <> jCode <> "; (__v_out, std::option::Option::Some(" <> info.fieldVar <> ")) }, std::option::Option::None => (" <> nCode <> ", std::option::Option::None) }; if " <> gCode <> " { " <> rejBinds <> " (__purust_hit_keep, std::result::Result::Err(" <> rejTuple <> ")) } else { drop(__purust_hit_keep); " <> accBinds <> " let __purust_nv = " <> nvCode <> "; (std::option::Option::Some(__purust_nv), std::result::Result::Ok(" <> accTuple <> ")) } }, (__purust_upd_map).into_class_shared::<" <> mapPrefix <> "Map>()); if let purust_core::Value::" <> rec.structName <> "(ref mut __rr) = _base { let __rm = perceus_ptr::PerceusPtr::make_mut(__rr); __rm." <> mapFldId <> " = std::option::Option::Some(purust_core::Value::ClassShared(__purust_new_map)); match __purust_extra { std::result::Result::Err(" <> rejPat <> ") => { " <> wbFastRej <> " }, std::result::Result::Ok(" <> accPat <> ") => { " <> wbFastAcc <> " } } } else { _base.set_" <> mapFldBase <> "(purust_core::Value::ClassShared(__purust_new_map)); match __purust_extra { std::result::Result::Err(" <> rejPat <> ") => { " <> wbSlowRej <> " }, std::result::Result::Ok(" <> accPat <> ") => { " <> wbSlowAcc <> " } } } _base }"
                        outerResTy = inferTypeExpr currentMod aritiesMap globalClassFields bound expr
                    pure (boxUnbox renames valueEnums globalClassFields currentMod outerResTy baseTy resRaw)
              in case patternA of
                Just c -> Just c
                Nothing -> case patternB of
                  Just c -> Just c
                  Nothing -> patternB2
        in case fusedInPlaceMapUpdate, borrowedGuardPlan of
             Just fusedCode, _ -> fusedCode
             Nothing, Just plan ->
               if plan.lv.isFlagMap then
                 let flagVar = "__fl_b_" <> info.fieldVar
                     sndVar = "__fl_s_" <> info.fieldVar
                     flagReuse = justReuse { borrowedFlagTupleVars = Map.insert info.fieldVar { flagVar, sndVar } justReuse.borrowedFlagTupleVars }
                     guardAlive = Set.insert info.fieldVar (Set.union alive (Set.union (freeVariables plan.thenArm) (freeVariables plan.elseArm)))
                     guardRaw = emitExpr renames valueEnums currentMod allZeroArity (flagReuse { targetUnboxedRet = Nothing, targetUnboxedEffScalar = Nothing, deadCellCandidates = Map.empty, targetArrayPush = Nothing }) (argLoopContext newMbLoop) aritiesMap globalClassFields justBound guardAlive false plan.guardCond
                     guardTy = inferTypeExpr currentMod aritiesMap globalClassFields justBound plan.guardCond
                     guardCode = boxUnbox renames valueEnums globalClassFields currentMod Boolean guardTy guardRaw
                     thenCode = genArmWith flagReuse justBound plan.thenArm
                     elseCode = genArm bound plan.elseArm
                 in "{\n    " <> kc.bind <>
                    "    if let std::option::Option::Some((" <> flagVar <> ", " <> sndVar <> ")) = " <> plan.lv.varName <> ".get(&__mk_k) {\n" <>
                    "        if " <> guardCode <> " {\n            " <> thenCode <> "\n        } else {\n            " <> elseCode <> "\n        }\n" <>
                    "    } else {\n        " <> nothingCode <> "\n    }\n}"
               else
               let guardAlive = Set.insert info.fieldVar (Set.union alive (Set.union (freeVariables plan.thenArm) (freeVariables plan.elseArm)))
                   guardRaw = emitExpr renames valueEnums currentMod allZeroArity (justReuse { targetUnboxedRet = Nothing, targetUnboxedEffScalar = Nothing, deadCellCandidates = Map.empty, targetArrayPush = Nothing }) (argLoopContext newMbLoop) aritiesMap globalClassFields justBound guardAlive false plan.guardCond
                   guardTy = inferTypeExpr currentMod aritiesMap globalClassFields justBound plan.guardCond
                   guardCode = boxUnbox renames valueEnums globalClassFields currentMod Boolean guardTy guardRaw
                   cloneNeeded = Set.member info.fieldVar (freeVariables plan.thenArm)
                   thenDowncastMb = do
                     guard cloneNeeded
                     pTy <- lookupPayloadTy
                     innerAdt <- sharedAdtUnboxInner valueEnums currentMod globalClassFields pTy
                     guard (String.contains (Pattern "::Tuple") innerAdt || String.contains (Pattern "crate::Tuple") innerAdt)
                     let countCtorReads e@(NeutralExpr syn') = case syn' of
                           Typed _ inn -> countCtorReads inn
                           Syn.TypeApp inn _ -> countCtorReads inn
                           Accessor b (GetCtorField _ _ _ _ _ _) | localVarName b == Just info.fieldVar -> Just 1
                           Local mbI lv ->
                             let nm' = case mbI of
                                   Just (Ident s) -> sanitizeIdent s
                                   Nothing -> "lvl_" <> show (unwrap lv)
                             in if nm' == info.fieldVar then Nothing else Just 0
                           Abs _ _ -> if exprMentionsVar info.fieldVar e then Nothing else Just 0
                           UncurriedAbs _ _ -> if exprMentionsVar info.fieldVar e then Nothing else Just 0
                           UncurriedEffectAbs _ _ -> if exprMentionsVar info.fieldVar e then Nothing else Just 0
                           LetRec _ _ _ -> if exprMentionsVar info.fieldVar e then Nothing else Just 0
                           _ -> Array.foldl (\acc ch -> (+) <$> acc <*> countCtorReads ch) (Just 0) (exprChildren e)
                     cnt <- countCtorReads plan.thenArm
                     guard (cnt >= 2)
                     let refVar = "__purust_adt_sw_" <> info.fieldVar
                     pure
                       { innerAdt
                       , refVar
                       , nextReuse: justReuse { downcastAdtVars = Map.insert info.fieldVar { refVar, innerAdt } justReuse.downcastAdtVars }
                       }
                   mpVarName = localVarName info.mp
                   borrowSkipClone = isJust thenDowncastMb && case armMbLoop, stripCodegenWrappers plan.thenArm of
                     Just lp, NeutralExpr (App tFn tArgs)
                       | lp.tco
                       , localVarName tFn == Just lp.name || directCallName currentMod tFn == Just lp.name
                       , NonEmptyArray.length tArgs == Array.length lp.params ->
                           Array.all (\(Tuple idx argE) ->
                             case Array.index lp.params idx of
                               Just pNm | Just (sanitizeIdent pNm) == mpVarName -> true
                               _ -> case mpVarName of
                                 Just mNm -> not (Set.member mNm (freeVariables argE))
                                 Nothing -> true
                           ) (Array.mapWithIndex Tuple (NonEmptyArray.toArray tArgs))
                     _, _ -> false
                   thenReuse = fromMaybe justReuse (map _.nextReuse thenDowncastMb)
                   thenDowncastStmt = case thenDowncastMb of
                     Nothing -> ""
                     Just d ->
                       let subj = if borrowSkipClone then "(" <> info.fieldVar <> ")" else "(&" <> info.fieldVar <> ")"
                       in "let " <> d.refVar <> ": &" <> d.innerAdt <> " = " <> subj <> ".unwrap_class::<" <> d.innerAdt <> ">();\n            "
                   thenCode = genArmWith thenReuse justBound plan.thenArm
                   elseCode = genArm bound plan.elseArm
                   cloneStmt = if cloneNeeded && not borrowSkipClone then "let mut " <> info.fieldVar <> " = (*" <> info.fieldVar <> ").clone();\n            " else ""
               in "{\n    " <> kc.bind <>
                  "    let __purust_mlookup_ref = " <> plan.lv.varName <> ".get(&__mk_k);\n" <>
                  "    if let std::option::Option::Some(" <> info.fieldVar <> ") = __purust_mlookup_ref {\n" <>
                  "        if " <> guardCode <> " {\n            " <> cloneStmt <> thenDowncastStmt <> thenCode <> "\n        } else {\n            " <> elseCode <> "\n        }\n" <>
                  "    } else {\n        " <> nothingCode <> "\n    }\n}"
             Nothing, Nothing ->
               case linearLookupVar, info.continuation of
                 Just lv, Nothing | lv.isFlagMap ->
                   let flagVar = "__fl_b_" <> info.fieldVar
                       sndVar = "__fl_s_" <> info.fieldVar
                       flagReuse = justReuse { borrowedFlagTupleVars = Map.insert info.fieldVar { flagVar, sndVar } justReuse.borrowedFlagTupleVars }
                       flagJustCode = genArmWith flagReuse justBound info.justArm
                   in "{\n    " <> kc.bind <>
                      "    if let std::option::Option::Some((" <> flagVar <> ", " <> sndVar <> ")) = " <> lv.varName <> ".get(&__mk_k) {\n" <>
                      "        " <> flagJustCode <> "\n    } else {\n        " <> nothingCode <> "\n    }\n}"
                 _, _ ->
                   let justCode = genArmWith justReuse justBound info.justArm
                       ifExpr = "if let std::option::Option::Some(mut " <> info.fieldVar <> ") = __purust_mlookup_opt {\n        " <> justCode <> "\n    } else {\n        " <> nothingCode <> "\n    }"
                   in case info.continuation of
                     Nothing ->
                       "{\n    let __purust_mlookup_opt = { " <> kc.bind <> lookupExprCode <> "    __purust_mlookup_opt };\n    " <> ifExpr <> "\n}"
                     Just c ->
                       let contBound = Map.insert c.letName bodyTy bound
                           contDead = if Set.member c.letName contVars then "" else "    drop(" <> c.letName <> ");\n"
                           contMbLoop = case newMbLoop of
                             Just l | l.name == c.letName -> Nothing
                             _ -> newMbLoop
                           contReuse = shadowReuseVars [ c.letName ] reuseContext
                           contTyStr = codegenExprTypeWithValueEnums valueEnums currentMod true bodyTy
                           contCode = emitExpr renames valueEnums currentMod allZeroArity contReuse contMbLoop aritiesMap globalClassFields contBound alive inEffectBlock c.rest
                       in "{\n    let __purust_mlookup_opt = { " <> kc.bind <> lookupExprCode <> "    __purust_mlookup_opt };\n    let mut " <> c.letName <> ": " <> contTyStr <> " = " <> ifExpr <> ";\n" <> contDead <> "    " <> contCode <> "\n}"
      fusedMapFindMinMax =
        let hasMapAdt = Map.member "Data_Map_Internal_Node" aritiesMap
              && Map.member "Data_Maybe_Just" aritiesMap
            fmmCall = case stripCodegenWrappers val of
              NeutralExpr (App lFn lArgs) ->
                MapIntrinsics.matchMapIntrinsicCall currentMod reuseContext.localOrdKinds hasMapAdt true lFn (NonEmptyArray.toArray lArgs)
              NeutralExpr (UncurriedApp lFn lArgs) ->
                MapIntrinsics.matchMapIntrinsicCall currentMod reuseContext.localOrdKinds hasMapAdt true lFn lArgs
              _ -> Nothing
            rewriteKeyVal fieldVar kVar vVar = go
              where
              identOf mbId' lvl' = case mbId' of
                Just (Ident n) -> sanitizeIdent n
                Nothing -> "lvl_" <> show (unwrap lvl')
              go e@(NeutralExpr syn') = case syn' of
                Typed ty inner -> case stripCodegenWrappers inner of
                  NeutralExpr (Accessor b (GetProp "key")) | localVarName b == Just fieldVar ->
                    Just (NeutralExpr (Typed ty (NeutralExpr (Local (Just (Ident kVar)) (Level (-1))))))
                  NeutralExpr (Accessor b (GetProp "value")) | localVarName b == Just fieldVar ->
                    Just (NeutralExpr (Typed ty (NeutralExpr (Local (Just (Ident vVar)) (Level (-1))))))
                  _ -> map (\i' -> NeutralExpr (Typed ty i')) (go inner)
                Syn.TypeApp inner t -> map (\i' -> NeutralExpr (Syn.TypeApp i' t)) (go inner)
                Accessor b (GetProp "key") | localVarName b == Just fieldVar ->
                  Just (NeutralExpr (Local (Just (Ident kVar)) (Level (-1))))
                Accessor b (GetProp "value") | localVarName b == Just fieldVar ->
                  Just (NeutralExpr (Local (Just (Ident vVar)) (Level (-1))))
                Accessor b acc -> map (\b' -> NeutralExpr (Accessor b' acc)) (go b)
                Local mbId' lvl' -> if identOf mbId' lvl' == fieldVar then Nothing else Just e
                Var _ -> Just e
                CtorDef _ _ _ _ -> Just e
                PrimUndefined -> Just e
                Fail _ -> Just e
                Lit (LitArray xs) -> map (\xs' -> NeutralExpr (Lit (LitArray xs'))) (traverse go xs)
                Lit (LitRecord ps) -> map (\ps' -> NeutralExpr (Lit (LitRecord ps'))) (traverse (\(Prop k v) -> map (Prop k) (go v)) ps)
                Lit _ -> Just e
                Update b ps -> (\b' ps' -> NeutralExpr (Update b' ps')) <$> go b <*> traverse (\(Prop k v) -> map (Prop k) (go v)) ps
                App fn as -> (\f' as' -> NeutralExpr (App f' as')) <$> go fn <*> traverse go as
                UncurriedApp fn as -> (\f' as' -> NeutralExpr (UncurriedApp f' as')) <$> go fn <*> traverse go as
                PrimOp (Op1 op1 a) -> map (\a' -> NeutralExpr (PrimOp (Op1 op1 a'))) (go a)
                PrimOp (Op2 op2 a b) -> (\a' b' -> NeutralExpr (PrimOp (Op2 op2 a' b'))) <$> go a <*> go b
                CtorSaturated q ct tn cn fs -> map (\fs' -> NeutralExpr (CtorSaturated q ct tn cn fs')) (traverse (\(Tuple k v) -> map (Tuple k) (go v)) fs)
                Branch pairs def -> (\ps' d' -> NeutralExpr (Branch ps' d')) <$> traverse (\(Pair c b) -> Pair <$> go c <*> go b) pairs <*> go def
                Let lId lLvl lVal lBody ->
                  if identOf lId lLvl == fieldVar then map (\v' -> NeutralExpr (Let lId lLvl v' lBody)) (go lVal)
                  else (\v' b' -> NeutralExpr (Let lId lLvl v' b')) <$> go lVal <*> go lBody
                _ -> if not (Set.member fieldVar (freeVariables e)) then Just e else Nothing
        in case fmmCall of
          Just (MapFindMin { map: mp }) -> do
            let fieldVar = "__purust_fmm_" <> name
                kVar = "__purust_fmm_k_" <> name
                vVar = "__purust_fmm_v_" <> name
            br <- extractFusedPeekBranch name fieldVar body
            rwJust <- rewriteKeyVal fieldVar kVar vVar br.justArm
            pure { isMax: false, mp, kVar, vVar, justArm: rwJust, nothingArm: br.nothingArm }
          Just (MapFindMax { map: mp }) -> do
            let fieldVar = "__purust_fmm_" <> name
                kVar = "__purust_fmm_k_" <> name
                vVar = "__purust_fmm_v_" <> name
            br <- extractFusedPeekBranch name fieldVar body
            rwJust <- rewriteKeyVal fieldVar kVar vVar br.justArm
            pure { isMax: true, mp, kVar, vVar, justArm: rwJust, nothingArm: br.nothingArm }
          _ -> Nothing
      emitFusedMapFindMinMax info =
        let mapPrefix = if currentMod == "Data_Map_Internal" then "crate::" else "Purs_Data_Map_Internal::"
            mapTy = ADT "Map" [ "Data", "Map", "Internal", "Map" ] []
            mapRustRepr = codegenExprTypeWithValueEnums valueEnums currentMod false mapTy
            branchVars = Set.union (Set.delete info.kVar (Set.delete info.vVar (freeVariables info.justArm))) (freeVariables info.nothingArm)
            aliveAfter = Set.union alive branchVars
            emitBoxed expectedTy argAlive e =
              let raw = emitExpr renames valueEnums currentMod allZeroArity boxCtx (argLoopContext mbLoop) aritiesMap globalClassFields bound argAlive false e
                  actualTy = inferTypeExpr currentMod aritiesMap globalClassFields bound e
              in boxUnbox renames valueEnums globalClassFields currentMod expectedTy actualTy raw
            Tuple mBind mRef = case stripCodegenWrappers info.mp of
              NeutralExpr (Local (Just (Ident n)) _) ->
                let nSan = sanitizeIdent n
                    localTy = fromMaybe Any (Map.lookup nSan bound)
                    localRepr = codegenExprTypeWithValueEnums valueEnums currentMod false localTy
                in if localRepr == mapRustRepr then Tuple "" (nSan <> ".as_ref()")
                   else if localRepr == "crate::UnknownType" then Tuple "" (nSan <> ".unwrap_class::<" <> mapPrefix <> "Map>()")
                   else Tuple ("let __fmm_m = " <> emitBoxed mapTy aliveAfter info.mp <> "; ") "__fmm_m.as_ref()"
              NeutralExpr (Accessor recBase (GetProp k))
                | Just bNm <- localVarName recBase
                , Just bTy <- Map.lookup bNm bound
                , codegenExprTypeWithValueEnums valueEnums currentMod false bTy == "crate::UnknownType"
                , Just rec <- closedRecordStruct renames reuseContext.knownRecordShapes bTy
                , Set.member k rec.fieldSet ->
                    let refE = if Set.member bNm reuseContext.borrowedRefValVars then bNm else "&(" <> bNm <> ")"
                    in Tuple ("let __fmm_m_cow: std::borrow::Cow<'_, crate::UnknownType> = match " <> refE <> " { purust_core::Value::" <> rec.structName <> "(ref __rr) => std::borrow::Cow::Borrowed(__rr." <> recordFieldIdent renames k <> ".as_ref().unwrap()), __rb => std::borrow::Cow::Owned(__rb.get_" <> fieldBase renames k <> "()) }; ") ("__fmm_m_cow.unwrap_class::<" <> mapPrefix <> "Map>()")
              _ -> Tuple ("let __fmm_m = " <> emitBoxed mapTy aliveAfter info.mp <> "; ") "__fmm_m.as_ref()"
            helperFn = if info.isMax then "__purust_map_find_max_ref" else "__purust_map_find_min_ref"
            justFvs = freeVariables info.justArm
            usesKey = Set.member info.kVar justFvs
            usesVal = Set.member info.vVar justFvs
            justBound = Map.insert info.kVar Any (Map.insert info.vVar Any bound)
            bodyTy = inferTypeExpr currentMod aritiesMap globalClassFields newBound body
            genArm armBound armExpr =
              if continuesLoop currentMod newMbLoop armExpr || alwaysDiverges armExpr || isJust reuseContext.targetUnboxedRet then
                emitExpr renames valueEnums currentMod allZeroArity reuseContext newMbLoop aritiesMap globalClassFields armBound alive inEffectBlock armExpr
              else if inEffectBlock then
                if executesInEffectBlockWith reuseContext currentMod armExpr then
                  emitExpr renames valueEnums currentMod allZeroArity reuseContext newMbLoop aritiesMap globalClassFields armBound alive true armExpr
                else
                  let raw = emitExpr renames valueEnums currentMod allZeroArity reuseContext newMbLoop aritiesMap globalClassFields armBound alive false armExpr
                      boxed = boxUnbox renames valueEnums globalClassFields currentMod Any (inferTypeExpr currentMod aritiesMap globalClassFields armBound armExpr) raw
                  in evalEffectCode boxed
              else
                let raw = emitExpr renames valueEnums currentMod allZeroArity reuseContext newMbLoop aritiesMap globalClassFields armBound alive false armExpr
                in boxUnbox renames valueEnums globalClassFields currentMod bodyTy (inferTypeExpr currentMod aritiesMap globalClassFields armBound armExpr) raw
            justCode = genArm justBound info.justArm
            nothingCode = genArm bound info.nothingArm
        in if usesKey && usesVal then
             "{\n    let __purust_fmm_opt = { " <> mBind <> mapPrefix <> helperFn <> "(" <> mRef <> ").map(|(__fk, __fv)| (__fk.clone(), __fv.clone())) };\n    if let std::option::Option::Some((mut " <> info.kVar <> ", mut " <> info.vVar <> ")) = __purust_fmm_opt {\n        " <> justCode <> "\n    } else {\n        " <> nothingCode <> "\n    }\n}"
           else if usesKey then
             "{\n    let __purust_fmm_opt = { " <> mBind <> mapPrefix <> helperFn <> "(" <> mRef <> ").map(|(__fk, _)| __fk.clone()) };\n    if let std::option::Option::Some(mut " <> info.kVar <> ") = __purust_fmm_opt {\n        " <> justCode <> "\n    } else {\n        " <> nothingCode <> "\n    }\n}"
           else if usesVal then
             "{\n    let __purust_fmm_opt = { " <> mBind <> mapPrefix <> helperFn <> "(" <> mRef <> ").map(|(_, __fv)| __fv.clone()) };\n    if let std::option::Option::Some(mut " <> info.vVar <> ") = __purust_fmm_opt {\n        " <> justCode <> "\n    } else {\n        " <> nothingCode <> "\n    }\n}"
           else
             "{\n    let __purust_fmm_has = { " <> mBind <> mapPrefix <> helperFn <> "(" <> mRef <> ").is_some() };\n    if __purust_fmm_has {\n        " <> justCode <> "\n    } else {\n        " <> nothingCode <> "\n    }\n}"
      fusedOptBranch = case matchFusedOptCall currentMod val of
        Nothing -> Nothing
        Just optCall ->
          let fieldVar = "__purust_opt_" <> name
          in case extractFusedPeekBranchGuarded name fieldVar body of
            Just br -> Just { optCall, fieldVar, guard: br.guard, justArm: br.justArm, nothingArm: br.nothingArm, continuation: Nothing }
            Nothing -> case stripCodegenWrappers body of
              NeutralExpr (Let nextMbId nextLvl nextVal nextBody)
                | not (Set.member name (freeVariables nextBody))
                , Just br <- extractFusedPeekBranchGuarded name fieldVar nextVal ->
                    let nextName = case nextMbId of
                          Just (Ident nn) -> sanitizeIdent nn
                          Nothing -> "lvl_" <> show (unwrap nextLvl)
                    in Just { optCall, fieldVar, guard: br.guard, justArm: br.justArm, nothingArm: br.nothingArm, continuation: Just { nextName, nextVal, nextBody } }
              _ -> Nothing
      emitFusedOptBranch info =
        let guardVars = case info.guard of
              Just g -> freeVariables g
              Nothing -> Set.empty
            branchVars = Set.union guardVars (Set.union (freeVariables info.justArm) (freeVariables info.nothingArm))
            contVars = case info.continuation of
              Just c -> freeVariables c.nextBody
              Nothing -> Set.empty
            ajOpt = if isNothing info.continuation then reuseContext.altFailJoin else Nothing
            ajOptAlive = case ajOpt of
              Just aj -> aj.fbAlive
              Nothing -> Set.empty
            aliveAfterOpt = Set.unions [ alive, branchVars, contVars, ajOptAlive ]
            arrSliceOptMode = case info.optCall of
              OptArrayIndex arrExpr idxExpr -> case localVarName arrExpr of
                Just arrNm | Just sv <- Map.lookup arrNm reuseContext.intArraySliceVars ->
                  Just { kind: if Set.member arrNm reuseContext.int32SliceVars then "int32" else "int", sv, idxExpr }
                Just arrNm | Just sv <- Map.lookup arrNm reuseContext.numArraySliceVars ->
                  Just { kind: "num", sv, idxExpr }
                Just arrNm | Just sv <- Map.lookup arrNm reuseContext.boxedArraySliceVars ->
                  Just { kind: "boxed", sv, idxExpr }
                _ -> Nothing
              _ -> Nothing
            Tuple optBind optExpr = case arrSliceOptMode of
              Just { kind: "int32", sv, idxExpr } ->
                let idxRaw = emitExpr renames valueEnums currentMod allZeroArity boxCtx (argLoopContext mbLoop) aritiesMap globalClassFields bound aliveAfterOpt false idxExpr
                    idxCode = boxUnbox renames valueEnums globalClassFields currentMod Int (inferTypeExpr currentMod aritiesMap globalClassFields bound idxExpr) idxRaw
                in Tuple "" ("{ let __ia_i: i64 = " <> idxCode <> "; if __ia_i >= 0 { " <> sv <> ".get(__ia_i as usize).copied().map(|__x| __x as i64) } else { std::option::Option::None } }")
              Just { kind: "int", sv, idxExpr } ->
                let idxRaw = emitExpr renames valueEnums currentMod allZeroArity boxCtx (argLoopContext mbLoop) aritiesMap globalClassFields bound aliveAfterOpt false idxExpr
                    idxCode = boxUnbox renames valueEnums globalClassFields currentMod Int (inferTypeExpr currentMod aritiesMap globalClassFields bound idxExpr) idxRaw
                in Tuple "" ("{ let __ia_i: i64 = " <> idxCode <> "; if __ia_i >= 0 { " <> sv <> ".get(__ia_i as usize).copied() } else { std::option::Option::None } }")
              Just { kind: "num", sv, idxExpr } ->
                let idxRaw = emitExpr renames valueEnums currentMod allZeroArity boxCtx (argLoopContext mbLoop) aritiesMap globalClassFields bound aliveAfterOpt false idxExpr
                    idxCode = boxUnbox renames valueEnums globalClassFields currentMod Int (inferTypeExpr currentMod aritiesMap globalClassFields bound idxExpr) idxRaw
                in Tuple "" ("{ let __na_i: i64 = " <> idxCode <> "; if __na_i >= 0 { " <> sv <> ".get(__na_i as usize).copied() } else { std::option::Option::None } }")
              Just { sv, idxExpr } ->
                let idxRaw = emitExpr renames valueEnums currentMod allZeroArity boxCtx (argLoopContext mbLoop) aritiesMap globalClassFields bound aliveAfterOpt false idxExpr
                    idxCode = boxUnbox renames valueEnums globalClassFields currentMod Int (inferTypeExpr currentMod aritiesMap globalClassFields bound idxExpr) idxRaw
                in Tuple "" ("{ let __ba_i: i64 = " <> idxCode <> "; if __ba_i >= 0 { " <> sv <> ".get(__ba_i as usize) } else { std::option::Option::None } }")
              Nothing ->
                emitFusedOptExpr emitExpr renames valueEnums currentMod allZeroArity boxCtx mbLoop aritiesMap globalClassFields bound aliveAfterOpt info.optCall
            optArrayClosedRecTy = case info.optCall of
              OptArrayIndex arrExpr _ ->
                let stripFA (ForAll _ inner) = stripFA inner
                    stripFA t = t
                    fromArr = case stripFA (inferTypeExpr currentMod aritiesMap globalClassFields bound arrExpr) of
                      Array el | isJust (closedRecordStruct renames reuseContext.knownRecordShapes el) -> Just el
                      _ -> Nothing
                in case fromArr of
                  Just rTy -> Just rTy
                  Nothing -> case stripFA (inferTypeExpr currentMod aritiesMap globalClassFields bound val) of
                    ADT "Maybe" _ [ el ] | isJust (closedRecordStruct renames reuseContext.knownRecordShapes el) -> Just el
                    CoreFn.TypeApp f [ el ] | isJust (closedRecordStruct renames reuseContext.knownRecordShapes el) -> case unwrapType f of
                      ADT "Maybe" _ _ -> Just el
                      _ -> Nothing
                    _ -> Nothing
              _ -> Nothing
            justBound = case arrSliceOptMode of
              Just { kind: "int32" } -> Map.insert info.fieldVar Int bound
              Just { kind: "int" } -> Map.insert info.fieldVar Int bound
              Just { kind: "num" } -> Map.insert info.fieldVar Number bound
              Just _ -> Map.insert info.fieldVar (fromMaybe Any optArrayClosedRecTy) bound
              Nothing -> case info.optCall of
                OptIntFromString _ _ -> Map.insert info.fieldVar Int bound
                OptStrIndexOf _ _ -> Map.insert info.fieldVar Int bound
                OptCharToEnum _ -> Map.insert info.fieldVar Char bound
                OptCharAt _ _ -> Map.insert info.fieldVar Char bound
                OptArrayIndex _ _ -> Map.insert info.fieldVar (fromMaybe Any optArrayClosedRecTy) bound
                _ -> Map.insert info.fieldVar Any bound
            valBindCode = case arrSliceOptMode of
              Just { kind: "int32" } -> "let mut " <> info.fieldVar <> ": i64 = __purust_opt_raw;\n        "
              Just { kind: "int" } -> "let mut " <> info.fieldVar <> ": i64 = __purust_opt_raw;\n        "
              Just { kind: "num" } -> "let mut " <> info.fieldVar <> ": f64 = __purust_opt_raw;\n        "
              Just _ -> ""
              Nothing -> case info.optCall of
                OptFromString _ -> "let mut " <> info.fieldVar <> " = crate::mk_number(__purust_opt_raw);\n        "
                OptIntFromString _ _ -> "let mut " <> info.fieldVar <> ": i64 = __purust_opt_raw;\n        "
                OptStrIndexOf _ _ -> "let mut " <> info.fieldVar <> ": i64 = __purust_opt_raw;\n        "
                OptCharToEnum _ -> "let mut " <> info.fieldVar <> ": char = __purust_opt_raw;\n        "
                OptCharAt _ _ -> "let mut " <> info.fieldVar <> ": char = __purust_opt_raw;\n        "
                OptArrayIndex _ _ -> ""
                OptForeignObjectLookup _ _ -> ""
            somePat = case arrSliceOptMode of
              Just { kind: "int32" } -> "__purust_opt_raw"
              Just { kind: "int" } -> "__purust_opt_raw"
              Just { kind: "num" } -> "__purust_opt_raw"
              Just _ -> info.fieldVar
              Nothing -> case info.optCall of
                OptArrayIndex _ _ -> "mut " <> info.fieldVar
                OptForeignObjectLookup _ _ -> "mut " <> info.fieldVar
                _ -> "__purust_opt_raw"
            matchedVal = case arrSliceOptMode of
              Just { kind: "int32" } -> "__purust_opt_raw"
              Just { kind: "int" } -> "__purust_opt_raw"
              Just { kind: "num" } -> "__purust_opt_raw"
              Just _ -> info.fieldVar
              Nothing -> case info.optCall of
                OptArrayIndex _ _ -> info.fieldVar
                OptForeignObjectLookup _ _ -> info.fieldVar
                _ -> "__purust_opt_raw"
            branchExprTy = case info.continuation of
              Just c -> inferTypeExpr currentMod aritiesMap globalClassFields newBound c.nextVal
              Nothing -> inferTypeExpr currentMod aritiesMap globalClassFields newBound body
            branchAlive = case info.continuation of
              Just _ -> Set.union alive contVars
              Nothing -> alive
            effContPlan = case inEffectBlock, info.continuation of
              true, Just c ->
                if localVarName c.nextBody == Just c.nextName then Just (Left unit)
                else case stripEffectWrappers c.nextBody of
                  NeutralExpr (EffectBind ebMbId ebLvl ebVal ebCont)
                    | localVarName (stripEffectWrappers ebVal) == Just c.nextName
                    , not (Set.member c.nextName (freeVariables ebCont)) ->
                        Just (Right { ebMbId, ebLvl, ebCont })
                  _ -> Nothing
              _, _ -> Nothing
            branchMbLoop = case effContPlan, info.continuation of
              Just (Left _), _ -> newMbLoop
              _, Just _ -> argLoopContext newMbLoop
              _, Nothing -> newMbLoop
            branchInEff = case effContPlan, info.continuation of
              Just _, _ -> true
              Nothing, Just _ -> false
              Nothing, Nothing -> inEffectBlock
            contUnboxedKind = case effContPlan, info.continuation of
              Nothing, Just c | varUsesTagOrField c.nextName c.nextBody ->
                detectUnboxedLetKind valueEnums currentMod reuseContext aritiesMap globalClassFields newBound c.nextVal
              _, _ -> Nothing
            branchUnboxedRet = case effContPlan, info.continuation of
              Just (Left _), _ -> reuseContext.targetUnboxedRet
              _, Just _ -> contUnboxedKind
              _, Nothing -> reuseContext.targetUnboxedRet
            mbDiscardedOptEffScalar = case effContPlan of
              Just (Right { ebMbId, ebLvl, ebCont }) ->
                let ebName = case ebMbId of
                      Just (Ident en) -> sanitizeIdent en
                      Nothing -> "lvl_" <> show (unwrap ebLvl)
                in if Set.member ebName (freeVariables ebCont) then Nothing
                   else case inferEffectScalarLeafTyWith valueEnums currentMod boxCtx aritiesMap globalClassFields justBound info.justArm
                           , inferEffectScalarLeafTyWith valueEnums currentMod boxCtx aritiesMap globalClassFields bound info.nothingArm of
                     Just t1, Just t2 | t1 == t2 -> Just t1
                     _, _ -> Nothing
              _ -> Nothing
            armReuse = boxCtx
              { targetUnboxedRet = branchUnboxedRet
              , targetUnboxedEffScalar = case effContPlan, info.continuation of
                  _, Nothing -> reuseContext.targetUnboxedEffScalar
                  Just (Left _), _ -> reuseContext.targetUnboxedEffScalar
                  Just (Right _), _ -> mbDiscardedOptEffScalar
                  _, _ -> Nothing
              , altFailJoin = ajOpt
              }
            justArmReuse = case arrSliceOptMode of
              Just { kind: "boxed" } -> armReuse { borrowedRefValVars = Set.insert info.fieldVar armReuse.borrowedRefValVars }
              _ -> armReuse
            guardReuse = case arrSliceOptMode of
              Just { kind: "boxed" } -> boxCtx { borrowedRefValVars = Set.insert info.fieldVar boxCtx.borrowedRefValVars }
              _ -> boxCtx
            genArmWith curArmReuse armBound armExpr =
              if continuesLoop currentMod branchMbLoop armExpr || alwaysDiverges armExpr || isJust branchUnboxedRet || isJust curArmReuse.targetUnboxedEffScalar || isJust curArmReuse.altFailJoin then
                emitExpr renames valueEnums currentMod allZeroArity curArmReuse branchMbLoop aritiesMap globalClassFields armBound branchAlive branchInEff armExpr
              else if branchInEff then
                if executesInEffectBlockWith curArmReuse currentMod armExpr then
                  emitExpr renames valueEnums currentMod allZeroArity curArmReuse branchMbLoop aritiesMap globalClassFields armBound branchAlive true armExpr
                else
                  let raw = emitExpr renames valueEnums currentMod allZeroArity curArmReuse branchMbLoop aritiesMap globalClassFields armBound branchAlive false armExpr
                      boxed = boxUnbox renames valueEnums globalClassFields currentMod Any (inferTypeExpr currentMod aritiesMap globalClassFields armBound armExpr) raw
                  in evalEffectCode boxed
              else
                let raw = emitExpr renames valueEnums currentMod allZeroArity curArmReuse branchMbLoop aritiesMap globalClassFields armBound branchAlive false armExpr
                in boxUnbox renames valueEnums globalClassFields currentMod branchExprTy (inferTypeExpr currentMod aritiesMap globalClassFields armBound armExpr) raw
            justCode = genArmWith justArmReuse justBound info.justArm
            nothingCode = genArmWith armReuse bound info.nothingArm
            provenOptInt = case info.guard, info.optCall, reuseContext.countedLoopBounds of
              Nothing, OptArrayIndex arrExpr idxExpr, Just clb -> do
                arrNm <- localVarName arrExpr
                co <- resolveCountedOffset clb idxExpr
                case Map.lookup arrNm clb.provenIntSlices of
                  Just ps | co.base == ps.base && co.off >= ps.minOff && co.off <= ps.maxOff ->
                    let elem = ps.sliceVar <> "[" <> countedUsizeExpr clb co.off <> "]"
                        casted = if Set.member arrNm reuseContext.int32SliceVars then "(" <> elem <> " as i64)" else elem
                    in Just ("{\n        let mut " <> info.fieldVar <> ": i64 = " <> casted <> ";\n        " <> justCode <> "\n    }")
                  _ -> case Map.lookup arrNm clb.provenNumSlices of
                    Just ps | co.base == ps.base && co.off >= ps.minOff && co.off <= ps.maxOff ->
                      Just ("{\n        let mut " <> info.fieldVar <> ": f64 = " <> ps.sliceVar <> "[" <> countedUsizeExpr clb co.off <> "];\n        " <> justCode <> "\n    }")
                    _ -> Nothing
              _, _, _ -> Nothing
            ifExpr = case provenOptInt of
              Just directCode -> directCode
              Nothing -> case info.guard of
                Nothing ->
                  "if let std::option::Option::Some(" <> somePat <> ") = " <> optExpr <> " {\n        " <> valBindCode <> justCode <> "\n    } else {\n        " <> nothingCode <> "\n    }"
                Just guardExpr ->
                  let guardAlive = Set.unions [ branchAlive, freeVariables info.justArm, freeVariables info.nothingArm, ajOptAlive ]
                      guardRaw = emitExpr renames valueEnums currentMod allZeroArity guardReuse (argLoopContext branchMbLoop) aritiesMap globalClassFields justBound guardAlive false guardExpr
                      guardCode = boxUnbox renames valueEnums globalClassFields currentMod Boolean (inferTypeExpr currentMod aritiesMap globalClassFields justBound guardExpr) guardRaw
                  in "{\n        let mut __purust_opt_match = std::option::Option::None;\n        if let std::option::Option::Some(" <> somePat <> ") = " <> optExpr <> " {\n            " <> valBindCode <> "if " <> guardCode <> " {\n                __purust_opt_match = std::option::Option::Some(" <> matchedVal <> ");\n            }\n        }\n        if let std::option::Option::Some(" <> somePat <> ") = __purust_opt_match {\n            " <> valBindCode <> justCode <> "\n        } else {\n            " <> nothingCode <> "\n        }\n    }"
        in case effContPlan, info.continuation of
          _, Nothing -> "{\n    " <> optBind <> ifExpr <> "\n}"
          Just (Left _), _ -> "{\n    " <> optBind <> ifExpr <> "\n}"
          Just (Right { ebMbId, ebLvl, ebCont }), _ ->
            let ebName = case ebMbId of
                  Just (Ident en) -> sanitizeIdent en
                  Nothing -> "lvl_" <> show (unwrap ebLvl)
                ebContVars = freeVariables ebCont
                ebMbLoop = case newMbLoop of
                  Just l | l.name == ebName -> Nothing
                  _ -> newMbLoop
                ebBound = Map.insert ebName Any bound
                ebReuse = shadowReuseVars [ ebName ] reuseContext
                ebContinues = continuesLoop currentMod ebMbLoop ebCont
                ebInline = ebContinues || executesInEffectBlockWith ebReuse currentMod ebCont
                ebRaw = emitExpr renames valueEnums currentMod allZeroArity ebReuse ebMbLoop aritiesMap globalClassFields ebBound alive true ebCont
                ebBodyCode = if ebInline || isEffectNode ebCont || isJust reuseContext.targetUnboxedEffScalar || isJust reuseContext.targetUnboxedRet then ebRaw else evalEffectCode ebRaw
                armsMayThrow = maySetFastExnWith reuseContext currentMod info.justArm || maySetFastExnWith reuseContext currentMod info.nothingArm
                fastExnDummy = case reuseContext.targetUnboxedEffScalar of
                  Just Unit -> "()"
                  Just Int -> "0_i64"
                  Just Number -> "0.0_f64"
                  Just Boolean -> "false"
                  Just Char -> "'\\0'"
                  _ -> "purust_core::Value::Unit"
                discardStmt = if isJust mbDiscardedOptEffScalar then "let _ = " <> ifExpr <> ";" else "drop(" <> ifExpr <> ");"
            in if armsMayThrow then
                 if Set.member ebName ebContVars then
                   "{\n    " <> optBind <> "let __purust_eff_val = " <> ifExpr <> ";\n    if purust_core::fast_exn::has_pending() {\n        " <> fastExnDummy <> "\n    } else {\n        let mut " <> ebName <> " = __purust_eff_val;\n        " <> ebBodyCode <> "\n    }\n}"
                 else
                   "{\n    " <> optBind <> discardStmt <> "\n    if purust_core::fast_exn::has_pending() {\n        " <> fastExnDummy <> "\n    } else {\n        " <> ebBodyCode <> "\n    }\n}"
               else
                 if Set.member ebName ebContVars then
                   "{\n    " <> optBind <> "let mut " <> ebName <> " = " <> ifExpr <> ";\n    " <> ebBodyCode <> "\n}"
                 else
                   "{\n    " <> optBind <> discardStmt <> "\n    " <> ebBodyCode <> "\n}"
          Nothing, Just c ->
            let contBound = Map.insert c.nextName branchExprTy bound
                contDead = if Set.member c.nextName contVars then "" else "    drop(" <> c.nextName <> ");\n"
                contMbLoop = case newMbLoop of
                  Just l | l.name == c.nextName -> Nothing
                  _ -> newMbLoop
                contReuse = case contUnboxedKind of
                  Just uk -> reuseContext { unboxedVars = Map.insert c.nextName uk reuseContext.unboxedVars }
                  Nothing -> reuseContext { unboxedVars = Map.delete c.nextName reuseContext.unboxedVars }
                contTyAnnot = case contUnboxedKind of
                  Just uk -> ": " <> unboxedRetRustType valueEnums currentMod uk
                  Nothing -> ""
                contCode = emitExpr renames valueEnums currentMod allZeroArity contReuse contMbLoop aritiesMap globalClassFields contBound alive inEffectBlock c.nextBody
            in "{\n    " <> optBind <> "let mut " <> c.nextName <> contTyAnnot <> " = " <> ifExpr <> ";\n" <> contDead <> "    " <> contCode <> "\n}"
      fusedListLet =
        let hasListTypes = Map.member "Data_List_Types_Cons" aritiesMap
            peeled = ListIntrinsics.peelListTransforms currentMod reuseContext.localListMapAliases reuseContext.localListFilterAliases val
            matchConsumer targetExpr isEffPure = case stripCodegenWrappers targetExpr of
              NeutralExpr (App cFn cArgs) ->
                case ListIntrinsics.matchListIntrinsicCall currentMod hasListTypes false cFn (NonEmptyArray.toArray cArgs) of
                  Just (ListFoldl { foldFn, init, list })
                    | localVarName list == Just name
                    , not (Set.member name (freeVariables foldFn))
                    , not (Set.member name (freeVariables init)) ->
                        let resTy = inferTypeExpr currentMod aritiesMap globalClassFields newBound targetExpr
                        in Just { call: ListFoldl { foldFn, init, list: peeled.source }, transforms: peeled.transforms, resTy, isEffPure }
                  Just (ListFoldlZipReverseSelf { foldFn, init, zipFn, list })
                    | localVarName list == Just name
                    , not (Set.member name (freeVariables foldFn))
                    , not (Set.member name (freeVariables init))
                    , not (Set.member name (freeVariables zipFn)) ->
                        let resTy = inferTypeExpr currentMod aritiesMap globalClassFields newBound targetExpr
                        in Just { call: ListFoldlZipReverseSelf { foldFn, init, zipFn, list: peeled.source }, transforms: peeled.transforms, resTy, isEffPure }
                  _ -> Nothing
              _ -> Nothing
        in if not hasListTypes || Array.null peeled.transforms then Nothing
           else case stripCodegenWrappers body of
             NeutralExpr (EffectPure inner) | inEffectBlock -> matchConsumer inner true
             _ -> matchConsumer body false
      fusedSplitFold = matchSplitFoldLet name val body
      emitFusedSplitFold info =
        let emitBoxed expectedTy argAlive e =
              let raw = emitExpr renames valueEnums currentMod allZeroArity reuseContext (argLoopContext mbLoop) aritiesMap globalClassFields bound argAlive false e
                  actualTy = inferTypeExpr currentMod aritiesMap globalClassFields bound e
              in boxUnbox renames valueEnums globalClassFields currentMod expectedTy actualTy raw
            emitStrRef tag argAlive e = case stripCodegenWrappers e of
              NeutralExpr (Lit (LitString s)) -> Tuple "" (rustStrLiteral s)
              _ -> case localVarName e of
                Just nm | Set.member nm reuseContext.borrowedStrVars -> Tuple "" nm
                Just nm -> case map unwrapType (Map.lookup nm bound) of
                  Just String -> Tuple "" (nm <> ".as_str()")
                  Just Any -> Tuple "" (nm <> ".unwrap_string_ref()")
                  _ -> Tuple ("let " <> tag <> " = " <> emitBoxed String argAlive e <> "; ") (tag <> ".as_str()")
                Nothing ->
                  let ty = inferTypeExpr currentMod aritiesMap globalClassFields bound e
                  in if unwrapType ty == String then
                       Tuple ("let " <> tag <> " = " <> emitBoxed String argAlive e <> "; ") (tag <> ".as_str()")
                     else
                       Tuple ("let " <> tag <> " = " <> emitBoxed Any argAlive e <> "; ") (tag <> ".unwrap_string_ref()")
            bodyFvs = Set.delete info.elParam (Set.delete info.accParam (freeVariables info.stepBody))
            initFvs = Set.delete info.lenVarName (freeVariables info.initExpr)
            afterSepAlive = Set.union alive (Set.union (freeVariables info.text) (Set.union initFvs bodyFvs))
            afterTextAlive = Set.union alive (Set.union initFvs bodyFvs)
            Tuple sepBind sepRef = emitStrRef "__sp_pat_s" afterSepAlive info.sep
            Tuple textBind textRef = emitStrRef "__sp_txt_s" afterTextAlive info.text
            lenBind =
              if info.needsLen then
                "    let mut " <> info.lenVarName <> ": i64 = if __sp_pat.is_empty() { if __sp_txt.is_empty() { 0 } else if __sp_txt_ascii { __sp_txt.len() as i64 } else { __sp_txt.chars().count() as i64 } } else if __sp_pat.len() == 1 { let __sp_b = __sp_pat.as_bytes()[0]; __sp_txt.as_bytes().iter().filter(|&&__b| __b == __sp_b).count() as i64 + 1 } else { __sp_txt.split(__sp_pat).count() as i64 };\n"
              else ""
            initBound = if info.needsLen then Map.insert info.lenVarName Int bound else bound
            initRaw = emitExpr renames valueEnums currentMod allZeroArity reuseContext Nothing aritiesMap globalClassFields initBound (Set.union alive bodyFvs) false info.initExpr
            initTy = inferTypeExpr currentMod aritiesMap globalClassFields initBound info.initExpr
            initCode = boxUnbox renames valueEnums globalClassFields currentMod info.accTy initTy initRaw
            accTyStr = codegenExprTypeWithValueEnums valueEnums currentMod true info.accTy
            stepReuse = reuseContext
              { borrowedStrVars = Set.insert info.elParam (Set.delete info.accParam reuseContext.borrowedStrVars)
              , knownAsciiStrVars = Map.insert info.elParam "__sp_txt_ascii" (Map.delete info.accParam reuseContext.knownAsciiStrVars)
              , borrowedAdtVars = Set.delete info.elParam (Set.delete info.accParam reuseContext.borrowedAdtVars)
              }
            b0 = if info.accParam /= "_" then Map.insert info.accParam info.accTy bound else bound
            stepBound = Map.insert info.elParam String b0
            stepAlive = Set.delete info.elParam (Set.delete info.accParam (Set.union alive bodyFvs))
            stepRaw = emitExpr renames valueEnums currentMod allZeroArity stepReuse Nothing aritiesMap globalClassFields stepBound stepAlive false info.stepBody
            stepActual = inferTypeExpr currentMod aritiesMap globalClassFields stepBound info.stepBody
            stepCode = boxUnbox renames valueEnums globalClassFields currentMod info.accTy stepActual stepRaw
            bindAcc = if info.accParam /= "_" then "            let mut " <> info.accParam <> ": " <> accTyStr <> " = __fl_acc;\n" else "            drop(__fl_acc);\n"
            loopRes =
              "{\n    " <> sepBind <> textBind <>
              "let __sp_pat: &str = " <> sepRef <> ";\n    let __sp_txt: &str = " <> textRef <> ";\n    let __sp_txt_ascii: bool = __sp_txt.is_ascii();\n" <>
              lenBind <>
              "    let mut __fl_acc: " <> accTyStr <> " = " <> initCode <> ";\n" <>
              "    if __sp_pat.is_empty() {\n" <>
              "        if !__sp_txt.is_empty() {\n" <>
              "            for (__sp_idx, __sp_ch) in __sp_txt.char_indices() {\n" <>
              bindAcc <>
              "                let mut " <> info.elParam <> ": &str = &__sp_txt[__sp_idx..__sp_idx + __sp_ch.len_utf8()];\n" <>
              "                __fl_acc = " <> stepCode <> ";\n" <>
              "            }\n        }\n" <>
              "    } else if __sp_pat.len() == 1 {\n" <>
              "        let __sp_b = __sp_pat.as_bytes()[0];\n" <>
              "        for __sp_bs in __sp_txt.as_bytes().split(|&__b| __b == __sp_b) {\n" <>
              bindAcc <>
              "            let mut " <> info.elParam <> ": &str = unsafe { std::str::from_utf8_unchecked(__sp_bs) };\n" <>
              "            __fl_acc = " <> stepCode <> ";\n" <>
              "        }\n" <>
              "    } else {\n" <>
              "        for __sp_part in __sp_txt.split(__sp_pat) {\n" <>
              bindAcc <>
              "            let mut " <> info.elParam <> ": &str = __sp_part;\n" <>
              "            __fl_acc = " <> stepCode <> ";\n" <>
              "        }\n    }\n" <>
              "    __fl_acc\n}"
            typedRes = boxUnbox renames valueEnums globalClassFields currentMod info.resTy info.accTy loopRes
        in if info.isEffPure then boxUnbox renames valueEnums globalClassFields currentMod Any info.resTy typedRes else typedRes
      fusedUnconsBranch = case matchUnconsVal val of
        Nothing -> Nothing
        Just sArg ->
          let headVar = "__purust_uc_h_" <> name
              tailVar = "__purust_uc_t_" <> name
          in map (\br -> { sArg, headVar, tailVar, justArm: br.justArm, nothingArm: br.nothingArm }) (extractFusedUnconsBranch name headVar tailVar body)
      emitFusedUnconsBranch info =
        let emitBoxed expectedTy argAlive e =
              let raw = emitExpr renames valueEnums currentMod allZeroArity reuseContext (argLoopContext mbLoop) aritiesMap globalClassFields bound argAlive false e
                  actualTy = inferTypeExpr currentMod aritiesMap globalClassFields bound e
              in boxUnbox renames valueEnums globalClassFields currentMod expectedTy actualTy raw
            branchVars = Set.union (freeVariables info.justArm) (freeVariables info.nothingArm)
            aliveAfter = Set.union alive (Set.delete info.headVar (Set.delete info.tailVar branchVars))
            Tuple sBind sRef = case stripCodegenWrappers info.sArg of
              NeutralExpr (Lit (LitString s)) -> Tuple "" (rustStrLiteral s)
              _ -> case localVarName info.sArg of
                Just nm | Set.member nm reuseContext.borrowedStrVars -> Tuple "" nm
                Just nm -> case map unwrapType (Map.lookup nm bound) of
                  Just String -> Tuple "" (nm <> ".as_str()")
                  Just Any -> Tuple "" (nm <> ".unwrap_string_ref()")
                  _ -> Tuple ("let __purust_uc_s = " <> emitBoxed String aliveAfter info.sArg <> "; ") "__purust_uc_s.as_str()"
                Nothing ->
                  let ty = inferTypeExpr currentMod aritiesMap globalClassFields bound info.sArg
                  in if unwrapType ty == String then
                       Tuple ("let __purust_uc_s = " <> emitBoxed String aliveAfter info.sArg <> "; ") "__purust_uc_s.as_str()"
                     else
                       Tuple ("let __purust_uc_s = " <> emitBoxed Any aliveAfter info.sArg <> "; ") "__purust_uc_s.unwrap_string_ref()"
            bodyTy = inferTypeExpr currentMod aritiesMap globalClassFields newBound body
            justBound = Map.insert info.headVar Char (Map.insert info.tailVar String bound)
            justReuse = reuseContext { borrowedStrVars = Set.insert info.tailVar reuseContext.borrowedStrVars }
            genArm armReuse armBound armExpr =
              if continuesLoop currentMod newMbLoop armExpr || alwaysDiverges armExpr then
                emitExpr renames valueEnums currentMod allZeroArity armReuse newMbLoop aritiesMap globalClassFields armBound alive inEffectBlock armExpr
              else if inEffectBlock then
                if executesInEffectBlockWith armReuse currentMod armExpr then
                  emitExpr renames valueEnums currentMod allZeroArity armReuse newMbLoop aritiesMap globalClassFields armBound alive true armExpr
                else
                  let raw = emitExpr renames valueEnums currentMod allZeroArity armReuse newMbLoop aritiesMap globalClassFields armBound alive false armExpr
                      boxed = boxUnbox renames valueEnums globalClassFields currentMod Any (inferTypeExpr currentMod aritiesMap globalClassFields armBound armExpr) raw
                  in evalEffectCode boxed
              else
                let raw = emitExpr renames valueEnums currentMod allZeroArity armReuse newMbLoop aritiesMap globalClassFields armBound alive false armExpr
                in boxUnbox renames valueEnums globalClassFields currentMod bodyTy (inferTypeExpr currentMod aritiesMap globalClassFields armBound armExpr) raw
            justCode = genArm justReuse justBound info.justArm
            nothingCode = genArm reuseContext bound info.nothingArm
            tailBind = if Set.member info.tailVar (freeVariables info.justArm) then "        let mut " <> info.tailVar <> ": &str = __purust_uc_chars.as_str();\n" else ""
        in "{\n    " <> sBind <> "let mut __purust_uc_chars = (" <> sRef <> ").chars();\n" <>
           "    if let std::option::Option::Some(mut " <> info.headVar <> ") = __purust_uc_chars.next() {\n" <>
           tailBind <> "        " <> justCode <> "\n    } else {\n        " <> nothingCode <> "\n    }\n}"
      fusedRegexMatchLenBranch = case matchRegexMatchVal val of
        Nothing -> Nothing
        Just { rArg, sArg } ->
          let lenVar = "__purust_re_len_" <> name
          in map (\br -> { rArg, sArg, lenVar, justArm: br.justArm, nothingArm: br.nothingArm }) (extractFusedRegexMatchFirstLenBranch currentMod name lenVar body)
      emitFusedRegexMatchLenBranch info =
        let rePrefix = if currentMod == "Data_String_Regex" then "crate::" else "Purs_Data_String_Regex::"
            reTy = ADT "Regex" [ "Data", "String", "Regex", "Regex" ] []
            reRustRepr = codegenExprTypeWithValueEnums valueEnums currentMod false reTy
            emitBoxed expectedTy argAlive e =
              let actualTy = inferTypeExpr currentMod aritiesMap globalClassFields bound e
                  isScalarExpected = expectedTy == Int || expectedTy == Number || expectedTy == Boolean || expectedTy == Char
                  useTyped = isScalarExpected && unwrapType actualTy == Any
                  effExpr = if useTyped then NeutralExpr (Typed expectedTy e) else e
                  raw = emitExpr renames valueEnums currentMod allZeroArity boxCtx (argLoopContext mbLoop) aritiesMap globalClassFields bound argAlive false effExpr
                  effActualTy = if useTyped then expectedTy else actualTy
              in boxUnbox renames valueEnums globalClassFields currentMod expectedTy effActualTy raw
            branchVars = Set.union (Set.delete info.lenVar (freeVariables info.justArm)) (freeVariables info.nothingArm)
            aliveAfter = Set.union alive branchVars
            Tuple rBind rRef = case localVarName info.rArg of
              Just nm | codegenExprTypeWithValueEnums valueEnums currentMod false (fromMaybe Any (Map.lookup nm bound)) == reRustRepr ->
                Tuple "" (nm <> ".as_ref()")
              _ -> Tuple ("let __purust_re_r = " <> emitBoxed reTy (Set.union aliveAfter (freeVariables info.sArg)) info.rArg <> "; ") "__purust_re_r.as_ref()"
            Tuple sBind sRef = case stripCodegenWrappers info.sArg of
              NeutralExpr (Lit (LitString s)) -> Tuple "" (rustStrLiteral s)
              _ -> case localVarName info.sArg of
                Just nm | Set.member nm reuseContext.borrowedStrVars -> Tuple "" nm
                Just nm -> case map unwrapType (Map.lookup nm bound) of
                  Just String -> Tuple "" (nm <> ".as_str()")
                  Just Any -> Tuple "" (nm <> ".unwrap_string_ref()")
                  _ -> Tuple ("let __purust_re_s = " <> emitBoxed String aliveAfter info.sArg <> "; ") "__purust_re_s.as_str()"
                Nothing ->
                  let ty = inferTypeExpr currentMod aritiesMap globalClassFields bound info.sArg
                  in if unwrapType ty == String then
                       Tuple ("let __purust_re_s = " <> emitBoxed String aliveAfter info.sArg <> "; ") "__purust_re_s.as_str()"
                     else
                       Tuple ("let __purust_re_s = " <> emitBoxed Any aliveAfter info.sArg <> "; ") "__purust_re_s.unwrap_string_ref()"
            bodyTy = inferTypeExpr currentMod aritiesMap globalClassFields newBound body
            justBound = Map.insert info.lenVar Int bound
            genArmWith armReuse armBound armExpr =
              if continuesLoop currentMod newMbLoop armExpr || alwaysDiverges armExpr || isJust armReuse.targetUnboxedRet then
                emitExpr renames valueEnums currentMod allZeroArity armReuse newMbLoop aritiesMap globalClassFields armBound alive inEffectBlock armExpr
              else if inEffectBlock then
                if executesInEffectBlockWith armReuse currentMod armExpr then
                  emitExpr renames valueEnums currentMod allZeroArity armReuse newMbLoop aritiesMap globalClassFields armBound alive true armExpr
                else
                  let raw = emitExpr renames valueEnums currentMod allZeroArity armReuse newMbLoop aritiesMap globalClassFields armBound alive false armExpr
                      boxed = boxUnbox renames valueEnums globalClassFields currentMod Any (inferTypeExpr currentMod aritiesMap globalClassFields armBound armExpr) raw
                  in evalEffectCode boxed
              else
                let raw = emitExpr renames valueEnums currentMod allZeroArity armReuse newMbLoop aritiesMap globalClassFields armBound alive false armExpr
                in boxUnbox renames valueEnums globalClassFields currentMod bodyTy (inferTypeExpr currentMod aritiesMap globalClassFields armBound armExpr) raw
            genArm = genArmWith reuseContext
            justCode = genArm justBound info.justArm
            nothingCode = genArm bound info.nothingArm
        in "{\n    " <> rBind <> sBind <>
           "if let std::option::Option::Some(mut " <> info.lenVar <> ") = " <> rePrefix <> "Data_String_Regex_match_first_len(" <> rRef <> ", " <> sRef <> ") {\n        " <>
           justCode <> "\n    } else {\n        " <> nothingCode <> "\n    }\n}"
    in case if isJust reuseContext.targetArrayPush then Nothing else inlineTailRecInLet name val body of
      Just tr ->
        let trCode = emitTailRecEffect emitExpr renames valueEnums currentMod allZeroArity boxCtx aritiesMap globalClassFields bound alive inEffectBlock tr.callback tr.seed
        in case reuseContext.targetUnboxedRet of
          Just uk -> unboxRet renames valueEnums globalClassFields currentMod uk (boxUnbox renames valueEnums globalClassFields currentMod (boxedTyForUnboxed uk) (inferTypeExpr currentMod aritiesMap globalClassFields bound expr) trCode)
          Nothing -> trCode
      Nothing -> case (if isJust reuseContext.targetArrayPush then Nothing else fusedMapLookup), (if isJust reuseContext.targetArrayPush then Nothing else fusedMapFindMinMax) of
        Just ml, _ -> emitFusedMapLookup ml
        Nothing, Just fmm -> emitFusedMapFindMinMax fmm
        Nothing, Nothing -> case if isJust reuseContext.targetArrayPush then Nothing else fusedOptBranch of
          Just optBr -> emitFusedOptBranch optBr
          Nothing -> case if isJust reuseContext.targetUnboxedRet || isJust reuseContext.targetArrayPush then Nothing else fusedUnconsBranch of
            Just ucBr -> emitFusedUnconsBranch ucBr
            Nothing -> case if isJust reuseContext.targetUnboxedRet || isJust reuseContext.targetArrayPush then Nothing else fusedRegexMatchLenBranch of
              Just reBr -> emitFusedRegexMatchLenBranch reBr
              Nothing -> case (if isJust reuseContext.targetUnboxedRet || isJust reuseContext.targetArrayPush then Nothing else fusedSplitFold), matchFlatMapLet currentMod reuseContext aritiesMap name val body of
                Just sf, _ -> emitFusedSplitFold sf
                Nothing, Just fm ->
                  let fmProd = emitFlatMapProducer emitExpr renames valueEnums currentMod allZeroArity boxCtx mbLoop aritiesMap globalClassFields bound aliveForVal name fm
                      fmReuse = reuseContext
                        { flatMapVars = Map.insert name fm.kind reuseContext.flatMapVars
                        , borrowedStrVars = Set.delete name reuseContext.borrowedStrVars
                        , borrowedAdtVars = Set.delete name reuseContext.borrowedAdtVars
                        , borrowedRcAdtVars = Set.delete name reuseContext.borrowedRcAdtVars
                        , unboxedVars = Map.delete name reuseContext.unboxedVars
                        , hoParamVars = Map.delete name reuseContext.hoParamVars
                        }
                  in "{\n" <> fmProd.decls <> "    let mut " <> name <> " = " <> fmProd.expr <> ";\n    " <>
                     emitExpr renames valueEnums currentMod allZeroArity fmReuse newMbLoop aritiesMap globalClassFields newBound alive inEffectBlock body <> "\n}"
                Nothing, Nothing -> case (if isJust reuseContext.targetUnboxedRet || isJust reuseContext.targetArrayPush then Nothing else case fusedListLet >>= \fl -> map (\c -> if fl.isEffPure then boxUnbox renames valueEnums globalClassFields currentMod Any fl.resTy c else c) (emitListCallWithTransforms emitExpr renames valueEnums currentMod allZeroArity boxCtx mbLoop aritiesMap globalClassFields bound alive fl.resTy fl.transforms fl.call) of
                  Just c -> Just c
                  Nothing -> matchScalarRecFoldLet name val body >>= \fSpec -> emitScalarizedFoldRecordLet emitExpr renames valueEnums currentMod allZeroArity boxCtx aritiesMap globalClassFields bound alive name fSpec body newMbLoop inEffectBlock) of
                  Just fusedListCode -> fusedListCode
                  Nothing -> case if inEffectBlock then inlineEffectLetWith reuseContext currentMod name val body else Nothing of
                    Just inlinedEff -> emitExpr renames valueEnums currentMod allZeroArity reuseContext newMbLoop aritiesMap globalClassFields bound alive true inlinedEff
                    Nothing -> case inlineJoinThunk name val body of
                      Just inlinedJoin -> emitExpr renames valueEnums currentMod allZeroArity reuseContext newMbLoop aritiesMap globalClassFields bound alive inEffectBlock inlinedJoin
                      Nothing -> case inlinePartialAppLet currentMod aritiesMap name val body of
                        Just inlinedPartial ->
                          let origTy = inferTypeExpr currentMod aritiesMap globalClassFields newBound body
                              inlinedTy = inferTypeExpr currentMod aritiesMap globalClassFields bound inlinedPartial
                              raw = emitExpr renames valueEnums currentMod allZeroArity reuseContext newMbLoop aritiesMap globalClassFields bound alive inEffectBlock inlinedPartial
                          in if inEffectBlock || isJust reuseContext.targetUnboxedRet || continuesLoop currentMod newMbLoop inlinedPartial || alwaysDiverges inlinedPartial
                             then raw
                             else boxUnbox renames valueEnums globalClassFields currentMod origTy inlinedTy raw
                        Nothing -> case inlineSingleStateTraverseLet currentMod reuseContext name val body of
                          Just inlinedTrav -> emitExpr renames valueEnums currentMod allZeroArity reuseContext newMbLoop aritiesMap globalClassFields bound alive inEffectBlock inlinedTrav
                          Nothing -> case inlineVirtualRecordLet currentMod name val body of
                            Just inlinedVR -> emitExpr renames valueEnums currentMod allZeroArity reuseContext newMbLoop aritiesMap globalClassFields bound alive inEffectBlock inlinedVR
                            Nothing -> case inlineSingleUseLazyLet currentMod name val body, matchTwoListPopLet currentMod reuseContext.localCtorHelpers reuseContext.twoListQueues name val body of
                              Just inlinedLazy, _ -> emitExpr renames valueEnums currentMod allZeroArity reuseContext newMbLoop aritiesMap globalClassFields bound alive inEffectBlock inlinedLazy
                              Nothing, Just { ql, elemVar, qTailVar, rwJustArm, nothingArm } ->
                                let bodyTy = inferTypeExpr currentMod aritiesMap globalClassFields newBound body
                                    justReuse0 = shadowReuseVars [ elemVar, qTailVar ] reuseContext
                                    justReuse1 = justReuse0 { twoListQueues = Map.insert qTailVar ql justReuse0.twoListQueues }
                                    Tuple justReuse justBound = case ql.elemKind of
                                      QueueTupleIntInt ->
                                        Tuple (justReuse1 { unboxedVars = Map.insert elemVar (UnboxedTuple Int Int) justReuse1.unboxedVars }) (Map.insert elemVar Any bound)
                                      QueueInt -> Tuple justReuse1 (Map.insert elemVar Int bound)
                                      QueueValue -> Tuple justReuse1 (Map.insert elemVar Any bound)
                                    genPopArm armReuse armBound armExpr =
                                      if continuesLoop currentMod newMbLoop armExpr || alwaysDiverges armExpr || isJust armReuse.targetUnboxedRet || isJust armReuse.altFailJoin then
                                        emitExpr renames valueEnums currentMod allZeroArity armReuse newMbLoop aritiesMap globalClassFields armBound alive inEffectBlock armExpr
                                      else
                                        let raw = emitExpr renames valueEnums currentMod allZeroArity armReuse newMbLoop aritiesMap globalClassFields armBound alive inEffectBlock armExpr
                                        in if inEffectBlock then raw
                                           else boxUnbox renames valueEnums globalClassFields currentMod bodyTy (inferTypeExpr currentMod aritiesMap globalClassFields armBound armExpr) raw
                                    justCode = genPopArm justReuse justBound rwJustArm
                                    nothingCode = genPopArm reuseContext bound nothingArm
                                in "if let std::option::Option::Some(mut " <> elemVar <> ") = " <> ql.varName <> ".pop_front() {\n    " <> justCode <> "\n} else {\n    " <> nothingCode <> "\n}"
                              Nothing, Nothing -> case inlineLocalCtorHelperLet currentMod reuseContext.localCtorHelpers name mbId lvl val body of
                                Just inlinedCH -> emitExpr renames valueEnums currentMod allZeroArity reuseContext newMbLoop aritiesMap globalClassFields bound alive inEffectBlock inlinedCH
                                Nothing -> case inlineCtorBranchLet name mbId lvl val body of
                                  Just inlinedCB -> emitExpr renames valueEnums currentMod allZeroArity reuseContext newMbLoop aritiesMap globalClassFields bound alive inEffectBlock inlinedCB
                                  Nothing ->
                                    let mbAltJoinTco = do
                                          guard (not inEffectBlock)
                                          guard (isNothing reuseContext.altFailJoin)
                                          guard (isNothing reuseContext.countedLoopBounds)
                                          guard (isNothing reuseContext.targetArrayPush)
                                          guard (isNothing reuseContext.targetUnboxedEffScalar)
                                          guard (Map.isEmpty reuseContext.scalarizedRecExitVars)
                                          loop <- newMbLoop
                                          guard loop.tco
                                          aj <- matchAltJoinBody currentMod name body
                                          guard (Map.lookup loop.name reuseContext.loopAlwaysOkCtor == Just aj.okCtor)
                                          guard (checkAltJoinTree currentMod loop.name (Array.length loop.params) aj.okCtor aj.failCtor val)
                                          let lvlTag = if unwrap lvl >= 0 then show (unwrap lvl) else "n" <> show (negate (unwrap lvl))
                                              label = "'__aj_" <> name <> "_" <> lvlTag
                                              loopLabel = "'__purust_tco_" <> loop.name
                                              okRetTy = if isJust reuseContext.targetUnboxedRet then Nothing
                                                        else case loop.impl of
                                                          Just im -> Just im.result
                                                          Nothing -> Just (inferTypeExpr currentMod aritiesMap globalClassFields newBound body)
                                          pure { aj, label, loopLabel, okRetTy }
                                    in case mbAltJoinTco, Array.head (Array.mapMaybe transfer candidates) of
                                    Just { aj, label, loopLabel, okRetTy }, _ ->
                                      let fbAlive = freeVariables aj.fb
                                          valReuse = reuseContext
                                            { altFailJoin = Just { failCtor: aj.failCtor, okCtor: aj.okCtor, label, loopLabel, fbAlive, okRetTy }
                                            , deadCellCandidates = Map.empty
                                            }
                                          valCode = emitExpr renames valueEnums currentMod allZeroArity valReuse newMbLoop aritiesMap globalClassFields bound alive false val
                                          fbCode = emitExpr renames valueEnums currentMod allZeroArity reuseContext newMbLoop aritiesMap globalClassFields bound alive false aj.fb
                                      in "{\n    " <> label <> ": {\n        " <> valCode <> "\n    };\n    " <> fbCode <> "\n}"
                                    Nothing, Nothing -> case matchLinearLetUpdate currentMod reuseContext.localOrdKinds reuseContext.linearLoopMaps val body, matchTwoListQueueLetUpdate currentMod reuseContext.twoListQueues val body, localVarName val of
                                      Just lu, _, _ ->
                                        let updMb = emitLinearMapUpdate emitExpr renames valueEnums currentMod allZeroArity boxCtx (argLoopContext mbLoop) aritiesMap globalClassFields bound aliveForVal lu.lm ("let_" <> name) val
                                            nextReuse = reuseContext { linearLoopMaps = Map.insert name lu.lm reuseContext.linearLoopMaps }
                                        in case updMb of
                                          Just upd ->
                                            "{\n    " <> upd.prep <> upd.apply <> "\n    " <>
                                            emitExpr renames valueEnums currentMod allZeroArity nextReuse newMbLoop aritiesMap globalClassFields newBound alive inEffectBlock body <> "\n}"
                                          Nothing ->
                                            "{\n    let mut " <> name <> " = " <> emitExpr renames valueEnums currentMod allZeroArity boxCtx (argLoopContext mbLoop) aritiesMap globalClassFields bound aliveForVal false val <> ";\n" <>
                                            deadCode <>
                                            "    " <> emitExpr renames valueEnums currentMod allZeroArity reuseContext newMbLoop aritiesMap globalClassFields newBound alive inEffectBlock body <> "\n}"
                                      Nothing, Just qu, _ ->
                                        let updMb = emitTwoListQueueUpdate emitExpr renames valueEnums currentMod allZeroArity boxCtx (argLoopContext mbLoop) aritiesMap globalClassFields bound aliveForVal qu.ql ("let_" <> name) val
                                            nextReuse = reuseContext { twoListQueues = Map.insert name qu.ql reuseContext.twoListQueues }
                                        in case updMb of
                                          Just upd ->
                                            "{\n    " <> upd.prep <> upd.apply <> "\n    " <>
                                            emitExpr renames valueEnums currentMod allZeroArity nextReuse newMbLoop aritiesMap globalClassFields newBound alive inEffectBlock body <> "\n}"
                                          Nothing ->
                                            "{\n    let mut " <> name <> " = " <> emitExpr renames valueEnums currentMod allZeroArity boxCtx (argLoopContext mbLoop) aritiesMap globalClassFields bound aliveForVal false val <> ";\n" <>
                                            deadCode <>
                                            "    " <> emitExpr renames valueEnums currentMod allZeroArity reuseContext newMbLoop aritiesMap globalClassFields newBound alive inEffectBlock body <> "\n}"
                                      Nothing, Nothing, Just v | Just stInfo <- Map.lookup v reuseContext.intSTArrVars ->
                                        let nextReuse = reuseContext
                                              { intSTArrVars = Map.insert name stInfo reuseContext.intSTArrVars
                                              , borrowedStrVars = Set.delete name reuseContext.borrowedStrVars
                                              , borrowedAdtVars = Set.delete name reuseContext.borrowedAdtVars
                                              , borrowedRcAdtVars = Set.delete name reuseContext.borrowedRcAdtVars
                                              , unboxedVars = Map.delete name reuseContext.unboxedVars
                                              , hoParamVars = Map.delete name reuseContext.hoParamVars
                                              }
                                        in emitExpr renames valueEnums currentMod allZeroArity nextReuse newMbLoop aritiesMap globalClassFields newBound alive inEffectBlock body
                                      Nothing, Nothing, Just v | Set.member v reuseContext.borrowedStrVars ->
                                        let nextAscii = case Map.lookup v reuseContext.knownAsciiStrVars of
                                              Just av -> Map.insert name av reuseContext.knownAsciiStrVars
                                              Nothing -> Map.delete name reuseContext.knownAsciiStrVars
                                            nextReuse = reuseContext { borrowedStrVars = Set.insert name reuseContext.borrowedStrVars, knownAsciiStrVars = nextAscii, unboxedVars = Map.delete name reuseContext.unboxedVars }
                                        in "{\n    let mut " <> name <> ": &str = " <> v <> ";\n    " <>
                                           emitExpr renames valueEnums currentMod allZeroArity nextReuse newMbLoop aritiesMap globalClassFields (Map.insert name String bound) alive inEffectBlock body <> "\n}"
                                      _, _, _ ->
                                        let
                                          mbCuSliceBorrow =
                                            let matchCu e = case stripCodegenWrappers e of
                                                  NeutralExpr (App cFn cArgs) -> case directCallName currentMod cFn, NonEmptyArray.toArray cArgs of
                                                    Just "Data_String_CodeUnits_take", [ nE, sE ] -> Just { fn: "purust_core::str_cu_take_slice", nE, sE }
                                                    Just "Data_String_CodeUnits_drop", [ nE, sE ] -> Just { fn: "purust_core::str_cu_drop_slice", nE, sE }
                                                    _, _ -> Nothing
                                                  NeutralExpr (UncurriedApp cFn cArgs) -> case directCallName currentMod cFn, cArgs of
                                                    Just "Data_String_CodeUnits_take", [ nE, sE ] -> Just { fn: "purust_core::str_cu_take_slice", nE, sE }
                                                    Just "Data_String_CodeUnits_drop", [ nE, sE ] -> Just { fn: "purust_core::str_cu_drop_slice", nE, sE }
                                                    _, _ -> Nothing
                                                  _ -> Nothing
                                                tcoParams = case mbLoop of
                                                  Just l | l.tco -> Set.fromFoldable l.params
                                                  _ -> Set.empty
                                                capturedByClosure target = goC
                                                  where
                                                  goC e =
                                                    if not (Set.member target (freeVariables e)) then false
                                                    else if isEffectNode e then true
                                                    else case stripCodegenWrappers e of
                                                      NeutralExpr (App aFn aArgs) ->
                                                        case arrayIntrinsicCall currentMod false aFn (NonEmptyArray.toArray aArgs) of
                                                          Just (MapArray { fn: fE, arr: arE }) -> goC arE || fromMaybe true (map (\(Tuple _ b) -> goC b) (extractDirectAbsParams 1 fE))
                                                          Just (FilterArray { pred: fE, arr: arE }) -> goC arE || fromMaybe true (map (\(Tuple _ b) -> goC b) (extractDirectAbsParams 1 fE))
                                                          Just (MapMaybeArray { fn: fE, arr: arE }) -> goC arE || fromMaybe true (map (\(Tuple _ b) -> goC b) (extractDirectAbsParams 1 fE))
                                                          Just (ArrayBindArray { fn: fE, arr: arE }) -> goC arE || fromMaybe true (map (\(Tuple _ b) -> goC b) (extractDirectAbsParams 1 fE))
                                                          Just (FoldArray { fn: fE, init: iE, arr: arE }) -> goC iE || goC arE || fromMaybe true (map (\(Tuple _ b) -> goC b) (extractFoldStep2 fE))
                                                          Just (FoldWithIndexArray { fn: fE, init: iE, arr: arE }) -> goC iE || goC arE || fromMaybe true (map (\(Tuple _ b) -> goC b) (extractAbsParams 3 fE))
                                                          _ -> goC aFn || Array.any goC (NonEmptyArray.toArray aArgs)
                                                      NeutralExpr (UncurriedApp aFn aArgs) ->
                                                        case arrayIntrinsicCall currentMod false aFn aArgs of
                                                          Just (MapArray { fn: fE, arr: arE }) -> goC arE || fromMaybe true (map (\(Tuple _ b) -> goC b) (extractDirectAbsParams 1 fE))
                                                          Just (FilterArray { pred: fE, arr: arE }) -> goC arE || fromMaybe true (map (\(Tuple _ b) -> goC b) (extractDirectAbsParams 1 fE))
                                                          Just (MapMaybeArray { fn: fE, arr: arE }) -> goC arE || fromMaybe true (map (\(Tuple _ b) -> goC b) (extractDirectAbsParams 1 fE))
                                                          Just (ArrayBindArray { fn: fE, arr: arE }) -> goC arE || fromMaybe true (map (\(Tuple _ b) -> goC b) (extractDirectAbsParams 1 fE))
                                                          Just (FoldArray { fn: fE, init: iE, arr: arE }) -> goC iE || goC arE || fromMaybe true (map (\(Tuple _ b) -> goC b) (extractFoldStep2 fE))
                                                          Just (FoldWithIndexArray { fn: fE, init: iE, arr: arE }) -> goC iE || goC arE || fromMaybe true (map (\(Tuple _ b) -> goC b) (extractAbsParams 3 fE))
                                                          _ -> goC aFn || Array.any goC aArgs
                                                      NeutralExpr (Abs _ _) -> true
                                                      NeutralExpr (UncurriedAbs _ _) -> true
                                                      NeutralExpr (UncurriedEffectAbs _ _) -> true
                                                      NeutralExpr (LetRec _ _ _) -> true
                                                      _ -> Array.any goC (exprChildren e)
                                            in do
                                              cs <- matchCu val
                                              sNm <- localVarName cs.sE
                                              guard (sNm /= name)
                                              let sIsBorrowed = Set.member sNm reuseContext.borrowedStrVars
                                                  sIsStackStr = Set.member sNm reuseContext.stackStrVars
                                                  sIsOwnedStr = map unwrapType (Map.lookup sNm bound) == Just String
                                              guard (sIsBorrowed || sIsStackStr || sIsOwnedStr)
                                              guard (not (Set.member sNm tcoParams))
                                              guard (not (Set.member sNm (boundNames body)))
                                              guard (not (capturedByClosure name body))
                                              pure { fn: cs.fn, nE: cs.nE, sNm, sRef: if sIsBorrowed then sNm else sNm <> ".as_str()" }
                                          mbStackStr =
                                            if isJust mbCuSliceBorrow || not (Set.member name bodyVars) then Nothing
                                            else if shouldUseStackStr currentMod aritiesMap reuseContext.strBorrowFns name body then
                                              tryEmitStackStrAppend emitExpr renames valueEnums currentMod allZeroArity boxCtx (argLoopContext mbLoop) aritiesMap globalClassFields bound aliveForVal val
                                            else Nothing
                                        in case mbCuSliceBorrow, mbStackStr of
                                          Just cs, _ ->
                                            let nAlive = Set.insert cs.sNm aliveForVal
                                                nRaw = emitExpr renames valueEnums currentMod allZeroArity boxCtx (argLoopContext mbLoop) aritiesMap globalClassFields bound nAlive false cs.nE
                                                nTy = inferTypeExpr currentMod aritiesMap globalClassFields bound cs.nE
                                                nCode = boxUnbox renames valueEnums globalClassFields currentMod Int nTy nRaw
                                                nextReuse = reuseContext { borrowedStrVars = Set.insert name reuseContext.borrowedStrVars, stackStrVars = Set.delete name reuseContext.stackStrVars, knownAsciiStrVars = Map.delete name reuseContext.knownAsciiStrVars, unboxedVars = Map.delete name reuseContext.unboxedVars }
                                                bodyAlive = Set.insert cs.sNm alive
                                            in "{\n    let mut " <> name <> ": &str = " <> cs.fn <> "(" <> nCode <> ", " <> cs.sRef <> ");\n    " <>
                                               emitExpr renames valueEnums currentMod allZeroArity nextReuse newMbLoop aritiesMap globalClassFields (Map.insert name String bound) bodyAlive inEffectBlock body <> "\n}"
                                          Nothing, Just ssCode ->
                                            let nextReuse = reuseContext { stackStrVars = Set.insert name reuseContext.stackStrVars, borrowedStrVars = Set.delete name reuseContext.borrowedStrVars, knownAsciiStrVars = Map.delete name reuseContext.knownAsciiStrVars, unboxedVars = Map.delete name reuseContext.unboxedVars }
                                            in "{\n    let mut " <> name <> " = " <> ssCode <> ";\n    " <>
                                               emitExpr renames valueEnums currentMod allZeroArity nextReuse newMbLoop aritiesMap globalClassFields (Map.insert name String bound) alive inEffectBlock body <> "\n}"
                                          Nothing, Nothing ->
                                            if not (Set.member name bodyVars) && isDeadPureNullary val then
                                              emitExpr renames valueEnums currentMod allZeroArity reuseContext newMbLoop aritiesMap globalClassFields bound alive inEffectBlock body
                                            else if isJust reuseContext.targetUnboxedRet && localVarName body == Just name then
                                              emitExpr renames valueEnums currentMod allZeroArity reuseContext newMbLoop aritiesMap globalClassFields bound alive inEffectBlock val
                                            else
                                              let bodyReuse =
                                                    if Set.member name reuseContext.borrowedStrVars
                                                      || Set.member name reuseContext.stackStrVars
                                                      || Set.member name reuseContext.borrowedAdtVars
                                                      || Set.member name reuseContext.borrowedRcAdtVars
                                                      || Set.member name reuseContext.borrowedRefValVars
                                                      || Map.member name reuseContext.borrowedTupleVars
                                                      || Map.member name reuseContext.borrowedFlagTupleVars
                                                      || Map.member name reuseContext.flatMapVars
                                                      || Map.member name reuseContext.linearLoopMaps
                                                      || Map.member name reuseContext.stackListParams
                                                      || Map.member name reuseContext.twoListQueues
                                                      || Map.member name reuseContext.unboxedVars
                                                      || Map.member name reuseContext.intRefVars
                                                      || Map.member name reuseContext.intSTArrVars
                                                      || Map.member name reuseContext.intArraySliceVars
                                                      || Map.member name reuseContext.numArraySliceVars
                                                      || Map.member name reuseContext.boxedArraySliceVars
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
                                                      || (isJust reuseContext.altFailJoin && isNothing newMbLoop) then
                                                      let valFvsForDead = Set.insert name (freeVariables val)
                                                      in reuseContext
                                                        { borrowedStrVars = Set.delete name reuseContext.borrowedStrVars
                                                        , stackStrVars = Set.delete name reuseContext.stackStrVars
                                                        , knownAsciiStrVars = Map.delete name reuseContext.knownAsciiStrVars
                                                        , borrowedAdtVars = Set.delete name reuseContext.borrowedAdtVars
                                                        , borrowedRcAdtVars = Set.delete name reuseContext.borrowedRcAdtVars
                                                        , borrowedRefValVars = Set.delete name reuseContext.borrowedRefValVars
                                                        , borrowedTupleVars = Map.delete name reuseContext.borrowedTupleVars
                                                        , borrowedFlagTupleVars = Map.delete name reuseContext.borrowedFlagTupleVars
                                                        , flatMapVars = Map.delete name reuseContext.flatMapVars
                                                        , linearLoopMaps = Map.delete name reuseContext.linearLoopMaps
                                                        , stackListParams = Map.delete name reuseContext.stackListParams
                                                        , twoListQueues = Map.delete name reuseContext.twoListQueues
                                                        , unboxedVars = Map.delete name reuseContext.unboxedVars
                                                        , intRefVars = Map.delete name reuseContext.intRefVars
                                                        , intSTArrVars = Map.delete name reuseContext.intSTArrVars
                                                        , intArraySliceVars = Map.delete name reuseContext.intArraySliceVars
                                                        , int32SliceVars = Set.delete name reuseContext.int32SliceVars
                                                        , numArraySliceVars = Map.delete name reuseContext.numArraySliceVars
                                                        , boxedArraySliceVars = Map.delete name reuseContext.boxedArraySliceVars
                                                        , adtArraySliceVars = Map.delete name reuseContext.adtArraySliceVars
                                                        , countedLoopBounds = reuseContext.countedLoopBounds >>= \clb ->
                                                            if name == clb.idxVar then Nothing
                                                            else
                                                              let cleanInv = Set.delete name clb.invariantIntVars
                                                                  cleanAliases = Map.filter (\co -> co.base /= Just name) (Map.delete name clb.idxAliases)
                                                              in case resolveCountedOffset clb val of
                                                                Just co | co.base /= Just name -> Just (clb { invariantIntVars = cleanInv, idxAliases = Map.insert name co cleanAliases })
                                                                _ -> Just (clb { invariantIntVars = cleanInv, idxAliases = cleanAliases })
                                                        , downcastAdtVars = Map.delete name reuseContext.downcastAdtVars
                                                        , downcastMaybeAdtVars = Map.delete name reuseContext.downcastMaybeAdtVars
                                                        , hoistedCtorFields = Map.filter (\hf -> hf.baseVar /= name) reuseContext.hoistedCtorFields
                                                        , scalarizedRecExitVars = Map.delete name reuseContext.scalarizedRecExitVars
                                                        , hoParamVars = Map.delete name reuseContext.hoParamVars
                                                        , knownValPayloadTys = Map.delete name reuseContext.knownValPayloadTys
                                                        , localDirectFns = Map.filter (\lf -> not (Array.elem name lf.captures)) (Map.delete name reuseContext.localDirectFns)
                                                        , stWorkerSpecs = Map.filter (\sw -> not (Array.elem name sw.captures)) (Map.delete name reuseContext.stWorkerSpecs)
                                                        , deadCellCandidates = Map.filter (\nm -> not (Set.member nm valFvsForDead)) reuseContext.deadCellCandidates
                                                        , provenIntCtorVars = Map.filter (\p -> not (Set.member p.varName valFvsForDead)) reuseContext.provenIntCtorVars
                                                        , loopAlwaysOkCtor = Map.delete name reuseContext.loopAlwaysOkCtor
                                                        , altFailJoin = if isNothing newMbLoop then Nothing else reuseContext.altFailJoin
                                                        }
                                                    else reuseContext
                                                  mbUnboxedVal = if varUsesTagOrField name body
                                                    then detectUnboxedLetKind valueEnums currentMod reuseContext aritiesMap globalClassFields bound val
                                                    else case stripCodegenWrappers val of
                                                      NeutralExpr (CtorSaturated (Qualified mbMod _) _ _ (Ident cn) [ Tuple _ _, Tuple _ _ ])
                                                        | (mbMod == Just (ModuleName "Data.Tuple") || (isNothing mbMod && currentMod == "Data_Tuple"))
                                                        , sanitizeIdent cn == "Tuple"
                                                        , Map.member "Data_Map_Internal_Node" aritiesMap
                                                        , varUsedOnlyAsOrdTupleIntIntKey currentMod reuseContext.localOrdKinds name body ->
                                                            Just (UnboxedTuple Int Int)
                                                      _ -> Nothing
                                              in case mbUnboxedVal of
                                            Just uk ->
                                              let Tuple optPre optValCode = case uk, matchFusedOptCall currentMod val of
                                                    UnboxedMaybe Int, Just (OptArrayIndex arrExpr idxExpr)
                                                      | Just arrNm <- localVarName arrExpr
                                                      , Just sv <- Map.lookup arrNm reuseContext.intArraySliceVars ->
                                                          let isI32 = Set.member arrNm reuseContext.int32SliceVars
                                                              proven = do
                                                                clb <- reuseContext.countedLoopBounds
                                                                ps <- Map.lookup arrNm clb.provenIntSlices
                                                                co <- resolveCountedOffset clb idxExpr
                                                                if co.base == ps.base && co.off >= ps.minOff && co.off <= ps.maxOff then
                                                                  let elem = ps.sliceVar <> "[" <> countedUsizeExpr clb co.off <> "]"
                                                                  in Just ("std::option::Option::Some(" <> (if isI32 then "(" <> elem <> " as i64)" else elem) <> ")")
                                                                else Nothing
                                                          in case proven of
                                                            Just direct -> Tuple "" direct
                                                            Nothing ->
                                                              let idxRaw = emitExpr renames valueEnums currentMod allZeroArity boxCtx (argLoopContext mbLoop) aritiesMap globalClassFields bound aliveForVal false idxExpr
                                                                  idxCode = boxUnbox renames valueEnums globalClassFields currentMod Int (inferTypeExpr currentMod aritiesMap globalClassFields bound idxExpr) idxRaw
                                                                  getSfx = if isI32 then ".copied().map(|__x| __x as i64)" else ".copied()"
                                                              in Tuple "" ("{ let __ia_i: i64 = " <> idxCode <> "; if __ia_i >= 0 { " <> sv <> ".get(__ia_i as usize)" <> getSfx <> " } else { std::option::Option::None } }")
                                                    UnboxedMaybe Number, Just (OptArrayIndex arrExpr idxExpr)
                                                      | Just arrNm <- localVarName arrExpr
                                                      , Just sv <- Map.lookup arrNm reuseContext.numArraySliceVars ->
                                                          let proven = do
                                                                clb <- reuseContext.countedLoopBounds
                                                                ps <- Map.lookup arrNm clb.provenNumSlices
                                                                co <- resolveCountedOffset clb idxExpr
                                                                if co.base == ps.base && co.off >= ps.minOff && co.off <= ps.maxOff then
                                                                  Just ("std::option::Option::Some(" <> ps.sliceVar <> "[" <> countedUsizeExpr clb co.off <> "])")
                                                                else Nothing
                                                          in case proven of
                                                            Just direct -> Tuple "" direct
                                                            Nothing ->
                                                              let idxRaw = emitExpr renames valueEnums currentMod allZeroArity boxCtx (argLoopContext mbLoop) aritiesMap globalClassFields bound aliveForVal false idxExpr
                                                                  idxCode = boxUnbox renames valueEnums globalClassFields currentMod Int (inferTypeExpr currentMod aritiesMap globalClassFields bound idxExpr) idxRaw
                                                              in Tuple "" ("{ let __na_i: i64 = " <> idxCode <> "; if __na_i >= 0 { " <> sv <> ".get(__na_i as usize).copied() } else { std::option::Option::None } }")
                                                    UnboxedMaybeRef, Just (OptArrayIndex arrExpr idxExpr)
                                                      | Just arrNm <- localVarName arrExpr
                                                      , Just sv <- Map.lookup arrNm reuseContext.boxedArraySliceVars ->
                                                          let idxRaw = emitExpr renames valueEnums currentMod allZeroArity boxCtx (argLoopContext mbLoop) aritiesMap globalClassFields bound aliveForVal false idxExpr
                                                              idxCode = boxUnbox renames valueEnums globalClassFields currentMod Int (inferTypeExpr currentMod aritiesMap globalClassFields bound idxExpr) idxRaw
                                                          in Tuple "" ("{ let __ba_i: i64 = " <> idxCode <> "; if __ba_i >= 0 { " <> sv <> ".get(__ba_i as usize) } else { std::option::Option::None } }")
                                                    UnboxedMaybeAdtRef _, Just (OptArrayIndex arrExpr idxExpr)
                                                      | Just arrNm <- localVarName arrExpr
                                                      , Just ai <- Map.lookup arrNm reuseContext.adtArraySliceVars ->
                                                          let idxRaw = emitExpr renames valueEnums currentMod allZeroArity boxCtx (argLoopContext mbLoop) aritiesMap globalClassFields bound aliveForVal false idxExpr
                                                              idxCode = boxUnbox renames valueEnums globalClassFields currentMod Int (inferTypeExpr currentMod aritiesMap globalClassFields bound idxExpr) idxRaw
                                                              getExpr = if ai.isScalarAdt then ai.sliceVar <> ".get(__ba_i as usize)" else ai.sliceVar <> ".get(__ba_i as usize).copied()"
                                                          in Tuple "" ("{ let __ba_i: i64 = " <> idxCode <> "; if __ba_i >= 0 { " <> getExpr <> " } else { std::option::Option::None } }")
                                                    UnboxedMaybe _, Just optCall ->
                                                      emitFusedOptExpr emitExpr renames valueEnums currentMod allZeroArity boxCtx (argLoopContext mbLoop) aritiesMap globalClassFields bound aliveForVal optCall
                                                    _, _ ->
                                                      Tuple "" (emitExpr renames valueEnums currentMod allZeroArity (boxCtx { targetUnboxedRet = Just uk }) (argLoopContext mbLoop) aritiesMap globalClassFields bound aliveForVal false val)
                                              in "{\n" <>
                                                 "    " <> optPre <> "let mut " <> name <> ": " <> unboxedRetRustType valueEnums currentMod uk <> " = " <> optValCode <> ";\n" <>
                                                 deadCode <>
                                                 "    " <> emitExpr renames valueEnums currentMod allZeroArity (bodyReuse { unboxedVars = Map.insert name uk bodyReuse.unboxedVars }) newMbLoop aritiesMap globalClassFields newBound alive inEffectBlock body <> "\n" <>
                                                 "}"
                                            Nothing ->
                                              let mbUnboxedField =
                                                    if not (Set.member name bodyVars) then Nothing
                                                    else do
                                                      fTy <- matchUnboxedVarAccess currentMod reuseContext.unboxedVars val >>= unboxedAccessFieldTy
                                                      guard (unwrapType fTy /= Any)
                                                      uCode <- emitUnboxedVarAs renames valueEnums currentMod globalClassFields reuseContext.unboxedVars aliveForVal fTy val
                                                      pure { fTy, uCode }
                                              in case mbUnboxedField of
                                                Just { fTy, uCode } ->
                                                  let refinedBound = Map.insert name fTy bound
                                                      origBodyTy = inferTypeExpr currentMod aritiesMap globalClassFields newBound body
                                                      refinedBodyTy = inferTypeExpr currentMod aritiesMap globalClassFields refinedBound body
                                                      rawBody = emitExpr renames valueEnums currentMod allZeroArity bodyReuse newMbLoop aritiesMap globalClassFields refinedBound alive inEffectBlock body
                                                      finalBody =
                                                        if inEffectBlock || isJust reuseContext.targetUnboxedRet || isJust reuseContext.altFailJoin || continuesLoop currentMod newMbLoop body || alwaysDiverges body
                                                          then rawBody
                                                          else boxUnbox renames valueEnums globalClassFields currentMod origBodyTy refinedBodyTy rawBody
                                                  in "{\n" <>
                                                     "    let mut " <> name <> ": " <> codegenExprTypeWithValueEnums valueEnums currentMod true fTy <> " = " <> uCode <> ";\n" <>
                                                     "    " <> finalBody <> "\n" <>
                                                     "}"
                                                Nothing -> case localVarName val of
                                                  Just srcNm
                                                    | Set.member srcNm reuseContext.borrowedRefValVars
                                                    , Set.member name (freeVariables body)
                                                    , onlyBorrowedRefPropUses name body ->
                                                      "{\n" <>
                                                      "    let " <> name <> " = " <> srcNm <> ";\n" <>
                                                      "    " <> emitExpr renames valueEnums currentMod allZeroArity (bodyReuse { borrowedRefValVars = Set.insert name bodyReuse.borrowedRefValVars }) newMbLoop aritiesMap globalClassFields newBound alive inEffectBlock body <> "\n" <>
                                                      "}"
                                                  _ -> case chainInfo of
                                                    Just chain | Array.length chain.lets >= 2 -> genFlatChain chain
                                                    _ ->
                                                      "{\n" <>
                                                      "    let mut " <> name <> " = " <> emitExpr renames valueEnums currentMod allZeroArity boxCtx (argLoopContext mbLoop) aritiesMap globalClassFields bound aliveForVal false val <> ";\n" <>
                                                      deadCode <>
                                                      "    " <> emitExpr renames valueEnums currentMod allZeroArity bodyReuse newMbLoop aritiesMap globalClassFields newBound alive inEffectBlock body <> "\n" <>
                                                      "}"
                                    Nothing, Just { fields, reused } ->
                                      let takenReuse = reuseContext { deadCellCandidates = Map.filter (_ /= fields.source) reuseContext.deadCellCandidates }
                                      in "{ let mut " <> fields.source <> " = " <> fields.source <> "; " <>
                                      "let _taken = std::rc::Rc::get_mut(&mut " <> fields.source <> ").and_then(|node| node.__purust_take()); " <>
                                      "match _taken { std::option::Option::Some(" <> ownedFieldsPattern fields <> ") => " <>
                                      emitExpr renames valueEnums currentMod allZeroArity takenReuse mbLoop aritiesMap globalClassFields (bindOwnedFields fields bound) alive inEffectBlock reused <>
                                      ", std::option::Option::None => " <>
                                      emitExpr renames valueEnums currentMod allZeroArity takenReuse mbLoop aritiesMap globalClassFields bound (Set.insert fields.source alive) inEffectBlock expr <>
                                      ", _ => unreachable!() } }"
