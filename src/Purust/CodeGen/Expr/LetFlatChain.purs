-- | Flat let-chain collapsing and fused let-binding emitters (flat maps, list folds, queue pops, alt-join TCO).
module Purust.CodeGen.Expr.LetFlatChain
  ( matchDeferredDirectEffLet
  , matchScalarRecFoldLet
  , tryEmitFlatLetChain
  , tryEmitFlatMapLet
  , tryEmitFusedListOrScalarRecLet
  , tryEmitTwoListPopLet
  , tryEmitAltJoinTco
  ) where

import Prelude
import Control.Alternative (guard)
import Data.Array as Array
import Data.Array.NonEmpty as NonEmptyArray
import Data.Either (Either(..))
import Data.Map as Map
import Data.Maybe (Maybe(..), isJust, isNothing, maybe)
import Data.Newtype (unwrap)
import Data.Set as Set
import Data.Tuple (Tuple(..))
import PureScript.Backend.Optimizer.CoreFn (ExprType(..), Ident(..), Literal(..), Prop(..))
import PureScript.Backend.Optimizer.Semantics (NeutralExpr(..))
import PureScript.Backend.Optimizer.Syntax (BackendAccessor(..), BackendSyntax(..), Level, Pair(..))
import PureScript.Backend.Optimizer.Syntax as Syn
import Purust.Analysis.OwnedFields (projectionChain)
import Purust.CodeGen.Array.Analysis (inlineEffectLetWith)
import Purust.CodeGen.Effect.Emit (emitTailRecEffect)
import Purust.CodeGen.Expr.LetFusedBranches (matchRegexMatchVal, matchSplitFoldLet, matchUnconsVal)
import Purust.CodeGen.Expr.LetMapLookup (isMapFindMinMaxExpr, isMapLookupExpr)
import Purust.CodeGen.Ir.Analysis (argLoopContext, continuesLoop, extractFusedPeekBranch, extractFusedPeekBranchGuarded, extractFusedPeekLet, extractTailRecCallback, matchFusedOptCall, matchUnboxedVarAccess, resolveAffineOffset, resolveBoundedRoIdx, resolveCountedOffset, stripEffectWrappers, tailRecEffectCall, unboxedAccessFieldTy)
import Purust.CodeGen.Ir.Core (alwaysDiverges, annotateScopedResult, checkAltJoinTree, inferTypeExpr, isDeadPureNullary, matchAltJoinBody, shadowReuseVars)
import Purust.CodeGen.Ir.Simplify (inlineLocalCtorHelperLet, inlineSingleStateTraverseLet, inlineSingleUseLazyLet, inlineVirtualRecordLet)
import Purust.CodeGen.List.Analysis (matchTwoListPopLet)
import Purust.CodeGen.List.Emit (emitListCallWithTransforms)
import Purust.CodeGen.Loop.Analysis (detectUnboxedLetKind, extractFusedRegexMatchFirstLenBranch)
import Purust.CodeGen.Loop.TcoRecordParam (matchTcoRecValCall)
import Purust.CodeGen.Map.Analysis (matchFlatMapLet)
import Purust.CodeGen.Map.Emit (emitFlatMapProducer, emitScalarizedFoldRecordLet)
import Purust.CodeGen.TypeRepr (arrayIntrinsicCall, boxUnbox, directCallName, exprChildren, exprMentionsVar, extractFusedUnconsBranch, freeVariables, inlineCtorBranchLet, inlineJoinThunk, inlinePartialAppLet, localIdentOf, localVarName, sanitizeIdent, stripCodegenWrappers, unwrapType)
import Purust.CodeGen.Types (ArrayIntrinsic(..), ExprCtx, LoopContext, QueueElemKind(..), UnboxedRetKind(..))
import Purust.ListIntrinsics (ListCall(..))
import Purust.ListIntrinsics as ListIntrinsics
import Purust.Opt.LocalSTArrayOpt (inlineReplicateIntoThawLet)

onlyUsedAsEffectBindVal :: String -> NeutralExpr -> Boolean
onlyUsedAsEffectBindVal target rootE = Set.member target (freeVariables rootE) && go rootE
  where
  go e = case stripCodegenWrappers e of
    NeutralExpr (EffectBind mbEbId ebLvl ebVal ebCont) ->
      let valOk = localVarName (stripEffectWrappers ebVal) == Just target || go ebVal
          contOk = localIdentOf mbEbId ebLvl == target || go ebCont
      in valOk && contOk
    NeutralExpr (EffectPure inner) -> go inner
    NeutralExpr (EffectDefer inner) -> go inner
    NeutralExpr (Let mbL lLvl lVal lBody) -> go lVal && (localIdentOf mbL lLvl == target || go lBody)
    NeutralExpr (LetRec _ bs lBody) ->
      let names = map (\(Tuple (Ident n) _) -> sanitizeIdent n) (NonEmptyArray.toArray bs)
      in Array.elem target names || (Array.all (\(Tuple _ v) -> go v) (NonEmptyArray.toArray bs) && go lBody)
    NeutralExpr (Branch bs def) ->
      Array.all (\(Pair c b) -> not (Set.member target (freeVariables c)) && go b) (NonEmptyArray.toArray bs) && go def
    NeutralExpr (Local _ _) -> localVarName e /= Just target
    other -> not (Set.member target (freeVariables other))

matchDeferredDirectEffLet
  :: ExprCtx -> String -> NeutralExpr -> NeutralExpr
  -> Maybe { effInfo :: { effName :: String, argTypes :: Array ExprType, isST :: Boolean, intRefParam :: Maybe { paramIdx :: Int, isST :: Boolean }, tailRecSpec :: Maybe { params :: Array String, body :: NeutralExpr }, inlineSpec :: Maybe { params :: Array String, body :: NeutralExpr } }, args :: Array NeutralExpr }
matchDeferredDirectEffLet { currentMod, reuseContext } cName cVal cBody =
  if isJust reuseContext.targetUnboxedRet || isJust reuseContext.altFailJoin then Nothing
  else case stripCodegenWrappers cVal of
    NeutralExpr (App dFn dArgs) ->
      let dArgsArr = NonEmptyArray.toArray dArgs
      in do
        fnNm <- directCallName currentMod dFn
        effInfo <- Map.lookup fnNm reuseContext.directEffFns
        guard (Array.length dArgsArr == Array.length effInfo.argTypes && onlyUsedAsEffectBindVal cName cBody)
        pure { effInfo, args: dArgsArr }
    _ -> Nothing

matchScalarRecFoldLet :: String -> String -> NeutralExpr -> NeutralExpr -> Maybe { isRight :: Boolean, fn :: NeutralExpr, init :: NeutralExpr, arr :: NeutralExpr }
matchScalarRecFoldLet currentMod cName cVal cBody =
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
      NeutralExpr (Lit (LitRecord initProps)) | Array.length initProps >= 1 && Array.length initProps <= 8 ->
        let keys = Set.fromFoldable (map (\(Prop k _) -> k) initProps)
            onlyReadsRecProps e@(NeutralExpr syn') = case syn' of
              Typed _ inner -> onlyReadsRecProps inner
              Syn.TypeApp inner _ -> onlyReadsRecProps inner
              Accessor base (GetProp k) | localVarName base == Just cName -> Set.member k keys
              Local mbId' lvl' -> localIdentOf mbId' lvl' /= cName
              Let mbId' lvl' v b -> onlyReadsRecProps v && (localIdentOf mbId' lvl' == cName || onlyReadsRecProps b)
              EffectBind mbId' lvl' v b -> onlyReadsRecProps v && (localIdentOf mbId' lvl' == cName || onlyReadsRecProps b)
              Abs ps b -> Array.any (\(Tuple m l) -> localIdentOf m l == cName) (NonEmptyArray.toArray ps) || onlyReadsRecProps b
              UncurriedAbs ps b -> Array.any (\(Tuple m l) -> localIdentOf m l == cName) ps || onlyReadsRecProps b
              UncurriedEffectAbs ps b -> Array.any (\(Tuple m l) -> localIdentOf m l == cName) ps || onlyReadsRecProps b
              LetRec _ bs b ->
                Array.any (\(Tuple (Ident n) _) -> sanitizeIdent n == cName) (NonEmptyArray.toArray bs)
                  || (Array.all (\(Tuple _ v) -> onlyReadsRecProps v) (NonEmptyArray.toArray bs) && onlyReadsRecProps b)
              _ -> Array.all onlyReadsRecProps (exprChildren e)
        in if exprMentionsVar cName cBody && onlyReadsRecProps cBody then Just fSpec else Nothing
      _ -> Nothing
    Nothing -> Nothing

-- | Emit consecutive plain lets as a single Rust block so rustc does not overflow
-- | its parser stack on deep effect sequences and dictionary cascades.
tryEmitFlatLetChain :: ExprCtx -> Map.Map String ExprType -> Maybe String
tryEmitFlatLetChain ctx@{ emitExpr, renames, valueEnums, currentMod, allZeroArity, reuseContext, boxCtx, mbLoop, aritiesMap, globalClassFields, bound, alive, inEffectBlock, expr } newBound =
  let
    isFusableOptLet cName cVal cBody = case matchFusedOptCall currentMod cVal of
      Nothing -> false
      Just _ ->
        let fv = "__purust_opt_" <> cName
        in isJust (extractFusedPeekBranchGuarded cName fv cBody) || case stripCodegenWrappers cBody of
          NeutralExpr (Let _ _ nextVal nextBody) ->
            not (Set.member cName (freeVariables nextBody)) && isJust (extractFusedPeekBranchGuarded cName fv nextVal)
          _ -> false
    isFusableUnconsLet cName cVal cBody = case matchUnconsVal currentMod cVal of
      Nothing -> false
      Just _ -> isJust (extractFusedUnconsBranch cName ("__purust_uc_h_" <> cName) ("__purust_uc_t_" <> cName) cBody)
    isFusableRegexMatchLenLet cName cVal cBody = case matchRegexMatchVal currentMod cVal of
      Nothing -> false
      Just _ -> isJust (extractFusedRegexMatchFirstLenBranch currentMod cName ("__purust_re_len_" <> cName) cBody)
    outerScopedTy :: NeutralExpr -> Maybe ExprType
    outerScopedTy (NeutralExpr (Syn.TypeApp inner _)) = outerScopedTy inner
    outerScopedTy (NeutralExpr (Typed ty _)) =
      if unwrapType ty /= Any then Just ty else Nothing
    outerScopedTy _ = Nothing
    collectLetChain mbTy acc e =
      if isJust reuseContext.targetUnboxedRet || isJust reuseContext.altFailJoin || isJust reuseContext.activeArena then Nothing
      else
        let effTy = case mbTy of
              Just _ -> mbTy
              Nothing -> outerScopedTy e
        in case stripCodegenWrappers e of
          NeutralExpr (Let chainIdent chainLevel chainValue chainBody)
            | Array.null (projectionChain chainValue)
            , cName <- localIdentOf chainIdent chainLevel
            , not (inEffectBlock && isJust (inlineEffectLetWith reuseContext currentMod cName chainValue chainBody))
            , not (inEffectBlock && isJust (inlineReplicateIntoThawLet currentMod cName chainValue chainBody))
            , isNothing (matchDeferredDirectEffLet ctx cName chainValue chainBody)
            , isNothing (inlineJoinThunk cName chainValue chainBody)
            , isNothing (inlinePartialAppLet currentMod aritiesMap cName chainValue chainBody)
            , isNothing (inlineSingleStateTraverseLet currentMod reuseContext cName chainValue chainBody)
            , isNothing (inlineVirtualRecordLet currentMod cName chainValue chainBody)
            , isNothing (inlineSingleUseLazyLet currentMod cName chainValue chainBody)
            , isNothing (inlineLocalCtorHelperLet currentMod reuseContext.localCtorHelpers cName chainIdent chainLevel chainValue chainBody)
            , isNothing (matchTwoListPopLet currentMod reuseContext.localCtorHelpers reuseContext.twoListQueues cName chainValue chainBody)
            , isNothing (inlineCtorBranchLet cName chainIdent chainLevel chainValue chainBody)
            , not (not inEffectBlock && maybe false (\l -> l.tco && l.name /= cName && isJust (matchAltJoinBody currentMod cName chainBody)) mbLoop)
            , not (isMapLookupExpr ctx chainValue && (isJust (extractFusedPeekBranch cName ("__purust_mlookup_" <> cName) chainBody) || isJust (extractFusedPeekLet cName ("__purust_mlookup_" <> cName) chainBody)))
            , not (isMapFindMinMaxExpr ctx chainValue && isJust (extractFusedPeekBranch cName ("__purust_fmm_" <> cName) chainBody))
            , not (isFusableOptLet cName chainValue chainBody)
            , not (isFusableUnconsLet cName chainValue chainBody)
            , not (isFusableRegexMatchLenLet cName chainValue chainBody)
            , isNothing (matchSplitFoldLet ctx newBound cName chainValue chainBody)
            , isNothing (matchScalarRecFoldLet currentMod cName chainValue chainBody)
            , isNothing (matchFlatMapLet currentMod reuseContext aritiesMap cName chainValue chainBody)
            , isNothing (matchTcoRecValCall currentMod reuseContext.tcoRecValFns chainValue)
            , isNothing (detectUnboxedLetKind valueEnums currentMod reuseContext aritiesMap globalClassFields bound chainValue)
            , isNothing (matchUnboxedVarAccess currentMod reuseContext.unboxedVars chainValue >>= unboxedAccessFieldTy >>= \t -> if unwrapType t /= Any then Just t else Nothing)
            , not (Map.member cName reuseContext.unboxedVars)
            , isNothing (reuseContext.countedLoopBounds >>= \clb -> resolveCountedOffset clb chainValue)
            , isNothing (reuseContext.countedLoopBounds >>= \clb -> resolveBoundedRoIdx clb chainValue)
            , not (maybe false (\clb -> Set.member cName clb.boundedRoVars) reuseContext.countedLoopBounds)
            , isNothing (reuseContext.countedLoopBounds >>= \clb -> resolveAffineOffset currentMod clb chainValue)
            , not (not (Set.member cName (freeVariables chainBody)) && isDeadPureNullary chainValue)
            , not (maybe false (\v -> Set.member v reuseContext.borrowedStrVars || Set.member v reuseContext.borrowedAdtVars || Set.member v reuseContext.borrowedRefValVars || Map.member v reuseContext.intSTArrVars) (localVarName chainValue)) ->
                let entry = { ident: chainIdent, level: chainLevel, value: chainValue, body: chainBody }
                in case stripCodegenWrappers chainBody of
                  NeutralExpr (Let _ _ _ _) -> collectLetChain effTy (Array.snoc acc entry) chainBody
                  _ ->
                    let finalBody = case effTy of
                          Just ty -> annotateScopedResult ty chainBody
                          Nothing -> chainBody
                    in Just { lets: Array.snoc acc entry, body: finalBody, scopedTy: effTy }
          _ -> Nothing
    genFlatChain chain =
      let lastInlined = Array.last chain.lets >>= \lastLet ->
            let lastName = localIdentOf lastLet.ident lastLet.level
            in case stripCodegenWrappers chain.body of
              NeutralExpr (App fn args)
                | inEffectBlock || isNothing chain.scopedTy
                , Just trCall <- tailRecEffectCall currentMod fn (NonEmptyArray.toArray args)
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
          step st chainLet =
            let chainName = localIdentOf chainLet.ident chainLet.level
                chainBodyVars = freeVariables chainLet.body
                chainValCode = emitExpr renames valueEnums currentMod allZeroArity st.boxReuse (argLoopContext st.mbLoop) aritiesMap globalClassFields st.bound (Set.union alive chainBodyVars) false chainLet.value
                chainValTy = inferTypeExpr currentMod aritiesMap globalClassFields st.bound chainLet.value
                chainDead = if Set.member chainName chainBodyVars then "" else "    drop(" <> chainName <> ");\n"
                chainMbLoop = case st.mbLoop of
                  Just l | l.name == chainName -> Nothing
                  _ -> st.mbLoop
                nextReuse = shadowReuseVars [ chainName ] st.reuse
                nextBoxReuse = shadowReuseVars [ chainName ] st.boxReuse
            in { code: st.code <> "    let mut " <> chainName <> " = " <> chainValCode <> ";\n" <> chainDead, bound: Map.insert chainName chainValTy st.bound, mbLoop: chainMbLoop, reuse: nextReuse, boxReuse: nextBoxReuse }
          initStep = { code: "", bound, mbLoop, reuse: reuseContext, boxReuse: boxCtx }
          chainBodyReuse baseReuse letsToFilter =
            if Map.isEmpty baseReuse.deadCellCandidates then baseReuse
            else
              let killed = Array.foldl (\acc cl -> Set.insert (localIdentOf cl.ident cl.level) (Set.union acc (freeVariables cl.value))) Set.empty letsToFilter
              in baseReuse { deadCellCandidates = Map.filter (\nm -> not (Set.member nm killed)) baseReuse.deadCellCandidates }
      in case lastInlined of
        Just (Left info) ->
          let folded = Array.foldl step initStep info.prefix
          in case extractTailRecCallback currentMod folded.reuse.directEffFns aritiesMap globalClassFields folded.bound info.callback of
            Just _ ->
              "{\n" <> folded.code <> "    " <> emitTailRecEffect emitExpr renames valueEnums currentMod allZeroArity (folded.reuse { deadCellCandidates = Map.empty }) aritiesMap globalClassFields folded.bound alive inEffectBlock info.callback info.seed <> "\n}"
            Nothing ->
              let foldedAll = Array.foldl step initStep chain.lets
              in "{\n" <> foldedAll.code <> "    " <> emitExpr renames valueEnums currentMod allZeroArity (chainBodyReuse foldedAll.reuse chain.lets) foldedAll.mbLoop aritiesMap globalClassFields foldedAll.bound alive inEffectBlock chain.body <> "\n}"
        Just (Right info) ->
          let folded = Array.foldl step initStep info.prefix
          in "{\n" <> folded.code <> "    " <> emitExpr renames valueEnums currentMod allZeroArity (chainBodyReuse folded.reuse info.prefix) folded.mbLoop aritiesMap globalClassFields folded.bound alive true info.expr <> "\n}"
        Nothing ->
          let folded = Array.foldl step initStep chain.lets
          in "{\n" <> folded.code <> "    " <> emitExpr renames valueEnums currentMod allZeroArity (chainBodyReuse folded.reuse chain.lets) folded.mbLoop aritiesMap globalClassFields folded.bound alive inEffectBlock chain.body <> "\n}"
  in case collectLetChain Nothing [] expr of
    Just chain | Array.length chain.lets >= 2 -> Just (genFlatChain chain)
    _ -> Nothing

tryEmitFlatMapLet :: ExprCtx -> String -> Map.Map String ExprType -> Maybe LoopContext -> Set.Set String -> NeutralExpr -> NeutralExpr -> Maybe String
tryEmitFlatMapLet { emitExpr, renames, valueEnums, currentMod, allZeroArity, reuseContext, boxCtx, mbLoop, aritiesMap, globalClassFields, bound, alive, inEffectBlock } name newBound newMbLoop aliveForVal val body =
  map (\fm ->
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
  ) (matchFlatMapLet currentMod reuseContext aritiesMap name val body)

tryEmitFusedListOrScalarRecLet :: ExprCtx -> String -> Map.Map String ExprType -> Maybe LoopContext -> NeutralExpr -> NeutralExpr -> Maybe String
tryEmitFusedListOrScalarRecLet { emitExpr, renames, valueEnums, currentMod, allZeroArity, reuseContext, boxCtx, mbLoop, aritiesMap, globalClassFields, bound, alive, inEffectBlock } name newBound newMbLoop val body =
  if isJust reuseContext.targetUnboxedRet || isJust reuseContext.targetArrayPush then Nothing
  else
    let hasListTypes = Map.member "Data_List_Types_Cons" aritiesMap
        peeled = ListIntrinsics.peelListTransforms currentMod reuseContext.localListMapAliases reuseContext.localListFilterAliases val
        matchConsumer targetExpr isEffPure = case stripCodegenWrappers targetExpr of
          NeutralExpr (App cFn cArgs) -> case ListIntrinsics.matchListIntrinsicCall currentMod hasListTypes false cFn (NonEmptyArray.toArray cArgs) of
            Just (ListFoldl { foldFn, init, list })
              | localVarName list == Just name && not (Set.member name (freeVariables foldFn)) && not (Set.member name (freeVariables init)) ->
                  Just { call: ListFoldl { foldFn, init, list: peeled.source }, transforms: peeled.transforms, resTy: inferTypeExpr currentMod aritiesMap globalClassFields newBound targetExpr, isEffPure }
            Just (ListFoldlZipReverseSelf { foldFn, init, zipFn, list })
              | localVarName list == Just name && not (Set.member name (freeVariables foldFn)) && not (Set.member name (freeVariables init)) && not (Set.member name (freeVariables zipFn)) ->
                  Just { call: ListFoldlZipReverseSelf { foldFn, init, zipFn, list: peeled.source }, transforms: peeled.transforms, resTy: inferTypeExpr currentMod aritiesMap globalClassFields newBound targetExpr, isEffPure }
            _ -> Nothing
          _ -> Nothing
        fusedListLet =
          if not hasListTypes || Array.null peeled.transforms then Nothing
          else case stripCodegenWrappers body of
            NeutralExpr (EffectPure inner) | inEffectBlock -> matchConsumer inner true
            _ -> matchConsumer body false
    in case fusedListLet >>= \fl -> map (\c -> if fl.isEffPure then boxUnbox renames valueEnums globalClassFields currentMod Any fl.resTy c else c) (emitListCallWithTransforms emitExpr renames valueEnums currentMod allZeroArity boxCtx mbLoop aritiesMap globalClassFields bound alive fl.resTy fl.transforms fl.call) of
      Just c -> Just c
      Nothing -> matchScalarRecFoldLet currentMod name val body >>= \fSpec ->
        emitScalarizedFoldRecordLet emitExpr renames valueEnums currentMod allZeroArity boxCtx aritiesMap globalClassFields bound alive name fSpec body newMbLoop inEffectBlock

tryEmitTwoListPopLet :: ExprCtx -> String -> Map.Map String ExprType -> Maybe LoopContext -> NeutralExpr -> NeutralExpr -> Maybe String
tryEmitTwoListPopLet { emitExpr, renames, valueEnums, currentMod, allZeroArity, reuseContext, aritiesMap, globalClassFields, bound, alive, inEffectBlock } name newBound newMbLoop val body =
  map (\{ ql, elemVar, qTailVar, rwJustArm, nothingArm } ->
    let bodyTy = inferTypeExpr currentMod aritiesMap globalClassFields newBound body
        justReuse0 = shadowReuseVars [ elemVar, qTailVar ] reuseContext
        justReuse1 = justReuse0 { twoListQueues = Map.insert qTailVar ql justReuse0.twoListQueues }
        Tuple justReuse justBound = case ql.elemKind of
          QueueTupleIntInt -> Tuple (justReuse1 { unboxedVars = Map.insert elemVar (UnboxedTuple Int Int) justReuse1.unboxedVars }) (Map.insert elemVar Any bound)
          QueueInt -> Tuple justReuse1 (Map.insert elemVar Int bound)
          QueueValue -> Tuple justReuse1 (Map.insert elemVar Any bound)
        genPopArm armReuse armBound armExpr =
          if continuesLoop currentMod newMbLoop armExpr || alwaysDiverges armExpr || isJust armReuse.targetUnboxedRet || isJust armReuse.altFailJoin then
            emitExpr renames valueEnums currentMod allZeroArity armReuse newMbLoop aritiesMap globalClassFields armBound alive inEffectBlock armExpr
          else
            let raw = emitExpr renames valueEnums currentMod allZeroArity armReuse newMbLoop aritiesMap globalClassFields armBound alive inEffectBlock armExpr
            in if inEffectBlock then raw
               else boxUnbox renames valueEnums globalClassFields currentMod bodyTy (inferTypeExpr currentMod aritiesMap globalClassFields armBound armExpr) raw
    in "if let std::option::Option::Some(mut " <> elemVar <> ") = " <> ql.varName <> ".pop_front() {\n    " <> genPopArm justReuse justBound rwJustArm <> "\n} else {\n    " <> genPopArm reuseContext bound nothingArm <> "\n}"
  ) (matchTwoListPopLet currentMod reuseContext.localCtorHelpers reuseContext.twoListQueues name val body)

tryEmitAltJoinTco :: ExprCtx -> String -> Level -> Map.Map String ExprType -> Maybe LoopContext -> NeutralExpr -> NeutralExpr -> Maybe String
tryEmitAltJoinTco { emitExpr, renames, valueEnums, currentMod, allZeroArity, reuseContext, aritiesMap, globalClassFields, bound, alive, inEffectBlock } name lvl newBound newMbLoop val body = do
  guard (not inEffectBlock)
  guard (isNothing reuseContext.altFailJoin && isNothing reuseContext.activeScopedEnv && isNothing reuseContext.countedLoopBounds && isNothing reuseContext.targetArrayPush && isNothing reuseContext.targetUnboxedEffScalar && Map.isEmpty reuseContext.scalarizedRecExitVars)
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
      valReuse = reuseContext { altFailJoin = Just { failCtor: aj.failCtor, okCtor: aj.okCtor, label, loopLabel, fbAlive: freeVariables aj.fb, okRetTy }, deadCellCandidates = Map.empty }
      valCode = emitExpr renames valueEnums currentMod allZeroArity valReuse newMbLoop aritiesMap globalClassFields bound alive false val
      fbCode = emitExpr renames valueEnums currentMod allZeroArity reuseContext newMbLoop aritiesMap globalClassFields bound alive false aj.fb
  pure ("{\n    " <> label <> ": {\n        " <> valCode <> "\n    };\n    " <> fbCode <> "\n}")
