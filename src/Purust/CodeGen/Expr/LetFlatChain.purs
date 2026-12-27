-- | Flat let-chain collapsing and fused let-binding emitters (flat maps, list folds, queue pops, alt-join TCO).
module Purust.CodeGen.Expr.LetFlatChain
  ( matchDeferredDirectEffLet
  , matchScalarRecFoldLet
  , sinkShortCircuitLets
  , sinkShortCircuitLetsWith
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
import Data.List (List(..))
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe, isJust, isNothing, maybe)
import Data.Newtype (unwrap)
import Data.Set as Set
import Data.String as String
import Data.String.Pattern (Pattern(..))
import Data.Tuple (Tuple(..))
import PureScript.Backend.Optimizer.CoreFn (ExprType(..), Ident(..), Literal(..), Prop(..))
import PureScript.Backend.Optimizer.Semantics (NeutralExpr(..))
import PureScript.Backend.Optimizer.Syntax (BackendAccessor(..), BackendOperator(..), BackendOperator1(..), BackendOperator2(..), BackendSyntax(..), Level, Pair(..))
import PureScript.Backend.Optimizer.Syntax as Syn
import Purust.Analysis.OwnedFields (projectionChain)
import Purust.CodeGen.Array.Analysis (inlineEffectLetWith)
import Purust.CodeGen.Array.EmitConstTraverse (isPureConstDictRecord)
import Purust.CodeGen.Expr.AppPreludeEmit (isKnownPreludeDict)
import Purust.CodeGen.Expr.LetBorrow (matchArrayIndexRead)
import Purust.CodeGen.Effect.Emit (emitTailRecEffect)
import Purust.CodeGen.Expr.LetFusedBranches (matchRegexMatchVal, matchSplitFoldLet, matchUnconsVal)
import Purust.CodeGen.Expr.LetMapLookup (isMapFindMinMaxExpr, isMapLookupExpr)
import Purust.CodeGen.Ir.Analysis (argLoopContext, continuesLoop, extractFusedPeekBranch, extractFusedPeekBranchGuarded, extractFusedPeekLet, extractTailRecCallback, matchFusedOptCall, matchUnboxedVarAccess, resolveAffineOffset, resolveBoundedRoIdx, resolveCountedOffset, stripEffectWrappers, tailRecEffectCall, unboxedAccessFieldTy)
import Purust.CodeGen.Ir.Core (alwaysDiverges, annotateScopedResult, checkAltJoinTree, inferTypeExpr, isDeadPureNullary, matchAltJoinBody, shadowReuseVars)
import Purust.CodeGen.Ir.Simplify (inlineLocalCtorHelperLet, inlineSingleStateTraverseLet, inlineSingleUseLazyLet, inlineVirtualRecordLet)
import Purust.CodeGen.List.Analysis (matchTwoListPopLet)
import Purust.CodeGen.List.Emit (emitListCallWithTransforms)
import Purust.CodeGen.Loop.Analysis (detectCompoundUnboxedLetKind, detectUnboxedLetKind, extractFusedRegexMatchFirstBranch)
import Purust.CodeGen.Loop.SliceBceAnalysis (resolveBceIndex, resolveStaticRangeWith)
import Purust.CodeGen.Loop.TcoRecordParam (matchTcoRecValCall)
import Purust.CodeGen.Map.Analysis (matchFlatMapLet)
import Purust.CodeGen.Map.Emit (emitFlatMapProducer, emitScalarizedFoldRecordLet)
import Purust.CodeGen.ReuseContextOps (hasOutlineBlockingContext, isSpecialLocalVar)
import Purust.Opt.UnboxedRecState (withMovableRecStateVars)
import Purust.CodeGen.TypeRepr (arrayIntrinsicCall, boxUnbox, codegenExprTypeWithValueEnums, directCallName, exprChildren, exprMentionsVar, extractFusedUnconsBranch, freeVariables, inlineCtorBranchLet, inlineJoinThunk, inlinePartialAppLet, isEffectNode, localIdentOf, localVarName, sanitizeIdent, stripCodegenWrappers, unwrapType)
import Purust.CodeGen.Types (ArrayIntrinsic(..), ExprCtx, LoopContext, QueueElemKind(..), UnboxedRetKind(..))
import Purust.ListIntrinsics (ListCall(..))
import Purust.ListIntrinsics as ListIntrinsics
import Purust.Opt.LocalSTArrayOpt (inlineReplicateIntoThawLet)
import Purust.Opt.STStringBuilderCross (matchSTPush)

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

-- | Single-pass O(N) backward liveness over a straight-line let chain.
-- | `afterVars[i]` holds the exact set of variables free after binding `i`.
computeChainLiveness
  :: Array { ident :: Maybe Ident, level :: Level, value :: NeutralExpr, body :: NeutralExpr }
  -> Set.Set String
  -> { valFvs :: Array (Set.Set String), afterVars :: Array (Set.Set String) }
computeChainLiveness entries tailFv =
  let
    valFvs = map (\cl -> freeVariables cl.value) entries
    n = Array.length entries
    go i curAfter acc
      | i < 0 = Array.fromFoldable acc
      | otherwise = case Array.index entries i, Array.index valFvs i of
          Just cl, Just vfv ->
            let nm = localIdentOf cl.ident cl.level
                prevAfter = Set.union vfv (Set.delete nm curAfter)
            in go (i - 1) prevAfter (Cons curAfter acc)
          _, _ -> Array.fromFoldable acc
  in { valFvs, afterVars: go (n - 1) tailFv Nil }

-- | Emit consecutive plain lets as a single Rust block so rustc does not overflow
-- | its parser stack on deep effect sequences and dictionary cascades. Large
-- | straight-line chains are outlined in fixed-size chunks via `__purust_outline`
-- | to prevent quadratic LLVM unwind/drop-flag/GVN compile times.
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
      Just _ -> isJust (extractFusedRegexMatchFirstBranch currentMod cName ("__purust_re_len_" <> cName) ("__purust_re_str_" <> cName) cBody)
    isDirectAbsVal e = case stripCodegenWrappers e of
      NeutralExpr (Abs _ _) -> true
      NeutralExpr (UncurriedAbs _ _) -> true
      _ -> false
    isBorrowedAdtCtorField e = case stripCodegenWrappers e of
      NeutralExpr (Accessor base (GetCtorField _ _ _ _ _ _)) ->
        maybe false (\v -> Set.member v reuseContext.borrowedAdtVars) (localVarName base)
      _ -> false
    isRcAdtArrayIndexRead curB e = case matchArrayIndexRead currentMod e of
      Just _ ->
        let r = codegenExprTypeWithValueEnums valueEnums currentMod false (inferTypeExpr currentMod aritiesMap globalClassFields curB e)
        in String.indexOf (Pattern "std::rc::Rc<") r == Just 0
      Nothing -> false
    isLetPushOfSB nm lBody =
      let stripEff e = case stripCodegenWrappers e of
            NeutralExpr (EffectDefer inner) -> stripEff inner
            NeutralExpr (UncurriedEffectAbs [] inner) -> stripEff inner
            other -> other
      in case matchSTPush currentMod lBody of
        Just p -> localVarName p.valE == Just nm
        Nothing -> case stripEff lBody of
          NeutralExpr (EffectBind _ _ ebVal _) ->
            maybe false (\p -> localVarName p.valE == Just nm) (matchSTPush currentMod ebVal)
          _ -> false
    outerScopedTy :: NeutralExpr -> Maybe ExprType
    outerScopedTy (NeutralExpr (Syn.TypeApp inner _)) = outerScopedTy inner
    outerScopedTy (NeutralExpr (Typed ty _)) =
      if unwrapType ty /= Any then Just ty else Nothing
    outerScopedTy _ = Nothing
    collectLetChain mbTy curBound accLen acc e =
      if isJust reuseContext.targetUnboxedRet || isJust reuseContext.altFailJoin || isJust reuseContext.activeArena then Nothing
      else
        let effTy = case mbTy of
              Just _ -> mbTy
              Nothing -> outerScopedTy e
        in case stripCodegenWrappers e of
          NeutralExpr (Let chainIdent chainLevel chainValue chainBody)
            | (isNothing mbLoop && Map.isEmpty reuseContext.constructors) || Array.null (projectionChain chainValue)
            , cName <- localIdentOf chainIdent chainLevel
            , not (inEffectBlock && isJust (inlineEffectLetWith reuseContext currentMod cName chainValue chainBody))
            , not (inEffectBlock && isJust (inlineReplicateIntoThawLet currentMod cName chainValue chainBody))
            , not (inEffectBlock && not (Map.isEmpty reuseContext.strBuilderVars) && isLetPushOfSB cName chainBody)
            , not (isRcAdtArrayIndexRead curBound chainValue)
            , not (isBorrowedAdtCtorField chainValue)
            , isNothing (matchDeferredDirectEffLet ctx cName chainValue chainBody)
            , isNothing (inlineJoinThunk cName chainValue chainBody)
            , isNothing (inlinePartialAppLet currentMod aritiesMap curBound cName chainValue chainBody)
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
            , isNothing (detectUnboxedLetKind valueEnums currentMod reuseContext aritiesMap globalClassFields curBound chainValue)
            , isNothing (detectCompoundUnboxedLetKind renames valueEnums currentMod reuseContext aritiesMap globalClassFields curBound chainValue)
            , isNothing (matchUnboxedVarAccess currentMod reuseContext.unboxedVars chainValue >>= unboxedAccessFieldTy >>= \t -> if unwrapType t /= Any then Just t else Nothing)
            , not (Map.member cName reuseContext.unboxedVars)
            , isNothing (reuseContext.countedLoopBounds >>= \clb -> resolveCountedOffset clb chainValue)
            , isNothing (reuseContext.countedLoopBounds >>= \clb -> resolveBoundedRoIdx clb chainValue)
            , not (maybe false (\clb -> Set.member cName clb.boundedRoVars) reuseContext.countedLoopBounds)
            , isNothing (reuseContext.countedLoopBounds >>= \clb -> resolveAffineOffset currentMod clb chainValue)
            , isNothing (reuseContext.sliceBce >>= \bce -> resolveBceIndex bce chainValue)
            , isNothing (reuseContext.sliceBce >>= \bce -> resolveStaticRangeWith bce.staticRangeVars chainValue)
            , not (isDeadPureNullary chainValue && not (exprMentionsVar cName chainBody))
            , not (isDirectAbsVal chainValue)
            , not (not reuseContext.devMode && (isPureConstDictRecord chainValue || isKnownPreludeDict currentMod chainValue))
            , not (maybe false (\v -> Set.member v reuseContext.borrowedStrVars || Set.member v reuseContext.borrowedAdtVars || Set.member v reuseContext.borrowedRefValVars || Map.member v reuseContext.intSTArrVars || Map.member v reuseContext.linearLoopMaps) (localVarName chainValue)) ->
                let entry = { ident: chainIdent, level: chainLevel, value: chainValue, body: chainBody }
                    acc' = Cons entry acc
                    nextBound = Map.insert cName (inferTypeExpr currentMod aritiesMap globalClassFields curBound chainValue) curBound
                in case stripCodegenWrappers chainBody of
                  NeutralExpr (Let _ _ _ _) -> collectLetChain effTy nextBound (accLen + 1) acc' chainBody
                  _ ->
                    let finalBody = case effTy of
                          Just ty -> annotateScopedResult ty chainBody
                          Nothing -> chainBody
                    in Just { lets: Array.reverse (Array.fromFoldable acc'), body: finalBody, scopedTy: effTy }
          _ ->
            if isNothing mbLoop && accLen >= 8 then
              let finalBody = case effTy of
                    Just ty -> annotateScopedResult ty e
                    Nothing -> e
              in Just { lets: Array.reverse (Array.fromFoldable acc), body: finalBody, scopedTy: effTy }
            else Nothing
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
          emitOneBinding indent aliveBase chainBodyVars st chainLet =
            let chainName = localIdentOf chainLet.ident chainLet.level
                chainBoxReuse = withMovableRecStateVars st.boxReuse aliveBase chainLet.value [ chainLet.body ]
                chainValCode = emitExpr renames valueEnums currentMod allZeroArity chainBoxReuse (argLoopContext st.mbLoop) aritiesMap globalClassFields st.bound (Set.union aliveBase chainBodyVars) false chainLet.value
                chainValTy = inferTypeExpr currentMod aritiesMap globalClassFields st.bound chainLet.value
                chainDead = if Set.member chainName chainBodyVars then "" else indent <> "drop(" <> chainName <> ");\n"
                chainMbLoop = case st.mbLoop of
                  Just l | l.name == chainName -> Nothing
                  _ -> st.mbLoop
                nextReuse0 = shadowReuseVars [ chainName ] st.reuse
                nextBoxReuse0 = shadowReuseVars [ chainName ] st.boxReuse
                trackDict = not st.reuse.devMode && isPureConstDictRecord chainLet.value
                dictEntry = if trackDict then Just { expr: chainLet.value, fvs: freeVariables chainLet.value } else Nothing
                nextReuse = case dictEntry of
                  Just d -> nextReuse0 { localConstDicts = Map.insert chainName d nextReuse0.localConstDicts }
                  Nothing -> nextReuse0
                nextBoxReuse = case dictEntry of
                  Just d -> nextBoxReuse0 { localConstDicts = Map.insert chainName d nextBoxReuse0.localConstDicts }
                  Nothing -> nextBoxReuse0
                line = indent <> "let mut " <> chainName <> " = " <> chainValCode <> ";\n" <> chainDead
            in { lines: Cons line st.lines, bound: Map.insert chainName chainValTy st.bound, mbLoop: chainMbLoop, reuse: nextReuse, boxReuse: nextBoxReuse }
          initStep = { lines: Nil, bound, mbLoop, reuse: reuseContext, boxReuse: boxCtx }
          emitInlineRange indent aliveBase entries afterArr startIdx endIdx st0 =
            go startIdx st0
            where
            go i st
              | i >= endIdx = st
              | otherwise = case Array.index entries i, Array.index afterArr i of
                  Just cl, Just af -> go (i + 1) (emitOneBinding indent aliveBase af st cl)
                  _, _ -> st
          isDeadPureValue :: NeutralExpr -> Boolean
          isDeadPureValue e = isDeadPureNullary e || case stripCodegenWrappers e of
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
          pruneDeadPureLets entries tailFv =
            go (Array.length entries - 1) tailFv Nil
            where
            go i live acc
              | i < 0 = Array.fromFoldable acc
              | otherwise = case Array.index entries i of
                  Just cl ->
                    let nm = localIdentOf cl.ident cl.level
                    in if not (Set.member nm live) && isDeadPureValue cl.value then
                         go (i - 1) live acc
                       else
                         let live' = Set.union (freeVariables cl.value) (Set.delete nm live)
                         in go (i - 1) live' (Cons cl acc)
                  Nothing -> Array.fromFoldable acc
          emitLetsSeq rawEntries tailFv =
            let
              entries = pruneDeadPureLets rawEntries tailFv
              liveness = computeChainLiveness entries tailFv
              n = Array.length entries
              canOutline = n >= 32
                && isNothing mbLoop
                && not (hasOutlineBlockingContext reuseContext)
                && not (hasOutlineBlockingContext boxCtx)
              chunkSize = 16
              emitChunked startIdx st
                | startIdx >= n = st
                | otherwise =
                    let
                      endIdx = min n (startIdx + chunkSize)
                      len = endIdx - startIdx
                    in
                      if len < 4 then
                        emitInlineRange "    " alive entries liveness.afterVars startIdx endIdx st
                      else
                        let
                          scanChunk j defSet inSet
                            | j >= endIdx = { defSet, inSet }
                            | otherwise = case Array.index entries j, Array.index liveness.valFvs j of
                                Just cl, Just vfv ->
                                  let nm = localIdentOf cl.ident cl.level
                                      newIns = Set.difference vfv defSet
                                  in scanChunk (j + 1) (Set.insert nm defSet) (Set.union inSet newIns)
                                _, _ -> { defSet, inSet }
                          info = scanChunk startIdx Set.empty Set.empty
                          inArr = Array.filter (_ /= "_") (Array.fromFoldable info.inSet)
                          allBound = Array.all (\v -> Map.member v st.bound && not (isSpecialLocalVar st.reuse v) && not (isSpecialLocalVar st.boxReuse v)) inArr
                        in
                          if not allBound then
                            emitChunked endIdx (emitInlineRange "    " alive entries liveness.afterVars startIdx endIdx st)
                          else
                            let
                              afterChunk = Set.union alive (fromMaybe tailFv (Array.index liveness.afterVars (endIdx - 1)))
                              clones = Array.filter (\v -> Set.member v afterChunk && not (Set.member v info.defSet)) inArr
                              outs = Array.filter (\v -> v /= "_" && Set.member v afterChunk) (Array.fromFoldable info.defSet)
                              outsSet = Set.fromFoldable outs
                              localAfter = buildLocalAfter (endIdx - 1) outsSet Nil
                              buildLocalAfter j cur acc
                                | j < startIdx = Array.fromFoldable acc
                                | otherwise = case Array.index entries j, Array.index liveness.valFvs j of
                                    Just cl, Just vfv ->
                                      let nm = localIdentOf cl.ident cl.level
                                          prev = Set.union vfv (Set.delete nm cur)
                                      in buildLocalAfter (j - 1) prev (Cons cur acc)
                                    _, _ -> Array.fromFoldable acc
                              emitLocal j lst
                                | j >= endIdx = lst
                                | otherwise = case Array.index entries j, Array.index localAfter (j - startIdx) of
                                    Just cl, Just la ->
                                      let nm = localIdentOf cl.ident cl.level
                                          valAlive = Set.delete nm la
                                          valCode = emitExpr renames valueEnums currentMod allZeroArity lst.boxReuse Nothing aritiesMap globalClassFields lst.bound valAlive false cl.value
                                          valTy = inferTypeExpr currentMod aritiesMap globalClassFields lst.bound cl.value
                                          deadStr = if Set.member nm la then "" else "        drop(" <> nm <> ");\n"
                                          line = "        let mut " <> nm <> " = " <> valCode <> ";\n" <> deadStr
                                      in emitLocal (j + 1)
                                          { lines: Cons line lst.lines
                                          , bound: Map.insert nm valTy lst.bound
                                          , mbLoop: Nothing
                                          , reuse: shadowReuseVars [ nm ] lst.reuse
                                          , boxReuse: shadowReuseVars [ nm ] lst.boxReuse
                                          }
                                    _, _ -> lst
                              chunkRes = emitLocal startIdx { lines: Nil, bound: st.bound, mbLoop: Nothing, reuse: st.reuse, boxReuse: st.boxReuse }
                              bodyLines = String.joinWith "" (Array.reverse (Array.fromFoldable chunkRes.lines))
                              cloneLines = String.joinWith "" (map (\v -> "        let mut " <> v <> " = " <> v <> ".clone();\n") clones)
                              retExpr = case outs of
                                [] -> ""
                                [ single ] -> "        " <> single <> "\n"
                                many -> "        (" <> String.joinWith ", " many <> ")\n"
                              callExpr =
                                (if Array.null clones then "" else "{\n" <> cloneLines <> "        ")
                                  <> "purust_core::__purust_outline(move || {\n"
                                  <> bodyLines
                                  <> retExpr
                                  <> "    })"
                                  <> (if Array.null clones then "" else "\n    }")
                              stmtLine = case outs of
                                [] -> "    " <> callExpr <> ";\n"
                                [ single ] -> "    let mut " <> single <> " = " <> callExpr <> ";\n"
                                many -> "    let (" <> String.joinWith ", " (map (\v -> "mut " <> v) many) <> ") = " <> callExpr <> ";\n"
                            in emitChunked endIdx
                                { lines: Cons stmtLine st.lines
                                , bound: chunkRes.bound
                                , mbLoop: st.mbLoop
                                , reuse: chunkRes.reuse
                                , boxReuse: chunkRes.boxReuse
                                }
              finalSt =
                if canOutline then emitChunked 0 initStep
                else emitInlineRange "    " alive entries liveness.afterVars 0 n initStep
            in
              { code: String.joinWith "" (Array.reverse (Array.fromFoldable finalSt.lines))
              , bound: finalSt.bound
              , mbLoop: finalSt.mbLoop
              , reuse: finalSt.reuse
              , boxReuse: finalSt.boxReuse
              }
          chainBodyReuse baseReuse letsToFilter =
            if Map.isEmpty baseReuse.deadCellCandidates then baseReuse
            else
              let killed = Array.foldl (\acc cl -> Set.insert (localIdentOf cl.ident cl.level) (Set.union acc (freeVariables cl.value))) Set.empty letsToFilter
              in baseReuse { deadCellCandidates = Map.filter (\nm -> not (Set.member nm killed)) baseReuse.deadCellCandidates }
      in case lastInlined of
        Just (Left info) ->
          let folded = emitLetsSeq info.prefix (Set.union (freeVariables info.callback) (freeVariables info.seed))
          in case extractTailRecCallback currentMod folded.reuse.directEffFns aritiesMap globalClassFields folded.bound info.callback of
            Just _ ->
              "{\n" <> folded.code <> "    " <> emitTailRecEffect emitExpr renames valueEnums currentMod allZeroArity (folded.reuse { deadCellCandidates = Map.empty }) aritiesMap globalClassFields folded.bound alive inEffectBlock info.callback info.seed <> "\n}"
            Nothing ->
              let foldedAll = emitLetsSeq chain.lets (freeVariables chain.body)
              in "{\n" <> foldedAll.code <> "    " <> emitExpr renames valueEnums currentMod allZeroArity (chainBodyReuse foldedAll.reuse chain.lets) foldedAll.mbLoop aritiesMap globalClassFields foldedAll.bound alive inEffectBlock chain.body <> "\n}"
        Just (Right info) ->
          let folded = emitLetsSeq info.prefix (freeVariables info.expr)
          in "{\n" <> folded.code <> "    " <> emitExpr renames valueEnums currentMod allZeroArity (chainBodyReuse folded.reuse info.prefix) folded.mbLoop aritiesMap globalClassFields folded.bound alive true info.expr <> "\n}"
        Nothing ->
          let folded = emitLetsSeq chain.lets (freeVariables chain.body)
          in "{\n" <> folded.code <> "    " <> emitExpr renames valueEnums currentMod allZeroArity (chainBodyReuse folded.reuse chain.lets) folded.mbLoop aritiesMap globalClassFields folded.bound alive inEffectBlock chain.body <> "\n}"
  in case collectLetChain Nothing bound 0 Nil expr of
    Just chain | Array.length chain.lets >= 2 -> Just (genFlatChain chain)
    _ -> Nothing

tryEmitFlatMapLet :: ExprCtx -> String -> Map.Map String ExprType -> Maybe LoopContext -> (Unit -> Set.Set String) -> NeutralExpr -> NeutralExpr -> Maybe String
tryEmitFlatMapLet { emitExpr, renames, valueEnums, currentMod, allZeroArity, reuseContext, boxCtx, mbLoop, aritiesMap, globalClassFields, bound, alive, inEffectBlock } name newBound newMbLoop aliveForValOf val body =
  if reuseContext.devMode then Nothing
  else map (\fm ->
    let fmProd = emitFlatMapProducer emitExpr renames valueEnums currentMod allZeroArity boxCtx mbLoop aritiesMap globalClassFields bound (aliveForValOf unit) name fm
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
  guard (isNothing reuseContext.altFailJoin && isNothing reuseContext.activeScopedEnv && isNothing reuseContext.countedLoopBounds && isNothing reuseContext.sliceBce && isNothing reuseContext.targetArrayPush && isNothing reuseContext.targetUnboxedEffScalar && Map.isEmpty reuseContext.scalarizedRecExitVars)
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

-- | Sink pure leading `Let` bindings that are only used in the RHS of a
-- | short-circuiting `OpBooleanAnd` / `OpBooleanOr` into that RHS so ANF
-- | lifting never defeats short-circuit evaluation, including chained boolean
-- | expressions in intermediate `Let` bindings and `Branch` head guards.
sinkShortCircuitLets :: Maybe Ident -> Level -> NeutralExpr -> NeutralExpr -> Maybe NeutralExpr
sinkShortCircuitLets = sinkShortCircuitLetsWith Set.empty

sinkShortCircuitLetsWith :: Set.Set String -> Maybe Ident -> Level -> NeutralExpr -> NeutralExpr -> Maybe NeutralExpr
sinkShortCircuitLetsWith blockedVars mbId0 lvl0 val0 body0 =
  let
    collectLets acc e = case stripCodegenWrappers e of
      NeutralExpr (Let mId l v b) ->
        collectLets (Cons { mbId: mId, lvl: l, name: localIdentOf mId l, val: v, fvs: freeVariables v, outerIdx: -1 } acc) b
      _ -> Tuple (Array.reverse (Array.fromFoldable acc)) e
    wrapLets ls inner = Array.foldr (\l acc -> NeutralExpr (Let l.mbId l.lvl l.val acc)) inner ls
    isPureSinkable v = not (isEffectNode v) && not (alwaysDiverges v)
    addCount m nm = Map.alter (\mb -> Just (fromMaybe 0 mb + 1)) nm m
    decCount m nm = Map.alter (\mb -> case mb of
      Just n | n > 1 -> Just (n - 1)
      _ -> Nothing) nm m
    matchBoolOp e = case stripCodegenWrappers e of
      NeutralExpr (PrimOp (Op2 op lhs rhs)) | op == OpBooleanAnd || op == OpBooleanOr ->
        Just { op, lhs, rhs, rewrap: identity }
      NeutralExpr (PrimOp (Op1 OpBooleanNot inner)) -> case stripCodegenWrappers inner of
        NeutralExpr (PrimOp (Op2 op lhs rhs)) | op == OpBooleanAnd || op == OpBooleanOr ->
          Just { op, lhs, rhs, rewrap: \x -> NeutralExpr (PrimOp (Op1 OpBooleanNot x)) }
        _ -> Nothing
      _ -> Nothing
    replaceBranch e newBranch = case e of
      NeutralExpr (Typed ty inner) -> NeutralExpr (Typed ty (replaceBranch inner newBranch))
      NeutralExpr (Syn.TypeApp inner t) -> NeutralExpr (Syn.TypeApp (replaceBranch inner newBranch) t)
      _ -> newBranch
    splitForRhs prefixLets prefixCounts innerLets neededInit rhsFvs =
      let
        innerCounts = Array.foldl (\m l -> addCount m l.name) prefixCounts innerLets
        initRhsNeeded = Set.filter (\nm -> Map.member nm innerCounts) rhsFvs
        stepOne isInner availCounts l st =
          let nmUsedBefore = Set.member l.name st.needed
              shadowsKept = Set.member l.name st.keptNames
              capturedByKept = not (Set.isEmpty (Set.intersection l.fvs st.keptNames))
          in if nmUsedBefore || shadowsKept || capturedByKept || not (isPureSinkable l.val) then
               st
                 { prefixKept = if isInner then st.prefixKept else Cons l st.prefixKept
                 , innerKept = if isInner then Cons l st.innerKept else st.innerKept
                 , needed = Set.union (Set.delete l.name st.needed) l.fvs
                 , keptNames = Set.insert l.name st.keptNames
                 , rhsNeeded = Set.delete l.name st.rhsNeeded
                 }
             else if Set.member l.name st.rhsNeeded then
               st
                 { sunk = Cons l st.sunk
                 , prefixSunk = if isInner then st.prefixSunk else Cons l st.prefixSunk
                 , rhsNeeded = Set.union (Set.delete l.name st.rhsNeeded) (Set.filter (\nm -> Map.member nm availCounts) l.fvs)
                 }
             else
               st
                 { prefixKept = if isInner then st.prefixKept else Cons l st.prefixKept
                 , innerKept = if isInner then Cons l st.innerKept else st.innerKept
                 , needed = Set.union (Set.delete l.name st.needed) l.fvs
                 , keptNames = Set.insert l.name st.keptNames
                 , rhsNeeded = Set.delete l.name st.rhsNeeded
                 }
        scanArr isInner availCounts arr st0 =
          let go i st
                | i < 0 = st
                | not isInner && Set.isEmpty st.rhsNeeded =
                    st { untouchedPrefixEnd = i + 1 }
                | otherwise = case Array.index arr i of
                    Just l -> go (i - 1) (stepOne isInner availCounts l st)
                    Nothing -> st
          in go (Array.length arr - 1) st0
      in if Set.isEmpty initRhsNeeded then Nothing
         else
           let st0 =
                 { prefixKept: Nil
                 , innerKept: Nil
                 , sunk: Nil
                 , prefixSunk: Nil
                 , needed: neededInit
                 , keptNames: Set.empty
                 , rhsNeeded: initRhsNeeded
                 , untouchedPrefixEnd: 0
                 }
               st1 = scanArr true innerCounts innerLets st0
               st1' = st1 { rhsNeeded = Set.filter (\nm -> Map.member nm prefixCounts) st1.rhsNeeded }
               st2 = scanArr false prefixCounts prefixLets st1'
           in case st2.sunk of
                Nil -> Nothing
                _ ->
                  let prefixKeptArr =
                        if st2.untouchedPrefixEnd > 0
                        then Array.slice 0 st2.untouchedPrefixEnd prefixLets <> Array.fromFoldable st2.prefixKept
                        else Array.fromFoldable st2.prefixKept
                  in Just
                       { prefixKept: prefixKeptArr
                       , innerKept: Array.fromFoldable st2.innerKept
                       , sunk: Array.fromFoldable st2.sunk
                       , prefixSunk: Array.fromFoldable st2.prefixSunk
                       }
    Tuple outerTail finalE = collectLets (Cons { mbId: mbId0, lvl: lvl0, name: localIdentOf mbId0 lvl0, val: val0, fvs: freeVariables val0, outerIdx: -1 } Nil) body0
    sinkLetChain outerPrefix chainLets chainFinal =
      let
        allChain = outerPrefix <> chainLets
        chainCounts = Array.foldl (\m l -> addCount m l.name) Map.empty allChain
        collectSunk s arr = Array.foldl (\acc x -> if x.outerIdx >= 0 then Set.insert x.outerIdx acc else acc) s arr
        -- Step A: try sinking into `chainFinal` if it is a short-circuit op or a `Branch` whose head guard is one.
        stepA = case matchBoolOp chainFinal of
          Just { op, lhs, rhs, rewrap } ->
            case splitForRhs allChain chainCounts [] (freeVariables lhs) (freeVariables rhs) of
              Just r ->
                let counts' = Array.foldl (\m s -> decCount m s.name) chainCounts r.prefixSunk
                    newFinal = rewrap (NeutralExpr (PrimOp (Op2 op lhs (wrapLets r.sunk rhs))))
                in { lets: r.prefixKept, counts: counts', body: newFinal, changed: true, sunkOuter: collectSunk Set.empty r.prefixSunk }
              Nothing -> { lets: allChain, counts: chainCounts, body: chainFinal, changed: false, sunkOuter: Set.empty }
          Nothing -> case stripCodegenWrappers chainFinal of
            NeutralExpr (Branch bs def) ->
              let Pair headCond headArm = NonEmptyArray.head bs
                  tailBs = Array.drop 1 (NonEmptyArray.toArray bs)
              in case matchBoolOp headCond of
                   Just { op, lhs, rhs, rewrap } ->
                     let neededInit = Set.unions
                           ([ freeVariables lhs, freeVariables headArm, freeVariables def ]
                            <> map (\(Pair c a) -> Set.union (freeVariables c) (freeVariables a)) tailBs)
                     in case splitForRhs allChain chainCounts [] neededInit (freeVariables rhs) of
                          Just r ->
                            let counts' = Array.foldl (\m s -> decCount m s.name) chainCounts r.prefixSunk
                                newCond = rewrap (NeutralExpr (PrimOp (Op2 op lhs (wrapLets r.sunk rhs))))
                                newBs = NonEmptyArray.cons' (Pair newCond headArm) tailBs
                                newFinal = replaceBranch chainFinal (NeutralExpr (Branch newBs def))
                            in { lets: r.prefixKept, counts: counts', body: newFinal, changed: true, sunkOuter: collectSunk Set.empty r.prefixSunk }
                          Nothing -> { lets: allChain, counts: chainCounts, body: chainFinal, changed: false, sunkOuter: Set.empty }
                   Nothing -> { lets: allChain, counts: chainCounts, body: chainFinal, changed: false, sunkOuter: Set.empty }
            _ -> { lets: allChain, counts: chainCounts, body: chainFinal, changed: false, sunkOuter: Set.empty }
        -- Step B: walk the remaining chain right-to-left so every intermediate
        -- `OpBooleanAnd` / `OpBooleanOr` binding also sinks its RHS-only prefix.
        -- Outer prefix bindings (`outerIdx >= 0`) are never moved into `rightLets`
        -- when unsunk, so they remain in their original position before `LetRec`.
        walkChain curLets rightLets afterFvs prefixCounts changed sunkOuter = case Array.unsnoc curLets of
          Nothing ->
            if changed then Just { expr: wrapLets (Array.fromFoldable rightLets) stepA.body, sunkOuter }
            else Nothing
          Just { init: prefix, last: cur } ->
            if cur.outerIdx >= 0 then
              walkChain prefix rightLets (Set.union (Set.delete cur.name afterFvs) cur.fvs) (decCount prefixCounts cur.name) changed sunkOuter
            else
              let prefixCounts' = decCount prefixCounts cur.name
                  Tuple innerLets innerTail = collectLets Nil cur.val
                  afterWithoutCur = Set.delete cur.name afterFvs
              in case matchBoolOp innerTail of
                   Just { op, lhs, rhs, rewrap } ->
                     let lhsFvs = freeVariables lhs
                         rhsFvs = freeVariables rhs
                         neededInit = Set.union lhsFvs afterWithoutCur
                     in case splitForRhs prefix prefixCounts' innerLets neededInit rhsFvs of
                          Just r ->
                            let newRhs = wrapLets r.sunk rhs
                                newVal = wrapLets r.innerKept (rewrap (NeutralExpr (PrimOp (Op2 op lhs newRhs))))
                                sunkRhsFvs = Array.foldr (\s acc -> Set.union (Set.delete s.name acc) s.fvs) rhsFvs r.sunk
                                opFvs = Set.union lhsFvs sunkRhsFvs
                                newFvs = Array.foldr (\k acc -> Set.union (Set.delete k.name acc) k.fvs) opFvs r.innerKept
                                cur' = cur { val = newVal, fvs = newFvs }
                                prefixCounts'' = Array.foldl (\m s -> decCount m s.name) prefixCounts' r.prefixSunk
                            in walkChain r.prefixKept (Cons cur' rightLets) (Set.union afterWithoutCur newFvs) prefixCounts'' true (collectSunk sunkOuter r.prefixSunk)
                          Nothing ->
                            walkChain prefix (Cons cur rightLets) (Set.union afterWithoutCur cur.fvs) prefixCounts' changed sunkOuter
                   Nothing ->
                     walkChain prefix (Cons cur rightLets) (Set.union afterWithoutCur cur.fvs) prefixCounts' changed sunkOuter
      in walkChain stepA.lets Nil (freeVariables stepA.body) stepA.counts stepA.changed stepA.sunkOuter
    -- Step C: allow pure outer `Let`s not used by, shadowing, or capturing an
    -- intervening pure `LetRec` (or an enclosing single-slot loop) to sink
    -- directly into a short-circuit RHS in the `LetRec` body; unsunk outer
    -- bindings always remain in their exact original order before `LetRec`.
    sinkThroughLetRec = case stripCodegenWrappers finalE of
      NeutralExpr (LetRec rLvl rBinds rBody)
        | bindsArr <- NonEmptyArray.toArray rBinds
        , Array.all (\(Tuple _ e) -> isPureSinkable e) bindsArr ->
            let Tuple rInnerLets rFinal = collectLets Nil rBody
                hasBoolHead = isJust (matchBoolOp rFinal) || case stripCodegenWrappers rFinal of
                  NeutralExpr (Branch bs _) -> isJust (matchBoolOp (let Pair c _ = NonEmptyArray.head bs in c))
                  _ -> false
            in if Array.null rInnerLets && not hasBoolHead then Nothing
               else
                 let recNames = Set.fromFoldable (map (\(Tuple ident _) -> localIdentOf (Just ident) rLvl) bindsArr)
                     recFvs = Set.difference (Array.foldl (\s (Tuple _ e) -> Set.union s (freeVariables e)) Set.empty bindsArr) recNames
                     partStep i st
                       | i < 0 = st
                       | otherwise = case Array.index outerTail i of
                           Nothing -> st
                           Just l ->
                             let canMove =
                                   isPureSinkable l.val
                                     && not (Set.member l.name st.needed)
                                     && not (Set.member l.name recNames)
                                     && not (Set.member l.name st.beforeNames)
                                     && Set.isEmpty (Set.intersection l.fvs recNames)
                                     && Set.isEmpty (Set.intersection l.fvs st.beforeNames)
                                     && Set.isEmpty (Set.intersection l.fvs blockedVars)
                             in if canMove then
                                  partStep (i - 1) (st { afterRec = Cons (l { outerIdx = i }) st.afterRec })
                                else
                                  partStep (i - 1)
                                    { afterRec: st.afterRec
                                    , needed: Set.union (Set.delete l.name st.needed) l.fvs
                                    , beforeNames: Set.insert l.name st.beforeNames
                                    }
                     part = partStep (Array.length outerTail - 1)
                       { afterRec: Nil, needed: recFvs, beforeNames: Set.empty }
                     afterArr = Array.fromFoldable part.afterRec
                 in if Array.null afterArr then Nothing
                    else case sinkLetChain afterArr rInnerLets rFinal of
                      Just res | not (Set.isEmpty res.sunkOuter) ->
                        let keptOuter = Array.mapMaybe (\(Tuple i l) -> if Set.member i res.sunkOuter then Nothing else Just l) (Array.mapWithIndex Tuple outerTail)
                        in Just (wrapLets keptOuter (replaceBranch finalE (NeutralExpr (LetRec rLvl rBinds res.expr))))
                      _ -> Nothing
      _ -> Nothing
  in case sinkLetChain [] outerTail finalE of
       Just res -> Just res.expr
       Nothing -> sinkThroughLetRec
