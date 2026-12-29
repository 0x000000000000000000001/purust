-- | LetRec arm dispatcher for expression emission (direct singleton/group loops and general recursive bindings).
module Purust.CodeGen.Expr.LetRec
  ( emitLetRecArm
  ) where

import Prelude
import Data.Array as Array
import Data.Array.NonEmpty as NonEmptyArray
import Data.Either (Either(..))
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe, isJust, isNothing, maybe)
import Data.Set as Set
import Data.String as String
import Data.String.Pattern (Pattern(..), Replacement(..))
import Data.Tuple (Tuple(..))
import PureScript.Backend.Optimizer.CoreFn (ExprType(..), Ident(..))
import PureScript.Backend.Optimizer.Semantics (NeutralExpr(..))
import PureScript.Backend.Optimizer.Syntax (BackendSyntax(..), Level, Pair(..))
import PureScript.Backend.Optimizer.Syntax as Syn
import Purust.Analysis.RecordLayouts (isAllCopyRecord, isStackEligibleRecord)
import Purust.CodeGen.Array.Analysis (executesInEffectBlockWith, intViewCandidate, wrapHoistedLoopArraySlices)
import Purust.CodeGen.Array.FlatRecFns (shouldUnboxClosedRecLet)
import Purust.CodeGen.Array.ParParallel (tryEmitControlParallelLetRec)
import Purust.CodeGen.Expr.LetRecFoldEmit (emitAnyMapFoldWorker, emitFlatMapFoldWorker, emitLetRecDirectCall)
import Purust.CodeGen.Expr.LetRecGroup (tryEmitDirectGroupLetRec)
import Purust.CodeGen.Expr.LetRecGeneral (emitGeneralLetRec, tryEmitInlinedMapMapValues)
import Purust.CodeGen.Expr.LetRecRefine (collectSelfCalls, findWorkerAdtBorrowParam, refineLetRecSignature, renderCyclicViewLoop, selectBorrowedCaps, tryEmitStridedI32Loop)
import Purust.CodeGen.Ir.Analysis (allNonRecLeavesHaveCtor, continuesLoop, evalEffectCode, extractSelfCallArgsEff, isEffectOrSTType, matchInlineEffectLetRec, paramIsInvariantInSelfCalls, selectInt32LoopVars, stripEffectWrappers, varyingLoopParams, wrapInt32LoopBodies)
import Purust.CodeGen.Ir.Core (alwaysDiverges, boxedTyForUnboxed, containsIdentifier, dedupArgs, directSelfCallsOnly, exprSizeWithin, hasTailSelfCall, inferTypeExpr, refinedRetMatchesUnboxed, shadowReuseVars, tcoLoopHead, unboxRet)
import Purust.CodeGen.Ir.Simplify (expandLocalFnCaptures, hoistLoopAsciiStrs, simplifyCtorLets, simplifySingleTagSelfLet)
import Purust.CodeGen.List.Analysis (analyzeLazyStackListBranch, analyzeStackListParam, analyzeTwoListQueueParam, emitStackListInit, emitStackListPop, emitTwoListQueueInit)
import Purust.CodeGen.List.Emit (emitTrmcListFilter)
import Purust.CodeGen.List.FilterAnalysis (analyzeTrmcListFilter)
import Purust.CodeGen.Loop.Analysis (convertUnboxedRet, extractLetRecAbs)
import Purust.CodeGen.Loop.SliceBceEmit (tryWrapTcoSliceBce)
import Purust.CodeGen.Map.Analysis (analyzeLinearLoopMap, emitLinearLoopMapInit, extractInOrderMapFoldLetRec)
import Purust.CodeGen.Map.RoAnalysis (analyzeRoDenseIntMaps)
import Purust.CodeGen.ReuseContextOps (clearNestedFnLocals, firstLazyOr)
import Purust.CodeGen.TypeRepr (boundNames, boxUnbox, closedRecordStruct, codegenExprTypeWithValueEnums, exprChildren, extractFinalRetType, freeVariables, inlineLeadingJoins, localIdentOf, localVarName, sanitizeIdent, selfStrArgsOutliveLoop, strVarIsBorrowSafe, stripCodegenWrappers, unboxedRetRustType, unwrapType)
import Purust.CodeGen.Types (ExprCtx, FlatMapKind(..), LinearLoopMapKind(..), LoopContext, UnboxedRetKind(..))
import Purust.Opt.FusedInlineStrLoop (analyzeFusedInlineStr)
import Purust.Opt.LinearListFusion (matchRangeWorker, tryEmitFusedHeadPeelFold)
import Purust.Opt.LoopInPlaceCompact (analyzeInPlaceCompact)
import Purust.Opt.LoopVecOpt (analyzeSnocStrParams, analyzeSnocVecParams, analyzeStackStrAccParams, analyzeWorklistTupleParams, exprCallsCharAt, worklistVecRustType)
import Purust.Opt.ArenaRegion.Analysis (exprAllocatesInArena, unboxedRetRustTypeInArena)

emitLetRecArm :: ExprCtx -> Level -> NonEmptyArray.NonEmptyArray (Tuple Ident NeutralExpr) -> NeutralExpr -> String
emitLetRecArm exprCtx@{ emitExpr, renames, valueEnums, currentMod, allZeroArity, reuseContext, boxCtx, mbLoop, aritiesMap, globalClassFields, bound, alive, inEffectBlock, expr } lvl binds body =
  let
    bindsArray = NonEmptyArray.toArray binds
    newMbLoop = case mbLoop of
      Just l | Array.any (\(Tuple (Ident n) _) -> sanitizeIdent n == l.name) bindsArray -> Nothing
      _ -> mbLoop
    tryNonRecSingleton _ = case bindsArray of
      [ Tuple (Ident n) val ] | not (Set.member (sanitizeIdent n) (freeVariables val)) ->
        let letExpr = NeutralExpr (Let (Just (Ident n)) lvl val body)
            rawCode = emitExpr renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound alive inEffectBlock letExpr
        in if inEffectBlock || continuesLoop currentMod mbLoop body then Just rawCode
           else Just (boxUnbox renames valueEnums globalClassFields currentMod (inferTypeExpr currentMod aritiesMap globalClassFields bound expr) (inferTypeExpr currentMod aritiesMap globalClassFields bound letExpr) rawCode)
      _ -> Nothing
    trySliceForwardGroup _ =
      if Map.isEmpty reuseContext.intArraySliceVars && Map.isEmpty reuseContext.numArraySliceVars && Map.isEmpty reuseContext.f32ArraySliceVars && Map.isEmpty reuseContext.boxedArraySliceVars then Nothing
      else case bindsArray of
        [ Tuple (Ident n) val ] ->
          let nSan = sanitizeIdent n
              rawFvs = Set.delete nSan (freeVariables val)
              expFvs = expandLocalFnCaptures reuseContext.localDirectFns rawFvs
              sliceCapCount = Array.length (Array.filter (\c -> Map.member c reuseContext.intArraySliceVars || Map.member c reuseContext.numArraySliceVars || Map.member c reuseContext.f32ArraySliceVars || Map.member c reuseContext.boxedArraySliceVars) (Array.fromFoldable expFvs))
              callsSliceLocalFn = Array.any (\v -> case Map.lookup v reuseContext.localDirectFns of
                Just lf -> not (Set.isEmpty lf.intSliceCaps) || not (Set.isEmpty lf.numSliceCaps) || not (Set.isEmpty lf.f32SliceCaps) || not (Set.isEmpty lf.boxedSliceCaps)
                Nothing -> false) (Array.fromFoldable rawFvs)
              isSimpleBodyCall = case stripCodegenWrappers body of
                NeutralExpr (App fn _) -> localVarName fn == Just nSan
                NeutralExpr (UncurriedApp fn _) -> localVarName fn == Just nSan
                _ -> false
          in if sliceCapCount > 0 && (callsSliceLocalFn || not isSimpleBodyCall || sliceCapCount >= 2)
               then tryEmitDirectGroupLetRec exprCtx bindsArray newMbLoop body
               else Nothing
        _ -> Nothing
    isEffectBind = Array.any (\(Tuple _ v) -> isEffectOrSTType (extractFinalRetType (inferTypeExpr currentMod aritiesMap globalClassFields bound v))) bindsArray
    fallback _ = case reuseContext.targetUnboxedRet of
      Just uk ->
        let boxed = emitExpr renames valueEnums currentMod allZeroArity boxCtx mbLoop aritiesMap globalClassFields bound alive inEffectBlock expr
            actualTy = inferTypeExpr currentMod aritiesMap globalClassFields bound expr
        in unboxRet renames valueEnums globalClassFields currentMod uk (boxUnbox renames valueEnums globalClassFields currentMod (boxedTyForUnboxed uk) actualTy boxed)
      Nothing -> emitGeneralLetRec exprCtx bindsArray newMbLoop body
  in firstLazyOr
    [ tryNonRecSingleton
    , \_ -> tryEmitInlineEffectLetRec exprCtx lvl bindsArray newMbLoop body
    , \_ -> tryEmitControlParallelLetRec emitExpr renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound alive lvl bindsArray body
    , \_ -> tryEmitInlinedMapMapValues exprCtx bindsArray body
    , trySliceForwardGroup
    , \_ -> if inEffectBlock && isEffectBind then tryEmitDirectGroupLetRec exprCtx bindsArray newMbLoop body else Nothing
    , \_ -> tryEmitDirectSingletonLetRec exprCtx bindsArray newMbLoop body
    , \_ -> if inEffectBlock && isEffectBind then Nothing else tryEmitDirectGroupLetRec exprCtx bindsArray newMbLoop body
    ] fallback

tryEmitInlineEffectLetRec :: ExprCtx -> Level -> Array (Tuple Ident NeutralExpr) -> Maybe LoopContext -> NeutralExpr -> Maybe String
tryEmitInlineEffectLetRec { emitExpr, renames, valueEnums, currentMod, allZeroArity, reuseContext, boxCtx, aritiesMap, globalClassFields, bound, alive, inEffectBlock } lvl bindsArray newMbLoop body =
  if not inEffectBlock || reuseContext.devMode then Nothing
  else case bindsArray of
    [ Tuple ident val ] ->
      let valTy = inferTypeExpr currentMod aritiesMap globalClassFields bound val
      in case matchInlineEffectLetRec currentMod valTy bindsArray body of
        Nothing -> Nothing
        Just info ->
          let
            nSan = info.name
            arity = Array.length info.params
            valFvs = Set.delete nSan (freeVariables val)
            mkRec b = NeutralExpr (LetRec lvl (NonEmptyArray.singleton (Tuple ident val)) b)
            reEmit e = Just (emitExpr renames valueEnums currentMod allZeroArity reuseContext newMbLoop aritiesMap globalClassFields bound alive true e)
            isSpecialArg a = case localVarName a of
              Just v -> Map.member v reuseContext.intSTArrVars || Map.member v reuseContext.intRefVars || Map.member v reuseContext.valRefVars
              Nothing -> false
            emitDirectCall callArgs =
              if Array.any isSpecialArg callArgs then Nothing
              else
                let
                  dedupedParams = dedupArgs info.params
                  Tuple refinedArgTypes _ = refineLetRecSignature valueEnums currentMod aritiesMap globalClassFields bound nSan arity dedupedParams info.argTypes info.retType [ callArgs ] info.rhsBody
                  paramPairs = Array.zip dedupedParams refinedArgTypes
                  outerRhsFvs = Set.difference (freeVariables info.rhsBody) (Set.fromFoldable (Array.snoc dedupedParams nSan))
                  argsFree = map freeVariables callArgs
                  initTemps = Array.mapWithIndex (\i argExpr ->
                    let subFree = Array.foldl Set.union Set.empty (Array.drop (i + 1) argsFree)
                        aAlive = Set.unions [ alive, outerRhsFvs, subFree ]
                        expTy = fromMaybe Any (Array.index refinedArgTypes i)
                        argTy = inferTypeExpr currentMod aritiesMap globalClassFields bound argExpr
                        aRaw = emitExpr renames valueEnums currentMod allZeroArity boxCtx Nothing aritiesMap globalClassFields bound aAlive false argExpr
                        aConv = boxUnbox renames valueEnums globalClassFields currentMod expTy argTy aRaw
                        tyStr = codegenExprTypeWithValueEnums valueEnums currentMod true expTy
                    in "    let __etco_init_" <> show i <> ": " <> tyStr <> " = " <> aConv <> ";\n"
                  ) callArgs
                  paramBinds = Array.mapWithIndex (\i (Tuple p ty) ->
                    if p == "_" then "    let _ = __etco_init_" <> show i <> ";\n"
                    else
                      let tyStr = codegenExprTypeWithValueEnums valueEnums currentMod true ty
                      in "    let mut " <> sanitizeIdent p <> ": " <> tyStr <> " = __etco_init_" <> show i <> ";\n"
                  ) paramPairs
                  innerBound = Array.foldl (\b (Tuple p ty) ->
                    if p == "_" then b else Map.insert (sanitizeIdent p) ty b
                  ) bound paramPairs
                  loopLabel = "'__purust_etco_" <> nSan
                  loopCtx = { name: nSan, params: dedupedParams, view: Nothing, tco: true, impl: Nothing, captures: [], int32Vars: Set.empty }
                  loopReuse = (shadowReuseVars dedupedParams reuseContext)
                    { tcoLoopLabel = Just loopLabel, countedLoopBounds = Nothing, sliceBce = Nothing, altFailJoin = Nothing }
                  loopAlive = Set.union alive outerRhsFvs
                  bodyCode = emitExpr renames valueEnums currentMod allZeroArity loopReuse (Just loopCtx) aritiesMap globalClassFields innerBound loopAlive true info.rhsBody
                in Just ("{\n" <> String.joinWith "" initTemps <> String.joinWith "" paramBinds <> "    " <> loopLabel <> ": loop {\n        break " <> bodyCode <> ";\n    }\n}")
          in case extractSelfCallArgsEff nSan arity body of
            Just callArgs -> emitDirectCall callArgs
            Nothing -> case body of
              NeutralExpr (Typed _ inner) -> reEmit (mkRec inner)
              NeutralExpr (Syn.TypeApp inner _) -> reEmit (mkRec inner)
              NeutralExpr (EffectDefer inner) -> reEmit (mkRec inner)
              NeutralExpr (UncurriedEffectAbs [] inner) -> reEmit (mkRec inner)
              NeutralExpr (EffectBind ebMbId ebLvl ebVal ebCont) ->
                let bNm = localIdentOf ebMbId ebLvl
                in if not (Set.member nSan (freeVariables ebVal)) && bNm /= nSan && not (Set.member bNm valFvs) then
                     reEmit (NeutralExpr (EffectBind ebMbId ebLvl ebVal (mkRec ebCont)))
                   else if not (Set.member nSan (freeVariables ebCont)) then
                     reEmit (NeutralExpr (EffectBind ebMbId ebLvl (mkRec ebVal) ebCont))
                   else Nothing
              NeutralExpr (Let lMbId lLvl lVal lBody) ->
                let bNm = localIdentOf lMbId lLvl
                in if not (Set.member nSan (freeVariables lVal)) && bNm /= nSan && not (Set.member bNm valFvs) then
                     reEmit (NeutralExpr (Let lMbId lLvl lVal (mkRec lBody)))
                   else if not (Set.member nSan (freeVariables lBody)) then
                     case stripEffectWrappers lBody of
                       NeutralExpr (EffectBind ebMbId ebLvl ebVal ebCont)
                         | localVarName (stripEffectWrappers ebVal) == Just bNm
                         , not (Set.member bNm (freeVariables ebCont)) ->
                             reEmit (NeutralExpr (EffectBind ebMbId ebLvl (mkRec lVal) ebCont))
                       other | localVarName other == Just bNm -> reEmit (mkRec lVal)
                       _ -> Nothing
                   else Nothing
              NeutralExpr (Branch bs def)
                | not (Array.any (\(Pair c _) -> Set.member nSan (freeVariables c)) (NonEmptyArray.toArray bs)) ->
                    let bs' = map (\(Pair c a) -> Pair c (if Set.member nSan (freeVariables a) then mkRec a else a)) bs
                        def' = if Set.member nSan (freeVariables def) then mkRec def else def
                    in reEmit (NeutralExpr (Branch bs' def'))
              _ -> Nothing
    _ -> Nothing

tryEmitDirectSingletonLetRec :: ExprCtx -> Array (Tuple Ident NeutralExpr) -> Maybe LoopContext -> NeutralExpr -> Maybe String
tryEmitDirectSingletonLetRec exprCtx@{ currentMod, aritiesMap, globalClassFields, bound } bindsArray newMbLoop body =
  case bindsArray of
    [ Tuple (Ident n) val ] ->
      let nSan = sanitizeIdent n
          valTy = inferTypeExpr currentMod aritiesMap globalClassFields bound val
          isSelfRecursive = Set.member nSan (freeVariables val)
      in case extractLetRecAbs valTy val of
        Just lrInfo | isSelfRecursive && Array.length lrInfo.argTypes > 0 ->
          let allArgTypes = lrInfo.argTypes
              retType = lrInfo.retType
              arity = Array.length allArgTypes
              innerExpr = simplifySingleTagSelfLet nSan arity (simplifyCtorLets 8 (inlineLeadingJoins lrInfo.body))
          in if not (directSelfCallsOnly nSan arity innerExpr) then Nothing
             else emitSingletonWorker exprCtx nSan arity lrInfo.params allArgTypes retType val innerExpr newMbLoop body
        _ -> Nothing
    _ -> Nothing

emitSingletonWorker
  :: ExprCtx -> String -> Int -> Array String -> Array ExprType -> ExprType -> NeutralExpr -> NeutralExpr -> Maybe LoopContext -> NeutralExpr -> Maybe String
emitSingletonWorker exprCtx@{ emitExpr, renames, valueEnums, currentMod, allZeroArity, reuseContext, boxCtx, aritiesMap, globalClassFields, bound, alive, inEffectBlock } nSan arity paramsArr allArgTypes retType val innerExpr newMbLoop body =
  let
    extractSelfCallArgs e = case stripCodegenWrappers e of
      NeutralExpr (App fn callArgs) | localVarName fn == Just nSan && NonEmptyArray.length callArgs == arity -> Just (NonEmptyArray.toArray callArgs)
      NeutralExpr (UncurriedApp fn callArgs) | localVarName fn == Just nSan && Array.length callArgs == arity -> Just callArgs
      _ -> Nothing
    matchBodyCall = case extractSelfCallArgs body of
      Just callArgs | not (Set.member nSan (Array.foldl Set.union Set.empty (map freeVariables callArgs))) -> Just (Left callArgs)
      _ -> case stripCodegenWrappers body of
        NeutralExpr (Let bMbId bLvl callExpr restBody)
          | Just callArgs <- extractSelfCallArgs callExpr
          , not (Set.member nSan (Array.foldl Set.union Set.empty (map freeVariables callArgs)))
          , not (Set.member nSan (freeVariables restBody)) ->
              Just (Right { bMbId, bLvl, callExpr, callArgs, restBody })
        _ -> Nothing
    dedupedParams = dedupArgs paramsArr
    omittedCaptures = Set.fromFoldable (Array.snoc dedupedParams nSan)
    capturedSet = expandLocalFnCaptures reuseContext.localDirectFns (Set.difference (freeVariables val) omittedCaptures)
    capturedArr = Array.filter (\v -> not (Map.member v aritiesMap) && not (Set.member v allZeroArity)) (Array.fromFoldable capturedSet)
    entryCalls = case matchBodyCall of
      Just (Left callArgs) -> [ callArgs ]
      Just (Right info) -> [ info.callArgs ]
      Nothing | directSelfCallsOnly nSan arity body -> collectSelfCalls nSan arity body
      Nothing | inEffectBlock, NeutralExpr (EffectPure pureInner) <- stripCodegenWrappers body, directSelfCallsOnly nSan arity pureInner -> collectSelfCalls nSan arity pureInner
      Nothing -> []
    Tuple refinedArgTypes refinedRetType = refineLetRecSignature valueEnums currentMod aritiesMap globalClassFields bound nSan arity dedupedParams allArgTypes retType entryCalls innerExpr
    viewCandidate = intViewCandidate valueEnums currentMod aritiesMap globalClassFields bound capturedArr innerExpr
    int32ViewContext = viewCandidate >>= \vc -> if vc.emitIntView then Just { source: vc.source, arg: "__purust_view", boxed: false, int32: true, elemVar: Nothing } else Nothing
    intViewContext = viewCandidate >>= \vc -> if vc.emitIntView then Just { source: vc.source, arg: "__purust_view", boxed: false, int32: false, elemVar: Nothing } else Nothing
    boxedViewContext = map (\vc -> { source: vc.source, arg: "__purust_view", boxed: true, int32: false, elemVar: Nothing }) viewCandidate
    fnName = nSan <> "_impl"
    paramPairs = Array.zip dedupedParams refinedArgTypes
    workerStrBorrowParams = Set.fromFoldable $ Array.mapMaybe (\(Tuple i (Tuple p ty)) ->
      let pSan = sanitizeIdent p
          initLive = Set.insert pSan reuseContext.borrowedStrVars
      in if unwrapType ty == String && pSan /= "_"
            && strVarIsBorrowSafe currentMod aritiesMap reuseContext.strBorrowFns (Just { name: nSan, arity, safeIdx: i }) pSan innerExpr
            && selfStrArgsOutliveLoop currentMod aritiesMap nSan arity i initLive innerExpr
         then Just i else Nothing
    ) (Array.mapWithIndex Tuple paramPairs)
    workerStrBorrowNames = Set.fromFoldable $ Array.mapMaybe (\(Tuple i (Tuple p _)) ->
      if Set.member i workerStrBorrowParams then Just (sanitizeIdent p) else Nothing
    ) (Array.mapWithIndex Tuple paramPairs)
    flatMapFoldSpec =
      if isJust viewCandidate || not (Set.isEmpty workerStrBorrowParams) || Array.null entryCalls then Nothing
      else extractInOrderMapFoldLetRec nSan dedupedParams innerExpr >>= \fmSpec ->
        let allEntryFlat kind = Array.all (\cArgs -> case Array.index cArgs fmSpec.mapIdx >>= localVarName of
              Just nm -> Map.lookup nm reuseContext.flatMapVars == Just kind
              Nothing -> false) entryCalls
            mkSpec flatKind = { accIdx: fmSpec.accIdx, mapIdx: fmSpec.mapIdx, accParam: fmSpec.accParam, stepExpr: fmSpec.stepExpr, flatKind }
        in Array.find allEntryFlat [ FlatSortedMap, FlatStrHashMap, FlatStrBorrowedHashMap, FlatStrIntBorrowedHashMap, FlatTupleHashMap, FlatTupleBorrowedIntHashMap ] # map mkSpec
    anyMapFoldSpec =
      if isJust flatMapFoldSpec || isJust viewCandidate || not (Set.isEmpty workerStrBorrowParams) then Nothing
      else extractInOrderMapFoldLetRec nSan dedupedParams innerExpr >>= \fmSpec ->
        let mapPfx = if currentMod == "Data_Map_Internal" then "crate::" else "Purs_Data_Map_Internal::"
            mapRepr = codegenExprTypeWithValueEnums valueEnums currentMod false (fromMaybe Any (Array.index refinedArgTypes fmSpec.mapIdx))
        in if mapRepr == "std::rc::Rc<" <> mapPfx <> "Map>" then Just fmSpec else Nothing
    innerBound = Array.foldl (\b (Tuple p ty) -> Map.insert (sanitizeIdent p) ty b) bound paramPairs
    plainLoop = isNothing flatMapFoldSpec && isNothing anyMapFoldSpec && isNothing viewCandidate && Set.isEmpty workerStrBorrowParams
    linearMapParam = if not plainLoop then Nothing else analyzeLinearLoopMap valueEnums currentMod reuseContext.localOrdKinds aritiesMap globalClassFields bound innerBound entryCalls nSan paramPairs innerExpr
    roDenseMaps =
      if not plainLoop || reuseContext.devMode then []
      else
        let roCapPairs = Array.filter (\(Tuple c _) -> let cs = sanitizeIdent c in not (Map.member cs reuseContext.linearLoopMaps) && not (Map.member cs reuseContext.flatMapVars)) (map (\c -> Tuple c (fromMaybe Any (Map.lookup c bound))) capturedArr)
        in analyzeRoDenseIntMaps valueEnums currentMod reuseContext.localOrdKinds reuseContext.roStrMapFns aritiesMap nSan roCapPairs innerExpr
    stackListParam =
      if not plainLoop || Map.isEmpty reuseContext.localStackAdts || isJust reuseContext.activeArena then Nothing
      else analyzeStackListParam valueEnums currentMod reuseContext.localStackAdts aritiesMap globalClassFields innerBound nSan paramPairs innerExpr
    twoListQueueParam =
      if not plainLoop || isJust stackListParam || not (Map.member "Data_List_Types_Cons" aritiesMap) then Nothing
      else analyzeTwoListQueueParam valueEnums currentMod reuseContext.localCtorHelpers aritiesMap globalClassFields innerBound nSan paramPairs innerExpr
    arenaWorkerInfo = reuseContext.activeArena >>= \ar ->
      let repr = codegenExprTypeWithValueEnums valueEnums currentMod false
          arenaParamIdxs = Set.fromFoldable $ Array.catMaybes $ Array.mapWithIndex (\i (Tuple _ ty) ->
            if repr ty == ar.adt.rcRepr then Just i else Nothing
          ) paramPairs
          arenaParamNames = Set.fromFoldable $ Array.catMaybes $ Array.mapWithIndex (\i (Tuple p _) ->
            if Set.member i arenaParamIdxs && p /= "_" then Just (sanitizeIdent p) else Nothing
          ) paramPairs
          arenaCapNames = Set.fromFoldable (Array.filter (\c -> Set.member c ar.localArenaVars) capturedArr)
          retIsArena = repr refinedRetType == ar.adt.rcRepr
          retTupHasArena = case reuseContext.targetUnboxedRet of
            Just (UnboxedTuple t0 t1) -> repr t0 == ar.adt.rcRepr || repr t1 == ar.adt.rcRepr
            _ -> false
          takesArena = exprAllocatesInArena ar currentMod reuseContext innerExpr
          usesArena = takesArena || not (Set.isEmpty arenaParamIdxs) || not (Set.isEmpty arenaCapNames) || retIsArena || retTupHasArena
          fnArenaRefTy = "&'__a crate::" <> ar.adt.arenaEnumName <> "<'__a>"
          fnArenaParamTy = "&'__a purust_core::TypedArena<crate::" <> ar.adt.arenaEnumName <> "<'__a>>"
          workerAr = ar
            { lifetime = "'__a"
            , arenaRefTy = fnArenaRefTy
            , arenaParamTy = fnArenaParamTy
            , rcInParams = Set.empty
            , localArenaVars = Set.union arenaCapNames arenaParamNames
            }
      in if usesArena then Just { ar, workerAr, arenaParamIdxs, arenaCapNames, retIsArena, takesArena } else Nothing
    workerAdtBorrowParam =
      if not plainLoop || isJust linearMapParam || isJust stackListParam || isJust twoListQueueParam || isJust arenaWorkerInfo then Nothing
      else findWorkerAdtBorrowParam valueEnums currentMod aritiesMap nSan arity paramPairs refinedRetType innerExpr
    noSpecialContainer = isNothing flatMapFoldSpec && isNothing anyMapFoldSpec && isNothing linearMapParam && isNothing stackListParam && isNothing twoListQueueParam && isNothing viewCandidate
    allSelfCallsTail = goTail true innerExpr
      where
      goTail inTail e@(NeutralExpr syn') = case syn' of
        Typed _ inner -> goTail inTail inner
        Syn.TypeApp inner _ -> goTail inTail inner
        Let _ _ v b -> goTail false v && goTail inTail b
        Branch bs fb ->
          Array.all (\(Pair c a) -> goTail false c && goTail inTail a) (NonEmptyArray.toArray bs)
            && goTail inTail fb
        App fn args
          | localVarName fn == Just nSan ->
              inTail && NonEmptyArray.length args == arity && Array.all (goTail false) (NonEmptyArray.toArray args)
        UncurriedApp fn args
          | localVarName fn == Just nSan ->
              inTail && Array.length args == arity && Array.all (goTail false) args
        Local mbId lvl -> localIdentOf mbId lvl /= nSan
        _ -> Array.all (goTail false) (exprChildren e)
    closedRecByIdx =
      if not noSpecialContainer || isNothing matchBodyCall || isJust workerAdtBorrowParam || isJust arenaWorkerInfo || reuseContext.devMode || not allSelfCallsTail
        || not (hasTailSelfCall currentMod (Just { name: nSan, params: dedupedParams, view: Nothing, tco: true, impl: Nothing, captures: [], int32Vars: Set.empty }) innerExpr)
      then Map.empty
      else Map.fromFoldable $ Array.catMaybes $ Array.mapWithIndex (\i (Tuple p ty) ->
        let pSan = sanitizeIdent p
            resolveRec = case closedRecordStruct reuseContext.typedRecordLayouts renames reuseContext.knownRecordShapes ty of
              Just r -> Just r
              Nothing | unwrapType ty == Any -> case entryCalls of
                [ cArgs ] -> case Array.index cArgs i of
                  Just a -> closedRecordStruct reuseContext.typedRecordLayouts renames reuseContext.knownRecordShapes (inferTypeExpr currentMod aritiesMap globalClassFields bound a)
                  Nothing -> Nothing
                _ -> Nothing
              Nothing -> Nothing
        in if pSan == "_" || Set.member i workerStrBorrowParams
              || codegenExprTypeWithValueEnums valueEnums currentMod false ty /= "crate::UnknownType"
           then Nothing
           else case resolveRec of
             Just rec
               | rec.structName /= "Record_a"
               , recFields <- Array.fromFoldable rec.fieldSet
               , isAllCopyRecord reuseContext.typedRecordLayouts rec.structName recFields
               , isStackEligibleRecord reuseContext.typedRecordLayouts rec.structName recFields ->
                 Just (Tuple i { structName: rec.structName, fieldSet: rec.fieldSet })
             _ -> Nothing
      ) paramPairs
    rightClosedRecMb = case matchBodyCall of
      Just (Right { bMbId, bLvl, callExpr, restBody })
        | noSpecialContainer && isNothing workerAdtBorrowParam && isNothing arenaWorkerInfo && not reuseContext.devMode ->
            let bName = localIdentOf bMbId bLvl
                retCandidateTy = case closedRecordStruct reuseContext.typedRecordLayouts renames reuseContext.knownRecordShapes refinedRetType of
                  Just _ -> refinedRetType
                  Nothing -> inferTypeExpr currentMod aritiesMap globalClassFields bound callExpr
            in if bName == "_" || Set.member bName (boundNames restBody) || codegenExprTypeWithValueEnums valueEnums currentMod true retCandidateTy /= "crate::UnknownType"
               then Nothing
               else case closedRecordStruct reuseContext.typedRecordLayouts renames reuseContext.knownRecordShapes retCandidateTy of
                 Just retRec
                   | retRec.structName /= "Record_a"
                   , isStackEligibleRecord reuseContext.typedRecordLayouts retRec.structName (Array.fromFoldable retRec.fieldSet)
                   , not (Map.isEmpty closedRecByIdx) || shouldUnboxClosedRecLet currentMod reuseContext retRec.structName retRec.fieldSet bName restBody ->
                       Just retRec
                 _ -> Nothing
      _ -> Nothing
    localUnboxedRet = case matchBodyCall, reuseContext.targetUnboxedRet of
      Just (Right _), _ -> map (\r -> UnboxedClosedRecord r.structName) rightClosedRecMb
      Just (Left _), Just uk | isNothing flatMapFoldSpec && isNothing anyMapFoldSpec && isNothing viewCandidate && isNothing workerAdtBorrowParam && refinedRetMatchesUnboxed valueEnums currentMod aritiesMap refinedRetType uk -> Just uk
      Nothing, Just uk | not inEffectBlock && directSelfCallsOnly nSan arity body && allSelfCallsInTailPosition nSan arity body && isNothing flatMapFoldSpec && isNothing anyMapFoldSpec && isNothing viewCandidate && isNothing workerAdtBorrowParam && refinedRetMatchesUnboxed valueEnums currentMod aritiesMap refinedRetType uk -> Just uk
      _, _ -> Nothing
    snocStrParamsMap = if localUnboxedRet /= Just UnboxedStrArray || not noSpecialContainer || isNothing matchBodyCall then Map.empty else analyzeSnocStrParams valueEnums currentMod nSan paramPairs entryCalls innerExpr
    snocStrByIdx = Map.fromFoldable (map (\sv -> Tuple sv.paramIdx sv.vecVar) (Array.fromFoldable (Map.values snocStrParamsMap)))
    snocStrNames = map _.vecVar snocStrParamsMap
    snocVecParamsMap = if not (Map.isEmpty snocStrParamsMap) || not noSpecialContainer || isNothing matchBodyCall then Map.empty else analyzeSnocVecParams valueEnums currentMod nSan paramPairs entryCalls innerExpr
    snocVecByIdx = Map.fromFoldable (map (\sv -> Tuple sv.paramIdx sv.vecVar) (Array.fromFoldable (Map.values snocVecParamsMap)))
    snocVecNames = map _.vecVar snocVecParamsMap
    stackStrAccSet = if not noSpecialContainer || isNothing matchBodyCall then Set.empty else analyzeStackStrAccParams currentMod nSan workerStrBorrowParams paramPairs entryCalls innerExpr
    worklistTupleMap =
      if isJust flatMapFoldSpec || isJust anyMapFoldSpec || isJust stackListParam || isJust twoListQueueParam || isJust viewCandidate || not (Map.isEmpty snocVecParamsMap) || not (Map.isEmpty snocStrParamsMap) || not (Set.isEmpty stackStrAccSet) || isNothing matchBodyCall then Map.empty
      else analyzeWorklistTupleParams valueEnums currentMod nSan paramPairs innerExpr
    worklistByIdx = Map.fromFoldable (map (\wl -> Tuple wl.paramIdx wl) (Array.fromFoldable (Map.values worklistTupleMap)))
    activeSpineInit = case stackListParam, reuseContext.spineInitVec of
      Just sl, Just si | sl.paramName == si.slParamName -> Just si
      _, _ -> Nothing
    directLinearStrMap = case matchBodyCall, linearMapParam of
      Just _, Just lm | lm.kind == LinearStringMap || lm.kind == LinearStringIntMap ->
        Just { paramIdx: lm.paramIdx, isIntVal: lm.kind == LinearStringIntMap, varName: lm.varName }
      _, _ -> Nothing
    linearMapInitCode =
      (if isJust directLinearStrMap then "" else fromMaybe "" (map (emitLinearLoopMapInit currentMod) linearMapParam))
      <> String.joinWith "" (map (emitLinearLoopMapInit currentMod) roDenseMaps)
      <> fromMaybe "" (map (\sl -> case activeSpineInit of
           Just si -> String.replaceAll (Pattern "Vec::with_capacity(256)") (Replacement si.vecVar) (emitStackListInit currentMod true sl)
           Nothing -> emitStackListInit currentMod false sl) stackListParam)
      <> fromMaybe "" (map (emitTwoListQueueInit reuseContext.typedRecordLayouts renames reuseContext.knownRecordShapes currentMod) twoListQueueParam)
      <> String.joinWith "" (map (\wl -> "let mut " <> wl.nextVar <> ": " <> worklistVecRustType wl.fstKind wl.sndKind <> " = std::vec::Vec::new();\n        ") (Array.fromFoldable (Map.values worklistTupleMap)))
    stackListPopCode = fromMaybe "" (map (emitStackListPop currentMod) stackListParam)
    isRoStrMapCap c = case Map.lookup (sanitizeIdent c) reuseContext.linearLoopMaps of
      Just lm -> lm.kind == LinearRoStrHashMap && lm.varName == sanitizeIdent c
      Nothing -> false
    hasBorrowedStr = not (Set.isEmpty workerStrBorrowParams) || Array.any (\c -> Set.member c reuseContext.borrowedStrVars) capturedArr
    hasBorrowedAdt = isJust workerAdtBorrowParam
    hasArenaLt = isJust arenaWorkerInfo
    workerAsciiParams =
      if not noSpecialContainer || not (Map.member "Data_String_CodeUnits__charAt" aritiesMap || Map.member "Data_String_CodeUnits_slice" aritiesMap || Map.member "Data_String_CodeUnits__indexOfStartingAt" aritiesMap || Map.member "Data_String_CodeUnits__lastIndexOf" aritiesMap || Map.member "Data_String_CodeUnits__lastIndexOfStartingAt" aritiesMap) || Set.isEmpty workerStrBorrowParams then []
      else Array.filter (\i -> maybe false (\p -> paramIsInvariantInSelfCalls currentMod nSan i (sanitizeIdent p) innerExpr) (Array.index dedupedParams i)) (Array.sort (Array.fromFoldable workerStrBorrowParams))
    capAsciiParams =
      if not noSpecialContainer then []
      else Array.filter (\c -> Set.member c reuseContext.borrowedStrVars && Map.member c reuseContext.knownAsciiStrVars) capturedArr
    constAsciiName = case capAsciiParams, workerAsciiParams of
      [ c ], [] -> Just ("__PURUST_ASCII_CAP_" <> sanitizeIdent c)
      [], [ i ] -> Just ("__PURUST_ASCII_W_" <> show i)
      _, _ -> Nothing
    constAsciiTurbofish = maybe "" (\ca -> "::<" <> ca <> ">") constAsciiName
    ltParts = (if hasArenaLt then [ "'__a" ] else []) <> (if hasBorrowedStr then [ "'__ps" ] else []) <> (if hasBorrowedAdt then [ "'__pa" ] else []) <> Array.fromFoldable (map (\ca -> "const " <> ca <> ": bool") constAsciiName)
    ltDecl = if Array.null ltParts then "" else "<" <> String.joinWith ", " ltParts <> ">"
    strTyRef = if hasBorrowedStr then "&'__ps str" else "&str"
    capPairs = map (\c -> Tuple c (fromMaybe Any (Map.lookup c bound))) capturedArr
    trmcListFilterSpec =
      if not noSpecialContainer || isJust arenaWorkerInfo || isJust reuseContext.activeArena || not (Map.isEmpty snocVecParamsMap) || not (Map.isEmpty snocStrParamsMap) || not (Set.isEmpty stackStrAccSet) || not (Map.isEmpty worklistTupleMap) || isJust localUnboxedRet || not (Set.isEmpty workerStrBorrowParams) || isJust workerAdtBorrowParam then Nothing
      else analyzeTrmcListFilter valueEnums currentMod aritiesMap nSan paramPairs capPairs refinedRetType innerExpr
    mbAlwaysOkCtor =
      if not noSpecialContainer || isJust trmcListFilterSpec then Nothing
      else if allNonRecLeavesHaveCtor currentMod nSan (Array.length dedupedParams) "Right" innerExpr then Just "Right"
      else if allNonRecLeavesHaveCtor currentMod nSan (Array.length dedupedParams) "Just" innerExpr then Just "Just"
      else Nothing
    inPlaceCompactSpec =
      if not noSpecialContainer || not (Map.isEmpty snocStrParamsMap) || not (Set.isEmpty stackStrAccSet) || not (Map.isEmpty worklistTupleMap) || isJust mbAlwaysOkCtor || not (Set.isEmpty workerStrBorrowParams) || isJust workerAdtBorrowParam then Nothing
      else analyzeInPlaceCompact valueEnums currentMod nSan capturedArr paramPairs bound entryCalls snocVecParamsMap innerExpr
    directBor =
      if isJust flatMapFoldSpec || isJust anyMapFoldSpec || isJust trmcListFilterSpec then { refCaps: Set.empty, rcCaps: Set.empty, funcCaps: Set.empty }
      else
        let excl = Set.fromFoldable
              (map _.paramName roDenseMaps
                <> Array.fromFoldable (map _.arrVar inPlaceCompactSpec)
                <> Array.filter isRoStrMapCap capturedArr
                <> maybe [] (Array.fromFoldable <<< _.arenaCapNames) arenaWorkerInfo)
        in selectBorrowedCaps valueEnums currentMod reuseContext bound excl capturedArr [ innerExpr ]
    isDirectBor c = Set.member c directBor.refCaps || Set.member c directBor.rcCaps || Set.member c directBor.funcCaps
    isBorrowedUnboxedCap = case _ of
      UnboxedMaybeRef -> true
      UnboxedMaybeStrRef -> true
      UnboxedMaybeAdtRef _ -> true
      UnboxedScalarDelta _ -> true
      UnboxedRightTupleUnpacked _ _ _ -> true
      _ -> false
    workerReuseContext =
      let workerAsciiMap = case constAsciiName, workerAsciiParams of
            Just ca, [ i ] -> maybe Map.empty (\p -> Map.singleton (sanitizeIdent p) ca) (Array.index dedupedParams i)
            _, _ -> Map.fromFoldable $ Array.mapMaybe (\i -> map (\p -> Tuple (sanitizeIdent p) ("__purust_ascii_" <> show i)) (Array.index dedupedParams i)) workerAsciiParams
          capAsciiMap = case constAsciiName, capAsciiParams of
            Just ca, [ c ] -> Map.singleton c ca
            _, _ -> Map.fromFoldable (map (\c -> Tuple c ("__purust_cap_ascii_" <> sanitizeIdent c)) capAsciiParams)
          workerUnboxedVars = Map.filter (not <<< isBorrowedUnboxedCap) boxCtx.unboxedVars
          directRecCapMap = Map.fromFoldable $ Array.mapMaybe (\c ->
            map (\dr -> Tuple c (dr { ptrVar = sanitizeIdent c, isMut = false, stSlot = Nothing })) (Map.lookup c reuseContext.directRecPtrVars)
          ) capturedArr
          closedRecParamMap = Map.fromFoldable $ Array.catMaybes $ Array.mapWithIndex (\i (Tuple p _) ->
            let pSan = sanitizeIdent p
            in map (\rec -> Tuple pSan { structName: rec.structName, fieldSet: rec.fieldSet, ptrVar: "(&" <> pSan <> ")", isMut: false, stSlot: Nothing }) (Map.lookup i closedRecByIdx)
          ) paramPairs
          closedRecOwnedMap = Map.fromFoldable $ Array.catMaybes $ Array.mapWithIndex (\i (Tuple p _) ->
            let pSan = sanitizeIdent p
            in map (\_ -> Tuple pSan pSan) (Map.lookup i closedRecByIdx)
          ) paramPairs
          fnBaseCtx = (clearNestedFnLocals boxCtx)
            { knownAsciiStrVars = capAsciiMap
            , unboxedVars = workerUnboxedVars
            , directRecPtrVars = Map.union closedRecParamMap directRecCapMap
            , ownedDirectRecVars = closedRecOwnedMap
            , localCapAsciiLoops = if Array.null capAsciiParams then boxCtx.localCapAsciiLoops else Map.insert nSan capAsciiParams boxCtx.localCapAsciiLoops
            , borrowedRefValVars = directBor.refCaps
            , borrowedRcAdtVars = directBor.rcCaps
            , borrowedFuncVars = directBor.funcCaps
            , snocVecParams = snocVecNames, snocStrParams = snocStrNames, stackStrAccParams = stackStrAccSet
            , stackStrVars = Set.union boxCtx.stackStrVars stackStrAccSet, worklistTupleParams = worklistTupleMap
            }
          r1 = if Set.isEmpty workerStrBorrowParams then fnBaseCtx else fnBaseCtx { borrowedStrVars = Set.union fnBaseCtx.borrowedStrVars workerStrBorrowNames, localStrBorrowLoops = Map.insert nSan workerStrBorrowParams fnBaseCtx.localStrBorrowLoops, localStrAsciiLoops = if Array.null workerAsciiParams then fnBaseCtx.localStrAsciiLoops else Map.insert nSan workerAsciiParams fnBaseCtx.localStrAsciiLoops, knownAsciiStrVars = Map.union workerAsciiMap capAsciiMap }
          r2 = case workerAdtBorrowParam of
            Just ab -> r1 { borrowedAdtVars = Set.insert (sanitizeIdent (fromMaybe "" (Array.index dedupedParams ab.paramIdx))) r1.borrowedAdtVars, localAdtBorrowLoops = Map.insert nSan ab r1.localAdtBorrowLoops }
            Nothing -> r1
          r3 = case linearMapParam of
            Just lm -> r2 { linearLoopMaps = Map.insert lm.paramName { kind: lm.kind, varName: lm.varName } r2.linearLoopMaps }
            Nothing -> r2
          r4 = Array.foldl (\r rm -> r { linearLoopMaps = Map.insert rm.paramName { kind: rm.kind, varName: rm.varName } r.linearLoopMaps }) r3 roDenseMaps
          r5 = case stackListParam of
            Just sl -> r4 { stackListParams = Map.insert sl.paramName sl r4.stackListParams }
            Nothing -> r4
          r6 = case twoListQueueParam of
            Just ql -> r5 { twoListQueues = Map.insert ql.paramName ql r5.twoListQueues }
            Nothing -> r5
          r7 = case arenaWorkerInfo of
            Just aw -> r6 { activeArena = Just aw.workerAr, localArenaRecLoops = Map.insert nSan { arenaParamIdxs: aw.arenaParamIdxs, takesArena: aw.takesArena } r6.localArenaRecLoops }
            Nothing -> r6 { activeArena = Nothing }
      in case localUnboxedRet of
        Just uk -> r7 { targetUnboxedRet = Just uk, unboxedLocalRecs = Map.insert nSan uk r7.unboxedLocalRecs }
        Nothing -> r7
    bodyReuseContext =
      let r0 = if Array.null capAsciiParams then reuseContext else reuseContext { localCapAsciiLoops = Map.insert nSan capAsciiParams reuseContext.localCapAsciiLoops }
          r1 = if Set.isEmpty workerStrBorrowParams then r0 else r0 { localStrBorrowLoops = Map.insert nSan workerStrBorrowParams r0.localStrBorrowLoops, localStrAsciiLoops = if Array.null workerAsciiParams then r0.localStrAsciiLoops else Map.insert nSan workerAsciiParams r0.localStrAsciiLoops }
          r2 = case workerAdtBorrowParam of
            Just ab -> r1 { localAdtBorrowLoops = Map.insert nSan ab r1.localAdtBorrowLoops }
            Nothing -> r1
          r3 = case flatMapFoldSpec of
            Just fmSpec -> r2 { flatMapFoldLoops = Map.insert nSan { mapIdx: fmSpec.mapIdx, flatKind: fmSpec.flatKind } r2.flatMapFoldLoops }
            Nothing -> r2
          r4 = case arenaWorkerInfo of
            Just aw -> r3 { localArenaRecLoops = Map.insert nSan { arenaParamIdxs: aw.arenaParamIdxs, takesArena: aw.takesArena } r3.localArenaRecLoops }
            Nothing -> r3
      in case localUnboxedRet of
        Just uk -> r4 { unboxedLocalRecs = Map.insert nSan uk r4.unboxedLocalRecs }
        Nothing -> r4
    capturedArgs = map (\c ->
      case Map.lookup c reuseContext.directRecPtrVars of
        Just dr -> sanitizeIdent c <> ": &purust_core::" <> dr.structName
        Nothing ->
          let tyStr = case arenaWorkerInfo of
                Just aw | Set.member c aw.arenaCapNames -> aw.workerAr.arenaRefTy
                _ -> if Set.member c reuseContext.borrowedStrVars then strTyRef
                     else if isRoStrMapCap c then "&" <> (if currentMod == "Data_Map_Internal" then "crate::" else "Purs_Data_Map_Internal::") <> "__PurustRoStrHashMap<'_>"
                     else case Map.lookup c reuseContext.unboxedVars of
                       Just uk | not (isBorrowedUnboxedCap uk) -> unboxedRetRustType valueEnums currentMod uk
                       _ -> codegenExprTypeWithValueEnums valueEnums currentMod false (fromMaybe Any (Map.lookup c bound))
          in if isDirectBor c then sanitizeIdent c <> ": &" <> tyStr else "mut " <> sanitizeIdent c <> ": " <> tyStr) capturedArr
    funcArgs = Array.mapWithIndex (\i (Tuple p ty) ->
      let pSan = sanitizeIdent p
      in case Map.lookup i snocStrByIdx, Map.lookup i snocVecByIdx, Map.lookup i worklistByIdx of
        Just vecVar, _, _ -> "mut " <> vecVar <> ": purust_core::InlineStrArray"
        Nothing, Just vecVar, _ -> "mut " <> vecVar <> ": std::vec::Vec<crate::UnknownType>"
        Nothing, Nothing, Just wl -> "mut " <> wl.curVar <> ": " <> worklistVecRustType wl.fstKind wl.sndKind
        Nothing, Nothing, Nothing ->
          case arenaWorkerInfo of
            Just aw | Set.member i aw.arenaParamIdxs -> "mut " <> pSan <> ": " <> aw.workerAr.arenaRefTy
            _ ->
              if Set.member i workerStrBorrowParams then "mut " <> pSan <> ": " <> strTyRef
              else if Set.member pSan stackStrAccSet then "mut " <> pSan <> ": purust_core::StackStr<64>"
              else case workerAdtBorrowParam of
                Just ab | i == ab.paramIdx -> "mut " <> pSan <> ": &'__pa " <> ab.innerAdt
                _ -> case directLinearStrMap of
                  Just dlsm | i == dlsm.paramIdx ->
                    let mapPfx = if currentMod == "Data_Map_Internal" then "crate::" else "Purs_Data_Map_Internal::"
                        valTyStr = if dlsm.isIntVal then "<i64>" else ""
                    in "mut " <> dlsm.varName <> ": " <> mapPfx <> "__PurustLinearStringMap" <> valTyStr
                  _ -> case Map.lookup i closedRecByIdx of
                    Just rec -> "mut " <> pSan <> ": purust_core::" <> rec.structName
                    Nothing -> "mut " <> pSan <> ": " <> codegenExprTypeWithValueEnums valueEnums currentMod false ty) paramPairs
    capAsciiDecls = if isJust constAsciiName then [] else map (\c -> "__purust_cap_ascii_" <> sanitizeIdent c <> ": bool") capAsciiParams
    asciiWorkerArgs = if isJust constAsciiName then [] else map (\i -> "__purust_ascii_" <> show i <> ": bool") workerAsciiParams
    spineInitArgDecl = case activeSpineInit of
      Just si -> [ "mut " <> si.vecVar <> ": std::vec::Vec<" <> si.elemRepr <> ">" ]
      Nothing -> []
    arenaLeadDecls = case arenaWorkerInfo of
      Just aw | aw.takesArena -> [ "__purust_arena: " <> aw.workerAr.arenaParamTy ]
      _ -> []
    arenaLeadNames = case arenaWorkerInfo of
      Just aw | aw.takesArena -> [ "__purust_arena" ]
      _ -> []
    allArgsCode = String.joinWith ", " (arenaLeadDecls <> capturedArgs <> funcArgs <> capAsciiDecls <> asciiWorkerArgs <> spineInitArgDecl)
    funcArgNames = Array.mapWithIndex (\i (Tuple p _) -> case Map.lookup i snocStrByIdx, Map.lookup i snocVecByIdx, Map.lookup i worklistByIdx of
      Just vecVar, _, _ -> vecVar
      Nothing, Just vecVar, _ -> vecVar
      Nothing, Nothing, Just wl -> wl.curVar
      Nothing, Nothing, Nothing -> sanitizeIdent p) paramPairs
    allArgNames = String.joinWith ", " (arenaLeadNames <> map sanitizeIdent capturedArr <> funcArgNames <> (if isJust constAsciiName then [] else map (\c -> "__purust_cap_ascii_" <> sanitizeIdent c) capAsciiParams <> map (\i -> "__purust_ascii_" <> show i) workerAsciiParams) <> Array.fromFoldable (map _.vecVar activeSpineInit))
    retTyStr = case localUnboxedRet of
      Just uk -> unboxedRetRustTypeInArena (map _.workerAr arenaWorkerInfo) valueEnums currentMod uk
      Nothing -> case arenaWorkerInfo of
        Just aw | aw.retIsArena -> aw.workerAr.arenaRefTy
        _ -> codegenExprTypeWithValueEnums valueEnums currentMod true refinedRetType
    borrowedStrCapSet = Set.fromFoldable (Array.filter (\c -> Set.member c reuseContext.borrowedStrVars) capturedArr)
    mkLoop vw = Just { name: nSan, params: dedupedParams, view: vw, tco: true, impl: Just { name: fnName, result: refinedRetType, paramTypes: refinedArgTypes, borrowedStrCaps: borrowedStrCapSet, borrowedRefCaps: directBor.refCaps, borrowedRcCaps: directBor.rcCaps, borrowedFuncCaps: directBor.funcCaps }, captures: map sanitizeIdent capturedArr, int32Vars: Set.empty }
    workerLoop = mkLoop Nothing
    i32Names = if isNothing trmcListFilterSpec && isNothing anyMapFoldSpec && hasTailSelfCall currentMod workerLoop innerExpr then selectInt32LoopVars currentMod nSan paramPairs capPairs innerExpr else []
    i32Set = Set.fromFoldable i32Names
    loopBodyAlive = Set.fromFoldable capturedArr
    loopVarying = varyingLoopParams currentMod nSan dedupedParams innerExpr
    asciiHoist = hoistLoopAsciiStrs currentMod workerReuseContext innerBound loopVarying innerExpr
    workerReuseWithAscii = case mbAlwaysOkCtor of
      Just okC -> asciiHoist.reuse { loopAlwaysOkCtor = Map.insert nSan okC asciiHoist.reuse.loopAlwaysOkCtor }
      Nothing -> asciiHoist.reuse
    renderLoopBodyWith curReuse loopCtx =
      let raw = emitExpr renames valueEnums currentMod allZeroArity curReuse loopCtx aritiesMap globalClassFields innerBound loopBodyAlive false innerExpr
      in if continuesLoop currentMod loopCtx innerExpr || isJust localUnboxedRet || fromMaybe false (map _.retIsArena arenaWorkerInfo) then raw
         else boxUnbox renames valueEnums globalClassFields currentMod refinedRetType (inferTypeExpr currentMod aritiesMap globalClassFields innerBound innerExpr) raw
    renderWrappedLoopWith baseR lCtx =
      let wrapSl = wrapHoistedLoopArraySlices valueEnums currentMod globalClassFields baseR innerBound (maybe loopVarying (\v -> Set.insert v.source loopVarying) (lCtx >>= _.view)) innerExpr
          loopHeadFor raw = if isJust mbAlwaysOkCtor then "'__purust_tco_" <> nSan <> ": loop {\n            " else tcoLoopHead nSan raw <> "\n            "
          emitWithInPlace curLCtx = case inPlaceCompactSpec of
            Just ip | fromMaybe true (map (isNothing <<< _.view) curLCtx) && stackListPopCode == "" ->
              let fastRaw = renderLoopBodyWith (baseR { inPlaceCompact = Just ip, suffixCopySpec = Just ip }) curLCtx
                  fastLoop = loopHeadFor fastRaw <> "break " <> fastRaw <> ";\n        }"
                  slowLoop = wrapSl (\r -> let raw = renderLoopBodyWith (r { suffixCopySpec = Just ip }) curLCtx in loopHeadFor raw <> "break " <> raw <> ";\n        }")
                  canColdSlow = fromMaybe true (map (Set.isEmpty <<< _.int32Vars) curLCtx) && linearMapInitCode == ""
                  slowArm = if canColdSlow then "#[cold]\n        #[inline(never)]\n        fn __ip_slow" <> ltDecl <> "(" <> allArgsCode <> ") -> " <> retTyStr <> " {\n            " <> asciiHoist.decls <> slowLoop <> "\n        }\n        __ip_slow" <> constAsciiTurbofish <> "(" <> allArgNames <> ")" else slowLoop
              in (if canColdSlow then "" else asciiHoist.decls) <> "if matches!(&" <> ip.arrVar <> ", purust_core::Value::Array(__ip_chk) if __ip_chk.is_unique()) {\n        " <> (if canColdSlow then asciiHoist.decls else "") <> "let mut " <> ip.rcVar <> " = { let mut __ip_md = std::mem::ManuallyDrop::new(" <> ip.arrVar <> "); match &mut *__ip_md { purust_core::Value::Array(__r) => unsafe { std::ptr::read(__r) }, _ => unreachable!() } };\n        let mut " <> ip.vecVar <> " = std::mem::take(perceus_ptr::PerceusPtr::get_mut(&mut " <> ip.rcVar <> ").unwrap());\n        let mut " <> ip.writeVar <> ": usize = 0;\n        " <> fastLoop <> "\n    } else {\n        " <> slowArm <> "\n    }"
            _ -> case stackListParam >>= \sl -> map (Tuple sl) (analyzeLazyStackListBranch currentMod nSan sl innerExpr) of
              Just (Tuple sl lazyBr) | fromMaybe true (map (isNothing <<< _.view) curLCtx) ->
                let emitArm armR armE =
                      let raw = emitExpr renames valueEnums currentMod allZeroArity armR curLCtx aritiesMap globalClassFields innerBound loopBodyAlive false armE
                      in if continuesLoop currentMod curLCtx armE || isJust localUnboxedRet then raw else boxUnbox renames valueEnums globalClassFields currentMod refinedRetType (inferTypeExpr currentMod aritiesMap globalClassFields innerBound armE) raw
                    condAlive = Set.unions [ loopBodyAlive, freeVariables lazyBr.thenArm, freeVariables lazyBr.elseArm ]
                in asciiHoist.decls <> wrapSl (\r ->
                     let lazyR = r { stackListParams = Map.insert sl.paramName (sl { lazyUnpopped = true }) r.stackListParams }
                         condRaw = emitExpr renames valueEnums currentMod allZeroArity r (map (\l -> l { tco = false }) curLCtx) aritiesMap globalClassFields innerBound condAlive false lazyBr.cond
                         condCode = boxUnbox renames valueEnums globalClassFields currentMod Boolean (inferTypeExpr currentMod aritiesMap globalClassFields innerBound lazyBr.cond) condRaw
                         thenBody = if lazyBr.popInThen then stackListPopCode <> emitArm r lazyBr.thenArm else emitArm lazyR lazyBr.thenArm
                         elseBody = if lazyBr.popInThen then emitArm lazyR lazyBr.elseArm else stackListPopCode <> emitArm r lazyBr.elseArm
                     in loopHeadFor (thenBody <> elseBody) <> "break if " <> condCode <> " {\n            " <> thenBody <> "\n        } else {\n            " <> elseBody <> "\n        };\n        }")
              _ -> asciiHoist.decls <> wrapSl (\r -> let raw = renderLoopBodyWith r curLCtx in let fb = loopHeadFor raw <> stackListPopCode <> "break " <> raw <> ";\n        }" in if stackListPopCode == "" && isNothing mbAlwaysOkCtor && isNothing arenaWorkerInfo then fromMaybe fb (tryWrapTcoSliceBce { emitExpr, renames, valueEnums, currentMod, allZeroArity, curReuse: r, lCtx: curLCtx, aritiesMap, globalClassFields, loopBound: innerBound, loopLive: loopBodyAlive, loopName: nSan, params: dedupedParams, varyingVars: loopVarying, retType: refinedRetType, mbUnboxedRet: localUnboxedRet, body: innerExpr, fallbackLoopCode: fb }) else fb)
          b64 = emitWithInPlace lCtx
          b32Raw = if Array.null i32Names then "" else emitWithInPlace (map (\l -> l { int32Vars = i32Set }) lCtx)
          stridedI32Mb =
            if fromMaybe true (map (isJust <<< _.view) lCtx) || stackListPopCode /= "" || linearMapInitCode /= "" || isJust mbAlwaysOkCtor || isJust localUnboxedRet then Nothing
            else tryEmitStridedI32Loop exprCtx workerReuseWithAscii innerBound loopBodyAlive nSan dedupedParams refinedRetType i32Set asciiHoist.decls innerExpr lCtx b32Raw
          b32 = if Array.null i32Names then "" else fromMaybe (renderCyclicViewLoop exprCtx workerReuseWithAscii innerBound loopBodyAlive nSan paramPairs capPairs refinedRetType localUnboxedRet i32Names i32Set viewCandidate innerExpr lCtx b32Raw) stridedI32Mb
      in Tuple b64 b32
    renderWrappedLoop = renderWrappedLoopWith workerReuseWithAscii
    hoistedAsciiPairs =
      if isJust viewCandidate || isJust flatMapFoldSpec || isJust anyMapFoldSpec || isJust trmcListFilterSpec then []
      else Array.filter (\(Tuple s _) -> exprCallsCharAt currentMod s innerExpr)
        (case constAsciiName, capAsciiParams, workerAsciiParams of
          Just ca, [ c ], [] -> [ Tuple c ca ]
          Just ca, [], [ i ] -> Array.fromFoldable (map (\p -> Tuple (sanitizeIdent p) ca) (Array.index dedupedParams i))
          _, _, _ ->
            map (\c -> Tuple c ("__purust_cap_ascii_" <> sanitizeIdent c)) capAsciiParams
              <> Array.mapMaybe (\i -> map (\p -> Tuple (sanitizeIdent p) ("__purust_ascii_" <> show i)) (Array.index dedupedParams i)) workerAsciiParams)
    Tuple boxedBody wrappedBodyI32 = renderWrappedLoop workerLoop
    rawFisSpec =
      if Array.null hoistedAsciiPairs || isJust viewCandidate || stackListPopCode /= "" || linearMapInitCode /= "" || isJust mbAlwaysOkCtor || isNothing matchBodyCall then Nothing
      else analyzeFusedInlineStr valueEnums currentMod nSan paramPairs workerStrBorrowParams snocStrParamsMap stackStrAccSet localUnboxedRet innerExpr
    fusedInlineStrSpec = case rawFisSpec of
      Just fis | not (String.contains (Pattern (fnName <> "(")) (wrappedBodyI32 <> boxedBody)) -> Just fis
      _ -> Nothing
    fisOmitIdxSet = case fusedInlineStrSpec of
      Just fis ->
        Set.fromFoldable $ Array.catMaybes (Array.mapWithIndex (\i (Tuple p _) ->
          let ps = sanitizeIdent p
          in if ps == fis.curParam || ps == fis.accParam then Just i else Nothing
        ) paramPairs)
      Nothing -> Set.empty
    effFuncArgs = Array.catMaybes (Array.mapWithIndex (\i a -> if Set.member i fisOmitIdxSet then Nothing else Just a) funcArgs)
    effFuncArgNames = Array.catMaybes (Array.mapWithIndex (\i a -> if Set.member i fisOmitIdxSet then Nothing else Just a) funcArgNames)
    effAllArgsCode = String.joinWith ", " (arenaLeadDecls <> capturedArgs <> effFuncArgs <> capAsciiDecls <> asciiWorkerArgs <> spineInitArgDecl)
    effAllArgNames = String.joinWith ", " (arenaLeadNames <> map sanitizeIdent capturedArr <> effFuncArgNames <> (if isJust constAsciiName then [] else map (\c -> "__purust_cap_ascii_" <> sanitizeIdent c) capAsciiParams <> map (\i -> "__purust_ascii_" <> show i) workerAsciiParams) <> Array.fromFoldable (map _.vecVar activeSpineInit))
    workerMainBody =
      if Array.null hoistedAsciiPairs then wrapInt32LoopBodies i32Names wrappedBodyI32 boxedBody
      else
        let fastReuse = workerReuseWithAscii { knownAsciiStrVars = Array.foldl (\m (Tuple s _) -> Map.insert s "true" m) workerReuseWithAscii.knownAsciiStrVars hoistedAsciiPairs }
            cond = String.joinWith " && " (map (\(Tuple _ fl) -> fl) hoistedAsciiPairs)
        in case fusedInlineStrSpec of
          Just fis ->
            let Tuple fis64 fis32 = renderWrappedLoopWith (fastReuse { fusedInlineStr = Just fis }) workerLoop
                shadowDecls = String.joinWith "" (map (\p -> "let mut " <> p <> " = " <> p <> "; ") fis.shadowParams)
                accVecVar = fromMaybe ("__sv_" <> fis.accParam) (map _.vecVar (Map.lookup fis.accParam snocStrParamsMap))
            in "if " <> cond <> " {\n            '" <> fis.spillLabel <> ": {\n                let mut __fia_out = purust_core::InlineStrArray::new();\n                let __fia_buf: *mut u8 = match &mut __fia_out { purust_core::InlineStrArray::Inline { buf, .. } => buf.as_mut_ptr() as *mut u8, _ => unsafe { std::hint::unreachable_unchecked() } };\n                let mut __fia_ends = [0u8; 8];\n                let mut __fia_blen: usize = 0;\n                let mut __fia_cnt: usize = 0;\n                " <> shadowDecls <> "\n                return " <> wrapInt32LoopBodies i32Names fis32 fis64 <> ";\n            }\n        }\n        #[cold]\n        #[inline(never)]\n        fn __fia_slow" <> ltDecl <> "(" <> effAllArgsCode <> ") -> " <> retTyStr <> " {\n            let mut " <> fis.curParam <> ": purust_core::StackStr<64> = purust_core::StackStr::new();\n            let mut " <> accVecVar <> ": purust_core::InlineStrArray = purust_core::InlineStrArray::new();\n            " <> wrapInt32LoopBodies i32Names wrappedBodyI32 boxedBody <> "\n        }\n        __fia_slow" <> constAsciiTurbofish <> "(" <> effAllArgNames <> ")"
          Nothing ->
            let Tuple fast64 fast32 = renderWrappedLoopWith fastReuse workerLoop
            in "if " <> cond <> " {\n            " <> wrapInt32LoopBodies i32Names fast32 fast64 <> "\n        } else {\n            " <> wrapInt32LoopBodies i32Names wrappedBodyI32 boxedBody <> "\n        }"
    boxedView32BodyMb = map (\_ -> renderWrappedLoop (mkLoop int32ViewContext)) int32ViewContext
    boxedViewBodyMb = map (\_ -> renderWrappedLoop (mkLoop intViewContext)) intViewContext
    boxedBViewBodyMb = map (\_ -> renderWrappedLoop (mkLoop boxedViewContext)) boxedViewContext
    dropViewSource = case viewCandidate of
      Just vc ->
        let srcSan = sanitizeIdent vc.source
            usedIn mb = maybe false (\(Tuple a b) -> containsIdentifier srcSan a || containsIdentifier srcSan b) mb
        in not (usedIn boxedView32BodyMb) && not (usedIn boxedViewBodyMb) && not (usedIn boxedBViewBodyMb)
      Nothing -> false
    viewCapturedArgs = case viewCandidate of
      Just vc | dropViewSource ->
        map (\c -> case Map.lookup c reuseContext.directRecPtrVars of
          Just dr -> sanitizeIdent c <> ": &purust_core::" <> dr.structName
          Nothing -> let t = if Set.member c reuseContext.borrowedStrVars then strTyRef else codegenExprTypeWithValueEnums valueEnums currentMod false (fromMaybe Any (Map.lookup c bound)) in if isDirectBor c then sanitizeIdent c <> ": &" <> t else "mut " <> sanitizeIdent c <> ": " <> t) (Array.filter (_ /= vc.source) capturedArr)
      _ -> capturedArgs
    viewAllArgsCode = String.joinWith ", " (viewCapturedArgs <> funcArgs)
    shouldInlineFn = isJust inPlaceCompactSpec || isJust fusedInlineStrSpec || (exprSizeWithin 90 innerExpr && hasTailSelfCall currentMod workerLoop innerExpr)
    specWorkerBoxCtx = (clearNestedFnLocals boxCtx)
      { borrowedRefValVars = directBor.refCaps
      , borrowedRcAdtVars = directBor.rcCaps
      , borrowedFuncVars = directBor.funcCaps
      , directRecPtrVars = Map.fromFoldable (Array.mapMaybe (\c -> map (\dr -> Tuple c (dr { ptrVar = sanitizeIdent c, isMut = false, stSlot = Nothing })) (Map.lookup c reuseContext.directRecPtrVars)) capturedArr)
      , unboxedVars = Map.filter (not <<< isBorrowedUnboxedCap) boxCtx.unboxedVars
      }
    specWorkerCtx = exprCtx { boxCtx = specWorkerBoxCtx }
    fnCode = firstLazyOr
      [ \_ -> map (emitFlatMapFoldWorker specWorkerCtx paramPairs refinedArgTypes refinedRetType capturedArgs loopBodyAlive fnName retTyStr) flatMapFoldSpec
      , \_ -> map (emitAnyMapFoldWorker specWorkerCtx dedupedParams refinedArgTypes refinedRetType loopBodyAlive fnName ltDecl allArgsCode retTyStr) anyMapFoldSpec
      , \_ -> map (emitTrmcListFilter emitExpr renames valueEnums currentMod allZeroArity specWorkerBoxCtx aritiesMap globalClassFields innerBound capturedArr fnName ltDecl allArgsCode retTyStr) trmcListFilterSpec
      ] (\_ -> (if shouldInlineFn then "#[inline]\n    " else "") <> "fn " <> fnName <> ltDecl <> "(" <> effAllArgsCode <> ") -> " <> retTyStr <> " {\n        " <> linearMapInitCode <> workerMainBody <> "\n    }")
    viewFnCode =
      fromMaybe "" (map (\(Tuple a b) -> "fn " <> fnName <> "_view8" <> ltDecl <> "(__purust_view: &[u8], " <> viewAllArgsCode <> ") -> " <> retTyStr <> " {\n        " <> wrapInt32LoopBodies i32Names b a <> "\n    }\n    ") boxedView32BodyMb)
      <> fromMaybe "" (map (\(Tuple a b) -> "fn " <> fnName <> "_view32" <> ltDecl <> "(__purust_view: &[i32], " <> viewAllArgsCode <> ") -> " <> retTyStr <> " {\n        " <> wrapInt32LoopBodies i32Names b a <> "\n    }\n    ") boxedView32BodyMb)
      <> fromMaybe "" (map (\(Tuple a b) -> "fn " <> fnName <> "_view" <> ltDecl <> "(__purust_view: &[i64], " <> viewAllArgsCode <> ") -> " <> retTyStr <> " {\n        " <> wrapInt32LoopBodies i32Names b a <> "\n    }\n    ") boxedViewBodyMb)
      <> fromMaybe "" (map (\(Tuple a b) -> "fn " <> fnName <> "_bview" <> ltDecl <> "(__purust_view: &[purust_core::Value], " <> viewAllArgsCode <> ") -> " <> retTyStr <> " {\n        " <> wrapInt32LoopBodies i32Names b a <> "\n    }") boxedBViewBodyMb)
    directCallEnv = { ctx: exprCtx, fnName, dedupedParams, refinedArgTypes, capturedArr, borrowedRefCaps: directBor.refCaps, borrowedRcCaps: directBor.rcCaps, borrowedFuncCaps: directBor.funcCaps, capAsciiParams, workerAsciiParams, snocStrByIdx, snocVecByIdx, worklistByIdx, closedRecByIdx, stackStrAccSet, workerStrBorrowParams, workerAdtBorrowParam, flatMapFoldSpec, hasInPlaceCompact: isJust inPlaceCompactSpec, isRoStrMapCap, activeSpineInitVec: map _.vecVar activeSpineInit, viewCandidate, dropViewSource, arenaCallSpec: map (\aw -> { ar: aw.ar, arenaParamIdxs: aw.arenaParamIdxs, takesArena: aw.takesArena }) arenaWorkerInfo, directLinearStrMap: map (\d -> { paramIdx: d.paramIdx, isIntVal: d.isIntVal }) directLinearStrMap, omitArgIdxs: fisOmitIdxSet }
    emitDirectCall = emitLetRecDirectCall directCallEnv
  in if Array.any (\c -> Set.member c reuseContext.sliceOnlyIntVars) capturedArr then Nothing
     else case matchBodyCall of
       Just (Left _) | inEffectBlock && (isJust reuseContext.targetUnboxedRet || isJust reuseContext.targetUnboxedEffScalar) ->
         Nothing
       Just (Left callArgs) ->
         let expectedTy = inferTypeExpr currentMod aritiesMap globalClassFields bound body
         in case tryEmitFusedHeadPeelFold emitExpr renames valueEnums currentMod allZeroArity reuseContext aritiesMap globalClassFields bound alive nSan paramPairs refinedRetType innerExpr callArgs of
           Just fusedHp ->
             let directCall = case reuseContext.targetUnboxedRet of
                   Just uk -> unboxRet renames valueEnums globalClassFields currentMod uk (boxUnbox renames valueEnums globalClassFields currentMod (boxedTyForUnboxed uk) refinedRetType fusedHp)
                   Nothing ->
                     if inEffectBlock then evalEffectCode (boxUnbox renames valueEnums globalClassFields currentMod Any refinedRetType fusedHp)
                     else boxUnbox renames valueEnums globalClassFields currentMod expectedTy refinedRetType fusedHp
             in Just directCall
           Nothing ->
             let rawDirect = emitDirectCall callArgs alive
                 directCall = case localUnboxedRet, reuseContext.targetUnboxedRet of
                   Just lk, Just tk -> if lk == tk then rawDirect else convertUnboxedRet reuseContext.typedRecordLayouts renames valueEnums globalClassFields currentMod lk tk rawDirect
                   Nothing, Just uk -> unboxRet renames valueEnums globalClassFields currentMod uk (boxUnbox renames valueEnums globalClassFields currentMod (boxedTyForUnboxed uk) refinedRetType rawDirect)
                   _, Nothing ->
                     if inEffectBlock then evalEffectCode (boxUnbox renames valueEnums globalClassFields currentMod Any refinedRetType rawDirect)
                     else if fromMaybe false (map _.retIsArena arenaWorkerInfo) then rawDirect
                     else boxUnbox renames valueEnums globalClassFields currentMod expectedTy refinedRetType rawDirect
             in Just ("{\n    " <> fnCode <> "\n    " <> viewFnCode <> "\n    " <> directCall <> "\n}")
       Just (Right { bMbId, bLvl, callExpr, callArgs, restBody }) ->
         let bName = localIdentOf bMbId bLvl
             restVars = freeVariables restBody
             callTy = inferTypeExpr currentMod aritiesMap globalClassFields bound callExpr
             deadStmt = if Set.member bName restVars then "" else "    drop(" <> bName <> ");\n"
             restBound = Map.insert bName callTy bound
             restMbLoop = case newMbLoop of
               Just l | l.name == bName -> Nothing
               _ -> newMbLoop
             emitRest r =
               if inEffectBlock && not (executesInEffectBlockWith r currentMod restBody) && not (continuesLoop currentMod restMbLoop restBody) && not (alwaysDiverges restBody) then
                 let raw = emitExpr renames valueEnums currentMod allZeroArity r restMbLoop aritiesMap globalClassFields restBound alive false restBody
                 in evalEffectCode (boxUnbox renames valueEnums globalClassFields currentMod Any (inferTypeExpr currentMod aritiesMap globalClassFields restBound restBody) raw)
               else
                 emitExpr renames valueEnums currentMod allZeroArity r restMbLoop aritiesMap globalClassFields restBound alive inEffectBlock restBody
         in case tryEmitFusedHeadPeelFold emitExpr renames valueEnums currentMod allZeroArity reuseContext aritiesMap globalClassFields bound (Set.union alive restVars) nSan paramPairs refinedRetType innerExpr callArgs of
           Just fusedCode ->
             let restReuse = reuseContext { unboxedVars = Map.delete bName reuseContext.unboxedVars }
                 restCode = emitRest restReuse
             in Just ("{\n    let mut " <> bName <> " = " <> boxUnbox renames valueEnums globalClassFields currentMod callTy refinedRetType fusedCode <> ";\n" <> deadStmt <> "    " <> restCode <> "\n}")
           Nothing ->
             let rawDirect = emitDirectCall callArgs (Set.union alive restVars)
             in case rightClosedRecMb of
               Just retRec ->
                 let frVar = "__fr_" <> bName
                     frDead = if Set.member bName restVars then "" else "    drop(" <> frVar <> ");\n"
                     restReuse = reuseContext
                       { unboxedVars = Map.delete bName reuseContext.unboxedVars
                       , directRecPtrVars = Map.insert bName { structName: retRec.structName, fieldSet: retRec.fieldSet, ptrVar: "(&" <> frVar <> ")", isMut: false, stSlot: Nothing } reuseContext.directRecPtrVars
                       , ownedDirectRecVars = Map.insert bName frVar reuseContext.ownedDirectRecVars
                       }
                     restCode = emitRest restReuse
                 in Just ("{\n    " <> fnCode <> "\n    " <> viewFnCode <> "\n    let mut " <> frVar <> ": purust_core::" <> retRec.structName <> " = " <> rawDirect <> ";\n" <> frDead <> "    " <> restCode <> "\n}")
               Nothing ->
                 let directCall = case localUnboxedRet of
                       Just _ -> rawDirect
                       Nothing -> boxUnbox renames valueEnums globalClassFields currentMod callTy refinedRetType rawDirect
                     restReuse = case localUnboxedRet of
                       Just uk -> reuseContext { unboxedVars = Map.insert bName uk reuseContext.unboxedVars }
                       Nothing -> reuseContext { unboxedVars = Map.delete bName reuseContext.unboxedVars }
                     restCode = emitRest restReuse
                 in Just ("{\n    " <> fnCode <> "\n    " <> viewFnCode <> "\n    let mut " <> bName <> " = " <> directCall <> ";\n" <> deadStmt <> "    " <> restCode <> "\n}")
       Nothing | directSelfCallsOnly nSan arity body && not (maybe false _.tco newMbLoop && hasTailSelfCall currentMod newMbLoop body) ->
         let bodyLoop = Just { name: nSan, params: dedupedParams, view: Nothing, tco: false, impl: Just { name: fnName, result: refinedRetType, paramTypes: refinedArgTypes, borrowedStrCaps: borrowedStrCapSet, borrowedRefCaps: directBor.refCaps, borrowedRcCaps: directBor.rcCaps, borrowedFuncCaps: directBor.funcCaps }, captures: map sanitizeIdent capturedArr, int32Vars: Set.empty }
             bodyReuseWithRange = maybe bodyReuseContext (\lr -> bodyReuseContext { localRangeFns = Map.insert nSan lr bodyReuseContext.localRangeFns }) (matchRangeWorker currentMod nSan val)
             bodyCode =
               if inEffectBlock && not (executesInEffectBlockWith bodyReuseWithRange currentMod body) && not (continuesLoop currentMod bodyLoop body) && not (alwaysDiverges body) then
                 let raw = emitExpr renames valueEnums currentMod allZeroArity bodyReuseWithRange bodyLoop aritiesMap globalClassFields bound (Set.union alive (Set.fromFoldable capturedArr)) false body
                 in evalEffectCode (boxUnbox renames valueEnums globalClassFields currentMod Any (inferTypeExpr currentMod aritiesMap globalClassFields bound body) raw)
               else emitExpr renames valueEnums currentMod allZeroArity bodyReuseWithRange bodyLoop aritiesMap globalClassFields bound (Set.union alive (Set.fromFoldable capturedArr)) inEffectBlock body
         in if not (String.contains (Pattern fnName) bodyCode) then Just bodyCode else Just ("{\n    " <> fnCode <> "\n    " <> bodyCode <> "\n}")
       Nothing | inEffectBlock, NeutralExpr (EffectPure pureInner) <- stripCodegenWrappers body, directSelfCallsOnly nSan arity pureInner && not (maybe false _.tco newMbLoop && hasTailSelfCall currentMod newMbLoop pureInner) ->
         case extractSelfCallArgs pureInner >>= \callArgs ->
           if Set.member nSan (Array.foldl Set.union Set.empty (map freeVariables callArgs)) then Nothing
           else tryEmitFusedHeadPeelFold emitExpr renames valueEnums currentMod allZeroArity reuseContext aritiesMap globalClassFields bound alive nSan paramPairs refinedRetType innerExpr callArgs of
           Just fusedCode -> Just (boxUnbox renames valueEnums globalClassFields currentMod Any refinedRetType fusedCode)
           Nothing ->
             let bodyLoop = Just { name: nSan, params: dedupedParams, view: Nothing, tco: false, impl: Just { name: fnName, result: refinedRetType, paramTypes: refinedArgTypes, borrowedStrCaps: borrowedStrCapSet, borrowedRefCaps: directBor.refCaps, borrowedRcCaps: directBor.rcCaps, borrowedFuncCaps: directBor.funcCaps }, captures: map sanitizeIdent capturedArr, int32Vars: Set.empty }
                 bodyReuseWithRange = maybe bodyReuseContext (\lr -> bodyReuseContext { localRangeFns = Map.insert nSan lr bodyReuseContext.localRangeFns }) (matchRangeWorker currentMod nSan val)
                 pureCode = emitExpr renames valueEnums currentMod allZeroArity bodyReuseWithRange bodyLoop aritiesMap globalClassFields bound (Set.union alive (Set.fromFoldable capturedArr)) false pureInner
                 boxedPure = boxUnbox renames valueEnums globalClassFields currentMod Any (inferTypeExpr currentMod aritiesMap globalClassFields bound pureInner) pureCode
             in if not (String.contains (Pattern fnName) pureCode) then Just boxedPure else Just ("{\n    " <> fnCode <> "\n    " <> boxedPure <> "\n}")
       Nothing -> Nothing

allSelfCallsInTailPosition :: String -> Int -> NeutralExpr -> Boolean
allSelfCallsInTailPosition nSan arity = go
  where
  mentions e = Set.member nSan (freeVariables e)
  go e = case stripCodegenWrappers e of
    NeutralExpr (App fn args) | localVarName fn == Just nSan && NonEmptyArray.length args == arity -> not (Array.any mentions (NonEmptyArray.toArray args))
    NeutralExpr (UncurriedApp fn args) | localVarName fn == Just nSan && Array.length args == arity -> not (Array.any mentions args)
    NeutralExpr (Let mbId lvl val rest) -> not (mentions val) && (localIdentOf mbId lvl == nSan || go rest)
    NeutralExpr (LetRec _ binds rest) ->
      let shadowed = Array.any (\(Tuple (Ident nm) _) -> sanitizeIdent nm == nSan) (NonEmptyArray.toArray binds)
      in not (Array.any (\(Tuple _ v) -> mentions v) (NonEmptyArray.toArray binds)) && (shadowed || go rest)
    NeutralExpr (Branch pairs def) -> Array.all (\(Pair cond br) -> not (mentions cond) && go br) (NonEmptyArray.toArray pairs) && go def
    other -> not (mentions other)
