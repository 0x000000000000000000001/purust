-- | Whole-group STArray worker specialization analysis.
module Purust.CodeGen.Array.STWorkerAnalysis
  ( analyzeSTWorkerGroup
  , computeModuleSTWorkers
  ) where

import Prelude
import Control.Alternative (guard)
import PureScript.Backend.Optimizer.Syntax (BackendSyntax(..), Level(..), Pair(..))
import PureScript.Backend.Optimizer.Syntax as Syn
import PureScript.Backend.Optimizer.Convert (BackendBindingGroup)
import PureScript.Backend.Optimizer.Semantics (NeutralExpr(..))
import Purust.DataLayout (ValueEnums)
import PureScript.Backend.Optimizer.CoreFn (ExprType(..), Ident(..), Literal(..), Prop(..))
import Data.Array as Array
import Data.Array.NonEmpty as NonEmptyArray
import Data.String as String
import Data.Traversable (traverse)
import Data.Newtype (unwrap)
import Data.Tuple (Tuple(..))
import Data.Set as Set
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe)
import Purust.CodeGen.Types (DirectEffFnInfo, InlineEffectLoop(..), STArrElemKind(..), STWorkerRetKind(..), STWorkerSpec)
import Purust.CodeGen.TypeRepr (codegenExprTypeWithValueEnums, directCallName, exprChildren, extractAbsParams, extractAllArgTypes, freeVariables, isEffectNode, localVarName, sanitizeIdent, stArrElemKindFromType, stArrElemType, stripCodegenWrappers, unwrapType)
import Purust.CodeGen.Ir.Core (alwaysDiverges, dedupArgs, effectResultType, extractPartialPeekCall, extractPartialPokeCall, extractPeekImplCall, extractPopImplCall, inferTypeExpr)
import Purust.CodeGen.Ir.Analysis (expandSmallDirectEffCalls, extractFusedPeekBranch, extractFusedPeekLet, extractTailRecCallback, stripEffectLambda, tailRecEffectCall)
import Purust.CodeGen.Ir.Simplify (inlineEffectLoopCall)
import Purust.CodeGen.Array.ExnEffectAnalysis (inlineEffectLet)
import Purust.CodeGen.Array.STByteSafe (resolveGroupByteWorkers)
import Purust.CodeGen.Array.STWorkerHelpers (inferSTWorkerBorrowedAdtParam, inferSTWorkerBorrowedRefParams)

analyzeSTWorkerGroup
  :: ValueEnums
  -> String
  -> Map.Map String ExprType
  -> Map.Map String (Array (Tuple String ExprType))
  -> Map.Map String DirectEffFnInfo
  -> Map.Map String STWorkerSpec
  -> Map.Map String (Set.Set String)
  -> Array { name :: String, workerName :: String, captures :: Array String, params :: Array String, argTypes :: Array ExprType, outerBound :: Map.Map String ExprType, body :: NeutralExpr }
  -> Map.Map String STWorkerSpec
analyzeSTWorkerGroup valueEnums currentMod aritiesMap globalClassFields directEffFns existingSpecs pureLocalFns groupItems =
  let
    identOf mbId lvl = case mbId of
      Just (Ident n) -> sanitizeIdent n
      Nothing -> "lvl_" <> show (unwrap lvl)
    stripEff e = case stripCodegenWrappers e of
      NeutralExpr (EffectDefer inner) -> stripEff inner
      other -> other
    calleeNameOf fn = case localVarName fn of
      Just nm -> Just nm
      Nothing -> directCallName currentMod fn
    groupMap = Map.fromFoldable (map (\it -> Tuple it.name it) groupItems)
    hasMaybe = Map.member "Data_Maybe_Just" aritiesMap && Map.member "Data_Maybe_Nothing" aritiesMap

    declaredHint innerBound nm = case Map.lookup nm innerBound of
      Just ty -> case unwrapType ty of
        ADT _ _ args -> case Array.last args of
          Just et -> stArrElemKindFromType valueEnums currentMod globalClassFields et
          Nothing -> Nothing
        _ -> Nothing
      Nothing -> Nothing

    hintFromTy = stArrElemKindFromType valueEnums currentMod globalClassFields

    isClosedPureExprSet targetSet rootE =
      Set.isEmpty (Set.intersection targetSet (freeVariables rootE)) && goP rootE
      where
      isBlockedPureCallee fn =
        (case localVarName fn >>= \nm -> Map.lookup nm pureLocalFns of
          Just caps -> not (Set.isEmpty (Set.intersection caps targetSet))
          Nothing -> false)
        || case calleeNameOf fn of
          Just nm ->
            nm == "Effect_Unsafe_unsafePerformEffect"
              || String.take 14 nm == "Data_Array_ST_"
              || Map.member nm directEffFns
              || Map.member nm existingSpecs
              || Map.member nm groupMap
          Nothing -> false
      goP e@(NeutralExpr syn) = case syn of
        Typed _ inner -> goP inner
        Syn.TypeApp inner _ -> goP inner
        EffectDefer _ -> false
        EffectBind _ _ _ _ -> false
        EffectPure _ -> false
        PrimEffect _ -> false
        UncurriedEffectApp _ _ -> false
        UncurriedEffectAbs _ _ -> false
        App fn args ->
          not (isBlockedPureCallee fn)
            && goP fn
            && Array.all goP (NonEmptyArray.toArray args)
        UncurriedApp fn args ->
          not (isBlockedPureCallee fn)
            && goP fn
            && Array.all goP args
        _ -> Array.all goP (exprChildren e)

    collectDirectST e@(NeutralExpr syn) =
      let emptyC = { stArr: Set.empty, shadowed: Set.empty }
          mergeC a b = { stArr: Set.union a.stArr b.stArr, shadowed: Set.union a.shadowed b.shadowed }
          addWorker fn argsArr base =
            case calleeNameOf fn >>= \nm -> Map.lookup nm existingSpecs of
              Just spec | Array.length argsArr == spec.arity ->
                Array.foldl (\acc sp -> case Array.index argsArr sp.paramIdx >>= localVarName of
                  Just rVar -> acc { stArr = Set.insert rVar acc.stArr }
                  Nothing -> acc
                ) base spec.stParams
              _ -> base
      in case syn of
        App fn args ->
          let argsArr = NonEmptyArray.toArray args
              base = addWorker fn argsArr (Array.foldl (\acc a -> mergeC acc (collectDirectST a)) (collectDirectST fn) argsArr)
          in case directCallName currentMod fn, Array.last argsArr >>= localVarName of
            Just nm, Just rVar
              | nm == "Data_Array_ST_poke" || nm == "Data_Array_ST_peek" || nm == "Data_Array_ST_Partial_poke" || nm == "Data_Array_ST_Partial_peek" || nm == "Data_Array_ST_push" || nm == "Data_Array_ST_pop" || nm == "Data_Array_ST_length" ->
                  base { stArr = Set.insert rVar base.stArr }
            _, _ -> base
        UncurriedApp fn args ->
          addWorker fn args (Array.foldl (\acc a -> mergeC acc (collectDirectST a)) (collectDirectST fn) args)
        UncurriedEffectApp fn args ->
          let base = Array.foldl (\acc a -> mergeC acc (collectDirectST a)) (collectDirectST fn) args
          in case directCallName currentMod fn, Array.last args >>= localVarName of
            Just nm, Just rVar
              | nm == "Data_Array_ST_peekImpl" || nm == "Data_Array_ST_pokeImpl"
                || nm == "Data_Array_ST_Partial_peekImpl" || nm == "Data_Array_ST_Partial_pokeImpl"
                || nm == "Data_Array_ST_pushImpl" || nm == "Data_Array_ST_popImpl" || nm == "Data_Array_ST_lengthImpl" ->
                  base { stArr = Set.insert rVar base.stArr }
            _, _ -> base
        Let mbId lvl v b ->
          let m = mergeC (collectDirectST v) (collectDirectST b)
          in m { shadowed = Set.insert (identOf mbId lvl) m.shadowed }
        EffectBind mbId lvl v b ->
          let m = mergeC (collectDirectST v) (collectDirectST b)
          in m { shadowed = Set.insert (identOf mbId lvl) m.shadowed }
        LetRec _ bs b ->
          Array.foldl (\acc (Tuple (Ident n) v) -> let r = mergeC acc (collectDirectST v) in r { shadowed = Set.insert (sanitizeIdent n) r.shadowed }) (collectDirectST b) (NonEmptyArray.toArray bs)
        _ -> Array.foldl (\acc ch -> mergeC acc (collectDirectST ch)) emptyC (exprChildren e)

    eligibleParamsOf it =
      let info = collectDirectST it.body
          innerBound = Array.foldl (\b (Tuple p ty) -> if p == "_" then b else Map.insert p ty b) it.outerBound (Array.zip it.params it.argTypes)
          elig = Set.fromFoldable $ Array.mapMaybe (\(Tuple p ty) ->
            if p /= "_" && not (Set.member p info.shadowed) && codegenExprTypeWithValueEnums valueEnums currentMod false ty == "crate::UnknownType"
              then Just p else Nothing
          ) (Array.zip it.params it.argTypes)
      in { innerBound, elig, direct: Set.intersection info.stArr elig }

    itemMeta = Map.fromFoldable (map (\it -> Tuple it.name (eligibleParamsOf it)) groupItems)

    collectGroupCalls fnNm = goC
      where
      goC e@(NeutralExpr syn) = case syn of
        App fn args ->
          let argsArr = NonEmptyArray.toArray args
              sub = Array.concatMap goC argsArr
          in case calleeNameOf fn >>= \nm -> Map.lookup nm groupMap of
            Just sib | Array.length argsArr == Array.length sib.params ->
              Array.cons { caller: fnNm, callee: sib.name, args: argsArr } sub
            _ -> goC fn <> sub
        UncurriedApp fn args ->
          let sub = Array.concatMap goC args
          in case calleeNameOf fn >>= \nm -> Map.lookup nm groupMap of
            Just sib | Array.length args == Array.length sib.params ->
              Array.cons { caller: fnNm, callee: sib.name, args } sub
            _ -> goC fn <> sub
        _ -> Array.concatMap goC (exprChildren e)

    allGroupCalls = Array.concatMap (\it -> collectGroupCalls it.name it.body) groupItems

    initCands = Map.fromFoldable (map (\it ->
      Tuple it.name (fromMaybe Set.empty (map _.direct (Map.lookup it.name itemMeta)))
    ) groupItems)

    propagateCands depth cands =
      if depth <= 0 then cands
      else
        let next = Array.foldl (\acc call ->
              case Map.lookup call.caller itemMeta, Map.lookup call.callee groupMap, Map.lookup call.callee itemMeta of
                Just cMeta, Just sib, Just sMeta ->
                  let cSet = fromMaybe Set.empty (Map.lookup call.caller acc)
                      sSet = fromMaybe Set.empty (Map.lookup call.callee acc)
                      upd = Array.foldl (\st (Tuple j arg) ->
                        case localVarName arg, Array.index sib.params j of
                          Just aNm, Just bNm ->
                            let cSet' = if Set.member bNm st.s && Set.member aNm cMeta.elig then Set.insert aNm st.c else st.c
                                sSet' = if Set.member aNm cSet' && Set.member bNm sMeta.elig then Set.insert bNm st.s else st.s
                            in { c: cSet', s: sSet' }
                          _, _ -> st
                      ) { c: cSet, s: sSet } (Array.mapWithIndex Tuple call.args)
                  in Map.insert call.callee upd.s (Map.insert call.caller upd.c acc)
                _, _, _ -> acc
            ) cands allGroupCalls
        in if next == cands then cands else propagateCands (depth - 1) next

    finalCands = propagateCands 5 initCands
    candLists = Map.fromFoldable (map (\it ->
      let cSet = fromMaybe Set.empty (Map.lookup it.name finalCands)
      in Tuple it.name (Array.mapMaybe (\(Tuple i p) -> if Set.member p cSet then Just { paramIdx: i, name: p } else Nothing) (Array.mapWithIndex Tuple it.params))
    ) groupItems)
    nonEmptyItems = Array.filter (\it -> not (Array.null (fromMaybe [] (Map.lookup it.name candLists)))) groupItems
    tooMany = Array.any (\it -> Array.length (fromMaybe [] (Map.lookup it.name candLists)) > 6) nonEmptyItems

    checkItem it =
      let cList = fromMaybe [] (Map.lookup it.name candLists)
          targetSet = Set.fromFoldable (map _.name cList)
          innerBound = fromMaybe it.outerBound (map _.innerBound (Map.lookup it.name itemMeta))
          emptyRes = { info: Map.empty, edges: [] }
          mergeEntry a b = { writes: a.writes || b.writes, hints: Set.union a.hints b.hints }
          mergeInfo = Map.unionWith mergeEntry
          mergeRes a b = { info: mergeInfo a.info b.info, edges: a.edges <> b.edges }
          recOp nm writes mbHint =
            { info: Map.singleton nm { writes, hints: fromMaybe Set.empty (map Set.singleton mbHint) }, edges: [] }
          resolveST stAliases nm =
            if Set.member nm targetSet then Just nm else Map.lookup nm stAliases
          activeST stAliases = Set.union targetSet (Map.keys stAliases)
          checkExternalWorker stAliases fn argsArr = do
            calleeNm <- calleeNameOf fn
            guard (not (Map.member calleeNm groupMap))
            spec <- Map.lookup calleeNm existingSpecs
            guard (Array.length argsArr == spec.arity)
            let stMap = Map.fromFoldable (map (\sp -> Tuple sp.paramIdx sp) spec.stParams)
                actSet = activeST stAliases
                step mbAcc (Tuple i arg) = do
                  acc <- mbAcc
                  case Map.lookup i stMap of
                    Just sp -> do
                      aNm <- localVarName arg
                      origNm <- resolveST stAliases aNm
                      pure { info: mergeInfo acc.info (Map.singleton origNm { writes: not sp.readOnly, hints: Set.singleton sp.elemKind })
                           , seen: Array.snoc acc.seen { nm: origNm, ro: sp.readOnly } }
                    Nothing ->
                      if isClosedPureExprSet actSet arg then Just acc else Nothing
            res <- Array.foldl step (Just { info: Map.empty, seen: [] }) (Array.mapWithIndex Tuple argsArr)
            let noAlias = Array.all (\i -> case Array.index res.seen i of
                  Nothing -> true
                  Just a -> Array.all (\b -> a.nm /= b.nm || (a.ro && b.ro)) (Array.drop (i + 1) res.seen)
                ) (Array.range 0 (Array.length res.seen - 1))
            guard noAlias
            pure { info: res.info, edges: [] }
          checkGroupCall stAliases inTail fn argsArr = do
            calleeNm <- calleeNameOf fn
            sib <- Map.lookup calleeNm groupMap
            guard (Array.length argsArr == Array.length sib.params)
            let sibCands = fromMaybe [] (Map.lookup calleeNm candLists)
                sibMap = Map.fromFoldable (map (\c -> Tuple c.paramIdx c.name) sibCands)
                actSet = activeST stAliases
                isSelfTailSwap = inTail && calleeNm == it.name
                step mbAcc (Tuple i arg) = do
                  acc <- mbAcc
                  case Map.lookup i sibMap of
                    Just bNm -> do
                      aNm <- localVarName arg
                      origNm <- resolveST stAliases aNm
                      guard (not (Set.member origNm acc.used))
                      let fwd = { fromFn: it.name, fromVar: origNm, toFn: calleeNm, toVar: bNm }
                          extra = if isSelfTailSwap && origNm /= bNm
                                    then [ fwd, { fromFn: calleeNm, fromVar: bNm, toFn: it.name, toVar: origNm } ]
                                    else [ fwd ]
                      pure { used: Set.insert origNm acc.used, edges: acc.edges <> extra }
                    Nothing ->
                      if isClosedPureExprSet actSet arg then Just acc else Nothing
            res <- Array.foldl step (Just { used: Set.empty, edges: [] }) (Array.mapWithIndex Tuple argsArr)
            pure { info: Map.empty, edges: res.edges }
          peelBetaA curBound stAliases curFn argsArr =
            let actSet = activeST stAliases
                argsFree = Array.foldl (\s a -> Set.union s (freeVariables a)) Set.empty argsArr
                isBlocked nm = nm /= "_" && (Set.member nm argsFree || Set.member nm actSet)
                goP bnd f = case stripCodegenWrappers f of
                  NeutralExpr (Let mbId lvl v inner) ->
                    let lName = identOf mbId lvl
                    in if isBlocked lName then Nothing
                       else
                         let vTy = inferTypeExpr currentMod aritiesMap globalClassFields bnd v
                         in map (\r -> NeutralExpr (Let mbId lvl v r)) (goP (Map.insert lName vTy bnd) inner)
                  NeutralExpr (Abs params absBody) ->
                    let paramArr = NonEmptyArray.toArray params
                        pLen = Array.length paramArr
                        paramNames = map (\(Tuple mbId lvl) -> identOf mbId lvl) paramArr
                        nonWild = Array.filter (_ /= "_") paramNames
                    in if pLen > 0 && Array.length argsArr >= pLen
                          && Array.length (Array.nub nonWild) == Array.length nonWild
                          && not (Array.any isBlocked nonWild)
                       then
                         let fnTy = inferTypeExpr currentMod aritiesMap globalClassFields bnd f
                             paramTys = extractAllArgTypes fnTy
                             usedArgs = Array.take pLen argsArr
                             restArgs = Array.drop pLen argsArr
                             applied = case NonEmptyArray.fromArray restArgs of
                               Just nea -> NeutralExpr (App absBody nea)
                               Nothing -> absBody
                             boundBody = Array.foldr (\(Tuple idx (Tuple (Tuple mbId lvl) arg)) acc ->
                               let expTy = fromMaybe Any (Array.index paramTys idx)
                                   typedArg = case expTy of
                                     Any -> arg
                                     _ -> NeutralExpr (Typed expTy arg)
                               in case mbId of
                                    Just (Ident "_") -> NeutralExpr (Let (Just (Ident "__purust_beta_discard")) (Level (-1)) typedArg acc)
                                    _ -> NeutralExpr (Let mbId lvl typedArg acc)
                             ) applied (Array.mapWithIndex Tuple (Array.zip paramArr usedArgs))
                         in Just boundBody
                       else Nothing
                  _ -> Nothing
            in goP curBound curFn
          goA inTail curBound stAliases rawE =
            let actSet = activeST stAliases
            in case stripCodegenWrappers rawE of
            NeutralExpr (EffectDefer inner) -> goA inTail curBound stAliases inner
            NeutralExpr (EffectPure e) ->
              if isClosedPureExprSet actSet e then Just emptyRes else Nothing
            NeutralExpr (PrimEffect eff) ->
              if Array.all (isClosedPureExprSet actSet) (exprChildren (NeutralExpr (PrimEffect eff))) then Just emptyRes else Nothing
            NeutralExpr (Fail _) -> Just emptyRes
            NeutralExpr (UncurriedApp fn args) ->
              case checkGroupCall stAliases inTail fn args of
                Just r -> Just r
                Nothing -> checkExternalWorker stAliases fn args
            NeutralExpr (App fn args) ->
              let argsArr = NonEmptyArray.toArray args
                  checkLoopsAndTailRec _ = case inlineEffectLoopCall currentMod fn argsArr of
                    Just (InlineForLoop _ lo hi loopBody) -> do
                      guard (isClosedPureExprSet actSet lo && isClosedPureExprSet actSet hi)
                      case stripCodegenWrappers loopBody of
                        NeutralExpr (Abs params inner)
                          | [ Tuple mbId lvl ] <- NonEmptyArray.toArray params ->
                              let idxNm = identOf mbId lvl
                              in if Set.member idxNm actSet then Nothing
                                 else
                                   let innerReal = expandSmallDirectEffCalls currentMod directEffFns (stripEffectLambda inner)
                                       loopBound = if idxNm == "_" then curBound else Map.insert idxNm Int curBound
                                   in goA false loopBound stAliases innerReal
                        _ -> Nothing
                    Just (InlineForeachLoop _ arrE loopBody) -> do
                      guard (isClosedPureExprSet actSet arrE)
                      case stripCodegenWrappers loopBody of
                        NeutralExpr (Abs params inner)
                          | [ Tuple mbId lvl ] <- NonEmptyArray.toArray params ->
                              let elNm = identOf mbId lvl
                              in if Set.member elNm actSet then Nothing
                                 else
                                   let innerReal = expandSmallDirectEffCalls currentMod directEffFns (stripEffectLambda inner)
                                       loopBound = if elNm == "_" then curBound else Map.insert elNm Any curBound
                                   in goA false loopBound stAliases innerReal
                        _ -> Nothing
                    Just (InlineWhileLoop _ cond loopBody) -> do
                      r1 <- goA false curBound stAliases (expandSmallDirectEffCalls currentMod directEffFns (stripEffectLambda cond))
                      r2 <- goA false curBound stAliases (expandSmallDirectEffCalls currentMod directEffFns (stripEffectLambda loopBody))
                      pure (mergeRes r1 r2)
                    Just (InlineUntilLoop _ cond) ->
                      goA false curBound stAliases (expandSmallDirectEffCalls currentMod directEffFns (stripEffectLambda cond))
                    Nothing -> case tailRecEffectCall currentMod fn argsArr of
                      Just tr | isClosedPureExprSet actSet tr.seed ->
                        case extractTailRecCallback currentMod directEffFns aritiesMap globalClassFields curBound tr.callback of
                          Just cb
                            | not (Set.member cb.trParamName actSet)
                            , Array.all (\pl -> not (Set.member pl.name actSet) && isClosedPureExprSet actSet pl.val) cb.preludeLets ->
                                let cbBound = Map.insert cb.trParamName cb.paramTy cb.innerBound
                                    cbExp = expandSmallDirectEffCalls currentMod directEffFns cb.stepBody
                                in goA false cbBound stAliases cbExp
                          _ -> Nothing
                      _ -> case directCallName currentMod fn, argsArr of
                        Just "Data_Array_ST_poke", [ idxE, valE, arrE ]
                          | Just nm <- localVarName arrE, Just origNm <- resolveST stAliases nm
                          , isClosedPureExprSet actSet idxE && isClosedPureExprSet actSet valE ->
                              Just (recOp origNm true (hintFromTy (inferTypeExpr currentMod aritiesMap globalClassFields curBound valE)))
                        Just "Data_Array_ST_push", [ valE, arrE ]
                          | Just nm <- localVarName arrE, Just origNm <- resolveST stAliases nm
                          , isClosedPureExprSet actSet valE ->
                              Just (recOp origNm true (hintFromTy (inferTypeExpr currentMod aritiesMap globalClassFields curBound valE)))
                        Just "Data_Array_ST_length", [ arrE ]
                          | Just nm <- localVarName arrE, Just origNm <- resolveST stAliases nm ->
                              Just (recOp origNm false Nothing)
                        Just "Data_Array_ST_peek", [ idxE, arrE ]
                          | not inTail, Just nm <- localVarName arrE, Just origNm <- resolveST stAliases nm
                          , isClosedPureExprSet actSet idxE ->
                              Just (recOp origNm false Nothing)
                        Just "Data_Array_ST_pop", [ arrE ]
                          | not inTail, Just nm <- localVarName arrE, Just origNm <- resolveST stAliases nm ->
                              Just (recOp origNm true Nothing)
                        _, _ | Just pk <- extractPartialPeekCall currentMod (NeutralExpr (App fn args))
                          , Just nm <- localVarName pk.arr, Just origNm <- resolveST stAliases nm
                          , isClosedPureExprSet actSet pk.idx ->
                              Just (recOp origNm false Nothing)
                        _, _ | Just pk <- extractPartialPokeCall currentMod (NeutralExpr (App fn args))
                          , Just nm <- localVarName pk.arr, Just origNm <- resolveST stAliases nm
                          , isClosedPureExprSet actSet pk.idx && isClosedPureExprSet actSet pk.val ->
                              Just (recOp origNm true (hintFromTy (inferTypeExpr currentMod aritiesMap globalClassFields curBound pk.val)))
                        Just fnNm, _
                          | (fnNm == "Control_Monad_ST_Internal_new" || fnNm == "Control_Monad_ST_Internal_read" || fnNm == "Control_Monad_ST_Internal_write"
                              || fnNm == "Effect_Ref_new" || fnNm == "Effect_Ref__new" || fnNm == "Effect_Ref_read" || fnNm == "Effect_Ref_write")
                          , Array.all (isClosedPureExprSet actSet) argsArr ->
                              Just emptyRes
                        Just fnNm, [ cbE, refE ]
                          | (fnNm == "Control_Monad_ST_Internal_modify" || fnNm == "Control_Monad_ST_Internal_modifyImpl" || fnNm == "Control_Monad_ST_Internal_modify'"
                              || fnNm == "Effect_Ref_modify" || fnNm == "Effect_Ref_modifyImpl" || fnNm == "Effect_Ref_modify'")
                          , isClosedPureExprSet actSet refE
                          , Set.isEmpty (Set.intersection actSet (freeVariables cbE)) ->
                              Just emptyRes
                        _, _ -> case peelBetaA curBound stAliases fn argsArr of
                          Just reduced -> goA inTail curBound stAliases reduced
                          Nothing -> Nothing
              in case checkGroupCall stAliases inTail fn argsArr of
                Just r -> Just r
                Nothing -> case checkExternalWorker stAliases fn argsArr of
                  Just r -> Just r
                  Nothing -> checkLoopsAndTailRec unit
            NeutralExpr (UncurriedEffectApp fn args) ->
              case directCallName currentMod fn, args of
                Just "Data_Array_ST_pokeImpl", [ idxE, valE, arrE ]
                  | Just nm <- localVarName arrE, Just origNm <- resolveST stAliases nm
                  , isClosedPureExprSet actSet idxE && isClosedPureExprSet actSet valE ->
                      Just (recOp origNm true (hintFromTy (inferTypeExpr currentMod aritiesMap globalClassFields curBound valE)))
                Just "Data_Array_ST_Partial_peekImpl", [ idxE, arrE ]
                  | Just nm <- localVarName arrE, Just origNm <- resolveST stAliases nm
                  , isClosedPureExprSet actSet idxE ->
                      Just (recOp origNm false Nothing)
                Just "Data_Array_ST_Partial_pokeImpl", [ idxE, valE, arrE ]
                  | Just nm <- localVarName arrE, Just origNm <- resolveST stAliases nm
                  , isClosedPureExprSet actSet idxE && isClosedPureExprSet actSet valE ->
                      Just (recOp origNm true (hintFromTy (inferTypeExpr currentMod aritiesMap globalClassFields curBound valE)))
                Just "Data_Array_ST_pushImpl", [ valE, arrE ]
                  | Just nm <- localVarName arrE, Just origNm <- resolveST stAliases nm
                  , isClosedPureExprSet actSet valE ->
                      Just (recOp origNm true (hintFromTy (inferTypeExpr currentMod aritiesMap globalClassFields curBound valE)))
                Just "Data_Array_ST_lengthImpl", [ arrE ]
                  | Just nm <- localVarName arrE, Just origNm <- resolveST stAliases nm ->
                      Just (recOp origNm false Nothing)
                _, _ -> case extractPeekImplCall currentMod (NeutralExpr (UncurriedEffectApp fn args)) of
                  Just pc
                    | not inTail, hasMaybe
                    , Just nm <- localVarName pc.arr, Just origNm <- resolveST stAliases nm
                    , isClosedPureExprSet actSet pc.idx ->
                        Just (recOp origNm false Nothing)
                  _ -> case extractPopImplCall currentMod (NeutralExpr (UncurriedEffectApp fn args)) of
                    Just popc
                      | not inTail, hasMaybe
                      , Just nm <- localVarName popc.arr, Just origNm <- resolveST stAliases nm ->
                          Just (recOp origNm true Nothing)
                    _ -> Nothing
            NeutralExpr (EffectBind mbId lvl val cont) -> do
              let bName = identOf mbId lvl
                  realVal = stripEff val
                  nextAliases = Map.delete bName stAliases
              guard (not (Set.member bName targetSet))
              case extractPeekImplCall currentMod realVal of
                Just pc -> do
                  arrNm0 <- localVarName pc.arr
                  arrNm <- resolveST stAliases arrNm0
                  guard (isClosedPureExprSet actSet pc.idx)
                  let fv = "__purust_peek_" <> bName
                      declTy = fromMaybe Any (map stArrElemType (declaredHint innerBound arrNm))
                  case extractFusedPeekBranch bName fv cont of
                    Just br -> do
                      let justReturnsFv = case stripCodegenWrappers br.justArm of
                            NeutralExpr (EffectPure je) -> localVarName je == Just fv
                            _ -> false
                          nHint = if justReturnsFv then
                            case stripCodegenWrappers br.nothingArm of
                              NeutralExpr (EffectPure ne) -> hintFromTy (inferTypeExpr currentMod aritiesMap globalClassFields curBound ne)
                              _ -> Nothing
                          else Nothing
                          fvTy = case nHint of
                            Just h -> stArrElemType h
                            Nothing -> declTy
                      rJ <- goA inTail (Map.insert fv fvTy curBound) nextAliases br.justArm
                      rN <- goA inTail curBound nextAliases br.nothingArm
                      pure (mergeRes (recOp arrNm false nHint) (mergeRes rJ rN))
                    Nothing -> case extractFusedPeekLet bName fv cont of
                      Just pl
                        | not (Set.member pl.letName targetSet)
                        , not (isEffectNode pl.justVal) && not (isEffectNode pl.nothingVal)
                        , isClosedPureExprSet actSet pl.justVal && isClosedPureExprSet actSet pl.nothingVal -> do
                            let nTy = inferTypeExpr currentMod aritiesMap globalClassFields curBound pl.nothingVal
                                nHint = if localVarName pl.justVal == Just fv then hintFromTy nTy else Nothing
                                fvTy = case nHint of
                                  Just h -> stArrElemType h
                                  Nothing -> declTy
                                jTy = inferTypeExpr currentMod aritiesMap globalClassFields (Map.insert fv fvTy curBound) pl.justVal
                                letTy = if unwrapType jTy == unwrapType nTy then jTy
                                        else if unwrapType jTy == Any then nTy
                                        else if unwrapType nTy == Any then jTy
                                        else Any
                            rRest <- goA inTail (Map.insert pl.letName letTy curBound) (Map.delete pl.letName nextAliases) pl.rest
                            pure (mergeRes (recOp arrNm false nHint) rRest)
                      _ -> do
                        guard hasMaybe
                        let valTy = inferTypeExpr currentMod aritiesMap globalClassFields curBound val
                            boundTy = effectResultType valTy
                            nextBound = if bName == "_" then curBound else Map.insert bName boundTy curBound
                        rCont <- goA inTail nextBound nextAliases cont
                        pure (mergeRes (recOp arrNm false Nothing) rCont)
                Nothing -> do
                  r1 <- goA false curBound stAliases realVal
                  let valTy = inferTypeExpr currentMod aritiesMap globalClassFields curBound val
                      boundTy = effectResultType valTy
                      nextBound = if bName == "_" then curBound else Map.insert bName boundTy curBound
                  r2 <- goA inTail nextBound nextAliases cont
                  pure (mergeRes r1 r2)
            NeutralExpr (Branch pairs def) -> do
              guard (Array.all (\(Pair c _) -> isClosedPureExprSet actSet c) (NonEmptyArray.toArray pairs))
              rDef <- goA inTail curBound stAliases def
              Array.foldl (\mbAcc (Pair _ arm) -> do
                acc <- mbAcc
                rArm <- goA inTail curBound stAliases arm
                pure (mergeRes acc rArm)
              ) (Just rDef) (NonEmptyArray.toArray pairs)
            NeutralExpr (Let mbId lvl val b) ->
              let bName = identOf mbId lvl
                  isKnownEffCall e = case stripEff e of
                    NeutralExpr (App fn args) ->
                      let n = NonEmptyArray.length args
                      in case calleeNameOf fn of
                        Just nm ->
                          (case Map.lookup nm directEffFns of
                            Just ef -> Array.length ef.argTypes == n
                            Nothing -> false)
                            || (case Map.lookup nm existingSpecs of
                              Just sp -> sp.arity == n
                              Nothing -> false)
                            || (case Map.lookup nm groupMap of
                              Just sib -> Array.length sib.params == n
                              Nothing -> false)
                        Nothing -> false
                    NeutralExpr (UncurriedApp fn args) ->
                      let n = Array.length args
                      in case calleeNameOf fn of
                        Just nm ->
                          (case Map.lookup nm directEffFns of
                            Just ef -> Array.length ef.argTypes == n
                            Nothing -> false)
                            || (case Map.lookup nm existingSpecs of
                              Just sp -> sp.arity == n
                              Nothing -> false)
                            || (case Map.lookup nm groupMap of
                              Just sib -> Array.length sib.params == n
                              Nothing -> false)
                        Nothing -> false
                    _ -> false
                  inlinedDirect =
                    if isKnownEffCall val then
                      if localVarName b == Just bName then Just val
                      else case stripEff b of
                        NeutralExpr (EffectBind ebMbId ebLvl ebVal ebCont)
                          | localVarName (stripEff ebVal) == Just bName
                          , not (Set.member bName (freeVariables ebCont)) ->
                              Just (NeutralExpr (EffectBind ebMbId ebLvl val ebCont))
                        _ -> Nothing
                    else Nothing
              in case localVarName val >>= resolveST stAliases of
                Just origNm | bName /= "_" && not (Set.member bName targetSet) ->
                  let origTy = fromMaybe Any (Map.lookup origNm curBound)
                  in goA inTail (Map.insert bName origTy curBound) (Map.insert bName origNm stAliases) b
                _ -> case inlinedDirect of
                  Just inlined -> goA inTail curBound stAliases inlined
                  Nothing -> case inlineEffectLet currentMod bName val b of
                    Just inlined -> goA inTail curBound stAliases inlined
                    Nothing ->
                      if not (Set.member bName targetSet) && isClosedPureExprSet actSet val then
                        let vTy = inferTypeExpr currentMod aritiesMap globalClassFields curBound val
                        in goA inTail (Map.insert bName vTy curBound) (Map.delete bName stAliases) b
                      else Nothing
            _ -> Nothing
      in map (\r -> { name: it.name, innerBound, cList, info: r.info, edges: r.edges }) (goA true innerBound Map.empty it.body)

  in if Array.null nonEmptyItems || tooMany then Map.empty
     else case traverse checkItem nonEmptyItems of
       Nothing -> Map.empty
       Just checked ->
         let initState = Array.foldl (\acc ch ->
               Array.foldl (\m c ->
                 let base = fromMaybe { writes: false, hints: Set.empty } (Map.lookup c.name ch.info)
                     declH = declaredHint ch.innerBound c.name
                     hints' = case declH of
                       Just h -> Set.insert h base.hints
                       Nothing -> base.hints
                 in Map.insert (Tuple ch.name c.name) { writes: base.writes, hints: hints' } m
               ) acc ch.cList
             ) Map.empty checked
             allEdges = Array.concatMap _.edges checked
             propagateState depth st =
               if depth <= 0 then st
               else
                 let next = Array.foldl (\acc e ->
                       let kFrom = Tuple e.fromFn e.fromVar
                           kTo = Tuple e.toFn e.toVar
                           eFrom = fromMaybe { writes: false, hints: Set.empty } (Map.lookup kFrom acc)
                           eTo = fromMaybe { writes: false, hints: Set.empty } (Map.lookup kTo acc)
                           allH = Set.union eFrom.hints eTo.hints
                           eFrom' = { writes: eFrom.writes || eTo.writes, hints: allH }
                           eTo' = { writes: eTo.writes, hints: allH }
                       in Map.insert kTo eTo' (Map.insert kFrom eFrom' acc)
                     ) st allEdges
                 in if next == st then st else propagateState (depth - 1) next
             finalState = propagateState 10 initState
             resolveKind hints =
               if Set.member STArrBoxed hints then STArrBoxed
               else case Array.fromFoldable hints of
                 [ single ] -> single
                 _ -> STArrBoxed
         in
            let baseChecked = Array.mapMaybe (\ch ->
                  map (\it ->
                    let stParams = map (\c ->
                          let entry = fromMaybe { writes: true, hints: Set.empty } (Map.lookup (Tuple ch.name c.name) finalState)
                          in { paramIdx: c.paramIdx, elemKind: resolveKind entry.hints, readOnly: not entry.writes }
                        ) ch.cList
                        stParamKindByName = Map.fromFoldable (Array.mapMaybe (\sp ->
                          map (\pNm -> Tuple pNm sp.elemKind) (Array.index it.params sp.paramIdx)
                        ) stParams)
                        stParamIdxSet = Set.fromFoldable (map _.paramIdx stParams)
                    in { ch, it, stParams, stParamKindByName, stParamIdxSet }
                  ) (Map.lookup ch.name groupMap)
                ) checked
                checkedArityMap = Map.fromFoldable (map (\b -> Tuple b.ch.name (Array.length b.it.params)) baseChecked)
                isRecordScalarTy t = t == Int || t == Number || t == Boolean || t == Char
                isScalarTy t = isRecordScalarTy t || t == Unit
                callTargetOf e = case stripEff e of
                  NeutralExpr (App fn args) -> map (\nm -> Tuple nm (NonEmptyArray.length args)) (calleeNameOf fn)
                  NeutralExpr (UncurriedApp fn args) -> map (\nm -> Tuple nm (Array.length args)) (calleeNameOf fn)
                  _ -> Nothing
                leafKind curB e = case stripEff e of
                  NeutralExpr (EffectPure p) -> case stripCodegenWrappers p of
                    NeutralExpr (Lit (LitRecord ps))
                      | Array.length ps >= 2 && Array.length ps <= 4 ->
                          let sorted = Array.sortBy (\(Prop k1 _) (Prop k2 _) -> compare k1 k2) ps
                              fieldsMb = traverse (\(Prop k v) ->
                                let vt = unwrapType (inferTypeExpr currentMod aritiesMap globalClassFields curB v)
                                in if isRecordScalarTy vt then Just (Tuple k vt) else Nothing
                              ) sorted
                          in map STRetRecord fieldsMb
                    _ ->
                      let pt = unwrapType (inferTypeExpr currentMod aritiesMap globalClassFields curB p)
                      in if isScalarTy pt then Just (STRetScalar pt) else Nothing
                  _ -> Nothing
                lookupCalleeRet retMap nm arity =
                  case Map.lookup nm checkedArityMap of
                    Just a | a == arity -> Map.lookup nm retMap
                    _ -> case Map.lookup nm existingSpecs of
                      Just spec | spec.arity == arity && spec.retKind /= STRetBoxed -> Just spec.retKind
                      _ -> Nothing
                collectLeaves optimistic retMap b curB e = case stripEff e of
                  NeutralExpr (EffectPure _) -> case leafKind curB e of
                    Just k -> Just [ k ]
                    Nothing -> Nothing
                  NeutralExpr (Branch pairs def) ->
                    let arms = Array.filter (not <<< alwaysDiverges) (Array.snoc (map (\(Pair _ arm) -> arm) (NonEmptyArray.toArray pairs)) def)
                    in map Array.concat (traverse (collectLeaves optimistic retMap b curB) arms)
                  NeutralExpr (Let mbId lvl val body) ->
                    let bNm = identOf mbId lvl
                        vTy = inferTypeExpr currentMod aritiesMap globalClassFields curB val
                    in collectLeaves optimistic retMap b (Map.insert bNm vTy curB) body
                  NeutralExpr (EffectBind mbId lvl val cont) ->
                    let bNm = identOf mbId lvl
                        rVal = stripEff val
                    in case extractPeekImplCall currentMod rVal of
                      Just pk ->
                        let fVar = "__purust_peek_" <> bNm
                            fTy = case localVarName pk.arr >>= \nm -> Map.lookup nm b.stParamKindByName of
                              Just ek -> stArrElemType ek
                              Nothing -> Any
                        in case extractFusedPeekBranch bNm fVar cont of
                          Just br -> do
                            jLs <- collectLeaves optimistic retMap b (Map.insert fVar fTy curB) br.justArm
                            nLs <- collectLeaves optimistic retMap b curB br.nothingArm
                            pure (jLs <> nLs)
                          Nothing -> case extractFusedPeekLet bNm fVar cont of
                            Just pl | not (isEffectNode pl.justVal) && not (isEffectNode pl.nothingVal) ->
                              let jTy = inferTypeExpr currentMod aritiesMap globalClassFields (Map.insert fVar fTy curB) pl.justVal
                                  nTy = inferTypeExpr currentMod aritiesMap globalClassFields curB pl.nothingVal
                                  lTy = if codegenExprTypeWithValueEnums valueEnums currentMod true jTy == codegenExprTypeWithValueEnums valueEnums currentMod true nTy then jTy else Any
                              in collectLeaves optimistic retMap b (Map.insert pl.letName lTy curB) pl.rest
                            _ -> collectLeaves optimistic retMap b (Map.insert bNm Any curB) cont
                      Nothing ->
                        let ebTy = case callTargetOf rVal >>= \(Tuple nm ar) -> lookupCalleeRet retMap nm ar of
                              Just (STRetScalar st) -> st
                              _ -> effectResultType (inferTypeExpr currentMod aritiesMap globalClassFields curB val)
                        in collectLeaves optimistic retMap b (Map.insert bNm ebTy curB) cont
                  other -> case callTargetOf other of
                    Just (Tuple nm ar) | nm == b.ch.name && ar == Array.length b.it.params -> Just []
                    Just (Tuple nm ar) -> case lookupCalleeRet retMap nm ar of
                      Just rk -> Just [ rk ]
                      Nothing ->
                        if optimistic && Map.lookup nm checkedArityMap == Just ar then Just []
                        else Nothing
                    Nothing -> Nothing
                unifyLeaves mbKs = case mbKs of
                  Just ks | Just firstK <- Array.head ks, Array.all (_ == firstK) ks -> Just firstK
                  _ -> Nothing
                findDirectSeed b curB e = case stripEff e of
                  NeutralExpr (EffectPure _) -> leafKind curB e
                  NeutralExpr (Branch pairs def) ->
                    let arms = Array.filter (not <<< alwaysDiverges) (Array.snoc (map (\(Pair _ arm) -> arm) (NonEmptyArray.toArray pairs)) def)
                    in Array.findMap (findDirectSeed b curB) arms
                  NeutralExpr (Let mbId lvl val body) ->
                    let bNm = identOf mbId lvl
                    in findDirectSeed b (Map.insert bNm (inferTypeExpr currentMod aritiesMap globalClassFields curB val) curB) body
                  NeutralExpr (EffectBind mbId lvl val cont) ->
                    let bNm = identOf mbId lvl
                        rVal = stripEff val
                    in case extractPeekImplCall currentMod rVal of
                      Just pk ->
                        let fVar = "__purust_peek_" <> bNm
                            fTy = case localVarName pk.arr >>= \nm -> Map.lookup nm b.stParamKindByName of
                              Just ek -> stArrElemType ek
                              Nothing -> Any
                        in case extractFusedPeekBranch bNm fVar cont of
                          Just br -> case findDirectSeed b (Map.insert fVar fTy curB) br.justArm of
                            Just k -> Just k
                            Nothing -> findDirectSeed b curB br.nothingArm
                          Nothing -> case extractFusedPeekLet bNm fVar cont of
                            Just pl ->
                              let jTy = inferTypeExpr currentMod aritiesMap globalClassFields (Map.insert fVar fTy curB) pl.justVal
                                  nTy = inferTypeExpr currentMod aritiesMap globalClassFields curB pl.nothingVal
                                  lTy = if codegenExprTypeWithValueEnums valueEnums currentMod true jTy == codegenExprTypeWithValueEnums valueEnums currentMod true nTy then jTy else Any
                              in findDirectSeed b (Map.insert pl.letName lTy curB) pl.rest
                            Nothing -> findDirectSeed b (Map.insert bNm Any curB) cont
                      Nothing -> findDirectSeed b (Map.insert bNm Any curB) cont
                  other -> case callTargetOf other of
                    Just (Tuple nm ar) -> lookupCalleeRet Map.empty nm ar
                    Nothing -> Nothing
                seedRetMap = Map.fromFoldable $ Array.mapMaybe (\b ->
                  map (Tuple b.ch.name) (findDirectSeed b b.ch.innerBound b.it.body)
                ) baseChecked
                expandRetMap depth rm =
                  if depth <= 0 then rm
                  else
                    let next = Array.foldl (\acc b ->
                          if Map.member b.ch.name acc then acc
                          else case unifyLeaves (collectLeaves true acc b b.ch.innerBound b.it.body) of
                            Just rk -> Map.insert b.ch.name rk acc
                            Nothing -> acc
                        ) rm baseChecked
                    in if next == rm then rm else expandRetMap (depth - 1) next
                candRetMap = expandRetMap (Array.length baseChecked + 2) seedRetMap
                verifyRetMap depth rm =
                  if depth <= 0 then rm
                  else
                    let next = Array.foldl (\acc b ->
                          case Map.lookup b.ch.name acc of
                            Nothing -> acc
                            Just rk -> case unifyLeaves (collectLeaves false acc b b.ch.innerBound b.it.body) of
                              Just rk' | rk' == rk -> acc
                              _ -> Map.delete b.ch.name acc
                        ) rm baseChecked
                    in if next == rm then rm else verifyRetMap (depth - 1) next
                finalRetMap = verifyRetMap (Array.length baseChecked + 2) candRetMap
                prelimSpecs = Array.foldl (\acc b ->
                  let mbAdt = inferSTWorkerBorrowedAdtParam valueEnums currentMod aritiesMap b
                  in Map.insert b.ch.name
                    { workerName: b.it.workerName
                    , arity: Array.length b.it.params
                    , captures: b.it.captures
                    , borrowedRefCaps: Set.empty
                    , borrowedRefParams: inferSTWorkerBorrowedRefParams valueEnums currentMod directEffFns existingSpecs (map _.paramIdx mbAdt) b
                    , stParams: b.stParams
                    , borrowedAdtParam: mbAdt
                    , retKind: fromMaybe STRetBoxed (Map.lookup b.ch.name finalRetMap)
                    , hasByteWorker: Array.null b.it.captures
                    } acc
                ) Map.empty baseChecked
                byteItems = map (\b -> { name: b.ch.name, captures: b.it.captures, params: b.it.params, stParams: b.stParams, body: b.it.body }) baseChecked
            in resolveGroupByteWorkers currentMod existingSpecs byteItems prelimSpecs

computeModuleSTWorkers :: ValueEnums -> String -> Map.Map String ExprType -> Map.Map String (Array (Tuple String ExprType)) -> Map.Map String DirectEffFnInfo -> Array (BackendBindingGroup Ident NeutralExpr) -> Map.Map String STWorkerSpec
computeModuleSTWorkers valueEnums modNameStr globalAritiesMap globalClassFields directEffFns namedGroups =
  let
    effGroups = Array.mapMaybe (\g ->
      let ds = Array.mapMaybe (\(Tuple (Ident rawNm) expr) -> do
            let identName = modNameStr <> "_" <> sanitizeIdent rawNm
            effInfo <- Map.lookup identName directEffFns
            let innerExpr = case expr of
                  NeutralExpr (Typed _ inner) -> inner
                  _ -> expr
            Tuple rawParams body <- extractAbsParams (Array.length effInfo.argTypes) innerExpr
            let deduped = map sanitizeIdent (dedupArgs rawParams)
            pure
              { name: identName, workerName: identName <> "__st", captures: []
              , params: deduped, argTypes: effInfo.argTypes, outerBound: Map.empty
              , body: expandSmallDirectEffCalls modNameStr directEffFns body
              }
          ) g.bindings
      in if Array.null ds then Nothing else Just ds
    ) namedGroups
    goPass depth acc =
      if depth <= 0 || Array.null effGroups then acc
      else
        let next = Array.foldl (\cur grp ->
              let missing = Array.filter (\d -> not (Map.member d.name cur)) grp
              in if Array.null missing then cur
                 else
                   let grpRes = analyzeSTWorkerGroup valueEnums modNameStr globalAritiesMap globalClassFields directEffFns cur Map.empty grp
                   in if not (Map.isEmpty grpRes) then Map.union grpRes cur
                      else if Array.length missing == 1 then cur
                      else Array.foldl (\c d -> if Map.member d.name c then c else Map.union (analyzeSTWorkerGroup valueEnums modNameStr globalAritiesMap globalClassFields directEffFns c Map.empty [ d ]) c) cur missing
            ) acc effGroups
        in if Map.size next == Map.size acc then acc else goPass (depth - 1) next
  in goPass 3 Map.empty
