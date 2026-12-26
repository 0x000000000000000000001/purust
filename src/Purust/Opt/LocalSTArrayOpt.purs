-- | Local non-escaping `STArray.new` and `STArray.thaw (Array.replicate n v)`
-- | unboxing into stack-owned `Vec<T>` values with joint group validation.
-- | Eliminates `PurustSTBuf` lock/unlock dispatch and intermediate replicate copies.
module Purust.Opt.LocalSTArrayOpt
  ( LocalSTArrayInit(..)
  , isSTArrayNewCall
  , matchArrayReplicateCall
  , extractLocalSTArrayInit
  , inlineReplicateIntoThawLet
  , analyzeLocalSTArray
  , analyzeLocalSTArrayGroup
  , extractSTFreezeTarget
  , canBorrowFrozenSTArr
  , matchBorrowedFrozenSTArr
  ) where

import Prelude
import Control.Alternative (guard)
import Data.Array as Array
import Data.Array.NonEmpty as NonEmptyArray
import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe, isJust)
import Data.Set (Set)
import Data.Set as Set
import Data.Tuple (Tuple(..))
import Data.Traversable (traverse)
import PureScript.Backend.Optimizer.CoreFn (ExprType(..), Ident(..))
import PureScript.Backend.Optimizer.CoreFn as CoreFn
import PureScript.Backend.Optimizer.Semantics (NeutralExpr(..))
import PureScript.Backend.Optimizer.Syntax (BackendEffect(..), BackendOperator(..), BackendOperator1(..), BackendOperator2(..), BackendSyntax(..), Pair(..))
import PureScript.Backend.Optimizer.Syntax as Syn
import Purust.CodeGen.Array.ExnEffectAnalysis (isGuaranteedEffectBody)
import Purust.CodeGen.Array.IntSliceCaps (allGroupEffCallsDirect)
import Purust.CodeGen.Array.STWorkerAnalysis (analyzeSTWorkerGroup)
import Purust.CodeGen.Ir.Analysis (activeInt32Vars, expandSmallDirectEffCalls, extractTailRecCallback, isEffectOrSTType, matchFusedOptCall, matchInlineEffectLetRec, stripEffectLambda, tailRecEffectCall)
import Purust.CodeGen.Ir.Core (dedupArgs, extractPeekImplCall, extractPopImplCall, inferTypeExpr)
import Purust.CodeGen.Ir.Simplify (expandLocalFnCaptures, inlineEffectLoopCall)
import Purust.CodeGen.Loop.Analysis (extractLetRecAbs)
import Purust.CodeGen.TypeRepr (directCallName, exprChildren, exprMentionsVar, freeVariables, inlineLeadingJoins, localIdentOf, localVarName, sanitizeIdent, stArrElemKindFromType, stripCodegenWrappers, unwrapType)
import Purust.CodeGen.Types (FusedOptCall(..), InlineEffectLoop(..), ReuseContext, STArrElemKind(..), STWorkerSpec)
import Purust.DataLayout (ValueEnums)

type ScanRes =
  { hints :: Set STArrElemKind
  , workerKinds :: Set STArrElemKind
  , hasOp :: Boolean
  }

emptyRes :: ScanRes
emptyRes = { hints: Set.empty, workerKinds: Set.empty, hasOp: false }

mergeRes :: ScanRes -> ScanRes -> ScanRes
mergeRes a b =
  { hints: Set.union a.hints b.hints
  , workerKinds: Set.union a.workerKinds b.workerKinds
  , hasOp: a.hasOp || b.hasOp
  }


data LocalSTArrayInit
  = LocalSTEmpty
  | LocalSTReplicate NeutralExpr NeutralExpr
  | LocalSTThaw NeutralExpr

isSTArrayNewCall :: String -> NeutralExpr -> Boolean
isSTArrayNewCall currentMod expr = case stripCodegenWrappers expr of
  NeutralExpr (EffectDefer inner) -> isSTArrayNewCall currentMod inner
  NeutralExpr (UncurriedEffectAbs [] inner) -> isSTArrayNewCall currentMod inner
  NeutralExpr (Var _) -> directCallName currentMod expr == Just "Data_Array_ST_new"
  NeutralExpr (UncurriedEffectApp fn args) ->
    Array.null args && directCallName currentMod fn == Just "Data_Array_ST_new"
  _ -> false

matchArrayReplicateCall :: String -> NeutralExpr -> Maybe { count :: NeutralExpr, val :: NeutralExpr }
matchArrayReplicateCall currentMod expr = case stripCodegenWrappers expr of
  NeutralExpr (UncurriedApp fn [ count, val ])
    | directCallName currentMod fn == Just "Data_Array_replicateImpl" -> Just { count, val }
  NeutralExpr (App fn args)
    | [ count, val ] <- NonEmptyArray.toArray args
    , directCallName currentMod fn == Just "Data_Array_replicate" -> Just { count, val }
  _ -> Nothing

extractLocalSTArrayInit :: String -> NeutralExpr -> Maybe LocalSTArrayInit
extractLocalSTArrayInit currentMod expr =
  if isSTArrayNewCall currentMod expr then Just LocalSTEmpty
  else case stripCodegenWrappers expr of
    NeutralExpr (EffectDefer inner) -> extractLocalSTArrayInit currentMod inner
    NeutralExpr (UncurriedEffectAbs [] inner) -> extractLocalSTArrayInit currentMod inner
    NeutralExpr (UncurriedEffectApp fn [ arrE ])
      | fnNm <- directCallName currentMod fn
      , fnNm == Just "Data_Array_ST_thawImpl" || fnNm == Just "Data_Array_ST_unsafeThawImpl" ->
          Just (case matchArrayReplicateCall currentMod arrE of
            Just r -> LocalSTReplicate r.count r.val
            Nothing -> LocalSTThaw arrE)
    NeutralExpr (App fn args)
      | [ arrE ] <- NonEmptyArray.toArray args
      , fnNm <- directCallName currentMod fn
      , fnNm == Just "Data_Array_ST_thaw" || fnNm == Just "Data_Array_ST_unsafeThaw" ->
          Just (case matchArrayReplicateCall currentMod arrE of
            Just r -> LocalSTReplicate r.count r.val
            Nothing -> LocalSTThaw arrE)
    _ -> Nothing

inlineReplicateIntoThawLet :: String -> String -> NeutralExpr -> NeutralExpr -> Maybe NeutralExpr
inlineReplicateIntoThawLet currentMod letName letVal letBody = do
  _ <- matchArrayReplicateCall currentMod letVal
  goBody letBody
  where
  goBody e = case stripCodegenWrappers e of
    NeutralExpr (EffectDefer inner) -> goBody inner
    NeutralExpr (UncurriedEffectAbs [] inner) -> goBody inner
    NeutralExpr (EffectBind mbId lvl ebVal ebCont)
      | not (Set.member letName (freeVariables ebCont)) -> do
          rewritten <- replaceThawTarget ebVal
          pure (NeutralExpr (EffectBind mbId lvl rewritten ebCont))
    _ -> Nothing
  replaceThawTarget e = case stripCodegenWrappers e of
    NeutralExpr (EffectDefer inner) -> map (NeutralExpr <<< EffectDefer) (replaceThawTarget inner)
    NeutralExpr (UncurriedEffectAbs [] inner) -> map (NeutralExpr <<< UncurriedEffectAbs []) (replaceThawTarget inner)
    NeutralExpr (UncurriedEffectApp fn [ arrE ])
      | fnNm <- directCallName currentMod fn
      , (fnNm == Just "Data_Array_ST_thawImpl" || fnNm == Just "Data_Array_ST_unsafeThawImpl")
      , localVarName arrE == Just letName ->
          Just (NeutralExpr (UncurriedEffectApp fn [ letVal ]))
    NeutralExpr (App fn args)
      | [ arrE ] <- NonEmptyArray.toArray args
      , fnNm <- directCallName currentMod fn
      , (fnNm == Just "Data_Array_ST_thaw" || fnNm == Just "Data_Array_ST_unsafeThaw")
      , localVarName arrE == Just letName ->
          Just (NeutralExpr (App fn (NonEmptyArray.singleton letVal)))
    _ -> Nothing

analyzeLocalSTArray
  :: ValueEnums
  -> String
  -> ReuseContext
  -> Map String ExprType
  -> Map String (Array (Tuple String ExprType))
  -> Map String ExprType
  -> String
  -> ExprType
  -> NeutralExpr
  -> Maybe STArrElemKind
analyzeLocalSTArray valueEnums currentMod reuseContext aritiesMap globalClassFields bound targetVar valTy body =
  analyzeLocalSTArrayWith valueEnums currentMod reuseContext aritiesMap globalClassFields bound reuseContext.intSTArrVars targetVar valTy LocalSTEmpty body

analyzeLocalSTArrayGroup
  :: ValueEnums
  -> String
  -> ReuseContext
  -> Map String ExprType
  -> Map String (Array (Tuple String ExprType))
  -> Map String ExprType
  -> String
  -> ExprType
  -> LocalSTArrayInit
  -> NeutralExpr
  -> Maybe STArrElemKind
analyzeLocalSTArrayGroup valueEnums currentMod reuseContext aritiesMap globalClassFields bound firstVar firstValTy firstInit firstBody =
  let
    initFvs = case _ of
      LocalSTEmpty -> Set.empty
      LocalSTReplicate nE vE -> Set.union (freeVariables nE) (freeVariables vE)
      LocalSTThaw arrE -> freeVariables arrE
    extractArrayElemHint curBound arrE =
      let goTy = case _ of
            ForAll _ t -> goTy t
            CoreFn.TypeApp f args -> case unwrapType f of
              ADT "Array" _ _ -> Array.last args >>= stArrElemKindFromType valueEnums currentMod globalClassFields
              _ -> Nothing
            ADT "Array" _ args -> Array.last args >>= stArrElemKindFromType valueEnums currentMod globalClassFields
            _ -> Nothing
      in goTy (inferTypeExpr currentMod aritiesMap globalClassFields curBound arrE)
    collectGroup curBound seenVars acc expr = case stripCodegenWrappers expr of
      NeutralExpr (EffectDefer inner) -> collectGroup curBound seenVars acc inner
      NeutralExpr (UncurriedEffectAbs [] inner) -> collectGroup curBound seenVars acc inner
      NeutralExpr (Let mbId lvl v rest) ->
        let nm = localIdentOf mbId lvl
        in case inlineReplicateIntoThawLet currentMod nm v rest of
          Just rewritten -> collectGroup curBound seenVars acc rewritten
          Nothing ->
            if not (Set.member nm seenVars) && Set.isEmpty (Set.intersection seenVars (freeVariables v)) then
              let vTy = inferTypeExpr currentMod aritiesMap globalClassFields curBound v
              in collectGroup (Map.insert nm vTy curBound) seenVars acc rest
            else { items: acc, body: expr }
      NeutralExpr (EffectBind mbId lvl v rest)
        | nm <- localIdentOf mbId lvl
        , not (Set.member nm seenVars)
        , Just init <- extractLocalSTArrayInit currentMod v
        , Set.isEmpty (Set.intersection seenVars (initFvs init)) ->
            let vTy = inferTypeExpr currentMod aritiesMap globalClassFields curBound v
                nextBound = Map.insert nm Any curBound
                item = { name: nm, valTy: vTy, init, itemBound: curBound, scopeBody: rest }
            in collectGroup nextBound (Set.insert nm seenVars) (Array.snoc acc item) rest
      _ -> { items: acc, body: expr }
    firstItem = { name: firstVar, valTy: firstValTy, init: firstInit, itemBound: bound, scopeBody: firstBody }
    collected = collectGroup (Map.insert firstVar Any bound) (Set.singleton firstVar) [ firstItem ] firstBody
  in case collected.items of
    [ single ] ->
      analyzeLocalSTArrayWith valueEnums currentMod reuseContext aritiesMap globalClassFields single.itemBound reuseContext.intSTArrVars single.name single.valTy single.init single.scopeBody
    items ->
      let
        hintFromInit curBound = case _ of
          LocalSTEmpty -> Nothing
          LocalSTReplicate _ vE ->
            stArrElemKindFromType valueEnums currentMod globalClassFields
              (inferTypeExpr currentMod aritiesMap globalClassFields curBound vE)
          LocalSTThaw arrE -> extractArrayElemHint curBound arrE
        declHintOf valTy = case unwrapType valTy of
          ADT _ _ args -> case Array.last args of
            Just arrTy -> case unwrapType arrTy of
              ADT _ _ aArgs -> Array.last aArgs >>= stArrElemKindFromType valueEnums currentMod globalClassFields
              _ -> Nothing
            Nothing -> Nothing
          _ -> Nothing
        workerHintMap = goW collected.body
          where
          goW (NeutralExpr syn) = case syn of
            App fn args ->
              let argsArr = NonEmptyArray.toArray args
                  here = callHints fn argsArr
              in Array.foldl Map.union here (map goW argsArr)
            UncurriedApp fn args ->
              let here = callHints fn args
              in Array.foldl Map.union here (map goW args)
            Typed _ inner -> goW inner
            Syn.TypeApp inner _ -> goW inner
            EffectDefer inner -> goW inner
            EffectBind _ _ v b -> Map.union (goW v) (goW b)
            Let _ _ v b -> Map.union (goW v) (goW b)
            Branch pairs def ->
              Array.foldl (\m (Pair _ arm) -> Map.union m (goW arm)) (goW def) (NonEmptyArray.toArray pairs)
            _ -> Map.empty
          callHints fn argsArr = case (case localVarName fn of
              Just nm -> Just nm
              Nothing -> directCallName currentMod fn) >>= flip Map.lookup reuseContext.stWorkerSpecs of
            Just stSpec | Array.length argsArr == stSpec.arity ->
              Map.fromFoldable $ Array.mapMaybe (\sp ->
                Array.index argsArr sp.paramIdx >>= localVarName <#> \aNm -> Tuple aNm sp.elemKind
              ) stSpec.stParams
            _ -> Map.empty
        initialActive = Map.fromFoldable (map (\it ->
          let k = case hintFromInit it.itemBound it.init of
                Just hk -> hk
                Nothing -> case Map.lookup it.name workerHintMap of
                  Just wk -> wk
                  Nothing -> fromMaybe STArrBoxed (declHintOf it.valTy)
          in Tuple it.name k
        ) items)
        fixpoint fuel active =
          if fuel <= 0 then Map.empty
          else
            let stEnv = Map.union
                  (Map.fromFoldable (map (\(Tuple nm k) -> Tuple nm { vecVar: "", elemKind: k, readOnly: false }) (Map.toUnfoldable active :: Array (Tuple String STArrElemKind))))
                  reuseContext.intSTArrVars
                nextActive = Map.fromFoldable $ Array.mapMaybe (\it ->
                  if not (Map.member it.name active) then Nothing
                  else map (Tuple it.name) (analyzeLocalSTArrayWith valueEnums currentMod reuseContext aritiesMap globalClassFields it.itemBound stEnv it.name it.valTy it.init it.scopeBody)
                ) items
            in if nextActive == active then active else fixpoint (fuel - 1) nextActive
        finalActive = fixpoint (Array.length items * 2 + 2) initialActive
      in Map.lookup firstVar finalActive

analyzeLocalSTArrayWith
  :: ValueEnums
  -> String
  -> ReuseContext
  -> Map String ExprType
  -> Map String (Array (Tuple String ExprType))
  -> Map String ExprType
  -> Map String { vecVar :: String, elemKind :: STArrElemKind, readOnly :: Boolean }
  -> String
  -> ExprType
  -> LocalSTArrayInit
  -> NeutralExpr
  -> Maybe STArrElemKind
analyzeLocalSTArrayWith valueEnums currentMod reuseContext aritiesMap globalClassFields bound stArrEnv targetVar valTy initKind body = do
  let
    isPureNoTarget tSet e = Set.isEmpty (Set.intersection tSet (freeVariables e))
    isTarget tSet e = case localVarName e of
      Just nm -> Set.member nm tSet
      Nothing -> false

    hintFromExpr curBound e =
      stArrElemKindFromType valueEnums currentMod globalClassFields
        (inferTypeExpr currentMod aritiesMap globalClassFields curBound e)

    declHint = case unwrapType valTy of
      ADT _ _ args -> case Array.last args of
        Just arrTy -> case unwrapType arrTy of
          ADT _ _ aArgs -> Array.last aArgs >>= stArrElemKindFromType valueEnums currentMod globalClassFields
          _ -> Nothing
        Nothing -> Nothing
      _ -> Nothing

    checkWorkerCall curWorkerSpecs curStEnv tSet fn argsArr = do
      calleeNm <- case localVarName fn of
        Just nm -> Just nm
        Nothing -> directCallName currentMod fn
      stSpec <- Map.lookup calleeNm curWorkerSpecs
      guard (Array.length argsArr == stSpec.arity)
      guard (Array.all (\tv -> not (Array.elem tv stSpec.captures)) (Array.fromFoldable tSet))
      let stParamMap = Map.fromFoldable (map (\p -> Tuple p.paramIdx p) stSpec.stParams)
          step mbAcc (Tuple i arg) = do
            acc <- mbAcc
            case Map.lookup i stParamMap of
              Just sp -> do
                aNm <- localVarName arg
                if Set.member aNm tSet then
                  pure (Array.snoc acc sp)
                else do
                  stInfo <- Map.lookup aNm curStEnv
                  guard (stInfo.elemKind == sp.elemKind && (not stInfo.readOnly || sp.readOnly))
                  pure acc
              Nothing -> do
                guard (isPureNoTarget tSet arg)
                pure acc
      matched <- Array.foldl step (Just []) (Array.mapWithIndex Tuple argsArr)
      guard (not (Array.null matched))
      guard (Array.length matched == 1 || Array.all _.readOnly matched)
      let wks = Set.fromFoldable (map _.elemKind matched)
      pure { hints: wks, workerKinds: wks, hasOp: true }

    baseBlockedCaps = Set.unions
      [ reuseContext.borrowedAdtVars
      , reuseContext.stackStrVars
      , activeInt32Vars reuseContext Nothing
      , Map.keys reuseContext.flatMapVars
      , Map.keys reuseContext.linearLoopMaps
      , Map.keys reuseContext.stackListParams
      , Map.keys reuseContext.twoListQueues
      , Map.keys reuseContext.intRefVars
      , Map.keys reuseContext.valRefVars
      , Map.keys reuseContext.intSTArrVars
      , reuseContext.sliceOnlyIntVars
      , Map.keys reuseContext.numArraySliceVars
      , Map.keys reuseContext.scalarizedRecExitVars
      , Map.keys reuseContext.directRecPtrVars
      , Map.keys reuseContext.unboxedVars
      , Map.keys reuseContext.hoParamVars
      ]

    isSafeInnerCapTy t = case unwrapType t of
      Int -> true
      Number -> true
      Boolean -> true
      Char -> true
      _ -> false

    -- Predict local STWorker specs that `LetRecGroup` (`tryEmitDirectLetFn` /
    -- `tryEmitDirectGroupLetRec`) is guaranteed to emit for private helper
    -- functions defined inside the STArray's scope.
    predictLocalSTWorkers curWorkerSpecs curStEnv tSet innerBlocked curBound isLetRec bindsArr restBody =
      if isJust reuseContext.activeArena || isJust reuseContext.targetArrayPush then Map.empty
      else case traverse (\(Tuple (Ident rawN) bindVal) ->
        let nSan = sanitizeIdent rawN
            bindValTy = inferTypeExpr currentMod aritiesMap globalClassFields curBound bindVal
        in if nSan == "_" || (not isLetRec && (rawN /= nSan || exprMentionsVar nSan bindVal)) then Nothing
           else case extractLetRecAbs bindValTy bindVal of
             Just lrInfo | Array.length lrInfo.argTypes > 0 ->
               let dedupedParams = dedupArgs lrInfo.params
                   innerExpr = inlineLeadingJoins lrInfo.body
               in Just { nSan, val: bindVal, valFvs: freeVariables bindVal, lrInfo, dedupedParams, innerExpr }
             _ -> Nothing
      ) bindsArr of
        Nothing -> Map.empty
        Just items ->
          let groupNames = map _.nSan items
              groupNamesSet = Set.fromFoldable groupNames
              existingEffArities = Map.union
                (map (Array.length <<< _.argTypes) reuseContext.directEffFns)
                (Map.union
                  (Map.mapMaybe (\info -> if info.isEffect then Just (Array.length info.paramTypes) else Nothing) reuseContext.localDirectFns)
                  (map _.arity curWorkerSpecs))
              initEff = Array.filter (\it -> isEffectOrSTType it.lrInfo.retType) items
              refineEff depth cands =
                if depth > 6 || Array.null cands then cands
                else
                  let arMap = Map.union (Map.fromFoldable (map (\it -> Tuple it.nSan (Array.length it.lrInfo.argTypes)) cands)) existingEffArities
                      kept = Array.filter (\it -> isGuaranteedEffectBody currentMod arMap it.innerExpr) cands
                  in if Array.length kept == Array.length cands then kept else refineEff (depth + 1) kept
              effItems = refineEff 0 initEff
              effNamesSet = Set.fromFoldable (map _.nSan effItems)
          in if Set.isEmpty effNamesSet
                || Array.any (\nm -> Map.member nm reuseContext.localDirectFns) groupNames then Map.empty
             else
               let rawGroupFvs = Array.foldl (\acc it ->
                     Set.union acc (Set.difference it.valFvs (Set.union groupNamesSet (Set.fromFoldable it.dedupedParams)))
                   ) Set.empty items
                   expandedCaps = expandLocalFnCaptures reuseContext.localDirectFns rawGroupFvs
                   groupCaptures = Array.filter (\v -> not (Set.member v groupNamesSet) && not (Map.member v aritiesMap)) (Array.fromFoldable expandedCaps)
                   groupCapsSet = Set.fromFoldable groupCaptures
                   blockedCaps = Set.unions [ baseBlockedCaps, innerBlocked, tSet, Map.keys curStEnv ]
                   capsOk = Array.all (\c -> not (Set.member c blockedCaps)) groupCaptures
                   effDirectOk = allGroupEffCallsDirect currentMod effNamesSet true restBody
                     && Array.all (\it -> allGroupEffCallsDirect currentMod effNamesSet (Set.member it.nSan effNamesSet) it.innerExpr) items
                   effArityMap = Map.fromFoldable (map (\it -> Tuple it.nSan { arity: Array.length it.lrInfo.argTypes, isUncurried: it.lrInfo.isUncurried }) effItems)
                   checkExactUses shadowed node@(NeutralExpr syn') = case syn' of
                     Typed _ inner -> checkExactUses shadowed inner
                     Syn.TypeApp inner _ -> checkExactUses shadowed inner
                     EffectDefer inner -> checkExactUses shadowed inner
                     Local mbId l ->
                       let nm = localIdentOf mbId l
                       in Set.member nm shadowed || not (Map.member nm effArityMap)
                     App fn args ->
                       let argsArr = NonEmptyArray.toArray args
                       in case localVarName fn of
                         Just nm | not (Set.member nm shadowed), Just g <- Map.lookup nm effArityMap ->
                           Set.isEmpty (Set.intersection groupCapsSet shadowed)
                             && (not g.isUncurried || g.arity == 1)
                             && Array.length argsArr == g.arity
                             && Array.all (checkExactUses shadowed) argsArr
                         _ -> checkExactUses shadowed fn && Array.all (checkExactUses shadowed) argsArr
                     UncurriedApp fn args ->
                       case localVarName fn of
                         Just nm | not (Set.member nm shadowed), Just g <- Map.lookup nm effArityMap ->
                           Set.isEmpty (Set.intersection groupCapsSet shadowed)
                             && (g.isUncurried || g.arity == 1 || isLetRec)
                             && Array.length args == g.arity
                             && Array.all (checkExactUses shadowed) args
                         _ -> checkExactUses shadowed fn && Array.all (checkExactUses shadowed) args
                     Let mbId l v b ->
                       checkExactUses shadowed v && checkExactUses (Set.insert (localIdentOf mbId l) shadowed) b
                     EffectBind mbId l v b ->
                       checkExactUses shadowed v && checkExactUses (Set.insert (localIdentOf mbId l) shadowed) b
                     LetRec _ ibs ib ->
                       let ibArr = NonEmptyArray.toArray ibs
                           sh' = Set.union shadowed (Set.fromFoldable (map (\(Tuple (Ident bn) _) -> sanitizeIdent bn) ibArr))
                       in Array.all (\(Tuple _ bv) -> checkExactUses sh' bv) ibArr && checkExactUses sh' ib
                     Abs ps b ->
                       let sh' = Set.union shadowed (Set.fromFoldable (map (\(Tuple m l) -> localIdentOf m l) (NonEmptyArray.toArray ps)))
                       in checkExactUses sh' b
                     UncurriedAbs ps b ->
                       let sh' = Set.union shadowed (Set.fromFoldable (map (\(Tuple m l) -> localIdentOf m l) ps))
                       in checkExactUses sh' b
                     UncurriedEffectAbs ps b ->
                       let sh' = Set.union shadowed (Set.fromFoldable (map (\(Tuple m l) -> localIdentOf m l) ps))
                       in checkExactUses sh' b
                     _ -> Array.all (checkExactUses shadowed) (exprChildren node)
                   usesOk = checkExactUses Set.empty restBody
                     && Array.all (\it -> checkExactUses (Set.fromFoldable it.dedupedParams) it.innerExpr) items
               in if not (capsOk && effDirectOk && usesOk) then Map.empty
                  else
                    let stItems = map (\it ->
                          { name: it.nSan
                          , workerName: it.nSan <> "_impl__st"
                          , captures: groupCaptures
                          , params: map sanitizeIdent it.dedupedParams
                          , argTypes: it.lrInfo.argTypes
                          , outerBound: curBound
                          , body: expandSmallDirectEffCalls currentMod reuseContext.directEffFns it.innerExpr
                          }
                        ) effItems
                        pureLocalCaps = Map.mapMaybe (\lf -> if lf.isEffect then Nothing else Just (Set.fromFoldable lf.captures)) reuseContext.localDirectFns
                    in analyzeSTWorkerGroup valueEnums currentMod aritiesMap globalClassFields reuseContext.directEffFns curWorkerSpecs pureLocalCaps stItems

    updateStEnv nm valExpr curStEnv = case localVarName valExpr >>= flip Map.lookup curStEnv of
      Just stInfo -> Map.insert nm stInfo curStEnv
      Nothing -> Map.delete nm curStEnv

    go :: Map String STWorkerSpec -> Set String -> Map String Int -> Map String { vecVar :: String, elemKind :: STArrElemKind, readOnly :: Boolean } -> Set String -> Map String ExprType -> NeutralExpr -> Maybe ScanRes
    go curWorkerSpecs innerBlocked recMap curStEnv tSet curBound e@(NeutralExpr syn) =
      if Set.isEmpty tSet || isPureNoTarget tSet e then Just emptyRes
      else case syn of
        Typed _ inner -> go curWorkerSpecs innerBlocked recMap curStEnv tSet curBound inner
        Syn.TypeApp inner _ -> go curWorkerSpecs innerBlocked recMap curStEnv tSet curBound inner
        EffectDefer inner -> go curWorkerSpecs innerBlocked recMap curStEnv tSet curBound inner
        UncurriedEffectAbs [] inner -> go curWorkerSpecs innerBlocked recMap curStEnv tSet curBound inner
        Local _ _ -> Nothing
        Abs _ _ -> Nothing
        UncurriedAbs _ _ -> Nothing
        UncurriedEffectAbs _ _ -> Nothing
        LetRec _ binds lrBody ->
          let bindsArr = NonEmptyArray.toArray binds
              bindNames = map (\(Tuple (Ident n) _) -> sanitizeIdent n) bindsArr
          in if Array.all (\(Tuple _ v) -> isPureNoTarget tSet v) bindsArr then
               let tSet' = Array.foldl (flip Set.delete) tSet bindNames
                   stEnv' = Array.foldl (flip Map.delete) curStEnv bindNames
                   recMap' = Array.foldl (flip Map.delete) recMap bindNames
                   newSpecs = predictLocalSTWorkers curWorkerSpecs curStEnv tSet innerBlocked curBound true bindsArr lrBody
                   workerSpecs' = Map.union newSpecs (Array.foldl (flip Map.delete) curWorkerSpecs bindNames)
                   innerBlocked' = Array.foldl (flip Set.insert) innerBlocked bindNames
               in if Set.isEmpty tSet' then Just emptyRes
                  else go workerSpecs' innerBlocked' recMap' stEnv' tSet' curBound lrBody
             else if reuseContext.devMode then Nothing
             else case bindsArr of
               [ Tuple (Ident _) val ] ->
                 let recValTy = inferTypeExpr currentMod aritiesMap globalClassFields curBound val
                 in case matchInlineEffectLetRec currentMod recValTy bindsArr lrBody of
                   Nothing -> Nothing
                   Just info -> do
                     let arity = Array.length info.params
                         recMap' = Map.insert info.name arity recMap
                         rhsTSet = Array.foldl (flip Set.delete) (Set.delete info.name tSet) info.params
                         rhsStEnv = Array.foldl (flip Map.delete) (Map.delete info.name curStEnv) info.params
                         rhsBound = Array.foldl (\b (Tuple p ty) -> if p == "_" then b else Map.insert p ty b) curBound (Array.zip info.params info.argTypes)
                         rhsWorkerSpecs = Array.foldl (flip Map.delete) (Map.delete info.name curWorkerSpecs) info.params
                     rRhs <- go rhsWorkerSpecs (Set.insert info.name innerBlocked) recMap' rhsStEnv rhsTSet rhsBound info.rhsBody
                     rBody <- go (Map.delete info.name curWorkerSpecs) (Set.insert info.name innerBlocked) recMap' (Map.delete info.name curStEnv) (Set.delete info.name tSet) curBound lrBody
                     pure (mergeRes rRhs rBody)
               _ -> Nothing
        EffectPure p -> if isPureNoTarget tSet p then Just emptyRes else Nothing
        Let mbId lvl v b ->
          let nm = localIdentOf mbId lvl
          in if isPureNoTarget tSet v then
               let tSet' = Set.delete nm tSet
               in if Set.isEmpty tSet' then Just emptyRes
                  else
                    let vTy = inferTypeExpr currentMod aritiesMap globalClassFields curBound v
                        stEnv' = updateStEnv nm v curStEnv
                        newSpecs = case mbId of
                          Just ident -> predictLocalSTWorkers curWorkerSpecs curStEnv tSet innerBlocked curBound false [ Tuple ident v ] b
                          Nothing -> Map.empty
                        workerSpecs' = Map.union newSpecs (Map.delete nm curWorkerSpecs)
                        innerBlocked' = if isSafeInnerCapTy vTy then Set.delete nm innerBlocked else Set.insert nm innerBlocked
                    in go workerSpecs' innerBlocked' (Map.delete nm recMap) stEnv' tSet' (Map.insert nm vTy curBound) b
             else if isTarget tSet v then
               let vTy = inferTypeExpr currentMod aritiesMap globalClassFields curBound v
               in go (Map.delete nm curWorkerSpecs) (Set.insert nm innerBlocked) (Map.delete nm recMap) (Map.delete nm curStEnv) (Set.insert nm tSet) (Map.insert nm vTy curBound) b
             else Nothing
        EffectBind mbId lvl v b -> do
          r1 <- go curWorkerSpecs innerBlocked recMap curStEnv tSet curBound v
          let nm = localIdentOf mbId lvl
              tSet' = Set.delete nm tSet
          if Set.isEmpty tSet' then Just r1
          else do
            let vTy = inferTypeExpr currentMod aritiesMap globalClassFields curBound v
                bTy = case unwrapType vTy of
                  ADT _ _ ts -> fromMaybe Any (Array.last ts)
                  _ -> Any
                nextStEnv = case extractLocalSTArrayInit currentMod v of
                  Just _ | Map.member nm curStEnv -> curStEnv
                  _ -> Map.delete nm curStEnv
                innerBlocked' = if isSafeInnerCapTy bTy then Set.delete nm innerBlocked else Set.insert nm innerBlocked
            r2 <- go (Map.delete nm curWorkerSpecs) innerBlocked' (Map.delete nm recMap) nextStEnv tSet' (Map.insert nm bTy curBound) b
            pure (mergeRes r1 r2)
        Branch pairs def -> do
          guard (Array.all (\(Pair c _) -> isPureNoTarget tSet c) (NonEmptyArray.toArray pairs))
          rDef <- go curWorkerSpecs innerBlocked recMap curStEnv tSet curBound def
          Array.foldl (\mbAcc (Pair _ arm) -> do
            acc <- mbAcc
            rArm <- go curWorkerSpecs innerBlocked recMap curStEnv tSet curBound arm
            pure (mergeRes acc rArm)
          ) (Just rDef) (NonEmptyArray.toArray pairs)
        UncurriedEffectApp fn args ->
          case extractPeekImplCall currentMod e of
            Just pc | isTarget tSet pc.arr && isPureNoTarget tSet pc.idx ->
              Just { hints: Set.empty, workerKinds: Set.empty, hasOp: true }
            _ -> case extractPopImplCall currentMod e of
              Just popc | isTarget tSet popc.arr ->
                Just { hints: Set.empty, workerKinds: Set.empty, hasOp: true }
              _ -> case directCallName currentMod fn, args of
                Just "Data_Array_ST_pokeImpl", [ idxE, valE, arrE ]
                  | isTarget tSet arrE && isPureNoTarget tSet idxE && isPureNoTarget tSet valE ->
                      let h = fromMaybe Set.empty (map Set.singleton (hintFromExpr curBound valE))
                      in Just { hints: h, workerKinds: Set.empty, hasOp: true }
                Just "Data_Array_ST_pushImpl", [ valE, arrE ]
                  | isTarget tSet arrE && isPureNoTarget tSet valE ->
                      let h = fromMaybe Set.empty (map Set.singleton (hintFromExpr curBound valE))
                      in Just { hints: h, workerKinds: Set.empty, hasOp: true }
                Just "Data_Array_ST_lengthImpl", [ arrE ]
                  | isTarget tSet arrE ->
                      Just { hints: Set.empty, workerKinds: Set.empty, hasOp: true }
                Just fnNm, [ arrE ]
                  | (fnNm == "Data_Array_ST_unsafeFreezeImpl" || fnNm == "Data_Array_ST_freezeImpl")
                  , isTarget tSet arrE ->
                      Just { hints: Set.empty, workerKinds: Set.empty, hasOp: true }
                _, _ -> Nothing
        App fn args ->
          let argsArr = NonEmptyArray.toArray args
              checkLoopOrTailRec _ = case inlineEffectLoopCall currentMod fn argsArr of
                Just (InlineForLoop _ lo hi loopBody) -> do
                  guard (isPureNoTarget tSet lo && isPureNoTarget tSet hi)
                  case stripCodegenWrappers loopBody of
                    NeutralExpr (Abs params inner)
                      | [ Tuple mbId lvl ] <- NonEmptyArray.toArray params ->
                          let idxNm = localIdentOf mbId lvl
                              tSet' = Set.delete idxNm tSet
                              innerReal = expandSmallDirectEffCalls currentMod reuseContext.directEffFns (stripEffectLambda inner)
                              loopBound = if idxNm == "_" then curBound else Map.insert idxNm Int curBound
                          in go (Map.delete idxNm curWorkerSpecs) (Set.delete idxNm innerBlocked) (Map.delete idxNm recMap) (Map.delete idxNm curStEnv) tSet' loopBound innerReal
                    _ -> Nothing
                Just (InlineForeachLoop _ arrE loopBody) -> do
                  guard (isPureNoTarget tSet arrE)
                  case stripCodegenWrappers loopBody of
                    NeutralExpr (Abs params inner)
                      | [ Tuple mbId lvl ] <- NonEmptyArray.toArray params ->
                          let elNm = localIdentOf mbId lvl
                              tSet' = Set.delete elNm tSet
                              innerReal = expandSmallDirectEffCalls currentMod reuseContext.directEffFns (stripEffectLambda inner)
                              loopBound = if elNm == "_" then curBound else Map.insert elNm Any curBound
                          in go (Map.delete elNm curWorkerSpecs) (Set.insert elNm innerBlocked) (Map.delete elNm recMap) (Map.delete elNm curStEnv) tSet' loopBound innerReal
                    _ -> Nothing
                Just (InlineWhileLoop _ cond loopBody) -> do
                  r1 <- go curWorkerSpecs innerBlocked recMap curStEnv tSet curBound (expandSmallDirectEffCalls currentMod reuseContext.directEffFns (stripEffectLambda cond))
                  r2 <- go curWorkerSpecs innerBlocked recMap curStEnv tSet curBound (expandSmallDirectEffCalls currentMod reuseContext.directEffFns (stripEffectLambda loopBody))
                  pure (mergeRes r1 r2)
                Just (InlineUntilLoop _ cond) ->
                  go curWorkerSpecs innerBlocked recMap curStEnv tSet curBound (expandSmallDirectEffCalls currentMod reuseContext.directEffFns (stripEffectLambda cond))
                Nothing -> case tailRecEffectCall currentMod fn argsArr of
                  Just tr | isPureNoTarget tSet tr.seed -> do
                    cb <- extractTailRecCallback currentMod reuseContext.directEffFns aritiesMap globalClassFields curBound tr.callback
                    preState <- Array.foldl (\mbSt pl -> do
                      st <- mbSt
                      if isPureNoTarget st.tSet pl.val then
                        pure { tSet: Set.delete pl.name st.tSet, stEnv: updateStEnv pl.name pl.val st.stEnv }
                      else if isTarget st.tSet pl.val then
                        pure { tSet: Set.insert pl.name st.tSet, stEnv: Map.delete pl.name st.stEnv }
                      else Nothing
                    ) (Just { tSet, stEnv: curStEnv }) cb.preludeLets
                    let tSetBody = Set.delete cb.trParamName preState.tSet
                        stEnvBody = Map.delete cb.trParamName preState.stEnv
                        cbBound = Map.insert cb.trParamName cb.paramTy cb.innerBound
                        cbExp = expandSmallDirectEffCalls currentMod reuseContext.directEffFns cb.stepBody
                    go (Map.delete cb.trParamName curWorkerSpecs) (Set.insert cb.trParamName innerBlocked) Map.empty stEnvBody tSetBody cbBound cbExp
                  _ -> case localVarName fn >>= flip Map.lookup recMap of
                    Just arity | Array.length argsArr == arity && Array.all (isPureNoTarget tSet) argsArr ->
                      Just emptyRes
                    _ -> Nothing
          in case directCallName currentMod fn, argsArr of
            Just "Data_Array_ST_poke", [ idxE, valE, arrE ]
              | isTarget tSet arrE && isPureNoTarget tSet idxE && isPureNoTarget tSet valE ->
                  let h = fromMaybe Set.empty (map Set.singleton (hintFromExpr curBound valE))
                  in Just { hints: h, workerKinds: Set.empty, hasOp: true }
            Just "Data_Array_ST_push", [ valE, arrE ]
              | isTarget tSet arrE && isPureNoTarget tSet valE ->
                  let h = fromMaybe Set.empty (map Set.singleton (hintFromExpr curBound valE))
                  in Just { hints: h, workerKinds: Set.empty, hasOp: true }
            Just "Data_Array_ST_length", [ arrE ]
              | isTarget tSet arrE ->
                  Just { hints: Set.empty, workerKinds: Set.empty, hasOp: true }
            Just fnNm, [ arrE ]
              | (fnNm == "Data_Array_ST_unsafeFreeze" || fnNm == "Data_Array_ST_freeze")
              , isTarget tSet arrE ->
                  Just { hints: Set.empty, workerKinds: Set.empty, hasOp: true }
            _, _ -> case checkWorkerCall curWorkerSpecs curStEnv tSet fn argsArr of
              Just r -> Just r
              Nothing -> checkLoopOrTailRec unit
        UncurriedApp fn args -> case checkWorkerCall curWorkerSpecs curStEnv tSet fn args of
          Just r -> Just r
          Nothing -> case localVarName fn >>= flip Map.lookup recMap of
            Just arity | Array.length args == arity && Array.all (isPureNoTarget tSet) args ->
              Just emptyRes
            _ -> Nothing
        _ -> Nothing

  res <- go reuseContext.stWorkerSpecs Set.empty Map.empty stArrEnv (Set.singleton targetVar) bound body
  guard res.hasOp
  let extractArrElemHint arrE =
        let goTy = case _ of
              ForAll _ t -> goTy t
              CoreFn.TypeApp f args -> case unwrapType f of
                ADT "Array" _ _ -> Array.last args >>= stArrElemKindFromType valueEnums currentMod globalClassFields
                _ -> Nothing
              ADT "Array" _ args -> Array.last args >>= stArrElemKindFromType valueEnums currentMod globalClassFields
              _ -> Nothing
        in goTy (inferTypeExpr currentMod aritiesMap globalClassFields bound arrE)
      initHint = case initKind of
        LocalSTEmpty -> Nothing
        LocalSTReplicate _ vE -> hintFromExpr bound vE
        LocalSTThaw arrE -> extractArrElemHint arrE
      allResHints = case initHint of
        Just ih -> Set.insert ih res.hints
        Nothing -> res.hints
  case Array.fromFoldable res.workerKinds of
    [ wk ] ->
      if wk == STArrBoxed then Just STArrBoxed
      else if Set.isEmpty (Set.delete wk allResHints) then Just wk
      else Nothing
    [] ->
      let allHints = case declHint of
            Just h -> Set.insert h allResHints
            Nothing -> allResHints
      in if Set.member STArrBoxed allHints then Just STArrBoxed
         else case Array.fromFoldable allHints of
           [ single ] -> Just single
           _ -> Just STArrBoxed
    _ -> Nothing

extractSTFreezeTarget :: String -> NeutralExpr -> Maybe NeutralExpr
extractSTFreezeTarget currentMod expr = case stripCodegenWrappers expr of
  NeutralExpr (App fn args)
    | [ arrE ] <- NonEmptyArray.toArray args
    , Just fnNm <- directCallName currentMod fn
    , fnNm == "Data_Array_ST_unsafeFreeze" || fnNm == "Data_Array_ST_freeze" ->
        Just arrE
  NeutralExpr (UncurriedEffectApp fn args)
    | [ arrE ] <- args
    , Just fnNm <- directCallName currentMod fn
    , fnNm == "Data_Array_ST_unsafeFreezeImpl" || fnNm == "Data_Array_ST_freezeImpl" ->
        Just arrE
  _ -> Nothing

-- | Allow borrowing a local unboxed STArray directly in place of an intermediate
-- | `STArray.unsafeFreeze` / `STArray.freeze` clone when every reference to the
-- | frozen binding is a pure non-escaping array read (length / index) and no
-- | potentially-mutating effect (including aliased pushes/pokes, helper calls, or
-- | a second freeze that could `std::mem::take` the Vec) executes while live.
canBorrowFrozenSTArr :: String -> (NeutralExpr -> NeutralExpr) -> String -> NeutralExpr -> Boolean
canBorrowFrozenSTArr currentMod stripDefer frozenNm = goSeq
  where
  onlySafePureReads :: NeutralExpr -> Boolean
  onlySafePureReads e =
    if not (Set.member frozenNm (freeVariables e)) then true
    else case matchFusedOptCall currentMod e of
      Just (OptArrayIndex a idx) | localVarName a == Just frozenNm ->
        onlySafePureReads idx
      _ -> case stripCodegenWrappers e of
        NeutralExpr (PrimOp (Op1 OpArrayLength a)) | localVarName a == Just frozenNm -> true
        NeutralExpr (App fn args)
          | directCallName currentMod fn == Just "Data_Array_length"
          , [ a ] <- NonEmptyArray.toArray args
          , localVarName a == Just frozenNm -> true
        NeutralExpr (PrimOp (Op2 OpArrayIndex a idx)) | localVarName a == Just frozenNm ->
          onlySafePureReads idx
        NeutralExpr (Local _ _) -> false
        NeutralExpr (Abs _ _) -> false
        NeutralExpr (UncurriedAbs _ _) -> false
        NeutralExpr (UncurriedEffectAbs _ _) -> false
        NeutralExpr (EffectDefer _) -> false
        NeutralExpr (EffectBind _ _ _ _) -> false
        NeutralExpr (EffectPure _) -> false
        NeutralExpr (PrimEffect _) -> false
        NeutralExpr (UncurriedEffectApp _ _) -> false
        NeutralExpr (LetRec _ _ _) -> false
        NeutralExpr (Let mbId lvl v rest) ->
          onlySafePureReads v
            && (if localIdentOf mbId lvl == frozenNm then true else onlySafePureReads rest)
        NeutralExpr (Branch branches def) ->
          Array.all (\(Pair c b) -> onlySafePureReads c && onlySafePureReads b) (NonEmptyArray.toArray branches)
            && onlySafePureReads def
        stripped ->
          Array.all onlySafePureReads (exprChildren stripped)

  isReadOnlyEff :: NeutralExpr -> Boolean
  isReadOnlyEff eff = case stripCodegenWrappers eff of
    NeutralExpr (EffectPure v) -> onlySafePureReads v
    NeutralExpr (PrimEffect (EffectRefRead r)) -> onlySafePureReads r
    NeutralExpr (UncurriedEffectApp fn args) ->
      case directCallName currentMod fn, args of
        Just "Data_Array_ST_lengthImpl", [ a ] -> onlySafePureReads a
        Just "Data_Array_ST_peekImpl", [ justFn, nothingVal, idxE, a ] ->
          onlySafePureReads justFn && onlySafePureReads nothingVal && onlySafePureReads idxE && onlySafePureReads a
        _, _ -> false
    NeutralExpr (App fn args) ->
      case directCallName currentMod fn, NonEmptyArray.toArray args of
        Just "Data_Array_ST_length", [ a ] -> onlySafePureReads a
        Just "Data_Array_ST_peek", [ idxE, a ] -> onlySafePureReads idxE && onlySafePureReads a
        _, _ -> false
    _ -> false

  goSeq :: NeutralExpr -> Boolean
  goSeq e =
    if not (Set.member frozenNm (freeVariables e)) then true
    else case stripCodegenWrappers e of
      NeutralExpr (Let mbId lvl v rest) ->
        onlySafePureReads v
          && (if localIdentOf mbId lvl == frozenNm then true else goSeq rest)
      NeutralExpr (EffectBind mbId lvl effVal rest) ->
        let realEff = stripDefer effVal
            liveInRest = localIdentOf mbId lvl /= frozenNm && Set.member frozenNm (freeVariables rest)
        in if liveInRest then
             isReadOnlyEff realEff && goSeq rest
           else
             goSeq realEff
      NeutralExpr (Branch branches def) ->
        Array.all (\(Pair c b) -> onlySafePureReads c && goSeq b) (NonEmptyArray.toArray branches)
          && goSeq def
      NeutralExpr (EffectPure v) ->
        onlySafePureReads v
      NeutralExpr (PrimEffect op) ->
        Array.all onlySafePureReads (exprChildren (NeutralExpr (PrimEffect op)))
      NeutralExpr (UncurriedEffectApp fn args) ->
        onlySafePureReads fn && Array.all onlySafePureReads args
      NeutralExpr (App fn args) ->
        onlySafePureReads fn && Array.all onlySafePureReads (NonEmptyArray.toArray args)
      _ ->
        onlySafePureReads e

matchBorrowedFrozenSTArr
  :: String
  -> (NeutralExpr -> NeutralExpr)
  -> ReuseContext
  -> String
  -> NeutralExpr
  -> NeutralExpr
  -> Maybe { vecVar :: String, elemKind :: STArrElemKind, readOnly :: Boolean }
matchBorrowedFrozenSTArr currentMod stripDefer reuseContext name realVal body = do
  arrE <- extractSTFreezeTarget currentMod realVal
  arrNm <- localVarName arrE
  stInfo <- Map.lookup arrNm reuseContext.intSTArrVars
  guard (not (Array.any (\dr -> dr.isMut && map _.arrNm dr.stSlot == Just arrNm) (Array.fromFoldable (Map.values reuseContext.directRecPtrVars))))
  guard (name /= "_" && Set.member name (freeVariables body))
  guard (canBorrowFrozenSTArr currentMod stripDefer name body)
  pure stInfo
