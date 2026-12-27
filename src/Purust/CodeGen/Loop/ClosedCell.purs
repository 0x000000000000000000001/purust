-- | Closed loop-cell allocation, exclusive-ownership analysis, and wrapper emission.
module Purust.CodeGen.Loop.ClosedCell
  ( analyzeClosedLoopCellWithSelf
  , analyzeClosedLoopCellWithSelfMany
  , wrapClosedLoopCell
  , wrapClosedLoopCellMany
  , wrapClosedLoopCellWithSelf
  , wrapClosedLoopCellWithSelfParams
  ) where

import Prelude
import Control.Alternative (guard)
import PureScript.Backend.Optimizer.Syntax (BackendEffect(..), BackendOperator(..), BackendSyntax(..), Pair(..))
import PureScript.Backend.Optimizer.Syntax as Syn
import PureScript.Backend.Optimizer.Semantics (NeutralExpr(..))
import Purust.DataLayout (ValueEnums)
import PureScript.Backend.Optimizer.CoreFn (ExprType(..), Ident(..), Literal(..), Prop(..))
import Data.String as String
import Data.Array as Array
import Data.Array.NonEmpty as NonEmptyArray
import Data.Newtype (unwrap)
import Data.Tuple (Tuple(..))
import Data.Set as Set
import Data.Map as Map
import Data.String.Pattern (Pattern(..))
import Data.Maybe (Maybe(..), fromMaybe, isJust)
import Purust.CodeGen.Types (ClosedLoopCell(..), InlineEffectLoop(..), ReuseContext, STArrElemKind(..))
import Purust.CodeGen.ReuseContextOps (borrowValueLocalExpr, isDirectValueLocal)
import Purust.CodeGen.TypeRepr (codegenExprTypeWithValueEnums, directCallName, exprChildren, extractFinalRetType, isEffectNode, localVarName, sanitizeIdent, stArrElemType, stripCodegenWrappers, unwrapType)
import Purust.CodeGen.Ir.Core (exprSizeWithin, extractPartialPeekCall, extractPartialPokeCall, extractPeekImplCall, extractPopImplCall, extractStateValueBody, inferTypeExpr)
import Purust.CodeGen.Ir.Analysis (expandSmallDirectEffCalls, extractFusedPeekBranch, extractFusedPeekLet, extractTailRecCallback, isEffectOrSTType, matchFusedOptCall, stripEffectLambda, tailRecEffectCall)
import Purust.CodeGen.Ir.Simplify (inlineEffectLoopCall, inlineRefModifyCall)
import Purust.CodeGen.Array.Analysis (inlineEffectLetWith)
import Purust.CodeGen.Array.STByteSafe (areWritesByteSafe, closedCellUsesSTWorkerOn)

analyzeClosedLoopCellWithSelf
  :: Maybe { name :: String, params :: Array String }
  -> ValueEnums
  -> String
  -> ReuseContext
  -> Map.Map String ExprType
  -> Map.Map String (Array (Tuple String ExprType))
  -> Map.Map String ExprType
  -> Set.Set String
  -> NeutralExpr
  -> Maybe ClosedLoopCell
analyzeClosedLoopCellWithSelf mbSelfLoop valueEnums currentMod reuseContext aritiesMap globalClassFields loopBound loopParams rootBody =
  analyzeClosedLoopCellWithSelfMany mbSelfLoop valueEnums currentMod reuseContext aritiesMap globalClassFields loopBound loopParams [ rootBody ]

analyzeClosedLoopCellWithSelfMany
  :: Maybe { name :: String, params :: Array String }
  -> ValueEnums
  -> String
  -> ReuseContext
  -> Map.Map String ExprType
  -> Map.Map String (Array (Tuple String ExprType))
  -> Map.Map String ExprType
  -> Set.Set String
  -> Array NeutralExpr
  -> Maybe ClosedLoopCell
analyzeClosedLoopCellWithSelfMany mbSelfLoop valueEnums currentMod reuseContext aritiesMap globalClassFields loopBound loopParams roots =
  let
    identOf mbId lvl = case mbId of
      Just (Ident n) -> sanitizeIdent n
      Nothing -> "lvl_" <> show (unwrap lvl)

    stripEff e@(NeutralExpr syn) = case syn of
      Typed _ inner -> stripEff inner
      Syn.TypeApp inner _ -> stripEff inner
      EffectDefer inner -> stripEff inner
      Abs _ inner -> stripEff inner
      UncurriedEffectAbs _ inner -> stripEff inner
      _ -> e

    isSelfCallee fn = case mbSelfLoop of
      Just sl -> directCallName currentMod fn == Just sl.name || localVarName fn == Just sl.name
      Nothing -> false

    selfParamIdx targetVar = mbSelfLoop >>= \sl -> Array.elemIndex targetVar sl.params

    checkSelfCallArgs targetVar argsArr =
      case selfParamIdx targetVar of
        Just pIdx ->
          (Array.index argsArr pIdx >>= localVarName) == Just targetVar
            && Array.all (\(Tuple i a) -> i == pIdx || isClosedPureExpr targetVar a) (Array.mapWithIndex Tuple argsArr)
        Nothing ->
          Array.all (isClosedPureExpr targetVar) argsArr

    -- Collect all mutable cell variables touched by known Ref/STRef/STArray ops
    -- plus any shadowed variable names.
    emptyC = { st: Set.empty, eff: Set.empty, stArr: Set.empty, shadowed: Set.empty }
    mergeC a b =
      { st: Set.union a.st b.st
      , eff: Set.union a.eff b.eff
      , stArr: Set.union a.stArr b.stArr
      , shadowed: Set.union a.shadowed b.shadowed
      }
    calleeNameOf fn = case localVarName fn of
      Just nm -> Just nm
      Nothing -> directCallName currentMod fn
    collectCells e@(NeutralExpr syn) = case syn of
      PrimEffect (EffectRefRead ref) -> case localVarName ref of
        Just r -> emptyC { st = Set.singleton r }
        Nothing -> collectCells ref
      PrimEffect (EffectRefWrite ref v) ->
        let base = collectCells v
        in case localVarName ref of
          Just r -> base { st = Set.insert r base.st }
          Nothing -> mergeC base (collectCells ref)
      App fn args ->
        let argsArr = NonEmptyArray.toArray args
            base0 = Array.foldl (\acc a -> mergeC acc (collectCells a)) (collectCells fn) argsArr
            base = case calleeNameOf fn >>= \nm -> Map.lookup nm reuseContext.stWorkerSpecs of
              Just spec | Array.length argsArr == spec.arity ->
                Array.foldl (\acc sp -> case Array.index argsArr sp.paramIdx >>= localVarName of
                  Just rVar -> acc { stArr = Set.insert rVar acc.stArr }
                  Nothing -> acc
                ) base0 spec.stParams
              _ -> base0
        in case directCallName currentMod fn, Array.last argsArr >>= localVarName of
          Just nm, Just rVar
            | nm == "Control_Monad_ST_Internal_read" || nm == "Control_Monad_ST_Internal_write"
              || nm == "Control_Monad_ST_Internal_modifyImpl" || nm == "Control_Monad_ST_Internal_modify"
              || nm == "Control_Monad_ST_Internal_modify_" ->
                base { st = Set.insert rVar base.st }
            | nm == "Effect_Ref_read" || nm == "Effect_Ref_write"
              || nm == "Effect_Ref_modifyImpl" || nm == "Effect_Ref_modify"
              || nm == "Effect_Ref_modify_" ->
                base { eff = Set.insert rVar base.eff }
            | nm == "Data_Array_ST_poke" || nm == "Data_Array_ST_peek" || nm == "Data_Array_ST_Partial_poke" || nm == "Data_Array_ST_Partial_peek" || nm == "Data_Array_ST_push" || nm == "Data_Array_ST_pop" || nm == "Data_Array_ST_length" ->
                base { stArr = Set.insert rVar base.stArr }
          _, _ -> base
      UncurriedApp fn args ->
        let base0 = Array.foldl (\acc a -> mergeC acc (collectCells a)) (collectCells fn) args
        in case calleeNameOf fn >>= \nm -> Map.lookup nm reuseContext.stWorkerSpecs of
          Just spec | Array.length args == spec.arity ->
            Array.foldl (\acc sp -> case Array.index args sp.paramIdx >>= localVarName of
              Just rVar -> acc { stArr = Set.insert rVar acc.stArr }
              Nothing -> acc
            ) base0 spec.stParams
          _ -> base0
      UncurriedEffectApp fn args ->
        let base = Array.foldl (\acc a -> mergeC acc (collectCells a)) (collectCells fn) args
        in case directCallName currentMod fn, Array.last args >>= localVarName of
          Just nm, Just rVar
            | nm == "Data_Array_ST_peekImpl" || nm == "Data_Array_ST_pokeImpl"
              || nm == "Data_Array_ST_Partial_peekImpl" || nm == "Data_Array_ST_Partial_pokeImpl"
              || nm == "Data_Array_ST_pushImpl" || nm == "Data_Array_ST_popImpl" || nm == "Data_Array_ST_lengthImpl" ->
                base { stArr = Set.insert rVar base.stArr }
          _, _ -> base
      Let mbId lvl v b ->
        let m = mergeC (collectCells v) (collectCells b)
        in m { shadowed = Set.insert (identOf mbId lvl) m.shadowed }
      EffectBind mbId lvl v b ->
        let m = mergeC (collectCells v) (collectCells b)
        in m { shadowed = Set.insert (identOf mbId lvl) m.shadowed }
      LetRec _ bs b ->
        Array.foldl (\acc (Tuple (Ident n) v) -> let r = mergeC acc (collectCells v) in r { shadowed = Set.insert (sanitizeIdent n) r.shadowed }) (collectCells b) (NonEmptyArray.toArray bs)
      _ -> Array.foldl (\acc ch -> mergeC acc (collectCells ch)) emptyC (exprChildren e)

    isSafePureTopFn nm =
      not (String.contains (Pattern "unsafePerform") nm)
        && not (String.contains (Pattern "ST_Internal_") nm)
        && not (String.contains (Pattern "Data_Array_ST_") nm)
        && not (String.contains (Pattern "Effect_Ref_") nm)
        && case Map.lookup nm aritiesMap of
          Just fnTy -> not (isEffectOrSTType (extractFinalRetType fnTy))
          Nothing -> false

    isClosedPureExprSet targetSet = goP
      where
      goP (NeutralExpr syn) = case syn of
        Typed _ inner -> goP inner
        Syn.TypeApp inner _ -> goP inner
        Local mbId lvl -> not (Set.member (identOf mbId lvl) targetSet)
        Var _ -> true
        Fail _ -> true
        PrimUndefined -> true
        Lit (LitArray xs) -> Array.all goP xs
        Lit (LitRecord ps) -> Array.all (\(Prop _ pv) -> goP pv) ps
        Lit _ -> true
        CtorSaturated _ _ _ _ fs -> Array.all (\(Tuple _ fv) -> goP fv) fs
        Accessor base _ -> goP base
        Update base ps -> goP base && Array.all (\(Prop _ pv) -> goP pv) ps
        PrimOp (Op1 _ a) -> goP a
        PrimOp (Op2 _ a b) -> goP a && goP b
        Branch pairs def -> Array.all (\(Pair c b) -> goP c && goP b) (NonEmptyArray.toArray pairs) && goP def
        Let mbId lvl v b -> goP v && (Set.member (identOf mbId lvl) targetSet || goP b)
        App fn args ->
          let argsArr = NonEmptyArray.toArray args
              pureFn = isJust (matchFusedOptCall currentMod (NeutralExpr syn)) || case directCallName currentMod fn of
                Just nm -> isSafePureTopFn nm
                Nothing -> false
          in pureFn && Array.all goP argsArr
        UncurriedApp fn args ->
          let pureFn = isJust (matchFusedOptCall currentMod (NeutralExpr syn)) || case directCallName currentMod fn of
                Just nm -> nm == "Data_Array_unsafeIndexImpl" || nm == "Data_Array_indexImpl" || isSafePureTopFn nm
                Nothing -> false
          in pureFn && Array.all goP args
        _ -> false

    isClosedPureExpr targetVar = isClosedPureExprSet (Set.singleton targetVar)

    isIntExpr curBound e = unwrapType (inferTypeExpr currentMod aritiesMap globalClassFields curBound e) == Int

    isRefRead isST targetVar e = case stripEff e of
      NeutralExpr (PrimEffect (EffectRefRead ref)) -> isST && localVarName ref == Just targetVar
      NeutralExpr (App fn args) -> case directCallName currentMod fn, NonEmptyArray.toArray args of
        Just "Control_Monad_ST_Internal_read", [ ref ] -> isST && localVarName ref == Just targetVar
        Just "Effect_Ref_read", [ ref ] -> not isST && localVarName ref == Just targetVar
        _, _ -> false
      _ -> false

    checkClosedIntRef targetVar isST = goR true
      where
      mergeRW a b = { reads: a.reads || b.reads, writes: a.writes || b.writes }
      goR inTail curBound rawE = case stripCodegenWrappers rawE of
        NeutralExpr (EffectDefer inner) -> goR inTail curBound inner
        NeutralExpr (EffectPure e) ->
          if isClosedPureExpr targetVar e then Just { reads: false, writes: false } else Nothing
        NeutralExpr (Fail _) -> Just { reads: false, writes: false }
        NeutralExpr (PrimEffect (EffectRefRead ref))
          | isST && localVarName ref == Just targetVar ->
              Just { reads: true, writes: false }
        NeutralExpr (PrimEffect (EffectRefWrite ref valE))
          | isST && localVarName ref == Just targetVar && isClosedPureExpr targetVar valE && isIntExpr curBound valE ->
              Just { reads: false, writes: true }
        NeutralExpr (App fn args) ->
          let argsArr = NonEmptyArray.toArray args
          in if inTail && isSelfCallee fn && checkSelfCallArgs targetVar argsArr then
               Just { reads: false, writes: false }
             else case directCallName currentMod fn, argsArr of
            Just "Control_Monad_ST_Internal_read", [ ref ] | isST && localVarName ref == Just targetVar ->
              Just { reads: true, writes: false }
            Just "Effect_Ref_read", [ ref ] | not isST && localVarName ref == Just targetVar ->
              Just { reads: true, writes: false }
            Just "Control_Monad_ST_Internal_write", [ valE, ref ]
              | isST && localVarName ref == Just targetVar && isClosedPureExpr targetVar valE && isIntExpr curBound valE ->
                  Just { reads: false, writes: true }
            Just "Effect_Ref_write", [ valE, ref ]
              | not isST && localVarName ref == Just targetVar && isClosedPureExpr targetVar valE && isIntExpr curBound valE ->
                  Just { reads: false, writes: true }
            _, _ -> case inlineRefModifyCall currentMod fn argsArr of
              Just spec
                | localVarName spec.ref == Just targetVar
                , String.contains (Pattern "ST_Internal") spec.fnPrefix == isST ->
                    case stripCodegenWrappers spec.cb of
                      NeutralExpr (Abs params cbBody)
                        | [ Tuple mbId lvl ] <- NonEmptyArray.toArray params ->
                            let pName = identOf mbId lvl
                                cbBound = if pName == "_" then curBound else Map.insert pName Int curBound
                            in if pName == targetVar then Nothing
                               else case spec.kind, extractStateValueBody cbBody of
                                 "modifyImpl", Just sv ->
                                   let checkSv st idx = case Array.index sv.lets idx of
                                         Nothing ->
                                           isClosedPureExpr targetVar sv.stateExpr
                                             && isClosedPureExpr targetVar sv.valueExpr
                                             && isIntExpr st sv.stateExpr
                                         Just entry ->
                                           entry.name /= targetVar
                                             && isClosedPureExpr targetVar entry.val
                                             && checkSv (Map.insert entry.name (inferTypeExpr currentMod aritiesMap globalClassFields st entry.val) st) (idx + 1)
                                   in if checkSv cbBound 0 then Just { reads: true, writes: true } else Nothing
                                 "modify_", _ ->
                                   if isClosedPureExpr targetVar cbBody && isIntExpr cbBound cbBody
                                     then Just { reads: true, writes: true } else Nothing
                                 "modify", _ ->
                                   if isClosedPureExpr targetVar cbBody && isIntExpr cbBound cbBody
                                     then Just { reads: true, writes: true } else Nothing
                                 _, _ -> Nothing
                      _ -> Nothing
              _ -> Nothing
        NeutralExpr (EffectBind mbId lvl val cont) -> do
          let bName = identOf mbId lvl
              realVal = stripEff val
          guard (bName /= targetVar)
          r1 <- goR false curBound realVal
          let valTy = inferTypeExpr currentMod aritiesMap globalClassFields curBound val
              boundTy =
                if isRefRead isST targetVar realVal then Int
                else case unwrapType valTy of
                  ADT _ _ [t] -> t
                  _ -> Any
              nextBound = if bName == "_" then curBound else Map.insert bName boundTy curBound
          r2 <- goR inTail nextBound cont
          pure (mergeRW r1 r2)
        NeutralExpr (Branch pairs def) -> do
          guard (Array.all (\(Pair c _) -> isClosedPureExpr targetVar c) (NonEmptyArray.toArray pairs))
          rDef <- goR inTail curBound def
          Array.foldl (\mbAcc (Pair _ arm) -> do
            acc <- mbAcc
            rArm <- goR inTail curBound arm
            pure (mergeRW acc rArm)
          ) (Just rDef) (NonEmptyArray.toArray pairs)
        NeutralExpr (Let mbId lvl val b) ->
          let bName = identOf mbId lvl
          in case inlineEffectLetWith reuseContext currentMod bName val b of
            Just inlined -> goR inTail curBound inlined
            Nothing ->
              if bName /= targetVar && isClosedPureExpr targetVar val then
                let vTy = inferTypeExpr currentMod aritiesMap globalClassFields curBound val
                in goR inTail (Map.insert bName vTy curBound) b
              else Nothing
        _ -> Nothing

    declaredSTArrHint nm = case Map.lookup nm loopBound of
      Just ty -> case unwrapType ty of
        ADT _ _ args -> case Array.last args of
          Just et -> case unwrapType et of
            Int -> Just STArrInt
            Number -> Just STArrNumber
            Boolean -> Just STArrBool
            Any -> Nothing
            _ -> Just STArrBoxed
          Nothing -> Nothing
        _ -> Nothing
      Nothing -> Nothing

    hintFromExprType ty = case unwrapType ty of
      Int -> Just STArrInt
      Number -> Just STArrNumber
      Boolean -> Just STArrBool
      Any -> Nothing
      _ -> Just STArrBoxed

    checkClosedSTArrs targetSet = goA true
      where
      emptyRes = { info: Map.empty, perms: [] }
      mergeEntry a b = { writes: a.writes || b.writes, hints: Set.union a.hints b.hints }
      mergeInfo = Map.unionWith mergeEntry
      mergeRes a b = { info: mergeInfo a.info b.info, perms: a.perms <> b.perms }
      recOp nm writes mbHint =
        if Set.member nm targetSet then
          { info: Map.singleton nm { writes, hints: fromMaybe Set.empty (map Set.singleton mbHint) }, perms: [] }
        else emptyRes
      isTrackedArr nm = Set.member nm targetSet || Map.member nm reuseContext.intSTArrVars
      checkSelfCallArgsSet argsArr =
        case mbSelfLoop of
          Just sl | Array.length argsArr == Array.length sl.params ->
            let paramTargetList = Array.mapMaybe (\(Tuple i p) ->
                  if Set.member p targetSet then Just (Tuple i p) else Nothing
                ) (Array.mapWithIndex Tuple sl.params)
                paramTargetMap = Map.fromFoldable paramTargetList
                targetParamSet = Set.fromFoldable (map (\(Tuple _ p) -> p) paramTargetList)
                step mbAcc (Tuple i a) = do
                  acc <- mbAcc
                  case Map.lookup i paramTargetMap of
                    Just pNm -> do
                      aNm <- localVarName a
                      guard (Set.member aNm targetParamSet && not (Set.member aNm acc.used))
                      pure { used: Set.insert aNm acc.used, perms: if aNm == pNm then acc.perms else Array.snoc acc.perms (Tuple pNm aNm) }
                    Nothing ->
                      if isClosedPureExprSet targetSet a then Just acc else Nothing
            in map _.perms (Array.foldl step (Just { used: Set.empty, perms: [] }) (Array.mapWithIndex Tuple argsArr))
          _ -> Nothing
      checkWorkerCall fn argsArr = do
        calleeNm <- calleeNameOf fn
        spec <- Map.lookup calleeNm reuseContext.stWorkerSpecs
        guard (Array.length argsArr == spec.arity)
        let stMap = Map.fromFoldable (map (\sp -> Tuple sp.paramIdx sp) spec.stParams)
            checkArgs = Array.foldl (\mbAcc (Tuple i arg) -> do
              acc <- mbAcc
              case Map.lookup i stMap of
                Just sp -> do
                  aNm <- localVarName arg
                  if Set.member aNm targetSet then
                    pure { info: mergeInfo acc.info (Map.singleton aNm { writes: not sp.readOnly, hints: Set.singleton sp.elemKind })
                         , seen: Array.snoc acc.seen { nm: aNm, ro: sp.readOnly } }
                  else case Map.lookup aNm reuseContext.intSTArrVars of
                    Just stInfo | stInfo.elemKind == sp.elemKind && (not stInfo.readOnly || sp.readOnly) ->
                      pure { info: acc.info, seen: Array.snoc acc.seen { nm: aNm, ro: sp.readOnly } }
                    _ -> Nothing
                Nothing ->
                  if isClosedPureExprSet targetSet arg then Just acc else Nothing
            ) (Just { info: Map.empty, seen: [] }) (Array.mapWithIndex Tuple argsArr)
        res <- checkArgs
        let noAliasConflict = Array.all (\i -> case Array.index res.seen i of
              Nothing -> true
              Just a -> Array.all (\b -> a.nm /= b.nm || (a.ro && b.ro)) (Array.drop (i + 1) res.seen)
            ) (Array.range 0 (Array.length res.seen - 1))
        guard noAliasConflict
        pure { info: res.info, perms: [] }
      hasMaybe = Map.member "Data_Maybe_Just" aritiesMap && Map.member "Data_Maybe_Nothing" aritiesMap
      goA inTail curBound rawE = case stripCodegenWrappers rawE of
        NeutralExpr (EffectDefer inner) -> goA inTail curBound inner
        NeutralExpr (EffectPure e) ->
          if isClosedPureExprSet targetSet e then Just emptyRes else Nothing
        NeutralExpr (PrimEffect pe) -> case pe of
          EffectRefNew v | isClosedPureExprSet targetSet v -> Just emptyRes
          EffectRefRead r | isClosedPureExprSet targetSet r -> Just emptyRes
          EffectRefWrite r v | isClosedPureExprSet targetSet r && isClosedPureExprSet targetSet v -> Just emptyRes
          _ -> Nothing
        NeutralExpr (Fail _) -> Just emptyRes
        NeutralExpr (UncurriedApp fn args) -> checkWorkerCall fn args
        NeutralExpr (App fn args) ->
          let argsArr = NonEmptyArray.toArray args
          in if inTail && isSelfCallee fn then
               map (\ps -> { info: Map.empty, perms: ps }) (checkSelfCallArgsSet argsArr)
             else case checkWorkerCall fn argsArr of
               Just wr -> Just wr
               Nothing -> case tailRecEffectCall currentMod fn argsArr of
                 Just tr | isClosedPureExprSet targetSet tr.seed ->
                   case extractTailRecCallback currentMod reuseContext.directEffFns aritiesMap globalClassFields curBound tr.callback of
                     Just cb
                       | not (Set.member cb.trParamName targetSet)
                       , Array.all (\pl -> not (Set.member pl.name targetSet) && isClosedPureExprSet targetSet pl.val) cb.preludeLets ->
                           let cbBound = Map.insert cb.trParamName cb.paramTy cb.innerBound
                               cbExp = expandSmallDirectEffCalls currentMod reuseContext.directEffFns cb.stepBody
                           in goA false cbBound cbExp
                     _ -> Nothing
                 _ -> case directCallName currentMod fn, argsArr of
                   Just "Data_Array_ST_poke", [ idxE, valE, arrE ]
                     | Just nm <- localVarName arrE, isTrackedArr nm
                     , isClosedPureExprSet targetSet idxE && isClosedPureExprSet targetSet valE ->
                         Just (recOp nm true (hintFromExprType (inferTypeExpr currentMod aritiesMap globalClassFields curBound valE)))
                   Just "Data_Array_ST_push", [ valE, arrE ]
                     | Just nm <- localVarName arrE, isTrackedArr nm
                     , isClosedPureExprSet targetSet valE ->
                         Just (recOp nm true (hintFromExprType (inferTypeExpr currentMod aritiesMap globalClassFields curBound valE)))
                   Just "Data_Array_ST_length", [ arrE ]
                     | Just nm <- localVarName arrE, isTrackedArr nm ->
                         Just (recOp nm false Nothing)
                   Just "Data_Array_ST_peek", [ idxE, arrE ]
                     | not inTail, Just nm <- localVarName arrE, isTrackedArr nm
                     , isClosedPureExprSet targetSet idxE ->
                         Just (recOp nm false Nothing)
                   Just "Data_Array_ST_pop", [ arrE ]
                     | not inTail, Just nm <- localVarName arrE, isTrackedArr nm ->
                         Just (recOp nm true Nothing)
                   _, _ | Just pk <- extractPartialPeekCall currentMod (NeutralExpr (App fn args))
                     , Just nm <- localVarName pk.arr, isTrackedArr nm
                     , isClosedPureExprSet targetSet pk.idx ->
                         Just (recOp nm false Nothing)
                   _, _ | Just pk <- extractPartialPokeCall currentMod (NeutralExpr (App fn args))
                     , Just nm <- localVarName pk.arr, isTrackedArr nm
                     , isClosedPureExprSet targetSet pk.idx && isClosedPureExprSet targetSet pk.val ->
                         Just (recOp nm true (hintFromExprType (inferTypeExpr currentMod aritiesMap globalClassFields curBound pk.val)))
                   Just fnNm, _ | (fnNm == "Control_Monad_ST_Internal_new" || fnNm == "Control_Monad_ST_Internal_read" || fnNm == "Control_Monad_ST_Internal_write" || fnNm == "Effect_Ref__new" || fnNm == "Effect_Ref_read" || fnNm == "Effect_Ref_write") && Array.all (isClosedPureExprSet targetSet) argsArr ->
                     Just emptyRes
                   _, _ -> case inlineRefModifyCall currentMod fn argsArr of
                     Just spec | isClosedPureExprSet targetSet spec.ref, NeutralExpr (Abs ps cbBody) <- stripCodegenWrappers spec.cb, [ Tuple mId l ] <- NonEmptyArray.toArray ps, Set.member (identOf mId l) targetSet || isClosedPureExprSet targetSet cbBody ->
                       Just emptyRes
                     _ -> case inlineEffectLoopCall currentMod fn argsArr of
                       Just (InlineWhileLoop _ condE bodyE) -> do
                         r1 <- goA false curBound (expandSmallDirectEffCalls currentMod reuseContext.directEffFns (stripEffectLambda condE))
                         r2 <- goA false curBound (expandSmallDirectEffCalls currentMod reuseContext.directEffFns (stripEffectLambda bodyE))
                         pure (mergeRes r1 r2)
                       Just (InlineUntilLoop _ condE) ->
                         goA false curBound (expandSmallDirectEffCalls currentMod reuseContext.directEffFns (stripEffectLambda condE))
                       Just (InlineForLoop _ lo hi loopBody) | isClosedPureExprSet targetSet lo && isClosedPureExprSet targetSet hi ->
                         case stripCodegenWrappers loopBody of
                           NeutralExpr (Abs ps inner) | [ Tuple mId l ] <- NonEmptyArray.toArray ps ->
                             let iNm = identOf mId l
                             in if Set.member iNm targetSet then Nothing
                                else goA false (if iNm == "_" then curBound else Map.insert iNm Int curBound) (expandSmallDirectEffCalls currentMod reuseContext.directEffFns (stripEffectLambda inner))
                           _ -> Nothing
                       _ -> Nothing
        NeutralExpr (UncurriedEffectApp fn args) ->
          case directCallName currentMod fn, args of
            Just "Data_Array_ST_pokeImpl", [ idxE, valE, arrE ]
              | Just nm <- localVarName arrE, isTrackedArr nm
              , isClosedPureExprSet targetSet idxE && isClosedPureExprSet targetSet valE ->
                  Just (recOp nm true (hintFromExprType (inferTypeExpr currentMod aritiesMap globalClassFields curBound valE)))
            Just "Data_Array_ST_Partial_peekImpl", [ idxE, arrE ]
              | Just nm <- localVarName arrE, isTrackedArr nm
              , isClosedPureExprSet targetSet idxE ->
                  Just (recOp nm false Nothing)
            Just "Data_Array_ST_Partial_pokeImpl", [ idxE, valE, arrE ]
              | Just nm <- localVarName arrE, isTrackedArr nm
              , isClosedPureExprSet targetSet idxE && isClosedPureExprSet targetSet valE ->
                  Just (recOp nm true (hintFromExprType (inferTypeExpr currentMod aritiesMap globalClassFields curBound valE)))
            Just "Data_Array_ST_pushImpl", [ valE, arrE ]
              | Just nm <- localVarName arrE, isTrackedArr nm
              , isClosedPureExprSet targetSet valE ->
                  Just (recOp nm true (hintFromExprType (inferTypeExpr currentMod aritiesMap globalClassFields curBound valE)))
            Just "Data_Array_ST_lengthImpl", [ arrE ]
              | Just nm <- localVarName arrE, isTrackedArr nm ->
                  Just (recOp nm false Nothing)
            _, _ -> case extractPeekImplCall currentMod (NeutralExpr (UncurriedEffectApp fn args)) of
              Just pc
                | not inTail, hasMaybe
                , Just nm <- localVarName pc.arr, isTrackedArr nm
                , isClosedPureExprSet targetSet pc.idx ->
                    Just (recOp nm false Nothing)
              _ -> case extractPopImplCall currentMod (NeutralExpr (UncurriedEffectApp fn args)) of
                Just popc
                  | not inTail, hasMaybe
                  , Just nm <- localVarName popc.arr, isTrackedArr nm ->
                      Just (recOp nm true Nothing)
                _ -> Nothing
        NeutralExpr (EffectBind mbId lvl val cont) -> do
          let bName = identOf mbId lvl
              realVal = stripEff val
          guard (not (Set.member bName targetSet))
          case extractPeekImplCall currentMod realVal of
            Just pc -> do
              arrNm <- localVarName pc.arr
              guard (isTrackedArr arrNm && isClosedPureExprSet targetSet pc.idx)
              let fv = "__purust_peek_" <> bName
                  declTy = fromMaybe Any (map stArrElemType (declaredSTArrHint arrNm))
              case extractFusedPeekBranch bName fv cont of
                Just br -> do
                  let justReturnsFv = case stripCodegenWrappers br.justArm of
                        NeutralExpr (EffectPure je) -> localVarName je == Just fv
                        _ -> false
                      nHint = if justReturnsFv then
                        case stripCodegenWrappers br.nothingArm of
                          NeutralExpr (EffectPure ne) -> hintFromExprType (inferTypeExpr currentMod aritiesMap globalClassFields curBound ne)
                          _ -> Nothing
                      else Nothing
                      fvTy = case nHint of
                        Just h -> stArrElemType h
                        Nothing -> declTy
                  rJ <- goA inTail (Map.insert fv fvTy curBound) br.justArm
                  rN <- goA inTail curBound br.nothingArm
                  pure (mergeRes (recOp arrNm false nHint) (mergeRes rJ rN))
                Nothing -> case extractFusedPeekLet bName fv cont of
                  Just pl
                    | not (Set.member pl.letName targetSet)
                    , not (isEffectNode pl.justVal) && not (isEffectNode pl.nothingVal)
                    , isClosedPureExprSet targetSet pl.justVal && isClosedPureExprSet targetSet pl.nothingVal -> do
                        let nTy = inferTypeExpr currentMod aritiesMap globalClassFields curBound pl.nothingVal
                            nHint = if localVarName pl.justVal == Just fv then hintFromExprType nTy else Nothing
                            fvTy = case nHint of
                              Just h -> stArrElemType h
                              Nothing -> declTy
                            jTy = inferTypeExpr currentMod aritiesMap globalClassFields (Map.insert fv fvTy curBound) pl.justVal
                            letTy = if unwrapType jTy == unwrapType nTy then jTy
                                    else if unwrapType jTy == Any then nTy
                                    else if unwrapType nTy == Any then jTy
                                    else Any
                        rRest <- goA inTail (Map.insert pl.letName letTy curBound) pl.rest
                        pure (mergeRes (recOp arrNm false nHint) rRest)
                  _ -> do
                    guard hasMaybe
                    let valTy = inferTypeExpr currentMod aritiesMap globalClassFields curBound val
                        boundTy = case unwrapType valTy of
                          ADT _ _ [t] -> t
                          _ -> Any
                        nextBound = if bName == "_" then curBound else Map.insert bName boundTy curBound
                    rCont <- goA inTail nextBound cont
                    pure (mergeRes (recOp arrNm false Nothing) rCont)
            Nothing -> do
              r1 <- goA false curBound realVal
              let valTy = inferTypeExpr currentMod aritiesMap globalClassFields curBound val
                  boundTy = case unwrapType valTy of
                    ADT _ _ [t] -> t
                    _ -> Any
                  nextBound = if bName == "_" then curBound else Map.insert bName boundTy curBound
              r2 <- goA inTail nextBound cont
              pure (mergeRes r1 r2)
        NeutralExpr (Branch pairs def) -> do
          guard (Array.all (\(Pair c _) -> isClosedPureExprSet targetSet c) (NonEmptyArray.toArray pairs))
          rDef <- goA inTail curBound def
          Array.foldl (\mbAcc (Pair _ arm) -> do
            acc <- mbAcc
            rArm <- goA inTail curBound arm
            pure (mergeRes acc rArm)
          ) (Just rDef) (NonEmptyArray.toArray pairs)
        NeutralExpr (Let mbId lvl val b) ->
          let bName = identOf mbId lvl
          in case inlineEffectLetWith reuseContext currentMod bName val b of
            Just inlined -> goA inTail curBound inlined
            Nothing ->
              if not (Set.member bName targetSet) && isClosedPureExprSet targetSet val then
                let vTy = inferTypeExpr currentMod aritiesMap globalClassFields curBound val
                in goA inTail (Map.insert bName vTy curBound) b
              else Nothing
        _ -> Nothing

    closePerms perms m =
      let step cur = Array.foldl (\acc (Tuple a b) ->
            let ea = fromMaybe { writes: false, hints: Set.empty } (Map.lookup a acc)
                eb = fromMaybe { writes: false, hints: Set.empty } (Map.lookup b acc)
                merged = { writes: ea.writes || eb.writes, hints: Set.union ea.hints eb.hints }
            in Map.insert a merged (Map.insert b merged acc)) cur perms
      in if Array.null perms then m else step (step (step m))

    cells = Array.foldl (\acc r -> mergeC acc (collectCells r)) emptyC roots
    allVars = Set.union cells.st (Set.union cells.eff cells.stArr)
    eligibleVar nm =
      (not (Set.member nm loopParams) || isJust (selfParamIdx nm))
        && not (Set.member nm cells.shadowed)
        && isDirectValueLocal reuseContext nm
        && case Map.lookup nm loopBound of
             Just ty -> codegenExprTypeWithValueEnums valueEnums currentMod false ty == "crate::UnknownType"
             Nothing -> false
    arrVars = Array.filter (\nm -> not (Map.member nm reuseContext.intSTArrVars) && not (Map.member nm reuseContext.strBuilderVars) && not (Map.member nm reuseContext.cpBuilderVars)) (Array.fromFoldable cells.stArr)
    arrSet = Set.fromFoldable arrVars
    checkManySTArrs =
      let step mbAcc r = do
            acc <- mbAcc
            res <- checkClosedSTArrs arrSet loopBound r
            pure { info: Map.unionWith (\a b -> { writes: a.writes || b.writes, hints: Set.union a.hints b.hints }) acc.info res.info, perms: acc.perms <> res.perms }
      in Array.foldl step (Just { info: Map.empty, perms: [] }) roots
    checkManyIntRef targetVar isST =
      let step mbAcc r = do
            acc <- mbAcc
            res <- checkClosedIntRef targetVar isST loopBound r
            pure { reads: acc.reads || res.reads, writes: acc.writes || res.writes }
      in Array.foldl step (Just { reads: false, writes: false }) roots
    mbClosedArrs =
      if not reuseContext.hasLockedOuterSTArr && not (Array.null arrVars) && Array.length arrVars <= 6 && Array.all eligibleVar arrVars then
        case checkManySTArrs of
          Just stRes ->
            let seedMap = Array.foldl (\acc nm ->
                  case declaredSTArrHint nm of
                    Just h -> Map.insertWith (\a b -> { writes: a.writes || b.writes, hints: Set.union a.hints b.hints }) nm { writes: false, hints: Set.singleton h } acc
                    Nothing -> acc
                ) stRes.info arrVars
                infoMap = closePerms stRes.perms seedMap
                specs = map (\nm ->
                  let entry = fromMaybe { writes: true, hints: Set.empty } (Map.lookup nm infoMap)
                      declH = declaredSTArrHint nm
                      allHints = entry.hints
                      elemKind =
                        if Set.member STArrBoxed allHints then STArrBoxed
                        else case Array.fromFoldable allHints of
                          [ single ] -> single
                          _ -> fromMaybe STArrBoxed declH
                  in { varName: nm, elemKind, readOnly: not entry.writes }
                ) arrVars
            in Just (ClosedSTArrs specs)
          Nothing -> Nothing
      else Nothing
  in case mbClosedArrs of
    Just ca -> Just ca
    Nothing -> case Array.fromFoldable allVars of
       [ targetVar ] | eligibleVar targetVar ->
         let inST = Set.member targetVar cells.st
             inEff = Set.member targetVar cells.eff
             inArr = Set.member targetVar cells.stArr
         in if inST && not inEff && not inArr then
              case checkManyIntRef targetVar true of
                Just rw | rw.reads || rw.writes ->
                  Just (ClosedIntRef { varName: targetVar, isST: true, reads: rw.reads, writes: rw.writes })
                _ -> Nothing
            else if inEff && not inST && not inArr then
              case checkManyIntRef targetVar false of
                Just rw | rw.reads || rw.writes ->
                  Just (ClosedIntRef { varName: targetVar, isST: false, reads: rw.reads, writes: rw.writes })
                _ -> Nothing
            else Nothing
       _ -> Nothing

wrapClosedLoopCell
  :: ValueEnums
  -> String
  -> ReuseContext
  -> Map.Map String ExprType
  -> Map.Map String (Array (Tuple String ExprType))
  -> Map.Map String ExprType
  -> Set.Set String
  -> NeutralExpr
  -> (ReuseContext -> Boolean -> String)
  -> String
wrapClosedLoopCell = wrapClosedLoopCellWithSelf Nothing

wrapClosedLoopCellMany
  :: ValueEnums
  -> String
  -> ReuseContext
  -> Map.Map String ExprType
  -> Map.Map String (Array (Tuple String ExprType))
  -> Map.Map String ExprType
  -> Set.Set String
  -> Array NeutralExpr
  -> (ReuseContext -> Boolean -> String)
  -> String
wrapClosedLoopCellMany valueEnums currentMod reuseContext aritiesMap globalClassFields loopBound loopParams roots emitLoop =
  wrapClosedLoopCellInner Nothing valueEnums currentMod reuseContext aritiesMap globalClassFields loopBound loopParams roots emitLoop

wrapClosedLoopCellWithSelf
  :: Maybe String
  -> ValueEnums
  -> String
  -> ReuseContext
  -> Map.Map String ExprType
  -> Map.Map String (Array (Tuple String ExprType))
  -> Map.Map String ExprType
  -> Set.Set String
  -> NeutralExpr
  -> (ReuseContext -> Boolean -> String)
  -> String
wrapClosedLoopCellWithSelf mbSelfLoop =
  wrapClosedLoopCellWithSelfParams (map (\nm -> { name: nm, params: [] }) mbSelfLoop)

wrapClosedLoopCellWithSelfParams
  :: Maybe { name :: String, params :: Array String }
  -> ValueEnums
  -> String
  -> ReuseContext
  -> Map.Map String ExprType
  -> Map.Map String (Array (Tuple String ExprType))
  -> Map.Map String ExprType
  -> Set.Set String
  -> NeutralExpr
  -> (ReuseContext -> Boolean -> String)
  -> String
wrapClosedLoopCellWithSelfParams mbSelfLoop valueEnums currentMod reuseContext aritiesMap globalClassFields loopBound loopParams rootBody emitLoop =
  wrapClosedLoopCellInner mbSelfLoop valueEnums currentMod reuseContext aritiesMap globalClassFields loopBound loopParams [ rootBody ] emitLoop

wrapClosedLoopCellInner
  :: Maybe { name :: String, params :: Array String }
  -> ValueEnums
  -> String
  -> ReuseContext
  -> Map.Map String ExprType
  -> Map.Map String (Array (Tuple String ExprType))
  -> Map.Map String ExprType
  -> Set.Set String
  -> Array NeutralExpr
  -> (ReuseContext -> Boolean -> String)
  -> String
wrapClosedLoopCellInner mbSelfLoop valueEnums currentMod reuseContext aritiesMap globalClassFields loopBound loopParams roots emitLoop =
  case analyzeClosedLoopCellWithSelfMany mbSelfLoop valueEnums currentMod reuseContext aritiesMap globalClassFields loopBound loopParams roots of
    Nothing -> emitLoop reuseContext false
    Just (ClosedIntRef r) ->
      let stPrefix = if currentMod == "Control_Monad_ST_Internal" then "crate::" else "Purs_Control_Monad_ST_Internal::"
          refPrefix = if currentMod == "Effect_Ref" then "crate::" else "Purs_Effect_Ref::"
          Tuple cellDecl cellExpr = case Map.lookup r.varName reuseContext.hoistedRefs of
            Just h | h.isST == r.isST -> Tuple "" h.cellVar
            _ ->
              let unwrapFn = if r.isST then stPrefix <> "Control_Monad_ST_Internal_unwrap_cell" else refPrefix <> "Effect_Ref_unwrap_cell"
              in Tuple ("let __purust_cl_cell = " <> unwrapFn <> "(&" <> r.varName <> ");\n    ") "__purust_cl_cell"
          valVar = "__purust_rv_" <> r.varName
      in if not r.reads && r.writes then
           let wrVar = "__purust_rw_" <> r.varName
               fastCtx = reuseContext { intRefVars = Map.insert r.varName { valVar, isST: r.isST, trackWritten: Just wrVar } reuseContext.intRefVars }
           in "{\n    " <> cellDecl <> "let mut " <> valVar <> ": i64 = 0;\n    let mut " <> wrVar <> ": bool = false;\n    let __purust_cl_res = {\n        " <> emitLoop fastCtx true <> "\n    };\n    if " <> wrVar <> " {\n        *" <> cellExpr <> ".lock() = purust_core::Value::Int(" <> valVar <> ");\n    }\n    __purust_cl_res\n}"
         else if r.reads && not r.writes then
           let fastCtx = reuseContext { intRefVars = Map.insert r.varName { valVar, isST: r.isST, trackWritten: Nothing } reuseContext.intRefVars }
           in "{\n    " <> cellDecl <> "let __purust_cl_opt = if let purust_core::Value::Int(__v) = *" <> cellExpr <> ".lock() { std::option::Option::Some(__v) } else { std::option::Option::None };\n    if let std::option::Option::Some(mut " <> valVar <> ") = __purust_cl_opt {\n        " <> emitLoop fastCtx true <> "\n    } else {\n        " <> emitLoop reuseContext false <> "\n    }\n}"
         else
           let fastCtx = reuseContext { intRefVars = Map.insert r.varName { valVar, isST: r.isST, trackWritten: Nothing } reuseContext.intRefVars }
           in "{\n    " <> cellDecl <> "let mut __purust_cl_guard = " <> cellExpr <> ".lock();\n    if let purust_core::Value::Int(mut " <> valVar <> ") = *__purust_cl_guard {\n        let __purust_cl_res = {\n            " <> emitLoop fastCtx true <> "\n        };\n        *__purust_cl_guard = purust_core::Value::Int(" <> valVar <> ");\n        __purust_cl_res\n    } else {\n        drop(__purust_cl_guard);\n        " <> emitLoop reuseContext false <> "\n    }\n}"
    Just (ClosedSTArrs arrs) ->
      let arrStPrefix = if currentMod == "Data_Array_ST" then "crate::" else "Purs_Data_Array_ST::"
          fastLoopCode = emitLoop fastCtx true
          slowLoopCode = emitLoop reuseContext false
          baseBlkLabel = "'__purust_st_cblk_" <> (fromMaybe "0" (map _.varName (Array.head arrs)))
          pickUniqueLbl lbl = if String.contains (Pattern lbl) fastLoopCode || String.contains (Pattern lbl) slowLoopCode then pickUniqueLbl (lbl <> "_n") else lbl
          blkLabel = pickUniqueLbl baseBlkLabel
          fastEntries = map (\a ->
            Tuple a.varName { vecVar: "__purust_starr_vec_" <> a.varName, elemKind: a.elemKind, readOnly: a.readOnly }
          ) arrs
          fastCtx = reuseContext { intSTArrVars = Map.union (Map.fromFoldable fastEntries) reuseContext.intSTArrVars, hasLockedOuterSTArr = true }
          n = Array.length arrs
          cellDecls = String.joinWith "" (Array.mapWithIndex (\i a ->
            "    let __st_c_" <> show i <> " = " <> arrStPrefix <> "purust_st_array(" <> borrowValueLocalExpr reuseContext a.varName <> ");\n"
          ) arrs)
          disjointChecks =
            if n <= 1 then []
            else Array.concatMap (\i ->
              map (\j -> "!std::ptr::eq(__st_c_" <> show i <> ", __st_c_" <> show j <> ")") (Array.range (i + 1) (n - 1))
            ) (Array.range 0 (n - 2))
          singleByteLocked = case arrs of
            [ a ] | a.elemKind == STArrInt ->
              let byteSafe = a.readOnly || Array.all (areWritesByteSafe currentMod reuseContext.stWorkerSpecs Set.empty (Set.singleton a.varName)) roots
                  smallGuarded = not a.readOnly && not (closedCellUsesSTWorkerOn currentMod reuseContext.stWorkerSpecs a.varName roots) && Array.all (exprSizeWithin 1000) roots
              in if not byteSafe && not smallGuarded then Nothing
                 else
                   let bKind = if byteSafe then STArrByte else STArrByteGuard
                       bCtx = reuseContext { intSTArrVars = Map.insert a.varName { vecVar: "__purust_starr_vec_" <> a.varName, elemKind: bKind, readOnly: a.readOnly } reuseContext.intSTArrVars, hasLockedOuterSTArr = true }
                       mutKw = if a.readOnly then "" else "mut "
                       bMeth = if a.readOnly then "as_slice_bytes()" else if byteSafe then "try_mut_bytes()" else "try_byte_guard()"
                       iMeth = if a.readOnly then "as_slice_int32s()" else "try_mut_int32s_or_empty()"
                   in Just ("        let " <> mutKw <> "__st_g_0 = __st_c_0.lock();\n"
                        <> "        if let std::option::Option::Some(mut __purust_starr_vec_" <> a.varName <> ") = (*__st_g_0)." <> bMeth <> " {\n            break " <> blkLabel <> " {\n                " <> emitLoop bCtx true <> "\n            };\n        }\n"
                        <> "        if let std::option::Option::Some(mut __purust_starr_vec_" <> a.varName <> ") = (*__st_g_0)." <> iMeth <> " {\n            break " <> blkLabel <> " {\n                " <> fastLoopCode <> "\n            };\n        }\n")
            _ -> Nothing
          guardDecls = String.joinWith "" (Array.mapWithIndex (\i a ->
            let mutKw = if a.readOnly && a.elemKind /= STArrInt then "" else "mut "
            in "        let " <> mutKw <> "__st_g_" <> show i <> " = __st_c_" <> show i <> ".lock();\n"
          ) arrs)
          optExprs = Array.mapWithIndex (\i a ->
            let g = "(*__st_g_" <> show i <> ")"
            in case a.readOnly, a.elemKind of
              true, STArrInt -> g <> ".ensure_slice_int32s()"
              true, STArrNumber -> g <> ".as_slice_numbers()"
              true, STArrBool -> g <> ".as_slice_bools()"
              true, _ -> g <> ".as_slice_boxed()"
              false, STArrInt -> g <> ".ensure_mut_int32s()"
              false, STArrNumber -> g <> ".ensure_mut_numbers()"
              false, STArrBool -> g <> ".ensure_mut_bools()"
              false, _ -> g <> ".ensure_mut_boxed()"
          ) arrs
          patBinds = map (\a -> "std::option::Option::Some(mut __purust_starr_vec_" <> a.varName <> ")") arrs
          patStr = if n == 1 then fromMaybe "_" (Array.head patBinds) else "(" <> String.joinWith ", " patBinds <> ")"
          valStr = if n == 1 then fromMaybe "std::option::Option::None" (Array.head optExprs) else "(" <> String.joinWith ", " optExprs <> ")"
          lockedInner = fromMaybe (guardDecls <> "        if let " <> patStr <> " = " <> valStr <> " {\n            break " <> blkLabel <> " {\n                " <> fastLoopCode <> "\n            };\n        }\n") singleByteLocked
          disjointWrapped = if Array.null disjointChecks then "    {\n" <> lockedInner <> "    }\n" else "    if " <> String.joinWith " && " disjointChecks <> " {\n" <> lockedInner <> "    }\n"
      in blkLabel <> ": {\n" <> cellDecls <> disjointWrapped <> "    " <> slowLoopCode <> "\n}"
