-- | Beta-reduction for local partial-application `Let` bindings.
module Purust.CodeGen.TypeRepr.InlinePartialApp
  ( inlinePartialAppLet
  , rewritePartialCalls
  ) where

import Prelude
import Control.Alternative (guard)
import Data.Array as Array
import Data.Array.NonEmpty as NonEmptyArray
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe, isJust, isNothing)
import Data.Newtype (unwrap)
import Data.Set as Set
import Data.Tuple (Tuple(..))
import PureScript.Backend.Optimizer.CoreFn (ExprType(..), Ident(..), Literal(..), Prop(..))
import PureScript.Backend.Optimizer.Semantics (NeutralExpr(..))
import PureScript.Backend.Optimizer.Syntax (BackendAccessor(..), BackendEffect(..), BackendOperator(..), BackendSyntax(..), Pair(..))
import PureScript.Backend.Optimizer.Syntax as Syn
import Purust.CodeGen.TypeRepr.AlphaSubst (isTrivialPureArg)
import Purust.CodeGen.TypeRepr.ExprUtils (directCallName, exprMentionsVar, freeVariables, localVarName, stripCodegenWrappers)
import Purust.CodeGen.TypeRepr.Names (sanitizeIdentPure)
import Purust.CodeGen.TypeRepr.Render (extractAllArgTypes, unwrapType)
import Purust.ListIntrinsics (classifyBoolFoldMapMonoid)

-- | Beta-reduce `let f = g a0 ... in ... (f b0 ...) ...` when `a0 ...` are
-- | trivial pure expressions (literals/locals) and `f` is only used as the head
-- | of an application (<= 2 uses). Eliminates transient partial-application Rc
-- | closures (e.g. Church numeral composition, unused branch helpers).
inlinePartialAppLet :: String -> Map.Map String ExprType -> Map.Map String ExprType -> String -> NeutralExpr -> NeutralExpr -> Maybe NeutralExpr
inlinePartialAppLet currentMod aritiesMap bound letName letVal cont = case stripCodegenWrappers letVal of
  NeutralExpr (Abs params lamBody)
    | paramsArr <- NonEmptyArray.toArray params
    , paramNames <- map (\(Tuple m l) -> identNameOf m l) paramsArr
    , Array.length (Array.nub paramNames) == Array.length paramNames ->
        let usedExactlyOnce target root =
              let go rem (NeutralExpr syn)
                    | rem < 0 = -1
                    | otherwise = case syn of
                        Local m l -> if identNameOf m l == target then rem - 1 else rem
                        Var _ -> rem
                        CtorDef _ _ _ _ -> rem
                        PrimUndefined -> rem
                        Fail _ -> rem
                        Typed _ inner -> go rem inner
                        Syn.TypeApp inner _ -> go rem inner
                        Accessor base _ -> go rem base
                        EffectPure v -> go rem v
                        EffectDefer inner -> go rem inner
                        PrimOp (Op1 _ a) -> go rem a
                        PrimOp (Op2 _ a b) -> let r1 = go rem a in if r1 < 0 then -1 else go r1 b
                        PrimEffect eff -> case eff of
                          EffectRefNew a -> go rem a
                          EffectRefRead a -> go rem a
                          EffectRefWrite a b -> let r1 = go rem a in if r1 < 0 then -1 else go r1 b
                        App fn as -> let r1 = go rem fn in if r1 < 0 then -1 else goArr r1 (NonEmptyArray.toArray as)
                        UncurriedApp fn as -> let r1 = go rem fn in if r1 < 0 then -1 else goArr r1 as
                        UncurriedEffectApp fn as -> let r1 = go rem fn in if r1 < 0 then -1 else goArr r1 as
                        Let m l v b -> let r1 = go rem v in if r1 < 0 || identNameOf m l == target then r1 else go r1 b
                        EffectBind m l v b -> let r1 = go rem v in if r1 < 0 || identNameOf m l == target then r1 else go r1 b
                        Abs ps b -> if Array.any (\(Tuple m l) -> identNameOf m l == target) (NonEmptyArray.toArray ps) then rem else go rem b
                        UncurriedAbs ps b -> if Array.any (\(Tuple m l) -> identNameOf m l == target) ps then rem else go rem b
                        UncurriedEffectAbs ps b -> if Array.any (\(Tuple m l) -> identNameOf m l == target) ps then rem else go rem b
                        LetRec _ bs b ->
                          let arr = NonEmptyArray.toArray bs
                          in if Array.any (\(Tuple (Ident n) _) -> sanitizeIdentPure n == target) arr then rem
                             else let r1 = Array.foldl (\r (Tuple _ v) -> if r < 0 then -1 else go r v) rem arr in if r1 < 0 then -1 else go r1 b
                        Branch bs d ->
                          let r1 = Array.foldl (\r (Pair c b) -> if r < 0 then -1 else let r' = go r c in if r' < 0 then -1 else go r' b) rem (NonEmptyArray.toArray bs)
                          in if r1 < 0 then -1 else go r1 d
                        Update base ps ->
                          let r1 = go rem base
                          in if r1 < 0 then -1 else Array.foldl (\r (Prop _ v) -> if r < 0 then -1 else go r v) r1 ps
                        CtorSaturated _ _ _ _ fs -> Array.foldl (\r (Tuple _ v) -> if r < 0 then -1 else go r v) rem fs
                        Lit (LitArray xs) -> goArr rem xs
                        Lit (LitRecord ps) -> Array.foldl (\r (Prop _ v) -> if r < 0 then -1 else go r v) rem ps
                        Lit _ -> rem
                  goArr rem = Array.foldl (\r ch -> if r < 0 then -1 else go r ch) rem
              in go 1 root == 0
            mbAlias = case stripCodegenWrappers cont of
              NeutralExpr (Let mbA aLvl aVal aBody)
                | localVarName aVal == Just letName
                , aNm <- identNameOf mbA aLvl
                , aNm /= letName
                , not (exprMentionsVar letName aBody) -> Just { aNm, aBody }
              _ -> Nothing
            preCheckOk = case mbAlias of
              Just al -> usedExactlyOnce al.aNm al.aBody
              Nothing -> usedExactlyOnce letName cont
        in if not preCheckOk then Nothing
           else
             let lamFvs = Set.difference (freeVariables lamBody) (Set.fromFoldable paramNames)
             in if Set.member letName lamFvs then Nothing
                else
                  let paramTys = case letVal of
                        NeutralExpr (Typed t _) -> extractAllArgTypes t
                        _ -> []
                      Tuple targetName targetCont = case mbAlias of
                        Just al | not (Set.member al.aNm lamFvs) -> Tuple al.aNm al.aBody
                        _ -> Tuple letName cont
                  in case rewriteSingleAbsCall targetName lamFvs paramTys paramsArr paramNames lamBody targetCont of
                    Just { count: 1, expr: rewritten } -> Just rewritten
                    _ -> Nothing
  NeutralExpr (App fn partialArgs)
    | pArr <- NonEmptyArray.toArray partialArgs
    , isEligibleHead fn (Array.length pArr)
    , isBoolFoldMapPartial <- isBoolFoldMapPartialApp fn pArr
    , allTrivial <- Array.all isTrivialPureArg pArr
    , allTrivialOrLocal <- Array.all (\a -> isTrivialPureArg a || isJust (localVarName a)) pArr
    , allPure <- isBoolFoldMapPartial || allTrivialOrLocal || Array.all (\a -> isTrivialPureArg a || isJust (localVarName a) || isPureAbsArg a || isLocalFieldAccess a) pArr
    , allPure
    , pFvs <- Set.union (freeVariables fn) (Array.foldl (\a e -> Set.union a (freeVariables e)) Set.empty pArr)
    , not (Set.member letName pFvs) ->
        let isLocalHead = isNothing (directCallName currentMod fn)
            maxDup = if isBoolFoldMapPartial then 8 else if allTrivial && not isLocalHead then 2 else 1
            allowInside = isBoolFoldMapPartial || (allTrivialOrLocal && not isLocalHead)
        in case rewritePartialCalls maxDup allowInside letName pFvs fn pArr cont of
          Just { count, expr: rewritten } | count >= 1 && count <= maxDup -> Just rewritten
          _ -> Nothing
  _ -> Nothing
  where
  identNameOf mbId lvl = case mbId of
    Just (Ident n) -> sanitizeIdentPure n
    Nothing -> "lvl_" <> show (unwrap lvl)
  isBoolFoldMapDict e =
    Set.isEmpty (freeVariables e) && isJust (classifyBoolFoldMapMonoid currentMod e)
  isFoldableListOrArray e = case directCallName currentMod e of
    Just "Data_List_Types_foldableList" -> true
    Just "Data_Foldable_foldableArray" -> true
    _ -> false
  isBoolFoldMapPartialApp fn pArr = case stripCodegenWrappers fn, pArr of
    NeutralExpr (Accessor dict (GetProp "foldMap")), [ monDict ] ->
      isFoldableListOrArray dict && isBoolFoldMapDict monDict
    _, [ foldDict, monDict ] ->
      (directCallName currentMod fn == Just "Data_Foldable_foldMap"
        || directCallName currentMod fn == Just "Data_Foldable_foldMapDefaultR"
        || directCallName currentMod fn == Just "Data_Foldable_foldMapDefaultL")
        && isFoldableListOrArray foldDict
        && isBoolFoldMapDict monDict
    _, _ -> false
  isPureAbsArg e = case stripCodegenWrappers e of
    NeutralExpr (Abs _ _) -> true
    NeutralExpr (UncurriedAbs _ _) -> true
    _ -> false
  isLocalFieldAccess e = case stripCodegenWrappers e of
    NeutralExpr (Accessor b (GetCtorField _ _ _ _ _ _)) -> isJust (localVarName b)
    NeutralExpr (Accessor b (GetProp _)) -> isJust (localVarName b)
    _ -> false
  isEligibleHead fn pLen = case directCallName currentMod fn of
    Just fullName -> case Map.lookup fullName aritiesMap of
      Just fnTy -> Array.length (extractAllArgTypes fnTy) > pLen
      Nothing -> false
    Nothing -> case stripCodegenWrappers fn of
      NeutralExpr (Accessor dictBase (GetProp _)) ->
        isJust (directCallName currentMod dictBase)
          || (isJust (localVarName dictBase) && case fn of
                NeutralExpr (Typed fnTy _) -> Array.length (extractAllArgTypes fnTy) > pLen
                _ -> case letVal of
                  NeutralExpr (Typed valTy _) -> Array.length (extractAllArgTypes valTy) >= 1
                  _ -> false)
      _ -> case localVarName fn of
        Just fnNm | fnNm /= letName -> case Map.lookup fnNm bound of
          Just fnTy -> Array.length (extractAllArgTypes fnTy) > pLen
          Nothing -> false
        _ -> false

rewriteSingleAbsCall
  :: String
  -> Set.Set String
  -> Array ExprType
  -> Array (Tuple (Maybe Ident) Syn.Level)
  -> Array String
  -> NeutralExpr
  -> NeutralExpr
  -> Maybe { count :: Int, expr :: NeutralExpr }
rewriteSingleAbsCall targetName lamFvs paramTys paramsArr paramNames lamBody = go
  where
  nParams = Array.length paramsArr
  identNameOf mbId lvl = case mbId of
    Just (Ident n) -> sanitizeIdentPure n
    Nothing -> "lvl_" <> show (unwrap lvl)
  combineList :: forall a. (a -> Maybe { count :: Int, expr :: a }) -> Array a -> Maybe { count :: Int, expr :: Array a }
  combineList f xs = Array.foldl (\mbAcc x -> do
      acc <- mbAcc
      r <- f x
      let total = acc.count + r.count
      guard (total <= 1)
      pure { count: total, expr: Array.snoc acc.expr r.expr }
    ) (Just { count: 0, expr: [] }) xs
  noParamCapture argsArr =
    let argFvs = map freeVariables argsArr
    in Array.all (\i ->
      case Array.index paramNames i of
        Just pNm -> Array.all (\j -> not (Set.member pNm (fromMaybe Set.empty (Array.index argFvs j)))) (Array.range (i + 1) (nParams - 1))
        Nothing -> false
    ) (Array.range 0 (nParams - 2))
  needsHint a = case stripCodegenWrappers a of
    NeutralExpr (Abs _ _) -> true
    NeutralExpr (UncurriedAbs _ _) -> true
    NeutralExpr (UncurriedEffectAbs _ _) -> true
    NeutralExpr (Lit (LitRecord _)) -> true
    NeutralExpr (Lit (LitArray _)) -> true
    NeutralExpr (Accessor _ _) -> true
    NeutralExpr (Local _ _) -> true
    _ -> false
  wrapTypedArg idx a = case Array.index paramTys idx of
    Just expTy | needsHint a -> case unwrapType expTy of
      Any -> a
      TypeVar _ -> a
      Record (Row _ (Just _)) -> a
      _ -> NeutralExpr (Typed expTy a)
    _ -> a
  go e@(NeutralExpr syntax) = case syntax of
    App head args
      | localVarName head == Just targetName
      , argsArr <- NonEmptyArray.toArray args
      , Array.length argsArr == nParams -> do
          ra <- combineList go argsArr
          guard (ra.count == 0)
          guard (nParams <= 1 || noParamCapture ra.expr)
          let inlined = Array.foldr (\(Tuple idx (Tuple (Tuple mbP pLvl) a)) acc -> NeutralExpr (Let mbP pLvl (wrapTypedArg idx a) acc)) lamBody (Array.mapWithIndex Tuple (Array.zip paramsArr ra.expr))
          pure { count: 1, expr: inlined }
    Local mbId lvl ->
      if identNameOf mbId lvl == targetName then Nothing else Just { count: 0, expr: e }
    Var _ -> Just { count: 0, expr: e }
    CtorDef _ _ _ _ -> Just { count: 0, expr: e }
    PrimUndefined -> Just { count: 0, expr: e }
    Fail _ -> Just { count: 0, expr: e }
    Lit lit -> case lit of
      LitArray xs -> map (\r -> { count: r.count, expr: NeutralExpr (Lit (LitArray r.expr)) }) (combineList go xs)
      LitRecord ps -> map (\r -> { count: r.count, expr: NeutralExpr (Lit (LitRecord r.expr)) }) (combineList (\(Prop k v) -> map (\rv -> { count: rv.count, expr: Prop k rv.expr }) (go v)) ps)
      _ -> Just { count: 0, expr: e }
    App head args -> do
      rf <- go head
      ra <- combineList go (NonEmptyArray.toArray args)
      let total = rf.count + ra.count
      guard (total <= 1)
      argsNe <- NonEmptyArray.fromArray ra.expr
      pure { count: total, expr: NeutralExpr (App rf.expr argsNe) }
    UncurriedApp head args -> do
      rf <- go head
      ra <- combineList go args
      let total = rf.count + ra.count
      guard (total <= 1)
      pure { count: total, expr: NeutralExpr (UncurriedApp rf.expr ra.expr) }
    UncurriedEffectApp head args -> do
      rf <- go head
      ra <- combineList go args
      let total = rf.count + ra.count
      guard (total <= 1)
      pure { count: total, expr: NeutralExpr (UncurriedEffectApp rf.expr ra.expr) }
    Accessor base acc -> map (\rb -> { count: rb.count, expr: NeutralExpr (Accessor rb.expr acc) }) (go base)
    Update base props -> do
      rb <- go base
      rp <- combineList (\(Prop k v) -> map (\rv -> { count: rv.count, expr: Prop k rv.expr }) (go v)) props
      let total = rb.count + rp.count
      guard (total <= 1)
      pure { count: total, expr: NeutralExpr (Update rb.expr rp.expr) }
    CtorSaturated q ct tn cn fields ->
      map (\rf -> { count: rf.count, expr: NeutralExpr (CtorSaturated q ct tn cn rf.expr) }) (combineList (\(Tuple k v) -> map (\rv -> { count: rv.count, expr: Tuple k rv.expr }) (go v)) fields)
    PrimOp op -> case op of
      Op1 op1 a -> map (\ra -> { count: ra.count, expr: NeutralExpr (PrimOp (Op1 op1 ra.expr)) }) (go a)
      Op2 op2 a b -> do
        ra <- go a
        rb <- go b
        let total = ra.count + rb.count
        guard (total <= 1)
        pure { count: total, expr: NeutralExpr (PrimOp (Op2 op2 ra.expr rb.expr)) }
    PrimEffect eff -> case eff of
      EffectRefNew a -> map (\r -> { count: r.count, expr: NeutralExpr (PrimEffect (EffectRefNew r.expr)) }) (go a)
      EffectRefRead a -> map (\r -> { count: r.count, expr: NeutralExpr (PrimEffect (EffectRefRead r.expr)) }) (go a)
      EffectRefWrite a b -> do
        ra <- go a
        rb <- go b
        let total = ra.count + rb.count
        guard (total <= 1)
        pure { count: total, expr: NeutralExpr (PrimEffect (EffectRefWrite ra.expr rb.expr)) }
    Branch pairs def -> do
      rp <- combineList (\(Pair c b) -> do
        rc <- go c
        rb <- go b
        let total = rc.count + rb.count
        guard (total <= 1)
        pure { count: total, expr: Pair rc.expr rb.expr }
      ) (NonEmptyArray.toArray pairs)
      rd <- go def
      let total = rp.count + rd.count
      guard (total <= 1)
      pairsNe <- NonEmptyArray.fromArray rp.expr
      pure { count: total, expr: NeutralExpr (Branch pairsNe rd.expr) }
    Let mbId lvl v b -> do
      let nm = identNameOf mbId lvl
      rv <- go v
      if nm == targetName then pure { count: rv.count, expr: NeutralExpr (Let mbId lvl rv.expr b) }
      else if Set.member nm lamFvs then
        if Set.member targetName (freeVariables b) then Nothing
        else pure { count: rv.count, expr: NeutralExpr (Let mbId lvl rv.expr b) }
      else do
        rb <- go b
        let total = rv.count + rb.count
        guard (total <= 1)
        pure { count: total, expr: NeutralExpr (Let mbId lvl rv.expr rb.expr) }
    Typed ty inner -> map (\r -> { count: r.count, expr: NeutralExpr (Typed ty r.expr) }) (go inner)
    Syn.TypeApp inner t -> map (\r -> { count: r.count, expr: NeutralExpr (Syn.TypeApp r.expr t) }) (go inner)
    EffectPure a -> map (\r -> { count: r.count, expr: NeutralExpr (EffectPure r.expr) }) (go a)
    EffectBind mbId lvl v b -> do
      let nm = identNameOf mbId lvl
      rv <- go v
      if nm == targetName then pure { count: rv.count, expr: NeutralExpr (EffectBind mbId lvl rv.expr b) }
      else if Set.member nm lamFvs then
        if Set.member targetName (freeVariables b) then Nothing
        else pure { count: rv.count, expr: NeutralExpr (EffectBind mbId lvl rv.expr b) }
      else do
        rb <- go b
        let total = rv.count + rb.count
        guard (total <= 1)
        pure { count: total, expr: NeutralExpr (EffectBind mbId lvl rv.expr rb.expr) }
    _ ->
      if Set.member targetName (freeVariables e) then Nothing else Just { count: 0, expr: e }

rewritePartialCalls :: Int -> Boolean -> String -> Set.Set String -> NeutralExpr -> Array NeutralExpr -> NeutralExpr -> Maybe { count :: Int, expr :: NeutralExpr }
rewritePartialCalls maxDup allowInsideAbs letName pFvs fn pArr = go
  where
  identNameOf mbId lvl = case mbId of
    Just (Ident n) -> sanitizeIdentPure n
    Nothing -> "lvl_" <> show (unwrap lvl)

  combineList :: forall a. (a -> Maybe { count :: Int, expr :: a }) -> Array a -> Maybe { count :: Int, expr :: Array a }
  combineList f xs = Array.foldl (\mbAcc x -> do
      acc <- mbAcc
      r <- f x
      let total = acc.count + r.count
      guard (total <= maxDup)
      pure { count: total, expr: Array.snoc acc.expr r.expr }
    ) (Just { count: 0, expr: [] }) xs

  go e@(NeutralExpr syntax) = case syntax of
    App head args
      | localVarName head == Just letName -> do
          ra <- combineList go (NonEmptyArray.toArray args)
          let total = 1 + ra.count
          guard (total <= maxDup)
          allNe <- NonEmptyArray.fromArray (pArr <> ra.expr)
          pure { count: total, expr: NeutralExpr (App fn allNe) }
    Local mbId lvl ->
      if identNameOf mbId lvl == letName then Nothing
      else Just { count: 0, expr: e }
    Var _ -> Just { count: 0, expr: e }
    CtorDef _ _ _ _ -> Just { count: 0, expr: e }
    PrimUndefined -> Just { count: 0, expr: e }
    Fail _ -> Just { count: 0, expr: e }
    Lit lit -> case lit of
      LitArray xs -> do
        r <- combineList go xs
        pure { count: r.count, expr: NeutralExpr (Lit (LitArray r.expr)) }
      LitRecord ps -> do
        r <- combineList (\(Prop k v) -> map (\rv -> { count: rv.count, expr: Prop k rv.expr }) (go v)) ps
        pure { count: r.count, expr: NeutralExpr (Lit (LitRecord r.expr)) }
      _ -> Just { count: 0, expr: e }
    App head args -> do
      rf <- go head
      ra <- combineList go (NonEmptyArray.toArray args)
      let total = rf.count + ra.count
      guard (total <= maxDup)
      argsNe <- NonEmptyArray.fromArray ra.expr
      pure { count: total, expr: NeutralExpr (App rf.expr argsNe) }
    UncurriedApp head args -> do
      rf <- go head
      ra <- combineList go args
      let total = rf.count + ra.count
      guard (total <= maxDup)
      pure { count: total, expr: NeutralExpr (UncurriedApp rf.expr ra.expr) }
    UncurriedEffectApp head args -> do
      rf <- go head
      ra <- combineList go args
      let total = rf.count + ra.count
      guard (total <= maxDup)
      pure { count: total, expr: NeutralExpr (UncurriedEffectApp rf.expr ra.expr) }
    Accessor base acc -> do
      rb <- go base
      pure { count: rb.count, expr: NeutralExpr (Accessor rb.expr acc) }
    Update base props -> do
      rb <- go base
      rp <- combineList (\(Prop k v) -> map (\rv -> { count: rv.count, expr: Prop k rv.expr }) (go v)) props
      let total = rb.count + rp.count
      guard (total <= maxDup)
      pure { count: total, expr: NeutralExpr (Update rb.expr rp.expr) }
    CtorSaturated q ct tn cn fields -> do
      rf <- combineList (\(Tuple k v) -> map (\rv -> { count: rv.count, expr: Tuple k rv.expr }) (go v)) fields
      pure { count: rf.count, expr: NeutralExpr (CtorSaturated q ct tn cn rf.expr) }
    PrimOp op -> case op of
      Op1 op1 a -> do
        ra <- go a
        pure { count: ra.count, expr: NeutralExpr (PrimOp (Op1 op1 ra.expr)) }
      Op2 op2 a b -> do
        ra <- go a
        rb <- go b
        let total = ra.count + rb.count
        guard (total <= maxDup)
        pure { count: total, expr: NeutralExpr (PrimOp (Op2 op2 ra.expr rb.expr)) }
    PrimEffect eff -> case eff of
      EffectRefNew a -> map (\r -> { count: r.count, expr: NeutralExpr (PrimEffect (EffectRefNew r.expr)) }) (go a)
      EffectRefRead a -> map (\r -> { count: r.count, expr: NeutralExpr (PrimEffect (EffectRefRead r.expr)) }) (go a)
      EffectRefWrite a b -> do
        ra <- go a
        rb <- go b
        let total = ra.count + rb.count
        guard (total <= maxDup)
        pure { count: total, expr: NeutralExpr (PrimEffect (EffectRefWrite ra.expr rb.expr)) }
    Branch pairs def -> do
      rp <- combineList (\(Pair c b) -> do
        rc <- go c
        rb <- go b
        let total = rc.count + rb.count
        guard (total <= maxDup)
        pure { count: total, expr: Pair rc.expr rb.expr }
      ) (NonEmptyArray.toArray pairs)
      rd <- go def
      let total = rp.count + rd.count
      guard (total <= maxDup)
      pairsNe <- NonEmptyArray.fromArray rp.expr
      pure { count: total, expr: NeutralExpr (Branch pairsNe rd.expr) }
    Let mbId lvl v b -> do
      let nm = identNameOf mbId lvl
      rv <- go v
      if nm == letName then
        pure { count: rv.count, expr: NeutralExpr (Let mbId lvl rv.expr b) }
      else if Set.member nm pFvs then
        if Set.member letName (freeVariables b) then Nothing
        else pure { count: rv.count, expr: NeutralExpr (Let mbId lvl rv.expr b) }
      else do
        rb <- go b
        let total = rv.count + rb.count
        guard (total <= maxDup)
        pure { count: total, expr: NeutralExpr (Let mbId lvl rv.expr rb.expr) }
    Abs ps b ->
      let pNames = Set.fromFoldable (map (\(Tuple mbId lvl) -> identNameOf mbId lvl) (NonEmptyArray.toArray ps))
      in if Set.member letName pNames then Just { count: 0, expr: e }
         else if not allowInsideAbs then
           if Set.member letName (freeVariables b) then Nothing
           else Just { count: 0, expr: e }
         else if not (Set.isEmpty (Set.intersection pNames pFvs)) then
           if Set.member letName (freeVariables b) then Nothing
           else Just { count: 0, expr: e }
         else map (\rb -> { count: rb.count, expr: NeutralExpr (Abs ps rb.expr) }) (go b)
    Typed ty inner -> map (\r -> { count: r.count, expr: NeutralExpr (Typed ty r.expr) }) (go inner)
    Syn.TypeApp inner t -> map (\r -> { count: r.count, expr: NeutralExpr (Syn.TypeApp r.expr t) }) (go inner)
    EffectPure a -> map (\r -> { count: r.count, expr: NeutralExpr (EffectPure r.expr) }) (go a)
    EffectDefer a -> map (\r -> { count: r.count, expr: NeutralExpr (EffectDefer r.expr) }) (go a)
    EffectBind mbId lvl v b -> do
      let nm = identNameOf mbId lvl
      rv <- go v
      if nm == letName then
        pure { count: rv.count, expr: NeutralExpr (EffectBind mbId lvl rv.expr b) }
      else if Set.member nm pFvs then
        if Set.member letName (freeVariables b) then Nothing
        else pure { count: rv.count, expr: NeutralExpr (EffectBind mbId lvl rv.expr b) }
      else do
        rb <- go b
        let total = rv.count + rb.count
        guard (total <= maxDup)
        pure { count: total, expr: NeutralExpr (EffectBind mbId lvl rv.expr rb.expr) }
    _ ->
      if Set.member letName (freeVariables e) then Nothing
      else Just { count: 0, expr: e }
