-- | Case-of-case constructor-branch fusion for `Let` decision trees.
module Purust.CodeGen.TypeRepr.InlineCtorBranch
  ( inlineCtorBranchLet
  ) where

import Prelude
import Control.Alternative (guard)
import Data.Array as Array
import Data.Array.NonEmpty as NonEmptyArray
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe, isJust)
import Data.Newtype (unwrap)
import Data.Set as Set
import Data.Traversable (traverse)
import Data.Tuple (Tuple(..))
import PureScript.Backend.Optimizer.CoreFn (Ident(..), Literal(..), Prop(..), Qualified(..))
import PureScript.Backend.Optimizer.Semantics (NeutralExpr(..))
import PureScript.Backend.Optimizer.Syntax (BackendAccessor(..), BackendOperator(..), BackendOperator1(..), BackendOperator2(..), BackendSyntax(..), Level(..), Pair(..))
import PureScript.Backend.Optimizer.Syntax as Syn
import Purust.CodeGen.TypeRepr.AlphaSubst (isTrivialPureArg)
import Purust.CodeGen.TypeRepr.ExprUtils (exprMentionsVar, freeVariables, localVarName, stripCodegenWrappers)
import Purust.CodeGen.TypeRepr.Names (sanitizeIdentPure)

-- | Case-of-case / constructor-branch fusion in `Let`:
-- | When `let x = val in branchOnTag(x)` has a decision tree `val` whose leaves
-- | construct saturated ADTs (e.g., `Either`/`Maybe`/`Tuple` monadic chains),
-- | push the tag dispatch into the leaves, resolve `OpIsTag` and `GetCtorField`
-- | (including one level of nested constructors such as `Right (Tuple a b)`),
-- | and beta-reduce trivial identity lambdas. Guarded by strict leaf/size limits
-- | and capture-avoidance checks to guarantee semantics preservation and zero
-- | code blowup.
inlineCtorBranchLet :: String -> Maybe Ident -> Level -> NeutralExpr -> NeutralExpr -> Maybe NeutralExpr
inlineCtorBranchLet targetName targetMbId targetLvl rawVal rawCont =
  if not (hasKnownCtorLeaf 12 rawVal) then Nothing
  else case matchTagDispatchHeader rawCont of
    Nothing -> Nothing
    Just rawDispatch -> runInline rawDispatch
  where
    hasKnownCtorLeaf depth e
      | depth <= 0 = false
      | otherwise = case stripCodegenWrappers e of
          NeutralExpr (CtorSaturated _ _ _ _ _) -> true
          NeutralExpr (Branch pairs def) ->
            Array.any (\(Pair _ b) -> hasKnownCtorLeaf (depth - 1) b) (NonEmptyArray.toArray pairs)
              || hasKnownCtorLeaf (depth - 1) def
          NeutralExpr (Let _ _ _ b) -> hasKnownCtorLeaf (depth - 1) b
          _ -> false

    matchTagDispatchHeader cont = case stripCodegenWrappers cont of
      NeutralExpr (Branch pairs def) ->
        let pArr = NonEmptyArray.toArray pairs
            extractArm (Pair cond arm) = case stripCodegenWrappers cond of
              NeutralExpr (PrimOp (Op1 (OpIsTag (Qualified _ (Ident ctorNm))) scrut))
                | localVarName scrut == Just targetName -> Just { ctor: ctorNm, arm }
              _ -> Nothing
        in case traverse extractArm pArr of
          Just arms | not (Array.null arms) -> Just { arms, def }
          _ -> Nothing
      _ -> Nothing

    localIdentOfPure mbId lvl = case mbId of
      Just (Ident n) -> sanitizeIdentPure n
      Nothing -> "lvl_" <> show (unwrap lvl)

    isSafePure e = case stripCodegenWrappers e of
      NeutralExpr (Lit (LitInt _)) -> true
      NeutralExpr (Lit (LitNumber _)) -> true
      NeutralExpr (Lit (LitString _)) -> true
      NeutralExpr (Lit (LitChar _)) -> true
      NeutralExpr (Lit (LitBoolean _)) -> true
      NeutralExpr (Local _ _) -> true
      NeutralExpr (Var _) -> true
      NeutralExpr (Abs _ _) -> true
      NeutralExpr (UncurriedAbs _ _) -> true
      NeutralExpr (CtorSaturated _ _ _ _ fs) -> Array.all (\(Tuple _ v) -> isSafePure v) fs
      NeutralExpr (PrimOp (Op1 _ a)) -> isSafePure a
      NeutralExpr (PrimOp (Op2 OpArrayIndex _ _)) -> false
      NeutralExpr (PrimOp (Op2 _ a b)) -> isSafePure a && isSafePure b
      NeutralExpr (Accessor base (GetCtorField _ _ _ _ _ _)) -> isSafePure base
      _ -> false

    exprSizeCap limit = go limit
      where
      go rem _ | rem <= 0 = Nothing
      go rem (NeutralExpr syn) = case syn of
        Typed _ inner -> go rem inner
        Syn.TypeApp inner _ -> go rem inner
        _ -> Array.foldl (\mbR ch -> mbR >>= \r -> go r ch) (Just (rem - 1)) (Array.fromFoldable syn)

    noEscapingUse allowedCtor = go
      where
      go (NeutralExpr syn) = case syn of
        Typed _ inner -> go inner
        Syn.TypeApp inner _ -> go inner
        Accessor base (GetCtorField _ _ _ (Ident cNm) _ _)
          | localVarName base == Just targetName -> cNm == allowedCtor
        Local mbId lvl -> localIdentOfPure mbId lvl /= targetName
        Let mbId lvl v b ->
          go v && (if localIdentOfPure mbId lvl == targetName then true else go b)
        EffectBind mbId lvl v b ->
          go v && (if localIdentOfPure mbId lvl == targetName then true else go b)
        Abs ps b ->
          if Array.any (\(Tuple mbId lvl) -> localIdentOfPure mbId lvl == targetName) (NonEmptyArray.toArray ps)
          then true
          else go b
        UncurriedAbs ps b ->
          if Array.any (\(Tuple mbId lvl) -> localIdentOfPure mbId lvl == targetName) ps
          then true
          else go b
        UncurriedEffectAbs ps b ->
          if Array.any (\(Tuple mbId lvl) -> localIdentOfPure mbId lvl == targetName) ps
          then true
          else go b
        LetRec _ bs b ->
          if Array.any (\(Tuple (Ident n) _) -> sanitizeIdentPure n == targetName) (NonEmptyArray.toArray bs)
          then true
          else Array.all (\(Tuple _ v) -> go v) (NonEmptyArray.toArray bs) && go b
        _ -> Array.all go (Array.fromFoldable syn)

    -- Simplify nested `Let` chains in `val` bottom-up before analyzing `val`.
    simplifyNested depth e | depth <= 0 = e
    simplifyNested depth e = case stripCodegenWrappers e of
      NeutralExpr (Let mId l v b) ->
        let nm = localIdentOfPure mId l
            v' = simplifyNested (depth - 1) v
        in case inlineCtorBranchLet nm mId l v' b of
          Just fused -> fused
          Nothing -> NeutralExpr (Let mId l v' b)
      _ -> e

    -- Analyze `val` as a bounded decision tree of `Branch`/`Let` whose leaves
    -- are either `CtorSaturated` or at most 1 unknown expression.
    analyzeTree depth e
      | depth <= 0 = Just { known: Map.empty, unknown: 1, total: 1 }
      | otherwise = case stripCodegenWrappers e of
          NeutralExpr (CtorSaturated _ _ _ (Ident cn) _) ->
            Just { known: Map.singleton cn 1, unknown: 0, total: 1 }
          NeutralExpr (Branch pairs def) ->
            let addStats a b =
                  let tot = a.total + b.total
                      unk = a.unknown + b.unknown
                  in if tot > 10 || unk > 1 then Nothing
                     else Just { known: Map.unionWith (+) a.known b.known, unknown: unk, total: tot }
                goAll = Array.foldl (\mbAcc (Pair _ arm) -> do
                  acc <- mbAcc
                  st <- analyzeTree (depth - 1) arm
                  addStats acc st
                ) (Just { known: Map.empty, unknown: 0, total: 0 }) (NonEmptyArray.toArray pairs)
            in do
              acc <- goAll
              defSt <- case stripCodegenWrappers def of
                NeutralExpr (Fail _) -> Just { known: Map.empty, unknown: 0, total: 0 }
                _ -> analyzeTree (depth - 1) def
              addStats acc defSt
          NeutralExpr (Let mId l _ b) ->
            let lNm = localIdentOfPure mId l
            in if lNm /= targetName && exprMentionsVar lNm rawCont then Nothing
               else analyzeTree (depth - 1) b
          _ -> Just { known: Map.empty, unknown: 1, total: 1 }

    -- Substitute a known `CtorSaturated ctorName fields` into `arm`.
    substCtorArm ctorName fieldExprs arm =
      let
        -- Collect field use counts & whether every use of field `i` is a nested
        -- `GetCtorField _ _ _ nestedCtor _ j` access.
        analyzeFieldUses fieldIdx expectedNested = go
          where
          combine xs = Array.foldl (\mbA x -> do
            a <- mbA
            b <- go x
            pure { count: a.count + b.count, nestedOnly: a.nestedOnly && b.nestedOnly, nestedCounts: Map.unionWith (+) a.nestedCounts b.nestedCounts }
          ) (Just { count: 0, nestedOnly: true, nestedCounts: Map.empty }) xs
          go (NeutralExpr syn) = case syn of
            Typed _ inner -> go inner
            Syn.TypeApp inner _ -> go inner
            Accessor outerBase (GetCtorField _ _ _ (Ident nc) _ j)
              | NeutralExpr (Accessor innerBase (GetCtorField _ _ _ (Ident oc) _ i)) <- stripCodegenWrappers outerBase
              , localVarName innerBase == Just targetName
              , oc == ctorName && i == fieldIdx ->
                  let okNested = expectedNested == Just nc
                  in Just { count: 1, nestedOnly: okNested, nestedCounts: Map.singleton j 1 }
            Accessor base (GetCtorField _ _ _ (Ident oc) _ i)
              | localVarName base == Just targetName
              , oc == ctorName ->
                  if i == fieldIdx then Just { count: 1, nestedOnly: false, nestedCounts: Map.empty }
                  else Just { count: 0, nestedOnly: true, nestedCounts: Map.empty }
            Local mbId lvl ->
              if localIdentOfPure mbId lvl == targetName then Nothing
              else Just { count: 0, nestedOnly: true, nestedCounts: Map.empty }
            Let mbId lvl v b -> do
              rv <- go v
              if localIdentOfPure mbId lvl == targetName then pure rv
              else do
                rb <- go b
                pure { count: rv.count + rb.count, nestedOnly: rv.nestedOnly && rb.nestedOnly, nestedCounts: Map.unionWith (+) rv.nestedCounts rb.nestedCounts }
            EffectBind mbId lvl v b -> do
              rv <- go v
              if localIdentOfPure mbId lvl == targetName then pure rv
              else do
                rb <- go b
                pure { count: rv.count + rb.count, nestedOnly: rv.nestedOnly && rb.nestedOnly, nestedCounts: Map.unionWith (+) rv.nestedCounts rb.nestedCounts }
            Abs ps b ->
              if Array.any (\(Tuple mId l) -> localIdentOfPure mId l == targetName) (NonEmptyArray.toArray ps)
              then Just { count: 0, nestedOnly: true, nestedCounts: Map.empty }
              else go b
            UncurriedAbs ps b ->
              if Array.any (\(Tuple mId l) -> localIdentOfPure mId l == targetName) ps
              then Just { count: 0, nestedOnly: true, nestedCounts: Map.empty }
              else go b
            UncurriedEffectAbs ps b ->
              if Array.any (\(Tuple mId l) -> localIdentOfPure mId l == targetName) ps
              then Just { count: 0, nestedOnly: true, nestedCounts: Map.empty }
              else go b
            LetRec _ bs b ->
              if Array.any (\(Tuple (Ident n) _) -> sanitizeIdentPure n == targetName) (NonEmptyArray.toArray bs)
              then Just { count: 0, nestedOnly: true, nestedCounts: Map.empty }
              else do
                rbs <- combine (map (\(Tuple _ v) -> v) (NonEmptyArray.toArray bs))
                rb <- go b
                pure { count: rbs.count + rb.count, nestedOnly: rbs.nestedOnly && rb.nestedOnly, nestedCounts: Map.unionWith (+) rbs.nestedCounts rb.nestedCounts }
            _ -> combine (Array.fromFoldable syn)

        armFvs = freeVariables arm
        -- Build replacement map & strict bindings for fields (and 1-level nested ctors).
        buildFieldPlan = Array.foldl (\mbAcc (Tuple i fExpr) -> do
          acc <- mbAcc
          let nestedMb = case stripCodegenWrappers fExpr of
                NeutralExpr (CtorSaturated _ _ _ (Ident nCtor) nFields) -> Just { ctor: nCtor, fields: map (\(Tuple _ v) -> v) nFields }
                _ -> Nothing
          stats <- analyzeFieldUses i (map _.ctor nestedMb) arm
          case nestedMb of
            Just nested | stats.count > 0 && stats.nestedOnly ->
              Array.foldl (\mbInner (Tuple j gExpr) -> do
                inner <- mbInner
                let u = fromMaybe 0 (Map.lookup j stats.nestedCounts)
                if u == 0 then
                  if isSafePure gExpr then pure inner
                  else
                    let tmp = "__cb_drop_" <> show i <> "_" <> show j
                    in if Set.member tmp armFvs || Set.member tmp inner.fvs then Nothing
                       else pure (inner { lets = Array.snoc inner.lets { name: tmp, val: gExpr } })
                else if u == 1 || isTrivialPureArg gExpr then
                  pure (inner { nestedRepl = Map.insert (Tuple i j) gExpr inner.nestedRepl, fvs = Set.union inner.fvs (freeVariables gExpr) })
                else
                  let tmp = "__cb_n_" <> show i <> "_" <> show j
                      tmpVar = NeutralExpr (Local (Just (Ident tmp)) (Level (-980 - i * 8 - j)))
                  in if Set.member tmp armFvs || Set.member tmp inner.fvs then Nothing
                     else pure (inner { lets = Array.snoc inner.lets { name: tmp, val: gExpr }, nestedRepl = Map.insert (Tuple i j) tmpVar inner.nestedRepl, fvs = Set.insert tmp inner.fvs })
              ) (Just acc) (Array.mapWithIndex Tuple nested.fields)
            _ ->
              if stats.count == 0 then
                if isSafePure fExpr then pure acc
                else
                  let tmp = "__cb_drop_" <> show i
                  in if Set.member tmp armFvs || Set.member tmp acc.fvs then Nothing
                     else pure (acc { lets = Array.snoc acc.lets { name: tmp, val: fExpr } })
              else if stats.count == 1 || isTrivialPureArg fExpr then
                pure (acc { directRepl = Map.insert i fExpr acc.directRepl, fvs = Set.union acc.fvs (freeVariables fExpr) })
              else
                let tmp = "__cb_f_" <> show i
                    tmpVar = NeutralExpr (Local (Just (Ident tmp)) (Level (-970 - i)))
                in if Set.member tmp armFvs || Set.member tmp acc.fvs then Nothing
                   else pure (acc { lets = Array.snoc acc.lets { name: tmp, val: fExpr }, directRepl = Map.insert i tmpVar acc.directRepl, fvs = Set.insert tmp acc.fvs })
        ) (Just { lets: [], directRepl: Map.empty, nestedRepl: Map.empty, fvs: Set.empty }) (Array.mapWithIndex Tuple fieldExprs)

        -- Substitute fields in `arm`, checking capture-avoidance against `plan.fvs`,
        -- and beta-reducing `(\x -> x) arg -> arg`.
        applyPlan plan = goSubst
          where
          isIdentityAbs fn = case stripCodegenWrappers fn of
            NeutralExpr (Abs ps b)
              | [ Tuple pId pLvl ] <- NonEmptyArray.toArray ps
              , localVarName b == Just (localIdentOfPure pId pLvl) -> true
            _ -> false

          goSubst e@(NeutralExpr syn) = case syn of
            Accessor outerBase (GetCtorField _ _ _ _ _ j)
              | NeutralExpr (Accessor innerBase (GetCtorField _ _ _ (Ident oc) _ i)) <- stripCodegenWrappers outerBase
              , localVarName innerBase == Just targetName
              , oc == ctorName
              , Just repl <- Map.lookup (Tuple i j) plan.nestedRepl -> Just repl
            Accessor base (GetCtorField _ _ _ (Ident oc) _ i)
              | localVarName base == Just targetName
              , oc == ctorName
              , Just repl <- Map.lookup i plan.directRepl -> Just repl
            Local mbId lvl | localIdentOfPure mbId lvl == targetName -> Nothing
            App fn args -> do
              fn' <- goSubst fn
              args' <- traverse goSubst args
              case NonEmptyArray.toArray args' of
                [ singleArg ] | isIdentityAbs fn' -> Just singleArg
                _ -> Just (NeutralExpr (App fn' args'))
            UncurriedApp fn args -> do
              fn' <- goSubst fn
              args' <- traverse goSubst args
              Just (NeutralExpr (UncurriedApp fn' args'))
            UncurriedEffectApp fn args -> do
              fn' <- goSubst fn
              args' <- traverse goSubst args
              Just (NeutralExpr (UncurriedEffectApp fn' args'))
            Accessor base acc -> map (\b -> NeutralExpr (Accessor b acc)) (goSubst base)
            Update base ps -> do
              b' <- goSubst base
              ps' <- traverse (\(Prop k v) -> map (Prop k) (goSubst v)) ps
              Just (NeutralExpr (Update b' ps'))
            CtorSaturated q ct tn cn fs -> do
              fs' <- traverse (\(Tuple k v) -> map (Tuple k) (goSubst v)) fs
              Just (NeutralExpr (CtorSaturated q ct tn cn fs'))
            Lit (LitArray xs) -> map (NeutralExpr <<< Lit <<< LitArray) (traverse goSubst xs)
            Lit (LitRecord ps) -> map (NeutralExpr <<< Lit <<< LitRecord) (traverse (\(Prop k v) -> map (Prop k) (goSubst v)) ps)
            PrimOp (Op1 op a) -> map (\a' -> NeutralExpr (PrimOp (Op1 op a'))) (goSubst a)
            PrimOp (Op2 op a b) -> do
              a' <- goSubst a
              b' <- goSubst b
              Just (NeutralExpr (PrimOp (Op2 op a' b')))
            PrimEffect pe -> map (NeutralExpr <<< PrimEffect) (traverse goSubst pe)
            Branch pairs def -> do
              pairs' <- traverse (\(Pair c b) -> Pair <$> goSubst c <*> goSubst b) pairs
              def' <- goSubst def
              Just (NeutralExpr (Branch pairs' def'))
            Typed ty inner -> map (NeutralExpr <<< Typed ty) (goSubst inner)
            Syn.TypeApp inner tys -> map (\i' -> NeutralExpr (Syn.TypeApp i' tys)) (goSubst inner)
            EffectPure inner -> map (NeutralExpr <<< EffectPure) (goSubst inner)
            EffectDefer inner -> map (NeutralExpr <<< EffectDefer) (goSubst inner)
            Let mbId lvl v b -> do
              v' <- goSubst v
              let bNm = localIdentOfPure mbId lvl
              if bNm == targetName then Just (NeutralExpr (Let mbId lvl v' b))
              else do
                guard (not (Set.member bNm plan.fvs && exprMentionsVar targetName b))
                b' <- goSubst b
                Just (NeutralExpr (Let mbId lvl v' b'))
            EffectBind mbId lvl v b -> do
              v' <- goSubst v
              let bNm = localIdentOfPure mbId lvl
              if bNm == targetName then Just (NeutralExpr (EffectBind mbId lvl v' b))
              else do
                guard (not (Set.member bNm plan.fvs && exprMentionsVar targetName b))
                b' <- goSubst b
                Just (NeutralExpr (EffectBind mbId lvl v' b'))
            Abs ps b ->
              let names = map (\(Tuple mId l) -> localIdentOfPure mId l) (NonEmptyArray.toArray ps)
              in if Array.elem targetName names then Just e
                 else if Array.any (\n -> Set.member n plan.fvs) names && exprMentionsVar targetName b then Nothing
                 else map (NeutralExpr <<< Abs ps) (goSubst b)
            UncurriedAbs ps b ->
              let names = map (\(Tuple mId l) -> localIdentOfPure mId l) ps
              in if Array.elem targetName names then Just e
                 else if Array.any (\n -> Set.member n plan.fvs) names && exprMentionsVar targetName b then Nothing
                 else map (NeutralExpr <<< UncurriedAbs ps) (goSubst b)
            UncurriedEffectAbs ps b ->
              let names = map (\(Tuple mId l) -> localIdentOfPure mId l) ps
              in if Array.elem targetName names then Just e
                 else if Array.any (\n -> Set.member n plan.fvs) names && exprMentionsVar targetName b then Nothing
                 else map (NeutralExpr <<< UncurriedEffectAbs ps) (goSubst b)
            LetRec lvl bs b ->
              let names = map (\(Tuple (Ident n) _) -> sanitizeIdentPure n) (NonEmptyArray.toArray bs)
              in if Array.elem targetName names then Just e
                 else if Array.any (\n -> Set.member n plan.fvs) names && exprMentionsVar targetName e then Nothing
                 else do
                   bs' <- traverse (\(Tuple i v) -> map (Tuple i) (goSubst v)) bs
                   b' <- goSubst b
                   Just (NeutralExpr (LetRec lvl bs' b'))
            _ -> Just e
      in do
        plan <- buildFieldPlan
        rewritten <- applyPlan plan arm
        pure (Array.foldr (\l acc -> NeutralExpr (Let (Just (Ident l.name)) (Level (-990)) l.val acc)) rewritten plan.lets)

    rewriteTree dispatch depth e =
      if depth <= 0 then Just (NeutralExpr (Let targetMbId targetLvl e rawCont))
      else case stripCodegenWrappers e of
        NeutralExpr (CtorSaturated _ _ _ (Ident cn) fs) ->
          case Array.find (\a -> a.ctor == cn) dispatch.arms of
            Just armSpec ->
              if localVarName armSpec.arm == Just targetName then Just e
              else substCtorArm cn (map (\(Tuple _ v) -> v) fs) armSpec.arm
            Nothing ->
              let fExprs = map (\(Tuple _ v) -> v) fs
              in if Array.all isSafePure fExprs then Just dispatch.def
                 else Nothing
        NeutralExpr (Branch pairs def) -> do
          pairs' <- traverse (\(Pair c b) -> Pair c <$> rewriteTree dispatch (depth - 1) b) pairs
          def' <- case stripCodegenWrappers def of
            NeutralExpr (Fail _) -> Just def
            _ -> rewriteTree dispatch (depth - 1) def
          Just (NeutralExpr (Branch pairs' def'))
        NeutralExpr (Let mId l v b) -> do
          b' <- rewriteTree dispatch (depth - 1) b
          Just (NeutralExpr (Let mId l v b'))
        _ -> Just (NeutralExpr (Let targetMbId targetLvl e rawCont))
    runInline rawDispatch = do
      let val = simplifyNested 8 rawVal
      stats <- analyzeTree 12 val
      guard (not (Map.isEmpty stats.known))
      -- Prevent code blowup: compute true copy count of every arm and of `def`,
      -- accounting for both `unknown` leaves (which retain a full copy of `rawCont`)
      -- and multiple distinct constructors falling through to `def`.
      let armCtors = Set.fromFoldable (map _.ctor rawDispatch.arms)
          defKnownCopies = Array.foldl (\acc (Tuple cn cnt) ->
            if Set.member cn armCtors then acc else acc + cnt) 0 (Map.toUnfoldable stats.known :: Array (Tuple String Int))
          defCopies = defKnownCopies + stats.unknown
          capFor copies = if copies == 2 && stats.total <= 4 && stats.unknown == 0 then 140 else 28
          armsOk = Array.all (\a ->
            let copies = fromMaybe 0 (Map.lookup a.ctor stats.known) + stats.unknown
            in copies <= 1 || isJust (exprSizeCap (capFor copies) a.arm)) rawDispatch.arms
          defOk = defCopies <= 1 || isJust (exprSizeCap (capFor defCopies) rawDispatch.def)
          -- If an unknown leaf retains `rawCont`, cap `rawCont` itself so nested
          -- `Let` chains (e.g. Generic.Rep sums) cannot duplicate exponentially.
          unknownOk = stats.unknown == 0 || isJust (exprSizeCap 64 rawCont)
      guard (armsOk && defOk && unknownOk)
      let okArm a = localVarName a.arm == Just targetName || noEscapingUse a.ctor a.arm
          okDef = not (exprMentionsVar targetName rawDispatch.def)
      guard (Array.all okArm rawDispatch.arms && okDef)
      rewriteTree rawDispatch 12 val
