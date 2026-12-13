-- | Local constructor helper expansion and invariant Int-array parameter analysis.
module Purust.CodeGen.Expr.CtorHelperExpand
  ( expandLocalCtorHelpers
  , analyzeInvariantIntArrayParam
  ) where

import Prelude
import Control.Alternative (guard)
import PureScript.Backend.Optimizer.Syntax (BackendAccessor(..), BackendOperator(..), BackendSyntax(..), Level(..), Pair(..))
import PureScript.Backend.Optimizer.Syntax as Syn
import PureScript.Backend.Optimizer.Semantics (NeutralExpr(..))
import PureScript.Backend.Optimizer.CoreFn (ExprType(..), Ident(..), Literal(..), ModuleName(..), Qualified(..))
import Data.Array as Array
import Data.Array.NonEmpty as NonEmptyArray
import Data.Newtype (unwrap)
import Data.Tuple (Tuple(..))
import Data.Set as Set
import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (Maybe(..), isJust)
import Purust.CodeGen.Types (FusedOptCall(..))
import Purust.CodeGen.TypeRepr (boundNames, directCallName, exprChildren, freeVariables, localVarName, sanitizeIdent, stripCodegenWrappers, unwrapType)
import Purust.CodeGen.Loop.InvariantRecHoist (paramIsInvariantWithAliases)
import Purust.CodeGen.Ir.Analysis (matchFusedOptCall)
import Purust.CodeGen.Ir.Core (substLocalVar)
import Purust.CodeGen.Ir.Simplify (inlineVirtualRecordLet, inlineLocalCtorHelperLet)
import Purust.CodeGen.Array.Analysis (inlineEffectLet)
import Purust.CodeGen.Expr.RecordHelperInline (inlineLocalRecordHelperProp)

expandLocalCtorHelpers
  :: String
  -> Map String { params :: Array String, argTypes :: Array ExprType, body :: NeutralExpr }
  -> Map String { params :: Array String, argTypes :: Array ExprType, props :: Map String NeutralExpr }
  -> NeutralExpr
  -> NeutralExpr
expandLocalCtorHelpers currentMod helpers recHelpers root = go 12 root
  where
  identOf mbId lvl = case mbId of
    Just (Ident n) -> sanitizeIdent n
    Nothing -> "lvl_" <> show (unwrap lvl)
  isTrivialArg e = case stripCodegenWrappers e of
    NeutralExpr (Local _ _) -> true
    NeutralExpr (Lit (LitInt _)) -> true
    NeutralExpr (Lit (LitNumber _)) -> true
    NeutralExpr (Lit (LitBoolean _)) -> true
    NeutralExpr (Lit (LitChar _)) -> true
    NeutralExpr (Lit (LitString _)) -> true
    _ -> false
  isCheapPureExpr e = case stripCodegenWrappers e of
    NeutralExpr (Local _ _) -> true
    NeutralExpr (Var _) -> true
    NeutralExpr (Lit (LitInt _)) -> true
    NeutralExpr (Lit (LitNumber _)) -> true
    NeutralExpr (Lit (LitBoolean _)) -> true
    NeutralExpr (Lit (LitChar _)) -> true
    NeutralExpr (Lit (LitString _)) -> true
    NeutralExpr (Accessor b (GetCtorField _ _ _ _ _ _)) -> isJust (localVarName b)
    _ -> false
  hasAbsLeaf depth e = case stripCodegenWrappers e of
    NeutralExpr (Abs _ _) -> true
    NeutralExpr (Branch bs def) | depth > 0 ->
      Array.any (\(Pair _ b) -> hasAbsLeaf (depth - 1) b) (NonEmptyArray.toArray bs) || hasAbsLeaf (depth - 1) def
    NeutralExpr (Let _ _ _ b) | depth > 0 -> hasAbsLeaf (depth - 1) b
    _ -> false
  containsBranch depth e = case stripCodegenWrappers e of
    NeutralExpr (Branch _ _) -> true
    NeutralExpr (Let _ _ _ b) | depth > 0 -> containsBranch (depth - 1) b
    _ -> false
  inlineSingleAppliedBranchLet nm val cont =
    let valFvs = freeVariables val
        needsTrivial = containsBranch 6 val
        combineList :: forall a. (a -> Maybe { count :: Int, expr :: a }) -> Array a -> Maybe { count :: Int, expr :: Array a }
        combineList f xs = Array.foldl (\mbAcc x -> do
            acc <- mbAcc
            r <- f x
            guard (acc.count + r.count <= 1)
            pure { count: acc.count + r.count, expr: Array.snoc acc.expr r.expr }
          ) (Just { count: 0, expr: [] }) xs
        rw e@(NeutralExpr syn) =
          if not (Set.member nm (freeVariables e)) then Just { count: 0, expr: e }
          else case syn of
            Typed ty inner -> map (\r -> r { expr = NeutralExpr (Typed ty r.expr) }) (rw inner)
            Syn.TypeApp inner t -> map (\r -> r { expr = NeutralExpr (Syn.TypeApp r.expr t) }) (rw inner)
            App head args
              | localVarName head == Just nm
              , argsArr <- NonEmptyArray.toArray args
              , not needsTrivial || Array.all isTrivialArg argsArr
              , not (Array.any (\a -> Set.member nm (freeVariables a)) argsArr) ->
                  Just { count: 1, expr: NeutralExpr (App val args) }
            App head args -> do
              rh <- rw head
              ra <- combineList rw (NonEmptyArray.toArray args)
              guard (rh.count + ra.count <= 1)
              ne <- NonEmptyArray.fromArray ra.expr
              pure { count: rh.count + ra.count, expr: NeutralExpr (App rh.expr ne) }
            UncurriedApp head args -> do
              rh <- rw head
              ra <- combineList rw args
              guard (rh.count + ra.count <= 1)
              pure { count: rh.count + ra.count, expr: NeutralExpr (UncurriedApp rh.expr ra.expr) }
            Accessor b acc -> map (\r -> r { expr = NeutralExpr (Accessor r.expr acc) }) (rw b)
            CtorSaturated q ct tn cn fs -> do
              rf <- combineList (\(Tuple k v) -> map (\r -> { count: r.count, expr: Tuple k r.expr }) (rw v)) fs
              pure { count: rf.count, expr: NeutralExpr (CtorSaturated q ct tn cn rf.expr) }
            PrimOp (Op1 op1 a) -> map (\r -> r { expr = NeutralExpr (PrimOp (Op1 op1 r.expr)) }) (rw a)
            PrimOp (Op2 op2 a b) -> do
              ra <- rw a
              rb <- rw b
              guard (ra.count + rb.count <= 1)
              pure { count: ra.count + rb.count, expr: NeutralExpr (PrimOp (Op2 op2 ra.expr rb.expr)) }
            Let lId lLvl lVal lBody -> do
              let lNm = identOf lId lLvl
              rv <- rw lVal
              if lNm == nm then pure { count: rv.count, expr: NeutralExpr (Let lId lLvl rv.expr lBody) }
              else if Set.member lNm valFvs && Set.member nm (freeVariables lBody) then Nothing
              else do
                rb <- rw lBody
                guard (rv.count + rb.count <= 1)
                pure { count: rv.count + rb.count, expr: NeutralExpr (Let lId lLvl rv.expr rb.expr) }
            Branch bs def -> do
              rp <- combineList (\(Pair c b) -> do
                rc <- rw c
                rb <- rw b
                guard (rc.count + rb.count <= 1)
                pure { count: rc.count + rb.count, expr: Pair rc.expr rb.expr }
              ) (NonEmptyArray.toArray bs)
              rd <- rw def
              guard (rp.count + rd.count <= 1)
              ne <- NonEmptyArray.fromArray rp.expr
              pure { count: rp.count + rd.count, expr: NeutralExpr (Branch ne rd.expr) }
            _ -> Nothing
    in if nm == "_" || not (hasAbsLeaf 6 val) || Set.member nm valFvs then Nothing
       else case rw cont of
         Just { count: 1, expr: rewritten } -> Just rewritten
         _ -> Nothing
  flattenApp e = case stripCodegenWrappers e of
    NeutralExpr (App fn args) ->
      let inner = flattenApp fn
      in { fn: inner.fn, args: inner.args <> NonEmptyArray.toArray args }
    _ -> { fn: e, args: [] }
  isTupleFieldAccess target idx e = case stripCodegenWrappers e of
    NeutralExpr (Accessor base (GetCtorField (Qualified mbMod _) _ _ (Ident cn) _ fIdx))
      | fIdx == idx
      , sanitizeIdent cn == "Tuple"
      , localVarName base == Just target ->
          case mbMod of
            Just (ModuleName "Data.Tuple") -> true
            Nothing -> currentMod == "Data_Tuple"
            _ -> false
    _ -> false
  inlineSingleTuplePartialLet nm val cont =
    let peelLets acc cur = case stripCodegenWrappers cur of
          NeutralExpr (Let lId lLvl lVal lBody) -> peelLets (Array.snoc acc { mbId: lId, lvl: lLvl, val: lVal }) lBody
          NeutralExpr (CtorSaturated (Qualified mbMod _) _ _ (Ident cn) [ Tuple _ e0, Tuple _ e1 ])
            | sanitizeIdent cn == "Tuple"
            , (case mbMod of
                 Just (ModuleName "Data.Tuple") -> true
                 Nothing -> currentMod == "Data_Tuple"
                 _ -> false) ->
                Just { lets: acc, e0, e1 }
          _ -> Nothing
    in if nm == "_" then Nothing
       else case peelLets [] val of
         Nothing -> Nothing
         Just { lets, e0, e1 } ->
           let flat0 = flattenApp e0
               e0Valid = not (Array.null flat0.args)
                 && isJust (directCallName currentMod flat0.fn)
                 && Array.all isCheapPureExpr flat0.args
               e1Valid = isCheapPureExpr e1
           in if not (e0Valid && e1Valid) then Nothing
              else
                let avoid = Set.insert nm (Set.union (freeVariables cont) (boundNames cont))
                    -- Rename any lifted inner Let binder colliding with `nm` or `cont` variables.
                    renamed = Array.foldl (\st l ->
                      let origNm = identOf l.mbId l.lvl
                          newVal = Array.foldl (\e (Tuple o n) -> substLocalVar o n e) l.val st.substs
                      in if Set.member origNm st.avoid then
                           let freshNm = "__stf_" <> origNm <> "_" <> show st.idx
                               freshId = Just (Ident freshNm)
                               freshLvl = Level (-980 - st.idx)
                               freshExpr = NeutralExpr (Local freshId freshLvl)
                           in { idx: st.idx + 1
                              , avoid: Set.insert freshNm st.avoid
                              , lets: Array.snoc st.lets { mbId: freshId, lvl: freshLvl, val: newVal }
                              , substs: Array.snoc st.substs (Tuple origNm freshExpr)
                              }
                         else
                           { idx: st.idx + 1
                           , avoid: Set.insert origNm st.avoid
                           , lets: Array.snoc st.lets { mbId: l.mbId, lvl: l.lvl, val: newVal }
                           , substs: st.substs
                           }
                    ) { idx: 0, avoid, lets: [], substs: [] } lets
                    applySubsts e = Array.foldl (\cur (Tuple o n) -> substLocalVar o n cur) e renamed.substs
                    pFn' = applySubsts flat0.fn
                    pArgs' = map applySubsts flat0.args
                    e1' = applySubsts e1
                    replFvs = Set.union (freeVariables pFn') (Set.union (Array.foldl (\s a -> Set.union s (freeVariables a)) Set.empty pArgs') (freeVariables e1'))
                    combineList :: forall a. (a -> Maybe { calls :: Int, expr :: a }) -> Array a -> Maybe { calls :: Int, expr :: Array a }
                    combineList f xs = Array.foldl (\mbAcc x -> do
                        acc <- mbAcc
                        r <- f x
                        guard (acc.calls + r.calls <= 1)
                        pure { calls: acc.calls + r.calls, expr: Array.snoc acc.expr r.expr }
                      ) (Just { calls: 0, expr: [] }) xs
                    rw e@(NeutralExpr syn) =
                      if not (Set.member nm (freeVariables e)) then Just { calls: 0, expr: e }
                      else if isTupleFieldAccess nm 1 e then Just { calls: 0, expr: e1' }
                      else case syn of
                        Typed ty inner -> map (\r -> r { expr = NeutralExpr (Typed ty r.expr) }) (rw inner)
                        Syn.TypeApp inner t -> map (\r -> r { expr = NeutralExpr (Syn.TypeApp r.expr t) }) (rw inner)
                        App head args
                          | isTupleFieldAccess nm 0 head -> do
                              ra <- combineList rw (NonEmptyArray.toArray args)
                              guard (ra.calls == 0)
                              allNe <- NonEmptyArray.fromArray (pArgs' <> ra.expr)
                              pure { calls: 1, expr: NeutralExpr (App pFn' allNe) }
                        App head args -> do
                          rh <- rw head
                          ra <- combineList rw (NonEmptyArray.toArray args)
                          guard (rh.calls + ra.calls <= 1)
                          ne <- NonEmptyArray.fromArray ra.expr
                          pure { calls: rh.calls + ra.calls, expr: NeutralExpr (App rh.expr ne) }
                        UncurriedApp head args -> do
                          rh <- rw head
                          ra <- combineList rw args
                          guard (rh.calls + ra.calls <= 1)
                          pure { calls: rh.calls + ra.calls, expr: NeutralExpr (UncurriedApp rh.expr ra.expr) }
                        Accessor b acc -> map (\r -> r { expr = NeutralExpr (Accessor r.expr acc) }) (rw b)
                        CtorSaturated q ct tn cn fs -> do
                          rf <- combineList (\(Tuple k v) -> map (\r -> { calls: r.calls, expr: Tuple k r.expr }) (rw v)) fs
                          pure { calls: rf.calls, expr: NeutralExpr (CtorSaturated q ct tn cn rf.expr) }
                        PrimOp (Op1 op1 a) -> map (\r -> r { expr = NeutralExpr (PrimOp (Op1 op1 r.expr)) }) (rw a)
                        PrimOp (Op2 op2 a b) -> do
                          ra <- rw a
                          rb <- rw b
                          guard (ra.calls + rb.calls <= 1)
                          pure { calls: ra.calls + rb.calls, expr: NeutralExpr (PrimOp (Op2 op2 ra.expr rb.expr)) }
                        Let lId lLvl lVal lBody -> do
                          let lNm = identOf lId lLvl
                          rv <- rw lVal
                          if lNm == nm then pure { calls: rv.calls, expr: NeutralExpr (Let lId lLvl rv.expr lBody) }
                          else if Set.member lNm replFvs && Set.member nm (freeVariables lBody) then Nothing
                          else do
                            rb <- rw lBody
                            guard (rv.calls + rb.calls <= 1)
                            pure { calls: rv.calls + rb.calls, expr: NeutralExpr (Let lId lLvl rv.expr rb.expr) }
                        Branch bs def -> do
                          rp <- combineList (\(Pair c b) -> do
                            rc <- rw c
                            rb <- rw b
                            guard (rc.calls + rb.calls <= 1)
                            pure { calls: rc.calls + rb.calls, expr: Pair rc.expr rb.expr }
                          ) (NonEmptyArray.toArray bs)
                          rd <- rw def
                          guard (rp.calls + rd.calls <= 1)
                          ne <- NonEmptyArray.fromArray rp.expr
                          pure { calls: rp.calls + rd.calls, expr: NeutralExpr (Branch ne rd.expr) }
                        _ -> Nothing
                in if Set.member nm replFvs then Nothing
                   else case rw cont of
                     Just { calls: 1, expr: rwCont } ->
                       Just (Array.foldr (\l acc -> NeutralExpr (Let l.mbId l.lvl l.val acc)) rwCont renamed.lets)
                     _ -> Nothing
  go fuel e@(NeutralExpr syn) =
    if fuel <= 0 then e
    else case syn of
      Typed ty inner | unwrapType ty == Any && not (Map.isEmpty recHelpers) ->
        case stripCodegenWrappers inner of
          NeutralExpr (Accessor base (GetProp k)) ->
            case inlineLocalRecordHelperProp currentMod recHelpers base k of
              Just inlined -> go (fuel - 1) inlined
              Nothing -> NeutralExpr (Typed ty (go fuel inner))
          _ -> NeutralExpr (Typed ty (go fuel inner))
      Accessor base (GetProp k) | not (Map.isEmpty recHelpers) ->
        case inlineLocalRecordHelperProp currentMod recHelpers base k of
          Just inlined -> go (fuel - 1) inlined
          Nothing -> NeutralExpr (Accessor (go fuel base) (GetProp k))
      Let mbId lvl val cont ->
        let nm = identOf mbId lvl
            peelAnyTyped x = case x of
              NeutralExpr (Typed ty inner) | unwrapType ty == Any -> peelAnyTyped inner
              NeutralExpr (Syn.TypeApp inner _) -> peelAnyTyped inner
              _ -> x
            trivialAliasSrc = case peelAnyTyped val of
              NeutralExpr (Local sId sLvl) -> Just (Tuple sId sLvl)
              _ -> Nothing
        in case inlineVirtualRecordLet currentMod nm val cont of
          Just fused -> go (fuel - 1) fused
          Nothing -> case inlineEffectLet currentMod nm val cont of
            Just effInlined -> go (fuel - 1) effInlined
            Nothing -> case if Map.isEmpty helpers then Nothing else inlineLocalCtorHelperLet currentMod helpers nm mbId lvl val cont of
              Just inlined -> go (fuel - 1) inlined
              Nothing -> case inlineSingleAppliedBranchLet nm val cont of
                Just pushedLet -> go (fuel - 1) pushedLet
                Nothing -> case inlineSingleTuplePartialLet nm val cont of
                  Just fusedTup -> go (fuel - 1) fusedTup
                  Nothing -> case trivialAliasSrc of
                    Just (Tuple sId sLvl)
                      | srcNm <- identOf sId sLvl
                      , nm /= "_" && srcNm /= nm && not (Set.member srcNm (boundNames cont)) ->
                          go (fuel - 1) (substLocalVar nm (NeutralExpr (Local sId sLvl)) cont)
                    _ -> NeutralExpr (Let mbId lvl (go fuel val) (go fuel cont))
      App fn args ->
        let argsArr = NonEmptyArray.toArray args
            allTrivial = Array.all isTrivialArg argsArr
            argsFvs = Array.foldl (\s a -> Set.union s (freeVariables a)) Set.empty argsArr
        in case stripCodegenWrappers fn of
          NeutralExpr (Abs ps body)
            | NonEmptyArray.length ps == Array.length argsArr ->
                let psArr = NonEmptyArray.toArray ps
                    -- Safe sequential Let beta-reduction when no parameter captures a later argument's free variable.
                    safeOrder = Array.all (\(Tuple idx (Tuple mbId lvl)) ->
                      let nm = identOf mbId lvl
                      in nm == "_" || Array.all (\laterA -> not (Set.member nm (freeVariables laterA))) (Array.drop (idx + 1) argsArr)
                    ) (Array.mapWithIndex Tuple psArr)
                in if safeOrder then
                     let reduced = Array.foldr (\(Tuple (Tuple mbId lvl) arg) acc ->
                           NeutralExpr (Let mbId lvl arg acc)
                         ) body (Array.zip psArr argsArr)
                     in go (fuel - 1) reduced
                   else NeutralExpr (App (go fuel fn) (map (go fuel) args))
          NeutralExpr (Branch bs def) | allTrivial ->
            let applyArm b = case stripCodegenWrappers b of
                  NeutralExpr (Fail _) -> b
                  _ -> NeutralExpr (App b args)
                pushed = NeutralExpr (Branch (map (\(Pair c b) -> Pair c (applyArm b)) bs) (applyArm def))
            in go (fuel - 1) pushed
          NeutralExpr (Let mbId lvl v b) | allTrivial && not (Set.member (identOf mbId lvl) argsFvs) ->
            go (fuel - 1) (NeutralExpr (Let mbId lvl v (NeutralExpr (App b args))))
          _ -> NeutralExpr (App (go fuel fn) (map (go fuel) args))
      Typed ty inner -> NeutralExpr (Typed ty (go fuel inner))
      Syn.TypeApp inner t -> NeutralExpr (Syn.TypeApp (go fuel inner) t)
      Abs ps body -> NeutralExpr (Abs ps (go fuel body))
      UncurriedAbs ps body -> NeutralExpr (UncurriedAbs ps (go fuel body))
      EffectDefer inner -> NeutralExpr (EffectDefer (go fuel inner))
      EffectBind mbId lvl val cont -> NeutralExpr (EffectBind mbId lvl (go fuel val) (go fuel cont))
      Branch bs def -> NeutralExpr (Branch (map (\(Pair c b) -> Pair c (go fuel b)) bs) (go fuel def))
      _ -> e

-- | Detect a loop-invariant `Array` parameter of a top-level TCO loop whose
-- | only uses inside the loop are `OptArrayIndex` (`Data.Array.index`), so
-- | `int_array_slice_now()` can be hoisted once outside the loop.
analyzeInvariantIntArrayParam
  :: String
  -> String
  -> Array (Tuple String ExprType)
  -> NeutralExpr
  -> Maybe { param :: String, sliceVar :: String }
analyzeInvariantIntArrayParam currentMod fnName paramPairs body =
  let
    identOf mbId lvl = case mbId of
      Just (Ident n) -> sanitizeIdent n
      Nothing -> "lvl_" <> show (unwrap lvl)
    tryParam (Tuple pIdx (Tuple pNm pTy)) =
      let p = sanitizeIdent pNm
          isArrLike = case unwrapType pTy of
            Any -> true
            Array Int -> true
            _ -> false
      in if p == "_" || not isArrLike || Set.member p (boundNames body) || not (paramIsInvariantWithAliases currentMod fnName pIdx p body) then Nothing
         else
           let checkOnlyOptIdx e@(NeutralExpr syn) = case matchFusedOptCall currentMod e of
                 Just (OptArrayIndex arrE idxE) | localVarName arrE == Just p ->
                   if not (Set.member p (freeVariables idxE)) then Just true else Nothing
                 _ -> case syn of
                   Typed _ inner -> checkOnlyOptIdx inner
                   Syn.TypeApp inner _ -> checkOnlyOptIdx inner
                   Local mbId lvl -> if identOf mbId lvl == p then Nothing else Just false
                   App fn args | directCallName currentMod fn == Just fnName ->
                     let argsArr = NonEmptyArray.toArray args
                     in Array.foldl (\mbAcc (Tuple i a) -> do
                          acc <- mbAcc
                          if i == pIdx && localVarName a == Just p then pure acc
                          else do
                            r <- checkOnlyOptIdx a
                            pure (acc || r)
                        ) (Just false) (Array.mapWithIndex Tuple argsArr)
                   _ ->
                     Array.foldl (\mbAcc ch -> do
                       acc <- mbAcc
                       r <- checkOnlyOptIdx ch
                       pure (acc || r)
                     ) (Just false) (exprChildren e)
               sliceVar = "__purust_inv_ia_" <> p
           in case checkOnlyOptIdx body of
             Just true | not (Set.member sliceVar (boundNames body)) -> Just { param: p, sliceVar }
             _ -> Nothing
  in Array.findMap tryParam (Array.mapWithIndex Tuple paramPairs)
