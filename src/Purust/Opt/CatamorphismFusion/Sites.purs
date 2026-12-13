-- | Call-site consumer body verifier and rewriter for catamorphism fusion.
module Purust.Opt.CatamorphismFusion.Sites
  ( SiteResult
  , rewriteExprWithPlans
  ) where

import Prelude
import Control.Alternative (guard)
import Data.Array as Array
import Data.Array.NonEmpty as NEA
import Data.Foldable (all, foldMap, foldl)
import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe, isJust)
import Data.Set (Set)
import Data.Set as Set
import Data.Traversable (traverse)
import Data.Tuple (Tuple(..), fst, snd)
import PureScript.Backend.Optimizer.CoreFn (ExprType(..), Ident(..), ModuleName(..), Qualified(..))
import PureScript.Backend.Optimizer.Semantics (NeutralExpr(..))
import PureScript.Backend.Optimizer.Syntax (BackendAccessor(..), BackendOperator(..), BackendOperator1(..), BackendSyntax(Typed, Branch, EffectBind, UncurriedAbs, Abs, LetRec, Let, Local, Accessor, PrimOp, UncurriedApp, App, Var, CtorSaturated, Fail), Level(..), Pair(..))
import PureScript.Backend.Optimizer.Syntax as Syn
import Purust.Opt.CatamorphismFusion.Analysis (Consumer, FusionPlan, Ref, annotation, application, compatible, deleteLevel, globalIdent, isShapeTarget, isTrivialPureArg, isWrapperCtor, maximumLevel, mentionsShape, normalizeShapeTy, projectWrapperField, substShape, typed)

type SiteResult =
  { expr :: NeutralExpr
  , used :: Set Ident
  }

rewriteExprWithPlans :: ModuleName -> Array FusionPlan -> NeutralExpr -> SiteResult
rewriteExprWithPlans modName plans = go
  where
  go expr@(NeutralExpr syntax) =
    case tryFuseDirect modName plans expr of
      Just directRes -> directRes
      Nothing -> case tryFuseLetWrapper modName plans expr of
        Just letRes ->
          let sub = go letRes.expr
          in { expr: sub.expr, used: Set.union letRes.used sub.used }
        Nothing ->
          let children = map go syntax
          in { expr: NeutralExpr (map _.expr children), used: foldMap _.used children }

-- | Pattern A: `eval (prod args...)` or `eval (proj_k (... (proj_1 (prod args...))))`
-- | where each `proj_i` is a standard wrapper projection (e.g. `Tuple.0` from `evalState`).
tryFuseDirect :: ModuleName -> Array FusionPlan -> NeutralExpr -> Maybe SiteResult
tryFuseDirect modName plans expr = do
  let call = application expr
  consumerName <- globalIdent modName call.head
  arg <- case call.args of
    [ a ] -> Just a
    _ -> Nothing
  let peeled = peelWrapperProjs arg
  let prodCall = application peeled.inner
  prodName <- globalIdent modName prodCall.head
  plan <- Array.find (\p -> p.consumer.name == consumerName && Map.member prodName p.entries) plans
  prod <- Map.lookup prodName plan.entries
  let shape = plan.consumer.shape
  projTy <- Array.foldM
    (\curTy step -> projectWrapperField step.ctor step.idx (normalizeShapeTy shape curTy))
    prod.info.retType
    peeled.projs
  guard (isShapeTarget shape projTy)
  guard (Array.length prodCall.args == Array.length prod.info.argTypes)
  guard (compatible Int expr)
  let
    paired = Array.mapWithIndex Tuple prodCall.args
  guard (all (\(Tuple i a) -> fromMaybe true (Array.index prod.info.keptParams i) || isTrivialPureArg a) paired)
  let
    keptArgs = Array.mapMaybe (\(Tuple i a) -> if fromMaybe true (Array.index prod.info.keptParams i) then Just a else Nothing) paired
    rewrittenArgs = map (rewriteExprWithPlans modName plans) keptArgs
    argExprs = map _.expr rewrittenArgs
    argUsed = foldMap _.used rewrittenArgs
    workerRetTy = substShape shape Int prod.info.retType
  workerCallExpr <- buildWorkerApp modName prod.info.worker prod.info.workerType workerRetTy argExprs
  let
    finalExpr = foldl
      (\acc step ->
        let wrapped = NeutralExpr (Accessor acc step.acc)
        in case step.outerTy of
          Just t -> typed (substShape shape Int t) wrapped
          Nothing -> wrapped)
      workerCallExpr
      peeled.projs
  pure { expr: typed Int finalExpr, used: Set.insert prod.info.worker argUsed }
  where
  peelWrapperProjs = go []
    where
    go acc e = case e of
      NeutralExpr (Typed outerTy (NeutralExpr (Accessor src a@(GetCtorField ctor _ _ _ _ idx))))
        | isWrapperCtor ctor -> go (Array.cons { ctor, idx, acc: a, outerTy: Just outerTy } acc) src
      NeutralExpr (Accessor src a@(GetCtorField ctor _ _ _ _ idx))
        | isWrapperCtor ctor -> go (Array.cons { ctor, idx, acc: a, outerTy: Nothing } acc) src
      NeutralExpr (Typed _ inner) -> go acc inner
      NeutralExpr (Syn.TypeApp inner _) -> go acc inner
      _ -> { inner: e, projs: acc }

-- | Pattern B: `let v = prod args... in body` where `prod` returns `T` or wrapper `W[T]`
-- | and every `T`-typed projection of `v` in `body` flows solely into `eval`.
tryFuseLetWrapper :: ModuleName -> Array FusionPlan -> NeutralExpr -> Maybe SiteResult
tryFuseLetWrapper modName plans expr = case expr of
  NeutralExpr (Typed outerTy (NeutralExpr (Let mb lvl rhs body))) -> do
    res <- fuseLetOrNested modName plans mb lvl rhs body
    pure { expr: typed outerTy res.expr, used: res.used }
  NeutralExpr (Let mb lvl rhs body) ->
    fuseLetOrNested modName plans mb lvl rhs body
  _ -> Nothing

-- | Also float `let y = (let x = rhs1 in body1) in body2` into
-- | `let x' = rhs1 in let y = body1[x->x'] in body2` (capture-avoiding via
-- | fresh level) so producers wrapped by an inlined helper like `runParser`
-- | expose their consumer in `body2`.
fuseLetOrNested :: ModuleName -> Array FusionPlan -> Maybe Ident -> Level -> NeutralExpr -> NeutralExpr -> Maybe SiteResult
fuseLetOrNested modName plans mb lvl rhs body =
  case fuseLet modName plans mb lvl rhs body of
    Just res -> Just res
    Nothing -> case peelNestedLet rhs of
      Just { innerMb, innerLvl, innerRhs, wrapInnerBody } ->
        let
          freshLvl = Level (max (maximumLevel rhs) (maximumLevel body) + 1)
          renamedInnerBody = renameLevel innerLvl freshLvl (wrapInnerBody)
          floatedBody = NeutralExpr (Let mb lvl renamedInnerBody body)
        in fuseLet modName plans innerMb freshLvl innerRhs floatedBody
      Nothing -> Nothing

peelNestedLet :: NeutralExpr -> Maybe { innerMb :: Maybe Ident, innerLvl :: Level, innerRhs :: NeutralExpr, wrapInnerBody :: NeutralExpr }
peelNestedLet (NeutralExpr syntax) = case syntax of
  Typed ty inner -> do
    r <- peelNestedLet inner
    pure (r { wrapInnerBody = typed ty r.wrapInnerBody })
  Syn.TypeApp inner ty -> do
    r <- peelNestedLet inner
    pure (r { wrapInnerBody = NeutralExpr (Syn.TypeApp r.wrapInnerBody ty) })
  Let mb lvl rhs body ->
    Just { innerMb: mb, innerLvl: lvl, innerRhs: rhs, wrapInnerBody: body }
  _ -> Nothing

renameLevel :: Level -> Level -> NeutralExpr -> NeutralExpr
renameLevel oldLvl newLvl = go
  where
  go e@(NeutralExpr syntax) = case syntax of
    Local mb l | l == oldLvl -> NeutralExpr (Local mb newLvl)
    Abs params body ->
      if Array.any (\p -> snd p == oldLvl) (NEA.toArray params) then e
      else NeutralExpr (Abs params (go body))
    UncurriedAbs params body ->
      if Array.any (\p -> snd p == oldLvl) params then e
      else NeutralExpr (UncurriedAbs params (go body))
    Let mb l r b ->
      let r' = go r
      in if l == oldLvl then NeutralExpr (Let mb l r' b)
         else NeutralExpr (Let mb l r' (go b))
    EffectBind mb l r b ->
      let r' = go r
      in if l == oldLvl then NeutralExpr (EffectBind mb l r' b)
         else NeutralExpr (EffectBind mb l r' (go b))
    LetRec l binds b ->
      if l == oldLvl then e
      else NeutralExpr (LetRec l (map (\(Tuple n r) -> Tuple n (go r)) binds) (go b))
    _ -> NeutralExpr (map go syntax)

fuseLet :: ModuleName -> Array FusionPlan -> Maybe Ident -> Level -> NeutralExpr -> NeutralExpr -> Maybe SiteResult
fuseLet modName plans mb lvl rhs body = do
  let prodCall = application rhs
  prodName <- globalIdent modName prodCall.head
  Array.findMap
    (\plan -> do
      prod <- Map.lookup prodName plan.entries
      guard (Array.length prodCall.args == Array.length prod.info.argTypes)
      let paired = Array.mapWithIndex Tuple prodCall.args
      guard (all (\(Tuple i a) -> fromMaybe true (Array.index prod.info.keptParams i) || isTrivialPureArg a) paired)
      let shape = plan.consumer.shape
      let newRetTy = substShape shape Int prod.info.retType
      let initTracked = Map.singleton (Tuple mb lvl) prod.info.retType
      res <- rewriteConsumerBody modName plan.consumer initTracked body
      guard (res.evalCount >= 1)
      let
        keptArgs = Array.mapMaybe (\(Tuple i a) -> if fromMaybe true (Array.index prod.info.keptParams i) then Just a else Nothing) paired
        rewrittenArgs = map (rewriteExprWithPlans modName plans) keptArgs
        argExprs = map _.expr rewrittenArgs
        argUsed = foldMap _.used rewrittenArgs
      workerCallExpr <- buildWorkerApp modName prod.info.worker prod.info.workerType newRetTy argExprs
      pure
        { expr: NeutralExpr (Let mb lvl workerCallExpr res.expr)
        , used: Set.insert prod.info.worker argUsed
        })
    plans

buildWorkerApp :: ModuleName -> Ident -> ExprType -> ExprType -> Array NeutralExpr -> Maybe NeutralExpr
buildWorkerApp modName worker fnTy retTy args = do
  ne <- NEA.fromArray args
  let fn = typed fnTy (NeutralExpr (Var (Qualified (Just modName) worker)))
  pure (typed retTy (NeutralExpr (App fn ne)))

type BodyRes =
  { expr :: NeutralExpr
  , evalCount :: Int
  }

rewriteConsumerBody :: ModuleName -> Consumer -> Map Ref ExprType -> NeutralExpr -> Maybe BodyRes
rewriteConsumerBody modName consumer = go
  where
  shape = consumer.shape

  matchTrackedPath :: Map Ref ExprType -> NeutralExpr -> Maybe { origTy :: ExprType, rewritten :: NeutralExpr }
  matchTrackedPath tracked (NeutralExpr syntax) = case syntax of
    Typed ty inner -> do
      r <- matchTrackedPath tracked inner
      pure { origTy: r.origTy, rewritten: typed (substShape shape Int ty) r.rewritten }
    Syn.TypeApp inner ty -> do
      r <- matchTrackedPath tracked inner
      pure { origTy: r.origTy, rewritten: NeutralExpr (Syn.TypeApp r.rewritten (substShape shape Int ty)) }
    Local mb lvl -> do
      ty <- Map.lookup (Tuple mb lvl) tracked
      pure { origTy: ty, rewritten: NeutralExpr (Local mb lvl) }
    Accessor src acc@(GetCtorField ctor _ _ _ _ idx) | isWrapperCtor ctor -> do
      r <- matchTrackedPath tracked src
      fieldTy <- projectWrapperField ctor idx (normalizeShapeTy shape r.origTy)
      pure { origTy: fieldTy, rewritten: NeutralExpr (Accessor r.rewritten acc) }
    _ -> Nothing

  -- Match a tracked path OR a pure wrapper-rebuilding expression (`Right (Tuple.1 x)`,
  -- `Branch` returning wrapper ctors) so `let r = case raw of Right (Tuple _ a) -> Right a; ...`
  -- propagates `r`'s tracked carrier type into the outer consumer body.
  matchTrackedCarrier :: Map Ref ExprType -> Maybe ExprType -> NeutralExpr -> Maybe { origTy :: ExprType, rewritten :: NeutralExpr }
  matchTrackedCarrier tracked mbOuterTy e = case matchTrackedPath tracked e of
    Just r -> Just r
    Nothing -> case e of
      NeutralExpr (Typed ty inner) -> do
        r <- matchTrackedCarrier tracked (Just ty) inner
        let origTy = if mentionsShape shape ty then ty else r.origTy
        pure { origTy, rewritten: typed (substShape shape Int ty) r.rewritten }
      NeutralExpr (Syn.TypeApp inner ty) -> do
        r <- matchTrackedCarrier tracked mbOuterTy inner
        pure { origTy: r.origTy, rewritten: NeutralExpr (Syn.TypeApp r.rewritten (substShape shape Int ty)) }
      NeutralExpr (CtorSaturated ctor kind typeName ctorName fields) | isWrapperCtor ctor -> do
        rewrittenFields <- traverse
          (\(Tuple lbl fExpr) -> case matchTrackedCarrier tracked Nothing fExpr of
            Just rf -> Just { lbl, expr: rf.rewritten, ty: Just rf.origTy }
            Nothing -> do
              rPure <- go tracked fExpr
              guard (rPure.evalCount == 0)
              Just { lbl, expr: rPure.expr, ty: annotation fExpr })
          fields
        let ctorExpr = NeutralExpr (CtorSaturated ctor kind typeName ctorName (map (\f -> Tuple f.lbl f.expr) rewrittenFields))
        let inferredTy = case mbOuterTy of
              Just t | mentionsShape shape t -> Just t
              _ -> inferWrapperCtorTy ctor (map _.ty rewrittenFields)
        origTy <- inferredTy
        pure { origTy, rewritten: ctorExpr }
      NeutralExpr (Branch pairs fallback) -> do
        rPairs <- traverse
          (\(Pair cond arm) -> do
            rc <- go tracked cond
            guard (rc.evalCount == 0)
            ra <- matchTrackedCarrier tracked mbOuterTy arm
            Just { pair: Pair rc.expr ra.rewritten, ty: ra.origTy })
          pairs
        rFall <- case fallback of
          NeutralExpr (Fail msg) -> Just { rewritten: NeutralExpr (Fail msg), ty: Nothing }
          NeutralExpr (Typed ty (NeutralExpr (Fail msg))) ->
            Just { rewritten: typed (substShape shape Int ty) (NeutralExpr (Fail msg)), ty: Nothing }
          _ -> do
            rf <- matchTrackedCarrier tracked mbOuterTy fallback
            Just { rewritten: rf.rewritten, ty: Just rf.origTy }
        let candTys = Array.mapMaybe (\p -> if mentionsShape shape p.ty then Just p.ty else Nothing) (NEA.toArray rPairs)
              <> case rFall.ty of
                   Just t | mentionsShape shape t -> [ t ]
                   _ -> []
        origTy <- case mbOuterTy of
          Just t | mentionsShape shape t -> Just t
          _ -> Array.head candTys
        pure { origTy, rewritten: NeutralExpr (Branch (map _.pair rPairs) rFall.rewritten) }
      _ -> Nothing

  inferWrapperCtorTy :: Qualified Ident -> Array (Maybe ExprType) -> Maybe ExprType
  inferWrapperCtorTy (Qualified (Just (ModuleName m)) (Ident n)) fieldTys = case m, n, fieldTys of
    "Data.Either", "Right", [ Just r ] -> Just (ADT "Data.Either.Either" [ "Data", "Either", "Either" ] [ Any, r ])
    "Data.Either", "Left", [ Just l ] -> Just (ADT "Data.Either.Either" [ "Data", "Either", "Either" ] [ l, Any ])
    "Data.Maybe", "Just", [ Just a ] -> Just (ADT "Data.Maybe.Maybe" [ "Data", "Maybe", "Maybe" ] [ a ])
    "Data.Tuple", "Tuple", [ Just a, Just b ] -> Just (ADT "Data.Tuple.Tuple" [ "Data", "Tuple", "Tuple" ] [ a, b ])
    _, _, _ -> Nothing
  inferWrapperCtorTy _ _ = Nothing

  go :: Map Ref ExprType -> NeutralExpr -> Maybe BodyRes
  go tracked expr@(NeutralExpr syntax)
    | Map.isEmpty tracked = Just { expr, evalCount: 0 }
    | otherwise = case syntax of
        App _ _ | Just fused <- tryConsumeCall tracked expr -> Just fused
        UncurriedApp _ _ | Just fused <- tryConsumeCall tracked expr -> Just fused
        Typed ty inner | Just fused <- tryConsumeCall tracked inner ->
          Just { expr: typed ty fused.expr, evalCount: fused.evalCount }

        PrimOp (Op1 (OpIsTag ctor) src)
          | isWrapperCtor ctor
          , Just r <- matchTrackedPath tracked src
          , not (isShapeTarget shape r.origTy) ->
              Just { expr: NeutralExpr (PrimOp (Op1 (OpIsTag ctor) r.rewritten)), evalCount: 0 }

        Accessor _ (GetCtorField _ _ _ _ _ _)
          | Just r <- matchTrackedPath tracked expr ->
              if not (mentionsShape shape r.origTy) then
                Just { expr: r.rewritten, evalCount: 0 }
              else
                Nothing

        Local mb lvl ->
          if isJust (Map.lookup (Tuple mb lvl) tracked) then Nothing
          else Just { expr, evalCount: 0 }

        Let mb lvl rhs body ->
          case matchTrackedCarrier tracked Nothing rhs of
            Just r | mentionsShape shape r.origTy -> do
              let tracked' = Map.insert (Tuple mb lvl) r.origTy (deleteLevel lvl tracked)
              rb <- go tracked' body
              Just { expr: NeutralExpr (Let mb lvl r.rewritten rb.expr), evalCount: rb.evalCount }
            _ -> do
              rr <- go tracked rhs
              let tracked' = deleteLevel lvl tracked
              rb <- go tracked' body
              Just { expr: NeutralExpr (Let mb lvl rr.expr rb.expr), evalCount: rr.evalCount + rb.evalCount }

        LetRec lvl binds body -> do
          let tracked' = deleteLevel lvl tracked
          rBinds <- traverse (\(Tuple n rhs) -> (\r -> Tuple (Tuple n r.expr) r.evalCount) <$> go tracked' rhs) binds
          rb <- go tracked' body
          let binds' = map fst rBinds
          let cnt = foldl (\c x -> c + snd x) rb.evalCount (NEA.toArray rBinds)
          Just { expr: NeutralExpr (LetRec lvl binds' rb.expr), evalCount: cnt }

        Abs params body -> do
          let tracked' = foldl (\m (Tuple _ l) -> deleteLevel l m) tracked (NEA.toArray params)
          rb <- go tracked' body
          Just { expr: NeutralExpr (Abs params rb.expr), evalCount: rb.evalCount }

        UncurriedAbs params body -> do
          let tracked' = foldl (\m (Tuple _ l) -> deleteLevel l m) tracked params
          rb <- go tracked' body
          Just { expr: NeutralExpr (UncurriedAbs params rb.expr), evalCount: rb.evalCount }

        EffectBind mb lvl rhs body -> do
          rr <- go tracked rhs
          let tracked' = deleteLevel lvl tracked
          rb <- go tracked' body
          Just { expr: NeutralExpr (EffectBind mb lvl rr.expr rb.expr), evalCount: rr.evalCount + rb.evalCount }

        Branch pairs fallback -> do
          rPairs <- traverse
            (\(Pair c b) -> do
              rc <- go tracked c
              rb <- go tracked b
              Just { pair: Pair rc.expr rb.expr, count: rc.evalCount + rb.evalCount })
            pairs
          rf <- go tracked fallback
          let cnt = foldl (\acc x -> acc + x.count) rf.evalCount (NEA.toArray rPairs)
          Just { expr: NeutralExpr (Branch (map _.pair rPairs) rf.expr), evalCount: cnt }

        Typed ty inner -> do
          case matchTrackedPath tracked inner of
            Just r | not (mentionsShape shape r.origTy) ->
              Just { expr: typed ty r.rewritten, evalCount: 0 }
            _ -> do
              ri <- go tracked inner
              Just { expr: typed ty ri.expr, evalCount: ri.evalCount }

        Syn.TypeApp inner ty -> do
          ri <- go tracked inner
          Just { expr: NeutralExpr (Syn.TypeApp ri.expr ty), evalCount: ri.evalCount }

        _ -> do
          rChildren <- traverse (go tracked) syntax
          let cnt = foldl (\acc x -> acc + x.evalCount) 0 rChildren
          Just { expr: NeutralExpr (map _.expr rChildren), evalCount: cnt }

  tryConsumeCall :: Map Ref ExprType -> NeutralExpr -> Maybe BodyRes
  tryConsumeCall tracked e = do
    let call = application e
    callee <- globalIdent modName call.head
    guard (callee == consumer.name)
    arg <- case call.args of
      [ a ] -> Just a
      _ -> Nothing
    r <- matchTrackedPath tracked arg
    guard (isShapeTarget shape r.origTy)
    Just { expr: typed Int r.rewritten, evalCount: 1 }
