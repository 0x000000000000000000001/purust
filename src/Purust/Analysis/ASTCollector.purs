-- | Collects global binding types, record shapes, and class metadata from typed CoreFn modules.
module Purust.Analysis.ASTCollector where

import Prelude
import Data.Array as Array
import Data.Array.NonEmpty as NonEmptyArray
import Data.Foldable (foldl)
import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe)
import Data.Set as Set
import Data.String as String
import Data.Tuple (Tuple(..))
import PureScript.Backend.Optimizer.Convert (BackendModule)
import PureScript.Backend.Optimizer.CoreFn (Ann(..), Bind(..), Binder(..), Binding(..), CaseAlternative(..), CaseGuard(..), Expr(..), ExprType(..), Guard(..), Literal(..), Module(..), ModuleName(..), Prop(..), Qualified(..))
import PureScript.Backend.Optimizer.Semantics (NeutralExpr(..))
import PureScript.Backend.Optimizer.Syntax (BackendOperator(..), BackendSyntax(Abs, Accessor, App, Branch, CtorSaturated, EffectBind, EffectDefer, EffectPure, Let, LetRec, PrimEffect, PrimOp, UncurriedAbs, UncurriedApp, UncurriedEffectAbs, UncurriedEffectApp, Update), Pair(..))
import PureScript.Backend.Optimizer.Syntax as Syn
import Purust.Analysis.RecordLayouts (TypeVisitSet, markVisitedType, newTypeVisitSet)

-- A record shape occurrence records the labels in the order the source wrote
-- them, together with where that order comes from. A record literal enumerates
-- in its own label order (the one JavaScript `Object.keys` observes); a type
-- annotation only supplies a candidate order for values built without one.
type ShapeOccurrence = { literal :: Boolean, shape :: String }

type ShapeMap = Map String ShapeOccurrence

typeShape :: String -> ShapeOccurrence
typeShape shape = { literal: false, shape }

insertShape :: Boolean -> String -> ShapeMap -> ShapeMap
insertShape literal shape acc =
  let key = (if literal then "L:" else "T:") <> shape
  in if Map.member key acc then acc else Map.insert key { literal, shape } acc

collectRecordShapesTypeAcc :: TypeVisitSet -> ExprType -> ShapeMap -> ShapeMap
collectRecordShapesTypeAcc visited ty acc =
  if markVisitedType visited false ty then acc
  else case ty of
    Record (Row fields mbTail) ->
      -- A TAST row can repeat a label (record updates and row unions); the Rust
      -- struct must keep one field per label.
      let shape = Array.nub (map (\(Tuple k _) -> k) fields)
          acc1 = insertShape false (String.joinWith "," shape) acc
          acc2 = foldl (\a (Tuple _ v) -> collectRecordShapesTypeAcc visited v a) acc1 fields
      in case mbTail of
        Just tail -> collectRecordShapesTypeAcc visited tail acc2
        Nothing -> acc2
    Row fields mbTail ->
      let acc1 = foldl (\a (Tuple _ v) -> collectRecordShapesTypeAcc visited v a) acc fields
      in case mbTail of
        Just tail -> collectRecordShapesTypeAcc visited tail acc1
        Nothing -> acc1
    ForAll _ body -> collectRecordShapesTypeAcc visited body acc
    ConstrainedType constraints body ->
      let acc1 = foldl (\a (Tuple _ args) -> foldl (\a2 t -> collectRecordShapesTypeAcc visited t a2) a args) acc constraints
      in collectRecordShapesTypeAcc visited body acc1
    ADT _ _ args -> foldl (\a t -> collectRecordShapesTypeAcc visited t a) acc args
    TypeApp fn args ->
      let acc1 = collectRecordShapesTypeAcc visited fn acc
      in foldl (\a t -> collectRecordShapesTypeAcc visited t a) acc1 args
    Func args ret ->
      let acc1 = collectRecordShapesTypeAcc visited ret acc
      in foldl (\a t -> collectRecordShapesTypeAcc visited t a) acc1 args
    Array elem -> collectRecordShapesTypeAcc visited elem acc
    _ -> acc

collectRecordShapesType :: ExprType -> Array ShapeOccurrence
collectRecordShapesType ty =
  Array.fromFoldable (Map.values (collectRecordShapesTypeAcc (newTypeVisitSet 64) ty Map.empty))

getTy :: Ann -> ExprType
getTy (Ann a) = fromMaybe Any a.type

collectRecordShapesExprAcc :: TypeVisitSet -> Expr Ann -> ShapeMap -> ShapeMap
collectRecordShapesExprAcc visited expr acc =
  let
    acc1 = case expr of
      ExprVar ty _ -> collectRecordShapesTypeAcc visited (getTy ty) acc
      ExprLit ty _ -> collectRecordShapesTypeAcc visited (getTy ty) acc
      ExprConstructor ty _ _ _ -> collectRecordShapesTypeAcc visited (getTy ty) acc
      ExprAccessor ty _ _ -> collectRecordShapesTypeAcc visited (getTy ty) acc
      ExprUpdate ty _ _ -> collectRecordShapesTypeAcc visited (getTy ty) acc
      ExprAbs ty _ _ -> collectRecordShapesTypeAcc visited (getTy ty) acc
      ExprTypeApp ty _ _ -> collectRecordShapesTypeAcc visited (getTy ty) acc
      ExprApp ty _ _ -> collectRecordShapesTypeAcc visited (getTy ty) acc
      ExprCase ty _ _ -> collectRecordShapesTypeAcc visited (getTy ty) acc
      ExprLet ty _ _ -> collectRecordShapesTypeAcc visited (getTy ty) acc
  in case expr of
    ExprVar _ _ -> acc1
    ExprLit _ lit -> collectRecordShapesLiteralAcc true (collectRecordShapesExprAcc visited) lit acc1
    ExprConstructor _ _ _ _ -> acc1
    ExprAccessor _ e _ -> collectRecordShapesExprAcc visited e acc1
    ExprTypeApp _ e _ -> collectRecordShapesExprAcc visited e acc1
    ExprUpdate _ e props ->
      foldl (\a (Prop _ v) -> collectRecordShapesExprAcc visited v a) (collectRecordShapesExprAcc visited e acc1) props
    ExprAbs _ _ e -> collectRecordShapesExprAcc visited e acc1
    ExprApp _ e1 e2 -> collectRecordShapesExprAcc visited e2 (collectRecordShapesExprAcc visited e1 acc1)
    ExprCase _ exprs alts ->
      let acc2 = foldl (\a e -> collectRecordShapesExprAcc visited e a) acc1 exprs
      in foldl (\a alt -> collectRecordShapesCaseAltAcc visited alt a) acc2 alts
    ExprLet _ binds e ->
      let acc2 = foldl (\a b -> collectRecordShapesBindAcc visited b a) acc1 binds
      in collectRecordShapesExprAcc visited e acc2

collectRecordShapesExpr :: Expr Ann -> Array ShapeOccurrence
collectRecordShapesExpr expr =
  Array.fromFoldable (Map.values (collectRecordShapesExprAcc (newTypeVisitSet 64) expr Map.empty))

collectRecordShapesLiteralAcc :: forall t. Boolean -> (t -> ShapeMap -> ShapeMap) -> Literal t -> ShapeMap -> ShapeMap
collectRecordShapesLiteralAcc literal f lit acc = case lit of
  LitArray arr -> foldl (\a v -> f v a) acc arr
  LitRecord props ->
    let
      labels = Array.nub (map (\(Prop k _) -> k) props)
      acc1 = if Array.null labels then acc else insertShape literal (String.joinWith "," labels) acc
    in foldl (\a (Prop _ v) -> f v a) acc1 props
  _ -> acc

collectRecordShapesCaseAltAcc :: TypeVisitSet -> CaseAlternative Ann -> ShapeMap -> ShapeMap
collectRecordShapesCaseAltAcc visited (CaseAlternative binders guard) acc =
  let acc1 = foldl (\a b -> collectRecordShapesBinderAcc visited b a) acc binders
  in collectRecordShapesCaseGuardAcc visited guard acc1

collectRecordShapesCaseGuardAcc :: TypeVisitSet -> CaseGuard Ann -> ShapeMap -> ShapeMap
collectRecordShapesCaseGuardAcc visited guard acc = case guard of
  Unconditional expr -> collectRecordShapesExprAcc visited expr acc
  Guarded guards ->
    foldl (\a (Guard e1 e2) -> collectRecordShapesExprAcc visited e2 (collectRecordShapesExprAcc visited e1 a)) acc guards

collectRecordShapesBinderAcc :: TypeVisitSet -> Binder Ann -> ShapeMap -> ShapeMap
collectRecordShapesBinderAcc visited binder acc = case binder of
  BinderNull ty -> collectRecordShapesTypeAcc visited (getTy ty) acc
  BinderVar ty _ -> collectRecordShapesTypeAcc visited (getTy ty) acc
  BinderNamed ty _ b ->
    collectRecordShapesBinderAcc visited b (collectRecordShapesTypeAcc visited (getTy ty) acc)
  -- A record pattern tests a value; it does not establish an enumeration order.
  BinderLit ty lit ->
    collectRecordShapesLiteralAcc false (collectRecordShapesBinderAcc visited) lit (collectRecordShapesTypeAcc visited (getTy ty) acc)
  BinderConstructor ty _ _ binders ->
    foldl (\a b -> collectRecordShapesBinderAcc visited b a) (collectRecordShapesTypeAcc visited (getTy ty) acc) binders

collectRecordShapesBindAcc :: TypeVisitSet -> Bind Ann -> ShapeMap -> ShapeMap
collectRecordShapesBindAcc visited bind acc = case bind of
  NonRec (Binding _ _ expr) -> collectRecordShapesExprAcc visited expr acc
  Rec bindings -> foldl (\a (Binding _ _ expr) -> collectRecordShapesExprAcc visited expr a) acc bindings

collectRecordShapesModule :: Module Ann -> Array ShapeOccurrence
collectRecordShapesModule (Module m) =
  let
    visited = newTypeVisitSet 256
    acc1 = foldl (\a b -> collectRecordShapesBindAcc visited b a) Map.empty m.decls
    acc2 = foldl (\a mbTy -> case mbTy of
      Just ty -> collectRecordShapesTypeAcc visited ty a
      Nothing -> a) acc1 (Map.values m.foreign)
  in Array.fromFoldable (Map.values acc2)

-- PBO can synthesize new record literals (for example by specializing
-- `Record.Unsafe.unsafeSet` inside `SemigroupRecord`/`MonoidRecord`). Collect
-- those post-optimization literal shapes so `purust_core` always defines every
-- `Record_*` carrier emitted by module codegen.
collectRecordShapesBackendModule :: BackendModule -> Array ShapeOccurrence
collectRecordShapesBackendModule mod =
  let
    visited = newTypeVisitSet 256
    acc = foldl (\a group -> foldl (\a2 (Tuple _ expr) -> collectRecordShapesNeutralAcc visited expr a2) a group.bindings) Map.empty mod.bindings
  in Array.fromFoldable (Map.values acc)

collectRecordShapesNeutralAcc :: TypeVisitSet -> NeutralExpr -> ShapeMap -> ShapeMap
collectRecordShapesNeutralAcc visited (NeutralExpr syn) acc = case syn of
  Syn.Lit (LitRecord props) ->
    let
      labels = Array.nub (map (\(Prop k _) -> k) props)
      acc1 = if Array.null labels then acc else insertShape true (String.joinWith "," labels) acc
    in foldl (\a (Prop _ v) -> collectRecordShapesNeutralAcc visited v a) acc1 props
  Syn.Lit (LitArray xs) -> foldl (\a v -> collectRecordShapesNeutralAcc visited v a) acc xs
  Syn.Typed ty inner ->
    collectRecordShapesNeutralAcc visited inner (collectRecordShapesTypeAcc visited ty acc)
  Syn.TypeApp a _ -> collectRecordShapesNeutralAcc visited a acc
  App fn args -> foldl (\a v -> collectRecordShapesNeutralAcc visited v a) (collectRecordShapesNeutralAcc visited fn acc) (NonEmptyArray.toArray args)
  UncurriedApp fn args -> foldl (\a v -> collectRecordShapesNeutralAcc visited v a) (collectRecordShapesNeutralAcc visited fn acc) args
  UncurriedEffectApp fn args -> foldl (\a v -> collectRecordShapesNeutralAcc visited v a) (collectRecordShapesNeutralAcc visited fn acc) args
  Abs _ body -> collectRecordShapesNeutralAcc visited body acc
  UncurriedAbs _ body -> collectRecordShapesNeutralAcc visited body acc
  UncurriedEffectAbs _ body -> collectRecordShapesNeutralAcc visited body acc
  Accessor base _ -> collectRecordShapesNeutralAcc visited base acc
  Update base props -> foldl (\a (Prop _ v) -> collectRecordShapesNeutralAcc visited v a) (collectRecordShapesNeutralAcc visited base acc) props
  CtorSaturated _ _ _ _ fields -> foldl (\a (Tuple _ v) -> collectRecordShapesNeutralAcc visited v a) acc fields
  LetRec _ binds body ->
    collectRecordShapesNeutralAcc visited body (foldl (\a (Tuple _ v) -> collectRecordShapesNeutralAcc visited v a) acc (NonEmptyArray.toArray binds))
  Let _ _ val body -> collectRecordShapesNeutralAcc visited body (collectRecordShapesNeutralAcc visited val acc)
  EffectBind _ _ val body -> collectRecordShapesNeutralAcc visited body (collectRecordShapesNeutralAcc visited val acc)
  EffectPure val -> collectRecordShapesNeutralAcc visited val acc
  EffectDefer inner -> collectRecordShapesNeutralAcc visited inner acc
  Branch branches def ->
    collectRecordShapesNeutralAcc visited def (foldl (\a (Pair c b) -> collectRecordShapesNeutralAcc visited b (collectRecordShapesNeutralAcc visited c a)) acc (NonEmptyArray.toArray branches))
  PrimOp (Op1 _ a) -> collectRecordShapesNeutralAcc visited a acc
  PrimOp (Op2 _ a b) -> collectRecordShapesNeutralAcc visited b (collectRecordShapesNeutralAcc visited a acc)
  PrimEffect op -> foldl (\a v -> collectRecordShapesNeutralAcc visited v a) acc (Array.fromFoldable op)
  _ -> acc

collectRecordShapesNeutral :: NeutralExpr -> Array ShapeOccurrence
collectRecordShapesNeutral expr =
  Array.fromFoldable (Map.values (collectRecordShapesNeutralAcc (newTypeVisitSet 64) expr Map.empty))

collectModulesModule :: forall a. Module a -> Set.Set String
collectModulesModule (Module m) =
  Array.foldl (\acc b -> Set.union acc (collectModulesBind b)) Set.empty m.decls

collectModulesBind :: forall a. Bind a -> Set.Set String
collectModulesBind = case _ of
  NonRec (Binding _ _ expr) -> collectModulesExpr expr
  Rec bindings -> Array.foldl (\acc (Binding _ _ expr) -> Set.union acc (collectModulesExpr expr)) Set.empty bindings

collectModulesExpr :: forall a. Expr a -> Set.Set String
collectModulesExpr = case _ of
  ExprVar _ (Qualified (Just (ModuleName mn)) _) -> Set.singleton mn
  ExprVar _ _ -> Set.empty
  ExprLit _ lit -> collectModulesLiteral collectModulesExpr lit
  ExprConstructor _ _ _ _ -> Set.empty
  ExprTypeApp _ expr _ -> collectModulesExpr expr
  ExprAccessor _ expr _ -> Set.insert "Record.Unsafe" (collectModulesExpr expr)
  ExprUpdate _ expr props -> Set.insert "Record.Unsafe" (Set.union (collectModulesExpr expr) (Array.foldl (\acc (Prop _ v) -> Set.union acc (collectModulesExpr v)) Set.empty props))
  ExprAbs _ _ expr -> collectModulesExpr expr
  ExprApp _ e1 e2 -> Set.union (collectModulesExpr e1) (collectModulesExpr e2)
  ExprCase _ exprs alts -> Set.union
    (Array.foldl (\acc e -> Set.union acc (collectModulesExpr e)) Set.empty exprs)
    (Array.foldl (\acc alt -> Set.union acc (collectModulesCaseAlt alt)) Set.empty alts)
  ExprLet _ binds expr -> Set.union
    (Array.foldl (\acc b -> Set.union acc (collectModulesBind b)) Set.empty binds)
    (collectModulesExpr expr)

collectModulesLiteral :: forall t. (t -> Set.Set String) -> Literal t -> Set.Set String
collectModulesLiteral f = case _ of
  LitArray arr -> Array.foldl (\acc v -> Set.union acc (f v)) Set.empty arr
  LitRecord props -> Array.foldl (\acc (Prop _ v) -> Set.union acc (f v)) Set.empty props
  _ -> Set.empty

collectModulesCaseAlt :: forall a. CaseAlternative a -> Set.Set String
collectModulesCaseAlt (CaseAlternative binders guard) = Set.union
  (Array.foldl (\acc b -> Set.union acc (collectModulesBinder b)) Set.empty binders)
  (collectModulesCaseGuard guard)

collectModulesCaseGuard :: forall a. CaseGuard a -> Set.Set String
collectModulesCaseGuard = case _ of
  Unconditional expr -> collectModulesExpr expr
  Guarded guards -> Array.foldl (\acc (Guard e1 e2) -> Set.union acc (Set.union (collectModulesExpr e1) (collectModulesExpr e2))) Set.empty guards

collectModulesBinder :: forall a. Binder a -> Set.Set String
collectModulesBinder = case _ of
  BinderNull _ -> Set.empty
  BinderVar _ _ -> Set.empty
  BinderNamed _ _ b -> collectModulesBinder b
  BinderLit _ lit -> collectModulesLiteral collectModulesBinder lit
  BinderConstructor _ (Qualified (Just (ModuleName mn)) _) _ binders -> Set.union (Set.singleton mn) (Array.foldl (\acc b -> Set.union acc (collectModulesBinder b)) Set.empty binders)
  BinderConstructor _ _ _ binders -> Array.foldl (\acc b -> Set.union acc (collectModulesBinder b)) Set.empty binders
