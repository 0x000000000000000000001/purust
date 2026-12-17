-- | Embeds the lazy memoized module-value runtime helper (`OnceCell` / `OnceLock`).
module Purust.ModuleValues (eligibleValues, memoizedBody, memoizedWithRef, runtime) where

import Prelude
import Data.Array as Array
import Data.Maybe (Maybe(..))
import Data.Set (Set)
import Data.Set as Set
import Data.Tuple (Tuple(..))
import PureScript.Backend.Optimizer.CoreFn (Ann(..), Bind(..), Binding(..), Expr(..), ExprType(..), Ident, Literal(..), Module(..), Prop(..))

-- Eligibility comes from original typed declarations, not Rust's nullary ABI.
-- Pure non-recursive values plus pure recursive class-dictionary records whose
-- fields are all lambdas (so self-references are strictly lazy) are eligible
-- for bounded module-level memoization.
eligibleValues :: Module Ann -> Set Ident
eligibleValues (Module m) = Set.fromFoldable (Array.concatMap eligible m.decls)
  where
  eligible (NonRec (Binding (Ann ann) ident expr)) = case ann.type, expr of
    _, ExprConstructor _ _ _ _ -> []
    _, ExprAbs _ _ _ -> []
    Just (Func _ _), _ -> []
    Just ty, _ | closed ty -> [ ident ]
    _, _ -> []
  eligible (Rec bindings) = Array.mapMaybe eligibleRec bindings
  eligibleRec (Binding (Ann ann) ident expr) = case ann.type, stripTypes expr of
    Just ty@(ADT _ _ _), ExprLit _ (LitRecord props)
      | closed ty
      , not (Array.null props)
      , Array.all (\(Prop _ v) -> isLambdaExpr v) props -> Just ident
    _, _ -> Nothing
  stripTypes = case _ of
    ExprTypeApp _ inner _ -> stripTypes inner
    other -> other
  isLambdaExpr = case _ of
    ExprAbs _ _ _ -> true
    ExprTypeApp _ inner _ -> isLambdaExpr inner
    _ -> false

closed :: ExprType -> Boolean
closed = case _ of
  Any -> false
  TypeVar _ -> false
  ForAll _ _ -> false
  ConstrainedType _ _ -> false
  Array ty -> closed ty
  ADT _ _ args -> Array.all closed args
  TypeApp ty args -> closed ty && Array.all closed args
  Func args ret -> Array.all closed args && closed ret
  Row fields Nothing -> Array.all (\(Tuple _ ty) -> closed ty) fields
  Row _ (Just _) -> false
  Record row -> closed row
  _ -> true

memoizedBody :: Boolean -> String -> String -> String -> String
memoizedBody threaded name ty body =
  let
    cell = "purust_core::module_values::Cell<" <> ty <> ">"
    get = "slot.get_or_init(\"" <> name <> "\", || {\n" <> body <> "\n}).clone()"
  in if threaded then
    "static __PURUST_MODULE_VALUE: " <> cell <> " = purust_core::module_values::Cell::new();\n"
      <> "let slot = &__PURUST_MODULE_VALUE;\n" <> get
  else
    "std::thread_local! { static __PURUST_MODULE_VALUE: " <> cell
      <> " = const { purust_core::module_values::Cell::new() }; }\n"
      <> "__PURUST_MODULE_VALUE.with(|slot| " <> get <> ")"

memoizedWithRef :: Boolean -> String -> String -> String -> String -> String -> String
memoizedWithRef threaded name ty body refVar useExpr =
  let
    cell = "purust_core::module_values::Cell<" <> ty <> ">"
    get = "slot.get_or_init(\"" <> name <> "\", || {\n" <> body <> "\n})"
  in if threaded then
    "static __PURUST_MODULE_VALUE: " <> cell <> " = purust_core::module_values::Cell::new();\n"
      <> "let slot = &__PURUST_MODULE_VALUE;\n"
      <> "let " <> refVar <> ": &" <> ty <> " = " <> get <> ";\n"
      <> useExpr
  else
    "std::thread_local! { static __PURUST_MODULE_VALUE: " <> cell
      <> " = const { purust_core::module_values::Cell::new() }; }\n"
      <> "__PURUST_MODULE_VALUE.with(|slot| {\n"
      <> "    let " <> refVar <> ": &" <> ty <> " = " <> get <> ";\n"
      <> "    " <> useExpr <> "\n"
      <> "})"

foreign import runtime :: String
