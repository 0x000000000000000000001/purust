-- | Shared typed-IR inspection and construction helpers for optimization passes.
module Purust.Opt.IrHelpers
  ( LocalRef
  , abstractions
  , abstractionsAll
  , annotation
  , application
  , arrow
  , deleteLevel
  , peelArrow
  , strip
  , stripExpr
  , typed
  ) where

import Prelude

import Data.Array as Array
import Data.Array.NonEmpty as NEA
import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (Maybe(..))
import Data.Tuple (Tuple(..))
import PureScript.Backend.Optimizer.CoreFn (ExprType(..), Ident)
import PureScript.Backend.Optimizer.Semantics (NeutralExpr(..))
import PureScript.Backend.Optimizer.Syntax (BackendSyntax(Abs, App, Typed, UncurriedAbs, UncurriedApp), Level)
import PureScript.Backend.Optimizer.Syntax as Syn

type LocalRef = Tuple (Maybe Ident) Level

-- | Unwrap outer `Typed` and `TypeApp` wrappers and return the underlying syntax node.
strip :: NeutralExpr -> BackendSyntax NeutralExpr
strip (NeutralExpr syn) = case syn of
  Typed _ inner -> strip inner
  Syn.TypeApp inner _ -> strip inner
  _ -> syn

-- | Unwrap outer `Typed` and `TypeApp` wrappers, keeping the `NeutralExpr` newtype.
stripExpr :: NeutralExpr -> NeutralExpr
stripExpr expr@(NeutralExpr syn) = case syn of
  Typed _ inner -> stripExpr inner
  Syn.TypeApp inner _ -> stripExpr inner
  _ -> expr

-- | Return the outermost `Typed` annotation, skipping `TypeApp` wrappers.
annotation :: NeutralExpr -> Maybe ExprType
annotation (NeutralExpr syn) = case syn of
  Typed ty _ -> Just ty
  Syn.TypeApp inner _ -> annotation inner
  _ -> Nothing

-- | Wrap an expression with a `Typed` annotation.
typed :: ExprType -> NeutralExpr -> NeutralExpr
typed ty = NeutralExpr <<< Typed ty

-- | Flatten nested `Func` arrows into an argument list and final return type.
arrow :: ExprType -> { args :: Array ExprType, result :: ExprType }
arrow (Func args result) =
  let rest = arrow result
  in { args: args <> rest.args, result: rest.result }
arrow ty = { args: [], result: ty }

-- | Peel exactly `n` parameter types from nested `Func` arrows, padding with `Any`.
peelArrow :: Int -> ExprType -> { args :: Array ExprType, result :: ExprType }
peelArrow n ty
  | n <= 0 = { args: [], result: ty }
  | otherwise = case ty of
      Func args result ->
        let k = Array.length args
        in if k <= n then
          let rest = peelArrow (n - k) result
          in { args: args <> rest.args, result: rest.result }
        else
          { args: Array.take n args, result: Func (Array.drop n args) result }
      _ -> { args: Array.replicate n Any, result: Any }

-- | Flatten nested curried and uncurried applications into head and argument array.
application :: NeutralExpr -> { head :: NeutralExpr, args :: Array NeutralExpr }
application value = case strip value of
  App fn args ->
    let prior = application fn
    in { head: prior.head, args: prior.args <> NEA.toArray args }
  UncurriedApp fn args ->
    let prior = application fn
    in { head: prior.head, args: prior.args <> args }
  _ -> { head: value, args: [] }

-- | Peel consecutive curried `Abs` abstractions.
abstractions :: NeutralExpr -> { args :: Array LocalRef, body :: NeutralExpr }
abstractions expr = case strip expr of
  Abs args body ->
    let rest = abstractions body
    in { args: NEA.toArray args <> rest.args, body: rest.body }
  _ -> { args: [], body: expr }

-- | Peel consecutive curried `Abs` and uncurried `UncurriedAbs` abstractions.
abstractionsAll :: NeutralExpr -> { args :: Array LocalRef, body :: NeutralExpr }
abstractionsAll expr = case strip expr of
  Abs args body ->
    let rest = abstractionsAll body
    in { args: NEA.toArray args <> rest.args, body: rest.body }
  UncurriedAbs args body ->
    let rest = abstractionsAll body
    in { args: args <> rest.args, body: rest.body }
  _ -> { args: [], body: expr }

-- | Remove every entry bound at a given de Bruijn level from a local reference map.
deleteLevel :: forall v. Level -> Map LocalRef v -> Map LocalRef v
deleteLevel lvl = Map.filterWithKey (\(Tuple _ l) _ -> l /= lvl)
