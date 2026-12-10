-- | Rewrites constructor returns into reusable Perceus return-cell slots.
module Purust.Analysis.ReturnCells (rewriteReturns, reuseNestedConstructor) where

import Prelude

import Data.Array as Array
import Data.Array.NonEmpty as NonEmptyArray
import Data.Maybe (Maybe(..), fromMaybe, isJust)
import Data.Tuple (Tuple(..))
import PureScript.Backend.Optimizer.CoreFn (ExprType(Any), Ident(..), ProperName, Qualified)
import PureScript.Backend.Optimizer.Semantics (NeutralExpr(..))
import PureScript.Backend.Optimizer.Syntax (BackendSyntax(..), Level(..), Pair(..))

-- Rewrite constructors in return position to reuse a caller-supplied cell.
-- Non-constructor return arms (e.g. identity returns, Fail, other calls) keep
-- their original expression and let Rust drop the unused cell on that path.
-- For a self-recursive worker (`mbSelf`), tail self-calls thread the cell
-- through so the worker remains a TCO loop. Never descend into closures.
rewriteReturns
  :: (ExprType -> String)
  -> (Qualified Ident -> ProperName -> Maybe { name :: Qualified Ident, resultType :: ExprType })
  -> Maybe { isSelf :: Qualified Ident -> Boolean, arity :: Int, worker :: Qualified Ident }
  -> ExprType
  -> String
  -> NeutralExpr
  -> Maybe NeutralExpr
rewriteReturns representation helperFor mbSelf resultType cell expr =
  let Tuple rewrote out = go expr
  in if rewrote then Just out else Nothing
  where
  stripAppHead (NeutralExpr (Typed _ inner)) = stripAppHead inner
  stripAppHead (NeutralExpr (TypeApp inner _)) = stripAppHead inner
  stripAppHead e = e

  go e@(NeutralExpr syn) = case syn of
    TypeApp inner ts ->
      let Tuple r inner' = go inner
      in Tuple r (NeutralExpr (TypeApp inner' ts))
    Typed ty inner | representation ty == representation resultType || ty == Any ->
      let Tuple r inner' = go inner
      in Tuple r (NeutralExpr (Typed ty inner'))
    Branch branches def ->
      let branchRes = map (\(Pair cond body) ->
            let Tuple r body' = go body
            in { r, pair: Pair cond body' }) branches
          Tuple defR def' = go def
          anyR = defR || Array.any _.r (NonEmptyArray.toArray branchRes)
      in Tuple anyR (NeutralExpr (Branch (map _.pair branchRes) def'))
    Let name level value body ->
      let Tuple r body' = go body
      in Tuple r (NeutralExpr (Let name level value body'))
    CtorSaturated qualified _ typeName _ fields ->
      case helperFor qualified typeName of
        Just helper | representation helper.resultType == representation resultType ->
          let args = Array.snoc (map (\(Tuple _ value) -> value) fields)
                (NeutralExpr (Typed helper.resultType (NeutralExpr (Local (Just (Ident cell)) (Level (-1))))))
          in case NonEmptyArray.fromArray args of
            Just nea -> Tuple true (NeutralExpr (App (NeutralExpr (Var helper.name)) nea))
            Nothing -> Tuple false e
        _ -> Tuple false e
    App fn args -> case mbSelf, stripAppHead fn of
      Just self, NeutralExpr (Var q)
        | self.isSelf q && NonEmptyArray.length args == self.arity ->
          let args' = Array.snoc (NonEmptyArray.toArray args)
                (NeutralExpr (Typed resultType (NeutralExpr (Local (Just (Ident cell)) (Level (-1))))))
          in case NonEmptyArray.fromArray args' of
            Just nea -> Tuple false (NeutralExpr (App (NeutralExpr (Var self.worker)) nea))
            Nothing -> Tuple false e
      _, _ -> Tuple false e
    _ -> Tuple false e

-- Give one already extracted cell to at most one strict construction per
-- execution path. Never descend into a closure, arbitrary call, or branch
-- condition; mutually exclusive branch arms may each reuse the cell once.
-- Prefer an inner constructor; the outer result may already own another cell.
reuseNestedConstructor
  :: (ExprType -> String)
  -> (Qualified Ident -> ProperName -> Maybe { name :: Qualified Ident, resultType :: ExprType })
  -> (Qualified Ident -> Boolean)
  -> String
  -> String
  -> NeutralExpr
  -> Maybe NeutralExpr
reuseNestedConstructor representation helperFor isBuilder nativeType cell = go
  where
  first values = case Array.uncons values of
    Nothing -> Nothing
    Just { head, tail } -> case go head of
      Just rewritten -> Just (Array.cons rewritten tail)
      Nothing -> Array.cons head <$> first tail

  go (NeutralExpr syn) = case syn of
    TypeApp inner ts -> NeutralExpr <<< (\i -> TypeApp i ts) <$> go inner
    Typed ty inner -> NeutralExpr <<< Typed ty <$> go inner
    Let name level value body -> NeutralExpr <<< Let name level value <$> go body
    Branch branches def ->
      let branchRes = map (\(Pair cond body) -> { cond, orig: body, rew: go body }) branches
          defRew = go def
          anyReused = isJust defRew || Array.any (isJust <<< _.rew) (NonEmptyArray.toArray branchRes)
      in if anyReused then
           Just (NeutralExpr (Branch
             (map (\b -> Pair b.cond (fromMaybe b.orig b.rew)) branchRes)
             (fromMaybe def defRew)))
         else Nothing
    CtorSaturated qualified dt typeName ctor fields ->
      case first (map (\(Tuple _ value) -> value) fields) of
        Just rewritten -> Just (NeutralExpr (CtorSaturated qualified dt typeName ctor
          (Array.zipWith (\(Tuple label _) value -> Tuple label value) fields rewritten)))
        Nothing -> do
          helper <- helperFor qualified typeName
          if representation helper.resultType /= nativeType then Nothing else do
            args <- NonEmptyArray.fromArray (Array.snoc (map (\(Tuple _ value) -> value) fields)
              (NeutralExpr (Typed helper.resultType (NeutralExpr (Local (Just (Ident cell)) (Level (-1)))))))
            pure (NeutralExpr (App (NeutralExpr (Var helper.name)) args))
    App fn@(NeutralExpr (Var qualified)) args | isBuilder qualified -> do
      rewritten <- first (NonEmptyArray.toArray args)
      NeutralExpr <<< App fn <$> NonEmptyArray.fromArray rewritten
    _ -> Nothing
