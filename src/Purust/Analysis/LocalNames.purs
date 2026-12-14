-- | Assigns collision-free Rust local variable names across nested scopes.
module Purust.Analysis.LocalNames (renameLocals) where

import Prelude

import Data.Array as Array
import Data.Array.NonEmpty as NonEmptyArray
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe)
import Data.Newtype (unwrap)
import Data.Traversable (traverse)
import Data.Tuple (Tuple(..), snd)
import PureScript.Backend.Optimizer.CoreFn (Ident(..))
import PureScript.Backend.Optimizer.Semantics (NeutralExpr(..))
import PureScript.Backend.Optimizer.Syntax (BackendSyntax(..), Level)

type Names = Map.Map Level (Map.Map (Maybe Ident) Ident)

newtype Ren a = Ren (Map.Map Level Int -> Tuple (Map.Map Level Int) a)

runRen :: forall a. Ren a -> a
runRen (Ren f) = snd (f Map.empty)

instance functorRen :: Functor Ren where
  map g (Ren f) = Ren \s -> case f s of
    Tuple s' a -> Tuple s' (g a)

instance applyRen :: Apply Ren where
  apply (Ren fg) (Ren fa) = Ren \s -> case fg s of
    Tuple s1 g -> case fa s1 of
      Tuple s2 a -> Tuple s2 (g a)

instance applicativeRen :: Applicative Ren where
  pure a = Ren \s -> Tuple s a

bindRen :: forall a b. Ren a -> (a -> Ren b) -> Ren b
bindRen (Ren fa) k = Ren \s -> case fa s of
  Tuple s1 a -> case k a of
    Ren fb -> fb s1

-- Local identity is its lexical level, not the optional source spelling. A
-- recursive group shares one level and additionally identifies each member.
-- Assign globally unique Rust-safe names per binder before type inference,
-- capture analysis, let-floating, and printing so reused levels from PBO
-- inlining can never shadow outer variables or direct-call captures.
renameLocals :: NeutralExpr -> NeutralExpr
renameLocals = runRen <<< go Map.empty
  where
  freshBase :: Level -> Ren String
  freshBase lvl = Ren \s ->
    let
      n = fromMaybe 0 (Map.lookup lvl s)
      base =
        if n == 0 then "purs_local_" <> show (unwrap lvl)
        else "purs_local_" <> show (unwrap lvl) <> "_s" <> show n
    in Tuple (Map.insert lvl (n + 1) s) base

  freshIdent :: Level -> Ren Ident
  freshIdent lvl = map Ident (freshBase lvl)

  bindName :: Names -> Level -> Ident -> Names
  bindName env lvl name = Map.insert lvl (Map.singleton Nothing name) env

  renameParam :: Tuple (Maybe Ident) Level -> Ren (Tuple (Maybe Ident) Level)
  renameParam (Tuple _ lvl) = map (\name -> Tuple (Just name) lvl) (freshIdent lvl)

  bindRenamedParams :: Names -> Array (Tuple (Maybe Ident) Level) -> Names
  bindRenamedParams env params =
    Array.foldl (\acc (Tuple mbName lvl) -> case mbName of
      Just name -> bindName acc lvl name
      Nothing -> acc) env params

  go :: Names -> NeutralExpr -> Ren NeutralExpr
  go env (NeutralExpr syntax) = case syntax of
    Local ident lvl ->
      pure $ NeutralExpr case Map.lookup lvl env of
        Just names -> case Map.lookup Nothing names of
          Just name -> Local (Just name) lvl
          Nothing -> case Map.lookup ident names of
            Just name -> Local (Just name) lvl
            Nothing -> Local ident lvl
        Nothing -> Local ident lvl
    -- Var denotes a module/global reference, even without a qualifier. Its
    -- spelling must not be captured by a homonymous local binding.
    Var _ -> pure (NeutralExpr syntax)
    Abs params body ->
      bindRen (traverse renameParam params) \renamed ->
        map (\b -> NeutralExpr (Abs renamed b)) (go (bindRenamedParams env (NonEmptyArray.toArray renamed)) body)
    UncurriedAbs params body ->
      bindRen (traverse renameParam params) \renamed ->
        map (\b -> NeutralExpr (UncurriedAbs renamed b)) (go (bindRenamedParams env renamed) body)
    UncurriedEffectAbs params body ->
      bindRen (traverse renameParam params) \renamed ->
        map (\b -> NeutralExpr (UncurriedEffectAbs renamed b)) (go (bindRenamedParams env renamed) body)
    Let _ lvl value body ->
      bindRen (go env value) \v' ->
        bindRen (freshIdent lvl) \name ->
          map (\b' -> NeutralExpr (Let (Just name) lvl v' b')) (go (bindName env lvl name) body)
    EffectBind _ lvl value body ->
      bindRen (go env value) \v' ->
        bindRen (freshIdent lvl) \name ->
          map (\b' -> NeutralExpr (EffectBind (Just name) lvl v' b')) (go (bindName env lvl name) body)
    LetRec lvl bindings body ->
      bindRen (freshBase lvl) \base ->
        let
          renamed = NonEmptyArray.mapWithIndex (\i (Tuple ident value) ->
            { ident, value, name: Ident (base <> "_rec_" <> show i) }
            ) bindings
          groupNames = Map.fromFoldable (map (\entry -> Tuple (Just entry.ident) entry.name) renamed)
          groupEnv = Map.insert lvl groupNames env
        in bindRen (traverse (\entry -> map (Tuple entry.name) (go groupEnv entry.value)) renamed) \bindings' ->
          map (\b' -> NeutralExpr (LetRec lvl bindings' b')) (go groupEnv body)
    _ -> map NeutralExpr (traverse (go env) syntax)
