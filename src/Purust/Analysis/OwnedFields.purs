-- | Tracks owned record and constructor field projections safe for move-out.
module Purust.Analysis.OwnedFields (OwnedFields, fieldSources, projectionChain, rewriteFields) where

import Prelude

import Data.Array as Array
import Data.Array.NonEmpty as NonEmptyArray
import Data.Maybe (Maybe(..))
import Data.Set (Set)
import Data.Set as Set
import Data.String as String
import Data.String.Pattern (Pattern(..), Replacement(..))
import Data.Traversable (traverse)
import Data.Tuple (Tuple(..))
import PureScript.Backend.Optimizer.CoreFn (ExprType, Ident(..), ModuleName(..), ProperName(..), Qualified(..))
import PureScript.Backend.Optimizer.Semantics (NeutralExpr(..))
import PureScript.Backend.Optimizer.Syntax (BackendAccessor(..), BackendOperator(..), BackendOperator2(..), BackendSyntax(..), Level(..), Pair(..))

type OwnedFields =
  { source :: String
  , nativeType :: String
  , constructor :: String
  , constructorName :: String
  , names :: Array String
  , types :: Array ExprType
  }

-- Only walk strict unconditional evaluation positions: a closure or branch
-- body does not establish that a constructor field will be read now, whereas
-- the first branch condition, strict call/ctor/let-rhs arguments, and
-- non-short-circuiting operators are always evaluated unconditionally.
projectionChain :: NeutralExpr -> Array NeutralExpr
projectionChain expr@(NeutralExpr syn) = case syn of
  Typed _ inner -> projectionChain inner
  TypeApp inner _ -> projectionChain inner
  Accessor base (GetCtorField _ _ _ _ _ _) -> [expr] <> projectionChain base
  Accessor base _ -> projectionChain base
  App fn args -> projectionChain fn <> Array.concatMap projectionChain (NonEmptyArray.toArray args)
  UncurriedApp fn args -> projectionChain fn <> Array.concatMap projectionChain args
  CtorSaturated _ _ _ _ fs -> Array.concatMap (\(Tuple _ v) -> projectionChain v) fs
  Update base _ -> projectionChain base
  Let _ _ v _ -> projectionChain v
  PrimOp (Op1 _ a) -> projectionChain a
  PrimOp (Op2 op a b) -> case op of
    OpBooleanAnd -> projectionChain a
    OpBooleanOr -> projectionChain a
    _ -> projectionChain a <> projectionChain b
  Branch brs _ -> case NonEmptyArray.head brs of
    Pair firstCond _ -> projectionChain firstCond
  _ -> []

-- Candidates must be unconditional projections of native locals. The caller
-- supplies representations and constructor fields derived from the TAST.
fieldSources
  :: (NeutralExpr -> String)
  -> (NeutralExpr -> Maybe String)
  -> (String -> Maybe (Array ExprType))
  -> (String -> String)
  -> String
  -> Set String
  -> Array NeutralExpr
  -> Array OwnedFields
fieldSources operandType localName constructorFields sanitize currentMod alive = Array.mapMaybe source
  where
  source (NeutralExpr (Typed _ inner)) = source inner
  source (NeutralExpr (TypeApp inner _)) = source inner
  source (NeutralExpr (Accessor base (GetCtorField (Qualified mbMod _) _ (ProperName ty) (Ident ctor) _ _))) = do
    name <- localName base
    let modName = case mbMod of
          Just (ModuleName mn) -> String.replaceAll (Pattern ".") (Replacement "_") mn
          Nothing -> currentMod
        nativeType = (if modName == currentMod then "crate::" else "Purs_" <> modName <> "::") <> sanitize ty
    types <- constructorFields (modName <> "_" <> ctor)
    if Set.member name alive || operandType base /= "std::rc::Rc<" <> nativeType <> ">" || Array.null types
      then Nothing
      else Just
        { source: name, nativeType, constructor: nativeType <> "::" <> sanitize ctor, constructorName: ctor, types
        , names: Array.mapWithIndex (\i _ -> "_owned_" <> name <> "_" <> show i) types
        }
  source _ = Nothing

-- Every use of the parent must be a projection of this constructor. In
-- particular, storing or capturing the parent itself forbids early extraction.
-- Repeated field uses become repeated local uses, preserving normal liveness.
rewriteFields
  :: (NeutralExpr -> String)
  -> (NeutralExpr -> Maybe String)
  -> OwnedFields
  -> NeutralExpr
  -> Maybe NeutralExpr
rewriteFields operandType localName fields = go
  where
  go expr@(NeutralExpr syn) = case syn of
    Accessor base (GetCtorField _ _ _ (Ident ctor) _ index)
      | localName base == Just fields.source
      , operandType base == "std::rc::Rc<" <> fields.nativeType <> ">"
      , ctor == fields.constructorName -> do
          name <- Array.index fields.names index
          ty <- Array.index fields.types index
          pure (NeutralExpr (Typed ty (NeutralExpr (Local (Just (Ident name)) (Level 0)))))
    Local _ _ | localName expr == Just fields.source -> Nothing
    Abs _ _ -> if mentionsSource expr then Nothing else Just expr
    UncurriedAbs _ _ -> if mentionsSource expr then Nothing else Just expr
    UncurriedEffectAbs _ _ -> if mentionsSource expr then Nothing else Just expr
    EffectDefer _ -> if mentionsSource expr then Nothing else Just expr
    LetRec _ _ _ -> if mentionsSource expr then Nothing else Just expr
    Let mbId lvl v b -> do
      v' <- go v
      let shadowed = case mbId of
            Just (Ident n) -> n == fields.source
            Nothing -> false
      b' <- if shadowed then Just b else go b
      pure (NeutralExpr (Let mbId lvl v' b'))
    EffectBind mbId lvl v b -> do
      v' <- go v
      let shadowed = case mbId of
            Just (Ident n) -> n == fields.source
            Nothing -> false
      b' <- if shadowed then Just b else go b
      pure (NeutralExpr (EffectBind mbId lvl v' b'))
    _ -> NeutralExpr <$> traverse go syn
  mentionsSource e@(NeutralExpr s) = case s of
    Local _ _ -> localName e == Just fields.source
    _ -> Array.any mentionsSource (Array.fromFoldable s)
