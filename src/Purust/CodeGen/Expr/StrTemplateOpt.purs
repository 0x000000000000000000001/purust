-- | Loop-invariant `prefix <> singleton ch <> suffix` template detection and
-- | packed-u64 short-string usage analysis for `Array.mapMaybe` over `Char` loops.
module Purust.CodeGen.Expr.StrTemplateOpt
  ( StrCharTemplateInfo
  , extractStrCharStr
  , collectStrCharTemplates
  , onlyPacked7StrUses
  ) where

import Prelude
import Data.Array as Array
import Data.Array.NonEmpty as NonEmptyArray
import Data.Map as Map
import Data.Maybe (Maybe(..))
import Data.Newtype (unwrap)
import Data.Set as Set
import Data.Tuple (Tuple(..))
import PureScript.Backend.Optimizer.CoreFn (Ident(..), ProperName(..))
import PureScript.Backend.Optimizer.Semantics (NeutralExpr(..))
import PureScript.Backend.Optimizer.Syntax (BackendOperator(..), BackendOperator2(..), BackendSyntax(..), Pair(..))
import Purust.CodeGen.TypeRepr (directCallName, exprChildren, freeVariables, localVarName, sanitizeIdent, stripCodegenWrappers)
import Purust.CodeGen.Types (LinearLoopMapKind(..), ReuseContext)
import Purust.MapIntrinsics (KeyOrd(..), MapCall(..))
import Purust.MapIntrinsics as MapIntrinsics

type StrCharTemplateInfo =
  { letName :: String
  , pre :: NeutralExpr
  , suf :: NeutralExpr
  }

flattenStrAppends :: NeutralExpr -> Array NeutralExpr
flattenStrAppends e = case stripCodegenWrappers e of
  NeutralExpr (PrimOp (Op2 OpStringAppend a b)) ->
    flattenStrAppends a <> flattenStrAppends b
  _ -> [ e ]

matchCharSingleton :: String -> NeutralExpr -> Maybe NeutralExpr
matchCharSingleton currentMod e = case stripCodegenWrappers e of
  NeutralExpr (App f as) -> case directCallName currentMod f, NonEmptyArray.toArray as of
    Just "Data_String_CodeUnits_singleton", [ a ] -> Just a
    _, _ -> Nothing
  _ -> Nothing

-- | Match `pre <> Data.String.CodeUnits.singleton ch <> suf` (any parenthesization).
extractStrCharStr :: String -> NeutralExpr -> Maybe { pre :: NeutralExpr, ch :: NeutralExpr, suf :: NeutralExpr }
extractStrCharStr currentMod e = case flattenStrAppends e of
  [ p0, p1, p2 ]
    | Just ch <- matchCharSingleton currentMod p1 ->
        Just { pre: p0, ch, suf: p2 }
  _ -> Nothing

-- | Collect `let nm = pre <> singleton elParam <> suf` bindings inside a `Char`
-- | loop body whose `pre` and `suf` are loop-invariant (do not reference
-- | `elParam` or any inner let-bound name).
collectStrCharTemplates :: String -> String -> NeutralExpr -> Array StrCharTemplateInfo
collectStrCharTemplates currentMod elParam = go Set.empty
  where
  go innerBound e = case stripCodegenWrappers e of
    NeutralExpr (Branch bs def) ->
      Array.concatMap (\(Pair _ arm) -> go innerBound arm) (NonEmptyArray.toArray bs) <> go innerBound def
    NeutralExpr (Let mbId lvl val body) ->
      let nm = case mbId of
            Just (Ident n) -> sanitizeIdent n
            Nothing -> "lvl_" <> show (unwrap lvl)
          here = case extractStrCharStr currentMod val of
            Just t
              | localVarName t.ch == Just elParam
              , preFvs <- freeVariables t.pre
              , sufFvs <- freeVariables t.suf
              , not (Set.member elParam preFvs)
              , not (Set.member elParam sufFvs)
              , Set.isEmpty (Set.intersection innerBound preFvs)
              , Set.isEmpty (Set.intersection innerBound sufFvs) ->
                  [ { letName: nm, pre: t.pre, suf: t.suf } ]
            _ -> []
      in here <> go (Set.insert nm innerBound) body
    _ -> []

-- | True iff every reference to `targetVar` inside `expr` can be satisfied
-- | directly by a packed-u64 short-string key (`RoStrHashMap` membership check
-- | or returning `Maybe.Just targetVar`).
onlyPacked7StrUses :: String -> ReuseContext -> String -> NeutralExpr -> Boolean
onlyPacked7StrUses currentMod reuseContext targetVar = go
  where
  isRoStrMember fn args = case MapIntrinsics.matchMapIntrinsicCall currentMod reuseContext.localOrdKinds true true fn args of
    Just (MapMember { keyKind: Just OrdString, key, map: mp })
      | localVarName key == Just targetVar
      , Just mNm <- localVarName mp
      , Just lm <- Map.lookup mNm reuseContext.linearLoopMaps
      , lm.kind == LinearRoStrHashMap -> true
    _ -> false
  go e = case stripCodegenWrappers e of
    NeutralExpr (CtorSaturated _ _ (ProperName "Maybe") (Ident "Just") [ Tuple _ v ])
      | localVarName v == Just targetVar -> true
    NeutralExpr (App fn args)
      | isRoStrMember fn (NonEmptyArray.toArray args) -> true
    NeutralExpr (UncurriedApp fn args)
      | isRoStrMember fn args -> true
    NeutralExpr (Local _ _) -> localVarName e /= Just targetVar
    NeutralExpr (Let mbId lvl v b) ->
      let nm = case mbId of
            Just (Ident n) -> sanitizeIdent n
            Nothing -> "lvl_" <> show (unwrap lvl)
      in go v && (nm == targetVar || go b)
    NeutralExpr (Abs _ _) -> not (Set.member targetVar (freeVariables e))
    NeutralExpr (UncurriedAbs _ _) -> not (Set.member targetVar (freeVariables e))
    NeutralExpr (UncurriedEffectAbs _ _) -> not (Set.member targetVar (freeVariables e))
    NeutralExpr (LetRec _ _ _) -> not (Set.member targetVar (freeVariables e))
    _ -> Array.all go (exprChildren e)
