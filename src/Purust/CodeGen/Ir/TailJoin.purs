-- | Analysis for tail-only unit join-point thunks (`let $s = \_ -> fb in cont`).
module Purust.CodeGen.Ir.TailJoin
  ( extractUnitJoinBody
  , isTrivialPureArg
  , isTailOnlyJoinSpine
  , matchTailUnitJoin
  , tcoLoopHead
  ) where

import Prelude
import Data.Array as Array
import Data.Array.NonEmpty as NonEmptyArray
import Data.Foldable (any)
import Data.Maybe (Maybe(..))
import Data.Set as Set
import Data.String as String
import Data.String.Pattern (Pattern(..))
import Data.Tuple (Tuple(..))
import PureScript.Backend.Optimizer.CoreFn (Ident(..), Qualified(..))
import PureScript.Backend.Optimizer.Semantics (NeutralExpr(..))
import PureScript.Backend.Optimizer.Syntax (BackendSyntax(..), Pair(..))
import PureScript.Backend.Optimizer.Syntax as Syn
import Purust.CodeGen.TypeRepr (exprMentionsVar, isEffectNode, localIdentOf, localVarName, stripCodegenWrappers)

-- | Extract the body of a non-recursive, unused-parameter unit join thunk.
extractUnitJoinBody :: String -> NeutralExpr -> Maybe NeutralExpr
extractUnitJoinBody joinName val = case stripCodegenWrappers val of
  NeutralExpr (Abs ps jb)
    | [ Tuple pMbId pLvl ] <- NonEmptyArray.toArray ps ->
        let pName = localIdentOf pMbId pLvl
        in if (pName == "_" || not (exprMentionsVar pName jb))
              && not (exprMentionsVar joinName jb)
             then Just jb
             else Nothing
  NeutralExpr (UncurriedAbs ps jb) -> case ps of
    [] | not (exprMentionsVar joinName jb) -> Just jb
    [ Tuple pMbId pLvl ] ->
      let pName = localIdentOf pMbId pLvl
      in if (pName == "_" || not (exprMentionsVar pName jb))
            && not (exprMentionsVar joinName jb)
           then Just jb
           else Nothing
    _ -> Nothing
  _ -> Nothing

-- | True when an argument passed to a unit join thunk is pure and terminating.
isTrivialPureArg :: NeutralExpr -> Boolean
isTrivialPureArg e = case stripCodegenWrappers e of
  NeutralExpr PrimUndefined -> true
  NeutralExpr (Lit _) -> true
  NeutralExpr (Local _ _) -> true
  NeutralExpr (Var (Qualified _ (Ident "unit"))) -> true
  _ -> false

-- | Verify that every free occurrence of any active join name in `root` is a
-- | direct tail jump (`joinName(pureArg)`), permitting nested tail-only unit
-- | join thunks. Returns the total jump count for `primaryName` when valid.
isTailOnlyJoinSpine :: String -> Set.Set String -> NeutralExpr -> Maybe Int
isTailOnlyJoinSpine primaryName activeSet root = go activeSet root
  where
  mentionsAny s e = any (\nm -> exprMentionsVar nm e) s

  go active e =
    if not (mentionsAny active e) then Just 0
    else case e of
      NeutralExpr (Typed _ inner) -> go active inner
      NeutralExpr (Syn.TypeApp inner _) -> go active inner
      NeutralExpr (App fn args)
        | Just nm <- localVarName fn
        , Set.member nm active
        , [ arg ] <- NonEmptyArray.toArray args
        , isTrivialPureArg arg
        , not (mentionsAny active arg) ->
            Just (if nm == primaryName then 1 else 0)
      NeutralExpr (UncurriedApp fn args)
        | Just nm <- localVarName fn
        , Set.member nm active
        , (Array.null args || case args of
            [ arg ] -> isTrivialPureArg arg && not (mentionsAny active arg)
            _ -> false) ->
            Just (if nm == primaryName then 1 else 0)
      NeutralExpr (Branch branches def) ->
        let bsArr = NonEmptyArray.toArray branches
        in if Array.any (\(Pair c _) -> mentionsAny active c) bsArr then Nothing
           else
             let sumArms = Array.foldl (\acc (Pair _ arm) -> case acc, go active arm of
                   Just n1, Just n2 -> Just (n1 + n2)
                   _, _ -> Nothing) (Just 0) bsArr
             in case sumArms, go active def of
               Just n1, Just n2 -> Just (n1 + n2)
               _, _ -> Nothing
      NeutralExpr (Let lId lLvl lVal lBody) ->
        let lNm = localIdentOf lId lLvl
        in if not (mentionsAny active lVal) then
             let nextActive = Set.delete lNm active
             in go nextActive lBody
           else case extractUnitJoinBody lNm lVal of
             Just jb2 | not (isEffectNode jb2) && not (Set.member lNm active) ->
               let jb2Ok = go active jb2
                   nestedActive = Set.insert lNm active
                   bodyOk = go nestedActive lBody
               in case jb2Ok, bodyOk of
                 Just n1, Just n2 ->
                   case isTailOnlyJoinSpine lNm (Set.singleton lNm) lBody of
                     Just c2 | c2 >= 1 -> Just (n1 + n2)
                     _ -> Nothing
                 _, _ -> Nothing
             _ -> Nothing
      _ -> Nothing

-- | Match a tail-only unit join point `let joinName = \_ -> joinBody in body`
-- | where `joinName` is invoked at least once and only in tail jump position.
matchTailUnitJoin :: String -> NeutralExpr -> NeutralExpr -> Maybe NeutralExpr
matchTailUnitJoin joinName val body = case extractUnitJoinBody joinName val of
  Just joinBody | not (isEffectNode joinBody) ->
    case isTailOnlyJoinSpine joinName (Set.singleton joinName) body of
      Just cnt | cnt >= 1 -> Just joinBody
      _ -> Nothing
  _ -> Nothing

-- | Emit `'__purust_tco_<name>: loop {` when the loop body targets that label
-- | (e.g. from inside a labeled tail-join block), otherwise plain `loop {`.
tcoLoopHead :: String -> String -> String
tcoLoopHead loopName bodyCode =
  if String.contains (Pattern ("'__purust_tco_" <> loopName)) bodyCode
    then "'__purust_tco_" <> loopName <> ": loop {"
    else "loop {"
