-- | Folds PBO-unrolled recursive reflexive `Eq` decision trees back into calls
-- | to the module's `localEqWorkers` (`__eq__fast`), restoring O(1) pointer
-- | equality (`std::ptr::eq`), discriminant fast-reject, and compact call sites.
module Purust.Opt.EqFoldBack
  ( foldInlinedEqBranches
  ) where

import Prelude
import Control.Alternative (guard)
import Data.Array as Array
import Data.Array.NonEmpty as NonEmptyArray
import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe)
import Data.Tuple (Tuple(..))
import PureScript.Backend.Optimizer.CoreFn (ExprType(..), Ident(..), Literal(..), ProperName(..), Qualified(..))
import PureScript.Backend.Optimizer.Semantics (NeutralExpr(..))
import PureScript.Backend.Optimizer.Syntax (BackendAccessor(..), BackendOperator(..), BackendOperator1(..), BackendOperator2(..), BackendOperatorOrd(..), BackendSyntax(..), Pair(..))
import Purust.CodeGen.TypeRepr (directCallName, localVarName, sanitizeIdent, stripCodegenWrappers)

type EqWorkerEntry =
  { workerName :: String
  , enumName :: String
  , adtTy :: ExprType
  , param0 :: String
  , param1 :: String
  , body :: NeutralExpr
  , reflexive :: Boolean
  }

isPureScrutinee :: NeutralExpr -> Boolean
isPureScrutinee e = case stripCodegenWrappers e of
  NeutralExpr (Local _ _) -> true
  NeutralExpr (Accessor b (GetCtorField _ _ _ _ _ _)) -> isPureScrutinee b
  _ -> false

eqPureScrutinee :: NeutralExpr -> NeutralExpr -> Boolean
eqPureScrutinee a b = case stripCodegenWrappers a, stripCodegenWrappers b of
  NeutralExpr (Local _ _), NeutralExpr (Local _ _) -> localVarName a == localVarName b
  NeutralExpr (Accessor ba (GetCtorField _ _ (ProperName ta) (Ident ca) _ ia)),
    NeutralExpr (Accessor bb (GetCtorField _ _ (ProperName tb) (Ident cb) _ ib)) ->
      ta == tb && ca == cb && ia == ib && eqPureScrutinee ba bb
  _, _ -> false

extractTagCtor :: NeutralExpr -> Maybe (Tuple String NeutralExpr)
extractTagCtor e = case stripCodegenWrappers e of
  NeutralExpr (PrimOp (Op1 (OpIsTag (Qualified _ (Ident c))) subj)) ->
    Just (Tuple (sanitizeIdent c) subj)
  _ -> Nothing

firstConjunct :: NeutralExpr -> NeutralExpr
firstConjunct e = case stripCodegenWrappers e of
  NeutralExpr (PrimOp (Op2 OpBooleanAnd l _)) -> firstConjunct l
  other -> other

sameOp1 :: BackendOperator1 -> BackendOperator1 -> Boolean
sameOp1 a b = case a, b of
  OpIsTag (Qualified _ (Ident c1)), OpIsTag (Qualified _ (Ident c2)) -> sanitizeIdent c1 == sanitizeIdent c2
  OpBooleanNot, OpBooleanNot -> true
  _, _ -> false

sameOp2 :: BackendOperator2 -> BackendOperator2 -> Boolean
sameOp2 a b = case a, b of
  OpBooleanAnd, OpBooleanAnd -> true
  OpBooleanOr, OpBooleanOr -> true
  OpIntOrd OpEq, OpIntOrd OpEq -> true
  OpCharOrd OpEq, OpCharOrd OpEq -> true
  OpBooleanOrd OpEq, OpBooleanOrd OpEq -> true
  OpStringOrd OpEq, OpStringOrd OpEq -> true
  _, _ -> false

isCommutativeOp2 :: BackendOperator2 -> Boolean
isCommutativeOp2 op = case op of
  OpIntOrd OpEq -> true
  OpCharOrd OpEq -> true
  OpBooleanOrd OpEq -> true
  OpStringOrd OpEq -> true
  _ -> false

matchesEqTemplate :: String -> EqWorkerEntry -> NeutralExpr -> NeutralExpr -> NeutralExpr -> NeutralExpr -> Boolean
matchesEqTemplate modNameStr w lhs rhs = go
  where
  go tmpl cand = case stripCodegenWrappers tmpl, stripCodegenWrappers cand of
    NeutralExpr (Local _ _), _ -> case localVarName tmpl of
      Just nm | nm == w.param0 -> eqPureScrutinee lhs cand
      Just nm | nm == w.param1 -> eqPureScrutinee rhs cand
      _ -> false
    NeutralExpr (Var _), NeutralExpr (Var _) ->
      directCallName modNameStr tmpl == directCallName modNameStr cand
    NeutralExpr (Lit (LitBoolean b1)), NeutralExpr (Lit (LitBoolean b2)) -> b1 == b2
    NeutralExpr (Lit (LitInt i1)), NeutralExpr (Lit (LitInt i2)) -> i1 == i2
    NeutralExpr (Lit (LitChar c1)), NeutralExpr (Lit (LitChar c2)) -> c1 == c2
    NeutralExpr (Lit (LitString s1)), NeutralExpr (Lit (LitString s2)) -> s1 == s2
    NeutralExpr (PrimOp (Op1 op1 a1)), NeutralExpr (PrimOp (Op1 op2 a2)) ->
      sameOp1 op1 op2 && go a1 a2
    NeutralExpr (PrimOp (Op2 op1 a1 b1)), NeutralExpr (PrimOp (Op2 op2 a2 b2)) ->
      sameOp2 op1 op2 && ((go a1 a2 && go b1 b2) || (isCommutativeOp2 op1 && go a1 b2 && go b1 a2))
    NeutralExpr (Accessor base1 acc1), NeutralExpr (Accessor base2 acc2) ->
      let accEq = case acc1, acc2 of
            GetProp k1, GetProp k2 -> k1 == k2
            GetCtorField _ _ (ProperName t1) (Ident c1) _ i1, GetCtorField _ _ (ProperName t2) (Ident c2) _ i2 ->
              t1 == t2 && c1 == c2 && i1 == i2
            _, _ -> false
      in accEq && go base1 base2
    NeutralExpr (App fn1 args1), NeutralExpr (App fn2 args2) ->
      let a1 = NonEmptyArray.toArray args1
          a2 = NonEmptyArray.toArray args2
      in Array.length a1 == Array.length a2 && go fn1 fn2 && case a1, a2 of
        [ x1, y1 ], [ x2, y2 ] ->
          (go x1 x2 && go y1 y2) || (isEqAccessor fn1 && go x1 y2 && go y1 x2)
        _, _ -> Array.all (\(Tuple x y) -> go x y) (Array.zip a1 a2)
    NeutralExpr (Branch brs1 def1), NeutralExpr (Branch brs2 def2) ->
      let b1 = NonEmptyArray.toArray brs1
          b2 = NonEmptyArray.toArray brs2
      in Array.length b1 == Array.length b2
           && Array.all (\(Tuple (Pair c1 r1) (Pair c2 r2)) -> go c1 c2 && go r1 r2) (Array.zip b1 b2)
           && go def1 def2
    _, _ -> false
  isEqAccessor f = case stripCodegenWrappers f of
    NeutralExpr (Accessor _ (GetProp "eq")) -> true
    _ -> false

tryFoldBranch :: String -> Array { dictIdent :: Ident, worker :: EqWorkerEntry } -> NeutralExpr -> Maybe NeutralExpr
tryFoldBranch modNameStr workers e = case e of
  NeutralExpr (Branch cBrs _) ->
    Array.findMap (\entry -> do
      wBrs <- case stripCodegenWrappers entry.worker.body of
        NeutralExpr (Branch bs _) -> Just bs
        _ -> Nothing
      guard (NonEmptyArray.length wBrs == NonEmptyArray.length cBrs)
      Pair wC0 wA0 <- Just (NonEmptyArray.head wBrs)
      Pair cC0 cA0 <- Just (NonEmptyArray.head cBrs)
      Tuple wTag wSubj0 <- extractTagCtor wC0
      Tuple cTag lhs <- extractTagCtor cC0
      guard (wTag == cTag && localVarName wSubj0 == Just entry.worker.param0 && isPureScrutinee lhs)
      Tuple wTag1 wSubj1 <- extractTagCtor (firstConjunct wA0)
      Tuple cTag1 rhs <- extractTagCtor (firstConjunct cA0)
      guard (wTag1 == cTag1 && localVarName wSubj1 == Just entry.worker.param1 && isPureScrutinee rhs)
      guard (matchesEqTemplate modNameStr entry.worker lhs rhs entry.worker.body e)
      let dictRef = NeutralExpr (Var (Qualified Nothing entry.dictIdent))
          eqAcc = NeutralExpr (Accessor dictRef (GetProp "eq"))
          callExpr = NeutralExpr (App eqAcc (NonEmptyArray.cons' lhs [ rhs ]))
      pure (NeutralExpr (Typed Boolean callExpr))
    ) workers
  _ -> Nothing

foldInlinedEqBranches
  :: forall r
   . String
  -> Map String EqWorkerEntry
  -> Array { bindings :: Array (Tuple Ident NeutralExpr) | r }
  -> Array { bindings :: Array (Tuple Ident NeutralExpr) | r }
foldInlinedEqBranches modNameStr localEqWorkers groups =
  let
    rawIdentByFqn = Map.fromFoldable $ Array.concatMap (\g ->
      map (\(Tuple id@(Ident rawNm) _) -> Tuple (modNameStr <> "_" <> sanitizeIdent rawNm) id) g.bindings
    ) groups
    reflexiveEntries = Array.mapMaybe (\(Tuple dictFqn w) -> do
      guard w.reflexive
      dictIdent <- Map.lookup dictFqn rawIdentByFqn
      pure { dictIdent, worker: w }
    ) (Map.toUnfoldable localEqWorkers)
    rewriteExpr (NeutralExpr syn) =
      let rebuilt = NeutralExpr (map rewriteExpr syn)
      in fromMaybe rebuilt (tryFoldBranch modNameStr reflexiveEntries rebuilt)
  in if Array.null reflexiveEntries then groups
     else map (\g -> g
       { bindings = map (\(Tuple id@(Ident rawNm) expr) ->
           let fqn = modNameStr <> "_" <> sanitizeIdent rawNm
           in if Map.member fqn localEqWorkers then Tuple id expr
              else Tuple id (rewriteExpr expr)
         ) g.bindings
       }) groups
