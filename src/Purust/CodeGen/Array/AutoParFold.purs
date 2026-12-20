-- | Associative 32-bit Int fold matching and Rust combine closures for 2-tier CPU auto-parallelism.
module Purust.CodeGen.Array.AutoParFold
  ( FoldAssocOp(..)
  , matchAssocIntFold
  , foldAssocCombineRust
  ) where

import Prelude

import Data.Array.NonEmpty as NonEmptyArray
import Data.Maybe (Maybe(..), isJust)
import Data.Set as Set
import PureScript.Backend.Optimizer.CoreFn (ExprType(..), Literal(..))
import PureScript.Backend.Optimizer.Semantics (NeutralExpr(..))
import PureScript.Backend.Optimizer.Syntax (BackendOperator(..), BackendOperator2(..), BackendOperatorNum(..), BackendOperatorOrd(..), BackendSyntax(..), Pair(..))
import Purust.CodeGen.Ir.Int32 (exprSmallIntBound)
import Purust.CodeGen.TypeRepr (directCallName, freeVariables, localIdentOf, localVarName, stripCodegenWrappers)

data FoldAssocOp
  = FoldAddI32
  | FoldMulI32
  | FoldBitAndI32
  | FoldBitOrI32
  | FoldBitXorI32
  | FoldMinI32
  | FoldMaxI32

derive instance eqFoldAssocOp :: Eq FoldAssocOp

-- | Match associative 32-bit Int fold steps `op acc elemExpr` (or `op elemExpr acc`)
-- | where `accParam` does not appear free in `elemExpr`.
-- | Strictly excludes `Number` (`f64`) to preserve IEEE-754 non-associativity.
-- | `OpMultiply` is accepted only when `elemExpr` is proven within `[-2^21, 2^21]`
-- | so sequential JS `int_mul` matches exact associative 32-bit `wrapping_mul`.
matchAssocIntFold :: String -> String -> NeutralExpr -> Maybe { op :: FoldAssocOp, elemExpr :: NeutralExpr }
matchAssocIntFold currentMod accParam rawBody
  | accParam == "_" = Nothing
  | otherwise = go rawBody
  where
  splitSym a b =
    if localVarName a == Just accParam && not (Set.member accParam (freeVariables b)) then Just b
    else if localVarName b == Just accParam && not (Set.member accParam (freeVariables a)) then Just a
    else Nothing
  splitChain op op2 a b = case splitSym a b of
    Just elemExpr -> Just { op, elemExpr }
    Nothing ->
      if not (Set.member accParam (freeVariables b)) then
        case go a of
          Just m | m.op == op ->
            Just { op, elemExpr: NeutralExpr (Typed Int (NeutralExpr (PrimOp (Op2 op2 m.elemExpr b)))) }
          _ -> Nothing
      else if not (Set.member accParam (freeVariables a)) then
        case go b of
          Just m | m.op == op ->
            Just { op, elemExpr: NeutralExpr (Typed Int (NeutralExpr (PrimOp (Op2 op2 a m.elemExpr)))) }
          _ -> Nothing
      else Nothing
  go e = case stripCodegenWrappers e of
    NeutralExpr (PrimOp (Op2 op2@(OpIntNum OpAdd) a b)) -> splitChain FoldAddI32 op2 a b
    NeutralExpr (PrimOp (Op2 (OpIntNum OpMultiply) a b)) ->
      case splitSym a b of
        Just elemExpr | isJust (exprSmallIntBound elemExpr) -> Just { op: FoldMulI32, elemExpr }
        _ -> Nothing
    NeutralExpr (PrimOp (Op2 op2@OpIntBitAnd a b)) -> splitChain FoldBitAndI32 op2 a b
    NeutralExpr (PrimOp (Op2 op2@OpIntBitOr a b)) -> splitChain FoldBitOrI32 op2 a b
    NeutralExpr (PrimOp (Op2 op2@OpIntBitXor a b)) -> splitChain FoldBitXorI32 op2 a b
    NeutralExpr (App fn args) -> matchBitOrOrdCall fn (NonEmptyArray.toArray args)
    NeutralExpr (UncurriedApp fn args) -> matchBitOrOrdCall fn args
    NeutralExpr (Let mbId lvl val inner)
      | not (Set.member accParam (freeVariables val)) ->
          let nm = localIdentOf mbId lvl
          in if nm == accParam || nm == "_" then Nothing
             else map (\m -> m { elemExpr = NeutralExpr (Let mbId lvl val m.elemExpr) }) (go inner)
    NeutralExpr (Branch branches def) -> case NonEmptyArray.toArray branches of
      [ Pair cond arm ] -> matchMinMaxBranch cond arm def
      _ -> Nothing
    _ -> Nothing

  matchBitOrOrdCall fn args = case directCallName currentMod fn, args of
    Just "Data_Semiring_intAdd", [ a, b ] -> map (\elemExpr -> { op: FoldAddI32, elemExpr }) (splitSym a b)
    Just "Data_Int_Bits_and", [ a, b ] -> map (\elemExpr -> { op: FoldBitAndI32, elemExpr }) (splitSym a b)
    Just "Data_Int_Bits_or", [ a, b ] -> map (\elemExpr -> { op: FoldBitOrI32, elemExpr }) (splitSym a b)
    Just "Data_Int_Bits_xor", [ a, b ] -> map (\elemExpr -> { op: FoldBitXorI32, elemExpr }) (splitSym a b)
    Just "Data_Ord_min", [ dict, a, b ]
      | directCallName currentMod dict == Just "Data_Ord_ordInt" ->
          map (\elemExpr -> { op: FoldMinI32, elemExpr }) (splitSym a b)
    Just "Data_Ord_max", [ dict, a, b ]
      | directCallName currentMod dict == Just "Data_Ord_ordInt" ->
          map (\elemExpr -> { op: FoldMaxI32, elemExpr }) (splitSym a b)
    _, _ -> Nothing

  matchMinMaxBranch cond arm def = case stripCodegenWrappers cond of
    NeutralExpr (PrimOp (Op2 (OpIntOrd ordOp) lhs rhs)) ->
      let
        isAcc x = localVarName x == Just accParam
        checkWith other isLtLike accOnTrue =
          if Set.member accParam (freeVariables other) then Nothing
          else
            let op = if isLtLike == accOnTrue then FoldMinI32 else FoldMaxI32
            in Just { op, elemExpr: other }
        ltLike = ordOp == OpLt || ordOp == OpLte
        gtLike = ordOp == OpGt || ordOp == OpGte
      in
        if not (ltLike || gtLike) then Nothing
        else if isAcc lhs && isAcc arm && sameSimpleExpr rhs def then
          checkWith rhs ltLike true
        else if isAcc lhs && isAcc def && sameSimpleExpr rhs arm then
          checkWith rhs ltLike false
        else if isAcc rhs && isAcc arm && sameSimpleExpr lhs def then
          checkWith lhs gtLike true
        else if isAcc rhs && isAcc def && sameSimpleExpr lhs arm then
          checkWith lhs gtLike false
        else Nothing
    _ -> Nothing

  sameSimpleExpr x y = case stripCodegenWrappers x, stripCodegenWrappers y of
    NeutralExpr (Local _ _), NeutralExpr (Local _ _) -> localVarName x == localVarName y
    NeutralExpr (Lit (LitInt a)), NeutralExpr (Lit (LitInt b)) -> a == b
    _, _ -> false

foldAssocCombineRust :: FoldAssocOp -> String
foldAssocCombineRust = case _ of
  FoldAddI32 -> "|__pa: i32, __pb: i32| __pa.wrapping_add(__pb)"
  FoldMulI32 -> "|__pa: i32, __pb: i32| __pa.wrapping_mul(__pb)"
  FoldBitAndI32 -> "|__pa: i32, __pb: i32| __pa & __pb"
  FoldBitOrI32 -> "|__pa: i32, __pb: i32| __pa | __pb"
  FoldBitXorI32 -> "|__pa: i32, __pb: i32| __pa ^ __pb"
  FoldMinI32 -> "|__pa: i32, __pb: i32| __pa.min(__pb)"
  FoldMaxI32 -> "|__pa: i32, __pb: i32| __pa.max(__pb)"
