-- | Exact 32-bit PureScript Int range analysis, power-of-two masks, and native i32 expression checks.
module Purust.CodeGen.Ir.Int32
  ( literalPowerOfTwoMask
  , literalPositiveInt32
  , maxExactMulSmallBound
  , exprSmallIntBound
  , exprSmallIntBoundWith
  , isExactInt32Mul
  , isExactInt32MulWith
  , isLargeIntMulLiteral
  , hasDirectUncurriedVarCall
  , extractUncurriedAbs
  , flattenLambda
  , paramName
  , bodyUsesInt32Ops
  , varsUsedInInt32Ops
  , unsafeInt32Vars
  , bodyTooLargeOrNestedForInt32
  , isNativeInt32Expr
  , isNativeInt32ExprWith
  ) where

import Prelude
import Data.Array as Array
import Data.Array.NonEmpty as NonEmptyArray
import Data.Maybe (Maybe(..), isJust)
import Data.Newtype (unwrap)
import Data.Set as Set
import Data.Tuple (Tuple(..))
import PureScript.Backend.Optimizer.CoreFn (Ident(..), Literal(..), Prop(..), ProperName(..))
import PureScript.Backend.Optimizer.Semantics (NeutralExpr(..))
import PureScript.Backend.Optimizer.Syntax (BackendAccessor(..), BackendOperator(..), BackendOperator1(..), BackendOperator2(..), BackendOperatorNum(..), BackendSyntax(..), Level, Pair(..))
import PureScript.Backend.Optimizer.Syntax as Syn
import Purust.CodeGen.TypeRepr (directCallName, exprChildren, freeVariables, isEffectNode, localVarName, sanitizeIdent, stripCodegenWrappers)

literalPowerOfTwoMask :: NeutralExpr -> Maybe Int
literalPowerOfTwoMask expr = case stripCodegenWrappers expr of
  NeutralExpr (Lit (LitInt k)) -> go k 0
  _ -> Nothing
  where
  go n mask
    | n == 1 = Just mask
    | n <= 0 = Nothing
    | n `mod` 2 /= 0 = Nothing
    | otherwise = go (n `div` 2) (mask * 2 + 1)

-- Positive 32-bit Int literal: Euclidean mod `a.rem_euclid(k)` never overflows or panics.
literalPositiveInt32 :: NeutralExpr -> Maybe Int
literalPositiveInt32 expr = case stripCodegenWrappers expr of
  NeutralExpr (Lit (LitInt k)) | k >= 1 && k <= top -> Just k
  _ -> Nothing

-- When one operand of `OpIntMul` is statically bounded in `[-2^21, 2^21]`,
-- multiplying it by any 32-bit signed `Int` stays within `±2^52 < 2^53`,
-- so IEEE-754 f64 multiplication has zero rounding and JS `(a * b) | 0`
-- is bit-exact with `((a as i32).wrapping_mul(b as i32)) as i64`.
maxExactMulSmallBound :: Int
maxExactMulSmallBound = 2097152

exprSmallIntBound :: NeutralExpr -> Maybe Int
exprSmallIntBound = exprSmallIntBoundWith Set.empty Set.empty

exprSmallIntBoundWith :: Set.Set String -> Set.Set String -> NeutralExpr -> Maybe Int
exprSmallIntBoundWith smallVars smallMaybeVars expr = case stripCodegenWrappers expr of
  NeutralExpr (Fail _) -> Just 0
  NeutralExpr (Local _ _)
    | Just nm <- localVarName expr
    , Set.member nm smallVars -> Just maxExactMulSmallBound
  NeutralExpr (Accessor base (GetCtorField _ _ (ProperName "Maybe") (Ident "Just") _ 0))
    | Just nm <- localVarName base
    , Set.member nm smallMaybeVars -> Just maxExactMulSmallBound
  NeutralExpr (Lit (LitInt k))
    | k >= -2097152 && k <= 2097152 -> Just (if k < 0 then negate k else k)
  NeutralExpr (PrimOp (Op1 OpIntNegate a)) -> exprSmallIntBoundWith smallVars smallMaybeVars a
  NeutralExpr (PrimOp (Op2 OpIntBitAnd a b)) ->
    let nonNegMask e = case stripCodegenWrappers e of
          NeutralExpr (Lit (LitInt k)) | k >= 0 && k <= maxExactMulSmallBound -> Just k
          _ -> Nothing
    in case nonNegMask a of
         Just k -> Just k
         Nothing -> nonNegMask b
  NeutralExpr (PrimOp (Op2 (OpIntNum OpMod) _ b)) -> case stripCodegenWrappers b of
    NeutralExpr (Lit (LitInt k)) | k >= 1 && k <= maxExactMulSmallBound -> Just (k - 1)
    _ -> Nothing
  NeutralExpr (PrimOp (Op2 (OpIntNum OpAdd) a b)) -> do
    ba <- exprSmallIntBoundWith smallVars smallMaybeVars a
    bb <- exprSmallIntBoundWith smallVars smallMaybeVars b
    if ba + bb <= maxExactMulSmallBound then Just (ba + bb) else Nothing
  NeutralExpr (PrimOp (Op2 (OpIntNum OpSubtract) a b)) -> do
    ba <- exprSmallIntBoundWith smallVars smallMaybeVars a
    bb <- exprSmallIntBoundWith smallVars smallMaybeVars b
    if ba + bb <= maxExactMulSmallBound then Just (ba + bb) else Nothing
  NeutralExpr (Branch branches def) -> do
    bd <- exprSmallIntBoundWith smallVars smallMaybeVars def
    Array.foldM (\acc (Pair _ b) -> map (\bb -> if bb > acc then bb else acc) (exprSmallIntBoundWith smallVars smallMaybeVars b)) bd (NonEmptyArray.toArray branches)
  _ -> Nothing

isExactInt32Mul :: NeutralExpr -> NeutralExpr -> Boolean
isExactInt32Mul a b = isJust (exprSmallIntBound a) || isJust (exprSmallIntBound b)

isExactInt32MulWith :: Set.Set String -> Set.Set String -> NeutralExpr -> NeutralExpr -> Boolean
isExactInt32MulWith sv smv a b =
  isJust (exprSmallIntBoundWith sv smv a) || isJust (exprSmallIntBoundWith sv smv b)

isLargeIntMulLiteral :: NeutralExpr -> Boolean
isLargeIntMulLiteral e = case stripCodegenWrappers e of
  NeutralExpr (Lit (LitInt k)) -> k > 16777216 || k < -16777216
  _ -> false

hasDirectUncurriedVarCall :: String -> Int -> NeutralExpr -> Boolean
hasDirectUncurriedVarCall target arity = go
  where
  go e = case stripCodegenWrappers e of
    NeutralExpr (UncurriedApp fn args)
      | localVarName fn == Just target && Array.length args == arity -> true
    _ -> Array.any go (exprChildren e)

extractUncurriedAbs :: NeutralExpr -> Maybe (Tuple (Array (Tuple (Maybe Ident) Level)) NeutralExpr)
extractUncurriedAbs expr = case stripCodegenWrappers expr of
  NeutralExpr (UncurriedAbs params body) -> Just (Tuple params body)
  _ -> Nothing

-- Collect the parameter names of a (possibly curried) lambda, with its
-- innermost body. Uncurried binder groups flatten the same way.
flattenLambda :: NeutralExpr -> Maybe (Tuple (Array String) NeutralExpr)
flattenLambda expr = case stripCodegenWrappers expr of
  NeutralExpr (Abs params inner) -> case flattenLambda inner of
    Just (Tuple names body) -> Just (Tuple (map paramName (NonEmptyArray.toArray params) <> names) body)
    Nothing -> Nothing
  NeutralExpr (UncurriedAbs params inner) -> case flattenLambda inner of
    Just (Tuple names body) -> Just (Tuple (map paramName params <> names) body)
    Nothing -> Nothing
  other -> Just (Tuple [] other)

paramName :: Tuple (Maybe Ident) Level -> String
paramName (Tuple mbId _) = case mbId of
  Just (Ident n) -> sanitizeIdent n
  Nothing -> ""

bodyUsesInt32Ops :: String -> NeutralExpr -> Boolean
bodyUsesInt32Ops currentMod = go
  where
  go expr@(NeutralExpr syn) = case syn of
    PrimOp (Op1 OpIntNegate _) -> true
    PrimOp (Op1 OpIntBitNot _) -> true
    PrimOp (Op2 (OpIntNum OpAdd) _ _) -> true
    PrimOp (Op2 (OpIntNum OpSubtract) _ _) -> true
    PrimOp (Op2 (OpIntNum OpMultiply) a b) | isExactInt32Mul a b -> true
    PrimOp (Op2 OpIntBitAnd _ _) -> true
    PrimOp (Op2 OpIntBitOr _ _) -> true
    PrimOp (Op2 OpIntBitXor _ _) -> true
    PrimOp (Op2 OpIntBitShiftLeft _ _) -> true
    PrimOp (Op2 OpIntBitShiftRight _ _) -> true
    PrimOp (Op2 OpIntBitZeroFillShiftRight _ _) -> true
    PrimOp (Op2 (OpIntOrd _) _ _) -> true
    PrimOp (Op2 OpArrayIndex _ _) -> true
    UncurriedApp producer _ | directCallName currentMod producer == Just "Data_Array_unsafeIndexImpl" -> true
    _ -> Array.any go (exprChildren expr)

varsUsedInInt32Ops :: String -> NeutralExpr -> Set.Set String
varsUsedInInt32Ops currentMod = go
  where
  go expr@(NeutralExpr syn) = case syn of
    PrimOp (Op1 OpIntNegate a) -> freeVariables a
    PrimOp (Op1 OpIntBitNot a) -> freeVariables a
    PrimOp (Op2 (OpIntNum OpAdd) a b) -> Set.union (freeVariables a) (freeVariables b)
    PrimOp (Op2 (OpIntNum OpSubtract) a b) -> Set.union (freeVariables a) (freeVariables b)
    PrimOp (Op2 (OpIntNum OpMultiply) a b) | isExactInt32Mul a b -> Set.union (freeVariables a) (freeVariables b)
    PrimOp (Op2 (OpIntNum OpMod) a b) | isJust (literalPositiveInt32 b) -> Set.union (freeVariables a) (freeVariables b)
    PrimOp (Op2 OpIntBitAnd a b) -> Set.union (freeVariables a) (freeVariables b)
    PrimOp (Op2 OpIntBitOr a b) -> Set.union (freeVariables a) (freeVariables b)
    PrimOp (Op2 OpIntBitXor a b) -> Set.union (freeVariables a) (freeVariables b)
    PrimOp (Op2 OpIntBitShiftLeft a b) -> Set.union (freeVariables a) (freeVariables b)
    PrimOp (Op2 OpIntBitShiftRight a b) -> Set.union (freeVariables a) (freeVariables b)
    PrimOp (Op2 OpIntBitZeroFillShiftRight a b) -> Set.union (freeVariables a) (freeVariables b)
    PrimOp (Op2 (OpIntOrd _) a b) -> Set.union (freeVariables a) (freeVariables b)
    PrimOp (Op2 OpArrayIndex a b) -> Set.union (go a) (freeVariables b)
    UncurriedApp producer args | directCallName currentMod producer == Just "Data_Array_unsafeIndexImpl" ->
      Array.foldl (\acc a -> Set.union acc (freeVariables a)) Set.empty args
    Let mbId lvl val body ->
      let nm = case mbId of
            Just (Ident n) -> sanitizeIdent n
            Nothing -> "lvl_" <> show (unwrap lvl)
          bodyUsed = go body
          valUsed = if Set.member nm bodyUsed then Set.union (go val) (freeVariables val) else go val
      in Set.union valUsed (Set.delete nm bodyUsed)
    _ -> Array.foldl (\acc ch -> Set.union acc (go ch)) Set.empty (exprChildren expr)

-- Free variables that cross into a subexpression whose codegen drops `mbLoop`
-- or captures into a nested closure. Keeping those variables as `i64` guarantees
-- narrowed `i32` locals never escape the loop's `mbLoop` scope.
unsafeInt32Vars :: String -> String -> NeutralExpr -> Set.Set String
unsafeInt32Vars currentMod loopName = go
  where
  isInt32SafeCall fn = case directCallName currentMod fn of
    Just "Data_Array_unsafeIndexImpl" -> true
    Just "Data_String_CodeUnits__charAt" -> true
    Just "Data_String_CodeUnits_charAt" -> true
    Just "Data_String_CodeUnits__indexOf" -> true
    Just "Data_String_CodeUnits_indexOf" -> true
    Just "Data_String_CodeUnits__indexOfStartingAt" -> true
    Just "Data_String_CodeUnits_indexOf_prime" -> true
    Just "Data_String_CodeUnits__lastIndexOf" -> true
    Just "Data_String_CodeUnits_lastIndexOf" -> true
    Just "Data_String_CodeUnits__lastIndexOfStartingAt" -> true
    Just "Data_String_CodeUnits_lastIndexOf_prime" -> true
    Just "Data_String_CodeUnits_slice" -> true
    Just "Data_String_CodeUnits_take" -> true
    Just "Data_String_CodeUnits_drop" -> true
    Just "Data_String_CodeUnits_length" -> true
    Just "Data_Char_toCharCode" -> true
    Just "Data_Enum_fromEnum" -> true
    Just "Data_Enum_toEnum" -> true
    _ -> false
  go expr@(NeutralExpr syn) = case syn of
    Typed _ inner -> go inner
    Syn.TypeApp inner _ -> go inner
    Local _ _ -> Set.empty
    Lit (LitArray _) -> freeVariables expr
    Lit (LitRecord _) -> freeVariables expr
    Lit _ -> Set.empty
    Var _ -> Set.empty
    PrimOp (Op1 OpArrayLength a) -> freeVariables a
    PrimOp (Op1 _ a) -> go a
    PrimOp (Op2 _ a b) -> Set.union (go a) (go b)
    Branch branches def ->
      Array.foldl (\acc (Pair c b) -> Set.union acc (Set.union (go c) (go b))) (go def) (NonEmptyArray.toArray branches)
    Let _ _ val body ->
      if isEffectNode expr then freeVariables expr else Set.union (go val) (go body)
    App fn args ->
      if localVarName fn == Just loopName || directCallName currentMod fn == Just loopName || isInt32SafeCall fn
        then Array.foldl (\acc a -> Set.union acc (go a)) Set.empty (NonEmptyArray.toArray args)
        else freeVariables expr
    UncurriedApp fn args ->
      if localVarName fn == Just loopName || directCallName currentMod fn == Just loopName || isInt32SafeCall fn
        then Array.foldl (\acc a -> Set.union acc (go a)) Set.empty args
        else freeVariables expr
    Accessor base (GetIndex _) -> go base
    Accessor base (GetProp _) -> go base
    Accessor base (GetCtorField _ _ _ _ _ _) -> go base
    CtorSaturated _ _ _ _ fs -> Array.foldl (\acc (Tuple _ v) -> Set.union acc (go v)) Set.empty fs
    Update base props -> Array.foldl (\acc (Prop _ v) -> Set.union acc (go v)) (go base) props
    _ -> freeVariables expr

bodyTooLargeOrNestedForInt32 :: NeutralExpr -> Boolean
bodyTooLargeOrNestedForInt32 root = go 120 root < 0
  where
  go budget e
    | budget <= 0 = -1
    | otherwise = case unwrap e of
        LetRec _ _ _ -> -1
        Abs _ _ -> -1
        UncurriedAbs _ _ -> -1
        UncurriedEffectAbs _ _ -> -1
        _ -> Array.foldl (\b child -> if b < 0 then -1 else go b child) (budget - 1) (exprChildren e)

isNativeInt32Expr :: Set.Set String -> NeutralExpr -> Boolean
isNativeInt32Expr = isNativeInt32ExprWith Set.empty Set.empty

isNativeInt32ExprWith :: Set.Set String -> Set.Set String -> Set.Set String -> NeutralExpr -> Boolean
isNativeInt32ExprWith sv smv int32s e = case stripCodegenWrappers e of
  NeutralExpr (Fail _) -> true
  NeutralExpr (Local mbId lvl) ->
    let name = case mbId of
          Just (Ident n) -> sanitizeIdent n
          Nothing -> "lvl_" <> show (unwrap lvl)
    in Set.member name int32s
  NeutralExpr (Lit (LitInt i)) -> i >= bottom && i <= top
  NeutralExpr (PrimOp (Op1 OpIntNegate _)) -> true
  NeutralExpr (PrimOp (Op1 OpIntBitNot _)) -> true
  NeutralExpr (PrimOp (Op2 (OpIntNum OpAdd) _ _)) -> true
  NeutralExpr (PrimOp (Op2 (OpIntNum OpSubtract) _ _)) -> true
  NeutralExpr (PrimOp (Op2 (OpIntNum OpMultiply) a b)) | isExactInt32MulWith sv smv a b -> true
  NeutralExpr (PrimOp (Op2 (OpIntNum OpMod) _ b)) | isJust (literalPositiveInt32 b) -> true
  NeutralExpr (PrimOp (Op2 OpIntBitAnd _ _)) -> true
  NeutralExpr (PrimOp (Op2 OpIntBitOr _ _)) -> true
  NeutralExpr (PrimOp (Op2 OpIntBitXor _ _)) -> true
  NeutralExpr (PrimOp (Op2 OpIntBitShiftLeft _ _)) -> true
  NeutralExpr (PrimOp (Op2 OpIntBitShiftRight _ _)) -> true
  NeutralExpr (PrimOp (Op2 OpIntBitZeroFillShiftRight _ _)) -> true
  NeutralExpr (Branch branches def) ->
    Array.all (\(Pair _ b) -> isNativeInt32ExprWith sv smv int32s b) (NonEmptyArray.toArray branches) && isNativeInt32ExprWith sv smv int32s def
  _ -> false

-- The borrowed slice backing a loop's captured array, when an index read
-- targets exactly that variable.
