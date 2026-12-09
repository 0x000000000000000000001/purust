-- | Core BackendSyntax predicates, substitution, alpha-renaming, and free-variable utilities.
module Purust.CodeGen.IrCore
  ( printType
  , alwaysDiverges
  , hasTailSelfCall
  , applicationResultType
  , buildCallBindingGroupAt
  , shapeFunctionType
  , exprSizeWithin
  , alignDiscardedCallbackArgs
  , literalPowerOfTwoMask
  , literalPositiveInt32
  , maxExactMulSmallBound
  , exprSmallIntBound
  , isExactInt32Mul
  , isLargeIntMulLiteral
  , hasDirectUncurriedVarCall
  , extractUncurriedAbs
  , flattenLambda
  , paramName
  , bodyUsesInt32Ops
  , unsafeInt32Vars
  , bodyTooLargeOrNestedForInt32
  , isNativeInt32Expr
  , viewSliceOf
  , rangeApplication
  , isUnconvertedLocal
  , nullaryValue
  , annotateScopedResult
  , isMaybeNothing
  , extractPeekImplCall
  , extractPopImplCall
  , isMaybeTagTest
  , extractTryImplCall
  , isEitherTagTest
  , matchAltJoinBody
  , checkAltJoinTree
  , extractStateValueBody
  , isSTType
  , isClassDictType
  , isPureClosedExpr
  , shouldUseStackStr
  , matchBalancedSlabCall
  , isKnownMonadRec
  , directSelfCallsOnly
  , keyOrdValueCmpBody
  , keyOrdTupleRefCmpBody
  , emitStackTupleKeyPart
  , replaceIdentifier
  , containsIdentifier
  , printAST
  , inferTypeExpr
  , dedupArgs
  , isStateIdAppExpr
  , allDirectRecPropsValid
  , eqPureKeyExpr
  , matchIntRefRead
  , collectAppSpine
  , matchLinearLetUpdate
  , isStackMod
  , stackUpdateHasSame
  , stackUpdateFreeVars
  , boxedTyForUnboxed
  , unboxRet
  , refinedRetMatchesUnboxed
  , varUsedOnlyAsOrdTupleIntIntKey
  , shadowReuseVars
  , isDeadPureNullary
  , substLocalVar
  ) where

import Prelude
import Control.Alternative (guard)
import PureScript.Backend.Optimizer.Syntax (BackendSyntax(..), BackendAccessor(..), BackendOperator(..), BackendOperator1(..), BackendOperator2(..), BackendOperatorNum(..), BackendEffect(..), Pair(..), Level)
import PureScript.Backend.Optimizer.Syntax as Syn
import PureScript.Backend.Optimizer.Semantics (NeutralExpr(..))
import Purust.CodeGen.Prelude (maxNativeFunctionArity)
import Purust.DataLayout (ValueEnums)
import Purust.BalancedLoop (BalancedSlabPair)
import Purust.MapIntrinsics (KeyOrd(..), MapCall(..))
import Purust.MapIntrinsics as MapIntrinsics
import PureScript.Backend.Optimizer.CoreFn (ExprType(..), Ident(..), Literal(..), ModuleName(..), ProperName(..), Prop(..), Qualified(..))
import PureScript.Backend.Optimizer.CoreFn as CoreFn
import Data.String as String
import Data.String.CodeUnits as SCU
import Data.Array as Array
import Data.Array.NonEmpty as NonEmptyArray
import Data.Traversable (traverse)
import Data.Newtype (unwrap)
import Data.Tuple (Tuple(..))
import Data.Set (Set)
import Data.Set as Set
import Data.Map (Map)
import Data.Map as Map
import Data.String.Pattern (Pattern(..), Replacement(..))
import Data.Maybe (Maybe(..), fromMaybe, isJust, isNothing)
import Purust.CodeGen.Types (LinearLoopMapKind(..), LinearLoopMapInfo, StackAdtSpec, StackListUpdate(..), UnboxedRetKind(..), ReuseContext, LoopContext, ArrayView, ArrayIntrinsic(..))
import Purust.CodeGen.TypeRepr (unwrapType, codegenExprTypeWithValueEnums, exprMentionsVar, boxUnbox, extractAllArgTypes, extractFinalRetType, getTyPrefix, uncurriedFnArity, exprChildren, stripCodegenWrappers, directCallName, isEffectNode, inlineJoinThunk, extractDirectAbsParams, arrayIntrinsicCall, localVarName, extractFoldStep2, freeVariables, getArity, fieldBase, sanitizeIdent, strVarIsBorrowSafe)

printType :: ExprType -> String
printType (Func _ _) = "Func"
printType (ForAll _ t) = "ForAll(" <> printType t <> ")"
printType (ConstrainedType _ t) = "ConstrainedType(" <> printType t <> ")"
printType (CoreFn.TypeApp a _) = "TypeApp(" <> printType a <> ", [...])"
printType (TypeVar _) = "TypeVar"
printType (Int) = "Int"
printType (Boolean) = "Boolean"
printType Any = "Any"
printType _ = "Other"

alwaysDiverges :: NeutralExpr -> Boolean
alwaysDiverges (NeutralExpr syn) = case syn of
  Fail _ -> true
  Typed _ inner -> alwaysDiverges inner
  Syn.TypeApp inner _ -> alwaysDiverges inner
  Let _ _ _ body -> alwaysDiverges body
  LetRec _ _ body -> alwaysDiverges body
  Branch branches def ->
    alwaysDiverges def && Array.all (\(Pair _ b) -> alwaysDiverges b) (NonEmptyArray.toArray branches)
  _ -> false

hasTailSelfCall :: String -> Maybe LoopContext -> NeutralExpr -> Boolean
hasTailSelfCall currentMod mbLoop = go
  where
  callee (NeutralExpr (Typed _ inner)) = callee inner
  callee (NeutralExpr (Syn.TypeApp inner _)) = callee inner
  callee (NeutralExpr (Var qualified@(Qualified _ (Ident name)))) =
    Just (getTyPrefix currentMod qualified <> sanitizeIdent name)
  callee (NeutralExpr (Local (Just (Ident name)) _)) = Just (sanitizeIdent name)
  callee _ = Nothing

  go (NeutralExpr syntax) = case syntax of
    Typed _ inner -> go inner
    Syn.TypeApp inner _ -> go inner
    EffectDefer inner -> go inner
    EffectBind _ _ _ body -> go body
    Let _ _ _ body -> go body
    LetRec _ _ body -> go body
    Branch branches fallback -> go fallback || Array.any (\(Pair _ body) -> go body) (NonEmptyArray.toArray branches)
    PrimOp (Op2 OpBooleanAnd _ rhs) -> go rhs
    PrimOp (Op2 OpBooleanOr _ rhs) -> go rhs
    App fn args -> case mbLoop, callee fn of
      Just loop, Just name -> loop.tco && name == loop.name && NonEmptyArray.length args == Array.length loop.params
      _, _ -> false
    UncurriedApp fn args -> case mbLoop, callee fn of
      Just loop, Just name -> loop.tco && name == loop.name && Array.length args == Array.length loop.params
      _, _ -> false
    _ -> false

-- A single App can supply parameters of both a function and its result.
applicationResultType :: Int -> ExprType -> ExprType
applicationResultType 0 ty = ty
applicationResultType count ty = case unwrapType ty of
  Func args result ->
    if count < Array.length args then Func (Array.drop count args) result
    else applicationResultType (count - Array.length args) result
  _ -> Any

-- Apply an already-emitted function value to a binding's remaining
-- parameters, boxing every argument to the expected type. Call sites use this
-- instead of building a `FuncN::Shared(Rc::new(...))` closure and applying it
-- immediately, which allocated on every call.
buildCallBindingGroupAt :: Map.Map String String -> ValueEnums -> Map.Map String (Array (Tuple String ExprType)) -> String -> Array (Tuple ExprType String) -> ExprType -> String -> Int -> Tuple ExprType String
buildCallBindingGroupAt renames valueEnums globalClassFields currentMod argsCodeAndType = go
  where
  go accTy accCode idx = if idx >= Array.length argsCodeAndType then Tuple accTy accCode else
    case unwrapType accTy of
      Func argTys retTy ->
        let arity = Array.length argTys
        in if arity > 0 && arity <= maxNativeFunctionArity then
             let availableArgsCount = Array.length argsCodeAndType - idx
             in if availableArgsCount >= arity then
                  let passedArgs = Array.slice idx (idx + arity) argsCodeAndType
                      boxedArgs = Array.mapWithIndex (\i (Tuple argTy argCode) ->
                          let expectedTy = fromMaybe Any (Array.index argTys i)
                          in boxUnbox renames valueEnums globalClassFields currentMod expectedTy argTy argCode
                        ) passedArgs
                      nextCode = "(" <> accCode <> ").invoke(" <> String.joinWith ", " boxedArgs <> ")"
                  in go retTy nextCode (idx + arity)
                else
                  let (Tuple argTy argCode) = fromMaybe (Tuple Any "") (Array.index argsCodeAndType idx)
                  in go Any ("(" <> accCode <> ").call_func1(" <> boxUnbox renames valueEnums globalClassFields currentMod Any argTy argCode <> ")") (idx + 1)
           else
             let (Tuple argTy argCode) = fromMaybe (Tuple Any "") (Array.index argsCodeAndType idx)
             in go Any ("(" <> accCode <> ").call_func1(" <> boxUnbox renames valueEnums globalClassFields currentMod Any argTy argCode <> ")") (idx + 1)
      _ ->
        let (Tuple argTy argCode) = fromMaybe (Tuple Any "") (Array.index argsCodeAndType idx)
        in go Any ("(" <> accCode <> ").call_func1(" <> boxUnbox renames valueEnums globalClassFields currentMod Any argTy argCode <> ")") (idx + 1)

-- Rebuild the function type a body expression actually returns: nested
-- lambdas keep their curried grouping, while a direct accessor or global keeps
-- the flat remaining signature.
shapeFunctionType :: String -> Map.Map String ExprType -> Map.Map String (Array (Tuple String ExprType)) -> Map.Map String ExprType -> ExprType -> NeutralExpr -> ExprType
shapeFunctionType modNameStr aritiesMap globalClassFields bound = go
  where
  go currentTy expr = case expr of
    NeutralExpr (Typed _ _) -> inferTypeExpr modNameStr aritiesMap globalClassFields bound expr
    NeutralExpr (Syn.TypeApp _ _) -> inferTypeExpr modNameStr aritiesMap globalClassFields bound expr
    NeutralExpr (Abs params body) ->
      let
        expectedArgs = extractAllArgTypes currentTy
        arity = NonEmptyArray.length params
        paramTys = Array.take arity expectedArgs
        restArgs = Array.drop arity expectedArgs
        retTy = extractFinalRetType currentTy
        bodyExpectedTy = if Array.length restArgs > 0 then Func restArgs retTy else retTy
      in Func paramTys (go bodyExpectedTy body)
    NeutralExpr (UncurriedAbs params body) ->
      let
        expectedArgs = extractAllArgTypes currentTy
        arity = Array.length params
        paramTys = Array.take arity expectedArgs
        restArgs = Array.drop arity expectedArgs
        retTy = extractFinalRetType currentTy
        bodyExpectedTy = if Array.length restArgs > 0 then Func restArgs retTy else retTy
      in Func paramTys (go bodyExpectedTy body)
    _ -> currentTy

exprSizeWithin :: Int -> NeutralExpr -> Boolean
exprSizeWithin limit root = go limit root >= 0
  where
  go rem e@(NeutralExpr syn)
    | rem < 0 = -1
    | otherwise = case syn of
        Typed _ inner -> go rem inner
        Syn.TypeApp inner _ -> go rem inner
        _ -> Array.foldl (\r child -> if r < 0 then -1 else go r child) (rem - 1) (exprChildren e)

-- A discarded callback argument needs no representation conversion. Its
-- incoming ABI is known at the call boundary even when optimization retained
-- an older parameter annotation on a constant function such as void's mapper.
alignDiscardedCallbackArgs :: ExprType -> ExprType -> NeutralExpr -> NeutralExpr
alignDiscardedCallbackArgs expected actual expr =
  let
    strip (NeutralExpr (Typed _ wrapped)) = strip wrapped
    strip (NeutralExpr (Syn.TypeApp wrapped _)) = strip wrapped
    strip other = other
    inner = strip expr
    isFuncTy t = case unwrapType t of
      Func _ _ -> true
      _ -> false
    align params body = case unwrapType expected, unwrapType actual of
      Func expectedArgs expectedRet, Func actualArgs result
        | Array.length expectedArgs == Array.length params
        , Array.length actualArgs == Array.length params ->
            let
              used = freeVariables body
              names = map (\(Tuple mbId level) -> case mbId of
                Just (Ident name) -> sanitizeIdent name
                Nothing -> "lvl_" <> show (unwrap level)) params
              args = Array.mapWithIndex (\i name ->
                if Set.member name used then fromMaybe Any (Array.index actualArgs i)
                else fromMaybe Any (Array.index expectedArgs i)) names
              newRet = if not (isFuncTy expectedRet) && not (isFuncTy result) then expectedRet else result
            in if args == actualArgs && newRet == result then expr else NeutralExpr (Typed (Func args newRet) inner)
      _, _ -> expr
  in case inner of
    NeutralExpr (Abs params body) -> align (NonEmptyArray.toArray params) body
    NeutralExpr (UncurriedAbs params body) -> align params body
    _ -> expr

-- A literal positive power of two divides like a low-bit mask.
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
exprSmallIntBound expr = case stripCodegenWrappers expr of
  NeutralExpr (Lit (LitInt k))
    | k >= -2097152 && k <= 2097152 -> Just (if k < 0 then negate k else k)
  NeutralExpr (PrimOp (Op1 OpIntNegate a)) -> exprSmallIntBound a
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
    ba <- exprSmallIntBound a
    bb <- exprSmallIntBound b
    if ba + bb <= maxExactMulSmallBound then Just (ba + bb) else Nothing
  NeutralExpr (PrimOp (Op2 (OpIntNum OpSubtract) a b)) -> do
    ba <- exprSmallIntBound a
    bb <- exprSmallIntBound b
    if ba + bb <= maxExactMulSmallBound then Just (ba + bb) else Nothing
  NeutralExpr (Branch branches def) -> do
    bd <- exprSmallIntBound def
    Array.foldM (\acc (Pair _ b) -> map (\bb -> if bb > acc then bb else acc) (exprSmallIntBound b)) bd (NonEmptyArray.toArray branches)
  _ -> Nothing

isExactInt32Mul :: NeutralExpr -> NeutralExpr -> Boolean
isExactInt32Mul a b = isJust (exprSmallIntBound a) || isJust (exprSmallIntBound b)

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

-- Free variables that cross into a subexpression whose codegen drops `mbLoop`
-- or captures into a nested closure. Keeping those variables as `i64` guarantees
-- narrowed `i32` locals never escape the loop's `mbLoop` scope.
unsafeInt32Vars :: String -> String -> NeutralExpr -> Set.Set String
unsafeInt32Vars currentMod loopName = go
  where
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
      if localVarName fn == Just loopName || directCallName currentMod fn == Just loopName
        then Array.foldl (\acc a -> Set.union acc (go a)) Set.empty (NonEmptyArray.toArray args)
        else freeVariables expr
    UncurriedApp fn args ->
      if localVarName fn == Just loopName || directCallName currentMod fn == Just loopName
         || directCallName currentMod fn == Just "Data_Array_unsafeIndexImpl"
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
isNativeInt32Expr int32s e = case stripCodegenWrappers e of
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
  NeutralExpr (PrimOp (Op2 (OpIntNum OpMultiply) a b)) | isExactInt32Mul a b -> true
  NeutralExpr (PrimOp (Op2 (OpIntNum OpMod) _ b)) | isJust (literalPositiveInt32 b) -> true
  NeutralExpr (PrimOp (Op2 OpIntBitAnd _ _)) -> true
  NeutralExpr (PrimOp (Op2 OpIntBitOr _ _)) -> true
  NeutralExpr (PrimOp (Op2 OpIntBitXor _ _)) -> true
  NeutralExpr (PrimOp (Op2 OpIntBitShiftLeft _ _)) -> true
  NeutralExpr (PrimOp (Op2 OpIntBitShiftRight _ _)) -> true
  NeutralExpr (PrimOp (Op2 OpIntBitZeroFillShiftRight _ _)) -> true
  NeutralExpr (Branch branches def) ->
    Array.all (\(Pair _ b) -> isNativeInt32Expr int32s b) (NonEmptyArray.toArray branches) && isNativeInt32Expr int32s def
  _ -> false

-- The borrowed slice backing a loop's captured array, when an index read
-- targets exactly that variable.
viewSliceOf :: Maybe LoopContext -> NeutralExpr -> Maybe ArrayView
viewSliceOf mbLoop e = case mbLoop >>= _.view, stripCodegenWrappers e of
  Just view, NeutralExpr (Local (Just (Ident name)) _) | sanitizeIdent name == view.source -> Just view
  _, _ -> Nothing

-- Bounds of a direct rangeImpl application.
rangeApplication :: String -> NeutralExpr -> Maybe (Tuple NeutralExpr NeutralExpr)
rangeApplication currentMod e = case stripCodegenWrappers e of
  NeutralExpr (UncurriedApp producer args)
    | Just "Data_Array_rangeImpl" <- directCallName currentMod producer -> case args of
        [ startArg, endArg ] -> Just (Tuple startArg endArg)
        _ -> Nothing
  _ -> Nothing

isUnconvertedLocal :: (NeutralExpr -> String) -> NeutralExpr -> Boolean
isUnconvertedLocal operandType = go
  where
  representation = operandType
  go (NeutralExpr (Local _ _)) = true
  go wrapped@(NeutralExpr (Typed _ inner)) =
    if representation wrapped == representation inner then go inner else false
  go (NeutralExpr (Syn.TypeApp inner _)) = go inner
  go _ = false

-- Syntax proves that the value has no payload or deferred computation. Native
-- representation checks exclude value enums and wrappers requiring conversion.
nullaryValue :: ValueEnums -> String -> Map String ExprType -> Map String (Array (Tuple String ExprType)) -> Map String ExprType -> NeutralExpr -> Maybe { key :: String, ty :: ExprType }
nullaryValue valueEnums currentMod aritiesMap globalClassFields bound expr = do
  key <- identify expr
  pure { key, ty: inferTypeExpr currentMod aritiesMap globalClassFields bound expr }
  where
  representation value = codegenExprTypeWithValueEnums valueEnums currentMod false
    (inferTypeExpr currentMod aritiesMap globalClassFields bound value)
  identify wrapped@(NeutralExpr (Typed _ inner))
    | representation wrapped == representation inner = identify inner
  identify (NeutralExpr (Syn.TypeApp inner _)) = identify inner
  identify value@(NeutralExpr (CtorSaturated _ _ _ (Ident ctor) fields))
    | Array.null fields
    , native <- representation value
    , String.indexOf (Pattern "std::rc::Rc<") native == Just 0 = Just (native <> "::" <> ctor)
  identify value@(NeutralExpr (CtorDef _ _ (Ident ctor) fields))
    | Array.null fields
    , native <- representation value
    , String.indexOf (Pattern "std::rc::Rc<") native == Just 0 = Just (native <> "::" <> ctor)
  identify _ = Nothing

-- A scope returns its body. Keep the surrounding TAST result type on that
-- return path when optimization leaves an obsolete annotation inside it;
-- annotating its bound values would instead change their independent types.
annotateScopedResult :: ExprType -> NeutralExpr -> NeutralExpr
annotateScopedResult ty expr@(NeutralExpr syn) = case syn of
  Let ident level value body -> NeutralExpr (Let ident level value (annotateScopedResult ty body))
  LetRec level bindings body -> NeutralExpr (LetRec level bindings (annotateScopedResult ty body))
  Typed _ inner -> annotateScopedResult ty inner
  Syn.TypeApp inner argument -> NeutralExpr (Syn.TypeApp (annotateScopedResult ty inner) argument)
  _ -> NeutralExpr (Typed ty expr)

isMaybeNothing :: String -> NeutralExpr -> Boolean
isMaybeNothing currentMod expr = case stripCodegenWrappers expr of
  NeutralExpr (CtorSaturated _ _ (ProperName "Maybe") (Ident "Nothing") []) -> true
  _ -> directCallName currentMod expr == Just "Data_Maybe_Nothing"

extractPeekImplCall :: String -> NeutralExpr -> Maybe { idx :: NeutralExpr, arr :: NeutralExpr }
extractPeekImplCall currentMod expr = case stripCodegenWrappers expr of
  NeutralExpr (UncurriedEffectApp fn [ justArg, nothingArg, idx, arr ])
    | directCallName currentMod fn == Just "Data_Array_ST_peekImpl"
    , directCallName currentMod justArg == Just "Data_Maybe_Just"
    , isMaybeNothing currentMod nothingArg ->
        Just { idx, arr }
  NeutralExpr (App fn args)
    | directCallName currentMod fn == Just "Data_Array_ST_peek"
    , [ idx, arr ] <- NonEmptyArray.toArray args ->
        Just { idx, arr }
  _ -> Nothing

extractPopImplCall :: String -> NeutralExpr -> Maybe { arr :: NeutralExpr }
extractPopImplCall currentMod expr = case stripCodegenWrappers expr of
  NeutralExpr (UncurriedEffectApp fn [ justArg, nothingArg, arr ])
    | directCallName currentMod fn == Just "Data_Array_ST_popImpl"
    , directCallName currentMod justArg == Just "Data_Maybe_Just"
    , isMaybeNothing currentMod nothingArg ->
        Just { arr }
  NeutralExpr (App fn args)
    | directCallName currentMod fn == Just "Data_Array_ST_pop"
    , [ arr ] <- NonEmptyArray.toArray args ->
        Just { arr }
  _ -> Nothing

isMaybeTagTest :: String -> String -> NeutralExpr -> Boolean
isMaybeTagTest expectedCtor varName cond = case stripCodegenWrappers cond of
  NeutralExpr (PrimOp (Op1 (OpIsTag (Qualified _ (Ident ctor))) base)) ->
    ctor == expectedCtor && localVarName base == Just varName
  _ -> false

extractTryImplCall :: String -> NeutralExpr -> Maybe NeutralExpr
extractTryImplCall currentMod expr = case stripCodegenWrappers expr of
  NeutralExpr (App fn args)
    | directCallName currentMod fn == Just "Effect_Exception_try"
    , [ action ] <- NonEmptyArray.toArray args -> Just action
  NeutralExpr (UncurriedApp fn [ action ])
    | directCallName currentMod fn == Just "Effect_Exception_try" -> Just action
  _ -> Nothing

isEitherTagTest :: String -> String -> NeutralExpr -> Boolean
isEitherTagTest ctorNm bName cond = case stripCodegenWrappers cond of
  NeutralExpr (PrimOp (Op1 (OpIsTag (Qualified (Just (ModuleName "Data.Either")) (Ident cn))) subj)) ->
    sanitizeIdent cn == ctorNm && localVarName subj == Just bName
  _ -> false

matchAltJoinBody :: String -> String -> NeutralExpr -> Maybe { okCtor :: String, failCtor :: String, fb :: NeutralExpr }
matchAltJoinBody currentMod name body = case stripCodegenWrappers body of
  NeutralExpr (Branch branches def) ->
    let
      modOf mbM = case mbM of
        Just (ModuleName mn) -> String.replaceAll (Pattern ".") (Replacement "_") mn
        Nothing -> currentMod
      isTag m c cond = case stripCodegenWrappers cond of
        NeutralExpr (PrimOp (Op1 (OpIsTag (Qualified mbM (Ident cn))) subj)) ->
          modOf mbM == m && sanitizeIdent cn == c && localVarName subj == Just name
        _ -> false
      isFail e = case stripCodegenWrappers e of
        NeutralExpr (Fail _) -> true
        _ -> false
      isOkIdentity m okC arm =
        localVarName arm == Just name || case stripCodegenWrappers arm of
          NeutralExpr (CtorSaturated (Qualified mbM _) _ _ (Ident cn) [ Tuple _ inner ])
            | modOf mbM == m && sanitizeIdent cn == okC -> case stripCodegenWrappers inner of
                NeutralExpr (Accessor subj (GetCtorField _ _ _ (Ident cn2) _ 0)) ->
                  sanitizeIdent cn2 == okC && localVarName subj == Just name
                _ -> false
          _ -> false
      tryKind m okC failC = case NonEmptyArray.toArray branches of
        [ Pair c1 a1, Pair c2 a2 ] | isFail def ->
          if isTag m okC c1 && isOkIdentity m okC a1 && isTag m failC c2 && not (Set.member name (freeVariables a2)) then
            Just { okCtor: okC, failCtor: failC, fb: a2 }
          else if isTag m failC c1 && isTag m okC c2 && isOkIdentity m okC a2 && not (Set.member name (freeVariables a1)) then
            Just { okCtor: okC, failCtor: failC, fb: a1 }
          else Nothing
        [ Pair c1 a1 ] ->
          if isTag m okC c1 && isOkIdentity m okC a1 && not (Set.member name (freeVariables def)) then
            Just { okCtor: okC, failCtor: failC, fb: def }
          else if isTag m failC c1 && isOkIdentity m okC def && not (Set.member name (freeVariables a1)) then
            Just { okCtor: okC, failCtor: failC, fb: a1 }
          else Nothing
        _ -> Nothing
    in case tryKind "Data_Either" "Right" "Left" of
      Just hit -> Just hit
      Nothing -> tryKind "Data_Maybe" "Just" "Nothing"
  _ -> Nothing

checkAltJoinTree :: String -> String -> Int -> String -> String -> NeutralExpr -> Boolean
checkAltJoinTree currentMod loopName loopArity okCtor failCtor expr =
  case go expr of
    Just hasSelf -> hasSelf
    Nothing -> false
  where
  expectedMod = if okCtor == "Right" then "Data_Either" else "Data_Maybe"
  modOf mbM = case mbM of
    Just (ModuleName mn) -> String.replaceAll (Pattern ".") (Replacement "_") mn
    Nothing -> currentMod
  callee e = case stripCodegenWrappers e of
    NeutralExpr (Var q@(Qualified _ (Ident n))) -> Just (getTyPrefix currentMod q <> sanitizeIdent n)
    NeutralExpr (Local (Just (Ident n)) _) -> Just (sanitizeIdent n)
    _ -> Nothing
  isSafePureFailArg e = case stripCodegenWrappers e of
    NeutralExpr (Local _ _) -> true
    NeutralExpr (Var _) -> true
    NeutralExpr (Lit (LitInt _)) -> true
    NeutralExpr (Lit (LitNumber _)) -> true
    NeutralExpr (Lit (LitBoolean _)) -> true
    NeutralExpr (Lit (LitChar _)) -> true
    NeutralExpr (Lit (LitString _)) -> true
    NeutralExpr (Accessor base _) -> isSafePureFailArg base
    NeutralExpr (PrimOp (Op1 _ a)) -> isSafePureFailArg a
    NeutralExpr (PrimOp (Op2 _ a b)) -> isSafePureFailArg a && isSafePureFailArg b
    NeutralExpr (CtorSaturated _ _ _ _ fs) -> Array.all (\(Tuple _ v) -> isSafePureFailArg v) fs
    _ -> false
  go e = case stripCodegenWrappers e of
    NeutralExpr (CtorSaturated (Qualified mbM _) _ _ (Ident cn) fs)
      | modOf mbM == expectedMod && sanitizeIdent cn == failCtor ->
          if Array.all (\(Tuple _ v) -> isSafePureFailArg v) fs then Just false else Nothing
      | modOf mbM == expectedMod && sanitizeIdent cn == okCtor -> Just false
      | otherwise -> Nothing
    NeutralExpr (App fn args)
      | callee fn == Just loopName && NonEmptyArray.length args == loopArity -> Just true
      | otherwise -> Nothing
    NeutralExpr (UncurriedApp fn args)
      | callee fn == Just loopName && Array.length args == loopArity -> Just true
      | otherwise -> Nothing
    NeutralExpr (Let mbId lvl _ b) ->
      let nm = fromMaybe ("lvl_" <> show (unwrap lvl)) (map (\(Ident n) -> sanitizeIdent n) mbId)
      in if nm == loopName then Nothing else go b
    NeutralExpr (Branch bs def) -> do
      armRes <- traverse (\(Pair _ b) -> go b) (NonEmptyArray.toArray bs)
      defRes <- go def
      pure (defRes || Array.any identity armRes)
    NeutralExpr (Fail _) -> Just false
    _ -> Nothing

extractStateValueBody :: NeutralExpr -> Maybe { lets :: Array { name :: String, val :: NeutralExpr }, stateExpr :: NeutralExpr, valueExpr :: NeutralExpr }
extractStateValueBody = go []
  where
  go acc e = case stripCodegenWrappers e of
    NeutralExpr (Let mbId lvl v b) ->
      let nm = case mbId of
            Just (Ident n) -> sanitizeIdent n
            Nothing -> "lvl_" <> show (unwrap lvl)
      in go (Array.snoc acc { name: nm, val: v }) b
    NeutralExpr (Lit (LitRecord props))
      | Array.length props == 2 -> do
          Prop _ stateExpr <- Array.find (\(Prop k _) -> k == "state") props
          Prop _ valueExpr <- Array.find (\(Prop k _) -> k == "value") props
          pure { lets: acc, stateExpr, valueExpr }
    _ -> Nothing

isSTType :: ExprType -> Boolean
isSTType ty = case unwrapType ty of
  ADT _ [ "Control", "Monad", "ST", "Internal", "ST" ] _ -> true
  _ -> false

isClassDictType :: Map.Map String (Array (Tuple String ExprType)) -> ExprType -> Boolean
isClassDictType globalClassFields ty = case unwrapType ty of
  ADT _ fqn _ ->
    let modName = String.replaceAll (Pattern ".") (Replacement "_") (String.joinWith "_" (Array.dropEnd 1 fqn))
        clsName = sanitizeIdent (fromMaybe "" (Array.last fqn))
    in Map.member (modName <> "_" <> clsName) globalClassFields
  _ -> false

isPureClosedExpr :: Map.Map String ExprType -> Set.Set String -> Map.Map String ExprType -> NeutralExpr -> Boolean
isPureClosedExpr aritiesMap allZeroArity bound root =
  let fvs = Array.fromFoldable (freeVariables root)
      closedVars = Array.all (\v -> not (Map.member v bound) && (Map.member v aritiesMap || Set.member v allZeroArity)) fvs
      noEffects (NeutralExpr syn) = case syn of
        EffectBind _ _ _ _ -> false
        PrimEffect _ -> false
        UncurriedEffectApp _ _ -> false
        LetRec _ _ _ -> false
        Fail _ -> false
        App f as -> noEffects f && Array.all noEffects (NonEmptyArray.toArray as)
        UncurriedApp f as -> noEffects f && Array.all noEffects as
        Accessor b _ -> noEffects b
        Update b ps -> noEffects b && Array.all (\(Prop _ v) -> noEffects v) ps
        CtorSaturated _ _ _ _ fs -> Array.all (\(Tuple _ v) -> noEffects v) fs
        PrimOp (Op1 _ a) -> noEffects a
        PrimOp (Op2 _ a b) -> noEffects a && noEffects b
        Branch bs d -> Array.all (\(Pair c b) -> noEffects c && noEffects b) (NonEmptyArray.toArray bs) && noEffects d
        Let _ _ v b -> noEffects v && noEffects b
        Typed _ inner -> noEffects inner
        Syn.TypeApp inner _ -> noEffects inner
        EffectDefer inner -> noEffects inner
        EffectPure inner -> noEffects inner
        Lit (LitArray xs) -> Array.all noEffects xs
        Lit (LitRecord ps) -> Array.all (\(Prop _ v) -> noEffects v) ps
        Abs _ b -> noEffects b
        UncurriedAbs _ b -> noEffects b
        UncurriedEffectAbs _ _ -> false
        _ -> true
  in closedVars && noEffects root

shouldUseStackStr :: String -> Map.Map String ExprType -> Map.Map String (Set.Set Int) -> String -> NeutralExpr -> Boolean
shouldUseStackStr currentMod aritiesMap strFns name body =
  let capturedByClosure e =
        if not (Set.member name (freeVariables e)) then false
        else if isEffectNode e then true
        else case stripCodegenWrappers e of
          NeutralExpr (App aFn aArgs) ->
            case arrayIntrinsicCall currentMod false aFn (NonEmptyArray.toArray aArgs) of
              Just (MapArray { fn: fE, arr: arE }) -> capturedByClosure arE || fromMaybe true (map (\(Tuple _ b) -> capturedByClosure b) (extractDirectAbsParams 1 fE))
              Just (FilterArray { pred: fE, arr: arE }) -> capturedByClosure arE || fromMaybe true (map (\(Tuple _ b) -> capturedByClosure b) (extractDirectAbsParams 1 fE))
              Just (MapMaybeArray { fn: fE, arr: arE }) -> capturedByClosure arE || fromMaybe true (map (\(Tuple _ b) -> capturedByClosure b) (extractDirectAbsParams 1 fE))
              Just (ArrayBindArray { fn: fE, arr: arE }) -> capturedByClosure arE || fromMaybe true (map (\(Tuple _ b) -> capturedByClosure b) (extractDirectAbsParams 1 fE))
              Just (FoldArray { fn: fE, init: iE, arr: arE }) -> capturedByClosure iE || capturedByClosure arE || fromMaybe true (map (\(Tuple _ b) -> capturedByClosure b) (extractFoldStep2 fE))
              _ -> capturedByClosure aFn || Array.any capturedByClosure (NonEmptyArray.toArray aArgs)
          NeutralExpr (UncurriedApp aFn aArgs) ->
            case arrayIntrinsicCall currentMod false aFn aArgs of
              Just (MapArray { fn: fE, arr: arE }) -> capturedByClosure arE || fromMaybe true (map (\(Tuple _ b) -> capturedByClosure b) (extractDirectAbsParams 1 fE))
              Just (FilterArray { pred: fE, arr: arE }) -> capturedByClosure arE || fromMaybe true (map (\(Tuple _ b) -> capturedByClosure b) (extractDirectAbsParams 1 fE))
              Just (MapMaybeArray { fn: fE, arr: arE }) -> capturedByClosure arE || fromMaybe true (map (\(Tuple _ b) -> capturedByClosure b) (extractDirectAbsParams 1 fE))
              Just (ArrayBindArray { fn: fE, arr: arE }) -> capturedByClosure arE || fromMaybe true (map (\(Tuple _ b) -> capturedByClosure b) (extractDirectAbsParams 1 fE))
              Just (FoldArray { fn: fE, init: iE, arr: arE }) -> capturedByClosure iE || capturedByClosure arE || fromMaybe true (map (\(Tuple _ b) -> capturedByClosure b) (extractFoldStep2 fE))
              _ -> capturedByClosure aFn || Array.any capturedByClosure aArgs
          NeutralExpr (Abs _ _) -> true
          NeutralExpr (UncurriedAbs _ _) -> true
          NeutralExpr (UncurriedEffectAbs _ _) -> true
          NeutralExpr (LetRec _ _ _) -> true
          _ -> Array.any capturedByClosure (exprChildren e)
  in if capturedByClosure body then false
     else if strVarIsBorrowSafe currentMod aritiesMap strFns Nothing name body then true
     else case stripCodegenWrappers body of
       NeutralExpr (Branch pairs def) ->
         let pArr = NonEmptyArray.toArray pairs
             condsBorrowSafe = Array.all (\(Pair c _) -> strVarIsBorrowSafe currentMod aritiesMap strFns Nothing name c) pArr
             someArmDiscards = not (Set.member name (freeVariables def))
               || Array.any (\(Pair _ b) -> not (Set.member name (freeVariables b))) pArr
         in condsBorrowSafe && someArmDiscards
       _ -> false

matchBalancedSlabCall
  :: Array BalancedSlabPair
  -> String
  -> NeutralExpr
  -> Array NeutralExpr
  -> Maybe { pair :: BalancedSlabPair, builderScalarArgs :: Array NeutralExpr, consumerOtherArgs :: Array NeutralExpr }
matchBalancedSlabCall pairs currentMod fn argsArr = do
  guard (not (Array.null pairs))
  consName <- directCallName currentMod fn
  Array.findMap (\pair -> do
    guard (pair.consumer == consName)
    guard (Array.length argsArr == Array.length pair.consumerOtherArgTypes + 1)
    treeArg <- Array.index argsArr pair.consumerTreeArgIdx
    case stripCodegenWrappers treeArg of
      NeutralExpr (App bFn bArgs) -> do
        bName <- directCallName currentMod bFn
        guard (bName == pair.builder)
        let bArgsArr = NonEmptyArray.toArray bArgs
        guard (Array.length bArgsArr == Array.length pair.builderScalarArgTypes + 1)
        initTree <- Array.index bArgsArr pair.builderTreeArgIdx
        let isEmpty = case stripCodegenWrappers initTree of
              NeutralExpr (CtorSaturated _ _ (ProperName tn) (Ident cn) []) ->
                tn == pair.treeTypeName && cn == pair.emptyCtorName
              NeutralExpr (Var (Qualified _ (Ident cn))) -> cn == pair.emptyCtorName
              _ -> false
        guard isEmpty
        let builderScalarArgs = Array.mapMaybe (\(Tuple i a) -> if i == pair.builderTreeArgIdx then Nothing else Just a) (Array.mapWithIndex Tuple bArgsArr)
            consumerOtherArgs = Array.mapMaybe (\(Tuple i a) -> if i == pair.consumerTreeArgIdx then Nothing else Just a) (Array.mapWithIndex Tuple argsArr)
        pure { pair, builderScalarArgs, consumerOtherArgs }
      _ -> Nothing
  ) pairs

isKnownMonadRec :: String -> NeutralExpr -> Boolean
isKnownMonadRec currentMod expr = case directCallName currentMod expr of
  Just "Control_Monad_Rec_Class_monadRecEffect" -> true
  Just "Control_Monad_ST_Internal_monadRecST" -> true
  _ -> false

-- Only descend through forms whose printer preserves the worker context.
-- Closures, effects, aggregate literals and specialized traversals can reset
-- it. Those forms, partial applications and first-class references still need
-- a recursive Value binding, reconstructed for singleton function groups or
-- retained as a capture for other recursive groups.
directSelfCallsOnly :: String -> Int -> NeutralExpr -> Boolean
directSelfCallsOnly name arity = go
  where
  isSelf expr = case stripCodegenWrappers expr of
    NeutralExpr (Local (Just (Ident ident)) _) -> sanitizeIdent ident == name
    _ -> false

  go expr@(NeutralExpr syn)
    | isEffectNode expr = not (Set.member name (freeVariables expr))
    | otherwise = case syn of
    Typed _ inner -> go inner
    Syn.TypeApp inner _ -> go inner
    App fn args | isSelf fn && NonEmptyArray.length args == arity ->
      Array.all go (NonEmptyArray.toArray args)
    App fn args -> go fn && Array.all go (NonEmptyArray.toArray args)
    UncurriedApp fn args | isSelf fn && Array.length args == arity -> Array.all go args
    UncurriedApp fn args -> go fn && Array.all go args
    Branch _ _ -> Array.all go (Array.fromFoldable syn)
    Let mbId lvl value body ->
      let nm = case mbId of
            Just (Ident n) -> sanitizeIdent n
            Nothing -> "lvl_" <> show (unwrap lvl)
      in case inlineJoinThunk nm value body of
        Just inlined -> go inlined
        Nothing -> go value && (nm == name || go body)
    CtorSaturated _ _ _ _ fs -> Array.all (\(Tuple _ v) -> go v) fs
    PrimOp (Op1 _ a) -> go a
    PrimOp (Op2 OpArrayIndex _ _) -> not (Set.member name (freeVariables expr))
    PrimOp (Op2 _ a b) -> go a && go b
    _ -> not (Set.member name (freeVariables expr))

keyOrdValueCmpBody :: String -> Int -> KeyOrd -> String -> String -> String
keyOrdValueCmpBody tupleRust depth kind a b = case kind of
  OrdInt -> a <> ".unwrap_int().cmp(&" <> b <> ".unwrap_int())"
  OrdString -> a <> ".unwrap_string_ref().cmp(" <> b <> ".unwrap_string_ref())"
  OrdNumber ->
    "{ let __x = " <> a <> ".unwrap_number(); let __y = " <> b <> ".unwrap_number(); if __x < __y { std::cmp::Ordering::Less } else if __x == __y { std::cmp::Ordering::Equal } else { std::cmp::Ordering::Greater } }"
  OrdTupleIntStr -> keyOrdValueCmpBody tupleRust depth (OrdTuple OrdInt OrdString) a b
  OrdTuple ka kb ->
    let s = show depth
        a0 = "__a0_" <> s
        a1 = "__a1_" <> s
        b0 = "__b0_" <> s
        b1 = "__b1_" <> s
    in "{ let " <> tupleRust <> "::Tuple(ref " <> a0 <> ", ref " <> a1 <> ") = *" <> a <> ".unwrap_class::<" <> tupleRust <> ">(); let " <> tupleRust <> "::Tuple(ref " <> b0 <> ", ref " <> b1 <> ") = *" <> b <> ".unwrap_class::<" <> tupleRust <> ">(); " <>
       keyOrdValueCmpBody tupleRust (depth + 1) ka a0 b0 <> ".then_with(|| " <> keyOrdValueCmpBody tupleRust (depth + 1) kb a1 b1 <> ") }"

keyOrdTupleRefCmpBody :: String -> KeyOrd -> KeyOrd -> String -> String -> String
keyOrdTupleRefCmpBody tupleRust ka kb kRef vRef =
  "{ let " <> tupleRust <> "::Tuple(ref __a0_0, ref __a1_0) = *" <> kRef <> "; let " <> tupleRust <> "::Tuple(ref __b0_0, ref __b1_0) = *" <> vRef <> ".unwrap_class::<" <> tupleRust <> ">(); " <>
  keyOrdValueCmpBody tupleRust 1 ka "__a0_0" "__b0_0" <> ".then_with(|| " <> keyOrdValueCmpBody tupleRust 1 kb "__a1_0" "__b1_0" <> ") }"

emitStackTupleKeyPart
  :: String
  -> (ExprType -> Set.Set String -> NeutralExpr -> String)
  -> KeyOrd
  -> String
  -> String
  -> String
  -> Set.Set String
  -> NeutralExpr
  -> { bind :: String, tyStr :: String, cmpExpr :: String }
emitStackTupleKeyPart tupleRust emitBoxed kind varName fieldExpr otherValRef argAlive expr = case kind of
  OrdInt ->
    { bind: "let " <> varName <> ": i64 = " <> emitBoxed Int argAlive expr <> "; "
    , tyStr: "i64"
    , cmpExpr: fieldExpr <> ".cmp(&" <> otherValRef <> ".unwrap_int())"
    }
  OrdNumber ->
    { bind: "let " <> varName <> ": f64 = " <> emitBoxed Number argAlive expr <> "; "
    , tyStr: "f64"
    , cmpExpr: "{ let __y = " <> otherValRef <> ".unwrap_number(); if " <> fieldExpr <> " < __y { std::cmp::Ordering::Less } else if " <> fieldExpr <> " == __y { std::cmp::Ordering::Equal } else { std::cmp::Ordering::Greater } }"
    }
  OrdString ->
    { bind: "let " <> varName <> ": String = " <> emitBoxed String argAlive expr <> "; "
    , tyStr: "String"
    , cmpExpr: fieldExpr <> ".as_str().cmp(" <> otherValRef <> ".unwrap_string_ref())"
    }
  other ->
    { bind: "let " <> varName <> ": crate::UnknownType = " <> emitBoxed Any argAlive expr <> "; "
    , tyStr: "crate::UnknownType"
    , cmpExpr: keyOrdValueCmpBody tupleRust 1 other ("(&" <> fieldExpr <> ")") otherValRef
    }

-- | Replace whole identifiers only: `purs_local_6` must not match inside
-- | `purs_local_6_rec_0`. Used when a rewritten closure body must reference a
-- | pre-cloned capture binding.
replaceIdentifier :: String -> String -> String -> String
replaceIdentifier needle replacement = go
  where
  go input = case SCU.indexOf (Pattern needle) input of
    Nothing -> input
    Just index ->
      let
        before = SCU.take index input
        after = SCU.drop (index + SCU.length needle) input
        beforeChar = SCU.charAt (SCU.length before - 1) before
        afterChar = SCU.charAt 0 after
        isIdentChar c = (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z') || (c >= '0' && c <= '9') || c == '_'
        boundaryOk = (case beforeChar of
          Just c -> not (isIdentChar c)
          Nothing -> true) && (case afterChar of
          Just c -> not (isIdentChar c)
          Nothing -> true)
      in if boundaryOk
           then before <> replacement <> go after
           else before <> needle <> go after

containsIdentifier :: String -> String -> Boolean
containsIdentifier needle = go
  where
  isIdentChar c = (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z') || (c >= '0' && c <= '9') || c == '_'
  go input = case SCU.indexOf (Pattern needle) input of
    Nothing -> false
    Just index ->
      let
        before = SCU.take index input
        after = SCU.drop (index + SCU.length needle) input
        beforeChar = SCU.charAt (SCU.length before - 1) before
        afterChar = SCU.charAt 0 after
        boundaryOk = (case beforeChar of
          Just c -> not (isIdentChar c)
          Nothing -> true) && (case afterChar of
          Just c -> not (isIdentChar c)
          Nothing -> true)
      in if boundaryOk then true else go after

printAST :: NeutralExpr -> String
printAST (NeutralExpr expr) = case expr of
  Syn.TypeApp a _ -> "TypeApp(" <> printAST a <> ")"
  App fn _ -> "App(" <> printAST fn <> ")"
  Lit _ -> "Lit"
  Var _ -> "Var(...)"
  Let _ _ _ _ -> "Let(...)"
  Local _ _ -> "Local(...)"
  Abs _ inner -> "Abs(..., " <> printAST inner <> ")"
  Typed _ inner -> "Typed(" <> printAST inner <> ")"
  EffectBind _ _ _ _ -> "EffectBind"
  EffectPure _ -> "EffectPure"
  Update _ _ -> "Update"
  Accessor inner _ -> "Accessor(" <> printAST inner <> ")"
  UncurriedEffectApp fn _ -> "UncurriedEffectApp(" <> printAST fn <> ")"
  LetRec _ _ inner -> "LetRec(..., " <> printAST inner <> ")"
  Branch _ _ -> "Branch(...)"
  PrimOp _ -> "PrimOp(...)"
  UncurriedApp fn _ -> "UncurriedApp(" <> printAST fn <> ")"
  CtorSaturated _ _ _ _ _ -> "CtorSaturated(...)"
  UncurriedAbs _ inner -> "UncurriedAbs(..., " <> printAST inner <> ")"
  UncurriedEffectAbs _ inner -> "UncurriedEffectAbs(..., " <> printAST inner <> ")"
  CtorDef _ _ _ _ -> "CtorDef"
  EffectDefer inner -> "EffectDefer(" <> printAST inner <> ")"
  PrimEffect _ -> "PrimEffect(...)"
  PrimUndefined -> "PrimUndefined"
  Fail msg -> "Fail(" <> msg <> ")"

inferTypeExpr :: String -> Map.Map String ExprType -> Map.Map String (Array (Tuple String ExprType)) -> Map.Map String ExprType -> NeutralExpr -> ExprType
inferTypeExpr currentMod aritiesMap globalClassFields bound (NeutralExpr expr) = case expr of
  -- A type application carries a type argument, not the result type. It is
  -- erased by code generation, so keep the representation of its expression.
  Syn.TypeApp inner _ -> inferTypeExpr currentMod aritiesMap globalClassFields bound inner
  Accessor base (GetProp k) -> 
    let baseTy = inferTypeExpr currentMod aritiesMap globalClassFields bound base
        findFieldTy (ADT _ fqn _) =
          let modStr = String.joinWith "_" (Array.dropEnd 1 fqn)
              nameStr = fromMaybe "" (Array.last fqn)
          in case Map.lookup (modStr <> "_" <> nameStr) globalClassFields of
               Just classFields -> case Array.find (\(Tuple fn _) -> fn == k) classFields of
                 Just (Tuple _ t) -> t
                 Nothing -> Any
               Nothing -> Any
        findFieldTy _ = Any
    in findFieldTy (unwrapType baseTy)
  Accessor base (GetCtorField (Qualified mbMod _) _ _ (Ident ctorName) _ fieldIdx) ->
    let modStr = case mbMod of
          Just (ModuleName mn) -> String.replaceAll (Pattern ".") (Replacement "_") mn
          Nothing -> currentMod
        ctorFqn = modStr <> "_" <> sanitizeIdent ctorName
        fromBaseClosedRec =
          let refineClosed t = case unwrapType t of
                Record (Row _ Nothing) -> t
                _ -> Any
          in case ctorFqn, fieldIdx, unwrapType (inferTypeExpr currentMod aritiesMap globalClassFields bound base) of
            "Data_Maybe_Just", 0, ADT _ _ [ t ] -> refineClosed t
            "Data_Either_Left", 0, ADT _ _ [ l, _ ] -> refineClosed l
            "Data_Either_Right", 0, ADT _ _ [ _, r ] -> refineClosed r
            "Data_Tuple_Tuple", 0, ADT _ _ [ a, _ ] -> refineClosed a
            "Data_Tuple_Tuple", 1, ADT _ _ [ _, b ] -> refineClosed b
            "Data_List_Types_Cons", 0, ADT _ _ [ a ] -> refineClosed a
            _, _, _ -> Any
    in case Map.lookup ctorFqn aritiesMap of
         Just ctorTy -> 
           let args = extractAllArgTypes ctorTy
           in case Array.index args fieldIdx of
             Just t | unwrapType t /= Any -> t
             _ -> fromBaseClosedRec
         Nothing -> fromBaseClosedRec
  


  App fn args ->
    let baseRes = applicationResultType (NonEmptyArray.length args)
          (inferTypeExpr currentMod aritiesMap globalClassFields bound fn)
    in case stripCodegenWrappers fn, NonEmptyArray.toArray args of
      NeutralExpr (Var q@(Qualified _ (Ident name))), [ _, xs ]
        | (getTyPrefix currentMod q <> sanitizeIdent name) == "Data_Array_sortBy"
        , Array elemTy <- unwrapType (inferTypeExpr currentMod aritiesMap globalClassFields bound xs)
        , Record (Row _ Nothing) <- unwrapType elemTy ->
            Array elemTy
      _, _ -> baseRes


  UncurriedApp fn uncurriedArgs -> case stripCodegenWrappers fn, uncurriedArgs of
    NeutralExpr (Var q@(Qualified _ (Ident name))), [ xs, _ ]
      | (getTyPrefix currentMod q <> sanitizeIdent name) == "Data_Array_unsafeIndexImpl"
      , unwrapType (inferTypeExpr currentMod aritiesMap globalClassFields bound xs) == Array Int -> Int
    NeutralExpr (Var q@(Qualified _ (Ident name))), [ _, _, xs, _ ]
      | (getTyPrefix currentMod q <> sanitizeIdent name) == "Data_Array_indexImpl"
      , Array elemTy <- unwrapType (inferTypeExpr currentMod aritiesMap globalClassFields bound xs)
      , Record (Row _ Nothing) <- unwrapType elemTy ->
          ADT "Maybe" [ "Data", "Maybe", "Maybe" ] [ elemTy ]
    _, _ ->
      case unwrapType (inferTypeExpr currentMod aritiesMap globalClassFields bound fn) of
        Func _ retTy -> retTy
        ADT _ fqn typeArgs
          | Just n <- uncurriedFnArity fqn typeArgs
          , Array.length uncurriedArgs == n -> fromMaybe Any (Array.last typeArgs)
        _ -> Any
  UncurriedEffectApp fn _ ->
    case unwrapType (inferTypeExpr currentMod aritiesMap globalClassFields bound fn) of
      Func _ retTy -> retTy
      _ -> Any
  Abs params _ -> Func (map (\_ -> Any) (NonEmptyArray.toArray params)) Any
  UncurriedAbs params _ -> Func (map (\_ -> Any) params) Any
  UncurriedEffectAbs params _ -> Func (map (\_ -> Any) params) Any
  LetRec _ _ inner -> inferTypeExpr currentMod aritiesMap globalClassFields bound inner
  EffectBind _ _ _ _ -> Any
  EffectPure _ -> Any
  EffectDefer _ -> Any
  Branch branches def ->
    let defTy = inferTypeExpr currentMod aritiesMap globalClassFields bound def
    in case defTy of
      Any -> 
        let Pair _ body = NonEmptyArray.head branches
        in inferTypeExpr currentMod aritiesMap globalClassFields bound body
      _ -> defTy
  Typed ty inner ->
    -- Code generation also discards nested Typed wrappers. Infer from the same
    -- expression so an obsolete inner annotation cannot change its Rust shape.
    let stripTyped (NeutralExpr (Typed _ nested)) = stripTyped nested
        stripTyped (NeutralExpr (Syn.TypeApp nested _)) = stripTyped nested
        stripTyped other = other
    in case stripTyped inner of
      NeutralExpr (Let _ _ _ _) | unwrapType ty /= Any ->
        inferTypeExpr currentMod aritiesMap globalClassFields bound (annotateScopedResult ty (stripTyped inner))
      NeutralExpr (LetRec _ _ _) | unwrapType ty /= Any ->
        inferTypeExpr currentMod aritiesMap globalClassFields bound (annotateScopedResult ty (stripTyped inner))
      _ ->
        let innerTy = inferTypeExpr currentMod aritiesMap globalClassFields bound (stripTyped inner)
        in case unwrapType ty, unwrapType innerTy of
          Any, _ -> innerTy
          _, Any -> ty
          Func _ _, Func _ _ -> case stripTyped inner of
            NeutralExpr (Abs _ _) -> ty
            NeutralExpr (UncurriedAbs _ _) -> ty
            NeutralExpr (UncurriedEffectAbs _ _) -> ty
            -- A global alias can instantiate a polymorphic result as another
            -- function. Keep its TAST signature so boxUnbox adapts the arity.
            NeutralExpr (Var _) -> ty
            _ | getArity ty /= getArity innerTy -> innerTy
            _ -> ty
          _, Func _ _ -> innerTy
          Func _ _, Boolean -> innerTy
          Func _ _, Int -> innerTy
          Func _ _, Number -> innerTy
          Func _ _, String -> innerTy
          Func _ _, Char -> innerTy
          Func _ _, ADT _ _ _ -> innerTy
          -- `unsafeCoerce` can carry a `Unit` annotation over a real payload
          -- (`VariantRep Unit` in Data.Variant.unvariant). The Rust shape must
          -- follow the value, not the obsolete annotation.
          Unit, _ | innerTy /= Unit -> innerTy
          _, _ -> ty
  CtorSaturated (Qualified mbMod _) _ (ProperName tyNameStr) _ _ -> 
    let modStr = case mbMod of
          Just (ModuleName mn) -> mn
          Nothing -> currentMod
    in ADT modStr [modStr, tyNameStr] []
  CtorDef _ _ (Ident ctorName) _ -> fromMaybe Any (Map.lookup (currentMod <> "_" <> sanitizeIdent ctorName) aritiesMap)
  Var (Qualified mbMod (Ident name)) -> 
        let modPrefix = case mbMod of
              Just (ModuleName mn) -> String.replaceAll (Pattern ".") (Replacement "_") mn <> "_"
              Nothing -> String.replaceAll (Pattern ".") (Replacement "_") currentMod <> "_"
            fullName = modPrefix <> sanitizeIdent name
        in case Map.lookup fullName aritiesMap of
          Just ty -> ty
          Nothing -> Any
  Local mbName lvl ->
    let name = case mbName of
          Just (Ident n) -> sanitizeIdent n
          Nothing -> "lvl_" <> show (unwrap lvl)
    in case Map.lookup name bound of
      Just ty -> ty
      Nothing -> Any
  Let (Just (Ident i)) _ val body -> inferTypeExpr currentMod aritiesMap globalClassFields (Map.insert (sanitizeIdent i) (inferTypeExpr currentMod aritiesMap globalClassFields bound val) bound) body
  Let Nothing _ _ inner -> inferTypeExpr currentMod aritiesMap globalClassFields bound inner

  PrimOp (Op2 OpArrayIndex xs _) ->
    if unwrapType (inferTypeExpr currentMod aritiesMap globalClassFields bound xs) == Array Int then Int else Any
  Accessor base (GetIndex _) ->
    if unwrapType (inferTypeExpr currentMod aritiesMap globalClassFields bound base) == Array Int then Int else Any
  PrimOp (Op1 op _) -> case op of
    OpBooleanNot -> Boolean
    OpIntBitNot -> Int
    OpIntNegate -> Int
    OpNumberNegate -> Number
    OpArrayLength -> Int
    OpIsTag _ -> Boolean
  PrimOp (Op2 op _ _) -> case op of
    OpIntNum _ -> Int
    OpIntBitAnd -> Int
    OpIntBitOr -> Int
    OpIntBitXor -> Int
    OpIntBitShiftLeft -> Int
    OpIntBitShiftRight -> Int
    OpIntBitZeroFillShiftRight -> Int
    OpNumberNum _ -> Number
    OpBooleanAnd -> Boolean
    OpBooleanOr -> Boolean
    OpBooleanOrd _ -> Boolean
    OpIntOrd _ -> Boolean
    OpNumberOrd _ -> Boolean
    OpStringOrd _ -> Boolean
    OpCharOrd _ -> Boolean
    OpStringAppend -> String
    _ -> Any
  Lit lit -> case lit of
    LitInt _ -> Int
    LitNumber _ -> Number
    LitString _ -> String
    LitChar _ -> Char
    LitBoolean _ -> Boolean
    _ -> Any
  _ -> Any

dedupArgs :: Array String -> Array String
dedupArgs arr =
  let
    step acc item =
      let count = Map.lookup item acc.counts
      in case count of
        Nothing ->
          { result: Array.snoc acc.result item, counts: Map.insert item 1 acc.counts }
        Just c ->
          let newItem = item <> "_" <> show c
          in { result: Array.snoc acc.result newItem, counts: Map.insert item (c + 1) acc.counts }
  in (Array.foldl step { result: [], counts: Map.empty } arr).result

-- | Match `let t = (travDict.traverse)(stateIdApp, f, x) in ... t(st) ...`
-- | when `t` is applied exactly once to a state argument and rewrite the call
-- | to a 4-arg application `(travDict.traverse)(stateIdApp, f, x, st)` so
-- | `emitDirectStateIdTraverse` lowers it to direct state-threading code.
isStateIdAppExpr :: String -> ReuseContext -> NeutralExpr -> Boolean
isStateIdAppExpr currentMod reuseContext e = case directCallName currentMod e of
  Just nm | Set.member nm reuseContext.localStateIdApps -> true
  _ -> case stripCodegenWrappers e of
    NeutralExpr (App fn args)
      | [ a0 ] <- NonEmptyArray.toArray args
      , directCallName currentMod fn == Just "Control_Monad_State_Trans_applicativeStateT"
      , directCallName currentMod a0 == Just "Data_Identity_monadIdentity" -> true
    _ -> false

allDirectRecPropsValid :: String -> Set.Set String -> NeutralExpr -> Boolean
allDirectRecPropsValid targetVar allowedFields = go
  where
  identOf mbId lvl = case mbId of
    Just (Ident n) -> sanitizeIdent n
    Nothing -> "lvl_" <> show (unwrap lvl)
  go e@(NeutralExpr syn) = case syn of
    Typed _ inner -> go inner
    Syn.TypeApp inner _ -> go inner
    Accessor base (GetProp k) | localVarName base == Just targetVar -> Set.member k allowedFields
    Let mbId lvl v b -> go v && (identOf mbId lvl == targetVar || go b)
    EffectBind mbId lvl v b -> go v && (identOf mbId lvl == targetVar || go b)
    Abs ps _ ->
      if Array.any (\(Tuple m l) -> identOf m l == targetVar) (NonEmptyArray.toArray ps) then true
      else not (exprMentionsVar targetVar e)
    UncurriedAbs ps _ ->
      if Array.any (\(Tuple m l) -> identOf m l == targetVar) ps then true
      else not (exprMentionsVar targetVar e)
    UncurriedEffectAbs ps _ ->
      if Array.any (\(Tuple m l) -> identOf m l == targetVar) ps then true
      else not (exprMentionsVar targetVar e)
    LetRec _ bs _ ->
      if Array.any (\(Tuple (Ident n) _) -> sanitizeIdent n == targetVar) (NonEmptyArray.toArray bs) then true
      else not (exprMentionsVar targetVar e)
    _ -> Array.all go (exprChildren e)

eqPureKeyExpr :: NeutralExpr -> NeutralExpr -> Boolean
eqPureKeyExpr a b = case stripCodegenWrappers a, stripCodegenWrappers b of
  NeutralExpr (Local m1 l1), NeutralExpr (Local m2 l2) ->
    let n1 = case m1 of
          Just (Ident s) -> sanitizeIdent s
          Nothing -> "lvl_" <> show (unwrap l1)
        n2 = case m2 of
          Just (Ident s) -> sanitizeIdent s
          Nothing -> "lvl_" <> show (unwrap l2)
    in n1 == n2
  NeutralExpr (Var q1), NeutralExpr (Var q2) -> q1 == q2
  NeutralExpr (Lit (LitInt x)), NeutralExpr (Lit (LitInt y)) -> x == y
  NeutralExpr (Lit (LitString x)), NeutralExpr (Lit (LitString y)) -> x == y
  NeutralExpr (Lit (LitBoolean x)), NeutralExpr (Lit (LitBoolean y)) -> x == y
  NeutralExpr (Lit (LitChar x)), NeutralExpr (Lit (LitChar y)) -> x == y
  NeutralExpr (Accessor b1 (GetProp k1)), NeutralExpr (Accessor b2 (GetProp k2)) ->
    k1 == k2 && eqPureKeyExpr b1 b2
  NeutralExpr (Accessor b1 (GetCtorField q1 _ _ c1 _ i1)), NeutralExpr (Accessor b2 (GetCtorField q2 _ _ c2 _ i2)) ->
    q1 == q2 && c1 == c2 && i1 == i2 && eqPureKeyExpr b1 b2
  _, _ -> false

matchIntRefRead :: String -> ReuseContext -> NeutralExpr -> Maybe String
matchIntRefRead currentMod reuseContext expr = case stripCodegenWrappers expr of
  NeutralExpr (EffectDefer inner) -> matchIntRefRead currentMod reuseContext inner
  NeutralExpr (PrimEffect (EffectRefRead refE)) ->
    localVarName refE >>= \nm -> case Map.lookup nm reuseContext.intRefVars of
      Just h | h.isST -> Just h.valVar
      _ -> Nothing
  NeutralExpr (App fn args) -> case directCallName currentMod fn, NonEmptyArray.toArray args of
    Just "Control_Monad_ST_Internal_read", [ refE ] ->
      localVarName refE >>= \nm -> case Map.lookup nm reuseContext.intRefVars of
        Just h | h.isST -> Just h.valVar
        _ -> Nothing
    Just "Effect_Ref_read", [ refE ] ->
      localVarName refE >>= \nm -> case Map.lookup nm reuseContext.intRefVars of
        Just h | not h.isST -> Just h.valVar
        _ -> Nothing
    _, _ -> Nothing
  _ -> Nothing

-- | Collect nested `App` spine into `(headFn, allArgs)`.
collectAppSpine :: NeutralExpr -> Tuple NeutralExpr (Array NeutralExpr)
collectAppSpine = go []
  where
  go acc e = case stripCodegenWrappers e of
    NeutralExpr (App fn args) -> go (NonEmptyArray.toArray args <> acc) fn
    _ -> Tuple e acc

matchLinearLetUpdate
  :: String
  -> Map String KeyOrd
  -> Map String LinearLoopMapInfo
  -> NeutralExpr
  -> NeutralExpr
  -> Maybe { lm :: LinearLoopMapInfo }
matchLinearLetUpdate currentMod localOrdKinds linearMaps val body =
  let isRoKind k = k == LinearRoDenseIntMap || k == LinearRoStrHashMap
      findLm e = localVarName e >>= \nm -> case Map.lookup nm linearMaps of
        Just lm | not (isRoKind lm.kind) -> Just lm
        _ -> Nothing
      bodyFvs = freeVariables body
      checkMp expectedStr mp = do
        mpNm <- localVarName mp
        lm <- Map.lookup mpNm linearMaps
        if isRoKind lm.kind || (lm.kind == LinearStringMap) /= expectedStr || Set.member mpNm bodyFvs then Nothing else Just { lm }
      fromCall fn args = case MapIntrinsics.matchMapIntrinsicCall currentMod localOrdKinds true true fn args of
        Just (MapInsert { keyKind: Just OrdInt, map: mp }) -> checkMp false mp
        Just (MapDelete { keyKind: Just OrdInt, map: mp }) -> checkMp false mp
        Just (MapInsert { keyKind: Just OrdString, map: mp }) -> checkMp true mp
        Just (MapDelete { keyKind: Just OrdString, map: mp }) -> checkMp true mp
        _ -> Nothing
  in case findLm val of
    Just lm -> case localVarName val of
      Just srcNm | not (Set.member srcNm bodyFvs) -> Just { lm }
      _ -> Nothing
    Nothing -> case stripCodegenWrappers val of
      NeutralExpr (App fn args) -> fromCall fn (NonEmptyArray.toArray args)
      NeutralExpr (UncurriedApp fn args) -> fromCall fn args
      _ -> Nothing

isStackMod :: String -> StackAdtSpec -> Maybe ModuleName -> Boolean
isStackMod currentMod spec mbMod =
  mbMod == Just (ModuleName spec.adtModDotted) || (isNothing mbMod && currentMod == spec.adtMod)

stackUpdateHasSame :: StackListUpdate -> Boolean
stackUpdateHasSame = case _ of
  StackTail -> false
  StackSame -> true
  StackCons _ rest -> stackUpdateHasSame rest
  StackFoldrCons _ _ _ _ rest -> stackUpdateHasSame rest

stackUpdateFreeVars :: StackListUpdate -> Set String
stackUpdateFreeVars = case _ of
  StackTail -> Set.empty
  StackSame -> Set.empty
  StackCons h rest -> Set.union (freeVariables h) (stackUpdateFreeVars rest)
  StackFoldrCons arr _ elParam elemExpr rest ->
    Set.unions [ freeVariables arr, Set.delete elParam (freeVariables elemExpr), stackUpdateFreeVars rest ]

boxedTyForUnboxed :: UnboxedRetKind -> ExprType
boxedTyForUnboxed = case _ of
  UnboxedTuple _ _ -> ADT "Tuple" [ "Data", "Tuple", "Tuple" ] []
  UnboxedEither _ _ -> ADT "Either" [ "Data", "Either", "Either" ] []
  UnboxedEitherTuple _ _ _ -> ADT "Either" [ "Data", "Either", "Either" ] []
  UnboxedRightTupleUnpacked _ _ _ -> ADT "Either" [ "Data", "Either", "Either" ] []
  UnboxedMaybe _ -> ADT "Maybe" [ "Data", "Maybe", "Maybe" ] []
  UnboxedMaybeRef -> ADT "Maybe" [ "Data", "Maybe", "Maybe" ] []
  UnboxedMaybeAdtRef _ -> ADT "Maybe" [ "Data", "Maybe", "Maybe" ] []
  UnboxedRecord _ -> Any

unboxRet :: Map String String -> ValueEnums -> Map String (Array (Tuple String ExprType)) -> String -> UnboxedRetKind -> String -> String
unboxRet renames valueEnums globalClassFields currentMod uk code =
  let tuplePrefix = if currentMod == "Data_Tuple" then "crate::" else "Purs_Data_Tuple::"
      eitherPrefix = if currentMod == "Data_Either" then "crate::" else "Purs_Data_Either::"
      maybePrefix = if currentMod == "Data_Maybe" then "crate::" else "Purs_Data_Maybe::"
      fromAny t v = boxUnbox renames valueEnums globalClassFields currentMod t Any v
  in case uk of
    UnboxedTuple t0 t1 ->
      "{ let __ub_t = " <> code <> "; match std::rc::Rc::try_unwrap(__ub_t) { std::result::Result::Ok(" <> tuplePrefix <> "Tuple::Tuple(__ub_0, __ub_1)) => (" <> fromAny t0 "__ub_0" <> ", " <> fromAny t1 "__ub_1" <> "), std::result::Result::Err(__ub_r) => match __ub_r.as_ref() { " <> tuplePrefix <> "Tuple::Tuple(__ub_0, __ub_1) => (" <> fromAny t0 "__ub_0.clone()" <> ", " <> fromAny t1 "__ub_1.clone()" <> ") } } }"
    UnboxedEither lTy rTy ->
      "{ let __ub_e = " <> code <> "; match std::rc::Rc::try_unwrap(__ub_e) { std::result::Result::Ok(" <> eitherPrefix <> "Either::Right(__ub_r)) => std::result::Result::Ok(" <> fromAny rTy "__ub_r" <> "), std::result::Result::Ok(" <> eitherPrefix <> "Either::Left(__ub_l)) => std::result::Result::Err(" <> fromAny lTy "__ub_l" <> "), std::result::Result::Err(__ub_r) => match __ub_r.as_ref() { " <> eitherPrefix <> "Either::Right(__ub_r) => std::result::Result::Ok(" <> fromAny rTy "__ub_r.clone()" <> "), " <> eitherPrefix <> "Either::Left(__ub_l) => std::result::Result::Err(" <> fromAny lTy "__ub_l.clone()" <> ") } } }"
    UnboxedEitherTuple lTy t0 t1 ->
      "{ let __ub_e = " <> code <> "; match std::rc::Rc::try_unwrap(__ub_e) { std::result::Result::Ok(" <> eitherPrefix <> "Either::Right(__ub_r)) => { let __ub_t = __ub_r.unwrap_class_shared::<" <> tuplePrefix <> "Tuple>(); match std::rc::Rc::try_unwrap(__ub_t) { std::result::Result::Ok(" <> tuplePrefix <> "Tuple::Tuple(__ub_0, __ub_1)) => std::result::Result::Ok((" <> fromAny t0 "__ub_0" <> ", " <> fromAny t1 "__ub_1" <> ")), std::result::Result::Err(__ub_tr) => match __ub_tr.as_ref() { " <> tuplePrefix <> "Tuple::Tuple(__ub_0, __ub_1) => std::result::Result::Ok((" <> fromAny t0 "__ub_0.clone()" <> ", " <> fromAny t1 "__ub_1.clone()" <> ")) } } }, std::result::Result::Ok(" <> eitherPrefix <> "Either::Left(__ub_l)) => std::result::Result::Err(" <> fromAny lTy "__ub_l" <> "), std::result::Result::Err(__ub_r) => match __ub_r.as_ref() { " <> eitherPrefix <> "Either::Right(__ub_rv) => { let " <> tuplePrefix <> "Tuple::Tuple(ref __ub_0, ref __ub_1) = *__ub_rv.unwrap_class::<" <> tuplePrefix <> "Tuple>(); std::result::Result::Ok((" <> fromAny t0 "__ub_0.clone()" <> ", " <> fromAny t1 "__ub_1.clone()" <> ")) }, " <> eitherPrefix <> "Either::Left(__ub_l) => std::result::Result::Err(" <> fromAny lTy "__ub_l.clone()" <> ") } } }"
    UnboxedMaybe t ->
      "{ let __ub_m = " <> code <> "; match std::rc::Rc::try_unwrap(__ub_m) { std::result::Result::Ok(" <> maybePrefix <> "Maybe::Just(__ub_v)) => std::option::Option::Some(" <> fromAny t "__ub_v" <> "), std::result::Result::Ok(" <> maybePrefix <> "Maybe::Nothing) => std::option::Option::None, std::result::Result::Err(__ub_r) => match __ub_r.as_ref() { " <> maybePrefix <> "Maybe::Just(__ub_v) => std::option::Option::Some(" <> fromAny t "__ub_v.clone()" <> "), " <> maybePrefix <> "Maybe::Nothing => std::option::Option::None } } }"
    UnboxedMaybeRef -> "std::option::Option::None"
    UnboxedMaybeAdtRef _ -> "std::option::Option::None"
    UnboxedRightTupleUnpacked _ _ _ -> "unreachable!()"
    UnboxedRecord fs ->
      let vals = map (\(Tuple k t) -> fromAny t ("(__ub_r).get_" <> fieldBase renames k <> "()")) fs
      in "{ let __ub_r = " <> code <> "; (" <> String.joinWith ", " vals <> (if Array.length vals == 1 then ",)" else ")") <> " }"

refinedRetMatchesUnboxed :: ValueEnums -> String -> Map String ExprType -> ExprType -> UnboxedRetKind -> Boolean
refinedRetMatchesUnboxed valueEnums currentMod aritiesMap retTy uk =
  let tuplePrefix = if currentMod == "Data_Tuple" then "crate::" else "Purs_Data_Tuple::"
      eitherPrefix = if currentMod == "Data_Either" then "crate::" else "Purs_Data_Either::"
      maybePrefix = if currentMod == "Data_Maybe" then "crate::" else "Purs_Data_Maybe::"
      repr = codegenExprTypeWithValueEnums valueEnums currentMod true retTy
  in case uk of
    UnboxedTuple _ _ ->
      repr == "std::rc::Rc<" <> tuplePrefix <> "Tuple>"
        && Map.member "Data_Tuple_Tuple" aritiesMap
    UnboxedEither _ _ ->
      repr == "std::rc::Rc<" <> eitherPrefix <> "Either>"
        && Map.member "Data_Either_Left" aritiesMap
        && Map.member "Data_Either_Right" aritiesMap
    UnboxedEitherTuple _ _ _ ->
      repr == "std::rc::Rc<" <> eitherPrefix <> "Either>"
        && Map.member "Data_Either_Left" aritiesMap
        && Map.member "Data_Either_Right" aritiesMap
        && Map.member "Data_Tuple_Tuple" aritiesMap
    UnboxedMaybe _ ->
      repr == "std::rc::Rc<" <> maybePrefix <> "Maybe>"
        && Map.member "Data_Maybe_Just" aritiesMap
        && Map.member "Data_Maybe_Nothing" aritiesMap
    UnboxedMaybeRef -> false
    UnboxedMaybeAdtRef _ -> false
    UnboxedRightTupleUnpacked _ _ _ -> false
    UnboxedRecord _ -> false

varUsedOnlyAsOrdTupleIntIntKey :: String -> Map String KeyOrd -> String -> NeutralExpr -> Boolean
varUsedOnlyAsOrdTupleIntIntKey currentMod localOrdKinds targetVar rootExpr =
  let identOf mbId lvl = case mbId of
        Just (Ident nm) -> sanitizeIdent nm
        Nothing -> "lvl_" <> show (unwrap lvl)
      matchCallOf e = case stripCodegenWrappers e of
        NeutralExpr (App f as) -> Just (Tuple f (NonEmptyArray.toArray as))
        NeutralExpr (UncurriedApp f as) -> Just (Tuple f as)
        _ -> Nothing
      hasKeyUse e =
        if not (Set.member targetVar (freeVariables e)) then false
        else case matchCallOf e >>= \(Tuple f as) -> MapIntrinsics.matchMapIntrinsicCall currentMod localOrdKinds true true f as of
          Just (MapLookup { keyKind: Just (OrdTuple OrdInt OrdInt), key }) | localVarName key == Just targetVar -> true
          Just (MapMember { keyKind: Just (OrdTuple OrdInt OrdInt), key }) | localVarName key == Just targetVar -> true
          Just (MapInsert { keyKind: Just (OrdTuple OrdInt OrdInt), key }) | localVarName key == Just targetVar -> true
          Just (MapDelete { keyKind: Just (OrdTuple OrdInt OrdInt), key }) | localVarName key == Just targetVar -> true
          _ -> case e of
            NeutralExpr (Let mbId lvl v b) -> hasKeyUse v || (identOf mbId lvl /= targetVar && hasKeyUse b)
            _ -> Array.any hasKeyUse (exprChildren e)
      onlySafe e =
        if not (Set.member targetVar (freeVariables e)) then true
        else case stripCodegenWrappers e of
          NeutralExpr (Local _ _) -> localVarName e /= Just targetVar
          NeutralExpr (Accessor base (GetCtorField (Qualified mbMod _) _ _ (Ident cn) _ idx))
            | (mbMod == Just (ModuleName "Data.Tuple") || (isNothing mbMod && currentMod == "Data_Tuple"))
            , sanitizeIdent cn == "Tuple" && (idx == 0 || idx == 1)
            , localVarName base == Just targetVar -> true
          NeutralExpr (Let mbId lvl v b) -> onlySafe v && (identOf mbId lvl == targetVar || onlySafe b)
          NeutralExpr (Abs _ _) -> false
          NeutralExpr (UncurriedAbs _ _) -> false
          NeutralExpr (UncurriedEffectAbs _ _) -> false
          NeutralExpr (LetRec _ _ _) -> false
          _ -> case matchCallOf e >>= \(Tuple f as) -> MapIntrinsics.matchMapIntrinsicCall currentMod localOrdKinds true true f as of
            Just (MapLookup { keyKind: Just (OrdTuple OrdInt OrdInt), key, map: mp })
              | localVarName key == Just targetVar -> onlySafe mp
            Just (MapMember { keyKind: Just (OrdTuple OrdInt OrdInt), key, map: mp })
              | localVarName key == Just targetVar -> onlySafe mp
            Just (MapInsert { keyKind: Just (OrdTuple OrdInt OrdInt), key, val: v, map: mp })
              | localVarName key == Just targetVar -> onlySafe v && onlySafe mp
            Just (MapDelete { keyKind: Just (OrdTuple OrdInt OrdInt), key, map: mp })
              | localVarName key == Just targetVar -> onlySafe mp
            _ -> Array.all onlySafe (exprChildren e)
  in hasKeyUse rootExpr && onlySafe rootExpr

shadowReuseVars :: Array String -> ReuseContext -> ReuseContext
shadowReuseVars names ctx =
  Array.foldl (\r p ->
    if p == "_" then r
    else
      let s = sanitizeIdent p
      in if Set.member s r.borrowedStrVars
          || Set.member s r.borrowedAdtVars
          || Set.member s r.borrowedRcAdtVars
          || Set.member s r.borrowedRefValVars
          || Set.member s r.stackStrVars
          || Map.member s r.directRecPtrVars
          || Map.member s r.borrowedTupleVars
          || Map.member s r.borrowedFlagTupleVars
          || Map.member s r.flatMapVars
          || Map.member s r.linearLoopMaps
          || Map.member s r.stackListParams
          || Map.member s r.twoListQueues
          || Map.member s r.unboxedVars
          || Map.member s r.intRefVars
          || Map.member s r.intSTArrVars
          || Map.member s r.intArraySliceVars
          || Map.member s r.numArraySliceVars
          || Map.member s r.boxedArraySliceVars
          || Map.member s r.adtArraySliceVars
          || isJust r.countedLoopBounds
          || Map.member s r.downcastAdtVars
          || Map.member s r.downcastMaybeAdtVars
          || not (Map.isEmpty r.hoistedCtorFields)
          || Map.member s r.scalarizedRecExitVars
          || Map.member s r.hoParamVars
          || Map.member s r.knownValPayloadTys
          || Map.member s r.localDirectFns
          || Array.any (\lf -> Array.elem s lf.captures) (Array.fromFoldable (Map.values r.localDirectFns))
          || Map.member s r.stWorkerSpecs
          || Array.any (\sw -> Array.elem s sw.captures) (Array.fromFoldable (Map.values r.stWorkerSpecs))
          || not (Map.isEmpty r.provenIntCtorVars)
          || Map.member s r.loopAlwaysOkCtor then
          r
            { borrowedStrVars = Set.delete s r.borrowedStrVars
            , stackStrVars = Set.delete s r.stackStrVars
            , knownAsciiStrVars = Map.delete s r.knownAsciiStrVars
            , borrowedAdtVars = Set.delete s r.borrowedAdtVars
            , borrowedRcAdtVars = Set.delete s r.borrowedRcAdtVars
            , borrowedRefValVars = Set.delete s r.borrowedRefValVars
            , directRecPtrVars = Map.delete s r.directRecPtrVars
            , borrowedTupleVars = Map.delete s r.borrowedTupleVars
            , borrowedFlagTupleVars = Map.delete s r.borrowedFlagTupleVars
            , flatMapVars = Map.delete s r.flatMapVars
            , linearLoopMaps = Map.delete s r.linearLoopMaps
            , stackListParams = Map.delete s r.stackListParams
            , twoListQueues = Map.delete s r.twoListQueues
            , unboxedVars = Map.delete s r.unboxedVars
            , intRefVars = Map.delete s r.intRefVars
            , intSTArrVars = Map.delete s r.intSTArrVars
            , intArraySliceVars = Map.delete s r.intArraySliceVars
            , int32SliceVars = Set.delete s r.int32SliceVars
            , numArraySliceVars = Map.delete s r.numArraySliceVars
            , boxedArraySliceVars = Map.delete s r.boxedArraySliceVars
            , adtArraySliceVars = Map.delete s r.adtArraySliceVars
            , countedLoopBounds = r.countedLoopBounds >>= \clb ->
                if s == clb.idxVar then Nothing
                else Just (clb { invariantIntVars = Set.delete s clb.invariantIntVars, idxAliases = Map.filter (\co -> co.base /= Just s) (Map.delete s clb.idxAliases) })
            , downcastAdtVars = Map.delete s r.downcastAdtVars
            , downcastMaybeAdtVars = Map.delete s r.downcastMaybeAdtVars
            , hoistedCtorFields = Map.filter (\hf -> hf.baseVar /= s) r.hoistedCtorFields
            , scalarizedRecExitVars = Map.delete s r.scalarizedRecExitVars
            , hoParamVars = Map.delete s r.hoParamVars
            , knownValPayloadTys = Map.delete s r.knownValPayloadTys
            , localDirectFns = Map.filter (\lf -> not (Array.elem s lf.captures)) (Map.delete s r.localDirectFns)
            , stWorkerSpecs = Map.filter (\sw -> not (Array.elem s sw.captures)) (Map.delete s r.stWorkerSpecs)
            , provenIntCtorVars = Map.filter (\pi -> pi.varName /= s) r.provenIntCtorVars
            , loopAlwaysOkCtor = Map.delete s r.loopAlwaysOkCtor
            }
        else r
  ) ctx names

isDeadPureNullary :: NeutralExpr -> Boolean
isDeadPureNullary e = case stripCodegenWrappers e of
  NeutralExpr (CtorSaturated _ _ _ _ fs) -> Array.null fs
  NeutralExpr (Lit (LitInt _)) -> true
  NeutralExpr (Lit (LitNumber _)) -> true
  NeutralExpr (Lit (LitBoolean _)) -> true
  NeutralExpr (Lit (LitChar _)) -> true
  NeutralExpr (Lit (LitString _)) -> true
  _ -> false

substLocalVar :: String -> NeutralExpr -> NeutralExpr -> NeutralExpr
substLocalVar target repl = go
  where
  identOf mbId lvl = case mbId of
    Just (Ident n) -> sanitizeIdent n
    Nothing -> "lvl_" <> show (unwrap lvl)
  go e@(NeutralExpr syn) =
    if not (Set.member target (freeVariables e)) then e
    else case syn of
      Local mbId lvl | identOf mbId lvl == target -> repl
      Let mbId lvl v b ->
        let nm = identOf mbId lvl
        in NeutralExpr (Let mbId lvl (go v) (if nm == target then b else go b))
      EffectBind mbId lvl v b ->
        let nm = identOf mbId lvl
        in NeutralExpr (EffectBind mbId lvl (go v) (if nm == target then b else go b))
      Abs ps b ->
        if Array.any (\(Tuple m l) -> identOf m l == target) (NonEmptyArray.toArray ps) then e
        else NeutralExpr (Abs ps (go b))
      UncurriedAbs ps b ->
        if Array.any (\(Tuple m l) -> identOf m l == target) ps then e
        else NeutralExpr (UncurriedAbs ps (go b))
      UncurriedEffectAbs ps b ->
        if Array.any (\(Tuple m l) -> identOf m l == target) ps then e
        else NeutralExpr (UncurriedEffectAbs ps (go b))
      LetRec l bs b ->
        if Array.any (\(Tuple (Ident n) _) -> sanitizeIdent n == target) (NonEmptyArray.toArray bs) then e
        else NeutralExpr (LetRec l (map (\(Tuple n v) -> Tuple n (go v)) bs) (go b))
      _ -> NeutralExpr (map go syn)
