-- | Core BackendSyntax predicates, call-group helpers, and re-export hub for `Purust.CodeGen.Ir.*`.
module Purust.CodeGen.Ir.Core
  ( printType
  , alwaysDiverges
  , hasTailSelfCall
  , module TailJoinReExport
  , buildCallBindingGroupAt
  , shapeFunctionType
  , exprSizeWithin
  , alignDiscardedCallbackArgs
  , viewSliceOf
  , rangeApplication
  , isUnconvertedLocal
  , nullaryValue
  , module Int32ReExport
  , module TypeInferReExport
  , module AltJoinReExport
  , module KeyOrdReExport
  , module Purust.CodeGen.ReuseContextOps
  ) where

import Prelude
import Data.Array as Array
import Data.Array.NonEmpty as NonEmptyArray
import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe)
import Data.Newtype (unwrap)
import Data.Set as Set
import Data.String as String
import Data.String.Pattern (Pattern(..))
import Data.Tuple (Tuple(..))
import PureScript.Backend.Optimizer.CoreFn (ExprType(..), Ident(..), Qualified(..))
import PureScript.Backend.Optimizer.CoreFn as CoreFn
import PureScript.Backend.Optimizer.Semantics (NeutralExpr(..))
import PureScript.Backend.Optimizer.Syntax (BackendOperator(..), BackendOperator2(..), BackendSyntax(..), Pair(..))
import PureScript.Backend.Optimizer.Syntax as Syn
import Purust.CodeGen.Ir.AltJoin (annotateScopedResult, checkAltJoinTree, directSelfCallsOnly, effectResultType, extractPartialPeekCall, extractPartialPokeCall, extractPeekImplCall, extractPopImplCall, extractStateValueBody, extractTryImplCall, isClassDictType, isEitherTagTest, isKnownMonadRec, isMaybeNothing, isMaybeTagTest, isPureClosedExpr, isSTType, matchAltJoinBody, matchBalancedSlabCall, shouldUseStackStr, unwrapEffectResultTy) as AltJoinReExport
import Purust.CodeGen.Ir.Int32 (bodyTooLargeOrNestedForInt32, bodyUsesInt32Ops, exprSmallIntBound, exprSmallIntBoundWith, extractUncurriedAbs, flattenLambda, hasDirectUncurriedVarCall, isExactInt32Mul, isExactInt32MulWith, isLargeIntMulLiteral, isNativeInt32Expr, isNativeInt32ExprWith, literalPositiveInt32, literalPowerOfTwoMask, maxExactMulSmallBound, paramName, unsafeInt32Vars, varsUsedInInt32Ops) as Int32ReExport
import Purust.CodeGen.Ir.KeyOrd (allDirectRecPropsValid, boxedTyForUnboxed, collectAppSpine, countDirectPropReads, emitStackTupleKeyPart, eqPureKeyExpr, hasLitRecordMentioning, isStackMod, isStateIdAppExpr, keyOrdTupleRefCmpBody, keyOrdValueCmpBody, matchIntRefRead, matchLinearLetUpdate, matchScalarRefRead, refinedRetMatchesUnboxed, stackUpdateFreeVars, stackUpdateHasSame, unboxRet, varUsedOnlyAsOrdTupleIntIntKey) as KeyOrdReExport
import Purust.CodeGen.Ir.TailJoin (matchTailUnitJoin)
import Purust.CodeGen.Ir.TailJoin (tcoLoopHead) as TailJoinReExport
import Purust.CodeGen.Ir.TypeInfer (applicationResultType, containsIdentifier, dedupArgs, inferTypeExpr, printAST, replaceIdentifier) as TypeInferReExport
import Purust.CodeGen.Ir.TypeInfer (inferTypeExpr)
import Purust.CodeGen.Prelude (maxNativeFunctionArity)
import Purust.CodeGen.ReuseContextOps (clearBranchTargets, clearNestedFnLocals, clearValueTargets, closureCloneOutsideExpr, enterClosureScope, isDeadPureNullary, shadowLocalVars, shadowReuseVars, substLocalVar) as Purust.CodeGen.ReuseContextOps
import Purust.CodeGen.TypeRepr (boxUnbox, codegenExprTypeWithValueEnums, directCallName, exprChildren, extractAllArgTypes, extractFinalRetType, freeVariables, getTyPrefix, localIdentOf, sanitizeIdent, stripCodegenWrappers, unwrapType)
import Purust.CodeGen.TypeRepr.InlineJoin (inlineBranchAppLet, inlineJoinThunk)
import Purust.CodeGen.Types (ArrayView, LoopContext)
import Purust.DataLayout (ValueEnums)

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
hasTailSelfCall currentMod mbLoop = go 16
  where
  callee (NeutralExpr (Typed _ inner)) = callee inner
  callee (NeutralExpr (Syn.TypeApp inner _)) = callee inner
  callee (NeutralExpr (Var qualified@(Qualified _ (Ident name)))) =
    Just (getTyPrefix currentMod qualified <> sanitizeIdent name)
  callee (NeutralExpr (Local (Just (Ident name)) _)) = Just (sanitizeIdent name)
  callee _ = Nothing

  go rem (NeutralExpr syntax) = case syntax of
    Typed _ inner -> go rem inner
    Syn.TypeApp inner _ -> go rem inner
    EffectDefer inner -> go rem inner
    EffectBind _ _ _ body -> go rem body
    Let mbId lvl val body ->
      let nm = localIdentOf mbId lvl
      in go rem body
           || case matchTailUnitJoin nm val body of
                Just joinBody -> go rem joinBody
                Nothing ->
                  if rem <= 0 then false
                  else case inlineJoinThunk nm val body of
                    Just inlined -> go (rem - 1) inlined
                    Nothing -> case inlineBranchAppLet nm val body of
                      Just inlined -> go (rem - 1) inlined
                      Nothing -> false
    LetRec _ _ body -> go rem body
    Branch branches fallback -> go rem fallback || Array.any (\(Pair _ body) -> go rem body) (NonEmptyArray.toArray branches)
    PrimOp (Op2 OpBooleanAnd _ rhs) -> go rem rhs
    PrimOp (Op2 OpBooleanOr _ rhs) -> go rem rhs
    App fn args -> case mbLoop, callee fn of
      Just loop, Just name -> loop.tco && name == loop.name && NonEmptyArray.length args == Array.length loop.params
      _, _ -> false
    UncurriedApp fn args -> case mbLoop, callee fn of
      Just loop, Just name -> loop.tco && name == loop.name && Array.length args == Array.length loop.params
      _, _ -> false
    _ -> false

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
