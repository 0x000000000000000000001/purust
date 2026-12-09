-- | Function application emission (genApp) and typed traversal call lowering.
module Purust.CodeGen.AppEmit
  ( typedTraversalCall
  , genApp
  ) where

import Prelude
import Control.Alternative (guard)
import PureScript.Backend.Optimizer.Syntax (BackendSyntax(..), BackendAccessor(..), BackendOperator(..), BackendOperator2(..), BackendOperatorNum(..))
import PureScript.Backend.Optimizer.Syntax as Syn
import PureScript.Backend.Optimizer.Semantics (NeutralExpr(..))
import Purust.CodeGen.Prelude (maxNativeFunctionArity)
import Purust.RecordLayouts (fieldKindBoxExpr, fieldKindExprType, lookupRecordFieldKind)
import Purust.DataLayout (ValueEnums, isValueEnum)
import Purust.Utf16 (rustStrLiteral)
import PureScript.Backend.Optimizer.CoreFn (ExprType(..), Ident(..), Literal(..), ModuleName(..), ProperName(..), Qualified(..))
import Data.String as String
import Data.Array as Array
import Data.Array.NonEmpty as NonEmptyArray
import Data.Traversable (traverse)
import Data.Newtype (unwrap)
import Data.Tuple (Tuple(..))
import Data.Set as Set
import Data.Map as Map
import Data.String.Pattern (Pattern(..), Replacement(..))
import Data.Maybe (Maybe(..), fromMaybe, isJust, isNothing)
import Purust.CodeGen.Types (FlatMapKind(..), LinearLoopMapKind(..), TwoListQueueUpdate(..), ReuseContext, LoopContext, FusedOptCall(..), EmitExprFn)
import Purust.CodeGen.TypeRepr (closedRecordStruct, unwrapType, codegenExprTypeWithValueEnums, boxUnbox, extractAllArgTypes, extractFinalRetType, extractAbsParams, getTyPrefix, uncurriedFnArity, stripCodegenWrappers, directCallName, localVarName, freeVariables, fieldBase, recordFieldIdent, sanitizeIdent, boxUnboxedRet)
import Purust.CodeGen.IrCore (applicationResultType, alignDiscardedCallbackArgs, isExactInt32Mul, flattenLambda, isNativeInt32Expr, viewSliceOf, rangeApplication, isUnconvertedLocal, inferTypeExpr, dedupArgs, stackUpdateHasSame, stackUpdateFreeVars, boxedTyForUnboxed, unboxRet)
import Purust.CodeGen.IrAnalysis (loopInt32Vars, argLoopContext, extractFusedPeekBranch, matchFusedOptCall, disjointTupleMoveVars)
import Purust.CodeGen.ListAnalysis (matchStackListUpdate, queueAliasesFor, matchTwoListQueueUpdate)
import Purust.CodeGen.LoopAnalysis (borrowedReadVars, isBorrowableLocal, convertUnboxedRet, emitUnboxedVarAs)
import Purust.CodeGen.AbsEmit (emitInt32Expr, tryEmitAdaptedAbs)
import Purust.CodeGen.ListEmit (emitStackListUpdate, emitTwoListQueueUpdate)
import Purust.CodeGen.MapEmit (emitLinearMapUpdate)

-- A known foreign array helper applied to a statically known callback runs as
-- a monomorphic loop. The callback is emitted inside the caller's crate, so
-- neither the per-element dispatch nor the boxed accumulator survives, while
-- the array representation itself stays unchanged. A range producer stays
-- virtual, so a fused pipeline never materializes an intermediate array.
typedTraversalCall :: EmitExprFn -> Map.Map String String -> ValueEnums -> String -> Set.Set String -> ReuseContext -> Maybe LoopContext -> Map.Map String ExprType -> Map.Map String (Array (Tuple String ExprType)) -> Map.Map String ExprType -> Set.Set String -> Array NeutralExpr -> Array String -> NeutralExpr -> Maybe (Tuple ExprType String)
typedTraversalCall emitExpr renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound alive argsArray argsCodeArray fn = case calleeName fn of
  Just callee -> case argsArray of
    [ cbArg, initArg, xsArg ] | callee == "Data_Foldable_foldlArray" -> foldTraversal "foldl" true cbArg initArg xsArg
    [ cbArg, initArg, xsArg ] | callee == "Data_Foldable_foldrArray" -> foldTraversal "foldr" false cbArg initArg xsArg
    [ predArg, xsArg ] | callee == "Data_Array_filterImpl" -> filterTraversal predArg xsArg
    [ predArg, xsArg ] | callee == "Data_Array_anyImpl" -> anyAllTraversal "any" predArg xsArg
    [ predArg, xsArg ] | callee == "Data_Array_allImpl" -> anyAllTraversal "all" predArg xsArg
    [ xsArg, idxArg ] | callee == "Data_Array_unsafeIndexImpl" -> unsafeIndexTraversal xsArg idxArg
    _ -> Nothing
  Nothing -> Nothing
  where
  infer ty = inferTypeExpr currentMod aritiesMap globalClassFields bound ty

  rustTy ty = codegenExprTypeWithValueEnums valueEnums currentMod false ty

  primitiveTy ty = case rustTy ty of
    "i64" -> Just ty
    "f64" -> Just ty
    "bool" -> Just ty
    "char" -> Just ty
    _ -> Nothing

  -- A boxed Value is a valid callback representation too: the generic
  -- callbacks are compiled that way, so a virtual producer can be consumed
  -- without materializing it.
  representableTy ty = isJust (primitiveTy ty) || rustTy ty == "crate::UnknownType"

  stripExpr = stripCodegenWrappers
  calleeName = directCallName currentMod

  arrayElement ty = case unwrapType ty of
    Array el -> Just el
    _ -> Nothing

  -- The element type of an array argument: its own annotation when PBO kept
  -- one, otherwise the declared result of a producer call such as rangeImpl.
  arrayElementFromExpr expr = case arrayElement (infer expr) of
    Just el -> Just el
    Nothing -> case stripExpr expr of
      NeutralExpr (UncurriedApp producer _) -> do
        callee <- calleeName producer
        declared <- Map.lookup callee aritiesMap
        case unwrapType declared of
          ADT _ fqn args ->
            case Array.last fqn of
              Just fnName | String.indexOf (Pattern "Fn") fnName == Just 0 -> case Array.last args of
                Just retTy -> arrayElement retTy
                Nothing -> Nothing
              _ -> Nothing
          _ -> Nothing
      _ -> Nothing

  functionParts ty = case unwrapType ty of
    Func argTys retTy -> Just (Tuple argTys retTy)
    _ -> Nothing

  -- An erased callback signature still matches a concrete instantiation: the
  -- call's well-typedness fixes the element and accumulator types.
  matchesAny left right = left == right || left == Any || right == Any

  -- Emit the callback as a concrete Rust closure. A global native function is
  -- called directly once its declared signature matches the instantiated one;
  -- a capture-free lambda has its body emitted with the parameters bound.
  callableFor argTys retTy arg = case stripExpr arg of
    NeutralExpr (Var q@(Qualified _ (Ident name))) ->
      let fullName = getTyPrefix currentMod q <> sanitizeIdent name
          declared = Map.lookup fullName aritiesMap
          sameRust left right = rustTy left == rustTy right
      in case declared >>= functionParts of
        Just (Tuple declArgs declRet)
          | Array.length declArgs == Array.length argTys
          , Array.all identity (Array.zipWith sameRust declArgs argTys)
          , sameRust declRet retTy
          , Array.all representableTy argTys
          , representableTy retTy ->
              let names = Array.mapWithIndex (\i _ -> "__purust_cb_" <> show i) argTys
                  params = String.joinWith ", " (Array.zipWith (\n ty -> n <> ": " <> rustTy ty) names argTys)
                  callArgs = String.joinWith ", " names
              in Just ("move |" <> params <> "| " <> fullName <> "(" <> callArgs <> ")")
        _ -> Nothing
    NeutralExpr (Abs _ _) -> flattenLambda arg >>= \(Tuple names body) -> inlineLambda (map (\n -> if String.null n then "_" else n) names) body
    NeutralExpr (UncurriedAbs _ _) -> flattenLambda arg >>= \(Tuple names body) -> inlineLambda (map (\n -> if String.null n then "_" else n) names) body
    _ -> Nothing
    where
    inlineLambda names body =
      let bound' = Map.union (Map.fromFoldable (Array.zip names argTys)) bound
      in if Array.length names /= Array.length argTys
           then Nothing
           else if not (Array.all representableTy argTys) || not (representableTy retTy)
             then Nothing
             else
               let bodyVars = freeVariables body
                   paramsSet = Set.fromFoldable names
               in if not (Set.isEmpty (Set.difference bodyVars paramsSet)) then Nothing
                  else
                    let bodyCode = emitExpr renames valueEnums currentMod allZeroArity reuseContext Nothing aritiesMap globalClassFields bound' alive false body
                        bodyTy = inferTypeExpr currentMod aritiesMap globalClassFields bound' body
                    in if bodyTy /= retTy then Nothing
                       else
                         let converted = boxUnbox renames valueEnums globalClassFields currentMod retTy bodyTy bodyCode
                             paramsCode = String.joinWith ", " (Array.zipWith (\n ty -> n <> ": " <> rustTy ty) names argTys)
                         in Just ("move |" <> paramsCode <> "| " <> converted)

  rangeArgs = rangeApplication currentMod

  -- Split a known associative integer operation so its reduction can use
  -- independent accumulators. The declared signature must be exactly Int.
  associativeFold arg = case stripExpr arg of
    NeutralExpr (Var q@(Qualified _ (Ident name))) ->
      let fullName = getTyPrefix currentMod q <> sanitizeIdent name
      in case Map.lookup fullName aritiesMap >>= functionParts of
        Just (Tuple [ a, b ] ret) | a == Int && b == Int && ret == Int ->
          case fullName of
            "Data_Semiring_intAdd" -> Just "sum"
            "Data_Semiring_intMul" -> Just "product"
            _ -> Nothing
        _ -> Nothing
    -- `\a b -> a + b` (either order, curried or not) is the same reduction.
    NeutralExpr (Abs _ _) ->
      let isLocal name e = case stripExpr e of
            NeutralExpr (Local (Just (Ident n)) _) -> sanitizeIdent n == name
            _ -> false
      in case flattenLambda arg of
        Just (Tuple [ p0, p1 ] body) | not (String.null p0) && not (String.null p1) ->
          let used = freeVariables body
              paramsOnly = Set.fromFoldable [ p0, p1 ]
          in if not (Set.isEmpty (Set.difference used paramsOnly))
               then Nothing
               else case stripExpr body of
                 NeutralExpr (PrimOp (Op2 op a b)) ->
                   let kind = case op of
                         OpIntNum OpAdd -> Just "sum"
                         OpIntNum OpMultiply -> Just "product"
                         _ -> Nothing
                   in if (isLocal p0 a && isLocal p1 b) || (isLocal p1 a && isLocal p0 b) then kind else Nothing
                 _ -> Nothing
        _ -> Nothing
    _ -> Nothing

  uncurriedAppArgs name expr = case stripExpr expr of
    NeutralExpr (UncurriedApp producer args) | Just name' <- calleeName producer, name' == name -> Just args
    _ -> Nothing

  filterApp expr = case uncurriedAppArgs "Data_Array_filterImpl" expr of
    Just [ predArg, innerXs ] -> Just (Tuple predArg innerXs)
    _ -> Nothing

  replicateApp expr = case uncurriedAppArgs "Data_Array_replicateImpl" expr of
    Just [ countArg, valueArg ] -> Just (Tuple countArg valueArg)
    _ -> Nothing

  -- A range producer (possibly filtered) can stay virtual: its bounds are
  -- evaluated in argument order and the consumers below iterate it directly.
  rangePipeline expr = case filterApp expr of
    Just (Tuple predArg innerXs) -> case rangeArgs innerXs of
      Just (Tuple startArg endArg) -> Just { startArg, endArg, pred: Just predArg }
      Nothing -> Nothing
    Nothing -> case rangeArgs expr of
      Just (Tuple startArg endArg) -> Just { startArg, endArg, pred: Nothing }
      Nothing -> Nothing

  argCodeFor later expr = emitExpr renames valueEnums currentMod allZeroArity reuseContext Nothing aritiesMap globalClassFields bound (Set.union alive (freeVariables later)) false expr

  rangeCodes startArg endArg =
    let startCode = argCodeFor endArg startArg
        endCode = argCodeFor (NeutralExpr (Lit (LitInt 0))) endArg
    in Tuple startCode endCode

  foldTraversal helperName leftToRight cbArg initArg xsArg = do
    accTy <- primitiveTy (infer initArg)
    Tuple cbArgs cbRet <- functionParts (infer cbArg)
    if Array.length cbArgs /= 2 || not (matchesAny cbRet accTy)
      then Nothing
      else do
        let first = fromMaybe Any (Array.index cbArgs 0)
            second = fromMaybe Any (Array.index cbArgs 1)
            initCode = fromMaybe "" (Array.index argsCodeArray 1)

            -- A range producer (optionally filtered) stays virtual.
            rangeFold = case rangePipeline xsArg of
              Just pipeline | leftToRight && matchesAny first accTy && matchesAny second Int -> do
                let Tuple startCode endCode = rangeCodes pipeline.startArg pipeline.endArg
                case associativeFold cbArg, accTy == Int of
                  Just "sum", true -> case pipeline.pred of
                    Just predArg -> do
                      predC <- callableFor [ Int ] Boolean predArg
                      pure (Tuple accTy ("purust_core::typed::sum_filter_range(" <> startCode <> ", " <> endCode <> ", " <> initCode <> ", " <> predC <> ")"))
                    Nothing ->
                      pure (Tuple accTy ("purust_core::typed::sum_range(" <> startCode <> ", " <> endCode <> ", " <> initCode <> ")"))
                  Just "product", true -> case pipeline.pred of
                    Just predArg -> do
                      predC <- callableFor [ Int ] Boolean predArg
                      pure (Tuple accTy ("purust_core::typed::product_filter_range(" <> startCode <> ", " <> endCode <> ", " <> initCode <> ", " <> predC <> ")"))
                    Nothing ->
                      pure (Tuple accTy ("purust_core::typed::product_range(" <> startCode <> ", " <> endCode <> ", " <> initCode <> ")"))
                  _, _ -> do
                    foldC <- callableFor [ accTy, Int ] accTy cbArg
                    case pipeline.pred of
                      Just predArg -> do
                        predC <- callableFor [ Int ] Boolean predArg
                        pure (Tuple accTy ("purust_core::typed::foldl_filter_range::<i64, " <> rustTy accTy <> ", _, _>(" <> startCode <> ", " <> endCode <> ", " <> initCode <> ", " <> predC <> ", " <> foldC <> ")"))
                      Nothing ->
                        pure (Tuple accTy ("purust_core::typed::foldl_range::<i64, " <> rustTy accTy <> ", _>(" <> startCode <> ", " <> endCode <> ", " <> initCode <> ", " <> foldC <> ")"))
              _ -> Nothing

            -- A replicated element folds without materializing the array.
            -- An erased element type keeps the boxed representation, which is
            -- exactly what the generic callback expects.
            replicatedFold = do
              Tuple countArg valueArg <- replicateApp xsArg
              if not (leftToRight && matchesAny first accTy)
                then Nothing
                else do
                  closure <- callableFor [ accTy, second ] accTy cbArg
                  let countCode = argCodeFor valueArg countArg
                      valueCode = argCodeFor (NeutralExpr (Lit (LitInt 0))) valueArg
                  pure (Tuple accTy ("purust_core::typed::foldl_replicate::<" <> rustTy second <> ", " <> rustTy accTy <> ", _>(" <> countCode <> ", " <> valueCode <> ", " <> initCode <> ", " <> closure <> ")"))

            -- A filtered array can also stay virtual: one loop tests the
            -- predicate and folds the retained elements.
            filteredFold = do
              Tuple predArg innerXs <- filterApp xsArg
              if not leftToRight then Nothing else do
                elTy <- arrayElementFromExpr innerXs
                _ <- primitiveTy elTy
                if not (matchesAny first accTy && matchesAny second elTy)
                  then Nothing
                  else do
                    let xsCode = argCodeFor (NeutralExpr (Lit (LitInt 0))) innerXs
                    predC <- callableFor [ elTy ] Boolean predArg
                    -- A known associative integer operation accumulates
                    -- without the per-element callback.
                    if isJust (associativeFold cbArg) && accTy == Int && elTy == Int
                      then do
                        let helper = if associativeFold cbArg == Just "product" then "product_filter_array" else "sum_filter_array"
                        pure (Tuple accTy ("purust_core::typed::" <> helper <> "(" <> xsCode <> ", " <> initCode <> ", " <> predC <> ")"))
                      else do
                        foldC <- callableFor [ accTy, elTy ] accTy cbArg
                        pure (Tuple accTy ("purust_core::typed::foldl_filter::<" <> rustTy elTy <> ", " <> rustTy accTy <> ", _, _>(" <> xsCode <> ", " <> initCode <> ", " <> predC <> ", " <> foldC <> ")"))

            arrayFold = do
              elTy <- arrayElementFromExpr xsArg
              _ <- primitiveTy elTy
              if not ((if leftToRight then matchesAny first accTy && matchesAny second elTy else matchesAny first elTy && matchesAny second accTy))
                then Nothing
                else do
                  let xsCode = fromMaybe "" (Array.index argsCodeArray 2)
                  -- A known associative integer operation accumulates
                  -- without the per-element callback.
                  if leftToRight && isJust (associativeFold cbArg) && accTy == Int && elTy == Int
                    then do
                      let helper = if associativeFold cbArg == Just "product" then "product_array" else "sum_array"
                      pure (Tuple accTy ("purust_core::typed::" <> helper <> "(" <> xsCode <> ", " <> initCode <> ")"))
                    else do
                      let ordered = if leftToRight then [ accTy, elTy ] else [ elTy, accTy ]
                      closure <- callableFor ordered accTy cbArg
                      let call = "purust_core::typed::" <> helperName <> "::<" <> rustTy elTy <> ", " <> rustTy accTy <> ", _>(" <> xsCode <> ", " <> initCode <> ", " <> closure <> ")"
                      pure (Tuple accTy call)
        case rangeFold of
          Just result -> Just result
          Nothing -> case replicatedFold of
            Just result -> Just result
            Nothing -> case filteredFold of
              Just result -> Just result
              Nothing -> arrayFold

  filterTraversal predArg xsArg = case rangePipeline xsArg of
    Just pipeline | isNothing pipeline.pred -> do
      predC <- callableFor [ Int ] Boolean predArg
      let Tuple startCode endCode = rangeCodes pipeline.startArg pipeline.endArg
      pure (Tuple (Array Int) ("purust_core::typed::filter_range::<i64, _>(" <> startCode <> ", " <> endCode <> ", " <> predC <> ")"))
    _ -> case replicateApp xsArg of
      Just (Tuple countArg valueArg) -> do
        -- An erased element type keeps the boxed representation, which is
        -- exactly what the generic predicate expects.
        let elTy = case arrayElementFromExpr xsArg of
              Just el | isJust (primitiveTy el) -> el
              _ -> Any
        closure <- callableFor [ elTy ] Boolean predArg
        let countCode = argCodeFor valueArg countArg
            valueCode = argCodeFor (NeutralExpr (Lit (LitInt 0))) valueArg
        pure (Tuple (Array elTy) ("purust_core::typed::filter_replicate::<" <> rustTy elTy <> ", _>(" <> countCode <> ", " <> valueCode <> ", " <> closure <> ")"))
      _ -> do
        elTy <- arrayElementFromExpr xsArg
        _ <- primitiveTy elTy
        closure <- callableFor [ elTy ] Boolean predArg
        let xsCode = fromMaybe "" (Array.index argsCodeArray 1)
            call = "purust_core::typed::filter::<" <> rustTy elTy <> ", _>(" <> xsCode <> ", " <> closure <> ")"
        pure (Tuple (Array elTy) call)

  -- An `Array Int` read copies the integer instead of the boxed element, and a
  -- loop view reads the borrowed slice directly.
  unsafeIndexTraversal xsArg idxArg = case viewSliceOf mbLoop xsArg of
    Just view -> case view.elemVar of
      Just ev | localVarName idxArg == Just ev.idxVar ->
        if view.int32 then
          pure (Tuple Int ("(*" <> ev.elVar <> " as i64)"))
        else if not view.boxed then
          pure (Tuple Int ("*" <> ev.elVar))
        else if unwrapType (infer xsArg) == Array Int then
          pure (Tuple Int ("match " <> ev.elVar <> " { purust_core::Value::Int(__n) => *__n, __v => __v.unwrap_int_slow() }"))
        else
          pure (Tuple Any (ev.elVar <> ".clone()"))
      _ -> do
        let int32s = loopInt32Vars mbLoop
            idxCode = if not (Set.isEmpty int32s) && isNativeInt32Expr int32s idxArg
              then emitInt32Expr emitExpr renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound alive idxArg
              else emitExpr renames valueEnums currentMod allZeroArity reuseContext (argLoopContext mbLoop) aritiesMap globalClassFields bound alive false idxArg
            idxUsize = "(" <> idxCode <> ") as usize"
        if view.int32 then
          pure (Tuple Int ("(" <> view.arg <> "[" <> idxUsize <> "] as i64)"))
        else if not view.boxed then
          pure (Tuple Int (view.arg <> "[" <> idxUsize <> "]"))
        else if unwrapType (infer xsArg) == Array Int then
          pure (Tuple Int ("match &" <> view.arg <> "[" <> idxUsize <> "] { purust_core::Value::Int(__n) => *__n, __v => __v.unwrap_int_slow() }"))
        else
          pure (Tuple Any (view.arg <> "[" <> idxUsize <> "].clone()"))
    Nothing ->
      if unwrapType (infer xsArg) == Array Int
        then do
          -- The accessor borrows the receiver: keep the variable alive without
          -- cloning the buffer reference on every read.
          let int32s = loopInt32Vars mbLoop
              xsCode = emitExpr renames valueEnums currentMod allZeroArity reuseContext (argLoopContext mbLoop) aritiesMap globalClassFields bound (Set.difference alive (borrowedReadVars xsArg)) false xsArg
              idxCode = if not (Set.isEmpty int32s) && isNativeInt32Expr int32s idxArg
                then emitInt32Expr emitExpr renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound alive idxArg
                else emitExpr renames valueEnums currentMod allZeroArity reuseContext (argLoopContext mbLoop) aritiesMap globalClassFields bound alive false idxArg
          pure (Tuple Int ("(" <> xsCode <> ").array_get_int((" <> idxCode <> ") as usize)"))
        else Nothing

  -- Predicate scans over a known array or range stop at the first witness.
  anyAllTraversal helperName predArg xsArg = case rangePipeline xsArg of
    Just pipeline | isNothing pipeline.pred -> do
      predC <- callableFor [ Int ] Boolean predArg
      let Tuple startCode endCode = rangeCodes pipeline.startArg pipeline.endArg
      pure (Tuple Boolean ("purust_core::typed::" <> helperName <> "_range::<i64, _>(" <> startCode <> ", " <> endCode <> ", " <> predC <> ")"))
    _ -> do
      elTy <- arrayElementFromExpr xsArg
      _ <- primitiveTy elTy
      predC <- callableFor [ elTy ] Boolean predArg
      let xsCode = fromMaybe "" (Array.index argsCodeArray 1)
      pure (Tuple Boolean ("purust_core::typed::" <> helperName <> "_array::<" <> rustTy elTy <> ", _>(" <> xsCode <> ", " <> predC <> ")"))

genApp :: EmitExprFn -> Boolean -> Map.Map String String -> ValueEnums -> String -> Set.Set String -> ReuseContext -> Maybe LoopContext -> Map.Map String ExprType -> Map.Map String (Array (Tuple String ExprType)) -> Map.Map String ExprType -> Set.Set String -> ExprType -> NeutralExpr -> Array NeutralExpr -> String
genApp emitExpr _ renames valueEnums modNameStr allZeroArity callerReuseContext _ aritiesMap globalClassFields bound alive appTy fn [] =
    -- PBO's nullary case continuations and FFI Fn0 use the same boxed callback
    -- ABI: a dummy Unit argument, with the result boxed independently of it.
    let targetUnboxed = callerReuseContext.targetUnboxedRet
        reuseContext = if isNothing targetUnboxed then callerReuseContext else callerReuseContext { targetUnboxedRet = Nothing }
        fnTy = inferTypeExpr modNameStr aritiesMap globalClassFields bound fn
        fnCode = emitExpr renames valueEnums modNameStr allZeroArity reuseContext Nothing aritiesMap globalClassFields bound alive false fn
        boxedFn = boxUnbox renames valueEnums globalClassFields modNameStr Any fnTy fnCode
        res = boxUnbox renames valueEnums globalClassFields modNameStr appTy Any
          ("(" <> boxedFn <> ").call_func1(purust_core::Value::Unit)")
    in case targetUnboxed of
      Just uk -> unboxRet renames valueEnums globalClassFields modNameStr uk (boxUnbox renames valueEnums globalClassFields modNameStr (boxedTyForUnboxed uk) appTy res)
      Nothing -> res
genApp emitExpr isUncurried renames valueEnums modNameStr allZeroArity callerReuseContext mbLoop aritiesMap globalClassFields bound alive appTy fn originalArgs =
    let
        targetUnboxed = callerReuseContext.targetUnboxedRet
        reuseContext = if isNothing targetUnboxed then callerReuseContext else callerReuseContext { targetUnboxedRet = Nothing }
        getInner :: NeutralExpr -> NeutralExpr
        getInner (NeutralExpr (Typed _ inner)) = getInner inner
        getInner (NeutralExpr (Syn.TypeApp inner _)) = getInner inner
        getInner e = e

        isSpecialTypedInner :: NeutralExpr -> Boolean
        isSpecialTypedInner (NeutralExpr e) = case e of
          Abs _ _ -> true
          UncurriedAbs _ _ -> true
          UncurriedEffectAbs _ _ -> true
          Lit (LitRecord _) -> true
          Let _ _ _ _ -> true
          LetRec _ _ _ -> true
          PrimUndefined -> true
          Typed _ inner -> isSpecialTypedInner inner
          Syn.TypeApp inner _ -> isSpecialTypedInner inner
          _ -> false

        operandType :: NeutralExpr -> String
        operandType operand = codegenExprTypeWithValueEnums valueEnums modNameStr false
          (inferTypeExpr modNameStr aritiesMap globalClassFields bound operand)

        mbFnName = case getInner fn of
          NeutralExpr (Var (Qualified mbMod (Ident name))) ->
            let prefix = case mbMod of
                  Just (ModuleName mn) -> String.replaceAll (Pattern ".") (Replacement "_") mn
                  Nothing -> modNameStr
            in Just (prefix <> "_" <> sanitizeIdent name)
          NeutralExpr (Local (Just (Ident name)) _) -> Just (sanitizeIdent name)
          _ -> Nothing

        -- Calling a class-dictionary method on a borrowed local `Rc<Dict>` needs
        -- neither an `Rc::clone` of the dictionary nor a clone of the `FuncN` field
        -- (nor a throwaway `Typed` adapter when the method's own `FuncN` arity is
        -- already saturated).
        directDictMethod = case stripCodegenWrappers fn of
          rawAcc@(NeutralExpr (Accessor base (GetProp k)))
            | isBorrowableLocal operandType base
            , ADT _ _ _ <- unwrapType (inferTypeExpr modNameStr aritiesMap globalClassFields bound base)
            , accTy <- inferTypeExpr modNameStr aritiesMap globalClassFields bound rawAcc
            , Func argTys _ <- unwrapType accTy
            , arity <- Array.length argTys
            , arity > 0 && arity <= maxNativeFunctionArity
            , Array.length originalArgs >= arity
            , String.indexOf (Pattern ("purust_core::Func" <> show arity <> "<")) (operandType rawAcc) == Just 0 ->
                Just { base, field: k, accTy, argTys }
          _ -> Nothing

        -- When a boxed dynamic function (e.g. a polymorphic comparator parameter
        -- of type `Value`) is wrapped in `Typed (Func argTys retTy)` only to be
        -- called immediately with at least `arity` arguments, bypass the
        -- throwaway `FuncN::Shared` adapter and call `unwrap_funcN` directly.
        directDynamicFn = case directDictMethod, fn of
          Nothing, NeutralExpr (Typed _ _) ->
            let unwrapped = getInner fn
                fnTy = unwrapType (inferTypeExpr modNameStr aritiesMap globalClassFields bound fn)
            in case unwrapped, fnTy of
              NeutralExpr (Var _), _ -> Nothing
              _, Func argTys _
                | arity <- Array.length argTys
                , arity > 0
                , arity <= maxNativeFunctionArity
                , Array.length originalArgs >= arity
                , not (isSpecialTypedInner unwrapped)
                , operandType unwrapped == "crate::UnknownType" ->
                    Just { inner: unwrapped, arity }
              _, _ -> Nothing
          _, _ -> Nothing

        -- Same bypass when the inner expression is already a native `FuncN`
        -- with a different typed signature: call it directly at its own ABI
        -- instead of allocating a one-shot coercion closure.
        directTypedFunc = case directDictMethod, directDynamicFn, fn of
          Nothing, Nothing, NeutralExpr (Typed _ _) ->
            let unwrapped = getInner fn
                unwrappedTy = inferTypeExpr modNameStr aritiesMap globalClassFields bound unwrapped
            in case unwrapped, unwrapType unwrappedTy of
              NeutralExpr (Var _), _ -> Nothing
              _, Func argTys _
                | arity <- Array.length argTys
                , arity > 0
                , arity <= maxNativeFunctionArity
                , Array.length originalArgs >= arity
                , not (isSpecialTypedInner unwrapped)
                , operandType unwrapped /= operandType fn
                , String.indexOf (Pattern ("purust_core::Func" <> show arity <> "<")) (operandType unwrapped) == Just 0 ->
                    Just { inner: unwrapped, innerTy: unwrappedTy, argTys }
              _, _ -> Nothing
          _, _, _ -> Nothing

        calleeDefArgs = case mbLoop, mbFnName of
          Just loop, Just n | n == loop.name && Array.length originalArgs == Array.length loop.params ->
            case loop.impl of
              Just implInfo -> implInfo.paramTypes
              Nothing -> map (\p -> fromMaybe Any (Map.lookup (sanitizeIdent p) bound)) loop.params
          _, _ -> case directDictMethod of
            Just d -> d.argTys
            Nothing -> case directTypedFunc of
              Just tf -> tf.argTys
              Nothing -> case getInner fn of
                NeutralExpr (Var (Qualified mbMod (Ident name))) ->
                  let modPrefix = case mbMod of
                        Just (ModuleName mn) -> String.replaceAll (Pattern ".") (Replacement "_") mn <> "_"
                        Nothing -> String.replaceAll (Pattern ".") (Replacement "_") modNameStr <> "_"
                      fullName = modPrefix <> sanitizeIdent name
                      key = if fullName == "main" then "main" else fullName
                  in case Map.lookup key aritiesMap of
                    Just defTy | Array.length (extractAllArgTypes defTy) > 0 -> extractAllArgTypes defTy
                    _ -> extractAllArgTypes (inferTypeExpr modNameStr aritiesMap globalClassFields bound fn)
                _ -> case directDynamicFn of
                  Just { arity } -> Array.replicate arity Any
                  Nothing -> extractAllArgTypes (inferTypeExpr modNameStr aritiesMap globalClassFields bound fn)

        stripRedundantAnyTyped :: NeutralExpr -> NeutralExpr
        stripRedundantAnyTyped expr = case expr of
          NeutralExpr (Typed _ _) ->
            let inner = getInner expr
            in if not (isSpecialTypedInner inner) && operandType inner == "crate::UnknownType"
                 then inner
                 else expr
          _ -> expr

        argsArray = Array.mapWithIndex (\i arg ->
          let expectedTy = fromMaybe Any (Array.index calleeDefArgs i)
              alignClassLiteral expr = case expr of
                NeutralExpr (Typed _ inner) -> alignClassLiteral inner
                NeutralExpr (Lit (LitRecord _)) -> case unwrapType expectedTy of
                  ADT _ fqn _ | Map.member (String.joinWith "_" fqn) globalClassFields -> NeutralExpr (Typed expectedTy expr)
                  _ -> arg
                _ -> arg
              aligned = alignClassLiteral arg
              unwrappedForAny =
                if codegenExprTypeWithValueEnums valueEnums modNameStr false expectedTy == "crate::UnknownType"
                  then stripRedundantAnyTyped aligned
                  else aligned
          in alignDiscardedCallbackArgs expectedTy
            (inferTypeExpr modNameStr aritiesMap globalClassFields bound unwrappedForAny) unwrappedForAny) originalArgs
        buildCall :: ExprType -> String -> Int -> Tuple ExprType String
        buildCall accTy accCode idx = if idx >= Array.length argsCodeArray then Tuple accTy accCode else
            case unwrapType accTy of
              Func argTys retTy ->
                let arity = Array.length argTys
                in if arity > 0 && arity <= maxNativeFunctionArity then
                     let availableArgsCount = Array.length argsCodeArray - idx
                     in if availableArgsCount >= arity then
                          let passedArgs = Array.slice idx (idx + arity) argsCodeArray
                              boxedArgs = Array.mapWithIndex (\i argCode -> 
                                  let argTy = argTypeAt (idx + i)
                                      expectedTy = fromMaybe Any (Array.index argTys i)
                                  in boxUnbox renames valueEnums globalClassFields modNameStr expectedTy argTy argCode
                                ) passedArgs
                              nextCode = "(" <> accCode <> ").invoke(" <> String.joinWith ", " boxedArgs <> ")"
                          in buildCall retTy nextCode (idx + arity)
                        else
                          let missingCount = arity - availableArgsCount
                              passedArgs = Array.slice idx (Array.length argsCodeArray) argsCodeArray
                              boxedPassedArgs = Array.mapWithIndex (\i argCode -> 
                                  let argTy = argTypeAt (idx + i)
                                      expectedTy = fromMaybe Any (Array.index argTys i)
                                  in boxUnbox renames valueEnums globalClassFields modNameStr expectedTy argTy argCode
                                ) passedArgs
                              etaArgs = Array.mapWithIndex (\i _ -> "eta_" <> show i) (Array.replicate missingCount unit)
                              evalArgs = Array.mapWithIndex (\i _ -> "eval_arg_" <> show i) passedArgs
                              letArgsCode = Array.mapWithIndex (\i boxedArg -> "        let mut eval_arg_" <> show i <> " = " <> boxedArg <> ";\n") boxedPassedArgs
                              missingEtasTypes = Array.drop availableArgsCount argTys
                              innerArgs = evalArgs <> etaArgs
                              innerCall = "(_fn_eval).invoke(" <> String.joinWith ", " innerArgs <> ")"
                              etaArgsDecl = String.joinWith ", " (Array.mapWithIndex (\i eta -> "mut " <> eta <> ": " <> codegenExprTypeWithValueEnums valueEnums modNameStr false (fromMaybe Any (Array.index missingEtasTypes i))) etaArgs)
                              retTyStr = codegenExprTypeWithValueEnums valueEnums modNameStr true retTy
                              letFnCode = "        let _fn_eval = (" <> accCode <> ");\n"
                              clonesCode = String.joinWith "" (map (\arg -> "    let mut " <> arg <> " = " <> arg <> ".clone();\n") evalArgs)
                              closureCode = "purust_core::Func" <> show missingCount <> "::Shared(std::rc::Rc::new(move |" <> etaArgsDecl <> "| -> " <> retTyStr <> " {\n" <> clonesCode <> "    " <> innerCall <> "\n}))"
                              blockCode = "{\n" <> letFnCode <> String.joinWith "" letArgsCode <> "    " <> closureCode <> "\n}"
                          in Tuple (Func missingEtasTypes retTy) blockCode
                   else
                     let argCode = fromMaybe "" (Array.index argsCodeArray idx)
                         argTy = argTypeAt idx
                         boxedArg = boxUnbox renames valueEnums globalClassFields modNameStr Any argTy argCode
                     in buildCall Any ("(" <> accCode <> ").call_func1(" <> boxedArg <> ")") (idx + 1)
              ADT _ fqn typeArgs
                | Just fnArity <- uncurriedFnArity fqn typeArgs
                , Array.length argsCodeArray - idx >= fnArity ->
                    -- A Value::FuncN always stores Value parameters and a
                    -- Value result, so every argument is boxed and the call
                    -- yields a boxed value.
                    let passedArgs = Array.slice idx (idx + fnArity) argsCodeArray
                        boxedArgs = Array.mapWithIndex (\i argCode ->
                            let argTy = argTypeAt (idx + i)
                            in boxUnbox renames valueEnums globalClassFields modNameStr Any argTy argCode
                          ) passedArgs
                        nextCode = "(" <> accCode <> ").call_func" <> show fnArity <> "(" <> String.joinWith ", " boxedArgs <> ")"
                    in buildCall Any nextCode (idx + fnArity)
              _
                | isUncurried && idx == 0 && Array.length argsCodeArray > 0 && Array.length argsCodeArray <= maxNativeFunctionArity ->
                    let fnArity = Array.length argsCodeArray
                        boxedArgs = Array.mapWithIndex (\i argCode ->
                            let argTy = argTypeAt i
                            in boxUnbox renames valueEnums globalClassFields modNameStr Any argTy argCode
                          ) argsCodeArray
                        nextCode = "(" <> accCode <> ").call_func" <> show fnArity <> "(" <> String.joinWith ", " boxedArgs <> ")"
                    in buildCall Any nextCode fnArity
              _ ->
                let argCode = fromMaybe "" (Array.index argsCodeArray idx)
                    argTy = argTypeAt idx
                    boxedArg = boxUnbox renames valueEnums globalClassFields modNameStr Any argTy argCode
                in buildCall Any ("(" <> accCode <> ").call_func1(" <> boxedArg <> ")") (idx + 1)
        -- TAST retains the record -> native class type of a dictionary
        -- newtype constructor, even when PBO omits its private $Dict binding.
        -- Require the exact qualified class and constructor convention; a
        -- similarly named ordinary function must keep its normal call.
        dictionaryResult =
          let result = applicationResultType 1 (inferTypeExpr modNameStr aritiesMap globalClassFields bound fn)
          in case getInner fn, unwrapType result of
            NeutralExpr (Var qualified@(Qualified _ (Ident name))), ADT _ fqn _
              | Just className <- Array.last fqn
              , name == className <> "$Dict"
              , getTyPrefix modNameStr qualified <> sanitizeIdent className == String.joinWith "_" fqn
              , Map.member (String.joinWith "_" fqn) globalClassFields
              , Array.length argsArray == 1 -> Just result
            _, _ -> Nothing
        argsFree = map freeVariables argsArray
        borrowFn = case directDictMethod of
          Just _ -> true
          Nothing -> case directTypedFunc of
            Just { inner } -> isUnconvertedLocal operandType inner
            Nothing -> case directDynamicFn of
              Just { inner } -> isUnconvertedLocal operandType inner
              Nothing -> case unwrapType (inferTypeExpr modNameStr aritiesMap globalClassFields bound fn) of
                Func argTys _ ->
                  let arity = Array.length argTys
                  in arity > 0 && arity <= maxNativeFunctionArity && Array.length argsArray >= arity
                    && String.indexOf (Pattern ("purust_core::Func" <> show arity <> "<")) (operandType fn) == Just 0
                    && isUnconvertedLocal operandType fn
                ADT _ fqn typeArgs
                  | Just fnArity <- uncurriedFnArity fqn typeArgs
                  , Array.length argsArray >= fnArity -> isUnconvertedLocal operandType fn
                _ | isUncurried && Array.length argsArray > 0 && Array.length argsArray <= maxNativeFunctionArity ->
                  isUnconvertedLocal operandType fn
                _ -> false
        borrowedFnVars = if borrowFn then case directDictMethod of
            Just { base } -> freeVariables base
            Nothing -> freeVariables fn
          else Set.empty
        -- Calling FuncN borrows its receiver. A partial application instead
        -- captures an owned value, so it keeps the normal clone/move path.
        aliveForFn = Set.difference (Set.union alive (Array.foldl Set.union Set.empty argsFree)) borrowedFnVars
        fnCode = case directDictMethod of
          Just { base, field } ->
            let baseCode = emitExpr renames valueEnums modNameStr allZeroArity reuseContext Nothing aritiesMap globalClassFields bound aliveForFn false base
            in "(" <> baseCode <> ")." <> recordFieldIdent renames field
          Nothing -> case directTypedFunc of
            Just { inner } -> emitExpr renames valueEnums modNameStr allZeroArity reuseContext Nothing aritiesMap globalClassFields bound aliveForFn false inner
            Nothing -> case directDynamicFn of
              Just { inner } -> emitExpr renames valueEnums modNameStr allZeroArity reuseContext Nothing aritiesMap globalClassFields bound aliveForFn false inner
              Nothing -> emitExpr renames valueEnums modNameStr allZeroArity reuseContext Nothing aritiesMap globalClassFields bound aliveForFn false fn
        -- Arguments of a returned function belong to a subsequent call.
        lookupArity fname = 
          let key = if fname == "main" then "main" else fname
          in case Map.lookup key aritiesMap of
            Just ty -> Array.length (extractAllArgTypes ty)
            Nothing -> 0
            
        tcoLoopParams = case mbLoop of
          Just { name: ln, params: lp, tco: true }
            | Array.length argsArray == Array.length lp
            , (mbFnName == Just ln) || (directCallName modNameStr fn == Just ln) -> Just lp
          _ -> Nothing
        effectiveArgsFree = case tcoLoopParams of
          Nothing -> argsFree
          Just lp -> Array.mapWithIndex (\i argExpr ->
            case Array.index lp i >>= \pn -> Map.lookup (sanitizeIdent pn) reuseContext.stackListParams of
              Just sl -> case matchStackListUpdate modNameStr sl.spec sl.paramName argExpr of
                Just upd ->
                  if stackUpdateHasSame upd then Set.insert sl.paramName (stackUpdateFreeVars upd)
                  else stackUpdateFreeVars upd
                Nothing -> fromMaybe Set.empty (Array.index argsFree i)
              Nothing -> fromMaybe Set.empty (Array.index argsFree i)
          ) argsArray
        isInvariantTcoArg lp i = case Array.index lp i, Array.index argsArray i of
          Just pName, Just argExpr ->
            let sp = sanitizeIdent pName
            in (case reuseContext.countedLoopBounds of
                  Just clb -> sp == clb.idxVar
                  Nothing -> false)
               || (sp /= "_" && not (Map.member sp reuseContext.stackListParams) && not (Map.member sp reuseContext.twoListQueues) && localVarName argExpr == Just sp)
          _, _ -> false
        invariantTcoVars = case tcoLoopParams of
          Just lp -> Set.fromFoldable $ Array.mapMaybe (\i ->
            if isInvariantTcoArg lp i then map sanitizeIdent (Array.index lp i) else Nothing
          ) (Array.range 0 (Array.length lp - 1))
          Nothing -> Set.empty
        isBorrowedStrBase e = case stripCodegenWrappers e of
          NeutralExpr (Lit (LitString _)) -> true
          NeutralExpr (App dFn dArgs)
            | directCallName modNameStr dFn == Just "Data_String_CodeUnits_drop"
            , [ _, baseE ] <- NonEmptyArray.toArray dArgs -> isBorrowedStrBase baseE
          NeutralExpr (App dFn dArgs)
            | directCallName modNameStr dFn == Just "Data_String_CodePoints_take"
            , [ _, baseE ] <- NonEmptyArray.toArray dArgs -> isBorrowedStrBase baseE
          _ -> case localVarName e of
            Just nm -> Set.member nm reuseContext.borrowedStrVars
            Nothing -> false
        isLiveStrBase e =
          isBorrowedStrBase e ||
            (isNothing tcoLoopParams && case localVarName e of
              Just nm ->
                Set.member nm reuseContext.borrowedStrVars
                  || map unwrapType (Map.lookup nm bound) == Just String
                  || operandType e == "crate::UnknownType"
              Nothing -> false)
        emitBorrowedStrArg canUseTemp arg argAlive =
          case stripCodegenWrappers arg of
            NeutralExpr (Lit (LitString s)) -> rustStrLiteral s
            NeutralExpr (Let mbId lvl lVal lBody)
              | canUseTemp
              , Just (OptArrayIndex arrE idxE) <- matchFusedOptCall modNameStr lVal
              , Just arrNm <- localVarName arrE
              , Just br <- extractFusedPeekBranch (fromMaybe ("lvl_" <> show (unwrap lvl)) (map (\(Ident n) -> sanitizeIdent n) mbId)) "__purust_opt_sb" lBody
              , localVarName br.justArm == Just "__purust_opt_sb"
              , NeutralExpr (Lit (LitString defStr)) <- stripCodegenWrappers br.nothingArm ->
                  let idxRaw = emitExpr renames valueEnums modNameStr allZeroArity reuseContext (argLoopContext mbLoop) aritiesMap globalClassFields bound (Set.insert arrNm argAlive) false idxE
                      idxCode = boxUnbox renames valueEnums globalClassFields modNameStr Int (inferTypeExpr modNameStr aritiesMap globalClassFields bound idxE) idxRaw
                  in "(&" <> arrNm <> ").array_get_str_cow(" <> idxCode <> ").as_deref().unwrap_or(" <> rustStrLiteral defStr <> ")"
            NeutralExpr (App dFn dArgs)
              | directCallName modNameStr dFn == Just "Data_String_CodeUnits_drop"
              , [ nExpr, baseExpr ] <- NonEmptyArray.toArray dArgs
              , isLiveStrBase baseExpr ->
                  let nRaw = emitExpr renames valueEnums modNameStr allZeroArity reuseContext (argLoopContext mbLoop) aritiesMap globalClassFields bound (Set.union argAlive (freeVariables baseExpr)) false nExpr
                      nTy = inferTypeExpr modNameStr aritiesMap globalClassFields bound nExpr
                      nCode = boxUnbox renames valueEnums globalClassFields modNameStr Int nTy nRaw
                  in "purust_core::purust_str_cu_drop_ref(" <> nCode <> ", " <> emitBorrowedStrArg false baseExpr argAlive <> ")"
            NeutralExpr (App dFn dArgs)
              | directCallName modNameStr dFn == Just "Data_String_CodePoints_take"
              , [ nExpr, baseExpr ] <- NonEmptyArray.toArray dArgs
              , isLiveStrBase baseExpr ->
                  let nRaw = emitExpr renames valueEnums modNameStr allZeroArity reuseContext (argLoopContext mbLoop) aritiesMap globalClassFields bound (Set.union argAlive (freeVariables baseExpr)) false nExpr
                      nTy = inferTypeExpr modNameStr aritiesMap globalClassFields bound nExpr
                      nCode = boxUnbox renames valueEnums globalClassFields modNameStr Int nTy nRaw
                  in "purust_core::str_cp_take_slice(" <> nCode <> ", " <> emitBorrowedStrArg false baseExpr argAlive <> ")"
            NeutralExpr (Accessor base (GetCtorField (Qualified mbMod _) _ (ProperName bTy) (Ident bCn) _ fIdx))
              | canUseTemp
              , Just bNm <- localVarName base
              , not (Map.member bNm reuseContext.borrowedTupleVars)
              , not (Map.member bNm reuseContext.borrowedFlagTupleVars)
              , not (Map.member bNm reuseContext.unboxedVars)
              , not (Map.member bNm reuseContext.stackListParams) ->
                  let bMod = case mbMod of
                        Just (ModuleName mn) -> String.replaceAll (Pattern ".") (Replacement "_") mn
                        Nothing -> modNameStr
                      bCtor = sanitizeIdent bCn
                      bEnum = if bMod == modNameStr then "crate::" <> sanitizeIdent bTy else "Purs_" <> bMod <> "::" <> sanitizeIdent bTy
                      bFqn = bMod <> "_" <> bCtor
                      fTy = case Map.lookup bFqn aritiesMap of
                        Just cT -> fromMaybe Any (Array.index (extractAllArgTypes cT) fIdx)
                        Nothing -> Any
                      fRepr = codegenExprTypeWithValueEnums valueEnums modNameStr false fTy
                      bRepr = operandType base
                      mArgs = String.joinWith ", " (map (\i -> if i == fIdx then "ref __bf" else "_") (Array.range 0 fIdx)) <> ", .."
                      mbBRef = if Set.member bNm reuseContext.borrowedAdtVars then Just bNm
                               else if Set.member bNm reuseContext.borrowedRcAdtVars then Just ("(" <> bNm <> ").as_ref()")
                               else if bRepr == "std::rc::Rc<" <> bEnum <> ">" then Just ("(" <> bNm <> ").as_ref()")
                               else Nothing
                      mbLeaf = if fRepr == "String" then Just "__bf.as_str()"
                               else if fRepr == "crate::UnknownType" || fRepr == "purust_core::Value" then Just "__bf.unwrap_string_ref()"
                               else Nothing
                  in case mbBRef, mbLeaf of
                    Just bRef, Just leaf -> "{ match " <> bRef <> " { " <> bEnum <> "::" <> bCtor <> "(" <> mArgs <> ") => " <> leaf <> ", _ => unreachable!() } }"
                    _, _ ->
                      let raw = emitExpr renames valueEnums modNameStr allZeroArity reuseContext (argLoopContext mbLoop) aritiesMap globalClassFields bound argAlive false arg
                          ty = inferTypeExpr modNameStr aritiesMap globalClassFields bound arg
                      in "(" <> boxUnbox renames valueEnums globalClassFields modNameStr String ty raw <> ").as_str()"
            _ -> case localVarName arg of
              Just nm | Set.member nm reuseContext.borrowedStrVars -> nm
              Just nm | map unwrapType (Map.lookup nm bound) == Just String -> nm <> ".as_str()"
              Just nm | operandType arg == "crate::UnknownType" -> "(" <> nm <> ").unwrap_string_ref()"
              _ ->
                let raw = emitExpr renames valueEnums modNameStr allZeroArity reuseContext (argLoopContext mbLoop) aritiesMap globalClassFields bound argAlive false arg
                    ty = inferTypeExpr modNameStr aritiesMap globalClassFields bound arg
                in "(" <> boxUnbox renames valueEnums globalClassFields modNameStr String ty raw <> ").as_str()"

        emitBorrowedAdtArg ab arg argAlive =
          let fallbackBorrow =
                let raw = emitExpr renames valueEnums modNameStr allZeroArity reuseContext (argLoopContext mbLoop) aritiesMap globalClassFields bound argAlive false arg
                    ty = inferTypeExpr modNameStr aritiesMap globalClassFields bound arg
                    repr = codegenExprTypeWithValueEnums valueEnums modNameStr false ty
                in if ab.rcBorrow then
                     if repr == ab.adtRepr then "&(" <> raw <> ")"
                     else case Array.index calleeDefArgs ab.paramIdx of
                       Just pTy | codegenExprTypeWithValueEnums valueEnums modNameStr false pTy == ab.adtRepr ->
                         "&(" <> boxUnbox renames valueEnums globalClassFields modNameStr pTy ty raw <> ")"
                       _ -> "&(" <> raw <> ")"
                   else if repr == ab.adtRepr then "(" <> raw <> ").as_ref()"
                   else if repr == "crate::UnknownType" || repr == "purust_core::Value" then "(" <> raw <> ").unwrap_class::<" <> ab.innerAdt <> ">()"
                   else case Array.index calleeDefArgs ab.paramIdx of
                     Just pTy | codegenExprTypeWithValueEnums valueEnums modNameStr false pTy == ab.adtRepr ->
                       "(" <> boxUnbox renames valueEnums globalClassFields modNameStr pTy ty raw <> ").as_ref()"
                     _ -> "(" <> boxUnbox renames valueEnums globalClassFields modNameStr Any ty raw <> ").unwrap_class::<" <> ab.innerAdt <> ">()"
          in case localVarName arg of
            Just nm | ab.rcBorrow && Set.member nm reuseContext.borrowedRcAdtVars -> nm
            Just nm | not ab.rcBorrow && Set.member nm reuseContext.borrowedAdtVars -> nm
            Just nm | not (Map.member nm reuseContext.unboxedVars) && not (Map.member nm reuseContext.stackListParams) ->
              let boundRepr = codegenExprTypeWithValueEnums valueEnums modNameStr false (fromMaybe Any (Map.lookup nm bound))
              in if ab.rcBorrow then
                   if boundRepr == ab.adtRepr then "&" <> nm else fallbackBorrow
                 else if boundRepr == ab.adtRepr then nm <> ".as_ref()"
                 else if boundRepr == "crate::UnknownType" || boundRepr == "purust_core::Value" then "(" <> nm <> ").unwrap_class::<" <> ab.innerAdt <> ">()"
                 else fallbackBorrow
            Just _ -> fallbackBorrow
            Nothing -> case stripCodegenWrappers arg of
              NeutralExpr (Accessor base (GetCtorField (Qualified mbMod _) _ (ProperName bTy) (Ident bCn) _ fIdx))
                | Just bNm <- localVarName base
                , not (Map.member bNm reuseContext.unboxedVars)
                , not (Map.member bNm reuseContext.stackListParams)
                , not (Map.member bNm reuseContext.borrowedFlagTupleVars) ->
                    let bMod = case mbMod of
                          Just (ModuleName mn) -> String.replaceAll (Pattern ".") (Replacement "_") mn
                          Nothing -> modNameStr
                        bCtor = sanitizeIdent bCn
                    in case Map.lookup bNm reuseContext.borrowedTupleVars of
                      Just tv | bMod == "Data_Tuple" && bCtor == "Tuple" && (fIdx == 0 || fIdx == 1) ->
                        if not ab.rcBorrow then "(" <> (if fIdx == 0 then tv.kVar else tv.vVar) <> ").unwrap_class::<" <> ab.innerAdt <> ">()"
                        else fallbackBorrow
                      _ ->
                        let bEnum = if bMod == modNameStr then "crate::" <> sanitizeIdent bTy else "Purs_" <> bMod <> "::" <> sanitizeIdent bTy
                            bFqn = bMod <> "_" <> bCtor
                            bRepr = operandType base
                            bRef = if Set.member bNm reuseContext.borrowedAdtVars then bNm
                                   else if Set.member bNm reuseContext.borrowedRcAdtVars then "(" <> bNm <> ").as_ref()"
                                   else if bRepr == "crate::UnknownType" || bRepr == "purust_core::Value" then "(" <> bNm <> ").unwrap_class::<" <> bEnum <> ">()"
                                   else "(" <> bNm <> ").as_ref()"
                            matchPats = String.joinWith ", " (map (\idx -> if idx == fIdx then "ref __bf" else "_") (Array.range 0 fIdx)) <> ", .."
                            declaredFieldTy = case Map.lookup bFqn aritiesMap of
                              Just cTy -> fromMaybe Any (Array.index (extractAllArgTypes cTy) fIdx)
                              Nothing -> Any
                            fRepr = codegenExprTypeWithValueEnums valueEnums modNameStr false declaredFieldTy
                        in if fRepr == ab.adtRepr then
                             if ab.rcBorrow
                               then "{ match " <> bRef <> " { " <> bEnum <> "::" <> bCtor <> "(" <> matchPats <> ") => __bf, _ => unreachable!() } }"
                               else "{ match " <> bRef <> " { " <> bEnum <> "::" <> bCtor <> "(" <> matchPats <> ") => __bf.as_ref(), _ => unreachable!() } }"
                           else if not ab.rcBorrow && (fRepr == "crate::UnknownType" || fRepr == "purust_core::Value") then
                             "{ match " <> bRef <> " { " <> bEnum <> "::" <> bCtor <> "(" <> matchPats <> ") => __bf.unwrap_class::<" <> ab.innerAdt <> ">(), _ => unreachable!() } }"
                           else fallbackBorrow
              _ -> fallbackBorrow

        useAdtBorrowAtCall ab idx =
          if not ab.rcBorrow then true
          else case Array.index argsArray idx of
            Nothing -> false
            Just argExpr ->
              let aAlive = Set.union alive (Array.foldl Set.union Set.empty (Array.drop (idx + 1) argsFree))
              in case localVarName argExpr of
                Just nm -> Set.member nm aAlive || Set.member nm reuseContext.borrowedRcAdtVars
                Nothing -> case stripCodegenWrappers argExpr of
                  NeutralExpr (Accessor base (GetCtorField _ _ _ _ _ _)) ->
                    case localVarName base of
                      Just bNm -> Set.member bNm aAlive || Set.member bNm reuseContext.borrowedRcAdtVars
                      Nothing -> false
                  _ -> false

        skipOwnedArg i = case mbLoop, mbFnName of
          Just loop, Just n | n == loop.name && Array.length argsArray == Array.length loop.params ->
            if loop.tco && isInvariantTcoArg loop.params i then true
            else if loop.tco && isJust (Array.index loop.params i >>= \pn -> Map.lookup (sanitizeIdent pn) reuseContext.linearLoopMaps) then true
            else if loop.tco && isJust (Array.index loop.params i >>= \pn -> Map.lookup (sanitizeIdent pn) reuseContext.stackListParams) then true
            else if loop.tco && isJust (Array.index loop.params i >>= \pn -> Map.lookup (sanitizeIdent pn) reuseContext.twoListQueues) then true
            else case Map.lookup n reuseContext.localStrBorrowLoops, Map.lookup n reuseContext.localAdtBorrowLoops, Map.lookup n reuseContext.flatMapFoldLoops of
              Just sIdxs, _, _ -> Set.member i sIdxs
              Nothing, Just ab, _ -> i == ab.paramIdx
              Nothing, Nothing, Just fm -> i == fm.mapIdx
              Nothing, Nothing, Nothing -> false
          _, _ -> case directCallName modNameStr fn of
            Just fullName ->
              if (case mbLoop of
                    Just loop -> loop.tco && fullName == loop.name && Array.length argsArray == Array.length loop.params && isInvariantTcoArg loop.params i
                    Nothing -> false) then true
              else
                let n = lookupArity fullName
                in if n > 0 && Array.length argsArray == n then
                     case Map.lookup fullName reuseContext.strBorrowFns, Map.lookup fullName reuseContext.adtBorrowFns of
                       Just sIdxs, _ -> Set.member i sIdxs
                       Nothing, Just ab -> i == ab.paramIdx && useAdtBorrowAtCall ab i
                       Nothing, Nothing -> false
                   else false
            Nothing -> false

        argsCodeAndTyArray = Array.mapWithIndex (\i arg -> 
            if skipOwnedArg i then
              Tuple Any ""
            else
              let subsequentArgsFree = Array.drop (i + 1) effectiveArgsFree
                  -- An argument may itself pass or capture the callee. Keep its
                  -- owned value alive for the duration of the receiver borrow,
                  -- and keep invariant TCO parameters alive across non-invariant args.
                  aliveForArg0 = Set.union invariantTcoVars (Set.union borrowedFnVars (Set.union alive (Array.foldl Set.union Set.empty subsequentArgsFree)))
                  disjointTup = disjointTupleMoveVars valueEnums modNameStr reuseContext.unboxedVars (Set.union invariantTcoVars (Set.union borrowedFnVars alive)) arg (Array.drop (i + 1) argsArray)
                  aliveForArg = Set.difference aliveForArg0 disjointTup
                  expectedArgTy =
                    let baseExp = fromMaybe Any (Array.index calleeDefArgs i)
                    in if unwrapType baseExp /= Any then baseExp
                       else case tcoLoopParams >>= \lp -> Array.index lp i of
                         Just pNm -> fromMaybe Any (Map.lookup (sanitizeIdent pNm) bound)
                         Nothing -> Any
              in case stripCodegenWrappers arg, stripCodegenWrappers fn of
                   NeutralExpr PrimUndefined, NeutralExpr (Accessor _ (GetProp _)) ->
                     Tuple Any "purust_core::Value::Unit"
                   _, _ -> case tryEmitAdaptedAbs emitExpr renames valueEnums modNameStr allZeroArity reuseContext aritiesMap globalClassFields bound aliveForArg expectedArgTy arg of
                     Just adaptedCode -> Tuple expectedArgTy adaptedCode
                     Nothing -> case emitUnboxedVarAs renames valueEnums modNameStr globalClassFields reuseContext.unboxedVars aliveForArg expectedArgTy arg of
                       Just uArgCode -> Tuple expectedArgTy uArgCode
                       Nothing ->
                         let argTy = inferTypeExpr modNameStr aritiesMap globalClassFields bound arg
                             argCtx = reuseContext { targetUnboxedRet = Nothing, targetUnboxedEffScalar = Nothing }
                             argCode = emitExpr renames valueEnums modNameStr allZeroArity argCtx (argLoopContext mbLoop) aritiesMap globalClassFields bound aliveForArg false arg
                         in Tuple argTy argCode
          ) argsArray
        argsCodeArray = map (\(Tuple _ c) -> c) argsCodeAndTyArray
        argTypeAt idx = case Array.index argsCodeAndTyArray idx of
          Just (Tuple ty _) -> ty
          Nothing -> Any
        tcoTemps params = Array.mapWithIndex (\i argCode ->
          if isInvariantTcoArg params i then ""
          else
            let argExprMb = Array.index argsArray i
                argTy = argTypeAt i
                paramNameMb = Array.index params i
                paramTy = case paramNameMb of
                  Just name -> fromMaybe argTy (Map.lookup (sanitizeIdent name) bound)
                  Nothing -> argTy
                isInt32Param = case paramNameMb of
                  Just name -> Set.member (sanitizeIdent name) (loopInt32Vars mbLoop) && unwrapType paramTy == Int
                  Nothing -> false
                isBorrowedStrParam = case paramNameMb of
                  Just name -> Set.member (sanitizeIdent name) reuseContext.borrowedStrVars
                  Nothing -> false
                isBorrowedAdtParam = case paramNameMb of
                  Just name -> Set.member (sanitizeIdent name) reuseContext.borrowedAdtVars || Set.member (sanitizeIdent name) reuseContext.borrowedRcAdtVars
                  Nothing -> false
                linearMapParamMb = paramNameMb >>= \name -> Map.lookup (sanitizeIdent name) reuseContext.linearLoopMaps
                stackListParamMb = paramNameMb >>= \name -> Map.lookup (sanitizeIdent name) reuseContext.stackListParams
                twoListQueueMb = paramNameMb >>= \name -> Map.lookup (sanitizeIdent name) reuseContext.twoListQueues
                stArrSwapArgMb = do
                  name <- paramNameMb
                  _ <- Map.lookup (sanitizeIdent name) reuseContext.intSTArrVars
                  argExpr <- argExprMb
                  aNm <- localVarName argExpr
                  stA <- Map.lookup aNm reuseContext.intSTArrVars
                  pure stA.vecVar
            in case stArrSwapArgMb of
              Just aVecVar -> "        let _tco_temp_" <> show i <> " = " <> aVecVar <> ";\n"
              Nothing -> case linearMapParamMb, stackListParamMb, twoListQueueMb, argExprMb of
                 Just lm, _, _, Just argExpr ->
                   let subsequentArgsFree = Array.drop (i + 1) effectiveArgsFree
                       aliveForArg = Set.union invariantTcoVars (Set.union borrowedFnVars (Set.union alive (Array.foldl Set.union Set.empty subsequentArgsFree)))
                   in case emitLinearMapUpdate emitExpr renames valueEnums modNameStr allZeroArity reuseContext (argLoopContext mbLoop) aritiesMap globalClassFields bound aliveForArg lm ("tco_" <> show i) argExpr of
                     Just upd -> if upd.prep == "" then "" else "        " <> upd.prep <> "\n"
                     Nothing -> ""
                 _, Just sl, _, Just argExpr ->
                   let subsequentArgsFree = Array.drop (i + 1) effectiveArgsFree
                       aliveForArg = Set.union invariantTcoVars (Set.union borrowedFnVars (Set.union alive (Array.foldl Set.union Set.empty subsequentArgsFree)))
                   in case emitStackListUpdate emitExpr renames valueEnums modNameStr allZeroArity reuseContext (argLoopContext mbLoop) aritiesMap globalClassFields bound aliveForArg sl ("tco_" <> show i) argExpr of
                     Just upd -> if upd.prep == "" then "" else "        " <> upd.prep <> "\n"
                     Nothing -> ""
                 _, _, Just ql, Just argExpr ->
                   let subsequentArgsFree = Array.drop (i + 1) effectiveArgsFree
                       aliveForArg = Set.union invariantTcoVars (Set.union borrowedFnVars (Set.union alive (Array.foldl Set.union Set.empty subsequentArgsFree)))
                   in case emitTwoListQueueUpdate emitExpr renames valueEnums modNameStr allZeroArity reuseContext (argLoopContext mbLoop) aritiesMap globalClassFields bound aliveForArg ql ("tco_" <> show i) argExpr of
                     Just upd -> if upd.prep == "" then "" else "        " <> upd.prep <> "\n"
                     Nothing -> ""
                 _, _, _, _ -> if isInt32Param then
                  case argExprMb of
                    Just argExpr ->
                      let subsequentArgsFree = Array.drop (i + 1) effectiveArgsFree
                          aliveForArg = Set.union invariantTcoVars (Set.union borrowedFnVars (Set.union alive (Array.foldl Set.union Set.empty subsequentArgsFree)))
                          i32Code = emitInt32Expr emitExpr renames valueEnums modNameStr allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound aliveForArg argExpr
                      in "        let _tco_temp_" <> show i <> ": i32 = " <> i32Code <> ";\n"
                    Nothing -> "        let _tco_temp_" <> show i <> ": i32 = (" <> argCode <> ") as i32;\n"
                else if isBorrowedStrParam then
                  case argExprMb of
                    Just argExpr ->
                      let subsequentArgsFree = Array.drop (i + 1) effectiveArgsFree
                          aliveForArg = Set.union invariantTcoVars (Set.union borrowedFnVars (Set.union alive (Array.foldl Set.union Set.empty subsequentArgsFree)))
                      in "        let _tco_temp_" <> show i <> ": &str = " <> emitBorrowedStrArg false argExpr aliveForArg <> ";\n"
                    Nothing -> "        let _tco_temp_" <> show i <> " = " <> argCode <> ";\n"
                else if isBorrowedAdtParam then
                  let mbAb = mbLoop >>= \l -> case Map.lookup l.name reuseContext.adtBorrowFns of
                        Just ab -> Just ab
                        Nothing -> map (\a -> { paramIdx: a.paramIdx, adtRepr: a.adtRepr, innerAdt: a.innerAdt, rcBorrow: false }) (Map.lookup l.name reuseContext.localAdtBorrowLoops)
                  in case mbAb, argExprMb of
                    Just ab, Just argExpr ->
                      let subsequentArgsFree = Array.drop (i + 1) effectiveArgsFree
                          aliveForArg = Set.union invariantTcoVars (Set.union borrowedFnVars (Set.union alive (Array.foldl Set.union Set.empty subsequentArgsFree)))
                      in "        let _tco_temp_" <> show i <> " = " <> emitBorrowedAdtArg ab argExpr aliveForArg <> ";\n"
                    _, _ -> "        let _tco_temp_" <> show i <> " = " <> argCode <> ";\n"
                else
                  let converted = boxUnbox renames valueEnums globalClassFields modNameStr paramTy argTy argCode
                  in "        let _tco_temp_" <> show i <> " = " <> converted <> ";\n"
          ) argsCodeArray
        tcoAssigns params = Array.mapWithIndex (\i pName ->
          if isInvariantTcoArg params i then ""
          else case Map.lookup (sanitizeIdent pName) reuseContext.intSTArrVars of
            Just stP -> "        " <> stP.vecVar <> " = _tco_temp_" <> show i <> ";\n"
            Nothing -> case Map.lookup (sanitizeIdent pName) reuseContext.linearLoopMaps, Map.lookup (sanitizeIdent pName) reuseContext.stackListParams, Map.lookup (sanitizeIdent pName) reuseContext.twoListQueues, Array.index argsArray i of
              Just lm, _, _, Just argExpr ->
                let subsequentArgsFree = Array.drop (i + 1) effectiveArgsFree
                    aliveForArg = Set.union invariantTcoVars (Set.union borrowedFnVars (Set.union alive (Array.foldl Set.union Set.empty subsequentArgsFree)))
                in case emitLinearMapUpdate emitExpr renames valueEnums modNameStr allZeroArity reuseContext (argLoopContext mbLoop) aritiesMap globalClassFields bound aliveForArg lm ("tco_" <> show i) argExpr of
                  Just upd -> if upd.apply == "" then "" else "        " <> upd.apply <> "\n"
                  Nothing -> ""
              _, Just sl, _, Just argExpr ->
                let subsequentArgsFree = Array.drop (i + 1) effectiveArgsFree
                    aliveForArg = Set.union invariantTcoVars (Set.union borrowedFnVars (Set.union alive (Array.foldl Set.union Set.empty subsequentArgsFree)))
                in case emitStackListUpdate emitExpr renames valueEnums modNameStr allZeroArity reuseContext (argLoopContext mbLoop) aritiesMap globalClassFields bound aliveForArg sl ("tco_" <> show i) argExpr of
                  Just upd -> if upd.apply == "" then "" else "        " <> upd.apply <> "\n"
                  Nothing -> ""
              _, _, Just ql, Just argExpr ->
                case matchTwoListQueueUpdate modNameStr (queueAliasesFor ql reuseContext.twoListQueues) ql.frontField ql.backField argExpr of
                  Just QueueUpdSame -> ""
                  Just (QueueUpdPush _) -> "        " <> ql.varName <> ".push_back(__vd_el_tco_" <> show i <> ");\n"
                  Nothing -> ""
              _, _, _, _ -> "        " <> sanitizeIdent pName <> " = _tco_temp_" <> show i <> ";\n"
        ) params
          
        m = Array.length argsArray
        typedCall = typedTraversalCall emitExpr renames valueEnums modNameStr allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound alive argsArray argsCodeArray fn
        -- A saturated self-call of the enclosing local worker lowers to the
        -- worker `fn` directly. Tail positions still use the loop jump above;
        -- this covers argument positions, where the bridge closure would
        -- otherwise be allocated once per evaluation.

        directLocalCall = case mbLoop, mbFnName of
          Just loop, Just n | n == loop.name && m == Array.length loop.params && not loop.tco, Just implName <- loop.impl ->
            let
              -- A recursive thunk may be erased at this call site. Its direct
              -- worker still returns the concrete type declared at the binding.
              resultTy = implName.result
              localStrIdxs = fromMaybe Set.empty (Map.lookup n reuseContext.localStrBorrowLoops)
              localAdtMb = Map.lookup n reuseContext.localAdtBorrowLoops
              localFlatMapIdxMb = Map.lookup n reuseContext.flatMapFoldLoops
              convertArg i =
                if Set.member i localStrIdxs then
                  case Array.index argsArray i of
                    Just argExpr ->
                      let subsequentArgsFree = Array.drop (i + 1) effectiveArgsFree
                          aliveForArg = Set.union alive (Array.foldl Set.union Set.empty subsequentArgsFree)
                      in emitBorrowedStrArg true argExpr aliveForArg
                    Nothing -> ""
                else if map _.paramIdx localAdtMb == Just i then
                  case localAdtMb, Array.index argsArray i of
                    Just ab, Just argExpr ->
                      let subsequentArgsFree = Array.drop (i + 1) effectiveArgsFree
                          aliveForArg = Set.union alive (Array.foldl Set.union Set.empty subsequentArgsFree)
                      in emitBorrowedAdtArg { paramIdx: ab.paramIdx, adtRepr: ab.adtRepr, innerAdt: ab.innerAdt, rcBorrow: false } argExpr aliveForArg
                    _, _ -> ""
                else if map _.mapIdx localFlatMapIdxMb == Just i then
                  case localFlatMapIdxMb, Array.index argsArray i >>= localVarName of
                    Just fm, Just fmNm -> if fm.flatKind == FlatSortedMap then fmNm <> ".as_slice()" else "&" <> fmNm
                    _, _ -> ""
                else
                  let argTy = argTypeAt i
                      paramTy = fromMaybe argTy (Array.index implName.paramTypes i)
                  in boxUnbox renames valueEnums globalClassFields modNameStr paramTy argTy (fromMaybe "" (Array.index argsCodeArray i))
              capturedArgs = map (\c ->
                if Set.member c loop.int32Vars then "(" <> c <> " as i64)"
                else if Set.member c reuseContext.borrowedStrVars then c
                else c <> ".clone()") loop.captures
              localAsciiIdxs = fromMaybe [] (Map.lookup n reuseContext.localStrAsciiLoops)
              localCapAsciis = fromMaybe [] (Map.lookup n reuseContext.localCapAsciiLoops)
              capAsciiArgs = map (\c -> fromMaybe (c <> ".is_ascii()") (Map.lookup c reuseContext.knownAsciiStrVars)) localCapAsciis
              callArgs = capturedArgs <> Array.mapWithIndex (\i _ -> convertArg i) argsCodeArray <> capAsciiArgs
              callWithAscii =
                if Array.null localAsciiIdxs then implName.name <> "(" <> String.joinWith ", " callArgs <> ")"
                else
                  let bindAndPass = Array.mapWithIndex (\i argC ->
                        if Array.elem i localAsciiIdxs then
                          case Array.index argsArray i >>= localVarName >>= \nm -> Map.lookup nm reuseContext.knownAsciiStrVars of
                            Just av -> { pre: "", arg: argC, asc: Just (Tuple i av) }
                            Nothing ->
                              let tmp = "__purust_lc_as_" <> show i
                              in { pre: "let " <> tmp <> ": &str = " <> argC <> "; ", arg: tmp, asc: Just (Tuple i (tmp <> ".is_ascii()")) }
                        else { pre: "", arg: argC, asc: Nothing }
                      ) (Array.mapWithIndex (\i _ -> convertArg i) argsCodeArray)
                      preCode = String.joinWith "" (map _.pre bindAndPass)
                      ascMap = Map.fromFoldable (Array.mapMaybe _.asc bindAndPass)
                      ascArgs = map (\i -> fromMaybe "false" (Map.lookup i ascMap)) localAsciiIdxs
                      finalArgs = capturedArgs <> map _.arg bindAndPass <> capAsciiArgs <> ascArgs
                  in if preCode == "" then implName.name <> "(" <> String.joinWith ", " finalArgs <> ")"
                     else "{ " <> preCode <> implName.name <> "(" <> String.joinWith ", " finalArgs <> ") }"
            in Just (Tuple resultTy callWithAscii)
          _, _ -> Nothing
        -- Direct lowering of standard Prelude dictionary method applications
        -- (e.g. `(Data_Ord_ordInt()).compare(a, b)` -> native `<` / `>` returning
        -- Ordering) avoids thread-local dictionary loads, Func2 clones, and
        -- boxed indirect calls inside monomorphized/inlined polymorphic code.
        preludeDictTarget = case stripCodegenWrappers fn of
          NeutralExpr (Accessor dictBase (GetProp meth)) ->
            map (\d -> Tuple d meth) (directCallName modNameStr dictBase)
          _ ->
            directCallName modNameStr fn >>= \aliasFqn ->
              map (\dictFqn -> Tuple dictFqn "eq") (Map.lookup aliasFqn reuseContext.localEqAliases)
        preludeDictCall = case preludeDictTarget, originalArgs of
          Just (Tuple dictName meth), [ a0, a1 ] ->
            let emitBorrowedScalar expected argExpr argAlive =
                  let fallback =
                        let raw = emitExpr renames valueEnums modNameStr allZeroArity reuseContext (argLoopContext mbLoop) aritiesMap globalClassFields bound argAlive false argExpr
                            ty = inferTypeExpr modNameStr aritiesMap globalClassFields bound argExpr
                        in boxUnbox renames valueEnums globalClassFields modNameStr expected ty raw
                  in case stripCodegenWrappers argExpr of
                    NeutralExpr (Accessor recBase (GetProp f))
                      | Just v <- localVarName recBase
                      , operandType recBase == "crate::UnknownType" ->
                          let unwrapM = case expected of
                                Int -> Just "unwrap_int"
                                Number -> Just "unwrap_number"
                                Boolean -> Just "unwrap_bool"
                                Char -> Just "unwrap_char"
                                _ -> Nothing
                              recTy = inferTypeExpr modNameStr aritiesMap globalClassFields bound recBase
                              refE = if Set.member v reuseContext.borrowedRefValVars then v else "&(" <> v <> ")"
                          in case unwrapM of
                            Just um -> case Map.lookup v reuseContext.directRecPtrVars of
                              Just dr | Set.member f dr.fieldSet ->
                                case lookupRecordFieldKind reuseContext.typedRecordLayouts dr.structName f of
                                  Just fk ->
                                    if fieldKindExprType fk == expected then dr.ptrVar <> "." <> recordFieldIdent renames f
                                    else fieldKindBoxExpr fk (dr.ptrVar <> "." <> recordFieldIdent renames f) <> "." <> um <> "()"
                                  Nothing -> dr.ptrVar <> "." <> recordFieldIdent renames f <> ".as_ref().unwrap()." <> um <> "()"
                              _ -> case closedRecordStruct renames reuseContext.knownRecordShapes recTy of
                                Just rec | Set.member f rec.fieldSet ->
                                  let directVal = case lookupRecordFieldKind reuseContext.typedRecordLayouts rec.structName f of
                                        Just fk ->
                                          if fieldKindExprType fk == expected then "__rr." <> recordFieldIdent renames f
                                          else fieldKindBoxExpr fk ("__rr." <> recordFieldIdent renames f) <> "." <> um <> "()"
                                        Nothing -> "__rr." <> recordFieldIdent renames f <> ".as_ref().unwrap()." <> um <> "()"
                                  in "match " <> refE <> " { purust_core::Value::" <> rec.structName <> "(ref __rr) => " <> directVal <> ", __rb => (__rb.__purust_borrow_" <> fieldBase renames f <> "())." <> um <> "() }"
                                _ -> "(" <> refE <> ".__purust_borrow_" <> fieldBase renames f <> "())." <> um <> "()"
                            Nothing -> fallback
                    _ -> fallback
                a0Alive = Set.union alive (freeVariables a1)
                ordPrefix = if modNameStr == "Data_Ordering" then "crate::" else "Purs_Data_Ordering::"
                ordTy = ADT "Ordering" [ "Data", "Ordering", "Ordering" ] []
                mkOrd tag =
                  if isValueEnum valueEnums "Data_Ordering" "Ordering"
                    then ordPrefix <> "Ordering::" <> tag
                    else "std::rc::Rc::new(" <> ordPrefix <> "Ordering::" <> tag <> ")"
                hasOrdering = Map.member "Data_Ordering_LT" aritiesMap
            in case Just dictName, meth of
              Just "Data_Ord_ordInt", "compare" | hasOrdering ->
                let c0 = emitBorrowedScalar Int a0 a0Alive
                    c1 = emitBorrowedScalar Int a1 alive
                in Just (Tuple ordTy ("{ let __pa: i64 = " <> c0 <> "; let __pb: i64 = " <> c1 <> "; if __pa < __pb { " <> mkOrd "LT" <> " } else if __pa > __pb { " <> mkOrd "GT" <> " } else { " <> mkOrd "EQ" <> " } }"))
              Just "Data_Ord_ordNumber", "compare" | hasOrdering ->
                let c0 = emitBorrowedScalar Number a0 a0Alive
                    c1 = emitBorrowedScalar Number a1 alive
                in Just (Tuple ordTy ("{ let __pa: f64 = " <> c0 <> "; let __pb: f64 = " <> c1 <> "; if __pa < __pb { " <> mkOrd "LT" <> " } else if __pa > __pb { " <> mkOrd "GT" <> " } else { " <> mkOrd "EQ" <> " } }"))
              Just "Data_Ord_ordChar", "compare" | hasOrdering ->
                let c0 = emitBorrowedScalar Char a0 a0Alive
                    c1 = emitBorrowedScalar Char a1 alive
                in Just (Tuple ordTy ("{ let __pa: char = " <> c0 <> "; let __pb: char = " <> c1 <> "; if __pa < __pb { " <> mkOrd "LT" <> " } else if __pa > __pb { " <> mkOrd "GT" <> " } else { " <> mkOrd "EQ" <> " } }"))
              Just "Data_Ord_ordBoolean", "compare" | hasOrdering ->
                let c0 = emitBorrowedScalar Boolean a0 a0Alive
                    c1 = emitBorrowedScalar Boolean a1 alive
                in Just (Tuple ordTy ("{ let __pa: bool = " <> c0 <> "; let __pb: bool = " <> c1 <> "; if !__pa && __pb { " <> mkOrd "LT" <> " } else if __pa && !__pb { " <> mkOrd "GT" <> " } else { " <> mkOrd "EQ" <> " } }"))
              Just "Data_Ord_ordString", "compare" | hasOrdering ->
                let c0 = emitBorrowedScalar String a0 a0Alive
                    c1 = emitBorrowedScalar String a1 alive
                in Just (Tuple ordTy ("match (" <> c0 <> ").as_str().cmp((" <> c1 <> ").as_str()) { std::cmp::Ordering::Less => " <> mkOrd "LT" <> ", std::cmp::Ordering::Equal => " <> mkOrd "EQ" <> ", std::cmp::Ordering::Greater => " <> mkOrd "GT" <> " }"))
              Just "Data_Eq_eqInt", "eq" ->
                Just (Tuple Boolean ("(" <> emitBorrowedScalar Int a0 a0Alive <> " == " <> emitBorrowedScalar Int a1 alive <> ")"))
              Just "Data_Eq_eqNumber", "eq" ->
                Just (Tuple Boolean ("(" <> emitBorrowedScalar Number a0 a0Alive <> " == " <> emitBorrowedScalar Number a1 alive <> ")"))
              Just "Data_Eq_eqChar", "eq" ->
                Just (Tuple Boolean ("(" <> emitBorrowedScalar Char a0 a0Alive <> " == " <> emitBorrowedScalar Char a1 alive <> ")"))
              Just "Data_Eq_eqBoolean", "eq" ->
                Just (Tuple Boolean ("(" <> emitBorrowedScalar Boolean a0 a0Alive <> " == " <> emitBorrowedScalar Boolean a1 alive <> ")"))
              Just "Data_Semiring_semiringInt", "add" ->
                Just (Tuple Int ("(((" <> emitBorrowedScalar Int a0 a0Alive <> " as i32).wrapping_add(" <> emitBorrowedScalar Int a1 alive <> " as i32)) as i64)"))
              Just "Data_Semiring_semiringInt", "mul" ->
                if isExactInt32Mul a0 a1 then
                  Just (Tuple Int ("(((" <> emitBorrowedScalar Int a0 a0Alive <> " as i32).wrapping_mul(" <> emitBorrowedScalar Int a1 alive <> " as i32)) as i64)"))
                else
                  Just (Tuple Int ("purust_core::int_mul(" <> emitBorrowedScalar Int a0 a0Alive <> ", " <> emitBorrowedScalar Int a1 alive <> ")"))
              Just "Data_Ring_ringInt", "sub" ->
                Just (Tuple Int ("(((" <> emitBorrowedScalar Int a0 a0Alive <> " as i32).wrapping_sub(" <> emitBorrowedScalar Int a1 alive <> " as i32)) as i64)"))
              Just "Data_Semiring_semiringNumber", "add" ->
                Just (Tuple Number ("(" <> emitBorrowedScalar Number a0 a0Alive <> " + " <> emitBorrowedScalar Number a1 alive <> ")"))
              Just "Data_Semiring_semiringNumber", "mul" ->
                Just (Tuple Number ("(" <> emitBorrowedScalar Number a0 a0Alive <> " * " <> emitBorrowedScalar Number a1 alive <> ")"))
              Just "Data_Ring_ringNumber", "sub" ->
                Just (Tuple Number ("(" <> emitBorrowedScalar Number a0 a0Alive <> " - " <> emitBorrowedScalar Number a1 alive <> ")"))
              Just dictFqn, "eq" | Just eqW <- Map.lookup dictFqn reuseContext.localEqWorkers ->
                let isVirtualVar v =
                      Map.member v reuseContext.borrowedTupleVars
                        || Map.member v reuseContext.borrowedFlagTupleVars
                        || Map.member v reuseContext.stackListParams
                        || Map.member v reuseContext.flatMapVars
                        || Map.member v reuseContext.linearLoopMaps
                        || Map.member v reuseContext.scalarizedRecExitVars
                        || Map.member v reuseContext.directRecPtrVars
                    borrowChain expectedEnum e = case stripCodegenWrappers e of
                      NeutralExpr (Local _ _) | Just v <- localVarName e ->
                        if Set.member v reuseContext.borrowedAdtVars then Just v
                        else if Set.member v reuseContext.borrowedRcAdtVars then Just ("(" <> v <> ").as_ref()")
                        else if isVirtualVar v then Nothing
                        else case Map.lookup v reuseContext.downcastAdtVars of
                          Just d | d.innerAdt == expectedEnum -> Just d.refVar
                          _ ->
                            let r = codegenExprTypeWithValueEnums valueEnums modNameStr false (fromMaybe Any (Map.lookup v bound))
                            in if r == "std::rc::Rc<" <> expectedEnum <> ">" then Just ("(" <> v <> ").as_ref()")
                               else if r == "crate::UnknownType" || r == "purust_core::Value" then
                                 Just ((if Set.member v reuseContext.borrowedRefValVars then v else "(&" <> v <> ")") <> ".unwrap_class::<" <> expectedEnum <> ">()")
                               else Nothing
                      NeutralExpr (Accessor base (GetCtorField (Qualified mbM _) _ (ProperName tyStr) (Ident cNm) _ fIdx)) ->
                        let mN = case mbM of
                              Just (ModuleName mn) -> String.replaceAll (Pattern ".") (Replacement "_") mn
                              Nothing -> modNameStr
                            cSan = sanitizeIdent cNm
                        in case localVarName base >>= \bv -> Map.lookup bv reuseContext.borrowedTupleVars of
                          Just tv | mN == "Data_Tuple" && cSan == "Tuple" && (fIdx == 0 || fIdx == 1) ->
                            Just ("(" <> (if fIdx == 0 then tv.kVar else tv.vVar) <> ").unwrap_class::<" <> expectedEnum <> ">()")
                          _ -> case localVarName base >>= \bv -> Map.lookup bv reuseContext.borrowedFlagTupleVars of
                            Just ftv | mN == "Data_Tuple" && cSan == "Tuple" && fIdx == 1 ->
                              Just ("(" <> ftv.sndVar <> ").unwrap_class::<" <> expectedEnum <> ">()")
                            _ ->
                              let eN = if mN == modNameStr then "crate::" <> sanitizeIdent tyStr else "Purs_" <> mN <> "::" <> sanitizeIdent tyStr
                                  cFqn = mN <> "_" <> cSan
                                  fTy = case Map.lookup cFqn aritiesMap of
                                    Just cT -> fromMaybe Any (Array.index (extractAllArgTypes cT) fIdx)
                                    Nothing -> Any
                                  fR = codegenExprTypeWithValueEnums valueEnums modNameStr false fTy
                                  mArgs = String.joinWith ", " (map (\i -> if i == fIdx then "ref __bf" else "_") (Array.range 0 fIdx)) <> ", .."
                              in if not (isValueEnum valueEnums mN tyStr) && (fR == "std::rc::Rc<" <> expectedEnum <> ">" || fR == "crate::UnknownType" || fR == "purust_core::Value") then
                                   map (\bRef ->
                                     let leaf = if fR == "std::rc::Rc<" <> expectedEnum <> ">" then "(__bf).as_ref()" else "(__bf).unwrap_class::<" <> expectedEnum <> ">()"
                                     in "{ match " <> bRef <> " { " <> eN <> "::" <> cSan <> "(" <> mArgs <> ") => " <> leaf <> ", _ => unreachable!() } }"
                                   ) (borrowChain eN base)
                                 else Nothing
                      _ -> Nothing
                    emitEqRef targetExpr targetAlive =
                      case borrowChain eqW.enumName targetExpr of
                        Just bRef -> bRef
                        Nothing ->
                          let raw = emitExpr renames valueEnums modNameStr allZeroArity reuseContext (argLoopContext mbLoop) aritiesMap globalClassFields bound targetAlive false targetExpr
                              tTy = inferTypeExpr modNameStr aritiesMap globalClassFields bound targetExpr
                              conv = boxUnbox renames valueEnums globalClassFields modNameStr eqW.adtTy tTy raw
                          in "(" <> conv <> ").as_ref()"
                    r0 = emitEqRef a0 a0Alive
                    r1 = emitEqRef a1 alive
                    eqFn = if eqW.reflexive then eqW.workerName <> "__fast" else eqW.workerName
                in Just (Tuple Boolean (eqFn <> "(" <> r0 <> ", " <> r1 <> ")"))
              _, _ -> Nothing
          _, [ a0, a1 ] -> case stripCodegenWrappers fn of
            NeutralExpr (Accessor innerEq (GetProp "eq"))
              | NeutralExpr (App eqArrFn eqArrArgs) <- stripCodegenWrappers innerEq
              , directCallName modNameStr eqArrFn == Just "Data_Eq_eqArray"
              , [ elemDict ] <- NonEmptyArray.toArray eqArrArgs
              , Just dictFqn <- directCallName modNameStr elemDict
              , Just eqW <- Map.lookup dictFqn reuseContext.localEqWorkers ->
                  let eqFn = if eqW.reflexive then eqW.workerName <> "__fast" else eqW.workerName
                      a0Alive = Set.union alive (freeVariables a1)
                      xsRaw = emitExpr renames valueEnums modNameStr allZeroArity reuseContext (argLoopContext mbLoop) aritiesMap globalClassFields bound a0Alive false a0
                      xsTy = inferTypeExpr modNameStr aritiesMap globalClassFields bound a0
                      xsCode = boxUnbox renames valueEnums globalClassFields modNameStr Any xsTy xsRaw
                      ysRaw = emitExpr renames valueEnums modNameStr allZeroArity reuseContext (argLoopContext mbLoop) aritiesMap globalClassFields bound alive false a1
                      ysTy = inferTypeExpr modNameStr aritiesMap globalClassFields bound a1
                      ysCode = boxUnbox renames valueEnums globalClassFields modNameStr Any ysTy ysRaw
                  in Just (Tuple Boolean ("{ let __eq_a = (" <> xsCode <> ").unwrap_array(); let __eq_b = (" <> ysCode <> ").unwrap_array(); __eq_a.len() == __eq_b.len() && __eq_a.iter().zip(__eq_b.iter()).all(|(__x, __y)| " <> eqFn <> "(__x.unwrap_class::<" <> eqW.enumName <> ">(), __y.unwrap_class::<" <> eqW.enumName <> ">())) }"))
            _ -> Nothing
          _, _ -> Nothing
        wrapTargetBoxed code = case targetUnboxed of
          Just uk -> unboxRet renames valueEnums globalClassFields modNameStr uk (boxUnbox renames valueEnums globalClassFields modNameStr (boxedTyForUnboxed uk) appTy code)
          Nothing -> code
        directUnboxedTopCall = case targetUnboxed, getInner fn of
          Just uk, NeutralExpr (Var (Qualified mbMod (Ident name))) ->
            let modPrefix = case mbMod of
                  Just (ModuleName mn) -> String.replaceAll (Pattern ".") (Replacement "_") mn <> "_"
                  Nothing -> String.replaceAll (Pattern ".") (Replacement "_") modNameStr <> "_"
                fullName = modPrefix <> sanitizeIdent name
                isTopTco = case mbLoop of
                  Just { name: ln, params: lp, tco: true } -> fullName == ln && m == Array.length lp
                  _ -> false
                n = lookupArity fullName
            in case Map.lookup fullName reuseContext.unboxedRetFns of
              Just fnUk | not isTopTco && n > 0 && m == n ->
                 let fnTy = fromMaybe Any (Map.lookup (if fullName == "main" then "main" else fullName) aritiesMap)
                     expectedArgTys = extractAllArgTypes fnTy
                     boxedArgs = Array.mapWithIndex (\i argCode ->
                       let argTy = argTypeAt i
                           expectedTy = fromMaybe Any (Array.index expectedArgTys i)
                       in boxUnbox renames valueEnums globalClassFields modNameStr expectedTy argTy argCode
                     ) argsCodeArray
                     callArgs = case Map.lookup fullName reuseContext.strBorrowFns of
                       Just sIdxs -> Array.mapWithIndex (\i bArg ->
                         if Set.member i sIdxs then
                           case Array.index argsArray i of
                             Just argExpr ->
                               let subsequent = Array.drop (i + 1) argsFree
                                   aAlive = Set.union alive (Array.foldl Set.union Set.empty subsequent)
                               in emitBorrowedStrArg false argExpr aAlive
                             Nothing -> bArg
                         else bArg) boxedArgs
                       Nothing -> boxedArgs
                     rawCall = case Map.lookup fullName reuseContext.unboxedAsciiFns of
                       Just aIdxs | not (Array.null aIdxs) ->
                         let prepared = Array.mapWithIndex (\i cArg ->
                               if Array.elem i aIdxs then
                                 case Array.index argsArray i >>= localVarName >>= \nm -> Map.lookup nm reuseContext.knownAsciiStrVars of
                                   Just av -> { pre: "", arg: cArg, asc: Just (Tuple i av) }
                                   Nothing ->
                                     let tmp = "__purust_ub_as_" <> show i
                                     in { pre: "let " <> tmp <> ": &str = " <> cArg <> "; ", arg: tmp, asc: Just (Tuple i (tmp <> ".is_ascii()")) }
                               else { pre: "", arg: cArg, asc: Nothing }
                             ) callArgs
                             preCode = String.joinWith "" (map _.pre prepared)
                             ascMap = Map.fromFoldable (Array.mapMaybe _.asc prepared)
                             ascArgs = map (\i -> fromMaybe "false" (Map.lookup i ascMap)) aIdxs
                             allC = map _.arg prepared <> ascArgs
                         in if preCode == "" then fullName <> "__unboxed(" <> String.joinWith ", " allC <> ")"
                            else "{ " <> preCode <> fullName <> "__unboxed(" <> String.joinWith ", " allC <> ") }"
                       _ -> fullName <> "__unboxed(" <> String.joinWith ", " callArgs <> ")"
                 in Just (convertUnboxedRet reuseContext.typedRecordLayouts renames valueEnums globalClassFields modNameStr fnUk uk rawCall)
              _ -> Nothing
          _, _ -> Nothing
        hoParamVarCall = case localVarName fn >>= \nm -> map (Tuple nm) (Map.lookup nm reuseContext.hoParamVars) of
          Just (Tuple nm sig) | m == Array.length sig.argTys ->
            let boxedArgs = Array.mapWithIndex (\i argCode ->
                  let argTy = argTypeAt i
                      expectedTy = fromMaybe Any (Array.index sig.argTys i)
                  in boxUnbox renames valueEnums globalClassFields modNameStr expectedTy argTy argCode
                ) argsCodeArray
            in Just (Tuple sig.retTy ("(" <> nm <> ")(" <> String.joinWith ", " boxedArgs <> ")"))
          _ -> Nothing
        directHoTopCall = case targetUnboxed, getInner fn of
          Nothing, NeutralExpr (Var (Qualified mbMod (Ident name))) ->
            let modPrefix = case mbMod of
                  Just (ModuleName mn) -> String.replaceAll (Pattern ".") (Replacement "_") mn <> "_"
                  Nothing -> String.replaceAll (Pattern ".") (Replacement "_") modNameStr <> "_"
                fullName = modPrefix <> sanitizeIdent name
                isTopTco = case mbLoop of
                  Just { name: ln, params: lp, tco: true } -> fullName == ln && m == Array.length lp
                  _ -> false
                n = lookupArity fullName
                blockedHoVars = Set.unions
                  [ reuseContext.borrowedStrVars
                  , reuseContext.stackStrVars
                  , reuseContext.borrowedAdtVars
                  , reuseContext.borrowedRcAdtVars
                  , loopInt32Vars mbLoop
                  , Map.keys reuseContext.linearLoopMaps
                  , Map.keys reuseContext.stackListParams
                  , Map.keys reuseContext.twoListQueues
                  , Map.keys reuseContext.intRefVars
                  , Map.keys reuseContext.intSTArrVars
                  , Map.keys reuseContext.intArraySliceVars
                  , Map.keys reuseContext.numArraySliceVars
                  , Map.keys reuseContext.scalarizedRecExitVars
                  , Map.keys reuseContext.flatMapVars
                  ]
                tyStr t = codegenExprTypeWithValueEnums valueEnums modNameStr true t
                sigMatches s1 s2 =
                  Array.length s1.argTys == Array.length s2.argTys
                    && Array.all (\(Tuple a b) -> tyStr a == tyStr b) (Array.zip s1.argTys s2.argTys)
                    && tyStr s1.retTy == tyStr s2.retTy
                isBeneficialHoArg argExpr = case localVarName argExpr of
                  Just nm -> Map.member nm reuseContext.hoParamVars
                  Nothing -> case stripCodegenWrappers argExpr of
                    NeutralExpr (Abs _ _) -> true
                    NeutralExpr (App pFn _) -> isJust (directCallName modNameStr pFn)
                    NeutralExpr (Var _) -> true
                    _ -> false
                emitHoClosureArg depth sig argExpr argAlive fallbackBoxed =
                  let nSig = Array.length sig.argTys
                      etaNames = Array.mapWithIndex (\j _ -> "__ho_a_" <> show depth <> "_" <> show j) sig.argTys
                      etaDecls = String.joinWith ", " (Array.zipWith (\en et -> "mut " <> en <> ": " <> tyStr et) etaNames sig.argTys)
                      retTyStr = tyStr sig.retTy
                      wrapFallback = "{ let __ho_f = " <> fallbackBoxed <> "; move |" <> etaDecls <> "| -> " <> retTyStr <> " { (__ho_f).invoke(" <> String.joinWith ", " etaNames <> ") } }"
                  in if depth > 4 then wrapFallback
                     else case localVarName argExpr >>= \nm -> map (Tuple nm) (Map.lookup nm reuseContext.hoParamVars) of
                       Just (Tuple nm vSig) | sigMatches vSig sig ->
                         if Set.member nm argAlive then nm <> ".clone()" else nm
                       _ -> case extractAbsParams nSig argExpr of
                         Just (Tuple absPs absBody)
                           | dedupAbs <- dedupArgs absPs
                           , Array.length dedupAbs == nSig
                           , Array.all (_ /= "_") dedupAbs
                           , absFvs <- Array.filter (\v -> not (Map.member v aritiesMap) && not (Set.member v allZeroArity) && not (Array.elem v dedupAbs)) (Array.fromFoldable (freeVariables absBody))
                           , Array.all (\v -> not (Set.member v blockedHoVars)) absFvs ->
                               let outClones = String.joinWith "" (Array.mapMaybe (\v -> if Set.member v argAlive then Just ("let mut " <> v <> " = " <> v <> ".clone(); ") else Nothing) absFvs)
                                   inClones = String.joinWith "" (map (\v -> "let mut " <> v <> " = " <> v <> ".clone(); ") absFvs)
                                   absBound = Array.foldl (\b (Tuple p t) -> Map.insert p t b) bound (Array.zip dedupAbs sig.argTys)
                                   absReuse = reuseContext { hoParamVars = Array.foldl (\mp p -> Map.delete p mp) reuseContext.hoParamVars dedupAbs }
                                   rawBody = emitExpr renames valueEnums modNameStr allZeroArity absReuse Nothing aritiesMap globalClassFields absBound Set.empty false absBody
                                   bodyTy = inferTypeExpr modNameStr aritiesMap globalClassFields absBound absBody
                                   convBody = boxUnbox renames valueEnums globalClassFields modNameStr sig.retTy bodyTy rawBody
                                   paramDecls = String.joinWith ", " (Array.zipWith (\p t -> "mut " <> p <> ": " <> tyStr t) dedupAbs sig.argTys)
                               in "{ " <> outClones <> "move |" <> paramDecls <> "| -> " <> retTyStr <> " { " <> inClones <> convBody <> " } }"
                         _ -> case stripCodegenWrappers argExpr of
                           NeutralExpr (App pFn pArgsNe)
                             | Just pNm <- directCallName modNameStr pFn
                             , Just pFnTy <- Map.lookup pNm aritiesMap
                             , pArgTys <- extractAllArgTypes pFnTy
                             , pRetTy <- extractFinalRetType pFnTy
                             , pArgs <- NonEmptyArray.toArray pArgsNe
                             , pLen <- Array.length pArgs
                             , pLen + nSig == Array.length pArgTys
                             , not (Map.member pNm reuseContext.strBorrowFns)
                             , not (Map.member pNm reuseContext.adtBorrowFns)
                             , not (Map.member pNm reuseContext.unboxedRetFns) ->
                                 let pArgsFree = map freeVariables pArgs
                                     mbPHo = case Map.lookup pNm reuseContext.hoSpecFns of
                                       Just pHo | Array.all (\k -> k < pLen) (Array.fromFoldable (Map.keys pHo.hoParams))
                                                , Array.all (\k -> case Array.index pArgs k of
                                                    Just pa -> Set.isEmpty (Set.intersection (freeVariables pa) blockedHoVars)
                                                    Nothing -> false) (Array.fromFoldable (Map.keys pHo.hoParams)) -> Just pHo
                                       _ -> Nothing
                                     evalVars = Array.mapWithIndex (\k _ -> "__ho_e_" <> show depth <> "_" <> show k) pArgs
                                     evalDecls = String.joinWith "" (Array.mapWithIndex (\k pa ->
                                       let subF = Array.drop (k + 1) pArgsFree
                                           paAlive = Set.union argAlive (Array.foldl Set.union Set.empty subF)
                                           expPTy = fromMaybe Any (Array.index pArgTys k)
                                           plainCode =
                                             let r = emitExpr renames valueEnums modNameStr allZeroArity reuseContext (argLoopContext mbLoop) aritiesMap globalClassFields bound paAlive false pa
                                                 t = inferTypeExpr modNameStr aritiesMap globalClassFields bound pa
                                             in boxUnbox renames valueEnums globalClassFields modNameStr expPTy t r
                                           valCode = case mbPHo >>= \pHo -> Map.lookup k pHo.hoParams of
                                             Just pSig -> emitHoClosureArg (depth + 1) pSig pa paAlive plainCode
                                             Nothing -> plainCode
                                       in "let mut __ho_e_" <> show depth <> "_" <> show k <> " = " <> valCode <> "; "
                                     ) pArgs)
                                     inClones = String.joinWith "" (map (\ev -> "let mut " <> ev <> " = " <> ev <> ".clone(); ") evalVars)
                                     etaConvArgs = Array.mapWithIndex (\j en ->
                                       let srcTy = fromMaybe Any (Array.index sig.argTys j)
                                           dstTy = fromMaybe Any (Array.index pArgTys (pLen + j))
                                       in boxUnbox renames valueEnums globalClassFields modNameStr dstTy srcTy en
                                     ) etaNames
                                     calleeSym = if isJust mbPHo then pNm <> "__ho" else pNm
                                     callExpr = calleeSym <> "(" <> String.joinWith ", " (evalVars <> etaConvArgs) <> ")"
                                     convRet = boxUnbox renames valueEnums globalClassFields modNameStr sig.retTy pRetTy callExpr
                                 in "{ " <> evalDecls <> "move |" <> etaDecls <> "| -> " <> retTyStr <> " { " <> inClones <> convRet <> " } }"
                           _ -> wrapFallback
            in case Map.lookup fullName reuseContext.hoSpecFns of
              Just hoInfo
                | not isTopTco && n > 0 && m == n
                , hoIdxs <- Array.fromFoldable (Map.keys hoInfo.hoParams)
                , Array.all (\i -> case Array.index argsArray i of
                    Just a -> Set.isEmpty (Set.intersection (freeVariables a) blockedHoVars)
                    Nothing -> false) hoIdxs
                , Array.any (\i -> case Array.index argsArray i of
                    Just a -> isBeneficialHoArg a
                    Nothing -> false) hoIdxs ->
                    let fnTy = fromMaybe Any (Map.lookup (if fullName == "main" then "main" else fullName) aritiesMap)
                        expectedArgTys = extractAllArgTypes fnTy
                        hoCallArgs = Array.mapWithIndex (\i argCode ->
                          let argTy = argTypeAt i
                              expectedTy = fromMaybe Any (Array.index expectedArgTys i)
                              bArg = boxUnbox renames valueEnums globalClassFields modNameStr expectedTy argTy argCode
                          in case Map.lookup i hoInfo.hoParams, Array.index argsArray i of
                            Just sig, Just argExpr ->
                              let subsequent = Array.drop (i + 1) argsFree
                                  aAlive = Set.union alive (Array.foldl Set.union Set.empty subsequent)
                              in emitHoClosureArg 0 sig argExpr aAlive bArg
                            _, _ -> bArg
                        ) argsCodeArray
                    in Just (boxUnbox renames valueEnums globalClassFields modNameStr appTy (extractFinalRetType fnTy) (fullName <> "__ho(" <> String.joinWith ", " hoCallArgs <> ")"))
              _ -> Nothing
          _, _ -> Nothing
        isAnyTcoCall = case mbLoop of
          Just { name: ln, params: lp, tco: true } ->
            m == Array.length lp && (mbFnName == Just ln || directCallName modNameStr fn == Just ln)
          _ -> false
        resultCode = case preludeDictCall of
          Just (Tuple actualTy dictCode) -> wrapTargetBoxed (boxUnbox renames valueEnums globalClassFields modNameStr appTy actualTy dictCode)
          Nothing -> case typedCall of
            Just (Tuple actualTy typedCode) -> wrapTargetBoxed (boxUnbox renames valueEnums globalClassFields modNameStr appTy actualTy typedCode)
            Nothing -> case hoParamVarCall of
              Just (Tuple actualTy hoVarCode) -> wrapTargetBoxed (boxUnbox renames valueEnums globalClassFields modNameStr appTy actualTy hoVarCode)
              Nothing -> case directLocalCall of
                Just (Tuple actualTy directCode) ->
                  case mbFnName >>= \n -> Map.lookup n reuseContext.unboxedLocalRecs of
                    Just lk ->
                      case targetUnboxed of
                        Just uk -> convertUnboxedRet reuseContext.typedRecordLayouts renames valueEnums globalClassFields modNameStr lk uk directCode
                        Nothing -> boxUnbox renames valueEnums globalClassFields modNameStr appTy actualTy (boxUnboxedRet reuseContext.typedRecordLayouts renames valueEnums globalClassFields modNameStr lk directCode)
                    Nothing -> wrapTargetBoxed (boxUnbox renames valueEnums globalClassFields modNameStr appTy actualTy directCode)
                Nothing -> case directUnboxedTopCall of
                  Just uCall -> uCall
                  Nothing -> case directHoTopCall of
                    Just hoCall -> hoCall
                    Nothing -> if isAnyTcoCall then plainResult else wrapTargetBoxed plainResult
        plainResult = 
            let isTco = case mbLoop, mbFnName of
                  Just { name: ln, params: lp, tco: true }, Just n -> n == ln && m == Array.length lp
                  _, _ -> false
            in case dictionaryResult, Array.head argsArray, Array.head argsCodeArray of
               Just result, Just _, Just code ->
                 boxUnbox renames valueEnums globalClassFields modNameStr result (argTypeAt 0) code
               _, _, _ -> if isTco then
                 case mbLoop of
                   Just { params: lp, tco: true } ->
                     let tempsStr = String.joinWith "" (tcoTemps lp)
                         assignsStr = String.joinWith "" (tcoAssigns lp)
                         contStmt = case reuseContext.countedLoopBounds of
                           Just _ -> "continue;"
                           Nothing -> case reuseContext.altFailJoin of
                             Just aj -> "continue " <> aj.loopLabel <> ";"
                             Nothing -> "continue;"
                     in if tempsStr == "" && assignsStr == "" then contStmt
                        else "{\n" <> tempsStr <> assignsStr <> "        " <> contStmt <> "\n    }"
                   _ -> ""
               else case getInner fn of
                 NeutralExpr (Var (Qualified mbMod (Ident name))) -> 
                   let sName = sanitizeIdent name
                   in
                        let modPrefix = case mbMod of
                              Just (ModuleName mn) -> String.replaceAll (Pattern ".") (Replacement "_") mn <> "_"
                              Nothing -> String.replaceAll (Pattern ".") (Replacement "_") modNameStr <> "_"
                            fullName = modPrefix <> sName
                        in if fullName == "Data_Eq_eqInt" && m == 2 then
                             "purust_core::mk_bool((" <> fromMaybe "" (Array.index argsCodeArray 0) <> ").init_int.unwrap() == (" <> fromMaybe "" (Array.index argsCodeArray 1) <> ").init_int.unwrap())"
                           else if fullName == "Data_Semiring_addInt" && m == 2 then
                             "purust_core::mk_int((" <> fromMaybe "" (Array.index argsCodeArray 0) <> ").init_int.unwrap() + (" <> fromMaybe "" (Array.index argsCodeArray 1) <> ").init_int.unwrap())"
                           else if fullName == "Data_Ring_subInt" && m == 2 then
                             "purust_core::mk_int((" <> fromMaybe "" (Array.index argsCodeArray 0) <> ").init_int.unwrap() - (" <> fromMaybe "" (Array.index argsCodeArray 1) <> ").init_int.unwrap())"
                           else if fullName == "Data_Semiring_mulInt" && m == 2 then
                             "purust_core::mk_int((" <> fromMaybe "" (Array.index argsCodeArray 0) <> ").init_int.unwrap() * (" <> fromMaybe "" (Array.index argsCodeArray 1) <> ").init_int.unwrap())"
                           else if fullName == "Data_Ord_lessThanInt" && m == 2 then
                             "purust_core::mk_bool((" <> fromMaybe "" (Array.index argsCodeArray 0) <> ").init_int.unwrap() < (" <> fromMaybe "" (Array.index argsCodeArray 1) <> ").init_int.unwrap())"
                           else if fullName == "Data_Ord_greaterThanInt" && m == 2 then
                             "purust_core::mk_bool((" <> fromMaybe "" (Array.index argsCodeArray 0) <> ").init_int.unwrap() > (" <> fromMaybe "" (Array.index argsCodeArray 1) <> ").init_int.unwrap())"
                           else if (case mbLoop of
                                 Just { name: ln, params: lp, tco: true } -> fullName == ln && m == Array.length lp
                                 _ -> false) then
                             case mbLoop of
                               Just { params: lp, tco: true } ->
                                 let tempsStr = String.joinWith "" (tcoTemps lp)
                                     assignsStr = String.joinWith "" (tcoAssigns lp)
                                     contStmt = case reuseContext.countedLoopBounds of
                                       Just _ -> "continue;"
                                       Nothing -> case reuseContext.altFailJoin of
                                         Just aj -> "continue " <> aj.loopLabel <> ";"
                                         Nothing -> "continue;"
                                 in if tempsStr == "" && assignsStr == "" then contStmt
                                    else "{\n" <> tempsStr <> assignsStr <> "        " <> contStmt <> "\n    }"
                               _ -> ""
                           else if Map.member (if fullName == "main" then "main" else fullName) aritiesMap then
                             -- Top-level function
                             let n = lookupArity fullName
                                 fnTy = fromMaybe Any (Map.lookup (if fullName == "main" then "main" else fullName) aritiesMap)
                                 expectedArgTys = extractAllArgTypes fnTy
                                 boxedArgs = Array.mapWithIndex (\i argCode -> 
                                    let argTy = argTypeAt i
                                        expectedTy = fromMaybe Any (Array.index expectedArgTys i)
                                    in boxUnbox renames valueEnums globalClassFields modNameStr expectedTy argTy argCode
                                 ) argsCodeArray
                             in if n > 0 then
                               if m == n then
                                 let mbRoStrCall = do
                                       ro <- Map.lookup fullName reuseContext.roStrMapFns
                                       mapArg <- Array.index argsArray ro.paramIdx
                                       mNm <- localVarName mapArg
                                       lm <- Map.lookup mNm reuseContext.linearLoopMaps
                                       guard (lm.kind == LinearRoStrHashMap)
                                       let sIdxs = fromMaybe Set.empty (Map.lookup fullName reuseContext.strBorrowFns)
                                           roArgs = Array.mapWithIndex (\i bArg ->
                                             if i == ro.paramIdx then "&" <> lm.varName
                                             else if Set.member i sIdxs then
                                               case Array.index argsArray i of
                                                 Just argExpr ->
                                                   let subsequent = Array.drop (i + 1) argsFree
                                                       aAlive = Set.union alive (Array.foldl Set.union Set.empty subsequent)
                                                   in emitBorrowedStrArg true argExpr aAlive
                                                 Nothing -> bArg
                                             else bArg) boxedArgs
                                       pure (fullName <> "__ro_strmap(" <> String.joinWith ", " roArgs <> ")")
                                 in if isJust mbRoStrCall then
                                   boxUnbox renames valueEnums globalClassFields modNameStr appTy (extractFinalRetType fnTy) (fromMaybe "" mbRoStrCall)
                                 else case Map.lookup fullName reuseContext.strBorrowFns, Map.lookup fullName reuseContext.adtBorrowFns of
                                   Just sIdxs, _ ->
                                     let sArgs = Array.mapWithIndex (\i bArg ->
                                           if Set.member i sIdxs then
                                             case Array.index argsArray i of
                                               Just argExpr ->
                                                 let subsequent = Array.drop (i + 1) argsFree
                                                     aAlive = Set.union alive (Array.foldl Set.union Set.empty subsequent)
                                                 in emitBorrowedStrArg true argExpr aAlive
                                               Nothing -> bArg
                                           else bArg) boxedArgs
                                         sborrowCall = case Map.lookup fullName reuseContext.sborrowAsciiFns of
                                           Just aIdxs | not (Array.null aIdxs)
                                             , Just knownAsciis <- traverse (\i -> Array.index argsArray i >>= localVarName >>= \nm -> Map.lookup nm reuseContext.knownAsciiStrVars) aIdxs ->
                                               fullName <> "__sborrow_ascii(" <> String.joinWith ", " (sArgs <> knownAsciis) <> ")"
                                           _ -> fullName <> "__sborrow(" <> String.joinWith ", " sArgs <> ")"
                                     in boxUnbox renames valueEnums globalClassFields modNameStr appTy (extractFinalRetType fnTy) sborrowCall
                                   Nothing, Just ab | useAdtBorrowAtCall ab ab.paramIdx ->
                                     let aArgs = Array.mapWithIndex (\i bArg ->
                                           if i == ab.paramIdx then
                                             case Array.index argsArray i of
                                               Just argExpr ->
                                                 let subsequent = Array.drop (i + 1) argsFree
                                                     aAlive = Set.union alive (Array.foldl Set.union Set.empty subsequent)
                                                 in emitBorrowedAdtArg ab argExpr aAlive
                                               Nothing -> bArg
                                           else bArg) boxedArgs
                                     in boxUnbox renames valueEnums globalClassFields modNameStr appTy (extractFinalRetType fnTy) (fullName <> "__aborrow(" <> String.joinWith ", " aArgs <> ")")
                                   Nothing, _ ->
                                     boxUnbox renames valueEnums globalClassFields modNameStr appTy (extractFinalRetType fnTy) (fullName <> "(" <> String.joinWith ", " boxedArgs <> ")")
                               else if m < n then
                                 let missingCount = n - m
                                     etaArgs = Array.mapWithIndex (\i _ -> "eta_" <> show i) (Array.replicate missingCount unit)
                                     evalArgs = Array.mapWithIndex (\i _ -> "eval_arg_" <> show i) argsCodeArray
                                     letArgsCode = Array.mapWithIndex (\i boxedArg -> "        let mut eval_arg_" <> show i <> " = " <> boxedArg <> ";\n") boxedArgs
                                     missingEtasTypes = Array.drop m expectedArgTys
                                     retTy = extractFinalRetType fnTy
                                     etaTypeStrs = map (codegenExprTypeWithValueEnums valueEnums modNameStr false) missingEtasTypes
                                     etaArgsDecl = String.joinWith ", " (Array.zipWith (\eta tyStr -> "mut " <> eta <> ": " <> tyStr) etaArgs etaTypeStrs)
                                     retTyStr = codegenExprTypeWithValueEnums valueEnums modNameStr true retTy
                                     allPassedUnit = Array.all (\t -> unwrapType t == Unit) (Array.take m expectedArgTys)
                                       && Array.all (\a -> case stripCodegenWrappers a of
                                         NeutralExpr (Var (Qualified _ (Ident "unit"))) -> true
                                         NeutralExpr PrimUndefined -> true
                                         _ -> false) argsArray
                                     blockCode = if allPassedUnit && missingCount > 0 && missingCount <= maxNativeFunctionArity then
                                         let unitArgs = Array.replicate m "()"
                                             staticCall = fullName <> "(" <> String.joinWith ", " (unitArgs <> etaArgs) <> ")"
                                         in "purust_core::Func" <> show missingCount <> "::Static(|" <> etaArgsDecl <> "| -> " <> retTyStr <> " {\n    " <> staticCall <> "\n} as fn(" <> String.joinWith ", " etaTypeStrs <> ") -> " <> retTyStr <> ")"
                                       else
                                         let innerArgs = evalArgs <> etaArgs
                                             innerCall = fullName <> "(" <> String.joinWith ", " innerArgs <> ")"
                                             clonesCode = String.joinWith "" (map (\arg -> "    let mut " <> arg <> " = " <> arg <> ".clone();\n") evalArgs)
                                             closureCode = "purust_core::Func" <> show missingCount <> "::Shared(std::rc::Rc::new(move |" <> etaArgsDecl <> "| -> " <> retTyStr <> " {\n" <> clonesCode <> "    " <> innerCall <> "\n}))"
                                         in "{\n" <> String.joinWith "" letArgsCode <> "    " <> closureCode <> "\n}"
                                 in boxUnbox renames valueEnums globalClassFields modNameStr appTy (Func missingEtasTypes retTy) blockCode
                               else
                                 let firstNArgs = Array.take n boxedArgs
                                     baseCall = fullName <> "(" <> String.joinWith ", " firstNArgs <> ")"
                                     remainingTy = extractFinalRetType fnTy
                             in case buildCall remainingTy baseCall n of Tuple actualTy callCode -> boxUnbox renames valueEnums globalClassFields modNameStr appTy actualTy callCode
                             else
                               case buildCall (inferTypeExpr modNameStr aritiesMap globalClassFields bound fn) fnCode 0 of Tuple actualTy callCode -> boxUnbox renames valueEnums globalClassFields modNameStr appTy actualTy callCode
                           else
                             case buildCall (inferTypeExpr modNameStr aritiesMap globalClassFields bound fn) fnCode 0 of Tuple actualTy callCode -> boxUnbox renames valueEnums globalClassFields modNameStr appTy actualTy callCode
                 _ -> case directDictMethod of
                   Just { accTy } ->
                     case buildCall accTy fnCode 0 of Tuple actualTy callCode -> boxUnbox renames valueEnums globalClassFields modNameStr appTy actualTy callCode
                   Nothing -> case directTypedFunc of
                     Just { innerTy } ->
                       case buildCall innerTy fnCode 0 of Tuple actualTy callCode -> boxUnbox renames valueEnums globalClassFields modNameStr appTy actualTy callCode
                     Nothing -> case directDynamicFn of
                       Just { arity } ->
                         let passedArgs = Array.slice 0 arity argsCodeArray
                             boxedAnyArgs = Array.mapWithIndex (\i argCode ->
                               let argTy = argTypeAt i
                               in boxUnbox renames valueEnums globalClassFields modNameStr Any argTy argCode
                             ) passedArgs
                             directCall = "(" <> fnCode <> ").call_func" <> show arity <> "(" <> String.joinWith ", " boxedAnyArgs <> ")"
                         in case buildCall Any directCall arity of Tuple actualTy callCode -> boxUnbox renames valueEnums globalClassFields modNameStr appTy actualTy callCode
                       Nothing ->
                         case buildCall (inferTypeExpr modNameStr aritiesMap globalClassFields bound fn) fnCode 0 of Tuple actualTy callCode -> boxUnbox renames valueEnums globalClassFields modNameStr appTy actualTy callCode
                   
    in resultCode
