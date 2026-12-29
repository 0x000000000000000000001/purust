-- | Monomorphic loop lowering for foreign array traversals (map, filter, foldl/foldr, any, all, find).
module Purust.CodeGen.Effect.TraversalCallEmit
  ( typedTraversalCall
  ) where

import Prelude
import PureScript.Backend.Optimizer.Syntax (BackendAccessor(..), BackendSyntax(..), BackendOperator(..), BackendOperator2(..), BackendOperatorNum(..))
import PureScript.Backend.Optimizer.Semantics (NeutralExpr(..))
import Purust.Analysis.RecordLayouts (RecordRefFieldKind(..), lookupRecordFieldKind, lookupRecordRefFieldKind)
import Purust.DataLayout (ValueEnums)
import PureScript.Backend.Optimizer.CoreFn (ExprType(..), Ident(..), Literal(..), Qualified(..))
import Data.String as String
import Data.Array as Array
import Data.Tuple (Tuple(..))
import Data.Set as Set
import Data.Map as Map
import Data.String.Pattern (Pattern(..))
import Data.Maybe (Maybe(..), fromMaybe, isJust, isNothing)
import Purust.CodeGen.Types (ReuseContext, LoopContext, EmitExprFn, STArrElemKind(..), UnboxedRetKind(..))
import Purust.CodeGen.ReuseContextOps (borrowValueLocalExpr, canBorrowLocalExpr, intSliceGetExpr, intSliceGetUncheckedExpr, isDirectValueLocal)
import Purust.CodeGen.TypeRepr (boxUnbox, closedRecordStruct, codegenExprTypeWithValueEnums, directCallName, freeVariables, getTyPrefix, localVarName, recordFieldIdent, sanitizeIdent, stripCodegenWrappers, unwrapType)
import Purust.CodeGen.TypeRepr.Render (isFloat32Type)
import Purust.CodeGen.Ir.Core (flattenLambda, inferTypeExpr, isNativeInt32Expr, rangeApplication, viewSliceOf)
import Purust.CodeGen.Ir.Analysis (activeInt32Vars, argLoopContext)
import Purust.CodeGen.Loop.Analysis (borrowedReadVars)
import Purust.CodeGen.Loop.SliceBceAnalysis (emitBceUsizeIndex)
import Purust.CodeGen.Expr.AbsEmit (emitInt32Expr)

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

  -- Typed array reads avoid boxing elements, hoisted slices index directly,
  -- and direct Value locals or closed-record fields borrow without cloning.
  unsafeIndexTraversal xsArg idxArg =
    let xsTy = infer xsArg
        int32s = activeInt32Vars reuseContext mbLoop
        emitIdx idxAlive =
          if not (Set.isEmpty int32s) && isNativeInt32Expr int32s idxArg
          then emitInt32Expr emitExpr renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound idxAlive idxArg
          else boxUnbox renames valueEnums globalClassFields currentMod Int (infer idxArg)
            (emitExpr renames valueEnums currentMod allZeroArity reuseContext (argLoopContext mbLoop) aritiesMap globalClassFields bound idxAlive false idxArg)
        outInfo = case unwrapType xsTy of
          Array Int -> { ty: Int, method: "array_get_int" }
          Array Number -> { ty: Number, method: "array_get_number" }
          Array elT | isFloat32Type elT -> { ty: elT, method: "array_get_float32" }
          _ -> { ty: Any, method: "array_get" }
        unboxValElem elRef = case unwrapType xsTy of
          Array Int -> Tuple Int ("match " <> elRef <> " { purust_core::Value::Int(__n) => *__n, __v => __v.unwrap_int_slow() }")
          Array Number -> Tuple Number ("match " <> elRef <> " { purust_core::Value::Number(__n) => *__n, __v => __v.unwrap_number() }")
          Array elT | isFloat32Type elT -> Tuple elT ("match " <> elRef <> " { purust_core::Value::Float32(__n) => *__n, __v => __v.unwrap_float32() }")
          _ -> Tuple Any ("(" <> elRef <> ").clone()")
    in case viewSliceOf mbLoop xsArg of
      Just view -> case view.elemVar of
        Just ev | localVarName idxArg == Just ev.idxVar ->
          if view.int32 then pure (Tuple Int ("(*" <> ev.elVar <> " as i64)"))
          else if not view.boxed then pure (Tuple outInfo.ty ("*" <> ev.elVar))
          else pure (unboxValElem ev.elVar)
        _ ->
          let idxUsize = "(" <> emitIdx alive <> ") as usize"
          in if view.int32 then pure (Tuple Int ("(" <> view.arg <> "[" <> idxUsize <> "] as i64)"))
          else if not view.boxed then pure (Tuple outInfo.ty (view.arg <> "[" <> idxUsize <> "]"))
          else pure (unboxValElem ("&" <> view.arg <> "[" <> idxUsize <> "]"))
      Nothing ->
        let bceI32s = activeInt32Vars reuseContext mbLoop
            bceIdx nm = reuseContext.sliceBce >>= \bce -> emitBceUsizeIndex bceI32s bce nm idxArg
            sliceGet nm sv = case bceIdx nm of
              Just "__BCE_STATIC__" -> "unsafe { *" <> sv <> ".get_unchecked((" <> emitIdx alive <> ") as usize) }"
              Just uExpr -> "unsafe { *" <> sv <> ".get_unchecked(" <> uExpr <> ") }"
              Nothing -> sv <> "[(" <> emitIdx alive <> ") as usize]"
            sliceRef nm sv = case bceIdx nm of
              Just "__BCE_STATIC__" -> "unsafe { " <> sv <> ".get_unchecked((" <> emitIdx alive <> ") as usize) }"
              Just uExpr -> "unsafe { " <> sv <> ".get_unchecked(" <> uExpr <> ") }"
              Nothing -> "&" <> sv <> "[(" <> emitIdx alive <> ") as usize]"
        in case localVarName xsArg >>= \nm -> map (Tuple nm) (Map.lookup nm reuseContext.intArraySliceVars) of
        Just (Tuple nm sliceVar) ->
          let intVal = case bceIdx nm of
                Just "__BCE_STATIC__" -> intSliceGetUncheckedExpr reuseContext nm sliceVar ("(" <> emitIdx alive <> ") as usize")
                Just uExpr -> intSliceGetUncheckedExpr reuseContext nm sliceVar uExpr
                Nothing -> intSliceGetExpr reuseContext nm sliceVar ("(" <> emitIdx alive <> ") as usize")
          in pure (Tuple Int intVal)
        Nothing -> case localVarName xsArg >>= \nm -> map (Tuple nm) (Map.lookup nm reuseContext.numArraySliceVars) of
          Just (Tuple nm sliceVar) -> pure (Tuple Number (sliceGet nm sliceVar))
          Nothing -> case localVarName xsArg >>= \nm -> map (Tuple nm) (Map.lookup nm reuseContext.f32ArraySliceVars) of
            Just (Tuple nm sliceVar) -> pure (Tuple outInfo.ty (sliceGet nm sliceVar))
            Nothing -> case Tuple (localVarName xsArg >>= \nm -> map (Tuple nm) (Map.lookup nm reuseContext.flatRecSliceVars)) (localVarName xsArg >>= \nm -> map (Tuple nm) (Map.lookup nm reuseContext.boxedArraySliceVars)) of
              Tuple (Just (Tuple nm fr)) _ -> pure (Tuple Any ("purust_core::" <> fr.structName <> "::into_value((" <> sliceRef nm fr.sliceVar <> ").clone())"))
              Tuple Nothing (Just (Tuple nm sliceVar)) -> pure (unboxValElem (sliceRef nm sliceVar))
              Tuple Nothing Nothing -> case localVarName xsArg >>= flip Map.lookup reuseContext.borrowedFrozenSTArrs of
                Just fz ->
                  let idxUsize = "(" <> emitIdx alive <> ") as usize"
                      rawElem = case fz.elemKind of
                        STArrInt -> Tuple Int ("(" <> fz.vecVar <> "[" <> idxUsize <> "] as i64)")
                        STArrByte -> Tuple Int ("(" <> fz.vecVar <> "[" <> idxUsize <> "] as i64)")
                        STArrByteGuard -> Tuple Int ("(" <> fz.vecVar <> ".peek_partial(" <> idxUsize <> "))")
                        STArrNumber -> Tuple Number (fz.vecVar <> "[" <> idxUsize <> "]")
                        STArrBool -> Tuple Boolean (fz.vecVar <> "[" <> idxUsize <> "]")
                        STArrAdt _ _ _ -> Tuple Any (fz.vecVar <> "[" <> idxUsize <> "].clone()")
                        STArrBoxed -> unboxValElem ("&" <> fz.vecVar <> "[" <> idxUsize <> "]")
                  in pure rawElem
                Nothing -> case stripCodegenWrappers xsArg of
                  NeutralExpr (Accessor recBase (GetProp k))
                    | Just bNm <- localVarName recBase
                    , Just (UnboxedRecord fs) <- Map.lookup bNm reuseContext.unboxedVars
                    , Just fIdx <- Array.findIndex (\(Tuple fk _) -> fk == k) fs
                    , Just (Tuple _ Any) <- Array.index fs fIdx ->
                        pure (Tuple outInfo.ty ("((" <> bNm <> "." <> show fIdx <> ")." <> outInfo.method <> "((" <> emitIdx (Set.insert bNm alive) <> ") as usize))"))
                  NeutralExpr (Accessor recBase (GetProp k))
                    | Just bNm <- localVarName recBase
                    , Just dr <- Map.lookup bNm reuseContext.directRecPtrVars
                    , Set.member k dr.fieldSet
                    , isNothing (lookupRecordFieldKind reuseContext.typedRecordLayouts dr.structName k)
                    , lookupRecordRefFieldKind reuseContext.typedRecordLayouts dr.structName k == Just FieldBoxedArray ->
                        pure (unboxValElem ("&" <> dr.ptrVar <> "." <> recordFieldIdent renames k <> ".as_deref().expect(\"Array index out of bounds\")[(" <> emitIdx (Set.insert bNm alive) <> ") as usize]"))
                  NeutralExpr (Accessor recBase (GetProp k))
                    | Just bNm <- localVarName recBase
                    , Just dr <- Map.lookup bNm reuseContext.directRecPtrVars
                    , Set.member k dr.fieldSet
                    , isNothing (lookupRecordFieldKind reuseContext.typedRecordLayouts dr.structName k)
                    , isNothing (lookupRecordRefFieldKind reuseContext.typedRecordLayouts dr.structName k) ->
                        pure (Tuple outInfo.ty ("(" <> dr.ptrVar <> "." <> recordFieldIdent renames k <> ".as_ref().unwrap()." <> outInfo.method <> "((" <> emitIdx (Set.insert bNm alive) <> ") as usize))"))
                  NeutralExpr (Accessor recBase (GetProp k))
                    | Just bNm <- localVarName recBase
                    , isDirectValueLocal reuseContext bNm
                    , recBaseTy <- infer recBase
                    , rustTy recBaseTy == "crate::UnknownType"
                    , Just rec <- closedRecordStruct reuseContext.typedRecordLayouts renames reuseContext.knownRecordShapes recBaseTy
                    , Set.member k rec.fieldSet
                    , isNothing (lookupRecordFieldKind reuseContext.typedRecordLayouts rec.structName k)
                    , lookupRecordRefFieldKind reuseContext.typedRecordLayouts rec.structName k == Just FieldBoxedArray ->
                        let refE = borrowValueLocalExpr reuseContext bNm
                            Tuple _ boxedRead = unboxValElem ("&__rr." <> recordFieldIdent renames k <> ".as_deref().expect(\"Array index out of bounds\")[__arr_idx]")
                        in pure (Tuple outInfo.ty ("({ let __arr_idx = (" <> emitIdx (Set.insert bNm alive) <> ") as usize; let __rb = " <> refE <> "; if let std::option::Option::Some(__rr) = purust_core::" <> rec.structName <> "::borrow_from_value(__rb) { " <> boxedRead <> " } else { __rb.__purust_dyn_borrow_slow(" <> show k <> ")." <> outInfo.method <> "(__arr_idx) } })"))
                  NeutralExpr (Accessor recBase (GetProp k))
                    | Just bNm <- localVarName recBase
                    , isDirectValueLocal reuseContext bNm
                    , recBaseTy <- infer recBase
                    , rustTy recBaseTy == "crate::UnknownType"
                    , Just rec <- closedRecordStruct reuseContext.typedRecordLayouts renames reuseContext.knownRecordShapes recBaseTy
                    , Set.member k rec.fieldSet
                    , isNothing (lookupRecordFieldKind reuseContext.typedRecordLayouts rec.structName k)
                    , isNothing (lookupRecordRefFieldKind reuseContext.typedRecordLayouts rec.structName k) ->
                        let refE = borrowValueLocalExpr reuseContext bNm
                        in pure (Tuple outInfo.ty ("({ let __arr_idx = (" <> emitIdx (Set.insert bNm alive) <> ") as usize; let __rb = " <> refE <> "; if let std::option::Option::Some(__rr) = purust_core::" <> rec.structName <> "::borrow_from_value(__rb) { __rr." <> recordFieldIdent renames k <> ".as_ref().unwrap()." <> outInfo.method <> "(__arr_idx) } else { __rb.__purust_dyn_borrow_slow(" <> show k <> ")." <> outInfo.method <> "(__arr_idx) } })"))
                  _ -> case localVarName xsArg of
                    Just aNm
                      | isDirectValueLocal reuseContext aNm
                      , rustTy xsTy == "crate::UnknownType" ->
                          pure (Tuple outInfo.ty ("(" <> aNm <> ")." <> outInfo.method <> "((" <> emitIdx (Set.insert aNm alive) <> ") as usize)"))
                    _ ->
                      if outInfo.ty /= Any then
                        let xsAlive = if canBorrowLocalExpr reuseContext xsArg then Set.difference alive (borrowedReadVars xsArg) else alive
                            xsCode = emitExpr renames valueEnums currentMod allZeroArity reuseContext (argLoopContext mbLoop) aritiesMap globalClassFields bound xsAlive false xsArg
                        in pure (Tuple outInfo.ty ("(" <> boxUnbox renames valueEnums globalClassFields currentMod Any xsTy xsCode <> ")." <> outInfo.method <> "((" <> emitIdx alive <> ") as usize)"))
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

