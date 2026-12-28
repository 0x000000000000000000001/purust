-- | Lambda/abstraction emission, adapted uncurried closures, and unboxed i32 expression helpers.
module Purust.CodeGen.Expr.AbsEmit
  ( emitInt32Expr
  , genAbs
  , genEffectAbs
  , genAbsWithEffect
  , genAdaptedAbs
  , tryEmitAdaptedAbs
  , tryEmitAdaptedAbsWithLoop
  ) where

import Prelude
import PureScript.Backend.Optimizer.Syntax (BackendSyntax(..), BackendOperator(..), BackendOperator1(..), BackendOperator2(..), BackendOperatorNum(..), Pair(..))
import PureScript.Backend.Optimizer.Semantics (NeutralExpr(..))
import Purust.CodeGen.Prelude (maxNativeFunctionArity)
import Purust.Analysis.OwnedFields (projectionChain)
import Purust.DataLayout (ValueEnums)
import PureScript.Backend.Optimizer.CoreFn (ExprType(..), Ident(..), Literal(..), ModuleName(..), Qualified(..))
import Data.String as String
import Data.Array as Array
import Data.Array.NonEmpty as NonEmptyArray
import Data.Newtype (unwrap)
import Data.Tuple (Tuple(..))
import Data.Set as Set
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe, isNothing)
import Purust.CodeGen.Types (ReuseContext, LoopContext, EmitExprFn)
import Purust.CodeGen.TypeRepr (unwrapType, codegenExprTypeWithValueEnums, boxUnbox, extractAllArgTypes, extractFinalRetType, extractCheapAbsParams, stripCodegenWrappers, directCallName, isEffectNode, inlineJoinThunk, arrayIntrinsicCall, freeVariables, sanitizeIdent)
import Purust.CodeGen.Ir.Core (literalPowerOfTwoMask, literalPositiveInt32, isExactInt32MulWith, inferTypeExpr, enterClosureScope)
import Purust.CodeGen.Ir.Analysis (activeInt32Vars, argLoopContext, emitFastRemEuclidI32)
import Purust.CodeGen.Ir.Simplify (expandLocalFnCaptures)

emitInt32Expr
  :: EmitExprFn -> Map.Map String String
  -> ValueEnums
  -> String
  -> Set.Set String
  -> ReuseContext
  -> Maybe LoopContext
  -> Map.Map String ExprType
  -> Map.Map String (Array (Tuple String ExprType))
  -> Map.Map String ExprType
  -> Set.Set String
  -> NeutralExpr
  -> String
emitInt32Expr emitExpr renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound alive e =
  let int32s = activeInt32Vars reuseContext mbLoop
      go a expr = emitInt32Expr emitExpr renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound a expr
      fallback a expr =
        let ty = inferTypeExpr currentMod aritiesMap globalClassFields bound expr
            effExpr = if unwrapType ty == Any then NeutralExpr (Typed Int expr) else expr
            effTy = if unwrapType ty == Any then Int else ty
            raw = emitExpr renames valueEnums currentMod allZeroArity reuseContext (argLoopContext mbLoop) aritiesMap globalClassFields bound a false effExpr
        in "((" <> boxUnbox renames valueEnums globalClassFields currentMod Int effTy raw <> ") as i32)"
  in case stripCodegenWrappers e of
    NeutralExpr (Fail _) -> "unimplemented!()"
    NeutralExpr (Local mbId lvl) ->
      let name = case mbId of
            Just (Ident n) -> sanitizeIdent n
            Nothing -> "lvl_" <> show (unwrap lvl)
      in if Set.member name int32s then name else fallback alive e
    NeutralExpr (Lit (LitInt i)) | i >= bottom && i <= top ->
      if i == bottom then "i32::MIN" else show i <> "_i32"
    NeutralExpr (PrimOp (Op1 OpIntNegate a)) ->
      "(" <> go alive a <> ").wrapping_neg()"
    NeutralExpr (PrimOp (Op1 OpIntBitNot a)) ->
      "(!" <> go alive a <> ")"
    NeutralExpr (PrimOp (Op2 (OpIntNum OpAdd) a b)) ->
      "(" <> go (Set.union alive (freeVariables b)) a <> ").wrapping_add(" <> go alive b <> ")"
    NeutralExpr (PrimOp (Op2 (OpIntNum OpSubtract) a b)) ->
      "(" <> go (Set.union alive (freeVariables b)) a <> ").wrapping_sub(" <> go alive b <> ")"
    NeutralExpr (PrimOp (Op2 (OpIntNum OpMultiply) a b)) | isExactInt32MulWith reuseContext.smallMulIntVars reuseContext.smallMulMaybeIntVars a b ->
      "(" <> go (Set.union alive (freeVariables b)) a <> ").wrapping_mul(" <> go alive b <> ")"
    NeutralExpr (PrimOp (Op2 (OpIntNum OpMod) a b)) | Just mask <- literalPowerOfTwoMask b ->
      "((" <> go alive a <> ") & " <> show mask <> "_i32)"
    NeutralExpr (PrimOp (Op2 (OpIntNum OpMod) a b)) | Just k <- literalPositiveInt32 b ->
      emitFastRemEuclidI32 a k (go alive a)
    NeutralExpr (PrimOp (Op2 OpIntBitAnd a b)) ->
      "((" <> go (Set.union alive (freeVariables b)) a <> ") & (" <> go alive b <> "))"
    NeutralExpr (PrimOp (Op2 OpIntBitOr a b)) ->
      "((" <> go (Set.union alive (freeVariables b)) a <> ") | (" <> go alive b <> "))"
    NeutralExpr (PrimOp (Op2 OpIntBitXor a b)) ->
      "((" <> go (Set.union alive (freeVariables b)) a <> ") ^ (" <> go alive b <> "))"
    NeutralExpr (PrimOp (Op2 OpIntBitShiftLeft a b)) ->
      "(" <> go (Set.union alive (freeVariables b)) a <> ").wrapping_shl(((" <> go alive b <> ") as u32) & 31)"
    NeutralExpr (PrimOp (Op2 OpIntBitShiftRight a b)) ->
      "(" <> go (Set.union alive (freeVariables b)) a <> ").wrapping_shr(((" <> go alive b <> ") as u32) & 31)"
    NeutralExpr (PrimOp (Op2 OpIntBitZeroFillShiftRight a b)) ->
      "(((" <> go (Set.union alive (freeVariables b)) a <> ") as u32).wrapping_shr(((" <> go alive b <> ") as u32) & 31) as i32)"
    NeutralExpr (Branch branches def) ->
      let branchesArr = NonEmptyArray.toArray branches
          branchCode = Array.mapWithIndex (\i (Pair cond body) ->
            let subsequent = Array.drop (i + 1) branchesArr
                varsSubsequent = Array.foldl (\acc (Pair c b) -> Set.union acc (Set.union (freeVariables c) (freeVariables b))) (freeVariables def) subsequent
                aliveForCond = Set.union alive (Set.union (freeVariables body) varsSubsequent)
                condRaw = emitExpr renames valueEnums currentMod allZeroArity reuseContext (argLoopContext mbLoop) aritiesMap globalClassFields bound aliveForCond false cond
                condTy = inferTypeExpr currentMod aritiesMap globalClassFields bound cond
                condFinal = boxUnbox renames valueEnums globalClassFields currentMod Boolean condTy condRaw
            in "if " <> condFinal <> " { " <> go alive body <> " }") branchesArr
      in String.joinWith " else " branchCode <> " else { " <> go alive def <> " }"
    _ -> fallback alive e

closureMustCloneOutside :: ReuseContext -> Set.Set String -> Set.Set String
closureMustCloneOutside reuseContext alive =
  Set.unions
    [ alive
    , Map.keys reuseContext.intArraySliceVars
    , Map.keys reuseContext.asciiStrByteSliceVars
    , Map.keys reuseContext.linearLoopMaps
    , Map.keys reuseContext.directRecPtrVars
    , reuseContext.borrowedRefValVars
    , reuseContext.borrowedRcAdtVars
    , reuseContext.borrowedFuncVars
    , reuseContext.borrowedPursStrVars
    , reuseContext.borrowedStrVars
    ]

closureCloneOutsideExpr :: ReuseContext -> String -> String
closureCloneOutsideExpr reuseContext v =
  let sv = sanitizeIdent v
  in case Map.lookup v reuseContext.directRecPtrVars of
       Just dr -> "purust_core::" <> dr.structName <> "::into_value((*(" <> dr.ptrVar <> ")).clone())"
       Nothing ->
         if Set.member v reuseContext.borrowedRefValVars || Set.member v reuseContext.borrowedFuncVars || Set.member v reuseContext.borrowedPursStrVars then "(*" <> sv <> ").clone()"
         else if Set.member v reuseContext.borrowedRcAdtVars then "std::rc::Rc::clone(" <> sv <> ")"
         else if Set.member v reuseContext.borrowedStrVars then "purust_core::PursString::from_str_slice(" <> sv <> ")"
         else sv <> ".clone()"

genAbs :: EmitExprFn -> Map.Map String String -> ValueEnums -> String -> Set.Set String -> ReuseContext -> Maybe LoopContext -> Map.Map String ExprType -> Map.Map String (Array (Tuple String ExprType)) -> Map.Map String ExprType -> Set.Set String -> Array String -> ExprType -> NeutralExpr -> String
genAbs emitExpr renames valueEnums = genAbsWithEffect emitExpr renames false valueEnums

genEffectAbs :: EmitExprFn -> Map.Map String String -> ValueEnums -> String -> Set.Set String -> ReuseContext -> Maybe LoopContext -> Map.Map String ExprType -> Map.Map String (Array (Tuple String ExprType)) -> Map.Map String ExprType -> Set.Set String -> Array String -> ExprType -> NeutralExpr -> String
genEffectAbs emitExpr renames valueEnums = genAbsWithEffect emitExpr renames true valueEnums

genAbsWithEffect :: EmitExprFn -> Map.Map String String -> Boolean -> ValueEnums -> String -> Set.Set String -> ReuseContext -> Maybe LoopContext -> Map.Map String ExprType -> Map.Map String (Array (Tuple String ExprType)) -> Map.Map String ExprType -> Set.Set String -> Array String -> ExprType -> NeutralExpr -> String
genAbsWithEffect emitExpr renames executeEffect valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound alive [] _ body =
    -- Empty UncurriedAbs binders still introduce a function. Emitting the body
    -- here eagerly evaluates unselected case branches and duplicates shared
    -- continuations during self-compilation.
    let callbackTy = Func [Unit] Any
    in boxUnbox renames valueEnums globalClassFields currentMod Any callbackTy
      (genAbsWithEffect emitExpr renames executeEffect valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound alive ["_"] callbackTy body)
genAbsWithEffect emitExpr renames executeEffect valueEnums currentMod allZeroArity reuseContext _ aritiesMap globalClassFields bound alive paramsArr fnTy body =
    let
      absReuse = enterClosureScope paramsArr reuseContext
      capturedVars = expandLocalFnCaptures absReuse.localDirectFns (Set.difference (freeVariables body) (Set.fromFoldable paramsArr))
      expectedArgTys = extractAllArgTypes fnTy
      expectedRetTy = extractFinalRetType fnTy

      newBound = Array.foldr (\(Tuple i p) b -> 
          let pTy = fromMaybe Any (Array.index expectedArgTys i)
          in if p == "_" then b else Map.insert (sanitizeIdent p) pTy b
        ) bound (Array.mapWithIndex Tuple paramsArr)

      arity = Array.length paramsArr
      isFuncN = arity > 0 && arity <= maxNativeFunctionArity && arity == Array.length expectedArgTys
      mustCloneOutside = closureMustCloneOutside reuseContext alive
      cloneOutsideExpr = closureCloneOutsideExpr reuseContext
    in if isFuncN then
      let
        remainingArgs = Array.drop arity expectedArgTys
        innermostExpectedRetTy = if Array.length remainingArgs > 0 then Func remainingArgs expectedRetTy else expectedRetTy
        boxedBody = if executeEffect then
            let rawCode = emitExpr renames valueEnums currentMod allZeroArity absReuse Nothing aritiesMap globalClassFields newBound capturedVars false body
            in boxUnbox renames valueEnums globalClassFields currentMod innermostExpectedRetTy Any ("(" <> rawCode <> ").unwrap_func1()(purust_core::Value::Unit)")
          else case tryEmitAdaptedAbs emitExpr renames valueEnums currentMod allZeroArity absReuse aritiesMap globalClassFields newBound capturedVars innermostExpectedRetTy body of
            Just adapted -> adapted
            Nothing ->
              let bodyTy = inferTypeExpr currentMod aritiesMap globalClassFields newBound body
                  rawCode = emitExpr renames valueEnums currentMod allZeroArity absReuse Nothing aritiesMap globalClassFields newBound capturedVars false body
              in boxUnbox renames valueEnums globalClassFields currentMod innermostExpectedRetTy bodyTy rawCode
        
        argsCodeArr = Array.mapWithIndex (\i _ -> "mut _a" <> show i <> ": " <> codegenExprTypeWithValueEnums valueEnums currentMod false (fromMaybe Any (Array.index expectedArgTys i))) paramsArr
        argsCode = String.joinWith ", " argsCodeArr
        
        processParam (Tuple i p) st =
            if p == "_" then
                { code: st.code <> "    drop(_a" <> show i <> ");\n", bound: st.bound }
            else if Set.member p st.bound then
                { code: st.code <> "    drop(_a" <> show i <> ");\n", bound: st.bound }
            else
                let boundParams = Set.insert p st.bound
                in if Set.member p (freeVariables body) then
                    { code: "    let mut " <> sanitizeIdent p <> " = _a" <> show i <> ";\n" <> st.code, bound: boundParams }
                else
                    { code: st.code <> "    drop(_a" <> show i <> ");\n", bound: boundParams }
        
        letBindingsAndDrops = (Array.foldr processParam { code: "", bound: Set.empty } (Array.mapWithIndex Tuple paramsArr)).code
        
        retTyStr = codegenExprTypeWithValueEnums valueEnums currentMod true innermostExpectedRetTy
        
        toCloneOutside = Array.filter (\v -> not (Map.member v aritiesMap) && not (Set.member v allZeroArity)) (Array.fromFoldable (Set.intersection capturedVars mustCloneOutside))
        ufnCloneFor v = case Map.lookup (sanitizeIdent v) absReuse.unwrappedUncurriedVars of
          Just ufn -> "    let " <> ufn.varName <> " = " <> ufn.varName <> ".clone();\n"
          Nothing -> ""
        outsideClonesCode = String.joinWith "" (map (\v -> "    let mut " <> sanitizeIdent v <> " = " <> cloneOutsideExpr v <> ";\n" <> ufnCloneFor v) toCloneOutside)
        
        realCapturedVars = Set.filter (\v -> not (Map.member v aritiesMap) && not (Set.member v allZeroArity)) capturedVars
        
        closureCode = if Set.isEmpty realCapturedVars then
            "purust_core::Func" <> show arity <> "::Static(|" <> argsCode <> "| -> " <> retTyStr <> " {\n" <> letBindingsAndDrops <> "    " <> boxedBody <> "\n} as fn(" <> String.joinWith ", " (map (\(Tuple i _) -> codegenExprTypeWithValueEnums valueEnums currentMod false (fromMaybe Any (Array.index expectedArgTys i))) (Array.mapWithIndex Tuple paramsArr)) <> ") -> " <> retTyStr <> ")"
          else
            "purust_core::Func" <> show arity <> "::Shared(std::rc::Rc::new(move |" <> argsCode <> "| -> " <> retTyStr <> " {\n" <> letBindingsAndDrops <> "    " <> boxedBody <> "\n}))"
            
      in if Array.length toCloneOutside > 0 then
           "{\n" <> outsideClonesCode <> "    " <> closureCode <> "\n}"
         else closureCode
    else
      let
        initialState = { 
          freeVars: expandLocalFnCaptures absReuse.localDirectFns (freeVariables body), 
          isInnermost: true, 
          code: 
            let remainingArgs = Array.drop (Array.length paramsArr) expectedArgTys
                innermostExpectedRetTy = if Array.length remainingArgs > 0 then Func remainingArgs expectedRetTy else expectedRetTy
            in if executeEffect then
                 let rawCode = emitExpr renames valueEnums currentMod allZeroArity absReuse Nothing aritiesMap globalClassFields newBound capturedVars false body
                 in boxUnbox renames valueEnums globalClassFields currentMod innermostExpectedRetTy Any ("(" <> rawCode <> ").unwrap_func1()(purust_core::Value::Unit)")
               else case tryEmitAdaptedAbs emitExpr renames valueEnums currentMod allZeroArity absReuse aritiesMap globalClassFields newBound capturedVars innermostExpectedRetTy body of
                 Just adapted -> adapted
                 Nothing ->
                   let bodyTy = inferTypeExpr currentMod aritiesMap globalClassFields newBound body
                       rawCode = emitExpr renames valueEnums currentMod allZeroArity absReuse Nothing aritiesMap globalClassFields newBound capturedVars false body
                   in boxUnbox renames valueEnums globalClassFields currentMod innermostExpectedRetTy bodyTy rawCode
        }
        
        finalState = Array.foldr (\(Tuple i p) st -> 
            let
               pTy = fromMaybe Any (Array.index expectedArgTys i)
               pCode = "mut _a0: " <> codegenExprTypeWithValueEnums valueEnums currentMod false pTy
               remainingArgTys = Array.drop (i + 1) expectedArgTys
               thisRetTy = if Array.length remainingArgTys > 0 then Func remainingArgTys expectedRetTy else expectedRetTy
               retTyStr = codegenExprTypeWithValueEnums valueEnums currentMod true thisRetTy
               
               neededByInner = st.freeVars
               pIsUsed = Set.member p neededByInner
               
               letBindingAndDrop = 
                   if p == "_" then "    drop(_a0);\n"
                   else if pIsUsed then "    let mut " <> sanitizeIdent p <> " = _a0;\n"
                   else "    drop(_a0);\n"
               thisClosureCaptures = Set.delete p neededByInner
               realThisClosureCaptures = Set.filter (\v -> not (Map.member v aritiesMap) && not (Set.member v allZeroArity)) thisClosureCaptures
               toClone = Array.filter (\v -> not (Map.member v aritiesMap) && not (Set.member v allZeroArity)) (Array.fromFoldable thisClosureCaptures)
               ufnCloneInner v = case Map.lookup (sanitizeIdent v) absReuse.unwrappedUncurriedVars of
                 Just ufn -> "    let " <> ufn.varName <> " = " <> ufn.varName <> ".clone();\n"
                 Nothing -> ""
               clonesCode = String.joinWith "" (map (\v -> "    let mut " <> sanitizeIdent v <> " = " <> sanitizeIdent v <> ".clone();\n" <> ufnCloneInner v) toClone)
               
               newCode = if Set.isEmpty realThisClosureCaptures then
                   "purust_core::Func1::Static(|" <> pCode <> "| -> " <> retTyStr <> " {\n" <>
                   clonesCode <> letBindingAndDrop <> "    " <> st.code <> "\n" <>
                   "} as fn(" <> codegenExprTypeWithValueEnums valueEnums currentMod false pTy <> ") -> " <> retTyStr <> ")"
                 else
                   "purust_core::Func1::Shared(std::rc::Rc::new(move |" <> pCode <> "| -> " <> retTyStr <> " {\n" <>
                   clonesCode <> letBindingAndDrop <> "    " <> st.code <> "\n" <>
                   "}))"
            in { freeVars: thisClosureCaptures, isInnermost: false, code: newCode }
        ) initialState (Array.mapWithIndex Tuple paramsArr)
        
        toCloneOutside = Array.filter (\v -> not (Map.member v aritiesMap) && not (Set.member v allZeroArity)) (Array.fromFoldable (Set.intersection finalState.freeVars mustCloneOutside))
        ufnCloneOuter v = case Map.lookup (sanitizeIdent v) absReuse.unwrappedUncurriedVars of
          Just ufn -> "let " <> ufn.varName <> " = " <> ufn.varName <> ".clone();\n    "
          Nothing -> ""
        outsideClonesCode = String.joinWith "" (map (\v -> "let mut " <> sanitizeIdent v <> " = " <> cloneOutsideExpr v <> ";\n    " <> ufnCloneOuter v) toCloneOutside)
        wrappedCode = if Array.length toCloneOutside > 0 then
            "{\n    " <> outsideClonesCode <> finalState.code <> "\n}"
          else finalState.code
      in wrappedCode

-- Emit a lambda directly at `outerArgTys -> outerRetTy` while keeping its
-- body bound at `innerArgTys`, avoiding an extra Rc forwarding closure when a
-- concrete closure is passed to a polymorphic (`Any` or differently-typed) ABI.
genAdaptedAbs :: EmitExprFn -> Map.Map String String -> Boolean -> ValueEnums -> String -> Set.Set String -> ReuseContext -> Map.Map String ExprType -> Map.Map String (Array (Tuple String ExprType)) -> Map.Map String ExprType -> Set.Set String -> Array String -> Array ExprType -> Array ExprType -> ExprType -> NeutralExpr -> String
genAdaptedAbs emitExpr renames executeEffect valueEnums currentMod allZeroArity reuseContext aritiesMap globalClassFields bound alive paramsArr innerArgTys outerArgTys outerRetTy body =
  let
    rawBodyFvs = freeVariables body
    absReuse = enterClosureScope paramsArr reuseContext
    capturedVars = expandLocalFnCaptures absReuse.localDirectFns (Set.difference rawBodyFvs (Set.fromFoldable paramsArr))
    arity = Array.length paramsArr
    -- Keep function-typed parameters at their outer representation (or zero-alloc
    -- Value-level FuncN when outer is Any) instead of eagerly wrapping them in an
    -- Rc adapter closure at lambda entry. This prevents O(n^2) closure wrapper
    -- chaining when recursive dictionary methods (such as List's Bind.bind)
    -- forward a callback back to the polymorphic outer ABI.
    effectiveParamTy :: Int -> ExprType
    effectiveParamTy i =
      let innerTy = fromMaybe Any (Array.index innerArgTys i)
          outerTy = fromMaybe Any (Array.index outerArgTys i)
          innerRepr = codegenExprTypeWithValueEnums valueEnums currentMod false innerTy
          outerRepr = codegenExprTypeWithValueEnums valueEnums currentMod false outerTy
      in if innerRepr == outerRepr then innerTy
         else case unwrapType innerTy of
           Func innerArgs _
             | fnArity <- Array.length innerArgs
             , fnArity > 0 && fnArity <= maxNativeFunctionArity ->
                 case unwrapType outerTy of
                   Func outerArgs _ | Array.length outerArgs == fnArity -> outerTy
                   _ | outerRepr == "crate::UnknownType" || outerRepr == "purust_core::Value" ->
                       Func (Array.replicate fnArity Any) Any
                   _ -> innerTy
           _ -> innerTy
    newBound = Array.foldr (\(Tuple i p) b ->
      let pTy = effectiveParamTy i
      in if p == "_" then b else Map.insert (sanitizeIdent p) pTy b
    ) bound (Array.mapWithIndex Tuple paramsArr)
    mustCloneOutside = closureMustCloneOutside reuseContext alive
    cloneOutsideExpr = closureCloneOutsideExpr reuseContext
    boxedBody = if executeEffect then
        let rawCode = emitExpr renames valueEnums currentMod allZeroArity absReuse Nothing aritiesMap globalClassFields newBound capturedVars false body
        in boxUnbox renames valueEnums globalClassFields currentMod outerRetTy Any ("(" <> rawCode <> ").unwrap_func1()(purust_core::Value::Unit)")
      else case tryEmitAdaptedAbs emitExpr renames valueEnums currentMod allZeroArity absReuse aritiesMap globalClassFields newBound capturedVars outerRetTy body of
        Just adapted -> adapted
        Nothing ->
          let bodyTy = inferTypeExpr currentMod aritiesMap globalClassFields newBound body
              rawCode = emitExpr renames valueEnums currentMod allZeroArity absReuse Nothing aritiesMap globalClassFields newBound capturedVars false body
          in boxUnbox renames valueEnums globalClassFields currentMod outerRetTy bodyTy rawCode
    outerTypeStrs = Array.mapWithIndex (\i _ -> codegenExprTypeWithValueEnums valueEnums currentMod false (fromMaybe Any (Array.index outerArgTys i))) paramsArr
    argsCode = String.joinWith ", " (Array.mapWithIndex (\i tyStr -> "mut _a" <> show i <> ": " <> tyStr) outerTypeStrs)
    processParam (Tuple i p) st =
      if p == "_" || Set.member p st.bound then
        { code: st.code <> "    drop(_a" <> show i <> ");\n", bound: st.bound }
      else
        let boundParams = Set.insert p st.bound
        in if Set.member p rawBodyFvs then
             let innerTy = effectiveParamTy i
                 outerTy = fromMaybe Any (Array.index outerArgTys i)
                 converted = boxUnbox renames valueEnums globalClassFields currentMod innerTy outerTy ("_a" <> show i)
             in { code: "    let mut " <> sanitizeIdent p <> " = " <> converted <> ";\n" <> st.code, bound: boundParams }
           else
             { code: st.code <> "    drop(_a" <> show i <> ");\n", bound: boundParams }
    letBindingsAndDrops = (Array.foldr processParam { code: "", bound: Set.empty } (Array.mapWithIndex Tuple paramsArr)).code
    retTyStr = codegenExprTypeWithValueEnums valueEnums currentMod true outerRetTy
    toCloneOutside = Array.filter (\v -> not (Map.member v aritiesMap) && not (Set.member v allZeroArity)) (Array.fromFoldable (Set.intersection capturedVars mustCloneOutside))
    ufnCloneAdapted v = case Map.lookup (sanitizeIdent v) absReuse.unwrappedUncurriedVars of
      Just ufn -> "    let " <> ufn.varName <> " = " <> ufn.varName <> ".clone();\n"
      Nothing -> ""
    outsideClonesCode = String.joinWith "" (map (\v -> "    let mut " <> sanitizeIdent v <> " = " <> cloneOutsideExpr v <> ";\n" <> ufnCloneAdapted v) toCloneOutside)
    realCapturedVars = Set.filter (\v -> not (Map.member v aritiesMap) && not (Set.member v allZeroArity)) capturedVars
    closureCode = if Set.isEmpty realCapturedVars then
        "purust_core::Func" <> show arity <> "::Static(|" <> argsCode <> "| -> " <> retTyStr <> " {\n" <> letBindingsAndDrops <> "    " <> boxedBody <> "\n} as fn(" <> String.joinWith ", " outerTypeStrs <> ") -> " <> retTyStr <> ")"
      else
        "purust_core::Func" <> show arity <> "::Shared(std::rc::Rc::new(move |" <> argsCode <> "| -> " <> retTyStr <> " {\n" <> letBindingsAndDrops <> "    " <> boxedBody <> "\n}))"
  in if Array.length toCloneOutside > 0 then
       "{\n" <> outsideClonesCode <> "    " <> closureCode <> "\n}"
     else closureCode

tryEmitAdaptedAbs :: EmitExprFn -> Map.Map String String -> ValueEnums -> String -> Set.Set String -> ReuseContext -> Map.Map String ExprType -> Map.Map String (Array (Tuple String ExprType)) -> Map.Map String ExprType -> Set.Set String -> ExprType -> NeutralExpr -> Maybe String
tryEmitAdaptedAbs emitExpr renames valueEnums currentMod allZeroArity reuseContext aritiesMap globalClassFields bound alive expectedTy expr =
  tryEmitAdaptedAbsWithLoop emitExpr renames valueEnums currentMod allZeroArity reuseContext Nothing aritiesMap globalClassFields bound alive expectedTy expr

tryEmitAdaptedAbsWithLoop :: EmitExprFn -> Map.Map String String -> ValueEnums -> String -> Set.Set String -> ReuseContext -> Maybe LoopContext -> Map.Map String ExprType -> Map.Map String (Array (Tuple String ExprType)) -> Map.Map String ExprType -> Set.Set String -> ExprType -> NeutralExpr -> Maybe String
tryEmitAdaptedAbsWithLoop emitExpr renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound alive expectedTy expr =
  if isEffectNode expr then Nothing
  else
    let
      expRepr = codegenExprTypeWithValueEnums valueEnums currentMod false expectedTy
      actTy = inferTypeExpr currentMod aritiesMap globalClassFields bound expr
      actRepr = codegenExprTypeWithValueEnums valueEnums currentMod false actTy
      absParamName (Tuple mbId lvl) = case mbId of
        Just (Ident n) -> sanitizeIdent n
        Nothing -> "lvl_" <> show (unwrap lvl)
    in if expRepr == actRepr then Nothing
       else case stripCodegenWrappers expr of
         NeutralExpr (Let mbId lvl val letBody)
           | Array.null (projectionChain val)
           , letName <- case mbId of
               Just (Ident n) -> sanitizeIdent n
               Nothing -> "lvl_" <> show (unwrap lvl)
           , isNothing (inlineJoinThunk letName val letBody) ->
               let valTy = inferTypeExpr currentMod aritiesMap globalClassFields bound val
                   newBound = Map.insert letName valTy bound
               in map (\adaptedBody ->
                    let bodyVars = freeVariables letBody
                        aliveForVal = Set.union alive bodyVars
                        valCode = emitExpr renames valueEnums currentMod allZeroArity reuseContext (argLoopContext mbLoop) aritiesMap globalClassFields bound aliveForVal false val
                        deadCode = if Set.member letName bodyVars then "" else "    drop(" <> letName <> ");\n"
                    in "{\n    let mut " <> letName <> " = " <> valCode <> ";\n" <> deadCode <> "    " <> adaptedBody <> "\n}"
                  ) (tryEmitAdaptedAbsWithLoop emitExpr renames valueEnums currentMod allZeroArity reuseContext (argLoopContext mbLoop) aritiesMap globalClassFields newBound alive expectedTy letBody)
         stripped ->
           let
             actArgTys = extractAllArgTypes actTy
             actN = Array.length actArgTys
             extracted = case stripped of
               NeutralExpr (Abs params body) ->
                 let Tuple pArr b = case extractCheapAbsParams actN expr of
                       Just pair -> pair
                       Nothing -> Tuple (map absParamName (NonEmptyArray.toArray params)) body
                 in Just { executeEffect: false, paramsArr: pArr, body: b }
               NeutralExpr (UncurriedAbs params body) ->
                 Just { executeEffect: false, paramsArr: map absParamName params, body }
               NeutralExpr (UncurriedEffectAbs params body) ->
                 Just { executeEffect: true, paramsArr: map absParamName params, body }
               _ -> Nothing
           in case extracted of
             Just { executeEffect, paramsArr, body }
               | arity <- Array.length paramsArr
               , arity > 0 && arity <= maxNativeFunctionArity
               , actN == arity ->
                   case unwrapType expectedTy of
                     Func expArgTys expRetTy | Array.length expArgTys == arity ->
                       Just (genAdaptedAbs emitExpr renames executeEffect valueEnums currentMod allZeroArity reuseContext aritiesMap globalClassFields bound alive paramsArr actArgTys expArgTys expRetTy body)
                     _ | expRepr == "crate::UnknownType" || expRepr == "purust_core::Value" ->
                       let anyArgs = Array.replicate arity Any
                       in Just ("purust_core::Value::Func" <> show arity <> "(" <> genAdaptedAbs emitExpr renames executeEffect valueEnums currentMod allZeroArity reuseContext aritiesMap globalClassFields bound alive paramsArr actArgTys anyArgs Any body <> ")")
                     _ -> Nothing
             _ -> case stripped of
               -- Emit a single adapted closure for partial applications of
               -- top-level functions (e.g. `Cons x`, `SLet id`) instead of
               -- allocating a concrete partial closure and then wrapping it
               -- in a second boxing/adapter closure.
               NeutralExpr (App fn args)
                 | Just fullName <- directCallName currentMod fn
                 , Just calleeTy <- Map.lookup fullName aritiesMap
                 , calleeArgs <- extractAllArgTypes calleeTy
                 , calleeRet <- extractFinalRetType calleeTy
                 , passed <- NonEmptyArray.toArray args
                 , passedLen <- Array.length passed
                 , calleeArity <- Array.length calleeArgs
                 , passedLen > 0 && passedLen < calleeArity
                 , remArity <- calleeArity - passedLen
                 , remArity > 0 && remArity <= maxNativeFunctionArity
                 , actN == remArity
                 , isNothing (arrayIntrinsicCall currentMod false fn passed)
                 , not (Array.elem fullName [ "Data_Ord_ordIntImpl", "Data_Ord_ordStringImpl", "Data_Ord_ordNumberImpl" ]) ->
                     let targetSig = case unwrapType expectedTy of
                           Func expArgTys expRetTy | Array.length expArgTys == remArity ->
                             Just { outerArgTys: expArgTys, outerRetTy: expRetTy, wrapValue: false }
                           _ | expRepr == "crate::UnknownType" || expRepr == "purust_core::Value" ->
                             Just { outerArgTys: Array.replicate remArity Any, outerRetTy: Any, wrapValue: true }
                           _ -> Nothing
                     in case targetSig of
                       Nothing -> Nothing
                       Just { outerArgTys, outerRetTy, wrapValue } ->
                         let passedFree = map freeVariables passed
                             evalArgsInfo = Array.mapWithIndex (\i arg ->
                               let subFree = Array.drop (i + 1) passedFree
                                   argAlive = Set.union alive (Array.foldl Set.union Set.empty subFree)
                                   defArgTy = fromMaybe Any (Array.index calleeArgs i)
                                   argCode = case tryEmitAdaptedAbsWithLoop emitExpr renames valueEnums currentMod allZeroArity reuseContext (argLoopContext mbLoop) aritiesMap globalClassFields bound argAlive defArgTy arg of
                                     Just adapted -> adapted
                                     Nothing ->
                                       let raw = emitExpr renames valueEnums currentMod allZeroArity reuseContext (argLoopContext mbLoop) aritiesMap globalClassFields bound argAlive false arg
                                           aTy = inferTypeExpr currentMod aritiesMap globalClassFields bound arg
                                       in boxUnbox renames valueEnums globalClassFields currentMod defArgTy aTy raw
                                   isUnitVal = codegenExprTypeWithValueEnums valueEnums currentMod false defArgTy == "()"
                                     && (case stripCodegenWrappers arg of
                                           NeutralExpr PrimUndefined -> true
                                           NeutralExpr (Var (Qualified (Just (ModuleName "Data.Unit")) (Ident "unit"))) -> true
                                           _ -> false)
                               in { code: argCode, isUnitVal }
                             ) passed
                             allUnit = Array.all _.isUnitVal evalArgsInfo
                             outerTypeStrs = map (\ty -> codegenExprTypeWithValueEnums valueEnums currentMod false ty) outerArgTys
                             outerRetStr = codegenExprTypeWithValueEnums valueEnums currentMod true outerRetTy
                             etaDecls = String.joinWith ", " (Array.mapWithIndex (\i ts -> "mut _a" <> show i <> ": " <> ts) outerTypeStrs)
                             remDefArgs = Array.drop passedLen calleeArgs
                             remPassed = Array.mapWithIndex (\i defTy ->
                               let outerTy = fromMaybe Any (Array.index outerArgTys i)
                               in boxUnbox renames valueEnums globalClassFields currentMod defTy outerTy ("_a" <> show i)
                             ) remDefArgs
                             wrapRes fnExpr = if wrapValue then "purust_core::Value::Func" <> show remArity <> "(" <> fnExpr <> ")" else fnExpr
                         in if allUnit then
                              let callArgs = map (\_ -> "()") evalArgsInfo <> remPassed
                                  callCode = boxUnbox renames valueEnums globalClassFields currentMod outerRetTy calleeRet (fullName <> "(" <> String.joinWith ", " callArgs <> ")")
                              in Just (wrapRes ("purust_core::Func" <> show remArity <> "::Static(|" <> etaDecls <> "| -> " <> outerRetStr <> " { " <> callCode <> " } as fn(" <> String.joinWith ", " outerTypeStrs <> ") -> " <> outerRetStr <> ")"))
                            else
                              let letStmts = Array.mapWithIndex (\i info -> "    let mut eval_arg_" <> show i <> " = " <> info.code <> ";\n") evalArgsInfo
                                  evalNames = Array.mapWithIndex (\i _ -> "eval_arg_" <> show i) evalArgsInfo
                                  clones = map (\nm -> "    let mut " <> nm <> " = " <> nm <> ".clone();\n") evalNames
                                  callArgs = evalNames <> remPassed
                                  callCode = boxUnbox renames valueEnums globalClassFields currentMod outerRetTy calleeRet (fullName <> "(" <> String.joinWith ", " callArgs <> ")")
                                  closure = "purust_core::Func" <> show remArity <> "::Shared(std::rc::Rc::new(move |" <> etaDecls <> "| -> " <> outerRetStr <> " {\n" <> String.joinWith "" clones <> "    " <> callCode <> "\n}))"
                              in Just ("{\n" <> String.joinWith "" letStmts <> "    " <> wrapRes closure <> "\n}")
               _ -> Nothing
