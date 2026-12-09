-- | Core BackendSyntax expression emission dispatcher.
module Purust.CodeGen.Expr
  ( codegenExpr_
  ) where

import Prelude
import Control.Alternative (guard)
import PureScript.Backend.Optimizer.Syntax (BackendSyntax(..), BackendAccessor(..), BackendOperator(..), BackendOperator2(..))
import PureScript.Backend.Optimizer.Syntax as Syn
import PureScript.Backend.Optimizer.Semantics (NeutralExpr(..))
import Purust.CodeGen.Prelude (maxNativeFunctionArity)
import Purust.ShareNullaries (shareNullaries)
import Purust.ReuseFields (scalarFieldUpdate)
import Purust.RecordLayouts (fieldKindBoxExpr, fieldKindExprType, lookupRecordFieldKind)
import Purust.DataLayout (ValueEnums, isValueEnum)
import Purust.Utf16 (rustStringLiteral, rustCharLiteral)
import PureScript.Backend.Optimizer.CoreFn (ExprType(..), Ident(..), Literal(..), ModuleName(..), ProperName(..), Prop(..), Qualified(..))
import PureScript.Backend.Optimizer.CoreFn as CoreFn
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
import Purust.CodeGen.Types (LinearLoopMapKind(..), UnboxedRetKind(..), ReuseContext, LoopContext, ArrayIntrinsic(..))
import Purust.CodeGen.TypeRepr (emitRecordFieldMut, recordStructName, closedRecordStruct, unwrapType, codegenExprTypeWithValueEnums, boxUnbox, extractAllArgTypes, extractFinalRetType, extractAbsParams, getTyPrefix, exprChildren, boundNames, stripCodegenWrappers, isEffectNode, arrayIntrinsicCall, localVarName, freeVariables, fieldBase, recordFieldIdent, sanitizeIdent, boxUnboxedRet)
import Purust.CodeGen.IrCore (alwaysDiverges, viewSliceOf, nullaryValue, annotateScopedResult, extractPeekImplCall, extractPopImplCall, printAST, inferTypeExpr, boxedTyForUnboxed, unboxRet, shadowReuseVars)
import Purust.CodeGen.IrAnalysis (continuesLoop, loopInt32Vars, argLoopContext, bindOwnedFields, ownedFieldsPattern, copyScalarType, disjointTupleMoveVars)
import Purust.CodeGen.IrSimplify (rewriteDeadRecordBaseAccesses, expandLocalFnCaptures)
import Purust.CodeGen.ArrayAnalysis (maySetFastExnWith)
import Purust.CodeGen.LoopAnalysis (borrowedReadVars, consumedConstructorSource, ownedFieldSources, rewriteOwnedFields, convertUnboxedRet, emitUnboxedVarAs)
import Purust.CodeGen.AbsEmit (genAbs, genEffectAbs, tryEmitAdaptedAbs)
import Purust.CodeGen.PrimEmit (emitStringAppendChain)
import Purust.CodeGen.Expr.Helpers (mkExprHelpers)
import Purust.CodeGen.Expr.Apps (emitAppArm, emitUncurriedAppArm, emitUncurriedEffectAppArm)
import Purust.CodeGen.Expr.Ops (emitUpdateArm, emitBranchArm, emitPrimOp1Arm, emitPrimOp2Arm, emitAccessorPropArm, emitAccessorCtorFieldArm)
import Purust.CodeGen.Expr.Let (emitLetArm)
import Purust.CodeGen.Expr.Effects (emitPrimEffectArm, emitEffectBindArm)
import Purust.CodeGen.Expr.LetRec (emitLetRecArm)

codegenExpr_ :: Map.Map String String -> ValueEnums -> String -> Set.Set String -> ReuseContext -> Maybe LoopContext -> Map.Map String ExprType -> Map.Map String (Array (Tuple String ExprType)) -> Map.Map String ExprType -> Set.Set String -> Boolean -> NeutralExpr -> String
codegenExpr_ renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound alive inEffectBlock expr@(NeutralExpr syn) =
  let
    boxCtx = if isNothing reuseContext.targetUnboxedRet && isNothing reuseContext.targetUnboxedEffScalar && Map.isEmpty reuseContext.deadCellCandidates && isNothing reuseContext.targetArrayPush && isNothing reuseContext.altFailJoin then reuseContext else reuseContext { targetUnboxedRet = Nothing, targetUnboxedEffScalar = Nothing, deadCellCandidates = Map.empty, targetArrayPush = Nothing, altFailJoin = Nothing }
    exprCtx = { emitExpr: codegenExpr_, renames, valueEnums, currentMod, allZeroArity, reuseContext, boxCtx, mbLoop, aritiesMap, globalClassFields, bound, alive, inEffectBlock, expr }
    { borrowedRecordScalar, borrowedLocalScalar, borrowedCtorScalar } = mkExprHelpers exprCtx
    isTailUnboxedNode = case syn of
      Syn.TypeApp _ _ -> true
      Typed _ _ -> true
      Branch _ _ -> true
      App _ _ -> true
      UncurriedApp _ _ -> true
      UncurriedEffectApp _ _ ->
        Map.member "Data_Maybe_Just" aritiesMap
          && Map.member "Data_Maybe_Nothing" aritiesMap
          && (isJust (extractPeekImplCall currentMod expr) || isJust (extractPopImplCall currentMod expr))
      EffectPure _ -> true
      EffectDefer _ -> true
      EffectBind _ _ _ _ -> case reuseContext.targetUnboxedRet of
        Just (UnboxedRecord _) -> not (maySetFastExnWith boxCtx currentMod expr)
        _ -> false
      Let _ _ _ _ -> true
      LetRec _ _ _ -> true
      Local _ _ -> true
      CtorSaturated _ _ _ _ _ -> true
      Accessor _ (GetCtorField _ _ _ _ _ _) -> true
      Lit (LitRecord _) -> true
      Fail _ -> true
      _ -> false
    isTailDeadCellNode = case stripCodegenWrappers expr of
      NeutralExpr (Branch _ _) -> true
      NeutralExpr (Let _ _ _ _) -> true
      NeutralExpr (CtorSaturated _ _ _ _ _) -> true
      _ -> false
    isTailArrayPushNode = case stripCodegenWrappers expr of
      NeutralExpr (Branch _ _) -> true
      NeutralExpr (Let _ _ _ _) -> true
      NeutralExpr (Lit (LitArray _)) -> true
      NeutralExpr (Fail _) -> true
      NeutralExpr (App aFn aArgs) -> case arrayIntrinsicCall currentMod inEffectBlock aFn (NonEmptyArray.toArray aArgs) of
        Just (MapArray _) -> true
        Just (FilterArray _) -> true
        Just (MapMaybeArray _) -> true
        Just (ArrayBindArray _) -> true
        _ -> false
      NeutralExpr (UncurriedApp aFn aArgs) -> case arrayIntrinsicCall currentMod inEffectBlock aFn aArgs of
        Just (MapArray _) -> true
        Just (FilterArray _) -> true
        Just (MapMaybeArray _) -> true
        Just (ArrayBindArray _) -> true
        _ -> false
      _ -> false
  in
    if isJust reuseContext.targetUnboxedRet && not isTailUnboxedNode then
      case reuseContext.targetUnboxedRet of
        Just uk ->
          let raw = codegenExpr_ renames valueEnums currentMod allZeroArity boxCtx mbLoop aritiesMap globalClassFields bound alive inEffectBlock expr
              actualTy = inferTypeExpr currentMod aritiesMap globalClassFields bound expr
          in unboxRet renames valueEnums globalClassFields currentMod uk (boxUnbox renames valueEnums globalClassFields currentMod (boxedTyForUnboxed uk) actualTy raw)
        Nothing -> ""
    else if isJust reuseContext.targetArrayPush && not isTailArrayPushNode then
      case reuseContext.targetArrayPush of
        Just pushVec ->
          let raw = codegenExpr_ renames valueEnums currentMod allZeroArity boxCtx mbLoop aritiesMap globalClassFields bound alive inEffectBlock expr
              actualTy = inferTypeExpr currentMod aritiesMap globalClassFields bound expr
              arrVal = boxUnbox renames valueEnums globalClassFields currentMod Any actualTy raw
          in "{ let __ab_sub = " <> arrVal <> "; match purust_core::IntItems::from(&__ab_sub) { purust_core::IntItems::Ints32(__v) => { " <> pushVec <> ".extend(__v.iter().map(|&__x| crate::mk_int(__x as i64))); } purust_core::IntItems::Ints(__v) => { " <> pushVec <> ".extend(__v.iter().map(|&__x| crate::mk_int(__x))); } purust_core::IntItems::Numbers(__v) => { " <> pushVec <> ".extend(__v.iter().map(|&__x| crate::mk_number(__x))); } purust_core::IntItems::Boxed(__v) => { " <> pushVec <> ".extend(__v.iter().cloned()); } purust_core::IntItems::Native(_) => { " <> pushVec <> ".extend(__ab_sub.array_iter()); } } }"
        Nothing -> ""
    else if not (Map.isEmpty reuseContext.deadCellCandidates) && not isTailDeadCellNode then
      codegenExpr_ renames valueEnums currentMod allZeroArity (reuseContext { deadCellCandidates = Map.empty }) mbLoop aritiesMap globalClassFields bound alive inEffectBlock expr
    else if isEffectNode expr && not inEffectBlock then
      let
        freeVars = expandLocalFnCaptures reuseContext.localDirectFns (freeVariables expr)
        toCloneOutside = Array.filter (\v -> not (Map.member v aritiesMap) && not (Set.member v allZeroArity)) (Array.fromFoldable (Set.intersection freeVars alive))
        outsideClonesCode = String.joinWith "" (map (\v -> "let mut " <> sanitizeIdent v <> " = " <> sanitizeIdent v <> ".clone();\n    ") toCloneOutside)
        toCloneInside = Array.filter (\v -> not (Map.member v aritiesMap) && not (Set.member v allZeroArity)) (Array.fromFoldable freeVars)
        insideClonesCode = "// FREEVARS: " <> String.joinWith ", " (Array.fromFoldable freeVars) <> "\n" <> String.joinWith "" (map (\v -> "    let mut " <> sanitizeIdent v <> " = " <> sanitizeIdent v <> ".clone();\n") toCloneInside)
        bodyCode = codegenExpr_ renames valueEnums currentMod allZeroArity (reuseContext { deadCellCandidates = Map.empty, targetArrayPush = Nothing, hoistedCtorFields = Map.empty, adtArraySliceVars = Map.empty, countedLoopBounds = Nothing, provenIntCtorVars = Map.empty, altFailJoin = Nothing }) Nothing aritiesMap globalClassFields bound freeVars true expr
      in
        if Array.length toCloneInside == 0 then
          "{\n    " <> outsideClonesCode <> "purust_core::Value::Func1(purust_core::Func1::Static(|mut _u: crate::UnknownType| -> crate::UnknownType {\n" <>
          "        " <> bodyCode <> "\n" <>
          "    } as fn(crate::UnknownType) -> crate::UnknownType))\n}"
        else if Array.length toCloneOutside > 0 then
          "{\n    " <> outsideClonesCode <> "purust_core::Value::Func1(purust_core::Func1::Shared(std::rc::Rc::new(move |mut _u: crate::UnknownType| -> crate::UnknownType {\n" <>
          insideClonesCode <> "        " <> bodyCode <> "\n" <>
          "    })))\n}"
        else
          "{\n    purust_core::Value::Func1(purust_core::Func1::Shared(std::rc::Rc::new(move |mut _u: crate::UnknownType| -> crate::UnknownType {\n" <>
          insideClonesCode <> "        " <> bodyCode <> "\n" <>
          "    })))\n}"
    else case syn of
  Syn.TypeApp a _ ->
    codegenExpr_ renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound alive inEffectBlock a

  Typed ty innerRaw -> 
    let 
      stripTyped :: NeutralExpr -> NeutralExpr
      stripTyped (NeutralExpr (Typed _ i)) = stripTyped i
      stripTyped (NeutralExpr (Syn.TypeApp i _)) = stripTyped i
      stripTyped other = other
      inner = stripTyped innerRaw
      isTailEffScalarInner = case inner of
        NeutralExpr (EffectPure _) -> true
        NeutralExpr (EffectBind _ _ _ _) -> true
        NeutralExpr (EffectDefer _) -> true
        NeutralExpr (Branch _ _) -> true
        NeutralExpr (Let _ _ _ _) -> true
        NeutralExpr (LetRec _ _ _) -> true
        NeutralExpr (App _ _) -> true
        NeutralExpr (UncurriedApp _ _) -> true
        NeutralExpr (Fail _) -> true
        _ -> false
    in if isJust reuseContext.targetUnboxedRet || (inEffectBlock && isJust reuseContext.targetUnboxedEffScalar && isTailEffScalarInner) || isJust reuseContext.targetArrayPush then
      codegenExpr_ renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound alive inEffectBlock inner
    else let
      -- An erased annotation can still surround a real abstraction. Keep its
      -- inferred function shape instead of extracting zero parameters from Any.
      effectiveTy = inferTypeExpr currentMod aritiesMap globalClassFields bound expr
    in if continuesLoop currentMod mbLoop inner || alwaysDiverges inner then
      codegenExpr_ renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound alive inEffectBlock inner
    else case inner of
      NeutralExpr PrimUndefined | unwrapType ty == Unit -> "()"
      NeutralExpr (Let _ _ _ _) | unwrapType ty /= Any ->
        codegenExpr_ renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound alive inEffectBlock (annotateScopedResult ty inner)
      NeutralExpr (LetRec _ _ _) | unwrapType ty /= Any ->
        codegenExpr_ renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound alive inEffectBlock (annotateScopedResult ty inner)
      NeutralExpr (Abs params body) ->
        let
          argTys = extractAllArgTypes effectiveTy
          n = Array.length argTys
          Tuple paramsArr innerBody = case extractAbsParams n innerRaw of
            Just (Tuple p b) -> Tuple p b
            Nothing -> 
              -- Fallback if we couldn't extract all expected params
              let
                p1 = map (\(Tuple mbId lvl) -> case mbId of
                           Just (Ident name) -> sanitizeIdent name
                           Nothing -> "lvl_" <> show (unwrap lvl)) (NonEmptyArray.toArray params)
                -- Two shapes have fewer binders than the type has arguments:
                -- a curried lambda whose body computes a function (binders own
                -- the leading arguments) and a data lambda whose implicit
                -- leading class dictionaries were dropped (binders own the
                -- trailing value types, the pattern must match the value).
                -- Only the latter shifts: its body patterns on the binder and
                -- is not itself a function.
                stripTy (NeutralExpr (Typed _ e)) = stripTy e
                stripTy (NeutralExpr (Syn.TypeApp e _)) = stripTy e
                stripTy e = e
                bodyIsBranch = case stripTy body of
                  NeutralExpr (Branch _ _) -> true
                  _ -> false
                tentativeBound = Array.foldl (\b (Tuple i name) -> if name == "_" then b else Map.insert name (fromMaybe Any (Array.index argTys i)) b) bound (Array.mapWithIndex Tuple p1)
                tentativeBodyTy = inferTypeExpr currentMod aritiesMap globalClassFields tentativeBound body
                bodyReturnsFunction = case unwrapType tentativeBodyTy of
                  Func _ _ -> true
                  _ -> false
                isClassDictTy candidateTy = case unwrapType candidateTy of
                  CoreFn.ADT _ fqn _ ->
                    let
                      dictMod = String.replaceAll (Pattern ".") (Replacement "_") (String.joinWith "_" (Array.dropEnd 1 fqn))
                      dictName = sanitizeIdent (fromMaybe "" (Array.last fqn))
                    in case Map.lookup (dictMod <> "_" <> dictName) globalClassFields of
                         Just _ -> true
                         _ -> false
                  _ -> false
                leadingDicts = Array.length (Array.takeWhile isClassDictTy argTys)
                implicitParams =
                  if bodyIsBranch && not bodyReturnsFunction && leadingDicts > 0 && not (Array.null p1) && Array.length p1 == Array.length argTys - leadingDicts
                    then Array.replicate leadingDicts "_"
                    else []
              in Tuple (implicitParams <> p1) body
              
          actualTy = 
                let retTy = extractFinalRetType effectiveTy
                    filledArgTys = Array.mapWithIndex (\i _ -> fromMaybe Any (Array.index argTys i)) paramsArr
                    remainingArgTys = Array.drop (Array.length paramsArr) argTys
                    finalRetTy = if Array.length remainingArgTys > 0 then Func remainingArgTys retTy else retTy
                in Func filledArgTys finalRetTy
        in "/* Typed Abs */" <> boxUnbox renames valueEnums globalClassFields currentMod effectiveTy actualTy (genAbs codegenExpr_ renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound alive paramsArr actualTy innerBody)
      NeutralExpr (UncurriedAbs params body) ->
        let
          paramsArr = map (\(Tuple mbId lvl) -> case mbId of
            Just (Ident n) -> sanitizeIdent n
            Nothing -> "lvl_" <> show (unwrap lvl)) params
          actualTy = 
            let argTys = extractAllArgTypes effectiveTy
                retTy = extractFinalRetType effectiveTy
                filledArgTys = Array.mapWithIndex (\i _ -> fromMaybe Any (Array.index argTys i)) paramsArr
                remainingArgTys = Array.drop (Array.length paramsArr) argTys
                finalRetTy = if Array.length remainingArgTys > 0 then Func remainingArgTys retTy else retTy
            in Func filledArgTys finalRetTy
        in "/* Typed UncurriedAbs */" <> boxUnbox renames valueEnums globalClassFields currentMod effectiveTy actualTy (genAbs codegenExpr_ renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound alive paramsArr actualTy body)
      NeutralExpr (UncurriedEffectAbs params body) ->
        let
          paramsArr = map (\(Tuple mbId lvl) -> case mbId of
            Just (Ident n) -> sanitizeIdent n
            Nothing -> "lvl_" <> show (unwrap lvl)) params
          actualTy = 
            let argTys = extractAllArgTypes effectiveTy
                retTy = extractFinalRetType effectiveTy
                filledArgTys = Array.mapWithIndex (\i _ -> fromMaybe Any (Array.index argTys i)) paramsArr
                remainingArgTys = Array.drop (Array.length paramsArr) argTys
                finalRetTy = if Array.length remainingArgTys > 0 then Func remainingArgTys retTy else retTy
            in Func filledArgTys finalRetTy
        in "/* Typed UncurriedEffectAbs */" <> boxUnbox renames valueEnums globalClassFields currentMod effectiveTy actualTy (genEffectAbs codegenExpr_ renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound alive paramsArr actualTy body)
      NeutralExpr (Lit (LitRecord props)) ->
        case unwrapType ty of
          Unit | Array.null props -> "()"
          ADT _ fqnParts _
            | Array.length fqnParts >= 2
            , codegenExprTypeWithValueEnums valueEnums currentMod false ty /= "crate::UnknownType" ->
            let
              className = sanitizeIdent (fromMaybe "Unknown" (Array.last fqnParts))
              modName = String.joinWith "_" (Array.dropEnd 1 fqnParts)
              structName = if modName == currentMod then "crate::" <> className else "Purs_" <> modName <> "::" <> className
              propsArr = Array.fromFoldable props
            in if modName == "Foreign_Object" && className == "Object" then
                 -- `Foreign.Object` is a native map rather than a record shape, so
                 -- a record literal coerced into it (`fromHomogeneous`) is built
                 -- field by field.
                 let entriesCode = Array.mapWithIndex (\i (Prop p val) ->
                       let subsequentProps = Array.drop (i + 1) propsArr
                           aliveForProp = Set.union alive (Array.foldl (\acc (Prop _ sv) -> Set.union acc (freeVariables sv)) Set.empty subsequentProps)
                           valCode = codegenExpr_ renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound aliveForProp false val
                           valTy = inferTypeExpr currentMod aritiesMap globalClassFields bound val
                           boxed = boxUnbox renames valueEnums globalClassFields currentMod Any valTy valCode
                       in "(String::from(" <> show p <> "), " <> boxed <> ")"
                     ) propsArr
                 in "std::rc::Rc::new(purust_core::SharedRecord::from_entries(vec![" <> String.joinWith ", " entriesCode <> "]))"
               else
                 let propsCode = Array.mapWithIndex (\i (Prop p val) ->
                       let subsequentProps = Array.drop (i + 1) propsArr
                           aliveForProp = Set.union alive (Array.foldl (\acc (Prop _ sv) -> Set.union acc (freeVariables sv)) Set.empty subsequentProps)
                           valTy = inferTypeExpr currentMod aritiesMap globalClassFields bound val
                           expectedTy = let findFieldTy k (ADT _ fqn _) =
                                              let modStr = String.joinWith "_" (Array.dropEnd 1 fqn)
                                                  nameStr = fromMaybe "" (Array.last fqn)
                                                  mbDecl = Map.lookup (modStr <> "_" <> nameStr) globalClassFields
                                              in case mbDecl of
                                                   Just classFields -> case Array.find (\(Tuple fn _) -> fn == k) classFields of
                                                     Just (Tuple _ t) -> t
                                                     Nothing -> valTy
                                                   Nothing -> valTy
                                            findFieldTy _ _ = valTy
                                        in findFieldTy p (unwrapType ty)
                           fieldExpr = case tryEmitAdaptedAbs codegenExpr_ renames valueEnums currentMod allZeroArity reuseContext aritiesMap globalClassFields bound aliveForProp expectedTy val of
                             Just adapted -> adapted
                             Nothing ->
                               let valCode = codegenExpr_ renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound aliveForProp false val
                               in boxUnbox renames valueEnums globalClassFields currentMod expectedTy valTy valCode
                       in recordFieldIdent renames p <> ": " <> fieldExpr
                     ) propsArr
                     fields = String.joinWith ", " propsCode
                 in "std::rc::Rc::new(" <> structName <> " { " <> fields <> " })"
          _ ->
            let innerCode = codegenExpr_ renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound alive inEffectBlock inner
                innerTy = inferTypeExpr currentMod aritiesMap globalClassFields bound inner
            in "/* Typed " <> codegenExprTypeWithValueEnums valueEnums currentMod true ty <> " <- " <> codegenExprTypeWithValueEnums valueEnums currentMod true innerTy <> " : " <> printAST inner <> " */" <> boxUnbox renames valueEnums globalClassFields currentMod ty innerTy innerCode
      _ ->
        let innerTy = inferTypeExpr currentMod aritiesMap globalClassFields bound inner
            fixedTy = inferTypeExpr currentMod aritiesMap globalClassFields bound (NeutralExpr (Typed ty inner))
        in case borrowedRecordScalar fixedTy expr of
          Just code -> code
          Nothing -> case borrowedCtorScalar fixedTy inner of
            Just code -> code
            Nothing -> case borrowedLocalScalar fixedTy inner of
              Just code -> code
              Nothing ->
                let innerCode = codegenExpr_ renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound alive inEffectBlock inner
                in "/* Typed " <> codegenExprTypeWithValueEnums valueEnums currentMod true ty <> " <- " <> codegenExprTypeWithValueEnums valueEnums currentMod true innerTy <> " : " <> printAST inner <> " */" <> boxUnbox renames valueEnums globalClassFields currentMod fixedTy innerTy innerCode

  App fn args -> emitAppArm exprCtx fn args
  UncurriedApp fn args -> emitUncurriedAppArm exprCtx fn args
  UncurriedEffectApp fn args -> emitUncurriedEffectAppArm exprCtx fn args
  Update base props -> emitUpdateArm exprCtx base props
  Branch branches def -> emitBranchArm exprCtx branches def
  PrimOp (Op1 op a) -> emitPrimOp1Arm exprCtx op a
  PrimOp (Op2 OpStringAppend a b) ->
    emitStringAppendChain codegenExpr_ renames valueEnums currentMod allZeroArity reuseContext (argLoopContext mbLoop) aritiesMap globalClassFields bound alive a b
  PrimOp (Op2 op a b) -> emitPrimOp2Arm exprCtx op a b
  Accessor base (GetIndex index) -> case viewSliceOf mbLoop base of
    Just view ->
      if view.int32 then "(" <> view.arg <> "[" <> show index <> "] as i64)"
      else if not view.boxed then view.arg <> "[" <> show index <> "]"
      else
        let baseTy = inferTypeExpr currentMod aritiesMap globalClassFields bound base
        in case unwrapType baseTy of
          Array Int -> "match &" <> view.arg <> "[" <> show index <> "] { purust_core::Value::Int(__n) => *__n, __v => __v.unwrap_int_slow() }"
          _ -> view.arg <> "[" <> show index <> "].clone()"
    Nothing ->
      let baseCode = codegenExpr_ renames valueEnums currentMod allZeroArity reuseContext (argLoopContext mbLoop) aritiesMap globalClassFields bound (Set.difference alive (borrowedReadVars base)) false base
          baseTy = inferTypeExpr currentMod aritiesMap globalClassFields bound base
      in case unwrapType baseTy of
        Array Int -> "(" <> boxUnbox renames valueEnums globalClassFields currentMod Any baseTy baseCode <> ").array_get_int(" <> show index <> ")"
        _ -> "(" <> boxUnbox renames valueEnums globalClassFields currentMod Any baseTy baseCode <> ").array_get(" <> show index <> ")"
  Accessor base (GetProp k) -> emitAccessorPropArm exprCtx base k
  Accessor base (GetCtorField (Qualified mbMod _) _ tyName ctorName _ fieldIdx) -> emitAccessorCtorFieldArm exprCtx base mbMod tyName ctorName fieldIdx
  Var (Qualified mbMod (Ident name)) ->
        let
          modPrefix = case mbMod of
            Just (ModuleName mn) -> String.replaceAll (Pattern ".") (Replacement "_") mn <> "_"
            Nothing -> String.replaceAll (Pattern ".") (Replacement "_") currentMod <> "_"
          fullName = modPrefix <> sanitizeIdent name
          
          key = if fullName == "main" then "main" else fullName
          isTopLevel = true
          expectedArgsLength = case Map.lookup key aritiesMap of
            Just ty -> Array.length (extractAllArgTypes ty)
            Nothing -> 0

          varCode = if inEffectBlock && fullName == "Data_Array_ST_new" then
            (if currentMod == "Data_Array_ST" then "crate::" else "Purs_Data_Array_ST::") <> "Data_Array_ST_new_now()"
          else if isTopLevel then
            if expectedArgsLength == 0 then
               fullName <> "()"
            else
               "purust_core::Func" <> show expectedArgsLength <> "::Static(" <> fullName <> ")"
          else
            fullName
            
          isAlive = Set.member fullName alive
        in if isAlive then varCode <> ".clone()" else varCode
  Let mbId lvl val body -> emitLetArm exprCtx mbId lvl val body
  PrimEffect operation -> emitPrimEffectArm exprCtx operation
  EffectBind mbIdent lvl val body -> emitEffectBindArm exprCtx mbIdent lvl val body
  EffectPure val ->
    case reuseContext.targetUnboxedEffScalar, reuseContext.targetUnboxedRet of
      Just sTy, _ ->
        let raw = codegenExpr_ renames valueEnums currentMod allZeroArity boxCtx Nothing aritiesMap globalClassFields bound alive false val
            vTy = inferTypeExpr currentMod aritiesMap globalClassFields bound val
        in boxUnbox renames valueEnums globalClassFields currentMod sTy vTy raw
      Nothing, Just _ ->
        codegenExpr_ renames valueEnums currentMod allZeroArity reuseContext Nothing aritiesMap globalClassFields bound alive false val
      Nothing, Nothing ->
        -- An effect returns a boxed value, even when that value is itself a function.
        boxUnbox renames valueEnums globalClassFields currentMod Any (inferTypeExpr currentMod aritiesMap globalClassFields bound val)
          (codegenExpr_ renames valueEnums currentMod allZeroArity reuseContext Nothing aritiesMap globalClassFields bound alive false val)
  Local mbId lvl -> 
    let name = case mbId of
          Just (Ident nameRaw) -> sanitizeIdent nameRaw
          Nothing -> "lvl_" <> show (unwrap lvl)
        localBase =
          case Map.lookup name reuseContext.scalarizedRecExitVars of
            Just sr ->
              let baseExpr = if Set.member name alive then name <> ".clone()" else name
                  vExprFor f = if Set.member f.varName (loopInt32Vars mbLoop) && unwrapType f.ty == Int then "(" <> f.varName <> " as i64)" else f.varName
                  mkVal f =
                    let vExpr = vExprFor f
                    in case unwrapType f.ty of
                      Number -> "crate::mk_number(" <> vExpr <> ")"
                      Boolean -> "crate::mk_bool(" <> vExpr <> ")"
                      _ -> "crate::mk_int(" <> vExpr <> ")"
                  slowSetters = String.joinWith " " (map (\f ->
                    "__tsr_out.set_" <> fieldBase renames f.prop <> "(" <> mkVal f <> ");"
                  ) sr.fields)
                  updBlock = case sr.structName of
                    Just sn ->
                      let fastSetters = String.joinWith " " (map (\f ->
                            let fScalarTy = case unwrapType f.ty of
                                  Number -> Number
                                  Boolean -> Boolean
                                  _ -> Int
                            in emitRecordFieldMut (lookupRecordFieldKind reuseContext.typedRecordLayouts sn f.prop) "__rm" (recordFieldIdent renames f.prop) fScalarTy (vExprFor f)
                          ) sr.fields)
                      in "if let purust_core::Value::" <> sn <> "(ref mut __rr) = __tsr_out { let __rm = perceus_ptr::PerceusPtr::make_mut(__rr); " <> fastSetters <> " } else { " <> slowSetters <> " }"
                    Nothing -> slowSetters
              in "{ let mut __tsr_out = " <> baseExpr <> "; if " <> sr.dirtyVar <> " { " <> updBlock <> " } __tsr_out }"
            Nothing ->
              if Set.member name (loopInt32Vars mbLoop) then "(" <> name <> " as i64)"
              else if Set.member name reuseContext.borrowedStrVars then name <> ".to_owned()"
              else if Set.member name reuseContext.stackStrVars then
                if Set.member name alive then name <> ".to_owned_string()" else name <> ".into_string()"
              else case Map.lookup name reuseContext.linearLoopMaps of
                Just lm | lm.kind == LinearStringMap -> lm.varName <> ".into_map()"
                _ ->
                  if Set.member name reuseContext.borrowedRcAdtVars then "std::rc::Rc::clone(" <> name <> ")"
                  else if Set.member name reuseContext.borrowedRefValVars then "(*" <> name <> ").clone()"
                  else case Map.lookup name reuseContext.hoParamVars of
                    Just sig -> "purust_core::Func" <> show (Array.length sig.argTys) <> "::Shared(std::rc::Rc::new(" <> (if Set.member name alive then name <> ".clone()" else name) <> "))"
                    Nothing -> if Set.member name alive then name <> ".clone()" else name
    in case Map.lookup name reuseContext.unboxedVars, reuseContext.targetUnboxedRet of
      Just vk, Just tk ->
        let raw = if Set.member name alive then name <> ".clone()" else name
        in convertUnboxedRet reuseContext.typedRecordLayouts renames valueEnums globalClassFields currentMod vk tk raw
      Just vk, Nothing -> boxUnboxedRet reuseContext.typedRecordLayouts renames valueEnums globalClassFields currentMod vk (if Set.member name alive then name <> ".clone()" else name)
      Nothing, Just tk ->
        let localTy = inferTypeExpr currentMod aritiesMap globalClassFields bound expr
        in unboxRet renames valueEnums globalClassFields currentMod tk (boxUnbox renames valueEnums globalClassFields currentMod (boxedTyForUnboxed tk) localTy localBase)
      Nothing, Nothing -> localBase
  Lit lit -> case lit of
    LitInt i ->
      if i > top || i < bottom then "(" <> show i <> "_i64 as i32 as i64)" else show i
    LitNumber n
      -- Rust has no `Infinity`/`NaN` literals, and PureScript's Show instance
      -- loses the sign of negative zero.
      | n /= n -> "f64::NAN"
      | n == 1.0 / 0.0 -> "f64::INFINITY"
      | n == -(1.0 / 0.0) -> "f64::NEG_INFINITY"
      | n == 0.0 && 1.0 / n < 0.0 -> "-0.0"
      | otherwise -> show n
    LitString s -> rustStringLiteral s
    LitChar c -> rustCharLiteral c
    LitBoolean b -> if b then "true" else "false"
    LitArray arr ->
      case reuseContext.targetArrayPush of
        Just pushVec ->
          if Array.null arr then "{}"
          else
            let pushes = Array.mapWithIndex (\i a ->
                  let subsequent = Array.drop (i + 1) arr
                      aliveForA = Set.union alive (Array.foldl Set.union Set.empty (map freeVariables subsequent))
                      aCode = codegenExpr_ renames valueEnums currentMod allZeroArity boxCtx Nothing aritiesMap globalClassFields bound aliveForA false a
                      aTy = inferTypeExpr currentMod aritiesMap globalClassFields bound a
                  in pushVec <> ".push(" <> boxUnbox renames valueEnums globalClassFields currentMod Any aTy aCode <> ");"
                ) arr
            in "{ " <> String.joinWith " " pushes <> " }"
        Nothing ->
          let allInt = not (Array.null arr) && Array.all (\a -> unwrapType (inferTypeExpr currentMod aritiesMap globalClassFields bound a) == Int) arr
              allNum = not allInt && not (Array.null arr) && Array.all (\a -> unwrapType (inferTypeExpr currentMod aritiesMap globalClassFields bound a) == Number) arr
          in if allInt then
            let arrCode = Array.mapWithIndex (\i a ->
                  let subsequent = Array.drop (i + 1) arr
                      aliveForA = Set.union alive (Array.foldl Set.union Set.empty (map freeVariables subsequent))
                      aCode = codegenExpr_ renames valueEnums currentMod allZeroArity reuseContext Nothing aritiesMap globalClassFields bound aliveForA false a
                      aTy = inferTypeExpr currentMod aritiesMap globalClassFields bound a
                  in boxUnbox renames valueEnums globalClassFields currentMod Int aTy aCode
                ) arr
            in "crate::mk_int32_array(vec![" <> String.joinWith ", " (map (\c -> "(" <> c <> ") as i32") arrCode) <> "])"
          else if allNum then
            let arrCode = Array.mapWithIndex (\i a ->
                  let subsequent = Array.drop (i + 1) arr
                      aliveForA = Set.union alive (Array.foldl Set.union Set.empty (map freeVariables subsequent))
                      aCode = codegenExpr_ renames valueEnums currentMod allZeroArity reuseContext Nothing aritiesMap globalClassFields bound aliveForA false a
                      aTy = inferTypeExpr currentMod aritiesMap globalClassFields bound a
                  in boxUnbox renames valueEnums globalClassFields currentMod Number aTy aCode
                ) arr
            in "crate::mk_number_array(vec![" <> String.joinWith ", " arrCode <> "])"
          else
            let arrCode = Array.mapWithIndex (\i a ->
                  let subsequent = Array.drop (i + 1) arr
                      aliveForA = Set.union alive (Array.foldl Set.union Set.empty (map freeVariables subsequent))
                      aCode = codegenExpr_ renames valueEnums currentMod allZeroArity reuseContext Nothing aritiesMap globalClassFields bound aliveForA false a
                      aTy = inferTypeExpr currentMod aritiesMap globalClassFields bound a
                  in boxUnbox renames valueEnums globalClassFields currentMod Any aTy aCode
                ) arr
            in "crate::mk_array(vec![" <> String.joinWith ", " arrCode <> "])"
    LitRecord props ->
      case reuseContext.targetUnboxedRet of
        Just (UnboxedRecord fs) | Array.length fs == Array.length props ->
          let propMap = Map.fromFoldable (map (\(Prop k v) -> Tuple k v) props)
              fieldExprsMb = traverse (\(Tuple k fTy) -> map (Tuple fTy) (Map.lookup k propMap)) fs
          in case fieldExprsMb of
            Just fieldExprs ->
              let vals = Array.mapWithIndex (\i (Tuple fTy v) ->
                    let subsequent = Array.drop (i + 1) fieldExprs
                        aliveForV = Set.union alive (Array.foldl Set.union Set.empty (map (\(Tuple _ sv) -> freeVariables sv) subsequent))
                        vCode = codegenExpr_ renames valueEnums currentMod allZeroArity boxCtx Nothing aritiesMap globalClassFields bound aliveForV false v
                        vTy = inferTypeExpr currentMod aritiesMap globalClassFields bound v
                    in boxUnbox renames valueEnums globalClassFields currentMod fTy vTy vCode
                  ) fieldExprs
              in "(" <> String.joinWith ", " vals <> (if Array.length vals == 1 then ",)" else ")")
            Nothing -> "unreachable!()"
        _ ->
          let arrProps = props
              structName = recordStructName renames (map (\(Prop k _) -> k) arrProps)
              propVars = Array.foldl (\acc (Prop _ v) -> Set.union acc (freeVariables v)) Set.empty arrProps
              allBoundInProps = Array.foldl (\acc (Prop _ v) -> Set.union acc (boundNames v)) Set.empty arrProps
              collectPropBases e@(NeutralExpr syn') = case syn' of
                Accessor b (GetProp _) -> case localVarName b of
                  Just nm -> [ nm ]
                  Nothing -> collectPropBases b
                _ -> Array.concatMap collectPropBases (exprChildren e)
              candidateBases = Array.nub (Array.concatMap (\(Prop _ v) -> collectPropBases v) arrProps)
              isScalarFieldTy t = case unwrapType t of
                Int -> true
                Number -> true
                Boolean -> true
                Char -> true
                Unit -> true
                _ -> false
              tryDeadRecSource srcNm = do
                guard (structName /= "Record_a" && not (Array.null arrProps))
                guard (not (Set.member srcNm alive))
                guard (not (Set.member srcNm reuseContext.borrowedRefValVars))
                guard (not (Set.member srcNm reuseContext.borrowedStrVars))
                guard (not (Set.member srcNm reuseContext.borrowedAdtVars))
                guard (not (Set.member srcNm reuseContext.borrowedRcAdtVars))
                guard (not (Map.member srcNm reuseContext.unboxedVars))
                guard (not (Map.member srcNm reuseContext.scalarizedRecExitVars))
                srcTy <- Map.lookup srcNm bound
                guard (codegenExprTypeWithValueEnums valueEnums currentMod false srcTy == "crate::UnknownType")
                let collectReadKeys e@(NeutralExpr syn') = case syn' of
                      Accessor b (GetProp k) | localVarName b == Just srcNm -> Set.singleton k
                      _ -> Array.foldl (\acc ch -> Set.union acc (collectReadKeys ch)) Set.empty (exprChildren e)
                    readKeys = Array.foldl (\acc (Prop _ v) -> Set.union acc (collectReadKeys v)) Set.empty arrProps
                    detachCandidates = case unwrapType srcTy of
                      Record (Row rowFields Nothing) ->
                        Set.filter (\k -> case Array.find (\(Tuple fk _) -> fk == k) rowFields of
                          Just (Tuple _ ft) | isScalarFieldTy ft -> false
                          _ -> true) readKeys
                      _ -> readKeys
                rwProps <- traverse (\(Prop k v) -> map (\r -> { k, expr: r.expr, detached: r.detached }) (rewriteDeadRecordBaseAccesses renames srcNm detachCandidates v)) arrProps
                let detachedKeys = Array.foldl (\acc r -> Set.union acc r.detached) Set.empty rwProps
                    detachedList = Array.fromFoldable detachedKeys
                    detachedVarNames = map (\k -> "__purust_upd_" <> fieldBase renames k) detachedList
                    mbSrcClosed = closedRecordStruct renames reuseContext.knownRecordShapes srcTy
                    sameStruct = case mbSrcClosed of
                      Just rec -> rec.structName == structName
                        && Array.length arrProps == Set.size rec.fieldSet
                        && Array.all (\(Prop k _) -> Set.member k rec.fieldSet) arrProps
                      Nothing -> false
                    hygienic = (not (Array.null detachedList) || sameStruct)
                      && not (Set.member "_base" propVars)
                      && not (Set.member "_base" alive)
                      && not (Set.member "_base" allBoundInProps)
                      && Array.all (\vn -> not (Set.member vn propVars) && not (Set.member vn alive) && not (Set.member vn allBoundInProps)) detachedVarNames
                guard hygienic
                pure { srcNm, srcTy, mbSrcClosed, sameStruct, detachedList, detachedVarNames, rwProps }
              deadRecPlan =
                let plans = Array.mapMaybe tryDeadRecSource candidateBases
                in case Array.find _.sameStruct plans of
                  Just p -> Just p
                  Nothing -> Array.head plans
              propCodeWith ctx curBound listProps setter i (Prop k v) =
                let subsequent = Array.drop (i + 1) listProps
                    aliveForV = Set.union alive (Array.foldl Set.union Set.empty (map (\(Prop _ sv) -> freeVariables sv) subsequent))
                    vCode = codegenExpr_ renames valueEnums currentMod allZeroArity ctx Nothing aritiesMap globalClassFields curBound aliveForV false v
                    vTy = inferTypeExpr currentMod aritiesMap globalClassFields curBound v
                in if setter then
                    let vFinal = boxUnbox renames valueEnums globalClassFields currentMod Any vTy vCode
                    in "(" <> show k <> ", " <> vFinal <> ")"
                  else case lookupRecordFieldKind reuseContext.typedRecordLayouts structName k of
                    Just fk ->
                      let vFinal = boxUnbox renames valueEnums globalClassFields currentMod (fieldKindExprType fk) vTy vCode
                      in recordFieldIdent renames k <> ": " <> vFinal
                    Nothing ->
                      let vFinal = boxUnbox renames valueEnums globalClassFields currentMod Any vTy vCode
                      in recordFieldIdent renames k <> ": Some(" <> vFinal <> ")"
          in case deadRecPlan of
            Just dp ->
              let stagedBound = Array.foldl (\b vn -> Map.insert vn Any b) (Map.insert "_base" dp.srcTy bound) dp.detachedVarNames
                  stagedReuse = shadowReuseVars (Array.cons "_base" dp.detachedVarNames) reuseContext
                  rwArr = map (\r -> Prop r.k r.expr) dp.rwProps
                  baseCode = "    let mut _base = " <> dp.srcNm <> ";\n"
                  detachCode = if Array.null dp.detachedList then "" else
                    case dp.mbSrcClosed of
                      Just rec | Array.all (\k -> Set.member k rec.fieldSet) dp.detachedList ->
                        let lhs = case dp.detachedList of
                              [ k ] -> "let mut __purust_upd_" <> fieldBase renames k
                              ks -> "let (" <> String.joinWith ", " (map (\k -> "mut __purust_upd_" <> fieldBase renames k) ks) <> ")"
                            fastExprs = map (\k -> case lookupRecordFieldKind reuseContext.typedRecordLayouts rec.structName k of
                              Just fk -> fieldKindBoxExpr fk ("__rm." <> recordFieldIdent renames k)
                              Nothing -> "std::mem::replace(&mut __rm." <> recordFieldIdent renames k <> ", std::option::Option::Some(purust_core::Value::Unit)).unwrap()") dp.detachedList
                            fastBody = case fastExprs of
                              [ e0 ] -> e0
                              es -> "(" <> String.joinWith ", " es <> ")"
                            slowBinds = Array.mapWithIndex (\i k ->
                              let fk = fieldBase renames k
                              in "let __d" <> show i <> " = _base.get_" <> fk <> "(); _base.set_" <> fk <> "(purust_core::Value::Unit);") dp.detachedList
                            slowRet = case dp.detachedList of
                              [ _ ] -> "__d0"
                              ks -> "(" <> String.joinWith ", " (Array.mapWithIndex (\i _ -> "__d" <> show i) ks) <> ")"
                        in "    " <> lhs <> " = if let purust_core::Value::" <> rec.structName <> "(ref mut __rr) = _base { let __rm = perceus_ptr::PerceusPtr::make_mut(__rr); " <> fastBody <> " } else { " <> String.joinWith " " slowBinds <> " " <> slowRet <> " };\n"
                      _ ->
                        let stmts = Array.concatMap (\k ->
                              let fk = fieldBase renames k
                                  vn = "__purust_upd_" <> fk
                              in [ "let mut " <> vn <> " = _base.get_" <> fk <> "();", "_base.set_" <> fk <> "(purust_core::Value::Unit);" ]) dp.detachedList
                        in "    " <> String.joinWith "\n    " stmts <> "\n"
                  valStmts = Array.mapWithIndex (\i (Prop k v) ->
                    let subsequent = Array.drop (i + 1) rwArr
                        aliveForV = Set.union (if dp.sameStruct then Set.insert "_base" alive else alive) (Array.foldl Set.union Set.empty (map (\(Prop _ sv) -> freeVariables sv) subsequent))
                        vCode = codegenExpr_ renames valueEnums currentMod allZeroArity stagedReuse Nothing aritiesMap globalClassFields stagedBound aliveForV false v
                        vTy = inferTypeExpr currentMod aritiesMap globalClassFields stagedBound v
                        targetTy = case lookupRecordFieldKind reuseContext.typedRecordLayouts structName k of
                          Just fk -> fieldKindExprType fk
                          Nothing -> Any
                        vFinal = boxUnbox renames valueEnums globalClassFields currentMod targetTy vTy vCode
                    in "    let _lit_v_" <> show i <> " = " <> vFinal <> ";\n") rwArr
                  fieldInits = String.joinWith ", " (Array.mapWithIndex (\i (Prop k _) -> case lookupRecordFieldKind reuseContext.typedRecordLayouts structName k of
                    Just _ -> recordFieldIdent renames k <> ": _lit_v_" <> show i
                    Nothing -> recordFieldIdent renames k <> ": Some(_lit_v_" <> show i <> ")") rwArr)
                  buildNew = "purust_core::Value::" <> structName <> "(perceus_ptr::PerceusPtr::new(" <> structName <> " { " <> fieldInits <> ", ..Default::default() }))"
                  finishCode = if dp.sameStruct then
                    let fastAssigns = Array.mapWithIndex (\i (Prop k _) -> case lookupRecordFieldKind reuseContext.typedRecordLayouts structName k of
                          Just _ -> "__rm." <> recordFieldIdent renames k <> " = _lit_v_" <> show i <> ";"
                          Nothing -> "__rm." <> recordFieldIdent renames k <> " = std::option::Option::Some(_lit_v_" <> show i <> ");") rwArr
                    in "    if let purust_core::Value::" <> structName <> "(ref mut __rr) = _base {\n        let __rm = perceus_ptr::PerceusPtr::make_mut(__rr);\n        " <> String.joinWith "\n        " fastAssigns <> "\n        _base\n    } else {\n        " <> buildNew <> "\n    }\n"
                  else
                    "    drop(_base);\n    " <> buildNew <> "\n"
              in "{\n" <> baseCode <> detachCode <> String.joinWith "" valStmts <> finishCode <> "}"
            Nothing ->
              let fields = String.joinWith ", " (Array.mapWithIndex (propCodeWith boxCtx bound arrProps false) arrProps)
              in if structName == "Record_a" then
                   "purust_core::Value::Record_a(perceus_ptr::PerceusPtr::new(crate::Record_a::from_fields(vec![" <>
                   String.joinWith ", " (Array.mapWithIndex (propCodeWith boxCtx bound arrProps true) arrProps) <>
                   "])))"
                 else
                   "purust_core::Value::" <> structName <> "(perceus_ptr::PerceusPtr::new(" <> structName <> " { " <> fields <> (if Array.length props > 0 then ", " else "") <> "..Default::default() }))"
  Abs params body -> 
    let
      paramsArr = map (\(Tuple mbId lvl) -> case mbId of
        Just (Ident n) -> sanitizeIdent n
        Nothing -> "lvl_" <> show (unwrap lvl)) (NonEmptyArray.toArray params)
    in genAbs codegenExpr_ renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound alive paramsArr (Func (map (\_ -> Any) paramsArr) Any) body
  UncurriedAbs params body ->
    let
      paramsArr = map (\(Tuple mbId lvl) -> case mbId of
        Just (Ident n) -> sanitizeIdent n
        Nothing -> "lvl_" <> show (unwrap lvl)) params
    in genAbs codegenExpr_ renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound alive paramsArr (Func (map (\_ -> Any) paramsArr) Any) body
  UncurriedEffectAbs params body ->
    let
      paramsArr = map (\(Tuple mbId lvl) -> case mbId of
        Just (Ident n) -> sanitizeIdent n
        Nothing -> "lvl_" <> show (unwrap lvl)) params
    in genEffectAbs codegenExpr_ renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound alive paramsArr (Func (map (\_ -> Any) paramsArr) Any) body
  PrimUndefined -> "purust_core::Value::Record_a(perceus_ptr::PerceusPtr::new(crate::Record_a { ..Default::default() }))"
  CtorSaturated (Qualified mbMod _) _ (ProperName tyNameStr) (Ident ctorName) fields ->
    let
      ctorModStr = case mbMod of
        Just (ModuleName mn) -> String.replaceAll (Pattern ".") (Replacement "_") mn
        Nothing -> currentMod
      altFailJoinCode = case reuseContext.altFailJoin of
        Just aj ->
          let expectedMod = if aj.okCtor == "Right" then "Data_Either" else "Data_Maybe"
              cClean = sanitizeIdent ctorName
          in if ctorModStr == expectedMod && cClean == aj.failCtor then
               Just ("break " <> aj.label <> ";")
             else if ctorModStr == expectedMod && cClean == aj.okCtor then
               let normalOk = codegenExpr_ renames valueEnums currentMod allZeroArity (reuseContext { altFailJoin = Nothing }) mbLoop aritiesMap globalClassFields bound alive inEffectBlock expr
                   finalOk = case aj.okRetTy of
                     Just rTy -> boxUnbox renames valueEnums globalClassFields currentMod rTy (inferTypeExpr currentMod aritiesMap globalClassFields bound expr) normalOk
                     Nothing -> normalOk
               in Just ("return " <> finalOk <> ";")
             else Nothing
        Nothing -> Nothing
      emitFieldTy expectedFTy fAlive fExpr =
        case emitUnboxedVarAs renames valueEnums currentMod globalClassFields reuseContext.unboxedVars fAlive expectedFTy fExpr of
          Just uCode -> uCode
          Nothing ->
            let raw = codegenExpr_ renames valueEnums currentMod allZeroArity boxCtx (argLoopContext mbLoop) aritiesMap globalClassFields bound fAlive false fExpr
                fTy = inferTypeExpr currentMod aritiesMap globalClassFields bound fExpr
            in boxUnbox renames valueEnums globalClassFields currentMod expectedFTy fTy raw
      unboxedCtorCode = case reuseContext.targetUnboxedRet of
        Just (UnboxedTuple t0 t1)
          | ctorModStr == "Data_Tuple" && sanitizeIdent ctorName == "Tuple"
          , [ Tuple _ f0, Tuple _ f1 ] <- fields ->
              let disjointTup = disjointTupleMoveVars valueEnums currentMod reuseContext.unboxedVars alive f0 [ f1 ]
                  f0Alive = Set.difference (Set.union alive (freeVariables f1)) disjointTup
                  f0Code = emitFieldTy t0 f0Alive f0
                  f1Code = emitFieldTy t1 alive f1
              in Just ("(" <> f0Code <> ", " <> f1Code <> ")")
        Just (UnboxedEither lTy _)
          | ctorModStr == "Data_Either" && sanitizeIdent ctorName == "Left"
          , [ Tuple _ f0 ] <- fields ->
              Just ("std::result::Result::Err(" <> emitFieldTy lTy alive f0 <> ")")
        Just (UnboxedEitherTuple lTy _ _)
          | ctorModStr == "Data_Either" && sanitizeIdent ctorName == "Left"
          , [ Tuple _ f0 ] <- fields ->
              Just ("std::result::Result::Err(" <> emitFieldTy lTy alive f0 <> ")")
        Just (UnboxedEither _ rTy)
          | ctorModStr == "Data_Either" && sanitizeIdent ctorName == "Right"
          , [ Tuple _ f0 ] <- fields ->
              Just ("std::result::Result::Ok(" <> emitFieldTy rTy alive f0 <> ")")
        Just (UnboxedEitherTuple _ t0 t1)
          | ctorModStr == "Data_Either" && sanitizeIdent ctorName == "Right"
          , [ Tuple _ f0 ] <- fields ->
              Just ("std::result::Result::Ok(" <> codegenExpr_ renames valueEnums currentMod allZeroArity (boxCtx { targetUnboxedRet = Just (UnboxedTuple t0 t1) }) (argLoopContext mbLoop) aritiesMap globalClassFields bound alive false f0 <> ")")
        Just (UnboxedMaybe t)
          | ctorModStr == "Data_Maybe" && sanitizeIdent ctorName == "Just"
          , [ Tuple _ f0 ] <- fields ->
              Just ("std::option::Option::Some(" <> emitFieldTy t alive f0 <> ")")
        Just (UnboxedMaybe _)
          | ctorModStr == "Data_Maybe" && sanitizeIdent ctorName == "Nothing"
          , Array.null fields ->
              Just "std::option::Option::None"
        Just uk ->
          let boxed = codegenExpr_ renames valueEnums currentMod allZeroArity boxCtx mbLoop aritiesMap globalClassFields bound alive inEffectBlock expr
              actualTy = inferTypeExpr currentMod aritiesMap globalClassFields bound expr
          in Just (unboxRet renames valueEnums globalClassFields currentMod uk (boxUnbox renames valueEnums globalClassFields currentMod (boxedTyForUnboxed uk) actualTy boxed))
        Nothing -> Nothing
    in case altFailJoinCode, unboxedCtorCode of
      Just ajCode, _ -> ajCode
      Nothing, Just uCode -> uCode
      Nothing, Nothing ->
        case shareNullaries (nullaryValue valueEnums currentMod aritiesMap globalClassFields bound)
          (Set.union alive (Set.union (freeVariables expr) (Set.fromFoldable (Map.keys bound)))) expr of
          Just shared -> codegenExpr_ renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound alive inEffectBlock shared
          Nothing ->
            let
              modPrefix = getTyPrefix currentMod (Qualified mbMod (Ident tyNameStr))
              structKey = modPrefix <> sanitizeIdent tyNameStr
            in case Map.lookup structKey globalClassFields of
              Just classFields ->
                let
                  structName = case mbMod of
                    Just (ModuleName mn) ->
                       let mnStr = String.replaceAll (Pattern ".") (Replacement "_") mn
                       in if mnStr == currentMod then "crate::" <> sanitizeIdent tyNameStr else "Purs_" <> mnStr <> "::" <> sanitizeIdent tyNameStr
                    Nothing -> "crate::" <> sanitizeIdent tyNameStr
                  structFieldsCode = String.joinWith ", " (Array.mapWithIndex (\i (Tuple _ val) ->
                    let (Tuple fieldName expectedTy) = fromMaybe (Tuple ("field" <> show i) Any) (Array.index classFields i)
                        subsequent = Array.drop (i + 1) fields
                        aliveForV = Set.union alive (Array.foldl Set.union Set.empty (map (\(Tuple _ sv) -> freeVariables sv) subsequent))
                        resCode = case tryEmitAdaptedAbs codegenExpr_ renames valueEnums currentMod allZeroArity boxCtx aritiesMap globalClassFields bound aliveForV expectedTy val of
                          Just adapted -> adapted
                          Nothing ->
                            let valCode = codegenExpr_ renames valueEnums currentMod allZeroArity boxCtx (argLoopContext mbLoop) aritiesMap globalClassFields bound aliveForV false val
                                valTy = inferTypeExpr currentMod aritiesMap globalClassFields bound val
                            in boxUnbox renames valueEnums globalClassFields currentMod expectedTy valTy valCode
                    in recordFieldIdent renames fieldName <> ": " <> resCode
                  ) fields)
                in "std::rc::Rc::new(" <> structName <> " { " <> structFieldsCode <> " })"
              Nothing ->
                let
                   enumPrefix = case mbMod of
                     Just (ModuleName mn) ->
                        let mnStr = String.replaceAll (Pattern ".") (Replacement "_") mn
                        in if mnStr == currentMod then "crate::" else "Purs_" <> mnStr <> "::"
                     Nothing -> "crate::"
                   enumName = sanitizeIdent tyNameStr
                   ctorClean = sanitizeIdent ctorName
                   operandType operand = codegenExprTypeWithValueEnums valueEnums currentMod false
                     (inferTypeExpr currentMod aritiesMap globalClassFields bound operand)
                   ctorRcType = "std::rc::Rc<" <> enumPrefix <> enumName <> ">"
                   deadCellFallback = case Map.lookup ctorRcType reuseContext.deadCellCandidates of
                     Just cand
                       | not (Set.member cand alive)
                       , not (Set.member cand (freeVariables expr))
                       , not (Set.member cand reuseContext.borrowedAdtVars)
                       , not (Set.member cand reuseContext.borrowedRcAdtVars)
                       , not (Map.member cand reuseContext.unboxedVars)
                       , not (Map.member cand reuseContext.stackListParams) -> Just cand
                     _ -> Nothing
                   source = case consumedConstructorSource operandType
                     ctorRcType ctorName (Set.unions [ alive, reuseContext.borrowedAdtVars, reuseContext.borrowedRcAdtVars, Map.keys reuseContext.unboxedVars ])
                     (map (\(Tuple _ val) -> val) fields) of
                     Just s -> Just s
                     Nothing -> deadCellFallback
                   values = map (\(Tuple _ val) -> val) fields
                   candidates = ownedFieldSources valueEnums currentMod aritiesMap globalClassFields bound (Set.unions [ alive, reuseContext.borrowedAdtVars, reuseContext.borrowedRcAdtVars, Map.keys reuseContext.stackListParams, Map.keys reuseContext.unboxedVars ]) values
                   transfer = do
                     name <- source
                     owned <- Array.find (\candidate -> candidate.source == name && candidate.constructor == enumPrefix <> enumName <> "::" <> ctorClean) candidates
                     rewritten <- traverse (rewriteOwnedFields valueEnums currentMod aritiesMap globalClassFields bound owned) values
                     pure { owned, rewritten }
                   -- Evaluate every field before touching the old node. Keep the source
                   -- alive even if a field stores it: get_mut then detects that alias.
                   aliveForFields = case source of
                     Just name -> Set.insert name alive
                     Nothing -> alive

                   renderFields fieldBound fieldAlive fieldValues = if Array.null fieldValues then "" else
                       "(" <> String.joinWith ", " (Array.mapWithIndex (\i val ->
                         let subsequent = Array.drop (i + 1) fieldValues
                             disjointTup = disjointTupleMoveVars valueEnums currentMod reuseContext.unboxedVars fieldAlive val subsequent
                             aliveForV = Set.difference (Set.union fieldAlive (Array.foldl Set.union Set.empty (map freeVariables subsequent))) disjointTup
                             ctorFqn = (case mbMod of
                               Just (ModuleName mn) -> String.replaceAll (Pattern ".") (Replacement "_") mn <> "_"
                               Nothing -> String.replaceAll (Pattern ".") (Replacement "_") currentMod <> "_") <> sanitizeIdent ctorName
                             expectedFieldTy = case Map.lookup ctorFqn aritiesMap of
                               Just ctorTy -> fromMaybe Any (Array.index (extractAllArgTypes ctorTy) i)
                               Nothing -> Any
                         in case tryEmitAdaptedAbs codegenExpr_ renames valueEnums currentMod allZeroArity boxCtx aritiesMap globalClassFields fieldBound aliveForV expectedFieldTy val of
                              Just adapted -> adapted
                              Nothing -> case emitUnboxedVarAs renames valueEnums currentMod globalClassFields reuseContext.unboxedVars aliveForV expectedFieldTy val of
                                Just uVal -> uVal
                                Nothing ->
                                  let valCode = codegenExpr_ renames valueEnums currentMod allZeroArity boxCtx (argLoopContext mbLoop) aritiesMap globalClassFields fieldBound aliveForV false val
                                      valTy = inferTypeExpr currentMod aritiesMap globalClassFields fieldBound val
                                  in boxUnbox renames valueEnums globalClassFields currentMod expectedFieldTy valTy valCode
                       ) fieldValues) <> ")"
                   ctorModule = case mbMod of
                     Just (ModuleName mn) -> mn
                     Nothing -> currentMod
                   constructed = enumPrefix <> enumName <> "::" <> ctorClean <> renderFields bound aliveForFields values
                   identitySource =
                     if Array.null values then Nothing
                     else
                       let expectedRepr = "std::rc::Rc<" <> enumPrefix <> enumName <> ">"
                           ctorTarget i val = case stripCodegenWrappers val of
                             NeutralExpr (Accessor base (GetCtorField _ _ (ProperName fTy) (Ident fCn) _ fIdx))
                               | fTy == tyNameStr && fCn == ctorName && fIdx == i ->
                                   localVarName base >>= \nm ->
                                     let r = operandType base
                                     in if not (Set.member nm reuseContext.borrowedAdtVars) && not (Map.member nm reuseContext.unboxedVars) && (r == expectedRepr || r == "crate::UnknownType" || r == "purust_core::Value")
                                        then Just { nm, isAny: r /= expectedRepr }
                                        else Nothing
                             _ -> Nothing
                           matched = Array.mapWithIndex ctorTarget values
                       in case Array.head matched of
                         Just (Just first) | Array.all (\m -> map _.nm m == Just first.nm) matched -> Just first
                         _ -> Nothing
                   fallback = case source of
                     Nothing -> "std::rc::Rc::new(" <> constructed <> ")"
                     Just name ->
                       "{ let _rebuilt = " <> constructed <> "; let mut _reused = " <> name <> "; " <>
                       "if let std::option::Option::Some(_slot) = std::rc::Rc::get_mut(&mut _reused) { " <>
                       "*_slot = _rebuilt; _reused } else { std::rc::Rc::new(_rebuilt) } }"
                in if isValueEnum valueEnums ctorModule tyNameStr then constructed
                   else case identitySource of
                     Just { nm, isAny: false } ->
                       if Set.member nm reuseContext.borrowedRcAdtVars then "std::rc::Rc::clone(" <> nm <> ")"
                       else if Set.member nm alive then nm <> ".clone()" else nm
                     Just { nm, isAny: true } -> "(" <> nm <> ").unwrap_class_shared::<" <> enumPrefix <> enumName <> ">()"
                     Nothing ->
                       let provenIntHit = case map stripCodegenWrappers values of
                             [ NeutralExpr (Lit (LitInt k)) ] -> Map.lookup (Tuple (ctorModStr <> "_" <> ctorClean) k) reuseContext.provenIntCtorVars
                             _ -> Nothing
                       in case provenIntHit, transfer of
                       Just hit, _ ->
                         if hit.isBorrowedRc then "std::rc::Rc::clone(" <> hit.varName <> ")"
                         else if Set.member hit.varName alive then hit.varName <> ".clone()" else hit.varName
                       Nothing, Nothing -> fallback
                       Nothing, Just { owned, rewritten } ->
                         let fieldBound = bindOwnedFields owned bound
                             representation value = codegenExprTypeWithValueEnums valueEnums currentMod false
                               (inferTypeExpr currentMod aritiesMap globalClassFields fieldBound value)
                             update = do
                               index <- scalarFieldUpdate valueEnums
                                 (codegenExprTypeWithValueEnums valueEnums currentMod false) representation owned rewritten
                               value <- Array.index values index
                               pure { index, value }
                             rebuilt = enumPrefix <> enumName <> "::" <> ctorClean <>
                               renderFields fieldBound alive rewritten
                             singleChildUpdate =
                               if not (Set.member ("std::rc::Rc<" <> owned.nativeType <> ">") reuseContext.plainTrees)
                                 || Array.length rewritten /= Array.length owned.types then Nothing
                               else
                                 let
                                   typeRepr = codegenExprTypeWithValueEnums valueEnums currentMod false
                                   isSameSlotLocal nm e = case stripCodegenWrappers e of
                                     NeutralExpr (Local (Just (Ident ln)) _) -> ln == nm
                                     _ -> false
                                   isPureCopyAtom e = case stripCodegenWrappers e of
                                     NeutralExpr (Lit (LitInt _)) -> true
                                     NeutralExpr (Lit (LitNumber _)) -> true
                                     NeutralExpr (Lit (LitBoolean _)) -> true
                                     NeutralExpr (Lit (LitChar _)) -> true
                                     NeutralExpr (CtorSaturated _ _ _ _ fs) -> Array.null fs
                                     NeutralExpr (CtorDef _ _ _ fs) -> Array.null fs
                                     _ -> false
                                   slotKinds = Array.mapWithIndex (\i rw ->
                                     let ty = fromMaybe Any (Array.index owned.types i)
                                         nm = fromMaybe "" (Array.index owned.names i)
                                         tyR = typeRepr ty
                                     in if isSameSlotLocal nm rw && representation rw == tyR then
                                          { i, kind: "same", rw, ty, tyR }
                                        else if copyScalarType valueEnums currentMod ty && isPureCopyAtom rw && representation rw == tyR then
                                          { i, kind: "copy", rw, ty, tyR }
                                        else
                                          { i, kind: "child", rw, ty, tyR }
                                   ) rewritten
                                   childSlots = Array.filter (\s -> s.kind == "child") slotKinds
                                 in case childSlots of
                                   [ cs ]
                                     | String.indexOf (Pattern "std::rc::Rc<") cs.tyR == Just 0
                                     , representation cs.rw == cs.tyR
                                     , Just sib <- Array.find (\s -> s.kind == "same" && s.tyR == cs.tyR) slotKinds ->
                                         let childFvs = freeVariables cs.rw
                                             nonCopyOthersUsed = Array.any (\(Tuple j ty) ->
                                               j /= cs.i
                                                 && not (copyScalarType valueEnums currentMod ty)
                                                 && fromMaybe false (map (\nm -> Set.member nm childFvs) (Array.index owned.names j))
                                             ) (Array.mapWithIndex Tuple owned.types)
                                         in if nonCopyOthersUsed || Set.member owned.source childFvs then Nothing
                                            else Just { childIdx: cs.i, sibIdx: sib.i, childRw: cs.rw, childTy: cs.ty, copyUpdates: Array.filter (\s -> s.kind == "copy") slotKinds }
                                   _ -> Nothing
                         in case update of
                           Just { index, value } ->
                             let valueCode = codegenExpr_ renames valueEnums currentMod allZeroArity boxCtx (argLoopContext mbLoop)
                                   aritiesMap globalClassFields bound aliveForFields false value
                                 pattern = owned.constructor <> "(" <> String.joinWith ", "
                                   (Array.mapWithIndex (\i _ -> if i == index then "_updated_field" else "_") owned.names) <> ")"
                             in "{ let _new_field = " <> valueCode <> "; let mut " <> owned.source <> " = " <> owned.source <> "; " <>
                                "if let std::option::Option::Some(" <> pattern <> ") = std::rc::Rc::get_mut(&mut " <> owned.source <> ") { " <>
                                "*_updated_field = _new_field; " <> owned.source <> " } else " <> fallback <> " }"
                           Nothing -> case singleChildUpdate of
                             Just sc ->
                               let fRef i = "_purust_sc_f_" <> show i
                                   pat = owned.constructor <> "(" <> String.joinWith ", " (Array.mapWithIndex (\i _ -> fRef i) owned.names) <> ")"
                                   childFvs = freeVariables sc.childRw
                                   copiedScalars = String.joinWith " " (Array.mapMaybe (\(Tuple i ty) ->
                                     if copyScalarType valueEnums currentMod ty then
                                       Array.index owned.names i >>= \nm ->
                                         if Set.member nm childFvs
                                           then Just ("let mut " <> nm <> " = (*" <> fRef i <> ").clone();")
                                           else Nothing
                                     else Nothing) (Array.mapWithIndex Tuple owned.types))
                                   childNm = fromMaybe "_purust_sc_child" (Array.index owned.names sc.childIdx)
                                   childCodeRaw = codegenExpr_ renames valueEnums currentMod allZeroArity boxCtx (argLoopContext mbLoop) aritiesMap globalClassFields fieldBound alive false sc.childRw
                                   childCode = boxUnbox renames valueEnums globalClassFields currentMod sc.childTy (inferTypeExpr currentMod aritiesMap globalClassFields fieldBound sc.childRw) childCodeRaw
                                   copyAssigns = String.joinWith " " (map (\cu ->
                                     let cCode = codegenExpr_ renames valueEnums currentMod allZeroArity boxCtx Nothing aritiesMap globalClassFields bound alive false cu.rw
                                     in "*" <> fRef cu.i <> " = " <> cCode <> ";") sc.copyUpdates)
                               in "{ let mut " <> owned.source <> " = " <> owned.source <> "; " <>
                                  "if let std::option::Option::Some(" <> pat <> ") = std::rc::Rc::get_mut(&mut " <> owned.source <> ") { " <>
                                  copiedScalars <> " let mut " <> childNm <> " = std::mem::replace(" <> fRef sc.childIdx <> ", (*" <> fRef sc.sibIdx <> ").clone()); " <>
                                  "let _purust_sc_new = " <> childCode <> "; *" <> fRef sc.childIdx <> " = _purust_sc_new; " <> copyAssigns <> " " <> owned.source <> " } else " <> fallback <> " }"
                             Nothing -> "{ let mut " <> owned.source <> " = " <> owned.source <> "; " <>
                               "let _taken = std::rc::Rc::get_mut(&mut " <> owned.source <> ").and_then(|node| node.__purust_take()); " <>
                               "match _taken { std::option::Option::Some(" <> ownedFieldsPattern owned <> ") => { let _rebuilt = " <> rebuilt <> "; " <>
                               "*std::rc::Rc::get_mut(&mut " <> owned.source <> ").unwrap() = _rebuilt; " <> owned.source <> " }, " <>
                               "std::option::Option::None => " <> fallback <> ", _ => unreachable!() } }"
  CtorDef _ (ProperName tyNameStr) (Ident ctorName) fields -> 
      let rustCtor = "crate::" <> sanitizeIdent tyNameStr <> "::" <> sanitizeIdent ctorName
          len = Array.length fields
          ctorTy = fromMaybe Any (Map.lookup (currentMod <> "_" <> sanitizeIdent ctorName) aritiesMap)
          argTys = extractAllArgTypes ctorTy
          retTy = extractFinalRetType ctorTy
          retTyStr = codegenExprTypeWithValueEnums valueEnums currentMod true retTy
          argNames = Array.mapWithIndex (\i _ -> "a" <> show i) fields
          argsCode = String.joinWith ", " (Array.mapWithIndex (\i a -> "mut " <> a <> ": " <> codegenExprTypeWithValueEnums valueEnums currentMod false (fromMaybe Any (Array.index argTys i))) argNames)
          innerCall = "std::rc::Rc::new(" <> rustCtor <> "(" <> String.joinWith ", " argNames <> "))"
      in if len == 0 then
           if isValueEnum valueEnums currentMod tyNameStr then rustCtor
           else "std::rc::Rc::new(" <> rustCtor <> ")"
         else if len <= maxNativeFunctionArity then "purust_core::Func" <> show len <> "::Static(|" <> argsCode <> "| -> " <> retTyStr <> " { " <> innerCall <> " } as fn(" <> String.joinWith ", " (map (\i -> codegenExprTypeWithValueEnums valueEnums currentMod false (fromMaybe Any (Array.index argTys i))) (Array.range 0 (len - 1))) <> ") -> " <> retTyStr <> ")"
         else "/* ERROR: Ctor with > 12 fields */ std::rc::Rc::new(" <> rustCtor <> ")"

  LetRec lvl binds body -> emitLetRecArm exprCtx lvl binds body
  EffectDefer inner -> codegenExpr_ renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound alive inEffectBlock inner
  Fail _ -> "unimplemented!() /* Unsupported Expr: Fail */"
