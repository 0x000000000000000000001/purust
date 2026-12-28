-- | Direct zero-clone `&T` argument lowering for `__pborrow` and `__vborrow` calls.
module Purust.CodeGen.Expr.AppBorrowDirect
  ( directPborrowArg
  , directVborrowArg
  ) where

import Prelude
import Control.Alternative (guard)
import Data.Array as Array
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe, isNothing)
import Data.Set as Set
import Data.String as String
import Data.String.CodeUnits as SCU
import Data.String.Pattern (Pattern(..), Replacement(..))
import PureScript.Backend.Optimizer.CoreFn (ExprType(..), Ident(..), ModuleName(..), ProperName(..), Qualified(..))
import PureScript.Backend.Optimizer.Semantics (NeutralExpr(..))
import PureScript.Backend.Optimizer.Syntax (BackendAccessor(..), BackendOperator(..), BackendOperator1(..), BackendSyntax(..))
import Purust.Analysis.RecordLayouts (RecordRefFieldKind(..), lookupRecordFieldKind, lookupRecordRefFieldKind)
import Purust.CodeGen.Expr.AppBorrowArgs (BorrowArgEnv, borrowClosedRecFieldVal, borrowClosedRecRefField, safeToBorrowLocalRoot)
import Purust.CodeGen.Ir.Analysis (copyScalarType)
import Purust.CodeGen.ReuseContextOps (isArenaLocalVar, isArenaRcInVar)
import Purust.CodeGen.TypeRepr (codegenExprTypeWithValueEnums, exprChildren, extractAllArgTypes, freeVariables, localVarName, recordFieldIdent, sanitizeIdent, stripCodegenWrappers)
import Purust.CodeGen.Types (UnboxedRetKind(..))
import Purust.DataLayout (ValueEnums)

exprOnlyBorrowsScalarFields :: ValueEnums -> String -> Map.Map String ExprType -> String -> NeutralExpr -> Boolean
exprOnlyBorrowsScalarFields valueEnums modNameStr aritiesMap target = go
  where
  go e@(NeutralExpr syn) = case syn of
    Typed _ inner -> go inner
    Accessor base (GetCtorField (Qualified mbMod _) _ _ (Ident cNm) _ fIdx) | localVarName base == Just target ->
      let bMod = case mbMod of
            Just (ModuleName mn) -> String.replaceAll (Pattern ".") (Replacement "_") mn
            Nothing -> modNameStr
          declTy = case Map.lookup (bMod <> "_" <> sanitizeIdent cNm) aritiesMap of
            Just cTy -> fromMaybe Any (Array.index (extractAllArgTypes cTy) fIdx)
            Nothing -> Any
      in copyScalarType valueEnums modNameStr declTy
    PrimOp (Op1 (OpIsTag _) a) | localVarName a == Just target -> true
    Local _ _ -> localVarName e /= Just target
    PrimOp _ -> Array.all go (exprChildren e)
    Lit _ -> Array.all go (exprChildren e)
    _ -> not (Set.member target (freeVariables e))

directCtorFieldBorrow
  :: BorrowArgEnv
  -> String
  -> Int
  -> Qualified Ident
  -> ProperName
  -> Ident
  -> Int
  -> NeutralExpr
  -> Maybe String
directCtorFieldBorrow { valueEnums, modNameStr, reuseContext, aritiesMap, bound, alive, argsArray, argsFree } expectedRepr i (Qualified mbMod _) (ProperName bTy) (Ident bCn) fIdx base = do
  bNm <- localVarName base
  let bMod = case mbMod of
        Just (ModuleName mn) -> String.replaceAll (Pattern ".") (Replacement "_") mn
        Nothing -> modNameStr
      bCtor = sanitizeIdent bCn
      bEnum = if bMod == modNameStr then "crate::" <> sanitizeIdent bTy else "Purs_" <> bMod <> "::" <> sanitizeIdent bTy
  guard (not (bMod == "Data_Map_Internal" && sanitizeIdent bTy == "Map"))
  guard (not (isArenaLocalVar reuseContext.activeArena bNm || isArenaRcInVar reuseContext.activeArena bNm))
  guard (not (Set.member bNm reuseContext.borrowedStrVars))
  guard (not (Set.member bNm reuseContext.stackStrVars))
  guard (not (Set.member bNm reuseContext.borrowedRefValVars))
  guard (not (Map.member bNm reuseContext.unboxedVars))
  guard (not (Map.member bNm reuseContext.unboxedRecStateVars))
  guard (not (Map.member bNm reuseContext.directRecPtrVars))
  guard (not (Map.member bNm reuseContext.scalarizedRecExitVars))
  guard (not (Map.member bNm reuseContext.deferredDirectEffVars))
  guard (not (Map.member bNm reuseContext.hoParamVars))
  guard (not (Map.member bNm reuseContext.snocVecParams))
  guard (not (Map.member bNm reuseContext.snocStrParams))
  guard (not (Map.member bNm reuseContext.worklistTupleParams))
  guard (not (Map.member bNm reuseContext.linearLoopMaps))
  guard (not (Map.member bNm reuseContext.stackListParams))
  guard (not (Map.member bNm reuseContext.borrowedTupleVars))
  guard (not (Map.member bNm reuseContext.downcastAdtVars))
  cTy <- Map.lookup (bMod <> "_" <> bCtor) aritiesMap
  declFieldTy <- Array.index (extractAllArgTypes cTy) fIdx
  guard (codegenExprTypeWithValueEnums valueEnums modNameStr false declFieldTy == expectedRepr)
  let laterArgsSafe =
        Set.member bNm alive
          || Set.member bNm reuseContext.borrowedAdtVars
          || Set.member bNm reuseContext.borrowedRcAdtVars
          || Array.all (\j ->
               if j <= i then true
               else case Array.index argsFree j, Array.index argsArray j of
                 Just fs, Just aE -> not (Set.member bNm fs) || exprOnlyBorrowsScalarFields valueEnums modNameStr aritiesMap bNm aE
                 _, _ -> true
             ) (Array.range 0 (Array.length argsArray - 1))
  guard laterArgsSafe
  bRef <-
    if Set.member bNm reuseContext.borrowedAdtVars then Just bNm
    else if Set.member bNm reuseContext.borrowedRcAdtVars then Just ("(" <> bNm <> ").as_ref()")
    else do
      bVarTy <- Map.lookup bNm bound
      let bRepr = codegenExprTypeWithValueEnums valueEnums modNameStr false bVarTy
      if bRepr == "std::rc::Rc<" <> bEnum <> ">" then Just ("(" <> bNm <> ").as_ref()")
      else if bRepr == "crate::UnknownType" || bRepr == "purust_core::Value" then Just ("(" <> bNm <> ").unwrap_class::<" <> bEnum <> ">()")
      else Nothing
  let matchPats = String.joinWith ", " (map (\k -> if k == fIdx then "ref __bf0" else "_") (Array.range 0 fIdx)) <> ", .."
  pure ("{ match " <> bRef <> " { " <> bEnum <> "::" <> bCtor <> "(" <> matchPats <> ") => __bf0, _ => unreachable!() } }")

directPborrowArg :: BorrowArgEnv -> String -> Int -> NeutralExpr -> Maybe String
directPborrowArg env@{ renames, valueEnums, modNameStr, reuseContext, aritiesMap, bound, alive, argsFree } fullName i argExpr = do
  calleeFnTy <- Map.lookup fullName aritiesMap
  expectedArgTy <- Array.index (extractAllArgTypes calleeFnTy) i
  let expectedRepr = codegenExprTypeWithValueEnums valueEnums modNameStr false expectedArgTy
      isRcExpected = String.indexOf (Pattern "std::rc::Rc<") expectedRepr == Just 0 && SCU.takeRight 1 expectedRepr == ">"
      argAlive = Set.union alive (Array.foldl Set.union Set.empty (Array.drop (i + 1) argsFree))
      borrowExpectedValRef valRef =
        if expectedRepr == "purust_core::PursString" then "(" <> valRef <> ").borrow_purs_string().as_ref()"
        else "(" <> valRef <> ").borrow_class_shared::<" <> SCU.dropRight 1 (SCU.drop 12 expectedRepr) <> ">().as_ref()"
  guard (expectedRepr == "purust_core::PursString" || isRcExpected)
  case localVarName argExpr of
    Just v -> do
      if Set.member v reuseContext.borrowedRefValVars then
        pure (borrowExpectedValRef v)
      else do
        vTy <- Map.lookup v bound
        let vRepr = codegenExprTypeWithValueEnums valueEnums modNameStr false vTy
        if Set.member v reuseContext.borrowedRcAdtVars then do
          guard (isRcExpected && vRepr == expectedRepr)
          pure v
        else if Set.member v reuseContext.borrowedPursStrVars then do
          guard (expectedRepr == "purust_core::PursString")
          pure v
        else if vRepr == "crate::UnknownType" && safeToBorrowLocalRoot env argAlive v
                && not (Set.member v reuseContext.borrowedStrVars)
                && not (Set.member v reuseContext.stackStrVars)
                && not (Set.member v reuseContext.borrowedAdtVars)
                && not (Map.member v reuseContext.unboxedVars)
                && not (Map.member v reuseContext.unboxedRecStateVars)
                && not (Map.member v reuseContext.directRecPtrVars)
                && not (Map.member v reuseContext.scalarizedRecExitVars)
                && not (Map.member v reuseContext.deferredDirectEffVars)
                && not (Map.member v reuseContext.hoParamVars)
                && not (Map.member v reuseContext.snocVecParams)
                && not (Map.member v reuseContext.snocStrParams)
                && not (Map.member v reuseContext.worklistTupleParams)
                && not (Map.member v reuseContext.linearLoopMaps)
                && not (Map.member v reuseContext.stackListParams)
                && not (Map.member v reuseContext.borrowedTupleVars) then
          pure (borrowExpectedValRef v)
        else do
          guard (vRepr == expectedRepr && safeToBorrowLocalRoot env argAlive v)
          guard (not (Set.member v reuseContext.borrowedStrVars))
          guard (not (Set.member v reuseContext.stackStrVars))
          guard (not (Set.member v reuseContext.borrowedAdtVars))
          guard (not (Set.member v reuseContext.borrowedRefValVars))
          guard (not (Map.member v reuseContext.unboxedVars))
          guard (not (Map.member v reuseContext.unboxedRecStateVars))
          guard (not (Map.member v reuseContext.directRecPtrVars))
          guard (not (Map.member v reuseContext.scalarizedRecExitVars))
          guard (not (Map.member v reuseContext.deferredDirectEffVars))
          guard (not (Map.member v reuseContext.hoParamVars))
          guard (not (Map.member v reuseContext.snocVecParams))
          guard (not (Map.member v reuseContext.snocStrParams))
          guard (not (Map.member v reuseContext.worklistTupleParams))
          guard (not (Map.member v reuseContext.linearLoopMaps))
          guard (not (Map.member v reuseContext.stackListParams))
          guard (not (Map.member v reuseContext.borrowedTupleVars))
          pure ("&" <> v)
    Nothing -> case stripCodegenWrappers argExpr of
      NeutralExpr (Accessor rec (GetProp field)) ->
        case localVarName rec >>= \rNm -> Map.lookup rNm reuseContext.directRecPtrVars of
          Just dr
            | Set.member field dr.fieldSet
            , isNothing (lookupRecordFieldKind reuseContext.typedRecordLayouts dr.structName field) ->
                case lookupRecordRefFieldKind reuseContext.typedRecordLayouts dr.structName field of
                  Just FieldString | expectedRepr == "purust_core::PursString" ->
                    Just ("&" <> dr.ptrVar <> "." <> recordFieldIdent renames field)
                  Just FieldPerceus | isRcExpected ->
                    Just (dr.ptrVar <> "." <> recordFieldIdent renames field <> ".as_ref().unwrap().downcast_perceus_ref::<" <> SCU.dropRight 1 (SCU.drop 12 expectedRepr) <> ">().unwrap()")
                  Nothing ->
                    Just (borrowExpectedValRef (dr.ptrVar <> "." <> recordFieldIdent renames field <> ".as_ref().unwrap()"))
                  _ -> Nothing
          _ -> case borrowClosedRecRefField env argAlive rec field of
            Just rf | rf.refKind == FieldString && expectedRepr == "purust_core::PursString" ->
              Just ("({ let __rb = " <> rf.refE <> "; if let std::option::Option::Some(__rr) = purust_core::" <> rf.structName <> "::borrow_from_value(__rb) { std::borrow::Cow::Borrowed(&__rr." <> rf.fIdent <> ") } else { std::borrow::Cow::Owned(__rb.__purust_borrow_" <> rf.sf <> "_slow().borrow_purs_string().into_owned()) } }).as_ref()")
            Just rf | rf.refKind == FieldPerceus && isRcExpected ->
              let inner = SCU.dropRight 1 (SCU.drop 12 expectedRepr)
              in Just ("({ let __rb = " <> rf.refE <> "; if let std::option::Option::Some(__rr) = purust_core::" <> rf.structName <> "::borrow_from_value(__rb) { std::borrow::Cow::Borrowed(__rr." <> rf.fIdent <> ".as_ref().unwrap().downcast_perceus_ref::<" <> inner <> ">().unwrap()) } else { std::borrow::Cow::Owned(__rb.__purust_borrow_" <> rf.sf <> "_slow().borrow_class_shared::<" <> inner <> ">().into_owned()) } }).as_ref()")
            _ -> do
              fv <- borrowClosedRecFieldVal env argAlive rec field
              pure (borrowExpectedValRef fv)
      NeutralExpr (Accessor mbBase (GetCtorField (Qualified mbMod _) _ (ProperName "Maybe") (Ident "Just") _ 0))
        | (mbMod == Just (ModuleName "Data.Maybe") || (isNothing mbMod && modNameStr == "Data_Maybe"))
        , Just mbNm <- localVarName mbBase
        , safeToBorrowLocalRoot env argAlive mbNm
        , Just mbRef <- (case Map.lookup mbNm reuseContext.unboxedVars of
            Just UnboxedMaybeRef -> Just ("(match " <> mbNm <> " { std::option::Option::Some(__uf) => __uf, _ => unreachable!() })")
            Just (UnboxedMaybe fTy) | codegenExprTypeWithValueEnums valueEnums modNameStr false fTy == "crate::UnknownType" ->
              Just ("(match &" <> mbNm <> " { std::option::Option::Some(ref __uf) => __uf, _ => unreachable!() })")
            _ -> Nothing) ->
          pure (borrowExpectedValRef mbRef)
      NeutralExpr (Accessor base (GetCtorField qCtor _ bTy bCn _ fIdx)) ->
        directCtorFieldBorrow env expectedRepr i qCtor bTy bCn fIdx base
      _ -> Nothing

directVborrowArg :: BorrowArgEnv -> String -> Int -> NeutralExpr -> Maybe String
directVborrowArg env@{ renames, valueEnums, modNameStr, reuseContext, aritiesMap, bound, alive, argsFree } fullName i argExpr = do
  calleeFnTy <- Map.lookup fullName aritiesMap
  expectedArgTy <- Array.index (extractAllArgTypes calleeFnTy) i
  let expectedRepr = codegenExprTypeWithValueEnums valueEnums modNameStr false expectedArgTy
      isRcExpected = String.indexOf (Pattern "std::rc::Rc<") expectedRepr == Just 0 && SCU.takeRight 1 expectedRepr == ">"
      isFuncExpected = String.indexOf (Pattern "purust_core::Func") expectedRepr == Just 0
      argAlive = Set.union alive (Array.foldl Set.union Set.empty (Array.drop (i + 1) argsFree))
  if isRcExpected then
    directPborrowArg env fullName i argExpr
  else if expectedRepr == "crate::UnknownType" then
    case localVarName argExpr of
      Just v -> do
        guard (not (Map.member v reuseContext.scalarizedRecExitVars))
        if Set.member v reuseContext.borrowedRefValVars then pure v
        else do
          vTy <- Map.lookup v bound
          guard (codegenExprTypeWithValueEnums valueEnums modNameStr false vTy == "crate::UnknownType")
          guard (safeToBorrowLocalRoot env argAlive v)
          guard (not (Set.member v reuseContext.borrowedStrVars))
          guard (not (Set.member v reuseContext.borrowedPursStrVars))
          guard (not (Set.member v reuseContext.stackStrVars))
          guard (not (Set.member v reuseContext.borrowedAdtVars))
          guard (not (Set.member v reuseContext.borrowedRcAdtVars))
          guard (not (Set.member v reuseContext.borrowedFuncVars))
          guard (not (Map.member v reuseContext.unboxedVars))
          guard (not (Map.member v reuseContext.unboxedRecStateVars))
          guard (not (Map.member v reuseContext.directRecPtrVars))
          guard (not (Map.member v reuseContext.deferredDirectEffVars))
          guard (not (Map.member v reuseContext.hoParamVars))
          guard (not (Map.member v reuseContext.snocVecParams))
          guard (not (Map.member v reuseContext.snocStrParams))
          guard (not (Map.member v reuseContext.worklistTupleParams))
          guard (not (Map.member v reuseContext.linearLoopMaps))
          guard (not (Map.member v reuseContext.stackListParams))
          guard (not (Map.member v reuseContext.borrowedTupleVars))
          guard (not (Map.member v reuseContext.downcastAdtVars))
          pure ("&" <> v)
      Nothing -> case stripCodegenWrappers argExpr of
        NeutralExpr (Accessor rec (GetProp field)) ->
          case localVarName rec >>= \rNm -> Map.lookup rNm reuseContext.directRecPtrVars of
            Just dr
              | Set.member field dr.fieldSet
              , isNothing (lookupRecordFieldKind reuseContext.typedRecordLayouts dr.structName field)
              , isNothing (lookupRecordRefFieldKind reuseContext.typedRecordLayouts dr.structName field) ->
                Just (dr.ptrVar <> "." <> recordFieldIdent renames field <> ".as_ref().unwrap()")
            _ -> map (\fv -> "(" <> fv <> ").as_ref()") (borrowClosedRecFieldVal env argAlive rec field)
        NeutralExpr (Accessor mbBase (GetCtorField (Qualified mbMod _) _ (ProperName "Maybe") (Ident "Just") _ 0))
          | (mbMod == Just (ModuleName "Data.Maybe") || (isNothing mbMod && modNameStr == "Data_Maybe"))
          , Just mbNm <- localVarName mbBase
          , safeToBorrowLocalRoot env argAlive mbNm
          , Just mbRef <- (case Map.lookup mbNm reuseContext.unboxedVars of
              Just UnboxedMaybeRef -> Just ("(match " <> mbNm <> " { std::option::Option::Some(__uf) => __uf, _ => unreachable!() })")
              Just (UnboxedMaybe fTy) | codegenExprTypeWithValueEnums valueEnums modNameStr false fTy == "crate::UnknownType" ->
                Just ("(match &" <> mbNm <> " { std::option::Option::Some(ref __uf) => __uf, _ => unreachable!() })")
              _ -> Nothing) ->
            Just mbRef
        NeutralExpr (Accessor base (GetCtorField qCtor _ bTy bCn _ fIdx)) ->
          directCtorFieldBorrow env expectedRepr i qCtor bTy bCn fIdx base
        _ -> Nothing
  else if isFuncExpected then
    case localVarName argExpr of
      Just v -> do
        vTy <- Map.lookup v bound
        guard (codegenExprTypeWithValueEnums valueEnums modNameStr false vTy == expectedRepr)
        if Set.member v reuseContext.borrowedFuncVars then pure v
        else do
          guard (safeToBorrowLocalRoot env argAlive v)
          guard (not (Set.member v reuseContext.borrowedStrVars))
          guard (not (Set.member v reuseContext.borrowedPursStrVars))
          guard (not (Set.member v reuseContext.stackStrVars))
          guard (not (Set.member v reuseContext.borrowedAdtVars))
          guard (not (Set.member v reuseContext.borrowedRcAdtVars))
          guard (not (Set.member v reuseContext.borrowedRefValVars))
          guard (not (Map.member v reuseContext.unboxedVars))
          guard (not (Map.member v reuseContext.hoParamVars))
          guard (not (Map.member v reuseContext.localDirectFns))
          guard (not (Map.member v reuseContext.stWorkerSpecs))
          guard (not (Map.member v reuseContext.unboxedLocalRecs))
          guard (not (Map.member v reuseContext.deferredDirectEffVars))
          guard (not (Map.member v reuseContext.unwrappedUncurriedVars))
          pure ("&" <> v)
      Nothing -> Nothing
  else Nothing
