-- | Borrowed string and ADT argument lowering helpers for function call sites.
module Purust.CodeGen.Expr.AppBorrowArgs
  ( BorrowArgEnv
  , isBorrowedStrBase
  , isLiveStrBase
  , emitBorrowedStrArg
  , emitBorrowedAdtArg
  , emitBorrowedAdtArgWith
  , emitBorrowedRefValArg
  , emitDirectRecArg
  , useAdtBorrowAtCall
  , directPborrowArg
  , tryEmitStringIntoCall
  ) where

import Prelude
import Control.Alternative (guard)
import Data.Array as Array
import Data.Array.NonEmpty as NonEmptyArray
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe, isNothing)
import Data.Newtype (unwrap)
import Data.Set as Set
import Data.String as String
import Data.String.CodeUnits as SCU
import Data.String.Pattern (Pattern(..), Replacement(..))
import Data.Tuple (Tuple(..))
import PureScript.Backend.Optimizer.CoreFn (ExprType(..), Ident(..), Literal(..), ModuleName(..), ProperName(..), Qualified(..))
import PureScript.Backend.Optimizer.Semantics (NeutralExpr(..))
import PureScript.Backend.Optimizer.Syntax (BackendAccessor(..), BackendOperator(..), BackendOperator1(..), BackendSyntax(..), Pair(..))
import PureScript.Backend.Optimizer.Syntax as Syn
import Purust.Analysis.RecordLayouts (RecordFieldKind(..), RecordRefFieldKind(..), lookupRecordFieldKind, lookupRecordRefFieldKind)
import Purust.CodeGen.Ir.Analysis (argLoopContext, copyScalarType, extractFusedPeekBranch, matchFusedOptCall)
import Purust.CodeGen.Ir.Core (inferTypeExpr)
import Purust.CodeGen.ReuseContextOps (arenaEnumForVar, isArenaLocalVar, isArenaRcInVar)
import Purust.CodeGen.TypeRepr (boxUnbox, closedRecordStruct, codegenExprTypeWithValueEnums, directCallName, exprChildren, extractAllArgTypes, fieldBase, freeVariables, localVarName, recordFieldIdent, sanitizeIdent, stripCodegenWrappers, unwrapType)
import Purust.CodeGen.Types (EmitExprFn, FusedOptCall(..), LoopContext, ReuseContext, StringIntoSpec, UnboxedRetKind(..), WorklistSlotKind(..))
import Purust.DataLayout (ValueEnums)
import Purust.Utf16 (rustStrLiteral)

type BorrowArgEnv =
  { emitExpr :: EmitExprFn
  , renames :: Map.Map String String
  , valueEnums :: ValueEnums
  , modNameStr :: String
  , allZeroArity :: Set.Set String
  , reuseContext :: ReuseContext
  , argBaseCtx :: ReuseContext
  , mbLoop :: Maybe LoopContext
  , aritiesMap :: Map.Map String ExprType
  , globalClassFields :: Map.Map String (Array (Tuple String ExprType))
  , bound :: Map.Map String ExprType
  , alive :: Set.Set String
  , calleeDefArgs :: Array ExprType
  , argsArray :: Array NeutralExpr
  , argsFree :: Array (Set.Set String)
  , isTco :: Boolean
  }

operandTypeOf :: BorrowArgEnv -> NeutralExpr -> String
operandTypeOf { valueEnums, modNameStr, aritiesMap, globalClassFields, bound } operand =
  codegenExprTypeWithValueEnums valueEnums modNameStr false
    (inferTypeExpr modNameStr aritiesMap globalClassFields bound operand)

isBorrowedStrBase :: BorrowArgEnv -> NeutralExpr -> Boolean
isBorrowedStrBase env@{ modNameStr, reuseContext } e = case stripCodegenWrappers e of
  NeutralExpr (Lit (LitString _)) -> true
  NeutralExpr (App dFn dArgs)
    | (directCallName modNameStr dFn == Just "Data_String_CodeUnits_drop"
        || directCallName modNameStr dFn == Just "Data_String_CodeUnits_take")
    , [ _, baseE ] <- NonEmptyArray.toArray dArgs -> isBorrowedStrBase env baseE
  NeutralExpr (App dFn dArgs)
    | directCallName modNameStr dFn == Just "Data_String_CodePoints_take"
    , [ _, baseE ] <- NonEmptyArray.toArray dArgs -> isBorrowedStrBase env baseE
  _ -> case localVarName e of
    Just nm -> Set.member nm reuseContext.borrowedStrVars
    Nothing -> false

isLiveStrBase :: BorrowArgEnv -> NeutralExpr -> Boolean
isLiveStrBase env@{ valueEnums, modNameStr, reuseContext, bound, isTco } e =
  isBorrowedStrBase env e ||
    (not isTco && case localVarName e of
      Just nm ->
        Set.member nm reuseContext.borrowedStrVars
          || map unwrapType (Map.lookup nm bound) == Just String
          || operandTypeOf env e == "crate::UnknownType"
          || map (codegenExprTypeWithValueEnums valueEnums modNameStr false) (Map.lookup nm bound) == Just "crate::UnknownType"
      Nothing -> false)

emitBorrowedStrArg :: BorrowArgEnv -> Boolean -> NeutralExpr -> Set.Set String -> String
emitBorrowedStrArg env@{ emitExpr, renames, valueEnums, modNameStr, allZeroArity, reuseContext, argBaseCtx, mbLoop, aritiesMap, globalClassFields, bound } canUseTemp arg argAlive =
  case stripCodegenWrappers arg of
    NeutralExpr (Lit (LitString s)) -> rustStrLiteral s
    NeutralExpr (Let mbId lvl lVal lBody)
      | canUseTemp
      , Just (OptArrayIndex arrE idxE) <- matchFusedOptCall modNameStr lVal
      , Just arrNm <- localVarName arrE
      , Just br <- extractFusedPeekBranch (fromMaybe ("lvl_" <> show (unwrap lvl)) (map (\(Ident n) -> sanitizeIdent n) mbId)) "__purust_opt_sb" lBody
      , localVarName br.justArm == Just "__purust_opt_sb"
      , NeutralExpr (Lit (LitString defStr)) <- stripCodegenWrappers br.nothingArm ->
          let idxRaw = emitExpr renames valueEnums modNameStr allZeroArity argBaseCtx (argLoopContext mbLoop) aritiesMap globalClassFields bound (Set.insert arrNm argAlive) false idxE
              idxCode = boxUnbox renames valueEnums globalClassFields modNameStr Int (inferTypeExpr modNameStr aritiesMap globalClassFields bound idxE) idxRaw
          in if Map.lookup arrNm reuseContext.unboxedVars == Just UnboxedStrArray then
               arrNm <> ".get_str(" <> idxCode <> ").unwrap_or(" <> rustStrLiteral defStr <> ")"
             else
               "(&" <> arrNm <> ").array_get_str_cow(" <> idxCode <> ").as_deref().unwrap_or(" <> rustStrLiteral defStr <> ")"
    NeutralExpr (Branch pairs _)
      | canUseTemp
      , Just (Pair firstCond _) <- Array.head (NonEmptyArray.toArray pairs)
      , Just optVar <- case stripCodegenWrappers firstCond of
          NeutralExpr (PrimOp (Op1 (OpIsTag _) target)) -> localVarName target
          _ -> Nothing
      , Map.lookup optVar reuseContext.unboxedVars == Just UnboxedMaybeStrRef
      , Just br <- extractFusedPeekBranch optVar "__purust_opt_sb" arg
      , localVarName br.justArm == Just "__purust_opt_sb"
      , NeutralExpr (Lit (LitString defStr)) <- stripCodegenWrappers br.nothingArm ->
          optVar <> ".unwrap_or(" <> rustStrLiteral defStr <> ")"
    NeutralExpr (App dFn dArgs)
      | directCallName modNameStr dFn == Just "Data_String_CodeUnits_drop"
      , [ nExpr, baseExpr ] <- NonEmptyArray.toArray dArgs
      , isLiveStrBase env baseExpr ->
          let nRaw = emitExpr renames valueEnums modNameStr allZeroArity argBaseCtx (argLoopContext mbLoop) aritiesMap globalClassFields bound (Set.union argAlive (freeVariables baseExpr)) false nExpr
              nTy = inferTypeExpr modNameStr aritiesMap globalClassFields bound nExpr
              nCode = boxUnbox renames valueEnums globalClassFields modNameStr Int nTy nRaw
          in "purust_core::purust_str_cu_drop_ref(" <> nCode <> ", " <> emitBorrowedStrArg env false baseExpr argAlive <> ")"
    NeutralExpr (App dFn dArgs)
      | directCallName modNameStr dFn == Just "Data_String_CodeUnits_take"
      , [ nExpr, baseExpr ] <- NonEmptyArray.toArray dArgs
      , isLiveStrBase env baseExpr ->
          let nRaw = emitExpr renames valueEnums modNameStr allZeroArity argBaseCtx (argLoopContext mbLoop) aritiesMap globalClassFields bound (Set.union argAlive (freeVariables baseExpr)) false nExpr
              nTy = inferTypeExpr modNameStr aritiesMap globalClassFields bound nExpr
              nCode = boxUnbox renames valueEnums globalClassFields modNameStr Int nTy nRaw
          in "purust_core::str_cu_take_slice(" <> nCode <> ", " <> emitBorrowedStrArg env false baseExpr argAlive <> ")"
    NeutralExpr (App dFn dArgs)
      | directCallName modNameStr dFn == Just "Data_String_CodePoints_take"
      , [ nExpr, baseExpr ] <- NonEmptyArray.toArray dArgs
      , isLiveStrBase env baseExpr ->
          let nRaw = emitExpr renames valueEnums modNameStr allZeroArity argBaseCtx (argLoopContext mbLoop) aritiesMap globalClassFields bound (Set.union argAlive (freeVariables baseExpr)) false nExpr
              nTy = inferTypeExpr modNameStr aritiesMap globalClassFields bound nExpr
              nCode = boxUnbox renames valueEnums globalClassFields modNameStr Int nTy nRaw
          in "purust_core::str_cp_take_slice(" <> nCode <> ", " <> emitBorrowedStrArg env false baseExpr argAlive <> ")"
    NeutralExpr (Accessor base (GetCtorField (Qualified mbMod _) _ (ProperName bTy) (Ident bCn) _ fIdx))
      | Just bNm <- localVarName base
      , Just uv <- Map.lookup bNm reuseContext.unboxedTupleElemVars
      , (mbMod == Just (ModuleName "Data.Tuple") || (isNothing mbMod && modNameStr == "Data_Tuple"))
      , sanitizeIdent bTy == "Tuple" && sanitizeIdent bCn == "Tuple"
      , (fIdx == 0 && uv.fstKind == WlString) || (fIdx == 1 && uv.sndKind == WlString) ->
          (if fIdx == 0 then uv.fstVar else uv.sndVar) <> ".as_str()"
    NeutralExpr (Accessor base (GetCtorField (Qualified mbMod _) _ (ProperName bTy) (Ident bCn) _ fIdx))
      | canUseTemp
      , Just bNm <- localVarName base
      , not (Map.member bNm reuseContext.borrowedTupleVars)
      , not (Map.member bNm reuseContext.unboxedVars)
      , not (Map.member bNm reuseContext.stackListParams) ->
          let bMod = case mbMod of
                Just (ModuleName mn) -> String.replaceAll (Pattern ".") (Replacement "_") mn
                Nothing -> modNameStr
              bCtor = sanitizeIdent bCn
              baseEnum = if bMod == modNameStr then "crate::" <> sanitizeIdent bTy else "Purs_" <> bMod <> "::" <> sanitizeIdent bTy
              bEnum = arenaEnumForVar reuseContext.activeArena bNm baseEnum
              bFqn = bMod <> "_" <> bCtor
              fTy = case Map.lookup bFqn aritiesMap of
                Just cT -> fromMaybe Any (Array.index (extractAllArgTypes cT) fIdx)
                Nothing -> Any
              fRepr = codegenExprTypeWithValueEnums valueEnums modNameStr false fTy
              bRepr = operandTypeOf env base
              mArgs = String.joinWith ", " (map (\i -> if i == fIdx then "ref __bf" else "_") (Array.range 0 fIdx)) <> ", .."
              mbBRef = if Set.member bNm reuseContext.borrowedAdtVars || isArenaLocalVar reuseContext.activeArena bNm || isArenaRcInVar reuseContext.activeArena bNm then Just bNm
                       else if Set.member bNm reuseContext.borrowedRcAdtVars then Just ("(" <> bNm <> ").as_ref()")
                       else if bRepr == "std::rc::Rc<" <> baseEnum <> ">" then Just ("(" <> bNm <> ").as_ref()")
                       else Nothing
              mbLeaf = if fRepr == "purust_core::PursString" || fRepr == "String" then Just "(&**__bf)"
                       else if fRepr == "crate::UnknownType" || fRepr == "purust_core::Value" then Just "__bf.unwrap_string_ref()"
                       else Nothing
          in if bMod == "Data_Map_Internal" && sanitizeIdent bTy == "Map" then
               let raw = emitExpr renames valueEnums modNameStr allZeroArity argBaseCtx (argLoopContext mbLoop) aritiesMap globalClassFields bound argAlive false arg
                   ty = inferTypeExpr modNameStr aritiesMap globalClassFields bound arg
               in "(" <> boxUnbox renames valueEnums globalClassFields modNameStr String ty raw <> ").as_str()"
             else case mbBRef, mbLeaf of
            Just bRef, Just leaf -> "{ match " <> bRef <> " { " <> bEnum <> "::" <> bCtor <> "(" <> mArgs <> ") => " <> leaf <> ", _ => unreachable!() } }"
            _, _ ->
              let raw = emitExpr renames valueEnums modNameStr allZeroArity argBaseCtx (argLoopContext mbLoop) aritiesMap globalClassFields bound argAlive false arg
                  ty = inferTypeExpr modNameStr aritiesMap globalClassFields bound arg
              in "(" <> boxUnbox renames valueEnums globalClassFields modNameStr String ty raw <> ").as_str()"
    NeutralExpr (Accessor rec (GetProp field))
      | Just rNm <- localVarName rec
      , Just dr <- Map.lookup rNm reuseContext.directRecPtrVars
      , Set.member field dr.fieldSet
      , isNothing (lookupRecordFieldKind reuseContext.typedRecordLayouts dr.structName field)
      , lookupRecordRefFieldKind reuseContext.typedRecordLayouts dr.structName field == Just FieldString ->
          dr.ptrVar <> "." <> recordFieldIdent renames field <> ".as_str()"
    NeutralExpr (Accessor rec (GetProp field))
      | canUseTemp && not reuseContext.devMode
      , not (Array.elem field [ "", "unwrap", "clone", "as_ref", "vals", "call" ])
      , Just rNm <- localVarName rec
      , safeToBorrowLocalRoot env argAlive rNm
      , not (Map.member rNm reuseContext.unboxedVars)
      , not (Map.member rNm reuseContext.unboxedRecStateVars)
      , not (Map.member rNm reuseContext.directRecPtrVars)
      , not (Map.member rNm reuseContext.stackListParams)
      , not (Map.member rNm reuseContext.borrowedTupleVars)
      , not (Set.member rNm reuseContext.borrowedAdtVars)
      , not (Set.member rNm reuseContext.borrowedRcAdtVars)
      , not (Set.member rNm reuseContext.borrowedStrVars)
      , not (Set.member rNm reuseContext.stackStrVars)
      , recTy <- inferTypeExpr modNameStr aritiesMap globalClassFields bound rec
      , codegenExprTypeWithValueEnums valueEnums modNameStr false recTy == "crate::UnknownType"
      , Just r <- closedRecordStruct reuseContext.typedRecordLayouts renames reuseContext.knownRecordShapes recTy
      , Set.member field r.fieldSet
      , isNothing (lookupRecordFieldKind reuseContext.typedRecordLayouts r.structName field)
      , lookupRecordRefFieldKind reuseContext.typedRecordLayouts r.structName field == Just FieldString ->
          let refE = if Set.member rNm reuseContext.borrowedRefValVars then rNm else "&(" <> rNm <> ")"
          in "(&*({ let __rb = " <> refE <> "; if let std::option::Option::Some(__rr) = purust_core::" <> r.structName <> "::borrow_from_value(__rb) { std::borrow::Cow::Borrowed(__rr." <> recordFieldIdent renames field <> ".as_str()) } else { std::borrow::Cow::Owned(__rb.__purust_borrow_" <> fieldBase renames field <> "_slow().unwrap_string()) } }))"
    _ -> case localVarName arg of
      Just nm | Set.member nm reuseContext.borrowedStrVars -> nm
      Just nm | Set.member nm reuseContext.stackStrVars -> nm <> ".as_str()"
      Just nm | not (Map.member nm reuseContext.unboxedVars) && map unwrapType (Map.lookup nm bound) == Just String -> nm <> ".as_str()"
      Just nm | not (Map.member nm reuseContext.unboxedVars) && (operandTypeOf env arg == "crate::UnknownType" || map (codegenExprTypeWithValueEnums valueEnums modNameStr false) (Map.lookup nm bound) == Just "crate::UnknownType") -> "(" <> nm <> ").unwrap_string_ref()"
      _ ->
        let raw = emitExpr renames valueEnums modNameStr allZeroArity argBaseCtx (argLoopContext mbLoop) aritiesMap globalClassFields bound argAlive false arg
            ty = inferTypeExpr modNameStr aritiesMap globalClassFields bound arg
        in "(" <> boxUnbox renames valueEnums globalClassFields modNameStr String ty raw <> ").as_str()"

emitBorrowedAdtArg
  :: BorrowArgEnv
  -> { paramIdx :: Int, adtRepr :: String, innerAdt :: String, rcBorrow :: Boolean }
  -> NeutralExpr
  -> Set.Set String
  -> String
emitBorrowedAdtArg env ab arg argAlive = emitBorrowedAdtArgWith env true ab arg argAlive

safeToBorrowLocalRoot :: BorrowArgEnv -> Set.Set String -> String -> Boolean
safeToBorrowLocalRoot { reuseContext, alive } argAlive nm =
  Set.member nm reuseContext.borrowedAdtVars
    || Set.member nm reuseContext.borrowedRcAdtVars
    || Set.member nm reuseContext.borrowedRefValVars
    || Map.member nm reuseContext.directRecPtrVars
    || Map.lookup nm reuseContext.unboxedVars == Just UnboxedMaybeRef
    || Set.member nm alive
    || not (Set.member nm argAlive)

borrowClosedRecFieldVal :: BorrowArgEnv -> Set.Set String -> NeutralExpr -> String -> Maybe String
borrowClosedRecFieldVal env@{ renames, valueEnums, modNameStr, reuseContext, aritiesMap, globalClassFields, bound } argAlive rec field =
  if reuseContext.devMode || Array.elem field [ "", "unwrap", "clone", "as_ref", "vals", "call" ] then Nothing
  else case localVarName rec of
    Just rNm | Just dr <- Map.lookup rNm reuseContext.directRecPtrVars
             , Set.member field dr.fieldSet
             , isNothing (lookupRecordFieldKind reuseContext.typedRecordLayouts dr.structName field)
             , isNothing (lookupRecordRefFieldKind reuseContext.typedRecordLayouts dr.structName field) ->
      Just (dr.ptrVar <> "." <> recordFieldIdent renames field <> ".as_ref().unwrap()")
    Just rNm | safeToBorrowLocalRoot env argAlive rNm
             , not (Map.member rNm reuseContext.unboxedVars)
             , not (Map.member rNm reuseContext.unboxedRecStateVars)
             , not (Map.member rNm reuseContext.directRecPtrVars)
             , not (Map.member rNm reuseContext.stackListParams)
             , not (Map.member rNm reuseContext.borrowedTupleVars)
             , not (Set.member rNm reuseContext.borrowedAdtVars)
             , not (Set.member rNm reuseContext.borrowedRcAdtVars)
             , not (Set.member rNm reuseContext.borrowedStrVars)
             , not (Set.member rNm reuseContext.stackStrVars) ->
      let recTy = inferTypeExpr modNameStr aritiesMap globalClassFields bound rec
      in if codegenExprTypeWithValueEnums valueEnums modNameStr false recTy /= "crate::UnknownType" then Nothing
         else case closedRecordStruct reuseContext.typedRecordLayouts renames reuseContext.knownRecordShapes recTy of
           Just r | Set.member field r.fieldSet
                  , isNothing (lookupRecordFieldKind reuseContext.typedRecordLayouts r.structName field)
                  , isNothing (lookupRecordRefFieldKind reuseContext.typedRecordLayouts r.structName field) ->
             let refE = if Set.member rNm reuseContext.borrowedRefValVars then rNm else "&(" <> rNm <> ")"
             in Just ("({ let __rb = " <> refE <> "; if let std::option::Option::Some(__rr) = purust_core::" <> r.structName <> "::borrow_from_value(__rb) { std::borrow::Cow::Borrowed(__rr." <> recordFieldIdent renames field <> ".as_ref().unwrap()) } else { __rb.__purust_borrow_" <> fieldBase renames field <> "_slow() } })")
           _ -> Nothing
    _ -> case stripCodegenWrappers rec of
      NeutralExpr (Accessor mbBase (GetCtorField (Qualified mbMod _) _ (ProperName "Maybe") (Ident "Just") _ 0))
        | (mbMod == Just (ModuleName "Data.Maybe") || (isNothing mbMod && modNameStr == "Data_Maybe"))
        , Just mbNm <- localVarName mbBase
        , safeToBorrowLocalRoot env argAlive mbNm
        , Just mbRef <- (case Map.lookup mbNm reuseContext.unboxedVars of
            Just UnboxedMaybeRef -> Just ("(match " <> mbNm <> " { std::option::Option::Some(__uf) => __uf, _ => unreachable!() })")
            Just (UnboxedMaybe fTy) | codegenExprTypeWithValueEnums valueEnums modNameStr false fTy == "crate::UnknownType" ->
              Just ("(match &" <> mbNm <> " { std::option::Option::Some(ref __uf) => __uf, _ => unreachable!() })")
            _ -> Nothing) ->
        let recTy = inferTypeExpr modNameStr aritiesMap globalClassFields bound rec
        in if codegenExprTypeWithValueEnums valueEnums modNameStr false recTy /= "crate::UnknownType" then Nothing
           else case closedRecordStruct reuseContext.typedRecordLayouts renames reuseContext.knownRecordShapes recTy of
             Just r | Set.member field r.fieldSet
                    , isNothing (lookupRecordFieldKind reuseContext.typedRecordLayouts r.structName field)
                    , isNothing (lookupRecordRefFieldKind reuseContext.typedRecordLayouts r.structName field) ->
               Just ("({ let __rb = " <> mbRef <> "; if let std::option::Option::Some(__rr) = purust_core::" <> r.structName <> "::borrow_from_value(__rb) { std::borrow::Cow::Borrowed(__rr." <> recordFieldIdent renames field <> ".as_ref().unwrap()) } else { __rb.__purust_borrow_" <> fieldBase renames field <> "_slow() } })")
             _ -> Nothing
      _ -> Nothing

emitBorrowedAdtArgWith
  :: BorrowArgEnv
  -> Boolean
  -> { paramIdx :: Int, adtRepr :: String, innerAdt :: String, rcBorrow :: Boolean }
  -> NeutralExpr
  -> Set.Set String
  -> String
emitBorrowedAdtArgWith env@{ emitExpr, renames, valueEnums, modNameStr, allZeroArity, reuseContext, argBaseCtx, mbLoop, aritiesMap, globalClassFields, bound, calleeDefArgs } canUseTemp ab arg argAlive =
  let fallbackBorrow =
        let raw = emitExpr renames valueEnums modNameStr allZeroArity argBaseCtx (argLoopContext mbLoop) aritiesMap globalClassFields bound argAlive false arg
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
      borrowFromValRef valRef =
        if ab.rcBorrow then "(" <> valRef <> ").borrow_class_shared::<" <> ab.innerAdt <> ">().as_ref()"
        else "(" <> valRef <> ").unwrap_class::<" <> ab.innerAdt <> ">()"
  in case localVarName arg of
    Just nm | ab.rcBorrow && Set.member nm reuseContext.borrowedRcAdtVars -> nm
    Just nm | not ab.rcBorrow && Set.member nm reuseContext.borrowedAdtVars -> nm
    Just nm | canUseTemp && Set.member nm reuseContext.borrowedRefValVars -> borrowFromValRef nm
    Just nm
      | not (Set.member nm reuseContext.borrowedAdtVars)
      , not (Set.member nm reuseContext.borrowedRefValVars)
      , not (Map.member nm reuseContext.unboxedVars)
      , not (Map.member nm reuseContext.stackListParams)
      , not (Map.member nm reuseContext.borrowedTupleVars)
      , (not ab.rcBorrow || safeToBorrowLocalRoot env argAlive nm) ->
      let boundRepr = codegenExprTypeWithValueEnums valueEnums modNameStr false (fromMaybe Any (Map.lookup nm bound))
      in if ab.rcBorrow then
           if boundRepr == ab.adtRepr then "&" <> nm
           else if canUseTemp && (boundRepr == "crate::UnknownType" || boundRepr == "purust_core::Value") then borrowFromValRef nm
           else fallbackBorrow
         else if boundRepr == ab.adtRepr then nm <> ".as_ref()"
         else if boundRepr == "crate::UnknownType" || boundRepr == "purust_core::Value" then "(" <> nm <> ").unwrap_class::<" <> ab.innerAdt <> ">()"
         else fallbackBorrow
    Just _ -> fallbackBorrow
    Nothing -> case stripCodegenWrappers arg of
      NeutralExpr (Accessor mbBase (GetCtorField (Qualified mbMod _) _ (ProperName "Maybe") (Ident "Just") _ 0))
        | canUseTemp
        , (mbMod == Just (ModuleName "Data.Maybe") || (isNothing mbMod && modNameStr == "Data_Maybe"))
        , Just mbNm <- localVarName mbBase
        , safeToBorrowLocalRoot env argAlive mbNm
        , Just mbRef <- (case Map.lookup mbNm reuseContext.unboxedVars of
            Just UnboxedMaybeRef -> Just ("(match " <> mbNm <> " { std::option::Option::Some(__uf) => __uf, _ => unreachable!() })")
            Just (UnboxedMaybe fTy) | codegenExprTypeWithValueEnums valueEnums modNameStr false fTy == "crate::UnknownType" ->
              Just ("(match &" <> mbNm <> " { std::option::Option::Some(ref __uf) => __uf, _ => unreachable!() })")
            _ -> Nothing) ->
          borrowFromValRef mbRef
      NeutralExpr (Accessor rec (GetProp field))
        | Just rNm <- localVarName rec
        , Just dr <- Map.lookup rNm reuseContext.directRecPtrVars
        , Set.member field dr.fieldSet
        , isNothing (lookupRecordFieldKind reuseContext.typedRecordLayouts dr.structName field)
        , lookupRecordRefFieldKind reuseContext.typedRecordLayouts dr.structName field == Just FieldPerceus ->
            if ab.rcBorrow
              then dr.ptrVar <> "." <> recordFieldIdent renames field <> ".as_ref().unwrap().downcast_perceus_ref::<" <> ab.innerAdt <> ">().unwrap()"
              else dr.ptrVar <> "." <> recordFieldIdent renames field <> ".as_ref().unwrap().downcast_ref::<" <> ab.innerAdt <> ">().unwrap()"
      NeutralExpr (Accessor rec (GetProp field))
        | canUseTemp
        , Just fv <- borrowClosedRecFieldVal env argAlive rec field ->
          borrowFromValRef fv
      _ ->
        let
          peelCtorChain acc cur = case stripCodegenWrappers cur of
            NeutralExpr (Accessor base (GetCtorField (Qualified mbMod _) _ (ProperName bTy) (Ident bCn) _ fIdx))
              | bMod <- case mbMod of
                  Just (ModuleName mn) -> String.replaceAll (Pattern ".") (Replacement "_") mn
                  Nothing -> modNameStr
              , not (bMod == "Data_Map_Internal" && sanitizeIdent bTy == "Map") ->
                peelCtorChain (Array.cons { mbMod, bTy, bCn, fIdx } acc) base
            other ->
              if Array.null acc then Nothing else Just { root: other, steps: acc }
          stepInfo s =
            let bMod = case s.mbMod of
                  Just (ModuleName mn) -> String.replaceAll (Pattern ".") (Replacement "_") mn
                  Nothing -> modNameStr
                bCtor = sanitizeIdent s.bCn
                bEnum = if bMod == modNameStr then "crate::" <> sanitizeIdent s.bTy else "Purs_" <> bMod <> "::" <> sanitizeIdent s.bTy
                declaredFieldTy = case Map.lookup (bMod <> "_" <> bCtor) aritiesMap of
                  Just cTy -> fromMaybe Any (Array.index (extractAllArgTypes cTy) s.fIdx)
                  Nothing -> Any
                fRepr = codegenExprTypeWithValueEnums valueEnums modNameStr false declaredFieldTy
            in { bMod, bCtor, bEnum, fIdx: s.fIdx, fRepr }
          emitChain steps k curRef = case Array.index steps k of
            Nothing -> Nothing
            Just s ->
              let si = stepInfo s
                  bf = "__bf" <> show k
                  matchPats = String.joinWith ", " (map (\idx -> if idx == si.fIdx then "ref " <> bf else "_") (Array.range 0 si.fIdx)) <> ", .."
              in case Array.index steps (k + 1) of
                Nothing ->
                  if si.fRepr == ab.adtRepr then
                    let leaf = if ab.rcBorrow then bf else bf <> ".as_ref()"
                    in Just { code: "{ match " <> curRef <> " { " <> si.bEnum <> "::" <> si.bCtor <> "(" <> matchPats <> ") => " <> leaf <> ", _ => unreachable!() } }", needsBorrowShared: false }
                  else if not ab.rcBorrow && (si.fRepr == "crate::UnknownType" || si.fRepr == "purust_core::Value") then
                    Just { code: "{ match " <> curRef <> " { " <> si.bEnum <> "::" <> si.bCtor <> "(" <> matchPats <> ") => " <> bf <> ".unwrap_class::<" <> ab.innerAdt <> ">(), _ => unreachable!() } }", needsBorrowShared: false }
                  else if ab.rcBorrow && canUseTemp && (si.fRepr == "crate::UnknownType" || si.fRepr == "purust_core::Value") then
                    Just { code: "{ match " <> curRef <> " { " <> si.bEnum <> "::" <> si.bCtor <> "(" <> matchPats <> ") => " <> bf <> ", _ => unreachable!() } }", needsBorrowShared: true }
                  else Nothing
                Just sNext ->
                  let nextInfo = stepInfo sNext
                      mbNextRef =
                        if si.fRepr == "std::rc::Rc<" <> nextInfo.bEnum <> ">" then Just (bf <> ".as_ref()")
                        else if si.fRepr == "crate::UnknownType" || si.fRepr == "purust_core::Value" then Just (bf <> ".unwrap_class::<" <> nextInfo.bEnum <> ">()")
                        else Nothing
                  in mbNextRef >>= \nextRef ->
                       emitChain steps (k + 1) nextRef # map (\inner ->
                         inner { code = "{ match " <> curRef <> " { " <> si.bEnum <> "::" <> si.bCtor <> "(" <> matchPats <> ") => " <> inner.code <> ", _ => unreachable!() } }" })
          emitChainRoot steps bRef =
            emitChain steps 0 bRef # map (\res ->
              if res.needsBorrowShared then "(" <> res.code <> ").borrow_class_shared::<" <> ab.innerAdt <> ">().as_ref()"
              else res.code)
        in case peelCtorChain [] arg of
          Just { root, steps }
            | Just bNm <- localVarName root
            , not (Map.member bNm reuseContext.unboxedVars)
            , not (Map.member bNm reuseContext.stackListParams)
            , not ab.rcBorrow || safeToBorrowLocalRoot env argAlive bNm ->
                case steps, Map.lookup bNm reuseContext.borrowedTupleVars of
                  [ s0 ], Just tv ->
                    let si0 = stepInfo s0
                    in if si0.bMod == "Data_Tuple" && si0.bCtor == "Tuple" && ((si0.fIdx == 0 && not tv.kIsStr) || si0.fIdx == 1) then
                         if not ab.rcBorrow then "(" <> (if si0.fIdx == 0 then tv.kVar else tv.vVar) <> ").unwrap_class::<" <> ab.innerAdt <> ">()"
                         else if canUseTemp then "(" <> (if si0.fIdx == 0 then tv.kVar else tv.vVar) <> ").borrow_class_shared::<" <> ab.innerAdt <> ">().as_ref()"
                         else fallbackBorrow
                       else fromMaybe fallbackBorrow (case Array.head steps of
                         Nothing -> Nothing
                         Just hs ->
                           let hsi = stepInfo hs
                               bRepr = operandTypeOf env root
                               bRef = if Set.member bNm reuseContext.borrowedAdtVars then bNm
                                      else if Set.member bNm reuseContext.borrowedRcAdtVars then "(" <> bNm <> ").as_ref()"
                                      else if bRepr == "crate::UnknownType" || bRepr == "purust_core::Value" then "(" <> bNm <> ").unwrap_class::<" <> hsi.bEnum <> ">()"
                                      else "(" <> bNm <> ").as_ref()"
                           in emitChainRoot steps bRef)
                  _, _ -> fromMaybe fallbackBorrow (case Array.head steps of
                    Nothing -> Nothing
                    Just hs ->
                      let hsi = stepInfo hs
                          bRepr = operandTypeOf env root
                          bRef = if Set.member bNm reuseContext.borrowedAdtVars then bNm
                                 else if Set.member bNm reuseContext.borrowedRcAdtVars then "(" <> bNm <> ").as_ref()"
                                 else if bRepr == "crate::UnknownType" || bRepr == "purust_core::Value" then "(" <> bNm <> ").unwrap_class::<" <> hsi.bEnum <> ">()"
                                 else "(" <> bNm <> ").as_ref()"
                      in emitChainRoot steps bRef)
          _ -> fallbackBorrow

emitBorrowedRefValArg
  :: BorrowArgEnv
  -> NeutralExpr
  -> Set.Set String
  -> String
emitBorrowedRefValArg env@{ emitExpr, renames, valueEnums, modNameStr, allZeroArity, reuseContext, argBaseCtx, mbLoop, aritiesMap, globalClassFields, bound } arg argAlive =
  let fallback =
        let raw = emitExpr renames valueEnums modNameStr allZeroArity argBaseCtx (argLoopContext mbLoop) aritiesMap globalClassFields bound argAlive false arg
            ty = inferTypeExpr modNameStr aritiesMap globalClassFields bound arg
        in "&(" <> boxUnbox renames valueEnums globalClassFields modNameStr Any ty raw <> ")"
  in case localVarName arg of
    Just nm | Set.member nm reuseContext.borrowedRefValVars -> nm
    Just nm
      | safeToBorrowLocalRoot env argAlive nm
      , not (Set.member nm reuseContext.borrowedAdtVars)
      , not (Set.member nm reuseContext.borrowedRcAdtVars)
      , not (Set.member nm reuseContext.borrowedStrVars)
      , not (Set.member nm reuseContext.stackStrVars)
      , not (Set.member nm reuseContext.borrowedFuncVars)
      , not (Map.member nm reuseContext.unboxedVars)
      , not (Map.member nm reuseContext.unboxedRecStateVars)
      , not (Map.member nm reuseContext.directRecPtrVars)
      , not (Map.member nm reuseContext.scalarizedRecExitVars)
      , not (Map.member nm reuseContext.deferredDirectEffVars)
      , not (Map.member nm reuseContext.hoParamVars)
      , not (Map.member nm reuseContext.snocVecParams)
      , not (Map.member nm reuseContext.snocStrParams)
      , not (Map.member nm reuseContext.worklistTupleParams)
      , not (Map.member nm reuseContext.linearLoopMaps)
      , not (Map.member nm reuseContext.stackListParams)
      , not (Map.member nm reuseContext.borrowedTupleVars)
      , not (Map.member nm reuseContext.downcastAdtVars)
      , codegenExprTypeWithValueEnums valueEnums modNameStr false (fromMaybe Any (Map.lookup nm bound)) == "crate::UnknownType" ->
        "&" <> nm
    _ -> case stripCodegenWrappers arg of
      NeutralExpr (Accessor mbBase (GetCtorField (Qualified mbMod _) _ (ProperName "Maybe") (Ident "Just") _ 0))
        | (mbMod == Just (ModuleName "Data.Maybe") || (isNothing mbMod && modNameStr == "Data_Maybe"))
        , Just mbNm <- localVarName mbBase
        , safeToBorrowLocalRoot env argAlive mbNm ->
          case Map.lookup mbNm reuseContext.unboxedVars of
            Just UnboxedMaybeRef -> "(match " <> mbNm <> " { std::option::Option::Some(__uf) => __uf, _ => unreachable!() })"
            Just (UnboxedMaybe fTy) | codegenExprTypeWithValueEnums valueEnums modNameStr false fTy == "crate::UnknownType" ->
              "(match &" <> mbNm <> " { std::option::Option::Some(ref __uf) => __uf, _ => unreachable!() })"
            _ -> fallback
      NeutralExpr (Accessor base (GetCtorField (Qualified mbMod _) _ (ProperName bTy) (Ident bCn) _ fIdx))
        | Just bNm <- localVarName base
        , safeToBorrowLocalRoot env argAlive bNm
        , not (Map.member bNm reuseContext.unboxedVars)
        , not (Map.member bNm reuseContext.stackListParams)
        , not (Map.member bNm reuseContext.borrowedTupleVars)
        , not (isArenaLocalVar reuseContext.activeArena bNm || isArenaRcInVar reuseContext.activeArena bNm) ->
          let bMod = case mbMod of
                Just (ModuleName mn) -> String.replaceAll (Pattern ".") (Replacement "_") mn
                Nothing -> modNameStr
              bCtor = sanitizeIdent bCn
              bEnum = if bMod == modNameStr then "crate::" <> sanitizeIdent bTy else "Purs_" <> bMod <> "::" <> sanitizeIdent bTy
              fRepr = case Map.lookup (bMod <> "_" <> bCtor) aritiesMap >>= \cTy -> Array.index (extractAllArgTypes cTy) fIdx of
                Just fTy -> codegenExprTypeWithValueEnums valueEnums modNameStr false fTy
                Nothing -> ""
              mbBRef =
                if Set.member bNm reuseContext.borrowedAdtVars then Just bNm
                else if Set.member bNm reuseContext.borrowedRcAdtVars then Just ("(" <> bNm <> ").as_ref()")
                else if codegenExprTypeWithValueEnums valueEnums modNameStr false (fromMaybe Any (Map.lookup bNm bound)) == "std::rc::Rc<" <> bEnum <> ">" then Just ("(" <> bNm <> ").as_ref()")
                else Nothing
          in case mbBRef of
            Just bRef | not (bMod == "Data_Map_Internal" && sanitizeIdent bTy == "Map") && (fRepr == "crate::UnknownType" || fRepr == "purust_core::Value") ->
              let matchPats = String.joinWith ", " (map (\idx -> if idx == fIdx then "ref __bf" else "_") (Array.range 0 fIdx)) <> ", .."
              in "{ match " <> bRef <> " { " <> bEnum <> "::" <> bCtor <> "(" <> matchPats <> ") => __bf, _ => unreachable!() } }"
            _ -> fallback
      NeutralExpr (Accessor rec (GetProp field))
        | Just rNm <- localVarName rec
        , Just dr <- Map.lookup rNm reuseContext.directRecPtrVars
        , Set.member field dr.fieldSet
        , isNothing (lookupRecordFieldKind reuseContext.typedRecordLayouts dr.structName field)
        , isNothing (lookupRecordRefFieldKind reuseContext.typedRecordLayouts dr.structName field) ->
          dr.ptrVar <> "." <> recordFieldIdent renames field <> ".as_ref().unwrap()"
      _ -> fallback

emitDirectRecArg
  :: BorrowArgEnv
  -> Int
  -> String
  -> NeutralExpr
  -> Set.Set String
  -> { preamble :: String, expr :: String }
emitDirectRecArg env@{ emitExpr, renames, valueEnums, modNameStr, allZeroArity, reuseContext, argBaseCtx, mbLoop, aritiesMap, globalClassFields, bound } idx structName arg argAlive =
  case localVarName arg >>= flip Map.lookup reuseContext.directRecPtrVars of
    Just dr | dr.structName == structName -> { preamble: "", expr: dr.ptrVar }
    _ -> case stripCodegenWrappers arg of
      NeutralExpr (Accessor rec (GetProp field))
        | Just rNm <- localVarName rec
        , Just dr <- Map.lookup rNm reuseContext.directRecPtrVars
        , Set.member field dr.fieldSet ->
            case lookupRecordFieldKind reuseContext.typedRecordLayouts dr.structName field, lookupRecordRefFieldKind reuseContext.typedRecordLayouts dr.structName field of
              Just (FieldRecord childSn _ _), _ | childSn == structName ->
                { preamble: "", expr: "&(" <> dr.ptrVar <> "." <> recordFieldIdent renames field <> ")" }
              Nothing, Just (FieldBoxedRecord childSn) | childSn == structName ->
                { preamble: "", expr: dr.ptrVar <> "." <> recordFieldIdent renames field <> ".as_deref().unwrap()" }
              _, _ -> fallbackDirect
      _ -> fallbackDirect
  where
  isDirectProducer (NeutralExpr syn) = case syn of
    Typed _ inner -> isDirectProducer inner
    Syn.TypeApp inner _ -> isDirectProducer inner
    Lit (LitRecord _) -> true
    Update base _ -> case localVarName base >>= flip Map.lookup reuseContext.directRecPtrVars of
      Just dr -> dr.structName == structName
      Nothing -> false
    Let _ _ _ b -> isDirectProducer b
    Branch bs fb -> isDirectProducer fb && Array.all (\(Pair _ arm) -> isDirectProducer arm) (NonEmptyArray.toArray bs)
    App fn args -> isDirectCall fn (NonEmptyArray.toArray args)
    UncurriedApp fn args -> isDirectCall fn args
    _ -> false
  isDirectCall fn args = case directCallName modNameStr fn >>= flip Map.lookup reuseContext.flatRecFns of
    Just spec ->
      spec.retStruct == Just structName
        && Array.length args == spec.arity
        && Array.all (\p ->
             if p.kind /= "slice" then true
             else case Array.index args p.idx >>= localVarName >>= flip Map.lookup reuseContext.flatRecSliceVars of
               Just fr -> fr.structName == p.structName
               Nothing -> false
           ) spec.params
    Nothing -> case localVarName fn >>= flip Map.lookup reuseContext.localDirectFns of
      Just lf -> lf.unboxedRet == Just (UnboxedClosedRecord structName) && Array.length args == Array.length lf.paramTypes
      Nothing -> case localVarName fn >>= flip Map.lookup reuseContext.unboxedLocalRecs of
        Just (UnboxedClosedRecord sn) -> sn == structName
        _ -> false
  fallbackDirect =
    if isDirectProducer arg then
      { preamble: ""
      , expr: "&(" <> emitExpr renames valueEnums modNameStr allZeroArity (argBaseCtx { targetUnboxedRet = Just (UnboxedClosedRecord structName) }) (argLoopContext mbLoop) aritiesMap globalClassFields bound argAlive false arg <> ")"
      }
    else
      let tag = "__dr_" <> show idx
          mbDirectValRef = case localVarName arg of
            Just nm | Set.member nm reuseContext.borrowedRefValVars -> Just nm
            Just nm
              | safeToBorrowLocalRoot env argAlive nm
              , not (Set.member nm reuseContext.borrowedAdtVars)
              , not (Set.member nm reuseContext.borrowedRcAdtVars)
              , not (Set.member nm reuseContext.borrowedStrVars)
              , not (Set.member nm reuseContext.stackStrVars)
              , not (Set.member nm reuseContext.borrowedFuncVars)
              , not (Map.member nm reuseContext.unboxedVars)
              , not (Map.member nm reuseContext.unboxedRecStateVars)
              , not (Map.member nm reuseContext.directRecPtrVars)
              , not (Map.member nm reuseContext.scalarizedRecExitVars)
              , not (Map.member nm reuseContext.deferredDirectEffVars)
              , not (Map.member nm reuseContext.hoParamVars)
              , not (Map.member nm reuseContext.snocVecParams)
              , not (Map.member nm reuseContext.snocStrParams)
              , not (Map.member nm reuseContext.worklistTupleParams)
              , not (Map.member nm reuseContext.linearLoopMaps)
              , not (Map.member nm reuseContext.stackListParams)
              , not (Map.member nm reuseContext.borrowedTupleVars)
              , not (Map.member nm reuseContext.downcastAdtVars)
              , codegenExprTypeWithValueEnums valueEnums modNameStr false (fromMaybe Any (Map.lookup nm bound)) == "crate::UnknownType" ->
                Just ("&" <> nm)
            _ -> case stripCodegenWrappers arg of
              NeutralExpr (Accessor rec (GetProp field))
                | Just rNm <- localVarName rec
                , Just dr <- Map.lookup rNm reuseContext.directRecPtrVars
                , Set.member field dr.fieldSet
                , isNothing (lookupRecordFieldKind reuseContext.typedRecordLayouts dr.structName field)
                , isNothing (lookupRecordRefFieldKind reuseContext.typedRecordLayouts dr.structName field) ->
                  Just (dr.ptrVar <> "." <> recordFieldIdent renames field <> ".as_ref().unwrap()")
              _ -> Nothing
          Tuple valBind srcRef = case mbDirectValRef of
            Just r -> Tuple "" r
            Nothing ->
              let valAlive = Set.union env.alive (Set.union argAlive (Array.foldl Set.union Set.empty (Array.take idx env.argsFree)))
                  raw = emitExpr renames valueEnums modNameStr allZeroArity argBaseCtx (argLoopContext mbLoop) aritiesMap globalClassFields bound valAlive false arg
                  argTy = inferTypeExpr modNameStr aritiesMap globalClassFields bound arg
              in Tuple ("let " <> tag <> "_v: crate::UnknownType = " <> boxUnbox renames valueEnums globalClassFields modNameStr Any argTy raw <> "; ") ("&" <> tag <> "_v")
          fbBind =
            "let " <> tag <> "_fb: std::option::Option<std::boxed::Box<purust_core::" <> structName <> ">>; "
              <> "let " <> tag <> "_r: &purust_core::" <> structName <> " = if let std::option::Option::Some(__rr) = purust_core::" <> structName <> "::borrow_from_value(" <> srcRef <> ") { __rr } else { " <> tag <> "_fb = std::option::Option::Some((*(" <> srcRef <> ")).clone().__purust_materialize_" <> structName <> "()); " <> tag <> "_fb.as_deref().unwrap() }; "
      in { preamble: valBind <> fbBind, expr: tag <> "_r" }

useAdtBorrowAtCall :: BorrowArgEnv -> Boolean -> { paramIdx :: Int, adtRepr :: String, innerAdt :: String, rcBorrow :: Boolean } -> Int -> Boolean
useAdtBorrowAtCall { reuseContext, alive, argsArray, argsFree } isTreeRewriter ab idx =
  if not ab.rcBorrow || not isTreeRewriter then true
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

directPborrowArg :: BorrowArgEnv -> String -> Int -> NeutralExpr -> Maybe String
directPborrowArg env@{ renames, valueEnums, modNameStr, reuseContext, aritiesMap, bound, alive, argsArray, argsFree } fullName i argExpr = do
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
      NeutralExpr (Accessor base (GetCtorField (Qualified mbMod _) _ (ProperName bTy) (Ident bCn) _ fIdx)) -> do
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
      _ -> Nothing

tryEmitStringIntoCall
  :: BorrowArgEnv
  -> String
  -> String
  -> Maybe String
tryEmitStringIntoCall env@{ emitExpr, renames, valueEnums, modNameStr, allZeroArity, reuseContext, argBaseCtx, mbLoop, aritiesMap, globalClassFields, bound, alive, calleeDefArgs, argsArray, argsFree } outExpr calleeName =
  case Map.lookup calleeName reuseContext.stringIntoFns of
    Nothing -> Nothing
    Just (spec :: StringIntoSpec)
      | Array.length argsArray /= spec.arity -> Nothing
      | otherwise ->
          let asciiSet = Set.fromFoldable spec.asciiIdxs
              emitArg i argExpr =
                let argAlive = Set.union alive (Array.foldl Set.union Set.empty (Array.drop (i + 1) argsFree))
                    pTy = fromMaybe Any (Array.index calleeDefArgs i)
                    isStrB = case spec.strBorrow of
                      Just sIdxs -> Set.member i sIdxs
                      Nothing -> false
                    isAdtB = case spec.adtBorrow of
                      Just ab -> i == ab.paramIdx
                      Nothing -> false
                in if isStrB then
                     if Set.member i asciiSet then
                       case stripCodegenWrappers argExpr of
                         NeutralExpr (Lit (LitString s)) ->
                           let lit = rustStrLiteral s
                           in { bind: "", arg: lit, ascii: Just (lit <> ".is_ascii()") }
                         _ -> case localVarName argExpr of
                           Just nm | Set.member nm reuseContext.borrowedStrVars ->
                             { bind: "", arg: nm, ascii: Just (fromMaybe (nm <> ".is_ascii()") (Map.lookup nm reuseContext.knownAsciiStrVars)) }
                           Just nm | Set.member nm reuseContext.stackStrVars ->
                             { bind: "", arg: nm <> ".as_str()", ascii: Just (nm <> ".as_str().is_ascii()") }
                           Just nm | not (Map.member nm reuseContext.unboxedVars) && map unwrapType (Map.lookup nm bound) == Just String ->
                             { bind: "", arg: nm <> ".as_str()", ascii: Just (fromMaybe (nm <> ".is_ascii()") (Map.lookup nm reuseContext.knownAsciiStrVars)) }
                           Just nm | not (Map.member nm reuseContext.unboxedVars) && (operandTypeOf env argExpr == "crate::UnknownType" || map (codegenExprTypeWithValueEnums valueEnums modNameStr false) (Map.lookup nm bound) == Just "crate::UnknownType") ->
                             let bVar = "__si_s_" <> show i
                             in { bind: "let " <> bVar <> ": &str = (" <> nm <> ").unwrap_string_ref(); ", arg: bVar, ascii: Just (bVar <> ".is_ascii()") }
                           _ ->
                             let isCtorLive = case stripCodegenWrappers argExpr of
                                   NeutralExpr (Accessor base (GetCtorField _ _ _ _ _ _)) -> case localVarName base of
                                     Just bNm -> not (Map.member bNm reuseContext.unboxedVars) && not (Map.member bNm reuseContext.stackListParams)
                                     Nothing -> false
                                   _ -> false
                             in if isCtorLive then
                                  let bVar = "__si_s_" <> show i
                                      borrowed = emitBorrowedStrArg env true argExpr argAlive
                                  in { bind: "let " <> bVar <> ": &str = " <> borrowed <> "; ", arg: bVar, ascii: Just (bVar <> ".is_ascii()") }
                                else
                                  let raw = emitExpr renames valueEnums modNameStr allZeroArity argBaseCtx (argLoopContext mbLoop) aritiesMap globalClassFields bound argAlive false argExpr
                                      ty = inferTypeExpr modNameStr aritiesMap globalClassFields bound argExpr
                                      sOwned = boxUnbox renames valueEnums globalClassFields modNameStr String ty raw
                                      oVar = "__si_own_" <> show i
                                  in { bind: "let " <> oVar <> ": purust_core::PursString = " <> sOwned <> "; ", arg: oVar <> ".as_str()", ascii: Just (oVar <> ".is_ascii_fast()") }
                     else
                       { bind: "", arg: emitBorrowedStrArg env true argExpr argAlive, ascii: Nothing }
                   else if isAdtB then case spec.adtBorrow of
                     Just ab ->
                       let adtCode = emitBorrowedAdtArg env { paramIdx: ab.paramIdx, adtRepr: ab.adtRepr, innerAdt: ab.innerAdt, rcBorrow: false } argExpr argAlive
                       in { bind: "", arg: adtCode, ascii: Nothing }
                     Nothing -> { bind: "", arg: "", ascii: Nothing }
                   else
                     let raw = emitExpr renames valueEnums modNameStr allZeroArity argBaseCtx (argLoopContext mbLoop) aritiesMap globalClassFields bound argAlive false argExpr
                         ty = inferTypeExpr modNameStr aritiesMap globalClassFields bound argExpr
                     in { bind: "", arg: boxUnbox renames valueEnums globalClassFields modNameStr pTy ty raw, ascii: Nothing }
              parts = Array.mapWithIndex emitArg argsArray
              binds = String.joinWith "" (map _.bind parts)
              callArgs = map _.arg parts <> Array.mapMaybe (\idx -> Array.index parts idx >>= _.ascii) spec.asciiIdxs
              callStmt = calleeName <> "__into(" <> String.joinWith ", " (Array.snoc callArgs outExpr) <> ");"
          in Just (if binds == "" then callStmt else "{ " <> binds <> callStmt <> " }")
