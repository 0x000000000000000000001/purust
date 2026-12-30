-- | Local variable, literal (scalar/array/record with dead-cell reuse), variable, index, and effect-closure emission.
module Purust.CodeGen.Expr.LocalLitEmit
  ( module EffectClosureEmit
  , emitAccessorIndexArm
  , emitVarArm
  , emitLocalArm
  , emitLitArm
  ) where

import Prelude
import Control.Alternative (guard)
import Data.Array as Array
import Data.Char as Char
import Data.List as List
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe, isNothing)
import Data.Set as Set
import Data.String as String
import Data.String.CodeUnits as SCU
import Data.String.Pattern (Pattern(..), Replacement(..))
import Data.Traversable (traverse)
import Data.Tuple (Tuple(..))
import PureScript.Backend.Optimizer.CoreFn (ExprType(..), Ident(..), Literal(..), ModuleName(..), Prop(..), ProperName(..), Qualified(..))
import PureScript.Backend.Optimizer.Semantics (NeutralExpr(..))
import PureScript.Backend.Optimizer.Syntax (BackendAccessor(..), BackendSyntax(..), Level)
import PureScript.Backend.Optimizer.Syntax as Syn
import Purust.Analysis.RecordLayouts (RecordFieldKind(..), RecordRefFieldKind(..), fieldKindExprType, fieldKindStoreExpr, isFlatArrayRecord, isInlineCopyRecord, lookupRecordFieldKind, lookupRecordRefFieldKind, matchesTargetRecordStruct, refFieldStoreFromValue, resolveSpecializedRecordStruct)
import Purust.CodeGen.Ir.Analysis (activeInt32Vars, argLoopContext, copyScalarType)
import Purust.CodeGen.Ir.Core (allDirectRecPropsValid, boxedTyForUnboxed, inferTypeExpr, shadowReuseVars, unboxRet, viewSliceOf)
import Purust.CodeGen.Expr.ArrayBorrow (emitCtorFieldArrayBorrow)
import Purust.CodeGen.Expr.Helpers (mkExprHelpers)
import Purust.CodeGen.EnumFields (EnumFieldKind(..), lookupEnumFieldKindCtx)
import Purust.CodeGen.Expr.EffectClosureEmit (emitEffectClosure) as EffectClosureEmit
import Purust.CodeGen.Ir.Simplify (collectPropBases, mkDeadRecPlan, setupDeadRec)
import Purust.CodeGen.Loop.Analysis (borrowedReadVars, convertUnboxedRet, onlyBorrowedRefPropUses)
import Purust.CodeGen.Prelude (maxNativeFunctionArity)
import Purust.CodeGen.ReuseContextOps (borrowValueLocalExpr, canBorrowLocalExpr, intSliceGetExpr, isDirectValueLocal)
import Purust.CodeGen.TypeRepr (boundNames, boxUnbox, boxUnboxedRet, closedRecordStruct, codegenExprTypeWithValueEnums, emitRecordFieldMut, extractAllArgTypes, fieldBase, freeVariables, localIdentOf, localVarName, recordFieldIdent, recordStructName, sanitizeIdent, stArrElemType, stripCodegenWrappers, unboxedVarRustIdent, unwrapType)
import Purust.CodeGen.TypeRepr.Render (isFloat32Type)
import Purust.CodeGen.Types (ArrayPushTarget(..), ExprCtx, LinearLoopMapKind(..), STArrElemKind(..), UnboxedRetKind(..))
import Purust.Opt.UnboxedRecState (withMovableRecStateVars)
import Purust.Utf16 (rustCharLiteral, rustStrLiteral)

emitAccessorIndexArm :: ExprCtx -> NeutralExpr -> Int -> String
emitAccessorIndexArm ctx@{ emitExpr, renames, valueEnums, currentMod, allZeroArity, reuseContext, mbLoop, aritiesMap, globalClassFields, bound, alive } base index =
  let baseTy = inferTypeExpr currentMod aritiesMap globalClassFields bound base
      idxStr = show index
      getMethod = case unwrapType baseTy of
        Array Int -> "array_get_int"
        Array Number -> "array_get_number"
        Array elT | isFloat32Type elT -> "array_get_float32"
        _ -> "array_get"
      unboxValElem elRef = case unwrapType baseTy of
        Array Int -> "match " <> elRef <> " { purust_core::Value::Int(__n) => *__n, __v => __v.unwrap_int_slow() }"
        Array Number -> "match " <> elRef <> " { purust_core::Value::Number(__n) => *__n, __v => __v.unwrap_number() }"
        Array elT | isFloat32Type elT -> "match " <> elRef <> " { purust_core::Value::Float32(__n) => *__n, __v => __v.unwrap_float32() }"
        _ -> "(" <> elRef <> ").clone()"
      fallbackRead _ = case stripCodegenWrappers base of
        NeutralExpr (Accessor recBase (GetProp k))
          | Just bNm <- localVarName recBase
          , Just (UnboxedRecord fs) <- Map.lookup bNm reuseContext.unboxedVars
          , Just fIdx <- Array.findIndex (\(Tuple fk _) -> fk == k) fs
          , Just (Tuple _ Any) <- Array.index fs fIdx ->
              "((" <> bNm <> "." <> show fIdx <> ")." <> getMethod <> "(" <> idxStr <> "))"
        NeutralExpr (Accessor recBase (GetProp k))
          | Just bNm <- localVarName recBase
          , Just dr <- Map.lookup bNm reuseContext.directRecPtrVars
          , Set.member k dr.fieldSet
          , isNothing (lookupRecordFieldKind reuseContext.typedRecordLayouts dr.structName k)
          , lookupRecordRefFieldKind reuseContext.typedRecordLayouts dr.structName k == Just FieldBoxedArray ->
              unboxValElem ("&" <> dr.ptrVar <> "." <> recordFieldIdent renames k <> ".as_deref().expect(\"Array index out of bounds\")[" <> idxStr <> "]")
        NeutralExpr (Accessor recBase (GetProp k))
          | Just bNm <- localVarName recBase
          , Just dr <- Map.lookup bNm reuseContext.directRecPtrVars
          , Set.member k dr.fieldSet
          , isNothing (lookupRecordFieldKind reuseContext.typedRecordLayouts dr.structName k)
          , isNothing (lookupRecordRefFieldKind reuseContext.typedRecordLayouts dr.structName k) ->
              "(" <> dr.ptrVar <> "." <> recordFieldIdent renames k <> ".as_ref().unwrap()." <> getMethod <> "(" <> idxStr <> "))"
        NeutralExpr (Accessor recBase (GetProp k))
          | Just bNm <- localVarName recBase
          , isDirectValueLocal reuseContext bNm
          , recBaseTy <- inferTypeExpr currentMod aritiesMap globalClassFields bound recBase
          , codegenExprTypeWithValueEnums valueEnums currentMod false recBaseTy == "crate::UnknownType"
          , Just rec <- closedRecordStruct reuseContext.typedRecordLayouts renames reuseContext.knownRecordShapes recBaseTy
          , Set.member k rec.fieldSet
          , isNothing (lookupRecordFieldKind reuseContext.typedRecordLayouts rec.structName k)
          , lookupRecordRefFieldKind reuseContext.typedRecordLayouts rec.structName k == Just FieldBoxedArray ->
              let refE = borrowValueLocalExpr reuseContext bNm
              in "({ let __rb = " <> refE <> "; if let std::option::Option::Some(__rr) = purust_core::" <> rec.structName <> "::borrow_from_value(__rb) { " <> unboxValElem ("&__rr." <> recordFieldIdent renames k <> ".as_deref().expect(\"Array index out of bounds\")[" <> idxStr <> "]") <> " } else { __rb.__purust_dyn_borrow_slow(" <> show k <> ")." <> getMethod <> "(" <> idxStr <> ") } })"
        NeutralExpr (Accessor recBase (GetProp k))
          | Just bNm <- localVarName recBase
          , isDirectValueLocal reuseContext bNm
          , recBaseTy <- inferTypeExpr currentMod aritiesMap globalClassFields bound recBase
          , codegenExprTypeWithValueEnums valueEnums currentMod false recBaseTy == "crate::UnknownType"
          , Just rec <- closedRecordStruct reuseContext.typedRecordLayouts renames reuseContext.knownRecordShapes recBaseTy
          , Set.member k rec.fieldSet
          , isNothing (lookupRecordFieldKind reuseContext.typedRecordLayouts rec.structName k)
          , isNothing (lookupRecordRefFieldKind reuseContext.typedRecordLayouts rec.structName k) ->
              let refE = borrowValueLocalExpr reuseContext bNm
              in "({ let __rb = " <> refE <> "; if let std::option::Option::Some(__rr) = purust_core::" <> rec.structName <> "::borrow_from_value(__rb) { __rr." <> recordFieldIdent renames k <> ".as_ref().unwrap()." <> getMethod <> "(" <> idxStr <> ") } else { __rb.__purust_dyn_borrow_slow(" <> show k <> ")." <> getMethod <> "(" <> idxStr <> ") } })"
        NeutralExpr (Accessor adtBase (GetCtorField (Qualified mbMod1 _) _ (ProperName tyNameStr) (Ident ctorName) _ fieldIdx))
          | index >= 0
          , modName <- case mbMod1 of
              Just (ModuleName mn) -> String.replaceAll (Pattern ".") (Replacement "_") mn
              Nothing -> currentMod
          , isNothing (localVarName adtBase >>= flip Map.lookup reuseContext.stackListParams)
          , isNothing (localVarName adtBase >>= flip Map.lookup reuseContext.unboxedVars)
          , isNothing (localVarName adtBase >>= flip Map.lookup reuseContext.borrowedTupleVars)
          , lookupEnumFieldKindCtx reuseContext renames valueEnums aritiesMap globalClassFields modName tyNameStr ctorName fieldIdx == EnumFieldBoxedArray ->
              let { emitBorrowedAdt } = mkExprHelpers ctx
                  enumName = if modName == currentMod then "crate::" <> sanitizeIdent tyNameStr else "Purs_" <> modName <> "::" <> sanitizeIdent tyNameStr
                  cName = sanitizeIdent ctorName
                  matchArgs = String.joinWith ", " (map (\i -> if i == fieldIdx then "ref __ab_opt" else "_") (Array.range 0 fieldIdx)) <> ", .."
              in emitBorrowedAdt adtBase modName tyNameStr enumName alive (\refExpr ->
                   "{ match " <> refExpr <> " { " <> enumName <> "::" <> cName <> "(" <> matchArgs <> ") => " <> unboxValElem ("&__ab_opt.as_deref().expect(\"Array index out of bounds\")[" <> idxStr <> "]") <> ", _ => unreachable!() } }")
        _ -> case emitCtorFieldArrayBorrow ctx base (\arrRef -> "(" <> arrRef <> ")." <> getMethod <> "(" <> idxStr <> ")") of
          Just borrowed -> borrowed
          Nothing -> case localVarName base of
            Just bNm
              | isDirectValueLocal reuseContext bNm
              , codegenExprTypeWithValueEnums valueEnums currentMod false baseTy == "crate::UnknownType" ->
                  "(" <> bNm <> ")." <> getMethod <> "(" <> idxStr <> ")"
            _ ->
              let baseAlive = if canBorrowLocalExpr reuseContext base then Set.difference alive (borrowedReadVars base) else alive
                  baseCode = emitExpr renames valueEnums currentMod allZeroArity reuseContext (argLoopContext mbLoop) aritiesMap globalClassFields bound baseAlive false base
              in "(" <> boxUnbox renames valueEnums globalClassFields currentMod Any baseTy baseCode <> ")." <> getMethod <> "(" <> idxStr <> ")"
  in case viewSliceOf mbLoop base of
    Just view | index >= 0 ->
      if view.int32 then "(" <> view.arg <> "[" <> idxStr <> "] as i64)"
      else if not view.boxed then view.arg <> "[" <> idxStr <> "]"
      else unboxValElem ("&" <> view.arg <> "[" <> idxStr <> "]")
    _ | index >= 0 -> case localVarName base >>= \nm -> map (Tuple nm) (Map.lookup nm reuseContext.intArraySliceVars) of
      Just (Tuple nm sliceVar) -> intSliceGetExpr reuseContext nm sliceVar idxStr
      Nothing -> case localVarName base >>= flip Map.lookup reuseContext.numArraySliceVars of
        Just sliceVar -> sliceVar <> "[" <> idxStr <> "]"
        Nothing -> case localVarName base >>= flip Map.lookup reuseContext.f32ArraySliceVars of
          Just sliceVar -> sliceVar <> "[" <> idxStr <> "]"
          Nothing -> case Tuple (localVarName base >>= flip Map.lookup reuseContext.flatRecSliceVars) (localVarName base >>= flip Map.lookup reuseContext.boxedArraySliceVars) of
            Tuple (Just fr) _ -> "purust_core::" <> fr.structName <> "::into_value(" <> fr.sliceVar <> "[" <> idxStr <> "].clone())"
            Tuple Nothing (Just sliceVar) -> unboxValElem ("&" <> sliceVar <> "[" <> idxStr <> "]")
            Tuple Nothing Nothing -> case localVarName base >>= flip Map.lookup reuseContext.borrowedFrozenSTArrs of
              Just fz ->
                let expectedOutTy = case unwrapType baseTy of
                      Array Int -> Int
                      Array Number -> Number
                      Array elT | isFloat32Type elT -> elT
                      _ -> Any
                    rawElem = case fz.elemKind of
                      STArrInt -> "(" <> fz.vecVar <> "[" <> idxStr <> "] as i64)"
                      STArrByte -> "(" <> fz.vecVar <> "[" <> idxStr <> "] as i64)"
                      STArrByteGuard -> fz.vecVar <> ".peek_partial(" <> idxStr <> ")"
                      STArrNumber -> fz.vecVar <> "[" <> idxStr <> "]"
                      STArrBool -> fz.vecVar <> "[" <> idxStr <> "]"
                      STArrAdt _ _ _ -> fz.vecVar <> "[" <> idxStr <> "].clone()"
                      STArrBoxed -> unboxValElem ("&" <> fz.vecVar <> "[" <> idxStr <> "]")
                in case fz.elemKind of
                  STArrBoxed -> rawElem
                  _ -> boxUnbox renames valueEnums globalClassFields currentMod expectedOutTy (stArrElemType fz.elemKind) rawElem
              Nothing -> fallbackRead unit
    _ -> fallbackRead unit

emitVarArm :: ExprCtx -> Qualified Ident -> String
emitVarArm { renames, valueEnums, currentMod, reuseContext, aritiesMap, globalClassFields, bound, alive, inEffectBlock, expr } (Qualified mbMod (Ident name)) =
  let
    modPrefix = case mbMod of
      Just (ModuleName mn) -> String.replaceAll (Pattern ".") (Replacement "_") mn <> "_"
      Nothing -> String.replaceAll (Pattern ".") (Replacement "_") currentMod <> "_"
    cleanNm = sanitizeIdent name
    fullName = modPrefix <> cleanNm
    key = if fullName == "main" then "main" else fullName
    expectedArgsLength = case Map.lookup key aritiesMap of
      Just ty -> Array.length (extractAllArgTypes ty)
      Nothing -> 0
    varCode =
      if inEffectBlock && fullName == "Data_Array_ST_new" then
        (if currentMod == "Data_Array_ST" then "crate::" else "Purs_Data_Array_ST::") <> "Data_Array_ST_new_now()"
      else if expectedArgsLength == 0 then
        fullName <> "()"
      else
        "purust_core::Func" <> show expectedArgsLength <> "::Static(" <> fullName <> ")"
    baseCode = if Set.member fullName alive then varCode <> ".clone()" else varCode
  in case reuseContext.targetUnboxedRet of
    Just (UnboxedAdt u) | modPrefix == u.modName <> "_", Just [] <- Map.lookup cleanNm u.ctors ->
      "crate::" <> u.tyName <> "::" <> cleanNm
    Just uk | fullName == "Data_Maybe_Nothing", (case uk of
      UnboxedMaybe _ -> true
      UnboxedMaybeRef -> true
      UnboxedMaybeStrRef -> true
      UnboxedMaybeAdtRef _ -> true
      _ -> false) -> "std::option::Option::None"
    Just tk ->
      let varTy = inferTypeExpr currentMod aritiesMap globalClassFields bound expr
      in unboxRet renames valueEnums globalClassFields currentMod tk (boxUnbox renames valueEnums globalClassFields currentMod (boxedTyForUnboxed tk) varTy baseCode)
    Nothing -> baseCode

emitLocalArm :: ExprCtx -> Maybe Ident -> Level -> String
emitLocalArm { renames, valueEnums, currentMod, reuseContext, mbLoop, aritiesMap, globalClassFields, bound, alive, inEffectBlock, expr } mbId lvl =
  let
    name = localIdentOf mbId lvl
    vExprFor f = if Set.member f.varName (activeInt32Vars reuseContext mbLoop) && unwrapType f.ty == Int then "(" <> f.varName <> " as i64)" else f.varName
    scalarTyOf ty = case unwrapType ty of
      Number -> Number
      Boolean -> Boolean
      _ -> Int
    localBase = case Map.lookup name reuseContext.lazySelfVars of
      Just mkSelfCall -> mkSelfCall
      Nothing -> case Map.lookup name reuseContext.localDirectFns of
        Just lInfo
          | not lInfo.isEffect
          , isNothing lInfo.unboxedRet
          , Map.isEmpty lInfo.directRecParams
          , Set.isEmpty lInfo.intSliceCaps
          , Set.isEmpty lInfo.numSliceCaps
          , Set.isEmpty lInfo.f32SliceCaps
          , Set.isEmpty lInfo.boxedSliceCaps
          , arity <- Array.length lInfo.paramTypes
          , arity > 0 && arity <= maxNativeFunctionArity ->
              if Array.null lInfo.captures then
                "purust_core::Func" <> show arity <> "::Static(" <> lInfo.fnName <> ")"
              else
                let capBinds = Array.mapWithIndex (\i c ->
                      "let mut __ldf_c_" <> show i <> " = " <>
                      (if Set.member c (activeInt32Vars reuseContext mbLoop) then "(" <> c <> " as i64)"
                       else if Set.member c reuseContext.borrowedStrVars then "purust_core::PursString::from_str_slice(" <> c <> ")"
                       else if Set.member c reuseContext.borrowedRefValVars || Set.member c reuseContext.borrowedFuncVars || Set.member c reuseContext.borrowedPursStrVars then "(*" <> c <> ").clone()"
                       else if Set.member c reuseContext.borrowedRcAdtVars then "std::rc::Rc::clone(" <> c <> ")"
                       else c <> ".clone()") <> ";") lInfo.captures
                    capPass = Array.mapWithIndex (\i c ->
                      if Set.member c lInfo.borrowedStrCaps then "__ldf_c_" <> show i <> ".as_str()"
                      else if Set.member c lInfo.borrowedRefCaps || Set.member c lInfo.borrowedRcCaps || Set.member c lInfo.borrowedFuncCaps then "&__ldf_c_" <> show i
                      else "__ldf_c_" <> show i <> ".clone()"
                    ) lInfo.captures
                    pDecls = Array.mapWithIndex (\i ty -> "mut __ldf_p_" <> show i <> ": " <> codegenExprTypeWithValueEnums valueEnums currentMod false ty) lInfo.paramTypes
                    pArgs = Array.mapWithIndex (\i _ -> "__ldf_p_" <> show i) lInfo.paramTypes
                    retTyStr = codegenExprTypeWithValueEnums valueEnums currentMod true lInfo.retType
                in "{\n    " <> String.joinWith "\n    " capBinds <>
                   "\n    purust_core::Func" <> show arity <> "::Shared(std::rc::Rc::new(move |" <> String.joinWith ", " pDecls <> "| -> " <> retTyStr <> " {\n        " <>
                   lInfo.fnName <> "(" <> String.joinWith ", " (capPass <> pArgs) <> ")\n    }))\n}"
        _ -> scalarBase
    scalarBase = case Map.lookup name reuseContext.scalarizedRecExitVars of
      Just sr ->
        let baseExpr = if Set.member name alive then name <> ".clone()" else name
            mkVal f =
              let vExpr = vExprFor f
              in case unwrapType f.ty of
                Number -> "crate::mk_number(" <> vExpr <> ")"
                Boolean -> "crate::mk_bool(" <> vExpr <> ")"
                _ -> "crate::mk_int(" <> vExpr <> ")"
            slowSetters outVar = String.joinWith " " (map (\f -> outVar <> ".set_" <> fieldBase renames f.prop <> "(" <> mkVal f <> ");") sr.fields)
        in if Set.member name reuseContext.borrowedRefValVars then
          case sr.structName of
            Just sn ->
              let directSetters = String.joinWith " " (map (\f ->
                    emitRecordFieldMut (lookupRecordFieldKind reuseContext.typedRecordLayouts sn f.prop) "__nr" (recordFieldIdent renames f.prop) (scalarTyOf f.ty) (vExprFor f)
                  ) sr.fields)
              in "{ if " <> sr.dirtyVar <> " { if let std::option::Option::Some(__rr) = purust_core::" <> sn <> "::borrow_from_value(" <> name <> ") { let mut __nr = (*__rr).clone(); " <> directSetters <> " purust_core::" <> sn <> "::into_value(__nr) } else { let mut __tsr_out = (" <> name <> ").clone(); " <> slowSetters "__tsr_out" <> " __tsr_out } } else { purust_core::" <> sn <> "::clone_if_value(" <> name <> ").unwrap_or_else(|| (" <> name <> ").clone()) } }"
            Nothing -> "{ let mut __tsr_out = (*" <> name <> ").clone(); if " <> sr.dirtyVar <> " { " <> slowSetters "__tsr_out" <> " } __tsr_out }"
        else
          let updBlock = case sr.structName of
                Just sn ->
                  let fastSetters = String.joinWith " " (map (\f ->
                        emitRecordFieldMut (lookupRecordFieldKind reuseContext.typedRecordLayouts sn f.prop) "__rm" (recordFieldIdent renames f.prop) (scalarTyOf f.ty) (vExprFor f)
                      ) sr.fields)
                  in "if let std::option::Option::Some(__rm) = purust_core::" <> sn <> "::make_mut_in_value(&mut __tsr_out) { " <> fastSetters <> " } else { " <> slowSetters "__tsr_out" <> " }"
                Nothing -> slowSetters "__tsr_out"
          in "{ let mut __tsr_out = " <> baseExpr <> "; if " <> sr.dirtyVar <> " { " <> updBlock <> " } __tsr_out }"
      Nothing ->
        if Set.member name (activeInt32Vars reuseContext mbLoop) then "(" <> name <> " as i64)"
        else if Set.member name reuseContext.borrowedStrVars then "purust_core::PursString::from_str_slice(" <> name <> ")"
        else if Set.member name reuseContext.stackStrVars then
          if Set.member name alive || Set.member name reuseContext.stackStrAccParams then name <> ".to_purs_string()" else name <> ".into_purs_string()"
        else case Map.lookup name reuseContext.snocStrParams, Map.lookup name reuseContext.snocVecParams, Map.lookup name reuseContext.linearLoopMaps of
          Just vecVar, _, _ ->
            if reuseContext.targetUnboxedRet == Just UnboxedStrArray then vecVar else vecVar <> ".into_value()"
          Nothing, Just vecVar, _ -> case reuseContext.inPlaceCompact of
            Just ip | ip.svParam == name ->
              "{ " <> ip.vecVar <> ".truncate(" <> ip.writeVar <> "); *perceus_ptr::PerceusPtr::get_mut(&mut " <> ip.rcVar <> ").unwrap() = " <> ip.vecVar <> "; purust_core::Value::Array(" <> ip.rcVar <> ") }"
            _ -> "crate::mk_array(" <> vecVar <> ")"
          Nothing, Nothing, Just lm | lm.kind == LinearStringMap -> lm.varName <> ".into_map()"
          Nothing, Nothing, Just lm | lm.kind == LinearStringIntMap -> lm.varName <> ".into_map_int()"
          _, _, _ -> case reuseContext.activeArena of
            Just ar | Set.member name ar.localArenaVars -> name
            Just ar | Set.member name ar.rcInParams -> name <> ".__purust_to_arena(" <> ar.arenaVar <> ")"
            _ ->
              if Set.member name reuseContext.borrowedRcAdtVars then "std::rc::Rc::clone(" <> name <> ")"
              else if Set.member name reuseContext.borrowedRefValVars || Set.member name reuseContext.borrowedFuncVars || Set.member name reuseContext.borrowedPursStrVars then "(*" <> name <> ").clone()"
              else case Map.lookup name reuseContext.directRecPtrVars, Map.lookup name reuseContext.deferredDirectEffVars of
                Just dr, _ -> case Map.lookup name reuseContext.ownedDirectRecVars of
                  Just ov | not (Set.member name alive) -> "purust_core::" <> dr.structName <> "::into_value(" <> ov <> ")"
                  _ -> "purust_core::" <> dr.structName <> "::into_value((*(" <> dr.ptrVar <> ")).clone())"
                Nothing, Just d | inEffectBlock ->
                  let argPass =
                        if d.arity == 0 then ""
                        else if d.arity == 1 then (if Set.member name alive then name <> ".clone()" else name)
                        else String.joinWith ", " (Array.mapWithIndex (\i _ -> name <> "." <> show i <> (if Set.member name alive then ".clone()" else "")) (Array.replicate d.arity unit))
                  in d.effName <> "(" <> argPass <> ")"
                _, _ -> case Map.lookup name reuseContext.hoParamVars of
                  Just sig ->
                    let rawHo = if Set.member name alive then name <> ".clone()" else name
                        isI32Ho = not sig.isBorrowedDyn && Array.all (\t -> unwrapType t == Int) sig.argTys && unwrapType sig.retTy == Int
                    in if isI32Ho then
                      let ar = Array.length sig.argTys
                          pNames = Array.mapWithIndex (\i _ -> "__ho_w_" <> show i) sig.argTys
                          pDecls = String.joinWith ", " (map (\p -> "mut " <> p <> ": i64") pNames)
                          pCalls = String.joinWith ", " (map (\p -> "(" <> p <> ") as i32") pNames)
                      in "purust_core::Func" <> show ar <> "::Shared(std::rc::Rc::new({ let __ho_wf = " <> rawHo <> "; move |" <> pDecls <> "| -> i64 { ((__ho_wf)(" <> pCalls <> ")) as i64 } }))"
                    else "purust_core::Func" <> show (Array.length sig.argTys) <> "::Shared(std::rc::Rc::new(" <> rawHo <> "))"
                  Nothing ->
                    if Set.member name alive
                      || Map.member name reuseContext.intArraySliceVars
                      || Map.member name reuseContext.asciiStrByteSliceVars
                      || Map.member name reuseContext.numArraySliceVars
                      || Map.member name reuseContext.f32ArraySliceVars
                      || Map.member name reuseContext.boxedArraySliceVars
                      || Map.member name reuseContext.flatRecSliceVars
                      || Map.member name reuseContext.adtArraySliceVars
                    then name <> ".clone()"
                    else name
  in case Map.lookup name reuseContext.unboxedRecStateVars, reuseContext.targetUnboxedRet of
    Just rs, Just (UnboxedRecord fs) | Array.length fs == Array.length rs.fields && Array.all (\(Tuple (Tuple k _) f) -> k == f.prop) (Array.zip fs rs.fields) ->
      "(" <> String.joinWith ", " (map (\f -> if Set.member name alive && not (copyScalarType valueEnums currentMod f.ty) then f.varName <> ".clone()" else f.varName) rs.fields) <> ")"
    Just rs, Nothing ->
      let stateFs = map (\f -> Tuple f.prop f.ty) rs.fields
          tupE = "(" <> String.joinWith ", " (map (\f -> if Set.member name alive && not (copyScalarType valueEnums currentMod f.ty) then f.varName <> ".clone()" else f.varName) rs.fields) <> ")"
      in boxUnboxedRet reuseContext.typedRecordLayouts renames valueEnums globalClassFields currentMod (UnboxedRecord stateFs) tupE
    _, _ -> case Map.lookup name reuseContext.unboxedVars, reuseContext.targetUnboxedRet of
      Just vk, Just tk ->
        let vIdent = unboxedVarRustIdent name vk
            raw = if Set.member name alive then vIdent <> ".clone()" else vIdent
        in convertUnboxedRet reuseContext.typedRecordLayouts renames valueEnums globalClassFields currentMod vk tk raw
      Just vk, Nothing ->
        let vIdent = unboxedVarRustIdent name vk
            raw = if Set.member name alive then vIdent <> ".clone()" else vIdent
            boxed = boxUnboxedRet reuseContext.typedRecordLayouts renames valueEnums globalClassFields currentMod vk raw
            localTy = fromMaybe Any (Map.lookup name bound)
        in boxUnbox renames valueEnums globalClassFields currentMod localTy (boxedTyForUnboxed vk) boxed
      Nothing, Just tk ->
        if tk == UnboxedStrArray && Map.member name reuseContext.snocStrParams then
          case reuseContext.fusedInlineStr of
            Just fis | fis.accParam == name ->
              "{ __fia_out.finish_inline(__fia_blen as u8, __fia_ends, __fia_cnt as u8); __fia_out }"
            _ -> localBase
        else case Map.lookup name reuseContext.scalarizedRecExitVars, tk of
          Just sr, UnboxedScalarDelta _ ->
            let vals = map vExprFor sr.fields
            in case vals of
              [ v ] -> v
              _ -> "(" <> String.joinWith ", " vals <> ")"
          Just sr, UnboxedClosedRecord sn | sr.structName == Just sn ->
            let directSetters = String.joinWith " " (map (\f ->
                  emitRecordFieldMut (lookupRecordFieldKind reuseContext.typedRecordLayouts sn f.prop) "__nr" (recordFieldIdent renames f.prop) (scalarTyOf f.ty) (vExprFor f)
                ) sr.fields)
                derefP = if Set.member name reuseContext.borrowedRefValVars then name else "&" <> name
            in "{ let mut __nr = if let std::option::Option::Some(__rr) = purust_core::" <> sn <> "::borrow_from_value(" <> derefP <> ") { (*__rr).clone() } else { *(" <> derefP <> ").clone().__purust_materialize_" <> sn <> "() }; if " <> sr.dirtyVar <> " { " <> directSetters <> " } __nr }"
          _, _ -> case Map.lookup name reuseContext.directRecPtrVars, tk of
            Just dr, UnboxedClosedRecord sn | dr.structName == sn ->
              case Map.lookup name reuseContext.ownedDirectRecVars of
                Just ov | not (Set.member name alive) -> ov
                _ -> "(*(" <> dr.ptrVar <> ")).clone()"
            _, _ ->
              let localTy = inferTypeExpr currentMod aritiesMap globalClassFields bound expr
              in unboxRet renames valueEnums globalClassFields currentMod tk (boxUnbox renames valueEnums globalClassFields currentMod (boxedTyForUnboxed tk) localTy localBase)
      Nothing, Nothing -> localBase

emitLitArm :: ExprCtx -> Literal NeutralExpr -> String
emitLitArm ctx lit = case lit of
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
  LitString s ->
    let isAscii = Array.all (\c -> Char.toCharCode c < 128) (SCU.toCharArray s)
        n = SCU.length s
        strLit = rustStrLiteral s
    in if isAscii && n <= 15 then "const { purust_core::PursString::from_static_inline_ascii(" <> strLit <> ") }"
       else if isAscii && n <= 1073741823 then "purust_core::PursString::from_static_ref_ascii(" <> strLit <> ")"
       else "purust_core::PursString::from_static(" <> strLit <> ")"
  LitChar c -> rustCharLiteral c
  LitBoolean b -> if b then "true" else "false"
  LitArray arr -> emitLitArray ctx arr
  LitRecord props -> emitLitRecord ctx props

emitLitArray :: ExprCtx -> Array NeutralExpr -> String
emitLitArray { emitExpr, renames, valueEnums, currentMod, allZeroArity, reuseContext, boxCtx, aritiesMap, globalClassFields, bound, alive } arr =
  case reuseContext.targetArrayPush of
    Just target ->
      if Array.null arr then "{}"
      else
        let pushes = Array.mapWithIndex (\i a ->
              let subsequent = Array.drop (i + 1) arr
                  aliveForA = Set.union alive (Array.foldl Set.union Set.empty (map freeVariables subsequent))
              in case target of
                PushVec pushVec ->
                  let aCode = emitExpr renames valueEnums currentMod allZeroArity boxCtx Nothing aritiesMap globalClassFields bound aliveForA false a
                      aTy = inferTypeExpr currentMod aritiesMap globalClassFields bound a
                  in pushVec <> ".push(" <> boxUnbox renames valueEnums globalClassFields currentMod Any aTy aCode <> ");"
                PushFlatRec pushVec sn ->
                  let recCtx = boxCtx { targetUnboxedRet = Just (UnboxedClosedRecord sn) }
                      aCode = emitExpr renames valueEnums currentMod allZeroArity recCtx Nothing aritiesMap globalClassFields bound aliveForA false a
                  in pushVec <> ".push(" <> aCode <> ");"
                PushFlatRecStack bufVar idxVar sn cap ->
                  let recCtx = boxCtx { targetUnboxedRet = Just (UnboxedClosedRecord sn) }
                      aCode = emitExpr renames valueEnums currentMod allZeroArity recCtx Nothing aritiesMap globalClassFields bound aliveForA false a
                  in "if " <> idxVar <> " < " <> show cap <> " { " <> bufVar <> "[" <> idxVar <> "] = " <> aCode <> "; " <> idxVar <> " += 1; }"
                YieldStr cbName -> case localVarName a of
                  Just nm | Set.member nm reuseContext.stackStrVars -> cbName <> "(0u64, " <> nm <> ".as_str());"
                  Just nm | Set.member nm reuseContext.borrowedStrVars -> cbName <> "(0u64, " <> nm <> ");"
                  _ ->
                    let aCode = emitExpr renames valueEnums currentMod allZeroArity boxCtx Nothing aritiesMap globalClassFields bound aliveForA false a
                        aTy = inferTypeExpr currentMod aritiesMap globalClassFields bound a
                    in cbName <> "(0u64, (" <> boxUnbox renames valueEnums globalClassFields currentMod String aTy aCode <> ").as_str());"
            ) arr
        in "{ " <> String.joinWith " " pushes <> " }"
    Nothing ->
      if Array.null arr then "purust_core::empty_array()"
      else
        let
          n = Array.length arr
          allInt = Array.all (\a -> unwrapType (inferTypeExpr currentMod aritiesMap globalClassFields bound a) == Int) arr
          allNum = not allInt && Array.all (\a -> unwrapType (inferTypeExpr currentMod aritiesMap globalClassFields bound a) == Number) arr
          elemFvs = map freeVariables arr
          isClosed = Array.all Set.isEmpty elemFvs
          canChunk = n > 64 && isClosed && isNothing reuseContext.activeArena && isNothing reuseContext.activeScopedEnv
          elemReuse = if canChunk then boxCtx else reuseContext
          suffixAlive =
            if isClosed then Array.replicate n alive
            else Array.fromFoldable (Array.foldr (\fv acc -> { cur: Set.union fv acc.cur, out: List.Cons acc.cur acc.out }) { cur: alive, out: List.Nil } elemFvs).out
          emitElems targetTy = Array.zipWith (\a aliveForA ->
            let aCode = emitExpr renames valueEnums currentMod allZeroArity elemReuse Nothing aritiesMap globalClassFields bound aliveForA false a
                aTy = inferTypeExpr currentMod aritiesMap globalClassFields bound a
            in boxUnbox renames valueEnums globalClassFields currentMod targetTy aTy aCode
          ) arr suffixAlive
          emitChunkedVec elemTyStr elems =
            let chunkSize = 64
                numChunks = (n + chunkSize - 1) / chunkSize
                chunks = Array.mapWithIndex (\ci _ ->
                  let slice = Array.slice (ci * chunkSize) ((ci + 1) * chunkSize) elems
                      pushes = String.joinWith "\n" (map (\e -> "        __v.push(" <> e <> ");") slice)
                  in "    #[inline(never)] fn __purust_arr_c" <> show ci <> "(__v: &mut Vec<" <> elemTyStr <> ">) {\n" <> pushes <> "\n    }\n    __purust_arr_c" <> show ci <> "(&mut __v);"
                ) (Array.replicate numChunks unit)
            in "{\n    let mut __v: Vec<" <> elemTyStr <> "> = Vec::with_capacity(" <> show n <> ");\n" <> String.joinWith "\n" chunks <> "\n    __v\n}"
          emitDirectPushVec elemTyStr elems =
            "{\n    let mut __v: Vec<" <> elemTyStr <> "> = Vec::with_capacity(" <> show n <> ");\n" <>
            String.joinWith "\n" (map (\e -> "    __v.push(" <> e <> ");") elems) <>
            "\n    __v\n}"
          emitVec elemTyStr elems =
            if canChunk then emitChunkedVec elemTyStr elems
            else if n > 64 then emitDirectPushVec elemTyStr elems
            else "vec![" <> String.joinWith ", " elems <> "]"
        in if allInt then
          "crate::mk_int32_array(" <> emitVec "i32" (map (\c -> "(" <> c <> ") as i32") (emitElems Int)) <> ")"
        else if allNum then
          "crate::mk_number_array(" <> emitVec "f64" (emitElems Number) <> ")"
        else
          let mbFlatRecSn =
                if reuseContext.devMode then Nothing
                else do
                  recs <- traverse (\a ->
                    let aTy = inferTypeExpr currentMod aritiesMap globalClassFields bound a
                    in case closedRecordStruct reuseContext.typedRecordLayouts renames reuseContext.knownRecordShapes aTy of
                      Just r | r.structName /= "Record_a" && isFlatArrayRecord reuseContext.typedRecordLayouts r.structName (Array.fromFoldable r.fieldSet) -> Just r.structName
                      _ -> Nothing) arr
                  sn0 <- Array.head recs
                  guard (Array.all (_ == sn0) recs)
                  pure sn0
          in case mbFlatRecSn of
            Just sn ->
              let flatElems = Array.zipWith (\a aliveForA ->
                    emitExpr renames valueEnums currentMod allZeroArity (elemReuse { targetUnboxedRet = Just (UnboxedClosedRecord sn) }) Nothing aritiesMap globalClassFields bound aliveForA false a
                  ) arr suffixAlive
              in "purust_core::mk_flat_records::<purust_core::" <> sn <> ">(" <> emitVec ("purust_core::" <> sn) flatElems <> ")"
            Nothing ->
              "crate::mk_array(" <> emitVec "crate::UnknownType" (emitElems Any) <> ")"

emitLitRecord :: ExprCtx -> Array (Prop NeutralExpr) -> String
emitLitRecord { emitExpr, renames, valueEnums, currentMod, allZeroArity, reuseContext, boxCtx, mbLoop, aritiesMap, globalClassFields, bound, alive } props =
  let
    propVarsAll = Array.foldl (\acc (Prop _ v) -> Set.union acc (freeVariables v)) Set.empty props
    allBoundInPropsAll = Array.foldl (\acc (Prop _ v) -> Set.union acc (boundNames v)) Set.empty props
    planDead = mkDeadRecPlan renames valueEnums currentMod reuseContext bound alive propVarsAll allBoundInPropsAll
    initDead = setupDeadRec renames valueEnums currentMod reuseContext bound shadowReuseVars
  in case reuseContext.targetUnboxedRet of
    Just (UnboxedRecord fs) | Array.length fs == Array.length props ->
      let propMap = Map.fromFoldable (map (\(Prop k v) -> Tuple k v) props)
      in case traverse (\(Tuple k fTy) -> map (\v -> { k, fTy, v }) (Map.lookup k propMap)) fs of
        Just fieldItems ->
          let unboxedPlan =
                if reuseContext.devMode then Nothing
                else
                  let cands = Array.nub (Array.concatMap (\it -> collectPropBases it.v) fieldItems)
                      orderedProps = map (\it -> Prop it.k it.v) fieldItems
                  in Array.head (Array.mapMaybe (planDead Nothing orderedProps) cands)
          in case unboxedPlan of
            Just dp ->
              let st = initDead dp boxCtx
                  rwFieldExprs = Array.zipWith (\it r -> Tuple it.fTy r.expr) fieldItems dp.rwProps
                  baseAlive = if dp.earlyDropBase then alive else Set.insert dp.baseVar alive
                  valStmts = Array.mapWithIndex (\i (Tuple fTy v) ->
                    let subsequent = Array.drop (i + 1) rwFieldExprs
                        aliveForV = Set.union baseAlive (Array.foldl Set.union Set.empty (map (\(Tuple _ sv) -> freeVariables sv) subsequent))
                        otherVs = Array.mapMaybe (\(Tuple j (Tuple _ sv)) -> if j == i then Nothing else Just sv) (Array.mapWithIndex Tuple rwFieldExprs)
                        vBoxCtx = withMovableRecStateVars st.stagedReuse baseAlive v otherVs
                        vCode = emitExpr renames valueEnums currentMod allZeroArity vBoxCtx (map (\l -> l { tco = false }) mbLoop) aritiesMap globalClassFields st.stagedBound aliveForV false v
                        vTy = inferTypeExpr currentMod aritiesMap globalClassFields st.stagedBound v
                    in "    let _lit_v_" <> show i <> " = " <> boxUnbox renames valueEnums globalClassFields currentMod fTy vTy vCode <> ";\n"
                  ) rwFieldExprs
                  dropEnd = if dp.earlyDropBase then "" else "    drop(" <> dp.baseVar <> ");\n"
                  tupRes = "(" <> String.joinWith ", " (Array.mapWithIndex (\i _ -> "_lit_v_" <> show i) rwFieldExprs) <> (if Array.length rwFieldExprs == 1 then ",)" else ")")
              in "{\n" <> st.baseCode <> st.detachCode <> st.earlyDropCode <> String.joinWith "" valStmts <> dropEnd <> "    " <> tupRes <> "\n}"
            Nothing ->
              let fieldExprs = map (\it -> Tuple it.fTy it.v) fieldItems
                  vals = Array.mapWithIndex (\i (Tuple fTy v) ->
                    let subsequent = Array.drop (i + 1) fieldExprs
                        aliveForV = Set.union alive (Array.foldl Set.union Set.empty (map (\(Tuple _ sv) -> freeVariables sv) subsequent))
                        otherVs = Array.mapMaybe (\(Tuple j (Tuple _ sv)) -> if j == i then Nothing else Just sv) (Array.mapWithIndex Tuple fieldExprs)
                        vBoxCtx = withMovableRecStateVars boxCtx alive v otherVs
                        vCode = emitExpr renames valueEnums currentMod allZeroArity vBoxCtx (map (\l -> l { tco = false }) mbLoop) aritiesMap globalClassFields bound aliveForV false v
                        vTy = inferTypeExpr currentMod aritiesMap globalClassFields bound v
                    in boxUnbox renames valueEnums globalClassFields currentMod fTy vTy vCode
                  ) fieldExprs
              in "(" <> String.joinWith ", " vals <> (if Array.length vals == 1 then ",)" else ")")
        Nothing -> "unreachable!()"
    Just (UnboxedClosedRecord targetSn) | matchesTargetRecordStruct (recordStructName renames) reuseContext.typedRecordLayouts targetSn (map (\(Prop k _) -> k) props) && targetSn /= "Record_a" ->
      let closedPlan =
            if reuseContext.devMode then Nothing
            else
              let cands = Array.nub (Array.concatMap (\(Prop _ v) -> collectPropBases v) props)
              in Array.head (Array.mapMaybe (planDead Nothing props) cands)
      in case closedPlan of
        Just dp ->
          let st = initDead dp boxCtx
              rwArr = map (\r -> Prop r.k r.expr) dp.rwProps
              baseAlive = if dp.earlyDropBase then alive else Set.insert dp.baseVar alive
              valStmts = Array.mapWithIndex (\i (Prop k v) ->
                let subsequent = Array.drop (i + 1) rwArr
                    aliveForV = Set.union baseAlive (Array.foldl Set.union Set.empty (map (\(Prop _ sv) -> freeVariables sv) subsequent))
                    otherVs = Array.mapMaybe (\(Tuple j (Prop _ sv)) -> if j == i then Nothing else Just sv) (Array.mapWithIndex Tuple rwArr)
                    vBoxCtx = withMovableRecStateVars st.stagedReuse baseAlive v otherVs
                in case lookupRecordFieldKind reuseContext.typedRecordLayouts targetSn k of
                  Just (FieldRecord childSn _ _) ->
                    let vCode = emitExpr renames valueEnums currentMod allZeroArity (vBoxCtx { targetUnboxedRet = Just (UnboxedClosedRecord childSn) }) Nothing aritiesMap globalClassFields st.stagedBound aliveForV false v
                    in "    let _lit_v_" <> show i <> " = " <> vCode <> ";\n"
                  Just fk ->
                    let vCode = emitExpr renames valueEnums currentMod allZeroArity vBoxCtx Nothing aritiesMap globalClassFields st.stagedBound aliveForV false v
                        vTy = inferTypeExpr currentMod aritiesMap globalClassFields st.stagedBound v
                    in "    let _lit_v_" <> show i <> " = " <> fieldKindStoreExpr fk (boxUnbox renames valueEnums globalClassFields currentMod (fieldKindExprType fk) vTy vCode) <> ";\n"
                  Nothing -> case lookupRecordRefFieldKind reuseContext.typedRecordLayouts targetSn k of
                    Just FieldString ->
                      let vCode = emitExpr renames valueEnums currentMod allZeroArity vBoxCtx Nothing aritiesMap globalClassFields st.stagedBound aliveForV false v
                          vTy = inferTypeExpr currentMod aritiesMap globalClassFields st.stagedBound v
                      in "    let _lit_v_" <> show i <> " = " <> boxUnbox renames valueEnums globalClassFields currentMod String vTy vCode <> ";\n"
                    Just rk ->
                      let vCode = emitExpr renames valueEnums currentMod allZeroArity vBoxCtx Nothing aritiesMap globalClassFields st.stagedBound aliveForV false v
                          vTy = inferTypeExpr currentMod aritiesMap globalClassFields st.stagedBound v
                      in "    let _lit_v_" <> show i <> " = " <> refFieldStoreFromValue rk (boxUnbox renames valueEnums globalClassFields currentMod Any vTy vCode) <> ";\n"
                    Nothing ->
                      let vCode = emitExpr renames valueEnums currentMod allZeroArity vBoxCtx Nothing aritiesMap globalClassFields st.stagedBound aliveForV false v
                          vTy = inferTypeExpr currentMod aritiesMap globalClassFields st.stagedBound v
                      in "    let _lit_v_" <> show i <> " = Some(" <> boxUnbox renames valueEnums globalClassFields currentMod Any vTy vCode <> ");\n"
              ) rwArr
              dropEnd = if dp.earlyDropBase then "" else "    drop(" <> dp.baseVar <> ");\n"
              fields = String.joinWith ", " (Array.mapWithIndex (\i (Prop k _) -> recordFieldIdent renames k <> ": _lit_v_" <> show i) rwArr)
          in "{\n" <> st.baseCode <> st.detachCode <> st.earlyDropCode <> String.joinWith "" valStmts <> dropEnd <> "    " <> targetSn <> " { " <> fields <> (if Array.length rwArr > 0 then ", " else "") <> "..Default::default() }\n}"
        Nothing ->
          let fields = String.joinWith ", " (Array.mapWithIndex (\i (Prop k v) ->
                let subsequent = Array.drop (i + 1) props
                    aliveForV = Set.union alive (Array.foldl Set.union Set.empty (map (\(Prop _ sv) -> freeVariables sv) subsequent))
                    otherVs = Array.mapMaybe (\(Tuple j (Prop _ sv)) -> if j == i then Nothing else Just sv) (Array.mapWithIndex Tuple props)
                    vBoxCtx = withMovableRecStateVars boxCtx alive v otherVs
                in case lookupRecordFieldKind reuseContext.typedRecordLayouts targetSn k of
                  Just (FieldRecord childSn _ _) ->
                    let vCode = emitExpr renames valueEnums currentMod allZeroArity (vBoxCtx { targetUnboxedRet = Just (UnboxedClosedRecord childSn) }) Nothing aritiesMap globalClassFields bound aliveForV false v
                    in recordFieldIdent renames k <> ": " <> vCode
                  Just fk ->
                    let vCode = emitExpr renames valueEnums currentMod allZeroArity vBoxCtx Nothing aritiesMap globalClassFields bound aliveForV false v
                        vTy = inferTypeExpr currentMod aritiesMap globalClassFields bound v
                    in recordFieldIdent renames k <> ": " <> fieldKindStoreExpr fk (boxUnbox renames valueEnums globalClassFields currentMod (fieldKindExprType fk) vTy vCode)
                  Nothing -> case lookupRecordRefFieldKind reuseContext.typedRecordLayouts targetSn k of
                    Just FieldString ->
                      let vCode = emitExpr renames valueEnums currentMod allZeroArity vBoxCtx Nothing aritiesMap globalClassFields bound aliveForV false v
                          vTy = inferTypeExpr currentMod aritiesMap globalClassFields bound v
                      in recordFieldIdent renames k <> ": " <> boxUnbox renames valueEnums globalClassFields currentMod String vTy vCode
                    Just rk ->
                      let vCode = emitExpr renames valueEnums currentMod allZeroArity vBoxCtx Nothing aritiesMap globalClassFields bound aliveForV false v
                          vTy = inferTypeExpr currentMod aritiesMap globalClassFields bound v
                      in recordFieldIdent renames k <> ": " <> refFieldStoreFromValue rk (boxUnbox renames valueEnums globalClassFields currentMod Any vTy vCode)
                    Nothing ->
                      let vCode = emitExpr renames valueEnums currentMod allZeroArity vBoxCtx Nothing aritiesMap globalClassFields bound aliveForV false v
                          vTy = inferTypeExpr currentMod aritiesMap globalClassFields bound v
                      in recordFieldIdent renames k <> ": Some(" <> boxUnbox renames valueEnums globalClassFields currentMod Any vTy vCode <> ")"
              ) props)
          in targetSn <> " { " <> fields <> (if Array.length props > 0 then ", " else "") <> "..Default::default() }"
    _ ->
      let
        arrProps = props
        shapeKey = String.joinWith "," (Array.nub (Array.sortBy compare (map (\(Prop k _) -> k) arrProps)))
        useDynamicRec = reuseContext.devMode && not (Array.null arrProps) && not (Set.member shapeKey reuseContext.knownRecordShapes)
        baseStructName = recordStructName renames (map (\(Prop k _) -> k) arrProps)
        propTys = map (\(Prop k v) -> Tuple k (unwrapType (inferTypeExpr currentMod aritiesMap globalClassFields bound v))) arrProps
        structName = if useDynamicRec then "Record_a" else resolveSpecializedRecordStruct reuseContext.typedRecordLayouts baseStructName propTys
        propVars = propVarsAll
        deadRecCellCands = Array.fromFoldable (Map.lookup ("Record:" <> structName) reuseContext.deadCellCandidates)
        candidateBases = if reuseContext.devMode then [] else Array.nub (deadRecCellCands <> Array.concatMap (\(Prop _ v) -> collectPropBases v) arrProps)
        deadRecPlan =
          if structName == "Record_a" then Nothing
          else
            let plans = Array.mapMaybe (planDead (Just structName) arrProps) candidateBases
            in case Array.find _.sameStruct plans of
              Just p -> Just p
              Nothing -> Array.head plans
        propCodeWith ctx curBound listProps setter i (Prop k v) =
          let subsequent = Array.drop (i + 1) listProps
              aliveForV = Set.union alive (Array.foldl Set.union Set.empty (map (\(Prop _ sv) -> freeVariables sv) subsequent))
          in if setter then
            let vCode = emitExpr renames valueEnums currentMod allZeroArity ctx Nothing aritiesMap globalClassFields curBound aliveForV false v
                vTy = inferTypeExpr currentMod aritiesMap globalClassFields curBound v
            in "(" <> show k <> ", " <> boxUnbox renames valueEnums globalClassFields currentMod Any vTy vCode <> ")"
          else case lookupRecordFieldKind reuseContext.typedRecordLayouts structName k of
            Just (FieldRecord childSn _ _) ->
              let vCode = emitExpr renames valueEnums currentMod allZeroArity (ctx { targetUnboxedRet = Just (UnboxedClosedRecord childSn) }) Nothing aritiesMap globalClassFields curBound aliveForV false v
              in recordFieldIdent renames k <> ": " <> vCode
            Just fk ->
              let vCode = emitExpr renames valueEnums currentMod allZeroArity ctx Nothing aritiesMap globalClassFields curBound aliveForV false v
                  vTy = inferTypeExpr currentMod aritiesMap globalClassFields curBound v
              in recordFieldIdent renames k <> ": " <> fieldKindStoreExpr fk (boxUnbox renames valueEnums globalClassFields currentMod (fieldKindExprType fk) vTy vCode)
            Nothing -> case lookupRecordRefFieldKind reuseContext.typedRecordLayouts structName k of
              Just FieldString ->
                let vCode = emitExpr renames valueEnums currentMod allZeroArity ctx Nothing aritiesMap globalClassFields curBound aliveForV false v
                    vTy = inferTypeExpr currentMod aritiesMap globalClassFields curBound v
                in recordFieldIdent renames k <> ": " <> boxUnbox renames valueEnums globalClassFields currentMod String vTy vCode
              Just rk ->
                let vCode = emitExpr renames valueEnums currentMod allZeroArity ctx Nothing aritiesMap globalClassFields curBound aliveForV false v
                    vTy = inferTypeExpr currentMod aritiesMap globalClassFields curBound v
                in recordFieldIdent renames k <> ": " <> refFieldStoreFromValue rk (boxUnbox renames valueEnums globalClassFields currentMod Any vTy vCode)
              Nothing ->
                let vCode = emitExpr renames valueEnums currentMod allZeroArity ctx Nothing aritiesMap globalClassFields curBound aliveForV false v
                    vTy = inferTypeExpr currentMod aritiesMap globalClassFields curBound v
                in recordFieldIdent renames k <> ": Some(" <> boxUnbox renames valueEnums globalClassFields currentMod Any vTy vCode <> ")"
      in case deadRecPlan of
        Just dp ->
          let st = initDead dp reuseContext
              stagedBound = st.stagedBound
              stagedReuse = st.stagedReuse
              rwArr = map (\r -> Prop r.k r.expr) dp.rwProps
              baseCode = st.baseCode
              detachCode = st.detachCode
              earlyDropCode = st.earlyDropCode
              emitValStmtsWith valCtx = Array.mapWithIndex (\i (Prop k v) ->
                let subsequent = Array.drop (i + 1) rwArr
                    -- Keep dp.baseVar live across all field expressions whenever
                    -- finishCode still consumes it (either mutating for sameStruct
                    -- or emitting drop(dp.baseVar) when earlyDropBase is false),
                    -- so nested record literals/updates cannot move dp.baseVar early.
                    aliveForV = Set.union (if dp.sameStruct || not dp.earlyDropBase then Set.insert dp.baseVar alive else alive) (Array.foldl Set.union Set.empty (map (\(Prop _ sv) -> freeVariables sv) subsequent))
                    vFinal = case lookupRecordFieldKind reuseContext.typedRecordLayouts structName k of
                      Just (FieldRecord childSn _ _) ->
                        emitExpr renames valueEnums currentMod allZeroArity (valCtx { targetUnboxedRet = Just (UnboxedClosedRecord childSn) }) Nothing aritiesMap globalClassFields stagedBound aliveForV false v
                      mbFk ->
                        let vCode = emitExpr renames valueEnums currentMod allZeroArity valCtx Nothing aritiesMap globalClassFields stagedBound aliveForV false v
                            vTy = inferTypeExpr currentMod aritiesMap globalClassFields stagedBound v
                            targetTy = case mbFk of
                              Just fk -> fieldKindExprType fk
                              Nothing -> case lookupRecordRefFieldKind reuseContext.typedRecordLayouts structName k of
                                Just FieldString -> String
                                _ -> Any
                        in boxUnbox renames valueEnums globalClassFields currentMod targetTy vTy vCode
                in "    let _lit_v_" <> show i <> " = " <> vFinal <> ";\n") rwArr
              valStmts = emitValStmtsWith stagedReuse
              fieldInits = String.joinWith ", " (Array.mapWithIndex (\i (Prop k _) -> case lookupRecordFieldKind reuseContext.typedRecordLayouts structName k of
                Just (FieldRecord _ _ _) -> recordFieldIdent renames k <> ": _lit_v_" <> show i
                Just fk -> recordFieldIdent renames k <> ": " <> fieldKindStoreExpr fk ("_lit_v_" <> show i)
                Nothing -> case lookupRecordRefFieldKind reuseContext.typedRecordLayouts structName k of
                  Just FieldString -> recordFieldIdent renames k <> ": _lit_v_" <> show i
                  Just rk -> recordFieldIdent renames k <> ": " <> refFieldStoreFromValue rk ("_lit_v_" <> show i)
                  Nothing -> recordFieldIdent renames k <> ": Some(_lit_v_" <> show i <> ")") rwArr)
              buildNew = "purust_core::" <> structName <> "::into_value(" <> structName <> " { " <> fieldInits <> ", ..Default::default() })"
              isInlineTarget = isInlineCopyRecord reuseContext.typedRecordLayouts structName (map (\(Prop k _) -> k) rwArr)
              canHoistSameStructMatch = dp.sameStruct && Array.null dp.detachedList && Array.null dp.dropFields && case dp.mbSrcClosed of
                Just rec | rec.structName == structName && structName /= "Record_a" ->
                  Array.all (\(Prop _ v) -> onlyBorrowedRefPropUses dp.baseVar v && allDirectRecPropsValid dp.baseVar rec.fieldSet v) rwArr
                _ -> false
              finishCode = if isInlineTarget && Array.null dp.detachedList && Array.null dp.dropFields then
                "    " <> buildNew <> "\n"
              else if dp.sameStruct then
                let clearedSet = Set.union (Set.fromFoldable dp.detachedList) (Set.fromFoldable dp.dropFields)
                    fastAssigns = Array.mapWithIndex (\i (Prop k _) -> case lookupRecordFieldKind reuseContext.typedRecordLayouts structName k of
                      Just (FieldRecord _ _ _) -> "__rm." <> recordFieldIdent renames k <> " = _lit_v_" <> show i <> ";"
                      Just fk -> "__rm." <> recordFieldIdent renames k <> " = " <> fieldKindStoreExpr fk ("_lit_v_" <> show i) <> ";"
                      Nothing ->
                        let rhsVal = case lookupRecordRefFieldKind reuseContext.typedRecordLayouts structName k of
                              Just FieldString -> "_lit_v_" <> show i
                              Just rk -> refFieldStoreFromValue rk ("_lit_v_" <> show i)
                              Nothing -> "std::option::Option::Some(_lit_v_" <> show i <> ")"
                        in if Set.member k clearedSet then
                             "std::mem::forget(std::mem::replace(&mut __rm." <> recordFieldIdent renames k <> ", " <> rhsVal <> "));"
                           else
                             "__rm." <> recordFieldIdent renames k <> " = " <> rhsVal <> ";") rwArr
                in "    if let std::option::Option::Some(__rm) = purust_core::" <> structName <> "::make_mut_in_value(&mut " <> dp.baseVar <> ") {\n        " <> String.joinWith "\n        " fastAssigns <> "\n        " <> dp.baseVar <> "\n    } else {\n        " <> buildNew <> "\n    }\n"
              else if dp.earlyDropBase then
                "    " <> buildNew <> "\n"
              else
                "    drop(" <> dp.baseVar <> ");\n    " <> buildNew <> "\n"
          in if canHoistSameStructMatch then
            let recFieldSet = case dp.mbSrcClosed of
                  Just rec -> rec.fieldSet
                  Nothing -> Set.empty
                fastValCtx = stagedReuse { directRecPtrVars = Map.insert dp.baseVar { structName, fieldSet: recFieldSet, ptrVar: "__rr", isMut: false, stSlot: Nothing } stagedReuse.directRecPtrVars }
                fastValStmts = emitValStmtsWith fastValCtx
                fastAssigns = Array.mapWithIndex (\i (Prop k _) -> case lookupRecordFieldKind reuseContext.typedRecordLayouts structName k of
                  Just (FieldRecord _ _ _) -> "__rm." <> recordFieldIdent renames k <> " = _lit_v_" <> show i <> ";"
                  Just fk -> "__rm." <> recordFieldIdent renames k <> " = " <> fieldKindStoreExpr fk ("_lit_v_" <> show i) <> ";"
                  Nothing -> case lookupRecordRefFieldKind reuseContext.typedRecordLayouts structName k of
                    Just FieldString -> "__rm." <> recordFieldIdent renames k <> " = _lit_v_" <> show i <> ";"
                    Just rk -> "__rm." <> recordFieldIdent renames k <> " = " <> refFieldStoreFromValue rk ("_lit_v_" <> show i) <> ";"
                    Nothing -> "__rm." <> recordFieldIdent renames k <> " = std::option::Option::Some(_lit_v_" <> show i <> ");") rwArr
                fastFinish =
                  if isInlineTarget then
                    "        " <> buildNew <> "\n"
                  else
                    "        let __rm = purust_core::" <> structName <> "::make_mut_in_value(&mut " <> dp.baseVar <> ").unwrap();\n        " <> String.joinWith "\n        " fastAssigns <> "\n        " <> dp.baseVar <> "\n"
            in "{\n" <> baseCode <>
               "    if purust_core::" <> structName <> "::is_value(&" <> dp.baseVar <> ") {\n" <>
               "        let __rr = purust_core::" <> structName <> "::borrow_from_value(&" <> dp.baseVar <> ").unwrap();\n" <>
               String.joinWith "" fastValStmts <>
               fastFinish <> "    } else {\n" <>
               String.joinWith "" valStmts <>
               "        " <> buildNew <> "\n    }\n}"
          else
            "{\n" <> baseCode <> detachCode <> earlyDropCode <> String.joinWith "" valStmts <> finishCode <> "}"
        Nothing ->
          let isPureConstField e@(NeutralExpr syn') = case syn' of
                Typed _ inner -> isPureConstField inner
                Syn.TypeApp inner _ -> isPureConstField inner
                Lit (LitInt _) -> true
                Lit (LitNumber _) -> true
                Lit (LitString _) -> true
                Lit (LitChar _) -> true
                Lit (LitBoolean _) -> true
                Lit (LitArray xs) -> Array.all isPureConstField xs
                Lit (LitRecord ps) -> Array.all (\(Prop _ pv) -> isPureConstField pv) ps
                CtorSaturated _ _ _ _ fs -> Array.all (\(Tuple _ fv) -> isPureConstField fv) fs
                CtorDef _ _ _ _ -> true
                Abs _ _ -> Set.isEmpty (freeVariables e)
                UncurriedAbs _ _ -> Set.isEmpty (freeVariables e)
                Var (Qualified mbMod (Ident nm)) ->
                  let modPrefix = case mbMod of
                        Just (ModuleName mn) -> String.replaceAll (Pattern ".") (Replacement "_") mn <> "_"
                        Nothing -> String.replaceAll (Pattern ".") (Replacement "_") currentMod <> "_"
                      key = modPrefix <> sanitizeIdent nm
                  in case Map.lookup key aritiesMap of
                    Just ty -> not (Array.null (extractAllArgTypes ty))
                    Nothing -> false
                _ -> false
              canHoistConst = structName /= "Record_a"
                && not (Array.null arrProps)
                && not (isInlineCopyRecord reuseContext.typedRecordLayouts structName (map (\(Prop k _) -> k) arrProps))
                && Set.isEmpty propVars
                && Array.all (\(Prop _ pv) -> isPureConstField pv) arrProps
              fields = String.joinWith ", " (Array.mapWithIndex (propCodeWith boxCtx bound arrProps false) arrProps)
              recVal = "purust_core::" <> structName <> "::into_value(" <> structName <> " { " <> fields <> (if Array.length props > 0 then ", " else "") <> "..Default::default() })"
          in if useDynamicRec then
            "purust_core::Value::record_raw([" <>
            String.joinWith ", " (Array.mapWithIndex (propCodeWith boxCtx bound arrProps true) arrProps) <>
            "])"
          else if structName == "Record_a" then
            "purust_core::Value::Record_a(perceus_ptr::PerceusPtr::new(crate::Record_a::from_fields(vec![" <>
            String.joinWith ", " (Array.mapWithIndex (propCodeWith boxCtx bound arrProps true) arrProps) <>
            "])))"
          else if canHoistConst && not reuseContext.devMode then
            "{ std::thread_local! { static __PURUST_CONST_REC: std::cell::OnceCell<purust_core::Value> = const { std::cell::OnceCell::new() }; } __PURUST_CONST_REC.with(|__slot| __slot.get_or_init(|| { " <> recVal <> " }).clone()) }"
          else
            recVal
