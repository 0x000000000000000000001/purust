-- | Unary primitive operator emission (numeric, boolean, tag, and string checks).
module Purust.CodeGen.Expr.PrimOp1
  ( emitPrimOp1Arm
  ) where

import Prelude
import PureScript.Backend.Optimizer.Syntax (BackendAccessor(..), BackendOperator1(..), BackendSyntax(..))
import PureScript.Backend.Optimizer.Semantics (NeutralExpr(..))
import Purust.Analysis.RecordLayouts (RecordFieldKind(..), RecordRefFieldKind(..), lookupRecordFieldKind, lookupRecordRefFieldKind)
import Purust.DataLayout (isValueEnum)
import Purust.Utf16 (rustStrLiteral)
import PureScript.Backend.Optimizer.CoreFn (ExprType(..), Ident(..), Literal(..), ModuleName(..), ProperName(..), Qualified(..))
import Data.String as String
import Data.Array as Array
import Data.Array.NonEmpty as NonEmptyArray
import Data.Tuple (Tuple(..))
import Data.Set as Set
import Data.Map as Map
import Data.String.Pattern (Pattern(..), Replacement(..))
import Data.Maybe (Maybe(..), fromMaybe, isNothing)
import Purust.CodeGen.Types (UnboxedRetKind(..), ExprCtx)
import Purust.CodeGen.TypeRepr (boxUnbox, closedRecordStruct, codegenExprTypeWithValueEnums, directCallName, extractAllArgTypes, extractFinalRetType, freeVariables, localVarName, recordFieldIdent, sanitizeIdent, stripCodegenWrappers, unwrapType)
import Purust.CodeGen.Ir.Core (flattenLambda, inferTypeExpr, isNativeInt32Expr, rangeApplication, replaceIdentifier, shadowReuseVars)
import Purust.CodeGen.Ir.Analysis (activeInt32Vars, argLoopContext, matchUnboxedVarAccess, unboxedVarRefValExpr)
import Purust.CodeGen.List.Analysis (matchStackListHeadAccess, matchStackListTagTest)
import Purust.CodeGen.Loop.Analysis (isBorrowableLocal, matchUnboxedVarTagTest)
import Purust.CodeGen.Expr.AbsEmit (emitInt32Expr)
import Purust.CodeGen.Expr.Helpers (mkExprHelpers)
import Purust.CodeGen.ReuseContextOps (borrowValueLocalExpr, canBorrowLocalExpr, isDirectValueLocal)
import Purust.CodeGen.Array.AutoPar (ParOpKind(..), analyzeParBody)
import Purust.Opt.ArenaRegion.Analysis (isArenaValueExpr)
import Purust.Opt.MapCowHelpers (isStandardMapAdtIn)
import Purust.CodeGen.EnumFields (EnumFieldKind(..), lookupEnumFieldKindCtx)

emitPrimOp1Arm :: ExprCtx -> BackendOperator1 -> NeutralExpr -> String
emitPrimOp1Arm ctx@{ emitExpr, renames, valueEnums, currentMod, allZeroArity, reuseContext, mbLoop, aritiesMap, globalClassFields, bound, alive } op a =
  let { emitBorrowedAdt, emitBorrowedAdtRaw, scalarOperand } = mkExprHelpers ctx
  in
    let aTy = inferTypeExpr currentMod aritiesMap globalClassFields bound a
        operandType operand = codegenExprTypeWithValueEnums valueEnums currentMod false
          (inferTypeExpr currentMod aritiesMap globalClassFields bound operand)
        aliveForA = case op, unwrapType aTy of
          OpIsTag _, ADT _ _ _
            | isBorrowableLocal operandType a && canBorrowLocalExpr reuseContext a -> Set.difference alive (freeVariables a)
          _, _ -> alive
        mkAStrRaw _ = emitExpr renames valueEnums currentMod allZeroArity reuseContext (argLoopContext mbLoop) aritiesMap globalClassFields bound aliveForA false a
        -- `length (filter p xs)` counts matches without building the array.
        mkFilterCount _ = case stripCodegenWrappers a of
          NeutralExpr (UncurriedApp producer filterArgs)
            | Just "Data_Array_filterImpl" <- directCallName currentMod producer
            , [ predArg, innerXs ] <- filterArgs ->
                let
                  elementTy = case unwrapType (inferTypeExpr currentMod aritiesMap globalClassFields bound innerXs) of
                    Array el -> Just el
                    _ -> Nothing
                  predAt ty = case stripCodegenWrappers predArg of
                    NeutralExpr (Abs _ _) -> case flattenLambda predArg of
                      Just (Tuple [ name ] body) | not (String.null name) ->
                        let bound' = Map.insert name ty bound
                            capturedSet = Set.difference
                              (Set.intersection (freeVariables body) (Set.fromFoldable (Map.keys bound)))
                              (Set.singleton name)
                            captured = Array.fromFoldable capturedSet
                            predReuse = (shadowReuseVars [ name ] reuseContext)
                              { borrowedRefValVars = Set.empty
                              , borrowedRcAdtVars = Set.empty
                              , borrowedFuncVars = Set.empty
                              , borrowedPursStrVars = Set.empty
                              , borrowedStrVars = Set.empty
                              , linearLoopMaps = Map.empty
                              , activeScopedEnv = Nothing
                              }
                            bodyCode = emitExpr renames valueEnums currentMod allZeroArity predReuse Nothing aritiesMap globalClassFields bound' (Set.union alive capturedSet) false body
                            bodyTy = inferTypeExpr currentMod aritiesMap globalClassFields bound' body
                            captureName capturedName = "__purust_cap_" <> capturedName
                            cloneCapture capturedName =
                              if Set.member capturedName reuseContext.borrowedRefValVars || Set.member capturedName reuseContext.borrowedFuncVars || Set.member capturedName reuseContext.borrowedPursStrVars then "(*" <> capturedName <> ").clone()"
                              else if Set.member capturedName reuseContext.borrowedRcAdtVars then "std::rc::Rc::clone(" <> capturedName <> ")"
                              else if Set.member capturedName reuseContext.borrowedStrVars then "purust_core::PursString::from_str_slice(" <> capturedName <> ")"
                              else capturedName <> ".clone()"
                            capturePrelude = Array.foldl (\acc capturedName ->
                              acc <> "let mut " <> captureName capturedName <> " = " <> cloneCapture capturedName <> "; ")
                              "" captured
                            substitutedBody = Array.foldl (\acc capturedName ->
                              replaceIdentifier capturedName (captureName capturedName) acc) bodyCode captured
                        in if bodyTy == Boolean
                             then Just { code: "{ " <> capturePrelude <> "move |" <> name <> ": " <> codegenExprTypeWithValueEnums valueEnums currentMod false ty <> "| " <> boxUnbox renames valueEnums globalClassFields currentMod Boolean bodyTy substitutedBody <> " }", name, body }
                             else Nothing
                      _ -> Nothing
                    _ -> Nothing
                in case rangeApplication currentMod innerXs of
                  Just (Tuple startArg endArg) -> case predAt Int of
                    Just pr ->
                      let startCode = emitExpr renames valueEnums currentMod allZeroArity reuseContext Nothing aritiesMap globalClassFields bound (Set.union alive (freeVariables endArg)) false startArg
                          endCode = emitExpr renames valueEnums currentMod allZeroArity reuseContext Nothing aritiesMap globalClassFields bound alive false endArg
                      in case analyzeParBody valueEnums currentMod reuseContext bound [ pr.name ] ParFold pr.body of
                        Just plan ->
                          Just ("{\n    let __cfr_lo: i64 = " <> startCode <> ";\n    let __cfr_hi: i64 = " <> endCode <> ";\n    let __cfr_len: u64 = if __cfr_lo <= __cfr_hi { (__cfr_hi as i128 - __cfr_lo as i128 + 1) as u64 } else { (__cfr_lo as i128 - __cfr_hi as i128 + 1) as u64 };\n    let __cfr_p = " <> pr.code <> ";\n    if __cfr_len >= " <> show plan.minLen <> "u64 && __cfr_len <= i32::MAX as u64 {\n        purust_core::purust_par::par_foldl_i32_range(__cfr_lo, __cfr_hi, true, 0i32, " <> show plan.minChunk <> "usize, |__cfr_i: i64| if __cfr_p(__cfr_i) { 1i32 } else { 0i32 }, |__a: i32, __b: i32| __a.wrapping_add(__b)) as i64\n    } else {\n        purust_core::typed::count_filter_range::<i64, _>(__cfr_lo, __cfr_hi, __cfr_p)\n    }\n}")
                        Nothing ->
                          Just ("purust_core::typed::count_filter_range::<i64, _>(" <> startCode <> ", " <> endCode <> ", " <> pr.code <> ")")
                    Nothing -> Nothing
                  Nothing -> case elementTy of
                    Just elTy ->
                      let rustEl = codegenExprTypeWithValueEnums valueEnums currentMod false elTy
                          -- Only the primitive representations have a Repr impl;
                          -- anything else counts through the boxed Value.
                          representable = Array.elem rustEl [ "i64", "f64", "bool", "char", "crate::UnknownType" ]
                          argTy = if representable then elTy else Any
                          argRust = if representable then rustEl else "crate::UnknownType"
                      in case predAt argTy of
                        Just pr ->
                          let xsCode = emitExpr renames valueEnums currentMod allZeroArity reuseContext Nothing aritiesMap globalClassFields bound alive false innerXs
                              seqCall = "purust_core::typed::count_filter_array::<" <> argRust <> ", _>(__cfa_xs, __cfa_p)"
                          in case analyzeParBody valueEnums currentMod reuseContext bound [ pr.name ] ParFold pr.body of
                            Just plan
                              | argRust == "i64" || argRust == "f64" || (argRust == "crate::UnknownType" && reuseContext.threadedMode) ->
                                  let matchArm =
                                        if argRust == "i64" then
                                          "            purust_core::IntItemsRef::Ints32(__s) => std::option::Option::Some(purust_core::purust_par::par_foldl_i32_slice(__s, 0i32, " <> show plan.minChunk <> "usize, |_, &__el| if __cfa_p(__el as i64) { 1i32 } else { 0i32 }, |__a: i32, __b: i32| __a.wrapping_add(__b)) as i64),\n"
                                          <> "            purust_core::IntItemsRef::Ints(__s) => std::option::Option::Some(purust_core::purust_par::par_foldl_i32_slice(__s, 0i32, " <> show plan.minChunk <> "usize, |_, &__el| if __cfa_p(__el) { 1i32 } else { 0i32 }, |__a: i32, __b: i32| __a.wrapping_add(__b)) as i64),\n"
                                        else if argRust == "f64" then
                                          "            purust_core::IntItemsRef::Numbers(__s) => std::option::Option::Some(purust_core::purust_par::par_foldl_i32_slice(__s, 0i32, " <> show plan.minChunk <> "usize, |_, &__el| if __cfa_p(__el) { 1i32 } else { 0i32 }, |__a: i32, __b: i32| __a.wrapping_add(__b)) as i64),\n"
                                        else
                                          "            purust_core::IntItemsRef::Boxed(__s) => std::option::Option::Some(purust_core::purust_par::par_foldl_i32_slice(__s, 0i32, " <> show plan.minChunk <> "usize, |_, __el| if __cfa_p(__el.clone()) { 1i32 } else { 0i32 }, |__a: i32, __b: i32| __a.wrapping_add(__b)) as i64),\n"
                                  in Just ("{\n    let __cfa_xs = " <> xsCode <> ";\n    let __cfa_p = " <> pr.code <> ";\n    let __cfa_par: std::option::Option<i64> = if __cfa_xs.array_len() >= " <> show plan.minLen <> "usize && __cfa_xs.array_len() <= i32::MAX as usize {\n        match purust_core::IntItemsRef::from(&__cfa_xs) {\n" <> matchArm <> "            _ => std::option::Option::None,\n        }\n    } else { std::option::Option::None };\n    if let std::option::Option::Some(__cfa_c) = __cfa_par { __cfa_c } else { " <> seqCall <> " }\n}")
                            _ ->
                              Just ("purust_core::typed::count_filter_array::<" <> argRust <> ", _>(" <> xsCode <> ", " <> pr.code <> ")")
                        Nothing -> Nothing
                    Nothing -> Nothing
          _ -> Nothing
    in case op of
      OpBooleanNot -> "!(" <> scalarOperand aliveForA Boolean a aTy mkAStrRaw <> ")"
      OpIntBitNot ->
        let int32s = activeInt32Vars reuseContext mbLoop
        in if not (Set.isEmpty int32s) && isNativeInt32Expr int32s a
           then "((!(" <> emitInt32Expr emitExpr renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound alive a <> ")) as i64)"
           else "((!((" <> scalarOperand aliveForA Int a aTy mkAStrRaw <> ") as i32)) as i64)"
      OpIntNegate ->
        let int32s = activeInt32Vars reuseContext mbLoop
        in if not (Set.isEmpty int32s) && isNativeInt32Expr int32s a
           then "((" <> emitInt32Expr emitExpr renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound alive a <> ").wrapping_neg() as i64)"
           else "(((" <> scalarOperand aliveForA Int a aTy mkAStrRaw <> ") as i32).wrapping_neg() as i64)"
      OpNumberNegate -> "-(" <> scalarOperand aliveForA Number a aTy mkAStrRaw <> ")"
      OpArrayLength -> case rangeApplication currentMod a of
        Just (Tuple startArg endArg) ->
          let startCode = emitExpr renames valueEnums currentMod allZeroArity reuseContext Nothing aritiesMap globalClassFields bound (Set.union alive (freeVariables endArg)) false startArg
              endCode = emitExpr renames valueEnums currentMod allZeroArity reuseContext Nothing aritiesMap globalClassFields bound alive false endArg
          in "purust_core::typed::length_range(" <> startCode <> ", " <> endCode <> ")"
        Nothing -> case mkFilterCount unit of
          Just code -> code
          Nothing -> case stripCodegenWrappers a of
            NeutralExpr (UncurriedApp producer args)
              | Just "Data_Array_replicateImpl" <- directCallName currentMod producer
              , [ countArg, valueArg ] <- args ->
                  let countCode = emitExpr renames valueEnums currentMod allZeroArity reuseContext Nothing aritiesMap globalClassFields bound (Set.union alive (freeVariables valueArg)) false countArg
                      valueCode = emitExpr renames valueEnums currentMod allZeroArity reuseContext Nothing aritiesMap globalClassFields bound alive false valueArg
                  in "{ let _purust_replicated = " <> valueCode <> "; (" <> countCode <> ").max(0) }"
            _ ->
              let emitLenStrFn fnName pursMethod valMethod sExpr =
                    case stripCodegenWrappers sExpr of
                      NeutralExpr (Lit (LitString lit)) -> fnName <> "(" <> rustStrLiteral lit <> ")"
                      _ -> case localVarName sExpr of
                        Just nm | Set.member nm reuseContext.borrowedStrVars -> fnName <> "(" <> nm <> ")"
                        Just nm -> case map unwrapType (Map.lookup nm bound) of
                          Just String -> "(" <> nm <> ")." <> pursMethod <> "()"
                          Just Any -> "(" <> nm <> ")." <> valMethod <> "()"
                          _ ->
                            let sRaw = emitExpr renames valueEnums currentMod allZeroArity reuseContext Nothing aritiesMap globalClassFields bound alive false sExpr
                                sTy = inferTypeExpr currentMod aritiesMap globalClassFields bound sExpr
                            in "{ let __len_s = " <> boxUnbox renames valueEnums globalClassFields currentMod String sTy sRaw <> "; __len_s." <> pursMethod <> "() }"
                        Nothing ->
                          let sRaw = emitExpr renames valueEnums currentMod allZeroArity reuseContext Nothing aritiesMap globalClassFields bound alive false sExpr
                              sTy = inferTypeExpr currentMod aritiesMap globalClassFields bound sExpr
                          in if unwrapType sTy == String then "{ let __len_s = " <> sRaw <> "; __len_s." <> pursMethod <> "() }"
                             else "{ let __len_s = " <> boxUnbox renames valueEnums globalClassFields currentMod Any sTy sRaw <> "; __len_s." <> valMethod <> "() }"
                  strArrLenFn e = case stripCodegenWrappers e of
                    NeutralExpr (App pFn pArgs) -> case directCallName currentMod pFn, NonEmptyArray.toArray pArgs of
                      Just "Data_String_CodePoints_toCodePointArray", [ s ] -> Just { fnName: "purust_core::str_cp_length", pursMethod: "cp_len", valMethod: "str_cp_length", sExpr: s }
                      Just "Data_String_CodePoints__toCodePointArray", [ _, _, s ] -> Just { fnName: "purust_core::str_cp_length", pursMethod: "cp_len", valMethod: "str_cp_length", sExpr: s }
                      Just "Data_String_CodeUnits_toCharArray", [ s ] -> Just { fnName: "purust_core::str_cu_length", pursMethod: "cu_len", valMethod: "str_cu_length", sExpr: s }
                      _, _ -> Nothing
                    NeutralExpr (UncurriedApp pFn pArgs) -> case directCallName currentMod pFn, pArgs of
                      Just "Data_String_CodePoints_toCodePointArray", [ s ] -> Just { fnName: "purust_core::str_cp_length", pursMethod: "cp_len", valMethod: "str_cp_length", sExpr: s }
                      Just "Data_String_CodePoints__toCodePointArray", [ _, _, s ] -> Just { fnName: "purust_core::str_cp_length", pursMethod: "cp_len", valMethod: "str_cp_length", sExpr: s }
                      Just "Data_String_CodeUnits_toCharArray", [ s ] -> Just { fnName: "purust_core::str_cu_length", pursMethod: "cu_len", valMethod: "str_cu_length", sExpr: s }
                      _, _ -> Nothing
                    _ -> Nothing
              in case strArrLenFn a of
                Just info -> emitLenStrFn info.fnName info.pursMethod info.valMethod info.sExpr
                Nothing -> case stripCodegenWrappers a of
                  NeutralExpr (Accessor recBase (GetProp k))
                    | Just bNm <- localVarName recBase
                    , Just (UnboxedRecord fs) <- Map.lookup bNm reuseContext.unboxedVars
                    , Just fIdx <- Array.findIndex (\(Tuple fk _) -> fk == k) fs
                    , Just (Tuple _ Any) <- Array.index fs fIdx ->
                        "((" <> bNm <> "." <> show fIdx <> ").array_len() as i64)"
                  NeutralExpr (Accessor recBase (GetProp k))
                    | Just bNm <- localVarName recBase
                    , Just dr <- Map.lookup bNm reuseContext.directRecPtrVars
                    , Set.member k dr.fieldSet
                    , isNothing (lookupRecordFieldKind reuseContext.typedRecordLayouts dr.structName k)
                    , lookupRecordRefFieldKind reuseContext.typedRecordLayouts dr.structName k == Just FieldBoxedArray ->
                        "(" <> dr.ptrVar <> "." <> recordFieldIdent renames k <> ".as_ref().map_or(0usize, |v| v.len()) as i64)"
                  NeutralExpr (Accessor recBase (GetProp k))
                    | Just bNm <- localVarName recBase
                    , Just dr <- Map.lookup bNm reuseContext.directRecPtrVars
                    , Set.member k dr.fieldSet
                    , isNothing (lookupRecordFieldKind reuseContext.typedRecordLayouts dr.structName k)
                    , isNothing (lookupRecordRefFieldKind reuseContext.typedRecordLayouts dr.structName k) ->
                        "(" <> dr.ptrVar <> "." <> recordFieldIdent renames k <> ".as_ref().unwrap().array_len() as i64)"
                  NeutralExpr (Accessor recBase (GetProp k))
                    | Just bNm <- localVarName recBase
                    , isDirectValueLocal reuseContext bNm
                    , bTy <- inferTypeExpr currentMod aritiesMap globalClassFields bound recBase
                    , codegenExprTypeWithValueEnums valueEnums currentMod false bTy == "crate::UnknownType"
                    , Just rec <- closedRecordStruct reuseContext.typedRecordLayouts renames reuseContext.knownRecordShapes bTy
                    , Set.member k rec.fieldSet
                    , isNothing (lookupRecordFieldKind reuseContext.typedRecordLayouts rec.structName k)
                    , lookupRecordRefFieldKind reuseContext.typedRecordLayouts rec.structName k == Just FieldBoxedArray ->
                        let refE = borrowValueLocalExpr reuseContext bNm
                        in "({ let __rb = " <> refE <> "; if let std::option::Option::Some(__rr) = purust_core::" <> rec.structName <> "::borrow_from_value(__rb) { __rr." <> recordFieldIdent renames k <> ".as_ref().map_or(0usize, |v| v.len()) } else { __rb.__purust_dyn_borrow_slow(" <> show k <> ").array_len() } } as i64)"
                  NeutralExpr (Accessor recBase (GetProp k))
                    | Just bNm <- localVarName recBase
                    , isDirectValueLocal reuseContext bNm
                    , bTy <- inferTypeExpr currentMod aritiesMap globalClassFields bound recBase
                    , codegenExprTypeWithValueEnums valueEnums currentMod false bTy == "crate::UnknownType"
                    , Just rec <- closedRecordStruct reuseContext.typedRecordLayouts renames reuseContext.knownRecordShapes bTy
                    , Set.member k rec.fieldSet
                    , isNothing (lookupRecordFieldKind reuseContext.typedRecordLayouts rec.structName k)
                    , isNothing (lookupRecordRefFieldKind reuseContext.typedRecordLayouts rec.structName k) ->
                        let refE = borrowValueLocalExpr reuseContext bNm
                        in "({ let __rb = " <> refE <> "; if let std::option::Option::Some(__rr) = purust_core::" <> rec.structName <> "::borrow_from_value(__rb) { __rr." <> recordFieldIdent renames k <> ".as_ref().unwrap().array_len() } else { __rb.__purust_dyn_borrow_slow(" <> show k <> ").array_len() } } as i64)"
                  NeutralExpr (Accessor recBase (GetProp k))
                    | Just uv <- unboxedVarRefValExpr valueEnums currentMod reuseContext.unboxedVars recBase
                    , bTy <- inferTypeExpr currentMod aritiesMap globalClassFields bound recBase
                    , codegenExprTypeWithValueEnums valueEnums currentMod false bTy == "crate::UnknownType"
                    , Just rec <- closedRecordStruct reuseContext.typedRecordLayouts renames reuseContext.knownRecordShapes bTy
                    , Set.member k rec.fieldSet
                    , isNothing (lookupRecordFieldKind reuseContext.typedRecordLayouts rec.structName k)
                    , lookupRecordRefFieldKind reuseContext.typedRecordLayouts rec.structName k == Just FieldBoxedArray ->
                        "({ let __rb = " <> uv.refExpr <> "; if let std::option::Option::Some(__rr) = purust_core::" <> rec.structName <> "::borrow_from_value(__rb) { __rr." <> recordFieldIdent renames k <> ".as_ref().map_or(0usize, |v| v.len()) } else { __rb.__purust_dyn_borrow_slow(" <> show k <> ").array_len() } } as i64)"
                  NeutralExpr (Accessor recBase (GetProp k))
                    | Just uv <- unboxedVarRefValExpr valueEnums currentMod reuseContext.unboxedVars recBase
                    , bTy <- inferTypeExpr currentMod aritiesMap globalClassFields bound recBase
                    , codegenExprTypeWithValueEnums valueEnums currentMod false bTy == "crate::UnknownType"
                    , Just rec <- closedRecordStruct reuseContext.typedRecordLayouts renames reuseContext.knownRecordShapes bTy
                    , Set.member k rec.fieldSet
                    , isNothing (lookupRecordFieldKind reuseContext.typedRecordLayouts rec.structName k)
                    , isNothing (lookupRecordRefFieldKind reuseContext.typedRecordLayouts rec.structName k) ->
                        "({ let __rb = " <> uv.refExpr <> "; if let std::option::Option::Some(__rr) = purust_core::" <> rec.structName <> "::borrow_from_value(__rb) { __rr." <> recordFieldIdent renames k <> ".as_ref().unwrap().array_len() } else { __rb.__purust_dyn_borrow_slow(" <> show k <> ").array_len() } } as i64)"
                  _ | Just uv <- unboxedVarRefValExpr valueEnums currentMod reuseContext.unboxedVars a ->
                        "((" <> uv.refExpr <> ").array_len() as i64)"
                  NeutralExpr (Accessor base (GetCtorField (Qualified mbMod1 _) _ (ProperName tyNameStr) (Ident ctorName) _ fieldIdx))
                    | modName <- case mbMod1 of
                        Just (ModuleName mn) -> String.replaceAll (Pattern ".") (Replacement "_") mn
                        Nothing -> currentMod
                    , not (isValueEnum valueEnums modName tyNameStr)
                    , not (modName == "Data_Map_Internal" && tyNameStr == "Map")
                    , isNothing (matchStackListHeadAccess currentMod reuseContext.stackListParams a)
                    , isNothing (matchUnboxedVarAccess currentMod reuseContext.unboxedVars a)
                    , isNothing (localVarName base >>= \nm -> Map.lookup nm reuseContext.borrowedTupleVars)
                    , isNothing (localVarName base >>= \nm -> Map.lookup nm reuseContext.unboxedVars)
                    , cName <- sanitizeIdent ctorName
                    , ctorFqn <- modName <> "_" <> cName
                    , Just cTy <- Map.lookup ctorFqn aritiesMap
                    , Just fTy <- Array.index (extractAllArgTypes cTy) fieldIdx
                    , fieldKind <- lookupEnumFieldKindCtx reuseContext renames valueEnums aritiesMap globalClassFields modName tyNameStr ctorName fieldIdx
                    , fRepr <- codegenExprTypeWithValueEnums valueEnums currentMod false fTy
                    , fieldKind == EnumFieldBoxedArray || (fieldKind == EnumFieldDefault && (fRepr == "crate::UnknownType" || fRepr == "purust_core::Value")) ->
                        let enumName = if modName == currentMod then "crate::" <> sanitizeIdent tyNameStr else "Purs_" <> modName <> "::" <> sanitizeIdent tyNameStr
                            matchEnumName = case reuseContext.activeArena of
                              Just ar | modName == currentMod && sanitizeIdent tyNameStr == ar.adt.rustEnumName && isArenaValueExpr ar valueEnums currentMod reuseContext aritiesMap globalClassFields bound base ->
                                "crate::" <> ar.adt.arenaEnumName
                              _ -> enumName
                            matchArgs = String.joinWith ", " (map (\i -> if i == fieldIdx then "ref __al_f" else "_") (Array.range 0 fieldIdx)) <> ", .."
                            lenArm = if fieldKind == EnumFieldBoxedArray then "__al_f.as_deref().map_or(0usize, |v| v.len())" else "__al_f.array_len()"
                        in "(" <> emitBorrowedAdt base modName tyNameStr matchEnumName alive (\refExpr ->
                             "{ match " <> refExpr <> " { " <> matchEnumName <> "::" <> cName <> "(" <> matchArgs <> ") => " <> lenArm <> ", _ => unreachable!() } }") <> " as i64)"
                  _ -> case localVarName a >>= \nm -> Map.lookup nm reuseContext.worklistTupleParams of
                    Just wl -> "(" <> wl.curVar <> ".len() as i64)"
                    Nothing -> case localVarName a >>= \nm -> map (Tuple nm) (Map.lookup nm reuseContext.unboxedVars) of
                      Just (Tuple aNm UnboxedStrArray) -> "(" <> aNm <> ".len() as i64)"
                      _ -> case localVarName a >>= \nm -> Array.head (Array.catMaybes [ Map.lookup nm reuseContext.intArraySliceVars, Map.lookup nm reuseContext.f32ArraySliceVars, Map.lookup nm reuseContext.boxedArraySliceVars, map _.vecVar (Map.lookup nm reuseContext.borrowedFrozenSTArrs), map _.sliceVar (Map.lookup nm reuseContext.flatRecSliceVars), Map.lookup nm reuseContext.numArraySliceVars ]) of
                        Just sv -> "(" <> sv <> ".len() as i64)"
                        Nothing -> case localVarName a of
                          Just aNm
                            | isDirectValueLocal reuseContext aNm
                            , codegenExprTypeWithValueEnums valueEnums currentMod false aTy == "crate::UnknownType" ->
                                "((" <> aNm <> ").array_len() as i64)"
                          _ -> "((" <> boxUnbox renames valueEnums globalClassFields currentMod Any aTy (mkAStrRaw unit) <> ").array_len() as i64)"
      OpIsTag (Qualified mbMod (Ident ctorName)) ->
        let ctorModule = case mbMod of
              Just (ModuleName name) -> String.replaceAll (Pattern ".") (Replacement "_") name
              Nothing -> currentMod
            -- An opaque FFI result still has the constructor's declared layout.
            tagTy = fromMaybe aTy (map extractFinalRetType
              (Map.lookup (ctorModule <> "_" <> sanitizeIdent ctorName) aritiesMap))
        in case matchStackListTagTest currentMod reuseContext.stackListParams ctorModule (sanitizeIdent ctorName) a, matchUnboxedVarTagTest reuseContext.unboxedVars ctorModule (sanitizeIdent ctorName) a of
          Just stkTagCode, _ -> stkTagCode
          Nothing, Just uTagCode -> uTagCode
          Nothing, Nothing -> case unwrapType tagTy of
            ADT className fqn _ -> 
               let modName = String.replaceAll (Pattern ".") (Replacement "_") (String.joinWith "_" (Array.dropEnd 1 fqn))
                   actualClassName = fromMaybe className (Array.last fqn)
                   enumName = if modName == currentMod then "crate::" <> sanitizeIdent actualClassName else "Purs_" <> modName <> "::" <> sanitizeIdent actualClassName
                   cName = sanitizeIdent ctorName
                   prefixedKey = modName <> "_" <> cName
                   lookupRes = Map.lookup prefixedKey aritiesMap
                   hasArgs = case map unwrapType lookupRes of
                     Just (Func _ _) -> true
                     _ -> false
                   suffix = if hasArgs then "(..)" else ""
               in if isValueEnum valueEnums modName actualClassName then
                    case stripCodegenWrappers a of
                      NeutralExpr (Accessor recBase (GetProp k))
                        | Just bNm <- localVarName recBase
                        , Just dr <- Map.lookup bNm reuseContext.directRecPtrVars
                        , Set.member k dr.fieldSet
                        , Just (FieldValueEnum fMod fEnum _) <- lookupRecordFieldKind reuseContext.typedRecordLayouts dr.structName k
                        , fMod == modName && fEnum == actualClassName && not hasArgs ->
                            "(" <> dr.ptrVar <> "." <> recordFieldIdent renames k <> " == (" <> enumName <> "::" <> cName <> " as u8))"
                      NeutralExpr (Accessor recBase (GetProp k))
                        | Just bNm <- localVarName recBase
                        , Just dr <- Map.lookup bNm reuseContext.directRecPtrVars
                        , Set.member k dr.fieldSet
                        , isNothing (lookupRecordFieldKind reuseContext.typedRecordLayouts dr.structName k)
                        , isNothing (lookupRecordRefFieldKind reuseContext.typedRecordLayouts dr.structName k) ->
                            "matches!(" <> dr.ptrVar <> "." <> recordFieldIdent renames k <> ".as_ref().unwrap().unwrap_class::<" <> enumName <> ">(), " <> enumName <> "::" <> cName <> suffix <> ")"
                      NeutralExpr (Accessor recBase (GetProp k))
                        | Just bNm <- localVarName recBase
                        , not (Map.member bNm reuseContext.unboxedVars)
                        , not (Map.member bNm reuseContext.unboxedRecStateVars)
                        , not (Map.member bNm reuseContext.directRecPtrVars)
                        , bTy <- inferTypeExpr currentMod aritiesMap globalClassFields bound recBase
                        , codegenExprTypeWithValueEnums valueEnums currentMod false bTy == "crate::UnknownType"
                        , Just rec <- closedRecordStruct reuseContext.typedRecordLayouts renames reuseContext.knownRecordShapes bTy
                        , Set.member k rec.fieldSet
                        , Just (FieldValueEnum fMod fEnum _) <- lookupRecordFieldKind reuseContext.typedRecordLayouts rec.structName k
                        , fMod == modName && fEnum == actualClassName && not hasArgs ->
                            let refE = if Set.member bNm reuseContext.borrowedRefValVars then bNm else "&(" <> bNm <> ")"
                            in "{ let __rb = " <> refE <> "; if let std::option::Option::Some(__rr) = purust_core::" <> rec.structName <> "::borrow_from_value(__rb) { __rr." <> recordFieldIdent renames k <> " == (" <> enumName <> "::" <> cName <> " as u8) } else { matches!(__rb.__purust_dyn_borrow_slow(" <> show k <> ").unwrap_class::<" <> enumName <> ">(), " <> enumName <> "::" <> cName <> ") } }"
                      NeutralExpr (Accessor recBase (GetProp k))
                        | Just bNm <- localVarName recBase
                        , not (Map.member bNm reuseContext.unboxedVars)
                        , not (Map.member bNm reuseContext.unboxedRecStateVars)
                        , not (Map.member bNm reuseContext.directRecPtrVars)
                        , bTy <- inferTypeExpr currentMod aritiesMap globalClassFields bound recBase
                        , codegenExprTypeWithValueEnums valueEnums currentMod false bTy == "crate::UnknownType"
                        , Just rec <- closedRecordStruct reuseContext.typedRecordLayouts renames reuseContext.knownRecordShapes bTy
                        , Set.member k rec.fieldSet
                        , isNothing (lookupRecordFieldKind reuseContext.typedRecordLayouts rec.structName k)
                        , isNothing (lookupRecordRefFieldKind reuseContext.typedRecordLayouts rec.structName k) ->
                            let refE = if Set.member bNm reuseContext.borrowedRefValVars then bNm else "&(" <> bNm <> ")"
                            in "{ let __rb = " <> refE <> "; if let std::option::Option::Some(__rr) = purust_core::" <> rec.structName <> "::borrow_from_value(__rb) { matches!(__rr." <> recordFieldIdent renames k <> ".as_ref().unwrap().unwrap_class::<" <> enumName <> ">(), " <> enumName <> "::" <> cName <> suffix <> ") } else { matches!(__rb.__purust_dyn_borrow_slow(" <> show k <> ").unwrap_class::<" <> enumName <> ">(), " <> enumName <> "::" <> cName <> suffix <> ") } }"
                      NeutralExpr (Accessor recBase (GetProp k))
                        | NeutralExpr (Accessor mbBase (GetCtorField (Qualified mbMod1 _) _ (ProperName "Maybe") (Ident "Just") _ 0)) <- stripCodegenWrappers recBase
                        , mbMod1 == Just (ModuleName "Data.Maybe") || (isNothing mbMod1 && currentMod == "Data_Maybe")
                        , Just mbNm <- localVarName mbBase
                        , Just refE <- (case Map.lookup mbNm reuseContext.unboxedVars of
                            Just UnboxedMaybeRef -> Just ("(match " <> mbNm <> " { std::option::Option::Some(__uf) => __uf, _ => unreachable!() })")
                            Just (UnboxedMaybe fTy) | codegenExprTypeWithValueEnums valueEnums currentMod false fTy == "crate::UnknownType" ->
                              Just ("(match &" <> mbNm <> " { std::option::Option::Some(ref __uf) => __uf, _ => unreachable!() })")
                            _ -> Nothing)
                        , bTy <- inferTypeExpr currentMod aritiesMap globalClassFields bound recBase
                        , codegenExprTypeWithValueEnums valueEnums currentMod false bTy == "crate::UnknownType"
                        , Just rec <- closedRecordStruct reuseContext.typedRecordLayouts renames reuseContext.knownRecordShapes bTy
                        , Set.member k rec.fieldSet ->
                            case lookupRecordFieldKind reuseContext.typedRecordLayouts rec.structName k, lookupRecordRefFieldKind reuseContext.typedRecordLayouts rec.structName k of
                              Just (FieldValueEnum fMod fEnum _), _ | fMod == modName && fEnum == actualClassName && not hasArgs ->
                                "{ let __rb = " <> refE <> "; if let std::option::Option::Some(__rr) = purust_core::" <> rec.structName <> "::borrow_from_value(__rb) { __rr." <> recordFieldIdent renames k <> " == (" <> enumName <> "::" <> cName <> " as u8) } else { matches!(__rb.__purust_dyn_borrow_slow(" <> show k <> ").unwrap_class::<" <> enumName <> ">(), " <> enumName <> "::" <> cName <> ") } }"
                              Nothing, Nothing ->
                                "{ let __rb = " <> refE <> "; if let std::option::Option::Some(__rr) = purust_core::" <> rec.structName <> "::borrow_from_value(__rb) { matches!(__rr." <> recordFieldIdent renames k <> ".as_ref().unwrap().unwrap_class::<" <> enumName <> ">(), " <> enumName <> "::" <> cName <> suffix <> ") } else { matches!(__rb.__purust_dyn_borrow_slow(" <> show k <> ").unwrap_class::<" <> enumName <> ">(), " <> enumName <> "::" <> cName <> suffix <> ") } }"
                              _, _ ->
                                let boxedA = boxUnbox renames valueEnums globalClassFields currentMod (ADT className fqn []) aTy (mkAStrRaw unit)
                                in "matches!((" <> boxedA <> "), " <> enumName <> "::" <> cName <> suffix <> ")"
                      _ ->
                        let boxedA = boxUnbox renames valueEnums globalClassFields currentMod (ADT className fqn []) aTy (mkAStrRaw unit)
                        in "matches!((" <> boxedA <> "), " <> enumName <> "::" <> cName <> suffix <> ")"
                  else
                    let matchEnumName = case reuseContext.activeArena of
                          Just ar | modName == currentMod && sanitizeIdent actualClassName == ar.adt.rustEnumName && isArenaValueExpr ar valueEnums currentMod reuseContext aritiesMap globalClassFields bound a ->
                            "crate::" <> ar.adt.arenaEnumName
                          _ -> enumName
                    in if isStandardMapAdtIn aritiesMap modName actualClassName && (cName == "Leaf" || cName == "Node") then
                         let mapPfx = if currentMod == "Data_Map_Internal" then "crate::" else "Purs_Data_Map_Internal::"
                         in emitBorrowedAdtRaw a modName actualClassName matchEnumName alive (\refExpr ->
                              (if cName == "Node" then "!" else "") <> mapPfx <> "__purust_map_is_empty(" <> refExpr <> ")")
                       else case modName == "Data_Maybe" && actualClassName == "Maybe" && (cName == "Just" || cName == "Nothing"), stripCodegenWrappers a of
                         true, NeutralExpr (Accessor outerBase (GetCtorField (Qualified oMbMod _) _ (ProperName oTy) (Ident oCn) _ oIdx))
                           | oMod <- case oMbMod of
                               Just (ModuleName mn) -> String.replaceAll (Pattern ".") (Replacement "_") mn
                               Nothing -> currentMod
                           , isNothing (matchStackListHeadAccess currentMod reuseContext.stackListParams a)
                           , isNothing (matchUnboxedVarAccess currentMod reuseContext.unboxedVars a)
                           , isNothing (localVarName outerBase >>= \nm -> Map.lookup nm reuseContext.borrowedTupleVars)
                           , isNothing (localVarName outerBase >>= \nm -> Map.lookup nm reuseContext.unboxedVars)
                           , EnumFieldMaybe _ <- lookupEnumFieldKindCtx reuseContext renames valueEnums aritiesMap globalClassFields oMod oTy oCn oIdx ->
                               let oEnum = if oMod == currentMod then "crate::" <> sanitizeIdent oTy else "Purs_" <> oMod <> "::" <> sanitizeIdent oTy
                                   oCtor = sanitizeIdent oCn
                                   oMatchArgs = String.joinWith ", " (map (\i -> if i == oIdx then "ref __ef_m" else "_") (Array.range 0 oIdx)) <> ", .."
                                   chk = if cName == "Just" then "__ef_m.is_some()" else "__ef_m.is_none()"
                               in emitBorrowedAdt outerBase oMod oTy oEnum alive (\refExpr ->
                                    "{ match " <> refExpr <> " { " <> oEnum <> "::" <> oCtor <> "(" <> oMatchArgs <> ") => " <> chk <> ", _ => unreachable!() } }")
                         _, _ ->
                           emitBorrowedAdt a modName actualClassName matchEnumName alive (\refExpr ->
                             "matches!(" <> refExpr <> ", " <> matchEnumName <> "::" <> cName <> suffix <> ")")
            _ -> "(" <> boxUnbox renames valueEnums globalClassFields currentMod Any aTy (mkAStrRaw unit) <> ".__purust_ctor_tag() == \"" <> ctorName <> "\")"
