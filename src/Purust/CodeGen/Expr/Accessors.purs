-- | Record property (`GetProp`) and constructor field (`GetCtorField`) accessor emission arms.
module Purust.CodeGen.Expr.Accessors
  ( emitAccessorPropArm
  , emitAccessorCtorFieldArm
  ) where

import Prelude
import PureScript.Backend.Optimizer.Syntax (BackendSyntax(..), BackendAccessor(..))
import PureScript.Backend.Optimizer.Semantics (NeutralExpr(..))
import Purust.Analysis.RecordLayouts (RecordFieldKind(..), RecordRefFieldKind(..), fieldKindBoxExpr, fieldKindMatchesType, fieldKindReadExpr, fieldKindUnwrapFromValue, lookupRecordFieldKind, lookupRecordRefFieldKind, refFieldBoxExpr, refFieldTakeBoxExpr)
import Purust.DataLayout (isValueEnum)
import PureScript.Backend.Optimizer.CoreFn (ExprType(..), Ident(..), Literal(..), ModuleName(..), ProperName(..), Qualified(..))
import Data.String as String
import Data.String.CodeUnits as SCU
import Data.Array as Array
import Data.Array.NonEmpty as NonEmptyArray
import Data.Tuple (Tuple(..))
import Data.Set as Set
import Data.Map as Map
import Data.String.Pattern (Pattern(..), Replacement(..))
import Data.Maybe (Maybe(..), fromMaybe, isJust, isNothing, maybe)
import Purust.CodeGen.Types (UnboxedRetKind(..), ExprCtx, WorklistSlotKind(..))
import Purust.Opt.LoopVecOpt (worklistSlotExprType)
import Purust.CodeGen.TypeRepr (isUnboxedRecordScalarTy, closedRecordStruct, unwrapType, codegenExprTypeWithValueEnums, boxUnbox, extractAllArgTypes, stripCodegenWrappers, directCallName, localVarName, freeVariables, fieldBase, recordFieldIdent, sanitizeIdent)
import Purust.CodeGen.Ir.Core (boxedTyForUnboxed, inferTypeExpr, isUnconvertedLocal, unboxRet)
import Purust.CodeGen.Ir.Analysis (argLoopContext, copyScalarType, matchUnboxedVarAccess, unboxedAccessFieldTy)
import Purust.CodeGen.Expr.RecordHelperInline (inlineLocalRecordHelperProp)
import Purust.CodeGen.List.Analysis (matchStackListHeadAccess)
import Purust.CodeGen.Loop.Analysis (isBorrowableLocal, matchUnboxedVarField)
import Purust.CodeGen.Expr.ArrayBorrow (emitCtorFieldArrayBorrow)
import Purust.CodeGen.Expr.Helpers (mkExprHelpers)
import Purust.CodeGen.Expr.LetBorrow (matchArrayIndexRead)
import Purust.CodeGen.ReuseContextOps (borrowValueLocalExpr, canBorrowLocalExpr, isDirectValueLocal)
import Purust.Opt.MapCowHelpers (isStandardMapAdtIn)
import Purust.Opt.ArenaRegion.Analysis (isArenaValueExpr, isRcInExpr)
import Purust.CodeGen.EnumFields (EnumFieldKind(..), enumFieldIsCopy, enumFieldMoveMaybePayload, enumFieldMoveToAbi, enumFieldMoveToUnboxedMaybe, enumFieldReadMaybePayloadRef, enumFieldReadToAbi, enumFieldReadToUnboxedMaybe, lookupEnumFieldKindCtx)


emitAccessorPropArm :: ExprCtx -> NeutralExpr -> String -> String
emitAccessorPropArm ctx@{ emitExpr, renames, valueEnums, currentMod, allZeroArity, reuseContext, boxCtx, mbLoop, aritiesMap, globalClassFields, bound, alive, expr } base k =
  let { emitBorrowedAdt } = mkExprHelpers ctx
  in
    case inlineLocalRecordHelperProp currentMod reuseContext.localRecordHelpers base k of
      Just inlinedField ->
        let resultTy = inferTypeExpr currentMod aritiesMap globalClassFields bound expr
            fRaw = emitExpr renames valueEnums currentMod allZeroArity reuseContext (argLoopContext mbLoop) aritiesMap globalClassFields bound alive false inlinedField
            fTy = inferTypeExpr currentMod aritiesMap globalClassFields bound inlinedField
        in boxUnbox renames valueEnums globalClassFields currentMod resultTy fTy fRaw
      Nothing ->
        let directUnboxedRecProj = case stripCodegenWrappers base of
              NeutralExpr (Local _ _)
                | Just bNm <- localVarName base
                , Just (UnboxedRecord fs) <- Map.lookup bNm reuseContext.unboxedVars
                , Just fIdx <- Array.findIndex (\(Tuple fk _) -> fk == k) fs
                , Just (Tuple _ fTy) <- Array.index fs fIdx ->
                    let resultTy = inferTypeExpr currentMod aritiesMap globalClassFields bound expr
                        isCopyField = case unwrapType fTy of
                          ADT className fqn _ ->
                            let mn = String.replaceAll (Pattern ".") (Replacement "_") (String.joinWith "_" (Array.dropEnd 1 fqn))
                            in isValueEnum valueEnums mn (fromMaybe className (Array.last fqn))
                          _ -> isUnboxedRecordScalarTy fTy
                        projExpr = if isCopyField || not (Set.member bNm alive) then "(" <> bNm <> "." <> show fIdx <> ")"
                                   else "(" <> bNm <> "." <> show fIdx <> ").clone()"
                    in Just (boxUnbox renames valueEnums globalClassFields currentMod resultTy fTy projExpr)
              NeutralExpr (App uFn uArgs)
                | Just fnNm <- directCallName currentMod uFn
                , Just fnUk@(UnboxedRecord fs) <- Map.lookup fnNm reuseContext.unboxedRetFns
                , Just fnTy <- Map.lookup fnNm aritiesMap
                , NonEmptyArray.length uArgs == Array.length (extractAllArgTypes fnTy)
                , Just fIdx <- Array.findIndex (\(Tuple fk _) -> fk == k) fs
                , Just (Tuple _ fTy) <- Array.index fs fIdx ->
                    let resultTy = inferTypeExpr currentMod aritiesMap globalClassFields bound expr
                        rawProj = "(" <> emitExpr renames valueEnums currentMod allZeroArity (boxCtx { targetUnboxedRet = Just fnUk }) (argLoopContext mbLoop) aritiesMap globalClassFields bound alive false base <> ")." <> show fIdx
                    in Just (boxUnbox renames valueEnums globalClassFields currentMod resultTy fTy rawProj)
              _ -> Nothing
        in case directUnboxedRecProj of
          Just uRecProj -> uRecProj
          Nothing ->
            let baseTy = inferTypeExpr currentMod aritiesMap globalClassFields bound base
                -- Opaque ADTs lowered to Value use dynamic fields even when their
                -- TAST annotation is nominal. Both access and unboxing must agree.
                nativeFields = case unwrapType baseTy of
                  ADT _ _ _ -> codegenExprTypeWithValueEnums valueEnums currentMod false baseTy /= "crate::UnknownType"
                  _ -> false
                operandType operand = codegenExprTypeWithValueEnums valueEnums currentMod false
                  (inferTypeExpr currentMod aritiesMap globalClassFields bound operand)
                canBorrowBase = if nativeFields
                  then isBorrowableLocal operandType base && canBorrowLocalExpr reuseContext base
                  else isUnconvertedLocal operandType base && operandType base == "crate::UnknownType"
                    && canBorrowLocalExpr reuseContext base
                aliveForBase = if canBorrowBase then Set.difference alive (freeVariables base) else alive
                borrowedRefBase = if not nativeFields then case localVarName base of
                    Just nm | Set.member nm reuseContext.borrowedRefValVars -> Just nm
                    _ -> Nothing
                  else Nothing
                resultTy = inferTypeExpr currentMod aritiesMap globalClassFields bound expr
                mbClosedBaseRec =
                  if nativeFields || reuseContext.devMode then Nothing
                  else case closedRecordStruct reuseContext.typedRecordLayouts renames reuseContext.knownRecordShapes baseTy of
                    Just r -> Just r
                    Nothing -> case stripCodegenWrappers base of
                      NeutralExpr (Accessor innerBase (GetCtorField (Qualified innerMbMod _) _ _ (Ident innerCtor) _ innerIdx))
                        | Just bNm <- localVarName innerBase
                        , Just payloadTy <- Map.lookup bNm reuseContext.knownValPayloadTys ->
                            let innerMod = case innerMbMod of
                                  Just (ModuleName mn) -> String.replaceAll (Pattern ".") (Replacement "_") mn
                                  Nothing -> currentMod
                                innerFqn = innerMod <> "_" <> sanitizeIdent innerCtor
                                innerElTy = case innerFqn, innerIdx, unwrapType payloadTy of
                                  "Data_Maybe_Just", 0, ADT _ _ [ t ] -> Just t
                                  "Data_Either_Left", 0, ADT _ _ [ l, _ ] -> Just l
                                  "Data_Either_Right", 0, ADT _ _ [ _, r ] -> Just r
                                  "Data_Tuple_Tuple", 0, ADT _ _ [ a, _ ] -> Just a
                                  "Data_Tuple_Tuple", 1, ADT _ _ [ _, b ] -> Just b
                                  "Data_List_Types_Cons", 0, ADT _ _ [ a ] -> Just a
                                  _, _, _ -> Nothing
                            in innerElTy >>= closedRecordStruct reuseContext.typedRecordLayouts renames reuseContext.knownRecordShapes
                      _ -> Nothing
                readStructField sn ptrVar =
                  let fIdent = recordFieldIdent renames k
                  in case lookupRecordFieldKind reuseContext.typedRecordLayouts sn k of
                    Just (FieldRecord childSn _ _)
                      | reuseContext.targetUnboxedRet == Just (UnboxedClosedRecord childSn) ->
                          "(" <> ptrVar <> "." <> fIdent <> ")"
                    Just fk ->
                      if fieldKindMatchesType fk resultTy then fieldKindReadExpr currentMod fk (ptrVar <> "." <> fIdent)
                      else boxUnbox renames valueEnums globalClassFields currentMod resultTy Any (fieldKindBoxExpr fk (ptrVar <> "." <> fIdent))
                    Nothing -> case lookupRecordRefFieldKind reuseContext.typedRecordLayouts sn k of
                      Just FieldString ->
                        if unwrapType resultTy == String then ptrVar <> "." <> fIdent <> ".clone()"
                        else boxUnbox renames valueEnums globalClassFields currentMod resultTy Any ("purust_core::Value::SharedString(" <> ptrVar <> "." <> fIdent <> ".clone())")
                      Just (FieldBoxedRecord childSn)
                        | reuseContext.targetUnboxedRet == Just (UnboxedClosedRecord childSn) ->
                            "(**" <> ptrVar <> "." <> fIdent <> ".as_ref().unwrap()).clone()"
                      Just FieldPerceus
                        | resRepr <- codegenExprTypeWithValueEnums valueEnums currentMod false resultTy
                        , String.indexOf (Pattern "std::rc::Rc<") resRepr == Just 0
                        , SCU.takeRight 1 resRepr == ">" ->
                            ptrVar <> "." <> fIdent <> ".as_ref().unwrap().downcast_perceus_ref::<" <> SCU.dropRight 1 (SCU.drop 12 resRepr) <> ">().unwrap().clone()"
                      Just rk ->
                        boxUnbox renames valueEnums globalClassFields currentMod resultTy Any (refFieldBoxExpr rk (ptrVar <> "." <> fIdent))
                      Nothing -> case unwrapType resultTy of
                        Int -> ptrVar <> "." <> fIdent <> ".as_ref().unwrap().unwrap_int()"
                        Number -> ptrVar <> "." <> fIdent <> ".as_ref().unwrap().unwrap_number()"
                        Boolean -> ptrVar <> "." <> fIdent <> ".as_ref().unwrap().unwrap_bool()"
                        Char -> ptrVar <> "." <> fIdent <> ".as_ref().unwrap().unwrap_char()"
                        String -> ptrVar <> "." <> fIdent <> ".as_ref().unwrap().unwrap_purs_string()"
                        _ -> boxUnbox renames valueEnums globalClassFields currentMod resultTy Any (ptrVar <> "." <> fIdent <> ".as_ref().unwrap().clone()")
                emitDirectFieldRead refExpr = case mbClosedBaseRec of
                  Just rec | Set.member k rec.fieldSet ->
                    let fIdent = recordFieldIdent renames k
                    in case lookupRecordFieldKind reuseContext.typedRecordLayouts rec.structName k of
                      Just (FieldRecord childSn _ _)
                        | reuseContext.targetUnboxedRet == Just (UnboxedClosedRecord childSn) ->
                            "{ let __rb = " <> refExpr <> "; if let std::option::Option::Some(__rr) = purust_core::" <> rec.structName <> "::borrow_from_value(__rb) { __rr." <> fIdent <> " } else { let __ub_v = __rb.__purust_dyn_get_slow(" <> show k <> "); if let std::option::Option::Some(__ub_r) = purust_core::" <> childSn <> "::borrow_from_value(&__ub_v) { *__ub_r } else { *__ub_v.__purust_materialize_" <> childSn <> "() } } }"
                      Just fk ->
                        if fieldKindMatchesType fk resultTy then
                          "{ let __rb = " <> refExpr <> "; if let std::option::Option::Some(__rr) = purust_core::" <> rec.structName <> "::borrow_from_value(__rb) { " <> fieldKindReadExpr currentMod fk ("__rr." <> fIdent) <> " } else { " <> fieldKindUnwrapFromValue currentMod fk ("__rb.__purust_dyn_get_slow(" <> show k <> ")") <> " } }"
                        else
                          let rawVal = "{ let __rb = " <> refExpr <> "; if let std::option::Option::Some(__rr) = purust_core::" <> rec.structName <> "::borrow_from_value(__rb) { " <> fieldKindBoxExpr fk ("__rr." <> fIdent) <> " } else { __rb.__purust_dyn_get_slow(" <> show k <> ") } }"
                          in boxUnbox renames valueEnums globalClassFields currentMod resultTy Any rawVal
                      Nothing -> case lookupRecordRefFieldKind reuseContext.typedRecordLayouts rec.structName k of
                        Just FieldString ->
                          if unwrapType resultTy == String then
                            "{ let __rb = " <> refExpr <> "; if let std::option::Option::Some(__rr) = purust_core::" <> rec.structName <> "::borrow_from_value(__rb) { __rr." <> fIdent <> ".clone() } else { (__rb.__purust_dyn_get_slow(" <> show k <> ")).into_purs_string() } }"
                          else
                            let rawVal = "{ let __rb = " <> refExpr <> "; if let std::option::Option::Some(__rr) = purust_core::" <> rec.structName <> "::borrow_from_value(__rb) { purust_core::Value::SharedString(__rr." <> fIdent <> ".clone()) } else { __rb.__purust_dyn_get_slow(" <> show k <> ") } }"
                            in boxUnbox renames valueEnums globalClassFields currentMod resultTy Any rawVal
                        Just (FieldBoxedRecord childSn)
                          | reuseContext.targetUnboxedRet == Just (UnboxedClosedRecord childSn) ->
                              "{ let __rb = " <> refExpr <> "; if let std::option::Option::Some(__rr) = purust_core::" <> rec.structName <> "::borrow_from_value(__rb) { (**__rr." <> fIdent <> ".as_ref().unwrap()).clone() } else { let __ub_v = __rb.__purust_dyn_get_slow(" <> show k <> "); if let std::option::Option::Some(__ub_r) = purust_core::" <> childSn <> "::borrow_from_value(&__ub_v) { (*__ub_r).clone() } else { *__ub_v.__purust_materialize_" <> childSn <> "() } } }"
                        Just FieldPerceus
                          | resRepr <- codegenExprTypeWithValueEnums valueEnums currentMod false resultTy
                          , String.indexOf (Pattern "std::rc::Rc<") resRepr == Just 0
                          , SCU.takeRight 1 resRepr == ">" ->
                              let inner = SCU.dropRight 1 (SCU.drop 12 resRepr)
                              in "{ let __rb = " <> refExpr <> "; if let std::option::Option::Some(__rr) = purust_core::" <> rec.structName <> "::borrow_from_value(__rb) { __rr." <> fIdent <> ".as_ref().unwrap().downcast_perceus_ref::<" <> inner <> ">().unwrap().clone() } else { (__rb.__purust_dyn_get_slow(" <> show k <> ")).into_class_shared::<" <> inner <> ">() } }"
                        Just rk ->
                          let rawVal = "{ let __rb = " <> refExpr <> "; if let std::option::Option::Some(__rr) = purust_core::" <> rec.structName <> "::borrow_from_value(__rb) { " <> refFieldBoxExpr rk ("__rr." <> fIdent) <> " } else { __rb.__purust_dyn_get_slow(" <> show k <> ") } }"
                          in boxUnbox renames valueEnums globalClassFields currentMod resultTy Any rawVal
                        Nothing -> case unwrapType resultTy of
                          Int -> "{ let __rb = " <> refExpr <> "; if let std::option::Option::Some(__rr) = purust_core::" <> rec.structName <> "::borrow_from_value(__rb) { __rr." <> fIdent <> ".as_ref().unwrap().unwrap_int() } else { (__rb.__purust_dyn_get_slow(" <> show k <> ")).unwrap_int() } }"
                          Number -> "{ let __rb = " <> refExpr <> "; if let std::option::Option::Some(__rr) = purust_core::" <> rec.structName <> "::borrow_from_value(__rb) { __rr." <> fIdent <> ".as_ref().unwrap().unwrap_number() } else { (__rb.__purust_dyn_get_slow(" <> show k <> ")).unwrap_number() } }"
                          Boolean -> "{ let __rb = " <> refExpr <> "; if let std::option::Option::Some(__rr) = purust_core::" <> rec.structName <> "::borrow_from_value(__rb) { __rr." <> fIdent <> ".as_ref().unwrap().unwrap_bool() } else { (__rb.__purust_dyn_get_slow(" <> show k <> ")).unwrap_bool() } }"
                          Char -> "{ let __rb = " <> refExpr <> "; if let std::option::Option::Some(__rr) = purust_core::" <> rec.structName <> "::borrow_from_value(__rb) { __rr." <> fIdent <> ".as_ref().unwrap().unwrap_char() } else { (__rb.__purust_dyn_get_slow(" <> show k <> ")).unwrap_char() } }"
                          String -> "{ let __rb = " <> refExpr <> "; if let std::option::Option::Some(__rr) = purust_core::" <> rec.structName <> "::borrow_from_value(__rb) { __rr." <> fIdent <> ".as_ref().unwrap().unwrap_purs_string() } else { (__rb.__purust_dyn_get_slow(" <> show k <> ")).into_purs_string() } }"
                          _ ->
                            let rawVal = "{ let __rb = " <> refExpr <> "; if let std::option::Option::Some(__rr) = purust_core::" <> rec.structName <> "::borrow_from_value(__rb) { __rr." <> fIdent <> ".as_ref().unwrap().clone() } else { __rb.__purust_dyn_get_slow(" <> show k <> ") } }"
                            in boxUnbox renames valueEnums globalClassFields currentMod resultTy Any rawVal
                  _ ->
                    if reuseContext.devMode then
                      boxUnbox renames valueEnums globalClassFields currentMod resultTy Any ("(" <> refExpr <> ").__purust_get_field(" <> show k <> ").expect(\"Missing record field\")")
                    else
                      boxUnbox renames valueEnums globalClassFields currentMod resultTy Any ("(" <> refExpr <> ").get_" <> fieldBase renames k <> "()")
                emitBorrowedValueBase depth target useRef
                  | depth >= 6 = Nothing
                  | Just acc <- matchUnboxedVarAccess currentMod reuseContext.unboxedVars target =
                      let rfVar = if depth == 0 then "__uf" else "__uf_" <> show depth
                          tupExpr = case acc.kind of
                            UnboxedRightTupleUnpacked tv _ _ -> tv
                            _ -> acc.varName
                      in case acc.kind, acc.path of
                        UnboxedMaybeRef, "some" ->
                          Just ("{ match " <> acc.varName <> " { std::option::Option::Some(" <> rfVar <> ") => " <> useRef rfVar <> ", _ => unreachable!() } }")
                        _, _ -> case unboxedAccessFieldTy acc of
                          Just fTy | codegenExprTypeWithValueEnums valueEnums currentMod true fTy == "crate::UnknownType" -> case acc.path of
                            "some" -> Just ("{ match " <> acc.varName <> " { std::option::Option::Some(ref " <> rfVar <> ") => " <> useRef rfVar <> ", _ => unreachable!() } }")
                            "left" -> Just ("{ match " <> acc.varName <> " { std::result::Result::Err(ref " <> rfVar <> ") => " <> useRef rfVar <> ", _ => unreachable!() } }")
                            "right" -> Just ("{ match " <> acc.varName <> " { std::result::Result::Ok(ref " <> rfVar <> ") => " <> useRef rfVar <> ", _ => unreachable!() } }")
                            "t0" -> Just (useRef ("(&" <> tupExpr <> ".0)"))
                            "t1" -> Just (useRef ("(&" <> tupExpr <> ".1)"))
                            "rt0" -> Just ("{ match " <> acc.varName <> " { std::result::Result::Ok((ref " <> rfVar <> ", _)) => " <> useRef rfVar <> ", _ => unreachable!() } }")
                            "rt1" -> Just ("{ match " <> acc.varName <> " { std::result::Result::Ok((_, ref " <> rfVar <> ")) => " <> useRef rfVar <> ", _ => unreachable!() } }")
                            _ -> Nothing
                          _ -> Nothing
                  | otherwise = case stripCodegenWrappers target of
                      NeutralExpr (Accessor innerBase (GetCtorField (Qualified innerMbMod _) _ (ProperName innerTyStr) (Ident innerCtor) _ innerIdx))
                        | isNothing (matchStackListHeadAccess currentMod reuseContext.stackListParams target)
                        , isNothing (matchUnboxedVarField renames valueEnums currentMod globalClassFields reuseContext.unboxedVars alive target) ->
                            let innerMod = case innerMbMod of
                                  Just (ModuleName mn) -> String.replaceAll (Pattern ".") (Replacement "_") mn
                                  Nothing -> currentMod
                            in case localVarName innerBase >>= \nm -> Map.lookup nm reuseContext.borrowedTupleVars of
                              Just tv ->
                                if innerMod == "Data_Tuple" && sanitizeIdent innerCtor == "Tuple" && ((innerIdx == 0 && not tv.kIsStr) || innerIdx == 1) then
                                  let tVar = if innerIdx == 0 then tv.kVar else tv.vVar
                                  in case Map.lookup tVar reuseContext.directRecPtrVars of
                                    Just dr ->
                                      if depth == 0 && Set.member k dr.fieldSet then
                                        Just (readStructField dr.structName dr.ptrVar)
                                      else Nothing
                                    Nothing -> Just (useRef tVar)
                                else Nothing
                              Nothing ->
                                if not (isValueEnum valueEnums innerMod innerTyStr) then
                                  let innerEnum = if innerMod == currentMod then "crate::" <> sanitizeIdent innerTyStr else "Purs_" <> innerMod <> "::" <> sanitizeIdent innerTyStr
                                      matchInnerEnum = case reuseContext.activeArena of
                                        Just ar | innerMod == currentMod && sanitizeIdent innerTyStr == ar.adt.rustEnumName && isArenaValueExpr ar valueEnums currentMod reuseContext aritiesMap globalClassFields bound innerBase ->
                                          "crate::" <> ar.adt.arenaEnumName
                                        _ -> innerEnum
                                      innerCtorFqn = innerMod <> "_" <> sanitizeIdent innerCtor
                                      innerFieldTy = case Map.lookup innerCtorFqn aritiesMap of
                                        Just cTy -> fromMaybe Any (Array.index (extractAllArgTypes cTy) innerIdx)
                                        Nothing -> Any
                                      innerFieldRepr = codegenExprTypeWithValueEnums valueEnums currentMod false innerFieldTy
                                      innerKind = lookupEnumFieldKindCtx reuseContext renames valueEnums aritiesMap globalClassFields innerMod innerTyStr innerCtor innerIdx
                                      rfVar = if depth == 0 then "__rf" else "__rf_" <> show depth
                                      innerMatchArgs = String.joinWith ", " (map (\i -> if i == innerIdx then "ref " <> rfVar else "_") (Array.range 0 innerIdx)) <> (if innerIdx >= 0 then ", .." else "")
                                  in case depth == 0, innerKind, mbClosedBaseRec of
                                    true, EnumFieldBoxedRecord sn, Just baseRec | baseRec.structName == sn && Set.member k baseRec.fieldSet ->
                                      Just (emitBorrowedAdt innerBase innerMod innerTyStr matchInnerEnum alive (\innerRef ->
                                        "{ match " <> innerRef <> " { " <> matchInnerEnum <> "::" <> sanitizeIdent innerCtor <> "(" <> innerMatchArgs <> ") => " <> readStructField sn rfVar <> ", _ => unreachable!() } }"))
                                    true, EnumFieldInlineRecord sn, Just baseRec | baseRec.structName == sn && Set.member k baseRec.fieldSet ->
                                      Just (emitBorrowedAdt innerBase innerMod innerTyStr matchInnerEnum alive (\innerRef ->
                                        "{ match " <> innerRef <> " { " <> matchInnerEnum <> "::" <> sanitizeIdent innerCtor <> "(" <> innerMatchArgs <> ") => " <> readStructField sn rfVar <> ", _ => unreachable!() } }"))
                                    _, EnumFieldDefault, _ | innerFieldRepr == "crate::UnknownType" || innerFieldRepr == "purust_core::Value" ->
                                      Just (emitBorrowedAdt innerBase innerMod innerTyStr matchInnerEnum alive (\innerRef ->
                                        "{ match " <> innerRef <> " { " <> matchInnerEnum <> "::" <> sanitizeIdent innerCtor <> "(" <> innerMatchArgs <> ") => " <> useRef rfVar <> ", _ => unreachable!() } }"))
                                    _, _, _ -> Nothing
                                else Nothing
                      NeutralExpr (Accessor innerBase (GetProp innerK))
                        | isNothing (inlineLocalRecordHelperProp currentMod reuseContext.localRecordHelpers innerBase innerK)
                        , isNothing (matchStackListHeadAccess currentMod reuseContext.stackListParams target)
                        , isNothing (matchUnboxedVarField renames valueEnums currentMod globalClassFields reuseContext.unboxedVars alive target) ->
                            let innerBaseTy = inferTypeExpr currentMod aritiesMap globalClassFields bound innerBase
                                innerNative = case unwrapType innerBaseTy of
                                  ADT _ _ _ -> codegenExprTypeWithValueEnums valueEnums currentMod false innerBaseTy /= "crate::UnknownType"
                                  _ -> false
                                innerIsSpecialLocal = case localVarName innerBase of
                                  Just nm ->
                                    Map.member nm reuseContext.unboxedVars
                                      || Map.member nm reuseContext.unboxedRecStateVars
                                      || Map.member nm reuseContext.scalarizedRecExitVars
                                      || Map.member nm reuseContext.borrowedTupleVars
                                      || Map.member nm reuseContext.localRecordHelpers
                                      || Set.member nm reuseContext.borrowedAdtVars
                                      || Set.member nm reuseContext.borrowedRcAdtVars
                                      || Set.member nm reuseContext.borrowedStrVars
                                      || Map.member nm reuseContext.intArraySliceVars
                                      || Map.member nm reuseContext.numArraySliceVars
                                      || Map.member nm reuseContext.stackListParams
                                  Nothing -> false
                                tupleDirectRec = case stripCodegenWrappers innerBase of
                                  NeutralExpr (Accessor tupBase (GetCtorField (Qualified tupMbMod _) _ _ (Ident tupCtor) _ tupIdx))
                                    | Just tv <- localVarName tupBase >>= \nm -> Map.lookup nm reuseContext.borrowedTupleVars
                                    , tupMod <- case tupMbMod of
                                        Just (ModuleName mn) -> String.replaceAll (Pattern ".") (Replacement "_") mn
                                        Nothing -> currentMod
                                    , tupMod == "Data_Tuple" && sanitizeIdent tupCtor == "Tuple" && ((tupIdx == 0 && not tv.kIsStr) || tupIdx == 1) ->
                                        Map.lookup (if tupIdx == 0 then tv.kVar else tv.vVar) reuseContext.directRecPtrVars
                                  _ -> Nothing
                                directRecMb = case localVarName innerBase >>= \nm -> Map.lookup nm reuseContext.directRecPtrVars of
                                  Just dr -> Just dr
                                  Nothing -> tupleDirectRec
                            in if innerNative || innerIsSpecialLocal || operandType innerBase /= "crate::UnknownType" then Nothing
                               else case directRecMb of
                                 Just dr
                                   | Set.member innerK dr.fieldSet ->
                                     case lookupRecordFieldKind reuseContext.typedRecordLayouts dr.structName innerK of
                                       Nothing -> case lookupRecordRefFieldKind reuseContext.typedRecordLayouts dr.structName innerK of
                                         Nothing ->
                                           Just (useRef (dr.ptrVar <> "." <> recordFieldIdent renames innerK <> ".as_ref().unwrap()"))
                                         Just (FieldBoxedRecord childSn)
                                           | depth == 0
                                           , Just baseRec <- mbClosedBaseRec
                                           , baseRec.structName == childSn
                                           , Set.member k baseRec.fieldSet ->
                                               Just ("{ let __br_c = " <> dr.ptrVar <> "." <> recordFieldIdent renames innerK <> ".as_deref().unwrap(); " <> readStructField childSn "__br_c" <> " }")
                                         _ -> Nothing
                                       Just (FieldRecord childSn _ _) | depth == 0 ->
                                         let cExpr = dr.ptrVar <> "." <> recordFieldIdent renames innerK <> "." <> recordFieldIdent renames k
                                         in case lookupRecordFieldKind reuseContext.typedRecordLayouts childSn k of
                                           Just (FieldRecord grandSn _ _) | reuseContext.targetUnboxedRet == Just (UnboxedClosedRecord grandSn) ->
                                             Just cExpr
                                           Just fk ->
                                             Just (if fieldKindMatchesType fk resultTy then fieldKindReadExpr currentMod fk cExpr
                                                   else boxUnbox renames valueEnums globalClassFields currentMod resultTy Any (fieldKindBoxExpr fk cExpr))
                                           Nothing -> Nothing
                                       _ -> Nothing
                                 _ -> case closedRecordStruct reuseContext.typedRecordLayouts renames reuseContext.knownRecordShapes innerBaseTy of
                                   Just innerRec
                                     | Set.member innerK innerRec.fieldSet
                                     , isNothing (lookupRecordFieldKind reuseContext.typedRecordLayouts innerRec.structName innerK) ->
                                         let dStr = show depth
                                             fIdent = recordFieldIdent renames innerK
                                             cowVar = "__purust_br_cow_" <> dStr
                                             rbVar = "__purust_br_rb_" <> dStr
                                             rrVar = "__purust_br_rr_" <> dStr
                                         in case lookupRecordRefFieldKind reuseContext.typedRecordLayouts innerRec.structName innerK of
                                           Just (FieldBoxedRecord childSn)
                                             | depth == 0
                                             , Just baseRec <- mbClosedBaseRec
                                             , baseRec.structName == childSn
                                             , Set.member k baseRec.fieldSet ->
                                                 let wrapDirect innerRef =
                                                       "{ let " <> rbVar <> " = " <> innerRef <> "; if let std::option::Option::Some(" <> rrVar <> ") = purust_core::" <> innerRec.structName <> "::borrow_from_value(" <> rbVar <> ") { let __br_c = " <> rrVar <> "." <> fIdent <> ".as_deref().unwrap(); " <> readStructField childSn "__br_c" <> " } else { let " <> cowVar <> " = " <> rbVar <> ".__purust_dyn_borrow_slow(" <> show innerK <> "); " <> useRef (cowVar <> ".as_ref()") <> " } }"
                                                 in case localVarName innerBase of
                                                   Just nm | Set.member nm reuseContext.borrowedRefValVars -> Just (wrapDirect nm)
                                                   Just nm | isUnconvertedLocal operandType innerBase && not (Map.member nm reuseContext.unboxedVars) && not (Map.member nm reuseContext.directRecPtrVars) -> Just (wrapDirect ("&(" <> nm <> ")"))
                                                   _ -> emitBorrowedValueBase (depth + 1) innerBase wrapDirect
                                           Nothing ->
                                             let wrapRef innerRef =
                                                   "{ let " <> cowVar <> ": std::borrow::Cow<'_, crate::UnknownType> = { let " <> rbVar <> " = " <> innerRef <> "; if let std::option::Option::Some(" <> rrVar <> ") = purust_core::" <> innerRec.structName <> "::borrow_from_value(" <> rbVar <> ") { std::borrow::Cow::Borrowed(" <> rrVar <> "." <> fIdent <> ".as_ref().unwrap()) } else { " <> rbVar <> ".__purust_dyn_borrow_slow(" <> show innerK <> ") } }; " <> useRef (cowVar <> ".as_ref()") <> " }"
                                             in case localVarName innerBase of
                                               Just nm | Set.member nm reuseContext.borrowedRefValVars -> Just (wrapRef nm)
                                               Just nm | isUnconvertedLocal operandType innerBase && not (Map.member nm reuseContext.unboxedVars) && not (Map.member nm reuseContext.directRecPtrVars) -> Just (wrapRef ("&(" <> nm <> ")"))
                                               _ -> emitBorrowedValueBase (depth + 1) innerBase wrapRef
                                           _ -> Nothing
                                   _ -> Nothing
                      _ -> case matchArrayIndexRead currentMod target of
                        Just { arrE, idxE } ->
                          let idxCode = case stripCodegenWrappers idxE of
                                NeutralExpr (Lit (LitInt n)) | n >= 0 -> show n
                                _ ->
                                  let idxRaw = emitExpr renames valueEnums currentMod allZeroArity boxCtx (argLoopContext mbLoop) aritiesMap globalClassFields bound (Set.union alive (freeVariables arrE)) false idxE
                                  in boxUnbox renames valueEnums globalClassFields currentMod Int (inferTypeExpr currentMod aritiesMap globalClassFields bound idxE) idxRaw
                              dStr = show depth
                              idxVar = "__ai_i_" <> dStr
                              elVar = "__ai_el_" <> dStr
                              ownVar = "__ai_own_" <> dStr
                              wrapArrRef arrRef =
                                "{ if let std::option::Option::Some(" <> elVar <> ") = (" <> arrRef <> ").array_get_ref(" <> idxVar <> ") { " <> useRef elVar <> " } else { let " <> ownVar <> " = purust_core::cold_call(|| (" <> arrRef <> ").array_get(" <> idxVar <> ")); " <> useRef ("&" <> ownVar) <> " } }"
                          in case localVarName arrE of
                            Just arrNm | isDirectValueLocal reuseContext arrNm && operandType arrE == "crate::UnknownType" ->
                              case Map.lookup arrNm reuseContext.boxedArraySliceVars of
                                Just slVar -> Just (useRef ("&" <> slVar <> "[(" <> idxCode <> ") as usize]"))
                                Nothing ->
                                  let arrRef = borrowValueLocalExpr reuseContext arrNm
                                  in Just ("{ let " <> idxVar <> ": usize = (" <> idxCode <> ") as usize; " <> wrapArrRef arrRef <> " }")
                            _ -> map (\b -> "{ let " <> idxVar <> ": usize = (" <> idxCode <> ") as usize; " <> b <> " }") (emitCtorFieldArrayBorrow ctx arrE wrapArrRef)
                        Nothing -> Nothing
                borrowedCtorFieldBase = if not nativeFields && not reuseContext.devMode && operandType base == "crate::UnknownType" then
                    emitBorrowedValueBase 0 base emitDirectFieldRead
                  else Nothing
            in case borrowedCtorFieldBase of
              Just cfb -> cfb
              Nothing ->
                let urecPropMb = do
                      nm <- localVarName base
                      rs <- Map.lookup nm reuseContext.unboxedRecStateVars
                      f <- Array.find (\x -> x.prop == k) rs.fields
                      let valExpr =
                            if copyScalarType valueEnums currentMod f.ty || Set.member f.prop rs.movableFields then f.varName
                            else f.varName <> ".clone()"
                      pure (boxUnbox renames valueEnums globalClassFields currentMod resultTy f.ty valExpr)
                in if nativeFields then
                  let baseStr = emitExpr renames valueEnums currentMod allZeroArity reuseContext (argLoopContext mbLoop) aritiesMap globalClassFields bound aliveForBase false base
                  in "(" <> baseStr <> ")." <> recordFieldIdent renames k <> ".clone()"
                else if isJust urecPropMb then fromMaybe "" urecPropMb
                else case localVarName base >>= \nm -> case Map.lookup nm reuseContext.directRecPtrVars of
                  Just dr -> Just { structName: dr.structName, fieldSet: dr.fieldSet, ptrVar: dr.ptrVar, isUnboxedOwned: false }
                  Nothing -> case Map.lookup nm reuseContext.unboxedVars, mbClosedBaseRec of
                    Just (UnboxedClosedRecord sn), Just rec | rec.structName == sn ->
                      Just { structName: sn, fieldSet: rec.fieldSet, ptrVar: nm, isUnboxedOwned: not (Set.member nm alive) }
                    _, _ -> Nothing of
                  Just dr | Set.member k dr.fieldSet ->
                    let fIdent = recordFieldIdent renames k
                    in if not dr.isUnboxedOwned then
                         readStructField dr.structName dr.ptrVar
                       else case lookupRecordFieldKind reuseContext.typedRecordLayouts dr.structName k of
                         Just _ -> readStructField dr.structName dr.ptrVar
                         Nothing -> case lookupRecordRefFieldKind reuseContext.typedRecordLayouts dr.structName k of
                           Just FieldString ->
                             if unwrapType resultTy == String then "{ let mut __ucr = " <> dr.ptrVar <> "; std::mem::take(&mut __ucr." <> fIdent <> ") }"
                             else boxUnbox renames valueEnums globalClassFields currentMod resultTy Any ("{ let mut __ucr = " <> dr.ptrVar <> "; purust_core::Value::SharedString(std::mem::take(&mut __ucr." <> fIdent <> ")) }")
                           Just rk ->
                             boxUnbox renames valueEnums globalClassFields currentMod resultTy Any ("{ let mut __ucr = " <> dr.ptrVar <> "; " <> refFieldTakeBoxExpr rk ("__ucr." <> fIdent) <> " }")
                           Nothing -> case unwrapType resultTy of
                             Int -> dr.ptrVar <> "." <> fIdent <> ".as_ref().unwrap().unwrap_int()"
                             Number -> dr.ptrVar <> "." <> fIdent <> ".as_ref().unwrap().unwrap_number()"
                             Boolean -> dr.ptrVar <> "." <> fIdent <> ".as_ref().unwrap().unwrap_bool()"
                             Char -> dr.ptrVar <> "." <> fIdent <> ".as_ref().unwrap().unwrap_char()"
                             String -> "{ let mut __ucr = " <> dr.ptrVar <> "; std::mem::take(&mut __ucr." <> fIdent <> ").unwrap().into_purs_string() }"
                             _ -> boxUnbox renames valueEnums globalClassFields currentMod resultTy Any ("{ let mut __ucr = " <> dr.ptrVar <> "; std::mem::take(&mut __ucr." <> fIdent <> ").unwrap() }")
                  _ -> case borrowedRefBase of
                    Just nm -> emitDirectFieldRead nm
                    Nothing ->
                      let declFieldIsCopy = case unwrapType (inferTypeExpr currentMod aritiesMap globalClassFields bound base) of
                            Record (Row fs _) -> case Array.find (\(Tuple fk _) -> fk == k) fs of
                              Just (Tuple _ fTy) -> copyScalarType valueEnums currentMod fTy
                              Nothing -> false
                            _ -> false
                          deadMoveRead = case canBorrowBase, localVarName base, mbClosedBaseRec of
                            true, Just recNm, Just rec
                              | not declFieldIsCopy
                              , isNothing (lookupRecordFieldKind reuseContext.typedRecordLayouts rec.structName k)
                              , not (Set.member recNm alive)
                              , not (Set.member recNm reuseContext.borrowedRefValVars)
                              , not (Map.member recNm reuseContext.unboxedVars)
                              , not (Map.member recNm reuseContext.scalarizedRecExitVars)
                              , Set.member k rec.fieldSet ->
                                  let fIdent = recordFieldIdent renames k
                                  in case lookupRecordRefFieldKind reuseContext.typedRecordLayouts rec.structName k of
                                    Just FieldString -> case unwrapType resultTy of
                                      String ->
                                        Just ("{ let mut __purust_dm = " <> recNm <> "; match purust_core::" <> rec.structName <> "::try_unique_mut_in_value(&mut __purust_dm) { std::option::Option::Some(std::result::Result::Ok(__rm)) => std::mem::take(&mut __rm." <> fIdent <> "), std::option::Option::Some(std::result::Result::Err(__rr)) => __rr." <> fIdent <> ".clone(), std::option::Option::None => (__purust_dm.__purust_dyn_get_slow(" <> show k <> ")).into_purs_string() } }")
                                      _ ->
                                        let rawMoved = "{ let mut __purust_dm = " <> recNm <> "; match purust_core::" <> rec.structName <> "::try_unique_mut_in_value(&mut __purust_dm) { std::option::Option::Some(std::result::Result::Ok(__rm)) => purust_core::Value::SharedString(std::mem::take(&mut __rm." <> fIdent <> ")), std::option::Option::Some(std::result::Result::Err(__rr)) => purust_core::Value::SharedString(__rr." <> fIdent <> ".clone()), std::option::Option::None => __purust_dm.__purust_dyn_get_slow(" <> show k <> ") } }"
                                        in Just (boxUnbox renames valueEnums globalClassFields currentMod resultTy Any rawMoved)
                                    Just rk ->
                                      let rawMoved = "{ let mut __purust_dm = " <> recNm <> "; match purust_core::" <> rec.structName <> "::try_unique_mut_in_value(&mut __purust_dm) { std::option::Option::Some(std::result::Result::Ok(__rm)) => " <> refFieldTakeBoxExpr rk ("__rm." <> fIdent) <> ", std::option::Option::Some(std::result::Result::Err(__rr)) => " <> refFieldBoxExpr rk ("__rr." <> fIdent) <> ", std::option::Option::None => __purust_dm.__purust_dyn_get_slow(" <> show k <> ") } }"
                                      in Just (boxUnbox renames valueEnums globalClassFields currentMod resultTy Any rawMoved)
                                    Nothing -> case unwrapType resultTy of
                                      Int -> Nothing
                                      Number -> Nothing
                                      Boolean -> Nothing
                                      Char -> Nothing
                                      String ->
                                        let rawMoved = "{ let mut __purust_dm = " <> recNm <> "; match purust_core::" <> rec.structName <> "::try_unique_mut_in_value(&mut __purust_dm) { std::option::Option::Some(std::result::Result::Ok(__rm)) => std::mem::replace(&mut __rm." <> fIdent <> ", std::option::Option::Some(purust_core::Value::Unit)).unwrap().into_purs_string(), std::option::Option::Some(std::result::Result::Err(__rr)) => __rr." <> fIdent <> ".as_ref().unwrap().unwrap_purs_string(), std::option::Option::None => (__purust_dm.__purust_dyn_get_slow(" <> show k <> ")).into_purs_string() } }"
                                        in Just rawMoved
                                      _ ->
                                        let rawMoved = "{ let mut __purust_dm = " <> recNm <> "; match purust_core::" <> rec.structName <> "::try_unique_mut_in_value(&mut __purust_dm) { std::option::Option::Some(std::result::Result::Ok(__rm)) => std::mem::replace(&mut __rm." <> fIdent <> ", std::option::Option::Some(purust_core::Value::Unit)).unwrap(), std::option::Option::Some(std::result::Result::Err(__rr)) => __rr." <> fIdent <> ".as_ref().unwrap().clone(), std::option::Option::None => __purust_dm.__purust_dyn_get_slow(" <> show k <> ") } }"
                                        in Just (boxUnbox renames valueEnums globalClassFields currentMod resultTy Any rawMoved)
                            _, _, _ -> Nothing
                      in case deadMoveRead of
                        Just dm -> dm
                        Nothing ->
                          let baseStr = emitExpr renames valueEnums currentMod allZeroArity reuseContext (argLoopContext mbLoop) aritiesMap globalClassFields bound aliveForBase false base
                          in if reuseContext.devMode && not nativeFields then
                               boxUnbox renames valueEnums globalClassFields currentMod resultTy Any ("(" <> baseStr <> ").__purust_get_field(" <> show k <> ").expect(\"Missing record field\")")
                             else if operandType base == "crate::UnknownType" && isJust mbClosedBaseRec then
                               emitDirectFieldRead ("&(" <> baseStr <> ")")
                             else
                               boxUnbox renames valueEnums globalClassFields currentMod resultTy Any ("(" <> baseStr <> ").get_" <> fieldBase renames k <> "()")

emitAccessorCtorFieldArm :: ExprCtx -> NeutralExpr -> Maybe ModuleName -> ProperName -> Ident -> Int -> String
emitAccessorCtorFieldArm ctx@{ emitExpr, renames, valueEnums, currentMod, allZeroArity, reuseContext, boxCtx, mbLoop, aritiesMap, globalClassFields, bound, alive, expr } base mbMod (ProperName tyNameStr) (Ident ctorName) fieldIdx =
  let { emitBorrowedAdt, emitBorrowedAdtRaw } = mkExprHelpers ctx
  in
    let directUnboxedRightTuple = case reuseContext.targetUnboxedRet of
          Just (UnboxedTuple d0 d1) ->
            case matchUnboxedVarAccess currentMod reuseContext.unboxedVars expr of
              Just { varName, kind: UnboxedEitherTuple _ s0 s1, path: "right" } ->
                let c0 = boxUnbox renames valueEnums globalClassFields currentMod d0 s0
                    c1 = boxUnbox renames valueEnums globalClassFields currentMod d1 s1
                in if not (Set.member varName alive) then
                     Just ("{ match " <> varName <> " { std::result::Result::Ok((__u0, __u1)) => (" <> c0 "__u0" <> ", " <> c1 "__u1" <> "), _ => unreachable!() } }")
                   else
                     let v0 = if copyScalarType valueEnums currentMod s0 then "*__u0" else "__u0.clone()"
                         v1 = if copyScalarType valueEnums currentMod s1 then "*__u1" else "__u1.clone()"
                     in Just ("{ match " <> varName <> " { std::result::Result::Ok((ref __u0, ref __u1)) => (" <> c0 v0 <> ", " <> c1 v1 <> "), _ => unreachable!() } }")
              Just { varName, kind: UnboxedRightTupleUnpacked tv s0 s1, path: "right" } ->
                let c0 = boxUnbox renames valueEnums globalClassFields currentMod d0 s0
                    c1 = boxUnbox renames valueEnums globalClassFields currentMod d1 s1
                in if not (Set.member varName alive) then
                     Just ("{ let (__u0, __u1) = " <> tv <> "; (" <> c0 "__u0" <> ", " <> c1 "__u1" <> ") }")
                   else
                     let v0 = if copyScalarType valueEnums currentMod s0 then tv <> ".0" else tv <> ".0.clone()"
                         v1 = if copyScalarType valueEnums currentMod s1 then tv <> ".1" else tv <> ".1.clone()"
                     in Just ("(" <> c0 v0 <> ", " <> c1 v1 <> ")")
              _ -> Nothing
          _ -> Nothing
        directUnboxedTupleProj =
          let m = case mbMod of
                Just (ModuleName mn) -> String.replaceAll (Pattern ".") (Replacement "_") mn
                Nothing -> currentMod
          in if m == "Data_Tuple" && sanitizeIdent ctorName == "Tuple" && (fieldIdx == 0 || fieldIdx == 1) then
               case stripCodegenWrappers base of
                 NeutralExpr (App uFn uArgs)
                   | Just fnNm <- directCallName currentMod uFn
                   , Just fnUk@(UnboxedTuple t0 t1) <- Map.lookup fnNm reuseContext.unboxedRetFns
                   , Just fnTy <- Map.lookup fnNm aritiesMap
                   , NonEmptyArray.length uArgs == Array.length (extractAllArgTypes fnTy) ->
                       let fTy = if fieldIdx == 0 then t0 else t1
                           rawProj = "(" <> emitExpr renames valueEnums currentMod allZeroArity (boxCtx { targetUnboxedRet = Just fnUk }) (argLoopContext mbLoop) aritiesMap globalClassFields bound alive false base <> ")." <> show fieldIdx
                       in Just (boxUnbox renames valueEnums globalClassFields currentMod Any fTy rawProj)
                 _ -> Nothing
             else Nothing
        wrapAcc code = case reuseContext.targetUnboxedRet of
          Just uk ->
            let actualTy = inferTypeExpr currentMod aritiesMap globalClassFields bound expr
            in unboxRet renames valueEnums globalClassFields currentMod uk (boxUnbox renames valueEnums globalClassFields currentMod (boxedTyForUnboxed uk) actualTy code)
          Nothing -> code
        directWlTuple = do
          bNm <- localVarName base
          uv <- Map.lookup bNm reuseContext.unboxedTupleElemVars
          let m = case mbMod of
                Just (ModuleName mn) -> String.replaceAll (Pattern ".") (Replacement "_") mn
                Nothing -> currentMod
          if m == "Data_Tuple" && sanitizeIdent tyNameStr == "Tuple" && sanitizeIdent ctorName == "Tuple" && (fieldIdx == 0 || fieldIdx == 1) then
            let resTy = inferTypeExpr currentMod aritiesMap globalClassFields bound expr
                Tuple slotVar slotKind = if fieldIdx == 0 then Tuple uv.fstVar uv.fstKind else Tuple uv.sndVar uv.sndKind
                rawCode = if slotKind == WlString then "purust_core::PursString::from_str_slice(" <> slotVar <> ".as_str())" else slotVar
            in Just (wrapAcc (boxUnbox renames valueEnums globalClassFields currentMod resTy (worklistSlotExprType slotKind) rawCode))
          else Nothing
        directEnumFieldOpt =
          let modName = case mbMod of
                Just (ModuleName mn) -> String.replaceAll (Pattern ".") (Replacement "_") mn
                Nothing -> currentMod
              cName = sanitizeIdent ctorName
              isBaseVirtual b = case localVarName b of
                Just nm -> Map.member nm reuseContext.borrowedTupleVars || Map.member nm reuseContext.unboxedVars || Map.member nm reuseContext.stackListParams
                Nothing -> false
              deadRcOf b oMod oTy oEnum isCopyF = case localVarName b of
                Just bNm
                  | not isCopyF
                  , not (isStandardMapAdtIn aritiesMap oMod oTy)
                  , not (Set.member bNm alive)
                  , not (Set.member bNm reuseContext.borrowedAdtVars)
                  , not (Set.member bNm reuseContext.borrowedRcAdtVars)
                  , not (Map.member bNm reuseContext.unboxedVars)
                  , not (Map.member bNm reuseContext.downcastAdtVars)
                  , Just bTy <- Map.lookup bNm bound
                  , codegenExprTypeWithValueEnums valueEnums currentMod false bTy == ("std::rc::Rc<" <> oEnum <> ">") -> Just bNm
                _ -> Nothing
          in case modName == "Data_Maybe" && cName == "Just" && fieldIdx == 0 && not (isBaseVirtual base), stripCodegenWrappers base of
            true, NeutralExpr (Accessor outerBase (GetCtorField (Qualified oMbMod _) _ (ProperName oTy) (Ident oCn) _ oIdx))
              | not (isBaseVirtual outerBase)
              , oMod <- case oMbMod of
                  Just (ModuleName mn) -> String.replaceAll (Pattern ".") (Replacement "_") mn
                  Nothing -> currentMod
              , EnumFieldMaybe inner <- lookupEnumFieldKindCtx reuseContext renames valueEnums aritiesMap globalClassFields oMod oTy oCn oIdx ->
                  let oEnum = if oMod == currentMod then "crate::" <> sanitizeIdent oTy else "Purs_" <> oMod <> "::" <> sanitizeIdent oTy
                      oCtor = sanitizeIdent oCn
                      oRefArgs = String.joinWith ", " (map (\i -> if i == oIdx then "ref __ef" else "_") (Array.range 0 oIdx)) <> ", .."
                      oMoveArgs = String.joinWith ", " (map (\i -> if i == oIdx then "__ef" else "_") (Array.range 0 oIdx)) <> ", .."
                      refRead = enumFieldReadMaybePayloadRef renames valueEnums globalClassFields currentMod inner "__ef"
                      moveRead = enumFieldMoveMaybePayload renames valueEnums globalClassFields currentMod inner "__ef"
                      rawCode = case deadRcOf outerBase oMod oTy oEnum (enumFieldIsCopy valueEnums currentMod (EnumFieldMaybe inner)) of
                        Just bNm -> "{ match std::rc::Rc::try_unwrap(" <> bNm <> ") { std::result::Result::Ok(" <> oEnum <> "::" <> oCtor <> "(" <> oMoveArgs <> ")) => " <> moveRead <> ", std::result::Result::Err(__rc) => match __rc.as_ref() { " <> oEnum <> "::" <> oCtor <> "(" <> oRefArgs <> ") => " <> refRead <> ", _ => unreachable!() }, _ => unreachable!() } }"
                        Nothing -> emitBorrowedAdt outerBase oMod oTy oEnum alive (\refExpr ->
                          "{ match " <> refExpr <> " { " <> oEnum <> "::" <> oCtor <> "(" <> oRefArgs <> ") => " <> refRead <> ", _ => unreachable!() } }")
                  in Just (wrapAcc rawCode)
            _, _ ->
              if isBaseVirtual base then Nothing
              else
                let fieldKind = lookupEnumFieldKindCtx reuseContext renames valueEnums aritiesMap globalClassFields modName tyNameStr ctorName fieldIdx
                    enumName = if modName == currentMod then "crate::" <> sanitizeIdent tyNameStr else "Purs_" <> modName <> "::" <> sanitizeIdent tyNameStr
                    matchArgs = String.joinWith ", " (map (\i -> if i == fieldIdx then "ref f" else "_") (Array.range 0 fieldIdx)) <> ", .."
                    moveArgs = String.joinWith ", " (map (\i -> if i == fieldIdx then "__mf" else "_") (Array.range 0 fieldIdx)) <> ", .."
                in case reuseContext.targetUnboxedRet, fieldKind of
                  Just (UnboxedMaybe dstTy), EnumFieldMaybe inner ->
                    let refRead = enumFieldReadToUnboxedMaybe renames valueEnums globalClassFields currentMod inner dstTy "f"
                        moveRead = enumFieldMoveToUnboxedMaybe renames valueEnums globalClassFields currentMod inner dstTy "__mf"
                    in Just $ case deadRcOf base modName tyNameStr enumName (enumFieldIsCopy valueEnums currentMod fieldKind) of
                      Just bNm -> "{ match std::rc::Rc::try_unwrap(" <> bNm <> ") { std::result::Result::Ok(" <> enumName <> "::" <> cName <> "(" <> moveArgs <> ")) => " <> moveRead <> ", std::result::Result::Err(__rc) => match __rc.as_ref() { " <> enumName <> "::" <> cName <> "(" <> matchArgs <> ") => " <> refRead <> ", _ => unreachable!() }, _ => unreachable!() } }"
                      Nothing -> emitBorrowedAdt base modName tyNameStr enumName alive (\refExpr ->
                        "{ match " <> refExpr <> " { " <> enumName <> "::" <> cName <> "(" <> matchArgs <> ") => " <> refRead <> ", _ => unreachable!() } }")
                  Just (UnboxedClosedRecord dstSn), EnumFieldInlineRecord sn | sn == dstSn ->
                    Just (emitBorrowedAdt base modName tyNameStr enumName alive (\refExpr ->
                      "{ match " <> refExpr <> " { " <> enumName <> "::" <> cName <> "(" <> matchArgs <> ") => *f, _ => unreachable!() } }"))
                  Just (UnboxedClosedRecord dstSn), EnumFieldBoxedRecord sn | sn == dstSn ->
                    Just $ case deadRcOf base modName tyNameStr enumName false of
                      Just bNm -> "{ match std::rc::Rc::try_unwrap(" <> bNm <> ") { std::result::Result::Ok(" <> enumName <> "::" <> cName <> "(" <> moveArgs <> ")) => perceus_ptr::PerceusPtr::unwrap_or_clone(__mf), std::result::Result::Err(__rc) => match __rc.as_ref() { " <> enumName <> "::" <> cName <> "(" <> matchArgs <> ") => (**f).clone(), _ => unreachable!() }, _ => unreachable!() } }"
                      Nothing -> emitBorrowedAdt base modName tyNameStr enumName alive (\refExpr ->
                        "{ match " <> refExpr <> " { " <> enumName <> "::" <> cName <> "(" <> matchArgs <> ") => (**f).clone(), _ => unreachable!() } }")
                  _, _ -> Nothing
    in case directWlTuple, directUnboxedRightTuple, directEnumFieldOpt of
      Just w, _, _ -> w
      Nothing, Just uRightCode, _ -> uRightCode
      Nothing, Nothing, Just efCode -> efCode
      Nothing, Nothing, Nothing -> wrapAcc $ case matchStackListHeadAccess currentMod reuseContext.stackListParams expr, matchUnboxedVarField renames valueEnums currentMod globalClassFields reuseContext.unboxedVars alive expr, directUnboxedTupleProj of
        Just sh, _, _ ->
          if sh.isInt then "crate::mk_int(" <> sh.sl.intValVar <> ")"
          else if not sh.sl.spec.payloadIsValue then
            let actualTy = inferTypeExpr currentMod aritiesMap globalClassFields bound expr
                rawHead =
                  if sh.sl.spec.payloadIsCopy then sh.sl.valVar <> ".unwrap()"
                  else if Set.member sh.sl.paramName alive then sh.sl.valVar <> ".as_ref().unwrap().clone()"
                  else sh.sl.valVar <> ".take().unwrap()"
            in boxUnbox renames valueEnums globalClassFields currentMod actualTy sh.sl.spec.payloadTy rawHead
          else if maybe false _.hasIntPayload sh.sl.unboxedAdt then
            if Set.member sh.sl.paramName alive || sh.sl.hasSame then sh.sl.valVar <> ".clone_val()" else sh.sl.valVar <> ".take()"
          else if Set.member sh.sl.paramName alive || sh.sl.hasSame then sh.sl.valVar <> ".clone()" else sh.sl.valVar
        Nothing, Just uFieldCode, _ -> uFieldCode
        Nothing, Nothing, Just tupProjCode -> tupProjCode
        Nothing, Nothing, Nothing ->
          let modName = case mbMod of
                Just (ModuleName mn) -> String.replaceAll (Pattern ".") (Replacement "_") mn
                Nothing -> currentMod
              enumName = if modName == currentMod then "crate::" <> sanitizeIdent tyNameStr else "Purs_" <> modName <> "::" <> sanitizeIdent tyNameStr
              cName = sanitizeIdent ctorName
              matchArgs = String.joinWith ", " (map (\i -> if i == fieldIdx then "ref f" else "_") (Array.range 0 fieldIdx)) <> (if fieldIdx >= 0 then ", .." else "")
          in case localVarName base >>= \nm -> Map.lookup (nm <> ":" <> cName <> ":" <> show fieldIdx) reuseContext.hoistedCtorFields of
            Just hf ->
              let actualTy = inferTypeExpr currentMod aritiesMap globalClassFields bound expr
              in boxUnbox renames valueEnums globalClassFields currentMod actualTy hf.fieldTy hf.varName
            Nothing -> case localVarName base >>= \nm -> Map.lookup nm reuseContext.borrowedTupleVars of
              Just tv | modName == "Data_Tuple" && cName == "Tuple" && (fieldIdx == 0 || fieldIdx == 1) ->
                if fieldIdx == 0 && tv.kIsStr then "purust_core::Value::String((" <> tv.kVar <> ").to_owned())"
                else if fieldIdx == 1 then
                  case Map.lookup tv.vVar reuseContext.directRecPtrVars of
                    Just dr -> "purust_core::" <> dr.structName <> "::into_value(*" <> dr.ptrVar <> ")"
                    Nothing -> "(" <> tv.vVar <> ").clone()"
                else "(" <> tv.kVar <> ").clone()"
              _ ->
                let arenaCtorFieldMb = case reuseContext.activeArena of
                      Just ar | modName == currentMod && sanitizeIdent tyNameStr == ar.adt.rustEnumName ->
                        let recSet = fromMaybe Set.empty (Map.lookup cName ar.adt.recFieldMap)
                            strSet = fromMaybe Set.empty (Map.lookup cName ar.adt.strFieldMap)
                            isRecField = Set.member fieldIdx recSet
                            isStrField = Set.member fieldIdx strSet
                        in if isArenaValueExpr ar valueEnums currentMod reuseContext aritiesMap globalClassFields bound base then
                             let arenaEnum = "crate::" <> ar.adt.arenaEnumName
                                 fExtract = if isRecField then "*f" else if isStrField then "purust_core::PursString::from_str_slice(*f)" else "f.clone()"
                             in Just (emitBorrowedAdt base modName tyNameStr arenaEnum alive (\refExpr ->
                                  "{ match " <> refExpr <> " { " <> arenaEnum <> "::" <> cName <> "(" <> matchArgs <> ") => " <> fExtract <> ", _ => unreachable!() } }"))
                           else if isRcInExpr ar currentMod base then
                             let fExtract = if isRecField then "f.__purust_to_arena(" <> ar.arenaVar <> ")" else "f.clone()"
                             in Just (emitBorrowedAdt base modName tyNameStr enumName alive (\refExpr ->
                                  "{ match " <> refExpr <> " { " <> enumName <> "::" <> cName <> "(" <> matchArgs <> ") => " <> fExtract <> ", _ => unreachable!() } }"))
                           else Nothing
                      _ -> Nothing
                    ctorFqn = modName <> "_" <> cName
                    declFieldTy = case Map.lookup ctorFqn aritiesMap of
                      Just cTy -> fromMaybe Any (Array.index (extractAllArgTypes cTy) fieldIdx)
                      Nothing -> Any
                    fieldKind = lookupEnumFieldKindCtx reuseContext renames valueEnums aritiesMap globalClassFields modName tyNameStr ctorName fieldIdx
                    refExtractExpr = enumFieldReadToAbi renames valueEnums globalClassFields currentMod fieldKind "f"
                    moveExtractExpr = enumFieldMoveToAbi renames valueEnums globalClassFields currentMod fieldKind "__mf"
                    deadRcMoveMb = case localVarName base of
                      Just bNm
                        | not (isStandardMapAdtIn aritiesMap modName tyNameStr)
                        , not (Set.member bNm alive)
                        , not (Set.member bNm reuseContext.borrowedAdtVars)
                        , not (Set.member bNm reuseContext.borrowedRcAdtVars)
                        , not (Map.member bNm reuseContext.unboxedVars)
                        , not (Map.member bNm reuseContext.downcastAdtVars)
                        , not (copyScalarType valueEnums currentMod declFieldTy)
                        , not (enumFieldIsCopy valueEnums currentMod fieldKind)
                        , Just bTy <- Map.lookup bNm bound
                        , codegenExprTypeWithValueEnums valueEnums currentMod false bTy == ("std::rc::Rc<" <> enumName <> ">") ->
                            let moveArgs = String.joinWith ", " (map (\i -> if i == fieldIdx then "__mf" else "_") (Array.range 0 fieldIdx)) <> (if fieldIdx >= 0 then ", .." else "")
                            in Just ("{ match std::rc::Rc::try_unwrap(" <> bNm <> ") { std::result::Result::Ok(" <> enumName <> "::" <> cName <> "(" <> moveArgs <> ")) => " <> moveExtractExpr <> ", std::result::Result::Err(__rc) => match __rc.as_ref() { " <> enumName <> "::" <> cName <> "(" <> matchArgs <> ") => " <> refExtractExpr <> ", _ => unreachable!() }, _ => unreachable!() } }")
                      _ -> Nothing
                in case arenaCtorFieldMb, deadRcMoveMb of
                  Just arenaCode, _ -> arenaCode
                  Nothing, Just moveCode -> moveCode
                  Nothing, Nothing ->
                    -- O(1) Map size read without normalizing non-AVL map variants to AVL.
                    if isStandardMapAdtIn aritiesMap modName tyNameStr && cName == "Node" && fieldIdx == 1 then
                      let mapPfx = if currentMod == "Data_Map_Internal" then "crate::" else "Purs_Data_Map_Internal::"
                      in emitBorrowedAdtRaw base modName tyNameStr enumName alive (\refExpr ->
                           mapPfx <> "__purust_map_sz(" <> refExpr <> ")")
                    else
                      -- Borrow `&Enum` directly via `unwrap_class` when `base` is boxed `Value`
                      -- (or a nested `GetCtorField` chain) to avoid transient `Rc::clone`s.
                      emitBorrowedAdt base modName tyNameStr enumName alive (\refExpr ->
                        "{ match " <> refExpr <> " { " <> enumName <> "::" <> cName <> "(" <> matchArgs <> ") => " <> refExtractExpr <> ", _ => unreachable!() } }")
