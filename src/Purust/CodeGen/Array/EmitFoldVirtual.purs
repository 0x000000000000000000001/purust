-- | Specialized FoldArray emitter fusing virtual array producers (range, map, filter, mapMaybe, zipWith) into direct loops.
module Purust.CodeGen.Array.EmitFoldVirtual
  ( tryEmitFoldVirtualProd
  ) where

import Prelude
import PureScript.Backend.Optimizer.Syntax (BackendAccessor(..), BackendOperator(..), BackendOperator1(..), BackendOperator2(..), BackendOperatorNum(..), BackendOperatorOrd(..), BackendSyntax(..))
import PureScript.Backend.Optimizer.Semantics (NeutralExpr(..))
import PureScript.Backend.Optimizer.CoreFn (ExprType(..), Ident(..), Literal(..), ModuleName(..), ProperName(..), Qualified(..))
import Data.Array as Array
import Data.Array.NonEmpty as NonEmptyArray
import Data.Newtype (unwrap)
import Data.String as String
import Data.String.Pattern (Pattern(..), Replacement(..))
import Data.Tuple (Tuple(..))
import Data.Set as Set
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe, isJust, isNothing)
import Data.Int.Bits ((.&.))
import Purust.CodeGen.Types (ArrayIntrinsic(..), SortOrdKind(..))
import Purust.CodeGen.TypeRepr (arrayIntrinsicCall, arrayIntrinsicCallWithArities, boundNames, boxUnbox, codegenExprTypeWithValueEnums, directCallName, exprChildren, extractAbsParams, extractAllArgTypes, extractDirectAbsParams, freeVariables, localVarName, sanitizeIdent, stripCodegenWrappers, unwrapType)
import Purust.CodeGen.Array.AutoPar (ParOpKind(..), analyzeParBody, matchAssocIntFold, planFromCost, wrapParFoldRange, wrapParFoldSlice)
import Purust.CodeGen.Array.AutoParCaps (analyzeParBodyWithCaps, applyParSliceCaps, wrapParSliceCaptures)
import Purust.CodeGen.Array.AutoGpu (tryPlanGpuFoldRange, tryPlanGpuFoldSlice, wrapGpu3TierFoldI32Range, wrapGpu3TierFoldI32Slice, wrapGpuResidentFoldI32Native)
import Purust.CodeGen.Array.AutoGpuRecords (tryEmitFlatIntRecRangeFold)
import Purust.CodeGen.Ir.Core (allDirectRecPropsValid, bodyTooLargeOrNestedForInt32, bodyUsesInt32Ops, enterClosureScope, inferTypeExpr, isNativeInt32Expr, unsafeInt32Vars)
import Purust.CodeGen.Expr.AbsEmit (emitInt32Expr)
import Purust.CodeGen.Array.EmitFoldTypes (FoldCtx)
import Purust.CodeGen.Array.EmitUnfold (emitMapValuesBuild, matchMapValuesFold)

tryEmitFoldVirtualProd :: FoldCtx -> Maybe String
tryEmitFoldVirtualProd fc =
  let
    { emitExpr, renames, valueEnums, currentMod, allZeroArity, aritiesMap, globalClassFields, bound, alive, isRight, fExpr, arr, boxToWithAlive, accTy, elTy, accTyStr, initCode, body, accParam, elParam, borrowStrEl, borrowAdtTy, borrowScalarSliceMethod, borrowRecordEl, cleanedReuse, stepReuseContext, loopBound, loopAlive, bindAcc, mkStepBody, boxedBindEl, sliceBindEl, strSliceBindEl, intBindEl, numBindEl } = fc
    matchSortProd e = case stripCodegenWrappers e of
      NeutralExpr (App pFn pArgs) -> case arrayIntrinsicCall currentMod false pFn (NonEmptyArray.toArray pArgs) of
        Just sp@(SortWithArray { isST: false }) -> Just sp
        Just sp@(SortArray { isST: false, ordKind: Just SortStrAsc }) -> Just sp
        _ -> Nothing
      NeutralExpr (UncurriedApp pFn pArgs) -> case arrayIntrinsicCall currentMod false pFn pArgs of
        Just sp@(SortWithArray { isST: false }) -> Just sp
        Just sp@(SortArray { isST: false, ordKind: Just SortStrAsc }) -> Just sp
        _ -> Nothing
      _ -> Nothing
    bindRefEl =
      if elParam == "_" then ""
      else case borrowAdtTy of
        Just adtTyStr -> "            let " <> elParam <> ": &" <> adtTyStr <> " = (__fl_el).unwrap_class::<" <> adtTyStr <> ">();\n"
        Nothing -> case borrowScalarSliceMethod of
          Just unwrapM -> "            let mut " <> elParam <> " = (__fl_el)." <> unwrapM <> "();\n"
          Nothing ->
            if borrowStrEl then strSliceBindEl
            else if borrowRecordEl then sliceBindEl
            else "            let mut " <> elParam <> " = " <> boxUnbox renames valueEnums globalClassFields currentMod elTy Any "__fl_el.clone()" <> ";\n"
    tryEmitFoldSort =
      if isRight then Nothing
      else case matchSortProd arr of
        Just (SortWithArray { ordKind, ordDict, keyFn, arr: innerArr }) ->
          let orderingPrefix = if currentMod == "Data_Ordering" then "crate::" else "Purs_Data_Ordering::"
              ordAdt = ADT "Ord" [ "Data", "Ord", "Ord" ] []
              keyTy = case ordKind of
                Just SortIntAsc -> Int
                Just SortIntDesc -> Int
                Just SortStrAsc -> String
                Just SortNumAsc -> Number
                Nothing -> Any
              keyTyStr = codegenExprTypeWithValueEnums valueEnums currentMod true keyTy
              foldAlive = Set.union alive (freeVariables fExpr)
              ordFree = if isNothing ordKind then freeVariables ordDict else Set.empty
              keyFree = freeVariables keyFn
              innerArrCode = boxToWithAlive Any bound (Set.union foldAlive (Set.union keyFree ordFree)) innerArr
              dictBind = case ordKind of
                Just _ -> ""
                Nothing -> "    let __sw_cmp = (" <> boxToWithAlive ordAdt bound (Set.union foldAlive keyFree) ordDict <> ").compare.clone();\n"
              Tuple fnBind keyExpr = case extractAbsParams 1 keyFn of
                Just (Tuple params kBody) ->
                  let p0 = fromMaybe "_" (Array.index params 0)
                      swElTy = fromMaybe Any (Array.index (extractAllArgTypes (inferTypeExpr currentMod aritiesMap globalClassFields bound keyFn)) 0)
                      kBound = if p0 /= "_" then Map.insert p0 swElTy bound else bound
                      kOuterFree = Set.delete p0 (freeVariables kBody)
                      kAlive = Set.delete p0 (Set.union foldAlive kOuterFree)
                      onlyRecPropSw targetVar = goSw
                        where
                        goSw ex = case stripCodegenWrappers ex of
                          NeutralExpr (Accessor base (GetProp _)) | localVarName base == Just targetVar -> true
                          NeutralExpr (Local mbId lvl) ->
                            let nm = case mbId of
                                  Just (Ident n) -> sanitizeIdent n
                                  Nothing -> "lvl_" <> show (unwrap lvl)
                            in nm /= targetVar
                          NeutralExpr (Abs _ _) -> not (Set.member targetVar (freeVariables ex))
                          NeutralExpr (UncurriedAbs _ _) -> not (Set.member targetVar (freeVariables ex))
                          NeutralExpr (UncurriedEffectAbs _ _) -> not (Set.member targetVar (freeVariables ex))
                          NeutralExpr (LetRec _ _ _) -> not (Set.member targetVar (freeVariables ex))
                          _ -> Array.all goSw (exprChildren ex)
                      swElRepr = codegenExprTypeWithValueEnums valueEnums currentMod true swElTy
                      borrowSwEl = p0 /= "_" && swElRepr == "crate::UnknownType" && onlyRecPropSw p0 kBody
                      swReuse = if borrowSwEl then cleanedReuse { borrowedRefValVars = Set.insert p0 cleanedReuse.borrowedRefValVars } else cleanedReuse
                      swUnwrapExpr = case unwrapType swElTy of
                        Int -> "__sw_el.unwrap_int()"
                        Number -> "__sw_el.unwrap_number()"
                        Boolean -> "__sw_el.unwrap_bool()"
                        Char -> "__sw_el.unwrap_char()"
                        Unit -> "()"
                        _ -> boxUnbox renames valueEnums globalClassFields currentMod swElTy Any "__sw_el.clone()"
                      bindP0 =
                        if p0 == "_" then ""
                        else if borrowSwEl then "let " <> p0 <> " = __sw_el; "
                        else "let mut " <> p0 <> " = " <> swUnwrapExpr <> "; "
                      kBodyCode =
                        let raw = emitExpr renames valueEnums currentMod allZeroArity swReuse Nothing aritiesMap globalClassFields kBound kAlive false kBody
                        in boxUnbox renames valueEnums globalClassFields currentMod keyTy (inferTypeExpr currentMod aritiesMap globalClassFields kBound kBody) raw
                  in Tuple "" ("{ " <> bindP0 <> kBodyCode <> " }")
                Nothing ->
                  let fnCode = boxToWithAlive (Func [ Any ] keyTy) bound foldAlive keyFn
                  in Tuple ("    let __sw_fn = " <> fnCode <> ";\n") "(__sw_fn)(__sw_el.clone())"
              sortStmt = case ordKind of
                Just SortIntAsc -> "    __sw_pairs.sort_unstable();\n"
                Just SortIntDesc -> "    __sw_pairs.sort_unstable_by(|__a, __b| __b.0.cmp(&__a.0).then_with(|| __a.1.cmp(&__b.1)));\n"
                Just SortStrAsc -> "    __sw_pairs.sort_unstable();\n"
                Just SortNumAsc -> "    __sw_pairs.sort_unstable_by(|__a, __b| (if __a.0 < __b.0 { std::cmp::Ordering::Less } else if __a.0 > __b.0 { std::cmp::Ordering::Greater } else { std::cmp::Ordering::Equal }).then_with(|| __a.1.cmp(&__b.1)));\n"
                Nothing -> "    __sw_pairs.sort_unstable_by(|__a, __b| match __sw_cmp(__a.0.clone(), __b.0.clone()) { " <> orderingPrefix <> "Ordering::LT => std::cmp::Ordering::Less, " <> orderingPrefix <> "Ordering::EQ => __a.1.cmp(&__b.1), " <> orderingPrefix <> "Ordering::GT => std::cmp::Ordering::Greater });\n"
              mbInnerMapFold = case stripCodegenWrappers innerArr of
                NeutralExpr (App pFn pArgs) -> case arrayIntrinsicCall currentMod false pFn (NonEmptyArray.toArray pArgs) of
                  Just (FromFoldableMapValuesArray mp) -> matchMapValuesFold renames currentMod cleanedReuse aritiesMap mp
                  _ -> Nothing
                NeutralExpr (UncurriedApp pFn pArgs) -> case arrayIntrinsicCall currentMod false pFn pArgs of
                  Just (FromFoldableMapValuesArray mp) -> matchMapValuesFold renames currentMod cleanedReuse aritiesMap mp
                  _ -> Nothing
                _ -> Nothing
          in case mbInnerMapFold of
            Just pf ->
              let buildCode = emitMapValuesBuild emitExpr renames valueEnums currentMod allZeroArity cleanedReuse Nothing aritiesMap globalClassFields bound (Set.union foldAlive (Set.union keyFree ordFree)) pf
                  sortEntriesStmt = case ordKind of
                    Just SortIntAsc -> "    __sw_entries.sort_unstable_by(|__a, __b| __a.0.cmp(&__b.0).then_with(|| __a.1.cmp(&__b.1)));\n"
                    Just SortIntDesc -> "    __sw_entries.sort_unstable_by(|__a, __b| __b.0.cmp(&__a.0).then_with(|| __a.1.cmp(&__b.1)));\n"
                    Just SortStrAsc -> "    __sw_entries.sort_unstable_by(|__a, __b| __a.0.cmp(&__b.0).then_with(|| __a.1.cmp(&__b.1)));\n"
                    Just SortNumAsc -> "    __sw_entries.sort_unstable_by(|__a, __b| (if __a.0 < __b.0 { std::cmp::Ordering::Less } else if __a.0 > __b.0 { std::cmp::Ordering::Greater } else { std::cmp::Ordering::Equal }).then_with(|| __a.1.cmp(&__b.1)));\n"
                    Nothing -> "    __sw_entries.sort_unstable_by(|__a, __b| match __sw_cmp(__a.0.clone(), __b.0.clone()) { " <> orderingPrefix <> "Ordering::LT => std::cmp::Ordering::Less, " <> orderingPrefix <> "Ordering::EQ => __a.1.cmp(&__b.1), " <> orderingPrefix <> "Ordering::GT => std::cmp::Ordering::Greater });\n"
              in case pf.mbScalarRec of
                Just sRec ->
                  let Tuple sFnBind sKeyExpr = case extractAbsParams 1 keyFn of
                        Just (Tuple params kBody) ->
                          let p0 = fromMaybe "_" (Array.index params 0)
                              swElTy = fromMaybe Any (Array.index (extractAllArgTypes (inferTypeExpr currentMod aritiesMap globalClassFields bound keyFn)) 0)
                              kBound = if p0 /= "_" then Map.insert p0 swElTy bound else bound
                              kOuterFree = Set.delete p0 (freeVariables kBody)
                              kAlive = Set.delete p0 (Set.union foldAlive kOuterFree)
                              swElRepr = codegenExprTypeWithValueEnums valueEnums currentMod true swElTy
                              onlyRecPropSw targetVar = goSw
                                where
                                goSw ex = case stripCodegenWrappers ex of
                                  NeutralExpr (Accessor base (GetProp _)) | localVarName base == Just targetVar -> true
                                  NeutralExpr (Local mbId lvl) ->
                                    let nm = case mbId of
                                          Just (Ident n) -> sanitizeIdent n
                                          Nothing -> "lvl_" <> show (unwrap lvl)
                                    in nm /= targetVar
                                  NeutralExpr (Abs _ _) -> not (Set.member targetVar (freeVariables ex))
                                  NeutralExpr (UncurriedAbs _ _) -> not (Set.member targetVar (freeVariables ex))
                                  NeutralExpr (UncurriedEffectAbs _ _) -> not (Set.member targetVar (freeVariables ex))
                                  NeutralExpr (LetRec _ _ _) -> not (Set.member targetVar (freeVariables ex))
                                  _ -> Array.all goSw (exprChildren ex)
                          in if p0 /= "_" && swElRepr == "crate::UnknownType" && onlyRecPropSw p0 kBody && allDirectRecPropsValid p0 sRec.fieldSet kBody then
                               let drReuse = cleanedReuse { directRecPtrVars = Map.insert p0 { structName: sRec.structName, fieldSet: sRec.fieldSet, ptrVar: "__sw_rr", isMut: false, stSlot: Nothing } cleanedReuse.directRecPtrVars }
                                   raw = emitExpr renames valueEnums currentMod allZeroArity drReuse Nothing aritiesMap globalClassFields kBound kAlive false kBody
                                   kCode = boxUnbox renames valueEnums globalClassFields currentMod keyTy (inferTypeExpr currentMod aritiesMap globalClassFields kBound kBody) raw
                               in Tuple "" ("{ let __sw_rr = &__mv; " <> kCode <> " }")
                             else
                               Tuple fnBind ("{ let __sw_box = purust_core::" <> sRec.structName <> "::into_value(__mv); let __sw_el = &__sw_box; " <> keyExpr <> " }")
                        Nothing ->
                          Tuple fnBind ("{ let __sw_box = purust_core::" <> sRec.structName <> "::into_value(__mv); let __sw_el = &__sw_box; " <> keyExpr <> " }")
                      directFoldBody =
                        if elParam == "_" || (borrowRecordEl && allDirectRecPropsValid elParam sRec.fieldSet body) then
                          let drStepReuse =
                                if elParam == "_" then stepReuseContext
                                else stepReuseContext
                                  { borrowedRefValVars = Set.delete elParam stepReuseContext.borrowedRefValVars
                                  , directRecPtrVars = Map.insert elParam { structName: sRec.structName, fieldSet: sRec.fieldSet, ptrVar: "__fl_rr", isMut: false, stSlot: Nothing } stepReuseContext.directRecPtrVars
                                  }
                              rawStep = emitExpr renames valueEnums currentMod allZeroArity drStepReuse Nothing aritiesMap globalClassFields loopBound loopAlive false body
                              convStep = boxUnbox renames valueEnums globalClassFields currentMod accTy (inferTypeExpr currentMod aritiesMap globalClassFields loopBound body) rawStep
                          in "        let __fl_rr = &__mv;\n" <> bindAcc <> "        __fl_acc = " <> convStep <> ";\n"
                        else
                          "        let __fl_box = purust_core::" <> sRec.structName <> "::into_value(__mv);\n        let __fl_el = &__fl_box;\n" <> bindAcc <> bindRefEl <> "        __fl_acc = " <> (mkStepBody unit) <> ";\n"
                  in Just ("{\n    let mut __fl_acc: " <> accTyStr <> " = " <> initCode <> ";\n" <> buildCode <> dictBind <> sFnBind <> "    let mut __sw_entries: std::vec::Vec<(" <> keyTyStr <> ", " <> pf.keyRustTy <> ", " <> sRec.structName <> ")> = __mv_hm.into_iter().map(|(__mk, __mv)| (" <> sKeyExpr <> ", __mk, __mv)).collect();\n" <> sortEntriesStmt <> "    for (_, _, __mv) in __sw_entries {\n" <> directFoldBody <> "    }\n    __fl_acc\n}")
                Nothing ->
                  Just ("{\n    let mut __fl_acc: " <> accTyStr <> " = " <> initCode <> ";\n" <> buildCode <> dictBind <> fnBind <> "    let mut __sw_entries: std::vec::Vec<(" <> keyTyStr <> ", " <> pf.keyRustTy <> ", crate::UnknownType)> = __mv_hm.into_iter().map(|(__mk, __mv)| ({ let __sw_el = &__mv; " <> keyExpr <> " }, __mk, __mv)).collect();\n" <> sortEntriesStmt <> "    for (_, _, __mv) in __sw_entries {\n        let __fl_el = &__mv;\n" <> bindAcc <> bindRefEl <> "        __fl_acc = " <> (mkStepBody unit) <> ";\n    }\n    __fl_acc\n}")
            Nothing ->
              Just ("{\n    let mut __fl_acc: " <> accTyStr <> " = " <> initCode <> ";\n    let __sw_arr = (" <> innerArrCode <> ").unwrap_array();\n" <> dictBind <> fnBind <> "    let __sw_len = __sw_arr.len();\n    let mut __sw_pairs: std::vec::Vec<(" <> keyTyStr <> ", usize)> = std::vec::Vec::with_capacity(__sw_len);\n    for (__sw_i, __sw_el) in __sw_arr.iter().enumerate() {\n        __sw_pairs.push((" <> keyExpr <> ", __sw_i));\n    }\n" <> sortStmt <> "    for (_, __sw_i) in __sw_pairs {\n        let __fl_el = &__sw_arr[__sw_i];\n" <> bindAcc <> bindRefEl <> "        __fl_acc = " <> (mkStepBody unit) <> ";\n    }\n    __fl_acc\n}")
        Just (SortArray { ordKind: Just SortStrAsc, arr: innerArr }) | borrowStrEl ->
          let innerArrCode = boxToWithAlive Any bound (Set.union alive (freeVariables fExpr)) innerArr
              stepBodyStr = mkStepBody unit
          in Just ("{\n    let mut __fl_acc: " <> accTyStr <> " = " <> initCode <> ";\n    let __sa_arr = " <> innerArrCode <> ";\n    if let std::option::Option::Some(__sa_slice) = __sa_arr.boxed_array_slice_now() {\n        let mut __sa_refs: std::vec::Vec<&str> = __sa_slice.iter().map(|__v| __v.unwrap_string_ref()).collect();\n        __sa_refs.sort_unstable();\n        for __fl_s in __sa_refs {\n" <> bindAcc <> "            let mut " <> elParam <> ": &str = __fl_s;\n            __fl_acc = " <> stepBodyStr <> ";\n        }\n    } else {\n        let mut __sa_out = __sa_arr.unwrap_array().as_ref().clone();\n        __sa_out.sort_by(|__sa_l, __sa_r| __sa_l.unwrap_string_ref().cmp(__sa_r.unwrap_string_ref()));\n        for __fl_el in __sa_out.iter() {\n" <> bindAcc <> strSliceBindEl <> "            __fl_acc = " <> stepBodyStr <> ";\n        }\n    }\n    __fl_acc\n}")
        _ -> Nothing
    isTupleCtor fnExpr =
      directCallName currentMod fnExpr == Just "Data_Tuple_Tuple"
        || case extractDirectAbsParams 2 fnExpr of
             Just (Tuple [ p0, p1 ] gb) -> case stripCodegenWrappers gb of
               NeutralExpr (CtorSaturated _ _ (ProperName "Tuple") (Ident "Tuple") [ Tuple _ e0, Tuple _ e1 ]) ->
                 localVarName e0 == Just p0 && localVarName e1 == Just p1
               _ -> false
             _ -> false
    onlyTupleFieldProj targetVar = goT
      where
      goT ex = case stripCodegenWrappers ex of
        NeutralExpr (Accessor b (GetCtorField (Qualified mbM _) _ _ (Ident cn) _ idx))
          | localVarName b == Just targetVar
          , m <- case mbM of
              Just (ModuleName mn) -> String.replaceAll (Pattern ".") (Replacement "_") mn
              Nothing -> currentMod
          , m == "Data_Tuple" && sanitizeIdent cn == "Tuple" && (idx == 0 || idx == 1) -> true
        NeutralExpr (Local mbId lvl) ->
          let nm = case mbId of
                Just (Ident n) -> sanitizeIdent n
                Nothing -> "lvl_" <> show (unwrap lvl)
          in nm /= targetVar
        NeutralExpr (Abs _ _) -> not (Set.member targetVar (freeVariables ex))
        NeutralExpr (UncurriedAbs _ _) -> not (Set.member targetVar (freeVariables ex))
        NeutralExpr (UncurriedEffectAbs _ _) -> not (Set.member targetVar (freeVariables ex))
        NeutralExpr (LetRec _ _ _) -> not (Set.member targetVar (freeVariables ex))
        _ -> Array.all goT (exprChildren ex)
    matchZipProd e = case stripCodegenWrappers e of
      NeutralExpr (App zFn zArgs)
        | directCallName currentMod zFn == Just "Data_Array_zip"
        , [ xs, ys ] <- NonEmptyArray.toArray zArgs ->
            Just { mbFn: Nothing, xs, ys }
        | (directCallName currentMod zFn == Just "Data_Array_zipWith" || directCallName currentMod zFn == Just "Data_Array_zipWithImpl")
        , [ g, xs, ys ] <- NonEmptyArray.toArray zArgs ->
            if isTupleCtor g then Just { mbFn: Nothing, xs, ys }
            else Just { mbFn: Just g, xs, ys }
      NeutralExpr (UncurriedApp zFn zArgs)
        | (directCallName currentMod zFn == Just "Data_Array_zipWith" || directCallName currentMod zFn == Just "Data_Array_zipWithImpl")
        , [ g, xs, ys ] <- zArgs ->
            if isTupleCtor g then Just { mbFn: Nothing, xs, ys }
            else Just { mbFn: Just g, xs, ys }
      _ -> Nothing
    tryEmitFoldZip =
      if isRight then Nothing
      else case matchZipProd arr of
        Nothing -> Nothing
        Just { mbFn: Nothing, xs, ys } ->
          let useVirtualTuple = elParam == "_" || onlyTupleFieldProj elParam body
          in if not useVirtualTuple then Nothing
             else
               let foldAlive = Set.union alive (freeVariables fExpr)
                   xsCode = boxToWithAlive Any bound (Set.union foldAlive (freeVariables ys)) xs
                   ysCode = boxToWithAlive Any bound foldAlive ys
                   tupReuse =
                     if elParam == "_" then cleanedReuse
                     else cleanedReuse { borrowedTupleVars = Map.insert elParam { kVar: "__zw_a", vVar: "__zw_b", kIsStr: false } cleanedReuse.borrowedTupleVars }
                   rawStep = emitExpr renames valueEnums currentMod allZeroArity tupReuse Nothing aritiesMap globalClassFields loopBound loopAlive false body
                   stepCode = boxUnbox renames valueEnums globalClassFields currentMod accTy (inferTypeExpr currentMod aritiesMap globalClassFields loopBound body) rawStep
               in Just $
                 "{\n    let mut __fl_acc: " <> accTyStr <> " = " <> initCode <> ";\n" <>
                 "    let __zw_xs = " <> xsCode <> ";\n" <>
                 "    let __zw_ys = " <> ysCode <> ";\n" <>
                 "    if let (std::option::Option::Some(__zw_sa), std::option::Option::Some(__zw_sb)) = (__zw_xs.boxed_array_slice_now(), __zw_ys.boxed_array_slice_now()) {\n" <>
                 "        let __zw_len = __zw_sa.len().min(__zw_sb.len());\n" <>
                 "        for __zw_i in 0..__zw_len {\n" <>
                 "            let __zw_a: &crate::UnknownType = &__zw_sa[__zw_i];\n" <>
                 "            let __zw_b: &crate::UnknownType = &__zw_sb[__zw_i];\n" <>
                 bindAcc <> "            __fl_acc = " <> stepCode <> ";\n" <>
                 "        }\n" <>
                 "    } else {\n" <>
                 "        let __zw_len = __zw_xs.array_len().min(__zw_ys.array_len());\n" <>
                 "        for __zw_i in 0..__zw_len {\n" <>
                 "            let __zw_ao = __zw_xs.array_get(__zw_i);\n" <>
                 "            let __zw_bo = __zw_ys.array_get(__zw_i);\n" <>
                 "            let __zw_a: &crate::UnknownType = &__zw_ao;\n" <>
                 "            let __zw_b: &crate::UnknownType = &__zw_bo;\n" <>
                 bindAcc <> "            __fl_acc = " <> stepCode <> ";\n" <>
                 "        }\n" <>
                 "    }\n" <>
                 "    __fl_acc\n}"
        Just { mbFn: Just g, xs, ys } ->
          if borrowStrEl || isJust borrowAdtTy || borrowRecordEl || isJust borrowScalarSliceMethod then Nothing
          else case extractDirectAbsParams 2 g of
            Just (Tuple [ p0, p1 ] gBody) | p0 == "_" || p0 /= p1 ->
              let gArgTys = extractAllArgTypes (inferTypeExpr currentMod aritiesMap globalClassFields bound g)
                  t0 = fromMaybe Any (Array.index gArgTys 0)
                  t1 = fromMaybe Any (Array.index gArgTys 1)
                  gFvs = Set.delete p0 (Set.delete p1 (freeVariables gBody))
                  foldAlive = Set.union alive (freeVariables fExpr)
                  xsCode = boxToWithAlive Any bound (Set.unions [ foldAlive, gFvs, freeVariables ys ]) xs
                  ysCode = boxToWithAlive Any bound (Set.union foldAlive gFvs) ys
                  gB0 = if p0 /= "_" then Map.insert p0 t0 bound else bound
                  gBound = if p1 /= "_" then Map.insert p1 t1 gB0 else gB0
                  gAlive = Set.delete p0 (Set.delete p1 (Set.union foldAlive gFvs))
                  gRaw = emitExpr renames valueEnums currentMod allZeroArity cleanedReuse Nothing aritiesMap globalClassFields gBound gAlive false gBody
                  gRetTy = inferTypeExpr currentMod aritiesMap globalClassFields gBound gBody
                  gValExpr = boxUnbox renames valueEnums globalClassFields currentMod elTy gRetTy gRaw
                  stepStr = mkStepBody unit
                  mkIterStep bind0 bind1 =
                    (if elParam /= "_" then
                       "            let mut " <> elParam <> " = { " <> bind0 <> bind1 <> gValExpr <> " };\n"
                     else
                       "            drop({ " <> bind0 <> bind1 <> gValExpr <> " });\n") <>
                    bindAcc <> "            __fl_acc = " <> stepStr <> ";\n"
                  bindGen0 = if p0 /= "_" then "let mut " <> p0 <> " = " <> boxUnbox renames valueEnums globalClassFields currentMod t0 Any "__zw_xs.array_get(__zw_i)" <> "; " else ""
                  bindGen1 = if p1 /= "_" then "let mut " <> p1 <> " = " <> boxUnbox renames valueEnums globalClassFields currentMod t1 Any "__zw_ys.array_get(__zw_i)" <> "; " else ""
                  genLoop =
                    "        let __zw_len = __zw_xs.array_len().min(__zw_ys.array_len());\n" <>
                    "        for __zw_i in 0..__zw_len {\n" <> mkIterStep bindGen0 bindGen1 <> "        }\n"
                  bodyBlock =
                    if unwrapType t0 == Int && unwrapType t1 == Int then
                      let bInt0 = if p0 /= "_" then "let mut " <> p0 <> ": i64 = __zw_a; " else ""
                          bInt1 = if p1 /= "_" then "let mut " <> p1 <> ": i64 = __zw_b; " else ""
                          intStep = mkIterStep bInt0 bInt1
                      in "    match (purust_core::IntItemsRef::from(&__zw_xs), purust_core::IntItemsRef::from(&__zw_ys)) {\n" <>
                         "        (purust_core::IntItemsRef::Ints32(__zw_sa), purust_core::IntItemsRef::Ints32(__zw_sb)) => {\n" <>
                         "            for (&__zw_a32, &__zw_b32) in __zw_sa.iter().zip(__zw_sb.iter()) {\n" <>
                         "                let __zw_a: i64 = __zw_a32 as i64; let __zw_b: i64 = __zw_b32 as i64;\n" <> intStep <> "            }\n        }\n" <>
                         "        (purust_core::IntItemsRef::Ints(__zw_sa), purust_core::IntItemsRef::Ints(__zw_sb)) => {\n" <>
                         "            for (&__zw_a, &__zw_b) in __zw_sa.iter().zip(__zw_sb.iter()) {\n" <> intStep <> "            }\n        }\n" <>
                         "        _ => {\n" <> genLoop <> "        }\n    }\n"
                    else if unwrapType t0 == Number && unwrapType t1 == Number then
                      let bNum0 = if p0 /= "_" then "let mut " <> p0 <> ": f64 = __zw_a; " else ""
                          bNum1 = if p1 /= "_" then "let mut " <> p1 <> ": f64 = __zw_b; " else ""
                          numStep = mkIterStep bNum0 bNum1
                      in "    match (purust_core::IntItemsRef::from(&__zw_xs), purust_core::IntItemsRef::from(&__zw_ys)) {\n" <>
                         "        (purust_core::IntItemsRef::Numbers(__zw_sa), purust_core::IntItemsRef::Numbers(__zw_sb)) => {\n" <>
                         "            for (&__zw_a, &__zw_b) in __zw_sa.iter().zip(__zw_sb.iter()) {\n" <> numStep <> "            }\n        }\n" <>
                         "        _ => {\n" <> genLoop <> "        }\n    }\n"
                    else
                      "    {\n" <> genLoop <> "    }\n"
              in Just $
                "{\n    let mut __fl_acc: " <> accTyStr <> " = " <> initCode <> ";\n" <>
                "    let __zw_xs = " <> xsCode <> ";\n" <>
                "    let __zw_ys = " <> ysCode <> ";\n" <>
                bodyBlock <> "    __fl_acc\n}"
            _ -> Nothing
  in case tryEmitFoldSort, tryEmitFoldZip of
    Just code, _ -> Just code
    Nothing, Just code -> Just code
    Nothing, Nothing -> if isRight || borrowStrEl || isJust borrowAdtTy || borrowRecordEl || isJust borrowScalarSliceMethod then Nothing
    else
      let matchRangeProd e = case stripCodegenWrappers e of
            NeutralExpr (UncurriedApp pFn pArgs)
              | directCallName currentMod pFn == Just "Data_Array_rangeImpl", [ lo, hi ] <- pArgs ->
                  Just { lo, hi, bidir: true }
            NeutralExpr (App pFn pArgs)
              | directCallName currentMod pFn == Just "Data_Array_range", [ lo, hi ] <- NonEmptyArray.toArray pArgs ->
                  Just { lo, hi, bidir: true }
            NeutralExpr (App pFn pArgs) -> case arrayIntrinsicCall currentMod false pFn (NonEmptyArray.toArray pArgs) of
              Just (EnumFromToIntArray lo hi) -> Just { lo, hi, bidir: false }
              _ -> Nothing
            NeutralExpr (UncurriedApp pFn pArgs) -> case arrayIntrinsicCall currentMod false pFn pArgs of
              Just (EnumFromToIntArray lo hi) -> Just { lo, hi, bidir: false }
              _ -> Nothing
            _ -> Nothing
          matchFilterProd e = case stripCodegenWrappers e of
            NeutralExpr (App pFn pArgs) -> case arrayIntrinsicCallWithArities aritiesMap currentMod false pFn (NonEmptyArray.toArray pArgs) of
              Just (FilterArray fp) -> Just fp
              _ -> Nothing
            NeutralExpr (UncurriedApp pFn pArgs) -> case arrayIntrinsicCallWithArities aritiesMap currentMod false pFn pArgs of
              Just (FilterArray fp) -> Just fp
              _ -> Nothing
            _ -> Nothing
          matchMapProd e = case stripCodegenWrappers e of
            NeutralExpr (App pFn pArgs) -> case arrayIntrinsicCallWithArities aritiesMap currentMod false pFn (NonEmptyArray.toArray pArgs) of
              Just (MapArray mp) -> Just mp
              _ -> Nothing
            NeutralExpr (UncurriedApp pFn pArgs) -> case arrayIntrinsicCallWithArities aritiesMap currentMod false pFn pArgs of
              Just (MapArray mp) -> Just mp
              _ -> Nothing
            _ -> Nothing
          emitRangeLoop { lo, hi, bidir } mbPred =
            if unwrapType elTy /= Int && unwrapType elTy /= Any then Nothing
            else
              let predAliveBase = Set.union alive (freeVariables fExpr)
                  extraPredFvs = fromMaybe Set.empty (map (\p -> Set.delete p.param (freeVariables p.body)) mbPred)
                  loCode = boxToWithAlive Int bound (Set.unions [ predAliveBase, extraPredFvs, freeVariables hi ]) lo
                  hiCode = boxToWithAlive Int bound (Set.union predAliveBase extraPredFvs) hi
                  elBind64 = if elParam /= "_" then
                    if unwrapType elTy == Int then "            let mut " <> elParam <> ": i64 = __rf_i;\n"
                    else "            let mut " <> elParam <> " = crate::mk_int(__rf_i);\n"
                    else ""
                  predCond64 = case mbPred of
                    Nothing -> ""
                    Just p ->
                      let pBound = if p.param /= "_" then Map.insert p.param p.ty bound else bound
                          pAlive = Set.delete p.param (Set.union predAliveBase extraPredFvs)
                          pBind = if p.param /= "_" then
                            if unwrapType p.ty == Int then "let mut " <> p.param <> ": i64 = __rf_i; "
                            else "let mut " <> p.param <> " = " <> boxUnbox renames valueEnums globalClassFields currentMod p.ty Any "crate::mk_int(__rf_i)" <> "; "
                            else ""
                          pRaw = emitExpr renames valueEnums currentMod allZeroArity cleanedReuse Nothing aritiesMap globalClassFields pBound pAlive false p.body
                          pTy = inferTypeExpr currentMod aritiesMap globalClassFields pBound p.body
                      in "{ " <> pBind <> boxUnbox renames valueEnums globalClassFields currentMod Boolean pTy pRaw <> " }"
                  step64 =
                    if predCond64 == "" then
                      bindAcc <> elBind64 <> "            __fl_acc = " <> (mkStepBody unit) <> ";\n"
                    else
                      "            if " <> predCond64 <> " {\n" <> bindAcc <> elBind64 <> "                __fl_acc = " <> (mkStepBody unit) <> ";\n            }\n"
                  loop64 =
                    "    if __rf_lo <= __rf_hi {\n" <>
                    "        for __rf_i in __rf_lo..=__rf_hi {\n" <> step64 <> "        }\n" <>
                    (if bidir then
                      "    } else {\n        for __rf_i in (__rf_hi..=__rf_lo).rev() {\n" <> step64 <> "        }\n    }\n"
                    else "    }\n")
                  canI32 =
                    unwrapType accTy == Int && unwrapType elTy == Int && accParam /= "_"
                      && not (bodyTooLargeOrNestedForInt32 body) && bodyUsesInt32Ops currentMod body
                      && let shadowed = boundNames body
                             unsafe = unsafeInt32Vars currentMod "" body
                             safeVar v = v /= "_" && not (Set.member v shadowed) && not (Set.member v unsafe)
                             s0 = Set.singleton accParam
                             s1 = if safeVar elParam then Set.insert elParam s0 else s0
                         in safeVar accParam && isNativeInt32Expr s1 body
                            && case mbPred of
                                 Nothing -> true
                                 Just p ->
                                   (unwrapType p.ty == Int || unwrapType p.ty == Any) && not (bodyTooLargeOrNestedForInt32 p.body)
                                     && let pSh = boundNames p.body
                                            pUn = unsafeInt32Vars currentMod "" p.body
                                        in p.param == "_" || (not (Set.member p.param pSh) && not (Set.member p.param pUn))
                  loopBody =
                    if not canI32 then loop64
                    else
                      let shadowed = boundNames body
                          unsafe = unsafeInt32Vars currentMod "" body
                          elIsI32 = elParam /= "_" && not (Set.member elParam shadowed) && not (Set.member elParam unsafe)
                          i32Vars = if elIsI32 then Set.fromFoldable [ accParam, elParam ] else Set.singleton accParam
                          i32Ctx = Just { name: "", params: [], view: Nothing, tco: false, impl: Nothing, captures: [], int32Vars: i32Vars }
                          stepI32 = emitInt32Expr emitExpr renames valueEnums currentMod allZeroArity stepReuseContext i32Ctx aritiesMap globalClassFields loopBound loopAlive body
                          bindAccI32 = "            let mut " <> accParam <> ": i32 = __fl_acc_i32;\n"
                          bindElI32 = if elParam /= "_" then
                            if elIsI32 then "            let mut " <> elParam <> ": i32 = __rf_i;\n"
                            else "            let mut " <> elParam <> ": i64 = __rf_i as i64;\n"
                            else ""
                          predCondI32 = case mbPred of
                            Nothing -> ""
                            Just p ->
                              let pSh = boundNames p.body
                                  pUn = unsafeInt32Vars currentMod "" p.body
                                  pIsI32 = p.param /= "_" && not (Set.member p.param pSh) && not (Set.member p.param pUn)
                                  pVars = if pIsI32 then Set.singleton p.param else Set.empty
                                  pCtx = Just { name: "", params: [], view: Nothing, tco: false, impl: Nothing, captures: [], int32Vars: pVars }
                                  pBound = if p.param /= "_" then Map.insert p.param Int bound else bound
                                  pAlive = Set.delete p.param (Set.union predAliveBase extraPredFvs)
                                  pBind = if p.param /= "_" then
                                    if pIsI32 then "let mut " <> p.param <> ": i32 = __rf_i; "
                                    else "let mut " <> p.param <> ": i64 = __rf_i as i64; "
                                    else ""
                                  pRaw = emitExpr renames valueEnums currentMod allZeroArity cleanedReuse pCtx aritiesMap globalClassFields pBound pAlive false p.body
                                  pRetTy = inferTypeExpr currentMod aritiesMap globalClassFields pBound p.body
                              in "{ " <> pBind <> boxUnbox renames valueEnums globalClassFields currentMod Boolean pRetTy pRaw <> " }"
                          matchStridePred p =
                            let isParam e = localVarName e == Just p.param
                                matchBitEq lhs rhs = case stripCodegenWrappers lhs, stripCodegenWrappers rhs of
                                  NeutralExpr (PrimOp (Op2 OpIntBitAnd a b)), NeutralExpr (Lit (LitInt r)) ->
                                    case isParam a, stripCodegenWrappers b, isParam b, stripCodegenWrappers a of
                                      true, NeutralExpr (Lit (LitInt mask)), _, _ | mask >= 1 && (mask .&. (mask + 1)) == 0 && r >= 0 && r <= mask ->
                                        Just { stride: mask + 1, rem: r, isPow2: true }
                                      _, _, true, NeutralExpr (Lit (LitInt mask)) | mask >= 1 && (mask .&. (mask + 1)) == 0 && r >= 0 && r <= mask ->
                                        Just { stride: mask + 1, rem: r, isPow2: true }
                                      _, _, _, _ -> Nothing
                                  NeutralExpr (PrimOp (Op2 (OpIntNum OpMod) a b)), NeutralExpr (Lit (LitInt r))
                                    | isParam a
                                    , NeutralExpr (Lit (LitInt m)) <- stripCodegenWrappers b
                                    , m >= 2 && m <= 256 && r >= 0 && r < m ->
                                        Just { stride: m, rem: r, isPow2: (m .&. (m - 1)) == 0 }
                                  NeutralExpr (App mFn mArgs), NeutralExpr (Lit (LitInt r))
                                    | directCallName currentMod mFn == Just "Data_EuclideanRing_intMod"
                                    , [ a, b ] <- NonEmptyArray.toArray mArgs
                                    , isParam a
                                    , NeutralExpr (Lit (LitInt m)) <- stripCodegenWrappers b
                                    , m >= 2 && m <= 256 && r >= 0 && r < m ->
                                        Just { stride: m, rem: r, isPow2: (m .&. (m - 1)) == 0 }
                                  _, _ -> Nothing
                                go e = case stripCodegenWrappers e of
                                  NeutralExpr (PrimOp (Op2 (OpIntOrd OpEq) a b)) ->
                                    case matchBitEq a b of
                                      Just x -> Just x
                                      Nothing -> matchBitEq b a
                                  NeutralExpr (PrimOp (Op2 (OpIntOrd OpNotEq) a b)) ->
                                    case matchBitEq a b of
                                      Just x | x.stride == 2 -> Just { stride: 2, rem: 1 - x.rem, isPow2: true }
                                      _ -> case matchBitEq b a of
                                        Just x | x.stride == 2 -> Just { stride: 2, rem: 1 - x.rem, isPow2: true }
                                        _ -> Nothing
                                  NeutralExpr (PrimOp (Op1 OpBooleanNot inner)) ->
                                    case go inner of
                                      Just x | x.stride == 2 -> Just { stride: 2, rem: 1 - x.rem, isPow2: true }
                                      _ -> Nothing
                                  _ -> Nothing
                            in if p.param == "_" then Nothing else go p.body
                          mbStride = mbPred >>= matchStridePred
                          step32Uncond = bindAccI32 <> bindElI32 <> "            __fl_acc_i32 = " <> stepI32 <> ";\n"
                          step32 =
                            if predCondI32 == "" then
                              step32Uncond
                            else
                              "            if " <> predCondI32 <> " {\n" <> bindAccI32 <> bindElI32 <> "                __fl_acc_i32 = " <> stepI32 <> ";\n            }\n"
                      in case mbStride of
                        Just st ->
                          let sLit = show st.stride <> "_i32"
                              rLit = show st.rem <> "_i32"
                              mLit = show (st.stride - 1) <> "_i32"
                              adjUp = if st.isPow2
                                then "(" <> rLit <> ".wrapping_sub(__rf_lo32)) & " <> mLit
                                else "(" <> rLit <> " - __rf_lo32.rem_euclid(" <> sLit <> ")).rem_euclid(" <> sLit <> ")"
                              adjDn = if st.isPow2
                                then "(__rf_lo32.wrapping_sub(" <> rLit <> ")) & " <> mLit
                                else "(__rf_lo32.rem_euclid(" <> sLit <> ") - " <> rLit <> ").rem_euclid(" <> sLit <> ")"
                          in "    if ((__fl_acc as i32) as i64) == __fl_acc && __rf_lo > (i32::MIN as i64 + " <> show st.stride <> ") && __rf_lo < (i32::MAX as i64 - " <> show st.stride <> ") && __rf_hi > (i32::MIN as i64 + " <> show st.stride <> ") && __rf_hi < (i32::MAX as i64 - " <> show st.stride <> ") {\n" <>
                             "        let mut __fl_acc_i32: i32 = __fl_acc as i32;\n" <>
                             "        let __rf_lo32: i32 = __rf_lo as i32;\n" <>
                             "        let __rf_hi32: i32 = __rf_hi as i32;\n" <>
                             "        if __rf_lo32 <= __rf_hi32 {\n" <>
                             "            let mut __rf_i: i32 = __rf_lo32 + (" <> adjUp <> ");\n" <>
                             "            while __rf_i <= __rf_hi32 {\n" <> step32Uncond <> "                __rf_i += " <> sLit <> ";\n            }\n" <>
                             (if bidir then
                               "        } else {\n" <>
                               "            let mut __rf_i: i32 = __rf_lo32 - (" <> adjDn <> ");\n" <>
                               "            while __rf_i >= __rf_hi32 {\n" <> step32Uncond <> "                __rf_i -= " <> sLit <> ";\n            }\n" <>
                               "        }\n"
                             else "        }\n") <>
                             "        __fl_acc = __fl_acc_i32 as i64;\n" <>
                             "    } else {\n" <> loop64 <> "    }\n"
                        Nothing ->
                          "    if ((__fl_acc as i32) as i64) == __fl_acc && ((__rf_lo as i32) as i64) == __rf_lo && ((__rf_hi as i32) as i64) == __rf_hi && __rf_hi < (i32::MAX as i64) && __rf_lo < (i32::MAX as i64) {\n" <>
                          "        let mut __fl_acc_i32: i32 = __fl_acc as i32;\n" <>
                          "        let __rf_lo32: i32 = __rf_lo as i32;\n" <>
                          "        let __rf_hi32: i32 = __rf_hi as i32;\n" <>
                          "        if __rf_lo32 <= __rf_hi32 {\n" <>
                          "            for __rf_i in __rf_lo32..(__rf_hi32 + 1) {\n" <> step32 <> "            }\n" <>
                          (if bidir then
                            "        } else {\n            for __rf_i in (__rf_hi32..(__rf_lo32 + 1)).rev() {\n" <> step32 <> "            }\n        }\n"
                          else "        }\n") <>
                          "        __fl_acc = __fl_acc_i32 as i64;\n" <>
                          "    } else {\n" <> loop64 <> "    }\n"
                  rgLoopFinal =
                    if isNothing mbPred && not isRight && unwrapType accTy == Int then
                      case matchAssocIntFold currentMod accParam body >>= \m ->
                        map (\capPlan -> { op: m.op, elemExpr: m.elemExpr, capPlan, plan: capPlan.plan }) (analyzeParBodyWithCaps valueEnums currentMod cleanedReuse bound [ elParam ] ParFold m.elemExpr) of
                        Just rp ->
                          let pReuse = applyParSliceCaps rp.capPlan.sliceCaps (enterClosureScope [ accParam, elParam ] cleanedReuse)
                              pAlive = Set.union loopAlive (Set.delete elParam (freeVariables rp.elemExpr))
                              pRaw = emitExpr renames valueEnums currentMod allZeroArity pReuse Nothing aritiesMap globalClassFields loopBound pAlive false rp.elemExpr
                              pTy = inferTypeExpr currentMod aritiesMap globalClassFields loopBound rp.elemExpr
                              pExpr = "(" <> boxUnbox renames valueEnums globalClassFields currentMod Int pTy pRaw <> ") as i32"
                              cpuRg = wrapParSliceCaptures rp.capPlan.sliceCaps (wrapParFoldRange rp.plan rp.op bidir "__rf_i" (elBind64 <> "            " <> pExpr) loopBody) loopBody
                          in if Array.null rp.capPlan.sliceCaps then
                               case tryPlanGpuFoldRange currentMod aritiesMap cleanedReuse bound rp.plan rp.op elParam rp.elemExpr of
                                 Just g -> wrapGpu3TierFoldI32Range g rp.op bidir cpuRg
                                 Nothing -> cpuRg
                             else cpuRg
                        Nothing -> loopBody
                    else if isNothing mbPred && not isRight then
                      fromMaybe loopBody (tryEmitFlatIntRecRangeFold { emitExpr, renames, valueEnums, currentMod, allZeroArity, cleanedReuse, aritiesMap, globalClassFields, bound, loopBound, loopAlive, accParam, elParam, accTy, bidir, elBind64, body, loopBody })
                    else loopBody
              in Just ("{\n    let mut __fl_acc: " <> accTyStr <> " = " <> initCode <> ";\n    let __rf_lo: i64 = " <> loCode <> ";\n    let __rf_hi: i64 = " <> hiCode <> ";\n" <> rgLoopFinal <> "    __fl_acc\n}")
      in case matchRangeProd arr of
        Just rg -> emitRangeLoop rg Nothing
        Nothing -> case matchFilterProd arr of
          Just fp -> case extractDirectAbsParams 1 fp.pred of
            Just (Tuple pParams pBody) ->
              let pArgTys = extractAllArgTypes (inferTypeExpr currentMod aritiesMap globalClassFields bound fp.pred)
                  pParam = fromMaybe "_" (Array.index pParams 0)
                  pTy = fromMaybe elTy (Array.index pArgTys 0)
              in case matchRangeProd fp.arr of
                Just rg -> emitRangeLoop rg (Just { param: pParam, ty: pTy, body: pBody })
                Nothing ->
                  let predAliveBase = Set.union alive (freeVariables fExpr)
                      extraPredFvs = Set.delete pParam (freeVariables pBody)
                      innerArrCode = boxToWithAlive Any bound (Set.union predAliveBase extraPredFvs) fp.arr
                      pBound = if pParam /= "_" then Map.insert pParam pTy bound else bound
                      pAlive = Set.delete pParam (Set.union predAliveBase extraPredFvs)
                      pRaw = emitExpr renames valueEnums currentMod allZeroArity cleanedReuse Nothing aritiesMap globalClassFields pBound pAlive false pBody
                      pRetTy = inferTypeExpr currentMod aritiesMap globalClassFields pBound pBody
                      pCondExpr = boxUnbox renames valueEnums globalClassFields currentMod Boolean pRetTy pRaw
                      pBindInt = if pParam /= "_" then
                        if unwrapType pTy == Int then "let mut " <> pParam <> ": i64 = __fl_el; "
                        else "let mut " <> pParam <> " = " <> boxUnbox renames valueEnums globalClassFields currentMod pTy Any "crate::mk_int(__fl_el)" <> "; "
                        else ""
                      pBindNum = if pParam /= "_" then
                        if unwrapType pTy == Number then "let mut " <> pParam <> ": f64 = __fl_el; "
                        else "let mut " <> pParam <> " = " <> boxUnbox renames valueEnums globalClassFields currentMod pTy Any "crate::mk_number(__fl_el)" <> "; "
                        else ""
                      pBindBoxed = if pParam /= "_" then
                        "let mut " <> pParam <> " = " <> boxUnbox renames valueEnums globalClassFields currentMod pTy Any "__fl_el.clone()" <> "; "
                        else ""
                  in Just $
                    if unwrapType elTy == Int then
                      "{\n    let mut __fl_acc: " <> accTyStr <> " = " <> initCode <> ";\n    let __fl_arr = " <> innerArrCode <> ";\n" <>
                      "    match purust_core::IntItemsRef::from(&__fl_arr) {\n" <>
                      "        purust_core::IntItemsRef::Ints32(__fl_ints) => {\n" <>
                      "            for &__fl_el32 in __fl_ints.iter() {\n                let __fl_el: i64 = __fl_el32 as i64;\n" <>
                      "                if { " <> pBindInt <> pCondExpr <> " } {\n" <> bindAcc <> intBindEl <> "                    __fl_acc = " <> (mkStepBody unit) <> ";\n                }\n            }\n        }\n" <>
                      "        purust_core::IntItemsRef::Ints(__fl_ints) => {\n" <>
                      "            for &__fl_el in __fl_ints.iter() {\n" <>
                      "                if { " <> pBindInt <> pCondExpr <> " } {\n" <> bindAcc <> intBindEl <> "                    __fl_acc = " <> (mkStepBody unit) <> ";\n                }\n            }\n        }\n" <>
                      "        _ => {\n" <>
                      "            for __fl_el in __fl_arr.array_iter() {\n" <>
                      "                if { " <> pBindBoxed <> pCondExpr <> " } {\n" <> bindAcc <> boxedBindEl <> "                    __fl_acc = " <> (mkStepBody unit) <> ";\n                }\n            }\n        }\n    }\n    __fl_acc\n}"
                    else if unwrapType elTy == Number then
                      "{\n    let mut __fl_acc: " <> accTyStr <> " = " <> initCode <> ";\n    let __fl_arr = " <> innerArrCode <> ";\n" <>
                      "    match purust_core::IntItemsRef::from(&__fl_arr) {\n" <>
                      "        purust_core::IntItemsRef::Numbers(__fl_nums) => {\n" <>
                      "            for &__fl_el in __fl_nums.iter() {\n" <>
                      "                if { " <> pBindNum <> pCondExpr <> " } {\n" <> bindAcc <> numBindEl <> "                    __fl_acc = " <> (mkStepBody unit) <> ";\n                }\n            }\n        }\n" <>
                      "        _ => {\n" <>
                      "            for __fl_el in __fl_arr.array_iter() {\n" <>
                      "                if { " <> pBindBoxed <> pCondExpr <> " } {\n" <> bindAcc <> boxedBindEl <> "                    __fl_acc = " <> (mkStepBody unit) <> ";\n                }\n            }\n        }\n    }\n    __fl_acc\n}"
                    else
                      "{\n    let mut __fl_acc: " <> accTyStr <> " = " <> initCode <> ";\n    let __fl_arr = " <> innerArrCode <> ";\n" <>
                      "    for __fl_el in __fl_arr.array_iter() {\n" <>
                      "        if { " <> pBindBoxed <> pCondExpr <> " } {\n" <> bindAcc <> boxedBindEl <> "            __fl_acc = " <> (mkStepBody unit) <> ";\n        }\n    }\n    __fl_acc\n}"
            Nothing -> Nothing
          Nothing -> case matchMapProd arr of
            Just mp ->
              let mExtracted =
                    if mp.withIndex then
                      map (\(Tuple ps b) -> { idxParam: fromMaybe "_" (Array.index ps 0), valParam: fromMaybe "_" (Array.index ps 1), body: b, argIdx: 1 }) (extractDirectAbsParams 2 mp.fn)
                    else
                      map (\(Tuple ps b) -> { idxParam: "_", valParam: fromMaybe "_" (Array.index ps 0), body: b, argIdx: 0 }) (extractDirectAbsParams 1 mp.fn)
              in case mExtracted of
                Just { idxParam: mIdxParam, valParam: mParam, body: mBody, argIdx } ->
                  let mArgTys = extractAllArgTypes (inferTypeExpr currentMod aritiesMap globalClassFields bound mp.fn)
                      mInTy = fromMaybe Any (Array.index mArgTys argIdx)
                      mBound0 = if mIdxParam /= "_" then Map.insert mIdxParam Int bound else bound
                      mBound = if mParam /= "_" then Map.insert mParam mInTy mBound0 else mBound0
                      mFvs = Set.delete mIdxParam (Set.delete mParam (freeVariables mBody))
                      mAlive = Set.union alive (Set.union (freeVariables fExpr) mFvs)
                      mRaw = emitExpr renames valueEnums currentMod allZeroArity cleanedReuse Nothing aritiesMap globalClassFields mBound mAlive false mBody
                      mRetTy = inferTypeExpr currentMod aritiesMap globalClassFields mBound mBody
                      mValExpr = boxUnbox renames valueEnums globalClassFields currentMod elTy mRetTy mRaw
                      innerArrCode = boxToWithAlive Any bound (Set.union alive (Set.union (freeVariables fExpr) mFvs)) mp.arr
                      mBindIdx = if mIdxParam /= "_" then "let mut " <> mIdxParam <> ": i64 = __fl_idx as i64; " else ""
                      elBindFromMap mBindIn =
                        if elParam /= "_" then
                          "            let mut " <> elParam <> " = { " <> mBindIdx <> mBindIn <> mValExpr <> " };\n"
                        else
                          "            drop({ " <> mBindIdx <> mBindIn <> mValExpr <> " });\n"
                      fusedParMb =
                        if not isRight && unwrapType accTy == Int then
                          matchAssocIntFold currentMod accParam body >>= \m ->
                            analyzeParBody valueEnums currentMod cleanedReuse bound (if mp.withIndex then [ mIdxParam, mParam ] else [ mParam ]) ParFold mBody >>= \mPlan ->
                              analyzeParBody valueEnums currentMod cleanedReuse loopBound [ elParam ] ParFold m.elemExpr <#> \ePlan ->
                                let plan = planFromCost ParFold (mPlan.estimatedOps + ePlan.estimatedOps) (mPlan.hasLoop || ePlan.hasLoop)
                                    pmReuse = enterClosureScope (if mp.withIndex then [ mIdxParam, mParam ] else [ mParam ]) cleanedReuse
                                    pmRaw = emitExpr renames valueEnums currentMod allZeroArity pmReuse Nothing aritiesMap globalClassFields mBound (Set.union mAlive mFvs) false mBody
                                    pmVal = boxUnbox renames valueEnums globalClassFields currentMod elTy (inferTypeExpr currentMod aritiesMap globalClassFields mBound mBody) pmRaw
                                    peReuse = enterClosureScope [ accParam, elParam ] cleanedReuse
                                    peRaw = emitExpr renames valueEnums currentMod allZeroArity peReuse Nothing aritiesMap globalClassFields loopBound (Set.union loopAlive (Set.delete elParam (freeVariables m.elemExpr))) false m.elemExpr
                                    peExpr = "(" <> boxUnbox renames valueEnums globalClassFields currentMod Int (inferTypeExpr currentMod aritiesMap globalClassFields loopBound m.elemExpr) peRaw <> ") as i32"
                                    mkParStep bindIn =
                                      (if elParam /= "_" then "                let mut " <> elParam <> " = { " <> mBindIdx <> bindIn <> pmVal <> " };\n" else "                drop({ " <> mBindIdx <> bindIn <> pmVal <> " });\n")
                                        <> "                " <> peExpr
                                in { plan, op: m.op, elemExpr: m.elemExpr, mkParStep }
                        else Nothing
                  in case matchRangeProd mp.arr of
                    Just rg | not mp.withIndex && (unwrapType mInTy == Int || unwrapType mInTy == Any) ->
                      let loCode = boxToWithAlive Int bound (Set.unions [ alive, freeVariables fExpr, mFvs, freeVariables rg.hi ]) rg.lo
                          hiCode = boxToWithAlive Int bound (Set.unions [ alive, freeVariables fExpr, mFvs ]) rg.hi
                          mBindRg = if mParam /= "_" then
                            if unwrapType mInTy == Int then "let mut " <> mParam <> ": i64 = __rf_i; "
                            else "let mut " <> mParam <> " = crate::mk_int(__rf_i); "
                            else ""
                          stepM = elBindFromMap mBindRg <> bindAcc <> "            __fl_acc = " <> (mkStepBody unit) <> ";\n"
                          seqRg =
                            "    if __rf_lo <= __rf_hi {\n        for __rf_i in __rf_lo..=__rf_hi {\n" <> stepM <> "        }\n" <>
                            (if rg.bidir then "    } else {\n        for __rf_i in (__rf_hi..=__rf_lo).rev() {\n" <> stepM <> "        }\n    }\n" else "    }\n")
                          rgBody = case fusedParMb of
                            Just fp ->
                              let cpuRg = wrapParFoldRange fp.plan fp.op rg.bidir "__rf_i" (fp.mkParStep mBindRg) seqRg
                                  gpuRgMb =
                                    if localVarName fp.elemExpr == Just elParam && unwrapType elTy == Int then
                                      tryPlanGpuFoldRange currentMod aritiesMap cleanedReuse bound fp.plan fp.op mParam mBody
                                    else Nothing
                              in case gpuRgMb of
                                Just g -> wrapGpu3TierFoldI32Range g fp.op rg.bidir cpuRg
                                Nothing -> cpuRg
                            Nothing -> seqRg
                      in Just ("{\n    let mut __fl_acc: " <> accTyStr <> " = " <> initCode <> ";\n    let __rf_lo: i64 = " <> loCode <> ";\n    let __rf_hi: i64 = " <> hiCode <> ";\n" <> rgBody <> "    __fl_acc\n}")
                    _ ->
                      let mBindInt = if mParam /= "_" then
                            if unwrapType mInTy == Int then "let mut " <> mParam <> ": i64 = __fl_el; "
                            else "let mut " <> mParam <> " = crate::mk_int(__fl_el); "
                            else ""
                          mBindNum = if mParam /= "_" then
                            if unwrapType mInTy == Number then "let mut " <> mParam <> ": f64 = __fl_el; "
                            else "let mut " <> mParam <> " = crate::mk_number(__fl_el); "
                            else ""
                          mBindBoxed = if mParam /= "_" then
                            "let mut " <> mParam <> " = " <> boxUnbox renames valueEnums globalClassFields currentMod mInTy Any "__fl_el" <> "; "
                            else ""
                          intFor = if mp.withIndex then "for (__fl_idx, &__fl_el) in __fl_ints.iter().enumerate()" else "for &__fl_el in __fl_ints.iter()"
                          numFor = if mp.withIndex then "for (__fl_idx, &__fl_el) in __fl_nums.iter().enumerate()" else "for &__fl_el in __fl_nums.iter()"
                          boxFor = if mp.withIndex then "for (__fl_idx, __fl_el) in __fl_arr.array_iter().enumerate()" else "for __fl_el in __fl_arr.array_iter()"
                          idxPat = if mp.withIndex then "__fl_idx" else "_"
                      in if unwrapType mInTy == Int then
                           let seqI32 = "            " <> (if mp.withIndex then "for (__fl_idx, &__fl_el32) in __fl_ints.iter().enumerate()" else "for &__fl_el32 in __fl_ints.iter()") <> " {\n                let __fl_el: i64 = __fl_el32 as i64;\n" <> elBindFromMap mBindInt <> bindAcc <> "                __fl_acc = " <> (mkStepBody unit) <> ";\n            }"
                               seqI64 = "            " <> intFor <> " {\n" <> elBindFromMap mBindInt <> bindAcc <> "                __fl_acc = " <> (mkStepBody unit) <> ";\n            }"
                               boxArm = "            " <> boxFor <> " {\n" <> elBindFromMap mBindBoxed <> bindAcc <> "                __fl_acc = " <> (mkStepBody unit) <> ";\n            }"
                               { armI32, armI64, armNa } = case fusedParMb of
                                 Just fp ->
                                   let cpuI32 = wrapParFoldSlice fp.plan fp.op "__fl_ints" (idxPat <> ", &__fl_el32") ("                let __fl_el: i64 = __fl_el32 as i64;\n" <> fp.mkParStep mBindInt) seqI32
                                       gpuSlMb =
                                         if localVarName fp.elemExpr == Just elParam && unwrapType elTy == Int then
                                           tryPlanGpuFoldSlice currentMod aritiesMap cleanedReuse bound fp.plan fp.op mp.withIndex mIdxParam mParam Int mBody
                                         else Nothing
                                       arm32 = case gpuSlMb of
                                         Just g -> wrapGpu3TierFoldI32Slice g fp.op "__fl_ints" cpuI32
                                         Nothing -> cpuI32
                                       armNative = case gpuSlMb of
                                         Just g -> "        purust_core::IntItemsRef::Native(__fl_na) => {\n" <> wrapGpuResidentFoldI32Native g fp.op "__fl_na" boxArm <> "\n        }\n"
                                         Nothing -> ""
                                   in { armI32: arm32, armI64: wrapParFoldSlice fp.plan fp.op "__fl_ints" (idxPat <> ", &__fl_el") (fp.mkParStep mBindInt) seqI64, armNa: armNative }
                                 Nothing -> { armI32: seqI32, armI64: seqI64, armNa: "" }
                           in Just ("{\n    let mut __fl_acc: " <> accTyStr <> " = " <> initCode <> ";\n    let __fl_arr = " <> innerArrCode <> ";\n" <>
                                    "    match purust_core::IntItemsRef::from(&__fl_arr) {\n" <>
                                    "        purust_core::IntItemsRef::Ints32(__fl_ints) => {\n" <> armI32 <> "\n        }\n" <>
                                    "        purust_core::IntItemsRef::Ints(__fl_ints) => {\n" <> armI64 <> "\n        }\n" <>
                                    armNa <>
                                    "        _ => {\n" <> boxArm <> "\n        }\n    }\n    __fl_acc\n}")
                         else if unwrapType mInTy == Number then
                           let seqNum = "            " <> numFor <> " {\n" <> elBindFromMap mBindNum <> bindAcc <> "                __fl_acc = " <> (mkStepBody unit) <> ";\n            }"
                               armNum = case fusedParMb of
                                 Just fp -> wrapParFoldSlice fp.plan fp.op "__fl_nums" (idxPat <> ", &__fl_el") (fp.mkParStep mBindNum) seqNum
                                 Nothing -> seqNum
                           in Just ("{\n    let mut __fl_acc: " <> accTyStr <> " = " <> initCode <> ";\n    let __fl_arr = " <> innerArrCode <> ";\n" <>
                                    "    match purust_core::IntItemsRef::from(&__fl_arr) {\n" <>
                                    "        purust_core::IntItemsRef::Numbers(__fl_nums) => {\n" <> armNum <> "\n        }\n" <>
                                    "        _ => {\n" <>
                                    "            " <> boxFor <> " {\n" <> elBindFromMap mBindBoxed <> bindAcc <> "                __fl_acc = " <> (mkStepBody unit) <> ";\n            }\n        }\n    }\n    __fl_acc\n}")
                         else Nothing
                Nothing -> Nothing
            Nothing -> Nothing
