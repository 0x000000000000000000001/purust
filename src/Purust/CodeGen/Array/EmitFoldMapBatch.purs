-- | Specialized FoldArray emitters for batch Map updates and defunctionalized closure-composition folds.
module Purust.CodeGen.Array.EmitFoldMapBatch
  ( tryEmitFoldMapBatch
  , tryEmitFoldCompose
  ) where

import Prelude
import PureScript.Backend.Optimizer.Syntax (BackendOperator(..), BackendSyntax(..), Level(..))
import PureScript.Backend.Optimizer.Syntax as Syn
import PureScript.Backend.Optimizer.Semantics (NeutralExpr(..))
import Purust.MapIntrinsics (KeyOrd(..), MapCall(..))
import Purust.Utf16 (rustCharLiteral, rustStrLiteral)
import PureScript.Backend.Optimizer.CoreFn (ExprType(..), Ident(..), Literal(..), Prop(..))
import Data.String as String
import Data.String.CodeUnits as SCU
import Data.Array as Array
import Data.Array.NonEmpty as NonEmptyArray
import Data.Newtype (unwrap)
import Data.Tuple (Tuple(..))
import Data.Set as Set
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe)
import Purust.CodeGen.Types (LinearLoopMapKind(..))
import Purust.CodeGen.TypeRepr (boxUnbox, codegenExprTypeWithValueEnums, directCallName, extractAllArgTypes, extractDirectAbsParams, freeVariables, localVarName, sanitizeIdent, stripCodegenWrappers, unwrapType)
import Purust.CodeGen.Ir.Core (inferTypeExpr)
import Purust.CodeGen.Map.Analysis (extractMapAlterOpt, isLinearStringMapBody, matchTupleMapBatchPipelineFrom, matchTupleMapBatchStep)
import Purust.CodeGen.Map.Emit (emitLinearStringMapStandaloneLeaf)
import Purust.CodeGen.Map.BatchEmit (emitTupleMapBatchPipeline)
import Purust.CodeGen.Array.EmitFoldTypes (FoldCtx)

tryEmitFoldMapBatch :: FoldCtx -> Maybe String
tryEmitFoldMapBatch fc =
  let
    { emitExpr, renames, valueEnums, currentMod, allZeroArity, reuseContext, aritiesMap, globalClassFields, bound, alive, isRight, fExpr, init, arr, boxToWithAlive, elTy, accTyStr, initCode, arrCode, body, accParam, elParam, borrowStrEl, borrowAdtTy, borrowRecordEl, stepReuseContext, loopBound, loopAlive, mkStepBody, mkBoxedIter, boxedBindEl, sliceBindEl, strSliceBindEl, strOwnedBindEl, intBindEl, numBindEl, mapPrefix, tupleRust, hasMapAdt, isMapAcc, bodyMapCall } = fc
  in
  case bodyMapCall of
    Just (MapUnionWith { keyKind: Just OrdString, combine, left, right })
      | localVarName left == Just accParam
      , localVarName right == Just elParam
      , not (Set.member accParam (freeVariables combine))
      , not (Set.member elParam (freeVariables combine)) ->
          let combCode = case directCallName currentMod combine of
                Just "Data_Semiring_intAdd" ->
                  { bind: "", ref: "|__a: crate::UnknownType, __b: crate::UnknownType| crate::mk_int(((__a.unwrap_int() as i32).wrapping_add(__b.unwrap_int() as i32)) as i64)" }
                _ -> case extractDirectAbsParams 2 combine of
                  Just (Tuple [ p0, p1 ] cBody) ->
                    let cArgTys = extractAllArgTypes (inferTypeExpr currentMod aritiesMap globalClassFields bound combine)
                        p0Ty = fromMaybe Any (Array.index cArgTys 0)
                        p1Ty = fromMaybe Any (Array.index cArgTys 1)
                        cb0 = if p0 /= "_" then Map.insert p0 p0Ty bound else bound
                        cBound = if p1 /= "_" then Map.insert p1 p1Ty cb0 else cb0
                        cFree = Set.delete p1 (Set.delete p0 (freeVariables cBody))
                        cAlive = Set.delete p1 (Set.delete p0 (Set.union alive cFree))
                        b0c = if p0 /= "_" then "let mut " <> p0 <> " = " <> boxUnbox renames valueEnums globalClassFields currentMod p0Ty Any "__a" <> "; " else "drop(__a); "
                        b1c = if p1 /= "_" then "let mut " <> p1 <> " = " <> boxUnbox renames valueEnums globalClassFields currentMod p1Ty Any "__b" <> "; " else "drop(__b); "
                        cRaw = emitExpr renames valueEnums currentMod allZeroArity reuseContext Nothing aritiesMap globalClassFields cBound cAlive false cBody
                        cTy = inferTypeExpr currentMod aritiesMap globalClassFields cBound cBody
                        cFinal = boxUnbox renames valueEnums globalClassFields currentMod Any cTy cRaw
                    in { bind: "", ref: "|__a: crate::UnknownType, __b: crate::UnknownType| -> crate::UnknownType { " <> b0c <> b1c <> cFinal <> " }" }
                  _ ->
                    let fC = boxToWithAlive (Func [ Any, Any ] Any) bound alive combine
                    in { bind: "let __mb_f = " <> fC <> "; ", ref: "|__a, __b| __mb_f(__a, __b)" }
          in Just $
            "{\n    let __mb_init: " <> accTyStr <> " = " <> initCode <> ";\n" <>
            "    let __fl_arr = " <> arrCode <> ";\n" <>
            "    " <> combCode.bind <>
            "    if let std::option::Option::Some(__fl_slice) = __fl_arr.boxed_array_slice_now() {\n" <>
            "        let mut __mb_cap_tot: usize = " <> mapPrefix <> "__purust_map_sz(__mb_init.as_ref()) as usize;\n" <>
            "        let mut __mb_cap_max: usize = __mb_cap_tot;\n" <>
            "        for __fl_el in __fl_slice.iter() {\n" <>
            "            let __sz = " <> mapPrefix <> "__purust_map_sz(__fl_el.unwrap_class::<" <> mapPrefix <> "Map>()) as usize;\n" <>
            "            __mb_cap_tot = __mb_cap_tot.saturating_add(__sz);\n" <>
            "            if __sz > __mb_cap_max { __mb_cap_max = __sz; }\n" <>
            "        }\n" <>
            "        let __mb_cap = (__mb_cap_tot / 2).max(__mb_cap_max).min(8192).max(64);\n" <>
            "        let mut __mb_tbl: std::collections::HashMap<std::borrow::Cow<'_, str>, crate::UnknownType, purust_core::PurustFxBuildHasher> = std::collections::HashMap::with_capacity_and_hasher(__mb_cap, Default::default());\n" <>
            "        let __mb_comb = " <> combCode.ref <> ";\n" <>
            "        " <> mapPrefix <> "__purust_map_visit_entries_str(__mb_init.as_ref(), &mut |__k, __v| { __mb_tbl.insert(__k, __v.clone()); });\n" <>
            "        for __fl_el in __fl_slice.iter() {\n" <>
            "            let __mb_m = __fl_el.unwrap_class::<" <> mapPrefix <> "Map>();\n" <>
            "            " <> mapPrefix <> "__purust_map_visit_entries_str(__mb_m, &mut |__k, __v| {\n" <>
            "                match __mb_tbl.entry(__k) {\n" <>
            "                    std::collections::hash_map::Entry::Occupied(mut __e) => {\n" <>
            "                        let __old = std::mem::replace(__e.get_mut(), purust_core::Value::Unit);\n" <>
            "                        std::mem::forget(std::mem::replace(__e.get_mut(), __mb_comb(__old, __v.clone())));\n" <>
            "                    }\n" <>
            "                    std::collections::hash_map::Entry::Vacant(__e) => { __e.insert(__v.clone()); }\n" <>
            "                }\n" <>
            "            });\n" <>
            "        }\n" <>
            "        let mut __mb_pairs: Vec<(u64, std::borrow::Cow<'_, str>, crate::UnknownType)> = __mb_tbl.into_iter().map(|(__k, __v)| (" <> mapPrefix <> "__purust_str_prefix8_be(__k.as_ref()), __k, __v)).collect();\n" <>
            "        __mb_pairs.sort_unstable_by(|__a, __b| __a.0.cmp(&__b.0).then_with(|| __a.1.as_ref().cmp(__b.1.as_ref())));\n" <>
            "        let mut __mb_out: Vec<(crate::UnknownType, crate::UnknownType)> = __mb_pairs.into_iter().map(|(_, __k, __v)| (purust_core::Value::String(__k.into_owned()), __v)).collect();\n" <>
            "        " <> mapPrefix <> "__purust_map_from_sorted_slice(&mut __mb_out)\n" <>
            "    } else {\n" <>
            "        let mut __fl_acc: " <> accTyStr <> " = __mb_init;\n" <>
            (mkBoxedIter (mkStepBody unit)) <> "\n        __fl_acc\n    }\n}"
    Just (MapAlter { keyKind: Just OrdTupleIntStr, alterFn, key, map: mp })
      | localVarName mp == Just accParam
      , localVarName key == Just elParam
      , not (Set.member accParam (freeVariables alterFn))
      , not (Set.member elParam (freeVariables alterFn))
      , Just optInfo <- extractMapAlterOpt alterFn ->
          let someBound = Map.insert optInfo.fieldVar Any bound
              emitArm armBound mbExpr = case mbExpr of
                Nothing -> "std::option::Option::None"
                Just e ->
                  let aFree = Set.delete optInfo.fieldVar (freeVariables e)
                      aAlive = Set.delete optInfo.fieldVar (Set.union alive aFree)
                      raw = emitExpr renames valueEnums currentMod allZeroArity reuseContext Nothing aritiesMap globalClassFields armBound aAlive false e
                      ty = inferTypeExpr currentMod aritiesMap globalClassFields armBound e
                  in "std::option::Option::Some(" <> boxUnbox renames valueEnums globalClassFields currentMod Any ty raw <> ")"
              someCode = emitArm someBound optInfo.someArm
              noneCode = emitArm bound optInfo.noneArm
          in Just $
            "{\n    let __mb_init: " <> accTyStr <> " = " <> initCode <> ";\n" <>
            "    let __fl_arr = " <> arrCode <> ";\n" <>
            "    if let std::option::Option::Some(__fl_slice) = __fl_arr.boxed_array_slice_now() {\n" <>
            "        let mut __mb_tbl: std::collections::HashMap<(i64, &str), (crate::UnknownType, crate::UnknownType), purust_core::PurustFxBuildHasher> = std::collections::HashMap::with_capacity_and_hasher(__fl_slice.len(), Default::default());\n" <>
            "        " <> mapPrefix <> "__purust_map_visit_entries(__mb_init.as_ref(), &mut |__k, __v| {\n" <>
            "            let " <> tupleRust <> "::Tuple(ref __k0, ref __k1) = *__k.unwrap_class::<" <> tupleRust <> ">();\n" <>
            "            __mb_tbl.insert((__k0.unwrap_int(), __k1.unwrap_string_ref()), (__k.clone(), __v.clone()));\n" <>
            "        });\n" <>
            "        for __fl_el in __fl_slice.iter() {\n" <>
            "            let " <> tupleRust <> "::Tuple(ref __k0, ref __k1) = *__fl_el.unwrap_class::<" <> tupleRust <> ">();\n" <>
            "            match __mb_tbl.entry((__k0.unwrap_int(), __k1.unwrap_string_ref())) {\n" <>
            "                std::collections::hash_map::Entry::Occupied(mut __e) => {\n" <>
            "                    let mut " <> optInfo.fieldVar <> " = std::mem::replace(&mut __e.get_mut().1, purust_core::Value::Unit);\n" <>
            "                    match " <> someCode <> " {\n" <>
            "                        std::option::Option::Some(__nv) => { std::mem::forget(std::mem::replace(&mut __e.get_mut().1, __nv)); }\n" <>
            "                        std::option::Option::None => { __e.remove(); }\n" <>
            "                    }\n" <>
            "                }\n" <>
            "                std::collections::hash_map::Entry::Vacant(__e) => {\n" <>
            "                    if let std::option::Option::Some(__nv) = " <> noneCode <> " {\n" <>
            "                        __e.insert((__fl_el.clone(), __nv));\n" <>
            "                    }\n" <>
            "                }\n" <>
            "            }\n" <>
            "        }\n" <>
            "        let mut __mb_pairs: Vec<((i64, &str), (crate::UnknownType, crate::UnknownType))> = __mb_tbl.into_iter().collect();\n" <>
            "        __mb_pairs.sort_unstable_by(|__a, __b| __a.0.cmp(&__b.0));\n" <>
            "        let mut __mb_out: Vec<(crate::UnknownType, crate::UnknownType)> = __mb_pairs.into_iter().map(|(_, __kv)| __kv).collect();\n" <>
            "        " <> mapPrefix <> "__purust_map_from_sorted_slice(&mut __mb_out)\n" <>
            "    } else {\n" <>
            "        let mut __fl_acc: " <> accTyStr <> " = __mb_init;\n" <>
            (mkBoxedIter (mkStepBody unit)) <> "\n        __fl_acc\n    }\n}"
    Just (MapDelete { keyKind: Just OrdInt, key, map: mp })
      | localVarName mp == Just accParam
      , localVarName key == Just elParam ->
          Just $
            "{\n    let __mb_init: " <> accTyStr <> " = " <> initCode <> ";\n" <>
            "    let __fl_arr = " <> arrCode <> ";\n" <>
            "    let mut __mb_dels: Vec<i64> = match purust_core::IntItemsRef::from(&__fl_arr) {\n" <>
            "        purust_core::IntItemsRef::Ints32(__s) => __s.iter().map(|&__x| __x as i64).collect(),\n" <>
            "        purust_core::IntItemsRef::Ints(__s) => __s.to_vec(),\n" <>
            "        _ => __fl_arr.array_iter().map(|__v| __v.unwrap_int()).collect(),\n" <>
            "    };\n" <>
            "    __mb_dels.sort_unstable();\n" <>
            "    __mb_dels.dedup();\n" <>
            "    " <> mapPrefix <> "__purust_map_delete_sorted_ints(__mb_init, &__mb_dels)\n}"
    _ ->
      if not isRight && isMapAcc && hasMapAdt then
        case matchTupleMapBatchStep currentMod reuseContext.localOrdKinds hasMapAdt fExpr arr of
          Just outerStep ->
            let pipe = matchTupleMapBatchPipelineFrom currentMod reuseContext.localOrdKinds hasMapAdt [ outerStep ] init
            in Just (emitTupleMapBatchPipeline emitExpr false renames valueEnums currentMod allZeroArity reuseContext aritiesMap globalClassFields bound alive pipe)
          Nothing ->
            if accParam /= "_" && Map.member "Data_Ord_ordString" aritiesMap && isLinearStringMapBody currentMod reuseContext.localOrdKinds accParam body then
              let lsmVar = "__fl_sm_" <> accParam
                  lsmReuse = stepReuseContext { linearLoopMaps = Map.insert accParam { kind: LinearStringMap, varName: lsmVar } stepReuseContext.linearLoopMaps }
                  lsmStep = emitLinearStringMapStandaloneLeaf emitExpr renames valueEnums currentMod allZeroArity lsmReuse aritiesMap globalClassFields loopBound loopAlive accParam lsmVar body
                  splitArrMb = if borrowStrEl then
                    case stripCodegenWrappers arr of
                      NeutralExpr (App sFn sArgs)
                        | directCallName currentMod sFn == Just "Data_String_Common_split"
                        , [ sepE, textE ] <- NonEmptyArray.toArray sArgs -> Just { sep: sepE, text: textE }
                      _ -> Nothing
                    else Nothing
                  emitLsmStrRef tag argAlive e = case stripCodegenWrappers e of
                    NeutralExpr (Lit (LitString s)) -> Tuple "" (rustStrLiteral s)
                    _ -> case localVarName e of
                      Just nm | Set.member nm reuseContext.borrowedStrVars -> Tuple "" nm
                      Just nm -> case map unwrapType (Map.lookup nm bound) of
                        Just String -> Tuple "" (nm <> ".as_str()")
                        Just Any -> Tuple "" (nm <> ".unwrap_string_ref()")
                        _ -> Tuple ("    let " <> tag <> " = " <> boxToWithAlive String bound argAlive e <> ";\n") (tag <> ".as_str()")
                      Nothing ->
                        let ty = inferTypeExpr currentMod aritiesMap globalClassFields bound e
                        in if unwrapType ty == String then
                             Tuple ("    let " <> tag <> " = " <> boxToWithAlive String bound argAlive e <> ";\n") (tag <> ".as_str()")
                           else
                             Tuple ("    let " <> tag <> " = " <> boxToWithAlive Any bound argAlive e <> ";\n") (tag <> ".unwrap_string_ref()")
                  lsmLoop = case splitArrMb of
                    Just sp ->
                      let Tuple sepBind sepRef = emitLsmStrRef "__lsm_sep_owned" (Set.unions [ alive, freeVariables fExpr, freeVariables sp.text ]) sp.sep
                          Tuple txtBind txtRef = emitLsmStrRef "__lsm_txt_owned" (Set.union alive (freeVariables fExpr)) sp.text
                          lsmReuseAscii = lsmReuse { knownAsciiStrVars = Map.insert elParam "true" lsmReuse.knownAsciiStrVars }
                          lsmStepAscii = emitLinearStringMapStandaloneLeaf emitExpr renames valueEnums currentMod allZeroArity lsmReuseAscii aritiesMap globalClassFields loopBound loopAlive accParam lsmVar body
                          lsmReuseNonAscii = lsmReuse { knownAsciiStrVars = Map.insert elParam "false" lsmReuse.knownAsciiStrVars }
                          lsmStepNonAscii = emitLinearStringMapStandaloneLeaf emitExpr renames valueEnums currentMod allZeroArity lsmReuseNonAscii aritiesMap globalClassFields loopBound loopAlive accParam lsmVar body
                          sepSingleChar = case stripCodegenWrappers sp.sep of
                            NeutralExpr (Lit (LitString s)) -> case SCU.toCharArray s of
                              [ c ] -> Just (rustCharLiteral c)
                              _ -> Nothing
                            _ -> Nothing
                          sepKnownNonEmpty = case stripCodegenWrappers sp.sep of
                            NeutralExpr (Lit (LitString s)) | s /= "" -> true
                            _ -> false
                          splitArg = fromMaybe "__lsm_sep" sepSingleChar
                          txtAsciiCond = fromMaybe "__lsm_txt.is_ascii()" (localVarName sp.text >>= \nm -> Map.lookup nm reuseContext.knownAsciiStrVars)
                          splitFastBody =
                            "        if " <> txtAsciiCond <> " {\n" <>
                            "            for " <> elParam <> " in __lsm_txt.split(" <> splitArg <> ") {\n" <>
                            "                " <> lsmStepAscii <> "\n            }\n" <>
                            "        } else {\n" <>
                            "            for " <> elParam <> " in __lsm_txt.split(" <> splitArg <> ") {\n" <>
                            "                " <> lsmStepNonAscii <> "\n            }\n" <>
                            "        }\n"
                      in sepBind <> txtBind <>
                         "    let __lsm_sep: &str = " <> sepRef <> ";\n" <>
                         "    let __lsm_txt: &str = " <> txtRef <> ";\n" <>
                         (if sepKnownNonEmpty then
                            splitFastBody
                          else
                            "    if !__lsm_sep.is_empty() {\n" <>
                            splitFastBody <>
                            "    } else {\n" <>
                            "        let __fl_arr = purust_core::str_split_ref(__lsm_sep, __lsm_txt);\n" <>
                            "        if let std::option::Option::Some(__fl_slice) = __fl_arr.boxed_array_slice_now() {\n" <>
                            "            for __fl_el in __fl_slice.iter() {\n" <> strSliceBindEl <> "                " <> lsmStep <> "\n            }\n" <>
                            "        } else {\n" <>
                            "            for __fl_el in __fl_arr.array_iter() {\n" <> strOwnedBindEl <> "                " <> lsmStep <> "\n            }\n        }\n    }\n")
                    Nothing ->
                      "    let __fl_arr = " <> arrCode <> ";\n" <>
                      (if unwrapType elTy == Int then
                         "    match purust_core::IntItemsRef::from(&__fl_arr) {\n" <>
                         "        purust_core::IntItemsRef::Ints32(__fl_ints) => { for &__fl_el32 in __fl_ints.iter() { let __fl_el: i64 = __fl_el32 as i64; " <> intBindEl <> lsmStep <> " } }\n" <>
                         "        purust_core::IntItemsRef::Ints(__fl_ints) => { for &__fl_el in __fl_ints.iter() { " <> intBindEl <> lsmStep <> " } }\n" <>
                         "        _ => { for __fl_el in __fl_arr.array_iter() { " <> boxedBindEl <> lsmStep <> " } }\n    }\n"
                       else if unwrapType elTy == Number then
                         "    match purust_core::IntItemsRef::from(&__fl_arr) {\n" <>
                         "        purust_core::IntItemsRef::Numbers(__fl_nums) => { for &__fl_el in __fl_nums.iter() { " <> numBindEl <> lsmStep <> " } }\n" <>
                         "        _ => { for __fl_el in __fl_arr.array_iter() { " <> boxedBindEl <> lsmStep <> " } }\n    }\n"
                       else case borrowAdtTy of
                         Just adtTyStr ->
                           "    if let std::option::Option::Some(__fl_slice) = __fl_arr.boxed_array_slice_now() {\n" <>
                           "        for __fl_el in __fl_slice.iter() {\n            let " <> elParam <> ": &" <> adtTyStr <> " = (__fl_el).unwrap_class::<" <> adtTyStr <> ">();\n            " <> lsmStep <> "\n        }\n" <>
                           "    } else {\n" <>
                           "        for __fl_el in __fl_arr.array_iter() {\n            let __fl_adt_owned = (__fl_el).unwrap_class_shared::<" <> adtTyStr <> ">();\n            let " <> elParam <> ": &" <> adtTyStr <> " = __fl_adt_owned.as_ref();\n            " <> lsmStep <> "\n        }\n    }\n"
                         Nothing -> if borrowStrEl then
                           "    if let std::option::Option::Some(__fl_slice) = __fl_arr.boxed_array_slice_now() {\n" <>
                           "        for __fl_el in __fl_slice.iter() {\n" <> strSliceBindEl <> "            " <> lsmStep <> "\n        }\n" <>
                           "    } else {\n" <>
                           "        for __fl_el in __fl_arr.array_iter() {\n" <> strOwnedBindEl <> "            " <> lsmStep <> "\n        }\n    }\n"
                         else if borrowRecordEl then
                           "    if let std::option::Option::Some(__fl_slice) = __fl_arr.boxed_array_slice_now() {\n" <>
                           "        for __fl_el in __fl_slice.iter() {\n" <> sliceBindEl <> "            " <> lsmStep <> "\n        }\n" <>
                           "    } else {\n" <>
                           "        for __fl_el in __fl_arr.array_iter() {\n" <> boxedBindEl <> "            " <> lsmStep <> "\n        }\n    }\n"
                         else
                           "    for __fl_el in __fl_arr.array_iter() {\n" <> boxedBindEl <> "        " <> lsmStep <> "\n    }\n")
                  initLsmCode =
                    if directCallName currentMod init == Just "Data_Map_Internal_empty" then
                      "    let mut " <> lsmVar <> ": " <> mapPrefix <> "__PurustLinearStringMap = " <> mapPrefix <> "__PurustLinearStringMap::new();\n"
                    else
                      "    let __fl_sm_init: " <> accTyStr <> " = " <> initCode <> ";\n    let mut " <> lsmVar <> ": " <> mapPrefix <> "__PurustLinearStringMap = " <> mapPrefix <> "__PurustLinearStringMap::from_map(__fl_sm_init.as_ref());\n    drop(__fl_sm_init);\n"
              in Just ("{\n" <> initLsmCode <> lsmLoop <> "    " <> lsmVar <> ".into_map()\n}")
            else Nothing
      else Nothing

-- | General defunctionalization of `foldl (\f el -> \x -> step(f x, el)) init arr`:
-- | emits ONE closure iterating `arr` directly instead of building O(N) nested Rc closures.
tryEmitFoldCompose :: FoldCtx -> Maybe String
tryEmitFoldCompose fc =
  let
    { emitExpr, renames, valueEnums, currentMod, allZeroArity, aritiesMap, globalClassFields, bound, alive, isRight, init, accTy, elTy, accTyStr, initCode, arrCode, body, accParam, elParam, borrowRecordEl, stepReuseContext, boxedBindEl } = fc
  in
    if isRight || accParam == "_" then Nothing
    else case unwrapType accTy, stripCodegenWrappers body of
      Func [ tIn ] tOut, NeutralExpr (Abs xParams innerBody)
        | [ Tuple mbX xLvl ] <- NonEmptyArray.toArray xParams
        , codegenExprTypeWithValueEnums valueEnums currentMod false tIn == codegenExprTypeWithValueEnums valueEnums currentMod true tOut ->
            let xName = case mbX of
                  Just (Ident n) -> sanitizeIdent n
                  Nothing -> "lvl_" <> show (unwrap xLvl)
                vVar = NeutralExpr (Typed tOut (NeutralExpr (Local (Just (Ident "__comp_v")) (Level (-999)))))
                rewriteComposeStep e@(NeutralExpr syn) = case syn of
                  Typed ty inner -> map (\r -> r { expr = NeutralExpr (Typed ty r.expr) }) (rewriteComposeStep inner)
                  Syn.TypeApp inner t -> map (\r -> r { expr = NeutralExpr (Syn.TypeApp r.expr t) }) (rewriteComposeStep inner)
                  App fn args
                    | localVarName fn == Just accParam
                    , [ arg0 ] <- NonEmptyArray.toArray args
                    , localVarName arg0 == Just xName ->
                        Just { count: 1, expr: vVar }
                  Local mbId lvl ->
                    let nm = case mbId of
                          Just (Ident n) -> sanitizeIdent n
                          Nothing -> "lvl_" <> show (unwrap lvl)
                    in if nm == accParam || nm == xName then Nothing
                       else Just { count: 0, expr: e }
                  Var _ -> Just { count: 0, expr: e }
                  CtorDef _ _ _ _ -> Just { count: 0, expr: e }
                  PrimUndefined -> Just { count: 0, expr: e }
                  Lit (LitArray xs) -> do
                    r <- combineCompose xs
                    pure { count: r.count, expr: NeutralExpr (Lit (LitArray r.expr)) }
                  Lit (LitRecord ps) -> do
                    r <- combineComposeProps ps
                    pure { count: r.count, expr: NeutralExpr (Lit (LitRecord r.expr)) }
                  Lit _ -> Just { count: 0, expr: e }
                  PrimOp (Op1 op1 a) -> do
                    ra <- rewriteComposeStep a
                    pure { count: ra.count, expr: NeutralExpr (PrimOp (Op1 op1 ra.expr)) }
                  PrimOp (Op2 op2 a b) -> do
                    ra <- rewriteComposeStep a
                    rb <- rewriteComposeStep b
                    let tot = ra.count + rb.count
                    if tot <= 1 then Just { count: tot, expr: NeutralExpr (PrimOp (Op2 op2 ra.expr rb.expr)) } else Nothing
                  Accessor base acc -> do
                    rb <- rewriteComposeStep base
                    pure { count: rb.count, expr: NeutralExpr (Accessor rb.expr acc) }
                  App fn args -> do
                    rf <- rewriteComposeStep fn
                    ra <- combineCompose (NonEmptyArray.toArray args)
                    let tot = rf.count + ra.count
                    if tot <= 1 then
                      map (\ne -> { count: tot, expr: NeutralExpr (App rf.expr ne) }) (NonEmptyArray.fromArray ra.expr)
                    else Nothing
                  UncurriedApp fn args -> do
                    rf <- rewriteComposeStep fn
                    ra <- combineCompose args
                    let tot = rf.count + ra.count
                    if tot <= 1 then Just { count: tot, expr: NeutralExpr (UncurriedApp rf.expr ra.expr) } else Nothing
                  CtorSaturated q ct tn cn fields -> do
                    rf <- Array.foldl (\mbAcc (Tuple k v) -> do
                      acc <- mbAcc
                      rv <- rewriteComposeStep v
                      let tot = acc.count + rv.count
                      if tot <= 1 then Just { count: tot, expr: Array.snoc acc.expr (Tuple k rv.expr) } else Nothing
                    ) (Just { count: 0, expr: [] }) fields
                    pure { count: rf.count, expr: NeutralExpr (CtorSaturated q ct tn cn rf.expr) }
                  Let lId lLvl lVal lBody ->
                    let lName = case lId of
                          Just (Ident n) -> sanitizeIdent n
                          Nothing -> "lvl_" <> show (unwrap lLvl)
                    in if lName == accParam || lName == xName then Nothing
                       else do
                         rv <- rewriteComposeStep lVal
                         rb <- rewriteComposeStep lBody
                         let tot = rv.count + rb.count
                         if tot <= 1 then Just { count: tot, expr: NeutralExpr (Let lId lLvl rv.expr rb.expr) } else Nothing
                  _ ->
                    let fvs = freeVariables e
                    in if not (Set.member accParam fvs) && not (Set.member xName fvs)
                         then Just { count: 0, expr: e }
                         else Nothing
                combineCompose xs = Array.foldl (\mbAcc item -> do
                  acc <- mbAcc
                  ri <- rewriteComposeStep item
                  let tot = acc.count + ri.count
                  if tot <= 1 then Just { count: tot, expr: Array.snoc acc.expr ri.expr } else Nothing
                ) (Just { count: 0, expr: [] }) xs
                combineComposeProps ps = Array.foldl (\mbAcc (Prop k v) -> do
                  acc <- mbAcc
                  rv <- rewriteComposeStep v
                  let tot = acc.count + rv.count
                  if tot <= 1 then Just { count: tot, expr: Array.snoc acc.expr (Prop k rv.expr) } else Nothing
                ) (Just { count: 0, expr: [] }) ps
            in case rewriteComposeStep innerBody of
              Just { count: 1, expr: stepExpr } ->
                let
                  tInStr = codegenExprTypeWithValueEnums valueEnums currentMod false tIn
                  tOutStr = codegenExprTypeWithValueEnums valueEnums currentMod true tOut
                  isIdentityInit = case stripCodegenWrappers init of
                    NeutralExpr (Abs iPs iBody)
                      | [ Tuple iMbId iLvl ] <- NonEmptyArray.toArray iPs ->
                          let iName = case iMbId of
                                Just (Ident n) -> sanitizeIdent n
                                Nothing -> "lvl_" <> show (unwrap iLvl)
                          in localVarName iBody == Just iName
                    _ -> false
                  capVars = Array.filter (\v -> v /= "__comp_v" && v /= elParam && not (Map.member v aritiesMap) && not (Set.member v allZeroArity))
                    (Array.fromFoldable (freeVariables stepExpr))
                  toCloneOutside = Array.filter (\v -> Set.member v alive) capVars
                  outClones = String.joinWith "" (map (\v -> "    let mut " <> sanitizeIdent v <> " = " <> sanitizeIdent v <> ".clone();\n") toCloneOutside)
                  inClones = String.joinWith "" (map (\v -> "        let mut " <> sanitizeIdent v <> " = " <> sanitizeIdent v <> ".clone();\n") capVars)
                  compBound = Map.insert "__comp_v" tOut (if elParam /= "_" then Map.insert elParam elTy bound else bound)
                  compAlive = Set.delete elParam (Set.delete "__comp_v" (Set.fromFoldable capVars))
                  compStepRaw = emitExpr renames valueEnums currentMod allZeroArity stepReuseContext Nothing aritiesMap globalClassFields compBound compAlive false stepExpr
                  compStepTy = inferTypeExpr currentMod aritiesMap globalClassFields compBound stepExpr
                  compStepCode = boxUnbox renames valueEnums globalClassFields currentMod tOut compStepTy compStepRaw
                  compLoop =
                    if unwrapType elTy == Int then
                      "        match purust_core::IntItemsRef::from(&__comp_arr) {\n" <>
                      "            purust_core::IntItemsRef::Ints32(__fl_ints) => {\n" <>
                      "                for &__fl_el32 in __fl_ints.iter() {\n" <>
                      (if elParam /= "_" then "                    let mut " <> elParam <> ": i64 = __fl_el32 as i64;\n" else "") <>
                      "                    __comp_v = " <> compStepCode <> ";\n" <>
                      "                }\n" <>
                      "            }\n" <>
                      "            purust_core::IntItemsRef::Ints(__fl_ints) => {\n" <>
                      "                for &__fl_el in __fl_ints.iter() {\n" <>
                      (if elParam /= "_" then "                    let mut " <> elParam <> ": i64 = __fl_el;\n" else "") <>
                      "                    __comp_v = " <> compStepCode <> ";\n" <>
                      "                }\n" <>
                      "            }\n" <>
                      "            _ => {\n" <>
                      "                for __fl_el in __comp_arr.array_iter() {\n" <>
                      (if elParam /= "_" then "                    let mut " <> elParam <> " = (__fl_el).unwrap_int();\n" else "") <>
                      "                    __comp_v = " <> compStepCode <> ";\n" <>
                      "                }\n" <>
                      "            }\n" <>
                      "        }\n"
                    else if borrowRecordEl then
                      "        if let std::option::Option::Some(__fl_slice) = __comp_arr.boxed_array_slice_now() {\n" <>
                      "            for __fl_el in __fl_slice.iter() {\n" <>
                      "                let " <> elParam <> " = __fl_el;\n" <>
                      "                __comp_v = " <> compStepCode <> ";\n" <>
                      "            }\n" <>
                      "        } else {\n" <>
                      "            for __fl_el in __comp_arr.array_iter() {\n" <>
                      boxedBindEl <>
                      "                __comp_v = " <> compStepCode <> ";\n" <>
                      "            }\n" <>
                      "        }\n"
                    else
                      "        for __fl_el in __comp_arr.array_iter() {\n" <>
                      boxedBindEl <>
                      "            __comp_v = " <> compStepCode <> ";\n" <>
                      "        }\n"
                  initBind = if isIdentityInit then "" else "    let __comp_init: " <> accTyStr <> " = " <> initCode <> ";\n"
                  initV = if isIdentityInit then "__comp_x" else "(__comp_init).invoke(__comp_x)"
                in Just $
                  "{\n" <> initBind <>
                  "    let __comp_arr = " <> arrCode <> ";\n" <>
                  outClones <>
                  "    purust_core::Func1::Shared(std::rc::Rc::new(move |mut __comp_x: " <> tInStr <> "| -> " <> tOutStr <> " {\n" <>
                  inClones <>
                  "        let mut __comp_v: " <> tOutStr <> " = " <> initV <> ";\n" <>
                  compLoop <>
                  "        __comp_v\n" <>
                  "    }))\n}"
              _ -> Nothing
      _, _ -> Nothing
