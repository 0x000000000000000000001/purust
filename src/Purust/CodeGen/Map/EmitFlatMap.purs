-- | Emits flat HashMap/HashSet producer expressions for read-only map let bindings.
module Purust.CodeGen.Map.EmitFlatMap
  ( emitFlatMapProducer
  ) where

import Prelude
import PureScript.Backend.Optimizer.Syntax (BackendSyntax(..))
import PureScript.Backend.Optimizer.Semantics (NeutralExpr(..))
import Purust.DataLayout (ValueEnums)
import PureScript.Backend.Optimizer.CoreFn (ExprType(..), Ident(..), ModuleName(..), Qualified(..))
import Data.Array as Array
import Data.Tuple (Tuple(..))
import Data.Set as Set
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe)
import Purust.CodeGen.Types (EmitExprFn, FlatMapKind(..), FlatMapSource(..), LoopContext, ReuseContext)
import Purust.CodeGen.TypeRepr (boxUnbox, closedRecordStruct, codegenExprTypeWithValueEnums, directCallName, exprChildren, extractAllArgTypes, extractDirectAbsParams, freeVariables, isEffectNode, localVarName, stripCodegenWrappers, unwrapType)
import Purust.CodeGen.Ir.Core (inferTypeExpr, shadowReuseVars)
import Purust.CodeGen.Map.BatchEmit (emitTupleMapBatchBorrowedInt, emitTupleMapBatchPipeline)
import Purust.CodeGen.Map.EmitCalls (emitMapIntrinsicCallMode)

emitFlatMapProducer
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
  -> String
  -> { kind :: FlatMapKind, source :: FlatMapSource }
  -> { decls :: String, expr :: String }
emitFlatMapProducer emitExpr renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound alive bindName fm =
  case fm.source of
    FlatMapCall c ->
      { decls: ""
      , expr: fromMaybe "unreachable!()"
          (emitMapIntrinsicCallMode emitExpr (Just fm.kind) renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound alive Any c.fn c.args)
      }
    FlatMapTupleBatch pipe ->
      if fm.kind == FlatTupleBorrowedIntHashMap then
        emitTupleMapBatchBorrowedInt emitExpr bindName renames valueEnums currentMod allZeroArity reuseContext aritiesMap globalClassFields bound alive pipe
      else
        { decls: ""
        , expr: emitTupleMapBatchPipeline emitExpr true renames valueEnums currentMod allZeroArity reuseContext aritiesMap globalClassFields bound alive pipe
        }
    FlatMapIntInsertFold { elParam, arr, keyExpr, valExpr } ->
      let arrRaw = emitExpr renames valueEnums currentMod allZeroArity reuseContext Nothing aritiesMap globalClassFields bound (Set.union alive (Set.delete elParam (Set.union (freeVariables keyExpr) (freeVariables valExpr)))) false arr
          arrAct = inferTypeExpr currentMod aritiesMap globalClassFields bound arr
          arrCode = boxUnbox renames valueEnums globalClassFields currentMod Any arrAct arrRaw
          elTy = case unwrapType arrAct of
            Array inner -> inner
            _ -> Any
          elBound = Map.insert elParam elTy bound
          stepReuse = shadowReuseVars [ elParam ] reuseContext
          valFvs = freeVariables valExpr
          kAlive = Set.delete elParam (Set.union alive valFvs)
          vAlive = Set.delete elParam alive
          elCaptured ce =
            if not (Set.member elParam (freeVariables ce)) then false
            else if isEffectNode ce then true
            else case stripCodegenWrappers ce of
              NeutralExpr (Abs _ _) -> true
              NeutralExpr (UncurriedAbs _ _) -> true
              NeutralExpr (UncurriedEffectAbs _ _) -> true
              NeutralExpr (LetRec _ _ _) -> true
              _ -> Array.any elCaptured (exprChildren ce)
          emitStep isBorrowedRef =
            let curReuse = if isBorrowedRef then stepReuse { borrowedRefValVars = Set.insert elParam stepReuse.borrowedRefValVars } else stepReuse
                kRaw = emitExpr renames valueEnums currentMod allZeroArity curReuse Nothing aritiesMap globalClassFields elBound (Set.insert elParam kAlive) false keyExpr
                kCode = boxUnbox renames valueEnums globalClassFields currentMod Int (inferTypeExpr currentMod aritiesMap globalClassFields elBound keyExpr) kRaw
                vCode =
                  if isBorrowedRef && localVarName valExpr == Just elParam then
                    case closedRecordStruct reuseContext.typedRecordLayouts renames reuseContext.knownRecordShapes elTy of
                      Just rec ->
                        "match " <> elParam <> " { purust_core::Value::" <> rec.structName <> "(ref __rr) => purust_core::Value::" <> rec.structName <> "(std::clone::Clone::clone(__rr)), __rb => __rb.clone() }"
                      Nothing ->
                        let vRaw = emitExpr renames valueEnums currentMod allZeroArity curReuse Nothing aritiesMap globalClassFields elBound vAlive false valExpr
                        in boxUnbox renames valueEnums globalClassFields currentMod Any (inferTypeExpr currentMod aritiesMap globalClassFields elBound valExpr) vRaw
                  else
                    let vRaw = emitExpr renames valueEnums currentMod allZeroArity curReuse Nothing aritiesMap globalClassFields elBound vAlive false valExpr
                    in boxUnbox renames valueEnums globalClassFields currentMod Any (inferTypeExpr currentMod aritiesMap globalClassFields elBound valExpr) vRaw
            in "__fmi_pairs.push((" <> kCode <> ", " <> vCode <> "));"
          canBorrowSlice = codegenExprTypeWithValueEnums valueEnums currentMod false elTy == "crate::UnknownType"
            && not (elCaptured keyExpr) && not (elCaptured valExpr)
      in { decls: ""
         , expr:
             "{\n" <>
             "        let __fmi_arr = " <> arrCode <> ";\n" <>
             "        let mut __fmi_pairs: std::vec::Vec<(i64, crate::UnknownType)> = std::vec::Vec::with_capacity(__fmi_arr.array_len());\n" <>
             (if canBorrowSlice then
               "        if let std::option::Option::Some(__fmi_sl) = __fmi_arr.boxed_array_slice_now() {\n" <>
               "            for __fmi_el in __fmi_sl.iter() {\n" <>
               "                let " <> elParam <> " = __fmi_el;\n" <>
               "                " <> emitStep true <> "\n" <>
               "            }\n" <>
               "        } else {\n" <>
               "            for __fmi_el in __fmi_arr.array_iter() {\n" <>
               "                let mut " <> elParam <> " = " <> boxUnbox renames valueEnums globalClassFields currentMod elTy Any "__fmi_el" <> ";\n" <>
               "                " <> emitStep false <> "\n" <>
               "            }\n" <>
               "        }\n"
              else
               "        for __fmi_el in __fmi_arr.array_iter() {\n" <>
               "            let mut " <> elParam <> " = " <> boxUnbox renames valueEnums globalClassFields currentMod elTy Any "__fmi_el" <> ";\n" <>
               "            " <> emitStep false <> "\n" <>
               "        }\n") <>
             "        " <> (if currentMod == "Data_Map_Internal" then "crate::" else "Purs_Data_Map_Internal::") <> "__PurustFlatIntTable::from_pairs(__fmi_pairs)\n" <>
             "    }"
         }
    FlatMapForeignObjectFromArray { arr } ->
      let tupleRust = if currentMod == "Data_Tuple" then "crate::Tuple" else "Purs_Data_Tuple::Tuple"
          raw = emitExpr renames valueEnums currentMod allZeroArity reuseContext Nothing aritiesMap globalClassFields bound alive false arr
          act = inferTypeExpr currentMod aritiesMap globalClassFields bound arr
          arrCode = boxUnbox renames valueEnums globalClassFields currentMod Any act raw
          kArr = "__fmk_" <> bindName <> "_arr"
          kSlow = "__fmk_" <> bindName <> "_slow"
      in { decls:
             "    let " <> kArr <> " = " <> arrCode <> ";\n" <>
             "    let mut " <> kSlow <> ": std::vec::Vec<crate::UnknownType> = std::vec::Vec::new();\n"
         , expr:
             "{\n" <>
             "        let __fo_slice: &[crate::UnknownType] = if let std::option::Option::Some(__s) = " <> kArr <> ".boxed_array_slice_now() { __s } else { " <> kSlow <> " = " <> kArr <> ".array_iter().collect(); &" <> kSlow <> " };\n" <>
             "        let mut __fo_entries: std::vec::Vec<(&str, &crate::UnknownType)> = std::vec::Vec::with_capacity(__fo_slice.len());\n" <>
             "        let mut __fo_idx: std::collections::HashMap<&str, usize, purust_core::PurustFxBuildHasher> = std::collections::HashMap::with_capacity_and_hasher(__fo_slice.len(), Default::default());\n" <>
             "        let mut __fo_has_ai: bool = false;\n" <>
             "        for __el in __fo_slice.iter() {\n" <>
             "            let " <> tupleRust <> "::Tuple(ref __k, ref __v) = *__el.unwrap_class::<" <> tupleRust <> ">();\n" <>
             "            let __ks = __k.unwrap_string_ref();\n" <>
             "            match __fo_idx.entry(__ks) {\n" <>
             "                std::collections::hash_map::Entry::Occupied(__e) => { __fo_entries[*__e.get()].1 = __v; }\n" <>
             "                std::collections::hash_map::Entry::Vacant(__e) => {\n" <>
             "                    if !__fo_has_ai && __ks.as_bytes().first().is_some_and(|__b| __b.is_ascii_digit()) {\n" <>
             "                        if __ks.parse::<u32>().ok().filter(|__n| *__n != u32::MAX && __n.to_string() == __ks).is_some() {\n" <>
             "                            __fo_has_ai = true;\n" <>
             "                        }\n" <>
             "                    }\n" <>
             "                    __e.insert(__fo_entries.len());\n" <>
             "                    __fo_entries.push((__ks, __v));\n" <>
             "                }\n" <>
             "            }\n" <>
             "        }\n" <>
             "        (__fo_entries, __fo_idx, __fo_has_ai)\n" <>
             "    }"
         }
    FlatMapStrUnionFold { init, arr, combine } ->
      let mapPrefix = if currentMod == "Data_Map_Internal" then "crate::" else "Purs_Data_Map_Internal::"
          mapTy = ADT "Map" [ "Data", "Map", "Internal", "Map" ] []
          mapRustRepr = "std::rc::Rc<" <> mapPrefix <> "Map>"
          boxTo ty curB curA e =
            let raw = emitExpr renames valueEnums currentMod allZeroArity reuseContext Nothing aritiesMap globalClassFields curB curA false e
                act = inferTypeExpr currentMod aritiesMap globalClassFields curB e
            in boxUnbox renames valueEnums globalClassFields currentMod ty act raw
          isEmptyInit e = case stripCodegenWrappers e of
            NeutralExpr (Var (Qualified (Just (ModuleName "Data.Map.Internal")) (Ident "empty"))) -> true
            NeutralExpr (Var (Qualified Nothing (Ident "empty"))) | currentMod == "Data_Map_Internal" -> true
            NeutralExpr (CtorSaturated (Qualified (Just (ModuleName "Data.Map.Internal")) _) _ _ (Ident "Leaf") []) -> true
            _ -> false
          emptyInit = isEmptyInit init
          initCode = boxTo mapTy bound (Set.unions [ alive, freeVariables arr, freeVariables combine ]) init
          arrCode = boxTo Any bound (Set.union alive (freeVariables combine)) arr
          isIntVal = fm.kind == FlatStrIntBorrowedHashMap
          combCode =
            if isIntVal then case directCallName currentMod combine of
              Just "Data_Semiring_intAdd" ->
                { bind: "", ref: "|__a: i64, __b: i64| ((__a as i32).wrapping_add(__b as i32)) as i64" }
              Just "Data_Ring_intSub" ->
                { bind: "", ref: "|__a: i64, __b: i64| ((__a as i32).wrapping_sub(__b as i32)) as i64" }
              Just "Data_Semiring_intMul" ->
                { bind: "", ref: "|__a: i64, __b: i64| purust_core::int_mul(__a, __b)" }
              _ -> case extractDirectAbsParams 2 combine of
                Just (Tuple [ p0, p1 ] cBody) ->
                  let cb0 = if p0 /= "_" then Map.insert p0 Int bound else bound
                      cBound = if p1 /= "_" then Map.insert p1 Int cb0 else cb0
                      cFree = Set.delete p1 (Set.delete p0 (freeVariables cBody))
                      cAlive = Set.delete p1 (Set.delete p0 (Set.union alive cFree))
                      b0c = if p0 /= "_" then "let mut " <> p0 <> ": i64 = __a; " else ""
                      b1c = if p1 /= "_" then "let mut " <> p1 <> ": i64 = __b; " else ""
                      cRaw = emitExpr renames valueEnums currentMod allZeroArity reuseContext Nothing aritiesMap globalClassFields cBound cAlive false cBody
                      cTy = inferTypeExpr currentMod aritiesMap globalClassFields cBound cBody
                      cFinal = boxUnbox renames valueEnums globalClassFields currentMod Int cTy cRaw
                  in { bind: "", ref: "|__a: i64, __b: i64| -> i64 { " <> b0c <> b1c <> cFinal <> " }" }
                _ -> { bind: "", ref: "|__a: i64, __b: i64| ((__a as i32).wrapping_add(__b as i32)) as i64" }
            else case directCallName currentMod combine of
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
                  let fC = boxTo (Func [ Any, Any ] Any) bound alive combine
                  in { bind: "let __mb_f = " <> fC <> "; ", ref: "|__a, __b| __mb_f(__a, __b)" }
          kInit = "__fmk_" <> bindName <> "_init"
          kArr = "__fmk_" <> bindName <> "_arr"
          kSlow = "__fmk_" <> bindName <> "_slow"
          initDecl = if emptyInit then "" else "    let " <> kInit <> ": " <> mapRustRepr <> " = " <> initCode <> ";\n"
          initCapExpr = if emptyInit then "0usize" else mapPrefix <> "__purust_map_sz(" <> kInit <> ".as_ref()) as usize"
      in if isIntVal then
        let initTbl = if emptyInit then
              "        let __mb_cap = (__fl_slice.len().saturating_mul(2)).max(64);\n" <>
              "        let mut __mb_tbl = " <> mapPrefix <> "__PurustLinearStringMap::<i64>::with_capacity(__mb_cap);\n"
            else
              "        let mut __mb_tbl = " <> mapPrefix <> "__PurustLinearStringMap::<i64>::from_map_int(" <> kInit <> ".as_ref());\n"
        in { decls:
               initDecl <>
               "    let " <> kArr <> " = " <> arrCode <> ";\n" <>
               "    let mut " <> kSlow <> ": std::vec::Vec<crate::UnknownType> = std::vec::Vec::new();\n"
           , expr:
               "{\n" <>
               "        " <> combCode.bind <>
               "        let __mb_comb = " <> combCode.ref <> ";\n" <>
               "        let __fl_slice: &[crate::UnknownType] = if let std::option::Option::Some(__s) = " <> kArr <> ".boxed_array_slice_now() { __s } else { " <> kSlow <> " = " <> kArr <> ".array_iter().collect(); &" <> kSlow <> " };\n" <>
               initTbl <>
               "        for __fl_el in __fl_slice.iter() {\n" <>
               "            let __mb_m = __fl_el.unwrap_class::<" <> mapPrefix <> "Map>();\n" <>
               "            __mb_tbl.combine_from_map(__mb_m, &__mb_comb);\n" <>
               "        }\n" <>
               "        __mb_tbl\n" <>
               "    }"
           }
      else
        let initFill = if emptyInit then "" else
              "        " <> mapPrefix <> "__purust_map_visit_entries_str(" <> kInit <> ".as_ref(), &mut |__k, __v| { __mb_tbl.insert(__k, __v.clone()); });\n"
            entryCode =
              "                match __mb_tbl.entry(__k) {\n" <>
              "                    std::collections::hash_map::Entry::Occupied(mut __e) => {\n" <>
              "                        let __old = std::mem::replace(__e.get_mut(), purust_core::Value::Unit);\n" <>
              "                        *__e.get_mut() = __mb_comb(__old, __v.clone());\n" <>
              "                    }\n" <>
              "                    std::collections::hash_map::Entry::Vacant(__e) => { __e.insert(__v.clone()); }\n" <>
              "                }\n"
        in { decls:
               initDecl <>
               "    let " <> kArr <> " = " <> arrCode <> ";\n" <>
               "    let mut " <> kSlow <> ": std::vec::Vec<crate::UnknownType> = std::vec::Vec::new();\n"
           , expr:
               "{\n" <>
               "        " <> combCode.bind <>
               "        let __mb_comb = " <> combCode.ref <> ";\n" <>
               "        let __fl_slice: &[crate::UnknownType] = if let std::option::Option::Some(__s) = " <> kArr <> ".boxed_array_slice_now() { __s } else { " <> kSlow <> " = " <> kArr <> ".array_iter().collect(); &" <> kSlow <> " };\n" <>
               "        let __mb_cap = (" <> initCapExpr <> ").max(__fl_slice.len() / 2).min(512).max(64);\n" <>
               "        let mut __mb_tbl: std::collections::HashMap<std::borrow::Cow<'_, str>, crate::UnknownType, purust_core::PurustFxBuildHasher> = std::collections::HashMap::with_capacity_and_hasher(__mb_cap, Default::default());\n" <>
               initFill <>
               "        for __fl_el in __fl_slice.iter() {\n" <>
               "            let __mb_m = __fl_el.unwrap_class::<" <> mapPrefix <> "Map>();\n" <>
               "            " <> mapPrefix <> "__purust_map_visit_entries_str(__mb_m, &mut |__k, __v| {\n" <>
               entryCode <>
               "            });\n" <>
               "        }\n" <>
               "        __mb_tbl\n" <>
               "    }"
           }
