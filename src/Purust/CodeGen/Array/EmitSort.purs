-- | Emits foldMap-to-String, sort, and sortWith array intrinsics.
module Purust.CodeGen.Array.EmitSort
  ( emitArraySort
  ) where

import Prelude
import PureScript.Backend.Optimizer.Syntax (BackendAccessor(..), BackendOperator(..), BackendOperator2(..), BackendSyntax(..))
import PureScript.Backend.Optimizer.Semantics (NeutralExpr(..))
import Purust.DataLayout (ValueEnums)
import Purust.Utf16 (rustStrLiteral)
import PureScript.Backend.Optimizer.CoreFn (ExprType(..), Ident(..), Literal(..))
import Data.String as String
import Data.Array as Array
import Data.Array.NonEmpty as NonEmptyArray
import Data.Newtype (unwrap)
import Data.Tuple (Tuple(..))
import Data.Set as Set
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe, isNothing)
import Purust.CodeGen.Types (ArrayIntrinsic(..), EmitExprFn, LoopContext, ReuseContext, SortOrdKind(..))
import Purust.CodeGen.TypeRepr (boxUnbox, codegenExprTypeWithValueEnums, directCallName, exprChildren, extractAbsParams, extractAllArgTypes, extractDirectAbsParams, freeVariables, localVarName, sanitizeIdent, stripCodegenWrappers, unwrapType)
import Purust.CodeGen.Ir.Core (inferTypeExpr)
import Purust.CodeGen.Ir.Analysis (argLoopContext)

emitArraySort ::
  EmitExprFn ->
  Map.Map String String ->
  ValueEnums ->
  String ->
  Set.Set String ->
  ReuseContext ->
  Maybe LoopContext ->
  Map.Map String ExprType ->
  Map.Map String (Array (Tuple String ExprType)) ->
  Map.Map String ExprType ->
  Set.Set String ->
  ExprType ->
  ArrayIntrinsic ->
  String
emitArraySort emitExpr renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound alive appTy spec =
  let
    argLoop = argLoopContext mbLoop
    baseCtx = reuseContext { targetArrayPush = Nothing, targetUnboxedRet = Nothing }
    boxToWithAlive targetTy curBound curAlive expr =
      let raw = emitExpr renames valueEnums currentMod allZeroArity baseCtx argLoop aritiesMap globalClassFields curBound curAlive false expr
      in boxUnbox renames valueEnums globalClassFields currentMod targetTy (inferTypeExpr currentMod aritiesMap globalClassFields curBound expr) raw
  in case spec of
    FoldMapStringArray { fn: fExpr, arr } ->
      let
        flattenStrParts e = case stripCodegenWrappers e of
          NeutralExpr (PrimOp (Op2 OpStringAppend x y)) -> flattenStrParts x <> flattenStrParts y
          NeutralExpr (App fn as)
            | directCallName currentMod fn == Just "Data_Semigroup_concatString"
            , [ x, y ] <- NonEmptyArray.toArray as -> flattenStrParts x <> flattenStrParts y
          NeutralExpr (UncurriedApp fn as)
            | directCallName currentMod fn == Just "Data_Semigroup_concatString"
            , [ x, y ] <- as -> flattenStrParts x <> flattenStrParts y
          NeutralExpr (Lit (LitString "")) -> []
          _ -> [ e ]
        emitPushPart stepReuse stepBound partAlive p = case stripCodegenWrappers p of
          NeutralExpr (Lit (LitString s)) ->
            "        __fm_out.push_str(" <> rustStrLiteral s <> ");\n"
          NeutralExpr (App f as) | [ a ] <- NonEmptyArray.toArray as -> case directCallName currentMod f of
            Just "Data_Show_showIntImpl" ->
              let raw = emitExpr renames valueEnums currentMod allZeroArity stepReuse Nothing aritiesMap globalClassFields stepBound partAlive false a
                  aCode = boxUnbox renames valueEnums globalClassFields currentMod Int (inferTypeExpr currentMod aritiesMap globalClassFields stepBound a) raw
              in "        purust_core::purust_show_int_into(&mut __fm_out, " <> aCode <> ");\n"
            Just "Data_Show_showNumberImpl" ->
              let raw = emitExpr renames valueEnums currentMod allZeroArity stepReuse Nothing aritiesMap globalClassFields stepBound partAlive false a
                  aCode = boxUnbox renames valueEnums globalClassFields currentMod Number (inferTypeExpr currentMod aritiesMap globalClassFields stepBound a) raw
              in "        purust_core::purust_show_number_into(&mut __fm_out, " <> aCode <> ");\n"
            Just "Data_Show_showCharImpl" ->
              let raw = emitExpr renames valueEnums currentMod allZeroArity stepReuse Nothing aritiesMap globalClassFields stepBound partAlive false a
                  aCode = boxUnbox renames valueEnums globalClassFields currentMod Char (inferTypeExpr currentMod aritiesMap globalClassFields stepBound a) raw
              in "        purust_core::purust_show_char_into(&mut __fm_out, " <> aCode <> ");\n"
            Just "Data_String_CodeUnits_singleton" ->
              let raw = emitExpr renames valueEnums currentMod allZeroArity stepReuse Nothing aritiesMap globalClassFields stepBound partAlive false a
                  aCode = boxUnbox renames valueEnums globalClassFields currentMod Char (inferTypeExpr currentMod aritiesMap globalClassFields stepBound a) raw
              in "        __fm_out.push(" <> aCode <> ");\n"
            Just "Data_Show_showStringImpl" -> case localVarName a of
              Just nm | Set.member nm stepReuse.borrowedStrVars ->
                "        purust_core::purust_show_string_into(&mut __fm_out, " <> nm <> ");\n"
              Just nm | map unwrapType (Map.lookup nm stepBound) == Just String ->
                "        purust_core::purust_show_string_into(&mut __fm_out, " <> nm <> ".as_str());\n"
              _ ->
                let raw = emitExpr renames valueEnums currentMod allZeroArity stepReuse Nothing aritiesMap globalClassFields stepBound partAlive false a
                    aCode = boxUnbox renames valueEnums globalClassFields currentMod String (inferTypeExpr currentMod aritiesMap globalClassFields stepBound a) raw
                in "        { let __fm_ps = " <> aCode <> "; purust_core::purust_show_string_into(&mut __fm_out, __fm_ps.as_str()); }\n"
            _ ->
              let raw = emitExpr renames valueEnums currentMod allZeroArity stepReuse Nothing aritiesMap globalClassFields stepBound partAlive false p
                  sCode = boxUnbox renames valueEnums globalClassFields currentMod String (inferTypeExpr currentMod aritiesMap globalClassFields stepBound p) raw
              in "        { let __fm_ps = " <> sCode <> "; __fm_out.push_str(__fm_ps.as_str()); }\n"
          _ -> case localVarName p of
            Just nm | Set.member nm stepReuse.borrowedStrVars ->
              "        __fm_out.push_str(" <> nm <> ");\n"
            Just nm | map unwrapType (Map.lookup nm stepBound) == Just String ->
              "        __fm_out.push_str(" <> nm <> ".as_str());\n"
            _ ->
              let raw = emitExpr renames valueEnums currentMod allZeroArity stepReuse Nothing aritiesMap globalClassFields stepBound partAlive false p
                  sCode = boxUnbox renames valueEnums globalClassFields currentMod String (inferTypeExpr currentMod aritiesMap globalClassFields stepBound p) raw
              in "        { let __fm_ps = " <> sCode <> "; __fm_out.push_str(__fm_ps.as_str()); }\n"
        emitPushExpr stepReuse stepBound loopAlive bodyExpr =
          let parts = flattenStrParts bodyExpr
              partsFree = map freeVariables parts
          in String.joinWith "" (Array.mapWithIndex (\i p ->
               let subVars = Array.foldl Set.union Set.empty (Array.drop (i + 1) partsFree)
               in emitPushPart stepReuse stepBound (Set.union loopAlive subVars) p
             ) parts)
        loopCode = case directCallName currentMod fExpr of
          Just "Data_Show_showIntImpl" ->
            let arrCode = boxToWithAlive Any bound alive arr
            in "{\n    let __fm_arr = " <> arrCode <> ";\n    match purust_core::IntItems::from(&__fm_arr) {\n" <>
               "        purust_core::IntItems::Ints32(__fm_ints) => {\n" <>
               "            let mut __fm_out = String::with_capacity(__fm_ints.len().saturating_mul(8));\n" <>
               "            for &__fm_el in __fm_ints.iter() { purust_core::purust_show_int_into(&mut __fm_out, __fm_el as i64); }\n" <>
               "            __fm_out\n        }\n" <>
               "        purust_core::IntItems::Ints(__fm_ints) => {\n" <>
               "            let mut __fm_out = String::with_capacity(__fm_ints.len().saturating_mul(8));\n" <>
               "            for &__fm_el in __fm_ints.iter() { purust_core::purust_show_int_into(&mut __fm_out, __fm_el); }\n" <>
               "            __fm_out\n        }\n" <>
               "        _ => {\n" <>
               "            let mut __fm_out = String::with_capacity(__fm_arr.array_len().saturating_mul(8));\n" <>
               "            for __fm_el in __fm_arr.array_iter() { purust_core::purust_show_int_into(&mut __fm_out, __fm_el.unwrap_int()); }\n" <>
               "            __fm_out\n        }\n    }\n}"
          Just "Data_Show_showNumberImpl" ->
            let arrCode = boxToWithAlive Any bound alive arr
            in "{\n    let __fm_arr = " <> arrCode <> ";\n    match purust_core::IntItems::from(&__fm_arr) {\n" <>
               "        purust_core::IntItems::Numbers(__fm_nums) => {\n" <>
               "            let mut __fm_out = String::with_capacity(__fm_nums.len().saturating_mul(12));\n" <>
               "            for &__fm_el in __fm_nums.iter() { purust_core::purust_show_number_into(&mut __fm_out, __fm_el); }\n" <>
               "            __fm_out\n        }\n" <>
               "        _ => {\n" <>
               "            let mut __fm_out = String::with_capacity(__fm_arr.array_len().saturating_mul(12));\n" <>
               "            for __fm_el in __fm_arr.array_iter() { purust_core::purust_show_number_into(&mut __fm_out, __fm_el.unwrap_number()); }\n" <>
               "            __fm_out\n        }\n    }\n}"
          _ -> case extractDirectAbsParams 1 fExpr of
            Just (Tuple [ elParam ] body) ->
              let fnTy = inferTypeExpr currentMod aritiesMap globalClassFields bound fExpr
                  elTy = fromMaybe Any (Array.index (extractAllArgTypes fnTy) 0)
                  outerFree = Set.delete elParam (freeVariables body)
                  arrCode = boxToWithAlive Any bound (Set.union alive outerFree) arr
                  loopBound = if elParam /= "_" then Map.insert elParam elTy bound else bound
                  loopAlive = Set.union alive outerFree
                  borrowStr = elParam /= "_" && unwrapType elTy == String
                  stepReuse =
                    if borrowStr then reuseContext { borrowedStrVars = Set.insert elParam reuseContext.borrowedStrVars, knownAsciiStrVars = Map.delete elParam reuseContext.knownAsciiStrVars }
                    else reuseContext { borrowedStrVars = Set.delete elParam reuseContext.borrowedStrVars, knownAsciiStrVars = Map.delete elParam reuseContext.knownAsciiStrVars }
                  pushCode = emitPushExpr stepReuse loopBound loopAlive body
                  bindBoxedEl src =
                    if elParam == "_" then ""
                    else if borrowStr then "        let " <> elParam <> ": &str = " <> src <> ".unwrap_string_ref();\n"
                    else if unwrapType elTy == Int then "        let mut " <> elParam <> ": i64 = " <> src <> ".unwrap_int();\n"
                    else if unwrapType elTy == Number then "        let mut " <> elParam <> ": f64 = " <> src <> ".unwrap_number();\n"
                    else "        let mut " <> elParam <> " = " <> boxUnbox renames valueEnums globalClassFields currentMod elTy Any (src <> ".clone()") <> ";\n"
                  boxedLoop =
                    "    let mut __fm_out = String::with_capacity(__fm_arr.array_len().saturating_mul(8));\n" <>
                    "    if let std::option::Option::Some(__fm_slice) = __fm_arr.boxed_array_slice_now() {\n" <>
                    "        for __fm_el in __fm_slice.iter() {\n" <> bindBoxedEl "__fm_el" <> pushCode <> "        }\n" <>
                    "    } else {\n" <>
                    "        for __fm_el in __fm_arr.array_iter() {\n" <> bindBoxedEl "__fm_el" <> pushCode <> "        }\n" <>
                    "    }\n    __fm_out"
              in if unwrapType elTy == Int then
                   let bindI = if elParam /= "_" then "            let mut " <> elParam <> ": i64 = __fm_el;\n" else ""
                   in "{\n    let __fm_arr = " <> arrCode <> ";\n    match purust_core::IntItems::from(&__fm_arr) {\n" <>
                      "        purust_core::IntItems::Ints32(__fm_ints) => {\n" <>
                      "            let mut __fm_out = String::with_capacity(__fm_ints.len().saturating_mul(8));\n" <>
                      "            for &__fm_el32 in __fm_ints.iter() {\n                let __fm_el: i64 = __fm_el32 as i64;\n" <> bindI <> pushCode <> "            }\n" <>
                      "            __fm_out\n        }\n" <>
                      "        purust_core::IntItems::Ints(__fm_ints) => {\n" <>
                      "            let mut __fm_out = String::with_capacity(__fm_ints.len().saturating_mul(8));\n" <>
                      "            for &__fm_el in __fm_ints.iter() {\n" <> bindI <> pushCode <> "            }\n" <>
                      "            __fm_out\n        }\n" <>
                      "        _ => {\n" <> boxedLoop <> "\n        }\n    }\n}"
                 else if unwrapType elTy == Number then
                   let bindN = if elParam /= "_" then "            let mut " <> elParam <> ": f64 = __fm_el;\n" else ""
                   in "{\n    let __fm_arr = " <> arrCode <> ";\n    match purust_core::IntItems::from(&__fm_arr) {\n" <>
                      "        purust_core::IntItems::Numbers(__fm_nums) => {\n" <>
                      "            let mut __fm_out = String::with_capacity(__fm_nums.len().saturating_mul(12));\n" <>
                      "            for &__fm_el in __fm_nums.iter() {\n" <> bindN <> pushCode <> "            }\n" <>
                      "            __fm_out\n        }\n" <>
                      "        _ => {\n" <> boxedLoop <> "\n        }\n    }\n}"
                 else
                   "{\n    let __fm_arr = " <> arrCode <> ";\n" <> boxedLoop <> "\n}"
            _ ->
              let fCode = boxToWithAlive (Func [ Any ] String) bound (Set.union alive (freeVariables arr)) fExpr
                  arrCode = boxToWithAlive Any bound alive arr
              in "{\n    let __fm_f = " <> fCode <> ";\n    let __fm_arr = " <> arrCode <> ";\n" <>
                 "    let mut __fm_out = String::with_capacity(__fm_arr.array_len().saturating_mul(8));\n" <>
                 "    if let std::option::Option::Some(__fm_slice) = __fm_arr.boxed_array_slice_now() {\n" <>
                 "        for __fm_el in __fm_slice.iter() { let __fm_s = __fm_f(__fm_el.clone()); __fm_out.push_str(__fm_s.as_str()); }\n" <>
                 "    } else {\n" <>
                 "        for __fm_el in __fm_arr.array_iter() { let __fm_s = __fm_f(__fm_el.clone()); __fm_out.push_str(__fm_s.as_str()); }\n" <>
                 "    }\n    __fm_out\n}"
      in boxUnbox renames valueEnums globalClassFields currentMod appTy String loopCode

    SortArray { isST, ordKind, cmp, ordDict, arr } ->
      let
        arrStPrefix = if currentMod == "Data_Array_ST" then "crate::" else "Purs_Data_Array_ST::"
        orderingPrefix = if currentMod == "Data_Ordering" then "crate::" else "Purs_Data_Ordering::"
        orderingAdt = ADT "Ordering" [ "Data", "Ordering", "Ordering" ] []
        ordAdt = ADT "Ord" [ "Data", "Ord", "Ord" ] []
        numCmpExpr a b =
          "{ let __a = " <> a <> "; let __b = " <> b <> "; if __a < __b { std::cmp::Ordering::Less } else if __a > __b { std::cmp::Ordering::Greater } else { std::cmp::Ordering::Equal } }"
        ordMatchExpr ordCode =
          "match " <> ordCode <> " { " <> orderingPrefix <> "Ordering::LT => std::cmp::Ordering::Less, " <> orderingPrefix <> "Ordering::EQ => std::cmp::Ordering::Equal, " <> orderingPrefix <> "Ordering::GT => std::cmp::Ordering::Greater }"
        emitResult code = boxUnbox renames valueEnums globalClassFields currentMod appTy Any code
      in case ordKind of
        Just SortIntAsc ->
          let arrCode = boxToWithAlive Any bound alive arr
          in if isST then
            emitResult (arrStPrefix <> "Data_Array_ST_sort_ints_asc_now(" <> arrCode <> ")")
          else
            emitResult ("{\n    let __sa_xs = " <> arrCode <> ";\n    match purust_core::IntItems::from(&__sa_xs) {\n        purust_core::IntItems::Ints32(__sa_ints) => purust_core::sort_int32_array_asc(__sa_ints, __sa_xs),\n        purust_core::IntItems::Ints(__sa_ints) => purust_core::sort_int_array_asc(__sa_ints, __sa_xs),\n        _ => {\n            let mut __sa_out = __sa_xs.unwrap_array().as_ref().clone();\n            __sa_out.sort_by(|__sa_l, __sa_r| __sa_l.unwrap_int().cmp(&__sa_r.unwrap_int()));\n            crate::mk_array(__sa_out)\n        }\n    }\n}")
        Just SortIntDesc ->
          let arrCode = boxToWithAlive Any bound alive arr
          in if isST then
            emitResult (arrStPrefix <> "Data_Array_ST_sort_ints_desc_now(" <> arrCode <> ")")
          else
            emitResult ("{\n    let __sa_xs = " <> arrCode <> ";\n    match purust_core::IntItems::from(&__sa_xs) {\n        purust_core::IntItems::Ints32(__sa_ints) => purust_core::sort_int32_array_desc(__sa_ints, __sa_xs),\n        purust_core::IntItems::Ints(__sa_ints) => purust_core::sort_int_array_desc(__sa_ints, __sa_xs),\n        _ => {\n            let mut __sa_out = __sa_xs.unwrap_array().as_ref().clone();\n            __sa_out.sort_by(|__sa_l, __sa_r| __sa_r.unwrap_int().cmp(&__sa_l.unwrap_int()));\n            crate::mk_array(__sa_out)\n        }\n    }\n}")
        Just SortStrAsc ->
          let arrCode = boxToWithAlive Any bound alive arr
          in if isST then
            emitResult (arrStPrefix <> "Data_Array_ST_sort_by_inline(|__sa_l, __sa_r| __sa_l.unwrap_string_ref().cmp(__sa_r.unwrap_string_ref()), " <> arrCode <> ")")
          else
            emitResult ("{\n    let mut __sa_out = (" <> arrCode <> ").unwrap_array().as_ref().clone();\n    __sa_out.sort_by(|__sa_l, __sa_r| __sa_l.unwrap_string_ref().cmp(__sa_r.unwrap_string_ref()));\n    crate::mk_array(__sa_out)\n}")
        Just SortNumAsc ->
          let arrCode = boxToWithAlive Any bound alive arr
              cmpBody = numCmpExpr "__sa_l.unwrap_number()" "__sa_r.unwrap_number()"
          in if isST then
            emitResult (arrStPrefix <> "Data_Array_ST_sort_by_inline(|__sa_l, __sa_r| " <> cmpBody <> ", " <> arrCode <> ")")
          else
            emitResult ("{\n    let __sa_xs = " <> arrCode <> ";\n    match purust_core::IntItems::from(&__sa_xs) {\n        purust_core::IntItems::Numbers(__sa_nums) => purust_core::sort_number_array_asc(__sa_nums, __sa_xs),\n        _ => {\n            let mut __sa_out = __sa_xs.unwrap_array().as_ref().clone();\n            __sa_out.sort_by(|__sa_l, __sa_r| " <> cmpBody <> ");\n            crate::mk_array(__sa_out)\n        }\n    }\n}")
        Nothing ->
          case cmp of
            Just cmpExpr -> case extractAbsParams 2 cmpExpr of
              Just (Tuple params body) ->
                let p0 = fromMaybe "_" (Array.index params 0)
                    p1 = fromMaybe "_" (Array.index params 1)
                    fnArgTys = extractAllArgTypes (inferTypeExpr currentMod aritiesMap globalClassFields bound cmpExpr)
                    p0Ty = fromMaybe Any (Array.index fnArgTys 0)
                    p1Ty = fromMaybe Any (Array.index fnArgTys 1)
                    b0 = if p0 /= "_" then Map.insert p0 p0Ty bound else bound
                    cmpBound = if p1 /= "_" then Map.insert p1 p1Ty b0 else b0
                    outerFree = Set.delete p1 (Set.delete p0 (freeVariables body))
                    cmpAlive = Set.union alive outerFree
                    arrCode = boxToWithAlive Any bound (Set.union alive outerFree) arr
                    isBorrowedScalarSortTy t = case unwrapType t of
                      Int -> true
                      Number -> true
                      Boolean -> true
                      Char -> true
                      Unit -> true
                      _ -> false
                    onlyRecordPropSort targetVar = goS
                      where
                      goS ex = case stripCodegenWrappers ex of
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
                        _ -> Array.all goS (exprChildren ex)
                    p0Repr = codegenExprTypeWithValueEnums valueEnums currentMod true p0Ty
                    p1Repr = codegenExprTypeWithValueEnums valueEnums currentMod true p1Ty
                    bindSortParam p pTy pRepr srcVar =
                      if p == "_" then ""
                      else if pRepr == "crate::UnknownType" && onlyRecordPropSort p body then
                        "let " <> p <> " = " <> srcVar <> "; "
                      else
                        let srcExpr = if isBorrowedScalarSortTy pTy then srcVar else srcVar <> ".clone()"
                        in "let mut " <> p <> " = " <> boxUnbox renames valueEnums globalClassFields currentMod pTy Any srcExpr <> "; "
                    bindP0 = bindSortParam p0 p0Ty p0Repr "__sa_l"
                    bindP1 = bindSortParam p1 p1Ty p1Repr "__sa_r"
                    bodyCode = boxToWithAlive orderingAdt cmpBound cmpAlive body
                    cmpClosure = "|__sa_l, __sa_r| { " <> bindP0 <> bindP1 <> ordMatchExpr bodyCode <> " }"
                in if isST then
                  emitResult (arrStPrefix <> "Data_Array_ST_sort_by_inline(" <> cmpClosure <> ", " <> arrCode <> ")")
                else
                  emitResult ("{\n    let mut __sa_out = (" <> arrCode <> ").unwrap_array().as_ref().clone();\n    __sa_out.sort_by(" <> cmpClosure <> ");\n    crate::mk_array(__sa_out)\n}")
              Nothing ->
                let cmpCode = boxToWithAlive (Func [ Any, Any ] orderingAdt) bound (Set.union alive (freeVariables arr)) cmpExpr
                    arrCode = boxToWithAlive Any bound alive arr
                    cmpClosure = "|__sa_l, __sa_r| " <> ordMatchExpr "__sa_cmp(__sa_l.clone(), __sa_r.clone())"
                in if isST then
                  emitResult ("{\n    let __sa_cmp = " <> cmpCode <> ";\n    " <> arrStPrefix <> "Data_Array_ST_sort_by_inline(" <> cmpClosure <> ", " <> arrCode <> ")\n}")
                else
                  emitResult ("{\n    let __sa_cmp = " <> cmpCode <> ";\n    let mut __sa_out = (" <> arrCode <> ").unwrap_array().as_ref().clone();\n    __sa_out.sort_by(" <> cmpClosure <> ");\n    crate::mk_array(__sa_out)\n}")
            Nothing ->
              let dictExpr = fromMaybe arr ordDict
                  dictCode = boxToWithAlive ordAdt bound (Set.union alive (freeVariables arr)) dictExpr
                  arrCode = boxToWithAlive Any bound alive arr
                  cmpClosure = "|__sa_l, __sa_r| " <> ordMatchExpr "__sa_cmp(__sa_l.clone(), __sa_r.clone())"
              in if isST then
                emitResult ("{\n    let __sa_cmp = (" <> dictCode <> ").compare.clone();\n    " <> arrStPrefix <> "Data_Array_ST_sort_by_inline(" <> cmpClosure <> ", " <> arrCode <> ")\n}")
              else
                emitResult ("{\n    let __sa_cmp = (" <> dictCode <> ").compare.clone();\n    let mut __sa_out = (" <> arrCode <> ").unwrap_array().as_ref().clone();\n    __sa_out.sort_by(" <> cmpClosure <> ");\n    crate::mk_array(__sa_out)\n}")

    SortWithArray { isST, ordKind, ordDict, keyFn, arr } ->
      let
        arrStPrefix = if currentMod == "Data_Array_ST" then "crate::" else "Purs_Data_Array_ST::"
        orderingPrefix = if currentMod == "Data_Ordering" then "crate::" else "Purs_Data_Ordering::"
        ordAdt = ADT "Ord" [ "Data", "Ord", "Ord" ] []
        keyTy = case ordKind of
          Just SortIntAsc -> Int
          Just SortIntDesc -> Int
          Just SortStrAsc -> String
          Just SortNumAsc -> Number
          Nothing -> Any
        keyTyStr = codegenExprTypeWithValueEnums valueEnums currentMod true keyTy
        ordFree = if isNothing ordKind then freeVariables ordDict else Set.empty
        keyFree = freeVariables keyFn
        arrCode = boxToWithAlive Any bound (Set.union alive (Set.union keyFree ordFree)) arr
        dictBind = case ordKind of
          Just _ -> ""
          Nothing -> "    let __sw_cmp = (" <> boxToWithAlive ordAdt bound (Set.union alive keyFree) ordDict <> ").compare.clone();\n"
        Tuple fnBind keyExpr = case extractAbsParams 1 keyFn of
          Just (Tuple params body) ->
            let p0 = fromMaybe "_" (Array.index params 0)
                elTy = fromMaybe Any (Array.index (extractAllArgTypes (inferTypeExpr currentMod aritiesMap globalClassFields bound keyFn)) 0)
                loopBound = if p0 /= "_" then Map.insert p0 elTy bound else bound
                outerFree = Set.delete p0 (freeVariables body)
                loopAlive = Set.delete p0 (Set.union alive outerFree)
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
                swElRepr = codegenExprTypeWithValueEnums valueEnums currentMod true elTy
                borrowSwEl = p0 /= "_" && swElRepr == "crate::UnknownType" && onlyRecPropSw p0 body
                swReuse = if borrowSwEl then baseCtx { borrowedRefValVars = Set.insert p0 baseCtx.borrowedRefValVars } else baseCtx
                swSrcExpr = case unwrapType elTy of
                  Int -> "__sw_el"
                  Number -> "__sw_el"
                  Boolean -> "__sw_el"
                  Char -> "__sw_el"
                  Unit -> "__sw_el"
                  _ -> "__sw_el.clone()"
                bindP0 =
                  if p0 == "_" then ""
                  else if borrowSwEl then "let " <> p0 <> " = __sw_el; "
                  else "let mut " <> p0 <> " = " <> boxUnbox renames valueEnums globalClassFields currentMod elTy Any swSrcExpr <> "; "
                bodyCode =
                  let raw = emitExpr renames valueEnums currentMod allZeroArity swReuse argLoop aritiesMap globalClassFields loopBound loopAlive false body
                  in boxUnbox renames valueEnums globalClassFields currentMod keyTy (inferTypeExpr currentMod aritiesMap globalClassFields loopBound body) raw
            in Tuple "" ("{ " <> bindP0 <> bodyCode <> " }")
          Nothing ->
            let fnCode = boxToWithAlive (Func [ Any ] keyTy) bound alive keyFn
            in Tuple ("    let __sw_fn = " <> fnCode <> ";\n") "(__sw_fn)(__sw_el.clone())"
        emitResult code = boxUnbox renames valueEnums globalClassFields currentMod appTy Any code
      in if isST then
        let cmpClosure = case ordKind of
              Just SortIntAsc -> "|__a: &i64, __b: &i64| __a.cmp(__b)"
              Just SortIntDesc -> "|__a: &i64, __b: &i64| __b.cmp(__a)"
              Just SortStrAsc -> "|__a: &String, __b: &String| __a.cmp(__b)"
              Just SortNumAsc -> "|__a: &f64, __b: &f64| if __a < __b { std::cmp::Ordering::Less } else if __a > __b { std::cmp::Ordering::Greater } else { std::cmp::Ordering::Equal }"
              Nothing -> "|__a: &crate::UnknownType, __b: &crate::UnknownType| match __sw_cmp(__a.clone(), __b.clone()) { " <> orderingPrefix <> "Ordering::LT => std::cmp::Ordering::Less, " <> orderingPrefix <> "Ordering::EQ => std::cmp::Ordering::Equal, " <> orderingPrefix <> "Ordering::GT => std::cmp::Ordering::Greater }"
        in emitResult ("{\n    let __sw_st = " <> arrCode <> ";\n" <> dictBind <> fnBind <> "    " <> arrStPrefix <> "Data_Array_ST_sort_with_inline(|__sw_el| " <> keyExpr <> ", " <> cmpClosure <> ", __sw_st)\n}")
      else
        let sortStmt = case ordKind of
              Just SortIntAsc -> "    __sw_pairs.sort_unstable();\n"
              Just SortIntDesc -> "    __sw_pairs.sort_unstable_by(|__a, __b| __b.0.cmp(&__a.0).then_with(|| __a.1.cmp(&__b.1)));\n"
              Just SortStrAsc -> "    __sw_pairs.sort_unstable();\n"
              Just SortNumAsc -> "    __sw_pairs.sort_unstable_by(|__a, __b| (if __a.0 < __b.0 { std::cmp::Ordering::Less } else if __a.0 > __b.0 { std::cmp::Ordering::Greater } else { std::cmp::Ordering::Equal }).then_with(|| __a.1.cmp(&__b.1)));\n"
              Nothing -> "    __sw_pairs.sort_unstable_by(|__a, __b| match __sw_cmp(__a.0.clone(), __b.0.clone()) { " <> orderingPrefix <> "Ordering::LT => std::cmp::Ordering::Less, " <> orderingPrefix <> "Ordering::EQ => __a.1.cmp(&__b.1), " <> orderingPrefix <> "Ordering::GT => std::cmp::Ordering::Greater });\n"
        in emitResult ("{\n    let __sw_arr = (" <> arrCode <> ").unwrap_array();\n" <> dictBind <> fnBind <> "    let __sw_len = __sw_arr.len();\n    let mut __sw_pairs: Vec<(" <> keyTyStr <> ", usize)> = Vec::with_capacity(__sw_len);\n    for (__sw_i, __sw_el) in __sw_arr.iter().enumerate() {\n        __sw_pairs.push((" <> keyExpr <> ", __sw_i));\n    }\n" <> sortStmt <> "    let mut __sw_out = Vec::with_capacity(__sw_len);\n    for (_, __sw_i) in __sw_pairs {\n        __sw_out.push(__sw_arr[__sw_i].clone());\n    }\n    crate::mk_array(__sw_out)\n}")

    _ -> "unimplemented!()"
