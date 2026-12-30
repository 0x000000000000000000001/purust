-- | Emits short-circuiting `Data.Array.any` and `Data.Array.all` array intrinsics.
module Purust.CodeGen.Array.EmitAnyAll
  ( emitAnyAllArray
  ) where

import Prelude

import Data.Array as Array
import Data.Array.NonEmpty as NonEmptyArray
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe, isJust, isNothing)
import Data.Newtype (unwrap)
import Data.Set as Set
import Data.String as String
import Data.String.Pattern (Pattern(..), Replacement(..))
import Data.Tuple (Tuple(..))
import PureScript.Backend.Optimizer.CoreFn (ExprType(..), Ident(..), ModuleName(..), ProperName(..), Qualified(..))
import PureScript.Backend.Optimizer.Semantics (NeutralExpr(..))
import PureScript.Backend.Optimizer.Syntax (BackendAccessor(..), BackendSyntax(..), Level(..))
import Purust.Analysis.RecordLayouts (RecordRefFieldKind(..), lookupRecordFieldKind, lookupRecordRefFieldKind)
import Purust.CodeGen.Ir.Analysis (argLoopContext)
import Purust.CodeGen.Ir.Core (inferTypeExpr, shadowReuseVars)
import Purust.CodeGen.ReuseContextOps (arenaEnumForVar, isArenaLocalVar, isArenaRcInVar)
import Purust.CodeGen.EnumFields (EnumFieldKind(..), lookupEnumFieldKindCtx)
import Purust.CodeGen.TypeRepr (boundNames, boxUnbox, closedRecordStruct, codegenExprTypeWithValueEnums, directCallName, exprChildren, extractAllArgTypes, extractDirectAbsParams, extractFinalRetType, freeVariables, isTrivialPureArg, localIdentOf, localVarName, recordFieldIdent, sanitizeIdent, strVarIsBorrowSafe, stripCodegenWrappers, unwrapType)
import Purust.CodeGen.Types (EmitExprFn, LoopContext, ReuseContext)
import Purust.DataLayout (ValueEnums, isValueEnum)

emitAnyAllArray ::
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
  { isAll :: Boolean, pred :: NeutralExpr, arr :: NeutralExpr } ->
  String
emitAnyAllArray emitExpr renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound alive appTy { isAll, pred, arr } =
  let
    argLoop = argLoopContext mbLoop
    baseCtx = reuseContext { targetArrayPush = Nothing, targetUnboxedRet = Nothing }
    boxToWithAlive targetTy curBound curAlive expr =
      let raw = emitExpr renames valueEnums currentMod allZeroArity baseCtx argLoop aritiesMap globalClassFields curBound curAlive false expr
      in boxUnbox renames valueEnums globalClassFields currentMod targetTy (inferTypeExpr currentMod aritiesMap globalClassFields curBound expr) raw
    refineArrayElemTy arrExpr elTy0 = case unwrapType elTy0 of
      Any -> case unwrapType (inferTypeExpr currentMod aritiesMap globalClassFields bound arrExpr) of
        Array elemT -> case unwrapType elemT of
          Any -> elTy0
          _ -> elemT
        _ -> elTy0
      _ -> elTy0
    onlyRecordPropUse targetVar = go
      where
      go ex = case stripCodegenWrappers ex of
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
        _ -> Array.all go (exprChildren ex)
    isSpecialBorrowVar nm =
      Map.member nm reuseContext.unboxedVars
        || Map.member nm reuseContext.unboxedRecStateVars
        || Map.member nm reuseContext.directRecPtrVars
        || Map.member nm reuseContext.scalarizedRecExitVars
        || Map.member nm reuseContext.borrowedTupleVars
        || Map.member nm reuseContext.stackListParams
        || Map.member nm reuseContext.twoListQueues
        || Map.member nm reuseContext.worklistTupleParams
        || Map.member nm reuseContext.snocVecParams
        || Map.member nm reuseContext.snocStrParams
        || Map.member nm reuseContext.linearLoopMaps
        || Map.member nm reuseContext.flatMapVars
        || Map.member nm reuseContext.intArraySliceVars
        || Map.member nm reuseContext.numArraySliceVars
        || Map.member nm reuseContext.f32ArraySliceVars
        || Map.member nm reuseContext.boxedArraySliceVars
        || Map.member nm reuseContext.borrowedFrozenSTArrs
        || Map.member nm reuseContext.flatRecSliceVars
        || Map.member nm reuseContext.adtArraySliceVars
        || Map.member nm reuseContext.intSTArrVars
        || Map.member nm reuseContext.intRefVars
        || Map.member nm reuseContext.valRefVars
        || Set.member nm reuseContext.borrowedStrVars
        || Set.member nm reuseContext.stackStrVars
    arrBorrow =
      let fallback _ =
            let arrCode = boxToWithAlive Any bound (Set.union alive (freeVariables pred)) arr
            in { rootVar: Nothing
               , boxedSlice: false
               , wrap: \inner -> "{\n    let __aa_arr_owned = " <> arrCode <> ";\n    let __aa_arr: &crate::UnknownType = &__aa_arr_owned;\n" <> inner <> "\n}"
               }
      in case stripCodegenWrappers arr of
        NeutralExpr (Local _ _)
          | Just aNm <- localVarName arr
          , not (isSpecialBorrowVar aNm)
          , not (Set.member aNm reuseContext.borrowedAdtVars)
          , not (Set.member aNm reuseContext.borrowedRcAdtVars)
          , not (Set.member aNm reuseContext.borrowedFuncVars)
          , aTy <- inferTypeExpr currentMod aritiesMap globalClassFields bound arr
          , codegenExprTypeWithValueEnums valueEnums currentMod false aTy == "crate::UnknownType" ->
              let refE = if Set.member aNm reuseContext.borrowedRefValVars then aNm else "&(" <> aNm <> ")"
              in { rootVar: Just aNm
                 , boxedSlice: false
                 , wrap: \inner -> "{\n    let __aa_arr: &crate::UnknownType = " <> refE <> ";\n" <> inner <> "\n}"
                 }
        NeutralExpr (Accessor adtBase (GetCtorField (Qualified mbMod1 _) _ (ProperName tyNameStr) (Ident ctorName) _ fieldIdx))
          | Just bNm <- localVarName adtBase
          , not (isSpecialBorrowVar bNm)
          , not (Set.member bNm reuseContext.borrowedFuncVars)
          , modName <- case mbMod1 of
              Just (ModuleName mn) -> String.replaceAll (Pattern ".") (Replacement "_") mn
              Nothing -> currentMod
          , not (isValueEnum valueEnums modName tyNameStr)
          , not (modName == "Data_Map_Internal" && tyNameStr == "Map")
          , cName <- sanitizeIdent ctorName
          , Just cTy <- Map.lookup (modName <> "_" <> cName) aritiesMap
          , Just fTy <- Array.index (extractAllArgTypes cTy) fieldIdx
          , fieldKind <- lookupEnumFieldKindCtx reuseContext renames valueEnums aritiesMap globalClassFields modName tyNameStr ctorName fieldIdx
          , fRepr <- codegenExprTypeWithValueEnums valueEnums currentMod false fTy
          , fieldKind == EnumFieldBoxedArray || (fieldKind == EnumFieldDefault && (fRepr == "crate::UnknownType" || fRepr == "purust_core::Value"))
          , Just bTy <- Map.lookup bNm bound ->
              let baseEnumName = if modName == currentMod then "crate::" <> sanitizeIdent tyNameStr else "Purs_" <> modName <> "::" <> sanitizeIdent tyNameStr
                  enumName = arenaEnumForVar reuseContext.activeArena bNm baseEnumName
                  bRepr = codegenExprTypeWithValueEnums valueEnums currentMod false bTy
                  isBorrowed = Set.member bNm reuseContext.borrowedAdtVars || isArenaLocalVar reuseContext.activeArena bNm || isArenaRcInVar reuseContext.activeArena bNm
                  isRc = bRepr == ("std::rc::Rc<" <> baseEnumName <> ">")
                  isBorrowedRc = Set.member bNm reuseContext.borrowedRcAdtVars
                  isValBoxed = bRepr == "crate::UnknownType" || bRepr == "purust_core::Value"
                  mbBaseRef = case Map.lookup bNm reuseContext.downcastAdtVars of
                    Just d | d.innerAdt == baseEnumName -> Just d.refVar
                    _ ->
                      if isBorrowed then Just bNm
                      else if isRc || isBorrowedRc then Just ("(" <> bNm <> ").as_ref()")
                      else if isValBoxed then Just ((if Set.member bNm reuseContext.borrowedRefValVars then bNm else "&(" <> bNm <> ")") <> ".unwrap_class::<" <> baseEnumName <> ">()")
                      else Nothing
              in case mbBaseRef of
                Just baseRef ->
                  if fieldKind == EnumFieldBoxedArray then
                    let matchArgs = String.joinWith ", " (map (\idx -> if idx == fieldIdx then "ref __aa_opt" else "_") (Array.range 0 fieldIdx)) <> ", .."
                    in { rootVar: Just bNm
                       , boxedSlice: true
                       , wrap: \inner -> "{\n    match " <> baseRef <> " {\n        " <> enumName <> "::" <> cName <> "(" <> matchArgs <> ") => {\n            let __aa_vals: &[crate::UnknownType] = __aa_opt.as_deref().map_or(&[][..], |v| v.as_slice());\n" <> inner <> "\n        }\n        _ => unreachable!(),\n    }\n}"
                       }
                  else
                    let matchArgs = String.joinWith ", " (map (\idx -> if idx == fieldIdx then "ref __aa_arr" else "_") (Array.range 0 fieldIdx)) <> ", .."
                    in { rootVar: Just bNm
                       , boxedSlice: false
                       , wrap: \inner -> "{\n    match " <> baseRef <> " {\n        " <> enumName <> "::" <> cName <> "(" <> matchArgs <> ") => {\n" <> inner <> "\n        }\n        _ => unreachable!(),\n    }\n}"
                       }
                Nothing -> fallback unit
        NeutralExpr (Accessor recBase (GetProp k))
          | Just bNm <- localVarName recBase
          , Just dr <- Map.lookup bNm reuseContext.directRecPtrVars
          , not dr.isMut
          , Set.member k dr.fieldSet
          , isNothing (lookupRecordFieldKind reuseContext.typedRecordLayouts dr.structName k)
          , lookupRecordRefFieldKind reuseContext.typedRecordLayouts dr.structName k == Just FieldBoxedArray ->
              { rootVar: Just bNm
              , boxedSlice: true
              , wrap: \inner -> "{\n    let __aa_vals: &[crate::UnknownType] = " <> dr.ptrVar <> "." <> recordFieldIdent renames k <> ".as_deref().map_or(&[][..], |v| v.as_slice());\n" <> inner <> "\n}"
              }
        NeutralExpr (Accessor recBase (GetProp k))
          | Just bNm <- localVarName recBase
          , Just dr <- Map.lookup bNm reuseContext.directRecPtrVars
          , not dr.isMut
          , Set.member k dr.fieldSet
          , isNothing (lookupRecordFieldKind reuseContext.typedRecordLayouts dr.structName k)
          , isNothing (lookupRecordRefFieldKind reuseContext.typedRecordLayouts dr.structName k) ->
              { rootVar: Just bNm
              , boxedSlice: false
              , wrap: \inner -> "{\n    let __aa_arr: &crate::UnknownType = " <> dr.ptrVar <> "." <> recordFieldIdent renames k <> ".as_ref().unwrap();\n" <> inner <> "\n}"
              }
        NeutralExpr (Accessor recBase (GetProp k))
          | Just bNm <- localVarName recBase
          , not (isSpecialBorrowVar bNm)
          , not (Set.member bNm reuseContext.borrowedAdtVars)
          , not (Set.member bNm reuseContext.borrowedRcAdtVars)
          , not (Set.member bNm reuseContext.borrowedFuncVars)
          , bTy <- inferTypeExpr currentMod aritiesMap globalClassFields bound recBase
          , codegenExprTypeWithValueEnums valueEnums currentMod false bTy == "crate::UnknownType"
          , Just rec <- closedRecordStruct reuseContext.typedRecordLayouts renames reuseContext.knownRecordShapes bTy
          , Set.member k rec.fieldSet
          , isNothing (lookupRecordFieldKind reuseContext.typedRecordLayouts rec.structName k)
          , lookupRecordRefFieldKind reuseContext.typedRecordLayouts rec.structName k == Just FieldBoxedArray ->
              let refE = if Set.member bNm reuseContext.borrowedRefValVars then bNm else "&(" <> bNm <> ")"
              in { rootVar: Just bNm
                 , boxedSlice: true
                 , wrap: \inner -> "{\n    let __aa_slice_cow: std::borrow::Cow<'_, [crate::UnknownType]> = { let __rb = " <> refE <> "; if let std::option::Option::Some(__rr) = purust_core::" <> rec.structName <> "::borrow_from_value(__rb) { std::borrow::Cow::Borrowed(__rr." <> recordFieldIdent renames k <> ".as_deref().map_or(&[][..], |v| v.as_slice())) } else { std::borrow::Cow::Owned(__rb.__purust_dyn_borrow_slow(" <> show k <> ").array_iter().collect()) } };\n    let __aa_vals: &[crate::UnknownType] = __aa_slice_cow.as_ref();\n" <> inner <> "\n}"
                 }
        NeutralExpr (Accessor recBase (GetProp k))
          | Just bNm <- localVarName recBase
          , not (isSpecialBorrowVar bNm)
          , not (Set.member bNm reuseContext.borrowedAdtVars)
          , not (Set.member bNm reuseContext.borrowedRcAdtVars)
          , not (Set.member bNm reuseContext.borrowedFuncVars)
          , bTy <- inferTypeExpr currentMod aritiesMap globalClassFields bound recBase
          , codegenExprTypeWithValueEnums valueEnums currentMod false bTy == "crate::UnknownType"
          , Just rec <- closedRecordStruct reuseContext.typedRecordLayouts renames reuseContext.knownRecordShapes bTy
          , Set.member k rec.fieldSet
          , isNothing (lookupRecordFieldKind reuseContext.typedRecordLayouts rec.structName k)
          , isNothing (lookupRecordRefFieldKind reuseContext.typedRecordLayouts rec.structName k) ->
              let refE = if Set.member bNm reuseContext.borrowedRefValVars then bNm else "&(" <> bNm <> ")"
              in { rootVar: Just bNm
                 , boxedSlice: false
                 , wrap: \inner -> "{\n    let __aa_cow: std::borrow::Cow<'_, crate::UnknownType> = { let __rb = " <> refE <> "; if let std::option::Option::Some(__rr) = purust_core::" <> rec.structName <> "::borrow_from_value(__rb) { std::borrow::Cow::Borrowed(__rr." <> recordFieldIdent renames k <> ".as_ref().unwrap()) } else { __rb.__purust_dyn_borrow_slow(" <> show k <> ") } };\n    let __aa_arr: &crate::UnknownType = __aa_cow.as_ref();\n" <> inner <> "\n}"
                 }
        _ -> fallback unit
    predAlive = case arrBorrow.rootVar of
      Just rv -> Set.insert rv alive
      Nothing -> alive
    initVal = if isAll then "true" else "false"
    stopVal = if isAll then "false" else "true"
    emitLoop setupStmts elParam elTy borrowStrEl borrowRecEl predCode =
      let stopCond = if isAll then "!(" <> predCode <> ")" else predCode
          bindElInt =
            if elParam == "_" then ""
            else if borrowRecEl then "            let __aa_v = crate::mk_int(__aa_el);\n            let " <> elParam <> " = &__aa_v;\n"
            else if unwrapType elTy == Int then "            let mut " <> elParam <> ": i64 = __aa_el;\n"
            else "            let mut " <> elParam <> " = " <> boxUnbox renames valueEnums globalClassFields currentMod elTy Any "crate::mk_int(__aa_el)" <> ";\n"
          bindElNum =
            if elParam == "_" then ""
            else if borrowRecEl then "            let __aa_v = crate::mk_number(__aa_el);\n            let " <> elParam <> " = &__aa_v;\n"
            else if unwrapType elTy == Number then "            let mut " <> elParam <> ": f64 = __aa_el;\n"
            else "            let mut " <> elParam <> " = " <> boxUnbox renames valueEnums globalClassFields currentMod elTy Any "crate::mk_number(__aa_el)" <> ";\n"
          bindElRef =
            if elParam == "_" then ""
            else if borrowStrEl then "            let " <> elParam <> ": &str = __aa_el.unwrap_string_ref();\n"
            else if borrowRecEl then "            let " <> elParam <> " = __aa_el;\n"
            else "            let mut " <> elParam <> " = " <> boxUnbox renames valueEnums globalClassFields currentMod elTy Any "__aa_el.clone()" <> ";\n"
          bindElOwned =
            if elParam == "_" then ""
            else if borrowStrEl then "            let " <> elParam <> ": &str = __aa_el.unwrap_string_ref();\n"
            else if borrowRecEl then "            let " <> elParam <> " = &__aa_el;\n"
            else "            let mut " <> elParam <> " = " <> boxUnbox renames valueEnums globalClassFields currentMod elTy Any "__aa_el" <> ";\n"
          usePredClos = String.length predCode > 100
            && not (String.contains (Pattern "return ") predCode)
            && not (String.contains (Pattern "break '") predCode)
            && not (String.contains (Pattern "continue '") predCode)
          stopCall c = if isAll then "!(" <> c <> ")" else c
          innerBody =
            if arrBorrow.boxedSlice then
              setupStmts <> "    let mut __aa_res = " <> initVal <> ";\n    for __aa_el in __aa_vals.iter() {\n" <> bindElRef <> "        if " <> stopCond <> " { __aa_res = " <> stopVal <> "; break; }\n    }\n    __aa_res"
            else if usePredClos then
              if unwrapType elTy == Int then
                let pDecl = if elParam == "_" then "_" else "mut " <> elParam
                in setupStmts <>
                   "    let mut __aa_fn = |" <> pDecl <> ": i64| -> bool { " <> predCode <> " };\n" <>
                   "    let mut __aa_res = " <> initVal <> ";\n    match purust_core::IntItemsRef::from(__aa_arr) {\n" <>
                   "        purust_core::IntItemsRef::Bytes(__aa_ints) => { for &__aa_el8 in __aa_ints.iter() { if " <> stopCall "__aa_fn(__aa_el8 as i64)" <> " { __aa_res = " <> stopVal <> "; break; } } }\n" <>
                   "        purust_core::IntItemsRef::Ints32(__aa_ints) => { for &__aa_el32 in __aa_ints.iter() { if " <> stopCall "__aa_fn(__aa_el32 as i64)" <> " { __aa_res = " <> stopVal <> "; break; } } }\n" <>
                   "        purust_core::IntItemsRef::Ints(__aa_ints) => { for &__aa_el in __aa_ints.iter() { if " <> stopCall "__aa_fn(__aa_el)" <> " { __aa_res = " <> stopVal <> "; break; } } }\n" <>
                   "        _ => { for __aa_el in __aa_arr.array_iter() { if " <> stopCall "__aa_fn(__aa_el.into_int())" <> " { __aa_res = " <> stopVal <> "; break; } } }\n    }\n    __aa_res"
              else if unwrapType elTy == Number then
                let pDecl = if elParam == "_" then "_" else "mut " <> elParam
                in setupStmts <>
                   "    let mut __aa_fn = |" <> pDecl <> ": f64| -> bool { " <> predCode <> " };\n" <>
                   "    let mut __aa_res = " <> initVal <> ";\n    match purust_core::IntItemsRef::from(__aa_arr) {\n" <>
                   "        purust_core::IntItemsRef::Numbers(__aa_nums) => { for &__aa_el in __aa_nums.iter() { if " <> stopCall "__aa_fn(__aa_el)" <> " { __aa_res = " <> stopVal <> "; break; } } }\n" <>
                   "        _ => { for __aa_el in __aa_arr.array_iter() { if " <> stopCall "__aa_fn(__aa_el.into_number())" <> " { __aa_res = " <> stopVal <> "; break; } } }\n    }\n    __aa_res"
              else
                let helperFn = if isAll then "purust_core::__purust_all_boxed" else "purust_core::__purust_any_boxed"
                    fnDef =
                      if borrowStrEl then "    let mut __aa_fn = |__aa_el: &crate::UnknownType| -> bool { let " <> elParam <> ": &str = __aa_el.unwrap_string_ref(); " <> predCode <> " };\n"
                      else if borrowRecEl then "    let mut __aa_fn = |__aa_arg: &crate::UnknownType| -> bool { let " <> elParam <> " = __aa_arg; " <> predCode <> " };\n"
                      else "    let mut __aa_fn = |__aa_el: &crate::UnknownType| -> bool {\n" <> bindElRef <> "        " <> predCode <> "\n    };\n"
                in setupStmts <> fnDef <>
                   "    " <> helperFn <> "(__aa_arr, &mut __aa_fn)"
            else
              setupStmts <> "    let mut __aa_res = " <> initVal <> ";\n    match purust_core::IntItemsRef::from(__aa_arr) {\n" <>
              (if unwrapType elTy == Int || unwrapType elTy == Any then
                "        purust_core::IntItemsRef::Bytes(__aa_ints) => {\n            for &__aa_el8 in __aa_ints.iter() {\n                let __aa_el: i64 = __aa_el8 as i64;\n" <> bindElInt <> "                if " <> stopCond <> " { __aa_res = " <> stopVal <> "; break; }\n            }\n        }\n" <>
                "        purust_core::IntItemsRef::Ints32(__aa_ints) => {\n            for &__aa_el32 in __aa_ints.iter() {\n                let __aa_el: i64 = __aa_el32 as i64;\n" <> bindElInt <> "                if " <> stopCond <> " { __aa_res = " <> stopVal <> "; break; }\n            }\n        }\n" <>
                "        purust_core::IntItemsRef::Ints(__aa_ints) => {\n            for &__aa_el in __aa_ints.iter() {\n" <> bindElInt <> "                if " <> stopCond <> " { __aa_res = " <> stopVal <> "; break; }\n            }\n        }\n"
              else "") <>
              (if unwrapType elTy == Number || unwrapType elTy == Any then
                "        purust_core::IntItemsRef::Numbers(__aa_nums) => {\n            for &__aa_el in __aa_nums.iter() {\n" <> bindElNum <> "                if " <> stopCond <> " { __aa_res = " <> stopVal <> "; break; }\n            }\n        }\n"
              else "") <>
              "        purust_core::IntItemsRef::Boxed(__aa_vals) => {\n            for __aa_el in __aa_vals.iter() {\n" <> bindElRef <> "                if " <> stopCond <> " { __aa_res = " <> stopVal <> "; break; }\n            }\n        }\n" <>
              "        _ => {\n            for __aa_el in __aa_arr.array_iter() {\n" <> bindElOwned <> "                if " <> stopCond <> " { __aa_res = " <> stopVal <> "; break; }\n            }\n        }\n    }\n    __aa_res"
          code = arrBorrow.wrap innerBody
      in boxUnbox renames valueEnums globalClassFields currentMod appTy Boolean code
    emitInlined setupStmts curBound curReuse elParam elTy body =
      let elTyRepr = codegenExprTypeWithValueEnums valueEnums currentMod false elTy
          borrowStrEl = elParam /= "_" && unwrapType elTy == String && not (Set.member elParam (boundNames body))
            && strVarIsBorrowSafe currentMod aritiesMap curReuse.strBorrowFns Nothing elParam body
          borrowRecEl = not borrowStrEl && elParam /= "_" && elTyRepr == "crate::UnknownType" && onlyRecordPropUse elParam body
          loopBound = if elParam /= "_" then Map.insert elParam elTy curBound else curBound
          outerFree = Set.delete elParam (freeVariables body)
          loopAlive = Set.delete elParam (Set.union predAlive outerFree)
          predReuse0 = shadowReuseVars [ elParam ] curReuse
          predReuse =
            if borrowStrEl then predReuse0 { borrowedStrVars = Set.insert elParam predReuse0.borrowedStrVars }
            else if borrowRecEl then predReuse0 { borrowedRefValVars = Set.insert elParam predReuse0.borrowedRefValVars }
            else predReuse0
          predRaw = emitExpr renames valueEnums currentMod allZeroArity predReuse argLoop aritiesMap globalClassFields loopBound loopAlive false body
          predCode = boxUnbox renames valueEnums globalClassFields currentMod Boolean (inferTypeExpr currentMod aritiesMap globalClassFields loopBound body) predRaw
      in emitLoop setupStmts elParam elTy borrowStrEl borrowRecEl predCode
    peelLetsToAbs outerElTy curBound curReuse stmts e =
      let curElTy = case unwrapType outerElTy of
            Any -> fromMaybe Any (Array.head (extractAllArgTypes (inferTypeExpr currentMod aritiesMap globalClassFields curBound e)))
            _ -> outerElTy
      in case extractDirectAbsParams 1 e of
        Just (Tuple params body) ->
          let argTys = extractAllArgTypes (inferTypeExpr currentMod aritiesMap globalClassFields curBound e)
              elParam = fromMaybe "_" (Array.index params 0)
              inferredArgTy = fromMaybe Any (Array.index argTys 0)
              elTy = refineArrayElemTy arr (if unwrapType inferredArgTy == Any then curElTy else inferredArgTy)
          in Just { setupStmts: stmts, curBound, curReuse, elParam, elTy, body }
        Nothing -> case stripCodegenWrappers e of
          NeutralExpr (Let mbId lvl val inner) ->
            let nm = localIdentOf mbId lvl
                valTy = inferTypeExpr currentMod aritiesMap globalClassFields curBound val
                valAlive = Set.union predAlive (freeVariables inner)
                valCode = emitExpr renames valueEnums currentMod allZeroArity curReuse argLoop aritiesMap globalClassFields curBound valAlive false val
                stmt = if nm == "_" then "    let _ = " <> valCode <> ";\n" else "    let mut " <> nm <> " = " <> valCode <> ";\n"
                nextBound = if nm == "_" then curBound else Map.insert nm valTy curBound
                nextReuse = if nm == "_" then curReuse else shadowReuseVars [ nm ] curReuse
            in peelLetsToAbs curElTy nextBound nextReuse (stmts <> stmt) inner
          _ -> Nothing
    tryDirectCallEta = case stripCodegenWrappers pred of
      _ | Just fullName <- directCallName currentMod pred
        , not (Set.member fullName allZeroArity)
        , Just fnTy <- Map.lookup fullName aritiesMap
        , [ elArgTy ] <- extractAllArgTypes fnTy ->
            let elIdent = Just (Ident "__purust_aa_el")
                elLvl = Level (-1)
                body = NeutralExpr (App pred (NonEmptyArray.singleton (NeutralExpr (Local elIdent elLvl))))
            in Just { elParam: "__purust_aa_el", elTy: refineArrayElemTy arr elArgTy, body }
      NeutralExpr (App g partialArgs)
        | pArr <- NonEmptyArray.toArray partialArgs
        , Just fullName <- directCallName currentMod g
        , not (Set.member fullName allZeroArity)
        , Just fnTy <- Map.lookup fullName aritiesMap
        , argTys <- extractAllArgTypes fnTy
        , Array.length argTys == Array.length pArr + 1
        , Array.all (\a -> isJust (localVarName a) || isTrivialPureArg a) pArr
        , not (Set.member "__purust_aa_el" (freeVariables pred)) ->
            let elIdent = Just (Ident "__purust_aa_el")
                elLvl = Level (-1)
                elArgTy = fromMaybe Any (Array.last argTys)
                body = NeutralExpr (App g (NonEmptyArray.snoc partialArgs (NeutralExpr (Local elIdent elLvl))))
            in Just { elParam: "__purust_aa_el", elTy: refineArrayElemTy arr elArgTy, body }
      _ -> Nothing
  in case peelLetsToAbs Any bound baseCtx "" pred of
    Just r -> emitInlined r.setupStmts r.curBound r.curReuse r.elParam r.elTy r.body
    Nothing -> case tryDirectCallEta of
      Just r -> emitInlined "" bound baseCtx r.elParam r.elTy r.body
      Nothing ->
        let predTy = inferTypeExpr currentMod aritiesMap globalClassFields bound pred
            pArgTy = refineArrayElemTy arr (fromMaybe Any (Array.head (extractAllArgTypes predTy)))
            pRetTy = extractFinalRetType predTy
            retIsBool = unwrapType pRetTy == Boolean
            targetPredTy = Func [ pArgTy ] (if retIsBool then Boolean else Any)
            predFnCode = boxToWithAlive targetPredTy bound predAlive pred
            setupStmts = "    let __aa_pred = " <> predFnCode <> ";\n"
            invokeRaw = "(__aa_pred).invoke(__aa_v_el)"
            predCode = if retIsBool then invokeRaw else boxUnbox renames valueEnums globalClassFields currentMod Boolean Any invokeRaw
        in emitLoop setupStmts "__aa_v_el" pArgTy false false predCode
