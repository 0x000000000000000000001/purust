-- | Emits short-circuiting `Data.Array.any` and `Data.Array.all` array intrinsics.
module Purust.CodeGen.Array.EmitAnyAll
  ( emitAnyAllArray
  ) where

import Prelude

import Data.Array as Array
import Data.Array.NonEmpty as NonEmptyArray
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe, isJust)
import Data.Newtype (unwrap)
import Data.Set as Set
import Data.String as String
import Data.String.Pattern (Pattern(..))
import Data.Tuple (Tuple(..))
import PureScript.Backend.Optimizer.CoreFn (ExprType(..), Ident(..))
import PureScript.Backend.Optimizer.Semantics (NeutralExpr(..))
import PureScript.Backend.Optimizer.Syntax (BackendAccessor(..), BackendSyntax(..), Level(..))
import Purust.CodeGen.Ir.Analysis (argLoopContext)
import Purust.CodeGen.Ir.Core (inferTypeExpr, shadowReuseVars)
import Purust.CodeGen.TypeRepr (boundNames, boxUnbox, codegenExprTypeWithValueEnums, directCallName, exprChildren, extractAllArgTypes, extractDirectAbsParams, extractFinalRetType, freeVariables, isTrivialPureArg, localIdentOf, localVarName, sanitizeIdent, strVarIsBorrowSafe, stripCodegenWrappers, unwrapType)
import Purust.CodeGen.Types (EmitExprFn, LoopContext, ReuseContext)
import Purust.DataLayout (ValueEnums)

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
    arrCode = boxToWithAlive Any bound (Set.union alive (freeVariables pred)) arr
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
          code =
            if usePredClos then
              if unwrapType elTy == Int then
                let pDecl = if elParam == "_" then "_" else "mut " <> elParam
                in "{\n    let __aa_arr = " <> arrCode <> ";\n" <> setupStmts <>
                   "    let mut __aa_fn = |" <> pDecl <> ": i64| -> bool { " <> predCode <> " };\n" <>
                   "    let mut __aa_res = " <> initVal <> ";\n    match purust_core::IntItemsRef::from(&__aa_arr) {\n" <>
                   "        purust_core::IntItemsRef::Ints32(__aa_ints) => { for &__aa_el32 in __aa_ints.iter() { if " <> stopCall "__aa_fn(__aa_el32 as i64)" <> " { __aa_res = " <> stopVal <> "; break; } } }\n" <>
                   "        purust_core::IntItemsRef::Ints(__aa_ints) => { for &__aa_el in __aa_ints.iter() { if " <> stopCall "__aa_fn(__aa_el)" <> " { __aa_res = " <> stopVal <> "; break; } } }\n" <>
                   "        _ => { for __aa_el in __aa_arr.array_iter() { if " <> stopCall "__aa_fn(__aa_el.into_int())" <> " { __aa_res = " <> stopVal <> "; break; } } }\n    }\n    __aa_res\n}"
              else if unwrapType elTy == Number then
                let pDecl = if elParam == "_" then "_" else "mut " <> elParam
                in "{\n    let __aa_arr = " <> arrCode <> ";\n" <> setupStmts <>
                   "    let mut __aa_fn = |" <> pDecl <> ": f64| -> bool { " <> predCode <> " };\n" <>
                   "    let mut __aa_res = " <> initVal <> ";\n    match purust_core::IntItemsRef::from(&__aa_arr) {\n" <>
                   "        purust_core::IntItemsRef::Numbers(__aa_nums) => { for &__aa_el in __aa_nums.iter() { if " <> stopCall "__aa_fn(__aa_el)" <> " { __aa_res = " <> stopVal <> "; break; } } }\n" <>
                   "        _ => { for __aa_el in __aa_arr.array_iter() { if " <> stopCall "__aa_fn(__aa_el.into_number())" <> " { __aa_res = " <> stopVal <> "; break; } } }\n    }\n    __aa_res\n}"
              else
                let helperFn = if isAll then "purust_core::__purust_all_boxed" else "purust_core::__purust_any_boxed"
                    fnDef =
                      if borrowStrEl then "    let mut __aa_fn = |__aa_el: &crate::UnknownType| -> bool { let " <> elParam <> ": &str = __aa_el.unwrap_string_ref(); " <> predCode <> " };\n"
                      else if borrowRecEl then "    let mut __aa_fn = |__aa_arg: &crate::UnknownType| -> bool { let " <> elParam <> " = __aa_arg; " <> predCode <> " };\n"
                      else "    let mut __aa_fn = |__aa_el: &crate::UnknownType| -> bool {\n" <> bindElRef <> "        " <> predCode <> "\n    };\n"
                in "{\n    let __aa_arr = " <> arrCode <> ";\n" <> setupStmts <> fnDef <>
                   "    " <> helperFn <> "(&__aa_arr, &mut __aa_fn)\n}"
            else
              "{\n    let __aa_arr = " <> arrCode <> ";\n" <> setupStmts <> "    let mut __aa_res = " <> initVal <> ";\n    match purust_core::IntItemsRef::from(&__aa_arr) {\n" <>
              (if unwrapType elTy == Int || unwrapType elTy == Any then
                "        purust_core::IntItemsRef::Ints32(__aa_ints) => {\n            for &__aa_el32 in __aa_ints.iter() {\n                let __aa_el: i64 = __aa_el32 as i64;\n" <> bindElInt <> "                if " <> stopCond <> " { __aa_res = " <> stopVal <> "; break; }\n            }\n        }\n" <>
                "        purust_core::IntItemsRef::Ints(__aa_ints) => {\n            for &__aa_el in __aa_ints.iter() {\n" <> bindElInt <> "                if " <> stopCond <> " { __aa_res = " <> stopVal <> "; break; }\n            }\n        }\n"
              else "") <>
              (if unwrapType elTy == Number || unwrapType elTy == Any then
                "        purust_core::IntItemsRef::Numbers(__aa_nums) => {\n            for &__aa_el in __aa_nums.iter() {\n" <> bindElNum <> "                if " <> stopCond <> " { __aa_res = " <> stopVal <> "; break; }\n            }\n        }\n"
              else "") <>
              "        purust_core::IntItemsRef::Boxed(__aa_vals) => {\n            for __aa_el in __aa_vals.iter() {\n" <> bindElRef <> "                if " <> stopCond <> " { __aa_res = " <> stopVal <> "; break; }\n            }\n        }\n" <>
              "        _ => {\n            for __aa_el in __aa_arr.array_iter() {\n" <> bindElOwned <> "                if " <> stopCond <> " { __aa_res = " <> stopVal <> "; break; }\n            }\n        }\n    }\n    __aa_res\n}"
      in boxUnbox renames valueEnums globalClassFields currentMod appTy Boolean code
    emitInlined setupStmts curBound curReuse elParam elTy body =
      let elTyRepr = codegenExprTypeWithValueEnums valueEnums currentMod false elTy
          borrowStrEl = elParam /= "_" && unwrapType elTy == String && not (Set.member elParam (boundNames body))
            && strVarIsBorrowSafe currentMod aritiesMap curReuse.strBorrowFns Nothing elParam body
          borrowRecEl = not borrowStrEl && elParam /= "_" && elTyRepr == "crate::UnknownType" && onlyRecordPropUse elParam body
          loopBound = if elParam /= "_" then Map.insert elParam elTy curBound else curBound
          outerFree = Set.delete elParam (freeVariables body)
          loopAlive = Set.delete elParam (Set.union alive outerFree)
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
                valAlive = Set.union alive (freeVariables inner)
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
            predFnCode = boxToWithAlive targetPredTy bound alive pred
            setupStmts = "    let __aa_pred = " <> predFnCode <> ";\n"
            invokeRaw = "(__aa_pred).invoke(__aa_v_el)"
            predCode = if retIsBool then invokeRaw else boxUnbox renames valueEnums globalClassFields currentMod Boolean Any invokeRaw
        in emitLoop setupStmts "__aa_v_el" pArgTy false false predCode
