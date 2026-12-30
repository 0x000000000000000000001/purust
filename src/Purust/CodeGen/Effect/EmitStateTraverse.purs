-- | Emits direct unboxed StateT/Identity traverse loops without intermediate State closure chains.
module Purust.CodeGen.Effect.EmitStateTraverse
  ( emitDirectStateIdTraverse
  ) where

import Prelude
import PureScript.Backend.Optimizer.Syntax (BackendAccessor(..), BackendSyntax(..), Level(..), Pair(..))
import PureScript.Backend.Optimizer.Semantics (NeutralExpr(..))
import Purust.DataLayout (ValueEnums, isValueEnum)
import PureScript.Backend.Optimizer.CoreFn (ExprType(..), Ident(..), ModuleName(..), ProperName(..), Qualified(..))
import Data.String as String
import Data.Array as Array
import Data.Array.NonEmpty as NonEmptyArray
import Data.Newtype (unwrap)
import Data.Tuple (Tuple(..))
import Data.Set as Set
import Data.Map as Map
import Data.String.Pattern (Pattern(..), Replacement(..))
import Data.Maybe (Maybe(..), fromMaybe, isJust, isNothing)
import Purust.CodeGen.EnumFields (EnumFieldKind(..), lookupEnumFieldKindCtx)
import Purust.CodeGen.Types (EmitExprFn, ReuseContext, UnboxedRetKind(..))
import Purust.CodeGen.TypeRepr (boxUnbox, codegenExprTypeWithValueEnums, directCallName, extractAllArgTypes, extractDirectAbsParams, extractFinalRetType, freeVariables, localVarName, normalizeUnboxedFieldTy, sanitizeIdent, sharedAdtUnboxInner, stripCodegenWrappers, unwrapType)
import Purust.CodeGen.Ir.Core (inferTypeExpr, isStateIdAppExpr, shadowReuseVars)
import Purust.CodeGen.Ir.Analysis (onlyCtorFieldOrTagReads)
import Purust.CodeGen.Expr.CtorHelperExpand (expandLocalCtorHelpers)

emitDirectStateIdTraverse
  :: EmitExprFn -> Maybe (Tuple ExprType ExprType)
  -> Map.Map String String
  -> ValueEnums
  -> String
  -> Set.Set String
  -> ReuseContext
  -> Map.Map String ExprType
  -> Map.Map String (Array (Tuple String ExprType))
  -> Map.Map String ExprType
  -> Set.Set String
  -> ExprType
  -> NeutralExpr
  -> Array NeutralExpr
  -> Maybe String
emitDirectStateIdTraverse emitExpr mbUnboxedTuple renames valueEnums currentMod allZeroArity reuseContext aritiesMap globalClassFields bound alive appTy fn args =
  let
    matched = case stripCodegenWrappers fn, args of
      NeutralExpr (Accessor dictBase (GetProp "traverse")), [ appDict, fArg, xArg, stArg ]
        | Just dictName <- directCallName currentMod dictBase
        , Just trav <- Map.lookup dictName reuseContext.localTraversables
        , isStateIdAppExpr currentMod reuseContext appDict ->
            Just { trav, fArg, xArg, stArg }
      NeutralExpr (App innerFn innerArgs), [ stArg ]
        | NeutralExpr (Accessor dictBase (GetProp "traverse")) <- stripCodegenWrappers innerFn
        , Just dictName <- directCallName currentMod dictBase
        , Just trav <- Map.lookup dictName reuseContext.localTraversables
        , [ appDict, fArg, xArg ] <- NonEmptyArray.toArray innerArgs
        , isStateIdAppExpr currentMod reuseContext appDict ->
            Just { trav, fArg, xArg, stArg }
      _, _ -> Nothing
    matchedArray = case matched of
      Just _ -> Nothing
      Nothing -> case stripCodegenWrappers fn, args of
        NeutralExpr (Accessor dictBase (GetProp "traverse")), [ appDict, fArg, arrArg, stArg ]
          | directCallName currentMod dictBase == Just "Data_Traversable_traversableArray"
          , isStateIdAppExpr currentMod reuseContext appDict ->
              Just { fArg, arrArg, stArg }
        NeutralExpr (App innerFn innerArgs), [ stArg ]
          | NeutralExpr (Accessor dictBase (GetProp "traverse")) <- stripCodegenWrappers innerFn
          , directCallName currentMod dictBase == Just "Data_Traversable_traversableArray"
          , [ appDict, fArg, arrArg ] <- NonEmptyArray.toArray innerArgs
          , isStateIdAppExpr currentMod reuseContext appDict ->
              Just { fArg, arrArg, stArg }
        _, _ -> Nothing
  in case matched, matchedArray of
    Nothing, Nothing -> Nothing
    Nothing, Just { fArg, arrArg, stArg } ->
      if not (Map.member "Data_Tuple_Tuple" aritiesMap) then Nothing
      else
        let
          tuplePrefix = if currentMod == "Data_Tuple" then "crate::" else "Purs_Data_Tuple::"
          tupleTy = ADT "Tuple" [ "Data", "Tuple", "Tuple" ] []
          stRawTy = inferTypeExpr currentMod aritiesMap globalClassFields bound stArg
          stEffTy = case unwrapType stRawTy, directStateFn of
            Any, Just df | unwrapType df.stArgTy /= Any -> df.stArgTy
            _, _ -> stRawTy
          stTy = normalizeUnboxedFieldTy valueEnums currentMod globalClassFields stEffTy
          stTyStr = codegenExprTypeWithValueEnums valueEnums currentMod true stTy
          stVar = "__ta_st"
          arrVar = "__ta_arr"
          outVar = "__ta_out"
          elVar = "__ta_el"
          fBindVar = "__ta_fn"
          directStateFn = case directCallName currentMod fArg of
            Just fnName -> case Map.lookup fnName aritiesMap of
              Just fnTy ->
                let retRepr = codegenExprTypeWithValueEnums valueEnums currentMod true (extractFinalRetType fnTy)
                    isCross = case stripCodegenWrappers fArg of
                      NeutralExpr (Var (Qualified (Just (ModuleName mn)) _)) -> String.replaceAll (Pattern ".") (Replacement "_") mn /= currentMod
                      _ -> false
                in case extractAllArgTypes fnTy of
                  [ elArgTy, stArgTy ] | retRepr == "std::rc::Rc<" <> tuplePrefix <> "Tuple>" ->
                    Just { name: fnName, elArgTy, stArgTy, isCross }
                  _ -> Nothing
              Nothing -> Nothing
            Nothing -> Nothing
          arrAlive = Set.union alive (Set.union (freeVariables fArg) (freeVariables stArg))
          mbBorrowArr = case stripCodegenWrappers arrArg of
            NeutralExpr (Accessor base (GetCtorField (Qualified mbM _) _ (ProperName tyStr) cIdent _ fIdx))
              | Just bNm <- localVarName base
              , not (Map.member bNm reuseContext.unboxedVars)
              , not (Set.member bNm (freeVariables fArg))
              , not (Set.member bNm (freeVariables stArg))
              , bMod <- case mbM of
                  Just (ModuleName mn) -> String.replaceAll (Pattern ".") (Replacement "_") mn
                  Nothing -> currentMod
              , not (bMod == "Data_Map_Internal" && sanitizeIdent tyStr == "Map")
              , not (isValueEnum valueEnums bMod tyStr)
              , Just innerAdt <- sharedAdtUnboxInner valueEnums currentMod globalClassFields (inferTypeExpr currentMod aritiesMap globalClassFields bound base) ->
                  let cFqn = bMod <> "_" <> sanitizeIdent (unwrap cIdent)
                      declaredFTy = case Map.lookup cFqn aritiesMap of
                        Just cTy -> fromMaybe Any (Array.index (extractAllArgTypes cTy) fIdx)
                        Nothing -> Any
                      fRepr = codegenExprTypeWithValueEnums valueEnums currentMod false declaredFTy
                      bRef = if Set.member bNm reuseContext.borrowedAdtVars then bNm else "(" <> bNm <> ").as_ref()"
                      bCtor = sanitizeIdent (unwrap cIdent)
                      matchPats = String.joinWith ", " (map (\i -> if i == fIdx then "ref __bf" else "_") (Array.range 0 fIdx)) <> ", .."
                  in if lookupEnumFieldKindCtx reuseContext renames valueEnums aritiesMap globalClassFields bMod tyStr (unwrap cIdent) fIdx == EnumFieldDefault && (fRepr == "crate::UnknownType" || fRepr == "purust_core::Value") then
                       Just ("{ match " <> bRef <> " { " <> innerAdt <> "::" <> bCtor <> "(" <> matchPats <> ") => __bf, _ => unreachable!() } }")
                     else Nothing
            _ -> Nothing
          arrCode = case mbBorrowArr of
            Just bCode -> bCode
            Nothing ->
              let arrRaw = emitExpr renames valueEnums currentMod allZeroArity reuseContext Nothing aritiesMap globalClassFields bound arrAlive false arrArg
                  arrTy = inferTypeExpr currentMod aritiesMap globalClassFields bound arrArg
              in boxUnbox renames valueEnums globalClassFields currentMod Any arrTy arrRaw
          stRaw = emitExpr renames valueEnums currentMod allZeroArity reuseContext Nothing aritiesMap globalClassFields bound (Set.union alive (freeVariables fArg)) false stArg
          stInitCode = boxUnbox renames valueEnums globalClassFields currentMod stTy stRawTy stRaw
          canUnboxedStateFn df = not (Map.member df.name reuseContext.strBorrowFns) && not (Map.member df.name reuseContext.valBorrowFns) && not (Map.member df.name reuseContext.ffiPborrowFns) && not (Map.member df.name reuseContext.unboxedAsciiFns)
          mbDirectOutKind = directStateFn >>= \df -> if not (canUnboxedStateFn df) then Nothing else case Map.lookup df.name reuseContext.unboxedRetFns of
            Just (UnboxedTuple d0 _) ->
              case unwrapType d0 of
                Int -> Just Int
                Number -> Just Number
                _ -> Nothing
            _ -> Nothing
          outVecDecl = case mbDirectOutKind of
            Just Int -> "let mut " <> outVar <> ": std::vec::Vec<i32> = std::vec::Vec::with_capacity(" <> arrVar <> ".array_len());\n"
            Just Number -> "let mut " <> outVar <> ": std::vec::Vec<f64> = std::vec::Vec::with_capacity(" <> arrVar <> ".array_len());\n"
            _ -> "let mut " <> outVar <> ": std::vec::Vec<crate::UnknownType> = std::vec::Vec::with_capacity(" <> arrVar <> ".array_len());\n"
          resArrExpr = case mbDirectOutKind of
            Just Int -> "crate::mk_int32_array(" <> outVar <> ")"
            Just Number -> "crate::mk_number_array(" <> outVar <> ")"
            _ -> "crate::mk_array(" <> outVar <> ")"
          finalRet = case mbUnboxedTuple of
            Just (Tuple t0 t1) ->
              let r0 = boxUnbox renames valueEnums globalClassFields currentMod t0 Any resArrExpr
                  r1 = boxUnbox renames valueEnums globalClassFields currentMod t1 stTy stVar
              in "(" <> r0 <> ", " <> r1 <> ")"
            Nothing ->
              let stBoxedFinal = boxUnbox renames valueEnums globalClassFields currentMod Any stTy stVar
              in "std::rc::Rc::new(" <> tuplePrefix <> "Tuple::Tuple(" <> resArrExpr <> ", " <> stBoxedFinal <> "))"
          wrapResult body =
            let fullCode = "{\n    let " <> arrVar <> " = " <> arrCode <> ";\n    let mut " <> stVar <> ": " <> stTyStr <> " = " <> stInitCode <> ";\n    " <> outVecDecl <> body <> "    " <> finalRet <> "\n}"
            in Just (if isJust mbUnboxedTuple then fullCode else boxUnbox renames valueEnums globalClassFields currentMod appTy tupleTy fullCode)
        in case directStateFn of
          Just df ->
            let elRepr = codegenExprTypeWithValueEnums valueEnums currentMod false df.elArgTy
                elBorrowOk = Array.elem elRepr [ "i64", "f64", "bool", "char", "()" ]
                mbDfAdtBorrow =
                  if Map.member df.name reuseContext.strBorrowFns then Nothing
                  else case Map.lookup df.name reuseContext.adtBorrowFns of
                    Just ab | not ab.rcBorrow && ab.paramIdx == 0 -> Just ab
                    _ -> Nothing
                elArgCode = case mbDfAdtBorrow of
                  Just _ -> "__ta_b"
                  Nothing -> boxUnbox renames valueEnums globalClassFields currentMod df.elArgTy Any elVar
                stArgCode = boxUnbox renames valueEnums globalClassFields currentMod df.stArgTy stTy stVar
                stepStmt = if not (canUnboxedStateFn df) then
                    let callExpr = case mbDfAdtBorrow of
                          Just _ -> df.name <> "__aborrow(" <> elArgCode <> ", " <> stArgCode <> ")"
                          Nothing -> df.name <> "(" <> elArgCode <> ", " <> stArgCode <> ")"
                        stUnbox = boxUnbox renames valueEnums globalClassFields currentMod stTy Any "__st_s"
                        stUnboxClone = boxUnbox renames valueEnums globalClassFields currentMod stTy Any "__st_s.clone()"
                    in "{ let __st_t = " <> callExpr <> "; match std::rc::Rc::try_unwrap(__st_t) { std::result::Result::Ok(" <> tuplePrefix <> "Tuple::Tuple(__st_v, __st_s)) => { " <> stVar <> " = " <> stUnbox <> "; " <> outVar <> ".push(__st_v); } std::result::Result::Err(__st_rc) => { let " <> tuplePrefix <> "Tuple::Tuple(ref __st_v, ref __st_s) = *__st_rc; " <> stVar <> " = " <> stUnboxClone <> "; " <> outVar <> ".push(__st_v.clone()); } } }"
                  else case Map.lookup df.name reuseContext.unboxedRetFns of
                  Just (UnboxedTuple d0 d1) ->
                    let vPush = case mbDirectOutKind of
                          Just Int -> "(__st_v as i32)"
                          Just Number -> "__st_v"
                          _ -> boxUnbox renames valueEnums globalClassFields currentMod Any d0 "__st_v"
                        sConv = boxUnbox renames valueEnums globalClassFields currentMod stTy d1 "__st_s"
                    in "{ let (__st_v, __st_s) = " <> df.name <> (if df.isCross then "__xunboxed(" else "__unboxed(") <> elArgCode <> ", " <> stArgCode <> "); " <> stVar <> " = " <> sConv <> "; " <> outVar <> ".push(" <> vPush <> "); }"
                  _ ->
                    let callExpr = case mbDfAdtBorrow of
                          Just _ -> df.name <> "__aborrow(" <> elArgCode <> ", " <> stArgCode <> ")"
                          Nothing -> df.name <> "(" <> elArgCode <> ", " <> stArgCode <> ")"
                        stUnbox = boxUnbox renames valueEnums globalClassFields currentMod stTy Any "__st_s"
                        stUnboxClone = boxUnbox renames valueEnums globalClassFields currentMod stTy Any "__st_s.clone()"
                    in "{ let __st_tup = " <> callExpr <> "; let (__st_v, __st_next) = match std::rc::Rc::try_unwrap(__st_tup) { std::result::Result::Ok(" <> tuplePrefix <> "Tuple::Tuple(__st_a, __st_s)) => (__st_a, " <> stUnbox <> "), std::result::Result::Err(__st_r) => match __st_r.as_ref() { " <> tuplePrefix <> "Tuple::Tuple(__st_a, __st_s) => (__st_a.clone(), " <> stUnboxClone <> ") } }; " <> stVar <> " = __st_next; " <> outVar <> ".push(__st_v); }"
                sliceLoop = case mbDfAdtBorrow of
                  Just ab ->
                    "        for " <> elVar <> " in __ta_sl.iter() { let __ta_b = (" <> elVar <> ").unwrap_class::<" <> ab.innerAdt <> ">(); " <> stepStmt <> " }\n"
                  Nothing -> if elBorrowOk then
                    "        for " <> elVar <> " in __ta_sl.iter() { " <> stepStmt <> " }\n"
                  else
                    "        for __ta_ref in __ta_sl.iter() { let " <> elVar <> " = __ta_ref.clone(); " <> stepStmt <> " }\n"
                fallbackLoop = case mbDfAdtBorrow of
                  Just ab ->
                    "        for " <> elVar <> " in " <> arrVar <> ".array_iter() { let __ta_b = (&" <> elVar <> ").unwrap_class::<" <> ab.innerAdt <> ">(); " <> stepStmt <> " }\n"
                  Nothing ->
                    "        for " <> elVar <> " in " <> arrVar <> ".array_iter() { " <> stepStmt <> " }\n"
                body =
                  "    if let std::option::Option::Some(__ta_sl) = " <> arrVar <> ".boxed_array_slice_now() {\n" <>
                  sliceLoop <>
                  "    } else {\n" <>
                  fallbackLoop <>
                  "    }\n"
            in wrapResult body
          Nothing -> case extractDirectAbsParams 1 fArg of
            Just (Tuple [ gp ] gBody) ->
              let gArgTy = fromMaybe Any (Array.index (extractAllArgTypes (inferTypeExpr currentMod aritiesMap globalClassFields bound fArg)) 0)
                  gArgRepr = codegenExprTypeWithValueEnums valueEnums currentMod false gArgTy
                  gBorrowOk = Array.elem gArgRepr [ "i64", "f64", "bool", "char", "()" ]
                  mbBorrowAdt = if gp /= "_" && onlyCtorFieldOrTagReads gp gBody
                    then sharedAdtUnboxInner valueEnums currentMod globalClassFields gArgTy
                    else Nothing
                  stLocalExpr = NeutralExpr (Typed stTy (NeutralExpr (Local (Just (Ident stVar)) (Level (-971)))))
                  appliedStep = expandLocalCtorHelpers currentMod reuseContext.localCtorHelpers reuseContext.localRecordHelpers (NeutralExpr (App gBody (NonEmptyArray.singleton stLocalExpr)))
                  stepBound = Map.insert stVar stTy (if gp /= "_" then Map.insert gp gArgTy bound else bound)
                  stepReuse0 = shadowReuseVars (if gp /= "_" then [ gp, stVar ] else [ stVar ]) reuseContext
                  stepReuse = case mbBorrowAdt of
                    Just _ -> stepReuse0 { borrowedAdtVars = Set.insert gp stepReuse0.borrowedAdtVars, targetUnboxedRet = Just (UnboxedTuple Any stTy) }
                    Nothing -> stepReuse0 { targetUnboxedRet = Just (UnboxedTuple Any stTy) }
                  stepAlive = Set.delete stVar (Set.union alive (Set.delete gp (freeVariables appliedStep)))
                  stepCode = emitExpr renames valueEnums currentMod allZeroArity stepReuse Nothing aritiesMap globalClassFields stepBound stepAlive false appliedStep
                  bindSlice = case mbBorrowAdt of
                    Just innerAdt -> "let " <> gp <> ": &" <> innerAdt <> " = (" <> elVar <> ").unwrap_class::<" <> innerAdt <> ">(); "
                    Nothing -> if gp /= "_" then "let mut " <> gp <> " = " <> boxUnbox renames valueEnums globalClassFields currentMod gArgTy Any (if gBorrowOk then elVar else elVar <> ".clone()") <> "; " else ""
                  bindBoxed = case mbBorrowAdt of
                    Just innerAdt -> "let __ta_own = (" <> elVar <> ").unwrap_class_shared::<" <> innerAdt <> ">(); let " <> gp <> ": &" <> innerAdt <> " = __ta_own.as_ref(); "
                    Nothing -> if gp /= "_" then "let mut " <> gp <> " = " <> boxUnbox renames valueEnums globalClassFields currentMod gArgTy Any elVar <> "; " else ""
                  stepBody = "let (__st_v, __st_s) = " <> stepCode <> "; " <> stVar <> " = __st_s; " <> outVar <> ".push(__st_v);"
                  body =
                    "    if let std::option::Option::Some(__ta_sl) = " <> arrVar <> ".boxed_array_slice_now() {\n" <>
                    "        for " <> elVar <> " in __ta_sl.iter() { " <> bindSlice <> stepBody <> " }\n" <>
                    "    } else {\n" <>
                    "        for " <> elVar <> " in " <> arrVar <> ".array_iter() { " <> bindBoxed <> stepBody <> " }\n" <>
                    "    }\n"
              in wrapResult body
            _ ->
              let fRaw = emitExpr renames valueEnums currentMod allZeroArity reuseContext Nothing aritiesMap globalClassFields bound (Set.union alive (Set.union (freeVariables arrArg) (freeVariables stArg))) false fArg
                  fTy = inferTypeExpr currentMod aritiesMap globalClassFields bound fArg
                  fBind = "    let " <> fBindVar <> " = " <> boxUnbox renames valueEnums globalClassFields currentMod (Func [ Any ] Any) fTy fRaw <> ";\n"
                  stBoxed = boxUnbox renames valueEnums globalClassFields currentMod Any stTy stVar
                  stUnbox = boxUnbox renames valueEnums globalClassFields currentMod stTy Any "__st_s"
                  stUnboxClone = boxUnbox renames valueEnums globalClassFields currentMod stTy Any "__st_s.clone()"
                  stepStmt = "{ let __st_tup = ((" <> fBindVar <> ").invoke(" <> elVar <> ")).call_func1(" <> stBoxed <> ").unwrap_class_shared::<" <> tuplePrefix <> "Tuple>(); let (__st_v, __st_next) = match std::rc::Rc::try_unwrap(__st_tup) { std::result::Result::Ok(" <> tuplePrefix <> "Tuple::Tuple(__st_a, __st_s)) => (__st_a, " <> stUnbox <> "), std::result::Result::Err(__st_r) => match __st_r.as_ref() { " <> tuplePrefix <> "Tuple::Tuple(__st_a, __st_s) => (__st_a.clone(), " <> stUnboxClone <> ") } }; " <> stVar <> " = __st_next; " <> outVar <> ".push(__st_v); }"
                  body = fBind <>
                    "    if let std::option::Option::Some(__ta_sl) = " <> arrVar <> ".boxed_array_slice_now() {\n" <>
                    "        for __ta_ref in __ta_sl.iter() { let " <> elVar <> " = __ta_ref.clone(); " <> stepStmt <> " }\n" <>
                    "    } else {\n" <>
                    "        for " <> elVar <> " in " <> arrVar <> ".array_iter() { " <> stepStmt <> " }\n" <>
                    "    }\n"
              in wrapResult body
    Just { trav, fArg, xArg, stArg }, _ ->
      if not (Map.member "Data_Tuple_Tuple" aritiesMap) then Nothing
      else
        let
          tuplePrefix = if currentMod == "Data_Tuple" then "crate::" else "Purs_Data_Tuple::"
          tupleTy = ADT "Tuple" [ "Data", "Tuple", "Tuple" ] []
          stTy = inferTypeExpr currentMod aritiesMap globalClassFields bound stArg
          stTyStr = codegenExprTypeWithValueEnums valueEnums currentMod true stTy
          -- Check if `fArg` is a direct 2-arg top-level state function `f(el, st) -> Rc<Tuple>`
          directStateFn = case directCallName currentMod fArg of
            Just fnName -> case Map.lookup fnName aritiesMap of
              Just fnTy ->
                let retRepr = codegenExprTypeWithValueEnums valueEnums currentMod true (extractFinalRetType fnTy)
                    isCross = case stripCodegenWrappers fArg of
                      NeutralExpr (Var (Qualified (Just (ModuleName mn)) _)) -> String.replaceAll (Pattern ".") (Replacement "_") mn /= currentMod
                      _ -> false
                in case extractAllArgTypes fnTy of
                  [ elArgTy, stArgTy ] | retRepr == "std::rc::Rc<" <> tuplePrefix <> "Tuple>" ->
                    Just { name: fnName, elArgTy, stArgTy, isCross }
                  _ -> Nothing
              Nothing -> Nothing
            Nothing -> Nothing
          stVar = "__st_cur"
          fBindVar = "__st_fn"
          xTy = trav.xTy
          xTyStr = codegenExprTypeWithValueEnums valueEnums currentMod true xTy

          -- Peel `apply (apply (... (map g a0) ...) a_{k-1}) a_k` under StateT Identity
          peelApplyChain env e = case stripCodegenWrappers e of
            NeutralExpr (App h as)
              | NeutralExpr (Accessor b (GetProp "apply")) <- stripCodegenWrappers h
              , Just bNm <- localVarName b
              , Set.member bNm env.applyVars
              , [ ff, fa ] <- NonEmptyArray.toArray as -> do
                  inner <- peelApplyChain env ff
                  pure (inner { args = Array.snoc inner.args fa })
              | NeutralExpr (Accessor b (GetProp "map")) <- stripCodegenWrappers h
              , Just bNm <- localVarName b
              , Set.member bNm env.functorVars
              , [ g, fa ] <- NonEmptyArray.toArray as ->
                  Just { fn: g, args: [ fa ] }
            _ -> Nothing

          isAppMethod env mName h = case stripCodegenWrappers h of
            NeutralExpr (Accessor b (GetProp m)) | m == mName ->
              case localVarName b of
                Just nm -> Set.member nm env.appVars
                Nothing -> false
            _ -> false

          isTravArrayCall env h as = case stripCodegenWrappers h, as of
            _, [ g, arr ]
              | Just nm <- localVarName h
              , Set.member nm env.travArrayVars -> Just { g, arr }
            NeutralExpr (Accessor dictB (GetProp "traverse")), [ aDict, g, arr ]
              | directCallName currentMod dictB == Just "Data_Traversable_traversableArray"
              , Just aNm <- localVarName aDict
              , Set.member aNm env.appVars -> Just { g, arr }
            _, _ -> Nothing

          emitUnpackTuple tupleCode =
            let stUnbox = boxUnbox renames valueEnums globalClassFields currentMod stTy Any "__st_s"
                stUnboxClone = boxUnbox renames valueEnums globalClassFields currentMod stTy Any "__st_s.clone()"
            in "{ let __st_tup = " <> tupleCode <> "; " <>
               "let (__st_v, __st_next) = match std::rc::Rc::try_unwrap(__st_tup) { " <>
               "std::result::Result::Ok(" <> tuplePrefix <> "Tuple::Tuple(__st_a, __st_s)) => (__st_a, " <> stUnbox <> "), " <>
               "std::result::Result::Err(__st_r) => match __st_r.as_ref() { " <> tuplePrefix <> "Tuple::Tuple(__st_a, __st_s) => (__st_a.clone(), " <> stUnboxClone <> ") } }; " <>
               stVar <> " = __st_next; __st_v }"

          mbDirectAdtBorrow = directStateFn >>= \df ->
            if Map.member df.name reuseContext.strBorrowFns then Nothing
            else case Map.lookup df.name reuseContext.adtBorrowFns of
              Just ab | not ab.rcBorrow && ab.paramIdx == 0 -> Just ab
              _ -> Nothing

          emitStateCall curReuse curBound curAlive argExpr =
            case directStateFn of
              Just df ->
                let argTy = inferTypeExpr currentMod aritiesMap globalClassFields curBound argExpr
                    typedArgExpr = if unwrapType df.elArgTy /= Any && unwrapType argTy == Any then NeutralExpr (Typed df.elArgTy argExpr) else argExpr
                    isAlreadyBorrowed = case mbDirectAdtBorrow, localVarName argExpr of
                      Just _, Just nm -> Set.member nm curReuse.borrowedAdtVars
                      _, _ -> false
                    argRaw = emitExpr renames valueEnums currentMod allZeroArity curReuse Nothing aritiesMap globalClassFields curBound curAlive false typedArgExpr
                    argConv = if isAlreadyBorrowed then argRaw
                              else if unwrapType df.elArgTy /= Any && unwrapType argTy == Any then argRaw
                              else boxUnbox renames valueEnums globalClassFields currentMod df.elArgTy argTy argRaw
                    argPass = case mbDirectAdtBorrow of
                      Just _ | not isAlreadyBorrowed -> "(" <> argConv <> ").as_ref()"
                      _ -> argConv
                    stConv = boxUnbox renames valueEnums globalClassFields currentMod df.stArgTy stTy stVar
                in case (if Map.member df.name reuseContext.strBorrowFns || Map.member df.name reuseContext.valBorrowFns || Map.member df.name reuseContext.ffiPborrowFns || Map.member df.name reuseContext.unboxedAsciiFns then Nothing else Map.lookup df.name reuseContext.unboxedRetFns) of
                     Just (UnboxedTuple d0 d1) ->
                       let stUnbox = boxUnbox renames valueEnums globalClassFields currentMod stTy d1 "__st_s"
                           valBox = boxUnbox renames valueEnums globalClassFields currentMod Any d0 "__st_v"
                       in "{ let (__st_v, __st_s) = " <> df.name <> (if df.isCross then "__xunboxed(" else "__unboxed(") <> argPass <> ", " <> stConv <> "); " <> stVar <> " = " <> stUnbox <> "; " <> valBox <> " }"
                     _ -> case mbDirectAdtBorrow of
                       Just _ -> emitUnpackTuple (df.name <> "__aborrow(" <> argPass <> ", " <> stConv <> ")")
                       Nothing -> emitUnpackTuple (df.name <> "(" <> argPass <> ", " <> stConv <> ")")
              Nothing ->
                let argRaw = emitExpr renames valueEnums currentMod allZeroArity curReuse Nothing aritiesMap globalClassFields curBound curAlive false argExpr
                    argTy = inferTypeExpr currentMod aritiesMap globalClassFields curBound argExpr
                    argBoxed = boxUnbox renames valueEnums globalClassFields currentMod Any argTy argRaw
                    stBoxed = boxUnbox renames valueEnums globalClassFields currentMod Any stTy stVar
                in emitUnpackTuple ("((" <> fBindVar <> ").invoke(" <> argBoxed <> ")).call_func1(" <> stBoxed <> ").unwrap_class_shared::<" <> tuplePrefix <> "Tuple>()")

          emitAppliedFnRes targetTy curReuse curBound curAlive gExpr valVars =
            let varExprs = map (\v -> NeutralExpr (Local (Just (Ident v)) (Level (-950)))) valVars
                extBound = Array.foldl (\b v -> Map.insert v Any b) curBound valVars
                -- Flatten `App (Var q) partialArgs` + `varExprs` into direct saturated call
                synthApp = case stripCodegenWrappers gExpr of
                  NeutralExpr (App gHead gPartial)
                    | Just _ <- directCallName currentMod gHead ->
                        case NonEmptyArray.fromArray (NonEmptyArray.toArray gPartial <> varExprs) of
                          Just allArgs -> NeutralExpr (App gHead allArgs)
                          Nothing -> gExpr
                  _ -> case NonEmptyArray.fromArray varExprs of
                    Just allArgs -> NeutralExpr (App gExpr allArgs)
                    Nothing -> gExpr
                raw = emitExpr renames valueEnums currentMod allZeroArity curReuse Nothing aritiesMap globalClassFields extBound curAlive false synthApp
                ty = inferTypeExpr currentMod aritiesMap globalClassFields extBound synthApp
            in boxUnbox renames valueEnums globalClassFields currentMod targetTy ty raw

          emitBorrowedCtorArrField curReuse curBound arrExpr = case stripCodegenWrappers arrExpr of
            NeutralExpr (Accessor base (GetCtorField (Qualified mbMod _) _ (ProperName tyStr) cIdent _ fIdx))
              | Just bNm <- localVarName base
              , Just bTy <- Map.lookup bNm curBound
              , Just innerAdt <- sharedAdtUnboxInner valueEnums currentMod globalClassFields bTy ->
                  let bMod = case mbMod of
                        Just (ModuleName mn) -> String.replaceAll (Pattern ".") (Replacement "_") mn
                        Nothing -> currentMod
                      bFqn = bMod <> "_" <> sanitizeIdent (unwrap cIdent)
                      declaredFTy = case Map.lookup bFqn aritiesMap of
                        Just cTy -> fromMaybe Any (Array.index (extractAllArgTypes cTy) fIdx)
                        Nothing -> Any
                      fRepr = codegenExprTypeWithValueEnums valueEnums currentMod false declaredFTy
                      bRef = if Set.member bNm curReuse.borrowedAdtVars then bNm else "(" <> bNm <> ").as_ref()"
                      bCtor = sanitizeIdent (unwrap cIdent)
                      matchPats = String.joinWith ", " (map (\i -> if i == fIdx then "ref __bf" else "_") (Array.range 0 fIdx)) <> ", .."
                  in if not (bMod == "Data_Map_Internal" && sanitizeIdent tyStr == "Map") && lookupEnumFieldKindCtx curReuse renames valueEnums aritiesMap globalClassFields bMod tyStr (unwrap cIdent) fIdx == EnumFieldDefault && (fRepr == "crate::UnknownType" || fRepr == "purust_core::Value") then
                       Just ("{ match " <> bRef <> " { " <> innerAdt <> "::" <> bCtor <> "(" <> matchPats <> ") => __bf, _ => unreachable!() } }")
                     else Nothing
            _ -> Nothing

          emitStateVal targetTy env curBound curAlive depth e =
            let curReuse = if Set.isEmpty env.borrowedAdts then reuseContext else reuseContext { borrowedAdtVars = Set.union env.borrowedAdts reuseContext.borrowedAdtVars }
            in case stripCodegenWrappers e of
            NeutralExpr (Let mbId lvl lVal lBody) ->
              let lName = case mbId of
                    Just (Ident n) -> sanitizeIdent n
                    Nothing -> "lvl_" <> show (unwrap lvl)
                  isApply0 = case stripCodegenWrappers lVal of
                    NeutralExpr (App ah _) -> case stripCodegenWrappers ah of
                      NeutralExpr (Accessor ab (GetProp "Apply0")) ->
                        case localVarName ab of
                          Just nm -> Set.member nm env.appVars
                          Nothing -> false
                      _ -> false
                    _ -> false
                  isFunctor0 = case stripCodegenWrappers lVal of
                    NeutralExpr (App fh _) -> case stripCodegenWrappers fh of
                      NeutralExpr (Accessor fb (GetProp "Functor0")) ->
                        case localVarName fb of
                          Just nm -> Set.member nm env.applyVars
                          Nothing -> case stripCodegenWrappers fb of
                            NeutralExpr (App ah _) -> case stripCodegenWrappers ah of
                              NeutralExpr (Accessor ab (GetProp "Apply0")) ->
                                case localVarName ab of
                                  Just nm -> Set.member nm env.appVars
                                  Nothing -> false
                              _ -> false
                            _ -> false
                      _ -> false
                    _ -> false
                  isTravArrPartial = case stripCodegenWrappers lVal of
                    NeutralExpr (App th tArgs)
                      | NeutralExpr (Accessor tb (GetProp "traverse")) <- stripCodegenWrappers th
                      , directCallName currentMod tb == Just "Data_Traversable_traversableArray"
                      , [ a0 ] <- NonEmptyArray.toArray tArgs
                      , Just aNm <- localVarName a0
                      , Set.member aNm env.appVars -> true
                    _ -> false
              in if isApply0 then emitStateVal targetTy (env { applyVars = Set.insert lName env.applyVars }) curBound curAlive depth lBody
                 else if isFunctor0 then emitStateVal targetTy (env { functorVars = Set.insert lName env.functorVars }) curBound curAlive depth lBody
                 else if isTravArrPartial then emitStateVal targetTy (env { travArrayVars = Set.insert lName env.travArrayVars }) curBound curAlive depth lBody
                 else do
                   let vAlive = Set.union curAlive (freeVariables lBody)
                       vRaw = emitExpr renames valueEnums currentMod allZeroArity curReuse Nothing aritiesMap globalClassFields curBound vAlive false lVal
                       vTy = inferTypeExpr currentMod aritiesMap globalClassFields curBound lVal
                   bodyCode <- emitStateVal targetTy env (Map.insert lName vTy curBound) curAlive depth lBody
                   pure ("{ let mut " <> lName <> " = " <> vRaw <> "; " <> bodyCode <> " }")
            NeutralExpr (Branch pairs def) ->
              let pArr = NonEmptyArray.toArray pairs
                  goBr idx = case Array.index pArr idx of
                    Nothing -> emitStateVal targetTy env curBound curAlive depth def
                    Just (Pair cond arm) -> do
                      let restFvs = Set.union (freeVariables arm) (Set.union (freeVariables def) (Array.foldl (\a (Pair c2 b2) -> Set.union a (Set.union (freeVariables c2) (freeVariables b2))) Set.empty (Array.drop (idx + 1) pArr)))
                          cAlive = Set.union curAlive restFvs
                          cRaw = emitExpr renames valueEnums currentMod allZeroArity curReuse Nothing aritiesMap globalClassFields curBound cAlive false cond
                          cTy = inferTypeExpr currentMod aritiesMap globalClassFields curBound cond
                          cCode = boxUnbox renames valueEnums globalClassFields currentMod Boolean cTy cRaw
                      armCode <- emitStateVal targetTy env curBound curAlive depth arm
                      elseCode <- goBr (idx + 1)
                      pure ("if " <> cCode <> " {\n    " <> armCode <> "\n} else {\n    " <> elseCode <> "\n}")
              in goBr 0
            NeutralExpr (Fail _) -> Just "unimplemented!()"
            NeutralExpr (App h as) ->
              let asArr = NonEmptyArray.toArray as
              in if isAppMethod env "pure" h && Array.length asArr == 1 then
                   case Array.index asArr 0 of
                     Just vExpr ->
                       let raw = emitExpr renames valueEnums currentMod allZeroArity curReuse Nothing aritiesMap globalClassFields curBound curAlive false vExpr
                           ty = inferTypeExpr currentMod aritiesMap globalClassFields curBound vExpr
                       in Just (boxUnbox renames valueEnums globalClassFields currentMod targetTy ty raw)
                     Nothing -> Nothing
                 else if localVarName h == Just trav.fParam && Array.length asArr == 1 then
                   case Array.index asArr 0 of
                     Just aExpr -> Just (boxUnbox renames valueEnums globalClassFields currentMod targetTy Any (emitStateCall curReuse curBound curAlive aExpr))
                     Nothing -> Nothing
                 else case isTravArrayCall env h asArr of
                   Just { g, arr } ->
                     let arrAlive = Set.union curAlive (freeVariables g)
                         mbBorrowArr = emitBorrowedCtorArrField curReuse curBound arr
                         arrCode = case mbBorrowArr of
                           Just bCode -> bCode
                           Nothing ->
                             let arrRaw = emitExpr renames valueEnums currentMod allZeroArity curReuse Nothing aritiesMap globalClassFields curBound arrAlive false arr
                                 arrTy = inferTypeExpr currentMod aritiesMap globalClassFields curBound arr
                             in boxUnbox renames valueEnums globalClassFields currentMod Any arrTy arrRaw
                         elVar = "__ta_el_" <> show depth
                         outVar = "__ta_out_" <> show depth
                         arrVar = "__ta_arr_" <> show depth
                     in if localVarName g == Just trav.fParam then
                          let callEl = emitStateCall curReuse (Map.insert elVar Any curBound) curAlive (NeutralExpr (Local (Just (Ident elVar)) (Level (-960 - depth))))
                              elBorrowOk = case directStateFn of
                                Just df ->
                                  let r = codegenExprTypeWithValueEnums valueEnums currentMod false df.elArgTy
                                  in Array.elem r [ "i64", "f64", "bool", "char", "()" ]
                                Nothing -> false
                              elSharedAdtMb = directStateFn >>= \df ->
                                map (\innerAdt -> { innerAdt, elArgTy: df.elArgTy }) (sharedAdtUnboxInner valueEnums currentMod globalClassFields df.elArgTy)
                              sliceLoop = if elBorrowOk then
                                "for " <> elVar <> " in __ta_sl.iter() { " <> outVar <> ".push(" <> callEl <> "); } "
                              else case mbDirectAdtBorrow of
                                Just ab ->
                                  let borrowReuse = curReuse { borrowedAdtVars = Set.insert elVar curReuse.borrowedAdtVars }
                                      callElBorrow = emitStateCall borrowReuse (Map.insert elVar (fromMaybe Any (map _.elArgTy directStateFn)) curBound) curAlive (NeutralExpr (Local (Just (Ident elVar)) (Level (-960 - depth))))
                                  in "for __ta_ref in __ta_sl.iter() { let " <> elVar <> " = (__ta_ref).unwrap_class::<" <> ab.innerAdt <> ">(); " <> outVar <> ".push(" <> callElBorrow <> "); } "
                                Nothing -> case elSharedAdtMb of
                                  Just adtInfo ->
                                    let callElAdt = emitStateCall curReuse (Map.insert elVar adtInfo.elArgTy curBound) curAlive (NeutralExpr (Local (Just (Ident elVar)) (Level (-960 - depth))))
                                    in "for __ta_ref in __ta_sl.iter() { let " <> elVar <> " = (__ta_ref).unwrap_class_shared::<" <> adtInfo.innerAdt <> ">(); " <> outVar <> ".push(" <> callElAdt <> "); } "
                                  Nothing ->
                                    "for __ta_ref in __ta_sl.iter() { let " <> elVar <> " = __ta_ref.clone(); " <> outVar <> ".push(" <> callEl <> "); } "
                          in Just $
                            "{ let " <> arrVar <> " = " <> arrCode <> "; " <>
                            "let mut " <> outVar <> ": std::vec::Vec<crate::UnknownType> = std::vec::Vec::with_capacity(" <> arrVar <> ".array_len()); " <>
                            "if let std::option::Option::Some(__ta_sl) = " <> arrVar <> ".boxed_array_slice_now() { " <>
                            sliceLoop <>
                            "} else { for " <> elVar <> " in " <> arrVar <> ".array_iter() { " <> outVar <> ".push(" <> callEl <> "); } } " <>
                            boxUnbox renames valueEnums globalClassFields currentMod targetTy Any ("crate::mk_array(" <> outVar <> ")") <> " }"
                        else case extractDirectAbsParams 1 g of
                          Just (Tuple [ gp ] gBody) -> do
                            let gArgTy = fromMaybe Any (Array.index (extractAllArgTypes (inferTypeExpr currentMod aritiesMap globalClassFields curBound g)) 0)
                                gBound = if gp /= "_" then Map.insert gp gArgTy curBound else curBound
                                gOuter = Set.delete gp (freeVariables gBody)
                                gAlive = Set.delete gp (Set.union curAlive gOuter)
                                gArgRepr = codegenExprTypeWithValueEnums valueEnums currentMod false gArgTy
                                gBorrowOk = Array.elem gArgRepr [ "i64", "f64", "bool", "char", "()" ]
                                mbBorrowAdt = if gp /= "_" && onlyCtorFieldOrTagReads gp gBody
                                  then sharedAdtUnboxInner valueEnums currentMod globalClassFields gArgTy
                                  else Nothing
                                gEnv = case mbBorrowAdt of
                                  Just _ -> env { borrowedAdts = Set.insert gp env.borrowedAdts }
                                  Nothing -> env
                            stepCode <- emitStateVal Any gEnv gBound gAlive (depth + 1) gBody
                            let bindBoxed = case mbBorrowAdt of
                                  Just innerAdt -> "let __ta_own_" <> show depth <> " = (" <> elVar <> ").unwrap_class_shared::<" <> innerAdt <> ">(); let " <> gp <> ": &" <> innerAdt <> " = __ta_own_" <> show depth <> ".as_ref(); "
                                  Nothing -> if gp /= "_" then "let mut " <> gp <> " = " <> boxUnbox renames valueEnums globalClassFields currentMod gArgTy Any elVar <> "; " else ""
                                bindSlice = case mbBorrowAdt of
                                  Just innerAdt -> "let " <> gp <> ": &" <> innerAdt <> " = (" <> elVar <> ").unwrap_class::<" <> innerAdt <> ">(); "
                                  Nothing -> if gp /= "_" then "let mut " <> gp <> " = " <> boxUnbox renames valueEnums globalClassFields currentMod gArgTy Any (if gBorrowOk then elVar else elVar <> ".clone()") <> "; " else ""
                            pure $
                              "{ let " <> arrVar <> " = " <> arrCode <> "; " <>
                              "let mut " <> outVar <> ": std::vec::Vec<crate::UnknownType> = std::vec::Vec::with_capacity(" <> arrVar <> ".array_len()); " <>
                              "if let std::option::Option::Some(__ta_sl) = " <> arrVar <> ".boxed_array_slice_now() { " <>
                              "for " <> elVar <> " in __ta_sl.iter() { " <> bindSlice <> outVar <> ".push(" <> stepCode <> "); } " <>
                              "} else { for " <> elVar <> " in " <> arrVar <> ".array_iter() { " <> bindBoxed <> outVar <> ".push(" <> stepCode <> "); } } " <>
                              boxUnbox renames valueEnums globalClassFields currentMod targetTy Any ("crate::mk_array(" <> outVar <> ")") <> " }"
                          _ -> Nothing
                   Nothing -> case peelApplyChain env e of
                     Just chain -> do
                       let nArgs = Array.length chain.args
                           argFrees = map freeVariables chain.args
                           valVars = Array.mapWithIndex (\i _ -> "__stv_" <> show depth <> "_" <> show i) chain.args
                       argBinds <- Array.foldl (\mbAcc i -> do
                         acc <- mbAcc
                         fa <- Array.index chain.args i
                         let subF = Array.drop (i + 1) argFrees
                             faAlive = Set.union (freeVariables chain.fn) (Set.union curAlive (Array.foldl Set.union Set.empty subF))
                         vCode <- emitStateVal Any env curBound faAlive (depth + 1) fa
                         let vNm = fromMaybe "__stv" (Array.index valVars i)
                         pure (acc <> "let " <> vNm <> ": crate::UnknownType = " <> vCode <> "; ")
                       ) (Just "") (Array.range 0 (nArgs - 1))
                       let finalApp = emitAppliedFnRes targetTy curReuse curBound curAlive chain.fn valVars
                       pure ("{ " <> argBinds <> finalApp <> " }")
                     Nothing -> Nothing
            _ -> Nothing

          initEnv = { appVars: Set.singleton trav.appParam, applyVars: Set.empty, functorVars: Set.empty, travArrayVars: Set.empty, borrowedAdts: Set.empty }
          travBound = Map.insert trav.xParam xTy Map.empty
          resTargetTy = case mbUnboxedTuple of
            Just (Tuple t0 _) -> t0
            Nothing -> Any
          resTargetTyStr = codegenExprTypeWithValueEnums valueEnums currentMod true resTargetTy
        in case emitStateVal resTargetTy initEnv travBound Set.empty 0 trav.body of
          Nothing -> Nothing
          Just bodyValCode ->
            let
              fNeeded = isNothing directStateFn
              fBindCode = if fNeeded then
                let fRaw = emitExpr renames valueEnums currentMod allZeroArity reuseContext Nothing aritiesMap globalClassFields bound (Set.union alive (Set.union (freeVariables xArg) (freeVariables stArg))) false fArg
                    fTy = inferTypeExpr currentMod aritiesMap globalClassFields bound fArg
                in "    let " <> fBindVar <> " = " <> boxUnbox renames valueEnums globalClassFields currentMod (Func [ Any ] Any) fTy fRaw <> ";\n"
                else ""
              xRaw = emitExpr renames valueEnums currentMod allZeroArity reuseContext Nothing aritiesMap globalClassFields bound (Set.union alive (freeVariables stArg)) false xArg
              xArgTy = inferTypeExpr currentMod aritiesMap globalClassFields bound xArg
              xCode = boxUnbox renames valueEnums globalClassFields currentMod xTy xArgTy xRaw
              stRaw = emitExpr renames valueEnums currentMod allZeroArity reuseContext Nothing aritiesMap globalClassFields bound alive false stArg
              stBoxedFinal = boxUnbox renames valueEnums globalClassFields currentMod Any stTy stVar
              fullCode =
                "{\n" <> fBindCode <>
                "    let mut " <> trav.xParam <> ": " <> xTyStr <> " = " <> xCode <> ";\n" <>
                "    let mut " <> stVar <> ": " <> stTyStr <> " = " <> stRaw <> ";\n" <>
                "    let __st_res: " <> resTargetTyStr <> " = " <> bodyValCode <> ";\n" <>
                (case mbUnboxedTuple of
                  Just (Tuple _ t1) ->
                    let r1 = boxUnbox renames valueEnums globalClassFields currentMod t1 stTy stVar
                    in "    (__st_res, " <> r1 <> ")\n}"
                  Nothing ->
                    "    std::rc::Rc::new(" <> tuplePrefix <> "Tuple::Tuple(__st_res, " <> stBoxedFinal <> "))\n}")
            in Just (if isJust mbUnboxedTuple then fullCode else boxUnbox renames valueEnums globalClassFields currentMod appTy tupleTy fullCode)
