-- | FoldArray emitter dispatching specialized fold fusions via lazy priority fallbacks and scalar/latch fallback loops.
module Purust.CodeGen.Array.EmitFold
  ( emitFoldArray
  ) where

import Prelude
import PureScript.Backend.Optimizer.Syntax (BackendAccessor(..), BackendOperator(..), BackendOperator1(..), BackendOperator2(..), BackendSyntax(..), Pair(..))
import PureScript.Backend.Optimizer.Syntax as Syn
import PureScript.Backend.Optimizer.Semantics (NeutralExpr(..))
import Purust.DataLayout (ValueEnums)
import Purust.MapIntrinsics as MapIntrinsics
import PureScript.Backend.Optimizer.CoreFn (ExprType(..), Ident(..), ModuleName(..), Qualified(..))
import Data.String as String
import Data.String.CodeUnits as SCU
import Data.Array as Array
import Data.Array.NonEmpty as NonEmptyArray
import Data.Foldable (foldMap)
import Data.Traversable (traverse)
import Data.Newtype (unwrap)
import Data.Tuple (Tuple(..))
import Data.Set as Set
import Data.Map as Map
import Data.String.Pattern (Pattern(..))
import Data.Maybe (Maybe(..), fromMaybe, isJust, isNothing, maybe)
import Purust.CodeGen.Types (EmitExprFn, FusedOptCall(..), LoopContext, ReuseContext)
import Purust.CodeGen.TypeRepr (boundNames, boxUnbox, codegenExprTypeWithValueEnums, directCallName, exprChildren, extractAllArgTypes, extractFoldStep2, freeVariables, localVarName, sanitizeIdent, strVarIsBorrowSafe, stripCodegenWrappers, unwrapType)
import Purust.CodeGen.TypeRepr.Render (isFloat32Type)
import Purust.CodeGen.Array.AutoPar (ParOpKind(..), matchAssocIntFold, wrapParFoldSlice)
import Purust.CodeGen.Array.AutoParCaps (analyzeParBodyWithCaps, applyParSliceCaps, wrapParSliceCaptures)
import Purust.CodeGen.Array.AutoGpu (tryPlanGpuFoldSlice, wrapGpu3TierFoldI32Slice, wrapGpuResidentFoldI32Native, wrapLazyFoldI32Native)
import Purust.CodeGen.Array.AutoGpuHist (tryEmitFoldHistogram)
import Purust.CodeGen.Array.ExplainRouting (explainFoldSite)
import Purust.CodeGen.Array.FlatRecords (resolveFlatRec)
import Purust.CodeGen.Array.AutoGpuRecords (isHeavyFlatIntRecRangeFold)
import Purust.CodeGen.Ir.Core (bodyTooLargeOrNestedForInt32, bodyUsesInt32Ops, enterClosureScope, inferTypeExpr, isMaybeTagTest, isNativeInt32Expr, unsafeInt32Vars)
import Purust.CodeGen.Ir.Analysis (argLoopContext, matchFusedOptCall)
import Purust.CodeGen.Map.Analysis (inlineFoldStepFn)
import Purust.CodeGen.Expr.AbsEmit (emitInt32Expr)
import Purust.Opt.UnboxedRecState (tryEmitFoldUnboxedRecState)
import Purust.Opt.ArenaRegion.Emit (tryEmitArenaRegion, tryEmitArenaRegionWithBuf)
import Purust.CodeGen.ReuseContextOps (firstLazyOr, shadowReuseVars)
import Purust.CodeGen.Array.EmitFoldTypes (FoldCtx)
import Purust.CodeGen.Array.EmitFoldMapBatch (tryEmitFoldCompose, tryEmitFoldMapBatch)
import Purust.CodeGen.Array.EmitFoldRecAcc (tryEmitFoldMapToArray, tryEmitFoldScalarRecAcc, tryEmitFoldStrConcat, tryEmitFoldStrStream)
import Purust.CodeGen.Array.EmitFoldVirtual (tryEmitFoldVirtualProd)

emitFoldArray ::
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
  { isRight :: Boolean, fn :: NeutralExpr, init :: NeutralExpr, arr :: NeutralExpr } ->
  String
emitFoldArray emitExpr renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound alive appTy { isRight, fn: fExpr, init, arr } =
  let
    argLoop = argLoopContext mbLoop
    baseCtx = reuseContext { targetArrayPush = Nothing, targetUnboxedRet = Nothing }
    boxToWithAlive targetTy curBound curAlive expr =
      let raw = emitExpr renames valueEnums currentMod allZeroArity baseCtx argLoop aritiesMap globalClassFields curBound curAlive false expr
      in boxUnbox renames valueEnums globalClassFields currentMod targetTy (inferTypeExpr currentMod aritiesMap globalClassFields curBound expr) raw
  in
  let
    fnArgTys = extractAllArgTypes (inferTypeExpr currentMod aritiesMap globalClassFields bound fExpr)
    accIdx = if isRight then 1 else 0
    elIdx = if isRight then 0 else 1
    accTy = fromMaybe Any (Array.index fnArgTys accIdx)
    elTy0 = fromMaybe Any (Array.index fnArgTys elIdx)
    elTy = case unwrapType elTy0 of
      Any -> case unwrapType (inferTypeExpr currentMod aritiesMap globalClassFields bound arr) of
        Array elemT -> case unwrapType elemT of
          Record (Row _ Nothing) -> elemT
          Int -> Int
          Number -> Number
          _ -> elTy0
        _ -> elTy0
      _ -> elTy0
    accTyStr = codegenExprTypeWithValueEnums valueEnums currentMod true accTy
    initCode = boxToWithAlive accTy bound (Set.union alive (Set.union (freeVariables fExpr) (freeVariables arr))) init
    arrCode = boxToWithAlive Any bound (Set.union alive (freeVariables fExpr)) arr
  in case (case inlineFoldStepFn currentMod reuseContext.localFoldStepFns fExpr of
            Just r | not isRight -> Just r
            _ -> extractFoldStep2 fExpr) of
    Just (Tuple params body) ->
      let accParam = fromMaybe "_" (Array.index params accIdx)
          elParam = fromMaybe "_" (Array.index params elIdx)
          onlyStrBorrowFold targetVar = go
            where
            go e = case stripCodegenWrappers e of
              NeutralExpr (App f as)
                | directCallName currentMod f == Just "Data_String_CodeUnits_length"
                , [ a0 ] <- NonEmptyArray.toArray as
                , localVarName a0 == Just targetVar -> true
              NeutralExpr (App f as)
                | Just (MapIntrinsics.MapLookup info) <- MapIntrinsics.matchMapIntrinsicCall currentMod reuseContext.localOrdKinds true true f (NonEmptyArray.toArray as)
                , info.keyKind == Just MapIntrinsics.OrdString
                , localVarName info.key == Just targetVar -> go info.map
              NeutralExpr (App f as)
                | Just (MapIntrinsics.MapMember info) <- MapIntrinsics.matchMapIntrinsicCall currentMod reuseContext.localOrdKinds true true f (NonEmptyArray.toArray as)
                , info.keyKind == Just MapIntrinsics.OrdString
                , localVarName info.key == Just targetVar -> go info.map
              NeutralExpr (App f as)
                | Just (OptForeignObjectLookup kExpr oExpr) <- matchFusedOptCall currentMod (NeutralExpr (App f as))
                , localVarName kExpr == Just targetVar -> go oExpr
              NeutralExpr (UncurriedApp f as)
                | Just (OptForeignObjectLookup kExpr oExpr) <- matchFusedOptCall currentMod (NeutralExpr (UncurriedApp f as))
                , localVarName kExpr == Just targetVar -> go oExpr
              NeutralExpr (PrimOp (Op2 (OpStringOrd _) a b)) ->
                (localVarName a == Just targetVar || go a) && (localVarName b == Just targetVar || go b)
              NeutralExpr (Local mbId lvl) ->
                let nm = case mbId of
                      Just (Ident n) -> sanitizeIdent n
                      Nothing -> "lvl_" <> show (unwrap lvl)
                in nm /= targetVar
              _ -> Array.all go (exprChildren e)
          borrowStrEl = not isRight && unwrapType elTy == String && elParam /= "_"
            && (onlyStrBorrowFold elParam body || strVarIsBorrowSafe currentMod aritiesMap reuseContext.strBorrowFns Nothing elParam body)
          elTyRepr = codegenExprTypeWithValueEnums valueEnums currentMod false elTy
          onlyAdtBorrowFold targetVar = go
            where
            go e = case stripCodegenWrappers e of
              NeutralExpr (PrimOp (Op1 (OpIsTag _) a))
                | localVarName a == Just targetVar -> true
              NeutralExpr (Accessor base (GetCtorField _ _ _ _ _ _))
                | localVarName base == Just targetVar -> true
              NeutralExpr (App f as)
                | Just (MapIntrinsics.MapLookup info) <- MapIntrinsics.matchMapIntrinsicCall currentMod reuseContext.localOrdKinds true true f (NonEmptyArray.toArray as)
                , info.keyKind == Just (MapIntrinsics.OrdTuple MapIntrinsics.OrdInt MapIntrinsics.OrdString)
                , localVarName info.key == Just targetVar -> go info.map
              NeutralExpr (App f as)
                | Just (MapIntrinsics.MapMember info) <- MapIntrinsics.matchMapIntrinsicCall currentMod reuseContext.localOrdKinds true true f (NonEmptyArray.toArray as)
                , info.keyKind == Just (MapIntrinsics.OrdTuple MapIntrinsics.OrdInt MapIntrinsics.OrdString)
                , localVarName info.key == Just targetVar -> go info.map
              NeutralExpr (App f as)
                | Just fNm <- directCallName currentMod f
                , Just ab <- Map.lookup fNm reuseContext.adtBorrowFns
                , not ab.rcBorrow ->
                    Array.all (\(Tuple idx a) -> if idx == ab.paramIdx && localVarName a == Just targetVar then true else go a) (Array.mapWithIndex Tuple (NonEmptyArray.toArray as))
              NeutralExpr (Local mbId lvl) ->
                let nm = case mbId of
                      Just (Ident n) -> sanitizeIdent n
                      Nothing -> "lvl_" <> show (unwrap lvl)
                in nm /= targetVar
              _ -> Array.all go (exprChildren e)
          onlyRecordPropFold targetVar = go
            where
            go e = case stripCodegenWrappers e of
              NeutralExpr (Accessor base (GetProp _))
                | localVarName base == Just targetVar -> true
              NeutralExpr (Local mbId lvl) ->
                let nm = case mbId of
                      Just (Ident n) -> sanitizeIdent n
                      Nothing -> "lvl_" <> show (unwrap lvl)
                in nm /= targetVar
              NeutralExpr (Abs _ _) -> not (Set.member targetVar (freeVariables e))
              NeutralExpr (UncurriedAbs _ _) -> not (Set.member targetVar (freeVariables e))
              NeutralExpr (UncurriedEffectAbs _ _) -> not (Set.member targetVar (freeVariables e))
              NeutralExpr (LetRec _ _ _) -> not (Set.member targetVar (freeVariables e))
              _ -> Array.all go (exprChildren e)
          borrowAdtTy =
            if not isRight && not borrowStrEl && elParam /= "_"
               && String.indexOf (Pattern "std::rc::Rc<") elTyRepr == Just 0
               && onlyAdtBorrowFold elParam body
            then
              let inner0 = SCU.drop 12 elTyRepr
              in if SCU.takeRight 1 inner0 == ">" then Just (SCU.dropRight 1 inner0) else Nothing
            else Nothing
          borrowScalarSliceMethod =
            if not isRight && not borrowStrEl && isNothing borrowAdtTy && elParam /= "_" then
              case unwrapType elTy of
                Number -> Just "unwrap_number"
                Boolean -> Just "unwrap_bool"
                Char -> Just "unwrap_char"
                _ -> Nothing
            else Nothing
          borrowRecordEl =
            not isRight && not borrowStrEl && isNothing borrowAdtTy && isNothing borrowScalarSliceMethod
              && elParam /= "_" && elTyRepr == "crate::UnknownType"
              && onlyRecordPropFold elParam body
          cleanedReuse = shadowReuseVars [ elParam, accParam ] reuseContext
          stepReuseContext =
            if borrowStrEl then cleanedReuse { borrowedStrVars = Set.insert elParam cleanedReuse.borrowedStrVars }
            else case borrowAdtTy of
              Just _ -> cleanedReuse { borrowedAdtVars = Set.insert elParam cleanedReuse.borrowedAdtVars }
              Nothing ->
                if borrowRecordEl then cleanedReuse { borrowedRefValVars = Set.insert elParam cleanedReuse.borrowedRefValVars }
                else cleanedReuse
          b0 = if accParam /= "_" then Map.insert accParam accTy bound else bound
          loopBound = if elParam /= "_" then Map.insert elParam elTy b0 else b0
          outerFree = Set.delete elParam (Set.delete accParam (freeVariables body))
          loopAlive = Set.delete elParam (Set.delete accParam (Set.union alive outerFree))
          bindAcc = if accParam /= "_" then "            let mut " <> accParam <> ": " <> accTyStr <> " = __fl_acc;\n" else "            drop(__fl_acc);\n"
          mkStepBody _ =
            let raw = case tryEmitArenaRegion emitExpr renames valueEnums currentMod allZeroArity stepReuseContext Nothing aritiesMap globalClassFields loopBound loopAlive body of
                  Just arenaCode -> arenaCode
                  Nothing -> emitExpr renames valueEnums currentMod allZeroArity stepReuseContext Nothing aritiesMap globalClassFields loopBound loopAlive false body
                actual = inferTypeExpr currentMod aritiesMap globalClassFields loopBound body
            in boxUnbox renames valueEnums globalClassFields currentMod accTy actual raw
          boxedBindEl = if elParam /= "_" then "            let mut " <> elParam <> " = " <> boxUnbox renames valueEnums globalClassFields currentMod elTy Any "__fl_el" <> ";\n" else ""
          sliceBindEl = if elParam /= "_" then "            let " <> elParam <> " = __fl_el;\n" else ""
          refOwnedBindEl = if elParam /= "_" then "            let __fl_el_owned = __fl_el;\n            let " <> elParam <> " = &__fl_el_owned;\n" else ""
          strSliceBindEl = if elParam /= "_" then "                let mut " <> elParam <> ": &str = (__fl_el).unwrap_string_ref();\n" else ""
          strOwnedBindEl = if elParam /= "_" then "                let __fl_s_owned = (__fl_el).into_string();\n                let mut " <> elParam <> ": &str = __fl_s_owned.as_str();\n" else ""
          intBindEl = if elParam /= "_" then "            let mut " <> elParam <> ": i64 = __fl_el;\n" else ""
          numBindEl = if elParam /= "_" then "            let mut " <> elParam <> ": f64 = __fl_el;\n" else ""
          mkBoxedIter stepBodyExpr =
            if isRight then
              "        let __fl_len = __fl_arr.array_len();\n" <>
              "        for __fl_i in (0..__fl_len).rev() {\n" <>
              "            let __fl_el = __fl_arr.array_get(__fl_i);\n" <>
              bindAcc <> boxedBindEl <>
              "            __fl_acc = " <> stepBodyExpr <> ";\n        }"
            else case borrowAdtTy of
              Just adtTyStr ->
                "        if let std::option::Option::Some(__fl_slice) = __fl_arr.boxed_array_slice_now() {\n" <>
                "            for __fl_el in __fl_slice.iter() {\n" <>
                bindAcc <>
                "                let " <> elParam <> ": &" <> adtTyStr <> " = (__fl_el).unwrap_class::<" <> adtTyStr <> ">();\n" <>
                "                __fl_acc = " <> stepBodyExpr <> ";\n            }\n" <>
                "        } else {\n" <>
                "            for __fl_el in __fl_arr.array_iter() {\n" <>
                bindAcc <>
                "                let __fl_adt_owned = (__fl_el).unwrap_class_shared::<" <> adtTyStr <> ">();\n" <>
                "                let " <> elParam <> ": &" <> adtTyStr <> " = __fl_adt_owned.as_ref();\n" <>
                "                __fl_acc = " <> stepBodyExpr <> ";\n            }\n        }"
              Nothing -> case borrowScalarSliceMethod of
                Just unwrapM ->
                  "        if let std::option::Option::Some(__fl_slice) = __fl_arr.boxed_array_slice_now() {\n" <>
                  "            for __fl_el in __fl_slice.iter() {\n" <>
                  bindAcc <>
                  "                let mut " <> elParam <> " = (__fl_el)." <> unwrapM <> "();\n" <>
                  "                __fl_acc = " <> stepBodyExpr <> ";\n            }\n" <>
                  "        } else {\n" <>
                  "            for __fl_el in __fl_arr.array_iter() {\n" <>
                  bindAcc <> boxedBindEl <>
                  "                __fl_acc = " <> stepBodyExpr <> ";\n            }\n        }"
                Nothing -> if borrowStrEl then
                  "        if let std::option::Option::Some(__fl_slice) = __fl_arr.boxed_array_slice_now() {\n" <>
                  "            for __fl_el in __fl_slice.iter() {\n" <>
                  bindAcc <> strSliceBindEl <>
                  "                __fl_acc = " <> stepBodyExpr <> ";\n            }\n" <>
                  "        } else {\n" <>
                  "            for __fl_el in __fl_arr.array_iter() {\n" <>
                  bindAcc <> strOwnedBindEl <>
                  "                __fl_acc = " <> stepBodyExpr <> ";\n            }\n        }"
                else if borrowRecordEl then
                  let flatPrefix = case resolveFlatRec reuseContext renames elTy of
                        Just rec ->
                          let frElVar = "__fr_fl_" <> elParam
                              frReuse = cleanedReuse { directRecPtrVars = Map.insert elParam { structName: rec.structName, fieldSet: rec.fieldSet, ptrVar: frElVar, isMut: false, stSlot: Nothing } cleanedReuse.directRecPtrVars }
                              frRaw = emitExpr renames valueEnums currentMod allZeroArity frReuse Nothing aritiesMap globalClassFields loopBound loopAlive false body
                              frStep = boxUnbox renames valueEnums globalClassFields currentMod accTy (inferTypeExpr currentMod aritiesMap globalClassFields loopBound body) frRaw
                          in "        if let std::option::Option::Some(__fl_flat) = __fl_arr.borrow_flat_records::<purust_core::" <> rec.structName <> ">() {\n" <>
                             "            for " <> frElVar <> " in __fl_flat.iter() {\n" <>
                             bindAcc <>
                             "                __fl_acc = " <> frStep <> ";\n            }\n" <>
                             "        } else "
                        Nothing -> "        "
                  in flatPrefix <> "if let std::option::Option::Some(__fl_slice) = __fl_arr.boxed_array_slice_now() {\n" <>
                  "            for __fl_el in __fl_slice.iter() {\n" <>
                  bindAcc <> sliceBindEl <>
                  "                __fl_acc = " <> stepBodyExpr <> ";\n            }\n" <>
                  "        } else {\n" <>
                  "            for __fl_el in __fl_arr.array_iter() {\n" <>
                  bindAcc <> refOwnedBindEl <>
                  "                __fl_acc = " <> stepBodyExpr <> ";\n            }\n        }"
                else
                  "        for __fl_el in __fl_arr.array_iter() {\n" <>
                  bindAcc <> boxedBindEl <>
                  "            __fl_acc = " <> stepBodyExpr <> ";\n        }"
          mkIntIter stepBodyExpr =
            if isRight then
              "        for &__fl_el in __fl_ints.iter().rev() {\n" <>
              bindAcc <> intBindEl <>
              "            __fl_acc = " <> stepBodyExpr <> ";\n        }"
            else
              "        for &__fl_el in __fl_ints.iter() {\n" <>
              bindAcc <> intBindEl <>
              "            __fl_acc = " <> stepBodyExpr <> ";\n        }"
          loopCode =
            let
              mapPrefix = if currentMod == "Data_Map_Internal" then "crate::" else "Purs_Data_Map_Internal::"
              tupleRust = if currentMod == "Data_Tuple" then "crate::Tuple" else "Purs_Data_Tuple::Tuple"
              hasMapAdt = Map.member "Data_Map_Internal_Node" aritiesMap
                && Map.member "Data_Tuple_Tuple" aritiesMap
                && Map.member "Data_Maybe_Just" aritiesMap
                && Map.member "Data_Ord_ordInt" aritiesMap
              mapRustRepr = "std::rc::Rc<" <> mapPrefix <> "Map>"
              isMapAcc = accTyStr == mapRustRepr
              bodyMapCall = if not isRight && isMapAcc && hasMapAdt then
                case stripCodegenWrappers body of
                  NeutralExpr (App bFn bArgs) -> MapIntrinsics.matchMapIntrinsicCall currentMod reuseContext.localOrdKinds true true bFn (NonEmptyArray.toArray bArgs)
                  NeutralExpr (UncurriedApp bFn bArgs) -> MapIntrinsics.matchMapIntrinsicCall currentMod reuseContext.localOrdKinds true true bFn bArgs
                  _ -> Nothing
                else Nothing
              foldCtx =
                { emitExpr, renames, valueEnums, currentMod, allZeroArity, reuseContext, aritiesMap, globalClassFields, bound, alive
                , isRight, fExpr, init, arr, boxToWithAlive, accTy, elTy, accTyStr, initCode, arrCode, body
                , accParam, elParam, borrowStrEl, borrowAdtTy, borrowScalarSliceMethod, borrowRecordEl, cleanedReuse, stepReuseContext
                , loopBound, loopAlive, bindAcc, mkStepBody, mkBoxedIter, boxedBindEl, sliceBindEl, refOwnedBindEl, strSliceBindEl, strOwnedBindEl
                , intBindEl, numBindEl, mapPrefix, tupleRust, hasMapAdt, mapRustRepr, isMapAcc, bodyMapCall
                }
            in firstLazyOr
              [ \_ -> tryEmitFoldHistogram foldCtx
              , \_ -> tryEmitFoldMapToArray foldCtx
              , \_ -> tryEmitFoldStrStream foldCtx
              , \_ -> tryEmitFoldStrConcat foldCtx
              , \_ -> tryEmitFoldMapBatch foldCtx
              , \_ -> tryEmitFoldCompose foldCtx
              , \_ -> if not isRight && isHeavyFlatIntRecRangeFold valueEnums currentMod aritiesMap globalClassFields cleanedReuse renames bound loopBound accParam elParam accTy arr body then Nothing else tryEmitFoldScalarRecAcc foldCtx
              , \_ -> tryEmitFoldVirtualProd foldCtx
              , \_ -> if isRight then Nothing else tryEmitFoldUnboxedRecState emitExpr renames valueEnums currentMod allZeroArity reuseContext aritiesMap globalClassFields bound alive accParam elParam elTy init arr body
              ]
              (\_ -> emitFoldFallback foldCtx mkIntIter)
      in boxUnbox renames valueEnums globalClassFields currentMod appTy accTy loopCode
    Nothing -> "unimplemented!()"

emitFoldFallback :: FoldCtx -> (String -> String) -> String
emitFoldFallback fc mkIntIter =
  let
    { emitExpr, renames, valueEnums, currentMod, allZeroArity, reuseContext, aritiesMap, globalClassFields, bound, isRight, init, accTy, elTy, accTyStr, initCode, arrCode, body, accParam, elParam, stepReuseContext, loopBound, loopAlive, bindAcc, mkStepBody, mkBoxedIter, boxedBindEl, intBindEl, numBindEl } = fc
    arenaBufStepMb = tryEmitArenaRegionWithBuf (Just "__purust_arena_buf") emitExpr renames valueEnums currentMod allZeroArity stepReuseContext Nothing aritiesMap globalClassFields loopBound loopAlive body
    arenaBufDecl = fromMaybe "" (map _.bufDecl arenaBufStepMb)
    stepBody = case arenaBufStepMb of
      Just ab ->
        let actual = inferTypeExpr currentMod aritiesMap globalClassFields loopBound body
        in boxUnbox renames valueEnums globalClassFields currentMod accTy actual ab.code
      Nothing -> mkStepBody unit
    boxedIter = mkBoxedIter stepBody
    intIter = mkIntIter stepBody
  in
  let maybeLatchPfx = if currentMod == "Data_Maybe" then "crate::" else "Purs_Data_Maybe::"
      isNothingExpr e = case stripCodegenWrappers e of
        NeutralExpr (CtorSaturated (Qualified mbM _) _ _ (Ident cn) []) ->
          (mbM == Just (ModuleName "Data.Maybe") || (isNothing mbM && currentMod == "Data_Maybe")) && sanitizeIdent cn == "Nothing"
        NeutralExpr (Var (Qualified mbM (Ident cn))) ->
          (mbM == Just (ModuleName "Data.Maybe") || (isNothing mbM && currentMod == "Data_Maybe")) && sanitizeIdent cn == "Nothing"
        _ -> false
      matchJustPayload e = case stripCodegenWrappers e of
        NeutralExpr (CtorSaturated (Qualified mbM _) _ _ (Ident cn) [ Tuple _ p ])
          | (mbM == Just (ModuleName "Data.Maybe") || (isNothing mbM && currentMod == "Data_Maybe")) && sanitizeIdent cn == "Just" -> Just p
        NeutralExpr (App fn as)
          | directCallName currentMod fn == Just "Data_Maybe_Just", [ p ] <- NonEmptyArray.toArray as -> Just p
        _ -> Nothing
      onlyIntUse v = goO
        where
        goO e@(NeutralExpr syn') = case syn' of
          Typed _ inner -> goO inner
          Syn.TypeApp inner _ -> goO inner
          PrimOp (Op2 (OpIntOrd _) a b) -> (localVarName a == Just v || goO a) && (localVarName b == Just v || goO b)
          PrimOp (Op2 (OpIntNum _) a b) -> (localVarName a == Just v || goO a) && (localVarName b == Just v || goO b)
          PrimOp (Op2 OpIntBitAnd a b) -> (localVarName a == Just v || goO a) && (localVarName b == Just v || goO b)
          PrimOp (Op2 OpIntBitOr a b) -> (localVarName a == Just v || goO a) && (localVarName b == Just v || goO b)
          PrimOp (Op2 OpIntBitXor a b) -> (localVarName a == Just v || goO a) && (localVarName b == Just v || goO b)
          PrimOp (Op2 OpIntBitShiftLeft a b) -> (localVarName a == Just v || goO a) && (localVarName b == Just v || goO b)
          PrimOp (Op2 OpIntBitShiftRight a b) -> (localVarName a == Just v || goO a) && (localVarName b == Just v || goO b)
          PrimOp (Op2 OpIntBitZeroFillShiftRight a b) -> (localVarName a == Just v || goO a) && (localVarName b == Just v || goO b)
          PrimOp (Op1 OpIntNegate a) -> localVarName a == Just v || goO a
          PrimOp (Op1 OpIntBitNot a) -> localVarName a == Just v || goO a
          Local mbId lvl ->
            (case mbId of
              Just (Ident n) -> sanitizeIdent n
              Nothing -> "lvl_" <> show (unwrap lvl)) /= v
          _ -> Array.all goO (exprChildren e)
      uncondIntUse v = goU
        where
        goU e = case stripCodegenWrappers e of
          NeutralExpr (PrimOp (Op2 (OpIntOrd _) a b)) -> localVarName a == Just v || localVarName b == Just v || goU a || goU b
          NeutralExpr (PrimOp (Op2 (OpIntNum _) a b)) -> localVarName a == Just v || localVarName b == Just v || goU a || goU b
          NeutralExpr (PrimOp (Op2 OpIntBitAnd a b)) -> localVarName a == Just v || localVarName b == Just v || goU a || goU b
          NeutralExpr (PrimOp (Op2 OpIntBitOr a b)) -> localVarName a == Just v || localVarName b == Just v || goU a || goU b
          NeutralExpr (PrimOp (Op2 OpIntBitXor a b)) -> localVarName a == Just v || localVarName b == Just v || goU a || goU b
          NeutralExpr (PrimOp (Op2 OpIntBitShiftLeft a b)) -> localVarName a == Just v || localVarName b == Just v || goU a || goU b
          NeutralExpr (PrimOp (Op2 OpIntBitShiftRight a b)) -> localVarName a == Just v || localVarName b == Just v || goU a || goU b
          NeutralExpr (PrimOp (Op2 OpIntBitZeroFillShiftRight a b)) -> localVarName a == Just v || localVarName b == Just v || goU a || goU b
          NeutralExpr (PrimOp (Op1 OpIntNegate a)) -> localVarName a == Just v || goU a
          NeutralExpr (PrimOp (Op1 OpIntBitNot a)) -> localVarName a == Just v || goU a
          NeutralExpr (PrimOp (Op1 OpBooleanNot a)) -> goU a
          NeutralExpr (PrimOp (Op2 OpBooleanAnd a _)) -> goU a
          NeutralExpr (PrimOp (Op2 OpBooleanOr a _)) -> goU a
          NeutralExpr (Branch bs _) -> case NonEmptyArray.head bs of
            Pair c _ -> goU c
          NeutralExpr (Let _ _ val b) -> goU val || goU b
          _ -> false
      hoistableIntVarsFor primaryExpr allExprs =
        let bndSet = Array.foldl (\s e -> Set.union s (boundNames e)) Set.empty allExprs
            fvSet = Array.foldl (\s e -> Set.union s (freeVariables e)) Set.empty allExprs
        in Array.filter (\v ->
             v /= "_"
               && v /= elParam
               && v /= accParam
               && not (Set.member v bndSet)
               && not (Set.member v stepReuseContext.borrowedAdtVars)
               && not (Set.member v stepReuseContext.borrowedRcAdtVars)
               && not (Set.member v stepReuseContext.borrowedStrVars)
               && not (Map.member v stepReuseContext.unboxedVars)
               && not (Map.member v stepReuseContext.linearLoopMaps)
               && not (Map.member v stepReuseContext.stackListParams)
               && not (Map.member v stepReuseContext.twoListQueues)
               && not (Map.member v stepReuseContext.flatMapVars)
               && (case Map.lookup v loopBound of
                     Just ty -> codegenExprTypeWithValueEnums valueEnums currentMod false ty == "crate::UnknownType"
                     Nothing -> false)
               && uncondIntUse v primaryExpr
               && Array.all (onlyIntUse v) allExprs
           ) (Array.fromFoldable fvSet)
      maybeLatchMb =
        if accParam /= "_"
           && Map.member "Data_Maybe_Just" aritiesMap
           && Map.member "Data_Maybe_Nothing" aritiesMap
           && accTyStr == ("std::rc::Rc<" <> maybeLatchPfx <> "Maybe>")
           && isNothingExpr init
        then case stripCodegenWrappers body of
          NeutralExpr (Branch bs def)
            | localVarName def == Just accParam
            , [ Pair c1 a1 ] <- NonEmptyArray.toArray bs ->
                case stripCodegenWrappers c1 of
                  NeutralExpr (PrimOp (Op2 OpBooleanAnd t1 pred))
                    | isMaybeTagTest "Nothing" accParam t1
                    , Just payload <- matchJustPayload a1
                    , not (Set.member accParam (freeVariables pred))
                    , not (Set.member accParam (freeVariables payload)) ->
                        Just { pred, payload }
                  _ | isMaybeTagTest "Nothing" accParam c1 ->
                      case stripCodegenWrappers a1 of
                        NeutralExpr (Branch bs2 def2)
                          | localVarName def2 == Just accParam
                          , [ Pair pred a2 ] <- NonEmptyArray.toArray bs2
                          , Just payload <- matchJustPayload a2
                          , not (Set.member accParam (freeVariables pred))
                          , not (Set.member accParam (freeVariables payload)) ->
                              Just { pred, payload }
                        _ -> Nothing
                  _ -> Nothing
          _ -> Nothing
        else Nothing
  in case maybeLatchMb of
    Just latch ->
      let hoistedInts = hoistableIntVarsFor latch.pred [ latch.pred, latch.payload ]
          hoistDecls = foldMap (\v -> "                let mut " <> v <> ": i64 = (" <> v <> ").unwrap_int();\n") hoistedInts
          latchBound = Array.foldl (\m v -> Map.insert v Int m) loopBound hoistedInts
          latchReuse = stepReuseContext { borrowedRefValVars = Array.foldl (\s v -> Set.delete v s) stepReuseContext.borrowedRefValVars hoistedInts }
          predAlive = Set.union loopAlive (freeVariables latch.payload)
          predRaw = emitExpr renames valueEnums currentMod allZeroArity latchReuse Nothing aritiesMap globalClassFields latchBound predAlive false latch.pred
          predTy = inferTypeExpr currentMod aritiesMap globalClassFields latchBound latch.pred
          predCode = boxUnbox renames valueEnums globalClassFields currentMod Boolean predTy predRaw
          payTy = inferTypeExpr currentMod aritiesMap globalClassFields latchBound latch.payload
          payIsInt = unwrapType payTy == Int
          payRaw = emitExpr renames valueEnums currentMod allZeroArity latchReuse Nothing aritiesMap globalClassFields latchBound loopAlive false latch.payload
          payCode = if payIsInt
                    then boxUnbox renames valueEnums globalClassFields currentMod Int payTy payRaw
                    else boxUnbox renames valueEnums globalClassFields currentMod Any payTy payRaw
          optRustTy = if payIsInt then "i64" else "crate::UnknownType"
          justWrap = if payIsInt
                     then "std::rc::Rc::new(" <> maybeLatchPfx <> "Maybe::Just(crate::mk_int(__fv)))"
                     else "std::rc::Rc::new(" <> maybeLatchPfx <> "Maybe::Just(__fv))"
          nothingExpr = maybeLatchPfx <> "Maybe::__purust_ctor_Nothing()"
          wrapOpt = "    match __fl_found {\n        std::option::Option::Some(__fv) => " <> justWrap <> ",\n        std::option::Option::None => " <> nothingExpr <> ",\n    }\n"
          latchBoxedLoop =
            if isRight then
              "        let __fl_len = __fl_arr.array_len();\n" <>
              "        if __fl_len > 0 {\n" <> hoistDecls <>
              "            for __fl_i in (0..__fl_len).rev() {\n" <>
              "                let __fl_el = __fl_arr.array_get(__fl_i);\n" <> boxedBindEl <>
              "                if " <> predCode <> " { __fl_found = std::option::Option::Some(" <> payCode <> "); break; }\n" <>
              "            }\n" <>
              "        }"
            else
              "        if __fl_arr.array_len() > 0 {\n" <> hoistDecls <>
              "            for __fl_el in __fl_arr.array_iter() {\n" <> boxedBindEl <>
              "                if " <> predCode <> " { __fl_found = std::option::Option::Some(" <> payCode <> "); break; }\n" <>
              "            }\n" <>
              "        }"
      in if unwrapType elTy == Int then
           let iterExpr = if isRight then "__fl_ints.iter().rev()" else "__fl_ints.iter()"
           in "{\n    let mut __fl_found: std::option::Option<" <> optRustTy <> "> = std::option::Option::None;\n    let __fl_arr = " <> arrCode <> ";\n" <>
              "    match purust_core::IntItemsRef::from(&__fl_arr) {\n" <>
              "        purust_core::IntItemsRef::Ints32(__fl_ints) => {\n" <>
              "            if !__fl_ints.is_empty() {\n" <> hoistDecls <>
              "                for &__fl_el32 in " <> iterExpr <> " {\n                    let __fl_el: i64 = __fl_el32 as i64;\n" <> intBindEl <>
              "                    if " <> predCode <> " { __fl_found = std::option::Option::Some(" <> payCode <> "); break; }\n" <>
              "                }\n" <>
              "            }\n" <>
              "        }\n" <>
              "        purust_core::IntItemsRef::Ints(__fl_ints) => {\n" <>
              "            if !__fl_ints.is_empty() {\n" <> hoistDecls <>
              "                for &__fl_el in " <> iterExpr <> " {\n" <> intBindEl <>
              "                    if " <> predCode <> " { __fl_found = std::option::Option::Some(" <> payCode <> "); break; }\n" <>
              "                }\n" <>
              "            }\n" <>
              "        }\n" <>
              "        _ => {\n" <> latchBoxedLoop <> "\n        }\n" <>
              "    }\n" <> wrapOpt <> "}"
         else if unwrapType elTy == Number then
           let iterExpr = if isRight then "__fl_nums.iter().rev()" else "__fl_nums.iter()"
           in "{\n    let mut __fl_found: std::option::Option<" <> optRustTy <> "> = std::option::Option::None;\n    let __fl_arr = " <> arrCode <> ";\n" <>
              "    match purust_core::IntItemsRef::from(&__fl_arr) {\n" <>
              "        purust_core::IntItemsRef::Numbers(__fl_nums) => {\n" <>
              "            if !__fl_nums.is_empty() {\n" <> hoistDecls <>
              "                for &__fl_el in " <> iterExpr <> " {\n" <> numBindEl <>
              "                    if " <> predCode <> " { __fl_found = std::option::Option::Some(" <> payCode <> "); break; }\n" <>
              "                }\n" <>
              "            }\n" <>
              "        }\n" <>
              "        _ => {\n" <> latchBoxedLoop <> "\n        }\n" <>
              "    }\n" <> wrapOpt <> "}"
         else if isFloat32Type elTy then
           let iterExpr = if isRight then "__fl_f32s.iter().rev()" else "__fl_f32s.iter()"
               f32BindEl = if elParam /= "_" then "            let mut " <> elParam <> ": f32 = __fl_el;\n" else ""
           in "{\n    let mut __fl_found: std::option::Option<" <> optRustTy <> "> = std::option::Option::None;\n    let __fl_arr = " <> arrCode <> ";\n" <>
              "    let __fl_f32_sl: std::option::Option<&[f32]> = match purust_core::IntItemsRef::from(&__fl_arr) {\n" <>
              "        purust_core::IntItemsRef::Float32s(__fl_v) => std::option::Option::Some(__fl_v.as_slice()),\n" <>
              "        purust_core::IntItemsRef::Native(__fl_na) => __fl_na.lazy_f32_slice(),\n" <>
              "        _ => std::option::Option::None,\n    };\n" <>
              "    if let std::option::Option::Some(__fl_f32s) = __fl_f32_sl {\n" <>
              "        if !__fl_f32s.is_empty() {\n" <> hoistDecls <>
              "            for &__fl_el in " <> iterExpr <> " {\n" <> f32BindEl <>
              "                if " <> predCode <> " { __fl_found = std::option::Option::Some(" <> payCode <> "); break; }\n" <>
              "            }\n        }\n" <>
              "    } else {\n" <> latchBoxedLoop <> "\n    }\n" <> wrapOpt <> "}"
         else
           "{\n    let mut __fl_found: std::option::Option<" <> optRustTy <> "> = std::option::Option::None;\n    let __fl_arr = " <> arrCode <> ";\n" <>
           latchBoxedLoop <> "\n" <> wrapOpt <> "}"
    Nothing ->
      let hoistedInts = hoistableIntVarsFor body [ body ]
          bodyBound = boundNames body
          hoistedFo =
            if not (Map.isEmpty reuseContext.hoistedForeignObjVars) then Nothing
            else
              let collectFo e@(NeutralExpr syn') = case stripCodegenWrappers e of
                    NeutralExpr (Abs _ _) -> Nothing
                    NeutralExpr (UncurriedAbs _ _) -> Nothing
                    NeutralExpr (UncurriedEffectAbs _ _) -> Nothing
                    NeutralExpr (EffectDefer _) -> Nothing
                    NeutralExpr (EffectBind _ _ _ _) -> Nothing
                    NeutralExpr (LetRec _ _ _) -> Nothing
                    NeutralExpr (UncurriedEffectApp _ _) -> Nothing
                    inner | Just (OptForeignObjectLookup kExpr oExpr) <- matchFusedOptCall currentMod inner ->
                      case localVarName oExpr of
                        Just oNm
                          | oNm /= accParam && oNm /= elParam
                          , Map.member oNm bound
                          , not (Map.member oNm reuseContext.flatMapVars)
                          , not (Set.member oNm bodyBound)
                          , not (Set.member oNm reuseContext.borrowedRefValVars)
                          , not (Set.member oNm (freeVariables kExpr)) ->
                              map (Set.insert oNm) (collectFo kExpr)
                        _ -> Nothing
                    NeutralExpr (App _ _) -> Nothing
                    NeutralExpr (UncurriedApp _ _) -> Nothing
                    _ -> map (Array.foldl Set.union Set.empty) (traverse collectFo (exprChildren (NeutralExpr syn')))
                  onlyFoLookupUse targetVar = goFo
                    where
                    goFo e = case stripCodegenWrappers e of
                      inner | Just (OptForeignObjectLookup kExpr oExpr) <- matchFusedOptCall currentMod inner
                            , localVarName oExpr == Just targetVar -> goFo kExpr
                      NeutralExpr (Local mbId lvl) ->
                        (case mbId of
                          Just (Ident n) -> sanitizeIdent n
                          Nothing -> "lvl_" <> show (unwrap lvl)) /= targetVar
                      _ -> Array.all goFo (exprChildren e)
              in case collectFo body of
                Just foSet | [ foVar ] <- Array.fromFoldable foSet
                           , onlyFoLookupUse foVar body ->
                  let objTypeName = if currentMod == "Foreign_Object" then "crate::Object" else "Purs_Foreign_Object::Object"
                      objRepr = "std::rc::Rc<" <> objTypeName <> ">"
                      foRepr = codegenExprTypeWithValueEnums valueEnums currentMod false (fromMaybe Any (Map.lookup foVar bound))
                  in if foRepr == objRepr then
                       Just { foVar, guardDecl: "            let __fo_guard = (" <> foVar <> ").lock_indexed();\n            let __fo_ref: &purust_core::RecordFields = &*__fo_guard;\n" }
                     else if foRepr == "crate::UnknownType" || foRepr == "purust_core::Value" then
                       Just { foVar, guardDecl: "            let __fo_guard = (" <> foVar <> ").unwrap_class::<" <> objRepr <> ">().lock_indexed();\n            let __fo_ref: &purust_core::RecordFields = &*__fo_guard;\n" }
                     else Nothing
                _ -> Nothing
          hoistDecls =
            foldMap (\v -> "            let mut " <> v <> ": i64 = (" <> v <> ").unwrap_int();\n") hoistedInts
              <> maybe "" _.guardDecl hoistedFo
          hasHoist = not (Array.null hoistedInts) || isJust hoistedFo
          foldBound = Array.foldl (\m v -> Map.insert v Int m) loopBound hoistedInts
          foldReuse = stepReuseContext
            { borrowedRefValVars = Array.foldl (\s v -> Set.delete v s) stepReuseContext.borrowedRefValVars hoistedInts
            , hoistedForeignObjVars = case hoistedFo of
                Just hf -> Map.singleton hf.foVar "__fo_ref"
                Nothing -> stepReuseContext.hoistedForeignObjVars
            }
          effStepBody =
            if not hasHoist then stepBody
            else
              let raw = case tryEmitArenaRegionWithBuf (Just "__purust_arena_buf") emitExpr renames valueEnums currentMod allZeroArity foldReuse Nothing aritiesMap globalClassFields foldBound loopAlive body of
                    Just ab -> ab.code
                    Nothing -> emitExpr renames valueEnums currentMod allZeroArity foldReuse Nothing aritiesMap globalClassFields foldBound loopAlive false body
                  ty = inferTypeExpr currentMod aritiesMap globalClassFields foldBound body
              in boxUnbox renames valueEnums globalClassFields currentMod accTy ty raw
          effIntIter =
            if not hasHoist then intIter
            else
              let iterExpr = if isRight then "__fl_ints.iter().rev()" else "__fl_ints.iter()"
              in "        if !__fl_ints.is_empty() {\n" <> hoistDecls <> "            for &__fl_el in " <> iterExpr <> " {\n" <> bindAcc <> intBindEl <> "                __fl_acc = " <> effStepBody <> ";\n            }\n        }"
          effBoxedIter =
            if not hasHoist then boxedIter
            else
              "        if __fl_arr.array_len() > 0 {\n" <> hoistDecls <> mkBoxedIter effStepBody <> "\n        }"
          foldParMb =
            if not isRight && unwrapType accTy == Int && isNothing arenaBufStepMb && isNothing hoistedFo then
              matchAssocIntFold currentMod accParam body >>= \m ->
                map (\capPlan -> { op: m.op, elemExpr: m.elemExpr, capPlan, plan: capPlan.plan }) (analyzeParBodyWithCaps valueEnums currentMod reuseContext bound [ elParam ] ParFold m.elemExpr)
            else Nothing
          emitParFoldElem capPlan elemExpr =
            let pReuse = applyParSliceCaps capPlan.sliceCaps (enterClosureScope [ accParam, elParam ] reuseContext)
                pAlive = Set.union loopAlive (Set.delete elParam (freeVariables elemExpr))
                pRaw = emitExpr renames valueEnums currentMod allZeroArity pReuse Nothing aritiesMap globalClassFields loopBound pAlive false elemExpr
                pTy = inferTypeExpr currentMod aritiesMap globalClassFields loopBound elemExpr
            in "(" <> boxUnbox renames valueEnums globalClassFields currentMod Int pTy pRaw <> ") as i32"
      in if unwrapType elTy == Int then
        let i32FoldVars =
              if isNothing arenaBufStepMb && unwrapType accTy == Int && accParam /= "_" && not (bodyTooLargeOrNestedForInt32 body) && bodyUsesInt32Ops currentMod body then
                let shadowed = boundNames body
                    unsafe = unsafeInt32Vars currentMod "" body
                    safeVar v = v /= "_" && not (Set.member v shadowed) && not (Set.member v unsafe)
                in if safeVar accParam then
                     let s0 = Set.singleton accParam
                     in if isNativeInt32Expr s0 body then s0 else Set.empty
                   else Set.empty
              else Set.empty
            int32IterRaw =
              let iterExpr = if isRight then "__fl_ints.iter().rev()" else "__fl_ints.iter()"
              in if not hasHoist then
                   "        for &__fl_el32 in " <> iterExpr <> " {\n            let __fl_el: i64 = __fl_el32 as i64;\n" <> bindAcc <> intBindEl <> "            __fl_acc = " <> stepBody <> ";\n        }"
                 else
                   "        if !__fl_ints.is_empty() {\n" <> hoistDecls <> "            for &__fl_el32 in " <> iterExpr <> " {\n                let __fl_el: i64 = __fl_el32 as i64;\n" <> bindAcc <> intBindEl <> "                __fl_acc = " <> effStepBody <> ";\n            }\n        }"
            int32IterFinal =
              if Set.isEmpty i32FoldVars then int32IterRaw
              else
                let shadowed = boundNames body
                    unsafe = unsafeInt32Vars currentMod "" body
                    elIsI32 = elParam /= "_" && not (Set.member elParam shadowed) && not (Set.member elParam unsafe)
                    i32Vars32 = if elIsI32 then Set.insert elParam i32FoldVars else i32FoldVars
                    i32LoopCtx = Just { name: "", params: [], view: Nothing, tco: false, impl: Nothing, captures: [], int32Vars: i32Vars32 }
                    stepBodyI32 = emitInt32Expr emitExpr renames valueEnums currentMod allZeroArity foldReuse i32LoopCtx aritiesMap globalClassFields foldBound loopAlive body
                    bindAccI32 = "                let mut " <> accParam <> ": i32 = __fl_acc_i32;\n"
                    bindElI32 = if elParam == "_" then "" else if elIsI32 then "                let mut " <> elParam <> ": i32 = __fl_el32;\n" else "                let mut " <> elParam <> ": i64 = __fl_el32 as i64;\n"
                    iterExpr = if isRight then "__fl_ints.iter().rev()" else "__fl_ints.iter()"
                in "        if !__fl_ints.is_empty() && ((__fl_acc as i32) as i64) == __fl_acc {\n" <> hoistDecls <>
                   "            let mut __fl_acc_i32: i32 = __fl_acc as i32;\n" <>
                   "            for &__fl_el32 in " <> iterExpr <> " {\n" <>
                   bindAccI32 <> bindElI32 <>
                   "                __fl_acc_i32 = " <> stepBodyI32 <> ";\n" <>
                   "            }\n" <>
                   "            __fl_acc = __fl_acc_i32 as i64;\n" <>
                   "        } else {\n" <> int32IterRaw <> "\n        }"
            intIterFinal =
              if Set.isEmpty i32FoldVars then effIntIter
              else
                let i32LoopCtx = Just { name: "", params: [], view: Nothing, tco: false, impl: Nothing, captures: [], int32Vars: i32FoldVars }
                    stepBodyI32 = emitInt32Expr emitExpr renames valueEnums currentMod allZeroArity foldReuse i32LoopCtx aritiesMap globalClassFields foldBound loopAlive body
                    bindAccI32 = "                let mut " <> accParam <> ": i32 = __fl_acc_i32;\n"
                    iterExpr = if isRight then "__fl_ints.iter().rev()" else "__fl_ints.iter()"
                in "        if !__fl_ints.is_empty() && ((__fl_acc as i32) as i64) == __fl_acc {\n" <> hoistDecls <>
                   "            let mut __fl_acc_i32: i32 = __fl_acc as i32;\n" <>
                   "            for &__fl_el in " <> iterExpr <> " {\n" <>
                   bindAccI32 <> intBindEl <>
                   "                __fl_acc_i32 = " <> stepBodyI32 <> ";\n" <>
                   "            }\n" <>
                   "            __fl_acc = __fl_acc_i32 as i64;\n" <>
                   "        } else {\n" <> effIntIter <> "\n        }"
            { armI32, armI64, armNa, gpuMinMb } = case foldParMb of
              Just fp ->
                let pCode = emitParFoldElem fp.capPlan fp.elemExpr
                    cpuI32 = wrapParSliceCaptures fp.capPlan.sliceCaps (wrapParFoldSlice fp.plan fp.op "__fl_ints" "_, &__fl_el32" ("                let __fl_el: i64 = __fl_el32 as i64;\n" <> intBindEl <> "                " <> pCode) int32IterFinal) int32IterFinal
                    gpuMb = if Array.null fp.capPlan.sliceCaps then tryPlanGpuFoldSlice currentMod aritiesMap reuseContext bound fp.plan fp.op false "_" elParam Int fp.elemExpr else Nothing
                    armNaCode = case gpuMb of
                      Just g -> "        purust_core::IntItemsRef::Native(__fl_na) => {\n" <> wrapGpuResidentFoldI32Native g fp.op "__fl_na" effBoxedIter <> "\n        }\n"
                      Nothing ->
                        if localVarName fp.elemExpr == Just elParam then
                          "        purust_core::IntItemsRef::Native(__fl_na) => {\n" <> wrapLazyFoldI32Native fp.op "__fl_na" effBoxedIter <> "\n        }\n"
                        else ""
                in { armI32: maybe cpuI32 (\g -> wrapGpu3TierFoldI32Slice g fp.op "__fl_ints" cpuI32) gpuMb
                   , armI64: wrapParSliceCaptures fp.capPlan.sliceCaps (wrapParFoldSlice fp.plan fp.op "__fl_ints" "_, &__fl_el" (intBindEl <> "                " <> pCode) intIterFinal) intIterFinal
                   , armNa: armNaCode
                   , gpuMinMb: map _.minLen gpuMb
                   }
              Nothing -> { armI32: int32IterFinal, armI64: intIterFinal, armNa: "", gpuMinMb: Nothing }
            byteIterFinal =
              if Set.isEmpty i32FoldVars then int32IterRaw
              else
                let shadowed = boundNames body
                    unsafe = unsafeInt32Vars currentMod "" body
                    elIsI32 = elParam /= "_" && not (Set.member elParam shadowed) && not (Set.member elParam unsafe)
                    i32Vars32 = if elIsI32 then Set.insert elParam i32FoldVars else i32FoldVars
                    i32LoopCtx = Just { name: "", params: [], view: Nothing, tco: false, impl: Nothing, captures: [], int32Vars: i32Vars32 }
                    stepBodyI32 = emitInt32Expr emitExpr renames valueEnums currentMod allZeroArity foldReuse i32LoopCtx aritiesMap globalClassFields foldBound loopAlive body
                    bindAccI32 = "                let mut " <> accParam <> ": i32 = __fl_acc_i32;\n"
                    bindElI32 = if elParam == "_" then "" else if elIsI32 then "                let mut " <> elParam <> ": i32 = __fl_el32 as i32;\n" else "                let mut " <> elParam <> ": i64 = __fl_el32 as i64;\n"
                    iterExpr = if isRight then "__fl_ints.iter().rev()" else "__fl_ints.iter()"
                in "        if !__fl_ints.is_empty() && ((__fl_acc as i32) as i64) == __fl_acc {\n" <> hoistDecls <>
                   "            let mut __fl_acc_i32: i32 = __fl_acc as i32;\n" <>
                   "            for &__fl_el32 in " <> iterExpr <> " {\n" <>
                   bindAccI32 <> bindElI32 <>
                   "                __fl_acc_i32 = " <> stepBodyI32 <> ";\n" <>
                   "            }\n" <>
                   "            __fl_acc = __fl_acc_i32 as i64;\n" <>
                   "        } else {\n" <> int32IterRaw <> "\n        }"
        in explainFoldSite valueEnums currentMod reuseContext bound isRight accTy elTy [ accParam, elParam ] body (map _.plan foldParMb) gpuMinMb $
           "{\n    let mut __fl_acc: " <> accTyStr <> " = " <> initCode <> ";\n    let __fl_arr = " <> arrCode <> ";\n" <> arenaBufDecl <>
           "    match purust_core::IntItemsRef::from(&__fl_arr) {\n" <>
           "        purust_core::IntItemsRef::Bytes(__fl_ints) => {\n" <> byteIterFinal <> "\n        }\n" <>
           "        purust_core::IntItemsRef::Ints32(__fl_ints) => {\n" <> armI32 <> "\n        }\n" <>
           "        purust_core::IntItemsRef::Ints(__fl_ints) => {\n" <> armI64 <> "\n        }\n" <>
           armNa <>
           "        _ => {\n" <> effBoxedIter <> "\n        }\n    }\n    __fl_acc\n}"
      else if unwrapType elTy == Number then
        let numIterExpr = if isRight then "__fl_nums.iter().rev()" else "__fl_nums.iter()"
            numFoldIter =
              if not hasHoist then
                "        for &__fl_el in " <> numIterExpr <> " {\n" <> bindAcc <> numBindEl <> "            __fl_acc = " <> stepBody <> ";\n        }"
              else
                "        if !__fl_nums.is_empty() {\n" <> hoistDecls <> "            for &__fl_el in " <> numIterExpr <> " {\n" <> bindAcc <> numBindEl <> "                __fl_acc = " <> effStepBody <> ";\n            }\n        }"
            armNum = case foldParMb of
              Just fp ->
                let pCode = emitParFoldElem fp.capPlan fp.elemExpr
                in wrapParSliceCaptures fp.capPlan.sliceCaps (wrapParFoldSlice fp.plan fp.op "__fl_nums" "_, &__fl_el" (numBindEl <> "                " <> pCode) numFoldIter) numFoldIter
              Nothing -> numFoldIter
        in explainFoldSite valueEnums currentMod reuseContext bound isRight accTy elTy [ accParam, elParam ] body (map _.plan foldParMb) Nothing $
           "{\n    let mut __fl_acc: " <> accTyStr <> " = " <> initCode <> ";\n    let __fl_arr = " <> arrCode <> ";\n" <> arenaBufDecl <>
           "    match purust_core::IntItemsRef::from(&__fl_arr) {\n" <>
           "        purust_core::IntItemsRef::Numbers(__fl_nums) => {\n" <> armNum <> "\n        }\n" <>
           "        _ => {\n" <> effBoxedIter <> "\n        }\n    }\n    __fl_acc\n}"
      else if isFloat32Type elTy then
        let f32IterExpr = if isRight then "__fl_f32s.iter().rev()" else "__fl_f32s.iter()"
            f32BindEl = if elParam /= "_" then "            let mut " <> elParam <> ": f32 = __fl_el;\n" else ""
            f32FoldIter =
              if not hasHoist then
                "        for &__fl_el in " <> f32IterExpr <> " {\n" <> bindAcc <> f32BindEl <> "            __fl_acc = " <> stepBody <> ";\n        }"
              else
                "        if !__fl_f32s.is_empty() {\n" <> hoistDecls <> "            for &__fl_el in " <> f32IterExpr <> " {\n" <> bindAcc <> f32BindEl <> "                __fl_acc = " <> effStepBody <> ";\n            }\n        }"
            armF32 = case foldParMb of
              Just fp ->
                let pCode = emitParFoldElem fp.capPlan fp.elemExpr
                in wrapParSliceCaptures fp.capPlan.sliceCaps (wrapParFoldSlice fp.plan fp.op "__fl_f32s" "_, &__fl_el" (f32BindEl <> "                " <> pCode) f32FoldIter) f32FoldIter
              Nothing -> f32FoldIter
        in explainFoldSite valueEnums currentMod reuseContext bound isRight accTy elTy [ accParam, elParam ] body (map _.plan foldParMb) Nothing $
           "{\n    let mut __fl_acc: " <> accTyStr <> " = " <> initCode <> ";\n    let __fl_arr = " <> arrCode <> ";\n" <> arenaBufDecl <>
           "    let __fl_f32_sl: std::option::Option<&[f32]> = match purust_core::IntItemsRef::from(&__fl_arr) {\n" <>
           "        purust_core::IntItemsRef::Float32s(__fl_v) => std::option::Option::Some(__fl_v.as_slice()),\n" <>
           "        purust_core::IntItemsRef::Native(__fl_na) => __fl_na.lazy_f32_slice(),\n" <>
           "        _ => std::option::Option::None,\n    };\n" <>
           "    if let std::option::Option::Some(__fl_f32s) = __fl_f32_sl {\n" <> armF32 <> "\n    } else {\n" <> effBoxedIter <> "\n    }\n    __fl_acc\n}"
      else
        let boxIterFinal = case foldParMb of
              Just fp | reuseContext.threadedMode ->
                let pCode = emitParFoldElem fp.capPlan fp.elemExpr
                    boxElBind = if elParam /= "_" then "                let mut " <> elParam <> " = " <> boxUnbox renames valueEnums globalClassFields currentMod elTy Any "__fl_ref.clone()" <> ";\n" else ""
                in "    if let std::option::Option::Some(__fl_sl) = __fl_arr.boxed_array_slice_now() {\n"
                   <> "        " <> wrapParSliceCaptures fp.capPlan.sliceCaps (wrapParFoldSlice fp.plan fp.op "__fl_sl" "_, __fl_ref" (boxElBind <> "                " <> pCode) effBoxedIter) effBoxedIter <> "\n"
                   <> "    } else {\n" <> effBoxedIter <> "\n    }"
              _ -> effBoxedIter
        in explainFoldSite valueEnums currentMod reuseContext bound isRight accTy elTy [ accParam, elParam ] body (map _.plan foldParMb) Nothing $
           "{\n    let mut __fl_acc: " <> accTyStr <> " = " <> initCode <> ";\n    let __fl_arr = " <> arrCode <> ";\n" <> arenaBufDecl <>
           boxIterFinal <> "\n    __fl_acc\n}"
