-- | Array intrinsic emission (map, filter, foldl/foldr, zip, sort, slice, ST push/poke).
module Purust.CodeGen.ArrayEmit
  ( emitArrayIntrinsic
  ) where

import Prelude
import PureScript.Backend.Optimizer.Syntax (BackendSyntax(..), BackendAccessor(..), BackendOperator(..), BackendOperator1(..), BackendOperator2(..), BackendOperatorNum(..), BackendOperatorOrd(..), Pair(..), Level(..))
import PureScript.Backend.Optimizer.Syntax as Syn
import PureScript.Backend.Optimizer.Semantics (NeutralExpr(..))
import Purust.DataLayout (ValueEnums)
import Purust.MapIntrinsics (KeyOrd(..), MapCall(..))
import Purust.MapIntrinsics as MapIntrinsics
import Purust.Utf16 (rustStrLiteral)
import PureScript.Backend.Optimizer.CoreFn (ExprType(..), Ident(..), Literal(..), ModuleName(..), ProperName(..), Prop(..), Qualified(..))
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
import Data.String.Pattern (Pattern(..), Replacement(..))
import Data.Maybe (Maybe(..), fromMaybe, isJust, isNothing)
import Purust.CodeGen.Types (LinearLoopMapKind(..), ReuseContext, LoopContext, ArrayMonadKind(..), SortOrdKind(..), EqElemKind(..), PayloadGuess(..), ArrayIntrinsic(..), FusedOptCall(..), EmitExprFn)
import Purust.CodeGen.TypeRepr (closedRecordStruct, unwrapType, codegenExprTypeWithValueEnums, boxUnbox, extractAllArgTypes, extractAbsParams, exprChildren, boundNames, stripCodegenWrappers, directCallName, extractDirectAbsParams, arrayIntrinsicCall, localVarName, extractFoldStep2, freeVariables, fieldBase, recordFieldIdent, sanitizeIdent, strVarIsBorrowSafe)
import Purust.CodeGen.IrCore (bodyUsesInt32Ops, unsafeInt32Vars, bodyTooLargeOrNestedForInt32, isNativeInt32Expr, isMaybeTagTest, extractStateValueBody, shouldUseStackStr, inferTypeExpr, matchIntRefRead)
import Purust.CodeGen.IrAnalysis (argLoopContext, stripEffectLambda, mergePayload, evalEffectCode, matchFusedOptCall)
import Purust.CodeGen.IrSimplify (inlineRefModifyCall)
import Purust.CodeGen.ArrayAnalysis (executesInEffectBlock)
import Purust.CodeGen.MapAnalysis (extractMapAlterOpt, inlineFoldStepFn, isLinearStringMapBody, isLinearStringMapRecField, matchTupleMapBatchStep, matchTupleMapBatchPipelineFrom)
import Purust.CodeGen.LoopAnalysis (wrapClosedLoopCell)
import Purust.CodeGen.AbsEmit (emitInt32Expr)
import Purust.CodeGen.PrimEmit (tryEmitStackStrAppend)
import Purust.CodeGen.MapEmit (emitLinearStringMapChain, tryEmitFusedLetLeaf, emitLinearStringMapStandaloneLeaf, emitTupleMapBatchPipeline)

emitArrayIntrinsic ::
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
emitArrayIntrinsic emitExpr renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound alive appTy spec =
  let
    maybePrefix = if currentMod == "Data_Maybe" then "crate::" else "Purs_Data_Maybe::"
    eitherPrefix = if currentMod == "Data_Either" then "crate::" else "Purs_Data_Either::"
    tuplePrefix = if currentMod == "Data_Tuple" then "crate::" else "Purs_Data_Tuple::"
    maybeAdt = ADT "Maybe" [ "Data", "Maybe", "Maybe" ] []
    eitherAdt = ADT "Either" [ "Data", "Either", "Either" ] []
    tupleAdt = ADT "Tuple" [ "Data", "Tuple", "Tuple" ] []
    argLoop = argLoopContext mbLoop
    baseCtx = if isNothing reuseContext.targetArrayPush then reuseContext else reuseContext { targetArrayPush = Nothing }
    boxTo targetTy curBound expr =
      let raw = emitExpr renames valueEnums currentMod allZeroArity baseCtx argLoop aritiesMap globalClassFields curBound alive false expr
      in boxUnbox renames valueEnums globalClassFields currentMod targetTy (inferTypeExpr currentMod aritiesMap globalClassFields curBound expr) raw
    boxToWithAlive targetTy curBound curAlive expr =
      let raw = emitExpr renames valueEnums currentMod allZeroArity baseCtx argLoop aritiesMap globalClassFields curBound curAlive false expr
      in boxUnbox renames valueEnums globalClassFields currentMod targetTy (inferTypeExpr currentMod aritiesMap globalClassFields curBound expr) raw
  in case spec of
    SnocArray { arr, item } ->
      let arrCode = boxToWithAlive Any bound (Set.union alive (freeVariables item)) arr
          itemCode = boxToWithAlive Any bound alive item
      in boxUnbox renames valueEnums globalClassFields currentMod appTy Any ("purust_core::purust_array_snoc(" <> arrCode <> ", " <> itemCode <> ")")
    EnumFromToIntArray lo hi ->
      let loCode = boxToWithAlive Int bound (Set.union alive (freeVariables hi)) lo
          hiCode = boxToWithAlive Int bound alive hi
          code =
            "{\n" <>
            "    let __e_lo: i64 = " <> loCode <> ";\n" <>
            "    let __e_hi: i64 = " <> hiCode <> ";\n" <>
            "    if let (std::result::Result::Ok(__e_lo32), std::result::Result::Ok(__e_hi32)) = (i32::try_from(__e_lo), i32::try_from(__e_hi)) {\n" <>
            "        if __e_lo32 <= __e_hi32 {\n" <>
            "            crate::mk_int32_array((__e_lo32..=__e_hi32).collect())\n" <>
            "        } else {\n" <>
            "            crate::mk_int32_array((__e_hi32..=__e_lo32).rev().collect())\n" <>
            "        }\n" <>
            "    } else if __e_lo <= __e_hi {\n" <>
            "        crate::mk_int_array((__e_lo..=__e_hi).collect())\n" <>
            "    } else {\n" <>
            "        crate::mk_int_array((__e_hi..=__e_lo).rev().collect())\n" <>
            "    }\n" <>
            "}"
      in boxUnbox renames valueEnums globalClassFields currentMod appTy Any code

    UnzipArray xs ->
      let
        isTupleIdentityFn fnExpr =
          directCallName currentMod fnExpr == Just "Data_Tuple_Tuple"
            || case extractDirectAbsParams 2 fnExpr of
                 Just (Tuple [ p0, p1 ] body) -> case stripCodegenWrappers body of
                   NeutralExpr (CtorSaturated _ _ (ProperName "Tuple") (Ident "Tuple") [ Tuple _ e0, Tuple _ e1 ]) ->
                     localVarName e0 == Just p0 && localVarName e1 == Just p1
                   _ -> false
                 _ -> false
        zipTuplePair = case stripCodegenWrappers xs of
          NeutralExpr (App zFn zArgs)
            | directCallName currentMod zFn == Just "Data_Array_zip"
            , [ a, b ] <- NonEmptyArray.toArray zArgs -> Just (Tuple a b)
            | directCallName currentMod zFn == Just "Data_Array_zipWith"
            , [ f, a, b ] <- NonEmptyArray.toArray zArgs
            , isTupleIdentityFn f -> Just (Tuple a b)
          NeutralExpr (UncurriedApp zFn zArgs)
            | directCallName currentMod zFn == Just "Data_Array_zipWithImpl"
            , [ f, a, b ] <- zArgs
            , isTupleIdentityFn f -> Just (Tuple a b)
          _ -> Nothing
        zipCustomTuple = case stripCodegenWrappers xs of
          NeutralExpr (App zFn zArgs)
            | directCallName currentMod zFn == Just "Data_Array_zipWith"
            , [ f, a, b ] <- NonEmptyArray.toArray zArgs
            , Just (Tuple [ p0, p1 ] body) <- extractDirectAbsParams 2 f
            , NeutralExpr (CtorSaturated _ _ (ProperName "Tuple") (Ident "Tuple") [ Tuple _ e1, Tuple _ e2 ]) <- stripCodegenWrappers body ->
                Just { f, p0, p1, e1, e2, a, b }
          NeutralExpr (UncurriedApp zFn zArgs)
            | directCallName currentMod zFn == Just "Data_Array_zipWithImpl"
            , [ f, a, b ] <- zArgs
            , Just (Tuple [ p0, p1 ] body) <- extractDirectAbsParams 2 f
            , NeutralExpr (CtorSaturated _ _ (ProperName "Tuple") (Ident "Tuple") [ Tuple _ e1, Tuple _ e2 ]) <- stripCodegenWrappers body ->
                Just { f, p0, p1, e1, e2, a, b }
          _ -> Nothing
        mapCustomTuple = case stripCodegenWrappers xs of
          NeutralExpr (App mFn mArgs)
            | directCallName currentMod mFn == Just "Data_Functor_arrayMap"
            , [ f, a ] <- NonEmptyArray.toArray mArgs
            , Just (Tuple [ p0 ] body) <- extractDirectAbsParams 1 f
            , NeutralExpr (CtorSaturated _ _ (ProperName "Tuple") (Ident "Tuple") [ Tuple _ e1, Tuple _ e2 ]) <- stripCodegenWrappers body ->
                Just { f, p0, e1, e2, a }
          _ -> Nothing
        slicePrefix var nExpr =
          "if " <> var <> ".array_len() == " <> nExpr <> " { " <> var <> " } else { match purust_core::IntItems::from(&" <> var <> ") { purust_core::IntItems::Ints32(__v) => crate::mk_int32_array(__v[.." <> nExpr <> "].to_vec()), purust_core::IntItems::Ints(__v) => crate::mk_int_array(__v[.." <> nExpr <> "].to_vec()), purust_core::IntItems::Numbers(__v) => crate::mk_number_array(__v[.." <> nExpr <> "].to_vec()), purust_core::IntItems::Boxed(__v) => crate::mk_array(__v[.." <> nExpr <> "].to_vec()), purust_core::IntItems::Native(_) => crate::mk_array(" <> var <> ".array_iter().take(" <> nExpr <> ").collect()) } }"
      in case zipTuplePair of
        Just (Tuple a b) ->
          let aCode = boxToWithAlive Any bound (Set.union alive (freeVariables b)) a
              bCode = boxToWithAlive Any bound alive b
              code =
                "{\n" <>
                "    let __uz_a = " <> aCode <> ";\n" <>
                "    let __uz_b = " <> bCode <> ";\n" <>
                "    let __uz_n = __uz_a.array_len().min(__uz_b.array_len());\n" <>
                "    let __uz_fst = " <> slicePrefix "__uz_a" "__uz_n" <> ";\n" <>
                "    let __uz_snd = " <> slicePrefix "__uz_b" "__uz_n" <> ";\n" <>
                "    std::rc::Rc::new(" <> tuplePrefix <> "Tuple::Tuple(__uz_fst, __uz_snd))\n" <>
                "}"
          in boxUnbox renames valueEnums globalClassFields currentMod appTy tupleAdt code
        Nothing -> case zipCustomTuple of
          Just { f, p0, p1, e1, e2, a, b } ->
            let argTys = extractAllArgTypes (inferTypeExpr currentMod aritiesMap globalClassFields bound f)
                t0 = fromMaybe Any (Array.index argTys 0)
                t1 = fromMaybe Any (Array.index argTys 1)
                b0 = if p0 /= "_" then Map.insert p0 t0 bound else bound
                lBound = if p1 /= "_" then Map.insert p1 t1 b0 else b0
                e1Ty = unwrapType (inferTypeExpr currentMod aritiesMap globalClassFields lBound e1)
                e2Ty = unwrapType (inferTypeExpr currentMod aritiesMap globalClassFields lBound e2)
                e1IsInt = e1Ty == Int
                e2IsInt = e2Ty == Int
                outerFree = Set.delete p1 (Set.delete p0 (Set.union (freeVariables e1) (freeVariables e2)))
                lAlive = Set.delete p1 (Set.delete p0 (Set.union alive outerFree))
                aCode = boxToWithAlive Any bound (Set.union alive (Set.union (freeVariables b) outerFree)) a
                bCode = boxToWithAlive Any bound (Set.union alive outerFree) b
                bindP0 = if p0 /= "_" then "        let mut " <> p0 <> " = " <> boxUnbox renames valueEnums globalClassFields currentMod t0 Any "__uz_a.array_get(__uz_i)" <> ";\n" else ""
                bindP1 = if p1 /= "_" then "        let mut " <> p1 <> " = " <> boxUnbox renames valueEnums globalClassFields currentMod t1 Any "__uz_b.array_get(__uz_i)" <> ";\n" else ""
                e1Code = boxToWithAlive (if e1IsInt then Int else Any) lBound (Set.union lAlive (freeVariables e2)) e1
                e2Code = boxToWithAlive (if e2IsInt then Int else Any) lBound lAlive e2
                fstDecl = if e1IsInt then "let mut __uz_fst: std::vec::Vec<i64> = std::vec::Vec::with_capacity(__uz_n);" else "let mut __uz_fst: std::vec::Vec<crate::UnknownType> = std::vec::Vec::with_capacity(__uz_n);"
                sndDecl = if e2IsInt then "let mut __uz_snd: std::vec::Vec<i64> = std::vec::Vec::with_capacity(__uz_n);" else "let mut __uz_snd: std::vec::Vec<crate::UnknownType> = std::vec::Vec::with_capacity(__uz_n);"
                fstWrap = if e1IsInt then "crate::mk_int_array(__uz_fst)" else "crate::mk_array(__uz_fst)"
                sndWrap = if e2IsInt then "crate::mk_int_array(__uz_snd)" else "crate::mk_array(__uz_snd)"
                code =
                  "{\n    let __uz_a = " <> aCode <> ";\n    let __uz_b = " <> bCode <> ";\n    let __uz_n = __uz_a.array_len().min(__uz_b.array_len());\n    " <> fstDecl <> "\n    " <> sndDecl <> "\n    for __uz_i in 0..__uz_n {\n" <> bindP0 <> bindP1 <> "        __uz_fst.push(" <> e1Code <> ");\n        __uz_snd.push(" <> e2Code <> ");\n    }\n    std::rc::Rc::new(" <> tuplePrefix <> "Tuple::Tuple(" <> fstWrap <> ", " <> sndWrap <> "))\n}"
            in boxUnbox renames valueEnums globalClassFields currentMod appTy tupleAdt code
          Nothing -> case mapCustomTuple of
            Just { f, p0, e1, e2, a } ->
              let argTys = extractAllArgTypes (inferTypeExpr currentMod aritiesMap globalClassFields bound f)
                  t0 = fromMaybe Any (Array.index argTys 0)
                  lBound = if p0 /= "_" then Map.insert p0 t0 bound else bound
                  e1IsInt = unwrapType (inferTypeExpr currentMod aritiesMap globalClassFields lBound e1) == Int
                  e2IsInt = unwrapType (inferTypeExpr currentMod aritiesMap globalClassFields lBound e2) == Int
                  outerFree = Set.delete p0 (Set.union (freeVariables e1) (freeVariables e2))
                  lAlive = Set.delete p0 (Set.union alive outerFree)
                  aCode = boxToWithAlive Any bound (Set.union alive outerFree) a
                  bindP0 = if p0 /= "_" then "        let mut " <> p0 <> " = " <> boxUnbox renames valueEnums globalClassFields currentMod t0 Any "__uz_el" <> ";\n" else ""
                  e1Code = boxToWithAlive (if e1IsInt then Int else Any) lBound (Set.union lAlive (freeVariables e2)) e1
                  e2Code = boxToWithAlive (if e2IsInt then Int else Any) lBound lAlive e2
                  fstDecl = if e1IsInt then "let mut __uz_fst: std::vec::Vec<i64> = std::vec::Vec::with_capacity(__uz_n);" else "let mut __uz_fst: std::vec::Vec<crate::UnknownType> = std::vec::Vec::with_capacity(__uz_n);"
                  sndDecl = if e2IsInt then "let mut __uz_snd: std::vec::Vec<i64> = std::vec::Vec::with_capacity(__uz_n);" else "let mut __uz_snd: std::vec::Vec<crate::UnknownType> = std::vec::Vec::with_capacity(__uz_n);"
                  fstWrap = if e1IsInt then "crate::mk_int_array(__uz_fst)" else "crate::mk_array(__uz_fst)"
                  sndWrap = if e2IsInt then "crate::mk_int_array(__uz_snd)" else "crate::mk_array(__uz_snd)"
                  code =
                    "{\n    let __uz_a = " <> aCode <> ";\n    let __uz_n = __uz_a.array_len();\n    " <> fstDecl <> "\n    " <> sndDecl <> "\n    for __uz_el in __uz_a.array_iter() {\n" <> bindP0 <> "        __uz_fst.push(" <> e1Code <> ");\n        __uz_snd.push(" <> e2Code <> ");\n    }\n    std::rc::Rc::new(" <> tuplePrefix <> "Tuple::Tuple(" <> fstWrap <> ", " <> sndWrap <> "))\n}"
              in boxUnbox renames valueEnums globalClassFields currentMod appTy tupleAdt code
            Nothing ->
              let xsCode = boxTo Any bound xs
                  code =
                    "{\n" <>
                    "    let __u_arr = (" <> xsCode <> ").unwrap_array();\n" <>
                    "    let __u_len = __u_arr.len();\n" <>
                    "    let mut __u_fst_i: std::vec::Vec<i64> = std::vec::Vec::new();\n" <>
                    "    let mut __u_snd_i: std::vec::Vec<i64> = std::vec::Vec::new();\n" <>
                    "    let mut __u_fst_v: std::vec::Vec<crate::UnknownType> = std::vec::Vec::new();\n" <>
                    "    let mut __u_snd_v: std::vec::Vec<crate::UnknownType> = std::vec::Vec::new();\n" <>
                    "    let mut __u_fst_is_int = false;\n" <>
                    "    let mut __u_snd_is_int = false;\n" <>
                    "    if __u_len > 0 {\n" <>
                    "        let __u_first = __u_arr[0].unwrap_class_shared::<" <> tuplePrefix <> "Tuple>();\n" <>
                    "        let " <> tuplePrefix <> "Tuple::Tuple(__u_fa, __u_fb) = __u_first.as_ref();\n" <>
                    "        __u_fst_is_int = matches!(__u_fa.resolve(), purust_core::Value::Int(_));\n" <>
                    "        __u_snd_is_int = matches!(__u_fb.resolve(), purust_core::Value::Int(_));\n" <>
                    "        if __u_fst_is_int { __u_fst_i.reserve(__u_len); } else { __u_fst_v.reserve(__u_len); }\n" <>
                    "        if __u_snd_is_int { __u_snd_i.reserve(__u_len); } else { __u_snd_v.reserve(__u_len); }\n" <>
                    "    }\n" <>
                    "    for __u_item in __u_arr.iter() {\n" <>
                    "        let __u_tup = __u_item.unwrap_class_shared::<" <> tuplePrefix <> "Tuple>();\n" <>
                    "        let " <> tuplePrefix <> "Tuple::Tuple(__u_a, __u_b) = __u_tup.as_ref();\n" <>
                    "        if __u_fst_is_int {\n" <>
                    "            if let purust_core::Value::Int(__u_n) = __u_a.resolve() { __u_fst_i.push(*__u_n); }\n" <>
                    "            else { __u_fst_is_int = false; __u_fst_v.reserve(__u_len); for __x in __u_fst_i.drain(..) { __u_fst_v.push(crate::mk_int(__x)); } __u_fst_v.push(__u_a.clone()); }\n" <>
                    "        } else { __u_fst_v.push(__u_a.clone()); }\n" <>
                    "        if __u_snd_is_int {\n" <>
                    "            if let purust_core::Value::Int(__u_n) = __u_b.resolve() { __u_snd_i.push(*__u_n); }\n" <>
                    "            else { __u_snd_is_int = false; __u_snd_v.reserve(__u_len); for __x in __u_snd_i.drain(..) { __u_snd_v.push(crate::mk_int(__x)); } __u_snd_v.push(__u_b.clone()); }\n" <>
                    "        } else { __u_snd_v.push(__u_b.clone()); }\n" <>
                    "    }\n" <>
                    "    let __u_res_fst = if __u_fst_is_int { crate::mk_int_array(__u_fst_i) } else { crate::mk_array(__u_fst_v) };\n" <>
                    "    let __u_res_snd = if __u_snd_is_int { crate::mk_int_array(__u_snd_i) } else { crate::mk_array(__u_snd_v) };\n" <>
                    "    std::rc::Rc::new(" <> tuplePrefix <> "Tuple::Tuple(__u_res_fst, __u_res_snd))\n" <>
                    "}"
              in boxUnbox renames valueEnums globalClassFields currentMod appTy tupleAdt code

    MapArray { withIndex, fn: fExpr, arr } ->
      let arity = if withIndex then 2 else 1
      in case extractDirectAbsParams arity fExpr of
        Just (Tuple params body) ->
          let argTys = extractAllArgTypes (inferTypeExpr currentMod aritiesMap globalClassFields bound fExpr)
              idxParam = if withIndex then fromMaybe "_" (Array.index params 0) else "_"
              elParam = fromMaybe "_" (Array.index params (if withIndex then 1 else 0))
              elTy = fromMaybe Any (Array.index argTys (if withIndex then 1 else 0))
              b0 = if withIndex && idxParam /= "_" then Map.insert idxParam Int bound else bound
              loopBound = if elParam /= "_" then Map.insert elParam elTy b0 else b0
              outerFree = Set.delete elParam (Set.delete idxParam (freeVariables body))
              loopAlive = Set.delete elParam (Set.delete idxParam (Set.union alive outerFree))
              arrCode = boxToWithAlive Any bound (Set.union alive outerFree) arr
              outBodyTy = unwrapType (inferTypeExpr currentMod aritiesMap globalClassFields loopBound body)
              outIsInt = isNothing reuseContext.targetArrayPush && outBodyTy == Int
              outIsNum = isNothing reuseContext.targetArrayPush && outBodyTy == Number
              outElemTy = if outIsInt then Int else if outIsNum then Number else Any
              outVec = fromMaybe "__map_out" reuseContext.targetArrayPush
              outDecl = if outIsInt then "std::vec::Vec<i32>" else if outIsNum then "std::vec::Vec<f64>" else "std::vec::Vec<crate::UnknownType>"
              outWrap = if outIsInt then "crate::mk_int32_array(__map_out)" else if outIsNum then "crate::mk_number_array(__map_out)" else "crate::mk_array(__map_out)"
              bodyCode = boxToWithAlive outElemTy loopBound loopAlive body
              outElemPush = if outIsInt then "(" <> bodyCode <> ") as i32" else bodyCode
              bindIdx = if withIndex && idxParam /= "_" then "            let mut " <> idxParam <> ": i64 = __map_i as i64;\n" else ""
              bindElInt = if elParam /= "_" then if unwrapType elTy == Int then "            let mut " <> elParam <> ": i64 = __map_el;\n" else "            let mut " <> elParam <> " = " <> boxUnbox renames valueEnums globalClassFields currentMod elTy Any "crate::mk_int(__map_el)" <> ";\n" else ""
              bindElNum = if elParam /= "_" then if unwrapType elTy == Number then "            let mut " <> elParam <> ": f64 = __map_el;\n" else "            let mut " <> elParam <> " = " <> boxUnbox renames valueEnums globalClassFields currentMod elTy Any "crate::mk_number(__map_el)" <> ";\n" else ""
              bindElBoxed = if elParam /= "_" then "            let mut " <> elParam <> " = " <> boxUnbox renames valueEnums globalClassFields currentMod elTy Any "__map_el" <> ";\n" else ""
              useCollectInt = isNothing reuseContext.targetArrayPush && outIsInt && (unwrapType elTy == Int || unwrapType elTy == Any) && not (bodyTooLargeOrNestedForInt32 body)
              int32CollectExpr =
                if withIndex then
                  "__map_ints.iter().enumerate().map(|(__map_i, &__map_el32)| {\n            let __map_el: i64 = __map_el32 as i64;\n" <> bindIdx <> bindElInt <> "            " <> outElemPush <> "\n        }).collect()"
                else
                  "__map_ints.iter().map(|&__map_el32| {\n            let __map_el: i64 = __map_el32 as i64;\n" <> bindElInt <> "            " <> outElemPush <> "\n        }).collect()"
              intCollectExpr =
                if withIndex then
                  "__map_ints.iter().enumerate().map(|(__map_i, &__map_el)| {\n" <> bindIdx <> bindElInt <> "            " <> outElemPush <> "\n        }).collect()"
                else
                  "__map_ints.iter().map(|&__map_el| {\n" <> bindElInt <> "            " <> outElemPush <> "\n        }).collect()"
              int32Loop =
                if withIndex then
                  "        for (__map_i, &__map_el32) in __map_ints.iter().enumerate() {\n            let __map_el: i64 = __map_el32 as i64;\n" <> bindIdx <> bindElInt <> "            " <> outVec <> ".push(" <> outElemPush <> ");\n        }"
                else
                  "        for &__map_el32 in __map_ints.iter() {\n            let __map_el: i64 = __map_el32 as i64;\n" <> bindElInt <> "            " <> outVec <> ".push(" <> outElemPush <> ");\n        }"
              intLoop =
                if withIndex then
                  "        for (__map_i, &__map_el) in __map_ints.iter().enumerate() {\n" <> bindIdx <> bindElInt <> "            " <> outVec <> ".push(" <> outElemPush <> ");\n        }"
                else
                  "        for &__map_el in __map_ints.iter() {\n" <> bindElInt <> "            " <> outVec <> ".push(" <> outElemPush <> ");\n        }"
              numLoop =
                if withIndex then
                  "        for (__map_i, &__map_el) in __map_nums.iter().enumerate() {\n" <> bindIdx <> bindElNum <> "            " <> outVec <> ".push(" <> outElemPush <> ");\n        }"
                else
                  "        for &__map_el in __map_nums.iter() {\n" <> bindElNum <> "            " <> outVec <> ".push(" <> outElemPush <> ");\n        }"
              boxedLoop =
                if withIndex then
                  "        for (__map_i, __map_el) in __map_arr.array_iter().enumerate() {\n" <> bindIdx <> bindElBoxed <> "            " <> outVec <> ".push(" <> outElemPush <> ");\n        }"
                else
                  "        for __map_el in __map_arr.array_iter() {\n" <> bindElBoxed <> "            " <> outVec <> ".push(" <> outElemPush <> ");\n        }"
              code = case reuseContext.targetArrayPush of
                Just _ ->
                  "{\n    let __map_arr = " <> arrCode <> ";\n" <>
                  (if unwrapType elTy == Int || unwrapType elTy == Number || unwrapType elTy == Any then
                    "    match purust_core::IntItems::from(&__map_arr) {\n" <>
                    (if unwrapType elTy == Int || unwrapType elTy == Any then "        purust_core::IntItems::Ints32(__map_ints) => {\n" <> int32Loop <> "\n        }\n        purust_core::IntItems::Ints(__map_ints) => {\n" <> intLoop <> "\n        }\n" else "") <>
                    (if unwrapType elTy == Number || unwrapType elTy == Any then "        purust_core::IntItems::Numbers(__map_nums) => {\n" <> numLoop <> "\n        }\n" else "") <>
                    "        _ => {\n" <> boxedLoop <> "\n        }\n    }\n"
                  else boxedLoop <> "\n") <>
                  "}"
                Nothing ->
                  if useCollectInt then
                    "{\n    let __map_arr = " <> arrCode <> ";\n" <>
                    "    match purust_core::IntItems::from(&__map_arr) {\n" <>
                    "        purust_core::IntItems::Ints32(__map_ints) => {\n" <>
                    "            let __map_out: " <> outDecl <> " = " <> int32CollectExpr <> ";\n" <>
                    "            " <> outWrap <> "\n        }\n" <>
                    "        purust_core::IntItems::Ints(__map_ints) => {\n" <>
                    "            let __map_out: " <> outDecl <> " = " <> intCollectExpr <> ";\n" <>
                    "            " <> outWrap <> "\n        }\n" <>
                    "        _ => {\n" <>
                    "            let mut __map_out: " <> outDecl <> " = std::vec::Vec::with_capacity(__map_arr.array_len());\n" <>
                    boxedLoop <> "\n            " <> outWrap <> "\n        }\n    }\n}"
                  else
                    "{\n    let __map_arr = " <> arrCode <> ";\n    let mut __map_out: " <> outDecl <> " = std::vec::Vec::with_capacity(__map_arr.array_len());\n" <>
                    (if unwrapType elTy == Int || unwrapType elTy == Number || unwrapType elTy == Any then
                      "    match purust_core::IntItems::from(&__map_arr) {\n" <>
                      (if unwrapType elTy == Int || unwrapType elTy == Any then "        purust_core::IntItems::Ints32(__map_ints) => {\n" <> int32Loop <> "\n        }\n        purust_core::IntItems::Ints(__map_ints) => {\n" <> intLoop <> "\n        }\n" else "") <>
                      (if unwrapType elTy == Number || unwrapType elTy == Any then "        purust_core::IntItems::Numbers(__map_nums) => {\n" <> numLoop <> "\n        }\n" else "") <>
                      "        _ => {\n" <> boxedLoop <> "\n        }\n    }\n"
                    else boxedLoop <> "\n") <>
                    "    " <> outWrap <> "\n}"
          in if isJust reuseContext.targetArrayPush then code else boxUnbox renames valueEnums globalClassFields currentMod appTy Any code
        Nothing -> "unimplemented!()"

    FilterArray { pred, arr } ->
      case extractDirectAbsParams 1 pred of
        Just (Tuple params body) ->
          let argTys = extractAllArgTypes (inferTypeExpr currentMod aritiesMap globalClassFields bound pred)
              elParam = fromMaybe "_" (Array.index params 0)
              elTy = fromMaybe Any (Array.index argTys 0)
              loopBound = if elParam /= "_" then Map.insert elParam elTy bound else bound
              outerFree = Set.delete elParam (freeVariables body)
              loopAlive = Set.delete elParam (Set.union alive outerFree)
              arrCode = boxToWithAlive Any bound (Set.union alive outerFree) arr
              predCode = boxToWithAlive Boolean loopBound loopAlive body
              bindElInt = if elParam /= "_" then if unwrapType elTy == Int then "            let mut " <> elParam <> ": i64 = __flt_el;\n" else "            let mut " <> elParam <> " = " <> boxUnbox renames valueEnums globalClassFields currentMod elTy Any "crate::mk_int(__flt_el)" <> ";\n" else ""
              bindElNum = if elParam /= "_" then if unwrapType elTy == Number then "            let mut " <> elParam <> ": f64 = __flt_el;\n" else "            let mut " <> elParam <> " = " <> boxUnbox renames valueEnums globalClassFields currentMod elTy Any "crate::mk_number(__flt_el)" <> ";\n" else ""
              bindElBoxed = if elParam /= "_" then "            let mut " <> elParam <> " = " <> boxUnbox renames valueEnums globalClassFields currentMod elTy Any "__flt_el.clone()" <> ";\n" else ""
              code = case reuseContext.targetArrayPush of
                Just pushVec ->
                  "{\n    let __flt_arr = " <> arrCode <> ";\n    match purust_core::IntItems::from(&__flt_arr) {\n" <>
                  (if unwrapType elTy == Int || unwrapType elTy == Any then
                    "        purust_core::IntItems::Ints32(__flt_ints) => {\n            for &__flt_el32 in __flt_ints.iter() {\n                let __flt_el: i64 = __flt_el32 as i64;\n" <> bindElInt <> "                if " <> predCode <> " { " <> pushVec <> ".push(crate::mk_int(__flt_el)); }\n            }\n        }\n" <>
                    "        purust_core::IntItems::Ints(__flt_ints) => {\n            for &__flt_el in __flt_ints.iter() {\n" <> bindElInt <> "                if " <> predCode <> " { " <> pushVec <> ".push(crate::mk_int(__flt_el)); }\n            }\n        }\n"
                  else "") <>
                  (if unwrapType elTy == Number || unwrapType elTy == Any then
                    "        purust_core::IntItems::Numbers(__flt_nums) => {\n            for &__flt_el in __flt_nums.iter() {\n" <> bindElNum <> "                if " <> predCode <> " { " <> pushVec <> ".push(crate::mk_number(__flt_el)); }\n            }\n        }\n"
                  else "") <>
                  "        purust_core::IntItems::Boxed(__flt_vals) => {\n            for __flt_el in __flt_vals.iter() {\n" <> bindElBoxed <> "                if " <> predCode <> " { " <> pushVec <> ".push(__flt_el.clone()); }\n            }\n        }\n" <>
                  "        _ => {\n            for __flt_el in __flt_arr.array_iter() {\n" <> bindElBoxed <> "                if " <> predCode <> " { " <> pushVec <> ".push(__flt_el); }\n            }\n        }\n    }\n}"
                Nothing ->
                  "{\n    let __flt_arr = " <> arrCode <> ";\n    match purust_core::IntItems::from(&__flt_arr) {\n" <>
                  (if unwrapType elTy == Int || unwrapType elTy == Any then
                    "        purust_core::IntItems::Ints32(__flt_ints) => {\n            let mut __flt_out: std::vec::Vec<i32> = std::vec::Vec::with_capacity(__flt_ints.len());\n            for &__flt_el32 in __flt_ints.iter() {\n                let __flt_el: i64 = __flt_el32 as i64;\n" <> bindElInt <> "                if " <> predCode <> " { __flt_out.push(__flt_el32); }\n            }\n            crate::mk_int32_array(__flt_out)\n        }\n" <>
                    "        purust_core::IntItems::Ints(__flt_ints) => {\n            let mut __flt_out: std::vec::Vec<i64> = std::vec::Vec::with_capacity(__flt_ints.len());\n            for &__flt_el in __flt_ints.iter() {\n" <> bindElInt <> "                if " <> predCode <> " { __flt_out.push(__flt_el); }\n            }\n            crate::mk_int_array(__flt_out)\n        }\n"
                  else "") <>
                  (if unwrapType elTy == Number || unwrapType elTy == Any then
                    "        purust_core::IntItems::Numbers(__flt_nums) => {\n            let mut __flt_out: std::vec::Vec<f64> = std::vec::Vec::with_capacity(__flt_nums.len());\n            for &__flt_el in __flt_nums.iter() {\n" <> bindElNum <> "                if " <> predCode <> " { __flt_out.push(__flt_el); }\n            }\n            crate::mk_number_array(__flt_out)\n        }\n"
                  else "") <>
                  "        purust_core::IntItems::Boxed(__flt_vals) => {\n            let mut __flt_out: std::vec::Vec<crate::UnknownType> = std::vec::Vec::with_capacity(__flt_vals.len());\n            for __flt_el in __flt_vals.iter() {\n" <> bindElBoxed <> "                if " <> predCode <> " { __flt_out.push(__flt_el.clone()); }\n            }\n            crate::mk_array(__flt_out)\n        }\n" <>
                  "        _ => {\n            let mut __flt_out: std::vec::Vec<crate::UnknownType> = std::vec::Vec::with_capacity(__flt_arr.array_len());\n            for __flt_el in __flt_arr.array_iter() {\n" <> bindElBoxed <> "                if " <> predCode <> " { __flt_out.push(__flt_el); }\n            }\n            crate::mk_array(__flt_out)\n        }\n    }\n}"
          in if isJust reuseContext.targetArrayPush then code else boxUnbox renames valueEnums globalClassFields currentMod appTy Any code
        Nothing -> "unimplemented!()"

    MapMaybeArray { fn: fExpr, arr } ->
      case extractDirectAbsParams 1 fExpr of
        Just (Tuple params body) ->
          let argTys = extractAllArgTypes (inferTypeExpr currentMod aritiesMap globalClassFields bound fExpr)
              elParam = fromMaybe "_" (Array.index params 0)
              elTy = fromMaybe Any (Array.index argTys 0)
              loopBound = if elParam /= "_" then Map.insert elParam elTy bound else bound
              outerFree = Set.delete elParam (freeVariables body)
              loopAlive = Set.delete elParam (Set.union alive outerFree)
              arrCode = boxToWithAlive Any bound (Set.union alive outerFree) arr
              inferMaybeOut curB expr = case stripCodegenWrappers expr of
                NeutralExpr (CtorSaturated _ _ (ProperName "Maybe") (Ident "Just") [ Tuple _ v ]) ->
                  PayloadType (unwrapType (inferTypeExpr currentMod aritiesMap globalClassFields curB v))
                NeutralExpr (CtorSaturated _ _ (ProperName "Maybe") (Ident "Nothing") []) -> PayloadEmpty
                NeutralExpr (Branch bs def) ->
                  Array.foldl (\acc (Pair _ b) -> mergePayload acc (inferMaybeOut curB b)) (inferMaybeOut curB def) (NonEmptyArray.toArray bs)
                NeutralExpr (Let mbId lvl v b) ->
                  let nm = case mbId of
                        Just (Ident n) -> sanitizeIdent n
                        Nothing -> "lvl_" <> show (unwrap lvl)
                      vTy = inferTypeExpr currentMod aritiesMap globalClassFields curB v
                  in inferMaybeOut (Map.insert nm vTy curB) b
                NeutralExpr (Fail _) -> PayloadEmpty
                _ -> PayloadOpaque
              outMaybePayload = inferMaybeOut loopBound body
              outIsInt = isNothing reuseContext.targetArrayPush && case outMaybePayload of
                PayloadType Int -> true
                _ -> false
              outIsNum = isNothing reuseContext.targetArrayPush && case outMaybePayload of
                PayloadType Number -> true
                _ -> false
              outElemTy = if outIsInt then Int else if outIsNum then Number else Any
              outVec = fromMaybe "__mm_out" reuseContext.targetArrayPush
              outDecl = if outIsInt then "std::vec::Vec<i64>" else if outIsNum then "std::vec::Vec<f64>" else "std::vec::Vec<crate::UnknownType>"
              outWrap = if outIsInt then "crate::mk_int_array(__mm_out)" else if outIsNum then "crate::mk_number_array(__mm_out)" else "crate::mk_array(__mm_out)"
              genStep curCtx curBound curAlive stepExpr =
                let boxStepWith ty cb ca e =
                      let raw = emitExpr renames valueEnums currentMod allZeroArity curCtx Nothing aritiesMap globalClassFields cb ca false e
                          act = inferTypeExpr currentMod aritiesMap globalClassFields cb e
                      in boxUnbox renames valueEnums globalClassFields currentMod ty act raw
                in case stripCodegenWrappers stepExpr of
                  NeutralExpr (CtorSaturated _ _ (ProperName "Maybe") (Ident "Just") [ Tuple _ v ]) ->
                    outVec <> ".push(" <> boxStepWith outElemTy curBound curAlive v <> ");"
                  NeutralExpr (CtorSaturated _ _ (ProperName "Maybe") (Ident "Nothing") []) -> "{}"
                  NeutralExpr (Branch bs def) ->
                    let bsArr = NonEmptyArray.toArray bs
                        parts = Array.mapWithIndex (\i (Pair c b) ->
                          let rest = Array.drop (i + 1) bsArr
                              vRest = Array.foldl (\acc (Pair rc rb) -> Set.union acc (Set.union (freeVariables rc) (freeVariables rb))) (freeVariables def) rest
                              cCode = boxStepWith Boolean curBound (Set.union curAlive (Set.union (freeVariables b) vRest)) c
                          in "if " <> cCode <> " { " <> genStep curCtx curBound curAlive b <> " }"
                        ) bsArr
                    in String.joinWith " else " parts <> " else { " <> genStep curCtx curBound curAlive def <> " }"
                  NeutralExpr (Let mbId lvl v b) ->
                    let nm = case mbId of
                          Just (Ident n) -> sanitizeIdent n
                          Nothing -> "lvl_" <> show (unwrap lvl)
                        bVars = freeVariables b
                        vAlive = Set.union curAlive bVars
                        mbSS =
                          if Set.member nm bVars && shouldUseStackStr currentMod aritiesMap curCtx.strBorrowFns nm b then
                            tryEmitStackStrAppend emitExpr renames valueEnums currentMod allZeroArity curCtx Nothing aritiesMap globalClassFields curBound vAlive v
                          else Nothing
                    in case mbSS of
                      Just ssCode ->
                        let nextCtx = curCtx
                              { stackStrVars = Set.insert nm curCtx.stackStrVars
                              , borrowedStrVars = Set.delete nm curCtx.borrowedStrVars
                              }
                        in "{ let mut " <> nm <> " = " <> ssCode <> "; " <> genStep nextCtx (Map.insert nm String curBound) curAlive b <> " }"
                      Nothing ->
                        let vCode = emitExpr renames valueEnums currentMod allZeroArity curCtx Nothing aritiesMap globalClassFields curBound vAlive false v
                            vTy = inferTypeExpr currentMod aritiesMap globalClassFields curBound v
                            dead = if Set.member nm bVars then "" else "drop(" <> nm <> "); "
                            nextCtx = curCtx { stackStrVars = Set.delete nm curCtx.stackStrVars }
                        in "{ let mut " <> nm <> " = " <> vCode <> "; " <> dead <> genStep nextCtx (Map.insert nm vTy curBound) curAlive b <> " }"
                  NeutralExpr (Fail _) -> "unimplemented!()"
                  _ ->
                    let mCode = boxStepWith maybeAdt curBound curAlive stepExpr
                    in "{ let __mm_m: std::rc::Rc<" <> maybePrefix <> "Maybe> = " <> mCode <> "; if let " <> maybePrefix <> "Maybe::Just(__mm_v) = __mm_m.as_ref() { " <> outVec <> ".push(__mm_v.clone()); } }"
              stepCode = genStep baseCtx loopBound loopAlive body
              bindElInt = if elParam /= "_" then if unwrapType elTy == Int then "            let mut " <> elParam <> ": i64 = __mm_el;\n" else "            let mut " <> elParam <> " = " <> boxUnbox renames valueEnums globalClassFields currentMod elTy Any "crate::mk_int(__mm_el)" <> ";\n" else ""
              bindElBoxed = if elParam /= "_" then "            let mut " <> elParam <> " = " <> boxUnbox renames valueEnums globalClassFields currentMod elTy Any "__mm_el" <> ";\n" else ""
              mmScalarSliceUnwrap = case unwrapType elTy of
                Char -> Just "unwrap_char"
                Boolean -> Just "unwrap_bool"
                Int -> Just "unwrap_int"
                Number -> Just "unwrap_number"
                _ -> Nothing
              boxedLoopCode = case mmScalarSliceUnwrap of
                Just unw | elParam /= "_" ->
                  "    if let std::option::Option::Some(__mm_slice) = __mm_arr.boxed_array_slice_now() {\n" <>
                  "        for __mm_el in __mm_slice.iter() {\n" <>
                  "            let mut " <> elParam <> " = (__mm_el)." <> unw <> "();\n" <>
                  "            " <> stepCode <> "\n        }\n" <>
                  "    } else {\n" <>
                  "        for __mm_el in __mm_arr.array_iter() {\n" <> bindElBoxed <> "            " <> stepCode <> "\n        }\n    }\n"
                _ ->
                  "    for __mm_el in __mm_arr.array_iter() {\n" <> bindElBoxed <> "        " <> stepCode <> "\n    }\n"
              loopCore =
                if unwrapType elTy == Int || unwrapType elTy == Any then
                  "    match purust_core::IntItems::from(&__mm_arr) {\n        purust_core::IntItems::Ints32(__mm_ints) => {\n            for &__mm_el32 in __mm_ints.iter() {\n                let __mm_el: i64 = __mm_el32 as i64;\n" <> bindElInt <> "                " <> stepCode <> "\n            }\n        }\n        purust_core::IntItems::Ints(__mm_ints) => {\n            for &__mm_el in __mm_ints.iter() {\n" <> bindElInt <> "                " <> stepCode <> "\n            }\n        }\n        _ => {\n            for __mm_el in __mm_arr.array_iter() {\n" <> bindElBoxed <> "                " <> stepCode <> "\n            }\n        }\n    }\n"
                else boxedLoopCode
              code = case reuseContext.targetArrayPush of
                Just _ ->
                  "{\n    let __mm_arr = " <> arrCode <> ";\n" <> loopCore <> "}"
                Nothing ->
                  "{\n    let __mm_arr = " <> arrCode <> ";\n    let mut __mm_out: " <> outDecl <> " = std::vec::Vec::with_capacity(__mm_arr.array_len());\n" <> loopCore <> "    " <> outWrap <> "\n}"
          in if isJust reuseContext.targetArrayPush then code else boxUnbox renames valueEnums globalClassFields currentMod appTy Any code
        Nothing -> "unimplemented!()"

    ArrayBindArray { fn: fExpr, arr } ->
      case extractDirectAbsParams 1 fExpr of
        Just (Tuple params body) ->
          let argTys = extractAllArgTypes (inferTypeExpr currentMod aritiesMap globalClassFields bound fExpr)
              elParam = fromMaybe "_" (Array.index params 0)
              elTy = fromMaybe Any (Array.index argTys 0)
              loopBound = if elParam /= "_" then Map.insert elParam elTy bound else bound
              outerFree = Set.delete elParam (freeVariables body)
              loopAlive = Set.delete elParam (Set.union alive outerFree)
              outVec = fromMaybe "__ab_out" reuseContext.targetArrayPush
              pushCtx = baseCtx { targetArrayPush = Just outVec }
              bodyPushCode = emitExpr renames valueEnums currentMod allZeroArity pushCtx Nothing aritiesMap globalClassFields loopBound loopAlive false body
              bindElInt = if elParam /= "_" then if unwrapType elTy == Int then "            let mut " <> elParam <> ": i64 = __ab_el;\n" else "            let mut " <> elParam <> " = " <> boxUnbox renames valueEnums globalClassFields currentMod elTy Any "crate::mk_int(__ab_el)" <> ";\n" else ""
              bindElBoxed = if elParam /= "_" then "            let mut " <> elParam <> " = " <> boxUnbox renames valueEnums globalClassFields currentMod elTy Any "__ab_el" <> ";\n" else ""
              mbIntLitArr = case stripCodegenWrappers arr of
                NeutralExpr (Lit (LitArray xs)) | not (Array.null xs) && Array.all (\a -> unwrapType (inferTypeExpr currentMod aritiesMap globalClassFields bound a) == Int) xs ->
                  Just xs
                _ -> Nothing
              loopBody = case mbIntLitArr of
                Just xs ->
                  let effElTy = if unwrapType elTy == Any then Int else elTy
                      litLoopBound = if elParam /= "_" then Map.insert elParam effElTy bound else bound
                      litBodyPushCode = if effElTy == elTy then bodyPushCode else emitExpr renames valueEnums currentMod allZeroArity pushCtx Nothing aritiesMap globalClassFields litLoopBound loopAlive false body
                      litBindEl = if elParam /= "_" then if unwrapType effElTy == Int then "            let mut " <> elParam <> ": i64 = __ab_el;\n" else bindElInt else ""
                      elemCodes = Array.mapWithIndex (\i a ->
                        let subsequent = Array.drop (i + 1) xs
                            aAlive = Set.union (Set.union alive outerFree) (Array.foldl Set.union Set.empty (map freeVariables subsequent))
                        in boxToWithAlive Int bound aAlive a
                      ) xs
                  in "    for __ab_el in [" <> String.joinWith ", " elemCodes <> "] {\n" <> litBindEl <> "        " <> litBodyPushCode <> "\n    }\n"
                Nothing ->
                  let arrCode = boxToWithAlive Any bound (Set.union alive outerFree) arr
                  in "    let __ab_arr = " <> arrCode <> ";\n" <>
                     (if unwrapType elTy == Int || unwrapType elTy == Any then
                       "    match purust_core::IntItems::from(&__ab_arr) {\n" <>
                       "        purust_core::IntItems::Ints32(__ab_ints) => {\n" <>
                       "            for &__ab_el32 in __ab_ints.iter() {\n                let __ab_el: i64 = __ab_el32 as i64;\n" <> bindElInt <> "                " <> bodyPushCode <> "\n            }\n" <>
                       "        }\n" <>
                       "        purust_core::IntItems::Ints(__ab_ints) => {\n" <>
                       "            for &__ab_el in __ab_ints.iter() {\n" <> bindElInt <> "                " <> bodyPushCode <> "\n            }\n" <>
                       "        }\n" <>
                       "        _ => {\n" <>
                       "            for __ab_el in __ab_arr.array_iter() {\n" <> bindElBoxed <> "                " <> bodyPushCode <> "\n            }\n" <>
                       "        }\n" <>
                       "    }\n"
                     else
                       "    for __ab_el in __ab_arr.array_iter() {\n" <> bindElBoxed <> "        " <> bodyPushCode <> "\n    }\n")
              code = case reuseContext.targetArrayPush of
                Just _ -> "{\n" <> loopBody <> "}"
                Nothing -> "{\n    let mut __ab_out: std::vec::Vec<crate::UnknownType> = std::vec::Vec::new();\n" <> loopBody <> "    crate::mk_array(__ab_out)\n}"
          in if isJust reuseContext.targetArrayPush then code else boxUnbox renames valueEnums globalClassFields currentMod appTy Any code
        Nothing -> "unimplemented!()"

    PartitionArray { pred, arr } ->
      case extractDirectAbsParams 1 pred of
        Just (Tuple params body) ->
          let argTys = extractAllArgTypes (inferTypeExpr currentMod aritiesMap globalClassFields bound pred)
              elParam = fromMaybe "_" (Array.index params 0)
              elTy = fromMaybe Any (Array.index argTys 0)
              loopBound = if elParam /= "_" then Map.insert elParam elTy bound else bound
              outerFree = Set.delete elParam (freeVariables body)
              loopAlive = Set.delete elParam (Set.union alive outerFree)
              arrCode = boxToWithAlive Any bound (Set.union alive outerFree) arr
              predCode = boxToWithAlive Boolean loopBound loopAlive body
              bindElInt = if elParam /= "_" then if unwrapType elTy == Int then "            let mut " <> elParam <> ": i64 = __pt_el;\n" else "            let mut " <> elParam <> " = " <> boxUnbox renames valueEnums globalClassFields currentMod elTy Any "crate::mk_int(__pt_el)" <> ";\n" else ""
              bindElBoxed = if elParam /= "_" then "            let mut " <> elParam <> " = " <> boxUnbox renames valueEnums globalClassFields currentMod elTy Any "__pt_el.clone()" <> ";\n" else ""
              code =
                "{\n    let __pt_arr = " <> arrCode <> ";\n    let (__pt_yes, __pt_no) = match purust_core::IntItems::from(&__pt_arr) {\n" <>
                (if unwrapType elTy == Int || unwrapType elTy == Any then
                  "        purust_core::IntItems::Ints32(__pt_ints) => {\n            let mut __y: std::vec::Vec<i32> = std::vec::Vec::with_capacity(__pt_ints.len());\n            let mut __n: std::vec::Vec<i32> = std::vec::Vec::with_capacity(__pt_ints.len());\n            for &__pt_el32 in __pt_ints.iter() {\n                let __pt_el: i64 = __pt_el32 as i64;\n" <> bindElInt <> "                if " <> predCode <> " { __y.push(__pt_el32); } else { __n.push(__pt_el32); }\n            }\n            (crate::mk_int32_array(__y), crate::mk_int32_array(__n))\n        }\n" <>
                  "        purust_core::IntItems::Ints(__pt_ints) => {\n            let mut __y: std::vec::Vec<i64> = std::vec::Vec::with_capacity(__pt_ints.len());\n            let mut __n: std::vec::Vec<i64> = std::vec::Vec::with_capacity(__pt_ints.len());\n            for &__pt_el in __pt_ints.iter() {\n" <> bindElInt <> "                if " <> predCode <> " { __y.push(__pt_el); } else { __n.push(__pt_el); }\n            }\n            (crate::mk_int_array(__y), crate::mk_int_array(__n))\n        }\n"
                else "") <>
                "        purust_core::IntItems::Boxed(__pt_vals) => {\n            let mut __y: std::vec::Vec<crate::UnknownType> = std::vec::Vec::with_capacity(__pt_vals.len());\n            let mut __n: std::vec::Vec<crate::UnknownType> = std::vec::Vec::with_capacity(__pt_vals.len());\n            for __pt_el in __pt_vals.iter() {\n" <> bindElBoxed <> "                if " <> predCode <> " { __y.push(__pt_el.clone()); } else { __n.push(__pt_el.clone()); }\n            }\n            (crate::mk_array(__y), crate::mk_array(__n))\n        }\n" <>
                "        _ => {\n            let mut __y: std::vec::Vec<crate::UnknownType> = std::vec::Vec::new();\n            let mut __n: std::vec::Vec<crate::UnknownType> = std::vec::Vec::new();\n            for __pt_el in __pt_arr.array_iter() {\n" <> bindElBoxed <> "                if " <> predCode <> " { __y.push(__pt_el); } else { __n.push(__pt_el); }\n            }\n            (crate::mk_array(__y), crate::mk_array(__n))\n        }\n    };\n    let mut __pt_rec = purust_core::Record_a::default();\n    __pt_rec.set_field(\"yes\", __pt_yes);\n    __pt_rec.set_field(\"no\", __pt_no);\n    purust_core::Value::Record_a(perceus_ptr::PerceusPtr::new(__pt_rec))\n}"
          in boxUnbox renames valueEnums globalClassFields currentMod appTy Any code
        Nothing -> "unimplemented!()"

    SpanArray { pred, arr } ->
      case extractDirectAbsParams 1 pred of
        Just (Tuple params body) ->
          let argTys = extractAllArgTypes (inferTypeExpr currentMod aritiesMap globalClassFields bound pred)
              elParam = fromMaybe "_" (Array.index params 0)
              elTy = fromMaybe Any (Array.index argTys 0)
              loopBound = if elParam /= "_" then Map.insert elParam elTy bound else bound
              outerFree = Set.delete elParam (freeVariables body)
              loopAlive = Set.delete elParam (Set.union alive outerFree)
              arrCode = boxToWithAlive Any bound (Set.union alive outerFree) arr
              predCode = boxToWithAlive Boolean loopBound loopAlive body
              bindElInt = if elParam /= "_" then if unwrapType elTy == Int then "                let mut " <> elParam <> ": i64 = __sp_el;\n" else "                let mut " <> elParam <> " = " <> boxUnbox renames valueEnums globalClassFields currentMod elTy Any "crate::mk_int(__sp_el)" <> ";\n" else ""
              bindElBoxed = if elParam /= "_" then "                let mut " <> elParam <> " = " <> boxUnbox renames valueEnums globalClassFields currentMod elTy Any "__sp_el.clone()" <> ";\n" else ""
              code =
                "{\n    let __sp_arr = " <> arrCode <> ";\n    let (__sp_init, __sp_rest) = match purust_core::IntItems::from(&__sp_arr) {\n" <>
                (if unwrapType elTy == Int || unwrapType elTy == Any then
                  "        purust_core::IntItems::Ints32(__sp_ints) => {\n            let mut __sp_idx = __sp_ints.len();\n            for (__sp_i, &__sp_el32) in __sp_ints.iter().enumerate() {\n                let __sp_el: i64 = __sp_el32 as i64;\n" <> bindElInt <> "                if !(" <> predCode <> ") { __sp_idx = __sp_i; break; }\n            }\n            if __sp_idx == 0 { (crate::mk_int32_array(std::vec::Vec::new()), __sp_arr.clone()) } else if __sp_idx == __sp_ints.len() { (__sp_arr.clone(), crate::mk_int32_array(std::vec::Vec::new())) } else { (crate::mk_int32_array(__sp_ints[..__sp_idx].to_vec()), crate::mk_int32_array(__sp_ints[__sp_idx..].to_vec())) }\n        }\n" <>
                  "        purust_core::IntItems::Ints(__sp_ints) => {\n            let mut __sp_idx = __sp_ints.len();\n            for (__sp_i, &__sp_el) in __sp_ints.iter().enumerate() {\n" <> bindElInt <> "                if !(" <> predCode <> ") { __sp_idx = __sp_i; break; }\n            }\n            if __sp_idx == 0 { (crate::mk_int_array(std::vec::Vec::new()), __sp_arr.clone()) } else if __sp_idx == __sp_ints.len() { (__sp_arr.clone(), crate::mk_int_array(std::vec::Vec::new())) } else { (crate::mk_int_array(__sp_ints[..__sp_idx].to_vec()), crate::mk_int_array(__sp_ints[__sp_idx..].to_vec())) }\n        }\n"
                else "") <>
                "        purust_core::IntItems::Boxed(__sp_vals) => {\n            let mut __sp_idx = __sp_vals.len();\n            for (__sp_i, __sp_el) in __sp_vals.iter().enumerate() {\n" <> bindElBoxed <> "                if !(" <> predCode <> ") { __sp_idx = __sp_i; break; }\n            }\n            if __sp_idx == 0 { (crate::mk_array(std::vec::Vec::new()), __sp_arr.clone()) } else if __sp_idx == __sp_vals.len() { (__sp_arr.clone(), crate::mk_array(std::vec::Vec::new())) } else { (crate::mk_array(__sp_vals[..__sp_idx].to_vec()), crate::mk_array(__sp_vals[__sp_idx..].to_vec())) }\n        }\n" <>
                "        _ => {\n            let __sp_vals = __sp_arr.unwrap_array();\n            let mut __sp_idx = __sp_vals.len();\n            for (__sp_i, __sp_el) in __sp_vals.iter().enumerate() {\n" <> bindElBoxed <> "                if !(" <> predCode <> ") { __sp_idx = __sp_i; break; }\n            }\n            if __sp_idx == 0 { (crate::mk_array(std::vec::Vec::new()), __sp_arr.clone()) } else if __sp_idx == __sp_vals.len() { (__sp_arr.clone(), crate::mk_array(std::vec::Vec::new())) } else { (crate::mk_array(__sp_vals[..__sp_idx].to_vec()), crate::mk_array(__sp_vals[__sp_idx..].to_vec())) }\n        }\n    };\n    let mut __sp_rec = purust_core::Record_a::default();\n    __sp_rec.set_field(\"init\", __sp_init);\n    __sp_rec.set_field(\"rest\", __sp_rest);\n    purust_core::Value::Record_a(perceus_ptr::PerceusPtr::new(__sp_rec))\n}"
          in boxUnbox renames valueEnums globalClassFields currentMod appTy Any code
        Nothing -> "unimplemented!()"

    ZipWithArray { fn: fExpr, xs, ys } ->
      case extractDirectAbsParams 2 fExpr of
        Just (Tuple params body) ->
          let argTys = extractAllArgTypes (inferTypeExpr currentMod aritiesMap globalClassFields bound fExpr)
              p0 = fromMaybe "_" (Array.index params 0)
              p1 = fromMaybe "_" (Array.index params 1)
              t0 = fromMaybe Any (Array.index argTys 0)
              t1 = fromMaybe Any (Array.index argTys 1)
              b0 = if p0 /= "_" then Map.insert p0 t0 bound else bound
              loopBound = if p1 /= "_" then Map.insert p1 t1 b0 else b0
              outerFree = Set.delete p1 (Set.delete p0 (freeVariables body))
              loopAlive = Set.delete p1 (Set.delete p0 (Set.union alive outerFree))
              xsCode = boxToWithAlive Any bound (Set.union alive (Set.union (freeVariables ys) outerFree)) xs
              ysCode = boxToWithAlive Any bound (Set.union alive outerFree) ys
              outZwTy = unwrapType (inferTypeExpr currentMod aritiesMap globalClassFields loopBound body)
              outIsInt = outZwTy == Int
              outIsNum = outZwTy == Number
              outElemTy = if outIsInt then Int else if outIsNum then Number else Any
              outDecl = if outIsInt then "std::vec::Vec<i32>" else if outIsNum then "std::vec::Vec<f64>" else "std::vec::Vec<crate::UnknownType>"
              outWrap = if outIsInt then "crate::mk_int32_array(__zw_out)" else if outIsNum then "crate::mk_number_array(__zw_out)" else "crate::mk_array(__zw_out)"
              bodyCode = boxToWithAlive outElemTy loopBound loopAlive body
              outElemPush = if outIsInt then "(" <> bodyCode <> ") as i32" else bodyCode
              bindP0Int = if p0 /= "_" then if unwrapType t0 == Int then "            let mut " <> p0 <> ": i64 = __zw_x;\n" else "            let mut " <> p0 <> " = " <> boxUnbox renames valueEnums globalClassFields currentMod t0 Any "crate::mk_int(__zw_x)" <> ";\n" else ""
              bindP1Int = if p1 /= "_" then if unwrapType t1 == Int then "            let mut " <> p1 <> ": i64 = __zw_y;\n" else "            let mut " <> p1 <> " = " <> boxUnbox renames valueEnums globalClassFields currentMod t1 Any "crate::mk_int(__zw_y)" <> ";\n" else ""
              bindP0Num = if p0 /= "_" then if unwrapType t0 == Number then "            let mut " <> p0 <> ": f64 = __zw_x;\n" else "            let mut " <> p0 <> " = " <> boxUnbox renames valueEnums globalClassFields currentMod t0 Any "crate::mk_number(__zw_x)" <> ";\n" else ""
              bindP1Num = if p1 /= "_" then if unwrapType t1 == Number then "            let mut " <> p1 <> ": f64 = __zw_y;\n" else "            let mut " <> p1 <> " = " <> boxUnbox renames valueEnums globalClassFields currentMod t1 Any "crate::mk_number(__zw_y)" <> ";\n" else ""
              bindP0Gen = if p0 /= "_" then "            let mut " <> p0 <> " = " <> boxUnbox renames valueEnums globalClassFields currentMod t0 Any "__zw_a.array_get(__zw_i)" <> ";\n" else ""
              bindP1Gen = if p1 /= "_" then "            let mut " <> p1 <> " = " <> boxUnbox renames valueEnums globalClassFields currentMod t1 Any "__zw_b.array_get(__zw_i)" <> ";\n" else ""
              bothIntFriendly = (unwrapType t0 == Int || unwrapType t0 == Any) && (unwrapType t1 == Int || unwrapType t1 == Any)
              bothNumFriendly = (unwrapType t0 == Number || unwrapType t0 == Any) && (unwrapType t1 == Number || unwrapType t1 == Any)
              code =
                "{\n    let __zw_a = " <> xsCode <> ";\n    let __zw_b = " <> ysCode <> ";\n    let __zw_n = __zw_a.array_len().min(__zw_b.array_len());\n    let mut __zw_out: " <> outDecl <> " = std::vec::Vec::with_capacity(__zw_n);\n" <>
                (if bothIntFriendly || bothNumFriendly then
                  "    match (purust_core::IntItems::from(&__zw_a), purust_core::IntItems::from(&__zw_b)) {\n" <>
                  (if bothIntFriendly then
                    "        (purust_core::IntItems::Ints32(__zw_ai), purust_core::IntItems::Ints32(__zw_bi)) => {\n            for (&__zw_x32, &__zw_y32) in __zw_ai[..__zw_n].iter().zip(__zw_bi[..__zw_n].iter()) {\n                let __zw_x: i64 = __zw_x32 as i64;\n                let __zw_y: i64 = __zw_y32 as i64;\n" <> bindP0Int <> bindP1Int <> "                __zw_out.push(" <> outElemPush <> ");\n            }\n        }\n" <>
                    "        (purust_core::IntItems::Ints(__zw_ai), purust_core::IntItems::Ints(__zw_bi)) => {\n            for (&__zw_x, &__zw_y) in __zw_ai[..__zw_n].iter().zip(__zw_bi[..__zw_n].iter()) {\n" <> bindP0Int <> bindP1Int <> "                __zw_out.push(" <> outElemPush <> ");\n            }\n        }\n"
                  else "") <>
                  (if bothNumFriendly then "        (purust_core::IntItems::Numbers(__zw_an), purust_core::IntItems::Numbers(__zw_bn)) => {\n            for (&__zw_x, &__zw_y) in __zw_an[..__zw_n].iter().zip(__zw_bn[..__zw_n].iter()) {\n" <> bindP0Num <> bindP1Num <> "                __zw_out.push(" <> outElemPush <> ");\n            }\n        }\n" else "") <>
                  "        _ => {\n            for __zw_i in 0..__zw_n {\n" <> bindP0Gen <> bindP1Gen <> "                __zw_out.push(" <> outElemPush <> ");\n            }\n        }\n    }\n"
                else
                  "    for __zw_i in 0..__zw_n {\n" <> bindP0Gen <> bindP1Gen <> "        __zw_out.push(" <> outElemPush <> ");\n    }\n") <>
                "    " <> outWrap <> "\n}"
          in boxUnbox renames valueEnums globalClassFields currentMod appTy Any code
        Nothing -> "unimplemented!()"

    NubArray { ordKind, arr } ->
      let arrCode = boxToWithAlive Any bound alive arr
          hasherTy = "std::hash::BuildHasherDefault<purust_core::PurustFxHasher>"
          code = case ordKind of
            SortIntAsc ->
              "{\n    let __nub_arr = " <> arrCode <> ";\n    match purust_core::IntItems::from(&__nub_arr) {\n        purust_core::IntItems::Ints32(__nub_ints) => {\n            let mut __nub_seen: std::collections::HashSet<i32, " <> hasherTy <> "> = std::collections::HashSet::with_capacity_and_hasher(__nub_ints.len(), Default::default());\n            let mut __nub_out: std::vec::Vec<i32> = std::vec::Vec::with_capacity(__nub_ints.len());\n            for &__nub_x in __nub_ints.iter() { if __nub_seen.insert(__nub_x) { __nub_out.push(__nub_x); } }\n            crate::mk_int32_array(__nub_out)\n        }\n        purust_core::IntItems::Ints(__nub_ints) => {\n            let mut __nub_seen: std::collections::HashSet<i64, " <> hasherTy <> "> = std::collections::HashSet::with_capacity_and_hasher(__nub_ints.len(), Default::default());\n            let mut __nub_out: std::vec::Vec<i64> = std::vec::Vec::with_capacity(__nub_ints.len());\n            for &__nub_x in __nub_ints.iter() { if __nub_seen.insert(__nub_x) { __nub_out.push(__nub_x); } }\n            crate::mk_int_array(__nub_out)\n        }\n        _ => {\n            let mut __nub_seen: std::collections::HashSet<i64, " <> hasherTy <> "> = std::collections::HashSet::with_capacity_and_hasher(__nub_arr.array_len(), Default::default());\n            let mut __nub_out: std::vec::Vec<i64> = std::vec::Vec::with_capacity(__nub_arr.array_len());\n            for __nub_el in __nub_arr.array_iter() { let __nub_x = __nub_el.unwrap_int(); if __nub_seen.insert(__nub_x) { __nub_out.push(__nub_x); } }\n            crate::mk_int_array(__nub_out)\n        }\n    }\n}"
            SortIntDesc ->
              "{\n    let __nub_arr = " <> arrCode <> ";\n    match purust_core::IntItems::from(&__nub_arr) {\n        purust_core::IntItems::Ints32(__nub_ints) => {\n            let mut __nub_seen: std::collections::HashSet<i32, " <> hasherTy <> "> = std::collections::HashSet::with_capacity_and_hasher(__nub_ints.len(), Default::default());\n            let mut __nub_out: std::vec::Vec<i32> = std::vec::Vec::with_capacity(__nub_ints.len());\n            for &__nub_x in __nub_ints.iter() { if __nub_seen.insert(__nub_x) { __nub_out.push(__nub_x); } }\n            crate::mk_int32_array(__nub_out)\n        }\n        purust_core::IntItems::Ints(__nub_ints) => {\n            let mut __nub_seen: std::collections::HashSet<i64, " <> hasherTy <> "> = std::collections::HashSet::with_capacity_and_hasher(__nub_ints.len(), Default::default());\n            let mut __nub_out: std::vec::Vec<i64> = std::vec::Vec::with_capacity(__nub_ints.len());\n            for &__nub_x in __nub_ints.iter() { if __nub_seen.insert(__nub_x) { __nub_out.push(__nub_x); } }\n            crate::mk_int_array(__nub_out)\n        }\n        _ => {\n            let mut __nub_seen: std::collections::HashSet<i64, " <> hasherTy <> "> = std::collections::HashSet::with_capacity_and_hasher(__nub_arr.array_len(), Default::default());\n            let mut __nub_out: std::vec::Vec<i64> = std::vec::Vec::with_capacity(__nub_arr.array_len());\n            for __nub_el in __nub_arr.array_iter() { let __nub_x = __nub_el.unwrap_int(); if __nub_seen.insert(__nub_x) { __nub_out.push(__nub_x); } }\n            crate::mk_int_array(__nub_out)\n        }\n    }\n}"
            SortStrAsc ->
              "{\n    let __nub_arr = " <> arrCode <> ";\n    let __nub_vals = __nub_arr.unwrap_array();\n    let mut __nub_seen: std::collections::HashSet<&str, " <> hasherTy <> "> = std::collections::HashSet::with_capacity_and_hasher(__nub_vals.len(), Default::default());\n    let mut __nub_out: std::vec::Vec<crate::UnknownType> = std::vec::Vec::with_capacity(__nub_vals.len());\n    for __nub_el in __nub_vals.iter() { if __nub_seen.insert(__nub_el.unwrap_string_ref()) { __nub_out.push(__nub_el.clone()); } }\n    crate::mk_array(__nub_out)\n}"
            SortNumAsc ->
              "{\n    let __nub_arr = " <> arrCode <> ";\n    let __nub_vals = __nub_arr.unwrap_array();\n    let mut __nub_seen: std::collections::HashSet<u64, " <> hasherTy <> "> = std::collections::HashSet::with_capacity_and_hasher(__nub_vals.len(), Default::default());\n    let mut __nub_out: std::vec::Vec<crate::UnknownType> = std::vec::Vec::with_capacity(__nub_vals.len());\n    for __nub_el in __nub_vals.iter() { let __n = __nub_el.unwrap_number(); let __k = if __n == 0.0 { 0.0_f64.to_bits() } else if __n.is_nan() { f64::NAN.to_bits() } else { __n.to_bits() }; if __nub_seen.insert(__k) { __nub_out.push(__nub_el.clone()); } }\n    crate::mk_array(__nub_out)\n}"
      in boxUnbox renames valueEnums globalClassFields currentMod appTy Any code

    EqArray { elemKind, xs, ys } ->
      let xsCode = boxToWithAlive Any bound (Set.union alive (freeVariables ys)) xs
          ysCode = boxToWithAlive Any bound alive ys
          code = case elemKind of
            EqInt ->
              "{\n    let __eq_a = " <> xsCode <> ";\n    let __eq_b = " <> ysCode <> ";\n    match (purust_core::IntItems::from(&__eq_a), purust_core::IntItems::from(&__eq_b)) {\n        (purust_core::IntItems::Ints32(__ea), purust_core::IntItems::Ints32(__eb)) => purust_core::purust_slice_eq_i32(__ea.as_slice(), __eb.as_slice()),\n        (purust_core::IntItems::Ints(__ea), purust_core::IntItems::Ints(__eb)) => purust_core::purust_slice_eq_i64(__ea.as_slice(), __eb.as_slice()),\n        _ => { let __ea = __eq_a.array_iter(); let __eb = __eq_b.array_iter(); __ea.len() == __eb.len() && __ea.zip(__eb).all(|(__x, __y)| __x.unwrap_int() == __y.unwrap_int()) }\n    }\n}"
            EqString ->
              "{\n    let __eq_a = (" <> xsCode <> ").unwrap_array();\n    let __eq_b = (" <> ysCode <> ").unwrap_array();\n    __eq_a.len() == __eq_b.len() && __eq_a.iter().zip(__eq_b.iter()).all(|(__x, __y)| __x.unwrap_string_ref() == __y.unwrap_string_ref())\n}"
            EqNumber ->
              "{\n    let __eq_a = (" <> xsCode <> ").unwrap_array();\n    let __eq_b = (" <> ysCode <> ").unwrap_array();\n    __eq_a.len() == __eq_b.len() && __eq_a.iter().zip(__eq_b.iter()).all(|(__x, __y)| __x.unwrap_number() == __y.unwrap_number())\n}"
            EqBool ->
              "{\n    let __eq_a = (" <> xsCode <> ").unwrap_array();\n    let __eq_b = (" <> ysCode <> ").unwrap_array();\n    __eq_a.len() == __eq_b.len() && __eq_a.iter().zip(__eq_b.iter()).all(|(__x, __y)| __x.unwrap_bool() == __y.unwrap_bool())\n}"
            EqChar ->
              "{\n    let __eq_a = (" <> xsCode <> ").unwrap_array();\n    let __eq_b = (" <> ysCode <> ").unwrap_array();\n    __eq_a.len() == __eq_b.len() && __eq_a.iter().zip(__eq_b.iter()).all(|(__x, __y)| __x.unwrap_char() == __y.unwrap_char())\n}"
      in boxUnbox renames valueEnums globalClassFields currentMod appTy Boolean code

    FromFoldableIdentityArray arr ->
      boxToWithAlive appTy bound alive arr

    FromFoldableMapValuesArray mp ->
      let mapPfx = if currentMod == "Data_Map_Internal" then "crate::" else "Purs_Data_Map_Internal::"
          mapTy = ADT "Map" [ "Data", "Map", "Internal", "Map" ] []
          mCode = boxToWithAlive mapTy bound alive mp
      in boxUnbox renames valueEnums globalClassFields currentMod appTy Any ("{ let __mv_m = " <> mCode <> "; " <> mapPfx <> "__purust_map_values_to_array(__mv_m.as_ref()) }")

    UnfoldrArray { step, init } ->
      case extractDirectAbsParams 1 step of
        Just (Tuple params body) ->
          let argTys = extractAllArgTypes (inferTypeExpr currentMod aritiesMap globalClassFields bound step)
              sParam = fromMaybe "_" (Array.index params 0)
              sTy = fromMaybe Any (Array.index argTys 0)
              sTyStr = codegenExprTypeWithValueEnums valueEnums currentMod true sTy
              loopBound = if sParam /= "_" then Map.insert sParam sTy bound else bound
              outerFree = Set.delete sParam (freeVariables body)
              loopAlive = Set.delete sParam (Set.union alive outerFree)
              initCode = boxToWithAlive sTy bound (Set.union alive outerFree) init
              inferUnfoldEl curB expr = case stripCodegenWrappers expr of
                NeutralExpr (CtorSaturated _ _ (ProperName "Maybe") (Ident "Nothing") []) -> PayloadEmpty
                NeutralExpr (CtorSaturated _ _ (ProperName "Maybe") (Ident "Just") [ Tuple _ tup ]) ->
                  case stripCodegenWrappers tup of
                    NeutralExpr (CtorSaturated _ _ (ProperName "Tuple") (Ident "Tuple") [ Tuple _ el, Tuple _ _ ]) ->
                      PayloadType (unwrapType (inferTypeExpr currentMod aritiesMap globalClassFields curB el))
                    _ -> PayloadOpaque
                NeutralExpr (Branch bs def) ->
                  Array.foldl (\acc (Pair _ b) -> mergePayload acc (inferUnfoldEl curB b)) (inferUnfoldEl curB def) (NonEmptyArray.toArray bs)
                NeutralExpr (Let mbId lvl v b) ->
                  let nm = case mbId of
                        Just (Ident n) -> sanitizeIdent n
                        Nothing -> "lvl_" <> show (unwrap lvl)
                      vTy = inferTypeExpr currentMod aritiesMap globalClassFields curB v
                  in inferUnfoldEl (Map.insert nm vTy curB) b
                NeutralExpr (Fail _) -> PayloadEmpty
                _ -> PayloadOpaque
              outUnfoldPayload = inferUnfoldEl loopBound body
              outIsInt = case outUnfoldPayload of
                PayloadType Int -> true
                _ -> false
              outIsNum = case outUnfoldPayload of
                PayloadType Number -> true
                _ -> false
              outElemTy = if outIsInt then Int else if outIsNum then Number else Any
              outDecl = if outIsInt then "std::vec::Vec<i64>" else if outIsNum then "std::vec::Vec<f64>" else "std::vec::Vec<crate::UnknownType>"
              outWrap = if outIsInt then "crate::mk_int_array(__uf_out)" else if outIsNum then "crate::mk_number_array(__uf_out)" else "crate::mk_array(__uf_out)"
              genStep curBound curAlive stepExpr = case stripCodegenWrappers stepExpr of
                NeutralExpr (CtorSaturated _ _ (ProperName "Maybe") (Ident "Nothing") []) -> "break;"
                NeutralExpr (CtorSaturated _ _ (ProperName "Maybe") (Ident "Just") [ Tuple _ tup ]) ->
                  case stripCodegenWrappers tup of
                    NeutralExpr (CtorSaturated _ _ (ProperName "Tuple") (Ident "Tuple") [ Tuple _ el, Tuple _ next ]) ->
                      let elCode = boxToWithAlive outElemTy curBound (Set.union curAlive (freeVariables next)) el
                          nextCode = boxToWithAlive sTy curBound curAlive next
                      in "{ let __uf_el = " <> elCode <> "; __uf_out.push(__uf_el); __uf_state = " <> nextCode <> "; continue; }"
                    _ ->
                      let tCode = boxToWithAlive tupleAdt curBound curAlive tup
                      in "{ let __uf_t: std::rc::Rc<" <> tuplePrefix <> "Tuple> = " <> tCode <> "; let " <> tuplePrefix <> "Tuple::Tuple(__uf_a, __uf_b) = __uf_t.as_ref(); __uf_out.push(" <> boxUnbox renames valueEnums globalClassFields currentMod outElemTy Any "__uf_a.clone()" <> "); __uf_state = " <> boxUnbox renames valueEnums globalClassFields currentMod sTy Any "__uf_b.clone()" <> "; continue; }"
                NeutralExpr (Branch bs def) ->
                  let bsArr = NonEmptyArray.toArray bs
                      parts = Array.mapWithIndex (\i (Pair c b) ->
                        let rest = Array.drop (i + 1) bsArr
                            vRest = Array.foldl (\acc (Pair rc rb) -> Set.union acc (Set.union (freeVariables rc) (freeVariables rb))) (freeVariables def) rest
                            cCode = boxToWithAlive Boolean curBound (Set.union curAlive (Set.union (freeVariables b) vRest)) c
                        in "if " <> cCode <> " { " <> genStep curBound curAlive b <> " }"
                      ) bsArr
                  in String.joinWith " else " parts <> " else { " <> genStep curBound curAlive def <> " }"
                NeutralExpr (Let mbId lvl v b) ->
                  let nm = case mbId of
                        Just (Ident n) -> sanitizeIdent n
                        Nothing -> "lvl_" <> show (unwrap lvl)
                      bVars = freeVariables b
                      vCode = emitExpr renames valueEnums currentMod allZeroArity reuseContext Nothing aritiesMap globalClassFields curBound (Set.union curAlive bVars) false v
                      vTy = inferTypeExpr currentMod aritiesMap globalClassFields curBound v
                      dead = if Set.member nm bVars then "" else "drop(" <> nm <> "); "
                  in "{ let mut " <> nm <> " = " <> vCode <> "; " <> dead <> genStep (Map.insert nm vTy curBound) curAlive b <> " }"
                NeutralExpr (Fail _) -> "unimplemented!()"
                _ ->
                  let mCode = boxToWithAlive maybeAdt curBound curAlive stepExpr
                  in "{ let __uf_m: std::rc::Rc<" <> maybePrefix <> "Maybe> = " <> mCode <> "; match __uf_m.as_ref() { " <> maybePrefix <> "Maybe::Nothing => break, " <> maybePrefix <> "Maybe::Just(__uf_j) => { let __uf_t = __uf_j.unwrap_class_shared::<" <> tuplePrefix <> "Tuple>(); let " <> tuplePrefix <> "Tuple::Tuple(__uf_a, __uf_b) = __uf_t.as_ref(); __uf_out.push(" <> boxUnbox renames valueEnums globalClassFields currentMod outElemTy Any "__uf_a.clone()" <> "); __uf_state = " <> boxUnbox renames valueEnums globalClassFields currentMod sTy Any "__uf_b.clone()" <> "; continue; } } }"
              bindState = if sParam /= "_" then "        let mut " <> sParam <> ": " <> sTyStr <> " = __uf_state;\n" else "        drop(__uf_state);\n"
              stepCode = genStep loopBound loopAlive body
              fallbackLoop initExpr =
                "{\n    let mut __uf_state: " <> sTyStr <> " = " <> initExpr <> ";\n    let mut __uf_out: " <> outDecl <> " = std::vec::Vec::new();\n    loop {\n" <> bindState <> "        " <> stepCode <> "\n    }\n    " <> outWrap <> "\n}"
              countedRangeCode =
                if unwrapType sTy /= Int || sParam == "_" then Nothing
                else
                  let isNothingE e = case stripCodegenWrappers e of
                        NeutralExpr (CtorSaturated _ _ (ProperName "Maybe") (Ident "Nothing") []) -> true
                        _ -> false
                      matchJustTup e = case stripCodegenWrappers e of
                        NeutralExpr (CtorSaturated _ _ (ProperName "Maybe") (Ident "Just") [ Tuple _ t ]) ->
                          case stripCodegenWrappers t of
                            NeutralExpr (CtorSaturated _ _ (ProperName "Tuple") (Ident "Tuple") [ Tuple _ el, Tuple _ nxt ]) ->
                              Just { el, nxt }
                            _ -> Nothing
                        _ -> Nothing
                      extractPosStep nxt = case stripCodegenWrappers nxt of
                        NeutralExpr (PrimOp (Op2 (OpIntNum OpAdd) a b)) -> case stripCodegenWrappers a, stripCodegenWrappers b of
                          _, NeutralExpr (Lit (LitInt k)) | localVarName a == Just sParam && k > 0 && k <= 1000000 -> Just k
                          NeutralExpr (Lit (LitInt k)), _ | localVarName b == Just sParam && k > 0 && k <= 1000000 -> Just k
                          _, _ -> Nothing
                        _ -> Nothing
                      extractUpper stopOnTrue cond = case stripCodegenWrappers cond of
                        NeutralExpr (PrimOp (Op2 (OpIntOrd op) a b))
                          | localVarName a == Just sParam && not (Set.member sParam (freeVariables b)) ->
                              case stopOnTrue, op of
                                true, OpGt -> Just { hi: b, inclusive: true }
                                true, OpGte -> Just { hi: b, inclusive: false }
                                false, OpLte -> Just { hi: b, inclusive: true }
                                false, OpLt -> Just { hi: b, inclusive: false }
                                _, _ -> Nothing
                          | localVarName b == Just sParam && not (Set.member sParam (freeVariables a)) ->
                              case stopOnTrue, op of
                                true, OpLt -> Just { hi: a, inclusive: true }
                                true, OpLte -> Just { hi: a, inclusive: false }
                                false, OpGte -> Just { hi: a, inclusive: true }
                                false, OpGt -> Just { hi: a, inclusive: false }
                                _, _ -> Nothing
                        _ -> Nothing
                  in case stripCodegenWrappers body of
                    NeutralExpr (Branch bs def)
                      | [ Pair cond arm ] <- NonEmptyArray.toArray bs ->
                          let matched =
                                if isNothingE arm then do
                                  jt <- matchJustTup def
                                  st <- extractPosStep jt.nxt
                                  ub <- extractUpper true cond
                                  pure { el: jt.el, step: st, hi: ub.hi, inclusive: ub.inclusive }
                                else if isNothingE def then do
                                  jt <- matchJustTup arm
                                  st <- extractPosStep jt.nxt
                                  ub <- extractUpper false cond
                                  pure { el: jt.el, step: st, hi: ub.hi, inclusive: ub.inclusive }
                                else Nothing
                          in case matched of
                            Just r ->
                              let hiCode = boxToWithAlive Int bound (Set.union alive outerFree) r.hi
                                  elCode = boxToWithAlive outElemTy loopBound loopAlive r.el
                                  cmpStr = if r.inclusive then "__uf_lo <= __uf_hi" else "__uf_lo < __uf_hi"
                                  diffStr = if r.inclusive then "(__uf_hi as i128) - (__uf_lo as i128)" else "(__uf_hi as i128) - 1 - (__uf_lo as i128)"
                                  stepStr = show r.step
                                  valExpr = if r.step == 1 then "__uf_lo + (__uf_k as i64)" else "__uf_lo + (__uf_k as i64) * " <> stepStr <> "_i64"
                              in Just $
                                "{\n    let __uf_lo: i64 = " <> initCode <> ";\n" <>
                                "    let __uf_hi: i64 = " <> hiCode <> ";\n" <>
                                "    if __uf_lo >= (i32::MIN as i64) && __uf_hi <= (i32::MAX as i64) - " <> stepStr <> "_i64 {\n" <>
                                "        let __uf_n: usize = if " <> cmpStr <> " { ((" <> diffStr <> ") / " <> stepStr <> "_i128 + 1) as usize } else { 0 };\n" <>
                                "        let __uf_out: " <> outDecl <> " = (0..__uf_n).map(|__uf_k| {\n" <>
                                "            let mut " <> sParam <> ": i64 = " <> valExpr <> ";\n" <>
                                "            " <> elCode <> "\n" <>
                                "        }).collect();\n" <>
                                "        " <> outWrap <> "\n" <>
                                "    } else " <> fallbackLoop "__uf_lo" <> "\n}"
                            Nothing -> Nothing
                    _ -> Nothing
              code = fromMaybe (fallbackLoop initCode) countedRangeCode
          in boxUnbox renames valueEnums globalClassFields currentMod appTy Any code
        Nothing -> "unimplemented!()"

    TraverseArray { kind, withIndex, fn: fExpr, arr } ->
      let
        arity = if withIndex then 2 else 1
        arrCode = boxToWithAlive Any bound (Set.union alive (freeVariables fExpr)) arr
        label = "'__purust_trav"
        inferTravPayload curB expr = case kind of
          ArrayMonadEffect ->
            let inferEff curB' e = case stripCodegenWrappers e of
                  NeutralExpr (EffectPure v) ->
                    PayloadType (unwrapType (inferTypeExpr currentMod aritiesMap globalClassFields curB' v))
                  NeutralExpr (EffectBind mbId lvl v b) ->
                    let nm = case mbId of
                          Just (Ident n) -> sanitizeIdent n
                          Nothing -> "lvl_" <> show (unwrap lvl)
                        vTy = case unwrapType (inferTypeExpr currentMod aritiesMap globalClassFields curB' v) of
                          ADT _ _ [t] -> t
                          _ -> Any
                    in inferEff (Map.insert nm vTy curB') b
                  NeutralExpr (App fn args)
                    | Just fnNm <- directCallName currentMod fn
                    , fnNm == "Effect_Ref_modifyImpl" || fnNm == "Control_Monad_ST_Internal_modifyImpl"
                    , [ cb, _ ] <- NonEmptyArray.toArray args
                    , NeutralExpr (Abs ps cbBody) <- stripCodegenWrappers cb
                    , [ Tuple mbId lvl ] <- NonEmptyArray.toArray ps
                    , Just sv <- extractStateValueBody cbBody ->
                        let pName = case mbId of
                              Just (Ident n) -> sanitizeIdent n
                              Nothing -> "lvl_" <> show (unwrap lvl)
                            cbTy = inferTypeExpr currentMod aritiesMap globalClassFields curB' cb
                            pTy = fromMaybe Any (Array.head (extractAllArgTypes cbTy))
                            b0 = if pName == "_" then curB' else Map.insert pName pTy curB'
                            b1 = Array.foldl (\acc l -> Map.insert l.name (inferTypeExpr currentMod aritiesMap globalClassFields acc l.val) acc) b0 sv.lets
                        in PayloadType (unwrapType (inferTypeExpr currentMod aritiesMap globalClassFields b1 sv.valueExpr))
                  _ -> PayloadOpaque
            in inferEff curB (stripEffectLambda expr)
          ArrayMonadMaybe -> case stripCodegenWrappers expr of
            NeutralExpr (CtorSaturated _ _ (ProperName "Maybe") (Ident "Just") [ Tuple _ v ]) ->
              PayloadType (unwrapType (inferTypeExpr currentMod aritiesMap globalClassFields curB v))
            NeutralExpr (CtorSaturated _ _ (ProperName "Maybe") (Ident "Nothing") []) -> PayloadEmpty
            NeutralExpr (Branch bs def) ->
              Array.foldl (\acc (Pair _ b) -> mergePayload acc (inferTravPayload curB b)) (inferTravPayload curB def) (NonEmptyArray.toArray bs)
            NeutralExpr (Let mbId lvl v b) ->
              let nm = case mbId of
                    Just (Ident n) -> sanitizeIdent n
                    Nothing -> "lvl_" <> show (unwrap lvl)
                  vTy = inferTypeExpr currentMod aritiesMap globalClassFields curB v
              in inferTravPayload (Map.insert nm vTy curB) b
            NeutralExpr (Fail _) -> PayloadEmpty
            _ -> PayloadOpaque
          ArrayMonadEither -> case stripCodegenWrappers expr of
            NeutralExpr (CtorSaturated _ _ (ProperName "Either") (Ident "Right") [ Tuple _ v ]) ->
              PayloadType (unwrapType (inferTypeExpr currentMod aritiesMap globalClassFields curB v))
            NeutralExpr (CtorSaturated _ _ (ProperName "Either") (Ident "Left") [ Tuple _ _ ]) -> PayloadEmpty
            NeutralExpr (Branch bs def) ->
              Array.foldl (\acc (Pair _ b) -> mergePayload acc (inferTravPayload curB b)) (inferTravPayload curB def) (NonEmptyArray.toArray bs)
            NeutralExpr (Let mbId lvl v b) ->
              let nm = case mbId of
                    Just (Ident n) -> sanitizeIdent n
                    Nothing -> "lvl_" <> show (unwrap lvl)
                  vTy = inferTypeExpr currentMod aritiesMap globalClassFields curB v
              in inferTravPayload (Map.insert nm vTy curB) b
            NeutralExpr (Fail _) -> PayloadEmpty
            _ -> PayloadOpaque
        genEffVal stepReuse outElemTy curBound curAlive stepExpr =
          let realEff = stripEffectLambda stepExpr
              canDirectScalar = outElemTy == Int && executesInEffectBlock currentMod realEff && case stripCodegenWrappers realEff of
                NeutralExpr (EffectPure _) -> true
                NeutralExpr (App fn args) -> isJust (inlineRefModifyCall currentMod fn (NonEmptyArray.toArray args))
                _ -> false
          in if canDirectScalar then
               emitExpr renames valueEnums currentMod allZeroArity (stepReuse { targetUnboxedEffScalar = Just Int }) Nothing aritiesMap globalClassFields curBound curAlive true realEff
             else
               let effCode =
                     if executesInEffectBlock currentMod realEff then
                       emitExpr renames valueEnums currentMod allZeroArity stepReuse Nothing aritiesMap globalClassFields curBound curAlive true realEff
                     else
                       evalEffectCode (boxToWithAlive Any curBound curAlive realEff)
               in if outElemTy == Int then "(" <> effCode <> ").unwrap_int()" else effCode
        genStep stepReuse outElemTy curBound curAlive stepExpr = case kind of
          ArrayMonadEffect ->
            "__trav_out.push(" <> genEffVal stepReuse outElemTy curBound curAlive stepExpr <> ");"
          ArrayMonadMaybe -> case stripCodegenWrappers stepExpr of
            NeutralExpr (CtorSaturated _ _ (ProperName "Maybe") (Ident "Just") [ Tuple _ v ]) ->
              "__trav_out.push(" <> boxToWithAlive outElemTy curBound curAlive v <> ");"
            NeutralExpr (CtorSaturated _ _ (ProperName "Maybe") (Ident "Nothing") []) ->
              "break " <> label <> " std::rc::Rc::new(" <> maybePrefix <> "Maybe::Nothing);"
            NeutralExpr (Branch bs def) ->
              let bsArr = NonEmptyArray.toArray bs
                  parts = Array.mapWithIndex (\i (Pair c b) ->
                    let rest = Array.drop (i + 1) bsArr
                        vRest = Array.foldl (\acc (Pair rc rb) -> Set.union acc (Set.union (freeVariables rc) (freeVariables rb))) (freeVariables def) rest
                        cCode = boxToWithAlive Boolean curBound (Set.union curAlive (Set.union (freeVariables b) vRest)) c
                    in "if " <> cCode <> " { " <> genStep stepReuse outElemTy curBound curAlive b <> " }"
                  ) bsArr
              in String.joinWith " else " parts <> " else { " <> genStep stepReuse outElemTy curBound curAlive def <> " }"
            NeutralExpr (Let mbId lvl v b) ->
              let nm = case mbId of
                    Just (Ident n) -> sanitizeIdent n
                    Nothing -> "lvl_" <> show (unwrap lvl)
                  bVars = freeVariables b
                  vCode = emitExpr renames valueEnums currentMod allZeroArity stepReuse Nothing aritiesMap globalClassFields curBound (Set.union curAlive bVars) false v
                  vTy = inferTypeExpr currentMod aritiesMap globalClassFields curBound v
                  dead = if Set.member nm bVars then "" else "drop(" <> nm <> "); "
              in "{ let mut " <> nm <> " = " <> vCode <> "; " <> dead <> genStep stepReuse outElemTy (Map.insert nm vTy curBound) curAlive b <> " }"
            NeutralExpr (Fail _) -> "unimplemented!()"
            _ ->
              let mCode = boxToWithAlive maybeAdt curBound curAlive stepExpr
              in "{ let __tm: std::rc::Rc<" <> maybePrefix <> "Maybe> = " <> mCode <> "; match __tm.as_ref() { " <> maybePrefix <> "Maybe::Just(__tv) => __trav_out.push(__tv.clone()), " <> maybePrefix <> "Maybe::Nothing => break " <> label <> " std::rc::Rc::new(" <> maybePrefix <> "Maybe::Nothing), } }"
          ArrayMonadEither -> case stripCodegenWrappers stepExpr of
            NeutralExpr (CtorSaturated _ _ (ProperName "Either") (Ident "Right") [ Tuple _ v ]) ->
              "__trav_out.push(" <> boxToWithAlive outElemTy curBound curAlive v <> ");"
            NeutralExpr (CtorSaturated _ _ (ProperName "Either") (Ident "Left") [ Tuple _ e ]) ->
              "break " <> label <> " std::rc::Rc::new(" <> eitherPrefix <> "Either::Left(" <> boxToWithAlive Any curBound curAlive e <> "));"
            NeutralExpr (Branch bs def) ->
              let bsArr = NonEmptyArray.toArray bs
                  parts = Array.mapWithIndex (\i (Pair c b) ->
                    let rest = Array.drop (i + 1) bsArr
                        vRest = Array.foldl (\acc (Pair rc rb) -> Set.union acc (Set.union (freeVariables rc) (freeVariables rb))) (freeVariables def) rest
                        cCode = boxToWithAlive Boolean curBound (Set.union curAlive (Set.union (freeVariables b) vRest)) c
                    in "if " <> cCode <> " { " <> genStep stepReuse outElemTy curBound curAlive b <> " }"
                  ) bsArr
              in String.joinWith " else " parts <> " else { " <> genStep stepReuse outElemTy curBound curAlive def <> " }"
            NeutralExpr (Let mbId lvl v b) ->
              let nm = case mbId of
                    Just (Ident n) -> sanitizeIdent n
                    Nothing -> "lvl_" <> show (unwrap lvl)
                  bVars = freeVariables b
                  vCode = emitExpr renames valueEnums currentMod allZeroArity stepReuse Nothing aritiesMap globalClassFields curBound (Set.union curAlive bVars) false v
                  vTy = inferTypeExpr currentMod aritiesMap globalClassFields curBound v
                  dead = if Set.member nm bVars then "" else "drop(" <> nm <> "); "
              in "{ let mut " <> nm <> " = " <> vCode <> "; " <> dead <> genStep stepReuse outElemTy (Map.insert nm vTy curBound) curAlive b <> " }"
            NeutralExpr (Fail _) -> "unimplemented!()"
            _ ->
              let eCode = boxToWithAlive eitherAdt curBound curAlive stepExpr
              in "{ let __te: std::rc::Rc<" <> eitherPrefix <> "Either> = " <> eCode <> "; match __te.as_ref() { " <> eitherPrefix <> "Either::Right(__tv) => __trav_out.push(__tv.clone()), " <> eitherPrefix <> "Either::Left(__tl) => break " <> label <> " std::rc::Rc::new(" <> eitherPrefix <> "Either::Left(__tl.clone())), } }"
        wrapResult outWrap bodyStmt = case kind of
          ArrayMonadMaybe ->
            boxUnbox renames valueEnums globalClassFields currentMod appTy maybeAdt
              (label <> ": {\n" <> bodyStmt <> "\n    std::rc::Rc::new(" <> maybePrefix <> "Maybe::Just(" <> outWrap <> "))\n}")
          ArrayMonadEither ->
            boxUnbox renames valueEnums globalClassFields currentMod appTy eitherAdt
              (label <> ": {\n" <> bodyStmt <> "\n    std::rc::Rc::new(" <> eitherPrefix <> "Either::Right(" <> outWrap <> "))\n}")
          ArrayMonadEffect ->
            "{\n" <> bodyStmt <> "\n    " <> outWrap <> "\n}"
      in case extractAbsParams arity fExpr of
        Just (Tuple params body) ->
          let argTys = extractAllArgTypes (inferTypeExpr currentMod aritiesMap globalClassFields bound fExpr)
              idxParam = if withIndex then fromMaybe "_" (Array.index params 0) else "_"
              elParam = fromMaybe "_" (Array.index params (if withIndex then 1 else 0))
              elTy = fromMaybe Any (Array.index argTys (if withIndex then 1 else 0))
              loopBound0 = if withIndex && idxParam /= "_" then Map.insert idxParam Int bound else bound
              loopBound = if elParam /= "_" then Map.insert elParam elTy loopBound0 else loopBound0
              outerFree = Set.delete elParam (Set.delete idxParam (freeVariables body))
              loopAlive = Set.delete elParam (Set.delete idxParam (Set.union alive outerFree))
              outIsInt = case inferTravPayload loopBound body of
                PayloadType Int -> true
                _ -> false
              outElemTy = if outIsInt then Int else Any
              outDecl = if outIsInt then "std::vec::Vec<i64>" else "std::vec::Vec<crate::UnknownType>"
              outWrap = if outIsInt then "crate::mk_int_array(__trav_out)" else "crate::mk_array(__trav_out)"
              bindIdx = if withIndex && idxParam /= "_" then "            let mut " <> idxParam <> ": i64 = __trav_i as i64;\n" else ""
              bindElBoxed = if elParam /= "_" then "            let mut " <> elParam <> " = " <> boxUnbox renames valueEnums globalClassFields currentMod elTy Any "__trav_el" <> ";\n" else ""
              bindElInt = if elParam /= "_" then if unwrapType elTy == Int then "            let mut " <> elParam <> ": i64 = __trav_el;\n" else "            let mut " <> elParam <> " = " <> boxUnbox renames valueEnums globalClassFields currentMod elTy Any "crate::mk_int(__trav_el)" <> ";\n" else ""
              emitLoopWith stepReuse =
                case kind of
                  ArrayMonadEffect | unwrapType elTy == Int || unwrapType elTy == Any ->
                    let effVal = genEffVal stepReuse outElemTy loopBound loopAlive body
                        int32MapExpr =
                          if withIndex then
                            "__trav_ints.iter().enumerate().map(|(__trav_i, &__trav_el32)| {\n            let __trav_el: i64 = __trav_el32 as i64;\n" <> bindIdx <> bindElInt <> "            " <> effVal <> "\n        }).collect()"
                          else
                            "__trav_ints.iter().map(|&__trav_el32| {\n            let __trav_el: i64 = __trav_el32 as i64;\n" <> bindElInt <> "            " <> effVal <> "\n        }).collect()"
                        intMapExpr =
                          if withIndex then
                            "__trav_ints.iter().enumerate().map(|(__trav_i, &__trav_el)| {\n" <> bindIdx <> bindElInt <> "            " <> effVal <> "\n        }).collect()"
                          else
                            "__trav_ints.iter().map(|&__trav_el| {\n" <> bindElInt <> "            " <> effVal <> "\n        }).collect()"
                        boxedLoop =
                          if withIndex then
                            "        let mut __trav_out: " <> outDecl <> " = std::vec::Vec::with_capacity(__trav_arr.array_len());\n        for (__trav_i, __trav_el) in __trav_arr.array_iter().enumerate() {\n" <> bindIdx <> bindElBoxed <> "            __trav_out.push(" <> effVal <> ");\n        }\n        __trav_out"
                          else
                            "        let mut __trav_out: " <> outDecl <> " = std::vec::Vec::with_capacity(__trav_arr.array_len());\n        for __trav_el in __trav_arr.array_iter() {\n" <> bindElBoxed <> "            __trav_out.push(" <> effVal <> ");\n        }\n        __trav_out"
                    in "    let __trav_out: " <> outDecl <> " = match purust_core::IntItems::from(&__trav_arr) {\n        purust_core::IntItems::Ints32(__trav_ints) => " <> int32MapExpr <> ",\n        purust_core::IntItems::Ints(__trav_ints) => " <> intMapExpr <> ",\n        _ => {\n" <> boxedLoop <> "\n        }\n    };"
                  _ ->
                    let stepCode = genStep stepReuse outElemTy loopBound loopAlive body
                        int32Loop =
                          if withIndex then
                            "        for (__trav_i, &__trav_el32) in __trav_ints.iter().enumerate() {\n            let __trav_el: i64 = __trav_el32 as i64;\n" <> bindIdx <> bindElInt <> "            " <> stepCode <> "\n        }"
                          else
                            "        for &__trav_el32 in __trav_ints.iter() {\n            let __trav_el: i64 = __trav_el32 as i64;\n" <> bindElInt <> "            " <> stepCode <> "\n        }"
                        intLoop =
                          if withIndex then
                            "        for (__trav_i, &__trav_el) in __trav_ints.iter().enumerate() {\n" <> bindIdx <> bindElInt <> "            " <> stepCode <> "\n        }"
                          else
                            "        for &__trav_el in __trav_ints.iter() {\n" <> bindElInt <> "            " <> stepCode <> "\n        }"
                        boxedLoop =
                          if withIndex then
                            "        for (__trav_i, __trav_el) in __trav_arr.array_iter().enumerate() {\n" <> bindIdx <> bindElBoxed <> "            " <> stepCode <> "\n        }"
                          else
                            "        for __trav_el in __trav_arr.array_iter() {\n" <> bindElBoxed <> "            " <> stepCode <> "\n        }"
                    in "    let mut __trav_out: " <> outDecl <> " = std::vec::Vec::with_capacity(__trav_arr.array_len());\n" <>
                       (if unwrapType elTy == Int || unwrapType elTy == Any then
                         "    match purust_core::IntItems::from(&__trav_arr) {\n        purust_core::IntItems::Ints32(__trav_ints) => {\n" <> int32Loop <> "\n        }\n        purust_core::IntItems::Ints(__trav_ints) => {\n" <> intLoop <> "\n        }\n        _ => {\n" <> boxedLoop <> "\n        }\n    }"
                       else boxedLoop)
          in case kind of
            ArrayMonadEffect ->
              let loopParamSet = Set.fromFoldable (Array.filter (_ /= "_") [ idxParam, elParam ])
              in "{\n    let __trav_arr = " <> arrCode <> ";\n    " <>
                 wrapClosedLoopCell valueEnums currentMod reuseContext aritiesMap globalClassFields loopBound loopParamSet (stripEffectLambda body)
                   (\effReuse _ -> "{\n" <> emitLoopWith effReuse <> "\n    " <> outWrap <> "\n}") <>
                 "\n}"
            _ -> wrapResult outWrap ("    let __trav_arr = " <> arrCode <> ";\n" <> emitLoopWith reuseContext)
        Nothing ->
          let fnExpectedTy = if withIndex then Func [ Int, Any ] Any else Func [ Any ] Any
              fnCode = boxTo fnExpectedTy bound fExpr
              callExpr = if withIndex then "(__trav_fn)(__trav_i as i64, __trav_el)" else "(__trav_fn)(__trav_el)"
              stepStmt = case kind of
                ArrayMonadMaybe ->
                  "{ let __tm = (" <> callExpr <> ").unwrap_class_shared::<" <> maybePrefix <> "Maybe>(); match __tm.as_ref() { " <> maybePrefix <> "Maybe::Just(__tv) => __trav_out.push(__tv.clone()), " <> maybePrefix <> "Maybe::Nothing => break " <> label <> " std::rc::Rc::new(" <> maybePrefix <> "Maybe::Nothing), } }"
                ArrayMonadEither ->
                  "{ let __te = (" <> callExpr <> ").unwrap_class_shared::<" <> eitherPrefix <> "Either>(); match __te.as_ref() { " <> eitherPrefix <> "Either::Right(__tv) => __trav_out.push(__tv.clone()), " <> eitherPrefix <> "Either::Left(__tl) => break " <> label <> " std::rc::Rc::new(" <> eitherPrefix <> "Either::Left(__tl.clone())), } }"
                ArrayMonadEffect ->
                  "__trav_out.push(" <> evalEffectCode callExpr <> ");"
              loopStmt =
                "    let __trav_arr = " <> arrCode <> ";\n" <>
                "    let __trav_fn = " <> fnCode <> ";\n" <>
                "    let mut __trav_out: std::vec::Vec<crate::UnknownType> = std::vec::Vec::with_capacity(__trav_arr.array_len());\n" <>
                "    for (__trav_i, __trav_el) in __trav_arr.array_iter().enumerate() {\n        " <> stepStmt <> "\n    }"
          in wrapResult "crate::mk_array(__trav_out)" loopStmt

    FoldMArray { kind, fn: fExpr, init, arr } ->
      let
        label = "'__purust_foldm"
        fnArgTys = extractAllArgTypes (inferTypeExpr currentMod aritiesMap globalClassFields bound fExpr)
        accTy = fromMaybe Any (Array.index fnArgTys 0)
        accTyStr = codegenExprTypeWithValueEnums valueEnums currentMod true accTy
        initCode = boxToWithAlive accTy bound (Set.union alive (Set.union (freeVariables fExpr) (freeVariables arr))) init
        arrCode = boxToWithAlive Any bound (Set.union alive (freeVariables fExpr)) arr
        genStep curReuse curBound curAlive stepExpr = case kind of
          ArrayMonadEffect ->
            let realEff = stripEffectLambda stepExpr
                unboxedEffInt curB e = case stripCodegenWrappers e of
                  NeutralExpr (EffectDefer inner) -> unboxedEffInt curB inner
                  NeutralExpr (EffectPure pureV) ->
                    let raw = emitExpr renames valueEnums currentMod allZeroArity curReuse Nothing aritiesMap globalClassFields curB curAlive false pureV
                    in Just (boxUnbox renames valueEnums globalClassFields currentMod Int (inferTypeExpr currentMod aritiesMap globalClassFields curB pureV) raw)
                  NeutralExpr (EffectBind mbId lvl v cont) ->
                    let bn = case mbId of
                          Just (Ident n) -> sanitizeIdent n
                          Nothing -> "lvl_" <> show (unwrap lvl)
                        rv = stripEffectLambda v
                    in case matchIntRefRead currentMod curReuse rv of
                      Just valVar ->
                        map (\rest -> "{ let mut " <> bn <> ": i64 = " <> valVar <> "; " <> rest <> " }") (unboxedEffInt (Map.insert bn Int curB) cont)
                      Nothing -> Nothing
                  _ -> Nothing
            in case if unwrapType accTy == Int then unboxedEffInt curBound realEff else Nothing of
              Just intCode -> "__fm_acc = " <> intCode <> ";"
              Nothing ->
                let effCode =
                      if executesInEffectBlock currentMod realEff then
                        emitExpr renames valueEnums currentMod allZeroArity curReuse Nothing aritiesMap globalClassFields curBound curAlive true realEff
                      else
                        evalEffectCode (boxToWithAlive Any curBound curAlive realEff)
                in "__fm_acc = " <> boxUnbox renames valueEnums globalClassFields currentMod accTy Any effCode <> ";"
          ArrayMonadMaybe -> case stripCodegenWrappers stepExpr of
            NeutralExpr (CtorSaturated _ _ (ProperName "Maybe") (Ident "Just") [ Tuple _ v ]) ->
              "__fm_acc = " <> boxToWithAlive accTy curBound curAlive v <> ";"
            NeutralExpr (CtorSaturated _ _ (ProperName "Maybe") (Ident "Nothing") []) ->
              "break " <> label <> " std::rc::Rc::new(" <> maybePrefix <> "Maybe::Nothing);"
            NeutralExpr (Branch bs def) ->
              let bsArr = NonEmptyArray.toArray bs
                  parts = Array.mapWithIndex (\i (Pair c b) ->
                    let rest = Array.drop (i + 1) bsArr
                        vRest = Array.foldl (\acc (Pair rc rb) -> Set.union acc (Set.union (freeVariables rc) (freeVariables rb))) (freeVariables def) rest
                        cCode = boxToWithAlive Boolean curBound (Set.union curAlive (Set.union (freeVariables b) vRest)) c
                    in "if " <> cCode <> " { " <> genStep curReuse curBound curAlive b <> " }"
                  ) bsArr
              in String.joinWith " else " parts <> " else { " <> genStep curReuse curBound curAlive def <> " }"
            NeutralExpr (Let mbId lvl v b) ->
              let nm = case mbId of
                    Just (Ident n) -> sanitizeIdent n
                    Nothing -> "lvl_" <> show (unwrap lvl)
                  bVars = freeVariables b
                  vCode = emitExpr renames valueEnums currentMod allZeroArity curReuse Nothing aritiesMap globalClassFields curBound (Set.union curAlive bVars) false v
                  vTy = inferTypeExpr currentMod aritiesMap globalClassFields curBound v
                  dead = if Set.member nm bVars then "" else "drop(" <> nm <> "); "
              in "{ let mut " <> nm <> " = " <> vCode <> "; " <> dead <> genStep curReuse (Map.insert nm vTy curBound) curAlive b <> " }"
            NeutralExpr (Fail _) -> "unimplemented!()"
            _ ->
              let mCode = boxToWithAlive maybeAdt curBound curAlive stepExpr
              in "{ let __fm: std::rc::Rc<" <> maybePrefix <> "Maybe> = " <> mCode <> "; match __fm.as_ref() { " <> maybePrefix <> "Maybe::Just(__fv) => __fm_acc = " <> boxUnbox renames valueEnums globalClassFields currentMod accTy Any "__fv.clone()" <> ", " <> maybePrefix <> "Maybe::Nothing => break " <> label <> " std::rc::Rc::new(" <> maybePrefix <> "Maybe::Nothing), } }"
          ArrayMonadEither -> case stripCodegenWrappers stepExpr of
            NeutralExpr (CtorSaturated _ _ (ProperName "Either") (Ident "Right") [ Tuple _ v ]) ->
              "__fm_acc = " <> boxToWithAlive accTy curBound curAlive v <> ";"
            NeutralExpr (CtorSaturated _ _ (ProperName "Either") (Ident "Left") [ Tuple _ e ]) ->
              "break " <> label <> " std::rc::Rc::new(" <> eitherPrefix <> "Either::Left(" <> boxToWithAlive Any curBound curAlive e <> "));"
            NeutralExpr (Branch bs def) ->
              let bsArr = NonEmptyArray.toArray bs
                  parts = Array.mapWithIndex (\i (Pair c b) ->
                    let rest = Array.drop (i + 1) bsArr
                        vRest = Array.foldl (\acc (Pair rc rb) -> Set.union acc (Set.union (freeVariables rc) (freeVariables rb))) (freeVariables def) rest
                        cCode = boxToWithAlive Boolean curBound (Set.union curAlive (Set.union (freeVariables b) vRest)) c
                    in "if " <> cCode <> " { " <> genStep curReuse curBound curAlive b <> " }"
                  ) bsArr
              in String.joinWith " else " parts <> " else { " <> genStep curReuse curBound curAlive def <> " }"
            NeutralExpr (Let mbId lvl v b) ->
              let nm = case mbId of
                    Just (Ident n) -> sanitizeIdent n
                    Nothing -> "lvl_" <> show (unwrap lvl)
                  bVars = freeVariables b
                  vCode = emitExpr renames valueEnums currentMod allZeroArity curReuse Nothing aritiesMap globalClassFields curBound (Set.union curAlive bVars) false v
                  vTy = inferTypeExpr currentMod aritiesMap globalClassFields curBound v
                  dead = if Set.member nm bVars then "" else "drop(" <> nm <> "); "
              in "{ let mut " <> nm <> " = " <> vCode <> "; " <> dead <> genStep curReuse (Map.insert nm vTy curBound) curAlive b <> " }"
            NeutralExpr (Fail _) -> "unimplemented!()"
            _ ->
              let eCode = boxToWithAlive eitherAdt curBound curAlive stepExpr
              in "{ let __fe: std::rc::Rc<" <> eitherPrefix <> "Either> = " <> eCode <> "; match __fe.as_ref() { " <> eitherPrefix <> "Either::Right(__fv) => __fm_acc = " <> boxUnbox renames valueEnums globalClassFields currentMod accTy Any "__fv.clone()" <> ", " <> eitherPrefix <> "Either::Left(__fl) => break " <> label <> " std::rc::Rc::new(" <> eitherPrefix <> "Either::Left(__fl.clone())), } }"
        boxedAcc = boxUnbox renames valueEnums globalClassFields currentMod Any accTy "__fm_acc"
        wrapResult bodyStmt = case kind of
          ArrayMonadMaybe ->
            boxUnbox renames valueEnums globalClassFields currentMod appTy maybeAdt
              (label <> ": {\n" <> bodyStmt <> "\n    std::rc::Rc::new(" <> maybePrefix <> "Maybe::Just(" <> boxedAcc <> "))\n}")
          ArrayMonadEither ->
            boxUnbox renames valueEnums globalClassFields currentMod appTy eitherAdt
              (label <> ": {\n" <> bodyStmt <> "\n    std::rc::Rc::new(" <> eitherPrefix <> "Either::Right(" <> boxedAcc <> "))\n}")
          ArrayMonadEffect ->
            "{\n" <> bodyStmt <> "\n    " <> boxedAcc <> "\n}"
      in case extractFoldStep2 fExpr of
        Just (Tuple params body) ->
          let accParam = fromMaybe "_" (Array.index params 0)
              elParam = fromMaybe "_" (Array.index params 1)
              elTy = fromMaybe Any (Array.index fnArgTys 1)
              loopBound0 = if accParam /= "_" then Map.insert accParam accTy bound else bound
              loopBound = if elParam /= "_" then Map.insert elParam elTy loopBound0 else loopBound0
              outerFree = Set.delete elParam (Set.delete accParam (freeVariables body))
              loopAlive = Set.delete elParam (Set.delete accParam (Set.union alive outerFree))
              bindAcc = if accParam /= "_" then "            let mut " <> accParam <> ": " <> accTyStr <> " = __fm_acc;\n" else "            drop(__fm_acc);\n"
              bindElBoxed = if elParam /= "_" then "            let mut " <> elParam <> " = " <> boxUnbox renames valueEnums globalClassFields currentMod elTy Any "__fm_el" <> ";\n" else ""
              bindElInt = if elParam /= "_" then if unwrapType elTy == Int then "            let mut " <> elParam <> ": i64 = __fm_el;\n" else "            let mut " <> elParam <> " = " <> boxUnbox renames valueEnums globalClassFields currentMod elTy Any "crate::mk_int(__fm_el)" <> ";\n" else ""
              emitFmLoop ctx _ =
                let stepCode = genStep ctx loopBound loopAlive body
                in if unwrapType elTy == Int || unwrapType elTy == Any then
                    "match purust_core::IntItems::from(&__fm_arr) {\n        purust_core::IntItems::Ints32(__fm_ints) => {\n            for &__fm_el32 in __fm_ints.iter() {\n                let __fm_el: i64 = __fm_el32 as i64;\n" <> bindAcc <> bindElInt <> "                " <> stepCode <> "\n            }\n        }\n        purust_core::IntItems::Ints(__fm_ints) => {\n            for &__fm_el in __fm_ints.iter() {\n" <> bindAcc <> bindElInt <> "                " <> stepCode <> "\n            }\n        }\n        _ => {\n            for __fm_el in __fm_arr.array_iter() {\n" <> bindAcc <> bindElBoxed <> "                " <> stepCode <> "\n            }\n        }\n    }"
                  else
                    "for __fm_el in __fm_arr.array_iter() {\n" <> bindAcc <> bindElBoxed <> "        " <> stepCode <> "\n    }"
              fmParams = Set.fromFoldable (Array.filter (_ /= "_") [ accParam, elParam ])
              fmCore = case kind of
                ArrayMonadEffect ->
                  wrapClosedLoopCell valueEnums currentMod reuseContext aritiesMap globalClassFields loopBound fmParams (stripEffectLambda body) emitFmLoop
                _ -> emitFmLoop reuseContext false
              loopStmt =
                "    let mut __fm_acc: " <> accTyStr <> " = " <> initCode <> ";\n" <>
                "    let __fm_arr = " <> arrCode <> ";\n    " <> fmCore
          in wrapResult loopStmt
        Nothing ->
          let fnCode = boxTo (Func [ Any, Any ] Any) bound fExpr
              callExpr = "(__fm_fn)(" <> boxedAcc <> ", __fm_el)"
              stepStmt = case kind of
                ArrayMonadMaybe ->
                  "{ let __fm = (" <> callExpr <> ").unwrap_class_shared::<" <> maybePrefix <> "Maybe>(); match __fm.as_ref() { " <> maybePrefix <> "Maybe::Just(__fv) => __fm_acc = " <> boxUnbox renames valueEnums globalClassFields currentMod accTy Any "__fv.clone()" <> ", " <> maybePrefix <> "Maybe::Nothing => break " <> label <> " std::rc::Rc::new(" <> maybePrefix <> "Maybe::Nothing), } }"
                ArrayMonadEither ->
                  "{ let __fe = (" <> callExpr <> ").unwrap_class_shared::<" <> eitherPrefix <> "Either>(); match __fe.as_ref() { " <> eitherPrefix <> "Either::Right(__fv) => __fm_acc = " <> boxUnbox renames valueEnums globalClassFields currentMod accTy Any "__fv.clone()" <> ", " <> eitherPrefix <> "Either::Left(__fl) => break " <> label <> " std::rc::Rc::new(" <> eitherPrefix <> "Either::Left(__fl.clone())), } }"
                ArrayMonadEffect ->
                  "__fm_acc = " <> boxUnbox renames valueEnums globalClassFields currentMod accTy Any (evalEffectCode callExpr) <> ";"
              loopStmt =
                "    let mut __fm_acc: " <> accTyStr <> " = " <> initCode <> ";\n" <>
                "    let __fm_arr = " <> arrCode <> ";\n" <>
                "    let __fm_fn = " <> fnCode <> ";\n" <>
                "    for __fm_el in __fm_arr.array_iter() {\n        " <> stepStmt <> "\n    }"
          in wrapResult loopStmt

    FoldWithIndexArray { isRight, fn: fExpr, init, arr } ->
      let
        fnArgTys = extractAllArgTypes (inferTypeExpr currentMod aritiesMap globalClassFields bound fExpr)
        accIdx = if isRight then 2 else 1
        elIdx = if isRight then 1 else 2
        accTy = fromMaybe Any (Array.index fnArgTys accIdx)
        elTy = fromMaybe Any (Array.index fnArgTys elIdx)
        accTyStr = codegenExprTypeWithValueEnums valueEnums currentMod true accTy
        initCode = boxToWithAlive accTy bound (Set.union alive (Set.union (freeVariables fExpr) (freeVariables arr))) init
        arrCode = boxToWithAlive Any bound (Set.union alive (freeVariables fExpr)) arr
      in case extractAbsParams 3 fExpr of
        Just (Tuple params body) ->
          let idxParam = fromMaybe "_" (Array.index params 0)
              accParam = fromMaybe "_" (Array.index params accIdx)
              elParam = fromMaybe "_" (Array.index params elIdx)
              b0 = if idxParam /= "_" then Map.insert idxParam Int bound else bound
              b1 = if accParam /= "_" then Map.insert accParam accTy b0 else b0
              loopBound = if elParam /= "_" then Map.insert elParam elTy b1 else b1
              outerFree = Set.delete elParam (Set.delete accParam (Set.delete idxParam (freeVariables body)))
              loopAlive = Set.delete elParam (Set.delete accParam (Set.delete idxParam (Set.union alive outerFree)))
              bindIdx = if idxParam /= "_" then "            let mut " <> idxParam <> ": i64 = __fl_i as i64;\n" else ""
              bindAcc = if accParam /= "_" then "            let mut " <> accParam <> ": " <> accTyStr <> " = __fl_acc;\n" else "            drop(__fl_acc);\n"
              onlyRecordPropFwi targetVar = goR
                where
                goR ex = case stripCodegenWrappers ex of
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
                  _ -> Array.all goR (exprChildren ex)
              borrowRecordElFwi = not isRight && elParam /= "_" && codegenExprTypeWithValueEnums valueEnums currentMod true elTy == "crate::UnknownType" && onlyRecordPropFwi elParam body
              fwiStepReuse = if borrowRecordElFwi then baseCtx { borrowedRefValVars = Set.insert elParam baseCtx.borrowedRefValVars } else baseCtx
              stepBody = boxToWithAlive accTy loopBound loopAlive body
              stepBodyBorrowed =
                let raw = emitExpr renames valueEnums currentMod allZeroArity fwiStepReuse argLoop aritiesMap globalClassFields loopBound loopAlive false body
                in boxUnbox renames valueEnums globalClassFields currentMod accTy (inferTypeExpr currentMod aritiesMap globalClassFields loopBound body) raw
              boxedBindEl = if elParam /= "_" then "            let mut " <> elParam <> " = " <> boxUnbox renames valueEnums globalClassFields currentMod elTy Any "__fl_el" <> ";\n" else ""
              sliceBindEl = if elParam /= "_" then "            let " <> elParam <> " = __fl_el;\n" else ""
              intBindEl = if elParam /= "_" then "            let mut " <> elParam <> ": i64 = __fl_el;\n" else ""
              numBindEl = if elParam /= "_" then "            let mut " <> elParam <> ": f64 = __fl_el;\n" else ""
              boxedIter =
                if isRight then
                  "        let __fl_len = __fl_arr.array_len();\n" <>
                  "        for __fl_i in (0..__fl_len).rev() {\n" <>
                  "            let __fl_el = __fl_arr.array_get(__fl_i);\n" <>
                  bindIdx <> bindAcc <> boxedBindEl <>
                  "            __fl_acc = " <> stepBody <> ";\n        }"
                else if borrowRecordElFwi then
                  "        if let std::option::Option::Some(__fl_slice) = __fl_arr.boxed_array_slice_now() {\n" <>
                  "            for (__fl_i, __fl_el) in __fl_slice.iter().enumerate() {\n" <>
                  bindIdx <> bindAcc <> sliceBindEl <>
                  "                __fl_acc = " <> stepBodyBorrowed <> ";\n            }\n" <>
                  "        } else {\n" <>
                  "            for (__fl_i, __fl_el) in __fl_arr.array_iter().enumerate() {\n" <>
                  bindIdx <> bindAcc <> boxedBindEl <>
                  "                __fl_acc = " <> stepBody <> ";\n            }\n        }"
                else
                  "        for (__fl_i, __fl_el) in __fl_arr.array_iter().enumerate() {\n" <>
                  bindIdx <> bindAcc <> boxedBindEl <>
                  "            __fl_acc = " <> stepBody <> ";\n        }"
              intIter =
                if isRight then
                  "        for (__fl_i, &__fl_el) in __fl_ints.iter().enumerate().rev() {\n" <>
                  bindIdx <> bindAcc <> intBindEl <>
                  "            __fl_acc = " <> stepBody <> ";\n        }"
                else
                  "        for (__fl_i, &__fl_el) in __fl_ints.iter().enumerate() {\n" <>
                  bindIdx <> bindAcc <> intBindEl <>
                  "            __fl_acc = " <> stepBody <> ";\n        }"
              numIter =
                if isRight then
                  "        for (__fl_i, &__fl_el) in __fl_nums.iter().enumerate().rev() {\n" <>
                  bindIdx <> bindAcc <> numBindEl <>
                  "            __fl_acc = " <> stepBody <> ";\n        }"
                else
                  "        for (__fl_i, &__fl_el) in __fl_nums.iter().enumerate() {\n" <>
                  bindIdx <> bindAcc <> numBindEl <>
                  "            __fl_acc = " <> stepBody <> ";\n        }"
              i32FoldVars =
                if unwrapType accTy == Int && unwrapType elTy == Int && accParam /= "_" && not (bodyTooLargeOrNestedForInt32 body) && bodyUsesInt32Ops currentMod body then
                  let shadowed = boundNames body
                      unsafe = unsafeInt32Vars currentMod "" body
                      safeVar v = v /= "_" && not (Set.member v shadowed) && not (Set.member v unsafe)
                  in if safeVar accParam then
                       let s0 = Set.singleton accParam
                           s1 = if safeVar idxParam then Set.insert idxParam s0 else s0
                       in if isNativeInt32Expr s1 body then s1 else Set.empty
                     else Set.empty
                else Set.empty
              useI32Fold = not (Set.isEmpty i32FoldVars)
              idxIsI32 = Set.member idxParam i32FoldVars
              i32LoopCtx = Just { name: "", params: [], view: Nothing, tco: false, impl: Nothing, captures: [], int32Vars: i32FoldVars }
              stepBodyI32 = emitInt32Expr emitExpr renames valueEnums currentMod allZeroArity reuseContext i32LoopCtx aritiesMap globalClassFields loopBound loopAlive body
              bindIdxI32 = if idxParam /= "_" then (if idxIsI32 then "            let mut " <> idxParam <> ": i32 = __fl_i as i32;\n" else bindIdx) else ""
              bindAccI32 = "            let mut " <> accParam <> ": i32 = __fl_acc_i32;\n"
              intIterI32 =
                if isRight then
                  "        if ((__fl_acc as i32) as i64) == __fl_acc && __fl_ints.len() <= (i32::MAX as usize) {\n" <>
                  "            let mut __fl_acc_i32: i32 = __fl_acc as i32;\n" <>
                  "            for (__fl_i, &__fl_el) in __fl_ints.iter().enumerate().rev() {\n" <>
                  bindIdxI32 <> bindAccI32 <> intBindEl <>
                  "                __fl_acc_i32 = " <> stepBodyI32 <> ";\n" <>
                  "            }\n" <>
                  "            __fl_acc = __fl_acc_i32 as i64;\n" <>
                  "        } else {\n" <> intIter <> "\n        }"
                else
                  "        if ((__fl_acc as i32) as i64) == __fl_acc && __fl_ints.len() <= (i32::MAX as usize) {\n" <>
                  "            let mut __fl_acc_i32: i32 = __fl_acc as i32;\n" <>
                  "            for (__fl_i, &__fl_el) in __fl_ints.iter().enumerate() {\n" <>
                  bindIdxI32 <> bindAccI32 <> intBindEl <>
                  "                __fl_acc_i32 = " <> stepBodyI32 <> ";\n" <>
                  "            }\n" <>
                  "            __fl_acc = __fl_acc_i32 as i64;\n" <>
                  "        } else {\n" <> intIter <> "\n        }"
              int32Iter =
                if isRight then
                  "        for (__fl_i, &__fl_el32) in __fl_ints.iter().enumerate().rev() {\n            let __fl_el: i64 = __fl_el32 as i64;\n" <>
                  bindIdx <> bindAcc <> intBindEl <>
                  "            __fl_acc = " <> stepBody <> ";\n        }"
                else
                  "        for (__fl_i, &__fl_el32) in __fl_ints.iter().enumerate() {\n            let __fl_el: i64 = __fl_el32 as i64;\n" <>
                  bindIdx <> bindAcc <> intBindEl <>
                  "            __fl_acc = " <> stepBody <> ";\n        }"
              int32IterI32 =
                if isRight then
                  "        if ((__fl_acc as i32) as i64) == __fl_acc && __fl_ints.len() <= (i32::MAX as usize) {\n" <>
                  "            let mut __fl_acc_i32: i32 = __fl_acc as i32;\n" <>
                  "            for (__fl_i, &__fl_el32) in __fl_ints.iter().enumerate().rev() {\n                let __fl_el: i64 = __fl_el32 as i64;\n" <>
                  bindIdxI32 <> bindAccI32 <> intBindEl <>
                  "                __fl_acc_i32 = " <> stepBodyI32 <> ";\n" <>
                  "            }\n" <>
                  "            __fl_acc = __fl_acc_i32 as i64;\n" <>
                  "        } else {\n" <> int32Iter <> "\n        }"
                else
                  "        if ((__fl_acc as i32) as i64) == __fl_acc && __fl_ints.len() <= (i32::MAX as usize) {\n" <>
                  "            let mut __fl_acc_i32: i32 = __fl_acc as i32;\n" <>
                  "            for (__fl_i, &__fl_el32) in __fl_ints.iter().enumerate() {\n                let __fl_el: i64 = __fl_el32 as i64;\n" <>
                  bindIdxI32 <> bindAccI32 <> intBindEl <>
                  "                __fl_acc_i32 = " <> stepBodyI32 <> ";\n" <>
                  "            }\n" <>
                  "            __fl_acc = __fl_acc_i32 as i64;\n" <>
                  "        } else {\n" <> int32Iter <> "\n        }"
              loopCode =
                if unwrapType elTy == Int then
                  "{\n    let mut __fl_acc: " <> accTyStr <> " = " <> initCode <> ";\n    let __fl_arr = " <> arrCode <> ";\n" <>
                  "    match purust_core::IntItems::from(&__fl_arr) {\n" <>
                  "        purust_core::IntItems::Ints32(__fl_ints) => {\n" <> (if useI32Fold then int32IterI32 else int32Iter) <> "\n        }\n" <>
                  "        purust_core::IntItems::Ints(__fl_ints) => {\n" <> (if useI32Fold then intIterI32 else intIter) <> "\n        }\n" <>
                  "        _ => {\n" <> boxedIter <> "\n        }\n    }\n    __fl_acc\n}"
                else if unwrapType elTy == Number then
                  "{\n    let mut __fl_acc: " <> accTyStr <> " = " <> initCode <> ";\n    let __fl_arr = " <> arrCode <> ";\n" <>
                  "    match purust_core::IntItems::from(&__fl_arr) {\n" <>
                  "        purust_core::IntItems::Numbers(__fl_nums) => {\n" <> numIter <> "\n        }\n" <>
                  "        _ => {\n" <> boxedIter <> "\n        }\n    }\n    __fl_acc\n}"
                else
                  "{\n    let mut __fl_acc: " <> accTyStr <> " = " <> initCode <> ";\n    let __fl_arr = " <> arrCode <> ";\n" <>
                  boxedIter <> "\n    __fl_acc\n}"
          in boxUnbox renames valueEnums globalClassFields currentMod appTy accTy loopCode
        Nothing ->
          let fnCode = boxTo (Func [ Any, Any, Any ] Any) bound fExpr
              callCode =
                if isRight then "(__fl_fn)(crate::mk_int(__fl_i as i64), __fl_el, __fl_acc)"
                else "(__fl_fn)(crate::mk_int(__fl_i as i64), __fl_acc, __fl_el)"
              initAny = boxToWithAlive Any bound (Set.union alive (Set.union (freeVariables fExpr) (freeVariables arr))) init
              loopCode =
                if isRight then
                  "{\n    let mut __fl_acc: crate::UnknownType = " <> initAny <> ";\n    let __fl_arr = " <> arrCode <> ";\n    let __fl_fn = " <> fnCode <> ";\n    let __fl_len = __fl_arr.array_len();\n    for __fl_i in (0..__fl_len).rev() {\n        let __fl_el = __fl_arr.array_get(__fl_i);\n        __fl_acc = " <> callCode <> ";\n    }\n    __fl_acc\n}"
                else
                  "{\n    let mut __fl_acc: crate::UnknownType = " <> initAny <> ";\n    let __fl_arr = " <> arrCode <> ";\n    let __fl_fn = " <> fnCode <> ";\n    for (__fl_i, __fl_el) in __fl_arr.array_iter().enumerate() {\n        __fl_acc = " <> callCode <> ";\n    }\n    __fl_acc\n}"
          in boxUnbox renames valueEnums globalClassFields currentMod appTy Any loopCode

    FoldWithIndexArrayPartial { isRight, fn: fExpr, init } ->
      let
        fnArgTys = extractAllArgTypes (inferTypeExpr currentMod aritiesMap globalClassFields bound fExpr)
        accIdx = if isRight then 2 else 1
        accTy = fromMaybe Any (Array.index fnArgTys accIdx)
        accTyStr = codegenExprTypeWithValueEnums valueEnums currentMod true accTy
        arrLocal = NeutralExpr (Local (Just (Ident "__purust_pf_arr")) (Level (-1)))
        freeSet = Set.union (freeVariables fExpr) (freeVariables init)
        capVars = Array.filter (\v -> not (Map.member v aritiesMap) && not (Set.member v allZeroArity)) (Array.fromFoldable freeSet)
        innerBound = Map.insert "__purust_pf_arr" Any bound
        innerAlive = Set.fromFoldable capVars
        innerCode = emitArrayIntrinsic emitExpr renames valueEnums currentMod allZeroArity (reuseContext { hoistedCtorFields = Map.empty }) argLoop aritiesMap globalClassFields innerBound innerAlive accTy
          (FoldWithIndexArray { isRight, fn: fExpr, init, arr: arrLocal })
        fnCode =
          if Array.null capVars then
            "purust_core::Func1::Static(|mut __purust_pf_arr: crate::UnknownType| -> " <> accTyStr <> " {\n    " <> innerCode <> "\n} as fn(crate::UnknownType) -> " <> accTyStr <> ")"
          else
            let toCloneOutside = Array.filter (\v -> Set.member v alive) capVars
                outClones = String.joinWith "" (map (\v -> "    let mut " <> sanitizeIdent v <> " = " <> sanitizeIdent v <> ".clone();\n") toCloneOutside)
                inClones = String.joinWith "" (map (\v -> "    let mut " <> sanitizeIdent v <> " = " <> sanitizeIdent v <> ".clone();\n") capVars)
            in "{\n" <> outClones <> "    purust_core::Func1::Shared(std::rc::Rc::new(move |mut __purust_pf_arr: crate::UnknownType| -> " <> accTyStr <> " {\n" <> inClones <> "    " <> innerCode <> "\n}))\n}"
      in boxUnbox renames valueEnums globalClassFields currentMod appTy (Func [ Any ] accTy) fnCode

    FoldArray { isRight, fn: fExpr, init, arr } ->
      let
        fnArgTys = extractAllArgTypes (inferTypeExpr currentMod aritiesMap globalClassFields bound fExpr)
        accIdx = if isRight then 1 else 0
        elIdx = if isRight then 0 else 1
        accTy = fromMaybe Any (Array.index fnArgTys accIdx)
        elTy = fromMaybe Any (Array.index fnArgTys elIdx)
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
                    , info.keyKind == Just MapIntrinsics.OrdTupleIntStr
                    , localVarName info.key == Just targetVar -> go info.map
                  NeutralExpr (App f as)
                    | Just (MapIntrinsics.MapMember info) <- MapIntrinsics.matchMapIntrinsicCall currentMod reuseContext.localOrdKinds true true f (NonEmptyArray.toArray as)
                    , info.keyKind == Just MapIntrinsics.OrdTupleIntStr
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
              cleanedReuse = reuseContext
                { borrowedStrVars = Set.delete elParam (Set.delete accParam reuseContext.borrowedStrVars)
                , borrowedAdtVars = Set.delete elParam (Set.delete accParam reuseContext.borrowedAdtVars)
                }
              stepReuseContext =
                if borrowStrEl then cleanedReuse { borrowedStrVars = Set.insert elParam cleanedReuse.borrowedStrVars }
                else case borrowAdtTy of
                  Just _ -> cleanedReuse { borrowedAdtVars = Set.insert elParam cleanedReuse.borrowedAdtVars }
                  Nothing -> cleanedReuse
              b0 = if accParam /= "_" then Map.insert accParam accTy bound else bound
              loopBound = if elParam /= "_" then Map.insert elParam elTy b0 else b0
              outerFree = Set.delete elParam (Set.delete accParam (freeVariables body))
              loopAlive = Set.delete elParam (Set.delete accParam (Set.union alive outerFree))
              bindAcc = if accParam /= "_" then "            let mut " <> accParam <> ": " <> accTyStr <> " = __fl_acc;\n" else "            drop(__fl_acc);\n"
              stepBody =
                let raw = emitExpr renames valueEnums currentMod allZeroArity stepReuseContext Nothing aritiesMap globalClassFields loopBound loopAlive false body
                    actual = inferTypeExpr currentMod aritiesMap globalClassFields loopBound body
                in boxUnbox renames valueEnums globalClassFields currentMod accTy actual raw
              boxedBindEl = if elParam /= "_" then "            let mut " <> elParam <> " = " <> boxUnbox renames valueEnums globalClassFields currentMod elTy Any "__fl_el" <> ";\n" else ""
              sliceBindEl = if elParam /= "_" then "            let " <> elParam <> " = __fl_el;\n" else ""
              strSliceBindEl = if elParam /= "_" then "                let mut " <> elParam <> ": &str = (__fl_el).unwrap_string_ref();\n" else ""
              strOwnedBindEl = if elParam /= "_" then "                let __fl_s_owned = (__fl_el).into_string();\n                let mut " <> elParam <> ": &str = __fl_s_owned.as_str();\n" else ""
              intBindEl = if elParam /= "_" then "            let mut " <> elParam <> ": i64 = __fl_el;\n" else ""
              numBindEl = if elParam /= "_" then "            let mut " <> elParam <> ": f64 = __fl_el;\n" else ""
              boxedIter =
                if isRight then
                  "        let __fl_len = __fl_arr.array_len();\n" <>
                  "        for __fl_i in (0..__fl_len).rev() {\n" <>
                  "            let __fl_el = __fl_arr.array_get(__fl_i);\n" <>
                  bindAcc <> boxedBindEl <>
                  "            __fl_acc = " <> stepBody <> ";\n        }"
                else case borrowAdtTy of
                  Just adtTyStr ->
                    "        if let std::option::Option::Some(__fl_slice) = __fl_arr.boxed_array_slice_now() {\n" <>
                    "            for __fl_el in __fl_slice.iter() {\n" <>
                    bindAcc <>
                    "                let " <> elParam <> ": &" <> adtTyStr <> " = (__fl_el).unwrap_class::<" <> adtTyStr <> ">();\n" <>
                    "                __fl_acc = " <> stepBody <> ";\n            }\n" <>
                    "        } else {\n" <>
                    "            for __fl_el in __fl_arr.array_iter() {\n" <>
                    bindAcc <>
                    "                let __fl_adt_owned = (__fl_el).unwrap_class_shared::<" <> adtTyStr <> ">();\n" <>
                    "                let " <> elParam <> ": &" <> adtTyStr <> " = __fl_adt_owned.as_ref();\n" <>
                    "                __fl_acc = " <> stepBody <> ";\n            }\n        }"
                  Nothing -> case borrowScalarSliceMethod of
                    Just unwrapM ->
                      "        if let std::option::Option::Some(__fl_slice) = __fl_arr.boxed_array_slice_now() {\n" <>
                      "            for __fl_el in __fl_slice.iter() {\n" <>
                      bindAcc <>
                      "                let mut " <> elParam <> " = (__fl_el)." <> unwrapM <> "();\n" <>
                      "                __fl_acc = " <> stepBody <> ";\n            }\n" <>
                      "        } else {\n" <>
                      "            for __fl_el in __fl_arr.array_iter() {\n" <>
                      bindAcc <> boxedBindEl <>
                      "                __fl_acc = " <> stepBody <> ";\n            }\n        }"
                    Nothing -> if borrowStrEl then
                      "        if let std::option::Option::Some(__fl_slice) = __fl_arr.boxed_array_slice_now() {\n" <>
                      "            for __fl_el in __fl_slice.iter() {\n" <>
                      bindAcc <> strSliceBindEl <>
                      "                __fl_acc = " <> stepBody <> ";\n            }\n" <>
                      "        } else {\n" <>
                      "            for __fl_el in __fl_arr.array_iter() {\n" <>
                      bindAcc <> strOwnedBindEl <>
                      "                __fl_acc = " <> stepBody <> ";\n            }\n        }"
                    else if borrowRecordEl then
                      "        if let std::option::Option::Some(__fl_slice) = __fl_arr.boxed_array_slice_now() {\n" <>
                      "            for __fl_el in __fl_slice.iter() {\n" <>
                      bindAcc <> sliceBindEl <>
                      "                __fl_acc = " <> stepBody <> ";\n            }\n" <>
                      "        } else {\n" <>
                      "            for __fl_el in __fl_arr.array_iter() {\n" <>
                      bindAcc <> boxedBindEl <>
                      "                __fl_acc = " <> stepBody <> ";\n            }\n        }"
                    else
                      "        for __fl_el in __fl_arr.array_iter() {\n" <>
                      bindAcc <> boxedBindEl <>
                      "            __fl_acc = " <> stepBody <> ";\n        }"
              intIter =
                if isRight then
                  "        for &__fl_el in __fl_ints.iter().rev() {\n" <>
                  bindAcc <> intBindEl <>
                  "            __fl_acc = " <> stepBody <> ";\n        }"
                else
                  "        for &__fl_el in __fl_ints.iter() {\n" <>
                  bindAcc <> intBindEl <>
                  "            __fl_acc = " <> stepBody <> ";\n        }"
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
                  mapBatchCode = case bodyMapCall of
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
                            "        let mut __mb_tbl: std::collections::HashMap<&str, crate::UnknownType, purust_core::PurustFxBuildHasher> = std::collections::HashMap::with_capacity_and_hasher(__mb_cap, Default::default());\n" <>
                            "        let __mb_comb = " <> combCode.ref <> ";\n" <>
                            "        " <> mapPrefix <> "__purust_map_visit_entries(__mb_init.as_ref(), &mut |__k, __v| { __mb_tbl.insert(__k.unwrap_string_ref(), __v.clone()); });\n" <>
                            "        for __fl_el in __fl_slice.iter() {\n" <>
                            "            let __mb_m = __fl_el.unwrap_class::<" <> mapPrefix <> "Map>();\n" <>
                            "            " <> mapPrefix <> "__purust_map_visit_entries(__mb_m, &mut |__k, __v| {\n" <>
                            "                match __mb_tbl.entry(__k.unwrap_string_ref()) {\n" <>
                            "                    std::collections::hash_map::Entry::Occupied(mut __e) => {\n" <>
                            "                        let __old = std::mem::replace(__e.get_mut(), purust_core::Value::Unit);\n" <>
                            "                        *__e.get_mut() = __mb_comb(__old, __v.clone());\n" <>
                            "                    }\n" <>
                            "                    std::collections::hash_map::Entry::Vacant(__e) => { __e.insert(__v.clone()); }\n" <>
                            "                }\n" <>
                            "            });\n" <>
                            "        }\n" <>
                            "        let mut __mb_pairs: Vec<(u64, &str, crate::UnknownType)> = __mb_tbl.into_iter().map(|(__k, __v)| (" <> mapPrefix <> "__purust_str_prefix8_be(__k), __k, __v)).collect();\n" <>
                            "        __mb_pairs.sort_unstable_by(|__a, __b| __a.0.cmp(&__b.0).then_with(|| __a.1.cmp(__b.1)));\n" <>
                            "        let mut __mb_out: Vec<(crate::UnknownType, crate::UnknownType)> = __mb_pairs.into_iter().map(|(_, __k, __v)| (purust_core::Value::String(__k.to_owned()), __v)).collect();\n" <>
                            "        " <> mapPrefix <> "__purust_map_from_sorted_slice(&mut __mb_out)\n" <>
                            "    } else {\n" <>
                            "        let mut __fl_acc: " <> accTyStr <> " = __mb_init;\n" <>
                            boxedIter <> "\n        __fl_acc\n    }\n}"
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
                            "                        std::option::Option::Some(__nv) => { __e.get_mut().1 = __nv; }\n" <>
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
                            boxedIter <> "\n        __fl_acc\n    }\n}"
                    Just (MapDelete { keyKind: Just OrdInt, key, map: mp })
                      | localVarName mp == Just accParam
                      , localVarName key == Just elParam ->
                          Just $
                            "{\n    let __mb_init: " <> accTyStr <> " = " <> initCode <> ";\n" <>
                            "    let __fl_arr = " <> arrCode <> ";\n" <>
                            "    let mut __mb_dels: Vec<i64> = match purust_core::IntItems::from(&__fl_arr) {\n" <>
                            "        purust_core::IntItems::Ints32(__s) => __s.iter().map(|&__x| __x as i64).collect(),\n" <>
                            "        purust_core::IntItems::Ints(__s) => __s.to_vec(),\n" <>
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
                                      in sepBind <> txtBind <>
                                         "    let __lsm_sep: &str = " <> sepRef <> ";\n" <>
                                         "    let __lsm_txt: &str = " <> txtRef <> ";\n" <>
                                         "    if !__lsm_sep.is_empty() {\n" <>
                                         "        for " <> elParam <> " in __lsm_txt.split(__lsm_sep) {\n" <>
                                         "            " <> lsmStep <> "\n        }\n" <>
                                         "    } else {\n" <>
                                         "        let __fl_arr = " <> arrCode <> ";\n" <>
                                         "        if let std::option::Option::Some(__fl_slice) = __fl_arr.boxed_array_slice_now() {\n" <>
                                         "            for __fl_el in __fl_slice.iter() {\n" <> strSliceBindEl <> "                " <> lsmStep <> "\n            }\n" <>
                                         "        } else {\n" <>
                                         "            for __fl_el in __fl_arr.array_iter() {\n" <> strOwnedBindEl <> "                " <> lsmStep <> "\n            }\n        }\n    }\n"
                                    Nothing ->
                                      "    let __fl_arr = " <> arrCode <> ";\n" <>
                                      (if unwrapType elTy == Int then
                                         "    match purust_core::IntItems::from(&__fl_arr) {\n" <>
                                         "        purust_core::IntItems::Ints32(__fl_ints) => { for &__fl_el32 in __fl_ints.iter() { let __fl_el: i64 = __fl_el32 as i64; " <> intBindEl <> lsmStep <> " } }\n" <>
                                         "        purust_core::IntItems::Ints(__fl_ints) => { for &__fl_el in __fl_ints.iter() { " <> intBindEl <> lsmStep <> " } }\n" <>
                                         "        _ => { for __fl_el in __fl_arr.array_iter() { " <> boxedBindEl <> lsmStep <> " } }\n    }\n"
                                       else if unwrapType elTy == Number then
                                         "    match purust_core::IntItems::from(&__fl_arr) {\n" <>
                                         "        purust_core::IntItems::Numbers(__fl_nums) => { for &__fl_el in __fl_nums.iter() { " <> numBindEl <> lsmStep <> " } }\n" <>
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
                              in Just ("{\n    let __fl_sm_init: " <> accTyStr <> " = " <> initCode <> ";\n    let mut " <> lsmVar <> ": " <> mapPrefix <> "__PurustLinearStringMap = " <> mapPrefix <> "__PurustLinearStringMap::from_map(__fl_sm_init.as_ref());\n    drop(__fl_sm_init);\n" <> lsmLoop <> "    " <> lsmVar <> ".into_map()\n}")
                            else Nothing
                      else Nothing
                  -- General defunctionalization of `foldl (\f el -> \x -> step(f x, el)) init arr`:
                  -- emits ONE closure iterating `arr` directly instead of building O(N) nested Rc closures.
                  composeFoldCode =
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
                                      "        match purust_core::IntItems::from(&__comp_arr) {\n" <>
                                      "            purust_core::IntItems::Ints32(__fl_ints) => {\n" <>
                                      "                for &__fl_el32 in __fl_ints.iter() {\n" <>
                                      (if elParam /= "_" then "                    let mut " <> elParam <> ": i64 = __fl_el32 as i64;\n" else "") <>
                                      "                    __comp_v = " <> compStepCode <> ";\n" <>
                                      "                }\n" <>
                                      "            }\n" <>
                                      "            purust_core::IntItems::Ints(__fl_ints) => {\n" <>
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
                  -- General unboxing of a closed record accumulator in `FoldArray`:
                  -- keeps record fields (scalars, Rc<Map>, Value, etc.) in local
                  -- mutable variables during the loop so Perceus Rc::get_mut /
                  -- make_mut fires in place, and constructs the output record once
                  -- after the loop. Also handles unchanged-acc return leaves.
                  scalarRecAccCode =
                    if isRight || accParam == "_" then Nothing
                    else case stripCodegenWrappers init of
                      NeutralExpr (Lit (LitRecord initProps))
                        | Array.length initProps >= 1 && Array.length initProps <= 8 ->
                            let
                              fieldEntries = Array.mapWithIndex (\idx (Prop k v) ->
                                let fTy = inferTypeExpr currentMod aritiesMap globalClassFields bound v
                                    varName = "__fl_acc_" <> sanitizeIdent k
                                in { key: k, expr: v, ty: fTy, varName, lvl: Level (-900 - idx) }
                              ) initProps
                              fieldMap = Map.fromFoldable (map (\f -> Tuple f.key f) fieldEntries)
                              uniqueKeys = Map.size fieldMap == Array.length fieldEntries
                              accVarSet = Set.fromFoldable (map _.varName fieldEntries)
                              rewriteAccReads e@(NeutralExpr syn) = case syn of
                                Typed ty inner -> case stripCodegenWrappers inner of
                                  NeutralExpr (Accessor base (GetProp k))
                                    | localVarName base == Just accParam
                                    , Just f <- Map.lookup k fieldMap ->
                                        Just (NeutralExpr (Typed ty (NeutralExpr (Local (Just (Ident f.varName)) f.lvl))))
                                  _ -> map (\i' -> NeutralExpr (Typed ty i')) (rewriteAccReads inner)
                                Syn.TypeApp inner t -> map (\i' -> NeutralExpr (Syn.TypeApp i' t)) (rewriteAccReads inner)
                                Accessor base (GetProp k)
                                  | localVarName base == Just accParam ->
                                      map (\f -> NeutralExpr (Typed f.ty (NeutralExpr (Local (Just (Ident f.varName)) f.lvl)))) (Map.lookup k fieldMap)
                                Local mbId lvl ->
                                  let nm = case mbId of
                                        Just (Ident n) -> sanitizeIdent n
                                        Nothing -> "lvl_" <> show (unwrap lvl)
                                  in if nm == accParam then Nothing else Just e
                                Var _ -> Just e
                                CtorDef _ _ _ _ -> Just e
                                PrimUndefined -> Just e
                                Fail _ -> Just e
                                Lit (LitArray xs) -> map (\xs' -> NeutralExpr (Lit (LitArray xs'))) (traverse rewriteAccReads xs)
                                Lit (LitRecord ps) -> map (\ps' -> NeutralExpr (Lit (LitRecord ps'))) (traverse (\(Prop k v) -> map (Prop k) (rewriteAccReads v)) ps)
                                Lit _ -> Just e
                                Accessor base acc -> map (\b' -> NeutralExpr (Accessor b' acc)) (rewriteAccReads base)
                                Update base ps -> (\b' ps' -> NeutralExpr (Update b' ps')) <$> rewriteAccReads base <*> traverse (\(Prop k v) -> map (Prop k) (rewriteAccReads v)) ps
                                App fn args -> (\f' as' -> NeutralExpr (App f' as')) <$> rewriteAccReads fn <*> traverse rewriteAccReads args
                                UncurriedApp fn args -> (\f' as' -> NeutralExpr (UncurriedApp f' as')) <$> rewriteAccReads fn <*> traverse rewriteAccReads args
                                PrimOp (Op1 op1 a) -> map (\a' -> NeutralExpr (PrimOp (Op1 op1 a'))) (rewriteAccReads a)
                                PrimOp (Op2 op2 a b) -> (\a' b' -> NeutralExpr (PrimOp (Op2 op2 a' b'))) <$> rewriteAccReads a <*> rewriteAccReads b
                                CtorSaturated q ct tn cn fields -> map (\fs' -> NeutralExpr (CtorSaturated q ct tn cn fs')) (traverse (\(Tuple k v) -> map (Tuple k) (rewriteAccReads v)) fields)
                                Branch pairs def -> (\ps' d' -> NeutralExpr (Branch ps' d')) <$> traverse (\(Pair c b) -> Pair <$> rewriteAccReads c <*> rewriteAccReads b) pairs <*> rewriteAccReads def
                                Let lId lLvl lVal lBody ->
                                  let lName = case lId of
                                        Just (Ident n) -> sanitizeIdent n
                                        Nothing -> "lvl_" <> show (unwrap lLvl)
                                  in if lName == accParam then Nothing
                                     else (\v' b' -> NeutralExpr (Let lId lLvl v' b')) <$> rewriteAccReads lVal <*> rewriteAccReads lBody
                                _ -> if not (Set.member accParam (freeVariables e)) then Just e else Nothing
                              -- Rewrite leaves while allowing `Local accParam` as a no-op leaf.
                              rewriteBodyLeaves e = case stripCodegenWrappers e of
                                NeutralExpr (Fail _) -> Just e
                                NeutralExpr (Local _ _) | localVarName e == Just accParam -> Just e
                                NeutralExpr (Lit (LitRecord outProps))
                                  | Array.length outProps == Array.length fieldEntries
                                  , Array.all (\(Prop k _) -> Map.member k fieldMap) outProps ->
                                      map (\ps' -> NeutralExpr (Lit (LitRecord ps'))) (traverse (\(Prop k v) -> map (Prop k) (rewriteAccReads v)) outProps)
                                NeutralExpr (Update base outProps)
                                  | localVarName base == Just accParam
                                  , Array.all (\(Prop k _) -> Map.member k fieldMap) outProps ->
                                      let updMap = Map.fromFoldable (map (\(Prop k v) -> Tuple k v) outProps)
                                      in map (\ps' -> NeutralExpr (Lit (LitRecord ps'))) (traverse (\f ->
                                           case Map.lookup f.key updMap of
                                             Just v -> map (Prop f.key) (rewriteAccReads v)
                                             Nothing -> Just (Prop f.key (NeutralExpr (Typed f.ty (NeutralExpr (Local (Just (Ident f.varName)) f.lvl)))))
                                         ) fieldEntries)
                                NeutralExpr (Branch pairs def) ->
                                  (\ps' d' -> NeutralExpr (Branch ps' d'))
                                    <$> traverse (\(Pair c b) -> Pair <$> rewriteAccReads c <*> rewriteBodyLeaves b) pairs
                                    <*> rewriteBodyLeaves def
                                NeutralExpr (Let lId lLvl lVal lBody) ->
                                  let lName = case lId of
                                        Just (Ident n) -> sanitizeIdent n
                                        Nothing -> "lvl_" <> show (unwrap lLvl)
                                  in if lName == accParam then Nothing
                                     else (\v' b' -> NeutralExpr (Let lId lLvl v' b')) <$> rewriteAccReads lVal <*> rewriteBodyLeaves lBody
                                _ -> Nothing
                            in if uniqueKeys then
                                 case rewriteBodyLeaves body of
                                   Nothing -> Nothing
                                   Just rwBody ->
                                     let
                                       strMapFields =
                                         if hasMapAdt && Map.member "Data_Ord_ordString" aritiesMap then
                                           Map.fromFoldable $ Array.mapMaybe (\f ->
                                             if codegenExprTypeWithValueEnums valueEnums currentMod false f.ty == mapRustRepr
                                                && isLinearStringMapRecField currentMod reuseContext.localOrdKinds accParam f.key f.varName rwBody
                                             then Just (Tuple f.varName { kind: LinearStringMap, varName: "__fl_sm_" <> f.varName })
                                             else Nothing
                                           ) fieldEntries
                                         else Map.empty
                                       strMapFieldSet = Map.keys strMapFields
                                       scalarStepReuse = stepReuseContext { linearLoopMaps = Map.union strMapFields stepReuseContext.linearLoopMaps }
                                       initFrees = map (\f -> freeVariables f.expr) fieldEntries
                                       initBinds = String.joinWith "" (Array.mapWithIndex (\i f ->
                                         let subF = Array.drop (i + 1) initFrees
                                             iAlive = Set.union alive (Set.union (freeVariables fExpr) (Set.union (freeVariables arr) (Array.foldl Set.union Set.empty subF)))
                                             iRaw = emitExpr renames valueEnums currentMod allZeroArity reuseContext Nothing aritiesMap globalClassFields bound iAlive false f.expr
                                             iTy = inferTypeExpr currentMod aritiesMap globalClassFields bound f.expr
                                             iCode = boxUnbox renames valueEnums globalClassFields currentMod f.ty iTy iRaw
                                             tyStr = codegenExprTypeWithValueEnums valueEnums currentMod true f.ty
                                         in case Map.lookup f.varName strMapFields of
                                           Just lm ->
                                             "    let __fl_sm_init_" <> show i <> ": " <> tyStr <> " = " <> iCode <> ";\n" <>
                                             "    let mut " <> lm.varName <> ": " <> mapPrefix <> "__PurustLinearStringMap = " <> mapPrefix <> "__PurustLinearStringMap::from_map(__fl_sm_init_" <> show i <> ".as_ref());\n" <>
                                             "    drop(__fl_sm_init_" <> show i <> ");\n"
                                           Nothing ->
                                             "    let mut " <> f.varName <> ": " <> tyStr <> " = " <> iCode <> ";\n"
                                       ) fieldEntries)
                                       postLoopMat = String.joinWith "" (Array.mapMaybe (\f ->
                                         map (\lm ->
                                           let tyStr = codegenExprTypeWithValueEnums valueEnums currentMod true f.ty
                                           in "    let mut " <> f.varName <> ": " <> tyStr <> " = " <> lm.varName <> ".into_map();\n"
                                         ) (Map.lookup f.varName strMapFields)
                                       ) fieldEntries)
                                       scalarBound0 = Array.foldl (\b f -> Map.insert f.varName f.ty b) bound fieldEntries
                                       scalarLoopBound = if elParam /= "_" then Map.insert elParam elTy scalarBound0 else scalarBound0
                                       scalarOuterFree = Set.difference (Set.delete elParam (freeVariables rwBody)) accVarSet
                                       scalarLoopAlive = Set.difference (Set.delete elParam (Set.union alive scalarOuterFree)) accVarSet
                                       emitLeafUpdate curBound curAlive leafExpr = case stripCodegenWrappers leafExpr of
                                         NeutralExpr (Fail _) -> "unreachable!();"
                                         NeutralExpr (Local _ _) | localVarName leafExpr == Just accParam -> ""
                                         NeutralExpr (Lit (LitRecord outProps)) ->
                                           let propMap = Map.fromFoldable (map (\(Prop k v) -> Tuple k v) outProps)
                                               orderedExprs = map (\f -> fromMaybe f.expr (Map.lookup f.key propMap)) fieldEntries
                                               eFrees = map freeVariables orderedExprs
                                               allLeafFvs = Array.foldl Set.union Set.empty eFrees
                                               perField = Array.mapWithIndex (\i f ->
                                                 let exprI = fromMaybe f.expr (Array.index orderedExprs i)
                                                     unchanged = localVarName exprI == Just f.varName
                                                     subF = Array.drop (i + 1) eFrees
                                                     aAlive = Set.union curAlive (Array.foldl Set.union Set.empty subF)
                                                 in if unchanged then { prep: "", apply: "" }
                                                    else case Map.lookup f.varName strMapFields of
                                                      Just lm ->
                                                        emitLinearStringMapChain emitExpr renames valueEnums currentMod allZeroArity scalarStepReuse aritiesMap globalClassFields curBound (Set.union curAlive allLeafFvs) (Set.delete f.varName strMapFieldSet) f.varName lm.varName ("sr_" <> show i) exprI
                                                      Nothing ->
                                                        let raw = emitExpr renames valueEnums currentMod allZeroArity scalarStepReuse Nothing aritiesMap globalClassFields curBound aAlive false exprI
                                                            ty = inferTypeExpr currentMod aritiesMap globalClassFields curBound exprI
                                                            code = boxUnbox renames valueEnums globalClassFields currentMod f.ty ty raw
                                                            tyStr = codegenExprTypeWithValueEnums valueEnums currentMod true f.ty
                                                        in { prep: "let __fl_nx_" <> show i <> ": " <> tyStr <> " = " <> code <> "; "
                                                           , apply: f.varName <> " = __fl_nx_" <> show i <> "; "
                                                           }
                                               ) fieldEntries
                                           in "{ " <> String.joinWith "" (map _.prep perField) <> String.joinWith "" (map _.apply perField) <> "}"
                                         NeutralExpr (Branch pairs def) ->
                                           let pArr = NonEmptyArray.toArray pairs
                                               emitBranches idx = case Array.index pArr idx of
                                                 Nothing -> emitLeafUpdate curBound curAlive def
                                                 Just (Pair cond arm) ->
                                                   let restFvs = Set.union (freeVariables arm) (Set.union (freeVariables def) (Array.foldl (\a (Pair c2 b2) -> Set.union a (Set.union (freeVariables c2) (freeVariables b2))) Set.empty (Array.drop (idx + 1) pArr)))
                                                       cAlive = Set.union accVarSet (Set.union curAlive restFvs)
                                                       cRaw = emitExpr renames valueEnums currentMod allZeroArity scalarStepReuse Nothing aritiesMap globalClassFields curBound cAlive false cond
                                                       cTy = inferTypeExpr currentMod aritiesMap globalClassFields curBound cond
                                                       cCode = boxUnbox renames valueEnums globalClassFields currentMod Boolean cTy cRaw
                                                   in "if " <> cCode <> " { " <> emitLeafUpdate curBound curAlive arm <> " } else { " <> emitBranches (idx + 1) <> " }"
                                           in emitBranches 0
                                         NeutralExpr (Let lId lLvl lVal lBody) ->
                                           let lName = case lId of
                                                 Just (Ident n) -> sanitizeIdent n
                                                 Nothing -> "lvl_" <> show (unwrap lLvl)
                                               vAlive = Set.union accVarSet (Set.union curAlive (freeVariables lBody))
                                           in case tryEmitFusedLetLeaf emitExpr renames valueEnums currentMod allZeroArity scalarStepReuse aritiesMap globalClassFields curBound vAlive lName lVal lBody (\nb b -> emitLeafUpdate nb curAlive b) of
                                             Just fused -> fused
                                             Nothing ->
                                               let vRaw = emitExpr renames valueEnums currentMod allZeroArity scalarStepReuse Nothing aritiesMap globalClassFields curBound vAlive false lVal
                                                   vTy = inferTypeExpr currentMod aritiesMap globalClassFields curBound lVal
                                                   nextBound = Map.insert lName vTy curBound
                                               in "{ let mut " <> lName <> " = " <> vRaw <> "; " <> emitLeafUpdate nextBound curAlive lBody <> " }"
                                         _ -> ""
                                       updateCode = emitLeafUpdate scalarLoopBound scalarLoopAlive rwBody
                                       finalRecExpr = NeutralExpr (Typed accTy (NeutralExpr (Lit (LitRecord (map (\f -> Prop f.key (NeutralExpr (Typed f.ty (NeutralExpr (Local (Just (Ident f.varName)) f.lvl))))) fieldEntries)))))
                                       finalRecCode = boxToWithAlive accTy scalarBound0 alive finalRecExpr
                                       loopBodyCode =
                                         if unwrapType elTy == Int then
                                           "    match purust_core::IntItems::from(&__fl_arr) {\n" <>
                                           "        purust_core::IntItems::Ints32(__fl_ints) => {\n" <>
                                           "            for &__fl_el32 in __fl_ints.iter() {\n                let __fl_el: i64 = __fl_el32 as i64;\n" <>
                                           intBindEl <>
                                           "                " <> updateCode <> "\n            }\n        }\n" <>
                                           "        purust_core::IntItems::Ints(__fl_ints) => {\n" <>
                                           "            for &__fl_el in __fl_ints.iter() {\n" <>
                                           intBindEl <>
                                           "                " <> updateCode <> "\n            }\n        }\n" <>
                                           "        _ => {\n" <>
                                           "            for __fl_el in __fl_arr.array_iter() {\n" <>
                                           boxedBindEl <>
                                           "                " <> updateCode <> "\n            }\n        }\n    }\n"
                                         else if unwrapType elTy == Number then
                                           "    match purust_core::IntItems::from(&__fl_arr) {\n" <>
                                           "        purust_core::IntItems::Numbers(__fl_nums) => {\n" <>
                                           "            for &__fl_el in __fl_nums.iter() {\n" <>
                                           numBindEl <>
                                           "                " <> updateCode <> "\n            }\n        }\n" <>
                                           "        _ => {\n" <>
                                           "            for __fl_el in __fl_arr.array_iter() {\n" <>
                                           boxedBindEl <>
                                           "                " <> updateCode <> "\n            }\n        }\n    }\n"
                                         else case borrowAdtTy of
                                           Just adtTyStr ->
                                             "    if let std::option::Option::Some(__fl_slice) = __fl_arr.boxed_array_slice_now() {\n" <>
                                             "        for __fl_el in __fl_slice.iter() {\n" <>
                                             "            let " <> elParam <> ": &" <> adtTyStr <> " = (__fl_el).unwrap_class::<" <> adtTyStr <> ">();\n" <>
                                             "            " <> updateCode <> "\n        }\n" <>
                                             "    } else {\n" <>
                                             "        for __fl_el in __fl_arr.array_iter() {\n" <>
                                             "            let __fl_adt_owned = (__fl_el).unwrap_class_shared::<" <> adtTyStr <> ">();\n" <>
                                             "            let " <> elParam <> ": &" <> adtTyStr <> " = __fl_adt_owned.as_ref();\n" <>
                                             "            " <> updateCode <> "\n        }\n    }\n"
                                           Nothing -> case borrowScalarSliceMethod of
                                             Just unwrapM ->
                                               "    if let std::option::Option::Some(__fl_slice) = __fl_arr.boxed_array_slice_now() {\n" <>
                                               "        for __fl_el in __fl_slice.iter() {\n" <>
                                               "            let mut " <> elParam <> " = (__fl_el)." <> unwrapM <> "();\n" <>
                                               "            " <> updateCode <> "\n        }\n" <>
                                               "    } else {\n" <>
                                               "        for __fl_el in __fl_arr.array_iter() {\n" <>
                                               boxedBindEl <>
                                               "            " <> updateCode <> "\n        }\n    }\n"
                                             Nothing -> if borrowStrEl then
                                               "    if let std::option::Option::Some(__fl_slice) = __fl_arr.boxed_array_slice_now() {\n" <>
                                               "        for __fl_el in __fl_slice.iter() {\n" <>
                                               strSliceBindEl <>
                                               "            " <> updateCode <> "\n        }\n" <>
                                               "    } else {\n" <>
                                               "        for __fl_el in __fl_arr.array_iter() {\n" <>
                                               strOwnedBindEl <>
                                               "            " <> updateCode <> "\n        }\n    }\n"
                                             else if borrowRecordEl then
                                               "    if let std::option::Option::Some(__fl_slice) = __fl_arr.boxed_array_slice_now() {\n" <>
                                               "        for __fl_el in __fl_slice.iter() {\n" <>
                                               sliceBindEl <>
                                               "            " <> updateCode <> "\n        }\n" <>
                                               "    } else {\n" <>
                                               "        for __fl_el in __fl_arr.array_iter() {\n" <>
                                               boxedBindEl <>
                                               "            " <> updateCode <> "\n        }\n    }\n"
                                             else
                                               "    for __fl_el in __fl_arr.array_iter() {\n" <>
                                               boxedBindEl <>
                                               "        " <> updateCode <> "\n    }\n"
                                     in Just ("{\n" <> initBinds <> "    let __fl_arr = " <> arrCode <> ";\n" <> loopBodyCode <> postLoopMat <> "    " <> finalRecCode <> "\n}")
                               else Nothing
                      _ -> Nothing
                  strStreamCode =
                    if isRight then Nothing
                    else
                      let emitFoldStrRef tag argAlive e = case stripCodegenWrappers e of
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
                          cpArg = case stripCodegenWrappers arr of
                            NeutralExpr (App pFn pArgs) -> case directCallName currentMod pFn, NonEmptyArray.toArray pArgs of
                              Just "Data_String_CodePoints_toCodePointArray", [ s ] -> Just s
                              Just "Data_String_CodePoints__toCodePointArray", [ _, _, s ] -> Just s
                              _, _ -> Nothing
                            NeutralExpr (UncurriedApp pFn pArgs) -> case directCallName currentMod pFn, pArgs of
                              Just "Data_String_CodePoints_toCodePointArray", [ s ] -> Just s
                              Just "Data_String_CodePoints__toCodePointArray", [ _, _, s ] -> Just s
                              _, _ -> Nothing
                            _ -> Nothing
                          chArg = case stripCodegenWrappers arr of
                            NeutralExpr (App pFn pArgs) -> case directCallName currentMod pFn, NonEmptyArray.toArray pArgs of
                              Just "Data_String_CodeUnits_toCharArray", [ s ] -> Just s
                              _, _ -> Nothing
                            NeutralExpr (UncurriedApp pFn pArgs) -> case directCallName currentMod pFn, pArgs of
                              Just "Data_String_CodeUnits_toCharArray", [ s ] -> Just s
                              _, _ -> Nothing
                            _ -> Nothing
                      in case cpArg of
                        Just sExpr | unwrapType elTy == Int || unwrapType elTy == Any ->
                          let Tuple sBind sRef = emitFoldStrRef "__cp_s_owned" (Set.union alive (freeVariables fExpr)) sExpr
                              asciiCond = fromMaybe "__cp_s.is_ascii()" (localVarName sExpr >>= \nm -> Map.lookup nm reuseContext.knownAsciiStrVars)
                              bindAscii = if elParam /= "_" then "            let mut " <> elParam <> " = " <> (if unwrapType elTy == Int then "__cp_b as i64" else "crate::mk_int(__cp_b as i64)") <> ";\n" else ""
                              bindUni = if elParam /= "_" then "            let mut " <> elParam <> " = " <> (if unwrapType elTy == Int then "__cp_v" else "crate::mk_int(__cp_v)") <> ";\n" else ""
                              i32CpVars =
                                if unwrapType accTy == Int && unwrapType elTy == Int && accParam /= "_" && not (bodyTooLargeOrNestedForInt32 body) && bodyUsesInt32Ops currentMod body then
                                  let shadowed = boundNames body
                                      unsafe = unsafeInt32Vars currentMod "" body
                                  in if not (Set.member accParam shadowed) && not (Set.member accParam unsafe) then
                                       let s0 = Set.singleton accParam
                                       in if isNativeInt32Expr s0 body then s0 else Set.empty
                                     else Set.empty
                                else Set.empty
                              asciiLoop64 =
                                "        for &__cp_b in __cp_s.as_bytes() {\n" <>
                                bindAcc <> bindAscii <>
                                "            __fl_acc = " <> stepBody <> ";\n" <>
                                "        }\n"
                              asciiLoop =
                                if Set.isEmpty i32CpVars then asciiLoop64
                                else
                                  let i32LoopCtx = Just { name: "", params: [], view: Nothing, tco: false, impl: Nothing, captures: [], int32Vars: i32CpVars }
                                      stepBodyI32 = emitInt32Expr emitExpr renames valueEnums currentMod allZeroArity stepReuseContext i32LoopCtx aritiesMap globalClassFields loopBound loopAlive body
                                      bindAccI32 = "            let mut " <> accParam <> ": i32 = __fl_acc_i32;\n"
                                  in "        if ((__fl_acc as i32) as i64) == __fl_acc {\n" <>
                                     "            let mut __fl_acc_i32: i32 = __fl_acc as i32;\n" <>
                                     "            for &__cp_b in __cp_s.as_bytes() {\n" <>
                                     bindAccI32 <> bindAscii <>
                                     "                __fl_acc_i32 = " <> stepBodyI32 <> ";\n" <>
                                     "            }\n" <>
                                     "            __fl_acc = __fl_acc_i32 as i64;\n" <>
                                     "        } else {\n" <> asciiLoop64 <> "        }\n"
                          in Just
                            ( "{\n    let mut __fl_acc: " <> accTyStr <> " = " <> initCode <> ";\n" <>
                              sBind <> "    let __cp_s: &str = " <> sRef <> ";\n" <>
                              "    if " <> asciiCond <> " {\n" <>
                              asciiLoop <>
                              "    } else {\n" <>
                              "        let __cp_bytes = __cp_s.as_bytes();\n" <>
                              "        let mut __cp_pos = 0usize;\n" <>
                              "        while let std::option::Option::Some(__cp_v) = purust_core::purust_decode_code_point_bytes(__cp_bytes, &mut __cp_pos) {\n" <>
                              bindAcc <> bindUni <>
                              "            __fl_acc = " <> stepBody <> ";\n" <>
                              "        }\n" <>
                              "    }\n    __fl_acc\n}"
                            )
                        _ -> case chArg of
                          Just sExpr | unwrapType elTy == Char || unwrapType elTy == Any ->
                            let Tuple sBind sRef = emitFoldStrRef "__ch_s_owned" (Set.union alive (freeVariables fExpr)) sExpr
                                bindCh = if elParam /= "_" then "        let mut " <> elParam <> " = " <> (if unwrapType elTy == Char then "__ch_el" else "purust_core::Value::Char(__ch_el)") <> ";\n" else ""
                            in Just
                              ( "{\n    let mut __fl_acc: " <> accTyStr <> " = " <> initCode <> ";\n" <>
                                sBind <> "    let __ch_s: &str = " <> sRef <> ";\n" <>
                                "    for __ch_el in __ch_s.chars() {\n" <>
                                bindAcc <> bindCh <>
                                "        __fl_acc = " <> stepBody <> ";\n" <>
                                "    }\n    __fl_acc\n}"
                              )
                          _ -> Nothing
                  strConcatFoldCode =
                    if isRight || unwrapType accTy /= String || accParam == "_" then Nothing
                    else
                      let matchAppend e = case stripCodegenWrappers e of
                            NeutralExpr (PrimOp (Op2 OpStringAppend a b))
                              | localVarName a == Just accParam && not (Set.member accParam (freeVariables b)) -> Just b
                            NeutralExpr (App fn args)
                              | directCallName currentMod fn == Just "Data_Semigroup_concatString"
                              , [ a, b ] <- NonEmptyArray.toArray args
                              , localVarName a == Just accParam && not (Set.member accParam (freeVariables b)) -> Just b
                            NeutralExpr (UncurriedApp fn args)
                              | directCallName currentMod fn == Just "Data_Semigroup_concatString"
                              , [ a, b ] <- args
                              , localVarName a == Just accParam && not (Set.member accParam (freeVariables b)) -> Just b
                            _ -> Nothing
                      in case matchAppend body of
                        Just rhs | elParam /= "_" && localVarName rhs == Just elParam ->
                          Just $
                            "{\n    let mut __fl_acc: String = " <> initCode <> ";\n" <>
                            "    let __fl_arr = " <> arrCode <> ";\n" <>
                            "    if let std::option::Option::Some(__fl_slice) = __fl_arr.boxed_array_slice_now() {\n" <>
                            "        purust_core::purust_concat_string_slice(&mut __fl_acc, __fl_slice);\n" <>
                            "    } else {\n" <>
                            "        for __fl_el in __fl_arr.array_iter() { __fl_acc.push_str(__fl_el.unwrap_string_ref()); }\n" <>
                            "    }\n" <>
                            "    __fl_acc\n}"
                        _ -> Nothing
                  mapToArrayFoldCode =
                    if isRight || not hasMapAdt then Nothing
                    else
                      let matchedMap = case stripCodegenWrappers arr of
                            NeutralExpr (App aFn aArgs) -> case MapIntrinsics.matchMapIntrinsicCall currentMod reuseContext.localOrdKinds true true aFn (NonEmptyArray.toArray aArgs) of
                              Just (MapToArray { map: mp }) -> Just mp
                              _ -> Nothing
                            NeutralExpr (UncurriedApp aFn aArgs) -> case MapIntrinsics.matchMapIntrinsicCall currentMod reuseContext.localOrdKinds true true aFn aArgs of
                              Just (MapToArray { map: mp }) -> Just mp
                              _ -> Nothing
                            _ -> Nothing
                          onlyTupleFieldProj targetVar = go
                            where
                            go e = case stripCodegenWrappers e of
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
                              _ -> Array.all go (exprChildren e)
                          mapTy' = ADT "Map" [ "Data", "Map", "Internal", "Map" ] []
                          tupleTy' = ADT "Tuple" [ "Data", "Tuple", "Tuple" ] []
                          mapRepr' = codegenExprTypeWithValueEnums valueEnums currentMod false mapTy'
                      in case matchedMap of
                        Nothing -> Nothing
                        Just mpExpr ->
                          let srcAlive = Set.union alive (freeVariables fExpr)
                              mapPrefix' = if currentMod == "Data_Map_Internal" then "crate::" else "Purs_Data_Map_Internal::"
                              Tuple mBind mRef = case stripCodegenWrappers mpExpr of
                                NeutralExpr (Local (Just (Ident n)) _) ->
                                  let nSan = sanitizeIdent n
                                      lTy = fromMaybe Any (Map.lookup nSan bound)
                                      lRepr = codegenExprTypeWithValueEnums valueEnums currentMod false lTy
                                  in if lRepr == mapRepr' then
                                       Tuple "" (nSan <> ".as_ref()")
                                     else if lRepr == "crate::UnknownType" then
                                       Tuple "" (nSan <> ".unwrap_class::<" <> mapPrefix' <> "Map>()")
                                     else
                                       Tuple ("    let __mta_m = " <> boxToWithAlive mapTy' bound srcAlive mpExpr <> ";\n") "__mta_m.as_ref()"
                                NeutralExpr (Accessor recBase (GetProp k))
                                  | Just bNm <- localVarName recBase
                                  , Just bTy <- Map.lookup bNm bound
                                  , codegenExprTypeWithValueEnums valueEnums currentMod false bTy == "crate::UnknownType"
                                  , Just rec <- closedRecordStruct renames reuseContext.knownRecordShapes bTy
                                  , Set.member k rec.fieldSet ->
                                      let refE = if Set.member bNm reuseContext.borrowedRefValVars then bNm else "&(" <> bNm <> ")"
                                      in Tuple ("    let __mta_m_cow: std::borrow::Cow<'_, crate::UnknownType> = match " <> refE <> " { purust_core::Value::" <> rec.structName <> "(ref __rr) => std::borrow::Cow::Borrowed(__rr." <> recordFieldIdent renames k <> ".as_ref().unwrap()), __rb => std::borrow::Cow::Owned(__rb.get_" <> fieldBase renames k <> "()) };\n") ("__mta_m_cow.unwrap_class::<" <> mapPrefix' <> "Map>()")
                                _ -> Tuple ("    let __mta_m = " <> boxToWithAlive mapTy' bound srcAlive mpExpr <> ";\n") "__mta_m.as_ref()"
                              accPat = if accParam == "_" then "__mta_acc" else "mut " <> accParam
                              useVirtualTuple = elParam /= "_" && onlyTupleFieldProj elParam body
                              mtaReuse =
                                if useVirtualTuple then
                                  cleanedReuse { borrowedTupleVars = Map.insert elParam { kVar: "__mta_k", vVar: "__mta_v" } cleanedReuse.borrowedTupleVars }
                                else stepReuseContext
                              mtaStepRaw = emitExpr renames valueEnums currentMod allZeroArity mtaReuse Nothing aritiesMap globalClassFields loopBound loopAlive false body
                              mtaStepTy = inferTypeExpr currentMod aritiesMap globalClassFields loopBound body
                              mtaStepCode = boxUnbox renames valueEnums globalClassFields currentMod accTy mtaStepTy mtaStepRaw
                              elBind =
                                if elParam == "_" || useVirtualTuple then ""
                                else if borrowAdtTy == Just tupleRust then
                                  "let __mta_tup = " <> tupleRust <> "::Tuple(__mta_k.clone(), __mta_v.clone()); let " <> elParam <> ": &" <> tupleRust <> " = &__mta_tup; "
                                else
                                  "let mut " <> elParam <> " = " <> boxUnbox renames valueEnums globalClassFields currentMod elTy tupleTy' ("std::rc::Rc::new(" <> tupleRust <> "::Tuple(__mta_k.clone(), __mta_v.clone()))") <> "; "
                          in Just ("{\n    let __mta_init: " <> accTyStr <> " = " <> initCode <> ";\n" <> mBind <> "    " <> mapPrefix <> "__purust_map_fold_entries(" <> mRef <> ", __mta_init, |" <> accPat <> ": " <> accTyStr <> ", __mta_k: &crate::UnknownType, __mta_v: &crate::UnknownType| -> " <> accTyStr <> " { " <> elBind <> mtaStepCode <> " })\n}")
                  virtualProdFoldCode =
                    if isRight || borrowStrEl || isJust borrowAdtTy || borrowRecordEl || isJust borrowScalarSliceMethod then Nothing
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
                            NeutralExpr (App pFn pArgs) -> case arrayIntrinsicCall currentMod false pFn (NonEmptyArray.toArray pArgs) of
                              Just (FilterArray fp) -> Just fp
                              _ -> Nothing
                            NeutralExpr (UncurriedApp pFn pArgs) -> case arrayIntrinsicCall currentMod false pFn pArgs of
                              Just (FilterArray fp) -> Just fp
                              _ -> Nothing
                            _ -> Nothing
                          matchMapProd e = case stripCodegenWrappers e of
                            NeutralExpr (App pFn pArgs) -> case arrayIntrinsicCall currentMod false pFn (NonEmptyArray.toArray pArgs) of
                              Just (MapArray mp) -> Just mp
                              _ -> Nothing
                            NeutralExpr (UncurriedApp pFn pArgs) -> case arrayIntrinsicCall currentMod false pFn pArgs of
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
                                      bindAcc <> elBind64 <> "            __fl_acc = " <> stepBody <> ";\n"
                                    else
                                      "            if " <> predCond64 <> " {\n" <> bindAcc <> elBind64 <> "                __fl_acc = " <> stepBody <> ";\n            }\n"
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
                                          step32 =
                                            if predCondI32 == "" then
                                              bindAccI32 <> bindElI32 <> "            __fl_acc_i32 = " <> stepI32 <> ";\n"
                                            else
                                              "            if " <> predCondI32 <> " {\n" <> bindAccI32 <> bindElI32 <> "                __fl_acc_i32 = " <> stepI32 <> ";\n            }\n"
                                      in "    if ((__fl_acc as i32) as i64) == __fl_acc && ((__rf_lo as i32) as i64) == __rf_lo && ((__rf_hi as i32) as i64) == __rf_hi && __rf_hi < (i32::MAX as i64) && __rf_lo < (i32::MAX as i64) {\n" <>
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
                              in Just ("{\n    let mut __fl_acc: " <> accTyStr <> " = " <> initCode <> ";\n    let __rf_lo: i64 = " <> loCode <> ";\n    let __rf_hi: i64 = " <> hiCode <> ";\n" <> loopBody <> "    __fl_acc\n}")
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
                                      "    match purust_core::IntItems::from(&__fl_arr) {\n" <>
                                      "        purust_core::IntItems::Ints32(__fl_ints) => {\n" <>
                                      "            for &__fl_el32 in __fl_ints.iter() {\n                let __fl_el: i64 = __fl_el32 as i64;\n" <>
                                      "                if { " <> pBindInt <> pCondExpr <> " } {\n" <> bindAcc <> intBindEl <> "                    __fl_acc = " <> stepBody <> ";\n                }\n            }\n        }\n" <>
                                      "        purust_core::IntItems::Ints(__fl_ints) => {\n" <>
                                      "            for &__fl_el in __fl_ints.iter() {\n" <>
                                      "                if { " <> pBindInt <> pCondExpr <> " } {\n" <> bindAcc <> intBindEl <> "                    __fl_acc = " <> stepBody <> ";\n                }\n            }\n        }\n" <>
                                      "        _ => {\n" <>
                                      "            for __fl_el in __fl_arr.array_iter() {\n" <>
                                      "                if { " <> pBindBoxed <> pCondExpr <> " } {\n" <> bindAcc <> boxedBindEl <> "                    __fl_acc = " <> stepBody <> ";\n                }\n            }\n        }\n    }\n    __fl_acc\n}"
                                    else if unwrapType elTy == Number then
                                      "{\n    let mut __fl_acc: " <> accTyStr <> " = " <> initCode <> ";\n    let __fl_arr = " <> innerArrCode <> ";\n" <>
                                      "    match purust_core::IntItems::from(&__fl_arr) {\n" <>
                                      "        purust_core::IntItems::Numbers(__fl_nums) => {\n" <>
                                      "            for &__fl_el in __fl_nums.iter() {\n" <>
                                      "                if { " <> pBindNum <> pCondExpr <> " } {\n" <> bindAcc <> numBindEl <> "                    __fl_acc = " <> stepBody <> ";\n                }\n            }\n        }\n" <>
                                      "        _ => {\n" <>
                                      "            for __fl_el in __fl_arr.array_iter() {\n" <>
                                      "                if { " <> pBindBoxed <> pCondExpr <> " } {\n" <> bindAcc <> boxedBindEl <> "                    __fl_acc = " <> stepBody <> ";\n                }\n            }\n        }\n    }\n    __fl_acc\n}"
                                    else
                                      "{\n    let mut __fl_acc: " <> accTyStr <> " = " <> initCode <> ";\n    let __fl_arr = " <> innerArrCode <> ";\n" <>
                                      "    for __fl_el in __fl_arr.array_iter() {\n" <>
                                      "        if { " <> pBindBoxed <> pCondExpr <> " } {\n" <> bindAcc <> boxedBindEl <> "            __fl_acc = " <> stepBody <> ";\n        }\n    }\n    __fl_acc\n}"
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
                                  in case matchRangeProd mp.arr of
                                    Just rg | not mp.withIndex && (unwrapType mInTy == Int || unwrapType mInTy == Any) ->
                                      let loCode = boxToWithAlive Int bound (Set.unions [ alive, freeVariables fExpr, mFvs, freeVariables rg.hi ]) rg.lo
                                          hiCode = boxToWithAlive Int bound (Set.unions [ alive, freeVariables fExpr, mFvs ]) rg.hi
                                          mBindRg = if mParam /= "_" then
                                            if unwrapType mInTy == Int then "let mut " <> mParam <> ": i64 = __rf_i; "
                                            else "let mut " <> mParam <> " = crate::mk_int(__rf_i); "
                                            else ""
                                          stepM = elBindFromMap mBindRg <> bindAcc <> "            __fl_acc = " <> stepBody <> ";\n"
                                      in Just ("{\n    let mut __fl_acc: " <> accTyStr <> " = " <> initCode <> ";\n    let __rf_lo: i64 = " <> loCode <> ";\n    let __rf_hi: i64 = " <> hiCode <> ";\n" <>
                                               "    if __rf_lo <= __rf_hi {\n        for __rf_i in __rf_lo..=__rf_hi {\n" <> stepM <> "        }\n" <>
                                               (if rg.bidir then "    } else {\n        for __rf_i in (__rf_hi..=__rf_lo).rev() {\n" <> stepM <> "        }\n    }\n" else "    }\n") <>
                                               "    __fl_acc\n}")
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
                                      in if unwrapType mInTy == Int then
                                           Just ("{\n    let mut __fl_acc: " <> accTyStr <> " = " <> initCode <> ";\n    let __fl_arr = " <> innerArrCode <> ";\n" <>
                                                 "    match purust_core::IntItems::from(&__fl_arr) {\n" <>
                                                 "        purust_core::IntItems::Ints32(__fl_ints) => {\n" <>
                                                 "            " <> (if mp.withIndex then "for (__fl_idx, &__fl_el32) in __fl_ints.iter().enumerate()" else "for &__fl_el32 in __fl_ints.iter()") <> " {\n                let __fl_el: i64 = __fl_el32 as i64;\n" <> elBindFromMap mBindInt <> bindAcc <> "                __fl_acc = " <> stepBody <> ";\n            }\n        }\n" <>
                                                 "        purust_core::IntItems::Ints(__fl_ints) => {\n" <>
                                                 "            " <> intFor <> " {\n" <> elBindFromMap mBindInt <> bindAcc <> "                __fl_acc = " <> stepBody <> ";\n            }\n        }\n" <>
                                                 "        _ => {\n" <>
                                                 "            " <> boxFor <> " {\n" <> elBindFromMap mBindBoxed <> bindAcc <> "                __fl_acc = " <> stepBody <> ";\n            }\n        }\n    }\n    __fl_acc\n}")
                                         else if unwrapType mInTy == Number then
                                           Just ("{\n    let mut __fl_acc: " <> accTyStr <> " = " <> initCode <> ";\n    let __fl_arr = " <> innerArrCode <> ";\n" <>
                                                 "    match purust_core::IntItems::from(&__fl_arr) {\n" <>
                                                 "        purust_core::IntItems::Numbers(__fl_nums) => {\n" <>
                                                 "            " <> numFor <> " {\n" <> elBindFromMap mBindNum <> bindAcc <> "                __fl_acc = " <> stepBody <> ";\n            }\n        }\n" <>
                                                 "        _ => {\n" <>
                                                 "            " <> boxFor <> " {\n" <> elBindFromMap mBindBoxed <> bindAcc <> "                __fl_acc = " <> stepBody <> ";\n            }\n        }\n    }\n    __fl_acc\n}")
                                         else Nothing
                                Nothing -> Nothing
                            Nothing -> Nothing
                in case mapToArrayFoldCode, strStreamCode, strConcatFoldCode of
                  Just mc, _, _ -> mc
                  Nothing, Just sc, _ -> sc
                  Nothing, Nothing, Just sc -> sc
                  Nothing, Nothing, Nothing -> case mapBatchCode of
                    Just bc -> bc
                    Nothing -> case composeFoldCode of
                      Just cc -> cc
                      Nothing -> case scalarRecAccCode, virtualProdFoldCode of
                        Just sc, _ -> sc
                        Nothing, Just vc -> vc
                        Nothing, Nothing ->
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
                                  nothingExpr = "std::rc::Rc::new(" <> maybeLatchPfx <> "Maybe::Nothing)"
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
                                      "    match purust_core::IntItems::from(&__fl_arr) {\n" <>
                                      "        purust_core::IntItems::Ints32(__fl_ints) => {\n" <>
                                      "            if !__fl_ints.is_empty() {\n" <> hoistDecls <>
                                      "                for &__fl_el32 in " <> iterExpr <> " {\n                    let __fl_el: i64 = __fl_el32 as i64;\n" <> intBindEl <>
                                      "                    if " <> predCode <> " { __fl_found = std::option::Option::Some(" <> payCode <> "); break; }\n" <>
                                      "                }\n" <>
                                      "            }\n" <>
                                      "        }\n" <>
                                      "        purust_core::IntItems::Ints(__fl_ints) => {\n" <>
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
                                      "    match purust_core::IntItems::from(&__fl_arr) {\n" <>
                                      "        purust_core::IntItems::Numbers(__fl_nums) => {\n" <>
                                      "            if !__fl_nums.is_empty() {\n" <> hoistDecls <>
                                      "                for &__fl_el in " <> iterExpr <> " {\n" <> numBindEl <>
                                      "                    if " <> predCode <> " { __fl_found = std::option::Option::Some(" <> payCode <> "); break; }\n" <>
                                      "                }\n" <>
                                      "            }\n" <>
                                      "        }\n" <>
                                      "        _ => {\n" <> latchBoxedLoop <> "\n        }\n" <>
                                      "    }\n" <> wrapOpt <> "}"
                                 else
                                   "{\n    let mut __fl_found: std::option::Option<" <> optRustTy <> "> = std::option::Option::None;\n    let __fl_arr = " <> arrCode <> ";\n" <>
                                   latchBoxedLoop <> "\n" <> wrapOpt <> "}"
                            Nothing ->
                              let hoistedInts = hoistableIntVarsFor body [ body ]
                                  hoistDecls = foldMap (\v -> "            let mut " <> v <> ": i64 = (" <> v <> ").unwrap_int();\n") hoistedInts
                                  foldBound = Array.foldl (\m v -> Map.insert v Int m) loopBound hoistedInts
                                  foldReuse = stepReuseContext { borrowedRefValVars = Array.foldl (\s v -> Set.delete v s) stepReuseContext.borrowedRefValVars hoistedInts }
                                  effStepBody =
                                    if Array.null hoistedInts then stepBody
                                    else
                                      let raw = emitExpr renames valueEnums currentMod allZeroArity foldReuse Nothing aritiesMap globalClassFields foldBound loopAlive false body
                                          ty = inferTypeExpr currentMod aritiesMap globalClassFields foldBound body
                                      in boxUnbox renames valueEnums globalClassFields currentMod accTy ty raw
                                  effIntIter =
                                    if Array.null hoistedInts then intIter
                                    else
                                      let iterExpr = if isRight then "__fl_ints.iter().rev()" else "__fl_ints.iter()"
                                      in "        if !__fl_ints.is_empty() {\n" <> hoistDecls <> "            for &__fl_el in " <> iterExpr <> " {\n" <> bindAcc <> intBindEl <> "                __fl_acc = " <> effStepBody <> ";\n            }\n        }"
                                  effBoxedIter =
                                    if Array.null hoistedInts then boxedIter
                                    else if isRight then
                                      "        let __fl_len = __fl_arr.array_len();\n        if __fl_len > 0 {\n" <> hoistDecls <> "            for __fl_i in (0..__fl_len).rev() {\n                let __fl_el = __fl_arr.array_get(__fl_i);\n" <> bindAcc <> boxedBindEl <> "                __fl_acc = " <> effStepBody <> ";\n            }\n        }"
                                    else
                                      "        if __fl_arr.array_len() > 0 {\n" <> hoistDecls <> "            for __fl_el in __fl_arr.array_iter() {\n" <> bindAcc <> boxedBindEl <> "                __fl_acc = " <> effStepBody <> ";\n            }\n        }"
                              in if unwrapType elTy == Int then
                                let i32FoldVars =
                                      if unwrapType accTy == Int && accParam /= "_" && not (bodyTooLargeOrNestedForInt32 body) && bodyUsesInt32Ops currentMod body then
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
                                      in if Array.null hoistedInts then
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
                                in "{\n    let mut __fl_acc: " <> accTyStr <> " = " <> initCode <> ";\n    let __fl_arr = " <> arrCode <> ";\n" <>
                                   "    match purust_core::IntItems::from(&__fl_arr) {\n" <>
                                   "        purust_core::IntItems::Ints32(__fl_ints) => {\n" <> int32IterFinal <> "\n        }\n" <>
                                   "        purust_core::IntItems::Ints(__fl_ints) => {\n" <> intIterFinal <> "\n        }\n" <>
                                   "        _ => {\n" <> effBoxedIter <> "\n        }\n    }\n    __fl_acc\n}"
                              else if unwrapType elTy == Number then
                                let numIterExpr = if isRight then "__fl_nums.iter().rev()" else "__fl_nums.iter()"
                                    numFoldIter =
                                      if Array.null hoistedInts then
                                        "        for &__fl_el in " <> numIterExpr <> " {\n" <> bindAcc <> numBindEl <> "            __fl_acc = " <> stepBody <> ";\n        }"
                                      else
                                        "        if !__fl_nums.is_empty() {\n" <> hoistDecls <> "            for &__fl_el in " <> numIterExpr <> " {\n" <> bindAcc <> numBindEl <> "                __fl_acc = " <> effStepBody <> ";\n            }\n        }"
                                in "{\n    let mut __fl_acc: " <> accTyStr <> " = " <> initCode <> ";\n    let __fl_arr = " <> arrCode <> ";\n" <>
                                   "    match purust_core::IntItems::from(&__fl_arr) {\n" <>
                                   "        purust_core::IntItems::Numbers(__fl_nums) => {\n" <> numFoldIter <> "\n        }\n" <>
                                   "        _ => {\n" <> effBoxedIter <> "\n        }\n    }\n    __fl_acc\n}"
                              else
                                "{\n    let mut __fl_acc: " <> accTyStr <> " = " <> initCode <> ";\n    let __fl_arr = " <> arrCode <> ";\n" <>
                                effBoxedIter <> "\n    __fl_acc\n}"
          in boxUnbox renames valueEnums globalClassFields currentMod appTy accTy loopCode
        Nothing -> "unimplemented!()"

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
