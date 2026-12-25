-- | Emits basic array intrinsics: snoc, enumFromTo, unzip, map/mapWithIndex, and filter.
module Purust.CodeGen.Array.EmitBasic
  ( emitArrayBasic
  ) where

import Prelude
import PureScript.Backend.Optimizer.Syntax (BackendAccessor(..), BackendSyntax(..), Level(..))
import PureScript.Backend.Optimizer.Semantics (NeutralExpr(..))
import Purust.DataLayout (ValueEnums)
import Purust.Utf16 (rustStrLiteral)
import PureScript.Backend.Optimizer.CoreFn (ExprType(..), Ident(..), Literal(..), ProperName(..))
import Data.Array as Array
import Data.Array.NonEmpty as NonEmptyArray
import Data.Newtype (unwrap)
import Data.Tuple (Tuple(..))
import Data.Set as Set
import Data.String as String
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe, isJust, isNothing, maybe)
import Purust.CodeGen.Types (ArrayIntrinsic(..), ArrayPushTarget(..), EmitExprFn, LoopContext, ReuseContext, UnboxedRetKind(..))
import Purust.CodeGen.TypeRepr (boundNames, boxUnbox, codegenExprTypeWithValueEnums, directCallName, exprChildren, extractAllArgTypes, extractDirectAbsParams, extractFinalRetType, freeVariables, isTrivialPureArg, localIdentOf, localVarName, sanitizeIdent, strVarIsBorrowSafe, stripCodegenWrappers, unwrapType)
import Purust.CodeGen.TypeRepr.Render (float32ExprType, isFloat32Type)
import Purust.CodeGen.Array.AutoPar (ParOpKind(..), parOutKind, wrapParFilterSlice, wrapParMapSlice)
import Purust.CodeGen.Array.AutoParCaps (analyzeParBodyWithCaps, applyParSliceCaps, wrapParSliceCaptures, wrapParSliceOpt)
import Purust.CodeGen.Array.AutoGpu (tryPlanGpuMap, wrapGpu3TierMapBoolToI32)
import Purust.CodeGen.Array.AutoGpuCaps (tryEmitMapRange, tryPlanGpuMapWithCaps, wrapGpu3TierMapI32ToBoolWithCaps, wrapGpu3TierMapI32WithCaps, wrapGpuResidentMapI32NativeWithCaps, wrapGpuResidentMapI32OptWithCaps)
import Purust.CodeGen.Array.AutoGpuFloat (tryPlanGpuMapFloat, wrapGpu3TierMapF32, wrapGpu3TierMapF64, wrapGpuResidentMapF32Opt)
import Purust.CodeGen.Array.AutoGpuRecords (tryEmitFlatIntRecMap)
import Purust.CodeGen.Array.FlatRecords (tryEmitFlatRecMapBody)
import Purust.CodeGen.Array.AutoGpuCompact (tryPlanGpuFilter, wrapGpu3TierFilterI32)
import Purust.CodeGen.Array.ExplainRouting (explainFilterSite, explainMapSite)
import Purust.CodeGen.Expr.Update (tryEmitInPlaceSlotUpdate)
import Purust.CodeGen.Ir.Core (bodyTooLargeOrNestedForInt32, enterClosureScope, inferTypeExpr, shadowReuseVars)
import Purust.CodeGen.Ir.Analysis (argLoopContext)

emitArrayBasic :: EmitExprFn -> Map.Map String String -> ValueEnums -> String -> Set.Set String -> ReuseContext -> Maybe LoopContext -> Map.Map String ExprType -> Map.Map String (Array (Tuple String ExprType)) -> Map.Map String ExprType -> Set.Set String -> ExprType -> ArrayIntrinsic -> String
emitArrayBasic emitExpr renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound alive appTy spec =
  let
    tuplePrefix = if currentMod == "Data_Tuple" then "crate::" else "Purs_Data_Tuple::"
    tupleAdt = ADT "Tuple" [ "Data", "Tuple", "Tuple" ] []
    argLoop = argLoopContext mbLoop
    baseCtx = reuseContext { targetArrayPush = Nothing, targetUnboxedRet = Nothing }
    boxTo targetTy curBound expr =
      let raw = emitExpr renames valueEnums currentMod allZeroArity baseCtx argLoop aritiesMap globalClassFields curBound alive false expr
      in boxUnbox renames valueEnums globalClassFields currentMod targetTy (inferTypeExpr currentMod aritiesMap globalClassFields curBound expr) raw
    boxToWithAlive targetTy curBound curAlive expr =
      let raw = emitExpr renames valueEnums currentMod allZeroArity baseCtx argLoop aritiesMap globalClassFields curBound curAlive false expr
      in boxUnbox renames valueEnums globalClassFields currentMod targetTy (inferTypeExpr currentMod aritiesMap globalClassFields curBound expr) raw
    refineArrayElemTy arr elTy0 = case unwrapType elTy0 of
      Any -> case unwrapType (inferTypeExpr currentMod aritiesMap globalClassFields bound arr) of
        Array elemT -> case unwrapType elemT of
          Record (Row _ Nothing) -> elemT
          Int -> Int
          Number -> Number
          _ -> elTy0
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
  in case spec of
    SnocArray { arr, item } ->
      case localVarName arr >>= \nm -> Map.lookup nm reuseContext.snocStrParams, localVarName arr >>= \nm -> Map.lookup nm reuseContext.snocVecParams of
        Just vecVar, _ ->
          case reuseContext.fusedInlineStr of
            Just fis | localVarName arr == Just fis.accParam && localVarName item == Just fis.curParam && reuseContext.targetUnboxedRet == Just UnboxedStrArray ->
              "{ if __fia_cnt < 8 { __fia_ends[__fia_cnt] = __fia_blen as u8; __fia_cnt += 1; __fia_out.finish_inline(__fia_blen as u8, __fia_ends, __fia_cnt as u8); __fia_out } else { break '" <> fis.spillLabel <> "; } }"
            _ ->
              let pushCode = case stripCodegenWrappers item of
                    NeutralExpr (Lit (LitString s)) -> vecVar <> ".push_str_ascii(" <> rustStrLiteral s <> ", " <> rustStrLiteral s <> ".is_ascii());"
                    _ -> case localVarName item of
                      Just nm | Set.member nm reuseContext.borrowedStrVars ->
                        case Map.lookup nm reuseContext.knownAsciiStrVars of
                          Just av -> vecVar <> ".push_str_ascii(" <> nm <> ", " <> av <> ");"
                          Nothing -> vecVar <> ".push_str(" <> nm <> ");"
                      Just nm | Set.member nm reuseContext.stackStrVars ->
                        vecVar <> ".push_str_ascii(" <> nm <> ".as_str(), " <> nm <> ".is_ascii());"
                      _ ->
                        let sCode = boxToWithAlive String bound alive item
                        in "{ let __sv_s: purust_core::PursString = " <> sCode <> "; " <> vecVar <> ".push_str(__sv_s.as_str()); }"
              in if reuseContext.targetUnboxedRet == Just UnboxedStrArray then
                   "{ " <> pushCode <> " " <> vecVar <> " }"
                 else
                   boxUnbox renames valueEnums globalClassFields currentMod appTy Any ("{ " <> pushCode <> " " <> vecVar <> ".into_value() }")
        Nothing, Just vecVar ->
          let itemCode = boxToWithAlive Any bound alive item
          in case reuseContext.inPlaceCompact, localVarName arr of
            Just ip, Just arrNm | arrNm == ip.svParam ->
              boxUnbox renames valueEnums globalClassFields currentMod appTy Any ("{ let __sv_el: crate::UnknownType = " <> itemCode <> "; if " <> ip.writeVar <> " < " <> ip.vecVar <> ".len() { std::mem::forget(std::mem::replace(&mut " <> ip.vecVar <> "[" <> ip.writeVar <> "], __sv_el)); } else { " <> ip.vecVar <> ".push(__sv_el); } " <> ip.writeVar <> " += 1; " <> ip.vecVar <> ".truncate(" <> ip.writeVar <> "); *perceus_ptr::PerceusPtr::get_mut(&mut " <> ip.rcVar <> ").unwrap() = " <> ip.vecVar <> "; purust_core::Value::Array(" <> ip.rcVar <> ") }")
            _, _ ->
              boxUnbox renames valueEnums globalClassFields currentMod appTy Any ("{ let __sv_el: crate::UnknownType = " <> itemCode <> "; " <> vecVar <> ".push(__sv_el); crate::mk_array(" <> vecVar <> ") }")
        Nothing, Nothing ->
          let arrCode = boxToWithAlive Any bound (Set.union alive (freeVariables item)) arr
              itemCode = boxToWithAlive Any bound alive item
          in boxUnbox renames valueEnums globalClassFields currentMod appTy Any ("purust_core::purust_array_snoc(" <> arrCode <> ", " <> itemCode <> ")")
    EnumFromToIntArray lo hi ->
      let loCode = boxToWithAlive Int bound (Set.union alive (freeVariables hi)) lo
          hiCode = boxToWithAlive Int bound alive hi
          code = "{\n    let __e_lo: i64 = " <> loCode <> "; let __e_hi: i64 = " <> hiCode <> ";\n    if let (std::result::Result::Ok(__e_lo32), std::result::Result::Ok(__e_hi32)) = (i32::try_from(__e_lo), i32::try_from(__e_hi)) {\n        if __e_lo32 <= __e_hi32 { crate::mk_int32_array((__e_lo32..=__e_hi32).collect()) } else { crate::mk_int32_array((__e_hi32..=__e_lo32).rev().collect()) }\n    } else if __e_lo <= __e_hi { crate::mk_int_array((__e_lo..=__e_hi).collect()) } else { crate::mk_int_array((__e_hi..=__e_lo).rev().collect()) }\n}"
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
          "if " <> var <> ".array_len() == " <> nExpr <> " { " <> var <> " } else { match purust_core::IntItemsRef::from(&" <> var <> ") { purust_core::IntItemsRef::Ints32(__v) => crate::mk_int32_array(__v[.." <> nExpr <> "].to_vec()), purust_core::IntItemsRef::Ints(__v) => crate::mk_int_array(__v[.." <> nExpr <> "].to_vec()), purust_core::IntItemsRef::Numbers(__v) => crate::mk_number_array(__v[.." <> nExpr <> "].to_vec()), purust_core::IntItemsRef::Float32s(__v) => crate::mk_float32_array(__v[.." <> nExpr <> "].to_vec()), purust_core::IntItemsRef::Boxed(__v) => crate::mk_array(__v[.." <> nExpr <> "].to_vec()), purust_core::IntItemsRef::Native(_) => crate::mk_array(" <> var <> ".array_iter().take(" <> nExpr <> ").collect()) } }"
      in case zipTuplePair of
        Just (Tuple a b) ->
          let aCode = boxToWithAlive Any bound (Set.union alive (freeVariables b)) a
              bCode = boxToWithAlive Any bound alive b
              code = "{\n    let __uz_a = " <> aCode <> "; let __uz_b = " <> bCode <> "; let __uz_n = __uz_a.array_len().min(__uz_b.array_len());\n    std::rc::Rc::new(" <> tuplePrefix <> "Tuple::Tuple(" <> slicePrefix "__uz_a" "__uz_n" <> ", " <> slicePrefix "__uz_b" "__uz_n" <> "))\n}"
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
                lReuse = shadowReuseVars [ p0, p1 ] baseCtx
                boxInLoop targetTy curAlive expr =
                  let raw = emitExpr renames valueEnums currentMod allZeroArity lReuse argLoop aritiesMap globalClassFields lBound curAlive false expr
                      actual = inferTypeExpr currentMod aritiesMap globalClassFields lBound expr
                  in boxUnbox renames valueEnums globalClassFields currentMod targetTy actual raw
                e1Code = boxInLoop (if e1IsInt then Int else Any) (Set.union lAlive (freeVariables e2)) e1
                e2Code = boxInLoop (if e2IsInt then Int else Any) lAlive e2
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
                  lReuse = shadowReuseVars [ p0 ] baseCtx
                  boxInLoop targetTy curAlive expr =
                    let raw = emitExpr renames valueEnums currentMod allZeroArity lReuse argLoop aritiesMap globalClassFields lBound curAlive false expr
                        actual = inferTypeExpr currentMod aritiesMap globalClassFields lBound expr
                    in boxUnbox renames valueEnums globalClassFields currentMod targetTy actual raw
                  e1Code = boxInLoop (if e1IsInt then Int else Any) (Set.union lAlive (freeVariables e2)) e1
                  e2Code = boxInLoop (if e2IsInt then Int else Any) lAlive e2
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
              elTy0 = fromMaybe Any (Array.index argTys (if withIndex then 1 else 0))
              elTy = if unwrapType elTy0 /= Any then elTy0 else case unwrapType (inferTypeExpr currentMod aritiesMap globalClassFields bound arr) of
                Array elemT -> case unwrapType elemT of
                  Record (Row _ Nothing) -> elemT
                  ADT _ _ _ -> elemT
                  u | u == Int || u == Number -> u
                  _ -> elTy0
                _ -> elTy0
              b0 = if withIndex && idxParam /= "_" then Map.insert idxParam Int bound else bound
              loopBound = if elParam /= "_" then Map.insert elParam elTy b0 else b0
              outerFree = Set.delete elParam (Set.delete idxParam (freeVariables body))
              loopAlive = Set.delete elParam (Set.delete idxParam (Set.union alive outerFree))
              arrCode = boxToWithAlive Any bound (Set.union alive outerFree) arr
              outBodyTy = unwrapType (inferTypeExpr currentMod aritiesMap globalClassFields loopBound body)
              outIsInt = isNothing reuseContext.targetArrayPush && outBodyTy == Int
              outIsNum = isNothing reuseContext.targetArrayPush && outBodyTy == Number
              outIsF32 = isNothing reuseContext.targetArrayPush && isFloat32Type outBodyTy
              outElemTy = case reuseContext.targetArrayPush of
                Just (YieldStr _) -> String
                _ -> if outIsInt then Int else if outIsNum then Number else if outIsF32 then float32ExprType else Any
              outDecl = if outIsInt then "std::vec::Vec<i32>" else if outIsNum then "std::vec::Vec<f64>" else if outIsF32 then "std::vec::Vec<f32>" else "std::vec::Vec<crate::UnknownType>"
              outWrap = if outIsInt then "crate::mk_int32_array(__map_out)" else if outIsNum then "crate::mk_number_array(__map_out)" else if outIsF32 then "crate::mk_float32_array(__map_out)" else "crate::mk_array(__map_out)"
              bodyReuse = shadowReuseVars (if withIndex then [ elParam, idxParam ] else [ elParam ]) baseCtx
              bodyRaw = emitExpr renames valueEnums currentMod allZeroArity bodyReuse argLoop aritiesMap globalClassFields loopBound loopAlive false body
              bodyCode = boxUnbox renames valueEnums globalClassFields currentMod outElemTy (inferTypeExpr currentMod aritiesMap globalClassFields loopBound body) bodyRaw
              outElemPush = if outIsInt then "(" <> bodyCode <> ") as i32" else bodyCode
              emitMapEmitStmt = case reuseContext.targetArrayPush of
                Just (PushVec pv) -> pv <> ".push(" <> outElemPush <> ");"
                Just (PushFlatRec pv _) -> pv <> ".push(" <> outElemPush <> ");"
                Just (PushFlatRecStack _ _ _ _) -> ""
                Just (YieldStr cb) -> cb <> "(0u64, (" <> bodyCode <> ").as_str());"
                Nothing -> "__map_out.push(" <> outElemPush <> ");"
              bindIdx = if withIndex && idxParam /= "_" then "            let mut " <> idxParam <> ": i64 = __map_i as i64;\n" else ""
              bindElInt = if elParam /= "_" then if unwrapType elTy == Int then "            let mut " <> elParam <> ": i64 = __map_el;\n" else "            let mut " <> elParam <> " = " <> boxUnbox renames valueEnums globalClassFields currentMod elTy Any "crate::mk_int(__map_el)" <> ";\n" else ""
              bindElNum = if elParam /= "_" then if unwrapType elTy == Number then "            let mut " <> elParam <> ": f64 = __map_el;\n" else "            let mut " <> elParam <> " = " <> boxUnbox renames valueEnums globalClassFields currentMod elTy Any "crate::mk_number(__map_el)" <> ";\n" else ""
              bindElF32 = if elParam /= "_" then if isFloat32Type elTy then "            let mut " <> elParam <> ": f32 = __map_el;\n" else "            let mut " <> elParam <> " = " <> boxUnbox renames valueEnums globalClassFields currentMod elTy Any "crate::mk_float32(__map_el)" <> ";\n" else ""
              bindElBoxed = if elParam /= "_" then "            let mut " <> elParam <> " = " <> boxUnbox renames valueEnums globalClassFields currentMod elTy Any "__map_el" <> ";\n" else ""
              useCollectInt = isNothing reuseContext.targetArrayPush && outIsInt && (unwrapType elTy == Int || unwrapType elTy == Any) && not (bodyTooLargeOrNestedForInt32 body)
              parCapMb = if isJust reuseContext.targetArrayPush then Nothing else analyzeParBodyWithCaps valueEnums currentMod baseCtx bound (if withIndex then [ elParam, idxParam ] else [ elParam ]) ParMap body
              parPlanMb = map _.plan parCapMb
              parOutMb = parCapMb >>= \capPlan -> map (\out -> { capPlan, plan: capPlan.plan, out }) (parOutKind baseCtx.threadedMode valueEnums currentMod outBodyTy)
              parEmitExpr capPlan out =
                let parReuse = applyParSliceCaps capPlan.sliceCaps (enterClosureScope (if withIndex then [ elParam, idxParam ] else [ elParam ]) baseCtx)
                    parRaw = emitExpr renames valueEnums currentMod allZeroArity parReuse Nothing aritiesMap globalClassFields loopBound (Set.union loopAlive outerFree) false body
                    parBoxed = boxUnbox renames valueEnums globalClassFields currentMod out.elemTy (inferTypeExpr currentMod aritiesMap globalClassFields loopBound body) parRaw
                in out.elemWrap (if out.isInt32 then "(" <> parBoxed <> ") as i32" else parBoxed)
              rcSendElemKind = case unwrapType elTy of
                Array inner -> case unwrapType inner of
                  Int -> Just { extract: "__v.int32_array_slice_now().or_else(|| if __v.array_len() == 0 { std::option::Option::Some(&[][..]) } else { std::option::Option::None }).map(|__sl| purust_core::purust_par::RoSendPtr(__sl as *const [i32]))", rebuild: "crate::mk_int32_array(unsafe { __map_ptr.as_ref() }.to_vec())" }
                  Number -> Just { extract: "__v.number_array_slice_now().or_else(|| if __v.array_len() == 0 { std::option::Option::Some(&[][..]) } else { std::option::Option::None }).map(|__sl| purust_core::purust_par::RoSendPtr(__sl as *const [f64]))", rebuild: "crate::mk_number_array(unsafe { __map_ptr.as_ref() }.to_vec())" }
                  _ | isFloat32Type inner -> Just { extract: "__v.float32_array_slice_now().or_else(|| if __v.array_len() == 0 { std::option::Option::Some(&[][..]) } else { std::option::Option::None }).map(|__sl| purust_core::purust_par::RoSendPtr(__sl as *const [f32]))", rebuild: "crate::mk_float32_array(unsafe { __map_ptr.as_ref() }.to_vec())" }
                  _ -> Nothing
                String -> Just { extract: "__v.as_str().map(|__sl| purust_core::purust_par::RoSendPtr(__sl as *const str))", rebuild: "purust_core::PursString::from_str_slice(unsafe { __map_ptr.as_ref() })" }
                _ -> Nothing
              wrapParMapGeneral arrInitSeq seqBodyRaw =
                let seqBody = fromMaybe seqBodyRaw (tryEmitFlatRecMapBody flatRecMapInput seqBodyRaw)
                    arrInit = fromMaybe arrInitSeq (map (\fb -> "{\n    let mut __map_arr = " <> arrCode <> ";\n" <> fb <> "\n}") (tryEmitFlatRecMapBody flatRecMapInput seqBodyRaw))
                in fromMaybe (case parOutMb of
                Just { capPlan, plan, out }
                  | unwrapType elTy == Int || unwrapType elTy == Number || isFloat32Type elTy || unwrapType elTy == Any || baseCtx.threadedMode || (unwrapType elTy == Boolean && plan.estimatedOps >= 16) || (isJust rcSendElemKind && plan.estimatedOps >= 32) ->
                      let pExpr = parEmitExpr capPlan out
                          parFn = if withIndex then "par_map_indexed_slice" else "par_map_slice"
                          mkCall sl pat b = out.wrap ("purust_core::purust_par::" <> parFn <> "(" <> sl <> ", " <> show plan.minChunk <> "usize, " <> (if withIndex then "|__map_i, " <> pat <> "|" else "|" <> pat <> "|") <> " {\n" <> b <> "\n                })")
                          mkLenOpt sl call = "if " <> sl <> ".len() >= " <> show plan.minLen <> "usize { " <> wrapParSliceOpt capPlan.sliceCaps call <> " } else { std::option::Option::None }"
                          i32CpuOpt = mkLenOpt "__map_ints" (mkCall "__map_ints" "&__map_el32" ("                    let __map_el: i64 = __map_el32 as i64;\n" <> bindIdx <> bindElInt <> "                    " <> pExpr))
                          gpuI32Mb = if unwrapType elTy == Int || unwrapType elTy == Any then tryPlanGpuMapWithCaps currentMod aritiesMap baseCtx bound plan withIndex idxParam elParam Int outBodyTy body else Nothing
                          gpuF32Mb = if isFloat32Type elTy then tryPlanGpuMapFloat currentMod aritiesMap baseCtx bound plan withIndex idxParam elParam float32ExprType outBodyTy body else Nothing
                          gpuF64Mb = if unwrapType elTy == Number && unwrapType outBodyTy == Number then tryPlanGpuMapFloat currentMod aritiesMap baseCtx bound plan withIndex idxParam elParam Number Number body else Nothing
                          i32ArmExpr = case gpuI32Mb of
                            Just g | unwrapType outBodyTy == Int -> "std::option::Option::Some(" <> wrapGpu3TierMapI32WithCaps g "__map_ints" ("if let std::option::Option::Some(__pv) = " <> i32CpuOpt <> " { __pv } else { return std::option::Option::None; }") <> ")"
                            Just g | unwrapType outBodyTy == Boolean -> "std::option::Option::Some(" <> wrapGpu3TierMapI32ToBoolWithCaps g "__map_ints" ("if let std::option::Option::Some(__pv) = " <> i32CpuOpt <> " { __pv } else { return std::option::Option::None; }") <> ")"
                            _ -> i32CpuOpt
                          nativeGpuArm = case gpuI32Mb of
                            Just g | unwrapType outBodyTy == Int -> "                purust_core::IntItemsRef::Native(__map_na) => " <> wrapGpuResidentMapI32OptWithCaps g "__map_na" <> ",\n"
                            _ -> case gpuF32Mb of
                              Just gf | gf.outIsF32 -> "                purust_core::IntItemsRef::Native(__map_na) => " <> wrapGpuResidentMapF32Opt gf "__map_na" <> ",\n"
                              _ -> ""
                          intArms = if unwrapType elTy == Int || unwrapType elTy == Any then
                            "                purust_core::IntItemsRef::Ints32(__map_ints) => (|| -> std::option::Option<crate::UnknownType> { " <> i32ArmExpr <> " })(),\n"
                            <> "                purust_core::IntItemsRef::Ints(__map_ints) => " <> mkLenOpt "__map_ints" (mkCall "__map_ints" "&__map_el" (bindIdx <> bindElInt <> "                    " <> pExpr)) <> ",\n"
                            else ""
                          numCpuOpt = mkLenOpt "__map_nums" (mkCall "__map_nums" "&__map_el" (bindIdx <> bindElNum <> "                    " <> pExpr))
                          numArm = if unwrapType elTy == Number || unwrapType elTy == Any then
                            case gpuF64Mb of
                              Just gf -> "                purust_core::IntItemsRef::Numbers(__map_nums) => (|| -> std::option::Option<crate::UnknownType> { std::option::Option::Some(" <> wrapGpu3TierMapF64 gf "__map_nums" ("if let std::option::Option::Some(__pv) = " <> numCpuOpt <> " { __pv } else { return std::option::Option::None; }") <> ") })(),\n"
                              Nothing -> "                purust_core::IntItemsRef::Numbers(__map_nums) => " <> numCpuOpt <> ",\n"
                            else ""
                          f32CpuOpt = mkLenOpt "__map_f32s" (mkCall "__map_f32s" "&__map_el" (bindIdx <> bindElF32 <> "                    " <> pExpr))
                          f32Arm = if isFloat32Type elTy || unwrapType elTy == Any then
                            case gpuF32Mb of
                              Just gf -> "                purust_core::IntItemsRef::Float32s(__map_f32s) => (|| -> std::option::Option<crate::UnknownType> { std::option::Option::Some(" <> wrapGpu3TierMapF32 gf "__map_f32s" ("if let std::option::Option::Some(__pv) = " <> f32CpuOpt <> " { __pv } else { return std::option::Option::None; }") <> ") })(),\n"
                              Nothing -> "                purust_core::IntItemsRef::Float32s(__map_f32s) => " <> f32CpuOpt <> ",\n"
                            else ""
                          boxBind = if elParam == "_" then "" else "                    let mut " <> elParam <> " = " <> boxUnbox renames valueEnums globalClassFields currentMod elTy Any "__map_ref.clone()" <> ";\n"
                          boolBind = if elParam == "_" then "" else "                    let mut " <> elParam <> ": bool = __map_b;\n"
                          boxArm =
                            if baseCtx.threadedMode then
                              "                purust_core::IntItemsRef::Boxed(__map_vals) => " <> mkLenOpt "__map_vals" (mkCall "__map_vals" "__map_ref" (bindIdx <> boxBind <> "                    " <> pExpr)) <> ",\n"
                            else if unwrapType elTy == Boolean && plan.estimatedOps >= 16 then
                              let bCpu = mkCall "&__par_bools" "&__map_b" (bindIdx <> boolBind <> "                    " <> pExpr)
                                  bRes = maybe bCpu (\g -> if unwrapType outBodyTy == Int then wrapGpu3TierMapBoolToI32 g "&__par_bools" bCpu else bCpu) (tryPlanGpuMap currentMod aritiesMap baseCtx bound plan withIndex idxParam elParam Boolean outBodyTy body)
                              in "                purust_core::IntItemsRef::Boxed(__map_vals) => if __map_vals.len() >= " <> show plan.minLen <> "usize {\n                    let __par_bools: std::vec::Vec<bool> = __map_vals.iter().map(|__v| __v.unwrap_bool()).collect();\n                    " <> wrapParSliceOpt capPlan.sliceCaps bRes <> "\n                } else { std::option::Option::None },\n"
                            else case rcSendElemKind of
                              Just sk | plan.estimatedOps >= 32 ->
                                let elBind = if elParam == "_" then "" else "                    let mut " <> elParam <> " = " <> sk.rebuild <> ";\n"
                                    sCpu = mkCall "&__par_ptrs" "__map_ptr" (bindIdx <> elBind <> "                    " <> pExpr)
                                in "                purust_core::IntItemsRef::Boxed(__map_vals) => if __map_vals.len() >= " <> show plan.minLen <> "usize {\n                    if let std::option::Option::Some(__par_ptrs) = __map_vals.iter().map(|__v| " <> sk.extract <> ").collect::<std::option::Option<std::vec::Vec<_>>>() {\n                        " <> wrapParSliceOpt capPlan.sliceCaps sCpu <> "\n                    } else { std::option::Option::None }\n                } else { std::option::Option::None },\n"
                              _ -> ""
                      in "{\n    let mut __map_arr = " <> arrCode <> ";\n    let __par_res: std::option::Option<crate::UnknownType> = match purust_core::IntItemsRef::from(&__map_arr) {\n" <> intArms <> numArm <> f32Arm <> nativeGpuArm <> boxArm <> "        _ => std::option::Option::None,\n    };\n    if let std::option::Option::Some(__par_v) = __par_res { __par_v } else {\n" <> seqBody <> "\n    }\n}"
                _ -> arrInit) (tryEmitFlatIntRecMap { emitExpr, renames, valueEnums, currentMod, allZeroArity, baseCtx, aritiesMap, globalClassFields, bound, loopBound, loopAlive, outerFree, parPlanMb, withIndex, idxParam, elParam, elTy, outBodyTy, body, arrCode, bindIdx, bindElInt, bindElNum, seqBody })
              int32CollectExpr = if withIndex then "__map_ints.iter().enumerate().map(|(__map_i, &__map_el32)| { let __map_el: i64 = __map_el32 as i64;\n" <> bindIdx <> bindElInt <> " " <> outElemPush <> " }).collect()" else "__map_ints.iter().map(|&__map_el32| { let __map_el: i64 = __map_el32 as i64;\n" <> bindElInt <> " " <> outElemPush <> " }).collect()"
              intCollectExpr = if withIndex then "__map_ints.iter().enumerate().map(|(__map_i, &__map_el)| {\n" <> bindIdx <> bindElInt <> " " <> outElemPush <> " }).collect()" else "__map_ints.iter().map(|&__map_el| {\n" <> bindElInt <> " " <> outElemPush <> " }).collect()"
              int32Loop = if withIndex then "        for (__map_i, &__map_el32) in __map_ints.iter().enumerate() { let __map_el: i64 = __map_el32 as i64;\n" <> bindIdx <> bindElInt <> "            " <> emitMapEmitStmt <> "\n        }" else "        for &__map_el32 in __map_ints.iter() { let __map_el: i64 = __map_el32 as i64;\n" <> bindElInt <> "            " <> emitMapEmitStmt <> "\n        }"
              intLoop = if withIndex then "        for (__map_i, &__map_el) in __map_ints.iter().enumerate() {\n" <> bindIdx <> bindElInt <> "            " <> emitMapEmitStmt <> "\n        }" else "        for &__map_el in __map_ints.iter() {\n" <> bindElInt <> "            " <> emitMapEmitStmt <> "\n        }"
              numLoop = if withIndex then "        for (__map_i, &__map_el) in __map_nums.iter().enumerate() {\n" <> bindIdx <> bindElNum <> "            " <> emitMapEmitStmt <> "\n        }" else "        for &__map_el in __map_nums.iter() {\n" <> bindElNum <> "            " <> emitMapEmitStmt <> "\n        }"
              f32Loop = if withIndex then "        for (__map_i, &__map_el) in __map_f32s.iter().enumerate() {\n" <> bindIdx <> bindElF32 <> "            " <> emitMapEmitStmt <> "\n        }" else "        for &__map_el in __map_f32s.iter() {\n" <> bindElF32 <> "            " <> emitMapEmitStmt <> "\n        }"
              boxedLoop = if withIndex then "        for (__map_i, __map_el) in __map_arr.array_iter().enumerate() {\n" <> bindIdx <> bindElBoxed <> "            " <> emitMapEmitStmt <> "\n        }" else "        for __map_el in __map_arr.array_iter() {\n" <> bindElBoxed <> "            " <> emitMapEmitStmt <> "\n        }"
              useClosedFn = String.length bodyCode > 240
              closedCode =
                let
                  elIsInt = unwrapType elTy == Int
                  elIsNum = unwrapType elTy == Number
                  elIsF32 = isFloat32Type elTy
                  borrowClosedRecEl = not elIsInt && not elIsNum && not elIsF32 && elParam /= "_" && codegenExprTypeWithValueEnums valueEnums currentMod false elTy == "crate::UnknownType" && onlyRecordPropUse elParam body
                  closedReuse = if borrowClosedRecEl then bodyReuse { borrowedRefValVars = Set.insert elParam bodyReuse.borrowedRefValVars } else bodyReuse
                  closedOutPush =
                    if borrowClosedRecEl then
                      let cRaw = emitExpr renames valueEnums currentMod allZeroArity closedReuse argLoop aritiesMap globalClassFields loopBound loopAlive false body
                          cCode = boxUnbox renames valueEnums globalClassFields currentMod outElemTy (inferTypeExpr currentMod aritiesMap globalClassFields loopBound body) cRaw
                      in if outIsInt then "(" <> cCode <> ") as i32" else cCode
                    else outElemPush
                  argTyStr = if elIsInt then "i64" else if elIsNum then "f64" else if elIsF32 then "f32" else if borrowClosedRecEl then "&crate::UnknownType" else "crate::UnknownType"
                  retTyStr = case reuseContext.targetArrayPush of
                    Just (YieldStr _) -> "purust_core::PursString"
                    _ -> if outIsInt then "i32" else if outIsNum then "f64" else if outIsF32 then "f32" else "crate::UnknownType"
                  fnParams = if withIndex then "__map_i: usize, __map_arg: " <> argTyStr else "__map_arg: " <> argTyStr
                  fnBindIdx = if withIndex && idxParam /= "_" then "        let mut " <> idxParam <> ": i64 = __map_i as i64;\n" else ""
                  fnBindEl =
                    if elParam == "_" then ""
                    else if elIsInt then "        let mut " <> elParam <> ": i64 = __map_arg;\n"
                    else if elIsNum then "        let mut " <> elParam <> ": f64 = __map_arg;\n"
                    else if elIsF32 then "        let mut " <> elParam <> ": f32 = __map_arg;\n"
                    else if borrowClosedRecEl then "        let " <> elParam <> " = __map_arg;\n"
                    else "        let mut " <> elParam <> " = " <> boxUnbox renames valueEnums globalClassFields currentMod elTy Any "__map_arg" <> ";\n"
                  fnDef = "    let mut __map_fn = |" <> fnParams <> "| -> " <> retTyStr <> " {\n" <> fnBindIdx <> fnBindEl <> "        " <> closedOutPush <> "\n    };\n"
                  callFn arg = if withIndex then "__map_fn(__map_i, " <> arg <> ")" else "__map_fn(" <> arg <> ")"
                  emitCall arg = case reuseContext.targetArrayPush of
                    Just (PushVec pv) -> pv <> ".push(" <> callFn arg <> ");"
                    Just (PushFlatRec pv _) -> pv <> ".push(" <> callFn arg <> ");"
                    Just (PushFlatRecStack _ _ _ _) -> ""
                    Just (YieldStr cb) -> cb <> "(0u64, (" <> callFn arg <> ").as_str());"
                    Nothing -> "__map_out.push(" <> callFn arg <> ");"
                  boxedArg = if elIsInt then "__map_el.into_int()" else if elIsNum then "__map_el.into_number()" else if elIsF32 then "__map_el.into_float32()" else if borrowClosedRecEl then "&__map_el" else "__map_el"
                  iterBoxed =
                    if withIndex then "    for (__map_i, __map_el) in __map_arr.array_iter().enumerate() { " <> emitCall boxedArg <> " }\n"
                    else "    for __map_el in __map_arr.array_iter() { " <> emitCall boxedArg <> " }\n"
                  iterScalarOrBoxed =
                    if elIsInt then
                      "    match purust_core::IntItemsRef::from(&__map_arr) {\n"
                        <> "        purust_core::IntItemsRef::Ints32(__s) => { for " <> (if withIndex then "(__map_i, &__x)" else "&__x") <> " in __s.iter()" <> (if withIndex then ".enumerate()" else "") <> " { " <> emitCall "__x as i64" <> " } }\n"
                        <> "        purust_core::IntItemsRef::Ints(__s) => { for " <> (if withIndex then "(__map_i, &__x)" else "&__x") <> " in __s.iter()" <> (if withIndex then ".enumerate()" else "") <> " { " <> emitCall "__x" <> " } }\n"
                        <> "        _ => {\n" <> iterBoxed <> "        }\n    }\n"
                    else if elIsNum then
                      "    match purust_core::IntItemsRef::from(&__map_arr) {\n"
                        <> "        purust_core::IntItemsRef::Numbers(__s) => { for " <> (if withIndex then "(__map_i, &__x)" else "&__x") <> " in __s.iter()" <> (if withIndex then ".enumerate()" else "") <> " { " <> emitCall "__x" <> " } }\n"
                        <> "        _ => {\n" <> iterBoxed <> "        }\n    }\n"
                    else if elIsF32 then
                      "    match purust_core::IntItemsRef::from(&__map_arr) {\n"
                        <> "        purust_core::IntItemsRef::Float32s(__s) => { for " <> (if withIndex then "(__map_i, &__x)" else "&__x") <> " in __s.iter()" <> (if withIndex then ".enumerate()" else "") <> " { " <> emitCall "__x" <> " } }\n"
                        <> "        _ => {\n" <> iterBoxed <> "        }\n    }\n"
                    else iterBoxed
                in case reuseContext.targetArrayPush of
                  Just _ ->
                    "{\n    let __map_arr = " <> arrCode <> ";\n" <> fnDef <> iterScalarOrBoxed <> "}"
                  Nothing ->
                    if not outIsInt && not outIsNum && not outIsF32 && not elIsInt && not elIsNum && not elIsF32 && elParam /= "_" then
                      let
                        slotReuse = shadowReuseVars (if withIndex then [ elParam, idxParam ] else [ elParam ]) baseCtx
                        slotCtx = { emitExpr, renames, valueEnums, currentMod, allZeroArity, reuseContext: slotReuse, boxCtx: slotReuse, mbLoop: argLoop, aritiesMap, globalClassFields, bound: loopBound, alive: loopAlive, inEffectBlock: false, expr: body }
                        mbSlotCode = tryEmitInPlaceSlotUpdate slotCtx "__map_slot" elParam body outElemPush
                        cowBody = case mbSlotCode of
                          Just slotCode -> "            " <> slotCode <> "\n"
                          Nothing ->
                            if borrowClosedRecEl then
                              "            let __map_old = std::mem::replace(__map_slot, purust_core::Value::Unit);\n"
                                <> "            let __map_res = " <> callFn "&__map_old" <> ";\n"
                                <> "            std::mem::forget(std::mem::replace(__map_slot, __map_res));\n"
                            else
                              "            let __map_old = std::mem::replace(__map_slot, purust_core::Value::Unit);\n"
                                <> "            std::mem::forget(std::mem::replace(__map_slot, " <> callFn "__map_old" <> "));\n"
                        cowL =
                          if withIndex then "            for (__map_i, __map_slot) in __map_vec.iter_mut().enumerate() {\n" <> fnBindIdx <> cowBody <> "            }\n"
                          else "            for __map_slot in __map_vec.iter_mut() {\n" <> cowBody <> "            }\n"
                        sharedArg = if borrowClosedRecEl then "__map_ref" else "__map_ref.clone()"
                        sharedL =
                          if withIndex then "            for (__map_i, __map_ref) in __map_rc.iter().enumerate() { __map_out.push(__map_fn(__map_i, " <> sharedArg <> ")); }\n"
                          else "            for __map_ref in __map_rc.iter() { __map_out.push(__map_fn(" <> sharedArg <> ")); }\n"
                        seqMatch = case mbSlotCode of
                          Nothing ->
                            fnDef
                              <> "    match &mut __map_arr {\n        purust_core::Value::EmptyArray => purust_core::Value::EmptyArray,\n        purust_core::Value::Array(__map_rc) => if let std::option::Option::Some(__map_vec) = perceus_ptr::PerceusPtr::get_mut(__map_rc) {\n"
                              <> cowL <> "            __map_arr\n"
                              <> "        } else {\n"
                              <> "            {\n"
                              <> "                let mut __map_out: " <> outDecl <> " = std::vec::Vec::with_capacity(__map_rc.len());\n"
                              <> sharedL <> "                " <> outWrap <> "\n            }\n        },\n"
                              <> "        _ => {\n"
                              <> "            purust_core::cold_call(|| {\n"
                              <> "                let mut __map_out: " <> outDecl <> " = std::vec::Vec::with_capacity(__map_arr.array_len());\n"
                              <> iterBoxed <> "                " <> outWrap <> "\n            })\n        }\n    }"
                          Just _ ->
                            "    match &mut __map_arr {\n        purust_core::Value::EmptyArray => purust_core::Value::EmptyArray,\n        purust_core::Value::Array(__map_rc) => if let std::option::Option::Some(__map_vec) = perceus_ptr::PerceusPtr::get_mut(__map_rc) {\n"
                              <> cowL <> "            __map_arr\n"
                              <> "        } else {\n"
                              <> "            {\n" <> fnDef
                              <> "                let mut __map_out: " <> outDecl <> " = std::vec::Vec::with_capacity(__map_rc.len());\n"
                              <> sharedL <> "                " <> outWrap <> "\n            }\n        },\n"
                              <> "        _ => {\n"
                              <> "            purust_core::cold_call(|| {\n" <> fnDef
                              <> "                let mut __map_out: " <> outDecl <> " = std::vec::Vec::with_capacity(__map_arr.array_len());\n"
                              <> iterBoxed <> "                " <> outWrap <> "\n            })\n        }\n    }"
                      in wrapParMapGeneral ("{\n    let mut __map_arr = " <> arrCode <> ";\n" <> seqMatch <> "\n}") seqMatch
                    else
                      let seqBody = fnDef <> "    let mut __map_out: " <> outDecl <> " = std::vec::Vec::with_capacity(__map_arr.array_len());\n" <> iterScalarOrBoxed <> "    " <> outWrap
                      in wrapParMapGeneral ("{\n    let __map_arr = " <> arrCode <> ";\n" <> seqBody <> "\n}") seqBody
              flatRecMapInput = { emitExpr, renames, valueEnums, currentMod, allZeroArity, baseCtx, argLoop, aritiesMap, globalClassFields, bound, loopBound, alive, loopAlive, outerFree, withIndex, idxParam, elParam, elTy, outBodyTy, body, arr, arrCode, boxToWithAlive }
              rangeMapMb = if isJust reuseContext.targetArrayPush then Nothing else tryEmitMapRange { emitExpr, renames, valueEnums, currentMod, allZeroArity, baseCtx, argLoop, aritiesMap, globalClassFields, bound, loopBound, alive, loopAlive, outerFree, withIndex, idxParam, elParam, elTy, outBodyTy, body, arr, bindIdx, bindElInt, boxToWithAlive }
              code = fromMaybe (if useClosedFn then closedCode else case reuseContext.targetArrayPush of
                Just _ ->
                  "{\n    let __map_arr = " <> arrCode <> ";\n" <>
                  (if unwrapType elTy == Int || unwrapType elTy == Number || isFloat32Type elTy || unwrapType elTy == Any then
                    "    match purust_core::IntItemsRef::from(&__map_arr) {\n" <>
                    (if unwrapType elTy == Int || unwrapType elTy == Any then "        purust_core::IntItemsRef::Ints32(__map_ints) => {\n" <> int32Loop <> "\n        }\n        purust_core::IntItemsRef::Ints(__map_ints) => {\n" <> intLoop <> "\n        }\n" else "") <>
                    (if unwrapType elTy == Number || unwrapType elTy == Any then "        purust_core::IntItemsRef::Numbers(__map_nums) => {\n" <> numLoop <> "\n        }\n" else "") <>
                    (if isFloat32Type elTy || unwrapType elTy == Any then "        purust_core::IntItemsRef::Float32s(__map_f32s) => {\n" <> f32Loop <> "\n        }\n" else "") <>
                    "        _ => {\n" <> boxedLoop <> "\n        }\n    }\n"
                  else boxedLoop <> "\n") <>
                  "}"
                Nothing ->
                  if useCollectInt then
                    let seqI32 = "            let __map_out: " <> outDecl <> " = " <> int32CollectExpr <> ";\n            " <> outWrap
                        seqI64 = "            let __map_out: " <> outDecl <> " = " <> intCollectExpr <> ";\n            " <> outWrap
                        boxArm = "            let mut __map_out: " <> outDecl <> " = std::vec::Vec::with_capacity(__map_arr.array_len());\n" <> boxedLoop <> "\n            " <> outWrap
                        { armI32, armI64, armNa } = case parOutMb of
                          Just { capPlan, plan, out } ->
                            let pExpr = parEmitExpr capPlan out
                                cpuI32 = wrapParSliceCaptures capPlan.sliceCaps (wrapParMapSlice plan withIndex "__map_ints" "&__map_el32" ("                let __map_el: i64 = __map_el32 as i64;\n" <> bindIdx <> bindElInt <> "                " <> pExpr) out.wrap seqI32) seqI32
                                gpuMb = tryPlanGpuMapWithCaps currentMod aritiesMap baseCtx bound plan withIndex idxParam elParam Int Int body
                            in { armI32: maybe cpuI32 (\g -> wrapGpu3TierMapI32WithCaps g "__map_ints" cpuI32) gpuMb, armI64: wrapParSliceCaptures capPlan.sliceCaps (wrapParMapSlice plan withIndex "__map_ints" "&__map_el" (bindIdx <> bindElInt <> "                " <> pExpr) out.wrap seqI64) seqI64, armNa: maybe "" (\g -> "        purust_core::IntItemsRef::Native(__map_na) => {\n" <> wrapGpuResidentMapI32NativeWithCaps g "__map_na" boxArm <> "\n        }\n") gpuMb }
                          Nothing -> { armI32: seqI32, armI64: seqI64, armNa: "" }
                    in "{\n    let __map_arr = " <> arrCode <> ";\n    match purust_core::IntItemsRef::from(&__map_arr) {\n" <>
                       "        purust_core::IntItemsRef::Ints32(__map_ints) => {\n" <> armI32 <> "\n        }\n        purust_core::IntItemsRef::Ints(__map_ints) => {\n" <> armI64 <> "\n        }\n" <> armNa <>
                       "        _ => {\n" <> boxArm <> "\n        }\n    }\n}"
                  else if not outIsInt && not outIsNum && not outIsF32 && unwrapType elTy /= Int && unwrapType elTy /= Number && not (isFloat32Type elTy) && elParam /= "_" then
                    let slotReuse = shadowReuseVars (if withIndex then [ elParam, idxParam ] else [ elParam ]) baseCtx
                        slotCtx = { emitExpr, renames, valueEnums, currentMod, allZeroArity, reuseContext: slotReuse, boxCtx: slotReuse, mbLoop: argLoop, aritiesMap, globalClassFields, bound: loopBound, alive: loopAlive, inEffectBlock: false, expr: body }
                        cowBindEl = "                let mut " <> elParam <> " = " <> boxUnbox renames valueEnums globalClassFields currentMod elTy Any "std::mem::replace(__map_slot, purust_core::Value::Unit)" <> ";\n"
                        cowBody = case tryEmitInPlaceSlotUpdate slotCtx "__map_slot" elParam body outElemPush of
                          Just slotCode -> "                " <> slotCode <> "\n"
                          Nothing -> cowBindEl <> "                std::mem::forget(std::mem::replace(__map_slot, " <> outElemPush <> "));\n"
                        mapElRepr = codegenExprTypeWithValueEnums valueEnums currentMod false elTy
                        borrowSharedRecEl = mapElRepr == "crate::UnknownType" && onlyRecordPropUse elParam body
                        sharedReuse = if borrowSharedRecEl then bodyReuse { borrowedRefValVars = Set.insert elParam bodyReuse.borrowedRefValVars } else bodyReuse
                        sharedOutPush =
                          if borrowSharedRecEl then
                            let sRaw = emitExpr renames valueEnums currentMod allZeroArity sharedReuse argLoop aritiesMap globalClassFields loopBound loopAlive false body
                                sCode = boxUnbox renames valueEnums globalClassFields currentMod outElemTy (inferTypeExpr currentMod aritiesMap globalClassFields loopBound body) sRaw
                            in if outIsInt then "(" <> sCode <> ") as i32" else sCode
                          else outElemPush
                        sharedBindEl =
                          if borrowSharedRecEl then "                let " <> elParam <> " = __map_ref;\n"
                          else "                let mut " <> elParam <> " = " <> boxUnbox renames valueEnums globalClassFields currentMod elTy Any "__map_ref.clone()" <> ";\n"
                        cowLoop =
                          if withIndex then
                            "            for (__map_i, __map_slot) in __map_vec.iter_mut().enumerate() {\n" <> bindIdx <> cowBody <> "            }\n"
                          else
                            "            for __map_slot in __map_vec.iter_mut() {\n" <> cowBody <> "            }\n"
                        sharedLoop =
                          if withIndex then
                            "            for (__map_i, __map_ref) in __map_rc.iter().enumerate() {\n" <> bindIdx <> sharedBindEl <> "                __map_out.push(" <> sharedOutPush <> ");\n            }\n"
                          else
                            "            for __map_ref in __map_rc.iter() {\n" <> sharedBindEl <> "                __map_out.push(" <> sharedOutPush <> ");\n            }\n"
                        cowSeqMatch =
                          "    match &mut __map_arr {\n        purust_core::Value::EmptyArray => purust_core::Value::EmptyArray,\n        purust_core::Value::Array(__map_rc) => if let std::option::Option::Some(__map_vec) = perceus_ptr::PerceusPtr::get_mut(__map_rc) {\n" <> cowLoop <> "            __map_arr\n        } else {\n            {\n                let mut __map_out: " <> outDecl <> " = std::vec::Vec::with_capacity(__map_rc.len());\n" <> sharedLoop <> "                " <> outWrap <> "\n            }\n        },\n        _ => {\n            purust_core::cold_call(|| {\n                let mut __map_out: " <> outDecl <> " = std::vec::Vec::with_capacity(__map_arr.array_len());\n" <>
                            (if unwrapType elTy == Any then
                              "            match purust_core::IntItemsRef::from(&__map_arr) {\n" <>
                              "                purust_core::IntItemsRef::Ints32(__map_ints) => {\n" <> int32Loop <> "\n                }\n" <>
                              "                purust_core::IntItemsRef::Ints(__map_ints) => {\n" <> intLoop <> "\n                }\n" <>
                              "                purust_core::IntItemsRef::Numbers(__map_nums) => {\n" <> numLoop <> "\n                }\n" <>
                              "                _ => {\n" <> boxedLoop <> "\n                }\n            }\n"
                            else boxedLoop <> "\n") <>
                            "                " <> outWrap <> "\n            })\n        }\n    }"
                    in wrapParMapGeneral ("{\n    let mut __map_arr = " <> arrCode <> ";\n" <> cowSeqMatch <> "\n}") cowSeqMatch
                  else
                    let seqPlain =
                          "    let mut __map_out: " <> outDecl <> " = std::vec::Vec::with_capacity(__map_arr.array_len());\n" <>
                          (if unwrapType elTy == Int || unwrapType elTy == Number || isFloat32Type elTy || unwrapType elTy == Any then
                            "    match purust_core::IntItemsRef::from(&__map_arr) {\n" <>
                            (if unwrapType elTy == Int || unwrapType elTy == Any then "        purust_core::IntItemsRef::Ints32(__map_ints) => {\n" <> int32Loop <> "\n        }\n        purust_core::IntItemsRef::Ints(__map_ints) => {\n" <> intLoop <> "\n        }\n" else "") <>
                            (if unwrapType elTy == Number || unwrapType elTy == Any then "        purust_core::IntItemsRef::Numbers(__map_nums) => {\n" <> numLoop <> "\n        }\n" else "") <>
                            (if isFloat32Type elTy || unwrapType elTy == Any then "        purust_core::IntItemsRef::Float32s(__map_f32s) => {\n" <> f32Loop <> "\n        }\n" else "") <>
                            "        _ => {\n" <> boxedLoop <> "\n        }\n    }\n"
                          else boxedLoop <> "\n") <>
                          "    " <> outWrap
                    in wrapParMapGeneral ("{\n    let __map_arr = " <> arrCode <> ";\n" <> seqPlain <> "\n}") seqPlain) rangeMapMb
          in let codeExpl = explainMapSite valueEnums currentMod reuseContext bound withIndex (if withIndex then [ elParam, idxParam ] else [ elParam ]) elTy outBodyTy body parPlanMb Nothing code
             in if isJust reuseContext.targetArrayPush then codeExpl else boxUnbox renames valueEnums globalClassFields currentMod appTy Any codeExpl
        Nothing -> "unimplemented!()"

    FilterArray { pred, arr } ->
      case extractDirectAbsParams 1 pred of
        Just (Tuple params body) ->
          let argTys = extractAllArgTypes (inferTypeExpr currentMod aritiesMap globalClassFields bound pred)
              elParam = fromMaybe "_" (Array.index params 0)
              elTy = refineArrayElemTy arr (fromMaybe Any (Array.index argTys 0))
              elTyRepr = codegenExprTypeWithValueEnums valueEnums currentMod false elTy
              borrowRecEl = elParam /= "_" && elTyRepr == "crate::UnknownType" && onlyRecordPropUse elParam body
              loopBound = if elParam /= "_" then Map.insert elParam elTy bound else bound
              outerFree = Set.delete elParam (freeVariables body)
              loopAlive = Set.delete elParam (Set.union alive outerFree)
              arrCode = boxToWithAlive Any bound (Set.union alive outerFree) arr
              predReuse0 = shadowReuseVars [ elParam ] baseCtx
              predReuse = if borrowRecEl then predReuse0 { borrowedRefValVars = Set.insert elParam predReuse0.borrowedRefValVars } else predReuse0
              predRaw = emitExpr renames valueEnums currentMod allZeroArity predReuse argLoop aritiesMap globalClassFields loopBound loopAlive false body
              predCode = boxUnbox renames valueEnums globalClassFields currentMod Boolean (inferTypeExpr currentMod aritiesMap globalClassFields loopBound body) predRaw
              bindElInt =
                if elParam == "_" then ""
                else if borrowRecEl then "            let __flt_v = crate::mk_int(__flt_el);\n            let " <> elParam <> " = &__flt_v;\n"
                else if unwrapType elTy == Int then "            let mut " <> elParam <> ": i64 = __flt_el;\n"
                else "            let mut " <> elParam <> " = " <> boxUnbox renames valueEnums globalClassFields currentMod elTy Any "crate::mk_int(__flt_el)" <> ";\n"
              bindElNum =
                if elParam == "_" then ""
                else if borrowRecEl then "            let __flt_v = crate::mk_number(__flt_el);\n            let " <> elParam <> " = &__flt_v;\n"
                else if unwrapType elTy == Number then "            let mut " <> elParam <> ": f64 = __flt_el;\n"
                else "            let mut " <> elParam <> " = " <> boxUnbox renames valueEnums globalClassFields currentMod elTy Any "crate::mk_number(__flt_el)" <> ";\n"
              bindElBoxedRef =
                if elParam == "_" then ""
                else if borrowRecEl then "            let " <> elParam <> " = __flt_el;\n"
                else "            let mut " <> elParam <> " = " <> boxUnbox renames valueEnums globalClassFields currentMod elTy Any "__flt_el.clone()" <> ";\n"
              bindElBoxedOwned =
                if elParam == "_" then ""
                else if borrowRecEl then "            let " <> elParam <> " = &__flt_el;\n"
                else "            let mut " <> elParam <> " = " <> boxUnbox renames valueEnums globalClassFields currentMod elTy Any "__flt_el.clone()" <> ";\n"
              useClosedPred = String.length predCode > 240
              fltParCapMb = if isJust reuseContext.targetArrayPush then Nothing else analyzeParBodyWithCaps valueEnums currentMod baseCtx bound [ elParam ] ParFilter body
              gpuFltMb = fltParCapMb >>= \cp -> if Array.null cp.sliceCaps then tryPlanGpuFilter currentMod aritiesMap baseCtx bound cp.plan elParam elTy body else Nothing
              fltParPredCode capPlan =
                let pReuse = applyParSliceCaps capPlan.sliceCaps (enterClosureScope [ elParam ] baseCtx)
                    pRaw = emitExpr renames valueEnums currentMod allZeroArity pReuse Nothing aritiesMap globalClassFields loopBound (Set.union loopAlive outerFree) false body
                in boxUnbox renames valueEnums globalClassFields currentMod Boolean (inferTypeExpr currentMod aritiesMap globalClassFields loopBound body) pRaw
              fltParBindInt = if elParam == "_" then "" else if unwrapType elTy == Int then "                let mut " <> elParam <> ": i64 = __flt_el;\n" else "                let mut " <> elParam <> " = " <> boxUnbox renames valueEnums globalClassFields currentMod elTy Any "crate::mk_int(__flt_el)" <> ";\n"
              fltParBindNum = if elParam == "_" then "" else if unwrapType elTy == Number then "                let mut " <> elParam <> ": f64 = __flt_el;\n" else "                let mut " <> elParam <> " = " <> boxUnbox renames valueEnums globalClassFields currentMod elTy Any "crate::mk_number(__flt_el)" <> ";\n"
              fltParBindBox = if elParam == "_" then "" else "                let mut " <> elParam <> " = " <> boxUnbox renames valueEnums globalClassFields currentMod elTy Any "__flt_el.clone()" <> ";\n"
              wrapFltArm isCopy sl pat bindB wrapFn seqB = case fltParCapMb of
                Just cp -> wrapParSliceCaptures cp.sliceCaps (wrapParFilterSlice cp.plan isCopy sl pat (bindB <> "                " <> fltParPredCode cp) wrapFn seqB) seqB
                Nothing -> seqB
              wrapFltBoxArm sl seqB = case fltParCapMb of
                Just cp | baseCtx.threadedMode -> wrapParSliceCaptures cp.sliceCaps (wrapParFilterSlice cp.plan false sl "__flt_el" (fltParBindBox <> "                " <> fltParPredCode cp) "crate::mk_array" seqB) seqB
                _ -> seqB
              code =
                if useClosedPred then
                  let
                    elIsInt = unwrapType elTy == Int
                    elIsNum = unwrapType elTy == Number
                    argTyStr = if elIsInt then "i64" else if elIsNum then "f64" else if borrowRecEl then "&crate::UnknownType" else "crate::UnknownType"
                    fnBindEl =
                      if elParam == "_" then ""
                      else if elIsInt then "        let mut " <> elParam <> ": i64 = __flt_arg;\n"
                      else if elIsNum then "        let mut " <> elParam <> ": f64 = __flt_arg;\n"
                      else if borrowRecEl then "        let " <> elParam <> " = __flt_arg;\n"
                      else "        let mut " <> elParam <> " = " <> boxUnbox renames valueEnums globalClassFields currentMod elTy Any "__flt_arg" <> ";\n"
                    predDef = "    let mut __flt_pred = |__flt_arg: " <> argTyStr <> "| -> bool {\n" <> fnBindEl <> "        " <> predCode <> "\n    };\n"
                    callArgInt = if elIsInt then "__flt_el" else if borrowRecEl then "&crate::mk_int(__flt_el)" else "crate::mk_int(__flt_el)"
                    callArgNum = if elIsNum then "__flt_el" else if borrowRecEl then "&crate::mk_number(__flt_el)" else "crate::mk_number(__flt_el)"
                    callArgBoxedRef = if elIsInt then "__flt_el.unwrap_int()" else if elIsNum then "__flt_el.unwrap_number()" else if borrowRecEl then "__flt_el" else "__flt_el.clone()"
                    callArgBoxedOwned = if elIsInt then "__flt_el.unwrap_int()" else if elIsNum then "__flt_el.unwrap_number()" else if borrowRecEl then "&__flt_el" else "__flt_el.clone()"
                  in case reuseContext.targetArrayPush of
                    Just (PushVec pushVec) ->
                      "{\n    let __flt_arr = " <> arrCode <> ";\n" <> predDef
                        <> "    for __flt_el in __flt_arr.array_iter() { if __flt_pred(" <> callArgBoxedOwned <> ") { " <> pushVec <> ".push(__flt_el); } }\n}"
                    Just (YieldStr cb) ->
                      "{\n    let __flt_arr = " <> arrCode <> ";\n" <> predDef
                        <> "    for __flt_el in __flt_arr.array_iter() { if __flt_pred(" <> callArgBoxedOwned <> ") { let __flt_s = __flt_el.into_string(); " <> cb <> "(0u64, __flt_s.as_str()); } }\n}"
                    Just _ -> ""
                    Nothing ->
                      let cSeqI32 = "let mut __o: std::vec::Vec<i32> = std::vec::Vec::with_capacity(__s.len()); for &__x in __s.iter() { let __flt_el: i64 = __x as i64; if __flt_pred(" <> callArgInt <> ") { __o.push(__x); } } crate::mk_int32_array(__o)"
                          cSeqI64 = "let mut __o: std::vec::Vec<i64> = std::vec::Vec::with_capacity(__s.len()); for &__flt_el in __s.iter() { if __flt_pred(" <> callArgInt <> ") { __o.push(__flt_el); } } crate::mk_int_array(__o)"
                          cSeqNum = "let mut __o: std::vec::Vec<f64> = std::vec::Vec::with_capacity(__s.len()); for &__flt_el in __s.iter() { if __flt_pred(" <> callArgNum <> ") { __o.push(__flt_el); } } crate::mk_number_array(__o)"
                          cSeqBox = "let mut __o: std::vec::Vec<crate::UnknownType> = std::vec::Vec::with_capacity(__s.len()); for __flt_el in __s.iter() { if __flt_pred(" <> callArgBoxedRef <> ") { __o.push(__flt_el.clone()); } } crate::mk_array(__o)"
                      in "{\n    let __flt_arr = " <> arrCode <> ";\n" <> wrapGpu3TierFilterI32 gpuFltMb "__flt_arr" (predDef
                           <> "    match purust_core::IntItemsRef::from(&__flt_arr) {\n"
                           <> (if elIsInt || unwrapType elTy == Any then
                                "        purust_core::IntItemsRef::Ints32(__s) => { " <> wrapFltArm true "__s" "&__flt_el32" ("                let __flt_el: i64 = __flt_el32 as i64;\n" <> fltParBindInt) "crate::mk_int32_array" cSeqI32 <> " }\n"
                                <> "        purust_core::IntItemsRef::Ints(__s) => { " <> wrapFltArm true "__s" "&__flt_el" fltParBindInt "crate::mk_int_array" cSeqI64 <> " }\n"
                              else "")
                           <> (if elIsNum || unwrapType elTy == Any then
                                "        purust_core::IntItemsRef::Numbers(__s) => { " <> wrapFltArm true "__s" "&__flt_el" fltParBindNum "crate::mk_number_array" cSeqNum <> " }\n"
                              else "")
                           <> "        purust_core::IntItemsRef::Boxed(__s) => { " <> wrapFltBoxArm "__s" cSeqBox <> " }\n"
                           <> "        _ => { let mut __o: std::vec::Vec<crate::UnknownType> = std::vec::Vec::with_capacity(__flt_arr.array_len()); for __flt_el in __flt_arr.array_iter() { if __flt_pred(" <> callArgBoxedOwned <> ") { __o.push(__flt_el); } } crate::mk_array(__o) }\n    }") <> "\n}"
                else case reuseContext.targetArrayPush of
                Just (PushVec pushVec) ->
                  "{\n    let __flt_arr = " <> arrCode <> ";\n    match purust_core::IntItemsRef::from(&__flt_arr) {\n" <>
                  (if unwrapType elTy == Int || unwrapType elTy == Any then
                    "        purust_core::IntItemsRef::Ints32(__flt_ints) => {\n            for &__flt_el32 in __flt_ints.iter() {\n                let __flt_el: i64 = __flt_el32 as i64;\n" <> bindElInt <> "                if " <> predCode <> " { " <> pushVec <> ".push(crate::mk_int(__flt_el)); }\n            }\n        }\n" <>
                    "        purust_core::IntItemsRef::Ints(__flt_ints) => {\n            for &__flt_el in __flt_ints.iter() {\n" <> bindElInt <> "                if " <> predCode <> " { " <> pushVec <> ".push(crate::mk_int(__flt_el)); }\n            }\n        }\n"
                  else "") <>
                  (if unwrapType elTy == Number || unwrapType elTy == Any then
                    "        purust_core::IntItemsRef::Numbers(__flt_nums) => {\n            for &__flt_el in __flt_nums.iter() {\n" <> bindElNum <> "                if " <> predCode <> " { " <> pushVec <> ".push(crate::mk_number(__flt_el)); }\n            }\n        }\n"
                  else "") <>
                  "        purust_core::IntItemsRef::Boxed(__flt_vals) => {\n            for __flt_el in __flt_vals.iter() {\n" <> bindElBoxedRef <> "                if " <> predCode <> " { " <> pushVec <> ".push(__flt_el.clone()); }\n            }\n        }\n" <>
                  "        _ => {\n            for __flt_el in __flt_arr.array_iter() {\n" <> bindElBoxedOwned <> "                if " <> predCode <> " { " <> pushVec <> ".push(__flt_el); }\n            }\n        }\n    }\n}"
                Just (YieldStr cb) ->
                  "{\n    let __flt_arr = " <> arrCode <> ";\n    if let std::option::Option::Some(__flt_sl) = __flt_arr.boxed_array_slice_now() {\n        for __flt_el in __flt_sl.iter() {\n" <> bindElBoxedRef <> "            if " <> predCode <> " { " <> cb <> "(0u64, __flt_el.unwrap_string_ref()); }\n        }\n    } else {\n        for __flt_el in __flt_arr.array_iter() {\n" <> bindElBoxedOwned <> "            if " <> predCode <> " { let __flt_s = __flt_el.into_string(); " <> cb <> "(0u64, __flt_s.as_str()); }\n        }\n    }\n}"
                Just _ -> ""
                Nothing ->
                  let seqI32 = "            let mut __flt_out: std::vec::Vec<i32> = std::vec::Vec::with_capacity(__flt_ints.len());\n            let __flt_ptr = __flt_out.as_mut_ptr();\n            let mut __flt_len: usize = 0;\n            for &__flt_el32 in __flt_ints.iter() {\n                let __flt_el: i64 = __flt_el32 as i64;\n" <> bindElInt <> "                if " <> predCode <> " { unsafe { *__flt_ptr.add(__flt_len) = __flt_el32; } __flt_len += 1; }\n            }\n            unsafe { __flt_out.set_len(__flt_len); }\n            crate::mk_int32_array(__flt_out)"
                      seqI64 = "            let mut __flt_out: std::vec::Vec<i64> = std::vec::Vec::with_capacity(__flt_ints.len());\n            let __flt_ptr = __flt_out.as_mut_ptr();\n            let mut __flt_len: usize = 0;\n            for &__flt_el in __flt_ints.iter() {\n" <> bindElInt <> "                if " <> predCode <> " { unsafe { *__flt_ptr.add(__flt_len) = __flt_el; } __flt_len += 1; }\n            }\n            unsafe { __flt_out.set_len(__flt_len); }\n            crate::mk_int_array(__flt_out)"
                      seqNum = "            let mut __flt_out: std::vec::Vec<f64> = std::vec::Vec::with_capacity(__flt_nums.len());\n            let __flt_ptr = __flt_out.as_mut_ptr();\n            let mut __flt_len: usize = 0;\n            for &__flt_el in __flt_nums.iter() {\n" <> bindElNum <> "                if " <> predCode <> " { unsafe { *__flt_ptr.add(__flt_len) = __flt_el; } __flt_len += 1; }\n            }\n            unsafe { __flt_out.set_len(__flt_len); }\n            crate::mk_number_array(__flt_out)"
                      seqBox = "            let mut __flt_out: std::vec::Vec<crate::UnknownType> = std::vec::Vec::with_capacity(__flt_vals.len());\n            for __flt_el in __flt_vals.iter() {\n" <> bindElBoxedRef <> "                if " <> predCode <> " { __flt_out.push(__flt_el.clone()); }\n            }\n            crate::mk_array(__flt_out)"
                  in "{\n    let __flt_arr = " <> arrCode <> ";\n" <> wrapGpu3TierFilterI32 gpuFltMb "__flt_arr" ("    match purust_core::IntItemsRef::from(&__flt_arr) {\n" <>
                     (if unwrapType elTy == Int || unwrapType elTy == Any then
                       "        purust_core::IntItemsRef::Ints32(__flt_ints) => {\n" <> wrapFltArm true "__flt_ints" "&__flt_el32" ("                let __flt_el: i64 = __flt_el32 as i64;\n" <> fltParBindInt) "crate::mk_int32_array" seqI32 <> "\n        }\n" <>
                       "        purust_core::IntItemsRef::Ints(__flt_ints) => {\n" <> wrapFltArm true "__flt_ints" "&__flt_el" fltParBindInt "crate::mk_int_array" seqI64 <> "\n        }\n"
                     else "") <>
                     (if unwrapType elTy == Number || unwrapType elTy == Any then
                       "        purust_core::IntItemsRef::Numbers(__flt_nums) => {\n" <> wrapFltArm true "__flt_nums" "&__flt_el" fltParBindNum "crate::mk_number_array" seqNum <> "\n        }\n"
                     else "") <>
                     "        purust_core::IntItemsRef::Boxed(__flt_vals) => {\n" <> wrapFltBoxArm "__flt_vals" seqBox <> "\n        }\n" <>
                     "        _ => {\n            let mut __flt_out: std::vec::Vec<crate::UnknownType> = std::vec::Vec::with_capacity(__flt_arr.array_len());\n            for __flt_el in __flt_arr.array_iter() {\n" <> bindElBoxedOwned <> "                if " <> predCode <> " { __flt_out.push(__flt_el); }\n            }\n            crate::mk_array(__flt_out)\n        }\n    }") <> "\n}"
          in let fltExpl = explainFilterSite valueEnums currentMod reuseContext bound [ elParam ] elTy body (map _.plan fltParCapMb) (map _.minLen gpuFltMb) code in if isJust reuseContext.targetArrayPush then fltExpl else boxUnbox renames valueEnums globalClassFields currentMod appTy Any fltExpl
        Nothing -> "unimplemented!()"

    AnyAllArray { isAll, pred, arr } ->
      let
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
              code =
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

    _ -> "unimplemented!()"
