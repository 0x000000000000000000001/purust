-- | Emits basic array intrinsics: snoc, enumFromTo, unzip, map/mapWithIndex, and filter.
module Purust.CodeGen.Array.EmitBasic
  ( emitArrayBasic
  ) where

import Prelude
import PureScript.Backend.Optimizer.Syntax (BackendSyntax(..))
import PureScript.Backend.Optimizer.Semantics (NeutralExpr(..))
import Purust.DataLayout (ValueEnums)
import Purust.Utf16 (rustStrLiteral)
import PureScript.Backend.Optimizer.CoreFn (ExprType(..), Ident(..), Literal(..), ProperName(..))
import Data.Array as Array
import Data.Array.NonEmpty as NonEmptyArray
import Data.Tuple (Tuple(..))
import Data.Set as Set
import Data.String as String
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe, isJust, isNothing)
import Purust.CodeGen.Types (ArrayIntrinsic(..), ArrayPushTarget(..), EmitExprFn, LoopContext, ReuseContext, UnboxedRetKind(..))
import Purust.CodeGen.TypeRepr (boxUnbox, directCallName, extractAllArgTypes, extractDirectAbsParams, freeVariables, localVarName, stripCodegenWrappers, unwrapType)
import Purust.CodeGen.Expr.Update (tryEmitInPlaceSlotUpdate)
import Purust.CodeGen.Ir.Core (bodyTooLargeOrNestedForInt32, inferTypeExpr, shadowReuseVars)
import Purust.CodeGen.Ir.Analysis (argLoopContext)

emitArrayBasic ::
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
              boxUnbox renames valueEnums globalClassFields currentMod appTy Any ("{ let __sv_el: crate::UnknownType = " <> itemCode <> "; if " <> ip.writeVar <> " < " <> ip.vecVar <> ".len() { std::mem::forget(std::mem::replace(&mut " <> ip.vecVar <> "[" <> ip.writeVar <> "], __sv_el)); } else { " <> ip.vecVar <> ".push(__sv_el); } " <> ip.writeVar <> " += 1; " <> ip.vecVar <> ".truncate(" <> ip.writeVar <> "); *std::rc::Rc::get_mut(&mut " <> ip.rcVar <> ").unwrap() = " <> ip.vecVar <> "; purust_core::Value::Array(" <> ip.rcVar <> ") }")
            _, _ ->
              boxUnbox renames valueEnums globalClassFields currentMod appTy Any ("{ let __sv_el: crate::UnknownType = " <> itemCode <> "; " <> vecVar <> ".push(__sv_el); crate::mk_array(" <> vecVar <> ") }")
        Nothing, Nothing ->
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
          "if " <> var <> ".array_len() == " <> nExpr <> " { " <> var <> " } else { match purust_core::IntItemsRef::from(&" <> var <> ") { purust_core::IntItemsRef::Ints32(__v) => crate::mk_int32_array(__v[.." <> nExpr <> "].to_vec()), purust_core::IntItemsRef::Ints(__v) => crate::mk_int_array(__v[.." <> nExpr <> "].to_vec()), purust_core::IntItemsRef::Numbers(__v) => crate::mk_number_array(__v[.." <> nExpr <> "].to_vec()), purust_core::IntItemsRef::Boxed(__v) => crate::mk_array(__v[.." <> nExpr <> "].to_vec()), purust_core::IntItemsRef::Native(_) => crate::mk_array(" <> var <> ".array_iter().take(" <> nExpr <> ").collect()) } }"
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
              elTy = case unwrapType elTy0 of
                Any -> case unwrapType (inferTypeExpr currentMod aritiesMap globalClassFields bound arr) of
                  Array elemT -> case unwrapType elemT of
                    Record (Row _ Nothing) -> elemT
                    Int -> Int
                    Number -> Number
                    _ -> elTy0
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
              outElemTy = case reuseContext.targetArrayPush of
                Just (YieldStr _) -> String
                _ -> if outIsInt then Int else if outIsNum then Number else Any
              outDecl = if outIsInt then "std::vec::Vec<i32>" else if outIsNum then "std::vec::Vec<f64>" else "std::vec::Vec<crate::UnknownType>"
              outWrap = if outIsInt then "crate::mk_int32_array(__map_out)" else if outIsNum then "crate::mk_number_array(__map_out)" else "crate::mk_array(__map_out)"
              bodyReuse = shadowReuseVars (if withIndex then [ elParam, idxParam ] else [ elParam ]) baseCtx
              bodyRaw = emitExpr renames valueEnums currentMod allZeroArity bodyReuse argLoop aritiesMap globalClassFields loopBound loopAlive false body
              bodyCode = boxUnbox renames valueEnums globalClassFields currentMod outElemTy (inferTypeExpr currentMod aritiesMap globalClassFields loopBound body) bodyRaw
              outElemPush = if outIsInt then "(" <> bodyCode <> ") as i32" else bodyCode
              emitMapEmitStmt = case reuseContext.targetArrayPush of
                Just (PushVec pv) -> pv <> ".push(" <> outElemPush <> ");"
                Just (YieldStr cb) -> cb <> "(0u64, (" <> bodyCode <> ").as_str());"
                Nothing -> "__map_out.push(" <> outElemPush <> ");"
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
                  "__map_ints.iter().enumerate().map(|(__map_i, &__map_el)| {\n            let __map_el: i64 = __map_el;\n" <> bindIdx <> bindElInt <> "            " <> outElemPush <> "\n        }).collect()"
                else
                  "__map_ints.iter().map(|&__map_el| {\n" <> bindElInt <> "            " <> outElemPush <> "\n        }).collect()"
              int32Loop =
                if withIndex then
                  "        for (__map_i, &__map_el32) in __map_ints.iter().enumerate() {\n            let __map_el: i64 = __map_el32 as i64;\n" <> bindIdx <> bindElInt <> "            " <> emitMapEmitStmt <> "\n        }"
                else
                  "        for &__map_el32 in __map_ints.iter() {\n            let __map_el: i64 = __map_el32 as i64;\n" <> bindElInt <> "            " <> emitMapEmitStmt <> "\n        }"
              intLoop =
                if withIndex then
                  "        for (__map_i, &__map_el) in __map_ints.iter().enumerate() {\n" <> bindIdx <> bindElInt <> "            " <> emitMapEmitStmt <> "\n        }"
                else
                  "        for &__map_el in __map_ints.iter() {\n" <> bindElInt <> "            " <> emitMapEmitStmt <> "\n        }"
              numLoop =
                if withIndex then
                  "        for (__map_i, &__map_el) in __map_nums.iter().enumerate() {\n" <> bindIdx <> bindElNum <> "            " <> emitMapEmitStmt <> "\n        }"
                else
                  "        for &__map_el in __map_nums.iter() {\n" <> bindElNum <> "            " <> emitMapEmitStmt <> "\n        }"
              boxedLoop =
                if withIndex then
                  "        for (__map_i, __map_el) in __map_arr.array_iter().enumerate() {\n" <> bindIdx <> bindElBoxed <> "            " <> emitMapEmitStmt <> "\n        }"
                else
                  "        for __map_el in __map_arr.array_iter() {\n" <> bindElBoxed <> "            " <> emitMapEmitStmt <> "\n        }"
              useClosedFn = String.length bodyCode > 240
              closedCode =
                let
                  elIsInt = unwrapType elTy == Int
                  elIsNum = unwrapType elTy == Number
                  argTyStr = if elIsInt then "i64" else if elIsNum then "f64" else "crate::UnknownType"
                  retTyStr = case reuseContext.targetArrayPush of
                    Just (YieldStr _) -> "purust_core::PursString"
                    _ -> if outIsInt then "i32" else if outIsNum then "f64" else "crate::UnknownType"
                  fnParams = if withIndex then "__map_i: usize, __map_arg: " <> argTyStr else "__map_arg: " <> argTyStr
                  fnBindIdx = if withIndex && idxParam /= "_" then "        let mut " <> idxParam <> ": i64 = __map_i as i64;\n" else ""
                  fnBindEl =
                    if elParam == "_" then ""
                    else if elIsInt then "        let mut " <> elParam <> ": i64 = __map_arg;\n"
                    else if elIsNum then "        let mut " <> elParam <> ": f64 = __map_arg;\n"
                    else "        let mut " <> elParam <> " = " <> boxUnbox renames valueEnums globalClassFields currentMod elTy Any "__map_arg" <> ";\n"
                  fnDef = "    let mut __map_fn = |" <> fnParams <> "| -> " <> retTyStr <> " {\n" <> fnBindIdx <> fnBindEl <> "        " <> outElemPush <> "\n    };\n"
                  callFn arg = if withIndex then "__map_fn(__map_i, " <> arg <> ")" else "__map_fn(" <> arg <> ")"
                  emitCall arg = case reuseContext.targetArrayPush of
                    Just (PushVec pv) -> pv <> ".push(" <> callFn arg <> ");"
                    Just (YieldStr cb) -> cb <> "(0u64, (" <> callFn arg <> ").as_str());"
                    Nothing -> "__map_out.push(" <> callFn arg <> ");"
                  boxedArg = if elIsInt then "__map_el.into_int()" else if elIsNum then "__map_el.into_number()" else "__map_el"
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
                    else iterBoxed
                in case reuseContext.targetArrayPush of
                  Just _ ->
                    "{\n    let __map_arr = " <> arrCode <> ";\n" <> fnDef <> iterScalarOrBoxed <> "}"
                  Nothing ->
                    if not outIsInt && not outIsNum && not elIsInt && not elIsNum && elParam /= "_" then
                      let
                        slotReuse = shadowReuseVars (if withIndex then [ elParam, idxParam ] else [ elParam ]) baseCtx
                        slotCtx = { emitExpr, renames, valueEnums, currentMod, allZeroArity, reuseContext: slotReuse, boxCtx: slotReuse, mbLoop: argLoop, aritiesMap, globalClassFields, bound: loopBound, alive: loopAlive, inEffectBlock: false, expr: body }
                        cowBindEl = "            let mut " <> elParam <> " = " <> boxUnbox renames valueEnums globalClassFields currentMod elTy Any "std::mem::replace(__map_slot, purust_core::Value::Unit)" <> ";\n"
                        cowBody = case tryEmitInPlaceSlotUpdate slotCtx "__map_slot" elParam body outElemPush of
                          Just slotCode -> "            " <> slotCode <> "\n"
                          Nothing -> cowBindEl <> "                std::mem::forget(std::mem::replace(__map_slot, " <> outElemPush <> "));\n"
                        cowL =
                          if withIndex then "            for (__map_i, __map_slot) in __map_vec.iter_mut().enumerate() {\n" <> fnBindIdx <> cowBody <> "            }\n"
                          else "            for __map_slot in __map_vec.iter_mut() {\n" <> cowBody <> "            }\n"
                        sharedL =
                          if withIndex then "            for (__map_i, __map_ref) in __map_rc.iter().enumerate() { __map_out.push(__map_fn(__map_i, __map_ref.clone())); }\n"
                          else "            for __map_ref in __map_rc.iter() { __map_out.push(__map_fn(__map_ref.clone())); }\n"
                      in "{\n    let mut __map_arr = " <> arrCode <> ";\n"
                           <> "    match &mut __map_arr {\n"
                           <> "        purust_core::Value::Array(__map_rc) => if let std::option::Option::Some(__map_vec) = std::rc::Rc::get_mut(__map_rc) {\n"
                           <> cowL <> "            __map_arr\n"
                           <> "        } else {\n"
                           <> "            purust_core::cold_call(|| {\n" <> fnDef
                           <> "                let mut __map_out: " <> outDecl <> " = std::vec::Vec::with_capacity(__map_rc.len());\n"
                           <> sharedL <> "                " <> outWrap <> "\n            })\n        },\n"
                           <> "        _ => {\n"
                           <> "            purust_core::cold_call(|| {\n" <> fnDef
                           <> "                let mut __map_out: " <> outDecl <> " = std::vec::Vec::with_capacity(__map_arr.array_len());\n"
                           <> iterBoxed <> "                " <> outWrap <> "\n            })\n        }\n    }\n}"
                    else
                      "{\n    let __map_arr = " <> arrCode <> ";\n" <> fnDef
                        <> "    let mut __map_out: " <> outDecl <> " = std::vec::Vec::with_capacity(__map_arr.array_len());\n"
                        <> iterScalarOrBoxed <> "    " <> outWrap <> "\n}"
              code = if useClosedFn then closedCode else case reuseContext.targetArrayPush of
                Just _ ->
                  "{\n    let __map_arr = " <> arrCode <> ";\n" <>
                  (if unwrapType elTy == Int || unwrapType elTy == Number || unwrapType elTy == Any then
                    "    match purust_core::IntItemsRef::from(&__map_arr) {\n" <>
                    (if unwrapType elTy == Int || unwrapType elTy == Any then "        purust_core::IntItemsRef::Ints32(__map_ints) => {\n" <> int32Loop <> "\n        }\n        purust_core::IntItemsRef::Ints(__map_ints) => {\n" <> intLoop <> "\n        }\n" else "") <>
                    (if unwrapType elTy == Number || unwrapType elTy == Any then "        purust_core::IntItemsRef::Numbers(__map_nums) => {\n" <> numLoop <> "\n        }\n" else "") <>
                    "        _ => {\n" <> boxedLoop <> "\n        }\n    }\n"
                  else boxedLoop <> "\n") <>
                  "}"
                Nothing ->
                  if useCollectInt then
                    "{\n    let __map_arr = " <> arrCode <> ";\n" <>
                    "    match purust_core::IntItemsRef::from(&__map_arr) {\n" <>
                    "        purust_core::IntItemsRef::Ints32(__map_ints) => {\n" <>
                    "            let __map_out: " <> outDecl <> " = " <> int32CollectExpr <> ";\n" <>
                    "            " <> outWrap <> "\n        }\n" <>
                    "        purust_core::IntItemsRef::Ints(__map_ints) => {\n" <>
                    "            let __map_out: " <> outDecl <> " = " <> intCollectExpr <> ";\n" <>
                    "            " <> outWrap <> "\n        }\n" <>
                    "        _ => {\n" <>
                    "            let mut __map_out: " <> outDecl <> " = std::vec::Vec::with_capacity(__map_arr.array_len());\n" <>
                    boxedLoop <> "\n            " <> outWrap <> "\n        }\n    }\n}"
                  else if not outIsInt && not outIsNum && unwrapType elTy /= Int && unwrapType elTy /= Number && elParam /= "_" then
                    let slotReuse = shadowReuseVars (if withIndex then [ elParam, idxParam ] else [ elParam ]) baseCtx
                        slotCtx = { emitExpr, renames, valueEnums, currentMod, allZeroArity, reuseContext: slotReuse, boxCtx: slotReuse, mbLoop: argLoop, aritiesMap, globalClassFields, bound: loopBound, alive: loopAlive, inEffectBlock: false, expr: body }
                        cowBindEl = "                let mut " <> elParam <> " = " <> boxUnbox renames valueEnums globalClassFields currentMod elTy Any "std::mem::replace(__map_slot, purust_core::Value::Unit)" <> ";\n"
                        cowBody = case tryEmitInPlaceSlotUpdate slotCtx "__map_slot" elParam body outElemPush of
                          Just slotCode -> "                " <> slotCode <> "\n"
                          Nothing -> cowBindEl <> "                std::mem::forget(std::mem::replace(__map_slot, " <> outElemPush <> "));\n"
                        sharedBindEl = "                let mut " <> elParam <> " = " <> boxUnbox renames valueEnums globalClassFields currentMod elTy Any "__map_ref.clone()" <> ";\n"
                        cowLoop =
                          if withIndex then
                            "            for (__map_i, __map_slot) in __map_vec.iter_mut().enumerate() {\n" <> bindIdx <> cowBody <> "            }\n"
                          else
                            "            for __map_slot in __map_vec.iter_mut() {\n" <> cowBody <> "            }\n"
                        sharedLoop =
                          if withIndex then
                            "            for (__map_i, __map_ref) in __map_rc.iter().enumerate() {\n" <> bindIdx <> sharedBindEl <> "                __map_out.push(" <> outElemPush <> ");\n            }\n"
                          else
                            "            for __map_ref in __map_rc.iter() {\n" <> sharedBindEl <> "                __map_out.push(" <> outElemPush <> ");\n            }\n"
                    in "{\n    let mut __map_arr = " <> arrCode <> ";\n    match &mut __map_arr {\n        purust_core::Value::Array(__map_rc) => if let std::option::Option::Some(__map_vec) = std::rc::Rc::get_mut(__map_rc) {\n" <> cowLoop <> "            __map_arr\n        } else {\n            purust_core::cold_call(|| {\n                let mut __map_out: " <> outDecl <> " = std::vec::Vec::with_capacity(__map_rc.len());\n" <> sharedLoop <> "                " <> outWrap <> "\n            })\n        },\n        _ => {\n            purust_core::cold_call(|| {\n                let mut __map_out: " <> outDecl <> " = std::vec::Vec::with_capacity(__map_arr.array_len());\n" <>
                       (if unwrapType elTy == Any then
                         "            match purust_core::IntItemsRef::from(&__map_arr) {\n" <>
                         "                purust_core::IntItemsRef::Ints32(__map_ints) => {\n" <> int32Loop <> "\n                }\n" <>
                         "                purust_core::IntItemsRef::Ints(__map_ints) => {\n" <> intLoop <> "\n                }\n" <>
                         "                purust_core::IntItemsRef::Numbers(__map_nums) => {\n" <> numLoop <> "\n                }\n" <>
                         "                _ => {\n" <> boxedLoop <> "\n                }\n            }\n"
                       else boxedLoop <> "\n") <>
                       "                " <> outWrap <> "\n            })\n        }\n    }\n}"
                  else
                    "{\n    let __map_arr = " <> arrCode <> ";\n    let mut __map_out: " <> outDecl <> " = std::vec::Vec::with_capacity(__map_arr.array_len());\n" <>
                    (if unwrapType elTy == Int || unwrapType elTy == Number || unwrapType elTy == Any then
                      "    match purust_core::IntItemsRef::from(&__map_arr) {\n" <>
                      (if unwrapType elTy == Int || unwrapType elTy == Any then "        purust_core::IntItemsRef::Ints32(__map_ints) => {\n" <> int32Loop <> "\n        }\n        purust_core::IntItemsRef::Ints(__map_ints) => {\n" <> intLoop <> "\n        }\n" else "") <>
                      (if unwrapType elTy == Number || unwrapType elTy == Any then "        purust_core::IntItemsRef::Numbers(__map_nums) => {\n" <> numLoop <> "\n        }\n" else "") <>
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
              predReuse = shadowReuseVars [ elParam ] baseCtx
              predRaw = emitExpr renames valueEnums currentMod allZeroArity predReuse argLoop aritiesMap globalClassFields loopBound loopAlive false body
              predCode = boxUnbox renames valueEnums globalClassFields currentMod Boolean (inferTypeExpr currentMod aritiesMap globalClassFields loopBound body) predRaw
              bindElInt = if elParam /= "_" then if unwrapType elTy == Int then "            let mut " <> elParam <> ": i64 = __flt_el;\n" else "            let mut " <> elParam <> " = " <> boxUnbox renames valueEnums globalClassFields currentMod elTy Any "crate::mk_int(__flt_el)" <> ";\n" else ""
              bindElNum = if elParam /= "_" then if unwrapType elTy == Number then "            let mut " <> elParam <> ": f64 = __flt_el;\n" else "            let mut " <> elParam <> " = " <> boxUnbox renames valueEnums globalClassFields currentMod elTy Any "crate::mk_number(__flt_el)" <> ";\n" else ""
              bindElBoxed = if elParam /= "_" then "            let mut " <> elParam <> " = " <> boxUnbox renames valueEnums globalClassFields currentMod elTy Any "__flt_el.clone()" <> ";\n" else ""
              useClosedPred = String.length predCode > 240
              code =
                if useClosedPred then
                  let
                    elIsInt = unwrapType elTy == Int
                    elIsNum = unwrapType elTy == Number
                    argTyStr = if elIsInt then "i64" else if elIsNum then "f64" else "crate::UnknownType"
                    fnBindEl =
                      if elParam == "_" then ""
                      else if elIsInt then "        let mut " <> elParam <> ": i64 = __flt_arg;\n"
                      else if elIsNum then "        let mut " <> elParam <> ": f64 = __flt_arg;\n"
                      else "        let mut " <> elParam <> " = " <> boxUnbox renames valueEnums globalClassFields currentMod elTy Any "__flt_arg" <> ";\n"
                    predDef = "    let mut __flt_pred = |__flt_arg: " <> argTyStr <> "| -> bool {\n" <> fnBindEl <> "        " <> predCode <> "\n    };\n"
                    callArgInt = if elIsInt then "__flt_el" else "crate::mk_int(__flt_el)"
                    callArgNum = if elIsNum then "__flt_el" else "crate::mk_number(__flt_el)"
                    callArgBoxed = if elIsInt then "__flt_el.unwrap_int()" else if elIsNum then "__flt_el.unwrap_number()" else "__flt_el.clone()"
                  in case reuseContext.targetArrayPush of
                    Just (PushVec pushVec) ->
                      "{\n    let __flt_arr = " <> arrCode <> ";\n" <> predDef
                        <> "    for __flt_el in __flt_arr.array_iter() { if __flt_pred(" <> callArgBoxed <> ") { " <> pushVec <> ".push(__flt_el); } }\n}"
                    Just (YieldStr cb) ->
                      "{\n    let __flt_arr = " <> arrCode <> ";\n" <> predDef
                        <> "    for __flt_el in __flt_arr.array_iter() { if __flt_pred(" <> callArgBoxed <> ") { let __flt_s = __flt_el.into_string(); " <> cb <> "(0u64, __flt_s.as_str()); } }\n}"
                    Nothing ->
                      "{\n    let __flt_arr = " <> arrCode <> ";\n" <> predDef
                        <> "    match purust_core::IntItemsRef::from(&__flt_arr) {\n"
                        <> (if elIsInt || unwrapType elTy == Any then
                             "        purust_core::IntItemsRef::Ints32(__s) => { let mut __o: std::vec::Vec<i32> = std::vec::Vec::with_capacity(__s.len()); for &__x in __s.iter() { let __flt_el: i64 = __x as i64; if __flt_pred(" <> callArgInt <> ") { __o.push(__x); } } crate::mk_int32_array(__o) }\n"
                             <> "        purust_core::IntItemsRef::Ints(__s) => { let mut __o: std::vec::Vec<i64> = std::vec::Vec::with_capacity(__s.len()); for &__flt_el in __s.iter() { if __flt_pred(" <> callArgInt <> ") { __o.push(__flt_el); } } crate::mk_int_array(__o) }\n"
                           else "")
                        <> (if elIsNum || unwrapType elTy == Any then
                             "        purust_core::IntItemsRef::Numbers(__s) => { let mut __o: std::vec::Vec<f64> = std::vec::Vec::with_capacity(__s.len()); for &__flt_el in __s.iter() { if __flt_pred(" <> callArgNum <> ") { __o.push(__flt_el); } } crate::mk_number_array(__o) }\n"
                           else "")
                        <> "        purust_core::IntItemsRef::Boxed(__s) => { let mut __o: std::vec::Vec<crate::UnknownType> = std::vec::Vec::with_capacity(__s.len()); for __flt_el in __s.iter() { if __flt_pred(" <> callArgBoxed <> ") { __o.push(__flt_el.clone()); } } crate::mk_array(__o) }\n"
                        <> "        _ => { let mut __o: std::vec::Vec<crate::UnknownType> = std::vec::Vec::with_capacity(__flt_arr.array_len()); for __flt_el in __flt_arr.array_iter() { if __flt_pred(" <> callArgBoxed <> ") { __o.push(__flt_el); } } crate::mk_array(__o) }\n"
                        <> "    }\n}"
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
                  "        purust_core::IntItemsRef::Boxed(__flt_vals) => {\n            for __flt_el in __flt_vals.iter() {\n" <> bindElBoxed <> "                if " <> predCode <> " { " <> pushVec <> ".push(__flt_el.clone()); }\n            }\n        }\n" <>
                  "        _ => {\n            for __flt_el in __flt_arr.array_iter() {\n" <> bindElBoxed <> "                if " <> predCode <> " { " <> pushVec <> ".push(__flt_el); }\n            }\n        }\n    }\n}"
                Just (YieldStr cb) ->
                  "{\n    let __flt_arr = " <> arrCode <> ";\n    if let std::option::Option::Some(__flt_sl) = __flt_arr.boxed_array_slice_now() {\n        for __flt_el in __flt_sl.iter() {\n" <> bindElBoxed <> "            if " <> predCode <> " { " <> cb <> "(0u64, __flt_el.unwrap_string_ref()); }\n        }\n    } else {\n        for __flt_el in __flt_arr.array_iter() {\n" <> bindElBoxed <> "            if " <> predCode <> " { let __flt_s = __flt_el.into_string(); " <> cb <> "(0u64, __flt_s.as_str()); }\n        }\n    }\n}"
                Nothing ->
                  "{\n    let __flt_arr = " <> arrCode <> ";\n    match purust_core::IntItemsRef::from(&__flt_arr) {\n" <>
                  (if unwrapType elTy == Int || unwrapType elTy == Any then
                    "        purust_core::IntItemsRef::Ints32(__flt_ints) => {\n            let mut __flt_out: std::vec::Vec<i32> = std::vec::Vec::with_capacity(__flt_ints.len());\n            let __flt_ptr = __flt_out.as_mut_ptr();\n            let mut __flt_len: usize = 0;\n            for &__flt_el32 in __flt_ints.iter() {\n                let __flt_el: i64 = __flt_el32 as i64;\n" <> bindElInt <> "                if " <> predCode <> " { unsafe { *__flt_ptr.add(__flt_len) = __flt_el32; } __flt_len += 1; }\n            }\n            unsafe { __flt_out.set_len(__flt_len); }\n            crate::mk_int32_array(__flt_out)\n        }\n" <>
                    "        purust_core::IntItemsRef::Ints(__flt_ints) => {\n            let mut __flt_out: std::vec::Vec<i64> = std::vec::Vec::with_capacity(__flt_ints.len());\n            let __flt_ptr = __flt_out.as_mut_ptr();\n            let mut __flt_len: usize = 0;\n            for &__flt_el in __flt_ints.iter() {\n" <> bindElInt <> "                if " <> predCode <> " { unsafe { *__flt_ptr.add(__flt_len) = __flt_el; } __flt_len += 1; }\n            }\n            unsafe { __flt_out.set_len(__flt_len); }\n            crate::mk_int_array(__flt_out)\n        }\n"
                  else "") <>
                  (if unwrapType elTy == Number || unwrapType elTy == Any then
                    "        purust_core::IntItemsRef::Numbers(__flt_nums) => {\n            let mut __flt_out: std::vec::Vec<f64> = std::vec::Vec::with_capacity(__flt_nums.len());\n            let __flt_ptr = __flt_out.as_mut_ptr();\n            let mut __flt_len: usize = 0;\n            for &__flt_el in __flt_nums.iter() {\n" <> bindElNum <> "                if " <> predCode <> " { unsafe { *__flt_ptr.add(__flt_len) = __flt_el; } __flt_len += 1; }\n            }\n            unsafe { __flt_out.set_len(__flt_len); }\n            crate::mk_number_array(__flt_out)\n        }\n"
                  else "") <>
                  "        purust_core::IntItemsRef::Boxed(__flt_vals) => {\n            let mut __flt_out: std::vec::Vec<crate::UnknownType> = std::vec::Vec::with_capacity(__flt_vals.len());\n            for __flt_el in __flt_vals.iter() {\n" <> bindElBoxed <> "                if " <> predCode <> " { __flt_out.push(__flt_el.clone()); }\n            }\n            crate::mk_array(__flt_out)\n        }\n" <>
                  "        _ => {\n            let mut __flt_out: std::vec::Vec<crate::UnknownType> = std::vec::Vec::with_capacity(__flt_arr.array_len());\n            for __flt_el in __flt_arr.array_iter() {\n" <> bindElBoxed <> "                if " <> predCode <> " { __flt_out.push(__flt_el); }\n            }\n            crate::mk_array(__flt_out)\n        }\n    }\n}"
          in if isJust reuseContext.targetArrayPush then code else boxUnbox renames valueEnums globalClassFields currentMod appTy Any code
        Nothing -> "unimplemented!()"

    AnyAllArray { isAll, pred, arr } ->
      case extractDirectAbsParams 1 pred of
        Just (Tuple params body) ->
          let argTys = extractAllArgTypes (inferTypeExpr currentMod aritiesMap globalClassFields bound pred)
              elParam = fromMaybe "_" (Array.index params 0)
              elTy0 = fromMaybe Any (Array.index argTys 0)
              elTy = case unwrapType elTy0 of
                Any -> case unwrapType (inferTypeExpr currentMod aritiesMap globalClassFields bound arr) of
                  Array elemT -> case unwrapType elemT of
                    Record (Row _ Nothing) -> elemT
                    Int -> Int
                    Number -> Number
                    _ -> elTy0
                  _ -> elTy0
                _ -> elTy0
              loopBound = if elParam /= "_" then Map.insert elParam elTy bound else bound
              outerFree = Set.delete elParam (freeVariables body)
              loopAlive = Set.delete elParam (Set.union alive outerFree)
              arrCode = boxToWithAlive Any bound (Set.union alive outerFree) arr
              predReuse = shadowReuseVars [ elParam ] baseCtx
              predRaw = emitExpr renames valueEnums currentMod allZeroArity predReuse argLoop aritiesMap globalClassFields loopBound loopAlive false body
              predCode = boxUnbox renames valueEnums globalClassFields currentMod Boolean (inferTypeExpr currentMod aritiesMap globalClassFields loopBound body) predRaw
              initVal = if isAll then "true" else "false"
              stopCond = if isAll then "!(" <> predCode <> ")" else predCode
              stopVal = if isAll then "false" else "true"
              bindElInt = if elParam /= "_" then if unwrapType elTy == Int then "            let mut " <> elParam <> ": i64 = __aa_el;\n" else "            let mut " <> elParam <> " = " <> boxUnbox renames valueEnums globalClassFields currentMod elTy Any "crate::mk_int(__aa_el)" <> ";\n" else ""
              bindElNum = if elParam /= "_" then if unwrapType elTy == Number then "            let mut " <> elParam <> ": f64 = __aa_el;\n" else "            let mut " <> elParam <> " = " <> boxUnbox renames valueEnums globalClassFields currentMod elTy Any "crate::mk_number(__aa_el)" <> ";\n" else ""
              bindElRef = if elParam /= "_" then "            let mut " <> elParam <> " = " <> boxUnbox renames valueEnums globalClassFields currentMod elTy Any "__aa_el.clone()" <> ";\n" else ""
              bindElOwned = if elParam /= "_" then "            let mut " <> elParam <> " = " <> boxUnbox renames valueEnums globalClassFields currentMod elTy Any "__aa_el" <> ";\n" else ""
              code =
                "{\n    let __aa_arr = " <> arrCode <> ";\n    let mut __aa_res = " <> initVal <> ";\n    match purust_core::IntItemsRef::from(&__aa_arr) {\n" <>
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
        Nothing -> "unimplemented!()"

    _ -> "unimplemented!()"
