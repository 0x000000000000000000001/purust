-- | Record.Unsafe and Show-Record intrinsic call emission.
module Purust.CodeGen.Expr.RecordPrimEmit
  ( emitRecordIntrinsicCall
  ) where

import Prelude
import PureScript.Backend.Optimizer.Syntax (BackendAccessor(..), BackendSyntax(..))
import PureScript.Backend.Optimizer.Semantics (NeutralExpr(..))
import Purust.DataLayout (ValueEnums)
import Purust.Utf16 (rustStrLiteral)
import PureScript.Backend.Optimizer.CoreFn (ExprType(..), Literal(..), Prop(..))
import Data.String as String
import Data.Array as Array
import Data.Array.NonEmpty as NonEmptyArray
import Data.Tuple (Tuple(..))
import Data.Set as Set
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe)
import Purust.Analysis.RecordLayouts (RecordFieldKind(..), RecordRefFieldKind(..), fieldKindBoxExpr, lookupRecordFieldKind, lookupRecordRefFieldKind, refFieldBoxExpr)
import Purust.CodeGen.Types (EmitExprFn, LoopContext, ReuseContext)
import Purust.CodeGen.TypeRepr (boxUnbox, closedRecordStruct, codegenExprTypeWithValueEnums, directCallName, extractAllArgTypes, extractDirectAbsParams, extractShowRecordFields, freeVariables, localVarName, recordFieldIdent, sanitizeIdent, stripCodegenWrappers, unwrapType)
import Purust.CodeGen.Ir.Core (inferTypeExpr)
import Purust.CodeGen.Ir.Analysis (argLoopContext)

emitRecordIntrinsicCall ::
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
  NeutralExpr ->
  Array NeutralExpr ->
  Maybe String
emitRecordIntrinsicCall emitExpr renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound alive appTy fn args =
  let
    rbPrefix = if currentMod == "Record_Builder" then "crate::" else "Purs_Record_Builder::"
    ruPrefix = if currentMod == "Record_Unsafe_Union" then "crate::" else "Purs_Record_Unsafe_Union::"
    emitBoxed expectedTy argAlive expr =
      let actualTy = inferTypeExpr currentMod aritiesMap globalClassFields bound expr
          isScalarExpected = expectedTy == Int || expectedTy == Number || expectedTy == Boolean || expectedTy == Char
          useTyped = isScalarExpected && unwrapType actualTy == Any
          effExpr = if useTyped then NeutralExpr (Typed expectedTy expr) else expr
          raw = emitExpr renames valueEnums currentMod allZeroArity reuseContext (argLoopContext mbLoop) aritiesMap globalClassFields bound argAlive false effExpr
          effActualTy = if useTyped then expectedTy else actualTy
      in boxUnbox renames valueEnums globalClassFields currentMod expectedTy effActualTy raw
    litStr expr = case stripCodegenWrappers expr of
      NeutralExpr (Lit (LitString s)) -> Just s
      _ -> Nothing
    matchShowRecord = case stripCodegenWrappers fn, args of
      NeutralExpr (Accessor srApp (GetProp "show")), [ recExpr ]
        | NeutralExpr (App srFn srArgs) <- stripCodegenWrappers srApp
        , directCallName currentMod srFn == Just "Data_Show_showRecord"
        , [ _, _, fieldsDict ] <- NonEmptyArray.toArray srArgs ->
            map (\fs -> { fields: fs, recExpr }) (extractShowRecordFields currentMod fieldsDict)
      _, [ srApp, recExpr ]
        | directCallName currentMod fn == Just "Data_Show_show"
        , NeutralExpr (App srFn srArgs) <- stripCodegenWrappers srApp
        , directCallName currentMod srFn == Just "Data_Show_showRecord"
        , [ _, _, fieldsDict ] <- NonEmptyArray.toArray srArgs ->
            map (\fs -> { fields: fs, recExpr }) (extractShowRecordFields currentMod fieldsDict)
      _, _ -> Nothing
  in case matchShowRecord of
    Just { fields, recExpr } ->
      if Array.null fields then
        Just (boxUnbox renames valueEnums globalClassFields currentMod appTy String "purust_core::PursString::from_static(\"{}\")")
      else
        let dictVars = Array.foldl (\acc f -> Set.union acc (freeVariables f.showDict)) Set.empty fields
            estCap = Array.length fields * 16 + 4
            fmtShowVal f dictAlive = case directCallName currentMod f.showDict of
              Just "Data_Show_showInt" ->
                "purust_core::purust_show_int_into(&mut __sr_out, __sr_v.unwrap_int());"
              Just "Data_Show_showString" ->
                "purust_core::purust_show_string_into(&mut __sr_out, __sr_v.unwrap_string_ref());"
              Just "Data_Show_showBoolean" ->
                "purust_core::purust_show_bool_into(&mut __sr_out, __sr_v.unwrap_bool());"
              Just "Data_Show_showNumber" ->
                "purust_core::purust_show_number_into(&mut __sr_out, __sr_v.unwrap_number());"
              Just "Data_Show_showChar" ->
                "purust_core::purust_show_char_into(&mut __sr_out, __sr_v.unwrap_char());"
              _ ->
                let dictCode = emitExpr renames valueEnums currentMod allZeroArity reuseContext Nothing aritiesMap globalClassFields bound dictAlive false f.showDict
                    dictTy = inferTypeExpr currentMod aritiesMap globalClassFields bound f.showDict
                    dictTyStr = codegenExprTypeWithValueEnums valueEnums currentMod false dictTy
                in if dictTyStr == "crate::UnknownType" || dictTyStr == "purust_core::Value" then
                     "__sr_out.push_str(&(" <> dictCode <> ").get_show().call_func1(__sr_v.into_owned()).unwrap_string());"
                   else
                     "__sr_out.push_str(&((" <> dictCode <> ").show).invoke(__sr_v.into_owned()));"
            fmtFieldFromVar sideVar sideRecMb isDirectPtr f keyLit dictAlive =
              let fallback = "{ let __sr_v = " <> sideVar <> ".__purust_field_borrow(" <> keyLit <> ").expect(\"Missing record field\"); " <> fmtShowVal f dictAlive <> " }"
              in case sideRecMb of
                Just rec | not isDirectPtr, Set.member f.label rec.fieldSet ->
                  let fIdent = recordFieldIdent renames f.label
                      fastStmt = case lookupRecordFieldKind reuseContext.typedRecordLayouts rec.structName f.label, directCallName currentMod f.showDict of
                        Just FieldInt, Just "Data_Show_showInt" ->
                          "purust_core::purust_show_int_into(&mut __sr_out, (__rr." <> fIdent <> ") as i64);"
                        Just FieldBoolean, Just "Data_Show_showBoolean" ->
                          "purust_core::purust_show_bool_into(&mut __sr_out, __rr." <> fIdent <> ");"
                        Just FieldNumber, Just "Data_Show_showNumber" ->
                          "purust_core::purust_show_number_into(&mut __sr_out, __rr." <> fIdent <> ");"
                        Just FieldChar, Just "Data_Show_showChar" ->
                          "purust_core::purust_show_char_into(&mut __sr_out, __rr." <> fIdent <> ");"
                        Just fk, _ ->
                          "{ let __sr_v: std::borrow::Cow<'_, crate::UnknownType> = std::borrow::Cow::Owned(" <> fieldKindBoxExpr fk ("__rr." <> fIdent) <> "); " <> fmtShowVal f dictAlive <> " }"
                        Nothing, mbShowDict -> case lookupRecordRefFieldKind reuseContext.typedRecordLayouts rec.structName f.label, mbShowDict of
                          Just FieldString, Just "Data_Show_showString" ->
                            "purust_core::purust_show_string_into(&mut __sr_out, __rr." <> fIdent <> ".as_str());"
                          Just rk, _ ->
                            "{ let __sr_v: std::borrow::Cow<'_, crate::UnknownType> = std::borrow::Cow::Owned(" <> refFieldBoxExpr rk ("__rr." <> fIdent) <> "); " <> fmtShowVal f dictAlive <> " }"
                          Nothing, _ ->
                            "{ let __sr_v = std::borrow::Cow::Borrowed(__rr." <> fIdent <> ".as_ref().unwrap()); " <> fmtShowVal f dictAlive <> " }"
                  in "if let std::option::Option::Some(__rr) = purust_core::" <> rec.structName <> "::borrow_from_value(&" <> sideVar <> ") { " <> fastStmt <> " } else " <> fallback
                _ -> fallback
            peelUpdateSide e = case stripCodegenWrappers e of
              NeutralExpr (Update b ps) ->
                let inner = peelUpdateSide b
                    ovs = Array.foldl (\m (Prop k v) -> Map.insert k v m) inner.overrides ps
                in { base: inner.base, overrides: ovs }
              _ -> { base: e, overrides: Map.empty }
            virtualShowCode =
              let borrowSideVar varNm e argAlive = case localVarName e of
                    Just v | Just dr <- Map.lookup v reuseContext.directRecPtrVars ->
                      { bind: "", var: dr.ptrVar, isDirect: true }
                    Just v | codegenExprTypeWithValueEnums valueEnums currentMod false (inferTypeExpr currentMod aritiesMap globalClassFields bound e) == "crate::UnknownType"
                           , not (Map.member v reuseContext.unboxedVars)
                           , not (Map.member v reuseContext.unboxedRecStateVars) ->
                      { bind: "", var: v, isDirect: false }
                    _ ->
                      { bind: "    let " <> varNm <> " = " <> emitBoxed Any argAlive e <> ";\n", var: varNm, isDirect: false }
                  closedRowKeys e = case unwrapType (inferTypeExpr currentMod aritiesMap globalClassFields bound e) of
                    Record (Row ps Nothing) -> Just (Set.fromFoldable (map (\(Tuple k _) -> k) ps))
                    _ -> Nothing
                  closedRecOf e = closedRecordStruct reuseContext.typedRecordLayouts renames reuseContext.knownRecordShapes (inferTypeExpr currentMod aritiesMap globalClassFields bound e)
              in case stripCodegenWrappers recExpr of
                NeutralExpr (UncurriedApp uFn [ lExpr, rExpr ])
                  | directCallName currentMod uFn == Just "Record_Unsafe_Union_unsafeUnionFn" ->
                      let lSide = peelUpdateSide lExpr
                          rSide = peelUpdateSide rExpr
                          lKeysMb = closedRowKeys lSide.base
                          lRecMb = closedRecOf lSide.base
                          rRecMb = closedRecOf rSide.base
                          lOvArr = Map.toUnfoldable lSide.overrides :: Array (Tuple String NeutralExpr)
                          rOvArr = Map.toUnfoldable rSide.overrides :: Array (Tuple String NeutralExpr)
                          allOvs = map (\(Tuple k v) -> { side: "l", key: k, expr: v, var: "__sr_ov_l_" <> sanitizeIdent k }) lOvArr
                            <> map (\(Tuple k v) -> { side: "r", key: k, expr: v, var: "__sr_ov_r_" <> sanitizeIdent k }) rOvArr
                          allFrees = Set.unions [ alive, dictVars, freeVariables lSide.base, freeVariables rSide.base, Array.foldl (\s o -> Set.union s (freeVariables o.expr)) Set.empty allOvs ]
                          lInfo = borrowSideVar "__sr_bl" lSide.base allFrees
                          rInfo = borrowSideVar "__sr_br" rSide.base allFrees
                          lBind = lInfo.bind
                          lVar = lInfo.var
                          rBind = rInfo.bind
                          rVar = rInfo.var
                          ovBinds = String.joinWith "" (Array.mapWithIndex (\_ o ->
                            let oTy = inferTypeExpr currentMod aritiesMap globalClassFields bound o.expr
                                oRaw = emitExpr renames valueEnums currentMod allZeroArity reuseContext (argLoopContext mbLoop) aritiesMap globalClassFields bound allFrees false o.expr
                                oTyStr = codegenExprTypeWithValueEnums valueEnums currentMod true oTy
                            in "    let " <> o.var <> ": " <> oTyStr <> " = " <> oRaw <> ";\n"
                          ) allOvs)
                          ovMapL = Map.fromFoldable (map (\(Tuple k v) -> Tuple k { var: "__sr_ov_l_" <> sanitizeIdent k, ty: inferTypeExpr currentMod aritiesMap globalClassFields bound v }) lOvArr)
                          ovMapR = Map.fromFoldable (map (\(Tuple k v) -> Tuple k { var: "__sr_ov_r_" <> sanitizeIdent k, ty: inferTypeExpr currentMod aritiesMap globalClassFields bound v }) rOvArr)
                          fmtOv f ov dictAlive = case directCallName currentMod f.showDict of
                            Just "Data_Show_showInt" ->
                              "purust_core::purust_show_int_into(&mut __sr_out, " <> boxUnbox renames valueEnums globalClassFields currentMod Int ov.ty ov.var <> ");"
                            Just "Data_Show_showString" ->
                              "purust_core::purust_show_string_into(&mut __sr_out, (" <> boxUnbox renames valueEnums globalClassFields currentMod String ov.ty ov.var <> ").as_str());"
                            Just "Data_Show_showBoolean" ->
                              "purust_core::purust_show_bool_into(&mut __sr_out, " <> boxUnbox renames valueEnums globalClassFields currentMod Boolean ov.ty ov.var <> ");"
                            Just "Data_Show_showNumber" ->
                              "purust_core::purust_show_number_into(&mut __sr_out, " <> boxUnbox renames valueEnums globalClassFields currentMod Number ov.ty ov.var <> ");"
                            Just "Data_Show_showChar" ->
                              "purust_core::purust_show_char_into(&mut __sr_out, " <> boxUnbox renames valueEnums globalClassFields currentMod Char ov.ty ov.var <> ");"
                            _ ->
                              let dictCode = emitExpr renames valueEnums currentMod allZeroArity reuseContext Nothing aritiesMap globalClassFields bound dictAlive false f.showDict
                                  dictTy = inferTypeExpr currentMod aritiesMap globalClassFields bound f.showDict
                                  dictTyStr = codegenExprTypeWithValueEnums valueEnums currentMod false dictTy
                                  boxedV = boxUnbox renames valueEnums globalClassFields currentMod Any ov.ty (ov.var <> ".clone()")
                              in if dictTyStr == "crate::UnknownType" || dictTyStr == "purust_core::Value" then
                                   "__sr_out.push_str(&(" <> dictCode <> ").get_show().call_func1(" <> boxedV <> ").unwrap_string());"
                                 else
                                   "__sr_out.push_str(&((" <> dictCode <> ").show).invoke(" <> boxedV <> "));"
                          fStmts = Array.mapWithIndex (\i f ->
                            let sep = if i == 0 then "" else "    __sr_out.push_str(\", \");\n"
                                keyLit = rustStrLiteral f.label
                                prefixLit = rustStrLiteral (f.label <> ": ")
                                laterDictVars = Array.foldl (\acc g -> Set.union acc (freeVariables g.showDict)) Set.empty (Array.drop (i + 1) fields)
                                dictAlive = Set.union alive laterDictVars
                                inLeft = case lKeysMb of
                                  Just ks -> Just (Set.member f.label ks)
                                  Nothing -> Nothing
                                valStmt = case Map.lookup f.label ovMapL of
                                  Just ov -> fmtOv f ov dictAlive
                                  Nothing -> case inLeft, Map.lookup f.label ovMapR of
                                    Just false, Just ov -> fmtOv f ov dictAlive
                                    Just true, _ ->
                                      fmtFieldFromVar lVar lRecMb lInfo.isDirect f keyLit dictAlive
                                    Just false, Nothing ->
                                      fmtFieldFromVar rVar rRecMb rInfo.isDirect f keyLit dictAlive
                                    Nothing, Just ov ->
                                      "if let std::option::Option::Some(__sr_v) = " <> lVar <> ".__purust_field_borrow(" <> keyLit <> ") { " <> fmtShowVal f dictAlive <> " } else { " <> fmtOv f ov dictAlive <> " }"
                                    Nothing, Nothing ->
                                      "{ let __sr_v = " <> lVar <> ".__purust_field_borrow(" <> keyLit <> ").or_else(|| " <> rVar <> ".__purust_field_borrow(" <> keyLit <> ")).expect(\"Missing record field\"); " <> fmtShowVal f dictAlive <> " }"
                            in sep <> "    __sr_out.push_str(" <> prefixLit <> ");\n    " <> valStmt <> "\n"
                          ) fields
                      in Just $
                        "{\n" <> lBind <> rBind <> ovBinds <>
                        "    let mut __sr_out = String::with_capacity(" <> show estCap <> ");\n" <>
                        "    __sr_out.push_str(\"{ \");\n" <>
                        String.joinWith "" fStmts <>
                        "    __sr_out.push_str(\" }\");\n" <>
                        "    purust_core::PursString::from_std_string(__sr_out)\n}"
                _ -> Nothing
            recCode = emitBoxed Any (Set.union alive dictVars) recExpr
            recStructMb = closedRecordStruct reuseContext.typedRecordLayouts renames reuseContext.knownRecordShapes (inferTypeExpr currentMod aritiesMap globalClassFields bound recExpr)
            fieldStmts = Array.mapWithIndex (\i f ->
              let sep = if i == 0 then "" else "    __sr_out.push_str(\", \");\n"
                  keyLit = rustStrLiteral f.label
                  prefixLit = rustStrLiteral (f.label <> ": ")
                  laterDictVars = Array.foldl (\acc g -> Set.union acc (freeVariables g.showDict)) Set.empty (Array.drop (i + 1) fields)
                  dictAlive = Set.union alive laterDictVars
              in sep <>
                 "    __sr_out.push_str(" <> prefixLit <> ");\n" <>
                 "    " <> fmtFieldFromVar "__sr_rec" recStructMb false f keyLit dictAlive <> "\n"
            ) fields
            code = fromMaybe
              ( "{\n" <>
                "    let __sr_rec = " <> recCode <> ";\n" <>
                "    let mut __sr_out = String::with_capacity(" <> show estCap <> ");\n" <>
                "    __sr_out.push_str(\"{ \");\n" <>
                String.joinWith "" fieldStmts <>
                "    __sr_out.push_str(\" }\");\n" <>
                "    purust_core::PursString::from_std_string(__sr_out)\n}"
              ) virtualShowCode
        in Just (boxUnbox renames valueEnums globalClassFields currentMod appTy String code)
    Nothing -> case directCallName currentMod fn, args of
      Just "Record_Builder_unsafeInsert", [ kExpr, vExpr, recExpr ]
        | Just k <- litStr kExpr ->
            let vCode = emitBoxed Any (Set.union alive (freeVariables recExpr)) vExpr
                recCode = emitBoxed Any alive recExpr
                call = rbPrefix <> "Record_Builder_unsafeInsert_str(" <> rustStrLiteral k <> ", " <> vCode <> ", " <> recCode <> ")"
            in Just (boxUnbox renames valueEnums globalClassFields currentMod appTy Any call)
      Just "Record_Builder_unsafeDelete", [ kExpr, recExpr ]
        | Just k <- litStr kExpr ->
            let recCode = emitBoxed Any alive recExpr
                call = rbPrefix <> "Record_Builder_unsafeDelete_str(" <> rustStrLiteral k <> ", " <> recCode <> ")"
            in Just (boxUnbox renames valueEnums globalClassFields currentMod appTy Any call)
      Just "Record_Builder_unsafeRename", [ fromExpr, toExpr, recExpr ]
        | Just fromK <- litStr fromExpr, Just toK <- litStr toExpr ->
            let recCode = emitBoxed Any alive recExpr
                call = rbPrefix <> "Record_Builder_unsafeRename_str(" <> rustStrLiteral fromK <> ", " <> rustStrLiteral toK <> ", " <> recCode <> ")"
            in Just (boxUnbox renames valueEnums globalClassFields currentMod appTy Any call)
      Just "Record_Builder_unsafeModify", [ kExpr, fExpr, recExpr ]
        | Just k <- litStr kExpr
        , Just (Tuple [ p0 ] body) <- extractDirectAbsParams 1 fExpr ->
            let argTys = extractAllArgTypes (inferTypeExpr currentMod aritiesMap globalClassFields bound fExpr)
                p0Ty = fromMaybe Any (Array.index argTys 0)
                fBound = if p0 /= "_" then Map.insert p0 p0Ty bound else bound
                fFree = Set.delete p0 (freeVariables body)
                recCode = emitBoxed Any (Set.union alive fFree) recExpr
                bindP0 = if p0 /= "_" then "let mut " <> p0 <> " = " <> boxUnbox renames valueEnums globalClassFields currentMod p0Ty Any "__rm_v" <> "; " else "drop(__rm_v); "
                bodyCode = boxUnbox renames valueEnums globalClassFields currentMod Any (inferTypeExpr currentMod aritiesMap globalClassFields fBound body)
                  (emitExpr renames valueEnums currentMod allZeroArity reuseContext Nothing aritiesMap globalClassFields fBound alive false body)
                call = rbPrefix <> "Record_Builder_unsafeModify_inline(" <> rustStrLiteral k <> ", |__rm_v: crate::UnknownType| -> crate::UnknownType { " <> bindP0 <> bodyCode <> " }, " <> recCode <> ")"
            in Just (boxUnbox renames valueEnums globalClassFields currentMod appTy Any call)
      Just "Record_Unsafe_Union_unsafeUnionFn", [ firstExpr, secondExpr ] ->
        case stripCodegenWrappers firstExpr of
          NeutralExpr (Lit (LitRecord props)) ->
            let propCodes = Array.mapWithIndex (\i (Prop k v) ->
                  let restProps = Array.drop (i + 1) props
                      restVars = Array.foldl (\acc (Prop _ rv) -> Set.union acc (freeVariables rv)) (freeVariables secondExpr) restProps
                      vCode = emitBoxed Any (Set.union alive restVars) v
                  in { var: "__ru_v" <> show i, key: k, bind: "    let __ru_v" <> show i <> " = " <> vCode <> ";\n" }
                ) props
                secCode = emitBoxed Any alive secondExpr
                inserts = String.joinWith "" (map (\p -> "        __ru_fields.insert_static(" <> rustStrLiteral p.key <> ", " <> p.var <> ");\n") propCodes)
                code =
                  "{\n" <>
                  String.joinWith "" (map _.bind propCodes) <>
                  "    let mut __ru_rec = " <> secCode <> ";\n" <>
                  "    if matches!(__ru_rec, purust_core::Value::Thunk(_)) { __ru_rec = __ru_rec.resolve().clone(); }\n" <>
                  "    if let purust_core::Value::DynamicRecord(ref mut __ru_ptr) = __ru_rec {\n" <>
                  "        let __ru_fields = perceus_ptr::PerceusPtr::make_mut(__ru_ptr);\n" <>
                  inserts <>
                  "        __ru_rec\n" <>
                  "    } else {\n" <>
                  "        let mut __ru_fields = __ru_rec.__purust_record_fields().expect(\"Record.Unsafe.Union: expected record\");\n" <>
                  inserts <>
                  "        purust_core::Value::DynamicRecord(perceus_ptr::PerceusPtr::new(__ru_fields))\n" <>
                  "    }\n}"
            in Just (boxUnbox renames valueEnums globalClassFields currentMod appTy Any code)
          _ ->
            let firstCode = emitBoxed Any (Set.union alive (freeVariables secondExpr)) firstExpr
                secondCode = emitBoxed Any alive secondExpr
                call = ruPrefix <> "Record_Unsafe_Union_merge_now(" <> firstCode <> ", " <> secondCode <> ")"
            in Just (boxUnbox renames valueEnums globalClassFields currentMod appTy Any call)
      _, _ -> Nothing
