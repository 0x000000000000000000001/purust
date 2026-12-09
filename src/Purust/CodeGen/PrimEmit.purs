-- | Primitive, Foreign.Object, Record, String, Ord, Exception, and fused-Option emission.
module Purust.CodeGen.PrimEmit
  ( emitInlineCatchException
  , emitForeignObjectIntrinsicCall
  , emitRecordIntrinsicCall
  , emitStringAppendChain
  , tryEmitStackStrAppend
  , emitInlineOrdImplCall
  , emitFusedOptExpr
  , emitStringIntrinsicCall
  ) where

import Prelude
import PureScript.Backend.Optimizer.Syntax (BackendSyntax(..), BackendAccessor(..), BackendOperator(..), BackendOperator1(..), BackendOperator2(..), Pair(..), Level(..))
import PureScript.Backend.Optimizer.Syntax as Syn
import PureScript.Backend.Optimizer.Semantics (NeutralExpr(..))
import Purust.DataLayout (ValueEnums)
import Purust.Utf16 (rustStrLiteral)
import PureScript.Backend.Optimizer.CoreFn (ExprType(..), Ident(..), Literal(..), ModuleName(..), ProperName(..), Prop(..), Qualified(..))
import Data.String as String
import Data.Array as Array
import Data.Array.NonEmpty as NonEmptyArray
import Data.Traversable (traverse)
import Data.Newtype (unwrap)
import Data.Tuple (Tuple(..))
import Data.Set as Set
import Data.Map as Map
import Data.String.Pattern (Pattern(..), Replacement(..))
import Data.Maybe (Maybe(..), fromMaybe)
import Purust.CodeGen.Types (FlatMapKind(..), ReuseContext, LoopContext, FusedOptCall(..), EmitExprFn)
import Purust.CodeGen.TypeRepr (unwrapType, codegenExprTypeWithValueEnums, boxUnbox, extractAllArgTypes, extractFinalRetType, extractAbsParams, stripCodegenWrappers, directCallName, extractShowRecordFields, extractDirectAbsParams, classifyOrderingTag, localVarName, freeVariables, sanitizeIdent, strVarIsBorrowSafe)
import Purust.CodeGen.IrCore (inferTypeExpr, shadowReuseVars)
import Purust.CodeGen.IrAnalysis (argLoopContext, stripEffectLambda, extractFusedPeekBranch, evalEffectCode, matchFusedOptCall)
import Purust.CodeGen.ArrayAnalysis (mayThrowInTryWith, executesInEffectBlockWith)
import Purust.CodeGen.LoopAnalysis (isBorrowableLocal)
import Purust.CodeGen.AbsEmit (tryEmitAdaptedAbs)

emitInlineCatchException ::
  EmitExprFn ->
  Map.Map String String ->
  ValueEnums ->
  String ->
  Set.Set String ->
  ReuseContext ->
  Map.Map String ExprType ->
  Map.Map String (Array (Tuple String ExprType)) ->
  Map.Map String ExprType ->
  Set.Set String ->
  NeutralExpr ->
  Array NeutralExpr ->
  Maybe String
emitInlineCatchException emitExpr renames valueEnums currentMod allZeroArity reuseContext aritiesMap globalClassFields bound alive fn args =
  case directCallName currentMod fn, args of
    Just "Effect_Exception_catchException", [ handler, action ] ->
      let
        exnPrefix = if currentMod == "Effect_Exception" then "crate::" else "Purs_Effect_Exception::"
        execEff effBound effAlive effExpr =
          let realEff = stripEffectLambda effExpr
          in if executesInEffectBlockWith reuseContext currentMod realEff then
               emitExpr renames valueEnums currentMod allZeroArity reuseContext Nothing aritiesMap globalClassFields effBound effAlive true realEff
             else
               evalEffectCode (boxUnbox renames valueEnums globalClassFields currentMod Any
                 (inferTypeExpr currentMod aritiesMap globalClassFields effBound realEff)
                 (emitExpr renames valueEnums currentMod allZeroArity reuseContext Nothing aritiesMap globalClassFields effBound effAlive false realEff))
        actionAlive = Set.union alive (freeVariables handler)
        actionCode = execEff bound actionAlive action
      in case stripCodegenWrappers handler of
        NeutralExpr (Abs params inner)
          | [ Tuple mbId lvl ] <- NonEmptyArray.toArray params ->
              let errName = case mbId of
                    Just (Ident n) -> sanitizeIdent n
                    Nothing -> "lvl_" <> show (unwrap lvl)
                  innerReal = stripEffectLambda inner
                  innerVars = freeVariables innerReal
                  handlerBound = if errName == "_" then bound else Map.insert errName Any bound
                  bindErr =
                    if errName /= "_" && Set.member errName innerVars
                      then "let mut " <> errName <> ": crate::UnknownType = __purust_exn_err;\n        "
                      else "drop(__purust_exn_err);\n        "
                  handlerCode = execEff handlerBound alive innerReal
              in Just
                ( "match " <> exnPrefix <> "purust_exception_try_fast(|| { " <> actionCode <> " }) {\n" <>
                  "    std::result::Result::Ok(__purust_exn_ok) => __purust_exn_ok,\n" <>
                  "    std::result::Result::Err(__purust_exn_err) => {\n        " <> bindErr <> handlerCode <> "\n    }\n}"
                )
        _ ->
          let handlerAlive = Set.union alive (freeVariables action)
              handlerRaw = emitExpr renames valueEnums currentMod allZeroArity reuseContext Nothing aritiesMap globalClassFields bound handlerAlive false handler
              handlerCode = boxUnbox renames valueEnums globalClassFields currentMod (Func [ Any ] Any) (inferTypeExpr currentMod aritiesMap globalClassFields bound handler) handlerRaw
          in Just
            ( "{\n    let __purust_exn_handler = " <> handlerCode <> ";\n" <>
              "    match " <> exnPrefix <> "purust_exception_try_fast(|| { " <> actionCode <> " }) {\n" <>
              "        std::result::Result::Ok(__purust_exn_ok) => __purust_exn_ok,\n" <>
              "        std::result::Result::Err(__purust_exn_err) => " <> evalEffectCode "(__purust_exn_handler)(__purust_exn_err)" <> ",\n" <>
              "    }\n}"
            )
    Just "Effect_Exception_try", [ action ]
      | Map.member "Data_Either_Right" aritiesMap && Map.member "Data_Either_Left" aritiesMap ->
        let
          exnPrefix = if currentMod == "Effect_Exception" then "crate::" else "Purs_Effect_Exception::"
          eitherPrefix = if currentMod == "Data_Either" then "crate::" else "Purs_Data_Either::"
          realAction = stripEffectLambda action
          actionCode =
            if executesInEffectBlockWith reuseContext currentMod realAction then
              emitExpr renames valueEnums currentMod allZeroArity reuseContext Nothing aritiesMap globalClassFields bound alive true realAction
            else
              evalEffectCode (boxUnbox renames valueEnums globalClassFields currentMod Any
                (inferTypeExpr currentMod aritiesMap globalClassFields bound realAction)
                (emitExpr renames valueEnums currentMod allZeroArity reuseContext Nothing aritiesMap globalClassFields bound alive false realAction))
        in if not (mayThrowInTryWith reuseContext currentMod realAction) then
             Just ("purust_core::Value::ClassShared(std::rc::Rc::new(" <> eitherPrefix <> "Either::Right(" <> actionCode <> ")))")
           else
             Just
               ( "match " <> exnPrefix <> "purust_exception_try_fast(|| { " <> actionCode <> " }) {\n" <>
                 "    std::result::Result::Ok(__purust_exn_ok) => purust_core::Value::ClassShared(std::rc::Rc::new(" <> eitherPrefix <> "Either::Right(__purust_exn_ok))),\n" <>
                 "    std::result::Result::Err(__purust_exn_err) => purust_core::Value::ClassShared(std::rc::Rc::new(" <> eitherPrefix <> "Either::Left(__purust_exn_err))),\n" <>
                 "}"
               )
    _, _ -> Nothing

emitForeignObjectIntrinsicCall ::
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
emitForeignObjectIntrinsicCall emitExpr renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound alive appTy fn args =
  let
    objPrefix = if currentMod == "Foreign_Object" then "crate::" else "Purs_Foreign_Object::"
    objTypeName = objPrefix <> "Object"
    objTy = ADT "Object" [ "Foreign", "Object", "Object" ] []
    objRustRepr = codegenExprTypeWithValueEnums valueEnums currentMod false objTy
    emitBoxed expectedTy argAlive expr =
      let actualTy = inferTypeExpr currentMod aritiesMap globalClassFields bound expr
          isScalarExpected = expectedTy == Int || expectedTy == Number || expectedTy == Boolean || expectedTy == Char
          useTyped = isScalarExpected && unwrapType actualTy == Any
          effExpr = if useTyped then NeutralExpr (Typed expectedTy expr) else expr
          raw = emitExpr renames valueEnums currentMod allZeroArity reuseContext (argLoopContext mbLoop) aritiesMap globalClassFields bound argAlive false effExpr
          effActualTy = if useTyped then expectedTy else actualTy
      in boxUnbox renames valueEnums globalClassFields currentMod expectedTy effActualTy raw
    emitBorrowedObj argAlive expr = case localVarName expr of
      Just nm ->
        let lRepr = codegenExprTypeWithValueEnums valueEnums currentMod false (fromMaybe Any (Map.lookup nm bound))
        in if lRepr == objRustRepr then Tuple "" (nm <> ".as_ref()")
           else if lRepr == "crate::UnknownType" then Tuple "" ("(" <> nm <> ").unwrap_class::<std::rc::Rc<" <> objTypeName <> ">>()")
           else Tuple ("let __fo_obj = " <> emitBoxed objTy argAlive expr <> "; ") "__fo_obj.as_ref()"
      Nothing -> Tuple ("let __fo_obj = " <> emitBoxed objTy argAlive expr <> "; ") "__fo_obj.as_ref()"
    unboxValRef ty refExpr = case unwrapType ty of
      Int -> "(" <> refExpr <> ").unwrap_int()"
      Number -> "(" <> refExpr <> ").unwrap_number()"
      Boolean -> "(" <> refExpr <> ").unwrap_bool()"
      Char -> "(" <> refExpr <> ").unwrap_char()"
      _ -> boxUnbox renames valueEnums globalClassFields currentMod ty Any ("(" <> refExpr <> ").clone()")
    emitArgs argExprs expectedTys =
      let argsFree = map freeVariables argExprs
      in Array.mapWithIndex (\i arg ->
        let subsequent = Array.drop (i + 1) argsFree
            aliveForArg = Set.union alive (Array.foldl Set.union Set.empty subsequent)
        in emitBoxed (fromMaybe Any (Array.index expectedTys i)) aliveForArg arg
      ) argExprs
    emitCall target argExprs expectedTys retTy =
      let argCodes = emitArgs argExprs expectedTys
      in Just (boxUnbox renames valueEnums globalClassFields currentMod appTy retTy (objPrefix <> target <> "(" <> String.joinWith ", " argCodes <> ")"))
    emitBorrowedStrKey argAlive expr = case stripCodegenWrappers expr of
      NeutralExpr (Lit (LitString s)) -> Tuple "" (rustStrLiteral s)
      _ -> case localVarName expr of
        Just nm | Set.member nm reuseContext.borrowedStrVars -> Tuple "" nm
        Just nm | map unwrapType (Map.lookup nm bound) == Just String -> Tuple "" (nm <> ".as_str()")
        _ -> Tuple ("let __fo_k = " <> emitBoxed String argAlive expr <> "; ") "__fo_k.as_str()"
  in case directCallName currentMod fn, args of
    Just "Foreign_Object_size", [ obj ]
      | Just nm <- localVarName obj, Map.lookup nm reuseContext.flatMapVars == Just FlatForeignObject ->
          Just (boxUnbox renames valueEnums globalClassFields currentMod appTy Int ("(" <> nm <> ".0.len() as i64)"))
    Just "Foreign_Object_isEmpty", [ obj ]
      | Just nm <- localVarName obj, Map.lookup nm reuseContext.flatMapVars == Just FlatForeignObject ->
          Just (boxUnbox renames valueEnums globalClassFields currentMod appTy Boolean ("(" <> nm <> ".0.is_empty())"))
    Just "Foreign_Object_insert", [ k, v, obj ] ->
      emitCall "Foreign_Object_insert_fast" [ k, v, obj ] [ String, Any, objTy ] objTy
    Just "Foreign_Object_delete", [ k, obj ] ->
      emitCall "Foreign_Object_delete_fast" [ k, obj ] [ String, objTy ] objTy
    Just "Foreign_Object_lookup", [ k, obj ]
      | ADT "Maybe" [ "Data", "Maybe", "Maybe" ] _ <- unwrapType appTy ->
          let maybePrefix = if currentMod == "Data_Maybe" then "crate::" else "Purs_Data_Maybe::"
          in case localVarName obj of
            Just nm | Map.lookup nm reuseContext.flatMapVars == Just FlatForeignObject ->
              let Tuple kBind kRef = emitBorrowedStrKey alive k
              in Just ("{ " <> kBind <> "match " <> nm <> ".1.get(" <> kRef <> ") { std::option::Option::Some(&__i) => std::rc::Rc::new(" <> maybePrefix <> "Maybe::Just(" <> nm <> ".0[__i].1.clone())), std::option::Option::None => std::rc::Rc::new(" <> maybePrefix <> "Maybe::Nothing) } }")
            _ ->
              let argCodes = emitArgs [ k, obj ] [ String, objTy ]
              in Just ("match " <> objPrefix <> "Foreign_Object_lookup_opt(" <> String.joinWith ", " argCodes <> ") { std::option::Option::Some(__v) => std::rc::Rc::new(" <> maybePrefix <> "Maybe::Just(__v)), std::option::Option::None => std::rc::Rc::new(" <> maybePrefix <> "Maybe::Nothing) }")
    Just "Foreign_Object_member", [ k, obj ] ->
      case localVarName obj of
        Just nm | Map.lookup nm reuseContext.flatMapVars == Just FlatForeignObject ->
          let Tuple kBind kRef = emitBorrowedStrKey alive k
          in Just (boxUnbox renames valueEnums globalClassFields currentMod appTy Boolean ("{ " <> kBind <> nm <> ".1.contains_key(" <> kRef <> ") }"))
        _ -> emitCall "Foreign_Object_member_fast" [ k, obj ] [ String, objTy ] Boolean
    Just "Foreign_Object_union", [ left, right ] ->
      emitCall "Foreign_Object_union_fast" [ left, right ] [ objTy, objTy ] objTy
    Just "Foreign_Object_unionWith", [ combine, left, right ] ->
      emitCall "Foreign_Object_unionWith_fast" [ combine, left, right ] [ Func [ Any, Any ] Any, objTy, objTy ] objTy
    Just "Foreign_Object_fromFoldable", [ foldDict, arr ]
      | directCallName currentMod foldDict == Just "Data_Foldable_foldableArray"
      , Map.member "Data_Tuple_Tuple" aritiesMap ->
          let arrCode = emitBoxed Any alive arr
              tupleRust = if currentMod == "Data_Tuple" then "crate::Tuple" else "Purs_Data_Tuple::Tuple"
              call = "{ let __fo_arr = " <> arrCode <> "; " <>
                "let __fo_fields = if let std::option::Option::Some(__fo_slice) = __fo_arr.boxed_array_slice_now() { " <>
                "let mut __f = purust_core::RecordFields::with_capacity_indexed(__fo_slice.len()); " <>
                "for __el in __fo_slice { let " <> tupleRust <> "::Tuple(ref __k, ref __v) = *__el.unwrap_class::<" <> tupleRust <> ">(); __f.insert_str(__k.unwrap_string_ref(), __v.clone()); } __f " <>
                "} else { " <>
                "let mut __f = purust_core::RecordFields::with_capacity_indexed(__fo_arr.array_len()); " <>
                "for __el in __fo_arr.array_iter() { let " <> tupleRust <> "::Tuple(ref __k, ref __v) = *__el.unwrap_class::<" <> tupleRust <> ">(); __f.insert_str(__k.unwrap_string_ref(), __v.clone()); } __f " <>
                "}; std::rc::Rc::new(" <> objTypeName <> "::from_fields(__fo_fields)) }"
          in Just (boxUnbox renames valueEnums globalClassFields currentMod appTy objTy call)
    Just "Foreign_Object__fmapObject", [ obj, cb ] ->
      case extractDirectAbsParams 1 cb of
        Just (Tuple [ vP ] mBody) ->
          let Tuple oBind oRef = emitBorrowedObj (Set.union alive (freeVariables cb)) obj
              cbArgTys = extractAllArgTypes (inferTypeExpr currentMod aritiesMap globalClassFields bound cb)
              vTy = fromMaybe Any (Array.index cbArgTys 0)
              vIsAnyRef = vP /= "_" && codegenExprTypeWithValueEnums valueEnums currentMod false vTy == "crate::UnknownType"
              mBound = if vP /= "_" then Map.insert vP vTy bound else bound
              mReuse0 = if vP /= "_" then shadowReuseVars [ vP ] reuseContext else reuseContext
              mReuse = if vIsAnyRef then mReuse0 { borrowedRefValVars = Set.insert vP mReuse0.borrowedRefValVars } else mReuse0
              outerFree = Set.delete vP (freeVariables mBody)
              mAlive = Set.delete vP (Set.union alive outerFree)
              bindV =
                if vP == "_" then ""
                else if vIsAnyRef then "let " <> vP <> ": &crate::UnknownType = __fo_v; "
                else "let mut " <> vP <> " = " <> unboxValRef vTy "__fo_v" <> "; "
              bodyRaw = emitExpr renames valueEnums currentMod allZeroArity mReuse Nothing aritiesMap globalClassFields mBound mAlive false mBody
              bodyTy = inferTypeExpr currentMod aritiesMap globalClassFields mBound mBody
              bodyCode = boxUnbox renames valueEnums globalClassFields currentMod Any bodyTy bodyRaw
              call = "{ " <> oBind <> "std::rc::Rc::new(" <> oRef <> ".map_entries(|_fo_k, __fo_v| -> crate::UnknownType { " <> bindV <> bodyCode <> " })) }"
          in Just (boxUnbox renames valueEnums globalClassFields currentMod appTy objTy call)
        _ ->
          emitCall "Foreign_Object_map_fast" [ cb, obj ] [ Func [ Any ] Any, objTy ] objTy
    Just "Foreign_Object_filterWithKey", [ pred, obj ] ->
      let extractFusedMap e = case stripCodegenWrappers e of
            NeutralExpr (UncurriedApp mFn [ innerObj, mapCb ])
              | directCallName currentMod mFn == Just "Foreign_Object__fmapObject"
              , Just (Tuple [ mP ] mBody) <- extractDirectAbsParams 1 mapCb ->
                  Just { innerObj, mapCb, mP, mBody }
            NeutralExpr (App mFn mArgs)
              | directCallName currentMod mFn == Just "Foreign_Object__fmapObject"
              , [ innerObj, mapCb ] <- NonEmptyArray.toArray mArgs
              , Just (Tuple [ mP ] mBody) <- extractDirectAbsParams 1 mapCb ->
                  Just { innerObj, mapCb, mP, mBody }
            _ -> Nothing
      in case extractDirectAbsParams 2 pred of
        Just (Tuple [ kP, vP ] pBody) ->
          case extractFusedMap obj of
            Just fm ->
              let Tuple oBind oRef = emitBorrowedObj (Set.unions [ alive, freeVariables pred, freeVariables fm.mapCb ]) fm.innerObj
                  mArgTys = extractAllArgTypes (inferTypeExpr currentMod aritiesMap globalClassFields bound fm.mapCb)
                  mVTy = fromMaybe Any (Array.index mArgTys 0)
                  mVIsAnyRef = fm.mP /= "_" && codegenExprTypeWithValueEnums valueEnums currentMod false mVTy == "crate::UnknownType"
                  mBound = if fm.mP /= "_" then Map.insert fm.mP mVTy bound else bound
                  mReuse0 = if fm.mP /= "_" then shadowReuseVars [ fm.mP ] reuseContext else reuseContext
                  mReuse = if mVIsAnyRef then mReuse0 { borrowedRefValVars = Set.insert fm.mP mReuse0.borrowedRefValVars } else mReuse0
                  mOuterFree = Set.delete fm.mP (freeVariables fm.mBody)
                  mAlive = Set.delete fm.mP (Set.unions [ alive, freeVariables pred, mOuterFree ])
                  bindM =
                    if fm.mP == "_" then ""
                    else if mVIsAnyRef then "let " <> fm.mP <> ": &crate::UnknownType = __fo_v; "
                    else "let mut " <> fm.mP <> " = " <> unboxValRef mVTy "__fo_v" <> "; "
                  mBodyRaw = emitExpr renames valueEnums currentMod allZeroArity mReuse Nothing aritiesMap globalClassFields mBound mAlive false fm.mBody
                  mBodyTy = inferTypeExpr currentMod aritiesMap globalClassFields mBound fm.mBody
                  mBodyUnw = unwrapType mBodyTy
                  mIsCopyScalar = mBodyUnw == Int || mBodyUnw == Number || mBodyUnw == Boolean || mBodyUnw == Char
                  mappedRustTy = if mIsCopyScalar then codegenExprTypeWithValueEnums valueEnums currentMod false mBodyTy else "crate::UnknownType"
                  mappedInit = if mIsCopyScalar then mBodyRaw else boxUnbox renames valueEnums globalClassFields currentMod Any mBodyTy mBodyRaw
                  pArgTys = extractAllArgTypes (inferTypeExpr currentMod aritiesMap globalClassFields bound pred)
                  vTy = fromMaybe Any (Array.index pArgTys 1)
                  pBodyFvs = freeVariables pBody
                  kUsed = kP /= "_" && Set.member kP pBodyFvs
                  vUsed = vP /= "_" && Set.member vP pBodyFvs
                  vIsAnyRef = not mIsCopyScalar && vUsed && codegenExprTypeWithValueEnums valueEnums currentMod false vTy == "crate::UnknownType"
                  b0 = if kUsed then Map.insert kP String bound else bound
                  pBound = if vUsed then Map.insert vP vTy b0 else b0
                  pReuse0 = shadowReuseVars (Array.filter (_ /= "_") [ kP, vP ]) reuseContext
                  pReuse = if vIsAnyRef then pReuse0 { borrowedRefValVars = Set.insert vP pReuse0.borrowedRefValVars } else pReuse0
                  pOuterFree = Set.delete vP (Set.delete kP pBodyFvs)
                  pAlive = Set.delete vP (Set.delete kP (Set.union alive pOuterFree))
                  bindK = if kUsed then "let mut " <> kP <> ": String = __fo_k.to_string(); " else ""
                  bindV =
                    if not vUsed then ""
                    else if mIsCopyScalar then
                      "let mut " <> vP <> " = " <> boxUnbox renames valueEnums globalClassFields currentMod vTy mBodyTy "__fo_mapped" <> "; "
                    else if vIsAnyRef then
                      "let " <> vP <> ": &crate::UnknownType = &__fo_mapped; "
                    else
                      "let mut " <> vP <> " = " <> unboxValRef vTy "(&__fo_mapped)" <> "; "
                  pBodyRaw = emitExpr renames valueEnums currentMod allZeroArity pReuse Nothing aritiesMap globalClassFields pBound pAlive false pBody
                  pBodyTy = inferTypeExpr currentMod aritiesMap globalClassFields pBound pBody
                  pBodyCode = boxUnbox renames valueEnums globalClassFields currentMod Boolean pBodyTy pBodyRaw
                  someVal = if mIsCopyScalar then boxUnbox renames valueEnums globalClassFields currentMod Any mBodyTy "__fo_mapped" else "__fo_mapped"
                  call = "{ " <> oBind <> "std::rc::Rc::new(" <> oRef <> ".filter_map_entries(|__fo_k, __fo_v| -> std::option::Option<crate::UnknownType> { let __fo_mapped: " <> mappedRustTy <> " = { " <> bindM <> mappedInit <> " }; " <> bindK <> bindV <> "if " <> pBodyCode <> " { std::option::Option::Some(" <> someVal <> ") } else { std::option::Option::None } })) }"
              in Just (boxUnbox renames valueEnums globalClassFields currentMod appTy objTy call)
            Nothing ->
              let Tuple oBind oRef = emitBorrowedObj (Set.union alive (freeVariables pred)) obj
                  pArgTys = extractAllArgTypes (inferTypeExpr currentMod aritiesMap globalClassFields bound pred)
                  vTy = fromMaybe Any (Array.index pArgTys 1)
                  bodyFvs = freeVariables pBody
                  kUsed = kP /= "_" && Set.member kP bodyFvs
                  b0 = if kUsed then Map.insert kP String bound else bound
                  pBound = if vP /= "_" then Map.insert vP vTy b0 else b0
                  outerFree = Set.delete vP (Set.delete kP bodyFvs)
                  pAlive = Set.delete vP (Set.delete kP (Set.union alive outerFree))
                  bindK = if kUsed then "let mut " <> kP <> ": String = __fo_k.to_string(); " else ""
                  bindV = if vP == "_" then "" else "let mut " <> vP <> " = " <> unboxValRef vTy "__fo_v" <> "; "
                  bodyRaw = emitExpr renames valueEnums currentMod allZeroArity reuseContext Nothing aritiesMap globalClassFields pBound pAlive false pBody
                  bodyTy = inferTypeExpr currentMod aritiesMap globalClassFields pBound pBody
                  bodyCode = boxUnbox renames valueEnums globalClassFields currentMod Boolean bodyTy bodyRaw
                  call = "{ " <> oBind <> "std::rc::Rc::new(" <> oRef <> ".filter_entries(|__fo_k, __fo_v| -> bool { " <> bindK <> bindV <> bodyCode <> " })) }"
              in Just (boxUnbox renames valueEnums globalClassFields currentMod appTy objTy call)
        _ ->
          emitCall "Foreign_Object_filterWithKey_fast" [ pred, obj ] [ Func [ String, Any ] Boolean, objTy ] objTy
    Just "Foreign_Object_filter", [ pred, obj ] ->
      let extractFusedMap e = case stripCodegenWrappers e of
            NeutralExpr (UncurriedApp mFn [ innerObj, mapCb ])
              | directCallName currentMod mFn == Just "Foreign_Object__fmapObject"
              , Just (Tuple [ mP ] mBody) <- extractDirectAbsParams 1 mapCb ->
                  Just { innerObj, mapCb, mP, mBody }
            NeutralExpr (App mFn mArgs)
              | directCallName currentMod mFn == Just "Foreign_Object__fmapObject"
              , [ innerObj, mapCb ] <- NonEmptyArray.toArray mArgs
              , Just (Tuple [ mP ] mBody) <- extractDirectAbsParams 1 mapCb ->
                  Just { innerObj, mapCb, mP, mBody }
            _ -> Nothing
      in case extractDirectAbsParams 1 pred of
        Just (Tuple [ vP ] pBody) ->
          case extractFusedMap obj of
            Just fm ->
              let Tuple oBind oRef = emitBorrowedObj (Set.unions [ alive, freeVariables pred, freeVariables fm.mapCb ]) fm.innerObj
                  mArgTys = extractAllArgTypes (inferTypeExpr currentMod aritiesMap globalClassFields bound fm.mapCb)
                  mVTy = fromMaybe Any (Array.index mArgTys 0)
                  mVIsAnyRef = fm.mP /= "_" && codegenExprTypeWithValueEnums valueEnums currentMod false mVTy == "crate::UnknownType"
                  mBound = if fm.mP /= "_" then Map.insert fm.mP mVTy bound else bound
                  mReuse0 = if fm.mP /= "_" then shadowReuseVars [ fm.mP ] reuseContext else reuseContext
                  mReuse = if mVIsAnyRef then mReuse0 { borrowedRefValVars = Set.insert fm.mP mReuse0.borrowedRefValVars } else mReuse0
                  mOuterFree = Set.delete fm.mP (freeVariables fm.mBody)
                  mAlive = Set.delete fm.mP (Set.unions [ alive, freeVariables pred, mOuterFree ])
                  bindM =
                    if fm.mP == "_" then ""
                    else if mVIsAnyRef then "let " <> fm.mP <> ": &crate::UnknownType = __fo_v; "
                    else "let mut " <> fm.mP <> " = " <> unboxValRef mVTy "__fo_v" <> "; "
                  mBodyRaw = emitExpr renames valueEnums currentMod allZeroArity mReuse Nothing aritiesMap globalClassFields mBound mAlive false fm.mBody
                  mBodyTy = inferTypeExpr currentMod aritiesMap globalClassFields mBound fm.mBody
                  mBodyUnw = unwrapType mBodyTy
                  mIsCopyScalar = mBodyUnw == Int || mBodyUnw == Number || mBodyUnw == Boolean || mBodyUnw == Char
                  mappedRustTy = if mIsCopyScalar then codegenExprTypeWithValueEnums valueEnums currentMod false mBodyTy else "crate::UnknownType"
                  mappedInit = if mIsCopyScalar then mBodyRaw else boxUnbox renames valueEnums globalClassFields currentMod Any mBodyTy mBodyRaw
                  pArgTys = extractAllArgTypes (inferTypeExpr currentMod aritiesMap globalClassFields bound pred)
                  vTy = fromMaybe Any (Array.index pArgTys 0)
                  pBodyFvs = freeVariables pBody
                  vUsed = vP /= "_" && Set.member vP pBodyFvs
                  vIsAnyRef = not mIsCopyScalar && vUsed && codegenExprTypeWithValueEnums valueEnums currentMod false vTy == "crate::UnknownType"
                  pBound = if vUsed then Map.insert vP vTy bound else bound
                  pReuse0 = if vP /= "_" then shadowReuseVars [ vP ] reuseContext else reuseContext
                  pReuse = if vIsAnyRef then pReuse0 { borrowedRefValVars = Set.insert vP pReuse0.borrowedRefValVars } else pReuse0
                  pOuterFree = Set.delete vP pBodyFvs
                  pAlive = Set.delete vP (Set.union alive pOuterFree)
                  bindV =
                    if not vUsed then ""
                    else if mIsCopyScalar then
                      "let mut " <> vP <> " = " <> boxUnbox renames valueEnums globalClassFields currentMod vTy mBodyTy "__fo_mapped" <> "; "
                    else if vIsAnyRef then
                      "let " <> vP <> ": &crate::UnknownType = &__fo_mapped; "
                    else
                      "let mut " <> vP <> " = " <> unboxValRef vTy "(&__fo_mapped)" <> "; "
                  pBodyRaw = emitExpr renames valueEnums currentMod allZeroArity pReuse Nothing aritiesMap globalClassFields pBound pAlive false pBody
                  pBodyTy = inferTypeExpr currentMod aritiesMap globalClassFields pBound pBody
                  pBodyCode = boxUnbox renames valueEnums globalClassFields currentMod Boolean pBodyTy pBodyRaw
                  someVal = if mIsCopyScalar then boxUnbox renames valueEnums globalClassFields currentMod Any mBodyTy "__fo_mapped" else "__fo_mapped"
                  call = "{ " <> oBind <> "std::rc::Rc::new(" <> oRef <> ".filter_map_entries(|_fo_k, __fo_v| -> std::option::Option<crate::UnknownType> { let __fo_mapped: " <> mappedRustTy <> " = { " <> bindM <> mappedInit <> " }; " <> bindV <> "if " <> pBodyCode <> " { std::option::Option::Some(" <> someVal <> ") } else { std::option::Option::None } })) }"
              in Just (boxUnbox renames valueEnums globalClassFields currentMod appTy objTy call)
            Nothing ->
              let Tuple oBind oRef = emitBorrowedObj (Set.union alive (freeVariables pred)) obj
                  pArgTys = extractAllArgTypes (inferTypeExpr currentMod aritiesMap globalClassFields bound pred)
                  vTy = fromMaybe Any (Array.index pArgTys 0)
                  pBound = if vP /= "_" then Map.insert vP vTy bound else bound
                  outerFree = Set.delete vP (freeVariables pBody)
                  pAlive = Set.delete vP (Set.union alive outerFree)
                  bindV = if vP == "_" then "" else "let mut " <> vP <> " = " <> unboxValRef vTy "__fo_v" <> "; "
                  bodyRaw = emitExpr renames valueEnums currentMod allZeroArity reuseContext Nothing aritiesMap globalClassFields pBound pAlive false pBody
                  bodyTy = inferTypeExpr currentMod aritiesMap globalClassFields pBound pBody
                  bodyCode = boxUnbox renames valueEnums globalClassFields currentMod Boolean bodyTy bodyRaw
                  call = "{ " <> oBind <> "std::rc::Rc::new(" <> oRef <> ".filter_entries(|_fo_k, __fo_v| -> bool { " <> bindV <> bodyCode <> " })) }"
              in Just (boxUnbox renames valueEnums globalClassFields currentMod appTy objTy call)
        _ ->
          emitCall "Foreign_Object_filter_fast" [ pred, obj ] [ Func [ Any ] Boolean, objTy ] objTy
    Just "Foreign_Object_fold", [ cb, initVal, obj ] ->
      case extractDirectAbsParams 3 cb of
        Just (Tuple [ accP, kP, vP ] fBody) ->
          let cbArgTys = extractAllArgTypes (inferTypeExpr currentMod aritiesMap globalClassFields bound cb)
              accTy = fromMaybe Any (Array.index cbArgTys 0)
              vTy = fromMaybe Any (Array.index cbArgTys 2)
              accTyStr = codegenExprTypeWithValueEnums valueEnums currentMod true accTy
              initCode = emitBoxed accTy (Set.union alive (Set.union (freeVariables cb) (freeVariables obj))) initVal
              Tuple oBind oRef = emitBorrowedObj (Set.union alive (freeVariables cb)) obj
              bodyFvs = freeVariables fBody
              kUsed = kP /= "_" && Set.member kP bodyFvs
              b0 = if accP /= "_" then Map.insert accP accTy bound else bound
              b1 = if kUsed then Map.insert kP String b0 else b0
              fBound = if vP /= "_" then Map.insert vP vTy b1 else b1
              outerFree = Set.delete vP (Set.delete kP (Set.delete accP bodyFvs))
              fAlive = Set.delete vP (Set.delete kP (Set.delete accP (Set.union alive outerFree)))
              accPat = if accP == "_" then "_fo_acc" else "mut " <> accP
              bindK = if kUsed then "let mut " <> kP <> ": String = __fo_k.to_string(); " else ""
              bindV = if vP == "_" then "" else "let mut " <> vP <> " = " <> unboxValRef vTy "__fo_v" <> "; "
              bodyRaw = emitExpr renames valueEnums currentMod allZeroArity reuseContext Nothing aritiesMap globalClassFields fBound fAlive false fBody
              bodyTy = inferTypeExpr currentMod aritiesMap globalClassFields fBound fBody
              bodyCode = boxUnbox renames valueEnums globalClassFields currentMod accTy bodyTy bodyRaw
              call = case localVarName obj of
                Just nm | Map.lookup nm reuseContext.flatMapVars == Just FlatForeignObject ->
                  "{ let mut __fo_acc: " <> accTyStr <> " = " <> initCode <> "; " <>
                  "let mut __fo_step = |" <> accPat <> ": " <> accTyStr <> ", __fo_k: &str, __fo_v: &crate::UnknownType| -> " <> accTyStr <> " { " <> bindK <> bindV <> bodyCode <> " }; " <>
                  "if !" <> nm <> ".2 { for &(__fo_k, __fo_v) in " <> nm <> ".0.iter() { __fo_acc = __fo_step(__fo_acc, __fo_k, __fo_v); } } " <>
                  "else { " <>
                  "let mut __fo_ai: std::vec::Vec<(u32, &str, &crate::UnknownType)> = std::vec::Vec::new(); " <>
                  "let mut __fo_other: std::vec::Vec<(&str, &crate::UnknownType)> = std::vec::Vec::new(); " <>
                  "for &(__fo_k, __fo_v) in " <> nm <> ".0.iter() { " <>
                  "if let std::option::Option::Some(__idx) = __fo_k.parse::<u32>().ok().filter(|__n| *__n != u32::MAX && __n.to_string() == __fo_k) { __fo_ai.push((__idx, __fo_k, __fo_v)); } else { __fo_other.push((__fo_k, __fo_v)); } } " <>
                  "__fo_ai.sort_unstable_by_key(|__e| __e.0); " <>
                  "for (_, __fo_k, __fo_v) in __fo_ai { __fo_acc = __fo_step(__fo_acc, __fo_k, __fo_v); } " <>
                  "for (__fo_k, __fo_v) in __fo_other { __fo_acc = __fo_step(__fo_acc, __fo_k, __fo_v); } } __fo_acc }"
                _ ->
                  "{ let __fo_init: " <> accTyStr <> " = " <> initCode <> "; " <> oBind <> oRef <> ".fold_entries(__fo_init, |" <> accPat <> ": " <> accTyStr <> ", __fo_k, __fo_v| -> " <> accTyStr <> " { " <> bindK <> bindV <> bodyCode <> " }) }"
          in Just (boxUnbox renames valueEnums globalClassFields currentMod appTy accTy call)
        _ ->
          emitCall "Foreign_Object_fold_fast" [ cb, initVal, obj ] [ Func [ Any, String, Any ] Any, Any, objTy ] Any
    _, _ -> Nothing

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
        Just (boxUnbox renames valueEnums globalClassFields currentMod appTy String "String::from(\"{}\")")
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
            peelUpdateSide e = case stripCodegenWrappers e of
              NeutralExpr (Update b ps) ->
                let inner = peelUpdateSide b
                    ovs = Array.foldl (\m (Prop k v) -> Map.insert k v m) inner.overrides ps
                in { base: inner.base, overrides: ovs }
              _ -> { base: e, overrides: Map.empty }
            virtualShowCode =
              let borrowSideVar varNm e argAlive = case localVarName e of
                    Just v | codegenExprTypeWithValueEnums valueEnums currentMod false (inferTypeExpr currentMod aritiesMap globalClassFields bound e) == "crate::UnknownType" ->
                      Tuple "" v
                    _ ->
                      Tuple ("    let " <> varNm <> " = " <> emitBoxed Any argAlive e <> ";\n") varNm
                  closedRowKeys e = case unwrapType (inferTypeExpr currentMod aritiesMap globalClassFields bound e) of
                    Record (Row ps Nothing) -> Just (Set.fromFoldable (map (\(Tuple k _) -> k) ps))
                    _ -> Nothing
              in case stripCodegenWrappers recExpr of
                NeutralExpr (UncurriedApp uFn [ lExpr, rExpr ])
                  | directCallName currentMod uFn == Just "Record_Unsafe_Union_unsafeUnionFn" ->
                      let lSide = peelUpdateSide lExpr
                          rSide = peelUpdateSide rExpr
                          lKeysMb = closedRowKeys lSide.base
                          lOvArr = Map.toUnfoldable lSide.overrides :: Array (Tuple String NeutralExpr)
                          rOvArr = Map.toUnfoldable rSide.overrides :: Array (Tuple String NeutralExpr)
                          allOvs = map (\(Tuple k v) -> { side: "l", key: k, expr: v, var: "__sr_ov_l_" <> sanitizeIdent k }) lOvArr
                            <> map (\(Tuple k v) -> { side: "r", key: k, expr: v, var: "__sr_ov_r_" <> sanitizeIdent k }) rOvArr
                          allFrees = Set.unions [ alive, dictVars, freeVariables lSide.base, freeVariables rSide.base, Array.foldl (\s o -> Set.union s (freeVariables o.expr)) Set.empty allOvs ]
                          Tuple lBind lVar = borrowSideVar "__sr_bl" lSide.base allFrees
                          Tuple rBind rVar = borrowSideVar "__sr_br" rSide.base allFrees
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
                                      "{ let __sr_v = " <> lVar <> ".__purust_borrow_field(" <> keyLit <> ").expect(\"Missing record field\"); " <> fmtShowVal f dictAlive <> " }"
                                    Just false, Nothing ->
                                      "{ let __sr_v = " <> rVar <> ".__purust_borrow_field(" <> keyLit <> ").expect(\"Missing record field\"); " <> fmtShowVal f dictAlive <> " }"
                                    Nothing, Just ov ->
                                      "if let std::option::Option::Some(__sr_v) = " <> lVar <> ".__purust_borrow_field(" <> keyLit <> ") { " <> fmtShowVal f dictAlive <> " } else { " <> fmtOv f ov dictAlive <> " }"
                                    Nothing, Nothing ->
                                      "{ let __sr_v = " <> lVar <> ".__purust_borrow_field(" <> keyLit <> ").or_else(|| " <> rVar <> ".__purust_borrow_field(" <> keyLit <> ")).expect(\"Missing record field\"); " <> fmtShowVal f dictAlive <> " }"
                            in sep <> "    __sr_out.push_str(" <> prefixLit <> ");\n    " <> valStmt <> "\n"
                          ) fields
                      in Just $
                        "{\n" <> lBind <> rBind <> ovBinds <>
                        "    let mut __sr_out = String::with_capacity(" <> show estCap <> ");\n" <>
                        "    __sr_out.push_str(\"{ \");\n" <>
                        String.joinWith "" fStmts <>
                        "    __sr_out.push_str(\" }\");\n" <>
                        "    __sr_out\n}"
                _ -> Nothing
            recCode = emitBoxed Any (Set.union alive dictVars) recExpr
            fieldStmts = Array.mapWithIndex (\i f ->
              let sep = if i == 0 then "" else "    __sr_out.push_str(\", \");\n"
                  keyLit = rustStrLiteral f.label
                  prefixLit = rustStrLiteral (f.label <> ": ")
                  laterDictVars = Array.foldl (\acc g -> Set.union acc (freeVariables g.showDict)) Set.empty (Array.drop (i + 1) fields)
                  dictAlive = Set.union alive laterDictVars
                  fmtVal = fmtShowVal f dictAlive
              in sep <>
                 "    __sr_out.push_str(" <> prefixLit <> ");\n" <>
                 "    { let __sr_v = __sr_rec.__purust_borrow_field(" <> keyLit <> ").expect(\"Missing record field\"); " <> fmtVal <> " }\n"
            ) fields
            code = fromMaybe
              ( "{\n" <>
                "    let __sr_rec = " <> recCode <> ";\n" <>
                "    let mut __sr_out = String::with_capacity(" <> show estCap <> ");\n" <>
                "    __sr_out.push_str(\"{ \");\n" <>
                String.joinWith "" fieldStmts <>
                "    __sr_out.push_str(\" }\");\n" <>
                "    __sr_out\n}"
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

emitStringAppendChain ::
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
  NeutralExpr ->
  NeutralExpr ->
  String
emitStringAppendChain emitExpr renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound alive lhs rhs =
  let
    flatten e = case stripCodegenWrappers e of
      NeutralExpr (PrimOp (Op2 OpStringAppend x y)) -> flatten x <> flatten y
      NeutralExpr (Lit (LitString "")) -> []
      _ -> [ e ]
    parts = flatten lhs <> flatten rhs
  in case parts of
    [] -> "String::new()"
    [ single ] ->
      let raw = emitExpr renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound alive false single
      in boxUnbox renames valueEnums globalClassFields currentMod String (inferTypeExpr currentMod aritiesMap globalClassFields bound single) raw
    _ ->
      let
        partsFree = map freeVariables parts
        matchShowCall e = case stripCodegenWrappers e of
          NeutralExpr (App f as) -> case directCallName currentMod f, NonEmptyArray.toArray as of
            Just "Data_Show_showIntImpl", [ a ] -> Just { kind: "int", arg: a }
            Just "Data_Show_showNumberImpl", [ a ] -> Just { kind: "num", arg: a }
            Just "Data_Show_showCharImpl", [ a ] -> Just { kind: "char", arg: a }
            Just "Data_Show_showStringImpl", [ a ] -> Just { kind: "str", arg: a }
            Just "Data_String_CodeUnits_singleton", [ a ] -> Just { kind: "raw_char", arg: a }
            _, _ -> Nothing
          _ -> Nothing
        matchLitStrBranch e = case stripCodegenWrappers e of
          NeutralExpr (Branch pairs def) ->
            let extractLit arm = case stripCodegenWrappers arm of
                  NeutralExpr (Lit (LitString s)) -> Just s
                  _ -> Nothing
            in do
              pLits <- traverse (\(Pair c b) -> map (Tuple c) (extractLit b)) pairs
              dLit <- extractLit def
              pure { pairs: pLits, def: dLit }
          _ -> Nothing
        matchCtorStrField sArg = case stripCodegenWrappers sArg of
          NeutralExpr (Accessor base (GetCtorField (Qualified mbMod _) _ (ProperName tyNameStr) (Ident ctorName) _ fieldIdx))
            | Just bNm <- localVarName base
            , Just bTy <- Map.lookup bNm bound ->
                let modName = case mbMod of
                      Just (ModuleName mn) -> String.replaceAll (Pattern ".") (Replacement "_") mn
                      Nothing -> currentMod
                    enumName = if modName == currentMod then "crate::" <> sanitizeIdent tyNameStr else "Purs_" <> modName <> "::" <> sanitizeIdent tyNameStr
                    cName = sanitizeIdent ctorName
                    ctorFqn = modName <> "_" <> cName
                    fieldTy = case Map.lookup ctorFqn aritiesMap of
                      Just cTy -> fromMaybe Any (Array.index (extractAllArgTypes cTy) fieldIdx)
                      Nothing -> Any
                    fieldRepr = codegenExprTypeWithValueEnums valueEnums currentMod false fieldTy
                    bRepr = codegenExprTypeWithValueEnums valueEnums currentMod false bTy
                    isRc = bRepr == ("std::rc::Rc<" <> enumName <> ">")
                    isBorrowed = Set.member bNm reuseContext.borrowedAdtVars
                    fExpr = if fieldRepr == "String" then "__f.as_str()"
                            else if fieldRepr == "crate::UnknownType" || fieldRepr == "purust_core::Value" then "__f.unwrap_string_ref()"
                            else ""
                in if fExpr /= "" && (isRc || isBorrowed) then
                     let matchArgs = String.joinWith ", " (map (\idx -> if idx == fieldIdx then "ref __f" else "_") (Array.range 0 fieldIdx)) <> ", .."
                         baseRef = if isBorrowed then bNm else "(" <> bNm <> ").as_ref()"
                     in Just { baseVar: bNm, borrowExpr: "{ match " <> baseRef <> " { " <> enumName <> "::" <> cName <> "(" <> matchArgs <> ") => " <> fExpr <> ", _ => unreachable!() } }" }
                   else Nothing
          _ -> Nothing
        -- Variables borrowed directly in `pushes` must stay alive through all `decls`.
        pushBorrowVars = Array.foldl (\acc p -> case matchShowCall p of
          Just { kind: "str", arg } -> case localVarName arg of
            Just nm -> Set.insert nm acc
            Nothing -> case matchCtorStrField arg of
              Just cf -> Set.insert cf.baseVar acc
              Nothing -> acc
          _ -> case localVarName p of
            Just nm | Set.member nm reuseContext.borrowedStrVars || map unwrapType (Map.lookup nm bound) == Just String -> Set.insert nm acc
            _ -> acc
        ) Set.empty parts
        aliveBase = Set.union alive pushBorrowVars
        partInfos = Array.mapWithIndex (\i p ->
          let subsequent = Array.drop (i + 1) partsFree
              subVars = Array.foldl Set.union Set.empty subsequent
              aliveForP = Set.union aliveBase subVars
              varName = "__sp_" <> show i
          in case stripCodegenWrappers p of
            NeutralExpr (Lit (LitString s)) ->
              let lit = rustStrLiteral s
              in { decl: "", cap: lit <> ".len()", push: "    __sb.push_str(" <> lit <> ");\n" }
            _ -> case matchShowCall p of
              Just { kind: "int", arg } ->
                let raw = emitExpr renames valueEnums currentMod allZeroArity reuseContext (argLoopContext mbLoop) aritiesMap globalClassFields bound aliveForP false arg
                    ty = inferTypeExpr currentMod aritiesMap globalClassFields bound arg
                    valCode = boxUnbox renames valueEnums globalClassFields currentMod Int ty raw
                in { decl: "    let " <> varName <> ": i64 = " <> valCode <> ";\n"
                   , cap: "12"
                   , push: "    purust_core::purust_show_int_into(&mut __sb, " <> varName <> ");\n"
                   }
              Just { kind: "num", arg } ->
                let raw = emitExpr renames valueEnums currentMod allZeroArity reuseContext (argLoopContext mbLoop) aritiesMap globalClassFields bound aliveForP false arg
                    ty = inferTypeExpr currentMod aritiesMap globalClassFields bound arg
                    valCode = boxUnbox renames valueEnums globalClassFields currentMod Number ty raw
                in { decl: "    let " <> varName <> ": f64 = " <> valCode <> ";\n"
                   , cap: "24"
                   , push: "    purust_core::purust_show_number_into(&mut __sb, " <> varName <> ");\n"
                   }
              Just { kind: "char", arg } ->
                let raw = emitExpr renames valueEnums currentMod allZeroArity reuseContext (argLoopContext mbLoop) aritiesMap globalClassFields bound aliveForP false arg
                    ty = inferTypeExpr currentMod aritiesMap globalClassFields bound arg
                    valCode = boxUnbox renames valueEnums globalClassFields currentMod Char ty raw
                in { decl: "    let " <> varName <> ": char = " <> valCode <> ";\n"
                   , cap: "6"
                   , push: "    purust_core::purust_show_char_into(&mut __sb, " <> varName <> ");\n"
                   }
              Just { kind: "raw_char", arg } ->
                let raw = emitExpr renames valueEnums currentMod allZeroArity reuseContext (argLoopContext mbLoop) aritiesMap globalClassFields bound aliveForP false arg
                    ty = inferTypeExpr currentMod aritiesMap globalClassFields bound arg
                    valCode = boxUnbox renames valueEnums globalClassFields currentMod Char ty raw
                in { decl: "    let " <> varName <> ": char = " <> valCode <> ";\n"
                   , cap: "4"
                   , push: "    __sb.push(" <> varName <> ");\n"
                   }
              Just { kind: "str", arg } ->
                case stripCodegenWrappers arg of
                  NeutralExpr (Lit (LitString s)) ->
                    let lit = rustStrLiteral s
                    in { decl: "", cap: "(" <> lit <> ".len() + 2)", push: "    purust_core::purust_show_string_into(&mut __sb, " <> lit <> ");\n" }
                  _ -> case localVarName arg of
                    Just nm | Set.member nm reuseContext.borrowedStrVars ->
                      { decl: "", cap: "(" <> nm <> ".len() + 2)", push: "    purust_core::purust_show_string_into(&mut __sb, " <> nm <> ");\n" }
                    Just nm | map unwrapType (Map.lookup nm bound) == Just String ->
                      { decl: "", cap: "(" <> nm <> ".len() + 2)", push: "    purust_core::purust_show_string_into(&mut __sb, " <> nm <> ".as_str());\n" }
                    Just nm | map unwrapType (Map.lookup nm bound) == Just Any ->
                      { decl: "", cap: "(" <> nm <> ".unwrap_string_ref().len() + 2)", push: "    purust_core::purust_show_string_into(&mut __sb, " <> nm <> ".unwrap_string_ref());\n" }
                    _ -> case matchCtorStrField arg of
                      Just cf ->
                        { decl: "    let " <> varName <> ": &str = " <> cf.borrowExpr <> ";\n"
                        , cap: "(" <> varName <> ".len() + 2)"
                        , push: "    purust_core::purust_show_string_into(&mut __sb, " <> varName <> ");\n"
                        }
                      Nothing ->
                        let raw = emitExpr renames valueEnums currentMod allZeroArity reuseContext (argLoopContext mbLoop) aritiesMap globalClassFields bound aliveForP false arg
                            ty = inferTypeExpr currentMod aritiesMap globalClassFields bound arg
                            strCode = boxUnbox renames valueEnums globalClassFields currentMod String ty raw
                        in { decl: "    let " <> varName <> ": String = " <> strCode <> ";\n"
                           , cap: "(" <> varName <> ".len() + 2)"
                           , push: "    purust_core::purust_show_string_into(&mut __sb, " <> varName <> ".as_str());\n"
                           }
              _ -> case matchLitStrBranch p of
                Just br ->
                  let conds = map (\(Tuple c s) ->
                        let cRaw = emitExpr renames valueEnums currentMod allZeroArity reuseContext (argLoopContext mbLoop) aritiesMap globalClassFields bound aliveForP false c
                            cTy = inferTypeExpr currentMod aritiesMap globalClassFields bound c
                            cBool = boxUnbox renames valueEnums globalClassFields currentMod Boolean cTy cRaw
                        in "if " <> cBool <> " { " <> rustStrLiteral s <> " }") (NonEmptyArray.toArray br.pairs)
                      brExpr = String.joinWith " else " conds <> " else { " <> rustStrLiteral br.def <> " }"
                  in { decl: "    let " <> varName <> ": &str = " <> brExpr <> ";\n"
                     , cap: varName <> ".len()"
                     , push: "    __sb.push_str(" <> varName <> ");\n"
                     }
                Nothing -> case localVarName p of
                  Just nm | Set.member nm reuseContext.borrowedStrVars ->
                    { decl: "", cap: nm <> ".len()", push: "    __sb.push_str(" <> nm <> ");\n" }
                  Just nm | map unwrapType (Map.lookup nm bound) == Just String ->
                    { decl: "", cap: nm <> ".len()", push: "    __sb.push_str(" <> nm <> ".as_str());\n" }
                  _ ->
                    let pTy = inferTypeExpr currentMod aritiesMap globalClassFields bound p
                        raw = emitExpr renames valueEnums currentMod allZeroArity reuseContext (argLoopContext mbLoop) aritiesMap globalClassFields bound aliveForP false p
                        strCode = boxUnbox renames valueEnums globalClassFields currentMod String pTy raw
                    in { decl: "    let " <> varName <> ": String = " <> strCode <> ";\n"
                       , cap: varName <> ".len()"
                       , push: "    __sb.push_str(" <> varName <> ".as_str());\n"
                       }
        ) parts
        inPlaceOwner = case Array.uncons parts of
          Just { head: p0, tail: restParts }
            | Just v0 <- localVarName p0
            , map unwrapType (Map.lookup v0 bound) == Just String
            , not (Set.member v0 reuseContext.borrowedStrVars)
            , not (Set.member v0 reuseContext.stackStrVars)
            , not (Set.member v0 alive)
            , not (Array.any (\rp -> Set.member v0 (freeVariables rp)) restParts) -> Just v0
          _ -> Nothing
        decls = case inPlaceOwner of
          Just _ -> String.joinWith "" (map _.decl (Array.drop 1 partInfos))
          Nothing -> String.joinWith "" (map _.decl partInfos)
        capSum = String.joinWith " + " (map _.cap partInfos)
        pushes = case inPlaceOwner of
          Just _ -> String.joinWith "" (map _.push (Array.drop 1 partInfos))
          Nothing -> String.joinWith "" (map _.push partInfos)
      in case inPlaceOwner of
        Just v0 -> "{\n" <> decls <> "    let mut __sb: String = " <> v0 <> ";\n" <> pushes <> "    __sb\n}"
        Nothing -> "{\n" <> decls <> "    let mut __sb = String::with_capacity(" <> capSum <> ");\n" <> pushes <> "    __sb\n}"

tryEmitStackStrAppend ::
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
  NeutralExpr ->
  Maybe String
tryEmitStackStrAppend emitExpr renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound alive valExpr =
  case stripCodegenWrappers valExpr of
    NeutralExpr (PrimOp (Op2 OpStringAppend lhs rhs)) ->
      let
        flatten e = case stripCodegenWrappers e of
          NeutralExpr (PrimOp (Op2 OpStringAppend x y)) -> flatten x <> flatten y
          NeutralExpr (Lit (LitString "")) -> []
          _ -> [ e ]
        parts = flatten lhs <> flatten rhs
        hasInPlaceOwner = case Array.uncons parts of
          Just { head: p0, tail: restParts }
            | Just v0 <- localVarName p0
            , map unwrapType (Map.lookup v0 bound) == Just String
            , not (Set.member v0 reuseContext.borrowedStrVars)
            , not (Set.member v0 reuseContext.stackStrVars)
            , not (Set.member v0 alive)
            , not (Array.any (\rp -> Set.member v0 (freeVariables rp)) restParts) -> true
          _ -> false
      in if Array.length parts < 2 || hasInPlaceOwner then Nothing
         else
           let
             partsFree = map freeVariables parts
             matchRawChar e = case stripCodegenWrappers e of
               NeutralExpr (App f as) -> case directCallName currentMod f, NonEmptyArray.toArray as of
                 Just "Data_String_CodeUnits_singleton", [ a ] -> Just a
                 _, _ -> Nothing
               _ -> Nothing
             pushBorrowVars = Array.foldl (\acc p -> case localVarName p of
               Just nm | Set.member nm reuseContext.borrowedStrVars || Set.member nm reuseContext.stackStrVars || map unwrapType (Map.lookup nm bound) == Just String -> Set.insert nm acc
               _ -> acc) Set.empty parts
             aliveBase = Set.union alive pushBorrowVars
             partInfos = Array.mapWithIndex (\i p ->
               let subsequent = Array.drop (i + 1) partsFree
                   subVars = Array.foldl Set.union Set.empty subsequent
                   aliveForP = Set.union aliveBase subVars
                   varName = "__sp_" <> show i
               in case stripCodegenWrappers p of
                 NeutralExpr (Lit (LitString s)) ->
                   { decl: "", push: "    __sb.push_str(" <> rustStrLiteral s <> ");\n" }
                 _ -> case matchRawChar p of
                   Just arg ->
                     let raw = emitExpr renames valueEnums currentMod allZeroArity reuseContext (argLoopContext mbLoop) aritiesMap globalClassFields bound aliveForP false arg
                         ty = inferTypeExpr currentMod aritiesMap globalClassFields bound arg
                         valCode = boxUnbox renames valueEnums globalClassFields currentMod Char ty raw
                     in { decl: "    let " <> varName <> ": char = " <> valCode <> ";\n"
                        , push: "    __sb.push(" <> varName <> ");\n"
                        }
                   Nothing -> case localVarName p of
                     Just nm | Set.member nm reuseContext.borrowedStrVars ->
                       { decl: "", push: "    __sb.push_str(" <> nm <> ");\n" }
                     Just nm | Set.member nm reuseContext.stackStrVars || map unwrapType (Map.lookup nm bound) == Just String ->
                       { decl: "", push: "    __sb.push_str(" <> nm <> ".as_str());\n" }
                     _ ->
                       let pTy = inferTypeExpr currentMod aritiesMap globalClassFields bound p
                           raw = emitExpr renames valueEnums currentMod allZeroArity reuseContext (argLoopContext mbLoop) aritiesMap globalClassFields bound aliveForP false p
                           strCode = boxUnbox renames valueEnums globalClassFields currentMod String pTy raw
                       in { decl: "    let " <> varName <> ": String = " <> strCode <> ";\n"
                          , push: "    __sb.push_str(" <> varName <> ".as_str());\n"
                          }
             ) parts
             decls = String.joinWith "" (map _.decl partInfos)
             pushes = String.joinWith "" (map _.push partInfos)
           in Just ("{\n" <> decls <> "    let mut __sb = purust_core::StackStr::<64>::new();\n" <> pushes <> "    __sb\n}")
    _ -> Nothing

emitInlineOrdImplCall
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
  -> ExprType
  -> NeutralExpr
  -> Array NeutralExpr
  -> Maybe String
emitInlineOrdImplCall emitExpr renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound alive appTy fn argsArr =
  let
    ordPrefix = if currentMod == "Data_Ordering" then "crate::" else "Purs_Data_Ordering::"
    ordAdt = ADT "Ordering" [ "Data", "Ordering", "Ordering" ] []
    ordTyStr = ordPrefix <> "Ordering"
    tagCtor tag = ordPrefix <> "Ordering::" <> tag
    emitBoxed expectedTy argAlive expr =
      let actualTy = inferTypeExpr currentMod aritiesMap globalClassFields bound expr
          isScalarExpected = expectedTy == Int || expectedTy == Number || expectedTy == Boolean || expectedTy == Char
          useTyped = isScalarExpected && unwrapType actualTy == Any
          effExpr = if useTyped then NeutralExpr (Typed expectedTy expr) else expr
          raw = emitExpr renames valueEnums currentMod allZeroArity reuseContext (argLoopContext mbLoop) aritiesMap globalClassFields bound argAlive false effExpr
          effActualTy = if useTyped then expectedTy else actualTy
      in boxUnbox renames valueEnums globalClassFields currentMod expectedTy effActualTy raw
    -- Borrow a `&str` without cloning `String` for literals, live locals, or ctor field reads!
    emitStrRefBinding tagPrefix argAlive expr =
      let actualTy = inferTypeExpr currentMod aritiesMap globalClassFields bound expr
          clean = stripCodegenWrappers expr
      in case clean of
        NeutralExpr (Lit (LitString s)) ->
          Tuple "" (rustStrLiteral s)
        NeutralExpr (Local (Just (Ident n)) _) ->
          let nSan = sanitizeIdent n
              localTy = fromMaybe actualTy (Map.lookup nSan bound)
          in if Set.member nSan reuseContext.borrowedStrVars then Tuple "" nSan
             else if unwrapType localTy == String then Tuple "" (nSan <> ".as_str()")
             else Tuple "" (nSan <> ".unwrap_string_ref()")
        NeutralExpr (Accessor base (GetCtorField (Qualified mbMod _) _ (ProperName tyNameStr) (Ident ctorName) _ fieldIdx)) ->
          let modName = case mbMod of
                Just (ModuleName mn) -> String.replaceAll (Pattern ".") (Replacement "_") mn
                Nothing -> currentMod
              enumName = if modName == currentMod then "crate::" <> sanitizeIdent tyNameStr else "Purs_" <> modName <> "::" <> sanitizeIdent tyNameStr
              cName = sanitizeIdent ctorName
              matchArgs = String.joinWith ", " (map (\i -> if i == fieldIdx then "ref __f" else "_") (Array.range 0 fieldIdx)) <> ", .."
              expectedBaseTy = ADT tyNameStr [ modName, tyNameStr ] []
              ctorFqn = modName <> "_" <> cName
              declaredFieldTy = case Map.lookup ctorFqn aritiesMap of
                Just ctorTy -> fromMaybe Any (Array.index (extractAllArgTypes ctorTy) fieldIdx)
                Nothing -> Any
              baseVar = "__ord_b_" <> tagPrefix
              fieldBorrow = if unwrapType declaredFieldTy == String then "__f.as_str()" else "__f.unwrap_string_ref()"
          in case localVarName base of
               Just bNm | Set.member bNm reuseContext.borrowedAdtVars ->
                 Tuple "" ("{ match " <> bNm <> " { " <> enumName <> "::" <> cName <> "(" <> matchArgs <> ") => " <> fieldBorrow <> ", _ => unreachable!() } }")
               _ ->
                 let baseCode = emitBoxed expectedBaseTy argAlive base
                 in Tuple ("let " <> baseVar <> " = " <> baseCode <> "; ")
                          ("{ match (" <> baseVar <> ").as_ref() { " <> enumName <> "::" <> cName <> "(" <> matchArgs <> ") => " <> fieldBorrow <> ", _ => unreachable!() } }")
        _ ->
          let tmpVar = "__ord_s_" <> tagPrefix
          in if unwrapType actualTy == String then
               Tuple ("let " <> tmpVar <> " = " <> emitBoxed String argAlive expr <> "; ") (tmpVar <> ".as_str()")
             else
               Tuple ("let " <> tmpVar <> " = " <> emitBoxed Any argAlive expr <> "; ") (tmpVar <> ".unwrap_string_ref()")
  in case directCallName currentMod fn, argsArr of
    -- Partial 3-arg comparators: zero-alloc Func2::Static!
    Just "Data_Ord_ordIntImpl", [ lt, eq, gt ]
      | Just tLt <- classifyOrderingTag lt, Just tEq <- classifyOrderingTag eq, Just tGt <- classifyOrderingTag gt ->
          let staticFn = "purust_core::Func2::Static(|_a0: i64, _a1: i64| -> " <> ordTyStr <> " { match _a0.cmp(&_a1) { std::cmp::Ordering::Less => " <> tagCtor tLt <> ", std::cmp::Ordering::Equal => " <> tagCtor tEq <> ", std::cmp::Ordering::Greater => " <> tagCtor tGt <> " } } as fn(i64, i64) -> " <> ordTyStr <> ")"
          in Just (boxUnbox renames valueEnums globalClassFields currentMod appTy (Func [ Int, Int ] ordAdt) staticFn)
    Just "Data_Ord_ordStringImpl", [ lt, eq, gt ]
      | Just tLt <- classifyOrderingTag lt, Just tEq <- classifyOrderingTag eq, Just tGt <- classifyOrderingTag gt ->
          let staticFn = "purust_core::Func2::Static(|_a0: String, _a1: String| -> " <> ordTyStr <> " { match _a0.as_str().cmp(_a1.as_str()) { std::cmp::Ordering::Less => " <> tagCtor tLt <> ", std::cmp::Ordering::Equal => " <> tagCtor tEq <> ", std::cmp::Ordering::Greater => " <> tagCtor tGt <> " } } as fn(String, String) -> " <> ordTyStr <> ")"
          in Just (boxUnbox renames valueEnums globalClassFields currentMod appTy (Func [ String, String ] ordAdt) staticFn)
    Just "Data_Ord_ordNumberImpl", [ lt, eq, gt ]
      | Just tLt <- classifyOrderingTag lt, Just tEq <- classifyOrderingTag eq, Just tGt <- classifyOrderingTag gt ->
          let staticFn = "purust_core::Func2::Static(|_a0: f64, _a1: f64| -> " <> ordTyStr <> " { if _a0 < _a1 { " <> tagCtor tLt <> " } else if _a0 > _a1 { " <> tagCtor tGt <> " } else { " <> tagCtor tEq <> " } } as fn(f64, f64) -> " <> ordTyStr <> ")"
          in Just (boxUnbox renames valueEnums globalClassFields currentMod appTy (Func [ Number, Number ] ordAdt) staticFn)
    -- Saturated 5-arg comparators: direct inline zero-clone comparison!
    Just "Data_Ord_ordIntImpl", [ lt, eq, gt, a, b ]
      | Just tLt <- classifyOrderingTag lt, Just tEq <- classifyOrderingTag eq, Just tGt <- classifyOrderingTag gt ->
          let aCode = emitBoxed Int (Set.union alive (freeVariables b)) a
              bCode = emitBoxed Int alive b
              cmpCode = "match (" <> aCode <> ").cmp(&(" <> bCode <> ")) { std::cmp::Ordering::Less => " <> tagCtor tLt <> ", std::cmp::Ordering::Equal => " <> tagCtor tEq <> ", std::cmp::Ordering::Greater => " <> tagCtor tGt <> " }"
          in Just (boxUnbox renames valueEnums globalClassFields currentMod appTy ordAdt cmpCode)
    Just "Data_Ord_ordStringImpl", [ lt, eq, gt, a, b ]
      | Just tLt <- classifyOrderingTag lt, Just tEq <- classifyOrderingTag eq, Just tGt <- classifyOrderingTag gt ->
          let Tuple bindA refA = emitStrRefBinding "a" (Set.union alive (freeVariables b)) a
              Tuple bindB refB = emitStrRefBinding "b" alive b
              cmpCode = "{ " <> bindA <> bindB <> "match (" <> refA <> ").cmp(" <> refB <> ") { std::cmp::Ordering::Less => " <> tagCtor tLt <> ", std::cmp::Ordering::Equal => " <> tagCtor tEq <> ", std::cmp::Ordering::Greater => " <> tagCtor tGt <> " } }"
          in Just (boxUnbox renames valueEnums globalClassFields currentMod appTy ordAdt cmpCode)
    _, _ -> Nothing

emitFusedOptExpr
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
  -> FusedOptCall
  -> Tuple String String
emitFusedOptExpr emitExpr renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound alive optCall =
  let
    emitBoxed expectedTy argAlive e =
      let raw = emitExpr renames valueEnums currentMod allZeroArity reuseContext (argLoopContext mbLoop) aritiesMap globalClassFields bound argAlive false e
          actualTy = inferTypeExpr currentMod aritiesMap globalClassFields bound e
      in boxUnbox renames valueEnums globalClassFields currentMod expectedTy actualTy raw
    emitBorrowedStr tag argAlive e = case stripCodegenWrappers e of
      NeutralExpr (Lit (LitString s)) -> Tuple "" (rustStrLiteral s)
      _ -> case localVarName e of
        Just nm | Set.member nm reuseContext.borrowedStrVars -> Tuple "" nm
        Just nm -> case map unwrapType (Map.lookup nm bound) of
          Just String -> Tuple "" (nm <> ".as_str()")
          Just Any -> Tuple "" (nm <> ".unwrap_string_ref()")
          _ -> Tuple ("let " <> tag <> " = " <> emitBoxed String argAlive e <> "; ") (tag <> ".as_str()")
        Nothing ->
          let ty = inferTypeExpr currentMod aritiesMap globalClassFields bound e
          in if unwrapType ty == String then
               Tuple ("let " <> tag <> " = " <> emitBoxed String argAlive e <> "; ") (tag <> ".as_str()")
             else
               Tuple ("let " <> tag <> " = " <> emitBoxed Any argAlive e <> "; ") (tag <> ".unwrap_string_ref()")
    emitBorrowedAny tag argAlive e = case localVarName e of
      Just nm | codegenExprTypeWithValueEnums valueEnums currentMod false (fromMaybe Any (Map.lookup nm bound)) == "crate::UnknownType" ->
        Tuple "" ("(&" <> nm <> ")")
      _ -> Tuple ("let " <> tag <> " = " <> emitBoxed Any argAlive e <> "; ") ("(&" <> tag <> ")")
  in case optCall of
    OptFromString sExpr ->
      let numPrefix = if currentMod == "Data_Number" then "crate::" else "Purs_Data_Number::"
          Tuple sBind sRef = emitBorrowedStr "__purust_num_s" alive sExpr
      in Tuple sBind (numPrefix <> "Data_Number_fromString_fast(" <> sRef <> ")")
    OptIntFromString rExpr sExpr ->
      let rCode = emitBoxed Int (Set.union alive (freeVariables sExpr)) rExpr
          Tuple sBind sRef = emitBorrowedStr "__purust_int_s" alive sExpr
      in Tuple ("let __purust_int_r: i64 = " <> rCode <> "; " <> sBind) ("purust_core::purust_int_from_string_opt(__purust_int_r, " <> sRef <> ")")
    OptStrIndexOf patExpr sExpr ->
      let Tuple pBind pRef = emitBorrowedStr "__purust_idx_p" (Set.union alive (freeVariables sExpr)) patExpr
          Tuple sBind sRef = emitBorrowedStr "__purust_idx_s" alive sExpr
      in Tuple (pBind <> sBind) ("purust_core::purust_str_index_of_opt(" <> pRef <> ", " <> sRef <> ")")
    OptCharToEnum nExpr ->
      let nCode = emitBoxed Int alive nExpr
      in Tuple "" ("purust_core::purust_char_to_enum_opt(" <> nCode <> ")")
    OptCharAt idxExpr sExpr ->
      let cuPrefix = if currentMod == "Data_String_CodeUnits" then "crate::" else "Purs_Data_String_CodeUnits::"
          idxCode = emitBoxed Int (Set.union alive (freeVariables sExpr)) idxExpr
          Tuple sBind sRef = emitBorrowedStr "__purust_cu_s" alive sExpr
          callExpr = case localVarName sExpr >>= \nm -> Map.lookup nm reuseContext.knownAsciiStrVars of
            Just av -> cuPrefix <> "Data_String_CodeUnits__charAt_fast_ascii(__purust_cu_i, " <> sRef <> ", " <> av <> ")"
            Nothing -> cuPrefix <> "Data_String_CodeUnits__charAt_fast(__purust_cu_i, " <> sRef <> ")"
      in Tuple ("let __purust_cu_i: i64 = " <> idxCode <> "; " <> sBind) callExpr
    OptArrayIndex arrExpr idxExpr ->
      case localVarName arrExpr >>= \nm -> map (Tuple nm) (Map.lookup nm reuseContext.intArraySliceVars) of
        Just (Tuple nm sliceVar) ->
          let idxCode = emitBoxed Int alive idxExpr
              elExpr = if Set.member nm reuseContext.int32SliceVars then sliceVar <> "[__ia_i as usize] as i64" else sliceVar <> "[__ia_i as usize]"
          in Tuple "" ("{ let __ia_i: i64 = " <> idxCode <> "; if __ia_i >= 0 && (__ia_i as usize) < " <> sliceVar <> ".len() { std::option::Option::Some(crate::mk_int(" <> elExpr <> ")) } else { std::option::Option::None } }")
        Nothing -> case localVarName arrExpr >>= \nm -> Map.lookup nm reuseContext.numArraySliceVars of
          Just sliceVar ->
            let idxCode = emitBoxed Int alive idxExpr
            in Tuple "" ("{ let __na_i: i64 = " <> idxCode <> "; if __na_i >= 0 && (__na_i as usize) < " <> sliceVar <> ".len() { std::option::Option::Some(crate::mk_number(" <> sliceVar <> "[__na_i as usize])) } else { std::option::Option::None } }")
          Nothing -> case localVarName arrExpr >>= \nm -> Map.lookup nm reuseContext.boxedArraySliceVars of
            Just sliceVar ->
              let idxCode = emitBoxed Int alive idxExpr
              in Tuple "" ("{ let __ba_i: i64 = " <> idxCode <> "; if __ba_i >= 0 { " <> sliceVar <> ".get(__ba_i as usize).cloned() } else { std::option::Option::None } }")
            Nothing ->
              let Tuple aBind aRef = emitBorrowedAny "__purust_arr_a" (Set.union alive (freeVariables idxExpr)) arrExpr
                  idxCode = emitBoxed Int alive idxExpr
              in Tuple aBind (aRef <> ".array_get_opt(" <> idxCode <> ")")
    OptForeignObjectLookup keyExpr objExpr ->
      let objTypeName = if currentMod == "Foreign_Object" then "crate::Object" else "Purs_Foreign_Object::Object"
          objTy = ADT "Object" [ "Foreign", "Object", "Object" ] []
          objRepr = codegenExprTypeWithValueEnums valueEnums currentMod false objTy
          Tuple kBind kRef = emitBorrowedStr "__purust_fo_k" (Set.union alive (freeVariables objExpr)) keyExpr
      in case localVarName objExpr of
        Just nm | Map.lookup nm reuseContext.flatMapVars == Just FlatForeignObject ->
          Tuple kBind (nm <> ".1.get(" <> kRef <> ").map(|&__i| " <> nm <> ".0[__i].1.clone())")
        _ ->
          let Tuple oBind oRef = case localVarName objExpr of
                Just nm ->
                  let lRepr = codegenExprTypeWithValueEnums valueEnums currentMod false (fromMaybe Any (Map.lookup nm bound))
                  in if lRepr == objRepr then Tuple "" (nm <> ".as_ref()")
                     else if lRepr == "crate::UnknownType" then Tuple "" ("(" <> nm <> ").unwrap_class::<std::rc::Rc<" <> objTypeName <> ">>()")
                     else Tuple ("let __purust_fo_o = " <> emitBoxed objTy alive objExpr <> "; ") "__purust_fo_o.as_ref()"
                Nothing -> Tuple ("let __purust_fo_o = " <> emitBoxed objTy alive objExpr <> "; ") "__purust_fo_o.as_ref()"
          in Tuple (kBind <> oBind) (oRef <> ".get(" <> kRef <> ")")

emitStringIntrinsicCall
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
  -> ExprType
  -> NeutralExpr
  -> Array NeutralExpr
  -> Maybe String
emitStringIntrinsicCall emitExpr renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound alive appTy fn argsArr =
  let
    rePrefix = if currentMod == "Data_String_Regex" then "crate::" else "Purs_Data_String_Regex::"
    maybePrefix = if currentMod == "Data_Maybe" then "crate::" else "Purs_Data_Maybe::"
    reTy = ADT "Regex" [ "Data", "String", "Regex", "Regex" ] []
    reRustRepr = codegenExprTypeWithValueEnums valueEnums currentMod false reTy
    maybeTy = ADT "Maybe" [ "Data", "Maybe", "Maybe" ] []
    emitBoxed expectedTy argAlive e =
      let raw = emitExpr renames valueEnums currentMod allZeroArity reuseContext (argLoopContext mbLoop) aritiesMap globalClassFields bound argAlive false e
          actualTy = inferTypeExpr currentMod aritiesMap globalClassFields bound e
      in boxUnbox renames valueEnums globalClassFields currentMod expectedTy actualTy raw
    reInnerType = if currentMod == "Data_String_Regex" then "crate::Regex" else "Purs_Data_String_Regex::Regex"
    emitBorrowedRegex tag argAlive e = case localVarName e of
      Just nm ->
        let nmRepr = codegenExprTypeWithValueEnums valueEnums currentMod false (fromMaybe Any (Map.lookup nm bound))
        in if nmRepr == reRustRepr then Tuple "" (nm <> ".as_ref()")
           else if nmRepr == "crate::UnknownType" then Tuple "" ("(" <> nm <> ").unwrap_class::<" <> reInnerType <> ">()")
           else Tuple ("let " <> tag <> " = " <> emitBoxed reTy argAlive e <> "; ") (tag <> ".as_ref()")
      Nothing -> Tuple ("let " <> tag <> " = " <> emitBoxed reTy argAlive e <> "; ") (tag <> ".as_ref()")
    emitBorrowedStr tag argAlive e = case stripCodegenWrappers e of
      NeutralExpr (Lit (LitString s)) -> Tuple "" (rustStrLiteral s)
      _ -> case localVarName e of
        Just nm | Set.member nm reuseContext.borrowedStrVars -> Tuple "" nm
        Just nm -> case map unwrapType (Map.lookup nm bound) of
          Just String -> Tuple "" (nm <> ".as_str()")
          Just Any -> Tuple "" (nm <> ".unwrap_string_ref()")
          _ -> Tuple ("let " <> tag <> " = " <> emitBoxed String argAlive e <> "; ") (tag <> ".as_str()")
        Nothing ->
          let ty = inferTypeExpr currentMod aritiesMap globalClassFields bound e
          in if unwrapType ty == String then
               Tuple ("let " <> tag <> " = " <> emitBoxed String argAlive e <> "; ") (tag <> ".as_str()")
             else
               Tuple ("let " <> tag <> " = " <> emitBoxed Any argAlive e <> "; ") (tag <> ".unwrap_string_ref()")
  in case directCallName currentMod fn, argsArr of
    Just "Data_Enum_toCharCode", [ cArg ] ->
      let cCode = emitBoxed Char alive cArg
      in Just (boxUnbox renames valueEnums globalClassFields currentMod appTy Int ("(purust_core::purust_char_to_code_unit(" <> cCode <> ") as i64)"))
    Just "Data_String_CodeUnits_countPrefix", [ predArg, sArg ] ->
      let cuPrefix = if currentMod == "Data_String_CodeUnits" then "crate::" else "Purs_Data_String_CodeUnits::"
          predTy = Func [ Char ] Boolean
          predAlive = Set.union alive (freeVariables sArg)
          Tuple sBind sRef = emitBorrowedStr "__cp_s" alive sArg
          inlineCall = case directCallName currentMod predArg of
            Just fnName
              | Just fTy <- Map.lookup fnName aritiesMap
              , extractAllArgTypes fTy == [ Char ]
              , extractFinalRetType fTy == Boolean ->
                  Just ("{ " <> sBind <> "purust_core::purust_str_count_prefix(" <> sRef <> ", " <> fnName <> ") }")
            _ -> case extractDirectAbsParams 1 predArg of
              Just (Tuple [ cP ] pBody) ->
                let cBound = if cP /= "_" then Map.insert cP Char bound else bound
                    cReuse = if cP /= "_" then shadowReuseVars [ cP ] reuseContext else reuseContext
                    cOuterFree = Set.delete cP (freeVariables pBody)
                    cAlive = Set.delete cP (Set.union predAlive cOuterFree)
                    cPat = if cP == "_" then "_cp_c: char" else "mut " <> cP <> ": char"
                    pRaw = emitExpr renames valueEnums currentMod allZeroArity cReuse Nothing aritiesMap globalClassFields cBound cAlive false pBody
                    pCode = boxUnbox renames valueEnums globalClassFields currentMod Boolean (inferTypeExpr currentMod aritiesMap globalClassFields cBound pBody) pRaw
                in Just ("{ " <> sBind <> "purust_core::purust_str_count_prefix(" <> sRef <> ", |" <> cPat <> "| -> bool { " <> pCode <> " }) }")
              _ -> Nothing
          call = case inlineCall of
            Just ic -> ic
            Nothing ->
              let predCode = case tryEmitAdaptedAbs emitExpr renames valueEnums currentMod allZeroArity reuseContext aritiesMap globalClassFields bound predAlive predTy predArg of
                    Just adapted -> adapted
                    Nothing -> emitBoxed predTy predAlive predArg
              in "{ let __cp_pred = " <> predCode <> "; " <> sBind <> cuPrefix <> "Data_String_CodeUnits_countPrefix_ref(__cp_pred, " <> sRef <> ") }"
      in Just (boxUnbox renames valueEnums globalClassFields currentMod appTy Int call)
    Just "Data_String_CodeUnits_slice", [ bArg, eArg, sArg ] ->
      let shouldBorrow = case stripCodegenWrappers sArg of
            NeutralExpr (Lit (LitString _)) -> true
            _ -> case localVarName sArg of
              Just nm -> Set.member nm reuseContext.borrowedStrVars || Set.member nm alive
              Nothing -> false
      in if not shouldBorrow then Nothing
         else
           let cuPrefix = if currentMod == "Data_String_CodeUnits" then "crate::" else "Purs_Data_String_CodeUnits::"
               bAlive = Set.unions [ alive, freeVariables eArg, freeVariables sArg ]
               eAlive = Set.union alive (freeVariables sArg)
               bCode = emitBoxed Int bAlive bArg
               eCode = emitBoxed Int eAlive eArg
               Tuple sBind sRef = emitBorrowedStr "__sl_s" alive sArg
               call = case localVarName sArg >>= \nm -> Map.lookup nm reuseContext.knownAsciiStrVars of
                 Just av -> "{ let __sl_b: i64 = " <> bCode <> "; let __sl_e: i64 = " <> eCode <> "; " <> sBind <> cuPrefix <> "Data_String_CodeUnits_slice_ref_ascii(__sl_b, __sl_e, " <> sRef <> ", " <> av <> ") }"
                 Nothing -> "{ let __sl_b: i64 = " <> bCode <> "; let __sl_e: i64 = " <> eCode <> "; " <> sBind <> cuPrefix <> "Data_String_CodeUnits_slice_ref(__sl_b, __sl_e, " <> sRef <> ") }"
           in Just (boxUnbox renames valueEnums globalClassFields currentMod appTy String call)
    Just "Data_String_CodeUnits_fromCharArray", [ arrArg ] ->
      let matchMapToChar e =
            let matchMap mFn mArgs = case directCallName currentMod mFn, mArgs of
                  Just "Data_Functor_arrayMap", [ fArg, toCharE ] ->
                    case stripCodegenWrappers toCharE of
                      NeutralExpr (App tFn tArgs) | directCallName currentMod tFn == Just "Data_String_CodeUnits_toCharArray", [ sArg ] <- NonEmptyArray.toArray tArgs -> Just { fArg, sArg }
                      NeutralExpr (UncurriedApp tFn tArgs) | directCallName currentMod tFn == Just "Data_String_CodeUnits_toCharArray", [ sArg ] <- tArgs -> Just { fArg, sArg }
                      _ -> Nothing
                  _, _ -> Nothing
            in case stripCodegenWrappers e of
              NeutralExpr (App mFn mArgs) -> matchMap mFn (NonEmptyArray.toArray mArgs)
              NeutralExpr (UncurriedApp mFn mArgs) -> matchMap mFn mArgs
              _ -> Nothing
      in case matchMapToChar arrArg of
        Just { fArg, sArg } ->
          let Tuple sBind sRef = emitBorrowedStr "__fc_s_owned" (Set.union alive (freeVariables fArg)) sArg
              directCharFn = case directCallName currentMod fArg of
                Just fNm | Just fTy <- Map.lookup fNm aritiesMap ->
                  case extractAllArgTypes fTy, unwrapType (extractFinalRetType fTy) of
                    [ pTy ], Char | unwrapType pTy == Char -> Just fNm
                    _, _ -> Nothing
                _ -> Nothing
              loopExpr = case directCharFn of
                Just fNm ->
                  "{ " <> sBind <> "let __fc_s: &str = " <> sRef <> "; let mut __fc_out = String::with_capacity(__fc_s.len()); for __fc_c in __fc_s.chars() { __fc_out.push(" <> fNm <> "(__fc_c)); } __fc_out }"
                Nothing ->
                  let fTy = Func [ Char ] Char
                      fCode = case tryEmitAdaptedAbs emitExpr renames valueEnums currentMod allZeroArity reuseContext aritiesMap globalClassFields bound alive fTy fArg of
                        Just adapted -> adapted
                        Nothing -> emitBoxed fTy alive fArg
                  in "{ " <> sBind <> "let __fc_f = " <> fCode <> "; let __fc_s: &str = " <> sRef <> "; let mut __fc_out = String::with_capacity(__fc_s.len()); for __fc_c in __fc_s.chars() { __fc_out.push(__fc_f(__fc_c)); } __fc_out }"
          in Just (boxUnbox renames valueEnums globalClassFields currentMod appTy String loopExpr)
        Nothing -> Nothing
    Just "Data_String_Regex_test", [ rArg, sArg ] ->
      let Tuple rBind rRef = emitBorrowedRegex "__re_r" (Set.union alive (freeVariables sArg)) rArg
          Tuple sBind sRef = emitBorrowedStr "__re_s" alive sArg
          call = "{ " <> rBind <> sBind <> rePrefix <> "Data_String_Regex_test_ref(" <> rRef <> ", " <> sRef <> ") }"
      in Just (boxUnbox renames valueEnums globalClassFields currentMod appTy Boolean call)
    Just "Data_String_Regex_replace", [ rArg, repArg, sArg ] ->
      let Tuple rBind rRef = emitBorrowedRegex "__re_r" (Set.union alive (Set.union (freeVariables repArg) (freeVariables sArg))) rArg
          Tuple repBind repRef = emitBorrowedStr "__re_rep" (Set.union alive (freeVariables sArg)) repArg
          Tuple sBind sRef = emitBorrowedStr "__re_s" alive sArg
          call = "{ " <> rBind <> repBind <> sBind <> rePrefix <> "Data_String_Regex_replace_ref(" <> rRef <> ", " <> repRef <> ", " <> sRef <> ") }"
      in Just (boxUnbox renames valueEnums globalClassFields currentMod appTy String call)
    Just "Data_String_Regex_match", [ rArg, sArg ] | Map.member "Data_Maybe_Just" aritiesMap ->
      let Tuple rBind rRef = emitBorrowedRegex "__re_r" (Set.union alive (freeVariables sArg)) rArg
          Tuple sBind sRef = emitBorrowedStr "__re_s" alive sArg
          call = "{ " <> rBind <> sBind <> rePrefix <> "Data_String_Regex__match_ref(purust_core::Func1::Static(" <> maybePrefix <> "Data_Maybe_Just), std::rc::Rc::new(" <> maybePrefix <> "Maybe::Nothing), " <> rRef <> ", " <> sRef <> ") }"
      in Just (boxUnbox renames valueEnums globalClassFields currentMod appTy maybeTy call)
    Just "Data_String_Regex_replace_prime", [ rArg, cbArg, sArg ] | Map.member "Data_Maybe_Just" aritiesMap ->
      let Tuple rBind rRef = emitBorrowedRegex "__re_r" (Set.union alive (Set.union (freeVariables cbArg) (freeVariables sArg))) rArg
          cbTy = Func [ String, Any ] String
          cbAlive = Set.union alive (freeVariables sArg)
          Tuple sBind sRef = emitBorrowedStr "__re_s" alive sArg
          mbSlicesCall = case extractAbsParams 2 cbArg of
            Just (Tuple [ mRaw, gRaw ] cbBody) ->
              let mName = sanitizeIdent mRaw
                  gName = sanitizeIdent gRaw
                  identOf mbId lvl = case mbId of
                    Just (Ident n) -> sanitizeIdent n
                    Nothing -> "lvl_" <> show (unwrap lvl)
                  isNothingCtor e = case stripCodegenWrappers e of
                    NeutralExpr (CtorSaturated _ _ (ProperName "Maybe") (Ident "Nothing") []) -> true
                    _ -> directCallName currentMod e == Just "Data_Maybe_Nothing"
                  isIdentityMaybeBranch tmpNm rhs =
                    let fv = "__re_fv_" <> tmpNm
                    in case extractFusedPeekBranch tmpNm fv rhs of
                      Just br | localVarName br.justArm == Just fv && isNothingCtor br.nothingArm -> true
                      _ -> false
                  peelGroupLets acc e = case stripCodegenWrappers e of
                    NeutralExpr (Let tmpId tmpLvl tmpVal tmpBody)
                      | Just (OptArrayIndex arrE idxE) <- matchFusedOptCall currentMod tmpVal
                      , localVarName arrE == Just gName
                      , not (Set.member gName (freeVariables idxE)) ->
                          let tmpNm = identOf tmpId tmpLvl
                          in case stripCodegenWrappers tmpBody of
                            NeutralExpr (Let outId outLvl outVal outBody)
                              | not (Set.member tmpNm (freeVariables outBody))
                              , isIdentityMaybeBranch tmpNm outVal ->
                                  peelGroupLets (Array.snoc acc { name: identOf outId outLvl, idxExpr: idxE }) outBody
                            _ -> Tuple acc e
                    NeutralExpr (Let outId outLvl outVal outBody) ->
                      case stripCodegenWrappers outVal of
                        NeutralExpr (Let tmpId tmpLvl tmpVal tmpBody)
                          | Just (OptArrayIndex arrE idxE) <- matchFusedOptCall currentMod tmpVal
                          , localVarName arrE == Just gName
                          , not (Set.member gName (freeVariables idxE))
                          , isIdentityMaybeBranch (identOf tmpId tmpLvl) tmpBody ->
                              peelGroupLets (Array.snoc acc { name: identOf outId outLvl, idxExpr: idxE }) outBody
                        _ -> Tuple acc e
                    _ -> Tuple acc e
                  Tuple groupBinds innerBody = peelGroupLets [] cbBody
                  mOk = mName == "_" || (mName /= gName && strVarIsBorrowSafe currentMod aritiesMap reuseContext.strBorrowFns Nothing mName innerBody)
                  gOk = gName == "_" || not (Set.member gName (freeVariables innerBody))
                  optNames = Set.fromFoldable (map _.name groupBinds)
                  matchIsTag varNm ctorNm cond = case stripCodegenWrappers cond of
                    NeutralExpr (PrimOp (Op1 (OpIsTag (Qualified _ (Ident cn))) scrut))
                      | cn == ctorNm && localVarName scrut == Just varNm -> true
                    _ -> false
                  rewriteJustStr optVar strVar = goRw
                    where
                    strLocal = NeutralExpr (Typed String (NeutralExpr (Local (Just (Ident strVar)) (Level (-945)))))
                    goRw e@(NeutralExpr syn) = case stripCodegenWrappers e of
                      NeutralExpr (Accessor base (GetCtorField _ _ (ProperName "Maybe") (Ident "Just") _ 0))
                        | localVarName base == Just optVar -> Just strLocal
                      _ -> case syn of
                        Typed ty inner -> map (\i' -> NeutralExpr (Typed ty i')) (goRw inner)
                        Syn.TypeApp inner t -> map (\i' -> NeutralExpr (Syn.TypeApp i' t)) (goRw inner)
                        Local mbId lvl -> if identOf mbId lvl == optVar then Nothing else Just e
                        Var _ -> Just e
                        CtorDef _ _ _ _ -> Just e
                        PrimUndefined -> Just e
                        Fail _ -> Just e
                        Lit (LitArray xs) -> map (\xs' -> NeutralExpr (Lit (LitArray xs'))) (traverse goRw xs)
                        Lit (LitRecord ps) -> map (\ps' -> NeutralExpr (Lit (LitRecord ps'))) (traverse (\(Prop k v) -> map (Prop k) (goRw v)) ps)
                        Lit _ -> Just e
                        Accessor base acc -> map (\b' -> NeutralExpr (Accessor b' acc)) (goRw base)
                        Update base ps -> (\b' ps' -> NeutralExpr (Update b' ps')) <$> goRw base <*> traverse (\(Prop k v) -> map (Prop k) (goRw v)) ps
                        App f as -> (\f' as' -> NeutralExpr (App f' as')) <$> goRw f <*> traverse goRw as
                        UncurriedApp f as -> (\f' as' -> NeutralExpr (UncurriedApp f' as')) <$> goRw f <*> traverse goRw as
                        PrimOp (Op1 op1 a) -> map (\a' -> NeutralExpr (PrimOp (Op1 op1 a'))) (goRw a)
                        PrimOp (Op2 op2 a b) -> (\a' b' -> NeutralExpr (PrimOp (Op2 op2 a' b'))) <$> goRw a <*> goRw b
                        CtorSaturated q ct tn cn fs -> map (\fs' -> NeutralExpr (CtorSaturated q ct tn cn fs')) (traverse (\(Tuple k v) -> map (Tuple k) (goRw v)) fs)
                        Branch pairs def -> (\ps' d' -> NeutralExpr (Branch ps' d')) <$> traverse (\(Pair c b) -> Pair <$> goRw c <*> goRw b) pairs <*> goRw def
                        Let mbId lvl v b ->
                          let nm = identOf mbId lvl
                          in if nm == optVar then map (\v' -> NeutralExpr (Let mbId lvl v' b)) (goRw v)
                             else (\v' b' -> NeutralExpr (Let mbId lvl v' b')) <$> goRw v <*> goRw b
                        _ -> if Set.member optVar (freeVariables e) then Nothing else Just e
                  emitPush curReuse curBound curAlive e = case stripCodegenWrappers e of
                    NeutralExpr (Lit (LitString s)) ->
                      if s == "" then Just "" else Just ("__re_out.push_str(" <> rustStrLiteral s <> ");")
                    NeutralExpr (PrimOp (Op2 OpStringAppend a b)) -> do
                      pa <- emitPush curReuse curBound (Set.union curAlive (freeVariables b)) a
                      pb <- emitPush curReuse curBound curAlive b
                      pure (pa <> " " <> pb)
                    NeutralExpr (Local mbId lvl)
                      | nm <- identOf mbId lvl
                      , Set.member nm curReuse.borrowedStrVars ->
                          Just ("__re_out.push_str(" <> nm <> ");")
                    NeutralExpr (Branch pairs def) ->
                      case NonEmptyArray.toArray pairs of
                        [ Pair c1 a1, Pair c2 a2 ]
                          | Just optVar <- Array.find (\ov ->
                              (matchIsTag ov "Nothing" c1 && matchIsTag ov "Just" c2)
                                || (matchIsTag ov "Just" c1 && matchIsTag ov "Nothing" c2)) (Array.fromFoldable optNames) ->
                              let Tuple justArm nothingArm = if matchIsTag optVar "Just" c1 then Tuple a1 a2 else Tuple a2 a1
                                  sv = "__re_g_" <> optVar
                              in if Set.member optVar (freeVariables nothingArm) || Set.member optVar (freeVariables def) then Nothing
                                 else do
                                   rwJust <- rewriteJustStr optVar sv justArm
                                   let justReuse = curReuse { borrowedStrVars = Set.insert sv curReuse.borrowedStrVars }
                                       justBound = Map.insert sv String curBound
                                   jp <- emitPush justReuse justBound curAlive rwJust
                                   np <- emitPush curReuse curBound curAlive nothingArm
                                   pure ("if let std::option::Option::Some(" <> sv <> ") = " <> optVar <> " { " <> jp <> " } else { " <> np <> " }")
                        _ ->
                          if not (Set.isEmpty (Set.intersection optNames (freeVariables e))) then Nothing
                          else
                            let raw = emitExpr renames valueEnums currentMod allZeroArity curReuse Nothing aritiesMap globalClassFields curBound curAlive false e
                                ty = inferTypeExpr currentMod aritiesMap globalClassFields curBound e
                                sCode = boxUnbox renames valueEnums globalClassFields currentMod String ty raw
                            in Just ("__re_out.push_str(&(" <> sCode <> "));")
                    _ ->
                      if not (Set.isEmpty (Set.intersection optNames (freeVariables e))) then Nothing
                      else
                        let raw = emitExpr renames valueEnums currentMod allZeroArity curReuse Nothing aritiesMap globalClassFields curBound curAlive false e
                            ty = inferTypeExpr currentMod aritiesMap globalClassFields curBound e
                            sCode = boxUnbox renames valueEnums globalClassFields currentMod String ty raw
                        in Just ("__re_out.push_str(&(" <> sCode <> "));")
              in if not mOk || not gOk then Nothing
                 else
                   let baseReuse0 = reuseContext { borrowedStrVars = Set.delete gName (Set.delete mName reuseContext.borrowedStrVars), borrowedAdtVars = Set.delete gName (Set.delete mName reuseContext.borrowedAdtVars) }
                       cbReuse = if mName /= "_" then baseReuse0 { borrowedStrVars = Set.insert mName baseReuse0.borrowedStrVars } else baseReuse0
                       cbBound0 = if mName /= "_" then Map.insert mName String bound else bound
                       cbFree = Set.difference (freeVariables cbBody) (Set.fromFoldable [ mName, gName ])
                       cbInnerAlive = Set.union cbAlive cbFree
                       idxBinds = String.joinWith " " (map (\gb ->
                         let idxRaw = emitExpr renames valueEnums currentMod allZeroArity cbReuse Nothing aritiesMap globalClassFields cbBound0 cbInnerAlive false gb.idxExpr
                             idxTy = inferTypeExpr currentMod aritiesMap globalClassFields cbBound0 gb.idxExpr
                             idxCode = boxUnbox renames valueEnums globalClassFields currentMod Int idxTy idxRaw
                         in "let " <> gb.name <> ": std::option::Option<&str> = { let __re_i: i64 = " <> idxCode <> "; if __re_i >= 0 { __re_groups.get(__re_i as usize).copied().flatten() } else { std::option::Option::None } };"
                       ) groupBinds)
                       mParamDecl = if mName == "_" then "_: &str" else mName <> ": &str"
                   in map (\pushCode ->
                        "{ " <> rBind <> sBind <> rePrefix <> "Data_String_Regex_replaceBy_slices_ref(" <> rRef <> ", " <> sRef <> ", |" <> mParamDecl <> ", __re_groups: &[std::option::Option<&str>], __re_out: &mut String| { " <> idxBinds <> " " <> pushCode <> " }) }"
                      ) (emitPush cbReuse cbBound0 cbInnerAlive innerBody)
            _ -> Nothing
      in case mbSlicesCall of
        Just slicesCall -> Just (boxUnbox renames valueEnums globalClassFields currentMod appTy String slicesCall)
        Nothing ->
          let cbCode = case tryEmitAdaptedAbs emitExpr renames valueEnums currentMod allZeroArity reuseContext aritiesMap globalClassFields bound cbAlive cbTy cbArg of
                Just adapted -> adapted
                Nothing -> emitBoxed cbTy cbAlive cbArg
              call = "{ " <> rBind <> "let __re_cb = " <> cbCode <> "; " <> sBind <> rePrefix <> "Data_String_Regex__replaceBy_ref(purust_core::Func1::Static(" <> maybePrefix <> "Data_Maybe_Just), std::rc::Rc::new(" <> maybePrefix <> "Maybe::Nothing), " <> rRef <> ", __re_cb, " <> sRef <> ") }"
          in Just (boxUnbox renames valueEnums globalClassFields currentMod appTy String call)
    Just "Data_String_CodeUnits_length", [ sArg ] ->
      case stripCodegenWrappers sArg of
        NeutralExpr (App innerFn innerArgs)
          | directCallName currentMod innerFn == Just "Data_Show_showNumberImpl"
          , [ numArg ] <- NonEmptyArray.toArray innerArgs ->
              let nCode = emitBoxed Number alive numArg
              in Just (boxUnbox renames valueEnums globalClassFields currentMod appTy Int ("purust_core::purust_show_number_len(" <> nCode <> ")"))
          | directCallName currentMod innerFn == Just "Data_Show_showIntImpl"
          , [ intArg ] <- NonEmptyArray.toArray innerArgs ->
              let iCode = emitBoxed Int alive intArg
              in Just (boxUnbox renames valueEnums globalClassFields currentMod appTy Int ("purust_core::purust_show_int_len(" <> iCode <> ")"))
        NeutralExpr (Local mbId lvl) ->
          let nm = case mbId of
                Just (Ident n) -> sanitizeIdent n
                Nothing -> "lvl_" <> show (unwrap lvl)
              sTy = fromMaybe Any (Map.lookup nm bound)
              sRepr = codegenExprTypeWithValueEnums valueEnums currentMod false sTy
          in if Set.member nm reuseContext.borrowedStrVars then
               Just (boxUnbox renames valueEnums globalClassFields currentMod appTy Int ("purust_core::str_cu_length(" <> nm <> ")"))
             else if sRepr == "String" then
               Just (boxUnbox renames valueEnums globalClassFields currentMod appTy Int ("purust_core::str_cu_length((" <> nm <> ").as_str())"))
             else if sRepr == "crate::UnknownType" || sRepr == "purust_core::Value" then
               Just (boxUnbox renames valueEnums globalClassFields currentMod appTy Int ("(" <> nm <> ").str_cu_length()"))
             else Nothing
        NeutralExpr (Accessor base (GetCtorField (Qualified mbMod _) _ (ProperName tyNameStr) (Ident ctorName) _ fieldIdx)) ->
          let operandType operand = codegenExprTypeWithValueEnums valueEnums currentMod false
                (inferTypeExpr currentMod aritiesMap globalClassFields bound operand)
              aliveForBase = if isBorrowableLocal operandType base
                then Set.difference alive (freeVariables base)
                else alive
              baseRaw = emitExpr renames valueEnums currentMod allZeroArity reuseContext (argLoopContext mbLoop) aritiesMap globalClassFields bound aliveForBase false base
              baseTy = inferTypeExpr currentMod aritiesMap globalClassFields bound base
              modName = case mbMod of
                Just (ModuleName mn) -> String.replaceAll (Pattern ".") (Replacement "_") mn
                Nothing -> currentMod
              enumName = if modName == currentMod then "crate::" <> sanitizeIdent tyNameStr else "Purs_" <> modName <> "::" <> sanitizeIdent tyNameStr
              cName = sanitizeIdent ctorName
              matchArgs = String.joinWith ", " (map (\i -> if i == fieldIdx then "ref f" else "_") (Array.range 0 fieldIdx)) <> (if fieldIdx >= 0 then ", .." else "")
              expectedBaseTy = ADT tyNameStr [ modName, tyNameStr ] []
              baseStr = boxUnbox renames valueEnums globalClassFields currentMod expectedBaseTy baseTy baseRaw
              ctorFqn = modName <> "_" <> cName
              fieldTy = case Map.lookup ctorFqn aritiesMap of
                Just cTy -> fromMaybe Any (Array.index (extractAllArgTypes cTy) fieldIdx)
                Nothing -> Any
              fieldRepr = codegenExprTypeWithValueEnums valueEnums currentMod false fieldTy
              lenExpr = if fieldRepr == "String" then "purust_core::str_cu_length(f.as_str())"
                        else if fieldRepr == "crate::UnknownType" || fieldRepr == "purust_core::Value" then "f.str_cu_length()"
                        else ""
              baseRef = case localVarName base of
                Just bNm | Set.member bNm reuseContext.borrowedAdtVars -> bNm
                _ -> "(" <> baseStr <> ").as_ref()"
          in if lenExpr == "" then Nothing
             else Just (boxUnbox renames valueEnums globalClassFields currentMod appTy Int
               ("{ match " <> baseRef <> " { " <> enumName <> "::" <> cName <> "(" <> matchArgs <> ") => " <> lenExpr <> ", _ => unreachable!() } }"))
        _ -> Nothing
    Just "Data_String_CodePoints_take", [ nArg, sArg ] ->
      let nCode = emitBoxed Int (Set.union alive (freeVariables sArg)) nArg
      in case localVarName sArg of
        Just nm | Set.member nm reuseContext.borrowedStrVars ->
          Just (boxUnbox renames valueEnums globalClassFields currentMod appTy String ("purust_core::str_cp_take_slice(" <> nCode <> ", " <> nm <> ").to_owned()"))
        Just nm | Set.member nm alive ->
          let sTy = fromMaybe Any (Map.lookup nm bound)
              sRepr = codegenExprTypeWithValueEnums valueEnums currentMod false sTy
          in if sRepr == "String" then
               Just (boxUnbox renames valueEnums globalClassFields currentMod appTy String ("purust_core::str_cp_take_slice(" <> nCode <> ", (" <> nm <> ").as_str()).to_owned()"))
             else if sRepr == "crate::UnknownType" || sRepr == "purust_core::Value" then
               Just (boxUnbox renames valueEnums globalClassFields currentMod appTy String ("purust_core::str_cp_take_slice(" <> nCode <> ", (" <> nm <> ").unwrap_string_ref()).to_owned()"))
             else
               let sCode = emitBoxed String alive sArg
               in Just (boxUnbox renames valueEnums globalClassFields currentMod appTy String ("purust_core::str_cp_take_owned(" <> nCode <> ", " <> sCode <> ")"))
        _ ->
          let sCode = emitBoxed String alive sArg
          in Just (boxUnbox renames valueEnums globalClassFields currentMod appTy String ("purust_core::str_cp_take_owned(" <> nCode <> ", " <> sCode <> ")"))
    _, _ -> Nothing
