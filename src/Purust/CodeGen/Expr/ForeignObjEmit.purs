-- | Foreign.Object intrinsic call emission with borrowed keys and flat-map fast paths.
module Purust.CodeGen.Expr.ForeignObjEmit
  ( emitForeignObjectIntrinsicCall
  , matchForeignObjectFromArrayST
  ) where

import Prelude
import PureScript.Backend.Optimizer.Syntax (BackendAccessor(..), BackendSyntax(..))
import PureScript.Backend.Optimizer.Semantics (NeutralExpr(..))
import Purust.DataLayout (ValueEnums)
import Purust.Utf16 (rustStrLiteral)
import PureScript.Backend.Optimizer.CoreFn (ExprType(..), Ident(..), Literal(..), ModuleName(..), ProperName(..), Qualified(..))
import Data.String as String
import Data.Array as Array
import Data.Array.NonEmpty as NonEmptyArray
import Data.Tuple (Tuple(..))
import Data.Set as Set
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe, isNothing)
import Purust.CodeGen.Types (EmitExprFn, FlatMapKind(..), LoopContext, ReuseContext)
import Purust.CodeGen.TypeRepr (boxUnbox, codegenExprTypeWithValueEnums, directCallName, extractAllArgTypes, extractDirectAbsParams, freeVariables, localIdentOf, localVarName, stripCodegenWrappers, unwrapType)
import Purust.CodeGen.Ir.Core (inferTypeExpr, shadowReuseVars)
import Purust.CodeGen.Ir.Analysis (argLoopContext)

-- | Recognizes the PBO-inlined `Foreign.Object.fromFoldable` / `ST.foreach`
-- | pattern inside `Foreign.Object.runST`:
-- | `s <- OST.new; ST.foreach arr (\(Tuple k v) -> [void $] OST.poke k v s); pure s`.
matchForeignObjectFromArrayST :: String -> NeutralExpr -> Maybe NeutralExpr
matchForeignObjectFromArrayST currentMod action =
  let
    stripDefer e = case stripCodegenWrappers e of
      NeutralExpr (EffectDefer inner) -> stripDefer inner
      NeutralExpr (UncurriedEffectAbs [] inner) -> stripDefer inner
      other -> other
    isOstNew e = case stripDefer e of
      NeutralExpr (UncurriedApp f []) -> directCallName currentMod f == Just "Foreign_Object_ST_new"
      NeutralExpr (UncurriedEffectApp f []) -> directCallName currentMod f == Just "Foreign_Object_ST_new"
      other -> directCallName currentMod other == Just "Foreign_Object_ST_new"
    matchCall3 target e = case stripDefer e of
      NeutralExpr (App f as) -> case NonEmptyArray.toArray as of
        [ a, b, c ] | directCallName currentMod f == Just target -> Just { a, b, c }
        _ -> Nothing
      NeutralExpr (UncurriedApp f [ a, b, c ]) | directCallName currentMod f == Just target -> Just { a, b, c }
      NeutralExpr (UncurriedEffectApp f [ a, b, c ]) | directCallName currentMod f == Just target -> Just { a, b, c }
      _ -> Nothing
    matchForeach e = case stripDefer e of
      NeutralExpr (App f as) -> case NonEmptyArray.toArray as of
        [ arr, cb ] | directCallName currentMod f == Just "Control_Monad_ST_Internal_foreach" -> Just { arr, cb }
        [ cb ] -> case stripCodegenWrappers f of
          NeutralExpr (App f2 as2)
            | [ arr ] <- NonEmptyArray.toArray as2
            , directCallName currentMod f2 == Just "Control_Monad_ST_Internal_foreach" -> Just { arr, cb }
          _ -> Nothing
        _ -> Nothing
      NeutralExpr (UncurriedApp f [ arr, cb ]) | directCallName currentMod f == Just "Control_Monad_ST_Internal_foreach" -> Just { arr, cb }
      NeutralExpr (UncurriedEffectApp f [ arr, cb ]) | directCallName currentMod f == Just "Control_Monad_ST_Internal_foreach" -> Just { arr, cb }
      _ -> Nothing
    tupleFieldIdx elName aliases e = case stripCodegenWrappers e of
      NeutralExpr (Accessor base (GetCtorField (Qualified mbM _) _ (ProperName "Tuple") (Ident "Tuple") _ idx))
        | (mbM == Just (ModuleName "Data.Tuple") || (isNothing mbM && currentMod == "Data_Tuple"))
        , (idx == 0 || idx == 1)
        , localVarName base == Just elName -> Just idx
      _ -> localVarName e >>= \nm -> Map.lookup nm aliases
    stripIdentityArrayFromFoldable e = case stripCodegenWrappers e of
      NeutralExpr (App f as)
        | [ foldDict, innerArr ] <- NonEmptyArray.toArray as
        , directCallName currentMod f == Just "Data_Array_fromFoldable"
        , directCallName currentMod foldDict == Just "Data_Foldable_foldableArray" -> innerArr
      NeutralExpr (UncurriedApp f [ foldDict, innerArr ])
        | directCallName currentMod f == Just "Data_Array_fromFoldable"
        , directCallName currentMod foldDict == Just "Data_Foldable_foldableArray" -> innerArr
      _ -> e
    matchPoke elName sName aliases e = case stripDefer e of
      NeutralExpr (Let mb l v b) ->
        let nm = localIdentOf mb l
        in if nm == sName || nm == elName then false
           else if matchPoke elName sName aliases v then
             case stripDefer b of
               NeutralExpr (EffectBind _ _ boundE rest) | localVarName boundE == Just nm ->
                 case stripDefer rest of
                   NeutralExpr (EffectPure p) -> not (Set.member sName (freeVariables p))
                   _ -> false
               _ -> false
           else if Set.member sName (freeVariables v) then false
           else
             let aliases' = case tupleFieldIdx elName aliases v of
                   Just idx -> Map.insert nm idx aliases
                   Nothing -> Map.delete nm aliases
             in matchPoke elName sName aliases' b
      NeutralExpr (EffectBind _ _ pokeE rest) ->
        case stripDefer rest of
          NeutralExpr (EffectPure p) | not (Set.member sName (freeVariables p)) ->
            matchPoke elName sName aliases pokeE
          _ -> false
      other -> case matchCall3 "Foreign_Object_ST_poke" other of
        Just { a, b, c } ->
          localVarName c == Just sName
            && tupleFieldIdx elName aliases a == Just 0
            && tupleFieldIdx elName aliases b == Just 1
        Nothing -> false
  in case stripDefer action of
    NeutralExpr (EffectBind sMb sLvl newE rest1) | isOstNew newE ->
      let sName = localIdentOf sMb sLvl
      in case stripDefer rest1 of
        NeutralExpr (EffectBind _ _ loopE rest2) ->
          case stripDefer rest2 of
            NeutralExpr (EffectPure retE) | localVarName retE == Just sName ->
              case matchForeach loopE of
                Just { arr, cb } | not (Set.member sName (freeVariables arr)) ->
                  case extractDirectAbsParams 1 cb of
                    Just (Tuple [ elName ] cbBody)
                      | elName /= sName && matchPoke elName sName Map.empty cbBody ->
                          Just (stripIdentityArrayFromFoldable arr)
                    _ -> Nothing
                _ -> Nothing
            _ -> Nothing
        _ -> Nothing
    _ -> Nothing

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
    Just "Foreign_Object_lookup", [ k, obj ] ->
      let maybePrefix = if currentMod == "Data_Maybe" then "crate::" else "Purs_Data_Maybe::"
          maybeTy = ADT "Maybe" [ "Data", "Maybe", "Maybe" ] [ Any ]
      in case localVarName obj of
        Just nm | Map.lookup nm reuseContext.flatMapVars == Just FlatForeignObject ->
          let Tuple kBind kRef = emitBorrowedStrKey alive k
              code = "{ " <> kBind <> "match " <> nm <> ".1.get(" <> kRef <> ") { std::option::Option::Some(&__i) => std::rc::Rc::new(" <> maybePrefix <> "Maybe::Just(" <> nm <> ".0[__i].1.clone())), std::option::Option::None => " <> maybePrefix <> "Maybe::__purust_ctor_Nothing() } }"
          in Just (boxUnbox renames valueEnums globalClassFields currentMod appTy maybeTy code)
        _ -> case unwrapType appTy of
          ADT "Maybe" [ "Data", "Maybe", "Maybe" ] _ ->
            let argCodes = emitArgs [ k, obj ] [ String, objTy ]
            in Just ("match " <> objPrefix <> "Foreign_Object_lookup_opt(" <> String.joinWith ", " argCodes <> ") { std::option::Option::Some(__v) => std::rc::Rc::new(" <> maybePrefix <> "Maybe::Just(__v)), std::option::Option::None => " <> maybePrefix <> "Maybe::__purust_ctor_Nothing() }")
          _ -> Nothing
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
    Just "Foreign_Object_runST", [ action ]
      | Map.member "Data_Tuple_Tuple" aritiesMap
      , Just arr <- matchForeignObjectFromArrayST currentMod action ->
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
                  bindK = if kUsed then "let mut " <> kP <> ": purust_core::PursString = purust_core::PursString::from_str_slice(&*__fo_k); " else ""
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
                  bindK = if kUsed then "let mut " <> kP <> ": purust_core::PursString = purust_core::PursString::from_str_slice(&*__fo_k); " else ""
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
              bindK = if kUsed then "let mut " <> kP <> ": purust_core::PursString = purust_core::PursString::from_str_slice(&*__fo_k); " else ""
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
