-- | Unboxed return classification, Rust type rendering, and re-boxing for Tuple/Either/Maybe/Record returns.
module Purust.CodeGen.TypeRepr.UnboxedRet
  ( sharedAdtUnboxInner
  , normalizeUnboxedFieldTy
  , unboxedRetRustType
  , unboxedVarRustIdent
  , boxUnboxedRet
  , classifyExprTypeUnboxed
  ) where

import Prelude
import Data.Array as Array
import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe, isJust)
import Data.Set as Set
import Data.String as String
import Data.String.Pattern (Pattern(..), Replacement(..))
import Data.Tuple (Tuple(..))
import PureScript.Backend.Optimizer.CoreFn (ExprType(..))
import Purust.Analysis.RecordLayouts (RecordRefFieldKind(..), TypedRecordLayouts, fieldKindExprType, fieldKindStoreExpr, lookupRecordFieldKind, lookupRecordRefFieldKind, refFieldStoreFromValue, resolveSpecializedRecordStruct)
import Purust.CodeGen.TypeRepr.Boxing (boxUnboxPure)
import Purust.CodeGen.TypeRepr.Names (recordFieldIdentReference, recordStructNameReference, sanitizeIdentPure)
import Purust.CodeGen.TypeRepr.Render (codegenExprTypeWithValueEnumsPure, unwrapType)
import Purust.CodeGen.Types (UnboxedRetKind(..))
import Purust.DataLayout (ValueEnums, isForeignHandle, isNativeBytesType, isValueEnum)

sharedAdtUnboxInner :: ValueEnums -> String -> Map String (Array (Tuple String ExprType)) -> ExprType -> Maybe String
sharedAdtUnboxInner valueEnums currentMod globalClassFields ty =
  if isNativeBytesType ty then Nothing
  else case unwrapType ty of
  ADT className fqn _ ->
    let modName = String.replaceAll (Pattern ".") (Replacement "_") (String.joinWith "_" (Array.dropEnd 1 fqn))
        rawName = fromMaybe className (Array.last fqn)
        cleanName = sanitizeIdentPure rawName
        repr = codegenExprTypeWithValueEnumsPure (Set.toMap valueEnums) currentMod true ty
        rcPrefix = "std::rc::Rc<"
    in if not (isForeignHandle valueEnums modName rawName)
          && not (modName == "Foreign_Object" && cleanName == "Object")
          && not (Map.member (modName <> "_" <> cleanName) globalClassFields)
          && String.take (String.length rcPrefix) repr == rcPrefix then
         Just (String.take (String.length repr - String.length rcPrefix - 1) (String.drop (String.length rcPrefix) repr))
       else Nothing
  _ -> Nothing

normalizeUnboxedFieldTy :: ValueEnums -> String -> Map String (Array (Tuple String ExprType)) -> ExprType -> ExprType
normalizeUnboxedFieldTy valueEnums currentMod globalClassFields ty =
  if isNativeBytesType ty then ty
  else case unwrapType ty of
  Int -> Int
  Number -> Number
  Boolean -> Boolean
  Char -> Char
  Unit -> Unit
  String -> String
  t@(ADT className fqn _) ->
    let modName = String.replaceAll (Pattern ".") (Replacement "_") (String.joinWith "_" (Array.dropEnd 1 fqn))
        rawName = fromMaybe className (Array.last fqn)
        cleanName = sanitizeIdentPure rawName
    in if (modName == "Data_Float32" && rawName == "Float32") || isValueEnum valueEnums modName rawName then t
       else if isJust (sharedAdtUnboxInner valueEnums currentMod globalClassFields t)
            && not (Map.member (modName <> "_" <> cleanName) globalClassFields) then t
       else Any
  _ -> Any

unboxedRetRustType :: ValueEnums -> String -> UnboxedRetKind -> String
unboxedRetRustType valueEnums currentMod =
  let tyStr t = codegenExprTypeWithValueEnumsPure (Set.toMap valueEnums) currentMod true t
  in case _ of
    UnboxedTuple t0 t1 -> "(" <> tyStr t0 <> ", " <> tyStr t1 <> ")"
    UnboxedEither lTy rTy -> "std::result::Result<" <> tyStr rTy <> ", " <> tyStr lTy <> ">"
    UnboxedEitherTuple lTy t0 t1 -> "std::result::Result<(" <> tyStr t0 <> ", " <> tyStr t1 <> "), " <> tyStr lTy <> ">"
    UnboxedRightTupleUnpacked _ t0 t1 -> "(" <> tyStr t0 <> ", " <> tyStr t1 <> ")"
    UnboxedMaybe t -> "std::option::Option<" <> tyStr t <> ">"
    UnboxedMaybeRef -> "std::option::Option<&crate::UnknownType>"
    UnboxedMaybeStrRef -> "std::option::Option<&str>"
    UnboxedMaybeAdtRef inner -> "std::option::Option<&" <> inner <> ">"
    UnboxedRecord fs -> "(" <> String.joinWith ", " (map (\(Tuple _ t) -> tyStr t) fs) <> (if Array.length fs == 1 then ",)" else ")")
    UnboxedClosedRecord sn -> sn
    UnboxedScalarDelta fs -> case fs of
      [ Tuple _ t ] -> tyStr t
      _ -> "(" <> String.joinWith ", " (map (\(Tuple _ t) -> tyStr t) fs) <> ")"
    UnboxedStrArray -> "purust_core::InlineStrArray"
    UnboxedAdt u -> "crate::" <> u.tyName

unboxedVarRustIdent :: String -> UnboxedRetKind -> String
unboxedVarRustIdent name = case _ of
  UnboxedRightTupleUnpacked tupVar _ _ -> tupVar
  _ -> name

boxUnboxedRet :: TypedRecordLayouts -> Map String String -> ValueEnums -> Map String (Array (Tuple String ExprType)) -> String -> UnboxedRetKind -> String -> String
boxUnboxedRet typedLayouts renames valueEnums globalClassFields currentMod uk code =
  let tuplePrefix = if currentMod == "Data_Tuple" then "crate::" else "Purs_Data_Tuple::"
      eitherPrefix = if currentMod == "Data_Either" then "crate::" else "Purs_Data_Either::"
      maybePrefix = if currentMod == "Data_Maybe" then "crate::" else "Purs_Data_Maybe::"
      toAny t v = boxUnboxPure renames valueEnums globalClassFields currentMod Any t v
  in case uk of
    UnboxedTuple t0 t1 ->
      "{ let (__ub_0, __ub_1) = " <> code <> "; std::rc::Rc::new(" <> tuplePrefix <> "Tuple::Tuple(" <> toAny t0 "__ub_0" <> ", " <> toAny t1 "__ub_1" <> ")) }"
    UnboxedEither lTy rTy ->
      "{ match " <> code <> " { std::result::Result::Ok(__ub_r) => std::rc::Rc::new(" <> eitherPrefix <> "Either::Right(" <> toAny rTy "__ub_r" <> ")), std::result::Result::Err(__ub_l) => std::rc::Rc::new(" <> eitherPrefix <> "Either::Left(" <> toAny lTy "__ub_l" <> ")) } }"
    UnboxedEitherTuple lTy t0 t1 ->
      "{ match " <> code <> " { std::result::Result::Ok((__ub_0, __ub_1)) => std::rc::Rc::new(" <> eitherPrefix <> "Either::Right(purust_core::Value::box_shared(std::rc::Rc::new(" <> tuplePrefix <> "Tuple::Tuple(" <> toAny t0 "__ub_0" <> ", " <> toAny t1 "__ub_1" <> "))))), std::result::Result::Err(__ub_l) => std::rc::Rc::new(" <> eitherPrefix <> "Either::Left(" <> toAny lTy "__ub_l" <> ")) } }"
    UnboxedRightTupleUnpacked _ t0 t1 ->
      "{ let (__ub_0, __ub_1) = " <> code <> "; std::rc::Rc::new(" <> eitherPrefix <> "Either::Right(purust_core::Value::box_shared(std::rc::Rc::new(" <> tuplePrefix <> "Tuple::Tuple(" <> toAny t0 "__ub_0" <> ", " <> toAny t1 "__ub_1" <> "))))) }"
    UnboxedMaybe t ->
      "{ match " <> code <> " { std::option::Option::Some(__ub_v) => std::rc::Rc::new(" <> maybePrefix <> "Maybe::Just(" <> toAny t "__ub_v" <> ")), std::option::Option::None => " <> maybePrefix <> "Maybe::__purust_ctor_Nothing() } }"
    UnboxedMaybeRef ->
      "{ match " <> code <> " { std::option::Option::Some(__ub_v) => std::rc::Rc::new(" <> maybePrefix <> "Maybe::Just((*__ub_v).clone())), std::option::Option::None => " <> maybePrefix <> "Maybe::__purust_ctor_Nothing() } }"
    UnboxedMaybeStrRef ->
      "{ match " <> code <> " { std::option::Option::Some(__ub_v) => std::rc::Rc::new(" <> maybePrefix <> "Maybe::Just(purust_core::mk_shared_string(__ub_v.to_owned()))), std::option::Option::None => " <> maybePrefix <> "Maybe::__purust_ctor_Nothing() } }"
    UnboxedMaybeAdtRef _ ->
      "{ match " <> code <> " { std::option::Option::Some(__ub_v) => std::rc::Rc::new(" <> maybePrefix <> "Maybe::Just(purust_core::Value::box_shared(std::rc::Rc::new((*__ub_v).clone())))), std::option::Option::None => " <> maybePrefix <> "Maybe::__purust_ctor_Nothing() } }"
    UnboxedRecord fs ->
      let baseStructName = recordStructNameReference renames (map (\(Tuple k _) -> k) fs)
          structName = resolveSpecializedRecordStruct typedLayouts baseStructName (map (\(Tuple k t) -> Tuple k (unwrapType t)) fs)
          binds = String.joinWith ", " (Array.mapWithIndex (\i _ -> "__ub_" <> show i) fs)
          pat = if Array.length fs == 1 then "(" <> binds <> ",)" else "(" <> binds <> ")"
          fieldInits = String.joinWith ", " (Array.mapWithIndex (\i (Tuple k t) ->
            case lookupRecordFieldKind typedLayouts structName k of
              Just fk -> recordFieldIdentReference renames k <> ": " <> fieldKindStoreExpr fk (boxUnboxPure renames valueEnums globalClassFields currentMod (fieldKindExprType fk) t ("__ub_" <> show i))
              Nothing -> case lookupRecordRefFieldKind typedLayouts structName k of
                Just FieldString -> recordFieldIdentReference renames k <> ": " <> boxUnboxPure renames valueEnums globalClassFields currentMod String t ("__ub_" <> show i)
                Just rk -> recordFieldIdentReference renames k <> ": " <> refFieldStoreFromValue rk (toAny t ("__ub_" <> show i))
                Nothing -> recordFieldIdentReference renames k <> ": Some(" <> toAny t ("__ub_" <> show i) <> ")"
          ) fs)
      in "{ let " <> pat <> " = " <> code <> "; purust_core::" <> structName <> "::into_value(" <> structName <> " { " <> fieldInits <> ", ..Default::default() }) }"
    UnboxedClosedRecord sn -> "purust_core::" <> sn <> "::into_value(" <> code <> ")"
    UnboxedScalarDelta _ -> "unreachable!()"
    UnboxedStrArray -> "(" <> code <> ").into_value()"
    UnboxedAdt _ -> "std::rc::Rc::new(" <> code <> ")"

classifyExprTypeUnboxed :: ValueEnums -> String -> Map String ExprType -> Map String (Array (Tuple String ExprType)) -> ExprType -> Maybe UnboxedRetKind
classifyExprTypeUnboxed valueEnums currentMod aritiesMap globalClassFields ty =
  let tuplePrefix = if currentMod == "Data_Tuple" then "crate::" else "Purs_Data_Tuple::"
      eitherPrefix = if currentMod == "Data_Either" then "crate::" else "Purs_Data_Either::"
      maybePrefix = if currentMod == "Data_Maybe" then "crate::" else "Purs_Data_Maybe::"
      repr = codegenExprTypeWithValueEnumsPure (Set.toMap valueEnums) currentMod true ty
      isTupleTy t = codegenExprTypeWithValueEnumsPure (Set.toMap valueEnums) currentMod true t == "std::rc::Rc<" <> tuplePrefix <> "Tuple>"
      norm = normalizeUnboxedFieldTy valueEnums currentMod globalClassFields
  in if repr == "std::rc::Rc<" <> tuplePrefix <> "Tuple>" && Map.member "Data_Tuple_Tuple" aritiesMap then
       case unwrapType ty of
         ADT _ _ [ t0, t1 ] -> Just (UnboxedTuple (norm t0) (norm t1))
         _ -> Just (UnboxedTuple Any Any)
     else if repr == "std::rc::Rc<" <> eitherPrefix <> "Either>" && Map.member "Data_Either_Left" aritiesMap && Map.member "Data_Either_Right" aritiesMap then
       case unwrapType ty of
         ADT _ _ [ lTy, rTy ] | isTupleTy rTy && Map.member "Data_Tuple_Tuple" aritiesMap ->
           case unwrapType rTy of
             ADT _ _ [ t0, t1 ] -> Just (UnboxedEitherTuple (norm lTy) (norm t0) (norm t1))
             _ -> Just (UnboxedEitherTuple (norm lTy) Any Any)
         ADT _ _ [ lTy, rTy ] -> Just (UnboxedEither (norm lTy) (norm rTy))
         _ -> Just (UnboxedEither Any Any)
     else if repr == "std::rc::Rc<" <> maybePrefix <> "Maybe>" && Map.member "Data_Maybe_Just" aritiesMap && Map.member "Data_Maybe_Nothing" aritiesMap then
       case unwrapType ty of
         ADT _ _ [ innerTy ] -> Just (UnboxedMaybe (norm innerTy))
         _ -> Just (UnboxedMaybe Any)
     else Nothing
