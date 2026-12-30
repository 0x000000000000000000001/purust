-- | Classification and Rust codegen helpers for unboxed constructor fields
-- | (`Option<T>` for `Maybe T`, direct `Record_*` / `PerceusPtr<Record_*>`,
-- | and `Option<PerceusPtr<Vec<Value>>>` for boxed arrays inside `pub enum`).
module Purust.CodeGen.EnumFields
  ( EnumMaybeInner(..)
  , EnumFieldKind(..)
  , isEligibleEnumForUnboxedFields
  , classifyEnumField
  , lookupEnumFieldKind
  , lookupEnumFieldKindCtx
  , ctorHasUnboxedFields
  , declHasUnboxedFields
  , ownedFieldsHasUnboxed
  , enumFieldRustType
  , enumFieldTakeDummy
  , enumFieldIsCopy
  , enumFieldMaybeInnerUnboxedTy
  , enumFieldStoreFromAbi
  , enumFieldReadToAbi
  , enumFieldMoveToAbi
  , enumFieldReadToUnboxedMaybe
  , enumFieldMoveToUnboxedMaybe
  , enumFieldReadMaybePayloadRef
  , enumFieldMoveMaybePayload
  , enumFieldMaybeInnerBoxedStore
  , enumFieldReadRecordProp
  ) where

import Prelude

import Data.Array as Array
import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe, isNothing)
import Data.Set (Set)
import Data.Set as Set
import Data.String as String
import Data.String.CodeUnits as SCU
import Data.String.Pattern (Pattern(..), Replacement(..))
import Data.Traversable (traverse)
import Data.Tuple (Tuple(..))
import PureScript.Backend.Optimizer.CoreFn (DataDecl, ExprType(..))
import Purust.Analysis.RecordLayoutKinds (peelFieldType)
import Purust.Analysis.RecordLayouts (RecordFieldKind(..), RecordRefFieldKind(..), TypedRecordLayouts, blockedEnumsOf, boxableRecordStructsOf, fieldKindBoxExpr, fieldKindMatchesType, fieldKindReadExpr, isFlatArrayRecord, isInlineCopyRecord, lookupRecordFieldKind, lookupRecordRefFieldKind, refFieldBoxExpr, scalarRecordFieldKind, wideMaybeFieldsOf)
import Purust.CodeGen.Ir.Analysis (copyScalarType)
import Purust.CodeGen.TypeRepr (boxUnbox, closedRecordStruct, codegenExprTypeWithValueEnums, extractAllArgTypes, normalizeUnboxedFieldTy, recordFieldIdent, sanitizeIdent, unwrapType)
import Purust.CodeGen.Types (ReuseContext, UnboxedRetKind(..))
import Purust.DataLayout (ValueEnums, isNativeBytesType, isValueEnum)

data EnumMaybeInner
  = MaybeInnerNative ExprType
  | MaybeInnerInlineRecord String
  | MaybeInnerBoxedRecord String
  | MaybeInnerValue

derive instance eqEnumMaybeInner :: Eq EnumMaybeInner

data EnumFieldKind
  = EnumFieldDefault
  | EnumFieldMaybe EnumMaybeInner
  | EnumFieldInlineRecord String
  | EnumFieldBoxedRecord String
  | EnumFieldBoxedArray

derive instance eqEnumFieldKind :: Eq EnumFieldKind

isSpecialOrIntrinsicMod :: String -> Boolean
isSpecialOrIntrinsicMod mn =
  mn == "Prim"
    || SCU.take 5 mn == "Prim_"
    || SCU.take 4 mn == "Prim"
    || SCU.take 7 mn == "Effect_"
    || SCU.take 5 mn == "Node_"
    || SCU.take 8 mn == "Foreign_"
    || SCU.take 8 mn == "Promise_"
    || SCU.take 13 mn == "Data_Variant_"
    || SCU.take 17 mn == "Control_Monad_ST_"
    || Array.elem mn
      [ "Effect"
      , "Foreign"
      , "Data_Array_ST"
      , "Data_Exists"
      , "Data_Variant"
      , "Data_Functor_Variant"
      , "Control_Monad_Free"
      , "Data_ArrayBuffer_Types"
      , "Data_Float32"
      ]

isReservedIntrinsicEnum :: String -> String -> Boolean
isReservedIntrinsicEnum modNameStr cleanEnumName =
  Array.elem (modNameStr <> "::" <> cleanEnumName)
    [ "Data_Maybe::Maybe"
    , "Data_Either::Either"
    , "Data_Tuple::Tuple"
    , "Data_List_Types::List"
    , "Data_Map_Internal::Map"
    , "Data_NonEmpty::NonEmpty"
    , "Control_Monad_Rec_Class::Step"
    , "Data_Ordering::Ordering"
    ]

isEligibleEnumForUnboxedFields
  :: Boolean
  -> TypedRecordLayouts
  -> ValueEnums
  -> Map String (Array (Tuple String ExprType))
  -> String
  -> String
  -> Boolean
isEligibleEnumForUnboxedFields devMode typedLayouts valueEnums globalClassFields modNameStr rawEnumName =
  let
    cleanName = sanitizeIdent rawEnumName
  in
    not devMode
      && not (isSpecialOrIntrinsicMod modNameStr)
      && not (isReservedIntrinsicEnum modNameStr cleanName)
      && not (isValueEnum valueEnums modNameStr rawEnumName)
      && not (Map.member (modNameStr <> "_" <> cleanName) globalClassFields)
      && not (Set.member (modNameStr <> "::" <> cleanName) (blockedEnumsOf typedLayouts))

isSafeBoxedArrayElem
  :: TypedRecordLayouts
  -> Map String String
  -> Set String
  -> ExprType
  -> Boolean
isSafeBoxedArrayElem typedLayouts renames knownShapes elemTy =
  case peelFieldType elemTy of
    Int -> false
    Number -> false
    TypeVar _ -> false
    Any -> false
    ADT className fqn _ ->
      let mn = String.replaceAll (Pattern ".") (Replacement "_") (String.joinWith "_" (Array.dropEnd 1 fqn))
          cn = fromMaybe className (Array.last fqn)
      in not (mn == "Data_Float32" && cn == "Float32")
    recTy@(Record (Row childFs Nothing)) ->
      case closedRecordStruct typedLayouts renames knownShapes recTy of
        Just rec -> not (isFlatArrayRecord typedLayouts rec.structName (Array.fromFoldable rec.fieldSet))
        Nothing -> isNothing (traverse (\(Tuple _ t) -> scalarRecordFieldKind t) childFs)
    _ -> true

classifyClosedRecord
  :: TypedRecordLayouts
  -> Map String String
  -> Set String
  -> ExprType
  -> Maybe { structName :: String, isInline :: Boolean }
classifyClosedRecord typedLayouts renames knownShapes ty =
  case closedRecordStruct typedLayouts renames knownShapes ty of
    Nothing -> Nothing
    Just rec ->
      let fields = Array.fromFoldable rec.fieldSet
      in if isInlineCopyRecord typedLayouts rec.structName fields then
           Just { structName: rec.structName, isInline: true }
         else if Set.member rec.structName (boxableRecordStructsOf typedLayouts) then
           Just { structName: rec.structName, isInline: false }
         else Nothing

isWideMaybeInner :: ValueEnums -> String -> EnumMaybeInner -> Boolean
isWideMaybeInner valueEnums currentMod = case _ of
  MaybeInnerValue -> true
  MaybeInnerInlineRecord _ -> true
  MaybeInnerBoxedRecord _ -> false
  MaybeInnerNative innerTy ->
    let rt = codegenExprTypeWithValueEnums valueEnums currentMod false innerTy
    in if rt == "bool" || rt == "char" || rt == "()" || rt == "f32"
          || SCU.take 12 rt == "std::rc::Rc<"
          || SCU.take 12 rt == "perceus_ptr:" then false
       else case unwrapType innerTy of
         ADT cn fqn _ ->
           let mn = String.replaceAll (Pattern ".") (Replacement "_") (String.joinWith "_" (Array.dropEnd 1 fqn))
               cn' = fromMaybe cn (Array.last fqn)
           in not (isValueEnum valueEnums mn cn')
         _ -> true

classifyEnumField
  :: Boolean
  -> TypedRecordLayouts
  -> Map String String
  -> Set String
  -> ValueEnums
  -> Map String ExprType
  -> Map String (Array (Tuple String ExprType))
  -> String
  -> String
  -> String
  -> Int
  -> ExprType
  -> EnumFieldKind
classifyEnumField devMode typedLayouts renames knownShapes valueEnums aritiesMap globalClassFields modNameStr rawEnumName rawCtorName fieldIdx fieldTy =
  if not (isEligibleEnumForUnboxedFields devMode typedLayouts valueEnums globalClassFields modNameStr rawEnumName) then
    EnumFieldDefault
  else
    let
      gateMaybe inner =
        if not (isWideMaybeInner valueEnums modNameStr inner)
           || Set.member (modNameStr <> "::" <> sanitizeIdent rawCtorName <> "::" <> show fieldIdx) (wideMaybeFieldsOf typedLayouts) then
          EnumFieldMaybe inner
        else EnumFieldDefault
    in
      case unwrapType fieldTy of
        ADT className fqn typeArgs ->
          let mn = String.replaceAll (Pattern ".") (Replacement "_") (String.joinWith "_" (Array.dropEnd 1 fqn))
              cn = fromMaybe className (Array.last fqn)
          in if mn == "Data_Maybe" && cn == "Maybe"
                && Map.member "Data_Maybe_Just" aritiesMap
                && Map.member "Data_Maybe_Nothing" aritiesMap then
               let innerTy = case typeArgs of
                     [ t ] -> t
                     _ -> Any
               in case classifyClosedRecord typedLayouts renames knownShapes innerTy of
                 Just { structName, isInline: true } -> gateMaybe (MaybeInnerInlineRecord structName)
                 Just { structName, isInline: false } -> gateMaybe (MaybeInnerBoxedRecord structName)
                 Nothing ->
                   if isNativeBytesType innerTy then gateMaybe MaybeInnerValue
                   else
                     let normInner = normalizeUnboxedFieldTy valueEnums modNameStr globalClassFields innerTy
                     in if unwrapType normInner == Any then gateMaybe MaybeInnerValue
                        else gateMaybe (MaybeInnerNative normInner)
             else EnumFieldDefault
        Record (Row _ Nothing) ->
          case classifyClosedRecord typedLayouts renames knownShapes fieldTy of
            Just { structName, isInline: true } -> EnumFieldInlineRecord structName
            Just { structName, isInline: false } -> EnumFieldBoxedRecord structName
            Nothing -> EnumFieldDefault
        Array elemTy ->
          if isSafeBoxedArrayElem typedLayouts renames knownShapes elemTy then EnumFieldBoxedArray
          else EnumFieldDefault
        _ -> EnumFieldDefault

lookupEnumFieldKind
  :: Boolean
  -> TypedRecordLayouts
  -> Map String String
  -> Set String
  -> ValueEnums
  -> Map String ExprType
  -> Map String (Array (Tuple String ExprType))
  -> String
  -> String
  -> String
  -> Int
  -> EnumFieldKind
lookupEnumFieldKind devMode typedLayouts renames knownShapes valueEnums aritiesMap globalClassFields modNameStr rawTyName rawCtorName fieldIdx =
  if not (isEligibleEnumForUnboxedFields devMode typedLayouts valueEnums globalClassFields modNameStr rawTyName) then
    EnumFieldDefault
  else
    case Map.lookup (modNameStr <> "_" <> sanitizeIdent rawCtorName) aritiesMap >>= \cTy -> Array.index (extractAllArgTypes cTy) fieldIdx of
      Just fTy -> classifyEnumField devMode typedLayouts renames knownShapes valueEnums aritiesMap globalClassFields modNameStr rawTyName rawCtorName fieldIdx fTy
      Nothing -> EnumFieldDefault

lookupEnumFieldKindCtx
  :: ReuseContext
  -> Map String String
  -> ValueEnums
  -> Map String ExprType
  -> Map String (Array (Tuple String ExprType))
  -> String
  -> String
  -> String
  -> Int
  -> EnumFieldKind
lookupEnumFieldKindCtx rc renames valueEnums aritiesMap globalClassFields =
  lookupEnumFieldKind rc.devMode rc.typedRecordLayouts renames rc.knownRecordShapes valueEnums aritiesMap globalClassFields

ctorHasUnboxedFields
  :: ReuseContext
  -> Map String String
  -> ValueEnums
  -> Map String ExprType
  -> Map String (Array (Tuple String ExprType))
  -> String
  -> String
  -> String
  -> Boolean
ctorHasUnboxedFields rc renames valueEnums aritiesMap globalClassFields modNameStr rawTyName rawCtorName =
  if not (isEligibleEnumForUnboxedFields rc.devMode rc.typedRecordLayouts valueEnums globalClassFields modNameStr rawTyName) then
    false
  else
    case Map.lookup (modNameStr <> "_" <> sanitizeIdent rawCtorName) aritiesMap of
      Nothing -> false
      Just cTy -> Array.any identity (Array.mapWithIndex (\idx fTy -> classifyEnumField rc.devMode rc.typedRecordLayouts renames rc.knownRecordShapes valueEnums aritiesMap globalClassFields modNameStr rawTyName rawCtorName idx fTy /= EnumFieldDefault) (extractAllArgTypes cTy))

declHasUnboxedFields
  :: Boolean
  -> TypedRecordLayouts
  -> Map String String
  -> Set String
  -> ValueEnums
  -> Map String ExprType
  -> Map String (Array (Tuple String ExprType))
  -> String
  -> DataDecl
  -> Boolean
declHasUnboxedFields devMode typedLayouts renames knownShapes valueEnums aritiesMap globalClassFields modNameStr decl =
  if not (isEligibleEnumForUnboxedFields devMode typedLayouts valueEnums globalClassFields modNameStr decl.name) then
    false
  else
    Array.any (\ctor -> Array.any identity (Array.mapWithIndex (\idx fTy -> classifyEnumField devMode typedLayouts renames knownShapes valueEnums aritiesMap globalClassFields modNameStr decl.name ctor.name idx fTy /= EnumFieldDefault) ctor.fields)) decl.constructors

ownedFieldsHasUnboxed
  :: forall r
   . ReuseContext
  -> Map String String
  -> ValueEnums
  -> Map String ExprType
  -> Map String (Array (Tuple String ExprType))
  -> String
  -> { nativeType :: String, constructorName :: String | r }
  -> Boolean
ownedFieldsHasUnboxed rc renames valueEnums aritiesMap globalClassFields currentMod fields =
  case String.stripPrefix (Pattern "crate::") fields.nativeType of
    Just tyNm -> ctorHasUnboxedFields rc renames valueEnums aritiesMap globalClassFields currentMod tyNm fields.constructorName
    Nothing -> case String.stripPrefix (Pattern "Purs_") fields.nativeType of
      Just rest -> case SCU.indexOf (Pattern "::") rest of
        Just sep ->
          let mn = SCU.slice 0 sep rest
              tyNm = SCU.drop (sep + 2) rest
          in ctorHasUnboxedFields rc renames valueEnums aritiesMap globalClassFields mn tyNm fields.constructorName
        Nothing -> false
      Nothing -> false

enumFieldRustType :: ValueEnums -> String -> EnumFieldKind -> ExprType -> String
enumFieldRustType valueEnums currentMod kind fieldTy = case kind of
  EnumFieldDefault -> codegenExprTypeWithValueEnums valueEnums currentMod false fieldTy
  EnumFieldMaybe inner -> "std::option::Option<" <> maybeInnerRustType valueEnums currentMod inner <> ">"
  EnumFieldInlineRecord sn -> "purust_core::" <> sn
  EnumFieldBoxedRecord sn -> "perceus_ptr::PerceusPtr<purust_core::" <> sn <> ">"
  EnumFieldBoxedArray -> "std::option::Option<perceus_ptr::PerceusPtr<Vec<crate::UnknownType>>>"

maybeInnerRustType :: ValueEnums -> String -> EnumMaybeInner -> String
maybeInnerRustType valueEnums currentMod = case _ of
  MaybeInnerNative innerTy -> codegenExprTypeWithValueEnums valueEnums currentMod false innerTy
  MaybeInnerInlineRecord sn -> "purust_core::" <> sn
  MaybeInnerBoxedRecord sn -> "perceus_ptr::PerceusPtr<purust_core::" <> sn <> ">"
  MaybeInnerValue -> "crate::UnknownType"

enumFieldTakeDummy :: EnumFieldKind -> Maybe String
enumFieldTakeDummy = case _ of
  EnumFieldDefault -> Nothing
  EnumFieldMaybe _ -> Just "std::option::Option::None"
  EnumFieldInlineRecord sn -> Just ("purust_core::" <> sn <> "::default()")
  EnumFieldBoxedRecord _ -> Nothing
  EnumFieldBoxedArray -> Just "std::option::Option::None"

enumFieldIsCopy :: ValueEnums -> String -> EnumFieldKind -> Boolean
enumFieldIsCopy valueEnums currentMod = case _ of
  EnumFieldDefault -> false
  EnumFieldInlineRecord _ -> true
  EnumFieldBoxedRecord _ -> false
  EnumFieldBoxedArray -> false
  EnumFieldMaybe (MaybeInnerInlineRecord _) -> true
  EnumFieldMaybe (MaybeInnerNative innerTy) -> copyScalarType valueEnums currentMod innerTy
  EnumFieldMaybe _ -> false

enumFieldMaybeInnerUnboxedTy :: EnumMaybeInner -> ExprType
enumFieldMaybeInnerUnboxedTy = case _ of
  MaybeInnerNative innerTy -> innerTy
  MaybeInnerInlineRecord _ -> Any
  MaybeInnerBoxedRecord _ -> Any
  MaybeInnerValue -> Any

inlineRecordFromValue :: String -> String -> String
inlineRecordFromValue sn valExpr =
  "{ let __ef_v = " <> valExpr <> "; if let std::option::Option::Some(__ef_r) = purust_core::" <> sn <> "::borrow_from_value(__ef_v.resolve()) { *__ef_r } else { *__ef_v.__purust_materialize_" <> sn <> "() } }"

enumFieldMaybeInnerBoxedStore
  :: Map String String
  -> ValueEnums
  -> Map String (Array (Tuple String ExprType))
  -> String
  -> EnumMaybeInner
  -> String
  -> String
enumFieldMaybeInnerBoxedStore renames valueEnums globalClassFields currentMod inner valExpr = case inner of
  MaybeInnerNative innerTy -> boxUnbox renames valueEnums globalClassFields currentMod innerTy Any valExpr
  MaybeInnerInlineRecord sn -> inlineRecordFromValue sn valExpr
  MaybeInnerBoxedRecord sn -> "purust_core::" <> sn <> "::into_perceus_from_value(" <> valExpr <> ")"
  MaybeInnerValue -> valExpr

enumFieldStoreFromAbi
  :: Map String String
  -> ValueEnums
  -> Map String (Array (Tuple String ExprType))
  -> String
  -> EnumFieldKind
  -> String
  -> String
enumFieldStoreFromAbi renames valueEnums globalClassFields currentMod kind abiExpr =
  let maybePrefix = if currentMod == "Data_Maybe" then "crate::" else "Purs_Data_Maybe::"
  in case kind of
    EnumFieldDefault -> abiExpr
    EnumFieldMaybe inner ->
      let ownConv = enumFieldMaybeInnerBoxedStore renames valueEnums globalClassFields currentMod inner "__ef_mv"
          refConv = enumFieldMaybeInnerBoxedStore renames valueEnums globalClassFields currentMod inner "(__ef_mv).clone()"
      in "{ match std::rc::Rc::try_unwrap(" <> abiExpr <> ") { std::result::Result::Ok(" <> maybePrefix <> "Maybe::Just(__ef_mv)) => std::option::Option::Some(" <> ownConv <> "), std::result::Result::Ok(" <> maybePrefix <> "Maybe::Nothing) => std::option::Option::None, std::result::Result::Err(__ef_rc) => match __ef_rc.as_ref() { " <> maybePrefix <> "Maybe::Just(__ef_mv) => std::option::Option::Some(" <> refConv <> "), " <> maybePrefix <> "Maybe::Nothing => std::option::Option::None } } }"
    EnumFieldInlineRecord sn -> inlineRecordFromValue sn abiExpr
    EnumFieldBoxedRecord sn -> "purust_core::" <> sn <> "::into_perceus_from_value(" <> abiExpr <> ")"
    EnumFieldBoxedArray -> "(" <> abiExpr <> ").into_boxed_array_opt()"

maybeInnerRefToAny
  :: Map String String
  -> ValueEnums
  -> Map String (Array (Tuple String ExprType))
  -> String
  -> EnumMaybeInner
  -> String
  -> String
maybeInnerRefToAny renames valueEnums globalClassFields currentMod inner vRef = case inner of
  MaybeInnerNative innerTy ->
    let v = if copyScalarType valueEnums currentMod innerTy then "*" <> vRef else vRef <> ".clone()"
    in boxUnbox renames valueEnums globalClassFields currentMod Any innerTy v
  MaybeInnerInlineRecord sn -> "purust_core::" <> sn <> "::into_value(*" <> vRef <> ")"
  MaybeInnerBoxedRecord sn -> "purust_core::" <> sn <> "::from_perceus_into_value(" <> vRef <> ".clone())"
  MaybeInnerValue -> vRef <> ".clone()"

maybeInnerMoveToAny
  :: Map String String
  -> ValueEnums
  -> Map String (Array (Tuple String ExprType))
  -> String
  -> EnumMaybeInner
  -> String
  -> String
maybeInnerMoveToAny renames valueEnums globalClassFields currentMod inner vOwn = case inner of
  MaybeInnerNative innerTy -> boxUnbox renames valueEnums globalClassFields currentMod Any innerTy vOwn
  MaybeInnerInlineRecord sn -> "purust_core::" <> sn <> "::into_value(" <> vOwn <> ")"
  MaybeInnerBoxedRecord sn -> "purust_core::" <> sn <> "::from_perceus_into_value(" <> vOwn <> ")"
  MaybeInnerValue -> vOwn

enumFieldReadToAbi
  :: Map String String
  -> ValueEnums
  -> Map String (Array (Tuple String ExprType))
  -> String
  -> EnumFieldKind
  -> String
  -> String
enumFieldReadToAbi renames valueEnums globalClassFields currentMod kind fRef =
  let maybePrefix = if currentMod == "Data_Maybe" then "crate::" else "Purs_Data_Maybe::"
  in case kind of
    EnumFieldDefault -> fRef <> ".clone()"
    EnumFieldMaybe inner ->
      "match " <> fRef <> " { std::option::Option::Some(ref __ef_v) => std::rc::Rc::new(" <> maybePrefix <> "Maybe::Just(" <> maybeInnerRefToAny renames valueEnums globalClassFields currentMod inner "__ef_v" <> ")), std::option::Option::None => " <> maybePrefix <> "Maybe::__purust_ctor_Nothing() }"
    EnumFieldInlineRecord sn -> "purust_core::" <> sn <> "::into_value(*" <> fRef <> ")"
    EnumFieldBoxedRecord sn -> "purust_core::" <> sn <> "::from_perceus_into_value(" <> fRef <> ".clone())"
    EnumFieldBoxedArray -> "purust_core::Value::from_boxed_array_opt_ref(" <> fRef <> ")"

enumFieldMoveToAbi
  :: Map String String
  -> ValueEnums
  -> Map String (Array (Tuple String ExprType))
  -> String
  -> EnumFieldKind
  -> String
  -> String
enumFieldMoveToAbi renames valueEnums globalClassFields currentMod kind fOwn =
  let maybePrefix = if currentMod == "Data_Maybe" then "crate::" else "Purs_Data_Maybe::"
  in case kind of
    EnumFieldDefault -> fOwn
    EnumFieldMaybe inner ->
      "match " <> fOwn <> " { std::option::Option::Some(__ef_v) => std::rc::Rc::new(" <> maybePrefix <> "Maybe::Just(" <> maybeInnerMoveToAny renames valueEnums globalClassFields currentMod inner "__ef_v" <> ")), std::option::Option::None => " <> maybePrefix <> "Maybe::__purust_ctor_Nothing() }"
    EnumFieldInlineRecord sn -> "purust_core::" <> sn <> "::into_value(" <> fOwn <> ")"
    EnumFieldBoxedRecord sn -> "purust_core::" <> sn <> "::from_perceus_into_value(" <> fOwn <> ")"
    EnumFieldBoxedArray -> "purust_core::Value::from_boxed_array_opt(" <> fOwn <> ")"

enumFieldReadToUnboxedMaybe
  :: Map String String
  -> ValueEnums
  -> Map String (Array (Tuple String ExprType))
  -> String
  -> EnumMaybeInner
  -> ExprType
  -> String
  -> String
enumFieldReadToUnboxedMaybe renames valueEnums globalClassFields currentMod inner dstTy fRef =
  let dstRepr = codegenExprTypeWithValueEnums valueEnums currentMod true dstTy
  in case inner of
    MaybeInnerNative innerTy ->
      let srcRepr = codegenExprTypeWithValueEnums valueEnums currentMod false innerTy
          isCopy = copyScalarType valueEnums currentMod innerTy
      in if srcRepr == dstRepr then
           if isCopy then "*" <> fRef else fRef <> ".clone()"
         else
           let vExpr = if isCopy then "*__ef_v" else "__ef_v.clone()"
           in "match " <> fRef <> " { std::option::Option::Some(ref __ef_v) => std::option::Option::Some(" <> boxUnbox renames valueEnums globalClassFields currentMod dstTy innerTy vExpr <> "), std::option::Option::None => std::option::Option::None }"
    _ ->
      let toDst = boxUnbox renames valueEnums globalClassFields currentMod dstTy Any (maybeInnerRefToAny renames valueEnums globalClassFields currentMod inner "__ef_v")
      in "match " <> fRef <> " { std::option::Option::Some(ref __ef_v) => std::option::Option::Some(" <> toDst <> "), std::option::Option::None => std::option::Option::None }"

enumFieldMoveToUnboxedMaybe
  :: Map String String
  -> ValueEnums
  -> Map String (Array (Tuple String ExprType))
  -> String
  -> EnumMaybeInner
  -> ExprType
  -> String
  -> String
enumFieldMoveToUnboxedMaybe renames valueEnums globalClassFields currentMod inner dstTy fOwn =
  let dstRepr = codegenExprTypeWithValueEnums valueEnums currentMod true dstTy
  in case inner of
    MaybeInnerNative innerTy ->
      let srcRepr = codegenExprTypeWithValueEnums valueEnums currentMod false innerTy
      in if srcRepr == dstRepr then fOwn
         else "match " <> fOwn <> " { std::option::Option::Some(__ef_v) => std::option::Option::Some(" <> boxUnbox renames valueEnums globalClassFields currentMod dstTy innerTy "__ef_v" <> "), std::option::Option::None => std::option::Option::None }"
    _ ->
      let toDst = boxUnbox renames valueEnums globalClassFields currentMod dstTy Any (maybeInnerMoveToAny renames valueEnums globalClassFields currentMod inner "__ef_v")
      in "match " <> fOwn <> " { std::option::Option::Some(__ef_v) => std::option::Option::Some(" <> toDst <> "), std::option::Option::None => std::option::Option::None }"

enumFieldReadMaybePayloadRef
  :: Map String String
  -> ValueEnums
  -> Map String (Array (Tuple String ExprType))
  -> String
  -> EnumMaybeInner
  -> String
  -> String
enumFieldReadMaybePayloadRef renames valueEnums globalClassFields currentMod inner fRef =
  "match " <> fRef <> " { std::option::Option::Some(ref __ef_v) => " <> maybeInnerRefToAny renames valueEnums globalClassFields currentMod inner "__ef_v" <> ", std::option::Option::None => unreachable!() }"

enumFieldMoveMaybePayload
  :: Map String String
  -> ValueEnums
  -> Map String (Array (Tuple String ExprType))
  -> String
  -> EnumMaybeInner
  -> String
  -> String
enumFieldMoveMaybePayload renames valueEnums globalClassFields currentMod inner fOwn =
  "match " <> fOwn <> " { std::option::Option::Some(__ef_v) => " <> maybeInnerMoveToAny renames valueEnums globalClassFields currentMod inner "__ef_v" <> ", std::option::Option::None => unreachable!() }"

-- | Direct zero-downcast read of property `k` from a borrowed `&Record_*` or
-- | `&PerceusPtr<Record_*>` field stored unboxed inside a `pub enum`.
enumFieldReadRecordProp
  :: TypedRecordLayouts
  -> Map String String
  -> ValueEnums
  -> Map String (Array (Tuple String ExprType))
  -> String
  -> Maybe UnboxedRetKind
  -> String
  -> String
  -> ExprType
  -> String
  -> String
enumFieldReadRecordProp typedLayouts renames valueEnums globalClassFields currentMod targetUnboxedRet structName k resultTy ptrVar =
  let fIdent = recordFieldIdent renames k
  in case lookupRecordFieldKind typedLayouts structName k of
    Just (FieldRecord childSn _ _)
      | targetUnboxedRet == Just (UnboxedClosedRecord childSn) ->
          "(" <> ptrVar <> "." <> fIdent <> ")"
    Just fk ->
      if fieldKindMatchesType fk resultTy then fieldKindReadExpr currentMod fk (ptrVar <> "." <> fIdent)
      else boxUnbox renames valueEnums globalClassFields currentMod resultTy Any (fieldKindBoxExpr fk (ptrVar <> "." <> fIdent))
    Nothing -> case lookupRecordRefFieldKind typedLayouts structName k of
      Just FieldString ->
        if unwrapType resultTy == String then ptrVar <> "." <> fIdent <> ".clone()"
        else boxUnbox renames valueEnums globalClassFields currentMod resultTy Any ("purust_core::Value::SharedString(" <> ptrVar <> "." <> fIdent <> ".clone())")
      Just (FieldBoxedRecord childSn)
        | targetUnboxedRet == Just (UnboxedClosedRecord childSn) ->
            "(**" <> ptrVar <> "." <> fIdent <> ".as_ref().unwrap()).clone()"
      Just FieldPerceus
        | resRepr <- codegenExprTypeWithValueEnums valueEnums currentMod false resultTy
        , String.indexOf (Pattern "std::rc::Rc<") resRepr == Just 0
        , SCU.takeRight 1 resRepr == ">" ->
            ptrVar <> "." <> fIdent <> ".as_ref().unwrap().downcast_perceus_ref::<" <> SCU.dropRight 1 (SCU.drop 12 resRepr) <> ">().unwrap().clone()"
      Just rk ->
        boxUnbox renames valueEnums globalClassFields currentMod resultTy Any (refFieldBoxExpr rk (ptrVar <> "." <> fIdent))
      Nothing -> case unwrapType resultTy of
        Int -> ptrVar <> "." <> fIdent <> ".as_ref().unwrap().unwrap_int()"
        Number -> ptrVar <> "." <> fIdent <> ".as_ref().unwrap().unwrap_number()"
        Boolean -> ptrVar <> "." <> fIdent <> ".as_ref().unwrap().unwrap_bool()"
        Char -> ptrVar <> "." <> fIdent <> ".as_ref().unwrap().unwrap_char()"
        String -> ptrVar <> "." <> fIdent <> ".as_ref().unwrap().unwrap_purs_string()"
        _ -> boxUnbox renames valueEnums globalClassFields currentMod resultTy Any (ptrVar <> "." <> fIdent <> ".as_ref().unwrap().clone()")
