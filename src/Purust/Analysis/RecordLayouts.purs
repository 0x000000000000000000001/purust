-- | Whole-program uniform-scalar and nested closed-record layout analysis.
-- |
-- | Closed record structs (`Record_<fields>`) normally store every field as
-- | `Option<UnknownType>` (32 bytes per field + enum drop glue). When every
-- | closed occurrence of a record shape `S` agrees on a single unboxed scalar
-- | type (`Int`/`Number`/`Boolean`/`Char`, nullary `ValueEnum` with <= 255
-- | constructors, or an acyclic all-`Copy` closed child record <= 64 bytes
-- | up to depth 4) and `S` is not a class dictionary or FFI-exposed struct,
-- | we store `f` directly as `i32`/`f64`/`bool`/`char`/`u8`/`Record_<child>`.
-- | When every field of `S` is unboxed, `Record_<S>` also derives `Copy` with
-- | zero `Drop` glue, and structs <= 16 bytes live inline inside 24-byte `Value`.
module Purust.Analysis.RecordLayouts
  ( RecordFieldKind(..)
  , RecordRefFieldKind(..)
  , TypedRecordLayouts(..)
  , emptyTypedRecordLayouts
  , fromCopyLayouts
  , copyLayoutsOf
  , refLayoutsOf
  , TypeVisitSet
  , newTypeVisitSet
  , markVisitedType
  , maxInlineValueRecordBytes
  , maxEmbeddedRecordFieldBytes
  , maxEmbeddedRecordDepth
  , maxStackRecordBytes
  , computeTypedRecordLayouts
  , computeTypedRecordLayoutsWith
  , lookupRecordFieldKind
  , lookupRecordRefFieldKind
  , hasAnyRefFields
  , referencedBoxedRecordTargets
  , fieldKindExprType
  , fieldKindMatchesType
  , fieldKindRustType
  , fieldKindBoxExpr
  , fieldKindCoreBoxExpr
  , fieldKindUnwrapFromValue
  , fieldKindStoreFromValue
  , fieldKindReadExpr
  , fieldKindStoreExpr
  , refFieldRustType
  , refFieldCoreBoxExpr
  , refFieldBoxExpr
  , refFieldTakeBoxExpr
  , refFieldClearStmt
  , refFieldStoreFromValue
  , scalarRecordFieldKind
  , specializedRecordStructName
  , resolveSpecializedRecordStruct
  , specializedShapesFromLayouts
  , valueEnumFieldsFromLayouts
  , matchesTargetRecordStruct
  , recordStackBytes
  , isStackEligibleRecord
  , isAllCopyRecord
  , isFlatArrayRecord
  , isInlineCopyRecord
  ) where

import Prelude

import Data.Array as Array
import Data.Foldable (foldl)
import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe)
import Data.Newtype (unwrap)
import Data.Set (Set)
import Data.Set as Set
import Data.String as String
import Data.String.Pattern (Pattern(..), Replacement(..))
import Data.Traversable (traverse)
import Data.Tuple (Tuple(..))
import PureScript.Backend.Optimizer.CoreFn (Ann(..), Bind(..), Binder(..), Binding(..), CaseAlternative(..), CaseGuard(..), Expr(..), ExprType(..), Guard(..), Ident, Literal(..), Module(..), ModuleName(..), Prop(..), Qualified(..))
import Purust.CodeGen.TypeRepr.Names (sanitizeIdentPure)
import Purust.DataLayout (isNullaryEnum)
import Purust.Frontend.MuHost as MuHost
import Purust.PerceusLowering as PerceusLowering

foreign import data TypeVisitSet :: Type
foreign import newTypeVisitSet :: Int -> TypeVisitSet
foreign import markVisitedType :: TypeVisitSet -> Boolean -> ExprType -> Boolean

-- | Intrinsic physical layout bounds (no arbitrary field-count thresholds):
-- | - `maxInlineValueRecordBytes = 16`: keeps `size_of::<Value>() == 24` on 64-bit
-- |   (8-byte discriminant/align + 16-byte payload).
-- | - `maxEmbeddedRecordFieldBytes = 64`: one L1 cache line on Apple Silicon / x86_64
-- |   for embedding all-`Copy` child closed records (`Lane` 8B, `Pt` 16B, `Vec4` 32B).
-- | - `maxEmbeddedRecordDepth = 4`: bounded acyclic fixpoint depth for nested structs.
-- | - `maxStackRecordBytes = 2048`: half an OS 4 KiB stack guard page, avoiding
-- |   `__chkstk` probes while covering up to 512 `Int` or 64 boxed-`Value` fields.
maxInlineValueRecordBytes :: Int
maxInlineValueRecordBytes = 16

maxEmbeddedRecordFieldBytes :: Int
maxEmbeddedRecordFieldBytes = 64

maxEmbeddedRecordDepth :: Int
maxEmbeddedRecordDepth = 4

maxStackRecordBytes :: Int
maxStackRecordBytes = 2048

data RecordFieldKind
  = FieldInt
  | FieldNumber
  | FieldFloat32
  | FieldBoolean
  | FieldChar
  | FieldValueEnum String String Int
  | FieldRecord String Int Int

derive instance eqRecordFieldKind :: Eq RecordFieldKind
derive instance ordRecordFieldKind :: Ord RecordFieldKind

data RecordRefFieldKind
  = FieldString
  | FieldBoxedRecord String
  | FieldPerceus

derive instance eqRecordRefFieldKind :: Eq RecordRefFieldKind
derive instance ordRecordRefFieldKind :: Ord RecordRefFieldKind

-- | Keyed by Rust struct name (e.g. `"Record_mass_vx_vy_vz_x_y_z"`) ->
-- | PureScript field label -> uniform unboxed Copy field kind (`copy`) or
-- | uniform unboxed non-Copy owned carrier (`ref`). The two maps are strictly
-- | disjoint per `(structName, field)`.
newtype TypedRecordLayouts = TypedRecordLayouts
  { copy :: Map String (Map String RecordFieldKind)
  , ref :: Map String (Map String RecordRefFieldKind)
  }

emptyTypedRecordLayouts :: TypedRecordLayouts
emptyTypedRecordLayouts = TypedRecordLayouts { copy: Map.empty, ref: Map.empty }

fromCopyLayouts :: Map String (Map String RecordFieldKind) -> TypedRecordLayouts
fromCopyLayouts copy = TypedRecordLayouts { copy, ref: Map.empty }

copyLayoutsOf :: TypedRecordLayouts -> Map String (Map String RecordFieldKind)
copyLayoutsOf (TypedRecordLayouts r) = r.copy

refLayoutsOf :: TypedRecordLayouts -> Map String (Map String RecordRefFieldKind)
refLayoutsOf (TypedRecordLayouts r) = r.ref

lookupRecordFieldKind :: TypedRecordLayouts -> String -> String -> Maybe RecordFieldKind
lookupRecordFieldKind (TypedRecordLayouts r) structName field =
  Map.lookup structName r.copy >>= Map.lookup field

lookupRecordRefFieldKind :: TypedRecordLayouts -> String -> String -> Maybe RecordRefFieldKind
lookupRecordRefFieldKind (TypedRecordLayouts r) structName field =
  Map.lookup structName r.ref >>= Map.lookup field

hasAnyRefFields :: TypedRecordLayouts -> String -> Boolean
hasAnyRefFields (TypedRecordLayouts r) structName = case Map.lookup structName r.ref of
  Just fm -> not (Map.isEmpty fm)
  Nothing -> false

referencedBoxedRecordTargets :: TypedRecordLayouts -> Set String
referencedBoxedRecordTargets (TypedRecordLayouts r) =
  foldl (\acc fm ->
    foldl (\s rk -> case rk of
      FieldBoxedRecord sn -> Set.insert sn s
      _ -> s
    ) acc (Map.values fm)
  ) Set.empty (Map.values r.ref)

refFieldRustType :: RecordRefFieldKind -> String
refFieldRustType = case _ of
  FieldString -> "PursString"
  FieldBoxedRecord sn -> "Option<perceus_ptr::PerceusPtr<" <> sn <> ">>"
  FieldPerceus -> "Option<PurustPerceus>"

refFieldCoreBoxExpr :: RecordRefFieldKind -> String -> String
refFieldCoreBoxExpr kind expr = case kind of
  FieldString -> "Value::SharedString((" <> expr <> ").clone())"
  FieldBoxedRecord sn -> sn <> "::from_perceus_into_value((" <> expr <> ").as_ref().unwrap().clone())"
  FieldPerceus -> "Value::FastPerceus((" <> expr <> ").as_ref().unwrap().clone())"

refFieldBoxExpr :: RecordRefFieldKind -> String -> String
refFieldBoxExpr kind expr = case kind of
  FieldString -> "purust_core::Value::SharedString((" <> expr <> ").clone())"
  FieldBoxedRecord sn -> "purust_core::" <> sn <> "::from_perceus_into_value((" <> expr <> ").as_ref().unwrap().clone())"
  FieldPerceus -> "purust_core::Value::FastPerceus((" <> expr <> ").as_ref().unwrap().clone())"

refFieldTakeBoxExpr :: RecordRefFieldKind -> String -> String
refFieldTakeBoxExpr kind expr = case kind of
  FieldString -> "purust_core::Value::SharedString(std::mem::take(&mut " <> expr <> "))"
  FieldBoxedRecord sn -> "purust_core::" <> sn <> "::from_perceus_into_value((" <> expr <> ").take().unwrap())"
  FieldPerceus -> "purust_core::Value::FastPerceus((" <> expr <> ").take().unwrap())"

refFieldClearStmt :: RecordRefFieldKind -> String -> String
refFieldClearStmt kind expr = case kind of
  FieldString -> expr <> " = purust_core::PursString::EMPTY;"
  FieldBoxedRecord _ -> expr <> " = std::option::Option::None;"
  FieldPerceus -> expr <> " = std::option::Option::None;"

refFieldStoreFromValue :: RecordRefFieldKind -> String -> String
refFieldStoreFromValue kind valExpr = case kind of
  FieldString -> "(" <> valExpr <> ").into_purs_string()"
  FieldBoxedRecord sn -> "std::option::Option::Some(purust_core::" <> sn <> "::into_perceus_from_value(" <> valExpr <> "))"
  FieldPerceus -> "std::option::Option::Some((" <> valExpr <> ").into_purust_perceus())"

refFieldByteSize :: RecordRefFieldKind -> Int
refFieldByteSize = case _ of
  FieldString -> 16
  FieldBoxedRecord _ -> 8
  FieldPerceus -> 16

peelFieldType :: ExprType -> ExprType
peelFieldType = case _ of
  ForAll _ t -> peelFieldType t
  ConstrainedType _ t -> peelFieldType t
  TypeApp t _ -> peelFieldType t
  t -> t

isFloat32FieldTy :: ExprType -> Boolean
isFloat32FieldTy ty = case peelFieldType ty of
  ADT className fqn _ ->
    let mn = String.replaceAll (Pattern ".") (Replacement "_") (String.joinWith "_" (Array.dropEnd 1 fqn))
        cn = fromMaybe className (Array.last fqn)
    in mn == "Data_Float32" && cn == "Float32"
  _ -> false

fieldKindExprType :: RecordFieldKind -> ExprType
fieldKindExprType = case _ of
  FieldInt -> Int
  FieldNumber -> Number
  FieldFloat32 -> ADT "Float32" [ "Data", "Float32", "Float32" ] []
  FieldBoolean -> Boolean
  FieldChar -> Char
  FieldValueEnum modName enumName _ -> ADT enumName [ modName, enumName ] []
  FieldRecord _ _ _ -> Any

fieldKindMatchesType :: RecordFieldKind -> ExprType -> Boolean
fieldKindMatchesType fk ty = case fk, peelFieldType ty of
  FieldInt, Int -> true
  FieldNumber, Number -> true
  FieldFloat32, t | isFloat32FieldTy t -> true
  FieldBoolean, Boolean -> true
  FieldChar, Char -> true
  FieldValueEnum modName enumName _, ADT className fqn _ ->
    let mn = String.replaceAll (Pattern ".") (Replacement "_") (String.joinWith "_" (Array.dropEnd 1 fqn))
        cn = fromMaybe className (Array.last fqn)
    in mn == modName && cn == enumName
  FieldRecord _ _ _, _ -> false
  _, _ -> false

fieldKindRustType :: RecordFieldKind -> String
fieldKindRustType = case _ of
  FieldInt -> "i32"
  FieldNumber -> "f64"
  FieldFloat32 -> "f32"
  FieldBoolean -> "bool"
  FieldChar -> "char"
  FieldValueEnum _ _ _ -> "u8"
  FieldRecord sn _ _ -> sn

valueEnumRustPath :: String -> String -> String -> String
valueEnumRustPath currentMod modName enumName =
  (if modName == currentMod then "crate::" else "Purs_" <> modName <> "::") <> sanitizeIdentPure enumName

fieldKindReadExpr :: String -> RecordFieldKind -> String -> String
fieldKindReadExpr currentMod kind expr = case kind of
  FieldInt -> "((" <> expr <> ") as i64)"
  FieldValueEnum modName enumName _ ->
    valueEnumRustPath currentMod modName enumName <> "::__purust_from_u8(" <> expr <> ")"
  FieldRecord sn _ _ ->
    "purust_core::" <> sn <> "::into_value(" <> expr <> ")"
  _ -> expr

fieldKindStoreExpr :: RecordFieldKind -> String -> String
fieldKindStoreExpr kind expr = case kind of
  FieldInt -> "((" <> expr <> ") as i32)"
  FieldValueEnum _ _ _ -> "((" <> expr <> ") as u8)"
  FieldRecord sn _ _ -> fieldKindStoreFromValue (FieldRecord sn 0 0) expr
  _ -> expr

fieldKindCoreBoxExpr :: RecordFieldKind -> String -> String
fieldKindCoreBoxExpr kind expr = case kind of
  FieldInt -> "Value::Int((" <> expr <> ") as i64)"
  FieldNumber -> "Value::Number(" <> expr <> ")"
  FieldFloat32 -> "Value::Float32(" <> expr <> ")"
  FieldBoolean -> "Value::Bool(" <> expr <> ")"
  FieldChar -> "Value::Char(" <> expr <> ")"
  FieldValueEnum _ _ enumId -> "__purust_box_value_enum(" <> show enumId <> ", " <> expr <> ")"
  FieldRecord sn _ _ -> sn <> "::into_value(" <> expr <> ")"

fieldKindBoxExpr :: RecordFieldKind -> String -> String
fieldKindBoxExpr kind expr = "purust_core::" <> fieldKindCoreBoxExpr kind expr

fieldKindUnwrapFromValue :: String -> RecordFieldKind -> String -> String
fieldKindUnwrapFromValue currentMod kind valExpr = case kind of
  FieldInt -> "(" <> valExpr <> ").unwrap_int()"
  FieldNumber -> "(" <> valExpr <> ").unwrap_number()"
  FieldFloat32 -> "(" <> valExpr <> ").unwrap_float32()"
  FieldBoolean -> "(" <> valExpr <> ").unwrap_bool()"
  FieldChar -> "(" <> valExpr <> ").unwrap_char()"
  FieldValueEnum modName enumName _ ->
    "*(" <> valExpr <> ").unwrap_class::<" <> valueEnumRustPath currentMod modName enumName <> ">()"
  FieldRecord _ _ _ -> valExpr

fieldKindStoreFromValue :: RecordFieldKind -> String -> String
fieldKindStoreFromValue kind valExpr = case kind of
  FieldInt -> "((" <> valExpr <> ").unwrap_int() as i32)"
  FieldNumber -> "(" <> valExpr <> ").unwrap_number()"
  FieldFloat32 -> "(" <> valExpr <> ").unwrap_float32()"
  FieldBoolean -> "(" <> valExpr <> ").unwrap_bool()"
  FieldChar -> "(" <> valExpr <> ").unwrap_char()"
  FieldValueEnum _ _ enumId ->
    "purust_core::__purust_unbox_value_enum(" <> show enumId <> ", &(" <> valExpr <> ")).expect(\"Expected ValueEnum\")"
  FieldRecord sn _ _ ->
    "{ let __frv = " <> valExpr <> "; if let std::option::Option::Some(__frr) = purust_core::" <> sn <> "::borrow_from_value(__frv.resolve()) { *__frr } else { *__frv.__purust_materialize_" <> sn <> "() } }"

fieldKindByteSize :: RecordFieldKind -> Int
fieldKindByteSize = case _ of
  FieldInt -> 4
  FieldNumber -> 8
  FieldFloat32 -> 4
  FieldBoolean -> 1
  FieldChar -> 4
  FieldValueEnum _ _ _ -> 1
  FieldRecord _ bytes _ -> bytes

fieldKindAlign :: RecordFieldKind -> Int
fieldKindAlign = case _ of
  FieldInt -> 4
  FieldNumber -> 8
  FieldFloat32 -> 4
  FieldBoolean -> 1
  FieldChar -> 4
  FieldValueEnum _ _ _ -> 1
  FieldRecord _ _ align -> align

-- | Conservative aligned byte size of a closed record struct on 64-bit Rust.
-- | Unboxed fields use their exact size/alignment; boxed `Option<Value>` fields
-- | count as 32 bytes (align 8).
recordStackBytes :: TypedRecordLayouts -> String -> Array String -> Int
recordStackBytes layouts structName fields =
  if Array.null fields then 0
  else
    let
      step acc f = case lookupRecordFieldKind layouts structName f of
        Just fk -> { raw: acc.raw + fieldKindByteSize fk, maxA: max acc.maxA (fieldKindAlign fk) }
        Nothing -> case lookupRecordRefFieldKind layouts structName f of
          Just rk -> { raw: acc.raw + refFieldByteSize rk, maxA: max acc.maxA 8 }
          Nothing -> { raw: acc.raw + 32, maxA: max acc.maxA 8 }
      st = Array.foldl step { raw: 0, maxA: 1 } fields
    in ((st.raw + st.maxA - 1) / st.maxA) * st.maxA

isStackEligibleRecord :: TypedRecordLayouts -> String -> Array String -> Boolean
isStackEligibleRecord layouts structName fields =
  not (Array.null fields) && recordStackBytes layouts structName fields <= maxStackRecordBytes

isAllCopyRecord :: TypedRecordLayouts -> String -> Array String -> Boolean
isAllCopyRecord layouts structName fields =
  not (Array.null fields) && Array.all (\f -> case lookupRecordFieldKind layouts structName f of
    Just _ -> true
    Nothing -> false) fields

-- | True when a closed record is eligible for flat contiguous `Vec<Record_R>`
-- | array storage (`NativeArrayOwner::FlatRecords`): all fields must be unboxed
-- | `Copy` scalars/records within one 64-byte cache line. Non-`Copy` records
-- | with heap-allocated fields stay in standard `Value::Array` to preserve O(1)
-- | structural sharing, `PhaseArena` storage, and `boxed_array_slice_now()` fast
-- | paths without per-element `get_v` re-boxing.
isFlatArrayRecord :: TypedRecordLayouts -> String -> Array String -> Boolean
isFlatArrayRecord layouts structName fields =
  isAllCopyRecord layouts structName fields && recordStackBytes layouts structName fields <= maxEmbeddedRecordFieldBytes

-- | True when every field of `structName` is an unboxed scalar/record (`Copy`) and
-- | the packed struct fits in `Value`'s existing 16-byte non-niche payload
-- | without growing `size_of::<Value>()` past 24 bytes (on 64-bit).
isInlineCopyRecord :: TypedRecordLayouts -> String -> Array String -> Boolean
isInlineCopyRecord layouts structName fields =
  isAllCopyRecord layouts structName fields && recordStackBytes layouts structName fields <= maxInlineValueRecordBytes

data FieldObs
  = ObsScalar RecordFieldKind
  | ObsString
  | ObsPerceusAdt
  | ObsRecord String (Maybe (Array (Tuple String RecordFieldKind)))
  | ObsConflict

derive instance eqFieldObs :: Eq FieldObs

mergeObs :: FieldObs -> FieldObs -> FieldObs
mergeObs (ObsScalar a) (ObsScalar b) | a == b = ObsScalar a
mergeObs ObsString ObsString = ObsString
mergeObs ObsPerceusAdt ObsPerceusAdt = ObsPerceusAdt
mergeObs (ObsRecord a1 s1) (ObsRecord a2 s2) | a1 == a2 =
  ObsRecord a1 (if s1 == s2 then s1 else Nothing)
mergeObs _ _ = ObsConflict

scalarRecordFieldKind :: ExprType -> Maybe RecordFieldKind
scalarRecordFieldKind = case _ of
  Int -> Just FieldInt
  Number -> Just FieldNumber
  Boolean -> Just FieldBoolean
  Char -> Just FieldChar
  ForAll _ t -> scalarRecordFieldKind t
  TypeApp t _ -> scalarRecordFieldKind t
  t | isFloat32FieldTy t -> Just FieldFloat32
  _ -> Nothing

kindTag :: RecordFieldKind -> String
kindTag = case _ of
  FieldInt -> "I"
  FieldNumber -> "N"
  FieldFloat32 -> "F"
  FieldBoolean -> "B"
  FieldChar -> "C"
  FieldValueEnum m n _ -> "E_" <> m <> "_" <> sanitizeIdentPure n
  FieldRecord sn _ _ -> "R_" <> sn

valueEnumFieldsFromLayouts :: TypedRecordLayouts -> Array { modName :: String, enumName :: String, enumId :: Int }
valueEnumFieldsFromLayouts (TypedRecordLayouts r) =
  let
    collected = foldl (\acc fieldMap ->
      foldl (\a fk -> case fk of
        FieldValueEnum modName enumName enumId -> Map.insert enumId { modName, enumName, enumId } a
        _ -> a
      ) acc (Map.values fieldMap)
    ) Map.empty (Map.values r.copy)
  in
    Array.fromFoldable (Map.values collected)

specializedRecordStructName :: String -> Array RecordFieldKind -> String
specializedRecordStructName baseStructName kinds =
  "Typed" <> baseStructName <> "__" <> String.joinWith "_" (map kindTag kinds)

resolveSpecializedRecordStruct :: TypedRecordLayouts -> String -> Array (Tuple String ExprType) -> String
resolveSpecializedRecordStruct (TypedRecordLayouts r) baseStructName fields =
  let sorted = Array.sortWith (\(Tuple k _) -> k) fields
  in case traverse (\(Tuple _ t) -> scalarRecordFieldKind t) sorted of
    Just kinds | not (Array.null kinds) ->
      let specName = specializedRecordStructName baseStructName kinds
      in if Map.member specName r.copy then specName else baseStructName
    _ -> baseStructName

specializedShapesFromLayouts :: TypedRecordLayouts -> Array { structName :: String, fields :: Array String }
specializedShapesFromLayouts (TypedRecordLayouts r) =
  Array.mapMaybe (\(Tuple structName fieldMap) ->
    if String.take 5 structName == "Typed" then
      Just { structName, fields: Array.fromFoldable (Map.keys fieldMap) }
    else Nothing
  ) (Map.toUnfoldable r.copy)

matchesTargetRecordStruct :: (Array String -> String) -> TypedRecordLayouts -> String -> Array String -> Boolean
matchesTargetRecordStruct structNameOf (TypedRecordLayouts r) targetSn propKeys =
  let baseSn = structNameOf propKeys
  in if baseSn == targetSn then true
     else if String.take 5 targetSn == "Typed" then
       case Map.lookup targetSn r.copy of
         Just fm -> Set.fromFoldable propKeys == Set.fromFoldable (Map.keys fm)
         Nothing -> false
     else false

type CollectState =
  { closedFields :: Map String (Map String FieldObs)
  , blockedStructs :: Set String
  , scalarVariants :: Map String (Set (Array (Tuple String RecordFieldKind)))
  }

computeTypedRecordLayouts
  :: (Array String -> String)
  -> Set String
  -> String
  -> Array (Module Ann)
  -> TypedRecordLayouts
computeTypedRecordLayouts = computeTypedRecordLayoutsWith false Map.empty Set.empty

computeTypedRecordLayoutsWith
  :: Boolean
  -> Map String String
  -> Set String
  -> (Array String -> String)
  -> Set String
  -> String
  -> Array (Module Ann)
  -> TypedRecordLayouts
computeTypedRecordLayoutsWith threaded ffiByMod knownStructNames structNameOf classStructs allFfiContent modules =
  let
    recordFieldObs structName field obs st =
      if Set.member structName st.blockedStructs then st
      else case Map.lookup structName st.closedFields of
        Just curMap -> case Map.lookup field curMap of
          Just prev ->
            let nextObs = mergeObs prev obs
            in if nextObs == prev then st
               else st { closedFields = Map.insert structName (Map.insert field nextObs curMap) st.closedFields }
          Nothing ->
            st { closedFields = Map.insert structName (Map.insert field obs curMap) st.closedFields }
        Nothing ->
          st { closedFields = Map.insert structName (Map.singleton field obs) st.closedFields }

    blockStruct s st =
      if Set.member s st.blockedStructs then st
      else st { blockedStructs = Set.insert s st.blockedStructs }

    recordScalarVariant structName fieldKinds st =
      if Set.member structName st.blockedStructs then st
      else
        let sorted = Array.sortWith (\(Tuple k _) -> k) fieldKinds
        in case Map.lookup structName st.scalarVariants of
          Just curSet | Set.member sorted curSet -> st
          Just curSet -> st { scalarVariants = Map.insert structName (Set.insert sorted curSet) st.scalarVariants }
          Nothing -> st { scalarVariants = Map.insert structName (Set.singleton sorted) st.scalarVariants }

    isSpecialEnumMod mn =
      mn == "Prim" || String.take 5 mn == "Prim_" || String.take 4 mn == "Prim"
        || Array.elem mn
             [ "Effect", "Effect_Exception", "Effect_Console", "Effect_Ref", "Effect_Uncurried"
             , "Control_Monad_ST_Internal", "Data_Array_ST"
             , "Effect_Aff", "Effect_Aff_AVar", "Effect_Aff_Compat"
             , "Foreign", "Promise_Rejection", "Data_Exists"
             , "Data_Variant", "Data_Variant_Internal", "Data_Functor_Variant", "Control_Monad_Free"
             ]

    eligibleValueEnums :: Set (Tuple String String)
    eligibleValueEnums = Array.foldl (\acc (Module m) ->
      let mn = String.replaceAll (Pattern ".") (Replacement "_") (unwrap m.name)
      in if isSpecialEnumMod mn then acc
         else Array.foldl (\a d ->
           if isNullaryEnum d && Array.length d.constructors <= 255 && d.name /= "Void" then
             Set.insert (Tuple mn d.name) a
           else a
         ) acc m.dataDecls
    ) Set.empty modules

    perceusEligibleAdts :: Set String
    perceusEligibleAdts =
      if not threaded then Set.empty
      else PerceusLowering.precomputePerceusTypes $ map (\(Module m) ->
        let dotted = unwrap m.name
            mn = String.replaceAll (Pattern ".") (Replacement "_") dotted
            dataAdts = Array.mapMaybe (\d ->
              if not (isSpecialEnumMod mn) && not (Array.null d.constructors) && d.name /= "Void"
                 && not (mn == "Data_Float32" && d.name == "Float32")
                 && not (isNullaryEnum d && Array.length d.constructors <= 255)
              then Just (sanitizeIdentPure d.name)
              else Nothing
            ) m.dataDecls
            classAdts = map (sanitizeIdentPure <<< _.name) m.classDecls
        in { modKey: mn
           , adts: dataAdts <> classAdts
           , ffiContent: fromMaybe "" (Map.lookup dotted ffiByMod)
           }
      ) modules

    eligiblePerceusData :: Set (Tuple String String)
    eligiblePerceusData =
      if not threaded || Set.isEmpty perceusEligibleAdts then Set.empty
      else Array.foldl (\acc (Module m) ->
        let mn = String.replaceAll (Pattern ".") (Replacement "_") (unwrap m.name)
        in if isSpecialEnumMod mn || mn == "Data_ArrayBuffer_Types" then acc
           else Array.foldl (\a d ->
             if not (Array.null d.constructors) && not (isNullaryEnum d) && d.name /= "Void"
                && not (mn == "Data_Float32" && d.name == "Float32")
                && Set.member (mn <> "::" <> sanitizeIdentPure d.name) perceusEligibleAdts then
               Set.insert (Tuple mn d.name) a
             else a
           ) acc m.dataDecls
      ) Set.empty modules

    obsKindOf :: ExprType -> FieldObs
    obsKindOf ty = case peelFieldType ty of
      Int -> ObsScalar FieldInt
      Number -> ObsScalar FieldNumber
      Boolean -> ObsScalar FieldBoolean
      Char -> ObsScalar FieldChar
      String -> ObsString
      ADT className fqn _ ->
        let mn = String.replaceAll (Pattern ".") (Replacement "_") (String.joinWith "_" (Array.dropEnd 1 fqn))
            cn = fromMaybe className (Array.last fqn)
        in if mn == "Data_Float32" && cn == "Float32" then ObsScalar FieldFloat32
           else if Set.member (Tuple mn cn) eligibleValueEnums
           then ObsScalar (FieldValueEnum mn cn 0)
           else if Set.member (Tuple mn cn) eligiblePerceusData
           then ObsPerceusAdt
           else ObsConflict
      Record (Row childFs Nothing) ->
        let cLabels = map (\(Tuple k _) -> k) childFs
            cUniq = Array.nub cLabels
            cSn = structNameOf cUniq
        in if Array.null cUniq || cSn == "Record_a" || Array.length cUniq /= Array.length cLabels then
             ObsConflict
           else
             let sorted = Array.sortWith (\(Tuple k _) -> k) childFs
                 mbScalars = traverse (\(Tuple k t) -> map (Tuple k) (scalarRecordFieldKind t)) sorted
             in ObsRecord cSn mbScalars
      _ -> ObsConflict

    definedAdtKeys :: Set String
    definedAdtKeys = Array.foldl (\acc (Module m) ->
      let mn = case m.name of ModuleName s -> s
          acc1 = Array.foldl (\a d -> Set.insert (mn <> "." <> d.name) a) acc m.dataDecls
      in Array.foldl (\a c -> Set.insert (mn <> "." <> c.name) a) acc1 m.classDecls
    ) Set.empty modules

    isForeignDataAdt :: Array String -> Boolean
    isForeignDataAdt fqn =
      if Array.length fqn >= 2 then
        let key = String.joinWith "." fqn
            isPrimBuiltin =
              String.take 5 key == "Prim."
                || key == "Effect.Effect" || key == "Control.Monad.ST.Internal.ST"
                || key == "Control.Monad.ST.Internal.STRef" || key == "Data.Array.ST.STArray"
        in not isPrimBuiltin && not (Set.member key definedAdtKeys)
      else false

    walkModWith :: TypeVisitSet -> CollectState -> Module Ann -> CollectState
    walkModWith visitedTypes = walkMod
      where
      walkType :: Boolean -> ExprType -> CollectState -> CollectState
      walkType inForeign ty st = case ty of
        Int -> st
        Number -> st
        String -> st
        Char -> st
        Boolean -> st
        Unit -> st
        Any -> st
        TypeLevelString _ -> st
        TypeVar _ -> st
        _ | markVisitedType visitedTypes inForeign ty -> st
        Record (Row fields mbTail) ->
          let
            labels = map (\(Tuple k _) -> k) fields
            uniqLabels = Array.nub labels
            sName = structNameOf uniqLabels
            stRec = case mbTail of
              Nothing ->
                if Array.null uniqLabels || sName == "Record_a" || Array.length uniqLabels /= Array.length labels || inForeign then
                  blockStruct sName st
                else
                  let st1 = Array.foldl (\s (Tuple k vTy) -> recordFieldObs sName k (obsKindOf vTy) s) st fields
                  in case traverse (\(Tuple k vTy) -> map (Tuple k) (scalarRecordFieldKind vTy)) fields of
                    Just fks -> recordScalarVariant sName fks st1
                    Nothing -> st1
              Just _ -> st
            stChildren = Array.foldl (\s (Tuple _ vTy) -> walkType inForeign vTy s) stRec fields
          in case mbTail of
            Just tailTy -> walkType inForeign tailTy stChildren
            Nothing -> stChildren
        Row fields mbTail ->
          let st1 = Array.foldl (\s (Tuple _ vTy) -> walkType inForeign vTy s) st fields
          in case mbTail of
            Just t -> walkType inForeign t st1
            Nothing -> st1
        Array t -> walkType inForeign t st
        Func args ret -> walkType inForeign ret (Array.foldl (\s a -> walkType inForeign a s) st args)
        ADT _ fqn args ->
          let argForeign = inForeign || isForeignDataAdt fqn
          in Array.foldl (\s a -> walkType argForeign a s) st args
        TypeApp c args -> walkType inForeign c (Array.foldl (\s a -> walkType inForeign a s) st args)
        ForAll _ body -> walkType inForeign body st
        TypeLam _ body -> walkType inForeign body st
        ConstrainedType cs body ->
          walkType inForeign body (Array.foldl (\s (Tuple _ as) -> Array.foldl (\s2 a -> walkType inForeign a s2) s as) st cs)
        _ -> st

      walkAnn :: Ann -> CollectState -> CollectState
      walkAnn (Ann a) st = case a.type of
        Just ty -> walkType false ty st
        Nothing -> st

      exprAnnType :: Expr Ann -> Maybe ExprType
      exprAnnType = case _ of
        ExprVar (Ann a) _ -> a.type
        ExprLit (Ann a) _ -> a.type
        ExprConstructor (Ann a) _ _ _ -> a.type
        ExprAccessor (Ann a) _ _ -> a.type
        ExprUpdate (Ann a) _ _ -> a.type
        ExprAbs (Ann a) _ _ -> a.type
        ExprApp (Ann a) _ _ -> a.type
        ExprCase (Ann a) _ _ -> a.type
        ExprLet (Ann a) _ _ -> a.type
        ExprTypeApp (Ann a) _ _ -> a.type

      walkBinder :: Binder Ann -> CollectState -> CollectState
      walkBinder b st = case b of
        BinderNull ann -> walkAnn ann st
        BinderVar ann _ -> walkAnn ann st
        BinderNamed ann _ sub -> walkBinder sub (walkAnn ann st)
        BinderLit ann lit ->
          let st1 = walkAnn ann st
          in foldl (flip walkBinder) st1 lit
        BinderConstructor ann _ _ sub -> Array.foldl (flip walkBinder) (walkAnn ann st) sub

      isUnsafeRecordOp :: Qualified Ident -> Boolean
      isUnsafeRecordOp = case _ of
        Qualified (Just (ModuleName "Record.Unsafe")) _ -> true
        _ -> false

      peelTypeApps :: Array ExprType -> Expr Ann -> { head :: Expr Ann, typeArgs :: Array ExprType }
      peelTypeApps acc = case _ of
        ExprTypeApp _ inner ty -> peelTypeApps (Array.snoc acc ty) inner
        other -> { head: other, typeArgs: acc }

      walkExpr :: Expr Ann -> CollectState -> CollectState
      walkExpr e st = case e of
        ExprVar ann@(Ann a) q ->
          let st1 = walkAnn ann st
          in if isUnsafeRecordOp q then case a.type of
               Just ty -> walkType true ty st1
               Nothing -> st1
             else st1
        ExprLit ann lit ->
          let
            st1 = walkAnn ann st
            st2 = case lit of
              LitRecord props ->
                let
                  labels = Array.nub (map (\(Prop k _) -> k) props)
                  sName = structNameOf labels
                in if Array.null labels || sName == "Record_a" then st1
                   else
                     let stA = Array.foldl (\s (Prop k v) ->
                           let obs = case exprAnnType v of
                                 Just vTy -> obsKindOf vTy
                                 Nothing -> ObsConflict
                           in recordFieldObs sName k obs s
                         ) st1 props
                     in if Array.length labels == Array.length props then
                          case traverse (\(Prop k v) -> exprAnnType v >>= scalarRecordFieldKind >>= \fk -> Just (Tuple k fk)) props of
                            Just fks -> recordScalarVariant sName fks stA
                            Nothing -> stA
                        else stA
              _ -> st1
          in foldl (flip walkExpr) st2 lit
        ExprConstructor ann _ _ _ -> walkAnn ann st
        ExprAccessor ann base _ -> walkExpr base (walkAnn ann st)
        ExprUpdate ann base props ->
          let st1 = walkExpr base (walkAnn ann st)
          in Array.foldl (\s (Prop _ v) -> walkExpr v s) st1 props
        ExprAbs ann _ body -> walkExpr body (walkAnn ann st)
        ExprApp ann fn arg -> walkExpr arg (walkExpr fn (walkAnn ann st))
        ExprCase ann scruts alts ->
          let st1 = Array.foldl (flip walkExpr) (walkAnn ann st) scruts
          in Array.foldl (\s (CaseAlternative bs g) ->
               let s2 = Array.foldl (flip walkBinder) s bs
               in case g of
                 Unconditional body -> walkExpr body s2
                 Guarded gs -> Array.foldl (\sg (Guard c b) -> walkExpr b (walkExpr c sg)) s2 gs
             ) st1 alts
        ExprLet ann binds body ->
          walkExpr body (Array.foldl (flip walkBind) (walkAnn ann st) binds)
        ExprTypeApp ann@(Ann a) inner ty ->
          let { head, typeArgs } = peelTypeApps [ ty ] inner
              isUnsafeHead = case head of
                ExprVar _ q -> isUnsafeRecordOp q
                _ -> false
              stOuter = walkAnn ann st
              stArgs = Array.foldl (\s t -> walkType isUnsafeHead t s) stOuter typeArgs
              stUnsafe =
                if isUnsafeHead then case a.type of
                  Just t -> walkType true t stArgs
                  Nothing -> stArgs
                else stArgs
          in case head of
            ExprVar _ _ -> stUnsafe
            ExprConstructor _ _ _ _ -> stUnsafe
            _ -> walkExpr head stUnsafe

      walkBind :: Bind Ann -> CollectState -> CollectState
      walkBind bn st = case bn of
        NonRec (Binding ann _ rhs) -> walkExpr rhs (walkAnn ann st)
        Rec bs -> Array.foldl (\s (Binding ann _ rhs) -> walkExpr rhs (walkAnn ann s)) st bs

      walkMod :: CollectState -> Module Ann -> CollectState
      walkMod st (Module m) =
        let
          st1 = Array.foldl (flip walkBind) st m.decls
          st2 = Array.foldl (\s d -> Array.foldl (\sd c -> Array.foldl (\sc f -> walkType false f sc) sd c.fields) s d.constructors) st1 m.dataDecls
          st3 = Array.foldl (\s cd -> Array.foldl (\sc (Tuple _ mt) -> walkType false mt sc) s cd.methods) st2 m.classDecls
        in
          foldl (\s mbTy -> case mbTy of
            Just t -> walkType true t s
            Nothing -> s
          ) st3 (Map.values m.foreign)

    initState :: CollectState
    initState = { closedFields: Map.empty, blockedStructs: Set.insert "Record_a" classStructs, scalarVariants: Map.empty }

    mergeCollectState :: CollectState -> CollectState -> CollectState
    mergeCollectState a b =
      { blockedStructs: Set.union a.blockedStructs b.blockedStructs
      , closedFields: Map.unionWith (Map.unionWith mergeObs) a.closedFields b.closedFields
      , scalarVariants: Map.unionWith Set.union a.scalarVariants b.scalarVariants
      }

    finalState =
      if Array.length modules < 8 then
        Array.foldl (walkModWith (newTypeVisitSet (Array.length modules * 64))) initState modules
      else
        let perMod = MuHost.parMap (\mod -> walkModWith (newTypeVisitSet 256) initState mod) modules
        in Array.foldl mergeCollectState initState perMod

    baseLayouts =
      Map.mapMaybeWithKey (\sName fieldMap ->
        if Set.member sName finalState.blockedStructs || String.contains (Pattern sName) allFfiContent then
          Nothing
        else
          let
            keptFields = Map.mapMaybe (\obs -> case obs of
              ObsScalar sk -> Just sk
              _ -> Nothing
            ) fieldMap
          in if Map.isEmpty keptFields then Nothing else Just keptFields
      ) finalState.closedFields

    addSpecialized acc (Tuple baseName variants) =
      if Set.member baseName finalState.blockedStructs || String.contains (Pattern baseName) allFfiContent then
        acc
      else
        let
          hasConflict = case Map.lookup baseName finalState.closedFields of
            Just fm -> Array.any (\obs -> case obs of
              ObsScalar _ -> false
              _ -> true) (Array.fromFoldable (Map.values fm))
            Nothing -> false
        in if not hasConflict then acc
           else Array.foldl (\m variant ->
             let specName = specializedRecordStructName baseName (map (\(Tuple _ fk) -> fk) variant)
             in Map.insert specName (Map.fromFoldable variant) m
           ) acc (Array.fromFoldable variants)
    scalarLayouts = Array.foldl addSpecialized baseLayouts (Map.toUnfoldable finalState.scalarVariants)

    -- Bottom-up bounded-depth fixpoint embedding acyclic all-Copy closed child
    -- records (<= maxEmbeddedRecordFieldBytes) as direct struct fields.
    copyStructMetrics :: Map String (Map String RecordFieldKind) -> String -> Maybe { bytes :: Int, align :: Int }
    copyStructMetrics layouts sn =
      if Set.member sn finalState.blockedStructs || String.contains (Pattern sn) allFfiContent || sn == "Record_a" then
        Nothing
      else do
        fm <- Map.lookup sn layouts
        let isSpec = String.take 5 sn == "Typed"
            allFieldsPresent =
              if isSpec then not (Map.isEmpty fm)
              else case Map.lookup sn finalState.closedFields of
                Just obsMap -> not (Map.isEmpty obsMap) && Map.size fm == Map.size obsMap
                Nothing -> false
        if not allFieldsPresent then Nothing
        else
          let kinds = Array.fromFoldable (Map.values fm)
              maxA = Array.foldl max 1 (map fieldKindAlign kinds)
              rawB = Array.foldl (+) 0 (map fieldKindByteSize kinds)
              paddedB = ((rawB + maxA - 1) / maxA) * maxA
          in if paddedB > 0 && paddedB <= maxEmbeddedRecordFieldBytes then Just { bytes: paddedB, align: maxA } else Nothing

    resolveEmbeddedChild :: Map String (Map String RecordFieldKind) -> String -> String -> Maybe (Array (Tuple String RecordFieldKind)) -> Maybe RecordFieldKind
    resolveEmbeddedChild layouts parentSn childBaseSn mbScalars =
      if childBaseSn == parentSn then Nothing
      else case copyStructMetrics layouts childBaseSn of
        Just m -> Just (FieldRecord childBaseSn m.bytes m.align)
        Nothing -> case mbScalars of
          Just sks | not (Array.null sks) ->
            let specSn = specializedRecordStructName childBaseSn (map (\(Tuple _ fk) -> fk) sks)
            in if specSn == parentSn then Nothing
               else map (\m -> FieldRecord specSn m.bytes m.align) (copyStructMetrics layouts specSn)
          _ -> Nothing

    embedStep :: Int -> Map String (Map String RecordFieldKind) -> Map String (Map String RecordFieldKind)
    embedStep remDepth layouts
      | remDepth <= 0 = layouts
      | otherwise =
          let
            stepEntry acc (Tuple sName obsMap) =
              if Set.member sName finalState.blockedStructs || String.contains (Pattern sName) allFfiContent then acc
              else
                let
                  curFm = fromMaybe Map.empty (Map.lookup sName acc)
                  nextFm = Array.foldl (\fm (Tuple k obs) ->
                    if Map.member k fm then fm
                    else case obs of
                      ObsRecord cBase mbSks -> case resolveEmbeddedChild layouts sName cBase mbSks of
                        Just fk -> Map.insert k fk fm
                        Nothing -> fm
                      _ -> fm
                  ) curFm (Map.toUnfoldable obsMap :: Array (Tuple String FieldObs))
                in if Map.size nextFm > Map.size curFm then Map.insert sName nextFm acc else acc
            nextLayouts = Array.foldl stepEntry layouts (Map.toUnfoldable finalState.closedFields :: Array (Tuple String (Map String FieldObs)))
          in if nextLayouts == layouts then layouts else embedStep (remDepth - 1) nextLayouts

    rawLayouts = embedStep maxEmbeddedRecordDepth scalarLayouts

    usedEnumKeys = Array.fromFoldable $ foldl (\acc fieldMap ->
      foldl (\a fk -> case fk of
        FieldValueEnum mn en _ -> Set.insert (Tuple mn en) a
        _ -> a
      ) acc (Map.values fieldMap)
    ) Set.empty (Map.values rawLayouts)

    enumIdMap = Map.fromFoldable (Array.mapWithIndex (\i key -> Tuple key i) usedEnumKeys)

    assignEnumId = case _ of
      FieldValueEnum mn en _ -> FieldValueEnum mn en (fromMaybe 0 (Map.lookup (Tuple mn en) enumIdMap))
      other -> other

    copyLayouts = map (map assignEnumId) rawLayouts

    specializedBaseStructs :: Set String
    specializedBaseStructs =
      foldl (\acc (Tuple baseName _) ->
        let hasConflict = case Map.lookup baseName finalState.closedFields of
              Just fm -> Array.any (\obs -> case obs of
                ObsScalar _ -> false
                _ -> true) (Array.fromFoldable (Map.values fm))
              Nothing -> false
        in if hasConflict then Set.insert baseName acc else acc
      ) Set.empty (Map.toUnfoldable finalState.scalarVariants :: Array (Tuple String _))

    isInlineChild sn = case copyStructMetrics copyLayouts sn of
      Just m -> m.bytes <= maxInlineValueRecordBytes
      Nothing -> false

    canBoxRecordTarget childSn =
      Set.member childSn knownStructNames
        && childSn /= "Record_a"
        && not (Set.member childSn finalState.blockedStructs)
        && not (String.contains (Pattern childSn) allFfiContent)
        && not (Set.member childSn specializedBaseStructs)
        && not (isInlineChild childSn)

    refLayouts =
      Map.mapMaybeWithKey (\sName obsMap ->
        if Set.member sName finalState.blockedStructs || String.contains (Pattern sName) allFfiContent then
          Nothing
        else
          let
            copyFm = fromMaybe Map.empty (Map.lookup sName copyLayouts)
            keptRef = Map.mapMaybeWithKey (\k obs ->
              if Map.member k copyFm then Nothing
              else case obs of
                ObsString -> Just FieldString
                ObsPerceusAdt -> Just FieldPerceus
                ObsRecord childBaseSn _ | canBoxRecordTarget childBaseSn -> Just (FieldBoxedRecord childBaseSn)
                _ -> Nothing
            ) obsMap
          in if Map.isEmpty keptRef then Nothing else Just keptRef
      ) finalState.closedFields
  in
    TypedRecordLayouts { copy: copyLayouts, ref: refLayouts }
