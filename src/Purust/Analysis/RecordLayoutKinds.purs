-- | Field-kind types, physical layout bounds, and Rust boxing/unboxing code
-- | templates shared by record layout analysis and record code generation.
module Purust.Analysis.RecordLayoutKinds
  ( RecordFieldKind(..)
  , RecordRefFieldKind(..)
  , TypedRecordLayouts(..)
  , FieldObs(..)
  , emptyTypedRecordLayouts
  , fromCopyLayouts
  , copyLayoutsOf
  , refLayoutsOf
  , blockedEnumsOf
  , boxableRecordStructsOf
  , wideMaybeFieldsOf
  , maxInlineValueRecordBytes
  , maxEmbeddedRecordFieldBytes
  , maxEmbeddedRecordDepth
  , maxStackRecordBytes
  , lookupRecordFieldKind
  , lookupRecordRefFieldKind
  , hasAnyRefFields
  , referencedBoxedRecordTargets
  , peelFieldType
  , isFloat32FieldTy
  , fieldKindExprType
  , fieldKindMatchesType
  , fieldKindRustType
  , fieldKindBoxExpr
  , fieldKindCoreBoxExpr
  , fieldKindUnwrapFromValue
  , fieldKindStoreFromValue
  , fieldKindReadExpr
  , fieldKindStoreExpr
  , fieldKindByteSize
  , fieldKindAlign
  , refFieldRustType
  , refFieldCoreBoxExpr
  , refFieldBoxExpr
  , refFieldTakeBoxExpr
  , refFieldClearStmt
  , refFieldStoreFromValue
  , refFieldByteSize
  , mergeObs
  , scalarRecordFieldKind
  , kindTag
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
  , FfiTokenIndex
  , emptyFfiTokenIndex
  , indexFfiTokens
  ) where

import Prelude

import Data.Array as Array
import Data.Foldable (foldl)
import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe)
import Data.Set (Set)
import Data.Set as Set
import Data.String as String
import Data.String.CodeUnits as SCU
import Data.String.Pattern (Pattern(..), Replacement(..))
import Data.Traversable (traverse)
import Data.Tuple (Tuple(..))
import PureScript.Backend.Optimizer.CoreFn (ExprType(..))
import Purust.CodeGen.TypeRepr.Names (sanitizeIdentPure)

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
  | FieldBoxedArray

derive instance eqRecordRefFieldKind :: Eq RecordRefFieldKind
derive instance ordRecordRefFieldKind :: Ord RecordRefFieldKind

-- | Keyed by Rust struct name (e.g. `"Record_mass_vx_vy_vz_x_y_z"`) ->
-- | PureScript field label -> uniform unboxed Copy field kind (`copy`) or
-- | uniform unboxed non-Copy owned carrier (`ref`). The two maps are strictly
-- | disjoint per `(structName, field)`.
newtype TypedRecordLayouts = TypedRecordLayouts
  { copy :: Map String (Map String RecordFieldKind)
  , ref :: Map String (Map String RecordRefFieldKind)
  , blockedEnums :: Set String
  , boxableRecordStructs :: Set String
  , wideMaybeFields :: Set String
  }

emptyTypedRecordLayouts :: TypedRecordLayouts
emptyTypedRecordLayouts = TypedRecordLayouts { copy: Map.empty, ref: Map.empty, blockedEnums: Set.empty, boxableRecordStructs: Set.empty, wideMaybeFields: Set.empty }

fromCopyLayouts :: Map String (Map String RecordFieldKind) -> TypedRecordLayouts
fromCopyLayouts copy = TypedRecordLayouts { copy, ref: Map.empty, blockedEnums: Set.empty, boxableRecordStructs: Set.empty, wideMaybeFields: Set.empty }

copyLayoutsOf :: TypedRecordLayouts -> Map String (Map String RecordFieldKind)
copyLayoutsOf (TypedRecordLayouts r) = r.copy

refLayoutsOf :: TypedRecordLayouts -> Map String (Map String RecordRefFieldKind)
refLayoutsOf (TypedRecordLayouts r) = r.ref

blockedEnumsOf :: TypedRecordLayouts -> Set String
blockedEnumsOf (TypedRecordLayouts r) = r.blockedEnums

boxableRecordStructsOf :: TypedRecordLayouts -> Set String
boxableRecordStructsOf (TypedRecordLayouts r) = r.boxableRecordStructs

wideMaybeFieldsOf :: TypedRecordLayouts -> Set String
wideMaybeFieldsOf (TypedRecordLayouts r) = r.wideMaybeFields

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
  FieldBoxedArray -> "Option<perceus_ptr::PerceusPtr<Vec<UnknownType>>>"

refFieldCoreBoxExpr :: RecordRefFieldKind -> String -> String
refFieldCoreBoxExpr kind expr = case kind of
  FieldString -> "Value::SharedString((" <> expr <> ").clone())"
  FieldBoxedRecord sn -> sn <> "::from_perceus_into_value((" <> expr <> ").as_ref().unwrap().clone())"
  FieldPerceus -> "Value::FastPerceus((" <> expr <> ").as_ref().unwrap().clone())"
  FieldBoxedArray -> "Value::from_boxed_array_opt_ref(&(" <> expr <> "))"

refFieldBoxExpr :: RecordRefFieldKind -> String -> String
refFieldBoxExpr kind expr = case kind of
  FieldString -> "purust_core::Value::SharedString((" <> expr <> ").clone())"
  FieldBoxedRecord sn -> "purust_core::" <> sn <> "::from_perceus_into_value((" <> expr <> ").as_ref().unwrap().clone())"
  FieldPerceus -> "purust_core::Value::FastPerceus((" <> expr <> ").as_ref().unwrap().clone())"
  FieldBoxedArray -> "purust_core::Value::from_boxed_array_opt_ref(&(" <> expr <> "))"

refFieldTakeBoxExpr :: RecordRefFieldKind -> String -> String
refFieldTakeBoxExpr kind expr = case kind of
  FieldString -> "purust_core::Value::SharedString(std::mem::take(&mut " <> expr <> "))"
  FieldBoxedRecord sn -> "purust_core::" <> sn <> "::from_perceus_into_value((" <> expr <> ").take().unwrap())"
  FieldPerceus -> "purust_core::Value::FastPerceus((" <> expr <> ").take().unwrap())"
  FieldBoxedArray -> "purust_core::Value::from_boxed_array_opt((" <> expr <> ").take())"

refFieldClearStmt :: RecordRefFieldKind -> String -> String
refFieldClearStmt kind expr = case kind of
  FieldString -> expr <> " = purust_core::PursString::EMPTY;"
  FieldBoxedRecord _ -> expr <> " = std::option::Option::None;"
  FieldPerceus -> expr <> " = std::option::Option::None;"
  FieldBoxedArray -> expr <> " = std::option::Option::None;"

refFieldStoreFromValue :: RecordRefFieldKind -> String -> String
refFieldStoreFromValue kind valExpr = case kind of
  FieldString -> "(" <> valExpr <> ").into_purs_string()"
  FieldBoxedRecord sn -> "std::option::Option::Some(purust_core::" <> sn <> "::into_perceus_from_value(" <> valExpr <> "))"
  FieldPerceus -> "std::option::Option::Some((" <> valExpr <> ").into_purust_perceus())"
  FieldBoxedArray -> "(" <> valExpr <> ").into_boxed_array_opt()"

refFieldByteSize :: RecordRefFieldKind -> Int
refFieldByteSize = case _ of
  FieldString -> 16
  FieldBoxedRecord _ -> 8
  FieldPerceus -> 16
  FieldBoxedArray -> 8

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
  | ObsBoxedArray
  | ObsRecord String (Maybe (Array (Tuple String RecordFieldKind)))
  | ObsConflict

derive instance eqFieldObs :: Eq FieldObs

mergeObs :: FieldObs -> FieldObs -> FieldObs
mergeObs (ObsScalar a) (ObsScalar b) | a == b = ObsScalar a
mergeObs ObsString ObsString = ObsString
mergeObs ObsPerceusAdt ObsPerceusAdt = ObsPerceusAdt
mergeObs ObsBoxedArray ObsBoxedArray = ObsBoxedArray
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

type FfiTokenIndex =
  { structIdents :: Set String
  , doubleColonPaths :: Set String
  }

emptyFfiTokenIndex :: FfiTokenIndex
emptyFfiTokenIndex = { structIdents: Set.empty, doubleColonPaths: Set.empty }

-- | Pre-index all FFI Rust source in linear O(|content|) time so record-layout
-- | and enum-blocking queries run in O(log K) instead of rescanning the full
-- | concatenated FFI blob per struct and per data constructor.
indexFfiTokens :: String -> FfiTokenIndex
indexFfiTokens content
  | String.null content = emptyFfiTokenIndex
  | otherwise =
      { structIdents:
          Set.unions
            [ collectPrefixedIdents "Record_" content
            , collectPrefixedIdents "Typed" content
            , collectPrefixedIdents "ClosedRecord_" content
            ]
      , doubleColonPaths: collectDoubleColonPaths content
      }
  where
  isRustIdentChar c =
    (c >= 'a' && c <= 'z')
      || (c >= 'A' && c <= 'Z')
      || (c >= '0' && c <= '9')
      || c == '_'

  endsWithIdentChar s
    | String.null s = false
    | otherwise =
        let len = SCU.length s
            lastStr = if len > 1 then SCU.drop (len - 1) s else s
        in case SCU.toCharArray lastStr of
          [ c ] -> isRustIdentChar c
          _ -> false

  leadingIdent s = SCU.takeWhile isRustIdentChar s

  trailingIdent s
    | String.null s = ""
    | otherwise =
        let len = SCU.length s
            tailStr = if len > 512 then SCU.drop (len - 512) s else s
            chars = SCU.toCharArray tailStr
            n = Array.length chars
            go idx
              | idx < 0 = 0
              | otherwise = case Array.index chars idx of
                  Just c | isRustIdentChar c -> go (idx - 1)
                  _ -> idx + 1
            start = go (n - 1)
        in if start >= n then "" else SCU.fromCharArray (Array.slice start n chars)

  collectPrefixedIdents prefix src =
    let parts = String.split (Pattern prefix) src
        n = Array.length parts
        go idx acc
          | idx >= n = acc
          | otherwise =
              let prev = fromMaybe "" (Array.index parts (idx - 1))
                  cur = fromMaybe "" (Array.index parts idx)
                  precededByIdent = if String.null prev then idx > 1 else endsWithIdentChar prev
                  acc' =
                    if precededByIdent then acc
                    else
                      let rest = leadingIdent cur
                      in if String.null rest then acc else Set.insert (prefix <> rest) acc
              in go (idx + 1) acc'
    in if n <= 1 then Set.empty else go 1 Set.empty

  collectDoubleColonPaths src =
    let parts = String.split (Pattern "::") src
        n = Array.length parts
        go idx acc
          | idx >= n = acc
          | otherwise =
              let prev = fromMaybe "" (Array.index parts (idx - 1))
                  cur = fromMaybe "" (Array.index parts idx)
                  lhs = trailingIdent prev
                  rhs = leadingIdent cur
                  acc' =
                    if String.null lhs || String.null rhs then acc
                    else Set.insert (lhs <> "::" <> rhs) acc
              in go (idx + 1) acc'
    in if n <= 1 then Set.empty else go 1 Set.empty
