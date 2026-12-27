-- | Shape-specialized Rust record structs and dynamic get/borrow/set/materialize method emitters.
module Purust.CodeGen.Prelude.Records
  ( RecordNames
  , RecordSections
  , emitRecordSections
  , emitRecordSectionsFiltered
  ) where

import Prelude
import Data.Array as Array
import Data.Char as Char
import Data.Map as Map
import Data.Maybe (Maybe(..), isJust)
import Data.Set as Set
import Data.String as String
import Data.String.CodeUnits as SCU
import Data.String.Pattern (Pattern(..))
import Data.Tuple (Tuple(..))
import Purust.Analysis.RecordLayouts (RecordFieldKind(..), RecordRefFieldKind(..), TypedRecordLayouts, fieldKindCoreBoxExpr, fieldKindRustType, fieldKindStoreExpr, isFlatArrayRecord, isInlineCopyRecord, lookupRecordFieldKind, lookupRecordRefFieldKind, refFieldCoreBoxExpr, refFieldRustType, specializedShapesFromLayouts, valueEnumFieldsFromLayouts)
import Purust.CodeGen.Prelude.RecordDescRuntime (recordDescRuntimeSource)
import Purust.Threading (CoreUsageFilter)

-- The caller resolves record labels once for the whole compilation. Keeping
-- those spellings explicit avoids coupling runtime emission to the AST printer.
type RecordNames =
  { struct :: Array String -> String
  , field :: String -> String
  , method :: String -> String
  }

type RecordSections =
  { recordStructs :: String
  , inlineRecordVariants :: String
  , inlineEntryCount :: Int
  , inlineCopyPat :: String
  , getMethods :: String
  , dynamicGetMethod :: String
  , dynamicBorrowMethod :: String
  , dynamicSetMethod :: String
  , recordEntriesMethod :: String
  , borrowMethods :: String
  , materializeMethods :: String
  , setMethods :: String
  }

emitRecordSections :: RecordNames -> TypedRecordLayouts -> Array String -> RecordSections
emitRecordSections = emitRecordSectionsFiltered Nothing

emitRecordSectionsFiltered :: Maybe CoreUsageFilter -> RecordNames -> TypedRecordLayouts -> Array String -> RecordSections
emitRecordSectionsFiltered mbUsage recordNames typedLayouts shapes =
  let

    uniqueFields = Array.fromFoldable (Set.fromFoldable (Array.concatMap (\shape -> String.split (Pattern ",") shape) shapes))
    validUniqueFields = Array.filter (not <<< String.null) uniqueFields
    useFieldIds = Array.length validUniqueFields <= 65535
    fieldIdMap = Map.fromFoldable (Array.mapWithIndex (\i f -> Tuple f i) validUniqueFields)
    fieldIdOf f = Map.lookup f fieldIdMap
    mbPruneUsage = case mbUsage of
      Just u | u.pruneUnused -> Just u
      _ -> Nothing
    getFields = case mbPruneUsage of
      Nothing -> validUniqueFields
      Just u -> Array.filter (\f -> Set.member (recordNames.method f) u.getMethods) validUniqueFields
    borrowFields = case mbPruneUsage of
      Nothing -> validUniqueFields
      Just u -> Array.filter (\f -> Set.member (recordNames.method f) u.borrowMethods) validUniqueFields
    setFields = case mbPruneUsage of
      Nothing -> validUniqueFields
      Just u -> Array.filter (\f -> Set.member (recordNames.method f) u.setMethods) validUniqueFields
    -- Legacy constructor metadata is not user record data. Reserved labels
    -- live in closed shapes or DynamicRecord when an open record is extended.
    genericFields = Array.filter (\f -> not (Array.elem f ["tag", "vals", "call"])) validUniqueFields
    genericFieldArm f body = if Array.elem f genericFields then body else ""

    validShapes = Array.filter (\shape -> not (String.null shape)) shapes

    shapeToStructName = recordNames.struct <<< String.split (Pattern ",")

    baseEntries = map (\shape ->
      { structName: shapeToStructName shape
      , fields: Array.filter (not <<< String.null) (String.split (Pattern ",") shape)
      }
    ) validShapes
    rawEntries = baseEntries <> specializedShapesFromLayouts typedLayouts
    closeEmbeddedDeps seed =
      let step s = Array.foldl (\acc entry ->
            if not (Set.member entry.structName acc) then acc
            else Array.foldl (\a f -> case lookupRecordFieldKind typedLayouts entry.structName f of
              Just (FieldRecord childSn _ _) -> Set.insert childSn a
              _ -> case lookupRecordRefFieldKind typedLayouts entry.structName f of
                Just (FieldBoxedRecord childSn) -> Set.insert childSn a
                _ -> a) acc entry.fields
          ) s rawEntries
          next = step seed
      in if Set.size next == Set.size seed then seed else closeEmbeddedDeps next
    allEntries = case mbPruneUsage of
      Nothing -> rawEntries
      Just u ->
        let needed = closeEmbeddedDeps (Set.union u.structs u.materializeMethods)
        in Array.filter (\entry -> Set.member entry.structName needed) rawEntries
    referencedBoxedTargets =
      Array.foldl (\acc entry ->
        Array.foldl (\a f -> case lookupRecordRefFieldKind typedLayouts entry.structName f of
          Just (FieldBoxedRecord childSn) -> Set.insert childSn a
          _ -> a
        ) acc entry.fields
      ) Set.empty allEntries
    matEntries = case mbPruneUsage of
      Nothing -> allEntries
      Just u ->
        let neededMat = closeEmbeddedDeps (Set.union u.materializeMethods referencedBoxedTargets)
        in Array.filter (\entry -> Set.member entry.structName neededMat) allEntries

    fieldKindOfStruct structName f = lookupRecordFieldKind typedLayouts structName f
    refKindOfStruct structName f = lookupRecordRefFieldKind typedLayouts structName f

    isInlineEntry entry = isInlineCopyRecord typedLayouts entry.structName entry.fields
    inlineEntries = Array.filter isInlineEntry allEntries
    boxedEntries = Array.filter (not <<< isInlineEntry) allEntries

    usedValueEnums = valueEnumFieldsFromLayouts typedLayouts
    valueEnumTableCount = Array.length usedValueEnums
    valueEnumSupport =
      if valueEnumTableCount == 0 then ""
      else
        let n = show valueEnumTableCount
        in "static __PURUST_VALUE_ENUM_TABLE: std::sync::OnceLock<([fn(u8) -> Value; " <> n <> "], [fn(&Value) -> Option<u8>; " <> n <> "])> = std::sync::OnceLock::new();\n\n" <>
           "pub fn __purust_init_value_enums(boxers: [fn(u8) -> Value; " <> n <> "], unboxers: [fn(&Value) -> Option<u8>; " <> n <> "]) {\n" <>
           "    let _ = __PURUST_VALUE_ENUM_TABLE.set((boxers, unboxers));\n" <>
           "}\n\n" <>
           "#[inline]\n" <>
           "pub fn __purust_box_value_enum(id: usize, tag: u8) -> Value {\n" <>
           "    let (boxers, _) = __PURUST_VALUE_ENUM_TABLE.get().expect(\"ValueEnum table not initialized\");\n" <>
           "    boxers[id](tag)\n" <>
           "}\n\n" <>
           "#[inline]\n" <>
           "pub fn __purust_unbox_value_enum(id: usize, v: &Value) -> Option<u8> {\n" <>
           "    let (_, unboxers) = __PURUST_VALUE_ENUM_TABLE.get().expect(\"ValueEnum table not initialized\");\n" <>
           "    unboxers[id](v)\n" <>
           "}\n\n"

    coreSetCheck :: String -> RecordFieldKind -> String -> String -> String
    coreSetCheck mutRecExpr fk valVar field = case fk of
      FieldInt -> "if let Value::Int(__sv) = " <> valVar <> " { " <> mutRecExpr <> "." <> field <> " = " <> fieldKindStoreExpr fk "__sv" <> ";"
      FieldNumber -> "if let Value::Number(__sv) = " <> valVar <> " { " <> mutRecExpr <> "." <> field <> " = __sv;"
      FieldFloat32 -> "if let Value::Float32(__sv) = " <> valVar <> " { " <> mutRecExpr <> "." <> field <> " = __sv;"
      FieldBoolean -> "if let Value::Bool(__sv) = " <> valVar <> " { " <> mutRecExpr <> "." <> field <> " = __sv;"
      FieldChar -> "if let Value::Char(__sv) = " <> valVar <> " { " <> mutRecExpr <> "." <> field <> " = __sv;"
      FieldValueEnum _ _ enumId -> "if let Some(__sv) = __purust_unbox_value_enum(" <> show enumId <> ", &" <> valVar <> ") { " <> mutRecExpr <> "." <> field <> " = __sv;"
      FieldRecord sn _ _ -> "if let Some(__sv) = " <> sn <> "::borrow_from_value(" <> valVar <> ".resolve()) { " <> mutRecExpr <> "." <> field <> " = *__sv;"

    coreRefSetCheck :: String -> RecordRefFieldKind -> String -> String -> String
    coreRefSetCheck mutRecExpr rk valVar field = case rk of
      FieldString -> "if matches!(" <> valVar <> ", Value::SharedString(_) | Value::String(_)) { " <> mutRecExpr <> "." <> field <> " = " <> valVar <> ".into_purs_string();"
      FieldPerceus -> "if matches!(" <> valVar <> ", Value::FastPerceus(_)) { " <> mutRecExpr <> "." <> field <> " = Some(" <> valVar <> ".into_purust_perceus());"
      FieldBoxedRecord sn -> "if " <> sn <> "::is_value(&" <> valVar <> ") { " <> mutRecExpr <> "." <> field <> " = Some(" <> sn <> "::into_perceus_from_value(" <> valVar <> "));"

    copyFieldsOf recExpr structName names = Array.foldMap (\f -> case fieldKindOfStruct structName f of
      Just fk -> "        fields.push(" <> show f <> ", " <> fieldKindCoreBoxExpr fk (recExpr <> "." <> recordNames.field f) <> ");\n"
      Nothing -> case refKindOfStruct structName f of
        Just FieldString -> "        fields.push(" <> show f <> ", Value::SharedString(" <> recExpr <> "." <> recordNames.field f <> ".clone()));\n"
        Just FieldPerceus -> "        if let Some(value) = &" <> recExpr <> "." <> recordNames.field f <> " { fields.push(" <> show f <> ", Value::FastPerceus(value.clone())); }\n"
        Just (FieldBoxedRecord sn) -> "        if let Some(value) = &" <> recExpr <> "." <> recordNames.field f <> " { fields.push(" <> show f <> ", " <> sn <> "::from_perceus_into_value(value.clone())); }\n"
        Nothing -> "        if let Some(value) = &" <> recExpr <> "." <> recordNames.field f <> " { fields.push(" <> show f <> ", value.clone()); }\n"
    ) names
    mergeFieldsOf recExpr structName names = Array.foldMap (\f -> case fieldKindOfStruct structName f of
      Just fk -> "        fields.insert_static(" <> show f <> ", " <> fieldKindCoreBoxExpr fk (recExpr <> "." <> recordNames.field f) <> ");\n"
      Nothing -> case refKindOfStruct structName f of
        Just FieldString -> "        fields.insert_static(" <> show f <> ", Value::SharedString(" <> recExpr <> "." <> recordNames.field f <> ".clone()));\n"
        Just FieldPerceus -> "        if let Some(value) = &" <> recExpr <> "." <> recordNames.field f <> " { fields.insert_static(" <> show f <> ", Value::FastPerceus(value.clone())); }\n"
        Just (FieldBoxedRecord sn) -> "        if let Some(value) = &" <> recExpr <> "." <> recordNames.field f <> " { fields.insert_static(" <> show f <> ", " <> sn <> "::from_perceus_into_value(value.clone())); }\n"
        Nothing -> "        if let Some(value) = &" <> recExpr <> "." <> recordNames.field f <> " { fields.insert_static(" <> show f <> ", value.clone()); }\n"
    ) names

    inlineSlotSupport =
      "#[derive(Clone, Copy, Default)]\n" <>
      "pub struct InlineRec<T: Copy>(pub T);\n\n" <>
      "impl<T: Copy> InlineRec<T> {\n" <>
      "    #[inline(always)]\n" <>
      "    pub const fn new(v: T) -> Self { Self(v) }\n" <>
      "    #[inline(always)]\n" <>
      "    pub fn make_mut(this: &mut Self) -> &mut T { &mut this.0 }\n" <>
      "    #[inline(always)]\n" <>
      "    pub fn is_unique(&self) -> bool { true }\n" <>
      "}\n\n" <>
      "impl<T: Copy> std::ops::Deref for InlineRec<T> {\n" <>
      "    type Target = T;\n" <>
      "    #[inline(always)]\n" <>
      "    fn deref(&self) -> &T { &self.0 }\n" <>
      "}\n\n" <>
      "impl<T: Copy> std::ops::DerefMut for InlineRec<T> {\n" <>
      "    #[inline(always)]\n" <>
      "    fn deref_mut(&mut self) -> &mut T { &mut self.0 }\n" <>
      "}\n\n" <>
      "pub trait RecordSlot<T> {\n" <>
      "    fn rec_make_mut(&mut self) -> &mut T;\n" <>
      "}\n\n" <>
      "impl<T: Clone> RecordSlot<T> for perceus_ptr::PerceusPtr<T> {\n" <>
      "    #[inline(always)]\n" <>
      "    fn rec_make_mut(&mut self) -> &mut T { perceus_ptr::PerceusPtr::make_mut(self) }\n" <>
      "}\n\n" <>
      "impl<T: Copy> RecordSlot<T> for InlineRec<T> {\n" <>
      "    #[inline(always)]\n" <>
      "    fn rec_make_mut(&mut self) -> &mut T { &mut self.0 }\n" <>
      "}\n\n" <>
      recordDescRuntimeSource (valueEnumTableCount > 0) <>
      "impl Drop for PurustRecord {\n" <>
      "    #[inline]\n" <>
      "    fn drop(&mut self) {\n" <>
      "        if !unsafe { perceus_ptr::dec_shared_raw_u32(self.ptr.0) } {\n" <>
      "            unsafe { (self.vtable.drop_unique_rc)(self.ptr.0); }\n" <>
      "        }\n" <>
      "    }\n" <>
      "}\n\n"

    recordStructs = valueEnumSupport <> inlineSlotSupport <> Array.foldMap (\entry ->
      let structName = entry.structName
          structFields = entry.fields
          allCopy = not (Array.null structFields) && Array.all (\f -> isJust (lookupRecordFieldKind typedLayouts structName f)) structFields
          inlineRec = isInlineEntry entry
          hasEmbeddedRec = Array.any (\f -> case fieldKindOfStruct structName f of
            Just (FieldRecord _ _ _) -> true
            _ -> false
          ) structFields
          useDesc = not inlineRec && not hasEmbeddedRec
          descStaticName = "__PURUST_FIELDS_" <> structName
          fieldTagExpr f = case fieldKindOfStruct structName f of
            Nothing -> case refKindOfStruct structName f of
              Nothing -> "RecordFieldTag::Value"
              Just FieldString -> "RecordFieldTag::String"
              Just FieldPerceus -> "RecordFieldTag::Perceus"
              Just (FieldBoxedRecord childSn) -> "RecordFieldTag::BoxedRecord(&__PURUST_VTABLE_" <> childSn <> ")"
            Just FieldInt -> "RecordFieldTag::Int"
            Just FieldNumber -> "RecordFieldTag::Number"
            Just FieldFloat32 -> "RecordFieldTag::Float32"
            Just FieldBoolean -> "RecordFieldTag::Bool"
            Just FieldChar -> "RecordFieldTag::Char"
            Just (FieldValueEnum _ _ enumId) -> "RecordFieldTag::ValueEnum(" <> show enumId <> "u16)"
            Just (FieldRecord _ _ _) -> "RecordFieldTag::Value"
          descDecl =
            if not useDesc then ""
            else
              "static " <> descStaticName <> ": [RecordFieldDesc; " <> show (Array.length structFields) <> "] = [\n" <>
              Array.foldMap (\f ->
                let fidNum = if useFieldIds then case fieldIdOf f of
                      Just fid -> show fid <> "u16"
                      Nothing -> "0u16"
                    else "0u16"
                in "    RecordFieldDesc { name: " <> show f <> ", fid: " <> fidNum <> ", offset: std::mem::offset_of!(" <> structName <> ", " <> recordNames.field f <> ") as u32, tag: " <> fieldTagExpr f <> " },\n"
              ) structFields <>
              "];\n"
          deriveAttr = if allCopy then "#[derive(Clone, Copy, Default)]" else "#[derive(Clone, Default)]"
          sizeAssert = if inlineRec then "const _: () = assert!(std::mem::size_of::<" <> structName <> ">() <= 16);\n" else ""
          slotTy = if inlineRec then "InlineRec<Self>" else "PurustRecord"
          mutRecExpr = if inlineRec then "RecordSlot::rec_make_mut(r)" else "unsafe { perceus_ptr::PerceusPtr::<Self>::make_mut_raw(&mut r.ptr.0) }"
          recRef = if inlineRec then "self" else "__rec"
          readFieldsExpr = if inlineRec then "r.__purust_fields()" else "unsafe { Self::__purust_v_fields(r) }"
          borrowArms = Array.foldMap (\f ->
            let rhs = case fieldKindOfStruct structName f of
                  Just fk -> "Some(std::borrow::Cow::Owned(" <> fieldKindCoreBoxExpr fk ("self." <> recordNames.field f) <> "))"
                  Nothing -> case refKindOfStruct structName f of
                    Just FieldString -> "Some(std::borrow::Cow::Owned(Value::SharedString(self." <> recordNames.field f <> ".clone())))"
                    Just FieldPerceus -> "self." <> recordNames.field f <> ".as_ref().map(|__p| std::borrow::Cow::Owned(Value::FastPerceus(__p.clone())))"
                    Just (FieldBoxedRecord sn) -> "self." <> recordNames.field f <> ".as_ref().map(|__p| std::borrow::Cow::Owned(" <> sn <> "::from_perceus_into_value(__p.clone())))"
                    Nothing -> "self." <> recordNames.field f <> ".as_ref().map(std::borrow::Cow::Borrowed)"
            in "            " <> show f <> " => " <> rhs <> ",\n"
          ) structFields
          borrowIdArms =
            if not useFieldIds then ""
            else Array.foldMap (\f -> case fieldIdOf f of
              Just fid ->
                let rhs = case fieldKindOfStruct structName f of
                      Just fk -> "Some(std::borrow::Cow::Owned(" <> fieldKindCoreBoxExpr fk (recRef <> "." <> recordNames.field f) <> "))"
                      Nothing -> case refKindOfStruct structName f of
                        Just FieldString -> "Some(std::borrow::Cow::Owned(Value::SharedString(" <> recRef <> "." <> recordNames.field f <> ".clone())))"
                        Just FieldPerceus -> recRef <> "." <> recordNames.field f <> ".as_ref().map(|__p| std::borrow::Cow::Owned(Value::FastPerceus(__p.clone())))"
                        Just (FieldBoxedRecord sn) -> recRef <> "." <> recordNames.field f <> ".as_ref().map(|__p| std::borrow::Cow::Owned(" <> sn <> "::from_perceus_into_value(__p.clone())))"
                        Nothing -> recRef <> "." <> recordNames.field f <> ".as_ref().map(std::borrow::Cow::Borrowed)"
                in "            " <> show fid <> "u16 => " <> rhs <> ",\n"
              Nothing -> ""
            ) structFields
          setArms = Array.foldMap (\f -> case fieldKindOfStruct structName f of
            Just fk ->
              "            " <> show f <> " => { " <> coreSetCheck mutRecExpr fk "value" (recordNames.field f) <> " return None; } },\n"
            Nothing -> case refKindOfStruct structName f of
              Just rk ->
                "            " <> show f <> " => { " <> coreRefSetCheck mutRecExpr rk "value" (recordNames.field f) <> " return None; } },\n"
              Nothing ->
                "            " <> show f <> " => { " <> mutRecExpr <> "." <> recordNames.field f <> " = Some(value); return None; },\n"
          ) structFields
          vtableName = "__PURUST_VTABLE_" <> structName
          useArenaRecord = case mbUsage of
            Just u -> u.arenaRecords && not (Set.member structName u.mutatedStructs)
            Nothing -> false
          recordAllocFn = if useArenaRecord then "perceus_ptr::PerceusPtr::new_arena" else "perceus_ptr::PerceusPtr::new"
          vtableDecl =
            if inlineRec then ""
            else if useDesc then
              descDecl <>
              "static " <> vtableName <> ": RecordVTable = RecordVTable {\n" <>
              "    drop_unique_rc: perceus_ptr::PerceusPtr::<" <> structName <> ">::drop_unique_raw,\n" <>
              "    ensure_unique_raw: perceus_ptr::PerceusPtr::<" <> structName <> ">::ensure_unique_raw,\n" <>
              "    data_offset: perceus_ptr::PerceusPtr::<" <> structName <> ">::data_offset(),\n" <>
              "    fields_desc: &" <> descStaticName <> ",\n" <>
              "    freeze_raw: __purust_v_freeze_desc,\n" <>
              "    borrow: __purust_v_borrow_desc,\n" <>
              "    borrow_id: __purust_v_borrow_id,\n" <>
              "    set_or_widen: __purust_v_set_or_widen_desc,\n" <>
              "    fields: __purust_v_fields_desc,\n" <>
              "    merge_into: __purust_v_merge_into_desc,\n" <>
              "};\n"
            else
              "static " <> vtableName <> ": RecordVTable = RecordVTable {\n" <>
              "    drop_unique_rc: perceus_ptr::PerceusPtr::<" <> structName <> ">::drop_unique_raw,\n" <>
              "    ensure_unique_raw: perceus_ptr::PerceusPtr::<" <> structName <> ">::ensure_unique_raw,\n" <>
              "    data_offset: perceus_ptr::PerceusPtr::<" <> structName <> ">::data_offset(),\n" <>
              "    fields_desc: &[],\n" <>
              "    freeze_raw: |r: &PurustRecord| unsafe { if perceus_ptr::mark_immortal_raw_u32(r.ptr.0) { perceus_ptr::PerceusPtr::<" <> structName <> ">::ref_from_raw(r.ptr.0).freeze_immortal(); } },\n" <>
              "    borrow: " <> structName <> "::__purust_v_borrow,\n" <>
              "    borrow_id: " <> structName <> "::__purust_v_borrow_id,\n" <>
              "    set_or_widen: " <> structName <> "::__purust_set_or_widen,\n" <>
              "    fields: " <> structName <> "::__purust_v_fields,\n" <>
              "    merge_into: " <> structName <> "::__purust_v_merge_into,\n" <>
              "};\n"
          setOrWidenFnPrefix = if inlineRec then "    fn " else "    unsafe fn "
          boxedPerceusHelpers =
            if not (Set.member structName referencedBoxedTargets) then ""
            else
              "    #[inline]\n" <>
              "    pub fn from_perceus_into_value(p: perceus_ptr::PerceusPtr<Self>) -> Value { Value::Record(PurustRecord::from_perceus(p, &" <> vtableName <> ")) }\n" <>
              "    #[inline]\n" <>
              "    pub fn into_perceus_from_value(v: Value) -> perceus_ptr::PerceusPtr<Self> {\n" <>
              "        let this = std::mem::ManuallyDrop::new(v);\n" <>
              "        if let Value::Record(ref r) = *this {\n" <>
              "            if r.is_vtable(&" <> vtableName <> ") {\n" <>
              "                return unsafe { perceus_ptr::PerceusPtr::from_raw(r.as_raw_u8()) };\n" <>
              "            }\n" <>
              "        }\n" <>
              "        Self::into_perceus_from_value_slow(std::mem::ManuallyDrop::into_inner(this))\n" <>
              "    }\n" <>
              "    #[cold] #[inline(never)]\n" <>
              "    fn into_perceus_from_value_slow(v: Value) -> perceus_ptr::PerceusPtr<Self> {\n" <>
              "        if let Value::Record(ref r) = *v.resolve() {\n" <>
              "            if r.is_vtable(&" <> vtableName <> ") {\n" <>
              "                unsafe { perceus_ptr::inc_raw_u32(r.as_raw_u8()); }\n" <>
              "                return unsafe { perceus_ptr::PerceusPtr::from_raw(r.as_raw_u8()) };\n" <>
              "            }\n" <>
              "        }\n" <>
              "        " <> recordAllocFn <> "(*v.__purust_materialize_" <> structName <> "())\n" <>
              "    }\n"
          accessHelpers =
            if inlineRec then
              "    #[inline]\n" <>
              "    pub fn into_value(self) -> Value { Value::" <> structName <> "(InlineRec::new(self)) }\n" <>
              "    #[inline]\n" <>
              "    pub fn into_immortal_value(self) -> Value { Value::" <> structName <> "(InlineRec::new(self)) }\n" <>
              "    #[inline]\n" <>
              "    pub fn is_value(v: &Value) -> bool { matches!(v, Value::" <> structName <> "(_)) }\n" <>
              "    #[inline]\n" <>
              "    pub fn borrow_from_value(v: &Value) -> Option<&Self> { if let Value::" <> structName <> "(ref r) = v { Some(&r.0) } else { None } }\n" <>
              "    #[inline]\n" <>
              "    pub fn make_mut_in_value(v: &mut Value) -> Option<&mut Self> { if let Value::" <> structName <> "(ref mut r) = v { Some(&mut r.0) } else { None } }\n" <>
              "    #[inline]\n" <>
              "    pub fn try_unique_mut_in_value(v: &mut Value) -> Option<Result<&mut Self, &Self>> { if let Value::" <> structName <> "(ref mut r) = v { Some(Ok(&mut r.0)) } else { None } }\n" <>
              "    #[inline]\n" <>
              "    pub fn clone_if_value(v: &Value) -> Option<Value> { if let Value::" <> structName <> "(ref r) = v { Some(Value::" <> structName <> "(*r)) } else { None } }\n" <>
              "    #[inline]\n" <>
              "    pub fn ptr_eq_values(_a: &Value, _b: &Value) -> bool { false }\n" <>
              "    #[inline(never)]\n" <>
              "    fn __purust_borrow(&self, name: &str) -> Option<std::borrow::Cow<'_, Value>> {\n" <>
              "        self.__purust_field_borrow(name)\n    }\n" <>
              "    #[cold] #[inline(never)]\n" <>
              "    fn __purust_fields(&self) -> RecordFields {\n" <>
              "        let mut fields = RecordFields::with_capacity(" <> show (Array.length structFields) <> ");\n" <>
              copyFieldsOf "self" structName structFields <>
              "        fields\n    }\n" <>
              "    #[cold] #[inline(never)]\n" <>
              "    fn __purust_merge_into(&self, fields: &mut RecordFields) {\n" <>
              mergeFieldsOf "self" structName structFields <>
              "    }\n"
            else if useDesc then
              "    #[inline]\n" <>
              "    pub fn into_value(self) -> Value { Value::Record(PurustRecord::from_perceus(" <> recordAllocFn <> "(self), &" <> vtableName <> ")) }\n" <>
              "    #[inline]\n" <>
              "    pub fn into_immortal_value(self) -> Value { Value::Record(PurustRecord::from_perceus(perceus_ptr::PerceusPtr::new_immortal(self), &" <> vtableName <> ")) }\n" <>
              "    #[inline]\n" <>
              "    pub fn is_value(v: &Value) -> bool { matches!(v, Value::Record(ref r) if r.is_vtable(&" <> vtableName <> ")) }\n" <>
              "    #[inline]\n" <>
              "    pub fn borrow_from_value(v: &Value) -> Option<&Self> { if let Value::Record(ref r) = v { unsafe { r.downcast_ref::<Self>(&" <> vtableName <> ") } } else { None } }\n" <>
              "    #[inline]\n" <>
              "    pub fn make_mut_in_value(v: &mut Value) -> Option<&mut Self> { if let Value::Record(ref mut r) = v { unsafe { r.make_mut::<Self>(&" <> vtableName <> ") } } else { None } }\n" <>
              "    #[inline]\n" <>
              "    pub fn try_unique_mut_in_value(v: &mut Value) -> Option<Result<&mut Self, &Self>> { if let Value::Record(ref mut r) = v { unsafe { r.try_unique_mut::<Self>(&" <> vtableName <> ") } } else { None } }\n" <>
              "    #[inline]\n" <>
              "    pub fn clone_if_value(v: &Value) -> Option<Value> { if let Value::Record(ref r) = v { if r.is_vtable(&" <> vtableName <> ") { return Some(Value::Record(r.clone())); } } None }\n" <>
              "    #[inline]\n" <>
              "    pub fn ptr_eq_values(a: &Value, b: &Value) -> bool { matches!((a, b), (Value::Record(ra), Value::Record(rb)) if ra.is_vtable(&" <> vtableName <> ") && rb.is_vtable(&" <> vtableName <> ") && ra.ptr_eq(rb)) }\n" <>
              boxedPerceusHelpers
            else
              "    #[inline]\n" <>
              "    pub fn into_value(self) -> Value { Value::Record(PurustRecord::from_perceus(" <> recordAllocFn <> "(self), &" <> vtableName <> ")) }\n" <>
              "    #[inline]\n" <>
              "    pub fn into_immortal_value(self) -> Value { Value::Record(PurustRecord::from_perceus(perceus_ptr::PerceusPtr::new_immortal(self), &" <> vtableName <> ")) }\n" <>
              "    #[inline]\n" <>
              "    pub fn is_value(v: &Value) -> bool { matches!(v, Value::Record(ref r) if r.is_vtable(&" <> vtableName <> ")) }\n" <>
              "    #[inline]\n" <>
              "    pub fn borrow_from_value(v: &Value) -> Option<&Self> { if let Value::Record(ref r) = v { unsafe { r.downcast_ref::<Self>(&" <> vtableName <> ") } } else { None } }\n" <>
              "    #[inline]\n" <>
              "    pub fn make_mut_in_value(v: &mut Value) -> Option<&mut Self> { if let Value::Record(ref mut r) = v { unsafe { r.make_mut::<Self>(&" <> vtableName <> ") } } else { None } }\n" <>
              "    #[inline]\n" <>
              "    pub fn try_unique_mut_in_value(v: &mut Value) -> Option<Result<&mut Self, &Self>> { if let Value::Record(ref mut r) = v { unsafe { r.try_unique_mut::<Self>(&" <> vtableName <> ") } } else { None } }\n" <>
              "    #[inline]\n" <>
              "    pub fn clone_if_value(v: &Value) -> Option<Value> { if let Value::Record(ref r) = v { if r.is_vtable(&" <> vtableName <> ") { return Some(Value::Record(r.clone())); } } None }\n" <>
              "    #[inline]\n" <>
              "    pub fn ptr_eq_values(a: &Value, b: &Value) -> bool { matches!((a, b), (Value::Record(ra), Value::Record(rb)) if ra.is_vtable(&" <> vtableName <> ") && rb.is_vtable(&" <> vtableName <> ") && ra.ptr_eq(rb)) }\n" <>
              boxedPerceusHelpers <>
              "    #[inline(never)]\n" <>
              "    unsafe fn __purust_v_borrow<'a>(r: &'a PurustRecord, name: &str) -> Option<std::borrow::Cow<'a, Value>> {\n" <>
              "        unsafe { perceus_ptr::PerceusPtr::<Self>::ref_from_raw(r.ptr.0) }.__purust_field_borrow(name)\n    }\n" <>
              "    #[inline(never)]\n" <>
              "    unsafe fn __purust_v_borrow_id<'a>(r: &'a PurustRecord, fid: u16) -> Option<std::borrow::Cow<'a, Value>> {\n" <>
              "        let __rec = unsafe { perceus_ptr::PerceusPtr::<Self>::ref_from_raw(r.ptr.0) };\n" <>
              "        match fid {\n" <> borrowIdArms <> "            _ => None,\n        }\n    }\n" <>
              "    #[cold] #[inline(never)]\n" <>
              "    unsafe fn __purust_v_fields(r: &PurustRecord) -> RecordFields {\n" <>
              "        let __rec = unsafe { perceus_ptr::PerceusPtr::<Self>::ref_from_raw(r.ptr.0) };\n" <>
              "        let mut fields = RecordFields::with_capacity(" <> show (Array.length structFields) <> ");\n" <>
              copyFieldsOf "__rec" structName structFields <>
              "        fields\n    }\n" <>
              "    #[cold] #[inline(never)]\n" <>
              "    unsafe fn __purust_v_merge_into(r: &PurustRecord, fields: &mut RecordFields) {\n" <>
              "        let __rec = unsafe { perceus_ptr::PerceusPtr::<Self>::ref_from_raw(r.ptr.0) };\n" <>
              mergeFieldsOf "__rec" structName structFields <>
              "    }\n"
          freezeStmts = Array.foldMap (\f ->
            case lookupRecordFieldKind typedLayouts structName f of
              Just _ -> ""
              Nothing -> " self." <> recordNames.field f <> ".freeze_immortal();"
          ) structFields
          freezeImpl =
            if useDesc then
              if allCopy then "impl PurustFreeze for " <> structName <> " { #[inline(always)] fn freeze_immortal(&self) {} }\n\n"
              else "impl PurustFreeze for " <> structName <> " { #[inline] fn freeze_immortal(&self) { unsafe { __purust_desc_freeze(self as *const Self as *const u8, &" <> descStaticName <> "); } } }\n\n"
            else
              "impl PurustFreeze for " <> structName <> " { #[inline] fn freeze_immortal(&self) {" <> freezeStmts <> " } }\n\n"
          intoValueImpl =
            vtableDecl <>
            freezeImpl <>
            "impl " <> structName <> " {\n" <>
            accessHelpers <>
            (if useDesc then
              "    #[inline]\n" <>
              "    pub fn __purust_field_borrow(&self, name: &str) -> Option<std::borrow::Cow<'_, Value>> {\n" <>
              "        unsafe { __purust_desc_borrow(self as *const Self as *const u8, &" <> descStaticName <> ", name) }\n    }\n"
            else
              "    #[inline]\n" <>
              "    pub fn __purust_field_borrow(&self, name: &str) -> Option<std::borrow::Cow<'_, Value>> {\n" <>
              "        match name {\n" <> borrowArms <> "            _ => None,\n        }\n    }\n" <>
              "    #[inline(never)]\n" <>
              setOrWidenFnPrefix <> "__purust_set_or_widen(r: &mut " <> slotTy <> ", name: &str, value: Value) -> Option<Value> {\n" <>
              "        match name {\n" <> setArms <> "            _ => {},\n        }\n" <>
              "        let mut fields = " <> readFieldsExpr <> ";\n" <>
              "        fields.insert(name.to_owned(), value);\n" <>
              "        Some(Value::DynamicRecord(perceus_ptr::PerceusPtr::new(fields)))\n" <>
              "    }\n") <>
            "}\n\n" <>
            (if isFlatArrayRecord typedLayouts structName structFields then
              "impl FlatRecordElem for " <> structName <> " {\n" <>
              "    #[inline(always)]\n" <>
              "    fn into_val(self) -> Value { Self::into_value(self) }\n" <>
              "    #[inline(always)]\n" <>
              "    fn from_val_opt(v: &Value) -> Option<Self> { Self::borrow_from_value(v.resolve()).cloned() }\n" <>
              "}\n\n"
             else "")
      in deriveAttr <> "\npub struct " <> structName <> " {\n" <>
         Array.foldMap (\f ->
           let rustTy = case lookupRecordFieldKind typedLayouts structName f of
                 Just fk -> fieldKindRustType fk
                 Nothing -> case lookupRecordRefFieldKind typedLayouts structName f of
                   Just rk -> refFieldRustType rk
                   Nothing -> "Option<UnknownType>"
           in "    pub " <> recordNames.field f <> ": " <> rustTy <> ",\n"
         ) structFields <>
         "}\n" <> sizeAssert <> intoValueImpl
    ) allEntries

    inlineRecordVariants = Array.foldMap (\entry ->
      "    " <> entry.structName <> "(InlineRec<" <> entry.structName <> ">),\n"
    ) inlineEntries

    inlineCopyPat =
      "Value::Unit | Value::Null | Value::Int(_) | Value::Number(_) | Value::Float32(_) | Value::Bool(_) | Value::Char(_) | Value::EmptyArray | Value::StaticTypedFunc(_)" <>
      Array.foldMap (\entry -> " | Value::" <> entry.structName <> "(_)") inlineEntries

    getMethods = Array.foldMap (\f ->
      let sf = recordNames.method f
          field = recordNames.field f
          isReserved = not (Array.elem f genericFields)
          matchingEntries = Array.filter (\entry -> Array.elem f entry.fields) inlineEntries
          matchingBoxed = Array.filter (\entry -> Array.elem f entry.fields) boxedEntries
          fastBoxedGetArm =
            if Array.length matchingBoxed == 1 then
              let checks = Array.foldMap (\entry ->
                    let expr = case fieldKindOfStruct entry.structName f of
                          Just fk -> fieldKindCoreBoxExpr fk ("r." <> field)
                          Nothing -> case refKindOfStruct entry.structName f of
                            Just rk -> refFieldCoreBoxExpr rk ("r." <> field)
                            Nothing -> "r." <> field <> ".clone().unwrap()"
                    in "                if let Some(r) = unsafe { rec.downcast_ref::<" <> entry.structName <> ">(&__PURUST_VTABLE_" <> entry.structName <> ") } { return " <> expr <> "; }\n"
                  ) matchingBoxed
              in "            Value::Record(ref rec) => {\n" <> checks <> "                self.__purust_dyn_get_slow(" <> show f <> ")\n            },\n"
            else if useFieldIds && Array.length matchingBoxed > 1 then
              case fieldIdOf f of
                Just fid -> "            Value::Record(ref rec) => { if let Some(v) = rec.borrow_id(" <> show fid <> "u16) { return v.into_owned(); } self.__purust_dyn_get_slow(" <> show f <> ") },\n"
                Nothing -> ""
            else ""
          matchArms = Array.foldMap (\entry ->
            let expr = case fieldKindOfStruct entry.structName f of
                  Just fk -> fieldKindCoreBoxExpr fk ("r." <> field)
                  Nothing -> "r." <> field <> ".clone().unwrap()"
            in "            Value::" <> entry.structName <> "(r) => " <> expr <> ",\n"
          ) matchingEntries
          slowBody =
            "        match self.resolve() {\n" <> matchArms <>
            "            Value::Record(r) => r.borrow(" <> show f <> ").expect(\"Missing record field\").into_owned(),\n" <>
            genericFieldArm f ("            Value::Record_a(r) => r.get_field(" <> show f <> ").cloned().unwrap(),\n") <>
            "            Value::DynamicRecord(r) => r.get(" <> show f <> ").cloned().expect(\"Missing record field\"),\n" <>
            "            Value::NativeRecord(r) => r.get(" <> show f <> ").expect(\"Missing record field\").into_owned(),\n" <>
            "            Value::NativeElement(r, index) => r.field(*index, " <> show f <> ").expect(\"Missing record field\").into_owned(),\n" <>
            "            _ => panic!(\"Expected record with field " <> sf <> "\"),\n" <>
            "        }\n"
      in if not isReserved && Array.null matchingEntries && fastBoxedGetArm == "" then
           "    #[inline]\n    pub fn get_" <> sf <> "(&self) -> UnknownType { self.__purust_dyn_get_slow(" <> show f <> ") }\n"
         else if not isReserved && Array.length matchingEntries <= 4 then
           "    #[inline]\n    pub fn get_" <> sf <> "(&self) -> UnknownType {\n" <>
           "        match self {\n" <> matchArms <> fastBoxedGetArm <>
           "            _ => self.__purust_dyn_get_slow(" <> show f <> "),\n" <>
           "        }\n    }\n"
         else if Array.length matchingEntries > 0 && Array.length matchingEntries <= 4 then
           "    #[inline]\n    pub fn get_" <> sf <> "(&self) -> UnknownType {\n" <>
           "        match self {\n" <> matchArms <> fastBoxedGetArm <>
           "            _ => self.get_" <> sf <> "_slow(),\n" <>
           "        }\n    }\n" <>
           "    #[cold] #[inline(never)]\n    fn get_" <> sf <> "_slow(&self) -> UnknownType {\n" <> slowBody <> "    }\n"
         else
           "    pub fn get_" <> sf <> "(&self) -> UnknownType {\n" <> slowBody <> "    }\n"
    ) getFields

    dynamicGetMethod =
      "    #[inline]\n" <>
      "    pub fn __purust_get_field(&self, name: &str) -> Option<Value> {\n" <>
      "        self.__purust_field_borrow(name).map(|value| value.into_owned())\n" <>
      "    }\n" <>
      "    #[cold] #[inline(never)]\n" <>
      "    pub fn __purust_dyn_get_slow(&self, name: &str) -> UnknownType {\n" <>
      "        self.__purust_get_field(name).unwrap_or_else(|| panic!(\"Expected record with field {}\", name))\n" <>
      "    }\n" <>
      "    #[cold] #[inline(never)]\n" <>
      "    pub fn __purust_dyn_borrow_slow(&self, name: &str) -> std::borrow::Cow<'_, UnknownType> {\n" <>
      "        self.__purust_field_borrow(name).unwrap_or_else(|| panic!(\"Expected record with field {}\", name))\n" <>
      "    }\n" <>
      "    #[cold] #[inline(never)]\n" <>
      "    pub fn __purust_dyn_set_slow(&mut self, name: &str, val: UnknownType) {\n" <>
      "        let cur = std::mem::replace(self, Value::Unit);\n" <>
      "        *self = cur.__purust_set_field(name, val);\n" <>
      "    }\n"

    -- Foreign insertion can extend a closed shape or use a runtime-only key.
    -- Keep existing native shapes for replacements; only widen when necessary.
    -- All updates use COW and retain the other values without evaluating them.
    isAsciiStr s = Array.all (\c -> Char.toCharCode c < 128) (SCU.toCharArray s)
    setSparseFields names =
      let sortedNames = Array.sort names
          arrLit = String.joinWith ", " (map show sortedNames)
          lookupExpr =
            if Array.all isAsciiStr sortedNames then "__PURUST_GENERIC_FIELDS.binary_search(&name).is_ok()"
            else "__PURUST_GENERIC_FIELDS.iter().any(|&k| k == name)"
      in "{ const __PURUST_GENERIC_FIELDS: &[&str] = &[" <> arrLit <> "]; if " <> lookupExpr <> " { perceus_ptr::PerceusPtr::make_mut(r).set_field(name, value); return self; } let mut fields = RecordFields::new(); for (key, value) in &r.fields { fields.insert(key.clone(), value.clone()); } fields.insert(name.to_owned(), value); return Value::DynamicRecord(perceus_ptr::PerceusPtr::new(fields)); }"
    dynamicBorrowMethod =
      "    pub fn __purust_field_borrow(&self, name: &str) -> Option<std::borrow::Cow<'_, Value>> {\n" <>
      "        match self.resolve() {\n" <>
      Array.foldMap (\entry ->
        "            Value::" <> entry.structName <> "(r) => r.__purust_borrow(name),\n"
      ) inlineEntries <>
      "            Value::Record(r) => r.borrow(name),\n" <>
      "            Value::Record_a(r) => r.get_field(name).map(std::borrow::Cow::Borrowed),\n" <>
      "            Value::DynamicRecord(r) => r.get(name).map(std::borrow::Cow::Borrowed),\n" <>
      "            Value::NativeRecord(r) => r.get(name),\n" <>
      "            Value::NativeElement(r, index) => r.field(*index, name),\n" <>
      "            _ => panic!(\"Expected record\"),\n" <>
      "        }\n    }\n"

    dynamicSetMethod =
      "    pub fn __purust_set_field(mut self, name: &str, value: Value) -> Value {\n" <>
      "        if matches!(self, Value::Thunk(_)) { self = self.resolve().clone(); }\n" <>
      "        match &mut self {\n" <>
      Array.foldMap (\entry ->
        "            Value::" <> entry.structName <> "(r) => if let Some(w) = " <> entry.structName <> "::__purust_set_or_widen(r, name, value) { return w; } else { return self; },\n"
      ) inlineEntries <>
      "            Value::Record(r) => if let Some(w) = r.set_or_widen(name, value) { return w; } else { return self; },\n" <>
      "            Value::Record_a(r) => " <> setSparseFields genericFields <> ",\n" <>
       "            Value::DynamicRecord(r) => { perceus_ptr::PerceusPtr::make_mut(r).insert(name.to_owned(), value); return self; },\n" <>
       "            Value::NativeRecord(r) => { let mut fields = r.fields(); fields.insert(name.to_owned(), value); return Value::DynamicRecord(perceus_ptr::PerceusPtr::new(fields)); },\n" <>
       "            Value::NativeElement(r, index) => { let mut fields = r.record(*index).expect(\"Expected record\").fields(); fields.insert(name.to_owned(), value); return Value::DynamicRecord(perceus_ptr::PerceusPtr::new(fields)); },\n" <>
      "            _ => panic!(\"Expected record\"),\n        }\n    }\n"

    recordEntriesMethod =
      "    pub fn __purust_record_fields(&self) -> Option<RecordFields> {\n" <>
      "        match self.resolve() {\n" <>
      Array.foldMap (\entry ->
        "            Value::" <> entry.structName <> "(r) => Some(r.__purust_fields()),\n"
      ) inlineEntries <>
      "            Value::Record(r) => Some(r.fields()),\n" <>
      "            Value::Record_a(r) => { let mut fields = RecordFields::with_capacity(r.fields.len()); for (key, value) in &r.fields { fields.insert(key.clone(), value.clone()); } Some(fields) },\n" <>
       "            Value::DynamicRecord(r) => Some((**r).clone()),\n" <>
       "            Value::NativeRecord(r) => Some(r.fields()),\n" <>
       "            Value::NativeElement(r, index) => r.record(*index).map(|record| record.fields()),\n" <>
      "            _ => None,\n        }\n    }\n" <>
      "    pub fn __purust_merge_into(&self, fields: &mut RecordFields) -> bool {\n" <>
      "        match self.resolve() {\n" <>
      Array.foldMap (\entry ->
        "            Value::" <> entry.structName <> "(r) => { r.__purust_merge_into(fields); true },\n"
      ) inlineEntries <>
      "            Value::Record(r) => { r.merge_into(fields); true },\n" <>
      "            Value::Record_a(r) => { for (key, value) in &r.fields { fields.insert(key.clone(), value.clone()); } true },\n" <>
      "            Value::DynamicRecord(r) => { fields.extend_from(r); true },\n" <>
      "            Value::NativeRecord(r) => { for &key in r.keys() { fields.insert_static(key, r.get(key).expect(\"native record key\").into_owned()); } true },\n" <>
      "            Value::NativeElement(r, index) => match r.record(*index) { Some(rec) => { for &key in rec.keys() { fields.insert_static(key, rec.get(key).expect(\"native record key\").into_owned()); } true }, None => false },\n" <>
      "            _ => false,\n        }\n    }\n"

    -- Keep the ordinary owned getters for escaping values. Scalar consumers
    -- can borrow a whole projection path and copy only its final primitive.
    borrowMethods = Array.foldMap (\f ->
      let sf = recordNames.method f
          field = recordNames.field f
          isReserved = not (Array.elem f genericFields)
          matchingEntries = Array.filter (\entry -> Array.elem f entry.fields) inlineEntries
          matchingBoxed = Array.filter (\entry -> Array.elem f entry.fields) boxedEntries
          fastBoxedBorrowArm =
            if Array.length matchingBoxed == 1 then
              let checks = Array.foldMap (\entry ->
                    let expr = case fieldKindOfStruct entry.structName f of
                          Just fk -> "std::borrow::Cow::Owned(" <> fieldKindCoreBoxExpr fk ("r." <> field) <> ")"
                          Nothing -> case refKindOfStruct entry.structName f of
                            Just rk -> "std::borrow::Cow::Owned(" <> refFieldCoreBoxExpr rk ("r." <> field) <> ")"
                            Nothing -> "std::borrow::Cow::Borrowed(r." <> field <> ".as_ref().unwrap())"
                    in "                if let Some(r) = unsafe { rec.downcast_ref::<" <> entry.structName <> ">(&__PURUST_VTABLE_" <> entry.structName <> ") } { return " <> expr <> "; }\n"
                  ) matchingBoxed
              in "            Value::Record(ref rec) => {\n" <> checks <> "                self.__purust_dyn_borrow_slow(" <> show f <> ")\n            },\n"
            else if useFieldIds && Array.length matchingBoxed > 1 then
              case fieldIdOf f of
                Just fid -> "            Value::Record(ref rec) => { if let Some(v) = rec.borrow_id(" <> show fid <> "u16) { return v; } self.__purust_dyn_borrow_slow(" <> show f <> ") },\n"
                Nothing -> ""
            else ""
          matchArms = Array.foldMap (\entry -> case fieldKindOfStruct entry.structName f of
            Just fk -> "            Value::" <> entry.structName <> "(r) => return std::borrow::Cow::Owned(" <> fieldKindCoreBoxExpr fk ("r." <> field) <> "),\n"
            Nothing -> "            Value::" <> entry.structName <> "(r) => r." <> field <> ".as_ref().unwrap(),\n"
          ) matchingEntries
          fastArms = Array.foldMap (\entry -> case fieldKindOfStruct entry.structName f of
            Just fk -> "            Value::" <> entry.structName <> "(r) => std::borrow::Cow::Owned(" <> fieldKindCoreBoxExpr fk ("r." <> field) <> "),\n"
            Nothing -> "            Value::" <> entry.structName <> "(r) => std::borrow::Cow::Borrowed(r." <> field <> ".as_ref().unwrap()),\n"
          ) matchingEntries
          slowBody =
            "        std::borrow::Cow::Borrowed(match self.resolve() {\n" <> matchArms <>
            "            Value::Record(r) => return r.borrow(" <> show f <> ").expect(\"Missing record field\"),\n" <>
            genericFieldArm f ("            Value::Record_a(r) => r.get_field(" <> show f <> ").unwrap(),\n") <>
            "            Value::DynamicRecord(r) => r.get(" <> show f <> ").expect(\"Missing record field\"),\n" <>
            "            Value::NativeRecord(r) => return r.get(" <> show f <> ").expect(\"Missing record field\"),\n" <>
            "            Value::NativeElement(r, index) => return r.field(*index, " <> show f <> ").expect(\"Missing record field\"),\n" <>
            "            _ => panic!(\"Expected record with field " <> sf <> "\"),\n" <>
            "        })\n"
      in if not isReserved && Array.null matchingEntries && fastBoxedBorrowArm == "" then
           "    #[inline]\n    pub fn __purust_borrow_" <> sf <> "(&self) -> std::borrow::Cow<'_, UnknownType> { self.__purust_dyn_borrow_slow(" <> show f <> ") }\n" <>
           "    #[cold] #[inline(never)]\n    pub fn __purust_borrow_" <> sf <> "_slow(&self) -> std::borrow::Cow<'_, UnknownType> { self.__purust_dyn_borrow_slow(" <> show f <> ") }\n"
         else if not isReserved && Array.length matchingEntries <= 4 then
           "    #[inline]\n    pub fn __purust_borrow_" <> sf <> "(&self) -> std::borrow::Cow<'_, UnknownType> {\n" <>
           "        match self {\n" <> fastArms <> fastBoxedBorrowArm <>
           "            _ => self.__purust_dyn_borrow_slow(" <> show f <> "),\n" <>
           "        }\n    }\n" <>
           "    #[cold] #[inline(never)]\n    pub fn __purust_borrow_" <> sf <> "_slow(&self) -> std::borrow::Cow<'_, UnknownType> { self.__purust_dyn_borrow_slow(" <> show f <> ") }\n"
         else if Array.length matchingEntries > 0 && Array.length matchingEntries <= 4 then
           "    #[inline]\n    pub fn __purust_borrow_" <> sf <> "(&self) -> std::borrow::Cow<'_, UnknownType> {\n" <>
           "        match self {\n" <> fastArms <> fastBoxedBorrowArm <>
           "            _ => self.__purust_borrow_" <> sf <> "_slow(),\n" <>
           "        }\n    }\n" <>
           "    #[cold] #[inline(never)]\n    pub fn __purust_borrow_" <> sf <> "_slow(&self) -> std::borrow::Cow<'_, UnknownType> {\n" <> slowBody <> "    }\n"
         else
           "    pub fn __purust_borrow_" <> sf <> "(&self) -> std::borrow::Cow<'_, UnknownType> {\n" <> slowBody <> "    }\n" <>
           "    #[cold] #[inline(never)]\n    pub fn __purust_borrow_" <> sf <> "_slow(&self) -> std::borrow::Cow<'_, UnknownType> { self.__purust_borrow_" <> sf <> "() }\n"
    ) borrowFields

    materializeMethods = Array.foldMap (\entry ->
      let structName = entry.structName
          fs = entry.fields
          hasEmbeddedRec = Array.any (\f -> case fieldKindOfStruct structName f of
            Just (FieldRecord _ _ _) -> true
            _ -> false
          ) fs
          hasBoxedRecField = Array.any (\f -> case refKindOfStruct structName f of
            Just (FieldBoxedRecord _) -> true
            _ -> false
          ) fs
          useDescMat = not (isInlineEntry entry) && not hasEmbeddedRec && not hasBoxedRecField
          fieldInits = Array.foldMap (\f ->
            let rf = recordNames.field f
                rawGet = "resolved.__purust_get_field(" <> show f <> ")"
                rhs = case fieldKindOfStruct structName f of
                  Just FieldInt -> fieldKindStoreExpr FieldInt (rawGet <> ".map(|__v| __v.into_int()).unwrap_or_default()")
                  Just FieldNumber -> rawGet <> ".map(|__v| __v.into_number()).unwrap_or_default()"
                  Just FieldFloat32 -> rawGet <> ".map(|__v| __v.into_float32()).unwrap_or_default()"
                  Just FieldBoolean -> rawGet <> ".map(|__v| __v.into_bool()).unwrap_or_default()"
                  Just FieldChar -> rawGet <> ".map(|__v| __v.into_char()).unwrap_or_default()"
                  Just (FieldValueEnum _ _ enumId) -> rawGet <> ".and_then(|__v| __purust_unbox_value_enum(" <> show enumId <> ", &__v)).unwrap_or(0u8)"
                  Just (FieldRecord sn _ _) -> rawGet <> ".map(|__v| if let Some(__r) = " <> sn <> "::borrow_from_value(__v.resolve()) { *__r } else { *__v.__purust_materialize_" <> sn <> "() }).unwrap_or_default()"
                  Nothing -> case refKindOfStruct structName f of
                    Just FieldString -> rawGet <> ".map(|__v| __v.into_purs_string()).unwrap_or_default()"
                    Just FieldPerceus -> rawGet <> ".map(|__v| __v.into_purust_perceus())"
                    Just (FieldBoxedRecord sn) -> rawGet <> ".map(|__v| " <> sn <> "::into_perceus_from_value(__v))"
                    Nothing -> rawGet
            in "            " <> rf <> ": " <> rhs <> ",\n"
          ) fs
      in if useDescMat then
           "    #[cold]\n    #[inline(never)]\n    pub fn __purust_materialize_" <> structName <> "(self) -> Box<" <> structName <> "> {\n" <>
           "        let resolved = self.resolve();\n" <>
           "        if let Some(r) = " <> structName <> "::borrow_from_value(resolved) { return Box::new(r.clone()); }\n" <>
           "        let mut out = Box::new(" <> structName <> "::default());\n" <>
           "        unsafe { __purust_desc_materialize(resolved, (&mut *out) as *mut " <> structName <> " as *mut u8, &__PURUST_FIELDS_" <> structName <> "); }\n" <>
           "        out\n    }\n"
         else
           "    #[cold]\n    #[inline(never)]\n    pub fn __purust_materialize_" <> structName <> "(self) -> Box<" <> structName <> "> {\n" <>
           "        let resolved = self.resolve();\n" <>
           "        if let Some(r) = " <> structName <> "::borrow_from_value(resolved) { return Box::new(r.clone()); }\n" <>
           "        Box::new(" <> structName <> " {\n" <> fieldInits <> "            ..Default::default()\n        })\n    }\n"
    ) matEntries

    setMethods = Array.foldMap (\f ->
      let sf = recordNames.method f
          field = recordNames.field f
          isReserved = not (Array.elem f genericFields)
          matchingEntries = Array.filter (\entry -> Array.elem f entry.fields) inlineEntries
          matchingBoxed = Array.filter (\entry -> Array.elem f entry.fields) boxedEntries
          setWidenCall =
            if useFieldIds then case fieldIdOf f of
              Just fid -> "r.set_or_widen_id(" <> show fid <> "u16, " <> show f <> ", val)"
              Nothing -> "r.set_or_widen(" <> show f <> ", val)"
            else "r.set_or_widen(" <> show f <> ", val)"
          boxedSetArm =
            if Array.length matchingBoxed /= 1 then
              "            Value::Record(r) => { if let Some(w) = " <> setWidenCall <> " { *self = w; } },\n"
            else
              let checks = Array.foldMap (\entry -> case fieldKindOfStruct entry.structName f of
                    Just fk ->
                      "                if r.is_vtable(&__PURUST_VTABLE_" <> entry.structName <> ") {\n" <>
                      "                    " <> coreSetCheck ("unsafe { perceus_ptr::PerceusPtr::<" <> entry.structName <> ">::make_mut_raw(&mut r.ptr.0) }") fk "val" field <> " return; }\n" <>
                      "                    if let Some(w) = " <> setWidenCall <> " { *self = w; }\n" <>
                      "                    return;\n" <>
                      "                }\n"
                    Nothing -> case refKindOfStruct entry.structName f of
                      Just rk ->
                        "                if r.is_vtable(&__PURUST_VTABLE_" <> entry.structName <> ") {\n" <>
                        "                    " <> coreRefSetCheck ("unsafe { perceus_ptr::PerceusPtr::<" <> entry.structName <> ">::make_mut_raw(&mut r.ptr.0) }") rk "val" field <> " return; }\n" <>
                        "                    if let Some(w) = " <> setWidenCall <> " { *self = w; }\n" <>
                        "                    return;\n" <>
                        "                }\n"
                      Nothing ->
                        "                if let Some(mut_r) = unsafe { r.make_mut::<" <> entry.structName <> ">(&__PURUST_VTABLE_" <> entry.structName <> ") } { mut_r." <> field <> " = Some(val); return; }\n"
                  ) matchingBoxed
              in "            Value::Record(r) => {\n" <> checks <> "                if let Some(w) = " <> setWidenCall <> " { *self = w; }\n            },\n"
          matchArms = Array.foldMap (\entry -> case fieldKindOfStruct entry.structName f of
            Just fk ->
              "            Value::" <> entry.structName <> "(r) => {\n" <>
              "                " <> coreSetCheck "RecordSlot::rec_make_mut(r)" fk "val" field <> "\n" <>
              "                } else {\n" <>
              "                    *self = self.clone().__purust_set_field(" <> show f <> ", val);\n" <>
              "                }\n" <>
              "            },\n"
            Nothing ->
              "            Value::" <> entry.structName <> "(r) => {\n" <>
              "                let mut mut_r = RecordSlot::rec_make_mut(r);\n" <>
              "                mut_r." <> field <> " = Some(val);\n" <>
              "            },\n"
          ) matchingEntries
          slowBody =
            "        if matches!(self, Value::Thunk(_)) { *self = self.resolve().clone(); }\n" <>
            "        match self {\n" <> matchArms <>
            "            Value::Record(r) => { if let Some(w) = r.set_or_widen(" <> show f <> ", val) { *self = w; } },\n" <>
            genericFieldArm f ("            Value::Record_a(r) => {\n" <>
            "                perceus_ptr::PerceusPtr::make_mut(r).set_field(" <> show f <> ", val);\n" <>
            "            },\n") <>
            "            Value::DynamicRecord(r) => { perceus_ptr::PerceusPtr::make_mut(r).insert(" <> show f <> ".to_owned(), val); },\n" <>
            "            _ => self.__purust_dyn_set_slow(" <> show f <> ", val),\n" <>
            "        }\n"
      in if not isReserved && Array.null matchingEntries && Array.length matchingBoxed /= 1 then
           "    #[inline]\n    pub fn set_" <> sf <> "(&mut self, val: UnknownType) { if let Value::Record(r) = self { if let Some(w) = " <> setWidenCall <> " { *self = w; } } else { self.__purust_dyn_set_slow(" <> show f <> ", val); } }\n"
         else if not isReserved && Array.length matchingEntries <= 4 then
           "    #[inline]\n    pub fn set_" <> sf <> "(&mut self, val: UnknownType) {\n" <>
           "        match self {\n" <> matchArms <> boxedSetArm <>
           "            _ => self.__purust_dyn_set_slow(" <> show f <> ", val),\n" <>
           "        }\n    }\n"
         else if Array.length matchingEntries > 0 && Array.length matchingEntries <= 4 then
           "    #[inline]\n    pub fn set_" <> sf <> "(&mut self, val: UnknownType) {\n" <>
           "        match self {\n" <> matchArms <> boxedSetArm <>
           "            _ => self.set_" <> sf <> "_slow(val),\n" <>
           "        }\n    }\n" <>
           "    #[cold] #[inline(never)]\n    fn set_" <> sf <> "_slow(&mut self, val: UnknownType) {\n" <> slowBody <> "    }\n"
         else
           "    pub fn set_" <> sf <> "(&mut self, val: UnknownType) {\n" <> slowBody <> "    }\n"
    ) setFields

    inlineEntryCount = Array.length inlineEntries

  in
    { recordStructs
    , inlineRecordVariants
    , inlineEntryCount
    , inlineCopyPat
    , getMethods
    , dynamicGetMethod
    , dynamicBorrowMethod
    , dynamicSetMethod
    , recordEntriesMethod
    , borrowMethods
    , materializeMethods
    , setMethods
    }
