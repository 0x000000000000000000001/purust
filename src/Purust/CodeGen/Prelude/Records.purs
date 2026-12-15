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
import Data.Maybe (Maybe(..), isJust)
import Data.Set as Set
import Data.String as String
import Data.String.CodeUnits as SCU
import Data.String.Pattern (Pattern(..))
import Purust.Analysis.RecordLayouts (RecordFieldKind(..), TypedRecordLayouts, fieldKindCoreBoxExpr, fieldKindRustType, fieldKindStoreExpr, isInlineCopyRecord, lookupRecordFieldKind, specializedShapesFromLayouts, valueEnumFieldsFromLayouts)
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
  , boxedRecordVariants :: String
  , recordCloneArms :: String
  , recordPerceusRawArms :: String
  , recordIdentityArms :: String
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
    getFields = case mbUsage of
      Nothing -> validUniqueFields
      Just u -> Array.filter (\f -> Set.member (recordNames.method f) u.getMethods) validUniqueFields
    borrowFields = case mbUsage of
      Nothing -> validUniqueFields
      Just u -> Array.filter (\f -> Set.member (recordNames.method f) u.borrowMethods) validUniqueFields
    setFields = case mbUsage of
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
    allEntries = case mbUsage of
      Nothing -> rawEntries
      Just u -> Array.filter (\entry -> Set.member entry.structName u.structs || Set.member entry.structName u.materializeMethods) rawEntries
    matEntries = case mbUsage of
      Nothing -> allEntries
      Just u -> Array.filter (\entry -> Set.member entry.structName u.materializeMethods) allEntries

    fieldKindOfStruct structName f = lookupRecordFieldKind typedLayouts structName f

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

    coreSetCheck :: RecordFieldKind -> String -> String -> String
    coreSetCheck fk valVar field = case fk of
      FieldInt -> "if let Value::Int(__sv) = " <> valVar <> " { RecordSlot::rec_make_mut(r)." <> field <> " = " <> fieldKindStoreExpr fk "__sv" <> ";"
      FieldNumber -> "if let Value::Number(__sv) = " <> valVar <> " { RecordSlot::rec_make_mut(r)." <> field <> " = __sv;"
      FieldBoolean -> "if let Value::Bool(__sv) = " <> valVar <> " { RecordSlot::rec_make_mut(r)." <> field <> " = __sv;"
      FieldChar -> "if let Value::Char(__sv) = " <> valVar <> " { RecordSlot::rec_make_mut(r)." <> field <> " = __sv;"
      FieldValueEnum _ _ enumId -> "if let Some(__sv) = __purust_unbox_value_enum(" <> show enumId <> ", &" <> valVar <> ") { RecordSlot::rec_make_mut(r)." <> field <> " = __sv;"

    copyFieldsOf structName names = Array.foldMap (\f -> case fieldKindOfStruct structName f of
      Just fk -> "        fields.push(" <> show f <> ", " <> fieldKindCoreBoxExpr fk ("self." <> recordNames.field f) <> ");\n"
      Nothing -> "        if let Some(value) = &self." <> recordNames.field f <> " { fields.push(" <> show f <> ", value.clone()); }\n"
    ) names
    mergeFieldsOf structName names = Array.foldMap (\f -> case fieldKindOfStruct structName f of
      Just fk -> "        fields.insert_static(" <> show f <> ", " <> fieldKindCoreBoxExpr fk ("self." <> recordNames.field f) <> ");\n"
      Nothing -> "        if let Some(value) = &self." <> recordNames.field f <> " { fields.insert_static(" <> show f <> ", value.clone()); }\n"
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
      "}\n\n"

    recordStructs = valueEnumSupport <> inlineSlotSupport <> Array.foldMap (\entry ->
      let structName = entry.structName
          structFields = entry.fields
          allCopy = not (Array.null structFields) && Array.all (\f -> isJust (lookupRecordFieldKind typedLayouts structName f)) structFields
          inlineRec = isInlineEntry entry
          deriveAttr = if allCopy then "#[derive(Clone, Copy, Default)]" else "#[derive(Clone, Default)]"
          sizeAssert = if inlineRec then "const _: () = assert!(std::mem::size_of::<" <> structName <> ">() <= 16);\n" else ""
          slotTy = if inlineRec then "InlineRec<Self>" else "perceus_ptr::PerceusPtr<Self>"
          borrowArms = Array.foldMap (\f ->
            let rhs = case fieldKindOfStruct structName f of
                  Just fk -> "Some(std::borrow::Cow::Owned(" <> fieldKindCoreBoxExpr fk ("self." <> recordNames.field f) <> "))"
                  Nothing -> "self." <> recordNames.field f <> ".as_ref().map(std::borrow::Cow::Borrowed)"
            in "            " <> show f <> " => " <> rhs <> ",\n"
          ) structFields
          setArms = Array.foldMap (\f -> case fieldKindOfStruct structName f of
            Just fk ->
              "            " <> show f <> " => { " <> coreSetCheck fk "value" (recordNames.field f) <> " return None; } },\n"
            Nothing ->
              "            " <> show f <> " => { RecordSlot::rec_make_mut(r)." <> recordNames.field f <> " = Some(value); return None; },\n"
          ) structFields
          intoValueImpl =
            "impl " <> structName <> " {\n" <>
            "    #[inline(always)]\n" <>
            "    pub fn into_value(self) -> Value {\n" <>
            "        Value::" <> structName <> "(" <> (if inlineRec then "InlineRec::new(self)" else "perceus_ptr::PerceusPtr::new(self)") <> ")\n" <>
            "    }\n" <>
            "    #[cold] #[inline(never)]\n" <>
            "    fn __purust_borrow(&self, name: &str) -> Option<std::borrow::Cow<'_, Value>> {\n" <>
            "        match name {\n" <> borrowArms <> "            _ => None,\n        }\n    }\n" <>
            "    #[cold] #[inline(never)]\n" <>
            "    fn __purust_fields(&self) -> RecordFields {\n" <>
            "        let mut fields = RecordFields::with_capacity(" <> show (Array.length structFields) <> ");\n" <>
            copyFieldsOf structName structFields <>
            "        fields\n    }\n" <>
            "    #[cold] #[inline(never)]\n" <>
            "    fn __purust_merge_into(&self, fields: &mut RecordFields) {\n" <>
            mergeFieldsOf structName structFields <>
            "    }\n" <>
            "    #[cold] #[inline(never)]\n" <>
            "    fn __purust_set_or_widen(r: &mut " <> slotTy <> ", name: &str, value: Value) -> Option<Value> {\n" <>
            "        match name {\n" <> setArms <> "            _ => {},\n        }\n" <>
            "        let mut fields = r.__purust_fields();\n" <>
            "        fields.insert(name.to_owned(), value);\n" <>
            "        Some(Value::DynamicRecord(perceus_ptr::PerceusPtr::new(fields)))\n" <>
            "    }\n}\n\n"
      in deriveAttr <> "\npub struct " <> structName <> " {\n" <>
         Array.foldMap (\f ->
           let rustTy = case lookupRecordFieldKind typedLayouts structName f of
                 Just fk -> fieldKindRustType fk
                 Nothing -> "Option<UnknownType>"
           in "    pub " <> recordNames.field f <> ": " <> rustTy <> ",\n"
         ) structFields <>
         "}\n" <> sizeAssert <> intoValueImpl
    ) allEntries

    inlineRecordVariants = Array.foldMap (\entry ->
      "    " <> entry.structName <> "(InlineRec<" <> entry.structName <> ">),\n"
    ) inlineEntries

    inlineCopyPat =
      "Value::Unit | Value::Null | Value::Int(_) | Value::Number(_) | Value::Bool(_) | Value::Char(_)" <>
      Array.foldMap (\entry -> " | Value::" <> entry.structName <> "(_)") inlineEntries

    boxedRecordVariants = Array.foldMap (\entry ->
      "    " <> entry.structName <> "(perceus_ptr::PerceusPtr<" <> entry.structName <> ">),\n"
    ) boxedEntries

    recordCloneArms = Array.foldMap (\entry ->
      "            Value::" <> entry.structName <> "(v) => Value::" <> entry.structName <> "(v.clone()),\n"
    ) boxedEntries

    getMethods = Array.foldMap (\f ->
      let sf = recordNames.method f
          field = recordNames.field f
          isReserved = not (Array.elem f genericFields)
          matchingEntries = Array.filter (\entry -> Array.elem f entry.fields) allEntries
          matchArms = Array.foldMap (\entry ->
            let expr = case fieldKindOfStruct entry.structName f of
                  Just fk -> fieldKindCoreBoxExpr fk ("r." <> field)
                  Nothing -> "r." <> field <> ".clone().unwrap()"
            in "            Value::" <> entry.structName <> "(r) => " <> expr <> ",\n"
          ) matchingEntries
          slowBody =
            "        match self.resolve() {\n" <> matchArms <>
            genericFieldArm f ("            Value::Record_a(r) => r.get_field(" <> show f <> ").cloned().unwrap(),\n") <>
            "            Value::DynamicRecord(r) => r.get(" <> show f <> ").cloned().expect(\"Missing record field\"),\n" <>
            "            Value::NativeRecord(r) => r.get(" <> show f <> ").expect(\"Missing record field\").into_owned(),\n" <>
            "            Value::NativeElement(r, index) => r.field(*index, " <> show f <> ").expect(\"Missing record field\").into_owned(),\n" <>
            "            _ => panic!(\"Expected record with field " <> sf <> "\"),\n" <>
            "        }\n"
      in if not isReserved && Array.null matchingEntries then
           "    #[inline]\n    pub fn get_" <> sf <> "(&self) -> UnknownType { self.__purust_dyn_get_slow(" <> show f <> ") }\n"
         else if not isReserved && Array.length matchingEntries <= 8 then
           "    #[inline]\n    pub fn get_" <> sf <> "(&self) -> UnknownType {\n" <>
           "        match self {\n" <> matchArms <>
           "            _ => self.__purust_dyn_get_slow(" <> show f <> "),\n" <>
           "        }\n    }\n"
         else if Array.length matchingEntries > 0 && Array.length matchingEntries <= 8 then
           "    #[inline]\n    pub fn get_" <> sf <> "(&self) -> UnknownType {\n" <>
           "        match self {\n" <> matchArms <>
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
      ) allEntries <>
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
      ) allEntries <>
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
      ) allEntries <>
      "            Value::Record_a(r) => { let mut fields = RecordFields::with_capacity(r.fields.len()); for (key, value) in &r.fields { fields.insert(key.clone(), value.clone()); } Some(fields) },\n" <>
       "            Value::DynamicRecord(r) => Some((**r).clone()),\n" <>
       "            Value::NativeRecord(r) => Some(r.fields()),\n" <>
       "            Value::NativeElement(r, index) => r.record(*index).map(|record| record.fields()),\n" <>
      "            _ => None,\n        }\n    }\n" <>
      "    pub fn __purust_merge_into(&self, fields: &mut RecordFields) -> bool {\n" <>
      "        match self.resolve() {\n" <>
      Array.foldMap (\entry ->
        "            Value::" <> entry.structName <> "(r) => { r.__purust_merge_into(fields); true },\n"
      ) allEntries <>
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
          matchingEntries = Array.filter (\entry -> Array.elem f entry.fields) allEntries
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
            genericFieldArm f ("            Value::Record_a(r) => r.get_field(" <> show f <> ").unwrap(),\n") <>
            "            Value::DynamicRecord(r) => r.get(" <> show f <> ").expect(\"Missing record field\"),\n" <>
            "            Value::NativeRecord(r) => return r.get(" <> show f <> ").expect(\"Missing record field\"),\n" <>
            "            Value::NativeElement(r, index) => return r.field(*index, " <> show f <> ").expect(\"Missing record field\"),\n" <>
            "            _ => panic!(\"Expected record with field " <> sf <> "\"),\n" <>
            "        })\n"
      in if not isReserved && Array.null matchingEntries then
           "    #[inline]\n    pub fn __purust_borrow_" <> sf <> "(&self) -> std::borrow::Cow<'_, UnknownType> { self.__purust_dyn_borrow_slow(" <> show f <> ") }\n" <>
           "    #[cold] #[inline(never)]\n    pub fn __purust_borrow_" <> sf <> "_slow(&self) -> std::borrow::Cow<'_, UnknownType> { self.__purust_dyn_borrow_slow(" <> show f <> ") }\n"
         else if not isReserved && Array.length matchingEntries <= 8 then
           "    #[inline]\n    pub fn __purust_borrow_" <> sf <> "(&self) -> std::borrow::Cow<'_, UnknownType> {\n" <>
           "        match self {\n" <> fastArms <>
           "            _ => self.__purust_dyn_borrow_slow(" <> show f <> "),\n" <>
           "        }\n    }\n" <>
           "    #[cold] #[inline(never)]\n    pub fn __purust_borrow_" <> sf <> "_slow(&self) -> std::borrow::Cow<'_, UnknownType> { self.__purust_dyn_borrow_slow(" <> show f <> ") }\n"
         else if Array.length matchingEntries > 0 && Array.length matchingEntries <= 8 then
           "    #[inline]\n    pub fn __purust_borrow_" <> sf <> "(&self) -> std::borrow::Cow<'_, UnknownType> {\n" <>
           "        match self {\n" <> fastArms <>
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
          fieldInits = Array.foldMap (\f ->
            let rf = recordNames.field f
                rawGet = "resolved.__purust_get_field(" <> show f <> ")"
                rhs = case fieldKindOfStruct structName f of
                  Just FieldInt -> fieldKindStoreExpr FieldInt (rawGet <> ".map(|__v| __v.into_int()).unwrap_or_default()")
                  Just FieldNumber -> rawGet <> ".map(|__v| __v.into_number()).unwrap_or_default()"
                  Just FieldBoolean -> rawGet <> ".map(|__v| __v.into_bool()).unwrap_or_default()"
                  Just FieldChar -> rawGet <> ".map(|__v| __v.into_char()).unwrap_or_default()"
                  Just (FieldValueEnum _ _ enumId) -> rawGet <> ".and_then(|__v| __purust_unbox_value_enum(" <> show enumId <> ", &__v)).unwrap_or(0u8)"
                  Nothing -> rawGet
            in "            " <> rf <> ": " <> rhs <> ",\n"
          ) fs
      in "    #[cold]\n    #[inline(never)]\n    pub fn __purust_materialize_" <> structName <> "(self) -> Box<" <> structName <> "> {\n" <>
         "        let resolved = self.resolve();\n" <>
         "        if let Value::" <> structName <> "(r) = resolved { return Box::new((**r).clone()); }\n" <>
         "        Box::new(" <> structName <> " {\n" <> fieldInits <> "            ..Default::default()\n        })\n    }\n"
    ) matEntries

    setMethods = Array.foldMap (\f ->
      let sf = recordNames.method f
          field = recordNames.field f
          isReserved = not (Array.elem f genericFields)
          matchingEntries = Array.filter (\entry -> Array.elem f entry.fields) allEntries
          matchArms = Array.foldMap (\entry -> case fieldKindOfStruct entry.structName f of
            Just fk ->
              "            Value::" <> entry.structName <> "(r) => {\n" <>
              "                " <> coreSetCheck fk "val" field <> "\n" <>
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
            genericFieldArm f ("            Value::Record_a(r) => {\n" <>
            "                perceus_ptr::PerceusPtr::make_mut(r).set_field(" <> show f <> ", val);\n" <>
            "            },\n") <>
            "            Value::DynamicRecord(r) => { perceus_ptr::PerceusPtr::make_mut(r).insert(" <> show f <> ".to_owned(), val); },\n" <>
            "            Value::NativeRecord(_) | Value::NativeElement(_, _) => { *self = self.clone().__purust_set_field(" <> show f <> ", val); },\n" <>
            "            _ => panic!(\"Expected record with field " <> sf <> "\"),\n" <>
            "        }\n"
      in if not isReserved && Array.null matchingEntries then
           "    #[inline]\n    pub fn set_" <> sf <> "(&mut self, val: UnknownType) { self.__purust_dyn_set_slow(" <> show f <> ", val); }\n"
         else if not isReserved && Array.length matchingEntries <= 8 then
           "    #[inline]\n    pub fn set_" <> sf <> "(&mut self, val: UnknownType) {\n" <>
           "        match self {\n" <> matchArms <>
           "            _ => self.__purust_dyn_set_slow(" <> show f <> ", val),\n" <>
           "        }\n    }\n"
         else if Array.length matchingEntries > 0 && Array.length matchingEntries <= 8 then
           "    #[inline]\n    pub fn set_" <> sf <> "(&mut self, val: UnknownType) {\n" <>
           "        match self {\n" <> matchArms <>
           "            _ => self.set_" <> sf <> "_slow(val),\n" <>
           "        }\n    }\n" <>
           "    #[cold] #[inline(never)]\n    fn set_" <> sf <> "_slow(&mut self, val: UnknownType) {\n" <> slowBody <> "    }\n"
         else
           "    pub fn set_" <> sf <> "(&mut self, val: UnknownType) {\n" <> slowBody <> "    }\n"
    ) setFields

    recordPerceusRawArms = Array.foldMap (\entry ->
      "            Value::" <> entry.structName <> "(p) => Some(p.as_raw_u8()),\n"
    ) boxedEntries

    recordIdentityArms = Array.foldMap (\entry ->
      "            Value::" <> entry.structName <> "(p) => Some(p.as_identity_ptr()),\n"
    ) boxedEntries

    inlineEntryCount = Array.length inlineEntries

  in
    { recordStructs
    , inlineRecordVariants
    , inlineEntryCount
    , inlineCopyPat
    , boxedRecordVariants
    , recordCloneArms
    , recordPerceusRawArms
    , recordIdentityArms
    , getMethods
    , dynamicGetMethod
    , dynamicBorrowMethod
    , dynamicSetMethod
    , recordEntriesMethod
    , borrowMethods
    , materializeMethods
    , setMethods
    }
