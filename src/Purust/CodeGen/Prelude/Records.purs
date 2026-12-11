-- | Shape-specialized Rust record structs and dynamic get/borrow/set/materialize method emitters.
module Purust.CodeGen.Prelude.Records
  ( RecordNames
  , RecordSections
  , emitRecordSections
  ) where

import Prelude
import Data.Array as Array
import Data.Maybe (Maybe(..), isJust)
import Data.Set as Set
import Data.String as String
import Data.String.Pattern (Pattern(..))
import Purust.Analysis.RecordLayouts (RecordFieldKind(..), TypedRecordLayouts, fieldKindRustType, fieldKindValueVariant, lookupRecordFieldKind)

-- The caller resolves record labels once for the whole compilation. Keeping
-- those spellings explicit avoids coupling runtime emission to the AST printer.
type RecordNames =
  { struct :: Array String -> String
  , field :: String -> String
  , method :: String -> String
  }

type RecordSections =
  { recordStructs :: String
  , recordVariants :: String
  , recordCloneArms :: String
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
emitRecordSections recordNames typedLayouts shapes =
  let

    uniqueFields = Array.fromFoldable (Set.fromFoldable (Array.concatMap (\shape -> String.split (Pattern ",") shape) shapes))
    validUniqueFields = Array.filter (not <<< String.null) uniqueFields
    -- Legacy constructor metadata is not user record data. Reserved labels
    -- live in closed shapes or DynamicRecord when an open record is extended.
    genericFields = Array.filter (\f -> not (Array.elem f ["tag", "vals", "call"])) validUniqueFields
    genericFieldArm f body = if Array.elem f genericFields then body else ""

    validShapes = Array.filter (\shape -> not (String.null shape)) shapes

    shapeToStructName = recordNames.struct <<< String.split (Pattern ",")

    fieldKindOf shape f = lookupRecordFieldKind typedLayouts (shapeToStructName shape) f

    recordStructs = Array.foldMap (\shape ->
      let structName = shapeToStructName shape
          structFields = Array.filter (\f -> not (String.null f)) (String.split (Pattern ",") shape)
          allCopy = not (Array.null structFields) && Array.all (\f -> isJust (lookupRecordFieldKind typedLayouts structName f)) structFields
          deriveAttr = if allCopy then "#[derive(Clone, Copy, Default)]" else "#[derive(Clone, Default)]"
      in deriveAttr <> "\npub struct " <> structName <> " {\n" <>
         Array.foldMap (\f ->
           let rustTy = case lookupRecordFieldKind typedLayouts structName f of
                 Just fk -> fieldKindRustType fk
                 Nothing -> "Option<UnknownType>"
           in "    pub " <> recordNames.field f <> ": " <> rustTy <> ",\n"
         ) structFields <>
         "}\n\n"
    ) validShapes

    recordVariants = Array.foldMap (\shape ->
      let structName = shapeToStructName shape
      in "    " <> structName <> "(perceus_ptr::PerceusPtr<" <> structName <> ">),\n"
    ) validShapes

    recordCloneArms = Array.foldMap (\shape ->
      let structName = shapeToStructName shape
      in "            Value::" <> structName <> "(v) => Value::" <> structName <> "(v.clone()),\n"
    ) validShapes

    getMethods = Array.foldMap (\f ->
      let sf = recordNames.method f
          field = recordNames.field f
          matchingShapes = Array.filter (\shape -> Array.elem f (String.split (Pattern ",") shape)) validShapes
          matchArms = Array.foldMap (\shape ->
            let expr = case fieldKindOf shape f of
                  Just fk -> fieldKindValueVariant fk <> "(r." <> field <> ")"
                  Nothing -> "r." <> field <> ".clone().unwrap()"
            in "            Value::" <> shapeToStructName shape <> "(r) => " <> expr <> ",\n"
          ) matchingShapes
          slowBody =
            "        match self.resolve() {\n" <> matchArms <>
            genericFieldArm f ("            Value::Record_a(r) => r.get_field(" <> show f <> ").cloned().unwrap(),\n") <>
            "            Value::DynamicRecord(r) => r.get(" <> show f <> ").cloned().expect(\"Missing record field\"),\n" <>
            "            Value::NativeRecord(r) => r.get(" <> show f <> ").expect(\"Missing record field\").into_owned(),\n" <>
            "            Value::NativeElement(r, index) => r.field(*index, " <> show f <> ").expect(\"Missing record field\").into_owned(),\n" <>
            "            _ => panic!(\"Expected record with field " <> sf <> "\"),\n" <>
            "        }\n"
      in if Array.length matchingShapes > 0 && Array.length matchingShapes <= 8 then
           "    #[inline]\n    pub fn get_" <> sf <> "(&self) -> UnknownType {\n" <>
           "        match self {\n" <> matchArms <>
           "            _ => self.get_" <> sf <> "_slow(),\n" <>
           "        }\n    }\n" <>
           "    #[cold]\n    #[inline(never)]\n    fn get_" <> sf <> "_slow(&self) -> UnknownType {\n" <> slowBody <> "    }\n"
         else
           "    pub fn get_" <> sf <> "(&self) -> UnknownType {\n" <> slowBody <> "    }\n"
    ) validUniqueFields

    dynamicGetMethod =
      "    pub fn __purust_get_field(&self, name: &str) -> Option<Value> {\n" <>
      "        match self.resolve() {\n" <>
      Array.foldMap (\shape ->
        "            Value::" <> shapeToStructName shape <> "(r) => match name {\n" <>
        Array.foldMap (\f ->
          let rhs = case fieldKindOf shape f of
                Just fk -> "Some(" <> fieldKindValueVariant fk <> "(r." <> recordNames.field f <> "))"
                Nothing -> "r." <> recordNames.field f <> ".clone()"
          in "                " <> show f <> " => " <> rhs <> ",\n"
        ) (String.split (Pattern ",") shape) <>
        "                _ => None,\n            },\n") validShapes <>
      "            Value::Record_a(r) => r.get_field(name).cloned(),\n" <>
       "            Value::DynamicRecord(r) => r.get(name).cloned(),\n" <>
       "            Value::NativeRecord(r) => r.get(name).map(|value| value.into_owned()),\n" <>
       "            Value::NativeElement(r, index) => r.field(*index, name).map(|value| value.into_owned()),\n" <>
      "            _ => panic!(\"Expected record\"),\n" <>
      "        }\n    }\n"

    -- Foreign insertion can extend a closed shape or use a runtime-only key.
    -- Keep existing native shapes for replacements; only widen when necessary.
    -- All updates use COW and retain the other values without evaluating them.
    setKnownFields shape names = "match name {\n" <>
      Array.foldMap (\f -> case fieldKindOf shape f of
        Just fk ->
          "                " <> show f <> " => { if let " <> fieldKindValueVariant fk <> "(__sv) = value { perceus_ptr::PerceusPtr::make_mut(r)." <>
          recordNames.field f <> " = __sv; return self; } },\n"
        Nothing ->
          "                " <> show f <> " => { perceus_ptr::PerceusPtr::make_mut(r)." <>
          recordNames.field f <> " = Some(value); return self; },\n"
      ) names <>
      "                _ => {},\n            }"
    setSparseFields names = "match name {\n" <>
      Array.foldMap (\f -> "                " <> show f <> " => { perceus_ptr::PerceusPtr::make_mut(r).set_field(" <>
        show f <> ", value); return self; },\n") names <>
      "                _ => {},\n            }"
    dynamicBorrowMethod =
      "    #[inline]\n    pub fn __purust_borrow_field(&self, name: &str) -> Option<std::borrow::Cow<'_, Value>> {\n" <>
      "        match self.resolve() {\n" <>
      Array.foldMap (\shape ->
        "            Value::" <> shapeToStructName shape <> "(r) => match name {\n" <>
        Array.foldMap (\f ->
          let rhs = case fieldKindOf shape f of
                Just fk -> "Some(std::borrow::Cow::Owned(" <> fieldKindValueVariant fk <> "(r." <> recordNames.field f <> ")))"
                Nothing -> "r." <> recordNames.field f <> ".as_ref().map(std::borrow::Cow::Borrowed)"
          in "                " <> show f <> " => " <> rhs <> ",\n"
        ) (String.split (Pattern ",") shape) <>
        "                _ => None,\n            },\n") validShapes <>
      "            Value::Record_a(r) => r.get_field(name).map(std::borrow::Cow::Borrowed),\n" <>
      "            Value::DynamicRecord(r) => r.get(name).map(std::borrow::Cow::Borrowed),\n" <>
      "            Value::NativeRecord(r) => r.get(name),\n" <>
      "            Value::NativeElement(r, index) => r.field(*index, name),\n" <>
      "            _ => panic!(\"Expected record\"),\n" <>
      "        }\n    }\n"

    copyFields shape names = Array.foldMap (\f -> case fieldKindOf shape f of
      Just fk -> "                fields.push(" <> show f <> ", " <> fieldKindValueVariant fk <> "(r." <> recordNames.field f <> "));\n"
      Nothing -> "                if let Some(value) = &r." <> recordNames.field f <> " { fields.push(" <> show f <> ", value.clone()); }\n"
    ) names
    mergeFields shape names = Array.foldMap (\f -> case fieldKindOf shape f of
      Just fk -> "                fields.insert_static(" <> show f <> ", " <> fieldKindValueVariant fk <> "(r." <> recordNames.field f <> "));\n"
      Nothing -> "                if let Some(value) = &r." <> recordNames.field f <> " { fields.insert_static(" <> show f <> ", value.clone()); }\n"
    ) names
    dynamicSetMethod =
      "    pub fn __purust_set_field(mut self, name: &str, value: Value) -> Value {\n" <>
      "        if matches!(self, Value::Thunk(_)) { self = self.resolve().clone(); }\n" <>
      "        match &mut self {\n" <>
      Array.foldMap (\shape -> "            Value::" <> shapeToStructName shape <>
        "(r) => " <> setKnownFields shape (String.split (Pattern ",") shape) <> ",\n") validShapes <>
      "            Value::Record_a(r) => " <> setSparseFields genericFields <> ",\n" <>
       "            Value::DynamicRecord(r) => { perceus_ptr::PerceusPtr::make_mut(r).insert(name.to_owned(), value); return self; },\n" <>
       "            Value::NativeRecord(r) => { let mut fields = r.fields(); fields.insert(name.to_owned(), value); return Value::DynamicRecord(perceus_ptr::PerceusPtr::new(fields)); },\n" <>
       "            Value::NativeElement(r, index) => { let mut fields = r.record(*index).expect(\"Expected record\").fields(); fields.insert(name.to_owned(), value); return Value::DynamicRecord(perceus_ptr::PerceusPtr::new(fields)); },\n" <>
      "            _ => panic!(\"Expected record\"),\n        }\n" <>
      "        let mut fields = RecordFields::new();\n" <>
      "        match &self {\n" <>
      Array.foldMap (\shape -> "            Value::" <> shapeToStructName shape <>
        "(r) => {\n" <> copyFields shape (String.split (Pattern ",") shape) <> "            },\n") validShapes <>
      "            Value::Record_a(r) => { for (key, value) in &r.fields { fields.insert(key.clone(), value.clone()); } },\n" <>
      "            _ => unreachable!(),\n        }\n" <>
      "        fields.insert(name.to_owned(), value);\n" <>
      "        Value::DynamicRecord(perceus_ptr::PerceusPtr::new(fields))\n    }\n"

    recordEntriesMethod =
      "    pub fn __purust_record_fields(&self) -> Option<RecordFields> {\n" <>
      "        match self.resolve() {\n" <>
      Array.foldMap (\shape ->
        let fs = String.split (Pattern ",") shape
        in "            Value::" <> shapeToStructName shape <>
           "(r) => {\n                let mut fields = RecordFields::with_capacity(" <> show (Array.length fs) <> ");\n" <> copyFields shape fs <> "                Some(fields)\n            },\n") validShapes <>
      "            Value::Record_a(r) => { let mut fields = RecordFields::with_capacity(r.fields.len()); for (key, value) in &r.fields { fields.insert(key.clone(), value.clone()); } Some(fields) },\n" <>
       "            Value::DynamicRecord(r) => Some((**r).clone()),\n" <>
       "            Value::NativeRecord(r) => Some(r.fields()),\n" <>
       "            Value::NativeElement(r, index) => r.record(*index).map(|record| record.fields()),\n" <>
      "            _ => None,\n        }\n    }\n" <>
      "    pub fn __purust_merge_into(&self, fields: &mut RecordFields) -> bool {\n" <>
      "        match self.resolve() {\n" <>
      Array.foldMap (\shape ->
        "            Value::" <> shapeToStructName shape <>
        "(r) => {\n" <> mergeFields shape (String.split (Pattern ",") shape) <> "                true\n            },\n") validShapes <>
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
          matchingShapes = Array.filter (\shape -> Array.elem f (String.split (Pattern ",") shape)) validShapes
          matchArms = Array.foldMap (\shape -> case fieldKindOf shape f of
            Just fk -> "            Value::" <> shapeToStructName shape <> "(r) => return std::borrow::Cow::Owned(" <> fieldKindValueVariant fk <> "(r." <> field <> ")),\n"
            Nothing -> "            Value::" <> shapeToStructName shape <> "(r) => r." <> field <> ".as_ref().unwrap(),\n"
          ) matchingShapes
          fastArms = Array.foldMap (\shape -> case fieldKindOf shape f of
            Just fk -> "            Value::" <> shapeToStructName shape <> "(r) => std::borrow::Cow::Owned(" <> fieldKindValueVariant fk <> "(r." <> field <> ")),\n"
            Nothing -> "            Value::" <> shapeToStructName shape <> "(r) => std::borrow::Cow::Borrowed(r." <> field <> ".as_ref().unwrap()),\n"
          ) matchingShapes
          slowBody =
            "        std::borrow::Cow::Borrowed(match self.resolve() {\n" <> matchArms <>
            genericFieldArm f ("            Value::Record_a(r) => r.get_field(" <> show f <> ").unwrap(),\n") <>
            "            Value::DynamicRecord(r) => r.get(" <> show f <> ").expect(\"Missing record field\"),\n" <>
            "            Value::NativeRecord(r) => return r.get(" <> show f <> ").expect(\"Missing record field\"),\n" <>
            "            Value::NativeElement(r, index) => return r.field(*index, " <> show f <> ").expect(\"Missing record field\"),\n" <>
            "            _ => panic!(\"Expected record with field " <> sf <> "\"),\n" <>
            "        })\n"
      in if Array.length matchingShapes > 0 && Array.length matchingShapes <= 8 then
           "    #[inline]\n    pub fn __purust_borrow_" <> sf <> "(&self) -> std::borrow::Cow<'_, UnknownType> {\n" <>
           "        match self {\n" <> fastArms <>
           "            _ => self.__purust_borrow_" <> sf <> "_slow(),\n" <>
           "        }\n    }\n" <>
           "    #[cold]\n    #[inline(never)]\n    pub fn __purust_borrow_" <> sf <> "_slow(&self) -> std::borrow::Cow<'_, UnknownType> {\n" <> slowBody <> "    }\n"
         else
           "    pub fn __purust_borrow_" <> sf <> "(&self) -> std::borrow::Cow<'_, UnknownType> {\n" <> slowBody <> "    }\n" <>
           "    #[cold]\n    #[inline(never)]\n    pub fn __purust_borrow_" <> sf <> "_slow(&self) -> std::borrow::Cow<'_, UnknownType> {\n        self.__purust_borrow_" <> sf <> "()\n    }\n"
    ) validUniqueFields

    materializeMethods = Array.foldMap (\shape ->
      let structName = shapeToStructName shape
          fs = String.split (Pattern ",") shape
          intoMethod FieldInt = "into_int"
          intoMethod FieldNumber = "into_number"
          intoMethod FieldBoolean = "into_bool"
          intoMethod FieldChar = "into_char"
          fieldInits = Array.foldMap (\f ->
            let rf = recordNames.field f
                rawGet = "resolved.__purust_get_field(" <> show f <> ")"
                rhs = case fieldKindOf shape f of
                  Just fk -> rawGet <> ".map(|__v| __v." <> intoMethod fk <> "()).unwrap_or_default()"
                  Nothing -> rawGet
            in "            " <> rf <> ": " <> rhs <> ",\n"
          ) fs
      in "    #[cold]\n    #[inline(never)]\n    pub fn __purust_materialize_" <> structName <> "(self) -> Box<" <> structName <> "> {\n" <>
         "        let resolved = self.resolve();\n" <>
         "        if let Value::" <> structName <> "(r) = resolved { return Box::new((**r).clone()); }\n" <>
         "        Box::new(" <> structName <> " {\n" <> fieldInits <> "            ..Default::default()\n        })\n    }\n"
    ) validShapes

    setMethods = Array.foldMap (\f ->
      let sf = recordNames.method f
          field = recordNames.field f
          matchingShapes = Array.filter (\shape -> Array.elem f (String.split (Pattern ",") shape)) validShapes
          matchArms = Array.foldMap (\shape -> case fieldKindOf shape f of
            Just fk ->
              "            Value::" <> shapeToStructName shape <> "(r) => {\n" <>
              "                if let " <> fieldKindValueVariant fk <> "(__sv) = val {\n" <>
              "                    perceus_ptr::PerceusPtr::make_mut(r)." <> field <> " = __sv;\n" <>
              "                } else {\n" <>
              "                    *self = self.clone().__purust_set_field(" <> show f <> ", val);\n" <>
              "                }\n" <>
              "            },\n"
            Nothing ->
              "            Value::" <> shapeToStructName shape <> "(r) => {\n" <>
              "                let mut mut_r = perceus_ptr::PerceusPtr::make_mut(r);\n" <>
              "                mut_r." <> field <> " = Some(val);\n" <>
              "            },\n"
          ) matchingShapes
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
      in if Array.length matchingShapes > 0 && Array.length matchingShapes <= 8 then
           "    #[inline]\n    pub fn set_" <> sf <> "(&mut self, val: UnknownType) {\n" <>
           "        match self {\n" <> matchArms <>
           "            _ => self.set_" <> sf <> "_slow(val),\n" <>
           "        }\n    }\n" <>
           "    #[cold]\n    #[inline(never)]\n    fn set_" <> sf <> "_slow(&mut self, val: UnknownType) {\n" <> slowBody <> "    }\n"
         else
           "    pub fn set_" <> sf <> "(&mut self, val: UnknownType) {\n" <> slowBody <> "    }\n"
    ) validUniqueFields

  in
    { recordStructs
    , recordVariants
    , recordCloneArms
    , getMethods
    , dynamicGetMethod
    , dynamicBorrowMethod
    , dynamicSetMethod
    , recordEntriesMethod
    , borrowMethods
    , materializeMethods
    , setMethods
    }
