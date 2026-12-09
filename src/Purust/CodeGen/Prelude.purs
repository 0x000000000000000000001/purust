module Purust.CodeGen.Prelude (RecordNames, codegenPrelude, codegenPreludeWithLayouts, maxNativeFunctionArity) where

import Prelude

import Data.Array as Array
import Data.Map as Map
import Data.Maybe (Maybe(..), isJust)
import Data.Set as Set
import Data.String as String
import Data.String.Pattern (Pattern(..))
import Purust.CodeGen.FfiRuntime (ffiRuntimeSource)
import Purust.CodeGen.Traversals (reprItemsSource, typedTraversalsSource)
import Purust.ModuleValues as ModuleValues
import Purust.NativeArrays as NativeArrays
import Purust.RecordFields as RecordFields
import Purust.RecordLayouts (TypedRecordLayouts, fieldKindRustType, fieldKindValueVariant, lookupRecordFieldKind)
import Purust.Utf16 (runtimeHelpers)
import Purust.CodeGen.Prelude.Primitives (primitivesRuntimeSource)

-- Keep the Value variants and generated function signatures in agreement.
-- Includes the twelve arguments in the observed VariantF traversal path.
maxNativeFunctionArity :: Int
maxNativeFunctionArity = 12

-- The caller resolves record labels once for the whole compilation. Keeping
-- those spellings explicit avoids coupling runtime emission to the AST printer.
type RecordNames =
  { struct :: Array String -> String
  , field :: String -> String
  , method :: String -> String
  }

codegenPrelude :: RecordNames -> Array String -> String
codegenPrelude recordNames shapes = codegenPreludeWithLayouts recordNames Map.empty shapes

codegenPreludeWithLayouts :: RecordNames -> TypedRecordLayouts -> Array String -> String
codegenPreludeWithLayouts recordNames typedLayouts shapes =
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
           "    #[cold]\n    #[inline(never)]\n    fn __purust_borrow_" <> sf <> "_slow(&self) -> std::borrow::Cow<'_, UnknownType> {\n" <> slowBody <> "    }\n"
         else
           "    pub fn __purust_borrow_" <> sf <> "(&self) -> std::borrow::Cow<'_, UnknownType> {\n" <> slowBody <> "    }\n"
    ) validUniqueFields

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

    funcWrappers = Array.foldMap (\arity ->
      let
        typeParamsList = map (\i -> "T" <> show i) (Array.range 1 arity)
        typeParams = String.joinWith ", " typeParamsList
        typeParamsWithRet = typeParams <> ", R"
        typeParamsWithBounds = String.joinWith ", " (map (\p -> p <> ": 'static") (typeParamsList <> ["R"]))
        args = String.joinWith ", " typeParamsList
        callParams = String.joinWith ", " (map (\i -> "a" <> show i <> ": T" <> show i) (Array.range 1 arity))
        callArgNames = String.joinWith ", " (map (\i -> "a" <> show i) (Array.range 1 arity))
      in
        "#[derive(Clone)]\npub enum Func" <> show arity <> "<" <> typeParamsWithRet <> "> {\n" <>
        "    Static(fn(" <> args <> ") -> R),\n" <>
        "    Shared(std::rc::Rc<dyn Fn(" <> args <> ") -> R>),\n" <>
        "}\n\n" <>
        "impl<" <> typeParamsWithRet <> "> Func" <> show arity <> "<" <> typeParamsWithRet <> "> {\n" <>
        "    #[inline(always)]\n" <>
        "    pub fn invoke(&self, " <> callParams <> ") -> R {\n" <>
        "        match self {\n" <>
        "            Func" <> show arity <> "::Static(f) => f(" <> callArgNames <> "),\n" <>
        "            Func" <> show arity <> "::Shared(rc) => rc(" <> callArgNames <> "),\n" <>
        "        }\n" <>
        "    }\n" <>
        "}\n\n" <>
        "impl<" <> typeParamsWithBounds <> "> std::ops::Deref for Func" <> show arity <> "<" <> typeParamsWithRet <> "> {\n" <>
        "    type Target = dyn Fn(" <> args <> ") -> R;\n" <>
        "    #[inline(always)]\n" <>
        "    fn deref(&self) -> &Self::Target {\n" <>
        "        match self {\n" <>
        "            Func" <> show arity <> "::Static(f) => f,\n" <>
        "            Func" <> show arity <> "::Shared(rc) => rc.as_ref(),\n" <>
        "        }\n" <>
        "    }\n" <>
        "}\n\n"
    ) (Array.range 1 maxNativeFunctionArity)
    funcVariants = Array.foldMap (\arity ->
      let typeParams = String.joinWith ", " (Array.replicate (arity + 1) "UnknownType")
      in "    Func" <> show arity <> "(Func" <> show arity <> "<" <> typeParams <> ">),\n"
    ) (Array.range 1 maxNativeFunctionArity)

    funcCloneArms = Array.foldMap (\arity ->
      "            Value::Func" <> show arity <> "(v) => Value::Func" <> show arity <> "(v.clone()),\n"
    ) (Array.range 1 maxNativeFunctionArity)

    funcUnwraps = Array.foldMap (\arity ->
      let typeParams = String.joinWith ", " (Array.replicate (arity + 1) "UnknownType")
          callParams = String.joinWith ", " (map (\i -> "a" <> show i <> ": UnknownType") (Array.range 1 arity))
          callArgNames = String.joinWith ", " (map (\i -> "a" <> show i) (Array.range 1 arity))
      in "    #[inline(always)]\n" <>
         "    pub fn call_func" <> show arity <> "(&self, " <> callParams <> ") -> UnknownType {\n" <>
         "        match self {\n" <>
         "            Value::Func" <> show arity <> "(Func" <> show arity <> "::Static(f)) => f(" <> callArgNames <> "),\n" <>
         "            Value::Func" <> show arity <> "(Func" <> show arity <> "::Shared(rc)) => rc(" <> callArgNames <> "),\n" <>
         "            _ => self.unwrap_func" <> show arity <> "_slow().invoke(" <> callArgNames <> "),\n" <>
         "        }\n" <>
         "    }\n" <>
         "    #[inline(always)]\n" <>
         "    pub fn unwrap_func" <> show arity <> "(&self) -> Func" <> show arity <> "<" <> typeParams <> "> {\n" <>
         "        if let Value::Func" <> show arity <> "(v) = self { v.clone() } else { self.unwrap_func" <> show arity <> "_slow() }\n" <>
         "    }\n" <>
         "    #[cold]\n" <>
         "    #[inline(never)]\n" <>
         "    pub fn unwrap_func" <> show arity <> "_slow(&self) -> Func" <> show arity <> "<" <> typeParams <> "> {\n" <>
         "        let value = match self.resolve() { Value::TypedFunc(b) => b.dynamic.resolve(), other => other };\n" <>
         (if arity == 1 then
           "        if let Value::Func1(v) = value { v.clone() } else if let Value::Record_a(v) = value { v.call.clone().unwrap() } " <>
           String.joinWith " " (map (\a -> "else if let Value::Func" <> show a <> "(v) = value { let f = v.clone(); Func1::Shared(std::rc::Rc::new(move |a0: UnknownType| -> UnknownType { crate::Value::Func" <> show (a - 1) <> "(Func" <> show (a - 1) <> "::Shared(std::rc::Rc::new({ let f2 = f.clone(); move |" <> String.joinWith ", " (map (\i -> "mut a" <> show i <> ": UnknownType") (Array.range 1 (a - 1))) <> "| -> UnknownType { f2.invoke(a0.clone(), " <> String.joinWith ", " (map (\i -> "a" <> show i) (Array.range 1 (a - 1))) <> ") } }))) })) }") (Array.range 2 maxNativeFunctionArity)) <>
           " else { panic!(\"Expected Func1\"); }\n"
          else
           let argsDecl = String.joinWith ", " (Array.mapWithIndex (\i _ -> "mut a" <> show i <> ": UnknownType") (Array.replicate arity unit))
               bodyInner = Array.foldl (\acc i -> acc <> ".call_func1(a" <> show i <> ")") "f.invoke(a0)" (Array.range 1 (arity - 1))
           in "        if let Value::Func" <> show arity <> "(v) = value { v.clone() } else if let Value::Func1(v) = value { let f = v.clone(); Func" <> show arity <> "::Shared(std::rc::Rc::new(move |" <> argsDecl <> "| -> UnknownType { " <> bodyInner <> " })) } else { panic!(\"Expected Func" <> show arity <> " or Func1 (curried) - got something else\"); }\n"
         ) <>
         "    }\n"
    ) (Array.range 1 maxNativeFunctionArity)

  in
  "#![allow(warnings)]\n\n" <>
  "use perceus_ptr::PerceusPtr;\n" <>
  "pub use perceus_ptr::LazyCell;\n\n" <>
  "#[derive(Clone)]\npub enum Void {}\n\n" <>
  "pub struct PurustStr {\n" <>
  "    pub text: String,\n" <>
  "    cu_len: std::sync::atomic::AtomicU32,\n" <>
  "}\n" <>
  "impl PurustStr {\n" <>
  "    #[inline(always)]\n" <>
  "    pub fn from_string(s: String) -> Self {\n" <>
  "        Self { text: s, cu_len: std::sync::atomic::AtomicU32::new(u32::MAX) }\n" <>
  "    }\n" <>
  "    #[inline(always)]\n" <>
  "    pub fn from_str_slice(s: &str) -> Self {\n" <>
  "        Self { text: s.to_owned(), cu_len: std::sync::atomic::AtomicU32::new(u32::MAX) }\n" <>
  "    }\n" <>
  "    #[inline(always)]\n" <>
  "    pub fn as_str(&self) -> &str { self.text.as_str() }\n" <>
  "    #[inline(always)]\n" <>
  "    pub fn cu_len(&self) -> i64 {\n" <>
  "        let cached = self.cu_len.load(std::sync::atomic::Ordering::Relaxed);\n" <>
  "        if cached != u32::MAX { return cached as i64; }\n" <>
  "        self.cu_len_slow()\n" <>
  "    }\n" <>
  "    #[cold]\n" <>
  "    #[inline(never)]\n" <>
  "    fn cu_len_slow(&self) -> i64 {\n" <>
  "        let len = str_cu_length(&self.text);\n" <>
  "        if len >= 0 && (len as u64) < (u32::MAX as u64) {\n" <>
  "            self.cu_len.store(len as u32, std::sync::atomic::Ordering::Relaxed);\n" <>
  "        }\n" <>
  "        len\n" <>
  "    }\n" <>
  "}\n\n" <>
  "pub struct TypedFuncBox {\n" <>
  "    pub dynamic: Value,\n" <>
  "    pub typed: Box<dyn std::any::Any>,\n" <>
  "}\n\n" <>
  "pub enum Value {\n" <>
  "    Unit,\n" <>
  "    Null,\n" <>
  "    Int(i64),\n" <>
  "    Number(f64),\n" <>
  "    Bool(bool),\n" <>
  "    Char(char),\n" <>
  -- An Arc/Rc-owned payload (a native ADT or class dictionary) is erased
  -- unsized. Boxing keeps the existing allocation instead of nesting a second
  -- Rc around the owner; unwrapping hands the owner back with one refcount.
  "    ClassShared(std::rc::Rc<dyn std::any::Any>),\n" <>
  "    Class(std::rc::Rc<dyn std::any::Any>),\n" <>
  "    Array(std::rc::Rc<Vec<UnknownType>>),\n" <>
  "    Int32Array(std::rc::Rc<Vec<i32>>),\n" <>
  "    IntArray(std::rc::Rc<Vec<i64>>),\n" <>
  "    NumberArray(std::rc::Rc<Vec<f64>>),\n" <>
  "    SharedString(std::rc::Rc<PurustStr>),\n" <>
  "    String(String),\n" <>
  funcVariants <>
  "    TypedFunc(std::rc::Rc<TypedFuncBox>),\n" <>
  "    Thunk(perceus_ptr::PerceusPtr<Thunk>),\n" <>
  "    Record_a(perceus_ptr::PerceusPtr<Record_a>),\n" <>
  "    DynamicRecord(perceus_ptr::PerceusPtr<RecordFields>),\n" <>
  "    NativeRecord(std::rc::Rc<dyn NativeRecord>),\n" <>
  "    NativeArray(std::rc::Rc<NativeArrayOwner>),\n" <>
  "    NativeElement(std::rc::Rc<NativeArrayOwner>, usize),\n" <>
  recordVariants <>
  "}\n\n" <>
  "impl Clone for Value {\n" <>
  "    #[inline(always)]\n" <>
  "    fn clone(&self) -> Self {\n" <>
  "        match self {\n" <>
  "            Value::Unit => Value::Unit,\n" <>
  "            Value::Null => Value::Null,\n" <>
  "            Value::Int(v) => Value::Int(*v),\n" <>
  "            Value::Number(v) => Value::Number(*v),\n" <>
  "            Value::Bool(v) => Value::Bool(*v),\n" <>
  "            Value::Char(v) => Value::Char(*v),\n" <>
  "            Value::ClassShared(v) => Value::ClassShared(std::rc::Rc::clone(v)),\n" <>
  "            Value::Class(v) => Value::Class(std::rc::Rc::clone(v)),\n" <>
  "            Value::Array(v) => Value::Array(std::rc::Rc::clone(v)),\n" <>
  "            Value::Int32Array(v) => Value::Int32Array(std::rc::Rc::clone(v)),\n" <>
  "            Value::IntArray(v) => Value::IntArray(std::rc::Rc::clone(v)),\n" <>
  "            Value::NumberArray(v) => Value::NumberArray(std::rc::Rc::clone(v)),\n" <>
  "            Value::SharedString(v) => Value::SharedString(std::rc::Rc::clone(v)),\n" <>
  "            _ => self.clone_slow(),\n" <>
  "        }\n" <>
  "    }\n" <>
  "}\n\n" <>
  "impl Value {\n" <>
  "    #[inline(never)]\n" <>
  "    fn clone_slow(&self) -> Self {\n" <>
  "        match self {\n" <>
  "            Value::String(v) => Value::String(v.clone()),\n" <>
  funcCloneArms <>
  "            Value::TypedFunc(v) => Value::TypedFunc(std::rc::Rc::clone(v)),\n" <>
  "            Value::Thunk(v) => Value::Thunk(v.clone()),\n" <>
  "            Value::Record_a(v) => Value::Record_a(v.clone()),\n" <>
  "            Value::DynamicRecord(v) => Value::DynamicRecord(v.clone()),\n" <>
  "            Value::NativeRecord(v) => Value::NativeRecord(std::rc::Rc::clone(v)),\n" <>
  "            Value::NativeArray(v) => Value::NativeArray(std::rc::Rc::clone(v)),\n" <>
  "            Value::NativeElement(v, idx) => Value::NativeElement(std::rc::Rc::clone(v), *idx),\n" <>
  recordCloneArms <>
  "            _ => unreachable!(),\n" <>
  "        }\n" <>
  "    }\n" <>
  "    #[inline(always)]\n" <>
  "    pub fn mk_typed_func<F: Clone + 'static>(dynamic: Value, typed: F) -> Value {\n" <>
  "        Value::TypedFunc(std::rc::Rc::new(TypedFuncBox { dynamic, typed: Box::new(typed) }))\n" <>
  "    }\n" <>
  "    #[inline(always)]\n" <>
  "    pub fn try_unwrap_typed_func<F: Clone + 'static>(&self) -> Option<F> {\n" <>
  "        if let Value::TypedFunc(b) = self {\n" <>
  "            if let Some(f) = b.typed.downcast_ref::<F>() {\n" <>
  "                return Some(f.clone());\n" <>
  "            }\n" <>
  "        }\n" <>
  "        self.try_unwrap_typed_func_slow::<F>()\n" <>
  "    }\n" <>
  "    #[cold]\n" <>
  "    #[inline(never)]\n" <>
  "    fn try_unwrap_typed_func_slow<F: Clone + 'static>(&self) -> Option<F> {\n" <>
  "        if let Value::TypedFunc(b) = self.resolve() {\n" <>
  "            b.typed.downcast_ref::<F>().cloned()\n" <>
  "        } else {\n" <>
  "            None\n" <>
  "        }\n" <>
  "    }\n" <>
  "    #[inline(always)]\n" <>
  "    pub fn resolve(&self) -> &Self {\n" <>
  "        let mut value = self;\n" <>
  "        while let Value::Thunk(thunk) = value {\n" <>
  "            value = thunk.value.get().expect(\"recursive value used before initialization\");\n" <>
  "        }\n" <>
  "        value\n" <>
  "    }\n" <>
  "    pub fn unwrap_unit(&self) {\n" <>
  "        if !matches!(self.resolve(), Value::Unit) { panic!(\"Expected Unit\"); }\n" <>
  "    }\n" <>
  "    #[inline(always)]\n" <>
  "    pub fn unwrap_int(&self) -> i64 {\n" <>
  "        if let Value::Int(v) = self { *v } else { self.unwrap_int_slow() }\n" <>
  "    }\n" <>
  "    #[cold]\n" <>
  "    #[inline(never)]\n" <>
  "    pub fn unwrap_int_slow(&self) -> i64 {\n" <>
  "        if let Value::Int(v) = self.resolve() { *v } else { panic!(\"Expected Int\"); }\n" <>
  "    }\n" <>
  "    #[inline(always)]\n" <>
  "    pub fn unwrap_number(&self) -> f64 {\n" <>
  "        if let Value::Number(v) = self { *v } else { self.unwrap_number_slow() }\n" <>
  "    }\n" <>
  "    #[cold]\n" <>
  "    #[inline(never)]\n" <>
  "    fn unwrap_number_slow(&self) -> f64 {\n" <>
  "        // Foreign numbers can originate from a native PureScript Int.\n" <>
  "        match self.resolve() { Value::Number(v) => *v, Value::Int(v) => *v as f64, _ => panic!(\"Expected Number\") }\n" <>
  "    }\n" <>
  "    #[inline(always)]\n" <>
  "    pub fn unwrap_bool(&self) -> bool {\n" <>
  "        if let Value::Bool(v) = self { *v } else { self.unwrap_bool_slow() }\n" <>
  "    }\n" <>
  "    #[cold]\n" <>
  "    #[inline(never)]\n" <>
  "    fn unwrap_bool_slow(&self) -> bool {\n" <>
  "        if let Value::Bool(v) = self.resolve() { *v } else { panic!(\"Expected Bool\"); }\n" <>
  "    }\n" <>
  "    #[inline(always)]\n" <>
  "    pub fn as_str(&self) -> Option<&str> {\n" <>
  "        match self {\n" <>
  "            Value::SharedString(v) => Some(v.as_str()),\n" <>
  "            Value::String(v) => Some(v.as_str()),\n" <>
  "            Value::Thunk(_) => match self.resolve() {\n" <>
  "                Value::SharedString(v) => Some(v.as_str()),\n" <>
  "                Value::String(v) => Some(v.as_str()),\n" <>
  "                _ => None,\n" <>
  "            },\n" <>
  "            _ => None,\n" <>
  "        }\n" <>
  "    }\n" <>
  "    #[inline(always)]\n" <>
  "    pub fn str_cu_length(&self) -> i64 {\n" <>
  "        match self {\n" <>
  "            Value::SharedString(v) => v.cu_len(),\n" <>
  "            Value::String(v) => str_cu_length(v.as_str()),\n" <>
  "            _ => self.str_cu_length_slow(),\n" <>
  "        }\n" <>
  "    }\n" <>
  "    #[cold]\n" <>
  "    #[inline(never)]\n" <>
  "    fn str_cu_length_slow(&self) -> i64 {\n" <>
  "        match self.resolve() {\n" <>
  "            Value::SharedString(v) => v.cu_len(),\n" <>
  "            Value::String(v) => str_cu_length(v.as_str()),\n" <>
  "            _ => panic!(\"Expected String\"),\n" <>
  "        }\n" <>
  "    }\n" <>
  "    #[inline(always)]\n" <>
  "    pub fn unwrap_string(&self) -> String {\n" <>
  "        match self {\n" <>
  "            Value::SharedString(v) => v.as_str().to_owned(),\n" <>
  "            Value::String(v) => v.clone(),\n" <>
  "            _ => self.unwrap_string_slow(),\n" <>
  "        }\n" <>
  "    }\n" <>
  "    #[cold]\n" <>
  "    #[inline(never)]\n" <>
  "    fn unwrap_string_slow(&self) -> String {\n" <>
  "        match self.resolve() {\n" <>
  "            Value::SharedString(v) => v.as_str().to_owned(),\n" <>
  "            Value::String(v) => v.clone(),\n" <>
  "            _ => panic!(\"Expected String\"),\n" <>
  "        }\n" <>
  "    }\n" <>
  "    #[inline(always)]\n" <>
  "    pub fn unwrap_string_ref(&self) -> &str {\n" <>
  "        match self {\n" <>
  "            Value::SharedString(v) => v.as_str(),\n" <>
  "            Value::String(v) => v.as_str(),\n" <>
  "            _ => self.unwrap_string_ref_slow(),\n" <>
  "        }\n" <>
  "    }\n" <>
  "    #[cold]\n" <>
  "    #[inline(never)]\n" <>
  "    fn unwrap_string_ref_slow(&self) -> &str {\n" <>
  "        match self.resolve() {\n" <>
  "            Value::SharedString(v) => v.as_str(),\n" <>
  "            Value::String(v) => v.as_str(),\n" <>
  "            _ => panic!(\"Expected String\"),\n" <>
  "        }\n" <>
  "    }\n" <>
  "    #[inline(always)]\n" <>
  "    pub fn into_string(self) -> String {\n" <>
  "        match self {\n" <>
  "            Value::String(v) => v,\n" <>
  "            Value::SharedString(v) => match std::rc::Rc::try_unwrap(v) {\n" <>
  "                Ok(p) => p.text,\n" <>
  "                Err(rc) => rc.as_str().to_owned(),\n" <>
  "            },\n" <>
  "            other => other.unwrap_string(),\n" <>
  "        }\n" <>
  "    }\n" <>
  "    #[inline(always)]\n" <>
  "    pub fn unwrap_char(&self) -> char {\n" <>
  "        if let Value::Char(v) = self { *v } else { self.unwrap_char_slow() }\n" <>
  "    }\n" <>
  "    #[cold]\n" <>
  "    #[inline(never)]\n" <>
  "    fn unwrap_char_slow(&self) -> char {\n" <>
  "        if let Value::Char(v) = self.resolve() { *v } else { panic!(\"Expected Char\"); }\n" <>
  "    }\n" <>
  -- An `Array Int` may keep its elements unboxed. Consumers that accept both
  -- representations go through the accessors and iterators below; the rest
  -- keep working through the boxed conversion in `unwrap_array`.
  "    pub fn unwrap_array(&self) -> std::rc::Rc<Vec<UnknownType>> {\n" <>
  "        match self.resolve() {\n" <>
  "            Value::Array(v) => v.clone(),\n" <>
  "            Value::Int32Array(v) => std::rc::Rc::new(v.iter().map(|&x| Value::Int(x as i64)).collect()),\n" <>
  "            Value::IntArray(v) => std::rc::Rc::new(v.iter().map(|x| Value::Int(*x)).collect()),\n" <>
  "            Value::NumberArray(v) => std::rc::Rc::new(v.iter().map(|x| Value::Number(*x)).collect()),\n" <>
  "            Value::NativeArray(v) => std::rc::Rc::new((0..v.len()).map(|index| native_array_item(v, index)).collect()),\n" <>
  "            _ => panic!(\"Expected Array\"),\n" <>
  "        }\n" <>
  "    }\n" <>
  "    #[inline(always)]\n" <>
  "    pub fn is_array(&self) -> bool {\n" <>
  "        matches!(self.resolve(), Value::Array(_) | Value::Int32Array(_) | Value::IntArray(_) | Value::NumberArray(_) | Value::NativeArray(_))\n" <>
  "    }\n" <>
  "    #[inline(always)]\n" <>
  "    pub fn int32_array(&self) -> Option<std::rc::Rc<Vec<i32>>> {\n" <>
  "        match self.resolve() { Value::Int32Array(v) => Some(v.clone()), _ => None }\n" <>
  "    }\n" <>
  "    #[inline(always)]\n" <>
  "    pub fn int32_array_now(&self) -> Option<std::rc::Rc<Vec<i32>>> {\n" <>
  "        match self { Value::Int32Array(v) => Some(v.clone()), _ => None }\n" <>
  "    }\n" <>
  "    #[inline(always)]\n" <>
  "    pub fn int32_array_slice_now(&self) -> Option<&[i32]> {\n" <>
  "        match self { Value::Int32Array(v) => Some(v.as_slice()), _ => None }\n" <>
  "    }\n" <>
  "    #[inline(always)]\n" <>
  "    pub fn int_array(&self) -> Option<std::rc::Rc<Vec<i64>>> {\n" <>
  "        match self.resolve() { Value::IntArray(v) => Some(v.clone()), _ => None }\n" <>
  "    }\n" <>
  -- The same view without walking thunks: a dispatch must not force a value
  -- the program would not otherwise have forced.
  "    #[inline(always)]\n" <>
  "    pub fn int_array_now(&self) -> Option<std::rc::Rc<Vec<i64>>> {\n" <>
  "        match self { Value::IntArray(v) => Some(v.clone()), _ => None }\n" <>
  "    }\n" <>
  "    #[inline(always)]\n" <>
  "    pub fn int_array_slice_now(&self) -> Option<&[i64]> {\n" <>
  "        match self { Value::IntArray(v) => Some(v.as_slice()), _ => None }\n" <>
  "    }\n" <>
  "    #[inline(always)]\n" <>
  "    pub fn number_array(&self) -> Option<std::rc::Rc<Vec<f64>>> {\n" <>
  "        match self.resolve() { Value::NumberArray(v) => Some(v.clone()), _ => None }\n" <>
  "    }\n" <>
  "    #[inline(always)]\n" <>
  "    pub fn number_array_now(&self) -> Option<std::rc::Rc<Vec<f64>>> {\n" <>
  "        match self { Value::NumberArray(v) => Some(v.clone()), _ => None }\n" <>
  "    }\n" <>
  "    #[inline(always)]\n" <>
  "    pub fn number_array_slice_now(&self) -> Option<&[f64]> {\n" <>
  "        match self { Value::NumberArray(v) => Some(v.as_slice()), _ => None }\n" <>
  "    }\n" <>
  "    #[inline(always)]\n" <>
  "    pub fn boxed_array_now(&self) -> Option<std::rc::Rc<Vec<UnknownType>>> {\n" <>
  "        match self { Value::Array(v) => Some(v.clone()), _ => None }\n" <>
  "    }\n" <>
  "    #[inline(always)]\n" <>
  "    pub fn boxed_array_slice_now(&self) -> Option<&[UnknownType]> {\n" <>
  "        match self { Value::Array(v) => Some(v.as_slice()), _ => None }\n" <>
  "    }\n" <>
  -- Libraries that inspect the raw element vector convert an IntArray on
  -- demand; the boxed buffer is a fresh copy because those callers index or
  -- mutate it directly.
  "    pub fn boxed_array_view(&self) -> Option<std::rc::Rc<Vec<UnknownType>>> {\n" <>
  "        match self.resolve() {\n" <>
  "            Value::Array(v) => Some(v.clone()),\n" <>
  "            Value::Int32Array(v) => Some(std::rc::Rc::new(v.iter().map(|&x| Value::Int(x as i64)).collect())),\n" <>
  "            Value::IntArray(v) => Some(std::rc::Rc::new(v.iter().map(|x| Value::Int(*x)).collect())),\n" <>
  "            Value::NumberArray(v) => Some(std::rc::Rc::new(v.iter().map(|x| Value::Number(*x)).collect())),\n" <>
  "            Value::NativeArray(_) => Some(self.unwrap_array()),\n" <>
  "            _ => None,\n" <>
  "        }\n" <>
  "    }\n" <>
  -- Borrowing accessors: a length or element read must not clone the backing
  -- buffer reference, which would touch the refcount on every access.
  "    #[inline(always)]\n" <>
  "    pub fn array_len(&self) -> usize {\n" <>
  "        match self.resolve() { Value::Array(v) => v.len(), Value::Int32Array(v) => v.len(), Value::IntArray(v) => v.len(), Value::NumberArray(v) => v.len(), Value::NativeArray(v) => v.len(), _ => panic!(\"Expected Array\") }\n" <>
  "    }\n" <>
  "    #[inline(always)]\n" <>
  "    pub fn array_get(&self, index: usize) -> UnknownType {\n" <>
  "        match self.resolve() {\n" <>
  "            Value::Array(v) => v[index].clone(),\n" <>
  "            Value::Int32Array(v) => Value::Int(v[index] as i64),\n" <>
  "            Value::IntArray(v) => Value::Int(v[index]),\n" <>
  "            Value::NumberArray(v) => Value::Number(v[index]),\n" <>
  "            Value::NativeArray(v) => native_array_item(v, index),\n" <>
  "            _ => panic!(\"Expected Array\"),\n" <>
  "        }\n" <>
  "    }\n" <>
  "    #[inline(always)]\n" <>
  "    pub fn array_get_opt(&self, index: i64) -> Option<UnknownType> {\n" <>
  "        if index < 0 { return None; }\n" <>
  "        let idx = index as usize;\n" <>
  "        match self.resolve() {\n" <>
  "            Value::Array(v) => v.get(idx).cloned(),\n" <>
  "            Value::Int32Array(v) => v.get(idx).map(|&n| Value::Int(n as i64)),\n" <>
  "            Value::IntArray(v) => v.get(idx).map(|&n| Value::Int(n)),\n" <>
  "            Value::NumberArray(v) => v.get(idx).map(|&n| Value::Number(n)),\n" <>
  "            Value::NativeArray(v) => if idx < v.len() { Some(native_array_item(v, idx)) } else { None },\n" <>
  "            _ => panic!(\"Expected Array\"),\n" <>
  "        }\n" <>
  "    }\n" <>
  "    #[inline(always)]\n" <>
  "    pub fn array_get_str_cow(&self, index: i64) -> Option<std::borrow::Cow<'_, str>> {\n" <>
  "        if index < 0 { return None; }\n" <>
  "        let idx = index as usize;\n" <>
  "        match self.resolve() {\n" <>
  "            Value::Array(v) => v.get(idx).map(|el| std::borrow::Cow::Borrowed(el.unwrap_string_ref())),\n" <>
  "            Value::NativeArray(v) => if idx < v.len() { Some(std::borrow::Cow::Owned(native_array_item(v, idx).into_string())) } else { None },\n" <>
  "            _ => panic!(\"Expected Array\"),\n" <>
  "        }\n" <>
  "    }\n" <>
  -- An `Array Int` read that already knows its element representation copies
  -- the integer instead of cloning the boxed element.
  "    #[inline(always)]\n" <>
  "    pub fn array_get_int(&self, index: usize) -> i64 {\n" <>
  "        match self.resolve() {\n" <>
  "            Value::Array(v) => if let Value::Int(x) = &v[index] { *x } else { panic!(\"Expected Int element\"); },\n" <>
  "            Value::Int32Array(v) => v[index] as i64,\n" <>
  "            Value::IntArray(v) => v[index],\n" <>
  "            Value::NumberArray(v) => v[index] as i64,\n" <>
  "            Value::NativeArray(v) => native_array_item(v, index).unwrap_int(),\n" <>
  "            _ => panic!(\"Expected Array\"),\n" <>
  "        }\n" <>
  "    }\n" <>
  "    #[inline(always)]\n" <>
  "    pub fn array_get_number(&self, index: usize) -> f64 {\n" <>
  "        match self.resolve() {\n" <>
  "            Value::Array(v) => v[index].unwrap_number(),\n" <>
  "            Value::NumberArray(v) => v[index],\n" <>
  "            Value::Int32Array(v) => v[index] as f64,\n" <>
  "            Value::IntArray(v) => v[index] as f64,\n" <>
  "            Value::NativeArray(v) => native_array_item(v, index).unwrap_number(),\n" <>
  "            _ => panic!(\"Expected Array\"),\n" <>
  "        }\n" <>
  "    }\n" <>
  funcUnwraps <>
  "    #[inline(always)]\n" <>
  "    pub fn unwrap_class<T: 'static>(&self) -> &T {\n" <>
  "        match self {\n" <>
  "            Value::ClassShared(v) => if let Some(r) = v.downcast_ref::<T>() { return r; }\n" <>
  "            Value::Class(v) => if let Some(r) = v.downcast_ref::<T>() { return r; }\n" <>
  "            _ => {}\n" <>
  "        }\n" <>
  "        self.unwrap_class_slow::<T>()\n" <>
  "    }\n" <>
  "    #[cold]\n" <>
  "    #[inline(never)]\n" <>
  "    fn unwrap_class_slow<T: 'static>(&self) -> &T {\n" <>
  "        match self.resolve() {\n" <>
  "            Value::ClassShared(v) => v.downcast_ref::<T>().unwrap(),\n" <>
  "            Value::Class(v) => match v.downcast_ref::<T>() { Some(r) => r, None => v.downcast_ref::<std::rc::Rc<T>>().expect(\"Expected Class\").as_ref() },\n" <>
  "            Value::NativeElement(v, index) => match v.class(*index).downcast_ref::<T>() { Some(r) => r, None => v.class(*index).downcast_ref::<std::rc::Rc<T>>().expect(\"Expected Class\").as_ref() },\n" <>
  "            _ => panic!(\"Expected Class\"),\n" <>
  "        }\n" <>
  "    }\n" <>
  -- Return the owner stored by `ClassShared` without allocating a second Rc.
  -- Both legacy forms preserve their existing owner. T need not implement
  -- Clone: foreign handles can contain locks or other identity-bearing state.
  "    #[inline(always)]\n" <>
  "    pub fn unwrap_class_shared<T: std::any::Any + 'static>(&self) -> std::rc::Rc<T> {\n" <>
  "        if let Value::ClassShared(v) = self {\n" <>
  "            if let Ok(r) = v.clone().downcast::<T>() { return r; }\n" <>
  "        }\n" <>
  "        self.unwrap_class_shared_slow::<T>()\n" <>
  "    }\n" <>
  "    #[inline(always)]\n" <>
  "    pub fn into_class_shared<T: std::any::Any + 'static>(self) -> std::rc::Rc<T> {\n" <>
  "        if let Value::ClassShared(v) = self {\n" <>
  "            match v.downcast::<T>() {\n" <>
  "                Ok(r) => return r,\n" <>
  "                Err(v) => return Value::ClassShared(v).unwrap_class_shared_slow::<T>(),\n" <>
  "            }\n" <>
  "        }\n" <>
  "        self.unwrap_class_shared_slow::<T>()\n" <>
  "    }\n" <>
  "    #[cold]\n" <>
  "    #[inline(never)]\n" <>
  "    fn unwrap_class_shared_slow<T: std::any::Any + 'static>(&self) -> std::rc::Rc<T> {\n" <>
  "        match self.resolve() {\n" <>
  "            Value::ClassShared(v) => v.clone().downcast::<T>().unwrap_or_else(|_| panic!(\"Expected ClassShared\")),\n" <>
  "            Value::Class(v) => match v.downcast_ref::<std::rc::Rc<T>>() { Some(shared) => shared.clone(), None => v.clone().downcast::<T>().unwrap_or_else(|_| panic!(\"Expected Class\")) },\n" <>
  "            Value::NativeElement(v, index) => v.class(*index).downcast_ref::<std::rc::Rc<T>>().expect(\"Expected shared Class element\").clone(),\n" <>
  "            _ => panic!(\"Expected Class\"),\n" <>
  "        }\n" <>
  "    }\n" <>
  "    pub fn drop_explicit(self) {\n" <>
  "    }\n" <>
  "    pub fn __purust_ctor_tag(&self) -> &'static str {\n" <>
  "        if let Value::Record_a(r) = self.resolve() { r.tag } else { panic!(\"Expected Record_a for tag\"); }\n" <>
  "    }\n" <>
  getMethods <>
  dynamicGetMethod <>
  dynamicBorrowMethod <>
  dynamicSetMethod <>
  recordEntriesMethod <>
  borrowMethods <>
  setMethods <>
  "}\n\n" <>
  "pub type UnknownType = Value;\n\n" <>
  "pub mod fast_exn {\n" <>
  "    use std::any::Any;\n" <>
  "    use std::cell::{Cell, RefCell};\n" <>
  "    use std::sync::atomic::{AtomicU32, Ordering};\n" <>
  "    use std::sync::Arc;\n" <>
  "    static DEPTH_ANY: AtomicU32 = AtomicU32::new(0);\n" <>
  "    static PENDING_ANY: AtomicU32 = AtomicU32::new(0);\n" <>
  "    thread_local! {\n" <>
  "        static DEPTH: Cell<u32> = const { Cell::new(0) };\n" <>
  "        static HAS_PENDING: Cell<bool> = const { Cell::new(false) };\n" <>
  "        static PENDING: RefCell<Option<Arc<dyn Any + Send + Sync>>> = const { RefCell::new(None) };\n" <>
  "    }\n" <>
  "    #[inline(always)]\n" <>
  "    pub fn is_active() -> bool {\n" <>
  "        if DEPTH_ANY.load(Ordering::Relaxed) == 0 { return false; }\n" <>
  "        is_active_slow()\n" <>
  "    }\n" <>
  "    #[cold]\n" <>
  "    #[inline(never)]\n" <>
  "    fn is_active_slow() -> bool { DEPTH.with(|d| d.get() > 0) }\n" <>
  "    #[inline(always)]\n" <>
  "    pub fn has_pending() -> bool {\n" <>
  "        if PENDING_ANY.load(Ordering::Relaxed) == 0 { return false; }\n" <>
  "        has_pending_slow()\n" <>
  "    }\n" <>
  "    #[cold]\n" <>
  "    #[inline(never)]\n" <>
  "    fn has_pending_slow() -> bool { HAS_PENDING.with(|h| h.get()) }\n" <>
  "    #[inline(never)]\n" <>
  "    pub fn set_pending(payload: Arc<dyn Any + Send + Sync>) {\n" <>
  "        PENDING.with(|p| *p.borrow_mut() = Some(payload));\n" <>
  "        HAS_PENDING.with(|h| {\n" <>
  "            if !h.replace(true) {\n" <>
  "                PENDING_ANY.fetch_add(1, Ordering::Relaxed);\n" <>
  "            }\n" <>
  "        });\n" <>
  "    }\n" <>
  "    #[inline(always)]\n" <>
  "    pub fn take_pending() -> Option<Arc<dyn Any + Send + Sync>> {\n" <>
  "        if !has_pending() { return None; }\n" <>
  "        take_pending_slow()\n" <>
  "    }\n" <>
  "    #[cold]\n" <>
  "    #[inline(never)]\n" <>
  "    fn take_pending_slow() -> Option<Arc<dyn Any + Send + Sync>> {\n" <>
  "        HAS_PENDING.with(|h| {\n" <>
  "            if h.replace(false) {\n" <>
  "                PENDING_ANY.fetch_sub(1, Ordering::Relaxed);\n" <>
  "            }\n" <>
  "        });\n" <>
  "        PENDING.with(|p| p.borrow_mut().take())\n" <>
  "    }\n" <>
  "    pub struct CatchGuard { prev: u32 }\n" <>
  "    impl CatchGuard {\n" <>
  "        #[inline(always)]\n" <>
  "        pub fn enter() -> Self {\n" <>
  "            let prev = DEPTH.with(|d| { let v = d.get(); d.set(v + 1); v });\n" <>
  "            if prev == 0 { DEPTH_ANY.fetch_add(1, Ordering::Relaxed); }\n" <>
  "            Self { prev }\n" <>
  "        }\n" <>
  "    }\n" <>
  "    impl Drop for CatchGuard {\n" <>
  "        #[inline(always)]\n" <>
  "        fn drop(&mut self) {\n" <>
  "            DEPTH.with(|d| d.set(self.prev));\n" <>
  "            if self.prev == 0 { DEPTH_ANY.fetch_sub(1, Ordering::Relaxed); }\n" <>
  "        }\n" <>
  "    }\n" <>
  "    pub struct PureBoundaryGuard { prev: u32 }\n" <>
  "    impl PureBoundaryGuard {\n" <>
  "        #[inline(always)]\n" <>
  "        pub fn enter() -> Self {\n" <>
  "            if DEPTH_ANY.load(Ordering::Relaxed) == 0 { return Self { prev: 0 }; }\n" <>
  "            let prev = DEPTH.with(|d| { let v = d.get(); d.set(0); v });\n" <>
  "            if prev > 0 { DEPTH_ANY.fetch_sub(1, Ordering::Relaxed); }\n" <>
  "            Self { prev }\n" <>
  "        }\n" <>
  "    }\n" <>
  "    impl Drop for PureBoundaryGuard {\n" <>
  "        #[inline(always)]\n" <>
  "        fn drop(&mut self) {\n" <>
  "            if self.prev > 0 {\n" <>
  "                DEPTH.with(|d| d.set(self.prev));\n" <>
  "                DEPTH_ANY.fetch_add(1, Ordering::Relaxed);\n" <>
  "            }\n" <>
  "        }\n" <>
  "    }\n" <>
  "}\n\n" <>
  runtimeHelpers <> ModuleValues.runtime <> RecordFields.runtime <> NativeArrays.runtime <> ffiRuntimeSource <>
  primitivesRuntimeSource <>
  "#[inline]\npub fn purust_array_snoc(arr: UnknownType, item: UnknownType) -> UnknownType {\n" <>
  "    match arr {\n" <>
  "        Value::Int32Array(mut v) => match item {\n" <>
  "            Value::Int(n) => {\n" <>
  "                if n >= (i32::MIN as i64) && n <= (i32::MAX as i64) {\n" <>
  "                    std::rc::Rc::make_mut(&mut v).push(n as i32);\n" <>
  "                    Value::Int32Array(v)\n" <>
  "                } else {\n" <>
  "                    let mut out = Vec::with_capacity(v.len() + 1);\n" <>
  "                    out.extend(v.iter().map(|&x| x as i64));\n" <>
  "                    out.push(n);\n" <>
  "                    Value::IntArray(std::rc::Rc::new(out))\n" <>
  "                }\n" <>
  "            }\n" <>
  "            other => {\n" <>
  "                let mut out = Vec::with_capacity(v.len() + 1);\n" <>
  "                out.extend(v.iter().map(|&x| Value::Int(x as i64)));\n" <>
  "                out.push(other);\n" <>
  "                Value::Array(std::rc::Rc::new(out))\n" <>
  "            }\n" <>
  "        }\n" <>
  "        Value::IntArray(mut v) => match item {\n" <>
  "            Value::Int(n) => {\n" <>
  "                std::rc::Rc::make_mut(&mut v).push(n);\n" <>
  "                Value::IntArray(v)\n" <>
  "            }\n" <>
  "            other => {\n" <>
  "                let mut out = Vec::with_capacity(v.len() + 1);\n" <>
  "                out.extend(v.iter().map(|&x| Value::Int(x)));\n" <>
  "                out.push(other);\n" <>
  "                Value::Array(std::rc::Rc::new(out))\n" <>
  "            }\n" <>
  "        }\n" <>
  "        Value::NumberArray(mut v) => match item {\n" <>
  "            Value::Number(f) => {\n" <>
  "                std::rc::Rc::make_mut(&mut v).push(f);\n" <>
  "                Value::NumberArray(v)\n" <>
  "            }\n" <>
  "            other => {\n" <>
  "                let mut out = Vec::with_capacity(v.len() + 1);\n" <>
  "                out.extend(v.iter().map(|&x| Value::Number(x)));\n" <>
  "                out.push(other);\n" <>
  "                Value::Array(std::rc::Rc::new(out))\n" <>
  "            }\n" <>
  "        }\n" <>
  "        Value::Array(mut v) => {\n" <>
  "            if v.is_empty() {\n" <>
  "                match item {\n" <>
  "                    Value::Int(n) => if n >= (i32::MIN as i64) && n <= (i32::MAX as i64) { Value::Int32Array(std::rc::Rc::new(vec![n as i32])) } else { Value::IntArray(std::rc::Rc::new(vec![n])) },\n" <>
  "                    Value::Number(f) => Value::NumberArray(std::rc::Rc::new(vec![f])),\n" <>
  "                    other => { std::rc::Rc::make_mut(&mut v).push(other); Value::Array(v) }\n" <>
  "                }\n" <>
  "            } else {\n" <>
  "                std::rc::Rc::make_mut(&mut v).push(item);\n" <>
  "                Value::Array(v)\n" <>
  "            }\n" <>
  "        }\n" <>
  "        other => {\n" <>
  "            let mut out = Vec::with_capacity(other.array_len() + 1);\n" <>
  "            out.extend(other.array_iter());\n" <>
  "            out.push(item);\n" <>
  "            Value::Array(std::rc::Rc::new(out))\n" <>
  "        }\n" <>
  "    }\n" <>
  "}\n\n" <>
  "#[inline]\npub fn purust_show_int_into(out: &mut String, mut n: i64) {\n" <>
  "    if n == 0 { out.push('0'); return; }\n" <>
  "    let mut buf = [0u8; 24];\n" <>
  "    let mut i = buf.len();\n" <>
  "    let neg = n < 0;\n" <>
  "    let mut u = if neg { n.wrapping_neg() as u64 } else { n as u64 };\n" <>
  "    while u > 0 { i -= 1; buf[i] = b'0' + (u % 10) as u8; u /= 10; }\n" <>
  "    if neg { i -= 1; buf[i] = b'-'; }\n" <>
  "    out.push_str(unsafe { std::str::from_utf8_unchecked(&buf[i..]) });\n" <>
  "}\n\n" <>
  "#[inline]\npub fn purust_show_bool_into(out: &mut String, b: bool) {\n" <>
  "    out.push_str(if b { \"true\" } else { \"false\" });\n" <>
  "}\n\n" <>
  "#[inline]\nfn purust_show_escape_code(code: u16) -> Option<&'static str> {\n" <>
  "    match code {\n" <>
  "        7 => Some(\"\\\\a\"), 8 => Some(\"\\\\b\"), 9 => Some(\"\\\\t\"),\n" <>
  "        10 => Some(\"\\\\n\"), 11 => Some(\"\\\\v\"), 12 => Some(\"\\\\f\"),\n" <>
  "        13 => Some(\"\\\\r\"), _ => None,\n" <>
  "    }\n" <>
  "}\n\n" <>
  "const PURUST_SHOW_ESC_LUT: [u8; 256] = {\n" <>
  "    let mut t = [0u8; 256];\n" <>
  "    let mut i = 0usize;\n" <>
  "    while i < 0x20 { t[i] = 0xFF; i += 1; }\n" <>
  "    t[7] = b'a'; t[8] = b'b'; t[9] = b't'; t[10] = b'n';\n" <>
  "    t[11] = b'v'; t[12] = b'f'; t[13] = b'r';\n" <>
  "    t[b'\"' as usize] = b'\"';\n" <>
  "    t[b'\\\\' as usize] = b'\\\\';\n" <>
  "    t[0x7f] = 0xFF;\n" <>
  "    let mut j = 0x80usize;\n" <>
  "    while j < 256 { t[j] = 0xFE; j += 1; }\n" <>
  "    t\n" <>
  "};\n\n" <>
  "#[cold]\n#[inline(never)]\nfn purust_show_string_slow(out: &mut String, s: &str, bytes: &[u8], i: &mut usize, tag: u8) {\n" <>
  "    let idx = *i;\n" <>
  "    if tag == 0xFE {\n" <>
  "        let ch = s[idx..].chars().next().unwrap();\n" <>
  "        let ch_len = ch.len_utf8();\n" <>
  "        let code = purust_char_to_code_unit(ch);\n" <>
  "        if code >= 0x20 && code != 0x7f {\n" <>
  "            out.push_str(&s[idx..idx + ch_len]);\n" <>
  "        } else if let Some(escape) = purust_show_escape_code(code) {\n" <>
  "            out.push_str(escape);\n" <>
  "        } else {\n" <>
  "            out.push('\\\\');\n" <>
  "            purust_show_int_into(out, code as i64);\n" <>
  "            if idx + ch_len < bytes.len() && bytes[idx + ch_len].is_ascii_digit() {\n" <>
  "                out.push_str(\"\\\\&\");\n" <>
  "            }\n" <>
  "        }\n" <>
  "        *i = idx + ch_len;\n" <>
  "    } else {\n" <>
  "        let b = bytes[idx];\n" <>
  "        out.push('\\\\');\n" <>
  "        purust_show_int_into(out, b as i64);\n" <>
  "        if idx + 1 < bytes.len() && bytes[idx + 1].is_ascii_digit() {\n" <>
  "            out.push_str(\"\\\\&\");\n" <>
  "        }\n" <>
  "        *i = idx + 1;\n" <>
  "    }\n" <>
  "}\n\n" <>
  "#[inline]\npub fn purust_show_string_into(out: &mut String, s: &str) {\n" <>
  "    let bytes = s.as_bytes();\n" <>
  "    let len = bytes.len();\n" <>
  "    let init_res = if len <= 4096 { len * 2 + 2 } else { len + (len >> 2) + 16 };\n" <>
  "    out.reserve(init_res);\n" <>
  "    out.push('\"');\n" <>
  "    let mut i = 0usize;\n" <>
  "    while i < len {\n" <>
  "        let chunk = (len - i).min(2048);\n" <>
  "        out.reserve(chunk * 2 + 2);\n" <>
  "        let end = i + chunk;\n" <>
  "        let mut hit_slow = false;\n" <>
  "        unsafe {\n" <>
  "            let buf = out.as_mut_vec();\n" <>
  "            let base = buf.as_mut_ptr();\n" <>
  "            let mut dst = base.add(buf.len());\n" <>
  "            while i < end {\n" <>
  "                let b = *bytes.get_unchecked(i);\n" <>
  "                let tag = *PURUST_SHOW_ESC_LUT.get_unchecked(b as usize);\n" <>
  "                if tag == 0 {\n" <>
  "                    *dst = b;\n" <>
  "                    dst = dst.add(1);\n" <>
  "                    i += 1;\n" <>
  "                } else if tag < 0x80 {\n" <>
  "                    *dst = b'\\\\';\n" <>
  "                    *dst.add(1) = tag;\n" <>
  "                    dst = dst.add(2);\n" <>
  "                    i += 1;\n" <>
  "                } else {\n" <>
  "                    buf.set_len(dst.offset_from(base) as usize);\n" <>
  "                    hit_slow = true;\n" <>
  "                    break;\n" <>
  "                }\n" <>
  "            }\n" <>
  "            if !hit_slow {\n" <>
  "                buf.set_len(dst.offset_from(base) as usize);\n" <>
  "            }\n" <>
  "        }\n" <>
  "        if hit_slow {\n" <>
  "            let tag = PURUST_SHOW_ESC_LUT[bytes[i] as usize];\n" <>
  "            purust_show_string_slow(out, s, bytes, &mut i, tag);\n" <>
  "        }\n" <>
  "    }\n" <>
  "    out.push('\"');\n" <>
  "}\n\n" <>
  "#[inline]\npub fn purust_show_char_into(out: &mut String, character: char) {\n" <>
  "    out.push('\\'');\n" <>
  "    let code = purust_char_to_code_unit(character);\n" <>
  "    if let Some(escape) = purust_show_escape_code(code) {\n" <>
  "        out.push_str(escape);\n" <>
  "    } else if code < 0x20 || code == 0x7f {\n" <>
  "        out.push('\\\\');\n" <>
  "        purust_show_int_into(out, code as i64);\n" <>
  "    } else if character == '\\'' || character == '\\\\' {\n" <>
  "        out.push('\\\\');\n" <>
  "        out.push(character);\n" <>
  "    } else {\n" <>
  "        out.push(character);\n" <>
  "    }\n" <>
  "    out.push('\\'');\n" <>
  "}\n\n" <>
  "#[inline]\npub fn purust_show_int_len(n: i64) -> i64 {\n" <>
  "    let mut len = if n < 0 { 1i64 } else { 0i64 };\n" <>
  "    let mut u = if n < 0 { n.wrapping_neg() as u64 } else { n as u64 };\n" <>
  "    loop {\n" <>
  "        len += 1;\n" <>
  "        u /= 10;\n" <>
  "        if u == 0 { break; }\n" <>
  "    }\n" <>
  "    len\n" <>
  "}\n\n" <>
  "#[inline]\npub fn purust_show_number_into(out: &mut String, n: f64) {\n" <>
  "    if n.is_nan() { out.push_str(\"NaN\"); return; }\n" <>
  "    if n == 0.0 { out.push_str(\"0.0\"); return; }\n" <>
  "    let abs_n = if n < 0.0 { out.push('-'); -n } else { n };\n" <>
  "    if abs_n.is_infinite() { out.push_str(\"Infinity\"); return; }\n" <>
  "    if abs_n < 9_007_199_254_740_992.0 && abs_n.fract() == 0.0 {\n" <>
  "        purust_show_int_into(out, abs_n as i64);\n" <>
  "        out.push_str(\".0\");\n" <>
  "        return;\n" <>
  "    }\n" <>
  "    if abs_n >= 1e-6 && abs_n < 1e8 {\n" <>
  "        let d = (abs_n * 1_000_000.0).round() as u64;\n" <>
  "        if d > 0 && (d as f64) / 1_000_000.0 == abs_n {\n" <>
  "            let int_part = d / 1_000_000;\n" <>
  "            let mut frac = d % 1_000_000;\n" <>
  "            if frac == 0 {\n" <>
  "                purust_show_int_into(out, int_part as i64);\n" <>
  "                out.push_str(\".0\");\n" <>
  "                return;\n" <>
  "            }\n" <>
  "            let mut frac_digits = 6usize;\n" <>
  "            while frac % 10 == 0 { frac /= 10; frac_digits -= 1; }\n" <>
  "            purust_show_int_into(out, int_part as i64);\n" <>
  "            out.push('.');\n" <>
  "            let mut buf = [b'0'; 6];\n" <>
  "            let mut idx = frac_digits;\n" <>
  "            while idx > 0 { idx -= 1; buf[idx] = b'0' + (frac % 10) as u8; frac /= 10; }\n" <>
  "            out.push_str(unsafe { std::str::from_utf8_unchecked(&buf[..frac_digits]) });\n" <>
  "            return;\n" <>
  "        }\n" <>
  "    }\n" <>
  "    struct StackBuf { buf: [u8; 64], len: usize }\n" <>
  "    impl std::fmt::Write for StackBuf {\n" <>
  "        #[inline]\n" <>
  "        fn write_str(&mut self, s: &str) -> std::fmt::Result {\n" <>
  "            let b = s.as_bytes();\n" <>
  "            self.buf[self.len..self.len + b.len()].copy_from_slice(b);\n" <>
  "            self.len += b.len();\n" <>
  "            Ok(())\n" <>
  "        }\n" <>
  "    }\n" <>
  "    let mut sb = StackBuf { buf: [0u8; 64], len: 0 };\n" <>
  "    let _ = std::fmt::Write::write_fmt(&mut sb, format_args!(\"{:e}\", abs_n));\n" <>
  "    let formatted = &sb.buf[..sb.len];\n" <>
  "    let e_pos = formatted.iter().position(|&b| b == b'e').expect(\"exponent\");\n" <>
  "    let exp_bytes = &formatted[e_pos + 1..];\n" <>
  "    let mut exp_neg = false;\n" <>
  "    let mut exp_idx = 0usize;\n" <>
  "    if exp_bytes[0] == b'-' { exp_neg = true; exp_idx = 1; } else if exp_bytes[0] == b'+' { exp_idx = 1; }\n" <>
  "    let mut exp_val: i32 = 0;\n" <>
  "    while exp_idx < exp_bytes.len() { exp_val = exp_val * 10 + (exp_bytes[exp_idx] - b'0') as i32; exp_idx += 1; }\n" <>
  "    let exponent = if exp_neg { -exp_val } else { exp_val };\n" <>
  "    let mut digits = [0u8; 32];\n" <>
  "    let mut k = 0usize;\n" <>
  "    for &b in &formatted[..e_pos] { if b != b'.' { digits[k] = b; k += 1; } }\n" <>
  "    let d_str = unsafe { std::str::from_utf8_unchecked(&digits[..k]) };\n" <>
  "    let ki = k as i32;\n" <>
  "    let point = exponent + 1;\n" <>
  "    if ki <= point && point <= 21 {\n" <>
  "        out.push_str(d_str);\n" <>
  "        for _ in 0..(point - ki) { out.push('0'); }\n" <>
  "        out.push_str(\".0\");\n" <>
  "    } else if 0 < point && point <= 21 {\n" <>
  "        let split = point as usize;\n" <>
  "        out.push_str(&d_str[..split]);\n" <>
  "        out.push('.');\n" <>
  "        out.push_str(&d_str[split..]);\n" <>
  "    } else if -6 < point && point <= 0 {\n" <>
  "        out.push_str(\"0.\");\n" <>
  "        for _ in 0..(-point) { out.push('0'); }\n" <>
  "        out.push_str(d_str);\n" <>
  "    } else {\n" <>
  "        let exp = point - 1;\n" <>
  "        out.push(digits[0] as char);\n" <>
  "        if k > 1 { out.push('.'); out.push_str(&d_str[1..]); }\n" <>
  "        out.push('e');\n" <>
  "        out.push(if exp >= 0 { '+' } else { '-' });\n" <>
  "        purust_show_int_into(out, exp.unsigned_abs() as i64);\n" <>
  "    }\n" <>
  "}\n\n" <>
  "#[cold]\n#[inline(never)]\nfn purust_show_number_len_slow(abs_n: f64, sign_len: i64) -> i64 {\n" <>
  "    let mut out = String::with_capacity(24);\n" <>
  "    purust_show_number_into(&mut out, abs_n);\n" <>
  "    sign_len + out.len() as i64\n" <>
  "}\n\n" <>
  "#[inline]\npub fn purust_show_number_len(n: f64) -> i64 {\n" <>
  "    if !n.is_finite() {\n" <>
  "        return if n.is_nan() { 3 } else if n < 0.0 { 9 } else { 8 };\n" <>
  "    }\n" <>
  "    if n == 0.0 { return 3; }\n" <>
  "    let sign_len = (n < 0.0) as i64;\n" <>
  "    let abs_n = n.abs();\n" <>
  "    if abs_n < 140_737_488_355_328.0 {\n" <>
  "        let q = abs_n * 4.0;\n" <>
  "        if q.trunc() == q {\n" <>
  "            let qi = q as u64;\n" <>
  "            let frac_len = if (qi & 1) != 0 { 3i64 } else { 2i64 };\n" <>
  "            return sign_len + purust_show_int_len((qi >> 2) as i64) + frac_len;\n" <>
  "        }\n" <>
  "    } else if abs_n < 9_007_199_254_740_992.0 && abs_n.trunc() == abs_n {\n" <>
  "        return sign_len + purust_show_int_len(abs_n as i64) + 2;\n" <>
  "    }\n" <>
  "    if abs_n >= 1e-6 && abs_n < 1e8 {\n" <>
  "        let d = (abs_n * 1_000_000.0).round() as u64;\n" <>
  "        if d > 0 && (d as f64) / 1_000_000.0 == abs_n {\n" <>
  "            let int_part = (d / 1_000_000) as i64;\n" <>
  "            let mut frac = (d % 1_000_000) as u32;\n" <>
  "            if frac == 0 {\n" <>
  "                return sign_len + purust_show_int_len(int_part) + 2;\n" <>
  "            }\n" <>
  "            let mut frac_digits = 6i64;\n" <>
  "            if frac % 1000 == 0 { frac /= 1000; frac_digits -= 3; }\n" <>
  "            if frac % 100 == 0 { frac /= 100; frac_digits -= 2; }\n" <>
  "            if frac % 10 == 0 { frac_digits -= 1; }\n" <>
  "            return sign_len + purust_show_int_len(int_part) + 1 + frac_digits;\n" <>
  "        }\n" <>
  "    }\n" <>
  "    purust_show_number_len_slow(abs_n, sign_len)\n" <>
  "}\n\n" <>
  "#[inline(always)]\npub fn purust_decode_code_point_bytes(bytes: &[u8], pos: &mut usize) -> Option<i64> {\n" <>
  "    let p = *pos;\n" <>
  "    if p >= bytes.len() { return None; }\n" <>
  "    let rem = &bytes[p..];\n" <>
  "    let b0 = rem[0];\n" <>
  "    if b0 < 0x80 {\n" <>
  "        *pos = p + 1;\n" <>
  "        return Some(b0 as i64);\n" <>
  "    }\n" <>
  "    if b0 < 0xE0 {\n" <>
  "        if rem.len() < 2 { return None; }\n" <>
  "        *pos = p + 2;\n" <>
  "        return Some((((b0 & 0x1F) as i64) << 6) | ((rem[1] & 0x3F) as i64));\n" <>
  "    }\n" <>
  "    if b0 < 0xF0 {\n" <>
  "        if rem.len() < 3 { return None; }\n" <>
  "        let b1 = rem[1];\n" <>
  "        let b2 = rem[2];\n" <>
  "        if b0 == 0xEE && (b1 & 0xF0) == 0x80 {\n" <>
  "            let hi = (((b1 & 0x0F) as i64) << 6) | ((b2 & 0x3F) as i64);\n" <>
  "            if rem.len() >= 6 && rem[3] == 0xEE && (rem[4] & 0xF0) == 0x90 {\n" <>
  "                let lo = (((rem[4] & 0x0F) as i64) << 6) | ((rem[5] & 0x3F) as i64);\n" <>
  "                *pos = p + 6;\n" <>
  "                return Some(0x10000 + (hi << 10) + lo);\n" <>
  "            }\n" <>
  "            *pos = p + 3;\n" <>
  "            return Some(0xD800 + hi);\n" <>
  "        }\n" <>
  "        let c = (((b0 & 0x0F) as u32) << 12) | (((b1 & 0x3F) as u32) << 6) | ((b2 & 0x3F) as u32);\n" <>
  "        *pos = p + 3;\n" <>
  "        return Some((if c < 0xD800 { c } else { c - 0x800 }) as i64);\n" <>
  "    }\n" <>
  "    if rem.len() < 4 { return None; }\n" <>
  "    let c = (((b0 & 0x07) as u32) << 18) | (((rem[1] & 0x3F) as u32) << 12) | (((rem[2] & 0x3F) as u32) << 6) | ((rem[3] & 0x3F) as u32);\n" <>
  "    *pos = p + 4;\n" <>
  "    Some((c - 0x800) as i64)\n" <>
  "}\n\n" <>
  "#[inline]\npub fn purust_decode_code_point_at(s: &str) -> Option<(i64, usize)> {\n" <>
  "    let mut pos = 0usize;\n" <>
  "    let cp = purust_decode_code_point_bytes(s.as_bytes(), &mut pos)?;\n" <>
  "    Some((cp, pos))\n" <>
  "}\n\n" <>
  "#[inline]\npub fn purust_str_cu_drop_ref(count: i64, s: &str) -> &str {\n" <>
  "    if count <= 0 { return s; }\n" <>
  "    let n = count as usize;\n" <>
  "    let bytes = s.as_bytes();\n" <>
  "    if n >= bytes.len() { return \"\"; }\n" <>
  "    if bytes[..n].is_ascii() { return &s[n..]; }\n" <>
  "    match s.char_indices().nth(n) { Some((offset, _)) => &s[offset..], None => \"\" }\n" <>
  "}\n\n" <>
  "#[inline]\npub fn purust_int_from_string_opt(radix: i64, s: &str) -> Option<i64> {\n" <>
  "    assert!((2..=36).contains(&radix), \"Data.Int: invalid Radix\");\n" <>
  "    i32::from_str_radix(s, radix as u32).ok().map(i64::from)\n" <>
  "}\n\n" <>
  "#[inline]\npub fn purust_char_to_enum_opt(n: i64) -> Option<char> {\n" <>
  "    if (0..=65535).contains(&n) { Some(purust_char_from_code_unit(n as u16)) } else { None }\n" <>
  "}\n\n" <>
  "#[inline]\npub fn purust_slice_eq_i64(a: &[i64], b: &[i64]) -> bool {\n" <>
  "    if a.len() != b.len() { return false; }\n" <>
  "    let n = a.len();\n" <>
  "    let mut i = 0usize;\n" <>
  "    while i + 4 <= n {\n" <>
  "        let d = (a[i] ^ b[i]) | (a[i + 1] ^ b[i + 1]) | (a[i + 2] ^ b[i + 2]) | (a[i + 3] ^ b[i + 3]);\n" <>
  "        if d != 0 { return false; }\n" <>
  "        i += 4;\n" <>
  "    }\n" <>
  "    while i < n {\n" <>
  "        if a[i] != b[i] { return false; }\n" <>
  "        i += 1;\n" <>
  "    }\n" <>
  "    true\n" <>
  "}\n\n" <>
  "#[inline(always)]\npub fn purust_str_count_prefix<F: FnMut(char) -> bool>(s: &str, mut pred: F) -> i64 {\n" <>
  "    let bytes = s.as_bytes();\n" <>
  "    let mut i = 0usize;\n" <>
  "    while i < bytes.len() {\n" <>
  "        let b = bytes[i];\n" <>
  "        if b < 0x80 {\n" <>
  "            if !pred(b as char) { return i as i64; }\n" <>
  "            i += 1;\n" <>
  "        } else {\n" <>
  "            return i as i64 + s[i..].chars().take_while(|c| pred(*c)).count() as i64;\n" <>
  "        }\n" <>
  "    }\n" <>
  "    i as i64\n" <>
  "}\n\n" <>
  "#[inline]\npub fn purust_concat_string_slice(out: &mut String, items: &[Value]) {\n" <>
  "    let mut add = 0usize;\n" <>
  "    for item in items {\n" <>
  "        add += item.unwrap_string_ref().len();\n" <>
  "    }\n" <>
  "    out.reserve(add);\n" <>
  "    unsafe {\n" <>
  "        let buf = out.as_mut_vec();\n" <>
  "        let mut dst = buf.as_mut_ptr().add(buf.len());\n" <>
  "        for item in items {\n" <>
  "            let b = item.unwrap_string_ref().as_bytes();\n" <>
  "            let n = b.len();\n" <>
  "            if n > 0 {\n" <>
  "                std::ptr::copy_nonoverlapping(b.as_ptr(), dst, n);\n" <>
  "                dst = dst.add(n);\n" <>
  "            }\n" <>
  "        }\n" <>
  "        buf.set_len(dst.offset_from(buf.as_ptr()) as usize);\n" <>
  "    }\n" <>
  "}\n\n" <>
  reprItemsSource <>
  "#[derive(Clone, Default)]\npub struct Thunk {\n" <>
  "    pub value: std::sync::OnceLock<Value>,\n" <>
  "}\n\n" <>
  "#[derive(Clone, Default)]\npub struct Record_a {\n" <>
  "    pub tag: &'static str,\n" <>
  "    pub vals: Option<std::rc::Rc<Vec<UnknownType>>>,\n" <>
  "    pub call: Option<Func1<UnknownType, UnknownType>>,\n" <>
  "    pub fields: Vec<(String, UnknownType)>,\n" <>
  "}\n\n" <>
  "impl Record_a {\n" <>
  "    #[inline(always)]\n" <>
  "    pub fn get_field(&self, name: &str) -> Option<&UnknownType> {\n" <>
  "        self.fields.iter().find(|(key, _)| key == name).map(|(_, value)| value)\n" <>
  "    }\n" <>
  "    #[inline(always)]\n" <>
  "    pub fn set_field(&mut self, name: &str, value: UnknownType) {\n" <>
  "        match self.fields.iter_mut().find(|(key, _)| key == name) {\n" <>
  "            Some(slot) => slot.1 = value,\n" <>
  "            None => self.fields.push((name.to_owned(), value)),\n" <>
  "        }\n" <>
  "    }\n" <>
  "    #[inline(always)]\n" <>
  "    pub fn from_fields(fields: Vec<(&str, UnknownType)>) -> Self {\n" <>
  "        let mut record = Self::default();\n" <>
  "        for (name, value) in fields {\n" <>
  "            record.set_field(name, value);\n" <>
  "        }\n" <>
  "        record\n" <>
  "    }\n" <>
  "}\n\n" <>
  recordStructs <>
  "\n\n" <>
  funcWrappers <>
  typedTraversalsSource
