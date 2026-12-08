module Purust.CodeGen.Prelude (RecordNames, codegenPrelude, maxNativeFunctionArity) where

import Prelude

import Data.Array as Array
import Data.Set as Set
import Data.String as String
import Data.String.Pattern (Pattern(..))
import Purust.CodeGen.Traversals (reprItemsSource, typedTraversalsSource)
import Purust.ModuleValues as ModuleValues
import Purust.NativeArrays as NativeArrays
import Purust.RecordFields as RecordFields
import Purust.Utf16 (runtimeHelpers)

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
codegenPrelude recordNames shapes =
  let

    uniqueFields = Array.fromFoldable (Set.fromFoldable (Array.concatMap (\shape -> String.split (Pattern ",") shape) shapes))
    validUniqueFields = Array.filter (not <<< String.null) uniqueFields
    -- Legacy constructor metadata is not user record data. Reserved labels
    -- live in closed shapes or DynamicRecord when an open record is extended.
    genericFields = Array.filter (\f -> not (Array.elem f ["tag", "vals", "call"])) validUniqueFields
    genericFieldArm f body = if Array.elem f genericFields then body else ""

    validShapes = Array.filter (\shape -> not (String.null shape)) shapes

    shapeToStructName = recordNames.struct <<< String.split (Pattern ",")

    recordStructs = Array.foldMap (\shape ->
      let structName = shapeToStructName shape
          structFields = Array.filter (\f -> not (String.null f)) (String.split (Pattern ",") shape)
      in "#[derive(Clone, Default)]\npub struct " <> structName <> " {\n" <>
         Array.foldMap (\f -> "    pub " <> recordNames.field f <> ": Option<UnknownType>,\n") structFields <>
         "}\n\n"
    ) validShapes

    recordVariants = Array.foldMap (\shape ->
      let structName = shapeToStructName shape
      in "    " <> structName <> "(perceus_ptr::PerceusPtr<" <> structName <> ">),\n"
    ) validShapes

    getMethods = Array.foldMap (\f ->
      let sf = recordNames.method f
          field = recordNames.field f
          matchingShapes = Array.filter (\shape -> Array.elem f (String.split (Pattern ",") shape)) validShapes
          matchArms = Array.foldMap (\shape ->
            "            Value::" <> shapeToStructName shape <> "(r) => r." <> field <> ".clone().unwrap(),\n"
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
        Array.foldMap (\f -> "                " <> show f <> " => r." <> recordNames.field f <> ".clone(),\n")
          (String.split (Pattern ",") shape) <>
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
    setKnownFields names = "match name {\n" <>
      Array.foldMap (\f -> "                " <> show f <> " => { perceus_ptr::PerceusPtr::make_mut(r)." <>
        recordNames.field f <> " = Some(value); return self; },\n") names <>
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
        Array.foldMap (\f -> "                " <> show f <> " => r." <> recordNames.field f <> ".as_ref().map(std::borrow::Cow::Borrowed),\n")
          (String.split (Pattern ",") shape) <>
        "                _ => None,\n            },\n") validShapes <>
      "            Value::Record_a(r) => r.get_field(name).map(std::borrow::Cow::Borrowed),\n" <>
      "            Value::DynamicRecord(r) => r.get(name).map(std::borrow::Cow::Borrowed),\n" <>
      "            Value::NativeRecord(r) => r.get(name),\n" <>
      "            Value::NativeElement(r, index) => r.field(*index, name),\n" <>
      "            _ => panic!(\"Expected record\"),\n" <>
      "        }\n    }\n"

    copyFields names = Array.foldMap (\f ->
      "                if let Some(value) = &r." <> recordNames.field f <>
      " { fields.push(" <> show f <> ", value.clone()); }\n") names
    mergeFields names = Array.foldMap (\f ->
      "                if let Some(value) = &r." <> recordNames.field f <>
      " { fields.insert_static(" <> show f <> ", value.clone()); }\n") names
    dynamicSetMethod =
      "    pub fn __purust_set_field(mut self, name: &str, value: Value) -> Value {\n" <>
      "        if matches!(self, Value::Thunk(_)) { self = self.resolve().clone(); }\n" <>
      "        match &mut self {\n" <>
      Array.foldMap (\shape -> "            Value::" <> shapeToStructName shape <>
        "(r) => " <> setKnownFields (String.split (Pattern ",") shape) <> ",\n") validShapes <>
      "            Value::Record_a(r) => " <> setSparseFields genericFields <> ",\n" <>
       "            Value::DynamicRecord(r) => { perceus_ptr::PerceusPtr::make_mut(r).insert(name.to_owned(), value); return self; },\n" <>
       "            Value::NativeRecord(r) => { let mut fields = r.fields(); fields.insert(name.to_owned(), value); return Value::DynamicRecord(perceus_ptr::PerceusPtr::new(fields)); },\n" <>
       "            Value::NativeElement(r, index) => { let mut fields = r.record(*index).expect(\"Expected record\").fields(); fields.insert(name.to_owned(), value); return Value::DynamicRecord(perceus_ptr::PerceusPtr::new(fields)); },\n" <>
      "            _ => panic!(\"Expected record\"),\n        }\n" <>
      "        let mut fields = RecordFields::new();\n" <>
      "        match &self {\n" <>
      Array.foldMap (\shape -> "            Value::" <> shapeToStructName shape <>
        "(r) => {\n" <> copyFields (String.split (Pattern ",") shape) <> "            },\n") validShapes <>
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
           "(r) => {\n                let mut fields = RecordFields::with_capacity(" <> show (Array.length fs) <> ");\n" <> copyFields fs <> "                Some(fields)\n            },\n") validShapes <>
      "            Value::Record_a(r) => { let mut fields = RecordFields::with_capacity(r.fields.len()); for (key, value) in &r.fields { fields.insert(key.clone(), value.clone()); } Some(fields) },\n" <>
       "            Value::DynamicRecord(r) => Some((**r).clone()),\n" <>
       "            Value::NativeRecord(r) => Some(r.fields()),\n" <>
       "            Value::NativeElement(r, index) => r.record(*index).map(|record| record.fields()),\n" <>
      "            _ => None,\n        }\n    }\n" <>
      "    pub fn __purust_merge_into(&self, fields: &mut RecordFields) -> bool {\n" <>
      "        match self.resolve() {\n" <>
      Array.foldMap (\shape ->
        "            Value::" <> shapeToStructName shape <>
        "(r) => {\n" <> mergeFields (String.split (Pattern ",") shape) <> "                true\n            },\n") validShapes <>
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
          matchArms = Array.foldMap (\shape ->
            "            Value::" <> shapeToStructName shape <> "(r) => r." <> field <> ".as_ref().unwrap(),\n"
          ) matchingShapes
          fastArms = Array.foldMap (\shape ->
            "            Value::" <> shapeToStructName shape <> "(r) => std::borrow::Cow::Borrowed(r." <> field <> ".as_ref().unwrap()),\n"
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
          matchArms = Array.foldMap (\shape ->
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
  "pub struct TypedFuncBox {\n" <>
  "    pub dynamic: Value,\n" <>
  "    pub typed: Box<dyn std::any::Any>,\n" <>
  "}\n\n" <>
  "#[derive(Clone)]\n" <>
  "pub enum Value {\n" <>
  "    Unit,\n" <>
  "    Null,\n" <>
  "    Int(i64),\n" <>
  "    Number(f64),\n" <>
  "    Bool(bool),\n" <>
  "    String(String),\n" <>
  "    Char(char),\n" <>
  "    Array(std::rc::Rc<Vec<UnknownType>>),\n" <>
  "    IntArray(std::rc::Rc<Vec<i64>>),\n" <>
  funcVariants <>
  "    TypedFunc(std::rc::Rc<TypedFuncBox>),\n" <>
  "    Class(std::rc::Rc<dyn std::any::Any>),\n" <>
  -- An Arc/Rc-owned payload (a native ADT or class dictionary) is erased
  -- unsized. Boxing keeps the existing allocation instead of nesting a second
  -- Rc around the owner; unwrapping hands the owner back with one refcount.
  "    ClassShared(std::rc::Rc<dyn std::any::Any>),\n" <>
  "    Thunk(perceus_ptr::PerceusPtr<Thunk>),\n" <>
  "    Record_a(perceus_ptr::PerceusPtr<Record_a>),\n" <>
  "    DynamicRecord(perceus_ptr::PerceusPtr<RecordFields>),\n" <>
  "    NativeRecord(std::rc::Rc<dyn NativeRecord>),\n" <>
  "    NativeArray(std::rc::Rc<NativeArrayOwner>),\n" <>
  "    NativeElement(std::rc::Rc<NativeArrayOwner>, usize),\n" <>
  recordVariants <>
  "}\n\n" <>
  "impl Value {\n" <>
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
  "    pub fn unwrap_string(&self) -> String {\n" <>
  "        if let Value::String(v) = self { v.clone() } else { self.unwrap_string_slow() }\n" <>
  "    }\n" <>
  "    #[cold]\n" <>
  "    #[inline(never)]\n" <>
  "    fn unwrap_string_slow(&self) -> String {\n" <>
  "        if let Value::String(v) = self.resolve() { v.clone() } else { panic!(\"Expected String\"); }\n" <>
  "    }\n" <>
  "    #[inline(always)]\n" <>
  "    pub fn unwrap_string_ref(&self) -> &str {\n" <>
  "        if let Value::String(v) = self { v.as_str() } else { self.unwrap_string_ref_slow() }\n" <>
  "    }\n" <>
  "    #[cold]\n" <>
  "    #[inline(never)]\n" <>
  "    fn unwrap_string_ref_slow(&self) -> &str {\n" <>
  "        if let Value::String(v) = self.resolve() { v.as_str() } else { panic!(\"Expected String\"); }\n" <>
  "    }\n" <>
  "    #[inline(always)]\n" <>
  "    pub fn into_string(self) -> String {\n" <>
  "        match self { Value::String(v) => v, other => other.unwrap_string() }\n" <>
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
  "            Value::IntArray(v) => std::rc::Rc::new(v.iter().map(|x| Value::Int(*x)).collect()),\n" <>
  "            Value::NativeArray(v) => std::rc::Rc::new((0..v.len()).map(|index| native_array_item(v, index)).collect()),\n" <>
  "            _ => panic!(\"Expected Array\"),\n" <>
  "        }\n" <>
  "    }\n" <>
  "    #[inline(always)]\n" <>
  "    pub fn is_array(&self) -> bool {\n" <>
  "        matches!(self.resolve(), Value::Array(_) | Value::IntArray(_) | Value::NativeArray(_))\n" <>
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
  "            Value::IntArray(v) => Some(std::rc::Rc::new(v.iter().map(|x| Value::Int(*x)).collect())),\n" <>
  "            Value::NativeArray(_) => Some(self.unwrap_array()),\n" <>
  "            _ => None,\n" <>
  "        }\n" <>
  "    }\n" <>
  -- Borrowing accessors: a length or element read must not clone the backing
  -- buffer reference, which would touch the refcount on every access.
  "    #[inline(always)]\n" <>
  "    pub fn array_len(&self) -> usize {\n" <>
  "        match self.resolve() { Value::Array(v) => v.len(), Value::IntArray(v) => v.len(), Value::NativeArray(v) => v.len(), _ => panic!(\"Expected Array\") }\n" <>
  "    }\n" <>
  "    #[inline(always)]\n" <>
  "    pub fn array_get(&self, index: usize) -> UnknownType {\n" <>
  "        match self.resolve() {\n" <>
  "            Value::Array(v) => v[index].clone(),\n" <>
  "            Value::IntArray(v) => Value::Int(v[index]),\n" <>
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
  "            Value::IntArray(v) => v.get(idx).map(|&n| Value::Int(n)),\n" <>
  "            Value::NativeArray(v) => if idx < v.len() { Some(native_array_item(v, idx)) } else { None },\n" <>
  "            _ => panic!(\"Expected Array\"),\n" <>
  "        }\n" <>
  "    }\n" <>
  -- An `Array Int` read that already knows its element representation copies
  -- the integer instead of cloning the boxed element.
  "    #[inline(always)]\n" <>
  "    pub fn array_get_int(&self, index: usize) -> i64 {\n" <>
  "        match self.resolve() {\n" <>
  "            Value::Array(v) => if let Value::Int(x) = &v[index] { *x } else { panic!(\"Expected Int element\"); },\n" <>
  "            Value::IntArray(v) => v[index],\n" <>
  "            Value::NativeArray(v) => native_array_item(v, index).unwrap_int(),\n" <>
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
  "    use std::sync::Arc;\n" <>
  "    thread_local! {\n" <>
  "        static DEPTH: Cell<u32> = const { Cell::new(0) };\n" <>
  "        static HAS_PENDING: Cell<bool> = const { Cell::new(false) };\n" <>
  "        static PENDING: RefCell<Option<Arc<dyn Any + Send + Sync>>> = const { RefCell::new(None) };\n" <>
  "    }\n" <>
  "    #[inline(always)]\n" <>
  "    pub fn is_active() -> bool { DEPTH.with(|d| d.get() > 0) }\n" <>
  "    #[inline(always)]\n" <>
  "    pub fn has_pending() -> bool { HAS_PENDING.with(|h| h.get()) }\n" <>
  "    #[inline(never)]\n" <>
  "    pub fn set_pending(payload: Arc<dyn Any + Send + Sync>) {\n" <>
  "        PENDING.with(|p| *p.borrow_mut() = Some(payload));\n" <>
  "        HAS_PENDING.with(|h| h.set(true));\n" <>
  "    }\n" <>
  "    #[inline(always)]\n" <>
  "    pub fn take_pending() -> Option<Arc<dyn Any + Send + Sync>> {\n" <>
  "        if !has_pending() { return None; }\n" <>
  "        HAS_PENDING.with(|h| h.set(false));\n" <>
  "        PENDING.with(|p| p.borrow_mut().take())\n" <>
  "    }\n" <>
  "    pub struct CatchGuard { prev: u32 }\n" <>
  "    impl CatchGuard {\n" <>
  "        #[inline(always)]\n" <>
  "        pub fn enter() -> Self {\n" <>
  "            let prev = DEPTH.with(|d| { let v = d.get(); d.set(v + 1); v });\n" <>
  "            Self { prev }\n" <>
  "        }\n" <>
  "    }\n" <>
  "    impl Drop for CatchGuard {\n" <>
  "        #[inline(always)]\n" <>
  "        fn drop(&mut self) { DEPTH.with(|d| d.set(self.prev)); }\n" <>
  "    }\n" <>
  "    pub struct PureBoundaryGuard { prev: u32 }\n" <>
  "    impl PureBoundaryGuard {\n" <>
  "        #[inline(always)]\n" <>
  "        pub fn enter() -> Self {\n" <>
  "            let prev = DEPTH.with(|d| { let v = d.get(); d.set(0); v });\n" <>
  "            Self { prev }\n" <>
  "        }\n" <>
  "    }\n" <>
  "    impl Drop for PureBoundaryGuard {\n" <>
  "        #[inline(always)]\n" <>
  "        fn drop(&mut self) { DEPTH.with(|d| d.set(self.prev)); }\n" <>
  "    }\n" <>
  "}\n\n" <>
  runtimeHelpers <> ModuleValues.runtime <> RecordFields.runtime <> NativeArrays.runtime <>
  "    #[inline(always)]\n" <>
  "pub fn str_cu_length(s: &str) -> i64 {\n" <>
  "    if s.is_ascii() { return s.len() as i64; }\n" <>
  "    s.chars().count() as i64\n" <>
  "}\n" <>
  "    #[inline]\n" <>
  "pub fn str_cp_length(s: &str) -> i64 {\n" <>
  "    if s.is_ascii() { return s.len() as i64; }\n" <>
  "    let bytes = s.as_bytes();\n" <>
  "    let cu = s.chars().count();\n" <>
  "    let pairs = if bytes.len() >= 6 {\n" <>
  "        bytes.windows(6).filter(|w| w[0] == 0xEE && (w[1] & 0xF0) == 0x80 && w[3] == 0xEE && (w[4] & 0xF0) == 0x90).count()\n" <>
  "    } else { 0 };\n" <>
  "    (cu - pairs) as i64\n" <>
  "}\n" <>
  "    #[inline]\n" <>
  "pub fn str_cp_take_slice(count: i64, s: &str) -> &str {\n" <>
  "    if count <= 0 { return \"\"; }\n" <>
  "    let limit = count as usize;\n" <>
  "    let bytes = s.as_bytes();\n" <>
  "    let len = bytes.len();\n" <>
  "    if limit >= len { return s; }\n" <>
  "    let mut pos = 0usize;\n" <>
  "    let mut taken = 0usize;\n" <>
  "    while taken < limit && pos < len {\n" <>
  "        let b = bytes[pos];\n" <>
  "        if b < 0x80 {\n" <>
  "            pos += 1;\n" <>
  "        } else if b < 0xE0 {\n" <>
  "            pos += 2;\n" <>
  "        } else if b < 0xF0 {\n" <>
  "            if b == 0xEE && (bytes[pos + 1] & 0xF0) == 0x80 && pos + 5 < len && bytes[pos + 3] == 0xEE && (bytes[pos + 4] & 0xF0) == 0x90 {\n" <>
  "                pos += 6;\n" <>
  "            } else {\n" <>
  "                pos += 3;\n" <>
  "            }\n" <>
  "        } else {\n" <>
  "            pos += 4;\n" <>
  "        }\n" <>
  "        taken += 1;\n" <>
  "    }\n" <>
  "    &s[..pos]\n" <>
  "}\n" <>
  "    #[inline]\n" <>
  "pub fn str_cp_take_owned(count: i64, mut s: String) -> String {\n" <>
  "    let pos = str_cp_take_slice(count, s.as_str()).len();\n" <>
  "    s.truncate(pos);\n" <>
  "    s\n" <>
  "}\n" <>
  "#[cfg(not(target_arch = \"wasm32\"))]\n" <>
  "#[inline]\n" <>
  "pub fn purust_str_find_bytes(hay: &[u8], pat: &[u8]) -> Option<usize> {\n" <>
  "    unsafe extern \"C\" { fn memchr(s: *const u8, c: i32, n: usize) -> *const u8; }\n" <>
  "    let plen = pat.len();\n" <>
  "    if plen == 0 { return Some(0); }\n" <>
  "    if plen > hay.len() { return None; }\n" <>
  "    if plen == 1 {\n" <>
  "        let p = unsafe { memchr(hay.as_ptr(), pat[0] as i32, hay.len()) };\n" <>
  "        return if p.is_null() { None } else { Some(unsafe { p.offset_from(hay.as_ptr()) as usize }) };\n" <>
  "    }\n" <>
  "    let last = pat[plen - 1];\n" <>
  "    let first = pat[0];\n" <>
  "    let tail = &hay[plen - 1..];\n" <>
  "    let mut off = 0usize;\n" <>
  "    while off < tail.len() {\n" <>
  "        let p = unsafe { memchr(tail.as_ptr().add(off), last as i32, tail.len() - off) };\n" <>
  "        if p.is_null() { return None; }\n" <>
  "        let pos = unsafe { p.offset_from(tail.as_ptr()) as usize };\n" <>
  "        if hay[pos] == first && &hay[pos..pos + plen] == pat {\n" <>
  "            return Some(pos);\n" <>
  "        }\n" <>
  "        off = pos + 1;\n" <>
  "    }\n" <>
  "    None\n" <>
  "}\n" <>
  "#[cfg(target_arch = \"wasm32\")]\n" <>
  "#[inline]\n" <>
  "pub fn purust_str_find_bytes(hay: &[u8], pat: &[u8]) -> Option<usize> {\n" <>
  "    std::str::from_utf8(hay).ok()?.find(std::str::from_utf8(pat).ok()?)\n" <>
  "}\n" <>
  "#[inline]\n" <>
  "pub fn purust_str_index_of_opt(pat: &str, s: &str) -> Option<i64> {\n" <>
  "    let found = purust_str_find_bytes(s.as_bytes(), pat.as_bytes())?;\n" <>
  "    let prefix = &s[..found];\n" <>
  "    Some(if prefix.is_ascii() { found as i64 } else { prefix.chars().count() as i64 })\n" <>
  "}\n" <>
  "    #[inline(always)]\n" <>
  "pub fn int_add(a: i64, b: i64) -> i64 { (a.wrapping_add(b) as i32) as i64 }\n" <>
  "    #[inline(always)]\n" <>
  "pub fn int_sub(a: i64, b: i64) -> i64 { (a.wrapping_sub(b) as i32) as i64 }\n" <>
  "    #[inline(always)]\n" <>
  "pub fn int_negate(a: i64) -> i64 { (a as i32).wrapping_neg() as i64 }\n" <>
  "    #[inline(always)]\n" <>
  "pub fn int_mul(a: i64, b: i64) -> i64 {\n" <>
  "    if ((a.wrapping_add(1i64 << 25) | b.wrapping_add(1i64 << 25)) as u64) < (1u64 << 26) {\n" <>
  "        return (a.wrapping_mul(b) as i32) as i64;\n" <>
  "    }\n" <>
  "    int_mul_slow(a, b)\n" <>
  "}\n" <>
  "#[cold]\n" <>
  "#[inline(never)]\n" <>
  "fn int_mul_slow(a: i64, b: i64) -> i64 {\n" <>
  "    if (a as i32) as i64 == a && (b as i32) as i64 == b {\n" <>
  "        let p = a.wrapping_mul(b);\n" <>
  "        if (p.wrapping_add(1i64 << 53) as u64) <= (2u64 << 53) {\n" <>
  "            return (p as i32) as i64;\n" <>
  "        }\n" <>
  "    }\n" <>
  "    let f = (a as f64) * (b as f64);\n" <>
  "    let bits = f.to_bits();\n" <>
  "    let exp = (((bits >> 52) & 0x7ff) as i32) - 1023;\n" <>
  "    if !(0..84).contains(&exp) {\n" <>
  "        return 0;\n" <>
  "    }\n" <>
  "    let mant = (bits & ((1u64 << 52) - 1)) | (1u64 << 52);\n" <>
  "    let mut mag = if exp <= 52 {\n" <>
  "        (mant >> (52 - exp) as u32) as u32\n" <>
  "    } else {\n" <>
  "        (mant << (exp - 52) as u32) as u32\n" <>
  "    };\n" <>
  "    if (bits >> 63) != 0 {\n" <>
  "        mag = mag.wrapping_neg();\n" <>
  "    }\n" <>
  "    (mag as i32) as i64\n" <>
  "}\n" <>
  "    #[inline(always)]\n" <>
  "pub fn int_bit_not(a: i64) -> i64 { (!(a as i32)) as i64 }\n" <>
  "    #[inline(always)]\n" <>
  "pub fn int_bit_and(a: i64, b: i64) -> i64 { ((a as i32) & (b as i32)) as i64 }\n" <>
  "    #[inline(always)]\n" <>
  "pub fn int_bit_or(a: i64, b: i64) -> i64 { ((a as i32) | (b as i32)) as i64 }\n" <>
  "    #[inline(always)]\n" <>
  "pub fn int_bit_xor(a: i64, b: i64) -> i64 { ((a as i32) ^ (b as i32)) as i64 }\n" <>
  "    #[inline(always)]\n" <>
  "pub fn int_shl(a: i64, b: i64) -> i64 { ((a as i32).wrapping_shl((b as u32) & 31)) as i64 }\n" <>
  "    #[inline(always)]\n" <>
  "pub fn int_shr(a: i64, b: i64) -> i64 { ((a as i32).wrapping_shr((b as u32) & 31)) as i64 }\n" <>
  "    #[inline(always)]\n" <>
  "pub fn int_zshr(a: i64, b: i64) -> i64 { ((a as u32).wrapping_shr((b as u32) & 31)) as i32 as i64 }\n" <>
  "    #[inline(always)]\n" <>
  "pub fn mk_unit(_val: ()) -> UnknownType { Value::Unit }\n" <>
  "    #[inline(always)]\n" <>
  "pub fn mk_int(val: i64) -> UnknownType { Value::Int(val) }\n" <>
  "    #[inline(always)]\n" <>
  "pub fn mk_bool(val: bool) -> UnknownType { Value::Bool(val) }\n" <>
  "    #[inline(always)]\n" <>
  "pub fn mk_number(val: f64) -> UnknownType { Value::Number(val) }\n" <>
  "    #[inline]\n" <>
  "pub fn mk_string(val: &str) -> UnknownType { Value::String(val.to_string()) }\n" <>
  "    #[inline(always)]\n" <>
  "pub fn mk_char(val: char) -> UnknownType { Value::Char(val) }\n" <>
  "    #[inline(always)]\n" <>
  "pub fn mk_array(val: Vec<UnknownType>) -> UnknownType { Value::Array(std::rc::Rc::new(val)) }\n\n" <>
  "    #[inline(always)]\n" <>
  "pub fn mk_int_array(val: Vec<i64>) -> UnknownType { Value::IntArray(std::rc::Rc::new(val)) }\n\n" <>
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
  "#[inline]\npub fn purust_show_string_into(out: &mut String, s: &str) {\n" <>
  "    out.push('\"');\n" <>
  "    if s.bytes().all(|b| b >= 0x20 && b != b'\"' && b != b'\\\\' && b != 0x7f) {\n" <>
  "        out.push_str(s);\n" <>
  "        out.push('\"');\n" <>
  "        return;\n" <>
  "    }\n" <>
  "    let mut chars = s.chars().peekable();\n" <>
  "    while let Some(character) = chars.next() {\n" <>
  "        let code = purust_char_to_code_unit(character);\n" <>
  "        if character == '\"' || character == '\\\\' {\n" <>
  "            out.push('\\\\');\n" <>
  "            out.push(character);\n" <>
  "        } else if let Some(escape) = purust_show_escape_code(code) {\n" <>
  "            out.push_str(escape);\n" <>
  "        } else if code < 0x20 || code == 0x7f {\n" <>
  "            out.push('\\\\');\n" <>
  "            purust_show_int_into(out, code as i64);\n" <>
  "            if chars.peek().is_some_and(|next| next.is_ascii_digit()) {\n" <>
  "                out.push_str(\"\\\\&\");\n" <>
  "            }\n" <>
  "        } else {\n" <>
  "            out.push(character);\n" <>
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
  "#[inline]\npub fn purust_show_number_len(n: f64) -> i64 {\n" <>
  "    if n.is_nan() { return 3; }\n" <>
  "    if n == 0.0 { return 3; }\n" <>
  "    let sign_len = if n < 0.0 { 1i64 } else { 0i64 };\n" <>
  "    let abs_n = if n < 0.0 { -n } else { n };\n" <>
  "    if abs_n.is_infinite() { return sign_len + 8; }\n" <>
  "    if abs_n < 9_007_199_254_740_992.0 && abs_n.fract() == 0.0 {\n" <>
  "        return sign_len + purust_show_int_len(abs_n as i64) + 2;\n" <>
  "    }\n" <>
  "    if abs_n >= 1e-6 && abs_n < 1e8 {\n" <>
  "        let d = (abs_n * 1_000_000.0).round() as u64;\n" <>
  "        if d > 0 && (d as f64) / 1_000_000.0 == abs_n {\n" <>
  "            let int_part = d / 1_000_000;\n" <>
  "            let mut frac = d % 1_000_000;\n" <>
  "            if frac == 0 {\n" <>
  "                return sign_len + purust_show_int_len(int_part as i64) + 2;\n" <>
  "            }\n" <>
  "            let mut frac_digits = 6i64;\n" <>
  "            while frac % 10 == 0 { frac /= 10; frac_digits -= 1; }\n" <>
  "            return sign_len + purust_show_int_len(int_part as i64) + 1 + frac_digits;\n" <>
  "        }\n" <>
  "    }\n" <>
  "    let mut out = String::with_capacity(24);\n" <>
  "    purust_show_number_into(&mut out, abs_n);\n" <>
  "    sign_len + out.len() as i64\n" <>
  "}\n\n" <>
  "#[inline]\npub fn purust_decode_code_point_at(s: &str) -> Option<(i64, usize)> {\n" <>
  "    let bytes = s.as_bytes();\n" <>
  "    let b0 = *bytes.first()?;\n" <>
  "    if b0 < 0x80 { return Some((b0 as i64, 1)); }\n" <>
  "    let mut chars = s.chars();\n" <>
  "    let c1 = chars.next()?;\n" <>
  "    let len1 = c1.len_utf8();\n" <>
  "    let u1 = purust_char_to_code_unit(c1);\n" <>
  "    if (0xd800..=0xdbff).contains(&u1) {\n" <>
  "        if let Some(c2) = chars.next() {\n" <>
  "            let u2 = purust_char_to_code_unit(c2);\n" <>
  "            if (0xdc00..=0xdfff).contains(&u2) {\n" <>
  "                let cp = 0x10000 + (((u1 as i64) - 0xd800) << 10) + ((u2 as i64) - 0xdc00);\n" <>
  "                return Some((cp, len1 + c2.len_utf8()));\n" <>
  "            }\n" <>
  "        }\n" <>
  "    }\n" <>
  "    Some((u1 as i64, len1))\n" <>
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
