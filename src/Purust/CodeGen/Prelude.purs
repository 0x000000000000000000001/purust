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
          matchArms = Array.foldMap (\shape ->
             let structName = shapeToStructName shape
             in if Array.elem f (String.split (Pattern ",") shape) then
                  "            Value::" <> structName <> "(r) => r." <> field <> ".clone().unwrap(),\n"
                else ""
          ) validShapes
      in "    pub fn get_" <> sf <> "(&self) -> UnknownType {\n" <>
         "        match self.resolve() {\n" <> matchArms <>
         genericFieldArm f ("            Value::Record_a(r) => r.get_field(" <> show f <> ").cloned().unwrap(),\n") <>
          "            Value::DynamicRecord(r) => r.get(" <> show f <> ").cloned().expect(\"Missing record field\"),\n" <>
          "            Value::NativeRecord(r) => r.get(" <> show f <> ").expect(\"Missing record field\").into_owned(),\n" <>
          "            Value::NativeElement(r, index) => r.field(*index, " <> show f <> ").expect(\"Missing record field\").into_owned(),\n" <>
         "            _ => panic!(\"Expected record with field " <> sf <> "\"),\n" <>
         "        }\n" <>
         "    }\n"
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
    copyFields names = Array.foldMap (\f ->
      "                if let Some(value) = &r." <> recordNames.field f <>
      " { fields.insert(" <> show f <> ".to_owned(), value.clone()); }\n") names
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
      "        let mut fields = RecordFields::new();\n        match self.resolve() {\n" <>
      Array.foldMap (\shape -> "            Value::" <> shapeToStructName shape <>
        "(r) => {\n" <> copyFields (String.split (Pattern ",") shape) <> "            },\n") validShapes <>
      "            Value::Record_a(r) => { for (key, value) in &r.fields { fields.insert(key.clone(), value.clone()); } },\n" <>
       "            Value::DynamicRecord(r) => return Some((**r).clone()),\n" <>
       "            Value::NativeRecord(r) => return Some(r.fields()),\n" <>
       "            Value::NativeElement(r, index) => return r.record(*index).map(|record| record.fields()),\n" <>
      "            _ => return None,\n        }\n        Some(fields)\n    }\n"

    -- Keep the ordinary owned getters for escaping values. Scalar consumers
    -- can borrow a whole projection path and copy only its final primitive.
    borrowMethods = Array.foldMap (\f ->
      let sf = recordNames.method f
          field = recordNames.field f
          matchArms = Array.foldMap (\shape ->
             let structName = shapeToStructName shape
             in if Array.elem f (String.split (Pattern ",") shape) then
                  "            Value::" <> structName <> "(r) => r." <> field <> ".as_ref().unwrap(),\n"
                else ""
          ) validShapes
       in "    pub fn __purust_borrow_" <> sf <> "(&self) -> std::borrow::Cow<'_, UnknownType> {\n" <>
          "        std::borrow::Cow::Borrowed(match self.resolve() {\n" <> matchArms <>
          genericFieldArm f ("            Value::Record_a(r) => r.get_field(" <> show f <> ").unwrap(),\n") <>
          "            Value::DynamicRecord(r) => r.get(" <> show f <> ").expect(\"Missing record field\"),\n" <>
          "            Value::NativeRecord(r) => return r.get(" <> show f <> ").expect(\"Missing record field\"),\n" <>
          "            Value::NativeElement(r, index) => return r.field(*index, " <> show f <> ").expect(\"Missing record field\"),\n" <>
          "            _ => panic!(\"Expected record with field " <> sf <> "\"),\n" <>
          "        })\n" <>
         "    }\n"
    ) validUniqueFields

    setMethods = Array.foldMap (\f ->
      let sf = recordNames.method f
          field = recordNames.field f
          matchArms = Array.foldMap (\shape ->
             let structName = shapeToStructName shape
             in if Array.elem f (String.split (Pattern ",") shape) then
                  "            Value::" <> structName <> "(r) => {\n" <>
                  "                let mut mut_r = perceus_ptr::PerceusPtr::make_mut(r);\n" <>
                  "                mut_r." <> field <> " = Some(val);\n" <>
                  "            },\n"
                else ""
          ) validShapes
      in "    pub fn set_" <> sf <> "(&mut self, val: UnknownType) {\n" <>
         "        if matches!(self, Value::Thunk(_)) { *self = self.resolve().clone(); }\n" <>
         "        match self {\n" <> matchArms <>
         genericFieldArm f ("            Value::Record_a(r) => {\n" <>
         "                perceus_ptr::PerceusPtr::make_mut(r).set_field(" <> show f <> ", val);\n" <>
         "            },\n") <>
          "            Value::DynamicRecord(r) => { perceus_ptr::PerceusPtr::make_mut(r).insert(" <> show f <> ".to_owned(), val); },\n" <>
          "            Value::NativeRecord(_) | Value::NativeElement(_, _) => { *self = self.clone().__purust_set_field(" <> show f <> ", val); },\n" <>
         "            _ => panic!(\"Expected record with field " <> sf <> "\"),\n" <>
         "        }\n" <>
         "    }\n"
    ) validUniqueFields

    funcWrappers = Array.foldMap (\arity ->
      let
        typeParamsList = map (\i -> "T" <> show i) (Array.range 1 arity)
        typeParams = String.joinWith ", " typeParamsList
        typeParamsWithRet = typeParams <> ", R"
        typeParamsWithBounds = String.joinWith ", " (map (\p -> p <> ": 'static") (typeParamsList <> ["R"]))
        args = String.joinWith ", " typeParamsList
      in
        "#[derive(Clone)]\npub enum Func" <> show arity <> "<" <> typeParamsWithRet <> "> {\n" <>
        "    Static(fn(" <> args <> ") -> R),\n" <>
        "    Shared(std::rc::Rc<dyn Fn(" <> args <> ") -> R>),\n" <>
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
      in "    pub fn unwrap_func" <> show arity <> "(&self) -> Func" <> show arity <> "<" <> typeParams <> "> {\n" <>
         "        let value = self.resolve();\n" <>
         (if arity == 1 then
           "        if let Value::Func1(v) = value { v.clone() } else if let Value::Record_a(v) = value { v.call.clone().unwrap() } " <>
           String.joinWith " " (map (\a -> "else if let Value::Func" <> show a <> "(v) = value { let f = v.clone(); Func1::Shared(std::rc::Rc::new(move |a0: UnknownType| -> UnknownType { crate::Value::Func" <> show (a - 1) <> "(Func" <> show (a - 1) <> "::Shared(std::rc::Rc::new({ let f2 = f.clone(); move |" <> String.joinWith ", " (map (\i -> "mut a" <> show i <> ": UnknownType") (Array.range 1 (a - 1))) <> "| -> UnknownType { f2(a0.clone(), " <> String.joinWith ", " (map (\i -> "a" <> show i) (Array.range 1 (a - 1))) <> ") } }))) })) }") (Array.range 2 maxNativeFunctionArity)) <>
           " else { panic!(\"Expected Func1\"); }\n"
          else
           let argsDecl = String.joinWith ", " (Array.mapWithIndex (\i _ -> "mut a" <> show i <> ": UnknownType") (Array.replicate arity unit))
               bodyInner = Array.foldl (\acc i -> acc <> ".unwrap_func1()(a" <> show i <> ")") "f(a0)" (Array.range 1 (arity - 1))
           in "        if let Value::Func" <> show arity <> "(v) = value { v.clone() } else if let Value::Func1(v) = value { let f = v.clone(); Func" <> show arity <> "::Shared(std::rc::Rc::new(move |" <> argsDecl <> "| -> UnknownType { " <> bodyInner <> " })) } else { panic!(\"Expected Func" <> show arity <> " or Func1 (curried) - got something else\"); }\n"
         ) <>
         "    }\n"
    ) (Array.range 1 maxNativeFunctionArity)

  in
  "#![allow(warnings)]\n\n" <>
  "use perceus_ptr::PerceusPtr;\n\n" <>
  "#[derive(Clone)]\npub enum Void {}\n\n" <>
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
  "        if let Value::Int(v) = self.resolve() { *v } else { panic!(\"Expected Int\"); }\n" <>
  "    }\n" <>
  "    #[inline(always)]\n" <>
  "    pub fn unwrap_number(&self) -> f64 {\n" <>
  "        // Foreign numbers can originate from a native PureScript Int.\n" <>
  "        match self.resolve() { Value::Number(v) => *v, Value::Int(v) => *v as f64, _ => panic!(\"Expected Number\") }\n" <>
  "    }\n" <>
  "    #[inline(always)]\n" <>
  "    pub fn unwrap_bool(&self) -> bool {\n" <>
  "        if let Value::Bool(v) = self.resolve() { *v } else { panic!(\"Expected Bool\"); }\n" <>
  "    }\n" <>
  "    #[inline(always)]\n" <>
  "    pub fn unwrap_string(&self) -> String {\n" <>
  "        if let Value::String(v) = self.resolve() { v.clone() } else { panic!(\"Expected String\"); }\n" <>
  "    }\n" <>
  "    #[inline(always)]\n" <>
  "    pub fn unwrap_string_ref(&self) -> &str {\n" <>
  "        if let Value::String(v) = self.resolve() { v.as_str() } else { panic!(\"Expected String\"); }\n" <>
  "    }\n" <>
  "    #[inline(always)]\n" <>
  "    pub fn into_string(self) -> String {\n" <>
  "        match self { Value::String(v) => v, other => other.unwrap_string() }\n" <>
  "    }\n" <>
  "    pub fn unwrap_char(&self) -> char {\n" <>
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
  "    pub fn boxed_array_now(&self) -> Option<std::rc::Rc<Vec<UnknownType>>> {\n" <>
  "        match self { Value::Array(v) => Some(v.clone()), _ => None }\n" <>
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
  "    pub fn unwrap_class<T: 'static>(&self) -> &T {\n" <>
  "        match self.resolve() { Value::Class(v) => v.downcast_ref::<T>().unwrap(), Value::ClassShared(v) => v.downcast_ref::<T>().unwrap(), Value::NativeElement(v, index) => v.class(*index).downcast_ref::<T>().unwrap(), _ => panic!(\"Expected Class\") }\n" <>
  "    }\n" <>
  -- Return the owner stored by `ClassShared` without allocating a second Rc.
  -- Both legacy forms preserve their existing owner. T need not implement
  -- Clone: foreign handles can contain locks or other identity-bearing state.
  "    pub fn unwrap_class_shared<T: std::any::Any + 'static>(&self) -> std::rc::Rc<T> {\n" <>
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
  dynamicSetMethod <>
  recordEntriesMethod <>
  borrowMethods <>
  setMethods <>
  "}\n\n" <>
  "pub type UnknownType = Value;\n\n" <>
  runtimeHelpers <> ModuleValues.runtime <> RecordFields.runtime <> NativeArrays.runtime <>
  "    #[inline(always)]\n" <>
  "pub fn int_add(a: i64, b: i64) -> i64 { (a.wrapping_add(b) as i32) as i64 }\n" <>
  "    #[inline(always)]\n" <>
  "pub fn int_sub(a: i64, b: i64) -> i64 { (a.wrapping_sub(b) as i32) as i64 }\n" <>
  "    #[inline(always)]\n" <>
  "pub fn int_negate(a: i64) -> i64 { (a as i32).wrapping_neg() as i64 }\n" <>
  "    #[inline(always)]\n" <>
  "pub fn int_mul(a: i64, b: i64) -> i64 {\n" <>
  "    if ((a | b) as u64) < (1u64 << 26) {\n" <>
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
  "pub fn mk_unit(_val: ()) -> UnknownType { Value::Unit }\n" <>
  "    #[inline(always)]\n" <>
  "pub fn mk_int(val: i64) -> UnknownType { Value::Int(val) }\n" <>
  "    #[inline(always)]\n" <>
  "pub fn mk_bool(val: bool) -> UnknownType { Value::Bool(val) }\n" <>
  "    #[inline(always)]\n" <>
  "pub fn mk_number(val: f64) -> UnknownType { Value::Number(val) }\n" <>
  "pub fn mk_string(val: &str) -> UnknownType { Value::String(val.to_string()) }\n" <>
  "pub fn mk_char(val: char) -> UnknownType { Value::Char(val) }\n" <>
  "    #[inline(always)]\n" <>
  "pub fn mk_array(val: Vec<UnknownType>) -> UnknownType { Value::Array(std::rc::Rc::new(val)) }\n\n" <>
  "    #[inline(always)]\n" <>
  "pub fn mk_int_array(val: Vec<i64>) -> UnknownType { Value::IntArray(std::rc::Rc::new(val)) }\n\n" <>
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
