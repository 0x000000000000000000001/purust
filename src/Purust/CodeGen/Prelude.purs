-- | Generates the per-workspace `purust_core` crate (`Value`, `FuncN`, record carriers).
module Purust.CodeGen.Prelude
  ( module RecordsReExport
  , codegenPrelude
  , codegenPreludeWithLayouts
  , codegenPreludeWithLayoutsAndUsage
  , maxNativeFunctionArity
  ) where

import Prelude
import Data.Array as Array
import Data.Map as Map
import Data.Maybe (Maybe(..))
import Data.String as String
import Purust.Analysis.RecordLayouts (TypedRecordLayouts)
import Purust.CodeGen.Effect.Traversals (reprItemsSource, typedTraversalsSource)
import Purust.CodeGen.Prelude.Arena (arenaRuntimeSource)
import Purust.CodeGen.Prelude.ArrayShow (arrayAndShowRuntimeSource, thunkAndRecordASource)
import Purust.CodeGen.Prelude.FfiRuntime (ffiRuntimeSource)
import Purust.CodeGen.Prelude.Primitives (primitivesRuntimeSource)
import Purust.CodeGen.Prelude.PursString (pursStringRuntimeSource)
import Purust.CodeGen.Prelude.Records (RecordNames, emitRecordSectionsFiltered)
import Purust.CodeGen.Prelude.Records (RecordNames) as RecordsReExport
import Purust.CodeGen.Prelude.ValueImpl (fastExnAndTailSource, valueCoreMethodsSource)
import Purust.ModuleValues as ModuleValues
import Purust.NativeArrays as NativeArrays
import Purust.RecordFields as RecordFields
import Purust.Threading (CoreUsageFilter)
import Purust.Utf16 (runtimeHelpers)

-- Keep the Value variants and generated function signatures in agreement.
-- Includes the twelve arguments in the observed VariantF traversal path.
maxNativeFunctionArity :: Int
maxNativeFunctionArity = 12

codegenPrelude :: RecordNames -> Array String -> String
codegenPrelude recordNames shapes = codegenPreludeWithLayouts recordNames Map.empty shapes

codegenPreludeWithLayouts :: RecordNames -> TypedRecordLayouts -> Array String -> String
codegenPreludeWithLayouts = codegenPreludeWithLayoutsAndUsage Nothing

codegenPreludeWithLayoutsAndUsage :: Maybe CoreUsageFilter -> RecordNames -> TypedRecordLayouts -> Array String -> String
codegenPreludeWithLayoutsAndUsage mbUsage recordNames typedLayouts shapes =
  let
    { recordStructs
    , inlineRecordVariants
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
    } = emitRecordSectionsFiltered mbUsage recordNames typedLayouts shapes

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
    ) (Array.range 5 maxNativeFunctionArity)

    funcUnwraps = Array.foldMap emitFuncUnwrapForArity (Array.range 1 maxNativeFunctionArity)

  in
  "#![allow(warnings)]\n\n" <>
  "use perceus_ptr::PerceusPtr;\n" <>
  "pub use perceus_ptr::{LazyCell, LazyThunk};\n\n" <>
  "#[derive(Clone)]\npub enum Void {}\n\n" <>
  pursStringRuntimeSource <>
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
  inlineRecordVariants <>
  -- An Arc/Rc-owned payload (a native ADT or class dictionary) is erased
  -- unsized. Boxing keeps the existing allocation instead of nesting a second
  -- Rc around the owner; unwrapping hands the owner back with one refcount.
  "    FastClass(PurustShared),\n" <>
  "    ClassShared(std::rc::Rc<dyn std::any::Any>),\n" <>
  "    Class(std::rc::Rc<dyn std::any::Any>),\n" <>
  "    Array(std::rc::Rc<Vec<UnknownType>>),\n" <>
  "    Int32Array(std::rc::Rc<Vec<i32>>),\n" <>
  "    IntArray(std::rc::Rc<Vec<i64>>),\n" <>
  "    NumberArray(std::rc::Rc<Vec<f64>>),\n" <>
  "    SharedString(PursString),\n" <>
  "    String(String),\n" <>
  funcVariants <>
  "    TypedFunc(std::rc::Rc<TypedFuncBox>),\n" <>
  "    NativeRecord(std::rc::Rc<dyn NativeRecord>),\n" <>
  "    NativeArray(std::rc::Rc<NativeArrayOwner>),\n" <>
  "    NativeElement(std::rc::Rc<NativeArrayOwner>, usize),\n" <>
  "    Thunk(perceus_ptr::PerceusPtr<Thunk>),\n" <>
  "    Record_a(perceus_ptr::PerceusPtr<Record_a>),\n" <>
  "    DynamicRecord(perceus_ptr::PerceusPtr<RecordFields>),\n" <>
  boxedRecordVariants <>
  "}\n" <>
  "#[cfg(target_pointer_width = \"64\")]\n" <>
  "const _: () = assert!(std::mem::size_of::<Value>() == 24);\n\n" <>
  "impl Clone for Value {\n" <>
  "    #[inline(always)]\n" <>
  "    fn clone(&self) -> Self {\n" <>
  "        if self.is_copy_value() { return unsafe { std::ptr::read(self) }; }\n" <>
  "        if perceus_ptr::INLINE_PERCEUS_U32 {\n" <>
  "            if let Some(ptr) = self.perceus_raw() {\n" <>
  "                unsafe {\n" <>
  "                    perceus_ptr::inc_raw_u32(ptr);\n" <>
  "                    return std::ptr::read(self);\n" <>
  "                }\n" <>
  "            }\n" <>
  "        }\n" <>
  "        match self {\n" <>
  "            Value::FastClass(v) => Value::FastClass(v.clone()),\n" <>
  "            Value::ClassShared(v) => Value::ClassShared(std::rc::Rc::clone(v)),\n" <>
  "            Value::Class(v) => Value::Class(std::rc::Rc::clone(v)),\n" <>
  "            Value::Array(v) => Value::Array(std::rc::Rc::clone(v)),\n" <>
  "            Value::Int32Array(v) => Value::Int32Array(std::rc::Rc::clone(v)),\n" <>
  "            Value::IntArray(v) => Value::IntArray(std::rc::Rc::clone(v)),\n" <>
  "            Value::NumberArray(v) => Value::NumberArray(std::rc::Rc::clone(v)),\n" <>
  "            Value::SharedString(v) => Value::SharedString(v.clone()),\n" <>
  "            Value::Func1(v) => Value::Func1(v.clone()),\n" <>
  "            Value::Func2(v) => Value::Func2(v.clone()),\n" <>
  "            Value::Func3(v) => Value::Func3(v.clone()),\n" <>
  "            Value::Func4(v) => Value::Func4(v.clone()),\n" <>
  "            Value::TypedFunc(v) => Value::TypedFunc(std::rc::Rc::clone(v)),\n" <>
  "            _ => self.clone_slow(),\n" <>
  "        }\n" <>
  "    }\n" <>
  "}\n\n" <>
  "impl Value {\n" <>
  "    #[inline(always)]\n" <>
  "    pub fn is_copy_value(&self) -> bool {\n" <>
  "        matches!(self, " <> inlineCopyPat <> ")\n" <>
  "    }\n" <>
  "    #[inline(always)]\n" <>
  "    fn perceus_raw(&self) -> Option<*mut u8> {\n" <>
  "        match self {\n" <>
  "            Value::Thunk(p) => Some(p.as_raw_u8()),\n" <>
  "            Value::Record_a(p) => Some(p.as_raw_u8()),\n" <>
  "            Value::DynamicRecord(p) => Some(p.as_raw_u8()),\n" <>
  recordPerceusRawArms <>
  "            _ => None,\n" <>
  "        }\n" <>
  "    }\n" <>
  "    #[inline]\n" <>
  "    pub fn ptr_identity(&self) -> Option<usize> {\n" <>
  "        match self.resolve() {\n" <>
  "            Value::FastClass(v) => Some(v.as_ptr() as usize),\n" <>
  "            Value::ClassShared(v) => Some(std::rc::Rc::as_ptr(v) as *const () as usize),\n" <>
  "            Value::Class(v) => Some(std::rc::Rc::as_ptr(v) as *const () as usize),\n" <>
  "            Value::Array(v) => Some(std::rc::Rc::as_ptr(v) as usize),\n" <>
  "            Value::Int32Array(v) => Some(std::rc::Rc::as_ptr(v) as usize),\n" <>
  "            Value::IntArray(v) => Some(std::rc::Rc::as_ptr(v) as usize),\n" <>
  "            Value::NumberArray(v) => Some(std::rc::Rc::as_ptr(v) as usize),\n" <>
  "            Value::Record_a(p) => Some(p.as_identity_ptr()),\n" <>
  "            Value::DynamicRecord(p) => Some(p.as_identity_ptr()),\n" <>
  recordIdentityArms <>
  "            _ => None,\n" <>
  "        }\n" <>
  "    }\n" <>
  "    #[inline(never)]\n" <>
  "    fn clone_slow(&self) -> Self {\n" <>
  "        match self {\n" <>
  "            Value::String(v) => Value::String(v.clone()),\n" <>
  funcCloneArms <>
  "            Value::NativeRecord(v) => Value::NativeRecord(std::rc::Rc::clone(v)),\n" <>
  "            Value::NativeArray(v) => Value::NativeArray(std::rc::Rc::clone(v)),\n" <>
  "            Value::NativeElement(v, idx) => Value::NativeElement(std::rc::Rc::clone(v), *idx),\n" <>
  "            Value::Thunk(v) => Value::Thunk(v.clone()),\n" <>
  "            Value::Record_a(v) => Value::Record_a(v.clone()),\n" <>
  "            Value::DynamicRecord(v) => Value::DynamicRecord(v.clone()),\n" <>
  recordCloneArms <>
  "            _ => unreachable!(),\n" <>
  "        }\n" <>
  "    }\n" <>
  valueCoreMethodsSource funcUnwraps <>
  getMethods <>
  dynamicGetMethod <>
  dynamicBorrowMethod <>
  dynamicSetMethod <>
  recordEntriesMethod <>
  borrowMethods <>
  materializeMethods <>
  setMethods <>
  "}\n\n" <>
  fastExnAndTailSource <>
  runtimeHelpers <> ModuleValues.runtime <> RecordFields.runtime <> NativeArrays.runtime <> ffiRuntimeSource <>
  primitivesRuntimeSource <>
  arenaRuntimeSource <>
  arrayAndShowRuntimeSource <>
  reprItemsSource <>
  thunkAndRecordASource <>
  recordStructs <>
  "\n\n" <>
  funcWrappers <>
  typedTraversalsSource

emitFuncUnwrapForArity :: Int -> String
emitFuncUnwrapForArity arity =
  let typeParams = String.joinWith ", " (Array.replicate (arity + 1) "UnknownType")
      callParams = String.joinWith ", " (map (\i -> "a" <> show i <> ": UnknownType") (Array.range 1 arity))
      callArgNames = String.joinWith ", " (map (\i -> "a" <> show i) (Array.range 1 arity))
      unwrapSlowBody =
        if arity == 1 then
          "        if let Value::Func1(v) = value { v.clone() } else if let Value::Record_a(v) = value { v.call.clone().unwrap() } " <>
          String.joinWith " " (map (\a -> "else if let Value::Func" <> show a <> "(v) = value { let f = v.clone(); Func1::Shared(std::rc::Rc::new(move |a0: UnknownType| -> UnknownType { crate::Value::Func" <> show (a - 1) <> "(Func" <> show (a - 1) <> "::Shared(std::rc::Rc::new({ let f2 = f.clone(); move |" <> String.joinWith ", " (map (\i -> "mut a" <> show i <> ": UnknownType") (Array.range 1 (a - 1))) <> "| -> UnknownType { f2.invoke(a0.clone(), " <> String.joinWith ", " (map (\i -> "a" <> show i) (Array.range 1 (a - 1))) <> ") } }))) })) }") (Array.range 2 maxNativeFunctionArity)) <>
          " else { panic!(\"Expected Func1\"); }\n"
        else
          let argsDecl = String.joinWith ", " (Array.mapWithIndex (\i _ -> "mut a" <> show i <> ": UnknownType") (Array.replicate arity unit))
              underSaturatedArms = String.joinWith " " (map (\a ->
                let initialCall = "f.invoke(" <> String.joinWith ", " (map (\i -> "a" <> show i) (Array.range 0 (a - 1))) <> ")"
                    chained = Array.foldl (\acc i -> acc <> ".call_func1(a" <> show i <> ")") initialCall (Array.range a (arity - 1))
                in "else if let Value::Func" <> show a <> "(v) = value { let f = v.clone(); Func" <> show arity <> "::Shared(std::rc::Rc::new(move |" <> argsDecl <> "| -> UnknownType { " <> chained <> " })) }"
              ) (Array.range 1 (arity - 1)))
              overSaturatedArms =
                if arity >= maxNativeFunctionArity then ""
                else String.joinWith " " (map (\a ->
                  let rem = a - arity
                      outerClones = String.joinWith " " (map (\i -> "let c" <> show i <> " = a" <> show i <> ";") (Array.range 0 (arity - 1)))
                      remDecls = String.joinWith ", " (map (\i -> "mut a" <> show i <> ": UnknownType") (Array.range arity (a - 1)))
                      allCalls = String.joinWith ", " (map (\i -> if i < arity then "c" <> show i <> ".clone()" else "a" <> show i) (Array.range 0 (a - 1)))
                  in "else if let Value::Func" <> show a <> "(v) = value { let f = v.clone(); Func" <> show arity <> "::Shared(std::rc::Rc::new(move |" <> argsDecl <> "| -> UnknownType { " <> outerClones <> " crate::Value::Func" <> show rem <> "(Func" <> show rem <> "::Shared(std::rc::Rc::new({ let f2 = f.clone(); move |" <> remDecls <> "| -> UnknownType { f2.invoke(" <> allCalls <> ") } }))) })) }"
                ) (Array.range (arity + 1) maxNativeFunctionArity))
          in "        if let Value::Func" <> show arity <> "(v) = value { v.clone() } " <> underSaturatedArms <> (if overSaturatedArms /= "" then " " <> overSaturatedArms else "") <> " else { panic!(\"Expected Func" <> show arity <> " or compatible function - got something else\"); }\n"
      callSlowBody =
        if arity == 1 then
          "        let value = match self.resolve() { Value::TypedFunc(b) => b.dynamic.resolve(), other => other };\n" <>
          "        if let Value::Func1(v) = value { v.invoke(a1) } else if let Value::Record_a(v) = value { v.call.as_ref().unwrap().invoke(a1) } " <>
          String.joinWith " " (map (\a -> "else if let Value::Func" <> show a <> "(v) = value { let f = v.clone(); crate::Value::Func" <> show (a - 1) <> "(Func" <> show (a - 1) <> "::Shared(std::rc::Rc::new(move |" <> String.joinWith ", " (map (\i -> "mut r" <> show i <> ": UnknownType") (Array.range 1 (a - 1))) <> "| -> UnknownType { f.invoke(a1.clone(), " <> String.joinWith ", " (map (\i -> "r" <> show i) (Array.range 1 (a - 1))) <> ") }))) }") (Array.range 2 maxNativeFunctionArity)) <>
          " else { panic!(\"Expected Func1\"); }\n"
        else
          let underCallArms = String.joinWith " " (map (\a ->
                let rem = arity - a
                    firstArgs = String.joinWith ", " (map (\i -> "a" <> show i) (Array.range 1 a))
                    restArgs = String.joinWith ", " (map (\i -> "a" <> show i) (Array.range (a + 1) arity))
                in "else if let Value::Func" <> show a <> "(v) = value { v.invoke(" <> firstArgs <> ").call_func" <> show rem <> "(" <> restArgs <> ") }"
              ) (Array.range 1 (arity - 1)))
              overCallArms =
                if arity >= maxNativeFunctionArity then ""
                else String.joinWith " " (map (\a ->
                  let rem = a - arity
                      remDecls = String.joinWith ", " (map (\i -> "mut r" <> show i <> ": UnknownType") (Array.range 1 rem))
                      allCalls = String.joinWith ", " (map (\i -> "a" <> show i <> ".clone()") (Array.range 1 arity) <> map (\i -> "r" <> show i) (Array.range 1 rem))
                  in "else if let Value::Func" <> show a <> "(v) = value { let f = v.clone(); crate::Value::Func" <> show rem <> "(Func" <> show rem <> "::Shared(std::rc::Rc::new(move |" <> remDecls <> "| -> UnknownType { f.invoke(" <> allCalls <> ") }))) }"
                ) (Array.range (arity + 1) maxNativeFunctionArity))
          in "        let value = match self.resolve() { Value::TypedFunc(b) => b.dynamic.resolve(), other => other };\n" <>
             "        if let Value::Func" <> show arity <> "(v) = value { v.invoke(" <> callArgNames <> ") } " <> underCallArms <> (if overCallArms /= "" then " " <> overCallArms else "") <> " else { panic!(\"Expected Func" <> show arity <> " or compatible function - got something else\"); }\n"
  in "    #[inline(always)]\n" <>
     "    pub fn call_func" <> show arity <> "(&self, " <> callParams <> ") -> UnknownType {\n" <>
     "        match self {\n" <>
     "            Value::Func" <> show arity <> "(Func" <> show arity <> "::Static(f)) => f(" <> callArgNames <> "),\n" <>
     "            Value::Func" <> show arity <> "(Func" <> show arity <> "::Shared(rc)) => rc(" <> callArgNames <> "),\n" <>
     "            Value::TypedFunc(b) => match &b.dynamic {\n" <>
     "                Value::Func" <> show arity <> "(Func" <> show arity <> "::Static(f)) => f(" <> callArgNames <> "),\n" <>
     "                Value::Func" <> show arity <> "(Func" <> show arity <> "::Shared(rc)) => rc(" <> callArgNames <> "),\n" <>
     "                _ => self.call_func" <> show arity <> "_slow(" <> callArgNames <> "),\n" <>
     "            },\n" <>
     "            _ => self.call_func" <> show arity <> "_slow(" <> callArgNames <> "),\n" <>
     "        }\n" <>
     "    }\n" <>
     "    #[cold]\n" <>
     "    #[inline(never)]\n" <>
     "    fn call_func" <> show arity <> "_slow(&self, " <> callParams <> ") -> UnknownType {\n" <>
     callSlowBody <>
     "    }\n" <>
     "    #[inline(always)]\n" <>
     "    pub fn unwrap_func" <> show arity <> "(&self) -> Func" <> show arity <> "<" <> typeParams <> "> {\n" <>
     "        if let Value::Func" <> show arity <> "(v) = self { v.clone() } else { self.unwrap_func" <> show arity <> "_slow() }\n" <>
     "    }\n" <>
     "    #[cold]\n" <>
     "    #[inline(never)]\n" <>
     "    pub fn unwrap_func" <> show arity <> "_slow(&self) -> Func" <> show arity <> "<" <> typeParams <> "> {\n" <>
     "        let value = match self.resolve() { Value::TypedFunc(b) => b.dynamic.resolve(), other => other };\n" <>
     unwrapSlowBody <>
     "    }\n"
