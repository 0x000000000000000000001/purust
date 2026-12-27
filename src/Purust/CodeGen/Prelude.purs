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
import Purust.CodeGen.Prelude.IntSlice (intSliceRuntimeSource)
import Purust.CodeGen.Prelude.Parallel (parallelRuntimeSource)
import Purust.CodeGen.Prelude.Primitives (primitivesRuntimeSource)
import Purust.CodeGen.Prelude.PursString (pursStringRuntimeSource)
import Purust.CodeGen.Prelude.StringCodePoints (stringCodePointsRuntimeSource)
import Purust.CodeGen.Prelude.Records (RecordNames, emitRecordSectionsFiltered)
import Purust.CodeGen.Prelude.Records (RecordNames) as RecordsReExport
import Purust.CodeGen.Prelude.FastExn (fastExnAndTailSource)
import Purust.CodeGen.Prelude.ValueImpl (valueCoreMethodsSource)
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
        "    #[inline]\n" <>
        "    pub fn invoke(&self, " <> callParams <> ") -> R {\n" <>
        "        match self {\n" <>
        "            Func" <> show arity <> "::Static(f) => f(" <> callArgNames <> "),\n" <>
        "            Func" <> show arity <> "::Shared(rc) => rc(" <> callArgNames <> "),\n" <>
        "        }\n" <>
        "    }\n" <>
        "    #[inline]\n" <>
        "    pub fn identity_addr(&self) -> usize {\n" <>
        "        match self {\n" <>
        "            Func" <> show arity <> "::Static(f) => *f as usize,\n" <>
        "            Func" <> show arity <> "::Shared(rc) => std::rc::Rc::as_ptr(rc) as *const () as usize,\n" <>
        "        }\n" <>
        "    }\n" <>
        "    #[inline]\n" <>
        "    pub fn try_unwrap_orig<F: Clone + 'static>(&self) -> Option<F> {\n" <>
        "        match self {\n" <>
        "            Func" <> show arity <> "::Shared(rc) => __purust_func_adapters::get_cloned::<F>(std::rc::Rc::as_ptr(rc) as *const () as usize),\n" <>
        "            Func" <> show arity <> "::Static(_) => None,\n" <>
        "        }\n" <>
        "    }\n" <>
        "    #[inline]\n" <>
        "    pub fn adapted<Orig: Clone + 'static, C: Fn(" <> args <> ") -> R + 'static>(orig: Orig, call: C) -> Self where " <> typeParamsWithBounds <> " {\n" <>
        "        let mut ptr_slot: usize = 0;\n" <>
        "        let rc_concrete = std::rc::Rc::new_cyclic(|w| {\n" <>
        "            let ptr = w.as_ptr() as *const () as usize;\n" <>
        "            ptr_slot = ptr;\n" <>
        "            let _guard = __purust_func_adapters::Guard(ptr);\n" <>
        "            move |" <> callParams <> "| -> R { let _ = &_guard; call(" <> callArgNames <> ") }\n" <>
        "        });\n" <>
        "        __purust_func_adapters::insert(ptr_slot, std::boxed::Box::new(orig));\n" <>
        "        let rc_dyn: std::rc::Rc<dyn Fn(" <> args <> ") -> R + 'static> = rc_concrete;\n" <>
        "        Func" <> show arity <> "::Shared(rc_dyn)\n" <>
        "    }\n" <>
        "}\n\n" <>
        "impl<" <> typeParamsWithBounds <> "> std::ops::Deref for Func" <> show arity <> "<" <> typeParamsWithRet <> "> {\n" <>
        "    type Target = dyn Fn(" <> args <> ") -> R;\n" <>
        "    #[inline]\n" <>
        "    fn deref(&self) -> &Self::Target {\n" <>
        "        match self {\n" <>
        "            Func" <> show arity <> "::Static(f) => f,\n" <>
        "            Func" <> show arity <> "::Shared(rc) => rc.as_ref(),\n" <>
        "        }\n" <>
        "    }\n" <>
        "}\n\n" <>
        "impl<" <> typeParamsWithRet <> "> PurustFreeze for Func" <> show arity <> "<" <> typeParamsWithRet <> "> {}\n\n"
    ) (Array.range 1 maxNativeFunctionArity)
    funcVariants = Array.foldMap (\arity ->
      let typeParams = String.joinWith ", " (Array.replicate (arity + 1) "UnknownType")
      in "    Func" <> show arity <> "(Func" <> show arity <> "<" <> typeParams <> ">),\n"
    ) (Array.range 1 maxNativeFunctionArity)

    funcCloneArms = Array.foldMap (\arity ->
      "            Value::Func" <> show arity <> "(v) => Value::Func" <> show arity <> "(v.clone()),\n"
    ) (Array.range 1 maxNativeFunctionArity)

    funcIgnorePat = String.joinWith " | " (map (\arity -> "Value::Func" <> show arity <> "(_)") (Array.range 1 maxNativeFunctionArity))

    funcUnwraps = Array.foldMap emitFuncUnwrapForArity (Array.range 1 maxNativeFunctionArity)

  in
  "#![allow(warnings)]\n\n" <>
  "pub use perceus_ptr::PerceusPtr;\n" <>
  "pub use perceus_ptr::{LazyCell, LazyThunk, pause_phase_arena, resume_phase_arena};\n\n" <>
  "#[derive(Clone)]\npub enum Void {}\n\n" <>
  "pub trait PurustSharedOps: Sized {\n" <>
  "    type Inner: ?Sized;\n" <>
  "    fn purust_try_unwrap(self) -> Result<Self::Inner, Self> where Self::Inner: Sized;\n" <>
  "    fn purust_get_mut(&mut self) -> Option<&mut Self::Inner>;\n" <>
  "    fn purust_unwrap_or_clone(self) -> Self::Inner where Self::Inner: Sized + Clone;\n" <>
  "    fn purust_make_mut(&mut self) -> &mut Self::Inner where Self::Inner: Sized + Clone;\n" <>
  "    fn purust_strong_count(&self) -> usize;\n" <>
  "    fn purust_ptr_eq(a: &Self, b: &Self) -> bool;\n" <>
  "}\n" <>
  "impl<T: ?Sized> PurustSharedOps for std::sync::Arc<T> {\n" <>
  "    type Inner = T;\n" <>
  "    #[inline(always)] fn purust_try_unwrap(self) -> Result<T, Self> where T: Sized {\n" <>
  "        if std::sync::Arc::strong_count(&self) != 1 { return Err(self); }\n" <>
  "        std::sync::Arc::try_unwrap(self)\n" <>
  "    }\n" <>
  "    #[inline(always)] fn purust_get_mut(&mut self) -> Option<&mut T> {\n" <>
  "        if std::sync::Arc::strong_count(self) != 1 { return None; }\n" <>
  "        std::sync::Arc::get_mut(self)\n" <>
  "    }\n" <>
  "    #[inline(always)] fn purust_unwrap_or_clone(self) -> T where T: Sized + Clone {\n" <>
  "        if std::sync::Arc::strong_count(&self) != 1 { return (*self).clone(); }\n" <>
  "        std::sync::Arc::unwrap_or_clone(self)\n" <>
  "    }\n" <>
  "    #[inline(always)] fn purust_make_mut(&mut self) -> &mut T where T: Sized + Clone {\n" <>
  "        std::sync::Arc::make_mut(self)\n" <>
  "    }\n" <>
  "    #[inline(always)] fn purust_strong_count(&self) -> usize { std::sync::Arc::strong_count(self) }\n" <>
  "    #[inline(always)] fn purust_ptr_eq(a: &Self, b: &Self) -> bool { std::sync::Arc::ptr_eq(a, b) }\n" <>
  "}\n" <>
  "impl<T> PurustSharedOps for perceus_ptr::PerceusPtr<T> {\n" <>
  "    type Inner = T;\n" <>
  "    #[inline(always)] fn purust_try_unwrap(self) -> Result<T, Self> { perceus_ptr::PerceusPtr::try_unwrap(self) }\n" <>
  "    #[inline(always)] fn purust_get_mut(&mut self) -> Option<&mut T> { perceus_ptr::PerceusPtr::get_mut(self) }\n" <>
  "    #[inline(always)] fn purust_unwrap_or_clone(self) -> T where T: Clone { perceus_ptr::PerceusPtr::unwrap_or_clone(self) }\n" <>
  "    #[inline(always)] fn purust_make_mut(&mut self) -> &mut T where T: Clone { perceus_ptr::PerceusPtr::make_mut(self) }\n" <>
  "    #[inline(always)] fn purust_strong_count(&self) -> usize { perceus_ptr::PerceusPtr::strong_count(self) }\n" <>
  "    #[inline(always)] fn purust_ptr_eq(a: &Self, b: &Self) -> bool { perceus_ptr::PerceusPtr::ptr_eq(a, b) }\n" <>
  "}\n" <>
  "#[inline(always)]\npub fn arc_try_unwrap_fast<S: PurustSharedOps>(arc: S) -> Result<S::Inner, S> where S::Inner: Sized {\n" <>
  "    arc.purust_try_unwrap()\n" <>
  "}\n" <>
  "#[inline(always)]\npub fn arc_get_mut_fast<S: PurustSharedOps>(arc: &mut S) -> Option<&mut S::Inner> {\n" <>
  "    arc.purust_get_mut()\n" <>
  "}\n" <>
  "#[inline(always)]\npub fn arc_unwrap_or_clone_fast<S: PurustSharedOps>(arc: S) -> S::Inner where S::Inner: Sized + Clone {\n" <>
  "    arc.purust_unwrap_or_clone()\n" <>
  "}\n\n" <>
  pursStringRuntimeSource <>
  "pub struct TypedFuncBox {\n" <>
  "    pub dynamic: Value,\n" <>
  "    pub typed: Box<dyn std::any::Any>,\n" <>
  "}\n\n" <>
  "mod __purust_func_adapters {\n" <>
  "    use std::collections::HashMap;\n" <>
  "    // __PURUST_FUNC_ADAPTERS_STORAGE_BEGIN__\n" <>
  "    std::thread_local! {\n" <>
  "        static TABLE: std::cell::RefCell<HashMap<usize, std::boxed::Box<dyn std::any::Any>>> = std::cell::RefCell::new(HashMap::new());\n" <>
  "    }\n" <>
  "    #[inline]\n" <>
  "    pub fn insert(ptr: usize, orig: std::boxed::Box<dyn std::any::Any>) {\n" <>
  "        TABLE.with(|t| { t.borrow_mut().insert(ptr, orig); });\n" <>
  "    }\n" <>
  "    #[inline]\n" <>
  "    pub fn get_cloned<F: Clone + 'static>(ptr: usize) -> Option<F> {\n" <>
  "        TABLE.with(|t| {\n" <>
  "            let map = t.borrow();\n" <>
  "            if map.is_empty() { return None; }\n" <>
  "            map.get(&ptr).and_then(|b| b.downcast_ref::<F>()).cloned()\n" <>
  "        })\n" <>
  "    }\n" <>
  "    #[inline]\n" <>
  "    pub fn remove(ptr: usize) {\n" <>
  "        TABLE.with(|t| { let _ = t.borrow_mut().remove(&ptr); });\n" <>
  "    }\n" <>
  "    // __PURUST_FUNC_ADAPTERS_STORAGE_END__\n" <>
  "    pub struct Guard(pub usize);\n" <>
  "    impl Drop for Guard {\n" <>
  "        #[inline]\n" <>
  "        fn drop(&mut self) { remove(self.0); }\n" <>
  "    }\n" <>
  "}\n\n" <>
  "pub enum Value {\n" <>
  "    Unit,\n" <>
  "    Null,\n" <>
  "    Int(i64),\n" <>
  "    Number(f64),\n" <>
  "    Float32(f32),\n" <>
  "    Bool(bool),\n" <>
  "    Char(char),\n" <>
  "    EmptyArray,\n" <>
  inlineRecordVariants <>
  -- Group all Perceus-backed variants contiguously right after copy variants
  -- so `perceus_raw()` compiles to a single unsigned discriminant range check.
  "    FastPerceus(PurustPerceus),\n" <>
  "    Record(PurustRecord),\n" <>
  "    TypedFunc(perceus_ptr::PerceusPtr<TypedFuncBox>),\n" <>
  "    Thunk(perceus_ptr::PerceusPtr<Thunk>),\n" <>
  "    Record_a(perceus_ptr::PerceusPtr<Record_a>),\n" <>
  "    DynamicRecord(perceus_ptr::PerceusPtr<RecordFields>),\n" <>
  "    Array(perceus_ptr::PerceusPtr<Vec<UnknownType>>),\n" <>
  "    ByteArray(perceus_ptr::PerceusPtr<Vec<u8>>),\n" <>
  "    Int32Array(perceus_ptr::PerceusPtr<Vec<i32>>),\n" <>
  "    IntArray(perceus_ptr::PerceusPtr<Vec<i64>>),\n" <>
  "    NumberArray(perceus_ptr::PerceusPtr<Vec<f64>>),\n" <>
  "    Float32Array(perceus_ptr::PerceusPtr<Vec<f32>>),\n" <>
  "    FastClass(PurustShared),\n" <>
  "    ClassShared(std::rc::Rc<dyn std::any::Any>),\n" <>
  "    Class(std::rc::Rc<dyn std::any::Any>),\n" <>
  "    SharedString(PursString),\n" <>
  "    String(String),\n" <>
  funcVariants <>
  "    NativeRecord(std::rc::Rc<dyn NativeRecord>),\n" <>
  "    NativeArray(std::rc::Rc<NativeArrayOwner>),\n" <>
  "    NativeElement(std::rc::Rc<NativeArrayOwner>, usize),\n" <>
  "}\n" <>
  "#[cfg(target_pointer_width = \"64\")]\n" <>
  "const _: () = assert!(std::mem::size_of::<Value>() == 24);\n\n" <>
  "impl Clone for Value {\n" <>
  "    #[inline]\n" <>
  "    fn clone(&self) -> Self {\n" <>
  "        if self.is_copy_value() { return unsafe { std::ptr::read(self) }; }\n" <>
  "        if let Some(ptr) = self.perceus_raw() {\n" <>
  "            unsafe {\n" <>
  "                perceus_ptr::inc_raw_u32(ptr);\n" <>
  "                return std::ptr::read(self);\n" <>
  "            }\n" <>
  "        }\n" <>
  "        if let Value::SharedString(v) = self {\n" <>
  "            return Value::SharedString(v.clone());\n" <>
  "        }\n" <>
  "        if let Value::FastClass(v) = self {\n" <>
  "            return Value::FastClass(v.clone());\n" <>
  "        }\n" <>
  "        if let Value::ClassShared(v) = self {\n" <>
  "            return Value::ClassShared(std::rc::Rc::clone(v));\n" <>
  "        }\n" <>
  "        self.clone_slow()\n" <>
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
  "            Value::FastPerceus(p) => Some(p.as_raw_u8()),\n" <>
  "            Value::TypedFunc(p) => Some(p.as_raw_u8()),\n" <>
  "            Value::Thunk(p) => Some(p.as_raw_u8()),\n" <>
  "            Value::Record_a(p) => Some(p.as_raw_u8()),\n" <>
  "            Value::DynamicRecord(p) => Some(p.as_raw_u8()),\n" <>
  "            Value::Record(p) => Some(p.as_raw_u8()),\n" <>
  "            Value::Array(p) => Some(p.as_raw_u8()),\n" <>
  "            Value::ByteArray(p) => Some(p.as_raw_u8()),\n" <>
  "            Value::Int32Array(p) => Some(p.as_raw_u8()),\n" <>
  "            Value::IntArray(p) => Some(p.as_raw_u8()),\n" <>
  "            Value::NumberArray(p) => Some(p.as_raw_u8()),\n" <>
  "            Value::Float32Array(p) => Some(p.as_raw_u8()),\n" <>
  "            _ => None,\n" <>
  "        }\n" <>
  "    }\n" <>
  "    #[inline(always)]\n" <>
  "    pub fn drop_fast(self) {\n" <>
  "        if self.is_copy_value() {\n" <>
  "            std::mem::forget(self);\n" <>
  "            return;\n" <>
  "        }\n" <>
  "        if let Some(ptr) = self.perceus_raw() {\n" <>
  "            if unsafe { perceus_ptr::dec_shared_raw_u32(ptr) } {\n" <>
  "                std::mem::forget(self);\n" <>
  "                return;\n" <>
  "            }\n" <>
  "            self.drop_unique_perceus_slow();\n" <>
  "            return;\n" <>
  "        }\n" <>
  "        if let Value::SharedString(ref s) = self {\n" <>
  "            if !s.needs_drop() {\n" <>
  "                std::mem::forget(self);\n" <>
  "                return;\n" <>
  "            }\n" <>
  "        }\n" <>
  "        Self::drop_slow(self);\n" <>
  "    }\n" <>
  "    #[cold]\n" <>
  "    #[inline(never)]\n" <>
  "    fn drop_unique_perceus_slow(self) {\n" <>
  "        let this = std::mem::ManuallyDrop::new(self);\n" <>
  "        match &*this {\n" <>
  "            Value::FastPerceus(p) => unsafe { (p.vtable.drop_unique_raw)(p.as_raw_u8()); },\n" <>
  "            Value::Record(p) => unsafe { (p.vtable.drop_unique_rc)(p.as_raw_u8()); },\n" <>
  "            Value::TypedFunc(p) => unsafe { perceus_ptr::PerceusPtr::<TypedFuncBox>::drop_unique_raw(p.as_raw_u8()); },\n" <>
  "            Value::Thunk(p) => unsafe { perceus_ptr::PerceusPtr::<Thunk>::drop_unique_raw(p.as_raw_u8()); },\n" <>
  "            Value::Record_a(p) => unsafe { perceus_ptr::PerceusPtr::<Record_a>::drop_unique_raw(p.as_raw_u8()); },\n" <>
  "            Value::DynamicRecord(p) => unsafe { perceus_ptr::PerceusPtr::<RecordFields>::drop_unique_raw(p.as_raw_u8()); },\n" <>
  "            Value::Array(p) => unsafe { perceus_ptr::PerceusPtr::<Vec<UnknownType>>::drop_unique_raw(p.as_raw_u8()); },\n" <>
  "            Value::ByteArray(p) => unsafe { perceus_ptr::PerceusPtr::<Vec<u8>>::drop_unique_raw(p.as_raw_u8()); },\n" <>
  "            Value::Int32Array(p) => unsafe { perceus_ptr::PerceusPtr::<Vec<i32>>::drop_unique_raw(p.as_raw_u8()); },\n" <>
  "            Value::IntArray(p) => unsafe { perceus_ptr::PerceusPtr::<Vec<i64>>::drop_unique_raw(p.as_raw_u8()); },\n" <>
  "            Value::NumberArray(p) => unsafe { perceus_ptr::PerceusPtr::<Vec<f64>>::drop_unique_raw(p.as_raw_u8()); },\n" <>
  "            Value::Float32Array(p) => unsafe { perceus_ptr::PerceusPtr::<Vec<f32>>::drop_unique_raw(p.as_raw_u8()); },\n" <>
  "            _ => unreachable!(),\n" <>
  "        }\n" <>
  "    }\n" <>
  "    #[inline(never)]\n" <>
  "    fn drop_slow(self) {\n" <>
  "        drop(self);\n" <>
  "    }\n" <>
  "    #[inline]\n" <>
  "    pub fn typed_ptr_identity(&self) -> Option<(u8, usize)> {\n" <>
  "        match self.resolve() {\n" <>
  "            " <> inlineCopyPat <> "\n" <>
  "            | Value::String(_) | Value::SharedString(_) | Value::Thunk(_)\n" <>
  "            | " <> funcIgnorePat <> " | Value::TypedFunc(_)\n" <>
  "            | Value::NativeElement(_, _) => None,\n" <>
  "            Value::FastPerceus(v) => Some((3, v.as_ptr() as usize)),\n" <>
  "            Value::FastClass(v) => Some((3, v.as_ptr() as usize)),\n" <>
  "            Value::ClassShared(v) => Some((3, std::rc::Rc::as_ptr(v) as *const () as usize)),\n" <>
  "            Value::Class(v) => Some((0, std::rc::Rc::as_ptr(v) as *const () as usize)),\n" <>
  "            Value::Array(v) => Some((1, v.as_identity_ptr())),\n" <>
  "            Value::ByteArray(v) => Some((11, v.as_identity_ptr())),\n" <>
  "            Value::IntArray(v) => Some((2, v.as_identity_ptr())),\n" <>
  "            Value::Int32Array(v) => Some((4, v.as_identity_ptr())),\n" <>
  "            Value::NumberArray(v) => Some((5, v.as_identity_ptr())),\n" <>
  "            Value::Float32Array(v) => Some((10, v.as_identity_ptr())),\n" <>
  "            Value::NativeArray(v) => Some((6, std::rc::Rc::as_ptr(v) as usize)),\n" <>
  "            Value::NativeRecord(v) => Some((7, std::rc::Rc::as_ptr(v) as *const () as usize)),\n" <>
  "            Value::Record_a(p) => Some((8, p.as_identity_ptr())),\n" <>
  "            Value::DynamicRecord(p) => Some((8, p.as_identity_ptr())),\n" <>
  "            Value::Record(p) => Some((9, p.identity_ptr())),\n" <>
  "        }\n" <>
  "    }\n" <>
  "    #[inline]\n" <>
  "    pub fn ptr_identity(&self) -> Option<usize> {\n" <>
  "        self.typed_ptr_identity().map(|(_, ptr)| ptr)\n" <>
  "    }\n" <>
  "    #[inline]\n" <>
  "    pub fn same_identity(&self, other: &Self) -> bool {\n" <>
  "        let a = self.resolve();\n" <>
  "        let b = other.resolve();\n" <>
  "        if let (Some(sa), Some(sb)) = (a.as_str(), b.as_str()) {\n" <>
  "            return sa == sb;\n" <>
  "        }\n" <>
  "        match (a, b) {\n" <>
  "            (Value::Unit, Value::Unit) | (Value::Null, Value::Null) | (Value::EmptyArray, Value::EmptyArray) => true,\n" <>
  "            (Value::Int(x), Value::Int(y)) => x == y,\n" <>
  "            (Value::Number(x), Value::Number(y)) => x.to_bits() == y.to_bits() || (x.is_nan() && y.is_nan()),\n" <>
  "            (Value::Float32(x), Value::Float32(y)) => x.to_bits() == y.to_bits() || (x.is_nan() && y.is_nan()),\n" <>
  "            (Value::Bool(x), Value::Bool(y)) => x == y,\n" <>
  "            (Value::Char(x), Value::Char(y)) => x == y,\n" <>
  "            _ => match (a.typed_ptr_identity(), b.typed_ptr_identity()) {\n" <>
  "                (Some(pa), Some(pb)) => pa == pb,\n" <>
  "                _ => false,\n" <>
  "            },\n" <>
  "        }\n" <>
  "    }\n" <>
  "    #[inline(never)]\n" <>
  "    fn clone_slow(&self) -> Self {\n" <>
  "        match self {\n" <>
  "            Value::FastClass(v) => Value::FastClass(v.clone()),\n" <>
  "            Value::ClassShared(v) => Value::ClassShared(std::rc::Rc::clone(v)),\n" <>
  "            Value::Class(v) => Value::Class(std::rc::Rc::clone(v)),\n" <>
  "            Value::String(v) => Value::String(v.clone()),\n" <>
  funcCloneArms <>
  "            Value::NativeRecord(v) => Value::NativeRecord(std::rc::Rc::clone(v)),\n" <>
  "            Value::NativeArray(v) => Value::NativeArray(std::rc::Rc::clone(v)),\n" <>
  "            Value::NativeElement(v, idx) => Value::NativeElement(std::rc::Rc::clone(v), *idx),\n" <>
  "            Value::Thunk(v) => Value::Thunk(v.clone()),\n" <>
  "            Value::Record_a(v) => Value::Record_a(v.clone()),\n" <>
  "            Value::DynamicRecord(v) => Value::DynamicRecord(v.clone()),\n" <>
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
  intSliceRuntimeSource <>
  stringCodePointsRuntimeSource <>
  thunkAndRecordASource <>
  recordStructs <>
  "\n\n" <>
  funcWrappers <>
  typedTraversalsSource <>
  parallelRuntimeSource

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
  in "    #[inline]\n" <>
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
     "    #[inline]\n" <>
     "    pub fn unwrap_func" <> show arity <> "(&self) -> Func" <> show arity <> "<" <> typeParams <> "> {\n" <>
     "        if let Value::Func" <> show arity <> "(v) = self { v.clone() } else { self.unwrap_func" <> show arity <> "_slow() }\n" <>
     "    }\n" <>
     "    #[cold]\n" <>
     "    #[inline(never)]\n" <>
     "    pub fn unwrap_func" <> show arity <> "_slow(&self) -> Func" <> show arity <> "<" <> typeParams <> "> {\n" <>
     "        let value = match self.resolve() { Value::TypedFunc(b) => b.dynamic.resolve(), other => other };\n" <>
     unwrapSlowBody <>
     "    }\n"
