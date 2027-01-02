-- | Generates the per-workspace `purust_core` crate (`Value`, `FuncN`, record carriers).
module Purust.CodeGen.Prelude
  ( module RecordsReExport
  , codegenPrelude
  , codegenPreludeWithLayouts
  , codegenPreludeWithLayoutsAndUsage
  , codegenPreludeWithTypedLayoutsAndUsage
  , maxNativeFunctionArity
  ) where

import Prelude
import Data.Array as Array
import Data.Map (Map)
import Data.Maybe (Maybe(..))
import Data.String as String
import Purust.Analysis.RecordLayouts (RecordFieldKind, TypedRecordLayouts, emptyTypedRecordLayouts, fromCopyLayouts)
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
codegenPrelude recordNames shapes = codegenPreludeWithTypedLayoutsAndUsage Nothing recordNames emptyTypedRecordLayouts shapes

codegenPreludeWithLayouts :: RecordNames -> Map String (Map String RecordFieldKind) -> Array String -> String
codegenPreludeWithLayouts = codegenPreludeWithLayoutsAndUsage Nothing

codegenPreludeWithLayoutsAndUsage :: Maybe CoreUsageFilter -> RecordNames -> Map String (Map String RecordFieldKind) -> Array String -> String
codegenPreludeWithLayoutsAndUsage mbUsage recordNames copyLayouts =
  codegenPreludeWithTypedLayoutsAndUsage mbUsage recordNames (fromCopyLayouts copyLayouts)

codegenPreludeWithTypedLayoutsAndUsage :: Maybe CoreUsageFilter -> RecordNames -> TypedRecordLayouts -> Array String -> String
codegenPreludeWithTypedLayoutsAndUsage mbUsage recordNames typedLayouts shapes =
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

    funcWrappers =
      "#[repr(C)]\n" <>
      "struct AdaptedBaseVTable {\n" <>
      "    clone_raw: unsafe fn(*const u8),\n" <>
      "    drop_raw: unsafe fn(*mut u8),\n" <>
      "    orig_any: unsafe fn(*const u8) -> *const (dyn std::any::Any + 'static),\n" <>
      "}\n\n" <>
      "pub trait PurustFuncRaw: Clone + 'static {\n" <>
      "    fn as_static_raw(&self) -> Option<*const ()>;\n" <>
      "    unsafe fn from_static_raw(ptr: *const ()) -> Self;\n" <>
      "    fn into_raw_words(self) -> (*const (), *const ());\n" <>
      "    unsafe fn clone_raw_words(words: (*const (), *const ())) -> Self;\n" <>
      "    unsafe fn drop_raw_words(words: (*const (), *const ()));\n" <>
      "}\n\n" <>
      Array.foldMap (\arity ->
      let
        typeParamsList = map (\i -> "T" <> show i) (Array.range 1 arity)
        typeParams = String.joinWith ", " typeParamsList
        typeParamsWithRet = typeParams <> ", R"
        typeParamsWithBounds = String.joinWith ", " (map (\p -> p <> ": 'static") (typeParamsList <> ["R"]))
        args = String.joinWith ", " typeParamsList
        callParams = String.joinWith ", " (map (\i -> "a" <> show i <> ": T" <> show i) (Array.range 1 arity))
        callArgNames = String.joinWith ", " (map (\i -> "a" <> show i) (Array.range 1 arity))
        ar = show arity
      in
        "#[repr(C)]\n" <>
        "struct AdaptedVTable" <> ar <> "<" <> typeParamsWithRet <> "> {\n" <>
        "    base: AdaptedBaseVTable,\n" <>
        "    call: unsafe fn(*const u8, " <> args <> ") -> R,\n" <>
        "    as_fn: unsafe fn(*const u8) -> *const (dyn Fn(" <> args <> ") -> R + 'static),\n" <>
        "}\n\n" <>
        "#[repr(C)]\n" <>
        "struct AdaptedNode" <> ar <> "<" <> typeParamsWithRet <> ", Orig, C> {\n" <>
        "    vtable: *const AdaptedVTable" <> ar <> "<" <> typeParamsWithRet <> ">,\n" <>
        "    orig: Orig,\n" <>
        "    call: C,\n" <>
        "}\n\n" <>
        "#[repr(C)]\n" <>
        "union Func" <> ar <> "Repr<" <> typeParamsWithRet <> "> {\n" <>
        "    static_fn: (fn(" <> args <> ") -> R, *const ()),\n" <>
        "    adapted: (std::ptr::NonNull<u8>, *const ()),\n" <>
        "    shared: *const (dyn Fn(" <> args <> ") -> R /*__PURUST_FN_SS__*/),\n" <>
        "    words: (*const (), *const ()),\n" <>
        "}\n\n" <>
        "#[repr(C)]\n" <>
        "pub struct Func" <> ar <> "<" <> typeParamsWithRet <> "> {\n" <>
        "    repr: Func" <> ar <> "Repr<" <> typeParamsWithRet <> ">,\n" <>
        "    _marker: std::marker::PhantomData<fn(" <> args <> ") -> R>,\n" <>
        "}\n" <>
        "/*__PURUST_THREADED_ONLY_START__\n" <>
        "unsafe impl<" <> typeParamsWithRet <> "> Send for Func" <> ar <> "<" <> typeParamsWithRet <> "> {}\n" <>
        "unsafe impl<" <> typeParamsWithRet <> "> Sync for Func" <> ar <> "<" <> typeParamsWithRet <> "> {}\n" <>
        "__PURUST_THREADED_ONLY_END__*/\n\n" <>
        "impl<" <> typeParamsWithRet <> "> Func" <> ar <> "<" <> typeParamsWithRet <> "> {\n" <>
        "    #[allow(non_snake_case)]\n" <>
        "    #[inline(always)]\n" <>
        "    pub fn Static(f: fn(" <> args <> ") -> R) -> Self {\n" <>
        "        Self { repr: Func" <> ar <> "Repr { static_fn: (f, std::ptr::null()) }, _marker: std::marker::PhantomData }\n" <>
        "    }\n" <>
        "    #[allow(non_snake_case)]\n" <>
        "    #[inline(always)]\n" <>
        "    pub fn Shared(rc: std::rc::Rc<dyn Fn(" <> args <> ") -> R /*__PURUST_FN_SS__*/>) -> Self {\n" <>
        "        let raw: *const (dyn Fn(" <> args <> ") -> R /*__PURUST_FN_SS__*/) = std::rc::Rc::into_raw(rc);\n" <>
        "        let repr = Func" <> ar <> "Repr { shared: raw };\n" <>
        "        debug_assert!(unsafe { repr.words.1.addr() } > 1);\n" <>
        "        Self { repr, _marker: std::marker::PhantomData }\n" <>
        "    }\n" <>
        "    #[inline(always)]\n" <>
        "    fn tag(&self) -> usize { unsafe { self.repr.words.1.addr() } }\n" <>
        "    #[inline]\n" <>
        "    pub fn invoke(&self, " <> callParams <> ") -> R {\n" <>
        "        let t = self.tag();\n" <>
        "        if t == 0 {\n" <>
        "            (unsafe { self.repr.static_fn.0 })(" <> callArgNames <> ")\n" <>
        "        } else if t == 1 {\n" <>
        "            let p = unsafe { self.repr.adapted.0.as_ptr() };\n" <>
        "            let vt = unsafe { &**(p as *const *const AdaptedVTable" <> ar <> "<" <> typeParamsWithRet <> ">) };\n" <>
        "            unsafe { (vt.call)(p, " <> callArgNames <> ") }\n" <>
        "        } else {\n" <>
        "            let raw = unsafe { self.repr.shared };\n" <>
        "            unsafe { (&*raw)(" <> callArgNames <> ") }\n" <>
        "        }\n" <>
        "    }\n" <>
        "    #[inline]\n" <>
        "    pub fn try_unwrap_orig<F: Clone + 'static>(&self) -> Option<F> {\n" <>
        "        if self.tag() == 1 {\n" <>
        "            let p = unsafe { self.repr.adapted.0.as_ptr() };\n" <>
        "            let vt = unsafe { &**(p as *const *const AdaptedBaseVTable) };\n" <>
        "            let any_ref = unsafe { &*(vt.orig_any)(p) };\n" <>
        "            any_ref.downcast_ref::<F>().cloned()\n" <>
        "        } else {\n" <>
        "            None\n" <>
        "        }\n" <>
        "    }\n" <>
        "    #[inline]\n" <>
        "    pub fn adapted<Orig: Clone + 'static, C: Fn(" <> args <> ") -> R + 'static>(orig: Orig, call: C) -> Self where " <> typeParamsWithBounds <> " {\n" <>
        "        unsafe fn call_tramp<" <> typeParamsWithRet <> ", Orig, C: Fn(" <> args <> ") -> R>(p: *const u8, " <> callParams <> ") -> R {\n" <>
        "            let node = unsafe { &*(p as *const AdaptedNode" <> ar <> "<" <> typeParamsWithRet <> ", Orig, C>) };\n" <>
        "            (node.call)(" <> callArgNames <> ")\n" <>
        "        }\n" <>
        "        unsafe fn as_fn_tramp<" <> typeParamsWithRet <> ", Orig, C: Fn(" <> args <> ") -> R + 'static>(p: *const u8) -> *const (dyn Fn(" <> args <> ") -> R + 'static) {\n" <>
        "            let node = unsafe { &*(p as *const AdaptedNode" <> ar <> "<" <> typeParamsWithRet <> ", Orig, C>) };\n" <>
        "            &node.call as &(dyn Fn(" <> args <> ") -> R + 'static)\n" <>
        "        }\n" <>
        "        unsafe fn orig_tramp<" <> typeParamsWithRet <> ", Orig: Clone + 'static, C>(p: *const u8) -> *const (dyn std::any::Any + 'static) {\n" <>
        "            let node = unsafe { &*(p as *const AdaptedNode" <> ar <> "<" <> typeParamsWithRet <> ", Orig, C>) };\n" <>
        "            &node.orig as &(dyn std::any::Any + 'static)\n" <>
        "        }\n" <>
        "        unsafe fn clone_tramp<" <> typeParamsWithRet <> ", Orig, C>(p: *const u8) {\n" <>
        "            unsafe { std::rc::Rc::increment_strong_count(p as *const AdaptedNode" <> ar <> "<" <> typeParamsWithRet <> ", Orig, C>); }\n" <>
        "        }\n" <>
        "        unsafe fn drop_tramp<" <> typeParamsWithRet <> ", Orig, C>(p: *mut u8) {\n" <>
        "            unsafe { drop(std::rc::Rc::from_raw(p as *const AdaptedNode" <> ar <> "<" <> typeParamsWithRet <> ", Orig, C>)); }\n" <>
        "        }\n" <>
        "        let vt: *const AdaptedVTable" <> ar <> "<" <> typeParamsWithRet <> "> = &const {\n" <>
        "            AdaptedVTable" <> ar <> " {\n" <>
        "                base: AdaptedBaseVTable {\n" <>
        "                    clone_raw: clone_tramp::<" <> typeParamsWithRet <> ", Orig, C>,\n" <>
        "                    drop_raw: drop_tramp::<" <> typeParamsWithRet <> ", Orig, C>,\n" <>
        "                    orig_any: orig_tramp::<" <> typeParamsWithRet <> ", Orig, C>,\n" <>
        "                },\n" <>
        "                call: call_tramp::<" <> typeParamsWithRet <> ", Orig, C>,\n" <>
        "                as_fn: as_fn_tramp::<" <> typeParamsWithRet <> ", Orig, C>,\n" <>
        "            }\n" <>
        "        };\n" <>
        "        let raw = std::rc::Rc::into_raw(std::rc::Rc::new(AdaptedNode" <> ar <> " { vtable: vt, orig, call })) as *mut u8;\n" <>
        "        Self { repr: Func" <> ar <> "Repr { adapted: (unsafe { std::ptr::NonNull::new_unchecked(raw) }, std::ptr::without_provenance(1)) }, _marker: std::marker::PhantomData }\n" <>
        "    }\n" <>
        "    #[inline]\n" <>
        "    pub fn ptr_eq(&self, other: &Self) -> bool { unsafe { self.repr.words.0.addr() == other.repr.words.0.addr() && self.repr.words.1.addr() == other.repr.words.1.addr() } }\n" <>
        "    #[inline]\n" <>
        "    pub fn identity_addr(&self) -> usize { unsafe { self.repr.words.0.addr() } }\n" <>
        "}\n\n" <>
        "impl<" <> typeParamsWithRet <> "> Clone for Func" <> ar <> "<" <> typeParamsWithRet <> "> {\n" <>
        "    #[inline]\n" <>
        "    fn clone(&self) -> Self {\n" <>
        "        let t = self.tag();\n" <>
        "        if t == 0 {\n" <>
        "            Self { repr: Func" <> ar <> "Repr { static_fn: unsafe { self.repr.static_fn } }, _marker: std::marker::PhantomData }\n" <>
        "        } else if t == 1 {\n" <>
        "            let ad = unsafe { self.repr.adapted };\n" <>
        "            let vt = unsafe { &**(ad.0.as_ptr() as *const *const AdaptedBaseVTable) };\n" <>
        "            unsafe { (vt.clone_raw)(ad.0.as_ptr()); }\n" <>
        "            Self { repr: Func" <> ar <> "Repr { adapted: ad }, _marker: std::marker::PhantomData }\n" <>
        "        } else {\n" <>
        "            let raw = unsafe { self.repr.shared };\n" <>
        "            unsafe { std::rc::Rc::increment_strong_count(raw); }\n" <>
        "            Self { repr: Func" <> ar <> "Repr { shared: raw }, _marker: std::marker::PhantomData }\n" <>
        "        }\n" <>
        "    }\n" <>
        "}\n\n" <>
        "impl<" <> typeParamsWithRet <> "> Drop for Func" <> ar <> "<" <> typeParamsWithRet <> "> {\n" <>
        "    #[inline]\n" <>
        "    fn drop(&mut self) {\n" <>
        "        let t = self.tag();\n" <>
        "        if t == 0 { return; }\n" <>
        "        if t == 1 {\n" <>
        "            let p = unsafe { self.repr.adapted.0.as_ptr() };\n" <>
        "            let vt = unsafe { &**(p as *const *const AdaptedBaseVTable) };\n" <>
        "            unsafe { (vt.drop_raw)(p); }\n" <>
        "        } else {\n" <>
        "            let raw = unsafe { self.repr.shared };\n" <>
        "            unsafe { drop(std::rc::Rc::from_raw(raw)); }\n" <>
        "        }\n" <>
        "    }\n" <>
        "}\n\n" <>
        "impl<" <> typeParamsWithBounds <> "> std::ops::Deref for Func" <> ar <> "<" <> typeParamsWithRet <> "> {\n" <>
        "    type Target = dyn Fn(" <> args <> ") -> R + 'static;\n" <>
        "    #[inline]\n" <>
        "    fn deref(&self) -> &Self::Target {\n" <>
        "        let t = self.tag();\n" <>
        "        if t == 0 {\n" <>
        "            unsafe { &self.repr.static_fn.0 }\n" <>
        "        } else if t == 1 {\n" <>
        "            let p = unsafe { self.repr.adapted.0.as_ptr() };\n" <>
        "            let vt = unsafe { &**(p as *const *const AdaptedVTable" <> ar <> "<" <> typeParamsWithRet <> ">) };\n" <>
        "            unsafe { &*(vt.as_fn)(p) }\n" <>
        "        } else {\n" <>
        "            let raw = unsafe { self.repr.shared };\n" <>
        "            unsafe { &*raw }\n" <>
        "        }\n" <>
        "    }\n" <>
        "}\n\n" <>
        "impl<" <> typeParamsWithRet <> "> PurustFreeze for Func" <> ar <> "<" <> typeParamsWithRet <> "> {}\n" <>
        "impl<" <> typeParamsWithBounds <> "> PurustFuncRaw for Func" <> ar <> "<" <> typeParamsWithRet <> "> {\n" <>
        "    #[inline(always)] fn as_static_raw(&self) -> Option<*const ()> {\n" <>
        "        if self.tag() == 0 { Some(unsafe { self.repr.words.0 }) } else { None }\n" <>
        "    }\n" <>
        "    #[inline(always)] unsafe fn from_static_raw(ptr: *const ()) -> Self {\n" <>
        "        Self { repr: Func" <> ar <> "Repr { words: (ptr, std::ptr::null()) }, _marker: std::marker::PhantomData }\n" <>
        "    }\n" <>
        "    #[inline(always)] fn into_raw_words(self) -> (*const (), *const ()) {\n" <>
        "        let w = unsafe { self.repr.words };\n" <>
        "        std::mem::forget(self);\n" <>
        "        w\n" <>
        "    }\n" <>
        "    #[inline(always)] unsafe fn clone_raw_words(words: (*const (), *const ())) -> Self {\n" <>
        "        let tmp = std::mem::ManuallyDrop::new(Self { repr: Func" <> ar <> "Repr { words }, _marker: std::marker::PhantomData });\n" <>
        "        (*tmp).clone()\n" <>
        "    }\n" <>
        "    #[inline(always)] unsafe fn drop_raw_words(words: (*const (), *const ())) {\n" <>
        "        drop(Self { repr: Func" <> ar <> "Repr { words }, _marker: std::marker::PhantomData });\n" <>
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

    funcIgnorePat = String.joinWith " | " (map (\arity -> "Value::Func" <> show arity <> "(_)") (Array.range 1 maxNativeFunctionArity))

    funcUnwraps = Array.foldMap emitFuncUnwrapForArity (Array.range 1 maxNativeFunctionArity)

  in
  "#![allow(warnings)]\n\n" <>
  "extern crate alloc as __purust_alloc;\n" <>
  "/// Strictly thread-local reference-counted pointer (never rewritten to `Arc` in `--threaded` builds).\n" <>
  "pub type LocalRc<T> = __purust_alloc::rc::Rc<T>;\n\n" <>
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
  "pub struct StaticTypedFuncVTable {\n" <>
  "    pub type_id: std::any::TypeId,\n" <>
  "    pub make_dynamic: unsafe fn(*const ()) -> Value,\n" <>
  "}\n" <>
  "#[derive(Clone, Copy)]\n" <>
  "pub struct StaticTypedFunc {\n" <>
  "    pub ptr: *const (),\n" <>
  "    pub vtable: &'static StaticTypedFuncVTable,\n" <>
  "}\n" <>
  "unsafe impl Send for StaticTypedFunc {}\n" <>
  "unsafe impl Sync for StaticTypedFunc {}\n\n" <>
  "pub struct TypedFuncVTable {\n" <>
  "    pub type_id: std::any::TypeId,\n" <>
  "    pub drop_raw: unsafe fn((*const (), *const ())),\n" <>
  "    pub make_dynamic: unsafe fn((*const (), *const ())) -> Value,\n" <>
  "}\n" <>
  "pub struct TypedFuncBox {\n" <>
  "    pub words: (*const (), *const ()),\n" <>
  "    pub vtable: &'static TypedFuncVTable,\n" <>
  "    pub dynamic: std::sync::OnceLock<Value>,\n" <>
  "}\n" <>
  "unsafe impl Send for TypedFuncBox {}\n" <>
  "unsafe impl Sync for TypedFuncBox {}\n" <>
  "impl Drop for TypedFuncBox {\n" <>
  "    fn drop(&mut self) { unsafe { (self.vtable.drop_raw)(self.words); } }\n" <>
  "}\n" <>
  "impl TypedFuncBox {\n" <>
  "    #[inline]\n" <>
  "    pub fn get_dynamic(&self) -> &Value {\n" <>
  "        self.dynamic.get_or_init(|| unsafe { (self.vtable.make_dynamic)(self.words) })\n" <>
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
  "    StaticTypedFunc(StaticTypedFunc),\n" <>
  inlineRecordVariants <>
  -- Group all Perceus-backed variants contiguously right after copy variants
  -- so `perceus_raw()` compiles to a single unsigned discriminant range check.
  "    FastPerceus(PurustPerceus),\n" <>
  "    Record(PurustRecord),\n" <>
  "    Array(perceus_ptr::PerceusPtr<Vec<UnknownType>>),\n" <>
  "    TypedFunc(perceus_ptr::PerceusPtr<TypedFuncBox>),\n" <>
  "    Thunk(perceus_ptr::PerceusPtr<Thunk>),\n" <>
  "    Record_a(perceus_ptr::PerceusPtr<Record_a>),\n" <>
  "    DynamicRecord(perceus_ptr::PerceusPtr<RecordFields>),\n" <>
  "    ByteArray(perceus_ptr::PerceusPtr<Vec<u8>>),\n" <>
  "    Int32Array(perceus_ptr::PerceusPtr<Vec<i32>>),\n" <>
  "    IntArray(perceus_ptr::PerceusPtr<Vec<i64>>),\n" <>
  "    NumberArray(perceus_ptr::PerceusPtr<Vec<f64>>),\n" <>
  "    Float32Array(perceus_ptr::PerceusPtr<Vec<f32>>),\n" <>
  "    SharedString(PursString),\n" <>
  "    FastClass(PurustShared),\n" <>
  "    ClassShared(std::rc::Rc<dyn std::any::Any>),\n" <>
  "    Class(std::rc::Rc<dyn std::any::Any>),\n" <>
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
  "                if perceus_ptr::inc_raw_u32_promoted(ptr) {\n" <>
  "                    self.freeze_children_cold();\n" <>
  "                }\n" <>
  "                return std::ptr::read(self);\n" <>
  "            }\n" <>
  "        }\n" <>
  "        if let Value::SharedString(v) = self {\n" <>
  "            if !v.needs_drop() {\n" <>
  "                return unsafe { std::ptr::read(self) };\n" <>
  "            }\n" <>
  "        }\n" <>
  "        self.clone_heap()\n" <>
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
  "            Value::Record(p) => Some(p.as_raw_u8()),\n" <>
  "            Value::Array(p) => Some(p.as_raw_u8()),\n" <>
  "            Value::TypedFunc(p) => Some(p.as_raw_u8()),\n" <>
  "            Value::Thunk(p) => Some(p.as_raw_u8()),\n" <>
  "            Value::Record_a(p) => Some(p.as_raw_u8()),\n" <>
  "            Value::DynamicRecord(p) => Some(p.as_raw_u8()),\n" <>
  "            Value::ByteArray(p) => Some(p.as_raw_u8()),\n" <>
  "            Value::Int32Array(p) => Some(p.as_raw_u8()),\n" <>
  "            Value::IntArray(p) => Some(p.as_raw_u8()),\n" <>
  "            Value::NumberArray(p) => Some(p.as_raw_u8()),\n" <>
  "            Value::Float32Array(p) => Some(p.as_raw_u8()),\n" <>
  "            _ => None,\n" <>
  "        }\n" <>
  "    }\n" <>
  "    #[inline(never)]\n" <>
  "    fn clone_heap(&self) -> Self {\n" <>
  "        if let Value::SharedString(v) = self {\n" <>
  "            if v.needs_drop() {\n" <>
  "                let ptr = v.raw_perceus_ptr();\n" <>
  "                unsafe {\n" <>
  "                    let h = perceus_ptr::load_header_raw_u32(ptr);\n" <>
  "                    if h < perceus_ptr::STICKY_HEADER_THRESHOLD {\n" <>
  "                        perceus_ptr::inc_non_immortal_raw_u32_inline(ptr, h);\n" <>
  "                    }\n" <>
  "                }\n" <>
  "            }\n" <>
  "            return unsafe { std::ptr::read(self) };\n" <>
  "        }\n" <>
  "        if let Value::FastClass(v) = self {\n" <>
  "            return Value::FastClass(v.clone());\n" <>
  "        }\n" <>
  "        if let Value::ClassShared(v) = self {\n" <>
  "            return Value::ClassShared(std::rc::Rc::clone(v));\n" <>
  "        }\n" <>
  "        self.clone_slow()\n" <>
  "    }\n" <>
  "    #[inline(always)]\n" <>
  "    pub fn drop_fast(self) {\n" <>
  "        if self.is_copy_value() {\n" <>
  "            std::mem::forget(self);\n" <>
  "            return;\n" <>
  "        }\n" <>
  "        self.drop_heap();\n" <>
  "    }\n" <>
  "    #[inline(never)]\n" <>
  "    fn drop_heap(self) {\n" <>
  "        if let Some(ptr) = self.perceus_raw() {\n" <>
  "            if unsafe { perceus_ptr::dec_shared_raw_u32(ptr) } {\n" <>
  "                std::mem::forget(self);\n" <>
  "                return;\n" <>
  "            }\n" <>
  "            self.drop_unique_perceus_slow();\n" <>
  "            return;\n" <>
  "        }\n" <>
  "        if let Value::SharedString(ref s) = self {\n" <>
  "            if !s.needs_drop() || unsafe { perceus_ptr::dec_shared_raw_u32(s.raw_perceus_ptr()) } {\n" <>
  "                std::mem::forget(self);\n" <>
  "                return;\n" <>
  "            }\n" <>
  "            let ptr = s.raw_perceus_ptr();\n" <>
  "            std::mem::forget(self);\n" <>
  "            unsafe { perceus_ptr::PerceusPtr::<PursStrBuf>::drop_unique_raw(ptr); }\n" <>
  "            return;\n" <>
  "        }\n" <>
  "        Self::drop_slow(self);\n" <>
  "    }\n" <>
  "    #[inline]\n" <>
  "    pub fn drop_vec_fast(mut v: Vec<UnknownType>) {\n" <>
  "        let len = v.len();\n" <>
  "        if len == 0 { return; }\n" <>
  "        struct VecDropGuard { ptr: *mut UnknownType, idx: usize, len: usize, cap: usize }\n" <>
  "        impl Drop for VecDropGuard {\n" <>
  "            fn drop(&mut self) {\n" <>
  "                while self.idx < self.len {\n" <>
  "                    let i = self.idx;\n" <>
  "                    self.idx = i + 1;\n" <>
  "                    unsafe { std::ptr::read(self.ptr.add(i)).drop_fast(); }\n" <>
  "                }\n" <>
  "                unsafe { let _ = Vec::from_raw_parts(self.ptr, 0, self.cap); }\n" <>
  "            }\n" <>
  "        }\n" <>
  "        let ptr = v.as_mut_ptr();\n" <>
  "        let cap = v.capacity();\n" <>
  "        std::mem::forget(v);\n" <>
  "        let mut guard = VecDropGuard { ptr, idx: 0, len, cap };\n" <>
  "        while guard.idx < len {\n" <>
  "            let i = guard.idx;\n" <>
  "            guard.idx = i + 1;\n" <>
  "            unsafe { std::ptr::read(ptr.add(i)).drop_fast(); }\n" <>
  "        }\n" <>
  "    }\n" <>
  "    #[inline]\n" <>
  "    pub fn drop_array_perceus_fast(p: perceus_ptr::PerceusPtr<Vec<UnknownType>>) {\n" <>
  "        let raw = p.into_raw();\n" <>
  "        if !unsafe { perceus_ptr::dec_shared_raw_u32(raw) } {\n" <>
  "            unsafe { Self::drop_array_raw_unique_fast(raw); }\n" <>
  "        }\n" <>
  "    }\n" <>
  "    #[cold]\n" <>
  "    #[inline(never)]\n" <>
  "    pub unsafe fn drop_array_raw_unique_fast(raw: *mut u8) {\n" <>
  "        let v = std::mem::take(unsafe { &mut *(raw.add(perceus_ptr::PerceusPtr::<Vec<UnknownType>>::data_offset() as usize) as *mut Vec<UnknownType>) });\n" <>
  "        unsafe { perceus_ptr::PerceusPtr::<Vec<UnknownType>>::drop_unique_raw(raw); }\n" <>
  "        Self::drop_vec_fast(v);\n" <>
  "    }\n" <>
  "    #[cold]\n" <>
  "    #[inline(never)]\n" <>
  "    fn freeze_children_cold(&self) {\n" <>
  "        match self {\n" <>
  "            Value::FastPerceus(p) => p.freeze_children_cold(),\n" <>
  "            Value::Record(p) => p.freeze_children_cold(),\n" <>
  "            Value::Array(arr) => { for v in arr.iter() { v.freeze_immortal(); } }\n" <>
  "            Value::DynamicRecord(p) => (**p).freeze_immortal(),\n" <>
  "            Value::Record_a(p) => (**p).freeze_immortal(),\n" <>
  "            Value::TypedFunc(p) => (**p).freeze_immortal(),\n" <>
  "            _ => {}\n" <>
  "        }\n" <>
  "    }\n" <>
  "    #[cold]\n" <>
  "    #[inline(never)]\n" <>
  "    fn drop_unique_perceus_slow(self) {\n" <>
  "        let this = std::mem::ManuallyDrop::new(self);\n" <>
  "        match &*this {\n" <>
  "            Value::FastPerceus(p) => unsafe { (p.vtable.drop_unique_raw)(p.as_raw_u8()); },\n" <>
  "            Value::Record(p) => unsafe { (p.vtable.drop_unique_rc)(p.as_raw_u8(), p.vtable); },\n" <>
  "            Value::Array(p) => unsafe { Self::drop_array_raw_unique_fast(p.as_raw_u8()); },\n" <>
  "            Value::TypedFunc(p) => unsafe { perceus_ptr::PerceusPtr::<TypedFuncBox>::drop_unique_raw(p.as_raw_u8()); },\n" <>
  "            Value::Thunk(p) => unsafe { perceus_ptr::PerceusPtr::<Thunk>::drop_unique_raw(p.as_raw_u8()); },\n" <>
  "            Value::Record_a(p) => unsafe { perceus_ptr::PerceusPtr::<Record_a>::drop_unique_raw(p.as_raw_u8()); },\n" <>
  "            Value::DynamicRecord(p) => unsafe { perceus_ptr::PerceusPtr::<RecordFields>::drop_unique_raw(p.as_raw_u8()); },\n" <>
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
  "            Value::FastPerceus(v) => Some((3, v.as_ptr().addr())),\n" <>
  "            Value::FastClass(v) => Some((3, v.as_ptr().addr())),\n" <>
  "            Value::ClassShared(v) => Some((3, (std::rc::Rc::as_ptr(v) as *const ()).addr())),\n" <>
  "            Value::Class(v) => Some((0, (std::rc::Rc::as_ptr(v) as *const ()).addr())),\n" <>
  "            Value::Array(v) => Some((1, v.as_identity_ptr())),\n" <>
  "            Value::ByteArray(v) => Some((11, v.as_identity_ptr())),\n" <>
  "            Value::IntArray(v) => Some((2, v.as_identity_ptr())),\n" <>
  "            Value::Int32Array(v) => Some((4, v.as_identity_ptr())),\n" <>
  "            Value::NumberArray(v) => Some((5, v.as_identity_ptr())),\n" <>
  "            Value::Float32Array(v) => Some((10, v.as_identity_ptr())),\n" <>
  "            Value::NativeArray(v) => Some((6, std::rc::Rc::as_ptr(v).addr())),\n" <>
  "            Value::NativeRecord(v) => Some((7, (std::rc::Rc::as_ptr(v) as *const ()).addr())),\n" <>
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
  "    #[cold]\n" <>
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
          "        let __dyn_owned: Value;\n" <>
          "        let value = match self.resolve() { Value::TypedFunc(b) => b.get_dynamic().resolve(), Value::StaticTypedFunc(sf) => { __dyn_owned = unsafe { (sf.vtable.make_dynamic)(sf.ptr) }; __dyn_owned.resolve() }, other => other };\n" <>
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
          in "        let __dyn_owned: Value;\n" <>
             "        let value = match self.resolve() { Value::TypedFunc(b) => b.get_dynamic().resolve(), Value::StaticTypedFunc(sf) => { __dyn_owned = unsafe { (sf.vtable.make_dynamic)(sf.ptr) }; __dyn_owned.resolve() }, other => other };\n" <>
             "        if let Value::Func" <> show arity <> "(v) = value { v.invoke(" <> callArgNames <> ") } " <> underCallArms <> (if overCallArms /= "" then " " <> overCallArms else "") <> " else { panic!(\"Expected Func" <> show arity <> " or compatible function - got something else\"); }\n"
  in "    #[inline]\n" <>
     "    pub fn call_func" <> show arity <> "(&self, " <> callParams <> ") -> UnknownType {\n" <>
     "        match self {\n" <>
     "            Value::Func" <> show arity <> "(f) => f.invoke(" <> callArgNames <> "),\n" <>
     "            Value::TypedFunc(b) => match b.get_dynamic() {\n" <>
     "                Value::Func" <> show arity <> "(f) => f.invoke(" <> callArgNames <> "),\n" <>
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
     "    #[cold]\n" <>
     "    #[inline(never)]\n" <>
     "    pub fn __purust_dyn_call_func" <> show arity <> "(&self, key: &str, " <> callParams <> ") -> UnknownType {\n" <>
     "        self.__purust_dyn_borrow_slow(key).call_func" <> show arity <> "(" <> callArgNames <> ")\n" <>
     "    }\n" <>
     "    #[inline]\n" <>
     "    pub fn unwrap_func" <> show arity <> "(&self) -> Func" <> show arity <> "<" <> typeParams <> "> {\n" <>
     "        if let Value::Func" <> show arity <> "(v) = self { v.clone() } else { self.unwrap_func" <> show arity <> "_slow() }\n" <>
     "    }\n" <>
     "    #[cold]\n" <>
     "    #[inline(never)]\n" <>
     "    pub fn unwrap_func" <> show arity <> "_slow(&self) -> Func" <> show arity <> "<" <> typeParams <> "> {\n" <>
     "        let __dyn_owned: Value;\n" <>
     "        let value = match self.resolve() { Value::TypedFunc(b) => b.get_dynamic().resolve(), Value::StaticTypedFunc(sf) => { __dyn_owned = unsafe { (sf.vtable.make_dynamic)(sf.ptr) }; __dyn_owned.resolve() }, other => other };\n" <>
     unwrapSlowBody <>
     "    }\n"
