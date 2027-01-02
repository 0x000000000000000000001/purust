-- | Runtime support for `PerceusPtr`-backed ADTs/classes (`PurustPerceus`, `PurustFreeze`,
-- | `PurustBoxedType`, `PurustBoxable`) in `purust_core`.
module Purust.CodeGen.Prelude.PerceusAdt
  ( perceusAdtRuntimeSource
  ) where

import Prelude

perceusAdtRuntimeSource :: String
perceusAdtRuntimeSource =
  "pub trait PurustFreeze {\n" <>
  "    fn freeze_immortal(&self) {}\n" <>
  "}\n" <>
  "#[inline(always)]\n" <>
  "pub fn freeze_immortal<T: PurustFreeze>(v: &T) { v.freeze_immortal(); }\n" <>
  "impl PurustFreeze for i64 {}\n" <>
  "impl PurustFreeze for i32 {}\n" <>
  "impl PurustFreeze for u8 {}\n" <>
  "impl PurustFreeze for u32 {}\n" <>
  "impl PurustFreeze for u64 {}\n" <>
  "impl PurustFreeze for usize {}\n" <>
  "impl PurustFreeze for f64 {}\n" <>
  "impl PurustFreeze for f32 {}\n" <>
  "impl PurustFreeze for bool {}\n" <>
  "impl PurustFreeze for char {}\n" <>
  "impl PurustFreeze for () {}\n" <>
  "impl PurustFreeze for &'static str {}\n" <>
  "impl PurustFreeze for String {}\n" <>
  "impl PurustFreeze for Void {}\n" <>
  "impl<T> PurustFreeze for perceus_ptr::LazyThunk<T> {}\n" <>
  "impl<T: PurustFreeze> PurustFreeze for Option<T> {\n" <>
  "    #[inline(always)] fn freeze_immortal(&self) { if let Some(v) = self { v.freeze_immortal(); } }\n" <>
  "}\n" <>
  "impl<T: PurustFreeze> PurustFreeze for Box<T> {\n" <>
  "    #[inline(always)] fn freeze_immortal(&self) { (**self).freeze_immortal(); }\n" <>
  "}\n" <>
  "impl<T: PurustFreeze> PurustFreeze for Vec<T> {\n" <>
  "    #[inline] fn freeze_immortal(&self) { for v in self { v.freeze_immortal(); } }\n" <>
  "}\n" <>
  "impl<A: PurustFreeze, B: PurustFreeze> PurustFreeze for (A, B) {\n" <>
  "    #[inline(always)] fn freeze_immortal(&self) { self.0.freeze_immortal(); self.1.freeze_immortal(); }\n" <>
  "}\n" <>
  "impl<T: PurustFreeze> PurustFreeze for perceus_ptr::PerceusPtr<T> {\n" <>
  "    #[inline(always)] fn freeze_immortal(&self) { if self.mark_immortal() { (**self).freeze_immortal(); } }\n" <>
  "}\n" <>
  "impl<T: Copy> PurustFreeze for InlineRec<T> {}\n" <>
  "impl<T: ?Sized> PurustFreeze for std::rc::Rc<T> {}\n" <>
  "impl PurustFreeze for PursString {\n" <>
  "    #[inline(always)] fn freeze_immortal(&self) {\n" <>
  "        if self.is_shared_slice() || self.is_large() {\n" <>
  "            unsafe { perceus_ptr::mark_immortal_raw_u32(self.raw_perceus_ptr()); }\n" <>
  "        }\n" <>
  "    }\n" <>
  "}\n" <>
  "impl PurustFreeze for PurustShared {}\n" <>
  "impl PurustFreeze for PurustRecord {\n" <>
  "    #[inline(always)] fn freeze_immortal(&self) { self.freeze_record_immortal(); }\n" <>
  "}\n" <>
  "impl PurustFreeze for Record_a {\n" <>
  "    #[inline] fn freeze_immortal(&self) {\n" <>
  "        if let Some(ref v) = self.vals { if v.mark_immortal() { for x in v.iter() { x.freeze_immortal(); } } }\n" <>
  "        for (_, x) in &self.fields { x.freeze_immortal(); }\n" <>
  "    }\n" <>
  "}\n" <>
  "impl PurustFreeze for RecordFields {\n" <>
  "    #[inline] fn freeze_immortal(&self) { for (_, v) in &self.entries { v.freeze_immortal(); } }\n" <>
  "}\n" <>
  "impl PurustFreeze for SharedRecord {}\n" <>
  "impl PurustBoxedType for SharedRecord {\n" <>
  "    type Ptr = std::rc::Rc<Self>;\n" <>
  "    #[inline(always)] fn purust_ptr_new(val: Self) -> Self::Ptr { std::rc::Rc::new(val) }\n" <>
  "    #[inline(always)] fn purust_ptr_immortal(val: Self) -> Self::Ptr { std::rc::Rc::new(val) }\n" <>
  "    #[inline(always)] fn purust_try_from_value(v: Value) -> Result<Self::Ptr, Value> {\n" <>
  "        let mut md = std::mem::ManuallyDrop::new(v);\n" <>
  "        match &mut *md {\n" <>
  "            Value::FastClass(ps) => unsafe { std::ptr::read(ps) }.into_rc::<Self>().map_err(Value::FastClass),\n" <>
  "            _ => Err(std::mem::ManuallyDrop::into_inner(md)),\n" <>
  "        }\n" <>
  "    }\n" <>
  "}\n" <>
  "impl PurustFreeze for TypedFuncBox {\n" <>
  "    #[inline(always)] fn freeze_immortal(&self) { if let Some(d) = self.dynamic.get() { d.freeze_immortal(); } }\n" <>
  "}\n" <>
  "impl PurustFreeze for Thunk {}\n" <>
  "impl PurustFreeze for Value {\n" <>
  "    #[inline] fn freeze_immortal(&self) {\n" <>
  "        match self {\n" <>
  "            Value::FastPerceus(p) => p.freeze_immortal(),\n" <>
  "            Value::Record(p) => p.freeze_immortal(),\n" <>
  "            Value::SharedString(s) => s.freeze_immortal(),\n" <>
  "            Value::Array(arr) => { if arr.mark_immortal() { for v in arr.iter() { v.freeze_immortal(); } } }\n" <>
  "            Value::ByteArray(arr) => { arr.mark_immortal(); }\n" <>
  "            Value::Int32Array(arr) => { arr.mark_immortal(); }\n" <>
  "            Value::IntArray(arr) => { arr.mark_immortal(); }\n" <>
  "            Value::NumberArray(arr) => { arr.mark_immortal(); }\n" <>
  "            Value::Float32Array(arr) => { arr.mark_immortal(); }\n" <>
  "            Value::DynamicRecord(p) => p.freeze_immortal(),\n" <>
  "            Value::Record_a(p) => p.freeze_immortal(),\n" <>
  "            Value::TypedFunc(p) => p.freeze_immortal(),\n" <>
  "            _ => {}\n" <>
  "        }\n" <>
  "    }\n" <>
  "}\n\n" <>
  "pub struct PurustPerceusVTable {\n" <>
  "    pub type_id: std::any::TypeId,\n" <>
  "    pub drop_unique_raw: unsafe fn(*mut u8),\n" <>
  "    pub freeze_raw: unsafe fn(*mut u8),\n" <>
  "    pub freeze_children_raw: unsafe fn(*mut u8),\n" <>
  "}\n\n" <>
  "#[repr(transparent)]\n" <>
  "struct SyncPerceusPtr(*mut u8);\n" <>
  "unsafe impl Send for SyncPerceusPtr {}\n" <>
  "unsafe impl Sync for SyncPerceusPtr {}\n\n" <>
  "#[repr(C)]\n" <>
  "pub struct PurustPerceus {\n" <>
  "    ptr: SyncPerceusPtr,\n" <>
  "    vtable: &'static PurustPerceusVTable,\n" <>
  "    _marker: std::marker::PhantomData<perceus_ptr::PerceusPtr<()>>,\n" <>
  "}\n" <>
  "#[cfg(target_pointer_width = \"64\")]\n" <>
  "const _: () = assert!(std::mem::size_of::<Option<PurustPerceus>>() == 16);\n\n" <>
  "impl PurustPerceus {\n" <>
  "    #[inline(always)]\n" <>
  "    const fn vtable_of<T: std::any::Any + PurustFreeze + 'static>() -> &'static PurustPerceusVTable {\n" <>
  "        &const {\n" <>
  "            PurustPerceusVTable {\n" <>
  "                type_id: std::any::TypeId::of::<T>(),\n" <>
  "                drop_unique_raw: perceus_ptr::PerceusPtr::<T>::drop_unique_raw,\n" <>
  "                freeze_raw: |p: *mut u8| unsafe { if perceus_ptr::mark_immortal_raw_u32(p) { perceus_ptr::PerceusPtr::<T>::ref_from_raw(p).freeze_immortal(); } },\n" <>
  "                freeze_children_raw: |p: *mut u8| unsafe { perceus_ptr::PerceusPtr::<T>::ref_from_raw(p).freeze_immortal(); },\n" <>
  "            }\n" <>
  "        }\n" <>
  "    }\n" <>
  "    #[inline(always)]\n" <>
  "    pub fn from_perceus<T: std::any::Any + PurustFreeze + 'static>(p: perceus_ptr::PerceusPtr<T>) -> Self {\n" <>
  "        Self { ptr: SyncPerceusPtr(p.into_raw()), vtable: Self::vtable_of::<T>(), _marker: std::marker::PhantomData }\n" <>
  "    }\n" <>
  "    #[inline(always)]\n" <>
  "    pub fn as_ptr(&self) -> *const () { self.ptr.0 as *const () }\n" <>
  "    #[inline(always)]\n" <>
  "    pub fn as_raw_u8(&self) -> *mut u8 { self.ptr.0 }\n" <>
  "    #[inline(always)]\n" <>
  "    pub fn downcast_ref<T: 'static>(&self) -> Option<&T> {\n" <>
  "        if self.vtable.type_id == std::any::TypeId::of::<T>() {\n" <>
  "            Some(unsafe { perceus_ptr::PerceusPtr::<T>::ref_from_raw(self.ptr.0) })\n" <>
  "        } else { None }\n" <>
  "    }\n" <>
  "    #[inline(always)]\n" <>
  "    pub fn downcast_perceus_ref<T: std::any::Any + 'static>(&self) -> Option<&perceus_ptr::PerceusPtr<T>> {\n" <>
  "        if self.vtable.type_id == std::any::TypeId::of::<T>() {\n" <>
  "            Some(unsafe { &*(&self.ptr.0 as *const *mut u8 as *const perceus_ptr::PerceusPtr<T>) })\n" <>
  "        } else { None }\n" <>
  "    }\n" <>
  "    #[inline(always)]\n" <>
  "    pub fn into_perceus<T: std::any::Any + 'static>(self) -> Result<perceus_ptr::PerceusPtr<T>, Self> {\n" <>
  "        if self.vtable.type_id == std::any::TypeId::of::<T>() {\n" <>
  "            let p = self.ptr.0;\n" <>
  "            std::mem::forget(self);\n" <>
  "            Ok(unsafe { perceus_ptr::PerceusPtr::from_raw(p) })\n" <>
  "        } else { Err(self) }\n" <>
  "    }\n" <>
  "    #[inline(always)]\n" <>
  "    pub fn clone_perceus<T: std::any::Any + 'static>(&self) -> Option<perceus_ptr::PerceusPtr<T>> {\n" <>
  "        if self.vtable.type_id == std::any::TypeId::of::<T>() {\n" <>
  "            unsafe {\n" <>
  "                perceus_ptr::inc_raw_u32(self.ptr.0);\n" <>
  "                Some(perceus_ptr::PerceusPtr::from_raw(self.ptr.0))\n" <>
  "            }\n" <>
  "        } else { None }\n" <>
  "    }\n" <>
  "    #[cold]\n" <>
  "    #[inline(never)]\n" <>
  "    pub fn freeze_children_cold(&self) {\n" <>
  "        unsafe { (self.vtable.freeze_children_raw)(self.ptr.0); }\n" <>
  "    }\n" <>
  "    #[inline(never)]\n" <>
  "    fn drop_non_immortal(&mut self, cur: u32) {\n" <>
  "        if !unsafe { perceus_ptr::dec_non_immortal_raw_u32_inline(self.ptr.0, cur) } {\n" <>
  "            unsafe { (self.vtable.drop_unique_raw)(self.ptr.0); }\n" <>
  "        }\n" <>
  "    }\n" <>
  "}\n\n" <>
  "impl Clone for PurustPerceus {\n" <>
  "    #[inline(always)]\n" <>
  "    fn clone(&self) -> Self {\n" <>
  "        if unsafe { perceus_ptr::inc_raw_u32_promoted(self.ptr.0) } {\n" <>
  "            self.freeze_children_cold();\n" <>
  "        }\n" <>
  "        Self { ptr: SyncPerceusPtr(self.ptr.0), vtable: self.vtable, _marker: std::marker::PhantomData }\n" <>
  "    }\n" <>
  "}\n\n" <>
  "impl Drop for PurustPerceus {\n" <>
  "    #[inline(always)]\n" <>
  "    fn drop(&mut self) {\n" <>
  "        let cur = unsafe { perceus_ptr::load_header_raw_u32(self.ptr.0) };\n" <>
  "        if cur < perceus_ptr::STICKY_HEADER_THRESHOLD {\n" <>
  "            self.drop_non_immortal(cur);\n" <>
  "        }\n" <>
  "    }\n" <>
  "}\n\n" <>
  "impl PurustFreeze for PurustPerceus {\n" <>
  "    #[inline(always)] fn freeze_immortal(&self) { unsafe { (self.vtable.freeze_raw)(self.ptr.0); } }\n" <>
  "}\n\n" <>
  "pub trait PurustBoxable: Sized {\n" <>
  "    fn purust_box_value(self) -> Value;\n" <>
  "}\n" <>
  "impl<T: std::any::Any + 'static> PurustBoxable for std::rc::Rc<T> {\n" <>
  "    #[inline(always)] fn purust_box_value(self) -> Value { Value::FastClass(PurustShared::from_rc(self)) }\n" <>
  "}\n" <>
  "impl<T: std::any::Any + PurustFreeze + 'static> PurustBoxable for perceus_ptr::PerceusPtr<T> {\n" <>
  "    #[inline(always)] fn purust_box_value(self) -> Value { Value::FastPerceus(PurustPerceus::from_perceus(self)) }\n" <>
  "}\n\n" <>
  "pub trait PurustBoxedType: Sized + PurustFreeze + 'static {\n" <>
  "    type Ptr: Clone + std::ops::Deref<Target = Self> + 'static;\n" <>
  "    fn purust_ptr_new(val: Self) -> Self::Ptr;\n" <>
  "    fn purust_ptr_immortal(val: Self) -> Self::Ptr;\n" <>
  "    fn purust_try_from_value(v: Value) -> Result<Self::Ptr, Value>;\n" <>
  "}\n" <>
  "#[inline(always)]\n" <>
  "pub fn adt_new<T: PurustBoxedType>(val: T) -> T::Ptr { T::purust_ptr_new(val) }\n" <>
  "#[inline(always)]\n" <>
  "pub fn adt_immortal<T: PurustBoxedType>(val: T) -> T::Ptr { T::purust_ptr_immortal(val) }\n" <>
  "#[inline(always)]\n" <>
  "pub fn adt_try_from_value<T: PurustBoxedType>(v: Value) -> Result<T::Ptr, Value> { T::purust_try_from_value(v) }\n" <>
  "#[inline(always)]\n" <>
  "pub fn adt_clone<S: Clone>(p: &S) -> S { p.clone() }\n" <>
  "#[inline(always)]\n" <>
  "pub fn adt_make_mut<S: PurustSharedOps>(p: &mut S) -> &mut S::Inner where S::Inner: Sized + Clone { p.purust_make_mut() }\n" <>
  "#[inline(always)]\n" <>
  "pub fn adt_strong_count<S: PurustSharedOps>(p: &S) -> usize { p.purust_strong_count() }\n" <>
  "#[inline(always)]\n" <>
  "pub fn adt_ptr_eq<S: PurustSharedOps>(a: &S, b: &S) -> bool { S::purust_ptr_eq(a, b) }\n\n" <>
  "#[macro_export]\n" <>
  "macro_rules! purust_impl_adt {\n" <>
  "    ($ty:ty) => {\n" <>
  "        impl $crate::PurustBoxedType for $ty {\n" <>
  "            type Ptr = std::rc::Rc<Self>;\n" <>
  "            #[inline(always)] fn purust_ptr_new(val: Self) -> Self::Ptr { std::rc::Rc::new(val) }\n" <>
  "            #[inline(always)] fn purust_ptr_immortal(val: Self) -> Self::Ptr { std::rc::Rc::new(val) }\n" <>
  "            #[inline(always)] fn purust_try_from_value(v: $crate::Value) -> ::std::result::Result<Self::Ptr, $crate::Value> {\n" <>
  "                let mut md = ::std::mem::ManuallyDrop::new(v);\n" <>
  "                match &mut *md {\n" <>
  "                    $crate::Value::FastClass(ps) => unsafe { ::std::ptr::read(ps) }.into_rc::<Self>().map_err($crate::Value::FastClass),\n" <>
  "                    _ => ::std::result::Result::Err(::std::mem::ManuallyDrop::into_inner(md)),\n" <>
  "                }\n" <>
  "            }\n" <>
  "        }\n" <>
  "    };\n" <>
  "}\n" <>
  "#[macro_export]\n" <>
  "macro_rules! purust_impl_perceus_adt {\n" <>
  "    ($ty:ty) => {\n" <>
  "        impl $crate::PurustBoxedType for $ty {\n" <>
  "            type Ptr = $crate::PerceusPtr<Self>;\n" <>
  "            #[inline(always)] fn purust_ptr_new(val: Self) -> Self::Ptr { $crate::PerceusPtr::new(val) }\n" <>
  "            #[inline(always)] fn purust_ptr_immortal(val: Self) -> Self::Ptr { $crate::PerceusPtr::new_immortal(val) }\n" <>
  "            #[inline(always)] fn purust_try_from_value(v: $crate::Value) -> ::std::result::Result<Self::Ptr, $crate::Value> {\n" <>
  "                let mut md = ::std::mem::ManuallyDrop::new(v);\n" <>
  "                match &mut *md {\n" <>
  "                    $crate::Value::FastPerceus(ps) => unsafe { ::std::ptr::read(ps) }.into_perceus::<Self>().map_err($crate::Value::FastPerceus),\n" <>
  "                    _ => ::std::result::Result::Err(::std::mem::ManuallyDrop::into_inner(md)),\n" <>
  "                }\n" <>
  "            }\n" <>
  "        }\n" <>
  "    };\n" <>
  "}\n" <>
  "#[macro_export]\n" <>
  "macro_rules! purust_impl_arena_adt {\n" <>
  "    ($ty:ty) => {\n" <>
  "        impl $crate::PurustBoxedType for $ty {\n" <>
  "            type Ptr = std::rc::Rc<Self>;\n" <>
  "            #[inline(always)] fn purust_ptr_new(val: Self) -> Self::Ptr { std::rc::Rc::new(val) }\n" <>
  "            #[inline(always)] fn purust_ptr_immortal(val: Self) -> Self::Ptr { std::rc::Rc::new(val) }\n" <>
  "            #[inline(always)] fn purust_try_from_value(v: $crate::Value) -> ::std::result::Result<Self::Ptr, $crate::Value> {\n" <>
  "                let mut md = ::std::mem::ManuallyDrop::new(v);\n" <>
  "                match &mut *md {\n" <>
  "                    $crate::Value::FastClass(ps) => unsafe { ::std::ptr::read(ps) }.into_rc::<Self>().map_err($crate::Value::FastClass),\n" <>
  "                    _ => ::std::result::Result::Err(::std::mem::ManuallyDrop::into_inner(md)),\n" <>
  "                }\n" <>
  "            }\n" <>
  "        }\n" <>
  "    };\n" <>
  "}\n" <>
  "#[macro_export]\n" <>
  "macro_rules! purust_impl_perceus_arena_adt {\n" <>
  "    ($ty:ty) => {\n" <>
  "        impl $crate::PurustBoxedType for $ty {\n" <>
  "            type Ptr = $crate::PerceusPtr<Self>;\n" <>
  "            #[inline(always)] fn purust_ptr_new(val: Self) -> Self::Ptr { $crate::PerceusPtr::new_arena(val) }\n" <>
  "            #[inline(always)] fn purust_ptr_immortal(val: Self) -> Self::Ptr { $crate::PerceusPtr::new_immortal(val) }\n" <>
  "            #[inline(always)] fn purust_try_from_value(v: $crate::Value) -> ::std::result::Result<Self::Ptr, $crate::Value> {\n" <>
  "                let mut md = ::std::mem::ManuallyDrop::new(v);\n" <>
  "                match &mut *md {\n" <>
  "                    $crate::Value::FastPerceus(ps) => unsafe { ::std::ptr::read(ps) }.into_perceus::<Self>().map_err($crate::Value::FastPerceus),\n" <>
  "                    _ => ::std::result::Result::Err(::std::mem::ManuallyDrop::into_inner(md)),\n" <>
  "                }\n" <>
  "            }\n" <>
  "        }\n" <>
  "    };\n" <>
  "}\n\n"
