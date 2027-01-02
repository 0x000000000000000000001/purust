-- | Data-driven `RecordFieldDesc` vtable and materialization runtime helpers for `purust_core`.
module Purust.CodeGen.Prelude.RecordDescRuntime
  ( recordDescRuntimeSource
  ) where

import Prelude

recordDescRuntimeSource :: Boolean -> String
recordDescRuntimeSource hasValueEnums =
  "#[derive(Clone, Copy)]\n" <>
  "pub enum RecordFieldTag {\n" <>
  "    Value,\n" <>
  "    Int,\n" <>
  "    Number,\n" <>
  "    Float32,\n" <>
  "    Bool,\n" <>
  "    Char,\n" <>
  "    ValueEnum(u16),\n" <>
  "    String,\n" <>
  "    Perceus,\n" <>
  "    BoxedRecord(&'static RecordVTable),\n" <>
  "    BoxedArray,\n" <>
  "}\n\n" <>
  "#[cfg(target_pointer_width = \"64\")]\n" <>
  "const _: () = assert!(std::mem::size_of::<Option<perceus_ptr::PerceusPtr<()>>>() == std::mem::size_of::<*mut u8>());\n\n" <>
  "#[derive(Clone, Copy)]\n" <>
  "pub struct RecordFieldDesc {\n" <>
  "    pub name: &'static str,\n" <>
  "    pub fid: u16,\n" <>
  "    pub offset: u32,\n" <>
  "    pub tag: RecordFieldTag,\n" <>
  "}\n\n" <>
  "#[inline(always)]\n" <>
  "unsafe fn __purust_desc_read<'a>(base: *const u8, d: &RecordFieldDesc) -> Option<std::borrow::Cow<'a, Value>> {\n" <>
  "    let fp = unsafe { base.add(d.offset as usize) };\n" <>
  "    match d.tag {\n" <>
  "        RecordFieldTag::Value => unsafe { (&*(fp as *const Option<Value>)).as_ref().map(std::borrow::Cow::Borrowed) },\n" <>
  "        RecordFieldTag::Int => Some(std::borrow::Cow::Owned(Value::Int((unsafe { *(fp as *const i32) }) as i64))),\n" <>
  "        RecordFieldTag::Number => Some(std::borrow::Cow::Owned(Value::Number(unsafe { *(fp as *const f64) }))),\n" <>
  "        RecordFieldTag::Float32 => Some(std::borrow::Cow::Owned(Value::Float32(unsafe { *(fp as *const f32) }))),\n" <>
  "        RecordFieldTag::Bool => Some(std::borrow::Cow::Owned(Value::Bool(unsafe { *(fp as *const bool) }))),\n" <>
  "        RecordFieldTag::Char => Some(std::borrow::Cow::Owned(Value::Char(unsafe { *(fp as *const char) }))),\n" <>
  (if hasValueEnums then
    "        RecordFieldTag::ValueEnum(id) => Some(std::borrow::Cow::Owned(__purust_box_value_enum(id as usize, unsafe { *(fp as *const u8) }))),\n"
  else
    "        RecordFieldTag::ValueEnum(_) => unreachable!(),\n") <>
  "        RecordFieldTag::String => Some(std::borrow::Cow::Owned(Value::SharedString((unsafe { &*(fp as *const PursString) }).clone()))),\n" <>
  "        RecordFieldTag::Perceus => (unsafe { &*(fp as *const Option<PurustPerceus>) }).as_ref().map(|p| std::borrow::Cow::Owned(Value::FastPerceus(p.clone()))),\n" <>
  "        RecordFieldTag::BoxedRecord(vt) => {\n" <>
  "            let raw = unsafe { *(fp as *const *mut u8) };\n" <>
  "            if raw.is_null() { None } else {\n" <>
  "                unsafe { perceus_ptr::inc_raw_u32(raw); }\n" <>
  "                Some(std::borrow::Cow::Owned(Value::Record(unsafe { PurustRecord::from_raw_parts(raw, vt) })))\n" <>
  "            }\n" <>
  "        }\n" <>
  "        RecordFieldTag::BoxedArray => Some(std::borrow::Cow::Owned(Value::from_boxed_array_opt_ref(unsafe { &*(fp as *const Option<perceus_ptr::PerceusPtr<Vec<UnknownType>>>) }))),\n" <>
  "    }\n" <>
  "}\n\n" <>
  "#[inline(never)]\n" <>
  "pub unsafe fn __purust_desc_borrow<'a>(base: *const u8, desc: &[RecordFieldDesc], name: &str) -> Option<std::borrow::Cow<'a, Value>> {\n" <>
  "    for d in desc {\n" <>
  "        if d.name == name { return unsafe { __purust_desc_read(base, d) }; }\n" <>
  "    }\n" <>
  "    None\n" <>
  "}\n\n" <>
  "#[inline(never)]\n" <>
  "unsafe fn __purust_v_borrow_desc<'a>(r: &'a PurustRecord, name: &str) -> Option<std::borrow::Cow<'a, Value>> {\n" <>
  "    let base = unsafe { r.ptr.0.add(r.vtable.data_offset as usize) };\n" <>
  "    unsafe { __purust_desc_borrow(base, r.vtable.fields_desc, name) }\n" <>
  "}\n\n" <>
  "#[inline(never)]\n" <>
  "unsafe fn __purust_v_borrow_id<'a>(r: &'a PurustRecord, fid: u16) -> Option<std::borrow::Cow<'a, Value>> {\n" <>
  "    let base = unsafe { r.ptr.0.add(r.vtable.data_offset as usize) };\n" <>
  "    for d in r.vtable.fields_desc {\n" <>
  "        if d.fid == fid { return unsafe { __purust_desc_read(base, d) }; }\n" <>
  "    }\n" <>
  "    None\n" <>
  "}\n\n" <>
  "#[cold] #[inline(never)]\n" <>
  "unsafe fn __purust_v_fields_desc(r: &PurustRecord) -> RecordFields {\n" <>
  "    let base = unsafe { r.ptr.0.add(r.vtable.data_offset as usize) };\n" <>
  "    let mut fields = RecordFields::with_capacity(r.vtable.fields_desc.len());\n" <>
  "    for d in r.vtable.fields_desc {\n" <>
  "        if let Some(v) = unsafe { __purust_desc_read(base, d) } {\n" <>
  "            fields.push(d.name, v.into_owned());\n" <>
  "        }\n" <>
  "    }\n" <>
  "    fields\n" <>
  "}\n\n" <>
  "#[cold] #[inline(never)]\n" <>
  "unsafe fn __purust_v_merge_into_desc(r: &PurustRecord, fields: &mut RecordFields) {\n" <>
  "    let base = unsafe { r.ptr.0.add(r.vtable.data_offset as usize) };\n" <>
  "    for d in r.vtable.fields_desc {\n" <>
  "        if let Some(v) = unsafe { __purust_desc_read(base, d) } {\n" <>
  "            fields.insert_static(d.name, v.into_owned());\n" <>
  "        }\n" <>
  "    }\n" <>
  "}\n\n" <>
  "#[inline(never)]\n" <>
  "pub unsafe fn __purust_desc_freeze(base: *const u8, desc: &[RecordFieldDesc]) {\n" <>
  "    for d in desc {\n" <>
  "        let fp = unsafe { base.add(d.offset as usize) };\n" <>
  "        match d.tag {\n" <>
  "            RecordFieldTag::Value => unsafe { (&*(fp as *const Option<Value>)).freeze_immortal(); },\n" <>
  "            RecordFieldTag::String => unsafe { (&*(fp as *const PursString)).freeze_immortal(); },\n" <>
  "            RecordFieldTag::Perceus => unsafe { (&*(fp as *const Option<PurustPerceus>)).freeze_immortal(); },\n" <>
  "            RecordFieldTag::BoxedRecord(vt) => {\n" <>
  "                let raw = unsafe { *(fp as *const *mut u8) };\n" <>
  "                if !raw.is_null() {\n" <>
  "                    let tmp = std::mem::ManuallyDrop::new(unsafe { PurustRecord::from_raw_parts(raw, vt) });\n" <>
  "                    unsafe { (vt.freeze_raw)(&tmp); }\n" <>
  "                }\n" <>
  "            }\n" <>
  "            RecordFieldTag::BoxedArray => unsafe { (&*(fp as *const Option<perceus_ptr::PerceusPtr<Vec<UnknownType>>>)).freeze_immortal(); },\n" <>
  "            _ => {}\n" <>
  "        }\n" <>
  "    }\n" <>
  "}\n\n" <>
  "#[inline(never)]\n" <>
  "unsafe fn __purust_v_freeze_desc(r: &PurustRecord) {\n" <>
  "    if unsafe { perceus_ptr::mark_immortal_raw_u32(r.ptr.0) } {\n" <>
  "        let base = unsafe { r.ptr.0.add(r.vtable.data_offset as usize) };\n" <>
  "        unsafe { __purust_desc_freeze(base, r.vtable.fields_desc); }\n" <>
  "    }\n" <>
  "}\n\n" <>
  "#[inline(never)]\n" <>
  "unsafe fn __purust_v_freeze_children_desc(r: &PurustRecord) {\n" <>
  "    let base = unsafe { r.ptr.0.add(r.vtable.data_offset as usize) };\n" <>
  "    unsafe { __purust_desc_freeze(base, r.vtable.fields_desc); }\n" <>
  "}\n\n" <>
  "#[cold] #[inline(never)]\n" <>
  "pub unsafe fn __purust_v_drop_copy_box(raw: *mut u8, vt: &'static RecordVTable) {\n" <>
  "    unsafe { perceus_ptr::dealloc_raw_box(raw, vt.box_layout); }\n" <>
  "}\n\n" <>
  "#[cold] #[inline(never)]\n" <>
  "pub unsafe fn __purust_v_drop_desc_all(raw: *mut u8, vt: &'static RecordVTable) {\n" <>
  "    struct DeallocRawGuard(*mut u8, std::alloc::Layout);\n" <>
  "    impl Drop for DeallocRawGuard {\n" <>
  "        fn drop(&mut self) {\n" <>
  "            unsafe { perceus_ptr::dealloc_raw_box(self.0, self.1); }\n" <>
  "        }\n" <>
  "    }\n" <>
  "    let _guard = DeallocRawGuard(raw, vt.box_layout);\n" <>
  "    let base = unsafe { raw.add(vt.data_offset as usize) };\n" <>
  "    for d in vt.fields_desc {\n" <>
  "        let fp = unsafe { base.add(d.offset as usize) };\n" <>
  "        match d.tag {\n" <>
  "            RecordFieldTag::Value => {\n" <>
  "                if let Some(v) = unsafe { std::ptr::read(fp as *const Option<Value>) } {\n" <>
  "                    v.drop_fast();\n" <>
  "                }\n" <>
  "            }\n" <>
  "            RecordFieldTag::String => {\n" <>
  "                unsafe { std::ptr::drop_in_place(fp as *mut PursString); }\n" <>
  "            }\n" <>
  "            RecordFieldTag::Perceus => {\n" <>
  "                unsafe { std::ptr::drop_in_place(fp as *mut Option<PurustPerceus>); }\n" <>
  "            }\n" <>
  "            RecordFieldTag::BoxedRecord(cvt) => {\n" <>
  "                let child_raw = unsafe { *(fp as *const *mut u8) };\n" <>
  "                if !child_raw.is_null() && !unsafe { perceus_ptr::dec_shared_raw_u32(child_raw) } {\n" <>
  "                    unsafe { (cvt.drop_unique_rc)(child_raw, cvt); }\n" <>
  "                }\n" <>
  "            }\n" <>
  "            RecordFieldTag::BoxedArray => {\n" <>
  "                if let Some(p) = unsafe { std::ptr::read(fp as *const Option<perceus_ptr::PerceusPtr<Vec<UnknownType>>>) } {\n" <>
  "                    Value::drop_array_perceus_fast(p);\n" <>
  "                }\n" <>
  "            }\n" <>
  "            _ => {}\n" <>
  "        }\n" <>
  "    }\n" <>
  "}\n\n" <>
  "#[inline(always)]\n" <>
  "unsafe fn __purust_ensure_unique_fast(r: &mut PurustRecord) {\n" <>
  "    if !unsafe { perceus_ptr::is_unique_raw_u32(r.ptr.0) } {\n" <>
  "        unsafe { (r.vtable.ensure_unique_raw)(&mut r.ptr.0); }\n" <>
  "    }\n" <>
  "}\n\n" <>
  "#[inline(always)]\n" <>
  "unsafe fn __purust_desc_write_slot(r: &mut PurustRecord, d: &RecordFieldDesc, value: Value) -> Result<(), Value> {\n" <>
  "    match (d.tag, &value) {\n" <>
  "        (RecordFieldTag::Value, _) => {\n" <>
  "            unsafe { __purust_ensure_unique_fast(r); }\n" <>
  "            unsafe { *(r.ptr.0.add(r.vtable.data_offset as usize + d.offset as usize) as *mut Option<Value>) = Some(value); }\n" <>
  "            Ok(())\n" <>
  "        }\n" <>
  "        (RecordFieldTag::Int, Value::Int(sv)) => {\n" <>
  "            let sv = *sv as i32;\n" <>
  "            unsafe { __purust_ensure_unique_fast(r); }\n" <>
  "            unsafe { *(r.ptr.0.add(r.vtable.data_offset as usize + d.offset as usize) as *mut i32) = sv; }\n" <>
  "            Ok(())\n" <>
  "        }\n" <>
  "        (RecordFieldTag::Number, Value::Number(sv)) => {\n" <>
  "            let sv = *sv;\n" <>
  "            unsafe { __purust_ensure_unique_fast(r); }\n" <>
  "            unsafe { *(r.ptr.0.add(r.vtable.data_offset as usize + d.offset as usize) as *mut f64) = sv; }\n" <>
  "            Ok(())\n" <>
  "        }\n" <>
  "        (RecordFieldTag::Float32, Value::Float32(sv)) => {\n" <>
  "            let sv = *sv;\n" <>
  "            unsafe { __purust_ensure_unique_fast(r); }\n" <>
  "            unsafe { *(r.ptr.0.add(r.vtable.data_offset as usize + d.offset as usize) as *mut f32) = sv; }\n" <>
  "            Ok(())\n" <>
  "        }\n" <>
  "        (RecordFieldTag::Bool, Value::Bool(sv)) => {\n" <>
  "            let sv = *sv;\n" <>
  "            unsafe { __purust_ensure_unique_fast(r); }\n" <>
  "            unsafe { *(r.ptr.0.add(r.vtable.data_offset as usize + d.offset as usize) as *mut bool) = sv; }\n" <>
  "            Ok(())\n" <>
  "        }\n" <>
  "        (RecordFieldTag::Char, Value::Char(sv)) => {\n" <>
  "            let sv = *sv;\n" <>
  "            unsafe { __purust_ensure_unique_fast(r); }\n" <>
  "            unsafe { *(r.ptr.0.add(r.vtable.data_offset as usize + d.offset as usize) as *mut char) = sv; }\n" <>
  "            Ok(())\n" <>
  "        }\n" <>
  (if hasValueEnums then
    "        (RecordFieldTag::ValueEnum(id), _) => if let Some(sv) = __purust_unbox_value_enum(id as usize, &value) {\n" <>
    "            unsafe { __purust_ensure_unique_fast(r); }\n" <>
    "            unsafe { *(r.ptr.0.add(r.vtable.data_offset as usize + d.offset as usize) as *mut u8) = sv; }\n" <>
    "            Ok(())\n" <>
    "        } else { Err(value) },\n"
  else "") <>
  "        (RecordFieldTag::String, Value::SharedString(_) | Value::String(_)) => {\n" <>
  "            let sv = value.into_purs_string();\n" <>
  "            unsafe { __purust_ensure_unique_fast(r); }\n" <>
  "            unsafe { *(r.ptr.0.add(r.vtable.data_offset as usize + d.offset as usize) as *mut PursString) = sv; }\n" <>
  "            Ok(())\n" <>
  "        }\n" <>
  "        (RecordFieldTag::Perceus, Value::FastPerceus(_)) => {\n" <>
  "            let sv = value.into_purust_perceus();\n" <>
  "            unsafe { __purust_ensure_unique_fast(r); }\n" <>
  "            unsafe { *(r.ptr.0.add(r.vtable.data_offset as usize + d.offset as usize) as *mut Option<PurustPerceus>) = Some(sv); }\n" <>
  "            Ok(())\n" <>
  "        }\n" <>
  "        (RecordFieldTag::BoxedRecord(vt), Value::Record(rec)) if rec.is_vtable(vt) => {\n" <>
  "            let new_raw = {\n" <>
  "                let md = std::mem::ManuallyDrop::new(value);\n" <>
  "                if let Value::Record(ref rc) = *md { rc.as_raw_u8() } else { unreachable!() }\n" <>
  "            };\n" <>
  "            unsafe { __purust_ensure_unique_fast(r); }\n" <>
  "            let slot = unsafe { r.ptr.0.add(r.vtable.data_offset as usize + d.offset as usize) as *mut *mut u8 };\n" <>
  "            let old_raw = unsafe { *slot };\n" <>
  "            unsafe { *slot = new_raw; }\n" <>
  "            if !old_raw.is_null() && !unsafe { perceus_ptr::dec_shared_raw_u32(old_raw) } {\n" <>
  "                unsafe { (vt.drop_unique_rc)(old_raw, vt); }\n" <>
  "            }\n" <>
  "            Ok(())\n" <>
  "        }\n" <>
  "        (RecordFieldTag::BoxedArray, Value::EmptyArray | Value::Array(_)) => {\n" <>
  "            let sv = value.into_boxed_array_opt();\n" <>
  "            unsafe { __purust_ensure_unique_fast(r); }\n" <>
  "            unsafe { *(r.ptr.0.add(r.vtable.data_offset as usize + d.offset as usize) as *mut Option<perceus_ptr::PerceusPtr<Vec<UnknownType>>>) = sv; }\n" <>
  "            Ok(())\n" <>
  "        }\n" <>
  "        _ => Err(value),\n" <>
  "    }\n" <>
  "}\n\n" <>
  "#[inline(never)]\n" <>
  "unsafe fn __purust_v_set_or_widen_desc(r: &mut PurustRecord, name: &str, mut value: Value) -> Option<Value> {\n" <>
  "    for d in r.vtable.fields_desc {\n" <>
  "        if d.name == name {\n" <>
  "            match unsafe { __purust_desc_write_slot(r, d, value) } {\n" <>
  "                Ok(()) => return None,\n" <>
  "                Err(v) => { value = v; break; }\n" <>
  "            }\n" <>
  "        }\n" <>
  "    }\n" <>
  "    let mut fields = r.fields();\n" <>
  "    fields.insert(name.to_owned(), value);\n" <>
  "    Some(Value::DynamicRecord(perceus_ptr::PerceusPtr::new(fields)))\n" <>
  "}\n\n" <>
  "#[cold] #[inline(never)]\n" <>
  "pub unsafe fn __purust_desc_materialize(resolved: &Value, dst: *mut u8, desc: &[RecordFieldDesc]) {\n" <>
  "    for d in desc {\n" <>
  "        let raw = resolved.__purust_get_field(d.name);\n" <>
  "        let fp = unsafe { dst.add(d.offset as usize) };\n" <>
  "        match d.tag {\n" <>
  "            RecordFieldTag::Value => unsafe { *(fp as *mut Option<Value>) = raw; },\n" <>
  "            RecordFieldTag::Int => unsafe { *(fp as *mut i32) = raw.map(|v| v.into_int()).unwrap_or_default() as i32; },\n" <>
  "            RecordFieldTag::Number => unsafe { *(fp as *mut f64) = raw.map(|v| v.into_number()).unwrap_or_default(); },\n" <>
  "            RecordFieldTag::Float32 => unsafe { *(fp as *mut f32) = raw.map(|v| v.into_float32()).unwrap_or_default(); },\n" <>
  "            RecordFieldTag::Bool => unsafe { *(fp as *mut bool) = raw.map(|v| v.into_bool()).unwrap_or_default(); },\n" <>
  "            RecordFieldTag::Char => unsafe { *(fp as *mut char) = raw.map(|v| v.into_char()).unwrap_or_default(); },\n" <>
  (if hasValueEnums then
    "            RecordFieldTag::ValueEnum(id) => unsafe { *(fp as *mut u8) = raw.and_then(|v| __purust_unbox_value_enum(id as usize, &v)).unwrap_or(0u8); },\n"
  else
    "            RecordFieldTag::ValueEnum(_) => unreachable!(),\n") <>
  "            RecordFieldTag::String => unsafe { *(fp as *mut PursString) = raw.map(|v| v.into_purs_string()).unwrap_or_default(); },\n" <>
  "            RecordFieldTag::Perceus => unsafe { *(fp as *mut Option<PurustPerceus>) = raw.map(|v| v.into_purust_perceus()); },\n" <>
  "            RecordFieldTag::BoxedArray => unsafe { *(fp as *mut Option<perceus_ptr::PerceusPtr<Vec<UnknownType>>>) = raw.and_then(|v| v.into_boxed_array_opt()); },\n" <>
  "            RecordFieldTag::BoxedRecord(_) => unreachable!(),\n" <>
  "        }\n" <>
  "    }\n" <>
  "}\n\n" <>
  "pub struct RecordVTable {\n" <>
  "    pub drop_unique_rc: unsafe fn(*mut u8, &'static RecordVTable),\n" <>
  "    pub ensure_unique_raw: unsafe fn(&mut *mut u8),\n" <>
  "    pub box_layout: std::alloc::Layout,\n" <>
  "    pub data_offset: u16,\n" <>
  "    pub fields_desc: &'static [RecordFieldDesc],\n" <>
  "    pub fids: &'static [u16],\n" <>
  "    pub freeze_raw: unsafe fn(&PurustRecord),\n" <>
  "    pub freeze_children_raw: unsafe fn(&PurustRecord),\n" <>
  "    pub borrow: for<'a> unsafe fn(&'a PurustRecord, &str) -> Option<std::borrow::Cow<'a, Value>>,\n" <>
  "    pub borrow_id: for<'a> unsafe fn(&'a PurustRecord, u16) -> Option<std::borrow::Cow<'a, Value>>,\n" <>
  "    pub set_or_widen: unsafe fn(&mut PurustRecord, &str, Value) -> Option<Value>,\n" <>
  "    pub fields: unsafe fn(&PurustRecord) -> RecordFields,\n" <>
  "    pub merge_into: unsafe fn(&PurustRecord, &mut RecordFields),\n" <>
  "}\n\n" <>
  "struct SyncRecordPtr(*mut u8);\n" <>
  "unsafe impl Send for SyncRecordPtr {}\n" <>
  "unsafe impl Sync for SyncRecordPtr {}\n\n" <>
  "#[repr(C)]\n" <>
  "pub struct PurustRecord {\n" <>
  "    ptr: SyncRecordPtr,\n" <>
  "    vtable: &'static RecordVTable,\n" <>
  "}\n\n" <>
  "impl PurustRecord {\n" <>
  "    #[inline(always)]\n" <>
  "    pub fn from_perceus<T>(p: perceus_ptr::PerceusPtr<T>, vtable: &'static RecordVTable) -> Self {\n" <>
  "        Self { ptr: SyncRecordPtr(p.into_raw()), vtable }\n" <>
  "    }\n" <>
  "    #[inline(always)]\n" <>
  "    pub unsafe fn from_raw_parts(raw: *mut u8, vtable: &'static RecordVTable) -> Self {\n" <>
  "        Self { ptr: SyncRecordPtr(raw), vtable }\n" <>
  "    }\n" <>
  "    #[inline(always)]\n" <>
  "    pub fn as_raw_u8(&self) -> *mut u8 { self.ptr.0 }\n" <>
  "    #[inline(always)]\n" <>
  "    pub fn identity_ptr(&self) -> usize { self.ptr.0.addr() }\n" <>
  "    #[inline(always)]\n" <>
  "    pub fn ptr_eq(&self, other: &Self) -> bool { self.ptr.0 == other.ptr.0 }\n" <>
  "    #[inline(always)]\n" <>
  "    pub fn is_vtable(&self, vtable: &'static RecordVTable) -> bool { std::ptr::eq(self.vtable, vtable) }\n" <>
  "    #[inline(always)]\n" <>
  "    pub unsafe fn downcast_ref<T>(&self, vtable: &'static RecordVTable) -> Option<&T> {\n" <>
  "        if self.is_vtable(vtable) { Some(unsafe { perceus_ptr::PerceusPtr::<T>::ref_from_raw(self.ptr.0) }) } else { None }\n" <>
  "    }\n" <>
  "    #[inline]\n" <>
  "    pub unsafe fn make_mut<T: Clone>(&mut self, vtable: &'static RecordVTable) -> Option<&mut T> {\n" <>
  "        if self.is_vtable(vtable) { Some(unsafe { perceus_ptr::PerceusPtr::<T>::make_mut_raw(&mut self.ptr.0) }) } else { None }\n" <>
  "    }\n" <>
  "    #[inline]\n" <>
  "    pub unsafe fn try_unique_mut<T>(&mut self, vtable: &'static RecordVTable) -> Option<Result<&mut T, &T>> {\n" <>
  "        if self.is_vtable(vtable) { Some(unsafe { perceus_ptr::PerceusPtr::<T>::try_unique_mut_raw(&mut self.ptr.0) }) } else { None }\n" <>
  "    }\n" <>
  "    #[inline]\n" <>
  "    pub fn borrow(&self, name: &str) -> Option<std::borrow::Cow<'_, Value>> {\n" <>
  "        let desc = self.vtable.fields_desc;\n" <>
  "        if !desc.is_empty() {\n" <>
  "            let base = unsafe { self.ptr.0.add(self.vtable.data_offset as usize) };\n" <>
  "            for d in desc {\n" <>
  "                if d.name == name { return unsafe { __purust_desc_read(base, d) }; }\n" <>
  "            }\n" <>
  "            return None;\n" <>
  "        }\n" <>
  "        unsafe { (self.vtable.borrow)(self, name) }\n" <>
  "    }\n" <>
  "    #[inline]\n" <>
  "    pub fn borrow_id(&self, fid: u16) -> Option<std::borrow::Cow<'_, Value>> {\n" <>
  "        let fids = self.vtable.fids;\n" <>
  "        if !fids.is_empty() {\n" <>
  "            let idx = if fids.len() <= 8 {\n" <>
  "                fids.iter().position(|&x| x == fid)\n" <>
  "            } else {\n" <>
  "                fids.binary_search(&fid).ok()\n" <>
  "            };\n" <>
  "            if let Some(i) = idx {\n" <>
  "                let base = unsafe { self.ptr.0.add(self.vtable.data_offset as usize) };\n" <>
  "                return unsafe { __purust_desc_read(base, self.vtable.fields_desc.get_unchecked(i)) };\n" <>
  "            }\n" <>
  "            return None;\n" <>
  "        }\n" <>
  "        let desc = self.vtable.fields_desc;\n" <>
  "        if !desc.is_empty() {\n" <>
  "            let base = unsafe { self.ptr.0.add(self.vtable.data_offset as usize) };\n" <>
  "            for d in desc {\n" <>
  "                if d.fid == fid { return unsafe { __purust_desc_read(base, d) }; }\n" <>
  "            }\n" <>
  "            return None;\n" <>
  "        }\n" <>
  "        unsafe { (self.vtable.borrow_id)(self, fid) }\n" <>
  "    }\n" <>
  "    #[inline]\n" <>
  "    pub fn set_or_widen(&mut self, name: &str, value: Value) -> Option<Value> {\n" <>
  "        unsafe { (self.vtable.set_or_widen)(self, name, value) }\n" <>
  "    }\n" <>
  "    #[inline]\n" <>
  "    pub fn set_or_widen_id(&mut self, fid: u16, name: &str, mut value: Value) -> Option<Value> {\n" <>
  "        let fids = self.vtable.fids;\n" <>
  "        if !fids.is_empty() {\n" <>
  "            let idx = if fids.len() <= 8 {\n" <>
  "                fids.iter().position(|&x| x == fid)\n" <>
  "            } else {\n" <>
  "                fids.binary_search(&fid).ok()\n" <>
  "            };\n" <>
  "            if let Some(i) = idx {\n" <>
  "                let d = unsafe { self.vtable.fields_desc.get_unchecked(i) };\n" <>
  "                match unsafe { __purust_desc_write_slot(self, d, value) } {\n" <>
  "                    Ok(()) => return None,\n" <>
  "                    Err(v) => { value = v; }\n" <>
  "                }\n" <>
  "            }\n" <>
  "            return self.set_or_widen(name, value);\n" <>
  "        }\n" <>
  "        let desc = self.vtable.fields_desc;\n" <>
  "        if !desc.is_empty() {\n" <>
  "            for d in desc {\n" <>
  "                if d.fid == fid {\n" <>
  "                    match unsafe { __purust_desc_write_slot(self, d, value) } {\n" <>
  "                        Ok(()) => return None,\n" <>
  "                        Err(v) => { value = v; break; }\n" <>
  "                    }\n" <>
  "                }\n" <>
  "            }\n" <>
  "            return self.set_or_widen(name, value);\n" <>
  "        }\n" <>
  "        self.set_or_widen(name, value)\n" <>
  "    }\n" <>
  "    #[inline]\n" <>
  "    pub fn fields(&self) -> RecordFields {\n" <>
  "        unsafe { (self.vtable.fields)(self) }\n" <>
  "    }\n" <>
  "    #[inline]\n" <>
  "    pub fn merge_into(&self, fields: &mut RecordFields) {\n" <>
  "        unsafe { (self.vtable.merge_into)(self, fields) }\n" <>
  "    }\n" <>
  "    #[inline(always)]\n" <>
  "    pub fn freeze_record_immortal(&self) {\n" <>
  "        unsafe { (self.vtable.freeze_raw)(self) }\n" <>
  "    }\n" <>
  "    #[cold]\n" <>
  "    #[inline(never)]\n" <>
  "    pub fn freeze_children_cold(&self) {\n" <>
  "        unsafe { (self.vtable.freeze_children_raw)(self) }\n" <>
  "    }\n" <>
  "    #[inline(never)]\n" <>
  "    fn drop_non_immortal(&mut self, cur: u32) {\n" <>
  "        if !unsafe { perceus_ptr::dec_non_immortal_raw_u32_inline(self.ptr.0, cur) } {\n" <>
  "            unsafe { (self.vtable.drop_unique_rc)(self.ptr.0, self.vtable); }\n" <>
  "        }\n" <>
  "    }\n" <>
  "}\n\n" <>
  "impl Clone for PurustRecord {\n" <>
  "    #[inline(always)]\n" <>
  "    fn clone(&self) -> Self {\n" <>
  "        if unsafe { perceus_ptr::inc_raw_u32_promoted(self.ptr.0) } {\n" <>
  "            self.freeze_children_cold();\n" <>
  "        }\n" <>
  "        Self { ptr: SyncRecordPtr(self.ptr.0), vtable: self.vtable }\n" <>
  "    }\n" <>
  "}\n\n"
