-- | Core `impl Value` unboxing, array, and string methods for `purust_core`.
module Purust.CodeGen.Prelude.ValueImpl
  ( valueCoreMethodsSource
  ) where

import Prelude

valueCoreMethodsSource :: String -> String
valueCoreMethodsSource funcUnwraps =
  "    #[inline]\n" <>
  "    pub fn mk_typed_func_lazy<F: PurustFuncRaw, D: Fn(F) -> Value + Copy + 'static>(typed: F, _make_dyn: D) -> Value {\n" <>
  "        const { assert!(std::mem::size_of::<D>() == 0); }\n" <>
  "        if let Some(ptr) = typed.as_static_raw() {\n" <>
  "            unsafe fn make_dyn_static<F: PurustFuncRaw, D: Fn(F) -> Value + Copy + 'static>(ptr: *const ()) -> Value {\n" <>
  "                let d: D = unsafe { std::mem::MaybeUninit::zeroed().assume_init() };\n" <>
  "                d(unsafe { F::from_static_raw(ptr) })\n" <>
  "            }\n" <>
  "            let vt: &'static StaticTypedFuncVTable = const { &StaticTypedFuncVTable {\n" <>
  "                type_id: std::any::TypeId::of::<F>(),\n" <>
  "                make_dynamic: make_dyn_static::<F, D>,\n" <>
  "            } };\n" <>
  "            return Value::StaticTypedFunc(StaticTypedFunc { ptr, vtable: vt });\n" <>
  "        }\n" <>
  "        unsafe fn make_dyn_boxed<F: PurustFuncRaw, D: Fn(F) -> Value + Copy + 'static>(words: (*const (), *const ())) -> Value {\n" <>
  "            let d: D = unsafe { std::mem::MaybeUninit::zeroed().assume_init() };\n" <>
  "            d(unsafe { F::clone_raw_words(words) })\n" <>
  "        }\n" <>
  "        let vt: &'static TypedFuncVTable = const { &TypedFuncVTable {\n" <>
  "            type_id: std::any::TypeId::of::<F>(),\n" <>
  "            drop_raw: F::drop_raw_words,\n" <>
  "            make_dynamic: make_dyn_boxed::<F, D>,\n" <>
  "        } };\n" <>
  "        Value::TypedFunc(perceus_ptr::PerceusPtr::new(TypedFuncBox {\n" <>
  "            words: typed.into_raw_words(),\n" <>
  "            vtable: vt,\n" <>
  "            dynamic: std::sync::OnceLock::new(),\n" <>
  "        }))\n" <>
  "    }\n" <>
  "    #[inline]\n" <>
  "    pub fn try_unwrap_typed_func<F: PurustFuncRaw>(&self) -> Option<F> {\n" <>
  "        match self {\n" <>
  "            Value::StaticTypedFunc(sf) => {\n" <>
  "                if sf.vtable.type_id == std::any::TypeId::of::<F>() {\n" <>
  "                    return Some(unsafe { F::from_static_raw(sf.ptr) });\n" <>
  "                }\n" <>
  "            }\n" <>
  "            Value::TypedFunc(b) => {\n" <>
  "                if b.vtable.type_id == std::any::TypeId::of::<F>() {\n" <>
  "                    return Some(unsafe { F::clone_raw_words(b.words) });\n" <>
  "                }\n" <>
  "            }\n" <>
  "            _ => {}\n" <>
  "        }\n" <>
  "        self.try_unwrap_typed_func_slow::<F>()\n" <>
  "    }\n" <>
  "    #[cold]\n" <>
  "    #[inline(never)]\n" <>
  "    fn try_unwrap_typed_func_slow<F: PurustFuncRaw>(&self) -> Option<F> {\n" <>
  "        match self.resolve() {\n" <>
  "            Value::StaticTypedFunc(sf) if sf.vtable.type_id == std::any::TypeId::of::<F>() => Some(unsafe { F::from_static_raw(sf.ptr) }),\n" <>
  "            Value::TypedFunc(b) if b.vtable.type_id == std::any::TypeId::of::<F>() => Some(unsafe { F::clone_raw_words(b.words) }),\n" <>
  "            _ => None,\n" <>
  "        }\n" <>
  "    }\n" <>
  "    #[inline]\n" <>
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
  "    pub fn into_unit(self) {\n" <>
  "        if matches!(self, Value::Unit) { std::mem::forget(self); return; }\n" <>
  "        self.into_unit_slow();\n" <>
  "    }\n" <>
  "    #[cold]\n    #[inline(never)]\n" <>
  "    fn into_unit_slow(self) { self.unwrap_unit(); }\n" <>
  "    #[inline(always)]\n" <>
  "    pub fn unwrap_int(&self) -> i64 {\n" <>
  "        if let Value::Int(v) = self { *v } else { self.unwrap_int_slow() }\n" <>
  "    }\n" <>
  "    #[inline(always)]\n" <>
  "    pub fn into_int(self) -> i64 {\n" <>
  "        if let Value::Int(v) = self { std::mem::forget(self); return v; }\n" <>
  "        self.into_int_slow()\n" <>
  "    }\n" <>
  "    #[cold]\n    #[inline(never)]\n" <>
  "    fn into_int_slow(self) -> i64 { self.unwrap_int_slow() }\n" <>
  "    #[cold]\n" <>
  "    #[inline(never)]\n" <>
  "    pub fn unwrap_int_slow(&self) -> i64 {\n" <>
  "        if let Value::Int(v) = self.resolve() { *v } else { panic!(\"Expected Int\"); }\n" <>
  "    }\n" <>
  "    #[inline(always)]\n" <>
  "    pub fn unwrap_number(&self) -> f64 {\n" <>
  "        if let Value::Number(v) = self { *v } else { self.unwrap_number_slow() }\n" <>
  "    }\n" <>
  "    #[inline(always)]\n" <>
  "    pub fn into_number(self) -> f64 {\n" <>
  "        if let Value::Number(v) = self { std::mem::forget(self); return v; }\n" <>
  "        self.into_number_slow()\n" <>
  "    }\n" <>
  "    #[cold]\n    #[inline(never)]\n" <>
  "    fn into_number_slow(self) -> f64 { self.unwrap_number_slow() }\n" <>
  "    #[cold]\n" <>
  "    #[inline(never)]\n" <>
  "    fn unwrap_number_slow(&self) -> f64 {\n" <>
  "        // Foreign numbers can originate from a native PureScript Int.\n" <>
  "        match self.resolve() { Value::Number(v) => *v, Value::Float32(v) => *v as f64, Value::Int(v) => *v as f64, _ => panic!(\"Expected Number\") }\n" <>
  "    }\n" <>
  "    #[inline(always)]\n    pub fn unwrap_float32(&self) -> f32 { if let Value::Float32(v) = self { *v } else { self.unwrap_float32_slow() } }\n" <>
  "    #[inline(always)]\n    pub fn into_float32(self) -> f32 { if let Value::Float32(v) = self { std::mem::forget(self); return v; } self.into_float32_slow() }\n" <>
  "    #[cold]\n    #[inline(never)]\n    fn into_float32_slow(self) -> f32 { self.unwrap_float32_slow() }\n" <>
  "    #[cold]\n    #[inline(never)]\n    fn unwrap_float32_slow(&self) -> f32 { match self.resolve() { Value::Float32(v) => *v, Value::Number(v) => *v as f32, Value::Int(v) => *v as f32, _ => panic!(\"Expected Float32\") } }\n" <>
  "    #[inline(always)]\n" <>
  "    pub fn unwrap_bool(&self) -> bool {\n" <>
  "        if let Value::Bool(v) = self { *v } else { self.unwrap_bool_slow() }\n" <>
  "    }\n" <>
  "    #[inline(always)]\n" <>
  "    pub fn into_bool(self) -> bool {\n" <>
  "        if let Value::Bool(v) = self { std::mem::forget(self); return v; }\n" <>
  "        self.into_bool_slow()\n" <>
  "    }\n" <>
  "    #[cold]\n    #[inline(never)]\n" <>
  "    fn into_bool_slow(self) -> bool { self.unwrap_bool_slow() }\n" <>
  "    #[cold]\n" <>
  "    #[inline(never)]\n" <>
  "    fn unwrap_bool_slow(&self) -> bool {\n" <>
  "        if let Value::Bool(v) = self.resolve() { *v } else { panic!(\"Expected Bool\"); }\n" <>
  "    }\n" <>
  "    #[inline]\n" <>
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
  "    #[inline]\n" <>
  "    pub fn str_cu_length(&self) -> i64 {\n" <>
  "        if let Value::SharedString(v) = self { return v.cu_len(); }\n" <>
  "        self.str_cu_length_slow()\n" <>
  "    }\n" <>
  "    #[inline]\n" <>
  "    pub fn into_str_cu_length(self) -> i64 {\n" <>
  "        if let Value::SharedString(ref v) = self { return v.cu_len(); }\n" <>
  "        self.into_str_cu_length_slow()\n" <>
  "    }\n" <>
  "    #[cold]\n" <>
  "    #[inline(never)]\n" <>
  "    fn into_str_cu_length_slow(self) -> i64 {\n" <>
  "        self.str_cu_length_slow()\n" <>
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
  "    #[inline]\n" <>
  "    pub fn str_cp_length(&self) -> i64 {\n" <>
  "        if let Value::SharedString(v) = self { return v.cp_len(); }\n" <>
  "        self.str_cp_length_slow()\n" <>
  "    }\n" <>
  "    #[cold]\n" <>
  "    #[inline(never)]\n" <>
  "    fn str_cp_length_slow(&self) -> i64 {\n" <>
  "        match self.resolve() {\n" <>
  "            Value::SharedString(v) => v.cp_len(),\n" <>
  "            Value::String(v) => str_cp_length(v.as_str()),\n" <>
  "            _ => panic!(\"Expected String\"),\n" <>
  "        }\n" <>
  "    }\n" <>
  "    #[inline]\n" <>
  "    pub fn str_is_ascii_fast(&self) -> bool {\n" <>
  "        match self {\n" <>
  "            Value::SharedString(v) => v.is_ascii_fast(),\n" <>
  "            Value::String(v) => v.is_ascii(),\n" <>
  "            _ => self.unwrap_string_ref().is_ascii(),\n" <>
  "        }\n" <>
  "    }\n" <>
  "    #[inline]\n" <>
  "    pub fn call_effect_ref(&self) -> UnknownType {\n" <>
  "        match self {\n" <>
  "            Value::Func1(f) => f.invoke(Value::Unit),\n" <>
  "            _ => self.call_effect_slow(),\n" <>
  "        }\n" <>
  "    }\n" <>
  "    #[cold]\n" <>
  "    #[inline(never)]\n" <>
  "    fn call_effect_slow(&self) -> UnknownType {\n" <>
  "        match self.resolve() {\n" <>
  "            Value::Func1(f) => f(Value::Unit),\n" <>
  "            Value::TypedFunc(b) => match b.get_dynamic().resolve() {\n" <>
  "                Value::Func1(f) => f(Value::Unit),\n" <>
  "                _ => self.clone(),\n" <>
  "            },\n" <>
  "            Value::StaticTypedFunc(sf) => match unsafe { (sf.vtable.make_dynamic)(sf.ptr) }.resolve() {\n" <>
  "                Value::Func1(f) => f(Value::Unit),\n" <>
  "                _ => self.clone(),\n" <>
  "            },\n" <>
  "            Value::Record_a(r) => match r.call.as_ref() {\n" <>
  "                Some(f) => f(Value::Unit),\n" <>
  "                None => self.clone(),\n" <>
  "            },\n" <>
  "            other => other.clone(),\n" <>
  "        }\n" <>
  "    }\n" <>
  "    #[inline]\n" <>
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
  "    #[inline]\n" <>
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
  "    #[inline]\n" <>
  "    pub fn into_string(self) -> String {\n" <>
  "        let mut this = std::mem::ManuallyDrop::new(self);\n" <>
  "        match &mut *this {\n" <>
  "            Value::String(v) => unsafe { std::ptr::read(v) },\n" <>
  "            Value::SharedString(v) => unsafe { std::ptr::read(v) }.into_std_string(),\n" <>
  "            _ => std::mem::ManuallyDrop::into_inner(this).into_string_slow(),\n" <>
  "        }\n" <>
  "    }\n" <>
  "    #[cold]\n" <>
  "    #[inline(never)]\n" <>
  "    fn into_string_slow(self) -> String { self.unwrap_string_slow() }\n" <>
  "    #[inline]\n" <>
  "    pub fn unwrap_purs_string(&self) -> PursString {\n" <>
  "        match self {\n" <>
  "            Value::SharedString(v) => v.clone(),\n" <>
  "            Value::String(v) => PursString::from_str_slice(v.as_str()),\n" <>
  "            _ => self.unwrap_purs_string_slow(),\n" <>
  "        }\n" <>
  "    }\n" <>
  "    #[cold]\n" <>
  "    #[inline(never)]\n" <>
  "    fn unwrap_purs_string_slow(&self) -> PursString {\n" <>
  "        match self.resolve() {\n" <>
  "            Value::SharedString(v) => v.clone(),\n" <>
  "            Value::String(v) => PursString::from_str_slice(v.as_str()),\n" <>
  "            _ => panic!(\"Expected String\"),\n" <>
  "        }\n" <>
  "    }\n" <>
  "    #[inline]\n" <>
  "    pub fn into_purs_string(self) -> PursString {\n" <>
  "        let mut this = std::mem::ManuallyDrop::new(self);\n" <>
  "        match &mut *this {\n" <>
  "            Value::SharedString(v) => unsafe { std::ptr::read(v) },\n" <>
  "            Value::String(v) => PursString::from_std_string(unsafe { std::ptr::read(v) }),\n" <>
  "            _ => std::mem::ManuallyDrop::into_inner(this).into_purs_string_slow(),\n" <>
  "        }\n" <>
  "    }\n" <>
  "    #[cold]\n" <>
  "    #[inline(never)]\n" <>
  "    fn into_purs_string_slow(self) -> PursString { self.unwrap_purs_string_slow() }\n" <>
  "    #[inline(always)]\n" <>
  "    pub fn unwrap_char(&self) -> char {\n" <>
  "        if let Value::Char(v) = self { *v } else { self.unwrap_char_slow() }\n" <>
  "    }\n" <>
  "    #[inline(always)]\n" <>
  "    pub fn into_char(self) -> char {\n" <>
  "        if let Value::Char(v) = self { std::mem::forget(self); return v; }\n" <>
  "        self.into_char_slow()\n" <>
  "    }\n" <>
  "    #[cold]\n    #[inline(never)]\n" <>
  "    fn into_char_slow(self) -> char { self.unwrap_char_slow() }\n" <>
  "    #[cold]\n" <>
  "    #[inline(never)]\n" <>
  "    fn unwrap_char_slow(&self) -> char {\n" <>
  "        if let Value::Char(v) = self.resolve() { *v } else { panic!(\"Expected Char\"); }\n" <>
  "    }\n" <>
  -- An `Array Int` may keep its elements unboxed. Consumers that accept both
  -- representations go through the accessors and iterators below; the rest
  -- keep working through the boxed conversion in `unwrap_array`.
  "    pub fn unwrap_array(&self) -> perceus_ptr::PerceusPtr<Vec<UnknownType>> {\n" <>
  "        match self.resolve() {\n" <>
  "            Value::EmptyArray => perceus_ptr::PerceusPtr::new(Vec::new()),\n" <>
  "            Value::Array(v) => v.clone(),\n" <>
  "            Value::Int32Array(v) => perceus_ptr::PerceusPtr::new(v.iter().map(|&x| Value::Int(x as i64)).collect()),\n" <>
  "            Value::IntArray(v) => perceus_ptr::PerceusPtr::new(v.iter().map(|x| Value::Int(*x)).collect()),\n" <>
  "            Value::NumberArray(v) => perceus_ptr::PerceusPtr::new(v.iter().map(|x| Value::Number(*x)).collect()),\n" <>
  "            Value::Float32Array(v) => perceus_ptr::PerceusPtr::new(v.iter().map(|x| Value::Float32(*x)).collect()),\n" <>
  "            Value::NativeArray(v) => perceus_ptr::PerceusPtr::new((0..v.len()).map(|index| native_array_item(v, index)).collect()),\n" <>
  "            _ => panic!(\"Expected Array\"),\n" <>
  "        }\n" <>
  "    }\n" <>
  "    #[inline]\n" <>
  "    pub fn into_boxed_array_opt(self) -> Option<perceus_ptr::PerceusPtr<Vec<UnknownType>>> {\n" <>
  "        let this = std::mem::ManuallyDrop::new(self);\n" <>
  "        match &*this {\n" <>
  "            Value::EmptyArray => None,\n" <>
  "            Value::Array(v) => Some(unsafe { std::ptr::read(v) }),\n" <>
  "            _ => std::mem::ManuallyDrop::into_inner(this).into_boxed_array_opt_slow(),\n" <>
  "        }\n" <>
  "    }\n" <>
  "    #[cold]\n" <>
  "    #[inline(never)]\n" <>
  "    fn into_boxed_array_opt_slow(self) -> Option<perceus_ptr::PerceusPtr<Vec<UnknownType>>> {\n" <>
  "        match self.resolve() {\n" <>
  "            Value::EmptyArray => None,\n" <>
  "            Value::Array(v) => Some(v.clone()),\n" <>
  "            Value::Int32Array(v) => if v.is_empty() { None } else { Some(perceus_ptr::PerceusPtr::new(v.iter().map(|&x| Value::Int(x as i64)).collect())) },\n" <>
  "            Value::IntArray(v) => if v.is_empty() { None } else { Some(perceus_ptr::PerceusPtr::new(v.iter().map(|x| Value::Int(*x)).collect())) },\n" <>
  "            Value::NumberArray(v) => if v.is_empty() { None } else { Some(perceus_ptr::PerceusPtr::new(v.iter().map(|x| Value::Number(*x)).collect())) },\n" <>
  "            Value::Float32Array(v) => if v.is_empty() { None } else { Some(perceus_ptr::PerceusPtr::new(v.iter().map(|x| Value::Float32(*x)).collect())) },\n" <>
  "            Value::NativeArray(v) => if v.len() == 0 { None } else { Some(perceus_ptr::PerceusPtr::new((0..v.len()).map(|index| native_array_item(v, index)).collect())) },\n" <>
  "            _ => panic!(\"Expected Array\"),\n" <>
  "        }\n" <>
  "    }\n" <>
  "    #[inline(always)]\n" <>
  "    pub fn from_boxed_array_opt(v: Option<perceus_ptr::PerceusPtr<Vec<UnknownType>>>) -> Value {\n" <>
  "        match v { None => Value::EmptyArray, Some(p) => Value::Array(p) }\n" <>
  "    }\n" <>
  "    #[inline(always)]\n" <>
  "    pub fn from_boxed_array_opt_ref(v: &Option<perceus_ptr::PerceusPtr<Vec<UnknownType>>>) -> Value {\n" <>
  "        match v { None => Value::EmptyArray, Some(p) => Value::Array(p.clone()) }\n" <>
  "    }\n" <>
  "    #[inline]\n" <>
  "    pub fn is_array(&self) -> bool {\n" <>
  "        matches!(self.resolve(), Value::EmptyArray | Value::Array(_) | Value::Int32Array(_) | Value::IntArray(_) | Value::NumberArray(_) | Value::Float32Array(_) | Value::NativeArray(_))\n" <>
  "    }\n" <>
  "    #[inline(always)]\n" <>
  "    pub fn int32_array(&self) -> Option<perceus_ptr::PerceusPtr<Vec<i32>>> {\n" <>
  "        match self.resolve() { Value::Int32Array(v) => Some(v.clone()), _ => None }\n" <>
  "    }\n" <>
  "    #[inline(always)]\n" <>
  "    pub fn int32_array_now(&self) -> Option<perceus_ptr::PerceusPtr<Vec<i32>>> {\n" <>
  "        match self { Value::Int32Array(v) => Some(v.clone()), _ => None }\n" <>
  "    }\n" <>
  "    #[inline(always)]\n    pub fn int32_array_slice_now(&self) -> Option<&[i32]> { match self { Value::EmptyArray => Some(&[]), Value::Int32Array(v) => Some(v.as_slice()), _ => None } }\n" <>
  "    #[inline(always)]\n    pub fn int_array(&self) -> Option<perceus_ptr::PerceusPtr<Vec<i64>>> { match self.resolve() { Value::IntArray(v) => Some(v.clone()), _ => None } }\n" <>
  -- The same view without walking thunks: a dispatch must not force a value
  -- the program would not otherwise have forced.
  "    #[inline(always)]\n    pub fn int_array_now(&self) -> Option<perceus_ptr::PerceusPtr<Vec<i64>>> { match self { Value::IntArray(v) => Some(v.clone()), _ => None } }\n" <>
  "    #[inline(always)]\n    pub fn int_array_slice_now(&self) -> Option<&[i64]> { match self { Value::EmptyArray => Some(&[]), Value::IntArray(v) => Some(v.as_slice()), _ => None } }\n" <>
  "    #[inline(always)]\n    pub fn number_array(&self) -> Option<perceus_ptr::PerceusPtr<Vec<f64>>> { match self.resolve() { Value::NumberArray(v) => Some(v.clone()), _ => None } }\n" <>
  "    #[inline(always)]\n    pub fn number_array_now(&self) -> Option<perceus_ptr::PerceusPtr<Vec<f64>>> { match self { Value::NumberArray(v) => Some(v.clone()), _ => None } }\n" <>
  "    #[inline(always)]\n    pub fn number_array_slice_now(&self) -> Option<&[f64]> { match self { Value::EmptyArray => Some(&[]), Value::NumberArray(v) => Some(v.as_slice()), _ => None } }\n" <>
  "    #[inline(always)]\n    pub fn float32_array_slice_now(&self) -> Option<&[f32]> { match self { Value::EmptyArray => Some(&[]), Value::Float32Array(v) => Some(v.as_slice()), _ => None } }\n" <>
  "    #[inline(always)]\n    pub fn boxed_array_now(&self) -> Option<perceus_ptr::PerceusPtr<Vec<UnknownType>>> { match self { Value::Array(v) => Some(v.clone()), _ => None } }\n" <>
  "    #[inline(always)]\n    pub fn boxed_array_slice_now(&self) -> Option<&[UnknownType]> { match self { Value::EmptyArray => Some(&[]), Value::Array(v) => Some(v.as_slice()), _ => None } }\n" <>
  -- Libraries that inspect the raw element vector convert an IntArray on
  -- demand; the boxed buffer is a fresh copy because those callers index or
  -- mutate it directly.
  "    pub fn boxed_array_view(&self) -> Option<perceus_ptr::PerceusPtr<Vec<UnknownType>>> {\n" <>
  "        match self.resolve() {\n" <>
  "            Value::EmptyArray => Some(perceus_ptr::PerceusPtr::new(Vec::new())),\n" <>
  "            Value::Array(v) => Some(v.clone()),\n" <>
  "            Value::Int32Array(v) => Some(perceus_ptr::PerceusPtr::new(v.iter().map(|&x| Value::Int(x as i64)).collect())),\n" <>
  "            Value::IntArray(v) => Some(perceus_ptr::PerceusPtr::new(v.iter().map(|x| Value::Int(*x)).collect())),\n" <>
  "            Value::NumberArray(v) => Some(perceus_ptr::PerceusPtr::new(v.iter().map(|x| Value::Number(*x)).collect())),\n" <>
  "            Value::Float32Array(v) => Some(perceus_ptr::PerceusPtr::new(v.iter().map(|x| Value::Float32(*x)).collect())),\n" <>
  "            Value::NativeArray(_) => Some(self.unwrap_array()),\n" <>
  "            _ => None,\n" <>
  "        }\n" <>
  "    }\n" <>
  -- Borrowing accessors: a length or element read must not clone the backing
  -- buffer reference, which would touch the refcount on every access.
  "    #[inline]\n" <>
  "    pub fn array_len(&self) -> usize {\n" <>
  "        match self {\n" <>
  "            Value::EmptyArray => 0,\n" <>
  "            Value::Array(v) => v.len(),\n" <>
  "            Value::Int32Array(v) => v.len(),\n" <>
  "            Value::IntArray(v) => v.len(),\n" <>
  "            Value::NumberArray(v) => v.len(),\n" <>
  "            _ => self.array_len_slow(),\n" <>
  "        }\n" <>
  "    }\n" <>
  "    #[cold]\n" <>
  "    #[inline(never)]\n" <>
  "    fn array_len_slow(&self) -> usize {\n" <>
  "        match self.resolve() { Value::EmptyArray => 0, Value::Array(v) => v.len(), Value::Int32Array(v) => v.len(), Value::IntArray(v) => v.len(), Value::NumberArray(v) => v.len(), Value::Float32Array(v) => v.len(), Value::NativeArray(v) => v.len(), _ => panic!(\"Expected Array\") }\n" <>
  "    }\n" <>
  "    #[inline]\n" <>
  "    pub fn array_get(&self, index: usize) -> UnknownType {\n" <>
  "        if let Value::Array(v) = self {\n" <>
  "            if let Some(el) = v.get(index) { return el.clone(); }\n" <>
  "        }\n" <>
  "        self.array_get_slow(index)\n" <>
  "    }\n" <>
  "    #[cold]\n" <>
  "    #[inline(never)]\n" <>
  "    fn array_get_slow(&self, index: usize) -> UnknownType {\n" <>
  "        match self.resolve() {\n" <>
  "            Value::EmptyArray => panic!(\"Array index out of bounds\"),\n" <>
  "            Value::Array(v) => v[index].clone(),\n" <>
  "            Value::Int32Array(v) => Value::Int(v[index] as i64),\n" <>
  "            Value::IntArray(v) => Value::Int(v[index]),\n" <>
  "            Value::NumberArray(v) => Value::Number(v[index]),\n" <>
  "            Value::Float32Array(v) => Value::Float32(v[index]),\n" <>
  "            Value::NativeArray(v) => native_array_item(v, index),\n" <>
  "            _ => panic!(\"Expected Array\"),\n" <>
  "        }\n" <>
  "    }\n" <>
  "    #[inline]\n" <>
  "    pub fn array_get_opt(&self, index: i64) -> Option<UnknownType> {\n" <>
  "        if index < 0 { return None; }\n" <>
  "        let idx = index as usize;\n" <>
  "        match self {\n" <>
  "            Value::EmptyArray => None,\n" <>
  "            Value::Array(v) => v.get(idx).cloned(),\n" <>
  "            _ => self.array_get_opt_slow(idx),\n" <>
  "        }\n" <>
  "    }\n" <>
  "    #[cold]\n" <>
  "    #[inline(never)]\n" <>
  "    fn array_get_opt_slow(&self, idx: usize) -> Option<UnknownType> {\n" <>
  "        match self.resolve() {\n" <>
  "            Value::EmptyArray => None,\n" <>
  "            Value::Array(v) => v.get(idx).cloned(),\n" <>
  "            Value::Int32Array(v) => v.get(idx).map(|&n| Value::Int(n as i64)),\n" <>
  "            Value::IntArray(v) => v.get(idx).map(|&n| Value::Int(n)),\n" <>
  "            Value::NumberArray(v) => v.get(idx).map(|&n| Value::Number(n)),\n" <>
  "            Value::Float32Array(v) => v.get(idx).map(|&n| Value::Float32(n)),\n" <>
  "            Value::NativeArray(v) => if idx < v.len() { Some(native_array_item(v, idx)) } else { None },\n" <>
  "            _ => panic!(\"Expected Array\"),\n" <>
  "        }\n" <>
  "    }\n" <>
  "    #[inline]\n" <>
  "    pub fn array_get_cow(&self, index: i64) -> Option<std::borrow::Cow<'_, UnknownType>> {\n" <>
  "        if index < 0 { return None; }\n" <>
  "        let idx = index as usize;\n" <>
  "        match self {\n" <>
  "            Value::EmptyArray => None,\n" <>
  "            Value::Array(v) => v.get(idx).map(std::borrow::Cow::Borrowed),\n" <>
  "            _ => self.array_get_cow_slow(idx),\n" <>
  "        }\n" <>
  "    }\n" <>
  "    #[cold]\n" <>
  "    #[inline(never)]\n" <>
  "    fn array_get_cow_slow(&self, idx: usize) -> Option<std::borrow::Cow<'_, UnknownType>> {\n" <>
  "        match self.resolve() {\n" <>
  "            Value::EmptyArray => None,\n" <>
  "            Value::Array(v) => v.get(idx).map(std::borrow::Cow::Borrowed),\n" <>
  "            Value::Int32Array(v) => v.get(idx).map(|&n| std::borrow::Cow::Owned(Value::Int(n as i64))),\n" <>
  "            Value::IntArray(v) => v.get(idx).map(|&n| std::borrow::Cow::Owned(Value::Int(n))),\n" <>
  "            Value::NumberArray(v) => v.get(idx).map(|&n| std::borrow::Cow::Owned(Value::Number(n))),\n" <>
  "            Value::Float32Array(v) => v.get(idx).map(|&n| std::borrow::Cow::Owned(Value::Float32(n))),\n" <>
  "            Value::NativeArray(v) => if idx < v.len() { Some(std::borrow::Cow::Owned(native_array_item(v, idx))) } else { None },\n" <>
  "            _ => panic!(\"Expected Array\"),\n" <>
  "        }\n" <>
  "    }\n" <>
  "    #[inline]\n" <>
  "    pub fn array_get_str_cow(&self, index: i64) -> Option<std::borrow::Cow<'_, str>> {\n" <>
  "        if index < 0 { return None; }\n" <>
  "        let idx = index as usize;\n" <>
  "        match self {\n" <>
  "            Value::EmptyArray => None,\n" <>
  "            Value::Array(v) => v.get(idx).map(|el| std::borrow::Cow::Borrowed(el.unwrap_string_ref())),\n" <>
  "            _ => self.array_get_str_cow_slow(idx),\n" <>
  "        }\n" <>
  "    }\n" <>
  "    #[cold]\n" <>
  "    #[inline(never)]\n" <>
  "    fn array_get_str_cow_slow(&self, idx: usize) -> Option<std::borrow::Cow<'_, str>> {\n" <>
  "        match self.resolve() {\n" <>
  "            Value::EmptyArray => None,\n" <>
  "            Value::Array(v) => v.get(idx).map(|el| std::borrow::Cow::Borrowed(el.unwrap_string_ref())),\n" <>
  "            Value::NativeArray(v) => if idx < v.len() { Some(std::borrow::Cow::Owned(native_array_item(v, idx).into_string())) } else { None },\n" <>
  "            _ => panic!(\"Expected Array\"),\n" <>
  "        }\n" <>
  "    }\n" <>
  "    #[inline]\n" <>
  "    pub fn array_get_str_eq(&self, index: usize, target: &str) -> bool {\n" <>
  "        if let Value::Array(v) = self {\n" <>
  "            if let Some(el) = v.get(index) { return el.unwrap_string_ref() == target; }\n" <>
  "        }\n" <>
  "        self.array_get_str_eq_slow(index, target)\n" <>
  "    }\n" <>
  "    #[cold]\n" <>
  "    #[inline(never)]\n" <>
  "    fn array_get_str_eq_slow(&self, index: usize, target: &str) -> bool {\n" <>
  "        match self.resolve() {\n" <>
  "            Value::EmptyArray => panic!(\"Array index out of bounds\"),\n" <>
  "            Value::Array(v) => v[index].unwrap_string_ref() == target,\n" <>
  "            Value::NativeArray(v) => native_array_item(v, index).unwrap_string_ref() == target,\n" <>
  "            _ => panic!(\"Expected Array\"),\n" <>
  "        }\n" <>
  "    }\n" <>
  -- An `Array Int` read that already knows its element representation copies
  -- the integer instead of cloning the boxed element.
  "    #[inline]\n" <>
  "    pub fn array_get_int(&self, index: usize) -> i64 {\n" <>
  "        match self {\n" <>
  "            Value::IntArray(v) => if let Some(&x) = v.get(index) { return x; },\n" <>
  "            Value::Int32Array(v) => if let Some(&x) = v.get(index) { return x as i64; },\n" <>
  "            _ => {}\n" <>
  "        }\n" <>
  "        self.array_get_int_slow(index)\n" <>
  "    }\n" <>
  "    #[cold]\n" <>
  "    #[inline(never)]\n" <>
  "    fn array_get_int_slow(&self, index: usize) -> i64 {\n" <>
  "        match self.resolve() {\n" <>
  "            Value::EmptyArray => panic!(\"Array index out of bounds\"),\n" <>
  "            Value::Array(v) => if let Value::Int(x) = &v[index] { *x } else { panic!(\"Expected Int element\"); },\n" <>
  "            Value::Int32Array(v) => v[index] as i64,\n" <>
  "            Value::IntArray(v) => v[index],\n" <>
  "            Value::NumberArray(v) => v[index] as i64,\n" <>
  "            Value::Float32Array(v) => v[index] as i64,\n" <>
  "            Value::NativeArray(v) => native_array_item(v, index).unwrap_int(),\n" <>
  "            _ => panic!(\"Expected Array\"),\n" <>
  "        }\n" <>
  "    }\n" <>
  "    #[inline]\n" <>
  "    pub fn array_get_number(&self, index: usize) -> f64 {\n" <>
  "        if let Value::NumberArray(v) = self {\n" <>
  "            if let Some(&x) = v.get(index) { return x; }\n" <>
  "        }\n" <>
  "        self.array_get_number_slow(index)\n" <>
  "    }\n" <>
  "    #[cold]\n" <>
  "    #[inline(never)]\n" <>
  "    fn array_get_number_slow(&self, index: usize) -> f64 {\n" <>
  "        match self.resolve() {\n" <>
  "            Value::EmptyArray => panic!(\"Array index out of bounds\"),\n" <>
  "            Value::Array(v) => v[index].unwrap_number(),\n" <>
  "            Value::NumberArray(v) => v[index],\n" <>
  "            Value::Float32Array(v) => v[index] as f64,\n" <>
  "            Value::Int32Array(v) => v[index] as f64,\n" <>
  "            Value::IntArray(v) => v[index] as f64,\n" <>
  "            Value::NativeArray(v) => native_array_item(v, index).unwrap_number(),\n" <>
  "            _ => panic!(\"Expected Array\"),\n" <>
  "        }\n" <>
  "    }\n" <>
  "    #[inline]\n" <>
  "    pub fn array_get_float32(&self, index: usize) -> f32 {\n" <>
  "        if let Value::Float32Array(v) = self {\n" <>
  "            if let Some(&x) = v.get(index) { return x; }\n" <>
  "        }\n" <>
  "        self.array_get_float32_slow(index)\n" <>
  "    }\n" <>
  "    #[cold]\n" <>
  "    #[inline(never)]\n" <>
  "    fn array_get_float32_slow(&self, index: usize) -> f32 {\n" <>
  "        match self.resolve() { Value::EmptyArray => panic!(\"Array index out of bounds\"), Value::Float32Array(v) => v[index], Value::Array(v) => v[index].unwrap_float32(), Value::NumberArray(v) => v[index] as f32, Value::NativeArray(v) => native_array_item(v, index).unwrap_float32(), _ => panic!(\"Expected Array\") }\n" <>
  "    }\n" <>
  funcUnwraps <>
  "    #[inline(always)]\n" <>
  "    pub fn box_shared<P: PurustBoxable>(rc: P) -> Value {\n" <>
  "        rc.purust_box_value()\n" <>
  "    }\n" <>
  "    #[inline]\n" <>
  "    pub fn try_unwrap_class<T: 'static>(&self) -> Option<&T> {\n" <>
  "        if let Value::FastPerceus(ref v) = *self {\n" <>
  "            return v.downcast_ref::<T>();\n" <>
  "        }\n" <>
  "        if let Value::FastClass(ref v) = *self {\n" <>
  "            return v.downcast_ref::<T>();\n" <>
  "        }\n" <>
  "        self.try_unwrap_class_slow::<T>()\n" <>
  "    }\n" <>
  "    #[cold]\n" <>
  "    #[inline(never)]\n" <>
  "    fn try_unwrap_class_slow<T: 'static>(&self) -> Option<&T> {\n" <>
  "        match self.resolve() {\n" <>
  "            Value::FastPerceus(v) => v.downcast_ref::<T>(),\n" <>
  "            Value::FastClass(v) => v.downcast_ref::<T>(),\n" <>
  "            Value::ClassShared(v) => v.downcast_ref::<T>(),\n" <>
  "            Value::Class(v) => v.downcast_ref::<T>().or_else(|| v.downcast_ref::<std::rc::Rc<T>>().map(|rc| rc.as_ref())).or_else(|| v.downcast_ref::<perceus_ptr::PerceusPtr<T>>().map(|p| p.as_ref())),\n" <>
  "            Value::NativeElement(v, index) => { let c = v.class(*index); c.downcast_ref::<T>().or_else(|| c.downcast_ref::<std::rc::Rc<T>>().map(|rc| rc.as_ref())).or_else(|| c.downcast_ref::<perceus_ptr::PerceusPtr<T>>().map(|p| p.as_ref())) },\n" <>
  "            _ => None,\n" <>
  "        }\n" <>
  "    }\n" <>
  "    #[inline]\n" <>
  "    pub fn unwrap_class<T: 'static>(&self) -> &T {\n" <>
  "        if let Value::FastPerceus(ref v) = *self {\n" <>
  "            if let Some(r) = v.downcast_ref::<T>() { return r; }\n" <>
  "        }\n" <>
  "        if let Value::FastClass(ref v) = *self {\n" <>
  "            if let Some(r) = v.downcast_ref::<T>() { return r; }\n" <>
  "        }\n" <>
  "        self.unwrap_class_slow::<T>()\n" <>
  "    }\n" <>
  "    #[cold]\n" <>
  "    #[inline(never)]\n" <>
  "    fn unwrap_class_slow<T: 'static>(&self) -> &T {\n" <>
  "        match self.resolve() {\n" <>
  "            Value::FastPerceus(v) => v.downcast_ref::<T>().unwrap(),\n" <>
  "            Value::FastClass(v) => v.downcast_ref::<T>().unwrap(),\n" <>
  "            Value::ClassShared(v) => v.downcast_ref::<T>().unwrap(),\n" <>
  "            Value::Class(v) => v.downcast_ref::<T>().or_else(|| v.downcast_ref::<std::rc::Rc<T>>().map(|rc| rc.as_ref())).or_else(|| v.downcast_ref::<perceus_ptr::PerceusPtr<T>>().map(|p| p.as_ref())).expect(\"Expected Class\"),\n" <>
  "            Value::NativeElement(v, index) => { let c = v.class(*index); c.downcast_ref::<T>().or_else(|| c.downcast_ref::<std::rc::Rc<T>>().map(|rc| rc.as_ref())).or_else(|| c.downcast_ref::<perceus_ptr::PerceusPtr<T>>().map(|p| p.as_ref())).expect(\"Expected Class\") },\n" <>
  "            _ => panic!(\"Expected Class\"),\n" <>
  "        }\n" <>
  "    }\n" <>
  "    #[inline]\n" <>
  "    pub fn unwrap_class_perceus<T: std::any::Any + 'static>(&self) -> perceus_ptr::PerceusPtr<T> {\n" <>
  "        if let Value::FastPerceus(ref v) = *self {\n" <>
  "            if let Some(r) = v.clone_perceus::<T>() { return r; }\n" <>
  "        }\n" <>
  "        self.unwrap_class_perceus_slow::<T>()\n" <>
  "    }\n" <>
  "    #[inline(always)]\n" <>
  "    pub fn borrow_class_perceus<T: std::any::Any + 'static>(&self) -> std::borrow::Cow<'_, perceus_ptr::PerceusPtr<T>> {\n" <>
  "        if let Value::FastPerceus(ref v) = *self {\n" <>
  "            if let Some(r) = v.downcast_perceus_ref::<T>() { return std::borrow::Cow::Borrowed(r); }\n" <>
  "        }\n" <>
  "        std::borrow::Cow::Owned(self.unwrap_class_perceus_slow::<T>())\n" <>
  "    }\n" <>
  "    #[inline(always)]\n" <>
  "    pub fn borrow_class_shared<T: std::any::Any + 'static>(&self) -> std::borrow::Cow<'_, std::rc::Rc<T>> {\n" <>
  "        std::borrow::Cow::Owned(self.unwrap_class_shared::<T>())\n" <>
  "    }\n" <>
  "    #[inline(always)]\n" <>
  "    pub fn borrow_purs_string(&self) -> std::borrow::Cow<'_, PursString> {\n" <>
  "        if let Value::SharedString(ref s) = *self {\n" <>
  "            return std::borrow::Cow::Borrowed(s);\n" <>
  "        }\n" <>
  "        std::borrow::Cow::Owned(self.clone().into_purs_string())\n" <>
  "    }\n" <>
  "    #[inline]\n" <>
  "    pub fn into_purust_perceus(self) -> PurustPerceus {\n" <>
  "        let this = std::mem::ManuallyDrop::new(self);\n" <>
  "        if let Value::FastPerceus(ref p) = *this {\n" <>
  "            return unsafe { std::ptr::read(p) };\n" <>
  "        }\n" <>
  "        Self::into_purust_perceus_slow(std::mem::ManuallyDrop::into_inner(this))\n" <>
  "    }\n" <>
  "    #[cold]\n" <>
  "    #[inline(never)]\n" <>
  "    fn into_purust_perceus_slow(self) -> PurustPerceus {\n" <>
  "        if let Value::FastPerceus(ref p) = *self.resolve() {\n" <>
  "            return p.clone();\n" <>
  "        }\n" <>
  "        panic!(\"Expected FastPerceus value\")\n" <>
  "    }\n" <>
  "    #[inline]\n" <>
  "    pub fn into_class_perceus<T: std::any::Any + 'static>(self) -> perceus_ptr::PerceusPtr<T> {\n" <>
  "        let mut this = std::mem::ManuallyDrop::new(self);\n" <>
  "        if let Value::FastPerceus(v) = &mut *this {\n" <>
  "            if v.downcast_ref::<T>().is_some() {\n" <>
  "                let owned = unsafe { std::ptr::read(v) };\n" <>
  "                if let Ok(r) = owned.into_perceus::<T>() { return r; }\n" <>
  "                unreachable!()\n" <>
  "            }\n" <>
  "        }\n" <>
  "        std::mem::ManuallyDrop::into_inner(this).into_class_perceus_slow::<T>()\n" <>
  "    }\n" <>
  "    #[cold]\n" <>
  "    #[inline(never)]\n" <>
  "    fn into_class_perceus_slow<T: std::any::Any + 'static>(self) -> perceus_ptr::PerceusPtr<T> {\n" <>
  "        self.unwrap_class_perceus_slow::<T>()\n" <>
  "    }\n" <>
  "    #[cold]\n" <>
  "    #[inline(never)]\n" <>
  "    fn unwrap_class_perceus_slow<T: std::any::Any + 'static>(&self) -> perceus_ptr::PerceusPtr<T> {\n" <>
  "        match self.resolve() {\n" <>
  "            Value::FastPerceus(v) => v.clone_perceus::<T>().unwrap_or_else(|| panic!(\"Expected FastPerceus\")),\n" <>
  "            Value::Class(v) => v.downcast_ref::<perceus_ptr::PerceusPtr<T>>().expect(\"Expected Perceus Class\").clone(),\n" <>
  "            Value::NativeElement(v, index) => v.class(*index).downcast_ref::<perceus_ptr::PerceusPtr<T>>().expect(\"Expected Perceus Class element\").clone(),\n" <>
  "            _ => panic!(\"Expected Perceus Class\"),\n" <>
  "        }\n" <>
  "    }\n" <>
  -- Return the owner stored by `FastClass`/`ClassShared` without allocating a second Rc.
  -- Both legacy forms preserve their existing owner. T need not implement
  -- Clone: foreign handles can contain locks or other identity-bearing state.
  "    #[inline]\n" <>
  "    pub fn unwrap_class_shared<T: std::any::Any + 'static>(&self) -> std::rc::Rc<T> {\n" <>
  "        if let Value::FastClass(ref v) = *self {\n" <>
  "            if let Some(r) = v.clone_rc::<T>() { return r; }\n" <>
  "        }\n" <>
  "        self.unwrap_class_shared_slow::<T>()\n" <>
  "    }\n" <>
  "    #[inline]\n" <>
  "    pub fn into_class_shared<T: std::any::Any + 'static>(self) -> std::rc::Rc<T> {\n" <>
  "        let mut this = std::mem::ManuallyDrop::new(self);\n" <>
  "        if let Value::FastClass(v) = &mut *this {\n" <>
  "            if v.downcast_ref::<T>().is_some() {\n" <>
  "                let owned = unsafe { std::ptr::read(v) };\n" <>
  "                if let Ok(r) = owned.into_rc::<T>() { return r; }\n" <>
  "                unreachable!()\n" <>
  "            }\n" <>
  "        }\n" <>
  "        std::mem::ManuallyDrop::into_inner(this).into_class_shared_slow::<T>()\n" <>
  "    }\n" <>
  "    #[cold]\n" <>
  "    #[inline(never)]\n" <>
  "    fn into_class_shared_slow<T: std::any::Any + 'static>(self) -> std::rc::Rc<T> {\n" <>
  "        self.unwrap_class_shared_slow::<T>()\n" <>
  "    }\n" <>
  "    #[cold]\n" <>
  "    #[inline(never)]\n" <>
  "    fn unwrap_class_shared_slow<T: std::any::Any + 'static>(&self) -> std::rc::Rc<T> {\n" <>
  "        match self.resolve() {\n" <>
  "            Value::FastClass(v) => v.clone_rc::<T>().unwrap_or_else(|| panic!(\"Expected FastClass\")),\n" <>
  "            Value::ClassShared(v) => v.clone().downcast::<T>().unwrap_or_else(|_| panic!(\"Expected ClassShared\")),\n" <>
  "            Value::Class(v) => match v.downcast_ref::<std::rc::Rc<T>>() { Some(shared) => shared.clone(), None => v.clone().downcast::<T>().unwrap_or_else(|_| panic!(\"Expected Class\")) },\n" <>
  "            Value::NativeElement(v, index) => v.class(*index).downcast_ref::<std::rc::Rc<T>>().expect(\"Expected shared Class element\").clone(),\n" <>
  "            _ => panic!(\"Expected Class\"),\n" <>
  "        }\n" <>
  "    }\n" <>
  "    #[inline(always)]\n" <>
  "    pub fn unwrap_bytes(&self) -> std::rc::Rc<Vec<u8>> {\n" <>
  "        self.unwrap_class_shared::<Vec<u8>>()\n" <>
  "    }\n" <>
  "    #[inline(always)]\n" <>
  "    pub fn into_bytes(self) -> std::rc::Rc<Vec<u8>> {\n" <>
  "        self.into_class_shared::<Vec<u8>>()\n" <>
  "    }\n" <>
  "    #[inline(always)]\n" <>
  "    pub fn bytes_slice(&self) -> &[u8] {\n" <>
  "        self.unwrap_class::<Vec<u8>>().as_slice()\n" <>
  "    }\n" <>
  "    pub fn drop_explicit(self) {\n" <>
  "    }\n" <>
  "    pub fn __purust_ctor_tag(&self) -> &'static str {\n" <>
  "        if let Value::Record_a(r) = self.resolve() { r.tag } else { panic!(\"Expected Record_a for tag\"); }\n" <>
  "    }\n"
