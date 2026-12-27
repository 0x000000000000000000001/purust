-- | Embedded Rust runtime helpers for typed array and structure traversals.
module Purust.CodeGen.Effect.Traversals (reprItemsSource, typedTraversalsSource) where

import Prelude

-- Monomorphic array traversals for call sites whose callback and element
-- representation are statically known. The caller instantiates the generic
-- helper with a concrete closure, so the boxed callback layer and the boxed
-- accumulator disappear once the loop is inlined.
-- Element representations and the shared array view. These live
-- at the crate root so generated modules and FFI files can name them.
reprItemsSource :: String
reprItemsSource = "pub trait Repr: Sized + Clone {\n" <>
  "    fn from_value(value: &Value) -> Self;\n" <>
  "    fn from_owned(value: Value) -> Self { Self::from_value(&value) }\n" <>
  "    fn from_int(value: i64) -> Self;\n" <>
  "    fn from_number(value: f64) -> Self;\n" <>
  "    #[inline(always)]\n" <>
  "    fn from_float32(value: f32) -> Self { Self::from_number(value as f64) }\n" <>
  "    fn into_value(self) -> Value;\n" <>
  "}\n" <>
  "impl Repr for Value {\n" <>
  "    #[inline(always)]\n" <>
  "    fn from_value(value: &Value) -> Value { value.clone() }\n" <>
  "    fn from_owned(value: Value) -> Value { value }\n" <>
  "    #[inline(always)]\n" <>
  "    fn from_int(value: i64) -> Value { Value::Int(value) }\n" <>
  "    #[inline(always)]\n" <>
  "    fn from_number(value: f64) -> Value { Value::Number(value) }\n" <>
  "    #[inline(always)]\n" <>
  "    fn from_float32(value: f32) -> Value { Value::Float32(value) }\n" <>
  "    #[inline(always)]\n" <>
  "    fn into_value(self) -> Value { self }\n" <>
  "}\n" <>
  "impl Repr for i64 {\n" <>
  "    #[inline(always)]\n" <>
  "    fn from_value(value: &Value) -> i64 { value.unwrap_int() }\n" <>
  "    #[inline(always)]\n" <>
  "    fn from_int(value: i64) -> i64 { value }\n" <>
  "    #[inline(always)]\n" <>
  "    fn from_number(value: f64) -> i64 { value as i64 }\n" <>
  "    #[inline(always)]\n" <>
  "    fn into_value(self) -> Value { mk_int(self) }\n" <>
  "}\n" <>
  "impl Repr for f64 {\n" <>
  "    #[inline(always)]\n" <>
  "    fn from_value(value: &Value) -> f64 { value.unwrap_number() }\n" <>
  "    #[inline(always)]\n" <>
  "    fn from_int(value: i64) -> f64 { value as f64 }\n" <>
  "    #[inline(always)]\n" <>
  "    fn from_number(value: f64) -> f64 { value }\n" <>
  "    #[inline(always)]\n" <>
  "    fn into_value(self) -> Value { mk_number(self) }\n" <>
  "}\n" <>
  "impl Repr for f32 {\n" <>
  "    #[inline(always)]\n" <>
  "    fn from_value(value: &Value) -> f32 { value.unwrap_float32() }\n" <>
  "    #[inline(always)]\n" <>
  "    fn from_int(value: i64) -> f32 { value as f32 }\n" <>
  "    #[inline(always)]\n" <>
  "    fn from_number(value: f64) -> f32 { value as f32 }\n" <>
  "    #[inline(always)]\n" <>
  "    fn from_float32(value: f32) -> f32 { value }\n" <>
  "    #[inline(always)]\n" <>
  "    fn into_value(self) -> Value { mk_float32(self) }\n" <>
  "}\n" <>
  "impl Repr for bool {\n" <>
  "    #[inline(always)]\n" <>
  "    fn from_value(value: &Value) -> bool { value.unwrap_bool() }\n" <>
  "    #[inline(always)]\n" <>
  "    fn from_int(value: i64) -> bool { value != 0 }\n" <>
  "    #[inline(always)]\n" <>
  "    fn from_number(value: f64) -> bool { value != 0.0 }\n" <>
  "    #[inline(always)]\n" <>
  "    fn into_value(self) -> Value { mk_bool(self) }\n" <>
  "}\n" <>
  "impl Repr for char {\n" <>
  "    #[inline(always)]\n" <>
  "    fn from_value(value: &Value) -> char { value.unwrap_char() }\n" <>
  "    #[inline(always)]\n" <>
  "    fn from_int(value: i64) -> char { std::char::from_u32(value as u32).unwrap_or('\\0') }\n" <>
  "    #[inline(always)]\n" <>
  "    fn from_number(value: f64) -> char { std::char::from_u32(value as u32).unwrap_or('\\0') }\n" <>
  "    #[inline(always)]\n" <>
  "    fn into_value(self) -> Value { mk_char(self) }\n" <>
  "}\n\n" <>
  "pub enum IntItems {\n" <>
  "    Empty,\n" <>
  "    Boxed(perceus_ptr::PerceusPtr<Vec<UnknownType>>),\n" <>
  "    Ints32(perceus_ptr::PerceusPtr<Vec<i32>>),\n" <>
  "    Ints(perceus_ptr::PerceusPtr<Vec<i64>>),\n" <>
  "    Numbers(perceus_ptr::PerceusPtr<Vec<f64>>),\n" <>
  "    Native(std::rc::Rc<NativeArrayOwner>),\n" <>
  "}\n" <>
  "#[derive(Copy, Clone)]\n" <>
  "pub enum IntItemsRef<'a> {\n" <>
  "    Boxed(&'a [UnknownType]),\n" <>
  "    Bytes(&'a Vec<u8>),\n" <>
  "    Ints32(&'a Vec<i32>),\n" <>
  "    Ints(&'a Vec<i64>),\n" <>
  "    Numbers(&'a Vec<f64>),\n" <>
  "    Float32s(&'a Vec<f32>),\n" <>
  "    Native(&'a std::rc::Rc<NativeArrayOwner>),\n" <>
  "}\n" <>
  "impl<'a> IntItemsRef<'a> {\n" <>
  "    #[inline]\n" <>
  "    pub fn from(xs: &'a Value) -> IntItemsRef<'a> {\n" <>
  "        match xs {\n" <>
  "            Value::EmptyArray => IntItemsRef::Boxed(&[]),\n" <>
  "            Value::ByteArray(v) => IntItemsRef::Bytes(v.as_ref()),\n" <>
  "            Value::Int32Array(v) => IntItemsRef::Ints32(v.as_ref()),\n" <>
  "            Value::IntArray(v) => IntItemsRef::Ints(v.as_ref()),\n" <>
  "            Value::NumberArray(v) => IntItemsRef::Numbers(v.as_ref()),\n" <>
  "            Value::Float32Array(v) => IntItemsRef::Float32s(v.as_ref()),\n" <>
  "            Value::Array(v) => IntItemsRef::Boxed(v.as_slice()),\n" <>
  "            Value::NativeArray(v) => IntItemsRef::Native(v),\n" <>
  "            _ => IntItemsRef::from_slow(xs),\n" <>
  "        }\n" <>
  "    }\n" <>
  "    #[cold]\n" <>
  "    #[inline(never)]\n" <>
  "    fn from_slow(xs: &'a Value) -> IntItemsRef<'a> {\n" <>
  "        match xs.resolve() {\n" <>
  "            Value::EmptyArray => IntItemsRef::Boxed(&[]),\n" <>
  "            Value::ByteArray(v) => IntItemsRef::Bytes(v.as_ref()),\n" <>
  "            Value::Int32Array(v) => IntItemsRef::Ints32(v.as_ref()),\n" <>
  "            Value::IntArray(v) => IntItemsRef::Ints(v.as_ref()),\n" <>
  "            Value::NumberArray(v) => IntItemsRef::Numbers(v.as_ref()),\n" <>
  "            Value::Float32Array(v) => IntItemsRef::Float32s(v.as_ref()),\n" <>
  "            Value::Array(v) => IntItemsRef::Boxed(v.as_slice()),\n" <>
  "            Value::NativeArray(v) => IntItemsRef::Native(v),\n" <>
  "            _ => panic!(\"Expected Array\"),\n" <>
  "        }\n" <>
  "    }\n" <>
  "    #[inline]\n" <>
  "    pub fn len(&self) -> usize {\n" <>
  "        match self { IntItemsRef::Boxed(v) => v.len(), IntItemsRef::Bytes(v) => v.len(), IntItemsRef::Ints32(v) => v.len(), IntItemsRef::Ints(v) => v.len(), IntItemsRef::Numbers(v) => v.len(), IntItemsRef::Float32s(v) => v.len(), IntItemsRef::Native(v) => v.len() }\n" <>
  "    }\n" <>
  "    #[inline]\n" <>
  "    pub fn raw(&self, index: usize) -> UnknownType {\n" <>
  "        match self { IntItemsRef::Boxed(v) => v[index].clone(), IntItemsRef::Bytes(v) => Value::Int(v[index] as i64), IntItemsRef::Ints32(v) => Value::Int(v[index] as i64), IntItemsRef::Ints(v) => Value::Int(v[index]), IntItemsRef::Numbers(v) => Value::Number(v[index]), IntItemsRef::Float32s(v) => Value::Float32(v[index]), IntItemsRef::Native(v) => native_array_item(v, index) }\n" <>
  "    }\n" <>
  "    #[inline]\n" <>
  "    pub fn item<A: Repr>(&self, index: usize) -> A {\n" <>
  "        match self { IntItemsRef::Boxed(v) => A::from_value(&v[index]), IntItemsRef::Bytes(v) => A::from_int(v[index] as i64), IntItemsRef::Ints32(v) => A::from_int(v[index] as i64), IntItemsRef::Ints(v) => A::from_int(v[index]), IntItemsRef::Numbers(v) => A::from_number(v[index]), IntItemsRef::Float32s(v) => A::from_float32(v[index]), IntItemsRef::Native(v) => A::from_owned(native_array_item(v, index)) }\n" <>
  "    }\n" <>
  "    #[inline]\n" <>
  "    pub fn int_at(&self, index: usize) -> i64 {\n" <>
  "        match self { IntItemsRef::Boxed(v) => v[index].unwrap_int(), IntItemsRef::Bytes(v) => v[index] as i64, IntItemsRef::Ints32(v) => v[index] as i64, IntItemsRef::Ints(v) => v[index], IntItemsRef::Numbers(v) => v[index] as i64, IntItemsRef::Float32s(v) => v[index] as i64, IntItemsRef::Native(v) => native_array_item(v, index).unwrap_int() }\n" <>
  "    }\n" <>
  "}\n" <>
  "impl IntItems {\n" <>
  "    #[inline]\n" <>
  "    pub fn from(xs: &Value) -> IntItems {\n" <>
  "        match xs {\n" <>
  "            Value::EmptyArray => IntItems::Empty,\n" <>
  "            Value::Array(v) => IntItems::Boxed(v.clone()),\n" <>
  "            _ => IntItems::from_slow(xs),\n" <>
  "        }\n" <>
  "    }\n" <>
  "    #[cold]\n" <>
  "    #[inline(never)]\n" <>
  "    fn from_slow(xs: &Value) -> IntItems {\n" <>
  "        match xs.resolve() {\n" <>
  "            Value::EmptyArray => IntItems::Empty,\n" <>
  "            Value::Array(v) => IntItems::Boxed(v.clone()),\n" <>
  "            Value::ByteArray(v) => IntItems::Ints32(perceus_ptr::PerceusPtr::new(v.iter().map(|&x| x as i32).collect())),\n" <>
  "            Value::Int32Array(v) => IntItems::Ints32(v.clone()),\n" <>
  "            Value::IntArray(v) => IntItems::Ints(v.clone()),\n" <>
  "            Value::NumberArray(v) => IntItems::Numbers(v.clone()),\n" <>
  "            Value::Float32Array(v) => IntItems::Boxed(perceus_ptr::PerceusPtr::new(v.iter().map(|&x| Value::Float32(x)).collect())),\n" <>
  "            Value::NativeArray(v) => IntItems::Native(v.clone()),\n" <>
  "            _ => panic!(\"Expected Array\"),\n" <>
  "        }\n" <>
  "    }\n" <>
  "    #[inline]\n" <>
  "    pub fn len(&self) -> usize {\n" <>
  "        match self { IntItems::Empty => 0, IntItems::Boxed(v) => v.len(), IntItems::Ints32(v) => v.len(), IntItems::Ints(v) => v.len(), IntItems::Numbers(v) => v.len(), IntItems::Native(v) => v.len() }\n" <>
  "    }\n" <>
  "    #[inline]\n" <>
  "    pub fn raw(&self, index: usize) -> UnknownType {\n" <>
  "        if let IntItems::Boxed(v) = self {\n" <>
  "            if let Some(el) = v.get(index) { return el.clone(); }\n" <>
  "        }\n" <>
  "        self.raw_slow(index)\n" <>
  "    }\n" <>
  "    #[cold]\n" <>
  "    #[inline(never)]\n" <>
  "    fn raw_slow(&self, index: usize) -> UnknownType {\n" <>
  "        match self { IntItems::Empty => panic!(\"Array index out of bounds\"), IntItems::Boxed(v) => v[index].clone(), IntItems::Ints32(v) => Value::Int(v[index] as i64), IntItems::Ints(v) => Value::Int(v[index]), IntItems::Numbers(v) => Value::Number(v[index]), IntItems::Native(v) => native_array_item(v, index) }\n" <>
  "    }\n" <>
  "    pub fn item<A: Repr>(&self, index: usize) -> A {\n" <>
  "        match self { IntItems::Empty => panic!(\"Array index out of bounds\"), IntItems::Boxed(v) => A::from_value(&v[index]), IntItems::Ints32(v) => A::from_int(v[index] as i64), IntItems::Ints(v) => A::from_int(v[index]), IntItems::Numbers(v) => A::from_number(v[index]), IntItems::Native(v) => A::from_owned(native_array_item(v, index)) }\n" <>
  "    }\n" <>
  "    pub fn int_at(&self, index: usize) -> i64 {\n" <>
  "        match self { IntItems::Empty => panic!(\"Array index out of bounds\"), IntItems::Boxed(v) => v[index].unwrap_int(), IntItems::Ints32(v) => v[index] as i64, IntItems::Ints(v) => v[index], IntItems::Numbers(v) => v[index] as i64, IntItems::Native(v) => native_array_item(v, index).unwrap_int() }\n" <>
  "    }\n" <>
  "}\n\n"

typedTraversalsSource :: String
typedTraversalsSource = "\n\npub mod typed {\n" <>
  "    use crate::*;\n" <>
  "    #[inline(always)]\n" <>
  "    pub fn foldl<A: Repr, B: Repr, F: FnMut(B, A) -> B>(xs: Value, init: B, mut f: F) -> B {\n" <>
  "        let items = IntItemsRef::from(&xs);\n" <>
  "        let mut acc = init;\n" <>
  "        for i in 0..items.len() { acc = f(acc, items.item::<A>(i)); }\n" <>
  "        acc\n" <>
  "    }\n" <>
  "    #[inline(always)]\n" <>
  "    pub fn foldr<A: Repr, B: Repr, F: FnMut(A, B) -> B>(xs: Value, init: B, mut f: F) -> B {\n" <>
  "        let items = IntItemsRef::from(&xs);\n" <>
  "        let mut acc = init;\n" <>
  "        for i in (0..items.len()).rev() { acc = f(items.item::<A>(i), acc); }\n" <>
  "        acc\n" <>
  "    }\n" <>
  "    #[inline(always)]\n" <>
  "    pub fn filter<A: Repr, P: FnMut(A) -> bool>(xs: Value, mut p: P) -> Value {\n" <>
  "        let items = IntItemsRef::from(&xs);\n" <>
  "        let mut result = Vec::with_capacity(items.len());\n" <>
  "        for i in 0..items.len() {\n" <>
  "            let value = items.item::<A>(i);\n" <>
  "            if p(value.clone()) { result.push(items.raw(i)); }\n" <>
  "        }\n" <>
  "        mk_array(result)\n" <>
  "    }\n" <>
  -- Fused pipelines: a range producer can stay virtual, so the traversals
  -- below never materialize the intermediate arrays at all.
  "    #[inline(always)]\n" <>
  "    pub fn length_range(start: i64, end: i64) -> i64 {\n" <>
  "        if start <= end { end.wrapping_sub(start).wrapping_add(1) } else { start.wrapping_sub(end).wrapping_add(1) }\n" <>
  "    }\n" <>
  "    #[inline(always)]\n" <>
  -- A canonical `while i < end` loop with a trailing element keeps the
  -- induction variable countable (so LLVM vectorizes it) and never steps the
  -- counter past its bound.
  "    pub fn filter_range<A: Repr, P: FnMut(A) -> bool>(start: i64, end: i64, mut p: P) -> Value {\n" <>
  "        let mut result: Vec<UnknownType> = Vec::new();\n" <>
  "        if start <= end {\n" <>
  "            let mut i = start;\n" <>
  "            while i < end { if p(A::from_int(i)) { result.push(Value::Int(i)); } i += 1; }\n" <>
  "            if p(A::from_int(end)) { result.push(Value::Int(end)); }\n" <>
  "        } else {\n" <>
  "            let mut i = start;\n" <>
  "            while i > end { if p(A::from_int(i)) { result.push(Value::Int(i)); } i -= 1; }\n" <>
  "            if p(A::from_int(end)) { result.push(Value::Int(end)); }\n" <>
  "        }\n" <>
  "        mk_array(result)\n" <>
  "    }\n" <>
  "    #[inline(always)]\n" <>
  "    pub fn foldl_range<A: Repr, B: Repr, F: FnMut(B, A) -> B>(start: i64, end: i64, init: B, mut f: F) -> B {\n" <>
  "        let mut acc = init;\n" <>
  "        if start <= end {\n" <>
  "            let mut i = start;\n" <>
  "            while i < end { acc = f(acc, A::from_int(i)); i += 1; }\n" <>
  "            f(acc, A::from_int(end))\n" <>
  "        } else {\n" <>
  "            let mut i = start;\n" <>
  "            while i > end { acc = f(acc, A::from_int(i)); i -= 1; }\n" <>
  "            f(acc, A::from_int(end))\n" <>
  "        }\n" <>
  "    }\n" <>
  "    #[inline(always)]\n" <>
  "    pub fn foldl_filter<A: Repr, B: Repr, P: FnMut(A) -> bool, F: FnMut(B, A) -> B>(xs: Value, init: B, mut p: P, mut f: F) -> B {\n" <>
  "        let items = IntItemsRef::from(&xs);\n" <>
  "        let mut acc = init;\n" <>
  "        for i in 0..items.len() {\n" <>
  "            let value = items.item::<A>(i);\n" <>
  "            if p(value.clone()) { acc = f(acc, value); }\n" <>
  "        }\n" <>
  "        acc\n" <>
  "    }\n" <>
  "    #[inline(always)]\n" <>
  "    pub fn foldl_filter_range<A: Repr, B: Repr, P: FnMut(A) -> bool, F: FnMut(B, A) -> B>(start: i64, end: i64, init: B, mut p: P, mut f: F) -> B {\n" <>
  "        let mut acc = init;\n" <>
  "        if start <= end {\n" <>
  "            let mut i = start;\n" <>
  "            while i < end { let value = A::from_int(i); if p(value.clone()) { acc = f(acc, value); } i += 1; }\n" <>
  "            let value = A::from_int(end); if p(value.clone()) { acc = f(acc, value); }\n" <>
  "            acc\n" <>
  "        } else {\n" <>
  "            let mut i = start;\n" <>
  "            while i > end { let value = A::from_int(i); if p(value.clone()) { acc = f(acc, value); } i -= 1; }\n" <>
  "            let value = A::from_int(end); if p(value.clone()) { acc = f(acc, value); }\n" <>
  "            acc\n" <>
  "        }\n" <>
  "    }\n" <>
  -- Integer addition and multiplication are associative and commutative, so a
  -- known integer reduction can keep four independent accumulators. The body
  -- unrolls into vector work instead of a single dependency chain.
  "    #[inline(always)]\n" <>
  "    pub fn sum_range(start: i64, end: i64, init: i64) -> i64 {\n" <>
  "        let mut a0 = init; let mut a1 = 0i64; let mut a2 = 0i64; let mut a3 = 0i64;\n" <>
  "        let mut i = start;\n" <>
  "        if start <= end {\n" <>
  "            while i + 3 <= end { a0 += i; a1 += i + 1; a2 += i + 2; a3 += i + 3; i += 4; }\n" <>
  "            while i <= end { a0 += i; i += 1; }\n" <>
  "        } else {\n" <>
  "            while i - 3 >= end { a0 += i; a1 += i - 1; a2 += i - 2; a3 += i - 3; i -= 4; }\n" <>
  "            while i >= end { a0 += i; i -= 1; }\n" <>
  "        }\n" <>
  "        (a0 + a1) + (a2 + a3)\n" <>
  "    }\n" <>
  "    #[inline(always)]\n" <>
  "    pub fn sum_filter_range<P: FnMut(i64) -> bool>(start: i64, end: i64, init: i64, mut p: P) -> i64 {\n" <>
  "        let mut a0 = init; let mut a1 = 0i64; let mut a2 = 0i64; let mut a3 = 0i64;\n" <>
  "        let mut i = start;\n" <>
  "        if start <= end {\n" <>
  "            while i + 3 <= end {\n" <>
  "                if p(i) { a0 += i; } if p(i + 1) { a1 += i + 1; }\n" <>
  "                if p(i + 2) { a2 += i + 2; } if p(i + 3) { a3 += i + 3; }\n" <>
  "                i += 4;\n" <>
  "            }\n" <>
  "            while i <= end { if p(i) { a0 += i; } i += 1; }\n" <>
  "        } else {\n" <>
  "            while i - 3 >= end {\n" <>
  "                if p(i) { a0 += i; } if p(i - 1) { a1 += i - 1; }\n" <>
  "                if p(i - 2) { a2 += i - 2; } if p(i - 3) { a3 += i - 3; }\n" <>
  "                i -= 4;\n" <>
  "            }\n" <>
  "            while i >= end { if p(i) { a0 += i; } i -= 1; }\n" <>
  "        }\n" <>
  "        (a0 + a1) + (a2 + a3)\n" <>
  "    }\n" <>
  "    #[inline(always)]\n" <>
  "    pub fn product_range(start: i64, end: i64, init: i64) -> i64 {\n" <>
  "        let mut a0 = init; let mut a1 = 1i64; let mut a2 = 1i64; let mut a3 = 1i64;\n" <>
  "        let mut i = start;\n" <>
  "        if start <= end {\n" <>
  "            while i + 3 <= end { a0 *= i; a1 *= i + 1; a2 *= i + 2; a3 *= i + 3; i += 4; }\n" <>
  "            while i <= end { a0 *= i; i += 1; }\n" <>
  "        } else {\n" <>
  "            while i - 3 >= end { a0 *= i; a1 *= i - 1; a2 *= i - 2; a3 *= i - 3; i -= 4; }\n" <>
  "            while i >= end { a0 *= i; i -= 1; }\n" <>
  "        }\n" <>
  "        (a0 * a1) * (a2 * a3)\n" <>
  "    }\n" <>
  "    #[inline(always)]\n" <>
  "    pub fn product_filter_range<P: FnMut(i64) -> bool>(start: i64, end: i64, init: i64, mut p: P) -> i64 {\n" <>
  "        let mut a0 = init; let mut a1 = 1i64; let mut a2 = 1i64; let mut a3 = 1i64;\n" <>
  "        let mut i = start;\n" <>
  "        if start <= end {\n" <>
  "            while i + 3 <= end {\n" <>
  "                if p(i) { a0 *= i; } if p(i + 1) { a1 *= i + 1; }\n" <>
  "                if p(i + 2) { a2 *= i + 2; } if p(i + 3) { a3 *= i + 3; }\n" <>
  "                i += 4;\n" <>
  "            }\n" <>
  "            while i <= end { if p(i) { a0 *= i; } i += 1; }\n" <>
  "        } else {\n" <>
  "            while i - 3 >= end {\n" <>
  "                if p(i) { a0 *= i; } if p(i - 1) { a1 *= i - 1; }\n" <>
  "                if p(i - 2) { a2 *= i - 2; } if p(i - 3) { a3 *= i - 3; }\n" <>
  "                i -= 4;\n" <>
  "            }\n" <>
  "            while i >= end { if p(i) { a0 *= i; } i -= 1; }\n" <>
  "        }\n" <>
  "        (a0 * a1) * (a2 * a3)\n" <>
  "    }\n" <>
  -- Counting a predicate never materializes the filtered array.
  "    #[inline(always)]\n" <>
  "    pub fn count_filter_array<A: Repr, P: FnMut(A) -> bool>(xs: Value, mut p: P) -> i64 {\n" <>
  "        let items = IntItemsRef::from(&xs);\n" <>
  "        let mut count = 0i64;\n" <>
  "        for i in 0..items.len() { if p(items.item::<A>(i)) { count += 1; } }\n" <>
  "        count\n" <>
  "    }\n" <>
  "    #[inline(always)]\n" <>
  "    pub fn count_filter_range<A: Repr, P: FnMut(A) -> bool>(start: i64, end: i64, mut p: P) -> i64 {\n" <>
  "        let mut count = 0i64;\n" <>
  "        if start <= end {\n" <>
  "            let mut i = start;\n" <>
  "            while i < end { if p(A::from_int(i)) { count += 1; } i += 1; }\n" <>
  "            if p(A::from_int(end)) { count += 1; }\n" <>
  "        } else {\n" <>
  "            let mut i = start;\n" <>
  "            while i > end { if p(A::from_int(i)) { count += 1; } i -= 1; }\n" <>
  "            if p(A::from_int(end)) { count += 1; }\n" <>
  "        }\n" <>
  "        count\n" <>
  "    }\n" <>
  -- Associative reductions over a boxed array. Integer elements are unboxed
  -- once and kept in independent accumulators.
  "    #[inline(always)]\n" <>
  "    pub fn sum_array(xs: Value, init: i64) -> i64 {\n" <>
  "        let items = IntItemsRef::from(&xs);\n" <>
  "        let mut a0 = init; let mut a1 = 0i64; let mut a2 = 0i64; let mut a3 = 0i64;\n" <>
  "        let mut i = 0usize;\n" <>
  "        while i + 4 <= items.len() {\n" <>
  "            a0 += items.int_at(i); a1 += items.int_at(i + 1);\n" <>
  "            a2 += items.int_at(i + 2); a3 += items.int_at(i + 3);\n" <>
  "            i += 4;\n" <>
  "        }\n" <>
  "        while i < items.len() { a0 += items.int_at(i); i += 1; }\n" <>
  "        (a0 + a1) + (a2 + a3)\n" <>
  "    }\n" <>
  "    #[inline(always)]\n" <>
  "    pub fn product_array(xs: Value, init: i64) -> i64 {\n" <>
  "        let items = IntItemsRef::from(&xs);\n" <>
  "        let mut a0 = init; let mut a1 = 1i64; let mut a2 = 1i64; let mut a3 = 1i64;\n" <>
  "        let mut i = 0usize;\n" <>
  "        while i + 4 <= items.len() {\n" <>
  "            a0 *= items.int_at(i); a1 *= items.int_at(i + 1);\n" <>
  "            a2 *= items.int_at(i + 2); a3 *= items.int_at(i + 3);\n" <>
  "            i += 4;\n" <>
  "        }\n" <>
  "        while i < items.len() { a0 *= items.int_at(i); i += 1; }\n" <>
  "        (a0 * a1) * (a2 * a3)\n" <>
  "    }\n" <>
  "    #[inline(always)]\n" <>
  "    pub fn sum_filter_array<P: FnMut(i64) -> bool>(xs: Value, init: i64, mut p: P) -> i64 {\n" <>
  "        let items = IntItemsRef::from(&xs);\n" <>
  "        let mut a0 = init; let mut a1 = 0i64; let mut a2 = 0i64; let mut a3 = 0i64;\n" <>
  "        let mut i = 0usize;\n" <>
  "        while i + 4 <= items.len() {\n" <>
  "            let v0 = items.int_at(i); if p(v0) { a0 += v0; }\n" <>
  "            let v1 = items.int_at(i + 1); if p(v1) { a1 += v1; }\n" <>
  "            let v2 = items.int_at(i + 2); if p(v2) { a2 += v2; }\n" <>
  "            let v3 = items.int_at(i + 3); if p(v3) { a3 += v3; }\n" <>
  "            i += 4;\n" <>
  "        }\n" <>
  "        while i < items.len() { let v = items.int_at(i); if p(v) { a0 += v; } i += 1; }\n" <>
  "        (a0 + a1) + (a2 + a3)\n" <>
  "    }\n" <>
  "    #[inline(always)]\n" <>
  "    pub fn product_filter_array<P: FnMut(i64) -> bool>(xs: Value, init: i64, mut p: P) -> i64 {\n" <>
  "        let items = IntItemsRef::from(&xs);\n" <>
  "        let mut a0 = init; let mut a1 = 1i64; let mut a2 = 1i64; let mut a3 = 1i64;\n" <>
  "        let mut i = 0usize;\n" <>
  "        while i + 4 <= items.len() {\n" <>
  "            let v0 = items.int_at(i); if p(v0) { a0 *= v0; }\n" <>
  "            let v1 = items.int_at(i + 1); if p(v1) { a1 *= v1; }\n" <>
  "            let v2 = items.int_at(i + 2); if p(v2) { a2 *= v2; }\n" <>
  "            let v3 = items.int_at(i + 3); if p(v3) { a3 *= v3; }\n" <>
  "            i += 4;\n" <>
  "        }\n" <>
  "        while i < items.len() { let v = items.int_at(i); if p(v) { a0 *= v; } i += 1; }\n" <>
  "        (a0 * a1) * (a2 * a3)\n" <>
  "    }\n" <>
  "    #[inline(always)]\n" <>
  "    pub fn any_array<A: Repr, P: FnMut(A) -> bool>(xs: Value, mut p: P) -> bool {\n" <>
  "        let items = IntItemsRef::from(&xs);\n" <>
  "        for i in 0..items.len() { if p(items.item::<A>(i)) { return true; } }\n" <>
  "        false\n" <>
  "    }\n" <>
  "    #[inline(always)]\n" <>
  "    pub fn all_array<A: Repr, P: FnMut(A) -> bool>(xs: Value, mut p: P) -> bool {\n" <>
  "        let items = IntItemsRef::from(&xs);\n" <>
  "        for i in 0..items.len() { if !p(items.item::<A>(i)) { return false; } }\n" <>
  "        true\n" <>
  "    }\n" <>
  "    #[inline(always)]\n" <>
  "    pub fn any_range<A: Repr, P: FnMut(A) -> bool>(start: i64, end: i64, mut p: P) -> bool {\n" <>
  "        if start <= end {\n" <>
  "            let mut i = start;\n" <>
  "            while i < end { if p(A::from_int(i)) { return true; } i += 1; }\n" <>
  "            p(A::from_int(end))\n" <>
  "        } else {\n" <>
  "            let mut i = start;\n" <>
  "            while i > end { if p(A::from_int(i)) { return true; } i -= 1; }\n" <>
  "            p(A::from_int(end))\n" <>
  "        }\n" <>
  "    }\n" <>
  "    #[inline(always)]\n" <>
  "    pub fn all_range<A: Repr, P: FnMut(A) -> bool>(start: i64, end: i64, mut p: P) -> bool {\n" <>
  "        if start <= end {\n" <>
  "            let mut i = start;\n" <>
  "            while i < end { if !p(A::from_int(i)) { return false; } i += 1; }\n" <>
  "            p(A::from_int(end))\n" <>
  "        } else {\n" <>
  "            let mut i = start;\n" <>
  "            while i > end { if !p(A::from_int(i)) { return false; } i -= 1; }\n" <>
  "            p(A::from_int(end))\n" <>
  "        }\n" <>
  "    }\n" <>
  "    #[inline(always)]\n" <>
  "    pub fn foldl_replicate<A: Repr, B: Repr, F: FnMut(B, A) -> B>(count: i64, value: Value, init: B, mut f: F) -> B {\n" <>
  "        let item = A::from_value(&value);\n" <>
  "        let mut acc = init;\n" <>
  "        let mut i = 0i64;\n" <>
  "        while i < count { acc = f(acc, item.clone()); i += 1; }\n" <>
  "        acc\n" <>
  "    }\n" <>
  "    #[inline(always)]\n" <>
  "    pub fn filter_replicate<A: Repr, P: FnMut(A) -> bool>(count: i64, value: Value, mut p: P) -> Value {\n" <>
  "        if count > 0 && p(A::from_value(&value)) { mk_array(vec![value; count as usize]) } else { mk_array(Vec::new()) }\n" <>
  "    }\n" <>
  "}\n"
