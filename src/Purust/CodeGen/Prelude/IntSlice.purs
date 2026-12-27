-- | Compact `Value::ByteArray` helpers and sealed `PurustIntSlice` monomorphization trait for `purust_core`.
module Purust.CodeGen.Prelude.IntSlice
  ( intSliceRuntimeSource
  ) where

import Prelude

intSliceRuntimeSource :: String
intSliceRuntimeSource =
  "mod __purust_int_slice_sealed { pub trait Sealed {} }\n" <>
  "pub trait PurustIntSlice: Copy + __purust_int_slice_sealed::Sealed {\n" <>
  "    fn len(self) -> usize;\n" <>
  "    #[inline(always)] fn is_empty(self) -> bool { self.len() == 0 }\n" <>
  "    fn get_i64(self, index: usize) -> i64;\n" <>
  "    fn get_opt_i64(self, index: usize) -> Option<i64>;\n" <>
  "    unsafe fn get_unchecked_i64(self, index: usize) -> i64;\n" <>
  "    unsafe fn get_unchecked_u32_le(self, index: usize) -> u32;\n" <>
  "    unsafe fn get_unchecked_u32_le_masked(self, index: usize) -> u32;\n" <>
  "    unsafe fn mismatch8_unchecked(self, i: usize, j: usize) -> Option<usize>;\n" <>
  "    unsafe fn mismatch8_bytes_unchecked(self, i: usize, j: usize) -> Option<usize>;\n" <>
  "    unsafe fn all8_ge_unchecked(self, i: usize, k: i32) -> bool;\n" <>
  "}\n" <>
  "impl __purust_int_slice_sealed::Sealed for &[u8] {}\n" <>
  "impl PurustIntSlice for &[u8] {\n" <>
  "    #[inline(always)] fn len(self) -> usize { <[u8]>::len(self) }\n" <>
  "    #[inline(always)] fn get_i64(self, index: usize) -> i64 { self[index] as i64 }\n" <>
  "    #[inline(always)] fn get_opt_i64(self, index: usize) -> Option<i64> { self.get(index).map(|&b| b as i64) }\n" <>
  "    #[inline(always)] unsafe fn get_unchecked_i64(self, index: usize) -> i64 { *self.get_unchecked(index) as i64 }\n" <>
  "    #[inline(always)] unsafe fn get_unchecked_u32_le(self, index: usize) -> u32 { u32::from_le_bytes(*(self.as_ptr().add(index) as *const [u8; 4])) }\n" <>
  "    #[inline(always)] unsafe fn get_unchecked_u32_le_masked(self, index: usize) -> u32 { u32::from_le_bytes(*(self.as_ptr().add(index) as *const [u8; 4])) }\n" <>
  "    #[inline(always)] unsafe fn mismatch8_unchecked(self, i: usize, j: usize) -> Option<usize> {\n" <>
  "        let d = u64::from_le_bytes(*(self.as_ptr().add(i) as *const [u8; 8])) ^ u64::from_le_bytes(*(self.as_ptr().add(j) as *const [u8; 8]));\n" <>
  "        if d == 0 { None } else { Some((d.trailing_zeros() >> 3) as usize) }\n" <>
  "    }\n" <>
  "    #[inline(always)] unsafe fn mismatch8_bytes_unchecked(self, i: usize, j: usize) -> Option<usize> { self.mismatch8_unchecked(i, j) }\n" <>
  "    #[inline(always)] unsafe fn all8_ge_unchecked(self, i: usize, k: i32) -> bool {\n" <>
  "        let w = u64::from_le_bytes(*(self.as_ptr().add(i) as *const [u8; 8]));\n" <>
  "        ((w.wrapping_sub(0x0101_0101_0101_0101u64.wrapping_mul((k as u8) as u64)) & !w) & 0x8080_8080_8080_8080u64) == 0\n" <>
  "    }\n" <>
  "}\n" <>
  "impl __purust_int_slice_sealed::Sealed for &[i32] {}\n" <>
  "impl PurustIntSlice for &[i32] {\n" <>
  "    #[inline(always)] fn len(self) -> usize { <[i32]>::len(self) }\n" <>
  "    #[inline(always)] fn get_i64(self, index: usize) -> i64 { self[index] as i64 }\n" <>
  "    #[inline(always)] fn get_opt_i64(self, index: usize) -> Option<i64> { self.get(index).map(|&x| x as i64) }\n" <>
  "    #[inline(always)] unsafe fn get_unchecked_i64(self, index: usize) -> i64 { *self.get_unchecked(index) as i64 }\n" <>
  "    #[inline(always)] unsafe fn get_unchecked_u32_le(self, index: usize) -> u32 {\n" <>
  "        (*self.get_unchecked(index) as u32) | ((*self.get_unchecked(index + 1) as u32) << 8) | ((*self.get_unchecked(index + 2) as u32) << 16) | ((*self.get_unchecked(index + 3) as u32) << 24)\n" <>
  "    }\n" <>
  "    #[inline(always)] unsafe fn get_unchecked_u32_le_masked(self, index: usize) -> u32 {\n" <>
  "        ((*self.get_unchecked(index) as u32) & 0xff) | (((*self.get_unchecked(index + 1) as u32) & 0xff) << 8) | (((*self.get_unchecked(index + 2) as u32) & 0xff) << 16) | (((*self.get_unchecked(index + 3) as u32) & 0xff) << 24)\n" <>
  "    }\n" <>
  "    #[inline(always)] unsafe fn mismatch8_unchecked(self, i: usize, j: usize) -> Option<usize> {\n" <>
  "        for k in 0..8usize { if *self.get_unchecked(i + k) != *self.get_unchecked(j + k) { return Some(k); } }\n" <>
  "        None\n" <>
  "    }\n" <>
  "    #[inline(always)] unsafe fn mismatch8_bytes_unchecked(self, i: usize, j: usize) -> Option<usize> {\n" <>
  "        for k in 0..8usize { if (*self.get_unchecked(i + k) & 255) != (*self.get_unchecked(j + k) & 255) { return Some(k); } }\n" <>
  "        None\n" <>
  "    }\n" <>
  "    #[inline(always)] unsafe fn all8_ge_unchecked(self, i: usize, k: i32) -> bool {\n" <>
  "        let p = self.as_ptr().add(i);\n" <>
  "        (((*p).wrapping_sub(k) | (*p.add(1)).wrapping_sub(k) | (*p.add(2)).wrapping_sub(k) | (*p.add(3)).wrapping_sub(k) | (*p.add(4)).wrapping_sub(k) | (*p.add(5)).wrapping_sub(k) | (*p.add(6)).wrapping_sub(k) | (*p.add(7)).wrapping_sub(k)) >= 0)\n" <>
  "    }\n" <>
  "}\n" <>
  "impl __purust_int_slice_sealed::Sealed for &[i64] {}\n" <>
  "impl PurustIntSlice for &[i64] {\n" <>
  "    #[inline(always)] fn len(self) -> usize { <[i64]>::len(self) }\n" <>
  "    #[inline(always)] fn get_i64(self, index: usize) -> i64 { self[index] }\n" <>
  "    #[inline(always)] fn get_opt_i64(self, index: usize) -> Option<i64> { self.get(index).copied() }\n" <>
  "    #[inline(always)] unsafe fn get_unchecked_i64(self, index: usize) -> i64 { *self.get_unchecked(index) }\n" <>
  "    #[inline(always)] unsafe fn get_unchecked_u32_le(self, index: usize) -> u32 {\n" <>
  "        (*self.get_unchecked(index) as u32) | ((*self.get_unchecked(index + 1) as u32) << 8) | ((*self.get_unchecked(index + 2) as u32) << 16) | ((*self.get_unchecked(index + 3) as u32) << 24)\n" <>
  "    }\n" <>
  "    #[inline(always)] unsafe fn get_unchecked_u32_le_masked(self, index: usize) -> u32 {\n" <>
  "        ((*self.get_unchecked(index) as u32) & 0xff) | (((*self.get_unchecked(index + 1) as u32) & 0xff) << 8) | (((*self.get_unchecked(index + 2) as u32) & 0xff) << 16) | (((*self.get_unchecked(index + 3) as u32) & 0xff) << 24)\n" <>
  "    }\n" <>
  "    #[inline(always)] unsafe fn mismatch8_unchecked(self, i: usize, j: usize) -> Option<usize> {\n" <>
  "        for k in 0..8usize { if *self.get_unchecked(i + k) != *self.get_unchecked(j + k) { return Some(k); } }\n" <>
  "        None\n" <>
  "    }\n" <>
  "    #[inline(always)] unsafe fn mismatch8_bytes_unchecked(self, i: usize, j: usize) -> Option<usize> {\n" <>
  "        for k in 0..8usize { if ((*self.get_unchecked(i + k) as i32) & 255) != ((*self.get_unchecked(j + k) as i32) & 255) { return Some(k); } }\n" <>
  "        None\n" <>
  "    }\n" <>
  "    #[inline(always)] unsafe fn all8_ge_unchecked(self, i: usize, k: i32) -> bool {\n" <>
  "        let p = self.as_ptr().add(i);\n" <>
  "        (((*p as i32).wrapping_sub(k) | (*p.add(1) as i32).wrapping_sub(k) | (*p.add(2) as i32).wrapping_sub(k) | (*p.add(3) as i32).wrapping_sub(k) | (*p.add(4) as i32).wrapping_sub(k) | (*p.add(5) as i32).wrapping_sub(k) | (*p.add(6) as i32).wrapping_sub(k) | (*p.add(7) as i32).wrapping_sub(k)) >= 0)\n" <>
  "    }\n" <>
  "}\n" <>
  "#[derive(Copy, Clone)]\n" <>
  "pub enum IntSlice<'a> {\n" <>
  "    Bytes(&'a [u8]),\n" <>
  "    I32(&'a [i32]),\n" <>
  "    I64(&'a [i64]),\n" <>
  "}\n" <>
  "impl<'a> IntSlice<'a> {\n" <>
  "    #[inline(always)] pub fn len(self) -> usize { match self { Self::Bytes(s) => s.len(), Self::I32(s) => s.len(), Self::I64(s) => s.len() } }\n" <>
  "    #[inline(always)] pub fn is_empty(self) -> bool { self.len() == 0 }\n" <>
  "    #[inline(always)] pub fn get_i64(self, index: usize) -> i64 { match self { Self::Bytes(s) => s[index] as i64, Self::I32(s) => s[index] as i64, Self::I64(s) => s[index] } }\n" <>
  "    #[inline(always)] pub fn get_opt_i64(self, index: usize) -> Option<i64> { match self { Self::Bytes(s) => s.get(index).map(|&b| b as i64), Self::I32(s) => s.get(index).map(|&x| x as i64), Self::I64(s) => s.get(index).copied() } }\n" <>
  "    #[inline(always)] pub unsafe fn get_unchecked_i64(self, index: usize) -> i64 { match self { Self::Bytes(s) => *s.get_unchecked(index) as i64, Self::I32(s) => *s.get_unchecked(index) as i64, Self::I64(s) => *s.get_unchecked(index) } }\n" <>
  "    #[inline(always)] pub unsafe fn get_unchecked_u32_le(self, index: usize) -> u32 { match self { Self::Bytes(s) => s.get_unchecked_u32_le(index), Self::I32(s) => s.get_unchecked_u32_le(index), Self::I64(s) => s.get_unchecked_u32_le(index) } }\n" <>
  "    #[inline(always)] pub unsafe fn get_unchecked_u32_le_masked(self, index: usize) -> u32 { match self { Self::Bytes(s) => s.get_unchecked_u32_le_masked(index), Self::I32(s) => s.get_unchecked_u32_le_masked(index), Self::I64(s) => s.get_unchecked_u32_le_masked(index) } }\n" <>
  "    #[inline(always)] pub unsafe fn mismatch8_unchecked(self, i: usize, j: usize) -> Option<usize> { match self { Self::Bytes(s) => s.mismatch8_unchecked(i, j), Self::I32(s) => s.mismatch8_unchecked(i, j), Self::I64(s) => s.mismatch8_unchecked(i, j) } }\n" <>
  "    #[inline(always)] pub unsafe fn mismatch8_bytes_unchecked(self, i: usize, j: usize) -> Option<usize> { match self { Self::Bytes(s) => s.mismatch8_bytes_unchecked(i, j), Self::I32(s) => s.mismatch8_bytes_unchecked(i, j), Self::I64(s) => s.mismatch8_bytes_unchecked(i, j) } }\n" <>
  "    #[inline(always)] pub unsafe fn all8_ge_unchecked(self, i: usize, k: i32) -> bool { match self { Self::Bytes(s) => s.all8_ge_unchecked(i, k), Self::I32(s) => s.all8_ge_unchecked(i, k), Self::I64(s) => s.all8_ge_unchecked(i, k) } }\n" <>
  "}\n" <>
  "impl __purust_int_slice_sealed::Sealed for IntSlice<'_> {}\n" <>
  "impl PurustIntSlice for IntSlice<'_> {\n" <>
  "    #[inline(always)] fn len(self) -> usize { IntSlice::len(self) }\n" <>
  "    #[inline(always)] fn get_i64(self, index: usize) -> i64 { IntSlice::get_i64(self, index) }\n" <>
  "    #[inline(always)] fn get_opt_i64(self, index: usize) -> Option<i64> { IntSlice::get_opt_i64(self, index) }\n" <>
  "    #[inline(always)] unsafe fn get_unchecked_i64(self, index: usize) -> i64 { IntSlice::get_unchecked_i64(self, index) }\n" <>
  "    #[inline(always)] unsafe fn get_unchecked_u32_le(self, index: usize) -> u32 { IntSlice::get_unchecked_u32_le(self, index) }\n" <>
  "    #[inline(always)] unsafe fn get_unchecked_u32_le_masked(self, index: usize) -> u32 { IntSlice::get_unchecked_u32_le_masked(self, index) }\n" <>
  "    #[inline(always)] unsafe fn mismatch8_unchecked(self, i: usize, j: usize) -> Option<usize> { IntSlice::mismatch8_unchecked(self, i, j) }\n" <>
  "    #[inline(always)] unsafe fn mismatch8_bytes_unchecked(self, i: usize, j: usize) -> Option<usize> { IntSlice::mismatch8_bytes_unchecked(self, i, j) }\n" <>
  "    #[inline(always)] unsafe fn all8_ge_unchecked(self, i: usize, k: i32) -> bool { IntSlice::all8_ge_unchecked(self, i, k) }\n" <>
  "}\n\n" <>
  "#[inline(always)]\n" <>
  "pub fn mk_byte_array(val: Vec<u8>) -> UnknownType {\n" <>
  "    if val.is_empty() { Value::EmptyArray } else { Value::ByteArray(perceus_ptr::PerceusPtr::new(val)) }\n" <>
  "}\n\n" <>
  "#[inline]\n" <>
  "pub fn st_freeze_int32_vec(vec: &mut Vec<i32>) -> UnknownType {\n" <>
  "    let len = vec.len();\n" <>
  "    if len == 0 { return Value::EmptyArray; }\n" <>
  "    if len >= 64 && (((vec[0] | vec[len - 1] | vec[len >> 1]) as u32) <= 255) {\n" <>
  "        let mut all_bytes = true;\n" <>
  "        for chunk in vec.chunks(64) {\n" <>
  "            let mut acc = 0u32;\n" <>
  "            for &x in chunk { acc |= x as u32; }\n" <>
  "            if acc > 255 { all_bytes = false; break; }\n" <>
  "        }\n" <>
  "        if all_bytes {\n" <>
  "            let bytes: Vec<u8> = vec.iter().map(|&x| x as u8).collect();\n" <>
  "            vec.clear();\n" <>
  "            return mk_byte_array(bytes);\n" <>
  "        }\n" <>
  "    }\n" <>
  "    Value::Int32Array(perceus_ptr::PerceusPtr::new(std::mem::take(vec)))\n" <>
  "}\n\n" <>
  "#[inline]\n" <>
  "pub fn st_freeze_int32_slice(slice: &[i32]) -> UnknownType {\n" <>
  "    let len = slice.len();\n" <>
  "    if len == 0 { return Value::EmptyArray; }\n" <>
  "    if len >= 64 && (((slice[0] | slice[len - 1] | slice[len >> 1]) as u32) <= 255) {\n" <>
  "        let mut all_bytes = true;\n" <>
  "        for chunk in slice.chunks(64) {\n" <>
  "            let mut acc = 0u32;\n" <>
  "            for &x in chunk { acc |= x as u32; }\n" <>
  "            if acc > 255 { all_bytes = false; break; }\n" <>
  "        }\n" <>
  "        if all_bytes {\n" <>
  "            let bytes: Vec<u8> = slice.iter().map(|&x| x as u8).collect();\n" <>
  "            return mk_byte_array(bytes);\n" <>
  "        }\n" <>
  "    }\n" <>
  "    mk_int32_array(slice.to_vec())\n" <>
  "}\n\n" <>
  "#[inline(always)]\n" <>
  "pub fn purust_slice_eq_u8(a: &[u8], b: &[u8]) -> bool { a == b }\n\n" <>
  "#[inline]\n" <>
  "pub fn purust_slice_eq_u8_i32(a: &[u8], b: &[i32]) -> bool {\n" <>
  "    if a.len() != b.len() { return false; }\n" <>
  "    for i in 0..a.len() {\n" <>
  "        if (a[i] as i32) != b[i] { return false; }\n" <>
  "    }\n" <>
  "    true\n" <>
  "}\n\n" <>
  "#[inline]\n" <>
  "pub fn purust_slice_eq_u8_i64(a: &[u8], b: &[i64]) -> bool {\n" <>
  "    if a.len() != b.len() { return false; }\n" <>
  "    for i in 0..a.len() {\n" <>
  "        if (a[i] as i64) != b[i] { return false; }\n" <>
  "    }\n" <>
  "    true\n" <>
  "}\n\n" <>
  "#[inline]\n" <>
  "pub fn purust_array_replicate(count: i64, value: UnknownType) -> UnknownType {\n" <>
  "    if count <= 0 { return Value::EmptyArray; }\n" <>
  "    let n = count as usize;\n" <>
  "    match value {\n" <>
  "        Value::Int(v) => {\n" <>
  "            if (0..=255).contains(&v) {\n" <>
  "                mk_byte_array(vec![v as u8; n])\n" <>
  "            } else if let Ok(v32) = <i32 as std::convert::TryFrom<i64>>::try_from(v) {\n" <>
  "                mk_int32_array(vec![v32; n])\n" <>
  "            } else {\n" <>
  "                mk_int_array(vec![v; n])\n" <>
  "            }\n" <>
  "        }\n" <>
  "        Value::Number(v) => mk_number_array(vec![v; n]),\n" <>
  "        Value::Float32(v) => mk_float32_array(vec![v; n]),\n" <>
  "        other => mk_array(vec![other; n]),\n" <>
  "    }\n" <>
  "}\n\n" <>
  "#[inline]\n" <>
  "pub fn purust_array_replicate_int(count: i64, v: i64) -> UnknownType {\n" <>
  "    if count <= 0 { return Value::EmptyArray; }\n" <>
  "    let n = count as usize;\n" <>
  "    if (0..=255).contains(&v) {\n" <>
  "        mk_byte_array(vec![v as u8; n])\n" <>
  "    } else if let Ok(v32) = <i32 as std::convert::TryFrom<i64>>::try_from(v) {\n" <>
  "        mk_int32_array(vec![v32; n])\n" <>
  "    } else {\n" <>
  "        mk_int_array(vec![v; n])\n" <>
  "    }\n" <>
  "}\n\n" <>
  "#[inline]\n" <>
  "pub fn purust_array_slice(start: i64, end: i64, xs: &Value) -> UnknownType {\n" <>
  "    if let Some(res) = try_native_slice(start, end, xs) { return res; }\n" <>
  "    let len = xs.array_len() as i64;\n" <>
  "    let s = if start < 0 { (len + start).max(0) } else { start.min(len) } as usize;\n" <>
  "    let e = (if end < 0 { (len + end).max(0) } else { end.min(len) } as usize).max(s);\n" <>
  "    if s >= e { return Value::EmptyArray; }\n" <>
  "    match xs.resolve() {\n" <>
  "        Value::EmptyArray => Value::EmptyArray,\n" <>
  "        Value::ByteArray(v) => mk_byte_array(v[s..e].to_vec()),\n" <>
  "        Value::Int32Array(v) => mk_int32_array(v[s..e].to_vec()),\n" <>
  "        Value::IntArray(v) => mk_int_array(v[s..e].to_vec()),\n" <>
  "        Value::NumberArray(v) => mk_number_array(v[s..e].to_vec()),\n" <>
  "        Value::Float32Array(v) => mk_float32_array(v[s..e].to_vec()),\n" <>
  "        Value::Array(v) => mk_array(v[s..e].to_vec()),\n" <>
  "        _ => mk_array(xs.array_iter().skip(s).take(e - s).collect()),\n" <>
  "    }\n" <>
  "}\n\n" <>
  "#[inline]\n" <>
  "pub fn purust_array_reverse(xs: &Value) -> UnknownType {\n" <>
  "    if let Some(res) = try_native_reverse(xs) { return res; }\n" <>
  "    match xs.resolve() {\n" <>
  "        Value::EmptyArray => Value::EmptyArray,\n" <>
  "        Value::ByteArray(v) => mk_byte_array(rev_copy_vec(v.as_slice())),\n" <>
  "        Value::Int32Array(v) => mk_int32_array(rev_copy_vec(v.as_slice())),\n" <>
  "        Value::IntArray(v) => mk_int_array(rev_copy_vec(v.as_slice())),\n" <>
  "        Value::NumberArray(v) => mk_number_array(rev_copy_vec(v.as_slice())),\n" <>
  "        Value::Float32Array(v) => mk_float32_array(rev_copy_vec(v.as_slice())),\n" <>
  "        Value::Array(v) => mk_array(v.iter().rev().cloned().collect()),\n" <>
  "        _ => mk_array(xs.array_iter().rev().collect()),\n" <>
  "    }\n" <>
  "}\n\n" <>
  "#[inline]\n" <>
  "pub fn purust_array_concat_pair(mut a0: UnknownType, a1: UnknownType) -> UnknownType {\n" <>
  "    if let Some(res) = try_native_concat_pair(&a0, &a1) { return res; }\n" <>
  "    if matches!(&a0, Value::EmptyArray) { return a1; }\n" <>
  "    if matches!(&a1, Value::EmptyArray) { return a0; }\n" <>
  "    match (&mut a0, &a1) {\n" <>
  "        (Value::ByteArray(l), Value::ByteArray(r)) => {\n" <>
  "            if l.is_empty() { return a1; }\n" <>
  "            if r.is_empty() { return a0; }\n" <>
  "            perceus_ptr::PerceusPtr::make_mut(l).extend_from_slice(r);\n" <>
  "            a0\n" <>
  "        }\n" <>
  "        (Value::ByteArray(l), Value::Int32Array(r)) => {\n" <>
  "            let mut out = Vec::with_capacity(l.len() + r.len());\n" <>
  "            out.extend(l.iter().map(|&b| b as i32));\n" <>
  "            out.extend_from_slice(r);\n" <>
  "            mk_int32_array(out)\n" <>
  "        }\n" <>
  "        (Value::Int32Array(l), Value::ByteArray(r)) => {\n" <>
  "            let v = perceus_ptr::PerceusPtr::make_mut(l);\n" <>
  "            v.reserve(r.len());\n" <>
  "            v.extend(r.iter().map(|&b| b as i32));\n" <>
  "            a0\n" <>
  "        }\n" <>
  "        (Value::Int32Array(l), Value::Int32Array(r)) => {\n" <>
  "            if l.is_empty() { return a1; }\n" <>
  "            if r.is_empty() { return a0; }\n" <>
  "            perceus_ptr::PerceusPtr::make_mut(l).extend_from_slice(r);\n" <>
  "            a0\n" <>
  "        }\n" <>
  "        (Value::IntArray(l), Value::IntArray(r)) => {\n" <>
  "            if l.is_empty() { return a1; }\n" <>
  "            if r.is_empty() { return a0; }\n" <>
  "            perceus_ptr::PerceusPtr::make_mut(l).extend_from_slice(r);\n" <>
  "            a0\n" <>
  "        }\n" <>
  "        (Value::NumberArray(l), Value::NumberArray(r)) => {\n" <>
  "            if l.is_empty() { return a1; }\n" <>
  "            if r.is_empty() { return a0; }\n" <>
  "            perceus_ptr::PerceusPtr::make_mut(l).extend_from_slice(r);\n" <>
  "            a0\n" <>
  "        }\n" <>
  "        (Value::Array(l), Value::Array(r)) => {\n" <>
  "            if l.is_empty() { return a1; }\n" <>
  "            if r.is_empty() { return a0; }\n" <>
  "            perceus_ptr::PerceusPtr::make_mut(l).extend_from_slice(r);\n" <>
  "            a0\n" <>
  "        }\n" <>
  "        _ => {\n" <>
  "            let l = a0.unwrap_array();\n" <>
  "            let r = a1.unwrap_array();\n" <>
  "            let mut vec = Vec::with_capacity(l.len() + r.len());\n" <>
  "            vec.extend_from_slice(&l);\n" <>
  "            vec.extend_from_slice(&r);\n" <>
  "            mk_array(vec)\n" <>
  "        }\n" <>
  "    }\n" <>
  "}\n\n" <>
  "#[inline]\n" <>
  "pub fn sort_byte_array_asc(bytes: perceus_ptr::PerceusPtr<Vec<u8>>, xs: Value) -> Value {\n" <>
  "    let s = bytes.as_slice();\n" <>
  "    if s.len() <= 1 || (s[0] <= s[1] && s.windows(2).all(|w| w[0] <= w[1])) {\n" <>
  "        return Value::ByteArray(bytes);\n" <>
  "    }\n" <>
  "    if s[0] >= s[1] && s.windows(2).all(|w| w[0] >= w[1]) {\n" <>
  "        drop(xs);\n" <>
  "        let out = match perceus_ptr::PerceusPtr::try_unwrap(bytes) {\n" <>
  "            Ok(mut v) => { v.reverse(); v }\n" <>
  "            Err(rc) => rev_copy_vec(rc.as_slice()),\n" <>
  "        };\n" <>
  "        return Value::ByteArray(perceus_ptr::PerceusPtr::new(out));\n" <>
  "    }\n" <>
  "    drop(xs);\n" <>
  "    let mut out = perceus_ptr::PerceusPtr::try_unwrap(bytes).unwrap_or_else(|rc| (*rc).clone());\n" <>
  "    if out.len() >= 128 {\n" <>
  "        let mut counts = [0usize; 256];\n" <>
  "        for &b in &out { counts[b as usize] += 1; }\n" <>
  "        let mut pos = 0usize;\n" <>
  "        for (val, &cnt) in counts.iter().enumerate() {\n" <>
  "            if cnt > 0 {\n" <>
  "                out[pos..pos + cnt].fill(val as u8);\n" <>
  "                pos += cnt;\n" <>
  "            }\n" <>
  "        }\n" <>
  "    } else {\n" <>
  "        out.sort_unstable();\n" <>
  "    }\n" <>
  "    Value::ByteArray(perceus_ptr::PerceusPtr::new(out))\n" <>
  "}\n\n" <>
  "#[inline]\n" <>
  "pub fn sort_byte_array_desc(bytes: perceus_ptr::PerceusPtr<Vec<u8>>, xs: Value) -> Value {\n" <>
  "    let s = bytes.as_slice();\n" <>
  "    if s.len() <= 1 || (s[0] >= s[1] && s.windows(2).all(|w| w[0] >= w[1])) {\n" <>
  "        return Value::ByteArray(bytes);\n" <>
  "    }\n" <>
  "    if s[0] <= s[1] && s.windows(2).all(|w| w[0] <= w[1]) {\n" <>
  "        drop(xs);\n" <>
  "        let out = match perceus_ptr::PerceusPtr::try_unwrap(bytes) {\n" <>
  "            Ok(mut v) => { v.reverse(); v }\n" <>
  "            Err(rc) => rev_copy_vec(rc.as_slice()),\n" <>
  "        };\n" <>
  "        return Value::ByteArray(perceus_ptr::PerceusPtr::new(out));\n" <>
  "    }\n" <>
  "    drop(xs);\n" <>
  "    let mut out = perceus_ptr::PerceusPtr::try_unwrap(bytes).unwrap_or_else(|rc| (*rc).clone());\n" <>
  "    if out.len() >= 128 {\n" <>
  "        let mut counts = [0usize; 256];\n" <>
  "        for &b in &out { counts[b as usize] += 1; }\n" <>
  "        let mut pos = 0usize;\n" <>
  "        for val in (0..256).rev() {\n" <>
  "            let cnt = counts[val];\n" <>
  "            if cnt > 0 {\n" <>
  "                out[pos..pos + cnt].fill(val as u8);\n" <>
  "                pos += cnt;\n" <>
  "            }\n" <>
  "        }\n" <>
  "    } else {\n" <>
  "        out.sort_unstable_by(|a, b| b.cmp(a));\n" <>
  "    }\n" <>
  "    Value::ByteArray(perceus_ptr::PerceusPtr::new(out))\n" <>
  "}\n\n" <>
  "#[inline]\n" <>
  "pub fn purust_nub_u8_slice(xs: &[u8]) -> UnknownType {\n" <>
  "    if xs.is_empty() { return Value::EmptyArray; }\n" <>
  "    let mut bits = [0u64; 4];\n" <>
  "    let mut out = Vec::with_capacity(xs.len().min(256));\n" <>
  "    for &b in xs {\n" <>
  "        let idx = b as usize;\n" <>
  "        let w = idx >> 6;\n" <>
  "        let mask = 1u64 << (idx & 63);\n" <>
  "        if (bits[w] & mask) == 0 {\n" <>
  "            bits[w] |= mask;\n" <>
  "            out.push(b);\n" <>
  "        }\n" <>
  "    }\n" <>
  "    mk_byte_array(out)\n" <>
  "}\n\n" <>
  "#[inline]\n" <>
  "pub fn purust_from_code_point_u8_slice(slice: &[u8]) -> PursString {\n" <>
  "    let len = slice.len();\n" <>
  "    if len == 0 { return PursString::EMPTY; }\n" <>
  "    if slice.is_ascii() {\n" <>
  "        if len <= PURS_STR_INLINE_CAP {\n" <>
  "            return PursString::from_ascii_bytes(slice);\n" <>
  "        }\n" <>
  "        return PursString::from_ascii_owned(unsafe { String::from_utf8_unchecked(slice.to_vec()) });\n" <>
  "    }\n" <>
  "    let mut out: Vec<u8> = Vec::with_capacity(len * 2);\n" <>
  "    for &b in slice {\n" <>
  "        if b < 0x80 {\n" <>
  "            out.push(b);\n" <>
  "        } else {\n" <>
  "            out.push(0xC0 | (b >> 6));\n" <>
  "            out.push(0x80 | (b & 0x3F));\n" <>
  "        }\n" <>
  "    }\n" <>
  "    PursString::from_std_string(unsafe { String::from_utf8_unchecked(out) })\n" <>
  "}\n\n" <>
  "#[inline]\n" <>
  "pub fn purust_from_code_point_u8_into(out: &mut String, slice: &[u8]) {\n" <>
  "    if slice.is_empty() { return; }\n" <>
  "    let vec = unsafe { out.as_mut_vec() };\n" <>
  "    if slice.is_ascii() {\n" <>
  "        vec.extend_from_slice(slice);\n" <>
  "        return;\n" <>
  "    }\n" <>
  "    vec.reserve(slice.len() * 2);\n" <>
  "    for &b in slice {\n" <>
  "        if b < 0x80 {\n" <>
  "            vec.push(b);\n" <>
  "        } else {\n" <>
  "            vec.push(0xC0 | (b >> 6));\n" <>
  "            vec.push(0x80 | (b & 0x3F));\n" <>
  "        }\n" <>
  "    }\n" <>
  "}\n\n" <>
  "#[inline]\n" <>
  "pub fn purust_from_code_point_i32_into(out: &mut String, slice: &[i32]) {\n" <>
  "    let n = slice.len();\n" <>
  "    if n == 0 { return; }\n" <>
  "    let vec = unsafe { out.as_mut_vec() };\n" <>
  "    vec.reserve(n);\n" <>
  "    let old_len = vec.len();\n" <>
  "    unsafe {\n" <>
  "        let mut dst = vec.as_mut_ptr().add(old_len);\n" <>
  "        let mut i = 0usize;\n" <>
  "        while i + 4 <= n {\n" <>
  "            let a = *slice.get_unchecked(i) as u32;\n" <>
  "            let b = *slice.get_unchecked(i + 1) as u32;\n" <>
  "            let c = *slice.get_unchecked(i + 2) as u32;\n" <>
  "            let d = *slice.get_unchecked(i + 3) as u32;\n" <>
  "            if (a | b | c | d) >= 0x80 { break; }\n" <>
  "            *dst = a as u8;\n" <>
  "            *dst.add(1) = b as u8;\n" <>
  "            *dst.add(2) = c as u8;\n" <>
  "            *dst.add(3) = d as u8;\n" <>
  "            dst = dst.add(4);\n" <>
  "            i += 4;\n" <>
  "        }\n" <>
  "        while i < n {\n" <>
  "            let x = *slice.get_unchecked(i) as u32;\n" <>
  "            if x >= 0x80 { break; }\n" <>
  "            *dst = x as u8;\n" <>
  "            dst = dst.add(1);\n" <>
  "            i += 1;\n" <>
  "        }\n" <>
  "        vec.set_len(old_len + i);\n" <>
  "        if i < n {\n" <>
  "            for chunk in slice[i..].chunks(1024) {\n" <>
  "                vec.reserve(chunk.len() * 6);\n" <>
  "                let base = vec.as_mut_ptr().add(vec.len());\n" <>
  "                let mut p = base;\n" <>
  "                for &point in chunk { purust_write_code_point_unchecked(&mut p, point as i64); }\n" <>
  "                vec.set_len(vec.len() + p.offset_from(base) as usize);\n" <>
  "            }\n" <>
  "        }\n" <>
  "    }\n" <>
  "}\n\n" <>
  "#[inline]\n" <>
  "pub fn purust_from_code_point_slice_into(out: &mut String, arr: &Value, start: i64, end: i64) {\n" <>
  "    let len = arr.array_len() as i64;\n" <>
  "    let s = if start < 0 { (len + start).max(0) } else { start.min(len) } as usize;\n" <>
  "    let e = (if end < 0 { (len + end).max(0) } else { end.min(len) } as usize).max(s);\n" <>
  "    if s >= e { return; }\n" <>
  "    match IntItemsRef::from(arr) {\n" <>
  "        IntItemsRef::Bytes(b) => purust_from_code_point_u8_into(out, &b[s..e]),\n" <>
  "        IntItemsRef::Ints32(ints) => purust_from_code_point_i32_into(out, &ints[s..e]),\n" <>
  "        IntItemsRef::Ints(ints) => {\n" <>
  "            let slice = &ints[s..e];\n" <>
  "            let vec = unsafe { out.as_mut_vec() };\n" <>
  "            for chunk in slice.chunks(1024) {\n" <>
  "                vec.reserve(chunk.len() * 6);\n" <>
  "                unsafe {\n" <>
  "                    let base = vec.as_mut_ptr().add(vec.len());\n" <>
  "                    let mut dst = base;\n" <>
  "                    for &point in chunk { purust_write_code_point_unchecked(&mut dst, point); }\n" <>
  "                    vec.set_len(vec.len() + dst.offset_from(base) as usize);\n" <>
  "                }\n" <>
  "            }\n" <>
  "        }\n" <>
  "        _ => {\n" <>
  "            let sub = purust_array_slice(s as i64, e as i64, arr);\n" <>
  "            purust_from_code_point_array_into(out, &sub);\n" <>
  "        }\n" <>
  "    }\n" <>
  "}\n\n"
