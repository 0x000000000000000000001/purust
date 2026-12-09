-- | Static Rust runtime primitives for UTF-16 strings, 32-bit Int arithmetic, array sorting, and Value constructors.
module Purust.CodeGen.Prelude.Primitives
  ( primitivesRuntimeSource
  ) where

import Prelude

primitivesRuntimeSource :: String
primitivesRuntimeSource =
  "    #[inline(always)]\n" <>
  "pub fn str_cu_length(s: &str) -> i64 {\n" <>
  "    if s.is_ascii() { return s.len() as i64; }\n" <>
  "    s.chars().count() as i64\n" <>
  "}\n" <>
  "    #[inline]\n" <>
  "pub fn str_cu_take_slice(n: i64, s: &str) -> &str {\n" <>
  "    if n <= 0 { return \"\"; }\n" <>
  "    let idx = n as usize;\n" <>
  "    let bytes = s.as_bytes();\n" <>
  "    if idx >= bytes.len() { return s; }\n" <>
  "    if bytes[..idx].is_ascii() { return &s[..idx]; }\n" <>
  "    match s.char_indices().nth(idx) {\n" <>
  "        Some((off, _)) => &s[..off],\n" <>
  "        None => s,\n" <>
  "    }\n" <>
  "}\n" <>
  "    #[inline]\n" <>
  "pub fn str_cu_drop_slice(n: i64, s: &str) -> &str {\n" <>
  "    if n <= 0 { return s; }\n" <>
  "    let idx = n as usize;\n" <>
  "    let bytes = s.as_bytes();\n" <>
  "    if idx >= bytes.len() { return \"\"; }\n" <>
  "    if bytes[..idx].is_ascii() { return &s[idx..]; }\n" <>
  "    match s.char_indices().nth(idx) {\n" <>
  "        Some((off, _)) => &s[off..],\n" <>
  "        None => \"\",\n" <>
  "    }\n" <>
  "}\n" <>
  "pub enum StackStr<const N: usize> {\n" <>
  "    Inline { buf: [std::mem::MaybeUninit<u8>; N], len: u8 },\n" <>
  "    Heap(String),\n" <>
  "}\n" <>
  "impl<const N: usize> StackStr<N> {\n" <>
  "    #[inline(always)]\n" <>
  "    pub fn new() -> Self {\n" <>
  "        StackStr::Inline { buf: [const { std::mem::MaybeUninit::uninit() }; N], len: 0 }\n" <>
  "    }\n" <>
  "    #[inline(always)]\n" <>
  "    pub fn push_str(&mut self, s: &str) {\n" <>
  "        let bytes = s.as_bytes();\n" <>
  "        match self {\n" <>
  "            StackStr::Inline { buf, len } => {\n" <>
  "                let cur = *len as usize;\n" <>
  "                let next = cur + bytes.len();\n" <>
  "                if next <= N && next <= 255 {\n" <>
  "                    unsafe {\n" <>
  "                        std::ptr::copy_nonoverlapping(bytes.as_ptr(), buf.as_mut_ptr().add(cur) as *mut u8, bytes.len());\n" <>
  "                    }\n" <>
  "                    *len = next as u8;\n" <>
  "                } else {\n" <>
  "                    let mut owned = String::with_capacity(next);\n" <>
  "                    unsafe {\n" <>
  "                        let slice = std::slice::from_raw_parts(buf.as_ptr() as *const u8, cur);\n" <>
  "                        owned.push_str(std::str::from_utf8_unchecked(slice));\n" <>
  "                    }\n" <>
  "                    owned.push_str(s);\n" <>
  "                    *self = StackStr::Heap(owned);\n" <>
  "                }\n" <>
  "            }\n" <>
  "            StackStr::Heap(owned) => owned.push_str(s),\n" <>
  "        }\n" <>
  "    }\n" <>
  "    #[inline(always)]\n" <>
  "    pub fn push(&mut self, c: char) {\n" <>
  "        let mut tmp = [0u8; 4];\n" <>
  "        self.push_str(c.encode_utf8(&mut tmp));\n" <>
  "    }\n" <>
  "    #[inline(always)]\n" <>
  "    pub fn as_str(&self) -> &str {\n" <>
  "        match self {\n" <>
  "            StackStr::Inline { buf, len } => unsafe {\n" <>
  "                let slice = std::slice::from_raw_parts(buf.as_ptr() as *const u8, *len as usize);\n" <>
  "                std::str::from_utf8_unchecked(slice)\n" <>
  "            },\n" <>
  "            StackStr::Heap(owned) => owned.as_str(),\n" <>
  "        }\n" <>
  "    }\n" <>
  "    #[inline(always)]\n" <>
  "    pub fn len(&self) -> usize {\n" <>
  "        match self {\n" <>
  "            StackStr::Inline { len, .. } => *len as usize,\n" <>
  "            StackStr::Heap(owned) => owned.len(),\n" <>
  "        }\n" <>
  "    }\n" <>
  "    #[inline(always)]\n" <>
  "    pub fn is_empty(&self) -> bool { self.len() == 0 }\n" <>
  "    #[inline(always)]\n" <>
  "    pub fn into_string(self) -> String {\n" <>
  "        match self {\n" <>
  "            StackStr::Inline { buf, len } => unsafe {\n" <>
  "                let slice = std::slice::from_raw_parts(buf.as_ptr() as *const u8, len as usize);\n" <>
  "                String::from(std::str::from_utf8_unchecked(slice))\n" <>
  "            },\n" <>
  "            StackStr::Heap(owned) => owned,\n" <>
  "        }\n" <>
  "    }\n" <>
  "    #[inline(always)]\n" <>
  "    pub fn to_owned_string(&self) -> String {\n" <>
  "        self.as_str().to_owned()\n" <>
  "    }\n" <>
  "}\n" <>
  "    #[inline]\n" <>
  "pub fn str_cp_length(s: &str) -> i64 {\n" <>
  "    if s.is_ascii() { return s.len() as i64; }\n" <>
  "    let bytes = s.as_bytes();\n" <>
  "    let len = bytes.len();\n" <>
  "    if len < 6 {\n" <>
  "        let mut cu = 0usize;\n" <>
  "        for &b in bytes { cu += ((b as i8) >= -64) as usize; }\n" <>
  "        return cu as i64;\n" <>
  "    }\n" <>
  "    let end = len - 5;\n" <>
  "    let mut total = 0usize;\n" <>
  "    let mut pos = 0usize;\n" <>
  "    while pos + 128 <= end {\n" <>
  "        let b0 = &bytes[pos..pos + 128];\n" <>
  "        let b1 = &bytes[pos + 1..pos + 129];\n" <>
  "        let b3 = &bytes[pos + 3..pos + 131];\n" <>
  "        let b4 = &bytes[pos + 4..pos + 132];\n" <>
  "        let mut cu: u8 = 0;\n" <>
  "        let mut pairs: u8 = 0;\n" <>
  "        for i in 0..128 {\n" <>
  "            let c = b0[i];\n" <>
  "            cu += ((c as i8) >= -64) as u8;\n" <>
  "            pairs += ((c == 0xEE) & ((b1[i] & 0xF0) == 0x80) & (b3[i] == 0xEE) & ((b4[i] & 0xF0) == 0x90)) as u8;\n" <>
  "        }\n" <>
  "        total += (cu - pairs) as usize;\n" <>
  "        pos += 128;\n" <>
  "    }\n" <>
  "    let mut cu = 0usize;\n" <>
  "    let mut pairs = 0usize;\n" <>
  "    for i in pos..end {\n" <>
  "        let c = bytes[i];\n" <>
  "        cu += ((c as i8) >= -64) as usize;\n" <>
  "        pairs += ((c == 0xEE) & ((bytes[i + 1] & 0xF0) == 0x80) & (bytes[i + 3] == 0xEE) & ((bytes[i + 4] & 0xF0) == 0x90)) as usize;\n" <>
  "    }\n" <>
  "    for &b in &bytes[end..] {\n" <>
  "        cu += ((b as i8) >= -64) as usize;\n" <>
  "    }\n" <>
  "    (total + cu - pairs) as i64\n" <>
  "}\n" <>
  "    #[inline]\n" <>
  "pub fn str_cp_take_slice(count: i64, s: &str) -> &str {\n" <>
  "    if count <= 0 { return \"\"; }\n" <>
  "    let limit = count as usize;\n" <>
  "    let bytes = s.as_bytes();\n" <>
  "    let len = bytes.len();\n" <>
  "    if limit >= len { return s; }\n" <>
  "    if bytes[..limit].is_ascii() { return &s[..limit]; }\n" <>
  "    let mut pos = 0usize;\n" <>
  "    let mut taken = 0usize;\n" <>
  "    while taken + 64 <= limit && pos + 69 <= len {\n" <>
  "        let b0 = &bytes[pos..pos + 64];\n" <>
  "        let b1 = &bytes[pos + 1..pos + 65];\n" <>
  "        let b3 = &bytes[pos + 3..pos + 67];\n" <>
  "        let b4 = &bytes[pos + 4..pos + 68];\n" <>
  "        let mut cu: u8 = 0;\n" <>
  "        let mut pairs: u8 = 0;\n" <>
  "        let mut has_ee: u8 = 0;\n" <>
  "        for i in 0..64 {\n" <>
  "            let c = b0[i];\n" <>
  "            cu += ((c as i8) >= -64) as u8;\n" <>
  "            has_ee |= (c == 0xEE) as u8;\n" <>
  "            pairs += ((c == 0xEE) & ((b1[i] & 0xF0) == 0x80) & (b3[i] == 0xEE) & ((b4[i] & 0xF0) == 0x90)) as u8;\n" <>
  "        }\n" <>
  "        let mut extra_pairs = 0usize;\n" <>
  "        if has_ee != 0 {\n" <>
  "            for off in (pos + 61)..(pos + 64) {\n" <>
  "                extra_pairs += ((bytes[off] == 0xEE) & ((bytes[off + 1] & 0xF0) == 0x80) & (bytes[off + 3] == 0xEE) & ((bytes[off + 4] & 0xF0) == 0x90)) as usize;\n" <>
  "            }\n" <>
  "        }\n" <>
  "        let mut next_pos = pos + 64;\n" <>
  "        while next_pos < len && (bytes[next_pos] as i8) < -64 {\n" <>
  "            next_pos += 1;\n" <>
  "        }\n" <>
  "        if has_ee != 0 && next_pos >= 3 && next_pos + 2 < len\n" <>
  "            && bytes[next_pos - 3] == 0xEE && (bytes[next_pos - 2] & 0xF0) == 0x80\n" <>
  "            && bytes[next_pos] == 0xEE && (bytes[next_pos + 1] & 0xF0) == 0x90\n" <>
  "        {\n" <>
  "            next_pos += 3;\n" <>
  "        }\n" <>
  "        pos = next_pos;\n" <>
  "        taken += (cu as usize) - ((pairs as usize) - extra_pairs);\n" <>
  "    }\n" <>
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
  "    let p = (a as i32 as i64).wrapping_mul(b as i32 as i64);\n" <>
  "    if (p.wrapping_add(1i64 << 53) as u64) <= (2u64 << 53) {\n" <>
  "        return (p as i32) as i64;\n" <>
  "    }\n" <>
  "    int_mul_slow(a, b)\n" <>
  "}\n" <>
  "#[cold]\n" <>
  "#[inline(never)]\n" <>
  "fn int_mul_slow(a: i64, b: i64) -> i64 {\n" <>
  "    (((a as i32 as f64) * (b as i32 as f64)) as i64) as i32 as i64\n" <>
  "}\n" <>
  "#[cold]\n" <>
  "#[inline(never)]\n" <>
  "pub fn rem_euclid_i32_slow(x: i32, k: i32) -> i32 {\n" <>
  "    x.rem_euclid(k)\n" <>
  "}\n" <>
  "#[inline]\n" <>
  "fn is_sorted_asc_i64(s: &[i64]) -> bool {\n" <>
  "    let n = s.len();\n" <>
  "    let mut i = 1usize;\n" <>
  "    while i + 4 <= n {\n" <>
  "        if (s[i - 1] > s[i]) | (s[i] > s[i + 1]) | (s[i + 1] > s[i + 2]) | (s[i + 2] > s[i + 3]) {\n" <>
  "            return false;\n" <>
  "        }\n" <>
  "        i += 4;\n" <>
  "    }\n" <>
  "    while i < n {\n" <>
  "        if s[i - 1] > s[i] { return false; }\n" <>
  "        i += 1;\n" <>
  "    }\n" <>
  "    true\n" <>
  "}\n" <>
  "#[inline]\n" <>
  "fn is_sorted_desc_i64(s: &[i64]) -> bool {\n" <>
  "    let n = s.len();\n" <>
  "    let mut i = 1usize;\n" <>
  "    while i + 4 <= n {\n" <>
  "        if (s[i - 1] < s[i]) | (s[i] < s[i + 1]) | (s[i + 1] < s[i + 2]) | (s[i + 2] < s[i + 3]) {\n" <>
  "            return false;\n" <>
  "        }\n" <>
  "        i += 4;\n" <>
  "    }\n" <>
  "    while i < n {\n" <>
  "        if s[i - 1] < s[i] { return false; }\n" <>
  "        i += 1;\n" <>
  "    }\n" <>
  "    true\n" <>
  "}\n" <>
  "#[inline]\n" <>
  "fn rev_copy_vec<T: Copy>(s: &[T]) -> Vec<T> {\n" <>
  "    let n = s.len();\n" <>
  "    let mut out: Vec<T> = Vec::with_capacity(n);\n" <>
  "    unsafe {\n" <>
  "        let src = s.as_ptr();\n" <>
  "        let dst: *mut T = out.as_mut_ptr();\n" <>
  "        let mut k = 0usize;\n" <>
  "        while k < n {\n" <>
  "            *dst.add(k) = *src.add(n - 1 - k);\n" <>
  "            k += 1;\n" <>
  "        }\n" <>
  "        out.set_len(n);\n" <>
  "    }\n" <>
  "    out\n" <>
  "}\n" <>
  "#[inline(always)]\n" <>
  "pub fn purust_slice_eq_i32(a: &[i32], b: &[i32]) -> bool { a == b }\n" <>
  "#[inline]\n" <>
  "fn is_sorted_asc_i32(s: &[i32]) -> bool {\n" <>
  "    s.windows(2).all(|w| w[0] <= w[1])\n" <>
  "}\n" <>
  "#[inline]\n" <>
  "fn is_sorted_desc_i32(s: &[i32]) -> bool {\n" <>
  "    s.windows(2).all(|w| w[0] >= w[1])\n" <>
  "}\n" <>
  "#[inline]\n" <>
  "pub fn sort_int32_array_asc(ints: std::rc::Rc<Vec<i32>>, xs: Value) -> Value {\n" <>
  "    let s = ints.as_slice();\n" <>
  "    if s.len() <= 1 || (s[0] <= s[1] && is_sorted_asc_i32(s)) {\n" <>
  "        return Value::Int32Array(ints);\n" <>
  "    }\n" <>
  "    if s[0] >= s[1] && is_sorted_desc_i32(s) {\n" <>
  "        drop(xs);\n" <>
  "        let out = match std::rc::Rc::try_unwrap(ints) {\n" <>
  "            Ok(mut v) => { v.reverse(); v }\n" <>
  "            Err(rc) => rev_copy_vec(rc.as_slice()),\n" <>
  "        };\n" <>
  "        return Value::Int32Array(std::rc::Rc::new(out));\n" <>
  "    }\n" <>
  "    drop(xs);\n" <>
  "    let mut out = std::rc::Rc::try_unwrap(ints).unwrap_or_else(|rc| (*rc).clone());\n" <>
  "    out.sort_unstable();\n" <>
  "    Value::Int32Array(std::rc::Rc::new(out))\n" <>
  "}\n" <>
  "#[inline]\n" <>
  "pub fn sort_int32_array_desc(ints: std::rc::Rc<Vec<i32>>, xs: Value) -> Value {\n" <>
  "    let s = ints.as_slice();\n" <>
  "    if s.len() <= 1 || (s[0] >= s[1] && is_sorted_desc_i32(s)) {\n" <>
  "        return Value::Int32Array(ints);\n" <>
  "    }\n" <>
  "    if s[0] <= s[1] && is_sorted_asc_i32(s) {\n" <>
  "        drop(xs);\n" <>
  "        let out = match std::rc::Rc::try_unwrap(ints) {\n" <>
  "            Ok(mut v) => { v.reverse(); v }\n" <>
  "            Err(rc) => rev_copy_vec(rc.as_slice()),\n" <>
  "        };\n" <>
  "        return Value::Int32Array(std::rc::Rc::new(out));\n" <>
  "    }\n" <>
  "    drop(xs);\n" <>
  "    let mut out = std::rc::Rc::try_unwrap(ints).unwrap_or_else(|rc| (*rc).clone());\n" <>
  "    out.sort_unstable_by(|a, b| b.cmp(a));\n" <>
  "    Value::Int32Array(std::rc::Rc::new(out))\n" <>
  "}\n" <>
  "#[inline]\n" <>
  "pub fn sort_int_array_asc(ints: std::rc::Rc<Vec<i64>>, xs: Value) -> Value {\n" <>
  "    let s = ints.as_slice();\n" <>
  "    if s.len() <= 1 || (s[0] <= s[1] && is_sorted_asc_i64(s)) {\n" <>
  "        return Value::IntArray(ints);\n" <>
  "    }\n" <>
  "    if s[0] >= s[1] && is_sorted_desc_i64(s) {\n" <>
  "        drop(xs);\n" <>
  "        let out = match std::rc::Rc::try_unwrap(ints) {\n" <>
  "            Ok(mut v) => { v.reverse(); v }\n" <>
  "            Err(rc) => rev_copy_vec(rc.as_slice()),\n" <>
  "        };\n" <>
  "        return Value::IntArray(std::rc::Rc::new(out));\n" <>
  "    }\n" <>
  "    drop(xs);\n" <>
  "    let mut out = std::rc::Rc::try_unwrap(ints).unwrap_or_else(|rc| (*rc).clone());\n" <>
  "    out.sort_unstable();\n" <>
  "    Value::IntArray(std::rc::Rc::new(out))\n" <>
  "}\n" <>
  "#[inline]\n" <>
  "pub fn sort_int_array_desc(ints: std::rc::Rc<Vec<i64>>, xs: Value) -> Value {\n" <>
  "    let s = ints.as_slice();\n" <>
  "    if s.len() <= 1 || (s[0] >= s[1] && is_sorted_desc_i64(s)) {\n" <>
  "        return Value::IntArray(ints);\n" <>
  "    }\n" <>
  "    if s[0] <= s[1] && is_sorted_asc_i64(s) {\n" <>
  "        drop(xs);\n" <>
  "        let out = match std::rc::Rc::try_unwrap(ints) {\n" <>
  "            Ok(mut v) => { v.reverse(); v }\n" <>
  "            Err(rc) => rev_copy_vec(rc.as_slice()),\n" <>
  "        };\n" <>
  "        return Value::IntArray(std::rc::Rc::new(out));\n" <>
  "    }\n" <>
  "    drop(xs);\n" <>
  "    let mut out = std::rc::Rc::try_unwrap(ints).unwrap_or_else(|rc| (*rc).clone());\n" <>
  "    out.sort_unstable_by(|a, b| b.cmp(a));\n" <>
  "    Value::IntArray(std::rc::Rc::new(out))\n" <>
  "}\n" <>
  "#[inline]\n" <>
  "pub fn sort_number_array_asc(nums: std::rc::Rc<Vec<f64>>, xs: Value) -> Value {\n" <>
  "    let s = nums.as_slice();\n" <>
  "    if s.len() <= 1 || (s[0] <= s[1] && s.windows(2).all(|w| w[0] <= w[1])) {\n" <>
  "        return Value::NumberArray(nums);\n" <>
  "    }\n" <>
  "    if s[0] >= s[1] && s.windows(2).all(|w| w[0] >= w[1]) {\n" <>
  "        drop(xs);\n" <>
  "        let out = match std::rc::Rc::try_unwrap(nums) {\n" <>
  "            Ok(mut v) => { v.reverse(); v }\n" <>
  "            Err(rc) => rev_copy_vec(rc.as_slice()),\n" <>
  "        };\n" <>
  "        return Value::NumberArray(std::rc::Rc::new(out));\n" <>
  "    }\n" <>
  "    drop(xs);\n" <>
  "    let mut out = std::rc::Rc::try_unwrap(nums).unwrap_or_else(|rc| (*rc).clone());\n" <>
  "    out.sort_unstable_by(|a, b| if *a < *b { std::cmp::Ordering::Less } else if *a > *b { std::cmp::Ordering::Greater } else { std::cmp::Ordering::Equal });\n" <>
  "    Value::NumberArray(std::rc::Rc::new(out))\n" <>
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
  "#[inline(always)]\n" <>
  "pub fn mk_shared_string(val: String) -> UnknownType {\n" <>
  "    if val.len() <= 32 { Value::String(val) } else { Value::SharedString(std::rc::Rc::new(PurustStr::from_string(val))) }\n" <>
  "}\n" <>
  "#[inline(always)]\n" <>
  "pub fn mk_string(val: &str) -> UnknownType {\n" <>
  "    if val.len() <= 32 { Value::String(val.to_owned()) } else { Value::SharedString(std::rc::Rc::new(PurustStr::from_str_slice(val))) }\n" <>
  "}\n" <>
  "    #[inline(always)]\n" <>
  "pub fn mk_char(val: char) -> UnknownType { Value::Char(val) }\n" <>
  "    #[inline(always)]\n" <>
  "pub fn mk_array(val: Vec<UnknownType>) -> UnknownType { Value::Array(std::rc::Rc::new(val)) }\n\n" <>
  "    #[inline(always)]\n" <>
  "pub fn mk_int32_array(val: Vec<i32>) -> UnknownType { Value::Int32Array(std::rc::Rc::new(val)) }\n\n" <>
  "    #[inline(always)]\n" <>
  "pub fn mk_int_array(val: Vec<i64>) -> UnknownType { Value::IntArray(std::rc::Rc::new(val)) }\n\n" <>
  "    #[inline(always)]\n" <>
  "pub fn mk_number_array(val: Vec<f64>) -> UnknownType { Value::NumberArray(std::rc::Rc::new(val)) }\n\n"
