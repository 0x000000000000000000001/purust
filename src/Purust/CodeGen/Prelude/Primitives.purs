-- | Static Rust runtime primitives for UTF-16 strings, 32-bit Int arithmetic, array sorting, and Value constructors.
module Purust.CodeGen.Prelude.Primitives
  ( primitivesRuntimeSource
  ) where

import Prelude
import Purust.CodeGen.Prelude.BoxedArrayOps (boxedArrayOpsRuntimeSource)
import Purust.CodeGen.Prelude.PerceusAdt (perceusAdtRuntimeSource)
import Purust.CodeGen.Prelude.StackStrings (stackStringsRuntimeSource)
import Purust.CodeGen.Prelude.StringSearch (stringSearchRuntimeSource)

primitivesRuntimeSource :: String
primitivesRuntimeSource =
  "#[inline]\n" <>
  "pub fn str_cu_length(s: &str) -> i64 {\n" <>
  "    let bytes = s.as_bytes();\n" <>
  "    let mut cont = 0usize;\n" <>
  "    let mut chunks = bytes.chunks_exact(16);\n" <>
  "    for chunk in &mut chunks {\n" <>
  "        let mut c = 0u8;\n" <>
  "        for &b in chunk { c += ((b as i8) < -64) as u8; }\n" <>
  "        cont += c as usize;\n" <>
  "    }\n" <>
  "    for &b in chunks.remainder() { cont += ((b as i8) < -64) as usize; }\n" <>
  "    (bytes.len() - cont) as i64\n" <>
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
  "#[inline(always)]\n" <>
  "pub fn str_cu_take_slice_ascii(n: i64, s: &str) -> &str {\n" <>
  "    if n <= 0 { \"\" } else { let idx = (n as usize).min(s.len()); &s[..idx] }\n" <>
  "}\n" <>
  "#[inline(always)]\n" <>
  "pub fn str_cu_drop_slice_ascii(n: i64, s: &str) -> &str {\n" <>
  "    if n <= 0 { s } else { let idx = (n as usize).min(s.len()); &s[idx..] }\n" <>
  "}\n" <>
  "#[inline(always)]\n" <>
  "pub unsafe fn str_cu_take_slice_ascii_unchecked(n: i64, s: &str) -> &str {\n" <>
  "    if n <= 0 { \"\" } else { let idx = (n as usize).min(s.len()); std::str::from_utf8_unchecked(s.as_bytes().get_unchecked(..idx)) }\n" <>
  "}\n" <>
  "#[inline(always)]\n" <>
  "pub unsafe fn str_cu_drop_slice_ascii_unchecked(n: i64, s: &str) -> &str {\n" <>
  "    if n <= 0 { s } else { let idx = (n as usize).min(s.len()); std::str::from_utf8_unchecked(s.as_bytes().get_unchecked(idx..)) }\n" <>
  "}\n" <>
  stackStringsRuntimeSource <>
  "#[inline]\n" <>
  "pub fn str_split_ref(pat: &str, s: &str) -> UnknownType {\n" <>
  "    let parts: Vec<UnknownType> = if pat.is_empty() {\n" <>
  "        if s.is_empty() {\n" <>
  "            vec![]\n" <>
  "        } else if s.is_ascii() {\n" <>
  "            let mut out = Vec::with_capacity(s.len());\n" <>
  "            for &b in s.as_bytes() {\n" <>
  "                out.push(Value::SharedString(PursString::from_char(b as char)));\n" <>
  "            }\n" <>
  "            out\n" <>
  "        } else {\n" <>
  "            s.chars().map(|c| Value::SharedString(PursString::from_char(c))).collect()\n" <>
  "        }\n" <>
  "    } else {\n" <>
  "        s.split(pat).map(|part| Value::SharedString(PursString::from_str_slice(part))).collect()\n" <>
  "    };\n" <>
  "    mk_array(parts)\n" <>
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
  "#[inline(always)]\n" <>
  "fn str_cp_take_step<const CHUNK: usize>(bytes: &[u8], len: usize, pos: &mut usize, taken: &mut usize) {\n" <>
  "    let p = *pos;\n" <>
  "    let b0 = &bytes[p..p + CHUNK];\n" <>
  "    let b1 = &bytes[p + 1..p + CHUNK + 1];\n" <>
  "    let b3 = &bytes[p + 3..p + CHUNK + 3];\n" <>
  "    let b4 = &bytes[p + 4..p + CHUNK + 4];\n" <>
  "    let mut cu: u8 = 0;\n" <>
  "    let mut pairs: u8 = 0;\n" <>
  "    for i in 0..CHUNK {\n" <>
  "        let c = b0[i];\n" <>
  "        cu += ((c as i8) >= -64) as u8;\n" <>
  "        pairs += ((c == 0xEE) & ((b1[i] & 0xF0) == 0x80) & (b3[i] == 0xEE) & ((b4[i] & 0xF0) == 0x90)) as u8;\n" <>
  "    }\n" <>
  "    let mut next_pos = p + CHUNK;\n" <>
  "    while next_pos < len && (bytes[next_pos] as i8) < -64 {\n" <>
  "        next_pos += 1;\n" <>
  "    }\n" <>
  "    let mut extra_pair = 0usize;\n" <>
  "    if next_pos >= 3 && next_pos + 2 < len\n" <>
  "        && bytes[next_pos - 3] == 0xEE && (bytes[next_pos - 2] & 0xF0) == 0x80\n" <>
  "        && bytes[next_pos] == 0xEE && (bytes[next_pos + 1] & 0xF0) == 0x90\n" <>
  "    {\n" <>
  "        next_pos += 3;\n" <>
  "        extra_pair = 1;\n" <>
  "    }\n" <>
  "    *pos = next_pos;\n" <>
  "    *taken += (cu as usize) - ((pairs as usize) - extra_pair);\n" <>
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
  "    while taken + 128 <= limit && pos + 133 <= len {\n" <>
  "        str_cp_take_step::<128>(bytes, len, &mut pos, &mut taken);\n" <>
  "    }\n" <>
  "    while taken + 16 <= limit && pos + 21 <= len {\n" <>
  "        str_cp_take_step::<16>(bytes, len, &mut pos, &mut taken);\n" <>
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
  stringSearchRuntimeSource <>
  "#[inline]\n" <>
  "pub fn purust_ascii_to_lower(s: &str) -> String {\n" <>
  "    let bytes = s.as_bytes();\n" <>
  "    let mut out = Vec::with_capacity(bytes.len());\n" <>
  "    out.extend(bytes.iter().map(|&b| b.to_ascii_lowercase()));\n" <>
  "    unsafe { String::from_utf8_unchecked(out) }\n" <>
  "}\n" <>
  "#[inline]\n" <>
  "pub fn purust_ascii_to_upper(s: &str) -> String {\n" <>
  "    let bytes = s.as_bytes();\n" <>
  "    let mut out = Vec::with_capacity(bytes.len());\n" <>
  "    out.extend(bytes.iter().map(|&b| b.to_ascii_uppercase()));\n" <>
  "    unsafe { String::from_utf8_unchecked(out) }\n" <>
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
  "pub fn sort_int32_array_asc(ints: perceus_ptr::PerceusPtr<Vec<i32>>, xs: Value) -> Value {\n" <>
  "    let s = ints.as_slice();\n" <>
  "    if s.len() <= 1 || (s[0] <= s[1] && is_sorted_asc_i32(s)) {\n" <>
  "        return Value::Int32Array(ints);\n" <>
  "    }\n" <>
  "    if s[0] >= s[1] && is_sorted_desc_i32(s) {\n" <>
  "        drop(xs);\n" <>
  "        let out = match perceus_ptr::PerceusPtr::try_unwrap(ints) {\n" <>
  "            Ok(mut v) => { v.reverse(); v }\n" <>
  "            Err(rc) => rev_copy_vec(rc.as_slice()),\n" <>
  "        };\n" <>
  "        return Value::Int32Array(perceus_ptr::PerceusPtr::new(out));\n" <>
  "    }\n" <>
  "    drop(xs);\n" <>
  "    let mut out = perceus_ptr::PerceusPtr::try_unwrap(ints).unwrap_or_else(|rc| (*rc).clone());\n" <>
  "    out.sort_unstable();\n" <>
  "    Value::Int32Array(perceus_ptr::PerceusPtr::new(out))\n" <>
  "}\n" <>
  "#[inline]\n" <>
  "pub fn sort_int32_array_desc(ints: perceus_ptr::PerceusPtr<Vec<i32>>, xs: Value) -> Value {\n" <>
  "    let s = ints.as_slice();\n" <>
  "    if s.len() <= 1 || (s[0] >= s[1] && is_sorted_desc_i32(s)) {\n" <>
  "        return Value::Int32Array(ints);\n" <>
  "    }\n" <>
  "    if s[0] <= s[1] && is_sorted_asc_i32(s) {\n" <>
  "        drop(xs);\n" <>
  "        let out = match perceus_ptr::PerceusPtr::try_unwrap(ints) {\n" <>
  "            Ok(mut v) => { v.reverse(); v }\n" <>
  "            Err(rc) => rev_copy_vec(rc.as_slice()),\n" <>
  "        };\n" <>
  "        return Value::Int32Array(perceus_ptr::PerceusPtr::new(out));\n" <>
  "    }\n" <>
  "    drop(xs);\n" <>
  "    let mut out = perceus_ptr::PerceusPtr::try_unwrap(ints).unwrap_or_else(|rc| (*rc).clone());\n" <>
  "    out.sort_unstable_by(|a, b| b.cmp(a));\n" <>
  "    Value::Int32Array(perceus_ptr::PerceusPtr::new(out))\n" <>
  "}\n" <>
  "#[inline]\n" <>
  "pub fn sort_int_array_asc(ints: perceus_ptr::PerceusPtr<Vec<i64>>, xs: Value) -> Value {\n" <>
  "    let s = ints.as_slice();\n" <>
  "    if s.len() <= 1 || (s[0] <= s[1] && is_sorted_asc_i64(s)) {\n" <>
  "        return Value::IntArray(ints);\n" <>
  "    }\n" <>
  "    if s[0] >= s[1] && is_sorted_desc_i64(s) {\n" <>
  "        drop(xs);\n" <>
  "        let out = match perceus_ptr::PerceusPtr::try_unwrap(ints) {\n" <>
  "            Ok(mut v) => { v.reverse(); v }\n" <>
  "            Err(rc) => rev_copy_vec(rc.as_slice()),\n" <>
  "        };\n" <>
  "        return Value::IntArray(perceus_ptr::PerceusPtr::new(out));\n" <>
  "    }\n" <>
  "    drop(xs);\n" <>
  "    let mut out = perceus_ptr::PerceusPtr::try_unwrap(ints).unwrap_or_else(|rc| (*rc).clone());\n" <>
  "    out.sort_unstable();\n" <>
  "    Value::IntArray(perceus_ptr::PerceusPtr::new(out))\n" <>
  "}\n" <>
  "#[inline]\n" <>
  "pub fn sort_int_array_desc(ints: perceus_ptr::PerceusPtr<Vec<i64>>, xs: Value) -> Value {\n" <>
  "    let s = ints.as_slice();\n" <>
  "    if s.len() <= 1 || (s[0] >= s[1] && is_sorted_desc_i64(s)) {\n" <>
  "        return Value::IntArray(ints);\n" <>
  "    }\n" <>
  "    if s[0] <= s[1] && is_sorted_asc_i64(s) {\n" <>
  "        drop(xs);\n" <>
  "        let out = match perceus_ptr::PerceusPtr::try_unwrap(ints) {\n" <>
  "            Ok(mut v) => { v.reverse(); v }\n" <>
  "            Err(rc) => rev_copy_vec(rc.as_slice()),\n" <>
  "        };\n" <>
  "        return Value::IntArray(perceus_ptr::PerceusPtr::new(out));\n" <>
  "    }\n" <>
  "    drop(xs);\n" <>
  "    let mut out = perceus_ptr::PerceusPtr::try_unwrap(ints).unwrap_or_else(|rc| (*rc).clone());\n" <>
  "    out.sort_unstable_by(|a, b| b.cmp(a));\n" <>
  "    Value::IntArray(perceus_ptr::PerceusPtr::new(out))\n" <>
  "}\n" <>
  "#[inline]\n" <>
  "pub fn sort_number_array_asc(nums: perceus_ptr::PerceusPtr<Vec<f64>>, xs: Value) -> Value {\n" <>
  "    let s = nums.as_slice();\n" <>
  "    if s.len() <= 1 || (s[0] <= s[1] && s.windows(2).all(|w| w[0] <= w[1])) {\n" <>
  "        return Value::NumberArray(nums);\n" <>
  "    }\n" <>
  "    if s[0] >= s[1] && s.windows(2).all(|w| w[0] >= w[1]) {\n" <>
  "        drop(xs);\n" <>
  "        let out = match perceus_ptr::PerceusPtr::try_unwrap(nums) {\n" <>
  "            Ok(mut v) => { v.reverse(); v }\n" <>
  "            Err(rc) => rev_copy_vec(rc.as_slice()),\n" <>
  "        };\n" <>
  "        return Value::NumberArray(perceus_ptr::PerceusPtr::new(out));\n" <>
  "    }\n" <>
  "    drop(xs);\n" <>
  "    let mut out = perceus_ptr::PerceusPtr::try_unwrap(nums).unwrap_or_else(|rc| (*rc).clone());\n" <>
  "    out.sort_unstable_by(|a, b| if *a < *b { std::cmp::Ordering::Less } else if *a > *b { std::cmp::Ordering::Greater } else { std::cmp::Ordering::Equal });\n" <>
  "    Value::NumberArray(perceus_ptr::PerceusPtr::new(out))\n" <>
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
  "    #[inline(always)]\n" <>
  "pub fn mk_float32(val: f32) -> UnknownType { Value::Float32(val) }\n" <>
  "    #[inline]\n" <>
  "#[inline(always)]\n" <>
  "pub fn mk_shared_string(val: impl Into<PursString>) -> UnknownType {\n" <>
  "    Value::SharedString(val.into())\n" <>
  "}\n" <>
  "#[inline(always)]\n" <>
  "pub fn mk_string(val: &str) -> UnknownType {\n" <>
  "    Value::SharedString(PursString::from_str_slice(val))\n" <>
  "}\n" <>
  "    #[inline(always)]\n" <>
  "pub fn mk_char(val: char) -> UnknownType { Value::Char(val) }\n" <>
  "    #[inline(always)]\n" <>
  "pub fn mk_array(val: Vec<UnknownType>) -> UnknownType { if val.is_empty() { Value::EmptyArray } else { Value::Array(perceus_ptr::PerceusPtr::new(val)) } }\n\n" <>
  "    #[inline(always)]\n" <>
  "pub fn mk_int32_array(val: Vec<i32>) -> UnknownType { if val.is_empty() { Value::EmptyArray } else { Value::Int32Array(perceus_ptr::PerceusPtr::new(val)) } }\n\n" <>
  "    #[inline(always)]\n" <>
  "pub fn mk_int_array(val: Vec<i64>) -> UnknownType { if val.is_empty() { Value::EmptyArray } else { Value::IntArray(perceus_ptr::PerceusPtr::new(val)) } }\n\n" <>
  "    #[inline(always)]\n" <>
  "pub fn mk_number_array(val: Vec<f64>) -> UnknownType { if val.is_empty() { Value::EmptyArray } else { Value::NumberArray(perceus_ptr::PerceusPtr::new(val)) } }\n\n" <>
  "    #[inline(always)]\n" <>
  "pub fn mk_float32_array(val: Vec<f32>) -> UnknownType { if val.is_empty() { Value::EmptyArray } else { Value::Float32Array(perceus_ptr::PerceusPtr::new(val)) } }\n\n" <>
  "pub trait PurustVecLike<T> {\n" <>
  "    fn purust_new_vec() -> Self;\n" <>
  "    fn purust_as_slice(&self) -> &[T];\n" <>
  "    fn purust_make_mut(&mut self) -> &mut Vec<T>;\n" <>
  "}\n" <>
  "impl<T> PurustVecLike<T> for Vec<T> {\n" <>
  "    #[inline(always)] fn purust_new_vec() -> Self { Vec::new() }\n" <>
  "    #[inline(always)] fn purust_as_slice(&self) -> &[T] { self.as_slice() }\n" <>
  "    #[inline(always)] fn purust_make_mut(&mut self) -> &mut Vec<T> { self }\n" <>
  "}\n" <>
  "impl<T: Clone> PurustVecLike<T> for perceus_ptr::PerceusPtr<Vec<T>> {\n" <>
  "    #[inline(always)] fn purust_new_vec() -> Self { perceus_ptr::PerceusPtr::new(Vec::new()) }\n" <>
  "    #[inline(always)] fn purust_as_slice(&self) -> &[T] { self.as_slice() }\n" <>
  "    #[inline(always)] fn purust_make_mut(&mut self) -> &mut Vec<T> { perceus_ptr::PerceusPtr::make_mut(self) }\n" <>
  "}\n\n" <>
  "    #[inline(always)]\n" <>
  "pub fn mk_bytes_shared(val: Vec<u8>) -> std::rc::Rc<Vec<u8>> { std::rc::Rc::new(val) }\n\n" <>
  "    #[inline(always)]\n" <>
  "pub fn mk_bytes(val: Vec<u8>) -> UnknownType { Value::box_shared(std::rc::Rc::new(val)) }\n\n" <>
  "    #[inline(always)]\n" <>
  "pub fn bytes_to_vec(val: std::rc::Rc<Vec<u8>>) -> Vec<u8> { std::rc::Rc::unwrap_or_clone(val) }\n\n" <>
  boxedArrayOpsRuntimeSource <>
  "#[inline]\n" <>
  "pub fn purust_nub_i32_slice(xs: &[i32]) -> UnknownType {\n" <>
  "    if xs.is_empty() { return mk_int32_array(Vec::new()); }\n" <>
  "    let mut min_v = xs[0];\n" <>
  "    let mut max_v = xs[0];\n" <>
  "    for &x in &xs[1..] {\n" <>
  "        if x < min_v { min_v = x; }\n" <>
  "        if x > max_v { max_v = x; }\n" <>
  "    }\n" <>
  "    let span: u64 = (max_v as i64 - min_v as i64) as u64;\n" <>
  "    if span < 512 {\n" <>
  "        let mut bits = [0u64; 8];\n" <>
  "        let mut out = Vec::with_capacity(xs.len().min((span as usize) + 1));\n" <>
  "        for &x in xs {\n" <>
  "            let idx = (x as i64 - min_v as i64) as usize;\n" <>
  "            let w = idx >> 6;\n" <>
  "            let mask = 1u64 << (idx & 63);\n" <>
  "            if (bits[w] & mask) == 0 {\n" <>
  "                bits[w] |= mask;\n" <>
  "                out.push(x);\n" <>
  "            }\n" <>
  "        }\n" <>
  "        return mk_int32_array(out);\n" <>
  "    }\n" <>
  "    if span < 8192 {\n" <>
  "        let mut bits = [0u64; 128];\n" <>
  "        let mut out = Vec::with_capacity(xs.len().min((span as usize) + 1));\n" <>
  "        for &x in xs {\n" <>
  "            let idx = (x as i64 - min_v as i64) as usize;\n" <>
  "            let w = idx >> 6;\n" <>
  "            let mask = 1u64 << (idx & 63);\n" <>
  "            if (bits[w] & mask) == 0 {\n" <>
  "                bits[w] |= mask;\n" <>
  "                out.push(x);\n" <>
  "            }\n" <>
  "        }\n" <>
  "        return mk_int32_array(out);\n" <>
  "    }\n" <>
  "    let mut seen: std::collections::HashSet<i32, std::hash::BuildHasherDefault<PurustFxHasher>> = std::collections::HashSet::with_capacity_and_hasher(xs.len(), Default::default());\n" <>
  "    let mut out = Vec::with_capacity(xs.len());\n" <>
  "    for &x in xs { if seen.insert(x) { out.push(x); } }\n" <>
  "    mk_int32_array(out)\n" <>
  "}\n\n" <>
  "#[inline]\n" <>
  "pub fn purust_nub_i64_slice(xs: &[i64]) -> UnknownType {\n" <>
  "    if xs.is_empty() { return mk_int_array(Vec::new()); }\n" <>
  "    let mut min_v = xs[0];\n" <>
  "    let mut max_v = xs[0];\n" <>
  "    for &x in &xs[1..] {\n" <>
  "        if x < min_v { min_v = x; }\n" <>
  "        if x > max_v { max_v = x; }\n" <>
  "    }\n" <>
  "    let span: u128 = (max_v as i128 - min_v as i128) as u128;\n" <>
  "    if span < 512 {\n" <>
  "        let mut bits = [0u64; 8];\n" <>
  "        let mut out = Vec::with_capacity(xs.len().min((span as usize) + 1));\n" <>
  "        for &x in xs {\n" <>
  "            let idx = (x as i128 - min_v as i128) as usize;\n" <>
  "            let w = idx >> 6;\n" <>
  "            let mask = 1u64 << (idx & 63);\n" <>
  "            if (bits[w] & mask) == 0 {\n" <>
  "                bits[w] |= mask;\n" <>
  "                out.push(x);\n" <>
  "            }\n" <>
  "        }\n" <>
  "        return mk_int_array(out);\n" <>
  "    }\n" <>
  "    if span < 8192 {\n" <>
  "        let mut bits = [0u64; 128];\n" <>
  "        let mut out = Vec::with_capacity(xs.len().min((span as usize) + 1));\n" <>
  "        for &x in xs {\n" <>
  "            let idx = (x as i128 - min_v as i128) as usize;\n" <>
  "            let w = idx >> 6;\n" <>
  "            let mask = 1u64 << (idx & 63);\n" <>
  "            if (bits[w] & mask) == 0 {\n" <>
  "                bits[w] |= mask;\n" <>
  "                out.push(x);\n" <>
  "            }\n" <>
  "        }\n" <>
  "        return mk_int_array(out);\n" <>
  "    }\n" <>
  "    let mut seen: std::collections::HashSet<i64, std::hash::BuildHasherDefault<PurustFxHasher>> = std::collections::HashSet::with_capacity_and_hasher(xs.len(), Default::default());\n" <>
  "    let mut out = Vec::with_capacity(xs.len());\n" <>
  "    for &x in xs { if seen.insert(x) { out.push(x); } }\n" <>
  "    mk_int_array(out)\n" <>
  "}\n\n" <>
  "pub struct PurustVTable {\n" <>
  "    pub type_id: std::any::TypeId,\n" <>
  "    pub clone_rc: unsafe fn(*const ()),\n" <>
  "    pub drop_rc: unsafe fn(*const ()),\n" <>
  "}\n\n" <>
  "struct SyncRawPtr(*const ());\n" <>
  "unsafe impl Send for SyncRawPtr {}\n" <>
  "unsafe impl Sync for SyncRawPtr {}\n\n" <>
  "pub struct PurustShared {\n" <>
  "    ptr: SyncRawPtr,\n" <>
  "    vtable: &'static PurustVTable,\n" <>
  "    _marker: std::marker::PhantomData<std::rc::Rc<dyn std::any::Any>>,\n" <>
  "}\n\n" <>
  "impl PurustShared {\n" <>
  "    #[inline(always)]\n" <>
  "    const fn vtable_of<T: std::any::Any + 'static>() -> &'static PurustVTable {\n" <>
  "        &const {\n" <>
  "            PurustVTable {\n" <>
  "                type_id: std::any::TypeId::of::<T>(),\n" <>
  "                clone_rc: |p: *const ()| unsafe { std::rc::Rc::increment_strong_count(p as *const T) },\n" <>
  "                drop_rc: |p: *const ()| unsafe { std::rc::Rc::decrement_strong_count(p as *const T) },\n" <>
  "            }\n" <>
  "        }\n" <>
  "    }\n" <>
  "    #[inline(always)]\n" <>
  "    pub fn from_rc<T: std::any::Any + 'static>(rc: std::rc::Rc<T>) -> Self {\n" <>
  "        Self { ptr: SyncRawPtr(std::rc::Rc::into_raw(rc) as *const ()), vtable: Self::vtable_of::<T>(), _marker: std::marker::PhantomData }\n" <>
  "    }\n" <>
  "    #[inline(always)]\n" <>
  "    pub fn as_ptr(&self) -> *const () { self.ptr.0 }\n" <>
  "    #[inline(always)]\n" <>
  "    pub fn downcast_ref<T: 'static>(&self) -> Option<&T> {\n" <>
  "        if self.vtable.type_id == std::any::TypeId::of::<T>() {\n" <>
  "            Some(unsafe { &*(self.ptr.0 as *const T) })\n" <>
  "        } else {\n" <>
  "            None\n" <>
  "        }\n" <>
  "    }\n" <>
  "    #[inline(always)]\n" <>
  "    pub fn into_rc<T: std::any::Any + 'static>(self) -> Result<std::rc::Rc<T>, Self> {\n" <>
  "        if self.vtable.type_id == std::any::TypeId::of::<T>() {\n" <>
  "            let p = self.ptr.0 as *const T;\n" <>
  "            std::mem::forget(self);\n" <>
  "            Ok(unsafe { std::rc::Rc::from_raw(p) })\n" <>
  "        } else {\n" <>
  "            Err(self)\n" <>
  "        }\n" <>
  "    }\n" <>
  "    #[inline(always)]\n" <>
  "    pub fn clone_rc<T: std::any::Any + 'static>(&self) -> Option<std::rc::Rc<T>> {\n" <>
  "        if self.vtable.type_id == std::any::TypeId::of::<T>() {\n" <>
  "            unsafe {\n" <>
  "                std::rc::Rc::increment_strong_count(self.ptr.0 as *const T);\n" <>
  "                Some(std::rc::Rc::from_raw(self.ptr.0 as *const T))\n" <>
  "            }\n" <>
  "        } else {\n" <>
  "            None\n" <>
  "        }\n" <>
  "    }\n" <>
  "}\n\n" <>
  "impl Clone for PurustShared {\n" <>
  "    #[inline(always)]\n" <>
  "    fn clone(&self) -> Self {\n" <>
  "        unsafe { (self.vtable.clone_rc)(self.ptr.0); }\n" <>
  "        Self { ptr: SyncRawPtr(self.ptr.0), vtable: self.vtable, _marker: std::marker::PhantomData }\n" <>
  "    }\n" <>
  "}\n\n" <>
  "impl Drop for PurustShared {\n" <>
  "    #[inline(always)]\n" <>
  "    fn drop(&mut self) {\n" <>
  "        unsafe { (self.vtable.drop_rc)(self.ptr.0); }\n" <>
  "    }\n" <>
  "}\n\n" <>
  perceusAdtRuntimeSource <>
  "#[cold]\n#[inline(never)]\nfn purust_show_number_len_slow(abs_n: f64, sign_len: i64) -> i64 {\n" <>
  "    let mut buf = [0u8; 32];\n" <>
  "    sign_len + purust_show_number_buf(&mut buf, abs_n) as i64\n" <>
  "}\n\n" <>
  "#[inline]\npub fn purust_show_number_len(n: f64) -> i64 {\n" <>
  "    if !n.is_finite() {\n" <>
  "        return if n.is_nan() { 3 } else if n < 0.0 { 9 } else { 8 };\n" <>
  "    }\n" <>
  "    if n == 0.0 { return 3; }\n" <>
  "    let sign_len = (n < 0.0) as i64;\n" <>
  "    let abs_n = n.abs();\n" <>
  "    if abs_n < 140_737_488_355_328.0 {\n" <>
  "        let q = abs_n * 4.0;\n" <>
  "        if q.trunc() == q {\n" <>
  "            let qi = q as u64;\n" <>
  "            let frac_len = if (qi & 1) != 0 { 3i64 } else { 2i64 };\n" <>
  "            return sign_len + purust_show_int_len((qi >> 2) as i64) + frac_len;\n" <>
  "        }\n" <>
  "    } else if abs_n < 9_007_199_254_740_992.0 && abs_n.trunc() == abs_n {\n" <>
  "        return sign_len + purust_show_int_len(abs_n as i64) + 2;\n" <>
  "    }\n" <>
  "    if abs_n >= 1e-6 && abs_n < 1e8 {\n" <>
  "        let d = (abs_n * 1_000_000.0).round() as u64;\n" <>
  "        if d > 0 && (d as f64) / 1_000_000.0 == abs_n {\n" <>
  "            let int_part = (d / 1_000_000) as i64;\n" <>
  "            let mut frac = (d % 1_000_000) as u32;\n" <>
  "            if frac == 0 {\n" <>
  "                return sign_len + purust_show_int_len(int_part) + 2;\n" <>
  "            }\n" <>
  "            let mut frac_digits = 6i64;\n" <>
  "            if frac % 1000 == 0 { frac /= 1000; frac_digits -= 3; }\n" <>
  "            if frac % 100 == 0 { frac /= 100; frac_digits -= 2; }\n" <>
  "            if frac % 10 == 0 { frac_digits -= 1; }\n" <>
  "            return sign_len + purust_show_int_len(int_part) + 1 + frac_digits;\n" <>
  "        }\n" <>
  "    }\n" <>
  "    purust_show_number_len_slow(abs_n, sign_len)\n" <>
  "}\n\n" <>
  "#[inline(always)]\npub fn purust_decode_code_point_bytes(bytes: &[u8], pos: &mut usize) -> Option<i64> {\n" <>
  "    let p = *pos;\n" <>
  "    let len = bytes.len();\n" <>
  "    if p >= len { return None; }\n" <>
  "    let b0 = unsafe { *bytes.get_unchecked(p) };\n" <>
  "    if b0 < 0x80 {\n" <>
  "        *pos = p + 1;\n" <>
  "        return Some(b0 as i64);\n" <>
  "    }\n" <>
  "    if b0 < 0xE0 {\n" <>
  "        if p + 2 > len { return None; }\n" <>
  "        let b1 = unsafe { *bytes.get_unchecked(p + 1) };\n" <>
  "        *pos = p + 2;\n" <>
  "        return Some((((b0 & 0x1F) as i64) << 6) | ((b1 & 0x3F) as i64));\n" <>
  "    }\n" <>
  "    if b0 < 0xF0 {\n" <>
  "        if p + 3 > len { return None; }\n" <>
  "        let b1 = unsafe { *bytes.get_unchecked(p + 1) };\n" <>
  "        let b2 = unsafe { *bytes.get_unchecked(p + 2) };\n" <>
  "        if b0 == 0xEE && (b1 & 0xF0) == 0x80 {\n" <>
  "            let hi = (((b1 & 0x0F) as i64) << 6) | ((b2 & 0x3F) as i64);\n" <>
  "            if p + 6 <= len {\n" <>
  "                let b3 = unsafe { *bytes.get_unchecked(p + 3) };\n" <>
  "                let b4 = unsafe { *bytes.get_unchecked(p + 4) };\n" <>
  "                if b3 == 0xEE && (b4 & 0xF0) == 0x90 {\n" <>
  "                    let b5 = unsafe { *bytes.get_unchecked(p + 5) };\n" <>
  "                    let lo = (((b4 & 0x0F) as i64) << 6) | ((b5 & 0x3F) as i64);\n" <>
  "                    *pos = p + 6;\n" <>
  "                    return Some(0x10000 + (hi << 10) + lo);\n" <>
  "                }\n" <>
  "            }\n" <>
  "            *pos = p + 3;\n" <>
  "            return Some(0xD800 + hi);\n" <>
  "        }\n" <>
  "        let c = (((b0 & 0x0F) as u32) << 12) | (((b1 & 0x3F) as u32) << 6) | ((b2 & 0x3F) as u32);\n" <>
  "        *pos = p + 3;\n" <>
  "        return Some((if c < 0xD800 { c } else { c - 0x800 }) as i64);\n" <>
  "    }\n" <>
  "    if p + 4 > len { return None; }\n" <>
  "    let c = (((b0 & 0x07) as u32) << 18) | (((unsafe { *bytes.get_unchecked(p + 1) } & 0x3F) as u32) << 12) | (((unsafe { *bytes.get_unchecked(p + 2) } & 0x3F) as u32) << 6) | ((unsafe { *bytes.get_unchecked(p + 3) } & 0x3F) as u32);\n" <>
  "    *pos = p + 4;\n" <>
  "    Some((c - 0x800) as i64)\n" <>
  "}\n\n" <>
  "#[inline]\npub fn purust_decode_code_point_at(s: &str) -> Option<(i64, usize)> {\n" <>
  "    let mut pos = 0usize;\n" <>
  "    let cp = purust_decode_code_point_bytes(s.as_bytes(), &mut pos)?;\n" <>
  "    Some((cp, pos))\n" <>
  "}\n\n" <>
  "#[inline]\npub fn purust_str_cu_drop_ref(count: i64, s: &str) -> &str {\n" <>
  "    if count <= 0 { return s; }\n" <>
  "    let n = count as usize;\n" <>
  "    let bytes = s.as_bytes();\n" <>
  "    if n >= bytes.len() { return \"\"; }\n" <>
  "    if bytes[..n].is_ascii() { return &s[n..]; }\n" <>
  "    match s.char_indices().nth(n) { Some((offset, _)) => &s[offset..], None => \"\" }\n" <>
  "}\n\n" <>
  "#[inline]\npub fn purust_str_cu_slice_into(out: &mut String, begin: i64, end: i64, s: &str, is_ascii: bool) {\n" <>
  "    if is_ascii || s.is_ascii() {\n" <>
  "        let n = s.len() as i64;\n" <>
  "        let b = if begin < 0 { (n + begin).max(0) } else { begin.min(n) } as usize;\n" <>
  "        let e = if end < 0 { (n + end).max(0) } else { end.min(n) } as usize;\n" <>
  "        if e > b { out.push_str(&s[b..e]); }\n" <>
  "        return;\n" <>
  "    }\n" <>
  "    let cu_len = s.chars().count() as i64;\n" <>
  "    let b = if begin < 0 { (cu_len + begin).max(0) } else { begin.min(cu_len) } as usize;\n" <>
  "    let e = if end < 0 { (cu_len + end).max(0) } else { end.min(cu_len) } as usize;\n" <>
  "    if e <= b { return; }\n" <>
  "    let mut b_off = s.len();\n" <>
  "    let mut e_off = s.len();\n" <>
  "    for (idx, (byte_i, _)) in s.char_indices().enumerate() {\n" <>
  "        if idx == b { b_off = byte_i; }\n" <>
  "        if idx == e { e_off = byte_i; break; }\n" <>
  "    }\n" <>
  "    if e_off > b_off { out.push_str(&s[b_off..e_off]); }\n" <>
  "}\n\n" <>
  "#[inline]\npub fn purust_int_from_string_opt(radix: i64, s: &str) -> Option<i64> {\n" <>
  "    assert!((2..=36).contains(&radix), \"Data.Int: invalid Radix\");\n" <>
  "    i32::from_str_radix(s, radix as u32).ok().map(i64::from)\n" <>
  "}\n\n" <>
  "#[inline]\npub fn purust_char_to_enum_opt(n: i64) -> Option<char> {\n" <>
  "    if (0..=65535).contains(&n) { Some(purust_char_from_code_unit(n as u16)) } else { None }\n" <>
  "}\n\n" <>
  "#[inline]\npub fn purust_slice_eq_i64(a: &[i64], b: &[i64]) -> bool {\n" <>
  "    if a.len() != b.len() { return false; }\n" <>
  "    let n = a.len();\n" <>
  "    let mut i = 0usize;\n" <>
  "    while i + 4 <= n {\n" <>
  "        let d = (a[i] ^ b[i]) | (a[i + 1] ^ b[i + 1]) | (a[i + 2] ^ b[i + 2]) | (a[i + 3] ^ b[i + 3]);\n" <>
  "        if d != 0 { return false; }\n" <>
  "        i += 4;\n" <>
  "    }\n" <>
  "    while i < n {\n" <>
  "        if a[i] != b[i] { return false; }\n" <>
  "        i += 1;\n" <>
  "    }\n" <>
  "    true\n" <>
  "}\n\n" <>
  "#[inline(always)]\npub fn purust_str_count_prefix<F: FnMut(char) -> bool>(s: &str, mut pred: F) -> i64 {\n" <>
  "    let bytes = s.as_bytes();\n" <>
  "    let mut i = 0usize;\n" <>
  "    while i < bytes.len() {\n" <>
  "        let b = bytes[i];\n" <>
  "        if b < 0x80 {\n" <>
  "            if !pred(b as char) { return i as i64; }\n" <>
  "            i += 1;\n" <>
  "        } else {\n" <>
  "            return i as i64 + s[i..].chars().take_while(|c| pred(*c)).count() as i64;\n" <>
  "        }\n" <>
  "    }\n" <>
  "    i as i64\n" <>
  "}\n\n" <>
  "#[inline]\npub fn purust_concat_string_slice(out: &mut String, items: &[Value]) {\n" <>
  "    let mut add = 0usize;\n" <>
  "    let mut all_str = true;\n" <>
  "    for item in items {\n" <>
  "        if let Value::String(s) = item { add += s.len(); } else { all_str = false; add += item.unwrap_string_ref().len(); }\n" <>
  "    }\n" <>
  "    out.reserve(add);\n" <>
  "    unsafe {\n" <>
  "        let buf = out.as_mut_vec();\n" <>
  "        let mut dst = buf.as_mut_ptr().add(buf.len());\n" <>
  "        if all_str {\n" <>
  "            for item in items {\n" <>
  "                let b = match item { Value::String(s) => s.as_bytes(), _ => std::hint::unreachable_unchecked() };\n" <>
  "                let n = b.len();\n" <>
  "                if n <= 8 { let src = b.as_ptr(); for k in 0..n { *dst.add(k) = *src.add(k); } }\n" <>
  "                else { std::ptr::copy_nonoverlapping(b.as_ptr(), dst, n); }\n" <>
  "                dst = dst.add(n);\n" <>
  "            }\n" <>
  "        } else {\n" <>
  "            for item in items {\n" <>
  "                let b = item.unwrap_string_ref().as_bytes();\n" <>
  "                let n = b.len();\n" <>
  "                if n <= 8 { let src = b.as_ptr(); for k in 0..n { *dst.add(k) = *src.add(k); } }\n" <>
  "                else { std::ptr::copy_nonoverlapping(b.as_ptr(), dst, n); }\n" <>
  "                dst = dst.add(n);\n" <>
  "            }\n" <>
  "        }\n" <>
  "        buf.set_len(dst.offset_from(buf.as_ptr()) as usize);\n" <>
  "    }\n" <>
  "}\n\n" <>
  "#[inline(never)]\npub fn __purust_outline<R, F: FnOnce() -> R>(f: F) -> R { f() }\n\n" <>
  "pub fn __purust_outline_branch<R, F: FnOnce() -> R>(f: F) -> R { f() }\n\n"
