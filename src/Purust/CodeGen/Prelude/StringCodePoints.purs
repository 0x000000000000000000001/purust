-- | Fast unboxed CodePoints array conversion and joinWith runtime helpers for `purust_core`.
module Purust.CodeGen.Prelude.StringCodePoints
  ( stringCodePointsRuntimeSource
  ) where

import Prelude

stringCodePointsRuntimeSource :: String
stringCodePointsRuntimeSource =
  "#[inline(always)]\n" <>
  "unsafe fn purust_write_code_point_unchecked(dst: &mut *mut u8, point: i64) {\n" <>
  "    assert!((0..=0x10ffff).contains(&point), \"Code point out of range\");\n" <>
  "    let p = point as u32;\n" <>
  "    let ptr = *dst;\n" <>
  "    if p < 0x80 {\n" <>
  "        *ptr = p as u8;\n" <>
  "        *dst = ptr.add(1);\n" <>
  "    } else if p < 0x800 {\n" <>
  "        *ptr = (0xC0 | (p >> 6)) as u8;\n" <>
  "        *ptr.add(1) = (0x80 | (p & 0x3F)) as u8;\n" <>
  "        *dst = ptr.add(2);\n" <>
  "    } else if p <= 0xffff {\n" <>
  "        let cp = if p >= 0xD800 { p + 0x800 } else { p };\n" <>
  "        if cp < 0x10000 {\n" <>
  "            *ptr = (0xE0 | (cp >> 12)) as u8;\n" <>
  "            *ptr.add(1) = (0x80 | ((cp >> 6) & 0x3F)) as u8;\n" <>
  "            *ptr.add(2) = (0x80 | (cp & 0x3F)) as u8;\n" <>
  "            *dst = ptr.add(3);\n" <>
  "        } else {\n" <>
  "            *ptr = (0xF0 | (cp >> 18)) as u8;\n" <>
  "            *ptr.add(1) = (0x80 | ((cp >> 12) & 0x3F)) as u8;\n" <>
  "            *ptr.add(2) = (0x80 | ((cp >> 6) & 0x3F)) as u8;\n" <>
  "            *ptr.add(3) = (0x80 | (cp & 0x3F)) as u8;\n" <>
  "            *dst = ptr.add(4);\n" <>
  "        }\n" <>
  "    } else {\n" <>
  "        let value = p - 0x10000;\n" <>
  "        let hi = 0xE000 + (value >> 10);\n" <>
  "        let lo = 0xE400 + (value & 0x3FF);\n" <>
  "        *ptr = 0xEE;\n" <>
  "        *ptr.add(1) = (0x80 | ((hi >> 6) & 0x3F)) as u8;\n" <>
  "        *ptr.add(2) = (0x80 | (hi & 0x3F)) as u8;\n" <>
  "        *ptr.add(3) = 0xEE;\n" <>
  "        *ptr.add(4) = (0x80 | ((lo >> 6) & 0x3F)) as u8;\n" <>
  "        *ptr.add(5) = (0x80 | (lo & 0x3F)) as u8;\n" <>
  "        *dst = ptr.add(6);\n" <>
  "    }\n" <>
  "}\n\n" <>
  "#[cold]\n#[inline(never)]\n" <>
  "fn purust_from_code_point_i32_slow(slice: &[i32]) -> PursString {\n" <>
  "    if slice.len() <= 4096 {\n" <>
  "        let mut out: Vec<u8> = Vec::with_capacity(slice.len() * 6);\n" <>
  "        unsafe {\n" <>
  "            let base = out.as_mut_ptr();\n" <>
  "            let mut dst = base;\n" <>
  "            for &point in slice {\n" <>
  "                purust_write_code_point_unchecked(&mut dst, point as i64);\n" <>
  "            }\n" <>
  "            out.set_len(dst.offset_from(base) as usize);\n" <>
  "            return PursString::from_std_string(String::from_utf8_unchecked(out));\n" <>
  "        }\n" <>
  "    }\n" <>
  "    let mut out: Vec<u8> = Vec::with_capacity(slice.len() * 2);\n" <>
  "    for chunk in slice.chunks(1024) {\n" <>
  "        out.reserve(chunk.len() * 6);\n" <>
  "        unsafe {\n" <>
  "            let base = out.as_mut_ptr().add(out.len());\n" <>
  "            let mut dst = base;\n" <>
  "            for &point in chunk {\n" <>
  "                purust_write_code_point_unchecked(&mut dst, point as i64);\n" <>
  "            }\n" <>
  "            out.set_len(out.len() + dst.offset_from(base) as usize);\n" <>
  "        }\n" <>
  "    }\n" <>
  "    PursString::from_std_string(unsafe { String::from_utf8_unchecked(out) })\n" <>
  "}\n\n" <>
  "#[inline]\n" <>
  "pub fn purust_from_code_point_i32_slice(slice: &[i32]) -> PursString {\n" <>
  "    let len = slice.len();\n" <>
  "    if len == 0 { return PursString::EMPTY; }\n" <>
  "    if len <= PURS_STR_INLINE_CAP {\n" <>
  "        let mut buf = [0u8; 15];\n" <>
  "        let mut acc = 0u32;\n" <>
  "        for i in 0..len {\n" <>
  "            let cp = unsafe { *slice.get_unchecked(i) } as u32;\n" <>
  "            acc |= cp;\n" <>
  "            buf[i] = cp as u8;\n" <>
  "        }\n" <>
  "        if acc < 0x80 {\n" <>
  "            return PursString::from_ascii_bytes(&buf[..len]);\n" <>
  "        }\n" <>
  "        return purust_from_code_point_i32_slow(slice);\n" <>
  "    }\n" <>
  "    let mut acc = 0u32;\n" <>
  "    for &x in slice { acc |= x as u32; }\n" <>
  "    if acc < 0x80 {\n" <>
  "        let mut out: Vec<u8> = Vec::with_capacity(len);\n" <>
  "        out.extend(slice.iter().map(|&x| x as u8));\n" <>
  "        return PursString::from_ascii_owned(unsafe { String::from_utf8_unchecked(out) });\n" <>
  "    }\n" <>
  "    purust_from_code_point_i32_slow(slice)\n" <>
  "}\n\n" <>
  "#[cold]\n#[inline(never)]\n" <>
  "fn purust_from_code_point_i64_slow(slice: &[i64]) -> PursString {\n" <>
  "    let mut out: Vec<u8> = Vec::with_capacity(slice.len().min(4096) * 6);\n" <>
  "    for chunk in slice.chunks(1024) {\n" <>
  "        out.reserve(chunk.len() * 6);\n" <>
  "        unsafe {\n" <>
  "            let base = out.as_mut_ptr().add(out.len());\n" <>
  "            let mut dst = base;\n" <>
  "            for &point in chunk {\n" <>
  "                purust_write_code_point_unchecked(&mut dst, point);\n" <>
  "            }\n" <>
  "            out.set_len(out.len() + dst.offset_from(base) as usize);\n" <>
  "        }\n" <>
  "    }\n" <>
  "    PursString::from_std_string(unsafe { String::from_utf8_unchecked(out) })\n" <>
  "}\n\n" <>
  "#[inline]\n" <>
  "pub fn purust_from_code_point_i64_slice(slice: &[i64]) -> PursString {\n" <>
  "    let len = slice.len();\n" <>
  "    if len == 0 { return PursString::EMPTY; }\n" <>
  "    if len <= PURS_STR_INLINE_CAP {\n" <>
  "        let mut buf = [0u8; 15];\n" <>
  "        let mut acc = 0u64;\n" <>
  "        for i in 0..len {\n" <>
  "            let cp = unsafe { *slice.get_unchecked(i) } as u64;\n" <>
  "            acc |= cp;\n" <>
  "            buf[i] = cp as u8;\n" <>
  "        }\n" <>
  "        if acc < 0x80 {\n" <>
  "            return PursString::from_ascii_bytes(&buf[..len]);\n" <>
  "        }\n" <>
  "        return purust_from_code_point_i64_slow(slice);\n" <>
  "    }\n" <>
  "    let mut acc = 0u64;\n" <>
  "    for &x in slice { acc |= x as u64; }\n" <>
  "    if acc < 0x80 {\n" <>
  "        let mut out: Vec<u8> = Vec::with_capacity(len);\n" <>
  "        out.extend(slice.iter().map(|&x| x as u8));\n" <>
  "        return PursString::from_ascii_owned(unsafe { String::from_utf8_unchecked(out) });\n" <>
  "    }\n" <>
  "    purust_from_code_point_i64_slow(slice)\n" <>
  "}\n\n" <>
  "#[cold]\n#[inline(never)]\n" <>
  "fn purust_from_code_point_boxed_slice(slice: &[Value]) -> PursString {\n" <>
  "    let len = slice.len();\n" <>
  "    if len == 0 { return PursString::EMPTY; }\n" <>
  "    if len <= PURS_STR_INLINE_CAP {\n" <>
  "        let mut buf = [0u8; 15];\n" <>
  "        let mut all_ascii = true;\n" <>
  "        for i in 0..len {\n" <>
  "            if let Value::Int(n) = slice[i] {\n" <>
  "                if (n as u64) < 0x80 { buf[i] = n as u8; continue; }\n" <>
  "            }\n" <>
  "            all_ascii = false;\n" <>
  "            break;\n" <>
  "        }\n" <>
  "        if all_ascii { return PursString::from_ascii_bytes(&buf[..len]); }\n" <>
  "    }\n" <>
  "    let mut out: Vec<u8> = Vec::with_capacity(len.min(4096) * 6);\n" <>
  "    for chunk in slice.chunks(1024) {\n" <>
  "        out.reserve(chunk.len() * 6);\n" <>
  "        unsafe {\n" <>
  "            let base = out.as_mut_ptr().add(out.len());\n" <>
  "            let mut dst = base;\n" <>
  "            for point in chunk {\n" <>
  "                purust_write_code_point_unchecked(&mut dst, point.unwrap_int());\n" <>
  "            }\n" <>
  "            out.set_len(out.len() + dst.offset_from(base) as usize);\n" <>
  "        }\n" <>
  "    }\n" <>
  "    PursString::from_std_string(unsafe { String::from_utf8_unchecked(out) })\n" <>
  "}\n\n" <>
  "#[cold]\n#[inline(never)]\n" <>
  "fn purust_from_code_point_iter_slow(arr: &Value) -> PursString {\n" <>
  "    let len = arr.array_len();\n" <>
  "    if len == 0 { return PursString::EMPTY; }\n" <>
  "    let mut out: Vec<u8> = Vec::with_capacity(len.min(4096) * 6);\n" <>
  "    for item in arr.array_iter() {\n" <>
  "        out.reserve(6);\n" <>
  "        unsafe {\n" <>
  "            let base = out.as_mut_ptr().add(out.len());\n" <>
  "            let mut dst = base;\n" <>
  "            purust_write_code_point_unchecked(&mut dst, item.unwrap_int());\n" <>
  "            out.set_len(out.len() + dst.offset_from(base) as usize);\n" <>
  "        }\n" <>
  "    }\n" <>
  "    PursString::from_std_string(unsafe { String::from_utf8_unchecked(out) })\n" <>
  "}\n\n" <>
  "#[inline]\n" <>
  "pub fn purust_from_code_point_array(arr: &Value) -> PursString {\n" <>
  "    match IntItemsRef::from(arr) {\n" <>
  "        IntItemsRef::Bytes(b) => purust_from_code_point_u8_slice(b.as_slice()),\n" <>
  "        IntItemsRef::Ints32(ints) => purust_from_code_point_i32_slice(ints.as_slice()),\n" <>
  "        IntItemsRef::Ints(ints) => purust_from_code_point_i64_slice(ints.as_slice()),\n" <>
  "        IntItemsRef::Boxed(slice) => purust_from_code_point_boxed_slice(slice),\n" <>
  "        _ => purust_from_code_point_iter_slow(arr),\n" <>
  "    }\n" <>
  "}\n\n" <>
  "#[inline]\n" <>
  "pub fn purust_from_code_point_array_slice(arr: &Value, start: i64, end: i64) -> PursString {\n" <>
  "    let len = arr.array_len() as i64;\n" <>
  "    let s = if start < 0 { (len + start).max(0) } else { start.min(len) } as usize;\n" <>
  "    let e = (if end < 0 { (len + end).max(0) } else { end.min(len) } as usize).max(s);\n" <>
  "    if s >= e { return PursString::EMPTY; }\n" <>
  "    match IntItemsRef::from(arr) {\n" <>
  "        IntItemsRef::Bytes(b) => purust_from_code_point_u8_slice(&b[s..e]),\n" <>
  "        IntItemsRef::Ints32(ints) => purust_from_code_point_i32_slice(&ints[s..e]),\n" <>
  "        IntItemsRef::Ints(ints) => purust_from_code_point_i64_slice(&ints[s..e]),\n" <>
  "        IntItemsRef::Boxed(slice) => purust_from_code_point_boxed_slice(&slice[s..e]),\n" <>
  "        _ => {\n" <>
  "            let sub = purust_array_slice(s as i64, e as i64, arr);\n" <>
  "            purust_from_code_point_array(&sub)\n" <>
  "        }\n" <>
  "    }\n" <>
  "}\n\n" <>
  "pub struct PurustCpBuilder {\n" <>
  "    stack: std::mem::MaybeUninit<[u8; 256]>,\n" <>
  "    len: usize,\n" <>
  "    heap: Option<Vec<u8>>,\n" <>
  "    ascii: bool,\n" <>
  "}\n\n" <>
  "impl PurustCpBuilder {\n" <>
  "    #[inline(always)]\n" <>
  "    pub fn new() -> Self {\n" <>
  "        Self { stack: std::mem::MaybeUninit::uninit(), len: 0, heap: None, ascii: true }\n" <>
  "    }\n" <>
  "    #[inline(always)]\n" <>
  "    pub fn push(&mut self, cp: i64) {\n" <>
  "        if (cp as u64) < 0x80 {\n" <>
  "            if let Some(ref mut v) = self.heap {\n" <>
  "                v.push(cp as u8);\n" <>
  "                return;\n" <>
  "            }\n" <>
  "            if self.len < 256 {\n" <>
  "                unsafe { *self.stack.as_mut_ptr().cast::<u8>().add(self.len) = cp as u8; }\n" <>
  "                self.len += 1;\n" <>
  "                return;\n" <>
  "            }\n" <>
  "        }\n" <>
  "        self.push_slow(cp);\n" <>
  "    }\n" <>
  "    #[cold]\n" <>
  "    #[inline(never)]\n" <>
  "    fn push_slow(&mut self, cp: i64) {\n" <>
  "        if self.heap.is_none() && self.len + 6 <= 256 {\n" <>
  "            unsafe {\n" <>
  "                let base = self.stack.as_mut_ptr().cast::<u8>().add(self.len);\n" <>
  "                let mut dst = base;\n" <>
  "                purust_write_code_point_unchecked(&mut dst, cp);\n" <>
  "                self.len += dst.offset_from(base) as usize;\n" <>
  "            }\n" <>
  "            if (cp as u64) >= 0x80 { self.ascii = false; }\n" <>
  "            return;\n" <>
  "        }\n" <>
  "        if self.heap.is_none() {\n" <>
  "            let mut v = Vec::with_capacity((self.len + 128).max(512));\n" <>
  "            let s = unsafe { std::slice::from_raw_parts(self.stack.as_ptr().cast::<u8>(), self.len) };\n" <>
  "            v.extend_from_slice(s);\n" <>
  "            self.heap = Some(v);\n" <>
  "        }\n" <>
  "        let v = self.heap.as_mut().unwrap();\n" <>
  "        if (cp as u64) < 0x80 {\n" <>
  "            v.push(cp as u8);\n" <>
  "            return;\n" <>
  "        }\n" <>
  "        self.ascii = false;\n" <>
  "        v.reserve(6);\n" <>
  "        unsafe {\n" <>
  "            let base = v.as_mut_ptr().add(v.len());\n" <>
  "            let mut dst = base;\n" <>
  "            purust_write_code_point_unchecked(&mut dst, cp);\n" <>
  "            v.set_len(v.len() + dst.offset_from(base) as usize);\n" <>
  "        }\n" <>
  "    }\n" <>
  "    #[inline]\n" <>
  "    pub fn finish(&mut self) -> PursString {\n" <>
  "        let ascii = self.ascii;\n" <>
  "        self.ascii = true;\n" <>
  "        if let Some(v) = self.heap.take() {\n" <>
  "            self.len = 0;\n" <>
  "            if v.is_empty() { return PursString::EMPTY; }\n" <>
  "            let s = unsafe { String::from_utf8_unchecked(v) };\n" <>
  "            return if ascii { PursString::from_ascii_owned(s) } else { PursString::from_std_string(s) };\n" <>
  "        }\n" <>
  "        let len = self.len;\n" <>
  "        self.len = 0;\n" <>
  "        if len == 0 { return PursString::EMPTY; }\n" <>
  "        let bytes = unsafe { std::slice::from_raw_parts(self.stack.as_ptr().cast::<u8>(), len) };\n" <>
  "        if len <= PURS_STR_INLINE_CAP {\n" <>
  "            return PursString::from_inline_bytes(bytes, ascii);\n" <>
  "        }\n" <>
  "        let s = unsafe { String::from_utf8_unchecked(bytes.to_vec()) };\n" <>
  "        if ascii { PursString::from_ascii_owned(s) } else { PursString::from_std_string(s) }\n" <>
  "    }\n" <>
  "    #[inline]\n" <>
  "    pub fn finish_into(&mut self, out: &mut String) {\n" <>
  "        self.ascii = true;\n" <>
  "        if let Some(v) = self.heap.take() {\n" <>
  "            self.len = 0;\n" <>
  "            if !v.is_empty() {\n" <>
  "                out.push_str(unsafe { std::str::from_utf8_unchecked(&v) });\n" <>
  "            }\n" <>
  "            return;\n" <>
  "        }\n" <>
  "        let len = self.len;\n" <>
  "        self.len = 0;\n" <>
  "        if len > 0 {\n" <>
  "            let bytes = unsafe { std::slice::from_raw_parts(self.stack.as_ptr().cast::<u8>(), len) };\n" <>
  "            out.push_str(unsafe { std::str::from_utf8_unchecked(bytes) });\n" <>
  "        }\n" <>
  "    }\n" <>
  "}\n\n" <>
  "#[inline]\n" <>
  "pub fn purust_from_code_point_array_into(out: &mut String, arr: &Value) {\n" <>
  "    match IntItemsRef::from(arr) {\n" <>
  "        IntItemsRef::Bytes(b) => purust_from_code_point_u8_into(out, b.as_slice()),\n" <>
  "        IntItemsRef::Ints32(ints) => {\n" <>
  "            let slice = ints.as_slice();\n" <>
  "            if slice.is_empty() { return; }\n" <>
  "            let mut acc = 0u32;\n" <>
  "            for &x in slice { acc |= x as u32; }\n" <>
  "            let vec = unsafe { out.as_mut_vec() };\n" <>
  "            if acc < 0x80 {\n" <>
  "                vec.reserve(slice.len());\n" <>
  "                vec.extend(slice.iter().map(|&x| x as u8));\n" <>
  "                return;\n" <>
  "            }\n" <>
  "            for chunk in slice.chunks(1024) {\n" <>
  "                vec.reserve(chunk.len() * 6);\n" <>
  "                unsafe {\n" <>
  "                    let base = vec.as_mut_ptr().add(vec.len());\n" <>
  "                    let mut dst = base;\n" <>
  "                    for &point in chunk { purust_write_code_point_unchecked(&mut dst, point as i64); }\n" <>
  "                    vec.set_len(vec.len() + dst.offset_from(base) as usize);\n" <>
  "                }\n" <>
  "            }\n" <>
  "        }\n" <>
  "        IntItemsRef::Ints(ints) => {\n" <>
  "            let slice = ints.as_slice();\n" <>
  "            if slice.is_empty() { return; }\n" <>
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
  "            let ps = purust_from_code_point_array(arr);\n" <>
  "            out.push_str(ps.as_str());\n" <>
  "        }\n" <>
  "    }\n" <>
  "}\n\n" <>
  "#[cold]\n#[inline(never)]\n" <>
  "fn purust_str_to_code_point_array_slow(bytes: &[u8]) -> Value {\n" <>
  "    let len = bytes.len();\n" <>
  "    let mut out: Vec<i32> = Vec::with_capacity(len);\n" <>
  "    let mut pos = 0usize;\n" <>
  "    while pos < len {\n" <>
  "        while pos + 8 <= len {\n" <>
  "            let chunk = u64::from_ne_bytes(unsafe { *(bytes.as_ptr().add(pos) as *const [u8; 8]) });\n" <>
  "            if (chunk & 0x8080_8080_8080_8080) != 0 { break; }\n" <>
  "            unsafe {\n" <>
  "                let dst = out.as_mut_ptr().add(out.len());\n" <>
  "                let src = bytes.as_ptr().add(pos);\n" <>
  "                for k in 0..8 {\n" <>
  "                    *dst.add(k) = *src.add(k) as i32;\n" <>
  "                }\n" <>
  "                out.set_len(out.len() + 8);\n" <>
  "            }\n" <>
  "            pos += 8;\n" <>
  "        }\n" <>
  "        if pos >= len { break; }\n" <>
  "        let b = unsafe { *bytes.get_unchecked(pos) };\n" <>
  "        if b < 0x80 {\n" <>
  "            out.push(b as i32);\n" <>
  "            pos += 1;\n" <>
  "        } else if let Some(cp) = purust_decode_code_point_bytes(bytes, &mut pos) {\n" <>
  "            out.push(cp as i32);\n" <>
  "        } else {\n" <>
  "            break;\n" <>
  "        }\n" <>
  "    }\n" <>
  "    mk_int32_array(out)\n" <>
  "}\n\n" <>
  "#[inline]\n" <>
  "pub fn purust_str_to_code_point_array(s: &str, is_ascii: bool) -> Value {\n" <>
  "    let bytes = s.as_bytes();\n" <>
  "    if bytes.is_empty() { return Value::EmptyArray; }\n" <>
  "    if is_ascii {\n" <>
  "        return mk_byte_array(bytes.to_vec());\n" <>
  "    }\n" <>
  "    purust_str_to_code_point_array_slow(bytes)\n" <>
  "}\n\n" <>
  "#[inline]\n" <>
  "pub fn purust_to_code_point_array(s: &PursString) -> Value {\n" <>
  "    purust_str_to_code_point_array(s.as_str(), s.is_ascii_fast())\n" <>
  "}\n\n" <>
  "#[cold]\n#[inline(never)]\n" <>
  "fn purust_str_join_with_slice_slow(sep: &str, items: &[Value]) -> PursString {\n" <>
  "    let strings: Vec<String> = items.iter().map(|it| it.unwrap_string()).collect();\n" <>
  "    PursString::from_std_string(strings.join(sep))\n" <>
  "}\n\n" <>
  "#[inline]\n" <>
  "fn purust_str_join_with_slice(sep: &str, sep_ascii: bool, items: &[Value]) -> PursString {\n" <>
  "    let n = items.len();\n" <>
  "    if n == 0 { return PursString::EMPTY; }\n" <>
  "    if n == 1 {\n" <>
  "        return match items[0].resolve() {\n" <>
  "            Value::SharedString(ps) => ps.clone(),\n" <>
  "            Value::String(s) => PursString::from_str_slice(s.as_str()),\n" <>
  "            _ => PursString::from_std_string(items[0].unwrap_string()),\n" <>
  "        };\n" <>
  "    }\n" <>
  "    let mut total = sep.len().saturating_mul(n - 1);\n" <>
  "    let mut all_ascii = sep_ascii;\n" <>
  "    for item in items {\n" <>
  "        match item {\n" <>
  "            Value::SharedString(ps) => {\n" <>
  "                total += ps.len();\n" <>
  "                if all_ascii && !ps.is_ascii_fast() { all_ascii = false; }\n" <>
  "            }\n" <>
  "            Value::String(s) => {\n" <>
  "                total += s.len();\n" <>
  "                if all_ascii && !s.is_ascii() { all_ascii = false; }\n" <>
  "            }\n" <>
  "            _ => return purust_str_join_with_slice_slow(sep, items),\n" <>
  "        }\n" <>
  "    }\n" <>
  "    if total == 0 { return PursString::EMPTY; }\n" <>
  "    if total <= PURS_STR_INLINE_CAP {\n" <>
  "        let mut buf = [0u8; 15];\n" <>
  "        let mut pos = 0usize;\n" <>
  "        let sep_b = sep.as_bytes();\n" <>
  "        for (i, item) in items.iter().enumerate() {\n" <>
  "            if i > 0 && !sep_b.is_empty() {\n" <>
  "                buf[pos..pos + sep_b.len()].copy_from_slice(sep_b);\n" <>
  "                pos += sep_b.len();\n" <>
  "            }\n" <>
  "            let sb = match item {\n" <>
  "                Value::SharedString(ps) => ps.as_str().as_bytes(),\n" <>
  "                Value::String(s) => s.as_bytes(),\n" <>
  "                _ => unreachable!(),\n" <>
  "            };\n" <>
  "            if !sb.is_empty() {\n" <>
  "                buf[pos..pos + sb.len()].copy_from_slice(sb);\n" <>
  "                pos += sb.len();\n" <>
  "            }\n" <>
  "        }\n" <>
  "        return PursString::from_inline_bytes(&buf[..pos], all_ascii);\n" <>
  "    }\n" <>
  "    let mut out = String::with_capacity(total);\n" <>
  "    for (i, item) in items.iter().enumerate() {\n" <>
  "        if i > 0 && !sep.is_empty() { out.push_str(sep); }\n" <>
  "        match item {\n" <>
  "            Value::SharedString(ps) => out.push_str(ps.as_str()),\n" <>
  "            Value::String(s) => out.push_str(s.as_str()),\n" <>
  "            _ => unreachable!(),\n" <>
  "        }\n" <>
  "    }\n" <>
  "    if all_ascii { PursString::from_ascii_owned(out) } else { PursString::from_std_string(out) }\n" <>
  "}\n\n" <>
  "#[cold]\n#[inline(never)]\n" <>
  "fn purust_str_join_with_slow(sep: &str, sep_ascii: bool, arr: &Value) -> PursString {\n" <>
  "    match arr.resolve() {\n" <>
  "        Value::EmptyArray => PursString::EMPTY,\n" <>
  "        Value::Array(items) => purust_str_join_with_slice(sep, sep_ascii, items.as_slice()),\n" <>
  "        _ => {\n" <>
  "            let strings: Vec<String> = arr.array_iter().map(|it| it.unwrap_string()).collect();\n" <>
  "            PursString::from_std_string(strings.join(sep))\n" <>
  "        }\n" <>
  "    }\n" <>
  "}\n\n" <>
  "#[inline]\n" <>
  "pub fn purust_str_join_with_ascii(sep: &str, sep_ascii: bool, arr: &Value) -> PursString {\n" <>
  "    match arr {\n" <>
  "        Value::EmptyArray => PursString::EMPTY,\n" <>
  "        Value::Array(items) => purust_str_join_with_slice(sep, sep_ascii, items.as_slice()),\n" <>
  "        _ => purust_str_join_with_slow(sep, sep_ascii, arr),\n" <>
  "    }\n" <>
  "}\n\n" <>
  "#[inline]\n" <>
  "pub fn purust_str_join_with(sep: &str, arr: &Value) -> PursString {\n" <>
  "    purust_str_join_with_ascii(sep, sep.is_ascii(), arr)\n" <>
  "}\n\n" <>
  "#[inline]\n" <>
  "pub fn purust_str_join_with_into(out: &mut String, sep: &str, arr: &Value) {\n" <>
  "    match arr.resolve() {\n" <>
  "        Value::EmptyArray => {}\n" <>
  "        Value::Array(items) => {\n" <>
  "            if items.is_empty() { return; }\n" <>
  "            let mut total = sep.len().saturating_mul(items.len() - 1);\n" <>
  "            let mut all_direct = true;\n" <>
  "            for item in items.iter() {\n" <>
  "                if let Some(s) = item.as_str() { total += s.len(); } else { all_direct = false; break; }\n" <>
  "            }\n" <>
  "            if all_direct {\n" <>
  "                out.reserve(total);\n" <>
  "                for (i, item) in items.iter().enumerate() {\n" <>
  "                    if i > 0 && !sep.is_empty() { out.push_str(sep); }\n" <>
  "                    if let Some(s) = item.as_str() { out.push_str(s); }\n" <>
  "                }\n" <>
  "            } else {\n" <>
  "                for (i, item) in items.iter().enumerate() {\n" <>
  "                    if i > 0 && !sep.is_empty() { out.push_str(sep); }\n" <>
  "                    out.push_str(item.unwrap_string_ref());\n" <>
  "                }\n" <>
  "            }\n" <>
  "        }\n" <>
  "        _ => {\n" <>
  "            for (i, item) in arr.array_iter().enumerate() {\n" <>
  "                if i > 0 && !sep.is_empty() { out.push_str(sep); }\n" <>
  "                out.push_str(item.unwrap_string_ref());\n" <>
  "            }\n" <>
  "        }\n" <>
  "    }\n" <>
  "}\n\n"
