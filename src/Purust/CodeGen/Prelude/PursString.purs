-- | 16-byte immutable PureScript String runtime (SSO <= 15B, zero-alloc &'static str, O(1) sliceable PerceusPtr<PursStrBuf>, COW append).
module Purust.CodeGen.Prelude.PursString
  ( pursStringRuntimeSource
  ) where

import Prelude
import Purust.CodeGen.Prelude.PursStringTraits (pursStringTraitsSource)

pursStringRuntimeSource :: String
pursStringRuntimeSource =
  "#[inline]\n" <>
  "pub fn str_is_unshifted_utf8(s: &str) -> bool {\n" <>
  "    let bytes = s.as_bytes();\n" <>
  "    let mut chunks = bytes.chunks_exact(16);\n" <>
  "    for chunk in &mut chunks {\n" <>
  "        let mut high = false;\n" <>
  "        for &b in chunk { high |= b >= 0xee; }\n" <>
  "        if high { return false; }\n" <>
  "    }\n" <>
  "    chunks.remainder().iter().all(|&b| b < 0xee)\n" <>
  "}\n" <>
  "#[inline]\n" <>
  "fn purs_str_byte_offset(s: &str, index: usize) -> usize {\n" <>
  "    let bytes = s.as_bytes();\n" <>
  "    if index >= bytes.len() { return bytes.len(); }\n" <>
  "    if bytes[..index].is_ascii() { return index; }\n" <>
  "    s.char_indices().nth(index).map_or(s.len(), |(off, _)| off)\n" <>
  "}\n" <>
  "pub struct PursStrBuf {\n" <>
  "    pub data: String,\n" <>
  "    flags: std::sync::atomic::AtomicU8,\n" <>
  "    cu_len_total: std::sync::atomic::AtomicUsize,\n" <>
  "    cu_index: std::sync::OnceLock<Box<[u32]>>,\n" <>
  "}\n" <>
  "impl PursStrBuf {\n" <>
  "    #[inline(always)]\n" <>
  "    pub fn from_string(data: String) -> Self {\n" <>
  "        Self { data, flags: std::sync::atomic::AtomicU8::new(0), cu_len_total: std::sync::atomic::AtomicUsize::new(usize::MAX), cu_index: std::sync::OnceLock::new() }\n" <>
  "    }\n" <>
  "    #[inline(always)]\n" <>
  "    pub fn flags(&self) -> u8 {\n" <>
  "        let f = self.flags.load(std::sync::atomic::Ordering::Relaxed);\n" <>
  "        if f != 0 { return f; }\n" <>
  "        self.compute_flags()\n" <>
  "    }\n" <>
  "    #[cold]\n" <>
  "    #[inline(never)]\n" <>
  "    fn compute_flags(&self) -> u8 {\n" <>
  "        let bytes = self.data.as_bytes();\n" <>
  "        let mut max_b = 0u8;\n" <>
  "        let mut chunks = bytes.chunks_exact(16);\n" <>
  "        for chunk in &mut chunks {\n" <>
  "            let mut m = 0u8;\n" <>
  "            for &b in chunk { if b > m { m = b; } }\n" <>
  "            if m > max_b { max_b = m; }\n" <>
  "        }\n" <>
  "        for &b in chunks.remainder() { if b > max_b { max_b = b; } }\n" <>
  "        let f = if max_b < 0x80 { 1 } else if max_b < 0xee { 2 } else { 3 };\n" <>
  "        self.flags.store(f, std::sync::atomic::Ordering::Relaxed);\n" <>
  "        f\n" <>
  "    }\n" <>
  "    #[inline]\n" <>
  "    fn cont_index(&self) -> &[u32] {\n" <>
  "        self.cu_index.get_or_init(|| Self::build_cont_index(self.data.as_bytes()))\n" <>
  "    }\n" <>
  "    #[cold]\n" <>
  "    #[inline(never)]\n" <>
  "    fn build_cont_index(bytes: &[u8]) -> Box<[u32]> {\n" <>
  "        let n = bytes.len();\n" <>
  "        let num_blocks = (n + 63) >> 6;\n" <>
  "        let mut table = Vec::with_capacity(num_blocks + 1);\n" <>
  "        table.push(0u32);\n" <>
  "        let mut total = 0u32;\n" <>
  "        let mut pos = 0usize;\n" <>
  "        while pos < n {\n" <>
  "            let end = (pos + 64).min(n);\n" <>
  "            let mut c = 0u32;\n" <>
  "            for &b in &bytes[pos..end] { c += ((b as i8) < -64) as u32; }\n" <>
  "            total += c;\n" <>
  "            table.push(total);\n" <>
  "            pos = end;\n" <>
  "        }\n" <>
  "        table.into_boxed_slice()\n" <>
  "    }\n" <>
  "    #[inline]\n" <>
  "    fn cont_before(&self, pos: usize) -> usize {\n" <>
  "        let table = self.cont_index();\n" <>
  "        let b = pos >> 6;\n" <>
  "        let base = table[b];\n" <>
  "        if b + 1 < table.len() && table[b + 1] == base { return base as usize; }\n" <>
  "        let rem_start = b << 6;\n" <>
  "        let mut c = 0usize;\n" <>
  "        for &byte in unsafe { self.data.as_bytes().get_unchecked(rem_start..pos) } {\n" <>
  "            c += ((byte as i8) < -64) as usize;\n" <>
  "        }\n" <>
  "        base as usize + c\n" <>
  "    }\n" <>
    "    #[inline]\n" <>
  "    pub fn cu_len_range(&self, start: usize, end: usize) -> i64 {\n" <>
  "        let byte_len = end - start;\n" <>
  "        if byte_len < 128 { return str_cu_length(unsafe { self.data.get_unchecked(start..end) }); }\n" <>
  "        if start == 0 && end == self.data.len() {\n" <>
  "            let cached = self.cu_len_total.load(std::sync::atomic::Ordering::Relaxed);\n" <>
  "            if cached != usize::MAX { return cached as i64; }\n" <>
  "            let cu = if let Some(table) = self.cu_index.get() { byte_len - table[table.len() - 1] as usize } else { str_cu_length(&self.data) as usize };\n" <>
  "            self.cu_len_total.store(cu, std::sync::atomic::Ordering::Relaxed);\n" <>
  "            return cu as i64;\n" <>
  "        }\n" <>
  "        (byte_len - (self.cont_before(end) - self.cont_before(start))) as i64\n" <>
  "    }\n" <>
  "    #[inline]\n" <>
  "    pub fn is_range_ascii(&self, start: usize, end: usize) -> bool {\n" <>
  "        if end - start < 128 { return unsafe { self.data.as_bytes().get_unchecked(start..end) }.is_ascii(); }\n" <>
  "        self.cont_before(end) == self.cont_before(start)\n" <>
  "    }\n" <>
  "    #[inline]\n" <>
  "    pub fn byte_offset_in_range(&self, start: usize, end: usize, n: usize) -> usize {\n" <>
  "        let len = end - start;\n" <>
  "        if n == 0 { return 0; }\n" <>
  "        if n >= len { return len; }\n" <>
  "        let bytes = self.data.as_bytes();\n" <>
  "        if n <= 64 && unsafe { bytes.get_unchecked(start..start + n) }.is_ascii() { return n; }\n" <>
  "        if len < 128 { return purs_str_byte_offset(unsafe { self.data.get_unchecked(start..end) }, n); }\n" <>
  "        let start_cu = start - self.cont_before(start);\n" <>
  "        let end_cu = end - self.cont_before(end);\n" <>
  "        if end_cu - start_cu == len { return n; }\n" <>
  "        let target_cu = start_cu.saturating_add(n);\n" <>
  "        if target_cu >= end_cu { return len; }\n" <>
  "        let table = self.cont_index();\n" <>
  "        let data_len = bytes.len();\n" <>
  "        let mut lo = start >> 6;\n" <>
  "        let mut hi = ((end + 63) >> 6).min(table.len() - 1);\n" <>
  "        while lo < hi {\n" <>
  "            let mid = lo + ((hi - lo + 1) >> 1);\n" <>
  "            let b_pos = (mid << 6).min(data_len);\n" <>
  "            let b_cu = b_pos - table[mid] as usize;\n" <>
  "            if b_cu <= target_cu { lo = mid; } else { hi = mid - 1; }\n" <>
  "        }\n" <>
  "        let mut pos = (lo << 6).max(start);\n" <>
  "        let cu = if pos == start {\n" <>
  "            start_cu\n" <>
  "        } else {\n" <>
  "            let p_cu = pos - table[lo] as usize;\n" <>
  "            while pos < end && (bytes[pos] as i8) < -64 { pos += 1; }\n" <>
  "            p_cu\n" <>
  "        };\n" <>
  "        let rem = target_cu - cu;\n" <>
  "        if rem == 0 { return pos - start; }\n" <>
  "        (pos - start) + purs_str_byte_offset(unsafe { self.data.get_unchecked(pos..end) }, rem)\n" <>
  "    }\n" <>
  "}\n" <>
  "const PURS_STR_INLINE_CAP: usize = 15;\n" <>
  "const PURS_STR_MAX_SLICE_LEN: usize = 0x3FFF_FFFF;\n" <>
  "const PURS_STR_MAX_STATIC_LEN: usize = 0x1FFF_FFFF;\n" <>
  "#[repr(C, align(8))]\n" <>
  "pub struct PursString {\n" <>
  "    raw: [u8; 16],\n" <>
  "    _marker: std::marker::PhantomData<perceus_ptr::PerceusPtr<PursStrBuf>>,\n" <>
  "}\n" <>
  "#[cfg(target_pointer_width = \"64\")]\n" <>
  "const _: () = assert!(std::mem::size_of::<PursString>() == 16);\n" <>
  "impl PursString {\n" <>
  "    pub const EMPTY: Self = Self {\n" <>
  "        raw: [0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0x40],\n" <>
  "        _marker: std::marker::PhantomData,\n" <>
  "    };\n" <>
  "    #[inline(always)]\n" <>
  "    pub const fn new() -> Self { Self::EMPTY }\n" <>
  "    #[inline(always)]\n" <>
  "    fn is_inline(&self) -> bool { (self.raw[15] & 0x80) == 0 }\n" <>
  "    #[inline(always)]\n" <>
  "    fn is_shared_slice(&self) -> bool { (self.raw[15] & 0xC0) == 0x80 }\n" <>
  "    #[inline(always)]\n" <>
  "    #[inline(always)] fn is_static(&self) -> bool { (self.raw[15] & 0xE0) == 0xC0 }\n" <>
  "    #[inline(always)] fn is_large(&self) -> bool { self.raw[15] == 0xE0 }\n" <>
  "    #[inline(always)] pub fn needs_drop(&self) -> bool { self.is_shared_slice() || self.is_large() }\n" <>
  "    #[cold] #[inline(never)] fn slice_bytes_owned_shared(&self, new_start: usize, len: usize) -> Self {\n" <>
  "        Self::from_std_string(unsafe { self.buf_ref().data.get_unchecked(new_start..new_start + len) }.to_owned())\n" <>
  "    }\n" <>
  "    #[cold] #[inline(never)] fn slice_bytes_fallback(&self, start: usize, end: usize) -> Self {\n" <>
  "        Self::from_str_slice(&self.as_str()[start..end])\n" <>
  "    }\n" <>
  "    #[inline] pub fn slice_bytes(&self, start: usize, end: usize) -> Self {\n" <>
  "        let len = end.saturating_sub(start);\n" <>
  "        if len == 0 { return Self::EMPTY; }\n" <>
  "        if len <= PURS_STR_INLINE_CAP {\n" <>
  "            if self.is_shared_slice() {\n" <>
  "                let buf = unsafe { self.buf_ref() };\n" <>
  "                let base_start = self.start_raw() as usize + start;\n" <>
  "                let slice = unsafe { buf.data.as_bytes().get_unchecked(base_start..base_start + len) };\n" <>
  "                return Self::from_inline_bytes(slice, buf.flags.load(std::sync::atomic::Ordering::Relaxed) == 1 || slice.is_ascii());\n" <>
  "            }\n" <>
  "            let slice = unsafe { self.as_str().as_bytes().get_unchecked(start..end) };\n" <>
  "            return Self::from_inline_bytes(slice, (self.is_inline() && (self.raw[15] & 0x40) != 0) || slice.is_ascii());\n" <>
  "        }\n" <>
  "        if self.is_shared_slice() {\n" <>
  "            let new_start = self.start_raw() as usize + start;\n" <>
  "            let cap_len = unsafe { self.buf_ref().data.len() };\n" <>
  "            if len <= 64 && cap_len >= 4096 && len.saturating_mul(64) < cap_len { return self.slice_bytes_owned_shared(new_start, len); }\n" <>
  "            let ptr = self.ptr_raw() as *mut u8;\n" <>
  "            unsafe { perceus_ptr::inc_raw_u32(ptr); }\n" <>
  "            let mut raw = [0u8; 16];\n" <>
  "            raw[0..8].copy_from_slice(&(ptr as usize as u64).to_le_bytes());\n" <>
  "            raw[8..12].copy_from_slice(&(new_start as u32).to_le_bytes());\n" <>
  "            raw[12..16].copy_from_slice(&((len as u32) | 0x8000_0000).to_le_bytes());\n" <>
  "            return Self { raw, _marker: std::marker::PhantomData };\n" <>
  "        }\n" <>
  "        if self.is_static() {\n" <>
  "            let new_ptr = unsafe { (self.ptr_raw() as *const u8).add(start) } as usize;\n" <>
  "            let mut raw = [0u8; 16];\n" <>
  "            raw[0..8].copy_from_slice(&(new_ptr as u64).to_le_bytes());\n" <>
  "            raw[8] = self.raw[8];\n" <>
  "            raw[12..16].copy_from_slice(&((len as u32) | 0xC000_0000).to_le_bytes());\n" <>
  "            return Self { raw, _marker: std::marker::PhantomData };\n" <>
  "        }\n" <>
  "        self.slice_bytes_fallback(start, end)\n" <>
  "    }\n" <>
  "    #[inline(always)] fn ptr_raw(&self) -> usize {\n" <>
  "        u64::from_le_bytes([self.raw[0], self.raw[1], self.raw[2], self.raw[3], self.raw[4], self.raw[5], self.raw[6], self.raw[7]]) as usize\n" <>
  "    }\n" <>
  "    #[inline(always)] fn start_raw(&self) -> u32 { u32::from_le_bytes([self.raw[8], self.raw[9], self.raw[10], self.raw[11]]) }\n" <>
  "    #[inline(always)] fn len_word(&self) -> u32 { u32::from_le_bytes([self.raw[12], self.raw[13], self.raw[14], self.raw[15]]) }\n" <>
  "    #[inline(always)] unsafe fn buf_ref(&self) -> &PursStrBuf { perceus_ptr::PerceusPtr::<PursStrBuf>::ref_from_raw(self.ptr_raw() as *mut u8) }\n" <>
  "    #[inline(always)]\n" <>
  "    fn from_inline_bytes(bytes: &[u8], ascii: bool) -> Self {\n" <>
  "        let mut raw = [0u8; 16];\n" <>
  "        unsafe { std::ptr::copy_nonoverlapping(bytes.as_ptr(), raw.as_mut_ptr(), bytes.len()); }\n" <>
  "        raw[15] = (bytes.len() as u8) | if ascii { 0x40 } else { 0 };\n" <>
  "        Self { raw, _marker: std::marker::PhantomData }\n" <>
  "    }\n" <>
  "    #[inline(always)]\n" <>
  "    fn from_rc_slice(buf: perceus_ptr::PerceusPtr<PursStrBuf>, start: u32, len: u32) -> Self {\n" <>
  "        let (p, st, ln) = ((buf.into_raw() as usize as u64).to_le_bytes(), start.to_le_bytes(), (len | 0x8000_0000).to_le_bytes());\n" <>
  "        Self { raw: [p[0], p[1], p[2], p[3], p[4], p[5], p[6], p[7], st[0], st[1], st[2], st[3], ln[0], ln[1], ln[2], ln[3]], _marker: std::marker::PhantomData }\n" <>
  "    }\n" <>
  "    #[inline(always)]\n" <>
  "    fn from_rc_large(buf: perceus_ptr::PerceusPtr<PursStrBuf>) -> Self {\n" <>
  "        let p = (buf.into_raw() as usize as u64).to_le_bytes();\n" <>
  "        Self { raw: [p[0], p[1], p[2], p[3], p[4], p[5], p[6], p[7], 0, 0, 0, 0, 0, 0, 0, 0xE0], _marker: std::marker::PhantomData }\n" <>
  "    }\n" <>
  "    #[inline(always)]\n" <>
  "    pub const fn from_static_inline_ascii(s: &'static str) -> Self {\n" <>
  "        let (bytes, mut raw, mut i) = (s.as_bytes(), [0u8; 16], 0);\n" <>
  "        while i < bytes.len() { raw[i] = bytes[i]; i += 1; }\n" <>
  "        raw[15] = (bytes.len() as u8) | 0x40;\n" <>
  "        Self { raw, _marker: std::marker::PhantomData }\n" <>
  "    }\n" <>
  "    #[inline(always)]\n" <>
  "    pub fn from_static_ref_ascii(s: &'static str) -> Self {\n" <>
  "        let (bytes, p, ln) = (s.as_bytes(), (s.as_ptr() as usize as u64).to_le_bytes(), ((s.len() as u32) | 0xC000_0000).to_le_bytes());\n" <>
  "        let _ = bytes;\n" <>
  "        Self { raw: [p[0], p[1], p[2], p[3], p[4], p[5], p[6], p[7], 1, 0, 0, 0, ln[0], ln[1], ln[2], ln[3]], _marker: std::marker::PhantomData }\n" <>
  "    }\n" <>
  "    #[inline]\n" <>
  "    pub fn from_static(s: &'static str) -> Self {\n" <>
  "        let bytes = s.as_bytes();\n" <>
  "        if bytes.len() <= PURS_STR_INLINE_CAP { return Self::from_inline_bytes(bytes, s.is_ascii()); }\n" <>
  "        if bytes.len() <= PURS_STR_MAX_STATIC_LEN {\n" <>
  "            let (p, ln, f) = ((bytes.as_ptr() as usize as u64).to_le_bytes(), ((bytes.len() as u32) | 0xC000_0000).to_le_bytes(), if s.is_ascii() { 1 } else { 0 });\n" <>
  "            return Self { raw: [p[0], p[1], p[2], p[3], p[4], p[5], p[6], p[7], f, 0, 0, 0, ln[0], ln[1], ln[2], ln[3]], _marker: std::marker::PhantomData };\n" <>
  "        }\n" <>
  "        Self::from_std_string(s.to_owned())\n" <>
  "    }\n" <>
  "    #[inline]\n" <>
  "    pub fn from_str_slice(s: &str) -> Self {\n" <>
  "        let bytes = s.as_bytes();\n" <>
  "        if bytes.len() <= PURS_STR_INLINE_CAP { return Self::from_inline_bytes(bytes, s.is_ascii()); }\n" <>
  "        Self::from_std_string(s.to_owned())\n" <>
  "    }\n" <>
  "    #[inline]\n" <>
  "    pub fn from_ascii_bytes(bytes: &[u8]) -> Self {\n" <>
  "        let len = bytes.len();\n" <>
  "        if len <= PURS_STR_INLINE_CAP { return Self::from_inline_bytes(bytes, true); }\n" <>
  "        let s = unsafe { std::str::from_utf8_unchecked(bytes) }.to_owned();\n" <>
  "        Self::from_ascii_owned(s)\n" <>
  "    }\n" <>
  "    #[inline]\n" <>
  "    pub fn from_ascii_owned(s: String) -> Self {\n" <>
  "        let len = s.len();\n" <>
  "        if len <= PURS_STR_INLINE_CAP { return Self::from_inline_bytes(s.as_bytes(), true); }\n" <>
  "        let buf = perceus_ptr::PerceusPtr::new(PursStrBuf { data: s, flags: std::sync::atomic::AtomicU8::new(1), cu_len_total: std::sync::atomic::AtomicUsize::new(len), cu_index: std::sync::OnceLock::new() });\n" <>
  "        if len <= PURS_STR_MAX_SLICE_LEN {\n" <>
  "            Self::from_rc_slice(buf, 0, len as u32)\n" <>
  "        } else {\n" <>
  "            Self::from_rc_large(buf)\n" <>
  "        }\n" <>
  "    }\n" <>
  "    #[inline]\n" <>
  "    pub fn from_std_string(s: String) -> Self {\n" <>
  "        let len = s.len();\n" <>
  "        if len <= PURS_STR_INLINE_CAP {\n" <>
  "            return Self::from_inline_bytes(s.as_bytes(), s.is_ascii());\n" <>
  "        }\n" <>
  "        let buf = perceus_ptr::PerceusPtr::new(PursStrBuf::from_string(s));\n" <>
  "        if len <= PURS_STR_MAX_SLICE_LEN {\n" <>
  "            Self::from_rc_slice(buf, 0, len as u32)\n" <>
  "        } else {\n" <>
  "            Self::from_rc_large(buf)\n" <>
  "        }\n" <>
  "    }\n" <>
  "    #[inline]\n" <>
  "    pub fn from_utf8_owned(s: String) -> Self {\n" <>
  "        let len = s.len();\n" <>
  "        if len <= PURS_STR_INLINE_CAP {\n" <>
  "            if s.is_ascii() { return Self::from_inline_bytes(s.as_bytes(), true); }\n" <>
  "            if str_is_unshifted_utf8(&s) { return Self::from_inline_bytes(s.as_bytes(), false); }\n" <>
  "            return Self::from_std_string(purust_string_from_utf8(&s));\n" <>
  "        }\n" <>
  "        let flag = if s.is_ascii() { 1u8 } else if str_is_unshifted_utf8(&s) { 2u8 } else { 0u8 };\n" <>
  "        if flag != 0 {\n" <>
  "            let buf = perceus_ptr::PerceusPtr::new(PursStrBuf { data: s, flags: std::sync::atomic::AtomicU8::new(flag), cu_len_total: std::sync::atomic::AtomicUsize::new(if flag == 1 { len } else { usize::MAX }), cu_index: std::sync::OnceLock::new() });\n" <>
  "            return if len <= PURS_STR_MAX_SLICE_LEN { Self::from_rc_slice(buf, 0, len as u32) } else { Self::from_rc_large(buf) };\n" <>
  "        }\n" <>
  "        Self::from_std_string(purust_string_from_utf8(&s))\n" <>
  "    }\n" <>
  "    #[inline] pub fn from_utf8_slice(s: &str) -> Self {\n" <>
  "        if s.len() <= PURS_STR_INLINE_CAP {\n" <>
  "            if s.is_ascii() { return Self::from_inline_bytes(s.as_bytes(), true); }\n" <>
  "            if str_is_unshifted_utf8(s) { return Self::from_inline_bytes(s.as_bytes(), false); }\n" <>
  "            return Self::from_std_string(purust_string_from_utf8(s));\n" <>
  "        }\n" <>
  "        Self::from_utf8_owned(s.to_owned())\n" <>
  "    }\n" <>
  "    #[inline] pub fn from_utf8_cow(c: std::borrow::Cow<'_, str>) -> Self { match c { std::borrow::Cow::Borrowed(s) => Self::from_utf8_slice(s), std::borrow::Cow::Owned(s) => Self::from_utf8_owned(s) } }\n" <>
  "    #[inline] pub fn from_utf16(units: &[u16]) -> Self {\n" <>
  "        let len = units.len(); if len == 0 { return Self::EMPTY; }\n" <>
  "        if len <= PURS_STR_INLINE_CAP { let mut raw = [0u8; 16];\n" <>
  "            for (i, &u) in units.iter().enumerate() { if u >= 0x80 { return Self::from_std_string(purust_string_from_utf16(units)); } raw[i] = u as u8; }\n" <>
  "            raw[15] = (len as u8) | 0x40; return Self { raw, _marker: std::marker::PhantomData }; }\n" <>
  "        let s = purust_string_from_utf16(units); let byte_len = s.len(); let flag = if byte_len == len { 1u8 } else { 0u8 };\n" <>
  "        let buf = perceus_ptr::PerceusPtr::new(PursStrBuf { data: s, flags: std::sync::atomic::AtomicU8::new(flag), cu_len_total: std::sync::atomic::AtomicUsize::new(len), cu_index: std::sync::OnceLock::new() });\n" <>
  "        if byte_len <= PURS_STR_MAX_SLICE_LEN { Self::from_rc_slice(buf, 0, byte_len as u32) } else { Self::from_rc_large(buf) } }\n" <>
  "    #[inline(always)]\n" <>
  "    pub fn from_char(c: char) -> Self {\n" <>
  "        let mut buf = [0u8; 4];\n" <>
  "        let s = c.encode_utf8(&mut buf);\n" <>
  "        Self::from_inline_bytes(s.as_bytes(), c.is_ascii())\n" <>
  "    }\n" <>
  "    #[inline(always)]\n" <>
  "    pub fn as_str(&self) -> &str {\n" <>
  "        if self.is_inline() {\n" <>
  "            let len = (self.raw[15] & 0x0F) as usize;\n" <>
  "            unsafe { std::str::from_utf8_unchecked(self.raw.get_unchecked(..len)) }\n" <>
  "        } else if self.is_shared_slice() {\n" <>
  "            let start = self.start_raw() as usize;\n" <>
  "            let len = (self.len_word() & 0x3FFF_FFFF) as usize;\n" <>
  "            unsafe { self.buf_ref().data.get_unchecked(start..start + len) }\n" <>
  "        } else if self.is_static() {\n" <>
  "            let ptr = self.ptr_raw() as *const u8;\n" <>
  "            let len = (self.len_word() & 0x1FFF_FFFF) as usize;\n" <>
  "            unsafe { std::str::from_utf8_unchecked(std::slice::from_raw_parts(ptr, len)) }\n" <>
  "        } else {\n" <>
  "            unsafe { self.buf_ref().data.as_str() }\n" <>
  "        }\n" <>
  "    }\n" <>
  "    #[inline(always)]\n" <>
  "    pub fn len(&self) -> usize {\n" <>
  "        if self.is_inline() {\n" <>
  "            (self.raw[15] & 0x0F) as usize\n" <>
  "        } else if self.is_shared_slice() {\n" <>
  "            (self.len_word() & 0x3FFF_FFFF) as usize\n" <>
  "        } else if self.is_static() {\n" <>
  "            (self.len_word() & 0x1FFF_FFFF) as usize\n" <>
  "        } else {\n" <>
  "            unsafe { self.buf_ref().data.len() }\n" <>
  "        }\n" <>
  "    }\n" <>
  "    #[inline(always)]\n" <>
  "    pub fn is_empty(&self) -> bool { self.len() == 0 }\n" <>
  "    #[inline]\n" <>
  "    pub fn is_ascii_fast(&self) -> bool {\n" <>
  "        if self.is_inline() {\n" <>
  "            (self.raw[15] & 0x40) != 0\n" <>
  "        } else if self.is_shared_slice() {\n" <>
  "            let buf = unsafe { self.buf_ref() };\n" <>
  "            if buf.flags() == 1 { return true; }\n" <>
  "            let start = self.start_raw() as usize;\n" <>
  "            let len = (self.len_word() & 0x3FFF_FFFF) as usize;\n" <>
  "            buf.is_range_ascii(start, start + len)\n" <>
  "        } else if self.is_large() {\n" <>
  "            unsafe { self.buf_ref().flags() == 1 }\n" <>
  "        } else if self.raw[8] != 0 {\n" <>
  "            true\n" <>
  "        } else {\n" <>
  "            self.as_str().is_ascii()\n" <>
  "        }\n" <>
  "    }\n" <>
  "    #[inline]\n" <>
  "    pub fn is_unshifted_utf8_fast(&self) -> bool {\n" <>
  "        if self.is_inline() { (self.raw[15] & 0x40) != 0 || str_is_unshifted_utf8(self.as_str()) }\n" <>
  "        else if self.is_shared_slice() || self.is_large() { (unsafe { self.buf_ref().flags() <= 2 }) || str_is_unshifted_utf8(self.as_str()) }\n" <>
  "        else { self.raw[8] != 0 || str_is_unshifted_utf8(self.as_str()) }\n" <>
  "    }\n" <>
  "    #[cold] #[inline(never)]\n" <>
  "    fn to_utf8_cow_slow(&self) -> std::borrow::Cow<'_, str> { purust_string_to_utf8_cow(self.as_str()) }\n" <>
  "    #[inline]\n" <>
  "    pub fn to_utf8_cow(&self) -> std::borrow::Cow<'_, str> {\n" <>
  "        let fast = if self.is_inline() { (self.raw[15] & 0x40) != 0 }\n" <>
  "            else if self.is_shared_slice() || self.is_large() { unsafe { self.buf_ref().flags() <= 2 } }\n" <>
  "            else { self.raw[8] != 0 };\n" <>
  "        if fast { return std::borrow::Cow::Borrowed(self.as_str()); }\n" <>
  "        self.to_utf8_cow_slow()\n" <>
  "    }\n" <>
  "    #[inline(always)]\n" <>
  "    pub fn to_utf8_lossy(&self) -> String {\n" <>
  "        self.to_utf8_cow().into_owned()\n" <>
  "    }\n" <>
  "    #[inline]\n" <>
  "    pub fn cu_len(&self) -> i64 {\n" <>
  "        if self.is_inline() {\n" <>
  "            let len = (self.raw[15] & 0x0F) as usize;\n" <>
  "            if (self.raw[15] & 0x40) != 0 { return len as i64; }\n" <>
  "            return self.as_str().chars().count() as i64;\n" <>
  "        }\n" <>
  "        if self.is_shared_slice() {\n" <>
  "            let buf = unsafe { self.buf_ref() };\n" <>
  "            let f = buf.flags();\n" <>
  "            let len = (self.len_word() & 0x3FFF_FFFF) as usize;\n" <>
  "            if f == 1 { return len as i64; }\n" <>
  "            let start = self.start_raw() as usize;\n" <>
  "            return buf.cu_len_range(start, start + len);\n" <>
  "        }\n" <>
  "        if self.is_large() {\n" <>
  "            let buf = unsafe { self.buf_ref() };\n" <>
  "            if buf.flags() == 1 { return buf.data.len() as i64; }\n" <>
  "            return buf.cu_len_range(0, buf.data.len());\n" <>
  "        }\n" <>
  "        if self.is_static() && self.raw[8] != 0 {\n" <>
  "            return (self.len_word() & 0x1FFF_FFFF) as i64;\n" <>
  "        }\n" <>
  "        str_cu_length(self.as_str())\n" <>
  "    }\n" <>
  "    #[inline]\n" <>
  "    pub fn char_at_cu(&self, index: i64) -> Option<char> {\n" <>
  "        if index < 0 { return None; }\n" <>
  "        let idx = index as usize;\n" <>
  "        if self.is_inline() {\n" <>
  "            let len = (self.raw[15] & 0x0F) as usize;\n" <>
  "            if idx >= len { return None; }\n" <>
  "            if (self.raw[15] & 0x40) != 0 { return Some(unsafe { *self.raw.get_unchecked(idx) } as char); }\n" <>
  "            return unsafe { std::str::from_utf8_unchecked(self.raw.get_unchecked(..len)) }.chars().nth(idx);\n" <>
  "        }\n" <>
  "        if self.is_shared_slice() {\n" <>
  "            let len = (self.len_word() & 0x3FFF_FFFF) as usize;\n" <>
  "            if idx >= len { return None; }\n" <>
  "            let buf = unsafe { self.buf_ref() };\n" <>
  "            let start = self.start_raw() as usize;\n" <>
  "            if buf.flags() == 1 { return Some(unsafe { *buf.data.as_bytes().get_unchecked(start + idx) } as char); }\n" <>
  "            let off = buf.byte_offset_in_range(start, start + len, idx);\n" <>
  "            if off >= len { return None; }\n" <>
  "            return unsafe { buf.data.get_unchecked(start + off..start + len) }.chars().next();\n" <>
  "        }\n" <>
  "        if self.is_static() {\n" <>
  "            let len = (self.len_word() & 0x1FFF_FFFF) as usize;\n" <>
  "            if idx >= len { return None; }\n" <>
  "            let ptr = self.ptr_raw() as *const u8;\n" <>
  "            if self.raw[8] != 0 { return Some(unsafe { *ptr.add(idx) } as char); }\n" <>
  "            let s = unsafe { std::str::from_utf8_unchecked(std::slice::from_raw_parts(ptr, len)) };\n" <>
  "            return s.chars().nth(idx);\n" <>
  "        }\n" <>
  "        let buf = unsafe { self.buf_ref() };\n" <>
  "        let len = buf.data.len();\n" <>
  "        if idx >= len { return None; }\n" <>
  "        if buf.flags() == 1 { return Some(unsafe { *buf.data.as_bytes().get_unchecked(idx) } as char); }\n" <>
  "        let off = buf.byte_offset_in_range(0, len, idx);\n" <>
  "        if off >= len { return None; }\n" <>
  "        unsafe { buf.data.get_unchecked(off..len) }.chars().next()\n" <>
  "    }\n" <>
  "    #[inline]\n" <>
  "    pub fn cp_len(&self) -> i64 {\n" <>
  "        if self.is_inline() {\n" <>
  "            let len = (self.raw[15] & 0x0F) as usize;\n" <>
  "            if (self.raw[15] & 0x40) != 0 { return len as i64; }\n" <>
  "            return str_cp_length(self.as_str());\n" <>
  "        }\n" <>
  "        if self.is_shared_slice() {\n" <>
  "            let buf = unsafe { self.buf_ref() };\n" <>
  "            let f = buf.flags();\n" <>
  "            let len = (self.len_word() & 0x3FFF_FFFF) as usize;\n" <>
  "            if f == 1 { return len as i64; }\n" <>
  "            if f == 2 {\n" <>
  "                let start = self.start_raw() as usize;\n" <>
  "                return buf.cu_len_range(start, start + len);\n" <>
  "            }\n" <>
  "            return str_cp_length(self.as_str());\n" <>
  "        }\n" <>
  "        if self.is_static() && self.raw[8] != 0 {\n" <>
  "            return (self.len_word() & 0x1FFF_FFFF) as i64;\n" <>
  "        }\n" <>
  "        str_cp_length(self.as_str())\n" <>
  "    }\n" <>
  "    #[inline]\n" <>
  "    pub fn drop_cu(self, count: i64) -> Self {\n" <>
  "        if count <= 0 { return self; }\n" <>
  "        let n = count as usize;\n" <>
  "        if self.is_inline() {\n" <>
  "            let len = (self.raw[15] & 0x0F) as usize;\n" <>
  "            if n >= len { return Self::EMPTY; }\n" <>
  "            if (self.raw[15] & 0x40) != 0 { return Self::from_inline_bytes(&self.raw[n..len], true); }\n" <>
  "            let off = purs_str_byte_offset(self.as_str(), n);\n" <>
  "            if off >= len { return Self::EMPTY; }\n" <>
  "            return Self::from_inline_bytes(&self.raw[off..len], false);\n" <>
  "        }\n" <>
  "        if self.is_shared_slice() {\n" <>
  "            let start = self.start_raw() as usize;\n" <>
  "            let len = (self.len_word() & 0x3FFF_FFFF) as usize;\n" <>
  "            if n >= len { return Self::EMPTY; }\n" <>
  "            let (f, cap_len, off) = unsafe {\n" <>
  "                let buf = self.buf_ref();\n" <>
  "                let f = buf.flags();\n" <>
  "                let off = if f == 1 { n } else { buf.byte_offset_in_range(start, start + len, n) };\n" <>
  "                (f, buf.data.len(), off)\n" <>
  "            };\n" <>
  "            if off >= len { return Self::EMPTY; }\n" <>
  "            let new_start = start + off;\n" <>
  "            let new_len = len - off;\n" <>
  "            if new_len <= PURS_STR_INLINE_CAP {\n" <>
  "                let slice = unsafe { self.buf_ref().data.as_bytes().get_unchecked(new_start..new_start + new_len) };\n" <>
  "                return Self::from_inline_bytes(slice, f == 1 || slice.is_ascii());\n" <>
  "            }\n" <>
  "            if new_len <= 64 && cap_len >= 4096 && new_len.saturating_mul(64) < cap_len {\n" <>
  "                let owned = unsafe { self.buf_ref().data.get_unchecked(new_start..new_start + new_len) }.to_owned();\n" <>
  "                return Self::from_std_string(owned);\n" <>
  "            }\n" <>
  "            let mut out = self;\n" <>
  "            out.raw[8..12].copy_from_slice(&(new_start as u32).to_le_bytes());\n" <>
  "            out.raw[12..16].copy_from_slice(&((new_len as u32) | 0x8000_0000).to_le_bytes());\n" <>
  "            return out;\n" <>
  "        }\n" <>
  "        if self.is_static() {\n" <>
  "            let ptr = self.ptr_raw() as *const u8;\n" <>
  "            let len = (self.len_word() & 0x1FFF_FFFF) as usize;\n" <>
  "            if n >= len { return Self::EMPTY; }\n" <>
  "            let off = purs_str_byte_offset(self.as_str(), n);\n" <>
  "            if off >= len { return Self::EMPTY; }\n" <>
  "            let new_len = len - off;\n" <>
  "            let new_ptr = unsafe { ptr.add(off) } as usize;\n" <>
  "            if new_len <= PURS_STR_INLINE_CAP {\n" <>
  "                let slice = unsafe { std::slice::from_raw_parts(new_ptr as *const u8, new_len) };\n" <>
  "                return Self::from_inline_bytes(slice, slice.is_ascii());\n" <>
  "            }\n" <>
  "            let mut out = self;\n" <>
  "            out.raw[0..8].copy_from_slice(&(new_ptr as u64).to_le_bytes());\n" <>
  "            out.raw[12..16].copy_from_slice(&((new_len as u32) | 0xC000_0000).to_le_bytes());\n" <>
  "            return out;\n" <>
  "        }\n" <>
  "        let s = self.as_str();\n" <>
  "        let off = purs_str_byte_offset(s, n);\n" <>
  "        if off >= s.len() { Self::EMPTY } else { Self::from_str_slice(&s[off..]) }\n" <>
  "    }\n" <>
  "    #[inline]\n" <>
  "    pub fn take_cu(self, count: i64) -> Self {\n" <>
  "        if count <= 0 { return Self::EMPTY; }\n" <>
  "        let n = count as usize;\n" <>
  "        if self.is_inline() {\n" <>
  "            let len = (self.raw[15] & 0x0F) as usize;\n" <>
  "            if n >= len { return self; }\n" <>
  "            if (self.raw[15] & 0x40) != 0 { return Self::from_inline_bytes(&self.raw[..n], true); }\n" <>
  "            let off = purs_str_byte_offset(self.as_str(), n);\n" <>
  "            return Self::from_inline_bytes(&self.raw[..off], false);\n" <>
  "        }\n" <>
  "        if self.is_shared_slice() {\n" <>
  "            let start = self.start_raw() as usize;\n" <>
  "            let len = (self.len_word() & 0x3FFF_FFFF) as usize;\n" <>
  "            if n >= len { return self; }\n" <>
  "            let (f, cap_len, off) = unsafe {\n" <>
  "                let buf = self.buf_ref();\n" <>
  "                let f = buf.flags();\n" <>
  "                let off = if f == 1 { n } else { buf.byte_offset_in_range(start, start + len, n) };\n" <>
  "                (f, buf.data.len(), off)\n" <>
  "            };\n" <>
  "            if off >= len { return self; }\n" <>
  "            if off <= PURS_STR_INLINE_CAP {\n" <>
  "                let slice = unsafe { self.buf_ref().data.as_bytes().get_unchecked(start..start + off) };\n" <>
  "                return Self::from_inline_bytes(slice, f == 1 || slice.is_ascii());\n" <>
  "            }\n" <>
  "            if off <= 64 && cap_len >= 4096 && off.saturating_mul(64) < cap_len {\n" <>
  "                let owned = unsafe { self.buf_ref().data.get_unchecked(start..start + off) }.to_owned();\n" <>
  "                return Self::from_std_string(owned);\n" <>
  "            }\n" <>
  "            let mut out = self;\n" <>
  "            out.raw[12..16].copy_from_slice(&((off as u32) | 0x8000_0000).to_le_bytes());\n" <>
  "            return out;\n" <>
  "        }\n" <>
  "        if self.is_static() {\n" <>
  "            let len = (self.len_word() & 0x1FFF_FFFF) as usize;\n" <>
  "            if n >= len { return self; }\n" <>
  "            let off = purs_str_byte_offset(self.as_str(), n);\n" <>
  "            if off >= len { return self; }\n" <>
  "            if off <= PURS_STR_INLINE_CAP {\n" <>
  "                let slice = &self.as_str().as_bytes()[..off];\n" <>
  "                return Self::from_inline_bytes(slice, slice.is_ascii());\n" <>
  "            }\n" <>
  "            let mut out = self;\n" <>
  "            out.raw[12..16].copy_from_slice(&((off as u32) | 0xC000_0000).to_le_bytes());\n" <>
  "            return out;\n" <>
  "        }\n" <>
  "        let s = self.as_str();\n" <>
  "        let off = purs_str_byte_offset(s, n);\n" <>
  "        Self::from_str_slice(&s[..off])\n" <>
  "    }\n" <>
  "    #[inline]\n" <>
  "    pub fn slice_cu(&self, begin: i64, end: i64) -> Self {\n" <>
  "        let cu_len = self.cu_len();\n" <>
  "        let start_cu = if begin < 0 { (cu_len + begin).max(0) } else { begin.min(cu_len) } as usize;\n" <>
  "        let stop_cu = if end < 0 { (cu_len + end).max(0) } else { end.min(cu_len) } as usize;\n" <>
  "        if stop_cu <= start_cu { return Self::EMPTY; }\n" <>
  "        if self.is_shared_slice() {\n" <>
  "            let ptr = self.ptr_raw() as *mut u8;\n" <>
  "            let base = self.start_raw() as usize;\n" <>
  "            let len = (self.len_word() & 0x3FFF_FFFF) as usize;\n" <>
  "            let buf = unsafe { perceus_ptr::PerceusPtr::<PursStrBuf>::ref_from_raw(ptr) };\n" <>
  "            let f = buf.flags();\n" <>
  "            let (b_off, e_off) = if f == 1 {\n" <>
  "                (start_cu, stop_cu)\n" <>
  "            } else {\n" <>
  "                let b = buf.byte_offset_in_range(base, base + len, start_cu);\n" <>
  "                let e = b + buf.byte_offset_in_range(base + b, base + len, stop_cu - start_cu);\n" <>
  "                (b, e)\n" <>
  "            };\n" <>
  "            let cap_len = buf.data.len();\n" <>
  "            let new_start = base + b_off;\n" <>
  "            let new_len = e_off - b_off;\n" <>
  "            if new_len <= PURS_STR_INLINE_CAP {\n" <>
  "                let slice = unsafe { buf.data.as_bytes().get_unchecked(new_start..new_start + new_len) };\n" <>
  "                return Self::from_inline_bytes(slice, f == 1 || slice.is_ascii());\n" <>
  "            }\n" <>
  "            if new_len <= 64 && cap_len >= 4096 && new_len.saturating_mul(64) < cap_len {\n" <>
  "                let owned = unsafe { buf.data.get_unchecked(new_start..new_start + new_len) }.to_owned();\n" <>
  "                return Self::from_std_string(owned);\n" <>
  "            }\n" <>
  "            unsafe { perceus_ptr::inc_raw_u32(ptr); }\n" <>
  "            let mut out_raw = self.raw;\n" <>
  "            out_raw[8..12].copy_from_slice(&(new_start as u32).to_le_bytes());\n" <>
  "            out_raw[12..16].copy_from_slice(&((new_len as u32) | 0x8000_0000).to_le_bytes());\n" <>
  "            return Self { raw: out_raw, _marker: std::marker::PhantomData };\n" <>
  "        }\n" <>
  "        let s = self.as_str();\n" <>
  "        let b_off = purs_str_byte_offset(s, start_cu);\n" <>
  "        let e_off = b_off + purs_str_byte_offset(&s[b_off..], stop_cu - start_cu);\n" <>
  "        Self::from_str_slice(&s[b_off..e_off])\n" <>
  "    }\n" <>
  "    #[inline]\n" <>
  "    pub fn slice_cu_into(&self, begin: i64, end: i64, out: &mut String) {\n" <>
  "        let cu_len = self.cu_len();\n" <>
  "        let start_cu = if begin < 0 { (cu_len + begin).max(0) } else { begin.min(cu_len) } as usize;\n" <>
  "        let stop_cu = if end < 0 { (cu_len + end).max(0) } else { end.min(cu_len) } as usize;\n" <>
  "        if stop_cu <= start_cu { return; }\n" <>
  "        if self.is_shared_slice() {\n" <>
  "            let ptr = self.ptr_raw() as *mut u8;\n" <>
  "            let base = self.start_raw() as usize;\n" <>
  "            let len = (self.len_word() & 0x3FFF_FFFF) as usize;\n" <>
  "            let buf = unsafe { perceus_ptr::PerceusPtr::<PursStrBuf>::ref_from_raw(ptr) };\n" <>
  "            let (b_off, e_off) = if buf.flags() == 1 {\n" <>
  "                (start_cu, stop_cu)\n" <>
  "            } else {\n" <>
  "                let b = buf.byte_offset_in_range(base, base + len, start_cu);\n" <>
  "                let e = b + buf.byte_offset_in_range(base + b, base + len, stop_cu - start_cu);\n" <>
  "                (b, e)\n" <>
  "            };\n" <>
  "            out.push_str(unsafe { buf.data.get_unchecked(base + b_off..base + e_off) });\n" <>
  "            return;\n" <>
  "        }\n" <>
  "        let s = self.as_str();\n" <>
  "        if self.is_ascii_fast() {\n" <>
  "            out.push_str(&s[start_cu..stop_cu]);\n" <>
  "        } else {\n" <>
  "            let b_off = purs_str_byte_offset(s, start_cu);\n" <>
  "            let e_off = b_off + purs_str_byte_offset(&s[b_off..], stop_cu - start_cu);\n" <>
  "            out.push_str(&s[b_off..e_off]);\n" <>
  "        }\n" <>
  "    }\n" <>
  "    #[inline]\n" <>
  "    pub fn append_str(self, rhs: &str) -> Self {\n" <>
  "        if rhs.is_empty() { return self; }\n" <>
  "        let lhs_len = self.len();\n" <>
  "        if lhs_len == 0 { return Self::from_str_slice(rhs); }\n" <>
  "        let new_len = lhs_len + rhs.len();\n" <>
  "        if new_len <= PURS_STR_INLINE_CAP {\n" <>
  "            let mut raw = [0u8; 16];\n" <>
  "            let lhs_bytes = self.as_str().as_bytes();\n" <>
  "            let rhs_bytes = rhs.as_bytes();\n" <>
  "            unsafe {\n" <>
  "                std::ptr::copy_nonoverlapping(lhs_bytes.as_ptr(), raw.as_mut_ptr(), lhs_len);\n" <>
  "                std::ptr::copy_nonoverlapping(rhs_bytes.as_ptr(), raw.as_mut_ptr().add(lhs_len), rhs_bytes.len());\n" <>
  "            }\n" <>
  "            let ascii = self.is_ascii_fast() && rhs.is_ascii();\n" <>
  "            raw[15] = (new_len as u8) | if ascii { 0x40 } else { 0 };\n" <>
  "            return Self { raw, _marker: std::marker::PhantomData };\n" <>
  "        }\n" <>
  "        if self.is_shared_slice() && new_len <= PURS_STR_MAX_SLICE_LEN && self.start_raw() == 0 {\n" <>
  "            let ptr = self.ptr_raw() as *mut u8;\n" <>
  "            let mut rc = unsafe { perceus_ptr::PerceusPtr::<PursStrBuf>::from_raw(ptr) };\n" <>
  "            std::mem::forget(self);\n" <>
  "            if let Some(buf) = perceus_ptr::PerceusPtr::get_mut(&mut rc) {\n" <>
  "                if buf.data.len() == lhs_len {\n" <>
  "                    let f = buf.flags.load(std::sync::atomic::Ordering::Relaxed);\n" <>
  "                    if f == 1 && !rhs.is_ascii() {\n" <>
  "                        buf.flags.store(0, std::sync::atomic::Ordering::Relaxed);\n" <>
  "                    } else if f == 2 && !str_is_unshifted_utf8(rhs) {\n" <>
  "                        buf.flags.store(3, std::sync::atomic::Ordering::Relaxed);\n" <>
  "                    }\n" <>
  "                    buf.cu_index.take();\n" <>
  "                    buf.cu_len_total.store(usize::MAX, std::sync::atomic::Ordering::Relaxed);\n" <>
  "                    buf.data.push_str(rhs);\n" <>
  "                    return Self::from_rc_slice(rc, 0, new_len as u32);\n" <>
  "                }\n" <>
  "            }\n" <>
  "            let mut out = String::with_capacity(new_len.max(32));\n" <>
  "            out.push_str(unsafe { rc.data.get_unchecked(..lhs_len) });\n" <>
  "            out.push_str(rhs);\n" <>
  "            return Self::from_std_string(out);\n" <>
  "        }\n" <>
  "        let mut out = String::with_capacity(new_len.max(32));\n" <>
  "        out.push_str(self.as_str());\n" <>
  "        out.push_str(rhs);\n" <>
  "        Self::from_std_string(out)\n" <>
  "    }\n" <>
  "    #[inline]\n" <>
  "    fn with_append_tls_cap<F: FnOnce(&mut String)>(prefix: &str, min_cap: usize, f: F) -> Self {\n" <>
  "        thread_local! {\n" <>
  "            static __PURUST_TLS_APPEND_STR: std::cell::Cell<String> = const { std::cell::Cell::new(String::new()) };\n" <>
  "        }\n" <>
  "        let mut out = __PURUST_TLS_APPEND_STR.with(|c| c.take());\n" <>
  "        out.clear();\n" <>
  "        let need = min_cap.max(prefix.len().saturating_add(32));\n" <>
  "        if out.capacity() < need { out.reserve(need.max(64) - out.len()); }\n" <>
  "        if !prefix.is_empty() { out.push_str(prefix); }\n" <>
  "        f(&mut out);\n" <>
  "        let len = out.len();\n" <>
  "        if len >= 128 && len.saturating_mul(2) >= out.capacity() {\n" <>
  "            return Self::from_std_string(out);\n" <>
  "        }\n" <>
  "        let res = if len == 0 {\n" <>
  "            Self::EMPTY\n" <>
  "        } else if len <= PURS_STR_INLINE_CAP {\n" <>
  "            Self::from_inline_bytes(out.as_bytes(), out.is_ascii())\n" <>
  "        } else {\n" <>
  "            Self::from_str_slice(&out)\n" <>
  "        };\n" <>
  "        if out.capacity() > 0 && out.capacity() <= 4096 {\n" <>
  "            out.clear();\n" <>
  "            __PURUST_TLS_APPEND_STR.with(|c| c.set(out));\n" <>
  "        }\n" <>
  "        res\n" <>
  "    }\n" <>
  "    #[inline]\n" <>
  "    pub fn with_build_cap<F: FnOnce(&mut String)>(min_cap: usize, f: F) -> Self {\n" <>
  "        Self::with_append_tls_cap(\"\", min_cap, f)\n" <>
  "    }\n" <>
  "    #[inline]\n" <>
  "    pub fn with_append<F: FnOnce(&mut String)>(self, f: F) -> Self {\n" <>
  "        if self.is_shared_slice() && self.start_raw() == 0 {\n" <>
  "            let lhs_len = (self.len_word() & 0x3FFF_FFFF) as usize;\n" <>
  "            let ptr = self.ptr_raw() as *mut u8;\n" <>
  "            let mut rc = unsafe { perceus_ptr::PerceusPtr::<PursStrBuf>::from_raw(ptr) };\n" <>
  "            std::mem::forget(self);\n" <>
  "            if let Some(buf) = perceus_ptr::PerceusPtr::get_mut(&mut rc) {\n" <>
  "                if buf.data.len() == lhs_len {\n" <>
  "                    buf.flags.store(0, std::sync::atomic::Ordering::Relaxed);\n" <>
  "                    buf.cu_index.take();\n" <>
  "                    buf.cu_len_total.store(usize::MAX, std::sync::atomic::Ordering::Relaxed);\n" <>
  "                    f(&mut buf.data);\n" <>
  "                    let new_len = buf.data.len();\n" <>
  "                    return if new_len <= PURS_STR_MAX_SLICE_LEN {\n" <>
  "                        Self::from_rc_slice(rc, 0, new_len as u32)\n" <>
  "                    } else {\n" <>
  "                        Self::from_rc_large(rc)\n" <>
  "                    };\n" <>
  "                }\n" <>
  "            }\n" <>
  "            return Self::with_append_tls_cap(unsafe { rc.data.get_unchecked(..lhs_len) }, lhs_len.saturating_add(32), f);\n" <>
  "        }\n" <>
  "        let s = self.as_str();\n" <>
  "        Self::with_append_tls_cap(s, s.len().saturating_add(32), f)\n" <>
  "    }\n" <>
  "    #[inline]\n" <>
  "    pub fn into_std_string(self) -> String {\n" <>
  "        if self.is_shared_slice() || self.is_large() {\n" <>
  "            let start = if self.is_shared_slice() { self.start_raw() as usize } else { 0 };\n" <>
  "            let len = self.len();\n" <>
  "            let ptr = self.ptr_raw() as *mut u8;\n" <>
  "            let rc = unsafe { perceus_ptr::PerceusPtr::<PursStrBuf>::from_raw(ptr) };\n" <>
  "            std::mem::forget(self);\n" <>
  "            if start == 0 && len == rc.data.len() {\n" <>
  "                return match perceus_ptr::PerceusPtr::try_unwrap(rc) {\n" <>
  "                    Ok(buf) => buf.data,\n" <>
  "                    Err(rc) => rc.data.clone(),\n" <>
  "                };\n" <>
  "            }\n" <>
  "            return unsafe { rc.data.get_unchecked(start..start + len) }.to_owned();\n" <>
  "        }\n" <>
  "        self.as_str().to_owned()\n" <>
  "    }\n" <>
  "}\n" <>
  pursStringTraitsSource
