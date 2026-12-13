-- | Stack-allocated string buffers (StackStr, SmallStr, InlineStrArray) and SWAR small-byte copy helpers.
module Purust.CodeGen.Prelude.StackStrings
  ( stackStringsRuntimeSource
  ) where

import Prelude

stackStringsRuntimeSource :: String
stackStringsRuntimeSource =
  "#[inline(always)]\n" <>
  "unsafe fn copy_small_bytes(src: *const u8, dst: *mut u8, n: usize) {\n" <>
  "    if n <= 16 {\n" <>
  "        if n >= 8 {\n" <>
  "            std::ptr::copy_nonoverlapping(src, dst, 8);\n" <>
  "            std::ptr::copy_nonoverlapping(src.add(n - 8), dst.add(n - 8), 8);\n" <>
  "        } else if n >= 4 {\n" <>
  "            std::ptr::copy_nonoverlapping(src, dst, 4);\n" <>
  "            std::ptr::copy_nonoverlapping(src.add(n - 4), dst.add(n - 4), 4);\n" <>
  "        } else if n >= 2 {\n" <>
  "            std::ptr::copy_nonoverlapping(src, dst, 2);\n" <>
  "            *dst.add(n - 1) = *src.add(n - 1);\n" <>
  "        } else if n == 1 {\n" <>
  "            *dst = *src;\n" <>
  "        }\n" <>
  "    } else {\n" <>
  "        std::ptr::copy_nonoverlapping(src, dst, n);\n" <>
  "    }\n" <>
  "}\n" <>
  "pub enum StackStr<const N: usize> {\n" <>
  "    Inline { buf: [std::mem::MaybeUninit<u8>; N], len: u8, ascii: u8 },\n" <>
  "    Heap(std::mem::ManuallyDrop<String>),\n" <>
  "}\n" <>
  "impl<const N: usize> Drop for StackStr<N> {\n" <>
  "    #[inline(always)]\n" <>
  "    fn drop(&mut self) {\n" <>
  "        if matches!(self, StackStr::Heap(_)) { self.drop_heap(); }\n" <>
  "    }\n" <>
  "}\n" <>
  "impl<const N: usize> StackStr<N> {\n" <>
  "    #[cold]\n" <>
  "    #[inline(never)]\n" <>
  "    fn drop_heap(&mut self) {\n" <>
  "        if let StackStr::Heap(owned) = self { unsafe { std::mem::ManuallyDrop::drop(owned); } }\n" <>
  "    }\n" <>
  "    #[inline(always)]\n" <>
  "    pub fn new() -> Self {\n" <>
  "        StackStr::Inline { buf: [const { std::mem::MaybeUninit::uninit() }; N], len: 0, ascii: 1 }\n" <>
  "    }\n" <>
  "    #[cold]\n" <>
  "    #[inline(never)]\n" <>
  "    fn from_str_char_str_heap(a: &str, c: char, b: &str) -> Self {\n" <>
  "        let mut owned = String::with_capacity(a.len() + c.len_utf8() + b.len());\n" <>
  "        owned.push_str(a);\n" <>
  "        owned.push(c);\n" <>
  "        owned.push_str(b);\n" <>
  "        StackStr::Heap(std::mem::ManuallyDrop::new(owned))\n" <>
  "    }\n" <>
  "    #[inline(always)]\n" <>
  "    pub fn from_str_char_str(a: &str, c: char, b: &str) -> Self {\n" <>
  "        let ab = a.as_bytes();\n" <>
  "        let bb = b.as_bytes();\n" <>
  "        let tot = ab.len() + 1 + bb.len();\n" <>
  "        if (c as u32) < 128 && tot <= N && tot <= 255 {\n" <>
  "            let mut buf = [const { std::mem::MaybeUninit::uninit() }; N];\n" <>
  "            unsafe {\n" <>
  "                let p = buf.as_mut_ptr() as *mut u8;\n" <>
  "                copy_small_bytes(ab.as_ptr(), p, ab.len());\n" <>
  "                *p.add(ab.len()) = c as u8;\n" <>
  "                copy_small_bytes(bb.as_ptr(), p.add(ab.len() + 1), bb.len());\n" <>
  "            }\n" <>
  "            return StackStr::Inline { buf, len: tot as u8, ascii: 2 };\n" <>
  "        }\n" <>
  "        Self::from_str_char_str_heap(a, c, b)\n" <>
  "    }\n" <>
  "    #[cold]\n" <>
  "    #[inline(never)]\n" <>
  "    fn is_ascii_slow(&self) -> bool { self.as_str().is_ascii() }\n" <>
  "    #[inline(always)]\n" <>
  "    pub fn is_ascii(&self) -> bool {\n" <>
  "        if let StackStr::Inline { ascii, .. } = self {\n" <>
  "            if *ascii == 1 { return true; }\n" <>
  "            if *ascii == 0 { return false; }\n" <>
  "        }\n" <>
  "        self.is_ascii_slow()\n" <>
  "    }\n" <>
  "    #[cold]\n" <>
  "    #[inline(never)]\n" <>
  "    fn spill_and_push_str(&mut self, s: &str) {\n" <>
  "        match self {\n" <>
  "            StackStr::Inline { buf, len, .. } => {\n" <>
  "                let cur = *len as usize;\n" <>
  "                let mut owned = String::with_capacity(cur + s.len());\n" <>
  "                unsafe { owned.push_str(std::str::from_utf8_unchecked(std::slice::from_raw_parts(buf.as_ptr() as *const u8, cur))); }\n" <>
  "                owned.push_str(s);\n" <>
  "                *self = StackStr::Heap(std::mem::ManuallyDrop::new(owned));\n" <>
  "            }\n" <>
  "            StackStr::Heap(owned) => owned.push_str(s),\n" <>
  "        }\n" <>
  "    }\n" <>
  "    #[inline(always)]\n" <>
  "    pub fn push_str(&mut self, s: &str) {\n" <>
  "        let bytes = s.as_bytes();\n" <>
  "        if let StackStr::Inline { buf, len, ascii } = self {\n" <>
  "            let cur = *len as usize;\n" <>
  "            let next = cur + bytes.len();\n" <>
  "            if next <= N && next <= 255 {\n" <>
  "                unsafe { copy_small_bytes(bytes.as_ptr(), buf.as_mut_ptr().add(cur) as *mut u8, bytes.len()); }\n" <>
  "                *len = next as u8;\n" <>
  "                if !(bytes.len() == 1 && bytes[0] < 128) && !bytes.is_empty() { *ascii = 2; }\n" <>
  "                return;\n" <>
  "            }\n" <>
  "        }\n" <>
  "        self.spill_and_push_str(s);\n" <>
  "    }\n" <>
  "    #[cold]\n" <>
  "    #[inline(never)]\n" <>
  "    fn push_slow(&mut self, c: char) {\n" <>
  "        let mut tmp = [0u8; 4];\n" <>
  "        let s = c.encode_utf8(&mut tmp);\n" <>
  "        self.push_str(s);\n" <>
  "        if !c.is_ascii() {\n" <>
  "            if let StackStr::Inline { ascii, .. } = self { *ascii = 0; }\n" <>
  "        }\n" <>
  "    }\n" <>
  "    #[inline(always)]\n" <>
  "    pub fn push(&mut self, c: char) {\n" <>
  "        if (c as u32) < 128 {\n" <>
  "            if let StackStr::Inline { buf, len, .. } = self {\n" <>
  "                let cur = *len as usize;\n" <>
  "                if cur < N && cur < 255 {\n" <>
  "                    unsafe { *(buf.as_mut_ptr().add(cur) as *mut u8) = c as u8; }\n" <>
  "                    *len = (cur + 1) as u8;\n" <>
  "                    return;\n" <>
  "                }\n" <>
  "            }\n" <>
  "        }\n" <>
  "        self.push_slow(c);\n" <>
  "    }\n" <>
  "    #[inline(always)]\n" <>
  "    pub fn as_str(&self) -> &str {\n" <>
  "        match self {\n" <>
  "            StackStr::Inline { buf, len, .. } => unsafe { std::str::from_utf8_unchecked(std::slice::from_raw_parts(buf.as_ptr() as *const u8, *len as usize)) },\n" <>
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
  "    pub fn into_string(mut self) -> String {\n" <>
  "        match &mut self {\n" <>
  "            StackStr::Inline { buf, len, .. } => unsafe { String::from(std::str::from_utf8_unchecked(std::slice::from_raw_parts(buf.as_ptr() as *const u8, *len as usize))) },\n" <>
  "            StackStr::Heap(owned) => { let s = unsafe { std::mem::ManuallyDrop::take(owned) }; std::mem::forget(self); s }\n" <>
  "        }\n" <>
  "    }\n" <>
  "    #[inline(always)]\n" <>
  "    pub fn clear(&mut self) {\n" <>
  "        match self {\n" <>
  "            StackStr::Inline { len, ascii, .. } => { *len = 0; *ascii = 1; }\n" <>
  "            StackStr::Heap(owned) => owned.clear(),\n" <>
  "        }\n" <>
  "    }\n" <>
  "    #[inline(always)]\n" <>
  "    pub fn from_str_inline(s: &str) -> Self {\n" <>
  "        let mut out = Self::new();\n" <>
  "        out.push_str(s);\n" <>
  "        out\n" <>
  "    }\n" <>
  "    #[inline(always)]\n" <>
  "    pub fn to_owned_string(&self) -> String { self.as_str().to_owned() }\n" <>
  "}\n" <>
  "pub struct StrCharTemplate {\n" <>
  "    pub pk_base: u64,\n" <>
  "    pub pk_shift: u32,\n" <>
  "}\n" <>
  "impl StrCharTemplate {\n" <>
  "    #[inline(always)]\n" <>
  "    pub fn new(a: &str, b: &str) -> Self {\n" <>
  "        let ab = a.as_bytes();\n" <>
  "        let bb = b.as_bytes();\n" <>
  "        let na = ab.len();\n" <>
  "        let nb = bb.len();\n" <>
  "        let n = na + 1 + nb;\n" <>
  "        if n <= 7 {\n" <>
  "            let mut pk: u64 = (n as u64) + 1;\n" <>
  "            let mut sh: u32 = 56;\n" <>
  "            for &byte in ab {\n" <>
  "                pk |= (byte as u64) << sh;\n" <>
  "                sh = sh.wrapping_sub(8);\n" <>
  "            }\n" <>
  "            let pk_shift = sh;\n" <>
  "            sh = sh.wrapping_sub(8);\n" <>
  "            for &byte in bb {\n" <>
  "                pk |= (byte as u64) << sh;\n" <>
  "                sh = sh.wrapping_sub(8);\n" <>
  "            }\n" <>
  "            Self { pk_base: pk, pk_shift }\n" <>
  "        } else {\n" <>
  "            Self { pk_base: 0, pk_shift: 0 }\n" <>
  "        }\n" <>
  "    }\n" <>
  "    #[inline(always)]\n" <>
  "    pub fn pack_char(&self, c: char) -> u64 {\n" <>
  "        if self.pk_base != 0 && (c as u32) < 128 {\n" <>
  "            self.pk_base | ((c as u64) << self.pk_shift)\n" <>
  "        } else {\n" <>
  "            0\n" <>
  "        }\n" <>
  "    }\n" <>
  "}\n" <>
  "impl<const N: usize> Clone for StackStr<N> {\n" <>
  "    #[inline]\n" <>
  "    fn clone(&self) -> Self { Self::from_str_inline(self.as_str()) }\n" <>
  "}\n" <>
  "pub enum SmallStr {\n" <>
  "    Inline { buf: [std::mem::MaybeUninit<u8>; 22], len: u8 },\n" <>
  "    Heap(std::mem::ManuallyDrop<Box<str>>),\n" <>
  "}\n" <>
  "impl Drop for SmallStr {\n" <>
  "    #[inline(always)]\n" <>
  "    fn drop(&mut self) {\n" <>
  "        if matches!(self, SmallStr::Heap(_)) { self.drop_heap(); }\n" <>
  "    }\n" <>
  "}\n" <>
  "impl SmallStr {\n" <>
  "    #[cold]\n" <>
  "    #[inline(never)]\n" <>
  "    fn drop_heap(&mut self) {\n" <>
  "        if let SmallStr::Heap(b) = self { unsafe { std::mem::ManuallyDrop::drop(b); } }\n" <>
  "    }\n" <>
  "    #[cold]\n" <>
  "    #[inline(never)]\n" <>
  "    fn from_str_heap(s: &str) -> Self { SmallStr::Heap(std::mem::ManuallyDrop::new(Box::from(s))) }\n" <>
  "    #[inline(always)]\n" <>
  "    pub fn from_str(s: &str) -> Self {\n" <>
  "        let bytes = s.as_bytes();\n" <>
  "        if bytes.len() <= 22 {\n" <>
  "            let mut buf = [const { std::mem::MaybeUninit::uninit() }; 22];\n" <>
  "            unsafe { copy_small_bytes(bytes.as_ptr(), buf.as_mut_ptr() as *mut u8, bytes.len()); }\n" <>
  "            SmallStr::Inline { buf, len: bytes.len() as u8 }\n" <>
  "        } else {\n" <>
  "            Self::from_str_heap(s)\n" <>
  "        }\n" <>
  "    }\n" <>
  "    #[inline(always)]\n" <>
  "    pub fn from_packed7_or_str(pk: u64, s: &str) -> Self {\n" <>
  "        if pk != 0 {\n" <>
  "            let bytes = pk.to_be_bytes();\n" <>
  "            let n = (bytes[7] as usize) - 1;\n" <>
  "            let mut buf = [const { std::mem::MaybeUninit::uninit() }; 22];\n" <>
  "            unsafe { std::ptr::copy_nonoverlapping(bytes.as_ptr(), buf.as_mut_ptr() as *mut u8, 8); }\n" <>
  "            SmallStr::Inline { buf, len: n as u8 }\n" <>
  "        } else {\n" <>
  "            Self::from_str(s)\n" <>
  "        }\n" <>
  "    }\n" <>
  "    #[inline(always)]\n" <>
  "    pub fn from_string(s: String) -> Self {\n" <>
  "        if s.len() <= 22 { Self::from_str(s.as_str()) } else { SmallStr::Heap(std::mem::ManuallyDrop::new(s.into_boxed_str())) }\n" <>
  "    }\n" <>
  "    #[inline(always)]\n" <>
  "    pub fn as_str(&self) -> &str {\n" <>
  "        match self {\n" <>
  "            SmallStr::Inline { buf, len } => unsafe { std::str::from_utf8_unchecked(std::slice::from_raw_parts(buf.as_ptr() as *const u8, *len as usize)) },\n" <>
  "            SmallStr::Heap(b) => b.as_ref(),\n" <>
  "        }\n" <>
  "    }\n" <>
  "    #[inline(always)]\n" <>
  "    pub fn into_string(mut self) -> String {\n" <>
  "        match &mut self {\n" <>
  "            SmallStr::Inline { buf, len } => unsafe { String::from(std::str::from_utf8_unchecked(std::slice::from_raw_parts(buf.as_ptr() as *const u8, *len as usize))) },\n" <>
  "            SmallStr::Heap(b) => { let bx = unsafe { std::mem::ManuallyDrop::take(b) }; std::mem::forget(self); bx.into_string() }\n" <>
  "        }\n" <>
  "    }\n" <>
  "}\n" <>
  "impl Clone for SmallStr {\n" <>
  "    #[inline]\n" <>
  "    fn clone(&self) -> Self { Self::from_str(self.as_str()) }\n" <>
  "}\n" <>
  "pub enum InlineStrArray {\n" <>
  "    Inline { buf: [std::mem::MaybeUninit<u8>; 128], byte_len: u8, ends: [u8; 8], count: u8, ascii: bool },\n" <>
  "    Heap { buf: std::mem::ManuallyDrop<String>, ends: std::mem::ManuallyDrop<Vec<u32>>, ascii: bool },\n" <>
  "}\n" <>
  "impl Drop for InlineStrArray {\n" <>
  "    #[inline(always)]\n" <>
  "    fn drop(&mut self) {\n" <>
  "        if matches!(self, InlineStrArray::Heap { .. }) { self.drop_heap(); }\n" <>
  "    }\n" <>
  "}\n" <>
  "impl InlineStrArray {\n" <>
  "    #[cold]\n" <>
  "    #[inline(never)]\n" <>
  "    fn drop_heap(&mut self) {\n" <>
  "        if let InlineStrArray::Heap { buf, ends, .. } = self {\n" <>
  "            unsafe { std::mem::ManuallyDrop::drop(buf); std::mem::ManuallyDrop::drop(ends); }\n" <>
  "        }\n" <>
  "    }\n" <>
  "    #[inline(always)]\n" <>
  "    pub fn new() -> Self {\n" <>
  "        InlineStrArray::Inline { buf: [const { std::mem::MaybeUninit::uninit() }; 128], byte_len: 0, ends: [0; 8], count: 0, ascii: true }\n" <>
  "    }\n" <>
  "    #[inline(always)]\n" <>
  "    pub fn finish_inline(&mut self, blen: u8, new_ends: [u8; 8], cnt: u8) {\n" <>
  "        if let InlineStrArray::Inline { byte_len, ends, count, .. } = self {\n" <>
  "            *byte_len = blen; *ends = new_ends; *count = cnt;\n" <>
  "        }\n" <>
  "    }\n" <>
  "    #[cold]\n" <>
  "    #[inline(never)]\n" <>
  "    fn spill_and_push_str(&mut self, s: &str, s_ascii: bool) {\n" <>
  "        match self {\n" <>
  "            InlineStrArray::Inline { buf, byte_len, ends, count, ascii } => {\n" <>
  "                *ascii &= s_ascii;\n" <>
  "                let cur = *byte_len as usize;\n" <>
  "                let c = *count as usize;\n" <>
  "                let mut owned = String::with_capacity((cur + s.len()).max(128));\n" <>
  "                unsafe { owned.push_str(std::str::from_utf8_unchecked(std::slice::from_raw_parts(buf.as_ptr() as *const u8, cur))); }\n" <>
  "                owned.push_str(s);\n" <>
  "                let mut heap_ends = Vec::with_capacity(c + 4);\n" <>
  "                for i in 0..c { heap_ends.push(ends[i] as u32); }\n" <>
  "                heap_ends.push(owned.len() as u32);\n" <>
  "                let asc = *ascii;\n" <>
  "                *self = InlineStrArray::Heap { buf: std::mem::ManuallyDrop::new(owned), ends: std::mem::ManuallyDrop::new(heap_ends), ascii: asc };\n" <>
  "            }\n" <>
  "            InlineStrArray::Heap { buf, ends, ascii } => {\n" <>
  "                *ascii &= s_ascii;\n" <>
  "                buf.push_str(s);\n" <>
  "                ends.push(buf.len() as u32);\n" <>
  "            }\n" <>
  "        }\n" <>
  "    }\n" <>
  "    #[inline(always)]\n" <>
  "    pub fn push_str_ascii(&mut self, s: &str, s_ascii: bool) {\n" <>
  "        let bytes = s.as_bytes();\n" <>
  "        if let InlineStrArray::Inline { buf, byte_len, ends, count, ascii } = self {\n" <>
  "            let cur = *byte_len as usize;\n" <>
  "            let next = cur + bytes.len();\n" <>
  "            let c = *count as usize;\n" <>
  "            if next <= 128 && c < 8 {\n" <>
  "                *ascii &= s_ascii;\n" <>
  "                unsafe { copy_small_bytes(bytes.as_ptr(), buf.as_mut_ptr().add(cur) as *mut u8, bytes.len()); }\n" <>
  "                *byte_len = next as u8;\n" <>
  "                ends[c] = next as u8;\n" <>
  "                *count = (c + 1) as u8;\n" <>
  "                return;\n" <>
  "            }\n" <>
  "        }\n" <>
  "        self.spill_and_push_str(s, s_ascii);\n" <>
  "    }\n" <>
  "    #[inline(always)]\n" <>
  "    pub fn push_str(&mut self, s: &str) {\n" <>
  "        let s_ascii = if self.is_ascii() { s.is_ascii() } else { false };\n" <>
  "        self.push_str_ascii(s, s_ascii);\n" <>
  "    }\n" <>
  "    #[inline(always)]\n" <>
  "    pub fn len(&self) -> usize {\n" <>
  "        match self {\n" <>
  "            InlineStrArray::Inline { count, .. } => *count as usize,\n" <>
  "            InlineStrArray::Heap { ends, .. } => ends.len(),\n" <>
  "        }\n" <>
  "    }\n" <>
  "    #[inline(always)]\n" <>
  "    pub fn array_len(&self) -> usize { self.len() }\n" <>
  "    #[inline(always)]\n" <>
  "    pub fn is_ascii(&self) -> bool {\n" <>
  "        match self {\n" <>
  "            InlineStrArray::Inline { ascii, .. } => *ascii,\n" <>
  "            InlineStrArray::Heap { ascii, .. } => *ascii,\n" <>
  "        }\n" <>
  "    }\n" <>
  "    #[cold]\n" <>
  "    #[inline(never)]\n" <>
  "    fn get_str_heap(&self, i: usize) -> Option<&str> {\n" <>
  "        if let InlineStrArray::Heap { buf, ends, .. } = self {\n" <>
  "            if i >= ends.len() { return None; }\n" <>
  "            let start = if i == 0 { 0 } else { ends[i - 1] as usize };\n" <>
  "            let end = ends[i] as usize;\n" <>
  "            Some(unsafe { std::str::from_utf8_unchecked(&buf.as_bytes()[start..end]) })\n" <>
  "        } else { None }\n" <>
  "    }\n" <>
  "    #[inline(always)]\n" <>
  "    pub fn get_str(&self, idx: i64) -> Option<&str> {\n" <>
  "        if idx < 0 { return None; }\n" <>
  "        let i = idx as usize;\n" <>
  "        if let InlineStrArray::Inline { buf, ends, count, .. } = self {\n" <>
  "            if i >= (*count as usize) { return None; }\n" <>
  "            let start = if i == 0 { 0 } else { ends[i - 1] as usize };\n" <>
  "            let end = ends[i] as usize;\n" <>
  "            return Some(unsafe { std::str::from_utf8_unchecked(std::slice::from_raw_parts(buf.as_ptr().add(start) as *const u8, end - start)) });\n" <>
  "        }\n" <>
  "        self.get_str_heap(i)\n" <>
  "    }\n" <>
  "    #[inline]\n" <>
  "    pub fn array_get_opt(&self, idx: i64) -> Option<UnknownType> {\n" <>
  "        self.get_str(idx).map(|s| mk_shared_string(s.to_owned()))\n" <>
  "    }\n" <>
  "    #[inline(always)]\n" <>
  "    pub fn array_get_str_cow(&self, idx: i64) -> Option<std::borrow::Cow<'_, str>> {\n" <>
  "        self.get_str(idx).map(std::borrow::Cow::Borrowed)\n" <>
  "    }\n" <>
  "    #[inline]\n" <>
  "    pub fn into_value(self) -> UnknownType {\n" <>
  "        let n = self.len();\n" <>
  "        let mut out = Vec::with_capacity(n);\n" <>
  "        for i in 0..n {\n" <>
  "            out.push(mk_shared_string(self.get_str(i as i64).unwrap().to_owned()));\n" <>
  "        }\n" <>
  "        Value::Array(std::rc::Rc::new(out))\n" <>
  "    }\n" <>
  "    #[inline]\n" <>
  "    pub fn from_value(v: UnknownType) -> Self {\n" <>
  "        let mut out = Self::new();\n" <>
  "        if let Some(sl) = v.boxed_array_slice_now() {\n" <>
  "            for el in sl { out.push_str(el.unwrap_string_ref()); }\n" <>
  "        } else {\n" <>
  "            for el in v.array_iter() { out.push_str(el.unwrap_string_ref()); }\n" <>
  "        }\n" <>
  "        out\n" <>
  "    }\n" <>
  "}\n" <>
  "impl Clone for InlineStrArray {\n" <>
  "    #[inline]\n" <>
  "    fn clone(&self) -> Self {\n" <>
  "        let mut out = Self::new();\n" <>
  "        for i in 0..self.len() {\n" <>
  "            out.push_str_ascii(self.get_str(i as i64).unwrap(), self.is_ascii());\n" <>
  "        }\n" <>
  "        out\n" <>
  "    }\n" <>
  "}\n" <>
  "mod __purust_tls_worklist {\n" <>
  "    std::thread_local! {\n" <>
  "        pub static POOL: std::cell::RefCell<std::vec::Vec<std::vec::Vec<(super::SmallStr, i64)>>> = const { std::cell::RefCell::new(std::vec::Vec::new()) };\n" <>
  "    }\n" <>
  "}\n" <>
  "pub struct TlsWorklist(std::vec::Vec<(SmallStr, i64)>);\n" <>
  "impl TlsWorklist {\n" <>
  "    #[inline(always)]\n" <>
  "    pub fn new() -> Self {\n" <>
  "        let mut v = __purust_tls_worklist::POOL.with(|p| p.borrow_mut().pop().unwrap_or_default());\n" <>
  "        v.clear();\n" <>
  "        Self(v)\n" <>
  "    }\n" <>
  "    #[inline(always)]\n" <>
  "    pub fn with_capacity(cap: usize) -> Self {\n" <>
  "        let mut w = Self::new();\n" <>
  "        if w.0.capacity() < cap { w.0.reserve(cap); }\n" <>
  "        w\n" <>
  "    }\n" <>
  "    #[cold]\n" <>
  "    #[inline(never)]\n" <>
  "    fn push_slow(&mut self, pk: u64, s: &str, v: i64) {\n" <>
  "        self.0.push((SmallStr::from_packed7_or_str(pk, s), v));\n" <>
  "    }\n" <>
  "    #[inline(always)]\n" <>
  "    pub fn push_packed_or_str(&mut self, pk: u64, s: &str, v: i64) {\n" <>
  "        let len = self.0.len();\n" <>
  "        if pk != 0 && len < self.0.capacity() {\n" <>
  "            let bytes = pk.to_be_bytes();\n" <>
  "            let n = (bytes[7] as usize) - 1;\n" <>
  "            let mut buf = [const { std::mem::MaybeUninit::uninit() }; 22];\n" <>
  "            unsafe {\n" <>
  "                std::ptr::copy_nonoverlapping(bytes.as_ptr(), buf.as_mut_ptr() as *mut u8, 8);\n" <>
  "                self.0.as_mut_ptr().add(len).write((SmallStr::Inline { buf, len: n as u8 }, v));\n" <>
  "                self.0.set_len(len + 1);\n" <>
  "            }\n" <>
  "            return;\n" <>
  "        }\n" <>
  "        self.push_slow(pk, s, v);\n" <>
  "    }\n" <>
  "}\n" <>
  "impl std::ops::Deref for TlsWorklist {\n" <>
  "    type Target = std::vec::Vec<(SmallStr, i64)>;\n" <>
  "    #[inline(always)]\n" <>
  "    fn deref(&self) -> &Self::Target { &self.0 }\n" <>
  "}\n" <>
  "impl std::ops::DerefMut for TlsWorklist {\n" <>
  "    #[inline(always)]\n" <>
  "    fn deref_mut(&mut self) -> &mut Self::Target { &mut self.0 }\n" <>
  "}\n" <>
  "impl Drop for TlsWorklist {\n" <>
  "    #[inline(always)]\n" <>
  "    fn drop(&mut self) {\n" <>
  "        let mut v = std::mem::take(&mut self.0);\n" <>
  "        v.clear();\n" <>
  "        if v.capacity() > 0 && v.capacity() <= 8192 {\n" <>
  "            let _ = __purust_tls_worklist::POOL.try_with(|p| {\n" <>
  "                if let std::result::Result::Ok(mut pool) = p.try_borrow_mut() {\n" <>
  "                    if pool.len() < 4 { pool.push(v); }\n" <>
  "                }\n" <>
  "            });\n" <>
  "        }\n" <>
  "    }\n" <>
  "}\n"
