-- | Trait implementations, fast lexicographical comparisons, and ASCII helpers for `PursString`.
module Purust.CodeGen.Prelude.PursStringTraits
  ( pursStringTraitsSource
  ) where

import Prelude

pursStringTraitsSource :: String
pursStringTraitsSource =
  "impl std::default::Default for PursString {\n" <>
  "    #[inline(always)]\n" <>
  "    fn default() -> Self { Self::EMPTY }\n" <>
  "}\n" <>
  "impl std::ops::Deref for PursString {\n" <>
  "    type Target = str;\n" <>
  "    #[inline(always)]\n" <>
  "    fn deref(&self) -> &str { self.as_str() }\n" <>
  "}\n" <>
  "impl std::convert::AsRef<str> for PursString {\n" <>
  "    #[inline(always)]\n" <>
  "    fn as_ref(&self) -> &str { self.as_str() }\n" <>
  "}\n" <>
  "impl std::borrow::Borrow<str> for PursString {\n" <>
  "    #[inline(always)]\n" <>
  "    fn borrow(&self) -> &str { self.as_str() }\n" <>
  "}\n" <>
  "#[inline(never)]\n" <>
  "fn cmp_str_slow_from(ab: &[u8], bb: &[u8], mut i: usize) -> std::cmp::Ordering {\n" <>
  "    let al = ab.len();\n" <>
  "    let bl = bb.len();\n" <>
  "    let min_len = if al < bl { al } else { bl };\n" <>
  "    while i + 8 <= min_len {\n" <>
  "        let wa = u64::from_be_bytes(unsafe { std::ptr::read_unaligned(ab.as_ptr().add(i) as *const [u8; 8]) });\n" <>
  "        let wb = u64::from_be_bytes(unsafe { std::ptr::read_unaligned(bb.as_ptr().add(i) as *const [u8; 8]) });\n" <>
  "        if wa != wb {\n" <>
  "            return if wa < wb { std::cmp::Ordering::Less } else { std::cmp::Ordering::Greater };\n" <>
  "        }\n" <>
  "        i += 8;\n" <>
  "    }\n" <>
  "    if i + 4 <= min_len {\n" <>
  "        let wa = u32::from_be_bytes(unsafe { std::ptr::read_unaligned(ab.as_ptr().add(i) as *const [u8; 4]) });\n" <>
  "        let wb = u32::from_be_bytes(unsafe { std::ptr::read_unaligned(bb.as_ptr().add(i) as *const [u8; 4]) });\n" <>
  "        if wa != wb {\n" <>
  "            return if wa < wb { std::cmp::Ordering::Less } else { std::cmp::Ordering::Greater };\n" <>
  "        }\n" <>
  "        i += 4;\n" <>
  "    }\n" <>
  "    if i + 2 <= min_len {\n" <>
  "        let wa = u16::from_be_bytes(unsafe { std::ptr::read_unaligned(ab.as_ptr().add(i) as *const [u8; 2]) });\n" <>
  "        let wb = u16::from_be_bytes(unsafe { std::ptr::read_unaligned(bb.as_ptr().add(i) as *const [u8; 2]) });\n" <>
  "        if wa != wb {\n" <>
  "            return if wa < wb { std::cmp::Ordering::Less } else { std::cmp::Ordering::Greater };\n" <>
  "        }\n" <>
  "        i += 2;\n" <>
  "    }\n" <>
  "    if i < min_len {\n" <>
  "        let ai = unsafe { *ab.get_unchecked(i) };\n" <>
  "        let bi = unsafe { *bb.get_unchecked(i) };\n" <>
  "        if ai != bi {\n" <>
  "            return if ai < bi { std::cmp::Ordering::Less } else { std::cmp::Ordering::Greater };\n" <>
  "        }\n" <>
  "    }\n" <>
  "    al.cmp(&bl)\n" <>
  "}\n" <>
  "#[inline]\n" <>
  "pub fn cmp_str_fast(a: &str, b: &str) -> std::cmp::Ordering {\n" <>
  "    let ab = a.as_bytes();\n" <>
  "    let bb = b.as_bytes();\n" <>
  "    let al = ab.len();\n" <>
  "    let bl = bb.len();\n" <>
  "    if al == bl && ab.as_ptr() == bb.as_ptr() {\n" <>
  "        return std::cmp::Ordering::Equal;\n" <>
  "    }\n" <>
  "    if al >= 8 && bl >= 8 {\n" <>
  "        let wa = u64::from_be_bytes(unsafe { std::ptr::read_unaligned(ab.as_ptr() as *const [u8; 8]) });\n" <>
  "        let wb = u64::from_be_bytes(unsafe { std::ptr::read_unaligned(bb.as_ptr() as *const [u8; 8]) });\n" <>
  "        if wa != wb {\n" <>
  "            return if wa < wb { std::cmp::Ordering::Less } else { std::cmp::Ordering::Greater };\n" <>
  "        }\n" <>
  "        if al == 8 && bl == 8 {\n" <>
  "            return std::cmp::Ordering::Equal;\n" <>
  "        }\n" <>
  "        let min_len = if al < bl { al } else { bl };\n" <>
  "        if min_len <= 16 {\n" <>
  "            if min_len > 8 {\n" <>
  "                let off = min_len - 8;\n" <>
  "                let ta = u64::from_be_bytes(unsafe { std::ptr::read_unaligned(ab.as_ptr().add(off) as *const [u8; 8]) });\n" <>
  "                let tb = u64::from_be_bytes(unsafe { std::ptr::read_unaligned(bb.as_ptr().add(off) as *const [u8; 8]) });\n" <>
  "                if ta != tb { return if ta < tb { std::cmp::Ordering::Less } else { std::cmp::Ordering::Greater }; }\n" <>
  "            }\n" <>
  "            return al.cmp(&bl);\n" <>
  "        }\n" <>
  "        let wa1 = u64::from_be_bytes(unsafe { std::ptr::read_unaligned(ab.as_ptr().add(8) as *const [u8; 8]) });\n" <>
  "        let wb1 = u64::from_be_bytes(unsafe { std::ptr::read_unaligned(bb.as_ptr().add(8) as *const [u8; 8]) });\n" <>
  "        if wa1 != wb1 { return if wa1 < wb1 { std::cmp::Ordering::Less } else { std::cmp::Ordering::Greater }; }\n" <>
  "        if min_len <= 24 {\n" <>
  "            let off = min_len - 8;\n" <>
  "            let ta = u64::from_be_bytes(unsafe { std::ptr::read_unaligned(ab.as_ptr().add(off) as *const [u8; 8]) });\n" <>
  "            let tb = u64::from_be_bytes(unsafe { std::ptr::read_unaligned(bb.as_ptr().add(off) as *const [u8; 8]) });\n" <>
  "            if ta != tb { return if ta < tb { std::cmp::Ordering::Less } else { std::cmp::Ordering::Greater }; }\n" <>
  "            return al.cmp(&bl);\n" <>
  "        }\n" <>
  "        let wa2 = u64::from_be_bytes(unsafe { std::ptr::read_unaligned(ab.as_ptr().add(16) as *const [u8; 8]) });\n" <>
  "        let wb2 = u64::from_be_bytes(unsafe { std::ptr::read_unaligned(bb.as_ptr().add(16) as *const [u8; 8]) });\n" <>
  "        if wa2 != wb2 { return if wa2 < wb2 { std::cmp::Ordering::Less } else { std::cmp::Ordering::Greater }; }\n" <>
  "        return cmp_str_slow_from(ab, bb, 24);\n" <>
  "    }\n" <>
  "    if al >= 4 && bl >= 4 {\n" <>
  "        let wa = u32::from_be_bytes(unsafe { std::ptr::read_unaligned(ab.as_ptr() as *const [u8; 4]) });\n" <>
  "        let wb = u32::from_be_bytes(unsafe { std::ptr::read_unaligned(bb.as_ptr() as *const [u8; 4]) });\n" <>
  "        if wa != wb {\n" <>
  "            return if wa < wb { std::cmp::Ordering::Less } else { std::cmp::Ordering::Greater };\n" <>
  "        }\n" <>
  "        if al == 4 && bl == 4 {\n" <>
  "            return std::cmp::Ordering::Equal;\n" <>
  "        }\n" <>
  "        return cmp_str_slow_from(ab, bb, 4);\n" <>
  "    }\n" <>
  "    if al > 0 && bl > 0 {\n" <>
  "        let a0 = unsafe { *ab.get_unchecked(0) };\n" <>
  "        let b0 = unsafe { *bb.get_unchecked(0) };\n" <>
  "        if a0 != b0 {\n" <>
  "            return if a0 < b0 { std::cmp::Ordering::Less } else { std::cmp::Ordering::Greater };\n" <>
  "        }\n" <>
  "        if al == 1 && bl == 1 {\n" <>
  "            return std::cmp::Ordering::Equal;\n" <>
  "        }\n" <>
  "        return cmp_str_slow_from(ab, bb, 1);\n" <>
  "    }\n" <>
  "    al.cmp(&bl)\n" <>
  "}\n" <>
  "impl std::cmp::PartialEq for PursString {\n" <>
  "    #[inline(always)]\n" <>
  "    fn eq(&self, other: &Self) -> bool {\n" <>
  "        if ((self.tag_byte() | other.tag_byte()) & 0x80) == 0 {\n" <>
  "            let sr = unsafe { self.repr.inline };\n" <>
  "            let or = unsafe { other.repr.inline };\n" <>
  "            let a0 = u64::from_ne_bytes([sr[0], sr[1], sr[2], sr[3], sr[4], sr[5], sr[6], sr[7]]);\n" <>
  "            let b0 = u64::from_ne_bytes([or[0], or[1], or[2], or[3], or[4], or[5], or[6], or[7]]);\n" <>
  "            let a1 = u64::from_ne_bytes([sr[8], sr[9], sr[10], sr[11], sr[12], sr[13], sr[14], sr[15] & 0x3F]);\n" <>
  "            let b1 = u64::from_ne_bytes([or[8], or[9], or[10], or[11], or[12], or[13], or[14], or[15] & 0x3F]);\n" <>
  "            return a0 == b0 && a1 == b1;\n" <>
  "        }\n" <>
  "        let a = self.as_str().as_bytes();\n" <>
  "        let b = other.as_str().as_bytes();\n" <>
  "        if a.len() != b.len() { return false; }\n" <>
  "        if a.as_ptr() == b.as_ptr() { return true; }\n" <>
  "        a == b\n" <>
  "    }\n" <>
  "}\n" <>
  "impl std::cmp::Eq for PursString {}\n" <>
  "impl std::cmp::PartialEq<str> for PursString {\n" <>
  "    #[inline(always)]\n" <>
  "    fn eq(&self, other: &str) -> bool { self.as_str() == other }\n" <>
  "}\n" <>
  "impl std::cmp::PartialEq<&str> for PursString {\n" <>
  "    #[inline(always)]\n" <>
  "    fn eq(&self, other: &&str) -> bool { self.as_str() == *other }\n" <>
  "}\n" <>
  "impl std::cmp::PartialEq<String> for PursString {\n" <>
  "    #[inline(always)]\n" <>
  "    fn eq(&self, other: &String) -> bool { self.as_str() == other.as_str() }\n" <>
  "}\n" <>
  "impl std::cmp::PartialEq<PursString> for String {\n" <>
  "    #[inline(always)]\n" <>
  "    fn eq(&self, other: &PursString) -> bool { self.as_str() == other.as_str() }\n" <>
  "}\n" <>
  "impl std::cmp::PartialEq<PursString> for &str {\n" <>
  "    #[inline(always)]\n" <>
  "    fn eq(&self, other: &PursString) -> bool { *self == other.as_str() }\n" <>
  "}\n" <>
  "impl std::cmp::PartialEq<PursString> for str {\n" <>
  "    #[inline(always)]\n" <>
  "    fn eq(&self, other: &PursString) -> bool { self == other.as_str() }\n" <>
  "}\n" <>
  "impl std::cmp::PartialOrd for PursString {\n" <>
  "    #[inline(always)]\n" <>
  "    fn partial_cmp(&self, other: &Self) -> std::option::Option<std::cmp::Ordering> { std::option::Option::Some(std::cmp::Ord::cmp(self, other)) }\n" <>
  "}\n" <>
  "impl std::cmp::Ord for PursString {\n" <>
  "    #[inline(always)]\n" <>
  "    fn cmp(&self, other: &Self) -> std::cmp::Ordering {\n" <>
  "        if ((self.tag_byte() | other.tag_byte()) & 0x80) == 0 {\n" <>
  "            let sr = unsafe { self.repr.inline };\n" <>
  "            let or = unsafe { other.repr.inline };\n" <>
  "            let a0 = u64::from_be_bytes([sr[0], sr[1], sr[2], sr[3], sr[4], sr[5], sr[6], sr[7]]);\n" <>
  "            let b0 = u64::from_be_bytes([or[0], or[1], or[2], or[3], or[4], or[5], or[6], or[7]]);\n" <>
  "            if a0 != b0 { return if a0 < b0 { std::cmp::Ordering::Less } else { std::cmp::Ordering::Greater }; }\n" <>
  "            let a1 = u64::from_be_bytes([sr[8], sr[9], sr[10], sr[11], sr[12], sr[13], sr[14], 0]);\n" <>
  "            let b1 = u64::from_be_bytes([or[8], or[9], or[10], or[11], or[12], or[13], or[14], 0]);\n" <>
  "            if a1 != b1 { return if a1 < b1 { std::cmp::Ordering::Less } else { std::cmp::Ordering::Greater }; }\n" <>
  "            return (sr[15] & 0x3F).cmp(&(or[15] & 0x3F));\n" <>
  "        }\n" <>
  "        cmp_str_fast(self.as_str(), other.as_str())\n" <>
  "    }\n" <>
  "}\n" <>
  "impl PursString {\n" <>
  "    #[inline(always)]\n" <>
  "    pub fn cmp_tail_from8(&self, k: &str) -> std::cmp::Ordering {\n" <>
  "        let kb = k.as_bytes();\n" <>
  "        let klen = kb.len();\n" <>
  "        if self.is_inline() {\n" <>
  "            let sr = unsafe { self.repr.inline };\n" <>
  "            let slen = (sr[15] & 0x3F) as usize;\n" <>
  "            if slen < 8 || klen < 8 {\n" <>
  "                return slen.cmp(&klen);\n" <>
  "            }\n" <>
  "            let a1 = u64::from_be_bytes([sr[8], sr[9], sr[10], sr[11], sr[12], sr[13], sr[14], 0]);\n" <>
  "            let b1 = if klen >= 15 {\n" <>
  "                u64::from_be_bytes(unsafe { [*kb.get_unchecked(8), *kb.get_unchecked(9), *kb.get_unchecked(10), *kb.get_unchecked(11), *kb.get_unchecked(12), *kb.get_unchecked(13), *kb.get_unchecked(14), 0] })\n" <>
  "            } else {\n" <>
  "                let mut tb = [0u8; 8];\n" <>
  "                unsafe { std::ptr::copy_nonoverlapping(kb.as_ptr().add(8), tb.as_mut_ptr(), klen - 8); }\n" <>
  "                u64::from_be_bytes(tb)\n" <>
  "            };\n" <>
  "            if a1 != b1 {\n" <>
  "                return if a1 < b1 { std::cmp::Ordering::Less } else { std::cmp::Ordering::Greater };\n" <>
  "            }\n" <>
  "            return slen.cmp(&klen);\n" <>
  "        }\n" <>
  "        let sb = self.as_str().as_bytes();\n" <>
  "        let slen = sb.len();\n" <>
  "        if slen < 8 || klen < 8 {\n" <>
  "            return slen.cmp(&klen);\n" <>
  "        }\n" <>
  "        if slen == klen && sb.as_ptr() == kb.as_ptr() {\n" <>
  "            return std::cmp::Ordering::Equal;\n" <>
  "        }\n" <>
  "        let min_len = if slen < klen { slen } else { klen };\n" <>
  "        if min_len <= 16 {\n" <>
  "            if min_len > 8 {\n" <>
  "                let off = min_len - 8;\n" <>
  "                let ta = u64::from_be_bytes(unsafe { std::ptr::read_unaligned(sb.as_ptr().add(off) as *const [u8; 8]) });\n" <>
  "                let tb = u64::from_be_bytes(unsafe { std::ptr::read_unaligned(kb.as_ptr().add(off) as *const [u8; 8]) });\n" <>
  "                if ta != tb { return if ta < tb { std::cmp::Ordering::Less } else { std::cmp::Ordering::Greater }; }\n" <>
  "            }\n" <>
  "            return slen.cmp(&klen);\n" <>
  "        }\n" <>
  "        let wa1 = u64::from_be_bytes(unsafe { std::ptr::read_unaligned(sb.as_ptr().add(8) as *const [u8; 8]) });\n" <>
  "        let wb1 = u64::from_be_bytes(unsafe { std::ptr::read_unaligned(kb.as_ptr().add(8) as *const [u8; 8]) });\n" <>
  "        if wa1 != wb1 { return if wa1 < wb1 { std::cmp::Ordering::Less } else { std::cmp::Ordering::Greater }; }\n" <>
  "        if min_len <= 24 {\n" <>
  "            let off = min_len - 8;\n" <>
  "            let ta = u64::from_be_bytes(unsafe { std::ptr::read_unaligned(sb.as_ptr().add(off) as *const [u8; 8]) });\n" <>
  "            let tb = u64::from_be_bytes(unsafe { std::ptr::read_unaligned(kb.as_ptr().add(off) as *const [u8; 8]) });\n" <>
  "            if ta != tb { return if ta < tb { std::cmp::Ordering::Less } else { std::cmp::Ordering::Greater }; }\n" <>
  "            return slen.cmp(&klen);\n" <>
  "        }\n" <>
  "        let wa2 = u64::from_be_bytes(unsafe { std::ptr::read_unaligned(sb.as_ptr().add(16) as *const [u8; 8]) });\n" <>
  "        let wb2 = u64::from_be_bytes(unsafe { std::ptr::read_unaligned(kb.as_ptr().add(16) as *const [u8; 8]) });\n" <>
  "        if wa2 != wb2 { return if wa2 < wb2 { std::cmp::Ordering::Less } else { std::cmp::Ordering::Greater }; }\n" <>
  "        cmp_str_slow_from(sb, kb, 24)\n" <>
  "    }\n" <>
  "}\n" <>
  "impl std::hash::Hash for PursString {\n" <>
  "    #[inline(always)]\n" <>
  "    fn hash<H: std::hash::Hasher>(&self, state: &mut H) { std::hash::Hash::hash(self.as_str(), state); }\n" <>
  "}\n" <>
  "impl std::fmt::Display for PursString {\n" <>
  "    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result { f.write_str(self.as_str()) }\n" <>
  "}\n" <>
  "impl std::fmt::Debug for PursString {\n" <>
  "    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result { std::fmt::Debug::fmt(self.as_str(), f) }\n" <>
  "}\n" <>
  "impl std::convert::From<&str> for PursString {\n" <>
  "    #[inline(always)]\n" <>
  "    fn from(s: &str) -> Self { Self::from_str_slice(s) }\n" <>
  "}\n" <>
  "impl std::convert::From<String> for PursString {\n" <>
  "    #[inline(always)]\n" <>
  "    fn from(s: String) -> Self { Self::from_std_string(s) }\n" <>
  "}\n" <>
  "impl std::convert::From<PursString> for String {\n" <>
  "    #[inline(always)]\n" <>
  "    fn from(s: PursString) -> Self { s.into_std_string() }\n" <>
  "}\n" <>
  "#[inline]\n" <>
  "pub fn str_cp_take_purs(count: i64, s: PursString) -> PursString {\n" <>
  "    if count <= 0 { return PursString::EMPTY; }\n" <>
  "    if s.is_ascii_fast() { return s.take_cu(count); }\n" <>
  "    let pos = str_cp_take_slice(count, s.as_str()).len();\n" <>
  "    PursString::from_str_slice(&s.as_str()[..pos])\n" <>
  "}\n" <>
  "#[inline]\n" <>
  "pub fn purust_ascii_to_lower_purs(s: &str) -> PursString {\n" <>
  "    let bytes = s.as_bytes();\n" <>
  "    if bytes.len() <= PURS_STR_INLINE_CAP {\n" <>
  "        let mut raw = [0u8; 16];\n" <>
  "        for (i, &b) in bytes.iter().enumerate() { raw[i] = b.to_ascii_lowercase(); }\n" <>
  "        raw[15] = (bytes.len() as u8) | 0x40;\n" <>
  "        return PursString { repr: PursStringRepr { inline: raw }, _marker: std::marker::PhantomData };\n" <>
  "    }\n" <>
  "    PursString::from_std_string(purust_ascii_to_lower(s))\n" <>
  "}\n" <>
  "#[inline]\n" <>
  "pub fn purust_ascii_to_upper_purs(s: &str) -> PursString {\n" <>
  "    let bytes = s.as_bytes();\n" <>
  "    if bytes.len() <= PURS_STR_INLINE_CAP {\n" <>
  "        let mut raw = [0u8; 16];\n" <>
  "        for (i, &b) in bytes.iter().enumerate() { raw[i] = b.to_ascii_uppercase(); }\n" <>
  "        raw[15] = (bytes.len() as u8) | 0x40;\n" <>
  "        return PursString { repr: PursStringRepr { inline: raw }, _marker: std::marker::PhantomData };\n" <>
  "    }\n" <>
  "    PursString::from_std_string(purust_ascii_to_upper(s))\n" <>
  "}\n\n"
