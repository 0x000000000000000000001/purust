-- | Trait implementations and ASCII case helpers for `PursString` in `purust_core`.
module Purust.CodeGen.Prelude.PursStringTraits
  ( pursStringTraitsSource
  ) where

import Prelude

pursStringTraitsSource :: String
pursStringTraitsSource =
  "impl std::clone::Clone for PursString {\n" <>
  "    #[inline(always)]\n" <>
  "    fn clone(&self) -> Self {\n" <>
  "        if self.is_shared_slice() || self.is_large() {\n" <>
  "            let ptr = self.ptr_raw() as *mut u8;\n" <>
  "            unsafe { perceus_ptr::inc_raw_u32(ptr); }\n" <>
  "        }\n" <>
  "        Self { raw: self.raw, _marker: std::marker::PhantomData }\n" <>
  "    }\n" <>
  "}\n" <>
  "impl std::ops::Drop for PursString {\n" <>
  "    #[inline(always)]\n" <>
  "    fn drop(&mut self) {\n" <>
  "        if self.is_shared_slice() || self.is_large() {\n" <>
  "            let ptr = self.ptr_raw() as *mut u8;\n" <>
  "            unsafe {\n" <>
  "                if !perceus_ptr::dec_shared_raw_u32(ptr) {\n" <>
  "                    perceus_ptr::PerceusPtr::<PursStrBuf>::drop_unique_raw(ptr);\n" <>
  "                }\n" <>
  "            }\n" <>
  "        }\n" <>
  "    }\n" <>
  "}\n" <>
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
  "impl std::cmp::PartialEq for PursString {\n" <>
  "    #[inline(always)]\n" <>
  "    fn eq(&self, other: &Self) -> bool { self.as_str() == other.as_str() }\n" <>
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
  "    fn cmp(&self, other: &Self) -> std::cmp::Ordering { std::cmp::Ord::cmp(self.as_str(), other.as_str()) }\n" <>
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
  "        return PursString { raw, _marker: std::marker::PhantomData };\n" <>
  "    }\n" <>
  "    PursString::from_ascii_owned(purust_ascii_to_lower(s))\n" <>
  "}\n" <>
  "#[inline]\n" <>
  "pub fn purust_ascii_to_upper_purs(s: &str) -> PursString {\n" <>
  "    let bytes = s.as_bytes();\n" <>
  "    if bytes.len() <= PURS_STR_INLINE_CAP {\n" <>
  "        let mut raw = [0u8; 16];\n" <>
  "        for (i, &b) in bytes.iter().enumerate() { raw[i] = b.to_ascii_uppercase(); }\n" <>
  "        raw[15] = (bytes.len() as u8) | 0x40;\n" <>
  "        return PursString { raw, _marker: std::marker::PhantomData };\n" <>
  "    }\n" <>
  "    PursString::from_ascii_owned(purust_ascii_to_upper(s))\n" <>
  "}\n\n"
