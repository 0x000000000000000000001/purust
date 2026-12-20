-- | Static Rust runtime helpers for UTF-16 string search (`indexOf`, `indexOf'`, `lastIndexOf`, `lastIndexOf'`).
module Purust.CodeGen.Prelude.StringSearch
  ( stringSearchRuntimeSource
  ) where

import Prelude

stringSearchRuntimeSource :: String
stringSearchRuntimeSource =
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
  "#[inline]\n" <>
  "pub fn purust_str_index_of_ascii_opt(pat: &str, s: &str, is_ascii: bool) -> Option<i64> {\n" <>
  "    let found = purust_str_find_bytes(s.as_bytes(), pat.as_bytes())?;\n" <>
  "    if is_ascii { return Some(found as i64); }\n" <>
  "    let prefix = &s[..found];\n" <>
  "    Some(if prefix.is_ascii() { found as i64 } else { prefix.chars().count() as i64 })\n" <>
  "}\n" <>
  "#[inline]\n" <>
  "pub fn purust_str_index_of_val_opt(pat: &str, s: &crate::Value) -> Option<i64> {\n" <>
  "    let text = s.unwrap_string_ref();\n" <>
  "    purust_str_index_of_ascii_opt(pat, text, s.str_is_ascii_fast())\n" <>
  "}\n" <>
  "#[inline]\n" <>
  "pub fn purust_str_index_of_at_ascii_opt(pat: &str, start: i64, s: &str, is_ascii: bool) -> Option<i64> {\n" <>
  "    if start < 0 { return None; }\n" <>
  "    let start_u = start as usize;\n" <>
  "    if is_ascii {\n" <>
  "        if start_u > s.len() { return None; }\n" <>
  "        let found = purust_str_find_bytes(&s.as_bytes()[start_u..], pat.as_bytes())?;\n" <>
  "        return Some((start_u + found) as i64);\n" <>
  "    }\n" <>
  "    if start_u == 0 { return purust_str_index_of_opt(pat, s); }\n" <>
  "    let offset = if start_u <= s.len() && s.as_bytes()[..start_u].is_ascii() {\n" <>
  "        start_u\n" <>
  "    } else {\n" <>
  "        let mut off = s.len();\n" <>
  "        let mut count = 0usize;\n" <>
  "        for (idx, _) in s.char_indices() {\n" <>
  "            if count == start_u { off = idx; break; }\n" <>
  "            count += 1;\n" <>
  "        }\n" <>
  "        if count < start_u { return None; }\n" <>
  "        off\n" <>
  "    };\n" <>
  "    let found = purust_str_find_bytes(&s.as_bytes()[offset..], pat.as_bytes())?;\n" <>
  "    let mid = &s[offset..offset + found];\n" <>
  "    Some((start_u + if mid.is_ascii() { found } else { mid.chars().count() }) as i64)\n" <>
  "}\n" <>
  "#[inline]\n" <>
  "pub fn purust_str_index_of_at_opt(pat: &str, start: i64, s: &str) -> Option<i64> {\n" <>
  "    purust_str_index_of_at_ascii_opt(pat, start, s, false)\n" <>
  "}\n" <>
  "#[inline]\n" <>
  "pub fn purust_str_index_of_at_val_opt(pat: &str, start: i64, s: &crate::Value) -> Option<i64> {\n" <>
  "    let text = s.unwrap_string_ref();\n" <>
  "    purust_str_index_of_at_ascii_opt(pat, start, text, s.str_is_ascii_fast())\n" <>
  "}\n" <>
  "#[inline]\n" <>
  "pub fn purust_str_last_index_of_ascii_opt(pat: &str, s: &str, is_ascii: bool) -> Option<i64> {\n" <>
  "    let found = s.rfind(pat)?;\n" <>
  "    if is_ascii { return Some(found as i64); }\n" <>
  "    let prefix = &s[..found];\n" <>
  "    Some(if prefix.is_ascii() { found as i64 } else { prefix.chars().count() as i64 })\n" <>
  "}\n" <>
  "#[inline]\n" <>
  "pub fn purust_str_last_index_of_opt(pat: &str, s: &str) -> Option<i64> {\n" <>
  "    purust_str_last_index_of_ascii_opt(pat, s, false)\n" <>
  "}\n" <>
  "#[inline]\n" <>
  "pub fn purust_str_last_index_of_val_opt(pat: &str, s: &crate::Value) -> Option<i64> {\n" <>
  "    let text = s.unwrap_string_ref();\n" <>
  "    purust_str_last_index_of_ascii_opt(pat, text, s.str_is_ascii_fast())\n" <>
  "}\n" <>
  "#[inline]\n" <>
  "pub fn purust_str_last_index_of_at_ascii_opt(pat: &str, start: i64, s: &str, is_ascii: bool) -> Option<i64> {\n" <>
  "    if start <= 0 { return if s.starts_with(pat) { Some(0) } else { None }; }\n" <>
  "    let start_u = start as usize;\n" <>
  "    if is_ascii {\n" <>
  "        let limit = start_u.min(s.len());\n" <>
  "        if pat.is_empty() { return Some(limit as i64); }\n" <>
  "        if pat.len() > s.len() { return None; }\n" <>
  "        let end = limit.saturating_add(pat.len()).min(s.len());\n" <>
  "        return s[..end].rfind(pat).map(|i| i as i64);\n" <>
  "    }\n" <>
  "    if pat.is_empty() {\n" <>
  "        let len = if s.is_ascii() { s.len() } else { s.chars().count() };\n" <>
  "        return Some(start_u.min(len) as i64);\n" <>
  "    }\n" <>
  "    if pat.len() > s.len() { return None; }\n" <>
  "    let limit_byte = if start_u < s.len() && s.as_bytes()[..=start_u].is_ascii() {\n" <>
  "        Some(start_u)\n" <>
  "    } else {\n" <>
  "        s.char_indices().nth(start_u).map(|(off, _)| off)\n" <>
  "    };\n" <>
  "    let found = match limit_byte {\n" <>
  "        None => s.rfind(pat)?,\n" <>
  "        Some(lb) => {\n" <>
  "            let mut end = lb.saturating_add(pat.len()).min(s.len());\n" <>
  "            while !s.is_char_boundary(end) { end -= 1; }\n" <>
  "            s[..end].rfind(pat)?\n" <>
  "        }\n" <>
  "    };\n" <>
  "    let prefix = &s[..found];\n" <>
  "    Some(if prefix.is_ascii() { found as i64 } else { prefix.chars().count() as i64 })\n" <>
  "}\n" <>
  "#[inline]\n" <>
  "pub fn purust_str_last_index_of_at_opt(pat: &str, start: i64, s: &str) -> Option<i64> {\n" <>
  "    purust_str_last_index_of_at_ascii_opt(pat, start, s, false)\n" <>
  "}\n" <>
  "#[inline]\n" <>
  "pub fn purust_str_last_index_of_at_val_opt(pat: &str, start: i64, s: &crate::Value) -> Option<i64> {\n" <>
  "    let text = s.unwrap_string_ref();\n" <>
  "    purust_str_last_index_of_at_ascii_opt(pat, start, text, s.str_is_ascii_fast())\n" <>
  "}\n"
