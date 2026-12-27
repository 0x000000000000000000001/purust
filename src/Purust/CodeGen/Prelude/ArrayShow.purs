-- | Runtime array snoc and Show formatting helpers embedded into `purust_core`.
module Purust.CodeGen.Prelude.ArrayShow
  ( arrayAndShowRuntimeSource
  , thunkAndRecordASource
  ) where

import Prelude
import Purust.CodeGen.Prelude.FloatFormat (floatFormatRuntimeSource)

arrayAndShowRuntimeSource :: String
arrayAndShowRuntimeSource =
  "#[inline(always)]\npub fn empty_array() -> UnknownType {\n" <>
  "    Value::EmptyArray\n" <>
  "}\n\n" <>
  "#[inline]\npub fn purust_array_snoc(mut arr: UnknownType, item: UnknownType) -> UnknownType {\n" <>
  "    match &mut arr {\n" <>
  "        Value::EmptyArray => match item {\n" <>
  "            Value::Int(n) => if n >= (i32::MIN as i64) && n <= (i32::MAX as i64) { Value::Int32Array(perceus_ptr::PerceusPtr::new(vec![n as i32])) } else { Value::IntArray(perceus_ptr::PerceusPtr::new(vec![n])) },\n" <>
  "            Value::Number(f) => Value::NumberArray(perceus_ptr::PerceusPtr::new(vec![f])),\n" <>
  "            Value::Float32(f) => Value::Float32Array(perceus_ptr::PerceusPtr::new(vec![f])),\n" <>
  "            other => Value::Array(perceus_ptr::PerceusPtr::new(vec![other])),\n" <>
  "        }\n" <>
  "        Value::Array(v) => {\n" <>
  "            if !v.is_empty() {\n" <>
  "                if let Some(vec) = perceus_ptr::PerceusPtr::get_mut(v) {\n" <>
  "                    vec.push(item);\n" <>
  "                    return arr;\n" <>
  "                }\n" <>
  "            }\n" <>
  "            purust_array_snoc_slow(arr, item)\n" <>
  "        }\n" <>
  "        Value::ByteArray(v) => {\n" <>
  "            if let Value::Int(n) = item {\n" <>
  "                if (0..=255).contains(&n) {\n" <>
  "                    if let Some(vec) = perceus_ptr::PerceusPtr::get_mut(v) {\n" <>
  "                        vec.push(n as u8);\n" <>
  "                        return arr;\n" <>
  "                    }\n" <>
  "                }\n" <>
  "            }\n" <>
  "            purust_array_snoc_slow(arr, item)\n" <>
  "        }\n" <>
  "        Value::Int32Array(v) => {\n" <>
  "            if let Value::Int(n) = item {\n" <>
  "                if n >= (i32::MIN as i64) && n <= (i32::MAX as i64) {\n" <>
  "                    if let Some(vec) = perceus_ptr::PerceusPtr::get_mut(v) {\n" <>
  "                        vec.push(n as i32);\n" <>
  "                        return arr;\n" <>
  "                    }\n" <>
  "                }\n" <>
  "            }\n" <>
  "            purust_array_snoc_slow(arr, item)\n" <>
  "        }\n" <>
  "        _ => purust_array_snoc_slow(arr, item),\n" <>
  "    }\n" <>
  "}\n\n" <>
  "#[cold]\n#[inline(never)]\nfn purust_array_snoc_slow(mut arr: UnknownType, item: UnknownType) -> UnknownType {\n" <>
  "    match &mut arr {\n" <>
  "        Value::ByteArray(v) => match item {\n" <>
  "            Value::Int(n) => {\n" <>
  "                if (0..=255).contains(&n) {\n" <>
  "                    perceus_ptr::PerceusPtr::make_mut(v).push(n as u8);\n" <>
  "                    arr\n" <>
  "                } else if n >= (i32::MIN as i64) && n <= (i32::MAX as i64) {\n" <>
  "                    let mut out = Vec::with_capacity(v.len() + 1);\n" <>
  "                    out.extend(v.iter().map(|&x| x as i32));\n" <>
  "                    out.push(n as i32);\n" <>
  "                    Value::Int32Array(perceus_ptr::PerceusPtr::new(out))\n" <>
  "                } else {\n" <>
  "                    let mut out = Vec::with_capacity(v.len() + 1);\n" <>
  "                    out.extend(v.iter().map(|&x| x as i64));\n" <>
  "                    out.push(n);\n" <>
  "                    Value::IntArray(perceus_ptr::PerceusPtr::new(out))\n" <>
  "                }\n" <>
  "            }\n" <>
  "            other => {\n" <>
  "                let mut out = Vec::with_capacity(v.len() + 1);\n" <>
  "                out.extend(v.iter().map(|&x| Value::Int(x as i64)));\n" <>
  "                out.push(other);\n" <>
  "                Value::Array(perceus_ptr::PerceusPtr::new(out))\n" <>
  "            }\n" <>
  "        }\n" <>
  "        Value::Int32Array(v) => match item {\n" <>
  "            Value::Int(n) => {\n" <>
  "                if n >= (i32::MIN as i64) && n <= (i32::MAX as i64) {\n" <>
  "                    perceus_ptr::PerceusPtr::make_mut(v).push(n as i32);\n" <>
  "                    arr\n" <>
  "                } else {\n" <>
  "                    let mut out = Vec::with_capacity(v.len() + 1);\n" <>
  "                    out.extend(v.iter().map(|&x| x as i64));\n" <>
  "                    out.push(n);\n" <>
  "                    Value::IntArray(perceus_ptr::PerceusPtr::new(out))\n" <>
  "                }\n" <>
  "            }\n" <>
  "            other => {\n" <>
  "                let mut out = Vec::with_capacity(v.len() + 1);\n" <>
  "                out.extend(v.iter().map(|&x| Value::Int(x as i64)));\n" <>
  "                out.push(other);\n" <>
  "                Value::Array(perceus_ptr::PerceusPtr::new(out))\n" <>
  "            }\n" <>
  "        }\n" <>
  "        Value::IntArray(v) => match item {\n" <>
  "            Value::Int(n) => { perceus_ptr::PerceusPtr::make_mut(v).push(n); arr }\n" <>
  "            other => {\n" <>
  "                let mut out = Vec::with_capacity(v.len() + 1);\n" <>
  "                out.extend(v.iter().map(|&x| Value::Int(x)));\n" <>
  "                out.push(other);\n" <>
  "                Value::Array(perceus_ptr::PerceusPtr::new(out))\n" <>
  "            }\n" <>
  "        }\n" <>
  "        Value::NumberArray(v) => match item {\n" <>
  "            Value::Number(f) => { perceus_ptr::PerceusPtr::make_mut(v).push(f); arr }\n" <>
  "            other => {\n" <>
  "                let mut out = Vec::with_capacity(v.len() + 1);\n" <>
  "                out.extend(v.iter().map(|&x| Value::Number(x)));\n" <>
  "                out.push(other);\n" <>
  "                Value::Array(perceus_ptr::PerceusPtr::new(out))\n" <>
  "            }\n" <>
  "        }\n" <>
  "        Value::EmptyArray => match item {\n" <>
  "            Value::Int(n) => if n >= (i32::MIN as i64) && n <= (i32::MAX as i64) { Value::Int32Array(perceus_ptr::PerceusPtr::new(vec![n as i32])) } else { Value::IntArray(perceus_ptr::PerceusPtr::new(vec![n])) },\n" <>
  "            Value::Number(f) => Value::NumberArray(perceus_ptr::PerceusPtr::new(vec![f])),\n" <>
  "            Value::Float32(f) => Value::Float32Array(perceus_ptr::PerceusPtr::new(vec![f])),\n" <>
  "            other => Value::Array(perceus_ptr::PerceusPtr::new(vec![other])),\n" <>
  "        }\n" <>
  "        Value::Float32Array(v) => match item {\n" <>
  "            Value::Float32(f) => { perceus_ptr::PerceusPtr::make_mut(v).push(f); arr }\n" <>
  "            other => {\n" <>
  "                let mut out = Vec::with_capacity(v.len() + 1);\n" <>
  "                out.extend(v.iter().map(|&x| Value::Float32(x)));\n" <>
  "                out.push(other);\n" <>
  "                Value::Array(perceus_ptr::PerceusPtr::new(out))\n" <>
  "            }\n" <>
  "        }\n" <>
  "        Value::Array(v) => {\n" <>
  "            if v.is_empty() {\n" <>
  "                match item {\n" <>
  "                    Value::Int(n) => if n >= (i32::MIN as i64) && n <= (i32::MAX as i64) { Value::Int32Array(perceus_ptr::PerceusPtr::new(vec![n as i32])) } else { Value::IntArray(perceus_ptr::PerceusPtr::new(vec![n])) },\n" <>
  "                    Value::Number(f) => Value::NumberArray(perceus_ptr::PerceusPtr::new(vec![f])),\n" <>
  "                    Value::Float32(f) => Value::Float32Array(perceus_ptr::PerceusPtr::new(vec![f])),\n" <>
  "                    other => { perceus_ptr::PerceusPtr::make_mut(v).push(other); arr }\n" <>
  "                }\n" <>
  "            } else { perceus_ptr::PerceusPtr::make_mut(v).push(item); arr }\n" <>
  "        }\n" <>
  "        _ => {\n" <>
  "            let mut out = Vec::with_capacity(arr.array_len() + 1);\n" <>
  "            out.extend(arr.array_iter());\n" <>
  "            out.push(item);\n" <>
  "            Value::Array(perceus_ptr::PerceusPtr::new(out))\n" <>
  "        }\n" <>
  "    }\n" <>
  "}\n\n" <>
  "#[inline]\npub fn purust_array_into_int32_vec(v: UnknownType) -> Vec<i32> {\n" <>
  "    let mut this = std::mem::ManuallyDrop::new(v);\n" <>
  "    match &mut *this {\n" <>
  "        Value::EmptyArray => Vec::new(),\n" <>
  "        Value::ByteArray(rc) => { let out = rc.iter().map(|&x| x as i32).collect(); drop(std::mem::ManuallyDrop::into_inner(this)); out }\n" <>
  "        Value::Int32Array(rc) => perceus_ptr::PerceusPtr::try_unwrap(unsafe { std::ptr::read(rc) }).unwrap_or_else(|r| (*r).clone()),\n" <>
  "        Value::IntArray(rc) => { let out = rc.iter().map(|&x| x as i32).collect(); drop(std::mem::ManuallyDrop::into_inner(this)); out }\n" <>
  "        Value::NativeArray(rc) => {\n" <>
  "            let out = if let Some(sl) = rc.lazy_i32_slice() { sl.to_vec() } else { (0..rc.len()).map(|i| native_array_item(rc, i).unwrap_int() as i32).collect() };\n" <>
  "            drop(std::mem::ManuallyDrop::into_inner(this));\n" <>
  "            out\n" <>
  "        }\n" <>
  "        Value::Array(rc) => { let out = rc.iter().map(|x| x.unwrap_int() as i32).collect(); drop(std::mem::ManuallyDrop::into_inner(this)); out }\n" <>
  "        _ => std::mem::ManuallyDrop::into_inner(this).array_iter().map(|x| x.unwrap_int() as i32).collect(),\n" <>
  "    }\n" <>
  "}\n\n" <>
  "#[inline]\npub fn purust_array_into_number_vec(v: UnknownType) -> Vec<f64> {\n" <>
  "    let mut this = std::mem::ManuallyDrop::new(v);\n" <>
  "    match &mut *this {\n" <>
  "        Value::EmptyArray => Vec::new(),\n" <>
  "        Value::NumberArray(rc) => perceus_ptr::PerceusPtr::try_unwrap(unsafe { std::ptr::read(rc) }).unwrap_or_else(|r| (*r).clone()),\n" <>
  "        Value::Array(rc) => { let out = rc.iter().map(|x| x.unwrap_number()).collect(); drop(std::mem::ManuallyDrop::into_inner(this)); out }\n" <>
  "        _ => std::mem::ManuallyDrop::into_inner(this).array_iter().map(|x| x.unwrap_number()).collect(),\n" <>
  "    }\n" <>
  "}\n\n" <>
  "#[inline]\npub fn purust_array_into_float32_vec(v: UnknownType) -> Vec<f32> {\n" <>
  "    let mut this = std::mem::ManuallyDrop::new(v);\n" <>
  "    match &mut *this {\n" <>
  "        Value::EmptyArray => Vec::new(),\n" <>
  "        Value::Float32Array(rc) => perceus_ptr::PerceusPtr::try_unwrap(unsafe { std::ptr::read(rc) }).unwrap_or_else(|r| (*r).clone()),\n" <>
  "        Value::NativeArray(rc) => {\n" <>
  "            let out = if let Some(sl) = rc.lazy_f32_slice() { sl.to_vec() } else { (0..rc.len()).map(|i| native_array_item(rc, i).unwrap_float32()).collect() };\n" <>
  "            drop(std::mem::ManuallyDrop::into_inner(this));\n" <>
  "            out\n" <>
  "        }\n" <>
  "        Value::Array(rc) => { let out = rc.iter().map(|x| x.unwrap_float32()).collect(); drop(std::mem::ManuallyDrop::into_inner(this)); out }\n" <>
  "        _ => std::mem::ManuallyDrop::into_inner(this).array_iter().map(|x| x.unwrap_float32()).collect(),\n" <>
  "    }\n" <>
  "}\n\n" <>
  "#[inline]\npub fn purust_array_into_bool_vec(v: UnknownType) -> Vec<bool> {\n" <>
  "    match &v {\n" <>
  "        Value::Array(rc) => rc.iter().map(|x| x.unwrap_bool()).collect(),\n" <>
  "        _ => v.array_iter().map(|x| x.unwrap_bool()).collect(),\n" <>
  "    }\n" <>
  "}\n\n" <>
  "#[inline]\npub fn purust_array_into_boxed_vec(v: UnknownType) -> Vec<UnknownType> {\n" <>
  "    let mut this = std::mem::ManuallyDrop::new(v);\n" <>
  "    match &mut *this {\n" <>
  "        Value::EmptyArray => Vec::new(),\n" <>
  "        Value::Array(rc) => perceus_ptr::PerceusPtr::try_unwrap(unsafe { std::ptr::read(rc) }).unwrap_or_else(|r| (*r).clone()),\n" <>
  "        Value::ByteArray(rc) => { let out = rc.iter().map(|&x| Value::Int(x as i64)).collect(); drop(std::mem::ManuallyDrop::into_inner(this)); out }\n" <>
  "        Value::Int32Array(rc) => { let out = rc.iter().map(|&x| Value::Int(x as i64)).collect(); drop(std::mem::ManuallyDrop::into_inner(this)); out }\n" <>
  "        Value::IntArray(rc) => { let out = rc.iter().map(|&x| Value::Int(x)).collect(); drop(std::mem::ManuallyDrop::into_inner(this)); out }\n" <>
  "        Value::NumberArray(rc) => { let out = rc.iter().map(|&x| Value::Number(x)).collect(); drop(std::mem::ManuallyDrop::into_inner(this)); out }\n" <>
  "        Value::Float32Array(rc) => { let out = rc.iter().map(|&x| Value::Float32(x)).collect(); drop(std::mem::ManuallyDrop::into_inner(this)); out }\n" <>
  "        _ => std::mem::ManuallyDrop::into_inner(this).array_iter().collect(),\n" <>
  "    }\n" <>
  "}\n\n" <>
  "#[inline]\npub fn purust_show_int_into(out: &mut String, mut n: i64) {\n" <>
  "    if n == 0 { out.push('0'); return; }\n" <>
  "    let mut buf = [0u8; 24];\n" <>
  "    let mut i = buf.len();\n" <>
  "    let neg = n < 0;\n" <>
  "    let mut u = if neg { n.wrapping_neg() as u64 } else { n as u64 };\n" <>
  "    while u > 0 { i -= 1; buf[i] = b'0' + (u % 10) as u8; u /= 10; }\n" <>
  "    if neg { i -= 1; buf[i] = b'-'; }\n" <>
  "    out.push_str(unsafe { std::str::from_utf8_unchecked(&buf[i..]) });\n" <>
  "}\n\n" <>
  "#[inline]\npub fn purust_show_int_purs_string(n: i64) -> PursString {\n" <>
  "    if n == 0 { return const { PursString::from_static_inline_ascii(\"0\") }; }\n" <>
  "    let mut buf = [0u8; 24];\n" <>
  "    let mut i = buf.len();\n" <>
  "    let neg = n < 0;\n" <>
  "    let mut u = if neg { n.wrapping_neg() as u64 } else { n as u64 };\n" <>
  "    while u > 0 { i -= 1; buf[i] = b'0' + (u % 10) as u8; u /= 10; }\n" <>
  "    if neg { i -= 1; buf[i] = b'-'; }\n" <>
  "    PursString::from_ascii_bytes(&buf[i..])\n" <>
  "}\n\n" <>
  "#[inline(always)]\npub fn purust_push_short_ascii<const N: usize>(out: &mut String, bytes: &[u8; N]) {\n" <>
  "    let v = unsafe { out.as_mut_vec() };\n" <>
  "    let len = v.len();\n" <>
  "    if v.capacity() - len < N {\n" <>
  "        v.reserve(N);\n" <>
  "    }\n" <>
  "    unsafe {\n" <>
  "        std::ptr::copy_nonoverlapping(bytes.as_ptr(), v.as_mut_ptr().add(len), N);\n" <>
  "        v.set_len(len + N);\n" <>
  "    }\n" <>
  "}\n\n" <>
  "#[inline(always)]\npub fn purust_show_bool_into(out: &mut String, b: bool) {\n" <>
  "    if b { purust_push_short_ascii(out, b\"true\"); } else { purust_push_short_ascii(out, b\"false\"); }\n" <>
  "}\n\n" <>
  "#[inline]\nfn purust_show_escape_code(code: u16) -> Option<&'static str> {\n" <>
  "    match code {\n" <>
  "        7 => Some(\"\\\\a\"), 8 => Some(\"\\\\b\"), 9 => Some(\"\\\\t\"),\n" <>
  "        10 => Some(\"\\\\n\"), 11 => Some(\"\\\\v\"), 12 => Some(\"\\\\f\"),\n" <>
  "        13 => Some(\"\\\\r\"), _ => None,\n" <>
  "    }\n" <>
  "}\n\n" <>
  "const PURUST_SHOW_ESC_LUT: [u8; 256] = {\n" <>
  "    let mut t = [0u8; 256];\n" <>
  "    let mut i = 0usize;\n" <>
  "    while i < 0x20 { t[i] = 0xFF; i += 1; }\n" <>
  "    t[7] = b'a'; t[8] = b'b'; t[9] = b't'; t[10] = b'n';\n" <>
  "    t[11] = b'v'; t[12] = b'f'; t[13] = b'r';\n" <>
  "    t[b'\"' as usize] = b'\"';\n" <>
  "    t[b'\\\\' as usize] = b'\\\\';\n" <>
  "    t[0x7f] = 0xFF;\n" <>
  "    let mut j = 0x80usize;\n" <>
  "    while j < 256 { t[j] = 0xFE; j += 1; }\n" <>
  "    t\n" <>
  "};\n\n" <>
  "#[cold]\n#[inline(never)]\nfn purust_show_string_slow(out: &mut String, s: &str, bytes: &[u8], i: &mut usize, tag: u8) {\n" <>
  "    let idx = *i;\n" <>
  "    if tag == 0xFE {\n" <>
  "        let ch = s[idx..].chars().next().unwrap();\n" <>
  "        let ch_len = ch.len_utf8();\n" <>
  "        let code = purust_char_to_code_unit(ch);\n" <>
  "        if code >= 0x20 && code != 0x7f {\n" <>
  "            out.push_str(&s[idx..idx + ch_len]);\n" <>
  "        } else if let Some(escape) = purust_show_escape_code(code) {\n" <>
  "            out.push_str(escape);\n" <>
  "        } else {\n" <>
  "            out.push('\\\\');\n" <>
  "            purust_show_int_into(out, code as i64);\n" <>
  "            if idx + ch_len < bytes.len() && bytes[idx + ch_len].is_ascii_digit() {\n" <>
  "                out.push_str(\"\\\\&\");\n" <>
  "            }\n" <>
  "        }\n" <>
  "        *i = idx + ch_len;\n" <>
  "    } else {\n" <>
  "        let b = bytes[idx];\n" <>
  "        out.push('\\\\');\n" <>
  "        purust_show_int_into(out, b as i64);\n" <>
  "        if idx + 1 < bytes.len() && bytes[idx + 1].is_ascii_digit() {\n" <>
  "            out.push_str(\"\\\\&\");\n" <>
  "        }\n" <>
  "        *i = idx + 1;\n" <>
  "    }\n" <>
  "}\n\n" <>
  "#[inline]\npub fn purust_show_string_into(out: &mut String, s: &str) {\n" <>
  "    let bytes = s.as_bytes();\n" <>
  "    let len = bytes.len();\n" <>
  "    let init_res = if len <= 4096 { len * 2 + 2 } else { len + (len >> 2) + 16 };\n" <>
  "    out.reserve(init_res);\n" <>
  "    out.push('\"');\n" <>
  "    let mut i = 0usize;\n" <>
  "    while i < len {\n" <>
  "        let chunk = (len - i).min(2048);\n" <>
  "        out.reserve(chunk * 2 + 2);\n" <>
  "        let end = i + chunk;\n" <>
  "        let mut hit_slow = false;\n" <>
  "        unsafe {\n" <>
  "            let buf = out.as_mut_vec();\n" <>
  "            let base = buf.as_mut_ptr();\n" <>
  "            let mut dst = base.add(buf.len());\n" <>
  "            while i < end {\n" <>
  "                let b = *bytes.get_unchecked(i);\n" <>
  "                let tag = *PURUST_SHOW_ESC_LUT.get_unchecked(b as usize);\n" <>
  "                if tag == 0 {\n" <>
  "                    *dst = b;\n" <>
  "                    dst = dst.add(1);\n" <>
  "                    i += 1;\n" <>
  "                } else if tag < 0x80 {\n" <>
  "                    *dst = b'\\\\';\n" <>
  "                    *dst.add(1) = tag;\n" <>
  "                    dst = dst.add(2);\n" <>
  "                    i += 1;\n" <>
  "                } else {\n" <>
  "                    buf.set_len(dst.offset_from(base) as usize);\n" <>
  "                    hit_slow = true;\n" <>
  "                    break;\n" <>
  "                }\n" <>
  "            }\n" <>
  "            if !hit_slow {\n" <>
  "                buf.set_len(dst.offset_from(base) as usize);\n" <>
  "            }\n" <>
  "        }\n" <>
  "        if hit_slow {\n" <>
  "            let tag = PURUST_SHOW_ESC_LUT[bytes[i] as usize];\n" <>
  "            purust_show_string_slow(out, s, bytes, &mut i, tag);\n" <>
  "        }\n" <>
  "    }\n" <>
  "    out.push('\"');\n" <>
  "}\n\n" <>
  "#[inline]\npub fn purust_show_char_into(out: &mut String, character: char) {\n" <>
  "    out.push('\\'');\n" <>
  "    let code = purust_char_to_code_unit(character);\n" <>
  "    if let Some(escape) = purust_show_escape_code(code) {\n" <>
  "        out.push_str(escape);\n" <>
  "    } else if code < 0x20 || code == 0x7f {\n" <>
  "        out.push('\\\\');\n" <>
  "        purust_show_int_into(out, code as i64);\n" <>
  "    } else if character == '\\'' || character == '\\\\' {\n" <>
  "        out.push('\\\\');\n" <>
  "        out.push(character);\n" <>
  "    } else {\n" <>
  "        out.push(character);\n" <>
  "    }\n" <>
  "    out.push('\\'');\n" <>
  "}\n\n" <>
  "#[inline]\npub fn purust_show_int_len(n: i64) -> i64 {\n" <>
  "    let mut len = if n < 0 { 1i64 } else { 0i64 };\n" <>
  "    let mut u = if n < 0 { n.wrapping_neg() as u64 } else { n as u64 };\n" <>
  "    loop {\n" <>
  "        len += 1;\n" <>
  "        u /= 10;\n" <>
  "        if u == 0 { break; }\n" <>
  "    }\n" <>
  "    len\n" <>
  "}\n\n" <>
  floatFormatRuntimeSource <>
  "#[inline]\n" <>
  "pub fn sort_with_int_keys(arr: &[Value], keys: &[i64], desc: bool) -> Value {\n" <>
  "    let n = arr.len();\n" <>
  "    if n == 0 {\n" <>
  "        return Value::EmptyArray;\n" <>
  "    }\n" <>
  "    if n == 1 {\n" <>
  "        return Value::Array(perceus_ptr::PerceusPtr::new(arr.to_vec()));\n" <>
  "    }\n" <>
  "    let mut min_k = keys[0];\n" <>
  "    let mut max_k = keys[0];\n" <>
  "    let mut sorted = true;\n" <>
  "    for i in 1..n {\n" <>
  "        let k = keys[i];\n" <>
  "        if k < min_k { min_k = k; }\n" <>
  "        if k > max_k { max_k = k; }\n" <>
  "        if if desc { keys[i - 1] < k } else { keys[i - 1] > k } {\n" <>
  "            sorted = false;\n" <>
  "        }\n" <>
  "    }\n" <>
  "    if sorted {\n" <>
  "        return Value::Array(perceus_ptr::PerceusPtr::new(arr.to_vec()));\n" <>
  "    }\n" <>
  "    let span_u = (max_k as i128 - min_k as i128) as u128;\n" <>
  "    if n >= 32 && n <= (u32::MAX as usize) && span_u <= 4096 && span_u <= (n as u128) * 4 {\n" <>
  "        let buckets = (span_u as usize) + 1;\n" <>
  "        let mut counts = vec![0u32; buckets];\n" <>
  "        if desc {\n" <>
  "            for &k in keys { counts[(max_k - k) as usize] += 1; }\n" <>
  "        } else {\n" <>
  "            for &k in keys { counts[(k - min_k) as usize] += 1; }\n" <>
  "        }\n" <>
  "        let mut acc = 0u32;\n" <>
  "        for c in counts.iter_mut() {\n" <>
  "            let v = *c;\n" <>
  "            *c = acc;\n" <>
  "            acc += v;\n" <>
  "        }\n" <>
  "        let mut order = vec![0u32; n];\n" <>
  "        if desc {\n" <>
  "            for (i, &k) in keys.iter().enumerate() {\n" <>
  "                let b = (max_k - k) as usize;\n" <>
  "                let pos = counts[b] as usize;\n" <>
  "                counts[b] = (pos + 1) as u32;\n" <>
  "                order[pos] = i as u32;\n" <>
  "            }\n" <>
  "        } else {\n" <>
  "            for (i, &k) in keys.iter().enumerate() {\n" <>
  "                let b = (k - min_k) as usize;\n" <>
  "                let pos = counts[b] as usize;\n" <>
  "                counts[b] = (pos + 1) as u32;\n" <>
  "                order[pos] = i as u32;\n" <>
  "            }\n" <>
  "        }\n" <>
  "        let mut out = Vec::with_capacity(n);\n" <>
  "        for idx in order {\n" <>
  "            out.push(arr[idx as usize].clone());\n" <>
  "        }\n" <>
  "        return Value::Array(perceus_ptr::PerceusPtr::new(out));\n" <>
  "    }\n" <>
  "    let mut pairs: Vec<(i64, usize)> = Vec::with_capacity(n);\n" <>
  "    for (i, &k) in keys.iter().enumerate() {\n" <>
  "        pairs.push((k, i));\n" <>
  "    }\n" <>
  "    if desc {\n" <>
  "        pairs.sort_unstable_by(|a, b| b.0.cmp(&a.0).then_with(|| a.1.cmp(&b.1)));\n" <>
  "    } else {\n" <>
  "        pairs.sort_unstable();\n" <>
  "    }\n" <>
  "    let mut out = Vec::with_capacity(n);\n" <>
  "    for (_, i) in pairs {\n" <>
  "        out.push(arr[i].clone());\n" <>
  "    }\n" <>
  "    Value::Array(perceus_ptr::PerceusPtr::new(out))\n" <>
  "}\n\n" <>
  "impl Value {\n" <>
  "    #[inline]\n" <>
  "    pub fn array_update_at_or_self(mut self, index: i64, val: UnknownType) -> Result<UnknownType, UnknownType> {\n" <>
  "        if index < 0 { return Err(self); }\n" <>
  "        let idx = index as usize;\n" <>
  "        match &mut self {\n" <>
  "            Value::EmptyArray => Err(self),\n" <>
  "            Value::Array(rc) => {\n" <>
  "                if idx >= rc.len() { return Err(self); }\n" <>
  "                if let Some(v) = perceus_ptr::PerceusPtr::get_mut(rc) { v[idx] = val; } else { let mut c = (**rc).clone(); c[idx] = val; *rc = perceus_ptr::PerceusPtr::new(c); }\n" <>
  "                Ok(self)\n" <>
  "            }\n" <>
  "            Value::ByteArray(rc) => {\n" <>
  "                if idx >= rc.len() { return Err(self); }\n" <>
  "                if let Value::Int(n) = val {\n" <>
  "                    if (0..=255).contains(&n) {\n" <>
  "                        if let Some(v) = perceus_ptr::PerceusPtr::get_mut(rc) { v[idx] = n as u8; } else { let mut c = (**rc).clone(); c[idx] = n as u8; *rc = perceus_ptr::PerceusPtr::new(c); }\n" <>
  "                        return Ok(self);\n" <>
  "                    }\n" <>
  "                    if ((n as i32) as i64) == n {\n" <>
  "                        let mut c: Vec<i32> = rc.iter().map(|&x| x as i32).collect(); c[idx] = n as i32;\n" <>
  "                        return Ok(Value::Int32Array(perceus_ptr::PerceusPtr::new(c)));\n" <>
  "                    }\n" <>
  "                    let mut c: Vec<i64> = rc.iter().map(|&x| x as i64).collect(); c[idx] = n;\n" <>
  "                    return Ok(Value::IntArray(perceus_ptr::PerceusPtr::new(c)));\n" <>
  "                }\n" <>
  "                let mut c: Vec<UnknownType> = rc.iter().map(|&x| Value::Int(x as i64)).collect(); c[idx] = val;\n" <>
  "                Ok(Value::Array(perceus_ptr::PerceusPtr::new(c)))\n" <>
  "            }\n" <>
  "            Value::Int32Array(rc) => {\n" <>
  "                if idx >= rc.len() { return Err(self); }\n" <>
  "                if let Value::Int(n) = val {\n" <>
  "                    if ((n as i32) as i64) == n {\n" <>
  "                        if let Some(v) = perceus_ptr::PerceusPtr::get_mut(rc) { v[idx] = n as i32; } else { let mut c = (**rc).clone(); c[idx] = n as i32; *rc = perceus_ptr::PerceusPtr::new(c); }\n" <>
  "                        return Ok(self);\n" <>
  "                    }\n" <>
  "                    let mut c: Vec<i64> = rc.iter().map(|&x| x as i64).collect(); c[idx] = n;\n" <>
  "                    return Ok(Value::IntArray(perceus_ptr::PerceusPtr::new(c)));\n" <>
  "                }\n" <>
  "                let mut c: Vec<UnknownType> = rc.iter().map(|&x| Value::Int(x as i64)).collect(); c[idx] = val;\n" <>
  "                Ok(Value::Array(perceus_ptr::PerceusPtr::new(c)))\n" <>
  "            }\n" <>
  "            Value::IntArray(rc) => {\n" <>
  "                if idx >= rc.len() { return Err(self); }\n" <>
  "                if let Value::Int(n) = val {\n" <>
  "                    if let Some(v) = perceus_ptr::PerceusPtr::get_mut(rc) { v[idx] = n; } else { let mut c = (**rc).clone(); c[idx] = n; *rc = perceus_ptr::PerceusPtr::new(c); }\n" <>
  "                    return Ok(self);\n" <>
  "                }\n" <>
  "                let mut c: Vec<UnknownType> = rc.iter().map(|&x| Value::Int(x)).collect(); c[idx] = val;\n" <>
  "                Ok(Value::Array(perceus_ptr::PerceusPtr::new(c)))\n" <>
  "            }\n" <>
  "            Value::NumberArray(rc) => {\n" <>
  "                if idx >= rc.len() { return Err(self); }\n" <>
  "                if let Value::Number(x) = val {\n" <>
  "                    if let Some(v) = perceus_ptr::PerceusPtr::get_mut(rc) { v[idx] = x; } else { let mut c = (**rc).clone(); c[idx] = x; *rc = perceus_ptr::PerceusPtr::new(c); }\n" <>
  "                    return Ok(self);\n" <>
  "                }\n" <>
  "                let mut c: Vec<UnknownType> = rc.iter().map(|&x| Value::Number(x)).collect(); c[idx] = val;\n" <>
  "                Ok(Value::Array(perceus_ptr::PerceusPtr::new(c)))\n" <>
  "            }\n" <>
  "            Value::Float32Array(rc) => {\n" <>
  "                if idx >= rc.len() { return Err(self); }\n" <>
  "                if let Value::Float32(x) = val {\n" <>
  "                    if let Some(v) = perceus_ptr::PerceusPtr::get_mut(rc) { v[idx] = x; } else { let mut c = (**rc).clone(); c[idx] = x; *rc = perceus_ptr::PerceusPtr::new(c); }\n" <>
  "                    return Ok(self);\n" <>
  "                }\n" <>
  "                let mut c: Vec<UnknownType> = rc.iter().map(|&x| Value::Float32(x)).collect(); c[idx] = val;\n" <>
  "                Ok(Value::Array(perceus_ptr::PerceusPtr::new(c)))\n" <>
  "            }\n" <>
  "            Value::NativeArray(rc) => {\n" <>
  "                let flat_len = match rc.as_ref() { NativeArrayOwner::FlatRecords(s) => Some(s.len()), _ => None };\n" <>
  "                if let Some(len) = flat_len {\n" <>
  "                    if idx >= len { return Err(self); }\n" <>
  "                    if let Some(NativeArrayOwner::FlatRecords(s)) = std::rc::Rc::get_mut(rc) {\n" <>
  "                        if s.set_value_in_place(idx, &val) { return Ok(self); }\n" <>
  "                    } else if let NativeArrayOwner::FlatRecords(s) = rc.as_ref() {\n" <>
  "                        if let Some(next) = s.set_value_cloned(idx, &val) { return Ok(next); }\n" <>
  "                    }\n" <>
  "                }\n" <>
  "                if idx >= self.array_len() { return Err(self); }\n" <>
  "                let mut c: Vec<UnknownType> = self.array_iter().collect(); c[idx] = val;\n" <>
  "                Ok(Value::Array(perceus_ptr::PerceusPtr::new(c)))\n" <>
  "            }\n" <>
  "            _ => {\n" <>
  "                if idx >= self.array_len() { return Err(self); }\n" <>
  "                let mut c: Vec<UnknownType> = self.array_iter().collect(); c[idx] = val;\n" <>
  "                Ok(Value::Array(perceus_ptr::PerceusPtr::new(c)))\n" <>
  "            }\n" <>
  "        }\n" <>
  "    }\n" <>
  "    #[inline(always)]\n" <>
  "    pub fn array_update_at_opt(self, index: i64, val: UnknownType) -> Option<UnknownType> {\n" <>
  "        self.array_update_at_or_self(index, val).ok()\n" <>
  "    }\n" <>
  "    #[inline(always)]\n" <>
  "    pub fn borrow_flat_records<R: FlatRecordElem>(&self) -> Option<&[R]> {\n" <>
  "        if let Value::NativeArray(rc) = self.resolve() {\n" <>
  "            if let NativeArrayOwner::FlatRecords(s) = rc.as_ref() {\n" <>
  "                return s.as_slice::<R>();\n" <>
  "            }\n" <>
  "        }\n" <>
  "        None\n" <>
  "    }\n" <>
  "    #[inline(always)]\n" <>
  "    pub fn try_mut_flat_records<R: FlatRecordElem>(&mut self) -> Option<&mut [R]> {\n" <>
  "        if let Value::NativeArray(rc) = self {\n" <>
  "            if let Some(NativeArrayOwner::FlatRecords(s)) = std::rc::Rc::get_mut(rc) {\n" <>
  "                return s.as_slice_mut::<R>();\n" <>
  "            }\n" <>
  "        }\n" <>
  "        None\n" <>
  "    }\n" <>
  "}\n\n"

thunkAndRecordASource :: String
thunkAndRecordASource =
  "#[derive(Clone, Default)]\npub struct Thunk {\n" <>
  "    pub value: std::sync::OnceLock<Value>,\n" <>
  "}\n\n" <>
  "#[derive(Clone, Default)]\npub struct Record_a {\n" <>
  "    pub tag: &'static str,\n" <>
  "    pub vals: Option<perceus_ptr::PerceusPtr<Vec<UnknownType>>>,\n" <>
  "    pub call: Option<Func1<UnknownType, UnknownType>>,\n" <>
  "    pub fields: Vec<(String, UnknownType)>,\n" <>
  "}\n\n" <>
  "impl Record_a {\n" <>
  "    #[inline(always)]\n" <>
  "    pub fn get_field(&self, name: &str) -> Option<&UnknownType> {\n" <>
  "        self.fields.iter().find(|(key, _)| key == name).map(|(_, value)| value)\n" <>
  "    }\n" <>
  "    #[inline(always)]\n" <>
  "    pub fn set_field(&mut self, name: &str, value: UnknownType) {\n" <>
  "        match self.fields.iter_mut().find(|(key, _)| key == name) {\n" <>
  "            Some(slot) => slot.1 = value,\n" <>
  "            None => self.fields.push((name.to_owned(), value)),\n" <>
  "        }\n" <>
  "    }\n" <>
  "    #[inline(always)]\n" <>
  "    pub fn from_fields(fields: Vec<(&str, UnknownType)>) -> Self {\n" <>
  "        let mut record = Self::default();\n" <>
  "        for (name, value) in fields {\n" <>
  "            record.set_field(name, value);\n" <>
  "        }\n" <>
  "        record\n" <>
  "    }\n" <>
  "}\n\n"
