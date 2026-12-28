-- | Transparent `Value::ByteArray` and `PurustSTBuf::Bytes` upgrades for external FFI crates.
module Purust.CodeGen.Prelude.ExternalFfiUpgrade
  ( upgradeExternalFfi
  , stBufCompatMethods
  , stBufByteCompatMethods
  ) where

import Prelude
import Data.String as String
import Data.String.Pattern (Pattern(..), Replacement(..))
import Purust.CodeGen.Prelude.STArrayFfi (stArrayFfiCoreSource)
import Purust.CodeGen.Prelude.STArrayFfiOps (stArrayFfiOpsSource)

upgradeExternalFfi :: String -> String -> String
upgradeExternalFfi modName ffiContent
  | modName == "Data_Array_ST"
  , String.contains (Pattern "SharedInt32s") ffiContent
  , String.contains (Pattern "Data_Array_ST_unsafeThaw_now") ffiContent
  , not (String.contains (Pattern "Bytes(Vec<u8>)") ffiContent) =
      "// __PURUST_FFI_BEGIN__\n" <> stArrayFfiCoreSource <> stArrayFfiOpsSource <> "\n// __PURUST_FFI_END__"
  | modName == "Data_Array"
  , not (String.contains (Pattern "ByteArray") ffiContent) =
      let s1 = String.replaceAll
            (Pattern "if let Ok(v32) = i32::try_from(v) {\n                    mk_int32_array(vec![v32; count])")
            (Replacement "if (0..=255).contains(&v) {\n                    mk_byte_array(vec![v as u8; count])\n                } else if let Ok(v32) = i32::try_from(v) {\n                    mk_int32_array(vec![v32; count])")
            ffiContent
          s2 = String.replaceAll
            (Pattern "pub fn Data_Array_reverse(xs: UnknownType) -> UnknownType {\n    match purust_core::IntItems::from(&xs) {")
            (Replacement "pub fn Data_Array_reverse(xs: UnknownType) -> UnknownType {\n    if let Some(b) = xs.byte_array_slice_now() { return mk_byte_array(b.iter().rev().copied().collect()); }\n    match purust_core::IntItems::from(&xs) {")
            s1
          s3 = String.replaceAll
            (Pattern "        // Slicing an unboxed Int array keeps it unboxed.\n        match purust_core::IntItems::from(&xs) {")
            (Replacement "        if let Some(b) = xs.byte_array_slice_now() { return mk_byte_array(b[start..end].to_vec()); }\n        match purust_core::IntItems::from(&xs) {")
            s2
          s4 = String.replaceAll
            (Pattern "            Value::Int32Array(v) => {\n                total_len += v.len();")
            (Replacement "            Value::ByteArray(v) => {\n                total_len += v.len();\n                if !v.is_empty() { all_nums = false; }\n            }\n            Value::Int32Array(v) => {\n                total_len += v.len();")
            s3
          s5 = String.replaceAll
            (Pattern "        for xs in outer.iter() {\n            if let Value::Int32Array(v) = xs.resolve() {\n                result.extend_from_slice(v.as_slice());\n            }\n        }\n        return mk_int32_array(result);")
            (Replacement "        let all_bytes = outer.iter().all(|xs| matches!(xs.resolve(), Value::EmptyArray | Value::ByteArray(_)));\n        if all_bytes {\n            let mut bres = Vec::with_capacity(total_len);\n            for xs in outer.iter() { if let Value::ByteArray(v) = xs.resolve() { bres.extend_from_slice(v.as_slice()); } }\n            return mk_byte_array(bres);\n        }\n        for xs in outer.iter() {\n            match xs.resolve() {\n                Value::ByteArray(v) => result.extend(v.iter().map(|&n| n as i32)),\n                Value::Int32Array(v) => result.extend_from_slice(v.as_slice()),\n                _ => {}\n            }\n        }\n        return mk_int32_array(result);")
            s4
          s6 = String.replaceAll
            (Pattern "                Value::Int32Array(v) => result.extend(v.iter().map(|&n| n as i64)),")
            (Replacement "                Value::ByteArray(v) => result.extend(v.iter().map(|&n| n as i64)),\n                Value::Int32Array(v) => result.extend(v.iter().map(|&n| n as i64)),")
            s5
      in String.replaceAll
            (Pattern "            Value::Int32Array(v) => result.extend(v.iter().map(|&n| Value::Int(n as i64))),")
            (Replacement "            Value::ByteArray(v) => result.extend(v.iter().map(|&n| Value::Int(n as i64))),\n            Value::Int32Array(v) => result.extend(v.iter().map(|&n| Value::Int(n as i64))),")
            s6
  | modName == "Data_Semigroup"
  , not (String.contains (Pattern "Value::ByteArray") ffiContent) =
      String.replaceAll
        (Pattern "    match (&mut a0, &a1) {\n        (crate::Value::Int32Array(l), crate::Value::Int32Array(r)) => {")
        (Replacement "    match (&mut a0, &a1) {\n        (crate::Value::ByteArray(l), crate::Value::ByteArray(r)) => {\n            if l.is_empty() { return a1; }\n            if r.is_empty() { return a0; }\n            perceus_ptr::PerceusPtr::make_mut(l).extend_from_slice(r);\n            a0\n        }\n        (crate::Value::ByteArray(l), crate::Value::Int32Array(r)) => {\n            let mut out = Vec::with_capacity(l.len() + r.len());\n            out.extend(l.iter().map(|&b| b as i32));\n            out.extend_from_slice(r);\n            crate::mk_int32_array(out)\n        }\n        (crate::Value::Int32Array(l), crate::Value::ByteArray(r)) => {\n            let v = perceus_ptr::PerceusPtr::make_mut(l);\n            v.reserve(r.len());\n            v.extend(r.iter().map(|&b| b as i32));\n            a0\n        }\n        (crate::Value::Int32Array(l), crate::Value::Int32Array(r)) => {")
        ffiContent
  | modName == "Data_String_CodePoints"
  , not (String.contains (Pattern "Value::ByteArray") ffiContent) =
      String.replaceAll
        (Pattern "    if let Value::Int32Array(ints) = points.resolve() {")
        (Replacement "    if let Value::ByteArray(bytes) = points.resolve() { return purust_core::purust_from_code_point_u8_slice(bytes.as_slice()).into_std_string(); }\n    if let Value::Int32Array(ints) = points.resolve() {")
        ffiContent
  | (modName == "Foreign" || modName == "Foreign_Index" || modName == "Data_Argonaut_Core" || modName == "Yoga_JSON" || modName == "Test_Spec_Assertions")
  , not (String.contains (Pattern "ByteArray") ffiContent) =
      let s1 =
            if String.contains (Pattern "crate::Value::Int32Array(_)") ffiContent then
              String.replaceAll
                (Pattern "crate::Value::Int32Array(_)")
                (Replacement "crate::Value::ByteArray(_) | crate::Value::Int32Array(_)")
                ffiContent
            else
              String.replaceAll
                (Pattern "Value::Int32Array(_)")
                (Replacement "Value::ByteArray(_) | Value::Int32Array(_)")
                ffiContent
      in if modName == "Foreign_Index" then
           String.replaceAll
             (Pattern "        crate::Value::Int32Array(items) if key == \"length\" => Some(crate::mk_int(items.len() as i64)),\n        crate::Value::Int32Array(items) => index.and_then(|i| items.get(i)).map(|&x| crate::mk_int(x as i64)),")
             (Replacement "        crate::Value::ByteArray(items) if key == \"length\" => Some(crate::mk_int(items.len() as i64)),\n        crate::Value::ByteArray(items) => index.and_then(|i| items.get(i)).map(|&x| crate::mk_int(x as i64)),\n        crate::Value::Int32Array(items) if key == \"length\" => Some(crate::mk_int(items.len() as i64)),\n        crate::Value::Int32Array(items) => index.and_then(|i| items.get(i)).map(|&x| crate::mk_int(x as i64)),")
             s1
         else if modName == "Data_Argonaut_Core" then
           String.replaceAll
             (Pattern "        crate::Value::Int32Array(values) => format!(")
             (Replacement "        crate::Value::ByteArray(values) => format!(\"[{}]\", values.iter().map(|&x| x.to_string()).collect::<Vec<_>>().join(\",\")),\n        crate::Value::Int32Array(values) => format!(")
             (String.replaceAll
               (Pattern "        crate::Value::Int32Array(values) => values\n            .iter()\n            .map(|n| crate::Value::Number(*n as f64))\n            .collect(),")
               (Replacement "        crate::Value::ByteArray(values) => values.iter().map(|&n| crate::Value::Number(n as f64)).collect(),\n        crate::Value::Int32Array(values) => values\n            .iter()\n            .map(|n| crate::Value::Number(*n as f64))\n            .collect(),")
               s1)
         else if modName == "Yoga_JSON" then
           String.replaceAll
             (Pattern "        crate::Value::Int32Array(values) => values\n            .iter()\n            .map(|x| x.to_string())\n            .collect::<Vec<_>>()\n            .join(\",\"),")
             (Replacement "        crate::Value::ByteArray(values) => values.iter().map(|x| x.to_string()).collect::<Vec<_>>().join(\",\"),\n        crate::Value::Int32Array(values) => values\n            .iter()\n            .map(|x| x.to_string())\n            .collect::<Vec<_>>()\n            .join(\",\"),")
             s1
         else s1
  | otherwise = ffiContent

stBufCompatMethods :: String
stBufCompatMethods =
  "\n#[allow(dead_code)] pub struct PurustSTByteGuard<'a> { _buf: &'a mut PurustSTBuf }\n" <>
  "impl<'a> PurustSTByteGuard<'a> {\n" <>
  "    #[inline(always)] pub fn as_bytes_mut_slice(&mut self) -> std::option::Option<&mut [u8]> { std::option::Option::None }\n" <>
  "    #[inline(always)] pub fn len(&self) -> usize { 0 }\n" <>
  "    #[inline(always)] pub fn reserve(&mut self, _n: usize) {}\n" <>
  "    #[inline(always)] pub fn try_reserve(&mut self, _n: usize) -> std::result::Result<(), std::collections::TryReserveError> { std::result::Result::Ok(()) }\n" <>
  "    #[inline(always)] pub fn peek(&self, _i: i64) -> std::option::Option<i64> { std::option::Option::None }\n" <>
  "    #[inline(always)] pub fn peek_partial(&self, _i: i64) -> i64 { unreachable!() }\n" <>
  "    #[inline(always)] pub fn poke(&mut self, _i: i64, _v: i64) -> bool { false }\n" <>
  "    #[inline(always)] pub fn poke_partial(&mut self, _i: i64, _v: i64) { unreachable!() }\n" <>
  "    #[inline(always)] pub fn push(&mut self, _v: i64) -> usize { unreachable!() }\n" <>
  "    #[inline(always)] pub fn pop(&mut self) -> std::option::Option<i64> { std::option::Option::None }\n" <>
  "}\n" <>
  "impl PurustSTBuf {\n" <>
  "    #[inline(always)] pub fn as_slice_bytes(&self) -> std::option::Option<&[u8]> { std::option::Option::None }\n" <>
  "    #[inline(always)] pub fn as_slice_int32s(&self) -> std::option::Option<&[i32]> { match self { PurustSTBuf::Empty => std::option::Option::Some(&[][..]), PurustSTBuf::Int32s(v) => std::option::Option::Some(purust_core::PurustVecLike::purust_as_slice(v)), _ => std::option::Option::None } }\n" <>
  "    #[inline(always)] pub fn ensure_slice_int32s(&mut self) -> std::option::Option<&[i32]> { self.as_slice_int32s() }\n" <>
  "    #[inline(always)] pub fn as_slice_numbers(&self) -> std::option::Option<&[f64]> { match self { PurustSTBuf::Empty => std::option::Option::Some(&[][..]), PurustSTBuf::Numbers(v) => std::option::Option::Some(purust_core::PurustVecLike::purust_as_slice(v)), _ => std::option::Option::None } }\n" <>
  "    #[inline(always)] pub fn as_slice_bools(&self) -> std::option::Option<&[bool]> { match self { PurustSTBuf::Empty => std::option::Option::Some(&[][..]), PurustSTBuf::Bools(v) => std::option::Option::Some(purust_core::PurustVecLike::purust_as_slice(v)), _ => std::option::Option::None } }\n" <>
  "    #[inline(always)] pub fn as_slice_boxed(&self) -> std::option::Option<&[crate::UnknownType]> { match self { PurustSTBuf::Empty => std::option::Option::Some(&[][..]), PurustSTBuf::Boxed(v) => std::option::Option::Some(purust_core::PurustVecLike::purust_as_slice(v)), _ => std::option::Option::None } }\n" <>
  "    #[inline(always)] pub fn try_mut_bytes(&mut self) -> std::option::Option<&mut std::vec::Vec<u8>> { std::option::Option::None }\n" <>
  "    #[inline(always)] pub fn try_mut_int32s_or_empty(&mut self) -> std::option::Option<&mut std::vec::Vec<i32>> { self.ensure_mut_int32s() }\n" <>
  "    #[inline(always)] pub fn try_byte_guard(&mut self) -> std::option::Option<PurustSTByteGuard<'_>> { std::option::Option::None }\n" <>
  "    #[inline(always)] pub fn ensure_mut_int32s(&mut self) -> std::option::Option<&mut std::vec::Vec<i32>> { if matches!(self, PurustSTBuf::Empty) { *self = PurustSTBuf::Int32s(purust_core::PurustVecLike::purust_new_vec()); } match self { PurustSTBuf::Int32s(v) => std::option::Option::Some(purust_core::PurustVecLike::purust_make_mut(v)), _ => std::option::Option::None } }\n" <>
  "    #[inline(always)] pub fn ensure_mut_numbers(&mut self) -> std::option::Option<&mut std::vec::Vec<f64>> { if matches!(self, PurustSTBuf::Empty) { *self = PurustSTBuf::Numbers(purust_core::PurustVecLike::purust_new_vec()); } match self { PurustSTBuf::Numbers(v) => std::option::Option::Some(purust_core::PurustVecLike::purust_make_mut(v)), _ => std::option::Option::None } }\n" <>
  "    #[inline(always)] pub fn ensure_mut_bools(&mut self) -> std::option::Option<&mut std::vec::Vec<bool>> { if matches!(self, PurustSTBuf::Empty) { *self = PurustSTBuf::Bools(purust_core::PurustVecLike::purust_new_vec()); } match self { PurustSTBuf::Bools(v) => std::option::Option::Some(purust_core::PurustVecLike::purust_make_mut(v)), _ => std::option::Option::None } }\n" <>
  "    #[inline(always)] pub fn ensure_mut_boxed(&mut self) -> std::option::Option<&mut std::vec::Vec<crate::UnknownType>> { if matches!(self, PurustSTBuf::Empty) { *self = PurustSTBuf::Boxed(purust_core::PurustVecLike::purust_new_vec()); } match self { PurustSTBuf::Boxed(v) => std::option::Option::Some(purust_core::PurustVecLike::purust_make_mut(v)), _ => std::option::Option::None } }\n" <>
  "}\n"

stBufByteCompatMethods :: String -> String
stBufByteCompatMethods ffi =
  let needGuard = not (String.contains (Pattern "struct PurustSTByteGuard") ffi)
      needAsBytes = not (String.contains (Pattern "fn as_slice_bytes") ffi)
      needTryBytes = not (String.contains (Pattern "fn try_mut_bytes") ffi)
      needTryI32 = not (String.contains (Pattern "fn try_mut_int32s_or_empty") ffi)
      needTryGuard = not (String.contains (Pattern "fn try_byte_guard") ffi)
      guardDef = if not needGuard then "" else
        "\n#[allow(dead_code)] pub struct PurustSTByteGuard<'a> { _buf: &'a mut PurustSTBuf }\n" <>
        "impl<'a> PurustSTByteGuard<'a> {\n" <>
        "    #[inline(always)] pub fn as_bytes_mut_slice(&mut self) -> std::option::Option<&mut [u8]> { std::option::Option::None }\n" <>
        "    #[inline(always)] pub fn len(&self) -> usize { 0 }\n" <>
        "    #[inline(always)] pub fn reserve(&mut self, _n: usize) {}\n" <>
        "    #[inline(always)] pub fn try_reserve(&mut self, _n: usize) -> std::result::Result<(), std::collections::TryReserveError> { std::result::Result::Ok(()) }\n" <>
        "    #[inline(always)] pub fn peek(&self, _i: i64) -> std::option::Option<i64> { std::option::Option::None }\n" <>
        "    #[inline(always)] pub fn peek_partial(&self, _i: i64) -> i64 { unreachable!() }\n" <>
        "    #[inline(always)] pub fn poke(&mut self, _i: i64, _v: i64) -> bool { false }\n" <>
        "    #[inline(always)] pub fn poke_partial(&mut self, _i: i64, _v: i64) { unreachable!() }\n" <>
        "    #[inline(always)] pub fn push(&mut self, _v: i64) -> usize { unreachable!() }\n" <>
        "    #[inline(always)] pub fn pop(&mut self) -> std::option::Option<i64> { std::option::Option::None }\n" <>
        "}\n"
      methods =
        (if needAsBytes then "    #[inline(always)] pub fn as_slice_bytes(&self) -> std::option::Option<&[u8]> { std::option::Option::None }\n" else "") <>
        (if needTryBytes then "    #[inline(always)] pub fn try_mut_bytes(&mut self) -> std::option::Option<&mut std::vec::Vec<u8>> { std::option::Option::None }\n" else "") <>
        (if needTryI32 then "    #[inline(always)] pub fn try_mut_int32s_or_empty(&mut self) -> std::option::Option<&mut std::vec::Vec<i32>> { self.ensure_mut_int32s() }\n" else "") <>
        (if needTryGuard then "    #[inline(always)] pub fn try_byte_guard(&mut self) -> std::option::Option<PurustSTByteGuard<'_>> { std::option::Option::None }\n" else "")
  in guardDef <> (if methods == "" then "" else "impl PurustSTBuf {\n" <> methods <> "}\n")
