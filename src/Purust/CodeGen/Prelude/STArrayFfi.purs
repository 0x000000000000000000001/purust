-- | Upgraded `Data.Array.ST` FFI runtime with compact `PurustSTBuf::Bytes(Vec<u8>)` and `SharedBytes`.
module Purust.CodeGen.Prelude.STArrayFfi
  ( stArrayFfiCoreSource
  ) where

import Prelude

stArrayFfiCoreSource :: String
stArrayFfiCoreSource =
  "pub enum PurustSTBuf {\n" <>
  "    Empty,\n" <>
  "    Bytes(Vec<u8>),\n" <>
  "    Int32s(Vec<i32>),\n" <>
  "    Ints(Vec<i64>),\n" <>
  "    Numbers(Vec<f64>),\n" <>
  "    Bools(Vec<bool>),\n" <>
  "    Boxed(Vec<crate::UnknownType>),\n" <>
  "    SharedBytes(perceus_ptr::PerceusPtr<Vec<u8>>),\n" <>
  "    SharedInt32s(perceus_ptr::PerceusPtr<Vec<i32>>),\n" <>
  "    SharedInts(perceus_ptr::PerceusPtr<Vec<i64>>),\n" <>
  "    SharedNumbers(perceus_ptr::PerceusPtr<Vec<f64>>),\n" <>
  "    SharedBoxed(perceus_ptr::PerceusPtr<Vec<crate::UnknownType>>),\n" <>
  "}\n\n" <>
  "impl PurustSTBuf {\n" <>
  "    #[inline]\n" <>
  "    fn from_boxed_slice(slice: &[crate::UnknownType]) -> PurustSTBuf {\n" <>
  "        let Some(first) = slice.first() else { return PurustSTBuf::Empty; };\n" <>
  "        match first.resolve() {\n" <>
  "            crate::Value::Int(_) => {\n" <>
  "                let mut out8 = Vec::with_capacity(slice.len());\n" <>
  "                let mut all_u8 = true;\n" <>
  "                for item in slice {\n" <>
  "                    if let crate::Value::Int(n) = item.resolve() {\n" <>
  "                        if (0..=255).contains(n) { out8.push(*n as u8); continue; }\n" <>
  "                    }\n" <>
  "                    all_u8 = false;\n" <>
  "                    break;\n" <>
  "                }\n" <>
  "                if all_u8 { return PurustSTBuf::Bytes(out8); }\n" <>
  "                let mut out32 = Vec::with_capacity(slice.len());\n" <>
  "                let mut all_i32 = true;\n" <>
  "                for item in slice {\n" <>
  "                    if let crate::Value::Int(n) = item.resolve() {\n" <>
  "                        if let Ok(n32) = i32::try_from(*n) { out32.push(n32); continue; }\n" <>
  "                    }\n" <>
  "                    all_i32 = false;\n" <>
  "                    break;\n" <>
  "                }\n" <>
  "                if all_i32 { return PurustSTBuf::Int32s(out32); }\n" <>
  "                let mut out = Vec::with_capacity(slice.len());\n" <>
  "                let mut ok = true;\n" <>
  "                for item in slice {\n" <>
  "                    if let crate::Value::Int(n) = item.resolve() { out.push(*n); } else { ok = false; break; }\n" <>
  "                }\n" <>
  "                if ok { return PurustSTBuf::Ints(out); }\n" <>
  "            }\n" <>
  "            crate::Value::Number(_) => {\n" <>
  "                let mut out = Vec::with_capacity(slice.len());\n" <>
  "                let mut ok = true;\n" <>
  "                for item in slice {\n" <>
  "                    if let crate::Value::Number(x) = item.resolve() { out.push(*x); } else { ok = false; break; }\n" <>
  "                }\n" <>
  "                if ok { return PurustSTBuf::Numbers(out); }\n" <>
  "            }\n" <>
  "            crate::Value::Bool(_) => {\n" <>
  "                let mut out = Vec::with_capacity(slice.len());\n" <>
  "                let mut ok = true;\n" <>
  "                for item in slice {\n" <>
  "                    if let crate::Value::Bool(b) = item.resolve() { out.push(*b); } else { ok = false; break; }\n" <>
  "                }\n" <>
  "                if ok { return PurustSTBuf::Bools(out); }\n" <>
  "            }\n" <>
  "            _ => {}\n" <>
  "        }\n" <>
  "        PurustSTBuf::Boxed(slice.to_vec())\n" <>
  "    }\n" <>
  "    #[inline(always)]\n" <>
  "    pub fn len(&self) -> usize {\n" <>
  "        match self {\n" <>
  "            PurustSTBuf::Empty => 0,\n" <>
  "            PurustSTBuf::Bytes(v) => v.len(),\n" <>
  "            PurustSTBuf::Int32s(v) => v.len(),\n" <>
  "            PurustSTBuf::Ints(v) => v.len(),\n" <>
  "            PurustSTBuf::Numbers(v) => v.len(),\n" <>
  "            PurustSTBuf::Bools(v) => v.len(),\n" <>
  "            PurustSTBuf::Boxed(v) => v.len(),\n" <>
  "            PurustSTBuf::SharedBytes(v) => v.len(),\n" <>
  "            PurustSTBuf::SharedInt32s(v) => v.len(),\n" <>
  "            PurustSTBuf::SharedInts(v) => v.len(),\n" <>
  "            PurustSTBuf::SharedNumbers(v) => v.len(),\n" <>
  "            PurustSTBuf::SharedBoxed(v) => v.len(),\n" <>
  "        }\n" <>
  "    }\n" <>
  "    #[inline]\n" <>
  "    fn materialize_owned_bytes(&mut self) -> &mut Vec<u8> {\n" <>
  "        let prev = std::mem::replace(self, PurustSTBuf::Empty);\n" <>
  "        let owned = match prev {\n" <>
  "            PurustSTBuf::SharedBytes(p) => perceus_ptr::PerceusPtr::try_unwrap(p).unwrap_or_else(|p| p.as_ref().clone()),\n" <>
  "            PurustSTBuf::Bytes(v) => v,\n" <>
  "            _ => unreachable!(),\n" <>
  "        };\n" <>
  "        *self = PurustSTBuf::Bytes(owned);\n" <>
  "        match self { PurustSTBuf::Bytes(v) => v, _ => unreachable!() }\n" <>
  "    }\n" <>
  "    #[inline]\n" <>
  "    fn materialize_owned_int32s(&mut self) -> &mut Vec<i32> {\n" <>
  "        let prev = std::mem::replace(self, PurustSTBuf::Empty);\n" <>
  "        let owned = match prev {\n" <>
  "            PurustSTBuf::SharedInt32s(p) => perceus_ptr::PerceusPtr::try_unwrap(p).unwrap_or_else(|p| p.as_ref().clone()),\n" <>
  "            PurustSTBuf::Int32s(v) => v,\n" <>
  "            _ => unreachable!(),\n" <>
  "        };\n" <>
  "        *self = PurustSTBuf::Int32s(owned);\n" <>
  "        match self { PurustSTBuf::Int32s(v) => v, _ => unreachable!() }\n" <>
  "    }\n" <>
  "    #[inline]\n" <>
  "    fn materialize_owned_ints(&mut self) -> &mut Vec<i64> {\n" <>
  "        let prev = std::mem::replace(self, PurustSTBuf::Empty);\n" <>
  "        let owned = match prev {\n" <>
  "            PurustSTBuf::SharedInts(p) => perceus_ptr::PerceusPtr::try_unwrap(p).unwrap_or_else(|p| p.as_ref().clone()),\n" <>
  "            PurustSTBuf::Ints(v) => v,\n" <>
  "            _ => unreachable!(),\n" <>
  "        };\n" <>
  "        *self = PurustSTBuf::Ints(owned);\n" <>
  "        match self { PurustSTBuf::Ints(v) => v, _ => unreachable!() }\n" <>
  "    }\n" <>
  "    #[inline]\n" <>
  "    fn materialize_owned_numbers(&mut self) -> &mut Vec<f64> {\n" <>
  "        let prev = std::mem::replace(self, PurustSTBuf::Empty);\n" <>
  "        let owned = match prev {\n" <>
  "            PurustSTBuf::SharedNumbers(p) => perceus_ptr::PerceusPtr::try_unwrap(p).unwrap_or_else(|p| p.as_ref().clone()),\n" <>
  "            PurustSTBuf::Numbers(v) => v,\n" <>
  "            _ => unreachable!(),\n" <>
  "        };\n" <>
  "        *self = PurustSTBuf::Numbers(owned);\n" <>
  "        match self { PurustSTBuf::Numbers(v) => v, _ => unreachable!() }\n" <>
  "    }\n" <>
  "    #[inline]\n" <>
  "    fn materialize_owned_boxed(&mut self) -> &mut Vec<crate::UnknownType> {\n" <>
  "        let prev = std::mem::replace(self, PurustSTBuf::Empty);\n" <>
  "        let owned = match prev {\n" <>
  "            PurustSTBuf::SharedBoxed(p) => perceus_ptr::PerceusPtr::try_unwrap(p).unwrap_or_else(|p| p.as_ref().clone()),\n" <>
  "            PurustSTBuf::Boxed(v) => v,\n" <>
  "            _ => unreachable!(),\n" <>
  "        };\n" <>
  "        *self = PurustSTBuf::Boxed(owned);\n" <>
  "        match self { PurustSTBuf::Boxed(v) => v, _ => unreachable!() }\n" <>
  "    }\n" <>
  "    #[inline]\n" <>
  "    fn promote_bytes_to_i32(&mut self) -> &mut Vec<i32> {\n" <>
  "        let prev = std::mem::replace(self, PurustSTBuf::Empty);\n" <>
  "        let promoted: Vec<i32> = match prev {\n" <>
  "            PurustSTBuf::Bytes(v) => v.into_iter().map(|b| b as i32).collect(),\n" <>
  "            PurustSTBuf::SharedBytes(p) => p.iter().map(|&b| b as i32).collect(),\n" <>
  "            _ => unreachable!(),\n" <>
  "        };\n" <>
  "        *self = PurustSTBuf::Int32s(promoted);\n" <>
  "        match self { PurustSTBuf::Int32s(v) => v, _ => unreachable!() }\n" <>
  "    }\n" <>
  "    #[inline]\n" <>
  "    fn promote_bytes_to_i64(&mut self) -> &mut Vec<i64> {\n" <>
  "        let prev = std::mem::replace(self, PurustSTBuf::Empty);\n" <>
  "        let promoted: Vec<i64> = match prev {\n" <>
  "            PurustSTBuf::Bytes(v) => v.into_iter().map(|b| b as i64).collect(),\n" <>
  "            PurustSTBuf::SharedBytes(p) => p.iter().map(|&b| b as i64).collect(),\n" <>
  "            _ => unreachable!(),\n" <>
  "        };\n" <>
  "        *self = PurustSTBuf::Ints(promoted);\n" <>
  "        match self { PurustSTBuf::Ints(v) => v, _ => unreachable!() }\n" <>
  "    }\n" <>
  "    #[inline]\n" <>
  "    fn promote_i32_to_i64(&mut self) -> &mut Vec<i64> {\n" <>
  "        let prev = std::mem::replace(self, PurustSTBuf::Empty);\n" <>
  "        let promoted: Vec<i64> = match prev {\n" <>
  "            PurustSTBuf::Int32s(v) => v.into_iter().map(|x| x as i64).collect(),\n" <>
  "            PurustSTBuf::SharedInt32s(p) => p.iter().map(|&x| x as i64).collect(),\n" <>
  "            _ => unreachable!(),\n" <>
  "        };\n" <>
  "        *self = PurustSTBuf::Ints(promoted);\n" <>
  "        match self { PurustSTBuf::Ints(v) => v, _ => unreachable!() }\n" <>
  "    }\n" <>
  "    #[inline(always)]\n" <>
  "    pub fn as_slice_bytes(&self) -> Option<&[u8]> {\n" <>
  "        match self {\n" <>
  "            PurustSTBuf::Empty => Some(&[][..]),\n" <>
  "            PurustSTBuf::Bytes(v) => Some(v.as_slice()),\n" <>
  "            PurustSTBuf::SharedBytes(v) => Some(v.as_slice()),\n" <>
  "            _ => None,\n" <>
  "        }\n" <>
  "    }\n" <>
  "    #[inline(always)]\n" <>
  "    pub fn as_slice_int32s(&self) -> Option<&[i32]> {\n" <>
  "        match self {\n" <>
  "            PurustSTBuf::Empty => Some(&[][..]),\n" <>
  "            PurustSTBuf::Int32s(v) => Some(v.as_slice()),\n" <>
  "            PurustSTBuf::SharedInt32s(v) => Some(v.as_slice()),\n" <>
  "            _ => None,\n" <>
  "        }\n" <>
  "    }\n" <>
  "    #[inline(always)]\n" <>
  "    pub fn ensure_slice_int32s(&mut self) -> Option<&[i32]> {\n" <>
  "        match self {\n" <>
  "            PurustSTBuf::Empty => Some(&[][..]),\n" <>
  "            PurustSTBuf::Int32s(v) => Some(v.as_slice()),\n" <>
  "            PurustSTBuf::SharedInt32s(v) => Some(v.as_slice()),\n" <>
  "            PurustSTBuf::Bytes(_) | PurustSTBuf::SharedBytes(_) => Some(self.promote_bytes_to_i32().as_slice()),\n" <>
  "            _ => None,\n" <>
  "        }\n" <>
  "    }\n" <>
  "    #[inline(always)]\n" <>
  "    pub fn as_slice_numbers(&self) -> Option<&[f64]> {\n" <>
  "        match self {\n" <>
  "            PurustSTBuf::Empty => Some(&[][..]),\n" <>
  "            PurustSTBuf::Numbers(v) => Some(v.as_slice()),\n" <>
  "            PurustSTBuf::SharedNumbers(v) => Some(v.as_slice()),\n" <>
  "            _ => None,\n" <>
  "        }\n" <>
  "    }\n" <>
  "    #[inline(always)]\n" <>
  "    pub fn as_slice_bools(&self) -> Option<&[bool]> {\n" <>
  "        match self {\n" <>
  "            PurustSTBuf::Empty => Some(&[][..]),\n" <>
  "            PurustSTBuf::Bools(v) => Some(v.as_slice()),\n" <>
  "            _ => None,\n" <>
  "        }\n" <>
  "    }\n" <>
  "    #[inline(always)]\n" <>
  "    pub fn as_slice_boxed(&self) -> Option<&[crate::UnknownType]> {\n" <>
  "        match self {\n" <>
  "            PurustSTBuf::Empty => Some(&[][..]),\n" <>
  "            PurustSTBuf::Boxed(v) => Some(v.as_slice()),\n" <>
  "            PurustSTBuf::SharedBoxed(v) => Some(v.as_slice()),\n" <>
  "            _ => None,\n" <>
  "        }\n" <>
  "    }\n" <>
  "    #[inline(always)]\n" <>
  "    pub fn ensure_mut_int32s(&mut self) -> Option<&mut Vec<i32>> {\n" <>
  "        match self {\n" <>
  "            PurustSTBuf::Empty => { *self = PurustSTBuf::Int32s(Vec::new()); match self { PurustSTBuf::Int32s(v) => Some(v), _ => unreachable!() } }\n" <>
  "            PurustSTBuf::Bytes(_) | PurustSTBuf::SharedBytes(_) => Some(self.promote_bytes_to_i32()),\n" <>
  "            PurustSTBuf::Int32s(v) => Some(v),\n" <>
  "            PurustSTBuf::SharedInt32s(_) => Some(self.materialize_owned_int32s()),\n" <>
  "            _ => None,\n" <>
  "        }\n" <>
  "    }\n" <>
  "    #[inline(always)]\n" <>
  "    pub fn try_mut_bytes(&mut self) -> Option<&mut Vec<u8>> {\n" <>
  "        match self {\n" <>
  "            PurustSTBuf::Empty => { *self = PurustSTBuf::Bytes(Vec::new()); match self { PurustSTBuf::Bytes(v) => Some(v), _ => unreachable!() } }\n" <>
  "            PurustSTBuf::Bytes(v) => Some(v),\n" <>
  "            PurustSTBuf::SharedBytes(_) => Some(self.materialize_owned_bytes()),\n" <>
  "            _ => None,\n" <>
  "        }\n" <>
  "    }\n" <>
  "    #[inline(always)]\n" <>
  "    pub fn try_mut_int32s_or_empty(&mut self) -> Option<&mut Vec<i32>> {\n" <>
  "        match self {\n" <>
  "            PurustSTBuf::Empty => { *self = PurustSTBuf::Int32s(Vec::new()); match self { PurustSTBuf::Int32s(v) => Some(v), _ => unreachable!() } }\n" <>
  "            PurustSTBuf::Int32s(v) => Some(v),\n" <>
  "            PurustSTBuf::SharedInt32s(_) => Some(self.materialize_owned_int32s()),\n" <>
  "            _ => None,\n" <>
  "        }\n" <>
  "    }\n" <>
  "    #[inline(always)]\n" <>
  "    pub fn try_byte_guard(&mut self) -> Option<PurustSTByteGuard<'_>> {\n" <>
  "        match self {\n" <>
  "            PurustSTBuf::Bytes(_) => {}\n" <>
  "            PurustSTBuf::SharedBytes(_) => { self.materialize_owned_bytes(); }\n" <>
  "            _ => return None,\n" <>
  "        }\n" <>
  "        let (ptr, len) = match self { PurustSTBuf::Bytes(v) => (v.as_mut_ptr(), v.len()), _ => unreachable!() };\n" <>
  "        Some(PurustSTByteGuard { buf: self, ptr, len })\n" <>
  "    }\n" <>
  "    #[inline(always)]\n" <>
  "    pub fn ensure_mut_numbers(&mut self) -> Option<&mut Vec<f64>> {\n" <>
  "        match self {\n" <>
  "            PurustSTBuf::Empty => { *self = PurustSTBuf::Numbers(Vec::new()); match self { PurustSTBuf::Numbers(v) => Some(v), _ => unreachable!() } }\n" <>
  "            PurustSTBuf::Numbers(v) => Some(v),\n" <>
  "            PurustSTBuf::SharedNumbers(_) => Some(self.materialize_owned_numbers()),\n" <>
  "            _ => None,\n" <>
  "        }\n" <>
  "    }\n" <>
  "    #[inline(always)]\n" <>
  "    pub fn ensure_mut_bools(&mut self) -> Option<&mut Vec<bool>> {\n" <>
  "        match self {\n" <>
  "            PurustSTBuf::Empty => { *self = PurustSTBuf::Bools(Vec::new()); match self { PurustSTBuf::Bools(v) => Some(v), _ => unreachable!() } }\n" <>
  "            PurustSTBuf::Bools(v) => Some(v),\n" <>
  "            _ => None,\n" <>
  "        }\n" <>
  "    }\n" <>
  "    #[inline(always)]\n" <>
  "    pub fn ensure_mut_boxed(&mut self) -> Option<&mut Vec<crate::UnknownType>> {\n" <>
  "        match self {\n" <>
  "            PurustSTBuf::Empty => { *self = PurustSTBuf::Boxed(Vec::new()); match self { PurustSTBuf::Boxed(v) => Some(v), _ => unreachable!() } }\n" <>
  "            PurustSTBuf::Boxed(v) => Some(v),\n" <>
  "            PurustSTBuf::SharedBoxed(_) => Some(self.materialize_owned_boxed()),\n" <>
  "            _ => None,\n" <>
  "        }\n" <>
  "    }\n" <>
  "    #[inline]\n" <>
  "    fn to_boxed(&mut self) -> &mut Vec<crate::UnknownType> {\n" <>
  "        if matches!(self, PurustSTBuf::Boxed(_)) {\n" <>
  "            return match self { PurustSTBuf::Boxed(v) => v, _ => unreachable!() };\n" <>
  "        }\n" <>
  "        let prev = std::mem::replace(self, PurustSTBuf::Empty);\n" <>
  "        let boxed: Vec<crate::UnknownType> = match prev {\n" <>
  "            PurustSTBuf::Empty => Vec::new(),\n" <>
  "            PurustSTBuf::Bytes(v) => v.into_iter().map(|b| crate::Value::Int(b as i64)).collect(),\n" <>
  "            PurustSTBuf::SharedBytes(p) => p.iter().map(|&b| crate::Value::Int(b as i64)).collect(),\n" <>
  "            PurustSTBuf::Int32s(v) => v.into_iter().map(|x| crate::Value::Int(x as i64)).collect(),\n" <>
  "            PurustSTBuf::SharedInt32s(p) => p.iter().map(|&x| crate::Value::Int(x as i64)).collect(),\n" <>
  "            PurustSTBuf::Ints(v) => v.into_iter().map(crate::Value::Int).collect(),\n" <>
  "            PurustSTBuf::SharedInts(p) => p.iter().map(|&x| crate::Value::Int(x)).collect(),\n" <>
  "            PurustSTBuf::Numbers(v) => v.into_iter().map(crate::Value::Number).collect(),\n" <>
  "            PurustSTBuf::SharedNumbers(p) => p.iter().map(|&x| crate::Value::Number(x)).collect(),\n" <>
  "            PurustSTBuf::Bools(v) => v.into_iter().map(crate::Value::Bool).collect(),\n" <>
  "            PurustSTBuf::SharedBoxed(p) => perceus_ptr::PerceusPtr::try_unwrap(p).unwrap_or_else(|p| p.as_ref().clone()),\n" <>
  "            PurustSTBuf::Boxed(v) => v,\n" <>
  "        };\n" <>
  "        *self = PurustSTBuf::Boxed(boxed);\n" <>
  "        match self { PurustSTBuf::Boxed(v) => v, _ => unreachable!() }\n" <>
  "    }\n" <>
  "    #[inline]\n" <>
  "    fn unsafe_freeze_shared(&mut self) -> crate::UnknownType {\n" <>
  "        match std::mem::replace(self, PurustSTBuf::Empty) {\n" <>
  "            PurustSTBuf::Empty => crate::Value::EmptyArray,\n" <>
  "            PurustSTBuf::Bytes(v) => {\n" <>
  "                if v.is_empty() { return crate::Value::EmptyArray; }\n" <>
  "                let p = perceus_ptr::PerceusPtr::new(v);\n" <>
  "                *self = PurustSTBuf::SharedBytes(p.clone());\n" <>
  "                crate::Value::ByteArray(p)\n" <>
  "            }\n" <>
  "            PurustSTBuf::SharedBytes(p) => {\n" <>
  "                *self = PurustSTBuf::SharedBytes(p.clone());\n" <>
  "                if p.is_empty() { crate::Value::EmptyArray } else { crate::Value::ByteArray(p) }\n" <>
  "            }\n" <>
  "            PurustSTBuf::Int32s(v) => {\n" <>
  "                if v.is_empty() { return crate::Value::EmptyArray; }\n" <>
  "                let p = perceus_ptr::PerceusPtr::new(v);\n" <>
  "                *self = PurustSTBuf::SharedInt32s(p.clone());\n" <>
  "                crate::Value::Int32Array(p)\n" <>
  "            }\n" <>
  "            PurustSTBuf::SharedInt32s(p) => {\n" <>
  "                *self = PurustSTBuf::SharedInt32s(p.clone());\n" <>
  "                if p.is_empty() { crate::Value::EmptyArray } else { crate::Value::Int32Array(p) }\n" <>
  "            }\n" <>
  "            PurustSTBuf::Ints(v) => {\n" <>
  "                if v.is_empty() { return crate::Value::EmptyArray; }\n" <>
  "                let p = perceus_ptr::PerceusPtr::new(v);\n" <>
  "                *self = PurustSTBuf::SharedInts(p.clone());\n" <>
  "                crate::Value::IntArray(p)\n" <>
  "            }\n" <>
  "            PurustSTBuf::SharedInts(p) => {\n" <>
  "                *self = PurustSTBuf::SharedInts(p.clone());\n" <>
  "                if p.is_empty() { crate::Value::EmptyArray } else { crate::Value::IntArray(p) }\n" <>
  "            }\n" <>
  "            PurustSTBuf::Numbers(v) => {\n" <>
  "                if v.is_empty() { return crate::Value::EmptyArray; }\n" <>
  "                let p = perceus_ptr::PerceusPtr::new(v);\n" <>
  "                *self = PurustSTBuf::SharedNumbers(p.clone());\n" <>
  "                crate::Value::NumberArray(p)\n" <>
  "            }\n" <>
  "            PurustSTBuf::SharedNumbers(p) => {\n" <>
  "                *self = PurustSTBuf::SharedNumbers(p.clone());\n" <>
  "                if p.is_empty() { crate::Value::EmptyArray } else { crate::Value::NumberArray(p) }\n" <>
  "            }\n" <>
  "            PurustSTBuf::Bools(v) => {\n" <>
  "                let out = crate::mk_array(v.iter().map(|&b| crate::Value::Bool(b)).collect());\n" <>
  "                *self = PurustSTBuf::Bools(v);\n" <>
  "                out\n" <>
  "            }\n" <>
  "            PurustSTBuf::Boxed(v) => {\n" <>
  "                if v.is_empty() { return crate::Value::EmptyArray; }\n" <>
  "                let p = perceus_ptr::PerceusPtr::new(v);\n" <>
  "                *self = PurustSTBuf::SharedBoxed(p.clone());\n" <>
  "                crate::Value::Array(p)\n" <>
  "            }\n" <>
  "            PurustSTBuf::SharedBoxed(p) => {\n" <>
  "                *self = PurustSTBuf::SharedBoxed(p.clone());\n" <>
  "                if p.is_empty() { crate::Value::EmptyArray } else { crate::Value::Array(p) }\n" <>
  "            }\n" <>
  "        }\n" <>
  "    }\n" <>
  "    #[inline]\n" <>
  "    pub fn get(&self, index: usize) -> Option<crate::UnknownType> {\n" <>
  "        match self {\n" <>
  "            PurustSTBuf::Empty => None,\n" <>
  "            PurustSTBuf::Bytes(v) => v.get(index).map(|&b| crate::Value::Int(b as i64)),\n" <>
  "            PurustSTBuf::SharedBytes(v) => v.get(index).map(|&b| crate::Value::Int(b as i64)),\n" <>
  "            PurustSTBuf::Int32s(v) => v.get(index).map(|&x| crate::Value::Int(x as i64)),\n" <>
  "            PurustSTBuf::SharedInt32s(v) => v.get(index).map(|&x| crate::Value::Int(x as i64)),\n" <>
  "            PurustSTBuf::Ints(v) => v.get(index).map(|&x| crate::Value::Int(x)),\n" <>
  "            PurustSTBuf::SharedInts(v) => v.get(index).map(|&x| crate::Value::Int(x)),\n" <>
  "            PurustSTBuf::Numbers(v) => v.get(index).map(|&x| crate::Value::Number(x)),\n" <>
  "            PurustSTBuf::SharedNumbers(v) => v.get(index).map(|&x| crate::Value::Number(x)),\n" <>
  "            PurustSTBuf::Bools(v) => v.get(index).map(|&b| crate::Value::Bool(b)),\n" <>
  "            PurustSTBuf::Boxed(v) => v.get(index).cloned(),\n" <>
  "            PurustSTBuf::SharedBoxed(v) => v.get(index).cloned(),\n" <>
  "        }\n" <>
  "    }\n" <>
  "    #[inline]\n" <>
  "    pub fn set(&mut self, index: usize, value: crate::UnknownType) -> bool {\n" <>
  "        if index >= self.len() { return false; }\n" <>
  "        match self {\n" <>
  "            PurustSTBuf::Empty => false,\n" <>
  "            PurustSTBuf::Bytes(v) => {\n" <>
  "                if let crate::Value::Int(n) = value {\n" <>
  "                    if (0..=255).contains(&n) { v[index] = n as u8; return true; }\n" <>
  "                    if let Ok(n32) = i32::try_from(n) { self.promote_bytes_to_i32()[index] = n32; return true; }\n" <>
  "                    self.promote_bytes_to_i64()[index] = n; return true;\n" <>
  "                }\n" <>
  "                self.to_boxed()[index] = value; true\n" <>
  "            }\n" <>
  "            PurustSTBuf::SharedBytes(_) => {\n" <>
  "                if let crate::Value::Int(n) = value {\n" <>
  "                    if (0..=255).contains(&n) { self.materialize_owned_bytes()[index] = n as u8; return true; }\n" <>
  "                    if let Ok(n32) = i32::try_from(n) { self.promote_bytes_to_i32()[index] = n32; return true; }\n" <>
  "                    self.promote_bytes_to_i64()[index] = n; return true;\n" <>
  "                }\n" <>
  "                self.to_boxed()[index] = value; true\n" <>
  "            }\n" <>
  "            PurustSTBuf::Int32s(v) => {\n" <>
  "                if let crate::Value::Int(n) = value {\n" <>
  "                    if let Ok(n32) = i32::try_from(n) { v[index] = n32; return true; }\n" <>
  "                    self.promote_i32_to_i64()[index] = n; return true;\n" <>
  "                }\n" <>
  "                self.to_boxed()[index] = value; true\n" <>
  "            }\n" <>
  "            PurustSTBuf::SharedInt32s(_) => {\n" <>
  "                if let crate::Value::Int(n) = value {\n" <>
  "                    if let Ok(n32) = i32::try_from(n) { self.materialize_owned_int32s()[index] = n32; return true; }\n" <>
  "                    self.promote_i32_to_i64()[index] = n; return true;\n" <>
  "                }\n" <>
  "                self.to_boxed()[index] = value; true\n" <>
  "            }\n" <>
  "            PurustSTBuf::Ints(v) => {\n" <>
  "                if let crate::Value::Int(n) = value { v[index] = n; return true; }\n" <>
  "                self.to_boxed()[index] = value; true\n" <>
  "            }\n" <>
  "            PurustSTBuf::SharedInts(_) => {\n" <>
  "                if let crate::Value::Int(n) = value { self.materialize_owned_ints()[index] = n; return true; }\n" <>
  "                self.to_boxed()[index] = value; true\n" <>
  "            }\n" <>
  "            PurustSTBuf::Numbers(v) => {\n" <>
  "                if let crate::Value::Number(x) = value { v[index] = x; return true; }\n" <>
  "                self.to_boxed()[index] = value; true\n" <>
  "            }\n" <>
  "            PurustSTBuf::SharedNumbers(_) => {\n" <>
  "                if let crate::Value::Number(x) = value { self.materialize_owned_numbers()[index] = x; return true; }\n" <>
  "                self.to_boxed()[index] = value; true\n" <>
  "            }\n" <>
  "            PurustSTBuf::Bools(v) => {\n" <>
  "                if let crate::Value::Bool(b) = value { v[index] = b; return true; }\n" <>
  "                self.to_boxed()[index] = value; true\n" <>
  "            }\n" <>
  "            PurustSTBuf::Boxed(v) => { v[index] = value; true }\n" <>
  "            PurustSTBuf::SharedBoxed(_) => { self.materialize_owned_boxed()[index] = value; true }\n" <>
  "        }\n" <>
  "    }\n" <>
  "}\n\n" <>
  "pub struct PurustSTArray(perceus_ptr::STCell<PurustSTBuf>);\n" <>
  "impl purust_core::PurustFreeze for PurustSTArray {}\n" <>
  "impl PurustSTArray {\n" <>
  "    #[inline(always)]\n" <>
  "    pub fn lock(&self) -> perceus_ptr::STCellGuard<'_, PurustSTBuf> { self.0.lock() }\n" <>
  "}\n" <>
  "#[inline(always)]\n" <>
  "pub fn purust_st_array(value: &crate::UnknownType) -> &PurustSTArray { value.unwrap_class::<PurustSTArray>() }\n" <>
  "#[inline(always)]\n" <>
  "fn purust_st_array_box(buf: PurustSTBuf) -> crate::UnknownType {\n" <>
  "    crate::Value::FastPerceus(purust_core::PurustPerceus::from_perceus(perceus_ptr::PerceusPtr::new(PurustSTArray(perceus_ptr::STCell::new(buf)))))\n" <>
  "}\n" <>
  "fn purust_st_array_removed(just: crate::UnknownType, nothing: crate::UnknownType, value: Option<crate::UnknownType>) -> crate::UnknownType {\n" <>
  "    match value { Some(v) => just.unwrap_func1()(v), None => nothing }\n" <>
  "}\n" <>
  "#[inline]\n" <>
  "pub fn Data_Array_ST_new_now() -> crate::UnknownType { purust_st_array_box(PurustSTBuf::Empty) }\n" <>
  "pub fn Data_Array_ST_new() -> crate::UnknownType { crate::Value::Func1(purust_core::Func1::Static(|_| Data_Array_ST_new_now())) }\n" <>
  "#[inline]\n" <>
  "pub fn Data_Array_ST_unsafeFreeze_now(array: crate::UnknownType) -> crate::UnknownType {\n" <>
  "    let mut array = std::mem::ManuallyDrop::new(array);\n" <>
  "    if let crate::Value::FastPerceus(fp) = &mut *array {\n" <>
  "        let fp = unsafe { std::ptr::read(fp) };\n" <>
  "        if let Ok(ptr) = fp.into_perceus::<PurustSTArray>() {\n" <>
  "            if ptr.is_unique() {\n" <>
  "                let mut buf = ptr.lock();\n" <>
  "                return match std::mem::replace(&mut *buf, PurustSTBuf::Empty) {\n" <>
  "                    PurustSTBuf::Empty => crate::Value::EmptyArray,\n" <>
  "                    PurustSTBuf::Bytes(v) => crate::mk_byte_array(v),\n" <>
  "                    PurustSTBuf::Int32s(v) => crate::mk_int32_array(v),\n" <>
  "                    PurustSTBuf::Ints(v) => crate::mk_int_array(v),\n" <>
  "                    PurustSTBuf::Numbers(v) => crate::mk_number_array(v),\n" <>
  "                    PurustSTBuf::Bools(v) => crate::mk_array(v.into_iter().map(crate::Value::Bool).collect()),\n" <>
  "                    PurustSTBuf::Boxed(v) => crate::mk_array(v),\n" <>
  "                    PurustSTBuf::SharedBytes(p) => if p.is_empty() { crate::Value::EmptyArray } else { crate::Value::ByteArray(p) },\n" <>
  "                    PurustSTBuf::SharedInt32s(p) => if p.is_empty() { crate::Value::EmptyArray } else { crate::Value::Int32Array(p) },\n" <>
  "                    PurustSTBuf::SharedInts(p) => if p.is_empty() { crate::Value::EmptyArray } else { crate::Value::IntArray(p) },\n" <>
  "                    PurustSTBuf::SharedNumbers(p) => if p.is_empty() { crate::Value::EmptyArray } else { crate::Value::NumberArray(p) },\n" <>
  "                    PurustSTBuf::SharedBoxed(p) => if p.is_empty() { crate::Value::EmptyArray } else { crate::Value::Array(p) },\n" <>
  "                };\n" <>
  "            }\n" <>
  "            return ptr.lock().unsafe_freeze_shared();\n" <>
  "        }\n" <>
  "        panic!(\"expected PurustSTArray\");\n" <>
  "    }\n" <>
  "    let array = std::mem::ManuallyDrop::into_inner(array);\n" <>
  "    let out = purust_st_array(&array).lock().unsafe_freeze_shared();\n" <>
  "    out\n" <>
  "}\n" <>
  "pub fn Data_Array_ST_unsafeFreezeImpl() -> crate::UnknownType { crate::Value::Func1(purust_core::Func1::Static(Data_Array_ST_unsafeFreeze_now)) }\n" <>
  "#[inline]\n" <>
  "pub fn Data_Array_ST_unsafeThaw_now(array: crate::UnknownType) -> crate::UnknownType {\n" <>
  "    let mut array = std::mem::ManuallyDrop::new(array);\n" <>
  "    let buf = match &mut *array {\n" <>
  "        crate::Value::EmptyArray => PurustSTBuf::Empty,\n" <>
  "        crate::Value::ByteArray(v) => {\n" <>
  "            if v.is_unique() {\n" <>
  "                let p = unsafe { std::ptr::read(v) };\n" <>
  "                PurustSTBuf::Bytes(perceus_ptr::PerceusPtr::try_unwrap(p).unwrap_or_else(|p| p.as_ref().clone()))\n" <>
  "            } else {\n" <>
  "                let out = PurustSTBuf::SharedBytes(v.clone());\n" <>
  "                drop(std::mem::ManuallyDrop::into_inner(array));\n" <>
  "                out\n" <>
  "            }\n" <>
  "        }\n" <>
  "        crate::Value::Int32Array(v) => {\n" <>
  "            if v.is_unique() {\n" <>
  "                let p = unsafe { std::ptr::read(v) };\n" <>
  "                PurustSTBuf::Int32s(perceus_ptr::PerceusPtr::try_unwrap(p).unwrap_or_else(|p| p.as_ref().clone()))\n" <>
  "            } else {\n" <>
  "                let out = PurustSTBuf::SharedInt32s(v.clone());\n" <>
  "                drop(std::mem::ManuallyDrop::into_inner(array));\n" <>
  "                out\n" <>
  "            }\n" <>
  "        }\n" <>
  "        crate::Value::IntArray(v) => {\n" <>
  "            if v.is_unique() {\n" <>
  "                let p = unsafe { std::ptr::read(v) };\n" <>
  "                PurustSTBuf::Ints(perceus_ptr::PerceusPtr::try_unwrap(p).unwrap_or_else(|p| p.as_ref().clone()))\n" <>
  "            } else {\n" <>
  "                let out = PurustSTBuf::SharedInts(v.clone());\n" <>
  "                drop(std::mem::ManuallyDrop::into_inner(array));\n" <>
  "                out\n" <>
  "            }\n" <>
  "        }\n" <>
  "        crate::Value::NumberArray(v) => {\n" <>
  "            if v.is_unique() {\n" <>
  "                let p = unsafe { std::ptr::read(v) };\n" <>
  "                PurustSTBuf::Numbers(perceus_ptr::PerceusPtr::try_unwrap(p).unwrap_or_else(|p| p.as_ref().clone()))\n" <>
  "            } else {\n" <>
  "                let out = PurustSTBuf::SharedNumbers(v.clone());\n" <>
  "                drop(std::mem::ManuallyDrop::into_inner(array));\n" <>
  "                out\n" <>
  "            }\n" <>
  "        }\n" <>
  "        crate::Value::Array(v) => {\n" <>
  "            if v.is_empty() {\n" <>
  "                drop(std::mem::ManuallyDrop::into_inner(array));\n" <>
  "                PurustSTBuf::Empty\n" <>
  "            } else if v.is_unique() {\n" <>
  "                let p = unsafe { std::ptr::read(v) };\n" <>
  "                let vec = perceus_ptr::PerceusPtr::try_unwrap(p).unwrap_or_else(|p| p.as_ref().clone());\n" <>
  "                PurustSTBuf::Boxed(vec)\n" <>
  "            } else {\n" <>
  "                let out = PurustSTBuf::SharedBoxed(v.clone());\n" <>
  "                drop(std::mem::ManuallyDrop::into_inner(array));\n" <>
  "                out\n" <>
  "            }\n" <>
  "        }\n" <>
  "        _ => {\n" <>
  "            let owned = std::mem::ManuallyDrop::into_inner(array);\n" <>
  "            PurustSTBuf::from_boxed_slice(owned.unwrap_array().as_slice())\n" <>
  "        }\n" <>
  "    };\n" <>
  "    purust_st_array_box(buf)\n" <>
  "}\n" <>
  "pub fn Data_Array_ST_unsafeThawImpl() -> crate::UnknownType { crate::Value::Func1(purust_core::Func1::Static(Data_Array_ST_unsafeThaw_now)) }\n" <>
  "#[inline]\n" <>
  "pub fn Data_Array_ST_freeze_now(array: crate::UnknownType) -> crate::UnknownType {\n" <>
  "    match &*purust_st_array(&array).lock() {\n" <>
  "        PurustSTBuf::Empty => crate::Value::EmptyArray,\n" <>
  "        PurustSTBuf::Bytes(v) => crate::mk_byte_array(v.clone()),\n" <>
  "        PurustSTBuf::SharedBytes(v) => if v.is_empty() { crate::Value::EmptyArray } else { crate::Value::ByteArray(v.clone()) },\n" <>
  "        PurustSTBuf::Int32s(v) => crate::mk_int32_array(v.clone()),\n" <>
  "        PurustSTBuf::SharedInt32s(v) => if v.is_empty() { crate::Value::EmptyArray } else { crate::Value::Int32Array(v.clone()) },\n" <>
  "        PurustSTBuf::Ints(v) => crate::mk_int_array(v.clone()),\n" <>
  "        PurustSTBuf::SharedInts(v) => if v.is_empty() { crate::Value::EmptyArray } else { crate::Value::IntArray(v.clone()) },\n" <>
  "        PurustSTBuf::Numbers(v) => crate::mk_number_array(v.clone()),\n" <>
  "        PurustSTBuf::SharedNumbers(v) => if v.is_empty() { crate::Value::EmptyArray } else { crate::Value::NumberArray(v.clone()) },\n" <>
  "        PurustSTBuf::Bools(v) => crate::mk_array(v.iter().map(|&b| crate::Value::Bool(b)).collect()),\n" <>
  "        PurustSTBuf::Boxed(v) => crate::mk_array(v.clone()),\n" <>
  "        PurustSTBuf::SharedBoxed(v) => if v.is_empty() { crate::Value::EmptyArray } else { crate::Value::Array(v.clone()) },\n" <>
  "    }\n" <>
  "}\n" <>
  "pub fn Data_Array_ST_freezeImpl() -> crate::UnknownType { crate::Value::Func1(purust_core::Func1::Static(Data_Array_ST_freeze_now)) }\n" <>
  "#[inline]\n" <>
  "pub fn Data_Array_ST_thaw_now(array: crate::UnknownType) -> crate::UnknownType {\n" <>
  "    let buf = match array.resolve() {\n" <>
  "        crate::Value::EmptyArray => PurustSTBuf::Empty,\n" <>
  "        crate::Value::ByteArray(v) => PurustSTBuf::Bytes(v.as_ref().clone()),\n" <>
  "        crate::Value::Int32Array(v) => PurustSTBuf::Int32s(v.as_ref().clone()),\n" <>
  "        crate::Value::IntArray(v) => PurustSTBuf::Ints(v.as_ref().clone()),\n" <>
  "        crate::Value::NumberArray(v) => PurustSTBuf::Numbers(v.as_ref().clone()),\n" <>
  "        crate::Value::Array(v) => PurustSTBuf::from_boxed_slice(v.as_slice()),\n" <>
  "        _ => PurustSTBuf::from_boxed_slice(array.unwrap_array().as_slice()),\n" <>
  "    };\n" <>
  "    purust_st_array_box(buf)\n" <>
  "}\n" <>
  "pub fn Data_Array_ST_thawImpl() -> crate::UnknownType { crate::Value::Func1(purust_core::Func1::Static(Data_Array_ST_thaw_now)) }\n" <>
  "#[inline]\n" <>
  "pub fn Data_Array_ST_clone_now(array: crate::UnknownType) -> crate::UnknownType {\n" <>
  "    let buf = match &*purust_st_array(&array).lock() {\n" <>
  "        PurustSTBuf::Empty => PurustSTBuf::Empty,\n" <>
  "        PurustSTBuf::Bytes(v) => PurustSTBuf::Bytes(v.clone()),\n" <>
  "        PurustSTBuf::SharedBytes(v) => PurustSTBuf::SharedBytes(v.clone()),\n" <>
  "        PurustSTBuf::Int32s(v) => PurustSTBuf::Int32s(v.clone()),\n" <>
  "        PurustSTBuf::SharedInt32s(v) => PurustSTBuf::SharedInt32s(v.clone()),\n" <>
  "        PurustSTBuf::Ints(v) => PurustSTBuf::Ints(v.clone()),\n" <>
  "        PurustSTBuf::SharedInts(v) => PurustSTBuf::SharedInts(v.clone()),\n" <>
  "        PurustSTBuf::Numbers(v) => PurustSTBuf::Numbers(v.clone()),\n" <>
  "        PurustSTBuf::SharedNumbers(v) => PurustSTBuf::SharedNumbers(v.clone()),\n" <>
  "        PurustSTBuf::Bools(v) => PurustSTBuf::Bools(v.clone()),\n" <>
  "        PurustSTBuf::Boxed(v) => PurustSTBuf::Boxed(v.clone()),\n" <>
  "        PurustSTBuf::SharedBoxed(v) => PurustSTBuf::SharedBoxed(v.clone()),\n" <>
  "    };\n" <>
  "    purust_st_array_box(buf)\n" <>
  "}\n" <>
  "pub fn Data_Array_ST_cloneImpl() -> crate::UnknownType { crate::Value::Func1(purust_core::Func1::Static(Data_Array_ST_clone_now)) }\n" <>
  "#[inline]\n" <>
  "pub fn Data_Array_ST_length_ref_now(array: &crate::UnknownType) -> crate::UnknownType { crate::mk_int(purust_st_array(array).lock().len() as i64) }\n" <>
  "#[inline]\n" <>
  "pub fn Data_Array_ST_length_now(array: crate::UnknownType) -> crate::UnknownType { Data_Array_ST_length_ref_now(&array) }\n" <>
  "pub fn Data_Array_ST_lengthImpl() -> crate::UnknownType { crate::Value::Func1(purust_core::Func1::Static(Data_Array_ST_length_now)) }\n" <>
  "#[inline]\n" <>
  "pub fn Data_Array_ST_peek_now(index: i64, array: &crate::UnknownType) -> Option<crate::UnknownType> {\n" <>
  "    usize::try_from(index).ok().and_then(|i| purust_st_array(array).lock().get(i))\n" <>
  "}\n" <>
  "pub fn Data_Array_ST_peekImpl() -> crate::UnknownType {\n" <>
  "    crate::Value::Func4(purust_core::Func4::Static(|just, nothing, index, array| {\n" <>
  "        match Data_Array_ST_peek_now(index.unwrap_int(), &array) { Some(v) => just.unwrap_func1()(v), None => nothing }\n" <>
  "    }))\n" <>
  "}\n" <>
  "#[inline]\n" <>
  "pub fn Data_Array_ST_poke_ref_now(index: i64, value: crate::UnknownType, array: &crate::UnknownType) -> crate::UnknownType {\n" <>
  "    match usize::try_from(index) {\n" <>
  "        Ok(i) => crate::mk_bool(purust_st_array(array).lock().set(i, value)),\n" <>
  "        Err(_) => crate::mk_bool(false),\n" <>
  "    }\n" <>
  "}\n" <>
  "#[inline]\n" <>
  "pub fn Data_Array_ST_poke_now(index: i64, value: crate::UnknownType, array: crate::UnknownType) -> crate::UnknownType {\n" <>
  "    Data_Array_ST_poke_ref_now(index, value, &array)\n" <>
  "}\n" <>
  "pub fn Data_Array_ST_pokeImpl() -> crate::UnknownType {\n" <>
  "    crate::Value::Func3(purust_core::Func3::Static(|index, value, array| Data_Array_ST_poke_ref_now(index.unwrap_int(), value, &array)))\n" <>
  "}\n" <>
  "#[inline]\n" <>
  "pub fn Data_Array_ST_pop_now(array: &crate::UnknownType) -> Option<crate::UnknownType> {\n" <>
  "    let mut buf = purust_st_array(array).lock();\n" <>
  "    match &mut *buf {\n" <>
  "        PurustSTBuf::Empty => None,\n" <>
  "        PurustSTBuf::Bytes(v) => v.pop().map(|b| crate::Value::Int(b as i64)),\n" <>
  "        PurustSTBuf::SharedBytes(_) => buf.materialize_owned_bytes().pop().map(|b| crate::Value::Int(b as i64)),\n" <>
  "        PurustSTBuf::Int32s(v) => v.pop().map(|x| crate::Value::Int(x as i64)),\n" <>
  "        PurustSTBuf::SharedInt32s(_) => buf.materialize_owned_int32s().pop().map(|x| crate::Value::Int(x as i64)),\n" <>
  "        PurustSTBuf::Ints(v) => v.pop().map(crate::Value::Int),\n" <>
  "        PurustSTBuf::SharedInts(_) => buf.materialize_owned_ints().pop().map(crate::Value::Int),\n" <>
  "        PurustSTBuf::Numbers(v) => v.pop().map(crate::Value::Number),\n" <>
  "        PurustSTBuf::SharedNumbers(_) => buf.materialize_owned_numbers().pop().map(crate::Value::Number),\n" <>
  "        PurustSTBuf::Bools(v) => v.pop().map(crate::Value::Bool),\n" <>
  "        PurustSTBuf::Boxed(v) => v.pop(),\n" <>
  "        PurustSTBuf::SharedBoxed(_) => buf.materialize_owned_boxed().pop(),\n" <>
  "    }\n" <>
  "}\n" <>
  "pub fn Data_Array_ST_popImpl() -> crate::UnknownType {\n" <>
  "    crate::Value::Func3(purust_core::Func3::Static(|just, nothing, array| purust_st_array_removed(just, nothing, Data_Array_ST_pop_now(&array))))\n" <>
  "}\n" <>
  "pub fn Data_Array_ST_shiftImpl() -> crate::UnknownType {\n" <>
  "    crate::Value::Func3(purust_core::Func3::Static(|just, nothing, array| {\n" <>
  "        let mut buf = purust_st_array(&array).lock();\n" <>
  "        let removed = match &mut *buf {\n" <>
  "            PurustSTBuf::Empty => None,\n" <>
  "            PurustSTBuf::Bytes(v) => if v.is_empty() { None } else { Some(crate::Value::Int(v.remove(0) as i64)) },\n" <>
  "            PurustSTBuf::SharedBytes(_) => { let v = buf.materialize_owned_bytes(); if v.is_empty() { None } else { Some(crate::Value::Int(v.remove(0) as i64)) } }\n" <>
  "            PurustSTBuf::Int32s(v) => if v.is_empty() { None } else { Some(crate::Value::Int(v.remove(0) as i64)) },\n" <>
  "            PurustSTBuf::SharedInt32s(_) => { let v = buf.materialize_owned_int32s(); if v.is_empty() { None } else { Some(crate::Value::Int(v.remove(0) as i64)) } }\n" <>
  "            PurustSTBuf::Ints(v) => if v.is_empty() { None } else { Some(crate::Value::Int(v.remove(0))) },\n" <>
  "            PurustSTBuf::SharedInts(_) => { let v = buf.materialize_owned_ints(); if v.is_empty() { None } else { Some(crate::Value::Int(v.remove(0))) } }\n" <>
  "            PurustSTBuf::Numbers(v) => if v.is_empty() { None } else { Some(crate::Value::Number(v.remove(0))) },\n" <>
  "            PurustSTBuf::SharedNumbers(_) => { let v = buf.materialize_owned_numbers(); if v.is_empty() { None } else { Some(crate::Value::Number(v.remove(0))) } }\n" <>
  "            PurustSTBuf::Bools(v) => if v.is_empty() { None } else { Some(crate::Value::Bool(v.remove(0))) },\n" <>
  "            PurustSTBuf::Boxed(v) => if v.is_empty() { None } else { Some(v.remove(0)) },\n" <>
  "            PurustSTBuf::SharedBoxed(_) => { let v = buf.materialize_owned_boxed(); if v.is_empty() { None } else { Some(v.remove(0)) } }\n" <>
  "        };\n" <>
  "        purust_st_array_removed(just, nothing, removed)\n" <>
  "    }))\n" <>
  "}\n\n"
