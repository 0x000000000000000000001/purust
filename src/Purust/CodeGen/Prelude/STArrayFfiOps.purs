-- | Mutation, splice, sort, and assoc-array operations for upgraded `Data.Array.ST` FFI.
module Purust.CodeGen.Prelude.STArrayFfiOps
  ( stArrayFfiOpsSource
  ) where

import Prelude

stArrayFfiOpsSource :: String
stArrayFfiOpsSource =
  "#[inline]\n" <>
  "pub fn Data_Array_ST_push_ref_now(value: crate::UnknownType, array: &crate::UnknownType) -> crate::UnknownType {\n" <>
  "    let mut buf = purust_st_array(array).lock();\n" <>
  "    let len = match &mut *buf {\n" <>
  "        PurustSTBuf::Empty => {\n" <>
  "            *buf = match value {\n" <>
  "                crate::Value::Int(n) => {\n" <>
  "                    if (0..=255).contains(&n) { PurustSTBuf::Bytes(vec![n as u8]) }\n" <>
  "                    else if let Ok(n32) = i32::try_from(n) { PurustSTBuf::Int32s(vec![n32]) }\n" <>
  "                    else { PurustSTBuf::Ints(vec![n]) }\n" <>
  "                }\n" <>
  "                crate::Value::Number(x) => PurustSTBuf::Numbers(vec![x]),\n" <>
  "                crate::Value::Bool(b) => PurustSTBuf::Bools(vec![b]),\n" <>
  "                other => PurustSTBuf::Boxed(vec![other]),\n" <>
  "            };\n" <>
  "            1\n" <>
  "        }\n" <>
  "        PurustSTBuf::Bytes(v) => {\n" <>
  "            if let crate::Value::Int(n) = value {\n" <>
  "                if (0..=255).contains(&n) { v.push(n as u8); v.len() }\n" <>
  "                else if let Ok(n32) = i32::try_from(n) { let p = buf.promote_bytes_to_i32(); p.push(n32); p.len() }\n" <>
  "                else { let p = buf.promote_bytes_to_i64(); p.push(n); p.len() }\n" <>
  "            } else { let b = buf.to_boxed(); b.push(value); b.len() }\n" <>
  "        }\n" <>
  "        PurustSTBuf::SharedBytes(_) => {\n" <>
  "            if let crate::Value::Int(n) = value {\n" <>
  "                if (0..=255).contains(&n) { let v = buf.materialize_owned_bytes(); v.push(n as u8); v.len() }\n" <>
  "                else if let Ok(n32) = i32::try_from(n) { let p = buf.promote_bytes_to_i32(); p.push(n32); p.len() }\n" <>
  "                else { let p = buf.promote_bytes_to_i64(); p.push(n); p.len() }\n" <>
  "            } else { let b = buf.to_boxed(); b.push(value); b.len() }\n" <>
  "        }\n" <>
  "        PurustSTBuf::Int32s(v) => {\n" <>
  "            if let crate::Value::Int(n) = value {\n" <>
  "                if let Ok(n32) = i32::try_from(n) { v.push(n32); v.len() }\n" <>
  "                else { let p = buf.promote_i32_to_i64(); p.push(n); p.len() }\n" <>
  "            } else { let b = buf.to_boxed(); b.push(value); b.len() }\n" <>
  "        }\n" <>
  "        PurustSTBuf::SharedInt32s(_) => {\n" <>
  "            if let crate::Value::Int(n) = value {\n" <>
  "                if let Ok(n32) = i32::try_from(n) { let v = buf.materialize_owned_int32s(); v.push(n32); v.len() }\n" <>
  "                else { let p = buf.promote_i32_to_i64(); p.push(n); p.len() }\n" <>
  "            } else { let b = buf.to_boxed(); b.push(value); b.len() }\n" <>
  "        }\n" <>
  "        PurustSTBuf::Ints(v) => {\n" <>
  "            if let crate::Value::Int(n) = value { v.push(n); v.len() } else { let b = buf.to_boxed(); b.push(value); b.len() }\n" <>
  "        }\n" <>
  "        PurustSTBuf::SharedInts(_) => {\n" <>
  "            if let crate::Value::Int(n) = value { let v = buf.materialize_owned_ints(); v.push(n); v.len() } else { let b = buf.to_boxed(); b.push(value); b.len() }\n" <>
  "        }\n" <>
  "        PurustSTBuf::Numbers(v) => {\n" <>
  "            if let crate::Value::Number(x) = value { v.push(x); v.len() } else { let b = buf.to_boxed(); b.push(value); b.len() }\n" <>
  "        }\n" <>
  "        PurustSTBuf::SharedNumbers(_) => {\n" <>
  "            if let crate::Value::Number(x) = value { let v = buf.materialize_owned_numbers(); v.push(x); v.len() } else { let b = buf.to_boxed(); b.push(value); b.len() }\n" <>
  "        }\n" <>
  "        PurustSTBuf::Bools(v) => {\n" <>
  "            if let crate::Value::Bool(x) = value { v.push(x); v.len() } else { let b = buf.to_boxed(); b.push(value); b.len() }\n" <>
  "        }\n" <>
  "        PurustSTBuf::Boxed(v) => { v.push(value); v.len() }\n" <>
  "        PurustSTBuf::SharedBoxed(_) => { let v = buf.materialize_owned_boxed(); v.push(value); v.len() }\n" <>
  "    };\n" <>
  "    crate::mk_int(len as i64)\n" <>
  "}\n" <>
  "#[inline]\n" <>
  "pub fn Data_Array_ST_push_int_ref_now(n: i64, array: &crate::UnknownType) -> crate::UnknownType {\n" <>
  "    let mut buf = purust_st_array(array).lock();\n" <>
  "    let len = match &mut *buf {\n" <>
  "        PurustSTBuf::Int32s(v) => {\n" <>
  "            if let Ok(n32) = i32::try_from(n) { v.push(n32); v.len() }\n" <>
  "            else { let p = buf.promote_i32_to_i64(); p.push(n); p.len() }\n" <>
  "        }\n" <>
  "        PurustSTBuf::Bytes(v) => {\n" <>
  "            if (0..=255).contains(&n) { v.push(n as u8); v.len() }\n" <>
  "            else if let Ok(n32) = i32::try_from(n) { let p = buf.promote_bytes_to_i32(); p.push(n32); p.len() }\n" <>
  "            else { let p = buf.promote_bytes_to_i64(); p.push(n); p.len() }\n" <>
  "        }\n" <>
  "        PurustSTBuf::Empty => {\n" <>
  "            *buf = if (0..=255).contains(&n) { PurustSTBuf::Bytes(vec![n as u8]) }\n" <>
  "                else if let Ok(n32) = i32::try_from(n) { PurustSTBuf::Int32s(vec![n32]) }\n" <>
  "                else { PurustSTBuf::Ints(vec![n]) };\n" <>
  "            1\n" <>
  "        }\n" <>
  "        PurustSTBuf::Ints(v) => { v.push(n); v.len() }\n" <>
  "        PurustSTBuf::SharedInt32s(_) => {\n" <>
  "            if let Ok(n32) = i32::try_from(n) { let v = buf.materialize_owned_int32s(); v.push(n32); v.len() }\n" <>
  "            else { let p = buf.promote_i32_to_i64(); p.push(n); p.len() }\n" <>
  "        }\n" <>
  "        PurustSTBuf::SharedBytes(_) => {\n" <>
  "            if (0..=255).contains(&n) { let v = buf.materialize_owned_bytes(); v.push(n as u8); v.len() }\n" <>
  "            else if let Ok(n32) = i32::try_from(n) { let p = buf.promote_bytes_to_i32(); p.push(n32); p.len() }\n" <>
  "            else { let p = buf.promote_bytes_to_i64(); p.push(n); p.len() }\n" <>
  "        }\n" <>
  "        PurustSTBuf::SharedInts(_) => { let v = buf.materialize_owned_ints(); v.push(n); v.len() }\n" <>
  "        PurustSTBuf::Boxed(v) => { v.push(crate::mk_int(n)); v.len() }\n" <>
  "        _ => { let b = buf.to_boxed(); b.push(crate::mk_int(n)); b.len() }\n" <>
  "    };\n" <>
  "    crate::mk_int(len as i64)\n" <>
  "}\n" <>
  "#[inline]\n" <>
  "pub fn Data_Array_ST_push_now(value: crate::UnknownType, array: crate::UnknownType) -> crate::UnknownType {\n" <>
  "    Data_Array_ST_push_ref_now(value, &array)\n" <>
  "}\n" <>
  "pub fn Data_Array_ST_pushImpl() -> crate::UnknownType {\n" <>
  "    crate::Value::Func2(purust_core::Func2::Static(Data_Array_ST_push_now))\n" <>
  "}\n" <>
  "#[inline]\n" <>
  "pub fn Data_Array_ST_pushAll_now(inserted: crate::UnknownType, array: crate::UnknownType) -> crate::UnknownType {\n" <>
  "    let mut buf = purust_st_array(&array).lock();\n" <>
  "    if matches!(inserted.resolve(), crate::Value::EmptyArray) { return crate::mk_int(buf.len() as i64); }\n" <>
  "    match (inserted.resolve(), &mut *buf) {\n" <>
  "        (crate::Value::ByteArray(ins), PurustSTBuf::Empty) => {\n" <>
  "            let len = ins.len(); *buf = PurustSTBuf::Bytes(ins.as_ref().clone()); return crate::mk_int(len as i64);\n" <>
  "        }\n" <>
  "        (crate::Value::ByteArray(ins), PurustSTBuf::Bytes(v)) => { v.extend_from_slice(ins.as_slice()); return crate::mk_int(v.len() as i64); }\n" <>
  "        (crate::Value::ByteArray(ins), PurustSTBuf::SharedBytes(_)) => { let v = buf.materialize_owned_bytes(); v.extend_from_slice(ins.as_slice()); return crate::mk_int(v.len() as i64); }\n" <>
  "        (crate::Value::ByteArray(ins), PurustSTBuf::Int32s(v)) => { v.extend(ins.iter().map(|&b| b as i32)); return crate::mk_int(v.len() as i64); }\n" <>
  "        (crate::Value::ByteArray(ins), PurustSTBuf::SharedInt32s(_)) => { let v = buf.materialize_owned_int32s(); v.extend(ins.iter().map(|&b| b as i32)); return crate::mk_int(v.len() as i64); }\n" <>
  "        (crate::Value::Int32Array(ins), PurustSTBuf::Bytes(_)) | (crate::Value::Int32Array(ins), PurustSTBuf::SharedBytes(_)) => { let v = buf.promote_bytes_to_i32(); v.extend_from_slice(ins.as_slice()); return crate::mk_int(v.len() as i64); }\n" <>
  "        (crate::Value::Int32Array(ins), PurustSTBuf::Empty) => { let len = ins.len(); *buf = PurustSTBuf::Int32s(ins.as_ref().clone()); return crate::mk_int(len as i64); }\n" <>
  "        (crate::Value::Int32Array(ins), PurustSTBuf::Int32s(v)) => { v.extend_from_slice(ins.as_slice()); return crate::mk_int(v.len() as i64); }\n" <>
  "        (crate::Value::Int32Array(ins), PurustSTBuf::SharedInt32s(_)) => { let v = buf.materialize_owned_int32s(); v.extend_from_slice(ins.as_slice()); return crate::mk_int(v.len() as i64); }\n" <>
  "        (crate::Value::Int32Array(ins), PurustSTBuf::Ints(v)) => { v.extend(ins.iter().map(|&x| x as i64)); return crate::mk_int(v.len() as i64); }\n" <>
  "        (crate::Value::Int32Array(ins), PurustSTBuf::SharedInts(_)) => { let v = buf.materialize_owned_ints(); v.extend(ins.iter().map(|&x| x as i64)); return crate::mk_int(v.len() as i64); }\n" <>
  "        (crate::Value::IntArray(ins), PurustSTBuf::Empty) => { let len = ins.len(); *buf = PurustSTBuf::Ints(ins.as_ref().clone()); return crate::mk_int(len as i64); }\n" <>
  "        (crate::Value::IntArray(ins), PurustSTBuf::Bytes(_)) | (crate::Value::IntArray(ins), PurustSTBuf::SharedBytes(_)) => { let v = buf.promote_bytes_to_i64(); v.extend_from_slice(ins.as_slice()); return crate::mk_int(v.len() as i64); }\n" <>
  "        (crate::Value::IntArray(ins), PurustSTBuf::Int32s(_)) | (crate::Value::IntArray(ins), PurustSTBuf::SharedInt32s(_)) => { let v = buf.promote_i32_to_i64(); v.extend_from_slice(ins.as_slice()); return crate::mk_int(v.len() as i64); }\n" <>
  "        (crate::Value::IntArray(ins), PurustSTBuf::Ints(v)) => { v.extend_from_slice(ins.as_slice()); return crate::mk_int(v.len() as i64); }\n" <>
  "        (crate::Value::IntArray(ins), PurustSTBuf::SharedInts(_)) => { let v = buf.materialize_owned_ints(); v.extend_from_slice(ins.as_slice()); return crate::mk_int(v.len() as i64); }\n" <>
  "        (crate::Value::NumberArray(ins), PurustSTBuf::Empty) => { let len = ins.len(); *buf = PurustSTBuf::Numbers(ins.as_ref().clone()); return crate::mk_int(len as i64); }\n" <>
  "        (crate::Value::NumberArray(ins), PurustSTBuf::Numbers(v)) => { v.extend_from_slice(ins.as_slice()); return crate::mk_int(v.len() as i64); }\n" <>
  "        (crate::Value::NumberArray(ins), PurustSTBuf::SharedNumbers(_)) => { let v = buf.materialize_owned_numbers(); v.extend_from_slice(ins.as_slice()); return crate::mk_int(v.len() as i64); }\n" <>
  "        _ => {}\n" <>
  "    }\n" <>
  "    let inserted = inserted.unwrap_array();\n" <>
  "    let boxed = buf.to_boxed();\n" <>
  "    boxed.extend(inserted.iter().cloned());\n" <>
  "    crate::mk_int(boxed.len() as i64)\n" <>
  "}\n" <>
  "pub fn Data_Array_ST_pushAllImpl() -> crate::UnknownType {\n" <>
  "    crate::Value::Func2(purust_core::Func2::Static(Data_Array_ST_pushAll_now))\n" <>
  "}\n" <>
  "pub fn Data_Array_ST_unshiftAllImpl() -> crate::UnknownType {\n" <>
  "    crate::Value::Func2(purust_core::Func2::Static(|inserted, array| {\n" <>
  "        let mut buf = purust_st_array(&array).lock();\n" <>
  "        if matches!(inserted.resolve(), crate::Value::EmptyArray) { return crate::mk_int(buf.len() as i64); }\n" <>
  "        match (inserted.resolve(), &mut *buf) {\n" <>
  "            (crate::Value::ByteArray(ins), PurustSTBuf::Empty) => { let len = ins.len(); *buf = PurustSTBuf::Bytes(ins.as_ref().clone()); return crate::mk_int(len as i64); }\n" <>
  "            (crate::Value::ByteArray(ins), PurustSTBuf::Bytes(v)) => { v.splice(0..0, ins.iter().copied()); return crate::mk_int(v.len() as i64); }\n" <>
  "            (crate::Value::ByteArray(ins), PurustSTBuf::SharedBytes(_)) => { let v = buf.materialize_owned_bytes(); v.splice(0..0, ins.iter().copied()); return crate::mk_int(v.len() as i64); }\n" <>
  "            (crate::Value::Int32Array(ins), PurustSTBuf::Empty) => { let len = ins.len(); *buf = PurustSTBuf::Int32s(ins.as_ref().clone()); return crate::mk_int(len as i64); }\n" <>
  "            (crate::Value::Int32Array(ins), PurustSTBuf::Int32s(v)) => { v.splice(0..0, ins.iter().copied()); return crate::mk_int(v.len() as i64); }\n" <>
  "            (crate::Value::Int32Array(ins), PurustSTBuf::SharedInt32s(_)) => { let v = buf.materialize_owned_int32s(); v.splice(0..0, ins.iter().copied()); return crate::mk_int(v.len() as i64); }\n" <>
  "            (crate::Value::IntArray(ins), PurustSTBuf::Empty) => { let len = ins.len(); *buf = PurustSTBuf::Ints(ins.as_ref().clone()); return crate::mk_int(len as i64); }\n" <>
  "            (crate::Value::IntArray(ins), PurustSTBuf::Ints(v)) => { v.splice(0..0, ins.iter().copied()); return crate::mk_int(v.len() as i64); }\n" <>
  "            (crate::Value::IntArray(ins), PurustSTBuf::SharedInts(_)) => { let v = buf.materialize_owned_ints(); v.splice(0..0, ins.iter().copied()); return crate::mk_int(v.len() as i64); }\n" <>
  "            (crate::Value::NumberArray(ins), PurustSTBuf::Empty) => { let len = ins.len(); *buf = PurustSTBuf::Numbers(ins.as_ref().clone()); return crate::mk_int(len as i64); }\n" <>
  "            (crate::Value::NumberArray(ins), PurustSTBuf::Numbers(v)) => { v.splice(0..0, ins.iter().copied()); return crate::mk_int(v.len() as i64); }\n" <>
  "            (crate::Value::NumberArray(ins), PurustSTBuf::SharedNumbers(_)) => { let v = buf.materialize_owned_numbers(); v.splice(0..0, ins.iter().copied()); return crate::mk_int(v.len() as i64); }\n" <>
  "            _ => {}\n" <>
  "        }\n" <>
  "        let inserted = inserted.unwrap_array();\n" <>
  "        let boxed = buf.to_boxed();\n" <>
  "        boxed.splice(0..0, inserted.iter().cloned());\n" <>
  "        crate::mk_int(boxed.len() as i64)\n" <>
  "    }))\n" <>
  "}\n" <>
  "#[inline]\n" <>
  "pub fn Data_Array_ST_splice_now(index: i64, count: i64, inserted: crate::UnknownType, array: crate::UnknownType) -> crate::UnknownType {\n" <>
  "    let mut buf = purust_st_array(&array).lock();\n" <>
  "    let length = buf.len();\n" <>
  "    let start = if index < 0 { length.saturating_sub(index.unsigned_abs() as usize) } else { (index as usize).min(length) };\n" <>
  "    let removed = (count.max(0) as usize).min(length - start);\n" <>
  "    if matches!(&*buf, PurustSTBuf::Bytes(_) | PurustSTBuf::SharedBytes(_) | PurustSTBuf::Empty) {\n" <>
  "        let all_u8: Option<Vec<u8>> = match inserted.resolve() {\n" <>
  "            crate::Value::EmptyArray => Some(Vec::new()),\n" <>
  "            crate::Value::ByteArray(ins) => Some(ins.as_ref().clone()),\n" <>
  "            crate::Value::Int32Array(ins) => {\n" <>
  "                let mut tmp = Vec::with_capacity(ins.len());\n" <>
  "                let mut ok = true;\n" <>
  "                for &n in ins.iter() { if (0..=255).contains(&n) { tmp.push(n as u8); } else { ok = false; break; } }\n" <>
  "                if ok { Some(tmp) } else { None }\n" <>
  "            }\n" <>
  "            crate::Value::Array(ins) => {\n" <>
  "                let mut tmp = Vec::with_capacity(ins.len());\n" <>
  "                let mut ok = true;\n" <>
  "                for item in ins.iter() { if let crate::Value::Int(n) = item.resolve() { if (0..=255).contains(n) { tmp.push(*n as u8); continue; } } ok = false; break; }\n" <>
  "                if ok { Some(tmp) } else { None }\n" <>
  "            }\n" <>
  "            _ => None,\n" <>
  "        };\n" <>
  "        if let Some(ins_u8) = all_u8 {\n" <>
  "            match &mut *buf {\n" <>
  "                PurustSTBuf::Empty => { if !ins_u8.is_empty() { *buf = PurustSTBuf::Bytes(ins_u8); } return crate::Value::EmptyArray; }\n" <>
  "                PurustSTBuf::Bytes(v) => { let r: Vec<u8> = v.splice(start..start + removed, ins_u8).collect(); return crate::mk_byte_array(r); }\n" <>
  "                PurustSTBuf::SharedBytes(_) => { let r: Vec<u8> = buf.materialize_owned_bytes().splice(start..start + removed, ins_u8).collect(); return crate::mk_byte_array(r); }\n" <>
  "                _ => unreachable!(),\n" <>
  "            }\n" <>
  "        }\n" <>
  "    }\n" <>
  "    if matches!(&*buf, PurustSTBuf::Bytes(_) | PurustSTBuf::SharedBytes(_) | PurustSTBuf::Int32s(_) | PurustSTBuf::SharedInt32s(_) | PurustSTBuf::Empty) {\n" <>
  "        let all_i32: Option<Vec<i32>> = match inserted.resolve() {\n" <>
  "            crate::Value::EmptyArray => Some(Vec::new()),\n" <>
  "            crate::Value::ByteArray(ins) => Some(ins.iter().map(|&b| b as i32).collect()),\n" <>
  "            crate::Value::Int32Array(ins) => Some(ins.as_ref().clone()),\n" <>
  "            crate::Value::Array(ins) => {\n" <>
  "                let mut tmp = Vec::with_capacity(ins.len());\n" <>
  "                let mut ok = true;\n" <>
  "                for item in ins.iter() { if let crate::Value::Int(n) = item.resolve() { if let Ok(n32) = i32::try_from(*n) { tmp.push(n32); continue; } } ok = false; break; }\n" <>
  "                if ok { Some(tmp) } else { None }\n" <>
  "            }\n" <>
  "            _ => None,\n" <>
  "        };\n" <>
  "        if let Some(ins_ints) = all_i32 {\n" <>
  "            match &mut *buf {\n" <>
  "                PurustSTBuf::Empty => { if !ins_ints.is_empty() { *buf = PurustSTBuf::Int32s(ins_ints); } return crate::Value::EmptyArray; }\n" <>
  "                PurustSTBuf::Bytes(_) | PurustSTBuf::SharedBytes(_) => { let r: Vec<i32> = buf.promote_bytes_to_i32().splice(start..start + removed, ins_ints).collect(); return crate::mk_int32_array(r); }\n" <>
  "                PurustSTBuf::Int32s(v) => { let r: Vec<i32> = v.splice(start..start + removed, ins_ints).collect(); return crate::mk_int32_array(r); }\n" <>
  "                PurustSTBuf::SharedInt32s(_) => { let r: Vec<i32> = buf.materialize_owned_int32s().splice(start..start + removed, ins_ints).collect(); return crate::mk_int32_array(r); }\n" <>
  "                _ => unreachable!(),\n" <>
  "            }\n" <>
  "        }\n" <>
  "    }\n" <>
  "    if matches!(&*buf, PurustSTBuf::Ints(_) | PurustSTBuf::SharedInts(_) | PurustSTBuf::Empty) {\n" <>
  "        let all_ints: Option<Vec<i64>> = match inserted.resolve() {\n" <>
  "            crate::Value::EmptyArray => Some(Vec::new()),\n" <>
  "            crate::Value::ByteArray(ins) => Some(ins.iter().map(|&b| b as i64).collect()),\n" <>
  "            crate::Value::Int32Array(ins) => Some(ins.iter().map(|&x| x as i64).collect()),\n" <>
  "            crate::Value::IntArray(ins) => Some(ins.as_ref().clone()),\n" <>
  "            crate::Value::Array(ins) => {\n" <>
  "                let mut tmp = Vec::with_capacity(ins.len());\n" <>
  "                let mut ok = true;\n" <>
  "                for item in ins.iter() { if let crate::Value::Int(n) = item.resolve() { tmp.push(*n); } else { ok = false; break; } }\n" <>
  "                if ok { Some(tmp) } else { None }\n" <>
  "            }\n" <>
  "            _ => None,\n" <>
  "        };\n" <>
  "        if let Some(ins_ints) = all_ints {\n" <>
  "            match &mut *buf {\n" <>
  "                PurustSTBuf::Empty => { if !ins_ints.is_empty() { *buf = PurustSTBuf::Ints(ins_ints); } return crate::Value::EmptyArray; }\n" <>
  "                PurustSTBuf::Ints(v) => { let r: Vec<i64> = v.splice(start..start + removed, ins_ints).collect(); return crate::mk_int_array(r); }\n" <>
  "                PurustSTBuf::SharedInts(_) => { let r: Vec<i64> = buf.materialize_owned_ints().splice(start..start + removed, ins_ints).collect(); return crate::mk_int_array(r); }\n" <>
  "                _ => unreachable!(),\n" <>
  "            }\n" <>
  "        }\n" <>
  "    }\n" <>
  "    let inserted = inserted.unwrap_array();\n" <>
  "    let boxed = buf.to_boxed();\n" <>
  "    let result = boxed.splice(start..start + removed, inserted.iter().cloned()).collect();\n" <>
  "    crate::mk_array(result)\n" <>
  "}\n" <>
  "pub fn Data_Array_ST_spliceImpl() -> crate::UnknownType {\n" <>
  "    crate::Value::Func4(purust_core::Func4::Static(|index, count, inserted, array| Data_Array_ST_splice_now(index.unwrap_int(), count.unwrap_int(), inserted, array)))\n" <>
  "}\n" <>
  "#[inline]\n" <>
  "pub fn Data_Array_ST_sort_ints_asc_now(array: crate::UnknownType) -> crate::UnknownType {\n" <>
  "    {\n" <>
  "        let mut buf = purust_st_array(&array).lock();\n" <>
  "        match &mut *buf {\n" <>
  "            PurustSTBuf::Empty => {}\n" <>
  "            PurustSTBuf::Bytes(v) => v.sort_unstable(),\n" <>
  "            PurustSTBuf::SharedBytes(_) => buf.materialize_owned_bytes().sort_unstable(),\n" <>
  "            PurustSTBuf::Int32s(v) => v.sort_unstable(),\n" <>
  "            PurustSTBuf::SharedInt32s(_) => buf.materialize_owned_int32s().sort_unstable(),\n" <>
  "            PurustSTBuf::Ints(v) => v.sort_unstable(),\n" <>
  "            PurustSTBuf::SharedInts(_) => buf.materialize_owned_ints().sort_unstable(),\n" <>
  "            _ => buf.to_boxed().sort_by(|l, r| l.unwrap_int().cmp(&r.unwrap_int())),\n" <>
  "        }\n" <>
  "    }\n" <>
  "    array\n" <>
  "}\n" <>
  "#[inline]\n" <>
  "pub fn Data_Array_ST_sort_ints_desc_now(array: crate::UnknownType) -> crate::UnknownType {\n" <>
  "    {\n" <>
  "        let mut buf = purust_st_array(&array).lock();\n" <>
  "        match &mut *buf {\n" <>
  "            PurustSTBuf::Empty => {}\n" <>
  "            PurustSTBuf::Bytes(v) => v.sort_unstable_by(|a, b| b.cmp(a)),\n" <>
  "            PurustSTBuf::SharedBytes(_) => buf.materialize_owned_bytes().sort_unstable_by(|a, b| b.cmp(a)),\n" <>
  "            PurustSTBuf::Int32s(v) => v.sort_unstable_by(|a, b| b.cmp(a)),\n" <>
  "            PurustSTBuf::SharedInt32s(_) => buf.materialize_owned_int32s().sort_unstable_by(|a, b| b.cmp(a)),\n" <>
  "            PurustSTBuf::Ints(v) => v.sort_unstable_by(|a, b| b.cmp(a)),\n" <>
  "            PurustSTBuf::SharedInts(_) => buf.materialize_owned_ints().sort_unstable_by(|a, b| b.cmp(a)),\n" <>
  "            _ => buf.to_boxed().sort_by(|l, r| r.unwrap_int().cmp(&l.unwrap_int())),\n" <>
  "        }\n" <>
  "    }\n" <>
  "    array\n" <>
  "}\n" <>
  "#[inline]\n" <>
  "pub fn Data_Array_ST_sort_by_inline<F: FnMut(&crate::UnknownType, &crate::UnknownType) -> std::cmp::Ordering>(mut cmp: F, array: crate::UnknownType) -> crate::UnknownType {\n" <>
  "    {\n" <>
  "        let mut buf = purust_st_array(&array).lock();\n" <>
  "        match &mut *buf {\n" <>
  "            PurustSTBuf::Empty => {}\n" <>
  "            PurustSTBuf::Bytes(v) => v.sort_by(|&l, &r| cmp(&crate::Value::Int(l as i64), &crate::Value::Int(r as i64))),\n" <>
  "            PurustSTBuf::SharedBytes(_) => buf.materialize_owned_bytes().sort_by(|&l, &r| cmp(&crate::Value::Int(l as i64), &crate::Value::Int(r as i64))),\n" <>
  "            PurustSTBuf::Int32s(v) => v.sort_by(|&l, &r| cmp(&crate::Value::Int(l as i64), &crate::Value::Int(r as i64))),\n" <>
  "            PurustSTBuf::SharedInt32s(_) => buf.materialize_owned_int32s().sort_by(|&l, &r| cmp(&crate::Value::Int(l as i64), &crate::Value::Int(r as i64))),\n" <>
  "            PurustSTBuf::Ints(v) => v.sort_by(|&l, &r| cmp(&crate::Value::Int(l), &crate::Value::Int(r))),\n" <>
  "            PurustSTBuf::SharedInts(_) => buf.materialize_owned_ints().sort_by(|&l, &r| cmp(&crate::Value::Int(l), &crate::Value::Int(r))),\n" <>
  "            PurustSTBuf::Numbers(v) => v.sort_by(|&l, &r| cmp(&crate::Value::Number(l), &crate::Value::Number(r))),\n" <>
  "            PurustSTBuf::SharedNumbers(_) => buf.materialize_owned_numbers().sort_by(|&l, &r| cmp(&crate::Value::Number(l), &crate::Value::Number(r))),\n" <>
  "            PurustSTBuf::Bools(v) => v.sort_by(|&l, &r| cmp(&crate::Value::Bool(l), &crate::Value::Bool(r))),\n" <>
  "            PurustSTBuf::Boxed(v) => v.sort_by(|l, r| cmp(l, r)),\n" <>
  "            PurustSTBuf::SharedBoxed(_) => buf.materialize_owned_boxed().sort_by(|l, r| cmp(l, r)),\n" <>
  "        }\n" <>
  "    }\n" <>
  "    array\n" <>
  "}\n" <>
  "#[inline]\n" <>
  "pub fn Data_Array_ST_sort_with_inline<K, KF: FnMut(&crate::UnknownType) -> K, CF: FnMut(&K, &K) -> std::cmp::Ordering>(mut key_fn: KF, mut cmp: CF, array: crate::UnknownType) -> crate::UnknownType {\n" <>
  "    {\n" <>
  "        let mut buf = purust_st_array(&array).lock();\n" <>
  "        let next = match &*buf {\n" <>
  "            PurustSTBuf::Empty => None,\n" <>
  "            PurustSTBuf::Bytes(vs) => {\n" <>
  "                let sl = vs.as_slice(); let mut pairs: Vec<(K, usize)> = (0..sl.len()).map(|i| (key_fn(&crate::Value::Int(sl[i] as i64)), i)).collect();\n" <>
  "                pairs.sort_unstable_by(|a, b| cmp(&a.0, &b.0).then_with(|| a.1.cmp(&b.1)));\n" <>
  "                Some(PurustSTBuf::Bytes(pairs.into_iter().map(|(_, i)| sl[i]).collect()))\n" <>
  "            }\n" <>
  "            PurustSTBuf::SharedBytes(vs) => {\n" <>
  "                let sl = vs.as_slice(); let mut pairs: Vec<(K, usize)> = (0..sl.len()).map(|i| (key_fn(&crate::Value::Int(sl[i] as i64)), i)).collect();\n" <>
  "                pairs.sort_unstable_by(|a, b| cmp(&a.0, &b.0).then_with(|| a.1.cmp(&b.1)));\n" <>
  "                Some(PurustSTBuf::Bytes(pairs.into_iter().map(|(_, i)| sl[i]).collect()))\n" <>
  "            }\n" <>
  "            PurustSTBuf::Int32s(vs) => {\n" <>
  "                let sl = vs.as_slice(); let mut pairs: Vec<(K, usize)> = (0..sl.len()).map(|i| (key_fn(&crate::Value::Int(sl[i] as i64)), i)).collect();\n" <>
  "                pairs.sort_unstable_by(|a, b| cmp(&a.0, &b.0).then_with(|| a.1.cmp(&b.1)));\n" <>
  "                Some(PurustSTBuf::Int32s(pairs.into_iter().map(|(_, i)| sl[i]).collect()))\n" <>
  "            }\n" <>
  "            PurustSTBuf::SharedInt32s(vs) => {\n" <>
  "                let sl = vs.as_slice(); let mut pairs: Vec<(K, usize)> = (0..sl.len()).map(|i| (key_fn(&crate::Value::Int(sl[i] as i64)), i)).collect();\n" <>
  "                pairs.sort_unstable_by(|a, b| cmp(&a.0, &b.0).then_with(|| a.1.cmp(&b.1)));\n" <>
  "                Some(PurustSTBuf::Int32s(pairs.into_iter().map(|(_, i)| sl[i]).collect()))\n" <>
  "            }\n" <>
  "            PurustSTBuf::Ints(vs) => {\n" <>
  "                let sl = vs.as_slice(); let mut pairs: Vec<(K, usize)> = (0..sl.len()).map(|i| (key_fn(&crate::Value::Int(sl[i])), i)).collect();\n" <>
  "                pairs.sort_unstable_by(|a, b| cmp(&a.0, &b.0).then_with(|| a.1.cmp(&b.1)));\n" <>
  "                Some(PurustSTBuf::Ints(pairs.into_iter().map(|(_, i)| sl[i]).collect()))\n" <>
  "            }\n" <>
  "            PurustSTBuf::SharedInts(vs) => {\n" <>
  "                let sl = vs.as_slice(); let mut pairs: Vec<(K, usize)> = (0..sl.len()).map(|i| (key_fn(&crate::Value::Int(sl[i])), i)).collect();\n" <>
  "                pairs.sort_unstable_by(|a, b| cmp(&a.0, &b.0).then_with(|| a.1.cmp(&b.1)));\n" <>
  "                Some(PurustSTBuf::Ints(pairs.into_iter().map(|(_, i)| sl[i]).collect()))\n" <>
  "            }\n" <>
  "            PurustSTBuf::Numbers(vs) => {\n" <>
  "                let sl = vs.as_slice(); let mut pairs: Vec<(K, usize)> = (0..sl.len()).map(|i| (key_fn(&crate::Value::Number(sl[i])), i)).collect();\n" <>
  "                pairs.sort_unstable_by(|a, b| cmp(&a.0, &b.0).then_with(|| a.1.cmp(&b.1)));\n" <>
  "                Some(PurustSTBuf::Numbers(pairs.into_iter().map(|(_, i)| sl[i]).collect()))\n" <>
  "            }\n" <>
  "            PurustSTBuf::SharedNumbers(vs) => {\n" <>
  "                let sl = vs.as_slice(); let mut pairs: Vec<(K, usize)> = (0..sl.len()).map(|i| (key_fn(&crate::Value::Number(sl[i])), i)).collect();\n" <>
  "                pairs.sort_unstable_by(|a, b| cmp(&a.0, &b.0).then_with(|| a.1.cmp(&b.1)));\n" <>
  "                Some(PurustSTBuf::Numbers(pairs.into_iter().map(|(_, i)| sl[i]).collect()))\n" <>
  "            }\n" <>
  "            PurustSTBuf::Bools(vs) => {\n" <>
  "                let mut pairs: Vec<(K, usize)> = (0..vs.len()).map(|i| (key_fn(&crate::Value::Bool(vs[i])), i)).collect();\n" <>
  "                pairs.sort_unstable_by(|a, b| cmp(&a.0, &b.0).then_with(|| a.1.cmp(&b.1)));\n" <>
  "                Some(PurustSTBuf::Bools(pairs.into_iter().map(|(_, i)| vs[i]).collect()))\n" <>
  "            }\n" <>
  "            PurustSTBuf::Boxed(vs) => {\n" <>
  "                let sl = vs.as_slice(); let mut pairs: Vec<(K, usize)> = (0..sl.len()).map(|i| (key_fn(&sl[i]), i)).collect();\n" <>
  "                pairs.sort_unstable_by(|a, b| cmp(&a.0, &b.0).then_with(|| a.1.cmp(&b.1)));\n" <>
  "                Some(PurustSTBuf::Boxed(pairs.into_iter().map(|(_, i)| sl[i].clone()).collect()))\n" <>
  "            }\n" <>
  "            PurustSTBuf::SharedBoxed(vs) => {\n" <>
  "                let sl = vs.as_slice(); let mut pairs: Vec<(K, usize)> = (0..sl.len()).map(|i| (key_fn(&sl[i]), i)).collect();\n" <>
  "                pairs.sort_unstable_by(|a, b| cmp(&a.0, &b.0).then_with(|| a.1.cmp(&b.1)));\n" <>
  "                Some(PurustSTBuf::Boxed(pairs.into_iter().map(|(_, i)| sl[i].clone()).collect()))\n" <>
  "            }\n" <>
  "        };\n" <>
  "        if let Some(n) = next { *buf = n; }\n" <>
  "    }\n" <>
  "    array\n" <>
  "}\n" <>
  "pub fn Data_Array_ST_sortByImpl() -> crate::UnknownType {\n" <>
  "    crate::Value::Func3(purust_core::Func3::Static(|compare, from_ordering, array| {\n" <>
  "        let compare = compare.unwrap_func2();\n" <>
  "        let from_ordering = from_ordering.unwrap_func1();\n" <>
  "        Data_Array_ST_sort_by_inline(|l, r| from_ordering(compare(l.clone(), r.clone())).unwrap_int().cmp(&0), array)\n" <>
  "    }))\n" <>
  "}\n" <>
  "pub fn Data_Array_ST_toAssocArrayImpl() -> crate::UnknownType {\n" <>
  "    crate::Value::Func1(purust_core::Func1::Static(|array| {\n" <>
  "        let guard = purust_st_array(&array).lock();\n" <>
  "        let mk = |index: usize, value: crate::UnknownType| crate::Record_index_value::into_value(crate::Record_index_value { index: Some(crate::mk_int(index as i64)), value: Some(value), ..Default::default() });\n" <>
  "        let out: Vec<crate::UnknownType> = match &*guard {\n" <>
  "            PurustSTBuf::Empty => Vec::new(),\n" <>
  "            PurustSTBuf::Bytes(vs) => vs.iter().enumerate().map(|(i, &b)| mk(i, crate::mk_int(b as i64))).collect(),\n" <>
  "            PurustSTBuf::SharedBytes(vs) => vs.iter().enumerate().map(|(i, &b)| mk(i, crate::mk_int(b as i64))).collect(),\n" <>
  "            PurustSTBuf::Int32s(vs) => vs.iter().enumerate().map(|(i, &v)| mk(i, crate::mk_int(v as i64))).collect(),\n" <>
  "            PurustSTBuf::SharedInt32s(vs) => vs.iter().enumerate().map(|(i, &v)| mk(i, crate::mk_int(v as i64))).collect(),\n" <>
  "            PurustSTBuf::Ints(vs) => vs.iter().enumerate().map(|(i, &v)| mk(i, crate::mk_int(v))).collect(),\n" <>
  "            PurustSTBuf::SharedInts(vs) => vs.iter().enumerate().map(|(i, &v)| mk(i, crate::mk_int(v))).collect(),\n" <>
  "            PurustSTBuf::Numbers(vs) => vs.iter().enumerate().map(|(i, &v)| mk(i, crate::mk_number(v))).collect(),\n" <>
  "            PurustSTBuf::SharedNumbers(vs) => vs.iter().enumerate().map(|(i, &v)| mk(i, crate::mk_number(v))).collect(),\n" <>
  "            PurustSTBuf::Bools(vs) => vs.iter().enumerate().map(|(i, &v)| mk(i, crate::mk_bool(v))).collect(),\n" <>
  "            PurustSTBuf::Boxed(vs) => vs.iter().enumerate().map(|(i, v)| mk(i, v.clone())).collect(),\n" <>
  "            PurustSTBuf::SharedBoxed(vs) => vs.iter().enumerate().map(|(i, v)| mk(i, v.clone())).collect(),\n" <>
  "        };\n" <>
  "        crate::mk_array(out)\n" <>
  "    }))\n" <>
  "}\n\n" <>
  "pub struct PurustSTByteGuard<'a> {\n" <>
  "    pub(crate) buf: &'a mut PurustSTBuf,\n" <>
  "    pub(crate) ptr: *mut u8,\n" <>
  "    pub(crate) len: usize,\n" <>
  "}\n\n" <>
  "impl<'a> PurustSTByteGuard<'a> {\n" <>
  "    #[inline(always)]\n" <>
  "    pub fn as_bytes_mut_slice(&mut self) -> Option<&mut [u8]> {\n" <>
  "        if !self.ptr.is_null() { Some(unsafe { std::slice::from_raw_parts_mut(self.ptr, self.len) }) } else { None }\n" <>
  "    }\n" <>
  "    #[inline(always)]\n" <>
  "    pub fn len(&self) -> usize {\n" <>
  "        if !self.ptr.is_null() { self.len } else { self.buf.len() }\n" <>
  "    }\n" <>
  "    #[inline(always)]\n" <>
  "    pub fn reserve(&mut self, additional: usize) {\n" <>
  "        if !self.ptr.is_null() {\n" <>
  "            if let PurustSTBuf::Bytes(v) = self.buf {\n" <>
  "                v.reserve(additional);\n" <>
  "                self.ptr = v.as_mut_ptr();\n" <>
  "            }\n" <>
  "        } else if let PurustSTBuf::Int32s(v) = self.buf {\n" <>
  "            v.reserve(additional);\n" <>
  "        }\n" <>
  "    }\n" <>
  "    #[inline(always)]\n" <>
  "    pub fn try_reserve(&mut self, additional: usize) -> std::result::Result<(), std::collections::TryReserveError> {\n" <>
  "        if !self.ptr.is_null() {\n" <>
  "            if let PurustSTBuf::Bytes(v) = self.buf {\n" <>
  "                v.try_reserve(additional)?;\n" <>
  "                self.ptr = v.as_mut_ptr();\n" <>
  "            }\n" <>
  "        } else if let PurustSTBuf::Int32s(v) = self.buf {\n" <>
  "            v.try_reserve(additional)?;\n" <>
  "        }\n" <>
  "        std::result::Result::Ok(())\n" <>
  "    }\n" <>
  "    #[inline(always)]\n" <>
  "    pub fn peek_partial(&self, i: i64) -> i64 {\n" <>
  "        let u = usize::try_from(i).expect(\"Partial STArray.peek: negative index\");\n" <>
  "        if !self.ptr.is_null() && u < self.len {\n" <>
  "            return unsafe { *self.ptr.add(u) as i64 };\n" <>
  "        }\n" <>
  "        self.peek_partial_slow(u)\n" <>
  "    }\n" <>
  "    #[cold]\n" <>
  "    #[inline(never)]\n" <>
  "    fn peek_partial_slow(&self, u: usize) -> i64 {\n" <>
  "        if !self.ptr.is_null() { panic!(\"Partial STArray.peek: index out of bounds\"); }\n" <>
  "        match &*self.buf {\n" <>
  "            PurustSTBuf::Int32s(v) => *v.get(u).expect(\"Partial STArray.peek: index out of bounds\") as i64,\n" <>
  "            _ => self.buf.get(u).expect(\"Partial STArray.peek: index out of bounds\").into_int(),\n" <>
  "        }\n" <>
  "    }\n" <>
  "    #[inline(always)]\n" <>
  "    pub fn peek(&self, i: i64) -> Option<i64> {\n" <>
  "        let u = usize::try_from(i).ok()?;\n" <>
  "        if !self.ptr.is_null() {\n" <>
  "            return if u < self.len { Some(unsafe { *self.ptr.add(u) as i64 }) } else { None };\n" <>
  "        }\n" <>
  "        match &*self.buf {\n" <>
  "            PurustSTBuf::Int32s(v) => v.get(u).map(|&x| x as i64),\n" <>
  "            _ => self.buf.get(u).map(|v| v.into_int()),\n" <>
  "        }\n" <>
  "    }\n" <>
  "    #[inline(always)]\n" <>
  "    pub fn poke_partial(&mut self, i: i64, v: i64) {\n" <>
  "        let u = usize::try_from(i).expect(\"Partial STArray.poke: negative index\");\n" <>
  "        if !self.ptr.is_null() && u < self.len && (v as u64) <= 255 {\n" <>
  "            unsafe { *self.ptr.add(u) = v as u8; }\n" <>
  "            return;\n" <>
  "        }\n" <>
  "        self.poke_partial_slow(u, v);\n" <>
  "    }\n" <>
  "    #[cold]\n" <>
  "    #[inline(never)]\n" <>
  "    fn poke_partial_slow(&mut self, u: usize, v: i64) {\n" <>
  "        if !self.ptr.is_null() {\n" <>
  "            if u >= self.len { panic!(\"Partial STArray.poke: index out of bounds\"); }\n" <>
  "            self.buf.promote_bytes_to_i32();\n" <>
  "            self.ptr = std::ptr::null_mut();\n" <>
  "            self.len = 0;\n" <>
  "        }\n" <>
  "        match self.buf {\n" <>
  "            PurustSTBuf::Int32s(vec) => { *vec.get_mut(u).expect(\"Partial STArray.poke: index out of bounds\") = v as i32; }\n" <>
  "            _ => { if !self.buf.set(u, crate::mk_int(v)) { panic!(\"Partial STArray.poke: index out of bounds\"); } }\n" <>
  "        }\n" <>
  "    }\n" <>
  "    #[inline(always)]\n" <>
  "    pub fn poke(&mut self, i: i64, v: i64) -> bool {\n" <>
  "        let Ok(u) = usize::try_from(i) else { return false; };\n" <>
  "        if !self.ptr.is_null() && u < self.len && (v as u64) <= 255 {\n" <>
  "            unsafe { *self.ptr.add(u) = v as u8; }\n" <>
  "            return true;\n" <>
  "        }\n" <>
  "        self.poke_slow(u, v)\n" <>
  "    }\n" <>
  "    #[cold]\n" <>
  "    #[inline(never)]\n" <>
  "    fn poke_slow(&mut self, u: usize, v: i64) -> bool {\n" <>
  "        if !self.ptr.is_null() {\n" <>
  "            if u >= self.len { return false; }\n" <>
  "            self.buf.promote_bytes_to_i32();\n" <>
  "            self.ptr = std::ptr::null_mut();\n" <>
  "            self.len = 0;\n" <>
  "        }\n" <>
  "        match self.buf {\n" <>
  "            PurustSTBuf::Int32s(vec) => { if let Some(s) = vec.get_mut(u) { *s = v as i32; true } else { false } }\n" <>
  "            _ => self.buf.set(u, crate::mk_int(v)),\n" <>
  "        }\n" <>
  "    }\n" <>
  "    #[inline(always)]\n" <>
  "    pub fn push(&mut self, v: i64) -> usize {\n" <>
  "        if !self.ptr.is_null() && (v as u64) <= 255 {\n" <>
  "            if let PurustSTBuf::Bytes(vec) = self.buf {\n" <>
  "                vec.push(v as u8);\n" <>
  "                self.ptr = vec.as_mut_ptr();\n" <>
  "                self.len = vec.len();\n" <>
  "                return self.len;\n" <>
  "            }\n" <>
  "        }\n" <>
  "        self.push_slow(v)\n" <>
  "    }\n" <>
  "    #[cold]\n" <>
  "    #[inline(never)]\n" <>
  "    fn push_slow(&mut self, v: i64) -> usize {\n" <>
  "        if !self.ptr.is_null() {\n" <>
  "            self.buf.promote_bytes_to_i32();\n" <>
  "            self.ptr = std::ptr::null_mut();\n" <>
  "            self.len = 0;\n" <>
  "        }\n" <>
  "        match self.buf {\n" <>
  "            PurustSTBuf::Int32s(vec) => { vec.push(v as i32); vec.len() }\n" <>
  "            PurustSTBuf::Ints(vec) => { vec.push(v); vec.len() }\n" <>
  "            _ => { let vec = self.buf.to_boxed(); vec.push(crate::mk_int(v)); vec.len() }\n" <>
  "        }\n" <>
  "    }\n" <>
  "    #[inline(always)]\n" <>
  "    pub fn pop(&mut self) -> Option<i64> {\n" <>
  "        if !self.ptr.is_null() {\n" <>
  "            if let PurustSTBuf::Bytes(vec) = self.buf {\n" <>
  "                let r = vec.pop().map(|b| b as i64);\n" <>
  "                self.len = vec.len();\n" <>
  "                return r;\n" <>
  "            }\n" <>
  "        }\n" <>
  "        match self.buf {\n" <>
  "            PurustSTBuf::Int32s(vec) => vec.pop().map(|x| x as i64),\n" <>
  "            _ => None,\n" <>
  "        }\n" <>
  "    }\n" <>
  "}\n"
