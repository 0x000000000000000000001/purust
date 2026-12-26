-- | Shared boxed array map/filter/fold/any/all helpers emitted into `purust_core`.
-- | Fast `Value::Array` slice loops stay generic and `#[inline]` (zero indirect call
-- | per element), while cold non-`Value::Array` fallbacks (`array_iter()`) are outlined
-- | behind `#[cold] #[inline(never)]` to avoid `__TEXT` bloat at call sites.
module Purust.CodeGen.Prelude.BoxedArrayOps
  ( boxedArrayOpsRuntimeSource
  ) where

import Prelude

boxedArrayOpsRuntimeSource :: String
boxedArrayOpsRuntimeSource =
  "#[cold]\n#[inline(never)]\n" <>
  "pub fn __purust_map_boxed_cow_slow(arr: UnknownType, f: &mut dyn FnMut(UnknownType) -> UnknownType) -> UnknownType {\n" <>
  "    let mut out: Vec<UnknownType> = Vec::with_capacity(arr.array_len());\n" <>
  "    for el in arr.array_iter() { out.push(f(el)); }\n" <>
  "    mk_array(out)\n" <>
  "}\n\n" <>
  "#[inline]\n" <>
  "pub fn __purust_map_boxed_cow<F: FnMut(UnknownType) -> UnknownType>(mut arr: UnknownType, mut f: F) -> UnknownType {\n" <>
  "    match &mut arr {\n" <>
  "        Value::EmptyArray => Value::EmptyArray,\n" <>
  "        Value::Array(rc) => if let Some(vec) = perceus_ptr::PerceusPtr::get_mut(rc) {\n" <>
  "            for slot in vec.iter_mut() {\n" <>
  "                let old = std::mem::replace(slot, Value::Unit);\n" <>
  "                std::mem::forget(std::mem::replace(slot, f(old)));\n" <>
  "            }\n" <>
  "            arr\n" <>
  "        } else {\n" <>
  "            let mut out: Vec<UnknownType> = Vec::with_capacity(rc.len());\n" <>
  "            for r in rc.iter() { out.push(f(r.clone())); }\n" <>
  "            mk_array(out)\n" <>
  "        },\n" <>
  "        _ => __purust_map_boxed_cow_slow(arr, &mut f),\n" <>
  "    }\n" <>
  "}\n\n" <>
  "#[cold]\n#[inline(never)]\n" <>
  "pub fn __purust_map_boxed_cow_idx_slow(arr: UnknownType, f: &mut dyn FnMut(usize, UnknownType) -> UnknownType) -> UnknownType {\n" <>
  "    let mut out: Vec<UnknownType> = Vec::with_capacity(arr.array_len());\n" <>
  "    for (i, el) in arr.array_iter().enumerate() { out.push(f(i, el)); }\n" <>
  "    mk_array(out)\n" <>
  "}\n\n" <>
  "#[inline]\n" <>
  "pub fn __purust_map_boxed_cow_idx<F: FnMut(usize, UnknownType) -> UnknownType>(mut arr: UnknownType, mut f: F) -> UnknownType {\n" <>
  "    match &mut arr {\n" <>
  "        Value::EmptyArray => Value::EmptyArray,\n" <>
  "        Value::Array(rc) => if let Some(vec) = perceus_ptr::PerceusPtr::get_mut(rc) {\n" <>
  "            for (i, slot) in vec.iter_mut().enumerate() {\n" <>
  "                let old = std::mem::replace(slot, Value::Unit);\n" <>
  "                std::mem::forget(std::mem::replace(slot, f(i, old)));\n" <>
  "            }\n" <>
  "            arr\n" <>
  "        } else {\n" <>
  "            let mut out: Vec<UnknownType> = Vec::with_capacity(rc.len());\n" <>
  "            for (i, r) in rc.iter().enumerate() { out.push(f(i, r.clone())); }\n" <>
  "            mk_array(out)\n" <>
  "        },\n" <>
  "        _ => __purust_map_boxed_cow_idx_slow(arr, &mut f),\n" <>
  "    }\n" <>
  "}\n\n" <>
  "#[cold]\n#[inline(never)]\n" <>
  "pub fn __purust_map_boxed_borrow_slow(arr: UnknownType, f: &mut dyn FnMut(&UnknownType) -> UnknownType) -> UnknownType {\n" <>
  "    let mut out: Vec<UnknownType> = Vec::with_capacity(arr.array_len());\n" <>
  "    for el in arr.array_iter() { out.push(f(&el)); }\n" <>
  "    mk_array(out)\n" <>
  "}\n\n" <>
  "#[inline]\n" <>
  "pub fn __purust_map_boxed_borrow<F: FnMut(&UnknownType) -> UnknownType>(mut arr: UnknownType, mut f: F) -> UnknownType {\n" <>
  "    match &mut arr {\n" <>
  "        Value::EmptyArray => Value::EmptyArray,\n" <>
  "        Value::Array(rc) => if let Some(vec) = perceus_ptr::PerceusPtr::get_mut(rc) {\n" <>
  "            for slot in vec.iter_mut() {\n" <>
  "                let old = std::mem::replace(slot, Value::Unit);\n" <>
  "                let res = f(&old);\n" <>
  "                std::mem::forget(std::mem::replace(slot, res));\n" <>
  "            }\n" <>
  "            arr\n" <>
  "        } else {\n" <>
  "            let mut out: Vec<UnknownType> = Vec::with_capacity(rc.len());\n" <>
  "            for r in rc.iter() { out.push(f(r)); }\n" <>
  "            mk_array(out)\n" <>
  "        },\n" <>
  "        _ => __purust_map_boxed_borrow_slow(arr, &mut f),\n" <>
  "    }\n" <>
  "}\n\n" <>
  "#[cold]\n#[inline(never)]\n" <>
  "pub fn __purust_map_boxed_borrow_idx_slow(arr: UnknownType, f: &mut dyn FnMut(usize, &UnknownType) -> UnknownType) -> UnknownType {\n" <>
  "    let mut out: Vec<UnknownType> = Vec::with_capacity(arr.array_len());\n" <>
  "    for (i, el) in arr.array_iter().enumerate() { out.push(f(i, &el)); }\n" <>
  "    mk_array(out)\n" <>
  "}\n\n" <>
  "#[inline]\n" <>
  "pub fn __purust_map_boxed_borrow_idx<F: FnMut(usize, &UnknownType) -> UnknownType>(mut arr: UnknownType, mut f: F) -> UnknownType {\n" <>
  "    match &mut arr {\n" <>
  "        Value::EmptyArray => Value::EmptyArray,\n" <>
  "        Value::Array(rc) => if let Some(vec) = perceus_ptr::PerceusPtr::get_mut(rc) {\n" <>
  "            for (i, slot) in vec.iter_mut().enumerate() {\n" <>
  "                let old = std::mem::replace(slot, Value::Unit);\n" <>
  "                let res = f(i, &old);\n" <>
  "                std::mem::forget(std::mem::replace(slot, res));\n" <>
  "            }\n" <>
  "            arr\n" <>
  "        } else {\n" <>
  "            let mut out: Vec<UnknownType> = Vec::with_capacity(rc.len());\n" <>
  "            for (i, r) in rc.iter().enumerate() { out.push(f(i, r)); }\n" <>
  "            mk_array(out)\n" <>
  "        },\n" <>
  "        _ => __purust_map_boxed_borrow_idx_slow(arr, &mut f),\n" <>
  "    }\n" <>
  "}\n\n" <>
  "#[cold]\n#[inline(never)]\n" <>
  "pub fn __purust_materialize_boxed_slice(arr: &UnknownType) -> Vec<UnknownType> {\n" <>
  "    let mut out = Vec::with_capacity(arr.array_len());\n" <>
  "    for el in arr.array_iter() { out.push(el); }\n" <>
  "    out\n" <>
  "}\n\n" <>
  "#[inline(always)]\n" <>
  "pub fn __purust_boxed_slice_cow<'a>(arr: &'a UnknownType) -> std::borrow::Cow<'a, [UnknownType]> {\n" <>
  "    if let Some(slice) = arr.boxed_array_slice_now() {\n" <>
  "        std::borrow::Cow::Borrowed(slice)\n" <>
  "    } else {\n" <>
  "        std::borrow::Cow::Owned(__purust_materialize_boxed_slice(arr))\n" <>
  "    }\n" <>
  "}\n\n" <>
  "#[cold]\n#[inline(never)]\n" <>
  "pub fn __purust_for_each_boxed_ref_slow(arr: &UnknownType, f: &mut dyn FnMut(&UnknownType)) {\n" <>
  "    for el in arr.array_iter() { f(&el); }\n" <>
  "}\n\n" <>
  "#[inline(always)]\n" <>
  "pub fn __purust_for_each_boxed_ref<F: FnMut(&UnknownType)>(arr: &UnknownType, mut f: F) {\n" <>
  "    if let Some(slice) = arr.boxed_array_slice_now() {\n" <>
  "        for el in slice.iter() { f(el); }\n" <>
  "    } else {\n" <>
  "        __purust_for_each_boxed_ref_slow(arr, &mut f);\n" <>
  "    }\n" <>
  "}\n\n" <>
  "#[cold]\n#[inline(never)]\n" <>
  "pub fn __purust_fold_boxed_ref_slow<A>(arr: &UnknownType, mut acc: A, f: &mut dyn FnMut(A, &UnknownType) -> A) -> A {\n" <>
  "    for el in arr.array_iter() { acc = f(acc, &el); }\n" <>
  "    acc\n" <>
  "}\n\n" <>
  "#[inline(always)]\n" <>
  "pub fn __purust_fold_boxed_ref<A, F: FnMut(A, &UnknownType) -> A>(arr: &UnknownType, mut acc: A, mut f: F) -> A {\n" <>
  "    if let Some(slice) = arr.boxed_array_slice_now() {\n" <>
  "        for el in slice.iter() { acc = f(acc, el); }\n" <>
  "        acc\n" <>
  "    } else {\n" <>
  "        __purust_fold_boxed_ref_slow(arr, acc, &mut f)\n" <>
  "    }\n" <>
  "}\n\n" <>
  "#[cold]\n#[inline(never)]\n" <>
  "pub fn __purust_any_boxed_slow(arr: &UnknownType, f: &mut dyn FnMut(&UnknownType) -> bool) -> bool {\n" <>
  "    for el in arr.array_iter() { if f(&el) { return true; } }\n" <>
  "    false\n" <>
  "}\n\n" <>
  "#[inline(always)]\n" <>
  "pub fn __purust_any_boxed<F: FnMut(&UnknownType) -> bool>(arr: &UnknownType, mut f: F) -> bool {\n" <>
  "    if let Some(slice) = arr.boxed_array_slice_now() {\n" <>
  "        for el in slice.iter() { if f(el) { return true; } }\n" <>
  "        false\n" <>
  "    } else {\n" <>
  "        __purust_any_boxed_slow(arr, &mut f)\n" <>
  "    }\n" <>
  "}\n\n" <>
  "#[cold]\n#[inline(never)]\n" <>
  "pub fn __purust_all_boxed_slow(arr: &UnknownType, f: &mut dyn FnMut(&UnknownType) -> bool) -> bool {\n" <>
  "    for el in arr.array_iter() { if !f(&el) { return false; } }\n" <>
  "    true\n" <>
  "}\n\n" <>
  "#[inline(always)]\n" <>
  "pub fn __purust_all_boxed<F: FnMut(&UnknownType) -> bool>(arr: &UnknownType, mut f: F) -> bool {\n" <>
  "    if let Some(slice) = arr.boxed_array_slice_now() {\n" <>
  "        for el in slice.iter() { if !f(el) { return false; } }\n" <>
  "        true\n" <>
  "    } else {\n" <>
  "        __purust_all_boxed_slow(arr, &mut f)\n" <>
  "    }\n" <>
  "}\n\n" <>
  "#[cold]\n#[inline(never)]\n" <>
  "pub fn __purust_filter_any_ref_slow(arr: &UnknownType, f: &mut dyn FnMut(&UnknownType) -> bool) -> UnknownType {\n" <>
  "    let mut out: Vec<UnknownType> = Vec::with_capacity(arr.array_len());\n" <>
  "    for el in arr.array_iter() { if f(&el) { out.push(el); } }\n" <>
  "    mk_array(out)\n" <>
  "}\n\n" <>
  "#[inline]\n" <>
  "pub fn __purust_filter_any_ref<F: FnMut(&UnknownType) -> bool>(arr: &UnknownType, mut f: F) -> UnknownType {\n" <>
  "    match arr {\n" <>
  "        Value::EmptyArray => Value::EmptyArray,\n" <>
  "        Value::Array(rc) => {\n" <>
  "            let s = rc.as_slice();\n" <>
  "            let mut out: Vec<UnknownType> = Vec::with_capacity(s.len());\n" <>
  "            for el in s.iter() { if f(el) { out.push(el.clone()); } }\n" <>
  "            mk_array(out)\n" <>
  "        },\n" <>
  "        _ => __purust_filter_any_ref_slow(arr, &mut f),\n" <>
  "    }\n" <>
  "}\n\n" <>
  "#[cold]\n#[inline(never)]\n" <>
  "pub fn __purust_filter_any_owned_slow(arr: &UnknownType, f: &mut dyn FnMut(UnknownType) -> bool) -> UnknownType {\n" <>
  "    let mut out: Vec<UnknownType> = Vec::with_capacity(arr.array_len());\n" <>
  "    for el in arr.array_iter() { if f(el.clone()) { out.push(el); } }\n" <>
  "    mk_array(out)\n" <>
  "}\n\n" <>
  "#[inline]\n" <>
  "pub fn __purust_filter_any_owned<F: FnMut(UnknownType) -> bool>(arr: &UnknownType, mut f: F) -> UnknownType {\n" <>
  "    match arr {\n" <>
  "        Value::EmptyArray => Value::EmptyArray,\n" <>
  "        Value::Array(rc) => {\n" <>
  "            let s = rc.as_slice();\n" <>
  "            let mut out: Vec<UnknownType> = Vec::with_capacity(s.len());\n" <>
  "            for el in s.iter() { if f(el.clone()) { out.push(el.clone()); } }\n" <>
  "            mk_array(out)\n" <>
  "        },\n" <>
  "        _ => __purust_filter_any_owned_slow(arr, &mut f),\n" <>
  "    }\n" <>
  "}\n\n"
