-- | Range parallel map and read-only flat-slice capture extractors appended to `purust_par`.
module Purust.CodeGen.Prelude.ParallelRange
  ( parallelRangeLib
  ) where

import Prelude

parallelRangeLib :: String
parallelRangeLib =
  "\n    #[inline(always)]\n" <>
  "    pub fn extract_i32_slice(val: &crate::Value) -> Option<&[i32]> {\n" <>
  "        match crate::IntItemsRef::from(val) {\n" <>
  "            crate::IntItemsRef::Ints32(s) => Some(s.as_slice()),\n" <>
  "            crate::IntItemsRef::Native(na) => {\n" <>
  "                if let Some(s) = na.lazy_i32_slice() {\n" <>
  "                    Some(s)\n" <>
  "                } else if na.len() == 0 {\n" <>
  "                    Some(&[][..])\n" <>
  "                } else {\n" <>
  "                    None\n" <>
  "                }\n" <>
  "            }\n" <>
  "            crate::IntItemsRef::Boxed(s) if s.is_empty() => Some(&[][..]),\n" <>
  "            _ => None,\n" <>
  "        }\n" <>
  "    }\n\n" <>
  "    #[inline(always)]\n" <>
  "    pub fn extract_f64_slice(val: &crate::Value) -> Option<&[f64]> {\n" <>
  "        match crate::IntItemsRef::from(val) {\n" <>
  "            crate::IntItemsRef::Numbers(s) => Some(s.as_slice()),\n" <>
  "            crate::IntItemsRef::Native(na) => match na.as_ref() {\n" <>
  "                crate::NativeArrayOwner::Numbers(s) => Some(s.as_slice()),\n" <>
  "                crate::NativeArrayOwner::Empty => Some(&[][..]),\n" <>
  "                _ => None,\n" <>
  "            },\n" <>
  "            crate::IntItemsRef::Boxed(s) if s.is_empty() => Some(&[][..]),\n" <>
  "            _ => None,\n" <>
  "        }\n" <>
  "    }\n\n" <>
  "    #[inline(never)]\n" <>
  "    pub fn par_map_range<U: Send, F: Fn(usize, i64) -> U + Sync>(\n" <>
  "        lo: i64,\n" <>
  "        hi: i64,\n" <>
  "        bidir: bool,\n" <>
  "        min_chunk: usize,\n" <>
  "        f: F,\n" <>
  "    ) -> Vec<U> {\n" <>
  "        let (len_u64, step): (u64, i64) = if lo <= hi {\n" <>
  "            ((hi as i128 - lo as i128 + 1) as u64, 1)\n" <>
  "        } else if bidir {\n" <>
  "            ((lo as i128 - hi as i128 + 1) as u64, -1)\n" <>
  "        } else {\n" <>
  "            return Vec::new();\n" <>
  "        };\n" <>
  "        let Ok(len) = <usize as std::convert::TryFrom<u64>>::try_from(len_u64) else {\n" <>
  "            let mut out = Vec::new();\n" <>
  "            let mut idx = 0usize;\n" <>
  "            let mut cur = lo;\n" <>
  "            loop {\n" <>
  "                out.push(f(idx, cur));\n" <>
  "                if cur == hi { break; }\n" <>
  "                cur += step;\n" <>
  "                idx += 1;\n" <>
  "            }\n" <>
  "            return out;\n" <>
  "        };\n" <>
  "        if len == 0 {\n" <>
  "            return Vec::new();\n" <>
  "        }\n" <>
  "        let Some(pool) = global_pool() else {\n" <>
  "            return (0..len).map(|off| f(off, lo + (off as i64) * step)).collect();\n" <>
  "        };\n" <>
  "        let num_chunks = plan_chunks(len, pool.num_threads, min_chunk);\n" <>
  "        if num_chunks <= 1 || IN_WORKER.with(|c| c.get()) {\n" <>
  "            return (0..len).map(|off| f(off, lo + (off as i64) * step)).collect();\n" <>
  "        }\n" <>
  "        let t0 = if route_trace_enabled() { Some(std::time::Instant::now()) } else { None };\n" <>
  "        let mut out: Vec<MaybeUninit<U>> = Vec::with_capacity(len);\n" <>
  "        let written: Vec<AtomicUsize> = (0..num_chunks).map(|_| AtomicUsize::new(0)).collect();\n" <>
  "        struct Ctx<'a, U, F> {\n" <>
  "            lo: i64,\n" <>
  "            step: i64,\n" <>
  "            len: usize,\n" <>
  "            dst: SendMutPtr<MaybeUninit<U>>,\n" <>
  "            written: &'a [AtomicUsize],\n" <>
  "            f: &'a F,\n" <>
  "        }\n" <>
  "        unsafe fn run_chunk<U: Send, F: Fn(usize, i64) -> U + Sync>(raw: *const (), c: usize, n: usize) {\n" <>
  "            let ctx = &*(raw as *const Ctx<'_, U, F>);\n" <>
  "            let (start, end) = chunk_bounds(ctx.len, c, n);\n" <>
  "            let mut guard = ChunkWriteGuard { slot: &ctx.written[c], count: 0 };\n" <>
  "            for i in start..end {\n" <>
  "                let val = (ctx.f)(i, ctx.lo + (i as i64) * ctx.step);\n" <>
  "                ctx.dst.0.add(i).write(MaybeUninit::new(val));\n" <>
  "                guard.count += 1;\n" <>
  "            }\n" <>
  "        }\n" <>
  "        let mut drop_guard = PartialUninitDropGuard {\n" <>
  "            ptr: out.as_mut_ptr(),\n" <>
  "            len,\n" <>
  "            num_chunks,\n" <>
  "            written: &written,\n" <>
  "            active: true,\n" <>
  "        };\n" <>
  "        let ctx = Ctx { lo, step, len, dst: SendMutPtr(out.as_mut_ptr()), written: &written, f: &f };\n" <>
  "        let ran = pool.execute_chunks(num_chunks, run_chunk::<U, F>, (&ctx as *const Ctx<'_, U, F>) as *const ());\n" <>
  "        if !ran {\n" <>
  "            drop_guard.active = false;\n" <>
  "            drop(out);\n" <>
  "            return (0..len).map(|off| f(off, lo + (off as i64) * step)).collect();\n" <>
  "        }\n" <>
  "        drop_guard.active = false;\n" <>
  "        if let Some(start_t) = t0 {\n" <>
  "            eprintln!(\"[purust-route] tier=cpu-par op=map-range len={} chunks={} threads={} us={}\", len, num_chunks, pool.num_threads, start_t.elapsed().as_micros());\n" <>
  "        }\n" <>
  "        let ptr = out.as_mut_ptr() as *mut U;\n" <>
  "        let cap = out.capacity();\n" <>
  "        std::mem::forget(out);\n" <>
  "        unsafe { Vec::from_raw_parts(ptr, len, cap) }\n" <>
  "    }\n"
