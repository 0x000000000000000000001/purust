-- | Range parallel map and read-only flat-slice capture extractors appended to `purust_par`.
module Purust.CodeGen.Prelude.ParallelRange
  ( parallelRangeLib
  ) where

import Prelude

parallelRangeLib :: String
parallelRangeLib =
  "\n    #[inline(never)]\n" <>
  "    pub fn par_foldl_i32_range<M: Fn(i64) -> i32 + Sync, C: Fn(i32, i32) -> i32 + Sync>(\n" <>
  "        lo: i64,\n" <>
  "        hi: i64,\n" <>
  "        bidir: bool,\n" <>
  "        init: i32,\n" <>
  "        min_chunk: usize,\n" <>
  "        map_el: M,\n" <>
  "        combine: C,\n" <>
  "    ) -> i32 {\n" <>
  "        let (len_u64, step): (u64, i64) = if lo <= hi {\n" <>
  "            ((hi as i128 - lo as i128 + 1) as u64, 1)\n" <>
  "        } else if bidir {\n" <>
  "            ((lo as i128 - hi as i128 + 1) as u64, -1)\n" <>
  "        } else {\n" <>
  "            return init;\n" <>
  "        };\n" <>
  "        let Ok(len) = <usize as std::convert::TryFrom<u64>>::try_from(len_u64) else {\n" <>
  "            let mut acc = init;\n" <>
  "            let mut i = lo;\n" <>
  "            loop {\n" <>
  "                acc = combine(acc, map_el(i));\n" <>
  "                if i == hi { break; }\n" <>
  "                i += step;\n" <>
  "            }\n" <>
  "            return acc;\n" <>
  "        };\n" <>
  "        if len == 0 {\n" <>
  "            return init;\n" <>
  "        }\n" <>
  "        if len <= 1 || len / min_chunk.max(1) <= 1 || IN_WORKER.with(|c| c.get()) {\n" <>
  "            let mut acc = init;\n" <>
  "            for off in 0..len {\n" <>
  "                acc = combine(acc, map_el(lo + (off as i64) * step));\n" <>
  "            }\n" <>
  "            return acc;\n" <>
  "        }\n" <>
  "        let Some(pool) = global_pool() else {\n" <>
  "            let mut acc = init;\n" <>
  "            for off in 0..len {\n" <>
  "                acc = combine(acc, map_el(lo + (off as i64) * step));\n" <>
  "            }\n" <>
  "            return acc;\n" <>
  "        };\n" <>
  "        let num_chunks = plan_chunks(len, pool.num_threads, min_chunk);\n" <>
  "        if num_chunks <= 1 {\n" <>
  "            let mut acc = init;\n" <>
  "            for off in 0..len {\n" <>
  "                acc = combine(acc, map_el(lo + (off as i64) * step));\n" <>
  "            }\n" <>
  "            return acc;\n" <>
  "        }\n" <>
  "        let t0 = if route_trace_enabled() { Some(std::time::Instant::now()) } else { None };\n" <>
  "        let mut partials = SyncCells((0..num_chunks).map(|_| UnsafeCell::new(0i32)).collect());\n" <>
  "        struct Ctx<'a, M, C> {\n" <>
  "            lo: i64,\n" <>
  "            step: i64,\n" <>
  "            len: usize,\n" <>
  "            partials: &'a SyncCells<i32>,\n" <>
  "            map_el: &'a M,\n" <>
  "            combine: &'a C,\n" <>
  "        }\n" <>
  "        unsafe fn run_chunk<M: Fn(i64) -> i32 + Sync, C: Fn(i32, i32) -> i32 + Sync>(raw: *const (), c: usize, n: usize) {\n" <>
  "            let ctx = &*(raw as *const Ctx<'_, M, C>);\n" <>
  "            let (start, end) = chunk_bounds(ctx.len, c, n);\n" <>
  "            let mut acc = (ctx.map_el)(ctx.lo + (start as i64) * ctx.step);\n" <>
  "            for off in (start + 1)..end {\n" <>
  "                acc = (ctx.combine)(acc, (ctx.map_el)(ctx.lo + (off as i64) * ctx.step));\n" <>
  "            }\n" <>
  "            *ctx.partials.0[c].get() = acc;\n" <>
  "        }\n" <>
  "        let ctx = Ctx { lo, step, len, partials: &partials, map_el: &map_el, combine: &combine };\n" <>
  "        let ran = pool.execute_chunks(num_chunks, run_chunk::<M, C>, (&ctx as *const Ctx<'_, M, C>) as *const ());\n" <>
  "        if !ran {\n" <>
  "            let mut acc = init;\n" <>
  "            for off in 0..len {\n" <>
  "                acc = combine(acc, map_el(lo + (off as i64) * step));\n" <>
  "            }\n" <>
  "            return acc;\n" <>
  "        }\n" <>
  "        let mut acc = init;\n" <>
  "        for cell in partials.0.iter_mut() {\n" <>
  "            acc = combine(acc, *cell.get_mut());\n" <>
  "        }\n" <>
  "        if let Some(start_t) = t0 {\n" <>
  "            eprintln!(\"[purust-route] tier=cpu-par op=foldl-range len={} chunks={} threads={} us={}\", len, num_chunks, pool.num_threads, start_t.elapsed().as_micros());\n" <>
  "        }\n" <>
  "        acc\n" <>
  "    }\n\n" <>
  "    #[inline(never)]\n" <>
  "    pub fn par_foldl_range_arr<const K: usize, M: Fn(i64) -> [i32; K] + Sync, C: Fn([i32; K], [i32; K]) -> [i32; K] + Sync>(\n" <>
  "        lo: i64, hi: i64, bidir: bool, init: [i32; K], min_chunk: usize, map_el: M, combine: C,\n" <>
  "    ) -> [i32; K] {\n" <>
  "        let (len_u64, step): (u64, i64) = if lo <= hi { ((hi as i128 - lo as i128 + 1) as u64, 1) } else if bidir { ((lo as i128 - hi as i128 + 1) as u64, -1) } else { return init; };\n" <>
  "        let Ok(len) = <usize as std::convert::TryFrom<u64>>::try_from(len_u64) else { let mut acc = init; let mut i = lo; loop { acc = combine(acc, map_el(i)); if i == hi { break; } i += step; } return acc; };\n" <>
  "        if len == 0 { return init; }\n" <>
  "        let Some(pool) = global_pool() else { let mut acc = init; for off in 0..len { acc = combine(acc, map_el(lo + (off as i64) * step)); } return acc; };\n" <>
  "        let num_chunks = plan_chunks(len, pool.num_threads, min_chunk);\n" <>
  "        if num_chunks <= 1 || IN_WORKER.with(|c| c.get()) { let mut acc = init; for off in 0..len { acc = combine(acc, map_el(lo + (off as i64) * step)); } return acc; }\n" <>
  "        let t0 = if route_trace_enabled() { Some(std::time::Instant::now()) } else { None };\n" <>
  "        let mut partials = SyncCells((0..num_chunks).map(|_| UnsafeCell::new([0i32; K])).collect());\n" <>
  "        struct Ctx<'a, const K: usize, M, C> { lo: i64, step: i64, len: usize, partials: &'a SyncCells<[i32; K]>, map_el: &'a M, combine: &'a C }\n" <>
  "        unsafe fn run_chunk<const K: usize, M: Fn(i64) -> [i32; K] + Sync, C: Fn([i32; K], [i32; K]) -> [i32; K] + Sync>(raw: *const (), c: usize, n: usize) {\n" <>
  "            let ctx = &*(raw as *const Ctx<'_, K, M, C>);\n" <>
  "            let (start, end) = chunk_bounds(ctx.len, c, n);\n" <>
  "            let mut acc = (ctx.map_el)(ctx.lo + (start as i64) * ctx.step);\n" <>
  "            for off in (start + 1)..end { acc = (ctx.combine)(acc, (ctx.map_el)(ctx.lo + (off as i64) * ctx.step)); }\n" <>
  "            *ctx.partials.0[c].get() = acc;\n" <>
  "        }\n" <>
  "        let ctx = Ctx { lo, step, len, partials: &partials, map_el: &map_el, combine: &combine };\n" <>
  "        if !pool.execute_chunks(num_chunks, run_chunk::<K, M, C>, (&ctx as *const Ctx<'_, K, M, C>) as *const ()) {\n" <>
  "            let mut acc = init; for off in 0..len { acc = combine(acc, map_el(lo + (off as i64) * step)); } return acc;\n" <>
  "        }\n" <>
  "        let mut acc = init;\n" <>
  "        for cell in partials.0.iter_mut() { acc = combine(acc, *cell.get_mut()); }\n" <>
  "        if let Some(start_t) = t0 { eprintln!(\"[purust-route] tier=cpu-par op=foldl-range-rec len={} words={} chunks={} threads={} us={}\", len, K, num_chunks, pool.num_threads, start_t.elapsed().as_micros()); }\n" <>
  "        acc\n" <>
  "    }\n\n" <>
  "    #[inline(always)]\n" <>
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
  "    #[inline(always)]\n" <>
  "    pub fn extract_f32_slice(val: &crate::Value) -> Option<&[f32]> {\n" <>
  "        match crate::IntItemsRef::from(val) {\n" <>
  "            crate::IntItemsRef::Float32s(s) => Some(s.as_slice()),\n" <>
  "            crate::IntItemsRef::Native(na) => {\n" <>
  "                if let Some(s) = na.lazy_f32_slice() {\n" <>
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
  "    }\n\n" <>
  "    #[inline(never)]\n" <>
  "    pub fn par_scanl_i32_slice<C: Fn(i32, i32) -> i32 + Sync>(\n" <>
  "        src: &[i32],\n" <>
  "        init: i32,\n" <>
  "        min_chunk: usize,\n" <>
  "        combine: C,\n" <>
  "    ) -> Vec<i32> {\n" <>
  "        let len = src.len();\n" <>
  "        if len == 0 { return Vec::new(); }\n" <>
  "        let seq_scan = || {\n" <>
  "            let mut out = Vec::with_capacity(len);\n" <>
  "            let mut acc = init;\n" <>
  "            for &x in src { acc = combine(acc, x); out.push(acc); }\n" <>
  "            out\n" <>
  "        };\n" <>
  "        let Some(pool) = global_pool() else { return seq_scan(); };\n" <>
  "        let num_chunks = plan_chunks(len, pool.num_threads, min_chunk);\n" <>
  "        if num_chunks <= 1 || IN_WORKER.with(|c| c.get()) { return seq_scan(); }\n" <>
  "        let t0 = if route_trace_enabled() { Some(std::time::Instant::now()) } else { None };\n" <>
  "        let mut totals = SyncCells((0..num_chunks).map(|_| UnsafeCell::new(0i32)).collect());\n" <>
  "        struct Ctx1<'a, C> { src: &'a [i32], totals: &'a SyncCells<i32>, combine: &'a C }\n" <>
  "        unsafe fn run_p1<C: Fn(i32, i32) -> i32 + Sync>(raw: *const (), c: usize, n: usize) {\n" <>
  "            let ctx = &*(raw as *const Ctx1<'_, C>);\n" <>
  "            let (start, end) = chunk_bounds(ctx.src.len(), c, n);\n" <>
  "            let mut acc = *ctx.src.get_unchecked(start);\n" <>
  "            for i in (start + 1)..end { acc = (ctx.combine)(acc, *ctx.src.get_unchecked(i)); }\n" <>
  "            *ctx.totals.0[c].get() = acc;\n" <>
  "        }\n" <>
  "        let ctx1 = Ctx1 { src, totals: &totals, combine: &combine };\n" <>
  "        if !pool.execute_chunks(num_chunks, run_p1::<C>, (&ctx1 as *const Ctx1<'_, C>) as *const ()) {\n" <>
  "            return seq_scan();\n" <>
  "        }\n" <>
  "        let mut prefixes = Vec::with_capacity(num_chunks);\n" <>
  "        let mut p_acc = init;\n" <>
  "        for cell in totals.0.iter_mut() {\n" <>
  "            prefixes.push(p_acc);\n" <>
  "            p_acc = combine(p_acc, *cell.get_mut());\n" <>
  "        }\n" <>
  "        let mut out: Vec<i32> = Vec::with_capacity(len);\n" <>
  "        unsafe { out.set_len(len); }\n" <>
  "        struct Ctx2<'a, C> { src: &'a [i32], prefixes: &'a [i32], dst: SendMutPtr<i32>, combine: &'a C }\n" <>
  "        unsafe fn run_p2<C: Fn(i32, i32) -> i32 + Sync>(raw: *const (), c: usize, n: usize) {\n" <>
  "            let ctx = &*(raw as *const Ctx2<'_, C>);\n" <>
  "            let (start, end) = chunk_bounds(ctx.src.len(), c, n);\n" <>
  "            let mut acc = *ctx.prefixes.get_unchecked(c);\n" <>
  "            for i in start..end {\n" <>
  "                acc = (ctx.combine)(acc, *ctx.src.get_unchecked(i));\n" <>
  "                *ctx.dst.0.add(i) = acc;\n" <>
  "            }\n" <>
  "        }\n" <>
  "        let ctx2 = Ctx2 { src, prefixes: &prefixes, dst: SendMutPtr(out.as_mut_ptr()), combine: &combine };\n" <>
  "        if !pool.execute_chunks(num_chunks, run_p2::<C>, (&ctx2 as *const Ctx2<'_, C>) as *const ()) {\n" <>
  "            return seq_scan();\n" <>
  "        }\n" <>
  "        if let Some(start_t) = t0 {\n" <>
  "            eprintln!(\"[purust-route] tier=cpu-par op=scanl-i32 len={} chunks={} threads={} us={}\", len, num_chunks, pool.num_threads, start_t.elapsed().as_micros());\n" <>
  "        }\n" <>
  "        out\n" <>
  "    }\n\n" <>
  "    #[inline(never)]\n" <>
  "    pub fn par_radix_sort_i32(src: &[i32], desc: bool) -> Vec<i32> {\n" <>
  "        let len = src.len();\n" <>
  "        let fallback = || {\n" <>
  "            let mut v = src.to_vec();\n" <>
  "            if desc { v.sort_unstable_by(|a, b| b.cmp(a)); } else { v.sort_unstable(); }\n" <>
  "            v\n" <>
  "        };\n" <>
  "        if len < 131072 { return fallback(); }\n" <>
  "        let Some(pool) = global_pool() else { return fallback(); };\n" <>
  "        let num_chunks = plan_chunks(len, pool.num_threads, 8192);\n" <>
  "        if num_chunks <= 1 || IN_WORKER.with(|c| c.get()) { return fallback(); }\n" <>
  "        let t0 = if route_trace_enabled() { Some(std::time::Instant::now()) } else { None };\n" <>
  "        let xor_mask: u32 = if desc { 0x7FFF_FFFF } else { 0x8000_0000 };\n" <>
  "        let mut a: Vec<u32> = Vec::with_capacity(len);\n" <>
  "        unsafe { a.set_len(len); }\n" <>
  "        let mut b: Vec<u32> = Vec::with_capacity(len);\n" <>
  "        unsafe { b.set_len(len); }\n" <>
  "        let mut hists = SyncCells((0..num_chunks).map(|_| UnsafeCell::new([0usize; 256])).collect());\n" <>
  "        struct CtxInit<'a> { src: &'a [i32], dst: SendMutPtr<u32>, hists: &'a SyncCells<[usize; 256]>, mask: u32 }\n" <>
  "        unsafe fn run_init(raw: *const (), c: usize, n: usize) {\n" <>
  "            let ctx = &*(raw as *const CtxInit<'_>);\n" <>
  "            let (start, end) = chunk_bounds(ctx.src.len(), c, n);\n" <>
  "            let h = &mut *ctx.hists.0[c].get();\n" <>
  "            for i in start..end {\n" <>
  "                let k = (*ctx.src.get_unchecked(i) as u32) ^ ctx.mask;\n" <>
  "                *ctx.dst.0.add(i) = k;\n" <>
  "                h[(k & 0xFF) as usize] += 1;\n" <>
  "            }\n" <>
  "        }\n" <>
  "        let ctx0 = CtxInit { src, dst: SendMutPtr(a.as_mut_ptr()), hists: &hists, mask: xor_mask };\n" <>
  "        if !pool.execute_chunks(num_chunks, run_init, (&ctx0 as *const CtxInit<'_>) as *const ()) {\n" <>
  "            return fallback();\n" <>
  "        }\n" <>
  "        let mut src_is_a = true;\n" <>
  "        let mut skipped = 0usize;\n" <>
  "        for pass in 0..4usize {\n" <>
  "            let shift = pass * 8;\n" <>
  "            if pass > 0 {\n" <>
  "                let cur_src: &[u32] = if src_is_a { &a } else { &b };\n" <>
  "                struct CtxH<'a> { src: &'a [u32], hists: &'a SyncCells<[usize; 256]>, shift: usize }\n" <>
  "                unsafe fn run_h(raw: *const (), c: usize, n: usize) {\n" <>
  "                    let ctx = &*(raw as *const CtxH<'_>);\n" <>
  "                    let (start, end) = chunk_bounds(ctx.src.len(), c, n);\n" <>
  "                    let h = &mut *ctx.hists.0[c].get();\n" <>
  "                    h.fill(0);\n" <>
  "                    for i in start..end {\n" <>
  "                        h[((*ctx.src.get_unchecked(i) >> ctx.shift) & 0xFF) as usize] += 1;\n" <>
  "                    }\n" <>
  "                }\n" <>
  "                let ctx_h = CtxH { src: cur_src, hists: &hists, shift };\n" <>
  "                if !pool.execute_chunks(num_chunks, run_h, (&ctx_h as *const CtxH<'_>) as *const ()) { return fallback(); }\n" <>
  "            }\n" <>
  "            let mut offsets = SyncCells((0..num_chunks).map(|_| UnsafeCell::new([0usize; 256])).collect());\n" <>
  "            let mut acc = 0usize;\n" <>
  "            let mut single_bucket = false;\n" <>
  "            for bkt in 0..256 {\n" <>
  "                let start_acc = acc;\n" <>
  "                for t in 0..num_chunks {\n" <>
  "                    let cnt = unsafe { (&*hists.0[t].get())[bkt] };\n" <>
  "                    unsafe { (&mut *offsets.0[t].get())[bkt] = acc; }\n" <>
  "                    acc += cnt;\n" <>
  "                }\n" <>
  "                if acc - start_acc == len { single_bucket = true; }\n" <>
  "            }\n" <>
  "            if single_bucket {\n" <>
  "                skipped += 1;\n" <>
  "                continue;\n" <>
  "            }\n" <>
  "            let (cur_src, cur_dst): (&[u32], *mut u32) = if src_is_a { (&a, b.as_mut_ptr()) } else { (&b, a.as_mut_ptr()) };\n" <>
  "            struct CtxS<'a> { src: &'a [u32], dst: SendMutPtr<u32>, offsets: &'a SyncCells<[usize; 256]>, shift: usize }\n" <>
  "            unsafe fn run_s(raw: *const (), c: usize, n: usize) {\n" <>
  "                let ctx = &*(raw as *const CtxS<'_>);\n" <>
  "                let (start, end) = chunk_bounds(ctx.src.len(), c, n);\n" <>
  "                let off = &mut *ctx.offsets.0[c].get();\n" <>
  "                for i in start..end {\n" <>
  "                    let k = *ctx.src.get_unchecked(i);\n" <>
  "                    let bkt = ((k >> ctx.shift) & 0xFF) as usize;\n" <>
  "                    let pos = off[bkt];\n" <>
  "                    off[bkt] = pos + 1;\n" <>
  "                    *ctx.dst.0.add(pos) = k;\n" <>
  "                }\n" <>
  "            }\n" <>
  "            let ctx_s = CtxS { src: cur_src, dst: SendMutPtr(cur_dst), offsets: &offsets, shift };\n" <>
  "            if !pool.execute_chunks(num_chunks, run_s, (&ctx_s as *const CtxS<'_>) as *const ()) { return fallback(); }\n" <>
  "            src_is_a = !src_is_a;\n" <>
  "        }\n" <>
  "        let mut out_u32 = if src_is_a { a } else { b };\n" <>
  "        struct CtxUnmask { ptr: SendMutPtr<u32>, len: usize, mask: u32 }\n" <>
  "        unsafe fn run_unmask(raw: *const (), c: usize, n: usize) {\n" <>
  "            let ctx = &*(raw as *const CtxUnmask);\n" <>
  "            let (start, end) = chunk_bounds(ctx.len, c, n);\n" <>
  "            for i in start..end {\n" <>
  "                let p = ctx.ptr.0.add(i);\n" <>
  "                *p ^= ctx.mask;\n" <>
  "            }\n" <>
  "        }\n" <>
  "        let ctx_u = CtxUnmask { ptr: SendMutPtr(out_u32.as_mut_ptr()), len, mask: xor_mask };\n" <>
  "        if !pool.execute_chunks(num_chunks, run_unmask, (&ctx_u as *const CtxUnmask) as *const ()) {\n" <>
  "            for v in &mut out_u32 { *v ^= xor_mask; }\n" <>
  "        }\n" <>
  "        if let Some(start_t) = t0 {\n" <>
  "            eprintln!(\"[purust-route] tier=cpu-par op=sort-radix-i32 len={} desc={} skipped={} chunks={} threads={} us={}\", len, desc, skipped, num_chunks, pool.num_threads, start_t.elapsed().as_micros());\n" <>
  "        }\n" <>
  "        let ptr = out_u32.as_mut_ptr() as *mut i32;\n" <>
  "        let cap = out_u32.capacity();\n" <>
  "        std::mem::forget(out_u32);\n" <>
  "        unsafe { Vec::from_raw_parts(ptr, len, cap) }\n" <>
  "    }\n\n" <>
  "    #[inline(never)]\n" <>
  "    pub fn par_histogram_i32_slice<T: Sync, F: Fn(&T) -> (i64, i32) + Sync>(\n" <>
  "        slice: &[T],\n" <>
  "        num_buckets: usize,\n" <>
  "        min_chunk: usize,\n" <>
  "        f: F,\n" <>
  "    ) -> Vec<i32> {\n" <>
  "        let len = slice.len();\n" <>
  "        let mut out = vec![0i32; num_buckets];\n" <>
  "        if len == 0 || num_buckets == 0 {\n" <>
  "            return out;\n" <>
  "        }\n" <>
  "        let seq = |dst: &mut [i32]| {\n" <>
  "            for el in slice {\n" <>
  "                let (b, w) = f(el);\n" <>
  "                if b >= 0 && (b as usize) < num_buckets {\n" <>
  "                    let slot = unsafe { dst.get_unchecked_mut(b as usize) };\n" <>
  "                    *slot = slot.wrapping_add(w);\n" <>
  "                }\n" <>
  "            }\n" <>
  "        };\n" <>
  "        let Some(pool) = global_pool() else { seq(&mut out); return out; };\n" <>
  "        let num_chunks = plan_chunks(len, pool.num_threads, min_chunk).min(pool.num_threads);\n" <>
  "        if num_chunks <= 1 || IN_WORKER.with(|c| c.get()) {\n" <>
  "            seq(&mut out);\n" <>
  "            return out;\n" <>
  "        }\n" <>
  "        let t0 = if route_trace_enabled() { Some(std::time::Instant::now()) } else { None };\n" <>
  "        let locals = SyncCells((0..num_chunks).map(|_| UnsafeCell::new(vec![0i32; num_buckets])).collect());\n" <>
  "        struct Ctx<'a, T, F> { slice: &'a [T], num_buckets: usize, locals: &'a SyncCells<Vec<i32>>, f: &'a F }\n" <>
  "        unsafe fn run_h<T: Sync, F: Fn(&T) -> (i64, i32) + Sync>(raw: *const (), c: usize, n: usize) {\n" <>
  "            let ctx = &*(raw as *const Ctx<'_, T, F>);\n" <>
  "            let (start, end) = chunk_bounds(ctx.slice.len(), c, n);\n" <>
  "            let loc = &mut *ctx.locals.0[c].get();\n" <>
  "            let nb = ctx.num_buckets;\n" <>
  "            for i in start..end {\n" <>
  "                let (b, w) = (ctx.f)(ctx.slice.get_unchecked(i));\n" <>
  "                if b >= 0 && (b as usize) < nb {\n" <>
  "                    let slot = loc.get_unchecked_mut(b as usize);\n" <>
  "                    *slot = slot.wrapping_add(w);\n" <>
  "                }\n" <>
  "            }\n" <>
  "        }\n" <>
  "        let ctx = Ctx { slice, num_buckets, locals: &locals, f: &f };\n" <>
  "        if !pool.execute_chunks(num_chunks, run_h::<T, F>, (&ctx as *const Ctx<'_, T, F>) as *const ()) {\n" <>
  "            seq(&mut out);\n" <>
  "            return out;\n" <>
  "        }\n" <>
  "        for t in 0..num_chunks {\n" <>
  "            let loc = unsafe { &*locals.0[t].get() };\n" <>
  "            for b in 0..num_buckets {\n" <>
  "                out[b] = out[b].wrapping_add(loc[b]);\n" <>
  "            }\n" <>
  "        }\n" <>
  "        if let Some(start_t) = t0 {\n" <>
  "            eprintln!(\"[purust-route] tier=cpu-par op=histogram-i32 len={} buckets={} chunks={} threads={} us={}\", len, num_buckets, num_chunks, pool.num_threads, start_t.elapsed().as_micros());\n" <>
  "        }\n" <>
  "        out\n" <>
  "    }\n"
