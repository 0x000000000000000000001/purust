-- | Lazy persistent CPU thread-pool runtime (`purust_par`) emitted into `purust_core`.
module Purust.CodeGen.Prelude.Parallel
  ( parallelRuntimeSource
  ) where

import Prelude
import Purust.CodeGen.Prelude.ParallelForkJoin (parallelForkJoinLib)
import Purust.CodeGen.Prelude.ParallelRange (parallelRangeLib)

parallelRuntimeSource :: String
parallelRuntimeSource =
  "\npub mod purust_par {\n" <>
  "    use std::any::Any;\n" <>
  "    use std::cell::{Cell, UnsafeCell};\n" <>
  "    use std::mem::MaybeUninit;\n" <>
  "    use std::panic::{self, AssertUnwindSafe};\n" <>
  "    use std::sync::atomic::{AtomicUsize, Ordering};\n" <>
  "    use std::sync::{Arc, Condvar, Mutex, OnceLock};\n" <>
  "    use std::thread;\n\n" <>
  "    thread_local! {\n" <>
  "        static IN_WORKER: Cell<bool> = const { Cell::new(false) };\n" <>
  "    }\n\n" <>
  "    struct InWorkerGuard(bool);\n" <>
  "    impl InWorkerGuard {\n" <>
  "        #[inline(always)]\n" <>
  "        fn enter() -> Self {\n" <>
  "            let prev = IN_WORKER.with(|c| c.replace(true));\n" <>
  "            Self(prev)\n" <>
  "        }\n" <>
  "    }\n" <>
  "    impl Drop for InWorkerGuard {\n" <>
  "        #[inline(always)]\n" <>
  "        fn drop(&mut self) {\n" <>
  "            let prev = self.0;\n" <>
  "            IN_WORKER.with(|c| c.set(prev));\n" <>
  "        }\n" <>
  "    }\n\n" <>
  "    #[inline]\n" <>
  "    pub fn configured_threads() -> usize {\n" <>
  "        static MAX_THREADS: OnceLock<usize> = OnceLock::new();\n" <>
  "        *MAX_THREADS.get_or_init(|| {\n" <>
  "            if std::env::var(\"PURUST_NO_AUTO_PAR\").ok().as_deref() == Some(\"1\") {\n" <>
  "                return 1;\n" <>
  "            }\n" <>
  "            if let Some(n) = std::env::var(\"PURUST_THREADS\")\n" <>
  "                .ok()\n" <>
  "                .and_then(|v| v.parse::<usize>().ok())\n" <>
  "            {\n" <>
  "                return n.clamp(1, 64);\n" <>
  "            }\n" <>
  "            if std::env::var(\"PURUST_PCORES_ONLY\").ok().as_deref() == Some(\"1\") {\n" <>
  "                if let Some(p) = pcore_threads() {\n" <>
  "                    return p;\n" <>
  "                }\n" <>
  "            }\n" <>
  "            thread::available_parallelism()\n" <>
  "                .map(|n| n.get())\n" <>
  "                .unwrap_or(1)\n" <>
  "                .clamp(1, 64)\n" <>
  "        })\n" <>
  "    }\n\n" <>
  "    #[inline]\n" <>
  "    pub fn route_trace_enabled() -> bool {\n" <>
  "        static TRACE: OnceLock<bool> = OnceLock::new();\n" <>
  "        *TRACE.get_or_init(|| {\n" <>
  "            std::env::var(\"PURUST_ROUTE_TRACE\").ok().as_deref() == Some(\"1\")\n" <>
  "        })\n" <>
  "    }\n\n" <>
  "    #[derive(Clone, Copy)]\n" <>
  "    struct Job {\n" <>
  "        run: unsafe fn(*const (), usize, usize),\n" <>
  "        ctx: *const (),\n" <>
  "        num_chunks: usize,\n" <>
  "    }\n" <>
  "    unsafe impl Send for Job {}\n" <>
  "    unsafe impl Sync for Job {}\n\n" <>
  "    struct PoolState {\n" <>
  "        epoch: u64,\n" <>
  "        active_limit: usize,\n" <>
  "        job: Option<Job>,\n" <>
  "    }\n\n" <>
  "    struct PoolInner {\n" <>
  "        state: Mutex<PoolState>,\n" <>
  "        wake_cv: Condvar,\n" <>
  "        next_chunk: AtomicUsize,\n" <>
  "        remaining: AtomicUsize,\n" <>
  "        done_mu: Mutex<()>,\n" <>
  "        done_cv: Condvar,\n" <>
  "        panic_slot: Mutex<Option<Box<dyn Any + Send + 'static>>>,\n" <>
  "    }\n\n" <>
  "    struct ParPool {\n" <>
  "        num_threads: usize,\n" <>
  "        dispatch_lock: Mutex<()>,\n" <>
  "        inner: Arc<PoolInner>,\n" <>
  "    }\n\n" <>
  "    fn worker_loop(tid: usize, inner: Arc<PoolInner>) {\n" <>
  "        let mut my_epoch: u64 = 0;\n" <>
  "        loop {\n" <>
  "            let job = {\n" <>
  "                let mut st = inner.state.lock().unwrap_or_else(|e| e.into_inner());\n" <>
  "                while st.epoch == my_epoch {\n" <>
  "                    st = inner.wake_cv.wait(st).unwrap_or_else(|e| e.into_inner());\n" <>
  "                }\n" <>
  "                my_epoch = st.epoch;\n" <>
  "                if tid < st.active_limit {\n" <>
  "                    st.job\n" <>
  "                } else {\n" <>
  "                    None\n" <>
  "                }\n" <>
  "            };\n" <>
  "            if let Some(job) = job {\n" <>
  "                let _guard = InWorkerGuard::enter();\n" <>
  "                let res = panic::catch_unwind(AssertUnwindSafe(|| {\n" <>
  "                    loop {\n" <>
  "                        let c = inner.next_chunk.fetch_add(1, Ordering::Relaxed);\n" <>
  "                        if c >= job.num_chunks {\n" <>
  "                            break;\n" <>
  "                        }\n" <>
  "                        unsafe { (job.run)(job.ctx, c, job.num_chunks) };\n" <>
  "                    }\n" <>
  "                }));\n" <>
  "                if let Err(payload) = res {\n" <>
  "                    let mut slot = inner.panic_slot.lock().unwrap_or_else(|e| e.into_inner());\n" <>
  "                    if slot.is_none() {\n" <>
  "                        *slot = Some(payload);\n" <>
  "                    }\n" <>
  "                }\n" <>
  "                if inner.remaining.fetch_sub(1, Ordering::AcqRel) == 1 {\n" <>
  "                    let _g = inner.done_mu.lock().unwrap_or_else(|e| e.into_inner());\n" <>
  "                    inner.done_cv.notify_one();\n" <>
  "                }\n" <>
  "            }\n" <>
  "        }\n" <>
  "    }\n\n" <>
  "    impl ParPool {\n" <>
  "        fn new(num_threads: usize) -> Self {\n" <>
  "            let inner = Arc::new(PoolInner {\n" <>
  "                state: Mutex::new(PoolState { epoch: 0, active_limit: 0, job: None }),\n" <>
  "                wake_cv: Condvar::new(),\n" <>
  "                next_chunk: AtomicUsize::new(0),\n" <>
  "                remaining: AtomicUsize::new(0),\n" <>
  "                done_mu: Mutex::new(()),\n" <>
  "                done_cv: Condvar::new(),\n" <>
  "                panic_slot: Mutex::new(None),\n" <>
  "            });\n" <>
  "            let stack_size = std::env::var(\"PURUST_PAR_STACK_SIZE\")\n" <>
  "                .ok()\n" <>
  "                .and_then(|v| v.parse::<usize>().ok())\n" <>
  "                .filter(|&s| s >= 64 * 1024)\n" <>
  "                .unwrap_or(8 * 1024 * 1024);\n" <>
  "            let mut spawned = 0usize;\n" <>
  "            for tid in 0..num_threads.saturating_sub(1) {\n" <>
  "                let worker_inner = Arc::clone(&inner);\n" <>
  "                let builder = thread::Builder::new()\n" <>
  "                    .name(format!(\"purust-par-{}\", tid))\n" <>
  "                    .stack_size(stack_size);\n" <>
  "                if builder.spawn(move || worker_loop(tid, worker_inner)).is_ok() {\n" <>
  "                    spawned += 1;\n" <>
  "                } else {\n" <>
  "                    break;\n" <>
  "                }\n" <>
  "            }\n" <>
  "            Self { num_threads: spawned + 1, dispatch_lock: Mutex::new(()), inner }\n" <>
  "        }\n\n" <>
  "        fn execute_chunks(\n" <>
  "            &self,\n" <>
  "            num_chunks: usize,\n" <>
  "            run: unsafe fn(*const (), usize, usize),\n" <>
  "            ctx: *const (),\n" <>
  "        ) -> bool {\n" <>
  "            if num_chunks <= 1 || self.num_threads <= 1 || IN_WORKER.with(|c| c.get()) {\n" <>
  "                return false;\n" <>
  "            }\n" <>
  "            let Ok(_dispatch_guard) = self.dispatch_lock.try_lock() else {\n" <>
  "                return false;\n" <>
  "            };\n" <>
  "            let _worker_guard = InWorkerGuard::enter();\n" <>
  "            let active_workers = (num_chunks - 1).min(self.num_threads - 1);\n" <>
  "            self.inner.next_chunk.store(0, Ordering::Relaxed);\n" <>
  "            self.inner.remaining.store(active_workers, Ordering::Release);\n" <>
  "            {\n" <>
  "                let mut slot = self.inner.panic_slot.lock().unwrap_or_else(|e| e.into_inner());\n" <>
  "                *slot = None;\n" <>
  "            }\n" <>
  "            {\n" <>
  "                let mut st = self.inner.state.lock().unwrap_or_else(|e| e.into_inner());\n" <>
  "                st.job = Some(Job { run, ctx, num_chunks });\n" <>
  "                st.active_limit = active_workers;\n" <>
  "                st.epoch = st.epoch.wrapping_add(1);\n" <>
  "            }\n" <>
  "            self.inner.wake_cv.notify_all();\n" <>
  "            let caller_res = panic::catch_unwind(AssertUnwindSafe(|| {\n" <>
  "                loop {\n" <>
  "                    let c = self.inner.next_chunk.fetch_add(1, Ordering::Relaxed);\n" <>
  "                    if c >= num_chunks {\n" <>
  "                        break;\n" <>
  "                    }\n" <>
  "                    unsafe { run(ctx, c, num_chunks) };\n" <>
  "                }\n" <>
  "            }));\n" <>
  "            let mut spins = 0usize;\n" <>
  "            while self.inner.remaining.load(Ordering::Acquire) != 0 {\n" <>
  "                if spins < 64 {\n" <>
  "                    spins += 1;\n" <>
  "                    std::hint::spin_loop();\n" <>
  "                } else {\n" <>
  "                    let mut g = self.inner.done_mu.lock().unwrap_or_else(|e| e.into_inner());\n" <>
  "                    while self.inner.remaining.load(Ordering::Acquire) != 0 {\n" <>
  "                        g = self.inner.done_cv.wait(g).unwrap_or_else(|e| e.into_inner());\n" <>
  "                    }\n" <>
  "                    break;\n" <>
  "                }\n" <>
  "            }\n" <>
  "            {\n" <>
  "                let mut st = self.inner.state.lock().unwrap_or_else(|e| e.into_inner());\n" <>
  "                st.job = None;\n" <>
  "            }\n" <>
  "            if let Err(payload) = caller_res {\n" <>
  "                panic::resume_unwind(payload);\n" <>
  "            }\n" <>
  "            let worker_panic = {\n" <>
  "                let mut slot = self.inner.panic_slot.lock().unwrap_or_else(|e| e.into_inner());\n" <>
  "                slot.take()\n" <>
  "            };\n" <>
  "            if let Some(payload) = worker_panic {\n" <>
  "                panic::resume_unwind(payload);\n" <>
  "            }\n" <>
  "            true\n" <>
  "        }\n" <>
  "    }\n\n" <>
  "    fn global_pool() -> Option<&'static ParPool> {\n" <>
  "        let n = configured_threads();\n" <>
  "        if n <= 1 {\n" <>
  "            return None;\n" <>
  "        }\n" <>
  "        static POOL: OnceLock<ParPool> = OnceLock::new();\n" <>
  "        Some(POOL.get_or_init(|| ParPool::new(n)))\n" <>
  "    }\n\n" <>
  "    #[inline(always)]\n" <>
  "    fn chunk_bounds(len: usize, chunk_idx: usize, num_chunks: usize) -> (usize, usize) {\n" <>
  "        let base = len / num_chunks;\n" <>
  "        let rem = len % num_chunks;\n" <>
  "        let start = chunk_idx * base + chunk_idx.min(rem);\n" <>
  "        let end = start + base + usize::from(chunk_idx < rem);\n" <>
  "        (start, end)\n" <>
  "    }\n\n" <>
  "    #[inline]\n" <>
  "    fn plan_chunks(len: usize, num_threads: usize, min_chunk: usize) -> usize {\n" <>
  "        if len <= 1 || num_threads <= 1 {\n" <>
  "            return 1;\n" <>
  "        }\n" <>
  "        let max_by_len = len / min_chunk.max(1);\n" <>
  "        if max_by_len <= 1 {\n" <>
  "            return 1;\n" <>
  "        }\n" <>
  "        (num_threads * 12).min(max_by_len).min(len)\n" <>
  "    }\n\n" <>
  "    struct SendMutPtr<T>(*mut T);\n" <>
  "    unsafe impl<T: Send> Send for SendMutPtr<T> {}\n" <>
  "    unsafe impl<T: Send> Sync for SendMutPtr<T> {}\n" <>
  "    impl<T> Copy for SendMutPtr<T> {}\n" <>
  "    impl<T> Clone for SendMutPtr<T> {\n" <>
  "        fn clone(&self) -> Self { *self }\n" <>
  "    }\n\n" <>
  "    struct SyncCells<T>(Vec<UnsafeCell<T>>);\n" <>
  "    unsafe impl<T: Send> Sync for SyncCells<T> {}\n\n" <>
  "    struct ChunkWriteGuard<'a> {\n" <>
  "        slot: &'a AtomicUsize,\n" <>
  "        count: usize,\n" <>
  "    }\n" <>
  "    impl Drop for ChunkWriteGuard<'_> {\n" <>
  "        #[inline(always)]\n" <>
  "        fn drop(&mut self) {\n" <>
  "            self.slot.store(self.count, Ordering::Release);\n" <>
  "        }\n" <>
  "    }\n\n" <>
  "    struct PartialUninitDropGuard<'a, U> {\n" <>
  "        ptr: *mut MaybeUninit<U>,\n" <>
  "        len: usize,\n" <>
  "        num_chunks: usize,\n" <>
  "        written: &'a [AtomicUsize],\n" <>
  "        active: bool,\n" <>
  "    }\n" <>
  "    impl<U> Drop for PartialUninitDropGuard<'_, U> {\n" <>
  "        fn drop(&mut self) {\n" <>
  "            if !self.active {\n" <>
  "                return;\n" <>
  "            }\n" <>
  "            for c in 0..self.num_chunks {\n" <>
  "                let (start, _) = chunk_bounds(self.len, c, self.num_chunks);\n" <>
  "                let count = self.written[c].load(Ordering::Acquire);\n" <>
  "                for i in 0..count {\n" <>
  "                    unsafe { self.ptr.add(start + i).as_mut().unwrap_unchecked().assume_init_drop() };\n" <>
  "                }\n" <>
  "            }\n" <>
  "        }\n" <>
  "    }\n\n" <>
  "    #[inline(never)]\n" <>
  "    pub fn par_map_slice<T: Sync, U: Send, F: Fn(&T) -> U + Sync>(\n" <>
  "        src: &[T],\n" <>
  "        min_chunk: usize,\n" <>
  "        f: F,\n" <>
  "    ) -> Vec<U> {\n" <>
  "        let len = src.len();\n" <>
  "        if len == 0 {\n" <>
  "            return Vec::new();\n" <>
  "        }\n" <>
  "        let Some(pool) = global_pool() else {\n" <>
  "            return src.iter().map(|x| f(x)).collect();\n" <>
  "        };\n" <>
  "        let num_chunks = plan_chunks(len, pool.num_threads, min_chunk);\n" <>
  "        if num_chunks <= 1 || IN_WORKER.with(|c| c.get()) {\n" <>
  "            return src.iter().map(|x| f(x)).collect();\n" <>
  "        }\n" <>
  "        let t0 = if route_trace_enabled() { Some(std::time::Instant::now()) } else { None };\n" <>
  "        let mut out: Vec<MaybeUninit<U>> = Vec::with_capacity(len);\n" <>
  "        let written: Vec<AtomicUsize> = (0..num_chunks).map(|_| AtomicUsize::new(0)).collect();\n" <>
  "        struct Ctx<'a, T, U, F> {\n" <>
  "            src: &'a [T],\n" <>
  "            dst: SendMutPtr<MaybeUninit<U>>,\n" <>
  "            written: &'a [AtomicUsize],\n" <>
  "            f: &'a F,\n" <>
  "        }\n" <>
  "        unsafe fn run_chunk<T: Sync, U: Send, F: Fn(&T) -> U + Sync>(raw: *const (), c: usize, n: usize) {\n" <>
  "            let ctx = &*(raw as *const Ctx<'_, T, U, F>);\n" <>
  "            let (start, end) = chunk_bounds(ctx.src.len(), c, n);\n" <>
  "            let mut guard = ChunkWriteGuard { slot: &ctx.written[c], count: 0 };\n" <>
  "            for i in start..end {\n" <>
  "                let val = (ctx.f)(ctx.src.get_unchecked(i));\n" <>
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
  "        let ctx = Ctx { src, dst: SendMutPtr(out.as_mut_ptr()), written: &written, f: &f };\n" <>
  "        let ran = pool.execute_chunks(num_chunks, run_chunk::<T, U, F>, (&ctx as *const Ctx<'_, T, U, F>) as *const ());\n" <>
  "        if !ran {\n" <>
  "            drop_guard.active = false;\n" <>
  "            drop(out);\n" <>
  "            return src.iter().map(|x| f(x)).collect();\n" <>
  "        }\n" <>
  "        drop_guard.active = false;\n" <>
  "        if let Some(start_t) = t0 {\n" <>
  "            eprintln!(\"[purust-route] tier=cpu-par op=map len={} chunks={} threads={} us={}\", len, num_chunks, pool.num_threads, start_t.elapsed().as_micros());\n" <>
  "        }\n" <>
  "        let ptr = out.as_mut_ptr() as *mut U;\n" <>
  "        let cap = out.capacity();\n" <>
  "        std::mem::forget(out);\n" <>
  "        unsafe { Vec::from_raw_parts(ptr, len, cap) }\n" <>
  "    }\n\n" <>
  "    #[inline(never)]\n" <>
  "    pub fn par_map_indexed_slice<T: Sync, U: Send, F: Fn(usize, &T) -> U + Sync>(\n" <>
  "        src: &[T],\n" <>
  "        min_chunk: usize,\n" <>
  "        f: F,\n" <>
  "    ) -> Vec<U> {\n" <>
  "        let len = src.len();\n" <>
  "        if len == 0 {\n" <>
  "            return Vec::new();\n" <>
  "        }\n" <>
  "        let Some(pool) = global_pool() else {\n" <>
  "            return src.iter().enumerate().map(|(i, x)| f(i, x)).collect();\n" <>
  "        };\n" <>
  "        let num_chunks = plan_chunks(len, pool.num_threads, min_chunk);\n" <>
  "        if num_chunks <= 1 || IN_WORKER.with(|c| c.get()) {\n" <>
  "            return src.iter().enumerate().map(|(i, x)| f(i, x)).collect();\n" <>
  "        }\n" <>
  "        let t0 = if route_trace_enabled() { Some(std::time::Instant::now()) } else { None };\n" <>
  "        let mut out: Vec<MaybeUninit<U>> = Vec::with_capacity(len);\n" <>
  "        let written: Vec<AtomicUsize> = (0..num_chunks).map(|_| AtomicUsize::new(0)).collect();\n" <>
  "        struct Ctx<'a, T, U, F> {\n" <>
  "            src: &'a [T],\n" <>
  "            dst: SendMutPtr<MaybeUninit<U>>,\n" <>
  "            written: &'a [AtomicUsize],\n" <>
  "            f: &'a F,\n" <>
  "        }\n" <>
  "        unsafe fn run_chunk<T: Sync, U: Send, F: Fn(usize, &T) -> U + Sync>(raw: *const (), c: usize, n: usize) {\n" <>
  "            let ctx = &*(raw as *const Ctx<'_, T, U, F>);\n" <>
  "            let (start, end) = chunk_bounds(ctx.src.len(), c, n);\n" <>
  "            let mut guard = ChunkWriteGuard { slot: &ctx.written[c], count: 0 };\n" <>
  "            for i in start..end {\n" <>
  "                let val = (ctx.f)(i, ctx.src.get_unchecked(i));\n" <>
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
  "        let ctx = Ctx { src, dst: SendMutPtr(out.as_mut_ptr()), written: &written, f: &f };\n" <>
  "        let ran = pool.execute_chunks(num_chunks, run_chunk::<T, U, F>, (&ctx as *const Ctx<'_, T, U, F>) as *const ());\n" <>
  "        if !ran {\n" <>
  "            drop_guard.active = false;\n" <>
  "            drop(out);\n" <>
  "            return src.iter().enumerate().map(|(i, x)| f(i, x)).collect();\n" <>
  "        }\n" <>
  "        drop_guard.active = false;\n" <>
  "        if let Some(start_t) = t0 {\n" <>
  "            eprintln!(\"[purust-route] tier=cpu-par op=mapWithIndex len={} chunks={} threads={} us={}\", len, num_chunks, pool.num_threads, start_t.elapsed().as_micros());\n" <>
  "        }\n" <>
  "        let ptr = out.as_mut_ptr() as *mut U;\n" <>
  "        let cap = out.capacity();\n" <>
  "        std::mem::forget(out);\n" <>
  "        unsafe { Vec::from_raw_parts(ptr, len, cap) }\n" <>
  "    }\n\n" <>
  "    #[inline(never)]\n" <>
  "    pub fn par_zip_with_slice<A: Sync, B: Sync, U: Send, F: Fn(&A, &B) -> U + Sync>(\n" <>
  "        a: &[A],\n" <>
  "        b: &[B],\n" <>
  "        min_chunk: usize,\n" <>
  "        f: F,\n" <>
  "    ) -> Vec<U> {\n" <>
  "        let len = a.len().min(b.len());\n" <>
  "        if len == 0 {\n" <>
  "            return Vec::new();\n" <>
  "        }\n" <>
  "        let a = &a[..len];\n" <>
  "        let b = &b[..len];\n" <>
  "        let Some(pool) = global_pool() else {\n" <>
  "            return a.iter().zip(b.iter()).map(|(x, y)| f(x, y)).collect();\n" <>
  "        };\n" <>
  "        let num_chunks = plan_chunks(len, pool.num_threads, min_chunk);\n" <>
  "        if num_chunks <= 1 || IN_WORKER.with(|c| c.get()) {\n" <>
  "            return a.iter().zip(b.iter()).map(|(x, y)| f(x, y)).collect();\n" <>
  "        }\n" <>
  "        let t0 = if route_trace_enabled() { Some(std::time::Instant::now()) } else { None };\n" <>
  "        let mut out: Vec<MaybeUninit<U>> = Vec::with_capacity(len);\n" <>
  "        let written: Vec<AtomicUsize> = (0..num_chunks).map(|_| AtomicUsize::new(0)).collect();\n" <>
  "        struct Ctx<'a, A, B, U, F> {\n" <>
  "            a: &'a [A],\n" <>
  "            b: &'a [B],\n" <>
  "            dst: SendMutPtr<MaybeUninit<U>>,\n" <>
  "            written: &'a [AtomicUsize],\n" <>
  "            f: &'a F,\n" <>
  "        }\n" <>
  "        unsafe fn run_chunk<A: Sync, B: Sync, U: Send, F: Fn(&A, &B) -> U + Sync>(raw: *const (), c: usize, n: usize) {\n" <>
  "            let ctx = &*(raw as *const Ctx<'_, A, B, U, F>);\n" <>
  "            let (start, end) = chunk_bounds(ctx.a.len(), c, n);\n" <>
  "            let mut guard = ChunkWriteGuard { slot: &ctx.written[c], count: 0 };\n" <>
  "            for i in start..end {\n" <>
  "                let val = (ctx.f)(ctx.a.get_unchecked(i), ctx.b.get_unchecked(i));\n" <>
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
  "        let ctx = Ctx { a, b, dst: SendMutPtr(out.as_mut_ptr()), written: &written, f: &f };\n" <>
  "        let ran = pool.execute_chunks(num_chunks, run_chunk::<A, B, U, F>, (&ctx as *const Ctx<'_, A, B, U, F>) as *const ());\n" <>
  "        if !ran {\n" <>
  "            drop_guard.active = false;\n" <>
  "            drop(out);\n" <>
  "            return a.iter().zip(b.iter()).map(|(x, y)| f(x, y)).collect();\n" <>
  "        }\n" <>
  "        drop_guard.active = false;\n" <>
  "        if let Some(start_t) = t0 {\n" <>
  "            eprintln!(\"[purust-route] tier=cpu-par op=zipWith len={} chunks={} threads={} us={}\", len, num_chunks, pool.num_threads, start_t.elapsed().as_micros());\n" <>
  "        }\n" <>
  "        let ptr = out.as_mut_ptr() as *mut U;\n" <>
  "        let cap = out.capacity();\n" <>
  "        std::mem::forget(out);\n" <>
  "        unsafe { Vec::from_raw_parts(ptr, len, cap) }\n" <>
  "    }\n\n" <>
  "    #[inline(never)]\n" <>
  "    pub fn par_filter_copy_slice<T: Copy + Send + Sync, F: Fn(&T) -> bool + Sync>(\n" <>
  "        src: &[T],\n" <>
  "        min_chunk: usize,\n" <>
  "        pred: F,\n" <>
  "    ) -> Vec<T> {\n" <>
  "        let len = src.len();\n" <>
  "        if len == 0 {\n" <>
  "            return Vec::new();\n" <>
  "        }\n" <>
  "        let Some(pool) = global_pool() else {\n" <>
  "            let mut out = Vec::with_capacity(len);\n" <>
  "            for x in src.iter() {\n" <>
  "                if pred(x) { out.push(*x); }\n" <>
  "            }\n" <>
  "            return out;\n" <>
  "        };\n" <>
  "        let num_chunks = plan_chunks(len, pool.num_threads, min_chunk);\n" <>
  "        if num_chunks <= 1 || IN_WORKER.with(|c| c.get()) {\n" <>
  "            let mut out = Vec::with_capacity(len);\n" <>
  "            for x in src.iter() {\n" <>
  "                if pred(x) { out.push(*x); }\n" <>
  "            }\n" <>
  "            return out;\n" <>
  "        }\n" <>
  "        let t0 = if route_trace_enabled() { Some(std::time::Instant::now()) } else { None };\n" <>
  "        let chunks = SyncCells((0..num_chunks).map(|_| UnsafeCell::new(Vec::<T>::new())).collect());\n" <>
  "        struct Ctx<'a, T, F> {\n" <>
  "            src: &'a [T],\n" <>
  "            chunks: &'a SyncCells<Vec<T>>,\n" <>
  "            pred: &'a F,\n" <>
  "        }\n" <>
  "        unsafe fn run_chunk<T: Copy + Send + Sync, F: Fn(&T) -> bool + Sync>(raw: *const (), c: usize, n: usize) {\n" <>
  "            let ctx = &*(raw as *const Ctx<'_, T, F>);\n" <>
  "            let (start, end) = chunk_bounds(ctx.src.len(), c, n);\n" <>
  "            let mut local = Vec::with_capacity((end - start) / 2);\n" <>
  "            for i in start..end {\n" <>
  "                let x = ctx.src.get_unchecked(i);\n" <>
  "                if (ctx.pred)(x) {\n" <>
  "                    local.push(*x);\n" <>
  "                }\n" <>
  "            }\n" <>
  "            *ctx.chunks.0[c].get() = local;\n" <>
  "        }\n" <>
  "        let ctx = Ctx { src, chunks: &chunks, pred: &pred };\n" <>
  "        let ran = pool.execute_chunks(num_chunks, run_chunk::<T, F>, (&ctx as *const Ctx<'_, T, F>) as *const ());\n" <>
  "        if !ran {\n" <>
  "            let mut out = Vec::with_capacity(len);\n" <>
  "            for x in src.iter() {\n" <>
  "                if pred(x) { out.push(*x); }\n" <>
  "            }\n" <>
  "            return out;\n" <>
  "        }\n" <>
  "        let mut total = 0usize;\n" <>
  "        for cell in chunks.0.iter() {\n" <>
  "            total += unsafe { (&*cell.get()).len() };\n" <>
  "        }\n" <>
  "        let mut out = Vec::with_capacity(total);\n" <>
  "        for cell in chunks.0.iter() {\n" <>
  "            out.extend_from_slice(unsafe { (&*cell.get()).as_slice() });\n" <>
  "        }\n" <>
  "        if let Some(start_t) = t0 {\n" <>
  "            eprintln!(\"[purust-route] tier=cpu-par op=filter len={} kept={} chunks={} threads={} us={}\", len, out.len(), num_chunks, pool.num_threads, start_t.elapsed().as_micros());\n" <>
  "        }\n" <>
  "        out\n" <>
  "    }\n\n" <>
  "    #[inline(never)]\n" <>
  "    pub fn par_filter_clone_slice<T: Clone + Send + Sync, F: Fn(&T) -> bool + Sync>(\n" <>
  "        src: &[T],\n" <>
  "        min_chunk: usize,\n" <>
  "        pred: F,\n" <>
  "    ) -> Vec<T> {\n" <>
  "        let len = src.len();\n" <>
  "        if len == 0 {\n" <>
  "            return Vec::new();\n" <>
  "        }\n" <>
  "        let Some(pool) = global_pool() else {\n" <>
  "            let mut out = Vec::with_capacity(len);\n" <>
  "            for x in src.iter() {\n" <>
  "                if pred(x) { out.push(x.clone()); }\n" <>
  "            }\n" <>
  "            return out;\n" <>
  "        };\n" <>
  "        let num_chunks = plan_chunks(len, pool.num_threads, min_chunk);\n" <>
  "        if num_chunks <= 1 || IN_WORKER.with(|c| c.get()) {\n" <>
  "            let mut out = Vec::with_capacity(len);\n" <>
  "            for x in src.iter() {\n" <>
  "                if pred(x) { out.push(x.clone()); }\n" <>
  "            }\n" <>
  "            return out;\n" <>
  "        }\n" <>
  "        let t0 = if route_trace_enabled() { Some(std::time::Instant::now()) } else { None };\n" <>
  "        let mut chunks = SyncCells((0..num_chunks).map(|_| UnsafeCell::new(Vec::<T>::new())).collect());\n" <>
  "        struct Ctx<'a, T, F> {\n" <>
  "            src: &'a [T],\n" <>
  "            chunks: &'a SyncCells<Vec<T>>,\n" <>
  "            pred: &'a F,\n" <>
  "        }\n" <>
  "        unsafe fn run_chunk<T: Clone + Send + Sync, F: Fn(&T) -> bool + Sync>(raw: *const (), c: usize, n: usize) {\n" <>
  "            let ctx = &*(raw as *const Ctx<'_, T, F>);\n" <>
  "            let (start, end) = chunk_bounds(ctx.src.len(), c, n);\n" <>
  "            let mut local = Vec::with_capacity((end - start) / 2);\n" <>
  "            for i in start..end {\n" <>
  "                let x = ctx.src.get_unchecked(i);\n" <>
  "                if (ctx.pred)(x) {\n" <>
  "                    local.push(x.clone());\n" <>
  "                }\n" <>
  "            }\n" <>
  "            *ctx.chunks.0[c].get() = local;\n" <>
  "        }\n" <>
  "        let ctx = Ctx { src, chunks: &chunks, pred: &pred };\n" <>
  "        let ran = pool.execute_chunks(num_chunks, run_chunk::<T, F>, (&ctx as *const Ctx<'_, T, F>) as *const ());\n" <>
  "        if !ran {\n" <>
  "            let mut out = Vec::with_capacity(len);\n" <>
  "            for x in src.iter() {\n" <>
  "                if pred(x) { out.push(x.clone()); }\n" <>
  "            }\n" <>
  "            return out;\n" <>
  "        }\n" <>
  "        let mut total = 0usize;\n" <>
  "        for cell in chunks.0.iter_mut() {\n" <>
  "            total += cell.get_mut().len();\n" <>
  "        }\n" <>
  "        let mut out = Vec::with_capacity(total);\n" <>
  "        for cell in chunks.0.iter_mut() {\n" <>
  "            out.append(cell.get_mut());\n" <>
  "        }\n" <>
  "        if let Some(start_t) = t0 {\n" <>
  "            eprintln!(\"[purust-route] tier=cpu-par op=filter len={} kept={} chunks={} threads={} us={}\", len, out.len(), num_chunks, pool.num_threads, start_t.elapsed().as_micros());\n" <>
  "        }\n" <>
  "        out\n" <>
  "    }\n\n" <>
  "    #[inline(never)]\n" <>
  "    pub fn par_foldl_i32_slice<T: Sync, M: Fn(usize, &T) -> i32 + Sync, C: Fn(i32, i32) -> i32 + Sync>(\n" <>
  "        src: &[T],\n" <>
  "        init: i32,\n" <>
  "        min_chunk: usize,\n" <>
  "        map_el: M,\n" <>
  "        combine: C,\n" <>
  "    ) -> i32 {\n" <>
  "        let len = src.len();\n" <>
  "        if len == 0 {\n" <>
  "            return init;\n" <>
  "        }\n" <>
  "        let Some(pool) = global_pool() else {\n" <>
  "            let mut acc = init;\n" <>
  "            for (i, x) in src.iter().enumerate() {\n" <>
  "                acc = combine(acc, map_el(i, x));\n" <>
  "            }\n" <>
  "            return acc;\n" <>
  "        };\n" <>
  "        let num_chunks = plan_chunks(len, pool.num_threads, min_chunk);\n" <>
  "        if num_chunks <= 1 || IN_WORKER.with(|c| c.get()) {\n" <>
  "            let mut acc = init;\n" <>
  "            for (i, x) in src.iter().enumerate() {\n" <>
  "                acc = combine(acc, map_el(i, x));\n" <>
  "            }\n" <>
  "            return acc;\n" <>
  "        }\n" <>
  "        let t0 = if route_trace_enabled() { Some(std::time::Instant::now()) } else { None };\n" <>
  "        let mut partials = SyncCells((0..num_chunks).map(|_| UnsafeCell::new(0i32)).collect());\n" <>
  "        struct Ctx<'a, T, M, C> {\n" <>
  "            src: &'a [T],\n" <>
  "            partials: &'a SyncCells<i32>,\n" <>
  "            map_el: &'a M,\n" <>
  "            combine: &'a C,\n" <>
  "        }\n" <>
  "        unsafe fn run_chunk<T: Sync, M: Fn(usize, &T) -> i32 + Sync, C: Fn(i32, i32) -> i32 + Sync>(raw: *const (), c: usize, n: usize) {\n" <>
  "            let ctx = &*(raw as *const Ctx<'_, T, M, C>);\n" <>
  "            let (start, end) = chunk_bounds(ctx.src.len(), c, n);\n" <>
  "            let mut acc = (ctx.map_el)(start, ctx.src.get_unchecked(start));\n" <>
  "            for i in (start + 1)..end {\n" <>
  "                acc = (ctx.combine)(acc, (ctx.map_el)(i, ctx.src.get_unchecked(i)));\n" <>
  "            }\n" <>
  "            *ctx.partials.0[c].get() = acc;\n" <>
  "        }\n" <>
  "        let ctx = Ctx { src, partials: &partials, map_el: &map_el, combine: &combine };\n" <>
  "        let ran = pool.execute_chunks(num_chunks, run_chunk::<T, M, C>, (&ctx as *const Ctx<'_, T, M, C>) as *const ());\n" <>
  "        if !ran {\n" <>
  "            let mut acc = init;\n" <>
  "            for (i, x) in src.iter().enumerate() {\n" <>
  "                acc = combine(acc, map_el(i, x));\n" <>
  "            }\n" <>
  "            return acc;\n" <>
  "        }\n" <>
  "        let mut acc = init;\n" <>
  "        for cell in partials.0.iter_mut() {\n" <>
  "            acc = combine(acc, *cell.get_mut());\n" <>
  "        }\n" <>
  "        if let Some(start_t) = t0 {\n" <>
  "            eprintln!(\"[purust-route] tier=cpu-par op=foldl len={} chunks={} threads={} us={}\", len, num_chunks, pool.num_threads, start_t.elapsed().as_micros());\n" <>
  "        }\n" <>
  "        acc\n" <>
  "    }\n\n" <>
  "    #[inline(never)]\n" <>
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
  "        let Some(pool) = global_pool() else {\n" <>
  "            let mut acc = init;\n" <>
  "            for off in 0..len {\n" <>
  "                acc = combine(acc, map_el(lo + (off as i64) * step));\n" <>
  "            }\n" <>
  "            return acc;\n" <>
  "        };\n" <>
  "        let num_chunks = plan_chunks(len, pool.num_threads, min_chunk);\n" <>
  "        if num_chunks <= 1 || IN_WORKER.with(|c| c.get()) {\n" <>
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
  "    }\n" <>
  parallelRangeLib <>
  parallelForkJoinLib <>
  "}\n"
