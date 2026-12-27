-- | Phase 10.1: Apple Silicon P-core detection (`hw.perflevel0.physicalcpu`) and
-- | re-entrant work-stealing fork-join runtime (`par_join`, `par_join_rec`, `par_join3`,
-- | `par_join4`, `fj_depth_cutoff`) appended to `purust_par`.
-- | Zero external dependencies, lazy OnceLock init, LIFO/FIFO deques, active helping
-- | while waiting (deadlock-free), and lazy spine-depth wakeup (0 overhead on small trees).
module Purust.CodeGen.Prelude.ParallelForkJoin
  ( parallelForkJoinLib
  ) where

import Prelude

parallelForkJoinLib :: String
parallelForkJoinLib =
  "\n    #[cfg(all(target_os = \"macos\", not(miri)))]\n" <>
  "    unsafe extern \"C\" {\n" <>
  "        fn sysctlbyname(\n" <>
  "            name: *const std::ffi::c_char,\n" <>
  "            oldp: *mut std::ffi::c_void,\n" <>
  "            oldlenp: *mut usize,\n" <>
  "            newp: *const std::ffi::c_void,\n" <>
  "            newlen: usize,\n" <>
  "        ) -> std::ffi::c_int;\n" <>
  "    }\n\n" <>
  "    #[inline]\n" <>
  "    pub fn pcore_threads() -> Option<usize> {\n" <>
  "        #[cfg(all(target_os = \"macos\", not(miri)))]\n" <>
  "        {\n" <>
  "            let name = b\"hw.perflevel0.physicalcpu\\0\";\n" <>
  "            let mut val: u32 = 0;\n" <>
  "            let mut len = std::mem::size_of::<u32>();\n" <>
  "            let rc = unsafe {\n" <>
  "                sysctlbyname(\n" <>
  "                    name.as_ptr() as *const std::ffi::c_char,\n" <>
  "                    (&mut val as *mut u32) as *mut std::ffi::c_void,\n" <>
  "                    &mut len,\n" <>
  "                    std::ptr::null(),\n" <>
  "                    0,\n" <>
  "                )\n" <>
  "            };\n" <>
  "            if rc == 0 && val > 0 {\n" <>
  "                return Some((val as usize).clamp(1, 64));\n" <>
  "            }\n" <>
  "        }\n" <>
  "        None\n" <>
  "    }\n\n" <>
  "    struct WsTask {\n" <>
  "        run: unsafe fn(*const ()),\n" <>
  "        ctx: *const (),\n" <>
  "        done: *const std::sync::atomic::AtomicBool,\n" <>
  "    }\n" <>
  "    unsafe impl Send for WsTask {}\n\n" <>
  "    struct WsShared {\n" <>
  "        deques: Vec<Mutex<std::collections::VecDeque<WsTask>>>,\n" <>
  "        pending: AtomicUsize,\n" <>
  "        sleep_mu: Mutex<()>,\n" <>
  "        sleep_cv: Condvar,\n" <>
  "        sleepers: AtomicUsize,\n" <>
  "        woke_any: std::sync::atomic::AtomicBool,\n" <>
  "    }\n\n" <>
  "    thread_local! {\n" <>
  "        static WS_TID: Cell<Option<usize>> = const { Cell::new(None) };\n" <>
  "        static WS_REC_DEPTH: Cell<usize> = const { Cell::new(0) };\n" <>
  "    }\n\n" <>
  "    struct WsPool {\n" <>
  "        threads: usize,\n" <>
  "        shared: Arc<WsShared>,\n" <>
  "    }\n\n" <>
  "    fn ws_try_steal_or_pop(tid: usize, sh: &WsShared) -> Option<WsTask> {\n" <>
  "        if sh.pending.load(Ordering::Acquire) == 0 {\n" <>
  "            return None;\n" <>
  "        }\n" <>
  "        let n = sh.deques.len();\n" <>
  "        if tid < n {\n" <>
  "            if let Ok(mut dq) = sh.deques[tid].try_lock() {\n" <>
  "                if let Some(t) = dq.pop_back() {\n" <>
  "                    sh.pending.fetch_sub(1, Ordering::Relaxed);\n" <>
  "                    return Some(t);\n" <>
  "                }\n" <>
  "            }\n" <>
  "        }\n" <>
  "        for off in 1..n {\n" <>
  "            let victim = (tid + off) % n;\n" <>
  "            if let Ok(mut vq) = sh.deques[victim].try_lock() {\n" <>
  "                if let Some(t) = vq.pop_front() {\n" <>
  "                    sh.pending.fetch_sub(1, Ordering::Relaxed);\n" <>
  "                    return Some(t);\n" <>
  "                }\n" <>
  "            }\n" <>
  "        }\n" <>
  "        None\n" <>
  "    }\n\n" <>
  "    #[inline]\n" <>
  "    fn ws_exec_task(t: WsTask) {\n" <>
  "        let _guard = InWorkerGuard::enter();\n" <>
  "        unsafe {\n" <>
  "            (t.run)(t.ctx);\n" <>
  "            (*t.done).store(true, Ordering::Release);\n" <>
  "        }\n" <>
  "    }\n\n" <>
  "    fn ws_worker_loop(tid: usize, sh: Arc<WsShared>) {\n" <>
  "        WS_TID.with(|c| c.set(Some(tid)));\n" <>
  "        let mut idle_spins = 0u32;\n" <>
  "        loop {\n" <>
  "            if let Some(t) = ws_try_steal_or_pop(tid, &sh) {\n" <>
  "                ws_exec_task(t);\n" <>
  "                idle_spins = 0;\n" <>
  "            } else if idle_spins < 256 {\n" <>
  "                idle_spins += 1;\n" <>
  "                std::hint::spin_loop();\n" <>
  "            } else {\n" <>
  "                sh.sleepers.fetch_add(1, Ordering::AcqRel);\n" <>
  "                let mut g = sh.sleep_mu.lock().unwrap_or_else(|e| e.into_inner());\n" <>
  "                while sh.pending.load(Ordering::Acquire) == 0 {\n" <>
  "                    g = sh.sleep_cv.wait(g).unwrap_or_else(|e| e.into_inner());\n" <>
  "                }\n" <>
  "                drop(g);\n" <>
  "                sh.sleepers.fetch_sub(1, Ordering::AcqRel);\n" <>
  "                idle_spins = 0;\n" <>
  "            }\n" <>
  "        }\n" <>
  "    }\n\n" <>
  "    impl WsPool {\n" <>
  "        fn new(num_threads: usize) -> Self {\n" <>
  "            let mut deques = Vec::with_capacity(num_threads);\n" <>
  "            for _ in 0..num_threads {\n" <>
  "                deques.push(Mutex::new(std::collections::VecDeque::with_capacity(64)));\n" <>
  "            }\n" <>
  "            let shared = Arc::new(WsShared {\n" <>
  "                deques,\n" <>
  "                pending: AtomicUsize::new(0),\n" <>
  "                sleep_mu: Mutex::new(()),\n" <>
  "                sleep_cv: Condvar::new(),\n" <>
  "                sleepers: AtomicUsize::new(0),\n" <>
  "                woke_any: std::sync::atomic::AtomicBool::new(false),\n" <>
  "            });\n" <>
  "            let stack_size = std::env::var(\"PURUST_PAR_STACK_SIZE\")\n" <>
  "                .ok()\n" <>
  "                .and_then(|v| v.parse::<usize>().ok())\n" <>
  "                .filter(|&s| s >= 64 * 1024)\n" <>
  "                .unwrap_or(8 * 1024 * 1024);\n" <>
  "            let mut spawned = 0usize;\n" <>
  "            for tid in 1..num_threads {\n" <>
  "                let sh = Arc::clone(&shared);\n" <>
  "                if thread::Builder::new()\n" <>
  "                    .name(format!(\"purust-ws-{}\", tid))\n" <>
  "                    .stack_size(stack_size)\n" <>
  "                    .spawn(move || ws_worker_loop(tid, sh))\n" <>
  "                    .is_ok()\n" <>
  "                {\n" <>
  "                    spawned += 1;\n" <>
  "                } else {\n" <>
  "                    break;\n" <>
  "                }\n" <>
  "            }\n" <>
  "            Self { threads: spawned + 1, shared }\n" <>
  "        }\n\n" <>
  "        fn join_with_wake<A, B, FA, FB>(&self, wake_threshold: usize, fa: FA, fb: FB) -> (A, B)\n" <>
  "        where\n" <>
  "            A: Send,\n" <>
  "            B: Send,\n" <>
  "            FA: FnOnce() -> A + Send,\n" <>
  "            FB: FnOnce() -> B + Send,\n" <>
  "        {\n" <>
  "            if self.threads <= 1 {\n" <>
  "                return (fa(), fb());\n" <>
  "            }\n" <>
  "            let sh = &self.shared;\n" <>
  "            let my_tid = WS_TID.with(|c| c.get()).unwrap_or(0);\n" <>
  "            let mut b_fn = Some(fb);\n" <>
  "            let mut b_res: Option<std::thread::Result<B>> = None;\n" <>
  "            let b_done = std::sync::atomic::AtomicBool::new(false);\n" <>
  "            struct BCtx<'a, B, FB> {\n" <>
  "                f: &'a mut Option<FB>,\n" <>
  "                out: &'a mut Option<std::thread::Result<B>>,\n" <>
  "            }\n" <>
  "            unsafe fn run_b<B, FB: FnOnce() -> B>(raw: *const ()) {\n" <>
  "                let ctx = &mut *(raw as *mut BCtx<'_, B, FB>);\n" <>
  "                if let Some(f) = ctx.f.take() {\n" <>
  "                    *ctx.out = Some(panic::catch_unwind(AssertUnwindSafe(f)));\n" <>
  "                }\n" <>
  "            }\n" <>
  "            let mut b_ctx = BCtx { f: &mut b_fn, out: &mut b_res };\n" <>
  "            let task = WsTask {\n" <>
  "                run: run_b::<B, FB>,\n" <>
  "                ctx: (&mut b_ctx as *mut BCtx<'_, B, FB>) as *const (),\n" <>
  "                done: &b_done as *const std::sync::atomic::AtomicBool,\n" <>
  "            };\n" <>
  "            let (pushed, cur_pending) = {\n" <>
  "                let mut dq = sh.deques[my_tid].lock().unwrap_or_else(|e| e.into_inner());\n" <>
  "                if dq.len() < 128 {\n" <>
  "                    dq.push_back(task);\n" <>
  "                    let prev = sh.pending.fetch_add(1, Ordering::Release);\n" <>
  "                    (true, prev + 1)\n" <>
  "                } else {\n" <>
  "                    (false, 0)\n" <>
  "                }\n" <>
  "            };\n" <>
  "            if !pushed {\n" <>
  "                let ra = fa();\n" <>
  "                let rb = b_fn.take().unwrap()();\n" <>
  "                return (ra, rb);\n" <>
  "            }\n" <>
  "            if cur_pending >= wake_threshold {\n" <>
  "                sh.woke_any.store(true, Ordering::Relaxed);\n" <>
  "                if sh.sleepers.load(Ordering::Acquire) > 0 {\n" <>
  "                    let _g = sh.sleep_mu.lock().unwrap_or_else(|e| e.into_inner());\n" <>
  "                    if wake_threshold <= 1 {\n" <>
  "                        sh.sleep_cv.notify_one();\n" <>
  "                    } else {\n" <>
  "                        sh.sleep_cv.notify_all();\n" <>
  "                    }\n" <>
  "                }\n" <>
  "            }\n" <>
  "            let a_res = panic::catch_unwind(AssertUnwindSafe(fa));\n" <>
  "            let popped_self = {\n" <>
  "                let mut dq = sh.deques[my_tid].lock().unwrap_or_else(|e| e.into_inner());\n" <>
  "                if dq.back().map_or(false, |t| std::ptr::eq(t.done, &b_done)) {\n" <>
  "                    let t = dq.pop_back().unwrap();\n" <>
  "                    sh.pending.fetch_sub(1, Ordering::Relaxed);\n" <>
  "                    Some(t)\n" <>
  "                } else {\n" <>
  "                    None\n" <>
  "                }\n" <>
  "            };\n" <>
  "            if let Some(t) = popped_self {\n" <>
  "                unsafe { (t.run)(t.ctx); }\n" <>
  "            } else {\n" <>
  "                let mut spins = 0u32;\n" <>
  "                while !b_done.load(Ordering::Acquire) {\n" <>
  "                    if let Some(t) = ws_try_steal_or_pop(my_tid, sh) {\n" <>
  "                        ws_exec_task(t);\n" <>
  "                        spins = 0;\n" <>
  "                    } else if spins < 128 {\n" <>
  "                        spins += 1;\n" <>
  "                        std::hint::spin_loop();\n" <>
  "                    } else {\n" <>
  "                        thread::yield_now();\n" <>
  "                    }\n" <>
  "                }\n" <>
  "            }\n" <>
  "            let ra = match a_res {\n" <>
  "                Ok(v) => v,\n" <>
  "                Err(p) => panic::resume_unwind(p),\n" <>
  "            };\n" <>
  "            let rb = match b_res.take().unwrap() {\n" <>
  "                Ok(v) => v,\n" <>
  "                Err(p) => panic::resume_unwind(p),\n" <>
  "            };\n" <>
  "            (ra, rb)\n" <>
  "        }\n" <>
  "    }\n\n" <>
  "    static WS_POOL: OnceLock<WsPool> = OnceLock::new();\n\n" <>
  "    fn global_ws_pool() -> Option<&'static WsPool> {\n" <>
  "        let n = configured_threads();\n" <>
  "        if n <= 1 {\n" <>
  "            return None;\n" <>
  "        }\n" <>
  "        Some(WS_POOL.get_or_init(|| WsPool::new(n)))\n" <>
  "    }\n\n" <>
  "    #[inline]\n" <>
  "    pub fn fj_depth_cutoff() -> u32 {\n" <>
  "        let n = configured_threads();\n" <>
  "        if n <= 1 || IN_WORKER.with(|c| c.get()) || WS_REC_DEPTH.with(|c| c.get() > 0) {\n" <>
  "            return 0;\n" <>
  "        }\n" <>
  "        let target = (n * 8).next_power_of_two();\n" <>
  "        target.trailing_zeros().clamp(5, 10)\n" <>
  "    }\n\n" <>
  "    struct WsRecDepthGuard(usize);\n" <>
  "    impl WsRecDepthGuard {\n" <>
  "        #[inline(always)]\n" <>
  "        fn enter() -> Self {\n" <>
  "            let prev = WS_REC_DEPTH.with(|c| { let p = c.get(); c.set(p + 1); p });\n" <>
  "            Self(prev)\n" <>
  "        }\n" <>
  "    }\n" <>
  "    impl Drop for WsRecDepthGuard {\n" <>
  "        #[inline(always)]\n" <>
  "        fn drop(&mut self) {\n" <>
  "            let prev = self.0;\n" <>
  "            WS_REC_DEPTH.with(|c| c.set(prev));\n" <>
  "        }\n" <>
  "    }\n\n" <>
  "    /// Eager 2-way work-stealing fork-join (for `Control.Parallel` `parallel a <*> parallel b`).\n" <>
  "    #[inline(never)]\n" <>
  "    pub fn par_join<A: Send, B: Send, FA: FnOnce() -> A + Send, FB: FnOnce() -> B + Send>(fa: FA, fb: FB) -> (A, B) {\n" <>
  "        let Some(pool) = global_ws_pool() else {\n" <>
  "            return (fa(), fb());\n" <>
  "        };\n" <>
  "        let is_root = WS_TID.with(|c| c.get().is_none()) && WS_REC_DEPTH.with(|c| c.get() == 0);\n" <>
  "        let t0 = if is_root && route_trace_enabled() { Some(std::time::Instant::now()) } else { None };\n" <>
  "        let prev = WS_REC_DEPTH.with(|c| { let p = c.get(); c.set(p + 1); p });\n" <>
  "        let res = pool.join_with_wake(1, fa, fb);\n" <>
  "        WS_REC_DEPTH.with(|c| c.set(prev));\n" <>
  "        if let Some(st) = t0 {\n" <>
  "            eprintln!(\"[purust-route] tier=cpu-fj op=par-join threads={} us={}\", pool.threads, st.elapsed().as_micros());\n" <>
  "        }\n" <>
  "        res\n" <>
  "    }\n\n" <>
  "    /// Lazy-wakeup recursive fork-join: zero thread-spawn and zero wakeup on shallow/small trees (depth < 6).\n" <>
  "    #[inline(never)]\n" <>
  "    pub fn par_join_rec<A: Send, B: Send, FA: FnOnce() -> A + Send, FB: FnOnce() -> B + Send>(depth: u32, fa: FA, fb: FB) -> (A, B) {\n" <>
  "        let _rec_guard = WsRecDepthGuard::enter();\n" <>
  "        let pool = match WS_POOL.get() {\n" <>
  "            Some(p) => p,\n" <>
  "            None => {\n" <>
  "                if depth < 6 {\n" <>
  "                    return (fa(), fb());\n" <>
  "                }\n" <>
  "                let Some(p) = global_ws_pool() else {\n" <>
  "                    return (fa(), fb());\n" <>
  "                };\n" <>
  "                p\n" <>
  "            }\n" <>
  "        };\n" <>
  "        let is_root = depth == 0 && WS_TID.with(|c| c.get().is_none());\n" <>
  "        if is_root {\n" <>
  "            pool.shared.woke_any.store(false, Ordering::Relaxed);\n" <>
  "        }\n" <>
  "        let t0 = if is_root && route_trace_enabled() { Some(std::time::Instant::now()) } else { None };\n" <>
  "        let res = pool.join_with_wake(6, fa, fb);\n" <>
  "        if let Some(st) = t0 {\n" <>
  "            if pool.shared.woke_any.swap(false, Ordering::Relaxed) {\n" <>
  "                eprintln!(\"[purust-route] tier=cpu-fj op=fork-join-rec threads={} us={}\", pool.threads, st.elapsed().as_micros());\n" <>
  "            }\n" <>
  "        }\n" <>
  "        res\n" <>
  "    }\n\n" <>
  "    /// Scoped read-only pointer wrapper for statically proven pure `&T` tree traversals.\n" <>
  "    #[derive(Clone, Copy)]\n" <>
  "    pub struct RoSendPtr<T: ?Sized>(pub *const T);\n" <>
  "    unsafe impl<T: ?Sized> Send for RoSendPtr<T> {}\n" <>
  "    unsafe impl<T: ?Sized> Sync for RoSendPtr<T> {}\n" <>
  "    impl<T: ?Sized> RoSendPtr<T> {\n" <>
  "        #[inline(always)]\n" <>
  "        pub unsafe fn as_ref<'a>(&self) -> &'a T { &*self.0 }\n" <>
  "    }\n\n" <>
  "    #[inline(never)]\n" <>
  "    pub fn par_join3<A: Send, B: Send, C: Send, FA: FnOnce() -> A + Send, FB: FnOnce() -> B + Send, FC: FnOnce() -> C + Send>(fa: FA, fb: FB, fc: FC) -> (A, B, C) {\n" <>
  "        let (a, (b, c)) = par_join(fa, move || par_join(fb, fc));\n" <>
  "        (a, b, c)\n" <>
  "    }\n\n" <>
  "    #[inline(never)]\n" <>
  "    pub fn par_join4<A: Send, B: Send, C: Send, D: Send, FA: FnOnce() -> A + Send, FB: FnOnce() -> B + Send, FC: FnOnce() -> C + Send, FD: FnOnce() -> D + Send>(fa: FA, fb: FB, fc: FC, fd: FD) -> (A, B, C, D) {\n" <>
  "        let ((a, b), (c, d)) = par_join(move || par_join(fa, fb), move || par_join(fc, fd));\n" <>
  "        (a, b, c, d)\n" <>
  "    }\n"
