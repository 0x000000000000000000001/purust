-- | Fast exception (`fast_exn`) and Church-dispatch (`church_dispatch`) runtime helpers for `purust_core`.
module Purust.CodeGen.Prelude.FastExn
  ( fastExnAndTailSource
  ) where

import Prelude

fastExnAndTailSource :: String
fastExnAndTailSource =
  "pub type UnknownType = Value;\n\n" <>
  "pub mod fast_exn {\n" <>
  "    use std::any::Any;\n" <>
  "    use std::cell::{Cell, RefCell};\n" <>
  "    use std::sync::atomic::{AtomicU32, Ordering};\n" <>
  "    use std::sync::Arc;\n" <>
  "    static DEPTH_ANY: AtomicU32 = AtomicU32::new(0);\n" <>
  "    static PENDING_ANY: AtomicU32 = AtomicU32::new(0);\n" <>
  "    thread_local! {\n" <>
  "        static DEPTH: Cell<u32> = const { Cell::new(0) };\n" <>
  "        static HAS_PENDING: Cell<bool> = const { Cell::new(false) };\n" <>
  "        static PENDING: RefCell<Option<Arc<dyn Any + Send + Sync>>> = const { RefCell::new(None) };\n" <>
  "    }\n" <>
  "    #[inline(always)]\n" <>
  "    pub fn is_active() -> bool {\n" <>
  "        if DEPTH_ANY.load(Ordering::Relaxed) == 0 { return false; }\n" <>
  "        is_active_slow()\n" <>
  "    }\n" <>
  "    #[cold]\n" <>
  "    #[inline(never)]\n" <>
  "    fn is_active_slow() -> bool { DEPTH.with(|d| d.get() > 0) }\n" <>
  "    #[inline(always)]\n" <>
  "    pub fn has_pending() -> bool {\n" <>
  "        if PENDING_ANY.load(Ordering::Relaxed) == 0 { return false; }\n" <>
  "        has_pending_slow()\n" <>
  "    }\n" <>
  "    #[cold]\n" <>
  "    #[inline(never)]\n" <>
  "    fn has_pending_slow() -> bool { HAS_PENDING.with(|h| h.get()) }\n" <>
  "    #[inline(never)]\n" <>
  "    pub fn set_pending(payload: Arc<dyn Any + Send + Sync>) {\n" <>
  "        PENDING.with(|p| *p.borrow_mut() = Some(payload));\n" <>
  "        HAS_PENDING.with(|h| {\n" <>
  "            if !h.replace(true) {\n" <>
  "                PENDING_ANY.fetch_add(1, Ordering::Relaxed);\n" <>
  "            }\n" <>
  "        });\n" <>
  "    }\n" <>
  "    #[inline(always)]\n" <>
  "    pub fn take_pending() -> Option<Arc<dyn Any + Send + Sync>> {\n" <>
  "        if !has_pending() { return None; }\n" <>
  "        take_pending_slow()\n" <>
  "    }\n" <>
  "    #[cold]\n" <>
  "    #[inline(never)]\n" <>
  "    fn take_pending_slow() -> Option<Arc<dyn Any + Send + Sync>> {\n" <>
  "        HAS_PENDING.with(|h| {\n" <>
  "            if h.replace(false) {\n" <>
  "                PENDING_ANY.fetch_sub(1, Ordering::Relaxed);\n" <>
  "            }\n" <>
  "        });\n" <>
  "        PENDING.with(|p| p.borrow_mut().take())\n" <>
  "    }\n" <>
  "    pub struct CatchGuard { prev: u32 }\n" <>
  "    impl CatchGuard {\n" <>
  "        #[inline(always)]\n" <>
  "        pub fn enter() -> Self {\n" <>
  "            let prev = DEPTH.with(|d| { let v = d.get(); d.set(v + 1); v });\n" <>
  "            if prev == 0 { DEPTH_ANY.fetch_add(1, Ordering::Relaxed); }\n" <>
  "            Self { prev }\n" <>
  "        }\n" <>
  "    }\n" <>
  "    impl Drop for CatchGuard {\n" <>
  "        #[inline(always)]\n" <>
  "        fn drop(&mut self) {\n" <>
  "            DEPTH.with(|d| d.set(self.prev));\n" <>
  "            if self.prev == 0 { DEPTH_ANY.fetch_sub(1, Ordering::Relaxed); }\n" <>
  "        }\n" <>
  "    }\n" <>
  "    pub struct PureBoundaryGuard { prev: u32 }\n" <>
  "    impl PureBoundaryGuard {\n" <>
  "        #[inline(always)]\n" <>
  "        pub fn enter() -> Self {\n" <>
  "            if DEPTH_ANY.load(Ordering::Relaxed) == 0 { return Self { prev: 0 }; }\n" <>
  "            let prev = DEPTH.with(|d| { let v = d.get(); d.set(0); v });\n" <>
  "            if prev > 0 { DEPTH_ANY.fetch_sub(1, Ordering::Relaxed); }\n" <>
  "            Self { prev }\n" <>
  "        }\n" <>
  "    }\n" <>
  "    impl Drop for PureBoundaryGuard {\n" <>
  "        #[inline(always)]\n" <>
  "        fn drop(&mut self) {\n" <>
  "            if self.prev > 0 {\n" <>
  "                DEPTH.with(|d| d.set(self.prev));\n" <>
  "                DEPTH_ANY.fetch_add(1, Ordering::Relaxed);\n" <>
  "            }\n" <>
  "        }\n" <>
  "    }\n" <>
  "}\n\n" <>
  "pub mod church_dispatch {\n" <>
  "    use super::{Func1, Value};\n" <>
  "    use std::cell::{Cell, RefCell};\n" <>
  "    struct State {\n" <>
  "        depth: Cell<usize>,\n" <>
  "        fast_state: Cell<u8>,\n" <>
  "        fast_val: Cell<Value>,\n" <>
  "        overflow: RefCell<Vec<Value>>,\n" <>
  "    }\n" <>
  "    struct StateDrop(*mut State);\n" <>
  "    impl Drop for StateDrop {\n" <>
  "        fn drop(&mut self) {\n" <>
  "            if !self.0.is_null() {\n" <>
  "                let _ = FAST_STATE.try_with(|c| c.set(std::ptr::null_mut()));\n" <>
  "                unsafe { drop(Box::from_raw(self.0)); }\n" <>
  "            }\n" <>
  "        }\n" <>
  "    }\n" <>
  "    thread_local! {\n" <>
  "        static FAST_STATE: Cell<*mut State> = const { Cell::new(std::ptr::null_mut()) };\n" <>
  "        static STATE_OWNER: RefCell<Option<StateDrop>> = const { RefCell::new(None) };\n" <>
  "    }\n" <>
  "    #[cold]\n" <>
  "    #[inline(never)]\n" <>
  "    fn init_state() -> *mut State {\n" <>
  "        let ptr = Box::into_raw(Box::new(State {\n" <>
  "            depth: Cell::new(0),\n" <>
  "            fast_state: Cell::new(0),\n" <>
  "            fast_val: Cell::new(Value::Unit),\n" <>
  "            overflow: RefCell::new(Vec::new()),\n" <>
  "        }));\n" <>
  "        FAST_STATE.with(|c| c.set(ptr));\n" <>
  "        let _ = STATE_OWNER.try_with(|o| *o.borrow_mut() = Some(StateDrop(ptr)));\n" <>
  "        ptr\n" <>
  "    }\n" <>
  "    #[inline(always)]\n" <>
  "    fn state_ptr() -> *mut State {\n" <>
  "        let p = FAST_STATE.with(|c| c.get());\n" <>
  "        if !p.is_null() { p } else { init_state() }\n" <>
  "    }\n" <>
  "    pub struct Guard(usize, *mut State);\n" <>
  "    impl Guard {\n" <>
  "        #[inline(always)]\n" <>
  "        pub fn enter() -> Self {\n" <>
  "            let p = state_ptr();\n" <>
  "            let s = unsafe { &*p };\n" <>
  "            let d = s.depth.get();\n" <>
  "            if d == 0 {\n" <>
  "                s.depth.set(1);\n" <>
  "                s.fast_state.set(0);\n" <>
  "                Self(usize::MAX, p)\n" <>
  "            } else {\n" <>
  "                s.depth.set(d + 1);\n" <>
  "                Self(s.overflow.borrow().len(), p)\n" <>
  "            }\n" <>
  "        }\n" <>
  "    }\n" <>
  "    impl Drop for Guard {\n" <>
  "        #[cold]\n" <>
  "        #[inline(never)]\n" <>
  "        fn drop(&mut self) {\n" <>
  "            let s = unsafe { &*self.1 };\n" <>
  "            if self.0 == usize::MAX {\n" <>
  "                if s.fast_state.get() >= 2 {\n" <>
  "                    s.overflow.borrow_mut().clear();\n" <>
  "                }\n" <>
  "                s.fast_val.set(Value::Unit);\n" <>
  "                s.fast_state.set(0);\n" <>
  "                s.depth.set(0);\n" <>
  "            } else {\n" <>
  "                s.overflow.borrow_mut().truncate(self.0);\n" <>
  "                s.depth.set(s.depth.get().saturating_sub(1));\n" <>
  "            }\n" <>
  "        }\n" <>
  "    }\n" <>
  "    #[cold]\n" <>
  "    #[inline(never)]\n" <>
  "    fn push_slow(s: &State, tag: i64, payload: Value) -> Value {\n" <>
  "        if s.depth.get() == 1 {\n" <>
  "            s.fast_state.set(2);\n" <>
  "        }\n" <>
  "        let mut v = s.overflow.borrow_mut();\n" <>
  "        let idx = v.len() as i64;\n" <>
  "        v.push(payload);\n" <>
  "        Value::Int((idx << 17) | (tag & 0xFFFF))\n" <>
  "    }\n" <>
  "    #[inline(always)]\n" <>
  "    pub fn push(tag: i64, payload: Value) -> Value {\n" <>
  "        let s = unsafe { &*state_ptr() };\n" <>
  "        if s.depth.get() == 1 && s.fast_state.get() == 0 {\n" <>
  "            std::mem::forget(s.fast_val.replace(payload));\n" <>
  "            s.fast_state.set(1);\n" <>
  "            Value::Int((tag & 0xFFFF) | 0x10000)\n" <>
  "        } else {\n" <>
  "            push_slow(s, tag, payload)\n" <>
  "        }\n" <>
  "    }\n" <>
  "    #[cold]\n" <>
  "    #[inline(never)]\n" <>
  "    fn take_slow(s: &State, base: usize, bits: i64) -> Value {\n" <>
  "        let val = if base == usize::MAX && (bits & 0x10000) != 0 {\n" <>
  "            s.overflow.borrow_mut().clear();\n" <>
  "            s.fast_val.replace(Value::Unit)\n" <>
  "        } else {\n" <>
  "            let idx = (bits >> 17) as usize;\n" <>
  "            let mut v = s.overflow.borrow_mut();\n" <>
  "            let min_idx = if base == usize::MAX { 0 } else { base };\n" <>
  "            assert!(idx >= min_idx && idx < v.len(), \"church_dispatch: invalid token\");\n" <>
  "            let v0 = std::mem::replace(&mut v[idx], Value::Unit);\n" <>
  "            v.truncate(min_idx);\n" <>
  "            v0\n" <>
  "        };\n" <>
  "        if base == usize::MAX {\n" <>
  "            s.fast_val.set(Value::Unit);\n" <>
  "            s.fast_state.set(0);\n" <>
  "            s.depth.set(0);\n" <>
  "        } else {\n" <>
  "            s.depth.set(s.depth.get().saturating_sub(1));\n" <>
  "        }\n" <>
  "        val\n" <>
  "    }\n" <>
  "    #[inline(always)]\n" <>
  "    pub fn take(guard: Guard, token: Value) -> (i64, Value) {\n" <>
  "        let bits = token.into_int();\n" <>
  "        let tag = bits & 0xFFFF;\n" <>
  "        let base = guard.0;\n" <>
  "        let s = unsafe { &*guard.1 };\n" <>
  "        let payload = if base == usize::MAX && (bits & 0x10000) != 0 && s.fast_state.get() == 1 {\n" <>
  "            let val = s.fast_val.replace(Value::Unit);\n" <>
  "            s.fast_state.set(0);\n" <>
  "            s.depth.set(0);\n" <>
  "            val\n" <>
  "        } else {\n" <>
  "            take_slow(s, base, bits)\n" <>
  "        };\n" <>
  "        std::mem::forget(guard);\n" <>
  "        (tag, payload)\n" <>
  "    }\n" <>
  "    #[inline(always)]\n" <>
  "    pub fn dispatch(f: &Func1<Value, Value>, rec: Value) -> (i64, Value) {\n" <>
  "        let guard = Guard::enter();\n" <>
  "        let tok = f.invoke(rec);\n" <>
  "        take(guard, tok)\n" <>
  "    }\n" <>
  "}\n\n"
