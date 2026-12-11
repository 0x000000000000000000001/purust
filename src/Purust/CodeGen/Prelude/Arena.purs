-- | Scoped chunked bump-allocator (`TypedArena<T>`) and loop chunk recycler emitted into `purust_core`.
module Purust.CodeGen.Prelude.Arena
  ( arenaRuntimeSource
  ) where

import Prelude

-- | Emits `TypedArena<T>` with no custom `Drop` impl so Rust's stdlib
-- | `#[may_dangle]` on `Vec<T>` allows self-referential `&'a T<'a>` graphs
-- | even when `T` contains owned `Drop` fields such as `String`, plus
-- | `ArenaReuseBuf` / `ArenaRecycleGuard` for zero-malloc per-iteration reuse.
arenaRuntimeSource :: String
arenaRuntimeSource =
  "pub struct ArenaReuseBuf {\n" <>
  "    ptr: *mut u8,\n" <>
  "    cap: usize,\n" <>
  "    drop_fn: unsafe fn(*mut u8, usize),\n" <>
  "}\n\n" <>
  "unsafe fn __purust_drop_empty_arena_vec<T>(ptr: *mut u8, cap: usize) {\n" <>
  "    if cap > 0 {\n" <>
  "        drop(std::vec::Vec::<T>::from_raw_parts(ptr as *mut T, 0, cap));\n" <>
  "    }\n" <>
  "}\n\n" <>
  "impl ArenaReuseBuf {\n" <>
  "    #[inline(always)]\n" <>
  "    pub fn new<T>() -> Self {\n" <>
  "        Self { ptr: std::ptr::null_mut(), cap: 0, drop_fn: __purust_drop_empty_arena_vec::<T> }\n" <>
  "    }\n\n" <>
  "    #[inline(always)]\n" <>
  "    fn take_vec<T>(&mut self) -> std::vec::Vec<T> {\n" <>
  "        if self.cap > 0 {\n" <>
  "            let ptr = self.ptr as *mut T;\n" <>
  "            let cap = self.cap;\n" <>
  "            self.ptr = std::ptr::null_mut();\n" <>
  "            self.cap = 0;\n" <>
  "            unsafe { std::vec::Vec::from_raw_parts(ptr, 0, cap) }\n" <>
  "        } else {\n" <>
  "            std::vec::Vec::new()\n" <>
  "        }\n" <>
  "    }\n\n" <>
  "    #[inline(always)]\n" <>
  "    fn put_vec<T>(&mut self, mut v: std::vec::Vec<T>) {\n" <>
  "        v.clear();\n" <>
  "        let cap = v.capacity();\n" <>
  "        if cap > 0 {\n" <>
  "            if self.cap > 0 {\n" <>
  "                unsafe { (self.drop_fn)(self.ptr, self.cap) };\n" <>
  "            }\n" <>
  "            let mut md = std::mem::ManuallyDrop::new(v);\n" <>
  "            self.ptr = md.as_mut_ptr() as *mut u8;\n" <>
  "            self.cap = cap;\n" <>
  "        }\n" <>
  "    }\n" <>
  "}\n\n" <>
  "impl Drop for ArenaReuseBuf {\n" <>
  "    #[inline]\n" <>
  "    fn drop(&mut self) {\n" <>
  "        if self.cap > 0 {\n" <>
  "            unsafe { (self.drop_fn)(self.ptr, self.cap) };\n" <>
  "        }\n" <>
  "    }\n" <>
  "}\n\n" <>
  "pub struct TypedArena<T> {\n" <>
  "    cur: std::cell::UnsafeCell<std::vec::Vec<T>>,\n" <>
  "    full: std::cell::UnsafeCell<std::vec::Vec<std::vec::Vec<T>>>,\n" <>
  "}\n\n" <>
  "impl<T> TypedArena<T> {\n" <>
  "    #[inline(always)]\n" <>
  "    pub fn new() -> Self {\n" <>
  "        Self {\n" <>
  "            cur: std::cell::UnsafeCell::new(std::vec::Vec::new()),\n" <>
  "            full: std::cell::UnsafeCell::new(std::vec::Vec::new()),\n" <>
  "        }\n" <>
  "    }\n\n" <>
  "    #[inline(always)]\n" <>
  "    pub fn from_reuse(buf: &mut ArenaReuseBuf) -> Self {\n" <>
  "        Self {\n" <>
  "            cur: std::cell::UnsafeCell::new(buf.take_vec()),\n" <>
  "            full: std::cell::UnsafeCell::new(std::vec::Vec::new()),\n" <>
  "        }\n" <>
  "    }\n\n" <>
  "    #[inline(always)]\n" <>
  "    pub fn alloc(&self, val: T) -> &T {\n" <>
  "        unsafe {\n" <>
  "            let cur = &mut *self.cur.get();\n" <>
  "            let len = cur.len();\n" <>
  "            if len < cur.capacity() {\n" <>
  "                let ptr = cur.as_mut_ptr().add(len);\n" <>
  "                ptr.write(val);\n" <>
  "                cur.set_len(len + 1);\n" <>
  "                return &*ptr;\n" <>
  "            }\n" <>
  "        }\n" <>
  "        self.alloc_grow(val)\n" <>
  "    }\n\n" <>
  "    #[cold]\n" <>
  "    #[inline(never)]\n" <>
  "    fn alloc_grow(&self, val: T) -> &T {\n" <>
  "        unsafe {\n" <>
  "            let cur = &mut *self.cur.get();\n" <>
  "            let old_cap = cur.capacity();\n" <>
  "            let next_cap = if old_cap == 0 { 64 } else { (old_cap * 2).min(4096) };\n" <>
  "            let next = std::vec::Vec::with_capacity(next_cap);\n" <>
  "            let old = std::mem::replace(cur, next);\n" <>
  "            if !old.is_empty() {\n" <>
  "                (*self.full.get()).push(old);\n" <>
  "            }\n" <>
  "            let ptr = cur.as_mut_ptr();\n" <>
  "            ptr.write(val);\n" <>
  "            cur.set_len(1);\n" <>
  "            &*ptr\n" <>
  "        }\n" <>
  "    }\n" <>
  "}\n\n" <>
  "pub struct ArenaRecycleGuard<T> {\n" <>
  "    cur_ptr: *mut std::vec::Vec<T>,\n" <>
  "    buf: *mut ArenaReuseBuf,\n" <>
  "}\n\n" <>
  "impl<T> ArenaRecycleGuard<T> {\n" <>
  "    #[inline(always)]\n" <>
  "    pub fn new(arena: &TypedArena<T>, buf: &mut ArenaReuseBuf) -> Self {\n" <>
  "        Self { cur_ptr: arena.cur.get(), buf: buf as *mut ArenaReuseBuf }\n" <>
  "    }\n" <>
  "}\n\n" <>
  "impl<T> Drop for ArenaRecycleGuard<T> {\n" <>
  "    #[inline(always)]\n" <>
  "    fn drop(&mut self) {\n" <>
  "        unsafe {\n" <>
  "            let v = std::mem::replace(&mut *self.cur_ptr, std::vec::Vec::new());\n" <>
  "            (*self.buf).put_vec(v);\n" <>
  "        }\n" <>
  "    }\n" <>
  "}\n\n"
