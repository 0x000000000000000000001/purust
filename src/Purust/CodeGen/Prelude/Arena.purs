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
  "    str_buf: std::vec::Vec<u8>,\n" <>
  "}\n\n" <>
  "unsafe fn __purust_drop_empty_arena_vec<T>(ptr: *mut u8, cap: usize) {\n" <>
  "    if cap > 0 {\n" <>
  "        drop(std::vec::Vec::<T>::from_raw_parts(ptr as *mut T, 0, cap));\n" <>
  "    }\n" <>
  "}\n\n" <>
  "impl ArenaReuseBuf {\n" <>
  "    #[inline(always)]\n" <>
  "    pub fn new<T>() -> Self {\n" <>
  "        Self { ptr: std::ptr::null_mut(), cap: 0, drop_fn: __purust_drop_empty_arena_vec::<T>, str_buf: std::vec::Vec::new() }\n" <>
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
  "    }\n\n" <>
  "    #[inline(always)]\n" <>
  "    fn take_str_buf(&mut self) -> std::vec::Vec<u8> {\n" <>
  "        std::mem::take(&mut self.str_buf)\n" <>
  "    }\n\n" <>
  "    #[inline(always)]\n" <>
  "    fn put_str_buf(&mut self, mut v: std::vec::Vec<u8>) {\n" <>
  "        v.clear();\n" <>
  "        if v.capacity() > 0 {\n" <>
  "            self.str_buf = v;\n" <>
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
  "    str_cur: std::cell::UnsafeCell<std::vec::Vec<u8>>,\n" <>
  "    str_full: std::cell::UnsafeCell<std::vec::Vec<std::vec::Vec<u8>>>,\n" <>
  "}\n\n" <>
  "impl<T> TypedArena<T> {\n" <>
  "    #[inline(always)]\n" <>
  "    pub fn new() -> Self {\n" <>
  "        Self {\n" <>
  "            cur: std::cell::UnsafeCell::new(std::vec::Vec::new()),\n" <>
  "            full: std::cell::UnsafeCell::new(std::vec::Vec::new()),\n" <>
  "            str_cur: std::cell::UnsafeCell::new(std::vec::Vec::new()),\n" <>
  "            str_full: std::cell::UnsafeCell::new(std::vec::Vec::new()),\n" <>
  "        }\n" <>
  "    }\n\n" <>
  "    #[inline(always)]\n" <>
  "    pub fn from_reuse(buf: &mut ArenaReuseBuf) -> Self {\n" <>
  "        Self {\n" <>
  "            cur: std::cell::UnsafeCell::new(buf.take_vec()),\n" <>
  "            full: std::cell::UnsafeCell::new(std::vec::Vec::new()),\n" <>
  "            str_cur: std::cell::UnsafeCell::new(buf.take_str_buf()),\n" <>
  "            str_full: std::cell::UnsafeCell::new(std::vec::Vec::new()),\n" <>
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
  "    }\n\n" <>
  "    #[inline(always)]\n" <>
  "    pub fn alloc_str(&self, s: &str) -> &str {\n" <>
  "        if s.is_empty() {\n" <>
  "            return \"\";\n" <>
  "        }\n" <>
  "        let bytes = s.as_bytes();\n" <>
  "        let need = bytes.len();\n" <>
  "        unsafe {\n" <>
  "            let cur = &mut *self.str_cur.get();\n" <>
  "            let len = cur.len();\n" <>
  "            if cur.capacity() - len >= need {\n" <>
  "                let ptr = cur.as_mut_ptr().add(len);\n" <>
  "                std::ptr::copy_nonoverlapping(bytes.as_ptr(), ptr, need);\n" <>
  "                cur.set_len(len + need);\n" <>
  "                return std::str::from_utf8_unchecked(std::slice::from_raw_parts(ptr, need));\n" <>
  "            }\n" <>
  "        }\n" <>
  "        self.alloc_str_grow(bytes)\n" <>
  "    }\n\n" <>
  "    #[cold]\n" <>
  "    #[inline(never)]\n" <>
  "    fn alloc_str_grow(&self, bytes: &[u8]) -> &str {\n" <>
  "        let need = bytes.len();\n" <>
  "        unsafe {\n" <>
  "            let cur = &mut *self.str_cur.get();\n" <>
  "            let old_cap = cur.capacity();\n" <>
  "            let next_cap = (if old_cap == 0 { 1024 } else { (old_cap * 2).min(65536) }).max(need);\n" <>
  "            let next = std::vec::Vec::with_capacity(next_cap);\n" <>
  "            let old = std::mem::replace(cur, next);\n" <>
  "            if !old.is_empty() {\n" <>
  "                (*self.str_full.get()).push(old);\n" <>
  "            }\n" <>
  "            let ptr = cur.as_mut_ptr();\n" <>
  "            std::ptr::copy_nonoverlapping(bytes.as_ptr(), ptr, need);\n" <>
  "            cur.set_len(need);\n" <>
  "            std::str::from_utf8_unchecked(std::slice::from_raw_parts(ptr, need))\n" <>
  "        }\n" <>
  "    }\n" <>
  "}\n\n" <>
  "pub struct ArenaRecycleGuard<T> {\n" <>
  "    cur_ptr: *mut std::vec::Vec<T>,\n" <>
  "    full_ptr: *mut std::vec::Vec<std::vec::Vec<T>>,\n" <>
  "    str_ptr: *mut std::vec::Vec<u8>,\n" <>
  "    buf: *mut ArenaReuseBuf,\n" <>
  "}\n\n" <>
  "impl<T> ArenaRecycleGuard<T> {\n" <>
  "    #[inline(always)]\n" <>
  "    pub fn new(arena: &TypedArena<T>, buf: &mut ArenaReuseBuf) -> Self {\n" <>
  "        Self { cur_ptr: arena.cur.get(), full_ptr: arena.full.get(), str_ptr: arena.str_cur.get(), buf: buf as *mut ArenaReuseBuf }\n" <>
  "    }\n" <>
  "}\n\n" <>
  "impl<T> Drop for ArenaRecycleGuard<T> {\n" <>
  "    #[inline(always)]\n" <>
  "    fn drop(&mut self) {\n" <>
  "        unsafe {\n" <>
  "            let v = std::mem::replace(&mut *self.cur_ptr, std::vec::Vec::new());\n" <>
  "            (*self.buf).put_vec(v);\n" <>
  "            if std::mem::needs_drop::<T>() {\n" <>
  "                (*self.full_ptr).clear();\n" <>
  "            }\n" <>
  "            let sv = std::mem::replace(&mut *self.str_ptr, std::vec::Vec::new());\n" <>
  "            if sv.capacity() > 0 {\n" <>
  "                (*self.buf).put_str_buf(sv);\n" <>
  "            }\n" <>
  "        }\n" <>
  "    }\n" <>
  "}\n\n" <>
  "#[cold]\n" <>
  "#[inline(never)]\n" <>
  "pub fn cold_call<R, F: FnOnce() -> R>(f: F) -> R {\n" <>
  "    f()\n" <>
  "}\n\n" <>
  "#[cold]\n" <>
  "#[inline(never)]\n" <>
  "pub fn cold_hint() {\n" <>
  "    std::sync::atomic::compiler_fence(std::sync::atomic::Ordering::SeqCst);\n" <>
  "}\n\n" <>
  "#[inline(never)]\n" <>
  "pub fn outline_call<R, F: FnOnce() -> R>(f: F) -> R {\n" <>
  "    f()\n" <>
  "}\n\n" <>
  "pub trait TlsScratchElem: Sized + Copy {\n" <>
  "    fn tls_pool_pop() -> std::vec::Vec<Self>;\n" <>
  "    fn tls_pool_push(v: std::vec::Vec<Self>);\n" <>
  "}\n\n" <>
  "macro_rules! impl_tls_scratch_elem {\n" <>
  "    ($T:ty, $mod_nm:ident) => {\n" <>
  "        mod $mod_nm {\n" <>
  "            std::thread_local! {\n" <>
  "                pub static POOL: std::cell::RefCell<std::vec::Vec<std::vec::Vec<$T>>> = const { std::cell::RefCell::new(std::vec::Vec::new()) };\n" <>
  "            }\n" <>
  "        }\n" <>
  "        impl TlsScratchElem for $T {\n" <>
  "            #[inline(always)]\n" <>
  "            fn tls_pool_pop() -> std::vec::Vec<Self> {\n" <>
  "                $mod_nm::POOL.with(|p| p.borrow_mut().pop().unwrap_or_default())\n" <>
  "            }\n" <>
  "            #[inline(always)]\n" <>
  "            fn tls_pool_push(mut v: std::vec::Vec<Self>) {\n" <>
  "                let max_cap = 262_144usize / std::mem::size_of::<$T>().max(1);\n" <>
  "                if v.capacity() > 0 && v.capacity() <= max_cap {\n" <>
  "                    v.clear();\n" <>
  "                    let _ = $mod_nm::POOL.try_with(|p| {\n" <>
  "                        if let std::result::Result::Ok(mut pool) = p.try_borrow_mut() {\n" <>
  "                            if pool.len() < 4 { pool.push(v); }\n" <>
  "                        }\n" <>
  "                    });\n" <>
  "                }\n" <>
  "            }\n" <>
  "        }\n" <>
  "    };\n" <>
  "}\n\n" <>
  "impl_tls_scratch_elem!(i32, __purust_tls_i32);\n" <>
  "impl_tls_scratch_elem!(i64, __purust_tls_i64);\n" <>
  "impl_tls_scratch_elem!(u32, __purust_tls_u32);\n" <>
  "impl_tls_scratch_elem!(u64, __purust_tls_u64);\n" <>
  "impl_tls_scratch_elem!(f64, __purust_tls_f64);\n" <>
  "impl_tls_scratch_elem!(bool, __purust_tls_bool);\n" <>
  "impl_tls_scratch_elem!(u8, __purust_tls_u8);\n" <>
  "impl_tls_scratch_elem!(usize, __purust_tls_usize);\n" <>
  "impl_tls_scratch_elem!(std::mem::MaybeUninit<u32>, __purust_tls_mu_u32);\n" <>
  "impl_tls_scratch_elem!(std::mem::MaybeUninit<i64>, __purust_tls_mu_i64);\n" <>
  "impl_tls_scratch_elem!(std::mem::MaybeUninit<usize>, __purust_tls_mu_usize);\n\n" <>
  "pub struct TlsScratchVec<T: TlsScratchElem>(std::vec::Vec<T>);\n\n" <>
  "impl<T: TlsScratchElem> TlsScratchVec<T> {\n" <>
  "    #[inline(always)]\n" <>
  "    pub fn new() -> Self {\n" <>
  "        let mut v = T::tls_pool_pop();\n" <>
  "        v.clear();\n" <>
  "        Self(v)\n" <>
  "    }\n" <>
  "    #[inline(always)]\n" <>
  "    pub fn empty() -> Self {\n" <>
  "        Self(std::vec::Vec::new())\n" <>
  "    }\n" <>
  "    #[inline(always)]\n" <>
  "    pub fn replicate(len: usize, val: T) -> Self {\n" <>
  "        let mut v = T::tls_pool_pop();\n" <>
  "        v.clear();\n" <>
  "        v.resize(len, val);\n" <>
  "        if v.len() != len { unsafe { std::hint::unreachable_unchecked() }; }\n" <>
  "        Self(v)\n" <>
  "    }\n" <>
  "}\n\n" <>
  "impl<U: Copy> TlsScratchVec<std::mem::MaybeUninit<U>> where std::mem::MaybeUninit<U>: TlsScratchElem {\n" <>
  "    #[inline(always)]\n" <>
  "    pub fn uninit_len(len: usize) -> Self {\n" <>
  "        let mut v = <std::mem::MaybeUninit<U> as TlsScratchElem>::tls_pool_pop();\n" <>
  "        v.clear();\n" <>
  "        if v.capacity() < len { v.reserve(len); }\n" <>
  "        unsafe { v.set_len(len); }\n" <>
  "        Self(v)\n" <>
  "    }\n" <>
  "}\n\n" <>
  "impl<T: TlsScratchElem> std::ops::Deref for TlsScratchVec<T> {\n" <>
  "    type Target = std::vec::Vec<T>;\n" <>
  "    #[inline(always)]\n" <>
  "    fn deref(&self) -> &std::vec::Vec<T> { &self.0 }\n" <>
  "}\n\n" <>
  "impl<T: TlsScratchElem> std::ops::DerefMut for TlsScratchVec<T> {\n" <>
  "    #[inline(always)]\n" <>
  "    fn deref_mut(&mut self) -> &mut std::vec::Vec<T> { &mut self.0 }\n" <>
  "}\n\n" <>
  "impl<T: TlsScratchElem> Drop for TlsScratchVec<T> {\n" <>
  "    #[inline(always)]\n" <>
  "    fn drop(&mut self) {\n" <>
  "        let v = std::mem::take(&mut self.0);\n" <>
  "        if v.capacity() > 0 {\n" <>
  "            T::tls_pool_push(v);\n" <>
  "        }\n" <>
  "    }\n" <>
  "}\n\n" <>
  "pub struct SmallStack<T, const N: usize> {\n" <>
  "    buf: [std::mem::MaybeUninit<T>; N],\n" <>
  "    len: usize,\n" <>
  "    ov: std::vec::Vec<T>,\n" <>
  "}\n\n" <>
  "impl<T, const N: usize> SmallStack<T, N> {\n" <>
  "    #[inline(always)]\n" <>
  "    pub fn new() -> Self {\n" <>
  "        Self { buf: [const { std::mem::MaybeUninit::uninit() }; N], len: 0, ov: std::vec::Vec::new() }\n" <>
  "    }\n" <>
  "    #[cold]\n" <>
  "    #[inline(never)]\n" <>
  "    fn alloc_ov_slot(&mut self) -> *mut T {\n" <>
  "        let ov_len = self.ov.len();\n" <>
  "        if ov_len == self.ov.capacity() {\n" <>
  "            self.ov.reserve(1);\n" <>
  "        }\n" <>
  "        unsafe {\n" <>
  "            self.ov.set_len(ov_len + 1);\n" <>
  "            self.ov.as_mut_ptr().add(ov_len)\n" <>
  "        }\n" <>
  "    }\n" <>
  "    #[cold]\n" <>
  "    #[inline(never)]\n" <>
  "    fn pop_ov(&mut self) -> std::option::Option<T> {\n" <>
  "        self.ov.pop()\n" <>
  "    }\n" <>
  "    #[inline(always)]\n" <>
  "    pub fn push(&mut self, v: T) {\n" <>
  "        let len = self.len;\n" <>
  "        let dst = if len < N {\n" <>
  "            self.len = len + 1;\n" <>
  "            unsafe { self.buf.as_mut_ptr().add(len) as *mut T }\n" <>
  "        } else {\n" <>
  "            self.alloc_ov_slot()\n" <>
  "        };\n" <>
  "        unsafe { dst.write(v); }\n" <>
  "    }\n" <>
  "    #[inline(always)]\n" <>
  "    pub fn pop(&mut self) -> std::option::Option<T> {\n" <>
  "        let len = self.len;\n" <>
  "        if len == N && !self.ov.is_empty() {\n" <>
  "            return self.pop_ov();\n" <>
  "        }\n" <>
  "        if len > 0 {\n" <>
  "            let nlen = len - 1;\n" <>
  "            self.len = nlen;\n" <>
  "            return std::option::Option::Some(unsafe { self.buf.get_unchecked(nlen).assume_init_read() });\n" <>
  "        }\n" <>
  "        std::option::Option::None\n" <>
  "    }\n" <>
  "}\n\n" <>
  "impl<T, const N: usize> Drop for SmallStack<T, N> {\n" <>
  "    #[inline(always)]\n" <>
  "    fn drop(&mut self) {\n" <>
  "        if std::mem::needs_drop::<T>() {\n" <>
  "            while self.len > 0 {\n" <>
  "                self.len -= 1;\n" <>
  "                unsafe { self.buf.get_unchecked_mut(self.len).assume_init_drop(); }\n" <>
  "            }\n" <>
  "        }\n" <>
  "    }\n" <>
  "}\n\n" <>
  "pub struct FastDropVal {\n" <>
  "    init: bool,\n" <>
  "    val: std::mem::MaybeUninit<crate::Value>,\n" <>
  "}\n\n" <>
  "impl FastDropVal {\n" <>
  "    #[inline(always)]\n" <>
  "    pub fn empty() -> Self {\n" <>
  "        Self { init: false, val: std::mem::MaybeUninit::uninit() }\n" <>
  "    }\n" <>
  "    #[inline(always)]\n" <>
  "    pub fn set(&mut self, v: crate::Value) {\n" <>
  "        if self.init {\n" <>
  "            unsafe { self.val.assume_init_drop(); }\n" <>
  "        }\n" <>
  "        self.val.write(v);\n" <>
  "        self.init = true;\n" <>
  "    }\n" <>
  "    #[inline(always)]\n" <>
  "    pub fn as_ref(&self) -> &crate::Value {\n" <>
  "        debug_assert!(self.init);\n" <>
  "        unsafe { self.val.assume_init_ref() }\n" <>
  "    }\n" <>
  "    #[inline(always)]\n" <>
  "    pub fn take(&mut self) -> crate::Value {\n" <>
  "        debug_assert!(self.init);\n" <>
  "        self.init = false;\n" <>
  "        unsafe { self.val.assume_init_read() }\n" <>
  "    }\n" <>
  "    #[inline(always)]\n" <>
  "    pub fn clone_val(&self) -> crate::Value {\n" <>
  "        self.as_ref().clone()\n" <>
  "    }\n" <>
  "}\n\n" <>
  "impl Drop for FastDropVal {\n" <>
  "    #[inline(always)]\n" <>
  "    fn drop(&mut self) {\n" <>
  "        if self.init {\n" <>
  "            unsafe { self.val.assume_init_drop(); }\n" <>
  "        }\n" <>
  "    }\n" <>
  "}\n\n" <>
  "pub struct SplitTagStack {\n" <>
  "    tags: SmallStack<u8, 256>,\n" <>
  "    ints: SmallStack<i64, 256>,\n" <>
  "    vals: SmallStack<crate::Value, 64>,\n" <>
  "}\n\n" <>
  "impl SplitTagStack {\n" <>
  "    #[inline(always)]\n" <>
  "    pub fn new() -> Self {\n" <>
  "        Self { tags: SmallStack::new(), ints: SmallStack::new(), vals: SmallStack::new() }\n" <>
  "    }\n" <>
  "    #[inline(always)]\n" <>
  "    pub fn push_int(&mut self, tag: u8, v: i64) {\n" <>
  "        self.tags.push(tag | 0x80);\n" <>
  "        self.ints.push(v);\n" <>
  "    }\n" <>
  "    #[inline(always)]\n" <>
  "    pub fn push_unit(&mut self, tag: u8) {\n" <>
  "        self.tags.push(tag | 0x40);\n" <>
  "    }\n" <>
  "    #[inline(always)]\n" <>
  "    pub fn push_val(&mut self, tag: u8, v: crate::Value) {\n" <>
  "        self.tags.push(tag);\n" <>
  "        self.vals.push(v);\n" <>
  "    }\n" <>
  "    #[inline(always)]\n" <>
  "    pub fn pop(&mut self, out_val: &mut FastDropVal) -> std::option::Option<(u8, i64)> {\n" <>
  "        let packed = self.tags.pop()?;\n" <>
  "        if (packed & 0x80) != 0 {\n" <>
  "            let i = unsafe { self.ints.pop().unwrap_unchecked() };\n" <>
  "            std::option::Option::Some((packed & 0x7F, i))\n" <>
  "        } else if (packed & 0x40) != 0 {\n" <>
  "            std::option::Option::Some((packed & 0x3F, 0_i64))\n" <>
  "        } else {\n" <>
  "            let v = unsafe { self.vals.pop().unwrap_unchecked() };\n" <>
  "            out_val.set(v);\n" <>
  "            std::option::Option::Some((packed, 0_i64))\n" <>
  "        }\n" <>
  "    }\n" <>
  "}\n\n"
