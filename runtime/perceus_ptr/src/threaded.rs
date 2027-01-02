use std::alloc::{alloc, dealloc, Layout};
#[cfg(loom)]
use std::mem::ManuallyDrop;
use std::mem::MaybeUninit;
use std::ops::{Deref, DerefMut};
use std::ptr::NonNull;

#[cfg(not(loom))]
mod sync {
    pub(crate) use std::cell::UnsafeCell;
    pub(crate) use std::sync::atomic::{fence, AtomicBool, AtomicU32, AtomicU64, AtomicUsize, Ordering};
    pub(crate) use std::sync::{Condvar, Mutex, OnceLock};
    pub(crate) use std::thread::{self, ThreadId};
}

#[cfg(loom)]
mod sync {
    pub(crate) use loom::cell::UnsafeCell;
    pub(crate) use loom::sync::atomic::{fence, AtomicBool, AtomicU32, Ordering};
    pub(crate) use loom::sync::{Condvar, Mutex};
    pub(crate) use loom::thread::{self, ThreadId};
}

use self::sync::{fence, AtomicBool, AtomicU32, Condvar, Mutex, Ordering, ThreadId, UnsafeCell, thread};
#[cfg(not(loom))]
use self::sync::{AtomicU64, AtomicUsize, OnceLock};

/// Lightweight thread-safe interior-mutable lock matching the single-threaded
/// `RefCell` API without `pthread_mutex_t` allocation or syscall overhead.
/// `STArray` and `STRef` are thread-local by rank-2 typing, so locks are almost
/// always uncontended; shared `Effect.Ref` / `SharedRecord` accesses remain
/// 100% synchronized via TTAS acquire/release with spin+yield fallback.
pub struct CellLock<T> {
    locked: AtomicBool,
    value: UnsafeCell<T>,
}

unsafe impl<T: Send> Send for CellLock<T> {}
unsafe impl<T: Send> Sync for CellLock<T> {}

pub struct CellLockGuard<'a, T> {
    lock: &'a CellLock<T>,
    #[cfg(loom)]
    ptr: ManuallyDrop<loom::cell::MutPtr<T>>,
}

impl<T> Deref for CellLockGuard<'_, T> {
    type Target = T;
    #[inline(always)]
    fn deref(&self) -> &T {
        #[cfg(not(loom))]
        {
            unsafe { &*self.lock.value.get() }
        }
        #[cfg(loom)]
        {
            unsafe { (&*self.ptr).deref() }
        }
    }
}

impl<T> DerefMut for CellLockGuard<'_, T> {
    #[inline(always)]
    fn deref_mut(&mut self) -> &mut T {
        #[cfg(not(loom))]
        {
            unsafe { &mut *self.lock.value.get() }
        }
        #[cfg(loom)]
        {
            unsafe { (&*self.ptr).deref() }
        }
    }
}

impl<T> Drop for CellLockGuard<'_, T> {
    #[inline(always)]
    fn drop(&mut self) {
        #[cfg(loom)]
        unsafe {
            ManuallyDrop::drop(&mut self.ptr);
        }
        self.lock.locked.store(false, Ordering::Release);
    }
}

impl<T> CellLock<T> {
    #[cfg(not(loom))]
    #[inline(always)]
    pub const fn new(value: T) -> Self {
        Self {
            locked: AtomicBool::new(false),
            value: UnsafeCell::new(value),
        }
    }

    #[cfg(loom)]
    #[inline(always)]
    pub fn new(value: T) -> Self {
        Self {
            locked: AtomicBool::new(false),
            value: UnsafeCell::new(value),
        }
    }

    #[cold]
    #[inline(never)]
    fn lock_contended(&self) {
        #[cfg(not(loom))]
        let mut spins = 0u32;
        loop {
            while self.locked.load(Ordering::Relaxed) {
                #[cfg(not(loom))]
                {
                    if spins < 32 {
                        std::hint::spin_loop();
                        spins += 1;
                    } else {
                        thread::yield_now();
                    }
                }
                #[cfg(loom)]
                {
                    thread::yield_now();
                }
            }
            if self
                .locked
                .compare_exchange_weak(false, true, Ordering::Acquire, Ordering::Relaxed)
                .is_ok()
            {
                return;
            }
        }
    }

    #[inline(always)]
    pub fn lock(&self) -> CellLockGuard<'_, T> {
        if self
            .locked
            .compare_exchange_weak(false, true, Ordering::Acquire, Ordering::Relaxed)
            .is_err()
        {
            self.lock_contended();
        }
        #[cfg(not(loom))]
        {
            CellLockGuard { lock: self }
        }
        #[cfg(loom)]
        {
            let ptr = ManuallyDrop::new(self.value.get_mut());
            CellLockGuard { lock: self, ptr }
        }
    }
}

/// Interior-mutable cell dedicated to `ST` state (`STArray`, `STRef`).
///
/// In single-threaded mode (`local.rs`), `STCell<T>` uses a zero-overhead `UnsafeCell<T>`.
/// In `--threaded` mode, PureScript's `Control.Monad.ST.Global.toEffect` allows an
/// `STArray Global` or `STRef Global` to be created on one `Aff` worker thread and mutated
/// from another (e.g. stream event callbacks), so `STCell<T>` aliases the lightweight
/// lock-free-fast-path `CellLock<T>` for 100% sound `Send + Sync` thread safety.
/// Pure rank-2 `ST.run` arrays are unboxed directly into stack `Vec<T>` / `&mut Vec<T>`
/// by `LocalSTArrayOpt` and `STWorkerAnalysis`, bypassing `STCell` altogether.
pub type STCell<T> = CellLock<T>;

pub type STCellGuard<'a, T> = CellLockGuard<'a, T>;

enum ThreadedLazyState<F> {
    Pending(F),
    Evaluating(ThreadId),
    Ready,
}

/// Thread-safe lazy memoization cell matching the single-threaded `LazyCell` API.
/// Once initialized, reads take a lock-free `Acquire` fast path without holding
/// the internal mutex across `T::clone()`, preventing deadlocks on reentrant `force()`.
pub struct LazyCell<F, T> {
    ready: AtomicBool,
    value: UnsafeCell<MaybeUninit<T>>,
    state: Mutex<ThreadedLazyState<F>>,
    changed: Condvar,
}

unsafe impl<F: Send, T: Send> Send for LazyCell<F, T> {}
unsafe impl<F: Send, T: Send + Sync> Sync for LazyCell<F, T> {}

impl<F, T> LazyCell<F, T> {
    #[inline]
    pub fn new(init: F) -> Self {
        Self {
            ready: AtomicBool::new(false),
            value: UnsafeCell::new(MaybeUninit::uninit()),
            state: Mutex::new(ThreadedLazyState::Pending(init)),
            changed: Condvar::new(),
        }
    }

    #[inline(always)]
    unsafe fn write_ready(&self, memo: T) {
        #[cfg(not(loom))]
        unsafe {
            (*self.value.get()).write(memo);
        }
        #[cfg(loom)]
        {
            self.value.with_mut(|ptr| unsafe {
                (*ptr).write(memo);
            });
        }
    }

    #[inline(always)]
    unsafe fn clone_ready(&self) -> T
    where
        T: Clone,
    {
        #[cfg(not(loom))]
        unsafe {
            (*self.value.get()).assume_init_ref().clone()
        }
        #[cfg(loom)]
        {
            self.value.with(|ptr| unsafe {
                (*ptr).assume_init_ref().clone()
            })
        }
    }

    pub fn force(&self, eval: impl FnOnce(&F) -> T) -> T
    where
        T: Clone,
    {
        if self.ready.load(Ordering::Acquire) {
            return unsafe { self.clone_ready() };
        }
        let owner = thread::current().id();
        let mut state = self
            .state
            .lock()
            .unwrap_or_else(|poisoned| poisoned.into_inner());
        loop {
            match &*state {
                ThreadedLazyState::Ready => {
                    drop(state);
                    return unsafe { self.clone_ready() };
                }
                ThreadedLazyState::Evaluating(evaluator) if *evaluator == owner => {
                    drop(state);
                    panic!("Data.Lazy.force: reentrant evaluation");
                }
                ThreadedLazyState::Evaluating(_) => {
                    state = self
                        .changed
                        .wait(state)
                        .unwrap_or_else(|poisoned| poisoned.into_inner());
                }
                ThreadedLazyState::Pending(_) => {
                    let ThreadedLazyState::Pending(callback) =
                        std::mem::replace(&mut *state, ThreadedLazyState::Evaluating(owner))
                    else {
                        unreachable!()
                    };
                    drop(state);
                    struct Restore<'a, F, T>(&'a LazyCell<F, T>, Option<F>);
                    impl<F, T> Drop for Restore<'_, F, T> {
                        fn drop(&mut self) {
                            if let Some(cb) = self.1.take() {
                                *self
                                    .0
                                    .state
                                    .lock()
                                    .unwrap_or_else(|poisoned| poisoned.into_inner()) =
                                    ThreadedLazyState::Pending(cb);
                                self.0.changed.notify_all();
                            }
                        }
                    }
                    let mut guard = Restore(self, Some(callback));
                    let value = {
                        let _pause = PauseArenaGuard::new();
                        eval(guard.1.as_ref().unwrap())
                    };
                    let memo = value.clone();
                    let cb = {
                        let mut st = self
                            .state
                            .lock()
                            .unwrap_or_else(|poisoned| poisoned.into_inner());
                        unsafe {
                            self.write_ready(memo);
                        }
                        self.ready.store(true, Ordering::Release);
                        *st = ThreadedLazyState::Ready;
                        guard.1.take()
                    };
                    self.changed.notify_all();
                    drop(cb);
                    return value;
                }
            }
        }
    }

    #[inline]
    #[allow(unused_mut)]
    fn into_value_with(mut self, eval: impl FnOnce(F) -> T) -> T {
        #[cfg(not(loom))]
        let is_ready = *self.ready.get_mut();
        #[cfg(loom)]
        let is_ready = self.ready.load(Ordering::Acquire);

        if is_ready {
            #[cfg(not(loom))]
            {
                *self.ready.get_mut() = false;
                return unsafe { self.value.get_mut().assume_init_read() };
            }
            #[cfg(loom)]
            {
                self.ready.store(false, Ordering::Relaxed);
                return self.value.with_mut(|ptr| unsafe { (*ptr).assume_init_read() });
            }
        }

        #[cfg(not(loom))]
        let state = std::mem::replace(
            self.state.get_mut().unwrap_or_else(|p| p.into_inner()),
            ThreadedLazyState::Ready,
        );
        #[cfg(loom)]
        let state = {
            let mut st = self
                .state
                .lock()
                .unwrap_or_else(|p| p.into_inner());
            std::mem::replace(&mut *st, ThreadedLazyState::Ready)
        };
        match state {
            ThreadedLazyState::Pending(f) => eval(f),
            ThreadedLazyState::Ready => unreachable!(),
            ThreadedLazyState::Evaluating(_) => {
                panic!("Data.Lazy.force: reentrant evaluation");
            }
        }
    }
}

impl<F, T> Drop for LazyCell<F, T> {
    #[inline]
    fn drop(&mut self) {
        #[cfg(not(loom))]
        let is_ready = *self.ready.get_mut();
        #[cfg(loom)]
        let is_ready = self.ready.load(Ordering::Acquire);

        if is_ready {
            #[cfg(not(loom))]
            unsafe {
                self.value.get_mut().assume_init_drop();
            }
            #[cfg(loom)]
            {
                self.value.with_mut(|ptr| unsafe {
                    (*ptr).assume_init_drop();
                });
            }
        }
    }
}

/// Thread-safe lazy thunk matching the single-threaded `LazyThunk` API.
pub struct LazyThunk<T>(LazyCell<Box<dyn Fn() -> T + Send + Sync>, T>);

impl<T> LazyThunk<T> {
    #[inline]
    pub fn new<F: Fn() -> T + Send + Sync + 'static>(f: F) -> Self {
        Self(LazyCell::new(Box::new(f)))
    }

    #[inline]
    pub fn force(&self) -> T
    where
        T: Clone,
    {
        self.0.force(|f| f())
    }

    #[inline]
    pub fn into_value(self) -> T {
        self.0.into_value_with(|f| f())
    }
}

#[repr(C)]
struct PerceusBox<T> {
    count: AtomicU32,
    data: T,
}

/// Bit 30 marks an allocation that has been cloned at least once (potentially shared
/// across threads). Fresh `PerceusPtr::new` allocations start with `count == 1`
/// (bit 30 clear), proving single-owner exclusivity until first clone.
///
/// Layout of shared counts (`0x4000_0000 .. 0x7FFF_FFFF`):
/// - Bit 30:      `SHARED_BIT`
/// - Bits 25..29: 5-bit cross-thread handoff counter (`0..31`)
/// - Bits 20..24: 5-bit owner thread stack-region tag (`0..31`, 16 MiB aligned)
/// - Bits  0..19: live reference count (`1..1_048_575`)
const SHARED_BIT: u32 = 0x4000_0000;
/// Counts at or above this threshold (bit 31 set) are permanently immortal
/// (never decremented or freed), allowing a single sign-bit branch (`tbnz #31`).
const STICKY_THRESHOLD: u32 = 0x8000_0000;
/// Midpoint inside `[STICKY_THRESHOLD, u32::MAX]` giving >1B margin against racing inc/dec.
const STICKY_SENTINEL: u32 = 0xC000_0000;
const REF_MASK: u32 = 0x000F_FFFF;
const OVERFLOW_GUARD_BIT: u32 = 0x0008_0000;
#[cfg(not(loom))]
const TID_MASK: u32 = 0x01F0_0000;
#[cfg(not(loom))]
const HITS_SHIFT: u32 = 25;
#[cfg(not(loom))]
const HITS_MASK: u32 = 0x3E00_0000;
/// Number of cross-thread owner switches accumulated before the next handoff
/// qualifies for process-sticky immortal promotion (`CROSS_STICKY_HITS + 1`
/// distinct cross-thread handoffs). High enough to keep transient multi-stage
/// pipeline objects reclaimable while still freezing genuinely contended
/// read-shared globals within a few hundred nanoseconds.
#[cfg(not(loom))]
const CROSS_STICKY_HITS: u32 = 8;
/// Default global cap on dynamic process-sticky promotions per `enter_process()`
/// epoch, preventing multi-threaded batch binaries from pinning unbounded heap
/// subgraphs when transient data crosses many worker threads.
#[cfg(not(loom))]
const CROSS_STICKY_DEFAULT_MAX_PROMOTIONS: usize = 262_144;
#[cfg(not(loom))]
const CROSS_STICKY_HARD_CEILING_PROMOTIONS: usize = 1_048_576;

#[cfg(not(loom))]
static PROCESS_STICKY: AtomicBool = AtomicBool::new(false);
#[cfg(not(loom))]
static STICKY_PROMOTIONS: AtomicUsize = AtomicUsize::new(0);

#[cfg(not(loom))]
#[inline]
fn parse_sticky_max_promotions(val: Option<&str>) -> usize {
    val.and_then(|v| v.parse::<usize>().ok())
        .map(|n| n.min(CROSS_STICKY_HARD_CEILING_PROMOTIONS))
        .unwrap_or(CROSS_STICKY_DEFAULT_MAX_PROMOTIONS)
}

#[cfg(not(loom))]
#[inline]
fn sticky_max_promotions() -> usize {
    static MAX_PROMOTIONS: OnceLock<usize> = OnceLock::new();
    *MAX_PROMOTIONS.get_or_init(|| {
        let raw = std::env::var("PURUST_STICKY_MAX_PROMOTIONS").ok();
        parse_sticky_max_promotions(raw.as_deref())
    })
}

/// Returns `true` while process-sticky cross-thread promotion is active inside a
/// `PhaseArena::enter_process()` scope (batch CLI execution, disabled in daemon mode,
/// when `PURUST_PHASE_ARENA=0`, when `PURUST_STICKY_MAX_PROMOTIONS=0`, or once the
/// global promotion cap has been reached).
#[inline(always)]
pub fn is_process_sticky() -> bool {
    #[cfg(not(loom))]
    {
        PROCESS_STICKY.load(Ordering::Relaxed)
    }
    #[cfg(loom)]
    {
        false
    }
}

#[cfg(not(loom))]
#[inline(always)]
fn stack_tid_bits() -> u32 {
    #[cfg(any(miri, loom))]
    {
        #[cfg(not(loom))]
        {
            static NEXT_MIRI_TID: AtomicU32 = AtomicU32::new(1);
            thread_local! {
                static MIRI_TID: u32 = ((NEXT_MIRI_TID.fetch_add(1, Ordering::Relaxed) & 0x1F) << 20) & TID_MASK;
            }
            return MIRI_TID.try_with(|t| *t).unwrap_or(0);
        }
        #[cfg(loom)]
        {
            return 0;
        }
    }
    #[cfg(all(not(miri), not(loom), target_arch = "aarch64", target_os = "macos"))]
    {
        // TPIDRRO_EL0 holds macOS's per-thread TSD base pointer: 1-cycle register
        // read, invariant across arbitrary stack depth (never false-triggers cross-
        // thread sticky promotion when a deep recursion crosses a 16 MiB boundary).
        // Fibonacci-hash above the 16 KiB page offset so power-of-two thread strides
        // cannot alias onto the same 5-bit tag.
        let tp: usize;
        unsafe {
            core::arch::asm!("mrs {}, tpidrro_el0", out(reg) tp, options(nomem, nostack, preserves_flags));
        }
        (((tp >> 14) as u32).wrapping_mul(0x9E37_79B1_u32) >> 7) & TID_MASK
    }
    #[cfg(all(not(miri), not(loom), target_arch = "aarch64", target_os = "linux"))]
    {
        // TPIDR_EL0 holds glibc/musl's per-thread TCB pointer (top of thread stack).
        // Fibonacci-hash above the 4 KiB page offset so power-of-two stack sizes
        // (such as 16 MiB) never collide modulo 32 * 4 KiB = 128 KiB.
        let tp: usize;
        unsafe {
            core::arch::asm!("mrs {}, tpidr_el0", out(reg) tp, options(nomem, nostack, preserves_flags));
        }
        (((tp >> 14) as u32).wrapping_mul(0x9E37_79B1_u32) >> 7) & TID_MASK
    }
    #[cfg(all(not(miri), not(loom), target_arch = "x86_64", target_os = "linux"))]
    {
        // fs:[0] holds the ELF TLS Thread Pointer (TCB self-pointer on glibc and musl):
        // 1-cycle segment load, invariant across arbitrary stack depth.
        // Fibonacci-hash above the 16 KiB offset so power-of-two stack strides
        // never collide onto the same 5-bit tag.
        let tp: usize;
        unsafe {
            core::arch::asm!("mov {}, qword ptr fs:[0]", out(reg) tp, options(readonly, nostack, preserves_flags));
        }
        (((tp >> 14) as u32).wrapping_mul(0x9E37_79B1_u32) >> 7) & TID_MASK
    }
    #[cfg(all(
        not(miri),
        not(loom),
        not(all(target_arch = "aarch64", any(target_os = "macos", target_os = "linux"))),
        not(all(target_arch = "x86_64", target_os = "linux")),
    ))]
    {
        static NEXT_FALLBACK_TID: AtomicU32 = AtomicU32::new(1);
        thread_local! {
            static FALLBACK_TID: u32 = ((NEXT_FALLBACK_TID.fetch_add(1, Ordering::Relaxed) & 0x1F) << 20) & TID_MASK;
        }
        FALLBACK_TID.try_with(|t| *t).unwrap_or(0)
    }
}

// --- Reclaimable scoped phase arena (lock-free thread-local bump slabs) ---

#[cfg(not(loom))]
const ARENA_SLAB_SIZE: usize = 256 * 1024;
#[cfg(not(loom))]
const ARENA_SLAB_ALIGN: usize = 16;
#[cfg(not(loom))]
const ARENA_MAX_ALLOC_SIZE: usize = 16 * 1024;
#[cfg(not(loom))]
const ARENA_DROP_CHUNK_CAP: usize = 2048;
#[cfg(not(loom))]
const ARENA_DEFAULT_MAX_MB: usize = 8;
#[cfg(not(loom))]
const ARENA_PROCESS_DEFAULT_MAX_MB: usize = 128;
#[cfg(not(loom))]
const ARENA_HARD_CEILING_MB: usize = 1024;

#[cfg(not(loom))]
#[inline]
fn arena_max_total_bytes(no_drop: bool) -> usize {
    static ENV_OVERRIDE_BYTES: OnceLock<Option<usize>> = OnceLock::new();
    if let Some(bytes) = *ENV_OVERRIDE_BYTES.get_or_init(|| {
        std::env::var("PURUST_PHASE_ARENA_MAX_MB")
            .ok()
            .and_then(|v| v.parse::<usize>().ok())
            .map(|mb| mb.clamp(1, ARENA_HARD_CEILING_MB) * 1024 * 1024)
    }) {
        return bytes;
    }
    let default_mb = if no_drop {
        ARENA_PROCESS_DEFAULT_MAX_MB
    } else {
        ARENA_DEFAULT_MAX_MB
    };
    default_mb * 1024 * 1024
}

#[cfg(not(loom))]
#[derive(Copy, Clone)]
struct ArenaDropEntry {
    ptr: *mut u8,
    drop_fn: unsafe fn(*mut u8),
}
#[cfg(not(loom))]
unsafe impl Send for ArenaDropEntry {}

#[cfg(not(loom))]
struct ArenaSlab {
    ptr: *mut u8,
    layout: Layout,
}
#[cfg(not(loom))]
unsafe impl Send for ArenaSlab {}

#[cfg(not(loom))]
struct ArenaDropChunk {
    ptr: *mut ArenaDropEntry,
    cap: usize,
    len: *mut AtomicUsize,
}
#[cfg(not(loom))]
unsafe impl Send for ArenaDropChunk {}

#[cfg(not(loom))]
#[inline]
fn arena_disabled() -> bool {
    static DISABLED: OnceLock<bool> = OnceLock::new();
    *DISABLED.get_or_init(|| {
        std::env::var_os("PURUST_PHASE_ARENA")
            .as_deref()
            .and_then(|v| v.to_str())
            == Some("0")
    })
}

#[cfg(not(loom))]
const ARENA_FREE_POOL_MAX_SLABS: usize = 256; // 64 MiB hot recycled slab pool for scoped/daemon phases
#[cfg(not(loom))]
const TASK_ARENA_RETAIN_SLABS: usize = 16; // 4 MiB hot L2/L3-warm slab retention per worker thread
#[cfg(not(loom))]
const TASK_ARENA_MAX_SLABS: usize = 256; // 64 MiB per-task safety cap
#[cfg(not(loom))]
const GLOBAL_EPOCH_SHIFT: u32 = 32;
#[cfg(not(loom))]
const TASK_COUNT_MASK: u64 = 0xFFFF_FFFF;

#[cfg(not(loom))]
struct ArenaRegistry {
    epoch: u64,
    slabs: Vec<ArenaSlab>,
    drop_chunks: Vec<ArenaDropChunk>,
    free_slabs: Vec<ArenaSlab>,
    pinned_slabs: Vec<ArenaSlab>,
}

#[cfg(not(loom))]
impl ArenaRegistry {
    const fn new() -> Self {
        Self {
            epoch: 0,
            slabs: Vec::new(),
            drop_chunks: Vec::new(),
            free_slabs: Vec::new(),
            pinned_slabs: Vec::new(),
        }
    }
}

#[cfg(not(loom))]
static NEXT_ARENA_EPOCH: AtomicU64 = AtomicU64::new(1);
/// Encoded arena state (single 64-bit relaxed load in `PerceusPtr::new_arena`):
/// - High 32 bits (`state >> 32`): global `PhaseArena` `(epoch << 1) | no_drop`, or `0` when inactive.
/// - Low 32 bits (`state & TASK_COUNT_MASK`): count of threads currently inside `PhaseArena::task_scope()`.
#[cfg(not(loom))]
static ACTIVE_ARENA_STATE: AtomicU64 = AtomicU64::new(0);
#[cfg(not(loom))]
static ARENA_TOTAL_BYTES: AtomicUsize = AtomicUsize::new(0);
#[cfg(not(loom))]
static ARENA_REGISTRY: Mutex<ArenaRegistry> = Mutex::new(ArenaRegistry::new());

#[cfg(not(loom))]
struct TlsArena {
    epoch: u64,
    paused: u32,
    cur: *mut u8,
    end: *mut u8,
    saved_end: *mut u8,
    drop_ptr: *mut ArenaDropEntry,
    drop_idx: usize,
    drop_cap: usize,
    drop_len: *const AtomicUsize,
    task_depth: u32,
    task_slabs: Vec<ArenaSlab>,
    task_slab_idx: usize,
    task_cur: *mut u8,
    task_end: *mut u8,
    task_drops: Vec<ArenaDropEntry>,
}

#[cfg(not(loom))]
impl TlsArena {
    const fn new() -> Self {
        Self {
            epoch: 0,
            paused: 0,
            cur: std::ptr::null_mut(),
            end: std::ptr::null_mut(),
            saved_end: std::ptr::null_mut(),
            drop_ptr: std::ptr::null_mut(),
            drop_idx: 0,
            drop_cap: 0,
            drop_len: std::ptr::null(),
            task_depth: 0,
            task_slabs: Vec::new(),
            task_slab_idx: 0,
            task_cur: std::ptr::null_mut(),
            task_end: std::ptr::null_mut(),
            task_drops: Vec::new(),
        }
    }
}

#[cfg(not(loom))]
impl Drop for TlsArena {
    fn drop(&mut self) {
        for slab in self.task_slabs.drain(..) {
            unsafe {
                dealloc(slab.ptr, slab.layout);
            }
        }
    }
}

struct PauseArenaGuard;

impl PauseArenaGuard {
    #[inline(always)]
    fn new() -> Self {
        pause_phase_arena();
        Self
    }
}

impl Drop for PauseArenaGuard {
    #[inline(always)]
    fn drop(&mut self) {
        resume_phase_arena();
    }
}

#[cfg(not(loom))]
#[inline(always)]
fn set_global_arena_state(global_bits: u64) {
    let hi = global_bits << GLOBAL_EPOCH_SHIFT;
    #[allow(deprecated)]
    let _ = ACTIVE_ARENA_STATE.fetch_update(Ordering::Release, Ordering::Relaxed, |cur| {
        Some((cur & TASK_COUNT_MASK) | hi)
    });
}

#[cfg(not(loom))]
#[inline(always)]
fn clear_global_arena_state() {
    ACTIVE_ARENA_STATE.fetch_and(TASK_COUNT_MASK, Ordering::Release);
}

#[cfg(not(loom))]
#[inline(always)]
fn clear_global_arena_state_if_epoch(expected_epoch: u64) {
    #[allow(deprecated)]
    let _ = ACTIVE_ARENA_STATE.fetch_update(Ordering::Release, Ordering::Relaxed, |cur| {
        if ((cur >> GLOBAL_EPOCH_SHIFT) >> 1) == expected_epoch {
            Some(cur & TASK_COUNT_MASK)
        } else {
            None
        }
    });
}

#[cfg(not(loom))]
thread_local! {
    static TLS_ARENA: UnsafeCell<TlsArena> = const { UnsafeCell::new(TlsArena::new()) };
}

/// Temporarily pause phase-arena allocation on the current thread (nestable).
/// Used around permanent CAF / `OnceLock` initialization so static singletons
/// never reference reclaimable phase-arena slabs.
#[cfg(not(loom))]
#[inline]
pub fn pause_phase_arena() {
    let _ = TLS_ARENA.try_with(|cell| {
        let tls = unsafe { &mut *cell.get() };
        if tls.paused == 0 {
            tls.saved_end = tls.end;
            tls.end = std::ptr::null_mut();
        }
        tls.paused += 1;
    });
}

#[cfg(loom)]
#[inline]
pub fn pause_phase_arena() {}

/// Resume phase-arena allocation on the current thread after `pause_phase_arena`.
#[cfg(not(loom))]
#[inline]
pub fn resume_phase_arena() {
    let _ = TLS_ARENA.try_with(|cell| {
        let tls = unsafe { &mut *cell.get() };
        if tls.paused > 0 {
            tls.paused -= 1;
            if tls.paused == 0 {
                tls.end = tls.saved_end;
            }
        }
    });
}

#[cfg(loom)]
#[inline]
pub fn resume_phase_arena() {}

/// Scoped guard owning a reclaimable multi-threaded bump-slab phase arena.
///
/// While active, `PerceusPtr::new_arena` allocates immutable nodes from thread-local
/// 256 KiB slabs with `STICKY_SENTINEL` refcounts (zero `mi_malloc`, zero atomic RC
/// RMWs, zero recursive drops during execution). Dropping the guard after all worker
/// tasks have synchronized runs all registered payload destructors while slabs remain
/// mapped, then releases all slabs back to the global allocator.
#[cfg(not(loom))]
pub struct PhaseArenaGuard {
    epoch: u64,
    owns: bool,
    no_drop: bool,
}

/// Thread-local lock-free recycled slab arena guard for independent worker tasks.
///
/// While active on the current thread (and unpaused), `PerceusPtr::new_arena` bump-allocates
/// from thread-private 256 KiB slabs with zero mutexes, zero global cap contention, and zero
/// atomic RC RMWs. Dropping the guard runs all recorded payload destructors while slabs stay
/// mapped, then rewinds the slab cursor in O(1) so subsequent tasks reuse hot L2/L3 slabs
/// with zero OS page faults.
#[cfg(not(loom))]
pub struct TaskArenaGuard {
    owns: bool,
}

#[cfg(not(loom))]
pub struct PhaseArena;

#[cfg(not(loom))]
impl PhaseArena {
    fn enter_inner(no_drop: bool) -> PhaseArenaGuard {
        if arena_disabled() {
            return PhaseArenaGuard {
                epoch: 0,
                owns: false,
                no_drop: false,
            };
        }
        let mut reg = ARENA_REGISTRY.lock().unwrap_or_else(|p| p.into_inner());
        if reg.epoch != 0 {
            return PhaseArenaGuard {
                epoch: 0,
                owns: false,
                no_drop: false,
            };
        }
        let epoch = NEXT_ARENA_EPOCH.fetch_add(1, Ordering::Relaxed);
        reg.epoch = epoch;
        ARENA_TOTAL_BYTES.store(0, Ordering::Relaxed);
        let state = (epoch << 1) | u64::from(no_drop);
        set_global_arena_state(state);
        if no_drop {
            STICKY_PROMOTIONS.store(0, Ordering::Relaxed);
            PROCESS_STICKY.store(sticky_max_promotions() > 0, Ordering::Relaxed);
        }
        PhaseArenaGuard {
            epoch,
            owns: true,
            no_drop,
        }
    }

    /// Enter a reclaimable phase arena scope unless disabled via `PURUST_PHASE_ARENA=0`
    /// or already nested inside an outer active phase arena.
    pub fn enter() -> PhaseArenaGuard {
        Self::enter_inner(false)
    }

    /// Enter a process-lifetime phase arena (batch CLI `main()`): skips recording
    /// per-node `ArenaDropEntry` descriptors and skips user-space teardown right
    /// before `exit(0)` so the OS reclaims all pages in <1 ms.
    pub fn enter_process() -> PhaseArenaGuard {
        Self::enter_inner(true)
    }

    /// Enter a thread-local lock-free recycled slab arena for a bounded task whose
    /// result contains no escaping `PerceusPtr` arena pointers. Re-entrant calls on
    /// the same thread are an O(1) no-op guard with zero global atomic writes.
    #[inline]
    pub fn task_scope() -> TaskArenaGuard {
        if arena_disabled() {
            return TaskArenaGuard { owns: false };
        }
        let owns = TLS_ARENA
            .try_with(|cell| {
                let tls = unsafe { &mut *cell.get() };
                if tls.task_depth > 0 || tls.paused > 0 {
                    false
                } else {
                    tls.task_depth = 1;
                    tls.task_slab_idx = 0;
                    if let Some(first) = tls.task_slabs.first() {
                        tls.task_cur = first.ptr;
                        tls.task_end = unsafe { first.ptr.add(ARENA_SLAB_SIZE) };
                    } else {
                        tls.task_cur = std::ptr::null_mut();
                        tls.task_end = std::ptr::null_mut();
                    }
                    true
                }
            })
            .unwrap_or(false);
        if owns {
            ACTIVE_ARENA_STATE.fetch_add(1, Ordering::Relaxed);
        }
        TaskArenaGuard { owns }
    }

    /// Enter a thread-local recycled task arena only when a process-lifetime `no_drop`
    /// arena is not currently active (e.g., daemon mode, standalone calls, or once the
    /// global 256 MiB process-arena cap has been reached).
    #[inline]
    pub fn task_scope_if_reclaimable() -> TaskArenaGuard {
        let global_state = ACTIVE_ARENA_STATE.load(Ordering::Relaxed) >> GLOBAL_EPOCH_SHIFT;
        if global_state != 0 && (global_state & 1) != 0 {
            return TaskArenaGuard { owns: false };
        }
        Self::task_scope()
    }

    /// Deactivate an active process-lifetime arena (used by long-lived daemon mode
    /// right after CLI dispatch) so subsequent allocations use reclaimable `PerceusPtr`
    /// or scoped `PhaseArena::enter()` without pinning memory across requests.
    /// Any slabs already allocated during startup remain safely pinned for process lifetime.
    pub fn exit_process() {
        PROCESS_STICKY.store(false, Ordering::Relaxed);
        let state = ACTIVE_ARENA_STATE.load(Ordering::Acquire) >> GLOBAL_EPOCH_SHIFT;
        if state == 0 || (state & 1) == 0 {
            return;
        }
        let epoch = state >> 1;
        let mut reg = ARENA_REGISTRY.lock().unwrap_or_else(|p| p.into_inner());
        if reg.epoch != epoch {
            return;
        }
        clear_global_arena_state();
        reg.epoch = 0;
        let startup_slabs = std::mem::take(&mut reg.slabs);
        reg.pinned_slabs.extend(startup_slabs);
        ARENA_TOTAL_BYTES.store(0, Ordering::Relaxed);
    }
}

#[cfg(not(loom))]
impl Drop for TaskArenaGuard {
    fn drop(&mut self) {
        if !self.owns {
            return;
        }
        ACTIVE_ARENA_STATE.fetch_sub(1, Ordering::Release);
        let mut drops = TLS_ARENA
            .try_with(|cell| {
                let tls = unsafe { &mut *cell.get() };
                tls.task_depth = 0;
                if tls.task_drops.is_empty() {
                    Vec::new()
                } else {
                    std::mem::take(&mut tls.task_drops)
                }
            })
            .unwrap_or_default();
        if !drops.is_empty() {
            // Run payload destructors in reverse order while every task slab remains mapped
            // and without holding a TLS borrow across arbitrary Drop impls.
            let _pause = PauseArenaGuard::new();
            for entry in drops.iter().rev() {
                unsafe { (entry.drop_fn)(entry.ptr) };
            }
            drops.clear();
            if drops.capacity() > 65536 {
                drops.shrink_to(16384);
            }
        }
        let excess_slabs: Vec<ArenaSlab> = TLS_ARENA
            .try_with(|cell| {
                let tls = unsafe { &mut *cell.get() };
                if drops.capacity() > tls.task_drops.capacity() {
                    tls.task_drops = drops;
                }
                tls.task_slab_idx = 0;
                let excess = if tls.task_slabs.len() > TASK_ARENA_RETAIN_SLABS {
                    tls.task_slabs.split_off(TASK_ARENA_RETAIN_SLABS)
                } else {
                    Vec::new()
                };
                if let Some(first) = tls.task_slabs.first() {
                    tls.task_cur = first.ptr;
                    tls.task_end = unsafe { first.ptr.add(ARENA_SLAB_SIZE) };
                } else {
                    tls.task_cur = std::ptr::null_mut();
                    tls.task_end = std::ptr::null_mut();
                }
                excess
            })
            .unwrap_or_default();
        for slab in excess_slabs {
            unsafe {
                dealloc(slab.ptr, slab.layout);
            }
        }
    }
}

#[cfg(not(loom))]
impl Drop for PhaseArenaGuard {
    fn drop(&mut self) {
        if !self.owns {
            return;
        }
        let epoch = self.epoch;
        if self.no_drop {
            PROCESS_STICKY.store(false, Ordering::Relaxed);
            let mut reg = ARENA_REGISTRY.lock().unwrap_or_else(|p| p.into_inner());
            if reg.epoch == epoch {
                clear_global_arena_state();
                reg.epoch = 0;
                let slabs = std::mem::take(&mut reg.slabs);
                reg.pinned_slabs.extend(slabs);
                ARENA_TOTAL_BYTES.store(0, Ordering::Relaxed);
            }
            return;
        }
        let (slabs, drop_chunks) = {
            let mut reg = ARENA_REGISTRY.lock().unwrap_or_else(|p| p.into_inner());
            if reg.epoch != epoch {
                return;
            }
            clear_global_arena_state();
            reg.epoch = 0;
            fence(Ordering::Acquire);
            (
                std::mem::take(&mut reg.slabs),
                std::mem::take(&mut reg.drop_chunks),
            )
        };
        ARENA_TOTAL_BYTES.store(0, Ordering::Relaxed);
        fence(Ordering::Acquire);
        struct ArenaDeallocGuard {
            slabs: Vec<ArenaSlab>,
            drop_chunks: Vec<ArenaDropChunk>,
        }
        impl Drop for ArenaDeallocGuard {
            fn drop(&mut self) {
                for chunk in self.drop_chunks.drain(..) {
                    unsafe {
                        drop(Box::from_raw(chunk.len));
                        let layout = Layout::array::<ArenaDropEntry>(chunk.cap).unwrap();
                        dealloc(chunk.ptr as *mut u8, layout);
                    }
                }
                // Recycle up to ARENA_FREE_POOL_MAX_SLABS hot slabs for subsequent scoped phases
                // (e.g. persistent daemon builds), freeing any excess back to the allocator.
                let mut to_free = Vec::new();
                {
                    let mut reg = ARENA_REGISTRY.lock().unwrap_or_else(|p| p.into_inner());
                    for slab in self.slabs.drain(..) {
                        if reg.free_slabs.len() < ARENA_FREE_POOL_MAX_SLABS {
                            reg.free_slabs.push(slab);
                        } else {
                            to_free.push(slab);
                        }
                    }
                }
                for slab in to_free {
                    unsafe {
                        dealloc(slab.ptr, slab.layout);
                    }
                }
            }
        }
        let guard = ArenaDeallocGuard { slabs, drop_chunks };
        let mut first_panic: Option<Box<dyn std::any::Any + Send>> = None;
        // Drop all non-POD payloads while every data slab remains mapped so nested
        // arena PerceusPtrs safely observe STICKY_SENTINEL and no-op.
        for chunk in guard.drop_chunks.iter().rev() {
            let mut rem = unsafe { (*chunk.len).load(Ordering::Acquire) };
            run_drop_chunk_slice(chunk.ptr, &mut rem, &mut first_panic);
        }
        drop(guard);
        if let Some(payload) = first_panic {
            std::panic::resume_unwind(payload);
        }
    }
}

#[cfg(not(loom))]
#[inline]
fn run_drop_chunk_slice(
    ptr: *mut ArenaDropEntry,
    remaining: &mut usize,
    first_panic: &mut Option<Box<dyn std::any::Any + Send>>,
) {
    while *remaining > 0 {
        let res = std::panic::catch_unwind(std::panic::AssertUnwindSafe(|| {
            while *remaining > 0 {
                *remaining -= 1;
                let entry = unsafe { *ptr.add(*remaining) };
                unsafe { (entry.drop_fn)(entry.ptr) };
            }
        }));
        if let Err(payload) = res {
            if first_panic.is_none() {
                *first_panic = Some(payload);
            }
        }
    }
}

#[cfg(not(loom))]
#[inline(always)]
unsafe fn bump_align_ptr(
    cur: *mut u8,
    end: *mut u8,
    align: usize,
    size: usize,
) -> Option<(*mut u8, *mut u8)> {
    if cur.is_null() || end.is_null() {
        return None;
    }
    let cur_addr = cur.addr();
    let end_addr = end.addr();
    let aligned_addr = cur_addr.checked_add(align - 1)? & !(align - 1);
    let pad = aligned_addr.checked_sub(cur_addr)?;
    let total = pad.checked_add(size)?;
    if total > end_addr.checked_sub(cur_addr)? {
        return None;
    }
    unsafe { Some((cur.add(pad), cur.add(total))) }
}

#[cfg(not(loom))]
unsafe fn drop_arena_payload<T>(ptr: *mut u8) {
    unsafe {
        std::ptr::drop_in_place(ptr as *mut T);
    }
}

#[cfg(not(loom))]
#[cold]
#[inline(never)]
fn arena_refill_slab(active: u64, no_drop: bool) -> Option<(*mut u8, *mut u8)> {
    let max_bytes = arena_max_total_bytes(no_drop);
    if ARENA_TOTAL_BYTES.load(Ordering::Relaxed) >= max_bytes {
        clear_global_arena_state_if_epoch(active);
        return None;
    }
    let prev = ARENA_TOTAL_BYTES.fetch_add(ARENA_SLAB_SIZE, Ordering::Relaxed);
    if prev >= max_bytes {
        ARENA_TOTAL_BYTES.fetch_sub(ARENA_SLAB_SIZE, Ordering::Relaxed);
        clear_global_arena_state_if_epoch(active);
        return None;
    }
    {
        let mut reg = ARENA_REGISTRY.lock().unwrap_or_else(|p| p.into_inner());
        if reg.epoch != active {
            return None;
        }
        if let Some(slab) = reg.free_slabs.pop() {
            let ptr = slab.ptr;
            reg.slabs.push(slab);
            let end = unsafe { ptr.add(ARENA_SLAB_SIZE) };
            return Some((ptr, end));
        }
    }
    let layout = Layout::from_size_align(ARENA_SLAB_SIZE, ARENA_SLAB_ALIGN).ok()?;
    let ptr = unsafe { alloc(layout) };
    if ptr.is_null() {
        ARENA_TOTAL_BYTES.fetch_sub(ARENA_SLAB_SIZE, Ordering::Relaxed);
        return None;
    }
    let mut reg = ARENA_REGISTRY.lock().unwrap_or_else(|p| p.into_inner());
    if reg.epoch != active {
        drop(reg);
        unsafe { dealloc(ptr, layout) };
        return None;
    }
    reg.slabs.push(ArenaSlab { ptr, layout });
    let end = unsafe { ptr.add(ARENA_SLAB_SIZE) };
    Some((ptr, end))
}

#[cfg(not(loom))]
#[cold]
#[inline(never)]
fn arena_refill_drop_chunk(active: u64) -> Option<(*mut ArenaDropEntry, usize, *const AtomicUsize)> {
    let layout = Layout::array::<ArenaDropEntry>(ARENA_DROP_CHUNK_CAP).ok()?;
    let bytes = layout.size();
    let max_bytes = arena_max_total_bytes(false);
    if ARENA_TOTAL_BYTES.load(Ordering::Relaxed) >= max_bytes {
        clear_global_arena_state_if_epoch(active);
        return None;
    }
    let prev = ARENA_TOTAL_BYTES.fetch_add(bytes, Ordering::Relaxed);
    if prev >= max_bytes {
        ARENA_TOTAL_BYTES.fetch_sub(bytes, Ordering::Relaxed);
        clear_global_arena_state_if_epoch(active);
        return None;
    }
    let ptr = unsafe { alloc(layout) as *mut ArenaDropEntry };
    if ptr.is_null() {
        ARENA_TOTAL_BYTES.fetch_sub(bytes, Ordering::Relaxed);
        return None;
    }
    let len_box = Box::into_raw(Box::new(AtomicUsize::new(0)));
    let mut reg = ARENA_REGISTRY.lock().unwrap_or_else(|p| p.into_inner());
    if reg.epoch != active {
        drop(reg);
        unsafe {
            drop(Box::from_raw(len_box));
            dealloc(ptr as *mut u8, layout);
        }
        return None;
    }
    reg.drop_chunks.push(ArenaDropChunk {
        ptr,
        cap: ARENA_DROP_CHUNK_CAP,
        len: len_box,
    });
    Some((ptr, ARENA_DROP_CHUNK_CAP, len_box as *const AtomicUsize))
}

#[cfg(not(loom))]
#[cold]
#[inline(never)]
fn arena_alloc_slow(active: u64, size: usize, align: usize, no_drop: bool, needs_drop: bool) -> Option<(*mut u8, Option<(*mut ArenaDropEntry, usize, *const AtomicUsize)>)> {
    let paused = TLS_ARENA
        .try_with(|cell| unsafe { (*cell.get()).paused })
        .unwrap_or(1);
    if paused > 0 {
        return None;
    }
    let (epoch_matches, need_slab, need_drop) = TLS_ARENA
        .try_with(|cell| {
            let tls = unsafe { &*cell.get() };
            if tls.epoch != active {
                (false, true, needs_drop)
            } else {
                let need_slab = unsafe { bump_align_ptr(tls.cur, tls.end, align, size) }.is_none();
                (true, need_slab, needs_drop && tls.drop_idx >= tls.drop_cap)
            }
        })
        .ok()?;

    let new_slab = if need_slab {
        Some(arena_refill_slab(active, no_drop)?)
    } else {
        None
    };
    let new_drop = if need_drop {
        Some(arena_refill_drop_chunk(active)?)
    } else {
        None
    };

    TLS_ARENA
        .try_with(|cell| {
            let tls = unsafe { &mut *cell.get() };
            if !epoch_matches {
                tls.epoch = active;
                tls.cur = std::ptr::null_mut();
                tls.end = std::ptr::null_mut();
                tls.saved_end = std::ptr::null_mut();
                tls.drop_ptr = std::ptr::null_mut();
                tls.drop_idx = 0;
                tls.drop_cap = 0;
                tls.drop_len = std::ptr::null();
            }
            if let Some((cur, end)) = new_slab {
                tls.cur = cur;
                tls.end = end;
            }
            if let Some((dp, cap, dlen)) = new_drop {
                tls.drop_ptr = dp;
                tls.drop_idx = 0;
                tls.drop_cap = cap;
                tls.drop_len = dlen;
            }
            if tls.paused > 0 {
                return None;
            }
            if needs_drop && tls.drop_idx >= tls.drop_cap {
                return None;
            }
            let (aligned_ptr, next_cur) = unsafe { bump_align_ptr(tls.cur, tls.end, align, size) }?;
            tls.cur = next_cur;
            let drop_slot = if needs_drop {
                let idx = tls.drop_idx;
                tls.drop_idx = idx + 1;
                Some((tls.drop_ptr, idx, tls.drop_len))
            } else {
                None
            };
            Some((aligned_ptr, drop_slot))
        })
        .ok()
        .flatten()
}

/// Threaded `PerceusPtr<T>` uses a `#[repr(C)]` leading `AtomicU32` refcount header.
pub const INLINE_PERCEUS_U32: bool = true;

/// Header values at or above this threshold are permanently immortal.
pub const STICKY_HEADER_THRESHOLD: u32 = STICKY_THRESHOLD;

/// Load the raw `u32` refcount header of a `PerceusPtr` payload pointer (Relaxed).
///
/// # Safety
/// `ptr` must be a valid `NonNull<PerceusBox<T>>` extracted from a live `PerceusPtr<T>`.
#[inline(always)]
pub unsafe fn load_header_raw_u32(ptr: *mut u8) -> u32 {
    unsafe { (*(ptr as *const AtomicU32)).load(Ordering::Relaxed) }
}

#[inline(always)]
pub unsafe fn inc_non_immortal_raw_u32_promoted_inline(ptr: *mut u8, cur: u32) -> bool {
    unsafe {
        let count = &*(ptr as *const AtomicU32);
        if cur >= SHARED_BIT {
            let prev = count.fetch_add(1, Ordering::Relaxed);
            #[cfg(not(loom))]
            {
                if PROCESS_STICKY.load(Ordering::Relaxed) {
                    let my_tid = stack_tid_bits();
                    if (((prev ^ my_tid) & TID_MASK) | (prev & OVERFLOW_GUARD_BIT)) != 0 {
                        return try_cross_thread_sticky(count, my_tid);
                    }
                    return false;
                }
            }
            if (prev & OVERFLOW_GUARD_BIT) != 0 {
                saturate_overflow_slow(count);
            }
            return false;
        }
        inc_first_clone_entry(count);
        false
    }
}

#[cold]
#[inline(never)]
unsafe fn inc_first_clone_entry(count: &AtomicU32) {
    #[cfg(not(loom))]
    let my_tid = if PROCESS_STICKY.load(Ordering::Relaxed) {
        stack_tid_bits()
    } else {
        0
    };
    #[cfg(loom)]
    let my_tid = 0;
    if count
        .compare_exchange(1, SHARED_BIT | my_tid | 2, Ordering::Relaxed, Ordering::Relaxed)
        .is_err()
    {
        unsafe { inc_first_clone_slow(count); }
    }
}

#[inline(always)]
pub unsafe fn inc_non_immortal_raw_u32_inline(ptr: *mut u8, cur: u32) {
    let _ = unsafe { inc_non_immortal_raw_u32_promoted_inline(ptr, cur) };
}

/// Out-of-line increment for a non-immortal (`cur < STICKY_HEADER_THRESHOLD`) raw `PerceusPtr`.
///
/// # Safety
/// `ptr` must be a valid `NonNull<PerceusBox<T>>` extracted from a live `PerceusPtr<T>`.
#[inline(never)]
pub unsafe fn inc_non_immortal_raw_u32(ptr: *mut u8, cur: u32) {
    unsafe { inc_non_immortal_raw_u32_inline(ptr, cur) }
}

#[inline(always)]
pub unsafe fn dec_non_immortal_raw_u32_inline(ptr: *mut u8, cur: u32) -> bool {
    unsafe {
        if cur == 1 {
            return false;
        }
        if (cur & REF_MASK) == 1 {
            fence(Ordering::Acquire);
            return false;
        }
        let count = &*(ptr as *const AtomicU32);
        let prev = count.fetch_sub(1, Ordering::Release);
        if prev < STICKY_THRESHOLD && (prev & REF_MASK) == 1 {
            fence(Ordering::Acquire);
            return false;
        }
        true
    }
}

/// Out-of-line decrement for a non-immortal (`cur < STICKY_HEADER_THRESHOLD`) raw `PerceusPtr`.
/// Returns `true` if another owner remains (or it became immortal), `false` if caller must free.
///
/// # Safety
/// `ptr` must be a valid `NonNull<PerceusBox<T>>` extracted from a live `PerceusPtr<T>`.
#[inline(never)]
pub unsafe fn dec_non_immortal_raw_u32(ptr: *mut u8, cur: u32) -> bool {
    unsafe { dec_non_immortal_raw_u32_inline(ptr, cur) }
}

/// Mark a raw `PerceusPtr` header pointer as immortal (never decremented or freed).
/// Returns `true` if this call transitioned the allocation from mutable to immortal,
/// or `false` if it was already immortal.
///
/// # Safety
/// `ptr` must be a valid `NonNull<PerceusBox<T>>` extracted from a live `PerceusPtr<T>`.
#[inline(always)]
pub unsafe fn mark_immortal_raw_u32(ptr: *mut u8) -> bool {
    unsafe {
        let count = &*(ptr as *const AtomicU32);
        if count.load(Ordering::Relaxed) >= STICKY_THRESHOLD {
            return false;
        }
        count.swap(STICKY_SENTINEL, Ordering::AcqRel) < STICKY_THRESHOLD
    }
}

#[cold]
#[inline(never)]
unsafe fn saturate_overflow_slow(count: &AtomicU32) {
    if count.load(Ordering::Relaxed) < STICKY_THRESHOLD {
        count.swap(STICKY_SENTINEL, Ordering::AcqRel);
    }
}

#[cold]
#[inline(never)]
unsafe fn inc_first_clone_slow(count: &AtomicU32) {
    if count.load(Ordering::Relaxed) < STICKY_THRESHOLD {
        let prev = count.fetch_add(1, Ordering::Relaxed);
        if prev < STICKY_THRESHOLD && (prev & OVERFLOW_GUARD_BIT) != 0 {
            count.swap(STICKY_SENTINEL, Ordering::AcqRel);
        }
    }
}

#[cfg(not(loom))]
#[inline]
fn try_claim_sticky_slot(max_promotions: usize) -> Option<usize> {
    #[allow(deprecated)]
    match STICKY_PROMOTIONS.fetch_update(Ordering::Relaxed, Ordering::Relaxed, |n| {
        if n >= max_promotions {
            None
        } else {
            Some(n + 1)
        }
    }) {
        Ok(prev) => Some(prev + 1),
        Err(_) => {
            PROCESS_STICKY.store(false, Ordering::Relaxed);
            None
        }
    }
}

#[cfg(not(loom))]
#[cold]
#[inline(never)]
unsafe fn try_cross_thread_sticky(count: &AtomicU32, my_tid_bits: u32) -> bool {
    let cur = count.load(Ordering::Relaxed);
    if cur >= STICKY_THRESHOLD {
        return false;
    }
    if (cur & OVERFLOW_GUARD_BIT) != 0 {
        count.swap(STICKY_SENTINEL, Ordering::AcqRel);
        return false;
    }
    #[cfg(loom)]
    {
        let _ = my_tid_bits;
        return false;
    }
    #[cfg(not(loom))]
    {
        if !PROCESS_STICKY.load(Ordering::Relaxed) {
            return false;
        }
        let max_promotions = sticky_max_promotions();
        if max_promotions == 0 {
            PROCESS_STICKY.store(false, Ordering::Relaxed);
            return false;
        }
        let mut claimed_total: Option<usize> = None;
        let mut promoted = false;
        #[allow(deprecated)]
        let res = count.fetch_update(Ordering::AcqRel, Ordering::Relaxed, |c| {
            if c >= STICKY_THRESHOLD || (c & TID_MASK) == my_tid_bits {
                return None;
            }
            if (c & OVERFLOW_GUARD_BIT) != 0 {
                promoted = false;
                return Some(STICKY_SENTINEL);
            }
            let hits = (c & HITS_MASK) >> HITS_SHIFT;
            if hits >= CROSS_STICKY_HITS {
                if claimed_total.is_none() {
                    match try_claim_sticky_slot(max_promotions) {
                        Some(total) => claimed_total = Some(total),
                        None => return None,
                    }
                }
                promoted = true;
                Some(STICKY_SENTINEL)
            } else {
                promoted = false;
                Some((c & !(HITS_MASK | TID_MASK)) | ((hits + 1) << HITS_SHIFT) | my_tid_bits)
            }
        });
        if let Some(new_total) = claimed_total {
            if res.is_ok() && promoted {
                if new_total >= max_promotions {
                    PROCESS_STICKY.store(false, Ordering::Relaxed);
                }
                return true;
            } else {
                // Lost the promotion race (e.g. another thread already promoted or hit
                // OVERFLOW_GUARD_BIT): refund the claimed slot without underflow.
                #[allow(deprecated)]
                let _ = STICKY_PROMOTIONS.fetch_update(Ordering::Relaxed, Ordering::Relaxed, |n| {
                    n.checked_sub(1)
                });
            }
        }
        false
    }
}

/// Increment the atomic refcount of a raw `PerceusPtr` header pointer directly,
/// returning `true` iff this call promoted the allocation to `STICKY_SENTINEL`
/// via cross-thread sticky tracking.
///
/// # Safety
/// `ptr` must be a valid `NonNull<PerceusBox<T>>` extracted from a live `PerceusPtr<T>`.
#[inline(always)]
pub unsafe fn inc_raw_u32_promoted(ptr: *mut u8) -> bool {
    unsafe {
        let cur = (*(ptr as *const AtomicU32)).load(Ordering::Relaxed);
        if cur >= STICKY_THRESHOLD {
            return false;
        }
        inc_non_immortal_raw_u32_promoted_inline(ptr, cur)
    }
}

/// Increment the atomic refcount of a raw `PerceusPtr` header pointer directly.
///
/// Immortal allocations (`count >= STICKY_THRESHOLD`) perform only a relaxed read,
/// avoiding cache-line writes on shared global CAFs across threads.
/// Shared refcounts reaching `SHARED_SATURATE_THRESHOLD` are atomically promoted
/// directly to `STICKY_SENTINEL`, preserving >536M margin above `STICKY_THRESHOLD`.
///
/// # Safety
/// `ptr` must be a valid `NonNull<PerceusBox<T>>` extracted from a live `PerceusPtr<T>`.
#[inline(always)]
pub unsafe fn inc_raw_u32(ptr: *mut u8) {
    let _ = unsafe { inc_raw_u32_promoted(ptr) };
}

/// Deallocate a raw `PerceusBox` pointer whose payload has already been dropped in place.
///
/// # Safety
/// `raw` must be a uniquely owned non-arena `PerceusBox` allocation with layout `layout`,
/// and its payload must already have been dropped.
#[inline(always)]
pub unsafe fn dealloc_raw_box(raw: *mut u8, layout: Layout) {
    unsafe { dealloc(raw, layout); }
}

/// Decrement the atomic refcount of a raw `PerceusPtr` header pointer.
/// Returns `true` if another owner remains (or the allocation is immortal, so no deallocation
/// is needed), or `false` if this caller dropped the last reference and must call
/// `PerceusPtr::<T>::drop_unique_raw(ptr)` (with any needed `Acquire` fence already executed).
///
/// # Safety
/// `ptr` must be a valid `NonNull<PerceusBox<T>>` extracted from a live `PerceusPtr<T>`.
#[inline(always)]
pub unsafe fn dec_shared_raw_u32(ptr: *mut u8) -> bool {
    unsafe {
        let cur = (*(ptr as *const AtomicU32)).load(Ordering::Relaxed);
        if cur >= STICKY_THRESHOLD {
            return true;
        }
        if cur == 1 {
            // Never cloned: zero atomic RMW, zero Acquire fence.
            return false;
        }
        if (cur & REF_MASK) == 1 {
            fence(Ordering::Acquire);
            return false;
        }
        let prev = (*(ptr as *const AtomicU32)).fetch_sub(1, Ordering::Release);
        if prev < STICKY_THRESHOLD && (prev & REF_MASK) == 1 {
            fence(Ordering::Acquire);
            return false;
        }
        true
    }
}

#[inline(always)]
unsafe fn is_unique_atomic(count: &AtomicU32) -> bool {
    let cur = count.load(Ordering::Relaxed);
    if cur == 1 {
        return true;
    }
    if cur < STICKY_THRESHOLD && (cur & REF_MASK) == 1 {
        fence(Ordering::Acquire);
        return true;
    }
    false
}

/// Check if a raw `PerceusPtr` header pointer is uniquely owned (Acquire-ordered).
///
/// # Safety
/// `ptr` must be a valid `NonNull<PerceusBox<T>>` extracted from a live `PerceusPtr<T>`.
#[inline(always)]
pub unsafe fn is_unique_raw_u32(ptr: *mut u8) -> bool {
    unsafe { is_unique_atomic(&*(ptr as *const AtomicU32)) }
}

#[cfg(not(loom))]
enum TaskAllocRes {
    Hit(*mut u8),
    Inactive,
    FallbackHeap,
}

#[cfg(not(loom))]
#[inline]
unsafe fn task_arena_alloc_box(
    size: usize,
    align: usize,
    data_offset: usize,
    drop_fn: Option<unsafe fn(*mut u8)>,
) -> TaskAllocRes {
    TLS_ARENA
        .try_with(|cell| {
            let tls = unsafe { &mut *cell.get() };
            if tls.paused > 0 {
                return TaskAllocRes::FallbackHeap;
            }
            if tls.task_depth == 0 {
                return TaskAllocRes::Inactive;
            }
            let (raw, next_cur) = match unsafe { bump_align_ptr(tls.task_cur, tls.task_end, align, size) } {
                Some(hit) => hit,
                None => {
                    // Advance to next already-retained hot slab if available, else allocate one.
                    if !tls.task_cur.is_null() {
                        tls.task_slab_idx += 1;
                    }
                    if tls.task_slab_idx >= TASK_ARENA_MAX_SLABS {
                        return TaskAllocRes::FallbackHeap;
                    }
                    if tls.task_slab_idx < tls.task_slabs.len() {
                        let ptr = tls.task_slabs[tls.task_slab_idx].ptr;
                        tls.task_cur = ptr;
                        tls.task_end = unsafe { ptr.add(ARENA_SLAB_SIZE) };
                    } else {
                        let Ok(layout) = Layout::from_size_align(ARENA_SLAB_SIZE, ARENA_SLAB_ALIGN) else {
                            return TaskAllocRes::FallbackHeap;
                        };
                        let ptr = unsafe { alloc(layout) };
                        if ptr.is_null() {
                            return TaskAllocRes::FallbackHeap;
                        }
                        tls.task_slabs.push(ArenaSlab { ptr, layout });
                        tls.task_slab_idx = tls.task_slabs.len() - 1;
                        tls.task_cur = ptr;
                        tls.task_end = unsafe { ptr.add(ARENA_SLAB_SIZE) };
                    }
                    match unsafe { bump_align_ptr(tls.task_cur, tls.task_end, align, size) } {
                        Some(hit) => hit,
                        None => return TaskAllocRes::FallbackHeap,
                    }
                }
            };
            tls.task_cur = next_cur;
            unsafe {
                std::ptr::write(raw as *mut AtomicU32, AtomicU32::new(STICKY_SENTINEL));
                if let Some(dfn) = drop_fn {
                    tls.task_drops.push(ArenaDropEntry {
                        ptr: raw.add(data_offset),
                        drop_fn: dfn,
                    });
                }
            }
            TaskAllocRes::Hit(raw)
        })
        .unwrap_or(TaskAllocRes::Inactive)
}

/// Shared immutable data with copy-on-write updates in concurrent programs.
#[cfg(not(loom))]
#[inline(never)]
unsafe fn arena_alloc_box(
    state: u64,
    size: usize,
    align: usize,
    data_offset: usize,
    drop_fn: Option<unsafe fn(*mut u8)>,
) -> *mut u8 {
    if align <= ARENA_SLAB_ALIGN && size <= ARENA_MAX_ALLOC_SIZE {
        if (state & TASK_COUNT_MASK) != 0 {
            match unsafe { task_arena_alloc_box(size, align, data_offset, drop_fn) } {
                TaskAllocRes::Hit(raw) => return raw,
                TaskAllocRes::FallbackHeap => {
                    let layout = unsafe { Layout::from_size_align_unchecked(size, align) };
                    let raw = unsafe { alloc(layout) };
                    if raw.is_null() {
                        std::alloc::handle_alloc_error(layout);
                    }
                    unsafe {
                        std::ptr::write(raw as *mut AtomicU32, AtomicU32::new(1));
                    }
                    return raw;
                }
                TaskAllocRes::Inactive => {}
            }
        }
        let global_state = state >> GLOBAL_EPOCH_SHIFT;
        let active = global_state >> 1;
        let no_drop = (global_state & 1) != 0;
        if active != 0 {
            let needs_drop = !no_drop && drop_fn.is_some();
            let fast = TLS_ARENA.try_with(|cell| {
                let tls = unsafe { &mut *cell.get() };
                if tls.paused > 0 {
                    return Err(());
                }
                if tls.epoch == active && (!needs_drop || tls.drop_idx < tls.drop_cap) {
                    if let Some((raw, next_cur)) =
                        unsafe { bump_align_ptr(tls.cur, tls.end, align, size) }
                    {
                        tls.cur = next_cur;
                        let drop_slot = if needs_drop {
                            let idx = tls.drop_idx;
                            tls.drop_idx = idx + 1;
                            Some((tls.drop_ptr, idx, tls.drop_len))
                        } else {
                            None
                        };
                        return Ok(Some((raw, drop_slot)));
                    }
                }
                Ok(None)
            });
            let alloc_res = match fast {
                Ok(Ok(Some(hit))) => Some(hit),
                Ok(Ok(None)) => arena_alloc_slow(active, size, align, no_drop, needs_drop),
                _ => None,
            };
            if let Some((raw, drop_slot)) = alloc_res {
                unsafe {
                    std::ptr::write(raw as *mut AtomicU32, AtomicU32::new(STICKY_SENTINEL));
                    if let (Some((dp, idx, dlen)), Some(dfn)) = (drop_slot, drop_fn) {
                        std::ptr::write(
                            dp.add(idx),
                            ArenaDropEntry {
                                ptr: raw.add(data_offset),
                                drop_fn: dfn,
                            },
                        );
                        (*dlen).store(idx + 1, Ordering::Release);
                    }
                }
                return raw;
            }
        }
    }
    let layout = unsafe { Layout::from_size_align_unchecked(size, align) };
    let raw = unsafe { alloc(layout) };
    if raw.is_null() {
        std::alloc::handle_alloc_error(layout);
    }
    unsafe {
        std::ptr::write(raw as *mut AtomicU32, AtomicU32::new(1));
    }
    raw
}

#[repr(transparent)]
pub struct PerceusPtr<T> {
    ptr: NonNull<PerceusBox<T>>,
}

unsafe impl<T: Send + Sync> Send for PerceusPtr<T> {}
unsafe impl<T: Send + Sync> Sync for PerceusPtr<T> {}

impl<T> PerceusPtr<T> {
    pub const STICKY_COUNT: u32 = STICKY_SENTINEL;

    #[inline(always)]
    pub fn new(data: T) -> Self {
        let layout = Layout::new::<PerceusBox<T>>();
        unsafe {
            let ptr = alloc(layout) as *mut PerceusBox<T>;
            if ptr.is_null() {
                std::alloc::handle_alloc_error(layout);
            }
            std::ptr::write(
                ptr,
                PerceusBox {
                    count: AtomicU32::new(1),
                    data,
                },
            );
            Self {
                ptr: NonNull::new_unchecked(ptr),
            }
        }
    }

    /// Allocate an immortal pointer whose refcount never mutates and is never freed.
    #[inline]
    pub fn new_immortal(data: T) -> Self {
        let layout = Layout::new::<PerceusBox<T>>();
        unsafe {
            let ptr = alloc(layout) as *mut PerceusBox<T>;
            if ptr.is_null() {
                std::alloc::handle_alloc_error(layout);
            }
            std::ptr::write(
                ptr,
                PerceusBox {
                    count: AtomicU32::new(Self::STICKY_COUNT),
                    data,
                },
            );
            Self {
                ptr: NonNull::new_unchecked(ptr),
            }
        }
    }

    /// Allocate an immutable node inside the active reclaimable `PhaseArena` when one
    /// is entered and unpaused, avoiding `mi_malloc`, atomic RC RMWs, and per-node drops.
    /// Falls back cleanly to `PerceusPtr::new` outside an arena, when paused, or at cap.
    /// Uses a single non-generic `arena_alloc_box` helper to avoid per-type code bloat.
    #[cfg(not(loom))]
    #[inline]
    pub fn new_arena(data: T) -> Self {
        let state = ACTIVE_ARENA_STATE.load(Ordering::Acquire);
        if state == 0 {
            return Self::new(data);
        }
        let need_drop_fn = std::mem::needs_drop::<T>()
            && ((state & TASK_COUNT_MASK) != 0 || ((state >> GLOBAL_EPOCH_SHIFT) & 1) == 0);
        let drop_fn: Option<unsafe fn(*mut u8)> = if need_drop_fn {
            Some(drop_arena_payload::<T>)
        } else {
            None
        };
        unsafe {
            let raw = arena_alloc_box(
                state,
                std::mem::size_of::<PerceusBox<T>>(),
                std::mem::align_of::<PerceusBox<T>>(),
                std::mem::offset_of!(PerceusBox<T>, data),
                drop_fn,
            );
            let ptr = raw as *mut PerceusBox<T>;
            std::ptr::write(std::ptr::addr_of_mut!((*ptr).data), data);
            Self {
                ptr: NonNull::new_unchecked(ptr),
            }
        }
    }

    #[cfg(loom)]
    #[inline]
    pub fn new_arena(data: T) -> Self {
        Self::new(data)
    }

    /// Override the raw atomic reference count directly in unit and Loom tests.
    #[cfg(any(test, loom))]
    pub unsafe fn set_raw_count(&self, count: u32) {
        let b = self.ptr.as_ptr();
        unsafe { (*b).count.store(count, Ordering::SeqCst); }
    }

    /// Read the raw atomic reference count word (including `SHARED_BIT` / sticky range) in tests.
    #[cfg(any(test, loom))]
    pub fn raw_count(&self) -> u32 {
        unsafe { (*self.ptr.as_ptr()).count.load(Ordering::SeqCst) }
    }

    #[inline(always)]
    pub fn as_raw_u8(&self) -> *mut u8 {
        self.ptr.as_ptr() as *mut u8
    }

    #[inline(always)]
    pub fn as_identity_ptr(&self) -> usize {
        self.ptr.as_ptr().addr()
    }

    #[inline(always)]
    pub fn into_raw(self) -> *mut u8 {
        let raw = self.ptr.as_ptr() as *mut u8;
        std::mem::forget(self);
        raw
    }

    #[inline(always)]
    pub unsafe fn from_raw(raw: *mut u8) -> Self {
        Self {
            ptr: unsafe { NonNull::new_unchecked(raw as *mut PerceusBox<T>) },
        }
    }

    #[inline(always)]
    pub fn get_mut(this: &mut Self) -> Option<&mut T> {
        if this.is_unique() {
            Some(unsafe { &mut (*this.ptr.as_ptr()).data })
        } else {
            None
        }
    }

    #[inline(always)]
    pub fn try_unwrap(this: Self) -> Result<T, Self> {
        if this.is_unique() {
            let ptr = this.ptr.as_ptr();
            std::mem::forget(this);
            unsafe {
                let val = std::ptr::read(&(*ptr).data);
                std::ptr::drop_in_place(&mut (*ptr).count);
                dealloc(ptr as *mut u8, Layout::new::<PerceusBox<T>>());
                Ok(val)
            }
        } else {
            Err(this)
        }
    }

    #[inline(always)]
    pub unsafe fn clone_raw(raw: *mut u8) {
        unsafe { inc_raw_u32(raw); }
    }

    #[inline]
    pub unsafe fn drop_raw(raw: *mut u8) {
        unsafe {
            drop(PerceusPtr::<T> {
                ptr: NonNull::new_unchecked(raw as *mut PerceusBox<T>),
            });
        }
    }

    /// Drop and deallocate a raw pointer whose reference count has already reached zero/unique.
    #[cold]
    #[inline(never)]
    pub unsafe fn drop_unique_raw(raw: *mut u8) {
        unsafe { drop_perceus_slow(raw as *mut PerceusBox<T>); }
    }

    /// Byte offset of `data: T` inside `PerceusBox<T>`.
    #[inline(always)]
    pub const fn data_offset() -> u16 {
        std::mem::offset_of!(PerceusBox<T>, data) as u16
    }

    /// Allocation layout of `PerceusBox<T>` for direct descriptor-driven deallocation.
    #[inline(always)]
    pub const fn box_layout() -> Layout {
        Layout::new::<PerceusBox<T>>()
    }

    #[inline(always)]
    pub unsafe fn ref_from_raw<'a>(raw: *mut u8) -> &'a T {
        unsafe { &(*(raw as *const PerceusBox<T>)).data }
    }

    #[inline(always)]
    pub unsafe fn try_unique_mut_raw<'a>(slot: &'a mut *mut u8) -> Result<&'a mut T, &'a T> {
        let p = *slot as *mut PerceusBox<T>;
        if unsafe { is_unique_atomic(&(*p).count) } {
            Ok(unsafe { &mut (*p).data })
        } else {
            Err(unsafe { &(*p).data })
        }
    }

    /// Transition this allocation to immortal (returns `true` on first freeze).
    #[inline(always)]
    pub fn mark_immortal(&self) -> bool {
        unsafe { mark_immortal_raw_u32(self.ptr.as_ptr() as *mut u8) }
    }

    /// Return whether this allocation is immortal.
    #[inline(always)]
    pub fn is_immortal(&self) -> bool {
        self.count() >= STICKY_THRESHOLD
    }

    /// Borrow the contained value (matching `Arc::as_ref`).
    #[inline(always)]
    pub fn as_ref(&self) -> &T {
        unsafe { &(*self.ptr.as_ptr()).data }
    }

    /// Pointer-identity equality (matching `Arc::ptr_eq`).
    #[inline(always)]
    pub fn ptr_eq(a: &Self, b: &Self) -> bool {
        a.ptr == b.ptr
    }

    /// Current reference count as `usize` (matching `Arc::strong_count`).
    #[inline(always)]
    pub fn strong_count(this: &Self) -> usize {
        this.count() as usize
    }

    #[inline(always)]
    pub fn is_unique(&self) -> bool {
        unsafe { is_unique_atomic(&(*self.ptr.as_ptr()).count) }
    }

    #[inline(always)]
    pub fn count(&self) -> u32 {
        let raw = unsafe { (*self.ptr.as_ptr()).count.load(Ordering::Relaxed) };
        if raw >= STICKY_THRESHOLD { raw } else { raw & REF_MASK }
    }

    #[inline(always)]
    pub fn drop_explicit(self) {}
}

impl<T: Clone> PerceusPtr<T> {
    #[cold]
    #[inline(never)]
    fn make_mut_slow(this: &mut Self) {
        let cloned = (**this).clone();
        *this = PerceusPtr::new(cloned);
    }

    /// Consume `this`, unwrapping in place when unique or cloning when shared.
    #[inline(always)]
    pub fn unwrap_or_clone(this: Self) -> T {
        match Self::try_unwrap(this) {
            Ok(v) => v,
            Err(p) => (*p).clone(),
        }
    }

    #[inline(always)]
    pub fn make_mut(this: &mut Self) -> &mut T {
        if !this.is_unique() {
            Self::make_mut_slow(this);
        }
        unsafe { &mut (*this.ptr.as_ptr()).data }
    }

    /// Initialization is permitted only before the value has been shared.
    #[inline]
    pub unsafe fn force_mut(this: &mut Self) -> &mut T {
        assert!(this.is_unique(), "cannot initialize a published value");
        unsafe { &mut (*this.ptr.as_ptr()).data }
    }

    #[cold]
    #[inline(never)]
    unsafe fn make_mut_raw_slow(slot: &mut *mut u8) {
        let old = *slot;
        let cloned = unsafe { (*((*slot) as *const PerceusBox<T>)).data.clone() };
        let fresh = PerceusPtr::new(cloned).into_raw();
        *slot = fresh;
        unsafe { Self::drop_raw(old); }
    }

    /// Copy-on-write mutable borrow on a raw pointer slot (panic-safe, Acquire-ordered).
    #[inline(always)]
    pub unsafe fn make_mut_raw<'a>(slot: &'a mut *mut u8) -> &'a mut T {
        let p = *slot as *mut PerceusBox<T>;
        if unsafe { !is_unique_atomic(&(*p).count) } {
            unsafe { Self::make_mut_raw_slow(slot); }
        }
        unsafe { &mut (*(*slot as *mut PerceusBox<T>)).data }
    }

    /// Ensure the raw pointer slot is uniquely owned (cloning if shared), discarding the reference.
    #[cold]
    #[inline(never)]
    pub unsafe fn ensure_unique_raw(slot: &mut *mut u8) {
        let _ = unsafe { Self::make_mut_raw(slot) };
    }
}

impl<T> Clone for PerceusPtr<T> {
    #[inline(always)]
    fn clone(&self) -> Self {
        unsafe { inc_raw_u32(self.ptr.as_ptr() as *mut u8); }
        Self { ptr: self.ptr }
    }
}

impl<T> Drop for PerceusPtr<T> {
    #[inline(always)]
    fn drop(&mut self) {
        let b = self.ptr.as_ptr();
        if unsafe { !dec_shared_raw_u32(b as *mut u8) } {
            unsafe { drop_perceus_slow(b); }
        }
    }
}

#[cold]
#[inline(never)]
unsafe fn drop_perceus_slow<T>(b: *mut PerceusBox<T>) {
    struct DeallocGuard<T>(*mut PerceusBox<T>);
    impl<T> Drop for DeallocGuard<T> {
        fn drop(&mut self) {
            unsafe {
                std::ptr::drop_in_place(&mut (*self.0).count);
                dealloc(self.0 as *mut u8, Layout::new::<PerceusBox<T>>());
            }
        }
    }
    let _guard = DeallocGuard(b);
    unsafe { std::ptr::drop_in_place(&mut (*b).data); }
}

impl<T> AsRef<T> for PerceusPtr<T> {
    #[inline(always)]
    fn as_ref(&self) -> &T {
        unsafe { &(*self.ptr.as_ptr()).data }
    }
}

impl<T: PartialEq> PartialEq for PerceusPtr<T> {
    #[inline(always)]
    fn eq(&self, other: &Self) -> bool {
        **self == **other
    }
}

impl<T: Eq> Eq for PerceusPtr<T> {}

impl<T: PartialOrd> PartialOrd for PerceusPtr<T> {
    #[inline(always)]
    fn partial_cmp(&self, other: &Self) -> Option<std::cmp::Ordering> {
        (**self).partial_cmp(&**other)
    }
}

impl<T: Ord> Ord for PerceusPtr<T> {
    #[inline(always)]
    fn cmp(&self, other: &Self) -> std::cmp::Ordering {
        (**self).cmp(&**other)
    }
}

impl<T: std::fmt::Debug> std::fmt::Debug for PerceusPtr<T> {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        std::fmt::Debug::fmt(&**self, f)
    }
}

impl<T: std::hash::Hash> std::hash::Hash for PerceusPtr<T> {
    fn hash<H: std::hash::Hasher>(&self, state: &mut H) {
        (**self).hash(state)
    }
}

impl<T> Deref for PerceusPtr<T> {
    type Target = T;
    #[inline(always)]
    fn deref(&self) -> &T {
        unsafe { &(*self.ptr.as_ptr()).data }
    }
}

#[cfg(all(test, not(loom)))]
mod tests {
    use super::*;
    use std::sync::atomic::{AtomicUsize, Ordering};
    use std::sync::Arc;
    use std::thread;

    #[derive(Clone)]
    struct DropTracker(Arc<AtomicUsize>);

    impl Drop for DropTracker {
        fn drop(&mut self) {
            self.0.fetch_add(1, Ordering::SeqCst);
        }
    }

    #[test]
    fn test_unique_and_drop() {
        let drop_count = Arc::new(AtomicUsize::new(0));
        {
            let ptr = PerceusPtr::new(DropTracker(drop_count.clone()));
            assert!(ptr.is_unique());
            assert_eq!(ptr.count(), 1);
            ptr.drop_explicit();
        }
        assert_eq!(drop_count.load(Ordering::SeqCst), 1);
    }

    #[test]
    fn test_clone_sharing_and_cow() {
        let mut ptr1 = PerceusPtr::new(vec![1_i64, 2, 3]);
        let ptr2 = ptr1.clone();
        assert!(!ptr1.is_unique());
        assert_eq!(ptr1.count(), 2);
        assert_eq!(ptr2.count(), 2);

        // Copy-on-write when shared preserves ptr2 untouched.
        PerceusPtr::make_mut(&mut ptr1).push(4);
        assert_eq!(&*ptr1, &[1, 2, 3, 4]);
        assert_eq!(&*ptr2, &[1, 2, 3]);
        assert!(ptr1.is_unique());
        assert!(ptr2.is_unique());

        // Unique mutation updates in place without reallocating the Arc container.
        let before = (&*ptr1) as *const Vec<i64>;
        PerceusPtr::make_mut(&mut ptr1).push(5);
        let after = (&*ptr1) as *const Vec<i64>;
        assert_eq!(before, after);
        assert_eq!(&*ptr1, &[1, 2, 3, 4, 5]);
    }

    #[test]
    fn test_force_mut_before_sharing() {
        let mut ptr = PerceusPtr::new(10_i64);
        unsafe {
            *PerceusPtr::force_mut(&mut ptr) = 42;
        }
        assert_eq!(*ptr, 42);
    }

    #[test]
    #[should_panic(expected = "cannot initialize a published value")]
    fn test_force_mut_panics_when_shared() {
        let mut ptr = PerceusPtr::new(10_i64);
        let _shared = ptr.clone();
        unsafe {
            let _ = PerceusPtr::force_mut(&mut ptr);
        }
    }

    #[test]
    fn test_send_sync_cross_thread() {
        let _guard = ARENA_TEST_LOCK.lock().unwrap();
        let drop_count = Arc::new(AtomicUsize::new(0));
        let ptr = PerceusPtr::new((123_i64, DropTracker(drop_count.clone())));
        let mut handles = Vec::new();
        for _ in 0..8 {
            let cloned = ptr.clone();
            handles.push(thread::spawn(move || {
                assert_eq!((*cloned).0, 123);
                assert!(!cloned.is_unique());
            }));
        }
        for handle in handles {
            handle.join().unwrap();
        }
        assert!(ptr.is_unique());
        assert_eq!(ptr.count(), 1);
        assert_eq!(drop_count.load(Ordering::SeqCst), 0);
        drop(ptr);
        assert_eq!(drop_count.load(Ordering::SeqCst), 1);
    }

    #[test]
    fn test_lazy_cell_single_eval_and_panic_recovery() {
        let calls = Arc::new(AtomicUsize::new(0));
        let calls_ref = calls.clone();
        let lazy = Arc::new(LazyCell::new(move || {
            let n = calls_ref.fetch_add(1, Ordering::SeqCst);
            if n == 0 {
                panic!("boom");
            }
            99_i64
        }));
        assert!(std::panic::catch_unwind(std::panic::AssertUnwindSafe(|| lazy.force(|f| f()))).is_err());
        let mut handles = Vec::new();
        for _ in 0..4 {
            let cloned = lazy.clone();
            handles.push(thread::spawn(move || assert_eq!(cloned.force(|f| f()), 99)));
        }
        for handle in handles {
            handle.join().unwrap();
        }
        assert_eq!(calls.load(Ordering::SeqCst), 2);
    }

    #[test]
    fn test_lazy_thunk_single_eval_consume_and_panic_recovery() {
        let calls = Arc::new(AtomicUsize::new(0));
        let calls_ref = calls.clone();
        let lazy = Arc::new(LazyThunk::new(move || {
            let n = calls_ref.fetch_add(1, Ordering::SeqCst);
            if n == 0 {
                panic!("boom");
            }
            77_i64
        }));
        assert!(std::panic::catch_unwind(std::panic::AssertUnwindSafe(|| lazy.force())).is_err());
        let mut handles = Vec::new();
        for _ in 0..4 {
            let cloned = lazy.clone();
            handles.push(thread::spawn(move || assert_eq!(cloned.force(), 77)));
        }
        for handle in handles {
            handle.join().unwrap();
        }
        assert_eq!(calls.load(Ordering::SeqCst), 2);
        let unique = LazyThunk::new(|| 123_i64);
        assert_eq!(unique.into_value(), 123);
    }

    #[test]
    fn test_raw_pointer_cow_and_drop() {
        let dropped = Arc::new(AtomicUsize::new(0));
        let mut raw = PerceusPtr::new((vec![1_i64, 2], DropTracker(dropped.clone()))).into_raw();
        unsafe {
            assert_eq!(PerceusPtr::<(Vec<i64>, DropTracker)>::ref_from_raw(raw).0, vec![1, 2]);
            match PerceusPtr::<(Vec<i64>, DropTracker)>::try_unique_mut_raw(&mut raw) {
                Ok(m) => m.0.push(3),
                Err(_) => panic!("expected unique"),
            }
            let addr_unique = raw;
            PerceusPtr::<(Vec<i64>, DropTracker)>::make_mut_raw(&mut raw).0.push(4);
            assert_eq!(raw, addr_unique, "unique make_mut_raw mutates in place");

            let raw2 = raw;
            PerceusPtr::<(Vec<i64>, DropTracker)>::clone_raw(raw2);
            assert!(PerceusPtr::<(Vec<i64>, DropTracker)>::try_unique_mut_raw(&mut raw).is_err());
            PerceusPtr::<(Vec<i64>, DropTracker)>::make_mut_raw(&mut raw).0.push(5);
            assert_ne!(raw, raw2);
            assert_eq!(PerceusPtr::<(Vec<i64>, DropTracker)>::ref_from_raw(raw).0, vec![1, 2, 3, 4, 5]);
            assert_eq!(PerceusPtr::<(Vec<i64>, DropTracker)>::ref_from_raw(raw2).0, vec![1, 2, 3, 4]);
            assert_eq!(dropped.load(Ordering::SeqCst), 0);

            PerceusPtr::<(Vec<i64>, DropTracker)>::drop_raw(raw);
            assert_eq!(dropped.load(Ordering::SeqCst), 1);
            PerceusPtr::<(Vec<i64>, DropTracker)>::drop_raw(raw2);
            assert_eq!(dropped.load(Ordering::SeqCst), 2);
        }
    }

    #[test]
    fn test_immortal_and_concurrent_drop_unique_raw() {
        let _guard = ARENA_TEST_LOCK.lock().unwrap();
        #[derive(Copy, Clone)]
        struct SendRaw(*mut u8);
        unsafe impl Send for SendRaw {}

        let immortal_drops = Arc::new(AtomicUsize::new(0));
        let immortal = PerceusPtr::new_immortal((42_i64, DropTracker(immortal_drops.clone())));
        let immortal_raw = immortal.as_raw_u8();
        assert_eq!(immortal.count(), PerceusPtr::<(i64, DropTracker)>::STICKY_COUNT);
        let iters = if cfg!(miri) { 12_usize } else { 2000_usize };
        let threads = if cfg!(miri) { 3_usize } else { 8_usize };
        let mut handles = Vec::new();
        for _ in 0..threads {
            let p = immortal.clone();
            handles.push(thread::spawn(move || {
                for _ in 0..iters {
                    let c = p.clone();
                    assert_eq!(c.0, 42);
                    drop(c);
                }
            }));
        }
        for h in handles {
            h.join().unwrap();
        }
        assert_eq!(immortal.count(), PerceusPtr::<(i64, DropTracker)>::STICKY_COUNT);
        drop(immortal);
        assert_eq!(immortal_drops.load(Ordering::SeqCst), 0);
        unsafe { PerceusPtr::<(i64, DropTracker)>::drop_unique_raw(immortal_raw) };
        assert_eq!(immortal_drops.load(Ordering::SeqCst), 1);

        // Concurrent raw clone / dec_shared_raw_u32 / drop_unique_raw race test.
        let drops = Arc::new(AtomicUsize::new(0));
        let rounds = if cfg!(miri) { 12_usize } else { 2000_usize };
        let workers = if cfg!(miri) { 3_usize } else { 4_usize };
        for i in 0..rounds {
            let raw = PerceusPtr::new((i as i64, DropTracker(drops.clone()))).into_raw();
            let raw_send = SendRaw(raw);
            let mut hs = Vec::new();
            for _ in 0..workers {
                unsafe { inc_raw_u32(raw); }
                hs.push(thread::spawn(move || {
                    let p = raw_send;
                    unsafe {
                        assert_eq!(PerceusPtr::<(i64, DropTracker)>::ref_from_raw(p.0).0, i as i64);
                        if !dec_shared_raw_u32(p.0) {
                            PerceusPtr::<(i64, DropTracker)>::drop_unique_raw(p.0);
                        }
                    }
                }));
            }
            unsafe {
                if !dec_shared_raw_u32(raw) {
                    PerceusPtr::<(i64, DropTracker)>::drop_unique_raw(raw);
                }
            }
            for h in hs {
                h.join().unwrap();
            }
        }
        assert_eq!(drops.load(Ordering::SeqCst), rounds);
    }

    #[test]
    fn test_from_raw_get_mut_and_try_unwrap() {
        let dropped = Arc::new(AtomicUsize::new(0));
        let raw = PerceusPtr::new((String::from("hi"), DropTracker(dropped.clone()))).into_raw();
        let mut p = unsafe { PerceusPtr::<(String, DropTracker)>::from_raw(raw) };
        let shared = p.clone();
        assert!(PerceusPtr::get_mut(&mut p).is_none());
        let p = PerceusPtr::try_unwrap(p).err().expect("shared must not unwrap");
        drop(shared);
        let mut p = p;
        PerceusPtr::get_mut(&mut p).expect("unique must get_mut").0.push_str("!");
        let (s, tracker) = PerceusPtr::try_unwrap(p).ok().expect("unique must unwrap");
        assert_eq!(s, "hi!");
        assert_eq!(dropped.load(Ordering::SeqCst), 0);
        drop(tracker);
        assert_eq!(dropped.load(Ordering::SeqCst), 1);
    }

    #[test]
    fn test_mark_immortal_concurrent_race() {
        let _guard = ARENA_TEST_LOCK.lock().unwrap();
        let threads = if cfg!(miri) { 3 } else { 8 };
        let iters = if cfg!(miri) { 20 } else { 4000 };
        let trigger = if cfg!(miri) { 5 } else { 100 };
        let dropped = Arc::new(AtomicUsize::new(0));
        let p = PerceusPtr::new((99_i64, DropTracker(dropped.clone())));
        let raw = p.as_raw_u8();
        let mut hs = Vec::new();
        for tid in 0..threads {
            let c = p.clone();
            hs.push(thread::spawn(move || {
                for i in 0..iters {
                    if tid == 0 && i == trigger {
                        c.mark_immortal();
                    }
                    let x = c.clone();
                    assert_eq!(x.as_ref().0, 99);
                    drop(x);
                }
            }));
        }
        for h in hs {
            h.join().unwrap();
        }
        assert!(p.is_immortal());
        assert!(!p.is_unique());
        drop(p);
        assert_eq!(dropped.load(Ordering::SeqCst), 0);
        unsafe { PerceusPtr::<(i64, DropTracker)>::drop_unique_raw(raw) };
        assert_eq!(dropped.load(Ordering::SeqCst), 1);
    }

    #[test]
    fn test_concurrent_clone_from_shared_ref_at_count_one() {
        let _guard = ARENA_TEST_LOCK.lock().unwrap();
        // PerceusPtr is Sync: multiple threads can borrow &PerceusPtr when count == 1
        // and call clone() concurrently. Refcount must never lose an increment.
        let rounds = if cfg!(miri) { 4_usize } else { 200_usize };
        let threads = if cfg!(miri) { 3_usize } else { 8_usize };
        let iters = if cfg!(miri) { 10_usize } else { 500_usize };
        for _ in 0..rounds {
            let dropped = Arc::new(AtomicUsize::new(0));
            let p = PerceusPtr::new((77_i64, DropTracker(dropped.clone())));
            assert_eq!(p.count(), 1);
            let p_ref = &p;
            thread::scope(|s| {
                for _ in 0..threads {
                    s.spawn(move || {
                        for _ in 0..iters {
                            let c = p_ref.clone();
                            assert_eq!(c.0, 77);
                            drop(c);
                        }
                    });
                }
            });
            assert_eq!(p.count(), 1);
            assert_eq!(dropped.load(Ordering::SeqCst), 0);
            drop(p);
            assert_eq!(dropped.load(Ordering::SeqCst), 1);
        }
    }

    #[test]
    fn test_shared_bit_unique_after_concurrent_release_and_reuse() {
        let _guard = ARENA_TEST_LOCK.lock().unwrap();
        let rounds = if cfg!(miri) { 10_usize } else { 500_usize };
        let threads = if cfg!(miri) { 3_usize } else { 4_usize };
        for round in 0..rounds {
            let dropped = Arc::new(AtomicUsize::new(0));
            let mut p = PerceusPtr::new((vec![round as i64], DropTracker(dropped.clone())));
            assert!(p.is_unique());
            PerceusPtr::get_mut(&mut p).expect("unshared unique").0.push(1);
            let mut hs = Vec::new();
            for _ in 0..threads {
                let c = p.clone();
                hs.push(thread::spawn(move || {
                    assert_eq!(c.0[0], round as i64);
                    assert_eq!(c.0[1], 1);
                    drop(c);
                }));
            }
            for h in hs {
                h.join().unwrap();
            }
            // Now count is SHARED_BIT | 1: must be unique and safely mutable after Acquire fence.
            assert!(p.is_unique());
            assert_eq!(p.count(), 1);
            PerceusPtr::make_mut(&mut p).0.push(2);
            let (v, tracker) = PerceusPtr::try_unwrap(p).ok().expect("shared-then-unique unwrap");
            assert_eq!(v, vec![round as i64, 1, 2]);
            assert_eq!(dropped.load(Ordering::SeqCst), 0);
            drop(tracker);
            assert_eq!(dropped.load(Ordering::SeqCst), 1);
        }
    }

    static ARENA_TEST_LOCK: std::sync::Mutex<()> = std::sync::Mutex::new(());

    #[test]
    fn test_phase_arena_multithreaded_reclaim_pause_cow_and_epochs() {
        let _guard = ARENA_TEST_LOCK.lock().unwrap();
        let workers = if cfg!(miri) { 2_usize } else { 4_usize };
        let per_worker = if cfg!(miri) { 10_usize } else { 500_usize };
        // 1. Outside an active arena, new_arena behaves identically to new().
        let outside_drops = Arc::new(AtomicUsize::new(0));
        {
            let p = PerceusPtr::new_arena((123_i64, DropTracker(outside_drops.clone())));
            assert!(p.is_unique());
            assert!(!p.is_immortal());
        }
        assert_eq!(outside_drops.load(Ordering::SeqCst), 1);

        // 2. Inside a PhaseArena: multi-threaded bump alloc, nested arenas, cross-node
        //    arena references, pause/resume (CAF escape safety), POD zero-drop, COW safety,
        //    and 100% payload drop reclamation across two sequential epochs.
        for epoch_round in 0..2_usize {
            let arena_drops = Arc::new(AtomicUsize::new(0));
            let paused_drops = Arc::new(AtomicUsize::new(0));
            let escaped_caf: Option<PerceusPtr<(String, DropTracker)>>;
            {
                let _arena = PhaseArena::enter();
                // Nested enter is a safe no-op owned by the outer guard.
                {
                    let _nested = PhaseArena::enter();
                    let pod = PerceusPtr::new_arena((epoch_round as i64, 99_u64));
                    assert!(pod.is_immortal());
                    assert_eq!(pod.0, epoch_round as i64);
                }

                // Pause arena -> allocates normal heap PerceusPtr that safely outlives arena!
                pause_phase_arena();
                {
                    let caf = PerceusPtr::new_arena((
                        format!("caf-{epoch_round}"),
                        DropTracker(paused_drops.clone()),
                    ));
                    assert!(caf.is_unique());
                    assert!(!caf.is_immortal());
                    escaped_caf = Some(caf);
                }
                resume_phase_arena();

                // Multi-threaded allocation + sharing + COW on arena nodes.
                let shared_root = PerceusPtr::new_arena((
                    String::from("root"),
                    DropTracker(arena_drops.clone()),
                ));
                assert!(shared_root.is_immortal());
                let mut hs = Vec::new();
                for tid in 0..workers {
                    let root_c = shared_root.clone();
                    let drops_c = arena_drops.clone();
                    hs.push(thread::spawn(move || {
                        for i in 0..per_worker {
                            let child = PerceusPtr::new_arena((
                                root_c.clone(),
                                vec![tid as i64, i as i64],
                                DropTracker(drops_c.clone()),
                            ));
                            assert!(child.is_immortal());
                            let c2 = child.clone();
                            assert_eq!(c2.0.0, "root");
                            assert_eq!(c2.1[1], i as i64);
                            // COW make_mut on an arena node clones to a mutable heap box cleanly.
                            if i == 0 {
                                let mut m = child.clone();
                                PerceusPtr::make_mut(&mut m).1.push(777);
                                assert!(m.is_unique());
                                assert_eq!(m.1.len(), 3);
                                // Drop `m` (heap box): drops its own DropTracker immediately.
                                drop(m);
                            }
                            drop(c2);
                            drop(child);
                        }
                    }));
                }
                for h in hs {
                    h.join().unwrap();
                }
                // Before arena drop: only the COW-cloned heap boxes dropped; the root +
                // arena children wait for arena teardown.
                assert_eq!(arena_drops.load(Ordering::SeqCst), workers);
                drop(shared_root);
                assert_eq!(arena_drops.load(Ordering::SeqCst), workers);
            }
            // After arena drop: 100% of arena payloads dropped.
            assert_eq!(arena_drops.load(Ordering::SeqCst), 1 + workers * per_worker + workers);
            // Escaped paused CAF is still alive and valid!
            assert_eq!(paused_drops.load(Ordering::SeqCst), 0);
            assert_eq!(escaped_caf.as_ref().unwrap().0, format!("caf-{epoch_round}"));
            drop(escaped_caf);
            assert_eq!(paused_drops.load(Ordering::SeqCst), 1);
        }
    }

    #[test]
    fn test_phase_arena_cap_fallback_reclaims_all() {
        let _guard = ARENA_TEST_LOCK.lock().unwrap();
        let drops = Arc::new(AtomicUsize::new(0));
        {
            let _arena = PhaseArena::enter();
            // Simulate reaching the hard cap so new_arena must fall back cleanly to
            // standard freeable heap PerceusPtr allocations without leaking slabs.
            ARENA_TOTAL_BYTES.store(arena_max_total_bytes(false), Ordering::SeqCst);
            let p = PerceusPtr::new_arena((vec![1_i64, 2, 3], DropTracker(drops.clone())));
            assert!(p.is_unique());
            assert!(!p.is_immortal());
            drop(p);
            assert_eq!(drops.load(Ordering::SeqCst), 1);
        }
        assert_eq!(ARENA_TOTAL_BYTES.load(Ordering::SeqCst), 0);
    }

    #[test]
    fn test_phase_arena_process_exit_and_scoped_recycle() {
        let _guard = ARENA_TEST_LOCK.lock().unwrap();
        let startup_drops = Arc::new(AtomicUsize::new(0));
        let heap_drops = Arc::new(AtomicUsize::new(0));
        let scoped_drops = Arc::new(AtomicUsize::new(0));

        let startup_val: PerceusPtr<(String, DropTracker)>;
        {
            let _proc_arena = PhaseArena::enter_process();
            startup_val = PerceusPtr::new_arena((
                String::from("startup-pinned"),
                DropTracker(startup_drops.clone()),
            ));
            assert!(startup_val.is_immortal());

            // Exit process arena (daemon transition): startup slabs stay safely pinned,
            // while subsequent allocations use reclaimable heap PerceusPtr.
            PhaseArena::exit_process();
            {
                let heap_val = PerceusPtr::new_arena((
                    vec![1_i64, 2, 3],
                    DropTracker(heap_drops.clone()),
                ));
                assert!(heap_val.is_unique());
                assert!(!heap_val.is_immortal());
            }
            assert_eq!(heap_drops.load(Ordering::SeqCst), 1);

            // Subsequent scoped arenas allocate, drop 100% of payloads, and recycle slabs
            // without touching the startup-pinned slab.
            for round in 0..2_usize {
                let _scoped = PhaseArena::enter();
                let p = PerceusPtr::new_arena((
                    format!("scoped-{round}"),
                    DropTracker(scoped_drops.clone()),
                ));
                assert!(p.is_immortal());
                assert_eq!(p.0, format!("scoped-{round}"));
                assert_eq!(startup_val.0, "startup-pinned");
            }
            assert_eq!(scoped_drops.load(Ordering::SeqCst), 2);
            // Dropping `_proc_arena` after `exit_process()` must be a clean no-op.
        }
        assert_eq!(startup_val.0, "startup-pinned");
        assert_eq!(startup_drops.load(Ordering::SeqCst), 0);
    }

    #[test]
    fn test_auto_sticky_process_mode_and_exit() {
        let _guard = ARENA_TEST_LOCK.lock().unwrap();
        let local_drops = Arc::new(AtomicUsize::new(0));
        let shared_drops = Arc::new(AtomicUsize::new(0));
        let post_drops = Arc::new(AtomicUsize::new(0));
        {
            let _proc = PhaseArena::enter_process();
            // 1. Single-thread heavy cloning must NOT auto-promote and must drop 100% cleanly.
            {
                let local_only = PerceusPtr::new((String::from("single-thread"), DropTracker(local_drops.clone())));
                let mut clones = Vec::new();
                for _ in 0..24 {
                    clones.push(local_only.clone());
                }
                assert!(!local_only.is_immortal(), "single-thread clones must remain reclaimable");
                drop(clones);
                drop(local_only);
            }
            assert_eq!(local_drops.load(Ordering::SeqCst), 1);

            // 2. Repeated cross-thread sharing across distinct worker stacks promotes to sticky.
            let hot = PerceusPtr::new((String::from("cross-thread-hot"), DropTracker(shared_drops.clone())));
            let hot_raw = hot.as_raw_u8();
            let _first_clone = hot.clone();
            let barrier = Arc::new(std::sync::Barrier::new(4));
            let sync_rounds = (CROSS_STICKY_HITS as usize) + 6;
            let hot_iters = if cfg!(miri) { sync_rounds } else { 1000_usize };
            let mut handles = Vec::new();
            for _ in 0..4 {
                let p = hot.clone();
                let b = barrier.clone();
                handles.push(
                    thread::Builder::new()
                        .stack_size(if cfg!(miri) { 2 * 1024 * 1024 } else { 16 * 1024 * 1024 })
                        .spawn(move || {
                            b.wait();
                            for round in 0..hot_iters {
                                let c = p.clone();
                                std::hint::black_box(&*c);
                                drop(c);
                                // Synchronize the opening rounds so cooperative schedulers
                                // (Miri) deterministically interleave > CROSS_STICKY_HITS times.
                                if round < sync_rounds {
                                    b.wait();
                                }
                            }
                            drop(p);
                        })
                        .unwrap(),
                );
            }
            for h in handles {
                h.join().unwrap();
            }
            assert!(hot.is_immortal(), "multi-thread contended node should auto-promote in process mode");
            drop(_first_clone);
            drop(hot);
            assert_eq!(shared_drops.load(Ordering::SeqCst), 0);
            unsafe { PerceusPtr::<(String, DropTracker)>::drop_unique_raw(hot_raw) };
            assert_eq!(shared_drops.load(Ordering::SeqCst), 1);
            PhaseArena::exit_process();
        }
        // 3. After exit_process(), cross-thread sharing must NOT promote and must drop cleanly.
        {
            let normal = PerceusPtr::new((String::from("reclaimable"), DropTracker(post_drops.clone())));
            let post_iters = if cfg!(miri) { 25_usize } else { 200_usize };
            let mut handles = Vec::new();
            for _ in 0..4 {
                let p = normal.clone();
                handles.push(
                    thread::Builder::new()
                        .stack_size(if cfg!(miri) { 2 * 1024 * 1024 } else { 16 * 1024 * 1024 })
                        .spawn(move || {
                            for _ in 0..post_iters {
                                let c = p.clone();
                                std::hint::black_box(&*c);
                                drop(c);
                            }
                            drop(p);
                        })
                        .unwrap(),
                );
            }
            for h in handles {
                h.join().unwrap();
            }
            assert!(!normal.is_immortal(), "auto-sticky must be disabled after exit_process()");
            drop(normal);
        }
        assert_eq!(post_drops.load(Ordering::SeqCst), 1);
    }

    struct DistinctTidWorker<T: Send + Sync + 'static> {
        main_tid: u32,
        cmd_tx: Option<std::sync::mpsc::Sender<PerceusPtr<T>>>,
        ack_rx: std::sync::mpsc::Receiver<()>,
        handle: Option<thread::JoinHandle<()>>,
        rejected: Vec<(std::sync::mpsc::Sender<PerceusPtr<T>>, thread::JoinHandle<()>)>,
    }

    impl<T: Send + Sync + 'static> DistinctTidWorker<T> {
        fn spawn() -> Self {
            let main_tid = stack_tid_bits();
            let mut rejected = Vec::new();
            let stack_sz = if cfg!(miri) { 2 * 1024 * 1024 } else { 16 * 1024 * 1024 };
            loop {
                let (cmd_tx, cmd_rx) = std::sync::mpsc::channel::<PerceusPtr<T>>();
                let (tid_tx, tid_rx) = std::sync::mpsc::channel::<u32>();
                let (ack_tx, ack_rx) = std::sync::mpsc::channel::<()>();
                let h = thread::Builder::new()
                    .stack_size(stack_sz)
                    .spawn(move || {
                        let _ = tid_tx.send(stack_tid_bits());
                        while let Ok(p) = cmd_rx.recv() {
                            let c = p.clone();
                            std::hint::black_box(&*c);
                            drop(c);
                            drop(p);
                            let _ = ack_tx.send(());
                        }
                    })
                    .unwrap();
                let worker_tid = tid_rx.recv().unwrap();
                if worker_tid != main_tid || rejected.len() >= 16 {
                    assert_ne!(worker_tid, main_tid, "failed to obtain distinct worker stack_tid_bits");
                    return Self {
                        main_tid,
                        cmd_tx: Some(cmd_tx),
                        ack_rx,
                        handle: Some(h),
                        rejected,
                    };
                }
                rejected.push((cmd_tx, h));
            }
        }

        fn run_handoffs(&self, ptr: &PerceusPtr<T>, handoffs: usize) {
            let mut next_is_worker = (ptr.raw_count() & TID_MASK) == self.main_tid;
            let tx = self.cmd_tx.as_ref().unwrap();
            for _ in 0..handoffs {
                if next_is_worker {
                    // `stored_tid == main_tid` here (or already immortal), so cloning
                    // on main does not add a spurious cross-thread handoff.
                    tx.send(ptr.clone()).unwrap();
                    self.ack_rx.recv().unwrap();
                } else {
                    let c = ptr.clone();
                    std::hint::black_box(&*c);
                    drop(c);
                }
                next_is_worker = !next_is_worker;
            }
        }
    }

    impl<T: Send + Sync + 'static> Drop for DistinctTidWorker<T> {
        fn drop(&mut self) {
            self.cmd_tx.take();
            if let Some(h) = self.handle.take() {
                h.join().unwrap();
            }
            for (tx, h) in self.rejected.drain(..) {
                drop(tx);
                h.join().unwrap();
            }
        }
    }

    #[test]
    fn test_auto_sticky_parse_max_promotions() {
        assert_eq!(parse_sticky_max_promotions(None), CROSS_STICKY_DEFAULT_MAX_PROMOTIONS);
        assert_eq!(parse_sticky_max_promotions(Some("0")), 0);
        assert_eq!(parse_sticky_max_promotions(Some("128")), 128);
        assert_eq!(
            parse_sticky_max_promotions(Some("999999999")),
            CROSS_STICKY_HARD_CEILING_PROMOTIONS
        );
        assert_eq!(parse_sticky_max_promotions(Some("")), CROSS_STICKY_DEFAULT_MAX_PROMOTIONS);
        assert_eq!(parse_sticky_max_promotions(Some("-5")), CROSS_STICKY_DEFAULT_MAX_PROMOTIONS);
        assert_eq!(parse_sticky_max_promotions(Some("abc")), CROSS_STICKY_DEFAULT_MAX_PROMOTIONS);
    }

    #[test]
    fn test_auto_sticky_threshold_preserves_transient_pipeline_reclaim() {
        let _guard = ARENA_TEST_LOCK.lock().unwrap();
        let transient_drops = Arc::new(AtomicUsize::new(0));
        let hot_drops = Arc::new(AtomicUsize::new(0));
        {
            let _proc = PhaseArena::enter_process();
            assert!(is_process_sticky());
            assert_eq!(STICKY_PROMOTIONS.load(Ordering::SeqCst), 0);

            let worker = DistinctTidWorker::<(String, DropTracker)>::spawn();

            // Transient pipeline objects handed off up to CROSS_STICKY_HITS times
            // must stay reclaimable, consume zero sticky budget, and drop 100% cleanly.
            for hops in [1_usize, 2, 4, CROSS_STICKY_HITS as usize] {
                let p = PerceusPtr::new((format!("pipeline-{hops}"), DropTracker(transient_drops.clone())));
                let keep = p.clone();
                worker.run_handoffs(&p, hops);
                assert!(
                    !p.is_immortal(),
                    "transient object with {hops} cross-thread handoffs must stay reclaimable"
                );
                assert_eq!(STICKY_PROMOTIONS.load(Ordering::SeqCst), 0);
                drop(keep);
                drop(p);
            }
            assert_eq!(transient_drops.load(Ordering::SeqCst), 4);

            // Crossing CROSS_STICKY_HITS + 1 handoffs promotes exactly once and accounts 1 slot.
            let hot = PerceusPtr::new((String::from("hot-global"), DropTracker(hot_drops.clone())));
            let hot_raw = hot.as_raw_u8();
            let keep = hot.clone();
            worker.run_handoffs(&hot, CROSS_STICKY_HITS as usize);
            assert!(!hot.is_immortal(), "must not promote before CROSS_STICKY_HITS + 1 handoffs");
            worker.run_handoffs(&hot, 1);
            assert!(hot.is_immortal(), "must promote on handoff CROSS_STICKY_HITS + 1");
            assert_eq!(STICKY_PROMOTIONS.load(Ordering::SeqCst), 1);
            drop(keep);
            drop(hot);
            assert_eq!(hot_drops.load(Ordering::SeqCst), 0);
            unsafe { PerceusPtr::<(String, DropTracker)>::drop_unique_raw(hot_raw) };
            assert_eq!(hot_drops.load(Ordering::SeqCst), 1);
            PhaseArena::exit_process();
        }
    }

    #[test]
    fn test_auto_sticky_global_promotion_cap_bounds_promotions_and_reclaims_rest() {
        let _guard = ARENA_TEST_LOCK.lock().unwrap();
        let max_cap = sticky_max_promotions();
        assert!(max_cap >= 2, "test requires default sticky cap >= 2");

        // 1. Sequential cap exhaustion: allow exactly 2 promotions, verify PROCESS_STICKY
        //    automatically disables once reached and all subsequent objects reclaim 100%.
        let drops = Arc::new(AtomicUsize::new(0));
        let mut promoted_raws = Vec::new();
        {
            let _proc = PhaseArena::enter_process();
            assert!(is_process_sticky());
            STICKY_PROMOTIONS.store(max_cap - 2, Ordering::SeqCst);

            let worker = DistinctTidWorker::<(Vec<f64>, DropTracker)>::spawn();
            for i in 0..6_usize {
                let p = PerceusPtr::new((vec![i as f64, -0.0, f64::NAN], DropTracker(drops.clone())));
                let raw = p.as_raw_u8();
                let keep = p.clone();
                worker.run_handoffs(&p, (CROSS_STICKY_HITS as usize) + 2);
                if i < 2 {
                    assert!(p.is_immortal(), "object {i} within remaining budget must promote");
                    promoted_raws.push(raw);
                } else {
                    assert!(!p.is_immortal(), "object {i} after cap exhaustion must remain reclaimable");
                }
                if i == 1 {
                    assert!(!is_process_sticky(), "PROCESS_STICKY must auto-disable at cap");
                    assert_eq!(STICKY_PROMOTIONS.load(Ordering::SeqCst), max_cap);
                }
                drop(keep);
                drop(p);
            }
            // All 4 post-cap objects dropped immediately; only the 2 promoted objects stay pinned.
            assert_eq!(drops.load(Ordering::SeqCst), 4);
            assert_eq!(STICKY_PROMOTIONS.load(Ordering::SeqCst), max_cap);

            // Overflow guard safety invariant MUST still promote even after sticky cap exhaustion.
            let ov_drops = Arc::new(AtomicUsize::new(0));
            let ov = PerceusPtr::new(DropTracker(ov_drops.clone()));
            let ov_raw = ov.as_raw_u8();
            let my_tid = stack_tid_bits();
            unsafe {
                ov.set_raw_count(SHARED_BIT | my_tid | OVERFLOW_GUARD_BIT);
                let c = ov.clone();
                assert!(ov.is_immortal(), "OVERFLOW_GUARD_BIT must remain unconditional after sticky cap");
                drop(c);
                drop(ov);
                assert_eq!(ov_drops.load(Ordering::SeqCst), 0);
                PerceusPtr::<DropTracker>::drop_unique_raw(ov_raw);
            }
            assert_eq!(ov_drops.load(Ordering::SeqCst), 1);
            assert_eq!(STICKY_PROMOTIONS.load(Ordering::SeqCst), max_cap);

            PhaseArena::exit_process();
        }
        for raw in promoted_raws {
            unsafe { PerceusPtr::<(Vec<f64>, DropTracker)>::drop_unique_raw(raw) };
        }
        assert_eq!(drops.load(Ordering::SeqCst), 6);

        // 2. Fresh enter_process() resets the promotion counter cleanly, and a concurrent
        //    multi-thread race for the final single budget slot promotes at most 1 object.
        let race_drops = Arc::new(AtomicUsize::new(0));
        let mut race_promoted_raws = Vec::new();
        {
            let _proc = PhaseArena::enter_process();
            assert!(is_process_sticky());
            assert_eq!(STICKY_PROMOTIONS.load(Ordering::SeqCst), 0);
            STICKY_PROMOTIONS.store(max_cap - 1, Ordering::SeqCst);

            let worker = DistinctTidWorker::<(i64, DropTracker)>::spawn();
            let mut objs = Vec::new();
            let mut keeps = Vec::new();
            for i in 0..4_i64 {
                let p = PerceusPtr::new((i, DropTracker(race_drops.clone())));
                let k = p.clone();
                // Prime each object right to the threshold (`hits == CROSS_STICKY_HITS`)
                // so the very next cross-thread clone races directly on the last budget slot.
                worker.run_handoffs(&p, CROSS_STICKY_HITS as usize);
                assert!(!p.is_immortal());
                objs.push(p);
                keeps.push(k);
            }
            drop(worker);

            // Spawn 4 threads with a barrier so all 4 race simultaneously on distinct objects.
            let barrier = Arc::new(std::sync::Barrier::new(4));
            let stack_sz = if cfg!(miri) { 2 * 1024 * 1024 } else { 16 * 1024 * 1024 };
            let main_tid = stack_tid_bits();
            let mut handles = Vec::new();
            for p in &objs {
                let c = p.clone();
                let b = barrier.clone();
                handles.push(
                    thread::Builder::new()
                        .stack_size(stack_sz)
                        .spawn(move || {
                            let distinct = stack_tid_bits() != main_tid;
                            b.wait();
                            let x = c.clone();
                            std::hint::black_box(&*x);
                            drop(x);
                            drop(c);
                            distinct
                        })
                        .unwrap(),
                );
            }
            let mut distinct_racers = 0_usize;
            for h in handles {
                if h.join().unwrap() {
                    distinct_racers += 1;
                }
            }
            let mut promoted_count = 0_usize;
            for (p, k) in objs.into_iter().zip(keeps.into_iter()) {
                let raw = p.as_raw_u8();
                let imm = p.is_immortal();
                if imm {
                    promoted_count += 1;
                    race_promoted_raws.push(raw);
                }
                drop(k);
                drop(p);
            }
            assert!(
                promoted_count <= 1,
                "concurrent race for 1 remaining budget slot promoted {promoted_count} objects"
            );
            if distinct_racers > 0 {
                assert_eq!(promoted_count, 1, "at least one distinct racer must claim the last slot");
                assert!(!is_process_sticky(), "PROCESS_STICKY must flip false after last slot");
            }
            assert!(STICKY_PROMOTIONS.load(Ordering::SeqCst) <= max_cap);
            assert_eq!(race_drops.load(Ordering::SeqCst), 4 - promoted_count);
            PhaseArena::exit_process();
        }
        for raw in race_promoted_raws {
            unsafe { PerceusPtr::<(i64, DropTracker)>::drop_unique_raw(raw) };
        }
        assert_eq!(race_drops.load(Ordering::SeqCst), 4);
    }

    #[test]
    fn test_cell_lock_multithreaded_contention() {
        let cell = Arc::new(CellLock::new(Vec::<usize>::new()));
        let threads = if cfg!(miri) { 4_usize } else { 8_usize };
        let iters = if cfg!(miri) { 40_usize } else { 2000_usize };
        let mut hs = Vec::new();
        for tid in 0..threads {
            let c = cell.clone();
            hs.push(thread::spawn(move || {
                for i in 0..iters {
                    let mut g = c.lock();
                    g.push(tid * 10000 + i);
                }
            }));
        }
        for h in hs {
            h.join().unwrap();
        }
        assert_eq!(cell.lock().len(), threads * iters);
    }

    #[test]
    fn test_sticky_saturation_promotes_to_sentinel_monotonically() {
        let dropped = Arc::new(AtomicUsize::new(0));
        let p = PerceusPtr::new(DropTracker(dropped.clone()));
        let raw = p.as_raw_u8();
        let my_tid = stack_tid_bits();
        unsafe {
            // Set count just below OVERFLOW_GUARD_BIT and verify promotion to STICKY_SENTINEL.
            let near = SHARED_BIT | my_tid | (OVERFLOW_GUARD_BIT - 1);
            p.set_raw_count(near);
            assert!(!p.is_immortal());
            let c1 = p.clone();
            assert_eq!(p.raw_count(), SHARED_BIT | my_tid | OVERFLOW_GUARD_BIT);
            assert!(!p.is_immortal());

            // Next clone observes OVERFLOW_GUARD_BIT and promotes to STICKY_SENTINEL.
            let c2 = p.clone();
            assert_eq!(p.raw_count(), STICKY_SENTINEL);
            assert!(p.is_immortal());
            assert!(!p.is_unique());
            assert!(!p.mark_immortal());

            // Concurrent inc/dec around STICKY_SENTINEL stay well above STICKY_THRESHOLD.
            inc_raw_u32(raw);
            assert!(dec_shared_raw_u32(raw));
            assert!(p.raw_count() >= STICKY_THRESHOLD);

            drop(c2);
            drop(c1);
            drop(p);
            assert_eq!(dropped.load(Ordering::SeqCst), 0);
            PerceusPtr::<DropTracker>::drop_unique_raw(raw);
        }
        assert_eq!(dropped.load(Ordering::SeqCst), 1);
    }

    #[test]
    fn test_threaded_aliasing_deep_drop_and_drop_panic_no_leak() {
        // Hold &T across clone/drop/mark_immortal.
        let p1 = PerceusPtr::new(42_i64);
        let raw = p1.as_raw_u8();
        let r: &i64 = &*p1;
        let p2 = p1.clone();
        assert_eq!(*r, 42);
        drop(p2);
        assert!(p1.is_unique());
        assert_eq!(*r, 42);
        assert!(p1.mark_immortal());
        assert_eq!(*r, 42);
        drop(p1);
        unsafe {
            PerceusPtr::<i64>::drop_unique_raw(raw);
        }

        // Deep drop chain with shared tail.
        #[allow(dead_code)]
        #[derive(Clone)]
        enum List {
            Nil,
            Cons(i64, DropTracker, PerceusPtr<List>),
        }
        let dropped = Arc::new(AtomicUsize::new(0));
        let depth = if cfg!(miri) { 64 } else { 256 };
        let mut tail = PerceusPtr::new(List::Nil);
        for i in 0..depth {
            tail = PerceusPtr::new(List::Cons(i, DropTracker(dropped.clone()), tail));
        }
        let shared = tail.clone();
        let mut head = tail;
        for i in 0..16 {
            head = PerceusPtr::new(List::Cons(1000 + i, DropTracker(dropped.clone()), head));
        }
        drop(head);
        assert_eq!(dropped.load(Ordering::SeqCst), 16);
        drop(shared);
        assert_eq!(dropped.load(Ordering::SeqCst), (depth as usize) + 16);

        // Drop panic must deallocate box without leaking.
        struct PanicDrop(String);
        impl Drop for PanicDrop {
            fn drop(&mut self) {
                panic!("threaded drop boom: {}", self.0);
            }
        }
        let pd = PerceusPtr::new(PanicDrop(String::from("box")));
        assert!(std::panic::catch_unwind(std::panic::AssertUnwindSafe(move || drop(pd))).is_err());
    }

    #[test]
    fn test_threaded_lazy_thunk_clone_panic_and_waiter_recovery() {
        #[derive(Debug)]
        struct FlakyClone {
            val: i64,
            fail: Arc<AtomicUsize>,
        }
        impl Clone for FlakyClone {
            fn clone(&self) -> Self {
                if self.fail.fetch_add(1, Ordering::SeqCst) == 0 {
                    panic!("threaded clone failed once");
                }
                Self {
                    val: self.val,
                    fail: self.fail.clone(),
                }
            }
        }
        let fail = Arc::new(AtomicUsize::new(0));
        let fail_c = fail.clone();
        let lazy = Arc::new(LazyThunk::new(move || FlakyClone {
            val: 88,
            fail: fail_c.clone(),
        }));
        assert!(std::panic::catch_unwind(std::panic::AssertUnwindSafe(|| lazy.force())).is_err());
        let mut hs = Vec::new();
        for _ in 0..3 {
            let l = lazy.clone();
            hs.push(thread::spawn(move || assert_eq!(l.force().val, 88)));
        }
        for h in hs {
            h.join().unwrap();
        }
    }

    #[test]
    fn test_threaded_phase_arena_drop_panic_no_leak() {
        let _guard = ARENA_TEST_LOCK.lock().unwrap();
        struct PanicPayload(String);
        impl Drop for PanicPayload {
            fn drop(&mut self) {
                panic!("threaded arena drop boom: {}", self.0);
            }
        }
        let res = std::panic::catch_unwind(std::panic::AssertUnwindSafe(|| {
            let _arena = PhaseArena::enter();
            let _p = PerceusPtr::new_arena(PanicPayload(String::from("slab")));
        }));
        assert!(res.is_err());
        assert_eq!(ARENA_TOTAL_BYTES.load(Ordering::SeqCst), 0);
    }

    #[test]
    fn test_threaded_phase_arena_drop_panic_runs_all_remaining_destructors() {
        let _guard = ARENA_TEST_LOCK.lock().unwrap();

        struct PanicPayload {
            tag: &'static str,
            _buf: String,
            _track: DropTracker,
        }
        impl Drop for PanicPayload {
            fn drop(&mut self) {
                panic!("threaded arena panic: {}", self.tag);
            }
        }

        // 1. Single-chunk multi-allocation with two panics interleaved with Strings/Vecs.
        let drops = Arc::new(AtomicUsize::new(0));
        let res = std::panic::catch_unwind(std::panic::AssertUnwindSafe(|| {
            let _arena = PhaseArena::enter();
            let _early_str = PerceusPtr::new_arena((String::from("early-0"), DropTracker(drops.clone())));
            let _early_vec = PerceusPtr::new_arena((vec![1_i64, 2, 3, 4], DropTracker(drops.clone())));
            let _panic_1 = PerceusPtr::new_arena(PanicPayload {
                tag: "older-panic",
                _buf: String::from("buf-1"),
                _track: DropTracker(drops.clone()),
            });
            let _mid_str = PerceusPtr::new_arena((String::from("mid"), DropTracker(drops.clone())));
            let _panic_2 = PerceusPtr::new_arena(PanicPayload {
                tag: "newer-panic",
                _buf: String::from("buf-2"),
                _track: DropTracker(drops.clone()),
            });
            let _late_str = PerceusPtr::new_arena((String::from("late"), DropTracker(drops.clone())));
        }));
        let err = res.expect_err("threaded arena drop must propagate first panic");
        let msg = err
            .downcast_ref::<String>()
            .map(String::as_str)
            .unwrap_or("");
        assert_eq!(msg, "threaded arena panic: newer-panic");
        assert_eq!(drops.load(Ordering::SeqCst), 6);
        assert_eq!(ARENA_TOTAL_BYTES.load(Ordering::SeqCst), 0);

        // 2. Multi-thread multi-chunk panic cleanup: two worker threads create separate drop chunks.
        let mt_drops = Arc::new(AtomicUsize::new(0));
        let res_mt = std::panic::catch_unwind(std::panic::AssertUnwindSafe(|| {
            let _arena = PhaseArena::enter();
            let mut hs = Vec::new();
            for tid in 0..2_usize {
                let d = mt_drops.clone();
                hs.push(thread::spawn(move || {
                    let _early = PerceusPtr::new_arena((format!("t{tid}-early"), DropTracker(d.clone())));
                    let _panic = PerceusPtr::new_arena(PanicPayload {
                        tag: if tid == 0 { "t0-panic" } else { "t1-panic" },
                        _buf: format!("t{tid}-buf"),
                        _track: DropTracker(d.clone()),
                    });
                    let _late = PerceusPtr::new_arena((format!("t{tid}-late"), DropTracker(d.clone())));
                }));
            }
            for h in hs {
                h.join().unwrap();
            }
        }));
        assert!(res_mt.is_err());
        assert_eq!(mt_drops.load(Ordering::SeqCst), 6);
        assert_eq!(ARENA_TOTAL_BYTES.load(Ordering::SeqCst), 0);

        // 3. Single-thread chunk-overflow (> ARENA_DROP_CHUNK_CAP) multi-chunk panic cleanup.
        let overflow_drops = Arc::new(AtomicUsize::new(0));
        let fillers = ARENA_DROP_CHUNK_CAP + 4;
        let res_ov = std::panic::catch_unwind(std::panic::AssertUnwindSafe(|| {
            let _arena = PhaseArena::enter();
            let _c0_early = PerceusPtr::new_arena((String::from("c0-early"), DropTracker(overflow_drops.clone())));
            let _c0_panic = PerceusPtr::new_arena(PanicPayload {
                tag: "c0-panic",
                _buf: String::from("c0-buf"),
                _track: DropTracker(overflow_drops.clone()),
            });
            for _ in 0..fillers {
                let _fill = PerceusPtr::new_arena(DropTracker(overflow_drops.clone()));
            }
            let _c1_early = PerceusPtr::new_arena((String::from("c1-early"), DropTracker(overflow_drops.clone())));
            let _c1_panic = PerceusPtr::new_arena(PanicPayload {
                tag: "c1-panic",
                _buf: String::from("c1-buf"),
                _track: DropTracker(overflow_drops.clone()),
            });
            let _c1_late = PerceusPtr::new_arena((String::from("c1-late"), DropTracker(overflow_drops.clone())));
        }));
        let err_ov = res_ov.expect_err("multi-chunk overflow panic must propagate");
        let msg_ov = err_ov
            .downcast_ref::<String>()
            .map(String::as_str)
            .unwrap_or("");
        assert_eq!(msg_ov, "threaded arena panic: c1-panic");
        assert_eq!(overflow_drops.load(Ordering::SeqCst), fillers + 5);
        assert_eq!(ARENA_TOTAL_BYTES.load(Ordering::SeqCst), 0);
    }

    #[test]
    fn test_threaded_perceus_ptr_ieee754_partial_eq_and_partial_ord() {
        let p_nan = PerceusPtr::new(f64::NAN);
        let p_nan_clone = p_nan.clone();
        assert!(PerceusPtr::ptr_eq(&p_nan, &p_nan_clone));
        assert_ne!(p_nan, p_nan);
        assert_ne!(p_nan, p_nan_clone);
        assert_eq!(p_nan.partial_cmp(&p_nan), None);
        assert_eq!(p_nan.partial_cmp(&p_nan_clone), None);

        let v_nan = PerceusPtr::new(vec![1.0_f64, f64::NAN]);
        let v_nan_clone = v_nan.clone();
        assert!(PerceusPtr::ptr_eq(&v_nan, &v_nan_clone));
        assert_ne!(v_nan, v_nan);
        assert_ne!(v_nan, v_nan_clone);

        let p_neg_zero = PerceusPtr::new(-0.0_f64);
        let p_pos_zero = PerceusPtr::new(0.0_f64);
        assert_eq!(p_neg_zero, p_pos_zero);
        assert_eq!(p_neg_zero.partial_cmp(&p_pos_zero), Some(std::cmp::Ordering::Equal));

        let p_inf = PerceusPtr::new(f64::INFINITY);
        let p_ninf = PerceusPtr::new(f64::NEG_INFINITY);
        assert_eq!(p_inf, p_inf.clone());
        assert_eq!(p_ninf, p_ninf.clone());
        assert!(p_ninf < p_inf);
        assert_ne!(p_inf, p_nan);
        assert_eq!(p_inf.partial_cmp(&p_nan), None);

        // ZST and over-aligned sanity.
        #[repr(align(64))]
        #[derive(Clone, Debug, PartialEq)]
        struct Align64(i64);
        let z = PerceusPtr::new(());
        assert_eq!(z, z.clone());
        let a = PerceusPtr::new(Align64(7));
        assert_eq!(a, a.clone());
    }

    #[test]
    fn test_threaded_lazy_cell_and_thunk_reentrant_force_and_non_clone_into_value() {
        use std::sync::Weak;

        type ReentrantCell = LazyCell<Box<dyn Fn() -> ReentrantVal + Send + Sync>, ReentrantVal>;

        struct ReentrantVal {
            n: i64,
            cell: Weak<ReentrantCell>,
            reenter: Arc<std::sync::atomic::AtomicBool>,
        }
        impl Clone for ReentrantVal {
            fn clone(&self) -> Self {
                if self.reenter.swap(false, Ordering::AcqRel) {
                    let nested = self.cell.upgrade().unwrap().force(|f| f());
                    assert_eq!(nested.n, self.n);
                }
                Self {
                    n: self.n,
                    cell: self.cell.clone(),
                    reenter: self.reenter.clone(),
                }
            }
        }

        // 1. LazyCell reentrant force() inside Ready T::clone() must never deadlock.
        let evals = Arc::new(AtomicUsize::new(0));
        let reenter = Arc::new(std::sync::atomic::AtomicBool::new(false));
        let evals_c = evals.clone();
        let reenter_c = reenter.clone();
        let cell: Arc<ReentrantCell> = Arc::new_cyclic(|weak| {
            let weak_c = weak.clone();
            LazyCell::new(Box::new(move || {
                evals_c.fetch_add(1, Ordering::SeqCst);
                ReentrantVal {
                    n: 55,
                    cell: weak_c.clone(),
                    reenter: reenter_c.clone(),
                }
            }) as Box<dyn Fn() -> ReentrantVal + Send + Sync>)
        });
        assert_eq!(cell.force(|f| f()).n, 55);
        reenter.store(true, Ordering::Release);
        let mut hs = Vec::new();
        for _ in 0..3 {
            let c = cell.clone();
            hs.push(thread::spawn(move || assert_eq!(c.force(|f| f()).n, 55)));
        }
        assert_eq!(cell.force(|f| f()).n, 55);
        for h in hs {
            h.join().unwrap();
        }
        assert_eq!(evals.load(Ordering::SeqCst), 1);

        // 2. LazyThunk reentrant force() inside Ready T::clone() must never deadlock.
        struct ReentrantThunkVal {
            n: i64,
            thunk: Weak<LazyThunk<ReentrantThunkVal>>,
            reenter: Arc<std::sync::atomic::AtomicBool>,
        }
        impl Clone for ReentrantThunkVal {
            fn clone(&self) -> Self {
                if self.reenter.swap(false, Ordering::AcqRel) {
                    let nested = self.thunk.upgrade().unwrap().force();
                    assert_eq!(nested.n, self.n);
                }
                Self {
                    n: self.n,
                    thunk: self.thunk.clone(),
                    reenter: self.reenter.clone(),
                }
            }
        }
        let t_evals = Arc::new(AtomicUsize::new(0));
        let t_reenter = Arc::new(std::sync::atomic::AtomicBool::new(false));
        let te = t_evals.clone();
        let tr = t_reenter.clone();
        let thunk: Arc<LazyThunk<ReentrantThunkVal>> = Arc::new_cyclic(|weak| {
            let weak_c = weak.clone();
            LazyThunk::new(move || {
                te.fetch_add(1, Ordering::SeqCst);
                ReentrantThunkVal {
                    n: 88,
                    thunk: weak_c.clone(),
                    reenter: tr.clone(),
                }
            })
        });
        assert_eq!(thunk.force().n, 88);
        t_reenter.store(true, Ordering::Release);
        assert_eq!(thunk.force().n, 88);
        assert_eq!(t_evals.load(Ordering::SeqCst), 1);

        // 3. Reentrant force() inside LazyThunk F::drop cleanly observes Ready without deadlock.
        struct ObserveThunkOnDrop(Weak<LazyThunk<i64>>, Arc<AtomicUsize>);
        impl Drop for ObserveThunkOnDrop {
            fn drop(&mut self) {
                assert_eq!(self.0.upgrade().unwrap().force(), 42);
                self.1.fetch_add(1, Ordering::SeqCst);
            }
        }
        let obs = Arc::new(AtomicUsize::new(0));
        let obs_c = obs.clone();
        let thunk_drop: Arc<LazyThunk<i64>> = Arc::new_cyclic(|weak| {
            let guard = ObserveThunkOnDrop(weak.clone(), obs_c);
            LazyThunk::new(move || {
                let _keep = &guard;
                42_i64
            })
        });
        assert_eq!(thunk_drop.force(), 42);
        assert_eq!(obs.load(Ordering::SeqCst), 1);

        // 4. LazyThunk::into_value works on non-Clone types (no spurious T: Clone bound) and Ready thunks.
        #[allow(dead_code)]
        struct NonClone(String, DropTracker);
        let nc_drops = Arc::new(AtomicUsize::new(0));
        let nc_d = nc_drops.clone();
        let nc_thunk = LazyThunk::new(move || NonClone(String::from("unique"), DropTracker(nc_d.clone())));
        let nc_val = nc_thunk.into_value();
        assert_eq!(nc_val.0, "unique");
        assert_eq!(nc_drops.load(Ordering::SeqCst), 0);
        drop(nc_val);
        assert_eq!(nc_drops.load(Ordering::SeqCst), 1);

        // Already-Ready LazyThunk::into_value moves out without double-drop or leak.
        let ready_drops = Arc::new(AtomicUsize::new(0));
        let rd = ready_drops.clone();
        let ready_thunk = LazyThunk::new(move || (String::from("memo"), DropTracker(rd.clone())));
        let first_clone = ready_thunk.force();
        assert_eq!(first_clone.0, "memo");
        drop(first_clone);
        assert_eq!(ready_drops.load(Ordering::SeqCst), 1);
        let moved = ready_thunk.into_value();
        assert_eq!(moved.0, "memo");
        assert_eq!(ready_drops.load(Ordering::SeqCst), 1);
        drop(moved);
        assert_eq!(ready_drops.load(Ordering::SeqCst), 2);
    }

    #[test]
    fn test_st_cell_basic_and_panic_recovery() {
        let cell = STCell::new(vec![1_i64, 2]);
        {
            let mut g = cell.lock();
            g.push(3);
        }
        assert_eq!(*cell.lock(), vec![1, 2, 3]);
        let res = std::panic::catch_unwind(std::panic::AssertUnwindSafe(|| {
            let mut g = cell.lock();
            g.push(4);
            panic!("intentional unwind");
        }));
        assert!(res.is_err());
        assert_eq!(*cell.lock(), vec![1, 2, 3, 4]);
    }

    #[test]
    fn test_st_cell_cross_thread_st_global_safety() {
        // ST Global (`Control.Monad.ST.Global.toEffect`) can legally create an STArray/STRef
        // on one Aff worker thread and mutate it on another. Verify lock safety across threads.
        let cell = Arc::new(STCell::new(Vec::<i64>::new()));
        let iters = if cfg!(miri) { 40_i64 } else { 2000_i64 };
        let mut handles = Vec::new();
        for t in 0..4_i64 {
            let c = cell.clone();
            handles.push(thread::spawn(move || {
                for i in 0..iters {
                    c.lock().push(t * 10000 + i);
                }
            }));
        }
        for h in handles {
            h.join().unwrap();
        }
        assert_eq!(cell.lock().len(), (4 * iters) as usize);
    }

    #[test]
    fn test_task_scope_parallel_recycle_lazy_and_unwind() {
        let _guard = ARENA_TEST_LOCK.lock().unwrap();
        let drops = Arc::new(AtomicUsize::new(0));
        let lazy_drops = Arc::new(AtomicUsize::new(0));
        let lazy = Arc::new(LazyCell::new({
            let ld = lazy_drops.clone();
            move || PerceusPtr::new_arena((String::from("from-lazy"), DropTracker(ld.clone())))
        }));

        // Run 8 worker threads x 20 tasks each in parallel, verifying:
        // 1. Slabs recycle in O(1) (identical base address across consecutive tasks)
        // 2. 100% of arena payloads drop cleanly at each task boundary
        // 3. Re-entrant task_scope() is a safe no-op
        // 4. LazyCell::force inside task_scope() pauses the arena so memoized values survive
        // 5. Panic unwind still runs all drops and resets task_depth cleanly
        let threads = if cfg!(miri) { 4_usize } else { 8_usize };
        let rounds = if cfg!(miri) { 4_usize } else { 20_usize };
        let nodes_per_round = if cfg!(miri) { 8_usize } else { 32_usize };
        let mut handles = Vec::new();
        for tid in 0..threads {
            let d = drops.clone();
            let lz = lazy.clone();
            handles.push(thread::spawn(move || {
                let mut first_base = 0usize;
                for round in 0..rounds {
                    let _task = PhaseArena::task_scope();
                    let _nested = PhaseArena::task_scope();
                    let p0 = PerceusPtr::new_arena((format!("t{tid}-r{round}"), DropTracker(d.clone())));
                    assert!(p0.is_immortal());
                    let addr = p0.as_raw_u8().addr();
                    if round == 0 {
                        first_base = addr;
                    } else {
                        assert_eq!(addr, first_base, "task_scope must recycle slab 0 in O(1)");
                    }
                    for i in 0..nodes_per_round {
                        let _n = PerceusPtr::new_arena((vec![i; 4], DropTracker(d.clone())));
                    }
                    let lv = lz.force(|f| f());
                    assert!(!lv.is_immortal(), "LazyCell::force must pause task_scope");
                    assert_eq!(lv.0, "from-lazy");
                }
                let unwind_res = std::panic::catch_unwind(std::panic::AssertUnwindSafe(|| {
                    let _task = PhaseArena::task_scope();
                    let _p = PerceusPtr::new_arena((String::from("unwind"), DropTracker(d.clone())));
                    panic!("expected task unwind");
                }));
                assert!(unwind_res.is_err());
                // After unwind, task_scope must still work cleanly on the same thread.
                {
                    let _task = PhaseArena::task_scope();
                    let p = PerceusPtr::new_arena((String::from("after-unwind"), DropTracker(d.clone())));
                    assert!(p.is_immortal());
                }
            }));
        }
        for h in handles {
            h.join().unwrap();
        }
        assert_eq!(drops.load(Ordering::SeqCst), threads * (rounds * (nodes_per_round + 1) + 2));
        // LazyCell memoized value survived all task scopes and drops cleanly once lazy drops.
        assert_eq!(lazy_drops.load(Ordering::SeqCst), 0);
        let check = lazy.force(|f| f());
        assert_eq!(check.0, "from-lazy");
        drop(check);
        drop(lazy);
        assert_eq!(lazy_drops.load(Ordering::SeqCst), 1);
        assert_eq!(ACTIVE_ARENA_STATE.load(Ordering::SeqCst) & TASK_COUNT_MASK, 0);
    }

    #[test]
    fn stack_tid_bits_invariant_across_recursion_and_threads() {
        #[inline(never)]
        fn check_deep(depth: usize, expected: u32, p: &PerceusPtr<u64>) {
            let mut buf = [0u8; 8192];
            std::hint::black_box(&mut buf);
            assert_eq!(stack_tid_bits(), expected, "stack_tid_bits drifted at depth {depth}");
            let c = p.clone();
            assert!(!c.is_immortal(), "single-thread clone promoted to sticky at depth {depth}");
            drop(c);
            if depth > 0 {
                check_deep(depth - 1, expected, p);
            }
        }

        let threads = if cfg!(miri) { 2 } else { 16 };
        let depth = if cfg!(miri) { 2 } else { 40 };
        let mut handles = Vec::new();
        for _ in 0..threads {
            handles.push(thread::Builder::new().stack_size(8 * 1024 * 1024).spawn(move || {
                let expected = stack_tid_bits();
                let p = PerceusPtr::new(42u64);
                let _keep = p.clone(); // transition to SHARED_BIT with owner TID
                check_deep(depth, expected, &p);
                assert!(!p.is_immortal(), "single-thread ptr must stay non-immortal");
                expected
            }).unwrap());
        }
        let mut seen = std::collections::HashSet::new();
        for h in handles {
            seen.insert(h.join().unwrap());
        }
        assert!(seen.len() >= 2, "distinct worker threads must produce distinct stack_tid_bits tags");
    }

    #[test]
    fn test_post_cap_cross_thread_fast_path_preserves_multitype_soundness() {
        let _guard = ARENA_TEST_LOCK.lock().unwrap();
        #[derive(Clone)]
        enum Payload {
            Num(f64),
            Rec { tag: i64, flag: bool, name: String },
        }

        let max_cap = sticky_max_promotions();
        let drops = Arc::new(AtomicUsize::new(0));
        {
            let _proc = PhaseArena::enter_process();
            // Create a pre-cap shared object that carries creator TID_MASK bits, then
            // exhaust the sticky cap so PROCESS_STICKY flips false while creator TID remains.
            let pre_cap = PerceusPtr::new((
                Payload::Rec {
                    tag: 7,
                    flag: true,
                    name: String::from("pre-cap"),
                },
                DropTracker(drops.clone()),
            ));
            let pre_keep = pre_cap.clone();
            let pre_tid = pre_cap.raw_count() & TID_MASK;

            STICKY_PROMOTIONS.store(max_cap, Ordering::SeqCst);
            PROCESS_STICKY.store(false, Ordering::SeqCst);

            let post_num = PerceusPtr::new((Payload::Num(-0.0), DropTracker(drops.clone())));
            let post_nan = PerceusPtr::new((Payload::Num(f64::NAN), DropTracker(drops.clone())));
            let post_keep = post_num.clone();
            assert_eq!(post_num.raw_count() & TID_MASK, 0, "post-cap first clone skips TID tagging");

            let iters = if cfg!(miri) { 12_usize } else { 400_usize };
            let mut handles = Vec::new();
            for _ in 0..4 {
                let p1 = pre_cap.clone();
                let p2 = post_num.clone();
                let p3 = post_nan.clone();
                handles.push(
                    thread::Builder::new()
                        .stack_size(if cfg!(miri) { 2 * 1024 * 1024 } else { 16 * 1024 * 1024 })
                        .spawn(move || {
                            for _ in 0..iters {
                                let c1 = p1.clone();
                                let c2 = p2.clone();
                                let c3 = p3.clone();
                                match &c1.0 {
                                    Payload::Rec { tag, flag, name } => {
                                        assert_eq!(*tag, 7);
                                        assert!(*flag);
                                        assert_eq!(name, "pre-cap");
                                    }
                                    _ => unreachable!(),
                                }
                                match c2.0 {
                                    Payload::Num(x) => assert!(x == 0.0 && x.is_sign_negative()),
                                    _ => unreachable!(),
                                }
                                match c3.0 {
                                    Payload::Num(x) => assert!(x.is_nan()),
                                    _ => unreachable!(),
                                }
                                drop(c3);
                                drop(c2);
                                drop(c1);
                            }
                        })
                        .unwrap(),
                );
            }
            for h in handles {
                h.join().unwrap();
            }
            assert!(!pre_cap.is_immortal());
            assert_eq!(pre_cap.raw_count() & TID_MASK, pre_tid, "post-cap fast path must not mutate TID_MASK");
            assert!(!post_num.is_immortal());
            assert!(!post_nan.is_immortal());
            drop(pre_keep);
            drop(pre_cap);
            drop(post_keep);
            drop(post_num);
            drop(post_nan);
            assert_eq!(drops.load(Ordering::SeqCst), 3);
            PhaseArena::exit_process();
        }
    }

    #[test]
    fn test_inc_raw_u32_promoted_fires_once_and_dealloc_raw_box() {
        let _guard = ARENA_TEST_LOCK.lock().unwrap();
        let drops = Arc::new(AtomicUsize::new(0));
        let raw_promoted: *mut u8;
        {
            let _proc = PhaseArena::enter_process();
            let p = PerceusPtr::new((String::from("sticky-child"), -0.0_f64, DropTracker(drops.clone())));
            let keep = p.clone();
            raw_promoted = p.as_raw_u8();
            let worker = DistinctTidWorker::<(String, f64, DropTracker)>::spawn();
            worker.run_handoffs(&p, CROSS_STICKY_HITS as usize);
            assert!(!p.is_immortal());
            // Next cross-thread clone via inc_raw_u32_promoted must return true exactly once.
            let raw_addr = raw_promoted as usize;
            let main_tid = stack_tid_bits();
            let mut promoted_hits = 0usize;
            for _ in 0..8 {
                let h = std::thread::spawn(move || {
                    let t = stack_tid_bits();
                    if t == main_tid {
                        return None;
                    }
                    let did = unsafe { inc_raw_u32_promoted(raw_addr as *mut u8) };
                    let _ = unsafe { dec_shared_raw_u32(raw_addr as *mut u8) };
                    Some(did)
                });
                if let Some(did) = h.join().unwrap() {
                    if did {
                        promoted_hits += 1;
                    }
                }
            }
            assert!(promoted_hits <= 1);
            if p.is_immortal() {
                assert_eq!(promoted_hits, 1);
                // Subsequent calls on immortal pointer must return false.
                assert!(!unsafe { inc_raw_u32_promoted(raw_promoted) });
            }
            drop(worker);
            drop(keep);
            drop(p);
            PhaseArena::exit_process();
        }
        // Reclaim promoted allocation via direct manual payload drop + dealloc_raw_box.
        if drops.load(Ordering::SeqCst) == 0 {
            unsafe {
                let data_ptr = raw_promoted.add(PerceusPtr::<(String, f64, DropTracker)>::data_offset() as usize)
                    as *mut (String, f64, DropTracker);
                std::ptr::drop_in_place(data_ptr);
                dealloc_raw_box(raw_promoted, PerceusPtr::<(String, f64, DropTracker)>::box_layout());
            }
        }
        assert_eq!(drops.load(Ordering::SeqCst), 1);
    }
}
