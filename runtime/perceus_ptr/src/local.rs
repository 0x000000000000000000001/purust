use std::ptr::NonNull;
use std::alloc::{alloc, dealloc, Layout};
use std::cell::{Cell, RefCell, RefMut, UnsafeCell};
use std::mem::{ManuallyDrop, MaybeUninit};
use std::ops::{Deref, DerefMut};
use std::sync::OnceLock;

/// Single-threaded builds never contend across threads, so process-sticky freezing is unnecessary.
#[inline(always)]
pub fn is_process_sticky() -> bool {
    false
}

/// Single-threaded interior-mutable lock matching the threaded `Mutex` API.
pub struct CellLock<T>(RefCell<T>);

pub type CellLockGuard<'a, T> = RefMut<'a, T>;

impl<T> CellLock<T> {
    #[inline(always)]
    pub fn new(value: T) -> Self {
        Self(RefCell::new(value))
    }

    #[inline(always)]
    pub fn lock(&self) -> CellLockGuard<'_, T> {
        self.0.borrow_mut()
    }
}

/// Zero-overhead interior-mutable cell dedicated to rank-2 `ST` state (`STArray`, `STRef`).
/// Debug builds guard against reentrant borrows; release builds compile to raw pointer access.
pub struct STCell<T> {
    value: UnsafeCell<T>,
    #[cfg(debug_assertions)]
    borrowed: Cell<bool>,
}

pub struct STCellGuard<'a, T> {
    cell: &'a STCell<T>,
}

impl<T> Deref for STCellGuard<'_, T> {
    type Target = T;
    #[inline(always)]
    fn deref(&self) -> &T {
        unsafe { &*self.cell.value.get() }
    }
}

impl<T> DerefMut for STCellGuard<'_, T> {
    #[inline(always)]
    fn deref_mut(&mut self) -> &mut T {
        unsafe { &mut *self.cell.value.get() }
    }
}

impl<T> Drop for STCellGuard<'_, T> {
    #[inline(always)]
    fn drop(&mut self) {
        #[cfg(debug_assertions)]
        self.cell.borrowed.set(false);
    }
}

impl<T> STCell<T> {
    #[inline(always)]
    pub fn new(value: T) -> Self {
        Self {
            value: UnsafeCell::new(value),
            #[cfg(debug_assertions)]
            borrowed: Cell::new(false),
        }
    }

    #[inline(always)]
    pub fn lock(&self) -> STCellGuard<'_, T> {
        #[cfg(debug_assertions)]
        {
            assert!(!self.borrowed.replace(true), "STCell: reentrant borrow");
        }
        STCellGuard { cell: self }
    }
}

enum LocalLazyState<F, T> {
    Pending(F),
    Evaluating,
    Ready(T),
}

/// Single-threaded lazy memoization cell (zero mutex/condvar syscalls).
pub struct LazyCell<F, T>(RefCell<LocalLazyState<F, T>>);

impl<F, T> LazyCell<F, T> {
    #[inline(always)]
    pub fn new(init: F) -> Self {
        Self(RefCell::new(LocalLazyState::Pending(init)))
    }

    #[inline]
    pub fn force(&self, eval: impl FnOnce(&F) -> T) -> T
    where
        T: Clone,
    {
        {
            let state = self.0.borrow();
            match &*state {
                LocalLazyState::Ready(value) => return value.clone(),
                LocalLazyState::Evaluating => {
                    drop(state);
                    panic!("Data.Lazy.force: reentrant evaluation");
                }
                LocalLazyState::Pending(_) => {}
            }
        }
        let mut state = self.0.borrow_mut();
        match &*state {
            LocalLazyState::Ready(_) => {
                drop(state);
                if let LocalLazyState::Ready(value) = &*self.0.borrow() {
                    return value.clone();
                }
                unreachable!()
            }
            LocalLazyState::Evaluating => {
                drop(state);
                panic!("Data.Lazy.force: reentrant evaluation");
            }
            LocalLazyState::Pending(_) => {
                let LocalLazyState::Pending(callback) =
                    std::mem::replace(&mut *state, LocalLazyState::Evaluating)
                else {
                    unreachable!()
                };
                drop(state);
                struct Restore<'a, F, T>(&'a RefCell<LocalLazyState<F, T>>, Option<F>);
                impl<F, T> Drop for Restore<'_, F, T> {
                    fn drop(&mut self) {
                        if let Some(cb) = self.1.take() {
                            *self.0.borrow_mut() = LocalLazyState::Pending(cb);
                        }
                    }
                }
                let mut guard = Restore(&self.0, Some(callback));
                let value = {
                    let _pause = PauseArenaGuard::new();
                    eval(guard.1.as_ref().unwrap())
                };
                let memo = value.clone();
                *self.0.borrow_mut() = LocalLazyState::Ready(memo);
                let cb = guard.1.take();
                drop(cb);
                value
            }
        }
    }
}

const LAZY_THUNK_PENDING: u8 = 0;
const LAZY_THUNK_EVALUATING: u8 = 1;
const LAZY_THUNK_READY: u8 = 2;
const LAZY_THUNK_EMPTY: u8 = 3;

struct InlineThunk<T> {
    storage: UnsafeCell<[MaybeUninit<u64>; 4]>,
    call: unsafe fn(*const u8) -> T,
    drop_fn: unsafe fn(*mut u8),
}

impl<T> InlineThunk<T> {
    #[inline(always)]
    fn new<F: Fn() -> T + 'static>(f: F) -> Self {
        let mut storage = UnsafeCell::new([MaybeUninit::<u64>::uninit(); 4]);
        if std::mem::size_of::<F>() <= std::mem::size_of::<[u64; 4]>()
            && std::mem::align_of::<F>() <= std::mem::align_of::<u64>()
        {
            unsafe {
                std::ptr::write(storage.get_mut().as_mut_ptr() as *mut F, f);
            }
            unsafe fn call_inline<F: Fn() -> T, T>(ptr: *const u8) -> T {
                unsafe { (&*(ptr as *const F))() }
            }
            unsafe fn drop_inline<F>(ptr: *mut u8) {
                unsafe { std::ptr::drop_in_place(ptr as *mut F) }
            }
            Self {
                storage,
                call: call_inline::<F, T>,
                drop_fn: drop_inline::<F>,
            }
        } else {
            let boxed: *mut F = Box::into_raw(Box::new(f));
            unsafe {
                std::ptr::write(storage.get_mut().as_mut_ptr() as *mut *mut F, boxed);
            }
            unsafe fn call_boxed<F: Fn() -> T, T>(ptr: *const u8) -> T {
                unsafe { (&**(ptr as *const *mut F))() }
            }
            unsafe fn drop_boxed<F>(ptr: *mut u8) {
                unsafe { drop(Box::from_raw(*(ptr as *mut *mut F))) }
            }
            Self {
                storage,
                call: call_boxed::<F, T>,
                drop_fn: drop_boxed::<F>,
            }
        }
    }
}

union LocalThunkPayload<T> {
    thunk: ManuallyDrop<InlineThunk<T>>,
    ready: ManuallyDrop<T>,
}

/// Single-threaded inline-SBO lazy thunk cell (one allocation with outer `Rc`, zero `RefCell`).
pub struct LazyThunk<T> {
    state: Cell<u8>,
    payload: UnsafeCell<LocalThunkPayload<T>>,
}

impl<T> LazyThunk<T> {
    #[inline(always)]
    pub fn new<F: Fn() -> T + 'static>(f: F) -> Self {
        Self {
            state: Cell::new(LAZY_THUNK_PENDING),
            payload: UnsafeCell::new(LocalThunkPayload {
                thunk: ManuallyDrop::new(InlineThunk::new(f)),
            }),
        }
    }

    #[inline(always)]
    pub fn force(&self) -> T
    where
        T: Clone,
    {
        let st = self.state.get();
        if st == LAZY_THUNK_READY {
            return unsafe { (&*(*self.payload.get()).ready).clone() };
        }
        self.force_pending(st)
    }

    #[inline]
    fn force_pending(&self, st: u8) -> T
    where
        T: Clone,
    {
        if st == LAZY_THUNK_EVALUATING {
            panic!("Data.Lazy.force: reentrant evaluation");
        }
        if st != LAZY_THUNK_PENDING {
            panic!("Data.Lazy.force: invalid state");
        }
        self.state.set(LAZY_THUNK_EVALUATING);
        struct Restore<'a>(&'a Cell<u8>);
        impl Drop for Restore<'_> {
            #[inline]
            fn drop(&mut self) {
                self.0.set(LAZY_THUNK_PENDING);
            }
        }
        let guard = Restore(&self.state);
        let (call, storage_ptr) = unsafe {
            let thunk_ptr = std::ptr::addr_of!((*self.payload.get()).thunk) as *const InlineThunk<T>;
            ((*thunk_ptr).call, (*thunk_ptr).storage.get() as *const u8)
        };
        let value = {
            let _pause = PauseArenaGuard::new();
            unsafe { call(storage_ptr) }
        };
        let memo = value.clone();
        std::mem::forget(guard);
        self.state.set(LAZY_THUNK_EMPTY);
        let mut old_thunk = unsafe { ManuallyDrop::take(&mut (*self.payload.get()).thunk) };
        unsafe {
            (*self.payload.get()).ready = ManuallyDrop::new(memo);
        }
        self.state.set(LAZY_THUNK_READY);
        unsafe {
            (old_thunk.drop_fn)(old_thunk.storage.get_mut().as_mut_ptr() as *mut u8);
        }
        value
    }

    /// Consumes a uniquely-owned `LazyThunk`, avoiding both cloning and memo storage.
    #[inline]
    pub fn into_value(self) -> T {
        let st = self.state.get();
        if st == LAZY_THUNK_READY {
            self.state.set(LAZY_THUNK_EMPTY);
            return unsafe { ManuallyDrop::take(&mut (*self.payload.get()).ready) };
        }
        if st == LAZY_THUNK_EVALUATING {
            panic!("Data.Lazy.force: reentrant evaluation");
        }
        if st != LAZY_THUNK_PENDING {
            panic!("Data.Lazy.force: invalid state");
        }
        self.state.set(LAZY_THUNK_EMPTY);
        unsafe {
            let thunk = ManuallyDrop::take(&mut (*self.payload.get()).thunk);
            struct DropThunk<T>(InlineThunk<T>);
            impl<T> Drop for DropThunk<T> {
                #[inline(always)]
                fn drop(&mut self) {
                    unsafe {
                        (self.0.drop_fn)(self.0.storage.get_mut().as_mut_ptr() as *mut u8);
                    }
                }
            }
            let guard = DropThunk(thunk);
            (guard.0.call)(guard.0.storage.get() as *const u8)
        }
    }
}

impl<T> Drop for LazyThunk<T> {
    #[inline]
    fn drop(&mut self) {
        match self.state.get() {
            LAZY_THUNK_PENDING => unsafe {
                let mut thunk = ManuallyDrop::take(&mut (*self.payload.get()).thunk);
                (thunk.drop_fn)(thunk.storage.get_mut().as_mut_ptr() as *mut u8);
            },
            LAZY_THUNK_READY => unsafe {
                ManuallyDrop::drop(&mut (*self.payload.get()).ready);
            },
            _ => {}
        }
    }
}

#[repr(C)]
struct PerceusBox<T> {
    count: Cell<u32>,
    data: T,
}

const _: () = {
    assert!(std::mem::size_of::<Cell<u32>>() == std::mem::size_of::<u32>());
    assert!(std::mem::align_of::<Cell<u32>>() == std::mem::align_of::<u32>());
};

/// Sentinel count marking a pointer as immortal (never freed).
const LOCAL_STICKY_COUNT: u32 = u32::MAX;

// --- Reclaimable scoped phase arena (single-threaded bump slabs) ---

const ARENA_SLAB_SIZE: usize = 256 * 1024;
const ARENA_SLAB_ALIGN: usize = 16;
const ARENA_MAX_ALLOC_SIZE: usize = 64 * 1024;
const ARENA_DROP_CHUNK_CAP: usize = 4096;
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

const ARENA_DEFAULT_MAX_MB: usize = 8;
const ARENA_HARD_CEILING_MB: usize = 1024;
const TASK_ARENA_RETAIN_SLABS: usize = 16;
const TASK_ARENA_MAX_SLABS: usize = 256;

#[inline]
fn arena_max_total_bytes() -> usize {
    static MAX_BYTES: OnceLock<usize> = OnceLock::new();
    *MAX_BYTES.get_or_init(|| {
        let mb = std::env::var("PURUST_PHASE_ARENA_MAX_MB")
            .ok()
            .and_then(|v| v.parse::<usize>().ok())
            .unwrap_or(ARENA_DEFAULT_MAX_MB)
            .clamp(1, ARENA_HARD_CEILING_MB);
        mb * 1024 * 1024
    })
}

#[derive(Copy, Clone)]
struct ArenaDropEntry {
    ptr: *mut u8,
    drop_fn: unsafe fn(*mut u8),
}

struct LocalArenaState {
    active: bool,
    no_drop: bool,
    paused: u32,
    total_bytes: usize,
    cur: *mut u8,
    end: *mut u8,
    saved_end: *mut u8,
    slabs: Vec<(*mut u8, Layout)>,
    pinned_slabs: Vec<(*mut u8, Layout)>,
    drop_chunks: Vec<(*mut ArenaDropEntry, usize, usize)>,
    drop_ptr: *mut ArenaDropEntry,
    drop_idx: usize,
    drop_cap: usize,
    task_depth: u32,
    task_slabs: Vec<(*mut u8, Layout)>,
    task_slab_idx: usize,
    task_cur: *mut u8,
    task_end: *mut u8,
    task_drops: Vec<ArenaDropEntry>,
}

impl LocalArenaState {
    const fn new() -> Self {
        Self {
            active: false,
            no_drop: false,
            paused: 0,
            total_bytes: 0,
            cur: std::ptr::null_mut(),
            end: std::ptr::null_mut(),
            saved_end: std::ptr::null_mut(),
            slabs: Vec::new(),
            pinned_slabs: Vec::new(),
            drop_chunks: Vec::new(),
            drop_ptr: std::ptr::null_mut(),
            drop_idx: 0,
            drop_cap: 0,
            task_depth: 0,
            task_slabs: Vec::new(),
            task_slab_idx: 0,
            task_cur: std::ptr::null_mut(),
            task_end: std::ptr::null_mut(),
            task_drops: Vec::new(),
        }
    }
}

impl Drop for LocalArenaState {
    fn drop(&mut self) {
        for (ptr, layout) in self.task_slabs.drain(..) {
            unsafe {
                dealloc(ptr, layout);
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

thread_local! {
    static LOCAL_ARENA: UnsafeCell<LocalArenaState> = const { UnsafeCell::new(LocalArenaState::new()) };
}

#[inline]
pub fn pause_phase_arena() {
    let _ = LOCAL_ARENA.try_with(|cell| {
        let st = unsafe { &mut *cell.get() };
        if st.paused == 0 {
            st.saved_end = st.end;
            st.end = std::ptr::null_mut();
        }
        st.paused += 1;
    });
}

#[inline]
pub fn resume_phase_arena() {
    let _ = LOCAL_ARENA.try_with(|cell| {
        let st = unsafe { &mut *cell.get() };
        if st.paused > 0 {
            st.paused -= 1;
            if st.paused == 0 {
                st.end = st.saved_end;
            }
        }
    });
}

pub struct PhaseArenaGuard {
    owns: bool,
    no_drop: bool,
}

pub struct TaskArenaGuard {
    owns: bool,
}

pub struct PhaseArena;

impl PhaseArena {
    fn enter_inner(no_drop: bool) -> PhaseArenaGuard {
        if arena_disabled() {
            return PhaseArenaGuard {
                owns: false,
                no_drop: false,
            };
        }
        let owns = LOCAL_ARENA
            .try_with(|cell| {
                let st = unsafe { &mut *cell.get() };
                if st.active {
                    false
                } else {
                    st.active = true;
                    st.no_drop = no_drop;
                    st.total_bytes = 0;
                    st.cur = std::ptr::null_mut();
                    st.end = std::ptr::null_mut();
                    st.saved_end = std::ptr::null_mut();
                    st.drop_ptr = std::ptr::null_mut();
                    st.drop_idx = 0;
                    st.drop_cap = 0;
                    true
                }
            })
            .unwrap_or(false);
        PhaseArenaGuard { owns, no_drop }
    }

    pub fn enter() -> PhaseArenaGuard {
        Self::enter_inner(false)
    }

    pub fn enter_process() -> PhaseArenaGuard {
        Self::enter_inner(true)
    }

    #[inline]
    pub fn task_scope() -> TaskArenaGuard {
        if arena_disabled() {
            return TaskArenaGuard { owns: false };
        }
        let owns = LOCAL_ARENA
            .try_with(|cell| {
                let st = unsafe { &mut *cell.get() };
                if st.task_depth > 0 || st.paused > 0 {
                    false
                } else {
                    st.task_depth = 1;
                    st.task_slab_idx = 0;
                    if let Some(&(ptr, _)) = st.task_slabs.first() {
                        st.task_cur = ptr;
                        st.task_end = unsafe { ptr.add(ARENA_SLAB_SIZE) };
                    } else {
                        st.task_cur = std::ptr::null_mut();
                        st.task_end = std::ptr::null_mut();
                    }
                    true
                }
            })
            .unwrap_or(false);
        TaskArenaGuard { owns }
    }

    #[inline]
    pub fn task_scope_if_reclaimable() -> TaskArenaGuard {
        let no_drop_active = LOCAL_ARENA
            .try_with(|cell| {
                let st = unsafe { &*cell.get() };
                st.active && st.no_drop
            })
            .unwrap_or(false);
        if no_drop_active {
            return TaskArenaGuard { owns: false };
        }
        Self::task_scope()
    }

    pub fn exit_process() {
        let _ = LOCAL_ARENA.try_with(|cell| {
            let st = unsafe { &mut *cell.get() };
            if st.active && st.no_drop {
                st.active = false;
                st.no_drop = false;
                st.total_bytes = 0;
                st.cur = std::ptr::null_mut();
                st.end = std::ptr::null_mut();
                st.saved_end = std::ptr::null_mut();
                let startup = std::mem::take(&mut st.slabs);
                st.pinned_slabs.extend(startup);
            }
        });
    }
}

impl Drop for TaskArenaGuard {
    fn drop(&mut self) {
        if !self.owns {
            return;
        }
        let mut drops = LOCAL_ARENA
            .try_with(|cell| {
                let st = unsafe { &mut *cell.get() };
                st.task_depth = 0;
                std::mem::take(&mut st.task_drops)
            })
            .unwrap_or_default();
        {
            let _pause = PauseArenaGuard::new();
            for entry in drops.iter().rev() {
                unsafe { (entry.drop_fn)(entry.ptr) };
            }
        }
        drops.clear();
        if drops.capacity() > 65536 {
            drops.shrink_to(16384);
        }
        let excess: Vec<(*mut u8, Layout)> = LOCAL_ARENA
            .try_with(|cell| {
                let st = unsafe { &mut *cell.get() };
                st.task_drops = drops;
                st.task_slab_idx = 0;
                let ex = if st.task_slabs.len() > TASK_ARENA_RETAIN_SLABS {
                    st.task_slabs.split_off(TASK_ARENA_RETAIN_SLABS)
                } else {
                    Vec::new()
                };
                if let Some(&(ptr, _)) = st.task_slabs.first() {
                    st.task_cur = ptr;
                    st.task_end = unsafe { ptr.add(ARENA_SLAB_SIZE) };
                } else {
                    st.task_cur = std::ptr::null_mut();
                    st.task_end = std::ptr::null_mut();
                }
                ex
            })
            .unwrap_or_default();
        for (ptr, layout) in excess {
            unsafe {
                dealloc(ptr, layout);
            }
        }
    }
}

impl Drop for PhaseArenaGuard {
    fn drop(&mut self) {
        if !self.owns {
            return;
        }
        if self.no_drop {
            PhaseArena::exit_process();
            return;
        }
        let (slabs, drop_chunks, last_drop) = LOCAL_ARENA
            .try_with(|cell| {
                let st = unsafe { &mut *cell.get() };
                if !st.active || st.no_drop {
                    return (Vec::new(), Vec::new(), None);
                }
                st.active = false;
                st.total_bytes = 0;
                st.cur = std::ptr::null_mut();
                st.end = std::ptr::null_mut();
                st.saved_end = std::ptr::null_mut();
                let last = if !st.drop_ptr.is_null() {
                    Some((st.drop_ptr, st.drop_idx, st.drop_cap))
                } else {
                    None
                };
                st.drop_ptr = std::ptr::null_mut();
                st.drop_idx = 0;
                st.drop_cap = 0;
                (
                    std::mem::take(&mut st.slabs),
                    std::mem::take(&mut st.drop_chunks),
                    last,
                )
            })
            .unwrap_or_default();
        struct ArenaDeallocGuard {
            slabs: Vec<(*mut u8, Layout)>,
            drop_chunks: Vec<(*mut ArenaDropEntry, usize, usize)>,
            last_drop: Option<(*mut ArenaDropEntry, usize, usize)>,
        }
        impl Drop for ArenaDeallocGuard {
            fn drop(&mut self) {
                if let Some((ptr, _, cap)) = self.last_drop.take() {
                    unsafe {
                        dealloc(ptr as *mut u8, Layout::array::<ArenaDropEntry>(cap).unwrap());
                    }
                }
                for (ptr, _, cap) in self.drop_chunks.drain(..) {
                    unsafe {
                        dealloc(ptr as *mut u8, Layout::array::<ArenaDropEntry>(cap).unwrap());
                    }
                }
                for (ptr, layout) in self.slabs.drain(..) {
                    unsafe {
                        dealloc(ptr, layout);
                    }
                }
            }
        }
        let guard = ArenaDeallocGuard {
            slabs,
            drop_chunks,
            last_drop,
        };
        let mut first_panic: Option<Box<dyn std::any::Any + Send>> = None;
        if let Some((ptr, count, _)) = guard.last_drop {
            let mut rem = count;
            run_drop_chunk_slice(ptr, &mut rem, &mut first_panic);
        }
        for &(ptr, count, _) in guard.drop_chunks.iter().rev() {
            let mut rem = count;
            run_drop_chunk_slice(ptr, &mut rem, &mut first_panic);
        }
        drop(guard);
        if let Some(payload) = first_panic {
            std::panic::resume_unwind(payload);
        }
    }
}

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

unsafe fn drop_arena_payload<T>(ptr: *mut u8) {
    unsafe {
        std::ptr::drop_in_place(ptr as *mut T);
    }
}

#[cold]
#[inline(never)]
fn local_arena_alloc_slow(size: usize, align: usize, needs_drop: bool) -> Option<(*mut u8, Option<(*mut ArenaDropEntry, usize)>)> {
    LOCAL_ARENA
        .try_with(|cell| {
            let st = unsafe { &mut *cell.get() };
            if !st.active || st.paused > 0 {
                return None;
            }
            let max_bytes = arena_max_total_bytes();
            if unsafe { bump_align_ptr(st.cur, st.end, align, size) }.is_none() {
                if st.total_bytes + ARENA_SLAB_SIZE > max_bytes {
                    return None;
                }
                let layout = Layout::from_size_align(ARENA_SLAB_SIZE, ARENA_SLAB_ALIGN).ok()?;
                let ptr = unsafe { alloc(layout) };
                if ptr.is_null() {
                    return None;
                }
                st.total_bytes += ARENA_SLAB_SIZE;
                st.slabs.push((ptr, layout));
                st.cur = ptr;
                st.end = unsafe { ptr.add(ARENA_SLAB_SIZE) };
            }
            if needs_drop && st.drop_idx >= st.drop_cap {
                let dlayout = Layout::array::<ArenaDropEntry>(ARENA_DROP_CHUNK_CAP).ok()?;
                if st.total_bytes + dlayout.size() > max_bytes {
                    return None;
                }
                let dptr = unsafe { alloc(dlayout) as *mut ArenaDropEntry };
                if dptr.is_null() {
                    return None;
                }
                st.total_bytes += dlayout.size();
                if !st.drop_ptr.is_null() {
                    st.drop_chunks.push((st.drop_ptr, st.drop_idx, st.drop_cap));
                }
                st.drop_ptr = dptr;
                st.drop_idx = 0;
                st.drop_cap = ARENA_DROP_CHUNK_CAP;
            }
            let (aligned_ptr, next_cur) = unsafe { bump_align_ptr(st.cur, st.end, align, size) }?;
            st.cur = next_cur;
            let drop_slot = if needs_drop {
                let idx = st.drop_idx;
                st.drop_idx = idx + 1;
                Some((st.drop_ptr, idx))
            } else {
                None
            };
            Some((aligned_ptr, drop_slot))
        })
        .ok()
        .flatten()
}

/// Whether `PerceusPtr<T>` uses the local `#[repr(C)]` leading `u32` refcount header.
pub const INLINE_PERCEUS_U32: bool = true;

/// Mark a raw `PerceusPtr` header pointer as immortal (never decremented or freed).
/// Returns `true` if this call transitioned the allocation from mutable to immortal,
/// or `false` if it was already immortal.
///
/// # Safety
/// `ptr` must be a valid `NonNull<PerceusBox<T>>` extracted from a live `PerceusPtr<T>`.
#[inline(always)]
pub unsafe fn mark_immortal_raw_u32(ptr: *mut u8) -> bool {
    unsafe {
        let count_cell = &*(ptr as *const Cell<u32>);
        if count_cell.get() == u32::MAX {
            return false;
        }
        count_cell.set(u32::MAX);
        true
    }
}

/// Increment the refcount of a raw `PerceusPtr` payload pointer directly.
///
/// Header values at or above this threshold are permanently immortal.
pub const STICKY_HEADER_THRESHOLD: u32 = u32::MAX;

/// Load the raw `u32` refcount header of a `PerceusPtr` payload pointer.
///
/// # Safety
/// `ptr` must be a valid `NonNull<PerceusBox<T>>` extracted from a live `PerceusPtr<T>`.
#[inline(always)]
pub unsafe fn load_header_raw_u32(ptr: *mut u8) -> u32 {
    unsafe { *(ptr as *const u32) }
}

#[inline(always)]
pub unsafe fn inc_non_immortal_raw_u32_inline(ptr: *mut u8, cur: u32) {
    unsafe {
        *(ptr as *mut u32) = cur.saturating_add(1);
    }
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
        if cur > 1 {
            *(ptr as *mut u32) = cur - 1;
            true
        } else {
            false
        }
    }
}

/// Out-of-line decrement for a non-immortal (`cur < STICKY_HEADER_THRESHOLD`) raw `PerceusPtr`.
/// Returns `true` if another owner remains, `false` if unique (`cur == 1`).
///
/// # Safety
/// `ptr` must be a valid `NonNull<PerceusBox<T>>` extracted from a live `PerceusPtr<T>`.
#[inline(never)]
pub unsafe fn dec_non_immortal_raw_u32(ptr: *mut u8, cur: u32) -> bool {
    unsafe { dec_non_immortal_raw_u32_inline(ptr, cur) }
}

/// # Safety
/// `ptr` must be a valid `NonNull<PerceusBox<T>>` extracted from a live `PerceusPtr<T>`.
#[inline(always)]
pub unsafe fn inc_raw_u32_promoted(ptr: *mut u8) -> bool {
    unsafe { inc_raw_u32(ptr); }
    false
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

/// # Safety
/// `ptr` must be a valid `NonNull<PerceusBox<T>>` extracted from a live `PerceusPtr<T>`.
#[inline(always)]
pub unsafe fn inc_raw_u32(ptr: *mut u8) {
    unsafe {
        let count_cell = &*(ptr as *const Cell<u32>);
        let count = count_cell.get();
        if count != u32::MAX {
            count_cell.set(count.saturating_add(1));
        }
    }
}

/// Decrement the refcount of a raw `PerceusPtr` payload pointer if shared (`count > 1`).
/// Returns `true` if handled (shared or sticky, no deallocation needed), or `false` if unique (`count == 1`).
///
/// # Safety
/// `ptr` must be a valid `NonNull<PerceusBox<T>>` extracted from a live `PerceusPtr<T>`.
#[inline(always)]
pub unsafe fn dec_shared_raw_u32(ptr: *mut u8) -> bool {
    unsafe {
        let count_cell = &*(ptr as *const Cell<u32>);
        let count = count_cell.get();
        if count > 1 {
            if count != u32::MAX {
                count_cell.set(count - 1);
            }
            true
        } else {
            false
        }
    }
}

/// Check if a raw `PerceusPtr` header pointer is uniquely owned (`count == 1`).
///
/// # Safety
/// `ptr` must be a valid `NonNull<PerceusBox<T>>` extracted from a live `PerceusPtr<T>`.
#[inline(always)]
pub unsafe fn is_unique_raw_u32(ptr: *mut u8) -> bool {
    unsafe { *(ptr as *const u32) == 1 }
}

#[repr(transparent)]
pub struct PerceusPtr<T> {
    ptr: NonNull<PerceusBox<T>>,
}

impl<T> PerceusPtr<T> {
    /// Sentinel count marking a pointer as immortal (never freed).
    pub const STICKY_COUNT: u32 = u32::MAX;

    #[inline(always)]
    pub fn new(data: T) -> Self {
        let layout = Layout::new::<PerceusBox<T>>();
        unsafe {
            let ptr = alloc(layout) as *mut PerceusBox<T>;
            if ptr.is_null() {
                std::alloc::handle_alloc_error(layout);
            }
            std::ptr::write(ptr, PerceusBox { count: Cell::new(1), data });
            PerceusPtr {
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
            std::ptr::write(ptr, PerceusBox { count: Cell::new(Self::STICKY_COUNT), data });
            PerceusPtr {
                ptr: NonNull::new_unchecked(ptr),
            }
        }
    }

    /// Allocate an immutable node inside the active reclaimable `PhaseArena` when entered.
    #[inline(always)]
    pub fn new_arena(data: T) -> Self {
        let size = std::mem::size_of::<PerceusBox<T>>();
        let align = std::mem::align_of::<PerceusBox<T>>();
        if align > ARENA_SLAB_ALIGN || size > ARENA_MAX_ALLOC_SIZE {
            return Self::new(data);
        }
        let needs_drop = std::mem::needs_drop::<T>();
        let task_hit = LOCAL_ARENA.try_with(|cell| {
            let st = unsafe { &mut *cell.get() };
            if st.paused > 0 {
                return Err(());
            }
            if st.task_depth == 0 {
                return Ok(None);
            }
            let (raw, next_cur) = match unsafe { bump_align_ptr(st.task_cur, st.task_end, align, size) } {
                Some(hit) => hit,
                None => {
                    if !st.task_cur.is_null() {
                        st.task_slab_idx += 1;
                    }
                    if st.task_slab_idx >= TASK_ARENA_MAX_SLABS {
                        return Err(());
                    }
                    if st.task_slab_idx < st.task_slabs.len() {
                        let (ptr, _) = st.task_slabs[st.task_slab_idx];
                        st.task_cur = ptr;
                        st.task_end = unsafe { ptr.add(ARENA_SLAB_SIZE) };
                    } else {
                        let Ok(layout) = Layout::from_size_align(ARENA_SLAB_SIZE, ARENA_SLAB_ALIGN) else {
                            return Err(());
                        };
                        let ptr = unsafe { alloc(layout) };
                        if ptr.is_null() {
                            return Err(());
                        }
                        st.task_slabs.push((ptr, layout));
                        st.task_slab_idx = st.task_slabs.len() - 1;
                        st.task_cur = ptr;
                        st.task_end = unsafe { ptr.add(ARENA_SLAB_SIZE) };
                    }
                    match unsafe { bump_align_ptr(st.task_cur, st.task_end, align, size) } {
                        Some(hit) => hit,
                        None => return Err(()),
                    }
                }
            };
            st.task_cur = next_cur;
            if needs_drop {
                let data_ptr = unsafe { std::ptr::addr_of_mut!((*(raw as *mut PerceusBox<T>)).data) as *mut u8 };
                st.task_drops.push(ArenaDropEntry {
                    ptr: data_ptr,
                    drop_fn: drop_arena_payload::<T>,
                });
            }
            Ok(Some(raw))
        });
        match task_hit {
            Ok(Ok(Some(raw))) => {
                let ptr = raw as *mut PerceusBox<T>;
                unsafe {
                    std::ptr::write(ptr, PerceusBox { count: Cell::new(LOCAL_STICKY_COUNT), data });
                    return PerceusPtr { ptr: NonNull::new_unchecked(ptr) };
                }
            }
            Ok(Err(())) => return Self::new(data),
            _ => {}
        }
        let fast = LOCAL_ARENA.try_with(|cell| {
            let st = unsafe { &mut *cell.get() };
            if !st.active || st.paused > 0 {
                return Err(());
            }
            let track_drop = needs_drop && !st.no_drop;
            if !track_drop || st.drop_idx < st.drop_cap {
                if let Some((aligned_ptr, next_cur)) =
                    unsafe { bump_align_ptr(st.cur, st.end, align, size) }
                {
                    st.cur = next_cur;
                    let drop_slot = if track_drop {
                        let idx = st.drop_idx;
                        st.drop_idx = idx + 1;
                        Some((st.drop_ptr, idx))
                    } else {
                        None
                    };
                    return Ok(Some((aligned_ptr, drop_slot)));
                }
            }
            Ok(None)
        });
        let alloc_res = match fast {
            Ok(Ok(Some(hit))) => Some(hit),
            Ok(Ok(None)) => {
                let track_drop = needs_drop
                    && LOCAL_ARENA
                        .try_with(|cell| unsafe { !(*cell.get()).no_drop })
                        .unwrap_or(true);
                local_arena_alloc_slow(size, align, track_drop)
            }
            _ => None,
        };
        if let Some((raw, drop_slot)) = alloc_res {
            let ptr = raw as *mut PerceusBox<T>;
            unsafe {
                std::ptr::write(ptr, PerceusBox { count: Cell::new(LOCAL_STICKY_COUNT), data });
                if let Some((dp, idx)) = drop_slot {
                    let data_ptr = std::ptr::addr_of_mut!((*ptr).data) as *mut u8;
                    std::ptr::write(
                        dp.add(idx),
                        ArenaDropEntry {
                            ptr: data_ptr,
                            drop_fn: drop_arena_payload::<T>,
                        },
                    );
                }
                PerceusPtr {
                    ptr: NonNull::new_unchecked(ptr),
                }
            }
        } else {
            Self::new(data)
        }
    }

    /// Override the reference count directly in unit tests.
    #[cfg(test)]
    pub unsafe fn set_count(&self, count: u32) {
        let b = self.ptr.as_ptr();
        unsafe { (*b).count.set(count); }
    }

    /// Return the raw pointer to the `PerceusBox` header (whose leading `u32` is the refcount).
    #[inline(always)]
    pub fn as_raw_u8(&self) -> *mut u8 {
        self.ptr.as_ptr() as *mut u8
    }

    /// Return the allocation address as a stable pointer identity key.
    #[inline(always)]
    pub fn as_identity_ptr(&self) -> usize {
        self.ptr.as_ptr().addr()
    }

    /// Consume this pointer and return its raw header address without changing the refcount.
    #[inline(always)]
    pub fn into_raw(self) -> *mut u8 {
        let raw = self.ptr.as_ptr() as *mut u8;
        std::mem::forget(self);
        raw
    }

    /// Reconstruct a `PerceusPtr` from a raw header pointer produced by `into_raw`.
    #[inline(always)]
    pub unsafe fn from_raw(raw: *mut u8) -> Self {
        Self {
            ptr: unsafe { NonNull::new_unchecked(raw as *mut PerceusBox<T>) },
        }
    }

    /// Borrow `T` mutably if this pointer is uniquely owned.
    #[inline(always)]
    pub fn get_mut(this: &mut Self) -> Option<&mut T> {
        if this.is_unique() {
            Some(unsafe { &mut (*this.ptr.as_ptr()).data })
        } else {
            None
        }
    }

    /// Unwrap `T` without cloning if this pointer is uniquely owned.
    #[inline(always)]
    pub fn try_unwrap(this: Self) -> Result<T, Self> {
        if this.is_unique() {
            let ptr = this.ptr.as_ptr();
            std::mem::forget(this);
            unsafe {
                let val = std::ptr::read(&(*ptr).data);
                dealloc(ptr as *mut u8, Layout::new::<PerceusBox<T>>());
                Ok(val)
            }
        } else {
            Err(this)
        }
    }

    /// Increment the reference count of a raw pointer produced by `into_raw`.
    #[inline(always)]
    pub unsafe fn clone_raw(raw: *mut u8) {
        unsafe { inc_raw_u32(raw); }
    }

    /// Decrement the reference count of a raw pointer and free `T` when it reaches zero.
    #[inline]
    pub unsafe fn drop_raw(raw: *mut u8) {
        unsafe {
            drop(PerceusPtr::<T> {
                ptr: NonNull::new_unchecked(raw as *mut PerceusBox<T>),
            });
        }
    }

    /// Drop and deallocate a raw pointer whose reference count has already reached unique ownership.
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

    /// Borrow `T` from a raw pointer produced by `into_raw`.
    #[inline(always)]
    pub unsafe fn ref_from_raw<'a>(raw: *mut u8) -> &'a T {
        unsafe { &(*(raw as *const PerceusBox<T>)).data }
    }

    /// Borrow `T` mutably if uniquely owned (`count == 1`), or immutably if shared.
    #[inline(always)]
    pub unsafe fn try_unique_mut_raw<'a>(slot: &'a mut *mut u8) -> Result<&'a mut T, &'a T> {
        let p = *slot as *mut PerceusBox<T>;
        if unsafe { (*p).count.get() == 1 } {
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
        self.count() == Self::STICKY_COUNT
    }

    /// Borrow the contained value (matching `Rc::as_ref`).
    #[inline(always)]
    pub fn as_ref(&self) -> &T {
        unsafe { &(*self.ptr.as_ptr()).data }
    }

    /// Pointer-identity equality (matching `Rc::ptr_eq`).
    #[inline(always)]
    pub fn ptr_eq(a: &Self, b: &Self) -> bool {
        a.ptr == b.ptr
    }

    /// Current reference count as `usize` (matching `Rc::strong_count`).
    #[inline(always)]
    pub fn strong_count(this: &Self) -> usize {
        this.count() as usize
    }

    /// Return whether this pointer is uniquely owned (enabling FBIP reuse).
    #[inline(always)]
    pub fn is_unique(&self) -> bool {
        unsafe { (*self.ptr.as_ptr()).count.get() == 1 }
    }

    /// Return the current reference count.
    #[inline(always)]
    pub fn count(&self) -> u32 {
        unsafe { (*self.ptr.as_ptr()).count.get() }
    }

    /// Explicitly drop this pointer by taking ownership.
    #[inline(always)]
    pub fn drop_explicit(self) {
        // nothing to do, taking ownership will drop it
    }
}

impl<T: Clone> PerceusPtr<T> {
    #[cold]
    #[inline(never)]
    fn make_mut_slow(this: &mut Self) {
        *this = PerceusPtr::new((**this).clone());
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
    #[inline(always)]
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

    /// Copy-on-write mutable borrow on a raw pointer slot (panic-safe).
    #[inline(always)]
    pub unsafe fn make_mut_raw<'a>(slot: &'a mut *mut u8) -> &'a mut T {
        let p = *slot as *mut PerceusBox<T>;
        if unsafe { (*p).count.get() != 1 } {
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
        unsafe {
            let b = self.ptr.as_ptr();
            let count = (*b).count.get();
            if count != Self::STICKY_COUNT {
                // `saturating_add` guards against overflow: saturating at
                // `STICKY_COUNT` leaks the allocation rather than freeing it early.
                (*b).count.set(count.saturating_add(1));
            }
        }
        PerceusPtr { ptr: self.ptr }
    }
}

impl<T> Drop for PerceusPtr<T> {
    #[inline(always)]
    fn drop(&mut self) {
        unsafe {
            let b = self.ptr.as_ptr();
            let count = (*b).count.get();
            if count == 1 {
                drop_perceus_slow(b);
            } else if count != Self::STICKY_COUNT {
                (*b).count.set(count - 1);
            }
        }
    }
}

#[cold]
#[inline(never)]
unsafe fn drop_perceus_slow<T>(b: *mut PerceusBox<T>) {
    struct DeallocGuard<T>(*mut PerceusBox<T>);
    impl<T> Drop for DeallocGuard<T> {
        fn drop(&mut self) {
            unsafe { dealloc(self.0 as *mut u8, Layout::new::<PerceusBox<T>>()); }
        }
    }
    let _guard = DeallocGuard(b);
    unsafe {
        std::ptr::drop_in_place(&mut (*b).data);
    }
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
    fn deref(&self) -> &Self::Target {
        unsafe { &(*self.ptr.as_ptr()).data }
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use std::sync::atomic::{AtomicUsize, Ordering};

    use std::sync::Arc;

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
        }
        assert_eq!(drop_count.load(Ordering::SeqCst), 1);
    }

    #[test]
    fn test_clone_sharing() {
        let drop_count = Arc::new(AtomicUsize::new(0));
        {
            let ptr1 = PerceusPtr::new(DropTracker(drop_count.clone()));
            let ptr2 = ptr1.clone();
            
            assert!(!ptr1.is_unique());
            assert_eq!(ptr1.count(), 2);
            assert_eq!(ptr2.count(), 2);

            drop(ptr1);
            assert_eq!(ptr2.count(), 1);
            assert!(ptr2.is_unique()); // FBIP condition re-enabled!
            assert_eq!(drop_count.load(Ordering::SeqCst), 0);
        }
        assert_eq!(drop_count.load(Ordering::SeqCst), 1);
    }

    #[test]
    fn test_sticky_sharing() {
        let drop_count = Arc::new(AtomicUsize::new(0));
        let raw;
        {
            let ptr1 = PerceusPtr::new(DropTracker(drop_count.clone()));
            raw = ptr1.as_raw_u8();
            unsafe { ptr1.set_count(PerceusPtr::<DropTracker>::STICKY_COUNT) };

            let ptr2 = ptr1.clone();
            assert_eq!(ptr1.count(), PerceusPtr::<DropTracker>::STICKY_COUNT);
            assert_eq!(ptr2.count(), PerceusPtr::<DropTracker>::STICKY_COUNT);

            drop(ptr1);
            // Drop must not decrement a sticky pointer.
            assert_eq!(ptr2.count(), PerceusPtr::<DropTracker>::STICKY_COUNT);

            drop(ptr2);
            // DropTracker must remain alive after all PerceusPtr handles drop.
        }
        assert_eq!(drop_count.load(Ordering::SeqCst), 0);
        // Reclaim test allocation so Miri leak checking stays strictly enabled.
        unsafe {
            assert_eq!((*(raw as *const Cell<u32>)).get(), PerceusPtr::<DropTracker>::STICKY_COUNT);
            PerceusPtr::<DropTracker>::drop_unique_raw(raw);
        }
        assert_eq!(drop_count.load(Ordering::SeqCst), 1);
    }

    #[derive(Clone)]
    struct RecordA {
        a: i64,
    }

    fn count_up(v: PerceusPtr<RecordA>, n: i64) -> PerceusPtr<RecordA> {
        if n == 0 {
            v
        } else {
            let mut _base = v;
            {
                let _mut = PerceusPtr::make_mut(&mut _base);
                _mut.a = _mut.a + 1;
            }
            count_up(_base, n - 1)
        }
    }

    #[test]
    fn test_fbip_recursive() {
        let initial = PerceusPtr::new(RecordA { a: 0 });
        let result = count_up(initial, 5);
        assert_eq!(result.a, 5);
    }

    #[test]
    fn test_lazy_cell_memoizes_and_recovers_on_panic() {
        let calls = Arc::new(AtomicUsize::new(0));
        let calls_ref = calls.clone();
        let lazy = LazyCell::new(move || {
            let n = calls_ref.fetch_add(1, Ordering::SeqCst);
            if n == 0 {
                panic!("boom");
            }
            42_i64
        });
        assert!(std::panic::catch_unwind(std::panic::AssertUnwindSafe(|| lazy.force(|f| f()))).is_err());
        assert_eq!(lazy.force(|f| f()), 42);
        assert_eq!(lazy.force(|f| f()), 42);
        assert_eq!(calls.load(Ordering::SeqCst), 2);
    }

    #[test]
    fn test_lazy_thunk_inline_boxed_consume_and_panic_recovery() {
        let calls = Arc::new(AtomicUsize::new(0));
        let dropped = Arc::new(AtomicUsize::new(0));
        // Inline closure (<= 32 bytes) with panic recovery and memoization.
        let calls_ref = calls.clone();
        let tracker = DropTracker(dropped.clone());
        let lazy = LazyThunk::new(move || {
            let _keep = &tracker;
            let n = calls_ref.fetch_add(1, Ordering::SeqCst);
            if n == 0 {
                panic!("boom");
            }
            42_i64
        });
        assert!(std::panic::catch_unwind(std::panic::AssertUnwindSafe(|| lazy.force())).is_err());
        assert_eq!(dropped.load(Ordering::SeqCst), 0);
        assert_eq!(lazy.force(), 42);
        assert_eq!(dropped.load(Ordering::SeqCst), 1);
        assert_eq!(lazy.force(), 42);
        assert_eq!(calls.load(Ordering::SeqCst), 2);
        assert_eq!(lazy.into_value(), 42);

        // Large closure (> 32 bytes) spilling to Box + unique consume without memoization.
        let big = [7_u64; 8];
        let tracker2 = DropTracker(dropped.clone());
        let big_lazy = LazyThunk::new(move || {
            let _keep = &tracker2;
            big.iter().sum::<u64>()
        });
        assert_eq!(big_lazy.into_value(), 56);
        assert_eq!(dropped.load(Ordering::SeqCst), 2);

        // Unforced thunk still drops captured values on drop.
        let tracker3 = DropTracker(dropped.clone());
        {
            let _unused = LazyThunk::new(move || {
                let _keep = &tracker3;
                1_i64
            });
        }
        assert_eq!(dropped.load(Ordering::SeqCst), 3);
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

            // Clone raw -> shared; make_mut_raw clones into a fresh allocation.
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
    fn test_mark_immortal_and_rc_compat() {
        let dropped = Arc::new(AtomicUsize::new(0));
        let p = PerceusPtr::new((7_i64, DropTracker(dropped.clone())));
        let raw = p.as_raw_u8();
        assert!(!p.is_immortal());
        assert_eq!(PerceusPtr::strong_count(&p), 1);
        assert!(p.mark_immortal());
        assert!(!p.mark_immortal());
        assert!(p.is_immortal());
        let p2 = p.clone();
        assert!(PerceusPtr::ptr_eq(&p, &p2));
        assert_eq!(p.as_ref().0, 7);
        drop(p2);
        drop(p);
        assert_eq!(dropped.load(Ordering::SeqCst), 0);
        unsafe {
            PerceusPtr::<(i64, DropTracker)>::drop_unique_raw(raw);
        }
        assert_eq!(dropped.load(Ordering::SeqCst), 1);
    }

    #[test]
    fn test_local_phase_arena_reclaim_pause_and_cow() {
        let drops = Arc::new(AtomicUsize::new(0));
        let paused_drops = Arc::new(AtomicUsize::new(0));
        let escaped;
        {
            let _arena = PhaseArena::enter();
            pause_phase_arena();
            escaped = Some(PerceusPtr::new_arena((
                String::from("caf"),
                DropTracker(paused_drops.clone()),
            )));
            resume_phase_arena();
            let root = PerceusPtr::new_arena((String::from("root"), DropTracker(drops.clone())));
            assert!(root.is_immortal());
            for i in 0..200_i64 {
                let mut child = PerceusPtr::new_arena((root.clone(), vec![i], DropTracker(drops.clone())));
                if i == 0 {
                    PerceusPtr::make_mut(&mut child).1.push(99);
                    assert!(child.is_unique());
                }
                drop(child);
            }
            assert_eq!(drops.load(Ordering::SeqCst), 1);
            drop(root);
        }
        assert_eq!(drops.load(Ordering::SeqCst), 202);
        assert_eq!(paused_drops.load(Ordering::SeqCst), 0);
        assert_eq!(escaped.as_ref().unwrap().0, "caf");
        drop(escaped);
        assert_eq!(paused_drops.load(Ordering::SeqCst), 1);
    }

    #[test]
    fn test_perceus_box_layout_and_sticky_saturation_boundary() {
        assert_eq!(std::mem::offset_of!(PerceusBox<i64>, count), 0);
        assert_eq!(std::mem::size_of::<Cell<u32>>(), std::mem::size_of::<u32>());

        let dropped = Arc::new(AtomicUsize::new(0));
        let p = PerceusPtr::new(DropTracker(dropped.clone()));
        let raw = p.as_raw_u8();
        unsafe {
            // Walk across u32::MAX - 2 -> u32::MAX - 1 -> STICKY_COUNT (u32::MAX).
            p.set_count(u32::MAX - 2);
            inc_raw_u32(raw);
            assert_eq!(p.count(), u32::MAX - 1);
            assert!(!p.is_immortal());
            assert!(dec_shared_raw_u32(raw));
            assert_eq!(p.count(), u32::MAX - 2);

            // Saturate to STICKY_COUNT via Clone and verify monotonicity on both inc and dec.
            let c1 = p.clone();
            assert_eq!(p.count(), u32::MAX - 1);
            let c2 = p.clone();
            assert_eq!(p.count(), PerceusPtr::<DropTracker>::STICKY_COUNT);
            assert!(p.is_immortal());
            assert!(!p.is_unique());
            inc_raw_u32(raw);
            assert_eq!(p.count(), PerceusPtr::<DropTracker>::STICKY_COUNT);
            assert!(dec_shared_raw_u32(raw));
            assert_eq!(p.count(), PerceusPtr::<DropTracker>::STICKY_COUNT);
            assert!(!p.mark_immortal());

            // Dropping all PerceusPtr clones must leave STICKY_COUNT intact and not drop payload.
            drop(c2);
            drop(c1);
            drop(p);
            assert_eq!(dropped.load(Ordering::SeqCst), 0);
            assert_eq!((*(raw as *const Cell<u32>)).get(), PerceusPtr::<DropTracker>::STICKY_COUNT);
            PerceusPtr::<DropTracker>::drop_unique_raw(raw);
        }
        assert_eq!(dropped.load(Ordering::SeqCst), 1);
    }

    #[test]
    fn test_inc_dec_raw_u32_exact_boundaries() {
        let dropped = Arc::new(AtomicUsize::new(0));
        let raw = PerceusPtr::new((123_i64, DropTracker(dropped.clone()))).into_raw();
        unsafe {
            // Count == 1: dec_shared_raw_u32 must return false without mutating count.
            assert!(!dec_shared_raw_u32(raw));
            assert_eq!((*(raw as *const Cell<u32>)).get(), 1);

            inc_raw_u32(raw);
            assert_eq!((*(raw as *const Cell<u32>)).get(), 2);
            assert!(dec_shared_raw_u32(raw));
            assert_eq!((*(raw as *const Cell<u32>)).get(), 1);
            assert!(!dec_shared_raw_u32(raw));
            PerceusPtr::<(i64, DropTracker)>::drop_unique_raw(raw);
        }
        assert_eq!(dropped.load(Ordering::SeqCst), 1);
    }

    #[test]
    fn test_force_mut_unique_and_make_mut_cow_fallback() {
        let mut p = PerceusPtr::new(vec![1_i64, 2]);
        let before = p.as_identity_ptr();
        unsafe {
            PerceusPtr::force_mut(&mut p).push(3);
        }
        assert_eq!(p.as_identity_ptr(), before);
        assert_eq!(&*p, &[1, 2, 3]);

        // Sharing triggers COW clone fallback in make_mut, preserving original.
        let shared = p.clone();
        PerceusPtr::make_mut(&mut p).push(4);
        assert_ne!(p.as_identity_ptr(), shared.as_identity_ptr());
        assert_eq!(&*p, &[1, 2, 3, 4]);
        assert_eq!(&*shared, &[1, 2, 3]);

        // Once unique again, make_mut reuses the allocation in place.
        let addr_after_cow = p.as_identity_ptr();
        PerceusPtr::make_mut(&mut p).push(5);
        assert_eq!(p.as_identity_ptr(), addr_after_cow);
        assert_eq!(PerceusPtr::unwrap_or_clone(p), vec![1, 2, 3, 4, 5]);

        // unwrap_or_clone on shared clones without taking ownership of the box.
        let shared2 = shared.clone();
        assert_eq!(PerceusPtr::unwrap_or_clone(shared), vec![1, 2, 3]);
        assert!(shared2.is_unique());
        assert_eq!(&*shared2, &[1, 2, 3]);
    }

    #[test]
    #[should_panic(expected = "cannot initialize a published value")]
    fn test_force_mut_panics_when_shared() {
        let mut p = PerceusPtr::new(10_i64);
        let _shared = p.clone();
        unsafe {
            let _ = PerceusPtr::force_mut(&mut p);
        }
    }

    #[test]
    fn test_force_mut_panics_when_immortal_without_leak() {
        let mut p = PerceusPtr::new_immortal(10_i64);
        let raw = p.as_raw_u8();
        let res = std::panic::catch_unwind(std::panic::AssertUnwindSafe(|| unsafe {
            let _ = PerceusPtr::force_mut(&mut p);
        }));
        assert!(res.is_err());
        drop(p);
        unsafe {
            PerceusPtr::<i64>::drop_unique_raw(raw);
        }
    }

    #[test]
    fn test_aliasing_borrows_across_clone_drop_and_interior_mutability() {
        // Hold &T derived from Deref/as_ref across clone, drop, count, and mark_immortal.
        let p1 = PerceusPtr::new(Cell::new(42_i64));
        let raw = p1.as_raw_u8();
        let r_deref: &Cell<i64> = &*p1;
        let r_as_ref: &Cell<i64> = p1.as_ref();
        let p2 = p1.clone();
        assert_eq!(p1.count(), 2);
        r_deref.set(99);
        assert_eq!(r_as_ref.get(), 99);
        assert_eq!(p2.get(), 99);
        drop(p2);
        assert!(p1.is_unique());
        assert_eq!(r_deref.get(), 99);
        assert!(p1.mark_immortal());
        assert_eq!(r_deref.get(), 99);
        drop(p1);
        unsafe {
            PerceusPtr::<Cell<i64>>::drop_unique_raw(raw);
        }
    }

    #[test]
    fn test_deep_drop_chain_unique_and_shared_tail() {
        #[allow(dead_code)]
        #[derive(Clone)]
        enum List {
            Nil,
            Cons(i64, DropTracker, PerceusPtr<List>),
        }

        let dropped = Arc::new(AtomicUsize::new(0));
        let mut tail = PerceusPtr::new(List::Nil);
        let depth = if cfg!(miri) { 128 } else { 512 };
        for i in 0..depth {
            tail = PerceusPtr::new(List::Cons(i, DropTracker(dropped.clone()), tail));
        }
        // Share the midpoint so dropping the outer chain stops cleanly at the shared node.
        let shared_tail = tail.clone();
        let mut head = tail;
        for i in 0..32 {
            head = PerceusPtr::new(List::Cons(1000 + i, DropTracker(dropped.clone()), head));
        }
        drop(head);
        assert_eq!(dropped.load(Ordering::SeqCst), 32);
        assert!(shared_tail.is_unique());
        drop(shared_tail);
        assert_eq!(dropped.load(Ordering::SeqCst), (depth as usize) + 32);
    }

    #[test]
    fn test_drop_panic_deallocates_box_without_leak() {
        struct PanicDrop(String);
        impl Drop for PanicDrop {
            fn drop(&mut self) {
                panic!("drop boom: {}", self.0);
            }
        }
        let p = PerceusPtr::new(PanicDrop(String::from("payload")));
        let res = std::panic::catch_unwind(std::panic::AssertUnwindSafe(move || drop(p)));
        assert!(res.is_err());
    }

    #[test]
    fn test_make_mut_clone_panic_safety() {
        #[allow(dead_code)]
        struct PanicClone(String, DropTracker);
        impl Clone for PanicClone {
            fn clone(&self) -> Self {
                panic!("clone boom");
            }
        }
        let dropped = Arc::new(AtomicUsize::new(0));
        let mut p1 = PerceusPtr::new(PanicClone(String::from("ok"), DropTracker(dropped.clone())));
        let p2 = p1.clone();
        let res = std::panic::catch_unwind(std::panic::AssertUnwindSafe(|| {
            let _ = PerceusPtr::make_mut(&mut p1);
        }));
        assert!(res.is_err());
        assert_eq!(p1.count(), 2);
        assert_eq!(p1.0, "ok");
        assert_eq!(dropped.load(Ordering::SeqCst), 0);

        let mut raw = p1.into_raw();
        let res_raw = std::panic::catch_unwind(std::panic::AssertUnwindSafe(|| unsafe {
            let _ = PerceusPtr::<PanicClone>::make_mut_raw(&mut raw);
        }));
        assert!(res_raw.is_err());
        unsafe {
            PerceusPtr::<PanicClone>::drop_raw(raw);
        }
        drop(p2);
        assert_eq!(dropped.load(Ordering::SeqCst), 1);
    }

    #[test]
    fn test_lazy_thunk_panic_on_clone_drop_reentrancy_and_alignment() {
        // 1. Panic during T::clone() in force() must restore PENDING (zero leak, retryable).
        #[derive(Debug)]
        struct FlakyClone {
            val: i64,
            fail: Arc<AtomicUsize>,
        }
        impl Clone for FlakyClone {
            fn clone(&self) -> Self {
                if self.fail.fetch_add(1, Ordering::SeqCst) == 0 {
                    panic!("clone failed once");
                }
                Self {
                    val: self.val,
                    fail: self.fail.clone(),
                }
            }
        }
        let dropped = Arc::new(AtomicUsize::new(0));
        let fail = Arc::new(AtomicUsize::new(0));
        let fail_c = fail.clone();
        let cap = String::from("captured-inline");
        let tracker = DropTracker(dropped.clone());
        let thunk = LazyThunk::new(move || {
            let _keep = (&cap, &tracker);
            FlakyClone {
                val: 77,
                fail: fail_c.clone(),
            }
        });
        assert!(std::panic::catch_unwind(std::panic::AssertUnwindSafe(|| thunk.force())).is_err());
        assert_eq!(dropped.load(Ordering::SeqCst), 0);
        // Retry succeeds and memoizes cleanly.
        assert_eq!(thunk.force().val, 77);
        assert_eq!(dropped.load(Ordering::SeqCst), 1);
        assert_eq!(thunk.force().val, 77);
        drop(thunk);

        // 2. Panic during captured closure Drop after memoization must leave thunk READY (no leak/double-drop).
        struct PanicOnDrop(Arc<AtomicUsize>);
        impl Drop for PanicOnDrop {
            fn drop(&mut self) {
                self.0.fetch_add(1, Ordering::SeqCst);
                panic!("closure drop boom");
            }
        }
        let pd_count = Arc::new(AtomicUsize::new(0));
        let pd = PanicOnDrop(pd_count.clone());
        let thunk2 = LazyThunk::new(move || {
            let _keep = &pd;
            String::from("memoized")
        });
        assert!(std::panic::catch_unwind(std::panic::AssertUnwindSafe(|| thunk2.force())).is_err());
        assert_eq!(pd_count.load(Ordering::SeqCst), 1);
        assert_eq!(thunk2.force(), "memoized");
        assert_eq!(thunk2.into_value(), "memoized");
        assert_eq!(pd_count.load(Ordering::SeqCst), 1);

        // 3. Reentrant force() inside closure Drop cleanly observes READY.
        use std::rc::Rc;
        struct ObserveOnDrop(Rc<LazyThunk<i64>>, Arc<AtomicUsize>);
        impl Drop for ObserveOnDrop {
            fn drop(&mut self) {
                assert_eq!(self.0.force(), 42);
                self.1.fetch_add(1, Ordering::SeqCst);
            }
        }
        let observed = Arc::new(AtomicUsize::new(0));
        let slot: Rc<RefCell<Option<ObserveOnDrop>>> = Rc::new(RefCell::new(None));
        let slot_c = slot.clone();
        let thunk3 = Rc::new(LazyThunk::new(move || {
            let _keep = &slot_c;
            42_i64
        }));
        *slot.borrow_mut() = Some(ObserveOnDrop(thunk3.clone(), observed.clone()));
        drop(slot);
        assert_eq!(thunk3.force(), 42);
        assert_eq!(observed.load(Ordering::SeqCst), 1);

        // 4. Reentrant force() during evaluation panics cleanly and restores PENDING.
        let slot4: Rc<RefCell<Option<Rc<LazyThunk<i64>>>>> = Rc::new(RefCell::new(None));
        let slot4_c = slot4.clone();
        let attempts = Arc::new(AtomicUsize::new(0));
        let attempts_c = attempts.clone();
        let thunk4 = Rc::new(LazyThunk::new(move || {
            if attempts_c.fetch_add(1, Ordering::SeqCst) == 0 {
                let inner = slot4_c.borrow().as_ref().unwrap().clone();
                inner.force()
            } else {
                99_i64
            }
        }));
        *slot4.borrow_mut() = Some(thunk4.clone());
        assert!(std::panic::catch_unwind(std::panic::AssertUnwindSafe(|| thunk4.force())).is_err());
        assert_eq!(thunk4.force(), 99);
        *slot4.borrow_mut() = None;

        // 5. Panic inside into_value() still drops captured closure without leak.
        let into_drops = Arc::new(AtomicUsize::new(0));
        let t_into = DropTracker(into_drops.clone());
        let big = [11_u64; 8];
        let thunk5 = LazyThunk::new(move || {
            let _keep = (&t_into, &big);
            panic!("into_value boom");
        });
        assert!(std::panic::catch_unwind(std::panic::AssertUnwindSafe(move || {
            let _: i64 = thunk5.into_value();
        }))
        .is_err());
        assert_eq!(into_drops.load(Ordering::SeqCst), 1);

        // 6. ZST closure and over-aligned (> 8B) capture spilling to Box.
        #[repr(align(16))]
        struct Aligned16([u64; 2]);
        let zst_thunk = LazyThunk::new(|| 5_i32);
        assert_eq!(zst_thunk.force(), 5);
        let a16 = Aligned16([10, 20]);
        let aligned_thunk = LazyThunk::new(move || a16.0[0] + a16.0[1]);
        assert_eq!(aligned_thunk.force(), 30);
        assert_eq!(aligned_thunk.into_value(), 30);
    }

    #[test]
    fn test_phase_arena_overaligned_and_drop_panic_cleanup() {
        #[repr(align(32))]
        struct OverAligned([u64; 4]);
        struct PanicPayload(String);
        impl Drop for PanicPayload {
            fn drop(&mut self) {
                panic!("arena payload drop boom: {}", self.0);
            }
        }
        // Over-aligned type falls back to normal heap allocation.
        {
            let _arena = PhaseArena::enter();
            let p = PerceusPtr::new_arena(OverAligned([1, 2, 3, 4]));
            assert!(!p.is_immortal());
            assert!(p.is_unique());
            assert_eq!(p.0, [1, 2, 3, 4]);
        }
        // Panic during PhaseArenaGuard::drop must still free slabs and drop chunks.
        let res = std::panic::catch_unwind(std::panic::AssertUnwindSafe(|| {
            let _arena = PhaseArena::enter();
            let _p = PerceusPtr::new_arena(PanicPayload(String::from("arena-panic")));
        }));
        assert!(res.is_err());
    }

    #[test]
    fn test_multi_type_perceus_ptr_semantics() {
        #[derive(Clone, Debug, PartialEq)]
        struct Rec {
            n: i32,
            f: f64,
            s: String,
            b: bool,
        }
        #[derive(Clone, Debug, PartialEq)]
        enum Adt {
            Empty,
            Pair(Rec, Box<Adt>),
        }
        #[derive(Clone, Debug, PartialEq)]
        struct Newtype(f64);

        let mut p_num = PerceusPtr::new(Newtype(-0.0_f64));
        assert!(p_num.0.is_sign_negative());
        PerceusPtr::make_mut(&mut p_num).0 = f64::NAN;
        assert!(p_num.0.is_nan());
        let p_inf = PerceusPtr::new(f64::INFINITY);
        assert!(p_inf.is_infinite());

        let mut p_adt = PerceusPtr::new(Adt::Pair(
            Rec {
                n: -7,
                f: 0.25,
                s: String::from("ok"),
                b: true,
            },
            Box::new(Adt::Empty),
        ));
        let shared = p_adt.clone();
        if let Adt::Pair(rec, _) = PerceusPtr::make_mut(&mut p_adt) {
            rec.s.push('!');
        }
        assert_ne!(p_adt, shared);
        let lock = CellLock::new(p_adt);
        assert!(matches!(&**lock.lock(), Adt::Pair(r, _) if r.s == "ok!"));
    }

    #[test]
    fn test_lazy_thunk_inline_interior_mutability_force_and_into_value() {
        // 1. Inline Cell closure in into_value() (must not UB under Stacked or Tree Borrows).
        let c1 = Cell::new(10_i64);
        let t1 = LazyThunk::new(move || {
            c1.set(c1.get() + 5);
            c1.get()
        });
        assert_eq!(t1.into_value(), 15);

        // 2. Inline Cell closure in force(), including panic-then-retry and memoization.
        let c2 = Cell::new(0_i64);
        let t2 = LazyThunk::new(move || {
            let n = c2.get();
            c2.set(n + 1);
            if n == 0 {
                panic!("cell first try boom");
            }
            n * 10
        });
        assert!(std::panic::catch_unwind(std::panic::AssertUnwindSafe(|| t2.force())).is_err());
        assert_eq!(t2.force(), 10);
        assert_eq!(t2.force(), 10);
        assert_eq!(t2.into_value(), 10);

        // 3. Inline RefCell closure in force() and into_value().
        let rc1 = RefCell::new(100_i64);
        let t3 = LazyThunk::new(move || {
            *rc1.borrow_mut() += 23;
            *rc1.borrow()
        });
        assert_eq!(t3.into_value(), 123);

        let rc2 = RefCell::new(String::from("hi"));
        let t4 = LazyThunk::new(move || {
            rc2.borrow_mut().push('!');
            rc2.borrow().clone()
        });
        assert_eq!(t4.force(), "hi!");
        assert_eq!(t4.force(), "hi!");
        assert_eq!(t4.into_value(), "hi!");

        // 4. Inline CellLock closure in force() and into_value().
        let cl1 = CellLock::new(7_i64);
        let t5 = LazyThunk::new(move || {
            *cl1.lock() *= 6;
            *cl1.lock()
        });
        assert_eq!(t5.into_value(), 42);

        // 5. Inline Cell closure panicking inside into_value() with custom Drop touching Cell.
        struct CellDrop {
            cell: Cell<i64>,
            observed: Arc<AtomicUsize>,
        }
        impl Drop for CellDrop {
            fn drop(&mut self) {
                self.cell.set(self.cell.get() + 1);
                self.observed.store(self.cell.get() as usize, Ordering::SeqCst);
            }
        }
        let obs = Arc::new(AtomicUsize::new(0));
        let cd = CellDrop {
            cell: Cell::new(10),
            observed: obs.clone(),
        };
        let t6 = LazyThunk::new(move || -> i64 {
            cd.cell.set(cd.cell.get() + 5);
            panic!("inline cell drop boom");
        });
        assert!(std::panic::catch_unwind(std::panic::AssertUnwindSafe(move || t6.into_value())).is_err());
        assert_eq!(obs.load(Ordering::SeqCst), 16);

        // 6. Boxed (> 32B) and over-aligned (> 8B) closures capturing Cell/RefCell.
        #[repr(align(16))]
        struct AlignedCell(Cell<i64>, [u64; 1]);
        let ac = AlignedCell(Cell::new(3), [9]);
        let t7 = LazyThunk::new(move || {
            ac.0.set(ac.0.get() + ac.1[0] as i64);
            ac.0.get()
        });
        assert_eq!(t7.into_value(), 12);

        let big_cell = (Cell::new(1_i64), [2_u64; 5]);
        let t8 = LazyThunk::new(move || {
            big_cell.0.set(big_cell.0.get() + big_cell.1.iter().sum::<u64>() as i64);
            big_cell.0.get()
        });
        assert_eq!(t8.into_value(), 11);

        // 7. Non-Clone return type in into_value().
        struct NonClone(String);
        let t9 = LazyThunk::new(|| NonClone(String::from("non-clone")));
        assert_eq!(t9.into_value().0, "non-clone");
    }

    #[test]
    fn test_local_phase_arena_drop_panic_runs_all_remaining_destructors() {
        use std::rc::Rc;

        struct RcTracker(Rc<Cell<usize>>);
        impl Drop for RcTracker {
            fn drop(&mut self) {
                self.0.set(self.0.get() + 1);
            }
        }
        struct PanicPayload {
            tag: &'static str,
            _buf: String,
            _track: RcTracker,
        }
        impl Drop for PanicPayload {
            fn drop(&mut self) {
                panic!("arena panic: {}", self.tag);
            }
        }

        // 1. Single-chunk multi-allocation with two panicking payloads interleaved with heap Strings/Vecs.
        let drops = Rc::new(Cell::new(0));
        let res = std::panic::catch_unwind(std::panic::AssertUnwindSafe(|| {
            let _arena = PhaseArena::enter();
            let _early_str = PerceusPtr::new_arena((String::from("early-0"), RcTracker(drops.clone())));
            let _early_vec = PerceusPtr::new_arena((vec![1_i64, 2, 3, 4], RcTracker(drops.clone())));
            let _panic_1 = PerceusPtr::new_arena(PanicPayload {
                tag: "older-panic",
                _buf: String::from("buf-1"),
                _track: RcTracker(drops.clone()),
            });
            let _mid_str = PerceusPtr::new_arena((String::from("mid"), RcTracker(drops.clone())));
            let _panic_2 = PerceusPtr::new_arena(PanicPayload {
                tag: "newer-panic",
                _buf: String::from("buf-2"),
                _track: RcTracker(drops.clone()),
            });
            let _late_str = PerceusPtr::new_arena((String::from("late"), RcTracker(drops.clone())));
        }));
        let err = res.expect_err("arena drop must propagate first panic");
        let msg = err
            .downcast_ref::<String>()
            .map(String::as_str)
            .unwrap_or("");
        assert_eq!(msg, "arena panic: newer-panic");
        assert_eq!(drops.get(), 6, "all 6 arena payloads must be dropped even across multiple panics");

        // 2. Multi-chunk (> ARENA_DROP_CHUNK_CAP) panic cleanup across both drop_chunks[0] and last_drop.
        let chunk_drops = Rc::new(Cell::new(0));
        let total_fillers = ARENA_DROP_CHUNK_CAP + 4;
        let res2 = std::panic::catch_unwind(std::panic::AssertUnwindSafe(|| {
            let _arena = PhaseArena::enter();
            let _c0_early = PerceusPtr::new_arena((String::from("chunk0-early"), RcTracker(chunk_drops.clone())));
            let _c0_panic = PerceusPtr::new_arena(PanicPayload {
                tag: "chunk0-panic",
                _buf: String::from("chunk0-buf"),
                _track: RcTracker(chunk_drops.clone()),
            });
            for _ in 0..total_fillers {
                let _fill = PerceusPtr::new_arena(RcTracker(chunk_drops.clone()));
            }
            let _c1_early = PerceusPtr::new_arena((String::from("chunk1-early"), RcTracker(chunk_drops.clone())));
            let _c1_panic = PerceusPtr::new_arena(PanicPayload {
                tag: "chunk1-panic",
                _buf: String::from("chunk1-buf"),
                _track: RcTracker(chunk_drops.clone()),
            });
            let _c1_late = PerceusPtr::new_arena((String::from("chunk1-late"), RcTracker(chunk_drops.clone())));
        }));
        let err2 = res2.expect_err("multi-chunk arena drop must propagate first panic");
        let msg2 = err2
            .downcast_ref::<String>()
            .map(String::as_str)
            .unwrap_or("");
        assert_eq!(msg2, "arena panic: chunk1-panic");
        assert_eq!(
            chunk_drops.get(),
            total_fillers + 5,
            "every entry across all drop chunks must run its destructor"
        );
    }

    #[test]
    fn test_perceus_ptr_ieee754_partial_eq_and_partial_ord() {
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
        let z1 = PerceusPtr::new(());
        assert_eq!(z1, z1.clone());
    }

    #[test]
    fn test_local_lazy_cell_and_thunk_reentrant_force_inside_ready_clone() {
        use std::rc::{Rc, Weak};

        type ReentrantCell = LazyCell<Box<dyn Fn() -> ReentrantVal>, ReentrantVal>;

        struct ReentrantVal {
            n: i64,
            cell: Weak<ReentrantCell>,
            depth: Rc<Cell<usize>>,
        }
        impl Clone for ReentrantVal {
            fn clone(&self) -> Self {
                if self.depth.get() == 0 {
                    self.depth.set(1);
                    let nested = self.cell.upgrade().unwrap().force(|f| f());
                    assert_eq!(nested.n, self.n);
                    self.depth.set(0);
                }
                Self {
                    n: self.n,
                    cell: self.cell.clone(),
                    depth: self.depth.clone(),
                }
            }
        }

        let evals = Rc::new(Cell::new(0_usize));
        let depth = Rc::new(Cell::new(1_usize));
        let evals_c = evals.clone();
        let depth_c = depth.clone();
        let cell: Rc<ReentrantCell> = Rc::new_cyclic(|weak| {
            let weak_c = weak.clone();
            LazyCell::new(Box::new(move || {
                evals_c.set(evals_c.get() + 1);
                ReentrantVal {
                    n: 55,
                    cell: weak_c.clone(),
                    depth: depth_c.clone(),
                }
            }) as Box<dyn Fn() -> ReentrantVal>)
        });

        let first = cell.force(|f| f());
        assert_eq!(first.n, 55);
        assert_eq!(evals.get(), 1);
        // Enable reentrant force() inside T::clone() on the Ready fast path.
        depth.set(0);
        let second = cell.force(|f| f());
        assert_eq!(second.n, 55);
        assert_eq!(evals.get(), 1);

        // Same test for LazyThunk with Ready T::clone() reentrantly calling force().
        struct ReentrantThunkVal {
            n: i64,
            thunk: Weak<LazyThunk<ReentrantThunkVal>>,
            depth: Rc<Cell<usize>>,
        }
        impl Clone for ReentrantThunkVal {
            fn clone(&self) -> Self {
                if self.depth.get() == 0 {
                    self.depth.set(1);
                    let nested = self.thunk.upgrade().unwrap().force();
                    assert_eq!(nested.n, self.n);
                    self.depth.set(0);
                }
                Self {
                    n: self.n,
                    thunk: self.thunk.clone(),
                    depth: self.depth.clone(),
                }
            }
        }

        let thunk_evals = Rc::new(Cell::new(0_usize));
        let thunk_depth = Rc::new(Cell::new(1_usize));
        let te = thunk_evals.clone();
        let td = thunk_depth.clone();
        let thunk: Rc<LazyThunk<ReentrantThunkVal>> = Rc::new_cyclic(|weak| {
            let weak_c = weak.clone();
            LazyThunk::new(move || {
                te.set(te.get() + 1);
                ReentrantThunkVal {
                    n: 88,
                    thunk: weak_c.clone(),
                    depth: td.clone(),
                }
            })
        });
        assert_eq!(thunk.force().n, 88);
        thunk_depth.set(0);
        assert_eq!(thunk.force().n, 88);
        assert_eq!(thunk_evals.get(), 1);

        // Reentrant force() inside LazyCell F::drop cleanly observes Ready.
        struct ObserveCellOnDrop(Weak<LazyCell<Box<dyn Fn() -> i64>, i64>>, Rc<Cell<usize>>);
        impl Drop for ObserveCellOnDrop {
            fn drop(&mut self) {
                assert_eq!(self.0.upgrade().unwrap().force(|f| f()), 42);
                self.1.set(self.1.get() + 1);
            }
        }
        let observed = Rc::new(Cell::new(0_usize));
        let obs_c = observed.clone();
        let cell2: Rc<LazyCell<Box<dyn Fn() -> i64>, i64>> = Rc::new_cyclic(|weak| {
            let guard = ObserveCellOnDrop(weak.clone(), obs_c);
            LazyCell::new(Box::new(move || {
                let _keep = &guard;
                42_i64
            }) as Box<dyn Fn() -> i64>)
        });
        assert_eq!(cell2.force(|f| f()), 42);
        assert_eq!(observed.get(), 1);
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

    #[cfg(debug_assertions)]
    #[test]
    fn test_st_cell_debug_reentrant_panics() {
        let cell = STCell::new(10_i64);
        let _g1 = cell.lock();
        let res = std::panic::catch_unwind(std::panic::AssertUnwindSafe(|| {
            let _g2 = cell.lock();
        }));
        assert!(res.is_err());
    }
    #[test]
    fn test_local_task_scope_recycle_lazy_and_unwind() {
        let drops = Arc::new(AtomicUsize::new(0));
        let lazy_drops = Arc::new(AtomicUsize::new(0));
        let lazy = LazyCell::new({
            let ld = lazy_drops.clone();
            move || PerceusPtr::new_arena((String::from("local-lazy"), DropTracker(ld.clone())))
        });
        let mut first_base = 0usize;
        for round in 0..10_usize {
            let _task = PhaseArena::task_scope();
            let _nested = PhaseArena::task_scope();
            let p0 = PerceusPtr::new_arena((format!("r{round}"), DropTracker(drops.clone())));
            assert!(p0.is_immortal());
            let addr = p0.as_raw_u8().addr();
            if round == 0 {
                first_base = addr;
            } else {
                assert_eq!(addr, first_base, "local task_scope must recycle slab 0 in O(1)");
            }
            let lv = lazy.force(|f| f());
            assert!(!lv.is_immortal());
            assert_eq!(lv.0, "local-lazy");
        }
        assert_eq!(drops.load(Ordering::SeqCst), 10);
        let unwind_res = std::panic::catch_unwind(std::panic::AssertUnwindSafe(|| {
            let _task = PhaseArena::task_scope();
            let _p = PerceusPtr::new_arena((String::from("u"), DropTracker(drops.clone())));
            panic!("expected unwind");
        }));
        assert!(unwind_res.is_err());
        assert_eq!(drops.load(Ordering::SeqCst), 11);
        assert_eq!(lazy_drops.load(Ordering::SeqCst), 0);
        drop(lazy);
        assert_eq!(lazy_drops.load(Ordering::SeqCst), 1);
    }
}
