use std::alloc::{alloc, dealloc, Layout};
use std::ops::Deref;
use std::ptr::NonNull;
use std::sync::atomic::{AtomicU32, Ordering};
use std::sync::{Condvar, Mutex, MutexGuard};
use std::thread::{self, ThreadId};

/// Thread-safe interior-mutable lock matching the single-threaded `RefCell` API.
pub struct CellLock<T>(Mutex<T>);

pub type CellLockGuard<'a, T> = MutexGuard<'a, T>;

impl<T> CellLock<T> {
    #[inline(always)]
    pub fn new(value: T) -> Self {
        Self(Mutex::new(value))
    }

    #[inline(always)]
    pub fn lock(&self) -> CellLockGuard<'_, T> {
        self.0.lock().unwrap_or_else(|poisoned| poisoned.into_inner())
    }
}

enum ThreadedLazyState<F, T> {
    Pending(F),
    Evaluating(ThreadId),
    Ready(T),
}

/// Thread-safe lazy memoization cell matching the single-threaded `LazyCell` API.
pub struct LazyCell<F, T> {
    state: Mutex<ThreadedLazyState<F, T>>,
    changed: Condvar,
}

impl<F, T> LazyCell<F, T> {
    #[inline]
    pub fn new(init: F) -> Self {
        Self {
            state: Mutex::new(ThreadedLazyState::Pending(init)),
            changed: Condvar::new(),
        }
    }

    pub fn force(&self, eval: impl FnOnce(&F) -> T) -> T
    where
        T: Clone,
    {
        let owner = thread::current().id();
        let mut state = self
            .state
            .lock()
            .unwrap_or_else(|poisoned| poisoned.into_inner());
        loop {
            match &*state {
                ThreadedLazyState::Ready(value) => return value.clone(),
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
                    let value = eval(guard.1.as_ref().unwrap());
                    *self
                        .state
                        .lock()
                        .unwrap_or_else(|poisoned| poisoned.into_inner()) =
                        ThreadedLazyState::Ready(value.clone());
                    let cb = guard.1.take();
                    self.changed.notify_all();
                    drop(cb);
                    return value;
                }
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
    pub fn into_value(self) -> T
    where
        T: Clone,
    {
        match self.0.state.into_inner().unwrap_or_else(|p| p.into_inner()) {
            ThreadedLazyState::Ready(v) => v,
            ThreadedLazyState::Pending(f) => f(),
            ThreadedLazyState::Evaluating(_) => {
                panic!("Data.Lazy.force: reentrant evaluation");
            }
        }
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
const SHARED_BIT: u32 = 0x4000_0000;
/// Counts at or above this threshold are permanently immortal (never decremented or freed).
const STICKY_THRESHOLD: u32 = 0xC000_0000;
/// Midpoint inside `[STICKY_THRESHOLD, u32::MAX]` giving >536M margin against racing inc/dec.
const STICKY_SENTINEL: u32 = 0xE000_0000;

/// Threaded `PerceusPtr<T>` uses a `#[repr(C)]` leading `AtomicU32` refcount header.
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
        let count = &*(ptr as *const AtomicU32);
        if count.load(Ordering::Relaxed) >= STICKY_THRESHOLD {
            return false;
        }
        count.swap(STICKY_SENTINEL, Ordering::AcqRel) < STICKY_THRESHOLD
    }
}

/// Increment the atomic refcount of a raw `PerceusPtr` header pointer directly.
///
/// Immortal allocations (`count >= STICKY_THRESHOLD`) perform only a relaxed read,
/// avoiding cache-line writes on shared global CAFs across threads.
///
/// # Safety
/// `ptr` must be a valid `NonNull<PerceusBox<T>>` extracted from a live `PerceusPtr<T>`.
#[inline(always)]
pub unsafe fn inc_raw_u32(ptr: *mut u8) {
    unsafe {
        let count = &*(ptr as *const AtomicU32);
        let cur = count.load(Ordering::Relaxed);
        if cur >= STICKY_THRESHOLD {
            return;
        }
        if cur >= SHARED_BIT {
            count.fetch_add(1, Ordering::Relaxed);
            return;
        }
        // First clone of a never-shared allocation (`cur == 1`): atomically set
        // `SHARED_BIT` and bump count to 2. Because `PerceusPtr` is `Sync`, two
        // threads may race through `&PerceusPtr`; if CAS fails, `SHARED_BIT` (or
        // `STICKY_SENTINEL`) is already set and cannot revert.
        if count
            .compare_exchange(1, SHARED_BIT | 2, Ordering::Relaxed, Ordering::Relaxed)
            .is_err()
        {
            if count.load(Ordering::Relaxed) < STICKY_THRESHOLD {
                count.fetch_add(1, Ordering::Relaxed);
            }
        }
    }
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
        let count = &*(ptr as *const AtomicU32);
        let cur = count.load(Ordering::Relaxed);
        if cur == 1 {
            // Never cloned: zero atomic RMW, zero Acquire fence.
            return false;
        }
        if cur >= STICKY_THRESHOLD {
            return true;
        }
        if cur == (SHARED_BIT | 1) {
            // Last reference to a previously shared allocation: synchronize with
            // prior Release decrements from other threads without an RMW.
            std::sync::atomic::fence(Ordering::Acquire);
            return false;
        }
        if count.fetch_sub(1, Ordering::Release) == (SHARED_BIT | 1) {
            std::sync::atomic::fence(Ordering::Acquire);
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
    if cur == (SHARED_BIT | 1) {
        std::sync::atomic::fence(Ordering::Acquire);
        return true;
    }
    false
}

/// Shared immutable data with copy-on-write updates in concurrent programs.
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

    #[inline(always)]
    pub fn as_raw_u8(&self) -> *mut u8 {
        self.ptr.as_ptr() as *mut u8
    }

    #[inline(always)]
    pub fn as_identity_ptr(&self) -> usize {
        self.ptr.as_ptr() as usize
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
        unsafe { &self.ptr.as_ref().data }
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
        unsafe { is_unique_atomic(&self.ptr.as_ref().count) }
    }

    #[inline(always)]
    pub fn count(&self) -> u32 {
        let raw = unsafe { self.ptr.as_ref().count.load(Ordering::Relaxed) };
        if raw >= STICKY_THRESHOLD { raw } else { raw & !SHARED_BIT }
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
            unsafe { dealloc(self.0 as *mut u8, Layout::new::<PerceusBox<T>>()); }
        }
    }
    let _guard = DeallocGuard(b);
    unsafe { std::ptr::drop_in_place(&mut (*b).data); }
}

impl<T> AsRef<T> for PerceusPtr<T> {
    #[inline(always)]
    fn as_ref(&self) -> &T {
        unsafe { &self.ptr.as_ref().data }
    }
}

impl<T: PartialEq> PartialEq for PerceusPtr<T> {
    #[inline(always)]
    fn eq(&self, other: &Self) -> bool {
        self.ptr == other.ptr || **self == **other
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
        unsafe { &self.ptr.as_ref().data }
    }
}

#[cfg(test)]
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
        let immortal_drops = Arc::new(AtomicUsize::new(0));
        let immortal = PerceusPtr::new_immortal((42_i64, DropTracker(immortal_drops.clone())));
        assert_eq!(immortal.count(), PerceusPtr::<(i64, DropTracker)>::STICKY_COUNT);
        let mut handles = Vec::new();
        for _ in 0..8 {
            let p = immortal.clone();
            handles.push(thread::spawn(move || {
                for _ in 0..2000 {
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

        // Concurrent raw clone / dec_shared_raw_u32 / drop_unique_raw race test.
        let drops = Arc::new(AtomicUsize::new(0));
        let rounds = 2000_usize;
        for i in 0..rounds {
            let raw = PerceusPtr::new((i as i64, DropTracker(drops.clone()))).into_raw();
            let raw_addr = raw as usize;
            let mut hs = Vec::new();
            for _ in 0..4 {
                unsafe { inc_raw_u32(raw); }
                hs.push(thread::spawn(move || {
                    let p = raw_addr as *mut u8;
                    unsafe {
                        assert_eq!(PerceusPtr::<(i64, DropTracker)>::ref_from_raw(p).0, i as i64);
                        if !dec_shared_raw_u32(p) {
                            PerceusPtr::<(i64, DropTracker)>::drop_unique_raw(p);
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
        let dropped = Arc::new(AtomicUsize::new(0));
        let p = PerceusPtr::new((99_i64, DropTracker(dropped.clone())));
        let mut hs = Vec::new();
        for tid in 0..8 {
            let c = p.clone();
            hs.push(thread::spawn(move || {
                for i in 0..4000 {
                    if tid == 0 && i == 100 {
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
    }

    #[test]
    fn test_concurrent_clone_from_shared_ref_at_count_one() {
        // PerceusPtr is Sync: multiple threads can borrow &PerceusPtr when count == 1
        // and call clone() concurrently. Refcount must never lose an increment.
        for _ in 0..200 {
            let dropped = Arc::new(AtomicUsize::new(0));
            let p = PerceusPtr::new((77_i64, DropTracker(dropped.clone())));
            assert_eq!(p.count(), 1);
            let p_ref = &p;
            thread::scope(|s| {
                for _ in 0..8 {
                    s.spawn(move || {
                        for _ in 0..500 {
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
        for round in 0..500_usize {
            let dropped = Arc::new(AtomicUsize::new(0));
            let mut p = PerceusPtr::new((vec![round as i64], DropTracker(dropped.clone())));
            assert!(p.is_unique());
            PerceusPtr::get_mut(&mut p).expect("unshared unique").0.push(1);
            let mut hs = Vec::new();
            for _ in 0..4 {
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
}
