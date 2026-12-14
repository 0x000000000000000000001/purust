use std::ptr::NonNull;
use std::alloc::{alloc, dealloc, Layout};
use std::cell::{Cell, RefCell, RefMut, UnsafeCell};
use std::mem::{ManuallyDrop, MaybeUninit};
use std::ops::Deref;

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
        let mut state = self.0.borrow_mut();
        match &*state {
            LocalLazyState::Ready(value) => return value.clone(),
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
                let value = eval(guard.1.as_ref().unwrap());
                *self.0.borrow_mut() = LocalLazyState::Ready(value.clone());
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
    storage: [MaybeUninit<u64>; 4],
    call: unsafe fn(*const u8) -> T,
    drop_fn: unsafe fn(*mut u8),
}

impl<T> InlineThunk<T> {
    #[inline(always)]
    fn new<F: Fn() -> T + 'static>(f: F) -> Self {
        let mut storage = [MaybeUninit::<u64>::uninit(); 4];
        if std::mem::size_of::<F>() <= std::mem::size_of::<[u64; 4]>()
            && std::mem::align_of::<F>() <= std::mem::align_of::<u64>()
        {
            unsafe {
                std::ptr::write(storage.as_mut_ptr() as *mut F, f);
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
                std::ptr::write(storage.as_mut_ptr() as *mut *mut F, boxed);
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
        let value = unsafe {
            let thunk = &(*self.payload.get()).thunk;
            (thunk.call)(thunk.storage.as_ptr() as *const u8)
        };
        std::mem::forget(guard);
        let memo = value.clone();
        self.state.set(LAZY_THUNK_EMPTY);
        unsafe {
            let thunk = &mut (*self.payload.get()).thunk;
            (thunk.drop_fn)(thunk.storage.as_mut_ptr() as *mut u8);
            (*self.payload.get()).ready = ManuallyDrop::new(memo);
        }
        self.state.set(LAZY_THUNK_READY);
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
            let thunk = &mut (*self.payload.get()).thunk;
            struct DropThunk<'a, T>(&'a mut InlineThunk<T>);
            impl<T> Drop for DropThunk<'_, T> {
                #[inline(always)]
                fn drop(&mut self) {
                    unsafe { (self.0.drop_fn)(self.0.storage.as_mut_ptr() as *mut u8) };
                }
            }
            let guard = DropThunk(thunk);
            (guard.0.call)(guard.0.storage.as_ptr() as *const u8)
        }
    }
}

impl<T> Drop for LazyThunk<T> {
    #[inline]
    fn drop(&mut self) {
        match self.state.get() {
            LAZY_THUNK_PENDING => unsafe {
                let thunk = &mut (*self.payload.get()).thunk;
                (thunk.drop_fn)(thunk.storage.as_mut_ptr() as *mut u8);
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
    count: u32,
    data: T,
}

/// Whether `PerceusPtr<T>` uses the local `#[repr(C)]` leading `u32` refcount header.
pub const INLINE_PERCEUS_U32: bool = true;

/// Increment the refcount of a raw `PerceusPtr` payload pointer directly.
///
/// # Safety
/// `ptr` must be a valid `NonNull<PerceusBox<T>>` extracted from a live `PerceusPtr<T>`.
#[inline(always)]
pub unsafe fn inc_raw_u32(ptr: *mut u8) {
    unsafe {
        let count_ptr = ptr as *mut u32;
        let count = *count_ptr;
        if count != u32::MAX {
            *count_ptr = count.saturating_add(1);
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
        let count_ptr = ptr as *mut u32;
        let count = *count_ptr;
        if count > 1 {
            if count != u32::MAX {
                *count_ptr = count - 1;
            }
            true
        } else {
            false
        }
    }
}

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
            std::ptr::write(ptr, PerceusBox { count: 1, data });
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
            std::ptr::write(ptr, PerceusBox { count: Self::STICKY_COUNT, data });
            PerceusPtr {
                ptr: NonNull::new_unchecked(ptr),
            }
        }
    }

    /// Override the reference count directly in unit tests.
    #[cfg(test)]
    pub unsafe fn set_count(&self, count: u32) {
        let b = self.ptr.as_ptr();
        unsafe { (*b).count = count; }
    }

    /// Return the raw pointer to the `PerceusBox` header (whose leading `u32` is the refcount).
    #[inline(always)]
    pub fn as_raw_u8(&self) -> *mut u8 {
        self.ptr.as_ptr() as *mut u8
    }

    /// Return the allocation address as a stable pointer identity key.
    #[inline(always)]
    pub fn as_identity_ptr(&self) -> usize {
        self.ptr.as_ptr() as usize
    }

    /// Return whether this pointer is uniquely owned (enabling FBIP reuse).
    #[inline(always)]
    pub fn is_unique(&self) -> bool {
        unsafe { self.ptr.as_ref().count == 1 }
    }

    /// Return the current reference count.
    #[inline(always)]
    pub fn count(&self) -> u32 {
        unsafe { self.ptr.as_ref().count }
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

    #[inline(always)]
    pub fn make_mut(this: &mut Self) -> &mut T {
        if !this.is_unique() {
            Self::make_mut_slow(this);
        }
        unsafe { &mut (*this.ptr.as_ptr()).data }
    }

    /// Unsafe mutation without checking refcount. Used for LetRec knot-tying.
    #[inline(always)]
    pub unsafe fn force_mut(this: &mut Self) -> &mut T {
        unsafe { &mut (*this.ptr.as_ptr()).data }
    }
}

impl<T> Clone for PerceusPtr<T> {
    #[inline(always)]
    fn clone(&self) -> Self {
        unsafe {
            let b = self.ptr.as_ptr();
            let count = (*b).count;
            if count != Self::STICKY_COUNT {
                // `saturating_add` guards against overflow: saturating at
                // `STICKY_COUNT` leaks the allocation rather than freeing it early.
                (*b).count = count.saturating_add(1);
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
            let count = (*b).count;
            if count == 1 {
                drop_perceus_slow(b);
            } else if count != Self::STICKY_COUNT {
                (*b).count = count - 1;
            }
        }
    }
}

#[cold]
#[inline(never)]
unsafe fn drop_perceus_slow<T>(b: *mut PerceusBox<T>) {
    unsafe {
        std::ptr::drop_in_place(&mut (*b).data);
        dealloc(b as *mut u8, Layout::new::<PerceusBox<T>>());
    }
}

impl<T> Deref for PerceusPtr<T> {
    type Target = T;
    #[inline(always)]
    fn deref(&self) -> &Self::Target {
        unsafe { &self.ptr.as_ref().data }
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use std::sync::atomic::{AtomicUsize, Ordering};

    use std::sync::Arc;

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
        {
            let ptr1 = PerceusPtr::new(DropTracker(drop_count.clone()));
            unsafe { ptr1.set_count(PerceusPtr::<DropTracker>::STICKY_COUNT) };
            
            let ptr2 = ptr1.clone();
            assert_eq!(ptr1.count(), PerceusPtr::<DropTracker>::STICKY_COUNT);
            assert_eq!(ptr2.count(), PerceusPtr::<DropTracker>::STICKY_COUNT);
            
            drop(ptr1);
            // Drop shouldn't decrement
            assert_eq!(ptr2.count(), PerceusPtr::<DropTracker>::STICKY_COUNT);
            
            drop(ptr2);
            // DropTracker shouldn't be dropped, memory is leaked deliberately
        }
        assert_eq!(drop_count.load(Ordering::SeqCst), 0);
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
}
