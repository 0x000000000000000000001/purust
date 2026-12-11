use std::ptr::NonNull;
use std::alloc::{alloc, dealloc, Layout};
use std::cell::{RefCell, RefMut};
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

#[repr(C)]
struct PerceusBox<T> {
    count: u32,
    data: T,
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

    /// Override the reference count directly in unit tests.
    #[cfg(test)]
    pub unsafe fn set_count(&self, count: u32) {
        let b = self.ptr.as_ptr();
        unsafe { (*b).count = count; }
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
    #[inline(always)]
    pub fn make_mut(this: &mut Self) -> &mut T {
        if !this.is_unique() {
            *this = PerceusPtr::new((**this).clone());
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
}
