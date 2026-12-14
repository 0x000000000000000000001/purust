use std::ops::Deref;
use std::sync::{Arc, Condvar, Mutex, MutexGuard};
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

/// Threaded `PerceusPtr<T>` delegates to `Arc<T>`, not the local `u32` header.
pub const INLINE_PERCEUS_U32: bool = false;

#[inline(always)]
pub unsafe fn inc_raw_u32(_ptr: *mut u8) {}

#[inline(always)]
pub unsafe fn dec_shared_raw_u32(_ptr: *mut u8) -> bool {
    false
}

/// Shared immutable data with copy-on-write updates in concurrent programs.
pub struct PerceusPtr<T>(Arc<T>);

impl<T> PerceusPtr<T> {
    pub const STICKY_COUNT: u32 = u32::MAX;
    pub fn new(value: T) -> Self {
        Self(Arc::new(value))
    }
    pub fn new_immortal(value: T) -> Self {
        let arc = Arc::new(value);
        std::mem::forget(Arc::clone(&arc));
        Self(arc)
    }
    #[inline(always)]
    pub fn as_raw_u8(&self) -> *mut u8 {
        std::ptr::null_mut()
    }
    #[inline(always)]
    pub fn as_identity_ptr(&self) -> usize {
        Arc::as_ptr(&self.0) as usize
    }
    pub fn is_unique(&self) -> bool {
        Arc::strong_count(&self.0) == 1
    }
    pub fn count(&self) -> u32 {
        Arc::strong_count(&self.0).min(u32::MAX as usize) as u32
    }
    pub fn drop_explicit(self) {}
}
impl<T: Clone> PerceusPtr<T> {
    #[inline(never)]
    pub fn make_mut(this: &mut Self) -> &mut T {
        Arc::make_mut(&mut this.0)
    }
    /// Initialization is permitted only before the value has been shared.
    pub unsafe fn force_mut(this: &mut Self) -> &mut T {
        Arc::get_mut(&mut this.0).expect("cannot initialize a published value")
    }
}
impl<T> Clone for PerceusPtr<T> {
    fn clone(&self) -> Self {
        Self(self.0.clone())
    }
}
impl<T> Deref for PerceusPtr<T> {
    type Target = T;
    fn deref(&self) -> &T {
        &self.0
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use std::sync::atomic::{AtomicUsize, Ordering};
    use std::thread;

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
}
