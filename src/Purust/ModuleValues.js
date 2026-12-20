// Typed storage is local to each binding. The small shared wait graph contains
// only thread/cell identities, never PureScript values or callbacks.
export const runtime = String.raw`
pub mod module_values {
    use std::collections::HashMap;
    use std::panic::{catch_unwind, resume_unwind, AssertUnwindSafe};
    use std::sync::atomic::{AtomicPtr, Ordering};
    use std::sync::{Condvar, Mutex, OnceLock};
    use std::thread::{self, ThreadId};

    static ENTER_IMMORTAL_HEAP: AtomicPtr<()> = AtomicPtr::new(std::ptr::null_mut());
    static LEAVE_IMMORTAL_HEAP: AtomicPtr<()> = AtomicPtr::new(std::ptr::null_mut());

    /// Register allocator hooks (such as a dedicated mimalloc heap) so permanent
    /// module values and immortal singletons pack into dedicated pages instead of
    /// pinning transient heap pages.
    pub fn register_immortal_heap_hooks(
        enter: unsafe fn() -> *mut std::ffi::c_void,
        leave: unsafe fn(*mut std::ffi::c_void),
    ) {
        LEAVE_IMMORTAL_HEAP.store(leave as *mut (), Ordering::Relaxed);
        ENTER_IMMORTAL_HEAP.store(enter as *mut (), Ordering::Release);
    }

    struct ImmortalHeapGuard {
        prev: *mut std::ffi::c_void,
        leave: *mut (),
    }

    impl ImmortalHeapGuard {
        #[inline]
        fn enter() -> Self {
            super::pause_phase_arena();
            let enter_ptr = ENTER_IMMORTAL_HEAP.load(Ordering::Acquire);
            if enter_ptr.is_null() {
                return Self { prev: std::ptr::null_mut(), leave: std::ptr::null_mut() };
            }
            let leave = LEAVE_IMMORTAL_HEAP.load(Ordering::Relaxed);
            let enter_fn: unsafe fn() -> *mut std::ffi::c_void = unsafe { std::mem::transmute(enter_ptr) };
            let prev = unsafe { enter_fn() };
            Self { prev, leave }
        }
    }

    impl Drop for ImmortalHeapGuard {
        #[inline]
        fn drop(&mut self) {
            if !self.leave.is_null() {
                let leave_fn: unsafe fn(*mut std::ffi::c_void) = unsafe { std::mem::transmute(self.leave) };
                unsafe { leave_fn(self.prev) };
            }
            super::resume_phase_arena();
        }
    }

    #[inline]
    pub fn with_immortal_heap<R>(f: impl FnOnce() -> R) -> R {
        let _guard = ImmortalHeapGuard::enter();
        f()
    }

    enum State { Running(ThreadId), Poisoned }
    struct Wait { owner: ThreadId, cell: usize }
    struct Coord {
        states: HashMap<usize, State>,
        waits: HashMap<ThreadId, Wait>,
    }
    static COORD: OnceLock<(Mutex<Coord>, Condvar)> = OnceLock::new();

    fn coord() -> &'static (Mutex<Coord>, Condvar) {
        COORD.get_or_init(|| with_immortal_heap(|| {
            let pair = (
                Mutex::new(Coord { states: HashMap::new(), waits: HashMap::new() }),
                Condvar::new(),
            );
            // Touch mutex and condvar once inside the immortal heap so platform
            // lazy OS primitive boxes (e.g. macOS pthread_mutex_t / pthread_cond_t)
            // allocate in the immortal heap rather than pinning transient pages.
            let _g = pair.0.lock().unwrap();
            pair.1.notify_all();
            drop(_g);
            pair
        }))
    }

    pub struct Cell<T> {
        value: OnceLock<T>,
    }
    impl<T: super::PurustFreeze> Cell<T> {
        #[inline(always)]
        pub fn get_or_init_immortal(&self, name: &'static str, init: impl FnOnce() -> T) -> &T {
            if let Some(value) = self.value.get() { return value; }
            self.init_slow(name, move || {
                let v = init();
                super::PurustFreeze::freeze_immortal(&v);
                v
            })
        }
    }
    impl<T> Cell<T> {
        pub const fn new() -> Self {
            Self { value: OnceLock::new() }
        }

        #[inline(always)]
        pub fn get_or_init(&self, name: &'static str, init: impl FnOnce() -> T) -> &T {
            if let Some(value) = self.value.get() { return value; }
            self.init_slow(name, init)
        }

        #[cold]
        #[inline(never)]
        fn init_slow(&self, name: &'static str, init: impl FnOnce() -> T) -> &T {
            let current = thread::current().id();
            let key = self as *const Self as usize;
            let (lock, ready) = coord();
            let mut guard = lock.lock().unwrap();
            loop {
                if let Some(value) = self.value.get() {
                    return value;
                }
                match guard.states.get(&key) {
                    Some(State::Poisoned) => {
                        drop(guard);
                        panic!("module value initialization previously failed: {}", name);
                    }
                    Some(State::Running(owner)) => {
                        let owner = *owner;
                        let mut next = owner;
                        loop {
                            if next == current {
                                drop(guard);
                                panic!("cyclic module value initialization: {}", name);
                            }
                            match guard.waits.get(&next) {
                                Some(wait) => next = wait.owner,
                                None => break,
                            }
                        }
                        with_immortal_heap(|| {
                            guard.waits.insert(current, Wait { owner, cell: key });
                        });
                        guard = ready.wait(guard).unwrap();
                        guard.waits.remove(&current);
                    }
                    None => {
                        with_immortal_heap(|| {
                            guard.states.insert(key, State::Running(current));
                        });
                        break;
                    }
                }
            }
            drop(guard);
            // No coordination lock is held while executing user code, cloning
            // its result, or unwinding its destructors. Failure is permanent:
            // callers never silently replay a partially executed initializer.
            let outcome = catch_unwind(AssertUnwindSafe(move || with_immortal_heap(init)));
            let failure = match outcome {
                Ok(value) => {
                    assert!(self.value.set(value).is_ok(), "module value initialized twice");
                    None
                }
                Err(error) => Some(error),
            };
            let mut guard = lock.lock().unwrap();
            if failure.is_some() {
                with_immortal_heap(|| {
                    guard.states.insert(key, State::Poisoned);
                });
            } else {
                guard.states.remove(&key);
            }
            // Remove completed dependencies before this owner can start another
            // initialization. Otherwise stale wait edges could report a cycle.
            guard.waits.retain(|_, wait| wait.cell != key);
            ready.notify_all();
            drop(guard);
            if let Some(error) = failure { resume_unwind(error); }
            self.value.get().unwrap()
        }
    }
}
`;
