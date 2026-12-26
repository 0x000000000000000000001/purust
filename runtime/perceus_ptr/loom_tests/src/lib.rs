#![allow(unexpected_cfgs)]

#[cfg(loom)]
#[path = "../../src/threaded.rs"]
pub mod threaded;

#[cfg(all(test, loom))]
mod tests {
    use super::threaded::*;
    use loom::cell::UnsafeCell as LoomCell;
    use loom::sync::atomic::{AtomicUsize, Ordering};
    use loom::sync::Arc;
    use loom::thread;

    struct TrackedDrop {
        cell: LoomCell<u64>,
        drops: Arc<AtomicUsize>,
    }

    impl TrackedDrop {
        fn new(val: u64, drops: Arc<AtomicUsize>) -> Self {
            Self {
                cell: LoomCell::new(val),
                drops,
            }
        }

        fn read(&self) -> u64 {
            self.cell.with(|p| unsafe { *p })
        }

        fn write(&mut self, val: u64) {
            self.cell.with_mut(|p| unsafe { *p = val });
        }
    }

    impl Clone for TrackedDrop {
        fn clone(&self) -> Self {
            Self {
                cell: LoomCell::new(self.read()),
                drops: self.drops.clone(),
            }
        }
    }

    impl Drop for TrackedDrop {
        fn drop(&mut self) {
            // Mutate via LoomCell::with_mut in Drop so Loom proves strict happens-before
            // between all prior readers on other threads and final deallocation.
            self.cell.with_mut(|p| unsafe { *p = u64::MAX });
            self.drops.fetch_add(1, Ordering::SeqCst);
        }
    }

    #[test]
    fn loom_clone_from_shared_ref_at_count_one() {
        loom::model(|| {
            let drops = Arc::new(AtomicUsize::new(0));
            let holder = Arc::new(PerceusPtr::new(TrackedDrop::new(77, drops.clone())));
            assert_eq!(holder.count(), 1);

            let h1 = holder.clone();
            let h2 = holder.clone();
            let t1 = thread::spawn(move || {
                let c = (*h1).clone();
                assert_eq!(c.read(), 77);
                drop(c);
            });
            let t2 = thread::spawn(move || {
                let c = (*h2).clone();
                assert_eq!(c.read(), 77);
                drop(c);
            });
            t1.join().unwrap();
            t2.join().unwrap();

            assert_eq!(holder.count(), 1);
            assert!(holder.is_unique());
            assert_eq!(drops.load(Ordering::SeqCst), 0);
            drop(holder);
            assert_eq!(drops.load(Ordering::SeqCst), 1);
        });
    }

    #[test]
    fn loom_concurrent_drop_last_reference_causality() {
        loom::model(|| {
            let drops = Arc::new(AtomicUsize::new(0));
            let p1 = PerceusPtr::new(TrackedDrop::new(123, drops.clone()));
            let p2 = p1.clone();
            let p3 = p1.clone();

            let t1 = thread::spawn(move || {
                assert_eq!(p2.read(), 123);
                drop(p2);
            });
            let t2 = thread::spawn(move || {
                assert_eq!(p3.read(), 123);
                drop(p3);
            });
            assert_eq!(p1.read(), 123);
            drop(p1);

            t1.join().unwrap();
            t2.join().unwrap();
            assert_eq!(drops.load(Ordering::SeqCst), 1);
        });
    }

    #[test]
    fn loom_shared_then_unique_make_mut_and_force_mut_causality() {
        loom::model(|| {
            let drops = Arc::new(AtomicUsize::new(0));
            let mut p1 = PerceusPtr::new(TrackedDrop::new(10, drops.clone()));
            let p2 = p1.clone();

            let t1 = thread::spawn(move || {
                assert_eq!(p2.read(), 10);
                drop(p2);
            });

            // Once p1 observes is_unique() == true, its Acquire fence must synchronize
            // with t1's read + Release decrement so mutating the LoomCell is race-free.
            while !p1.is_unique() {
                thread::yield_now();
            }
            let before = p1.as_identity_ptr();
            PerceusPtr::make_mut(&mut p1).write(42);
            assert_eq!(p1.as_identity_ptr(), before);
            unsafe {
                PerceusPtr::force_mut(&mut p1).write(99);
            }
            assert_eq!(p1.read(), 99);

            t1.join().unwrap();
            let inner = PerceusPtr::try_unwrap(p1).ok().expect("must unwrap uniquely");
            assert_eq!(inner.read(), 99);
            drop(inner);
            assert_eq!(drops.load(Ordering::SeqCst), 1);
        });
    }

    #[test]
    fn loom_raw_inc_dec_and_drop_unique_raw() {
        struct SendRaw(*mut u8);
        unsafe impl Send for SendRaw {}

        loom::model(|| {
            let drops = Arc::new(AtomicUsize::new(0));
            let raw = PerceusPtr::new(TrackedDrop::new(55, drops.clone())).into_raw();
            unsafe {
                inc_raw_u32(raw);
                inc_raw_u32(raw);
            }
            let r1 = SendRaw(raw);
            let r2 = SendRaw(raw);
            let t1 = thread::spawn(move || {
                let p = r1.0;
                unsafe {
                    assert_eq!(PerceusPtr::<TrackedDrop>::ref_from_raw(p).read(), 55);
                    if !dec_shared_raw_u32(p) {
                        PerceusPtr::<TrackedDrop>::drop_unique_raw(p);
                    }
                }
            });
            let t2 = thread::spawn(move || {
                let p = r2.0;
                unsafe {
                    assert_eq!(PerceusPtr::<TrackedDrop>::ref_from_raw(p).read(), 55);
                    if !dec_shared_raw_u32(p) {
                        PerceusPtr::<TrackedDrop>::drop_unique_raw(p);
                    }
                }
            });
            unsafe {
                assert_eq!(PerceusPtr::<TrackedDrop>::ref_from_raw(raw).read(), 55);
                if !dec_shared_raw_u32(raw) {
                    PerceusPtr::<TrackedDrop>::drop_unique_raw(raw);
                }
            }
            t1.join().unwrap();
            t2.join().unwrap();
            assert_eq!(drops.load(Ordering::SeqCst), 1);
        });
    }

    #[test]
    fn loom_mark_immortal_racing_with_clone_drop_and_second_mark() {
        loom::model(|| {
            let drops = Arc::new(AtomicUsize::new(0));
            let p1 = PerceusPtr::new(TrackedDrop::new(9, drops.clone()));
            let raw = p1.as_raw_u8();
            let p2 = p1.clone();
            let p3 = p1.clone();

            let t1 = thread::spawn(move || {
                let won = p2.mark_immortal();
                let c = p2.clone();
                assert_eq!(c.read(), 9);
                drop(c);
                drop(p2);
                won
            });
            let t2 = thread::spawn(move || {
                let c = p3.clone();
                assert_eq!(c.read(), 9);
                drop(c);
                drop(p3);
            });
            let main_won = p1.mark_immortal();
            let t1_won = t1.join().unwrap();
            t2.join().unwrap();

            // Exactly one racing mark_immortal caller may observe the transition.
            assert!(main_won ^ t1_won);
            assert!(p1.is_immortal());
            assert!(!p1.is_unique());
            drop(p1);
            assert_eq!(drops.load(Ordering::SeqCst), 0);
            unsafe {
                PerceusPtr::<TrackedDrop>::drop_unique_raw(raw);
            }
            assert_eq!(drops.load(Ordering::SeqCst), 1);
        });
    }

    #[test]
    fn loom_sticky_saturation_monotonicity_under_concurrent_inc_and_dec() {
        loom::model(|| {
            let drops = Arc::new(AtomicUsize::new(0));
            let p1 = PerceusPtr::new(TrackedDrop::new(33, drops.clone()));
            let raw = p1.as_raw_u8();
            let p2 = p1.clone();
            let p3 = p1.clone();

            // Position raw count at SHARED_SATURATE_THRESHOLD + 1 so that even if t2 drops
            // first, t1's clone still observes >= SHARED_SATURATE_THRESHOLD and promotes to
            // STICKY_SENTINEL while racing against concurrent dec_shared_raw_u32 calls.
            unsafe {
                p1.set_raw_count(0x7FFF_0000 + 1);
            }

            let t1 = thread::spawn(move || {
                let c = p2.clone();
                assert!(c.is_immortal());
                assert_eq!(c.read(), 33);
                drop(c);
                drop(p2);
            });
            let t2 = thread::spawn(move || {
                assert_eq!(p3.read(), 33);
                drop(p3);
            });

            t1.join().unwrap();
            t2.join().unwrap();

            // Monotonicity: once promoted, count must remain >= STICKY_THRESHOLD despite
            // concurrent decrements, and payload must never be dropped by PerceusPtr::drop.
            assert!(p1.is_immortal());
            assert_eq!(drops.load(Ordering::SeqCst), 0);
            drop(p1);
            assert_eq!(drops.load(Ordering::SeqCst), 0);
            unsafe {
                PerceusPtr::<TrackedDrop>::drop_unique_raw(raw);
            }
            assert_eq!(drops.load(Ordering::SeqCst), 1);
        });
    }

    #[test]
    fn loom_sticky_boundary_exact_or_immortal() {
        // Starting at SHARED_SATURATE_THRESHOLD - 1 with 1 concurrent clone + 1 concurrent drop:
        // either the clone wins first and hits exact saturation / stays finite without losing
        // any refcount update, or once any thread observes is_immortal() it stays immortal.
        loom::model(|| {
            let drops = Arc::new(AtomicUsize::new(0));
            let p1 = PerceusPtr::new(TrackedDrop::new(44, drops.clone()));
            let raw = p1.as_raw_u8();
            let p2 = p1.clone();
            let p3 = p1.clone();

            let start = 0x7FFF_0000_u32 - 1;
            unsafe {
                p1.set_raw_count(start);
            }

            let t1 = thread::spawn(move || {
                let c1 = p2.clone();
                let c2 = c1.clone();
                let saw_sticky = c2.is_immortal();
                assert_eq!(c2.read(), 44);
                drop(c2);
                drop(c1);
                drop(p2);
                saw_sticky
            });
            let t2 = thread::spawn(move || {
                assert_eq!(p3.read(), 44);
                drop(p3);
            });

            let saw_sticky = t1.join().unwrap();
            t2.join().unwrap();

            if saw_sticky {
                assert!(p1.is_immortal());
            } else {
                // Both p2 and p3 dropped; raw count must equal start - 2 (no lost updates).
                assert_eq!(p1.raw_count(), start - 2);
            }
            assert_eq!(drops.load(Ordering::SeqCst), 0);
            // Force clean teardown regardless of whether this schedule saturated or stayed at start - 2.
            unsafe {
                p1.set_raw_count(0x4000_0000 | 1);
            }
            drop(p1);
            assert_eq!(drops.load(Ordering::SeqCst), 1);
            let _ = raw;
        });
    }

    #[test]
    fn loom_make_mut_cow_vs_concurrent_reader_and_force_mut_guard() {
        loom::model(|| {
            let drops = Arc::new(AtomicUsize::new(0));
            let mut p1 = PerceusPtr::new(TrackedDrop::new(10, drops.clone()));
            let p2 = p1.clone();

            let t1 = thread::spawn(move || {
                assert_eq!(p2.read(), 10);
                drop(p2);
            });

            // Regardless of whether t1 has dropped p2 yet or not, make_mut must safely
            // either mutate in place (if t1 already dropped) or COW-clone (if t1 still holds p2).
            PerceusPtr::make_mut(&mut p1).write(20);
            assert_eq!(p1.read(), 20);
            assert!(p1.is_unique());
            // Since make_mut returned unique ownership, force_mut is always valid now.
            unsafe {
                PerceusPtr::force_mut(&mut p1).write(30);
            }
            assert_eq!(p1.read(), 30);

            t1.join().unwrap();
            drop(p1);
            // Either 1 drop (in-place reuse) or 2 drops (COW clone + original).
            let total_drops = drops.load(Ordering::SeqCst);
            assert!(total_drops == 1 || total_drops == 2);
        });
    }

    #[test]
    fn loom_lazy_thunk_concurrent_force_single_eval() {
        loom::model(|| {
            let evals = Arc::new(AtomicUsize::new(0));
            let evals_c = evals.clone();
            let lazy = Arc::new(LazyThunk::new(move || {
                evals_c.fetch_add(1, Ordering::SeqCst);
                42_i64
            }));

            let l1 = lazy.clone();
            let t1 = thread::spawn(move || assert_eq!(l1.force(), 42));
            assert_eq!(lazy.force(), 42);
            t1.join().unwrap();

            assert_eq!(evals.load(Ordering::SeqCst), 1);
            assert_eq!(lazy.force(), 42);
            assert_eq!(evals.load(Ordering::SeqCst), 1);
        });
    }

    #[test]
    fn loom_lazy_thunk_panic_during_eval_wakes_waiter_and_recovers() {
        loom::model(|| {
            let evals = Arc::new(AtomicUsize::new(0));
            let evals_c = evals.clone();
            let lazy = Arc::new(LazyThunk::new(move || {
                let n = evals_c.fetch_add(1, Ordering::SeqCst);
                if n == 0 {
                    panic!("first eval fails");
                }
                99_i64
            }));

            let l1 = lazy.clone();
            let t1 = thread::spawn(move || {
                std::panic::catch_unwind(std::panic::AssertUnwindSafe(|| l1.force()))
            });
            let r_main = std::panic::catch_unwind(std::panic::AssertUnwindSafe(|| lazy.force()));
            let r_t1 = t1.join().unwrap();

            // Exactly one thread observed the initial panic; the other succeeded (or if the
            // panicking thread ran first before the second entered, the second succeeded).
            match (r_main, r_t1) {
                (Err(_), Ok(v)) | (Ok(v), Err(_)) => assert_eq!(v, 99),
                other => panic!("unexpected outcomes: {other:?}"),
            }
            assert_eq!(evals.load(Ordering::SeqCst), 2);
            assert_eq!(lazy.force(), 99);
            assert_eq!(evals.load(Ordering::SeqCst), 2);
        });
    }

    #[test]
    fn loom_lazy_thunk_panic_during_clone_wakes_waiter_and_recovers() {
        #[derive(Debug)]
        struct FailCloneOnce {
            val: i64,
            attempts: Arc<AtomicUsize>,
        }
        impl Clone for FailCloneOnce {
            fn clone(&self) -> Self {
                if self.attempts.fetch_add(1, Ordering::SeqCst) == 0 {
                    panic!("clone fails once");
                }
                Self {
                    val: self.val,
                    attempts: self.attempts.clone(),
                }
            }
        }

        loom::model(|| {
            let clone_attempts = Arc::new(AtomicUsize::new(0));
            let ca = clone_attempts.clone();
            let lazy = Arc::new(LazyThunk::new(move || FailCloneOnce {
                val: 77,
                attempts: ca.clone(),
            }));

            let l1 = lazy.clone();
            let t1 = thread::spawn(move || {
                std::panic::catch_unwind(std::panic::AssertUnwindSafe(|| l1.force().val))
            });
            let r_main = std::panic::catch_unwind(std::panic::AssertUnwindSafe(|| lazy.force().val));
            let r_t1 = t1.join().unwrap();

            match (r_main, r_t1) {
                (Err(_), Ok(v)) | (Ok(v), Err(_)) => assert_eq!(v, 77),
                other => panic!("unexpected outcomes: {other:?}"),
            }
            assert_eq!(lazy.force().val, 77);
        });
    }

    #[test]
    fn loom_cell_lock_mutual_exclusion_and_causality() {
        loom::model(|| {
            let cell = Arc::new(CellLock::new(0_usize));
            let c1 = cell.clone();
            let t1 = thread::spawn(move || {
                let mut g = c1.lock();
                *g += 1;
            });
            {
                let mut g = cell.lock();
                *g += 1;
            }
            t1.join().unwrap();
            assert_eq!(*cell.lock(), 2);
        });
    }

    #[test]
    fn loom_make_mut_raw_causality_and_cow() {
        use loom::sync::atomic::AtomicBool;

        // 1. In-place reuse causality: wait for t1's drop using a Relaxed flag (zero
        // happens-before) so make_mut_raw's own Acquire synchronization is the sole
        // happens-before edge whenever Loom schedules in-place reuse before mutating LoomCell.
        let saw_in_place = std::sync::Arc::new(std::sync::atomic::AtomicBool::new(false));
        let saw_in_place_c = saw_in_place.clone();
        loom::model(move || {
            let drops = Arc::new(AtomicUsize::new(0));
            let mut raw = PerceusPtr::new(TrackedDrop::new(10, drops.clone())).into_raw();
            let p2 = unsafe {
                PerceusPtr::<TrackedDrop>::clone_raw(raw);
                PerceusPtr::<TrackedDrop>::from_raw(raw)
            };
            let t1_dropped = Arc::new(AtomicBool::new(false));
            let t1_dropped_c = t1_dropped.clone();

            let t1 = thread::spawn(move || {
                assert_eq!(p2.read(), 10);
                drop(p2);
                t1_dropped_c.store(true, Ordering::Relaxed);
            });

            while !t1_dropped.load(Ordering::Relaxed) {
                thread::yield_now();
            }
            let before = raw;
            unsafe {
                PerceusPtr::<TrackedDrop>::make_mut_raw(&mut raw).write(42);
                if raw == before {
                    saw_in_place_c.store(true, std::sync::atomic::Ordering::Relaxed);
                }
                assert_eq!(PerceusPtr::<TrackedDrop>::ref_from_raw(raw).read(), 42);
            }

            t1.join().unwrap();
            unsafe {
                PerceusPtr::<TrackedDrop>::drop_raw(raw);
            }
            let total_drops = drops.load(Ordering::SeqCst);
            assert!(total_drops == 1 || total_drops == 2);
        });
        assert!(
            saw_in_place.load(std::sync::atomic::Ordering::Relaxed),
            "Loom must explore at least one in-place make_mut_raw reuse schedule"
        );

        // 2. Concurrent COW fallback while reader still holds a reference.
        loom::model(|| {
            let drops = Arc::new(AtomicUsize::new(0));
            let mut raw = PerceusPtr::new(TrackedDrop::new(10, drops.clone())).into_raw();
            let p2 = unsafe {
                PerceusPtr::<TrackedDrop>::clone_raw(raw);
                PerceusPtr::<TrackedDrop>::from_raw(raw)
            };

            let t1 = thread::spawn(move || {
                assert_eq!(p2.read(), 10);
                drop(p2);
            });

            unsafe {
                PerceusPtr::<TrackedDrop>::make_mut_raw(&mut raw).write(42);
                assert_eq!(PerceusPtr::<TrackedDrop>::ref_from_raw(raw).read(), 42);
            }

            t1.join().unwrap();
            unsafe {
                PerceusPtr::<TrackedDrop>::drop_raw(raw);
            }
            let total_drops = drops.load(Ordering::SeqCst);
            assert!(total_drops == 1 || total_drops == 2);
        });
    }

    #[test]
    fn loom_try_unique_mut_raw_causality() {
        loom::model(|| {
            let drops = Arc::new(AtomicUsize::new(0));
            let mut raw = PerceusPtr::new(TrackedDrop::new(10, drops.clone())).into_raw();
            let p2 = unsafe {
                PerceusPtr::<TrackedDrop>::clone_raw(raw);
                PerceusPtr::<TrackedDrop>::from_raw(raw)
            };

            let t1 = thread::spawn(move || {
                assert_eq!(p2.read(), 10);
                drop(p2);
            });

            // Loop until try_unique_mut_raw observes uniqueness before t1.join().
            // Only try_unique_mut_raw's internal Acquire fence synchronizes with t1's
            // read + Release drop before mutating LoomCell.
            loop {
                match unsafe { PerceusPtr::<TrackedDrop>::try_unique_mut_raw(&mut raw) } {
                    Ok(m) => {
                        m.write(55);
                        assert_eq!(m.read(), 55);
                        break;
                    }
                    Err(r) => {
                        assert_eq!(r.read(), 10);
                        thread::yield_now();
                    }
                }
            }

            t1.join().unwrap();
            unsafe {
                PerceusPtr::<TrackedDrop>::drop_raw(raw);
            }
            assert_eq!(drops.load(Ordering::SeqCst), 1);
        });
    }

    #[test]
    fn loom_clone_at_count_one_racing_with_mark_immortal() {
        loom::model(|| {
            let drops = Arc::new(AtomicUsize::new(0));
            let holder = Arc::new(PerceusPtr::new(TrackedDrop::new(77, drops.clone())));
            let raw = holder.as_raw_u8();
            assert_eq!(holder.count(), 1);

            let h1 = holder.clone();
            let h2 = holder.clone();
            let t1 = thread::spawn(move || {
                let c = (*h1).clone();
                assert_eq!(c.read(), 77);
                c
            });
            let t2 = thread::spawn(move || {
                assert!((*h2).mark_immortal());
            });

            let c = t1.join().unwrap();
            t2.join().unwrap();

            // Neither the fast path nor the CAS-failure fallback in inc_raw_u32 may
            // increment past STICKY_SENTINEL once mark_immortal() has published it.
            assert_eq!(holder.raw_count(), PerceusPtr::<TrackedDrop>::STICKY_COUNT);
            assert!(holder.is_immortal());
            assert!(!holder.is_unique());
            drop(c);
            assert_eq!(holder.raw_count(), PerceusPtr::<TrackedDrop>::STICKY_COUNT);
            drop(holder);
            assert_eq!(drops.load(Ordering::SeqCst), 0);
            unsafe {
                PerceusPtr::<TrackedDrop>::drop_unique_raw(raw);
            }
            assert_eq!(drops.load(Ordering::SeqCst), 1);
        });
    }

    #[test]
    fn loom_lazy_cell_lockfree_ready_and_reentrant_clone() {
        use loom::sync::atomic::AtomicBool;
        use std::sync::Weak;

        type ReentrantCell = LazyCell<Box<dyn Fn() -> ReentrantVal + Send + Sync>, ReentrantVal>;

        struct ReentrantVal {
            n: i64,
            cell: Weak<ReentrantCell>,
            reenter: Arc<AtomicBool>,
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

        loom::model(|| {
            let evals = Arc::new(AtomicUsize::new(0));
            let reenter = Arc::new(AtomicBool::new(false));
            let evals_c = evals.clone();
            let reenter_c = reenter.clone();
            // Use std::sync::Arc only for the Weak self-reference (since loom::sync::Arc
            // does not expose new_cyclic); Loom still models all LazyCell atomics/mutex/cell ops.
            let cell: std::sync::Arc<ReentrantCell> = std::sync::Arc::new_cyclic(|weak| {
                let weak_c = weak.clone();
                LazyCell::new(Box::new(move || {
                    evals_c.fetch_add(1, Ordering::SeqCst);
                    ReentrantVal {
                        n: 64,
                        cell: weak_c.clone(),
                        reenter: reenter_c.clone(),
                    }
                }) as Box<dyn Fn() -> ReentrantVal + Send + Sync>)
            });

            // Initialize concurrently across two threads, then reentrantly force inside Ready T::clone().
            let c1 = cell.clone();
            let t1 = thread::spawn(move || assert_eq!(c1.force(|f| f()).n, 64));
            assert_eq!(cell.force(|f| f()).n, 64);
            t1.join().unwrap();
            assert_eq!(evals.load(Ordering::SeqCst), 1);

            reenter.store(true, Ordering::Release);
            let c2 = cell.clone();
            let t2 = thread::spawn(move || assert_eq!(c2.force(|f| f()).n, 64));
            assert_eq!(cell.force(|f| f()).n, 64);
            t2.join().unwrap();
            assert_eq!(evals.load(Ordering::SeqCst), 1);
        });
    }

    #[test]
    fn loom_lazy_thunk_into_value_non_clone_and_ready() {
        struct NonClone(i64, Arc<AtomicUsize>);
        impl Drop for NonClone {
            fn drop(&mut self) {
                self.1.fetch_add(1, Ordering::SeqCst);
            }
        }

        loom::model(|| {
            let drops = Arc::new(AtomicUsize::new(0));
            let d = drops.clone();
            let nc = LazyThunk::new(move || NonClone(314, d.clone()));
            let v = nc.into_value();
            assert_eq!(v.0, 314);
            assert_eq!(drops.load(Ordering::SeqCst), 0);
            drop(v);
            assert_eq!(drops.load(Ordering::SeqCst), 1);

            let ready = Arc::new(LazyThunk::new(|| 999_i64));
            let r1 = ready.clone();
            let t1 = thread::spawn(move || assert_eq!(r1.force(), 999));
            assert_eq!(ready.force(), 999);
            t1.join().unwrap();
            let unique = Arc::try_unwrap(ready).ok().expect("unique after join");
            assert_eq!(unique.into_value(), 999);
        });
    }
}
