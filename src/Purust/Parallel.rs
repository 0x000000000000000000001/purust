use purust_core::Value;
use std::collections::VecDeque;
use std::sync::atomic::{AtomicUsize, Ordering};
use std::sync::{Arc, Condvar, Mutex};

const WORKER_STACK_BYTES: usize = 32 * 1024 * 1024;

struct Sem {
    state: Mutex<usize>,
    cond: Condvar,
}

impl Sem {
    fn new(permits: usize) -> Self {
        Self {
            state: Mutex::new(permits),
            cond: Condvar::new(),
        }
    }

    fn acquire(&self) {
        let mut g = self.state.lock().unwrap();
        while *g == 0 {
            g = self.cond.wait(g).unwrap();
        }
        *g -= 1;
    }

    fn release(&self) {
        let mut g = self.state.lock().unwrap();
        *g += 1;
        self.cond.notify_one();
    }
}

struct SemGuard(Arc<Sem>);
impl Drop for SemGuard {
    fn drop(&mut self) {
        self.0.release();
    }
}

enum PoolResult {
    Val(Value),
    Panic(String),
}

struct JobPoolInner {
    sem: Arc<Sem>,
    results: Mutex<VecDeque<PoolResult>>,
    cond: Condvar,
}

#[derive(Clone)]
pub struct JobPool {
    inner: Arc<JobPoolInner>,
}

enum FutureState {
    Pending,
    Ready(Value),
    Panicked(String),
}

struct AnyFutureInner {
    state: Mutex<FutureState>,
    cond: Condvar,
}

#[derive(Clone)]
pub struct AnyFuture {
    inner: Arc<AnyFutureInner>,
}

fn panic_payload_string(payload: Box<dyn std::any::Any + Send>) -> String {
    if let Some(s) = payload.downcast_ref::<&str>() {
        (*s).to_owned()
    } else if let Some(s) = payload.downcast_ref::<String>() {
        s.clone()
    } else {
        "worker thread panicked".to_owned()
    }
}

pub const isNative: bool = true;

pub fn defaultJobs() -> i64 {
    if let Ok(raw) = std::env::var("PURUST_PBO_JOBS") {
        if let Ok(n) = raw.parse::<i64>() {
            if (1..=32).contains(&n) {
                return n;
            }
        }
    }
    std::thread::available_parallelism()
        .map(|n| (n.get().min(8)) as i64)
        .unwrap_or(1)
}

pub fn newJobPool(jobs: i64) -> JobPool {
    let cap = jobs.max(1) as usize;
    JobPool {
        inner: Arc::new(JobPoolInner {
            sem: Arc::new(Sem::new(cap)),
            results: Mutex::new(VecDeque::with_capacity(cap * 4 + 16)),
            cond: Condvar::new(),
        }),
    }
}

pub fn forkRaw(pool: &JobPool, action: impl Fn() + Send + Sync + 'static) {
    pool.inner.sem.acquire();
    let inner = pool.inner.clone();
    let sem = inner.sem.clone();
    std::thread::Builder::new()
        .stack_size(WORKER_STACK_BYTES)
        .spawn(move || {
            let _guard = SemGuard(sem);
            let res = std::panic::catch_unwind(std::panic::AssertUnwindSafe(|| {
                action();
            }));
            if let Err(payload) = res {
                let mut q = inner.results.lock().unwrap();
                q.push_back(PoolResult::Panic(panic_payload_string(payload)));
                inner.cond.notify_one();
            }
        })
        .expect("spawn job pool worker");
}

pub fn completeJobImpl(pool: &JobPool, val: Value) {
    let mut q = pool.inner.results.lock().unwrap();
    q.push_back(PoolResult::Val(val));
    pool.inner.cond.notify_one();
}

pub fn failJob(pool: &JobPool, msg: &str) {
    let mut q = pool.inner.results.lock().unwrap();
    q.push_back(PoolResult::Panic(msg.to_owned()));
    pool.inner.cond.notify_one();
}

pub fn awaitJobImpl(pool: &JobPool) -> Value {
    let mut q = pool.inner.results.lock().unwrap();
    loop {
        if let Some(res) = q.pop_front() {
            return match res {
                PoolResult::Val(v) => v,
                PoolResult::Panic(msg) => panic!("{msg}"),
            };
        }
        q = pool.inner.cond.wait(q).unwrap();
    }
}

pub fn spawnFutureImpl(
    pool: &JobPool,
    thunk: impl Fn(()) -> Value + Send + Sync + 'static,
) -> AnyFuture {
    let fut = AnyFuture {
        inner: Arc::new(AnyFutureInner {
            state: Mutex::new(FutureState::Pending),
            cond: Condvar::new(),
        }),
    };
    let sem = pool.inner.sem.clone();
    let fut_inner = fut.inner.clone();
    std::thread::Builder::new()
        .stack_size(WORKER_STACK_BYTES)
        .spawn(move || {
            sem.acquire();
            let _guard = SemGuard(sem);
            let res = std::panic::catch_unwind(std::panic::AssertUnwindSafe(|| thunk(())));
            let mut st = fut_inner.state.lock().unwrap();
            *st = match res {
                Ok(v) => FutureState::Ready(v),
                Err(payload) => FutureState::Panicked(panic_payload_string(payload)),
            };
            fut_inner.cond.notify_all();
        })
        .expect("spawn future worker");
    fut
}

pub fn awaitFutureImpl(fut: &AnyFuture) -> Value {
    let mut st = fut.inner.state.lock().unwrap();
    loop {
        match &*st {
            FutureState::Pending => {
                st = fut.inner.cond.wait(st).unwrap();
            }
            FutureState::Ready(v) => return v.clone(),
            FutureState::Panicked(msg) => panic!("{msg}"),
        }
    }
}

pub fn parMapEffectImpl(
    jobs: i64,
    f: impl Fn(Value) -> Value + Send + Sync,
    xs: &[Value],
) -> Vec<Value> {
    let n = xs.len();
    if n == 0 {
        return Vec::new();
    }
    if n == 1 || jobs <= 1 {
        return xs.iter().map(|x| f(x.clone())).collect();
    }
    let workers = (jobs as usize).min(n);
    let next = AtomicUsize::new(0);
    let first_panic: Mutex<Option<String>> = Mutex::new(None);
    let f_ref = &f;
    let next_ref = &next;
    let panic_ref = &first_panic;

    let chunks: Vec<Vec<(usize, Value)>> = std::thread::scope(|s| {
        let mut handles = Vec::with_capacity(workers);
        for _ in 0..workers {
            handles.push(
                std::thread::Builder::new()
                    .stack_size(WORKER_STACK_BYTES)
                    .spawn_scoped(s, move || {
                        let mut local = Vec::with_capacity(n / workers + 2);
                        loop {
                            let i = next_ref.fetch_add(1, Ordering::Relaxed);
                            if i >= n {
                                break;
                            }
                            let res = std::panic::catch_unwind(std::panic::AssertUnwindSafe(|| {
                                f_ref(xs[i].clone())
                            }));
                            match res {
                                Ok(v) => local.push((i, v)),
                                Err(payload) => {
                                    let mut g = panic_ref.lock().unwrap();
                                    if g.is_none() {
                                        *g = Some(panic_payload_string(payload));
                                    }
                                    break;
                                }
                            }
                        }
                        local
                    })
                    .expect("spawn parMapEffect worker"),
            );
        }
        handles.into_iter().map(|h| h.join().unwrap()).collect()
    });

    if let Some(msg) = first_panic.into_inner().unwrap() {
        panic!("{msg}");
    }
    let mut slots: Vec<Option<Value>> = (0..n).map(|_| None).collect();
    for local in chunks {
        for (i, v) in local {
            slots[i] = Some(v);
        }
    }
    slots.into_iter().map(|s| s.unwrap()).collect()
}
