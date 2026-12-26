use purust_core::Value;
use std::collections::VecDeque;
use std::sync::atomic::{AtomicUsize, Ordering};
use std::sync::{Arc, Condvar, Mutex, OnceLock};

const DEFAULT_WORKER_STACK_BYTES: usize = 256 * 1024 * 1024;

fn worker_stack_size() -> usize {
    std::env::var("PURUST_WORKER_STACK_SIZE")
        .ok()
        .or_else(|| std::env::var("PURUST_STACK_SIZE").ok())
        .and_then(|value| value.parse::<usize>().ok())
        .filter(|&size| size >= 64 * 1024)
        .unwrap_or(DEFAULT_WORKER_STACK_BYTES)
}

type Task = Box<dyn FnOnce() + Send + 'static>;

struct GlobalPool {
    workers: usize,
    queue: Mutex<VecDeque<Task>>,
    cond: Condvar,
}

impl GlobalPool {
    fn new(workers: usize) -> Self {
        let pool = Self {
            workers,
            queue: Mutex::new(VecDeque::with_capacity(workers * 8 + 16)),
            cond: Condvar::new(),
        };
        pool
    }
}

static GLOBAL_POOL: OnceLock<Arc<GlobalPool>> = OnceLock::new();

unsafe extern "C" {
    fn mi_option_get(option: std::ffi::c_int) -> std::ffi::c_long;
    fn mi_collect(force: bool);
}

fn global_pool() -> &'static Arc<GlobalPool> {
    GLOBAL_POOL.get_or_init(|| {
        let n = std::thread::available_parallelism()
            .map(|p| p.get().clamp(2, 16))
            .unwrap_or(2);
        let pool = Arc::new(GlobalPool::new(n));
        let stack_size = worker_stack_size();
        for wid in 0..n {
            let p = pool.clone();
            std::thread::Builder::new()
                .name(format!("purust-worker-{wid}"))
                .stack_size(stack_size)
                .spawn(move || {
                    let mut did_work = false;
                    loop {
                        let task = {
                            let mut q = p.queue.lock().unwrap();
                            if q.is_empty() && did_work {
                                drop(q);
                                if unsafe { mi_option_get(15) } >= 0 {
                                    unsafe { mi_collect(true) };
                                }
                                did_work = false;
                                q = p.queue.lock().unwrap();
                            }
                            while q.is_empty() {
                                q = p.cond.wait(q).unwrap();
                            }
                            q.pop_front()
                        };
                        if let Some(t) = task {
                            did_work = true;
                            let _ = std::panic::catch_unwind(std::panic::AssertUnwindSafe(t));
                        }
                    }
                })
                .expect("spawn persistent purust worker");
        }
        pool
    })
}

fn push_global_task(task: Task) {
    let pool = global_pool();
    let mut q = pool.queue.lock().unwrap();
    q.push_back(task);
    pool.cond.notify_one();
}

enum PoolResult {
    Val(Value),
    Panic(String),
}

struct JobSched {
    cap: usize,
    in_flight: usize,
    pending: VecDeque<Task>,
}

struct JobPoolInner {
    sched: Mutex<JobSched>,
    results: Mutex<VecDeque<PoolResult>>,
    cond: Condvar,
}

struct JobSlotGuard(Arc<JobPoolInner>);

impl Drop for JobSlotGuard {
    fn drop(&mut self) {
        let next = {
            let mut s = self.0.sched.lock().unwrap();
            if let Some(task) = s.pending.pop_front() {
                Some(task)
            } else {
                s.in_flight -= 1;
                None
            }
        };
        if let Some(task) = next {
            let inner = self.0.clone();
            push_global_task(Box::new(move || {
                let _guard = JobSlotGuard(inner);
                task();
            }));
        }
    }
}

fn submit_job(inner: &Arc<JobPoolInner>, task: Task) {
    let run_now = {
        let mut s = inner.sched.lock().unwrap();
        if s.in_flight < s.cap {
            s.in_flight += 1;
            Some(task)
        } else {
            s.pending.push_back(task);
            None
        }
    };
    if let Some(task) = run_now {
        let inner_clone = inner.clone();
        push_global_task(Box::new(move || {
            let _guard = JobSlotGuard(inner_clone);
            task();
        }));
    }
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
        .map(|n| (n.get().min(16)) as i64)
        .unwrap_or(1)
}

pub fn newJobPool(jobs: i64) -> JobPool {
    let cap = jobs.max(1) as usize;
    JobPool {
        inner: Arc::new(JobPoolInner {
            sched: Mutex::new(JobSched {
                cap,
                in_flight: 0,
                pending: VecDeque::with_capacity(cap * 4 + 16),
            }),
            results: Mutex::new(VecDeque::with_capacity(cap * 4 + 16)),
            cond: Condvar::new(),
        }),
    }
}

pub fn forkRaw(pool: &JobPool, action: impl Fn() + Send + Sync + 'static) {
    let inner = pool.inner.clone();
    submit_job(
        &pool.inner,
        Box::new(move || {
            let res = std::panic::catch_unwind(std::panic::AssertUnwindSafe(|| {
                action();
            }));
            if let Err(payload) = res {
                let mut q = inner.results.lock().unwrap();
                q.push_back(PoolResult::Panic(panic_payload_string(payload)));
                inner.cond.notify_one();
            }
        }),
    );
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
    let fut_inner = fut.inner.clone();
    submit_job(
        &pool.inner,
        Box::new(move || {
            let res = std::panic::catch_unwind(std::panic::AssertUnwindSafe(|| thunk(())));
            let mut st = fut_inner.state.lock().unwrap();
            *st = match res {
                Ok(v) => FutureState::Ready(v),
                Err(payload) => FutureState::Panicked(panic_payload_string(payload)),
            };
            fut_inner.cond.notify_all();
        }),
    );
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

struct ParSlotCell(std::cell::UnsafeCell<Option<Value>>);
unsafe impl Sync for ParSlotCell {}

struct ParCtx<'a, F> {
    f: &'a F,
    xs: &'a [Value],
    slots: &'a [ParSlotCell],
    first_panic: Mutex<Option<String>>,
}

struct ParBatch {
    next: AtomicUsize,
    n: usize,
    active: Mutex<usize>,
    done: Condvar,
    run_loop: unsafe fn(&ParBatch),
    ctx: usize,
}

struct ParWorkerGuard(Arc<ParBatch>);
impl Drop for ParWorkerGuard {
    fn drop(&mut self) {
        let mut a = self.0.active.lock().unwrap();
        *a -= 1;
        if *a == 0 {
            self.0.done.notify_one();
        }
    }
}

struct ParCallerGuard<'a>(&'a ParBatch);
impl Drop for ParCallerGuard<'_> {
    fn drop(&mut self) {
        let mut a = self.0.active.lock().unwrap();
        while *a > 0 {
            a = self.0.done.wait(a).unwrap();
        }
    }
}

unsafe fn run_par_loop<F: Fn(Value) -> Value + Send + Sync>(batch: &ParBatch) {
    let ctx = &*(batch.ctx as *const ParCtx<'_, F>);
    loop {
        let i = batch.next.fetch_add(1, Ordering::Relaxed);
        if i >= batch.n {
            break;
        }
        let res = std::panic::catch_unwind(std::panic::AssertUnwindSafe(|| {
            (ctx.f)(ctx.xs[i].clone())
        }));
        match res {
            Ok(v) => {
                *ctx.slots[i].0.get() = Some(v);
            }
            Err(payload) => {
                let mut g = ctx.first_panic.lock().unwrap();
                if g.is_none() {
                    *g = Some(panic_payload_string(payload));
                }
                batch.next.store(batch.n, Ordering::Relaxed);
                break;
            }
        }
    }
}

pub fn parMapEffectImpl(
    jobs: i64,
    f: impl Fn(Value) -> Value + Send + Sync,
    xs: &[Value],
) -> Vec<Value> {
    par_map_effect_generic(jobs, f, xs)
}

fn par_map_effect_generic<F: Fn(Value) -> Value + Send + Sync>(
    jobs: i64,
    f: F,
    xs: &[Value],
) -> Vec<Value> {
    let n = xs.len();
    if n == 0 {
        return Vec::new();
    }
    if n == 1 || jobs <= 1 {
        return xs.iter().map(|x| f(x.clone())).collect();
    }
    let pool = global_pool();
    let workers = (jobs as usize).min(n).min(pool.workers + 1);
    let helpers = workers.saturating_sub(1);
    let slots: Vec<ParSlotCell> = (0..n)
        .map(|_| ParSlotCell(std::cell::UnsafeCell::new(None)))
        .collect();
    let ctx = ParCtx {
        f: &f,
        xs,
        slots: &slots,
        first_panic: Mutex::new(None),
    };
    let batch = Arc::new(ParBatch {
        next: AtomicUsize::new(0),
        n,
        active: Mutex::new(helpers),
        done: Condvar::new(),
        run_loop: run_par_loop::<F>,
        ctx: (&ctx as *const ParCtx<'_, F>) as usize,
    });
    // Guard ensures every helper finishes touching `ctx` before this frame exits.
    let _wait_helpers = ParCallerGuard(&batch);
    if helpers > 0 {
        let mut q = pool.queue.lock().unwrap();
        for _ in 0..helpers {
            let b = batch.clone();
            q.push_back(Box::new(move || {
                let _wg = ParWorkerGuard(b.clone());
                unsafe { (b.run_loop)(&b) };
            }));
        }
        pool.cond.notify_all();
    }
    unsafe { (batch.run_loop)(&batch) };
    drop(_wait_helpers);
    if let Some(msg) = ctx.first_panic.into_inner().unwrap() {
        panic!("{msg}");
    }
    slots
        .into_iter()
        .map(|c| c.0.into_inner().unwrap())
        .collect()
}
