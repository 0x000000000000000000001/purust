use purust_core::Value;
use std::collections::VecDeque;

pub struct JobPool {
    queue: VecDeque<Result<Value, String>>,
}

pub struct AnyFuture {
    value: Value,
}

pub const isNative: bool = false;

pub fn defaultJobs() -> i64 {
    1
}

pub fn newJobPool(_jobs: i64) -> JobPool {
    JobPool {
        queue: VecDeque::new(),
    }
}

pub fn forkRaw(_pool: &Value, action: impl Fn()) {
    action();
}

pub fn completeJobImpl(pool: &mut JobPool, val: Value) {
    pool.queue.push_back(Ok(val));
}

pub fn failJob(pool: &mut JobPool, msg: &str) {
    pool.queue.push_back(Err(msg.to_owned()));
}

pub fn awaitJobImpl(pool: &mut JobPool) -> Value {
    match pool.queue.pop_front() {
        Some(Ok(v)) => v,
        Some(Err(e)) => panic!("{}", e),
        None => panic!("JobPool queue is empty"),
    }
}

pub fn spawnFutureImpl(_pool: &Value, thunk: impl Fn(()) -> Value) -> AnyFuture {
    AnyFuture { value: thunk(()) }
}

pub fn awaitFutureImpl(fut: &AnyFuture) -> Value {
    fut.value.clone()
}

pub fn parMapEffectImpl(_jobs: i64, f: impl Fn(Value) -> Value, xs: &[Value]) -> Vec<Value> {
    xs.iter().map(|x| f(x.clone())).collect()
}
