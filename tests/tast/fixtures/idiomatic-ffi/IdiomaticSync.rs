use purust_core::RawString;
use std::sync::atomic::{AtomicI64, Ordering};

pub struct CounterHandle {
    value: AtomicI64,
}

pub struct BoxHandle {
    value: i64,
}

pub struct Inner {
    pub retry_count: i64,
    pub enabled: bool,
}

pub struct Outer {
    pub display_name: String,
    pub inner: Inner,
    pub tags: Vec<String>,
}

pub const greeting: &str = "héllo 🦀";
pub const magicNumber: i64 = 42;

pub fn singleton() -> CounterHandle {
    CounterHandle { value: AtomicI64::new(100) }
}

pub fn add(a: i32, b: i32) -> i32 {
    a.wrapping_add(b)
}

pub fn echoUtf8(s: &str) -> String {
    format!("echo:{s}")
}

pub fn roundTripRaw(s: RawString) -> RawString {
    s
}

pub fn maybeDouble(x: Option<i64>) -> Option<i64> {
    x.map(|n| n * 2)
}

pub fn nullableLen(x: Option<&str>) -> Option<usize> {
    x.map(|s| s.chars().count())
}

pub fn parsePositive(n: i64) -> Result<i64, String> {
    if n > 0 { Ok(n * 10) } else { Err(format!("non-positive:{n}")) }
}

pub fn sumSlice(xs: &[i64]) -> i64 {
    xs.iter().sum()
}

pub fn upperAll(xs: Vec<String>) -> Vec<String> {
    xs.into_iter().map(|s| s.to_uppercase()).collect()
}

pub fn transformRecord(mut o: Outer) -> Outer {
    o.display_name = format!("{}!", o.display_name);
    o.inner.retry_count += 1;
    o.inner.enabled = !o.inner.enabled;
    o.tags.push("rust".to_owned());
    o
}

pub fn r#match(s: &str) -> String {
    format!("matched:{s}")
}

pub fn r#loop(n: i64) -> i64 {
    n + 7
}

// purust:export self
pub fn ps_self(n: i64) -> i64 {
    n * 3
}

#[purust_export("super")]
pub fn ps_super(s: &str) -> String {
    format!("super:{s}")
}

#[purust(name = "crate")]
pub fn ps_crate(n: i32) -> i32 {
    n + 100
}

pub fn firstOr<T: Clone>(fallback: T, xs: &[T]) -> T {
    xs.first().cloned().unwrap_or(fallback)
}

pub fn swapPair<A, B>(pair: (A, B)) -> (B, A) {
    (pair.1, pair.0)
}

pub fn mapItems<A, B>(f: impl Fn(A) -> B, xs: Vec<A>) -> Vec<B> {
    xs.into_iter().map(f).collect()
}

pub fn splitLabel(pair: (&str, i32)) -> (i32, String) {
    (pair.1 * 2, format!("[{}]", pair.0))
}

static TICK: AtomicI64 = AtomicI64::new(0);

pub fn nextTick() -> i64 {
    TICK.fetch_add(1, Ordering::AcqRel) + 1
}

pub fn newHandle(initial: i64) -> CounterHandle {
    CounterHandle { value: AtomicI64::new(initial) }
}

pub fn bumpHandle(handle: &CounterHandle, delta: i64) -> i64 {
    handle.value.fetch_add(delta, Ordering::AcqRel) + delta
}

pub fn readHandle(handle: &CounterHandle) -> i64 {
    handle.value.load(Ordering::Acquire)
}

pub fn fallibleEffect(ok: bool) -> Result<String, String> {
    if ok { Ok("worked 🦀".to_owned()) } else { Err("boom-effect".to_owned()) }
}

pub fn voidEffect() {}

pub fn makeIntBox(n: i64) -> BoxHandle {
    BoxHandle { value: n }
}

pub fn readIntBox(b: &BoxHandle) -> i64 {
    b.value
}

pub fn uncurriedAdd(a: i64, b: i64) -> i64 {
    a + b
}

pub fn uncurriedBoom(ok: bool, msg: &str) -> Result<String, String> {
    if ok { Ok(format!("ok:{msg}")) } else { Err(format!("err:{msg}")) }
}

pub fn invokeEffectCb(callback: impl Fn(&str) -> i64, input: &str) -> i64 {
    callback(&format!("cb:{input}"))
}

pub fn invokeEffectFn1(callback: impl Fn(&str), input: &str) {
    callback(&format!("efn1:{input}"));
}

pub fn invokePureCb(f: impl Fn(i64) -> i64, n: i64) -> i64 {
    f(n) + 1
}

type LocalResult = Result<i64, String>;

pub fn aliasedResult(ok: bool) -> LocalResult {
    if ok { Ok(77) } else { Err("alias-err".to_owned()) }
}

#[cfg(test)]
mod unit_tests {
    use super::*;

    #[test]
    fn direct_rust_tests_still_work() {
        assert_eq!(add(20, 22), 42);
        assert_eq!(r#match("x"), "matched:x");
        assert_eq!(ps_self(4), 12);
        assert_eq!(ps_super("y"), "super:y");
    }
}
