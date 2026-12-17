use purust_core::RawString;
use std::borrow::Cow;
use std::sync::atomic::{AtomicI64, Ordering};
use std::sync::Arc;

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

// Case B1: &mut H without consumption -> RefCell (Rc) or std::sync::Mutex (Arc)
pub struct MutCounter {
    value: i64,
    label: String,
    history: Vec<i64>,
}

pub struct CustomErr(String);
impl std::fmt::Display for CustomErr {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        write!(f, "custom:{}", self.0)
    }
}

pub fn newMutCounter(initial: i64, label: &str) -> MutCounter {
    MutCounter { value: initial, label: label.to_owned(), history: vec![initial] }
}

pub fn bumpMut(c: &mut MutCounter, delta: i64) -> i64 {
    c.value += delta;
    c.history.push(c.value);
    c.value
}

pub fn readMut(c: &MutCounter) -> i64 {
    c.value
}

pub fn peekLabel(c: &mut MutCounter) -> &str {
    &c.label
}

pub fn peekHistory(c: &mut MutCounter) -> &[i64] {
    &c.history
}

pub fn peekBytes(c: &MutCounter) -> &[u8] {
    c.label.as_bytes()
}

pub fn maybeBumpMut(c: Option<&mut MutCounter>, delta: i64) -> i64 {
    match c {
        Some(counter) => {
            counter.value += delta;
            counter.history.push(counter.value);
            counter.value
        }
        None => -1,
    }
}

pub fn checkedBumpMut(c: &mut MutCounter, delta: i64) -> Result<i64, CustomErr> {
    if delta < 0 {
        return Err(CustomErr("negative".to_owned()));
    }
    c.value += delta;
    c.history.push(c.value);
    Ok(c.value)
}

pub fn mergeMut(dst: &mut MutCounter, src: &MutCounter) -> i64 {
    dst.value += src.value;
    dst.history.push(dst.value);
    dst.value
}

pub fn withMutCallback(c: &mut MutCounter, f: impl Fn()) {
    c.value += 10;
    f();
    c.value += 1;
}

// Case B2: &mut H + by-value consumption in Effect -> automatic Option<H>
pub struct Hasher {
    buf: String,
}

pub fn newHasher() -> Hasher {
    Hasher { buf: String::new() }
}

pub fn updateHasher(h: &mut Hasher, chunk: &str) {
    h.buf.push_str(chunk);
}

pub fn peekHasherLen(h: &Hasher) -> usize {
    h.buf.len()
}

pub fn finalizeHasher(h: Hasher) -> String {
    h.buf
}

// Case B2 opt-out: #[derive(Clone)] + &mut H stays HandleMut (not consumed)
#[derive(Clone)]
pub struct CloneCounter {
    n: i64,
}

pub fn newCloneCounter(initial: i64) -> CloneCounter {
    CloneCounter { n: initial }
}

pub fn bumpCloneCounter(c: &mut CloneCounter) {
    c.n += 1;
}

pub fn snapshotCloneCounter(c: CloneCounter) -> i64 {
    c.n
}

// Case C: explicit // purust:consume without &mut H
// purust:consume
pub struct OneShotToken {
    secret: String,
}

pub fn newOneShot(secret: &str) -> OneShotToken {
    OneShotToken { secret: secret.to_owned() }
}

pub fn claimOneShot(t: OneShotToken) -> String {
    format!("tok:{}", t.secret)
}

// Case C negative control: Copy/Clone without // purust:consume stays reusable
#[derive(Clone, Copy)]
pub struct CopyId(u64);

pub fn newCopyId(n: u64) -> CopyId {
    CopyId(n)
}

pub fn readCopyId(id: CopyId) -> u64 {
    id.0
}

// Phase 5 ergonomic multi-form String and Array variants + zero-copy f64 slice
pub fn cowSliceToBox(xs: Cow<'_, [i64]>) -> Box<[i64]> {
    xs.iter().map(|n| n * 2).collect::<Vec<_>>().into_boxed_slice()
}

pub fn asRefSliceToIter(xs: impl AsRef<[i64]>) -> impl IntoIterator<Item = i64> {
    xs.as_ref().iter().map(|n| n + 1).collect::<Vec<_>>()
}

pub fn iterSliceToVec(xs: impl IntoIterator<Item = i64>) -> Vec<i64> {
    xs.into_iter().map(|n| n * 3).collect()
}

pub fn smartSlicesLen(a: Box<[i64]>, b: std::rc::Rc<[i64]>, c: Arc<[i64]>) -> usize {
    a.len() + b.len() + c.len()
}

pub fn cowStrToBox(s: Cow<'_, str>) -> Box<str> {
    format!("cow:{s}").into_boxed_str()
}

pub fn asRefIntoStr(a: impl AsRef<str>, b: impl Into<String>) -> Arc<str> {
    Arc::from(format!("{}+{}", a.as_ref(), b.into()))
}

pub fn sumF64Slice(xs: &[f64]) -> f64 {
    xs.iter().sum()
}

pub fn utf16Echo(input: &[u16]) -> Vec<u16> {
    input.to_vec()
}

pub fn sumU16Array(xs: &[u16]) -> i64 {
    xs.iter().map(|&n| n as i64).sum()
}

pub fn chooseEither<R>(left: impl Fn(&str) -> R, right: impl Fn(i64) -> R, n: i64) -> R {
    if n < 0 {
        left("negative")
    } else {
        right(n * 2)
    }
}

pub fn opaqueApply(
    f: impl Fn(Box<dyn std::any::Any>) -> Box<dyn std::any::Any>,
    x: Box<dyn std::any::Any>,
) -> Box<dyn std::any::Any> {
    f(x)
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
