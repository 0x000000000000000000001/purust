// Unit & contract tests for idiomatic Rust FFI bridge ergonomics:
// polymorphic generics (<T>), Tuple (A, B), #[purust(name = "...")],
// local zero-dep Effect, crisp compile_error! diagnostics, automatic handle
// mutability/consumption (Cases A, B1, B2, C), aliasing & lock selection,
// zero-copy slices, and multi-form String/Array variants.
import assert from 'node:assert/strict';
import test from 'node:test';
import { fromFoldable as mapFromFoldable, empty as emptyMap } from '../../output/Data.Map/index.js';
import { empty as emptySet } from '../../output/Data.Set/index.js';
import { foldableArray } from '../../output/Data.Foldable/index.js';
import { ordString } from '../../output/Data.Ord/index.js';
import { Just } from '../../output/Data.Maybe/index.js';
import { Tuple } from '../../output/Data.Tuple/index.js';
import {
  ADT, Any, Array as ArrTy, Boolean as BoolTy, ForAll, Func, Int, Number as Num, String as Str, TypeVar,
} from '../../output/PureScript.Backend.Optimizer.CoreFn/index.js';
import { adaptFfi } from '../../output/Purust.IdiomaticFfi/index.js';

const baseCfg = {
  modName: 'Demo',
  modPrefix: 'Demo_',
  threaded: false,
  valueEnums: emptyMap,
  fieldRenames: emptyMap,
  knownRecordShapes: emptySet,
  foreignDataNames: [],
};

const mkForeigns = (entries) =>
  mapFromFoldable(ordString)(foldableArray)(entries.map(([k, ty]) => new Tuple(k, new Just(ty))));

const effTy = (inner) => new ADT('Effect', ['Effect', 'Effect'], [inner]);
const affTy = (inner) => new ADT('EffectFnAff', ['Effect', 'Aff', 'Compat', 'EffectFnAff'], [inner]);
const maybeTy = (inner) => new ADT('Maybe', ['Data', 'Maybe', 'Maybe'], [inner]);
const unitTy = new ADT('Unit', ['Data', 'Unit', 'Unit'], []);
const handleAdt = (name) => new ADT(name, ['Demo', name], []);

test('polymorphic generics <T: Clone> resolve to purust_core::Value with zero-copy &[T] slice borrow', () => {
  const tvA = new TypeVar('a');
  const firstOrTy = new ForAll('a', new Func([tvA, new ArrTy(tvA)], tvA));
  const rust = `
pub fn firstOr<T: Clone>(fallback: T, xs: &[T]) -> T {
    xs.first().cloned().unwrap_or(fallback)
}
`;
  const res = adaptFfi(baseCfg)(mkForeigns([['firstOr', firstOrTy]]))(rust);
  assert.equal(res.isIdiomatic, true);
  assert.match(res.code, /pub fn Demo_firstOr\(a0: crate::UnknownType, a1: crate::UnknownType\) -> crate::UnknownType/);
  assert.match(res.code, /purust_core::Value::Array\(__arr\) => __arr\.as_slice\(\)/);
  assert.match(res.code, /__purust_ffi::firstOr\(a0, __arg1_slice\)/);
  assert.doesNotMatch(res.code, /unwrap_class_shared::<crate::T>/);
});

test('Tuple (A, B) bridges to Purs_Data_Tuple::Tuple in both param and return positions', () => {
  const tuplePs = (a, b) => new ADT('Tuple', ['Data', 'Tuple', 'Tuple'], [a, b]);
  const ty = new Func([tuplePs(Str.value, Int.value)], tuplePs(Int.value, Str.value));
  const rust = `
pub fn flip(p: (&str, i32)) -> (i32, String) {
    (p.1, p.0.to_owned())
}
`;
  const res = adaptFfi(baseCfg)(mkForeigns([['flip', ty]]))(rust);
  assert.equal(res.isIdiomatic, true);
  assert.match(res.code, /Purs_Data_Tuple::Tuple::Tuple\(__a, __b\)/);
  assert.match(res.code, /purust_string_to_utf8_cow/);
  assert.match(res.code, /Purs_Data_Tuple::Tuple::Tuple\(purust_core::Value::Int\(\(__t0\) as i64\), purust_core::Value::SharedString\(purust_core::PursString::from_utf8_owned\(__t1\)\)\)/);
});

test('#[purust(name = "...")] strips attribute and exports reserved PureScript identifier', () => {
  const ty = new Func([Int.value], Int.value);
  const rust = `
#[purust(name = "crate")]
pub fn ps_crate(x: i32) -> i32 { x + 1 }
`;
  const res = adaptFfi(baseCfg)(mkForeigns([['crate', ty]]))(rust);
  assert.equal(res.isIdiomatic, true);
  assert.doesNotMatch(res.code, /#\[purust\(/);
  assert.match(res.code, /pub fn Demo_r#crate\(a0: i64\) -> i64|pub fn Demo_crate_\(a0: i64\) -> i64|pub fn Demo_crate\(a0: i64\) -> i64/);
  assert.match(res.code, /__purust_ffi::ps_crate\(\(a0\) as i32\)/);
});

test('arity mismatch emits an explicit compile_error! diagnostic naming both sides', () => {
  const ty = new Func([Int.value, Int.value], Int.value);
  const rust = `
pub fn add(a: i32) -> i32 { a }
`;
  const res = adaptFfi(baseCfg)(mkForeigns([['add', ty]]))(rust);
  assert.equal(res.isIdiomatic, true);
  assert.match(res.code, /compile_error!\("purust FFI arity mismatch for `Demo\.add`: PureScript declares 2 argument\(s\), Rust `pub fn add` takes 1 parameter\(s\)"\)/);
});

test('local zero-dependency foreign import data Effect works for purust init starter projects', () => {
  const localEff = new ADT('Effect', ['Main', 'Effect'], [Any.value]);
  const ty = new Func([Str.value, Int.value], localEff);
  const cfg = { ...baseCfg, modName: 'Main', modPrefix: 'Main_', foreignDataNames: ['Effect'] };
  const rust = `
pub fn printReport(greeting: &str, fib10: i32) {
    println!("{greeting}: {fib10}");
}
`;
  const res = adaptFfi(cfg)(mkForeigns([['printReport', ty]]))(rust);
  assert.equal(res.isIdiomatic, true);
  assert.match(res.code, /purust_core::Value::Func1\(purust_core::Func1::Shared/);
  assert.match(res.code, /__purust_ffi::printReport\(__arg0_cow\.as_ref\(\), \(a1\) as i32\)/);
});

test('EffectFnAff cooperative cancel accepts leak-free tokio::sync::oneshot::Receiver<()> and Arc<AtomicBool>', () => {
  const affStr = affTy(Str.value);
  const ty = new Func([Str.value], affStr);

  const oneshotRust = `
use tokio::sync::oneshot;
pub async fn waitJob(cancel: oneshot::Receiver<()>, id: &str) -> Result<String, String> {
    let _ = cancel;
    Ok(id.to_owned())
}
`;
  const r1 = adaptFfi(baseCfg)(mkForeigns([['waitJob', ty]]))(oneshotRust);
  assert.equal(r1.isIdiomatic, true);
  assert.match(r1.code, /from_future_with\(\s*false,/);
  assert.match(r1.code, /tokio::sync::oneshot::channel::<>\(\)|tokio::sync::oneshot::channel::<\(\)>\(\)/);
  assert.match(r1.code, /__purust_ffi::waitJob\(__cancel_rx, __arg0_cow\.as_ref\(\)\)\.await/);

  const atomicRust = `
use std::sync::{Arc, atomic::AtomicBool};
pub async fn pollJob(cancelled: Arc<AtomicBool>, id: &str) -> Result<String, String> {
    let _ = cancelled;
    Ok(id.to_owned())
}
`;
  const r2 = adaptFfi(baseCfg)(mkForeigns([['pollJob', ty]]))(atomicRust);
  assert.equal(r2.isIdiomatic, true);
  assert.match(r2.code, /from_future_with\(\s*false,/);
  assert.match(r2.code, /__purust_ffi::pollJob\(__cancel\.flag\(\), __arg0_cow\.as_ref\(\)\)\.await/);

  // Arity matches user arg count (no extra param) => do NOT hijack Arc<AtomicBool> as cancel token!
  const handleTy = handleAdt('MyFlag');
  const tyHandle = new Func([handleTy], affStr);
  const userHandleRust = `
use std::sync::{Arc, atomic::AtomicBool};
pub async fn readOwnFlag(flag: Arc<AtomicBool>) -> Result<String, String> {
    let _ = flag;
    Ok("ok".to_owned())
}
`;
  const r3 = adaptFfi(baseCfg)(mkForeigns([['readOwnFlag', tyHandle]]))(userHandleRust);
  assert.equal(r3.isIdiomatic, true);
  assert.match(r3.code, /from_future_with\(\s*true,/);
  assert.doesNotMatch(r3.code, /__cancel\.flag\(\)/);
});

test('Case A: read-only &H handle keeps raw pub use with zero RefCell/Mutex/Option overhead', () => {
  const hTy = handleAdt('Reader');
  const cfg = { ...baseCfg, foreignDataNames: ['Reader'] };
  const rust = `
pub struct Reader { pub value: i64 }
pub fn open(n: i64) -> Reader { Reader { value: n } }
pub fn read(r: &Reader) -> i64 { r.value }
`;
  const foreigns = mkForeigns([
    ['open', new Func([Int.value], effTy(hTy))],
    ['read', new Func([hTy], effTy(Int.value))],
  ]);
  for (const threaded of [false, true]) {
    const res = adaptFfi({ ...cfg, threaded })(foreigns)(rust);
    assert.equal(res.isIdiomatic, true);
    assert.match(res.code, /pub use __purust_ffi::Reader;/);
    assert.doesNotMatch(res.code, /RefCell|Mutex|already consumed|already borrowed/);
    const readEff = res.directEffs.find((d) => d.name === 'Demo_read');
    assert.ok(readEff && readEff.noFastExn === true, 'Case A Effect must keep noFastExn = true');
  }
});

test('Case B1: &mut H wraps in RefCell (Rc) or std::sync::Mutex (Arc) without Option, and disables noFastExn', () => {
  const hTy = handleAdt('Counter');
  const cfg = { ...baseCfg, foreignDataNames: ['Counter'] };
  const rust = `
pub struct Counter { pub n: i64 }
pub fn newCounter() -> Counter { Counter { n: 0 } }
pub fn bump(c: &mut Counter, d: i64) -> i64 { c.n += d; c.n }
pub fn peek<'a>(c: &'a mut Counter) -> &'a [i64] { let _ = c; &[] }
pub fn maybeBump(c: Option<&mut Counter>) { if let Some(c) = c { c.n += 1; } }
`;
  const foreigns = mkForeigns([
    ['newCounter', effTy(hTy)],
    ['bump', new Func([hTy, Int.value], effTy(Int.value))],
    ['peek', new Func([hTy], effTy(new ArrTy(Int.value)))],
    ['maybeBump', new Func([maybeTy(hTy)], effTy(unitTy))],
  ]);

  const rcRes = adaptFfi({ ...cfg, threaded: false })(foreigns)(rust);
  assert.match(rcRes.code, /pub struct Counter\(pub\(crate\) std::cell::RefCell<__purust_ffi::Counter>\);/);
  assert.doesNotMatch(rcRes.code, /Option<__purust_ffi::Counter>/);
  assert.match(rcRes.code, /try_borrow_mut/);
  assert.match(rcRes.code, /as_deref_mut/);
  assert.match(rcRes.code, /purust_core::mk_int_array\(\(__res\)\.to_vec\(\)\)/);
  const bumpEff = rcRes.directEffs.find((d) => d.name === 'Demo_bump');
  assert.ok(bumpEff && bumpEff.noFastExn === false, 'Managed handle Effect must set noFastExn = false');

  const arcRes = adaptFfi({ ...cfg, threaded: true })(foreigns)(rust);
  assert.match(arcRes.code, /pub struct Counter\(pub\(crate\) std::sync::Mutex<__purust_ffi::Counter>\);/);
  assert.match(arcRes.code, /try_lock/);
  assert.doesNotMatch(arcRes.code, /tokio::sync::Mutex/);
});

test('Case B1 async: async &mut H selects tokio::sync::Mutex, sync fn uses try_lock, aliasing emits ptr_eq', () => {
  const hTy = handleAdt('Client');
  const cfg = { ...baseCfg, threaded: true, foreignDataNames: ['Client'] };
  const rust = `
pub struct Client { pub n: i64 }
pub fn newClient() -> Client { Client { n: 0 } }
pub async fn step(c: &mut Client) -> i64 { c.n += 1; c.n }
pub async fn merge(dst: &mut Client, src: &Client) -> i64 { dst.n += src.n; dst.n }
pub fn peekSync(c: &Client) -> i64 { c.n }
`;
  const foreigns = mkForeigns([
    ['newClient', effTy(hTy)],
    ['step', new Func([hTy], affTy(Int.value))],
    ['merge', new Func([hTy, hTy], affTy(Int.value))],
    ['peekSync', new Func([hTy], effTy(Int.value))],
  ]);
  const res = adaptFfi(cfg)(foreigns)(rust);
  assert.match(res.code, /pub struct Client\(pub\(crate\) tokio::sync::Mutex<__purust_ffi::Client>\);/);
  assert.match(res.code, /std::rc::Rc::ptr_eq\(&__arg0_h, &__arg1_h\)/);
  assert.match(res.code, /\.0\.lock\(\)\.await/);
  assert.match(res.code, /\.0\.try_lock\(\)/);
  assert.doesNotMatch(res.code, /blocking_lock/);
});

test('Case B2: &mut H + Effect/Aff by-value H wraps in Option; async consume-only uses std::sync::Mutex; Clone opts out', () => {
  const hashTy = handleAdt('Hasher');
  const txTy = handleAdt('CommitTx');
  const cloneTy = handleAdt('CloneBox');
  const cfg = { ...baseCfg, threaded: true, foreignDataNames: ['Hasher', 'CommitTx', 'CloneBox'] };
  const rust = `
pub struct Hasher { pub acc: i64 }
pub fn newHasher() -> Hasher { Hasher { acc: 0 } }
pub fn update(h: &mut Hasher, n: i64) { h.acc += n; }
pub fn finalize(h: Hasher) -> i64 { h.acc }

pub struct CommitTx { pub id: i64 }
pub fn beginTx() -> CommitTx { CommitTx { id: 1 } }
pub fn touchTx(tx: &mut CommitTx) { tx.id += 1; }
pub async fn commitTx(tx: CommitTx) -> Result<i64, String> { Ok(tx.id) }

#[derive(Debug, Clone)]
pub struct CloneBox { pub v: i64 }
pub fn newCloneBox() -> CloneBox { CloneBox { v: 1 } }
pub fn bumpCloneBox(b: &mut CloneBox) { b.v += 1; }
pub fn readOwnedCloneBox(b: CloneBox) -> i64 { b.v }
`;
  const foreigns = mkForeigns([
    ['newHasher', effTy(hashTy)],
    ['update', new Func([hashTy, Int.value], effTy(unitTy))],
    ['finalize', new Func([hashTy], effTy(Int.value))],
    ['beginTx', effTy(txTy)],
    ['touchTx', new Func([txTy], effTy(unitTy))],
    ['commitTx', new Func([txTy], affTy(Int.value))],
    ['newCloneBox', effTy(cloneTy)],
    ['bumpCloneBox', new Func([cloneTy], effTy(unitTy))],
    ['readOwnedCloneBox', new Func([cloneTy], effTy(Int.value))],
  ]);
  const res = adaptFfi(cfg)(foreigns)(rust);
  assert.match(res.code, /pub struct Hasher\(pub\(crate\) std::sync::Mutex<std::option::Option<__purust_ffi::Hasher>>\);/);
  assert.match(res.code, /Hasher already consumed/);
  assert.match(res.code, /pub struct CommitTx\(pub\(crate\) std::sync::Mutex<std::option::Option<__purust_ffi::CommitTx>>\);/);
  assert.doesNotMatch(res.code, /tokio::sync::Mutex<std::option::Option<__purust_ffi::CommitTx>>/);
  assert.match(res.code, /pub struct CloneBox\(pub\(crate\) std::sync::Mutex<__purust_ffi::CloneBox>\);/);
  assert.doesNotMatch(res.code, /CloneBox already consumed/);
});

test('Case C: // purust:consume enables one-shot consumption without &mut H, while Clone/Copy stays reusable', () => {
  const osTy = handleAdt('OneShot');
  const idTy = handleAdt('TokenId');
  const cfg = { ...baseCfg, foreignDataNames: ['OneShot', 'TokenId'] };
  const rust = `
// purust:consume
pub struct OneShot { pub payload: i64 }
pub fn mkOneShot(n: i64) -> OneShot { OneShot { payload: n } }
pub fn fireOneShot(o: OneShot) -> i64 { o.payload }

#[derive(Clone, Copy)]
pub struct TokenId(pub i64);
pub fn mkTokenId(n: i64) -> TokenId { TokenId(n) }
pub fn useTokenId(t: TokenId) -> i64 { t.0 }
`;
  const foreigns = mkForeigns([
    ['mkOneShot', new Func([Int.value], effTy(osTy))],
    ['fireOneShot', new Func([osTy], effTy(Int.value))],
    ['mkTokenId', new Func([Int.value], effTy(idTy))],
    ['useTokenId', new Func([idTy], effTy(Int.value))],
  ]);
  const res = adaptFfi(cfg)(foreigns)(rust);
  assert.match(res.code, /pub struct OneShot\(pub\(crate\) std::cell::RefCell<std::option::Option<__purust_ffi::OneShot>>\);/);
  assert.match(res.code, /OneShot already consumed/);
  assert.match(res.code, /pub use __purust_ffi::TokenId;/);
  assert.doesNotMatch(res.code, /TokenId already consumed/);
});

test('compile_error! rejects &mut H in pure functions and &mut [T] / &mut Vec<T> on immutable Arrays', () => {
  const hTy = handleAdt('Counter');
  const cfg = { ...baseCfg, foreignDataNames: ['Counter'] };
  const rust = `
pub struct Counter { pub n: i64 }
pub fn pureMut(c: &mut Counter) -> i64 { c.n += 1; c.n }
pub fn mutSlice(xs: &mut [i64]) -> i64 { xs.len() as i64 }
pub fn mutVec(xs: &mut Vec<i64>) -> i64 { xs.len() as i64 }
`;
  const foreigns = mkForeigns([
    ['pureMut', new Func([hTy], Int.value)],
    ['mutSlice', new Func([new ArrTy(Int.value)], effTy(Int.value))],
    ['mutVec', new Func([new ArrTy(Int.value)], effTy(Int.value))],
  ]);
  const res = adaptFfi(cfg)(foreigns)(rust);
  assert.match(res.code, /compile_error!\("purust FFI: `&mut \.\.\.` is only allowed in `Effect`/);
  assert.match(res.code, /compile_error!\("purust FFI: `&mut \[T\]` is not allowed on immutable PureScript `Array`/);
  assert.match(res.code, /compile_error!\("purust FFI: `&mut Vec<T>` is not allowed on immutable PureScript `Array`/);
});

test('Phase 5: ergonomic String and Array Rust variants plus zero-copy &[i64] / &[f64] / Cow<[T]>', () => {
  const rust = `
use std::borrow::Cow;
use std::sync::Arc;
use std::rc::Rc;

pub fn sumI64(xs: &[i64]) -> i64 { xs.iter().sum() }
pub fn sumF64(xs: &[f64]) -> f64 { xs.iter().sum() }
pub fn cowSlice(xs: Cow<'_, [i64]>) -> Box<[i64]> { xs.into_owned().into_boxed_slice() }
pub fn asRefSlice(xs: impl AsRef<[i64]>) -> impl IntoIterator<Item = i64> { xs.as_ref().to_vec() }
pub fn iterIn(xs: impl IntoIterator<Item = i64>) -> Vec<i64> { xs.into_iter().collect() }
pub fn boxRcArcSlice(a: Box<[i64]>, b: Rc<[i64]>, c: Arc<[i64]>) -> i64 { (a.len() + b.len() + c.len()) as i64 }
pub fn cowStr(s: Cow<'_, str>) -> Box<str> { s.into_owned().into_boxed_str() }
pub fn asRefIntoStr(a: impl AsRef<str>, b: impl Into<String>) -> String { format!("{}:{}", a.as_ref(), b.into()) }
pub fn smartStr(a: Box<str>, b: Rc<str>, c: Arc<str>) -> Arc<str> { Arc::from(format!("{a}{b}{c}")) }
`;
  const foreigns = mkForeigns([
    ['sumI64', new Func([new ArrTy(Int.value)], Int.value)],
    ['sumF64', new Func([new ArrTy(Num.value)], Num.value)],
    ['cowSlice', new Func([new ArrTy(Int.value)], new ArrTy(Int.value))],
    ['asRefSlice', new Func([new ArrTy(Int.value)], new ArrTy(Int.value))],
    ['iterIn', new Func([new ArrTy(Int.value)], new ArrTy(Int.value))],
    ['boxRcArcSlice', new Func([new ArrTy(Int.value), new ArrTy(Int.value), new ArrTy(Int.value)], Int.value)],
    ['cowStr', new Func([Str.value], Str.value)],
    ['asRefIntoStr', new Func([Str.value, Str.value], Str.value)],
    ['smartStr', new Func([Str.value, Str.value, Str.value], Str.value)],
  ]);
  const res = adaptFfi(baseCfg)(foreigns)(rust);
  assert.equal(res.isIdiomatic, true);
  assert.match(res.code, /purust_core::Value::IntArray\(__ints\) => __ints\.as_slice\(\)/);
  assert.match(res.code, /purust_core::Value::NumberArray\(__nums\) => __nums\.as_slice\(\)/);
  assert.match(res.code, /std::borrow::Cow::Borrowed\(__ints\.as_slice\(\)\)/);
  assert.match(res.code, /\.into_boxed_slice\(\)/);
  assert.match(res.code, /\.into_vec\(\)/);
  assert.match(res.code, /into_iter\(\)\.collect::<Vec<i64>>\(\)/);
  assert.match(res.code, /\.into_boxed_str\(\)/);
  assert.match(res.code, /std::sync::Arc::<str>::from/);
  assert.match(res.code, /std::rc::Rc::<str>::from/);
});

test('Phase 6: lossless UTF-16 &[u16] / Vec<u16> for Prim.String without breaking Array Int', () => {
  const rust = `
use std::borrow::Cow;

pub fn utf16Echo(input: &[u16]) -> Vec<u16> { input.to_vec() }
pub fn utf16Cow(input: Cow<'_, [u16]>) -> Box<[u16]> { input.into_owned().into_boxed_slice() }
pub fn sumU16Array(xs: &[u16]) -> i64 { xs.iter().map(|&n| n as i64).sum() }
`;
  const foreigns = mkForeigns([
    ['utf16Echo', new Func([Str.value], Str.value)],
    ['utf16Cow', new Func([Str.value], Str.value)],
    ['sumU16Array', new Func([new ArrTy(Int.value)], Int.value)],
  ]);
  const res = adaptFfi(baseCfg)(foreigns)(rust);
  assert.equal(res.isIdiomatic, true);
  assert.match(res.code, /purust_core::purust_string_to_utf16\(a0\.as_str\(\)\)/);
  assert.match(res.code, /purust_core::PursString::from_utf16\(\(__res\)\.as_slice\(\)\)/);
  assert.match(res.code, /pub fn Demo_utf16Echo__pborrow\(a0: &purust_core::PursString\)/);
  assert.match(res.code, /unwrap_array\(\)\.iter\(\)\.map\(\|__el\| \(\(__el\.clone\(\)\)\.unwrap_int\(\)\) as u16\)/);
  assert.doesNotMatch(res.code, /fn __purust_to_json/);
});

test('Phase 6: serde_json::Value & Option<serde_json::Value> bridging and import-form resolution', () => {
  const foreignTy = new ADT('Foreign', ['Foreign', 'Foreign'], []);
  const eitherTy = (l, r) => new ADT('Either', ['Data', 'Either', 'Either'], [l, r]);
  const nullableTy = (inner) => new ADT('Nullable', ['Data', 'Nullable', 'Nullable'], [inner]);
  const rust = `
use serde_json::Value;

pub const jsonNull: Value = Value::Null;
pub fn isNull(value: &Option<Value>) -> bool { matches!(value, Some(Value::Null)) }
pub fn patch(value: Option<Value>) -> Option<Value> { value }
pub fn maybeJson(value: Option<&Value>) -> Option<Value> { value.cloned() }
pub fn nullableJson(value: Option<Value>) -> Option<Value> { value }
pub fn parseJson<R>(left: impl Fn(&str) -> R, right: impl Fn(Value) -> R, input: &str) -> R {
    match serde_json::from_str::<Value>(input) {
        Ok(v) => right(v),
        Err(e) => left(&e.to_string()),
    }
}
`;
  const foreigns = mkForeigns([
    ['jsonNull', foreignTy],
    ['isNull', new Func([foreignTy], BoolTy.value)],
    ['patch', new Func([foreignTy], foreignTy)],
    ['maybeJson', new Func([maybeTy(foreignTy)], maybeTy(foreignTy))],
    ['nullableJson', new Func([nullableTy(foreignTy)], nullableTy(foreignTy))],
    ['parseJson', new Func([new Func([Str.value], eitherTy(Str.value, foreignTy)), new Func([foreignTy], eitherTy(Str.value, foreignTy)), Str.value], eitherTy(Str.value, foreignTy))],
  ]);
  const res = adaptFfi(baseCfg)(foreigns)(rust);
  assert.equal(res.isIdiomatic, true);
  assert.match(res.code, /fn __purust_to_json\(v: &purust_core::Value\)/);
  assert.match(res.code, /fn __purust_from_json\(j: serde_json::Value\)/);
  // Option<Value> on Foreign maps undefined <-> None (NOT Maybe)
  assert.match(res.code, /let __arg0_ref = __purust_to_json\(&\(a0\)\);/);
  assert.match(res.code, /std::option::Option::Some\(__j\) => __purust_from_json\(__j\), std::option::Option::None => purust_core::Value::Unit/);
  // Option<&Value> on Maybe Foreign still uses Data.Maybe
  assert.match(res.code, /Purs_Data_Maybe::Maybe::Just\(__v\)/);
  // Option<Value> on Nullable Foreign still uses Data.Nullable
  assert.match(res.code, /Purs_Data_Nullable::Data_Nullable_notNull/);
  // Generic <R> returning concrete Either passes Rc<Either> directly without boxing/unboxing
  assert.match(res.code, /pub fn Demo_parseJson__pborrow\([^)]*\) -> std::rc::Rc<Purs_Data_Either::Either> \{[\s\S]*?__purust_ffi::parseJson[\s\S]*?let __out = __res;/);
  assert.match(res.code, /__cb0: serde_json::Value/);
});

test('Phase 6: Box<dyn Any + Send + Sync>, async microtask callbacks, and background Future return', () => {
  const tvA = new TypeVar('a');
  const eitherTy = new ADT('Either', ['Data', 'Either', 'Either'], [Str.value, Int.value]);
  const effFn1 = new ADT('EffectFn1', ['Effect', 'Uncurried', 'EffectFn1'], [Str.value, unitTy]);
  const rust = `
use std::any::Any;
use std::future::Future;
use std::pin::Pin;
use std::sync::Arc;

type Opaque = Box<dyn Any + Send + Sync>;
type BoxFuture<T> = Pin<Box<dyn Future<Output = T> + Send>>;
type BoxError = Box<dyn std::error::Error + Send + Sync>;

pub fn dispatch(handler: Arc<dyn Fn(Opaque) -> Opaque + Send + Sync>, payload: Opaque) -> Opaque {
    handler(payload)
}

pub async fn consume(
    cb: impl Fn(String) -> BoxFuture<Result<(), String>> + Send + Sync + 'static,
) -> Result<BoxFuture<Result<(), BoxError>>, String> {
    let cb = Arc::new(cb);
    Ok(Box::pin(async move {
        cb("hi".to_owned()).await?;
        Ok(())
    }))
}
`;
  const foreigns = mkForeigns([
    ['dispatch', new ForAll('a', new Func([new Func([tvA], eitherTy), tvA], eitherTy))],
    ['consume', new Func([effFn1], affTy(unitTy))],
  ]);
  const res = adaptFfi({ ...baseCfg, threaded: true })(foreigns)(rust);
  assert.equal(res.isIdiomatic, true);
  assert.match(res.code, /__cb0: Box<dyn std::any::Any \+ Send \+ Sync>/);
  assert.match(res.code, /Box::new\(a1\) as Box<dyn std::any::Any \+ Send \+ Sync>/);
  assert.match(res.code, /\.downcast::<purust_core::Value>\(\)/);
  assert.match(res.code, /\.into_class_shared::<Purs_Data_Either::Either>\(\)/);
  assert.match(res.code, /purust_core::aff::run_on_microtask\(move \|\|/);
  assert.match(res.code, /purust_core::aff::spawn_background\(__res\); purust_core::Value::Unit/);
});
