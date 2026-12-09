// Unit & contract tests for idiomatic Rust FFI bridge ergonomics:
// polymorphic generics (<T>), Tuple (A, B), #[purust(name = "...")],
// local zero-dep Effect, and crisp compile_error! arity diagnostics.
import assert from 'node:assert/strict';
import test from 'node:test';
import { fromFoldable as mapFromFoldable, empty as emptyMap } from '../../output/Data.Map/index.js';
import { empty as emptySet } from '../../output/Data.Set/index.js';
import { foldableArray } from '../../output/Data.Foldable/index.js';
import { ordString } from '../../output/Data.Ord/index.js';
import { Just } from '../../output/Data.Maybe/index.js';
import { Tuple } from '../../output/Data.Tuple/index.js';
import {
  ADT, Any, Array as ArrTy, ForAll, Func, Int, String as Str, TypeVar,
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

test('polymorphic generics <T: Clone> resolve to purust_core::Value without handle unboxing', () => {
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
  assert.match(res.code, /__purust_ffi::firstOr\(a0, __arg1_vec\.as_slice\(\)\)/);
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
  assert.match(res.code, /Purs_Data_Tuple::Tuple::Tuple\(purust_core::Value::Int\(\(__t0\) as i64\), purust_core::Value::String\(purust_core::purust_string_from_utf8\(&\(__t1\)\)\)\)/);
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
  const affStr = new ADT('EffectFnAff', ['Effect', 'Aff', 'Compat', 'EffectFnAff'], [Str.value]);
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
  const handleTy = new ADT('MyFlag', ['Demo', 'MyFlag'], []);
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
