// Unit tests for automatic reachability-based `--threaded` detection.
import assert from 'node:assert/strict';
import test from 'node:test';
import { Just, Nothing } from '../../output/Data.Maybe/index.js';
import { detectThreadedReason } from '../../output/Purust.Threading/index.js';

const mod = (name, imports = [], ffiContent = '') => ({ name, imports, ffiContent });

test('pure sync module graph stays single-threaded (Rc)', () => {
  const res = detectThreadedReason('Main')([
    mod('Main', ['Prelude', 'Effect', 'Helper']),
    mod('Helper', ['Prelude'], 'pub fn add(a: i32, b: i32) -> i32 { a + b }'),
    mod('Prelude', []),
    mod('Effect', []),
  ]);
  assert.deepEqual(res, Nothing.value);
});

test('reachable Effect.Aff auto-enables --threaded', () => {
  const res = detectThreadedReason('Main')([
    mod('Main', ['Prelude', 'Client']),
    mod('Client', ['Effect.Aff']),
    mod('Effect.Aff', []),
    mod('Prelude', []),
  ]);
  assert.deepEqual(res, new Just('Effect.Aff'));
});

test('unreachable Effect.Aff in shared workspace does NOT enable --threaded', () => {
  const res = detectThreadedReason('SyncMain')([
    mod('SyncMain', ['Prelude', 'IdiomaticSync']),
    mod('IdiomaticSync', ['Prelude'], 'pub fn echo(s: &str) -> String { s.to_owned() }'),
    mod('AsyncMain', ['Effect.Aff', 'IdiomaticAsync']),
    mod('IdiomaticAsync', ['Effect.Aff.Compat'], 'pub async fn fetch() -> Result<String, String> { Ok("hi".into()) }'),
    mod('Effect.Aff', []),
    mod('Effect.Aff.Compat', []),
    mod('Prelude', []),
  ]);
  assert.deepEqual(res, Nothing.value);
});

test('reachable idiomatic async or multi-threaded FFI (pub async fn / tokio:: / thread::spawn / rayon::) auto-enables threaded mode', () => {
  const resAsync = detectThreadedReason('Main')([
    mod('Main', ['Worker']),
    mod('Worker', [], 'pub async fn fetch(id: &str) -> Result<String, String> { Ok(id.into()) }'),
  ]);
  assert.deepEqual(resAsync, new Just('Worker.rs async FFI'));

  const resTokio = detectThreadedReason('Main')([
    mod('Main', ['Net']),
    mod('Net', [], 'pub fn run() { let _ = tokio::runtime::Handle::current(); }'),
  ]);
  assert.deepEqual(resTokio, new Just('Net.rs async FFI'));

  const resThread = detectThreadedReason('Main')([
    mod('Main', ['Pool']),
    mod('Pool', [], 'pub fn parallel(f: impl Fn(i32) -> i32) { std::thread::spawn(move || f(1)); }'),
  ]);
  assert.deepEqual(resThread, new Just('Pool.rs async FFI'));

  const resRayon = detectThreadedReason('Main')([
    mod('Main', ['Par']),
    mod('Par', [], 'pub fn sum(xs: &[i64]) -> i64 { rayon::join(|| xs.len() as i64, || 0).0 }'),
  ]);
  assert.deepEqual(resRayon, new Just('Par.rs async FFI'));
});

test('comments mentioning async/tokio in FFI do NOT trigger false positives', () => {
  const res = detectThreadedReason('Main')([
    mod('Main', ['Pure']),
    mod('Pure', [], '// Unlike tokio::spawn or pub async fn foo(), this is pure sync!\npub fn add(a: i32, b: i32) -> i32 { a + b }'),
  ]);
  assert.deepEqual(res, Nothing.value);
});
