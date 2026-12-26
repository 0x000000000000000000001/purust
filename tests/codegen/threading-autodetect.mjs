// Unit tests for automatic reachability-based `--threaded` detection and single-threaded FFI pruning.
import assert from 'node:assert/strict';
import test from 'node:test';
import { Just, Nothing } from '../../output/Data.Maybe/index.js';
import { fromFoldable as mapFromFoldable } from '../../output/Data.Map/index.js';
import { foldableArray } from '../../output/Data.Foldable/index.js';
import { ordString } from '../../output/Data.Ord/index.js';
import { Tuple } from '../../output/Data.Tuple/index.js';
import {
  analyzeFfiSummary,
  detectThreadedReason,
  pruneFfiForSingleThreaded,
  threadedRuntimeModKeys,
} from '../../output/Purust.Threading/index.js';
import { computeValueReachability, emptyFfiSummary } from '../../output/Purust.Threading.Reachability/index.js';

const mod = (name, imports = [], ffiContent = '') => ({ name, imports, ffiContent });
const refsMap = (pairs) => mapFromFoldable(ordString)(foldableArray)(pairs.map(([k, vs]) => new Tuple(k, vs)));
const sumMod = (name, exports, foreignNames, declRefPairs, ffiContent = '') => ({
  name,
  exports,
  foreignNames,
  declRefs: refsMap(declRefPairs),
  ffiSummary: ffiContent ? analyzeFfiSummary(`${name.replaceAll('.', '_')}_`)(ffiContent) : emptyFfiSummary,
});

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

const MIXED_PROCESS_FFI = `
use std::rc::Rc;
use std::sync::OnceLock;
use Purs_Node_EventEmitter::{purust_emitter_emit, EventEmitter};
pub type Process = EventEmitter;
static PROCESS: OnceLock<Rc<EventEmitter>> = OnceLock::new();
static STDIN: OnceLock<Rc<EventEmitter>> = OnceLock::new();
fn process_emitter() -> Rc<EventEmitter> {
    PROCESS.get_or_init(|| { std::thread::spawn(|| {}); Rc::new(EventEmitter::new_native()) }).clone()
}
fn terminate(code: i64) -> ! { std::process::exit(code as i32) }
pub fn Node_Process_process() -> Rc<Process> { process_emitter() }
pub fn Node_Process_argv() -> crate::UnknownType { crate::mk_array(Vec::new()) }
pub fn Node_Process_exitImpl() -> crate::UnknownType {
    crate::Value::Func1(purust_core::Func1::Shared(Rc::new(|code| {
        let code = code.unwrap_int();
        purust_emitter_emit(&process_emitter(), "exit", vec![crate::mk_int(code)]);
        terminate(code)
    })))
}
pub fn Node_Process_stdin() -> Rc<Purs_Node_Stream::Stream> {
    STDIN.get_or_init(|| Purs_Node_Stream::purust_stream_new_stream(true, false)).clone()
}
`;

test('value-level reachability: sync Node.FS.Sync + Node.Process.argv/exit stays single-threaded despite type-only Node.Stream import', () => {
  const res = computeValueReachability('Main')([
    sumMod('Main', ['main'], [], [['main', [
      { mod: 'Node.FS.Sync', ident: 'exists' },
      { mod: 'Node.Process', ident: 'argv' },
      { mod: 'Node.Process', ident: "exit'" },
    ]]]),
    sumMod('Node.FS.Sync', ['exists'], ['existsImpl'], [['exists', [{ mod: 'Node.FS.Sync', ident: 'existsImpl' }]]],
      'pub fn Node_FS_Sync_existsImpl(p: &str) -> bool { std::path::Path::new(p).exists() }'),
    sumMod('Node.Process', ['argv', "exit'", 'stdin', 'process'], ['argv', 'exitImpl', 'stdin', 'process'],
      [["exit'", [{ mod: 'Node.Process', ident: 'exitImpl' }]]], MIXED_PROCESS_FFI),
    sumMod('Node.Stream', ['onData'], ['onData'], [], 'pub fn Node_Stream_onData() {}'),
  ]);
  assert.deepEqual(res.threadedReason, Nothing.value);

  const pruned = pruneFfiForSingleThreaded('Node_Process_')(MIXED_PROCESS_FFI)(threadedRuntimeModKeys);
  assert.equal(pruned.pruned, true);
  assert.doesNotMatch(pruned.code, /Purs_Node_Stream/);
  assert.doesNotMatch(pruned.code, /thread::spawn/);
  assert.doesNotMatch(pruned.code, /OnceLock<Rc</);
  assert.match(pruned.code, /pub fn Node_Process_argv/);
  assert.match(pruned.code, /pub fn Node_Process_exitImpl/);
});

test('value-level reachability: real Node.Process.stdin/Node.Stream, Node.Process.process, Effect.Aff/Control.Parallel, Effect.AVar, Node.FS.Async still auto-enable --threaded', () => {
  // 1. Node.Process.stdin -> Node.Stream
  const rStream = computeValueReachability('Main')([
    sumMod('Main', ['main'], [], [['main', [{ mod: 'Node.Process', ident: 'stdin' }]]]),
    sumMod('Node.Process', ['stdin'], ['stdin'], [], MIXED_PROCESS_FFI),
    sumMod('Node.Stream', [], [], []),
  ]);
  assert.deepEqual(rStream.threadedReason, new Just('Node.Stream'));

  // 2. Node.Process.process -> thread::spawn signal watcher
  const rProc = computeValueReachability('Main')([
    sumMod('Main', ['main'], [], [['main', [{ mod: 'Node.Process', ident: 'process' }]]]),
    sumMod('Node.Process', ['process'], ['process'], [], MIXED_PROCESS_FFI),
  ]);
  assert.deepEqual(rProc.threadedReason, new Just('Node.Process.rs async FFI'));

  // 3. Control.Parallel with Aff (via Effect.Aff.parallelAff dictionary)
  const rParAff = computeValueReachability('Main')([
    sumMod('Main', ['main'], [], [['main', [
      { mod: 'Control.Parallel', ident: 'parTraverse' },
      { mod: 'Effect.Aff', ident: 'parallelAff' },
    ]]]),
    sumMod('Control.Parallel', ['parTraverse'], [], [['parTraverse', []]]),
    sumMod('Effect.Aff', ['parallelAff'], [], [['parallelAff', []]]),
  ]);
  assert.deepEqual(rParAff.threadedReason, new Just('Effect.Aff'));

  // 4. Effect.AVar
  const rAVar = computeValueReachability('Main')([
    sumMod('Main', ['main'], [], [['main', [{ mod: 'Effect.AVar', ident: 'empty' }]]]),
    sumMod('Effect.AVar', ['empty'], ['empty'], []),
  ]);
  assert.deepEqual(rAVar.threadedReason, new Just('Effect.AVar'));

  // 5. Node.FS.Async
  const rAsyncFs = computeValueReachability('Main')([
    sumMod('Main', ['main'], [], [['main', [{ mod: 'Node.FS.Async', ident: 'exists' }]]]),
    sumMod('Node.FS.Async', ['exists'], ['existsImpl'], [['exists', [{ mod: 'Node.FS.Async', ident: 'existsImpl' }]]]),
  ]);
  assert.deepEqual(rAsyncFs.threadedReason, new Just('Node.FS.Async'));
});

test('value-level reachability: mixed user FFI module stays single-threaded when only sync export is used, and auto-enables --threaded when async export is used', () => {
  const mixedUserFfi = `
pub fn sync_add(a: i64, b: i64) -> i64 { a + b }
pub async fn async_fetch(url: &str) -> Result<String, String> { Ok(url.to_owned()) }
`;
  const rSync = computeValueReachability('Main')([
    sumMod('Main', ['main'], [], [['main', [{ mod: 'MyLib', ident: 'sync_add' }]]]),
    sumMod('MyLib', ['sync_add', 'async_fetch'], ['sync_add', 'async_fetch'], [], mixedUserFfi),
  ]);
  assert.deepEqual(rSync.threadedReason, Nothing.value);

  const rAsync = computeValueReachability('Main')([
    sumMod('Main', ['main'], [], [['main', [{ mod: 'MyLib', ident: 'async_fetch' }]]]),
    sumMod('MyLib', ['sync_add', 'async_fetch'], ['sync_add', 'async_fetch'], [], mixedUserFfi),
  ]);
  assert.deepEqual(rAsync.threadedReason, new Just('MyLib.rs async FFI'));
});
