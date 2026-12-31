// Unit tests for automatic reachability-based `--threaded` detection and single-threaded FFI pruning.
import assert from 'node:assert/strict';
import test from 'node:test';
import { mkdtempSync, rmSync, writeFileSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { spawnSync } from 'node:child_process';
import { Just, Nothing } from '../../output/Data.Maybe/index.js';
import { fromFoldable as mapFromFoldable } from '../../output/Data.Map/index.js';
import { foldableArray } from '../../output/Data.Foldable/index.js';
import { ordString } from '../../output/Data.Ord/index.js';
import { Tuple } from '../../output/Data.Tuple/index.js';
import {
  analyzeFfiSummary,
  detectThreadedReason,
  pruneFfiForSingleThreaded,
  pruneFfiForSingleThreadedKeeping,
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
fn maybe_install_signal_handler(_event: &str) { std::thread::spawn(|| {}); }
fn process_emitter() -> Rc<EventEmitter> {
    PROCESS.get_or_init(|| {
        let emitter = Rc::new(EventEmitter::new_native());
        purust_emitter_set_listen_hook(&emitter, std::sync::Arc::new(|event| {
            maybe_install_signal_handler(event);
        }));
        emitter
    }).clone()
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

test('dead-singleton emitter elision is general across unpatched, hook-patched, option-get-patched, and arbitrary modules, while rejecting side-effectful emitters', () => {
  // 1. Patched Node.Process using purust_core::microtasks::run_exit_hook (zero emitter coupling in exit/exitImpl)
  const hookPatchedProcessFfi = `
use std::rc::Rc;
use std::sync::OnceLock;
use Purs_Node_EventEmitter::{purust_emitter_emit, purust_emitter_set_listen_hook, EventEmitter};
pub type Process = EventEmitter;
static PROCESS: OnceLock<Rc<EventEmitter>> = OnceLock::new();
fn maybe_install_signal_handler(_event: &str) { std::thread::spawn(|| {}); }
fn process_emitter() -> Rc<EventEmitter> {
    PROCESS.get_or_init(|| {
        let emitter = Rc::new(EventEmitter::new_native());
        purust_emitter_set_listen_hook(&emitter, std::sync::Arc::new(|event| {
            maybe_install_signal_handler(event);
        }));
        let exit_emitter = emitter.clone();
        purust_core::microtasks::set_exit_hook(Some(Box::new(move |code| {
            purust_emitter_emit(&exit_emitter, "exit", vec![crate::mk_int(code)]);
        })));
        emitter
    }).clone()
}
fn terminate(code: i64) -> ! { std::process::exit(code as i32) }
pub fn Node_Process_process() -> Rc<Process> { process_emitter() }
pub fn Node_Process_exitImpl() -> crate::UnknownType {
    crate::Value::Func1(purust_core::Func1::Shared(Rc::new(|code| {
        let code = code.unwrap_int();
        purust_core::microtasks::run_exit_hook(code);
        terminate(code)
    })))
}
`;
  const rHook = computeValueReachability('Main')([
    sumMod('Main', ['main'], [], [['main', [{ mod: 'Node.Process', ident: "exit'" }]]]),
    sumMod('Node.Process', ["exit'", 'process'], ['exitImpl', 'process'],
      [["exit'", [{ mod: 'Node.Process', ident: 'exitImpl' }]]], hookPatchedProcessFfi),
  ]);
  assert.deepEqual(rHook.threadedReason, Nothing.value);
  const pHook = pruneFfiForSingleThreaded('Node_Process_')(hookPatchedProcessFfi)(threadedRuntimeModKeys);
  assert.equal(pHook.pruned, true);
  assert.match(pHook.code, /purust_core::microtasks::run_exit_hook\(code\)/);
  assert.doesNotMatch(pHook.code, /Node_Process_exitImpl[^{]*\{ unimplemented!\(\) \}/);

  // 2. Option-get style (`if let Some(emitter) = PROCESS.get() { purust_emitter_emit(...); }`)
  const optGetFfi = MIXED_PROCESS_FFI.replace(
    'purust_emitter_emit(&process_emitter(), "exit", vec![crate::mk_int(code)]);',
    'if let Some(emitter) = PROCESS.get() { purust_emitter_emit(emitter, "exit", vec![crate::mk_int(code)]); }'
  );
  const rOpt = computeValueReachability('Main')([
    sumMod('Main', ['main'], [], [['main', [{ mod: 'Node.Process', ident: "exit'" }]]]),
    sumMod('Node.Process', ["exit'", 'process'], ['exitImpl', 'process'],
      [["exit'", [{ mod: 'Node.Process', ident: 'exitImpl' }]]], optGetFfi),
  ]);
  assert.deepEqual(rOpt.threadedReason, Nothing.value);
  const pOpt = pruneFfiForSingleThreaded('Node_Process_')(optGetFfi)(threadedRuntimeModKeys);
  assert.doesNotMatch(pOpt.code, /Node_Process_exitImpl[^{]*\{ unimplemented!\(\) \}/);
  assert.match(pOpt.code, /terminate\(code\)/);

  // 3. Arbitrary non-Node_Process_ module with private lazy EventEmitter singleton
  const customBusFfi = `
use std::rc::Rc;
use std::sync::OnceLock;
use Purs_Node_EventEmitter::{purust_emitter_emit, EventEmitter};
static BUS: OnceLock<Rc<EventEmitter>> = OnceLock::new();
fn bus_singleton() -> Rc<EventEmitter> {
    BUS.get_or_init(|| Rc::new(EventEmitter::new_native())).clone()
}
pub fn Custom_Bus_emitter() -> Rc<EventEmitter> { bus_singleton() }
pub fn Custom_Bus_ping(x: i64) -> i64 {
    purust_emitter_emit(&bus_singleton(), "ping", vec![crate::mk_int(x)]);
    x + 1
}
`;
  const customSum = analyzeFfiSummary('Custom_Bus_')(customBusFfi);
  assert.equal(customSum.exports.find(e => e.name === 'ping')?.threaded, false);
  assert.equal(customSum.exports.find(e => e.name === 'emitter')?.threaded, true);

  // 4. Negative soundness checks: eager side effect in getter, non-pure emit arg, used return value, or if-let-else must NOT be elided
  const eagerSideEffectFfi = `
use std::rc::Rc;
use std::sync::OnceLock;
use Purs_Node_EventEmitter::{purust_emitter_emit, EventEmitter};
static BUS: OnceLock<Rc<EventEmitter>> = OnceLock::new();
fn bus_singleton() -> Rc<EventEmitter> {
    BUS.get_or_init(|| { std::thread::spawn(|| {}); Rc::new(EventEmitter::new_native()) }).clone()
}
pub fn Bad_ping(x: i64) -> i64 {
    purust_emitter_emit(&bus_singleton(), "ping", vec![crate::mk_int(x)]);
    x
}
`;
  assert.equal(analyzeFfiSummary('Bad_')(eagerSideEffectFfi).exports.find(e => e.name === 'ping')?.threaded, true);

  const usedRetFfi = `
use std::rc::Rc;
use std::sync::OnceLock;
use Purs_Node_EventEmitter::{purust_emitter_emit, EventEmitter};
static BUS: OnceLock<Rc<EventEmitter>> = OnceLock::new();
fn bus_singleton() -> Rc<EventEmitter> {
    BUS.get_or_init(|| Rc::new(EventEmitter::new_native())).clone()
}
pub fn Bad_emitRet(x: i64) -> bool {
    let had = purust_emitter_emit(&bus_singleton(), "ping", vec![crate::mk_int(x)]);
    had
}
`;
  assert.equal(analyzeFfiSummary('Bad_')(usedRetFfi).exports.find(e => e.name === 'emitRet')?.threaded, true);

  const ifElseFfi = `
use std::rc::Rc;
use std::sync::OnceLock;
use Purs_Node_EventEmitter::{purust_emitter_emit, EventEmitter};
static BUS: OnceLock<Rc<EventEmitter>> = OnceLock::new();
pub fn Bad_else(x: i64) -> i64 {
    if let Some(e) = BUS.get() { purust_emitter_emit(e, "ping", vec![crate::mk_int(x)]); } else { let _ = x; }
    x
}
`;
  assert.equal(analyzeFfiSummary('Bad_')(ifElseFfi).exports.find(e => e.name === 'else')?.threaded, true);
});

test('splitRustTopItems handles const fn / const unsafe fn / const extern "C" fn without swallowing subsequent exports', () => {
  const constFnFfi = `
pub const fn helper() -> i64 { 42 }
pub const unsafe fn uhelper() -> i64 { 1 }
pub const extern "C" fn chelper() -> i64 { 2 }
pub const unsafe extern "C" fn cuhelper() -> i64 { 3 }
pub const CONST_BLOCK: i64 = { let x = 4; x };
const fn_count: usize = 5;
pub fn Foo_sync() -> i64 { helper() + CONST_BLOCK + (fn_count as i64) }
pub async fn Foo_async() -> i64 { helper() }
`;
  const sum = analyzeFfiSummary('Foo_')(constFnFfi);
  assert.equal(sum.canSplit, true);
  const byName = Object.fromEntries(sum.exports.map(e => [e.name, e.threaded]));
  assert.deepEqual(byName, {
    helper: false,
    uhelper: false,
    chelper: false,
    cuhelper: false,
    sync: false,
    async: true,
  });

  // Reachability must detect Foo_async (no silent --threaded false negative) and keep Foo_sync single-threaded
  const rSync = computeValueReachability('Main')([
    sumMod('Main', ['main'], [], [['main', [{ mod: 'Foo', ident: 'sync' }]]]),
    sumMod('Foo', ['sync', 'async'], ['sync', 'async'], [], constFnFfi),
  ]);
  assert.deepEqual(rSync.threadedReason, Nothing.value);

  const rAsync = computeValueReachability('Main')([
    sumMod('Main', ['main'], [], [['main', [{ mod: 'Foo', ident: 'async' }]]]),
    sumMod('Foo', ['sync', 'async'], ['sync', 'async'], [], constFnFfi),
  ]);
  assert.deepEqual(rAsync.threadedReason, new Just('Foo.rs async FFI'));

  // Pruned output must retain const fn helpers + Foo_sync and compile cleanly with rustc
  const pruned = pruneFfiForSingleThreaded('Foo_')(constFnFfi)(threadedRuntimeModKeys);
  assert.equal(pruned.pruned, true);
  assert.match(pruned.code, /pub fn Foo_sync/);
  assert.ok(pruned.omittedExports.includes('async'));

  const dir = mkdtempSync(join(tmpdir(), 'purust-const-fn-'));
  try {
    writeFileSync(join(dir, 'lib.rs'), pruned.code, 'utf8');
    const comp = spawnSync('rustc', ['--crate-type=lib', '--edition=2021', '-A', 'warnings', join(dir, 'lib.rs'), '-o', join(dir, 'lib.rlib')], {
      encoding: 'utf8',
    });
    assert.equal(comp.status, 0, `rustc failed on pruned const-fn FFI:\n${comp.stderr}\n${pruned.code}`);
  } finally {
    rmSync(dir, { recursive: true, force: true });
  }
});

test('pruneFfiForSingleThreaded refuses to emit E0412/E0425 stubs referencing pruned use imports or pruned local types', () => {
  const aliasFfi = `
use std::rc::Rc;
use Purs_Node_Stream::Stream;
use Purs_Node_Stream as NS;
use Purs_Node_Stream::Stream as StreamAlias;
pub type MyHandle = Purs_Node_Stream::Stream;
pub struct LocalStreamWrap(pub Purs_Node_Stream::Stream);
pub fn Foo_sync(x: i64) -> i64 { x + 1 }
pub fn Foo_makeStream() -> Rc<Stream> { Purs_Node_Stream::purust_stream_new_stream(true, false) }
pub fn Foo_makeNs() -> Rc<NS::Stream> { Purs_Node_Stream::purust_stream_new_stream(true, false) }
pub fn Foo_makeStreamAlias() -> Rc<StreamAlias> { Purs_Node_Stream::purust_stream_new_stream(true, false) }
pub fn Foo_makeAlias() -> Rc<MyHandle> { Purs_Node_Stream::purust_stream_new_stream(true, false) }
pub fn Foo_makeWrap() -> Rc<LocalStreamWrap> { unimplemented!() }
pub fn Foo_safeStub(x: i64) -> i64 { std::thread::spawn(|| {}); x }
`;
  const pruned = pruneFfiForSingleThreaded('Foo_')(aliasFfi)(threadedRuntimeModKeys);
  assert.equal(pruned.pruned, true);
  for (const name of ['makeStream', 'makeNs', 'makeStreamAlias', 'makeAlias', 'makeWrap']) {
    assert.ok(pruned.omittedExports.includes(name), `${name} must be in omittedExports`);
    assert.doesNotMatch(pruned.code, new RegExp(`Foo_${name}`), `${name} must not emit a broken stub`);
  }
  assert.ok(!pruned.omittedExports.includes('safeStub'), 'safeStub has single-threaded-safe signature and should be stubbed');
  assert.match(pruned.code, /pub fn Foo_safeStub\(x: i64\) -> i64 \{ unimplemented!\(\) \}/);
  assert.match(pruned.code, /pub fn Foo_sync\(x: i64\) -> i64/);

  // Also test wildcard `use Purs_Node_Stream::*;`
  const wildcardFfi = `
use std::rc::Rc;
use Purs_Node_Stream::*;
pub fn Bar_sync(x: i64) -> i64 { x }
pub fn Bar_makeWildcard() -> Rc<Stream> { purust_stream_new_stream(true, false) }
`;
  const prunedWild = pruneFfiForSingleThreaded('Bar_')(wildcardFfi)(threadedRuntimeModKeys);
  assert.ok(prunedWild.omittedExports.includes('makeWildcard'), 'wildcard-imported type in signature must omit stub');
  assert.doesNotMatch(prunedWild.code, /Bar_makeWildcard/);

  const dir = mkdtempSync(join(tmpdir(), 'purust-prune-e0412-'));
  try {
    writeFileSync(join(dir, 'a.rs'), pruned.code, 'utf8');
    const c1 = spawnSync('rustc', ['--crate-type=lib', '--edition=2021', '-A', 'warnings', join(dir, 'a.rs'), '-o', join(dir, 'liba.rlib')], {
      encoding: 'utf8',
    });
    assert.equal(c1.status, 0, `rustc failed on pruned alias FFI:\n${c1.stderr}\n${pruned.code}`);

    writeFileSync(join(dir, 'b.rs'), prunedWild.code, 'utf8');
    const c2 = spawnSync('rustc', ['--crate-type=lib', '--edition=2021', '-A', 'warnings', join(dir, 'b.rs'), '-o', join(dir, 'libb.rlib')], {
      encoding: 'utf8',
    });
    assert.equal(c2.status, 0, `rustc failed on pruned wildcard FFI:\n${c2.stderr}\n${prunedWild.code}`);
  } finally {
    rmSync(dir, { recursive: true, force: true });
  }
});

test('computeValueReachability scales linearly on large cyclic binding graphs without O(N^2) queue copies', () => {
  const modCount = 200;
  const bindingsPerMod = 30;
  const mods = [];
  for (let m = 0; m < modCount; m++) {
    const modName = m === 0 ? 'Main' : `Big.M${m}`;
    const exports = [];
    const declRefs = [];
    for (let b = 0; b < bindingsPerMod; b++) {
      const ident = (m === 0 && b === 0) ? 'main' : `fn${b}`;
      exports.push(ident);
      const refs = [];
      if (b + 1 < bindingsPerMod) refs.push({ mod: modName, ident: `fn${b + 1}` });
      if (m + 1 < modCount) refs.push({ mod: `Big.M${m + 1}`, ident: `fn${b}` });
      if (m > 0 && b === 0) refs.push({ mod: 'Main', ident: 'main' }); // cycle back-edge
      if (m === modCount - 1 && b === bindingsPerMod - 1) {
        refs.push({ mod: 'Effect.AVar', ident: 'new' });
      }
      declRefs.push([ident, refs]);
    }
    mods.push(sumMod(modName, exports, [], declRefs));
  }
  mods.push(sumMod('Effect.AVar', ['new'], ['new'], []));

  const t0 = performance.now();
  const res = computeValueReachability('Main')(mods);
  const elapsedMs = performance.now() - t0;

  assert.deepEqual(res.threadedReason, new Just('Effect.AVar'));
  assert.ok(elapsedMs < 1000, `expected linear-time reachability (<1000ms for 6000 bindings in JS), got ${elapsedMs.toFixed(1)}ms`);
});

test('pruneFfiForSingleThreaded retains trait use imports (E0599) while dropping threaded/pruned-local uses', () => {
  const traitUseFfi = `
use std::fmt::Write;
use std::io::Read as _;
use std::io::{BufRead, Write as IoWrite};
use std::sync::OnceLock;
use std::rc::Rc;
use tokio;
enum DeadThreadedTag { A }
use DeadThreadedTag::*;

static DEAD: OnceLock<Rc<i64>> = OnceLock::new();
fn dead_helper() -> DeadThreadedTag {
    let _ = DEAD.get();
    A
}
pub fn Mod_dead() -> i64 {
    let _ = dead_helper();
    std::thread::spawn(|| 1i64).join().unwrap()
}
pub fn Mod_formatHex(x: i64) -> String {
    let mut out = String::new();
    let _ = write!(&mut out, "{:x}", x);
    let mut buf = Vec::new();
    let _ = (&b"hi"[..]).read_to_end(&mut buf);
    let mut sink = Vec::new();
    let _ = sink.write_all(&buf);
    let mut line = String::new();
    let _ = std::io::Cursor::new(b"a\\n").read_line(&mut line);
    out
}
`;
  const pruned = pruneFfiForSingleThreaded('Mod_')(traitUseFfi)(threadedRuntimeModKeys);
  assert.equal(pruned.pruned, true);
  assert.match(pruned.code, /use std::fmt::Write;/);
  assert.match(pruned.code, /use std::io::Read as _;/);
  assert.match(pruned.code, /use std::io::\{BufRead, Write as IoWrite\};/);
  assert.doesNotMatch(pruned.code, /use tokio;/);
  assert.doesNotMatch(pruned.code, /use DeadThreadedTag::\*;/);

  const dir = mkdtempSync(join(tmpdir(), 'purust-prune-trait-use-'));
  try {
    writeFileSync(join(dir, 'lib.rs'), pruned.code, 'utf8');
    const comp = spawnSync('rustc', ['--crate-type=lib', '--edition=2021', '-A', 'warnings', join(dir, 'lib.rs'), '-o', join(dir, 'lib.rlib')], {
      encoding: 'utf8',
    });
    assert.equal(comp.status, 0, `rustc failed on pruned trait-use FFI:\n${comp.stderr}\n${pruned.code}`);
  } finally {
    rmSync(dir, { recursive: true, force: true });
  }
});

test('pruneFfiForSingleThreadedKeeping preserves reachable threaded exports and their helpers instead of stubbing with unimplemented!()', () => {
  const mixedThreadedFfi = `
use std::fmt::Write;
use std::sync::OnceLock;
use std::rc::Rc;

static DEAD_STREAM: OnceLock<Rc<i64>> = OnceLock::new();
fn spawn_helper(n: i64) -> i64 {
    std::thread::spawn(move || n * 2).join().unwrap()
}
pub fn Probe_doubled(n: i64) -> i64 {
    spawn_helper(n)
}
pub fn Probe_deadStream() -> i64 {
    *DEAD_STREAM.get_or_init(|| Rc::new(1))
}
pub fn Probe_pure(n: i64) -> String {
    let mut s = String::new();
    let _ = write!(&mut s, "{}", n);
    s
}
`;
  // Without keepExports: doubled is stubbed with unimplemented!().
  const prunedUnkept = pruneFfiForSingleThreaded('Probe_')(mixedThreadedFfi)(threadedRuntimeModKeys);
  assert.equal(prunedUnkept.pruned, true);
  assert.match(prunedUnkept.code, /pub fn Probe_doubled\(n: i64\) -> i64 \{ unimplemented!\(\) \}/);

  // With keepExports = ['doubled']: doubled + spawn_helper are preserved intact, while deadStream is still pruned.
  const prunedKept = pruneFfiForSingleThreadedKeeping('Probe_')(mixedThreadedFfi)(threadedRuntimeModKeys)(['doubled']);
  assert.equal(prunedKept.pruned, true);
  assert.match(prunedKept.code, /fn spawn_helper\(n: i64\) -> i64/);
  assert.match(prunedKept.code, /std::thread::spawn\(move \|\| n \* 2\)/);
  assert.doesNotMatch(prunedKept.code, /Probe_doubled[^{]*\{ unimplemented!\(\) \}/);
  assert.doesNotMatch(prunedKept.code, /OnceLock<Rc</);
  assert.match(prunedKept.code, /pub fn Probe_pure/);

  const dir = mkdtempSync(join(tmpdir(), 'purust-prune-keep-'));
  try {
    writeFileSync(join(dir, 'lib.rs'), prunedKept.code, 'utf8');
    const comp = spawnSync('rustc', ['--crate-type=lib', '--edition=2021', '-A', 'warnings', join(dir, 'lib.rs'), '-o', join(dir, 'lib.rlib')], {
      encoding: 'utf8',
    });
    assert.equal(comp.status, 0, `rustc failed on kept threaded FFI:\n${comp.stderr}\n${prunedKept.code}`);
  } finally {
    rmSync(dir, { recursive: true, force: true });
  }
});
