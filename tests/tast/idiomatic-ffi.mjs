// End-to-end TAST verification of idiomatic Rust FFI (sync Rc/Arc + async Aff).
import assert from 'node:assert/strict';
import { spawnSync } from 'node:child_process';
import { cpSync, existsSync, globSync, mkdirSync, mkdtempSync, readFileSync, rmSync, writeFileSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { join, resolve } from 'node:path';
import { fileURLToPath } from 'node:url';

const root = fileURLToPath(new URL('../../', import.meta.url));
const fixture = fileURLToPath(new URL('fixtures/idiomatic-ffi/', import.meta.url));
const directory = mkdtempSync(join(process.env.PURUST_IDIOMATIC_FFI_KEEP ?? tmpdir(), 'purust-idiomatic-ffi-'));

function findPurs() {
  if (process.env.PURS) return process.env.PURS;
  const dist = resolve(root, '../../purescript/.stack-work/dist');
  const candidates = globSync('**/build/purs/purs', { cwd: dist });
  if (candidates.length === 1) return resolve(dist, candidates[0]);
  return 'purs';
}

function run(executable, args, cwd = directory, env = process.env) {
  const result = spawnSync(executable, args, {
    cwd,
    env: { ...env, CARGO_INCREMENTAL: '0' },
    encoding: 'utf8',
    timeout: 180_000,
    maxBuffer: 32 * 1024 * 1024,
  });
  assert.equal(result.signal, null, `${executable} killed by ${result.signal}`);
  assert.equal(result.status, 0, `${executable} ${args.join(' ')} failed:\n${result.stdout}\n${result.stderr}`);
  return result;
}

function selectClosure(purs, sources, entries) {
  const graph = JSON.parse(run(purs, ['graph', ...sources]).stdout);
  const selected = new Map();
  function visit(name) {
    if (name === 'Prim' || name.startsWith('Prim.') || selected.has(name)) return;
    assert.ok(graph[name], `missing module ${name}`);
    selected.set(name, resolve(directory, graph[name].path));
    graph[name].depends.forEach(visit);
  }
  for (const entry of entries) visit(entry);
  return [...selected.values()];
}

try {
  const input = join(directory, 'input');
  cpSync(fixture, input, { recursive: true });
  const purs = findPurs();
  const packages = JSON.parse(readFileSync(join(root, 'spago.lock'), 'utf8')).packages;
  const nativePkgs = new Set([
    'aff', 'arrays', 'avar', 'console', 'effect', 'enums', 'exceptions',
    'foldable-traversable', 'functions', 'integers', 'lazy', 'nullable',
    'numbers', 'partial', 'prelude', 'refs', 'st', 'strings', 'unfoldable', 'unsafe-coerce',
  ]);
  const pkgNames = new Set();
  function visitPkg(name) {
    if (pkgNames.has(name)) return;
    pkgNames.add(name);
    for (const dep of (packages[name]?.dependencies ?? [])) visitPkg(dep);
  }
  visitPkg('aff');
  visitPkg('console');
  visitPkg('nullable');
  visitPkg('strings');
  visitPkg('arrays');
  visitPkg('enums');
  const libRoots = [...pkgNames].flatMap(name => {
    const localNative = resolve(root, `../purust-${name}/src`);
    if (nativePkgs.has(name) && existsSync(localNative)) return [localNative];
    const regDir = packages[name]?.version
      ? join(root, `.spago/p/${name}-${packages[name].version}/src`)
      : null;
    if (regDir && existsSync(regDir)) return [regDir];
    return existsSync(localNative) ? [localNative] : [];
  });
  const libSources = libRoots.flatMap(dir => globSync('**/*.purs', { cwd: dir }).map(p => resolve(dir, p)));
  const allSources = [
    ...globSync('*.purs', { cwd: input }).map(p => join(input, p)),
    ...libSources,
  ];
  const bundle = join(root, 'bin/purust.js');

  // 1. Compile SyncMain + AsyncMain into fresh TAST
  const selected = selectClosure(purs, allSources, ['SyncMain', 'AsyncMain']);
  const tast = join(directory, 'tast');
  run(purs, ['compile', ...selected, '--codegen', 'corefn', '--output', tast]);

  // 2. Test SyncMain in BOTH normal (Rc) and threaded (Arc) modes, plus cargo test on IdiomaticSync
  for (const threaded of [false, true]) {
    const mode = threaded ? 'threaded' : 'normal';
    const out = join(directory, `sync-${mode}`);
    mkdirSync(out, { recursive: true });
    run(process.execPath, [
      '--stack-size=65536', bundle,
      '--source', tast, '--out', out, '--main', 'SyncMain',
      ...(threaded ? ['--threaded'] : []),
    ]);
    // Verify idiomatic wrapper & legacy preservation
    const idiomaticLib = readFileSync(join(out, 'Purs_IdiomaticSync/src/lib.rs'), 'utf8');
    assert.ok(idiomaticLib.includes('mod __purust_ffi'), `${mode}: IdiomaticSync must wrap in mod __purust_ffi`);
    assert.ok(!idiomaticLib.includes('#[purust_export'), `${mode}: #[purust_export] attribute must be stripped`);
    assert.ok(idiomaticLib.includes('pub use __purust_ffi::CounterHandle;'), `${mode}: Case A handle stays raw pub use`);
    assert.ok(idiomaticLib.includes('pub use __purust_ffi::BoxHandle;'), `${mode}: parameterized handle stays raw pub use`);
    assert.ok(idiomaticLib.includes('pub use __purust_ffi::CopyId;'), `${mode}: Case C CopyId negative control stays raw pub use`);
    if (threaded) {
      assert.ok(idiomaticLib.includes('pub struct MutCounter(pub(crate) std::sync::Mutex<__purust_ffi::MutCounter>);'), `${mode}: MutCounter must use std::sync::Mutex`);
      assert.ok(idiomaticLib.includes('pub struct Hasher(pub(crate) std::sync::Mutex<std::option::Option<__purust_ffi::Hasher>>);'), `${mode}: Hasher must use std::sync::Mutex<Option>`);
      assert.ok(idiomaticLib.includes('pub struct CloneCounter(pub(crate) std::sync::Mutex<__purust_ffi::CloneCounter>);'), `${mode}: CloneCounter must NOT use Option`);
      assert.ok(idiomaticLib.includes('pub struct OneShotToken(pub(crate) std::sync::Mutex<std::option::Option<__purust_ffi::OneShotToken>>);'), `${mode}: OneShotToken must use std::sync::Mutex<Option>`);
    } else {
      assert.ok(idiomaticLib.includes('pub struct MutCounter(pub(crate) std::cell::RefCell<__purust_ffi::MutCounter>);'), `${mode}: MutCounter must use RefCell`);
      assert.ok(idiomaticLib.includes('pub struct Hasher(pub(crate) std::cell::RefCell<std::option::Option<__purust_ffi::Hasher>>);'), `${mode}: Hasher must use RefCell<Option>`);
      assert.ok(idiomaticLib.includes('pub struct CloneCounter(pub(crate) std::cell::RefCell<__purust_ffi::CloneCounter>);'), `${mode}: CloneCounter must NOT use Option`);
      assert.ok(idiomaticLib.includes('pub struct OneShotToken(pub(crate) std::cell::RefCell<std::option::Option<__purust_ffi::OneShotToken>>);'), `${mode}: OneShotToken must use RefCell<Option>`);
    }
    const legacyLib = readFileSync(join(out, 'Purs_LegacyMod/src/lib.rs'), 'utf8');
    assert.ok(!legacyLib.includes('mod __purust_ffi'), `${mode}: LegacyMod must stay verbatim legacy`);

    // Verify native execution
    const res = run('cargo', ['run', '--offline', '--quiet'], out);
    assert.equal(res.stdout, 'IDIOMATIC_SYNC_OK\n', `${mode} sync output mismatch:\n${res.stdout}`);

    // Verify #[cfg(test)] inside idiomatic .rs runs cleanly with cargo test
    run('cargo', ['test', '--offline', '-p', 'Purs_IdiomaticSync', '--lib'], out);
    console.log(`idiomatic sync (${mode}): passed + cargo test passed`);
  }

  // 3. Test AsyncMain WITHOUT --threaded (verifies automatic --threaded detection on Effect.Aff / async FFI!)
  const asyncOut = join(directory, 'async-threaded');
  mkdirSync(asyncOut, { recursive: true });
  const asyncCompile = run(process.execPath, [
    '--stack-size=65536', bundle,
    '--source', tast, '--out', asyncOut, '--main', 'AsyncMain',
  ]);
  assert.match(asyncCompile.stderr, /auto-enabled --threaded/, 'AsyncMain must auto-enable --threaded without explicit flag');
  const asyncLib = readFileSync(join(asyncOut, 'Purs_IdiomaticAsync/src/lib.rs'), 'utf8');
  assert.ok(asyncLib.includes('pub struct AsyncClient(pub(crate) tokio::sync::Mutex<__purust_ffi::AsyncClient>);'), 'AsyncClient must use tokio::sync::Mutex');
  assert.ok(asyncLib.includes('pub struct Tx(pub(crate) tokio::sync::Mutex<std::option::Option<__purust_ffi::Tx>>);'), 'Tx must use tokio::sync::Mutex<Option>');
  assert.ok(asyncLib.includes('pub struct CommitOnlyTx(pub(crate) std::sync::Mutex<std::option::Option<__purust_ffi::CommitOnlyTx>>);'), 'CommitOnlyTx (async consume only) must use std::sync::Mutex<Option>');
  assert.ok(!asyncLib.includes('blocking_lock'), 'Generated sync bridges must never call blocking_lock()');
  const asyncRes = run('cargo', ['run', '--offline', '--quiet'], asyncOut);
  assert.equal(asyncRes.stdout, 'IDIOMATIC_ASYNC_OK\n', `async output mismatch:\n${asyncRes.stdout}`);
  console.log('idiomatic async (auto-detected threaded Aff + CancelToken + abort + microtask stream + tokio::Mutex handles + killFiber rollback): passed');

  // 4. End-to-end serde_json::Value & Option<serde_json::Value> runtime test (both Rc and Arc modes)
  const jsonInput = join(directory, 'json-input');
  mkdirSync(jsonInput, { recursive: true });
  writeFileSync(join(jsonInput, 'Cargo.toml'), '[dependencies]\nserde_json = "=1.0.150"\n');
  writeFileSync(join(jsonInput, 'JsonFfi.purs'), [
    'module JsonFfi where',
    'import Prelude',
    'import Data.Either (Either)',
    'import Data.Maybe (Maybe)',
    'foreign import data JsonForeign :: Type',
    'foreign import jsonNull :: JsonForeign',
    'foreign import jsonUndef :: JsonForeign',
    'foreign import isNull :: JsonForeign -> Boolean',
    'foreign import isUndef :: JsonForeign -> Boolean',
    'foreign import patchMissing :: JsonForeign -> JsonForeign',
    'foreign import parseJsonImpl :: (String -> Either String JsonForeign) -> (JsonForeign -> Either String JsonForeign) -> String -> Either String JsonForeign',
    'foreign import stringifyJson :: JsonForeign -> String',
    'foreign import maybeJsonEcho :: Maybe JsonForeign -> Maybe JsonForeign',
    'foreign import toForeign :: forall a. a -> JsonForeign',
  ].join('\n') + '\n');
  writeFileSync(join(jsonInput, 'JsonFfi.rs'), [
    'use serde_json::Value;',
    'pub const jsonNull: Value = Value::Null;',
    'pub fn jsonUndef() -> Option<Value> { None }',
    'pub fn isNull(value: &Option<Value>) -> bool { matches!(value, Some(Value::Null)) }',
    'pub fn isUndef(value: &Option<Value>) -> bool { value.is_none() }',
    'pub fn patchMissing(mut value: Option<Value>) -> Option<Value> {',
    '    if let Some(Value::Object(ref mut map)) = value {',
    '        if map.get("type").is_some_and(|t| t.is_string()) && !map.contains_key("value") {',
    '            map.insert("value".to_owned(), Value::Null);',
    '        }',
    '    }',
    '    value',
    '}',
    'pub fn parseJsonImpl<R>(left: impl Fn(&str) -> R, right: impl Fn(Value) -> R, input: &str) -> R {',
    '    match serde_json::from_str::<Value>(input) {',
    '        Ok(v) => right(v),',
    '        Err(e) => left(&format!("SyntaxError: {e}")),',
    '    }',
    '}',
    'pub fn stringifyJson(value: &Option<Value>) -> String {',
    '    match value { Some(v) => v.to_string(), None => "undefined".to_owned() }',
    '}',
    'pub fn maybeJsonEcho(value: Option<&Value>) -> Option<Value> { value.cloned() }',
    'pub fn toForeign<T>(x: T) -> T { x }',
  ].join('\n') + '\n');
  writeFileSync(join(jsonInput, 'JsonMain.purs'), [
    'module JsonMain where',
    'import Prelude',
    'import Data.Either (Either(..))',
    'import Data.Maybe (Maybe(..))',
    'import Effect (Effect)',
    'import Effect.Console (log)',
    'import JsonFfi as J',
    'check :: Boolean -> String -> Effect Unit',
    'check true _ = pure unit',
    'check false label = log ("FAIL:" <> label)',
    'main :: Effect Unit',
    'main = do',
    '  check (J.isNull J.jsonNull && not (J.isUndef J.jsonNull)) "jsonNull"',
    '  check (J.isUndef J.jsonUndef && not (J.isNull J.jsonUndef)) "jsonUndef"',
    '  check (not (J.isNull (J.toForeign 0)) && not (J.isNull (J.toForeign false)) && not (J.isNull (J.toForeign ""))) "primitives not null"',
    '  check (J.stringifyJson (J.patchMissing (J.toForeign { type: "None" })) == "{\\"type\\":\\"None\\",\\"value\\":null}") "patchMissing inserts null"',
    '  check (J.stringifyJson (J.patchMissing (J.toForeign { type: "Some", value: 7 })) == "{\\"type\\":\\"Some\\",\\"value\\":7}") "patchMissing keeps existing"',
    '  check (case J.parseJsonImpl Left Right "{\\"a\\":42,\\"b\\":[true,null,\\"hi\\"]}" of',
    '    Right v -> J.stringifyJson v == "{\\"a\\":42,\\"b\\":[true,null,\\"hi\\"]}"',
    '    Left _ -> false) "parseJsonImpl Right"',
    '  check (case J.parseJsonImpl Left Right "{" of',
    '    Left e -> e /= ""',
    '    Right _ -> false) "parseJsonImpl Left"',
    '  check (case J.maybeJsonEcho (Just (J.toForeign 9)) of',
    '    Just v -> J.stringifyJson v == "9"',
    '    Nothing -> false) "maybeJsonEcho Just"',
    '  check (case J.maybeJsonEcho Nothing of',
    '    Nothing -> true',
    '    Just _ -> false) "maybeJsonEcho Nothing"',
    '  log "IDIOMATIC_JSON_OK"',
  ].join('\n') + '\n');
  const jsonSources = selectClosure(purs, [
    join(jsonInput, 'JsonFfi.purs'),
    join(jsonInput, 'JsonMain.purs'),
    ...libSources,
  ], ['JsonMain']);
  const jsonTast = join(directory, 'json-tast');
  run(purs, ['compile', ...jsonSources, '--codegen', 'corefn', '--output', jsonTast]);
  for (const threaded of [false, true]) {
    const mode = threaded ? 'threaded' : 'normal';
    const jsonOut = join(directory, `json-${mode}`);
    mkdirSync(jsonOut, { recursive: true });
    run(process.execPath, [
      '--stack-size=65536', bundle,
      '--source', jsonTast, '--out', jsonOut, '--main', 'JsonMain',
      '--cargo-toml', join(jsonInput, 'Cargo.toml'),
      ...(threaded ? ['--threaded'] : []),
    ]);
    const jRes = run('cargo', ['run', '--offline', '--quiet'], jsonOut);
    assert.equal(jRes.stdout, 'IDIOMATIC_JSON_OK\n', `json ${mode} output mismatch:\n${jRes.stdout}`);
    console.log(`idiomatic serde_json (${mode}): passed`);
  }
} finally {
  if (process.env.PURUST_IDIOMATIC_FFI_KEEP) console.log(`Retained: ${directory}`);
  else rmSync(directory, { recursive: true, force: true });
}
