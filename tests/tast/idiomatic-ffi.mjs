// End-to-end TAST verification of idiomatic Rust FFI (sync Rc/Arc + async Aff).
import assert from 'node:assert/strict';
import { spawnSync } from 'node:child_process';
import { cpSync, existsSync, globSync, mkdirSync, mkdtempSync, readFileSync, rmSync } from 'node:fs';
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
    assert.ok(idiomaticLib.includes('pub use __purust_ffi::CounterHandle;'), `${mode}: handle re-export`);
    assert.ok(idiomaticLib.includes('pub use __purust_ffi::BoxHandle;'), `${mode}: parameterized handle re-export`);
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
  const asyncRes = run('cargo', ['run', '--offline', '--quiet'], asyncOut);
  assert.equal(asyncRes.stdout, 'IDIOMATIC_ASYNC_OK\n', `async output mismatch:\n${asyncRes.stdout}`);
  console.log('idiomatic async (auto-detected threaded Aff + CancelToken + abort + microtask stream): passed');
} finally {
  if (process.env.PURUST_IDIOMATIC_FFI_KEEP) console.log(`Retained: ${directory}`);
  else rmSync(directory, { recursive: true, force: true });
}
