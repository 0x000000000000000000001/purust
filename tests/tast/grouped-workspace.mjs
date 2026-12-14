// End-to-end TAST verification of DAG-grouped Cargo workspaces (Rc, Arc, auto-threaded Aff,
// idiomatic + legacy FFI, and incremental group-map reuse).
import assert from 'node:assert/strict';
import { spawnSync } from 'node:child_process';
import { cpSync, existsSync, globSync, mkdirSync, mkdtempSync, readdirSync, readFileSync, rmSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { join, resolve } from 'node:path';
import { fileURLToPath } from 'node:url';

const root = fileURLToPath(new URL('../../', import.meta.url));
const fixture = fileURLToPath(new URL('fixtures/idiomatic-ffi/', import.meta.url));
const directory = mkdtempSync(join(process.env.PURUST_GROUPED_WS_KEEP ?? tmpdir(), 'purust-grouped-ws-'));

function findPurs() {
  if (process.env.PURS) return process.env.PURS;
  const dist = resolve(root, '../../purescript/.stack-work/dist');
  const candidates = globSync('**/build/purs/purs', { cwd: dist });
  if (candidates.length === 1) return resolve(dist, candidates[0]);
  return 'purs';
}

function run(executable, args, cwd = directory, extraEnv = {}) {
  const result = spawnSync(executable, args, {
    cwd,
    env: { ...process.env, CARGO_INCREMENTAL: '0', ...extraEnv },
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
  for (const p of ['aff', 'console', 'nullable', 'strings', 'arrays', 'enums']) visitPkg(p);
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

  const selected = selectClosure(purs, allSources, ['SyncMain', 'AsyncMain']);
  const tast = join(directory, 'tast');
  run(purs, ['compile', ...selected, '--codegen', 'corefn', '--output', tast]);

  // 1. SyncMain in Rc and Arc with forced crate grouping (PURUST_GROUP_THRESHOLD=2)
  for (const threaded of [false, true]) {
    const mode = threaded ? 'threaded' : 'normal';
    const out = join(directory, `sync-${mode}`);
    mkdirSync(out, { recursive: true });
    run(
      process.execPath,
      ['--stack-size=65536', bundle, '--source', tast, '--out', out, '--main', 'SyncMain', ...(threaded ? ['--threaded'] : [])],
      directory,
      { PURUST_GROUP_THRESHOLD: '2' },
    );
    const dirs = readdirSync(out);
    const groups = dirs.filter(d => d.startsWith('purs_g'));
    assert.ok(groups.length >= 1, `${mode}: expected grouped purs_g* crates, found ${dirs.join(', ')}`);
    assert.ok(existsSync(join(out, 'Purs_SyncMain/src/lib.rs')), `${mode}: entry crate Purs_SyncMain must stay solo`);
    assert.ok(existsSync(join(out, '.purust-groups.tsv')), `${mode}: .purust-groups.tsv must be persisted`);
    const savedBefore = readFileSync(join(out, '.purust-groups.tsv'), 'utf8');

    const res = run('cargo', ['run', '--offline', '--quiet'], out);
    assert.equal(res.stdout, 'IDIOMATIC_SYNC_OK\n', `${mode} grouped sync output mismatch:\n${res.stdout}`);

    // Re-emitting into the same outDir must reuse .purust-groups.tsv identically
    run(
      process.execPath,
      ['--stack-size=65536', bundle, '--source', tast, '--out', out, '--main', 'SyncMain', ...(threaded ? ['--threaded'] : [])],
      directory,
      { PURUST_GROUP_THRESHOLD: '2' },
    );
    assert.equal(readFileSync(join(out, '.purust-groups.tsv'), 'utf8'), savedBefore, `${mode}: group plan must stay stable`);
    console.log(`grouped workspace sync (${mode}, ${groups.length} groups): passed`);
  }

  // 2. AsyncMain (Effect.Aff + auto-detected --threaded) in grouped mode
  const asyncOut = join(directory, 'async-grouped');
  mkdirSync(asyncOut, { recursive: true });
  const asyncCompile = run(
    process.execPath,
    ['--stack-size=65536', bundle, '--source', tast, '--out', asyncOut, '--main', 'AsyncMain'],
    directory,
    { PURUST_GROUP_THRESHOLD: '2' },
  );
  assert.match(asyncCompile.stderr, /auto-enabled --threaded/, 'grouped AsyncMain must auto-enable --threaded');
  const mainRs = readFileSync(join(asyncOut, 'src/main.rs'), 'utf8');
  assert.match(mainRs, /purs_g\d+::Purs_Effect_Aff::purust_aff_run_main/, 'grouped main.rs must qualify Effect_Aff through its group crate');
  const asyncRes = run('cargo', ['run', '--offline', '--quiet'], asyncOut);
  assert.equal(asyncRes.stdout, 'IDIOMATIC_ASYNC_OK\n', `grouped async output mismatch:\n${asyncRes.stdout}`);
  console.log('grouped workspace async (auto-threaded Aff + grouped main.rs): passed');
} finally {
  if (process.env.PURUST_GROUPED_WS_KEEP) console.log(`Retained: ${directory}`);
  else rmSync(directory, { recursive: true, force: true });
}
