// Full-stack TAST -> JS vs Purust parity test across Rc & Arc (--threaded), Release & --dev:
// - Data.Map boundary sizes (0, 1, 7, 8, 50) across Int, short/long/Unicode String, (Int, Int), ADT
// - Adaptive __PurustRoStrHashMap lazy (5 lookups) and materialized (45 lookups) lookup regimes
// - Direct mutual LetRec (escaping closure + partial application), CAF, nested LetRec borrowed capture
// - IEEE-754 edge cases (NaN, -0.0 vs +0.0, +/-Infinity)
// - Non-blocking Node.FS.Aff (mkdir', writeTextFile, rename, readTextFile, unlink, rmdir) +
//   Aff AVar / joinFiber fan-out concurrency in --threaded Release and --dev modes
import assert from 'node:assert/strict';
import { existsSync, globSync, mkdirSync, mkdtempSync, readFileSync, rmSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { join, resolve } from 'node:path';
import { spawnSync } from 'node:child_process';
import { fileURLToPath } from 'node:url';

const root = fileURLToPath(new URL('../../', import.meta.url));
const fixture = join(root, 'tests/tast/fixtures/compiler-runtime-parity');
const packages = JSON.parse(readFileSync(join(root, 'spago.lock'), 'utf8')).packages;
const nativePkgs = new Set([
  'aff', 'arrays', 'avar', 'console', 'effect', 'enums', 'exceptions',
  'foldable-traversable', 'foreign-object', 'functions', 'integers', 'lazy',
  'node-buffer', 'node-fs', 'node-process', 'nullable', 'numbers',
  'ordered-collections', 'partial', 'prelude', 'record', 'refs', 'st',
  'strings', 'unfoldable', 'unsafe-coerce',
]);

function findPurs() {
  if (process.env.PURS) return process.env.PURS;
  const dist = resolve(root, '../../purescript/.stack-work/dist');
  const candidates = globSync('**/build/purs/purs', { cwd: dist });
  if (candidates.length === 1) return resolve(dist, candidates[0]);
  return 'purs';
}

const needed = new Set();
function visit(name) {
  if (needed.has(name) || !packages[name]) return;
  needed.add(name);
  for (const dep of packages[name].dependencies) visit(dep);
}
for (const pkg of ['ordered-collections', 'arrays', 'strings', 'numbers', 'integers', 'console', 'aff', 'avar', 'node-fs', 'node-process']) {
  visit(pkg);
}

const roots = [...needed].flatMap(name => {
  const localNative = resolve(root, `../purust-${name}/src`);
  if (existsSync(localNative)) return [localNative];
  const reg = join(root, `.spago/p/${name}-${packages[name].version}/src`);
  return existsSync(reg) ? [reg] : [];
});

const directory = mkdtempSync(join(tmpdir(), 'purust-compiler-parity-'));

function run(command, args, cwd = directory, env = process.env) {
  const result = spawnSync(command, args, {
    cwd,
    env: { ...env, CARGO_INCREMENTAL: '0', CARGO_NET_OFFLINE: 'true' },
    encoding: 'utf8',
    timeout: 240_000,
    maxBuffer: 32 * 1024 * 1024,
  });
  assert.equal(result.signal, null, `${command} killed by ${result.signal}`);
  assert.equal(result.status, 0, `${command} ${args.join(' ')} failed:\n${result.stdout}\n${result.stderr}`);
  return result.stdout;
}

function selectClosure(purs, sources, entries) {
  const graph = JSON.parse(run(purs, ['graph', ...sources]));
  const selected = new Map();
  function visitMod(name) {
    if (name === 'Prim' || name.startsWith('Prim.') || selected.has(name)) return;
    assert.ok(graph[name], `missing module ${name}`);
    selected.set(name, resolve(directory, graph[name].path));
    graph[name].depends.forEach(visitMod);
  }
  for (const entry of entries) visitMod(entry);
  return [...selected.values()];
}

try {
  const purs = findPurs();
  const allSources = [
    ...globSync('*.purs', { cwd: fixture }).map(p => join(fixture, p)),
    ...roots.flatMap(dir => globSync('**/*.purs', { cwd: dir }).map(p => resolve(dir, p))),
  ];
  const selected = selectClosure(purs, allSources, ['CompilerRuntimeParity', 'AsyncConcurrencyParity']);
  const output = join(directory, 'output');
  run(purs, ['compile', ...selected, '--codegen', 'js,corefn', '--output', output]);

  // 1. Run JS oracle for CompilerRuntimeParity
  const jsStdout = run(process.execPath, [
    '--input-type=module',
    '-e',
    `import { main } from ${JSON.stringify(join(output, 'CompilerRuntimeParity/index.js'))}; main();`,
  ]);
  assert.ok(jsStdout.includes('map50='), `unexpected JS oracle stdout:\n${jsStdout}`);

  // 2. Verify CompilerRuntimeParity in Rc Release, Rc --dev, Arc (--threaded) Release, and Arc --dev
  const bundle = join(root, 'bin/purust.js');
  for (const [label, extraFlags, cargoProfile] of [
    ['rc-release', [], ['--release']],
    ['rc-dev', ['--dev'], []],
    ['arc-release', ['--threaded'], ['--release']],
    ['arc-dev', ['--threaded', '--dev'], []],
  ]) {
    const rustDir = join(directory, `sync-${label}`);
    const targetDir = join(directory, `target-sync-${label}`);
    run(process.execPath, [
      '--stack-size=65536',
      bundle,
      '--source', output,
      '--out', rustDir,
      '--main', 'CompilerRuntimeParity',
      ...extraFlags,
    ]);
    run('cargo', ['build', ...cargoProfile, '--target-dir', targetDir, '--bin', 'purust_output'], rustDir);
    const bin = join(targetDir, cargoProfile.includes('--release') ? 'release/purust_output' : 'debug/purust_output');
    const rustStdout = run(bin, []);
    assert.equal(rustStdout, jsStdout, `JS vs Rust mismatch in ${label}`);
  }

  // 3. Verify AsyncConcurrencyParity (Node.FS.Aff + Aff AVar/joinFiber fan-out) in Release & --dev
  const asyncTmpJs = join(directory, 'async-js');
  mkdirSync(asyncTmpJs, { recursive: true });
  const jsAsyncOut = run(
    process.execPath,
    ['--input-type=module', '-e', `import { main } from ${JSON.stringify(join(output, 'AsyncConcurrencyParity/index.js'))}; main();`],
    directory,
    { ...process.env, PURUST_PARITY_TMPDIR: asyncTmpJs },
  );
  assert.equal(jsAsyncOut, 'async=hello-parity:116\n');

  for (const [label, extraFlags, cargoProfile] of [
    ['async-release', [], ['--release']],
    ['async-dev', ['--dev'], []],
  ]) {
    const rustDir = join(directory, label);
    const targetDir = join(directory, `target-${label}`);
    const workTmp = join(directory, `tmp-${label}`);
    mkdirSync(workTmp, { recursive: true });
    run(process.execPath, [
      '--stack-size=65536',
      bundle,
      '--source', output,
      '--out', rustDir,
      '--main', 'AsyncConcurrencyParity',
      ...extraFlags,
    ]);
    run('cargo', ['build', ...cargoProfile, '--target-dir', targetDir, '--bin', 'purust_output'], rustDir);
    const bin = join(targetDir, cargoProfile.includes('--release') ? 'release/purust_output' : 'debug/purust_output');
    const rustAsyncOut = run(bin, [], directory, { ...process.env, PURUST_PARITY_TMPDIR: workTmp });
    assert.equal(rustAsyncOut, jsAsyncOut, `JS vs Rust async mismatch in ${label}`);
  }

  console.log('Compiler/runtime parity (Map boundaries, RoStrHashMap, mutual LetRec, IEEE-754, Node.FS.Aff + Aff fan-out) passed in Rc/Arc and Release/--dev.');
} finally {
  rmSync(directory, { recursive: true, force: true });
}
