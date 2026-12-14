// End-to-end TAST regression tests across Int, Number, String, Boolean, Record, ADT, and newtype:
// - CAF leading-Let memoization (extractAbsParams + ModuleValues.memoizedBody OnceCell)
// - AdtMonomorph row-field permutation canonicalization
// - Nested record update _base hygiene
// - Uncurried Fn2 captured inside nested recursive let + returned closure
// - Array.foldl over records with unboxed record state updates
import assert from 'node:assert/strict';
import { existsSync, globSync, mkdtempSync, readFileSync, readdirSync, rmSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { join, resolve } from 'node:path';
import { spawnSync } from 'node:child_process';
import { fileURLToPath } from 'node:url';

const root = fileURLToPath(new URL('../../', import.meta.url));
const fixture = fileURLToPath(new URL('fixtures/caf-monomorph-records/', import.meta.url));
const directory = mkdtempSync(join(tmpdir(), 'purust-caf-monomorph-records-'));

function run(command, args) {
  const result = spawnSync(command, args, { cwd: directory, encoding: 'utf8', maxBuffer: 32 * 1024 * 1024 });
  assert.equal(result.status, 0, `${command} ${args.join(' ')} failed: ${result.error ?? ''}\n${result.stdout}\n${result.stderr}`);
  return result.stdout;
}

function selectClosure(purs, sources, entry) {
  const graph = JSON.parse(run(purs, ['graph', ...sources]));
  const selected = new Map();
  function visit(name) {
    if (name === 'Prim' || name.startsWith('Prim.') || selected.has(name)) return;
    assert.ok(graph[name], `missing module ${name}`);
    selected.set(name, resolve(directory, graph[name].path));
    graph[name].depends.forEach(visit);
  }
  visit(entry);
  return [...selected.values()];
}

function findPurs() {
  if (process.env.PURS) return process.env.PURS;
  const dist = resolve(root, '../../purescript/.stack-work/dist');
  const candidates = globSync('**/build/purs/purs', { cwd: dist });
  if (candidates.length === 1) return resolve(dist, candidates[0]);
  return 'purs';
}

try {
  const purs = findPurs();
  const packages = JSON.parse(readFileSync(join(root, 'spago.lock'), 'utf8')).packages;
  const nativePkgs = new Set([
    'arrays', 'control', 'enums', 'foldable-traversable', 'functions', 'integers',
    'maybe', 'newtype', 'partial', 'prelude', 'st', 'tuples', 'unfoldable', 'unsafe-coerce',
  ]);
  const pkgNames = new Set();
  function visitPkg(name) {
    if (pkgNames.has(name)) return;
    pkgNames.add(name);
    for (const dep of (packages[name]?.dependencies ?? [])) visitPkg(dep);
  }
  visitPkg('prelude');
  visitPkg('arrays');
  visitPkg('functions');
  const libRoots = [...pkgNames].flatMap(name => {
    const localNative = resolve(root, `../purust-${name}/src`);
    if (nativePkgs.has(name) && existsSync(localNative)) return [localNative];
    const pkg = packages[name];
    const spagoDir = pkg?.version ? join(root, '.spago/p', `${name}-${pkg.version}`, 'src') : null;
    if (spagoDir && existsSync(spagoDir)) return [spagoDir];
    return existsSync(localNative) ? [localNative] : [];
  });
  const libSources = libRoots.flatMap(dir => globSync('**/*.purs', { cwd: dir }).map(p => resolve(dir, p)));
  const allSources = selectClosure(purs, [...libSources, join(fixture, 'CafMonomorphRecords.purs')], 'CafMonomorphRecords');
  const output = join(directory, 'output');
  run(purs, ['compile', ...allSources, '--codegen', 'corefn', '--output', output]);
  const purustJs = process.env.PURUST_JS ?? join(root, 'bin/purust.js');
  const rust = join(directory, 'rust');
  run(process.execPath, ['--stack-size=65536', purustJs,
    '--source', output, '--out', rust, '--main', 'CafMonomorphRecords']);

  const generated = readFileSync(join(rust, 'Purs_CafMonomorphRecords/src/lib.rs'), 'utf8');
  assert.match(generated, /__purust_caf_fn[\s\S]*module_values::Cell/,
    'Leading-Let CAF must emit module_values::Cell memoization');

  const libraries = new Map();
  function library(name, source, dependencies) {
    const path = join(directory, `lib${name}.rlib`);
    run('rustc', ['--edition=2021', '--crate-type=rlib', '--crate-name', name, source,
      '-C', 'opt-level=1', '-C', 'overflow-checks=yes', '-o', path, '-L', `dependency=${directory}`,
      ...dependencies.flatMap(n => ['--extern', `${n}=${libraries.get(n)}`])]);
    libraries.set(name, path);
  }
  library('perceus_ptr', join(root, 'runtime/perceus_ptr/src/lib.rs'), []);
  const pending = new Map(readdirSync(rust).filter(n => n === 'purust_core' || n.startsWith('Purs_')).map(name => {
    const manifest = readFileSync(join(rust, name, 'Cargo.toml'), 'utf8').split('[dependencies]')[1] ?? '';
    return [name, [...manifest.matchAll(/^(\w+) = \{ path = /gm)].map(m => m[1])];
  }));
  while (pending.size) {
    const ready = [...pending].find(([, deps]) => deps.every(n => libraries.has(n)));
    assert.ok(ready, `Unresolved dependencies: ${[...pending.keys()]}`);
    const [name, deps] = ready;
    library(name, join(rust, name, 'src/lib.rs'), deps);
    pending.delete(name);
  }
  const binary = join(directory, 'checks');
  run('rustc', ['--edition=2021', '-C', 'opt-level=1', '-C', 'overflow-checks=yes', join(fixture, 'checks.rs'), '-o', binary,
    '-L', `dependency=${directory}`, ...['perceus_ptr', 'purust_core', 'Purs_CafMonomorphRecords']
      .flatMap(n => ['--extern', `${n}=${libraries.get(n)}`])]);
  process.stdout.write(run(binary, []));
} finally {
  rmSync(directory, { recursive: true, force: true });
}
