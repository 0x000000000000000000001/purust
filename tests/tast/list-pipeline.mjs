// Exercise fresh TAST -> PBO -> Rust output for the filtered-list pipeline
// fusion, with overflow checks enabled.
import assert from 'node:assert/strict';
import { mkdtempSync, readFileSync, readdirSync, rmSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { spawnSync } from 'node:child_process';
import { fileURLToPath } from 'node:url';

const root = fileURLToPath(new URL('../../', import.meta.url));
const fixture = fileURLToPath(new URL('fixtures/list-pipeline/', import.meta.url));
const prelude = fileURLToPath(new URL('../../../purust-prelude/src/', import.meta.url));
const directory = mkdtempSync(join(tmpdir(), 'purust-list-pipeline-'));
function run(command, args) {
  const result = spawnSync(command, args, { cwd: directory, encoding: 'utf8', maxBuffer: 32 * 1024 * 1024 });
  assert.equal(result.status, 0, `${command}: ${result.error ?? ''}\n${result.stdout}\n${result.stderr}`);
  return result.stdout;
}
try {
  const output = join(directory, 'output');
  run(process.env.PURS ?? 'purs', ['compile', join(prelude, '**/*.purs'),
    join(fixture, '*.purs'), '--codegen', 'corefn', '--output', output]);
  const tast = JSON.parse(readFileSync(join(output, 'ListPipeline/corefn.json'), 'utf8'));
  assert.ok(Array.isArray(tast.dataDecls), 'PURS must select the TAST fork');
  const rust = join(directory, 'rust');
  run(process.execPath, ['--stack-size=65536', join(root, 'bin/purust.js'),
    '--source', output, '--out', rust, '--main', 'ListPipelineConsumer']);
  const generated = readFileSync(join(rust, 'Purs_ListPipeline/src/lib.rs'), 'utf8');
  const bodies = new Map(generated.split(/^pub fn /m).slice(1).map(body =>
    [body.match(/^ListPipeline_(\w+)\(/)?.[1], body]));
  for (const name of ['sumEvens', 'sumEvensFrom', 'sumEvensSeeded', 'productEvens']) {
    assert.ok(bodies.has(name), name);
    assert.doesNotMatch(bodies.get(name), /crate::List::Cons/,
      `${name} must not materialize list nodes`);
    assert.doesNotMatch(bodies.get(name), /ListPipeline_foldl\(/,
      `${name} must not call the generic fold`);
  }
  assert.ok(bodies.has('filterRev'), 'filterRev');
  assert.doesNotMatch(bodies.get('filterRev'), /ListPipeline_reverseList\(/,
    'filterRev must not build and reverse an intermediate list');
  const filterRevBody = bodies.get('filterRev');
  const directConsSites = (filterRevBody.match(/Rc::new\(crate::List::Cons/g) || []).length;
  const reusedConsSites = (filterRevBody.match(/let _rebuilt = crate::List::Cons\([\s\S]*?Rc::new\(_rebuilt\)/g) || []).length;
  assert.equal(directConsSites + reusedConsSites, 1,
    'filterRev keeps a single construction site');
  assert.ok(bodies.has('mapDouble'), 'mapDouble');
  assert.match(bodies.get('mapDouble'), /List::Cons\([\s\S]*purs_local_\d+_rec_0_impl\(/,
    'non-tail self-calls must use the worker fn directly');
  assert.doesNotMatch(bodies.get('mapDouble'), /_impl\(purs_local_\d+_rec_0\.clone\(\)/,
    'direct self-calls do not capture and clone the recursive closure');
  for (const name of ['sumAll', 'diffEvens']) {
    assert.ok(bodies.has(name), name);
    assert.match(bodies.get(name), /ListPipeline_foldl(?:__ho)?\(/,
      `${name} keeps the generic fold (near miss)`);
  }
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
    '-L', `dependency=${directory}`, ...['purust_core', 'Purs_ListPipeline', 'Purs_ListPipelineConsumer']
      .flatMap(n => ['--extern', `${n}=${libraries.get(n)}`])]);
  assert.match(run(binary, []), /list pipeline checks passed/);
  console.log('List pipeline fusion: fused sum/product, captured bounds, near misses and runtime results checked.');
} finally {
  rmSync(directory, { recursive: true, force: true });
}
