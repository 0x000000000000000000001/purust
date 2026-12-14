// Fresh TAST, root Cargo.toml resolution, zero-config stdlib defaults,
// isolated negative controls (missing dep, legacy sidecar, malformed/reserved Cargo.toml),
// and relocated workspace execution.
import assert from 'node:assert/strict';
import { spawnSync } from 'node:child_process';
import { createHash } from 'node:crypto';
import { cpSync, existsSync, globSync, mkdirSync, mkdtempSync, readFileSync, renameSync, rmSync, writeFileSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { join, resolve } from 'node:path';
import { fileURLToPath } from 'node:url';

const root = fileURLToPath(new URL('../../', import.meta.url));
const fixture = fileURLToPath(new URL('fixtures/ffi-cargo/', import.meta.url));
const directory = mkdtempSync(join(process.env.PURUST_FFI_CARGO_KEEP_OUTPUT ?? tmpdir(), 'purust-ffi-cargo-'));
const commands = [], modes = [];
const hash = path => createHash('sha256').update(readFileSync(path)).digest('hex');
const originalInputs = [...globSync('*', { cwd: fixture }).map(p => join(fixture, p)), join(root, 'bin/purust.js')]
  .map(path => ({ path, sha256: hash(path) }));
function run(executable, args, cwd = directory, expected = 0) {
  const result = spawnSync(executable, args, { cwd, encoding: 'utf8', timeout: 120_000, maxBuffer: 16 * 1024 * 1024 });
  commands.push({ executable, args, cwd, status: result.status, signal: result.signal,
    error: result.error?.message, stdout: result.stdout, stderr: result.stderr });
  writeFileSync(join(directory, 'commands.json'), JSON.stringify(commands, null, 2) + '\n');
  assert.equal(result.signal, null);
  if (expected === 'nonzero') assert.ok(Number.isInteger(result.status) && result.status !== 0, result.stdout);
  else assert.equal(result.status, expected, `${executable}: ${result.stdout}\n${result.stderr}`);
  return result;
}
try {
  const input = join(directory, 'input'); cpSync(fixture, input, { recursive: true });
  const manifest = join(input, 'Cargo.toml'), declaration = readFileSync(manifest, 'utf8');
  const sources = [...globSync('*.purs', { cwd: input }).map(p => join(input, p)),
    ...['prelude', 'effect'].flatMap(name => globSync('**/*.purs', { cwd: resolve(root, `../purust-${name}/src`) })
      .map(p => resolve(root, `../purust-${name}/src`, p)))];
  const purs = process.env.PURS ?? 'purs';
  const graph = JSON.parse(run(purs, ['graph', ...sources]).stdout), selected = new Map();
  function visit(name) {
    if (name === 'Prim' || name.startsWith('Prim.') || selected.has(name)) return;
    assert.ok(graph[name], name); selected.set(name, resolve(directory, graph[name].path));
    graph[name].depends.forEach(visit);
  }
  visit('CargoDependency');
  const tast = join(directory, 'tast');
  run(purs, ['compile', ...selected.values(), '--codegen', 'corefn', '--output', tast]);
  const typed = JSON.parse(readFileSync(join(tast, 'CargoValue/corefn.json')));
  assert.ok(Array.isArray(typed.typeTable) && Array.isArray(typed.dataDecls));
  assert.deepEqual(typed.foreign, [], 'Exercise FFI dependencies even without foreign value declarations.');
  const compiler = join(directory, 'standalone compiler'); mkdirSync(compiler);
  const bundle = join(compiler, 'purust.mjs'); cpSync(join(root, 'bin/purust.js'), bundle);
  const generate = (out, threaded, extraArgs = [], expected = 0) => run(process.execPath, ['--stack-size=65536', bundle,
    '--source', tast, '--out', out, '--main', 'CargoDependency', ...(threaded ? ['--threaded'] : []), ...extraArgs], directory, expected);

  // 1. User Cargo.toml via --cargo-toml (overrides stdlib default and enables i128 feature)
  for (const threaded of [false, true]) {
    const mode = threaded ? 'threaded' : 'normal', original = join(directory, `generated-${mode}`);
    generate(original, threaded, ['--cargo-toml', manifest]);
    const relocated = join(directory, `relocated ${mode}`); renameSync(original, relocated);
    assert.equal(existsSync(original), false);
    const memberManifests = globSync('*/Cargo.toml', { cwd: relocated });
    assert.deepEqual(memberManifests.filter(p => /num-bigint-dig\s*=/.test(readFileSync(join(relocated, p), 'utf8'))),
      ['Purs_CargoValue/Cargo.toml'], 'Only the resolved type-only FFI crate may receive the workspace dependency.');
    assert.match(readFileSync(join(relocated, 'Purs_CargoValue/Cargo.toml'), 'utf8'), /num-bigint-dig\s*=\s*\{\s*workspace\s*=\s*true\s*\}/);
    const rootToml = readFileSync(join(relocated, 'Cargo.toml'), 'utf8');
    assert.match(rootToml, /\[workspace\.dependencies\]/);
    assert.match(rootToml, /num-bigint-dig\s*=\s*\{ version = "=0\.8\.6", default-features = false, features = \["i128"\] \}/);
    const metadata = JSON.parse(run('cargo', ['metadata', '--offline', '--format-version', '1'], relocated).stdout);
    const pkg = metadata.packages.find(p => p.name === 'num-bigint-dig');
    assert.equal(pkg.version, '0.8.6'); assert.match(pkg.source, /^registry\+/);
    const native = metadata.packages.find(p => p.name === 'Purs_CargoValue');
    const dependency = native.dependencies.find(d => d.name === 'num-bigint-dig');
    assert.equal(dependency.req, '=0.8.6'); assert.equal(dependency.uses_default_features, false);
    assert.deepEqual(dependency.features, ['i128']);
    assert.deepEqual(metadata.resolve.nodes.find(n => n.id === pkg.id).features, ['i128']);
    for (const path of ['Cargo.toml', ...memberManifests]) assert.ok(!readFileSync(join(relocated, path), 'utf8').includes(directory));
    assert.equal(run('cargo', ['run', '--offline', '--locked', '--quiet'], relocated).stdout, 'FFI_CARGO_OK\n');
    modes.push({ mode, relocated, lockSha256: hash(join(relocated, 'Cargo.lock')), checks: 'metadata, scoping, relocation, native execution' });
    console.log(`${mode}: ${selected.size} fresh TAST modules; relocated native execution passed`);
  }

  // 2. Zero-config stdlib mode: no Cargo.toml needed for built-in stdlib crate `num-bigint-dig`
  const stdlibOut = join(directory, 'stdlib-zero-config');
  generate(stdlibOut, false);
  assert.match(readFileSync(join(stdlibOut, 'Cargo.toml'), 'utf8'), /num-bigint-dig\s*=\s*\{ version = "0\.8\.6", default-features = false \}/);
  assert.equal(run('cargo', ['run', '--offline', '--quiet'], stdlibOut).stdout, 'FFI_CARGO_OK\n');

  // 3. Negative control: undeclared third-party crate fails at compile time before writing Cargo.toml
  const cargoValueRs = join(input, 'CargoValue.rs');
  const origCargoValueRs = readFileSync(cargoValueRs, 'utf8');
  writeFileSync(cargoValueRs, 'use undeclared_demo_crate::Thing;\npub use num_bigint_dig::BigInt as Native;\n');
  const missingOut = join(directory, 'missing-dependency');
  assert.match(generate(missingOut, false, [], 'nonzero').stderr, /Missing Cargo dependency `undeclared_demo_crate`/);
  assert.equal(existsSync(join(missingOut, 'Cargo.toml')), false);
  writeFileSync(cargoValueRs, origCargoValueRs);

  // 4. Negative control: removed legacy `.rs.cargo.json` sidecar fails fast with migration message
  const legacySidecar = `${cargoValueRs}.cargo.json`;
  writeFileSync(legacySidecar, '{"schema":1,"dependencies":{}}');
  const legacyOut = join(directory, 'legacy-sidecar');
  assert.match(generate(legacyOut, false, [], 'nonzero').stderr, /Legacy FFI Cargo manifest is no longer supported/);
  assert.equal(existsSync(join(legacyOut, 'Cargo.toml')), false);
  rmSync(legacySidecar);

  // 5. Negative controls: malformed Cargo.toml, reserved crate name, missing --cargo-toml path
  for (const [name, value, pattern] of [
    ['malformed', '[dependencies]\nfoo = { version = "1.0"\n', /unclosed/i],
    ['reserved', '[dependencies]\npurust_core = "1.0"\n', /Reserved purust workspace dependency/],
  ]) {
    writeFileSync(manifest, value);
    const out = join(directory, `invalid-${name}`);
    assert.match(generate(out, false, ['--cargo-toml', manifest], 'nonzero').stderr, pattern);
    assert.equal(existsSync(join(out, 'Cargo.toml')), false);
  }
  const missingFlagOut = join(directory, 'missing-flag');
  assert.match(generate(missingFlagOut, false, ['--cargo-toml', join(directory, 'no-such.toml')], 'nonzero').stderr, /Cargo manifest not found/);
  assert.equal(existsSync(join(missingFlagOut, 'Cargo.toml')), false);

  writeFileSync(manifest, declaration);
  for (const file of originalInputs) assert.equal(hash(file.path), file.sha256);
  writeFileSync(join(directory, 'report.json'), JSON.stringify({ complete: true, freshModules: selected.size, modes,
    originalInputs, negativeControls: ['missing dep compile-time error', 'legacy .rs.cargo.json rejection', 'malformed TOML', 'reserved name', 'missing --cargo-toml'] }, null, 2) + '\n');
} finally {
  if (process.env.PURUST_FFI_CARGO_KEEP_OUTPUT) console.log(`Retained diagnostic: ${directory}`);
  else rmSync(directory, { recursive: true, force: true });
}
