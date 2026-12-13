// Full-stack TAST -> PBO -> Purust -> rustc (-C overflow-checks=yes) multi-type
// regression tests in both Rc and threaded Arc modes covering:
// - EmitConstTraverse across Int, Boolean, Number (IEEE-754 non-associativity, -0.0, NaN, +/-Inf), String, Record
// - EmitTraverseCow (unique in-place, shared/aliased preservation, early Nothing, Int/Number array fallbacks)
// - ChurchElimOpt Pass 1 + ChurchDispatchEmit (multi-capture dynamic dispatch, re-entrancy, multi-call)
// - ProductLoopScalarization + dead boxed-ADT unboxing + nested Perceus owned-field reuse + OnceCell constant ctors
// - Tuple partial-move (unique vs aliased), UnboxedMaybe let-unboxing, PrimOp2 mod-zero borrow, Effect thunk sinking
import assert from 'node:assert/strict';
import { existsSync, mkdtempSync, readFileSync, rmSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { join, resolve } from 'node:path';
import { spawnSync } from 'node:child_process';
import { fileURLToPath } from 'node:url';

const root = fileURLToPath(new URL('../../', import.meta.url));
const fixture = join(root, 'tests/tast/fixtures/traverse-church-perceus-opt');
const packages = JSON.parse(readFileSync(join(root, 'spago.lock'), 'utf8')).packages;
const native = new Set([
  'prelude', 'st', 'unsafe-coerce', 'effect', 'refs', 'partial', 'console',
  'foreign-object', 'arrays', 'foldable-traversable', 'functions', 'unfoldable',
  'strings', 'integers', 'numbers', 'enums', 'ordered-collections', 'exceptions',
  'lazy', 'record',
]);

const needed = new Set();
function visit(name) {
  if (needed.has(name)) return;
  if (!packages[name]) return;
  needed.add(name);
  for (const dep of packages[name].dependencies) visit(dep);
}
for (const pkg of ['arrays', 'foldable-traversable', 'console', 'either', 'tuples', 'maybe', 'integers', 'numbers', 'refs']) {
  visit(pkg);
}

const roots = [...needed].map(name =>
  native.has(name) && existsSync(resolve(root, `../purust-${name}/src`))
    ? resolve(root, `../purust-${name}/src`)
    : join(root, `.spago/p/${name}-${packages[name].version}/src`),
);
roots.forEach(p => assert.ok(existsSync(p), `Missing package root: ${p}`));

const directory = mkdtempSync(join(tmpdir(), 'purust-traverse-church-perceus-'));
function run(command, args, cwd = directory) {
  const result = spawnSync(command, args, { cwd, encoding: 'utf8', timeout: 180_000, maxBuffer: 32 * 1024 * 1024 });
  assert.equal(result.status, 0, `${command} ${args.join(' ')}:\n${result.error ?? ''}\n${result.stdout}\n${result.stderr}`);
  return result.stdout;
}

try {
  const output = join(directory, 'output');
  const globs = roots.map(r => join(r, '**/*.purs'));
  run(process.env.PURS ?? 'purs', ['compile', ...globs, join(fixture, '*.purs'), '--codegen', 'corefn', '--output', output]);
  const tast = JSON.parse(readFileSync(join(output, 'TraverseChurchPerceusOpt/corefn.json'), 'utf8'));
  assert.ok(Array.isArray(tast.dataDecls), 'PURS must select the TAST fork');

  // Independent JS oracle checks:
  // 1. const:
  //    intSum = 60, allTrue = true, hasFalse = false
  //    numNonAssoc: PureScript Array traverse uses balanced tree:
  //      length 3 -> apply (apply (pure ...) (ConstApp 1e16)) (ConstApp (-1e16)) <> ConstApp 1.0 = (1e16 + -1e16) + 1.0 = 1.0
  //    negZero: -0.0 + -0.0 = -0.0 -> neg0; nan=true; posInf=true; negInf=true; strCat="aéz"; rm="60:aéz"
  // 2. cow:
  //    mkItems 4 vals = [3, 6, 9, 12] sum = 30
  //    u2 (+2 each) = 38; orig = 30; sharedUpdated (+1 each) = 34
  //    mkItems 5 vals = [3, 6, 9, 12, 15] sum = 45; failOnDiv5 fails at 15 -> -1, origFail untouched = 45
  //    intArrRes = 20, intArrFail = 0, numArrRes = "z:true" (-0.0 + 0.0 == +0.0 per IEEE-754)
  // 3. church:
  //    fused: i=0 -> 2*1=2, i=1 -> 2*(1+2)=6, i=2 -> 2*3=6, i=3 -> 2*(3+2)=10 -> fusedSum=24
  //    table with scale=3, fallback=evInt 7 (inner.acc=7, inner.log="RI"):
  //      evInt 5 -> 15, "I"
  //      evNum NaN -> -27, "N"
  //      evNum -0.0 -> -3, "N"
  //      evStr "hi" -> 3, "hi"
  //      evRec {a:4, b:"ok"} -> 4*3 + 7 = 19, "okRI"
  //      evPair (10,20) -> 90, "P"
  //      evMaybe (Just 13) -> 39, "J"
  //      evMaybe Nothing -> 0, "Z"
  //      total = 15 - 27 - 3 + 3 + 19 + 90 + 39 + 0 = 136
  //      log = "I;N;N;hi;okRI;P;J;Z;"
  //    doubleEv: let _ = onInt 1 in onInt 2 -> 2 * 10 = 20
  // 4. perceus:
  //    runLoop 0 6: step=6, accNum=1.5, flag=false, text="aaa"
  //    adj on i=0,2,4 -> 1+3+5 = 9; tag = 1+9 = 10; choice = 10 + 6*3 = 28 -> 1028
  //    st0 untouched -> 1*100 + 10 = 110
  //    constJustCtor: c1=13, c2=10 (uncorrupted!), c3=13
  //    tuple: resUnique=21, resShared=27, origShared=9
  // 5. eff:
  //    runBranch false -> a=0, v1=0; runBranch true -> b=1, v2=10
  const expectedStdout = [
    'const=60,true,false,1.0,neg0,true,true,true,aéz,60:aéz',
    'cow=38,30,34,-1,45,45,20,0,z:true',
    'church=24,136,I;N;N;hi;okRI;P;J;Z;,20',
    'perceus=6,1.5,false,aaa,1028,110,13,10,13,21,27,9',
    'eff=0,0,1,10',
  ].join('\n') + '\n';

  for (const [mode, extraFlags] of [['normal', []], ['threaded', ['--threaded']]]) {
    const rustDir = join(directory, `rust-${mode}`);
    run(process.execPath, [
      '--stack-size=65536',
      join(root, 'bin/purust.js'),
      '--source', output,
      '--out', rustDir,
      '--main', 'TraverseChurchPerceusOpt',
      ...extraFlags,
    ]);

    const genCode = readFileSync(join(rustDir, 'Purs_TraverseChurchPerceusOpt/src/lib.rs'), 'utf8');
    // Structural checks confirming general passes fired:
    assert.match(genCode, /__cow_trav_res/, `${mode}: must emit pure-preflight COW traverse`);
    assert.match(genCode, /church_dispatch/, `${mode}: must emit tag-defunctionalized church_dispatch for dynamic Church eliminator`);
    assert.match(genCode, /__PURUST_CONST_CTOR/, `${mode}: must cache closed constant constructor in OnceCell`);
    assert.match(genCode, /__purust_take/, `${mode}: must emit Perceus owned-field reuse via __purust_take`);

    const targetDir = join(directory, `target-${mode}`);
    run('cargo', ['build', '--target-dir', targetDir, '--bin', 'purust_output'], rustDir);
    const actualStdout = run(join(targetDir, 'debug/purust_output'), []);
    assert.equal(actualStdout, expectedStdout, `${mode} runtime output mismatch`);
  }
  console.log('Traverse, Church, Perceus, and Effect multi-type optimizations passed in Rc and Arc.');
} finally {
  rmSync(directory, { recursive: true, force: true });
}
