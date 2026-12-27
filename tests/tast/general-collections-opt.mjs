// Full-stack TAST -> PBO -> Purust -> rustc (-C overflow-checks=yes) regression
// tests in both Rc and threaded Arc modes covering:
// - Two-mode __PurustIntSet (dense, negative, wide-span sparse fallback)
// - Two-list functional queue runtime correctness
// - FlatStrIntBorrowedHashMap, FlatTupleBorrowedIntHashMap + LinearTupleIntStrMapBorrowedInt
// - FlatForeignObject (overwrite + JS array-index key order)
// - Endo list builder deforestation + RevAccListBuilder deforestation + __PurustLinearIntMap
// - StackListParam + ListFoldl borrowed &Value + SCU.charAt ASCII/UTF-16 fallback.
import assert from 'node:assert/strict';
import { existsSync, mkdtempSync, readFileSync, readdirSync, rmSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { join, resolve } from 'node:path';
import { spawnSync } from 'node:child_process';
import { fileURLToPath } from 'node:url';

const root = fileURLToPath(new URL('../../', import.meta.url));
const fixture = join(root, 'tests/tast/fixtures/general-collections-opt');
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
for (const pkg of ['ordered-collections', 'lists', 'foreign-object', 'strings', 'arrays', 'console', 'either', 'tuples', 'maybe']) {
  visit(pkg);
}

const roots = [...needed].map(name =>
  native.has(name) && existsSync(resolve(root, `../purust-${name}/src`))
    ? resolve(root, `../purust-${name}/src`)
    : join(root, `.spago/p/${name}-${packages[name].version}/src`),
);
roots.forEach(p => assert.ok(existsSync(p), `Missing package root: ${p}`));

const directory = mkdtempSync(join(tmpdir(), 'purust-gen-collections-'));
function run(command, args, cwd = directory) {
  const result = spawnSync(command, args, { cwd, encoding: 'utf8', timeout: 180_000, maxBuffer: 32 * 1024 * 1024 });
  assert.equal(result.status, 0, `${command} ${args.join(' ')}:\n${result.error ?? ''}\n${result.stdout}\n${result.stderr}`);
  return result.stdout;
}

try {
  const output = join(directory, 'output');
  const globs = roots.map(r => join(r, '**/*.purs'));
  run(process.env.PURS ?? 'purs', ['compile', ...globs, join(fixture, '*.purs'), '--codegen', 'corefn', '--output', output]);
  const tast = JSON.parse(readFileSync(join(output, 'GeneralCollectionsOpt/corefn.json'), 'utf8'));
  assert.ok(Array.isArray(tast.dataDecls), 'PURS must select the TAST fork');

  // Expected oracle values computed independently in JS:
  // 1. IntSet:
  //   a = [-50..100], b = [0..150]
  //   u = [-50..150] -> sum = 150*151/2 - 50*51/2 = 11325 - 1275 = 10050
  //   inter = [0..100] -> sum = 5050
  //   diff = [-50..-1] -> sum = -1275
  //   spU = {-1e9, 0, 42, 99, 1e9} -> sum = 141
  //   spI = {42, 1e9} -> sum = 1000000042
  //   spD = {-1e9, 0} -> sum = -1000000000
  //   total = 10050 + 5050 - 1275 + 141 + 1000000042 - 1000000000 = 14008
  // 2. Banker's Queue:
  //   initial pop order: outbox=[1,2], reversed inbox=[3,4].
  //   pop 1 (<5 -> push 2), pop 2 (<5 -> push 3), pop 3 (<5 -> push 4), pop 4 (<5 -> push 5),
  //   pop 2 (<5 -> push 3), pop 3 (<5 -> push 4), pop 4 (<5 -> push 5), pop 5,
  //   pop 3 (<5 -> push 4), pop 4 (<5 -> push 5), pop 5, pop 4 (<5 -> push 5), pop 5, pop 5
  const bqExpected = (() => {
    const q = [1, 2, 3, 4];
    let acc = 0;
    while (q.length) {
      const x = q.shift();
      acc += x;
      if (x < 5) q.push(x + 1);
    }
    return acc;
  })();
  // 3. StrIntMap: alpha=10, beta=23, clé_é=16, gamma=7 -> sum=56; hit=16; miss=1 -> 73
  // 4. TupleIntStrMap: (-2,"x")=10, (0,"a")=25(del), (1,"b")=30(del), (2,"c")=40 -> rem: 10+40=50, size=2 -> 52
  // 5. ForeignObject: "0,2,10,a:99"
  // 6. EndoFold: [18,17,16,15,14,13,12,11] foldl (\a x -> a*3+x) 0
  const endoExpected = [18, 17, 16, 15, 14, 13, 12, 11].reduce((a, x) => a * 3 + x, 0);
  // 7. RevAccAndBoolFlag:
  //   dense roots [Right 2, Right 3, Right 999]:
  //   2 pushes Left n2 then deps [1,0] (Right 1 on top -> visits 1 -> pushes Left n1, Right 0 -> visits 0 -> emits n0, n1, n2).
  //   Node 3 is pre-visited=true (skipped), 999 missing (skipped).
  //   order: [n0, n1, n2]
  const revAccExpected = (() => {
    const dense = [{ id: 0, w: 10, t: 1 }, { id: 1, w: 20, t: 2 }, { id: 2, w: 30, t: 3 }];
    const h1 = dense.reduce((a, it) => a * 17 + it.id * 5 + it.w + it.t, 0);
    const h2 = 3;
    const sparse = [{ w: 7, t: 1 }, { w: 11, t: 2 }, { w: 13, t: 3 }];
    const h3 = sparse.reduce((a, it) => a * 13 + it.w + it.t, 0);
    return h1 + h2 * 100000 + h3 + 77;
  })();
  // 8. CharAt: "abracadabra" has 5 'a's; "café_🚀_aé" has 4 matches ('a','é','a','é'); oob=1, neg=1 -> 500 + 40 + 2 = 542

  //   hits = len([-50..100]) = 151, Set.size spU = 5
  //   total = 14008 + 151 + 5 = 14164
  // 4. TupleIntStrMap:
  //   m0: (-2,"x")->1, (0,"a")->2, (1,"b")->3, (2,"c")->1
  //   m1 (delete if >=2): (-2,"x")->1, (2,"c")->1 (size=2)
  //   hitSum over ks = 1 + 0 + 0 + 0 + 0 + 0 + 1 = 2
  //   foldSum = (-2*7+1) + (2*7+1) = -13 + 15 = 2
  //   total = 2 + 2 = 4
  // 9. FlatMapListFolds: 25 entries + 2 extra ("extra_a" -> Just 10, "extra_b" -> Just 10)
  const flatMapFoldExpected = (() => {
    const strEntries = [];
    for (let i = 1; i <= 25; i++) {
      strEntries.push([`key_${i}`, i % 3 === 0 ? null : i * 2]);
    }
    strEntries.push(['extra_a', 10], ['extra_b', 10]);
    const valSum = strEntries.reduce((a, [, v]) => a + (v ?? 0), 0);
    const keyCount = strEntries.reduce((a, [k]) => a + k.length, 0);
    const filtSum = strEntries.filter(([, v]) => v !== null && v > 20).reduce((a, [, v]) => a + v, 0);
    let intKeySum = 0;
    let intValLen = 0;
    for (let i = 1; i <= 25; i++) {
      intKeySum += i * 3;
      intValLen += `v${i}`.length;
    }
    return valSum + keyCount + filtSum + intKeySum + intValLen;
  })();

  const expectedStdout = [
    'intset=14164',
    `bq=${bqExpected}`,
    'strint=73',
    'tuplemap=4',
    'fobj=0,2,10,a:99',
    `endo=${endoExpected}`,
    `revacc=${revAccExpected}`,
    'charat=542',
    `flatmapfold=${flatMapFoldExpected}`,
    'walk=["a","x","b","c"]',
    'keys=["a"]=1:LT,["x"]=2:GT,["b"]=0:EQ,["c"]=0:GT',
  ].join('\n') + '\n';

  for (const [mode, extraFlags] of [['normal', []], ['threaded', ['--threaded']]]) {
    const rustDir = join(directory, `rust-${mode}`);
    run(process.execPath, [
      '--stack-size=65536',
      join(root, 'bin/purust.js'),
      '--source', output,
      '--out', rustDir,
      '--main', 'GeneralCollectionsOpt',
      ...extraFlags,
    ]);

    const genCode = readFileSync(join(rustDir, 'Purs_GeneralCollectionsOpt/src/lib.rs'), 'utf8');
    // Structural checks proving the general optimizations fired on real PureScript!
    assert.match(genCode, /__purust_intset_/, `${mode}: must use two-mode __PurustIntSet helpers`);
    assert.match(genCode, /__PurustLinearStringMap(?:::)?<i64>/, `${mode}: must lower string-int unionWith to __PurustLinearStringMap<i64>`);
    assert.match(genCode, /HashMap<\(i64, &str\), i64/, `${mode}: must lower tuple (Int, String) -> Int map to borrowed-str i64 HashMap`);
    assert.match(genCode, /__purust_efold/, `${mode}: must deforest Endo list builder into __purust_efold`);
    assert.match(genCode, /__PurustLinearIntBoolPairMap/, `${mode}: must lower bool-flag linear Int Map to __PurustLinearIntBoolPairMap`);
    assert.match(genCode, /__ra_lr_impl/, `${mode}: must deforest RevAccListBuilder into fused foldl`);
    assert.match(genCode, /charAt_fast_ascii/, `${mode}: must emit ASCII fast path for SCU.charAt`);

    // Build & run binary with overflow-checks=yes via cargo
    const targetDir = join(directory, `target-${mode}`);
    run('cargo', ['build', '--target-dir', targetDir, '--bin', 'purust_output'], rustDir);
    const actualStdout = run(join(targetDir, 'debug/purust_output'), []);
    assert.equal(actualStdout, expectedStdout, `${mode} runtime output mismatch`);
  }
  console.log('General collections optimizations: IntSet, FlatStrIntMap, FlatTupleIntMap, ForeignObject, EndoFold, RevAccListFold+LinearIntMap, and ASCII/UTF-16 charAt passed in Rc and Arc.');
} finally {
  rmSync(directory, { recursive: true, force: true });
}
