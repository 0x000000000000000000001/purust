// Full-stack TAST -> PBO -> Purust -> rustc (-C overflow-checks=yes) multi-type
// regression tests in both Rc and threaded Arc modes verifying generality:
// - Double-buffered tuple worklist across (String, Int), (Int, Int), (Number, Boolean), (Char, String)
// - ScopedEnvMap across String/Int keys and Int/Number/Boolean/Char/Record values (shadowing, sibling restore, >16 overflow, IEEE-754)
// - Map.values fold HashMap + stable sortWith across Int, String, (Int, Int), (Int, String), (String, Int), plus Number fallback
import assert from 'node:assert/strict';
import { existsSync, mkdtempSync, readFileSync, rmSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { join, resolve } from 'node:path';
import { spawnSync } from 'node:child_process';
import { fileURLToPath } from 'node:url';

const root = fileURLToPath(new URL('../../', import.meta.url));
const fixture = join(root, 'tests/tast/fixtures/generalized-opt-passes');
const packages = JSON.parse(readFileSync(join(root, 'spago.lock'), 'utf8')).packages;
const native = new Set([
  'prelude', 'st', 'unsafe-coerce', 'effect', 'refs', 'partial', 'console',
  'foreign-object', 'arrays', 'foldable-traversable', 'functions', 'unfoldable',
  'strings', 'integers', 'numbers', 'enums', 'ordered-collections', 'exceptions',
  'lazy', 'record',
]);

const needed = new Set();
function visit(name) {
  if (needed.has(name) || !packages[name]) return;
  needed.add(name);
  for (const dep of packages[name].dependencies) visit(dep);
}
for (const pkg of ['ordered-collections', 'strings', 'arrays', 'numbers', 'console', 'tuples', 'maybe']) {
  visit(pkg);
}

const roots = [...needed].map(name =>
  native.has(name) && existsSync(resolve(root, `../purust-${name}/src`))
    ? resolve(root, `../purust-${name}/src`)
    : join(root, `.spago/p/${name}-${packages[name].version}/src`),
);
roots.forEach(p => assert.ok(existsSync(p), `Missing package root: ${p}`));

const directory = mkdtempSync(join(tmpdir(), 'purust-gen-opt-'));
function run(command, args, cwd = directory) {
  const result = spawnSync(command, args, { cwd, encoding: 'utf8', timeout: 180_000, maxBuffer: 32 * 1024 * 1024 });
  assert.equal(result.status, 0, `${command} ${args.join(' ')}:\n${result.error ?? ''}\n${result.stdout}\n${result.stderr}`);
  return result.stdout;
}

try {
  const output = join(directory, 'output');
  const globs = roots.map(r => join(r, '**/*.purs'));
  run(process.execPath, ['--version']);
  run(process.env.PURS ?? 'purs', ['compile', ...globs, join(fixture, '*.purs'), '--codegen', 'corefn', '--output', output]);

  // Independent JS oracle matching the PureScript definitions
  const wlStrInt = (() => {
    let acc = 0;
    let q = [['a', 3], ['long_worklist_label_unicode_é_12345', 2]];
    while (q.length) {
      const next = [];
      for (const [s, n] of q) {
        acc += s.length + n;
        if (n > 1) next.push([s + '!', n - 1]);
      }
      q = next;
    }
    return acc;
  })();
  const wlIntInt = (() => {
    let acc = 0;
    let q = [[-3, 2], [5, 3]];
    while (q.length) {
      const next = [];
      for (const [a, b] of q) {
        acc += a * 3 + b;
        if (b > 0) next.push([a + 2, b - 1]);
      }
      q = next;
    }
    return acc;
  })();
  const wlNumBool = (() => {
    let numAcc = 0.0, nanCnt = 0, infCnt = 0;
    let q = [[2.0, true], [-0.0, false], [NaN, true], [Infinity, false]];
    while (q.length) {
      const next = [];
      for (const [x, flag] of q) {
        if (Number.isNaN(x)) nanCnt += 1;
        else if (x === Infinity || x === -Infinity) infCnt += 1;
        else {
          numAcc += flag ? x : -x;
          if (flag && x > 0.25) next.push([x * 0.5, false]);
        }
      }
      q = next;
    }
    return `${numAcc.toFixed(1)}:${nanCnt}:${infCnt}`;
  })();
  const wlCharStr = (() => {
    let cAcc = 0, sAcc = '';
    let q = [['é', 'abc'], ['A', 'xy']];
    while (q.length) {
      const next = [];
      for (const [ch, s] of q) {
        cAcc += ch.charCodeAt(0);
        sAcc += s;
        if (s.length > 1) next.push(['z', s.slice(1)]);
      }
      q = next;
    }
    return `${cAcc}:${sAcc}`;
  })();

  const hashEntries = es => es.reduce((acc, e) => acc * 31 + e.r * 7 + e.s, 0);
  // mv_int: (-3,{1,6}), (2,{2,3}), (10,{2,9}) -> sorted by r then key
  const mvInt = hashEntries([{ r: 1, s: 6 }, { r: 2, s: 3 }, { r: 2, s: 9 }]);
  // mv_str: ("gamma",{1,6}), ("alpha",{2,3}), ("beta",{2,9})
  const mvStr = hashEntries([{ r: 1, s: 6 }, { r: 2, s: 3 }, { r: 2, s: 9 }]);
  // mv_ii: ((0,0),{1,6}), ((1,9),{2,3}), ((2,1),{2,9})
  const mvIi = hashEntries([{ r: 1, s: 6 }, { r: 2, s: 3 }, { r: 2, s: 9 }]);
  // mv_is: ((0,"c"),{1,6}), ((2,"a"),{2,3}), ((2,"b"),{2,9})
  const mvIs = hashEntries([{ r: 1, s: 6 }, { r: 2, s: 3 }, { r: 2, s: 9 }]);
  // mv_si (Map.values in key order): ("a",2)->{1,6}, ("a",9)->{2,3}, ("b",1)->{2,9}
  const mvSi = hashEntries([{ r: 1, s: 6 }, { r: 2, s: 3 }, { r: 2, s: 9 }]);
  // mv_num: (-1.5,{1,6}), (0.0,{2,7}), (2.5,{2,5})
  const mvNum = hashEntries([{ r: 1, s: 6 }, { r: 2, s: 7 }, { r: 2, s: 5 }]);

  // ScopedEnvMap tree oracle:
  // Deep 20 inserts d_20..d_1 (or 1020..1001), then:
  //   WithBind 1 "a" 1:
  //     left: WithBind 2 "very_long_scoped_key_name" 2:
  //       left: Leaf 1 "very_long_scoped_key_name"  (str: shadowed long=2; int: shadowed 1=1)
  //       right: Leaf 1005 "d_5"                    (overflow entry d_5 / 1005)
  //     right (outer env restored! 1/"a" back to base):
  //       WithBind -7 "a" 99:
  //         left: Leaf -7 "a"                       (shadowed -7=99 / "a"=99)
  //         right: Leaf 1 "a"                       (outer base restored!)
  // str_int: (2+100) + (50+100) + (99+100) + (40+100) = 102 + 150 + 199 + 140 = 591
  // str_num: (1.0 + 1.25) + (1000.0 + 1.5) = 1003.75
  // str_bool: (2%2==0 -> 11) + (5%2==0 -> 3) + (99%2==0 -> 3) + (base true -> 11) = 28
  // str_char: 'é'(233) + 'x'(120) + 'Z'(90) + 'k'(107) = 550
  // str_rec: (28*10+2=282) + (4*10+5=45) + (4*10+99=139) + (4*10+9=49) = 515
  // int_int: (1+100) + (35+100) + (99+100) + (40+100) = 101 + 135 + 199 + 140 = 575
  // int_num: (0.5 + 2.5) + (2000.0 + 1.5) = 2004.5
  // int_bool: (1%2==0 -> 5) + (5%2==0 -> 5) + (99%2==0 -> 5) + (base true -> 17) = 32
  // int_char: 'B'(66) + 'q'(113) + 'Y'(89) + 'k'(107) = 375
  // int_rec: (5*10+1=51) + (1*10+5=15) + (6*10+99=159) + (4*10+9=49) = 274
  const expectedStdout = [
    `wl_str_int=${wlStrInt}`,
    `wl_int_int=${wlIntInt}`,
    `wl_num_bool=${wlNumBool}`,
    `wl_char_str=${wlCharStr}`,
    'se_str_int=591',
    'se_str_num=1003.75',
    'se_str_bool=28',
    'se_str_char=550',
    'se_str_rec=515',
    'se_int_int=575',
    'se_int_num=2004.5',
    'se_int_bool=32',
    'se_int_char=375',
    'se_int_rec=274',
    `mv_int=${mvInt}`,
    `mv_str=${mvStr}`,
    `mv_ii=${mvIi}`,
    `mv_is=${mvIs}`,
    `mv_si=${mvSi}`,
    `mv_num=${mvNum}`,
  ].join('\n') + '\n';

  for (const [mode, extraFlags] of [['normal', []], ['threaded', ['--threaded']]]) {
    const rustDir = join(directory, `rust-${mode}`);
    run(process.execPath, [
      '--stack-size=65536',
      join(root, 'bin/purust.js'),
      '--source', output,
      '--out', rustDir,
      '--main', 'GeneralizedOptPasses',
      ...extraFlags,
    ]);

    const genCode = readFileSync(join(rustDir, 'Purs_GeneralizedOptPasses/src/lib.rs'), 'utf8');

    // 1. Generalized worklists: Vec<(SlotA, SlotB)> for all 4 tuple types, zero TlsWorklist!
    assert.doesNotMatch(genCode, /TlsWorklist/, `${mode}: TlsWorklist must not be emitted`);
    assert.match(genCode, /Vec<\(purust_core::SmallStr, i64\)>/, `${mode}: (String, Int) worklist must lower to Vec<(SmallStr, i64)>`);
    assert.match(genCode, /Vec<\(i64, i64\)>/, `${mode}: (Int, Int) worklist must lower to Vec<(i64, i64)>`);
    assert.match(genCode, /Vec<\(f64, bool\)>/, `${mode}: (Number, Boolean) worklist must lower to Vec<(f64, bool)>`);
    assert.match(genCode, /Vec<\(char, purust_core::SmallStr\)>/, `${mode}: (Char, String) worklist must lower to Vec<(char, SmallStr)>`);

    // 2. Generalized ScopedEnvMap across String/Int keys and Copy scalar + boxed values
    assert.match(genCode, /__PurustScopedStrScalarEnv<'__se, i64>/, `${mode}: Map String Int scoped env`);
    assert.match(genCode, /__PurustScopedStrScalarEnv<'__se, f64>/, `${mode}: Map String Number scoped env`);
    assert.match(genCode, /__PurustScopedStrScalarEnv<'__se, bool>/, `${mode}: Map String Boolean scoped env`);
    assert.match(genCode, /__PurustScopedStrScalarEnv<'__se, char>/, `${mode}: Map String Char scoped env`);
    assert.match(genCode, /__PurustScopedStrEnv<'__se>/, `${mode}: Map String Record scoped env`);
    assert.match(genCode, /__PurustScopedIntScalarEnv<'__se, i64>/, `${mode}: Map Int Int scoped env`);
    assert.match(genCode, /__PurustScopedIntScalarEnv<'__se, f64>/, `${mode}: Map Int Number scoped env`);
    assert.match(genCode, /__PurustScopedIntScalarEnv<'__se, bool>/, `${mode}: Map Int Boolean scoped env`);
    assert.match(genCode, /__PurustScopedIntScalarEnv<'__se, char>/, `${mode}: Map Int Char scoped env`);
    assert.match(genCode, /__PurustScopedIntEnv<'__se>/, `${mode}: Map Int Record scoped env`);

    // 3. Generalized Map.values fold HashMap across hashable KeyOrds + Number fallback
    assert.match(genCode, /HashMap<i64,/, `${mode}: Map Int values fold HashMap`);
    assert.match(genCode, /HashMap<String,/, `${mode}: Map String values fold HashMap`);
    assert.match(genCode, /HashMap<\(i64, i64\),/, `${mode}: Map (Int, Int) values fold HashMap`);
    assert.match(genCode, /HashMap<\(i64, String\),/, `${mode}: Map (Int, String) values fold HashMap`);
    assert.match(genCode, /HashMap<\(String, i64\),/, `${mode}: Map (String, Int) values fold HashMap`);
    assert.doesNotMatch(genCode, /HashMap<f64,/, `${mode}: Map Number must NOT lower to HashMap<f64, ...> (IEEE-754 safety)`);

    const targetDir = join(directory, `target-${mode}`);
    run('cargo', ['build', '--target-dir', targetDir, '--bin', 'purust_output'], rustDir);
    const actualStdout = run(join(targetDir, 'debug/purust_output'), []);
    assert.equal(actualStdout, expectedStdout, `${mode} runtime output mismatch`);
  }
  console.log('Generalized optimization passes verified across multi-type worklists, ScopedEnvMap (String/Int x Int/Number/Bool/Char/Record), and Map.values HashMap fold (+ Number fallback) in Rc and Arc.');
} finally {
  rmSync(directory, { recursive: true, force: true });
}
