// Phase 9.3: 3-tier Data.Array.scanl (1c -> 14c 2-pass CPU -> Blelloch GPU)
// and 2-tier Data.Array.sort (1c pdqsort -> 14c parallel 8-bit LSD radix sort with constant-pass skip).
import assert from 'node:assert/strict';
import test from 'node:test';
import { mkdtempSync, writeFileSync, rmSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { spawnSync } from 'node:child_process';
import { fileURLToPath } from 'node:url';
import {
  codegenModuleWithCrossRouting,
  codegenPreludeWithRenamesAndLayouts,
} from '../../output/Purust.CodeGen/index.js';
import { extractAndStripRoutingLines } from '../../output/Purust.CodeGen.Array.ExplainRouting/index.js';
import { empty as emptyMap, fromFoldable as mapFromFoldable } from '../../output/Data.Map/index.js';
import { empty as emptySet, fromFoldable as setFromFoldable } from '../../output/Data.Set/index.js';
import { foldableArray } from '../../output/Data.Foldable/index.js';
import { ordString } from '../../output/Data.Ord/index.js';
import { Just, Nothing } from '../../output/Data.Maybe/index.js';
import { Tuple } from '../../output/Data.Tuple/index.js';
import {
  Any, Array as ArrTy, Boolean as Bool, Func, Int, LitInt, LitNumber,
  Number as NumTy, Qualified,
} from '../../output/PureScript.Backend.Optimizer.CoreFn/index.js';
import {
  Abs, App, Branch, Lit, Local, Op2, OpAdd, OpIntBitXor, OpIntNum, OpIntOrd,
  OpLt, OpNumberNum, OpSubtract, Pair, PrimOp, Typed, Var,
} from '../../output/PureScript.Backend.Optimizer.Syntax/index.js';
import { threadedPrelude, threadedRust } from '../../src/Purust/Threading.js';

const runtimePath = fileURLToPath(new URL('../../runtime/perceus_ptr/src/lib.rs', import.meta.url));

const iTy = Int.value;
const nTy = NumTy.value;
const bTy = Bool.value;
const anyTy = Any.value;
const arrI = new ArrTy(iTy);
const arrN = new ArrTy(nTy);

const q = (name, mod) => new Qualified(mod === null ? Nothing.value : new Just(mod), name);
const typed = (t, e) => new Typed(t, e);
const p = (name, lvl) => new Tuple(new Just(name), lvl);
const loc = (t, name, lvl) => typed(t, new Local(new Just(name), lvl));
const litI = n => typed(iTy, new Lit(new LitInt(n)));
const litN = n => typed(nTy, new Lit(new LitNumber(n)));
const binI = (op, a, b) => typed(iTy, new PrimOp(new Op2(new OpIntNum(op), a, b)));
const bitI = (op, a, b) => typed(iTy, new PrimOp(new Op2(op, a, b)));
const ordI = (op, a, b) => typed(bTy, new PrimOp(new Op2(new OpIntOrd(op), a, b)));
const binN = (op, a, b) => typed(nTy, new PrimOp(new Op2(new OpNumberNum(op), a, b)));
const call = (fnExpr, args, retTy) => typed(retTy, new App(fnExpr, args));
const modVar = (mod, name, ty) => typed(ty, new Var(q(name, mod)));

const travArr = modVar('Data.Traversable', 'traversableArray', anyTy);
const arrayScanl = (fn, init, arr, outArrTy) =>
  call(modVar('Data.Traversable', 'scanl', anyTy), [travArr, fn, init, arr], outArrTy);

function buildModule() {
  const M = 'ScanSortMod';
  const scanAdd = typed(new Func([iTy, arrI], arrI),
    new Abs([p('init', 10), p('xs', 11)],
      arrayScanl(
        typed(new Func([iTy, iTy], iTy), new Abs([p('a', 12), p('x', 13)], binI(OpAdd.value, loc(iTy, 'a', 12), loc(iTy, 'x', 13)))),
        loc(iTy, 'init', 10), loc(arrI, 'xs', 11), arrI)));

  const scanXor = typed(new Func([iTy, arrI], arrI),
    new Abs([p('init', 20), p('xs', 21)],
      arrayScanl(
        typed(new Func([iTy, iTy], iTy), new Abs([p('a', 22), p('x', 23)], bitI(OpIntBitXor.value, loc(iTy, 'a', 22), loc(iTy, 'x', 23)))),
        loc(iTy, 'init', 20), loc(arrI, 'xs', 21), arrI)));

  const scanMin = typed(new Func([iTy, arrI], arrI),
    new Abs([p('init', 30), p('xs', 31)],
      arrayScanl(
        typed(new Func([iTy, iTy], iTy), new Abs([p('a', 32), p('x', 33)],
          typed(iTy, new Branch([new Pair(ordI(OpLt.value, loc(iTy, 'a', 32), loc(iTy, 'x', 33)), loc(iTy, 'a', 32))], loc(iTy, 'x', 33))))),
        loc(iTy, 'init', 30), loc(arrI, 'xs', 31), arrI)));

  const scanSub = typed(new Func([iTy, arrI], arrI),
    new Abs([p('init', 40), p('xs', 41)],
      arrayScanl(
        typed(new Func([iTy, iTy], iTy), new Abs([p('a', 42), p('x', 43)], binI(OpSubtract.value, loc(iTy, 'a', 42), loc(iTy, 'x', 43)))),
        loc(iTy, 'init', 40), loc(arrI, 'xs', 41), arrI)));

  const scanNum = typed(new Func([arrN], arrN),
    new Abs([p('xs', 50)],
      arrayScanl(
        typed(new Func([nTy, nTy], nTy), new Abs([p('a', 51), p('x', 52)], binN(OpAdd.value, loc(nTy, 'a', 51), loc(nTy, 'x', 52)))),
        litN(0.5), loc(arrN, 'xs', 50), arrN)));

  const sortInt = typed(new Func([arrI], arrI),
    new Abs([p('xs', 60)],
      call(modVar('Data.Array', 'sort', anyTy), [modVar('Data.Ord', 'ordInt', anyTy), loc(arrI, 'xs', 60)], arrI)));

  const emptySpan = { start: { line: 1, column: 1 }, end: { line: 1, column: 1 } };
  const coreFnMod = {
    span: emptySpan, name: M, path: 'src/ScanSortMod.purs',
    imports: [], exports: ['scanAdd', 'scanXor', 'scanMin', 'scanSub', 'scanNum', 'sortInt'],
    reExports: emptyMap, foreign: [], decls: [], dataDecls: [], classDecls: [],
  };
  const backendMod = {
    name: M, comments: [], imports: emptySet, dataTypes: emptyMap,
    bindings: [
      { recursive: false, bindings: [new Tuple('scanAdd', scanAdd)] },
      { recursive: false, bindings: [new Tuple('scanXor', scanXor)] },
      { recursive: false, bindings: [new Tuple('scanMin', scanMin)] },
      { recursive: false, bindings: [new Tuple('scanSub', scanSub)] },
      { recursive: false, bindings: [new Tuple('scanNum', scanNum)] },
      { recursive: false, bindings: [new Tuple('sortInt', sortInt)] },
    ],
    exports: setFromFoldable(foldableArray)(ordString)(['scanAdd', 'scanXor', 'scanMin', 'scanSub', 'scanNum', 'sortInt']),
    reExports: emptyMap, dataDecls: [], classDecls: [],
    foreign: emptyMap, implementations: emptyMap, directives: emptyMap,
  };
  return { coreFnMod, backendMod };
}

function compileMod({ autoPar = true, autoGpu = true, threaded = false, explainRouting = false }) {
  const { coreFnMod, backendMod } = buildModule();
  const arities = mapFromFoldable(ordString)(foldableArray)([
    new Tuple('ScanSortMod_scanAdd', new Func([iTy, arrI], arrI)),
    new Tuple('ScanSortMod_scanXor', new Func([iTy, arrI], arrI)),
    new Tuple('ScanSortMod_scanMin', new Func([iTy, arrI], arrI)),
    new Tuple('ScanSortMod_scanSub', new Func([iTy, arrI], arrI)),
    new Tuple('ScanSortMod_scanNum', new Func([arrN], arrN)),
    new Tuple('ScanSortMod_sortInt', new Func([arrI], arrI)),
  ]);
  const cfg = {
    threaded,
    moduleValues: emptyMap,
    moduleExports: setFromFoldable(foldableArray)(ordString)(['scanAdd', 'scanXor', 'scanMin', 'scanSub', 'scanNum', 'sortInt']),
    fieldRenames: emptyMap,
    knownRecordShapes: emptySet,
    jsonSchemas: false,
    jsonLayouts: false,
    jsonArrays: false,
    uncurriedFns: emptySet,
    externalStrBorrowFns: emptyMap,
  };
  const crossRouting = { externalPureFns: emptyMap, externalGpuMods: emptyMap, externalStringInto: emptyMap, externalStrBuilderWorkers: emptyMap, externalValBorrow: emptyMap, explainRouting };
  return codegenModuleWithCrossRouting(crossRouting)(false)(autoPar)(autoGpu)(emptySet)(emptyMap)(emptyMap)(emptyMap)(cfg)(emptySet)(arities)(emptyMap)(coreFnMod)(backendMod);
}

function fnSlice(code, name) {
  const idx = code.indexOf(`pub fn ${name}(`);
  assert.ok(idx >= 0, `expected ${name}`);
  const next = code.indexOf('\npub fn ', idx + 10);
  return next >= 0 ? code.slice(idx, next) : code.slice(idx);
}

test('Phase 9.3: scanl 3-tier (+, xor, min), non-assoc (-) & Number 1c, 2-tier parallel radix sort, --no-gpu, --no-auto-par', () => {
  const code = compileMod({ autoPar: true, autoGpu: true, threaded: false, explainRouting: true });
  const { code: clean, lines } = extractAndStripRoutingLines(code);
  assert.ok(!clean.includes('@PURUST_ROUTING'));

  for (const fn of ['ScanSortMod_scanAdd', 'ScanSortMod_scanXor', 'ScanSortMod_scanMin']) {
    const sl = fnSlice(clean, fn);
    assert.match(sl, /purust_gpu::try_scanl_i32_resident\(/, `${fn} emits GPU Blelloch scanl`);
    assert.match(sl, /purust_par::par_scanl_i32_slice\(/, `${fn} emits 14c CPU 2-pass scanl`);
  }
  assert.doesNotMatch(fnSlice(clean, 'ScanSortMod_scanSub'), /purust_par::|purust_gpu::/, 'non-assoc (-) stays 1c');
  assert.doesNotMatch(fnSlice(clean, 'ScanSortMod_scanNum'), /purust_par::|purust_gpu::/, 'float scanl stays 1c');

  const sortCode = fnSlice(clean, 'ScanSortMod_sortInt');
  assert.match(sortCode, /purust_par::par_radix_sort_i32\(/, 'sortInt emits 2-tier parallel radix sort');
  assert.doesNotMatch(sortCode, /purust_gpu::/, 'sortInt never routes to GPU (NO-GO spike)');

  assert.ok(lines.some(l => l.includes('Data.Array.scanl: tier=GPU')), 'expected GPU scanl explain');
  assert.ok(lines.some(l => l.includes('NonAssocFloatScan')), 'expected float scanl 1c explain');
  assert.ok(lines.some(l => l.includes('NonAssocScanOp')), 'expected (-) scanl 1c explain');

  const noGpu = compileMod({ autoPar: true, autoGpu: false });
  assert.doesNotMatch(noGpu, /purust_gpu::/, '--no-gpu emits zero purust_gpu');
  const noPar = compileMod({ autoPar: false, autoGpu: false });
  assert.doesNotMatch(noPar, /purust_par::|purust_gpu::/, '--no-auto-par emits zero purust_par/purust_gpu');
});

for (const threaded of [false, true]) {
  test(`Phase 9.3: generated scanl & parallel radix sort Rust compiles & matches oracle in ${threaded ? 'Arc' : 'Rc'} mode`, () => {
    const dir = mkdtempSync(join(tmpdir(), `purust-phase93-${threaded ? 'arc' : 'rc'}-`));
    try {
      const code = compileMod({ autoPar: true, autoGpu: false, threaded });
      const preludeRaw = codegenPreludeWithRenamesAndLayouts(emptyMap)(emptyMap)([]);
      const prelude = threaded ? threadedPrelude(preludeRaw) : preludeRaw;
      const modCode = threaded ? threadedRust(code) : code;

      const harness = `#![allow(warnings)]
${prelude}
extern crate self as purust_core;
#[path = ${JSON.stringify(runtimePath)}]
mod perceus_ptr;
${modCode}

fn main() {
  // N = 300_003 triggers both par_scanl_i32_slice (>=262144) and par_radix_sort_i32 (>=131072)
  let xs_vec: Vec<i32> = (0..300_003i32).map(|i| i.wrapping_mul(1664525).wrapping_sub(1013904223)).collect();
  let xs = crate::mk_int32_array(xs_vec.clone());

  // scanl (+) with non-zero init
  let sa = ScanSortMod_scanAdd(12345, xs.clone());
  let mut acc = 12345i32;
  let exp_a: Vec<i32> = xs_vec.iter().map(|&x| { acc = acc.wrapping_add(x); acc }).collect();
  match purust_core::IntItemsRef::from(&sa) {
    purust_core::IntItemsRef::Ints32(s) => assert_eq!(s, exp_a.as_slice()),
    _ => panic!("expected Ints32 scanAdd"),
  }

  // scanl xor
  let sx = ScanSortMod_scanXor(0x5A5A5A5A, xs.clone());
  let mut xacc = 0x5A5A5A5Ai32;
  let exp_x: Vec<i32> = xs_vec.iter().map(|&x| { xacc ^= x; xacc }).collect();
  match purust_core::IntItemsRef::from(&sx) {
    purust_core::IntItemsRef::Ints32(s) => assert_eq!(s, exp_x.as_slice()),
    _ => panic!("expected Ints32 scanXor"),
  }

  // scanl min
  let sm = ScanSortMod_scanMin(500, xs.clone());
  let mut macc = 500i32;
  let exp_m: Vec<i32> = xs_vec.iter().map(|&x| { if x < macc { macc = x; } macc }).collect();
  match purust_core::IntItemsRef::from(&sm) {
    purust_core::IntItemsRef::Ints32(s) => assert_eq!(s, exp_m.as_slice()),
    _ => panic!("expected Ints32 scanMin"),
  }

  // Empty and 1-element edge cases
  assert_eq!(ScanSortMod_scanAdd(42, crate::mk_int32_array(vec![])).array_len(), 0);
  let one = ScanSortMod_scanAdd(42, crate::mk_int32_array(vec![7]));
  match purust_core::IntItemsRef::from(&one) {
    purust_core::IntItemsRef::Ints32(s) => assert_eq!(s, &[49i32]),
    _ => panic!("expected [49]"),
  }

  // Parallel radix sort (random + constant-pass-skip duplicates + INT_MIN/INT_MAX)
  let mut edge_vec = xs_vec.clone();
  edge_vec[0] = i32::MIN;
  edge_vec[1] = i32::MAX;
  edge_vec[2] = -1;
  edge_vec[3] = 0;
  let mut exp_s = edge_vec.clone();
  exp_s.sort_unstable();
  let sorted = ScanSortMod_sortInt(crate::mk_int32_array(edge_vec));
  match purust_core::IntItemsRef::from(&sorted) {
    purust_core::IntItemsRef::Ints32(s) => assert_eq!(s, exp_s.as_slice()),
    _ => panic!("expected Ints32 sorted"),
  }

  let dups: Vec<i32> = (0..200_000i32).map(|i| (i * 37) & 15).collect();
  let mut exp_d = dups.clone();
  exp_d.sort_unstable();
  let sorted_d = ScanSortMod_sortInt(crate::mk_int32_array(dups));
  match purust_core::IntItemsRef::from(&sorted_d) {
    purust_core::IntItemsRef::Ints32(s) => assert_eq!(s, exp_d.as_slice()),
    _ => panic!("expected Ints32 sorted dups"),
  }
  println!("PHASE93_OK");
}
`;
      const srcPath = join(dir, 'main.rs');
      const binPath = join(dir, 'test_bin');
      writeFileSync(srcPath, harness);
      const rustcArgs = ['--edition=2021', '-O', srcPath, '-o', binPath];
      if (threaded) rustcArgs.push('--cfg', 'feature="threaded"');
      const r2 = spawnSync('rustc', rustcArgs, { encoding: 'utf8' });
      assert.equal(r2.status, 0, `rustc failed:\n${r2.stderr}`);
      const r3 = spawnSync(binPath, [], { encoding: 'utf8' });
      assert.equal(r3.status, 0, `binary failed:\n${r3.stderr}`);
      assert.match(r3.stdout, /PHASE93_OK/);
    } finally {
      rmSync(dir, { recursive: true, force: true });
    }
  });
}
