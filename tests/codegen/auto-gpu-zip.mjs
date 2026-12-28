// Phase 9.1: 3-tier Data.Array.zipWith and fused foldl (zipWith) GPU/CPU routing,
// aliasing, unequal lengths, Boolean output, uniform params, Number rejection, and --explain-routing.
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
  Abs, App, Branch, Let, LetRec, Lit, Local, Op2, OpAdd, OpEq, OpIntBitShiftLeft,
  OpIntBitXor, OpIntBitZeroFillShiftRight, OpIntNum, OpIntOrd, OpLt,
  OpMultiply, OpNumberNum, OpSubtract, Pair, PrimOp, Typed, Var,
} from '../../output/PureScript.Backend.Optimizer.Syntax/index.js';
import { threadedPrelude, threadedRust } from '../../src/Purust/Threading.js';

const runtimePath = fileURLToPath(new URL('../../runtime/perceus_ptr/src/lib.rs', import.meta.url));

const iTy = Int.value;
const nTy = NumTy.value;
const bTy = Bool.value;
const anyTy = Any.value;
const arrI = new ArrTy(iTy);
const arrB = new ArrTy(bTy);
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

const arrayZipWith = (fn, xs, ys, outArrTy) =>
  call(modVar('Data.Array', 'zipWith', anyTy), [fn, xs, ys], outArrTy);
const arrayFoldl = (fn, init, arr, retTy) =>
  call(modVar('Data.Foldable', 'foldlArray', anyTy), [fn, init, arr], retTy);

function heavyMixBody(aExpr, bExpr, kExpr, baseLvl) {
  return typed(iTy, new LetRec(baseLvl, [new Tuple('go', typed(new Func([iTy, iTy], iTy),
    new Abs([p('r', baseLvl + 1), p('h', baseLvl + 2)],
      typed(iTy, new Branch([new Pair(ordI(OpEq.value, loc(iTy, 'r', baseLvl + 1), litI(0)), loc(iTy, 'h', baseLvl + 2))],
        call(loc(new Func([iTy, iTy], iTy), 'go', baseLvl), [
          binI(OpSubtract.value, loc(iTy, 'r', baseLvl + 1), litI(1)),
          binI(OpAdd.value,
            bitI(OpIntBitXor.value, loc(iTy, 'h', baseLvl + 2), bitI(OpIntBitZeroFillShiftRight.value, loc(iTy, 'h', baseLvl + 2), litI(7))),
            bitI(OpIntBitShiftLeft.value, bExpr, litI(1))),
        ], iTy))))))],
    call(loc(new Func([iTy, iTy], iTy), 'go', baseLvl), [
      litI(12),
      bitI(OpIntBitXor.value, binI(OpAdd.value, aExpr, kExpr), bExpr),
    ], iTy)));
}

function buildZipModule() {
  const M = 'ZipMod';
  const zipHeavy = typed(new Func([iTy, arrI, arrI], arrI),
    new Abs([p('k', 10), p('xs', 11), p('ys', 12)],
      arrayZipWith(
        typed(new Func([iTy, iTy], iTy), new Abs([p('a', 13), p('b', 14)],
          heavyMixBody(loc(iTy, 'a', 13), loc(iTy, 'b', 14), loc(iTy, 'k', 10), 20))),
        loc(arrI, 'xs', 11),
        loc(arrI, 'ys', 12),
        arrI,
      )));

  const zipBool = typed(new Func([arrI, arrI], arrB),
    new Abs([p('xs', 30), p('ys', 31)],
      arrayZipWith(
        typed(new Func([iTy, iTy], bTy), new Abs([p('a', 32), p('b', 33)],
          ordI(OpLt.value, heavyMixBody(loc(iTy, 'a', 32), loc(iTy, 'b', 33), litI(5), 40), litI(0)))),
        loc(arrI, 'xs', 30),
        loc(arrI, 'ys', 31),
        arrB,
      )));

  const zipFoldSum = typed(new Func([iTy, arrI, arrI], iTy),
    new Abs([p('k', 50), p('xs', 51), p('ys', 52)],
      arrayFoldl(
        typed(new Func([iTy, iTy], iTy), new Abs([p('acc', 53), p('v', 54)],
          binI(OpAdd.value, loc(iTy, 'acc', 53), loc(iTy, 'v', 54)))),
        litI(0),
        arrayZipWith(
          typed(new Func([iTy, iTy], iTy), new Abs([p('a', 55), p('b', 56)],
            heavyMixBody(loc(iTy, 'a', 55), loc(iTy, 'b', 56), loc(iTy, 'k', 50), 60))),
          loc(arrI, 'xs', 51),
          loc(arrI, 'ys', 52),
          arrI,
        ),
        iTy,
      )));

  const zipNumCpu = typed(new Func([arrN, arrN], arrN),
    new Abs([p('xs', 70), p('ys', 71)],
      arrayZipWith(
        typed(new Func([nTy, nTy], nTy), new Abs([p('a', 72), p('b', 73)],
          typed(nTy, new LetRec(80, [new Tuple('go', typed(new Func([iTy, nTy], nTy),
            new Abs([p('r', 81), p('v', 82)],
              typed(nTy, new Branch([new Pair(ordI(OpEq.value, loc(iTy, 'r', 81), litI(0)), loc(nTy, 'v', 82))],
                call(loc(new Func([iTy, nTy], nTy), 'go', 80), [
                  binI(OpSubtract.value, loc(iTy, 'r', 81), litI(1)),
                  binN(OpAdd.value, binN(OpMultiply.value, loc(nTy, 'v', 82), litN(0.5)), loc(nTy, 'b', 73)),
                ], nTy))))))],
            call(loc(new Func([iTy, nTy], nTy), 'go', 80), [litI(16), loc(nTy, 'a', 72)], nTy))))),
        loc(arrN, 'xs', 70),
        loc(arrN, 'ys', 71),
        arrN,
      )));

  const zipFoldAny = typed(new Func([anyTy, anyTy], iTy),
    new Abs([p('xs', 90), p('ys', 91)],
      arrayFoldl(
        typed(new Func([iTy, iTy], iTy), new Abs([p('acc', 92), p('v', 93)],
          binI(OpAdd.value, loc(iTy, 'acc', 92), loc(iTy, 'v', 93)))),
        litI(0),
        arrayZipWith(
          typed(new Func([anyTy, anyTy], iTy), new Abs([p('a', 94), p('b', 95)],
            binI(OpAdd.value, loc(iTy, 'a', 94), loc(iTy, 'b', 95)))),
          loc(anyTy, 'xs', 90),
          loc(anyTy, 'ys', 91),
          arrI,
        ),
        iTy,
      )));

  const emptySpan = { start: { line: 1, column: 1 }, end: { line: 1, column: 1 } };
  const coreFnMod = {
    span: emptySpan, name: M, path: 'src/ZipMod.purs',
    imports: [], exports: ['zipHeavy', 'zipBool', 'zipFoldSum', 'zipNumCpu', 'zipFoldAny'],
    reExports: emptyMap, foreign: [], decls: [], dataDecls: [], classDecls: [],
  };
  const backendMod = {
    name: M, comments: [], imports: emptySet, dataTypes: emptyMap,
    bindings: [
      { recursive: false, bindings: [new Tuple('zipHeavy', zipHeavy)] },
      { recursive: false, bindings: [new Tuple('zipBool', zipBool)] },
      { recursive: false, bindings: [new Tuple('zipFoldSum', zipFoldSum)] },
      { recursive: false, bindings: [new Tuple('zipNumCpu', zipNumCpu)] },
      { recursive: false, bindings: [new Tuple('zipFoldAny', zipFoldAny)] },
    ],
    exports: setFromFoldable(foldableArray)(ordString)(['zipHeavy', 'zipBool', 'zipFoldSum', 'zipNumCpu', 'zipFoldAny']),
    reExports: emptyMap, dataDecls: [], classDecls: [],
    foreign: emptyMap, implementations: emptyMap, directives: emptyMap,
  };
  return { coreFnMod, backendMod };
}

function compileZip({ autoGpu = true, threaded = false, explainRouting = false }) {
  const { coreFnMod, backendMod } = buildZipModule();
  const arities = mapFromFoldable(ordString)(foldableArray)([
    new Tuple('ZipMod_zipHeavy', new Func([iTy, arrI, arrI], arrI)),
    new Tuple('ZipMod_zipBool', new Func([arrI, arrI], arrB)),
    new Tuple('ZipMod_zipFoldSum', new Func([iTy, arrI, arrI], iTy)),
    new Tuple('ZipMod_zipNumCpu', new Func([arrN, arrN], arrN)),
    new Tuple('ZipMod_zipFoldAny', new Func([anyTy, anyTy], iTy)),
  ]);
  const cfg = {
    threaded,
    moduleValues: emptyMap,
    moduleExports: setFromFoldable(foldableArray)(ordString)(['zipHeavy', 'zipBool', 'zipFoldSum', 'zipNumCpu', 'zipFoldAny']),
    fieldRenames: emptyMap,
    knownRecordShapes: emptySet,
    jsonSchemas: false,
    jsonLayouts: false,
    jsonArrays: false,
    uncurriedFns: emptySet,
    externalStrBorrowFns: emptyMap,
  };
  const crossRouting = { externalPureFns: emptyMap, externalGpuMods: emptyMap, externalStringInto: emptyMap, externalStrBuilderWorkers: emptyMap, externalValBorrow: emptyMap, explainRouting };
  return codegenModuleWithCrossRouting(crossRouting)(false)(true)(autoGpu)(emptySet)(emptyMap)(emptyMap)(emptyMap)(cfg)(emptySet)(arities)(emptyMap)(coreFnMod)(backendMod);
}

function fnSlice(code, fnName) {
  const vb = code.indexOf(`pub fn ${fnName}__vborrow(`);
  const idx = vb >= 0 ? vb : code.indexOf(`pub fn ${fnName}(`);
  assert.ok(idx >= 0, `expected function ${fnName}`);
  const next = code.indexOf('\npub fn ', idx + 10);
  return next >= 0 ? code.slice(idx, next) : code.slice(idx);
}

test('Phase 9.1: zipWith (Int, Bool), fused foldl(zipWith), Number rejection, --no-gpu, --explain-routing', () => {
  const code = compileZip({ autoGpu: true, threaded: false, explainRouting: true });
  const { code: clean, lines } = extractAndStripRoutingLines(code);
  assert.ok(!clean.includes('@PURUST_ROUTING'));

  const heavyCode = fnSlice(clean, 'ZipMod_zipHeavy');
  assert.match(heavyCode, /purust_gpu::try_zip_with_i32_resident\(/, 'zipHeavy emits GPU resident zipWith');
  assert.match(heavyCode, /purust_par::par_zip_with_slice\(/, 'zipHeavy emits CPU Nc fallback');

  const boolCode = fnSlice(clean, 'ZipMod_zipBool');
  assert.match(boolCode, /purust_gpu::try_zip_with_i32_to_bool\(/, 'zipBool emits GPU bool zipWith');

  const foldCode = fnSlice(clean, 'ZipMod_zipFoldSum');
  assert.match(foldCode, /purust_gpu::try_zip_fold_i32\(/, 'zipFoldSum emits fused GPU zipFold');
  assert.match(foldCode, /purust_par::par_foldl_i32_slice\(/, 'zipFoldSum emits fused CPU Nc zipFold');
  assert.doesNotMatch(foldCode, /try_zip_with_i32_resident/, 'zipFoldSum allocates no intermediate zip array');

  const numCode = fnSlice(clean, 'ZipMod_zipNumCpu');
  assert.match(numCode, /purust_par::par_zip_with_slice\(/, 'zipNumCpu routes to CPU Nc fallback');
  assert.doesNotMatch(numCode, /try_zip_with_f32|array<f32>/, 'zipNumCpu must NEVER silently lower to f32');
  assert.match(numCode, /purust_gpu::has_shader_f64\(\)/, 'zipNumCpu gates native f64 GPU on SHADER_F64');
  assert.match(numCode, /purust_gpu::try_zip_with_f64\(/, 'zipNumCpu uses native f64 dispatcher');
  assert.match(numCode, /array<f64>/, 'zipNumCpu WGSL uses native f64');

  assert.ok(lines.some(l => l.includes('Data.Array.zipWith:') && l.includes('tier=GPU')), `expected GPU zipWith explain line: ${lines.join(' | ')}`);
  assert.ok(lines.some(l => l.includes('Data.Array.foldl:') && l.includes('tier=GPU')), `expected GPU zipFold explain line: ${lines.join(' | ')}`);

  const noGpu = compileZip({ autoGpu: false, threaded: false, explainRouting: false });
  assert.doesNotMatch(noGpu, /purust_gpu::/, '--no-gpu emits zero purust_gpu calls');
});

for (const threaded of [false, true]) {
  test(`Phase 9.1: generated zipWith & zipFold Rust compiles & matches oracle in ${threaded ? 'Arc' : 'Rc'} mode`, () => {
    const dir = mkdtempSync(join(tmpdir(), `purust-phase91-${threaded ? 'arc' : 'rc'}-`));
    try {
      const code = compileZip({ autoGpu: false, threaded, explainRouting: false });
      const preludeRaw = codegenPreludeWithRenamesAndLayouts(emptyMap)(emptyMap)([]);
      const prelude = threaded ? threadedPrelude(preludeRaw) : preludeRaw;
      const modCode = threaded ? threadedRust(code) : code;

      const harness = `#![allow(warnings)]
${prelude}
extern crate self as purust_core;
#[path = ${JSON.stringify(runtimePath)}]
mod perceus_ptr;
${modCode}

fn mix_ref(k: i32, a: i32, b: i32) -> i32 {
  let mut h = a.wrapping_add(k) ^ b;
  for _ in 0..12 {
    h = (h ^ ((h as u32) >> 7) as i32).wrapping_add(b.wrapping_shl(1));
  }
  h
}

fn main() {
  let a_vec: Vec<i32> = (0..50000i32).map(|i| i.wrapping_mul(17).wrapping_sub(900)).collect();
  let b_vec: Vec<i32> = (0..41234i32).map(|i| i.wrapping_mul(31).wrapping_add(13)).collect();
  let a = crate::mk_int32_array(a_vec.clone());
  let b = crate::mk_int32_array(b_vec.clone());

  // Unequal lengths
  let z = ZipMod_zipHeavy(7, a.clone(), b.clone());
  let n = a_vec.len().min(b_vec.len());
  let exp: Vec<i32> = (0..n).map(|i| mix_ref(7, a_vec[i], b_vec[i])).collect();
  match purust_core::IntItemsRef::from(&z) {
    purust_core::IntItemsRef::Ints32(s) => assert_eq!(s, exp.as_slice()),
    _ => panic!("expected Ints32"),
  }

  // Aliasing a === a
  let za = ZipMod_zipHeavy(7, a.clone(), a.clone());
  let exp_a: Vec<i32> = a_vec.iter().map(|&x| mix_ref(7, x, x)).collect();
  match purust_core::IntItemsRef::from(&za) {
    purust_core::IntItemsRef::Ints32(s) => assert_eq!(s, exp_a.as_slice()),
    _ => panic!("expected Ints32 aliased"),
  }

  // Boolean output
  let zb = ZipMod_zipBool(a.clone(), b.clone());
  assert_eq!(zb.array_len(), n);
  for i in 0..100 {
    let got = matches!(zb.array_get(i), crate::Value::Bool(true));
    assert_eq!(got, mix_ref(5, a_vec[i], b_vec[i]) < 0);
  }

  // Fused foldl (+) 0 (zipWith ...)
  let zf = ZipMod_zipFoldSum(7, a.clone(), b.clone());
  let exp_f: i32 = exp.iter().copied().fold(0i32, |acc, x| acc.wrapping_add(x));
  assert_eq!(zf as i32, exp_f);

  // Empty array
  let empty = crate::mk_int32_array(vec![]);
  assert_eq!(ZipMod_zipHeavy(7, empty.clone(), b.clone()).array_len(), 0);
  assert_eq!(ZipMod_zipFoldSum(7, empty, b), 0);

  // Number IEEE-754 strict parity (NaN, -0.0, +/-Inf)
  let na = vec![f64::NAN, -0.0, f64::INFINITY, f64::NEG_INFINITY, 1.5, -2.25];
  let nb = vec![1.0, -0.0, 2.0, -3.0, 0.5, 4.0];
  let zn = ZipMod_zipNumCpu(crate::mk_number_array(na.clone()), crate::mk_number_array(nb.clone()));
  match purust_core::IntItemsRef::from(&zn) {
    purust_core::IntItemsRef::Numbers(s) => {
      assert_eq!(s.len(), na.len());
      for i in 0..na.len() {
        let mut v = na[i];
        for _ in 0..16 { v = v * 0.5 + nb[i]; }
        if v.is_nan() { assert!(s[i].is_nan()); } else { assert_eq!(s[i].to_bits(), v.to_bits()); }
      }
    }
    _ => panic!("expected Numbers"),
  }
  // Generic (Any-typed) fused foldl (+) 0 (zipWith (+) ...) emits Numbers arm with f64 __zf_y
  assert_eq!(ZipMod_zipFoldAny(crate::mk_int32_array(vec![1, 2, 3]), crate::mk_int32_array(vec![10, 20, 30])), 66);
  println!("PHASE91_OK");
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
      assert.match(r3.stdout, /PHASE91_OK/);
    } finally {
      rmSync(dir, { recursive: true, force: true });
    }
  });
}
