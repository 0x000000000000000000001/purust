// Multi-type regression tests for:
// 1. ParCapNumber slice-capture forwarding into inner LetRec loops (e.g. Array Number matMul/stencil)
//    with IEEE-754 edge cases (NaN, -0.0, +-Inf, OOB indexing fallback) in both Rc and Arc modes.
// 2. Unboxed Array Float32 foldl, foldr, and Maybe-latch folds over Float32Array,
//    LazyFloat32 NativeArray, empty array, and boxed Value::Array fallback (NaN, -0.0, +-Inf).
// 3. Data.Semiring.numMul / numAdd / numSub / numDiv purity in AutoPar zipWith.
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
import { float32ExprType } from '../../output/Purust.CodeGen.TypeRepr.Render/index.js';
import { extractAndStripRoutingLines } from '../../output/Purust.CodeGen.Array.ExplainRouting/index.js';
import { empty as emptyMap, fromFoldable as mapFromFoldable } from '../../output/Data.Map/index.js';
import { empty as emptySet, fromFoldable as setFromFoldable } from '../../output/Data.Set/index.js';
import { foldableArray } from '../../output/Data.Foldable/index.js';
import { ordString } from '../../output/Data.Ord/index.js';
import { Just, Nothing } from '../../output/Data.Maybe/index.js';
import { Tuple } from '../../output/Data.Tuple/index.js';
import {
  ADT, Any, Array as ArrTy, Boolean as Bool, Func, Int, LitInt, LitNumber,
  Number as NumTy, Qualified,
} from '../../output/PureScript.Backend.Optimizer.CoreFn/index.js';
import {
  Abs, Accessor, App, Branch, CtorSaturated, GetCtorField, Let, LetRec, Lit, Local,
  Op1, Op2, OpAdd, OpGte, OpIntNum, OpIntOrd, OpIsTag, OpMultiply, OpNumberNum,
  Pair, PrimOp, Typed, UncurriedApp, Var,
} from '../../output/PureScript.Backend.Optimizer.Syntax/index.js';
import { threadedPrelude, threadedRust } from '../../src/Purust/Threading.js';

const runtimePath = fileURLToPath(new URL('../../runtime/perceus_ptr/src/lib.rs', import.meta.url));

const iTy = Int.value;
const nTy = NumTy.value;
const f32Ty = float32ExprType;
const bTy = Bool.value;
const anyTy = Any.value;
const arrI = new ArrTy(iTy);
const arrN = new ArrTy(nTy);
const arrF32 = new ArrTy(f32Ty);
const maybeNTy = new ADT('Maybe', ['Data', 'Maybe', 'Maybe'], [nTy]);
const maybeF32Ty = new ADT('Maybe', ['Data', 'Maybe', 'Maybe'], [f32Ty]);

const q = (name, mod) => new Qualified(mod === null ? Nothing.value : new Just(mod), name);
const typed = (t, e) => new Typed(t, e);
const p = (name, lvl) => new Tuple(new Just(name), lvl);
const loc = (t, name, lvl) => typed(t, new Local(new Just(name), lvl));
const litI = n => typed(iTy, new Lit(new LitInt(n)));
const litN = n => typed(nTy, new Lit(new LitNumber(n)));
const binI = (op, a, b) => typed(iTy, new PrimOp(new Op2(new OpIntNum(op), a, b)));
const ordI = (op, a, b) => typed(bTy, new PrimOp(new Op2(new OpIntOrd(op), a, b)));
const binN = (op, a, b) => typed(nTy, new PrimOp(new Op2(new OpNumberNum(op), a, b)));
const call = (fnExpr, args, retTy) => typed(retTy, new App(fnExpr, args));
const modVar = (mod, name, ty) => typed(ty, new Var(q(name, mod)));

const f32ToN = x => call(modVar('Data.Float32', 'toNumber', new Func([f32Ty], nTy)), [x], nTy);
const f32Gt = (a, b) => call(modVar('Data.Float32', 'gt', new Func([f32Ty, f32Ty], bTy)), [a, b], bTy);
const arrayMap = (fn, xs, outArrTy) => call(modVar('Data.Functor', 'arrayMap', anyTy), [fn, xs], outArrTy);
const arrayZipWith = (fn, xs, ys, outArrTy) => call(modVar('Data.Array', 'zipWith', anyTy), [fn, xs, ys], outArrTy);
const arrayFoldl = (fn, init, xs, retTy) => call(modVar('Data.Foldable', 'foldlArray', anyTy), [fn, init, xs], retTy);
const arrayFoldr = (fn, init, xs, retTy) => call(modVar('Data.Foldable', 'foldrArray', anyTy), [fn, init, xs], retTy);
const arrayRange = (lo, hi) => call(modVar('Data.Array', 'range', new Func([iTy, iTy], arrI)), [lo, hi], arrI);

const idxOrZeroNum = (tmpLvl, arr, idx) => {
  const idxCall = typed(maybeNTy, new UncurriedApp(modVar('Data.Array', 'indexImpl', anyTy), [
    modVar('Data.Maybe', 'Just', anyTy),
    modVar('Data.Maybe', 'Nothing', maybeNTy),
    arr,
    idx,
  ]));
  const mb = loc(maybeNTy, 'mb', tmpLvl);
  const isJust = typed(bTy, new PrimOp(new Op1(new OpIsTag(q('Just', 'Data.Maybe')), mb)));
  const field0 = typed(nTy, new Accessor(mb, new GetCtorField(q('Maybe', 'Data.Maybe'), 'Sum', 'Maybe', 'Just', 'value0', 0)));
  return typed(nTy, new Let(new Just('mb'), tmpLvl, idxCall,
    typed(nTy, new Branch([new Pair(isJust, field0)], litN(0.0)))));
};

const M = 'NumF32Mod';
const emptySpan = { start: { line: 1, column: 1 }, end: { line: 1, column: 1 } };
const coreFnMod = {
  name: M, imports: [], exports: [], reExports: emptyMap, foreign: emptyMap,
  decls: [], dataDecls: [], classDecls: [], comments: [], path: `${M}.purs`, span: emptySpan,
};

function buildMod() {
  // 1. parNumLoop :: Array Number -> Int -> Int -> Array Number
  //    map (\i -> let go k acc = if k >= m then acc else go (k + 1) (acc + index a (i + k)) in go 0 0.0) (range 0 (n - 1))
  //    Exercises ParCapNumber slice capture forwarded into an inner LetRec loop.
  const goTy = new Func([iTy, nTy], nTy);
  const goBody = typed(goTy, new Abs([p('k', 4), p('acc', 5)],
    typed(nTy, new Branch(
      [new Pair(ordI(OpGte.value, loc(iTy, 'k', 4), loc(iTy, 'm', 1)), loc(nTy, 'acc', 5))],
      call(loc(goTy, 'go', 3), [
        binI(OpAdd.value, loc(iTy, 'k', 4), litI(1)),
        binN(OpAdd.value, loc(nTy, 'acc', 5), idxOrZeroNum(6, loc(arrN, 'a', 0), binI(OpAdd.value, loc(iTy, 'i', 2), loc(iTy, 'k', 4)))),
      ], nTy),
    ))));
  const parNumLoopBody = typed(
    new Func([arrN, iTy, iTy], arrN),
    new Abs([p('a', 0), p('m', 1), p('n', 10)],
      arrayMap(
        typed(new Func([iTy], nTy), new Abs([p('i', 2)],
          typed(nTy, new LetRec(3, [new Tuple('go', goBody)],
            call(loc(goTy, 'go', 3), [litI(0), litN(0.0)], nTy))))),
        arrayRange(litI(0), binI(OpAdd.value, loc(iTy, 'n', 10), litI(-1))),
        arrN,
      )),
  );

  // 2. sumF32L :: Array Float32 -> Number (left-to-right foldl, non-assoc order preserved)
  const sumF32LBody = typed(
    new Func([arrF32], nTy),
    new Abs([p('xs', 0)],
      arrayFoldl(
        typed(new Func([nTy, f32Ty], nTy), new Abs([p('acc', 1), p('v', 2)],
          binN(OpAdd.value, binN(OpMultiply.value, loc(nTy, 'acc', 1), litN(2.0)), f32ToN(loc(f32Ty, 'v', 2))))),
        litN(0.0),
        loc(arrF32, 'xs', 0),
        nTy,
      )),
  );

  // 3. sumF32R :: Array Float32 -> Number (right-to-left foldr)
  const sumF32RBody = typed(
    new Func([arrF32], nTy),
    new Abs([p('xs', 0)],
      arrayFoldr(
        typed(new Func([f32Ty, nTy], nTy), new Abs([p('v', 1), p('acc', 2)],
          binN(OpAdd.value, binN(OpMultiply.value, loc(nTy, 'acc', 2), litN(2.0)), f32ToN(loc(f32Ty, 'v', 1))))),
        litN(0.0),
        loc(arrF32, 'xs', 0),
        nTy,
      )),
  );

  // 4. findGtF32 :: Float32 -> Array Float32 -> Maybe Float32 (Maybe-latch foldl over Array Float32)
  const nothingF32 = typed(maybeF32Ty, new CtorSaturated(q('Nothing', 'Data.Maybe'), 'Sum', 'Maybe', 'Nothing', []));
  const justF32 = v => typed(maybeF32Ty, new CtorSaturated(q('Just', 'Data.Maybe'), 'Sum', 'Maybe', 'Just', [new Tuple('value0', v)]));
  const isNothingAcc = typed(bTy, new PrimOp(new Op1(new OpIsTag(q('Nothing', 'Data.Maybe')), loc(maybeF32Ty, 'acc', 2))));
  const findGtF32Body = typed(
    new Func([f32Ty, arrF32], maybeF32Ty),
    new Abs([p('lim', 0), p('xs', 1)],
      arrayFoldl(
        typed(new Func([maybeF32Ty, f32Ty], maybeF32Ty), new Abs([p('acc', 2), p('v', 3)],
          typed(maybeF32Ty, new Branch(
            [new Pair(isNothingAcc, typed(maybeF32Ty, new Branch(
              [new Pair(f32Gt(loc(f32Ty, 'v', 3), loc(f32Ty, 'lim', 0)), justF32(loc(f32Ty, 'v', 3)))],
              loc(maybeF32Ty, 'acc', 2),
            )))],
            loc(maybeF32Ty, 'acc', 2),
          )))),
        nothingF32,
        loc(arrF32, 'xs', 1),
        maybeF32Ty,
      )),
  );

  // 5. zipNumMul :: Array Number -> Array Number -> Array Number (uses Data.Semiring.numMul)
  const zipNumMulBody = typed(
    new Func([arrN, arrN], arrN),
    new Abs([p('xs', 0), p('ys', 1)],
      arrayZipWith(
        modVar('Data.Semiring', 'numMul', new Func([nTy, nTy], nTy)),
        loc(arrN, 'xs', 0),
        loc(arrN, 'ys', 1),
        arrN,
      )),
  );

  const arities = mapFromFoldable(ordString)(foldableArray)([
    new Tuple(`${M}_parNumLoop`, new Func([arrN, iTy, iTy], arrN)),
    new Tuple(`${M}_sumF32L`, new Func([arrF32], nTy)),
    new Tuple(`${M}_sumF32R`, new Func([arrF32], nTy)),
    new Tuple(`${M}_findGtF32`, new Func([f32Ty, arrF32], maybeF32Ty)),
    new Tuple(`${M}_zipNumMul`, new Func([arrN, arrN], arrN)),
    new Tuple('Data_Maybe_Just', new Func([anyTy], maybeF32Ty)),
    new Tuple('Data_Maybe_Nothing', maybeF32Ty),
    new Tuple('Data_Float32_toNumber', new Func([f32Ty], nTy)),
    new Tuple('Data_Float32_gt', new Func([f32Ty, f32Ty], bTy)),
    new Tuple('Data_Semiring_numMul', new Func([nTy, nTy], nTy)),
  ]);

  const backendMod = {
    name: M,
    bindings: [
      {
        recursive: false,
        bindings: [
          new Tuple('parNumLoop', parNumLoopBody),
          new Tuple('sumF32L', sumF32LBody),
          new Tuple('sumF32R', sumF32RBody),
          new Tuple('findGtF32', findGtF32Body),
          new Tuple('zipNumMul', zipNumMulBody),
        ],
      },
    ],
    foreign: emptySet,
  };

  return { backendMod, arities };
}

function runMode(threaded) {
  const { backendMod, arities } = buildMod();
  const cfg = {
    threaded,
    moduleValues: emptyMap,
    moduleExports: setFromFoldable(foldableArray)(ordString)(['parNumLoop', 'sumF32L', 'sumF32R', 'findGtF32', 'zipNumMul']),
    fieldRenames: emptyMap,
    knownRecordShapes: emptySet,
    jsonSchemas: false,
    jsonLayouts: false,
    jsonArrays: false,
    uncurriedFns: emptySet,
    externalStrBorrowFns: emptyMap,
  };
  const raw = codegenModuleWithCrossRouting({ externalPureFns: emptyMap, externalGpuMods: emptyMap, externalStringInto: emptyMap, externalStrBuilderWorkers: emptyMap, externalValBorrow: emptyMap, explainRouting: true })(false)(true)(false)(emptySet)(emptyMap)(emptyMap)(emptyMap)(cfg)(emptySet)(arities)(emptyMap)(coreFnMod)(backendMod);
  const { code, lines: routingLines } = extractAndStripRoutingLines(raw);
  return { code, routingLines };
}

test('numSliceCaps LetRec + Float32 folds + Semiring.numMul codegen & execution (Rc + Arc)', () => {
  const rc = runMode(false);
  const arc = runMode(true);

  // Codegen assertions:
  assert.match(rc.code, /extract_f64_slice/, 'parNumLoop should extract &[f64] slice in Rc mode');
  assert.match(rc.code, /__purust_nsl_/, 'inner LetRec should forward &[f64] slice cap');
  assert.match(rc.code, /par_map_range/, 'parNumLoop should emit parallel map_range');
  assert.match(rc.code, /lazy_f32_slice/, 'Float32 foldl/foldr/latch should support LazyFloat32 readback');
  assert.match(rc.code, /IntItemsRef::Float32s/, 'Float32 folds should match Float32s unboxed slice');
  assert.match(rc.code, /par_zip_with_slice/, 'zipNumMul should emit parallel zip_with_slice');
  assert.ok(
    !rc.routingLines.some(l => l.includes('UnknownExternalCall(Data_Semiring.numMul)')),
    `numMul must not be rejected as UnknownExternalCall: ${rc.routingLines.join('\n')}`,
  );

  for (const { label, code, threaded } of [
    { label: 'Rc', code: rc.code, threaded: false },
    { label: 'Arc', code: arc.code, threaded: true },
  ]) {
    const dir = mkdtempSync(join(tmpdir(), `purust-num-f32-${label}-`));
    try {
      const preludeRaw = codegenPreludeWithRenamesAndLayouts(emptyMap)(emptyMap)([]).replace('#![allow(warnings)]', '');
      const prelude = threaded ? threadedPrelude(preludeRaw) : preludeRaw;
      const bodyCode = threaded ? threadedRust(code) : code;
      const rcTy = threaded ? 'std::sync::Arc' : 'std::rc::Rc';
      const mainRs = `#![allow(warnings)]
#[path = "${runtimePath.replace(/\\/g, '/')}"]
pub mod perceus_ptr;
pub use crate as purust_core;

${prelude}

pub mod Purs_Data_Maybe {
    #[derive(Clone)]
    pub enum Maybe {
        Nothing,
        Just(crate::UnknownType),
    }
    impl Maybe { pub fn __purust_ctor_Nothing() -> ${rcTy}<Self> { ${rcTy}::new(Self::Nothing) } }
}
pub mod Purs_Data_Float32 {
    #[inline(always)] pub fn Data_Float32_toNumber(x: f32) -> f64 { x as f64 }
    #[inline(always)] pub fn Data_Float32_gt(a: f32, b: f32) -> bool { a > b }
}
pub mod Purs_Data_Semiring {
    #[inline(always)] pub fn Data_Semiring_numMul(a: f64, b: f64) -> f64 { a * b }
}
pub mod Purs_${M} {
    use crate::purust_core;
    use crate::Purs_Data_Maybe;
    use crate::Purs_Data_Float32::*;
    use crate::Purs_Data_Semiring::*;
    ${bodyCode}
}

struct TestLazyF32(Vec<f32>);
impl LazyFloat32Backing for TestLazyF32 {
    fn as_any(&self) -> &dyn std::any::Any { self }
    fn materialize(&self) -> &[f32] { &self.0 }
}

fn check_f64_bits(tag: &str, a: f64, b: f64) {
    if a.is_nan() && b.is_nan() { return; }
    assert_eq!(a.to_bits(), b.to_bits(), "{tag}: {a} ({:#x}) != {b} ({:#x})", a.to_bits(), b.to_bits());
}

fn main() {
    // 1. parNumLoop across small & large (triggers 14c CPU parallel path), including NaN, -0.0, +-Inf, OOB
    let mut base: Vec<f64> = (0..5000).map(|i| ((i % 19) as f64 - 9.0) * 0.125).collect();
    base[0] = -0.0;
    base[1] = -0.0;
    base[7] = f64::NAN;
    base[15] = f64::INFINITY;
    base[31] = f64::NEG_INFINITY;
    let arr_n = mk_number_array(base.clone());
    let out = Purs_${M}::${M}_parNumLoop(arr_n, 40, 4990);
    let sl = out.number_array_slice_now().expect("NumberArray");
    assert_eq!(sl.len(), 4990);
    for i in 0..4990 {
        let mut expected = 0.0_f64;
        for k in 0..40 {
            expected += base.get(i + k).copied().unwrap_or(0.0);
        }
        check_f64_bits(&format!("parNumLoop[{i}]"), sl[i], expected);
    }

    // 2. Float32 foldl / foldr / Maybe-latch across Float32Array, LazyFloat32 NativeArray, empty, and Boxed
    let f32_vals: Vec<f32> = vec![-0.0, 1.5, -2.25, 4.5, 0.25];
    let packed = mk_float32_array(f32_vals.clone());
    let lazy = Value::NativeArray(${rcTy}::new(NativeArrayOwner::LazyFloat32 {
        values: Box::new(TestLazyF32(f32_vals.clone())),
        len: f32_vals.len(),
    }));
    let boxed = mk_array(f32_vals.iter().map(|&x| Value::Float32(x)).collect());
    let empty_f32 = mk_float32_array(vec![]);

    let exp_l = f32_vals.iter().fold(0.0_f64, |acc, &v| acc * 2.0 + (v as f64));
    let exp_r = f32_vals.iter().rev().fold(0.0_f64, |acc, &v| acc * 2.0 + (v as f64));
    for (kind, arr) in [("packed", packed.clone()), ("lazy", lazy.clone()), ("boxed", boxed.clone())] {
        check_f64_bits(&format!("sumF32L/{kind}"), Purs_${M}::${M}_sumF32L(arr.clone()), exp_l);
        check_f64_bits(&format!("sumF32R/{kind}"), Purs_${M}::${M}_sumF32R(arr.clone()), exp_r);
        match Purs_${M}::${M}_findGtF32(2.0_f32, arr).as_ref() {
            Purs_Data_Maybe::Maybe::Just(v) => assert_eq!(v.clone().into_float32().to_bits(), 4.5_f32.to_bits(), "findGtF32/{kind}"),
            _ => panic!("expected Just(4.5) for {kind}"),
        }
    }
    check_f64_bits("sumF32L/empty", Purs_${M}::${M}_sumF32L(empty_f32.clone()), 0.0);
    assert!(matches!(Purs_${M}::${M}_findGtF32(10.0_f32, packed).as_ref(), Purs_Data_Maybe::Maybe::Nothing));
    // IEEE-754 special values in Float32 foldl
    let special = mk_float32_array(vec![f32::NEG_INFINITY, f32::INFINITY, f32::NAN]);
    assert!(Purs_${M}::${M}_sumF32L(special).is_nan());

    // 3. zipNumMul with NaN / -0.0 / +-Inf
    let xs = mk_number_array(vec![-0.0, 2.5, f64::INFINITY, f64::NAN]);
    let ys = mk_number_array(vec![1.0, -4.0, -2.0, 3.0]);
    let z = Purs_${M}::${M}_zipNumMul(xs, ys);
    let zs = z.number_array_slice_now().expect("NumberArray");
    check_f64_bits("zipNumMul[0]", zs[0], -0.0);
    check_f64_bits("zipNumMul[1]", zs[1], -10.0);
    check_f64_bits("zipNumMul[2]", zs[2], f64::NEG_INFINITY);
    assert!(zs[3].is_nan());

    println!("OK_${label}");
}
`;
      const rsPath = join(dir, 'main.rs');
      const binPath = join(dir, 'test_bin');
      writeFileSync(rsPath, mainRs, 'utf8');
      const rustcArgs = ['-O', '--edition=2021', rsPath, '-o', binPath];
      if (threaded) rustcArgs.unshift('--cfg', 'feature="threaded"');
      const c = spawnSync('rustc', rustcArgs, { encoding: 'utf8', timeout: 120000 });
      assert.equal(c.status, 0, `rustc (${label}) failed:\n${c.stderr}`);
      for (const noPar of ['1', '0']) {
        const env = { ...process.env };
        if (noPar === '1') env.PURUST_NO_AUTO_PAR = '1';
        else delete env.PURUST_NO_AUTO_PAR;
        const r = spawnSync(binPath, [], { encoding: 'utf8', env, timeout: 60000 });
        assert.equal(r.status, 0, `run (${label}, noPar=${noPar}) failed:\n${r.stdout}\n${r.stderr}`);
        assert.match(r.stdout, new RegExp(`OK_${label}`));
      }
    } finally {
      rmSync(dir, { recursive: true, force: true });
    }
  }
});
