// Phase 9.6: 64x64 register-tiled `var<workgroup>` MatMul (normal & transposed B)
// and 3-tier shared-memory atomic histograms (`foldl + Array.modifyAt` unweighted & weighted,
// and imperative `ST.run + STArray.modify`) under both Rc and Arc, plus `--no-gpu`.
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
import { empty as emptyMap, fromFoldable as mapFromFoldable } from '../../output/Data.Map/index.js';
import { empty as emptySet, fromFoldable as setFromFoldable } from '../../output/Data.Set/index.js';
import { foldableArray } from '../../output/Data.Foldable/index.js';
import { ordString } from '../../output/Data.Ord/index.js';
import { Just, Nothing } from '../../output/Data.Maybe/index.js';
import { Tuple } from '../../output/Data.Tuple/index.js';
import {
  Any, Array as ArrTy, Boolean as Bool, Func, Int, LitInt, Qualified,
} from '../../output/PureScript.Backend.Optimizer.CoreFn/index.js';
import {
  Abs, App, Branch, EffectBind, EffectDefer, Let, LetRec, Lit, Local,
  Op2, OpAdd, OpDivide, OpEq, OpGte, OpIntBitAnd, OpIntBitXor, OpIntNum,
  OpIntOrd, OpLte, OpMod, OpMultiply, OpSubtract, Pair, PrimOp, Typed,
  UncurriedApp, UncurriedEffectApp, Var,
} from '../../output/PureScript.Backend.Optimizer.Syntax/index.js';
import { threadedPrelude, threadedRust } from '../../src/Purust/Threading.js';

const runtimePath = fileURLToPath(new URL('../../runtime/perceus_ptr/src/lib.rs', import.meta.url));

const iTy = Int.value;
const bTy = Bool.value;
const anyTy = Any.value;
const arrI = new ArrTy(iTy);

const q = (name, mod) => new Qualified(mod === null ? Nothing.value : new Just(mod), name);
const typed = (t, e) => new Typed(t, e);
const p = (name, lvl) => new Tuple(new Just(name), lvl);
const loc = (t, name, lvl) => typed(t, new Local(new Just(name), lvl));
const litI = n => typed(iTy, new Lit(new LitInt(n)));
const binI = (op, a, b) => typed(iTy, new PrimOp(new Op2(new OpIntNum(op), a, b)));
const bitI = (op, a, b) => typed(iTy, new PrimOp(new Op2(op, a, b)));
const cmpI = (op, a, b) => typed(bTy, new PrimOp(new Op2(new OpIntOrd(op), a, b)));
const call = (fnExpr, args, retTy) => typed(retTy, new App(fnExpr, args));
const modVar = (mod, name, ty) => typed(ty, new Var(q(name, mod)));

function buildModule() {
  const M = 'TileHistMod';

  const arrIdx = (arr, idx) => typed(anyTy, new UncurriedApp(
    modVar('Data.Array', 'indexImpl', anyTy),
    [modVar('Data.Maybe', 'Just', anyTy), modVar('Data.Maybe', 'Nothing', anyTy), arr, idx],
  ));
  const fromMaybe0 = opt => call(modVar('Data.Maybe', 'fromMaybe', anyTy), [litI(0), opt], iTy);

  function mkMatMul(transposeB, baseLvl) {
    const m = loc(iTy, 'm', baseLvl);
    const k = loc(iTy, 'k', baseLvl + 1);
    const n = loc(iTy, 'n', baseLvl + 2);
    const a = loc(arrI, 'a', baseLvl + 3);
    const b = loc(arrI, 'b', baseLvl + 4);
    const idx = loc(iTy, 'idx', baseLvl + 5);
    const r = loc(iTy, 'r', baseLvl + 6);
    const c = loc(iTy, 'c', baseLvl + 7);
    const goVar = loc(anyTy, 'go', baseLvl + 8);
    const j = loc(iTy, 'j', baseLvl + 9);
    const acc = loc(iTy, 'acc', baseLvl + 10);

    const idxA = binI(OpAdd.value, binI(OpMultiply.value, r, k), j);
    const idxB = transposeB
      ? binI(OpAdd.value, binI(OpMultiply.value, c, k), j)
      : binI(OpAdd.value, binI(OpMultiply.value, j, n), c);
    const av = fromMaybe0(arrIdx(a, idxA));
    const bv = fromMaybe0(arrIdx(b, idxB));
    const stepCall = call(goVar, [
      binI(OpAdd.value, j, litI(1)),
      binI(OpAdd.value, acc, binI(OpMultiply.value, av, bv)),
    ], iTy);
    const goBody = typed(iTy, new Branch([new Pair(cmpI(OpGte.value, j, k), acc)], stepCall));
    const goFn = typed(new Func([iTy, iTy], iTy), new Abs([p('j', baseLvl + 9), p('acc', baseLvl + 10)], goBody));
    const cellBody = typed(iTy, new Let(new Just('r'), baseLvl + 6, binI(OpDivide.value, idx, n),
      typed(iTy, new Let(new Just('c'), baseLvl + 7, binI(OpMod.value, idx, n),
        typed(iTy, new LetRec(baseLvl + 8, [new Tuple('go', goFn)], call(goVar, [litI(0), litI(0)], iTy)))))));
    const cellFn = typed(new Func([iTy], iTy), new Abs([p('idx', baseLvl + 5)], cellBody));
    const hi = binI(OpSubtract.value, binI(OpMultiply.value, m, n), litI(1));
    const rng = call(modVar('Data.Array', 'range', anyTy), [litI(0), hi], arrI);
    return typed(
      new Func([iTy, iTy, iTy, arrI, arrI], arrI),
      new Abs([p('m', baseLvl), p('k', baseLvl + 1), p('n', baseLvl + 2), p('a', baseLvl + 3), p('b', baseLvl + 4)],
        call(modVar('Data.Functor', 'arrayMap', anyTy), [cellFn, rng], arrI)),
    );
  }

  // Heavy pure 8-round hash loop so GPU cost threshold is comfortably cleared
  function mkHashExpr(xExpr, baseLvl) {
    const hGoTy = new Func([iTy, iTy], iTy);
    const hGo = loc(hGoTy, 'hgo', baseLvl);
    const r = loc(iTy, 'r', baseLvl + 1);
    const v = loc(iTy, 'v', baseLvl + 2);
    const nextV = bitI(OpIntBitXor.value, binI(OpAdd.value, binI(OpMultiply.value, v, litI(13)), litI(17)), litI(0x55));
    const body = typed(iTy, new Branch(
      [new Pair(cmpI(OpLte.value, r, litI(0)), v)],
      call(hGo, [binI(OpSubtract.value, r, litI(1)), nextV], iTy),
    ));
    const fn = typed(hGoTy, new Abs([p('r', baseLvl + 1), p('v', baseLvl + 2)], body));
    return typed(iTy, new LetRec(baseLvl, [new Tuple('hgo', fn)], call(hGo, [litI(8), xExpr], iTy)));
  }

  // Bucket with OOB -1 and 999 values
  function mkBucketExpr(hExpr) {
    return typed(iTy, new Branch([
      new Pair(cmpI(OpEq.value, bitI(OpIntBitAnd.value, hExpr, litI(31)), litI(0)), litI(-1)),
      new Pair(cmpI(OpEq.value, bitI(OpIntBitAnd.value, hExpr, litI(31)), litI(1)), litI(999)),
    ], bitI(OpIntBitAnd.value, hExpr, litI(63))));
  }

  const replicate0 = nbExpr => typed(arrI, new UncurriedApp(modVar('Data.Array', 'replicateImpl', anyTy), [nbExpr, litI(0)]));

  // Form 1a: functional foldl + Array.modifyAt (unweighted)
  const histFold = (() => {
    const nb = loc(iTy, 'nb', 100);
    const xs = loc(arrI, 'xs', 101);
    const acc = loc(arrI, 'acc', 102);
    const x = loc(iTy, 'x', 103);
    const h = loc(iTy, 'h', 104);
    const b = loc(iTy, 'b', 105);
    const c = loc(iTy, 'c', 106);
    const incFn = typed(new Func([iTy], iTy), new Abs([p('c', 106)], binI(OpAdd.value, c, litI(1))));
    const step = typed(arrI, new Let(new Just('h'), 104, mkHashExpr(x, 110),
      typed(arrI, new Let(new Just('b'), 105, mkBucketExpr(h),
        call(modVar('Data.Maybe', 'fromMaybe', anyTy), [
          acc,
          call(modVar('Data.Array', 'modifyAt', anyTy), [b, incFn, acc], anyTy),
        ], arrI)))));
    const foldFn = typed(new Func([arrI, iTy], arrI), new Abs([p('acc', 102), p('x', 103)], step));
    return typed(new Func([iTy, arrI], arrI), new Abs([p('nb', 100), p('xs', 101)],
      call(modVar('Data.Foldable', 'foldlArray', anyTy), [foldFn, replicate0(nb), xs], arrI)));
  })();

  // Form 1b: functional foldl + Array.modifyAt (weighted with negative weights)
  const histFoldWeighted = (() => {
    const nb = loc(iTy, 'nb', 200);
    const xs = loc(arrI, 'xs', 201);
    const acc = loc(arrI, 'acc', 202);
    const x = loc(iTy, 'x', 203);
    const h = loc(iTy, 'h', 204);
    const b = loc(iTy, 'b', 205);
    const w = loc(iTy, 'w', 206);
    const c = loc(iTy, 'c', 207);
    const wExpr = typed(iTy, new Branch([new Pair(cmpI(OpEq.value, bitI(OpIntBitAnd.value, h, litI(1)), litI(0)), litI(3))], litI(-2)));
    const addW = typed(new Func([iTy], iTy), new Abs([p('c', 207)], binI(OpAdd.value, c, w)));
    const step = typed(arrI, new Let(new Just('h'), 204, mkHashExpr(x, 210),
      typed(arrI, new Let(new Just('b'), 205, bitI(OpIntBitAnd.value, h, litI(127)),
        typed(arrI, new Let(new Just('w'), 206, wExpr,
          call(modVar('Data.Maybe', 'fromMaybe', anyTy), [
            acc,
            call(modVar('Data.Array', 'modifyAt', anyTy), [b, addW, acc], anyTy),
          ], arrI)))))));
    const foldFn = typed(new Func([arrI, iTy], arrI), new Abs([p('acc', 202), p('x', 203)], step));
    return typed(new Func([iTy, arrI], arrI), new Abs([p('nb', 200), p('xs', 201)],
      call(modVar('Data.Foldable', 'foldlArray', anyTy), [foldFn, replicate0(nb), xs], arrI)));
  })();

  // Form 2: imperative ST.run + STArray.unsafeThaw + ST.foreach + STArray.modify + unsafeFreeze
  const histST = (() => {
    const nb = loc(iTy, 'nb', 300);
    const xs = loc(arrI, 'xs', 301);
    const rep = loc(arrI, 'rep', 302);
    const arr = loc(anyTy, 'arr', 303);
    const x = loc(iTy, 'x', 304);
    const h = loc(iTy, 'h', 305);
    const b = loc(iTy, 'b', 306);
    const c = loc(iTy, 'c', 307);
    const incFn = typed(new Func([iTy], iTy), new Abs([p('c', 307)], binI(OpAdd.value, c, litI(1))));
    const modCall = call(modVar('Data.Functor', 'void', anyTy), [
      modVar('Control.Monad.ST.Internal', 'functorST', anyTy),
      call(modVar('Data.Array.ST', 'modify', anyTy), [b, incFn, arr], anyTy),
    ], anyTy);
    const cbBody = typed(anyTy, new EffectDefer(
      typed(anyTy, new Let(new Just('h'), 305, mkHashExpr(x, 310),
        typed(anyTy, new Let(new Just('b'), 306, mkBucketExpr(h), modCall)))),
    ));
    const cb = typed(anyTy, new Abs([p('x', 304)], cbBody));
    const stAction = typed(anyTy, new EffectDefer(
      typed(anyTy, new Let(new Just('rep'), 302, replicate0(nb),
        typed(anyTy, new EffectBind(new Just('arr'), 303,
          typed(anyTy, new UncurriedEffectApp(modVar('Data.Array.ST', 'unsafeThawImpl', anyTy), [rep])),
          typed(anyTy, new EffectBind(Nothing.value, 308,
            typed(anyTy, new UncurriedEffectApp(modVar('Control.Monad.ST.Internal', 'foreach', anyTy), [xs, cb])),
            typed(anyTy, new UncurriedEffectApp(modVar('Data.Array.ST', 'unsafeFreezeImpl', anyTy), [arr])))))))),
    ));
    return typed(new Func([iTy, arrI], arrI), new Abs([p('nb', 300), p('xs', 301)],
      call(modVar('Control.Monad.ST.Internal', 'run', anyTy), [stAction], arrI)));
  })();

  const matMul = mkMatMul(false, 10);
  const matMulT = mkMatMul(true, 40);

  const emptySpan = { start: { line: 1, column: 1 }, end: { line: 1, column: 1 } };
  const exports = ['matMul', 'matMulT', 'histFold', 'histFoldWeighted', 'histST'];
  const coreFnMod = {
    span: emptySpan, name: M, path: 'src/TileHistMod.purs',
    imports: [], exports, reExports: emptyMap, foreign: [], decls: [], dataDecls: [], classDecls: [],
  };
  const backendMod = {
    name: M, comments: [], imports: emptySet, dataTypes: emptyMap,
    bindings: [
      { recursive: false, bindings: [new Tuple('matMul', matMul)] },
      { recursive: false, bindings: [new Tuple('matMulT', matMulT)] },
      { recursive: false, bindings: [new Tuple('histFold', histFold)] },
      { recursive: false, bindings: [new Tuple('histFoldWeighted', histFoldWeighted)] },
      { recursive: false, bindings: [new Tuple('histST', histST)] },
    ],
    exports: setFromFoldable(foldableArray)(ordString)(exports),
    reExports: emptyMap, dataDecls: [], classDecls: [],
    foreign: emptyMap, implementations: emptyMap, directives: emptyMap,
  };
  return { coreFnMod, backendMod, exports };
}

function compileMod({ autoPar = true, autoGpu = true, threaded = false }) {
  const { coreFnMod, backendMod, exports } = buildModule();
  const arities = mapFromFoldable(ordString)(foldableArray)([
    new Tuple('TileHistMod_matMul', new Func([iTy, iTy, iTy, arrI, arrI], arrI)),
    new Tuple('TileHistMod_matMulT', new Func([iTy, iTy, iTy, arrI, arrI], arrI)),
    new Tuple('TileHistMod_histFold', new Func([iTy, arrI], arrI)),
    new Tuple('TileHistMod_histFoldWeighted', new Func([iTy, arrI], arrI)),
    new Tuple('TileHistMod_histST', new Func([iTy, arrI], arrI)),
  ]);
  const cfg = {
    threaded,
    moduleValues: emptyMap,
    moduleExports: setFromFoldable(foldableArray)(ordString)(exports),
    fieldRenames: emptyMap,
    knownRecordShapes: emptySet,
    jsonSchemas: false,
    jsonLayouts: false,
    jsonArrays: false,
    uncurriedFns: emptySet,
    externalStrBorrowFns: emptyMap,
  };
  const crossRouting = { externalPureFns: emptyMap, externalGpuMods: emptyMap, externalStringInto: emptyMap, externalStrBuilderWorkers: emptyMap, externalValBorrow: emptyMap, explainRouting: false };
  return codegenModuleWithCrossRouting(crossRouting)(false)(autoPar)(autoGpu)(emptySet)(emptyMap)(emptyMap)(emptyMap)(cfg)(emptySet)(arities)(emptyMap)(coreFnMod)(backendMod);
}

function fnSlice(code, name) {
  const vb = code.indexOf(`pub fn ${name}__vborrow(`);
  const idx = vb >= 0 ? vb : code.indexOf(`pub fn ${name}(`);
  assert.ok(idx >= 0, `expected ${name}`);
  const next = code.indexOf('\npub fn ', idx + 10);
  return next >= 0 ? code.slice(idx, next) : code.slice(idx);
}

test('Phase 9.6 emits 64x64 tiled MatMul (normal & B^T) and 3-tier shared-atomic histograms (foldl & ST), with clean --no-gpu', () => {
  const code = compileMod({ autoPar: true, autoGpu: true });

  const mm = fnSlice(code, 'TileHistMod_matMul');
  assert.match(mm, /purust_gpu::try_tiled_matmul_i32_resident\("gpu_mm64_/);
  assert.match(mm, /var<workgroup> tile_a: array<i32, 1088>/);
  assert.match(mm, /var<workgroup> tile_b: array<i32, 1040>/);

  const mmt = fnSlice(code, 'TileHistMod_matMulT');
  assert.match(mmt, /purust_gpu::try_tiled_matmul_i32_resident\("gpu_mm64_/);
  const mmId = mm.match(/gpu_mm64_[0-9a-f]+/)?.[0];
  const mmtId = mmt.match(/gpu_mm64_[0-9a-f]+/)?.[0];
  assert.ok(mmId && mmtId && mmId !== mmtId, `expected distinct normal vs transposed MatMul kernel IDs (${mmId} vs ${mmtId})`);

  for (const name of ['TileHistMod_histFold', 'TileHistMod_histFoldWeighted', 'TileHistMod_histST']) {
    const fn = fnSlice(code, name);
    assert.match(fn, /purust_gpu::try_histogram_i32_resident\("gpu_hist_/, `${name} should emit GPU histogram dispatch`);
    assert.match(fn, /var<workgroup> wg_hist: array<atomic<u32>, 256>/, `${name} should emit shared-memory atomic WGSL`);
    assert.match(fn, /purust_core::purust_par::par_histogram_i32_slice/, `${name} should emit 14c CPU parallel histogram tier`);
  }

  const noGpu = compileMod({ autoPar: true, autoGpu: false });
  assert.ok(!noGpu.includes('purust_gpu::'), '--no-gpu must omit all purust_gpu:: calls');
  assert.match(noGpu, /purust_core::purust_par::par_histogram_i32_slice/, '--no-gpu must keep 14c CPU parallel histogram');
});

for (const threaded of [false, true]) {
  test(`Phase 9.6 generated Rust (${threaded ? 'Arc' : 'Rc'}) compiles and matches exact semantics`, () => {
    const code = compileMod({ autoPar: true, autoGpu: true, threaded });
    const rawPrelude = codegenPreludeWithRenamesAndLayouts(emptyMap)(emptyMap)([]);
    const preludeSrc = threaded ? threadedPrelude(rawPrelude) : rawPrelude;
    const bodyRust = (threaded ? threadedRust(code) : code)
      .replace(/^#!\[allow\(warnings\)\]\n?/gm, '')
      .replace(/^#!\[recursion_limit[^\n]*\n?/gm, '')
      .replace(/^use perceus_ptr::PerceusPtr;\n?/gm, '')
      .replace(/^use purust_core::\*;\n?/gm, '')
      .replace(/^use Purs_[^;]+;\n?/gm, '');

    const dir = mkdtempSync(join(tmpdir(), `purust-p96-${threaded ? 'arc' : 'rc'}-`));
    try {
      const mainRs = join(dir, 'main.rs');
      writeFileSync(mainRs, `
#![allow(warnings)]
${preludeSrc}
extern crate self as purust_core;
#[path = ${JSON.stringify(runtimePath)}]
mod perceus_ptr;
pub mod purust_gpu {
    use crate::UnknownType;
    pub fn effective_gpu_min_len(base: usize, _: bool) -> usize { base }
    pub fn is_gpu_resident_i32(_: &UnknownType) -> bool { false }
    pub fn any_cap_is_gpu_resident(_: &[&UnknownType]) -> bool { false }
    pub fn try_tiled_matmul_i32_resident(_: &str, _: &str, _: i64, _: i64, _: i64, _: &UnknownType, _: &UnknownType) -> Option<UnknownType> { None }
    pub fn try_histogram_i32_resident(_: &str, _: &str, _: u32, _: usize, _: &UnknownType, _: Option<&[u8]>) -> Option<UnknownType> { None }
    pub fn try_map_range_i32_resident(_: &str, _: &str, _: u32, _: i64, _: i64, _: bool, _: Option<&[u8]>, _: &[&UnknownType]) -> Option<UnknownType> { None }
}
pub mod Purs_Data_Maybe {
    use crate::*;
    #[derive(Clone)]
    pub enum Maybe { Nothing, Just(UnknownType) }
    pub fn Data_Maybe_Nothing() -> UnknownType { Value::box_shared(${threaded ? 'std::sync::Arc' : 'std::rc::Rc'}::new(Maybe::Nothing)) }
    pub fn Data_Maybe_Just() -> UnknownType {
        Value::Func1(Func1::Static(|v| Value::box_shared(${threaded ? 'std::sync::Arc' : 'std::rc::Rc'}::new(Maybe::Just(v)))))
    }
    pub fn Data_Maybe_fromMaybe() -> UnknownType {
        Value::Func2(Func2::Static(|d, m| {
            match m.into_class_shared::<Maybe>().as_ref() {
                Maybe::Just(v) => v.clone(),
                Maybe::Nothing => d,
            }
        }))
    }
}
pub mod Purs_Data_Array {
    use crate::*;
    pub fn Data_Array_indexImpl() -> Value {
        Value::Func4(Func4::Static(|j, n, arr, idx| {
            let i = idx.unwrap_int();
            if i >= 0 && (i as usize) < arr.array_len() { j.call_func1(arr.array_get(i as usize)) } else { n }
        }))
    }
}
use Purs_Data_Maybe::*;
use Purs_Data_Array::*;
${bodyRust}
fn main() {
    // 1. Rectangular MatMul (5 x 7 x 3), transposed B^T, and truncated B OOB=0
    let (m, k, n) = (5i64, 7i64, 3i64);
    let a_vec: Vec<i32> = (0..(m * k) as i32).map(|i| (i * 11 + 3) & 31).collect();
    let b_vec: Vec<i32> = (0..(k * n) as i32).map(|i| (i * 7 + 5) & 31).collect();
    let b_short: Vec<i32> = b_vec[..(b_vec.len() / 2)].to_vec();
    let c1 = TileHistMod_matMul(m, k, n, mk_int32_array(a_vec.clone()), mk_int32_array(b_vec.clone()));
    let c2 = TileHistMod_matMulT(m, k, n, mk_int32_array(a_vec.clone()), mk_int32_array(b_vec.clone()));
    let c3 = TileHistMod_matMul(m, k, n, mk_int32_array(a_vec.clone()), mk_int32_array(b_short.clone()));
    for r in 0..m as usize {
        for c in 0..n as usize {
            let mut e1 = 0i32;
            let mut e2 = 0i32;
            let mut e3 = 0i32;
            for j in 0..k as usize {
                let av = a_vec[r * k as usize + j];
                e1 = e1.wrapping_add(av.wrapping_mul(b_vec[j * n as usize + c]));
                e2 = e2.wrapping_add(av.wrapping_mul(b_vec[c * k as usize + j]));
                let bv3 = b_short.get(j * n as usize + c).copied().unwrap_or(0);
                e3 = e3.wrapping_add(av.wrapping_mul(bv3));
            }
            assert_eq!(c1.array_get(r * n as usize + c).unwrap_int() as i32, e1);
            assert_eq!(c2.array_get(r * n as usize + c).unwrap_int() as i32, e2);
            assert_eq!(c3.array_get(r * n as usize + c).unwrap_int() as i32, e3);
        }
    }

    // 2. Histograms on both small (1c) and large (14c parallel) inputs
    let hash8 = |mut v: i32| {
        for _ in 0..8 {
            v = v.wrapping_mul(13).wrapping_add(17) ^ 0x55;
        }
        v
    };
    for &len in &[500usize, 120000usize] {
        let xs: Vec<i32> = (0..len as i32).map(|i| i.wrapping_mul(2654435761u32 as i32)).collect();
        let h_fold = TileHistMod_histFold(64, mk_int32_array(xs.clone()));
        let h_st = TileHistMod_histST(64, mk_int32_array(xs.clone()));
        let h_w = TileHistMod_histFoldWeighted(128, mk_int32_array(xs.clone()));
        let mut exp64 = vec![0i32; 64];
        let mut exp128 = vec![0i32; 128];
        for &x in &xs {
            let h = hash8(x);
            let b = if (h & 31) == 0 { -1 } else if (h & 31) == 1 { 999 } else { h & 63 };
            if b >= 0 && (b as usize) < 64 { exp64[b as usize] = exp64[b as usize].wrapping_add(1); }
            let bw = (h & 127) as usize;
            let w = if (h & 1) == 0 { 3i32 } else { -2i32 };
            exp128[bw] = exp128[bw].wrapping_add(w);
        }
        for i in 0..64 {
            assert_eq!(h_fold.array_get(i).unwrap_int() as i32, exp64[i]);
            assert_eq!(h_st.array_get(i).unwrap_int() as i32, exp64[i]);
        }
        for i in 0..128 {
            assert_eq!(h_w.array_get(i).unwrap_int() as i32, exp128[i]);
        }
    }
    println!("PHASE96_OK");
}
`);
      const binPath = join(dir, 'test_bin');
      const rustcArgs = ['--edition=2021', mainRs, '-o', binPath];
      if (threaded) rustcArgs.push('--cfg', 'feature="threaded"');
      const r = spawnSync('rustc', rustcArgs, { encoding: 'utf8' });
      assert.equal(r.status, 0, r.stderr);
      const run = spawnSync(binPath, [], { encoding: 'utf8' });
      assert.equal(run.status, 0, run.stderr);
      assert.equal(run.stdout.trim(), 'PHASE96_OK');
    } finally {
      rmSync(dir, { recursive: true, force: true });
    }
  });
}
