// Phase 11: Honest GPU FP & Hardware Portability
// Tests:
//   11.1 Conditional native SHADER_F64 (never silent f32, light Number stays 0-wgpu, non-assoc fold rejected)
//   11.2 Explicit Data.Float32 (map, chained VRAM residency, range+Array Float32 caps, zipWith, 64x64 tiled MatMul, Rc & Arc)
//   11.3 Dynamic hardware calibration (effective_gpu_min_len, dynamic LetRec trip count, 64MiB/32MiB bounded pools)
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
import { gpuRuntimeCrateLib } from '../../output/Purust.CodeGen.Prelude.GpuRuntime/index.js';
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
  Abs, Accessor, App, Branch, GetCtorField, Let, LetRec, Lit, Local, Op1, Op2, OpAdd, OpArrayLength,
  OpDivide, OpEq, OpGte, OpIntNum, OpIntOrd, OpIsTag, OpLt, OpMod, OpMultiply,
  OpNumberNum, OpSubtract, Pair, PrimOp, Typed, UncurriedApp, Var,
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

const q = (name, mod) => new Qualified(mod === null ? Nothing.value : new Just(mod), name);
const typed = (t, e) => new Typed(t, e);
const p = (name, lvl) => new Tuple(new Just(name), lvl);
const loc = (t, name, lvl) => typed(t, new Local(new Just(name), lvl));
const litI = n => typed(iTy, new Lit(new LitInt(n)));
const litN = n => typed(nTy, new Lit(new LitNumber(n)));
const binI = (op, a, b) => typed(iTy, new PrimOp(new Op2(new OpIntNum(op), a, b)));
const ordI = (op, a, b) => typed(bTy, new PrimOp(new Op2(new OpIntOrd(op), a, b)));
const binN = (op, a, b) => typed(nTy, new PrimOp(new Op2(new OpNumberNum(op), a, b)));
const arrLen = a => typed(iTy, new PrimOp(new Op1(OpArrayLength.value, a)));
const call = (fnExpr, args, retTy) => typed(retTy, new App(fnExpr, args));
const modVar = (mod, name, ty) => typed(ty, new Var(q(name, mod)));

const f32FromN = x => call(modVar('Data.Float32', 'fromNumber', new Func([nTy], f32Ty)), [x], f32Ty);
const f32FromI = x => call(modVar('Data.Float32', 'fromInt', new Func([iTy], f32Ty)), [x], f32Ty);
const f32Add = (a, b) => call(modVar('Data.Float32', 'add', new Func([f32Ty, f32Ty], f32Ty)), [a, b], f32Ty);
const f32Sub = (a, b) => call(modVar('Data.Float32', 'sub', new Func([f32Ty, f32Ty], f32Ty)), [a, b], f32Ty);
const f32Mul = (a, b) => call(modVar('Data.Float32', 'mul', new Func([f32Ty, f32Ty], f32Ty)), [a, b], f32Ty);
const f32Div = (a, b) => call(modVar('Data.Float32', 'div', new Func([f32Ty, f32Ty], f32Ty)), [a, b], f32Ty);
const f32Sqrt = x => call(modVar('Data.Float32', 'sqrt', new Func([f32Ty], f32Ty)), [x], f32Ty);
const f32FloorI = x => call(modVar('Data.Float32', 'floorToInt', new Func([f32Ty], iTy)), [x], iTy);

const arrayMap = (fn, xs, outArrTy) => call(modVar('Data.Functor', 'arrayMap', anyTy), [fn, xs], outArrTy);
const arrayZipWith = (fn, xs, ys, outArrTy) => call(modVar('Data.Array', 'zipWith', anyTy), [fn, xs, ys], outArrTy);
const arrayFoldl = (fn, init, xs, retTy) => call(modVar('Data.Foldable', 'foldlArray', anyTy), [fn, init, xs], retTy);
const arrayRange = (lo, hi) => call(modVar('Data.Array', 'range', new Func([iTy, iTy], arrI)), [lo, hi], arrI);
const maybeF32Ty = new ADT('Data.Maybe.Maybe', ['Data', 'Maybe'], [f32Ty]);
const idxOrZeroF32 = (tmpLvl, arr, idx) => {
  const idxCall = typed(maybeF32Ty, new UncurriedApp(modVar('Data.Array', 'indexImpl', anyTy), [
    modVar('Data.Maybe', 'Just', anyTy),
    modVar('Data.Maybe', 'Nothing', maybeF32Ty),
    arr,
    idx,
  ]));
  const mb = loc(maybeF32Ty, 'mb', tmpLvl);
  const isJust = typed(bTy, new PrimOp(new Op1(new OpIsTag(q('Just', 'Data.Maybe')), mb)));
  const field0 = typed(f32Ty, new Accessor(mb, new GetCtorField(q('Maybe', 'Data.Maybe'), 'Sum', 'Maybe', 'Just', 'value0', 0)));
  return typed(f32Ty, new Let(new Just('mb'), tmpLvl, idxCall,
    typed(f32Ty, new Branch([new Pair(isJust, field0)], f32FromI(litI(0))))));
};

const M = 'FloatMod';

// 11.1: light Number map -> must stay CPU with 0 purust_gpu
const mapNumLight = typed(new Func([arrN], arrN), new Abs([p('xs', 0)],
  arrayMap(
    typed(new Func([nTy], nTy), new Abs([p('x', 1)],
      binN(OpAdd.value, binN(OpMultiply.value, loc(nTy, 'x', 1), litN(0.5)), litN(1.0)))),
    loc(arrN, 'xs', 0), arrN)));

// 11.1: heavy Number loop -> native SHADER_F64 gated by has_shader_f64(), never f32
const mapNumHeavy = typed(new Func([arrN], arrN), new Abs([p('xs', 0)],
  arrayMap(
    typed(new Func([nTy], nTy), new Abs([p('x', 1)],
      typed(nTy, new LetRec(10, [new Tuple('go', typed(new Func([iTy, nTy], nTy),
        new Abs([p('k', 11), p('v', 12)],
          typed(nTy, new Branch([new Pair(ordI(OpEq.value, loc(iTy, 'k', 11), litI(0)), loc(nTy, 'v', 12))],
            call(loc(new Func([iTy, nTy], nTy), 'go', 10), [
              binI(OpSubtract.value, loc(iTy, 'k', 11), litI(1)),
              binN(OpAdd.value, binN(OpMultiply.value, loc(nTy, 'v', 12), litN(0.5)), litN(1.25)),
            ], nTy))))))],
        call(loc(new Func([iTy, nTy], nTy), 'go', 10), [litI(32), loc(nTy, 'x', 1)], nTy))))),
    loc(arrN, 'xs', 0), arrN)));

// 11.1 & 11.2: floating-point foldl (Number and Float32) MUST NEVER go to GPU or parallel fold
const foldNumSum = typed(new Func([arrN], nTy), new Abs([p('xs', 0)],
  arrayFoldl(
    typed(new Func([nTy, nTy], nTy), new Abs([p('acc', 1), p('x', 2)],
      binN(OpAdd.value, loc(nTy, 'acc', 1), loc(nTy, 'x', 2)))),
    litN(0.0), loc(arrN, 'xs', 0), nTy)));

const foldF32Sum = typed(new Func([arrF32], f32Ty), new Abs([p('xs', 0)],
  arrayFoldl(
    typed(new Func([f32Ty, f32Ty], f32Ty), new Abs([p('acc', 1), p('x', 2)],
      f32Add(loc(f32Ty, 'acc', 1), loc(f32Ty, 'x', 2)))),
    f32FromI(litI(0)), loc(arrF32, 'xs', 0), f32Ty)));

// 11.2: Array Float32 heavy map (resident VRAM output) + chained map (res_in)
const f32LoopExpr = (xExpr, baseLvl) =>
  typed(f32Ty, new LetRec(baseLvl, [new Tuple('go', typed(new Func([iTy, f32Ty], f32Ty),
    new Abs([p('k', baseLvl + 1), p('v', baseLvl + 2)],
      typed(f32Ty, new Branch([new Pair(ordI(OpEq.value, loc(iTy, 'k', baseLvl + 1), litI(0)), loc(f32Ty, 'v', baseLvl + 2))],
        call(loc(new Func([iTy, f32Ty], f32Ty), 'go', baseLvl), [
          binI(OpSubtract.value, loc(iTy, 'k', baseLvl + 1), litI(1)),
          f32Add(f32Mul(loc(f32Ty, 'v', baseLvl + 2), f32FromN(litN(0.5))), f32Sqrt(f32Add(f32Mul(xExpr, xExpr), f32FromN(litN(1.0))))),
        ], f32Ty))))))],
    call(loc(new Func([iTy, f32Ty], f32Ty), 'go', baseLvl), [litI(16), xExpr], f32Ty)));

const mapF32Heavy = typed(new Func([arrF32], arrF32), new Abs([p('xs', 0)],
  arrayMap(typed(new Func([f32Ty], f32Ty), new Abs([p('x', 1)], f32LoopExpr(loc(f32Ty, 'x', 1), 20))),
    loc(arrF32, 'xs', 0), arrF32)));

const mapF32ToInt = typed(new Func([arrF32], arrI), new Abs([p('xs', 0)],
  arrayMap(typed(new Func([f32Ty], iTy), new Abs([p('x', 1)], f32FloorI(f32Mul(f32LoopExpr(loc(f32Ty, 'x', 1), 30), f32FromN(litN(1000.0)))))),
    loc(arrF32, 'xs', 0), arrI)));

// 11.2: zipWith Array Float32
const zipF32Heavy = typed(new Func([arrF32, arrF32], arrF32), new Abs([p('xs', 0), p('ys', 1)],
  arrayZipWith(
    typed(new Func([f32Ty, f32Ty], f32Ty), new Abs([p('a', 2), p('b', 3)],
      f32LoopExpr(f32Add(loc(f32Ty, 'a', 2), loc(f32Ty, 'b', 3)), 40))),
    loc(arrF32, 'xs', 0), loc(arrF32, 'ys', 1), arrF32)));

// 11.2 + 11.3: dynamic-bound LetRec map(range) reading Array Float32 capture (nbody-like) -> Array Float32
const rangeDynF32 = typed(new Func([arrF32, iTy], arrF32), new Abs([p('pts', 0), p('n', 1)],
  arrayMap(
    typed(new Func([iTy], f32Ty), new Abs([p('i', 2)],
      typed(f32Ty, new Let(new Just('xi'), 3, idxOrZeroF32(500, loc(arrF32, 'pts', 0), loc(iTy, 'i', 2)),
        typed(f32Ty, new LetRec(50, [new Tuple('go', typed(new Func([iTy, f32Ty], f32Ty),
          new Abs([p('j', 51), p('acc', 52)],
            typed(f32Ty, new Branch([new Pair(ordI(OpGte.value, loc(iTy, 'j', 51), arrLen(loc(arrF32, 'pts', 0))), loc(f32Ty, 'acc', 52))],
              typed(f32Ty, new Let(new Just('d'), 53,
                f32Sub(idxOrZeroF32(501, loc(arrF32, 'pts', 0), loc(iTy, 'j', 51)), loc(f32Ty, 'xi', 3)),
                call(loc(new Func([iTy, f32Ty], f32Ty), 'go', 50), [
                  binI(OpAdd.value, loc(iTy, 'j', 51), litI(1)),
                  f32Add(loc(f32Ty, 'acc', 52), f32Div(loc(f32Ty, 'd', 53), f32Add(f32Mul(loc(f32Ty, 'd', 53), loc(f32Ty, 'd', 53)), f32FromN(litN(0.25))))),
                ], f32Ty))))))))],
          call(loc(new Func([iTy, f32Ty], f32Ty), 'go', 50), [litI(0), f32FromI(litI(0))], f32Ty))))))),
    arrayRange(litI(0), binI(OpSubtract.value, loc(iTy, 'n', 1), litI(1))), arrF32)));

// 11.2: 64x64 tiled FP32 MatMul via map (range 0 (m*n - 1))
const matMulF32 = typed(new Func([arrF32, arrF32, iTy, iTy, iTy], arrF32),
  new Abs([p('a', 0), p('b', 1), p('m', 2), p('k', 3), p('n', 4)],
    arrayMap(
      typed(new Func([iTy], f32Ty), new Abs([p('idx', 5)],
        typed(f32Ty, new Let(new Just('row'), 6, binI(OpDivide.value, loc(iTy, 'idx', 5), loc(iTy, 'n', 4)),
          typed(f32Ty, new Let(new Just('col'), 7, binI(OpMod.value, loc(iTy, 'idx', 5), loc(iTy, 'n', 4)),
            typed(f32Ty, new LetRec(60, [new Tuple('go', typed(new Func([iTy, f32Ty], f32Ty),
              new Abs([p('t', 61), p('acc', 62)],
                typed(f32Ty, new Branch([new Pair(ordI(OpGte.value, loc(iTy, 't', 61), loc(iTy, 'k', 3)), loc(f32Ty, 'acc', 62))],
                  call(loc(new Func([iTy, f32Ty], f32Ty), 'go', 60), [
                    binI(OpAdd.value, loc(iTy, 't', 61), litI(1)),
                    f32Add(loc(f32Ty, 'acc', 62), f32Mul(
                      idxOrZeroF32(600, loc(arrF32, 'a', 0), binI(OpAdd.value, binI(OpMultiply.value, loc(iTy, 'row', 6), loc(iTy, 'k', 3)), loc(iTy, 't', 61))),
                      idxOrZeroF32(601, loc(arrF32, 'b', 1), binI(OpAdd.value, binI(OpMultiply.value, loc(iTy, 't', 61), loc(iTy, 'n', 4)), loc(iTy, 'col', 7))))),
                  ], f32Ty))))))],
              call(loc(new Func([iTy, f32Ty], f32Ty), 'go', 60), [litI(0), f32FromI(litI(0))], f32Ty))))))))),
      arrayRange(litI(0), binI(OpSubtract.value, binI(OpMultiply.value, loc(iTy, 'm', 2), loc(iTy, 'n', 4)), litI(1))),
      arrF32)));

function compileMod({ autoGpu = true, threaded = false, explainRouting = false }) {
  const bindings = [
    { recursive: false, bindings: [new Tuple('mapNumLight', mapNumLight)] },
    { recursive: false, bindings: [new Tuple('mapNumHeavy', mapNumHeavy)] },
    { recursive: false, bindings: [new Tuple('foldNumSum', foldNumSum)] },
    { recursive: false, bindings: [new Tuple('foldF32Sum', foldF32Sum)] },
    { recursive: false, bindings: [new Tuple('mapF32Heavy', mapF32Heavy)] },
    { recursive: false, bindings: [new Tuple('mapF32ToInt', mapF32ToInt)] },
    { recursive: false, bindings: [new Tuple('zipF32Heavy', zipF32Heavy)] },
    { recursive: false, bindings: [new Tuple('rangeDynF32', rangeDynF32)] },
    { recursive: false, bindings: [new Tuple('matMulF32', matMulF32)] },
  ];
  const expNames = [
    'mapNumLight', 'mapNumHeavy', 'foldNumSum', 'foldF32Sum',
    'mapF32Heavy', 'mapF32ToInt', 'zipF32Heavy', 'rangeDynF32', 'matMulF32',
  ];
  const emptySpan = { start: { line: 1, column: 1 }, end: { line: 1, column: 1 } };
  const coreFnMod = {
    span: emptySpan, name: M, path: 'src/FloatMod.purs',
    imports: [], exports: expNames, reExports: emptyMap, foreign: [],
    decls: [], dataDecls: [], classDecls: [],
  };
  const backendMod = {
    name: M, comments: [], imports: emptySet, dataTypes: emptyMap,
    bindings, exports: setFromFoldable(foldableArray)(ordString)(expNames),
    reExports: emptyMap, dataDecls: [], classDecls: [],
    foreign: emptyMap, implementations: emptyMap, directives: emptyMap,
  };
  const arities = mapFromFoldable(ordString)(foldableArray)([
    new Tuple('FloatMod_mapNumLight', new Func([arrN], arrN)),
    new Tuple('FloatMod_mapNumHeavy', new Func([arrN], arrN)),
    new Tuple('FloatMod_foldNumSum', new Func([arrN], nTy)),
    new Tuple('FloatMod_foldF32Sum', new Func([arrF32], f32Ty)),
    new Tuple('FloatMod_mapF32Heavy', new Func([arrF32], arrF32)),
    new Tuple('FloatMod_mapF32ToInt', new Func([arrF32], arrI)),
    new Tuple('FloatMod_zipF32Heavy', new Func([arrF32, arrF32], arrF32)),
    new Tuple('FloatMod_rangeDynF32', new Func([arrF32, iTy], arrF32)),
    new Tuple('FloatMod_matMulF32', new Func([arrF32, arrF32, iTy, iTy, iTy], arrF32)),
    new Tuple('Data_Float32_fromNumber', new Func([nTy], f32Ty)),
    new Tuple('Data_Float32_fromInt', new Func([iTy], f32Ty)),
    new Tuple('Data_Float32_add', new Func([f32Ty, f32Ty], f32Ty)),
    new Tuple('Data_Float32_sub', new Func([f32Ty, f32Ty], f32Ty)),
    new Tuple('Data_Float32_mul', new Func([f32Ty, f32Ty], f32Ty)),
    new Tuple('Data_Float32_div', new Func([f32Ty, f32Ty], f32Ty)),
    new Tuple('Data_Float32_sqrt', new Func([f32Ty], f32Ty)),
    new Tuple('Data_Float32_floorToInt', new Func([f32Ty], iTy)),
  ]);
  const cfg = {
    threaded,
    moduleValues: emptyMap,
    moduleExports: setFromFoldable(foldableArray)(ordString)([
      'mapNumLight', 'mapNumHeavy', 'foldNumSum', 'foldF32Sum',
      'mapF32Heavy', 'mapF32ToInt', 'zipF32Heavy', 'rangeDynF32', 'matMulF32',
    ]),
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

test('Phase 11 structural codegen: SHADER_F64, explicit Data.Float32, dynamic trip bounds, tiled FP32 MatMul, strict rejections', () => {
  const code = compileMod({ autoGpu: true, threaded: false, explainRouting: true });
  const { code: clean } = extractAndStripRoutingLines(code);

  // 11.1: light Number map stays 0-wgpu
  assert.doesNotMatch(fnSlice(clean, 'FloatMod_mapNumLight'), /purust_gpu::/, 'light Number map must emit 0 purust_gpu');

  // 11.1: heavy Number map emits SHADER_F64 native f64, never f32
  const numHeavy = fnSlice(clean, 'FloatMod_mapNumHeavy');
  assert.match(numHeavy, /purust_gpu::has_shader_f64\(\)/);
  assert.match(numHeavy, /purust_gpu::try_map_f64_to_f64\(/);
  assert.match(numHeavy, /array<f64>/);
  assert.doesNotMatch(numHeavy, /try_map_f32|array<f32>/);

  // 11.1 & 11.2: float folds NEVER parallelize on CPU or GPU
  assert.doesNotMatch(fnSlice(clean, 'FloatMod_foldNumSum'), /purust_gpu::|purust_par::/, 'Number foldl must remain strictly sequential');
  assert.doesNotMatch(fnSlice(clean, 'FloatMod_foldF32Sum'), /purust_gpu::|purust_par::/, 'Float32 foldl must remain strictly sequential');

  // 11.2: Data.Float32 map (resident VRAM), map->Int, zipWith, range+caps (dynamic trip), tiled 64x64 MatMul
  const f32Map = fnSlice(clean, 'FloatMod_mapF32Heavy');
  assert.match(f32Map, /purust_gpu::try_map_f32_resident_with_caps\(/);
  assert.match(f32Map, /purust_gpu::try_map_f32_from_native_with_caps\(/);
  assert.match(f32Map, /array<f32>/);
  assert.match(f32Map, /purust_gpu::effective_gpu_min_len\(/);

  const f32ToI = fnSlice(clean, 'FloatMod_mapF32ToInt');
  assert.match(f32ToI, /purust_gpu::try_map_f32_to_i32_resident\(/);

  const f32Zip = fnSlice(clean, 'FloatMod_zipF32Heavy');
  assert.match(f32Zip, /purust_gpu::try_zip_with_f32_resident\(/);
  assert.match(f32Zip, /purust_gpu::either_f32_is_gpu_resident\(/);

  const dynRange = fnSlice(clean, 'FloatMod_rangeDynF32');
  assert.match(dynRange, /purust_gpu::try_map_range_mixed_resident\(/);
  assert.match(dynRange, /as u128\) \* \(/, 'dynamic LetRec trip count must scale GPU dispatch by len * trip');
  assert.match(dynRange, /purust_gpu::effective_gpu_min_len\(/);

  const mmF32 = fnSlice(clean, 'FloatMod_matMulF32');
  assert.match(mmF32, /purust_gpu::try_tiled_matmul_f32_resident\(/);
  assert.match(mmF32, /var<workgroup> tile_a: array<f32,/);
  assert.match(mmF32, /purust_gpu::effective_gpu_min_len\(/);

  // --no-gpu emits zero purust_gpu
  assert.doesNotMatch(compileMod({ autoGpu: false }), /purust_gpu::/);

  // 11.3: bounded VRAM/staging pools & hardware calibration in runtime crate
  assert.match(gpuRuntimeCrateLib, /MAX_STAGING_POOL_BYTES: u64 = 32 \* 1024 \* 1024/);
  assert.match(gpuRuntimeCrateLib, /MAX_STORAGE_POOL_BYTES: u64 = 64 \* 1024 \* 1024/);
  assert.match(gpuRuntimeCrateLib, /PURUST_GPU_DISCRETE_HINT/);
  assert.match(gpuRuntimeCrateLib, /pub fn has_shader_f64\(\)/);
  assert.match(gpuRuntimeCrateLib, /pub fn effective_gpu_min_len\(/);
  assert.match(gpuRuntimeCrateLib, /struct GpuResidentF32/);
  assert.match(gpuRuntimeCrateLib, /LazyFloat32Backing for GpuResidentF32/);
  assert.match(gpuRuntimeCrateLib, /pub fn try_tiled_matmul_f32_resident\(/);
});

for (const threaded of [false, true]) {
  test(`Phase 11 generated Rust (${threaded ? 'Arc' : 'Rc'}) compiles & matches IEEE-754 f64 + f32 exact semantics`, () => {
    const code = compileMod({ autoGpu: true, threaded });
    const rawPrelude = codegenPreludeWithRenamesAndLayouts(emptyMap)(emptyMap)([]);
    const preludeSrc = threaded ? threadedPrelude(rawPrelude) : rawPrelude;
    const bodyRust = (threaded ? threadedRust(code) : code)
      .replace(/^#!\[allow\(warnings\)\]\n?/gm, '')
      .replace(/^#!\[recursion_limit[^\n]*\n?/gm, '')
      .replace(/^use perceus_ptr::PerceusPtr;\n?/gm, '')
      .replace(/^use purust_core::\*;\n?/gm, '')
      .replace(/^use Purs_[^;]+;\n?/gm, '');

    const dir = mkdtempSync(join(tmpdir(), `purust-p11-${threaded ? 'arc' : 'rc'}-`));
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
    pub fn has_shader_f64() -> bool { false }
    pub fn effective_gpu_min_len(base: usize, _: bool) -> usize { base }
    pub fn any_mixed_cap_is_gpu_resident(_: &[(&UnknownType, u8)]) -> bool { false }
    pub fn either_f32_is_gpu_resident(_: &UnknownType, _: &UnknownType) -> bool { false }
    pub fn try_map_f64_to_f64(_: &str, _: &str, _: u32, _: &[f64], _: Option<&[u8]>) -> Option<Vec<f64>> { None }
    pub fn try_map_f32_resident_with_caps(_: &str, _: &str, _: u32, _: &[f32], _: Option<&[u8]>, _: &[(&UnknownType, u8)]) -> Option<UnknownType> { None }
    pub fn try_map_f32_from_native_with_caps(_: &str, _: &str, _: u32, _: &purust_core::NativeArrayOwner, _: Option<&[u8]>, _: &[(&UnknownType, u8)]) -> Option<UnknownType> { None }
    pub fn try_map_f32_to_i32_resident(_: &str, _: &str, _: u32, _: &[f32], _: Option<&[u8]>, _: &[(&UnknownType, u8)]) -> Option<UnknownType> { None }
    pub fn try_zip_with_f32_resident(_: &str, _: &str, _: u32, _: &UnknownType, _: &UnknownType, _: Option<&[u8]>) -> Option<UnknownType> { None }
    pub fn try_map_range_mixed_resident(_: &str, _: &str, _: u32, _: i64, _: i64, _: bool, _: bool, _: Option<&[u8]>, _: &[(&UnknownType, u8)]) -> Option<UnknownType> { None }
    pub fn try_tiled_matmul_f32_resident(_: &str, _: &str, _: i64, _: i64, _: i64, _: &UnknownType, _: &UnknownType) -> Option<UnknownType> { None }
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
        Value::Func4(Func4::Static(|just, nothing, xs, idx| {
            match xs.array_get_opt(idx.unwrap_int()) {
                Some(v) => just.call_func1(v),
                None => nothing,
            }
        }))
    }
}
use Purs_Data_Maybe::*;
use Purs_Data_Array::*;
pub mod Purs_Data_Float32 {
    #[inline(always)] pub fn Data_Float32_fromNumber(x: f64) -> f32 { x as f32 }
    #[inline(always)] pub fn Data_Float32_fromInt(n: i64) -> f32 { (n as i32) as f32 }
    #[inline(always)] pub fn Data_Float32_add(a: f32, b: f32) -> f32 { a + b }
    #[inline(always)] pub fn Data_Float32_sub(a: f32, b: f32) -> f32 { a - b }
    #[inline(always)] pub fn Data_Float32_mul(a: f32, b: f32) -> f32 { a * b }
    #[inline(always)] pub fn Data_Float32_div(a: f32, b: f32) -> f32 { a / b }
    #[inline(always)] pub fn Data_Float32_sqrt(x: f32) -> f32 { x.sqrt() }
    #[inline(always)] pub fn Data_Float32_floorToInt(x: f32) -> i64 { (x.floor() as i32) as i64 }
}
use Purs_Data_Float32::*;
${bodyRust}

fn main() {
    // 1. Strict IEEE-754 Number edge cases (NaN, -0.0, +Inf, -Inf)
    let edge = vec![f64::NAN, -0.0, 0.0, f64::INFINITY, f64::NEG_INFINITY, 1.5, -3.25];
    let out_light = FloatMod_mapNumLight(crate::mk_number_array(edge.clone()));
    let out_heavy = FloatMod_mapNumHeavy(crate::mk_number_array(edge.clone()));
    for (i, &x) in edge.iter().enumerate() {
        let gl = out_light.array_get(i).into_number();
        let el = x * 0.5 + 1.0;
        if el.is_nan() { assert!(gl.is_nan()); } else { assert_eq!(gl.to_bits(), el.to_bits()); }
        let gh = out_heavy.array_get(i).into_number();
        let mut eh = x;
        for _ in 0..32 { eh = eh * 0.5 + 1.25; }
        if eh.is_nan() { assert!(gh.is_nan()); } else { assert_eq!(gh.to_bits(), eh.to_bits()); }
    }

    // 2. Float32 packed arrays, map, zipWith, range+caps, MatMul, sequential foldl
    let f32_in: Vec<f32> = (0..128).map(|i| (i as f32) * 0.25 - 8.0).collect();
    let arr_f = crate::mk_float32_array(f32_in.clone());
    assert_eq!(arr_f.array_len(), 128);
    let mapped = FloatMod_mapF32Heavy(arr_f.clone());
    let to_i = FloatMod_mapF32ToInt(arr_f.clone());
    let zipped = FloatMod_zipF32Heavy(arr_f.clone(), arr_f.clone());
    for (i, &x) in f32_in.iter().enumerate() {
        let mut v = x;
        for _ in 0..16 { v = v * 0.5f32 + (x * x + 1.0f32).sqrt(); }
        assert_eq!(mapped.array_get(i).into_float32().to_bits(), v.to_bits());
        assert_eq!(to_i.array_get(i).unwrap_int(), ((v * 1000.0f32).floor() as i32) as i64);
        let mut zv = x + x;
        let zx = x + x;
        for _ in 0..16 { zv = zv * 0.5f32 + (zx * zx + 1.0f32).sqrt(); }
        assert_eq!(zipped.array_get(i).into_float32().to_bits(), zv.to_bits());
    }

    // 3. rangeDynF32 (nbody-like)
    let pts: Vec<f32> = (0..32).map(|i| (i as f32) * 0.5).collect();
    let dyn_out = FloatMod_rangeDynF32(crate::mk_float32_array(pts.clone()), 32);
    for i in 0..32 {
        let mut acc = 0.0f32;
        for j in 0..32 {
            let d = pts[j] - pts[i];
            acc += d / (d * d + 0.25f32);
        }
        assert_eq!(dyn_out.array_get(i).into_float32().to_bits(), acc.to_bits());
    }

    // 4. Rectangular FP32 MatMul (5 x 7 x 4)
    let a: Vec<f32> = (0..35).map(|i| ((i % 9) as f32) * 0.5 - 2.0).collect();
    let b: Vec<f32> = (0..28).map(|i| ((i % 7) as f32) * 0.25 - 1.0).collect();
    let c = FloatMod_matMulF32(crate::mk_float32_array(a.clone()), crate::mk_float32_array(b.clone()), 5, 7, 4);
    for r in 0..5 {
        for col in 0..4 {
            let mut acc = 0.0f32;
            for t in 0..7 { acc += a[r * 7 + t] * b[t * 4 + col]; }
            assert_eq!(c.array_get(r * 4 + col).into_float32().to_bits(), acc.to_bits());
        }
    }

    // 5. Sequential fold exact left-to-right order
    let sum_f32 = FloatMod_foldF32Sum(arr_f);
    let exp_f32 = f32_in.iter().copied().fold(0.0f32, |acc, x| acc + x);
    assert_eq!(sum_f32.to_bits(), exp_f32.to_bits());
    println!("PHASE11_OK");
}
`);
      const binPath = join(dir, 'test_bin');
      const rustcArgs = ['--edition=2021', '-O', mainRs, '-o', binPath];
      if (threaded) rustcArgs.push('--cfg', 'feature="threaded"');
      const rMain = spawnSync('rustc', rustcArgs, { encoding: 'utf8' });
      assert.equal(rMain.status, 0, rMain.stderr);
      const run = spawnSync(binPath, [], { encoding: 'utf8' });
      assert.equal(run.status, 0, run.stderr);
      assert.equal(run.stdout.trim(), 'PHASE11_OK');
    } finally {
      rmSync(dir, { recursive: true, force: true });
    }
  });
}
