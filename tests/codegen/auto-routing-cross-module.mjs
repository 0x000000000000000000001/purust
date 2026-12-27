// Phase 8 cross-module purity/cost summaries, transitive GPU WGSL closures,
// wire cache roundtrip + invalidation hashing, and --explain-routing diagnostics.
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
import { computeModuleRoutingExports } from '../../output/Purust.CodeGen.Array.AutoPar/index.js';
import { extractAndStripRoutingLines } from '../../output/Purust.CodeGen.Array.ExplainRouting/index.js';
import { empty as emptyMap, fromFoldable as mapFromFoldable, insert as mapInsert, union as mapUnion } from '../../output/Data.Map/index.js';
import { empty as emptySet, fromFoldable as setFromFoldable } from '../../output/Data.Set/index.js';
import { foldableArray } from '../../output/Data.Foldable/index.js';
import { ordString } from '../../output/Data.Ord/index.js';
import { Just, Nothing } from '../../output/Data.Maybe/index.js';
import { Tuple } from '../../output/Data.Tuple/index.js';
import {
  ADT, Ann, Any, Array as ArrTy, Binding, Boolean as Bool, ExprConstructor, Func, Int,
  IsNewtype, LitInt, LitNumber, NonRec, Number as NumTy, ProductType, Qualified,
} from '../../output/PureScript.Backend.Optimizer.CoreFn/index.js';
import {
  Abs, Accessor, App, Branch, CtorSaturated, GetCtorField, Let, LetRec, Lit, Local, Op1, Op2,
  OpAdd, OpEq, OpIntBitShiftLeft, OpIntBitXor, OpIntBitZeroFillShiftRight, OpIntNum, OpIntOrd,
  OpMultiply, OpNumberNum, OpSubtract, Pair, PrimEffect, PrimOp, Typed, Var, EffectRefNew,
} from '../../output/PureScript.Backend.Optimizer.Syntax/index.js';
import { threadedPrelude, threadedRust } from '../../src/Purust/Threading.js';

const runtimePath = fileURLToPath(new URL('../../runtime/perceus_ptr/src/lib.rs', import.meta.url));

const iTy = Int.value;
const nTy = NumTy.value;
const bTy = Bool.value;
const anyTy = Any.value;
const arrI = new ArrTy(iTy);
const arrN = new ArrTy(nTy);

const scoreTy = new ADT('LibA.Score', ['LibA', 'Score'], []);
const pixelTy = new ADT('LibA.Pixel', ['LibA', 'Pixel'], []);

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

const arrayMap = (fn, arr, outArrTy) =>
  call(modVar('Data.Functor', 'arrayMap', anyTy), [fn, arr], outArrTy);
const arrayRange = (lo, hi) =>
  call(modVar('Data.Array', 'range', new Func([iTy, iTy], arrI)), [lo, hi], arrI);
const arrayFoldl = (fn, init, arr, retTy) =>
  call(modVar('Data.Foldable', 'foldlArray', anyTy), [fn, init, arr], retTy);

const emptySpan = { start: { line: 1, column: 1 }, end: { line: 1, column: 1 } };

function buildLibA(magicConst = 7, makeStepAImpure = false) {
  const M = 'LibA';
  // Private helper (not exported!): heavy loop-free bitmix
  const mixPriv = typed(new Func([iTy], iTy), new Abs([p('x', 0)],
    typed(iTy, new Let(new Just('a'), 1,
      bitI(OpIntBitXor.value, binI(OpAdd.value, loc(iTy, 'x', 0), litI(magicConst)), bitI(OpIntBitZeroFillShiftRight.value, loc(iTy, 'x', 0), litI(5))),
      typed(iTy, new Let(new Just('b'), 2,
        bitI(OpIntBitXor.value, binI(OpAdd.value, loc(iTy, 'a', 1), litI(19)), bitI(OpIntBitShiftLeft.value, loc(iTy, 'a', 1), litI(3))),
        typed(iTy, new Let(new Just('c'), 3,
          bitI(OpIntBitXor.value, binI(OpAdd.value, loc(iTy, 'b', 2), litI(31)), bitI(OpIntBitZeroFillShiftRight.value, loc(iTy, 'b', 2), litI(7))),
          binI(OpAdd.value,
            bitI(OpIntBitXor.value, loc(iTy, 'c', 3), bitI(OpIntBitShiftLeft.value, loc(iTy, 'c', 3), litI(4))),
            binI(OpSubtract.value, loc(iTy, 'b', 2), loc(iTy, 'a', 1)))))))))));

  const mixPrivVar = modVar(M, 'mixPriv', new Func([iTy], iTy));

  // Exported pure helper using private mixPriv + LibA.Pixel ADT + LibA.Score newtype + LetRec loop
  const mkPixel = (a, b) => typed(pixelTy, new CtorSaturated(q('Pix', M), ProductType.value, 'Pixel', 'Pix', [
    new Tuple('value0', a), new Tuple('value1', b),
  ]));
  const pix0 = e => typed(iTy, new Accessor(e, new GetCtorField(q('Pixel', M), ProductType.value, 'Pixel', 'Pix', 'value0', 0)));
  const pix1 = e => typed(iTy, new Accessor(e, new GetCtorField(q('Pixel', M), ProductType.value, 'Pixel', 'Pix', 'value1', 1)));

  const mkScore = a => typed(scoreTy, new CtorSaturated(q('Score', M), ProductType.value, 'Score', 'Score', [new Tuple('value0', a)]));
  const unScore = e => typed(iTy, new Accessor(e, new GetCtorField(q('Score', M), ProductType.value, 'Score', 'Score', 'value0', 0)));

  const stepAPure = typed(new Func([iTy], iTy), new Abs([p('x0', 10)],
    typed(iTy, new Let(new Just('px'), 11,
      mkPixel(call(mixPrivVar, [loc(iTy, 'x0', 10)], iTy), binI(OpAdd.value, loc(iTy, 'x0', 10), litI(3))),
      typed(iTy, new Let(new Just('sc'), 12,
        mkScore(binI(OpAdd.value, pix0(loc(pixelTy, 'px', 11)), pix1(loc(pixelTy, 'px', 11)))),
        typed(iTy, new LetRec(20, [new Tuple('go', typed(new Func([iTy, iTy], iTy),
          new Abs([p('k', 21), p('v', 22)],
            typed(iTy, new Branch([new Pair(ordI(OpEq.value, loc(iTy, 'k', 21), litI(0)), loc(iTy, 'v', 22))],
              call(loc(new Func([iTy, iTy], iTy), 'go', 20), [
                binI(OpSubtract.value, loc(iTy, 'k', 21), litI(1)),
                call(mixPrivVar, [loc(iTy, 'v', 22)], iTy),
              ], iTy))))))],
          call(loc(new Func([iTy, iTy], iTy), 'go', 20), [litI(8), unScore(loc(scoreTy, 'sc', 12))], iTy)))))))));

  const stepAImpure = typed(new Func([iTy], iTy), new Abs([p('x0', 10)],
    typed(iTy, new Let(new Just('r'), 11, typed(anyTy, new PrimEffect(new EffectRefNew(loc(iTy, 'x0', 10)))),
      binI(OpAdd.value, loc(iTy, 'x0', 10), litI(1))))));

  // Heavy Number helper (pure CPU Nc, strictly rejected on GPU for IEEE-754)
  const stepNumA = typed(new Func([nTy], nTy), new Abs([p('x0', 30)],
    typed(nTy, new LetRec(31, [new Tuple('go', typed(new Func([iTy, nTy], nTy),
      new Abs([p('k', 32), p('v', 33)],
        typed(nTy, new Branch([new Pair(ordI(OpEq.value, loc(iTy, 'k', 32), litI(0)), loc(nTy, 'v', 33))],
          call(loc(new Func([iTy, nTy], nTy), 'go', 31), [
            binI(OpSubtract.value, loc(iTy, 'k', 32), litI(1)),
            binN(OpAdd.value, binN(OpMultiply.value, loc(nTy, 'v', 33), litN(0.5)), litN(0.25)),
          ], nTy))))))],
      call(loc(new Func([iTy, nTy], nTy), 'go', 31), [litI(16), loc(nTy, 'x0', 30)], nTy)))));

  const impureA = typed(new Func([iTy], iTy), new Abs([p('x0', 40)],
    typed(iTy, new Let(new Just('r'), 41, typed(anyTy, new PrimEffect(new EffectRefNew(loc(iTy, 'x0', 40)))),
      binI(OpAdd.value, loc(iTy, 'x0', 40), litI(1))))));

  const dataDecls = [
    { name: 'Pixel', vars: [], constructors: [{ name: 'Pix', fields: [iTy, iTy] }] },
    { name: 'Score', vars: [], constructors: [{ name: 'Score', fields: [iTy] }] },
  ];
  const coreFnMod = {
    name: M, comments: [], path: 'LibA.purs', imports: [],
    exports: ['stepA', 'stepNumA', 'impureA', 'Pix', 'Score'],
    reExports: emptyMap, foreign: emptyMap,
    decls: [
      new NonRec(new Binding(new Ann({ span: emptySpan, comments: [], meta: new Just(IsNewtype.value), type: new Just(new Func([iTy], scoreTy)) }), 'Score',
        new ExprConstructor(new Ann({ span: emptySpan, comments: [], meta: new Just(IsNewtype.value), type: new Just(new Func([iTy], scoreTy)) }), 'Score', 'Score', ['value0']))),
    ],
    dataDecls, classDecls: [],
  };
  const backendMod = {
    name: M, comments: [], imports: emptySet, dataTypes: emptyMap,
    bindings: [
      { recursive: false, bindings: [new Tuple('mixPriv', mixPriv)] },
      { recursive: false, bindings: [new Tuple('stepA', makeStepAImpure ? stepAImpure : stepAPure)] },
      { recursive: false, bindings: [new Tuple('stepNumA', stepNumA)] },
      { recursive: false, bindings: [new Tuple('impureA', impureA)] },
    ],
    exports: setFromFoldable(foldableArray)(ordString)(['stepA', 'stepNumA', 'impureA']),
    reExports: emptyMap, dataDecls, classDecls: [],
    foreign: emptyMap, implementations: emptyMap, directives: emptyMap,
  };
  const arities = [
    new Tuple('LibA_mixPriv', new Func([iTy], iTy)),
    new Tuple('LibA_stepA', new Func([iTy], iTy)),
    new Tuple('LibA_stepNumA', new Func([nTy], nTy)),
    new Tuple('LibA_impureA', new Func([iTy], iTy)),
    new Tuple('LibA_Pix', new Func([iTy, iTy], pixelTy)),
    new Tuple('LibA_Score', new Func([iTy], scoreTy)),
  ];
  return { coreFnMod, backendMod, arities };
}

function buildLibB() {
  const M = 'LibB';
  const stepAVar = modVar('LibA', 'stepA', new Func([iTy], iTy));
  const stepNumAVar = modVar('LibA', 'stepNumA', new Func([nTy], nTy));
  const impureAVar = modVar('LibA', 'impureA', new Func([iTy], iTy));

  const stepB = typed(new Func([iTy], iTy), new Abs([p('x', 0)],
    binI(OpAdd.value, call(stepAVar, [loc(iTy, 'x', 0)], iTy), litI(5))));
  const stepNumB = typed(new Func([nTy], nTy), new Abs([p('x', 1)],
    binN(OpAdd.value, call(stepNumAVar, [loc(nTy, 'x', 1)], nTy), litN(1.5))));
  const impureB = typed(new Func([iTy], iTy), new Abs([p('x', 2)],
    binI(OpAdd.value, call(impureAVar, [loc(iTy, 'x', 2)], iTy), litI(1))));

  const coreFnMod = {
    name: M, comments: [], path: 'LibB.purs', imports: [],
    exports: ['stepB', 'stepNumB', 'impureB'],
    reExports: emptyMap, foreign: emptyMap, decls: [], dataDecls: [], classDecls: [],
  };
  const backendMod = {
    name: M, comments: [], imports: setFromFoldable(foldableArray)(ordString)(['LibA']), dataTypes: emptyMap,
    bindings: [
      { recursive: false, bindings: [new Tuple('stepB', stepB)] },
      { recursive: false, bindings: [new Tuple('stepNumB', stepNumB)] },
      { recursive: false, bindings: [new Tuple('impureB', impureB)] },
    ],
    exports: setFromFoldable(foldableArray)(ordString)(['stepB', 'stepNumB', 'impureB']),
    reExports: emptyMap, dataDecls: [], classDecls: [],
    foreign: emptyMap, implementations: emptyMap, directives: emptyMap,
  };
  const arities = [
    new Tuple('LibB_stepB', new Func([iTy], iTy)),
    new Tuple('LibB_stepNumB', new Func([nTy], nTy)),
    new Tuple('LibB_impureB', new Func([iTy], iTy)),
  ];
  return { coreFnMod, backendMod, arities };
}

function buildMain() {
  const M = 'Main';
  const stepBVar = modVar('LibB', 'stepB', new Func([iTy], iTy));
  const stepNumBVar = modVar('LibB', 'stepNumB', new Func([nTy], nTy));
  const impureBVar = modVar('LibB', 'impureB', new Func([iTy], iTy));

  const gpuMapCross = typed(new Func([arrI], arrI), new Abs([p('xs', 0)],
    arrayMap(typed(new Func([iTy], iTy), new Abs([p('x', 1)], call(stepBVar, [loc(iTy, 'x', 1)], iTy))), loc(arrI, 'xs', 0), arrI)));

  const gpuRangeMapCross = typed(new Func([iTy], arrI), new Abs([p('n', 2)],
    arrayMap(typed(new Func([iTy], iTy), new Abs([p('i', 3)], call(stepBVar, [loc(iTy, 'i', 3)], iTy))),
      arrayRange(litI(0), binI(OpSubtract.value, loc(iTy, 'n', 2), litI(1))), arrI)));

  const gpuFoldCross = typed(new Func([arrI], iTy), new Abs([p('xs', 4)],
    arrayFoldl(typed(new Func([iTy, iTy], iTy), new Abs([p('acc', 5), p('x', 6)],
      binI(OpAdd.value, loc(iTy, 'acc', 5), call(stepBVar, [loc(iTy, 'x', 6)], iTy)))), litI(0), loc(arrI, 'xs', 4), iTy)));

  const cpuNumCross = typed(new Func([arrN], arrN), new Abs([p('ns', 7)],
    arrayMap(typed(new Func([nTy], nTy), new Abs([p('x', 8)], call(stepNumBVar, [loc(nTy, 'x', 8)], nTy))), loc(arrN, 'ns', 7), arrN)));

  const impureRejectCross = typed(new Func([arrI], arrI), new Abs([p('xs', 9)],
    arrayMap(typed(new Func([iTy], iTy), new Abs([p('x', 10)], call(impureBVar, [loc(iTy, 'x', 10)], iTy))), loc(arrI, 'xs', 9), arrI)));

  const floatFoldReject = typed(new Func([arrN], nTy), new Abs([p('ns', 11)],
    arrayFoldl(typed(new Func([nTy, nTy], nTy), new Abs([p('acc', 12), p('x', 13)],
      binN(OpAdd.value, loc(nTy, 'acc', 12), call(stepNumBVar, [loc(nTy, 'x', 13)], nTy)))), litN(0.0), loc(arrN, 'ns', 11), nTy)));

  const coreFnMod = {
    name: M, comments: [], path: 'Main.purs', imports: [],
    exports: ['gpuMapCross', 'gpuRangeMapCross', 'gpuFoldCross', 'cpuNumCross', 'impureRejectCross', 'floatFoldReject'],
    reExports: emptyMap, foreign: emptyMap, decls: [], dataDecls: [], classDecls: [],
  };
  const backendMod = {
    name: M, comments: [], imports: setFromFoldable(foldableArray)(ordString)(['LibB']), dataTypes: emptyMap,
    bindings: [
      { recursive: false, bindings: [new Tuple('gpuMapCross', gpuMapCross)] },
      { recursive: false, bindings: [new Tuple('gpuRangeMapCross', gpuRangeMapCross)] },
      { recursive: false, bindings: [new Tuple('gpuFoldCross', gpuFoldCross)] },
      { recursive: false, bindings: [new Tuple('cpuNumCross', cpuNumCross)] },
      { recursive: false, bindings: [new Tuple('impureRejectCross', impureRejectCross)] },
      { recursive: false, bindings: [new Tuple('floatFoldReject', floatFoldReject)] },
    ],
    exports: setFromFoldable(foldableArray)(ordString)(['gpuMapCross', 'gpuRangeMapCross', 'gpuFoldCross', 'cpuNumCross', 'impureRejectCross', 'floatFoldReject']),
    reExports: emptyMap, dataDecls: [], classDecls: [],
    foreign: emptyMap, implementations: emptyMap, directives: emptyMap,
  };
  const arities = [
    new Tuple('Main_gpuMapCross', new Func([arrI], arrI)),
    new Tuple('Main_gpuRangeMapCross', new Func([iTy], arrI)),
    new Tuple('Main_gpuFoldCross', new Func([arrI], iTy)),
    new Tuple('Main_cpuNumCross', new Func([arrN], arrN)),
    new Tuple('Main_impureRejectCross', new Func([arrI], arrI)),
    new Tuple('Main_floatFoldReject', new Func([arrN], nTy)),
  ];
  return { coreFnMod, backendMod, arities };
}

function compilePipeline({ magicConst = 7, makeStepAImpure = false, threaded = false, autoGpu = true, explainRouting = false } = {}) {
  const libA = buildLibA(magicConst, makeStepAImpure);
  const libB = buildLibB();
  const main = buildMain();
  const allArities = mapFromFoldable(ordString)(foldableArray)([...libA.arities, ...libB.arities, ...main.arities]);

  const routA0 = computeModuleRoutingExports(emptySet)(allArities)(emptyMap)(libA.coreFnMod)(libA.backendMod);
  const pureFnsA = routA0.pureFns;
  const gpuExpA = routA0.gpuExport;

  const routB0 = computeModuleRoutingExports(emptySet)(allArities)(pureFnsA)(libB.coreFnMod)(libB.backendMod);
  const pureFnsB = routB0.pureFns;
  const gpuExpB = routB0.gpuExport;

  const extPureFns = mapUnion(ordString)(pureFnsB)(pureFnsA);
  let extGpuMods = emptyMap;
  if (gpuExpA instanceof Just) extGpuMods = mapInsert(ordString)('LibA')(gpuExpA.value0)(extGpuMods);
  if (gpuExpB instanceof Just) extGpuMods = mapInsert(ordString)('LibB')(gpuExpB.value0)(extGpuMods);

  const mkCfg = (exportsArr) => ({
    threaded,
    moduleValues: emptyMap,
    moduleExports: setFromFoldable(foldableArray)(ordString)(exportsArr),
    fieldRenames: emptyMap,
    knownRecordShapes: emptySet,
    jsonSchemas: false,
    jsonLayouts: false,
    jsonArrays: false,
    uncurriedFns: emptySet,
    externalStrBorrowFns: emptyMap,
  });

  const codeA = codegenModuleWithCrossRouting({ externalPureFns: emptyMap, externalGpuMods: emptyMap, externalStringInto: emptyMap, externalStrBuilderWorkers: emptyMap, externalValBorrow: emptyMap, explainRouting })(false)(true)(autoGpu)(emptySet)(emptyMap)(emptyMap)(emptyMap)(mkCfg(['stepA', 'stepNumA', 'impureA']))(emptySet)(allArities)(emptyMap)(libA.coreFnMod)(libA.backendMod);
  const codeB = codegenModuleWithCrossRouting({ externalPureFns: pureFnsA, externalGpuMods: gpuExpA instanceof Just ? mapInsert(ordString)('LibA')(gpuExpA.value0)(emptyMap) : emptyMap, externalStringInto: emptyMap, externalStrBuilderWorkers: emptyMap, externalValBorrow: emptyMap, explainRouting })(false)(true)(autoGpu)(emptySet)(emptyMap)(emptyMap)(emptyMap)(mkCfg(['stepB', 'stepNumB', 'impureB']))(emptySet)(allArities)(emptyMap)(libB.coreFnMod)(libB.backendMod);
  const codeMain = codegenModuleWithCrossRouting({ externalPureFns: extPureFns, externalGpuMods: extGpuMods, externalStringInto: emptyMap, externalStrBuilderWorkers: emptyMap, externalValBorrow: emptyMap, explainRouting })(false)(true)(autoGpu)(emptySet)(emptyMap)(emptyMap)(emptyMap)(mkCfg(['gpuMapCross', 'gpuRangeMapCross', 'gpuFoldCross', 'cpuNumCross', 'impureRejectCross', 'floatFoldReject']))(emptySet)(allArities)(emptyMap)(main.coreFnMod)(main.backendMod);

  return { codeA, codeB, codeMain, routA: { pureFns: pureFnsA, gpuExport: gpuExpA }, routB: { pureFns: pureFnsB, gpuExport: gpuExpB }, allArities };
}

function fnSlice(code, name) {
  const start = code.indexOf(`pub fn ${name}(`);
  assert.notEqual(start, -1, `missing function ${name}`);
  const next = code.indexOf('\npub fn ', start + 1);
  return next === -1 ? code.slice(start) : code.slice(start, next);
}

test('Phase 8: 2-hop cross-module pure CPU + GPU WGSL closure, private helper, ADT/newtype, invalidation, and --explain-routing', () => {
  const fresh = compilePipeline({ magicConst: 7, threaded: false, explainRouting: false });

  // 1) Zero @PURUST_ROUTING markers when explainRouting=false
  assert.ok(!fresh.codeMain.includes('@PURUST_ROUTING'), 'zero @PURUST_ROUTING overhead when explainRouting=false');
  assert.ok(fresh.routA.gpuExport instanceof Just, 'LibA exports compact GpuExportMod');
  assert.ok(fresh.routB.gpuExport instanceof Just, 'LibB exports compact GpuExportMod');

  // 2) 2-hop cross-module GPU map, map(range), and foldl (Main -> LibB -> LibA + private mixPriv + Pixel ADT + Score newtype)
  const mapCode = fnSlice(fresh.codeMain, 'Main_gpuMapCross');
  assert.match(mapCode, /purust_gpu::try_map_i32_resident\(/, '2-hop cross-module map emits GPU resident kernel');
  assert.match(mapCode, /purust_par::par_map_slice\(/, '2-hop cross-module map emits CPU Nc fallback');

  const rangeCode = fnSlice(fresh.codeMain, 'Main_gpuRangeMapCross');
  assert.match(rangeCode, /purust_gpu::try_map_range_i32_resident\(/, '2-hop cross-module map(range) emits GPU kernel');
  assert.match(rangeCode, /purust_par::par_map_range\(/, '2-hop cross-module map(range) emits CPU Nc fallback');

  const foldCode = fnSlice(fresh.codeMain, 'Main_gpuFoldCross');
  assert.match(foldCode, /purust_gpu::try_fold_i32\(/, '2-hop cross-module foldl emits GPU kernel');
  assert.match(foldCode, /purust_par::par_foldl_i32_slice\(/, '2-hop cross-module foldl emits CPU Nc fallback');

  // 3) Cross-module Number helper routes to CPU Nc and NEVER GPU (strict bit-exact IEEE-754)
  const numCode = fnSlice(fresh.codeMain, 'Main_cpuNumCross');
  assert.match(numCode, /purust_par::par_map_slice\(/, '2-hop cross-module Number map emits CPU Nc');
  assert.doesNotMatch(numCode, /purust_gpu::/, 'Number map must never route to GPU');

  // 4) Cross-module impure helper and float fold strictly stay 1c
  const impCode = fnSlice(fresh.codeMain, 'Main_impureRejectCross');
  assert.doesNotMatch(impCode, /purust_par::|purust_gpu::/, 'impure cross-module call must stay 1c');
  const fltFoldCode = fnSlice(fresh.codeMain, 'Main_floatFoldReject');
  assert.doesNotMatch(fltFoldCode, /purust_par::|purust_gpu::/, 'float fold must stay 1c');

  // 5) Upstream edits propagate cleanly: changing constant (7 -> 9) updates WGSL; making stepA impure drops to 1c
  const modified = compilePipeline({ magicConst: 9, threaded: false });
  const impureMod = compilePipeline({ magicConst: 7, makeStepAImpure: true, threaded: false });
  assert.notEqual(fnSlice(modified.codeMain, 'Main_gpuMapCross'), mapCode, 'Main WGSL updates when LibA constant changes');
  assert.doesNotMatch(fnSlice(impureMod.codeMain, 'Main_gpuMapCross'), /purust_par::|purust_gpu::/, 'Main falls back to 1c when LibA.stepA becomes impure');

  // 6) --explain-routing diagnostic lines & clean stripping
  const explained = compilePipeline({ magicConst: 7, threaded: false, explainRouting: true });
  const { code: stripped, lines } = extractAndStripRoutingLines(explained.codeMain);
  assert.ok(!stripped.includes('@PURUST_ROUTING'), 'stripped code contains no @PURUST_ROUTING markers');
  assert.ok(lines.some(l => l.includes('Data.Array.map:') && l.includes('tier=GPU')), `expected GPU map line, got: ${lines.join(' | ')}`);
  assert.ok(lines.some(l => l.includes('Data.Array.map(range):') && l.includes('tier=GPU')), `expected GPU range map line, got: ${lines.join(' | ')}`);
  assert.ok(lines.some(l => l.includes('Data.Array.foldl:') && l.includes('tier=GPU')), `expected GPU fold line, got: ${lines.join(' | ')}`);
  assert.ok(lines.some(l => l.includes('tier=Nc_CPU') && l.includes('gpuReject=NonBitExactGpuType(Number)')), `expected Number GPU rejection, got: ${lines.join(' | ')}`);
  assert.ok(lines.some(l => l.includes('tier=1c') && l.includes('UnknownExternalCall(LibB.impureB)')), `expected impure cross-module rejection, got: ${lines.join(' | ')}`);
  assert.ok(lines.some(l => l.includes('tier=1c') && l.includes('reason=NonAssocFloatFold')), `expected float fold rejection, got: ${lines.join(' | ')}`);
});

for (const threaded of [false, true]) {
  test(`Phase 8: 2-hop cross-module generated Rust compiles and runs bit-exact in ${threaded ? 'Arc (--threaded)' : 'Rc'} mode`, () => {
    const dir = mkdtempSync(join(tmpdir(), `purust-phase8-${threaded ? 'arc' : 'rc'}-`));
    try {
      const res = compilePipeline({ magicConst: 7, threaded, autoGpu: false, explainRouting: true });
      const strip = s => extractAndStripRoutingLines(s).code;
      const preludeRaw = codegenPreludeWithRenamesAndLayouts(emptyMap)(emptyMap)([]);
      const prelude = threaded ? threadedPrelude(preludeRaw) : preludeRaw;
      const adapt = s => {
        const cleaned = strip(s).replace(/Purs_LibA::/g, '').replace(/Purs_LibB::/g, '');
        return threaded ? threadedRust(cleaned) : cleaned;
      };

      const harness = `#![allow(warnings)]
${prelude}
extern crate self as purust_core;
#[path = ${JSON.stringify(runtimePath)}]
mod perceus_ptr;
mod Purs_Control_Monad_ST_Internal {
  pub fn Control_Monad_ST_Internal_new_now(_v: crate::UnknownType) -> crate::UnknownType { crate::Value::Unit }
}
${adapt(res.codeA)}
${adapt(res.codeB)}
${adapt(res.codeMain)}

fn main() {
  let n: usize = 70000;
  let xs_vec: Vec<i32> = (0..n as i32).map(|i| i.wrapping_mul(3).wrapping_sub(1000)).collect();
  let xs = crate::mk_int32_array(xs_vec.clone());
  let mapped = Main_gpuMapCross(xs.clone());
  let expected_map: Vec<i32> = xs_vec.iter().map(|&x| LibB_stepB(x as i64) as i32).collect();
  match purust_core::IntItemsRef::from(&mapped) {
    purust_core::IntItemsRef::Ints32(s) => assert_eq!(s, expected_map.as_slice()),
    _ => panic!("expected Ints32 output"),
  }

  let rmapped = Main_gpuRangeMapCross(n as i64);
  let expected_range: Vec<i32> = (0..n as i32).map(|i| LibB_stepB(i as i64) as i32).collect();
  match purust_core::IntItemsRef::from(&rmapped) {
    purust_core::IntItemsRef::Ints32(s) => assert_eq!(s, expected_range.as_slice()),
    _ => panic!("expected Ints32 range output"),
  }

  let folded = Main_gpuFoldCross(xs);
  let expected_fold: i32 = expected_map.iter().copied().fold(0i32, |a, b| a.wrapping_add(b));
  assert_eq!(folded as i32, expected_fold);

  let mut ns_vec: Vec<f64> = (0..n).map(|i| (i as f64) * 0.125 - 10.0).collect();
  ns_vec[0] = f64::NAN;
  ns_vec[1] = -0.0;
  ns_vec[2] = f64::INFINITY;
  ns_vec[3] = f64::NEG_INFINITY;
  let ns = crate::mk_number_array(ns_vec.clone());
  let nmapped = Main_cpuNumCross(ns);
  match purust_core::IntItemsRef::from(&nmapped) {
    purust_core::IntItemsRef::Numbers(s) => {
      assert_eq!(s.len(), ns_vec.len());
      for i in 0..ns_vec.len() {
        let exp = LibB_stepNumB(ns_vec[i]);
        if exp.is_nan() { assert!(s[i].is_nan()); } else { assert_eq!(s[i].to_bits(), exp.to_bits()); }
      }
    }
    _ => panic!("expected Numbers output"),
  }

  let empty = crate::mk_int32_array(vec![]);
  assert_eq!(Main_gpuFoldCross(empty), 0);
  println!("PHASE8_OK");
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
      assert.match(r3.stdout, /PHASE8_OK/);
    } finally {
      rmSync(dir, { recursive: true, force: true });
    }
  });
}
