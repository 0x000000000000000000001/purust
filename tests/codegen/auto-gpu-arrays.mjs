// Phase 3 structural & WGSL validation tests for 3-tier adaptive GPU routing
// (1 core CPU -> N cores CPU -> GPU WGSL via Purwgsl.Kernel):
// - Heavy bit-exact Int/Boolean map, mapWithIndex, 0/1/2+ uniform captures,
//   fused map+foldl, and zero-upload range+map+foldl emit valid WGSL + purust_gpu calls.
// - Light kernels, Array Number (no silent f64->f32), Array String, Partial/unsafeCrashWith,
//   large-constant Int multiply (> 2^21), --no-gpu, and --dev emit ZERO purust_gpu calls.
import assert from 'node:assert/strict';
import test from 'node:test';
import { codegenModuleWithRouting } from '../../output/Purust.CodeGen/index.js';
import { gpuRuntimeCrateCargo, gpuRuntimeCrateLib } from '../../output/Purust.CodeGen.Prelude.GpuRuntime/index.js';
import { empty as emptyMap, fromFoldable as mapFromFoldable } from '../../output/Data.Map/index.js';
import { empty as emptySet, fromFoldable as setFromFoldable } from '../../output/Data.Set/index.js';
import { FieldInt } from '../../output/Purust.Analysis.RecordLayouts/index.js';
import { foldableArray } from '../../output/Data.Foldable/index.js';
import { ordString } from '../../output/Data.Ord/index.js';
import { Just, Nothing } from '../../output/Data.Maybe/index.js';
import { Tuple } from '../../output/Data.Tuple/index.js';
import {
  Any, Array as ArrTy, Boolean as Bool, Func, Int, LitInt, LitNumber, LitRecord, LitString,
  Number as NumTy, Prop, Qualified, Record, Row, String as StrTy,
} from '../../output/PureScript.Backend.Optimizer.CoreFn/index.js';
import {
  Abs, Accessor, App, Branch, GetProp, Let, LetRec, Lit, Local, Op2, OpAdd, OpEq, OpGt, OpIntBitAnd,
  OpIntBitOr, OpIntBitShiftLeft, OpIntBitXor, OpIntBitZeroFillShiftRight, OpIntNum,
  OpIntOrd, OpLt, OpMultiply, OpNumberNum, OpStringOrd, OpSubtract, Pair,
  PrimOp, Typed, Update, Var,
} from '../../output/PureScript.Backend.Optimizer.Syntax/index.js';

const M = 'AutoGpuTest';
const iTy = Int.value;
const nTy = NumTy.value;
const bTy = Bool.value;
const sTy = StrTy.value;
const anyTy = Any.value;
const arrI = new ArrTy(iTy);
const arrN = new ArrTy(nTy);
const arrB = new ArrTy(bTy);
const arrS = new ArrTy(sTy);

const q = (name, mod = M) => new Qualified(mod === null ? Nothing.value : new Just(mod), name);
const typed = (t, e) => new Typed(t, e);
const p = (name, lvl) => new Tuple(new Just(name), lvl);
const loc = (t, name, lvl) => typed(t, new Local(new Just(name), lvl));
const litI = n => typed(iTy, new Lit(new LitInt(n)));
const litN = n => typed(nTy, new Lit(new LitNumber(n)));
const litS = s => typed(sTy, new Lit(new LitString(s)));
const binI = (op, a, b) => typed(iTy, new PrimOp(new Op2(new OpIntNum(op), a, b)));
const bitI = (op, a, b) => typed(iTy, new PrimOp(new Op2(op, a, b)));
const ordI = (op, a, b) => typed(bTy, new PrimOp(new Op2(new OpIntOrd(op), a, b)));
const binN = (op, a, b) => typed(nTy, new PrimOp(new Op2(new OpNumberNum(op), a, b)));
const eqS = (a, b) => typed(bTy, new PrimOp(new Op2(new OpStringOrd(OpEq.value), a, b)));
const call = (fnExpr, args, retTy) => typed(retTy, new App(fnExpr, args));
const modVar = (mod, name, ty) => typed(ty, new Var(q(name, mod)));

const bitmixFn = typed(new Func([iTy], iTy), new Abs([p('x0', 0)],
  typed(iTy, new LetRec(10, [new Tuple('go', typed(new Func([iTy, iTy], iTy),
    new Abs([p('k', 11), p('v', 12)],
      typed(iTy, new Branch([new Pair(ordI(OpEq.value, loc(iTy, 'k', 11), litI(0)), loc(iTy, 'v', 12))],
        call(loc(new Func([iTy, iTy], iTy), 'go', 10), [
          binI(OpSubtract.value, loc(iTy, 'k', 11), litI(1)),
          bitI(OpIntBitXor.value,
            binI(OpAdd.value,
              bitI(OpIntBitXor.value, loc(iTy, 'v', 12), bitI(OpIntBitZeroFillShiftRight.value, loc(iTy, 'v', 12), litI(13))),
              litI(0x165667b)),
            bitI(OpIntBitShiftLeft.value, loc(iTy, 'v', 12), litI(7))),
        ], iTy))))))],
    call(loc(new Func([iTy, iTy], iTy), 'go', 10), [litI(64), loc(iTy, 'x0', 0)], iTy)))));
const bitmixVar = modVar(M, 'bitmix', new Func([iTy], iTy));

const heavyNumFn = typed(new Func([nTy], nTy), new Abs([p('x0', 0)],
  typed(nTy, new LetRec(20, [new Tuple('go', typed(new Func([iTy, nTy], nTy),
    new Abs([p('k', 21), p('v', 22)],
      typed(nTy, new Branch([new Pair(ordI(OpEq.value, loc(iTy, 'k', 21), litI(0)), loc(nTy, 'v', 22))],
        call(loc(new Func([iTy, nTy], nTy), 'go', 20), [
          binI(OpSubtract.value, loc(iTy, 'k', 21), litI(1)),
          binN(OpAdd.value, binN(OpMultiply.value, loc(nTy, 'v', 22), litN(0.5)), litN(1.0)),
        ], nTy))))))],
    call(loc(new Func([iTy, nTy], nTy), 'go', 20), [litI(32), loc(nTy, 'x0', 0)], nTy)))));
const heavyNumVar = modVar(M, 'heavyNum', new Func([nTy], nTy));

const bigMulFn = typed(new Func([iTy], iTy), new Abs([p('x0', 0)],
  typed(iTy, new LetRec(30, [new Tuple('go', typed(new Func([iTy, iTy], iTy),
    new Abs([p('k', 31), p('v', 32)],
      typed(iTy, new Branch([new Pair(ordI(OpEq.value, loc(iTy, 'k', 31), litI(0)), loc(iTy, 'v', 32))],
        call(loc(new Func([iTy, iTy], iTy), 'go', 30), [
          binI(OpSubtract.value, loc(iTy, 'k', 31), litI(1)),
          binI(OpAdd.value, binI(OpMultiply.value, loc(iTy, 'v', 32), litI(747796405)), litI(1)),
        ], iTy))))))],
    call(loc(new Func([iTy, iTy], iTy), 'go', 30), [litI(32), loc(iTy, 'x0', 0)], iTy)))));
const bigMulVar = modVar(M, 'bigMul', new Func([iTy], iTy));

const arrayMap = (fn, arr, outArrTy) =>
  call(modVar('Data.Functor', 'arrayMap', anyTy), [fn, arr], outArrTy);
const arrayMapWithIndex = (fn, arr, outArrTy) =>
  call(modVar('Data.FunctorWithIndex', 'mapWithIndexArray', anyTy), [fn, arr], outArrTy);
const arrayFoldl = (fn, init, arr, retTy) =>
  call(modVar('Data.Foldable', 'foldlArray', anyTy), [fn, init, arr], retTy);
const arrayRange = (lo, hi) =>
  call(modVar('Data.Array', 'range', new Func([iTy, iTy], arrI)), [lo, hi], arrI);

// Eligible GPU kernels:
const mapIntHeavy = typed(new Func([arrI], arrI), new Abs([p('xs', 0)],
  arrayMap(bitmixVar, loc(arrI, 'xs', 0), arrI)));

const mapIntCapture1 = typed(new Func([iTy, arrI], arrI), new Abs([p('seed', 0), p('xs', 1)],
  arrayMapWithIndex(
    typed(new Func([iTy, iTy], iTy), new Abs([p('idx', 2), p('x', 3)],
      call(bitmixVar, [bitI(OpIntBitXor.value, binI(OpAdd.value, loc(iTy, 'x', 3), loc(iTy, 'seed', 0)), loc(iTy, 'idx', 2))], iTy))),
    loc(arrI, 'xs', 1), arrI)));

const mapIntCapture2 = typed(new Func([iTy, iTy, arrI], arrI), new Abs([p('a', 0), p('b', 1), p('xs', 2)],
  arrayMap(
    typed(new Func([iTy], iTy), new Abs([p('x', 3)],
      call(bitmixVar, [binI(OpAdd.value, bitI(OpIntBitXor.value, loc(iTy, 'x', 3), loc(iTy, 'a', 0)), loc(iTy, 'b', 1))], iTy))),
    loc(arrI, 'xs', 2), arrI)));

const mapIntToBool = typed(new Func([arrI], arrB), new Abs([p('xs', 0)],
  arrayMap(
    typed(new Func([iTy], bTy), new Abs([p('x', 1)],
      ordI(OpEq.value, bitI(OpIntBitAnd.value, call(bitmixVar, [loc(iTy, 'x', 1)], iTy), litI(1)), litI(0)))),
    loc(arrI, 'xs', 0), arrB)));

const mapBoolToInt = typed(new Func([arrB], arrI), new Abs([p('xs', 0)],
  arrayMap(
    typed(new Func([bTy], iTy), new Abs([p('b', 1)],
      call(bitmixVar, [typed(iTy, new Branch([new Pair(loc(bTy, 'b', 1), litI(111))], litI(222)))], iTy))),
    loc(arrB, 'xs', 0), arrI)));

const foldMapSlice = typed(new Func([arrI], iTy), new Abs([p('xs', 0)],
  arrayFoldl(
    typed(new Func([iTy, iTy], iTy), new Abs([p('acc', 1), p('x', 2)],
      bitI(OpIntBitXor.value, loc(iTy, 'acc', 1), loc(iTy, 'x', 2)))),
    litI(0), arrayMap(bitmixVar, loc(arrI, 'xs', 0), arrI), iTy)));

const foldMapRange = typed(new Func([iTy, iTy], iTy), new Abs([p('lo', 0), p('hi', 1)],
  arrayFoldl(
    typed(new Func([iTy, iTy], iTy), new Abs([p('acc', 2), p('x', 3)],
      binI(OpAdd.value, loc(iTy, 'acc', 2), loc(iTy, 'x', 3)))),
    litI(0), arrayMap(bitmixVar, arrayRange(loc(iTy, 'lo', 0), loc(iTy, 'hi', 1)), arrI), iTy)));

const foldSumPlain = typed(new Func([arrI], iTy), new Abs([p('xs', 0)],
  arrayFoldl(
    typed(new Func([iTy, iTy], iTy), new Abs([p('acc', 1), p('x', 2)],
      binI(OpAdd.value, loc(iTy, 'acc', 1), loc(iTy, 'x', 2)))),
    litI(0), loc(arrI, 'xs', 0), iTy)));

const parTraversePure = typed(new Func([arrI], anyTy), new Abs([p('xs', 0)],
  call(modVar('Effect.Aff', '_sequential', anyTy), [
    call(modVar('Data.Traversable', 'traverse', anyTy), [
      modVar('Data.Traversable', 'traversableArray', anyTy),
      modVar('Effect.Aff', 'applicativeParAff', anyTy),
      typed(new Func([iTy], anyTy), new Abs([p('x', 1)],
        call(modVar('Effect.Aff', '_pure', anyTy), [call(bitmixVar, [loc(iTy, 'x', 1)], iTy)], anyTy))),
      loc(arrI, 'xs', 0),
    ], anyTy),
  ], anyTy)));

const parTraverseEffectful = typed(new Func([arrI], anyTy), new Abs([p('xs', 0)],
  call(modVar('Effect.Aff', '_sequential', anyTy), [
    call(modVar('Data.Traversable', 'traverse', anyTy), [
      modVar('Data.Traversable', 'traversableArray', anyTy),
      modVar('Effect.Aff', 'applicativeParAff', anyTy),
      typed(new Func([iTy], anyTy), new Abs([p('x', 1)],
        call(modVar('Effect.Aff', '_delay', anyTy), [loc(iTy, 'x', 1)], anyTy))),
      loc(arrI, 'xs', 0),
    ], anyTy),
  ], anyTy)));
const mapIntLight = typed(new Func([arrI], arrI), new Abs([p('xs', 0)],
  arrayMap(typed(new Func([iTy], iTy), new Abs([p('x', 1)], binI(OpAdd.value, loc(iTy, 'x', 1), litI(1)))), loc(arrI, 'xs', 0), arrI)));

const mapNumHeavy = typed(new Func([arrN], arrN), new Abs([p('xs', 0)],
  arrayMap(heavyNumVar, loc(arrN, 'xs', 0), arrN)));

const mapStrHeavy = typed(new Func([arrS], arrI), new Abs([p('xs', 0)],
  arrayMap(typed(new Func([sTy], iTy), new Abs([p('s', 1)],
    call(bitmixVar, [typed(iTy, new Branch([new Pair(eqS(loc(sTy, 's', 1), litS('a')), litI(1))], litI(2)))], iTy))), loc(arrS, 'xs', 0), arrI)));

const mapBigMul = typed(new Func([arrI], arrI), new Abs([p('xs', 0)],
  arrayMap(bigMulVar, loc(arrI, 'xs', 0), arrI)));

const mapUnsafePartial = typed(new Func([arrI], arrI), new Abs([p('xs', 0)],
  arrayMap(
    typed(new Func([iTy], iTy), new Abs([p('x', 1)],
      typed(iTy, new Branch([
        new Pair(ordI(OpLt.value, loc(iTy, 'x', 1), litI(0)),
          call(modVar('Partial.Unsafe', 'unsafeCrashWith', new Func([sTy], iTy)), [litS('neg')], iTy)),
      ], call(bitmixVar, [loc(iTy, 'x', 1)], iTy))))),
    loc(arrI, 'xs', 0), arrI)));

// Phase 5.2: general flat Int-record map & associative range fold tests (non-alphabetical + mixed ops + rejections)
const rec4Ty = new Record(new Row([
  new Tuple('z', iTy), new Tuple('a', iTy), new Tuple('m', iTy), new Tuple('b', iTy),
], Nothing.value));
const arrRec4 = new ArrTy(rec4Ty);
const rec2Ty = new Record(new Row([new Tuple('a', iTy), new Tuple('b', iTy)], Nothing.value));
const arrRec2 = new ArrTy(rec2Ty);
const recNumTy = new Record(new Row([new Tuple('a', iTy), new Tuple('f', nTy)], Nothing.value));
const arrRecNum = new ArrTy(recNumTy);
const recStrTy = new Record(new Row([new Tuple('a', iTy), new Tuple('s', sTy)], Nothing.value));
const arrRecStr = new ArrTy(recStrTy);
const getProp = (ty, base, fld) => typed(ty, new Accessor(base, new GetProp(fld)));

const stats4Fn = typed(new Func([iTy], rec4Ty), new Abs([p('x', 0)],
  typed(rec4Ty, new Let(new Just('h'), 1, call(bitmixVar, [loc(iTy, 'x', 0)], iTy),
    typed(rec4Ty, new Lit(new LitRecord([
      new Prop('z', bitI(OpIntBitAnd.value, loc(iTy, 'h', 1), litI(1023))),
      new Prop('a', bitI(OpIntBitXor.value, loc(iTy, 'h', 1), loc(iTy, 'x', 0))),
      new Prop('m', binI(OpSubtract.value, loc(iTy, 'h', 1), litI(500))),
      new Prop('b', binI(OpAdd.value, loc(iTy, 'h', 1), litI(500))),
    ])))))));
const stats4Var = modVar(M, 'stats4', new Func([iTy], rec4Ty));

const mapFlatRec4 = typed(new Func([arrI], arrRec4), new Abs([p('xs', 0)],
  arrayMap(typed(new Func([iTy], rec4Ty), new Abs([p('x', 1)],
    call(stats4Var, [loc(iTy, 'x', 1)], rec4Ty))), loc(arrI, 'xs', 0), arrRec4)));

const mapWithIdxFlatRec2 = typed(new Func([iTy, arrI], arrRec2), new Abs([p('salt', 0), p('xs', 1)],
  arrayMapWithIndex(typed(new Func([iTy, iTy], rec2Ty), new Abs([p('idx', 2), p('x', 3)],
    typed(rec2Ty, new Let(new Just('h'), 4,
      call(bitmixVar, [bitI(OpIntBitXor.value, binI(OpAdd.value, loc(iTy, 'x', 3), loc(iTy, 'salt', 0)), loc(iTy, 'idx', 2))], iTy),
      typed(rec2Ty, new Lit(new LitRecord([
        new Prop('a', loc(iTy, 'h', 4)),
        new Prop('b', binI(OpAdd.value, loc(iTy, 'h', 4), loc(iTy, 'idx', 2))),
      ]))))))), loc(arrI, 'xs', 1), arrRec2)));

const foldRangeRec4Mixed = typed(new Func([iTy, iTy], rec4Ty), new Abs([p('lo', 0), p('hi', 1)],
  arrayFoldl(
    typed(new Func([rec4Ty, iTy], rec4Ty), new Abs([p('acc', 2), p('i', 3)],
      typed(rec4Ty, new Let(new Just('s'), 4, call(stats4Var, [loc(iTy, 'i', 3)], rec4Ty),
        typed(rec4Ty, new Lit(new LitRecord([
          new Prop('z', binI(OpAdd.value, getProp(iTy, loc(rec4Ty, 'acc', 2), 'z'), getProp(iTy, loc(rec4Ty, 's', 4), 'z'))),
          new Prop('a', bitI(OpIntBitXor.value, getProp(iTy, loc(rec4Ty, 'acc', 2), 'a'), getProp(iTy, loc(rec4Ty, 's', 4), 'a'))),
          new Prop('m', typed(iTy, new Branch(
            [new Pair(ordI(OpLt.value, getProp(iTy, loc(rec4Ty, 'acc', 2), 'm'), getProp(iTy, loc(rec4Ty, 's', 4), 'm')),
              getProp(iTy, loc(rec4Ty, 'acc', 2), 'm'))],
            getProp(iTy, loc(rec4Ty, 's', 4), 'm')))),
          new Prop('b', typed(iTy, new Branch(
            [new Pair(ordI(OpGt.value, getProp(iTy, loc(rec4Ty, 'acc', 2), 'b'), getProp(iTy, loc(rec4Ty, 's', 4), 'b')),
              getProp(iTy, loc(rec4Ty, 'acc', 2), 'b'))],
            getProp(iTy, loc(rec4Ty, 's', 4), 'b')))),
        ]))))))),
    typed(rec4Ty, new Lit(new LitRecord([
      new Prop('z', litI(0)), new Prop('a', litI(0)), new Prop('m', litI(2147483647)), new Prop('b', litI(-2147483648)),
    ]))),
    arrayRange(loc(iTy, 'lo', 0), loc(iTy, 'hi', 1)), rec4Ty)));

const foldRangeRec2Update = typed(new Func([iTy, iTy], rec2Ty), new Abs([p('lo', 0), p('hi', 1)],
  arrayFoldl(
    typed(new Func([rec2Ty, iTy], rec2Ty), new Abs([p('acc', 2), p('i', 3)],
      typed(rec2Ty, new Let(new Just('h'), 4, call(bitmixVar, [loc(iTy, 'i', 3)], iTy),
        typed(rec2Ty, new Update(loc(rec2Ty, 'acc', 2), [
          new Prop('a', binI(OpAdd.value, getProp(iTy, loc(rec2Ty, 'acc', 2), 'a'), loc(iTy, 'h', 4))),
          new Prop('b', bitI(OpIntBitOr.value, getProp(iTy, loc(rec2Ty, 'acc', 2), 'b'), loc(iTy, 'h', 4))),
        ])))))),
    typed(rec2Ty, new Lit(new LitRecord([new Prop('a', litI(0)), new Prop('b', litI(0))]))),
    arrayRange(loc(iTy, 'lo', 0), loc(iTy, 'hi', 1)), rec2Ty)));

// Rejections: record containing Number / String, and non-associative subtraction fold
const mapRecWithNum = typed(new Func([arrI], arrRecNum), new Abs([p('xs', 0)],
  arrayMap(typed(new Func([iTy], recNumTy), new Abs([p('x', 1)],
    typed(recNumTy, new Lit(new LitRecord([
      new Prop('a', call(bitmixVar, [loc(iTy, 'x', 1)], iTy)),
      new Prop('f', litN(1.5)),
    ]))))), loc(arrI, 'xs', 0), arrRecNum)));

const mapRecWithStr = typed(new Func([arrI], arrRecStr), new Abs([p('xs', 0)],
  arrayMap(typed(new Func([iTy], recStrTy), new Abs([p('x', 1)],
    typed(recStrTy, new Lit(new LitRecord([
      new Prop('a', call(bitmixVar, [loc(iTy, 'x', 1)], iTy)),
      new Prop('s', litS('ok')),
    ]))))), loc(arrI, 'xs', 0), arrRecStr)));

const foldRangeRecNonAssoc = typed(new Func([iTy, iTy], rec2Ty), new Abs([p('lo', 0), p('hi', 1)],
  arrayFoldl(
    typed(new Func([rec2Ty, iTy], rec2Ty), new Abs([p('acc', 2), p('i', 3)],
      typed(rec2Ty, new Lit(new LitRecord([
        new Prop('a', binI(OpSubtract.value, getProp(iTy, loc(rec2Ty, 'acc', 2), 'a'), call(bitmixVar, [loc(iTy, 'i', 3)], iTy))),
        new Prop('b', binI(OpAdd.value, getProp(iTy, loc(rec2Ty, 'acc', 2), 'b'), litI(1))),
      ]))))),
    typed(rec2Ty, new Lit(new LitRecord([new Prop('a', litI(0)), new Prop('b', litI(0))]))),
    arrayRange(loc(iTy, 'lo', 0), loc(iTy, 'hi', 1)), rec2Ty)));

const arities = mapFromFoldable(ordString)(foldableArray)([
  new Tuple('Partial_Unsafe_unsafeCrashWith', new Func([sTy], anyTy)),
  new Tuple(`${M}_bitmix`, new Func([iTy], iTy)),
  new Tuple(`${M}_heavyNum`, new Func([nTy], nTy)),
  new Tuple(`${M}_bigMul`, new Func([iTy], iTy)),
  new Tuple(`${M}_stats4`, new Func([iTy], rec4Ty)),
]);

const bindings = [
  { recursive: false, bindings: [new Tuple('bitmix', bitmixFn)] },
  { recursive: false, bindings: [new Tuple('heavyNum', heavyNumFn)] },
  { recursive: false, bindings: [new Tuple('bigMul', bigMulFn)] },
  { recursive: false, bindings: [new Tuple('mapIntHeavy', mapIntHeavy)] },
  { recursive: false, bindings: [new Tuple('mapIntCapture1', mapIntCapture1)] },
  { recursive: false, bindings: [new Tuple('mapIntCapture2', mapIntCapture2)] },
  { recursive: false, bindings: [new Tuple('mapIntToBool', mapIntToBool)] },
  { recursive: false, bindings: [new Tuple('mapBoolToInt', mapBoolToInt)] },
  { recursive: false, bindings: [new Tuple('foldMapSlice', foldMapSlice)] },
  { recursive: false, bindings: [new Tuple('foldMapRange', foldMapRange)] },
  { recursive: false, bindings: [new Tuple('foldSumPlain', foldSumPlain)] },
  { recursive: false, bindings: [new Tuple('parTraversePure', parTraversePure)] },
  { recursive: false, bindings: [new Tuple('parTraverseEffectful', parTraverseEffectful)] },
  { recursive: false, bindings: [new Tuple('mapIntLight', mapIntLight)] },
  { recursive: false, bindings: [new Tuple('mapNumHeavy', mapNumHeavy)] },
  { recursive: false, bindings: [new Tuple('mapStrHeavy', mapStrHeavy)] },
  { recursive: false, bindings: [new Tuple('mapBigMul', mapBigMul)] },
  { recursive: false, bindings: [new Tuple('mapUnsafePartial', mapUnsafePartial)] },
  { recursive: false, bindings: [new Tuple('stats4', stats4Fn)] },
  { recursive: false, bindings: [new Tuple('mapFlatRec4', mapFlatRec4)] },
  { recursive: false, bindings: [new Tuple('mapWithIdxFlatRec2', mapWithIdxFlatRec2)] },
  { recursive: false, bindings: [new Tuple('foldRangeRec4Mixed', foldRangeRec4Mixed)] },
  { recursive: false, bindings: [new Tuple('foldRangeRec2Update', foldRangeRec2Update)] },
  { recursive: false, bindings: [new Tuple('mapRecWithNum', mapRecWithNum)] },
  { recursive: false, bindings: [new Tuple('mapRecWithStr', mapRecWithStr)] },
  { recursive: false, bindings: [new Tuple('foldRangeRecNonAssoc', foldRangeRecNonAssoc)] },
];

const coreFnMod = {
  name: M,
  imports: [],
  exports: bindings.map(g => g.bindings[0].value0),
  reExports: emptyMap,
  foreign: [],
  decls: [],
  classDecls: [],
  dataDecls: [],
};

const backendMod = {
  name: M,
  imports: emptySet,
  exports: emptySet,
  foreign: emptyMap,
  dataDecls: [],
  classDecls: [],
  bindings,
};

const knownShapes = setFromFoldable(foldableArray)(ordString)(['a,b,m,z', 'a,b', 'a,f', 'a,s']);
const typedRecLayouts = mapFromFoldable(ordString)(foldableArray)([
  new Tuple('Record_a_b_m_z', mapFromFoldable(ordString)(foldableArray)([
    new Tuple('a', FieldInt.value), new Tuple('b', FieldInt.value), new Tuple('m', FieldInt.value), new Tuple('z', FieldInt.value),
  ])),
  new Tuple('Record_a_b', mapFromFoldable(ordString)(foldableArray)([
    new Tuple('a', FieldInt.value), new Tuple('b', FieldInt.value),
  ])),
]);

function emit({ devMode = false, autoPar = true, autoGpu = true, threaded = false }) {
  const options = {
    threaded,
    moduleValues: emptySet,
    moduleExports: emptySet,
    fieldRenames: emptyMap,
    knownRecordShapes: knownShapes,
    jsonSchemas: false,
    jsonLayouts: false,
    jsonArrays: false,
    uncurriedFns: emptySet,
    externalStrBorrowFns: emptyMap,
  };
  return codegenModuleWithRouting(devMode)(autoPar)(autoGpu)(emptySet)(emptyMap)(emptyMap)(typedRecLayouts)(options)(emptySet)(arities)(emptyMap)(coreFnMod)(backendMod);
}

function extractFn(rs, name) {
  const marker = `pub fn ${name}(`;
  const start = rs.indexOf(marker);
  assert.notEqual(start, -1, `Missing function ${name}`);
  const next = rs.indexOf('\npub fn ', start + marker.length);
  return next === -1 ? rs.slice(start) : rs.slice(start, next);
}

test('3-tier GPU routing structural assertions, WGSL emission, and strict conservative rejections', () => {
  const rsGpu = emit({ devMode: false, autoPar: true, autoGpu: true });
  const rsNoGpu = emit({ devMode: false, autoPar: true, autoGpu: false });
  const rsDev = emit({ devMode: true, autoPar: true, autoGpu: true });

  // --no-gpu and --dev emit zero purust_gpu calls
  assert.equal(rsNoGpu.includes('purust_gpu::'), false, '--no-gpu must emit zero purust_gpu calls');
  assert.equal(rsDev.includes('purust_gpu::'), false, '--dev must emit zero purust_gpu calls');

  // Eligible heavy bit-exact Int/Boolean kernels emit purust_gpu + WGSL (incl. Phase 4A lazy GPU residence)
  assert.match(extractFn(rsGpu, 'AutoGpuTest_mapIntHeavy'), /purust_gpu::try_map_i32_resident\(/);
  assert.match(extractFn(rsGpu, 'AutoGpuTest_mapIntHeavy'), /purust_gpu::try_map_i32_from_native\(/);
  assert.match(extractFn(rsGpu, 'AutoGpuTest_mapIntHeavy'), /@compute @workgroup_size\(256\)/);
  assert.match(extractFn(rsGpu, 'AutoGpuTest_mapIntCapture1'), /purust_gpu::try_map_i32_resident\(/);
  assert.match(extractFn(rsGpu, 'AutoGpuTest_mapIntCapture1'), /var<uniform> u_params/);
  assert.match(extractFn(rsGpu, 'AutoGpuTest_mapIntCapture2'), /purust_gpu::try_map_i32_resident\(/);
  assert.match(extractFn(rsGpu, 'AutoGpuTest_mapIntCapture2'), /struct KernelParams/);
  assert.match(extractFn(rsGpu, 'AutoGpuTest_mapIntToBool'), /purust_gpu::try_map_i32_to_bool\(/);
  assert.match(extractFn(rsGpu, 'AutoGpuTest_mapBoolToInt'), /purust_gpu::try_map_bool_to_i32\(/);
  assert.match(extractFn(rsGpu, 'AutoGpuTest_foldMapSlice'), /purust_gpu::try_fold_i32\(/);
  assert.match(extractFn(rsGpu, 'AutoGpuTest_foldMapSlice'), /purust_gpu::try_fold_i32_from_native\(/);
  assert.match(extractFn(rsGpu, 'AutoGpuTest_foldMapSlice'), /var<workgroup> wg_acc/);
  assert.match(extractFn(rsGpu, 'AutoGpuTest_foldMapRange'), /purust_gpu::try_fold_range_i32\(/);
  assert.match(extractFn(rsGpu, 'AutoGpuTest_foldMapRange'), /var<uniform> u_range: vec4<i32>/);
  // Plain associative fold supports cross-module GPU-resident arrays via purust_core trait without importing purust_gpu
  assert.match(extractFn(rsGpu, 'AutoGpuTest_foldSumPlain'), /try_fold_lazy_i32\(/);
  assert.equal(extractFn(rsGpu, 'AutoGpuTest_foldSumPlain').includes('purust_gpu::'), false, 'plain fold must not depend on purust_gpu');

  // Strictly rejected kernels emit ZERO purust_gpu calls
  assert.equal(extractFn(rsGpu, 'AutoGpuTest_mapIntLight').includes('purust_gpu::'), false, 'light map must stay on CPU');
  // Phase 11.1: heavy Array Number NEVER silently lowers to f32; only native SHADER_F64 gated by has_shader_f64()
  const mapNumHeavyFn = extractFn(rsGpu, 'AutoGpuTest_mapNumHeavy');
  assert.equal(mapNumHeavyFn.includes('try_map_f32'), false, 'Array Number must NOT silently lower to f32 GPU');
  assert.equal(mapNumHeavyFn.includes('array<f32>'), false, 'Array Number WGSL must NOT emit f32');
  assert.match(mapNumHeavyFn, /purust_gpu::has_shader_f64\(\)/);
  assert.match(mapNumHeavyFn, /purust_gpu::try_map_f64_to_f64\(/);
  assert.match(mapNumHeavyFn, /array<f64>/);
  assert.equal(extractFn(rsGpu, 'AutoGpuTest_mapStrHeavy').includes('purust_gpu::'), false, 'Array String must stay on CPU');
  assert.equal(extractFn(rsGpu, 'AutoGpuTest_mapBigMul').includes('purust_gpu::'), false, 'large const Int mul (>2^21) must stay on CPU');
  assert.equal(extractFn(rsGpu, 'AutoGpuTest_mapUnsafePartial').includes('purust_gpu::'), false, 'Partial/unsafeCrashWith must stay on CPU');

  // Conditional runtime crate sanity (including Phase 4A resident buffer pool & reductions)
  assert.match(gpuRuntimeCrateCargo, /wgpu = "25"/);
  assert.match(gpuRuntimeCrateCargo, /pollster = "0.4"/);
  assert.match(gpuRuntimeCrateCargo, /purust_core = \{ path = "\.\.\/purust_core" \}/);
  assert.match(gpuRuntimeCrateLib, /PURUST_NO_GPU/);
  assert.match(gpuRuntimeCrateLib, /try_fold_range_i32/);
  assert.match(gpuRuntimeCrateLib, /struct GpuResidentI32/);
  assert.match(gpuRuntimeCrateLib, /LazyInt32Backing for GpuResidentI32/);
  assert.match(gpuRuntimeCrateLib, /try_map_i32_from_native/);

  // Phase 4B: Control.Parallel.parTraverse (pure <<< f) lowers in threaded mode to purust_aff_from_blocking + 3-tier map
  const rsThreaded = emit({ devMode: false, autoPar: true, autoGpu: true, threaded: true });
  const pureAffFn = extractFn(rsThreaded, 'AutoGpuTest_parTraversePure');
  assert.match(pureAffFn, /Purs_Effect_Aff::purust_aff_from_blocking\(/);
  assert.match(pureAffFn, /purust_gpu::try_map_i32_resident\(/);
  assert.equal(pureAffFn.includes('Effect_Aff__sequential('), false, 'pure parTraverse must bypass Aff fiber tree');
  // Effectful parTraverse stays untouched on Effect_Aff__sequential
  const effAffFn = extractFn(rsThreaded, 'AutoGpuTest_parTraverseEffectful');
  assert.match(effAffFn, /Effect_Aff__sequential\(/);
  assert.equal(effAffFn.includes('purust_aff_from_blocking'), false, 'effectful parTraverse must stay on Aff fibers');

  // Phase 5.2 + Phase 9.4: General flat Int-record 3-tier map (resident VRAM words) & associative range fold
  const mapRec4Fn = extractFn(rsGpu, 'AutoGpuTest_mapFlatRec4');
  assert.match(mapRec4Fn, /purust_gpu::try_map_i32_to_words_resident\(/);
  assert.match(mapRec4Fn, /par_map_slice\(/);
  // Non-alphabetical { z, a, m, b } maps WGSL words [z@0, a@1, m@2, b@3] to Rust struct fields
  assert.match(mapRec4Fn, /Record_a_b_m_z \{ z: __chunk\[0\], a: __chunk\[1\], m: __chunk\[2\], b: __chunk\[3\]/);

  const mapRec2Fn = extractFn(rsGpu, 'AutoGpuTest_mapWithIdxFlatRec2');
  assert.match(mapRec2Fn, /purust_gpu::try_map_i32_to_words_resident\(/);
  assert.match(mapRec2Fn, /par_map_indexed_slice\(/);

  const foldRec4Fn = extractFn(rsGpu, 'AutoGpuTest_foldRangeRec4Mixed');
  assert.match(foldRec4Fn, /purust_gpu::try_fold_range_i32_vec\(/);
  assert.match(foldRec4Fn, /par_foldl_range_arr::<4, _, _>\(/);
  // Sorted field order (a:xor=4, b:max=6, m:min=5, z:add=0)
  assert.match(foldRec4Fn, /&\[4u8, 6u8, 5u8, 0u8\]/);

  const foldRec2UpdFn = extractFn(rsGpu, 'AutoGpuTest_foldRangeRec2Update');
  assert.match(foldRec2UpdFn, /purust_gpu::try_fold_range_i32_vec\(/);
  assert.match(foldRec2UpdFn, /par_foldl_range_arr::<2, _, _>\(/);
  assert.match(foldRec2UpdFn, /&\[0u8, 3u8\]/);

  // --no-gpu preserves 2-tier CPU record routing with zero GPU calls
  assert.match(extractFn(rsNoGpu, 'AutoGpuTest_mapFlatRec4'), /par_map_slice\(/);
  assert.match(extractFn(rsNoGpu, 'AutoGpuTest_foldRangeRec4Mixed'), /par_foldl_range_arr::<4, _, _>\(/);

  // Strict negative rejections for mixed-type records & non-associative record fold
  assert.equal(extractFn(rsGpu, 'AutoGpuTest_mapRecWithNum').includes('purust_gpu::'), false, 'record with Number must not route to GPU');
  assert.equal(extractFn(rsGpu, 'AutoGpuTest_mapRecWithStr').includes('purust_gpu::'), false, 'record with String must not route to GPU');
  assert.equal(extractFn(rsGpu, 'AutoGpuTest_foldRangeRecNonAssoc').includes('purust_gpu::'), false, 'non-associative record fold must not route to GPU');
  assert.equal(extractFn(rsGpu, 'AutoGpuTest_foldRangeRecNonAssoc').includes('par_foldl_range_arr'), false, 'non-associative record fold must stay sequential');
  assert.match(gpuRuntimeCrateLib, /pub fn try_map_i32_to_words/);
  assert.match(gpuRuntimeCrateLib, /pub fn try_fold_range_i32_vec/);
});
