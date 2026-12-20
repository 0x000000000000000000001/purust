// Generalized multi-type & edge-case tests for Phase 2 auto-parallelization
// (1 core -> N cores CPU routing on Data.Array in both Rc and Arc --threaded modes):
// - Array Int: map (top-level Var & lambda), mapWithIndex, zipWith (distinct + aliased),
//   filter, foldl (+, bounded *, and, or, xor, min, max), fused foldl+map+range, fused foldl+map+slice,
//   modular 32-bit overflow, minBound/maxBound, and unbounded foldl (*) staying sequential.
// - Array Number: map, zipWith (distinct + aliased), filter with NaN / -0.0 / +0.0 / +-Inf bit-exactness,
//   and foldl (+) 0.0 strictly sequential (both structurally and via non-associative IEEE-754 witness).
// - Array Boolean: map Int -> Boolean and heavy map Boolean -> Int.
// - Array Record, Array ADT, Array String, String-capturing closures: conservative 1-core fallback in Rc
//   (0 rustc errors) and multi-core parallelization in Arc (--threaded) mode.
// - ValueEnum capture/output, nested parallel map inside map (no deadlock), Partial/unsafeCrashWith rejection,
//   --no-auto-par codegen flag, PURUST_NO_AUTO_PAR=1, and PURUST_ROUTE_TRACE=1 diagnostics.
import assert from 'node:assert/strict';
import test from 'node:test';
import { mkdtempSync, writeFileSync, rmSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { spawnSync } from 'node:child_process';
import { fileURLToPath } from 'node:url';
import {
  codegenModuleWithAutoPar,
  codegenPrelude,
} from '../../output/Purust.CodeGen/index.js';
import { empty as emptyMap, fromFoldable as mapFromFoldable } from '../../output/Data.Map/index.js';
import { empty as emptySet, fromFoldable as setFromFoldable, singleton as setSingleton } from '../../output/Data.Set/index.js';
import { foldableArray } from '../../output/Data.Foldable/index.js';
import { ordString } from '../../output/Data.Ord/index.js';
import { ordTuple } from '../../output/Data.Tuple/index.js';
import { Just, Nothing } from '../../output/Data.Maybe/index.js';
import { Tuple } from '../../output/Data.Tuple/index.js';
import {
  ADT, Any, Array as ArrTy, Boolean as Bool, Func, Int, LitBoolean, LitInt, LitNumber,
  LitString, Number as NumTy, Qualified, Record, Row, String as StrTy,
} from '../../output/PureScript.Backend.Optimizer.CoreFn/index.js';
import {
  Abs, Accessor, App, Branch, CtorSaturated, GetCtorField, GetProp,
  LetRec, Lit, Local, Op1, Op2, OpAdd, OpEq, OpGt, OpIntBitAnd, OpIntBitOr,
  OpIntBitShiftLeft, OpIntBitXor, OpIntBitZeroFillShiftRight, OpIntNum, OpIntOrd,
  OpIsTag, OpLt, OpMultiply, OpNumberNum, OpNumberOrd, OpStringOrd, OpSubtract,
  Pair, PrimOp, Typed, Var,
} from '../../output/PureScript.Backend.Optimizer.Syntax/index.js';
import { threadedPrelude, threadedRust } from '../../src/Purust/Threading.js';

const runtimePath = fileURLToPath(new URL('../../runtime/perceus_ptr/src/lib.rs', import.meta.url));

const M = 'AutoParTest';
const iTy = Int.value;
const nTy = NumTy.value;
const bTy = Bool.value;
const sTy = StrTy.value;
const anyTy = Any.value;
const arrI = new ArrTy(iTy);
const arrN = new ArrTy(nTy);
const arrB = new ArrTy(bTy);
const arrS = new ArrTy(sTy);
const recTy = new Record(new Row([new Tuple('a', iTy), new Tuple('b', iTy)], Nothing.value));
const arrRec = new ArrTy(recTy);
const itemTy = new ADT('Item', [M, 'Item'], []);
const arrItem = new ArrTy(itemTy);
const colorTy = new ADT('Color', [M, 'Color'], []);

const q = (name, mod = M) => new Qualified(mod === null ? Nothing.value : new Just(mod), name);
const typed = (t, e) => new Typed(t, e);
const p = (name, lvl) => new Tuple(new Just(name), lvl);
const loc = (t, name, lvl) => typed(t, new Local(new Just(name), lvl));
const litI = n => typed(iTy, new Lit(new LitInt(n)));
const litN = n => typed(nTy, new Lit(new LitNumber(n)));
const litB = b => typed(bTy, new Lit(new LitBoolean(b)));
const litS = s => typed(sTy, new Lit(new LitString(s)));
const binI = (op, a, b) => typed(iTy, new PrimOp(new Op2(new OpIntNum(op), a, b)));
const bitI = (op, a, b) => typed(iTy, new PrimOp(new Op2(op, a, b)));
const ordI = (op, a, b) => typed(bTy, new PrimOp(new Op2(new OpIntOrd(op), a, b)));
const binN = (op, a, b) => typed(nTy, new PrimOp(new Op2(new OpNumberNum(op), a, b)));
const ordN = (op, a, b) => typed(bTy, new PrimOp(new Op2(new OpNumberOrd(op), a, b)));
const eqS = (a, b) => typed(bTy, new PrimOp(new Op2(new OpStringOrd(OpEq.value), a, b)));
const isTag = (ctor, a) => typed(bTy, new PrimOp(new Op1(new OpIsTag(q(ctor)), a)));
const getProp = (fTy, base, k) => typed(fTy, new Accessor(base, new GetProp(k)));
const ctorField = (tyName, ctor, idx, fTy, base) =>
  typed(fTy, new Accessor(base, new GetCtorField(q(tyName), 'Sum', tyName, ctor, `value${idx}`, idx)));
const call = (fnExpr, args, retTy) => typed(retTy, new App(fnExpr, args));
const modVar = (mod, name, ty) => typed(ty, new Var(q(name, mod)));

// Heavy pure Int -> Int loop (32 rounds of modular bit-mixing).
// Guaranteed pure, total, bit-exact 32-bit Int, and triggers low minLen (~500).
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
    call(loc(new Func([iTy, iTy], iTy), 'go', 10), [litI(32), loc(iTy, 'x0', 0)], iTy)))));

// Heavy pure Number -> Number loop (16 rounds of exact-bit-preserving f64 arithmetic:
// v * 0.5 + v * 0.5 preserves NaN, -0.0, +0.0, +Inf, -Inf and normal finite floats bit-for-bit!).
const heavyNumFn = typed(new Func([nTy], nTy), new Abs([p('x0', 0)],
  typed(nTy, new LetRec(20, [new Tuple('go', typed(new Func([iTy, nTy], nTy),
    new Abs([p('k', 21), p('v', 22)],
      typed(nTy, new Branch([new Pair(ordI(OpEq.value, loc(iTy, 'k', 21), litI(0)), loc(nTy, 'v', 22))],
        call(loc(new Func([iTy, nTy], nTy), 'go', 20), [
          binI(OpSubtract.value, loc(iTy, 'k', 21), litI(1)),
          binN(OpAdd.value,
            binN(OpMultiply.value, loc(nTy, 'v', 22), litN(0.5)),
            binN(OpMultiply.value, loc(nTy, 'v', 22), litN(0.5))),
        ], nTy))))))],
    call(loc(new Func([iTy, nTy], nTy), 'go', 20), [litI(16), loc(nTy, 'x0', 0)], nTy)))));

const bitmixVar = modVar(M, 'bitmix', new Func([iTy], iTy));
const heavyNumVar = modVar(M, 'heavyNum', new Func([nTy], nTy));

const mandelStepFn = typed(new Func([iTy, iTy], iTy), new Abs([p('idx', 0), p('v', 1)],
  call(bitmixVar, [bitI(OpIntBitXor.value, loc(iTy, 'v', 1), loc(iTy, 'idx', 0))], iTy)));
const mandelStepVar = modVar(M, 'mandelStep', new Func([iTy, iTy], iTy));

const mandelPartialFn = typed(new Func([iTy, iTy, iTy], iTy), new Abs([p('size', 0), p('idx', 1), p('v', 2)],
  call(bitmixVar, [bitI(OpIntBitXor.value, binI(OpAdd.value, loc(iTy, 'v', 2), loc(iTy, 'size', 0)), loc(iTy, 'idx', 1))], iTy)));
const mandelPartialVar = modVar(M, 'mandelPartial', new Func([iTy, iTy, iTy], iTy));

const heavyPredFn = typed(new Func([iTy], bTy), new Abs([p('x', 0)],
  ordI(OpEq.value, bitI(OpIntBitAnd.value, call(bitmixVar, [loc(iTy, 'x', 0)], iTy), litI(1)), litI(0))));
const heavyPredVar = modVar(M, 'heavyPred', new Func([iTy], bTy));

const heavyNumPredFn = typed(new Func([nTy], bTy), new Abs([p('x', 0)],
  ordN(OpGt.value, call(heavyNumVar, [loc(nTy, 'x', 0)], nTy), litN(0.0))));
const heavyNumPredVar = modVar(M, 'heavyNumPred', new Func([nTy], bTy));

const heavyCombineFn = typed(new Func([iTy, iTy], iTy), new Abs([p('a', 0), p('b', 1)],
  call(bitmixVar, [bitI(OpIntBitXor.value, loc(iTy, 'a', 0), binI(OpAdd.value, loc(iTy, 'b', 1), litI(3)))], iTy)));
const heavyCombineVar = modVar(M, 'heavyCombine', new Func([iTy, iTy], iTy));

const heavyNumCombineFn = typed(new Func([nTy, nTy], nTy), new Abs([p('a', 0), p('b', 1)],
  binN(OpAdd.value, call(heavyNumVar, [loc(nTy, 'a', 0)], nTy), call(heavyNumVar, [loc(nTy, 'b', 1)], nTy))));
const heavyNumCombineVar = modVar(M, 'heavyNumCombine', new Func([nTy, nTy], nTy));

const boolToIntFn = typed(new Func([bTy], iTy), new Abs([p('b', 0)],
  call(bitmixVar, [typed(iTy, new Branch([new Pair(loc(bTy, 'b', 0), litI(12345))], litI(67890)))], iTy)));
const boolToIntVar = modVar(M, 'boolToInt', new Func([bTy], iTy));

const recWorkFn = typed(new Func([recTy], iTy), new Abs([p('r', 0)],
  call(bitmixVar, [binI(OpAdd.value, getProp(iTy, loc(recTy, 'r', 0), 'a'), getProp(iTy, loc(recTy, 'r', 0), 'b'))], iTy)));
const recWorkVar = modVar(M, 'recWork', new Func([recTy], iTy));

const adtWorkFn = typed(new Func([itemTy], iTy), new Abs([p('it', 0)],
  call(bitmixVar, [
    typed(iTy, new Branch([
      new Pair(isTag('ItemA', loc(itemTy, 'it', 0)), ctorField('Item', 'ItemA', 0, iTy, loc(itemTy, 'it', 0))),
    ], binI(OpAdd.value,
      ctorField('Item', 'ItemB', 0, iTy, loc(itemTy, 'it', 0)),
      ctorField('Item', 'ItemB', 1, iTy, loc(itemTy, 'it', 0))))),
  ], iTy)));
const adtWorkVar = modVar(M, 'adtWork', new Func([itemTy], iTy));

const mkItemBoxedFn = typed(new Func([iTy], anyTy), new Abs([p('i', 0)],
  typed(itemTy, new Branch([
    new Pair(ordI(OpEq.value, bitI(OpIntBitAnd.value, loc(iTy, 'i', 0), litI(1)), litI(0)),
      typed(itemTy, new CtorSaturated(q('ItemA'), 'Sum', 'Item', 'ItemA', [new Tuple('value0', loc(iTy, 'i', 0))]))),
  ], typed(itemTy, new CtorSaturated(q('ItemB'), 'Sum', 'Item', 'ItemB', [
    new Tuple('value0', loc(iTy, 'i', 0)),
    new Tuple('value1', binI(OpMultiply.value, loc(iTy, 'i', 0), litI(2))),
  ]))))));

const strWorkFn = typed(new Func([sTy], iTy), new Abs([p('s', 0)],
  call(bitmixVar, [typed(iTy, new Branch([new Pair(eqS(loc(sTy, 's', 0), litS('hi')), litI(7))], litI(13)))], iTy)));
const strWorkVar = modVar(M, 'strWork', new Func([sTy], iTy));

// ValueEnum output (Int -> Color) and capture (Color -> Array Int -> Array Int)
const intToColorFn = typed(new Func([iTy], colorTy), new Abs([p('x', 0)],
  typed(colorTy, new Branch([
    new Pair(ordI(OpEq.value, bitI(OpIntBitAnd.value, call(bitmixVar, [loc(iTy, 'x', 0)], iTy), litI(1)), litI(0)),
      typed(colorTy, new CtorSaturated(q('Red'), 'Sum', 'Color', 'Red', []))),
  ], typed(colorTy, new CtorSaturated(q('Blue'), 'Sum', 'Color', 'Blue', []))))));
const intToColorVar = modVar(M, 'intToColor', new Func([iTy], colorTy));

// Array intrinsic call builders
const arrayMap = (fn, arr, outArrTy) =>
  call(modVar('Data.Functor', 'arrayMap', anyTy), [fn, arr], outArrTy);
const arrayMapWithIndex = (fn, arr, outArrTy) =>
  call(modVar('Data.FunctorWithIndex', 'mapWithIndexArray', anyTy), [fn, arr], outArrTy);
const arrayFilter = (pred, arr, arrTy) =>
  call(modVar('Data.Array', 'filterImpl', anyTy), [pred, arr], arrTy);
const arrayZipWith = (fn, xs, ys, outArrTy) =>
  call(modVar('Data.Array', 'zipWithImpl', anyTy), [fn, xs, ys], outArrTy);
const arrayFoldl = (fn, init, arr, retTy) =>
  call(modVar('Data.Foldable', 'foldlArray', anyTy), [fn, init, arr], retTy);
const arrayRange = (lo, hi) =>
  call(modVar('Data.Array', 'range', new Func([iTy, iTy], arrI)), [lo, hi], arrI);

// Array operations under test
const mapIntBitmix = typed(new Func([arrI], arrI), new Abs([p('xs', 0)],
  arrayMap(bitmixVar, loc(arrI, 'xs', 0), arrI)));

const mapIntIndexed = typed(new Func([arrI], arrI), new Abs([p('xs', 0)],
  arrayMapWithIndex(mandelStepVar, loc(arrI, 'xs', 0), arrI)));

const mapIntPartialIndexed = typed(new Func([arrI], arrI), new Abs([p('xs', 0)],
  arrayMapWithIndex(call(mandelPartialVar, [litI(100)], new Func([iTy, iTy], iTy)), loc(arrI, 'xs', 0), arrI)));

const zipInt = typed(new Func([arrI, arrI], arrI), new Abs([p('xs', 0), p('ys', 1)],
  arrayZipWith(heavyCombineVar, loc(arrI, 'xs', 0), loc(arrI, 'ys', 1), arrI)));

const filterInt = typed(new Func([arrI], arrI), new Abs([p('xs', 0)],
  arrayFilter(heavyPredVar, loc(arrI, 'xs', 0), arrI)));

const foldIntAdd = typed(new Func([arrI], iTy), new Abs([p('xs', 0)],
  arrayFoldl(
    typed(new Func([iTy, iTy], iTy), new Abs([p('acc', 1), p('x', 2)],
      binI(OpAdd.value, loc(iTy, 'acc', 1), call(bitmixVar, [loc(iTy, 'x', 2)], iTy)))),
    litI(0), loc(arrI, 'xs', 0), iTy)));

const foldIntBoundedMul = typed(new Func([arrI], iTy), new Abs([p('xs', 0)],
  arrayFoldl(
    typed(new Func([iTy, iTy], iTy), new Abs([p('acc', 1), p('x', 2)],
      binI(OpMultiply.value, loc(iTy, 'acc', 1),
        binI(OpAdd.value, bitI(OpIntBitAnd.value, call(bitmixVar, [loc(iTy, 'x', 2)], iTy), litI(15)), litI(1))))),
    litI(1), loc(arrI, 'xs', 0), iTy)));

const foldIntUnboundedMul = typed(new Func([arrI], iTy), new Abs([p('xs', 0)],
  arrayFoldl(
    typed(new Func([iTy, iTy], iTy), new Abs([p('acc', 1), p('x', 2)],
      binI(OpMultiply.value, loc(iTy, 'acc', 1), call(bitmixVar, [loc(iTy, 'x', 2)], iTy)))),
    litI(1), loc(arrI, 'xs', 0), iTy)));

const foldIntAnd = typed(new Func([arrI], iTy), new Abs([p('xs', 0)],
  arrayFoldl(
    typed(new Func([iTy, iTy], iTy), new Abs([p('acc', 1), p('x', 2)],
      bitI(OpIntBitAnd.value, loc(iTy, 'acc', 1), call(bitmixVar, [loc(iTy, 'x', 2)], iTy)))),
    litI(-1), loc(arrI, 'xs', 0), iTy)));

const foldIntOr = typed(new Func([arrI], iTy), new Abs([p('xs', 0)],
  arrayFoldl(
    typed(new Func([iTy, iTy], iTy), new Abs([p('acc', 1), p('x', 2)],
      bitI(OpIntBitOr.value, loc(iTy, 'acc', 1), call(bitmixVar, [loc(iTy, 'x', 2)], iTy)))),
    litI(0), loc(arrI, 'xs', 0), iTy)));

const foldIntXor = typed(new Func([arrI], iTy), new Abs([p('xs', 0)],
  arrayFoldl(
    typed(new Func([iTy, iTy], iTy), new Abs([p('acc', 1), p('x', 2)],
      bitI(OpIntBitXor.value, loc(iTy, 'acc', 1), call(bitmixVar, [loc(iTy, 'x', 2)], iTy)))),
    litI(0), loc(arrI, 'xs', 0), iTy)));

const foldIntMin = typed(new Func([arrI], iTy), new Abs([p('xs', 0)],
  arrayFoldl(
    typed(new Func([iTy, iTy], iTy), new Abs([p('acc', 1), p('x', 2)],
      typed(iTy, new Branch([new Pair(ordI(OpLt.value, loc(iTy, 'acc', 1), loc(iTy, 'x', 2)), loc(iTy, 'acc', 1))], loc(iTy, 'x', 2))))),
    litI(2147483647), loc(arrI, 'xs', 0), iTy)));

const foldIntMax = typed(new Func([arrI], iTy), new Abs([p('xs', 0)],
  arrayFoldl(
    typed(new Func([iTy, iTy], iTy), new Abs([p('acc', 1), p('x', 2)],
      typed(iTy, new Branch([new Pair(ordI(OpGt.value, loc(iTy, 'acc', 1), loc(iTy, 'x', 2)), loc(iTy, 'acc', 1))], loc(iTy, 'x', 2))))),
    litI(-2147483648), loc(arrI, 'xs', 0), iTy)));

const foldMapRange = typed(new Func([iTy, iTy], iTy), new Abs([p('lo', 0), p('hi', 1)],
  arrayFoldl(
    typed(new Func([iTy, iTy], iTy), new Abs([p('acc', 2), p('x', 3)],
      binI(OpAdd.value, loc(iTy, 'acc', 2), loc(iTy, 'x', 3)))),
    litI(0), arrayMap(bitmixVar, arrayRange(loc(iTy, 'lo', 0), loc(iTy, 'hi', 1)), arrI), iTy)));

const foldMapSlice = typed(new Func([arrI], iTy), new Abs([p('xs', 0)],
  arrayFoldl(
    typed(new Func([iTy, iTy], iTy), new Abs([p('acc', 1), p('x', 2)],
      bitI(OpIntBitXor.value, loc(iTy, 'acc', 1), loc(iTy, 'x', 2)))),
    litI(0), arrayMap(bitmixVar, loc(arrI, 'xs', 0), arrI), iTy)));

const mapNum = typed(new Func([arrN], arrN), new Abs([p('xs', 0)],
  arrayMap(heavyNumVar, loc(arrN, 'xs', 0), arrN)));

const zipNum = typed(new Func([arrN, arrN], arrN), new Abs([p('xs', 0), p('ys', 1)],
  arrayZipWith(heavyNumCombineVar, loc(arrN, 'xs', 0), loc(arrN, 'ys', 1), arrN)));

const filterNum = typed(new Func([arrN], arrN), new Abs([p('xs', 0)],
  arrayFilter(heavyNumPredVar, loc(arrN, 'xs', 0), arrN)));

const foldNumAdd = typed(new Func([arrN], nTy), new Abs([p('xs', 0)],
  arrayFoldl(
    typed(new Func([nTy, nTy], nTy), new Abs([p('acc', 1), p('x', 2)],
      binN(OpAdd.value, loc(nTy, 'acc', 1), call(heavyNumVar, [loc(nTy, 'x', 2)], nTy)))),
    litN(0.0), loc(arrN, 'xs', 0), nTy)));

const mapIntToBool = typed(new Func([arrI], arrB), new Abs([p('xs', 0)],
  arrayMap(heavyPredVar, loc(arrI, 'xs', 0), arrB)));

const mapBoolToInt = typed(new Func([arrB], arrI), new Abs([p('xs', 0)],
  arrayMap(boolToIntVar, loc(arrB, 'xs', 0), arrI)));

const mapIntToColor = typed(new Func([arrI], new ArrTy(colorTy)), new Abs([p('xs', 0)],
  arrayMap(intToColorVar, loc(arrI, 'xs', 0), new ArrTy(colorTy))));

const mapRec = typed(new Func([arrRec], arrI), new Abs([p('xs', 0)],
  arrayMap(recWorkVar, loc(arrRec, 'xs', 0), arrI)));

const mapAdt = typed(new Func([arrItem], arrI), new Abs([p('xs', 0)],
  arrayMap(adtWorkVar, loc(arrItem, 'xs', 0), arrI)));

const mapStr = typed(new Func([arrS], arrI), new Abs([p('xs', 0)],
  arrayMap(strWorkVar, loc(arrS, 'xs', 0), arrI)));

const mapCaptureStr = typed(new Func([sTy, arrI], arrI), new Abs([p('tag', 0), p('xs', 1)],
  arrayMap(
    typed(new Func([iTy], iTy), new Abs([p('x', 2)],
      call(bitmixVar, [typed(iTy, new Branch([new Pair(eqS(loc(sTy, 'tag', 0), litS('ok')), loc(iTy, 'x', 2))],
        binI(OpAdd.value, loc(iTy, 'x', 2), litI(1))))], iTy))),
    loc(arrI, 'xs', 1), arrI)));

const mapNested = typed(new Func([arrI], arrI), new Abs([p('xs', 0)],
  arrayMap(
    typed(new Func([iTy], iTy), new Abs([p('x', 1)],
      call(modVar(M, 'foldMapRange', new Func([iTy, iTy], iTy)),
        [loc(iTy, 'x', 1), binI(OpAdd.value, loc(iTy, 'x', 1), litI(600))], iTy))),
    loc(arrI, 'xs', 0), arrI)));

const mapUnsafePartial = typed(new Func([arrI], arrI), new Abs([p('xs', 0)],
  arrayMap(
    typed(new Func([iTy], iTy), new Abs([p('x', 1)],
      typed(iTy, new Branch([
        new Pair(ordI(OpLt.value, loc(iTy, 'x', 1), litI(0)),
          call(modVar('Partial.Unsafe', 'unsafeCrashWith', new Func([sTy], iTy)), [litS('neg')], iTy)),
      ], call(bitmixVar, [loc(iTy, 'x', 1)], iTy))))),
    loc(arrI, 'xs', 0), arrI)));

const valueEnums = setSingleton(new Tuple(M, 'Color'));

const arities = mapFromFoldable(ordString)(foldableArray)([
  new Tuple(`${M}_ItemA`, new Func([iTy], itemTy)),
  new Tuple(`${M}_ItemB`, new Func([iTy, iTy], itemTy)),
  new Tuple(`${M}_Red`, colorTy),
  new Tuple(`${M}_Blue`, colorTy),
  new Tuple('Partial_Unsafe_unsafeCrashWith', new Func([sTy], anyTy)),
  new Tuple(`${M}_bitmix`, new Func([iTy], iTy)),
  new Tuple(`${M}_heavyNum`, new Func([nTy], nTy)),
  new Tuple(`${M}_mandelStep`, new Func([iTy, iTy], iTy)),
  new Tuple(`${M}_mandelPartial`, new Func([iTy, iTy, iTy], iTy)),
  new Tuple(`${M}_heavyPred`, new Func([iTy], bTy)),
  new Tuple(`${M}_heavyNumPred`, new Func([nTy], bTy)),
  new Tuple(`${M}_heavyCombine`, new Func([iTy, iTy], iTy)),
  new Tuple(`${M}_heavyNumCombine`, new Func([nTy, nTy], nTy)),
  new Tuple(`${M}_boolToInt`, new Func([bTy], iTy)),
  new Tuple(`${M}_recWork`, new Func([recTy], iTy)),
  new Tuple(`${M}_adtWork`, new Func([itemTy], iTy)),
  new Tuple(`${M}_strWork`, new Func([sTy], iTy)),
  new Tuple(`${M}_intToColor`, new Func([iTy], colorTy)),
  new Tuple(`${M}_foldMapRange`, new Func([iTy, iTy], iTy)),
]);

const bindings = [
  { recursive: false, bindings: [new Tuple('bitmix', bitmixFn)] },
  { recursive: false, bindings: [new Tuple('heavyNum', heavyNumFn)] },
  { recursive: false, bindings: [new Tuple('mandelStep', mandelStepFn)] },
  { recursive: false, bindings: [new Tuple('mandelPartial', mandelPartialFn)] },
  { recursive: false, bindings: [new Tuple('heavyPred', heavyPredFn)] },
  { recursive: false, bindings: [new Tuple('heavyNumPred', heavyNumPredFn)] },
  { recursive: false, bindings: [new Tuple('heavyCombine', heavyCombineFn)] },
  { recursive: false, bindings: [new Tuple('heavyNumCombine', heavyNumCombineFn)] },
  { recursive: false, bindings: [new Tuple('boolToInt', boolToIntFn)] },
  { recursive: false, bindings: [new Tuple('recWork', recWorkFn)] },
  { recursive: false, bindings: [new Tuple('adtWork', adtWorkFn)] },
  { recursive: false, bindings: [new Tuple('mkItemBoxed', mkItemBoxedFn)] },
  { recursive: false, bindings: [new Tuple('strWork', strWorkFn)] },
  { recursive: false, bindings: [new Tuple('intToColor', intToColorFn)] },
  { recursive: false, bindings: [new Tuple('mapIntBitmix', mapIntBitmix)] },
  { recursive: false, bindings: [new Tuple('mapIntIndexed', mapIntIndexed)] },
  { recursive: false, bindings: [new Tuple('mapIntPartialIndexed', mapIntPartialIndexed)] },
  { recursive: false, bindings: [new Tuple('zipInt', zipInt)] },
  { recursive: false, bindings: [new Tuple('filterInt', filterInt)] },
  { recursive: false, bindings: [new Tuple('foldIntAdd', foldIntAdd)] },
  { recursive: false, bindings: [new Tuple('foldIntBoundedMul', foldIntBoundedMul)] },
  { recursive: false, bindings: [new Tuple('foldIntUnboundedMul', foldIntUnboundedMul)] },
  { recursive: false, bindings: [new Tuple('foldIntAnd', foldIntAnd)] },
  { recursive: false, bindings: [new Tuple('foldIntOr', foldIntOr)] },
  { recursive: false, bindings: [new Tuple('foldIntXor', foldIntXor)] },
  { recursive: false, bindings: [new Tuple('foldIntMin', foldIntMin)] },
  { recursive: false, bindings: [new Tuple('foldIntMax', foldIntMax)] },
  { recursive: false, bindings: [new Tuple('foldMapRange', foldMapRange)] },
  { recursive: false, bindings: [new Tuple('foldMapSlice', foldMapSlice)] },
  { recursive: false, bindings: [new Tuple('mapNum', mapNum)] },
  { recursive: false, bindings: [new Tuple('zipNum', zipNum)] },
  { recursive: false, bindings: [new Tuple('filterNum', filterNum)] },
  { recursive: false, bindings: [new Tuple('foldNumAdd', foldNumAdd)] },
  { recursive: false, bindings: [new Tuple('mapIntToBool', mapIntToBool)] },
  { recursive: false, bindings: [new Tuple('mapBoolToInt', mapBoolToInt)] },
  { recursive: false, bindings: [new Tuple('mapIntToColor', mapIntToColor)] },
  { recursive: false, bindings: [new Tuple('mapRec', mapRec)] },
  { recursive: false, bindings: [new Tuple('mapAdt', mapAdt)] },
  { recursive: false, bindings: [new Tuple('mapStr', mapStr)] },
  { recursive: false, bindings: [new Tuple('mapCaptureStr', mapCaptureStr)] },
  { recursive: false, bindings: [new Tuple('mapNested', mapNested)] },
  { recursive: false, bindings: [new Tuple('mapUnsafePartial', mapUnsafePartial)] },
];

const coreFnMod = {
  name: M,
  imports: [],
  exports: bindings.map(g => g.bindings[0].value0),
  reExports: emptyMap,
  foreign: [],
  decls: [],
  classDecls: [],
  dataDecls: [
    {
      name: 'Item',
      vars: [],
      constructors: [
        { name: 'ItemA', fields: [iTy] },
        { name: 'ItemB', fields: [iTy, iTy] },
      ],
    },
    {
      name: 'Color',
      vars: [],
      constructors: [
        { name: 'Red', fields: [] },
        { name: 'Blue', fields: [] },
      ],
    },
  ],
};

const backendMod = {
  name: M,
  imports: emptySet,
  exports: emptySet,
  foreign: emptySet,
  bindings,
};

function emitRust({ threaded, autoPar }) {
  const options = {
    threaded,
    moduleValues: emptySet,
    moduleExports: emptySet,
    fieldRenames: emptyMap,
    knownRecordShapes: emptySet,
    jsonSchemas: false,
    jsonLayouts: false,
    jsonArrays: false,
    uncurriedFns: emptySet,
    externalStrBorrowFns: emptyMap,
  };
  const rs = codegenModuleWithAutoPar(false)(autoPar)(emptySet)(emptyMap)(emptyMap)(emptyMap)(options)(valueEnums)(arities)(emptyMap)(coreFnMod)(backendMod);
  return threaded ? threadedRust(rs) : rs;
}

function extractFn(rs, name) {
  const marker = `pub fn ${name}(`;
  const start = rs.indexOf(marker);
  assert.notEqual(start, -1, `Missing function ${name}`);
  const next = rs.indexOf('\npub fn ', start + marker.length);
  return next === -1 ? rs.slice(start) : rs.slice(start, next);
}

test('structural codegen assertions for auto-par across Rc, Arc (--threaded), and --no-auto-par', () => {
  const rcPar = emitRust({ threaded: false, autoPar: true });
  const arcPar = emitRust({ threaded: true, autoPar: true });
  const rcNoPar = emitRust({ threaded: false, autoPar: false });

  // --no-auto-par emits zero purust_par calls anywhere in the module
  assert.equal(rcNoPar.includes('purust_par::'), false, '--no-auto-par must emit zero purust_par calls');

  // Eligible operations emit purust_par in both Rc and Arc
  for (const [label, src] of [['Rc', rcPar], ['Arc', arcPar]]) {
    assert.match(extractFn(src, 'AutoParTest_mapIntBitmix'), /purust_par::par_map_slice/, `${label} mapIntBitmix`);
    assert.match(extractFn(src, 'AutoParTest_mapIntIndexed'), /purust_par::par_map_indexed_slice/, `${label} mapIntIndexed`);
    assert.match(extractFn(src, 'AutoParTest_mapIntPartialIndexed'), /purust_par::par_map_indexed_slice/, `${label} mapIntPartialIndexed`);
    assert.match(extractFn(src, 'AutoParTest_zipInt'), /purust_par::par_zip_with_slice/, `${label} zipInt`);
    assert.match(extractFn(src, 'AutoParTest_filterInt'), /purust_par::par_filter_copy_slice/, `${label} filterInt`);
    assert.match(extractFn(src, 'AutoParTest_foldIntAdd'), /purust_par::par_foldl_i32_slice/, `${label} foldIntAdd`);
    assert.match(extractFn(src, 'AutoParTest_foldIntBoundedMul'), /purust_par::par_foldl_i32_slice/, `${label} foldIntBoundedMul`);
    assert.match(extractFn(src, 'AutoParTest_foldIntAnd'), /purust_par::par_foldl_i32_slice/, `${label} foldIntAnd`);
    assert.match(extractFn(src, 'AutoParTest_foldIntOr'), /purust_par::par_foldl_i32_slice/, `${label} foldIntOr`);
    assert.match(extractFn(src, 'AutoParTest_foldIntXor'), /purust_par::par_foldl_i32_slice/, `${label} foldIntXor`);
    assert.match(extractFn(src, 'AutoParTest_foldIntMin'), /purust_par::par_foldl_i32_slice/, `${label} foldIntMin`);
    assert.match(extractFn(src, 'AutoParTest_foldIntMax'), /purust_par::par_foldl_i32_slice/, `${label} foldIntMax`);
    assert.match(extractFn(src, 'AutoParTest_foldMapRange'), /purust_par::par_foldl_i32_range/, `${label} foldMapRange`);
    assert.match(extractFn(src, 'AutoParTest_foldMapSlice'), /purust_par::par_foldl_i32_slice/, `${label} foldMapSlice`);
    assert.match(extractFn(src, 'AutoParTest_mapNum'), /purust_par::par_map_slice/, `${label} mapNum`);
    assert.match(extractFn(src, 'AutoParTest_zipNum'), /purust_par::par_zip_with_slice/, `${label} zipNum`);
    assert.match(extractFn(src, 'AutoParTest_filterNum'), /purust_par::par_filter_copy_slice/, `${label} filterNum`);
    assert.match(extractFn(src, 'AutoParTest_mapIntToBool'), /purust_par::par_map_slice/, `${label} mapIntToBool`);
    assert.match(extractFn(src, 'AutoParTest_mapBoolToInt'), /purust_par::par_map_slice/, `${label} mapBoolToInt`);
    assert.match(extractFn(src, 'AutoParTest_mapIntToColor'), /purust_par::par_map_slice/, `${label} mapIntToColor`);

    // Strictly forbidden parallelization in BOTH Rc and Arc:
    assert.equal(extractFn(src, 'AutoParTest_foldNumAdd').includes('purust_par::'), false, `${label} foldNumAdd MUST stay sequential`);
    assert.equal(extractFn(src, 'AutoParTest_foldIntUnboundedMul').includes('purust_par::'), false, `${label} unbounded int mul MUST stay sequential`);
    assert.equal(extractFn(src, 'AutoParTest_mapUnsafePartial').includes('purust_par::'), false, `${label} Partial/unsafeCrashWith MUST stay sequential`);
  }

  // Ownership safety: Rc falls back conservatively for Record/ADT/captured-Str; String elements use RoSendPtr!
  assert.equal(extractFn(rcPar, 'AutoParTest_mapRec').includes('purust_par::'), false, 'Rc mapRec must fall back to 1 core');
  assert.equal(extractFn(rcPar, 'AutoParTest_mapAdt').includes('purust_par::'), false, 'Rc mapAdt must fall back to 1 core');
  assert.match(extractFn(rcPar, 'AutoParTest_mapStr'), /RoSendPtr/, 'Rc mapStr transfers &str safely via RoSendPtr');
  assert.equal(extractFn(rcPar, 'AutoParTest_mapCaptureStr').includes('purust_par::'), false, 'Rc mapCaptureStr must fall back to 1 core');

  assert.match(extractFn(arcPar, 'AutoParTest_mapRec'), /purust_par::par_map_slice/, 'Arc mapRec parallelizes');
  assert.match(extractFn(arcPar, 'AutoParTest_mapAdt'), /purust_par::par_map_slice/, 'Arc mapAdt parallelizes');
  assert.match(extractFn(arcPar, 'AutoParTest_mapStr'), /purust_par::par_map_slice/, 'Arc mapStr parallelizes');
  assert.match(extractFn(arcPar, 'AutoParTest_mapCaptureStr'), /purust_par::par_map_slice/, 'Arc mapCaptureStr parallelizes');
});

function buildHarness(threaded) {
  const fieldNames = setFromFoldable(foldableArray)(ordString)(['a', 'b']);
  const basePrelude = codegenPrelude(fieldNames);
  const prelude = threaded ? threadedPrelude(basePrelude) : basePrelude;
  const modRs = emitRust({ threaded, autoPar: true });
  return `${prelude}
extern crate self as purust_core;
#[path = ${JSON.stringify(runtimePath)}]
mod perceus_ptr;

#[allow(non_snake_case)]
pub fn Partial_Unsafe_unsafeCrashWith(msg: crate::PursString) -> crate::UnknownType {
    panic!("unsafeCrashWith: {}", msg.as_str());
}

${modRs}

fn ref_bitmix(x0: i64) -> i64 {
    let mut v = x0 as i32;
    for _ in 0..32 {
        let shr = ((v as u32) >> 13) as i32;
        v = ((v ^ shr).wrapping_add(0x165667b)) ^ (v << 7);
    }
    v as i64
}

fn ref_heavy_num(mut v: f64) -> f64 {
    for _ in 0..16 {
        v = v * 0.5 + v * 0.5;
    }
    v
}

fn to_i32_vec(v: &Value) -> Vec<i32> {
    match purust_core::IntItemsRef::from(v) {
        purust_core::IntItemsRef::Ints32(s) => s.to_vec(),
        purust_core::IntItemsRef::Ints(s) => s.iter().map(|&x| x as i32).collect(),
        _ => v.array_iter().map(|e| e.unwrap_int() as i32).collect(),
    }
}

fn to_f64_vec(v: &Value) -> Vec<f64> {
    match purust_core::IntItemsRef::from(v) {
        purust_core::IntItemsRef::Numbers(s) => s.to_vec(),
        _ => v.array_iter().map(|e| e.unwrap_number()).collect(),
    }
}

fn assert_f64_slice_bit_exact(actual: &[f64], expected: &[f64], label: &str) {
    assert_eq!(actual.len(), expected.len(), "{label}: length mismatch");
    for (i, (&a, &e)) in actual.iter().zip(expected.iter()).enumerate() {
        if e.is_nan() {
            assert!(a.is_nan(), "{label}[{i}]: expected NaN, got {a}");
        } else {
            assert_eq!(a.to_bits(), e.to_bits(), "{label}[{i}]: bit mismatch {a} ({:#x}) vs {e} ({:#x})", a.to_bits(), e.to_bits());
        }
    }
}

fn main() {
    // 1. Array Int across edge lengths + minBound/maxBound/overflow
    for len in [0usize, 1, 2, 7, 63, 64, 777, 8192] {
        let mut raw: Vec<i32> = (0..len).map(|i| (i as i32).wrapping_mul(2654435761u32 as i32)).collect();
        if len >= 4 {
            raw[0] = i32::MIN;
            raw[1] = i32::MAX;
            raw[2] = 0;
            raw[3] = -1;
        }
        let arr = mk_int32_array(raw.clone());

        let exp_map: Vec<i32> = raw.iter().map(|&x| ref_bitmix(x as i64) as i32).collect();
        assert_eq!(to_i32_vec(&AutoParTest_mapIntBitmix(arr.clone())), exp_map, "mapIntBitmix len={len}");

        let exp_idx: Vec<i32> = raw.iter().enumerate().map(|(i, &x)| ref_bitmix((x as i64) ^ (i as i64)) as i32).collect();
        assert_eq!(to_i32_vec(&AutoParTest_mapIntIndexed(arr.clone())), exp_idx, "mapIntIndexed len={len}");

        let exp_pidx: Vec<i32> = raw.iter().enumerate().map(|(i, &x)| ref_bitmix((x.wrapping_add(100) as i64) ^ (i as i64)) as i32).collect();
        assert_eq!(to_i32_vec(&AutoParTest_mapIntPartialIndexed(arr.clone())), exp_pidx, "mapIntPartialIndexed len={len}");

        // Aliasing zipWith: same Value passed twice
        let exp_zip_alias: Vec<i32> = raw.iter().map(|&x| ref_bitmix((x as i64) ^ (x.wrapping_add(3) as i64)) as i32).collect();
        assert_eq!(to_i32_vec(&AutoParTest_zipInt(arr.clone(), arr.clone())), exp_zip_alias, "zipInt aliased len={len}");

        // Distinct mismatched lengths
        let raw_b: Vec<i32> = (0..len.saturating_sub(3)).map(|i| (i as i32).wrapping_mul(17)).collect();
        let arr_b = mk_int32_array(raw_b.clone());
        let exp_zip_diff: Vec<i32> = raw.iter().zip(raw_b.iter()).map(|(&a, &b)| ref_bitmix((a as i64) ^ (b.wrapping_add(3) as i64)) as i32).collect();
        assert_eq!(to_i32_vec(&AutoParTest_zipInt(arr.clone(), arr_b)), exp_zip_diff, "zipInt distinct len={len}");

        let exp_flt: Vec<i32> = raw.iter().copied().filter(|&x| (ref_bitmix(x as i64) & 1) == 0).collect();
        assert_eq!(to_i32_vec(&AutoParTest_filterInt(arr.clone())), exp_flt, "filterInt len={len}");

        let exp_add = raw.iter().fold(0i32, |a, &x| a.wrapping_add(ref_bitmix(x as i64) as i32)) as i64;
        assert_eq!(AutoParTest_foldIntAdd(arr.clone()), exp_add, "foldIntAdd len={len}");

        let exp_bmul = raw.iter().fold(1i32, |a, &x| a.wrapping_mul(((ref_bitmix(x as i64) as i32) & 15) + 1)) as i64;
        assert_eq!(AutoParTest_foldIntBoundedMul(arr.clone()), exp_bmul, "foldIntBoundedMul len={len}");

        let exp_umul = raw.iter().fold(1i64, |a, &x| purust_core::int_mul(a, ref_bitmix(x as i64)));
        assert_eq!(AutoParTest_foldIntUnboundedMul(arr.clone()), exp_umul, "foldIntUnboundedMul len={len}");

        let exp_and = raw.iter().fold(-1i32, |a, &x| a & (ref_bitmix(x as i64) as i32)) as i64;
        assert_eq!(AutoParTest_foldIntAnd(arr.clone()), exp_and, "foldIntAnd len={len}");

        let exp_or = raw.iter().fold(0i32, |a, &x| a | (ref_bitmix(x as i64) as i32)) as i64;
        assert_eq!(AutoParTest_foldIntOr(arr.clone()), exp_or, "foldIntOr len={len}");

        let exp_xor = raw.iter().fold(0i32, |a, &x| a ^ (ref_bitmix(x as i64) as i32)) as i64;
        assert_eq!(AutoParTest_foldIntXor(arr.clone()), exp_xor, "foldIntXor len={len}");
        assert_eq!(AutoParTest_foldMapSlice(arr.clone()), exp_xor, "foldMapSlice len={len}");

        let exp_min = raw.iter().fold(i32::MAX, |a, &x| a.min(x)) as i64;
        assert_eq!(AutoParTest_foldIntMin(arr.clone()), exp_min, "foldIntMin len={len}");

        let exp_max = raw.iter().fold(i32::MIN, |a, &x| a.max(x)) as i64;
        assert_eq!(AutoParTest_foldIntMax(arr.clone()), exp_max, "foldIntMax len={len}");
    }

    // 2. Fused foldl (+) 0 (map bitmix (range lo hi)) ascending & descending
    for (lo, hi) in [(1i64, 4096i64), (4096i64, 1i64), (5i64, 5i64), (-1000i64, 1000i64)] {
        let mut exp: i32 = 0;
        let mut i = lo;
        let step = if lo <= hi { 1 } else { -1 };
        loop {
            exp = exp.wrapping_add(ref_bitmix(i) as i32);
            if i == hi { break; }
            i += step;
        }
        assert_eq!(AutoParTest_foldMapRange(lo, hi), exp as i64, "foldMapRange ({lo}..{hi})");
    }

    // 3. Array Number with IEEE-754 special values (NaN, -0.0, +0.0, +Inf, -Inf)
    let mut nums: Vec<f64> = (0..4096).map(|i| if i % 2 == 0 { (i as f64) * 0.25 } else { -(i as f64) * 0.25 }).collect();
    nums[0] = f64::NAN;
    nums[1] = -0.0;
    nums[2] = 0.0;
    nums[3] = f64::INFINITY;
    nums[4] = f64::NEG_INFINITY;
    nums[5] = f64::MIN_POSITIVE * 0.5; // subnormal
    let arr_n = mk_number_array(nums.clone());

    let exp_num_map: Vec<f64> = nums.iter().map(|&x| ref_heavy_num(x)).collect();
    assert_f64_slice_bit_exact(&to_f64_vec(&AutoParTest_mapNum(arr_n.clone())), &exp_num_map, "mapNum");

    let exp_num_zip: Vec<f64> = nums.iter().map(|&x| ref_heavy_num(x) + ref_heavy_num(x)).collect();
    assert_f64_slice_bit_exact(&to_f64_vec(&AutoParTest_zipNum(arr_n.clone(), arr_n.clone())), &exp_num_zip, "zipNum aliased");

    let exp_num_flt: Vec<f64> = nums.iter().copied().filter(|&x| ref_heavy_num(x) > 0.0).collect();
    assert_f64_slice_bit_exact(&to_f64_vec(&AutoParTest_filterNum(arr_n.clone())), &exp_num_flt, "filterNum");

    // Non-associative IEEE-754 witness: 1e16 + 1.0 + 1.0 + ... (4000 times) + (-1e16) == 0.0 strictly left-to-right!
    // Reassociated chunk reduction would compute 4000.0 + (1e16 - 1e16) = 4000.0 != 0.0.
    let mut non_assoc = Vec::with_capacity(4002);
    non_assoc.push(1e16_f64);
    for _ in 0..4000 { non_assoc.push(1.0_f64); }
    non_assoc.push(-1e16_f64);
    let fold_num_res = AutoParTest_foldNumAdd(mk_number_array(non_assoc));
    assert_eq!(fold_num_res.to_bits(), 0.0_f64.to_bits(), "foldNumAdd must preserve exact left-to-right IEEE-754 order");

    // 4. Array Boolean & ValueEnum
    let ints_b: Vec<i32> = (0..4096).map(|i| i as i32).collect();
    let arr_ib = mk_int32_array(ints_b.clone());
    let bools_val = AutoParTest_mapIntToBool(arr_ib.clone());
    let exp_bools: Vec<bool> = ints_b.iter().map(|&x| (ref_bitmix(x as i64) & 1) == 0).collect();
    let act_bools: Vec<bool> = bools_val.array_iter().map(|v| v.unwrap_bool()).collect();
    assert_eq!(act_bools, exp_bools, "mapIntToBool");

    let exp_b2i: Vec<i32> = exp_bools.iter().map(|&b| ref_bitmix(if b { 12345 } else { 67890 }) as i32).collect();
    assert_eq!(to_i32_vec(&AutoParTest_mapBoolToInt(bools_val)), exp_b2i, "mapBoolToInt");

    let colors_val = AutoParTest_mapIntToColor(arr_ib.clone());
    assert_eq!(colors_val.array_len(), 4096);

    // 5. Array Record, Array ADT, Array String, String capture (Rc fallback vs Arc parallel)
    let recs: Vec<Value> = (0..2048).map(|i| {
        let r = Record_a::from_fields(vec![
            ("a", mk_int(i as i64)),
            ("b", mk_int((i * 3) as i64)),
        ]);
        Value::Record_a(perceus_ptr::PerceusPtr::new(r))
    }).collect();
    let exp_rec: Vec<i32> = (0..2048).map(|i| ref_bitmix((i + i * 3) as i64) as i32).collect();
    assert_eq!(to_i32_vec(&AutoParTest_mapRec(mk_array(recs))), exp_rec, "mapRec");

    let items: Vec<Value> = (0..2048).map(|i| AutoParTest_mkItemBoxed(i as i64)).collect();
    let exp_adt: Vec<i32> = (0..2048).map(|i| ref_bitmix(if i % 2 == 0 { i as i64 } else { (i + i * 2) as i64 }) as i32).collect();
    assert_eq!(to_i32_vec(&AutoParTest_mapAdt(mk_array(items))), exp_adt, "mapAdt");

    let strs: Vec<Value> = (0..2048).map(|i| mk_string(if i % 3 == 0 { "hi" } else { "no" })).collect();
    let exp_str: Vec<i32> = (0..2048).map(|i| ref_bitmix(if i % 3 == 0 { 7 } else { 13 }) as i32).collect();
    assert_eq!(to_i32_vec(&AutoParTest_mapStr(mk_array(strs))), exp_str, "mapStr");

    let cap_in: Vec<i32> = (0..2048).map(|i| i as i32).collect();
    let exp_cap: Vec<i32> = cap_in.iter().map(|&x| ref_bitmix(x as i64) as i32).collect();
    assert_eq!(to_i32_vec(&AutoParTest_mapCaptureStr(PursString::from_static("ok"), mk_int32_array(cap_in.clone()))), exp_cap, "mapCaptureStr ok");

    // 6. Nested parallel map inside map (verifies no deadlock via IN_WORKER reentrancy guard)
    let nest_in: Vec<i32> = (0..512).map(|i| i as i32).collect();
    let nest_out = to_i32_vec(&AutoParTest_mapNested(mk_int32_array(nest_in.clone())));
    let exp_nest: Vec<i32> = nest_in.iter().map(|&x| {
        let mut s = 0i32;
        for k in (x as i64)..=((x as i64) + 600) {
            s = s.wrapping_add(ref_bitmix(k) as i32);
        }
        s
    }).collect();
    assert_eq!(nest_out, exp_nest, "mapNested");

    // 7. Partial / unsafeCrashWith on non-negative input works cleanly sequentially
    let pos_in: Vec<i32> = (0..2048).map(|i| i as i32).collect();
    let exp_pos: Vec<i32> = pos_in.iter().map(|&x| ref_bitmix(x as i64) as i32).collect();
    assert_eq!(to_i32_vec(&AutoParTest_mapUnsafePartial(mk_int32_array(pos_in))), exp_pos, "mapUnsafePartial");

    println!("AUTO_PAR_OK");
}
`;
}

function compileAndRun(threaded) {
  const dir = mkdtempSync(join(tmpdir(), `purust-autopar-${threaded ? 'arc' : 'rc'}-`));
  try {
    const rsPath = join(dir, 'main.rs');
    const binPath = join(dir, 'main');
    writeFileSync(rsPath, buildHarness(threaded));
    const rustcArgs = ['-O', '--edition=2021', rsPath, '-o', binPath];
    if (threaded) rustcArgs.push('--cfg', 'feature="threaded"');
    const comp = spawnSync('rustc', rustcArgs, { encoding: 'utf8' });
    assert.equal(comp.status, 0, `rustc failed (${threaded ? 'Arc' : 'Rc'}):\n${comp.stderr}`);

    // Run with auto-par enabled + route tracing
    const parRun = spawnSync(binPath, [], {
      encoding: 'utf8',
      env: { ...process.env, PURUST_ROUTE_TRACE: '1', PURUST_THREADS: '4' },
    });
    assert.equal(parRun.status, 0, `par run failed (${threaded ? 'Arc' : 'Rc'}):\n${parRun.stderr}`);
    assert.match(parRun.stdout, /AUTO_PAR_OK/);
    assert.match(parRun.stderr, /\[purust-route\] tier=cpu-par op=map/, `Expected par_map trace (${threaded ? 'Arc' : 'Rc'})`);
    assert.match(parRun.stderr, /\[purust-route\] tier=cpu-par op=foldl/, `Expected par_foldl trace (${threaded ? 'Arc' : 'Rc'})`);

    // Run with PURUST_NO_AUTO_PAR=1 + route tracing -> zero parallel dispatches, identical result
    const seqRun = spawnSync(binPath, [], {
      encoding: 'utf8',
      env: { ...process.env, PURUST_NO_AUTO_PAR: '1', PURUST_ROUTE_TRACE: '1' },
    });
    assert.equal(seqRun.status, 0, `seq run failed (${threaded ? 'Arc' : 'Rc'}):\n${seqRun.stderr}`);
    assert.match(seqRun.stdout, /AUTO_PAR_OK/);
    assert.equal(seqRun.stderr.includes('[purust-route]'), false, 'PURUST_NO_AUTO_PAR=1 must emit zero route traces');
  } finally {
    rmSync(dir, { recursive: true, force: true });
  }
}

test('auto-par multi-type matrix compiles and executes identically in Rc mode', () => {
  compileAndRun(false);
});

test('auto-par multi-type matrix compiles and executes identically in Arc (--threaded) mode', () => {
  compileAndRun(true);
});
