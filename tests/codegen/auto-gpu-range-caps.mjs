// Phase 6 multi-type & edge-case tests for:
// 6.1) Zero-upload `map[WithIndex] f (range lo hi)` / `enumFromTo` on GPU + CPU (`par_map_range`)
//      handling ascending, descending (bidirectional), empty, 1-element, uniform capture,
//      Boolean output, and flat Int-record output.
// 6.2) Read-only flat array captures (`Array Int` -> &[i32]/&[i64], `Array Number` -> &[f64])
//      in Tier 2 CPU (even in default Rc mode!) and 1..4 `Array Int` storage-buffer captures
//      in Tier 3 GPU (`Purwgsl.Kernel` + `AutoGpuCaps` + `GpuRuntimeCaps`), with exact OOB
//      `Array.index`/`Maybe` semantics (`u_cap_lens: vec4<i32>`), `Array.length`, and aliasing.
//      Strict conservative rejections on `Array Number` GPU, `Array String`, >4 caps, and light maps.
import assert from 'node:assert/strict';
import test from 'node:test';
import { mkdtempSync, writeFileSync, rmSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { spawnSync } from 'node:child_process';
import { fileURLToPath } from 'node:url';
import {
  codegenModuleWithRouting,
  codegenPreludeWithRenamesAndLayouts,
} from '../../output/Purust.CodeGen/index.js';
import { gpuRuntimeCrateLib } from '../../output/Purust.CodeGen.Prelude.GpuRuntime/index.js';
import { empty as emptyMap, fromFoldable as mapFromFoldable } from '../../output/Data.Map/index.js';
import { empty as emptySet, fromFoldable as setFromFoldable } from '../../output/Data.Set/index.js';
import { FieldInt } from '../../output/Purust.Analysis.RecordLayouts/index.js';
import { foldableArray } from '../../output/Data.Foldable/index.js';
import { ordString } from '../../output/Data.Ord/index.js';
import { Just, Nothing } from '../../output/Data.Maybe/index.js';
import { Tuple } from '../../output/Data.Tuple/index.js';
import {
  ADT, Any, Array as ArrTy, Boolean as Bool, Func, Int, LitInt, LitNumber, LitRecord,
  LitString, Number as NumTy, Prop, Qualified, Record, Row, String as StrTy,
} from '../../output/PureScript.Backend.Optimizer.CoreFn/index.js';
import {
  Abs, Accessor, App, Branch, GetCtorField, Let, LetRec, Lit, Local, Op1, Op2, OpAdd,
  OpEq, OpGt, OpIntBitAnd, OpIntBitShiftLeft, OpIntBitXor, OpIntBitZeroFillShiftRight,
  OpIntNum, OpIntOrd, OpIsTag, OpLt, OpMultiply, OpNumberNum, OpNumberOrd, OpStringOrd,
  OpSubtract, Pair, PrimOp, Typed, UncurriedApp, Var,
} from '../../output/PureScript.Backend.Optimizer.Syntax/index.js';
import { threadedPrelude, threadedRust } from '../../src/Purust/Threading.js';

const runtimePath = fileURLToPath(new URL('../../runtime/perceus_ptr/src/lib.rs', import.meta.url));

const M = 'Phase6Test';
const iTy = Int.value;
const nTy = NumTy.value;
const bTy = Bool.value;
const sTy = StrTy.value;
const anyTy = Any.value;
const arrI = new ArrTy(iTy);
const arrN = new ArrTy(nTy);
const arrB = new ArrTy(bTy);
const arrS = new ArrTy(sTy);
const maybeI = new ADT('Data.Maybe.Maybe', ['Data', 'Maybe'], [iTy]);
const maybeN = new ADT('Data.Maybe.Maybe', ['Data', 'Maybe'], [nTy]);
const maybeS = new ADT('Data.Maybe.Maybe', ['Data', 'Maybe'], [sTy]);
const rec4Ty = new Record(new Row([
  new Tuple('a', iTy),
  new Tuple('b', iTy),
  new Tuple('m', iTy),
  new Tuple('z', iTy),
], Nothing.value));
const arrRec4 = new ArrTy(rec4Ty);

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
const ordN = (op, a, b) => typed(bTy, new PrimOp(new Op2(new OpNumberOrd(op), a, b)));
const eqS = (a, b) => typed(bTy, new PrimOp(new Op2(new OpStringOrd(OpEq.value), a, b)));
const call = (fnExpr, args, retTy) => typed(retTy, new App(fnExpr, args));
const ucall = (fnExpr, args, retTy) => typed(retTy, new UncurriedApp(fnExpr, args));
const modVar = (mod, name, ty) => typed(ty, new Var(q(name, mod)));

const arrayMap = (fn, arr, outArrTy) =>
  call(modVar('Data.Functor', 'arrayMap', anyTy), [fn, arr], outArrTy);
const arrayMapWithIndex = (fn, arr, outArrTy) =>
  call(modVar('Data.FunctorWithIndex', 'mapWithIndexArray', anyTy), [fn, arr], outArrTy);
const arrayFilter = (fn, arr, arrTy) =>
  call(modVar('Data.Array', 'filter', anyTy), [fn, arr], arrTy);
const arrayFoldl = (fn, init, arr, retTy) =>
  call(modVar('Data.Foldable', 'foldlArray', anyTy), [fn, init, arr], retTy);
const arrayRange = (lo, hi) =>
  call(modVar('Data.Array', 'range', new Func([iTy, iTy], arrI)), [lo, hi], arrI);
const arrayEnumFromTo = (lo, hi) =>
  call(modVar('Data.Enum', 'enumFromTo', new Func([anyTy, anyTy, iTy, iTy], arrI)),
    [modVar('Data.Enum', 'enumInt', anyTy), modVar('Data.Unfoldable1', 'unfoldable1Array', anyTy), lo, hi], arrI);
const arrayLen = (arr) =>
  call(modVar('Data.Array', 'length', new Func([anyTy], iTy)), [arr], iTy);

// `fromMaybe def (Data.Array.indexImpl Just Nothing arr idx)` matching PBO output
function arrayIndexOr(elTy, maybeTy, tmpName, tmpLvl, arr, idx, defExpr) {
  const idxCall = ucall(
    modVar('Data.Array', 'indexImpl', anyTy),
    [
      modVar('Data.Maybe', 'Just', anyTy),
      modVar('Data.Maybe', 'Nothing', maybeTy),
      arr,
      idx,
    ],
    maybeTy,
  );
  const mb = loc(maybeTy, tmpName, tmpLvl);
  const isJust = typed(bTy, new PrimOp(new Op1(new OpIsTag(q('Just', 'Data.Maybe')), mb)));
  const field0 = typed(elTy, new Accessor(mb, new GetCtorField(q('Maybe', 'Data.Maybe'), 'Sum', 'Maybe', 'Just', 'value0', 0)));
  return typed(elTy, new Let(new Just(tmpName), tmpLvl, idxCall,
    typed(elTy, new Branch([new Pair(isJust, field0)], defExpr))));
}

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
    call(loc(new Func([iTy, iTy], iTy), 'go', 10), [litI(16), loc(iTy, 'x0', 0)], iTy)))));
const bitmixVar = modVar(M, 'bitmix', new Func([iTy], iTy));

const stats4Fn = typed(new Func([iTy], rec4Ty), new Abs([p('x', 0)],
  typed(rec4Ty, new Let(new Just('h'), 1, call(bitmixVar, [loc(iTy, 'x', 0)], iTy),
    typed(rec4Ty, new Lit(new LitRecord([
      new Prop('z', bitI(OpIntBitAnd.value, loc(iTy, 'h', 1), litI(1023))),
      new Prop('a', bitI(OpIntBitXor.value, loc(iTy, 'h', 1), loc(iTy, 'x', 0))),
      new Prop('m', binI(OpSubtract.value, loc(iTy, 'h', 1), litI(500))),
      new Prop('b', binI(OpAdd.value, loc(iTy, 'h', 1), litI(500))),
    ])))))));
const stats4Var = modVar(M, 'stats4', new Func([iTy], rec4Ty));

// 1) Zero-upload map (range lo hi) -> Int, Boolean, flat Int record, mapWithIndex + uniform, enumFromTo
const mapRangeInt = typed(new Func([iTy, iTy], arrI), new Abs([p('lo', 0), p('hi', 1)],
  arrayMap(bitmixVar, arrayRange(loc(iTy, 'lo', 0), loc(iTy, 'hi', 1)), arrI)));

const mapEnumFromTo = typed(new Func([iTy, iTy], arrI), new Abs([p('lo', 0), p('hi', 1)],
  arrayMap(bitmixVar, arrayEnumFromTo(loc(iTy, 'lo', 0), loc(iTy, 'hi', 1)), arrI)));

const mapRangeWithIdxParam = typed(new Func([iTy, iTy, iTy], arrI), new Abs([p('salt', 0), p('lo', 1), p('hi', 2)],
  arrayMapWithIndex(
    typed(new Func([iTy, iTy], iTy), new Abs([p('idx', 3), p('el', 4)],
      bitI(OpIntBitXor.value,
        call(bitmixVar, [binI(OpAdd.value, loc(iTy, 'el', 4), loc(iTy, 'salt', 0))], iTy),
        bitI(OpIntBitShiftLeft.value, loc(iTy, 'idx', 3), litI(3))))),
    arrayRange(loc(iTy, 'lo', 1), loc(iTy, 'hi', 2)), arrI)));

const mapRangeBool = typed(new Func([iTy, iTy], arrB), new Abs([p('lo', 0), p('hi', 1)],
  arrayMap(
    typed(new Func([iTy], bTy), new Abs([p('x', 2)],
      ordI(OpEq.value, bitI(OpIntBitAnd.value, call(bitmixVar, [loc(iTy, 'x', 2)], iTy), litI(1)), litI(0)))),
    arrayRange(loc(iTy, 'lo', 0), loc(iTy, 'hi', 1)), arrB)));

const mapRangeFlatRec = typed(new Func([iTy, iTy], arrRec4), new Abs([p('lo', 0), p('hi', 1)],
  arrayMap(stats4Var, arrayRange(loc(iTy, 'lo', 0), loc(iTy, 'hi', 1)), arrRec4)));

// 2) 1D stencil over range capturing 1 read-only Array Int + OOB Maybe + Array.length
const stencil1D = typed(new Func([arrI, iTy], arrI), new Abs([p('arr', 0), p('n', 1)],
  arrayMap(
    typed(new Func([iTy], iTy), new Abs([p('i', 2)],
      binI(OpAdd.value,
        binI(OpAdd.value,
          binI(OpAdd.value,
            arrayIndexOr(iTy, maybeI, 'ml', 3, loc(arrI, 'arr', 0), binI(OpSubtract.value, loc(iTy, 'i', 2), litI(1)), litI(7)),
            bitI(OpIntBitShiftLeft.value,
              arrayIndexOr(iTy, maybeI, 'mc', 4, loc(arrI, 'arr', 0), loc(iTy, 'i', 2), litI(-3)),
              litI(1))),
          arrayIndexOr(iTy, maybeI, 'mr', 5, loc(arrI, 'arr', 0), binI(OpAdd.value, loc(iTy, 'i', 2), litI(1)), litI(11))),
        arrayLen(loc(arrI, 'arr', 0))))),
    arrayRange(litI(0), binI(OpSubtract.value, loc(iTy, 'n', 1), litI(1))), arrI)));

// 3) 2D stencil over range capturing uniform width `w` + 1 read-only Array Int
const stencil2D = (() => {
  const cVal = arrayIndexOr(iTy, maybeI, 'mc', 5, loc(arrI, 'grid', 2), loc(iTy, 'idx', 3), litI(0));
  const upVal = arrayIndexOr(iTy, maybeI, 'mu', 7, loc(arrI, 'grid', 2), binI(OpSubtract.value, loc(iTy, 'idx', 3), loc(iTy, 'w', 0)), litI(0));
  const dnVal = arrayIndexOr(iTy, maybeI, 'md', 9, loc(arrI, 'grid', 2), binI(OpAdd.value, loc(iTy, 'idx', 3), loc(iTy, 'w', 0)), litI(0));
  const lfVal = arrayIndexOr(iTy, maybeI, 'ml', 11, loc(arrI, 'grid', 2), binI(OpSubtract.value, loc(iTy, 'idx', 3), litI(1)), litI(0));
  const rtVal = arrayIndexOr(iTy, maybeI, 'mr', 13, loc(arrI, 'grid', 2), binI(OpAdd.value, loc(iTy, 'idx', 3), litI(1)), litI(0));
  const expr = binI(OpSubtract.value,
    bitI(OpIntBitShiftLeft.value, loc(iTy, 'c', 4), litI(2)),
    binI(OpAdd.value,
      binI(OpAdd.value, loc(iTy, 'up', 6), loc(iTy, 'dn', 8)),
      binI(OpAdd.value, loc(iTy, 'lf', 10), loc(iTy, 'rt', 12))));
  const body =
    typed(iTy, new Let(new Just('c'), 4, cVal,
      typed(iTy, new Let(new Just('up'), 6, upVal,
        typed(iTy, new Let(new Just('dn'), 8, dnVal,
          typed(iTy, new Let(new Just('lf'), 10, lfVal,
            typed(iTy, new Let(new Just('rt'), 12, rtVal, expr))))))))));
  return typed(new Func([iTy, iTy, arrI], arrI), new Abs([p('w', 0), p('h', 1), p('grid', 2)],
    arrayMap(
      typed(new Func([iTy], iTy), new Abs([p('idx', 3)], body)),
      arrayRange(litI(0), binI(OpSubtract.value, binI(OpMultiply.value, loc(iTy, 'w', 0), loc(iTy, 'h', 1)), litI(1))),
      arrI)));
})();

// 4) LUT lookup (map over Array Int capturing 1 read-only Array Int + Array.length, incl. empty LUT!)
const lutLookup = typed(new Func([arrI, arrI], arrI), new Abs([p('lut', 0), p('xs', 1)],
  arrayMap(
    typed(new Func([iTy], iTy), new Abs([p('x', 2)],
      binI(OpAdd.value,
        arrayIndexOr(iTy, maybeI, 'mv', 3, loc(arrI, 'lut', 0), loc(iTy, 'x', 2),
          binI(OpAdd.value, litI(-999), arrayLen(loc(arrI, 'lut', 0)))),
        call(bitmixVar, [litI(1)], iTy)))),
    loc(arrI, 'xs', 1), arrI)));

// 5) Small integer MatMul (2 captured Array Int buffers + uniform N + local LetRec tail loop)
const matMul = (() => {
  const av = arrayIndexOr(iTy, maybeI, 'ma', 23, loc(arrI, 'a', 1),
    binI(OpAdd.value, binI(OpMultiply.value, loc(iTy, 'row', 4), loc(iTy, 'n', 0)), loc(iTy, 'k', 21)), litI(0));
  const bv = arrayIndexOr(iTy, maybeI, 'mb', 24, loc(arrI, 'b', 2),
    binI(OpAdd.value, binI(OpMultiply.value, loc(iTy, 'k', 21), loc(iTy, 'n', 0)), loc(iTy, 'col', 5)), litI(0));
  const goFn = typed(new Func([iTy, iTy], iTy), new Abs([p('k', 21), p('acc', 22)],
    typed(iTy, new Branch([new Pair(ordI(OpEq.value, loc(iTy, 'k', 21), loc(iTy, 'n', 0)), loc(iTy, 'acc', 22))],
      call(loc(new Func([iTy, iTy], iTy), 'go', 20), [
        binI(OpAdd.value, loc(iTy, 'k', 21), litI(1)),
        binI(OpAdd.value, loc(iTy, 'acc', 22), binI(OpMultiply.value, av, bv)),
      ], iTy)))));
  const loopExpr = typed(iTy, new LetRec(20, [new Tuple('go', goFn)],
    call(loc(new Func([iTy, iTy], iTy), 'go', 20), [litI(0), litI(0)], iTy)));
  const rowVal = call(modVar('Data.EuclideanRing', 'intDiv', new Func([iTy, iTy], iTy)), [loc(iTy, 'idx', 3), loc(iTy, 'n', 0)], iTy);
  const colVal = call(modVar('Data.EuclideanRing', 'intMod', new Func([iTy, iTy], iTy)), [loc(iTy, 'idx', 3), loc(iTy, 'n', 0)], iTy);
  const body = typed(iTy, new Let(new Just('row'), 4, rowVal,
    typed(iTy, new Let(new Just('col'), 5, colVal, loopExpr))));
  return typed(new Func([iTy, arrI, arrI], arrI), new Abs([p('n', 0), p('a', 1), p('b', 2)],
    arrayMap(
      typed(new Func([iTy], iTy), new Abs([p('idx', 3)], body)),
      arrayRange(litI(0), binI(OpSubtract.value, binI(OpMultiply.value, loc(iTy, 'n', 0), loc(iTy, 'n', 0)), litI(1))),
      arrI)));
})();

// 6) Tree level audit (mapWithIndex + 1 captured Array Int, supports buf_in === cap_0 aliasing!)
const treeAudit = typed(new Func([arrI, arrI], arrI), new Abs([p('prev', 0), p('stored', 1)],
  arrayMapWithIndex(
    typed(new Func([iTy, iTy], iTy), new Abs([p('i', 2), p('s', 3)],
      typed(iTy, new Let(new Just('l'), 4,
        arrayIndexOr(iTy, maybeI, 'ml', 5, loc(arrI, 'prev', 0), bitI(OpIntBitShiftLeft.value, loc(iTy, 'i', 2), litI(1)), litI(0)),
        typed(iTy, new Let(new Just('r'), 6,
          arrayIndexOr(iTy, maybeI, 'mr', 7, loc(arrI, 'prev', 0),
            binI(OpAdd.value, bitI(OpIntBitShiftLeft.value, loc(iTy, 'i', 2), litI(1)), litI(1)), litI(0)),
          binI(OpAdd.value,
            bitI(OpIntBitXor.value, binI(OpAdd.value, loc(iTy, 'l', 4), litI(17)), loc(iTy, 'r', 6)),
            bitI(OpIntBitXor.value, loc(iTy, 's', 3), call(bitmixVar, [loc(iTy, 'l', 4)], iTy))))))))),
    loc(arrI, 'stored', 1), arrI)));

// 7) Filter & foldl capturing read-only Array Int (even in Rc mode!)
const filterWithIntCap = typed(new Func([arrI, arrI], arrI), new Abs([p('lut', 0), p('xs', 1)],
  arrayFilter(
    typed(new Func([iTy], bTy), new Abs([p('x', 2)],
      ordI(OpGt.value,
        binI(OpAdd.value,
          arrayIndexOr(iTy, maybeI, 'mv', 3, loc(arrI, 'lut', 0), loc(iTy, 'x', 2), litI(0)),
          bitI(OpIntBitAnd.value, call(bitmixVar, [loc(iTy, 'x', 2)], iTy), litI(7))),
        litI(4)))),
    loc(arrI, 'xs', 1), arrI)));

const foldlWithIntCap = typed(new Func([arrI, arrI], iTy), new Abs([p('lut', 0), p('xs', 1)],
  arrayFoldl(
    typed(new Func([iTy, iTy], iTy), new Abs([p('acc', 2), p('x', 3)],
      binI(OpAdd.value, loc(iTy, 'acc', 2),
        bitI(OpIntBitXor.value,
          arrayIndexOr(iTy, maybeI, 'mv', 4, loc(arrI, 'lut', 0), loc(iTy, 'x', 3), litI(13)),
          call(bitmixVar, [loc(iTy, 'x', 3)], iTy))))),
    litI(0), loc(arrI, 'xs', 1), iTy)));

// 8) Read-only Array Number capture in CPU Tier 2 (Rc & Arc), strictly 0 GPU!
// Uses IEEE-754 exact binary fractions + special values (NaN, -0.0, +0.0, +-Inf, subnormal).
const stencil1DNum = typed(new Func([arrN, iTy], arrN), new Abs([p('arr', 0), p('n', 1)],
  arrayMap(
    typed(new Func([iTy], nTy), new Abs([p('i', 2)],
      binN(OpAdd.value,
        binN(OpAdd.value,
          binN(OpMultiply.value,
            arrayIndexOr(nTy, maybeN, 'ml', 3, loc(arrN, 'arr', 0), binI(OpSubtract.value, loc(iTy, 'i', 2), litI(1)), litN(0.25)),
            litN(0.5)),
          arrayIndexOr(nTy, maybeN, 'mc', 4, loc(arrN, 'arr', 0), loc(iTy, 'i', 2), litN(0.0))),
        binN(OpMultiply.value,
          arrayIndexOr(nTy, maybeN, 'mr', 5, loc(arrN, 'arr', 0), binI(OpAdd.value, loc(iTy, 'i', 2), litI(1)), litN(0.25)),
          litN(0.5))))),
    arrayRange(litI(0), binI(OpSubtract.value, loc(iTy, 'n', 1), litI(1))), arrN)));

const filterWithNumCap = typed(new Func([arrN, arrN], arrN), new Abs([p('refArr', 0), p('xs', 1)],
  arrayFilter(
    typed(new Func([nTy], bTy), new Abs([p('x', 2)],
      ordN(OpGt.value,
        loc(nTy, 'x', 2),
        arrayIndexOr(nTy, maybeN, 'mr', 3, loc(arrN, 'refArr', 0), litI(0), litN(0.0))))),
    loc(arrN, 'xs', 1), arrN)));

// 9) Strict negative rejections:
// 9a) Light range map (_ + 1) -> ZERO purust_gpu
const mapRangeLight = typed(new Func([iTy, iTy], arrI), new Abs([p('lo', 0), p('hi', 1)],
  arrayMap(
    typed(new Func([iTy], iTy), new Abs([p('x', 2)], binI(OpAdd.value, loc(iTy, 'x', 2), litI(1)))),
    arrayRange(loc(iTy, 'lo', 0), loc(iTy, 'hi', 1)), arrI)));

// 9b) Captured Array String -> ZERO purust_gpu (and ZERO purust_par in Rc mode!)
const mapWithStrCap = typed(new Func([arrS, arrI], arrI), new Abs([p('strs', 0), p('xs', 1)],
  arrayMap(
    typed(new Func([iTy], iTy), new Abs([p('x', 2)],
      typed(iTy, new Branch([
        new Pair(
          eqS(arrayIndexOr(sTy, maybeS, 'ms', 3, loc(arrS, 'strs', 0), loc(iTy, 'x', 2), litS('')), litS('ok')),
          call(bitmixVar, [loc(iTy, 'x', 2)], iTy)),
      ], litI(0))))),
    loc(arrI, 'xs', 1), arrI)));

// 9c) 5 captured Array Int arrays (> 4 cap limit) -> ZERO purust_gpu
const mapWith5IntCaps = typed(new Func([arrI, arrI, arrI, arrI, arrI, iTy], arrI),
  new Abs([p('c0', 0), p('c1', 1), p('c2', 2), p('c3', 3), p('c4', 4), p('n', 5)],
    arrayMap(
      typed(new Func([iTy], iTy), new Abs([p('i', 6)],
        binI(OpAdd.value,
          binI(OpAdd.value,
            binI(OpAdd.value,
              arrayIndexOr(iTy, maybeI, 'm0', 7, loc(arrI, 'c0', 0), loc(iTy, 'i', 6), litI(0)),
              arrayIndexOr(iTy, maybeI, 'm1', 8, loc(arrI, 'c1', 1), loc(iTy, 'i', 6), litI(0))),
            binI(OpAdd.value,
              arrayIndexOr(iTy, maybeI, 'm2', 9, loc(arrI, 'c2', 2), loc(iTy, 'i', 6), litI(0)),
              arrayIndexOr(iTy, maybeI, 'm3', 10, loc(arrI, 'c3', 3), loc(iTy, 'i', 6), litI(0)))),
          binI(OpAdd.value,
            arrayIndexOr(iTy, maybeI, 'm4', 11, loc(arrI, 'c4', 4), loc(iTy, 'i', 6), litI(0)),
            call(bitmixVar, [loc(iTy, 'i', 6)], iTy))))),
      arrayRange(litI(0), binI(OpSubtract.value, loc(iTy, 'n', 5), litI(1))), arrI)));

const arities = mapFromFoldable(ordString)(foldableArray)([
  new Tuple(`${M}_bitmix`, new Func([iTy], iTy)),
  new Tuple(`${M}_stats4`, new Func([iTy], rec4Ty)),
  new Tuple('Data_Array_length', new Func([anyTy], iTy)),
  new Tuple('Data_Array_range', new Func([iTy, iTy], arrI)),
  new Tuple('Data_EuclideanRing_intDiv', new Func([iTy, iTy], iTy)),
  new Tuple('Data_EuclideanRing_intMod', new Func([iTy, iTy], iTy)),
  new Tuple('Data_Int_imul', new Func([iTy, iTy], iTy)),
]);

const bindings = [
  { recursive: false, bindings: [new Tuple('bitmix', bitmixFn)] },
  { recursive: false, bindings: [new Tuple('stats4', stats4Fn)] },
  { recursive: false, bindings: [new Tuple('mapRangeInt', mapRangeInt)] },
  { recursive: false, bindings: [new Tuple('mapEnumFromTo', mapEnumFromTo)] },
  { recursive: false, bindings: [new Tuple('mapRangeWithIdxParam', mapRangeWithIdxParam)] },
  { recursive: false, bindings: [new Tuple('mapRangeBool', mapRangeBool)] },
  { recursive: false, bindings: [new Tuple('mapRangeFlatRec', mapRangeFlatRec)] },
  { recursive: false, bindings: [new Tuple('stencil1D', stencil1D)] },
  { recursive: false, bindings: [new Tuple('stencil2D', stencil2D)] },
  { recursive: false, bindings: [new Tuple('lutLookup', lutLookup)] },
  { recursive: false, bindings: [new Tuple('matMul', matMul)] },
  { recursive: false, bindings: [new Tuple('treeAudit', treeAudit)] },
  { recursive: false, bindings: [new Tuple('filterWithIntCap', filterWithIntCap)] },
  { recursive: false, bindings: [new Tuple('foldlWithIntCap', foldlWithIntCap)] },
  { recursive: false, bindings: [new Tuple('stencil1DNum', stencil1DNum)] },
  { recursive: false, bindings: [new Tuple('filterWithNumCap', filterWithNumCap)] },
  { recursive: false, bindings: [new Tuple('mapRangeLight', mapRangeLight)] },
  { recursive: false, bindings: [new Tuple('mapWithStrCap', mapWithStrCap)] },
  { recursive: false, bindings: [new Tuple('mapWith5IntCaps', mapWith5IntCaps)] },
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

const knownShapes = setFromFoldable(foldableArray)(ordString)(['a,b,m,z']);
const typedRecLayouts = mapFromFoldable(ordString)(foldableArray)([
  new Tuple('Record_a_b_m_z', mapFromFoldable(ordString)(foldableArray)([
    new Tuple('a', FieldInt.value),
    new Tuple('b', FieldInt.value),
    new Tuple('m', FieldInt.value),
    new Tuple('z', FieldInt.value),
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
  const rs = codegenModuleWithRouting(devMode)(autoPar)(autoGpu)(emptySet)(emptyMap)(emptyMap)(typedRecLayouts)(options)(emptySet)(arities)(emptyMap)(coreFnMod)(backendMod);
  return threaded ? threadedRust(rs) : rs;
}

function extractFn(rs, name) {
  const marker = `pub fn ${name}(`;
  const start = rs.indexOf(marker);
  assert.notEqual(start, -1, `Missing function ${name}`);
  const next = rs.indexOf('\npub fn ', start + marker.length);
  return next === -1 ? rs.slice(start) : rs.slice(start, next);
}

test('Phase 6 structural codegen: zero-upload map(range), read-only array captures, and strict rejections', () => {
  const rsGpu = emit({ devMode: false, autoPar: true, autoGpu: true, threaded: false });
  const rsGpuArc = emit({ devMode: false, autoPar: true, autoGpu: true, threaded: true });
  const rsNoGpu = emit({ devMode: false, autoPar: true, autoGpu: false, threaded: false });
  const rsDev = emit({ devMode: true, autoPar: true, autoGpu: true, threaded: false });

  // --no-gpu and --dev emit zero purust_gpu calls
  assert.equal(rsNoGpu.includes('purust_gpu::'), false, '--no-gpu must emit zero purust_gpu calls');
  assert.equal(rsDev.includes('purust_gpu::'), false, '--dev must emit zero purust_gpu calls');

  // 6.1 Zero-upload map (range) on GPU + CPU in both Rc and Arc
  for (const [label, src] of [['Rc', rsGpu], ['Arc', rsGpuArc]]) {
    assert.match(extractFn(src, `${M}_mapRangeInt`), /purust_gpu::try_map_range_i32_resident\(/, `${label} mapRangeInt GPU`);
    assert.match(extractFn(src, `${M}_mapRangeInt`), /purust_par::par_map_range\(/, `${label} mapRangeInt CPU`);
    assert.match(extractFn(src, `${M}_mapRangeInt`), /var<uniform> u_range: vec4<i32>/, `${label} mapRangeInt WGSL`);

    assert.match(extractFn(src, `${M}_mapEnumFromTo`), /purust_gpu::try_map_range_i32_resident\(/, `${label} mapEnumFromTo GPU`);
    assert.match(extractFn(src, `${M}_mapRangeWithIdxParam`), /var<uniform> u_params/, `${label} mapRangeWithIdxParam uniform`);
    assert.match(extractFn(src, `${M}_mapRangeBool`), /purust_gpu::try_map_range_i32_to_bool\(/, `${label} mapRangeBool GPU`);
    assert.match(extractFn(src, `${M}_mapRangeFlatRec`), /purust_gpu::try_map_range_to_words_resident\(/, `${label} mapRangeFlatRec GPU`);

    // 6.2 Read-only Array Int captures (1..2 caps) on GPU + CPU (even in Rc mode!)
    const s1 = extractFn(src, `${M}_stencil1D`);
    assert.match(s1, /purust_gpu::try_map_range_i32_resident\(/, `${label} stencil1D GPU`);
    assert.match(s1, /var<uniform> u_cap_lens: vec4<i32>/, `${label} stencil1D cap_lens`);
    assert.match(s1, /var<storage, read> cap_0: array<i32>/, `${label} stencil1D cap_0`);
    assert.match(s1, /purust_par::extract_i32_slice\(/, `${label} stencil1D CPU slice`);

    const s2 = extractFn(src, `${M}_stencil2D`);
    assert.match(s2, /purust_gpu::try_map_range_i32_resident\(/, `${label} stencil2D GPU`);
    assert.match(s2, /var<uniform> u_params/, `${label} stencil2D uniform`);
    assert.match(s2, /var<storage, read> cap_0: array<i32>/, `${label} stencil2D cap_0`);

    const lut = extractFn(src, `${M}_lutLookup`);
    assert.match(lut, /purust_gpu::try_map_i32_resident_with_caps\(/, `${label} lutLookup GPU`);
    assert.match(lut, /purust_gpu::try_map_i32_from_native_with_caps\(/, `${label} lutLookup 4A native`);
    assert.match(lut, /var<uniform> u_cap_lens: vec4<i32>/, `${label} lutLookup cap_lens`);

    const mm = extractFn(src, `${M}_matMul`);
    assert.match(mm, /purust_gpu::try_map_range_i32_resident\(/, `${label} matMul GPU`);
    assert.match(mm, /var<storage, read> cap_0: array<i32>/, `${label} matMul cap_0`);
    assert.match(mm, /var<storage, read> cap_1: array<i32>/, `${label} matMul cap_1`);

    const tr = extractFn(src, `${M}_treeAudit`);
    assert.match(tr, /purust_gpu::try_map_i32_resident_with_caps\(/, `${label} treeAudit GPU`);
    assert.match(tr, /purust_gpu::try_map_i32_from_native_with_caps\(/, `${label} treeAudit 4A native`);

    // Filter & foldl with read-only Array Int capture in both Rc and Arc
    assert.match(extractFn(src, `${M}_filterWithIntCap`), /purust_par::extract_i32_slice\(/, `${label} filterWithIntCap slice`);
    assert.match(extractFn(src, `${M}_filterWithIntCap`), /purust_par::par_filter_copy_slice\(/, `${label} filterWithIntCap par`);
    assert.match(extractFn(src, `${M}_foldlWithIntCap`), /purust_par::extract_i32_slice\(/, `${label} foldlWithIntCap slice`);
    assert.match(extractFn(src, `${M}_foldlWithIntCap`), /purust_par::par_foldl_i32_slice\(/, `${label} foldlWithIntCap par`);

    // Read-only Array Number captures: Tier 2 CPU in BOTH Rc and Arc, ZERO GPU!
    const s1Num = extractFn(src, `${M}_stencil1DNum`);
    assert.match(s1Num, /purust_par::extract_f64_slice\(/, `${label} stencil1DNum extract_f64_slice`);
    assert.match(s1Num, /purust_par::par_map_range\(/, `${label} stencil1DNum par_map_range`);
    assert.equal(s1Num.includes('purust_gpu::'), false, `${label} stencil1DNum must emit ZERO purust_gpu`);

    const fNum = extractFn(src, `${M}_filterWithNumCap`);
    assert.match(fNum, /purust_par::extract_f64_slice\(/, `${label} filterWithNumCap extract_f64_slice`);
    assert.match(fNum, /purust_par::par_filter_copy_slice\(/, `${label} filterWithNumCap par_filter`);
    assert.equal(fNum.includes('purust_gpu::'), false, `${label} filterWithNumCap must emit ZERO purust_gpu`);

    // Strict negative rejections on GPU
    assert.equal(extractFn(src, `${M}_mapRangeLight`).includes('purust_gpu::'), false, `${label} light range map must emit ZERO purust_gpu`);
    assert.equal(extractFn(src, `${M}_mapWithStrCap`).includes('purust_gpu::'), false, `${label} Array String capture must emit ZERO purust_gpu`);
    assert.equal(extractFn(src, `${M}_mapWith5IntCaps`).includes('purust_gpu::'), false, `${label} >4 array captures must emit ZERO purust_gpu`);
  }

  // Ownership safety for Array String capture: conservative 1-core in Rc, parallel in Arc!
  assert.equal(extractFn(rsGpu, `${M}_mapWithStrCap`).includes('purust_par::'), false, 'Rc Array String capture must stay sequential');
  assert.match(extractFn(rsGpuArc, `${M}_mapWithStrCap`), /purust_par::par_map_slice\(/, 'Arc Array String capture parallelizes on CPU');

  // GPU runtime crate exposes Phase 6 zero-upload range + zero-copy cap entrypoints & batching
  assert.match(gpuRuntimeCrateLib, /pub fn try_map_range_i32_resident/);
  assert.match(gpuRuntimeCrateLib, /pub fn try_map_range_i32_to_words/);
  assert.match(gpuRuntimeCrateLib, /pub fn try_map_range_i32_to_bool/);
  assert.match(gpuRuntimeCrateLib, /pub fn try_map_i32_resident_with_caps/);
  assert.match(gpuRuntimeCrateLib, /pub fn try_map_i32_from_native_with_caps/);
  assert.match(gpuRuntimeCrateLib, /fn flush_pending_gpu/);
});

function buildCpuHarness(threaded) {
  const basePrelude = codegenPreludeWithRenamesAndLayouts(emptyMap)(typedRecLayouts)(['a,b,m,z']);
  const prelude = threaded ? threadedPrelude(basePrelude) : basePrelude;
  // Compile with autoPar=true, autoGpu=false so single-file rustc executes Tier 1 + Tier 2 in Rc and Arc!
  const modRs = emit({ devMode: false, autoPar: true, autoGpu: false, threaded });
  const ptrTy = threaded ? 'std::sync::Arc' : 'std::rc::Rc';
  return `${prelude}
extern crate self as purust_core;
#[path = ${JSON.stringify(runtimePath)}]
mod perceus_ptr;

#[allow(non_camel_case_types)]
#[derive(Clone, Debug)]
pub enum Data_Maybe_Maybe<T> {
    Nothing,
    Just(T),
}

#[allow(non_snake_case)]
pub fn Data_Array_length(arr: crate::UnknownType) -> i64 {
    arr.array_len() as i64
}

#[allow(non_snake_case)]
pub fn Data_Array_range(lo: i64, hi: i64) -> crate::UnknownType {
    let mut out = Vec::new();
    let step = if lo <= hi { 1i64 } else { -1i64 };
    let mut cur = lo;
    loop {
        out.push(cur as i32);
        if cur == hi { break; }
        cur += step;
    }
    mk_int32_array(out)
}

#[allow(non_snake_case)]
pub fn Data_Array_indexImpl(
    just: crate::UnknownType,
    nothing: crate::UnknownType,
    arr: crate::UnknownType,
    idx: i64,
) -> crate::UnknownType {
    let _ = (just, nothing, arr, idx);
    unreachable!("OptArrayIndex fuses indexImpl")
}

#[allow(non_snake_case)]
pub fn Data_EuclideanRing_intDiv(a: i64, b: i64) -> i64 {
    if b == 0 { 0 } else { (a as i32).div_euclid(b as i32) as i64 }
}

#[allow(non_snake_case)]
pub fn Data_EuclideanRing_intMod(a: i64, b: i64) -> i64 {
    if b == 0 { 0 } else { (a as i32).rem_euclid(b as i32) as i64 }
}

#[allow(non_snake_case)]
pub fn Data_Int_imul(a: i64, b: i64) -> i64 {
    (a as i32).wrapping_mul(b as i32) as i64
}

#[allow(non_snake_case, dead_code)]
fn _keep_ptr_ty<T>(x: ${ptrTy}<T>) -> ${ptrTy}<T> { x }

${modRs}

fn ref_bitmix(x0: i64) -> i32 {
    let mut v = x0 as i32;
    for _ in 0..16 {
        let shr = ((v as u32) >> 13) as i32;
        v = ((v ^ shr).wrapping_add(0x165667b)) ^ (v << 7);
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
    assert_eq!(actual.len(), expected.len(), "{label}: len mismatch");
    for (i, (&a, &e)) in actual.iter().zip(expected.iter()).enumerate() {
        if e.is_nan() {
            assert!(a.is_nan(), "{label}[{i}]: expected NaN, got {a}");
        } else {
            assert_eq!(a.to_bits(), e.to_bits(), "{label}[{i}]: {a} ({:#x}) != {e} ({:#x})", a.to_bits(), e.to_bits());
        }
    }
}

fn main() {
    // 1) map (range lo hi): ascending, descending (bidir), 1-element, negative
    for (lo, hi) in [(0i64, 16383i64), (16383i64, 0i64), (42i64, 42i64), (-2048i64, 2047i64)] {
        let step = if lo <= hi { 1i64 } else { -1i64 };
        let mut exp = Vec::new();
        let mut cur = lo;
        loop {
            exp.push(ref_bitmix(cur));
            if cur == hi { break; }
            cur += step;
        }
        assert_eq!(to_i32_vec(&Phase6Test_mapRangeInt(lo, hi)), exp, "mapRangeInt ({lo}..{hi})");

        let salt = 999i64;
        let mut exp_idx = Vec::new();
        let mut cur2 = lo;
        let mut idx = 0i32;
        loop {
            exp_idx.push(ref_bitmix(cur2 + salt) ^ (idx << 3));
            if cur2 == hi { break; }
            cur2 += step;
            idx += 1;
        }
        assert_eq!(to_i32_vec(&Phase6Test_mapRangeWithIdxParam(salt, lo, hi)), exp_idx, "mapRangeWithIdxParam ({lo}..{hi})");
    }

    // 2) enumFromTo: ascending, 1-element, AND empty (5..2)
    assert_eq!(to_i32_vec(&Phase6Test_mapEnumFromTo(5, 2)), Vec::<i32>::new(), "enumFromTo empty");
    assert_eq!(to_i32_vec(&Phase6Test_mapEnumFromTo(7, 7)), vec![ref_bitmix(7)], "enumFromTo 1-elem");
    let exp_eft: Vec<i32> = (0i64..=2047).map(ref_bitmix).collect();
    assert_eq!(to_i32_vec(&Phase6Test_mapEnumFromTo(0, 2047)), exp_eft, "enumFromTo 2048");

    // 3) mapRangeBool & mapRangeFlatRec
    let bools: Vec<bool> = Phase6Test_mapRangeBool(0, 2047).array_iter().map(|v| v.unwrap_bool()).collect();
    let exp_bools: Vec<bool> = (0i64..=2047).map(|x| (ref_bitmix(x) & 1) == 0).collect();
    assert_eq!(bools, exp_bools, "mapRangeBool");

    let recs = Phase6Test_mapRangeFlatRec(10, 2057);
    assert_eq!(recs.array_len(), 2048);
    for (idx, v) in recs.array_iter().enumerate() {
        let x = (10 + idx) as i32;
        let h = ref_bitmix(x as i64);
        match v {
            Value::Record_a_b_m_z(r) => {
                assert_eq!(r.a, h ^ x);
                assert_eq!(r.b, h.wrapping_add(500));
                assert_eq!(r.m, h.wrapping_sub(500));
                assert_eq!(r.z, h & 1023);
            }
            _ => panic!("expected Record_a_b_m_z"),
        }
    }

    // 4) 1D stencil (non-empty + OOB -1 & >=len + Array.length, AND empty input array!)
    for n in [0usize, 1, 17, 4096] {
        let raw: Vec<i32> = (0..n).map(|i| ((i as i32).wrapping_mul(37).wrapping_sub(19))).collect();
        let arr = mk_int32_array(raw.clone());
        let query_n = if n == 0 { 16 } else { n };
        let act = to_i32_vec(&Phase6Test_stencil1D(arr, query_n as i64));
        let exp: Vec<i32> = (0..query_n).map(|i| {
            let l = if i > 0 && i - 1 < raw.len() { raw[i - 1] } else { 7 };
            let c = if i < raw.len() { raw[i] } else { -3 };
            let r = if i + 1 < raw.len() { raw[i + 1] } else { 11 };
            l.wrapping_add(c << 1).wrapping_add(r).wrapping_add(raw.len() as i32)
        }).collect();
        assert_eq!(act, exp, "stencil1D n={n}");
    }

    // 5) 2D stencil (32x32 grid with uniform w + OOB edges)
    {
        let w = 32usize;
        let h = 32usize;
        let grid: Vec<i32> = (0..w * h).map(|i| ((i * 19 + 7) % 97) as i32 - 48).collect();
        let act = to_i32_vec(&Phase6Test_stencil2D(w as i64, h as i64, mk_int32_array(grid.clone())));
        let get = |idx: isize| -> i32 {
            if idx >= 0 && (idx as usize) < grid.len() { grid[idx as usize] } else { 0 }
        };
        let exp: Vec<i32> = (0..w * h).map(|i| {
            let ii = i as isize;
            let ww = w as isize;
            (get(ii) << 2).wrapping_sub(get(ii - ww).wrapping_add(get(ii + ww)).wrapping_add(get(ii - 1).wrapping_add(get(ii + 1))))
        }).collect();
        assert_eq!(act, exp, "stencil2D");
    }

    // 6) LUT lookup: non-empty + negative + >=len + EMPTY LUT []
    {
        let xs: Vec<i32> = (-16..16368).collect();
        let xs_val = mk_int32_array(xs.clone());
        let bm1 = ref_bitmix(1);
        for lut in [vec![10, 20, 30, 40, 50], Vec::<i32>::new()] {
            let act = to_i32_vec(&Phase6Test_lutLookup(mk_int32_array(lut.clone()), xs_val.clone()));
            let exp: Vec<i32> = xs.iter().map(|&x| {
                let base = if x >= 0 && (x as usize) < lut.len() { lut[x as usize] } else { (-999i32).wrapping_add(lut.len() as i32) };
                base.wrapping_add(bm1)
            }).collect();
            assert_eq!(act, exp, "lutLookup len={}", lut.len());
        }
    }

    // 7) 16x16 integer MatMul: A * B AND aliased A * A!
    {
        let n = 16usize;
        let a: Vec<i32> = (0..n * n).map(|i| (i as i32).wrapping_mul(7).wrapping_sub(50)).collect();
        let b: Vec<i32> = (0..n * n).map(|i| (i as i32).wrapping_mul(13).wrapping_add(9)).collect();
        let a_val = mk_int32_array(a.clone());
        let b_val = mk_int32_array(b.clone());
        for (label, lhs, rhs, lv, rv) in [("A*B", &a, &b, a_val.clone(), b_val), ("A*A alias", &a, &a, a_val.clone(), a_val.clone())] {
            let act = to_i32_vec(&Phase6Test_matMul(n as i64, lv, rv));
            let mut exp = vec![0i32; n * n];
            for r in 0..n {
                for c in 0..n {
                    let mut acc = 0i32;
                    for k in 0..n {
                        acc = acc.wrapping_add(lhs[r * n + k].wrapping_mul(rhs[k * n + c]));
                    }
                    exp[r * n + c] = acc;
                }
            }
            assert_eq!(act, exp, "matMul {label}");
        }
    }

    // 8) Tree audit: distinct + aliased (prev === stored!)
    {
        let prev: Vec<i32> = (0..4096).map(|i| (i as i32).wrapping_mul(2654435761u32 as i32)).collect();
        let stored: Vec<i32> = (0..2048).map(|i| (i as i32).wrapping_mul(1013904223u32 as i32)).collect();
        let prev_val = mk_int32_array(prev.clone());
        let stored_val = mk_int32_array(stored.clone());
        for (label, p_vec, s_vec, pv, sv) in [
            ("distinct", &prev, &stored, prev_val.clone(), stored_val),
            ("aliased", &prev, &prev, prev_val.clone(), prev_val.clone()),
        ] {
            let act = to_i32_vec(&Phase6Test_treeAudit(pv, sv));
            let exp: Vec<i32> = s_vec.iter().enumerate().map(|(i, &s)| {
                let l = p_vec.get(i << 1).copied().unwrap_or(0);
                let r = p_vec.get((i << 1) + 1).copied().unwrap_or(0);
                (l.wrapping_add(17) ^ r).wrapping_add(s ^ ref_bitmix(l as i64))
            }).collect();
            assert_eq!(act, exp, "treeAudit {label}");
        }
    }

    // 9) filter & foldl with read-only Array Int capture (in BOTH Rc and Arc!)
    {
        let lut: Vec<i32> = (0..256).map(|i| (i as i32) % 9 - 2).collect();
        let xs: Vec<i32> = (-32..4064).collect();
        let lut_v = mk_int32_array(lut.clone());
        let xs_v = mk_int32_array(xs.clone());
        let act_f = to_i32_vec(&Phase6Test_filterWithIntCap(lut_v.clone(), xs_v.clone()));
        let exp_f: Vec<i32> = xs.iter().copied().filter(|&x| {
            let lv = if x >= 0 && (x as usize) < lut.len() { lut[x as usize] } else { 0 };
            lv.wrapping_add(ref_bitmix(x as i64) & 7) > 4
        }).collect();
        assert_eq!(act_f, exp_f, "filterWithIntCap");

        let act_fold = Phase6Test_foldlWithIntCap(lut_v, xs_v);
        let exp_fold = xs.iter().fold(0i32, |acc, &x| {
            let lv = if x >= 0 && (x as usize) < lut.len() { lut[x as usize] } else { 13 };
            acc.wrapping_add(lv ^ ref_bitmix(x as i64))
        }) as i64;
        assert_eq!(act_fold, exp_fold, "foldlWithIntCap");
    }

    // 10) Read-only Array Number capture: IEEE-754 bit-exact NaN, -0.0, +0.0, +-Inf, subnormal
    {
        let mut nums: Vec<f64> = (0..4096).map(|i| if i % 2 == 0 { (i as f64) * 0.25 } else { -(i as f64) * 0.125 }).collect();
        nums[0] = f64::NAN;
        nums[1] = -0.0;
        nums[2] = 0.0;
        nums[3] = f64::INFINITY;
        nums[4] = f64::NEG_INFINITY;
        nums[5] = f64::MIN_POSITIVE * 0.5;
        let arr_n = mk_number_array(nums.clone());
        let act_s1 = to_f64_vec(&Phase6Test_stencil1DNum(arr_n.clone(), nums.len() as i64));
        let exp_s1: Vec<f64> = (0..nums.len()).map(|i| {
            let l = if i > 0 { nums[i - 1] } else { 0.25 };
            let c = nums[i];
            let r = if i + 1 < nums.len() { nums[i + 1] } else { 0.25 };
            (l * 0.5 + c) + r * 0.5
        }).collect();
        assert_f64_slice_bit_exact(&act_s1, &exp_s1, "stencil1DNum");

        let thresh = mk_number_array(vec![-0.0]);
        let act_fn = to_f64_vec(&Phase6Test_filterWithNumCap(thresh, arr_n));
        let exp_fn: Vec<f64> = nums.iter().copied().filter(|&x| x > -0.0).collect();
        assert_f64_slice_bit_exact(&act_fn, &exp_fn, "filterWithNumCap");
    }

    // 11) Negative-rejection functions compile and execute cleanly
    {
        let strs = mk_array(vec![mk_string("ok"), mk_string("no"), mk_string("ok")]);
        let xs: Vec<i32> = (-2..10).collect();
        let act = to_i32_vec(&Phase6Test_mapWithStrCap(strs, mk_int32_array(xs.clone())));
        let exp: Vec<i32> = xs.iter().map(|&x| if x == 0 || x == 2 { ref_bitmix(x as i64) } else { 0 }).collect();
        assert_eq!(act, exp, "mapWithStrCap");
    }

    println!("PHASE6_OK");
}
`;
}

function compileAndRunCpu(threaded) {
  const dir = mkdtempSync(join(tmpdir(), `purust-phase6-${threaded ? 'arc' : 'rc'}-`));
  try {
    const rsPath = join(dir, 'main.rs');
    const binPath = join(dir, 'main');
    writeFileSync(rsPath, buildCpuHarness(threaded));
    const rustcArgs = ['-O', '--edition=2021', rsPath, '-o', binPath];
    if (threaded) rustcArgs.push('--cfg', 'feature="threaded"');
    const comp = spawnSync('rustc', rustcArgs, { encoding: 'utf8' });
    assert.equal(comp.status, 0, `rustc failed (${threaded ? 'Arc' : 'Rc'}):\n${comp.stderr}`);

    const parRun = spawnSync(binPath, [], {
      encoding: 'utf8',
      env: { ...process.env, PURUST_ROUTE_TRACE: '1', PURUST_THREADS: '4' },
    });
    assert.equal(parRun.status, 0, `par run failed (${threaded ? 'Arc' : 'Rc'}):\n${parRun.stderr}`);
    assert.match(parRun.stdout, /PHASE6_OK/);
    assert.match(parRun.stderr, /\[purust-route\] tier=cpu-par op=map-range/, `Expected par_map_range trace (${threaded ? 'Arc' : 'Rc'})`);

    const seqRun = spawnSync(binPath, [], {
      encoding: 'utf8',
      env: { ...process.env, PURUST_NO_AUTO_PAR: '1', PURUST_ROUTE_TRACE: '1' },
    });
    assert.equal(seqRun.status, 0, `seq run failed (${threaded ? 'Arc' : 'Rc'}):\n${seqRun.stderr}`);
    assert.match(seqRun.stdout, /PHASE6_OK/);
    assert.equal(seqRun.stderr.includes('[purust-route]'), false, 'PURUST_NO_AUTO_PAR=1 must emit zero route traces');
  } finally {
    rmSync(dir, { recursive: true, force: true });
  }
}

test('Phase 6 multi-type & edge-case matrix compiles and executes bit-exact in Rc mode', () => {
  compileAndRunCpu(false);
});

test('Phase 6 multi-type & edge-case matrix compiles and executes bit-exact in Arc (--threaded) mode', () => {
  compileAndRunCpu(true);
});
