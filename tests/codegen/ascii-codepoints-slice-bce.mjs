// Multi-type regression tests for:
// 1. O(1) .is_ascii_fast() / .str_is_ascii_fast() on hoisted loop PursString & Value checks
// 2. Fast unboxed Data.String.CodePoints.{fromCodePointArray, toCodePointArray} and Data.String.Common.joinWith
// 3. General sound stride-K / multi-offset / multi-slice / static-range / ST.for / ST.while slice BCE
import assert from 'node:assert/strict';
import test from 'node:test';
import { mkdtempSync, rmSync, writeFileSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { spawnSync } from 'node:child_process';
import { fileURLToPath } from 'node:url';
import { codegenModuleWithLayouts, codegenPreludeWithRenamesAndLayouts } from '../../output/Purust.CodeGen/index.js';
import { threadedPrelude, threadedRust } from '../../output/Purust.Threading/index.js';
import { empty as emptyMap, fromFoldable as mapFromFoldable } from '../../output/Data.Map/index.js';
import { empty as emptySet, fromFoldable as setFromFoldable } from '../../output/Data.Set/index.js';
import { foldableArray } from '../../output/Data.Foldable/index.js';
import { ordString } from '../../output/Data.Ord/index.js';
import { Just, Nothing } from '../../output/Data.Maybe/index.js';
import { Tuple } from '../../output/Data.Tuple/index.js';
import {
  ADT, Any, Array as ArrayTy, Boolean as BoolTy, Char as CharTy, Func, Int,
  LitBoolean, LitInt, LitNumber, LitString, Number as NumTy, Qualified,
  Record as RecTy, Row, String as StrTy, TypeVar, Unit,
} from '../../output/PureScript.Backend.Optimizer.CoreFn/index.js';
import {
  Abs, Accessor, App, Branch, EffectBind, EffectDefer, EffectPure, EffectRefNew,
  EffectRefRead, EffectRefWrite, GetCtorField, GetProp, Let, Lit, Local, Op1,
  Op2, OpAdd, OpArrayIndex, OpBooleanAnd, OpEq, OpGte, OpIntBitAnd,
  OpIntBitOr, OpIntBitShiftLeft, OpIntBitZeroFillShiftRight, OpIntNum, OpIntOrd, OpIsTag, OpLt, OpLte,
  OpMultiply, OpNumberNum, OpStringAppend, OpSubtract, Pair, PrimEffect, PrimOp, Typed, Var,
} from '../../output/PureScript.Backend.Optimizer.Syntax/index.js';

const M = 'AsciiCodePointsSliceBce';
const q = (m, n) => new Qualified(new Just(m), n);
const v = (m, n) => new Var(q(m, n));
const loc = (n, l) => new Local(new Just(n), l);
const p = (n, l) => new Tuple(new Just(n), l);
const litI = (n) => new Lit(new LitInt(n));
const litN = (n) => new Lit(new LitNumber(n));
const litB = (b) => new Lit(new LitBoolean(b));
const litS = (s) => new Lit(new LitString(s));
const app = (fn, args) => new App(fn, args);
const typed = (ty, e) => new Typed(ty, e);
const getProp = (e, k) => new Accessor(e, new GetProp(k));
const addI = (a, b) => new PrimOp(new Op2(new OpIntNum(OpAdd.value), a, b));
const subI = (a, b) => new PrimOp(new Op2(new OpIntNum(OpSubtract.value), a, b));
const addN = (a, b) => new PrimOp(new Op2(new OpNumberNum(OpAdd.value), a, b));
const andI = (a, b) => new PrimOp(new Op2(OpIntBitAnd.value, a, b));
const orI = (a, b) => new PrimOp(new Op2(OpIntBitOr.value, a, b));
const shlI = (a, b) => new PrimOp(new Op2(OpIntBitShiftLeft.value, a, b));
const mulI = (a, b) => new PrimOp(new Op2(new OpIntNum(OpMultiply.value), a, b));
const zshrI = (a, b) => new PrimOp(new Op2(OpIntBitZeroFillShiftRight.value, a, b));
const eqI = (a, b) => new PrimOp(new Op2(new OpIntOrd(OpEq.value), a, b));
const ltI = (a, b) => new PrimOp(new Op2(new OpIntOrd(OpLt.value), a, b));
const lteI = (a, b) => new PrimOp(new Op2(new OpIntOrd(OpLte.value), a, b));
const gteI = (a, b) => new PrimOp(new Op2(new OpIntOrd(OpGte.value), a, b));
const boolAnd = (a, b) => new PrimOp(new Op2(OpBooleanAnd.value, a, b));
const idxArr = (arr, i) => new PrimOp(new Op2(OpArrayIndex.value, arr, i));

const maybeTy = new ADT('Maybe', ['Data', 'Maybe', 'Maybe'], []);
const stTy = (elem) => new ADT('Control.Monad.ST.Internal.ST', ['Control', 'Monad', 'ST', 'Internal', 'ST'], [new TypeVar('h'), elem]);
const arrIntTy = new ArrayTy(Int.value);
const arrNumTy = new ArrayTy(NumTy.value);
const arrBoolTy = new ArrayTy(BoolTy.value);
const arrStrTy = new ArrayTy(StrTy.value);
const itemRecTy = new RecTy(new Row([new Tuple('k', Int.value), new Tuple('ok', BoolTy.value)], Nothing.value));
const arrRecTy = new ArrayTy(itemRecTy);

const isJust = (e) => new PrimOp(new Op1(new OpIsTag(q('Data.Maybe', 'Just')), e));
const getJust0 = (e) => new Accessor(e, new GetCtorField(q('Data.Maybe', 'Just'), 0, 'Maybe', 'Just', 'value0', 0));

// 1. Pass 1: self-recursive TCO loop scanning PursString with CodeUnits._charAt
// Must hoist `let __purust_ascii_...: bool = (...).is_ascii_fast();` (O(1), NOT O(N) .is_ascii()).
const scanEscapeLoopTy = new Func([StrTy.value, Int.value, Int.value], BoolTy.value);
const scanEscapeLoop = typed(scanEscapeLoopTy, new Abs([p('s', 0), p('n', 1), p('i', 2)],
  new Branch([
    new Pair(gteI(loc('i', 2), loc('n', 1)), litB(false)),
  ],
    new Let(new Just('mc'), 3,
      app(v('Data.String.CodeUnits', '_charAt'), [v('Data.Maybe', 'Just'), v('Data.Maybe', 'Nothing'), loc('i', 2), loc('s', 0)]),
      new Branch([
        new Pair(isJust(loc('mc', 3)),
          new Let(new Just('code'), 4,
            app(v('Data.Enum', 'toCharCode'), [getJust0(loc('mc', 3))]),
            new Branch([
              new Pair(eqI(loc('code', 4), litI(34)), litB(true)),
            ],
              app(v(M, 'scanEscapeLoop'), [loc('s', 0), loc('n', 1), addI(loc('i', 2), litI(1))])))),
      ], litB(false))))));

// 2. Pass 2: direct fromCodePointArray, toCodePointArray, joinWith, and joinWith inside __into builder
const roundTripCpsTy = new Func([StrTy.value], StrTy.value);
const roundTripCps = typed(roundTripCpsTy, new Abs([p('s', 0)],
  new Let(new Just('cps'), 1,
    app(v('Data.String.CodePoints', 'toCodePointArray'), [loc('s', 0)]),
    app(v('Data.String.CodePoints', 'fromCodePointArray'), [loc('cps', 1)]))));

const joinDirectTy = new Func([StrTy.value, arrStrTy], StrTy.value);
const joinDirect = typed(joinDirectTy, new Abs([p('sep', 0), p('xs', 1)],
  app(v('Data.String.Common', 'joinWith'), [loc('sep', 0), loc('xs', 1)])));

const wrapJoinIntoTy = new Func([StrTy.value, arrStrTy, arrIntTy], StrTy.value);
const wrapJoinInto = typed(wrapJoinIntoTy, new Abs([p('sep', 0), p('xs', 1), p('cps', 2)],
  new PrimOp(new Op2(OpStringAppend.value,
    new PrimOp(new Op2(OpStringAppend.value,
      litS('['),
      app(v('Data.String.Common', 'joinWith'), [loc('sep', 0), loc('xs', 1)]))),
    new PrimOp(new Op2(OpStringAppend.value,
      litS(':'),
      new PrimOp(new Op2(OpStringAppend.value,
        app(v('Data.String.CodePoints', 'fromCodePointArray'), [loc('cps', 2)]),
        litS(']')))))))));

// 3A. Pass 3: stride-16 multi-offset + let-alias TCO loop on Array Int (xxhStripeLoop shape)
const stride16SumTy = new Func([arrIntTy, Int.value, Int.value, Int.value], Int.value);
const stride16Sum = typed(stride16SumTy, new Abs([p('buf', 0), p('p', 1), p('lim', 2), p('acc', 3)],
  new Branch([
    new Pair(lteI(loc('p', 1), loc('lim', 2)),
      new Let(new Just('p4'), 4, addI(loc('p', 1), litI(4)),
        new Let(new Just('p8'), 5, addI(loc('p', 1), litI(8)),
          new Let(new Just('s0'), 6,
            addI(addI(idxArr(loc('buf', 0), loc('p', 1)), idxArr(loc('buf', 0), addI(loc('p', 1), litI(1)))),
                 addI(idxArr(loc('buf', 0), addI(loc('p', 1), litI(2))), idxArr(loc('buf', 0), addI(loc('p', 1), litI(3))))),
            new Let(new Just('s1'), 7,
              addI(addI(idxArr(loc('buf', 0), loc('p4', 4)), idxArr(loc('buf', 0), addI(loc('p4', 4), litI(3)))),
                   addI(idxArr(loc('buf', 0), loc('p8', 5)), idxArr(loc('buf', 0), addI(loc('p', 1), litI(15))))),
              app(v(M, 'stride16Sum'), [loc('buf', 0), addI(loc('p', 1), litI(16)), loc('lim', 2), addI(loc('acc', 3), addI(loc('s0', 6), loc('s1', 7)))])))))),
  ], loc('acc', 3))));

// 3B. Pass 3: co-moving 2-pointer multi-branch stride-4 + stride-1 loop (extendForward shape)
const matchLen2PtrTy = new Func([arrIntTy, Int.value, Int.value, Int.value], Int.value);
const matchLen2Ptr = typed(matchLen2PtrTy, new Abs([p('buf', 0), p('p1', 1), p('p2', 2), p('lim', 3)],
  new Branch([
    new Pair(lteI(addI(loc('p1', 1), litI(4)), loc('lim', 3)),
      new Branch([
        new Pair(eqI(idxArr(loc('buf', 0), loc('p1', 1)), idxArr(loc('buf', 0), loc('p2', 2))),
          new Branch([
            new Pair(eqI(idxArr(loc('buf', 0), addI(loc('p1', 1), litI(1))), idxArr(loc('buf', 0), addI(loc('p2', 2), litI(1)))),
              new Branch([
                new Pair(eqI(idxArr(loc('buf', 0), addI(loc('p1', 1), litI(2))), idxArr(loc('buf', 0), addI(loc('p2', 2), litI(2)))),
                  new Branch([
                    new Pair(eqI(idxArr(loc('buf', 0), addI(loc('p1', 1), litI(3))), idxArr(loc('buf', 0), addI(loc('p2', 2), litI(3)))),
                      app(v(M, 'matchLen2Ptr'), [loc('buf', 0), addI(loc('p1', 1), litI(4)), addI(loc('p2', 2), litI(4)), loc('lim', 3)])),
                  ], addI(loc('p1', 1), litI(3)))),
              ], addI(loc('p1', 1), litI(2)))),
          ], addI(loc('p1', 1), litI(1)))),
      ], loc('p1', 1))),
    new Pair(boolAnd(ltI(loc('p1', 1), loc('lim', 3)), eqI(idxArr(loc('buf', 0), loc('p1', 1)), idxArr(loc('buf', 0), loc('p2', 2)))),
      app(v(M, 'matchLen2Ptr'), [loc('buf', 0), addI(loc('p1', 1), litI(1)), addI(loc('p2', 2), litI(1)), loc('lim', 3)])),
  ], loc('p1', 1))));

// 3C. Pass 3: multi-slice + static-range table lookup (crc32Loop8 shape)
const tableLookupLoopTy = new Func([arrIntTy, arrIntTy, Int.value, Int.value, Int.value], Int.value);
const tableLookupLoop = typed(tableLookupLoopTy, new Abs([p('src', 0), p('tbl', 1), p('p', 2), p('lim', 3), p('acc', 4)],
  new Branch([
    new Pair(lteI(addI(loc('p', 2), litI(4)), loc('lim', 3)),
      new Let(new Just('v0'), 5, idxArr(loc('src', 0), loc('p', 2)),
        new Let(new Just('v1'), 6, idxArr(loc('src', 0), addI(loc('p', 2), litI(3))),
          new Let(new Just('t0'), 7, idxArr(loc('tbl', 1), addI(litI(256), andI(loc('v0', 5), litI(255)))),
            new Let(new Just('t1'), 8, idxArr(loc('tbl', 1), zshrI(loc('v1', 6), litI(24))),
              app(v(M, 'tableLookupLoop'), [loc('src', 0), loc('tbl', 1), addI(loc('p', 2), litI(4)), loc('lim', 3), addI(loc('acc', 4), addI(loc('t0', 7), loc('t1', 8)))])))))),
    new Pair(ltI(loc('p', 2), loc('lim', 3)),
      new Let(new Just('b0'), 9, idxArr(loc('src', 0), loc('p', 2)),
        app(v(M, 'tableLookupLoop'), [loc('src', 0), loc('tbl', 1), addI(loc('p', 2), litI(1)), loc('lim', 3), addI(loc('acc', 4), idxArr(loc('tbl', 1), andI(loc('b0', 9), litI(255))))]))),
  ], loc('acc', 4))));

// 3D. Pass 3: multi-type Array Number stride-2 loop (IEEE-754 specials preserved) + Array Record boxed slice stride-2
const numStride2Ty = new Func([arrNumTy, Int.value, Int.value, NumTy.value], NumTy.value);
const numStride2 = typed(numStride2Ty, new Abs([p('xs', 0), p('p', 1), p('lim', 2), p('acc', 3)],
  new Branch([
    new Pair(lteI(addI(loc('p', 1), litI(2)), loc('lim', 2)),
      app(v(M, 'numStride2'), [loc('xs', 0), addI(loc('p', 1), litI(2)), loc('lim', 2),
        addN(loc('acc', 3), addN(idxArr(loc('xs', 0), loc('p', 1)), idxArr(loc('xs', 0), addI(loc('p', 1), litI(1)))))])),
  ], loc('acc', 3))));

const recStride2Ty = new Func([arrRecTy, Int.value, Int.value, Int.value], Int.value);
const recStride2 = typed(recStride2Ty, new Abs([p('xs', 0), p('p', 1), p('lim', 2), p('acc', 3)],
  new Branch([
    new Pair(lteI(addI(loc('p', 1), litI(2)), loc('lim', 2)),
      new Let(new Just('r0'), 4, idxArr(loc('xs', 0), loc('p', 1)),
        new Let(new Just('r1'), 5, idxArr(loc('xs', 0), addI(loc('p', 1), litI(1))),
          app(v(M, 'recStride2'), [loc('xs', 0), addI(loc('p', 1), litI(2)), loc('lim', 2),
            addI(loc('acc', 3),
              addI(new Branch([new Pair(getProp(loc('r0', 4), 'ok'), getProp(loc('r0', 4), 'k'))], litI(0)),
                   new Branch([new Pair(getProp(loc('r1', 5), 'ok'), getProp(loc('r1', 5), 'k'))], litI(0))))])))),
  ], loc('acc', 3))));

// 3E. Pass 3: invariant base + difference b + p - d loop (chooseMainLoop shape)
const baseDiffLoopTy = new Func([arrIntTy, Int.value, Int.value, Int.value, Int.value, Int.value], Int.value);
const baseDiffLoop = typed(baseDiffLoopTy, new Abs([p('buf', 0), p('b1', 1), p('lim', 2), p('bpp', 3), p('p', 4), p('acc', 5)],
  new Branch([
    new Pair(gteI(loc('p', 4), loc('lim', 2)), loc('acc', 5)),
  ],
    new Let(new Just('i1'), 6, addI(loc('b1', 1), loc('p', 4)),
      new Let(new Just('cur'), 7, idxArr(loc('buf', 0), loc('i1', 6)),
        new Let(new Just('prev'), 8, idxArr(loc('buf', 0), subI(loc('i1', 6), loc('bpp', 3))),
          app(v(M, 'baseDiffLoop'), [loc('buf', 0), loc('b1', 1), loc('lim', 2), loc('bpp', 3), addI(loc('p', 4), litI(1)), addI(loc('acc', 5), subI(loc('cur', 7), loc('prev', 8)))])))))));

// 3F. Pass 3: ST.for reading hoisted slice with invariant base (unfilterRow shape)
const forBaseSumTy = new Func([arrIntTy, Int.value, Int.value, Int.value], Int.value);
const forBaseSum = typed(forBaseSumTy, new Abs([p('buf', 0), p('base', 1), p('lo', 2), p('hi', 3)],
  app(v('Control.Monad.ST.Internal', 'run'), [
    new EffectDefer(
      new EffectBind(new Just('accRef'), 4, new PrimEffect(new EffectRefNew(litI(0))),
        new EffectBind(Nothing.value, 5,
          app(v('Control.Monad.ST.Internal', 'for'), [
            loc('lo', 2),
            loc('hi', 3),
            new Abs([p('i', 6)], new EffectDefer(
              new Let(new Just('x'), 7, idxArr(loc('buf', 0), addI(loc('base', 1), loc('i', 6))),
                new EffectBind(new Just('cur'), 8, new PrimEffect(new EffectRefRead(loc('accRef', 4))),
                  new EffectBind(Nothing.value, 9,
                    new PrimEffect(new EffectRefWrite(loc('accRef', 4), addI(loc('cur', 8), loc('x', 7)))),
                    new EffectPure(v('Data.Unit', 'unit'))))))),
          ]),
          new PrimEffect(new EffectRefRead(loc('accRef', 4)))))),
  ])));

// 3G. Pass 3: ST.while Pattern 1 (Csv_Core_scanChunkFlat shape) & Pattern 2 (standard while)
const whileScanStopTy = new Func([arrIntTy, Int.value, Int.value, Int.value], Int.value);
const whileScanStop = typed(whileScanStopTy, new Abs([p('buf', 0), p('start', 1), p('lim', 2), p('stopVal', 3)],
  app(v('Control.Monad.ST.Internal', 'run'), [
    new EffectDefer(
      new EffectBind(new Just('posRef'), 4, new PrimEffect(new EffectRefNew(loc('start', 1))),
        new EffectBind(Nothing.value, 5,
          app(v('Control.Monad.ST.Internal', 'while'), [
            new EffectDefer(
              new EffectBind(new Just('idx'), 6, new PrimEffect(new EffectRefRead(loc('posRef', 4))),
                new Branch([
                  new Pair(gteI(loc('idx', 6), loc('lim', 2)), new EffectPure(litB(false))),
                ],
                  new Let(new Just('ch'), 7, idxArr(loc('buf', 0), loc('idx', 6)),
                    new Branch([
                      new Pair(eqI(loc('ch', 7), loc('stopVal', 3)), new EffectPure(litB(false))),
                    ],
                      new EffectBind(Nothing.value, 8,
                        new PrimEffect(new EffectRefWrite(loc('posRef', 4), addI(loc('idx', 6), litI(1)))),
                        new EffectPure(litB(true)))))))),
            new EffectDefer(new PrimEffect(new EffectRefRead(loc('posRef', 4)))),
          ]),
          new PrimEffect(new EffectRefRead(loc('posRef', 4)))))),
  ])));

const whileStdSumTy = new Func([arrIntTy, Int.value, Int.value], Int.value);
const whileStdSum = typed(whileStdSumTy, new Abs([p('buf', 0), p('start', 1), p('lim', 2)],
  app(v('Control.Monad.ST.Internal', 'run'), [
    new EffectDefer(
      new EffectBind(new Just('posRef'), 3, new PrimEffect(new EffectRefNew(loc('start', 1))),
        new EffectBind(new Just('accRef'), 4, new PrimEffect(new EffectRefNew(litI(0))),
          new EffectBind(Nothing.value, 5,
            app(v('Control.Monad.ST.Internal', 'while'), [
              new EffectDefer(
                new EffectBind(new Just('i'), 6, new PrimEffect(new EffectRefRead(loc('posRef', 3))),
                  new EffectPure(ltI(loc('i', 6), loc('lim', 2))))),
              new EffectDefer(
                new EffectBind(new Just('i'), 7, new PrimEffect(new EffectRefRead(loc('posRef', 3))),
                  new Let(new Just('x'), 8, idxArr(loc('buf', 0), loc('i', 7)),
                    new EffectBind(new Just('a'), 9, new PrimEffect(new EffectRefRead(loc('accRef', 4))),
                      new EffectBind(Nothing.value, 10,
                        new PrimEffect(new EffectRefWrite(loc('accRef', 4), addI(loc('a', 9), loc('x', 8)))),
                        new EffectBind(Nothing.value, 11,
                          new PrimEffect(new EffectRefWrite(loc('posRef', 3), addI(loc('i', 7), litI(1)))),
                          new EffectPure(v('Data.Unit', 'unit')))))))),
            ]),
            new PrimEffect(new EffectRefRead(loc('accRef', 4))))))),
  ])));

// 3H. Pass 3: ST.for with scaled affine index (base + (i << 2) + 0..3 and i * 3)
const forScaled4SumTy = new Func([arrIntTy, Int.value, Int.value], Int.value);
const forScaled4Sum = typed(forScaled4SumTy, new Abs([p('buf', 0), p('base', 1), p('n', 2)],
  app(v('Control.Monad.ST.Internal', 'run'), [
    new EffectDefer(
      new EffectBind(new Just('accRef'), 3, new PrimEffect(new EffectRefNew(litI(0))),
        new EffectBind(Nothing.value, 4,
          app(v('Control.Monad.ST.Internal', 'for'), [
            litI(0), loc('n', 2),
            new Abs([p('i', 5)], new EffectDefer(
              new Let(new Just('sh'), 6, shlI(loc('i', 5), litI(2)),
                new Let(new Just('off'), 7, addI(loc('base', 1), loc('sh', 6)),
                  new Let(new Just('s'), 8,
                    addI(addI(idxArr(loc('buf', 0), loc('off', 7)), idxArr(loc('buf', 0), addI(loc('off', 7), litI(3)))),
                      idxArr(loc('buf', 0), mulI(loc('i', 5), litI(3)))),
                    new EffectBind(new Just('cur'), 9, new PrimEffect(new EffectRefRead(loc('accRef', 3))),
                      new EffectBind(Nothing.value, 10,
                        new PrimEffect(new EffectRefWrite(loc('accRef', 3), addI(loc('cur', 9), loc('s', 8)))),
                        new EffectPure(v('Data.Unit', 'unit'))))))))),
          ]),
          new PrimEffect(new EffectRefRead(loc('accRef', 3)))))),
  ])));

// 3I. Pass 3: ST.while with Let-wrapped guard, stride-4 let next = i + 4, and let-propagated static LUT
const whileLutScan4Ty = new Func([arrIntTy, arrIntTy, Int.value, Int.value], Int.value);
const whileLutScan4 = typed(whileLutScan4Ty, new Abs([p('buf', 0), p('flags', 1), p('start', 2), p('lim4', 3)],
  app(v('Control.Monad.ST.Internal', 'run'), [
    new EffectDefer(
      new EffectBind(new Just('posRef'), 4, new PrimEffect(new EffectRefNew(loc('start', 2))),
        new EffectBind(Nothing.value, 5,
          app(v('Control.Monad.ST.Internal', 'while'), [
            new EffectDefer(
              new EffectBind(new Just('idx'), 6, new PrimEffect(new EffectRefRead(loc('posRef', 4))),
                new Let(new Just('done'), 7, gteI(loc('idx', 6), loc('lim4', 3)),
                  new Branch([
                    new Pair(loc('done', 7), new EffectPure(litB(false))),
                  ],
                    new Let(new Just('b0'), 8, andI(idxArr(loc('buf', 0), loc('idx', 6)), litI(255)),
                      new Let(new Just('b1'), 9, andI(idxArr(loc('buf', 0), addI(loc('idx', 6), litI(1))), litI(255)),
                        new Let(new Just('b2'), 10, andI(idxArr(loc('buf', 0), addI(loc('idx', 6), litI(2))), litI(255)),
                          new Let(new Just('b3'), 11, andI(idxArr(loc('buf', 0), addI(loc('idx', 6), litI(3))), litI(255)),
                            new Let(new Just('f'), 12,
                              orI(orI(idxArr(loc('flags', 1), loc('b0', 8)), idxArr(loc('flags', 1), loc('b1', 9))),
                                orI(idxArr(loc('flags', 1), loc('b2', 10)), idxArr(loc('flags', 1), loc('b3', 11)))),
                              new Branch([
                                new Pair(eqI(loc('f', 12), litI(0)),
                                  new Let(new Just('nxt'), 13, addI(loc('idx', 6), litI(4)),
                                    new EffectBind(Nothing.value, 14,
                                      new PrimEffect(new EffectRefWrite(loc('posRef', 4), loc('nxt', 13))),
                                      new EffectPure(litB(true))))),
                              ], new EffectPure(litB(false)))))))))))),
            new EffectDefer(new PrimEffect(new EffectRefRead(loc('posRef', 4)))),
          ]),
          new PrimEffect(new EffectRefRead(loc('posRef', 4)))))),
  ])));

// 3J. Pass 3: Inner-branch limit tightening (outer p < len, inner p + 1 < len reading buf[p + 1]!)
const innerLookaheadSumTy = new Func([arrIntTy, Int.value, Int.value, Int.value], Int.value);
const innerLookaheadSum = typed(innerLookaheadSumTy, new Abs([p('buf', 0), p('len', 1), p('pos', 2), p('acc', 3)],
  new Branch([
    new Pair(gteI(loc('pos', 2), loc('len', 1)), loc('acc', 3)),
  ],
    new Let(new Just('a'), 4, idxArr(loc('buf', 0), loc('pos', 2)),
      new Branch([
        new Pair(boolAnd(ltI(loc('acc', 3), litI(1000000)), ltI(addI(loc('pos', 2), litI(1)), loc('len', 1))),
          new Let(new Just('b'), 5, idxArr(loc('buf', 0), addI(loc('pos', 2), litI(1))),
            app(v(M, 'innerLookaheadSum'), [loc('buf', 0), loc('len', 1), addI(loc('pos', 2), litI(2)), addI(loc('acc', 3), addI(loc('a', 4), loc('b', 5)))]))),
      ],
        app(v(M, 'innerLookaheadSum'), [loc('buf', 0), loc('len', 1), addI(loc('pos', 2), litI(1)), addI(loc('acc', 3), loc('a', 4))]))))));

const moduleBindings = [
  { recursive: true, bindings: [new Tuple('scanEscapeLoop', scanEscapeLoop)] },
  { recursive: false, bindings: [new Tuple('roundTripCps', roundTripCps)] },
  { recursive: false, bindings: [new Tuple('joinDirect', joinDirect)] },
  { recursive: false, bindings: [new Tuple('wrapJoinInto', wrapJoinInto)] },
  { recursive: true, bindings: [new Tuple('stride16Sum', stride16Sum)] },
  { recursive: true, bindings: [new Tuple('matchLen2Ptr', matchLen2Ptr)] },
  { recursive: true, bindings: [new Tuple('tableLookupLoop', tableLookupLoop)] },
  { recursive: true, bindings: [new Tuple('numStride2', numStride2)] },
  { recursive: true, bindings: [new Tuple('recStride2', recStride2)] },
  { recursive: true, bindings: [new Tuple('baseDiffLoop', baseDiffLoop)] },
  { recursive: false, bindings: [new Tuple('forBaseSum', forBaseSum)] },
  { recursive: false, bindings: [new Tuple('whileScanStop', whileScanStop)] },
  { recursive: false, bindings: [new Tuple('whileStdSum', whileStdSum)] },
  { recursive: false, bindings: [new Tuple('forScaled4Sum', forScaled4Sum)] },
  { recursive: false, bindings: [new Tuple('whileLutScan4', whileLutScan4)] },
  { recursive: true, bindings: [new Tuple('innerLookaheadSum', innerLookaheadSum)] },
];

const arities = mapFromFoldable(ordString)(foldableArray)([
  new Tuple('Data_Maybe_Just', new Func([Any.value], maybeTy)),
  new Tuple('Data_Maybe_Nothing', maybeTy),
  new Tuple('Data_Unit_unit', Unit.value),
  new Tuple('Data_Enum_toCharCode', new Func([CharTy.value], Int.value)),
  new Tuple('Data_String_CodeUnits__charAt', new Func([Any.value, Any.value, Int.value, StrTy.value], maybeTy)),
  new Tuple('Data_String_CodePoints_fromCodePointArray', new Func([arrIntTy], StrTy.value)),
  new Tuple('Data_String_CodePoints_toCodePointArray', new Func([StrTy.value], arrIntTy)),
  new Tuple('Data_String_Common_joinWith', new Func([StrTy.value, arrStrTy], StrTy.value)),
  new Tuple('Control_Monad_ST_Internal_run', new Func([stTy(Any.value)], Any.value)),
  new Tuple('Control_Monad_ST_Internal_for', new Func([Int.value, Int.value, new Func([Int.value], stTy(Unit.value))], stTy(Unit.value))),
  new Tuple('Control_Monad_ST_Internal_while', new Func([stTy(BoolTy.value), stTy(Any.value)], stTy(Unit.value))),
  new Tuple(`${M}_scanEscapeLoop`, scanEscapeLoopTy),
  new Tuple(`${M}_roundTripCps`, roundTripCpsTy),
  new Tuple(`${M}_joinDirect`, joinDirectTy),
  new Tuple(`${M}_wrapJoinInto`, wrapJoinIntoTy),
  new Tuple(`${M}_stride16Sum`, stride16SumTy),
  new Tuple(`${M}_matchLen2Ptr`, matchLen2PtrTy),
  new Tuple(`${M}_tableLookupLoop`, tableLookupLoopTy),
  new Tuple(`${M}_numStride2`, numStride2Ty),
  new Tuple(`${M}_recStride2`, recStride2Ty),
  new Tuple(`${M}_baseDiffLoop`, baseDiffLoopTy),
  new Tuple(`${M}_forBaseSum`, forBaseSumTy),
  new Tuple(`${M}_whileScanStop`, whileScanStopTy),
  new Tuple(`${M}_whileStdSum`, whileStdSumTy),
  new Tuple(`${M}_forScaled4Sum`, forScaled4SumTy),
  new Tuple(`${M}_whileLutScan4`, whileLutScan4Ty),
  new Tuple(`${M}_innerLookaheadSum`, innerLookaheadSumTy),
]);

const shapes = ['k,ok'];
const shapeSet = setFromFoldable(foldableArray)(ordString)(shapes);
const modCode = codegenModuleWithLayouts(emptyMap)({
  threaded: false,
  moduleValues: emptySet,
  moduleExports: setFromFoldable(foldableArray)(ordString)([
    'scanEscapeLoop', 'roundTripCps', 'joinDirect', 'wrapJoinInto',
    'stride16Sum', 'matchLen2Ptr', 'tableLookupLoop', 'numStride2',
    'recStride2', 'baseDiffLoop', 'forBaseSum', 'whileScanStop', 'whileStdSum',
    'forScaled4Sum', 'whileLutScan4', 'innerLookaheadSum',
  ]),
  fieldRenames: emptyMap,
  knownRecordShapes: shapeSet,
  jsonSchemas: false,
  jsonLayouts: false,
  jsonArrays: false,
  uncurriedFns: emptySet,
  externalStrBorrowFns: emptyMap,
})(emptyMap)(arities)(emptyMap)({
  name: M,
  dataDecls: [],
  classDecls: [],
})({
  name: M,
  foreign: emptySet,
  bindings: moduleBindings,
});

test('structural codegen assertions for is_ascii_fast, CodePoints/joinWith intrinsics, and general slice BCE', () => {
  const fnSlice = (name, nextName) => {
    const start = modCode.indexOf(name);
    assert.ok(start >= 0, `expected ${name} in generated Rust`);
    const end = nextName ? modCode.indexOf(nextName, start + 1) : modCode.length;
    return modCode.slice(start, end >= 0 ? end : modCode.length);
  };

  // Pass 1: PursString loop ASCII hoist uses .is_ascii_fast() (O(1))
  const escFn = fnSlice(`pub fn ${M}_scanEscapeLoop`, `pub fn ${M}_roundTripCps`);
  assert.match(escFn, /__purust_ascii_purs_local_0: bool = \(purs_local_0\)\.is_ascii_fast\(\)/,
    'hoistLoopAsciiStrs on PursString param must emit .is_ascii_fast(), not O(N) .is_ascii()');

  // Pass 2: CodePoints & joinWith intrinsics + __into lowering
  const rtFn = fnSlice(`pub fn ${M}_roundTripCps`, `pub fn ${M}_joinDirect`);
  assert.match(rtFn, /purust_core::purust_(?:str_)?to_code_point_array\(/, 'toCodePointArray must lower to purust_(str_)to_code_point_array');
  assert.match(rtFn, /purust_core::purust_from_code_point_array\(/, 'fromCodePointArray must lower to purust_from_code_point_array');

  const jwFn = fnSlice(`pub fn ${M}_joinDirect`, `fn ${M}_wrapJoinInto`);
  assert.match(jwFn, /purust_core::purust_str_join_with_ascii\(/, 'joinWith must lower to purust_str_join_with_ascii');

  const wrapFn = fnSlice(`pub fn ${M}_wrapJoinInto`, `fn ${M}_stride16Sum`);
  assert.match(wrapFn, /purust_core::purust_str_join_with_into\(/, 'joinWith in string concat chain must lower to purust_str_join_with_into');
  assert.match(wrapFn, /purust_core::purust_from_code_point_array_into\(/, 'fromCodePointArray in string concat chain must lower to purust_from_code_point_array_into');

  // Pass 3: Stride-K, co-moving 2-ptr, multi-slice + static range, Number/Record, base-diff, ST.for, ST.while BCE
  const s16Fn = fnSlice(`fn ${M}_stride16Sum`, `fn ${M}_matchLen2Ptr`);
  assert.match(s16Fn, /(?:__purust_isl_purs_local_0\.get_unchecked|__purust_sl_0\.get_unchecked_i64)\(/, 'stride16Sum must elide slice bounds checks');
  assert.match(s16Fn, /\+ 15_usize/, 'stride16Sum must fold let-aliased and direct constant offsets into usize unchecked reads');

  const m2Fn = fnSlice(`fn ${M}_matchLen2Ptr`, `fn ${M}_tableLookupLoop`);
  assert.match(m2Fn, /(?:__purust_isl_purs_local_0\.get_unchecked|__purust_sl_0\.get_unchecked_i64)\(/, 'matchLen2Ptr must elide bounds checks for both co-moving pointers');

  const tblFn = fnSlice(`fn ${M}_tableLookupLoop`, `fn ${M}_numStride2`);
  assert.match(tblFn, /(?:__purust_isl_purs_local_0\.get_unchecked|__purust_sl_0\.get_unchecked_i64)\(/, 'tableLookupLoop must elide src slice bounds checks');
  assert.match(tblFn, /(?:__purust_isl_purs_local_1\.get_unchecked|__purust_sl_1\.get_unchecked_i64)\(/, 'tableLookupLoop must elide static-range table bounds checks');
  assert.match(tblFn, /511_usize < (?:__purust_isl_purs_local_1|__purust_sl_1)\.len\(\)/, 'tableLookupLoop must guard static-range max index 511');

  const numFn = fnSlice(`fn ${M}_numStride2`, `fn ${M}_recStride2`);
  assert.match(numFn, /__purust_nsl_purs_local_0\.get_unchecked\(/, 'numStride2 must elide f64 slice bounds checks');

  const recFn = fnSlice(`fn ${M}_recStride2`, `fn ${M}_baseDiffLoop`);
  assert.match(recFn, /__purust_bsl_purs_local_0\.get_unchecked\(/, 'recStride2 must elide boxed Record slice bounds checks');

  const bdFn = fnSlice(`fn ${M}_baseDiffLoop`, `pub fn ${M}_forBaseSum`);
  assert.match(bdFn, /__bce_base_/, 'baseDiffLoop must hoist invariant base/difference');
  assert.match(bdFn, /(?:__purust_isl_purs_local_0\.get_unchecked|__purust_sl_0\.get_unchecked_i64)\(/, 'baseDiffLoop must elide bounds checks on b+p and b+p-d');

  const forFn = fnSlice(`pub fn ${M}_forBaseSum`, `pub fn ${M}_whileScanStop`);
  assert.match(forFn, /(?:__purust_isl_purs_local_0\.get_unchecked|__purust_sl_0\.get_unchecked_i64)\(/, 'ST.for with invariant base must elide slice bounds checks');

  const w1Fn = fnSlice(`pub fn ${M}_whileScanStop`, `pub fn ${M}_whileStdSum`);
  assert.match(w1Fn, /(?:__purust_isl_purs_local_0\.get_unchecked|__purust_sl_0\.get_unchecked_i64)\(/, 'ST.while Pattern 1 must elide slice bounds checks');

  const w2Fn = fnSlice(`pub fn ${M}_whileStdSum`, `pub fn ${M}_forScaled4Sum`);
  assert.match(w2Fn, /(?:__purust_isl_purs_local_0\.get_unchecked|__purust_sl_0\.get_unchecked_i64)\(/, 'ST.while Pattern 2 must elide slice bounds checks');

  const fs4Fn = fnSlice(`pub fn ${M}_forScaled4Sum`, `pub fn ${M}_whileLutScan4`);
  assert.match(fs4Fn, /(?:__purust_isl_purs_local_0\.get_unchecked|__purust_sl_0\.get_unchecked_i64)\(/, 'ST.for scaled affine (i << 2 and i * 3) must elide slice bounds checks');
  assert.match(fs4Fn, /\* 4_i64/, 'ST.for scaled affine must multiply limit by scale 4 in pre-loop guard');

  const wl4Fn = fnSlice(`pub fn ${M}_whileLutScan4`, `fn ${M}_innerLookaheadSum`);
  assert.match(wl4Fn, /(?:__purust_isl_purs_local_0\.get_unchecked|__purust_sl_0\.get_unchecked_i64)\(/, 'ST.while Let-guard stride-4 must elide buf bounds checks');
  assert.match(wl4Fn, /(?:__purust_isl_purs_local_1\.get_unchecked|__purust_sl_1\.get_unchecked_i64)\(/, 'ST.while Let-guard stride-4 must elide static LUT bounds checks');
  assert.match(wl4Fn, /255_usize < (?:__purust_isl_purs_local_1|__purust_sl_1)\.len\(\)/, 'ST.while static LUT must guard max index 255');

  const ilFn = fnSlice(`fn ${M}_innerLookaheadSum`, null);
  assert.match(ilFn, /(?:__purust_isl_purs_local_0\.get_unchecked|__purust_sl_0\.get_unchecked_i64)\(/, 'innerLookaheadSum must elide both buf[p] and inner-guarded buf[p+1]');
  assert.match(ilFn, /purs_local_1(?: as i64)? - 1_i64\)\) as usize\) < (?:__purust_isl_purs_local_0|__purust_sl_0)\.len\(\)/, 'innerLookaheadSum pre-loop guard must use len - 1 (not len < len!)');
});

function buildAndRun(threaded) {
  const runtime = fileURLToPath(
    new URL(threaded ? '../../runtime/perceus_ptr/src/threaded.rs' : '../../runtime/perceus_ptr/src/local.rs', import.meta.url)
  );
  const preludeRaw = codegenPreludeWithRenamesAndLayouts(emptyMap)(emptyMap)(shapes);
  const prelude = threaded ? threadedPrelude(preludeRaw) : preludeRaw;
  const body = threaded ? threadedRust(modCode) : modCode;
  const rc = threaded ? 'std::sync::Arc' : 'std::rc::Rc';

  const src = `${prelude}
extern crate self as purust_core;
#[path = ${JSON.stringify(runtime)}] mod perceus_ptr;

#[allow(non_snake_case)]
mod Purs_Data_Unit {
    pub fn Data_Unit_unit() -> () { () }
}
#[allow(non_snake_case)]
mod Purs_Data_Maybe {
    #[derive(Clone)]
    pub enum Maybe { Just(crate::UnknownType), Nothing }
    impl Maybe {
        pub fn __purust_ctor_Nothing() -> ${rc}<Maybe> { ${rc}::new(Maybe::Nothing) }
    }
}
#[allow(non_snake_case)]
mod Purs_Data_String_CodeUnits {
    #[inline(always)]
    pub fn Data_String_CodeUnits__charAt_fast_ascii(index: i64, s: &str, is_ascii: bool) -> Option<char> {
        let b = s.as_bytes();
        if is_ascii {
            return if (index as u64) < (b.len() as u64) { Some(unsafe { *b.get_unchecked(index as usize) } as char) } else { None };
        }
        if (index as u64) >= (b.len() as u64) { return None; }
        s.chars().nth(index as usize)
    }
}
use Purs_Data_Unit::*;
use Purs_Data_Maybe::*;
use Purs_Data_String_CodeUnits::*;

${body}

fn main() {
    // 1. Pass 1: is_ascii_fast on PursString TCO loop
    assert!(!${M}_scanEscapeLoop(PursString::EMPTY, 0, 0));
    assert!(!${M}_scanEscapeLoop(PursString::from_static("hello_world_0123456789"), 22, 0));
    assert!(${M}_scanEscapeLoop(PursString::from_static("hello\\"world_0123456789"), 22, 0));
    let uni_str = PursString::from_utf8_owned("café😀\\"λ".to_owned());
    assert!(${M}_scanEscapeLoop(uni_str.clone(), uni_str.cu_len(), 0));
    let uni_clean = PursString::from_utf8_owned("café😀λ".to_owned());
    assert!(!${M}_scanEscapeLoop(uni_clean.clone(), uni_clean.cu_len(), 0));

    // 2. Pass 2: fromCodePointArray / toCodePointArray / joinWith (ASCII + Unicode + surrogates + inline/heap)
    for raw in [
        "",
        "a",
        "0123456789abcde",                          // exact 15B inline ASCII boundary
        "0123456789abcdef",                         // 16B heap ASCII boundary
        "hello world from purust codepoints test!", // long heap ASCII
        "café",                                     // inline BMP
        "a😀b",                                     // inline astral emoji (surrogate pair)
        "héllo 😀 世界 \\u{0} \\u{FFFF} \\u{10FFFF}",  // mixed BMP + NUL + max BMP + max Unicode
    ] {
        let ps = PursString::from_utf8_slice(raw);
        let rt = ${M}_roundTripCps(ps.clone());
        assert_eq!(rt.as_str(), ps.as_str(), "round-trip failed for {:?}", raw);
        assert_eq!(rt.is_ascii_fast(), ps.is_ascii_fast(), "ascii flag mismatch for {:?}", raw);
    }
    // Direct Int32Array, IntArray (i64), Boxed Array, and lone surrogate round-trip
    let cps_ascii_15 = mk_int32_array((65..80).collect());
    let s15 = purust_from_code_point_array(&cps_ascii_15);
    assert_eq!(s15.as_str(), "ABCDEFGHIJKLMNO");
    assert!(s15.is_ascii_fast());
    let cps_ascii_32 = mk_int32_array((65..97).collect());
    let s32 = purust_from_code_point_array(&cps_ascii_32);
    assert_eq!(s32.len(), 32);
    assert!(s32.is_ascii_fast());
    // Lone surrogates (separated) stay lone surrogates; adjacent high+low surrogate pair combines to astral 0x103FF (exact UTF-16 PureScript semantics)
    let cps_i64 = mk_int_array(vec![0x41, 0xE9, 0xD800, 0x20, 0xDFFF, 0xF800, 0x1F600, 0x10FFFF]);
    let s_surr = purust_from_code_point_array(&cps_i64);
    assert!(!s_surr.is_ascii_fast());
    let decoded = purust_to_code_point_array(&s_surr);
    let dec_slice = decoded.int32_array_slice_now().expect("i32 slice");
    assert_eq!(dec_slice, &[0x41, 0xE9, 0xD800, 0x20, 0xDFFF, 0xF800, 0x1F600, 0x10FFFF]);
    let adj_pair = purust_from_code_point_array(&mk_int_array(vec![0xD800, 0xDFFF]));
    assert_eq!(purust_to_code_point_array(&adj_pair).int32_array_slice_now().unwrap(), &[0x103FF]);
    let cps_boxed = mk_array(vec![mk_int(104), mk_int(105)]);
    assert_eq!(purust_from_code_point_array(&cps_boxed).as_str(), "hi");
    assert_eq!(purust_from_code_point_array(&Value::EmptyArray).as_str(), "");
    assert!(matches!(purust_to_code_point_array(&PursString::EMPTY), Value::EmptyArray));
    // Large > 4096 non-ASCII array (tests chunked path)
    let mut big_cps: Vec<i32> = Vec::with_capacity(5000);
    for i in 0..5000 { big_cps.push(if i % 7 == 0 { 0x1F600 } else { 65 + (i % 26) }); }
    let big_s = purust_from_code_point_array(&mk_int32_array(big_cps.clone()));
    let big_back = purust_to_code_point_array(&big_s);
    assert_eq!(big_back.int32_array_slice_now().unwrap(), big_cps.as_slice());

    // joinWith: empty, single, inline ASCII, heap ASCII, Unicode sep, mixed SharedString + String, __into
    assert_eq!(${M}_joinDirect(PursString::from_static(","), Value::EmptyArray).as_str(), "");
    let one = mk_array(vec![Value::SharedString(PursString::from_static("solo"))]);
    assert_eq!(${M}_joinDirect(PursString::from_static(","), one).as_str(), "solo");
    let short_arr = mk_array(vec![
        Value::SharedString(PursString::from_static("a")),
        Value::String("bb".to_owned()),
        Value::SharedString(PursString::from_static("ccc")),
    ]);
    let j_short = ${M}_joinDirect(PursString::from_static("-"), short_arr.clone());
    assert_eq!(j_short.as_str(), "a-bb-ccc");
    assert!(j_short.is_ascii_fast());
    let j_uni_sep = ${M}_joinDirect(PursString::from_utf8_slice("•"), short_arr.clone());
    assert_eq!(j_uni_sep.as_str(), "a•bb•ccc");
    assert!(!j_uni_sep.is_ascii_fast());
    let long_arr = mk_array((0..10).map(|i| Value::SharedString(PursString::from_std_string(format!("item{}", i)))).collect());
    let j_long = ${M}_joinDirect(PursString::from_static(", "), long_arr);
    assert!(j_long.len() > 15);
    assert!(j_long.is_ascii_fast());
    assert_eq!(j_long.as_str(), "item0, item1, item2, item3, item4, item5, item6, item7, item8, item9");
    let wrapped = ${M}_wrapJoinInto(PursString::from_static("|"), short_arr, mk_int32_array(vec![88, 89, 90]));
    assert_eq!(wrapped.as_str(), "[a|bb|ccc:XYZ]");

    // 3A. Stride-16 TCO loop (Int32Array + IntArray + empty + limit < p0 + near i32::MAX fallback)
    let buf32: Vec<i32> = (1..=64).collect();
    let arr32 = mk_int32_array(buf32.clone());
    let arr64 = mk_int_array((1..=64).collect());
    // Each stripe starting at p adds buf[p]+buf[p+1]+buf[p+2]+buf[p+3]+buf[p+4]+buf[p+7]+buf[p+8]+buf[p+15]
    let expected_s16 = |p0: usize, lim: i64| -> i64 {
        let mut acc = 0i64;
        let mut p = p0 as i64;
        while p <= lim {
            let u = p as usize;
            acc += (buf32[u] + buf32[u+1] + buf32[u+2] + buf32[u+3] + buf32[u+4] + buf32[u+7] + buf32[u+8] + buf32[u+15]) as i64;
            p += 16;
        }
        acc
    };
    assert_eq!(${M}_stride16Sum(arr32.clone(), 0, 48, 0), expected_s16(0, 48));
    assert_eq!(${M}_stride16Sum(arr64.clone(), 0, 48, 0), expected_s16(0, 48));
    assert_eq!(${M}_stride16Sum(arr32.clone(), 16, 48, 5), expected_s16(16, 48) + 5);
    assert_eq!(${M}_stride16Sum(Value::EmptyArray, 0, -1, 99), 99);
    assert_eq!(${M}_stride16Sum(arr32.clone(), 50, 48, 7), 7);
    assert_eq!(${M}_stride16Sum(arr32.clone(), 2147483645, 2147483640, 11), 11);

    // 3B. Co-moving 2-pointer stride-4 + stride-1 loop (matches, mismatches, aliasing p1==p2, empty)
    let m_arr = mk_int32_array(vec![1, 2, 3, 4, 5, 6, 7, 8, 9, 1, 2, 3, 4, 5, 6, 99, 8, 9]);
    assert_eq!(${M}_matchLen2Ptr(m_arr.clone(), 0, 9, 9), 6); // matches 0..6 vs 9..15, differs at 6 vs 15
    assert_eq!(${M}_matchLen2Ptr(m_arr.clone(), 0, 0, 18), 18); // aliasing p1 == p2
    assert_eq!(${M}_matchLen2Ptr(m_arr.clone(), 0, 1, 18), 0); // immediate mismatch
    assert_eq!(${M}_matchLen2Ptr(Value::EmptyArray, 0, 0, 0), 0);

    // 3C. Multi-slice + static-range table lookup
    let tbl: Vec<i32> = (0..512).map(|i| (i * 3 + 1) as i32).collect();
    let src_t: Vec<i32> = vec![0x01020304, -0x05060708, 12, 255, 77, 88];
    let exp_tbl = |s: &[i32]| -> i64 {
        let mut p = 0usize;
        let mut acc = 0i64;
        while p + 4 <= s.len() {
            let t0 = tbl[256 + ((s[p] as u32 & 255) as usize)] as i64;
            let t1 = tbl[((s[p + 3] as u32) >> 24) as usize] as i64;
            acc += t0 + t1;
            p += 4;
        }
        while p < s.len() {
            acc += tbl[(s[p] as u32 & 255) as usize] as i64;
            p += 1;
        }
        acc
    };
    assert_eq!(${M}_tableLookupLoop(mk_int32_array(src_t.clone()), mk_int32_array(tbl.clone()), 0, src_t.len() as i64, 0), exp_tbl(&src_t));

    // 3D. Multi-type Number (incl. -0.0, NaN, +Inf, -Inf) & boxed Record stride-2 loops
    let n_arr = mk_number_array(vec![1.5, 2.25, -0.0, 4.0, 0.5, 0.25]);
    assert_eq!(${M}_numStride2(n_arr, 0, 6, 0.0), 8.5);
    let n_neg0 = mk_number_array(vec![-0.0, -0.0]);
    let r_neg0 = ${M}_numStride2(n_neg0, 0, 2, -0.0);
    assert!(r_neg0 == 0.0 && r_neg0.is_sign_negative(), "must preserve -0.0");
    assert!(${M}_numStride2(mk_number_array(vec![1.0, f64::NAN]), 0, 2, 0.0).is_nan());
    assert!(${M}_numStride2(mk_number_array(vec![1.0, f64::INFINITY]), 0, 2, 0.0).is_infinite());
    let mk_rec = |k: i64, ok: bool| Record_k_ok::into_value(Record_k_ok { k: Some(mk_int(k)), ok: Some(mk_bool(ok)) });
    let rec_arr = mk_array(vec![mk_rec(10, true), mk_rec(20, false), mk_rec(30, true), mk_rec(40, true)]);
    assert_eq!(${M}_recStride2(rec_arr, 0, 4, 0), 80);

    // 3E. Invariant base + difference (including negative b1 - bpp when p >= bpp!)
    let bd_arr = mk_int32_array(vec![10, 20, 30, 40, 15, 25, 35, 45, 20, 30, 40, 50]);
    // b1=0, bpp=4, p=4..12 => (b1 - bpp = -4 < 0, b1 + p - bpp >= 0!): sum of (buf[i] - buf[i-4]) = 8 * 5 = 40
    assert_eq!(${M}_baseDiffLoop(bd_arr.clone(), 0, 12, 4, 4, 0), 40);
    assert_eq!(${M}_baseDiffLoop(bd_arr, 4, 8, 4, 0, 0), 40);

    // 3F. ST.for with invariant base
    assert_eq!(${M}_forBaseSum(arr32.clone(), 10, 0, 5), 11 + 12 + 13 + 14 + 15);
    assert_eq!(${M}_forBaseSum(arr32.clone(), 10, 5, 5), 0);
    assert_eq!(${M}_forBaseSum(Value::EmptyArray, 0, 0, 0), 0);

    // 3G. ST.while Pattern 1 (Csv scanChunkFlat shape) & Pattern 2 (standard while)
    let w_arr = mk_int32_array(vec![65, 66, 67, 44, 68, 69]);
    assert_eq!(${M}_whileScanStop(w_arr.clone(), 0, 6, 44), 3);
    assert_eq!(${M}_whileScanStop(w_arr.clone(), 4, 6, 44), 6);
    assert_eq!(${M}_whileScanStop(Value::EmptyArray, 0, 0, 44), 0);
    assert_eq!(${M}_whileStdSum(w_arr.clone(), 0, 6), 65 + 66 + 67 + 44 + 68 + 69);
    assert_eq!(${M}_whileStdSum(w_arr, 3, 6), 44 + 68 + 69);
    assert_eq!(${M}_whileStdSum(Value::EmptyArray, 0, 0), 0);

    // 3H. ST.for scaled affine (base + (i << 2) + 0..3 and i * 3)
    let mut exp_fs4 = 0i64;
    for i in 0..8usize { exp_fs4 += (buf32[4 + i*4] + buf32[4 + i*4 + 3] + buf32[i*3]) as i64; }
    assert_eq!(${M}_forScaled4Sum(arr32.clone(), 4, 8), exp_fs4);
    assert_eq!(${M}_forScaled4Sum(arr32, 4, 0), 0);
    assert_eq!(${M}_forScaled4Sum(Value::EmptyArray, 0, 0), 0);

    // 3I. ST.while Let-wrapped guard + stride-4 let next + 256-entry static LUT
    let mut flags = vec![0i32; 256];
    flags[44] = 1; // comma
    let lut_buf = mk_int32_array(vec![65, 66, 67, 68, 69, 70, 71, 72, 73, 44, 75, 76, 77]);
    let flags_arr = mk_int32_array(flags);
    assert_eq!(${M}_whileLutScan4(lut_buf.clone(), flags_arr.clone(), 0, 10), 8); // stops on 3rd 4-byte chunk containing 44
    assert_eq!(${M}_whileLutScan4(lut_buf, flags_arr.clone(), 0, 8), 8);
    assert_eq!(${M}_whileLutScan4(Value::EmptyArray, flags_arr, 0, 0), 0);

    // 3J. Inner-branch lookahead guard (p < len outer, p + 1 < len inner) with len == buf.len()!
    assert_eq!(${M}_innerLookaheadSum(mk_int32_array(vec![10, 20, 30, 40, 50]), 5, 0, 0), 150);
    assert_eq!(${M}_innerLookaheadSum(mk_int32_array(vec![10, 20, 30, 40]), 4, 0, 0), 100);
    assert_eq!(${M}_innerLookaheadSum(mk_int32_array(vec![7]), 1, 0, 0), 7);
    assert_eq!(${M}_innerLookaheadSum(Value::EmptyArray, 0, 0, 9), 9);
}
`;
  const dir = mkdtempSync(join(tmpdir(), `purust-ascii-cp-bce-${threaded ? 'arc' : 'rc'}-`));
  try {
    const rsPath = join(dir, 'main.rs');
    const binPath = join(dir, 'main');
    writeFileSync(rsPath, src);
    const rustcArgs = [
      '--edition=2021', '-O', '-A', 'warnings',
      ...(threaded ? ['--cfg', 'feature="threaded"'] : []),
      rsPath, '-o', binPath,
    ];
    const compile = spawnSync('rustc', rustcArgs, { encoding: 'utf8' });
    assert.equal(compile.status, 0, `rustc (${threaded ? 'Arc' : 'Rc'}) failed:\n${compile.stderr}`);
    const run = spawnSync(binPath, [], { encoding: 'utf8' });
    assert.equal(run.status, 0, `binary (${threaded ? 'Arc' : 'Rc'}) failed:\n${run.stderr}`);
  } finally {
    rmSync(dir, { recursive: true, force: true });
  }
}

test('is_ascii_fast, CodePoints/joinWith intrinsics, and general slice BCE execute cleanly in Rc mode', () => {
  buildAndRun(false);
});

test('is_ascii_fast, CodePoints/joinWith intrinsics, and general slice BCE execute cleanly in Arc (--threaded) mode', () => {
  buildAndRun(true);
});
