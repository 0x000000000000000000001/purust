// Regression tests for:
// 1. Borrowed `&Adt` + `&Value` params on `STStringBuilder` (`__sb`) workers,
//    plus escape fallbacks when the ADT escapes into an STRef or returned value
// 2. Borrowed `Array` element reads (`array_get_ref` / `as_class_ref` / `unwrap_class_ref`)
//    both direct and hoisted via `boxed_array_slice_now()` + BCE in `ST.for`,
//    plus escape fallback when an indexed element escapes
// 3. 1-byte ASCII `String::push('c')` and 2..=8-byte `purust_push_short_ascii`
//    (including quotes, backslashes, control chars, >8B ASCII, and non-ASCII/surrogates)
// 4. Inline `Value::FastClass`/`Value::ClassShared` clone & `PurustCpBuilder` 256B stack buffer + heap overflow
// 5. General `__sl` slice forwarding through `ST.run` / `ST.while` helpers (`Array Int` + `Array Number`)
// 6. Ryu `purust_write_number_ptr` & `ryu_d2s_core` (`div100` + direct-to-`dst` fast path) IEEE-754 parity
import assert from 'node:assert/strict';
import test from 'node:test';
import { mkdtempSync, rmSync, writeFileSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { spawnSync } from 'node:child_process';
import { fileURLToPath } from 'node:url';
import {
  codegenModuleWithCrossRouting,
  codegenPreludeWithRenamesAndLayouts,
} from '../../output/Purust.CodeGen/index.js';
import { stArrayFfiCoreSource } from '../../output/Purust.CodeGen.Prelude.STArrayFfi/index.js';
import { stArrayFfiOpsSource } from '../../output/Purust.CodeGen.Prelude.STArrayFfiOps/index.js';
import { threadedPrelude, threadedRust } from '../../output/Purust.Threading/index.js';
import { empty as emptyMap, fromFoldable as mapFromFoldable } from '../../output/Data.Map/index.js';
import { empty as emptySet, fromFoldable as setFromFoldable } from '../../output/Data.Set/index.js';
import { foldableArray } from '../../output/Data.Foldable/index.js';
import { ordString } from '../../output/Data.Ord/index.js';
import { Just, Nothing } from '../../output/Data.Maybe/index.js';
import { Tuple } from '../../output/Data.Tuple/index.js';
import {
  ADT, Any, Array as ArrayTy, Boolean as BoolTy, Func, Int,
  LitInt, LitNumber, LitString, Number as NumTy, Qualified,
  Record as RecTy, Row, String as StrTy, TypeVar, Unit,
} from '../../output/PureScript.Backend.Optimizer.CoreFn/index.js';
import {
  Abs, Accessor, App, Branch, EffectBind, EffectDefer, EffectPure,
  EffectRefNew, EffectRefRead, EffectRefWrite, GetCtorField, GetProp, Let, Lit, Local,
  Op1, Op2, OpAdd, OpArrayIndex, OpArrayLength, OpEq, OpIntNum, OpIntOrd, OpIsTag,
  OpLt, OpNumberNum, OpStringAppend, Pair, PrimEffect, PrimOp, Typed,
  UncurriedApp, UncurriedEffectApp, Var,
} from '../../output/PureScript.Backend.Optimizer.Syntax/index.js';

const M = 'BorrowSbSliceSuite';
const q = (m, n) => new Qualified(new Just(m), n);
const v = (m, n) => new Var(q(m, n));
const loc = (n, l) => new Local(new Just(n), l);
const p = (n, l) => new Tuple(new Just(n), l);
const litI = (n) => new Lit(new LitInt(n));
const litN = (n) => new Lit(new LitNumber(n));
const litS = (s) => new Lit(new LitString(s));
const app = (fn, args) => new App(fn, args);
const uapp = (fn, args) => new UncurriedApp(fn, args);
const ueff = (fn, args) => new UncurriedEffectApp(fn, args);
const typed = (ty, e) => new Typed(ty, e);
const addI = (a, b) => new PrimOp(new Op2(new OpIntNum(OpAdd.value), a, b));
const eqI = (a, b) => new PrimOp(new Op2(new OpIntOrd(OpEq.value), a, b));
const ltI = (a, b) => new PrimOp(new Op2(new OpIntOrd(OpLt.value), a, b));
const addN = (a, b) => new PrimOp(new Op2(new OpNumberNum(OpAdd.value), a, b));
const catS = (a, b) => new PrimOp(new Op2(OpStringAppend.value, a, b));
const arrLen = (a) => new PrimOp(new Op1(OpArrayLength.value, a));
const unsafeIdx = (a, i) => uapp(v('Data.Array', 'unsafeIndexImpl'), [a, i]);
const isTag = (mod, ctor, e) => new PrimOp(new Op1(new OpIsTag(q(mod, ctor)), e));
const getField = (mod, tyNm, ctor, idx, e) =>
  new Accessor(e, new GetCtorField(q(mod, ctor), 0, tyNm, ctor, `value${idx}`, idx));

const stTy = (elem) => new ADT('Control.Monad.ST.Internal.ST', ['Control', 'Monad', 'ST', 'Internal', 'ST'], [new TypeVar('h'), elem]);
const stRefTy = (elem) => new ADT('Control.Monad.ST.Internal.STRef', ['Control', 'Monad', 'ST', 'Internal', 'STRef'], [new TypeVar('h'), elem]);
const stArrTy = (elem) => new ADT('Data.Array.ST.STArray', ['Data', 'Array', 'ST', 'STArray'], [new TypeVar('h'), elem]);
const arrIntTy = new ArrayTy(Int.value);
const arrNumTy = new ArrayTy(NumTy.value);
const arrStrTy = new ArrayTy(StrTy.value);
const tupTy = (a, b) => new ADT('Data.Tuple.Tuple', ['Data', 'Tuple', 'Tuple'], [a, b]);
const docTy = new ADT(`${M}.Doc`, [M, 'Doc'], []);
const recTy = new RecTy(new Row([
  new Tuple('flag', BoolTy.value),
  new Tuple('score', NumTy.value),
  new Tuple('tag', StrTy.value),
], Nothing.value));

// =========================================================================
// 1 & 2 & 3. Recursive multi-type ADT serializer over STStringBuilder
//   Tests: borrowed `&Doc` + `&Value` STRef on `__sb`, borrowed `Array`
//   element reads (`array_get_ref` + `boxed_array_slice_now()` + BCE),
//   borrowed `Value` ctor field lets, 1-byte `push('c')` & `purust_push_short_ascii`,
//   and let-push `EffectDefer` streaming.
// =========================================================================
const emitDocTy = new Func([stArrTy(StrTy.value), stRefTy(Int.value), docTy, Int.value], stTy(Unit.value));
const emitDoc = typed(emitDocTy, new Abs([p('sb', 0), p('flagRef', 1), p('doc', 2), p('depth', 3)],
  new EffectDefer(
    new Branch([
      new Pair(ltI(litI(8), loc('depth', 3)),
        new EffectBind(Nothing.value, 4, new PrimEffect(new EffectRefWrite(loc('flagRef', 1), litI(1))),
          new EffectPure(v('Data.Unit', 'unit')))),
      new Pair(isTag(M, 'DNull', loc('doc', 2)),
        new EffectBind(Nothing.value, 5, ueff(v('Data.Array.ST', 'pushImpl'), [litS('null'), loc('sb', 0)]),
          new EffectPure(v('Data.Unit', 'unit')))),
      new Pair(isTag(M, 'DBool', loc('doc', 2)),
        new Branch([
          new Pair(getField(M, 'Doc', 'DBool', 0, loc('doc', 2)),
            new EffectBind(Nothing.value, 6, ueff(v('Data.Array.ST', 'pushImpl'), [litS('true'), loc('sb', 0)]),
              new EffectPure(v('Data.Unit', 'unit')))),
        ],
        new EffectBind(Nothing.value, 7, ueff(v('Data.Array.ST', 'pushImpl'), [litS('false'), loc('sb', 0)]),
          new EffectPure(v('Data.Unit', 'unit'))))),
      new Pair(isTag(M, 'DInt', loc('doc', 2)),
        new EffectBind(Nothing.value, 8,
          ueff(v('Data.Array.ST', 'pushImpl'), [app(v('Data.Show', 'showIntImpl'), [getField(M, 'Doc', 'DInt', 0, loc('doc', 2))]), loc('sb', 0)]),
          new EffectPure(v('Data.Unit', 'unit')))),
      new Pair(isTag(M, 'DNum', loc('doc', 2)),
        new EffectBind(Nothing.value, 9,
          ueff(v('Data.Array.ST', 'pushImpl'), [app(v('Data.Show', 'showNumberImpl'), [getField(M, 'Doc', 'DNum', 0, loc('doc', 2))]), loc('sb', 0)]),
          new EffectPure(v('Data.Unit', 'unit')))),
      new Pair(isTag(M, 'DStr', loc('doc', 2)),
        new Let(new Just('s'), 10, getField(M, 'Doc', 'DStr', 0, loc('doc', 2)),
          new Let(new Just('quoted'), 11, catS(litS('"'), catS(loc('s', 10), litS('"'))),
            new EffectDefer(
              new EffectBind(Nothing.value, 12, ueff(v('Data.Array.ST', 'pushImpl'), [loc('quoted', 11), loc('sb', 0)]),
                new EffectPure(v('Data.Unit', 'unit'))))))),
      new Pair(isTag(M, 'DRec', loc('doc', 2)),
        new Let(new Just('r'), 13, typed(recTy, getField(M, 'Doc', 'DRec', 0, loc('doc', 2))),
          new Let(new Just('out'), 14,
            catS(litS('<'), catS(new Accessor(loc('r', 13), new GetProp('tag')),
              catS(litS(':'), catS(app(v('Data.Show', 'showNumberImpl'), [new Accessor(loc('r', 13), new GetProp('score'))]),
                catS(litS(':'), catS(new Branch([new Pair(new Accessor(loc('r', 13), new GetProp('flag')), litS('T'))], litS('F')), litS('>'))))))),
            new EffectDefer(
              new EffectBind(Nothing.value, 15, ueff(v('Data.Array.ST', 'pushImpl'), [loc('out', 14), loc('sb', 0)]),
                new EffectPure(v('Data.Unit', 'unit'))))))),
      new Pair(isTag(M, 'DArr', loc('doc', 2)),
        new Let(new Just('xs'), 16, typed(new ArrayTy(docTy), getField(M, 'Doc', 'DArr', 0, loc('doc', 2))),
          new Let(new Just('n'), 17, arrLen(loc('xs', 16)),
            new Branch([
              new Pair(eqI(loc('n', 17), litI(0)),
                new EffectBind(Nothing.value, 18, ueff(v('Data.Array.ST', 'pushImpl'), [litS('[]'), loc('sb', 0)]),
                  new EffectPure(v('Data.Unit', 'unit')))),
              new Pair(eqI(loc('n', 17), litI(2)),
                new Let(new Just('d0'), 19, typed(docTy, unsafeIdx(loc('xs', 16), litI(0))),
                  new Let(new Just('d1'), 20, typed(docTy, unsafeIdx(loc('xs', 16), litI(1))),
                    new EffectBind(Nothing.value, 21, ueff(v('Data.Array.ST', 'pushImpl'), [litS('['), loc('sb', 0)]),
                      new EffectBind(Nothing.value, 22, app(v(M, 'emitDoc'), [loc('sb', 0), loc('flagRef', 1), loc('d0', 19), addI(loc('depth', 3), litI(1))]),
                        new EffectBind(Nothing.value, 23, ueff(v('Data.Array.ST', 'pushImpl'), [litS(','), loc('sb', 0)]),
                          new EffectBind(Nothing.value, 24, app(v(M, 'emitDoc'), [loc('sb', 0), loc('flagRef', 1), loc('d1', 20), addI(loc('depth', 3), litI(1))]),
                            new EffectBind(Nothing.value, 25, ueff(v('Data.Array.ST', 'pushImpl'), [litS(']'), loc('sb', 0)]),
                              new EffectPure(v('Data.Unit', 'unit')))))))))),
            ],
            new EffectBind(Nothing.value, 26, ueff(v('Data.Array.ST', 'pushImpl'), [litS('['), loc('sb', 0)]),
              new EffectBind(Nothing.value, 27, app(v(M, 'emitDoc'), [loc('sb', 0), loc('flagRef', 1), typed(docTy, unsafeIdx(loc('xs', 16), litI(0))), addI(loc('depth', 3), litI(1))]),
                new EffectBind(Nothing.value, 28,
                  app(v('Control.Monad.ST.Internal', 'for'), [
                    litI(1), loc('n', 17),
                    new Abs([p('i', 29)], new EffectDefer(
                      new EffectBind(Nothing.value, 30, ueff(v('Data.Array.ST', 'pushImpl'), [litS(','), loc('sb', 0)]),
                        app(v(M, 'emitDoc'), [loc('sb', 0), loc('flagRef', 1), typed(docTy, unsafeIdx(loc('xs', 16), loc('i', 29))), addI(loc('depth', 3), litI(1))])))),
                  ]),
                  new EffectBind(Nothing.value, 31, ueff(v('Data.Array.ST', 'pushImpl'), [litS(']'), loc('sb', 0)]),
                    new EffectPure(v('Data.Unit', 'unit')))))))))),
    ],
    // DPair: Array (Tuple String Doc)
    new Let(new Just('ps'), 32, typed(new ArrayTy(tupTy(StrTy.value, docTy)), getField(M, 'Doc', 'DPair', 0, loc('doc', 2))),
      new Let(new Just('m'), 33, arrLen(loc('ps', 32)),
        new Branch([
          new Pair(eqI(loc('m', 33), litI(0)),
            new EffectBind(Nothing.value, 34, ueff(v('Data.Array.ST', 'pushImpl'), [litS('{}'), loc('sb', 0)]),
              new EffectPure(v('Data.Unit', 'unit')))),
        ],
        new Let(new Just('nd'), 35, addI(loc('depth', 3), litI(1)),
          new Let(new Just('p0'), 36, typed(tupTy(StrTy.value, docTy), unsafeIdx(loc('ps', 32), litI(0))),
            new Let(new Just('v0'), 37, getField('Data.Tuple', 'Tuple', 'Tuple', 1, loc('p0', 36)),
              new Let(new Just('hdr0'), 38, catS(litS('{"'), catS(typed(StrTy.value, getField('Data.Tuple', 'Tuple', 'Tuple', 0, loc('p0', 36))), litS('":'))),
                new EffectDefer(
                  new EffectBind(Nothing.value, 39, ueff(v('Data.Array.ST', 'pushImpl'), [loc('hdr0', 38), loc('sb', 0)]),
                    new EffectBind(Nothing.value, 40, app(v(M, 'emitDoc'), [loc('sb', 0), loc('flagRef', 1), typed(docTy, loc('v0', 37)), loc('nd', 35)]),
                      new EffectBind(Nothing.value, 41,
                        app(v('Control.Monad.ST.Internal', 'for'), [
                          litI(1), loc('m', 33),
                          new Abs([p('j', 42)], new EffectDefer(
                            new Let(new Just('pj'), 43, typed(tupTy(StrTy.value, docTy), unsafeIdx(loc('ps', 32), loc('j', 42))),
                              new Let(new Just('vj'), 44, getField('Data.Tuple', 'Tuple', 'Tuple', 1, loc('pj', 43)),
                                new Let(new Just('hdrj'), 45, catS(litS(',"'), catS(typed(StrTy.value, getField('Data.Tuple', 'Tuple', 'Tuple', 0, loc('pj', 43))), litS('":'))),
                                  new EffectDefer(
                                    new EffectBind(Nothing.value, 46, ueff(v('Data.Array.ST', 'pushImpl'), [loc('hdrj', 45), loc('sb', 0)]),
                                      app(v(M, 'emitDoc'), [loc('sb', 0), loc('flagRef', 1), typed(docTy, loc('vj', 44)), loc('nd', 35)])))))))),
                        ]),
                        new EffectBind(Nothing.value, 47, ueff(v('Data.Array.ST', 'pushImpl'), [litS('}'), loc('sb', 0)]),
                          new EffectPure(v('Data.Unit', 'unit'))))))))))))))))));

const serializeDocTy = new Func([docTy], StrTy.value);
const serializeDoc = typed(serializeDocTy, new Abs([p('doc', 0)],
  app(v('Control.Monad.ST.Internal', 'run'), [
    new EffectDefer(
      new EffectBind(new Just('sb'), 1, ueff(v('Data.Array.ST', 'new'), []),
        new EffectBind(new Just('flagRef'), 2, new PrimEffect(new EffectRefNew(litI(0))),
          new EffectBind(Nothing.value, 3, app(v(M, 'emitDoc'), [loc('sb', 1), loc('flagRef', 2), loc('doc', 0), litI(0)]),
            new EffectBind(new Just('flg'), 4, new PrimEffect(new EffectRefRead(loc('flagRef', 2))),
              new EffectBind(Nothing.value, 5,
                new Branch([
                  new Pair(eqI(loc('flg', 4), litI(1)), ueff(v('Data.Array.ST', 'pushImpl'), [litS('!DEEP'), loc('sb', 1)])),
                ], new EffectPure(v('Data.Unit', 'unit'))),
                new EffectBind(new Just('fr'), 6, ueff(v('Data.Array.ST', 'unsafeFreezeImpl'), [loc('sb', 1)]),
                  new EffectPure(app(v('Data.String.Common', 'joinWith'), [litS(''), loc('fr', 6)]))))))))),
  ])));

// Escape fallback 1: `__sb` worker that stores its ADT parameter into an escaping STRef
// (must NOT mark `doc` as borrowed `&'__fa Doc`).
const emitAndCaptureTy = new Func([stArrTy(StrTy.value), stRefTy(docTy), docTy], stTy(Unit.value));
const emitAndCapture = typed(emitAndCaptureTy, new Abs([p('sb', 0), p('sink', 1), p('doc', 2)],
  new EffectDefer(
    new EffectBind(Nothing.value, 3, new PrimEffect(new EffectRefWrite(loc('sink', 1), loc('doc', 2))),
      new EffectBind(Nothing.value, 4, ueff(v('Data.Array.ST', 'pushImpl'), [litS('OK'), loc('sb', 0)]),
        new EffectPure(v('Data.Unit', 'unit')))))));

const runEscapeFallbackTy = new Func([new ArrayTy(docTy)], StrTy.value);
const runEscapeFallback = typed(runEscapeFallbackTy, new Abs([p('arr', 0)],
  app(v('Control.Monad.ST.Internal', 'run'), [
    new EffectDefer(
      new EffectBind(new Just('sb'), 1, ueff(v('Data.Array.ST', 'new'), []),
        // Escape fallback 2: `el` indexed from `arr` escapes into `emitAndCapture` (cannot be borrowed `&Doc`)
        new Let(new Just('el'), 2, typed(docTy, unsafeIdx(loc('arr', 0), litI(0))),
          new EffectBind(new Just('sink'), 3, new PrimEffect(new EffectRefNew(loc('el', 2))),
            new EffectBind(Nothing.value, 4, app(v(M, 'emitAndCapture'), [loc('sb', 1), loc('sink', 3), loc('el', 2)]),
              new EffectBind(new Just('saved'), 5, new PrimEffect(new EffectRefRead(loc('sink', 3))),
                new EffectBind(new Just('flag'), 6, new PrimEffect(new EffectRefNew(litI(0))),
                  new EffectBind(Nothing.value, 7, app(v(M, 'emitDoc'), [loc('sb', 1), loc('flag', 6), typed(docTy, loc('saved', 5)), litI(0)]),
                    new EffectBind(new Just('fr'), 8, ueff(v('Data.Array.ST', 'unsafeFreezeImpl'), [loc('sb', 1)]),
                      new EffectPure(app(v('Data.String.Common', 'joinWith'), [litS(''), loc('fr', 8)]))))))))))),
  ])));

// Short ASCII literal edge cases (1B, 2..=8B with escapes & control bytes, >8B, non-ASCII, surrogate)
const pushLiteralEdgesTy = new Func([StrTy.value], StrTy.value);
const pushLiteralEdges = typed(pushLiteralEdgesTy, new Abs([p('mid', 0)],
  catS(litS('"'),
    catS(litS('\\'),
      catS(litS('\n'),
        catS(litS('\t\r\x00\x01"\\'),
          catS(litS('0123456789'),
            catS(loc('mid', 0),
              catS(litS('é'),
                catS(litS('\uD800'), litS('🚀')))))))))));

// =========================================================================
// 4. PurustCpBuilder >= 256B boundary + heap ASCII inline push
// =========================================================================
const buildCpFromArrTy = new Func([arrIntTy, Int.value], StrTy.value);
const buildCpFromArr = typed(buildCpFromArrTy, new Abs([p('cps', 0), p('n', 1)],
  app(v('Control.Monad.ST.Internal', 'run'), [
    new EffectDefer(
      new EffectBind(new Just('out'), 2, ueff(v('Data.Array.ST', 'new'), []),
        new EffectBind(Nothing.value, 3,
          app(v('Control.Monad.ST.Internal', 'for'), [
            litI(0), loc('n', 1),
            new Abs([p('i', 4)], new EffectDefer(
              new EffectBind(Nothing.value, 5, ueff(v('Data.Array.ST', 'pushImpl'), [unsafeIdx(loc('cps', 0), loc('i', 4)), loc('out', 2)]),
                new EffectPure(v('Data.Unit', 'unit'))))),
          ]),
          new EffectBind(new Just('fr'), 6, ueff(v('Data.Array.ST', 'unsafeFreezeImpl'), [loc('out', 2)]),
            new EffectPure(app(v('Data.String.CodePoints', 'fromCodePointArray'), [loc('fr', 6)])))))),
  ])));

// =========================================================================
// 5. General `__sl` slice forwarding through `ST.run` / `ST.while` helpers
// =========================================================================
const scanByteStepTy = new Func([arrIntTy, Int.value, Int.value], Int.value);
const scanByteStep = typed(scanByteStepTy, new Abs([p('bytes', 0), p('n', 1), p('i', 2)],
  new Branch([
    new Pair(ltI(loc('i', 2), loc('n', 1)), unsafeIdx(loc('bytes', 0), loc('i', 2))),
  ], litI(0))));

const sumBytesWhileTy = new Func([arrIntTy, arrNumTy, Int.value], NumTy.value);
const sumBytesWhile = typed(sumBytesWhileTy, new Abs([p('bytes', 0), p('nums', 1), p('n', 2)],
  app(v('Control.Monad.ST.Internal', 'run'), [
    new EffectDefer(
      new EffectBind(new Just('idx'), 3, new PrimEffect(new EffectRefNew(litI(0))),
        new EffectBind(new Just('acc'), 4, new PrimEffect(new EffectRefNew(litN(0.0))),
          new EffectBind(Nothing.value, 5,
            app(v('Control.Monad.ST.Internal', 'while'), [
              new EffectDefer(
                new EffectBind(new Just('k'), 6, new PrimEffect(new EffectRefRead(loc('idx', 3))),
                  new EffectPure(ltI(loc('k', 6), loc('n', 2))))),
              new EffectDefer(
                new EffectBind(new Just('k'), 7, new PrimEffect(new EffectRefRead(loc('idx', 3))),
                  new EffectBind(new Just('cur'), 8, new PrimEffect(new EffectRefRead(loc('acc', 4))),
                    new EffectBind(Nothing.value, 9,
                      new PrimEffect(new EffectRefWrite(loc('acc', 4),
                        addN(loc('cur', 8), addN(
                          app(v('Data.Int', 'toNumber'), [app(v(M, 'scanByteStep'), [loc('bytes', 0), loc('n', 2), loc('k', 7)])]),
                          unsafeIdx(loc('nums', 1), loc('k', 7)))))),
                      new EffectBind(Nothing.value, 10,
                        new PrimEffect(new EffectRefWrite(loc('idx', 3), addI(loc('k', 7), litI(1)))),
                        new EffectPure(v('Data.Unit', 'unit'))))))),
            ]),
            new PrimEffect(new EffectRefRead(loc('acc', 4))))))),
  ])));

const runSliceWhileCallerTy = new Func([arrIntTy, arrNumTy, Int.value, Int.value], NumTy.value);
const runSliceWhileCaller = typed(runSliceWhileCallerTy, new Abs([p('bytes', 0), p('nums', 1), p('n', 2), p('reps', 3)],
  app(v('Control.Monad.ST.Internal', 'run'), [
    new EffectDefer(
      new EffectBind(new Just('tot'), 4, new PrimEffect(new EffectRefNew(litN(0.0))),
        new EffectBind(Nothing.value, 5,
          app(v('Control.Monad.ST.Internal', 'for'), [
            litI(0), loc('reps', 3),
            new Abs([p('r', 6)], new EffectDefer(
              new EffectBind(new Just('t'), 7, new PrimEffect(new EffectRefRead(loc('tot', 4))),
                new EffectBind(Nothing.value, 8,
                  new PrimEffect(new EffectRefWrite(loc('tot', 4),
                    addN(loc('t', 7), app(v(M, 'sumBytesWhile'), [loc('bytes', 0), loc('nums', 1), loc('n', 2)])))),
                  new EffectPure(v('Data.Unit', 'unit')))))),
          ]),
          new PrimEffect(new EffectRefRead(loc('tot', 4)))))),
  ])));

const arities = mapFromFoldable(ordString)(foldableArray)([
  new Tuple('Control_Monad_ST_Internal_run', new Func([stTy(Any.value)], Any.value)),
  new Tuple('Control_Monad_ST_Internal_for', new Func([Int.value, Int.value, new Func([Int.value], stTy(Unit.value))], stTy(Unit.value))),
  new Tuple('Control_Monad_ST_Internal_while', new Func([stTy(BoolTy.value), stTy(Unit.value)], stTy(Unit.value))),
  new Tuple('Data_Array_ST_new', stTy(stArrTy(Any.value))),
  new Tuple('Data_Array_ST_pushImpl', new Func([Any.value, stArrTy(Any.value)], stTy(Int.value))),
  new Tuple('Data_Array_ST_unsafeFreezeImpl', new Func([stArrTy(Any.value)], stTy(new ArrayTy(Any.value)))),
  new Tuple('Data_Array_unsafeIndexImpl', new Func([new ArrayTy(Any.value), Int.value], Any.value)),
  new Tuple('Data_Show_showIntImpl', new Func([Int.value], StrTy.value)),
  new Tuple('Data_Show_showNumberImpl', new Func([NumTy.value], StrTy.value)),
  new Tuple('Data_String_CodePoints_fromCodePointArray', new Func([arrIntTy], StrTy.value)),
  new Tuple('Data_String_Common_joinWith', new Func([StrTy.value, arrStrTy], StrTy.value)),
  new Tuple('Data_Int_toNumber', new Func([Int.value], NumTy.value)),
  new Tuple('Data_Tuple_Tuple', new Func([Any.value, Any.value], tupTy(Any.value, Any.value))),
  new Tuple(`${M}_DNull`, docTy),
  new Tuple(`${M}_DBool`, new Func([BoolTy.value], docTy)),
  new Tuple(`${M}_DInt`, new Func([Int.value], docTy)),
  new Tuple(`${M}_DNum`, new Func([NumTy.value], docTy)),
  new Tuple(`${M}_DStr`, new Func([StrTy.value], docTy)),
  new Tuple(`${M}_DRec`, new Func([recTy], docTy)),
  new Tuple(`${M}_DArr`, new Func([new ArrayTy(docTy)], docTy)),
  new Tuple(`${M}_DPair`, new Func([new ArrayTy(tupTy(StrTy.value, docTy))], docTy)),
  new Tuple(`${M}_emitDoc`, emitDocTy),
  new Tuple(`${M}_serializeDoc`, serializeDocTy),
  new Tuple(`${M}_emitAndCapture`, emitAndCaptureTy),
  new Tuple(`${M}_runEscapeFallback`, runEscapeFallbackTy),
  new Tuple(`${M}_pushLiteralEdges`, pushLiteralEdgesTy),
  new Tuple(`${M}_buildCpFromArr`, buildCpFromArrTy),
  new Tuple(`${M}_scanByteStep`, scanByteStepTy),
  new Tuple(`${M}_sumBytesWhile`, sumBytesWhileTy),
  new Tuple(`${M}_runSliceWhileCaller`, runSliceWhileCallerTy),
]);

function generate(threaded) {
  const exportsList = [
    'emitDoc', 'serializeDoc', 'emitAndCapture', 'runEscapeFallback',
    'pushLiteralEdges', 'buildCpFromArr', 'scanByteStep', 'sumBytesWhile', 'runSliceWhileCaller',
  ];
  const coreFnMod = {
    name: M,
    imports: [],
    exports: exportsList,
    reExports: emptyMap,
    decls: [],
    foreign: [],
    dataDecls: [{
      name: 'Doc',
      vars: [],
      constructors: [
        { name: 'DNull', fields: [] },
        { name: 'DBool', fields: [BoolTy.value] },
        { name: 'DInt', fields: [Int.value] },
        { name: 'DNum', fields: [NumTy.value] },
        { name: 'DStr', fields: [StrTy.value] },
        { name: 'DRec', fields: [recTy] },
        { name: 'DArr', fields: [new ArrayTy(docTy)] },
        { name: 'DPair', fields: [new ArrayTy(tupTy(StrTy.value, docTy))] },
      ],
    }],
    classDecls: [],
    comments: [],
  };
  const backendMod = {
    name: M,
    imports: emptySet,
    exports: setFromFoldable(foldableArray)(ordString)(exportsList),
    dataTypes: emptyMap,
    foreign: emptySet,
    bindings: [
      { recursive: true, bindings: [new Tuple('emitDoc', emitDoc)] },
      { recursive: false, bindings: [new Tuple('serializeDoc', serializeDoc)] },
      { recursive: false, bindings: [new Tuple('emitAndCapture', emitAndCapture)] },
      { recursive: false, bindings: [new Tuple('runEscapeFallback', runEscapeFallback)] },
      { recursive: false, bindings: [new Tuple('pushLiteralEdges', pushLiteralEdges)] },
      { recursive: false, bindings: [new Tuple('buildCpFromArr', buildCpFromArr)] },
      { recursive: false, bindings: [new Tuple('scanByteStep', scanByteStep)] },
      { recursive: false, bindings: [new Tuple('sumBytesWhile', sumBytesWhile)] },
      { recursive: false, bindings: [new Tuple('runSliceWhileCaller', runSliceWhileCaller)] },
    ],
  };
  const cfg = {
    threaded,
    moduleValues: emptySet,
    moduleExports: setFromFoldable(foldableArray)(ordString)(exportsList),
    fieldRenames: emptyMap,
    knownRecordShapes: setFromFoldable(foldableArray)(ordString)(['index,value', 'flag,score,tag']),
    jsonSchemas: false,
    jsonLayouts: false,
    jsonArrays: false,
    uncurriedFns: emptySet,
    externalStrBorrowFns: emptyMap,
  };
  const emptyCross = {
    externalPureFns: emptyMap,
    externalGpuMods: emptyMap,
    externalStringInto: emptyMap,
    externalStrBuilderWorkers: emptyMap, externalValBorrow: emptyMap,
    explainRouting: false,
  };
  const rawMain = codegenModuleWithCrossRouting(emptyCross)(false)(false)(false)(emptySet)(emptyMap)(emptyMap)(emptyMap)(cfg)(emptySet)(arities)(emptyMap)(coreFnMod)(backendMod);
  const preludeRaw = codegenPreludeWithRenamesAndLayouts(emptyMap)(emptyMap)(['index,value', 'flag,score,tag']);
  const stFfiRaw = stArrayFfiCoreSource + stArrayFfiOpsSource;
  if (!threaded) {
    return { prelude: preludeRaw, stFfi: stFfiRaw, modMain: rawMain };
  }
  return {
    prelude: threadedPrelude(preludeRaw),
    stFfi: threadedRust(stFfiRaw),
    modMain: threadedRust(rawMain),
  };
}

test('structural assertions for borrowed &Adt/&Value __sb, borrowed Array refs, short ASCII push, 256B PurustCpBuilder, and ST.while __sl', () => {
  const { prelude, modMain } = generate(false);
  // Prelude checks: array_get_ref, as_class_ref, unwrap_class_ref, purust_push_short_ascii, 256B PurustCpBuilder, inline FastClass/ClassShared clone
  assert.match(prelude, /pub fn array_get_ref\(/);
  assert.match(prelude, /pub fn as_class_ref<T: 'static>\(/);
  assert.match(prelude, /pub fn unwrap_class_ref<T: 'static>\(/);
  assert.match(prelude, /pub fn purust_push_short_ascii<const N: usize>\(/);
  assert.match(prelude, /stack: std::mem::MaybeUninit<\[u8; 256\]>/);
  assert.match(prelude, /Value::FastClass\(v\) => Value::FastClass\(/);
  assert.match(prelude, /Value::ClassShared\(v\) => Value::ClassShared\(/);

  // Borrowed `&Adt` + `&Value` on `__sb` worker (`emitDoc__sb<'__fa>`)
  assert.match(modMain, /fn BorrowSbSliceSuite_emitDoc__sb<'__fa>\(__purust_sb_\w+: &mut String, \w+: &crate::UnknownType, mut \w+: &'__fa crate::Doc, mut \w+: i64\)/);
  const sbStart = modMain.indexOf('fn BorrowSbSliceSuite_emitDoc__sb<');
  const sbEnd = modMain.indexOf('\npub fn BorrowSbSliceSuite_emitDoc', sbStart);
  const sbBody = modMain.slice(sbStart, sbEnd);
  assert.match(sbBody, /array_get_ref\(/);
  assert.match(sbBody, /unwrap_class_ref::<crate::Doc>\(\)/);
  assert.match(sbBody, /unwrap_class_ref::<Purs_Data_Tuple::Tuple>\(\)/);
  assert.match(sbBody, /boxed_array_slice_now\(\)/);
  assert.match(sbBody, /get_unchecked\(/);
  assert.doesNotMatch(sbBody, /into_class_shared::</, 'emitDoc__sb must borrow elements without cloning Rc');
  assert.match(sbBody, /\.push\('\['\)/);
  assert.match(sbBody, /\.push\(','\)/);
  assert.match(sbBody, /\.push\('\]'\)/);
  assert.match(sbBody, /purust_push_short_ascii\([^,]+, b"null"\)/);
  assert.match(sbBody, /purust_push_short_ascii\([^,]+, b"true"\)/);
  assert.match(sbBody, /purust_push_short_ascii\([^,]+, b"false"\)/);
  assert.doesNotMatch(sbBody, /with_build_cap/, 'let-push inside emitDoc__sb must stream directly without temp PursString');

  // Escape fallback: `emitAndCapture__sb` takes owned `Rc<Doc>`, NOT `&'__fa Doc`
  assert.match(modMain, /fn BorrowSbSliceSuite_emitAndCapture__sb\(__purust_sb_\w+: &mut String, \w+: &crate::UnknownType, mut \w+: std::rc::Rc<crate::Doc>\)/);

  // ST.run / ST.while `__sl` slice forwarding across `Array Int` + `Array Number`
  assert.match(modMain, /fn BorrowSbSliceSuite_sumBytesWhile__sl<PurustSl0: purust_core::PurustIntSlice>\(/);
  assert.match(modMain, /BorrowSbSliceSuite_scanByteStep__sl\(/);
  assert.match(modMain, /BorrowSbSliceSuite_sumBytesWhile__sl\(/);
});

const perceusDir = fileURLToPath(new URL('../../runtime/perceus_ptr', import.meta.url));

function buildAndRun(threaded) {
  const { prelude, stFfi, modMain } = generate(threaded);
  const rc = threaded ? 'std::sync::Arc' : 'std::rc::Rc';
  const dir = mkdtempSync(join(tmpdir(), `purust-borrow-sb-sl-${threaded ? 'arc' : 'rc'}-`));
  try {
    writeFileSync(join(dir, 'src_prelude.rs'), prelude + '\npub use crate::purust_impl_arena_adt;\n');
    const mainRs = `#![allow(unused_variables, unused_mut, unused_parens, dead_code, non_snake_case, unused_imports, unreachable_code, clippy::all)]
extern crate perceus_ptr;

#[path = "src_prelude.rs"]
pub mod purust_core;
pub use purust_core::*;

mod Purs_Data_Unit {
    pub fn Data_Unit_unit() -> crate::UnknownType { crate::Value::Unit }
}

mod Purs_Data_Tuple {
    #[derive(Clone)]
    pub enum Tuple {
        Tuple(crate::UnknownType, crate::UnknownType),
    }
}

mod Purs_Data_Int {
    #[inline(always)]
    pub fn Data_Int_toNumber(x: i64) -> f64 { x as f64 }
}

mod Purs_Data_Show {
    use crate::purust_core;
    pub fn Data_Show_showIntImpl(n: i64) -> purust_core::PursString { purust_core::purust_show_int_purs_string(n) }
    pub fn Data_Show_showNumberImpl(n: f64) -> purust_core::PursString { purust_core::purust_show_number_purs_string(n) }
}

mod Purs_Data_String_Common {
    use crate::purust_core;
    pub fn Data_String_Common_joinWith(sep: purust_core::PursString, xs: crate::UnknownType) -> purust_core::PursString {
        purust_core::purust_str_join_with(&sep, &xs)
    }
}

mod Purs_Data_String_CodePoints {
    use crate::purust_core;
    pub fn Data_String_CodePoints_fromCodePointArray(arr: crate::UnknownType) -> purust_core::PursString {
        purust_core::purust_from_code_point_array(&arr)
    }
}

mod Purs_Data_Array_ST {
    use crate::purust_core;
    use crate::purust_core::*;
    ${stFfi}
}

mod Purs_Control_Monad_ST_Internal {
    use crate::purust_core;
    pub fn Control_Monad_ST_Internal_new_now(v: crate::UnknownType) -> crate::UnknownType {
        crate::Value::ClassShared(${rc}::new(std::sync::Mutex::new(v)))
    }
    pub fn Control_Monad_ST_Internal_read_now(r: crate::UnknownType) -> crate::UnknownType {
        r.unwrap_class::<std::sync::Mutex<crate::UnknownType>>().lock().unwrap().clone()
    }
    pub fn Control_Monad_ST_Internal_read_ref_now(r: &crate::UnknownType) -> crate::UnknownType {
        r.unwrap_class::<std::sync::Mutex<crate::UnknownType>>().lock().unwrap().clone()
    }
    pub fn Control_Monad_ST_Internal_read_int_ref_now(r: &crate::UnknownType) -> i64 {
        r.unwrap_class::<std::sync::Mutex<crate::UnknownType>>().lock().unwrap().unwrap_int()
    }
    pub fn Control_Monad_ST_Internal_write_now(v: crate::UnknownType, r: crate::UnknownType) -> crate::UnknownType {
        *r.unwrap_class::<std::sync::Mutex<crate::UnknownType>>().lock().unwrap() = v.clone();
        v
    }
    pub fn Control_Monad_ST_Internal_write_ref_now(v: crate::UnknownType, r: &crate::UnknownType) -> crate::UnknownType {
        *r.unwrap_class::<std::sync::Mutex<crate::UnknownType>>().lock().unwrap() = v.clone();
        v
    }
    pub fn Control_Monad_ST_Internal_write_int_ref_unit(v: i64, r: &crate::UnknownType) {
        *r.unwrap_class::<std::sync::Mutex<crate::UnknownType>>().lock().unwrap() = crate::mk_int(v);
    }
}

mod Purs_BorrowSbSliceSuite {
    use crate::purust_core;
    use crate::purust_core::*;
    use super::Purs_Control_Monad_ST_Internal;
    use super::Purs_Data_Array_ST;
    use super::Purs_Data_Int::*;
    use super::Purs_Data_Show;
    use super::Purs_Data_String_CodePoints;
    use super::Purs_Data_String_Common;
    use super::Purs_Data_Tuple;
    use super::Purs_Data_Unit::*;
    ${modMain}
}

use Purs_BorrowSbSliceSuite::Doc;

fn mk_doc(d: Doc) -> ${rc}<Doc> { ${rc}::new(d) }
fn box_doc(d: Doc) -> crate::UnknownType { crate::Value::box_shared(mk_doc(d)) }
fn box_pair(k: &str, d: Doc) -> crate::UnknownType {
    crate::Value::box_shared(${rc}::new(Purs_Data_Tuple::Tuple::Tuple(
        crate::Value::SharedString(purust_core::PursString::from_str_slice(k)),
        box_doc(d),
    )))
}

fn check_ryu(n: f64, expected: &str) {
    let mut buf = [0u8; 32];
    let len = purust_core::purust_show_number_buf(&mut buf, n);
    assert_eq!(std::str::from_utf8(&buf[..len]).unwrap(), expected, "buf mismatch for {:?} ({:#x})", n, n.to_bits());
    let mut out = String::from("x=");
    purust_core::purust_show_number_into(&mut out, n);
    assert_eq!(out, format!("x={}", expected), "into mismatch for {:?}", n);
}

fn main() {
    // 1. Multi-type recursive Doc serialization via borrowed &Doc + &Value __sb + array_get_ref + boxed_array_slice_now
    let rec = purust_core::Record_flag_score_tag::into_value(purust_core::Record_flag_score_tag {
        flag: Some(mk_bool(true)),
        score: Some(mk_number(12.5)),
        tag: Some(crate::Value::SharedString(purust_core::PursString::from_str_slice("ok"))),
    });
    let tree = mk_doc(Doc::DPair(mk_array(vec![
        box_pair("empty_arr", Doc::DArr(mk_array(vec![]).into_boxed_array_opt())),
        box_pair("pair", Doc::DArr(mk_array(vec![box_doc(Doc::DNum(-65.613616999999977)), box_doc(Doc::DNum(43.420273000000009))]).into_boxed_array_opt())),
        box_pair("many", Doc::DArr(mk_array(vec![
            box_doc(Doc::DNull),
            box_doc(Doc::DBool(true)),
            box_doc(Doc::DBool(false)),
            box_doc(Doc::DInt(-42)),
            box_doc(Doc::DStr(purust_core::PursString::from_str_slice("hi"))),
            box_doc(Doc::DRec(rec)),
            box_doc(Doc::DPair(mk_array(vec![]).into_boxed_array_opt())),
        ]).into_boxed_array_opt())),
    ]).into_boxed_array_opt()));
    let serialized = Purs_BorrowSbSliceSuite::BorrowSbSliceSuite_serializeDoc(tree.clone());
    assert_eq!(
        serialized.as_str(),
        "{\\"empty_arr\\":[],\\"pair\\":[-65.61361699999998,43.42027300000001],\\"many\\":[null,true,false,-42,\\"hi\\",<ok:12.5:T>,{}]}"
    );
    // Deep nesting triggers borrowed &Value STRef flag write
    let mut deep = Doc::DInt(7);
    for _ in 0..10 {
        deep = Doc::DArr(mk_array(vec![box_doc(deep)]).into_boxed_array_opt());
    }
    let deep_out = Purs_BorrowSbSliceSuite::BorrowSbSliceSuite_serializeDoc(mk_doc(deep));
    assert!(deep_out.as_str().ends_with("!DEEP"), "expected !DEEP suffix, got {}", deep_out.as_str());

    // 2. Escape fallback (both STRef capture and escaping array element)
    let esc_out = Purs_BorrowSbSliceSuite::BorrowSbSliceSuite_runEscapeFallback(mk_array(vec![box_doc(Doc::DInt(99))]));
    assert_eq!(esc_out.as_str(), "OK99");

    // 3. Direct runtime checks: array_get_ref, as_class_ref, unwrap_class_ref, inline FastClass/ClassShared clone
    let boxed_int_doc = box_doc(Doc::DInt(123));
    let boxed_clone = boxed_int_doc.clone();
    assert!(matches!(boxed_clone.as_class_ref::<Doc>(), Some(Doc::DInt(123))));
    assert!(boxed_clone.as_class_ref::<i64>().is_none());
    let shared_doc = crate::Value::ClassShared(mk_doc(Doc::DBool(true)));
    let shared_clone = shared_doc.clone();
    assert!(matches!(shared_clone.as_class_ref::<Doc>(), Some(Doc::DBool(true))));
    let arr_val = mk_array(vec![boxed_int_doc, shared_doc]);
    assert!(matches!(arr_val.array_get_ref(0).and_then(|v| v.as_class_ref::<Doc>()), Some(Doc::DInt(123))));
    assert!(matches!(arr_val.array_get_ref(1).and_then(|v| v.as_class_ref::<Doc>()), Some(Doc::DBool(true))));
    assert!(arr_val.array_get_ref(2).is_none());
    assert!(mk_byte_array(vec![1, 2, 3]).array_get_ref(0).is_none());
    assert!(mk_int(7).as_class_ref::<Doc>().is_none());

    // 4. Short ASCII literal pushes (1B, 2..=8B escapes/control bytes, >8B, non-ASCII, unpaired surrogate)
    let edges = Purs_BorrowSbSliceSuite::BorrowSbSliceSuite_pushLiteralEdges(purust_core::PursString::from_str_slice("MID"));
    let expected_edges = format!("\\"\\\\\\n\\t\\r\\0\\x01\\"\\\\0123456789MIDé{}{}", purust_core::purust_char_from_code_unit(0xD800), purust_core::purust_string_from_utf8("🚀"));
    assert_eq!(edges.as_str(), expected_edges.as_str());

    // 5. PurustCpBuilder 256B stack buffer, exact 256B boundary, >256B heap inline ASCII, and mixed Unicode
    for len in [0usize, 15, 64, 140, 255, 256, 257, 400, 600] {
        let bytes: Vec<u8> = (0..len).map(|i| b'a' + (i % 26) as u8).collect();
        let out = Purs_BorrowSbSliceSuite::BorrowSbSliceSuite_buildCpFromArr(mk_byte_array(bytes.clone()), len as i64);
        assert_eq!(out.as_str().as_bytes(), bytes.as_slice(), "PurustCpBuilder ASCII len={}", len);
    }
    let mut mixed_cps: Vec<i32> = (0..260).map(|i| (b'A' + (i % 26) as u8) as i32).collect();
    mixed_cps.extend_from_slice(&[0xE9, 0x4E2D, 0x1F680, 0xD800, 0xDFFF, 0x7A]);
    let mixed_arr = mk_int32_array(mixed_cps);
    let mixed_out = Purs_BorrowSbSliceSuite::BorrowSbSliceSuite_buildCpFromArr(mixed_arr.clone(), 266);
    assert_eq!(mixed_out.as_str(), purust_core::purust_from_code_point_array(&mixed_arr).as_str());

    // 6. ST.run / ST.while __sl slice forwarding across ByteArray, Int32Array, IntArray, BoxedArray + IEEE-754 Numbers
    let nums_u = mk_number_array(vec![0.5, -0.0, 2.25, 4.0]);
    let nums_b = mk_array(vec![mk_number(0.5), mk_number(-0.0), mk_number(2.25), mk_number(4.0)]);
    let exp_sum = 3.0 * ((10.0 + 0.5) + (20.0 + 0.0) + (30.0 + 2.25) + (40.0 + 4.0));
    assert_eq!(Purs_BorrowSbSliceSuite::BorrowSbSliceSuite_runSliceWhileCaller(mk_byte_array(vec![10, 20, 30, 40]), nums_u.clone(), 4, 3), exp_sum);
    assert_eq!(Purs_BorrowSbSliceSuite::BorrowSbSliceSuite_runSliceWhileCaller(mk_int32_array(vec![10, 20, 30, 40]), nums_u.clone(), 4, 3), exp_sum);
    assert_eq!(Purs_BorrowSbSliceSuite::BorrowSbSliceSuite_runSliceWhileCaller(mk_int_array(vec![10, 20, 30, 40]), nums_u.clone(), 4, 3), exp_sum);
    assert_eq!(Purs_BorrowSbSliceSuite::BorrowSbSliceSuite_runSliceWhileCaller(mk_array(vec![mk_int(10), mk_int(20), mk_int(30), mk_int(40)]), nums_b, 4, 3), exp_sum);
    let nan_res = Purs_BorrowSbSliceSuite::BorrowSbSliceSuite_sumBytesWhile(mk_byte_array(vec![1]), mk_number_array(vec![f64::NAN]), 1);
    assert!(nan_res.is_nan());
    let inf_res = Purs_BorrowSbSliceSuite::BorrowSbSliceSuite_sumBytesWhile(mk_byte_array(vec![1]), mk_number_array(vec![f64::INFINITY]), 1);
    assert!(inf_res.is_infinite() && inf_res.is_sign_positive());

    // 7. Ryu IEEE-754 parity including 15-17 digit coordinates, direct-to-dst path, div100, subnormals, rounding
    let ryu_cases: &[(f64, &str)] = &[
        (0.0, "0.0"),
        (-0.0, "0.0"),
        (f64::NAN, "NaN"),
        (f64::INFINITY, "Infinity"),
        (f64::NEG_INFINITY, "-Infinity"),
        (10.0, "10.0"),
        (100.0, "100.0"),
        (1.25, "1.25"),
        (0.000125, "0.000125"),
        (-65.613616999999977, "-65.61361699999998"),
        (43.420273000000009, "43.42027300000001"),
        (-65.61361699999996, "-65.61361699999996"),
        (43.420273000000016, "43.420273000000016"),
        (0.12345678901234568, "0.12345678901234568"),
        (123456789.12345679, "123456789.12345679"),
        (1e20, "100000000000000000000.0"),
        (1e21, "1e+21"),
        (1e-6, "0.000001"),
        (1e-7, "1e-7"),
        (5e-324, "5e-324"),
        (1.7976931348623157e308, "1.7976931348623157e+308"),
    ];
    for &(n, exp) in ryu_cases {
        check_ryu(n, exp);
    }
    // Cross-check 200 non-integer floats spanning 1..17 digits against Rust stdlib Display
    let mut state: u64 = 0x9e3779b97f4a7c15;
    for k in 0..200u64 {
        state = state.wrapping_mul(6364136223846793005).wrapping_add(1442695040888963407);
        let mag = ((state >> 11) as f64) / ((1u64 << 53) as f64);
        let scale = if k % 4 == 0 { 100.0 } else if k % 4 == 1 { 1e6 } else if k % 4 == 2 { 1e-4 } else { 1.0 };
        let val = if k % 2 == 0 { -(mag * scale + 0.1234567) } else { mag * scale + 0.1234567 };
        if val.fract() != 0.0 && val.abs() >= 1e-6 && val.abs() < 1e20 {
            check_ryu(val, &val.to_string());
        }
    }

    println!("BORROW_SB_SL_ALL_OK_${threaded ? 'ARC' : 'RC'}");
}
`;
    writeFileSync(join(dir, 'src_main.rs'), mainRs);
    writeFileSync(join(dir, 'Cargo.toml'), `[package]
name = "borrow_sb_sl_test"
version = "0.1.0"
edition = "2021"

[[bin]]
name = "borrow_sb_sl_test"
path = "src_main.rs"

[dependencies]
perceus_ptr = { path = "${perceusDir}"${threaded ? ', features = ["threaded"]' : ''} }
`);
    const env = { ...process.env, CARGO_BUILD_JOBS: '2' };
    const build = spawnSync('cargo', ['build', '--release', '--manifest-path', join(dir, 'Cargo.toml')], {
      encoding: 'utf8',
      env,
    });
    assert.equal(build.status, 0, `cargo build (${threaded ? 'Arc' : 'Rc'}) failed:\n${build.stderr}\n${build.stdout}`);
    const runRes = spawnSync(join(dir, 'target', 'release', 'borrow_sb_sl_test'), [], { encoding: 'utf8' });
    assert.equal(runRes.status, 0, `binary (${threaded ? 'Arc' : 'Rc'}) failed:\n${runRes.stderr}\n${runRes.stdout}`);
    assert.match(runRes.stdout, new RegExp(`BORROW_SB_SL_ALL_OK_${threaded ? 'ARC' : 'RC'}`));
  } finally {
    rmSync(dir, { recursive: true, force: true });
  }
}

test('borrowed &Adt/&Value __sb, array_get_ref, short ASCII push, 256B PurustCpBuilder, ST.while __sl pass in Rc mode', () => {
  buildAndRun(false);
});

test('borrowed &Adt/&Value __sb, array_get_ref, short ASCII push, 256B PurustCpBuilder, ST.while __sl pass in Arc (--threaded) mode', () => {
  buildAndRun(true);
});
