// Regression tests for general optimization passes:
// 1. Zero-clone read-only methods on borrowed &Value params and closed-record array fields
// 2. ST.while invariant array slice hoisting (up to 3 arrays, cond + body) and LetRec _view32 2nd-array hoisting
// 3. Cross-module STWorkerSpec propagation (ModA -> ModB __st specialization)
// 4. Loop-hoisted STArray lock on ST.while with pairwise & nested-lock aliasing safety and OOB/negative panic semantics
// 5. Fast unboxed scalar STRef / Effect.Ref helpers & zero-clone closed-record ref/STArray borrows
import assert from 'node:assert/strict';
import test from 'node:test';
import { mkdtempSync, rmSync, writeFileSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { spawnSync } from 'node:child_process';
import { fileURLToPath } from 'node:url';
import {
  codegenModuleWithFullCross,
  codegenPreludeWithRenamesAndLayouts,
} from '../../output/Purust.CodeGen/index.js';
import { emptyCrossModuleRouting } from '../../output/Purust.CodeGen.Array.RoutingTypes/index.js';
import { computeModuleExportedSTWorkers } from '../../output/Purust.CodeGen.Array.STWorkerCross/index.js';
import { computeModuleDirectEffFns } from '../../output/Purust.CodeGen.Loop.Ownership/index.js';
import { threadedPrelude, threadedRust } from '../../output/Purust.Threading/index.js';
import { empty as emptyMap, fromFoldable as mapFromFoldable } from '../../output/Data.Map/index.js';
import { empty as emptySet, fromFoldable as setFromFoldable } from '../../output/Data.Set/index.js';
import { foldableArray } from '../../output/Data.Foldable/index.js';
import { ordString } from '../../output/Data.Ord/index.js';
import { Just, Nothing } from '../../output/Data.Maybe/index.js';
import { Tuple } from '../../output/Data.Tuple/index.js';
import {
  ADT, Any, Array as ArrayTy, Boolean as BoolTy, Char as CharTy, Func, Int,
  LitBoolean, LitChar, LitInt, LitNumber, LitString, Number as NumTy, Qualified,
  Record as RecordTy, Row, String as StrTy, TypeVar, Unit,
} from '../../output/PureScript.Backend.Optimizer.CoreFn/index.js';
import {
  Abs, Accessor, App, Branch, EffectBind, EffectDefer, EffectPure,
  EffectRefNew, EffectRefRead, EffectRefWrite, GetProp, Let, LetRec, Lit, Local,
  Op1, Op2, OpAdd, OpArrayIndex, OpArrayLength, OpBooleanNot, OpEq, OpIntNum,
  OpIntOrd, OpLt, OpNumberNum, Pair, PrimEffect, PrimOp, PrimUndefined, Typed,
  UncurriedApp, UncurriedEffectApp, Var,
} from '../../output/PureScript.Backend.Optimizer.Syntax/index.js';

const MA = 'CrossStModA';
const MB = 'OptPassesModB';

const q = (m, n) => new Qualified(new Just(m), n);
const v = (m, n) => new Var(q(m, n));
const loc = (n, l) => new Local(new Just(n), l);
const p = (n, l) => new Tuple(new Just(n), l);
const litI = (n) => new Lit(new LitInt(n));
const litN = (n) => new Lit(new LitNumber(n));
const litB = (b) => new Lit(new LitBoolean(b));
const litC = (c) => new Lit(new LitChar(c));
const litS = (s) => new Lit(new LitString(s));
const app = (fn, args) => new App(fn, args);
const uapp = (fn, args) => new UncurriedApp(fn, args);
const ueapp = (fn, args) => new UncurriedEffectApp(fn, args);
const typed = (ty, e) => new Typed(ty, e);
const effBind = (n, l, val, cont) => new EffectBind(new Just(n), l, val, cont);
const effPure = (e) => new EffectPure(e);
const effDefer = (e) => new EffectDefer(e);
const refNew = (e) => new PrimEffect(new EffectRefNew(e));
const refRead = (r) => new PrimEffect(new EffectRefRead(r));
const refWrite = (r, val) => new PrimEffect(new EffectRefWrite(r, val));
const getProp = (e, k) => new Accessor(e, new GetProp(k));
const arrIdx = (a, i) => new PrimOp(new Op2(OpArrayIndex.value, a, i));
const arrLen = (a) => new PrimOp(new Op1(OpArrayLength.value, a));
const unsafeIdx = (a, i) => uapp(v('Data.Array', 'unsafeIndexImpl'), [a, i]);
const addI = (a, b) => new PrimOp(new Op2(new OpIntNum(OpAdd.value), a, b));
const addN = (a, b) => new PrimOp(new Op2(new OpNumberNum(OpAdd.value), a, b));
const ltI = (a, b) => new PrimOp(new Op2(new OpIntOrd(OpLt.value), a, b));
const eqI = (a, b) => new PrimOp(new Op2(new OpIntOrd(OpEq.value), a, b));

const stTy = (a) => new ADT('Control.Monad.ST.Internal.ST', ['Control', 'Monad', 'ST', 'Internal', 'ST'], [new TypeVar('h'), a]);
const stRefTy = (a) => new ADT('Control.Monad.ST.Internal.STRef', ['Control', 'Monad', 'ST', 'Internal', 'STRef'], [new TypeVar('h'), a]);
const stArrTy = (a) => new ADT('Data.Array.ST.STArray', ['Data', 'Array', 'ST', 'STArray'], [new TypeVar('h'), a]);
const effTy = (a) => new ADT('Effect.Effect', ['Effect', 'Effect'], [a]);
const refTy = (a) => new ADT('Effect.Ref.Ref', ['Effect', 'Ref', 'Ref'], [a]);

const stWhile = (cond, body) => app(v('Control.Monad.ST.Internal', 'while'), [effDefer(cond), effDefer(body)]);
const stPush = (val, arr) => ueapp(v('Data.Array.ST', 'pushImpl'), [val, arr]);
const pPeek = (i, arr) => ueapp(v('Data.Array.ST.Partial', 'peekImpl'), [i, arr]);
const pPoke = (i, val, arr) => ueapp(v('Data.Array.ST.Partial', 'pokeImpl'), [i, val, arr]);
const effRefRead = (r) => app(v('Effect.Ref', 'read'), [r]);
const effRefWrite = (val, r) => app(v('Effect.Ref', 'write'), [val, r]);

const readerRecTy = new RecordTy(new Row([
  new Tuple('bytes', new ArrayTy(Int.value)),
  new Tuple('weights', new ArrayTy(NumTy.value)),
  new Tuple('labels', new ArrayTy(StrTy.value)),
  new Tuple('pos', Int.value),
], Nothing.value));

const stStateRecTy = new RecordTy(new Row([
  new Tuple('posRef', stRefTy(Int.value)),
  new Tuple('numRef', stRefTy(NumTy.value)),
  new Tuple('flagRef', stRefTy(BoolTy.value)),
  new Tuple('chRef', stRefTy(CharTy.value)),
  new Tuple('out', stArrTy(Int.value)),
], Nothing.value));

const effStateRecTy = new RecordTy(new Row([
  new Tuple('iRef', refTy(Int.value)),
  new Tuple('nRef', refTy(NumTy.value)),
], Nothing.value));

// --- Module A: exports pushPair :: Int -> STArray h Int -> ST h Unit ---
const pushPairTy = new Func([Int.value, stArrTy(Int.value)], stTy(Unit.value));
const pushPair = typed(pushPairTy, new Abs([p('x', 0), p('out', 1)], effDefer(
  effBind('_', 2, stPush(loc('x', 0), loc('out', 1)),
  effBind('_', 3, stPush(addI(loc('x', 0), litI(1)), loc('out', 1)),
    effPure(PrimUndefined.value)))
)));

// --- Module B functions ---
// Pure helper called inside ST.while to verify generalized isClosedPureExprSet
const pureDoubleTy = new Func([Int.value], Int.value);
const pureDouble = typed(pureDoubleTy, new Abs([p('x', 0)], addI(loc('x', 0), loc('x', 0))));

// 1. Pass 1: __vborrow + closed-record array reads (Int, Number, String)
const borrowRecReadTy = new Func([new ArrayTy(Int.value), readerRecTy], NumTy.value);
const borrowRecRead = typed(borrowRecReadTy, new Abs([p('arr', 0), p('rec', 1)],
  new Branch([new Pair(ltI(litI(0), arrLen(loc('arr', 0))),
    addN(
      arrIdx(typed(new ArrayTy(NumTy.value), getProp(loc('rec', 1), 'weights')), litI(0)),
      arrIdx(typed(new ArrayTy(NumTy.value), getProp(loc('rec', 1), 'weights')),
        addI(
          arrIdx(loc('arr', 0), litI(0)),
          arrIdx(typed(new ArrayTy(Int.value), getProp(loc('rec', 1), 'bytes')), litI(0)),
        )),
    )
  )], litN(0.0))
));

// 1b. Pass 1: __vborrow reading Int array multiple times via OpArrayIndex and unsafeIndexImpl
const borrowIntSumTy = new Func([new ArrayTy(Int.value), Int.value], Int.value);
const borrowIntSum = typed(borrowIntSumTy, new Abs([p('arr', 0), p('idx', 1)],
  addI(
    arrIdx(loc('arr', 0), loc('idx', 1)),
    unsafeIdx(loc('arr', 0), addI(loc('idx', 1), litI(1))),
  )
));

// Caller so borrowRecRead and borrowIntSum both get __vborrow companions
const callBorrowedHelpersTy = new Func([new ArrayTy(Int.value), readerRecTy, Int.value], NumTy.value);
const callBorrowedHelpers = typed(callBorrowedHelpersTy, new Abs([p('arr', 0), p('rec', 1), p('idx', 2)],
  addN(
    app(v(MB, 'borrowRecRead'), [loc('arr', 0), loc('rec', 1)]),
    new Branch([new Pair(eqI(app(v(MB, 'borrowIntSum'), [loc('arr', 0), loc('idx', 2)]), litI(0)), litN(0.0))], litN(1.0)),
  )
));

// 2a. Pass 2: ST.while hoisting 3 invariant Int arrays across BOTH cond and body
const whileThreeIntArrsTy = new Func([
  new ArrayTy(Int.value), new ArrayTy(Int.value), new ArrayTy(Int.value), Int.value,
], stTy(Int.value));
const whileThreeIntArrs = typed(whileThreeIntArrsTy, new Abs([p('a', 0), p('b', 1), p('c', 2), p('n', 3)], effDefer(
  effBind('iRef', 4, typed(stTy(stRefTy(Int.value)), refNew(litI(0))),
  effBind('accRef', 5, typed(stTy(stRefTy(Int.value)), refNew(litI(0))),
  effBind('_', 6, stWhile(
    effBind('i', 7, typed(stTy(Int.value), refRead(loc('iRef', 4))),
      new Branch([new Pair(ltI(loc('i', 7), loc('n', 3)),
        effPure(ltI(litI(0), arrIdx(loc('c', 2), loc('i', 7))))
      )], effPure(litB(false)))),
    effBind('i', 8, typed(stTy(Int.value), refRead(loc('iRef', 4))),
    effBind('acc', 9, typed(stTy(Int.value), refRead(loc('accRef', 5))),
    effBind('_', 10, refWrite(loc('accRef', 5),
      addI(loc('acc', 9), addI(arrIdx(loc('a', 0), loc('i', 8)), unsafeIdx(loc('b', 1), loc('i', 8))))),
    effBind('_', 11, refWrite(loc('iRef', 4), addI(loc('i', 8), litI(1))),
      effPure(PrimUndefined.value)))))
  ),
    typed(stTy(Int.value), refRead(loc('accRef', 5))))))
)));

// 2b. Pass 2: ST.while hoisting 3 mixed-type invariant arrays (Int, Number, String boxed)
const whileThreeMixedTy = new Func([
  new ArrayTy(Int.value), new ArrayTy(NumTy.value), new ArrayTy(StrTy.value), Int.value,
], stTy(NumTy.value));
const whileThreeMixed = typed(whileThreeMixedTy, new Abs([p('ia', 0), p('na', 1), p('sa', 2), p('n', 3)], effDefer(
  effBind('iRef', 4, typed(stTy(stRefTy(Int.value)), refNew(litI(0))),
  effBind('sumRef', 5, typed(stTy(stRefTy(NumTy.value)), refNew(litN(0.0))),
  effBind('_', 6, stWhile(
    effBind('i', 7, typed(stTy(Int.value), refRead(loc('iRef', 4))),
      effPure(ltI(loc('i', 7), loc('n', 3)))),
    effBind('i', 8, typed(stTy(Int.value), refRead(loc('iRef', 4))),
    effBind('s', 9, typed(stTy(NumTy.value), refRead(loc('sumRef', 5))),
    effBind('_', 10, new Branch([new Pair(eqI(arrIdx(loc('ia', 0), loc('i', 8)), litI(1)),
      new Branch([new Pair(new PrimOp(new Op2(new OpIntOrd(OpEq.value), arrLen(loc('sa', 2)), loc('n', 3))),
        effBind('_', 11, refWrite(loc('sumRef', 5), addN(loc('s', 9), arrIdx(loc('na', 1), loc('i', 8)))),
          effPure(PrimUndefined.value))
      )], effPure(PrimUndefined.value))
    )], effPure(PrimUndefined.value)),
    effBind('_', 12, refWrite(loc('iRef', 4), addI(loc('i', 8), litI(1))),
      effPure(PrimUndefined.value)))))
  ),
    typed(stTy(NumTy.value), refRead(loc('sumRef', 5))))))
)));

// 2c. Pass 2: LetRec _view32 capturing TWO invariant Array Ints (hoists 2nd array inside _view32!)
const letRecTwoIntArrsTy = new Func([new ArrayTy(Int.value), new ArrayTy(Int.value), Int.value], Int.value);
const letRecTwoIntArrs = typed(letRecTwoIntArrsTy, new Abs([p('buf', 0), p('cls', 1), p('n', 2)],
  new LetRec(3, [
    new Tuple('go', typed(new Func([Int.value, Int.value], Int.value),
      new Abs([p('i', 4), p('acc', 5)],
        new Branch([new Pair(ltI(loc('i', 4), loc('n', 2)),
          app(loc('go', 3), [
            addI(loc('i', 4), litI(1)),
            addI(loc('acc', 5), arrIdx(loc('cls', 1), arrIdx(loc('buf', 0), loc('i', 4)))),
          ])
        )], loc('acc', 5))
      )
    )),
  ], app(loc('go', 3), [litI(0), litI(0)]))
));

// 3A. Pass 3A: Cross-module STWorker calling ModA.pushPair inside ST.while
const emitBatchCrossTy = new Func([new ArrayTy(Int.value), Int.value, stArrTy(Int.value)], stTy(Unit.value));
const emitBatchCross = typed(emitBatchCrossTy, new Abs([p('src', 0), p('n', 1), p('out', 2)], effDefer(
  effBind('iRef', 3, typed(stTy(stRefTy(Int.value)), refNew(litI(0))),
  effBind('_', 4, stWhile(
    effBind('i', 5, typed(stTy(Int.value), refRead(loc('iRef', 3))),
      effPure(ltI(loc('i', 5), loc('n', 1)))),
    effBind('i', 6, typed(stTy(Int.value), refRead(loc('iRef', 3))),
    effBind('_', 7, app(v(MA, 'pushPair'), [arrIdx(loc('src', 0), loc('i', 6)), loc('out', 2)]),
    effBind('_', 8, refWrite(loc('iRef', 3), addI(loc('i', 6), litI(1))),
      effPure(PrimUndefined.value))))
  ),
    effPure(PrimUndefined.value)))
)));

// 3B. Pass 3B: ST.while locking TWO STArrays (with STRef + pure helper) and pairwise aliasing guard
const whileTwoSTArrsTy = new Func([stArrTy(Int.value), stArrTy(Int.value), Int.value], stTy(Int.value));
const whileTwoSTArrs = typed(whileTwoSTArrsTy, new Abs([p('a', 0), p('b', 1), p('n', 2)], effDefer(
  effBind('iRef', 3, typed(stTy(stRefTy(Int.value)), refNew(litI(0))),
  effBind('sumRef', 4, typed(stTy(stRefTy(Int.value)), refNew(litI(0))),
  effBind('_', 5, stWhile(
    effBind('i', 6, typed(stTy(Int.value), refRead(loc('iRef', 3))),
      effPure(ltI(loc('i', 6), loc('n', 2)))),
    effBind('i', 7, typed(stTy(Int.value), refRead(loc('iRef', 3))),
    effBind('v', 8, typed(stTy(Int.value), pPeek(loc('i', 7), loc('a', 0))),
    effBind('_', 9, pPoke(loc('i', 7), app(v(MB, 'pureDouble'), [loc('v', 8)]), loc('b', 1)),
    effBind('s', 10, typed(stTy(Int.value), refRead(loc('sumRef', 4))),
    effBind('_', 11, refWrite(loc('sumRef', 4), addI(loc('s', 10), loc('v', 8))),
    effBind('_', 12, refWrite(loc('iRef', 3), addI(loc('i', 7), litI(1))),
      effPure(PrimUndefined.value)))))))
  ),
    typed(stTy(Int.value), refRead(loc('sumRef', 4))))))
)));

// 3B-num: ST.while locking Number STArray (verifies IEEE-754 NaN/-0.0/Inf preservation)
const whileNumSTArrTy = new Func([stArrTy(NumTy.value), Int.value], stTy(Unit.value));
const whileNumSTArr = typed(whileNumSTArrTy, new Abs([p('arr', 0), p('n', 1)], effDefer(
  effBind('iRef', 2, typed(stTy(stRefTy(Int.value)), refNew(litI(0))),
  effBind('_', 3, stWhile(
    effBind('i', 4, typed(stTy(Int.value), refRead(loc('iRef', 2))),
      effPure(ltI(loc('i', 4), loc('n', 1)))),
    effBind('i', 5, typed(stTy(Int.value), refRead(loc('iRef', 2))),
    effBind('v', 6, typed(stTy(NumTy.value), pPeek(loc('i', 5), loc('arr', 0))),
    effBind('_', 7, pPoke(loc('i', 5), loc('v', 6), loc('arr', 0)),
    effBind('_', 8, refWrite(loc('iRef', 2), addI(loc('i', 5), litI(1))),
      effPure(PrimUndefined.value)))))
  ),
    effPure(PrimUndefined.value)))
)));

// 3B-nested: Outer STWorker locks `a`, inner ST.while touches `b` via closed-record field or separate param.
// When called with aliased `a == b`, `hasLockedOuterSTArr` must prevent reentrant double-locking!
const nestedAliasOuterTy = new Func([stArrTy(Int.value), stStateRecTy, Int.value], stTy(Int.value));
const nestedAliasOuter = typed(nestedAliasOuterTy, new Abs([p('a', 0), p('st', 1), p('n', 2)], effDefer(
  effBind('_', 3, pPoke(litI(0), litI(77), loc('a', 0)),
  effBind('_', 4, stWhile(
    effBind('pos', 5, refRead(getProp(loc('st', 1), 'posRef')),
      effPure(ltI(loc('pos', 5), loc('n', 2)))),
    effBind('pos', 6, refRead(getProp(loc('st', 1), 'posRef')),
    effBind('_', 7, stPush(loc('pos', 6), getProp(loc('st', 1), 'out')),
    effBind('_', 8, refWrite(getProp(loc('st', 1), 'posRef'), addI(loc('pos', 6), litI(1))),
      effPure(PrimUndefined.value))))
  ),
    typed(stTy(Int.value), pPeek(litI(0), loc('a', 0)))))
)));

// 3C. Pass 3C: Closed-record scalar STRefs (Int, Number, Boolean, Char) + Let-bound ref field + STArray push
const recordScalarRefsTy = new Func([stStateRecTy, Int.value, NumTy.value, BoolTy.value, CharTy.value], stTy(Int.value));
const recordScalarRefs = typed(recordScalarRefsTy, new Abs([p('st', 0), p('dI', 1), p('dN', 2), p('b', 3), p('ch', 4)], effDefer(
  new Let(new Just('posR'), 20, getProp(loc('st', 0), 'posRef'),
  effBind('pos', 5, refRead(loc('posR', 20)),
  effBind('num', 6, refRead(getProp(loc('st', 0), 'numRef')),
  effBind('flg', 7, refRead(getProp(loc('st', 0), 'flagRef')),
  effBind('curCh', 8, refRead(getProp(loc('st', 0), 'chRef')),
  effBind('_', 9, refWrite(getProp(loc('st', 0), 'posRef'), addI(loc('pos', 5), loc('dI', 1))),
  effBind('_', 10, refWrite(getProp(loc('st', 0), 'numRef'), addN(loc('num', 6), loc('dN', 2))),
  effBind('_', 11, refWrite(getProp(loc('st', 0), 'flagRef'), new PrimOp(new Op1(OpBooleanNot.value, loc('flg', 7)))),
  effBind('_', 12, refWrite(getProp(loc('st', 0), 'chRef'), loc('ch', 4)),
  effBind('_', 13, stPush(addI(loc('pos', 5), loc('dI', 1)), getProp(loc('st', 0), 'out')),
    effPure(new Branch([new Pair(loc('b', 3), addI(loc('pos', 5), loc('dI', 1)))], loc('pos', 5)))))))))))))
)));

// 3C-eff: Closed-record scalar Effect.Ref (Int + Number)
const recordEffectRefsTy = new Func([effStateRecTy, Int.value, NumTy.value], effTy(Int.value));
const recordEffectRefs = typed(recordEffectRefsTy, new Abs([p('st', 0), p('dI', 1), p('dN', 2)], effDefer(
  effBind('i', 3, effRefRead(getProp(loc('st', 0), 'iRef')),
  effBind('n', 4, effRefRead(getProp(loc('st', 0), 'nRef')),
  effBind('_', 5, effRefWrite(addI(loc('i', 3), loc('dI', 1)), getProp(loc('st', 0), 'iRef')),
  effBind('_', 6, effRefWrite(addN(loc('n', 4), loc('dN', 2)), getProp(loc('st', 0), 'nRef')),
    effPure(addI(loc('i', 3), loc('dI', 1)))))))
)));

const arities = mapFromFoldable(ordString)(foldableArray)([
  new Tuple(`${MA}_pushPair`, pushPairTy),
  new Tuple(`${MB}_pureDouble`, pureDoubleTy),
  new Tuple(`${MB}_borrowRecRead`, borrowRecReadTy),
  new Tuple(`${MB}_borrowIntSum`, borrowIntSumTy),
  new Tuple(`${MB}_callBorrowedHelpers`, callBorrowedHelpersTy),
  new Tuple(`${MB}_whileThreeIntArrs`, whileThreeIntArrsTy),
  new Tuple(`${MB}_whileThreeMixed`, whileThreeMixedTy),
  new Tuple(`${MB}_letRecTwoIntArrs`, letRecTwoIntArrsTy),
  new Tuple(`${MB}_emitBatchCross`, emitBatchCrossTy),
  new Tuple(`${MB}_whileTwoSTArrs`, whileTwoSTArrsTy),
  new Tuple(`${MB}_whileNumSTArr`, whileNumSTArrTy),
  new Tuple(`${MB}_nestedAliasOuter`, nestedAliasOuterTy),
  new Tuple(`${MB}_recordScalarRefs`, recordScalarRefsTy),
  new Tuple(`${MB}_recordEffectRefs`, recordEffectRefsTy),
  new Tuple('Control_Monad_ST_Internal_while', new Func([stTy(BoolTy.value), stTy(Unit.value)], stTy(Unit.value))),
  new Tuple('Data_Array_ST_pushImpl', new Func([Any.value, stArrTy(Any.value)], stTy(Int.value))),
  new Tuple('Data_Array_ST_Partial_peekImpl', new Func([Int.value, stArrTy(Any.value)], stTy(Any.value))),
  new Tuple('Data_Array_ST_Partial_pokeImpl', new Func([Int.value, Any.value, stArrTy(Any.value)], stTy(Unit.value))),
  new Tuple('Data_Array_unsafeIndexImpl', new Func([new ArrayTy(Any.value), Int.value], Any.value)),
  new Tuple('Effect_Ref_read', new Func([refTy(new TypeVar('a'))], effTy(new TypeVar('a')))),
  new Tuple('Effect_Ref_write', new Func([new TypeVar('a'), refTy(new TypeVar('a'))], effTy(Unit.value))),
]);

const knownRecordShapes = setFromFoldable(foldableArray)(ordString)([
  'bytes,labels,pos,weights',
  'chRef,flagRef,numRef,out,posRef',
  'iRef,nRef',
]);

const modACoreFn = {
  name: MA,
  path: `${MA}.purs`,
  imports: [],
  exports: ['pushPair'],
  reExports: emptyMap,
  foreign: emptyMap,
  decls: [],
  dataDecls: [],
  classDecls: [],
};
const modABackend = {
  name: MA,
  imports: emptySet,
  exports: setFromFoldable(foldableArray)(ordString)(['pushPair']),
  foreign: emptySet,
  bindings: [{ recursive: false, bindings: [new Tuple('pushPair', pushPair)] }],
  implementations: emptyMap,
  directives: emptyMap,
};

const modBExports = [
  'pureDouble', 'borrowRecRead', 'borrowIntSum', 'callBorrowedHelpers',
  'whileThreeIntArrs', 'whileThreeMixed', 'letRecTwoIntArrs',
  'emitBatchCross', 'whileTwoSTArrs', 'whileNumSTArr',
  'nestedAliasOuter', 'recordScalarRefs', 'recordEffectRefs',
];
const modBCoreFn = {
  name: MB,
  path: `${MB}.purs`,
  imports: [],
  exports: modBExports,
  reExports: emptyMap,
  foreign: emptyMap,
  decls: [],
  dataDecls: [],
  classDecls: [],
};
const modBBackend = {
  name: MB,
  imports: emptySet,
  exports: setFromFoldable(foldableArray)(ordString)(modBExports),
  foreign: emptySet,
  bindings: [
    { recursive: false, bindings: [new Tuple('pureDouble', pureDouble)] },
    { recursive: false, bindings: [new Tuple('borrowRecRead', borrowRecRead)] },
    { recursive: false, bindings: [new Tuple('borrowIntSum', borrowIntSum)] },
    { recursive: false, bindings: [new Tuple('callBorrowedHelpers', callBorrowedHelpers)] },
    { recursive: false, bindings: [new Tuple('whileThreeIntArrs', whileThreeIntArrs)] },
    { recursive: false, bindings: [new Tuple('whileThreeMixed', whileThreeMixed)] },
    { recursive: false, bindings: [new Tuple('letRecTwoIntArrs', letRecTwoIntArrs)] },
    { recursive: false, bindings: [new Tuple('emitBatchCross', emitBatchCross)] },
    { recursive: false, bindings: [new Tuple('whileTwoSTArrs', whileTwoSTArrs)] },
    { recursive: false, bindings: [new Tuple('whileNumSTArr', whileNumSTArr)] },
    { recursive: false, bindings: [new Tuple('nestedAliasOuter', nestedAliasOuter)] },
    { recursive: false, bindings: [new Tuple('recordScalarRefs', recordScalarRefs)] },
    { recursive: false, bindings: [new Tuple('recordEffectRefs', recordEffectRefs)] },
  ],
  implementations: emptyMap,
  directives: emptyMap,
};

const modAEffs = computeModuleDirectEffFns(emptySet)(arities)(emptyMap)(emptyMap)(modACoreFn)(modABackend);
const modAStWorkers = computeModuleExportedSTWorkers(emptySet)(arities)(emptyMap)(emptyMap)(emptyMap)(emptyMap)(emptyMap)(emptyMap)(modAEffs)(modACoreFn)(modABackend);

const mkOpts = (threaded, exportsArr) => ({
  threaded,
  moduleValues: emptySet,
  moduleExports: setFromFoldable(foldableArray)(ordString)(exportsArr),
  fieldRenames: emptyMap,
  knownRecordShapes,
  jsonSchemas: false,
  jsonLayouts: false,
  jsonArrays: false,
  uncurriedFns: emptySet,
  externalStrBorrowFns: emptyMap,
});

const emitModA = (threaded) => codegenModuleWithFullCross(emptyCrossModuleRouting)(false)(false)(false)(true)(emptySet)(emptyMap)(emptyMap)(emptyMap)(emptyMap)(emptyMap)(mkOpts(threaded, ['pushPair']))(emptySet)(arities)(emptyMap)(modACoreFn)(modABackend);
const emitModB = (threaded) => codegenModuleWithFullCross(emptyCrossModuleRouting)(false)(false)(false)(true)(emptySet)(modAEffs)(emptyMap)(emptyMap)(modAStWorkers)(emptyMap)(mkOpts(threaded, modBExports))(emptySet)(arities)(emptyMap)(modBCoreFn)(modBBackend);

const rsA = emitModA(false);
const rsB = emitModB(false);

const extractFn = (src, name) => {
  const idx = src.search(new RegExp(`(?:pub )?fn ${name}\\b`));
  assert.ok(idx >= 0, `expected fn ${name}`);
  const rest = src.slice(idx + 1);
  const next = rest.search(/\n(?:pub )?fn /);
  return next >= 0 ? src.slice(idx, idx + 1 + next) : src.slice(idx);
};

test('structural codegen: Pass 1 zero-clone borrowed reads, Pass 2 3-array ST.while & _view32, Pass 3 cross-mod STWorker, ST.while lock, scalar STRef', () => {
  // Pass 1: zero `(*purs_local_N).clone()).array_get` and zero closed-record `.clone()` for array reads
  assert.doesNotMatch(rsB, /\(\*purs_local_\d+\)\.clone\(\)\)\.array_get/, 'must not clone borrowed &Value before array_get*');
  const intSumVbor = extractFn(rsB, `${MB}_borrowIntSum__vborrow`);
  assert.match(intSumVbor, /\(purs_local_0\)\.array_get_int\(/, '__vborrow must read borrowed &Value directly without clone');
  assert.doesNotMatch(intSumVbor, /\.clone\(\)\)\.array_get/, '__vborrow must never clone borrowed &Value');
  const recReadFn = extractFn(rsB, `${MB}_borrowRecRead`);
  assert.doesNotMatch(recReadFn, /\.weights\.as_ref\(\)\.unwrap\(\)\.clone\(\)/, 'must borrow closed-record weights array directly');
  assert.doesNotMatch(recReadFn, /\.bytes\.as_ref\(\)\.unwrap\(\)\.clone\(\)/, 'must borrow closed-record bytes array directly');

  // Pass 2: 3-array ST.while hoisting (cond + body) & LetRec _view32 2nd-array hoisting
  const extractEffBody = (base) => {
    const rb = `${base}_rb`;
    return rsB.includes(`fn ${rb}`) ? extractFn(rsB, rb) : extractFn(rsB, base);
  };
  const while3Int = extractEffBody(`${MB}_whileThreeIntArrs__eff`);
  assert.match(while3Int, /int32_array_slice_now\(\),.*int32_array_slice_now\(\),.*int32_array_slice_now\(\)/, 'ST.while must hoist all 3 Int arrays together');
  const while3Mixed = extractEffBody(`${MB}_whileThreeMixed__eff`);
  assert.match(while3Mixed, /int32_array_slice_now\(\)/, 'mixed 3-array ST.while hoists Int slice');
  assert.match(while3Mixed, /number_array_slice_now\(\)/, 'mixed 3-array ST.while hoists Number slice');
  const lrTwo = rsB.includes(`fn ${MB}_letRecTwoIntArrs__vborrow`) ? extractFn(rsB, `${MB}_letRecTwoIntArrs__vborrow`) : extractFn(rsB, `${MB}_letRecTwoIntArrs`);
  assert.match(lrTwo, /_view32[\s\S]*int32_array_slice_now\(\)/, '_view32 must hoist 2nd invariant Array Int');

  // Pass 3A: cross-module STWorker propagation ModA -> ModB
  assert.match(rsA, new RegExp(`pub fn ${MA}_pushPair__st`), 'ModA emits pub __st worker');
  const emitBatchSt = extractFn(rsB, `${MB}_emitBatchCross__st`);
  assert.match(emitBatchSt, new RegExp(`Purs_${MA}::${MA}_pushPair__st`), 'ModB __st worker calls ModA __st worker cross-module');

  // Pass 3B: ST.while locks two STArrays with pairwise !std::ptr::eq guard
  assert.match(rsB, new RegExp(`pub fn ${MB}_whileTwoSTArrs__st`), 'whileTwoSTArrs gets STWorker specialization');
  // Nested aliasing safety: when a == st.out, inner ST.while must not double-lock `a`
  const nestedEff = extractEffBody(`${MB}_nestedAliasOuter__eff`);
  assert.doesNotMatch(nestedEff, /purust_st_array\(/, 'must not acquire conflicting STArray lock when another STArray is accessed via record field');

  // Pass 3C: closed-record scalar STRef/Effect.Ref unboxed reads/writes with zero-clone field borrows
  assert.match(nestedEff, /Control_Monad_ST_Internal_read_int_ref_now\(__rr\.posRef\.as_ref\(\)\.unwrap\(\)\)/);
  const recStFn = extractEffBody(`${MB}_recordScalarRefs__eff`);
  assert.match(recStFn, /Control_Monad_ST_Internal_read_int_ref_now\(&?purs_local_20\)/);
  assert.match(recStFn, /Control_Monad_ST_Internal_read_number_ref_now\(__rr\.numRef\.as_ref\(\)\.unwrap\(\)\)/);
  assert.match(recStFn, /Control_Monad_ST_Internal_read_bool_ref_now\(__rr\.flagRef\.as_ref\(\)\.unwrap\(\)\)/);
  assert.match(recStFn, /Control_Monad_ST_Internal_read_char_ref_now\(__rr\.chRef\.as_ref\(\)\.unwrap\(\)\)/);
  assert.match(recStFn, /Control_Monad_ST_Internal_write_int_ref_unit\(__rw_v, __rr\.posRef\.as_ref\(\)\.unwrap\(\)\)/);
  assert.match(recStFn, /Control_Monad_ST_Internal_write_number_ref_unit\(__rw_v, __rr\.numRef\.as_ref\(\)\.unwrap\(\)\)/);
  assert.match(recStFn, /Control_Monad_ST_Internal_write_bool_ref_unit\(__rw_v, __rr\.flagRef\.as_ref\(\)\.unwrap\(\)\)/);
  assert.match(recStFn, /Control_Monad_ST_Internal_write_char_ref_unit\(__rw_v, __rr\.chRef\.as_ref\(\)\.unwrap\(\)\)/);
  assert.match(recStFn, /Data_Array_ST_push(?:_int)?_ref_now\(__ba_0, __rr\.out\.as_ref\(\)\.unwrap\(\)\)/);

  const recEffFn = extractEffBody(`${MB}_recordEffectRefs__eff`);
  assert.match(recEffFn, /Effect_Ref_read_int_ref_now\(__rr\.iRef\.as_ref\(\)\.unwrap\(\)\)/);
  assert.match(recEffFn, /Effect_Ref_read_number_ref_now\(__rr\.nRef\.as_ref\(\)\.unwrap\(\)\)/);
  assert.match(recEffFn, /Effect_Ref_write_int_ref_unit\(__rw_v, __rr\.iRef\.as_ref\(\)\.unwrap\(\)\)/);
  assert.match(recEffFn, /Effect_Ref_write_number_ref_unit\(__rw_v, __rr\.nRef\.as_ref\(\)\.unwrap\(\)\)/);
});

const runHarness = (threaded) => {
  const rawPrelude = codegenPreludeWithRenamesAndLayouts(emptyMap)(emptyMap)([
    'bytes,labels,pos,weights',
    'chRef,flagRef,numRef,out,posRef',
    'iRef,nRef',
  ]);
  const prelude = threaded ? threadedPrelude(rawPrelude) : rawPrelude;
  const codeA = threaded ? threadedRust(emitModA(true)) : emitModA(false);
  const codeB = threaded ? threadedRust(emitModB(true)) : emitModB(false);
  const runtime = fileURLToPath(
    new URL(threaded ? '../../runtime/perceus_ptr/src/threaded.rs' : '../../runtime/perceus_ptr/src/local.rs', import.meta.url)
  );
  const rc = threaded ? 'std::sync::Arc' : 'std::rc::Rc';

  const src = `${prelude}
extern crate self as purust_core;
#[path = ${JSON.stringify(runtime)}] mod perceus_ptr;

mod Purs_Control_Monad_ST_Internal {
    use purust_core::*;
    use crate::perceus_ptr::STCell;
    pub struct PurustSTRef(pub STCell<crate::UnknownType>);
    impl PurustSTRef {
        #[inline(always)]
        pub fn lock(&self) -> crate::perceus_ptr::STCellGuard<'_, crate::UnknownType> { self.0.lock() }
    }
    pub fn Control_Monad_ST_Internal_new_now(v: crate::UnknownType) -> crate::UnknownType {
        crate::Value::Class(${rc}::new(PurustSTRef(STCell::new(v))))
    }
    pub fn Control_Monad_ST_Internal_read_ref_now(r: &crate::UnknownType) -> crate::UnknownType { r.unwrap_class::<PurustSTRef>().lock().clone() }
    pub fn Control_Monad_ST_Internal_write_ref_now(v: crate::UnknownType, r: &crate::UnknownType) -> crate::UnknownType { *r.unwrap_class::<PurustSTRef>().lock() = v.clone(); v }
    pub fn Control_Monad_ST_Internal_read_int_ref_now(r: &crate::UnknownType) -> i64 { match &*r.unwrap_class::<PurustSTRef>().lock() { Value::Int(n) => *n, v => v.unwrap_int() } }
    pub fn Control_Monad_ST_Internal_read_number_ref_now(r: &crate::UnknownType) -> f64 { match &*r.unwrap_class::<PurustSTRef>().lock() { Value::Number(n) => *n, v => v.unwrap_number() } }
    pub fn Control_Monad_ST_Internal_read_bool_ref_now(r: &crate::UnknownType) -> bool { match &*r.unwrap_class::<PurustSTRef>().lock() { Value::Bool(b) => *b, v => v.unwrap_bool() } }
    pub fn Control_Monad_ST_Internal_read_char_ref_now(r: &crate::UnknownType) -> char { match &*r.unwrap_class::<PurustSTRef>().lock() { Value::Char(c) => *c, v => v.unwrap_char() } }
    pub fn Control_Monad_ST_Internal_write_int_ref_unit(v: i64, r: &crate::UnknownType) { let mut g = r.unwrap_class::<PurustSTRef>().lock(); if let Value::Int(ref mut s) = *g { *s = v; } else { *g = mk_int(v); } }
    pub fn Control_Monad_ST_Internal_write_number_ref_unit(v: f64, r: &crate::UnknownType) { let mut g = r.unwrap_class::<PurustSTRef>().lock(); if let Value::Number(ref mut s) = *g { *s = v; } else { *g = mk_number(v); } }
    pub fn Control_Monad_ST_Internal_write_bool_ref_unit(v: bool, r: &crate::UnknownType) { let mut g = r.unwrap_class::<PurustSTRef>().lock(); if let Value::Bool(ref mut s) = *g { *s = v; } else { *g = mk_bool(v); } }
    pub fn Control_Monad_ST_Internal_write_char_ref_unit(v: char, r: &crate::UnknownType) { let mut g = r.unwrap_class::<PurustSTRef>().lock(); if let Value::Char(ref mut s) = *g { *s = v; } else { *g = mk_char(v); } }
}

mod Purs_Effect_Ref {
    use purust_core::*;
    use crate::perceus_ptr::CellLock;
    pub struct PurustRef(pub CellLock<crate::UnknownType>);
    impl PurustRef {
        #[inline(always)]
        pub fn lock(&self) -> crate::perceus_ptr::CellLockGuard<'_, crate::UnknownType> { self.0.lock() }
    }
    pub fn Effect_Ref__new_now(v: crate::UnknownType) -> crate::UnknownType { crate::Value::Class(${rc}::new(PurustRef(CellLock::new(v)))) }
    pub fn Effect_Ref_read_ref_now(r: &crate::UnknownType) -> crate::UnknownType { r.unwrap_class::<PurustRef>().lock().clone() }
    pub fn Effect_Ref_read_int_ref_now(r: &crate::UnknownType) -> i64 { match &*r.unwrap_class::<PurustRef>().lock() { Value::Int(n) => *n, v => v.unwrap_int() } }
    pub fn Effect_Ref_read_number_ref_now(r: &crate::UnknownType) -> f64 { match &*r.unwrap_class::<PurustRef>().lock() { Value::Number(n) => *n, v => v.unwrap_number() } }
    pub fn Effect_Ref_write_int_ref_unit(v: i64, r: &crate::UnknownType) { let mut g = r.unwrap_class::<PurustRef>().lock(); if let Value::Int(ref mut s) = *g { *s = v; } else { *g = mk_int(v); } }
    pub fn Effect_Ref_write_number_ref_unit(v: f64, r: &crate::UnknownType) { let mut g = r.unwrap_class::<PurustRef>().lock(); if let Value::Number(ref mut s) = *g { *s = v; } else { *g = mk_number(v); } }
}

mod Purs_Data_Array_ST {
    use purust_core::*;
    pub enum PurustSTBuf {
        Empty,
        Int32s(Vec<i32>),
        Numbers(Vec<f64>),
        Bools(Vec<bool>),
        Boxed(Vec<crate::UnknownType>),
    }
    impl PurustSTBuf {
        pub fn get(&self, i: usize) -> Option<crate::UnknownType> {
            match self {
                PurustSTBuf::Empty => None,
                PurustSTBuf::Int32s(v) => v.get(i).map(|&x| mk_int(x as i64)),
                PurustSTBuf::Numbers(v) => v.get(i).map(|&x| mk_number(x)),
                PurustSTBuf::Bools(v) => v.get(i).map(|&x| mk_bool(x)),
                PurustSTBuf::Boxed(v) => v.get(i).cloned(),
            }
        }
        pub fn set(&mut self, i: usize, val: crate::UnknownType) -> bool {
            match self {
                PurustSTBuf::Empty => false,
                PurustSTBuf::Int32s(v) => if i < v.len() { v[i] = val.into_int() as i32; true } else { false },
                PurustSTBuf::Numbers(v) => if i < v.len() { v[i] = val.into_number(); true } else { false },
                PurustSTBuf::Bools(v) => if i < v.len() { v[i] = val.into_bool(); true } else { false },
                PurustSTBuf::Boxed(v) => if i < v.len() { v[i] = val; true } else { false },
            }
        }
        pub fn push(&mut self, val: crate::UnknownType) -> usize {
            match self {
                PurustSTBuf::Empty => match val {
                    Value::Int(n) => { *self = PurustSTBuf::Int32s(vec![n as i32]); 1 }
                    Value::Number(n) => { *self = PurustSTBuf::Numbers(vec![n]); 1 }
                    Value::Bool(b) => { *self = PurustSTBuf::Bools(vec![b]); 1 }
                    other => { *self = PurustSTBuf::Boxed(vec![other]); 1 }
                },
                PurustSTBuf::Int32s(v) => { v.push(val.into_int() as i32); v.len() }
                PurustSTBuf::Numbers(v) => { v.push(val.into_number()); v.len() }
                PurustSTBuf::Bools(v) => { v.push(val.into_bool()); v.len() }
                PurustSTBuf::Boxed(v) => { v.push(val); v.len() }
            }
        }
        pub fn as_slice_bytes(&self) -> Option<&[u8]> { None }
        pub fn as_slice_int32s(&self) -> Option<&[i32]> { match self { PurustSTBuf::Empty => Some(&[][..]), PurustSTBuf::Int32s(v) => Some(v.as_slice()), _ => None } }
        pub fn ensure_slice_int32s(&mut self) -> Option<&[i32]> { self.as_slice_int32s() }
        pub fn as_slice_numbers(&self) -> Option<&[f64]> { match self { PurustSTBuf::Empty => Some(&[][..]), PurustSTBuf::Numbers(v) => Some(v.as_slice()), _ => None } }
        pub fn as_slice_bools(&self) -> Option<&[bool]> { match self { PurustSTBuf::Empty => Some(&[][..]), PurustSTBuf::Bools(v) => Some(v.as_slice()), _ => None } }
        pub fn as_slice_boxed(&self) -> Option<&[crate::UnknownType]> { match self { PurustSTBuf::Empty => Some(&[][..]), PurustSTBuf::Boxed(v) => Some(v.as_slice()), _ => None } }
        pub fn try_mut_bytes(&mut self) -> Option<&mut Vec<u8>> { None }
        pub fn try_mut_int32s_or_empty(&mut self) -> Option<&mut Vec<i32>> { self.ensure_mut_int32s() }
        pub fn try_byte_guard(&mut self) -> Option<PurustSTByteGuard<'_>> { None }
        pub fn ensure_mut_int32s(&mut self) -> Option<&mut Vec<i32>> { if matches!(self, PurustSTBuf::Empty) { *self = PurustSTBuf::Int32s(Vec::new()); } match self { PurustSTBuf::Int32s(v) => Some(v), _ => None } }
        pub fn ensure_mut_numbers(&mut self) -> Option<&mut Vec<f64>> { if matches!(self, PurustSTBuf::Empty) { *self = PurustSTBuf::Numbers(Vec::new()); } match self { PurustSTBuf::Numbers(v) => Some(v), _ => None } }
        pub fn ensure_mut_bools(&mut self) -> Option<&mut Vec<bool>> { if matches!(self, PurustSTBuf::Empty) { *self = PurustSTBuf::Bools(Vec::new()); } match self { PurustSTBuf::Bools(v) => Some(v), _ => None } }
        pub fn ensure_mut_boxed(&mut self) -> Option<&mut Vec<crate::UnknownType>> { if matches!(self, PurustSTBuf::Empty) { *self = PurustSTBuf::Boxed(Vec::new()); } match self { PurustSTBuf::Boxed(v) => Some(v), _ => None } }
    }
    #[allow(dead_code)]
    pub struct PurustSTByteGuard<'a> { _buf: &'a mut PurustSTBuf }
    impl<'a> PurustSTByteGuard<'a> {
        pub fn as_bytes_mut_slice(&mut self) -> Option<&mut [u8]> { None }
        pub fn len(&self) -> usize { 0 }
        pub fn reserve(&mut self, _n: usize) {}
        pub fn peek(&self, _i: i64) -> Option<i64> { None }
        pub fn peek_partial(&self, _i: i64) -> i64 { unreachable!() }
        pub fn poke(&mut self, _i: i64, _v: i64) -> bool { false }
        pub fn poke_partial(&mut self, _i: i64, _v: i64) { unreachable!() }
        pub fn push(&mut self, _v: i64) -> usize { unreachable!() }
        pub fn pop(&mut self) -> Option<i64> { None }
    }
    pub struct PurustSTArray(pub crate::perceus_ptr::STCell<PurustSTBuf>);
    impl PurustSTArray {
        pub fn lock(&self) -> crate::perceus_ptr::STCellGuard<'_, PurustSTBuf> { self.0.lock() }
    }
    pub fn purust_st_array(a: &crate::UnknownType) -> &PurustSTArray { a.unwrap_class::<PurustSTArray>() }
    pub fn Data_Array_ST_new_now() -> crate::UnknownType { Value::Class(${rc}::new(PurustSTArray(crate::perceus_ptr::STCell::new(PurustSTBuf::Empty)))) }
    pub fn Data_Array_ST_from_i32s(xs: Vec<i32>) -> crate::UnknownType { Value::Class(${rc}::new(PurustSTArray(crate::perceus_ptr::STCell::new(PurustSTBuf::Int32s(xs))))) }
    pub fn Data_Array_ST_from_nums(xs: Vec<f64>) -> crate::UnknownType { Value::Class(${rc}::new(PurustSTArray(crate::perceus_ptr::STCell::new(PurustSTBuf::Numbers(xs))))) }
    pub fn Data_Array_ST_push_ref_now(v: crate::UnknownType, a: &crate::UnknownType) -> crate::UnknownType { mk_int(purust_st_array(a).lock().push(v) as i64) }
    pub fn Data_Array_ST_push_int_ref_now(n: i64, a: &crate::UnknownType) -> crate::UnknownType { Data_Array_ST_push_ref_now(mk_int(n), a) }
}

mod Purs_Data_Array_ST_Partial {
    use purust_core::*;
    pub fn Data_Array_ST_Partial_peek_ref_now(i: i64, a: &crate::UnknownType) -> crate::UnknownType {
        let u = usize::try_from(i).expect("Partial STArray.peek: negative index");
        crate::Purs_Data_Array_ST::purust_st_array(a).lock().get(u).expect("Partial STArray.peek: index out of bounds")
    }
    pub fn Data_Array_ST_Partial_poke_ref_now(i: i64, v: crate::UnknownType, a: &crate::UnknownType) -> crate::UnknownType {
        let u = usize::try_from(i).expect("Partial STArray.poke: negative index");
        if !crate::Purs_Data_Array_ST::purust_st_array(a).lock().set(u, v) { panic!("Partial STArray.poke: index out of bounds"); }
        Value::Unit
    }
}

mod Purs_${MA} {
    use purust_core::*;
    use crate::Purs_Data_Array_ST;
    ${codeA}
}

use Purs_${MA}::*;
${codeB}

fn main() {
    // 1. Pass 1: borrowed &Value + closed-record array reads (Int, Number incl. -0.0/NaN/Inf, String)
    let rec = Record_bytes_labels_pos_weights::into_value(Record_bytes_labels_pos_weights {
        bytes: Some(mk_int32_array(vec![1, 2])),
        labels: Some(mk_array(vec![mk_shared_string("a"), mk_shared_string("b")])),
        pos: Some(mk_int(0)),
        weights: Some(mk_number_array(vec![-0.0, 2.5, f64::INFINITY, f64::NAN])),
    });
    assert_eq!(${MB}_borrowRecRead(mk_int32_array(vec![0, 1]), rec.clone()), 2.5);
    assert!(${MB}_borrowRecRead(mk_int32_array(vec![1, 0]), rec.clone()).is_infinite());
    assert!(${MB}_borrowRecRead(mk_int32_array(vec![2, 0]), rec.clone()).is_nan());
    assert_eq!(${MB}_borrowRecRead(empty_array(), rec.clone()), 0.0);
    assert_eq!(${MB}_borrowIntSum(mk_int32_array(vec![10, 20, 30]), 1), 50);
    // Fallback on boxed Value::Array and IntArray (Vec<i64>)
    assert_eq!(${MB}_borrowIntSum(mk_int_array(vec![100, 200]), 0), 300);
    assert_eq!(${MB}_borrowIntSum(mk_array(vec![mk_int(7), mk_int(8)]), 0), 15);

    // 2a. Pass 2: 3-array ST.while (Int32Array fast path, IntArray i64 path, boxed fallback, EmptyArray)
    let r32 = ${MB}_whileThreeIntArrs__eff(mk_int32_array(vec![1, 2, 3, 4]), mk_int32_array(vec![10, 20, 30, 40]), mk_int32_array(vec![1, 1, 0, 1]), 4).into_int();
    assert_eq!(r32, 33); // i=0: 1+10=11, i=1: 2+20=22, stops at i=2 since c[2]==0
    let r64 = ${MB}_whileThreeIntArrs__eff(mk_int_array(vec![1, 2, 3]), mk_int_array(vec![10, 20, 30]), mk_int_array(vec![1, 1, 1]), 3).into_int();
    assert_eq!(r64, 66);
    let rbox = ${MB}_whileThreeIntArrs__eff(mk_array(vec![mk_int(5), mk_int(6)]), mk_int32_array(vec![7, 8]), mk_int32_array(vec![1, 1]), 2).into_int();
    assert_eq!(rbox, 26);
    let rempty = ${MB}_whileThreeIntArrs__eff(empty_array(), empty_array(), empty_array(), 0).into_int();
    assert_eq!(rempty, 0);

    // 2b. Pass 2: 3-array mixed ST.while (Int + Number incl. -0.0/Inf + boxed String)
    let rm = ${MB}_whileThreeMixed__eff(
        mk_int32_array(vec![1, 0, 1]),
        mk_number_array(vec![1.5, 99.0, 2.25]),
        mk_array(vec![mk_shared_string("x"), mk_shared_string("y"), mk_shared_string("z")]),
        3,
    ).into_number();
    assert_eq!(rm, 3.75);

    // 2c. Pass 2: LetRec _view32 with 2 invariant Int arrays
    assert_eq!(${MB}_letRecTwoIntArrs(mk_int32_array(vec![2, 0, 1, 2]), mk_int32_array(vec![10, 20, 30]), 4), 90);
    assert_eq!(${MB}_letRecTwoIntArrs(mk_int_array(vec![1, 0]), mk_array(vec![mk_int(4), mk_int(9)]), 2), 13);

    // 3A. Pass 3A: Cross-module STWorker (ModA -> ModB)
    let out_cross = Purs_Data_Array_ST::Data_Array_ST_new_now();
    ${MB}_emitBatchCross__eff(mk_int32_array(vec![10, 20, 30]), 3, out_cross.clone());
    match &*Purs_Data_Array_ST::purust_st_array(&out_cross).lock() {
        Purs_Data_Array_ST::PurustSTBuf::Int32s(v) => assert_eq!(v.as_slice(), &[10, 11, 20, 21, 30, 31]),
        _ => panic!("expected Int32s"),
    }

    // 3B. Pass 3B: ST.while locking 2 STArrays (distinct AND aliased f(x, x)!)
    let a1 = Purs_Data_Array_ST::Data_Array_ST_from_i32s(vec![3, 4, 5]);
    let b1 = Purs_Data_Array_ST::Data_Array_ST_from_i32s(vec![0, 0, 0]);
    assert_eq!(${MB}_whileTwoSTArrs__eff(a1.clone(), b1.clone(), 3).into_int(), 12);
    match &*Purs_Data_Array_ST::purust_st_array(&b1).lock() {
        Purs_Data_Array_ST::PurustSTBuf::Int32s(v) => assert_eq!(v.as_slice(), &[6, 8, 10]),
        _ => panic!("expected Int32s"),
    }
    // Aliased a == b: must take disjoint-check fallback without double-lock panic or deadlock!
    let aliased = Purs_Data_Array_ST::Data_Array_ST_from_i32s(vec![2, 5, 7]);
    assert_eq!(${MB}_whileTwoSTArrs__eff(aliased.clone(), aliased.clone(), 3).into_int(), 14);
    match &*Purs_Data_Array_ST::purust_st_array(&aliased).lock() {
        Purs_Data_Array_ST::PurustSTBuf::Int32s(v) => assert_eq!(v.as_slice(), &[4, 10, 14]),
        _ => panic!("expected Int32s"),
    }

    // 3B-num: IEEE-754 bit-exact Number STArray in ST.while (-0.0, NaN, +Inf, -Inf)
    let num_st = Purs_Data_Array_ST::Data_Array_ST_from_nums(vec![-0.0, f64::NAN, f64::INFINITY, f64::NEG_INFINITY]);
    ${MB}_whileNumSTArr__eff(num_st.clone(), 4);
    match &*Purs_Data_Array_ST::purust_st_array(&num_st).lock() {
        Purs_Data_Array_ST::PurustSTBuf::Numbers(v) => {
            assert!(v[0] == 0.0 && v[0].is_sign_negative());
            assert!(v[1].is_nan());
            assert!(v[2].is_infinite() && v[2].is_sign_positive());
            assert!(v[3].is_infinite() && v[3].is_sign_negative());
        }
        _ => panic!("expected Numbers"),
    }

    // 3B-OOB: Negative and OOB panic semantics preserved inside loop-hoisted ST.while
    let oob_a = Purs_Data_Array_ST::Data_Array_ST_from_i32s(vec![1, 2]);
    let oob_b = Purs_Data_Array_ST::Data_Array_ST_from_i32s(vec![0, 0]);
    let oob_res = std::panic::catch_unwind(std::panic::AssertUnwindSafe(|| {
        ${MB}_whileTwoSTArrs__eff(oob_a.clone(), oob_b.clone(), 5);
    }));
    assert!(oob_res.is_err(), "OOB partial peek inside ST.while must panic");

    // 3B-nested: outer accesses a, inner ST.while pushes to st.out (BOTH distinct AND aliased a == st.out)
    let outer_a = Purs_Data_Array_ST::Data_Array_ST_from_i32s(vec![1, 2]);
    let inner_out = Purs_Data_Array_ST::Data_Array_ST_new_now();
    let st_rec = Record_chRef_flagRef_numRef_out_posRef::into_value(Record_chRef_flagRef_numRef_out_posRef {
        posRef: Some(Purs_Control_Monad_ST_Internal::Control_Monad_ST_Internal_new_now(mk_int(0))),
        numRef: Some(Purs_Control_Monad_ST_Internal::Control_Monad_ST_Internal_new_now(mk_number(-0.0))),
        flagRef: Some(Purs_Control_Monad_ST_Internal::Control_Monad_ST_Internal_new_now(mk_bool(true))),
        chRef: Some(Purs_Control_Monad_ST_Internal::Control_Monad_ST_Internal_new_now(mk_char('λ'))),
        out: Some(inner_out.clone()),
    });
    assert_eq!(${MB}_nestedAliasOuter__eff(outer_a.clone(), st_rec.clone(), 3).into_int(), 77);
    match &*Purs_Data_Array_ST::purust_st_array(&inner_out).lock() {
        Purs_Data_Array_ST::PurustSTBuf::Int32s(v) => assert_eq!(v.as_slice(), &[0, 1, 2]),
        _ => panic!("expected Int32s"),
    }
    let aliased_nested = Purs_Data_Array_ST::Data_Array_ST_from_i32s(vec![1, 2]);
    let aliased_rec = Record_chRef_flagRef_numRef_out_posRef::into_value(Record_chRef_flagRef_numRef_out_posRef {
        posRef: Some(Purs_Control_Monad_ST_Internal::Control_Monad_ST_Internal_new_now(mk_int(0))),
        numRef: Some(Purs_Control_Monad_ST_Internal::Control_Monad_ST_Internal_new_now(mk_number(0.0))),
        flagRef: Some(Purs_Control_Monad_ST_Internal::Control_Monad_ST_Internal_new_now(mk_bool(false))),
        chRef: Some(Purs_Control_Monad_ST_Internal::Control_Monad_ST_Internal_new_now(mk_char('x'))),
        out: Some(aliased_nested.clone()),
    });
    assert_eq!(${MB}_nestedAliasOuter__eff(aliased_nested.clone(), aliased_rec, 2).into_int(), 77);
    match &*Purs_Data_Array_ST::purust_st_array(&aliased_nested).lock() {
        Purs_Data_Array_ST::PurustSTBuf::Int32s(v) => assert_eq!(v.as_slice(), &[77, 2, 0, 1]),
        _ => panic!("expected Int32s"),
    }

    // 3C: Closed-record scalar STRefs (Int, Number incl. -0.0/NaN, Boolean, Char)
    assert_eq!(${MB}_recordScalarRefs__eff(st_rec.clone(), 5, -0.0, true, '🦀').into_int(), 8);
    let rr = Record_chRef_flagRef_numRef_out_posRef::borrow_from_value(&st_rec).unwrap();
    assert_eq!(Purs_Control_Monad_ST_Internal::Control_Monad_ST_Internal_read_int_ref_now(rr.posRef.as_ref().unwrap()), 8);
    let n_after = Purs_Control_Monad_ST_Internal::Control_Monad_ST_Internal_read_number_ref_now(rr.numRef.as_ref().unwrap());
    assert!(n_after == 0.0 && n_after.is_sign_negative(), "-0.0 + -0.0 must keep negative zero");
    assert_eq!(Purs_Control_Monad_ST_Internal::Control_Monad_ST_Internal_read_bool_ref_now(rr.flagRef.as_ref().unwrap()), false);
    assert_eq!(Purs_Control_Monad_ST_Internal::Control_Monad_ST_Internal_read_char_ref_now(rr.chRef.as_ref().unwrap()), '🦀');
    // NaN preservation via write_number_ref_unit
    assert_eq!(${MB}_recordScalarRefs__eff(st_rec.clone(), 1, f64::NAN, false, 'A').into_int(), 8);
    assert!(Purs_Control_Monad_ST_Internal::Control_Monad_ST_Internal_read_number_ref_now(rr.numRef.as_ref().unwrap()).is_nan());

    // 3C-eff: Closed-record scalar Effect.Ref
    let eff_rec = Record_iRef_nRef::into_value(Record_iRef_nRef {
        iRef: Some(Purs_Effect_Ref::Effect_Ref__new_now(mk_int(40))),
        nRef: Some(Purs_Effect_Ref::Effect_Ref__new_now(mk_number(1.5))),
    });
    assert_eq!(${MB}_recordEffectRefs__eff(eff_rec.clone(), 2, 2.25).into_int(), 42);
    let er = Record_iRef_nRef::borrow_from_value(&eff_rec).unwrap();
    assert_eq!(Purs_Effect_Ref::Effect_Ref_read_int_ref_now(er.iRef.as_ref().unwrap()), 42);
    assert_eq!(Purs_Effect_Ref::Effect_Ref_read_number_ref_now(er.nRef.as_ref().unwrap()), 3.75);
}
`;

  const dir = mkdtempSync(join(tmpdir(), 'purust-opt-passes-'));
  try {
    const rsPath = join(dir, 'test.rs');
    const binPath = join(dir, 'test_bin');
    writeFileSync(rsPath, src);
    const compile = spawnSync('rustc', ['--edition=2021', '-O', rsPath, '-o', binPath], { encoding: 'utf8' });
    assert.equal(compile.status, 0, `rustc failed (threaded=${threaded}):\n${compile.stderr}`);
    const run = spawnSync(binPath, [], { encoding: 'utf8' });
    assert.equal(run.status, 0, `binary failed (threaded=${threaded}):\n${run.stderr}`);
  } finally {
    rmSync(dir, { recursive: true, force: true });
  }
};

test('borrowed reads, 3-array ST.while hoist, cross-mod STWorker, ST.while lock & aliasing, scalar STRef execute cleanly in Rc mode', () => {
  runHarness(false);
});

test('borrowed reads, 3-array ST.while hoist, cross-mod STWorker, ST.while lock & aliasing, scalar STRef execute cleanly in Arc (--threaded) mode', () => {
  runHarness(true);
});
