// Regression tests for:
// 1. Data.Array.ST.Partial.peek / poke lowering (local Vec, ST.for BCE, STWorker, fallback ref_now)
// 2. Scalar STRef (Boolean, Number, Char, Int) scalarization + ST.while unboxed bool conditions
// 3. Multi-type correctness (Int, Number incl. NaN/-0.0/+/-Inf, Boolean, Char, String, Record, ADT, newtype)
// 4. Aliasing safety, escaping STRef fallback, and exact OOB/negative panic semantics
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
import { empty as emptySet } from '../../output/Data.Set/index.js';
import { foldableArray } from '../../output/Data.Foldable/index.js';
import { ordString } from '../../output/Data.Ord/index.js';
import { Just, Nothing } from '../../output/Data.Maybe/index.js';
import { Tuple } from '../../output/Data.Tuple/index.js';
import {
  ADT, Any, Array as ArrayTy, Boolean as BoolTy, Char as CharTy, Func, Int,
  LitArray, LitBoolean, LitChar, LitInt, LitNumber, LitRecord, LitString,
  Number as NumTy, Prop, Qualified, Record as RecordTy, Row, String as StrTy,
  TypeVar, Unit,
} from '../../output/PureScript.Backend.Optimizer.CoreFn/index.js';
import {
  Abs, Accessor, App, Branch, CtorSaturated, EffectBind, EffectDefer, EffectPure,
  EffectRefNew, EffectRefRead, EffectRefWrite, GetCtorField, GetProp, Lit, Local,
  Op1, Op2, OpAdd, OpBooleanNot, OpIntBitAnd, OpIntNum, OpIntOrd, OpGt, OpGte, OpLt,
  OpNumberNum, OpSubtract, Pair, PrimEffect, PrimOp, PrimUndefined, Typed,
  UncurriedApp, UncurriedEffectApp, Var,
} from '../../output/PureScript.Backend.Optimizer.Syntax/index.js';

const M = 'StPartialAndScalarRef';
const q = (m, n) => new Qualified(new Just(m), n);
const v = (m, n) => new Var(q(m, n));
const loc = (n, l) => new Local(new Just(n), l);
const p = (n, l) => new Tuple(new Just(n), l);
const litI = (n) => new Lit(new LitInt(n));
const litN = (n) => new Lit(new LitNumber(n));
const litB = (b) => new Lit(new LitBoolean(b));
const litC = (c) => new Lit(new LitChar(c));
const litS = (s) => new Lit(new LitString(s));
const litRec = (ps) => new Lit(new LitRecord(ps));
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

const stTy = (a) => new ADT('ST', ['Control', 'Monad', 'ST', 'Internal', 'ST'], [new TypeVar('h'), a]);
const stRefTy = (a) => new ADT('STRef', ['Control', 'Monad', 'ST', 'Internal', 'STRef'], [new TypeVar('h'), a]);
const stArrTy = (a) => new ADT('STArray', ['Data', 'Array', 'ST', 'STArray'], [new TypeVar('h'), a]);
const itemTy = new ADT('Item', [M, 'Item'], []);
const recTy = new RecordTy(new Row([new Tuple('k', Int.value), new Tuple('v', NumTy.value)], Nothing.value));

const stRun = (e) => app(v('Control.Monad.ST.Internal', 'run'), [effDefer(e)]);
const stWhile = (cond, body) => app(v('Control.Monad.ST.Internal', 'while'), [effDefer(cond), effDefer(body)]);
const effUntil = (cond) => app(v('Effect', 'untilE'), [effDefer(cond)]);
const stFor = (lo, hi, idxN, idxL, body) =>
  app(v('Control.Monad.ST.Internal', 'for'), [lo, hi, new Abs([p(idxN, idxL)], effDefer(body))]);
const stRefReadApp = (r) => app(v('Control.Monad.ST.Internal', 'read'), [r]);
const effRefNew = (e) => app(v('Effect.Ref', '_new'), [e]);
const effRefReadApp = (r) => app(v('Effect.Ref', 'read'), [r]);
const effRefWriteApp = (val, r) => app(v('Effect.Ref', 'write'), [val, r]);
const effTy = (a) => new ADT('Effect', ['Effect', 'Effect'], [a]);
const refTy = (a) => new ADT('Ref', ['Effect', 'Ref', 'Ref'], [a]);
const stThaw = (a) => ueapp(v('Data.Array.ST', 'thawImpl'), [a]);
const stFreeze = (a) => ueapp(v('Data.Array.ST', 'unsafeFreezeImpl'), [a]);
const stReplicate = (n, val) => stThaw(uapp(v('Data.Array', 'replicateImpl'), [n, val]));
const pPeekImpl = (i, a) => ueapp(v('Data.Array.ST.Partial', 'peekImpl'), [i, a]);
const pPokeImpl = (i, val, a) => ueapp(v('Data.Array.ST.Partial', 'pokeImpl'), [i, val, a]);
const pPeekDict = (i, a) => app(v('Data.Array.ST.Partial', 'peek'), [PrimUndefined.value, i, a]);
const pPokeDict = (i, val, a) => app(v('Data.Array.ST.Partial', 'poke'), [PrimUndefined.value, i, val, a]);

// 1. Read-only STWorker using ST.Partial.peekImpl + ST.while + Int/Boolean STRefs
const walkChainTy = new Func([stArrTy(Int.value), Int.value, Int.value], stTy(Int.value));
const walkChain = typed(walkChainTy, new Abs([p('tbl', 0), p('start', 1), p('lim', 2)], effDefer(
  effBind('best', 3, typed(stTy(stRefTy(Int.value)), refNew(litI(0))),
  effBind('cand', 4, typed(stTy(stRefTy(Int.value)), refNew(loc('start', 1))),
  effBind('steps', 5, typed(stTy(stRefTy(Int.value)), refNew(litI(0))),
  effBind('stop', 6, typed(stTy(stRefTy(BoolTy.value)), refNew(litB(false))),
  effBind('_', 7, stWhile(
    effBind('s', 8, typed(stTy(BoolTy.value), refRead(loc('stop', 6))),
      new Branch([new Pair(loc('s', 8), effPure(litB(false)))],
        effBind('st', 9, typed(stTy(Int.value), refRead(loc('steps', 5))),
          new Branch([new Pair(new PrimOp(new Op2(new OpIntOrd(OpGte.value), loc('st', 9), loc('lim', 2))), effPure(litB(false)))],
            effBind('c', 10, typed(stTy(Int.value), refRead(loc('cand', 4))),
              effPure(new PrimOp(new Op2(new OpIntOrd(OpGte.value), loc('c', 10), litI(0))))))))),
    effBind('c', 11, typed(stTy(Int.value), refRead(loc('cand', 4))),
    effBind('b', 12, typed(stTy(Int.value), refRead(loc('best', 3))),
    effBind('mRef', 13, typed(stTy(stRefTy(Int.value)), refNew(new PrimOp(new Op2(new OpIntNum(OpAdd.value), loc('c', 11), litI(1))))),
    effBind('m', 14, typed(stTy(Int.value), refRead(loc('mRef', 13))),
    effBind('_', 15,
      new Branch([new Pair(new PrimOp(new Op2(new OpIntOrd(OpGt.value), loc('m', 14), loc('b', 12))),
        effBind('_', 16, refWrite(loc('best', 3), loc('m', 14)),
          new Branch([new Pair(new PrimOp(new Op2(new OpIntOrd(OpGte.value), loc('m', 14), litI(5))),
            effBind('_', 17, refWrite(loc('stop', 6), litB(true)), effPure(PrimUndefined.value)))],
            effPure(PrimUndefined.value))))],
        effPure(PrimUndefined.value)),
    effBind('nxt', 18, typed(stTy(Int.value), pPeekImpl(new PrimOp(new Op2(OpIntBitAnd.value, loc('c', 11), litI(7))), loc('tbl', 0))),
    effBind('_', 19, refWrite(loc('cand', 4), loc('nxt', 18)),
    effBind('st2', 20, typed(stTy(Int.value), refRead(loc('steps', 5))),
    effBind('_', 21, refWrite(loc('steps', 5), new PrimOp(new Op2(new OpIntNum(OpAdd.value), loc('st2', 20), litI(1)))),
      effPure(PrimUndefined.value))))))))))),
    typed(stTy(Int.value), refRead(loc('best', 3)))))))))
));

// 2. Local Int STArray with ST.for BCE using ST.Partial.pokeImpl + STWorker call + ST.Partial.peekImpl
const runIntChainTy = new Func([Int.value], Int.value);
const runIntChain = typed(runIntChainTy, new Abs([p('start', 0)], stRun(
  effBind('arr', 1, typed(stTy(stArrTy(Int.value)), stReplicate(litI(8), litI(-1))),
  effBind('_', 2, stFor(litI(1), litI(8), 'i', 3,
    pPokeImpl(loc('i', 3), new PrimOp(new Op2(new OpIntNum(OpSubtract.value), loc('i', 3), litI(1))), loc('arr', 1))),
  effBind('ans', 4, typed(stTy(Int.value), app(v(M, 'walkChain'), [loc('arr', 1), loc('start', 0), litI(10)])),
  effBind('v7', 5, typed(stTy(Int.value), pPeekImpl(litI(7), loc('arr', 1))),
    effPure(new PrimOp(new Op2(new OpIntNum(OpAdd.value), loc('ans', 4), loc('v7', 5)))))))))
));

// 3. Multi-type Number STArray + Number STRef preserving IEEE-754 NaN, -0.0, +/-Inf, non-associativity
const runNumPartialTy = new Func([NumTy.value, NumTy.value, NumTy.value], NumTy.value);
const runNumPartial = typed(runNumPartialTy, new Abs([p('a', 0), p('b', 1), p('c', 2)], stRun(
  effBind('arr', 3, typed(stTy(stArrTy(NumTy.value)), stThaw(typed(new ArrayTy(NumTy.value), new Lit(new LitArray([loc('a', 0), loc('b', 1), loc('c', 2)]))))),
  effBind('acc', 4, typed(stTy(stRefTy(NumTy.value)), refNew(loc('a', 0))),
  effBind('x1', 5, typed(stTy(NumTy.value), pPeekImpl(litI(1), loc('arr', 3))),
  effBind('x0', 6, typed(stTy(NumTy.value), refRead(loc('acc', 4))),
  effBind('_', 7, refWrite(loc('acc', 4), new PrimOp(new Op2(new OpNumberNum(OpAdd.value), loc('x0', 6), loc('x1', 5)))),
  effBind('mid', 8, typed(stTy(NumTy.value), refRead(loc('acc', 4))),
  effBind('_', 9, pPokeImpl(litI(0), loc('mid', 8), loc('arr', 3)),
  effBind('r0', 10, typed(stTy(NumTy.value), pPeekDict(litI(0), loc('arr', 3))),
  effBind('r2', 11, typed(stTy(NumTy.value), pPeekImpl(litI(2), loc('arr', 3))),
  effBind('_', 12, pPokeDict(litI(2), new PrimOp(new Op2(new OpNumberNum(OpAdd.value), loc('r0', 10), loc('r2', 11))), loc('arr', 3)),
    typed(stTy(NumTy.value), pPeekImpl(litI(2), loc('arr', 3))))))))))))))
));

// 4. Char STRef + Boolean STArray + ST.while reading direct bool STRef
const runBoolCharTy = new Func([BoolTy.value, CharTy.value, CharTy.value], CharTy.value);
const runBoolChar = typed(runBoolCharTy, new Abs([p('initFlag', 0), p('c0', 1), p('c1', 2)], stRun(
  effBind('bArr', 3, typed(stTy(stArrTy(BoolTy.value)), stReplicate(litI(2), loc('initFlag', 0))),
  effBind('goRef', 4, typed(stTy(stRefTy(BoolTy.value)), refNew(loc('initFlag', 0))),
  effBind('cRef', 5, typed(stTy(stRefTy(CharTy.value)), refNew(loc('c0', 1))),
  effBind('_', 6, stWhile(
    typed(stTy(BoolTy.value), refRead(loc('goRef', 4))),
    effBind('cur', 7, typed(stTy(BoolTy.value), pPeekImpl(litI(0), loc('bArr', 3))),
    effBind('_', 8, pPokeImpl(litI(1), new PrimOp(new Op1(OpBooleanNot.value, loc('cur', 7))), loc('bArr', 3)),
    effBind('nxt', 9, typed(stTy(BoolTy.value), pPeekImpl(litI(1), loc('bArr', 3))),
    effBind('_', 10, refWrite(loc('cRef', 5), loc('c1', 2)),
    effBind('_', 11, refWrite(loc('goRef', 4), loc('nxt', 9)),
      effPure(PrimUndefined.value))))))),
    typed(stTy(CharTy.value), refRead(loc('cRef', 5))))))))
));

// 5. Boxed types: String, Record, ADT, and newtype (erased Int) through ST.Partial
const runBoxedTypesTy = new Func([StrTy.value, recTy, itemTy], StrTy.value);
const runBoxedTypes = typed(runBoxedTypesTy, new Abs([p('s', 0), p('rec', 1), p('it', 2)], stRun(
  effBind('sArr', 3, typed(stTy(stArrTy(StrTy.value)), stReplicate(litI(2), loc('s', 0))),
  effBind('rArr', 4, typed(stTy(stArrTy(recTy)), stReplicate(litI(2), loc('rec', 1))),
  effBind('iArr', 5, typed(stTy(stArrTy(itemTy)), stReplicate(litI(2), loc('it', 2))),
  effBind('_', 6, pPokeImpl(litI(1), litS('updated'), loc('sArr', 3)),
  effBind('_', 7, pPokeImpl(litI(1), litRec([new Prop('k', litI(99)), new Prop('v', litN(3.5))]), loc('rArr', 4)),
  effBind('_', 8, pPokeImpl(litI(1), new CtorSaturated(q(M, 'Item'), null, 'Item', 'Item', [new Tuple('value0', litI(42)), new Tuple('value1', litS('ok'))]), loc('iArr', 5)),
  effBind('s1', 9, typed(stTy(StrTy.value), pPeekImpl(litI(1), loc('sArr', 3))),
  effBind('r1', 10, typed(stTy(recTy), pPeekImpl(litI(1), loc('rArr', 4))),
  effBind('i1', 11, typed(stTy(itemTy), pPeekImpl(litI(1), loc('iArr', 5))),
  effBind('rRef', 12, typed(stTy(stRefTy(recTy)), refNew(loc('r1', 10))),
  effBind('r2', 13, typed(stTy(recTy), refRead(loc('rRef', 12))),
    effPure(new Branch(
      [new Pair(new PrimOp(new Op2(new OpIntOrd(OpGt.value), new Accessor(loc('r2', 13), new GetProp('k')), litI(50))),
        new Accessor(loc('i1', 11), new GetCtorField(q(M, 'Item'), null, 'Item', 'Item', 'value1', 1)))],
      loc('s1', 9)))))))))))))))
));

// 6. Aliasing test: two STArray params receiving the SAME array must fall back safely (no UB / overlapping &mut)
const pokeThenPeekTwoTy = new Func([stArrTy(Int.value), stArrTy(Int.value), Int.value], stTy(Int.value));
const pokeThenPeekTwo = typed(pokeThenPeekTwoTy, new Abs([p('a', 0), p('b', 1), p('x', 2)], effDefer(
  effBind('_', 3, pPokeImpl(litI(0), loc('x', 2), loc('a', 0)),
    typed(stTy(Int.value), pPeekImpl(litI(0), loc('b', 1))))
)));

const runAliasedTy = new Func([Int.value], Int.value);
const runAliased = typed(runAliasedTy, new Abs([p('x', 0)], stRun(
  effBind('arr', 1, typed(stTy(stArrTy(Int.value)), stReplicate(litI(2), litI(1))),
    typed(stTy(Int.value), app(v(M, 'pokeThenPeekTwo'), [loc('arr', 1), loc('arr', 1), loc('x', 0)])))
)));

// 7. Escaping STRef Boolean must NOT scalarize
const escapingBoolRefTy = new Func([BoolTy.value], stTy(stRefTy(BoolTy.value)));
const escapingBoolRef = typed(escapingBoolRefTy, new Abs([p('b', 0)], effDefer(
  effBind('r', 1, typed(stTy(stRefTy(BoolTy.value)), refNew(loc('b', 0))),
  effBind('_', 2, refWrite(loc('r', 1), new PrimOp(new Op1(OpBooleanNot.value, loc('b', 0)))),
    effPure(loc('r', 1))))
)));

// 8. OOB / negative index panic checks (local Vec path + fallback ref_now path)
const peekOobLocalTy = new Func([Int.value], Int.value);
const peekOobLocal = typed(peekOobLocalTy, new Abs([p('idx', 0)], stRun(
  effBind('arr', 1, typed(stTy(stArrTy(Int.value)), stReplicate(litI(2), litI(10))),
    typed(stTy(Int.value), pPeekImpl(loc('idx', 0), loc('arr', 1))))
)));

const pokeOobLocalTy = new Func([Int.value], new ArrayTy(Int.value));
const pokeOobLocal = typed(pokeOobLocalTy, new Abs([p('idx', 0)], stRun(
  effBind('arr', 1, typed(stTy(stArrTy(Int.value)), stReplicate(litI(2), litI(10))),
  effBind('_', 2, pPokeImpl(loc('idx', 0), litI(77), loc('arr', 1)),
    typed(stTy(new ArrayTy(Int.value)), stFreeze(loc('arr', 1)))))
)));

const peekFallbackTy = new Func([stArrTy(Int.value), Int.value], stTy(Int.value));
const peekFallback = typed(peekFallbackTy, new Abs([p('arr', 0), p('idx', 1)], effDefer(
  typed(stTy(Int.value), pPeekImpl(loc('idx', 1), loc('arr', 0)))
)));

// 9. Regression for E0308: ST.while condition branching to scalar STRef.read leaf
//    in both PrimEffect (EffectRefRead) and App (Control.Monad.ST.Internal.read) forms.
const whileBranchPrimLeafTy = new Func([Int.value], Int.value);
const whileBranchPrimLeaf = typed(whileBranchPrimLeafTy, new Abs([p('lim', 0)], stRun(
  effBind('nRef', 1, typed(stTy(stRefTy(Int.value)), refNew(litI(0))),
  effBind('flagRef', 2, typed(stTy(stRefTy(BoolTy.value)), refNew(litB(true))),
  effBind('_', 3, stWhile(
    effBind('n', 4, typed(stTy(Int.value), refRead(loc('nRef', 1))),
      new Branch([new Pair(new PrimOp(new Op2(new OpIntOrd(OpGte.value), loc('n', 4), loc('lim', 0))), effPure(litB(false)))],
        typed(stTy(BoolTy.value), refRead(loc('flagRef', 2))))),
    effBind('n', 5, typed(stTy(Int.value), refRead(loc('nRef', 1))),
    effBind('_', 6, refWrite(loc('nRef', 1), new PrimOp(new Op2(new OpIntNum(OpAdd.value), loc('n', 5), litI(1)))),
      new Branch([new Pair(new PrimOp(new Op2(new OpIntOrd(OpGte.value), new PrimOp(new Op2(new OpIntNum(OpAdd.value), loc('n', 5), litI(1))), litI(3))),
        refWrite(loc('flagRef', 2), litB(false)))],
        effPure(PrimUndefined.value))))),
    typed(stTy(Int.value), refRead(loc('nRef', 1)))))))
));

const whileBranchAppLeafTy = new Func([Int.value], Int.value);
const whileBranchAppLeaf = typed(whileBranchAppLeafTy, new Abs([p('lim', 0)], stRun(
  effBind('nRef', 1, typed(stTy(stRefTy(Int.value)), refNew(litI(0))),
  effBind('flagRef', 2, typed(stTy(stRefTy(BoolTy.value)), refNew(litB(true))),
  effBind('_', 3, stWhile(
    effBind('n', 4, typed(stTy(Int.value), stRefReadApp(loc('nRef', 1))),
      new Branch([new Pair(new PrimOp(new Op2(new OpIntOrd(OpGte.value), loc('n', 4), loc('lim', 0))), effPure(litB(false)))],
        typed(stTy(BoolTy.value), stRefReadApp(loc('flagRef', 2))))),
    effBind('n', 5, typed(stTy(Int.value), stRefReadApp(loc('nRef', 1))),
    effBind('_', 6, refWrite(loc('nRef', 1), new PrimOp(new Op2(new OpIntNum(OpAdd.value), loc('n', 5), litI(1)))),
      new Branch([new Pair(new PrimOp(new Op2(new OpIntOrd(OpGte.value), new PrimOp(new Op2(new OpIntNum(OpAdd.value), loc('n', 5), litI(1))), litI(4))),
        refWrite(loc('flagRef', 2), litB(false)))],
        effPure(PrimUndefined.value))))),
    typed(stTy(Int.value), stRefReadApp(loc('nRef', 1)))))))
));

// 10. Regression for E0308: EffectBind leaves ending in scalar STRef.read across
//     Int, Boolean, Number, Char (PrimEffect and App forms) + Effect.Ref.read + untilE.
const bindScalarLeavesPrimTy = new Func([BoolTy.value, Int.value, NumTy.value, CharTy.value], NumTy.value);
const bindScalarLeavesPrim = typed(bindScalarLeavesPrimTy, new Abs([p('pick', 0), p('i0', 1), p('f0', 2), p('c0', 3)], stRun(
  effBind('iRef', 4, typed(stTy(stRefTy(Int.value)), refNew(loc('i0', 1))),
  effBind('fRef', 5, typed(stTy(stRefTy(NumTy.value)), refNew(loc('f0', 2))),
  effBind('cRef', 6, typed(stTy(stRefTy(CharTy.value)), refNew(loc('c0', 3))),
  effBind('bRef', 7, typed(stTy(stRefTy(BoolTy.value)), refNew(loc('pick', 0))),
  effBind('iv', 8,
    effBind('b', 9, typed(stTy(BoolTy.value), refRead(loc('bRef', 7))),
      new Branch([new Pair(loc('b', 9), effPure(litI(100)))], typed(stTy(Int.value), refRead(loc('iRef', 4))))),
  effBind('fv', 10,
    effBind('b', 11, typed(stTy(BoolTy.value), refRead(loc('bRef', 7))),
      new Branch([new Pair(loc('b', 11), effPure(litN(2.5)))], typed(stTy(NumTy.value), refRead(loc('fRef', 5))))),
  effBind('cv', 12,
    effBind('b', 13, typed(stTy(BoolTy.value), refRead(loc('bRef', 7))),
      new Branch([new Pair(loc('b', 13), effPure(litC('Z')))], typed(stTy(CharTy.value), refRead(loc('cRef', 6))))),
  effBind('bv', 14,
    effBind('n', 15, typed(stTy(Int.value), refRead(loc('iRef', 4))),
      new Branch([new Pair(new PrimOp(new Op2(new OpIntOrd(OpLt.value), loc('n', 15), litI(0))), effPure(litB(false)))],
        typed(stTy(BoolTy.value), refRead(loc('bRef', 7))))),
    effPure(new Branch(
      [new Pair(loc('bv', 14), loc('fv', 10))],
      new Branch(
        [new Pair(new PrimOp(new Op2(new OpIntOrd(OpGt.value), loc('iv', 8), litI(0))), loc('fv', 10))],
        new Branch(
          [new Pair(new PrimOp(new Op1(OpBooleanNot.value, loc('bv', 14))), loc('fv', 10))],
          litN(0.0))))))))))))))
));

const bindScalarLeavesAppTy = new Func([BoolTy.value, Int.value, NumTy.value, CharTy.value], CharTy.value);
const bindScalarLeavesApp = typed(bindScalarLeavesAppTy, new Abs([p('pick', 0), p('i0', 1), p('f0', 2), p('c0', 3)], stRun(
  effBind('iRef', 4, typed(stTy(stRefTy(Int.value)), refNew(loc('i0', 1))),
  effBind('fRef', 5, typed(stTy(stRefTy(NumTy.value)), refNew(loc('f0', 2))),
  effBind('cRef', 6, typed(stTy(stRefTy(CharTy.value)), refNew(loc('c0', 3))),
  effBind('bRef', 7, typed(stTy(stRefTy(BoolTy.value)), refNew(loc('pick', 0))),
  effBind('iv', 8,
    effBind('b', 9, typed(stTy(BoolTy.value), stRefReadApp(loc('bRef', 7))),
      new Branch([new Pair(loc('b', 9), effPure(litI(100)))], typed(stTy(Int.value), stRefReadApp(loc('iRef', 4))))),
  effBind('fv', 10,
    effBind('b', 11, typed(stTy(BoolTy.value), stRefReadApp(loc('bRef', 7))),
      new Branch([new Pair(loc('b', 11), effPure(litN(2.5)))], typed(stTy(NumTy.value), stRefReadApp(loc('fRef', 5))))),
  effBind('cv', 12,
    effBind('b', 13, typed(stTy(BoolTy.value), stRefReadApp(loc('bRef', 7))),
      new Branch([new Pair(loc('b', 13), effPure(litC('Z')))], typed(stTy(CharTy.value), stRefReadApp(loc('cRef', 6))))),
  effBind('bv', 14,
    effBind('n', 15, typed(stTy(Int.value), stRefReadApp(loc('iRef', 4))),
      new Branch([new Pair(new PrimOp(new Op2(new OpIntOrd(OpLt.value), loc('n', 15), litI(0))), effPure(litB(false)))],
        typed(stTy(BoolTy.value), stRefReadApp(loc('bRef', 7))))),
    effPure(new Branch(
      [new Pair(new PrimOp(new Op2(new OpIntOrd(OpGt.value), loc('iv', 8), litI(0))), loc('cv', 12))],
      loc('cv', 12))))))))))))
));

// 11. Effect.Ref.read leaves (App form) for Int/Boolean/Number/Char + Effect.untilE
const effRefScalarLeavesTy = new Func([BoolTy.value, Int.value, NumTy.value, CharTy.value], effTy(Int.value));
const effRefScalarLeaves = typed(effRefScalarLeavesTy, new Abs([p('pick', 0), p('i0', 1), p('f0', 2), p('c0', 3)], effDefer(
  effBind('iRef', 4, typed(effTy(refTy(Int.value)), effRefNew(loc('i0', 1))),
  effBind('fRef', 5, typed(effTy(refTy(NumTy.value)), effRefNew(loc('f0', 2))),
  effBind('cRef', 6, typed(effTy(refTy(CharTy.value)), effRefNew(loc('c0', 3))),
  effBind('bRef', 7, typed(effTy(refTy(BoolTy.value)), effRefNew(loc('pick', 0))),
  effBind('_', 8, effUntil(
    effBind('n', 9, typed(effTy(Int.value), effRefReadApp(loc('iRef', 4))),
      new Branch([new Pair(new PrimOp(new Op2(new OpIntOrd(OpGte.value), loc('n', 9), litI(5))), effPure(litB(true)))],
        effBind('_', 10, effRefWriteApp(new PrimOp(new Op2(new OpIntNum(OpAdd.value), loc('n', 9), litI(1))), loc('iRef', 4)),
          typed(effTy(BoolTy.value), effRefReadApp(loc('bRef', 7))))))),
  effBind('iv', 11,
    effBind('b', 12, typed(effTy(BoolTy.value), effRefReadApp(loc('bRef', 7))),
      new Branch([new Pair(loc('b', 12), effPure(litI(77)))], typed(effTy(Int.value), effRefReadApp(loc('iRef', 4))))),
  effBind('fv', 13,
    effBind('b', 14, typed(effTy(BoolTy.value), effRefReadApp(loc('bRef', 7))),
      new Branch([new Pair(loc('b', 14), effPure(litN(1.5)))], typed(effTy(NumTy.value), effRefReadApp(loc('fRef', 5))))),
  effBind('cv', 15,
    effBind('b', 16, typed(effTy(BoolTy.value), effRefReadApp(loc('bRef', 7))),
      new Branch([new Pair(loc('b', 16), effPure(litC('K')))], typed(effTy(CharTy.value), effRefReadApp(loc('cRef', 6))))),
    effPure(loc('iv', 11)))))))))))
));

// 12. STWorker ending in scalar ST.while + EffectBind scalar STRef.read leaf
const workerWithRefLeafTy = new Func([stArrTy(Int.value), Int.value], stTy(Int.value));
const workerWithRefLeaf = typed(workerWithRefLeafTy, new Abs([p('arr', 0), p('lim', 1)], effDefer(
  effBind('iRef', 2, typed(stTy(stRefTy(Int.value)), refNew(litI(0))),
  effBind('okRef', 3, typed(stTy(stRefTy(BoolTy.value)), refNew(litB(true))),
  effBind('accRef', 4, typed(stTy(stRefTy(Int.value)), refNew(litI(0))),
  effBind('_', 5, stWhile(
    effBind('i', 6, typed(stTy(Int.value), refRead(loc('iRef', 2))),
      new Branch([new Pair(new PrimOp(new Op2(new OpIntOrd(OpGte.value), loc('i', 6), loc('lim', 1))), effPure(litB(false)))],
        typed(stTy(BoolTy.value), refRead(loc('okRef', 3))))),
    effBind('i', 7, typed(stTy(Int.value), refRead(loc('iRef', 2))),
    effBind('x', 8, typed(stTy(Int.value), pPeekImpl(loc('i', 7), loc('arr', 0))),
    effBind('cur', 9, typed(stTy(Int.value), refRead(loc('accRef', 4))),
    effBind('_', 10, refWrite(loc('accRef', 4), new PrimOp(new Op2(new OpIntNum(OpAdd.value), loc('cur', 9), loc('x', 8)))),
    effBind('_', 11, refWrite(loc('iRef', 2), new PrimOp(new Op2(new OpIntNum(OpAdd.value), loc('i', 7), litI(1)))),
      new Branch([new Pair(new PrimOp(new Op2(new OpIntOrd(OpGte.value), loc('x', 8), litI(10))),
        refWrite(loc('okRef', 3), litB(false)))],
        effPure(PrimUndefined.value)))))))),
  effBind('res', 12,
    effBind('ok', 13, typed(stTy(BoolTy.value), refRead(loc('okRef', 3))),
      new Branch([new Pair(loc('ok', 13), effPure(litI(-1)))], typed(stTy(Int.value), refRead(loc('accRef', 4))))),
    effPure(loc('res', 12))))))))
));

const runWorkerWithRefLeafTy = new Func([Int.value], Int.value);
const runWorkerWithRefLeaf = typed(runWorkerWithRefLeafTy, new Abs([p('lim', 0)], stRun(
  effBind('arr', 1, typed(stTy(stArrTy(Int.value)), stThaw(typed(new ArrayTy(Int.value), new Lit(new LitArray([litI(2), litI(3), litI(10), litI(99)]))))),
    typed(stTy(Int.value), app(v(M, 'workerWithRefLeaf'), [loc('arr', 1), loc('lim', 0)])))
)));

const arities = mapFromFoldable(ordString)(foldableArray)([
  new Tuple(`${M}_walkChain`, walkChainTy),
  new Tuple(`${M}_runIntChain`, runIntChainTy),
  new Tuple(`${M}_runNumPartial`, runNumPartialTy),
  new Tuple(`${M}_runBoolChar`, runBoolCharTy),
  new Tuple(`${M}_runBoxedTypes`, runBoxedTypesTy),
  new Tuple(`${M}_pokeThenPeekTwo`, pokeThenPeekTwoTy),
  new Tuple(`${M}_runAliased`, runAliasedTy),
  new Tuple(`${M}_escapingBoolRef`, escapingBoolRefTy),
  new Tuple(`${M}_peekOobLocal`, peekOobLocalTy),
  new Tuple(`${M}_pokeOobLocal`, pokeOobLocalTy),
  new Tuple(`${M}_peekFallback`, peekFallbackTy),
  new Tuple(`${M}_whileBranchPrimLeaf`, whileBranchPrimLeafTy),
  new Tuple(`${M}_whileBranchAppLeaf`, whileBranchAppLeafTy),
  new Tuple(`${M}_bindScalarLeavesPrim`, bindScalarLeavesPrimTy),
  new Tuple(`${M}_bindScalarLeavesApp`, bindScalarLeavesAppTy),
  new Tuple(`${M}_effRefScalarLeaves`, effRefScalarLeavesTy),
  new Tuple(`${M}_workerWithRefLeaf`, workerWithRefLeafTy),
  new Tuple(`${M}_runWorkerWithRefLeaf`, runWorkerWithRefLeafTy),
  new Tuple(`${M}_Item`, new Func([Int.value, StrTy.value], itemTy)),
]);

const modCode = codegenModuleWithLayouts(emptyMap)({
  threaded: false,
  moduleValues: emptySet,
  moduleExports: emptySet,
  fieldRenames: emptyMap,
  knownRecordShapes: emptySet,
  jsonSchemas: false,
  jsonLayouts: false,
  jsonArrays: false,
  uncurriedFns: emptySet,
  externalStrBorrowFns: emptyMap,
})(emptySet)(arities)(emptyMap)({
  name: M,
  dataDecls: [{
    name: 'Item',
    vars: [],
    constructors: [{ name: 'Item', fields: [Int.value, StrTy.value] }],
  }],
  classDecls: [],
})({
  name: M,
  foreign: emptySet,
  bindings: [{
    recursive: false,
    bindings: [
      new Tuple('walkChain', walkChain),
      new Tuple('runIntChain', runIntChain),
      new Tuple('runNumPartial', runNumPartial),
      new Tuple('runBoolChar', runBoolChar),
      new Tuple('runBoxedTypes', runBoxedTypes),
      new Tuple('pokeThenPeekTwo', pokeThenPeekTwo),
      new Tuple('runAliased', runAliased),
      new Tuple('escapingBoolRef', escapingBoolRef),
      new Tuple('peekOobLocal', peekOobLocal),
      new Tuple('pokeOobLocal', pokeOobLocal),
      new Tuple('peekFallback', peekFallback),
      new Tuple('whileBranchPrimLeaf', whileBranchPrimLeaf),
      new Tuple('whileBranchAppLeaf', whileBranchAppLeaf),
      new Tuple('bindScalarLeavesPrim', bindScalarLeavesPrim),
      new Tuple('bindScalarLeavesApp', bindScalarLeavesApp),
      new Tuple('effRefScalarLeaves', effRefScalarLeaves),
      new Tuple('workerWithRefLeaf', workerWithRefLeaf),
      new Tuple('runWorkerWithRefLeaf', runWorkerWithRefLeaf),
    ],
  }],
});

const sliceFn = (name, nextName) => {
  const start = modCode.indexOf(`pub fn ${M}_${name}`);
  assert.notEqual(start, -1, `missing generated function ${M}_${name}`);
  const end = nextName ? modCode.indexOf(`pub fn ${M}_${nextName}`, start) : modCode.length;
  return modCode.slice(start, end === -1 ? modCode.length : end);
};

test('structural codegen assertions for ST.Partial direct indexing, BCE, STWorker, and scalar STRef', () => {
  const walkSt = sliceFn('walkChain__st', 'walkChain__eff');
  assert.match(walkSt, /&'__st \[i32\]/, 'walkChain__st must take read-only &[i32] slice');
  assert.match(walkSt, /let mut __purust_lref_purs_local_3: i64 = 0;/, 'bestLenRef must scalarize to i64');
  assert.match(walkSt, /let mut __purust_lref_purs_local_4: i64 = purs_local_1;/, 'candRef must scalarize to i64 even when written from ST.Partial.peek');
  assert.match(walkSt, /let mut __purust_lref_purs_local_6: bool = false;/, 'stopRef must scalarize to native bool');
  assert.doesNotMatch(walkSt, /call_func2|Data_Array_ST_Partial_peekImpl/, 'walkChain__st must not invoke closure or dynamic peekImpl');
  assert.doesNotMatch(walkSt, /\.unwrap_bool\(\)/, 'ST.while condition reading scalar STRefs must not box/unbox bool');

  const runInt = sliceFn('runIntChain', 'runNumPartial');
  assert.match(runInt, /__cl_st_purs_local_1/, 'ST.for with ST.Partial.pokeImpl must emit hoisted slice BCE');
  assert.match(runInt, /walkChain__st\(&__purust_starr_vec_purs_local_1\[\.\.\]/, 'runIntChain must call specialized walkChain__st directly');
  assert.doesNotMatch(runInt, /call_func2|call_func3/, 'local ST.Partial ops must not dispatch through dynamic call_func');

  const runNum = sliceFn('runNumPartial', 'runBoolChar');
  assert.match(runNum, /std::vec::Vec<f64>/, 'Number STArray must unbox to Vec<f64>');
  assert.match(runNum, /let mut __purust_lref_purs_local_4: f64/, 'Number STRef must scalarize to native f64');
  assert.doesNotMatch(runNum, /call_func2|call_func3|Data_Array_ST_Partial_peekImpl|Data_Array_ST_Partial_pokeImpl/, 'both peekImpl/pokeImpl and dict peek/poke must lower directly on local Vec<f64>');

  const runBC = sliceFn('runBoolChar', 'runBoxedTypes');
  assert.match(runBC, /let mut __purust_lref_purs_local_4: bool/, 'Boolean STRef must scalarize to bool');
  assert.match(runBC, /let mut __purust_lref_purs_local_5: char/, 'Char STRef must scalarize to char');
  assert.match(runBC, /while __purust_lref_purs_local_4 \{/, 'direct bool STRef in ST.while must loop on raw bool');

  const esc = sliceFn('escapingBoolRef__eff', 'escapingBoolRef(');
  assert.match(esc, /Control_Monad_ST_Internal_new_now/, 'escaping STRef Boolean must NOT scalarize');

  const whilePrim = sliceFn('whileBranchPrimLeaf', 'whileBranchAppLeaf');
  assert.doesNotMatch(whilePrim, /\.unwrap_bool\(\)/, 'ST.while branching to PrimEffect STRef.read must emit raw bool without unwrap_bool');
  assert.match(whilePrim, /while \{[\s\S]*?else \{\s*__purust_lref_purs_local_2\s*\}/, 'ST.while PrimEffect STRef.read leaf must emit raw bool local');

  const whileApp = sliceFn('whileBranchAppLeaf', 'bindScalarLeavesPrim');
  assert.doesNotMatch(whileApp, /\.unwrap_bool\(\)/, 'ST.while branching to App STRef.read must emit raw bool without unwrap_bool');
  assert.match(whileApp, /while \{[\s\S]*?else \{\s*__purust_lref_purs_local_2\s*\}/, 'ST.while App STRef.read leaf must emit raw bool local');

  const bindPrim = sliceFn('bindScalarLeavesPrim', 'bindScalarLeavesApp');
  assert.match(bindPrim, /let mut purs_local_8: i64 = (?:\{|if )[\s\S]*?else \{\s*__purust_lref_purs_local_4\s*\}/, 'EffectBind Int STRef.read leaf (PrimEffect) must emit raw i64');
  assert.match(bindPrim, /let mut purs_local_10: f64 = (?:\{|if )[\s\S]*?else \{\s*__purust_lref_purs_local_5\s*\}/, 'EffectBind Number STRef.read leaf (PrimEffect) must emit raw f64');
  assert.match(bindPrim, /let _ = (?:\{|if )[\s\S]*?'Z'[\s\S]*?else \{\s*__purust_lref_purs_local_6\s*\}/, 'EffectBind Char STRef.read leaf (PrimEffect) must emit raw char');
  assert.match(bindPrim, /let mut purs_local_14: bool = (?:\{|if )[\s\S]*?else \{\s*__purust_lref_purs_local_7\s*\}/, 'EffectBind Bool STRef.read leaf (PrimEffect) must emit raw bool');

  const bindApp = sliceFn('bindScalarLeavesApp', 'effRefScalarLeaves');
  assert.match(bindApp, /let mut purs_local_8: i64 = (?:\{|if )[\s\S]*?else \{\s*__purust_lref_purs_local_4\s*\}/, 'EffectBind Int STRef.read leaf (App) must emit raw i64');
  assert.match(bindApp, /let _ = (?:\{|if )[\s\S]*?2\.5[\s\S]*?else \{\s*__purust_lref_purs_local_5\s*\}/, 'EffectBind Number STRef.read leaf (App) must emit raw f64');
  assert.match(bindApp, /let mut purs_local_12: char = (?:\{|if )[\s\S]*?else \{\s*__purust_lref_purs_local_6\s*\}/, 'EffectBind Char STRef.read leaf (App) must emit raw char');
  assert.match(bindApp, /let _ = (?:\{|if )[\s\S]*?false[\s\S]*?else \{\s*__purust_lref_purs_local_7\s*\}/, 'EffectBind Bool STRef.read leaf (App) must emit raw bool');

  const workerSt = sliceFn('workerWithRefLeaf__st', 'workerWithRefLeaf__eff');
  assert.match(workerSt, /&'__st \[i32\]/, 'workerWithRefLeaf__st must specialize &[i32]');
  assert.doesNotMatch(workerSt, /\.unwrap_bool\(\)/, 'STWorker with ST.while must not box/unbox bool');
  assert.match(workerSt, /while \{[\s\S]*?else \{\s*__purust_lref_purs_local_3\s*\}/, 'STWorker while condition STRef.read leaf must emit raw bool');
  assert.match(workerSt, /let mut purs_local_12: i64 = (?:\{|if )[\s\S]*?else \{\s*__purust_lref_purs_local_4\s*\}/, 'STWorker EffectBind Int STRef.read leaf must emit raw i64');
});

const root = fileURLToPath(new URL('../../', import.meta.url));
const runtime = join(root, 'runtime/perceus_ptr/src/lib.rs');

function buildAndRun(threaded) {
  const preludeRaw = codegenPreludeWithRenamesAndLayouts(emptyMap)(emptyMap)(['k,v']);
  const prelude = threaded ? threadedPrelude(preludeRaw) : preludeRaw;
  const body = threaded ? threadedRust(modCode) : modCode;
  const rc = threaded ? 'std::sync::Arc' : 'std::rc::Rc';

  const src = `${prelude}
extern crate self as purust_core;
#[path = ${JSON.stringify(runtime)}] mod perceus_ptr;

mod Purs_Control_Monad_ST_Internal {
    use purust_core::*;
    use crate::perceus_ptr::CellLock;
    pub struct STRefCell(pub CellLock<crate::UnknownType>);
    pub fn Control_Monad_ST_Internal_new_now(v: crate::UnknownType) -> crate::UnknownType {
        crate::Value::Class(${rc}::new(STRefCell(CellLock::new(v))))
    }
    pub fn Control_Monad_ST_Internal_read_ref_now(r: &crate::UnknownType) -> crate::UnknownType {
        r.unwrap_class::<STRefCell>().0.lock().clone()
    }
    pub fn Control_Monad_ST_Internal_write_ref_now(v: crate::UnknownType, r: &crate::UnknownType) -> crate::UnknownType {
        *r.unwrap_class::<STRefCell>().0.lock() = v.clone();
        v
    }
    pub fn Control_Monad_ST_Internal_read_int_ref_now(r: &crate::UnknownType) -> i64 { Control_Monad_ST_Internal_read_ref_now(r).into_int() }
    pub fn Control_Monad_ST_Internal_read_number_ref_now(r: &crate::UnknownType) -> f64 { Control_Monad_ST_Internal_read_ref_now(r).into_number() }
    pub fn Control_Monad_ST_Internal_read_bool_ref_now(r: &crate::UnknownType) -> bool { Control_Monad_ST_Internal_read_ref_now(r).into_bool() }
    pub fn Control_Monad_ST_Internal_read_char_ref_now(r: &crate::UnknownType) -> char { Control_Monad_ST_Internal_read_ref_now(r).into_char() }
    pub fn Control_Monad_ST_Internal_write_int_ref_unit(v: i64, r: &crate::UnknownType) { Control_Monad_ST_Internal_write_ref_now(crate::mk_int(v), r).drop_fast(); }
    pub fn Control_Monad_ST_Internal_write_number_ref_unit(v: f64, r: &crate::UnknownType) { Control_Monad_ST_Internal_write_ref_now(crate::mk_number(v), r).drop_fast(); }
    pub fn Control_Monad_ST_Internal_write_bool_ref_unit(v: bool, r: &crate::UnknownType) { Control_Monad_ST_Internal_write_ref_now(crate::mk_bool(v), r).drop_fast(); }
    pub fn Control_Monad_ST_Internal_write_char_ref_unit(v: char, r: &crate::UnknownType) { Control_Monad_ST_Internal_write_ref_now(crate::mk_char(v), r).drop_fast(); }
    pub fn Control_Monad_ST_Internal_run(act: crate::UnknownType) -> crate::UnknownType {
        act.unwrap_func1()(crate::Value::Unit)
    }
}

mod Purs_Data_Array_ST {
    use purust_core::*;
    pub enum PurustSTBuf {
        Empty,
        Int32s(perceus_ptr::PerceusPtr<Vec<i32>>),
        Numbers(perceus_ptr::PerceusPtr<Vec<f64>>),
        Bools(perceus_ptr::PerceusPtr<Vec<bool>>),
        Boxed(perceus_ptr::PerceusPtr<Vec<crate::UnknownType>>),
    }
    impl PurustSTBuf {
        pub fn get(&self, i: usize) -> Option<crate::UnknownType> {
            match self {
                PurustSTBuf::Empty => None,
                PurustSTBuf::Int32s(v) => v.get(i).map(|&x| crate::mk_int(x as i64)),
                PurustSTBuf::Numbers(v) => v.get(i).map(|&x| crate::mk_number(x)),
                PurustSTBuf::Bools(v) => v.get(i).map(|&x| crate::mk_bool(x)),
                PurustSTBuf::Boxed(v) => v.get(i).cloned(),
            }
        }
        pub fn set(&mut self, i: usize, val: crate::UnknownType) -> bool {
            match self {
                PurustSTBuf::Empty => false,
                PurustSTBuf::Int32s(v) => {
                    let s = perceus_ptr::PerceusPtr::make_mut(v);
                    if i < s.len() { s[i] = val.into_int() as i32; true } else { false }
                }
                PurustSTBuf::Numbers(v) => {
                    let s = perceus_ptr::PerceusPtr::make_mut(v);
                    if i < s.len() { s[i] = val.into_number(); true } else { false }
                }
                PurustSTBuf::Bools(v) => {
                    let s = perceus_ptr::PerceusPtr::make_mut(v);
                    if i < s.len() { s[i] = val.into_bool(); true } else { false }
                }
                PurustSTBuf::Boxed(v) => {
                    let s = perceus_ptr::PerceusPtr::make_mut(v);
                    if i < s.len() { s[i] = val; true } else { false }
                }
            }
        }
        pub fn as_slice_bytes(&self) -> Option<&[u8]> { None }
        pub fn as_slice_int32s(&self) -> Option<&[i32]> { match self { PurustSTBuf::Empty => Some(&[][..]), PurustSTBuf::Int32s(v) => Some(v.as_slice()), _ => None } }
        pub fn ensure_slice_int32s(&mut self) -> Option<&[i32]> { self.as_slice_int32s() }
        pub fn try_mut_bytes(&mut self) -> Option<&mut Vec<u8>> { None }
        pub fn try_mut_int32s_or_empty(&mut self) -> Option<&mut Vec<i32>> { self.ensure_mut_int32s() }
        pub fn as_slice_numbers(&self) -> Option<&[f64]> { match self { PurustSTBuf::Empty => Some(&[][..]), PurustSTBuf::Numbers(v) => Some(v.as_slice()), _ => None } }
        pub fn as_slice_bools(&self) -> Option<&[bool]> { match self { PurustSTBuf::Empty => Some(&[][..]), PurustSTBuf::Bools(v) => Some(v.as_slice()), _ => None } }
        pub fn as_slice_boxed(&self) -> Option<&[crate::UnknownType]> { match self { PurustSTBuf::Empty => Some(&[][..]), PurustSTBuf::Boxed(v) => Some(v.as_slice()), _ => None } }
        pub fn ensure_mut_int32s(&mut self) -> Option<&mut Vec<i32>> { if matches!(self, PurustSTBuf::Empty) { *self = PurustSTBuf::Int32s(perceus_ptr::PerceusPtr::new(Vec::new())); } match self { PurustSTBuf::Int32s(v) => Some(perceus_ptr::PerceusPtr::make_mut(v)), _ => None } }
        pub fn ensure_mut_numbers(&mut self) -> Option<&mut Vec<f64>> { if matches!(self, PurustSTBuf::Empty) { *self = PurustSTBuf::Numbers(perceus_ptr::PerceusPtr::new(Vec::new())); } match self { PurustSTBuf::Numbers(v) => Some(perceus_ptr::PerceusPtr::make_mut(v)), _ => None } }
        pub fn ensure_mut_bools(&mut self) -> Option<&mut Vec<bool>> { if matches!(self, PurustSTBuf::Empty) { *self = PurustSTBuf::Bools(perceus_ptr::PerceusPtr::new(Vec::new())); } match self { PurustSTBuf::Bools(v) => Some(perceus_ptr::PerceusPtr::make_mut(v)), _ => None } }
        pub fn ensure_mut_boxed(&mut self) -> Option<&mut Vec<crate::UnknownType>> { if matches!(self, PurustSTBuf::Empty) { *self = PurustSTBuf::Boxed(perceus_ptr::PerceusPtr::new(Vec::new())); } match self { PurustSTBuf::Boxed(v) => Some(perceus_ptr::PerceusPtr::make_mut(v)), _ => None } }
    }
    pub struct STArrCell(pub crate::perceus_ptr::CellLock<PurustSTBuf>);
    pub fn purust_st_array(v: &crate::UnknownType) -> &crate::perceus_ptr::CellLock<PurustSTBuf> {
        &v.unwrap_class::<STArrCell>().0
    }
    pub fn Data_Array_ST_thaw_now(arr: crate::UnknownType) -> crate::UnknownType {
        let buf = match arr {
            crate::Value::Int32Array(p) => PurustSTBuf::Int32s(perceus_ptr::PerceusPtr::new(p.as_ref().clone())),
            _ => PurustSTBuf::Boxed(perceus_ptr::PerceusPtr::new(arr.array_iter().collect())),
        };
        crate::Value::Class(${rc}::new(STArrCell(crate::perceus_ptr::CellLock::new(buf))))
    }
}

mod Purs_Data_Array_ST_Partial {
    use super::Purs_Data_Array_ST;
    #[inline] pub fn Data_Array_ST_Partial_peek_ref_now(i: i64, a: &crate::UnknownType) -> crate::UnknownType {
        let __i = usize::try_from(i).expect("Partial STArray.peek: negative index");
        Purs_Data_Array_ST::purust_st_array(a).lock().get(__i).expect("Partial STArray.peek: index out of bounds")
    }
    #[inline] pub fn Data_Array_ST_Partial_peek_dict_ref_now(_d: crate::UnknownType, i: i64, a: &crate::UnknownType) -> crate::UnknownType {
        Data_Array_ST_Partial_peek_ref_now(i, a)
    }
    #[inline] pub fn Data_Array_ST_Partial_poke_ref_now(i: i64, v: crate::UnknownType, a: &crate::UnknownType) -> crate::UnknownType {
        let __i = usize::try_from(i).expect("Partial STArray.poke: negative index");
        if !Purs_Data_Array_ST::purust_st_array(a).lock().set(__i, v) {
            panic!("Partial STArray.poke: index out of bounds");
        }
        crate::Value::Unit
    }
    #[inline] pub fn Data_Array_ST_Partial_poke_dict_ref_now(_d: crate::UnknownType, i: i64, v: crate::UnknownType, a: &crate::UnknownType) -> crate::UnknownType {
        Data_Array_ST_Partial_poke_ref_now(i, v, a)
    }
}

mod Purs_Data_Array {
    use purust_core::*;
    pub fn Data_Array_replicateImpl() -> crate::UnknownType {
        crate::Value::Func2(purust_core::Func2::Static(|n, v| {
            let cnt = n.into_int().max(0) as usize;
            if let crate::Value::Int(iv) = v {
                crate::mk_int32_array(vec![iv as i32; cnt])
            } else {
                crate::mk_array(vec![v; cnt])
            }
        }))
    }
}

use Purs_Control_Monad_ST_Internal::*;
use Purs_Data_Array::*;

${body}

fn main() {
    // 1 & 2. Int ST.Partial + ST.for BCE + STWorker + ST.while scalar refs
    assert_eq!(${M}_runIntChain(6), 7 + 6);
    assert_eq!(${M}_runIntChain(2), 3 + 6);
    assert_eq!(${M}_runIntChain(-1), 0 + 6);

    // 3. Number ST.Partial + Number STRef IEEE-754 edge cases
    assert_eq!(${M}_runNumPartial(1.5, 2.25, 0.5), 4.25);
    let neg_zero = ${M}_runNumPartial(-0.0, -0.0, -0.0);
    assert_eq!(neg_zero.to_bits(), (-0.0_f64).to_bits(), "-0.0 sign bit must be preserved");
    assert!(${M}_runNumPartial(f64::NAN, 1.0, 2.0).is_nan(), "NaN must propagate");
    assert!(${M}_runNumPartial(f64::INFINITY, 1.0, f64::NEG_INFINITY).is_nan(), "Inf + -Inf = NaN");
    assert_eq!(${M}_runNumPartial(f64::INFINITY, 1.0, 2.0), f64::INFINITY);
    // Non-associativity: ((1e16 + 1.0) + -1e16) == 0.0, whereas (1e16 + (1.0 + -1e16)) != 0.0
    assert_eq!(${M}_runNumPartial(1e16, 1.0, -1e16), 0.0);
    assert_eq!(${M}_runNumPartial(1e16, -1e16, 1.0), 1.0);

    // 4. Boolean STArray + Boolean STRef + Char STRef (incl. astral Unicode)
    assert_eq!(${M}_runBoolChar(true, 'a', '🦀'), '🦀');
    assert_eq!(${M}_runBoolChar(false, 'λ', 'Z'), 'λ');

    // 5. Boxed String / Record / ADT through ST.Partial + STRef
    let rec = purust_core::Record_k_v::into_value(Record_k_v {
        k: Some(crate::mk_int(1)),
        v: Some(crate::mk_number(0.5)),
    });
    let it = ${rc}::new(Item::Item(1, purust_core::PursString::from_static("init")));
    assert_eq!(${M}_runBoxedTypes(purust_core::PursString::from_static("s0"), rec, it).as_str(), "ok");

    // 6. Aliasing fallback: passing same STArray to two params observes mutation safely
    assert_eq!(${M}_runAliased(12345), 12345);
    assert_eq!(${M}_runAliased(i32::MIN as i64), i32::MIN as i64);

    // 7. Escaping STRef Boolean executes via heap STRefCell
    let esc_ref = ${M}_escapingBoolRef__eff(true);
    assert_eq!(Purs_Control_Monad_ST_Internal::Control_Monad_ST_Internal_read_ref_now(&esc_ref).into_bool(), false);

    // 8. Exact OOB & negative index panics (local Vec + fallback ref_now)
    let p1 = std::panic::catch_unwind(|| ${M}_peekOobLocal(-1));
    assert!(p1.is_err());
    let p2 = std::panic::catch_unwind(|| ${M}_peekOobLocal(2));
    assert!(p2.is_err());
    let p3 = std::panic::catch_unwind(|| ${M}_pokeOobLocal(-1));
    assert!(p3.is_err());
    let p4 = std::panic::catch_unwind(|| ${M}_pokeOobLocal(2));
    assert!(p4.is_err());
    let arr_val = Purs_Data_Array_ST::Data_Array_ST_thaw_now(crate::mk_int32_array(vec![11, 22]));
    assert_eq!(${M}_peekFallback__eff(arr_val.clone(), 1).into_int(), 22);
    let p5 = std::panic::catch_unwind(std::panic::AssertUnwindSafe(|| ${M}_peekFallback__eff(arr_val.clone(), 5)));
    assert!(p5.is_err());
    let p6 = std::panic::catch_unwind(std::panic::AssertUnwindSafe(|| ${M}_peekFallback__eff(arr_val, -2)));
    assert!(p6.is_err());

    // 9. E0308 regression: ST.while branching to scalar STRef.read (PrimEffect & App)
    assert_eq!(${M}_whileBranchPrimLeaf(10), 3);
    assert_eq!(${M}_whileBranchPrimLeaf(2), 2);
    assert_eq!(${M}_whileBranchAppLeaf(10), 4);
    assert_eq!(${M}_whileBranchAppLeaf(1), 1);

    // 10. E0308 regression: EffectBind leaves ending in scalar STRef.read (Int/Bool/Number/Char)
    assert_eq!(${M}_bindScalarLeavesPrim(false, 7, 1.25, 'a'), 1.25);
    assert_eq!(${M}_bindScalarLeavesPrim(true, 7, 1.25, 'a'), 2.5);
    let nz = ${M}_bindScalarLeavesPrim(false, 7, -0.0, 'a');
    assert_eq!(nz.to_bits(), (-0.0_f64).to_bits(), "-0.0 preserved through scalar STRef leaf");
    assert!(${M}_bindScalarLeavesPrim(false, 7, f64::NAN, 'a').is_nan(), "NaN preserved through scalar STRef leaf");
    assert_eq!(${M}_bindScalarLeavesPrim(false, 7, f64::NEG_INFINITY, 'a'), f64::NEG_INFINITY);
    assert_eq!(${M}_bindScalarLeavesApp(false, 7, 1.25, '🦀'), '🦀');
    assert_eq!(${M}_bindScalarLeavesApp(true, 7, 1.25, '🦀'), 'Z');

    // 11. Effect.Ref.read leaves + Effect.untilE
    assert_eq!(${M}_effRefScalarLeaves__eff(false, 0, 3.5, 'q').into_int(), 5);
    assert_eq!(${M}_effRefScalarLeaves__eff(true, 0, 3.5, 'q').into_int(), 77);

    // 12. STWorker with ST.while + EffectBind STRef.read leaves
    assert_eq!(${M}_runWorkerWithRefLeaf(4), 15);
    assert_eq!(${M}_runWorkerWithRefLeaf(2), -1);
}
`;

  const dir = mkdtempSync(join(tmpdir(), 'purust-st-partial-'));
  try {
    const rsPath = join(dir, 'main.rs');
    const binPath = join(dir, 'main');
    writeFileSync(rsPath, src, 'utf8');
    const comp = spawnSync('rustc', [
      '--edition=2021', '-O', '-A', 'warnings',
      ...(threaded ? ['--cfg', 'feature="threaded"'] : []),
      rsPath, '-o', binPath,
    ], {
      encoding: 'utf8',
    });
    assert.equal(comp.status, 0, `rustc (${threaded ? 'Arc' : 'Rc'}) failed:\n${comp.stderr}\n--- GENERATED ---\nuse Purs_Control_Monad_ST_Internal::*;
use Purs_Data_Array::*;

${body}`);
    const run = spawnSync(binPath, { encoding: 'utf8' });
    assert.equal(run.status, 0, `binary (${threaded ? 'Arc' : 'Rc'}) failed:\n${run.stderr}`);
  } finally {
    rmSync(dir, { recursive: true, force: true });
  }
}

test('ST.Partial + scalar STRef multi-type & aliasing regressions pass in Rc mode', () => {
  buildAndRun(false);
});

test('ST.Partial + scalar STRef multi-type & aliasing regressions pass in Arc (--threaded) mode', () => {
  buildAndRun(true);
});
