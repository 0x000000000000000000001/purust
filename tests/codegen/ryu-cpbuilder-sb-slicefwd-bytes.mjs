// Regression tests for:
// 1. Fast Ryu float formatting (purust_write_number_ptr direct write, chunked u32 digits, edge floats)
// 2. PurustCpBuilder stack-backed STArray->fromCodePointArray fusion, fromCodePointArray(Array.slice), SWAR toCodePointArray
// 3. STStringBuilder mutual recursion, non-Unit return, companion STArray Int (otherStParams), cross-module __sb
// 4. PurustSTBuf::Bytes non-promoting poke/push/pop, STArrByte (TlsScratchVec<u8> + mk_byte_array), __stb, PurustSTByteGuard promotion
// 5. Intra-module __sl slice forwarding (Array Int + Array Number), non-rec Array Number hoist, outline_call on large dual-arm loops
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
import { computeModuleExportedSTStringBuilderWorkers } from '../../output/Purust.Opt.STStringBuilderCross/index.js';
import { computeDirectEffFns } from '../../output/Purust.CodeGen.Loop.Ownership/index.js';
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
  Op1, Op2, OpAdd, OpArrayIndex, OpEq, OpIntBitAnd, OpIntNum, OpIntOrd, OpIsTag,
  OpLt, OpNumberNum, OpSubtract, Pair, PrimEffect, PrimOp, Typed,
  UncurriedApp, UncurriedEffectApp, Var,
} from '../../output/PureScript.Backend.Optimizer.Syntax/index.js';

const M = 'OptPassesFive';
const MB = 'OptSbHelper';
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
const subI = (a, b) => new PrimOp(new Op2(new OpIntNum(OpSubtract.value), a, b));
const bitAnd = (a, b) => new PrimOp(new Op2(OpIntBitAnd.value, a, b));
const eqI = (a, b) => new PrimOp(new Op2(new OpIntOrd(OpEq.value), a, b));
const ltI = (a, b) => new PrimOp(new Op2(new OpIntOrd(OpLt.value), a, b));
const addN = (a, b) => new PrimOp(new Op2(new OpNumberNum(OpAdd.value), a, b));
const idxArr = (a, i) => new PrimOp(new Op2(OpArrayIndex.value, a, i));

const stTy = (elem) => new ADT('Control.Monad.ST.Internal.ST', ['Control', 'Monad', 'ST', 'Internal', 'ST'], [new TypeVar('h'), elem]);
const stArrTy = (elem) => new ADT('Data.Array.ST.STArray', ['Data', 'Array', 'ST', 'STArray'], [new TypeVar('h'), elem]);
const arrIntTy = new ArrayTy(Int.value);
const arrNumTy = new ArrayTy(NumTy.value);
const arrStrTy = new ArrayTy(StrTy.value);
const recTy = new RecTy(new Row([new Tuple('k', Int.value), new Tuple('v', NumTy.value)], Nothing.value));

// =========================================================================
// Helper module MB: exported STStringBuilder worker for cross-module __sb
// =========================================================================
const emitTagTy = new Func([StrTy.value, stArrTy(StrTy.value)], stTy(Unit.value));
const emitTag = typed(emitTagTy, new Abs([p('tag', 0), p('buf', 1)],
  new EffectDefer(
    new EffectBind(Nothing.value, 2, ueff(v('Data.Array.ST', 'pushImpl'), [litS('<'), loc('buf', 1)]),
      new EffectBind(Nothing.value, 3, ueff(v('Data.Array.ST', 'pushImpl'), [loc('tag', 0), loc('buf', 1)]),
        new EffectBind(Nothing.value, 4, ueff(v('Data.Array.ST', 'pushImpl'), [litS('>'), loc('buf', 1)]),
          new EffectPure(v('Data.Unit', 'unit'))))))));

// =========================================================================
// 2. PurustCpBuilder fusion + fromCodePointArray (Array.slice lo hi arr)
// =========================================================================
const buildCpStringTy = new Func([arrIntTy, Int.value], StrTy.value);
const buildCpString = typed(buildCpStringTy, new Abs([p('cps', 0), p('n', 1)],
  app(v('Control.Monad.ST.Internal', 'run'), [
    new EffectDefer(
      new EffectBind(new Just('out'), 2, ueff(v('Data.Array.ST', 'new'), []),
        new EffectBind(Nothing.value, 3,
          app(v('Control.Monad.ST.Internal', 'for'), [
            litI(0),
            loc('n', 1),
            new Abs([p('i', 4)], new EffectDefer(
              new EffectBind(Nothing.value, 5,
                ueff(v('Data.Array.ST', 'pushImpl'), [idxArr(loc('cps', 0), loc('i', 4)), loc('out', 2)]),
                new EffectPure(v('Data.Unit', 'unit'))))),
          ]),
          new EffectBind(new Just('frozen'), 6, ueff(v('Data.Array.ST', 'unsafeFreezeImpl'), [loc('out', 2)]),
            new EffectPure(app(v('Data.String.CodePoints', 'fromCodePointArray'), [loc('frozen', 6)])))))),
  ])));

// Early-exit PurustCpBuilder: if flag == 0, return fallback without freezing
const buildCpEarlyExitTy = new Func([Int.value, Int.value], StrTy.value);
const buildCpEarlyExit = typed(buildCpEarlyExitTy, new Abs([p('flag', 0), p('cp', 1)],
  app(v('Control.Monad.ST.Internal', 'run'), [
    new EffectDefer(
      new EffectBind(new Just('out'), 2, ueff(v('Data.Array.ST', 'new'), []),
        new EffectBind(Nothing.value, 3, ueff(v('Data.Array.ST', 'pushImpl'), [loc('cp', 1), loc('out', 2)]),
          new Branch([
            new Pair(eqI(loc('flag', 0), litI(0)), new EffectPure(litS('EARLY'))),
          ],
          new EffectBind(new Just('frozen'), 4, ueff(v('Data.Array.ST', 'unsafeFreezeImpl'), [loc('out', 2)]),
            new EffectPure(app(v('Data.String.CodePoints', 'fromCodePointArray'), [loc('frozen', 4)]))))))),
  ])));

// fromCodePointArray (Array.slice lo hi arr) fusion
const sliceToStrTy = new Func([arrIntTy, Int.value, Int.value], StrTy.value);
const sliceToStr = typed(sliceToStrTy, new Abs([p('arr', 0), p('lo', 1), p('hi', 2)],
  app(v('Data.String.CodePoints', 'fromCodePointArray'), [
    uapp(v('Data.Array', 'sliceImpl'), [loc('lo', 1), loc('hi', 2), loc('arr', 0)]),
  ])));

// =========================================================================
// 3. STStringBuilder: mutual recursion + non-Unit return + otherStParams + cross-module
// =========================================================================
const emitEvenTy = new Func([Int.value, stArrTy(StrTy.value)], stTy(Unit.value));
const emitOddTy = new Func([Int.value, stArrTy(StrTy.value)], stTy(Unit.value));
const emitEven = typed(emitEvenTy, new Abs([p('n', 0), p('buf', 1)],
  new EffectDefer(
    new Branch([
      new Pair(ltI(loc('n', 0), litI(1)),
        new EffectBind(Nothing.value, 2, ueff(v('Data.Array.ST', 'pushImpl'), [litS('Z'), loc('buf', 1)]),
          new EffectPure(v('Data.Unit', 'unit')))),
    ],
    new EffectBind(Nothing.value, 3, ueff(v('Data.Array.ST', 'pushImpl'), [litS('E'), loc('buf', 1)]),
      app(v(M, 'emitOdd'), [subI(loc('n', 0), litI(1)), loc('buf', 1)]))))));
const emitOdd = typed(emitOddTy, new Abs([p('n', 0), p('buf', 1)],
  new EffectDefer(
    new Branch([
      new Pair(ltI(loc('n', 0), litI(1)),
        new EffectBind(Nothing.value, 2, ueff(v('Data.Array.ST', 'pushImpl'), [litS('z'), loc('buf', 1)]),
          new EffectPure(v('Data.Unit', 'unit')))),
    ],
    new EffectBind(Nothing.value, 3, ueff(v('Data.Array.ST', 'pushImpl'), [litS('O'), loc('buf', 1)]),
      app(v(M, 'emitEven'), [subI(loc('n', 0), litI(1)), loc('buf', 1)]))))));

// Non-Unit return STStringBuilder worker
const emitAndCountTy = new Func([Int.value, stArrTy(StrTy.value)], stTy(Int.value));
const emitAndCount = typed(emitAndCountTy, new Abs([p('n', 0), p('buf', 1)],
  new EffectDefer(
    new EffectBind(Nothing.value, 2, ueff(v('Data.Array.ST', 'pushImpl'), [litS('['), loc('buf', 1)]),
      new EffectBind(Nothing.value, 3, app(v(M, 'emitEven'), [loc('n', 0), loc('buf', 1)]),
        new EffectBind(Nothing.value, 4, ueff(v('Data.Array.ST', 'pushImpl'), [litS(']'), loc('buf', 1)]),
          new EffectPure(addI(loc('n', 0), litI(2)))))))));

// Companion STArray Int (otherStParams) + STStringBuilder
const emitWithCounterTy = new Func([stArrTy(Int.value), stArrTy(StrTy.value), Int.value], stTy(Unit.value));
const emitWithCounter = typed(emitWithCounterTy, new Abs([p('cnts', 0), p('buf', 1), p('n', 2)],
  new EffectDefer(
    new EffectBind(Nothing.value, 3, ueff(v('Data.Array.ST', 'pushImpl'), [loc('n', 2), loc('cnts', 0)]),
      new EffectBind(Nothing.value, 4, ueff(v('Data.Array.ST', 'pushImpl'), [litS('#'), loc('buf', 1)]),
        new EffectPure(v('Data.Unit', 'unit')))))));

// Caller exercising mutual recursion, non-Unit discarded call, otherStParams, and cross-module __sb
const runSbSuiteTy = new Func([Int.value, StrTy.value], StrTy.value);
const runSbSuite = typed(runSbSuiteTy, new Abs([p('n', 0), p('tag', 1)],
  app(v('Control.Monad.ST.Internal', 'run'), [
    new EffectDefer(
      new EffectBind(new Just('out'), 2, ueff(v('Data.Array.ST', 'new'), []),
        new EffectBind(new Just('cnts'), 3, ueff(v('Data.Array.ST', 'new'), []),
          new EffectBind(Nothing.value, 4, app(v(MB, 'emitTag'), [loc('tag', 1), loc('out', 2)]),
            new EffectBind(Nothing.value, 5, app(v(M, 'emitAndCount'), [loc('n', 0), loc('out', 2)]),
              new EffectBind(Nothing.value, 6, app(v(M, 'emitWithCounter'), [loc('cnts', 3), loc('out', 2), loc('n', 0)]),
                new EffectBind(new Just('fr'), 7, ueff(v('Data.Array.ST', 'unsafeFreezeImpl'), [loc('out', 2)]),
                  new EffectPure(app(v('Data.String.Common', 'joinWith'), [litS(''), loc('fr', 7)]))))))))),
  ])));

// =========================================================================
// 4. PurustSTBuf::Bytes (__stb, TlsScratchVec<u8>, PurustSTByteGuard)
// =========================================================================
// Byte-safe STWorker: writes (val & 255) into arr
const writeMaskedByteTy = new Func([stArrTy(Int.value), Int.value, Int.value], stTy(Unit.value));
const writeMaskedByte = typed(writeMaskedByteTy, new Abs([p('arr', 0), p('idx', 1), p('val', 2)],
  new EffectDefer(
    new EffectBind(Nothing.value, 3,
      ueff(v('Data.Array.ST', 'pokeImpl'), [loc('idx', 1), bitAnd(loc('val', 2), litI(255)), loc('arr', 0)]),
      new EffectPure(v('Data.Unit', 'unit'))))));

// Local STArray Int upgraded to STArrByte (TlsScratchVec<u8> + mk_byte_array)
const makeByteArrayLocalTy = new Func([Int.value, Int.value], arrIntTy);
const makeByteArrayLocal = typed(makeByteArrayLocalTy, new Abs([p('n', 0), p('seed', 1)],
  app(v('Control.Monad.ST.Internal', 'run'), [
    new EffectDefer(
      new EffectBind(new Just('st'), 2,
        ueff(v('Data.Array.ST', 'unsafeThawImpl'), [uapp(v('Data.Array', 'replicateImpl'), [loc('n', 0), litI(0)])]),
        new EffectBind(Nothing.value, 3,
          app(v('Control.Monad.ST.Internal', 'for'), [
            litI(0),
            loc('n', 0),
            new Abs([p('i', 4)], new EffectDefer(
              app(v(M, 'writeMaskedByte'), [loc('st', 2), loc('i', 4), addI(loc('seed', 1), loc('i', 4))]))),
          ]),
          ueff(v('Data.Array.ST', 'unsafeFreezeImpl'), [loc('st', 2)])))),
  ])));

// Writable ClosedCell over external STArray Int (exercises PurustSTByteGuard: stays Bytes on <=255, promotes cleanly on >255 or <0)
// Returning `arr` at the end prevents STWorker lifting so the inner ST.for loop directly runs ClosedCell try_byte_guard().
const fillStWithDeltaTy = new Func([stArrTy(Int.value), Int.value, Int.value], stTy(stArrTy(Int.value)));
const fillStWithDelta = typed(fillStWithDeltaTy, new Abs([p('arr', 0), p('n', 1), p('base', 2)],
  new EffectDefer(
    new EffectBind(Nothing.value, 4,
      app(v('Control.Monad.ST.Internal', 'for'), [
        litI(0),
        loc('n', 1),
        new Abs([p('i', 5)], new EffectDefer(
          new EffectBind(Nothing.value, 6,
            ueff(v('Data.Array.ST', 'pokeImpl'), [loc('i', 5), addI(loc('base', 2), loc('i', 5)), loc('arr', 0)]),
            new EffectBind(new Just('cur'), 7, ueff(v('Data.Array.ST.Partial', 'peekImpl'), [loc('i', 5), loc('arr', 0)]),
              new EffectBind(Nothing.value, 8,
                ueff(v('Data.Array.ST', 'pokeImpl'), [loc('i', 5), loc('cur', 7), loc('arr', 0)]),
                new EffectPure(v('Data.Unit', 'unit'))))))),
      ]),
      new EffectPure(loc('arr', 0))))));

// =========================================================================
// 5. Intra-module __sl slice forwarding (Array Int + Array Number) + outline_call
// =========================================================================
const leafNumTy = new Func([arrNumTy, Int.value], NumTy.value);
const leafNum = typed(leafNumTy, new Abs([p('nums', 0), p('i', 1)],
  addN(idxArr(loc('nums', 0), loc('i', 1)), idxArr(loc('nums', 0), addI(loc('i', 1), litI(1))))));

const midBothTy = new Func([arrIntTy, arrNumTy, Int.value], NumTy.value);
const midBoth = typed(midBothTy, new Abs([p('ints', 0), p('nums', 1), p('i', 2)],
  addN(
    app(v('Data.Int', 'toNumber'), [idxArr(loc('ints', 0), loc('i', 2))]),
    app(v(M, 'leafNum'), [loc('nums', 1), loc('i', 2)]))));

const loopSliceChainTy = new Func([arrIntTy, arrNumTy, Int.value], NumTy.value);
const loopSliceChain = typed(loopSliceChainTy, new Abs([p('ints', 0), p('nums', 1), p('n', 2)],
  app(v('Control.Monad.ST.Internal', 'run'), [
    new EffectDefer(
      new EffectBind(new Just('acc'), 3, new PrimEffect(new EffectRefNew(litN(0.0))),
        new EffectBind(Nothing.value, 4,
          app(v('Control.Monad.ST.Internal', 'for'), [
            litI(0),
            loc('n', 2),
            new Abs([p('i', 5)], new EffectDefer(
              new EffectBind(new Just('a'), 6, new PrimEffect(new EffectRefRead(loc('acc', 3))),
                new EffectBind(Nothing.value, 7,
                  new PrimEffect(new EffectRefWrite(loc('acc', 3),
                    addN(loc('a', 6), app(v(M, 'midBoth'), [loc('ints', 0), loc('nums', 1), loc('i', 5)])))),
                  new EffectPure(v('Data.Unit', 'unit')))))),
          ]),
          new PrimEffect(new EffectRefRead(loc('acc', 3)))))),
  ])));

// Large self-recursive TCO loop over Array Int (> 180 AST nodes) using Data.Array.indexImpl
// (OptArrayIndex -> topInvIntArrMb in FnBody.purs -> outline_call on secondary i32 arm).
const bigTcoSumTy = new Func([arrIntTy, Int.value, Int.value, Int.value], Int.value);
const unsafeIdx = (a, i) => uapp(v('Data.Array', 'unsafeIndexImpl'), [a, i]);
const isJustTag = (e) => new PrimOp(new Op1(new OpIsTag(q('Data.Maybe', 'Just')), e));
const getJust0 = (e) => new Accessor(e, new GetCtorField(q('Data.Maybe', 'Just'), 0, 'Maybe', 'Just', 'value0', 0));
const optIdxOr0 = (arrE, idxE, lvl) => {
  const mNm = `m_${lvl}`;
  const mLoc = loc(mNm, lvl);
  return new Let(new Just(mNm), lvl,
    uapp(v('Data.Array', 'indexImpl'), [v('Data.Maybe', 'Just'), v('Data.Maybe', 'Nothing'), arrE, idxE]),
    new Branch([new Pair(isJustTag(mLoc), getJust0(mLoc))], litI(0)));
};
function buildBigSumExpr(arrE, idxE, k) {
  let e = litI(0);
  for (let j = 0; j < k; j++) {
    e = addI(e, optIdxOr0(arrE, addI(idxE, litI(j % 4)), 20 + j));
  }
  return e;
}
const bigTcoSum = typed(bigTcoSumTy, new Abs([p('arr', 0), p('i', 1), p('lim', 2), p('acc', 3)],
  new Branch([
    new Pair(ltI(loc('i', 1), loc('lim', 2)),
      app(v(M, 'bigTcoSum'), [
        loc('arr', 0),
        addI(loc('i', 1), litI(1)),
        loc('lim', 2),
        addI(loc('acc', 3), buildBigSumExpr(loc('arr', 0), loc('i', 1), 20)),
      ])),
  ], loc('acc', 3))));

// Multi-branch TCO loop (arm 0 limit-guarded + recursive, arm 1 + fallback non-recursive exits)
// exercises tryFirstGuardedRestExit BCE + PurustIntSlice::get_unchecked_i64 on __sl companion.
const unrolledMainTy = new Func([arrIntTy, Int.value, Int.value, Int.value, Int.value], Int.value);
const unrolledMain = typed(unrolledMainTy, new Abs([p('arr', 0), p('i', 1), p('lim4', 2), p('lim', 3), p('acc', 4)],
  new Branch([
    new Pair(ltI(loc('i', 1), loc('lim4', 2)),
      app(v(M, 'unrolledMain'), [
        loc('arr', 0),
        addI(loc('i', 1), litI(4)),
        loc('lim4', 2),
        loc('lim', 3),
        addI(addI(addI(addI(loc('acc', 4),
          unsafeIdx(loc('arr', 0), loc('i', 1))),
          unsafeIdx(loc('arr', 0), addI(loc('i', 1), litI(1)))),
          unsafeIdx(loc('arr', 0), addI(loc('i', 1), litI(2)))),
          unsafeIdx(loc('arr', 0), addI(loc('i', 1), litI(3)))),
      ])),
    new Pair(ltI(loc('i', 1), loc('lim', 3)),
      addI(loc('acc', 4), unsafeIdx(loc('arr', 0), loc('i', 1)))),
  ], loc('acc', 4))));

const runUnrolledLoopTy = new Func([arrIntTy, Int.value, Int.value], Int.value);
const runUnrolledLoop = typed(runUnrolledLoopTy, new Abs([p('arr', 0), p('n', 1), p('reps', 2)],
  app(v('Control.Monad.ST.Internal', 'run'), [
    new EffectDefer(
      new EffectBind(new Just('acc'), 3, new PrimEffect(new EffectRefNew(litI(0))),
        new EffectBind(new Just('_'), 4,
          app(v('Control.Monad.ST.Internal', 'for'), [
            litI(0), loc('reps', 2),
            new Abs([p('r', 5)], new EffectDefer(
              new EffectBind(new Just('a'), 6, new PrimEffect(new EffectRefRead(loc('acc', 3))),
                new EffectBind(new Just('_'), 7,
                  new PrimEffect(new EffectRefWrite(loc('acc', 3),
                    addI(loc('a', 6), app(v(M, 'unrolledMain'), [loc('arr', 0), litI(0), subI(loc('n', 1), litI(3)), loc('n', 1), litI(0)])))),
                  new EffectPure(v('Data.Unit', 'unit')))))),
          ]),
          new PrimEffect(new EffectRefRead(loc('acc', 3)))))),
  ])));

// Multi-type smoke check: Record field extraction unaffected by byte/slice passes
const recMixTy = new Func([recTy, NumTy.value], NumTy.value);
const recMix = typed(recMixTy, new Abs([p('r', 0), p('x', 1)],
  addN(new Accessor(loc('r', 0), new GetProp('v')), addN(loc('x', 1), app(v('Data.Int', 'toNumber'), [new Accessor(loc('r', 0), new GetProp('k'))])))));

const arities = mapFromFoldable(ordString)(foldableArray)([
  new Tuple('Control_Monad_ST_Internal_run', new Func([stTy(Any.value)], Any.value)),
  new Tuple('Control_Monad_ST_Internal_for', new Func([Int.value, Int.value, new Func([Int.value], stTy(Unit.value))], stTy(Unit.value))),
  new Tuple('Data_Array_ST_new', stTy(stArrTy(Any.value))),
  new Tuple('Data_Array_ST_pushImpl', new Func([Any.value, stArrTy(Any.value)], stTy(Int.value))),
  new Tuple('Data_Array_ST_pokeImpl', new Func([Int.value, Any.value, stArrTy(Any.value)], stTy(BoolTy.value))),
  new Tuple('Data_Array_ST_Partial_peekImpl', new Func([Int.value, stArrTy(Any.value)], stTy(Any.value))),
  new Tuple('Data_Array_ST_unsafeThawImpl', new Func([new ArrayTy(Any.value)], stTy(stArrTy(Any.value)))),
  new Tuple('Data_Array_ST_unsafeFreezeImpl', new Func([stArrTy(Any.value)], stTy(new ArrayTy(Any.value)))),
  new Tuple('Data_Array_replicateImpl', new Func([Int.value, Any.value], new ArrayTy(Any.value))),
  new Tuple('Data_Array_sliceImpl', new Func([Int.value, Int.value, new ArrayTy(Any.value)], new ArrayTy(Any.value))),
  new Tuple('Data_Array_unsafeIndexImpl', new Func([new ArrayTy(Any.value), Int.value], Any.value)),
  new Tuple('Data_Array_indexImpl', new Func([Any.value, Any.value, new ArrayTy(Any.value), Int.value], Any.value)),
  new Tuple('Data_String_CodePoints_fromCodePointArray', new Func([arrIntTy], StrTy.value)),
  new Tuple('Data_String_Common_joinWith', new Func([StrTy.value, arrStrTy], StrTy.value)),
  new Tuple('Data_Int_toNumber', new Func([Int.value], NumTy.value)),
  new Tuple(`${MB}_emitTag`, emitTagTy),
  new Tuple(`${M}_buildCpString`, buildCpStringTy),
  new Tuple(`${M}_buildCpEarlyExit`, buildCpEarlyExitTy),
  new Tuple(`${M}_sliceToStr`, sliceToStrTy),
  new Tuple(`${M}_emitEven`, emitEvenTy),
  new Tuple(`${M}_emitOdd`, emitOddTy),
  new Tuple(`${M}_emitAndCount`, emitAndCountTy),
  new Tuple(`${M}_emitWithCounter`, emitWithCounterTy),
  new Tuple(`${M}_runSbSuite`, runSbSuiteTy),
  new Tuple(`${M}_writeMaskedByte`, writeMaskedByteTy),
  new Tuple(`${M}_makeByteArrayLocal`, makeByteArrayLocalTy),
  new Tuple(`${M}_fillStWithDelta`, fillStWithDeltaTy),
  new Tuple(`${M}_leafNum`, leafNumTy),
  new Tuple(`${M}_midBoth`, midBothTy),
  new Tuple(`${M}_loopSliceChain`, loopSliceChainTy),
  new Tuple(`${M}_bigTcoSum`, bigTcoSumTy),
  new Tuple(`${M}_unrolledMain`, unrolledMainTy),
  new Tuple(`${M}_runUnrolledLoop`, runUnrolledLoopTy),
  new Tuple(`${M}_recMix`, recMixTy),
]);

function makeModule(name, exportsList, bindings) {
  const coreFnMod = {
    name,
    imports: [],
    exports: exportsList,
    reExports: emptyMap,
    decls: [],
    foreign: [],
    dataDecls: [],
    classDecls: [],
    comments: [],
  };
  const backendMod = {
    name,
    imports: emptySet,
    exports: setFromFoldable(foldableArray)(ordString)(exportsList),
    dataTypes: emptyMap,
    foreign: emptySet,
    bindings,
  };
  return { coreFnMod, backendMod };
}

function generate(threaded) {
  const modB = makeModule(MB, ['emitTag'], [
    { recursive: false, bindings: [new Tuple('emitTag', emitTag)] },
  ]);
  const modMain = makeModule(M, [
    'buildCpString', 'buildCpEarlyExit', 'sliceToStr',
    'emitEven', 'emitOdd', 'emitAndCount', 'emitWithCounter', 'runSbSuite',
    'writeMaskedByte', 'makeByteArrayLocal', 'fillStWithDelta',
    'leafNum', 'midBoth', 'loopSliceChain', 'bigTcoSum', 'unrolledMain', 'runUnrolledLoop', 'recMix',
  ], [
    { recursive: false, bindings: [new Tuple('buildCpString', buildCpString)] },
    { recursive: false, bindings: [new Tuple('buildCpEarlyExit', buildCpEarlyExit)] },
    { recursive: false, bindings: [new Tuple('sliceToStr', sliceToStr)] },
    { recursive: true, bindings: [new Tuple('emitEven', emitEven), new Tuple('emitOdd', emitOdd)] },
    { recursive: false, bindings: [new Tuple('emitAndCount', emitAndCount)] },
    { recursive: false, bindings: [new Tuple('emitWithCounter', emitWithCounter)] },
    { recursive: false, bindings: [new Tuple('runSbSuite', runSbSuite)] },
    { recursive: false, bindings: [new Tuple('writeMaskedByte', writeMaskedByte)] },
    { recursive: false, bindings: [new Tuple('makeByteArrayLocal', makeByteArrayLocal)] },
    { recursive: false, bindings: [new Tuple('fillStWithDelta', fillStWithDelta)] },
    { recursive: false, bindings: [new Tuple('leafNum', leafNum)] },
    { recursive: false, bindings: [new Tuple('midBoth', midBoth)] },
    { recursive: false, bindings: [new Tuple('loopSliceChain', loopSliceChain)] },
    { recursive: true, bindings: [new Tuple('bigTcoSum', bigTcoSum)] },
    { recursive: true, bindings: [new Tuple('unrolledMain', unrolledMain)] },
    { recursive: false, bindings: [new Tuple('runUnrolledLoop', runUnrolledLoop)] },
    { recursive: false, bindings: [new Tuple('recMix', recMix)] },
  ]);

  const effB = computeDirectEffFns(emptySet)(MB)(arities)(emptyMap)(emptySet)(false)(false)(false)(emptyMap)(modB.backendMod.bindings);
  const extSb = computeModuleExportedSTStringBuilderWorkers(emptySet)(arities)(emptyMap)(emptyMap)(emptyMap)(emptyMap)(emptyMap)(emptyMap)(emptyMap)(effB)(modB.coreFnMod)(modB.backendMod);
  const mkCfg = (exps) => ({
    threaded,
    moduleValues: emptySet,
    moduleExports: setFromFoldable(foldableArray)(ordString)(exps),
    fieldRenames: emptyMap,
    knownRecordShapes: setFromFoldable(foldableArray)(ordString)(['index,value', 'k,v']),
    jsonSchemas: false,
    jsonLayouts: false,
    jsonArrays: false,
    uncurriedFns: emptySet,
    externalStrBorrowFns: emptyMap,
  });
  const emptyCross = {
    externalPureFns: emptyMap,
    externalGpuMods: emptyMap,
    externalStringInto: emptyMap,
    externalStrBuilderWorkers: emptyMap, externalValBorrow: emptyMap,
    explainRouting: false,
  };
  const crossForMain = {
    ...emptyCross,
    externalStrBuilderWorkers: extSb,
  };
  const rawB = codegenModuleWithCrossRouting(emptyCross)(false)(false)(false)(emptySet)(emptyMap)(emptyMap)(emptyMap)(mkCfg(['emitTag']))(emptySet)(arities)(emptyMap)(modB.coreFnMod)(modB.backendMod);
  const rawMain = codegenModuleWithCrossRouting(crossForMain)(false)(false)(false)(emptySet)(effB)(emptyMap)(emptyMap)(mkCfg([
    'buildCpString', 'buildCpEarlyExit', 'sliceToStr',
    'emitEven', 'emitOdd', 'emitAndCount', 'emitWithCounter', 'runSbSuite',
    'writeMaskedByte', 'makeByteArrayLocal', 'fillStWithDelta',
    'leafNum', 'midBoth', 'loopSliceChain', 'bigTcoSum', 'recMix',
  ]))(emptySet)(arities)(emptyMap)(modMain.coreFnMod)(modMain.backendMod);
  const preludeRaw = codegenPreludeWithRenamesAndLayouts(emptyMap)(emptyMap)(['index,value', 'k,v']);
  const stFfiRaw = stArrayFfiCoreSource + stArrayFfiOpsSource;
  if (!threaded) {
    return { prelude: preludeRaw, stFfi: stFfiRaw, modB: rawB, modMain: rawMain };
  }
  return {
    prelude: threadedPrelude(preludeRaw),
    stFfi: threadedRust(stFfiRaw),
    modB: threadedRust(rawB),
    modMain: threadedRust(rawMain),
  };
}

test('structural assertions for Ryu, PurustCpBuilder, mutual/cross STStringBuilder, ByteGuard/__stb, and __sl/outline_call', () => {
  const { prelude, modB, modMain } = generate(false);
  // 1. Fast Ryu direct pointer writer + ryu_mul_shift_all_64
  assert.match(prelude, /unsafe fn purust_write_number_ptr\(/);
  assert.match(prelude, /fn ryu_mul_shift_all_64\(/);
  // 2. PurustCpBuilder fusion + fromCodePointArray(Array.slice) fusion + SWAR toCodePointArray
  assert.match(prelude, /pub struct PurustCpBuilder/);
  assert.match(prelude, /0x8080_8080_8080_8080/);
  assert.match(modMain, /PurustCpBuilder::new\(\)/);
  assert.match(modMain, /purust_from_code_point_array_slice\(/);
  // 3. STStringBuilder: mutual recursion, non-Unit return, otherStParams, cross-module __sb
  assert.match(modB, /pub fn OptSbHelper_emitTag__sb\(/);
  assert.match(modMain, /fn OptPassesFive_emitEven__sb\(/);
  assert.match(modMain, /fn OptPassesFive_emitOdd__sb\(/);
  assert.match(modMain, /fn OptPassesFive_emitAndCount__sb\(/);
  assert.match(modMain, /fn OptPassesFive_emitWithCounter__sb<'__st>\(/);
  assert.match(modMain, /Purs_OptSbHelper::OptSbHelper_emitTag__sb\(/);
  // 4. PurustSTBuf::Bytes (__stb, TlsScratchVec<u8> + mk_byte_array, try_byte_guard)
  assert.match(modMain, /pub fn OptPassesFive_writeMaskedByte__stb<'__st>\(/);
  assert.match(modMain, /TlsScratchVec<u8>/);
  assert.match(modMain, /mk_byte_array\(/);
  assert.match(modMain, /try_byte_guard\(\)/);
  // 5. Intra-module __sl slice forwarding + non-rec Array Number hoist + outline_call
  assert.match(modMain, /fn OptPassesFive_leafNum__sl\(/);
  assert.match(modMain, /fn OptPassesFive_midBoth__sl<PurustSl0: purust_core::PurustIntSlice>\(/);
  assert.match(modMain, /OptPassesFive_midBoth__sl\(/);
  assert.match(modMain, /number_array_slice_now\(\)/);
  assert.match(prelude, /pub fn with_build_cap</);
  const bigFn = modMain.slice(modMain.indexOf('fn OptPassesFive_bigTcoSum__vborrow'));
  assert.match(bigFn, /purust_core::outline_call\(/, `bigTcoSum__vborrow missing outline_call:\n${bigFn.slice(0, 1200)}`);
  const unrolledFn = modMain.slice(modMain.indexOf('fn OptPassesFive_unrolledMain__sl'));
  assert.match(unrolledFn, /get_unchecked_i64\(/, `unrolledMain__sl missing BCE get_unchecked_i64:\n${unrolledFn.slice(0, 1200)}`);
});

const perceusDir = fileURLToPath(new URL('../../runtime/perceus_ptr', import.meta.url));

function buildAndRun(threaded) {
  const { prelude, stFfi, modB, modMain } = generate(threaded);
  const rc = threaded ? 'std::sync::Arc' : 'std::rc::Rc';
  const dir = mkdtempSync(join(tmpdir(), `purust-opt5-${threaded ? 'arc' : 'rc'}-`));
  try {
    writeFileSync(join(dir, 'Cargo.toml'), `[package]
name = "opt5_test"
version = "0.1.0"
edition = "2021"

[dependencies]
perceus_ptr = { path = "${perceusDir}"${threaded ? ', features = ["threaded"]' : ''} }
`);
    writeFileSync(join(dir, 'src_prelude.rs'), prelude);
    const mainRs = `#![allow(unused_variables, unused_mut, unused_parens, dead_code, non_snake_case, unused_imports, unreachable_code, clippy::all)]
extern crate perceus_ptr;

#[path = "src_prelude.rs"]
pub mod purust_core;
pub use purust_core::*;

mod Purs_Data_Unit {
    pub fn Data_Unit_unit() -> crate::UnknownType { crate::Value::Unit }
}

mod Purs_Data_Maybe {
    #[derive(Clone)]
    pub enum Maybe {
        Nothing,
        Just(crate::UnknownType),
    }
}

mod Purs_Data_Array {
    pub fn Data_Array_indexImpl(just: crate::UnknownType, nothing: crate::UnknownType, xs: crate::UnknownType, i: i64) -> crate::UnknownType {
        let _ = (just, nothing, xs, i);
        unreachable!()
    }
}

mod Purs_Data_Int {
    #[inline(always)]
    pub fn Data_Int_toNumber(x: i64) -> f64 { x as f64 }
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

mod Purs_Data_Array_ST_Partial {
    use super::Purs_Data_Array_ST::*;
    #[inline]
    pub fn Data_Array_ST_Partial_peek_ref_now(i: i64, a: &crate::UnknownType) -> crate::UnknownType {
        let u = usize::try_from(i).expect("Partial STArray.peek: negative index");
        purust_st_array(a).lock().get(u).expect("Partial STArray.peek: index out of bounds")
    }
    #[inline]
    pub fn Data_Array_ST_Partial_poke_ref_now(i: i64, v: crate::UnknownType, a: &crate::UnknownType) -> crate::UnknownType {
        let u = usize::try_from(i).expect("Partial STArray.poke: negative index");
        if !purust_st_array(a).lock().set(u, v) { panic!("Partial STArray.poke: index out of bounds"); }
        crate::Value::Unit
    }
}

mod Purs_OptSbHelper {
    use crate::purust_core;
    use super::Purs_Data_Array_ST;
    use super::Purs_Data_Unit::*;
    ${modB}
}

mod Purs_OptPassesFive {
    use crate::purust_core;
    use super::Purs_Data_Array;
    use super::Purs_Data_Array_ST;
    use super::Purs_Data_Array_ST_Partial;
    use super::Purs_Data_Int::*;
    use super::Purs_Data_Maybe;
    use super::Purs_Data_String_CodePoints;
    use super::Purs_Data_String_Common;
    use super::Purs_Data_Unit::*;
    use super::Purs_OptSbHelper;
    ${modMain}
}

fn check_ryu(n: f64, expected: &str) {
    let mut buf = [0u8; 32];
    let len = purust_core::purust_show_number_buf(&mut buf, n);
    let s1 = std::str::from_utf8(&buf[..len]).unwrap();
    assert_eq!(s1, expected, "buf mismatch for {:?} (bits={:#x})", n, n.to_bits());
    let mut out = String::from("val=");
    purust_core::purust_show_number_into(&mut out, n);
    assert_eq!(out, format!("val={}", expected), "into mismatch for {:?}", n);
}

fn main() {
    // 1. Fast Ryu edge cases (IEEE-754 + PureScript Show Number format)
    let ryu_cases: &[(f64, &str)] = &[
        (0.0, "0.0"),
        (-0.0, "0.0"),
        (f64::NAN, "NaN"),
        (f64::INFINITY, "Infinity"),
        (f64::NEG_INFINITY, "-Infinity"),
        (1.0, "1.0"),
        (-1.0, "-1.0"),
        (42.0, "42.0"),
        (0.1, "0.1"),
        (0.2, "0.2"),
        (0.3, "0.3"),
        (0.000001, "0.000001"),
        (0.0000001, "1e-7"),
        (9.999999999999997e-7, "9.999999999999997e-7"),
        (1e20, "100000000000000000000.0"),
        (1e21, "1e+21"),
        (9007199254740992.0, "9007199254740992.0"),
        (100000000.0, "100000000.0"),
        (99999999.0, "99999999.0"),
        (12345678901234568.0, "12345678901234568.0"),
        (-123456.7890123, "-123456.7890123"),
        (5e-324, "5e-324"),
        (2.225073858507201e-308, "2.225073858507201e-308"),
        (2.2250738585072014e-308, "2.2250738585072014e-308"),
        (1.7976931348623157e308, "1.7976931348623157e+308"),
    ];
    for &(n, exp) in ryu_cases {
        check_ryu(n, exp);
    }

    // 2. PurustCpBuilder (empty, SSO <=15B, stack 16..64B, heap >64B, BMP+emoji, surrogates, early-exit)
    assert_eq!(Purs_OptPassesFive::OptPassesFive_buildCpString(mk_byte_array(vec![]), 0).as_str(), "");
    assert_eq!(Purs_OptPassesFive::OptPassesFive_buildCpString(mk_byte_array(b"hello".to_vec()), 5).as_str(), "hello");
    let med = b"0123456789abcdef0123456789abcdef01234567".to_vec(); // 40 bytes
    assert_eq!(Purs_OptPassesFive::OptPassesFive_buildCpString(mk_byte_array(med.clone()), 40).as_str(), std::str::from_utf8(&med).unwrap());
    let long: Vec<u8> = (0..120).map(|i| b'a' + (i % 26) as u8).collect();
    assert_eq!(Purs_OptPassesFive::OptPassesFive_buildCpString(mk_byte_array(long.clone()), 120).as_str(), std::str::from_utf8(&long).unwrap());
    let uni = mk_int32_array(vec![0x41, 0xE9, 0x4E2D, 0x1F680, 0xD800, 0xDFFF, 0x5A]);
    let uni_expected = purust_core::purust_from_code_point_array(&uni);
    assert_eq!(Purs_OptPassesFive::OptPassesFive_buildCpString(uni.clone(), 7).as_str(), uni_expected.as_str());
    assert!(std::panic::catch_unwind(|| Purs_OptPassesFive::OptPassesFive_buildCpString(mk_int32_array(vec![-1]), 1)).is_err());
    assert!(std::panic::catch_unwind(|| Purs_OptPassesFive::OptPassesFive_buildCpString(mk_int32_array(vec![0x110000]), 1)).is_err());
    assert_eq!(Purs_OptPassesFive::OptPassesFive_buildCpEarlyExit(0, 65).as_str(), "EARLY");
    assert_eq!(Purs_OptPassesFive::OptPassesFive_buildCpEarlyExit(1, 0x1F600).as_str(), purust_core::purust_from_code_point_array(&mk_int32_array(vec![0x1F600])).as_str());

    // 2b. fromCodePointArray (Array.slice lo hi arr) on ByteArray + Int32Array + negative/clamped indices
    let b_arr = mk_byte_array(b"abcdefghij".to_vec());
    assert_eq!(Purs_OptPassesFive::OptPassesFive_sliceToStr(b_arr.clone(), 2, 7).as_str(), "cdefg");
    assert_eq!(Purs_OptPassesFive::OptPassesFive_sliceToStr(b_arr.clone(), -3, 10).as_str(), "hij");
    assert_eq!(Purs_OptPassesFive::OptPassesFive_sliceToStr(b_arr.clone(), 7, 3).as_str(), "");
    assert_eq!(Purs_OptPassesFive::OptPassesFive_sliceToStr(b_arr.clone(), 0, 999).as_str(), "abcdefghij");
    assert_eq!(Purs_OptPassesFive::OptPassesFive_sliceToStr(uni.clone(), 1, 5).as_str(), purust_core::purust_from_code_point_array(&mk_int32_array(vec![0xE9, 0x4E2D, 0x1F680, 0xD800])).as_str());

    // 2c. 8-byte SWAR toCodePointArray across lengths 0..33 and non-ASCII at every offset 0..17
    for len in 0..=33usize {
        let s: String = (0..len).map(|i| (b'a' + (i % 26) as u8) as char).collect();
        let ps = purust_core::PursString::from_std_string(s.clone());
        let cps = purust_core::purust_to_code_point_array(&ps);
        let back = purust_core::purust_from_code_point_array(&cps);
        assert_eq!(back.as_str(), s.as_str(), "SWAR ASCII roundtrip len={}", len);
    }
    for pos in 0..=17usize {
        let mut pts: Vec<i32> = vec![b'x' as i32; pos];
        pts.push(0xE9);
        pts.push(0x1F680);
        for &b in b"tail0123456789" { pts.push(b as i32); }
        let ps = purust_core::purust_from_code_point_array(&mk_int32_array(pts.clone()));
        let cps = purust_core::purust_to_code_point_array(&ps);
        assert_eq!(cps.int32_array_slice_now().unwrap(), pts.as_slice(), "SWAR mixed code points pos={}", pos);
        let back = purust_core::purust_from_code_point_array(&cps);
        assert_eq!(back.as_str(), ps.as_str(), "SWAR mixed roundtrip pos={}", pos);
    }

    // 3. STStringBuilder: mutual recursion + non-Unit return + otherStParams + cross-module __sb
    assert_eq!(Purs_OptPassesFive::OptPassesFive_runSbSuite(0, purust_core::PursString::from_str_slice("p")).as_str(), "<p>[Z]#");
    assert_eq!(Purs_OptPassesFive::OptPassesFive_runSbSuite(1, purust_core::PursString::from_str_slice("div")).as_str(), "<div>[Ez]#");
    assert_eq!(Purs_OptPassesFive::OptPassesFive_runSbSuite(4, purust_core::PursString::from_str_slice("x")).as_str(), "<x>[EOEOZ]#");

    // 4. PurustSTBuf::Bytes + STArrByte + __stb + PurustSTByteGuard
    let local_bytes = Purs_OptPassesFive::OptPassesFive_makeByteArrayLocal(16, 250);
    assert!(local_bytes.byte_array_slice_now().is_some(), "local byte-safe STArray must freeze as Value::ByteArray");
    assert_eq!(local_bytes.byte_array_slice_now().unwrap(), &[250u8, 251, 252, 253, 254, 255, 0, 1, 2, 3, 4, 5, 6, 7, 8, 9]);

    // ClosedCell ByteGuard stays Bytes when all writes are in 0..=255
    let st_stay = Purs_Data_Array_ST::Data_Array_ST_unsafeThaw_now(mk_byte_array(vec![0u8; 8]));
    let st_stay_out = Purs_OptPassesFive::OptPassesFive_fillStWithDelta__eff(st_stay.clone(), 8, 100);
    assert!(Purs_Data_Array_ST::purust_st_array(&st_stay_out).lock().as_slice_bytes().is_some(), "ByteGuard must NOT promote on 0..=255 writes");
    assert_eq!(Purs_Data_Array_ST::purust_st_array(&st_stay_out).lock().as_slice_bytes().unwrap(), &[100u8, 101, 102, 103, 104, 105, 106, 107]);

    // ClosedCell ByteGuard promotes dynamically to Int32s when write crosses > 255
    let st_hi = Purs_Data_Array_ST::Data_Array_ST_unsafeThaw_now(mk_byte_array(vec![0u8; 8]));
    let st_hi_out = Purs_OptPassesFive::OptPassesFive_fillStWithDelta__eff(st_hi.clone(), 8, 252);
    let hi_fr = Purs_Data_Array_ST::Data_Array_ST_unsafeFreeze_now(st_hi_out);
    assert_eq!(hi_fr.int32_array_slice_now().unwrap(), &[252, 253, 254, 255, 256, 257, 258, 259]);

    // ClosedCell ByteGuard promotes dynamically on negative writes (< 0)
    let st_neg = Purs_Data_Array_ST::Data_Array_ST_unsafeThaw_now(mk_byte_array(vec![0u8; 4]));
    let st_neg_out = Purs_OptPassesFive::OptPassesFive_fillStWithDelta__eff(st_neg.clone(), 4, -2);
    let neg_fr = Purs_Data_Array_ST::Data_Array_ST_unsafeFreeze_now(st_neg_out);
    assert_eq!(neg_fr.int32_array_slice_now().unwrap(), &[-2, -1, 0, 1]);

    // 5. Intra-module __sl slice forwarding across ByteArray, Int32Array, IntArray, boxed Array + IEEE-754 Numbers
    let nums_unboxed = mk_number_array(vec![1.5, 2.25, -0.0, 4.5, 8.0]);
    let nums_boxed = mk_array(vec![mk_number(1.5), mk_number(2.25), mk_number(-0.0), mk_number(4.5), mk_number(8.0)]);
    let ints_u8 = mk_byte_array(vec![10, 20, 30, 40]);
    let ints_i32 = mk_int32_array(vec![10, 20, 30, 40]);
    let ints_i64 = mk_int_array(vec![10, 20, 30, 40]);
    let ints_boxed = mk_array(vec![mk_int(10), mk_int(20), mk_int(30), mk_int(40)]);
    let expected_sum = (10.0 + 1.5 + 2.25) + (20.0 + 2.25 + 0.0) + (30.0 + 0.0 + 4.5) + (40.0 + 4.5 + 8.0);
    assert_eq!(Purs_OptPassesFive::OptPassesFive_loopSliceChain(ints_u8.clone(), nums_unboxed.clone(), 4), expected_sum);
    assert_eq!(Purs_OptPassesFive::OptPassesFive_loopSliceChain(ints_i32.clone(), nums_unboxed.clone(), 4), expected_sum);
    assert_eq!(Purs_OptPassesFive::OptPassesFive_loopSliceChain(ints_i64.clone(), nums_unboxed.clone(), 4), expected_sum);
    assert_eq!(Purs_OptPassesFive::OptPassesFive_loopSliceChain(ints_boxed.clone(), nums_boxed.clone(), 4), expected_sum);
    // NaN propagation through non-rec Array Number slice hoist
    let nums_nan = mk_number_array(vec![f64::NAN, 1.0]);
    assert!(Purs_OptPassesFive::OptPassesFive_leafNum(nums_nan, 0).is_nan());

    // 5b. Large TCO loop with outline_call across u8 and i32 arrays
    let big_u8 = mk_byte_array(vec![1, 2, 3, 4, 5, 6, 7, 8]);
    let big_i32 = mk_int32_array(vec![1, 2, 3, 4, 5, 6, 7, 8]);
    let r_u8 = Purs_OptPassesFive::OptPassesFive_bigTcoSum(big_u8, 0, 5, 0);
    let r_i32 = Purs_OptPassesFive::OptPassesFive_bigTcoSum(big_i32, 0, 5, 0);
    assert_eq!(r_u8, r_i32);
    assert_eq!(r_u8, 5 * (10 + 14 + 18 + 22 + 26));

    // 5c. Multi-branch TCO BCE (tryFirstGuardedRestExit) + __sl get_unchecked_i64 across u8, i32, empty, tail
    let ur_u8 = mk_byte_array(vec![1, 2, 3, 4, 5, 6, 7, 8, 9]);
    let ur_i32 = mk_int32_array(vec![1, 2, 3, 4, 5, 6, 7, 8, 9]);
    assert_eq!(Purs_OptPassesFive::OptPassesFive_runUnrolledLoop(ur_u8.clone(), 9, 3), 3 * 45);
    assert_eq!(Purs_OptPassesFive::OptPassesFive_runUnrolledLoop(ur_i32, 9, 3), 3 * 45);
    assert_eq!(Purs_OptPassesFive::OptPassesFive_runUnrolledLoop(ur_u8, 1, 2), 2 * 1);

    // 5d. PursString::with_append & with_build_cap TLS inline SSO + medium + large + reentrant nested calls
    let s_empty = PursString::with_build_cap(0, |_| {});
    assert_eq!(s_empty.as_str(), "");
    let s_inline = PursString::with_build_cap(32, |b| { b.push_str(","); b.push_str("\\"id\\":"); });
    assert_eq!(s_inline.as_str(), ",\\"id\\":");
    let s_utf8 = PursString::from_static("é").with_append(|b| { b.push_str("€"); });
    assert_eq!(s_utf8.as_str(), "é€");
    let s_nested = PursString::with_build_cap(32, |outer| {
        outer.push_str("[");
        let inner = PursString::with_build_cap(32, |b| { b.push_str("a"); b.push_str("b"); });
        outer.push_str(inner.as_str());
        let inner2 = PursString::from_static("c").with_append(|b| { b.push_str("d"); });
        outer.push_str(inner2.as_str());
        outer.push_str("]");
    });
    assert_eq!(s_nested.as_str(), "[abcd]");
    let s_med = PursString::with_build_cap(40, |b| { b.push_str("0123456789abcdef0123456789"); });
    assert_eq!(s_med.as_str(), "0123456789abcdef0123456789");
    let s_big = PursString::with_build_cap(200, |b| { for _ in 0..20 { b.push_str("abcdefghij"); } });
    assert_eq!(s_big.as_str().len(), 200);

    // Multi-type Record mix
    let rec_val = purust_core::Record_k_v::into_value(purust_core::Record_k_v { k: Some(mk_int(7)), v: Some(mk_number(2.5)) });
    assert_eq!(Purs_OptPassesFive::OptPassesFive_recMix(rec_val, 0.5), 10.0);

    println!("OPT5_ALL_OK_${threaded ? 'ARC' : 'RC'}");
}
`;
    writeFileSync(join(dir, 'src_main.rs'), mainRs);
    writeFileSync(join(dir, 'Cargo.toml'), `[package]
name = "opt5_test"
version = "0.1.0"
edition = "2021"

[[bin]]
name = "opt5_test"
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
    const runRes = spawnSync(join(dir, 'target', 'release', 'opt5_test'), [], { encoding: 'utf8' });
    assert.equal(runRes.status, 0, `binary (${threaded ? 'Arc' : 'Rc'}) failed:\n${runRes.stderr}\n${runRes.stdout}`);
    assert.match(runRes.stdout, new RegExp(`OPT5_ALL_OK_${threaded ? 'ARC' : 'RC'}`));
  } finally {
    rmSync(dir, { recursive: true, force: true });
  }
}

test('Ryu, PurustCpBuilder, STStringBuilder, ByteGuard/__stb, and __sl/outline_call pass in Rc mode', () => {
  buildAndRun(false);
});

test('Ryu, PurustCpBuilder, STStringBuilder, ByteGuard/__stb, and __sl/outline_call pass in Arc (--threaded) mode', () => {
  buildAndRun(true);
});
