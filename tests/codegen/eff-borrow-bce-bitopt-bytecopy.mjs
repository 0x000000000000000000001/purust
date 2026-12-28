// Multi-type regression tests for:
// 1. Direct-effect &Value borrowing (__eff_rb), branch-conditional borrowing,
//    earlier-borrow/later-move E0505 liveness safety, closed-record LetBorrow,
//    LetRec view-source borrowing, and StringInto valBorrow + single-pass i32 ASCII narrow.
// 2. Bit-pattern & SWAR BCE passes: split-16 mul-add folding, BCE u32 LE load,
//    BCE 8-byte mismatch scan, BCE 8-byte < K SWAR scan (all8_ge_unchecked),
//    and zero-spill outlined __purust_bce_slow cold fallback.
// 3. Zero-spill cold_hint() in wrapColdFallback & ST BCE, ST.while Strategy U
//    (unsigned-range) + short-circuit || guard BCE, ST.while Strategy D
//    (decreasing STRef + bounded aux STRef with min-bound), ST.for bulk copy/fill
//    (copy_from_slice / copy_within / copy_nonoverlapping / fill), STArrByteGuard (__stg)
//    dynamic promotion fallback, and multi-type Number/Record/ADT/newtype/String coverage.
// 4. PursString::cu_len() 16-byte chunked path + cu_len_total COW cache invalidation,
//    and cycle-free private __sl #[inline].
import assert from 'node:assert/strict';
import test from 'node:test';
import { mkdtempSync, rmSync, writeFileSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { spawnSync } from 'node:child_process';
import { fileURLToPath } from 'node:url';
import { codegenModuleWithLayouts, codegenPreludeWithRenamesAndLayouts } from '../../output/Purust.CodeGen/index.js';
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
  LitBoolean, LitInt, LitNumber, LitString, Number as NumTy, Qualified,
  Record as RecTy, Row, String as StrTy, TypeVar, Unit,
} from '../../output/PureScript.Backend.Optimizer.CoreFn/index.js';
import {
  Abs, Accessor, App, Branch, CtorSaturated, EffectBind, EffectDefer, EffectPure,
  EffectRefNew, EffectRefRead, EffectRefWrite, GetProp, Let, LetRec, Lit, Local,
  Op1, Op2, OpAdd, OpArrayIndex, OpArrayLength, OpBooleanAnd, OpBooleanNot,
  OpBooleanOr, OpEq, OpGt, OpGte, OpIntBitAnd, OpIntBitOr, OpIntBitShiftLeft,
  OpIntBitZeroFillShiftRight, OpIntNum, OpIntOrd, OpIsTag, OpLt, OpLte, OpMultiply,
  OpNotEq, OpNumberNum, OpStringAppend, OpSubtract, Pair, PrimEffect, PrimOp,
  Typed, Var,
} from '../../output/PureScript.Backend.Optimizer.Syntax/index.js';

const M = 'EffBorrowBceBitoptBytecopy';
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
const mulI = (a, b) => new PrimOp(new Op2(new OpIntNum(OpMultiply.value), a, b));
const addN = (a, b) => new PrimOp(new Op2(new OpNumberNum(OpAdd.value), a, b));
const andI = (a, b) => new PrimOp(new Op2(OpIntBitAnd.value, a, b));
const orI = (a, b) => new PrimOp(new Op2(OpIntBitOr.value, a, b));
const shlI = (a, b) => new PrimOp(new Op2(OpIntBitShiftLeft.value, a, b));
const zshrI = (a, b) => new PrimOp(new Op2(OpIntBitZeroFillShiftRight.value, a, b));
const eqI = (a, b) => new PrimOp(new Op2(new OpIntOrd(OpEq.value), a, b));
const neqI = (a, b) => new PrimOp(new Op2(new OpIntOrd(OpNotEq.value), a, b));
const ltI = (a, b) => new PrimOp(new Op2(new OpIntOrd(OpLt.value), a, b));
const lteI = (a, b) => new PrimOp(new Op2(new OpIntOrd(OpLte.value), a, b));
const gtI = (a, b) => new PrimOp(new Op2(new OpIntOrd(OpGt.value), a, b));
const gteI = (a, b) => new PrimOp(new Op2(new OpIntOrd(OpGte.value), a, b));
const bAnd = (a, b) => new PrimOp(new Op2(OpBooleanAnd.value, a, b));
const bOr = (a, b) => new PrimOp(new Op2(OpBooleanOr.value, a, b));
const bNot = (a) => new PrimOp(new Op1(OpBooleanNot.value, a));
const idxArr = (arr, i) => new PrimOp(new Op2(OpArrayIndex.value, arr, i));
const lenArr = (arr) => new PrimOp(new Op1(OpArrayLength.value, arr));

const stTy = (elem) => new ADT('Control.Monad.ST.Internal.ST', ['Control', 'Monad', 'ST', 'Internal', 'ST'], [new TypeVar('h'), elem]);
const stArrTy = (elem) => new ADT('Data.Array.ST.STArray', ['Data', 'Array', 'ST', 'STArray'], [new TypeVar('h'), elem]);
const arrIntTy = new ArrayTy(Int.value);
const arrNumTy = new ArrayTy(NumTy.value);
const arrBoolTy = new ArrayTy(BoolTy.value);
const newtypeCountTy = Int.value; // PureScript newtype Count = Count Int erases to Int in CoreFn
const recTy = new RecTy(new Row([
  new Tuple('tag', Int.value),
  new Tuple('weight', NumTy.value),
  new Tuple('active', BoolTy.value),
  new Tuple('label', StrTy.value),
], Nothing.value));
const tagAdtTy = new ADT('Tag', [M, 'Tag'], []);

const stFor = (lo, hi, idxNm, idxLvl, body) =>
  app(v('Control.Monad.ST.Internal', 'for'), [lo, hi, new Abs([p(idxNm, idxLvl)], new EffectDefer(body))]);
const stWhile = (cond, body) =>
  app(v('Control.Monad.ST.Internal', 'while'), [new EffectDefer(cond), new EffectDefer(body)]);
const stRun = (body) =>
  app(v('Control.Monad.ST.Internal', 'run'), [new EffectDefer(body)]);
const stPokeP = (idx, val, arr) =>
  app(v('Data.Array.ST.Partial', 'poke'), [idx, val, arr]);
const stPeekP = (idx, arr) =>
  app(v('Data.Array.ST.Partial', 'peek'), [idx, arr]);
const stPush = (val, arr) =>
  app(v('Data.Array.ST', 'push'), [val, arr]);

// ---------------------------------------------------------------------------
// 1. Direct-effect __eff_rb + branch-conditional borrow + E0505 liveness + LetBorrow
// ---------------------------------------------------------------------------
const readArrAtEffTy = new Func([arrIntTy, Int.value, BoolTy.value], stTy(Int.value));
const readArrAtEff = typed(readArrAtEffTy, new Abs([p('arr', 0), p('i', 1), p('flag', 2)],
  new EffectDefer(
    new Branch([
      new Pair(loc('flag', 2), new EffectPure(idxArr(loc('arr', 0), loc('i', 1)))),
    ], new EffectPure(lenArr(loc('arr', 0)))))));

// Direct-effect TCO loop where param 0 (arr0) is loop-invariant (&Value) while
// param 1 (arr1) is read in one branch and replaced by a freshly sliced array in a
// top-level self-call branch where arr1 does not appear in freeVariables.
// Param 0 must be borrowed; param 1 must stay owned (preventing E0308 on TCO reassign).
const tcoReassignedArrEffTy = new Func([arrIntTy, arrIntTy, Int.value], stTy(Int.value));
const tcoReassignedArrEff = typed(tcoReassignedArrEffTy, new Abs([p('arr0', 0), p('arr1', 1), p('n', 2)],
  new EffectDefer(
    new Branch([
      new Pair(lteI(loc('n', 2), litI(0)),
        new EffectPure(addI(lenArr(loc('arr0', 0)), lenArr(loc('arr1', 1))))),
    ], app(v(M, 'tcoReassignedArrEff'), [
      loc('arr0', 0),
      app(v('Data.Array', 'slice'), [litI(0), loc('n', 2), loc('arr0', 0)]),
      subI(loc('n', 2), litI(1)),
    ])))));

// Caller passing same Value first as borrowed arg to readArrAtEff, then moving it to length/slice
const borrowThenMoveTy = new Func([arrIntTy, Int.value], stTy(Int.value));
const borrowThenMove = typed(borrowThenMoveTy, new Abs([p('arr', 0), p('i', 1)],
  new EffectDefer(
    new EffectBind(new Just('a'), 2, app(v(M, 'readArrAtEff'), [loc('arr', 0), loc('i', 1), litB(true)]),
      new EffectBind(new Just('b'), 3, app(v(M, 'readArrAtEff'), [loc('arr', 0), litI(0), litB(false)]),
        new EffectPure(addI(loc('a', 2), addI(loc('b', 3), lenArr(loc('arr', 0))))))))));

// Closed-record LetBorrow across Int, Number, Boolean, String, and newtype
const recWeightSummaryTy = new Func([recTy, newtypeCountTy], NumTy.value);
const recWeightSummary = typed(recWeightSummaryTy, new Abs([p('rec', 0), p('cnt', 1)],
  new Let(new Just('r'), 2, loc('rec', 0),
    new Branch([
      new Pair(getProp(loc('r', 2), 'active'),
        addN(getProp(loc('r', 2), 'weight'),
          app(v('Data.Int', 'toNumber'), [addI(getProp(loc('r', 2), 'tag'), loc('cnt', 1))]))),
    ], getProp(loc('r', 2), 'weight')))));

// Local LetRec view-source borrowing (no clone of arr on entry)
const countPrefixEqTy = new Func([arrIntTy, Int.value, Int.value, Int.value], Int.value);
const countPrefixEq = typed(countPrefixEqTy, new Abs([p('arr', 0), p('start', 1), p('end', 2), p('needle', 3)],
  new LetRec(4, [
    new Tuple('go', typed(new Func([Int.value], Int.value), new Abs([p('k', 5)],
      new Branch([
        new Pair(gteI(loc('k', 5), loc('end', 2)), subI(loc('k', 5), loc('start', 1))),
        new Pair(eqI(idxArr(loc('arr', 0), loc('k', 5)), loc('needle', 3)),
          app(loc('go', 4), [addI(loc('k', 5), litI(1))])),
      ], subI(loc('k', 5), loc('start', 1)))))),
  ], app(loc('go', 4), [loc('start', 1)]))));

// StringInto with valBorrow on codes array (calls fromCodePointArray (slice s e arr))
const sliceCodePointsStrTy = new Func([arrIntTy, Int.value, Int.value], StrTy.value);
const sliceCodePointsStr = typed(sliceCodePointsStrTy, new Abs([p('codes', 0), p('s', 1), p('e', 2)],
  app(v('Data.String.CodePoints', 'fromCodePointArray'), [
    app(v('Data.Array', 'slice'), [loc('s', 1), loc('e', 2), loc('codes', 0)]),
  ])));

const wrapSliceIntoTy = new Func([arrIntTy, Int.value, Int.value], StrTy.value);
const wrapSliceInto = typed(wrapSliceIntoTy, new Abs([p('codes', 0), p('s', 1), p('e', 2)],
  new PrimOp(new Op2(OpStringAppend.value,
    litS('<'),
    new PrimOp(new Op2(OpStringAppend.value,
      app(v(M, 'sliceCodePointsStr'), [loc('codes', 0), loc('s', 1), loc('e', 2)]),
      litS('>')))))));

// ---------------------------------------------------------------------------
// 2. BitPatternOpt & SWAR BCE passes
// ---------------------------------------------------------------------------
// 2A. Split-16 mul-add folding (with both negative and positive 32-bit constants)
const split16MulTy = new Func([Int.value], Int.value);
const split16Mul = typed(split16MulTy, new Abs([p('x', 0)],
  addI(
    mulI(andI(loc('x', 0), litI(65535)), litI(-1640531535)),
    shlI(mulI(zshrI(loc('x', 0), litI(16)), litI(-1640531535)), litI(16)))));

// 2B. BCE 4-byte LE load fusion in stride-4 TCO loop (masked & unmasked)
const sumU32LeLoopTy = new Func([arrIntTy, Int.value, Int.value, Int.value], Int.value);
const sumU32LeLoop = typed(sumU32LeLoopTy, new Abs([p('buf', 0), p('i', 1), p('lim', 2), p('acc', 3)],
  new Branch([
    new Pair(lteI(loc('i', 1), loc('lim', 2)),
      new Let(new Just('w'), 4,
        orI(
          orI(
            andI(idxArr(loc('buf', 0), loc('i', 1)), litI(255)),
            shlI(andI(idxArr(loc('buf', 0), addI(loc('i', 1), litI(1))), litI(255)), litI(8))),
          orI(
            shlI(andI(idxArr(loc('buf', 0), addI(loc('i', 1), litI(2))), litI(255)), litI(16)),
            shlI(andI(idxArr(loc('buf', 0), addI(loc('i', 1), litI(3))), litI(255)), litI(24)))),
        app(v(M, 'sumU32LeLoop'), [loc('buf', 0), addI(loc('i', 1), litI(4)), loc('lim', 2), addI(loc('acc', 3), loc('w', 4))]))),
  ], loc('acc', 3))));

// 2C. BCE 8-byte mismatch scan in co-moving 2-ptr TCO loop (returns exact mismatch index p1 + k)
const mkMismatchChain = (k, base) =>
  k === 8
    ? base
    : new Branch([
        new Pair(
          neqI(
            idxArr(loc('buf', 0), k === 0 ? loc('p1', 1) : addI(loc('p1', 1), litI(k))),
            idxArr(loc('buf', 0), k === 0 ? loc('p2', 2) : addI(loc('p2', 2), litI(k)))),
          k === 0 ? loc('p1', 1) : addI(loc('p1', 1), litI(k))),
      ], mkMismatchChain(k + 1, base));
const match8LoopTy = new Func([arrIntTy, Int.value, Int.value, Int.value], Int.value);
const match8Loop = typed(match8LoopTy, new Abs([p('buf', 0), p('p1', 1), p('p2', 2), p('lim', 3)],
  new Branch([
    new Pair(lteI(addI(loc('p1', 1), litI(8)), loc('lim', 3)),
      mkMismatchChain(0, app(v(M, 'match8Loop'), [loc('buf', 0), addI(loc('p1', 1), litI(8)), addI(loc('p2', 2), litI(8)), loc('lim', 3)]))),
  ], loc('p1', 1))));

// 2D. BCE 8-byte < K SWAR scan (all8_ge_unchecked) via Let readAliases
const scanGe14LoopTy = new Func([arrIntTy, Int.value, Int.value], Int.value);
const scanGe14Loop = typed(scanGe14LoopTy, new Abs([p('buf', 0), p('lim', 1), p('i', 2)],
  new Branch([
    new Pair(ltI(loc('i', 2), loc('lim', 1)),
      new Let(new Just('c0'), 3, idxArr(loc('buf', 0), loc('i', 2)),
      new Let(new Just('c1'), 4, idxArr(loc('buf', 0), addI(loc('i', 2), litI(1))),
      new Let(new Just('c2'), 5, idxArr(loc('buf', 0), addI(loc('i', 2), litI(2))),
      new Let(new Just('c3'), 6, idxArr(loc('buf', 0), addI(loc('i', 2), litI(3))),
      new Let(new Just('c4'), 7, idxArr(loc('buf', 0), addI(loc('i', 2), litI(4))),
      new Let(new Just('c5'), 8, idxArr(loc('buf', 0), addI(loc('i', 2), litI(5))),
      new Let(new Just('c6'), 9, idxArr(loc('buf', 0), addI(loc('i', 2), litI(6))),
      new Let(new Just('c7'), 10, idxArr(loc('buf', 0), addI(loc('i', 2), litI(7))),
        new Branch([
          new Pair(
            gteI(
              orI(orI(orI(subI(loc('c0', 3), litI(14)), subI(loc('c1', 4), litI(14))),
                      orI(subI(loc('c2', 5), litI(14)), subI(loc('c3', 6), litI(14)))),
                  orI(orI(subI(loc('c4', 7), litI(14)), subI(loc('c5', 8), litI(14))),
                      orI(subI(loc('c6', 9), litI(14)), subI(loc('c7', 10), litI(14))))),
              litI(0)),
            app(v(M, 'scanGe14Loop'), [loc('buf', 0), loc('lim', 1), addI(loc('i', 2), litI(8))])),
        ], loc('i', 2))))))))))),
  ], loc('i', 2))));

// ---------------------------------------------------------------------------
// 3. ST.while Strategy U + short-circuit || guard BCE, Strategy D, ST.for bulk copy/fill,
//    STArrByteGuard (__stg) dynamic promotion, and Number ST.for BCE
// ---------------------------------------------------------------------------
// 3A. Strategy U (opaque step on ipRef) + short-circuit || guard proving cand in [dictStart, ip)
const strategyUWhileTy = new Func([arrIntTy, Int.value, Int.value, Int.value], Int.value);
const strategyUWhile = typed(strategyUWhileTy, new Abs([p('inp', 0), p('start', 1), p('lim', 2), p('dictStart', 3)],
  stRun(
    new EffectBind(new Just('ipRef'), 4, new PrimEffect(new EffectRefNew(loc('start', 1))),
    new EffectBind(new Just('sumRef'), 5, new PrimEffect(new EffectRefNew(litI(0))),
    new EffectBind(new Just('_w'), 6,
      stWhile(
        new EffectBind(new Just('ip0'), 7, new PrimEffect(new EffectRefRead(loc('ipRef', 4))),
          new EffectPure(lteI(loc('ip0', 7), loc('lim', 2)))),
        new EffectBind(new Just('ip'), 8, new PrimEffect(new EffectRefRead(loc('ipRef', 4))),
        new Let(new Just('b0'), 9, andI(idxArr(loc('inp', 0), loc('ip', 8)), litI(255)),
        new Let(new Just('b1'), 10, andI(idxArr(loc('inp', 0), addI(loc('ip', 8), litI(1))), litI(255)),
        new Let(new Just('cand'), 11, subI(loc('ip', 8), litI(2)),
        new Let(new Just('diff'), 12, subI(loc('ip', 8), loc('cand', 11)),
        new EffectBind(new Just('_m'), 13,
          new Branch([
            new Pair(
              bOr(ltI(loc('cand', 11), loc('dictStart', 3)),
              bOr(lteI(loc('diff', 12), litI(0)),
              bOr(neqI(andI(idxArr(loc('inp', 0), loc('cand', 11)), litI(255)), loc('b0', 9)),
                  neqI(andI(idxArr(loc('inp', 0), addI(loc('cand', 11), litI(1))), litI(255)), loc('b1', 10))))),
              new EffectPure(v('Data.Unit', 'unit'))),
          ],
            new EffectBind(new Just('cur'), 14, new PrimEffect(new EffectRefRead(loc('sumRef', 5))),
              new PrimEffect(new EffectRefWrite(loc('sumRef', 5), addI(loc('cur', 14), litI(1)))))),
          // Opaque step (conditional jump to trigger Strategy U instead of static monotonic)
          new PrimEffect(new EffectRefWrite(loc('ipRef', 4),
            new Branch([
              new Pair(eqI(loc('b0', 9), litI(99)), addI(loc('lim', 2), litI(1))),
              new Pair(eqI(loc('b0', 9), litI(98)), litI(-5)), // triggers negative exit -> cold fallback!
            ], addI(loc('ip', 8), litI(1)))))))))))),
      new PrimEffect(new EffectRefRead(loc('sumRef', 5)))))))));

// 3B. Strategy D: decreasing curRef (cur >= minPos && rem > 0) + bounded bestLenRef (min(nice, maxLen))
const strategyDWhileTy = new Func([arrIntTy, stArrTy(Int.value), Int.value, Int.value, Int.value, Int.value, Int.value], stTy(Int.value));
const strategyDWhile = typed(strategyDWhileTy, new Abs([p('inp', 0), p('prev', 1), p('firstCand', 2), p('minPos', 3), p('maxLen', 4), p('niceLen', 5), p('initBest', 6)],
  new EffectDefer(
    new EffectBind(new Just('bestRef'), 7, new PrimEffect(new EffectRefNew(loc('initBest', 6))),
    new EffectBind(new Just('candRef'), 8, new PrimEffect(new EffectRefNew(loc('firstCand', 2))),
    new EffectBind(new Just('remRef'), 9, new PrimEffect(new EffectRefNew(litI(16))),
    new EffectBind(new Just('_w'), 10,
      stWhile(
        new EffectBind(new Just('c'), 11, new PrimEffect(new EffectRefRead(loc('candRef', 8))),
          new Branch([
            new Pair(ltI(loc('c', 11), loc('minPos', 3)), new EffectPure(litB(false))),
          ], new EffectBind(new Just('r'), 12, new PrimEffect(new EffectRefRead(loc('remRef', 9))),
               new EffectPure(gtI(loc('r', 12), litI(0)))))),
        new EffectBind(new Just('cand'), 13, new PrimEffect(new EffectRefRead(loc('candRef', 8))),
        new EffectBind(new Just('rem'), 14, new PrimEffect(new EffectRefRead(loc('remRef', 9))),
        new EffectBind(new Just('_r'), 15, new PrimEffect(new EffectRefWrite(loc('remRef', 9), subI(loc('rem', 14), litI(1)))),
        new EffectBind(new Just('best'), 16, new PrimEffect(new EffectRefRead(loc('bestRef', 7))),
        new EffectBind(new Just('_chk'), 17,
          new Branch([
            new Pair(
              bAnd(eqI(idxArr(loc('inp', 0), addI(loc('cand', 13), loc('best', 16))), litI(42)),
              bAnd(eqI(idxArr(loc('inp', 0), subI(addI(loc('cand', 13), loc('best', 16)), litI(1))), litI(41)),
                   eqI(idxArr(loc('inp', 0), loc('cand', 13)), litI(10)))),
              new Let(new Just('mLen'), 18, addI(loc('best', 16), litI(2)),
                new Branch([
                  new Pair(gtI(loc('mLen', 18), loc('best', 16)),
                    new EffectBind(new Just('_wb'), 19, new PrimEffect(new EffectRefWrite(loc('bestRef', 7), loc('mLen', 18))),
                      new Branch([
                        new Pair(bOr(gteI(loc('mLen', 18), loc('niceLen', 5)), gteI(loc('mLen', 18), loc('maxLen', 4))),
                          new EffectBind(new Just('_z'), 20, new PrimEffect(new EffectRefWrite(loc('remRef', 9), litI(0))),
                            new EffectPure(v('Data.Unit', 'unit')))),
                      ], new EffectPure(v('Data.Unit', 'unit'))))),
                ], new EffectPure(v('Data.Unit', 'unit'))))),
          ], new EffectPure(v('Data.Unit', 'unit'))),
        new EffectBind(new Just('nxt'), 21, stPeekP(andI(loc('cand', 13), litI(31)), loc('prev', 1)),
          new PrimEffect(new EffectRefWrite(loc('candRef', 8),
            new Branch([new Pair(gteI(loc('nxt', 21), loc('cand', 13)), litI(-1))], loc('nxt', 21))))))))))),
      new PrimEffect(new EffectRefRead(loc('bestRef', 7))))))))));

// 3C. ST.for bulk byte copy (distinct src -> dst, stride 4) + same-array copy (stride 4) + fill (stride 4)
//     plus STArrByteGuard (__stg) dynamic promotion when writing a non-byte sentinel
const bulkByteOpsWorkerTy = new Func([arrIntTy, stArrTy(Int.value), Int.value, Int.value, Int.value, Int.value], stTy(Int.value));
const bulkByteOpsWorker = typed(bulkByteOpsWorkerTy, new Abs([p('src', 0), p('dst', 1), p('n4', 2), p('dOff', 3), p('fillV', 4), p('sentinel', 5)],
  new EffectDefer(
    // Distinct-array stride-4 copy
    new EffectBind(new Just('_c1'), 6,
      stFor(litI(0), loc('n4', 2), 'i', 7,
        new Let(new Just('si'), 8, shlI(loc('i', 7), litI(2)),
        new Let(new Just('di'), 9, addI(loc('dOff', 3), loc('si', 8)),
        new EffectBind(new Just('_p0'), 10, stPokeP(loc('di', 9), andI(idxArr(loc('src', 0), loc('si', 8)), litI(255)), loc('dst', 1)),
        new EffectBind(new Just('_p1'), 11, stPokeP(addI(loc('di', 9), litI(1)), andI(idxArr(loc('src', 0), addI(loc('si', 8), litI(1))), litI(255)), loc('dst', 1)),
        new EffectBind(new Just('_p2'), 12, stPokeP(addI(loc('di', 9), litI(2)), andI(idxArr(loc('src', 0), addI(loc('si', 8), litI(2))), litI(255)), loc('dst', 1)),
          stPokeP(addI(loc('di', 9), litI(3)), andI(idxArr(loc('src', 0), addI(loc('si', 8), litI(3))), litI(255)), loc('dst', 1)))))))),
    // Optional non-byte write (makes this worker eligible for __stg, NOT __stb!)
    new EffectBind(new Just('_s'), 13,
      new Branch([
        new Pair(neqI(loc('sentinel', 5), litI(0)), stPokeP(litI(0), loc('sentinel', 5), loc('dst', 1))),
      ], new EffectPure(v('Data.Unit', 'unit'))),
      stPeekP(litI(0), loc('dst', 1)))))));

// Byte-safe worker (STArrByte __stb) exercising same-array stride-4 copy (copy_within & copy_nonoverlapping) + fill
const sameArrCopyAndFillTy = new Func([stArrTy(Int.value), Int.value, Int.value, Int.value, Int.value], stTy(Unit.value));
const sameArrCopyAndFill = typed(sameArrCopyAndFillTy, new Abs([p('buf', 0), p('sOff', 1), p('dOff', 2), p('n4', 3), p('mode', 4)],
  new EffectDefer(
    new Branch([
      new Pair(eqI(loc('mode', 4), litI(0)),
        // Fill mode (byte-safe literal 0x5A)
        stFor(litI(0), loc('n4', 3), 'i', 5,
          new Let(new Just('di'), 6, addI(loc('dOff', 2), shlI(loc('i', 5), litI(2))),
          new EffectBind(new Just('_f0'), 7, stPokeP(loc('di', 6), litI(90), loc('buf', 0)),
          new EffectBind(new Just('_f1'), 8, stPokeP(addI(loc('di', 6), litI(1)), litI(90), loc('buf', 0)),
          new EffectBind(new Just('_f2'), 9, stPokeP(addI(loc('di', 6), litI(2)), litI(90), loc('buf', 0)),
            stPokeP(addI(loc('di', 6), litI(3)), litI(90), loc('buf', 0)))))))),
    ],
      // Same-array stride-4 copy
      stFor(litI(0), loc('n4', 3), 'j', 10,
        new Let(new Just('si'), 11, addI(loc('sOff', 1), shlI(loc('j', 10), litI(2))),
        new Let(new Just('di'), 12, addI(loc('dOff', 2), shlI(loc('j', 10), litI(2))),
        new EffectBind(new Just('b0'), 13, stPeekP(loc('si', 11), loc('buf', 0)),
        new EffectBind(new Just('b1'), 14, stPeekP(addI(loc('si', 11), litI(1)), loc('buf', 0)),
        new EffectBind(new Just('b2'), 15, stPeekP(addI(loc('si', 11), litI(2)), loc('buf', 0)),
        new EffectBind(new Just('b3'), 16, stPeekP(addI(loc('si', 11), litI(3)), loc('buf', 0)),
        new EffectBind(new Just('_w0'), 17, stPokeP(loc('di', 12), loc('b0', 13), loc('buf', 0)),
        new EffectBind(new Just('_w1'), 18, stPokeP(addI(loc('di', 12), litI(1)), loc('b1', 14), loc('buf', 0)),
        new EffectBind(new Just('_w2'), 19, stPokeP(addI(loc('di', 12), litI(2)), loc('b2', 15), loc('buf', 0)),
          stPokeP(addI(loc('di', 12), litI(3)), loc('b3', 16), loc('buf', 0))))))))))))))));

// 3D. Multi-type ST.for BCE on Array Number (verifies zero-spill cold_hint() & IEEE-754 -0.0/NaN/Inf)
const forNumberSumTy = new Func([arrNumTy, Int.value], NumTy.value);
const forNumberSum = typed(forNumberSumTy, new Abs([p('xs', 0), p('n', 1)],
  stRun(
    new EffectBind(new Just('acc'), 2, new PrimEffect(new EffectRefNew(litN(-0.0))),
    new EffectBind(new Just('_f'), 3,
      stFor(litI(0), loc('n', 1), 'i', 4,
        new EffectBind(new Just('cur'), 5, new PrimEffect(new EffectRefRead(loc('acc', 2))),
          new PrimEffect(new EffectRefWrite(loc('acc', 2), addN(loc('cur', 5), idxArr(loc('xs', 0), loc('i', 4))))))),
      new PrimEffect(new EffectRefRead(loc('acc', 2))))))));

// 3E. ADT + Boolean helper (multi-type coverage)
const tagScoreTy = new Func([tagAdtTy, arrBoolTy, Int.value], Int.value);
const tagScore = typed(tagScoreTy, new Abs([p('t', 0), p('flags', 1), p('i', 2)],
  new Branch([
    new Pair(idxArr(loc('flags', 1), loc('i', 2)),
      new Branch([
        new Pair(new PrimOp(new Op1(new OpIsTag(q(M, 'TagA')), loc('t', 0))), litI(10)),
      ], litI(20))),
  ], litI(0))));

// ---------------------------------------------------------------------------
// 4. Cycle-free __sl #[inline] vs mutually-recursive non-inlined group
// ---------------------------------------------------------------------------
const selfRecSlHelperTy = new Func([arrIntTy, Int.value, Int.value, Int.value], Int.value);
const selfRecSlHelper = typed(selfRecSlHelperTy, new Abs([p('xs', 0), p('i', 1), p('n', 2), p('acc', 3)],
  new Branch([
    new Pair(ltI(loc('i', 1), loc('n', 2)),
      app(v(M, 'selfRecSlHelper'), [loc('xs', 0), addI(loc('i', 1), litI(1)), loc('n', 2), addI(loc('acc', 3), idxArr(loc('xs', 0), loc('i', 1)))])),
  ], loc('acc', 3))));

const callSelfRecSlTy = new Func([arrIntTy, Int.value], Int.value);
const callSelfRecSl = typed(callSelfRecSlTy, new Abs([p('xs', 0), p('n', 1)],
  app(v(M, 'selfRecSlHelper'), [loc('xs', 0), litI(0), loc('n', 1), litI(0)])));

const moduleBindings = [
  { recursive: false, bindings: [new Tuple('readArrAtEff', readArrAtEff)] },
  { recursive: true, bindings: [new Tuple('tcoReassignedArrEff', tcoReassignedArrEff)] },
  { recursive: false, bindings: [new Tuple('borrowThenMove', borrowThenMove)] },
  { recursive: false, bindings: [new Tuple('recWeightSummary', recWeightSummary)] },
  { recursive: false, bindings: [new Tuple('countPrefixEq', countPrefixEq)] },
  { recursive: false, bindings: [new Tuple('sliceCodePointsStr', sliceCodePointsStr)] },
  { recursive: false, bindings: [new Tuple('wrapSliceInto', wrapSliceInto)] },
  { recursive: false, bindings: [new Tuple('split16Mul', split16Mul)] },
  { recursive: true, bindings: [new Tuple('sumU32LeLoop', sumU32LeLoop)] },
  { recursive: true, bindings: [new Tuple('match8Loop', match8Loop)] },
  { recursive: true, bindings: [new Tuple('scanGe14Loop', scanGe14Loop)] },
  { recursive: false, bindings: [new Tuple('strategyUWhile', strategyUWhile)] },
  { recursive: false, bindings: [new Tuple('strategyDWhile', strategyDWhile)] },
  { recursive: false, bindings: [new Tuple('bulkByteOpsWorker', bulkByteOpsWorker)] },
  { recursive: false, bindings: [new Tuple('sameArrCopyAndFill', sameArrCopyAndFill)] },
  { recursive: false, bindings: [new Tuple('forNumberSum', forNumberSum)] },
  { recursive: false, bindings: [new Tuple('tagScore', tagScore)] },
  { recursive: true, bindings: [new Tuple('selfRecSlHelper', selfRecSlHelper)] },
  { recursive: false, bindings: [new Tuple('callSelfRecSl', callSelfRecSl)] },
];

const arities = mapFromFoldable(ordString)(foldableArray)([
  new Tuple('Data_Int_toNumber', new Func([Int.value], NumTy.value)),
  new Tuple('Data_Array_slice', new Func([Int.value, Int.value, arrIntTy], arrIntTy)),
  new Tuple('Data_String_CodePoints_fromCodePointArray', new Func([arrIntTy], StrTy.value)),
  new Tuple(`${M}_readArrAtEff`, readArrAtEffTy),
  new Tuple(`${M}_tcoReassignedArrEff`, tcoReassignedArrEffTy),
  new Tuple(`${M}_borrowThenMove`, borrowThenMoveTy),
  new Tuple(`${M}_recWeightSummary`, recWeightSummaryTy),
  new Tuple(`${M}_countPrefixEq`, countPrefixEqTy),
  new Tuple(`${M}_sliceCodePointsStr`, sliceCodePointsStrTy),
  new Tuple(`${M}_wrapSliceInto`, wrapSliceIntoTy),
  new Tuple(`${M}_split16Mul`, split16MulTy),
  new Tuple(`${M}_sumU32LeLoop`, sumU32LeLoopTy),
  new Tuple(`${M}_match8Loop`, match8LoopTy),
  new Tuple(`${M}_scanGe14Loop`, scanGe14LoopTy),
  new Tuple(`${M}_strategyUWhile`, strategyUWhileTy),
  new Tuple(`${M}_strategyDWhile`, strategyDWhileTy),
  new Tuple(`${M}_bulkByteOpsWorker`, bulkByteOpsWorkerTy),
  new Tuple(`${M}_sameArrCopyAndFill`, sameArrCopyAndFillTy),
  new Tuple(`${M}_forNumberSum`, forNumberSumTy),
  new Tuple(`${M}_tagScore`, tagScoreTy),
  new Tuple(`${M}_selfRecSlHelper`, selfRecSlHelperTy),
  new Tuple(`${M}_callSelfRecSl`, callSelfRecSlTy),
]);

const shapes = ['active,label,tag,weight', 'index,value'];
const shapeSet = setFromFoldable(foldableArray)(ordString)(shapes);
const modCode = codegenModuleWithLayouts(emptyMap)({
  threaded: false,
  moduleValues: emptySet,
  moduleExports: setFromFoldable(foldableArray)(ordString)([
    'readArrAtEff', 'tcoReassignedArrEff', 'borrowThenMove', 'recWeightSummary', 'countPrefixEq',
    'sliceCodePointsStr', 'wrapSliceInto', 'split16Mul', 'sumU32LeLoop',
    'match8Loop', 'scanGe14Loop', 'strategyUWhile', 'strategyDWhile',
    'bulkByteOpsWorker', 'sameArrCopyAndFill', 'forNumberSum', 'tagScore',
    'callSelfRecSl',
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
  exports: [],
  dataDecls: [{ name: 'Tag', vars: [], constructors: [{ name: 'TagA', fields: [] }, { name: 'TagB', fields: [] }] }],
  classDecls: [],
})({
  name: M,
  foreign: emptySet,
  bindings: moduleBindings,
});

test('structural codegen assertions for EffBorrow, BitPatternOpt, SWAR BCE, Strategy U/D, ByteCopy/Fill, __stg, cold_hint, and __sl inline', () => {
  const fnSlice = (name, nextName) => {
    const start = modCode.indexOf(name);
    assert.ok(start >= 0, `expected ${name} in generated Rust`);
    const end = nextName ? modCode.indexOf(nextName, start + 1) : modCode.length;
    return modCode.slice(start, end >= 0 ? end : modCode.length);
  };

  // 1. Direct-effect __eff_rb + LetRec view-source borrow + StringInto valBorrow
  assert.match(modCode, new RegExp(`pub fn ${M}_readArrAtEff__eff_rb<[^>]*>\\(purs_local_0: &'__rb crate::UnknownType`),
    'readArrAtEff must emit __eff_rb borrowing arr as &Value');
  assert.match(modCode, new RegExp(`pub fn ${M}_tcoReassignedArrEff__eff_rb<[^>]*>\\(purs_local_0: &'__rb crate::UnknownType, mut purs_local_1: crate::UnknownType`),
    'tcoReassignedArrEff must borrow invariant param 0 and keep TCO-reassigned param 1 owned');
  assert.match(modCode, new RegExp(`pub fn ${M}_sliceCodePointsStr__into\\(purs_local_0: &crate::UnknownType`),
    'sliceCodePointsStr__into must borrow codes as &Value');
  const prefFn = fnSlice(`pub fn ${M}_countPrefixEq__vborrow`, `pub fn ${M}_countPrefixEq(`);
  assert.match(prefFn, /fn [A-Za-z0-9_]+_rec_0_impl\(purs_local_0: &crate::UnknownType/,
    'local LetRec view loop must borrow its source array without cloning');

  // 2. BitPatternOpt & SWAR BCE + outlined __purust_bce_slow
  const mulFn = fnSlice(`pub fn ${M}_split16Mul`, `fn ${M}_sumU32LeLoop`);
  assert.match(mulFn, /wrapping_mul\(/, 'split16Mul must fold split-16 mul-add into wrapping_mul');
  assert.doesNotMatch(mulFn, /65535/, 'split16Mul must eliminate split-16 mask');

  const u32Fn = fnSlice(`fn ${M}_sumU32LeLoop`, `fn ${M}_match8Loop`);
  assert.match(u32Fn, /get_unchecked_u32_le(?:_masked)?\(|from_le_bytes/, 'sumU32LeLoop must fuse 4-byte LE load');
  assert.match(u32Fn, /__purust_bce_slow/, 'sumU32LeLoop must outline cold BCE fallback');

  const m8Fn = fnSlice(`fn ${M}_match8Loop`, `fn ${M}_scanGe14Loop`);
  assert.match(m8Fn, /mismatch8_(?:bytes_)?unchecked\(/, 'match8Loop must fuse 8-byte equality/mismatch scan');

  const geFn = fnSlice(`fn ${M}_scanGe14Loop`, `pub fn ${M}_strategyUWhile`);
  assert.match(geFn, /all8_ge_unchecked\(/, 'scanGe14Loop must fuse 8-byte < K SWAR scan');

  // 3. Strategy U + short-circuit || guard, Strategy D, ByteCopy/Fill, __stg, zero-spill cold_hint
  const suFn = fnSlice(`pub fn ${M}_strategyUWhile`, `pub fn ${M}_strategyDWhile`);
  assert.match(suFn, /as u64\) <= /, 'strategyUWhile must emit unsigned-range while guard');
  assert.match(suFn, /get_unchecked\(/, 'strategyUWhile must elide bounds checks for ip and ||-guarded cand');
  assert.doesNotMatch(suFn, /cold_call\(/, 'strategyUWhile with STRefs must not capture &mut in cold_call');

  const sdFn = fnSlice(`pub fn ${M}_strategyDWhile__st`, `pub fn ${M}_strategyDWhile__eff`);
  assert.match(sdFn, /\.min\(/, 'strategyDWhile must guard against min(niceLen, maxLen)');
  assert.match(sdFn, /get_unchecked\(\(\(purs_local_13 \+ purs_local_16\)/, 'strategyDWhile must elide cand + best bounds check');
  assert.match(sdFn, /get_unchecked\(\(\(purs_local_13 \+ purs_local_16 - 1_i64\)/, 'strategyDWhile must elide cand + best - 1 bounds check');
  assert.match(sdFn, /purust_core::cold_hint\(\)/, 'strategyDWhile must use cold_hint()');
  assert.doesNotMatch(sdFn, /cold_call\(/, 'strategyDWhile with STRefs must not use cold_call');

  const bulkFn = fnSlice(`fn ${M}_bulkByteOpsWorker__stg`, `pub fn ${M}_sameArrCopyAndFill`);
  assert.match(bulkFn, /PurustSTByteGuard/, 'non-byte-safe single-STArrInt worker must emit __stg');
  assert.match(bulkFn, /copy_from_slice\(/, 'distinct-array stride-4 copy must emit copy_from_slice for >= 64B');
  assert.match(bulkFn, /copy_nonoverlapping\(/, 'distinct-array stride-4 copy must emit inline word loop for < 64B');

  const sameFn = fnSlice(`pub fn ${M}_sameArrCopyAndFill__stb`, `pub fn ${M}_forNumberSum`);
  assert.match(sameFn, /copy_within\(/, 'same-array stride-4 copy must emit copy_within for >= 64B');
  assert.match(sameFn, /copy_nonoverlapping\(/, 'same-array stride-4 copy must emit inline 4B copy_nonoverlapping');
  assert.match(sameFn, /\.fill\(/, 'constant-byte fill must emit .fill() for >= 32B');

  const numFn = fnSlice(`pub fn ${M}_forNumberSum`, `pub fn ${M}_tagScore`);
  assert.match(numFn, /__purust_nsl_purs_local_0\.get_unchecked\(/, 'forNumberSum must elide f64 slice bounds checks');
  assert.doesNotMatch(numFn, /cold_call\(/, 'forNumberSum with STRef must use cold_hint(), not cold_call()');

  // 4. Cycle-free self-recursive TCO __sl helper gets #[inline]
  assert.match(modCode, new RegExp(`#\\[inline\\]\\nfn ${M}_selfRecSlHelper__sl`),
    'cycle-free self-recursive TCO __sl helper must get #[inline]');
});

function buildAndRun(threaded) {
  const runtime = fileURLToPath(
    new URL(threaded ? '../../runtime/perceus_ptr/src/threaded.rs' : '../../runtime/perceus_ptr/src/local.rs', import.meta.url)
  );
  const preludeRaw = codegenPreludeWithRenamesAndLayouts(emptyMap)(emptyMap)(shapes);
  const stFfiRaw = stArrayFfiCoreSource + stArrayFfiOpsSource;
  const prelude = threaded ? threadedPrelude(preludeRaw) : preludeRaw;
  const stFfi = threaded ? threadedRust(stFfiRaw) : stFfiRaw;
  const body = threaded ? threadedRust(modCode) : modCode;
  const rc = threaded ? 'std::sync::Arc' : 'std::rc::Rc';

  const src = `${prelude}
extern crate self as purust_core;
#[path = ${JSON.stringify(runtime)}] mod perceus_ptr;

#[allow(non_snake_case)]
mod Purs_Data_Unit {
    pub fn Data_Unit_unit() -> crate::UnknownType { crate::Value::Unit }
}
#[allow(non_snake_case)]
mod Purs_Data_Int {
    #[inline] pub fn Data_Int_toNumber(n: i64) -> f64 { n as f64 }
}
#[allow(non_snake_case)]
mod Purs_Data_Array_ST {
    use crate::purust_core;
    use crate::purust_core::*;
    ${stFfi}
    pub fn new_bytes_arr(v: Vec<u8>) -> UnknownType {
        purust_st_array_box(PurustSTBuf::Bytes(v))
    }
    pub fn new_ints32_arr(v: Vec<i32>) -> UnknownType {
        purust_st_array_box(PurustSTBuf::Int32s(v))
    }
}
#[allow(non_snake_case)]
mod Purs_Data_Array_ST_Partial {
    use crate::purust_core::*;
    use crate::Purs_Data_Array_ST::*;
    pub fn Data_Array_ST_Partial_peek_ref_now(idx: i64, arr: &UnknownType) -> UnknownType {
        let a = purust_st_array(arr);
        let g = a.lock();
        let u = usize::try_from(idx).expect("neg");
        match &*g {
            PurustSTBuf::Bytes(v) => mk_int(v[u] as i64),
            PurustSTBuf::Int32s(v) => mk_int(v[u] as i64),
            PurustSTBuf::Boxed(v) => v[u].clone(),
            _ => unreachable!(),
        }
    }
    pub fn Data_Array_ST_Partial_poke_ref_now(idx: i64, val: UnknownType, arr: &UnknownType) -> UnknownType {
        let a = purust_st_array(arr);
        let mut g = a.lock();
        let u = usize::try_from(idx).expect("neg");
        let iv = val.unwrap_int();
        match &mut *g {
            PurustSTBuf::Bytes(v) => {
                if (iv as u64) <= 255 { v[u] = iv as u8; }
                else {
                    let mut p: Vec<i32> = v.iter().map(|&b| b as i32).collect();
                    p[u] = iv as i32;
                    *g = PurustSTBuf::Int32s(p);
                }
            }
            PurustSTBuf::Int32s(v) => { v[u] = iv as i32; }
            PurustSTBuf::Boxed(v) => { v[u] = val; }
            _ => unreachable!(),
        }
        Value::Unit
    }
}
use Purs_Data_Unit::*;
use Purs_Data_Int::*;
use Purs_Data_Array_ST::*;
use Purs_Data_Array_ST_Partial::*;

${body}

fn main() {
    // 1. Direct-effect __eff_rb + E0505 earlier-borrow/later-move + LetBorrow + LetRec + StringInto
    let arr_b = mk_byte_array(vec![10, 20, 30, 40]);
    assert_eq!(${M}_borrowThenMove__eff_rb(&arr_b, 2).unwrap_int(), 30 + 4 + 4);
    let rec_a = Record_active_label_tag_weight::into_value(Record_active_label_tag_weight {
        active: Some(mk_bool(true)), label: Some(mk_string("hi")),
        tag: Some(mk_int(3)), weight: Some(mk_number(1.25)),
    });
    assert_eq!(${M}_recWeightSummary(rec_a, 4), 8.25);
    let rec_neg0 = Record_active_label_tag_weight::into_value(Record_active_label_tag_weight {
        active: Some(mk_bool(false)), label: Some(mk_string("")),
        tag: Some(mk_int(0)), weight: Some(mk_number(-0.0)),
    });
    let w0 = ${M}_recWeightSummary(rec_neg0, 0);
    assert!(w0 == 0.0 && w0.is_sign_negative());
    let rec_nan = Record_active_label_tag_weight::into_value(Record_active_label_tag_weight {
        active: Some(mk_bool(true)), label: Some(mk_string("")),
        tag: Some(mk_int(1)), weight: Some(mk_number(f64::NAN)),
    });
    assert!(${M}_recWeightSummary(rec_nan, 2).is_nan());

    // LetRec view-source borrow (ByteArray + Int32Array + empty)
    assert_eq!(${M}_countPrefixEq(mk_byte_array(vec![35, 35, 35, 32, 65]), 0, 5, 35), 3);
    assert_eq!(${M}_countPrefixEq(mk_int32_array(vec![35, 35, 8364, 35]), 0, 4, 35), 2);
    assert_eq!(${M}_countPrefixEq(Value::EmptyArray, 0, 0, 35), 0);

    // StringInto with valBorrow + single-pass 4-wide purust_from_code_point_i32_into
    // (ASCII, mixed ASCII + BMP '€'/'é', astral '😀', and slice boundaries)
    let mixed_cps = mk_int32_array(vec![65, 66, 67, 68, 69, 70, 0x20AC, 0xE9, 0x1F600, 90]);
    let s_ascii = ${M}_wrapSliceInto(mixed_cps.clone(), 0, 6);
    assert_eq!(s_ascii.as_str(), "<ABCDEF>");
    assert!(s_ascii.is_ascii_fast());
    let s_mixed = ${M}_wrapSliceInto(mixed_cps.clone(), 0, 10);
    assert_eq!(s_mixed.as_str(), PursString::from_utf8_slice("<ABCDEF€é😀Z>").as_str());
    assert!(!s_mixed.is_ascii_fast());
    let s_byte = ${M}_wrapSliceInto(mk_byte_array(b"hello world!".to_vec()), 6, 11);
    assert_eq!(s_byte.as_str(), "<world>");
    let s_empty = ${M}_wrapSliceInto(mixed_cps, 4, 4);
    assert_eq!(s_empty.as_str(), "<>");

    // 2A. Split-16 mul-add folding (0, 1, -1, 0x12345678, i32::MIN, i32::MAX)
    for x in [0i64, 1, -1, 0x12345678, i32::MIN as i64, i32::MAX as i64] {
        let expected = ((x as i32).wrapping_mul(-1640531535_i32)) as i64;
        assert_eq!(${M}_split16Mul(x), expected, "split16Mul({})", x);
    }

    // 2B. BCE 4-byte LE load fusion (ByteArray, Int32Array, IntArray, cold fallback)
    let le_bytes: Vec<u8> = (1..=20).collect();
    let exp_u32 = |s: &[u8], lim: i64| -> i64 {
        let mut acc = 0i32;
        let mut i = 0i64;
        while i <= lim {
            let u = i as usize;
            let w = (s[u] as i32) | ((s[u+1] as i32) << 8) | ((s[u+2] as i32) << 16) | ((s[u+3] as i32) << 24);
            acc = acc.wrapping_add(w);
            i += 4;
        }
        acc as i64
    };
    assert_eq!(${M}_sumU32LeLoop(mk_byte_array(le_bytes.clone()), 0, 16, 0), exp_u32(&le_bytes, 16));
    assert_eq!(${M}_sumU32LeLoop(mk_int32_array(le_bytes.iter().map(|&b| b as i32).collect()), 0, 16, 0), exp_u32(&le_bytes, 16));
    assert_eq!(${M}_sumU32LeLoop(mk_int_array(le_bytes.iter().map(|&b| b as i64).collect()), 0, 16, 0), exp_u32(&le_bytes, 16));
    assert_eq!(${M}_sumU32LeLoop(Value::EmptyArray, 0, -1, 77), 77); // cold fallback

    // 2C. BCE 8-byte mismatch scan (mismatch at every lane 0..7, all-match, aliasing, u8/i32/i64)
    for lane in 0..8usize {
        let mut v = vec![5u8; 24];
        v[12 + lane] = 99;
        assert_eq!(${M}_match8Loop(mk_byte_array(v.clone()), 0, 12, 12), lane as i64, "u8 lane {}", lane);
        assert_eq!(${M}_match8Loop(mk_int32_array(v.iter().map(|&b| b as i32).collect()), 0, 12, 12), lane as i64, "i32 lane {}", lane);
        assert_eq!(${M}_match8Loop(mk_int_array(v.iter().map(|&b| b as i64).collect()), 0, 12, 12), lane as i64, "i64 lane {}", lane);
    }
    let eq_v = vec![7u8; 32];
    assert_eq!(${M}_match8Loop(mk_byte_array(eq_v.clone()), 0, 16, 16), 16);
    assert_eq!(${M}_match8Loop(mk_byte_array(eq_v), 0, 0, 16), 16); // aliasing p1 == p2

    // 2D. BCE 8-byte < K SWAR scan (every lane 0..7, all >= 14, negative i32, u8/i32/i64, cold fallback)
    for lane in 0..8usize {
        let mut v = vec![65u8; 24];
        v[8 + lane] = 10; // LF (10) < 14
        assert_eq!(${M}_scanGe14Loop(mk_byte_array(v.clone()), 17, 0), 8, "u8 lane {}", lane);
        let mut v32: Vec<i32> = v.iter().map(|&b| b as i32).collect();
        assert_eq!(${M}_scanGe14Loop(mk_int32_array(v32.clone()), 17, 0), 8, "i32 lane {}", lane);
        v32[8 + lane] = -1; // negative i32 must ALSO fail >= 14!
        assert_eq!(${M}_scanGe14Loop(mk_int32_array(v32), 17, 0), 8, "neg i32 lane {}", lane);
        let v64: Vec<i64> = v.iter().map(|&b| b as i64).collect();
        assert_eq!(${M}_scanGe14Loop(mk_int_array(v64), 17, 0), 8, "i64 lane {}", lane);
    }
    assert_eq!(${M}_scanGe14Loop(mk_byte_array(vec![65u8; 24]), 17, 0), 24);
    assert_eq!(${M}_scanGe14Loop(mk_byte_array(vec![65u8; 24]), 0, 0), 0);

    // 3A. Strategy U unsigned-range while + short-circuit || cand BCE + opaque jump + negative-step cold fallback
    // Sequence: [1, 2, 1, 2, 1, 2, 99, 5, 5] -> matches at ip=2,3,4 (count=3), ip=5 has (2,99)!=(2,1), ip=6 jumps!
    let su_arr = mk_byte_array(vec![1, 2, 1, 2, 1, 2, 99, 5, 5]);
    assert_eq!(${M}_strategyUWhile(su_arr, 0, 7, 0), 3);
    assert_eq!(${M}_strategyUWhile(mk_byte_array(vec![1, 2, 1, 2]), 0, 2, 0), 1);
    // b0=98 writes ip=-5 -> exits unsigned fast loop, enters cold fallback, panics cleanly (no UB)!
    let neg_res = std::panic::catch_unwind(std::panic::AssertUnwindSafe(|| {
        ${M}_strategyUWhile(mk_byte_array(vec![1, 2, 98, 2, 5]), 0, 3, 0)
    }));
    assert!(neg_res.is_err(), "negative ip write must enter cold fallback and panic safely");

    // 3B. Strategy D decreasing STRef + bounded bestLen (mid-buffer, near-EOF maxLen < niceLen, cold initBest==0)
    let mut sd_in = vec![0u8; 64];
    sd_in[20] = 10; sd_in[22] = 41; sd_in[23] = 42; // matches at best=3 -> mLen=5
    sd_in[10] = 10; sd_in[14] = 41; sd_in[15] = 42; // matches at best=5 -> mLen=7
    let mut prev_v = vec![-1i32; 32];
    prev_v[20] = 10;
    let prev_st = new_ints32_arr(prev_v);
    assert_eq!(${M}_strategyDWhile__eff_rb(&mk_byte_array(sd_in.clone()), &prev_st, 20, 0, 30, 128, 3).unwrap_int(), 7);
    // Near-EOF where maxLen (6) < niceLen (128): stops after 7 >= 6!
    assert_eq!(${M}_strategyDWhile__eff_rb(&mk_byte_array(sd_in.clone()), &prev_st, 20, 0, 6, 128, 3).unwrap_int(), 7);
    // Cold fallback when initBest == 0
    assert_eq!(${M}_strategyDWhile__eff_rb(&mk_byte_array(sd_in), &prev_st, 20, 0, 6, 128, 0).unwrap_int(), 0);

    // 3C. Bulk byte copy (small < 64B inline & large >= 64B copy_from_slice) + __stg dynamic promotion
    let src_big: Vec<u8> = (0..128u8).collect();
    let dst_st = new_bytes_arr(vec![0u8; 160]);
    assert_eq!(${M}_bulkByteOpsWorker__eff_rb(&mk_byte_array(src_big.clone()), &dst_st, 4, 8, 0, 0).unwrap_int(), 0);
    {
        let a = purust_st_array(&dst_st);
        let g = a.lock();
        if let PurustSTBuf::Bytes(bs) = &*g { assert_eq!(&bs[8..24], &src_big[0..16]); } else { panic!("must remain byte-backed"); }
    }
    assert_eq!(${M}_bulkByteOpsWorker__eff_rb(&mk_byte_array(src_big.clone()), &dst_st, 24, 16, 0, 0).unwrap_int(), 0);
    {
        let a = purust_st_array(&dst_st);
        let g = a.lock();
        if let PurustSTBuf::Bytes(bs) = &*g { assert_eq!(&bs[16..112], &src_big[0..96]); } else { panic!("must remain byte-backed"); }
    }
    // Dynamic promotion when sentinel == -42 -> promotes cleanly to Ints32!
    assert_eq!(${M}_bulkByteOpsWorker__eff_rb(&mk_byte_array(src_big), &dst_st, 4, 8, 0, -42).unwrap_int(), -42);
    {
        let a = purust_st_array(&dst_st);
        let g = a.lock();
        if let PurustSTBuf::Int32s(iv) = &*g { assert_eq!(iv[0], -42); assert_eq!(iv[8], 0); assert_eq!(iv[9], 1); } else { panic!("must promote to Int32s"); }
    }

    // Same-array stride-4 copy (large copy_within, small non-overlapping, overlapping dist==4, dist==2 cold fallback) + fill
    let buf_st = new_bytes_arr((0..200u8).collect());
    ${M}_sameArrCopyAndFill__eff_rb(&buf_st, 0, 10, 4, 0);
    ${M}_sameArrCopyAndFill__eff_rb(&buf_st, 0, 100, 16, 0);
    {
        let a = purust_st_array(&buf_st);
        let g = a.lock();
        if let PurustSTBuf::Bytes(bs) = &*g {
            assert!(bs[10..26].iter().all(|&b| b == 90));
            assert!(bs[100..164].iter().all(|&b| b == 90));
        } else { panic!("expected bytes"); }
    }
    let buf_st2 = new_bytes_arr((0..200u8).collect());
    ${M}_sameArrCopyAndFill__eff_rb(&buf_st2, 0, 80, 20, 1);
    {
        let a = purust_st_array(&buf_st2);
        let g = a.lock();
        if let PurustSTBuf::Bytes(bs) = &*g { assert_eq!(&bs[80..160], &bs[0..80]); } else { panic!("expected bytes"); }
    }
    let mut ov4 = vec![0u8; 32];
    ov4[0] = 11; ov4[1] = 22; ov4[2] = 33; ov4[3] = 44;
    let buf_ov4 = new_bytes_arr(ov4);
    ${M}_sameArrCopyAndFill__eff_rb(&buf_ov4, 0, 4, 4, 1);
    {
        let a = purust_st_array(&buf_ov4);
        let g = a.lock();
        if let PurustSTBuf::Bytes(bs) = &*g {
            assert_eq!(&bs[0..20], &[11, 22, 33, 44, 11, 22, 33, 44, 11, 22, 33, 44, 11, 22, 33, 44, 11, 22, 33, 44]);
        } else { panic!("expected bytes"); }
    }
    // dist == 2 < stride 4 -> cold fallback preserves exact read-4-then-write-4 semantics!
    let mut ov2 = vec![0u8; 20];
    ov2[0] = 7; ov2[1] = 8;
    let buf_ov2 = new_bytes_arr(ov2);
    ${M}_sameArrCopyAndFill__eff_rb(&buf_ov2, 0, 2, 2, 1);
    {
        let a = purust_st_array(&buf_ov2);
        let g = a.lock();
        if let PurustSTBuf::Bytes(bs) = &*g {
            assert_eq!(&bs[0..10], &[7, 8, 7, 8, 0, 0, 0, 0, 0, 0]);
        } else { panic!("expected bytes"); }
    }

    // 3D. Multi-type Number ST.for BCE (-0.0, NaN, +Inf, -Inf)
    let r_neg0 = ${M}_forNumberSum(mk_number_array(vec![-0.0, -0.0, -0.0]), 3);
    assert!(r_neg0 == 0.0 && r_neg0.is_sign_negative());
    assert_eq!(${M}_forNumberSum(mk_number_array(vec![1.5, 2.25, 0.25]), 3), 4.0);
    assert!(${M}_forNumberSum(mk_number_array(vec![1.0, f64::NAN]), 2).is_nan());
    assert!(${M}_forNumberSum(mk_number_array(vec![1.0, f64::INFINITY]), 2).is_infinite());

    // 3E. ADT + Boolean
    let flags = mk_array(vec![mk_bool(true), mk_bool(false)]);
    assert_eq!(${M}_tagScore(${rc}::new(Tag::TagA), flags.clone(), 0), 10);
    assert_eq!(${M}_tagScore(${rc}::new(Tag::TagB), flags.clone(), 0), 20);
    assert_eq!(${M}_tagScore(${rc}::new(Tag::TagA), flags, 1), 0);

    // 4. PursString::cu_len() (16-byte chunked, BMP, astral surrogate pairs, COW append cache invalidation)
    assert_eq!(PursString::EMPTY.cu_len(), 0);
    assert_eq!(PursString::from_static("hello").cu_len(), 5);
    assert_eq!(PursString::from_static("0123456789abcdefghijklmnopqrstuvwxyz").cu_len(), 36);
    let bmp = PursString::from_utf8_owned("0123456789abcdef€é中!".to_owned());
    assert_eq!(bmp.cu_len(), 20);
    assert_eq!(bmp.cu_len(), 20); // cached cu_len_total hit
    let astral = PursString::from_utf8_owned("0123456789abcdef😀🚀z".to_owned());
    assert_eq!(astral.cu_len(), 16 + 2 + 2 + 1); // each astral emoji = 2 UTF-16 code units!
    let suffix = PursString::from_utf8_slice("€😀");
    let appended = astral.append_str(suffix.as_str());
    assert_eq!(appended.cu_len(), 21 + 1 + 2); // COW append invalidates cu_len_total cache!

    // 5. Cycle-free __sl #[inline] helper + TCO-reassigned __eff_rb param safety
    assert_eq!(${M}_callSelfRecSl(mk_byte_array(vec![1, 2, 3, 4, 5]), 5), 15);
    assert_eq!(${M}_callSelfRecSl(mk_int32_array(vec![10, 20, 30]), 3), 60);
    assert_eq!(${M}_tcoReassignedArrEff__eff_rb(&mk_int32_array(vec![1, 2, 3, 4]), mk_int32_array(vec![9, 9]), 2).unwrap_int(), 5);
}
`;
  const dir = mkdtempSync(join(tmpdir(), `purust-eff-bce-bitopt-${threaded ? 'arc' : 'rc'}-`));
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

test('EffBorrow, BitPatternOpt, SWAR BCE, Strategy U/D, ByteCopy/Fill, __stg, cold_hint, and PursString::cu_len execute cleanly in Rc mode', () => {
  buildAndRun(false);
});

test('EffBorrow, BitPatternOpt, SWAR BCE, Strategy U/D, ByteCopy/Fill, __stg, cold_hint, and PursString::cu_len execute cleanly in Arc (--threaded) mode', () => {
  buildAndRun(true);
});
