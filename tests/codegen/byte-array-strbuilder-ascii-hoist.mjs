// Multi-type regression tests (Rc + Arc) for:
// 1. Compact Value::ByteArray + PurustSTBuf::Bytes transparent promotion (u8 -> i32 -> i64 -> boxed) + PurustIntSlice
// 2. General STArray String + joinWith -> &mut String builder fusion, push-only __sb workers, and speculative __opt_into
// 3. Hoisted &[u8] ASCII byte slice for PursString scanning loops + 2-tier unrolled Slice BCE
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
  Abs, Accessor, App, Branch, CtorSaturated, EffectBind, EffectDefer, EffectPure,
  GetCtorField, GetProp, Let, Lit, Local, Op1, Op2, OpAdd, OpArrayIndex, OpArrayLength,
  OpBooleanAnd, OpBooleanNot, OpEq, OpGte, OpIntBitAnd, OpIntBitOr, OpIntNum, OpIntOrd,
  OpIsTag, OpLt, OpLte, OpStringAppend, OpSubtract, Pair, PrimOp, Typed, Var,
} from '../../output/PureScript.Backend.Optimizer.Syntax/index.js';

const M = 'ByteArrayStrBuilderAsciiHoist';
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
const addI = (a, b) => new PrimOp(new Op2(new OpIntNum(OpAdd.value), a, b));
const subI = (a, b) => new PrimOp(new Op2(new OpIntNum(OpSubtract.value), a, b));
const andI = (a, b) => new PrimOp(new Op2(OpIntBitAnd.value, a, b));
const orI = (a, b) => new PrimOp(new Op2(OpIntBitOr.value, a, b));
const eqI = (a, b) => new PrimOp(new Op2(new OpIntOrd(OpEq.value), a, b));
const ltI = (a, b) => new PrimOp(new Op2(new OpIntOrd(OpLt.value), a, b));
const lteI = (a, b) => new PrimOp(new Op2(new OpIntOrd(OpLte.value), a, b));
const gteI = (a, b) => new PrimOp(new Op2(new OpIntOrd(OpGte.value), a, b));
const notB = (a) => new PrimOp(new Op1(OpBooleanNot.value, a));
const boolAnd = (a, b) => new PrimOp(new Op2(OpBooleanAnd.value, a, b));
const strApp = (a, b) => new PrimOp(new Op2(OpStringAppend.value, a, b));
const idxArr = (arr, i) => new PrimOp(new Op2(OpArrayIndex.value, arr, i));
const lenArr = (arr) => new PrimOp(new Op1(OpArrayLength.value, arr));
const getProp = (e, k) => new Accessor(e, new GetProp(k));

const maybeTy = new ADT('Maybe', ['Data', 'Maybe', 'Maybe'], []);
const maybeStrTy = new ADT('Maybe', ['Data', 'Maybe', 'Maybe'], [StrTy.value]);
const stTy = (elem) => new ADT('Control.Monad.ST.Internal.ST', ['Control', 'Monad', 'ST', 'Internal', 'ST'], [new TypeVar('h'), elem]);
const stArrTy = (elem) => new ADT('STArray', ['Data', 'Array', 'ST', 'STArray'], [new TypeVar('h'), elem]);
const arrIntTy = new ArrayTy(Int.value);
const arrStrTy = new ArrayTy(StrTy.value);
const arrAnyTy = new ArrayTy(Any.value);
const nodeAdtTy = new ADT('Node', [M, 'Node'], []);

const isTag = (mod, nm, e) => new PrimOp(new Op1(new OpIsTag(q(mod, nm)), e));
const getField = (mod, tyNm, cNm, idx, e) => new Accessor(e, new GetCtorField(q(mod, cNm), idx, tyNm, cNm, `value${idx}`, idx));
const ctorJust = (x) => new CtorSaturated(q('Data.Maybe', 'Just'), 0, 'Maybe', 'Just', [new Tuple('value0', x)]);
const ctorNothing = () => new CtorSaturated(q('Data.Maybe', 'Nothing'), 1, 'Maybe', 'Nothing', []);

// 1A. ByteArray + Int32Array + Int64Array + mixed 2-array read-only TCO loop (PurustIntSlice + BCE)
const dotTwoIntArrsTy = new Func([arrIntTy, arrIntTy, Int.value, Int.value, Int.value], Int.value);
const dotTwoIntArrs = typed(dotTwoIntArrsTy, new Abs([p('a', 0), p('b', 1), p('n', 2), p('i', 3), p('acc', 4)],
  new Branch([
    new Pair(ltI(loc('i', 3), loc('n', 2)),
      app(v(M, 'dotTwoIntArrs'), [
        loc('a', 0),
        loc('b', 1),
        loc('n', 2),
        addI(loc('i', 3), litI(1)),
        addI(loc('acc', 4), addI(idxArr(loc('a', 0), loc('i', 3)), idxArr(loc('b', 1), loc('i', 3)))),
      ])),
  ], loc('acc', 4))));

// 1B. Polymorphic filter (triggers useClosedPred on Any array, verifying ByteArray boxing)
const polyFilterGtTy = new Func([Int.value, arrAnyTy], arrAnyTy);
const polyFilterGt = typed(polyFilterGtTy, new Abs([p('thresh', 0), p('xs', 1)],
  app(v('Data.Array', 'filter'), [
    new Abs([p('el', 2)],
      new Let(new Just('a'), 3, addI(loc('el', 2), litI(1)),
        new Let(new Just('b'), 4, addI(loc('a', 3), litI(2)),
          new Let(new Just('c'), 5, addI(loc('b', 4), litI(3)),
            new Let(new Just('d'), 6, addI(loc('c', 5), litI(4)),
              new Let(new Just('e'), 7, addI(loc('d', 6), litI(5)),
                new Let(new Just('f'), 8, addI(loc('e', 7), litI(6)),
                  gteI(subI(loc('f', 8), litI(21)), loc('thresh', 0))))))))),
    loc('xs', 1),
  ])));

// 1C. Single-array 4-byte little-endian word sum (tests ByteArray &[u8] specialization + BCE)
const sumLe32BytesTy = new Func([arrIntTy, Int.value, Int.value, Int.value], Int.value);
const sumLe32Bytes = typed(sumLe32BytesTy, new Abs([p('buf', 0), p('lim', 1), p('i', 2), p('acc', 3)],
  new Branch([
    new Pair(lteI(addI(loc('i', 2), litI(4)), loc('lim', 1)),
      new Let(new Just('b0'), 4, andI(idxArr(loc('buf', 0), loc('i', 2)), litI(255)),
        new Let(new Just('b1'), 5, andI(idxArr(loc('buf', 0), addI(loc('i', 2), litI(1))), litI(255)),
          new Let(new Just('b2'), 6, andI(idxArr(loc('buf', 0), addI(loc('i', 2), litI(2))), litI(255)),
            new Let(new Just('b3'), 7, andI(idxArr(loc('buf', 0), addI(loc('i', 2), litI(3))), litI(255)),
              app(v(M, 'sumLe32Bytes'), [
                loc('buf', 0), loc('lim', 1), addI(loc('i', 2), litI(4)),
                addI(loc('acc', 3), orI(orI(loc('b0', 4), loc('b1', 5)), orI(loc('b2', 6), loc('b3', 7)))),
              ])))))),
  ], loc('acc', 3))));

// 2A. Local STArray String + ST.for + joinWith "" and joinWith ","
const buildJoinedEmptyTy = new Func([Int.value, NumTy.value, BoolTy.value], StrTy.value);
const buildJoinedEmpty = typed(buildJoinedEmptyTy, new Abs([p('n', 0), p('x', 1), p('flag', 2)],
  app(v('Control.Monad.ST.Internal', 'run'), [
    new EffectDefer(
      new EffectBind(new Just('buf'), 3, v('Data.Array.ST', 'new'),
        new EffectBind(new Just('_u0'), 4,
          app(v('Control.Monad.ST.Internal', 'for'), [
            litI(0), loc('n', 0),
            new Abs([p('i', 5)], new EffectDefer(
              new Let(new Just('piece'), 6,
                strApp(
                  strApp(litS('#'), app(v('Data.Show', 'showIntImpl'), [loc('i', 5)])),
                  strApp(litS(':'), new Branch([new Pair(loc('flag', 2), app(v('Data.Show', 'showNumberImpl'), [loc('x', 1)]))], litS('off')))),
                new EffectBind(new Just('_p'), 7, app(v('Data.Array.ST', 'push'), [loc('piece', 6), loc('buf', 3)]),
                  new EffectPure(v('Data.Unit', 'unit')))))),
          ]),
          new EffectBind(new Just('arr'), 8, app(v('Data.Array.ST', 'unsafeFreeze'), [loc('buf', 3)]),
            new EffectPure(app(v('Data.String.Common', 'joinWith'), [litS(''), loc('arr', 8)])))))),
  ])));

const buildJoinedCommaTy = new Func([Int.value], StrTy.value);
const buildJoinedComma = typed(buildJoinedCommaTy, new Abs([p('n', 0)],
  app(v('Control.Monad.ST.Internal', 'run'), [
    new EffectDefer(
      new EffectBind(new Just('buf'), 1, v('Data.Array.ST', 'new'),
        new EffectBind(new Just('_u0'), 2,
          app(v('Control.Monad.ST.Internal', 'for'), [
            litI(0), loc('n', 0),
            new Abs([p('i', 3)], new EffectDefer(
              new EffectBind(new Just('_p'), 4,
                app(v('Data.Array.ST', 'push'), [app(v('Data.Show', 'showIntImpl'), [loc('i', 3)]), loc('buf', 1)]),
                new EffectPure(v('Data.Unit', 'unit'))))),
          ]),
          new EffectBind(new Just('arr'), 5, app(v('Data.Array.ST', 'unsafeFreeze'), [loc('buf', 1)]),
            new EffectPure(app(v('Data.String.Common', 'joinWith'), [litS(','), loc('arr', 5)])))))),
  ])));

// 2B. Safety guard: STArray.push returned length IS used -> MUST NOT fuse!
const buildUsingPushLenTy = new Func([StrTy.value], StrTy.value);
const buildUsingPushLen = typed(buildUsingPushLenTy, new Abs([p('s', 0)],
  app(v('Control.Monad.ST.Internal', 'run'), [
    new EffectDefer(
      new EffectBind(new Just('buf'), 1, v('Data.Array.ST', 'new'),
        new EffectBind(new Just('len1'), 2, app(v('Data.Array.ST', 'push'), [loc('s', 0), loc('buf', 1)]),
          new EffectBind(new Just('len2'), 3, app(v('Data.Array.ST', 'push'), [app(v('Data.Show', 'showIntImpl'), [loc('len1', 2)]), loc('buf', 1)]),
            new EffectBind(new Just('_u'), 4, app(v('Data.Array.ST', 'push'), [app(v('Data.Show', 'showIntImpl'), [loc('len2', 3)]), loc('buf', 1)]),
              new EffectBind(new Just('arr'), 5, app(v('Data.Array.ST', 'unsafeFreeze'), [loc('buf', 1)]),
                new EffectPure(app(v('Data.String.Common', 'joinWith'), [litS('|'), loc('arr', 5)])))))))),
  ])));

// 2C. Speculative Maybe String __opt_into + push-only recursive __sb worker on ADT Node
const formatLeafOptTy = new Func([nodeAdtTy], maybeStrTy);
const formatLeafOpt = typed(formatLeafOptTy, new Abs([p('nd', 0)],
  new Branch([
    new Pair(isTag(M, 'NInt', loc('nd', 0)),
      ctorJust(app(v('Data.Show', 'showIntImpl'), [getField(M, 'Node', 'NInt', 0, loc('nd', 0))]))),
    new Pair(isTag(M, 'NNum', loc('nd', 0)),
      ctorJust(app(v('Data.Show', 'showNumberImpl'), [getField(M, 'Node', 'NNum', 0, loc('nd', 0))]))),
    new Pair(isTag(M, 'NStr', loc('nd', 0)),
      ctorJust(strApp(strApp(litS('"'), getField(M, 'Node', 'NStr', 0, loc('nd', 0))), litS('"')))),
  ], ctorNothing())));

const emitNodeTy = new Func([StrTy.value, stArrTy(StrTy.value), nodeAdtTy], stTy(Unit.value));
const emitNode = typed(emitNodeTy, new Abs([p('pfx', 0), p('out', 1), p('nd', 2)],
  new EffectDefer(
    new Let(new Just('m'), 3, app(v(M, 'formatLeafOpt'), [loc('nd', 2)]),
      new Branch([
        new Pair(isTag('Data.Maybe', 'Just', loc('m', 3)),
          new Let(new Just('s'), 4, strApp(loc('pfx', 0), getField('Data.Maybe', 'Maybe', 'Just', 0, loc('m', 3))),
            new EffectBind(new Just('_p'), 5, app(v('Data.Array.ST', 'push'), [loc('s', 4), loc('out', 1)]),
              new EffectPure(v('Data.Unit', 'unit'))))),
        new Pair(isTag('Data.Maybe', 'Nothing', loc('m', 3)),
          new Let(new Just('kids'), 6, getField(M, 'Node', 'NList', 0, loc('nd', 2)),
            new Let(new Just('kn'), 7, lenArr(loc('kids', 6)),
              new EffectBind(new Just('_p0'), 8, app(v('Data.Array.ST', 'push'), [strApp(loc('pfx', 0), litS('[')), loc('out', 1)]),
                new EffectBind(new Just('_lp'), 9,
                  app(v('Control.Monad.ST.Internal', 'for'), [
                    litI(0), loc('kn', 7),
                    new Abs([p('i', 10)], new EffectDefer(
                      app(v(M, 'emitNode'), [
                        new Branch([new Pair(eqI(loc('i', 10), litI(0)), litS(''))], litS(',')),
                        loc('out', 1),
                        idxArr(loc('kids', 6), loc('i', 10)),
                      ]))),
                  ]),
                  new EffectBind(new Just('_p1'), 11, app(v('Data.Array.ST', 'push'), [litS(']'), loc('out', 1)]),
                    new EffectPure(v('Data.Unit', 'unit')))))))),
      ], new EffectPure(v('Data.Unit', 'unit')))))));

const renderNodeTy = new Func([nodeAdtTy], StrTy.value);
const renderNode = typed(renderNodeTy, new Abs([p('nd', 0)],
  app(v('Control.Monad.ST.Internal', 'run'), [
    new EffectDefer(
      new EffectBind(new Just('buf'), 1, v('Data.Array.ST', 'new'),
        new EffectBind(new Just('_u'), 2, app(v(M, 'emitNode'), [litS(''), loc('buf', 1), loc('nd', 0)]),
          new EffectBind(new Just('arr'), 3, app(v('Data.Array.ST', 'unsafeFreeze'), [loc('buf', 1)]),
            new EffectPure(app(v('Data.String.Common', 'joinWith'), [litS(''), loc('arr', 3)])))))),
  ])));

// 3A. 2-tier 4x-unrolled + 1x-tail ASCII byte slice PursString scanner (scanEscapeAscii4 shape)
const scanAscii4Ty = new Func([StrTy.value, Int.value, Int.value, Int.value], Int.value);
const scanAscii4 = typed(scanAscii4Ty, new Abs([p('s', 0), p('lim4', 1), p('len', 2), p('i', 3)],
  new Branch([
    new Pair(ltI(loc('i', 3), loc('lim4', 1)),
      new Let(new Just('m0'), 4, app(v('Data.String.CodeUnits', '_charAt'), [v('Data.Maybe', 'Just'), v('Data.Maybe', 'Nothing'), loc('i', 3), loc('s', 0)]),
        new Branch([
          new Pair(isTag('Data.Maybe', 'Just', loc('m0', 4)),
            new Let(new Just('m1'), 5, app(v('Data.String.CodeUnits', '_charAt'), [v('Data.Maybe', 'Just'), v('Data.Maybe', 'Nothing'), addI(loc('i', 3), litI(1)), loc('s', 0)]),
              new Branch([
                new Pair(isTag('Data.Maybe', 'Just', loc('m1', 5)),
                  new Let(new Just('m2'), 6, app(v('Data.String.CodeUnits', '_charAt'), [v('Data.Maybe', 'Just'), v('Data.Maybe', 'Nothing'), addI(loc('i', 3), litI(2)), loc('s', 0)]),
                    new Branch([
                      new Pair(isTag('Data.Maybe', 'Just', loc('m2', 6)),
                        new Let(new Just('m3'), 7, app(v('Data.String.CodeUnits', '_charAt'), [v('Data.Maybe', 'Just'), v('Data.Maybe', 'Nothing'), addI(loc('i', 3), litI(3)), loc('s', 0)]),
                          new Branch([
                            new Pair(isTag('Data.Maybe', 'Just', loc('m3', 7)),
                              new Let(new Just('c0'), 8, app(v('Data.Enum', 'toCharCode'), [getField('Data.Maybe', 'Maybe', 'Just', 0, loc('m0', 4))]),
                                new Let(new Just('c1'), 9, app(v('Data.Enum', 'toCharCode'), [getField('Data.Maybe', 'Maybe', 'Just', 0, loc('m1', 5))]),
                                  new Let(new Just('c2'), 10, app(v('Data.Enum', 'toCharCode'), [getField('Data.Maybe', 'Maybe', 'Just', 0, loc('m2', 6))]),
                                    new Let(new Just('c3'), 11, app(v('Data.Enum', 'toCharCode'), [getField('Data.Maybe', 'Maybe', 'Just', 0, loc('m3', 7))]),
                                      new Branch([
                                        new Pair(
                                          boolAnd(notB(eqI(loc('c0', 8), litI(34))),
                                            boolAnd(notB(eqI(loc('c1', 9), litI(34))),
                                              boolAnd(notB(eqI(loc('c2', 10), litI(34))),
                                                boolAnd(notB(eqI(loc('c3', 11), litI(34))),
                                                  eqI(andI(orI(orI(loc('c0', 8), loc('c1', 9)), orI(loc('c2', 10), loc('c3', 11))), litI(-128)), litI(0)))))),
                                          app(v(M, 'scanAscii4'), [loc('s', 0), loc('lim4', 1), loc('len', 2), addI(loc('i', 3), litI(4))])),
                                      ],
                                        new Branch([
                                          new Pair(notB(eqI(andI(orI(orI(loc('c0', 8), loc('c1', 9)), orI(loc('c2', 10), loc('c3', 11))), litI(-128)), litI(0))), litI(-1)),
                                        ], litI(1)))))))),
                          ], litI(0)))),
                    ], litI(0)))),
              ], litI(0)))),
        ], litI(0)))),
    new Pair(gteI(loc('i', 3), loc('len', 2)), litI(0)),
  ],
    new Let(new Just('ms'), 12, app(v('Data.String.CodeUnits', '_charAt'), [v('Data.Maybe', 'Just'), v('Data.Maybe', 'Nothing'), loc('i', 3), loc('s', 0)]),
      new Branch([
        new Pair(isTag('Data.Maybe', 'Just', loc('ms', 12)),
          new Let(new Just('cs'), 13, app(v('Data.Enum', 'toCharCode'), [getField('Data.Maybe', 'Maybe', 'Just', 0, loc('ms', 12))]),
            new Branch([
              new Pair(gteI(loc('cs', 13), litI(128)), litI(-1)),
              new Pair(eqI(loc('cs', 13), litI(34)), litI(1)),
            ], app(v(M, 'scanAscii4'), [loc('s', 0), loc('lim4', 1), loc('len', 2), addI(loc('i', 3), litI(1))])))),
      ], litI(0))))));

// 3B. ST.for loop scanning PursString with CodeUnits._charAt + toCharCode
const sumCharCodesForTy = new Func([StrTy.value, Int.value], Int.value);
const sumCharCodesFor = typed(sumCharCodesForTy, new Abs([p('s', 0), p('n', 1)],
  app(v('Control.Monad.ST.Internal', 'run'), [
    new EffectDefer(
      new EffectBind(new Just('accRef'), 2, app(v('Control.Monad.ST.Internal', 'new'), [litI(0)]),
        new EffectBind(new Just('_lp'), 3,
          app(v('Control.Monad.ST.Internal', 'for'), [
            litI(0), loc('n', 1),
            new Abs([p('i', 4)], new EffectDefer(
              new Let(new Just('mc'), 5, app(v('Data.String.CodeUnits', '_charAt'), [v('Data.Maybe', 'Just'), v('Data.Maybe', 'Nothing'), loc('i', 4), loc('s', 0)]),
                new Branch([
                  new Pair(isTag('Data.Maybe', 'Just', loc('mc', 5)),
                    new EffectBind(new Just('cur'), 6, app(v('Control.Monad.ST.Internal', 'read'), [loc('accRef', 2)]),
                      new EffectBind(new Just('_w'), 7,
                        app(v('Control.Monad.ST.Internal', 'write'), [
                          addI(loc('cur', 6), app(v('Data.Enum', 'toCharCode'), [getField('Data.Maybe', 'Maybe', 'Just', 0, loc('mc', 5))])),
                          loc('accRef', 2),
                        ]),
                        new EffectPure(v('Data.Unit', 'unit'))))),
                ], new EffectPure(v('Data.Unit', 'unit')))))),
          ]),
          app(v('Control.Monad.ST.Internal', 'read'), [loc('accRef', 2)])))),
  ])));

const globalArities = mapFromFoldable(ordString)(foldableArray)([
  new Tuple(`${M}_dotTwoIntArrs`, dotTwoIntArrsTy),
  new Tuple(`${M}_polyFilterGt`, polyFilterGtTy),
  new Tuple(`${M}_sumLe32Bytes`, sumLe32BytesTy),
  new Tuple(`${M}_buildJoinedEmpty`, buildJoinedEmptyTy),
  new Tuple(`${M}_buildJoinedComma`, buildJoinedCommaTy),
  new Tuple(`${M}_buildUsingPushLen`, buildUsingPushLenTy),
  new Tuple(`${M}_formatLeafOpt`, formatLeafOptTy),
  new Tuple(`${M}_emitNode`, emitNodeTy),
  new Tuple(`${M}_renderNode`, renderNodeTy),
  new Tuple(`${M}_scanAscii4`, scanAscii4Ty),
  new Tuple(`${M}_sumCharCodesFor`, sumCharCodesForTy),
  new Tuple(`${M}_NInt`, new Func([Int.value], nodeAdtTy)),
  new Tuple(`${M}_NNum`, new Func([NumTy.value], nodeAdtTy)),
  new Tuple(`${M}_NStr`, new Func([StrTy.value], nodeAdtTy)),
  new Tuple(`${M}_NList`, new Func([new ArrayTy(nodeAdtTy)], nodeAdtTy)),
  new Tuple('Data_Maybe_Just', new Func([Any.value], maybeTy)),
  new Tuple('Data_Maybe_Nothing', maybeTy),
  new Tuple('Data_Unit_unit', Unit.value),
  new Tuple('Data_Enum_toCharCode', new Func([CharTy.value], Int.value)),
  new Tuple('Data_Show_showIntImpl', new Func([Int.value], StrTy.value)),
  new Tuple('Data_Show_showNumberImpl', new Func([NumTy.value], StrTy.value)),
  new Tuple('Data_String_Common_joinWith', new Func([StrTy.value, arrStrTy], StrTy.value)),
  new Tuple('Data_String_CodeUnits__charAt', new Func([Any.value, Any.value, Int.value, StrTy.value], maybeTy)),
  new Tuple('Data_Array_filter', new Func([new Func([Any.value], BoolTy.value), arrAnyTy], arrAnyTy)),
  new Tuple('Data_Array_ST_new', stTy(stArrTy(Any.value))),
  new Tuple('Data_Array_ST_push', new Func([Any.value, stArrTy(Any.value)], stTy(Int.value))),
  new Tuple('Data_Array_ST_unsafeFreeze', new Func([stArrTy(Any.value)], stTy(arrAnyTy))),
  new Tuple('Control_Monad_ST_Internal_run', new Func([stTy(Any.value)], Any.value)),
  new Tuple('Control_Monad_ST_Internal_new', new Func([Any.value], stTy(Any.value))),
  new Tuple('Control_Monad_ST_Internal_read', new Func([Any.value], stTy(Any.value))),
  new Tuple('Control_Monad_ST_Internal_write', new Func([Any.value, Any.value], stTy(Any.value))),
  new Tuple('Control_Monad_ST_Internal_for', new Func([Int.value, Int.value, new Func([Int.value], stTy(Unit.value))], stTy(Unit.value))),
]);

const nodeDataDecl = {
  name: 'Node',
  vars: [],
  constructors: [
    { name: 'NInt', fields: [Int.value] },
    { name: 'NNum', fields: [NumTy.value] },
    { name: 'NStr', fields: [StrTy.value] },
    { name: 'NList', fields: [new ArrayTy(nodeAdtTy)] },
  ],
};

const moduleExports = setFromFoldable(foldableArray)(ordString)([
  'dotTwoIntArrs', 'polyFilterGt', 'sumLe32Bytes',
  'buildJoinedEmpty', 'buildJoinedComma', 'buildUsingPushLen',
  'formatLeafOpt', 'emitNode', 'renderNode',
  'scanAscii4', 'sumCharCodesFor',
]);

const moduleBindings = [
  { recursive: true, bindings: [new Tuple('dotTwoIntArrs', dotTwoIntArrs)] },
  { recursive: false, bindings: [new Tuple('polyFilterGt', polyFilterGt)] },
  { recursive: true, bindings: [new Tuple('sumLe32Bytes', sumLe32Bytes)] },
  { recursive: false, bindings: [new Tuple('buildJoinedEmpty', buildJoinedEmpty)] },
  { recursive: false, bindings: [new Tuple('buildJoinedComma', buildJoinedComma)] },
  { recursive: false, bindings: [new Tuple('buildUsingPushLen', buildUsingPushLen)] },
  { recursive: false, bindings: [new Tuple('formatLeafOpt', formatLeafOpt)] },
  { recursive: true, bindings: [new Tuple('emitNode', emitNode)] },
  { recursive: false, bindings: [new Tuple('renderNode', renderNode)] },
  { recursive: true, bindings: [new Tuple('scanAscii4', scanAscii4)] },
  { recursive: false, bindings: [new Tuple('sumCharCodesFor', sumCharCodesFor)] },
];

function generateRust(threaded) {
  return codegenModuleWithLayouts(emptyMap)({
    threaded,
    moduleValues: emptySet,
    moduleExports,
    fieldRenames: emptyMap,
    knownRecordShapes: emptySet,
    jsonSchemas: false,
    jsonLayouts: false,
    jsonArrays: false,
    uncurriedFns: emptySet,
    externalStrBorrowFns: emptyMap,
  })(emptyMap)(globalArities)(emptyMap)({
    name: M,
    dataDecls: [nodeDataDecl],
    classDecls: [],
  })({
    name: M,
    foreign: emptySet,
    bindings: moduleBindings,
  });
}

function compileAndRun(threaded) {
  const dir = mkdtempSync(join(tmpdir(), `purust-w5-test-${threaded ? 'arc' : 'rc'}-`));
  try {
    const runtime = fileURLToPath(
      new URL(threaded ? '../../runtime/perceus_ptr/src/threaded.rs' : '../../runtime/perceus_ptr/src/local.rs', import.meta.url)
    );
    const generated = generateRust(threaded);
    const preludeRaw = codegenPreludeWithRenamesAndLayouts(emptyMap)(emptyMap)([]);
    const prelude = threaded ? threadedPrelude(preludeRaw) : preludeRaw;
    const body = threaded ? threadedRust(generated) : generated;
    const rc = threaded ? 'std::sync::Arc' : 'std::rc::Rc';
    const stModStub = `
#[allow(non_snake_case, dead_code, unused_variables, unused_mut)]
pub mod Purs_Data_Unit {
    pub fn Data_Unit_unit() -> () { () }
}
#[allow(non_snake_case, dead_code, unused_variables, unused_mut)]
pub mod Purs_Data_Maybe {
    #[derive(Clone)]
    pub enum Maybe { Just(crate::UnknownType), Nothing }
    impl Maybe {
        pub fn __purust_ctor_Nothing() -> std::rc::Rc<Self> { std::rc::Rc::new(Maybe::Nothing) }
    }
}
#[allow(non_snake_case, dead_code, unused_variables, unused_mut)]
pub mod Purs_Data_String_CodeUnits {
    pub fn Data_String_CodeUnits__charAt_fast_ascii(index: i64, s: &str, is_ascii: bool) -> Option<char> {
        if index < 0 { return None; }
        let b = s.as_bytes();
        if is_ascii {
            return if (index as u64) < (b.len() as u64) { Some(unsafe { *b.get_unchecked(index as usize) } as char) } else { None };
        }
        let mut cu: i64 = 0;
        for ch in s.chars() {
            let u = ch as u32;
            if u <= 0xFFFF {
                if cu == index { return Some(ch); }
                cu += 1;
            } else {
                let adj = u - 0x10000;
                if cu == index { return Some(char::from_u32(0xD800 + (adj >> 10)).unwrap_or('\\u{FFFD}')); }
                if cu + 1 == index { return Some(char::from_u32(0xDC00 + (adj & 0x3FF)).unwrap_or('\\u{FFFD}')); }
                cu += 2;
            }
        }
        None
    }
}
#[allow(non_snake_case, dead_code, unused_variables, unused_mut)]
pub mod Purs_Data_Array_ST {
    pub struct StCell<T>(${threaded ? 'std::sync::Mutex<T>' : 'std::cell::RefCell<T>'});
    impl<T> StCell<T> {
        pub fn new(v: T) -> Self { Self(${threaded ? 'std::sync::Mutex::new(v)' : 'std::cell::RefCell::new(v)'}) }
        pub fn lock(&self) -> ${threaded ? 'std::sync::MutexGuard<\'_, T>' : 'std::cell::RefMut<\'_, T>'} {
            ${threaded ? 'self.0.lock().unwrap()' : 'self.0.borrow_mut()'}
        }
    }
    pub enum PurustSTBuf {
        Bytes(Vec<u8>),
        Ints32(Vec<i32>),
        Ints(Vec<i64>),
        Boxed(Vec<crate::UnknownType>),
    }
    impl PurustSTBuf {
        pub fn ensure_mut_boxed(&mut self) -> Option<&mut Vec<crate::UnknownType>> {
            let v: Vec<crate::UnknownType> = match self {
                PurustSTBuf::Boxed(vb) => return Some(vb),
                PurustSTBuf::Bytes(bs) => bs.iter().map(|&b| crate::mk_int(b as i64)).collect(),
                PurustSTBuf::Ints32(v32) => v32.iter().map(|&x| crate::mk_int(x as i64)).collect(),
                PurustSTBuf::Ints(v64) => v64.iter().map(|&x| crate::mk_int(x)).collect(),
            };
            *self = PurustSTBuf::Boxed(v);
            match self { PurustSTBuf::Boxed(vb) => Some(vb), _ => unreachable!() }
        }
        pub fn ensure_slice_int32s(&mut self) -> Option<&[i32]> {
            match self { PurustSTBuf::Ints32(v) => Some(v.as_slice()), _ => None }
        }
        pub fn as_slice_boxed(&self) -> Option<&[crate::UnknownType]> {
            match self { PurustSTBuf::Boxed(v) => Some(v.as_slice()), _ => None }
        }
        pub fn push_val(&mut self, v: crate::UnknownType) -> usize {
            match self {
                PurustSTBuf::Bytes(bs) => {
                    if let crate::Value::Int(n) = v.resolve() {
                        if *n >= 0 && *n <= 255 { bs.push(*n as u8); return bs.len(); }
                        if let Ok(i) = i32::try_from(*n) {
                            let mut v32: Vec<i32> = bs.iter().map(|&b| b as i32).collect();
                            v32.push(i);
                            let l = v32.len();
                            *self = PurustSTBuf::Ints32(v32);
                            return l;
                        }
                        let mut v64: Vec<i64> = bs.iter().map(|&b| b as i64).collect();
                        v64.push(*n);
                        let l = v64.len();
                        *self = PurustSTBuf::Ints(v64);
                        return l;
                    }
                    let mut vb: Vec<crate::UnknownType> = bs.iter().map(|&b| crate::mk_int(b as i64)).collect();
                    vb.push(v);
                    let l = vb.len();
                    *self = PurustSTBuf::Boxed(vb);
                    l
                }
                PurustSTBuf::Ints32(v32) => {
                    if let crate::Value::Int(n) = v.resolve() {
                        if let Ok(i) = i32::try_from(*n) { v32.push(i); return v32.len(); }
                        let mut v64: Vec<i64> = v32.iter().map(|&x| x as i64).collect();
                        v64.push(*n);
                        let l = v64.len();
                        *self = PurustSTBuf::Ints(v64);
                        return l;
                    }
                    let mut vb: Vec<crate::UnknownType> = v32.iter().map(|&x| crate::mk_int(x as i64)).collect();
                    vb.push(v);
                    let l = vb.len();
                    *self = PurustSTBuf::Boxed(vb);
                    l
                }
                PurustSTBuf::Ints(v64) => {
                    if let crate::Value::Int(n) = v.resolve() { v64.push(*n); return v64.len(); }
                    let mut vb: Vec<crate::UnknownType> = v64.iter().map(|&x| crate::mk_int(x)).collect();
                    vb.push(v);
                    let l = vb.len();
                    *self = PurustSTBuf::Boxed(vb);
                    l
                }
                PurustSTBuf::Boxed(vb) => { vb.push(v); vb.len() }
            }
        }
        pub fn poke_val(&mut self, idx: usize, v: crate::UnknownType) -> bool {
            match self {
                PurustSTBuf::Bytes(bs) => {
                    if idx >= bs.len() { return false; }
                    if let crate::Value::Int(n) = v.resolve() {
                        if *n >= 0 && *n <= 255 { bs[idx] = *n as u8; return true; }
                        if let Ok(i) = i32::try_from(*n) {
                            let mut v32: Vec<i32> = bs.iter().map(|&b| b as i32).collect();
                            v32[idx] = i;
                            *self = PurustSTBuf::Ints32(v32);
                            return true;
                        }
                        let mut v64: Vec<i64> = bs.iter().map(|&b| b as i64).collect();
                        v64[idx] = *n;
                        *self = PurustSTBuf::Ints(v64);
                        return true;
                    }
                    let mut vb: Vec<crate::UnknownType> = bs.iter().map(|&b| crate::mk_int(b as i64)).collect();
                    vb[idx] = v;
                    *self = PurustSTBuf::Boxed(vb);
                    true
                }
                PurustSTBuf::Ints32(v32) => {
                    if idx >= v32.len() { return false; }
                    if let crate::Value::Int(n) = v.resolve() {
                        if let Ok(i) = i32::try_from(*n) { v32[idx] = i; return true; }
                        let mut v64: Vec<i64> = v32.iter().map(|&x| x as i64).collect();
                        v64[idx] = *n;
                        *self = PurustSTBuf::Ints(v64);
                        return true;
                    }
                    let mut vb: Vec<crate::UnknownType> = v32.iter().map(|&x| crate::mk_int(x as i64)).collect();
                    vb[idx] = v;
                    *self = PurustSTBuf::Boxed(vb);
                    true
                }
                PurustSTBuf::Ints(v64) => {
                    if idx >= v64.len() { return false; }
                    if let crate::Value::Int(n) = v.resolve() { v64[idx] = *n; return true; }
                    let mut vb: Vec<crate::UnknownType> = v64.iter().map(|&x| crate::mk_int(x)).collect();
                    vb[idx] = v;
                    *self = PurustSTBuf::Boxed(vb);
                    true
                }
                PurustSTBuf::Boxed(vb) => { if idx >= vb.len() { return false; } vb[idx] = v; true }
            }
        }
        pub fn into_value(&mut self) -> crate::UnknownType {
            match self {
                PurustSTBuf::Bytes(bs) => crate::mk_byte_array(std::mem::take(bs)),
                PurustSTBuf::Ints32(v32) => crate::mk_int32_array(std::mem::take(v32)),
                PurustSTBuf::Ints(v64) => crate::mk_int_array(std::mem::take(v64)),
                PurustSTBuf::Boxed(vb) => crate::mk_array(std::mem::take(vb)),
            }
        }
    }
    pub fn purust_st_array(arr: &crate::UnknownType) -> std::rc::Rc<StCell<PurustSTBuf>> {
        arr.unwrap_class_shared::<StCell<PurustSTBuf>>()
    }
    pub fn Data_Array_ST_new_now() -> crate::UnknownType {
        crate::Value::box_shared(std::rc::Rc::new(StCell::new(PurustSTBuf::Boxed(Vec::new()))))
    }
    pub fn Data_Array_ST_unsafeThaw_now(arr: crate::UnknownType) -> crate::UnknownType {
        let buf = match arr.resolve() {
            crate::Value::ByteArray(b) => PurustSTBuf::Bytes(b.as_ref().clone()),
            crate::Value::Int32Array(v) => PurustSTBuf::Ints32(v.as_ref().clone()),
            crate::Value::IntArray(v) => PurustSTBuf::Ints(v.as_ref().clone()),
            _ => PurustSTBuf::Boxed(arr.array_iter().collect()),
        };
        crate::Value::box_shared(std::rc::Rc::new(StCell::new(buf)))
    }
    pub fn Data_Array_ST_push_ref_now(v: crate::UnknownType, arr: &crate::UnknownType) -> crate::UnknownType {
        let cell = arr.unwrap_class_shared::<StCell<PurustSTBuf>>();
        let n = cell.lock().push_val(v);
        crate::mk_int(n as i64)
    }
    pub fn Data_Array_ST_poke_now(i: i64, v: crate::UnknownType, arr: &crate::UnknownType) -> bool {
        if i < 0 { return false; }
        let cell = arr.unwrap_class_shared::<StCell<PurustSTBuf>>();
        let r = cell.lock().poke_val(i as usize, v);
        r
    }
    pub fn Data_Array_ST_unsafeFreeze_now(arr: crate::UnknownType) -> crate::UnknownType {
        let cell = arr.unwrap_class_shared::<StCell<PurustSTBuf>>();
        let res = cell.lock().into_value();
        res
    }
}
#[allow(non_snake_case, dead_code, unused_variables, unused_mut)]
pub mod Purs_Control_Monad_ST_Internal {
    ${threaded ? 'use std::sync::Mutex as RefCell;' : 'use std::cell::RefCell;'}
    pub fn Control_Monad_ST_Internal_new_now(v: crate::UnknownType) -> crate::UnknownType {
        crate::Value::box_shared(std::rc::Rc::new(RefCell::new(v)))
    }
    pub fn Control_Monad_ST_Internal_read_ref_now(r: &crate::UnknownType) -> crate::UnknownType {
        let cell = r.unwrap_class_shared::<RefCell<crate::UnknownType>>();
        let out = cell.${threaded ? 'lock().unwrap()' : 'borrow()'}.clone();
        out
    }
    pub fn Control_Monad_ST_Internal_write_ref_now(v: crate::UnknownType, r: &crate::UnknownType) -> crate::UnknownType {
        let cell = r.unwrap_class_shared::<RefCell<crate::UnknownType>>();
        *cell.${threaded ? 'lock().unwrap()' : 'borrow_mut()'} = v.clone();
        v
    }
}
`;
    const stubRendered = threaded ? threadedRust(stModStub) : stModStub;
    const mainRs = `#![allow(unused_imports, unused_variables, unused_mut, dead_code, non_snake_case, non_camel_case_types, unreachable_code, unused_parens, unreachable_patterns, clippy::all)]
${prelude}
extern crate self as purust_core;
#[path = ${JSON.stringify(runtime)}] mod perceus_ptr;
${stubRendered}
use Purs_Data_Unit::*;
use Purs_Data_Maybe::*;
use Purs_Data_String_CodeUnits::*;
use Purs_Data_Array_ST::*;
use Purs_Control_Monad_ST_Internal::*;

${body}

fn main() {
    let _rc_dummy: ${rc}<i32> = ${rc}::new(0);
    // 1. ByteArray runtime & promotion (u8 -> i32 -> i64 -> boxed) + aliasing + eq/slice/reverse/concat/replicate/sort/nub/codepoints
    let rep_u8 = purust_array_replicate_int(6, 42);
    assert!(rep_u8.byte_array_slice_now().is_some(), "replicate 0..=255 must produce ByteArray");
    assert_eq!(rep_u8.byte_array_slice_now().unwrap(), &[42u8; 6]);
    let rep_neg = purust_array_replicate_int(3, -1);
    assert!(rep_neg.int32_array_slice_now().is_some(), "replicate < 0 must produce Int32Array");
    let rep_256 = purust_array_replicate_int(3, 256);
    assert!(rep_256.int32_array_slice_now().is_some(), "replicate > 255 must produce Int32Array");
    let rep_i64 = purust_array_replicate_int(2, 5_000_000_000_i64);
    assert!(rep_i64.int_array_slice_now().is_some(), "replicate > i32::MAX must produce IntArray");

    // Cross-variant equality (ByteArray == Int32Array == IntArray)
    let ba = mk_byte_array(vec![0, 1, 127, 255]);
    let i32a = mk_int32_array(vec![0, 1, 127, 255]);
    let i64a = mk_int_array(vec![0, 1, 127, 255]);
    assert!(purust_slice_eq_u8(ba.byte_array_slice_now().unwrap(), &[0, 1, 127, 255]));
    assert!(purust_slice_eq_u8_i32(ba.byte_array_slice_now().unwrap(), i32a.int32_array_slice_now().unwrap()));
    assert!(purust_slice_eq_u8_i64(ba.byte_array_slice_now().unwrap(), i64a.int_array_slice_now().unwrap()));
    assert!(!purust_slice_eq_u8_i32(ba.byte_array_slice_now().unwrap(), &[0, 1, 127, -1]));

    // slice, reverse, concat, sort, nub on ByteArray
    assert_eq!(purust_array_slice(1, 3, &ba).byte_array_slice_now().unwrap(), &[1u8, 127u8]);
    assert_eq!(purust_array_reverse(&ba).byte_array_slice_now().unwrap(), &[255u8, 127u8, 1u8, 0u8]);
    let cat_bb = purust_array_concat_pair(mk_byte_array(vec![1, 2]), mk_byte_array(vec![3, 4]));
    assert_eq!(cat_bb.byte_array_slice_now().unwrap(), &[1u8, 2, 3, 4]);
    let cat_bi = purust_array_concat_pair(mk_byte_array(vec![1, 2]), mk_int32_array(vec![-5, 300]));
    assert_eq!(cat_bi.int32_array_slice_now().unwrap(), &[1i32, 2, -5, 300]);
    assert_eq!(purust_nub_u8_slice(&[5, 1, 5, 255, 1, 0]).byte_array_slice_now().unwrap(), &[5u8, 1, 255, 0]);
    let unsorted = mk_byte_array(vec![200, 3, 255, 0, 12]);
    let sorted_asc = match &unsorted { Value::ByteArray(b) => sort_byte_array_asc(perceus_ptr::PerceusPtr::clone(b), unsorted.clone()), _ => unreachable!() };
    assert_eq!(sorted_asc.byte_array_slice_now().unwrap(), &[0u8, 3, 12, 200, 255]);
    let sorted_desc = match &unsorted { Value::ByteArray(b) => sort_byte_array_desc(perceus_ptr::PerceusPtr::clone(b), unsorted.clone()), _ => unreachable!() };
    assert_eq!(sorted_desc.byte_array_slice_now().unwrap(), &[255u8, 200, 12, 3, 0]);

    // STArray ByteArray transparent promotion chain: u8 -> i32 -> i64 -> boxed + aliasing safety
    let orig_ba = mk_byte_array(vec![10, 20, 30]);
    let alias_ba = orig_ba.clone();
    let st_b = Data_Array_ST_unsafeThaw_now(orig_ba);
    assert_eq!(Data_Array_ST_push_ref_now(mk_int(255), &st_b).unwrap_int(), 4);
    assert!(Data_Array_ST_poke_now(1, mk_int(200), &st_b));
    let fz1 = Data_Array_ST_unsafeFreeze_now(st_b);
    assert_eq!(fz1.byte_array_slice_now().unwrap(), &[10u8, 200, 30, 255]);
    assert_eq!(alias_ba.byte_array_slice_now().unwrap(), &[10u8, 20, 30], "aliasing must preserve original");

    let st_p = Data_Array_ST_unsafeThaw_now(fz1);
    Data_Array_ST_push_ref_now(mk_int(-7), &st_p); // promotes u8 -> i32
    Data_Array_ST_push_ref_now(mk_int(9_000_000_000_i64), &st_p); // promotes i32 -> i64
    Data_Array_ST_push_ref_now(Value::SharedString(PursString::from_static("hi")), &st_p); // promotes i64 -> boxed
    let fz2 = Data_Array_ST_unsafeFreeze_now(st_p);
    assert_eq!(fz2.array_len(), 7);
    assert_eq!(fz2.array_get(4).unwrap_int(), -7);
    assert_eq!(fz2.array_get(5).unwrap_int(), 9_000_000_000_i64);
    assert_eq!(fz2.array_get(6).unwrap_string_ref(), "hi");

    // fromCodePointArray / toCodePointArray on ASCII ByteArray + Unicode + surrogates
    let asc_str = PursString::from_static("Hello, ByteArray! 0123456789");
    let asc_cps = purust_to_code_point_array(&asc_str);
    assert!(asc_cps.byte_array_slice_now().is_some(), "ASCII toCodePointArray should emit compact ByteArray");
    assert_eq!(purust_from_code_point_array(&asc_cps).as_str(), asc_str.as_str());
    let mut cp_out = String::new();
    purust_from_code_point_slice_into(&mut cp_out, &asc_cps, 7, 16);
    assert_eq!(cp_out, "ByteArray");

    // 1A/1B/1C: PurustIntSlice monomorphization (&[u8], &[i32], &[i64], mixed) + polyFilterGt
    let u8_a = mk_byte_array(vec![1, 2, 3, 4, 5, 6, 7, 8]);
    let u8_b = mk_byte_array(vec![10, 20, 30, 40, 50, 60, 70, 80]);
    let i32_b = mk_int32_array(vec![-10, 20, -30, 40, -50, 60, -70, 80]);
    let i64_b = mk_int_array(vec![100, 200, 300, 400, 500, 600, 700, 800]);
    assert_eq!(${M}_dotTwoIntArrs(u8_a.clone(), u8_b.clone(), 8, 0, 0), 396);
    assert_eq!(${M}_dotTwoIntArrs(u8_a.clone(), i32_b.clone(), 8, 0, 0), 76);
    assert_eq!(${M}_dotTwoIntArrs(i32_b.clone(), u8_a.clone(), 8, 0, 0), 76);
    assert_eq!(${M}_dotTwoIntArrs(u8_a.clone(), i64_b.clone(), 8, 0, 0), 3636);
    assert_eq!(${M}_sumLe32Bytes(u8_a.clone(), 8, 0, 0), (1 | 2 | 3 | 4) + (5 | 6 | 7 | 8));
    assert_eq!(${M}_sumLe32Bytes(mk_int32_array(vec![0x101, 0x202, 0x304, 0x408]), 4, 0, 0), 1 | 2 | 4 | 8);
    // Polymorphic filter on ByteArray + Int32Array
    let flt_u8 = ${M}_polyFilterGt(5, u8_a.clone());
    assert_eq!(flt_u8.byte_array_slice_now().unwrap(), &[5u8, 6, 7, 8]);
    let flt_i32 = ${M}_polyFilterGt(25, i32_b.clone());
    assert_eq!(flt_i32.int32_array_slice_now().unwrap(), &[40i32, 60, 80]);

    // 2A: STArray String + joinWith "" and "," (incl. floats NaN / -0.0 / +/-Inf / exact binary fractions)
    assert_eq!(${M}_buildJoinedEmpty(3, 0.5, true).as_str(), "#0:0.5#1:0.5#2:0.5");
    assert_eq!(${M}_buildJoinedEmpty(2, -12.25, true).as_str(), "#0:-12.25#1:-12.25");
    assert_eq!(${M}_buildJoinedEmpty(2, f64::NAN, true).as_str(), "#0:NaN#1:NaN");
    assert_eq!(${M}_buildJoinedEmpty(2, f64::INFINITY, true).as_str(), "#0:Infinity#1:Infinity");
    assert_eq!(${M}_buildJoinedEmpty(2, f64::NEG_INFINITY, true).as_str(), "#0:-Infinity#1:-Infinity");
    assert_eq!(${M}_buildJoinedEmpty(2, -0.0, true).as_str(), "#0:0.0#1:0.0");
    assert_eq!(${M}_buildJoinedEmpty(2, 1.0, false).as_str(), "#0:off#1:off");
    assert_eq!(${M}_buildJoinedEmpty(0, 1.0, true).as_str(), "");
    assert_eq!(${M}_buildJoinedComma(4).as_str(), "0,1,2,3");
    assert_eq!(${M}_buildJoinedComma(0).as_str(), "");

    // 2B: Safety guard when STArray.push return length IS used
    assert_eq!(${M}_buildUsingPushLen(PursString::from_static("alpha")).as_str(), "alpha|1|2");

    // 2C: Recursive push-only __sb worker + speculative __opt_into (hit + miss rollback + Unicode/surrogates + floats)
    let tree = ${rc}::new(Node::NList(mk_array(vec![
        Value::box_shared(${rc}::new(Node::NInt(42))),
        Value::box_shared(${rc}::new(Node::NNum(-12.25))),
        Value::box_shared(${rc}::new(Node::NStr(PursString::from_utf8_slice("café😀")))),
        Value::box_shared(${rc}::new(Node::NList(mk_array(vec![
            Value::box_shared(${rc}::new(Node::NNum(f64::NAN))),
            Value::box_shared(${rc}::new(Node::NInt(-2147483648))),
            Value::box_shared(${rc}::new(Node::NList(Value::EmptyArray.into_boxed_array_opt()))),
        ]).into_boxed_array_opt()))),
    ]).into_boxed_array_opt()));
    let expected_tree = PursString::from_utf8_slice("[42,-12.25,\\"café😀\\",[NaN,-2147483648,[]]]");
    assert_eq!(${M}_renderNode(tree).as_str(), expected_tree.as_str());

    // 3A: 2-tier 4x-unrolled + 1x-tail ASCII byte slice PursString scanner
    for (s, exp) in [
        ("", 0),
        ("a", 0),
        ("id", 0),
        ("xyz", 0),
        ("abcd", 0),
        ("hello_world_0123456789_clean", 0),
        ("\\"abc", 1),
        ("a\\"bc", 1),
        ("ab\\"c", 1),
        ("abc\\"", 1),
        ("0123456789\\"", 1),
        ("café", -1),
        ("01234567café", -1),
        ("hello😀world", -1),
        ("日本語", -1),
    ] {
        let ps = PursString::from_utf8_slice(s);
        let len = ps.cu_len();
        assert_eq!(${M}_scanAscii4(ps, len - 3, len, 0), exp, "scanAscii4 mismatch for {:?}", s);
    }
    // Negative start & OOB limit fallback safety
    assert_eq!(${M}_scanAscii4(PursString::from_static("hello"), 99, 102, 0), 0);
    assert_eq!(${M}_scanAscii4(PursString::from_static("hello"), 2, 5, -1), 0);

    // 3B: ST.for loop scanning PursString (ASCII + non-ASCII + OOB)
    assert_eq!(${M}_sumCharCodesFor(PursString::from_static("ABC"), 3), 65 + 66 + 67);
    assert_eq!(${M}_sumCharCodesFor(PursString::from_static("ABC"), 10), 65 + 66 + 67);
    let u_s = PursString::from_utf8_slice("Aé😀");
    let exp_u: i64 = u_s.as_str().chars().map(|ch| purust_char_to_code_unit(ch) as i64).sum();
    assert_eq!(exp_u, 0x41 + 0xE9 + 0xD83D + 0xDE00);
    assert_eq!(${M}_sumCharCodesFor(u_s.clone(), u_s.cu_len()), exp_u);
    println!("W5_MULTI_OK");
}
`;
    const rsPath = join(dir, 'main.rs');
    const binPath = join(dir, 'main');
    writeFileSync(rsPath, mainRs);
    const rustcArgs = [
      '--edition=2021', '-O', '-A', 'warnings',
      ...(threaded ? ['--cfg', 'feature="threaded"'] : []),
      rsPath, '-o', binPath,
    ];
    const compile = spawnSync('rustc', rustcArgs, { encoding: 'utf8' });
    assert.equal(compile.status, 0, `rustc (${threaded ? 'Arc' : 'Rc'}) failed:\n${compile.stderr}`);
    const run = spawnSync(binPath, [], { encoding: 'utf8' });
    assert.equal(run.status, 0, `binary (${threaded ? 'Arc' : 'Rc'}) failed:\n${run.stderr}`);
    assert.match(run.stdout, /W5_MULTI_OK/);
    return generated;
  } finally {
    rmSync(dir, { recursive: true, force: true });
  }
}

test('Wave 5 codegen structure assertions (ByteArray slices, STStringBuilder + __sb + __opt_into, ASCII &[u8] BCE)', () => {
  const rs = generateRust(false);
  // 1. PurustIntSlice / byte_array_slice_now monomorphization
  assert.match(rs, /byte_array_slice_now\(\)/, 'expected ByteArray slice hoisting');
  assert.match(rs, /int_slice_now\(\)/, 'expected PurustIntSlice polymorphic fallback');
  // 2. STArray String + joinWith builder fusion + __sb worker + speculative __opt_into + safety guard
  assert.match(rs, /String::with_capacity\(256\)/, 'expected local String builder fusion');
  assert.match(rs, /fn ByteArrayStrBuilderAsciiHoist_emitNode__sb\(/, 'expected push-only __sb worker companion');
  assert.match(rs, /fn ByteArrayStrBuilderAsciiHoist_formatLeafOpt__opt_into\(/, 'expected speculative __opt_into companion');
  assert.match(rs, /formatLeafOpt__opt_into\([^\n]*&mut \*/, 'expected speculative __opt_into call inside __sb worker');
  assert.match(rs, /truncate\(__sb_mark\)/, 'expected rollback truncate on speculative miss');
  const guardStart = rs.indexOf(`pub fn ${M}_buildUsingPushLen`);
  const guardEnd = rs.indexOf('\npub fn ', guardStart + 10);
  const guardFn = rs.slice(guardStart, guardEnd > 0 ? guardEnd : undefined);
  assert.doesNotMatch(guardFn, /__purust_sb_/, 'push length used -> MUST NOT fuse into String builder');
  assert.match(guardFn, /__purust_starr_own_|Data_Array_ST_push/, 'push length used -> keeps STArray buffer');
  // 3. Hoisted &[u8] ASCII byte slice + 2-tier BCE + zero purust_char_to_code_unit in fast path
  const scanStart = rs.indexOf(`pub fn ${M}_scanAscii4`);
  const scanEnd = rs.indexOf(`pub fn ${M}_sumCharCodesFor`, scanStart);
  assert.ok(scanStart >= 0 && scanEnd > scanStart, 'expected scanAscii4');
  const scanFn = rs.slice(scanStart, scanEnd);
  assert.match(scanFn, /__purust_sbs_/, 'expected hoisted &[u8] ASCII byte slice');
  assert.match(scanFn, /get_unchecked\(/, 'expected 2-tier Slice BCE get_unchecked on &[u8]');
  assert.match(scanFn, /& 0x7F\) as i64/, 'expected known-ASCII zero-cost toCharCode lowering');
});

test('Wave 5 multi-type execution parity (Rc single-threaded)', () => {
  compileAndRun(false);
});

test('Wave 5 multi-type execution parity (Arc --threaded)', () => {
  compileAndRun(true);
});
