// Regression tests for:
// 1. O(1) PursString::char_at_cu, Value::str_char_at_cu, and cached is_ascii_fast() on search/sborrow
// 2. Zero-dependency Ryu d2s purust_show_number_into (IEEE-754 tie-to-even + PureScript format)
// 3. Typed STArray.peek_{int,number,bool,str}_now + zero-clone closed-record STArray borrowing
// 4. Zero-clone __vborrow calls inside int32_array_slice_now() loops
// 5. Sibling scalar STRef/Effect.Ref scalarization (reading one scalarized ref to write another)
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
  Op2, OpAdd, OpArrayIndex, OpArrayLength, OpEq, OpIntNum, OpIntOrd, OpIsTag,
  OpLt, OpLte, Pair, PrimEffect, PrimOp, Typed, UncurriedEffectApp, Var,
} from '../../output/PureScript.Backend.Optimizer.Syntax/index.js';

const M = 'CharAtRyuStPeek';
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

const maybeTy = new ADT('Maybe', ['Data', 'Maybe', 'Maybe'], []);
const stTy = (elem) => new ADT('Control.Monad.ST.Internal.ST', ['Control', 'Monad', 'ST', 'Internal', 'ST'], [new TypeVar('h'), elem]);
const stArrTy = (elem) => new ADT('Data.Array.ST.STArray', ['Data', 'Array', 'ST', 'STArray'], [new TypeVar('h'), elem]);
const arrIntTy = new ArrayTy(Int.value);
const pairRecTy = new RecTy(new Row([new Tuple('a', Int.value), new Tuple('b', StrTy.value)], Nothing.value));

const isJust = (e) => new PrimOp(new Op1(new OpIsTag(q('Data.Maybe', 'Just')), e));
const getJust0 = (e) => new Accessor(e, new GetCtorField(q('Data.Maybe', 'Just'), 0, 'Maybe', 'Just', 'value0', 0));

// 1. PursString charAt + indexOf inside ST.for loop (not in knownAsciiStrVars)
const sumCharCodesTy = new Func([StrTy.value, Int.value], Int.value);
const sumCharCodes = typed(sumCharCodesTy, new Abs([p('s', 0), p('n', 1)],
  app(v('Control.Monad.ST.Internal', 'run'), [
    new EffectDefer(
      new EffectBind(new Just('accRef'), 2, new PrimEffect(new EffectRefNew(litI(0))),
        new EffectBind(Nothing.value, 3,
          app(v('Control.Monad.ST.Internal', 'for'), [
            litI(0),
            loc('n', 1),
            new Abs([p('i', 4)], new EffectDefer(
              new Let(new Just('mc'), 5,
                app(v('Data.String.CodeUnits', '_charAt'), [v('Data.Maybe', 'Just'), v('Data.Maybe', 'Nothing'), loc('i', 4), loc('s', 0)]),
                new Branch([
                  new Pair(isJust(loc('mc', 5)),
                    new EffectBind(new Just('acc'), 6, new PrimEffect(new EffectRefRead(loc('accRef', 2))),
                      new EffectBind(Nothing.value, 7,
                        new PrimEffect(new EffectRefWrite(loc('accRef', 2),
                          new PrimOp(new Op2(new OpIntNum(OpAdd.value), loc('acc', 6), app(v('Data.Enum', 'toCharCode'), [getJust0(loc('mc', 5))]))))),
                        new EffectPure(v('Data.Unit', 'unit'))))),
                ], new EffectPure(v('Data.Unit', 'unit')))))),
          ]),
          new PrimEffect(new EffectRefRead(loc('accRef', 2)))))),
  ])));

// 1b. OptCharAt on a Value (Any) + OptStrIndexOf on PursString (must use str_char_at_cu and is_ascii_fast)
const valCharCodeOrNegTy = new Func([Any.value, Int.value], Int.value);
const valCharCodeOrNeg = typed(valCharCodeOrNegTy, new Abs([p('sv', 0), p('i', 1)],
  new Let(new Just('mc'), 2,
    app(v('Data.String.CodeUnits', '_charAt'), [v('Data.Maybe', 'Just'), v('Data.Maybe', 'Nothing'), loc('i', 1), loc('sv', 0)]),
    new Branch([
      new Pair(isJust(loc('mc', 2)), app(v('Data.Enum', 'toCharCode'), [getJust0(loc('mc', 2))])),
    ], litI(-1)))));

const findNeedleTy = new Func([StrTy.value, StrTy.value, Int.value], Int.value);
const findNeedle = typed(findNeedleTy, new Abs([p('pat', 0), p('hay', 1), p('start', 2)],
  new Let(new Just('mi'), 3,
    app(v('Data.String.CodeUnits', '_indexOfStartingAt'), [v('Data.Maybe', 'Just'), v('Data.Maybe', 'Nothing'), loc('pat', 0), loc('start', 2), loc('hay', 1)]),
    new Branch([
      new Pair(isJust(loc('mi', 3)), getJust0(loc('mi', 3))),
    ], litI(-1)))));

// 2. Typed STArray.peek across Int, Number, Boolean, String + fallback for Record/ADT + zero-clone closed-record borrowing
const boxRecTy = new RecTy(new Row([
  new Tuple('bools', stArrTy(BoolTy.value)),
  new Tuple('ints', stArrTy(Int.value)),
  new Tuple('nums', stArrTy(NumTy.value)),
  new Tuple('recs', stArrTy(pairRecTy)),
  new Tuple('strs', stArrTy(StrTy.value)),
], Nothing.value));

// Helper readInt :: STArray h Int -> Int -> ST h Int (small direct-eff fn inlined at call sites)
const readIntTy = new Func([stArrTy(Int.value), Int.value], stTy(Int.value));
const readInt = typed(readIntTy, new Abs([p('arr', 0), p('idx', 1)],
  new EffectDefer(
    new EffectBind(new Just('mv'), 2,
      new UncurriedEffectApp(v('Data.Array.ST', 'peekImpl'), [v('Data.Maybe', 'Just'), v('Data.Maybe', 'Nothing'), loc('idx', 1), loc('arr', 0)]),
      new EffectPure(
        new Branch([
          new Pair(isJust(loc('mv', 2)), getJust0(loc('mv', 2))),
        ], litI(-1)))))));

// Caller reading rec.ints via readInt + rec.nums / rec.bools / rec.strs directly
const readRecFieldsTy = new Func([boxRecTy, Int.value], stTy(NumTy.value));
const readRecFields = typed(readRecFieldsTy, new Abs([p('rec', 0), p('idx', 1)],
  new EffectDefer(
    new EffectBind(new Just('iv'), 2, app(v(M, 'readInt'), [getProp(loc('rec', 0), 'ints'), loc('idx', 1)]),
      new EffectBind(new Just('mn'), 3,
        new UncurriedEffectApp(v('Data.Array.ST', 'peekImpl'), [v('Data.Maybe', 'Just'), v('Data.Maybe', 'Nothing'), loc('idx', 1), getProp(loc('rec', 0), 'nums')]),
        new Let(new Just('nv'), 4,
          new Branch([new Pair(isJust(loc('mn', 3)), getJust0(loc('mn', 3)))], litN(-9.5)),
          new EffectBind(new Just('mb'), 5,
            new UncurriedEffectApp(v('Data.Array.ST', 'peekImpl'), [v('Data.Maybe', 'Just'), v('Data.Maybe', 'Nothing'), loc('idx', 1), getProp(loc('rec', 0), 'bools')]),
            new Let(new Just('bv'), 6,
              new Branch([new Pair(isJust(loc('mb', 5)), getJust0(loc('mb', 5)))], litB(false)),
              new EffectBind(new Just('ms'), 7,
                new UncurriedEffectApp(v('Data.Array.ST', 'peekImpl'), [v('Data.Maybe', 'Just'), v('Data.Maybe', 'Nothing'), loc('idx', 1), getProp(loc('rec', 0), 'strs')]),
                new Let(new Just('sv'), 8,
                  new Branch([new Pair(isJust(loc('ms', 7)), getJust0(loc('ms', 7)))], litS('')),
                  new EffectPure(
                    new Branch([
                      new Pair(loc('bv', 6), loc('nv', 4)),
                    ], new Branch([
                      new Pair(new PrimOp(new Op2(new OpIntOrd(OpEq.value), app(v('Data.String.CodeUnits', 'length'), [loc('sv', 8)]), litI(0))), litN(-1.0)),
                    ], app(v('Data.Int', 'toNumber'), [loc('iv', 2)]))))))))))))));

// Fallback check: peeking STArray h (Record { a :: Int, b :: String }) must use boxed Data_Array_ST_peek_now
const readRecElemFieldTy = new Func([boxRecTy, Int.value], stTy(Int.value));
const readRecElemField = typed(readRecElemFieldTy, new Abs([p('rec', 0), p('idx', 1)],
  new EffectDefer(
    new EffectBind(new Just('mr'), 2,
      new UncurriedEffectApp(v('Data.Array.ST', 'peekImpl'), [v('Data.Maybe', 'Just'), v('Data.Maybe', 'Nothing'), loc('idx', 1), getProp(loc('rec', 0), 'recs')]),
      new EffectPure(
        new Branch([
          new Pair(isJust(loc('mr', 2)), getProp(typed(pairRecTy, getJust0(loc('mr', 2))), 'a')),
        ], litI(-7)))))));

// 3. Zero-clone __vborrow inside int32_array_slice_now() loop
const peekPairSumTy = new Func([arrIntTy, Int.value], Int.value);
const peekPairSum = typed(peekPairSumTy, new Abs([p('xs', 0), p('i', 1)],
  new PrimOp(new Op2(new OpIntNum(OpAdd.value),
    new PrimOp(new Op2(OpArrayIndex.value, loc('xs', 0), loc('i', 1))),
    new PrimOp(new Op2(OpArrayIndex.value, loc('xs', 0), new PrimOp(new Op2(new OpIntNum(OpAdd.value), loc('i', 1), litI(1)))))))));

const sliceLoopCallingVborrowTy = new Func([arrIntTy, Int.value], Int.value);
const sliceLoopCallingVborrow = typed(sliceLoopCallingVborrowTy, new Abs([p('xs', 0), p('limit', 1)],
  app(v('Control.Monad.ST.Internal', 'run'), [
    new EffectDefer(
      new EffectBind(new Just('accRef'), 2, new PrimEffect(new EffectRefNew(litI(0))),
        new EffectBind(Nothing.value, 3,
          app(v('Control.Monad.ST.Internal', 'for'), [
            litI(0),
            loc('limit', 1),
            new Abs([p('i', 4)], new EffectDefer(
              new EffectBind(new Just('acc'), 5, new PrimEffect(new EffectRefRead(loc('accRef', 2))),
                new Let(new Just('v0'), 6, new PrimOp(new Op2(OpArrayIndex.value, loc('xs', 0), loc('i', 4))),
                  new Let(new Just('ps'), 7, app(v(M, 'peekPairSum'), [loc('xs', 0), loc('i', 4)]),
                    new EffectBind(Nothing.value, 8,
                      new PrimEffect(new EffectRefWrite(loc('accRef', 2),
                        new PrimOp(new Op2(new OpIntNum(OpAdd.value), loc('acc', 5),
                          new PrimOp(new Op2(new OpIntNum(OpAdd.value), loc('v0', 6), loc('ps', 7))))))),
                      new EffectPure(v('Data.Unit', 'unit')))))))),
          ]),
          new PrimEffect(new EffectRefRead(loc('accRef', 2)))))),
  ])));

// 4. Sibling scalar STRef scalarization (posRef -> foundRef, plus Number and Boolean sibling refs)
const siblingScalarRefsTy = new Func([Int.value, Int.value], Int.value);
const siblingScalarRefs = typed(siblingScalarRefsTy, new Abs([p('target', 0), p('limit', 1)],
  app(v('Control.Monad.ST.Internal', 'run'), [
    new EffectDefer(
      new EffectBind(new Just('posRef'), 2, new PrimEffect(new EffectRefNew(litI(0))),
        new EffectBind(new Just('foundRef'), 3, new PrimEffect(new EffectRefNew(litI(-1))),
          new EffectBind(new Just('flagRef'), 4, new PrimEffect(new EffectRefNew(litB(false))),
            new EffectBind(new Just('flagCopyRef'), 5, new PrimEffect(new EffectRefNew(litB(false))),
              new EffectBind(Nothing.value, 6,
                app(v('Control.Monad.ST.Internal', 'while'), [
                  new EffectDefer(
                    new EffectBind(new Just('f'), 7, new PrimEffect(new EffectRefRead(loc('foundRef', 3))),
                      new Branch([
                        new Pair(new PrimOp(new Op2(new OpIntOrd(OpLt.value), loc('f', 7), litI(0))),
                          new EffectBind(new Just('pos'), 8, new PrimEffect(new EffectRefRead(loc('posRef', 2))),
                            new EffectPure(new PrimOp(new Op2(new OpIntOrd(OpLte.value), loc('pos', 8), loc('limit', 1)))))),
                      ], new EffectPure(litB(false))))),
                  new EffectDefer(
                    new EffectBind(new Just('cur'), 9, new PrimEffect(new EffectRefRead(loc('posRef', 2))),
                      new EffectBind(Nothing.value, 10,
                        new PrimEffect(new EffectRefWrite(loc('posRef', 2), new PrimOp(new Op2(new OpIntNum(OpAdd.value), loc('cur', 9), litI(1))))),
                        new Branch([
                          new Pair(new PrimOp(new Op2(new OpIntOrd(OpEq.value), loc('cur', 9), loc('target', 0))),
                            new EffectBind(Nothing.value, 11, new PrimEffect(new EffectRefWrite(loc('foundRef', 3), loc('cur', 9))),
                              new EffectBind(Nothing.value, 12, new PrimEffect(new EffectRefWrite(loc('flagRef', 4), litB(true))),
                                new EffectBind(new Just('fl'), 13, new PrimEffect(new EffectRefRead(loc('flagRef', 4))),
                                  new EffectBind(Nothing.value, 14, new PrimEffect(new EffectRefWrite(loc('flagCopyRef', 5), loc('fl', 13))),
                                    new EffectPure(v('Data.Unit', 'unit'))))))),
                        ], new EffectPure(v('Data.Unit', 'unit')))))),
                ]),
                new EffectBind(new Just('res'), 15, new PrimEffect(new EffectRefRead(loc('foundRef', 3))),
                  new EffectBind(new Just('ok'), 16, new PrimEffect(new EffectRefRead(loc('flagCopyRef', 5))),
                    new EffectPure(new Branch([new Pair(loc('ok', 16), loc('res', 15))], litI(-2))))))))))),
  ])));

// 5. Direct Data.Show.showNumberImpl & showIntImpl -> zero-temp PursString intrinsics
const showNumDirectTy = new Func([NumTy.value], StrTy.value);
const showNumDirect = typed(showNumDirectTy, new Abs([p('x', 0)], app(v('Data.Show', 'showNumberImpl'), [loc('x', 0)])));

const showIntDirectTy = new Func([Int.value], StrTy.value);
const showIntDirect = typed(showIntDirectTy, new Abs([p('x', 0)], app(v('Data.Show', 'showIntImpl'), [loc('x', 0)])));

const arities = mapFromFoldable(ordString)(foldableArray)([
  new Tuple(`${M}_sumCharCodes`, sumCharCodesTy),
  new Tuple(`${M}_valCharCodeOrNeg`, valCharCodeOrNegTy),
  new Tuple(`${M}_findNeedle`, findNeedleTy),
  new Tuple(`${M}_readInt`, readIntTy),
  new Tuple(`${M}_readRecFields`, readRecFieldsTy),
  new Tuple(`${M}_readRecElemField`, readRecElemFieldTy),
  new Tuple(`${M}_peekPairSum`, peekPairSumTy),
  new Tuple(`${M}_sliceLoopCallingVborrow`, sliceLoopCallingVborrowTy),
  new Tuple(`${M}_siblingScalarRefs`, siblingScalarRefsTy),
  new Tuple(`${M}_showNumDirect`, showNumDirectTy),
  new Tuple(`${M}_showIntDirect`, showIntDirectTy),
  new Tuple('Data_Show_showNumberImpl', new Func([NumTy.value], StrTy.value)),
  new Tuple('Data_Show_showIntImpl', new Func([Int.value], StrTy.value)),
  new Tuple('Control_Monad_ST_Internal_run', new Func([Any.value], Any.value)),
  new Tuple('Control_Monad_ST_Internal_for', new Func([Int.value, Int.value, Any.value], Unit.value)),
  new Tuple('Control_Monad_ST_Internal_while', new Func([Any.value, Any.value], Unit.value)),
  new Tuple('Data_Array_ST_peekImpl', new Func([Any.value, Any.value, Int.value, Any.value], Any.value)),
  new Tuple('Data_Maybe_Just', new Func([Any.value], maybeTy)),
  new Tuple('Data_Maybe_Nothing', maybeTy),
  new Tuple('Data_Enum_toCharCode', new Func([CharTy.value], Int.value)),
  new Tuple('Data_Int_toNumber', new Func([Int.value], NumTy.value)),
  new Tuple('Data_String_CodeUnits__charAt', new Func([Any.value, Any.value, Int.value, StrTy.value], maybeTy)),
  new Tuple('Data_String_CodeUnits__indexOfStartingAt', new Func([Any.value, Any.value, StrTy.value, Int.value, StrTy.value], maybeTy)),
  new Tuple('Data_String_CodeUnits_length', new Func([StrTy.value], Int.value)),
  new Tuple('Data_Unit_unit', Unit.value),
]);

const shapes = ['a,b', 'bools,ints,nums,recs,strs'];
const modCode = codegenModuleWithLayouts(emptyMap)({
  threaded: false,
  moduleValues: emptySet,
  moduleExports: setFromFoldable(foldableArray)(ordString)([
    'sumCharCodes', 'valCharCodeOrNeg', 'findNeedle', 'readInt', 'readRecFields',
    'readRecElemField', 'peekPairSum', 'sliceLoopCallingVborrow', 'siblingScalarRefs',
    'showNumDirect', 'showIntDirect',
  ]),
  fieldRenames: emptyMap,
  knownRecordShapes: setFromFoldable(foldableArray)(ordString)(shapes),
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
  bindings: [{
    recursive: false,
    bindings: [
      new Tuple('sumCharCodes', sumCharCodes),
      new Tuple('valCharCodeOrNeg', valCharCodeOrNeg),
      new Tuple('findNeedle', findNeedle),
      new Tuple('readInt', readInt),
      new Tuple('readRecFields', readRecFields),
      new Tuple('readRecElemField', readRecElemField),
      new Tuple('peekPairSum', peekPairSum),
      new Tuple('sliceLoopCallingVborrow', sliceLoopCallingVborrow),
      new Tuple('siblingScalarRefs', siblingScalarRefs),
      new Tuple('showNumDirect', showNumDirect),
      new Tuple('showIntDirect', showIntDirect),
    ],
  }],
});

test('structural codegen assertions for char_at_cu, is_ascii_fast, typed STArray.peek, zero-clone vborrow, and sibling STRef scalarization', () => {
  const sumFn = modCode.slice(modCode.indexOf(`pub fn ${M}_sumCharCodes`), modCode.indexOf(`pub fn ${M}_valCharCodeOrNeg`));
  assert.match(sumFn, /\.char_at_cu\(/, 'OptCharAt on PursString must emit PursString::char_at_cu');
  assert.doesNotMatch(sumFn, /Data_String_CodeUnits__charAt_fast\(/, 'OptCharAt on PursString must NOT fall back to O(N) charAt_fast');

  const valFn = modCode.slice(modCode.indexOf(`pub fn ${M}_valCharCodeOrNeg`), modCode.indexOf(`pub fn ${M}_findNeedle`));
  assert.match(valFn, /\.str_char_at_cu\(/, 'OptCharAt on Value must emit Value::str_char_at_cu');

  const findFn = modCode.slice(modCode.indexOf(`pub fn ${M}_findNeedle`), modCode.indexOf(`pub fn ${M}_readInt`));
  assert.match(findFn, /is_ascii_fast\(\)/, 'OptStrIndexOfStartingAt on PursString must use cached is_ascii_fast()');

  const readRecFn = modCode.slice(modCode.indexOf(`pub fn ${M}_readRecFields__eff`), modCode.indexOf(`pub fn ${M}_readRecElemField`));
  assert.match(readRecFn, /Data_Array_ST_peek_int_now/, 'inlined STArray.peek on STArray h Int must emit Data_Array_ST_peek_int_now');
  assert.match(readRecFn, /Data_Array_ST_peek_number_now/, 'STArray.peek on STArray h Number must emit Data_Array_ST_peek_number_now');
  assert.match(readRecFn, /Data_Array_ST_peek_bool_now/, 'STArray.peek on STArray h Boolean must emit Data_Array_ST_peek_bool_now');
  assert.match(readRecFn, /Data_Array_ST_peek_str_now/, 'STArray.peek on STArray h String must emit Data_Array_ST_peek_str_now');
  assert.match(readRecFn, /Record_bools_ints_nums_recs_strs::borrow_from_value/, 'closed-record STArray peek must borrow via borrow_from_value');
  assert.doesNotMatch(readRecFn, /Data_Array_ST_peek_now\(/, 'typed closed-record STArray peeks must not fall back to boxed Data_Array_ST_peek_now');
  assert.doesNotMatch(readRecFn, /\.ints\.as_ref\(\)\.unwrap\(\)\.clone\(\)/, 'closed-record STArray field peek must borrow without cloning');

  const readRecElemFn = modCode.slice(modCode.indexOf(`pub fn ${M}_readRecElemField__eff`), modCode.indexOf(`pub fn ${M}_peekPairSum`));
  assert.match(readRecElemFn, /Data_Array_ST_peek_now\(/, 'non-primitive STArray h Record must safely fall back to Data_Array_ST_peek_now');
  assert.match(readRecElemFn, /Record_bools_ints_nums_recs_strs::borrow_from_value/, 'fallback STArray h Record peek must still zero-clone borrow the record');

  const sliceFn = modCode.slice(modCode.indexOf(`pub fn ${M}_sliceLoopCallingVborrow`), modCode.indexOf(`pub fn ${M}_siblingScalarRefs`));
  assert.match(sliceFn, /int32_array_slice_now/, 'loop must hoist int32_array_slice_now');
  assert.match(sliceFn, /peekPairSum__vborrow\(&?purs_local_0,/, '__vborrow inside int32_array_slice_now loop must borrow purs_local_0 directly');
  assert.doesNotMatch(sliceFn, /peekPairSum__vborrow\(&\(purs_local_0\.clone\(\)\)/, '__vborrow inside slice loop must not emit &(purs_local_0.clone())');

  const sibFn = modCode.slice(modCode.indexOf(`pub fn ${M}_siblingScalarRefs`), modCode.indexOf(`pub fn ${M}_showNumDirect`));
  assert.match(sibFn, /let mut __purust_lref_purs_local_2: i64/, 'posRef must scalarize to i64');
  assert.match(sibFn, /let mut __purust_lref_purs_local_3: i64/, 'sibling foundRef written from posRef must also scalarize to i64');
  assert.match(sibFn, /let mut __purust_lref_purs_local_4: bool/, 'flagRef must scalarize to bool');
  assert.match(sibFn, /let mut __purust_lref_purs_local_5: bool/, 'sibling flagCopyRef written from flagRef must also scalarize to bool');
  assert.doesNotMatch(sibFn, /__purust_lref_purs_local_3\.clone\(\)/, 'scalarized sibling Int ref must never clone a boxed Value');

  const showNumFn = modCode.slice(modCode.indexOf(`pub fn ${M}_showNumDirect`), modCode.indexOf(`pub fn ${M}_showIntDirect`));
  assert.match(showNumFn, /purust_core::purust_show_number_purs_string\(/, 'direct Data.Show.showNumberImpl must lower to purust_show_number_purs_string');
  const showIntFn = modCode.slice(modCode.indexOf(`pub fn ${M}_showIntDirect`));
  assert.match(showIntFn, /purust_core::purust_show_int_purs_string\(/, 'direct Data.Show.showIntImpl must lower to purust_show_int_purs_string');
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
mod Purs_Data_Int {
    pub fn Data_Int_toNumber(n: i64) -> f64 { n as f64 }
}
#[allow(non_snake_case)]
mod Purs_Data_Maybe {
    #[derive(Clone)]
    pub enum Maybe { Just(crate::UnknownType), Nothing }
    impl Maybe {
        pub fn __purust_ctor_Nothing() -> ${rc}<Maybe> { ${rc}::new(Maybe::Nothing) }
    }
    pub fn Data_Maybe_Just(v: crate::UnknownType) -> ${rc}<Maybe> { ${rc}::new(Maybe::Just(v)) }
    pub fn Data_Maybe_Nothing() -> ${rc}<Maybe> { Maybe::__purust_ctor_Nothing() }
}
#[allow(non_snake_case)]
mod Purs_Data_String_CodeUnits {
    #[inline]
    pub fn Data_String_CodeUnits__charAt_fast(index: i64, s: &str) -> Option<char> {
        let b = s.as_bytes();
        if (index as u64) >= (b.len() as u64) { return None; }
        let idx = index as usize;
        if b[..=idx].is_ascii() { return Some(unsafe { *b.get_unchecked(idx) } as char); }
        s.chars().nth(idx)
    }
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
#[allow(non_snake_case)]
mod Purs_Data_Array_ST {
    use purust_core::*;
    pub enum PurustSTBuf {
        Empty,
        Int32s(Vec<i32>),
        Ints(Vec<i64>),
        Numbers(Vec<f64>),
        Bools(Vec<bool>),
        Boxed(Vec<crate::UnknownType>),
    }
    impl PurustSTBuf {
        pub fn get(&self, i: usize) -> Option<crate::UnknownType> {
            match self {
                PurustSTBuf::Empty => None,
                PurustSTBuf::Int32s(v) => v.get(i).map(|&x| mk_int(x as i64)),
                PurustSTBuf::Ints(v) => v.get(i).map(|&x| mk_int(x)),
                PurustSTBuf::Numbers(v) => v.get(i).map(|&x| mk_number(x)),
                PurustSTBuf::Bools(v) => v.get(i).map(|&x| mk_bool(x)),
                PurustSTBuf::Boxed(v) => v.get(i).cloned(),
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
        pub fn ensure_mut_int32s(&mut self) -> Option<&mut Vec<i32>> { if matches!(self, PurustSTBuf::Empty) { *self = PurustSTBuf::Int32s(Vec::new()); } match self { PurustSTBuf::Int32s(v) => Some(v), _ => None } }
        pub fn ensure_mut_numbers(&mut self) -> Option<&mut Vec<f64>> { if matches!(self, PurustSTBuf::Empty) { *self = PurustSTBuf::Numbers(Vec::new()); } match self { PurustSTBuf::Numbers(v) => Some(v), _ => None } }
        pub fn ensure_mut_bools(&mut self) -> Option<&mut Vec<bool>> { if matches!(self, PurustSTBuf::Empty) { *self = PurustSTBuf::Bools(Vec::new()); } match self { PurustSTBuf::Bools(v) => Some(v), _ => None } }
        pub fn ensure_mut_boxed(&mut self) -> Option<&mut Vec<crate::UnknownType>> { if matches!(self, PurustSTBuf::Empty) { *self = PurustSTBuf::Boxed(Vec::new()); } match self { PurustSTBuf::Boxed(v) => Some(v), _ => None } }
    }
    pub struct PurustSTArray(pub crate::perceus_ptr::STCell<PurustSTBuf>);
    impl PurustSTArray {
        pub fn lock(&self) -> crate::perceus_ptr::STCellGuard<'_, PurustSTBuf> { self.0.lock() }
    }
    pub fn purust_st_array(a: &crate::UnknownType) -> &PurustSTArray { a.unwrap_class::<PurustSTArray>() }
    pub fn mk_st(buf: PurustSTBuf) -> crate::UnknownType { Value::Class(${rc}::new(PurustSTArray(crate::perceus_ptr::STCell::new(buf)))) }
    #[inline(always)]
    pub fn Data_Array_ST_peek_int_now(i: i64, a: &crate::UnknownType) -> Option<i64> {
        let idx = usize::try_from(i).ok()?;
        match &*purust_st_array(a).lock() {
            PurustSTBuf::Int32s(v) => v.get(idx).map(|&x| x as i64),
            PurustSTBuf::Ints(v) => v.get(idx).copied(),
            PurustSTBuf::Empty => None,
            other => other.get(idx).map(|v| v.into_int()),
        }
    }
    #[inline(always)]
    pub fn Data_Array_ST_peek_number_now(i: i64, a: &crate::UnknownType) -> Option<f64> {
        let idx = usize::try_from(i).ok()?;
        match &*purust_st_array(a).lock() {
            PurustSTBuf::Numbers(v) => v.get(idx).copied(),
            PurustSTBuf::Empty => None,
            other => other.get(idx).map(|v| v.into_number()),
        }
    }
    #[inline(always)]
    pub fn Data_Array_ST_peek_bool_now(i: i64, a: &crate::UnknownType) -> Option<bool> {
        let idx = usize::try_from(i).ok()?;
        match &*purust_st_array(a).lock() {
            PurustSTBuf::Bools(v) => v.get(idx).copied(),
            PurustSTBuf::Empty => None,
            other => other.get(idx).map(|v| v.into_bool()),
        }
    }
    #[inline(always)]
    pub fn Data_Array_ST_peek_str_now(i: i64, a: &crate::UnknownType) -> Option<PursString> {
        let idx = usize::try_from(i).ok()?;
        match &*purust_st_array(a).lock() {
            PurustSTBuf::Boxed(v) => v.get(idx).map(|v| v.unwrap_purs_string()),
            PurustSTBuf::Empty => None,
            other => other.get(idx).map(|v| v.into_purs_string()),
        }
    }
    #[inline(always)]
    pub fn Data_Array_ST_peek_now(i: i64, a: &crate::UnknownType) -> Option<crate::UnknownType> {
        usize::try_from(i).ok().and_then(|idx| purust_st_array(a).lock().get(idx))
    }
}
use Purs_Data_Unit::*;
use Purs_Data_Int::*;
use Purs_Data_Maybe::*;
use Purs_Data_String_CodeUnits::*;
use Purs_Data_Array_ST::*;

${body}

fn show_num(x: f64) -> String {
    let mut s = String::new();
    purust_show_number_into(&mut s, x);
    assert_eq!(purust_show_number_len(x), s.len() as i64, "len mismatch for {:?} -> {}", x, s);
    s
}

fn main() {
    // 1. PursString::char_at_cu & Value::str_char_at_cu across all representations & edge cases
    let cases: Vec<PursString> = vec![
        PursString::EMPTY,
        PursString::from_static("abc"),                                            // inline ASCII
        PursString::from_utf8_slice("aéλ"),                                        // inline BMP Unicode
        PursString::from_utf8_slice("a😀b"),                                       // inline surrogate pair
        PursString::from_static("0123456789abcdef_static_ascii_string"),           // static ASCII
        PursString::from_static("héllo_wörld_static_unicode_0123456789"),          // static non-ASCII
        PursString::from_std_string("a".repeat(300)),                              // heap ASCII
        PursString::from_utf8_owned("ab".repeat(80) + "é😀λ" + &"cd".repeat(80)), // heap mixed + cont_index
    ];
    for ps in &cases {
        let s = ps.as_str();
        let expected: Vec<char> = s.chars().collect();
        assert_eq!(ps.char_at_cu(-1), None);
        assert_eq!(ps.char_at_cu(i64::MIN), None);
        assert_eq!(ps.char_at_cu(expected.len() as i64), None);
        assert_eq!(ps.char_at_cu(expected.len() as i64 + 100), None);
        let val = Value::SharedString(ps.clone());
        let leg = Value::String(s.to_owned());
        for (i, &ch) in expected.iter().enumerate() {
            assert_eq!(ps.char_at_cu(i as i64), Some(ch));
            assert_eq!(val.str_char_at_cu(i as i64), Some(ch));
            assert_eq!(leg.str_char_at_cu(i as i64), Some(ch));
        }
        assert_eq!(val.str_char_at_cu(-1), None);
        assert_eq!(leg.str_char_at_cu(expected.len() as i64), None);
    }
    // Sliced ASCII subrange & non-ASCII subrange inside a large non-ASCII buffer
    let big_mixed = PursString::from_utf8_owned("é".repeat(100) + &"0123456789abcdef".repeat(20) + "😀λ");
    let ascii_sub = big_mixed.slice_cu(100, 420);
    let uni_sub = big_mixed.slice_cu(50, 423);
    for sub in [&ascii_sub, &uni_sub] {
        let chars: Vec<char> = sub.as_str().chars().collect();
        for (i, &c) in chars.iter().enumerate() {
            assert_eq!(sub.char_at_cu(i as i64), Some(c));
        }
        assert_eq!(sub.char_at_cu(chars.len() as i64), None);
    }

    // Compiled charAt & indexOf functions
    let ascii_4k = PursString::from_std_string("ABCD".repeat(1024));
    assert_eq!(${M}_sumCharCodes(ascii_4k.clone(), 4096), 1024 * (65 + 66 + 67 + 68));
    let emoji_ps = PursString::from_utf8_owned("A😀B".to_owned());
    assert_eq!(${M}_sumCharCodes(emoji_ps.clone(), 4), 65 + 0xD83D + 0xDE00 + 66);
    assert_eq!(${M}_valCharCodeOrNeg(Value::SharedString(emoji_ps.clone()), 0), 65);
    assert_eq!(${M}_valCharCodeOrNeg(Value::SharedString(emoji_ps.clone()), 1), 0xD83D);
    assert_eq!(${M}_valCharCodeOrNeg(Value::SharedString(emoji_ps.clone()), 2), 0xDE00);
    assert_eq!(${M}_valCharCodeOrNeg(Value::SharedString(emoji_ps.clone()), 3), 66);
    assert_eq!(${M}_valCharCodeOrNeg(Value::SharedString(emoji_ps.clone()), 4), -1);
    assert_eq!(${M}_findNeedle("CD".into(), ascii_4k.clone(), 100), 102);
    assert_eq!(${M}_findNeedle("B".into(), emoji_ps.clone(), 1), 3);

    // 2. Ryu d2s purust_show_number_into (specials, boundaries, tie-to-even, round-trip)
    assert_eq!(show_num(f64::NAN), "NaN");
    assert_eq!(show_num(0.0), "0.0");
    assert_eq!(show_num(-0.0), "0.0");
    assert_eq!(show_num(f64::INFINITY), "Infinity");
    assert_eq!(show_num(f64::NEG_INFINITY), "-Infinity");
    assert_eq!(show_num(42.0), "42.0");
    assert_eq!(show_num(-9007199254740991.0), "-9007199254740991.0");
    assert_eq!(show_num(9007199254740992.0), "9007199254740992.0");
    assert_eq!(show_num(1e-6), "0.000001");
    assert_eq!(show_num(9.999999999999997e-7), "9.999999999999997e-7");
    assert_eq!(show_num(1e-7), "1e-7");
    assert_eq!(show_num(1e20), "100000000000000000000.0");
    assert_eq!(show_num(1e21), "1e+21");
    assert_eq!(show_num(-1.5e21), "-1.5e+21");
    assert_eq!(show_num(f64::from_bits(1)), "5e-324");
    assert_eq!(show_num(f64::MIN_POSITIVE), "2.2250738585072014e-308");
    assert_eq!(show_num(f64::MAX), "1.7976931348623157e+308");
    assert_eq!(show_num(2.0f64.powi(-25)), "2.9802322387695312e-8");
    assert_eq!(show_num(562949953421312.25), "562949953421312.2");
    assert_eq!(show_num(267974754781290.625), "267974754781290.62");
    // Round-trip check on 5,000 pseudo-random finite f64s
    let mut seed = 0xdead_beef_cafe_babe_u64;
    for _ in 0..5000 {
        seed = seed.wrapping_add(0x9e37_79b9_7f4a_7c15);
        let mut z = seed;
        z = (z ^ (z >> 30)).wrapping_mul(0xbf58_476d_1ce4_e5b9);
        z = (z ^ (z >> 27)).wrapping_mul(0x94d0_49bb_1331_11eb);
        z ^= z >> 31;
        let x = f64::from_bits(z);
        let s = show_num(x);
        if x.is_finite() {
            let parsed: f64 = s.parse().expect("valid float");
            if x == 0.0 { assert_eq!(parsed, 0.0); } else { assert_eq!(parsed.to_bits(), x.to_bits()); }
        }
    }

    // 3. Typed STArray.peek across Int, Number (incl. -0.0/NaN/Inf), Boolean, String + Record fallback + OOB/negative
    let pair0 = Record_a_b::into_value(Record_a_b { a: Some(mk_int(777)), b: Some(mk_shared_string("alpha")) });
    let pair1 = Record_a_b::into_value(Record_a_b { a: Some(mk_int(-42)), b: Some(mk_shared_string("beta")) });
    let rec = Record_bools_ints_nums_recs_strs::into_value(Record_bools_ints_nums_recs_strs {
        bools: Some(mk_st(PurustSTBuf::Bools(vec![true, false, true, true]))),
        ints: Some(mk_st(PurustSTBuf::Int32s(vec![11, 22, 33, 44]))),
        nums: Some(mk_st(PurustSTBuf::Numbers(vec![-0.0, 2.5, f64::INFINITY, f64::NAN]))),
        recs: Some(mk_st(PurustSTBuf::Boxed(vec![pair0, pair1]))),
        strs: Some(mk_st(PurustSTBuf::Boxed(vec![
            mk_shared_string("ok"),
            mk_shared_string("café"),
            mk_shared_string(""),
            mk_shared_string("z"),
        ]))),
    });
    let r0 = ${M}_readRecFields__eff(rec.clone(), 0).into_number();
    assert!(r0 == 0.0 && r0.is_sign_negative(), "must preserve -0.0");
    assert_eq!(${M}_readRecFields__eff(rec.clone(), 1).into_number(), 22.0);
    assert!(${M}_readRecFields__eff(rec.clone(), 2).into_number().is_infinite());
    assert!(${M}_readRecFields__eff(rec.clone(), 3).into_number().is_nan());
    assert_eq!(${M}_readRecFields__eff(rec.clone(), 99).into_number(), -1.0);
    assert_eq!(${M}_readRecFields__eff(rec.clone(), -1).into_number(), -1.0);
    assert_eq!(${M}_readRecElemField__eff(rec.clone(), 0).into_int(), 777);
    assert_eq!(${M}_readRecElemField__eff(rec.clone(), 1).into_int(), -42);
    assert_eq!(${M}_readRecElemField__eff(rec.clone(), 2).into_int(), -7);
    assert_eq!(${M}_readRecElemField__eff(rec.clone(), -1).into_int(), -7);

    // 4. Zero-clone __vborrow inside int32_array_slice_now() loop
    let arr32 = mk_int32_array(vec![10, 20, 30, 40]);
    // i=0: 10 + (10+20)=40; i=1: 20 + (20+30)=70; i=2: 30 + (30+40)=100 => 210
    assert_eq!(${M}_sliceLoopCallingVborrow(arr32, 3), 210);
    let arr64 = mk_int_array(vec![10, 20, 30, 40]);
    assert_eq!(${M}_sliceLoopCallingVborrow(arr64, 3), 210);

    // 5. Sibling scalar STRef scalarization
    assert_eq!(${M}_siblingScalarRefs(7, 20), 7);
    assert_eq!(${M}_siblingScalarRefs(0, 5), 0);
    assert_eq!(${M}_siblingScalarRefs(99, 10), -2);

    // 6. Direct showNumberImpl / showIntImpl PursString intrinsics (inline <=15B + heap >15B, ASCII flag preset)
    let sn_long = ${M}_showNumDirect(-65.61361699999998);
    assert_eq!(sn_long.as_str(), "-65.61361699999998");
    assert!(sn_long.is_ascii_fast());
    assert_eq!(sn_long.cu_len(), 18);
    let sn_short = ${M}_showNumDirect(42.5);
    assert_eq!(sn_short.as_str(), "42.5");
    assert!(sn_short.is_ascii_fast());
    assert_eq!(${M}_showNumDirect(-0.0).as_str(), "0.0");
    assert_eq!(${M}_showNumDirect(f64::NAN).as_str(), "NaN");
    assert_eq!(${M}_showNumDirect(f64::NEG_INFINITY).as_str(), "-Infinity");
    assert_eq!(${M}_showIntDirect(0).as_str(), "0");
    assert_eq!(${M}_showIntDirect(-2147483648).as_str(), "-2147483648");
    assert_eq!(${M}_showIntDirect(i64::MIN).as_str(), "-9223372036854775808");
    assert!(${M}_showIntDirect(i64::MIN).is_ascii_fast());
}
`;
  const dir = mkdtempSync(join(tmpdir(), `purust-charat-ryu-stpeek-${threaded ? 'arc' : 'rc'}-`));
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

test('char_at_cu, Ryu d2s, typed STArray.peek, zero-clone vborrow, and sibling STRef execute cleanly in Rc mode', () => {
  buildAndRun(false);
});

test('char_at_cu, Ryu d2s, typed STArray.peek, zero-clone vborrow, and sibling STRef execute cleanly in Arc (--threaded) mode', () => {
  buildAndRun(true);
});
