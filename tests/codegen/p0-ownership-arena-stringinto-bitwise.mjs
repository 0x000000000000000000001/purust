// Regression tests for P0 codegen fixes:
// 1. Multi-use Value::into_* unboxing (E0382) across Int, Number, Boolean, Char, String, ADT, Record
// 2. Fused array_get_opt literal guard ownership (E0382) across scalar and non-Copy element types
// 3. Release-only Arena ADT + StringInto interaction (E0599)
// 4. StringInto local LetRec binding preservation when referenced in value position (E0425)
// 5. Negative integer literal unary minus precedence in bitwise and negate ops (E0600)
// 6. IEEE-754 Ord Number compare semantics on NaN, -0.0, +/-Inf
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
import { empty as emptySet, singleton as setSingleton } from '../../output/Data.Set/index.js';
import { foldableArray } from '../../output/Data.Foldable/index.js';
import { ordString } from '../../output/Data.Ord/index.js';
import { Just, Nothing } from '../../output/Data.Maybe/index.js';
import { Tuple } from '../../output/Data.Tuple/index.js';
import {
  ADT, Any, Array as ArrayTy, Boolean as BoolTy, Char as CharTy, Func, Int,
  LitBoolean, LitChar, LitInt, LitNumber, LitString, Number as NumTy,
  Qualified, String as StrTy, Unit,
} from '../../output/PureScript.Backend.Optimizer.CoreFn/index.js';
import {
  Abs, Accessor, App, Branch, CtorSaturated, GetCtorField, GetProp, Let, LetRec,
  Lit, Local, Op1, Op2, OpAdd, OpBooleanAnd, OpBooleanNot, OpBooleanOrd, OpCharOrd,
  OpEq, OpGt, OpIntBitAnd, OpIntBitNot, OpIntBitOr, OpIntBitShiftLeft,
  OpIntBitShiftRight, OpIntBitXor, OpIntBitZeroFillShiftRight, OpIntNegate,
  OpIntNum, OpIntOrd, OpLte, OpIsTag, OpNumberNum, OpNumberOrd, OpStringAppend,
  OpStringOrd, OpSubtract, Pair, PrimOp, Typed, UncurriedApp, Var,
} from '../../output/PureScript.Backend.Optimizer.Syntax/index.js';

const M = 'P0CodegenRegressions';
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
const typed = (ty, e) => new Typed(ty, e);
const isTag = (m, c, e) => new PrimOp(new Op1(new OpIsTag(q(m, c)), e));
const getField = (m, ty, c, idx, e) => new Accessor(e, new GetCtorField(q(m, c), null, ty, c, `value${idx}`, idx));

const maybeTy = (a) => new ADT('Maybe', ['Data', 'Maybe', 'Maybe'], [a]);
const orderingTy = new ADT('Ordering', ['Data', 'Ordering', 'Ordering'], []);
const nodeTy = new ADT('Node', [M, 'Node'], []);

// 1. Multi-use Value::into_* unboxing (x + x, x && x, x == x, x <> x on Any-typed locals)
const addSelfValTy = new Func([Any.value], Int.value);
const addSelfVal = typed(addSelfValTy, new Abs([p('x', 0)],
  new PrimOp(new Op2(new OpIntNum(OpAdd.value), loc('x', 0), loc('x', 0)))));

const addSelfNumValTy = new Func([Any.value], NumTy.value);
const addSelfNumVal = typed(addSelfNumValTy, new Abs([p('x', 0)],
  new PrimOp(new Op2(new OpNumberNum(OpAdd.value), loc('x', 0), loc('x', 0)))));

const eqSelfNumValTy = new Func([Any.value], BoolTy.value);
const eqSelfNumVal = typed(eqSelfNumValTy, new Abs([p('x', 0)],
  new PrimOp(new Op2(new OpNumberOrd(OpEq.value), loc('x', 0), loc('x', 0)))));

const andSelfBoolValTy = new Func([Any.value], BoolTy.value);
const andSelfBoolVal = typed(andSelfBoolValTy, new Abs([p('x', 0)],
  new PrimOp(new Op2(OpBooleanAnd.value, loc('x', 0), loc('x', 0)))));

const eqSelfCharValTy = new Func([Any.value], BoolTy.value);
const eqSelfCharVal = typed(eqSelfCharValTy, new Abs([p('x', 0)],
  new PrimOp(new Op2(new OpCharOrd(OpEq.value), loc('x', 0), loc('x', 0)))));

const appendSelfStrValTy = new Func([Any.value], StrTy.value);
const appendSelfStrVal = typed(appendSelfStrValTy, new Abs([p('x', 0)],
  new PrimOp(new Op2(OpStringAppend.value, loc('x', 0), loc('x', 0)))));

// Multi-use Value inside nested bitwise + sub (purs-deflate Bug 1 pattern: x - (x .&. 7))
const alignDownValTy = new Func([Any.value], Int.value);
const alignDownVal = typed(alignDownValTy, new Abs([p('x', 0)],
  new PrimOp(new Op2(new OpIntNum(OpSubtract.value),
    loc('x', 0),
    new PrimOp(new Op2(OpIntBitAnd.value, loc('x', 0), litI(7)))))));

// 2. Fused array_get_opt literal guard with non-trivial fallback (purs-symfony-routing S2 pattern)
// Guard consumes scrutinee as Int/Number/Boolean/String while __purust_opt_match moves it.
const mkOptGuardFn = (name, elTy, guardOp, guardLit, hitVal, missVal) => {
  const fnTy = new Func([new ArrayTy(elTy), Int.value], Int.value);
  const optVal = uapp(v('Data.Array', 'indexImpl'), [
    v('Data.Maybe', 'Just'),
    v('Data.Maybe', 'Nothing'),
    loc('arr', 0),
    loc('i', 1),
  ]);
  const cond = new PrimOp(new Op2(OpBooleanAnd.value,
    isTag('Data.Maybe', 'Just', loc('m', 2)),
    new PrimOp(new Op2(guardOp, getField('Data.Maybe', 'Maybe', 'Just', 0, loc('m', 2)), guardLit))));
  const body = new Let(new Just('m'), 2, optVal,
    new Branch([new Pair(cond, hitVal)], missVal));
  return { name, ty: fnTy, expr: typed(fnTy, new Abs([p('arr', 0), p('i', 1)], body)) };
};

const optGuardInt = mkOptGuardFn('optGuardInt', Int.value, new OpIntOrd(OpEq.value), litI(125),
  new PrimOp(new Op2(new OpIntNum(OpAdd.value), loc('i', 1), litI(2))),
  new PrimOp(new Op2(new OpIntNum(OpAdd.value), loc('i', 1), litI(100))));

const optGuardNum = mkOptGuardFn('optGuardNum', NumTy.value, new OpNumberOrd(OpEq.value), litN(1.5),
  new PrimOp(new Op2(new OpIntNum(OpAdd.value), loc('i', 1), litI(3))),
  new PrimOp(new Op2(new OpIntNum(OpAdd.value), loc('i', 1), litI(200))));

const optGuardBool = mkOptGuardFn('optGuardBool', BoolTy.value, new OpBooleanOrd(OpEq.value), litB(true),
  new PrimOp(new Op2(new OpIntNum(OpAdd.value), loc('i', 1), litI(4))),
  new PrimOp(new Op2(new OpIntNum(OpAdd.value), loc('i', 1), litI(300))));

const optGuardStr = mkOptGuardFn('optGuardStr', StrTy.value, new OpStringOrd(OpEq.value), litS('ok'),
  new PrimOp(new Op2(new OpIntNum(OpAdd.value), loc('i', 1), litI(5))),
  new PrimOp(new Op2(new OpIntNum(OpAdd.value), loc('i', 1), litI(400))));

// 3. Arena ADT + StringInto interaction (RC-R2)
// buildTree :: Int -> Node; sig :: Node -> String; runArena :: Int -> String
const buildTreeTy = new Func([Int.value], nodeTy);
const buildTree = typed(buildTreeTy, new Abs([p('d', 0)],
  new Branch([
    new Pair(
      new PrimOp(new Op2(new OpIntOrd(OpLte.value), loc('d', 0), litI(0))),
      new CtorSaturated(q(M, 'Leaf'), null, 'Node', 'Leaf', [new Tuple('value0', litI(7)), new Tuple('value1', litS('z'))])),
  ],
  new CtorSaturated(q(M, 'Branch'), null, 'Node', 'Branch', [
    new Tuple('value0', loc('d', 0)),
    new Tuple('value1', app(v(M, 'buildTree'), [new PrimOp(new Op2(new OpIntNum(OpSubtract.value), loc('d', 0), litI(1)))])),
    new Tuple('value2', app(v(M, 'buildTree'), [new PrimOp(new Op2(new OpIntNum(OpSubtract.value), loc('d', 0), litI(1)))])),
  ]))));

const sigTy = new Func([nodeTy], StrTy.value);
const sig = typed(sigTy, new Abs([p('n', 0)],
  new Branch([
    new Pair(
      isTag(M, 'Leaf', loc('n', 0)),
      new PrimOp(new Op2(OpStringAppend.value,
        new PrimOp(new Op2(OpStringAppend.value, litS('L('), app(v('Data.Show', 'showIntImpl'), [getField(M, 'Node', 'Leaf', 0, loc('n', 0))]))),
        new PrimOp(new Op2(OpStringAppend.value, litS(','), new PrimOp(new Op2(OpStringAppend.value, getField(M, 'Node', 'Leaf', 1, loc('n', 0)), litS(')')))))))),
  ],
  new PrimOp(new Op2(OpStringAppend.value,
    litS('B('),
    new PrimOp(new Op2(OpStringAppend.value,
      app(v(M, 'sig'), [getField(M, 'Node', 'Branch', 1, loc('n', 0))]),
      new PrimOp(new Op2(OpStringAppend.value,
        litS('|'),
        new PrimOp(new Op2(OpStringAppend.value,
          app(v(M, 'sig'), [getField(M, 'Node', 'Branch', 2, loc('n', 0))]),
          litS(')'))))))))))));

const runArenaTy = new Func([Int.value], StrTy.value);
const runArena = typed(runArenaTy, new Abs([p('d', 0)],
  new PrimOp(new Op2(OpStringAppend.value, litS('['),
    new PrimOp(new Op2(OpStringAppend.value,
      app(v(M, 'sig'), [app(v(M, 'buildTree'), [loc('d', 0)])]),
      litS(']')))))));

// 4. StringInto LetRec binding used in Let RHS (value position) AND sink position (purs-symfony-yaml S1.4)
const mkRepeatLetRec = (bodyBuilder) => {
  const goTy = new Func([Int.value, StrTy.value], StrTy.value);
  const goExpr = typed(goTy, new Abs([p('k', 2), p('acc', 3)],
    new Branch([
      new Pair(new PrimOp(new Op2(new OpIntOrd(OpLte.value), loc('k', 2), litI(0))), loc('acc', 3)),
    ],
    app(loc('go', 1), [
      new PrimOp(new Op2(new OpIntNum(OpSubtract.value), loc('k', 2), litI(1))),
      new PrimOp(new Op2(OpStringAppend.value, loc('acc', 3), litS(' '))),
    ]))));
  return new LetRec(1, [new Tuple('go', goExpr)], bodyBuilder);
};

// 4a. Non-sink Let RHS use: must NOT delete `go`
const renderValUseTy = new Func([Int.value], StrTy.value);
const renderValUse = typed(renderValUseTy, new Abs([p('n', 0)],
  mkRepeatLetRec(
    new Let(new Just('pad'), 4, app(loc('go', 1), [loc('n', 0), litS('')]),
      new PrimOp(new Op2(OpStringAppend.value,
        new PrimOp(new Op2(OpStringAppend.value, litS('|'), loc('pad', 4))),
        new PrimOp(new Op2(OpStringAppend.value, litS('x|'), app(loc('go', 1), [litI(1), litS('')])))))))));

// 4b. Sink-only use: SHOULD still optimize into `go__into`
const renderSinkOnlyTy = new Func([Int.value], StrTy.value);
const renderSinkOnly = typed(renderSinkOnlyTy, new Abs([p('n', 0)],
  mkRepeatLetRec(
    new PrimOp(new Op2(OpStringAppend.value,
      litS('['),
      new PrimOp(new Op2(OpStringAppend.value, app(loc('go', 1), [loc('n', 0), litS('')]), litS(']'))))))));

// Caller putting both in string sink so StringInto generates __into companions
const callBothRendersTy = new Func([Int.value], StrTy.value);
const callBothRenders = typed(callBothRendersTy, new Abs([p('n', 0)],
  new PrimOp(new Op2(OpStringAppend.value,
    app(v(M, 'renderValUse'), [loc('n', 0)]),
    app(v(M, 'renderSinkOnly'), [loc('n', 0)])))));

// 5. Negative literal bitwise and unary ops (RC-R3: E0600)
const bitwiseNegTy = new Func([Int.value], Int.value);
const bitwiseNeg = typed(bitwiseNegTy, new Abs([p('s', 0)],
  new PrimOp(new Op2(OpIntBitZeroFillShiftRight.value, litI(-256), loc('s', 0)))));

const bitwiseEdgeTy = new Func([Int.value], Int.value);
const bitwiseEdge = typed(bitwiseEdgeTy, new Abs([p('k', 0)],
  new Branch([
    new Pair(new PrimOp(new Op2(new OpIntOrd(OpEq.value), loc('k', 0), litI(0))),
      new PrimOp(new Op2(OpIntBitZeroFillShiftRight.value, litI(-2147483648), litI(1)))),
    new Pair(new PrimOp(new Op2(new OpIntOrd(OpEq.value), loc('k', 0), litI(1))),
      new PrimOp(new Op2(OpIntBitZeroFillShiftRight.value, litI(-256), litI(-1)))),
    new Pair(new PrimOp(new Op2(new OpIntOrd(OpEq.value), loc('k', 0), litI(2))),
      new PrimOp(new Op2(OpIntBitShiftRight.value, litI(-256), litI(2)))),
    new Pair(new PrimOp(new Op2(new OpIntOrd(OpEq.value), loc('k', 0), litI(3))),
      new PrimOp(new Op2(OpIntBitShiftLeft.value, litI(-1), litI(3)))),
    new Pair(new PrimOp(new Op2(new OpIntOrd(OpEq.value), loc('k', 0), litI(4))),
      new PrimOp(new Op2(OpIntBitAnd.value, litI(-2147483648), litI(-1)))),
    new Pair(new PrimOp(new Op2(new OpIntOrd(OpEq.value), loc('k', 0), litI(5))),
      new PrimOp(new Op2(OpIntBitOr.value, litI(-256), litI(15)))),
  ], litI(0))));

const bitwiseUnaryTy = new Func([Int.value], Int.value);
const bitwiseUnary = typed(bitwiseUnaryTy, new Abs([p('k', 0)],
  new Branch([
    new Pair(new PrimOp(new Op2(new OpIntOrd(OpEq.value), loc('k', 0), litI(0))),
      new PrimOp(new Op1(OpIntBitNot.value, litI(-2147483648)))),
    new Pair(new PrimOp(new Op2(new OpIntOrd(OpEq.value), loc('k', 0), litI(1))),
      new PrimOp(new Op1(OpIntNegate.value, litI(-2147483648)))),
    new Pair(new PrimOp(new Op2(new OpIntOrd(OpEq.value), loc('k', 0), litI(2))),
      new PrimOp(new Op2(OpIntBitXor.value, litI(-256), litI(-1)))),
  ], litI(0))));

// 6. IEEE-754 Ord Number compare (saturated 5-arg, partial 3-arg, and Prelude dict)
const cmpNum5Ty = new Func([NumTy.value, NumTy.value], orderingTy);
const cmpNum5 = typed(cmpNum5Ty, new Abs([p('a', 0), p('b', 1)],
  app(v('Data.Ord', 'ordNumberImpl'), [
    v('Data.Ordering', 'LT'), v('Data.Ordering', 'EQ'), v('Data.Ordering', 'GT'),
    loc('a', 0), loc('b', 1),
  ])));

const cmpNum3Ty = new Func([NumTy.value, NumTy.value], orderingTy);
const cmpNum3 = typed(cmpNum3Ty, new Abs([p('a', 0), p('b', 1)],
  app(app(v('Data.Ord', 'ordNumberImpl'), [
    v('Data.Ordering', 'LT'), v('Data.Ordering', 'EQ'), v('Data.Ordering', 'GT'),
  ]), [loc('a', 0), loc('b', 1)])));

const cmpNumDictTy = new Func([NumTy.value, NumTy.value], orderingTy);
const cmpNumDict = typed(cmpNumDictTy, new Abs([p('a', 0), p('b', 1)],
  app(new Accessor(v('Data.Ord', 'ordNumber'), new GetProp('compare')), [loc('a', 0), loc('b', 1)])));

const arities = mapFromFoldable(ordString)(foldableArray)([
  new Tuple(`${M}_addSelfVal`, addSelfValTy),
  new Tuple(`${M}_addSelfNumVal`, addSelfNumValTy),
  new Tuple(`${M}_eqSelfNumVal`, eqSelfNumValTy),
  new Tuple(`${M}_andSelfBoolVal`, andSelfBoolValTy),
  new Tuple(`${M}_eqSelfCharVal`, eqSelfCharValTy),
  new Tuple(`${M}_appendSelfStrVal`, appendSelfStrValTy),
  new Tuple(`${M}_alignDownVal`, alignDownValTy),
  new Tuple(`${M}_optGuardInt`, optGuardInt.ty),
  new Tuple(`${M}_optGuardNum`, optGuardNum.ty),
  new Tuple(`${M}_optGuardBool`, optGuardBool.ty),
  new Tuple(`${M}_optGuardStr`, optGuardStr.ty),
  new Tuple(`${M}_Leaf`, new Func([Int.value, StrTy.value], nodeTy)),
  new Tuple(`${M}_Branch`, new Func([Int.value, nodeTy, nodeTy], nodeTy)),
  new Tuple(`${M}_buildTree`, buildTreeTy),
  new Tuple(`${M}_sig`, sigTy),
  new Tuple(`${M}_runArena`, runArenaTy),
  new Tuple(`${M}_renderValUse`, renderValUseTy),
  new Tuple(`${M}_renderSinkOnly`, renderSinkOnlyTy),
  new Tuple(`${M}_callBothRenders`, callBothRendersTy),
  new Tuple(`${M}_bitwiseNeg`, bitwiseNegTy),
  new Tuple(`${M}_bitwiseEdge`, bitwiseEdgeTy),
  new Tuple(`${M}_bitwiseUnary`, bitwiseUnaryTy),
  new Tuple(`${M}_cmpNum5`, cmpNum5Ty),
  new Tuple(`${M}_cmpNum3`, cmpNum3Ty),
  new Tuple(`${M}_cmpNumDict`, cmpNumDictTy),
  new Tuple('Data_Maybe_Just', new Func([Any.value], maybeTy(Any.value))),
  new Tuple('Data_Maybe_Nothing', maybeTy(Any.value)),
  new Tuple('Data_Array_indexImpl', new Func([Any.value, Any.value, new ArrayTy(Any.value), Int.value], Any.value)),
  new Tuple('Data_Show_showIntImpl', new Func([Int.value], StrTy.value)),
  new Tuple('Data_Ordering_LT', orderingTy),
  new Tuple('Data_Ordering_EQ', orderingTy),
  new Tuple('Data_Ordering_GT', orderingTy),
  new Tuple('Data_Ord_ordNumberImpl', new Func([orderingTy, orderingTy, orderingTy, NumTy.value, NumTy.value], orderingTy)),
]);

const valueEnumsSet = setSingleton(new Tuple('Data_Ordering', 'Ordering'));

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
})(valueEnumsSet)(arities)(emptyMap)({
  name: M,
  dataDecls: [{
    name: 'Node',
    vars: [],
    constructors: [
      { name: 'Leaf', fields: [Int.value, StrTy.value] },
      { name: 'Branch', fields: [Int.value, nodeTy, nodeTy] },
    ],
  }],
  classDecls: [],
})({
  name: M,
  foreign: emptySet,
  bindings: [
    {
      recursive: false,
      bindings: [
        new Tuple('addSelfVal', addSelfVal),
        new Tuple('addSelfNumVal', addSelfNumVal),
        new Tuple('eqSelfNumVal', eqSelfNumVal),
        new Tuple('andSelfBoolVal', andSelfBoolVal),
        new Tuple('eqSelfCharVal', eqSelfCharVal),
        new Tuple('appendSelfStrVal', appendSelfStrVal),
        new Tuple('alignDownVal', alignDownVal),
        new Tuple(optGuardInt.name, optGuardInt.expr),
        new Tuple(optGuardNum.name, optGuardNum.expr),
        new Tuple(optGuardBool.name, optGuardBool.expr),
        new Tuple(optGuardStr.name, optGuardStr.expr),
      ],
    },
    { recursive: true, bindings: [new Tuple('buildTree', buildTree)] },
    { recursive: true, bindings: [new Tuple('sig', sig)] },
    {
      recursive: false,
      bindings: [
        new Tuple('runArena', runArena),
        new Tuple('renderValUse', renderValUse),
        new Tuple('renderSinkOnly', renderSinkOnly),
        new Tuple('callBothRenders', callBothRenders),
        new Tuple('bitwiseNeg', bitwiseNeg),
        new Tuple('bitwiseEdge', bitwiseEdge),
        new Tuple('bitwiseUnary', bitwiseUnary),
        new Tuple('cmpNum5', cmpNum5),
        new Tuple('cmpNum3', cmpNum3),
        new Tuple('cmpNumDict', cmpNumDict),
      ],
    },
  ],
});

test('structural assertions for P0 ownership, arena/StringInto, LetRec sink check, bitwise parens, and NaN Ord', () => {
  // 1. x + x must borrow left (.unwrap_int()) and consume right (.into_int())
  const addFn = modCode.slice(modCode.indexOf(`pub fn ${M}_addSelfVal`), modCode.indexOf(`pub fn ${M}_addSelfNumVal`));
  assert.match(addFn, /\.unwrap_int\(\)/, 'left operand of x + x must borrow via unwrap_int()');
  assert.match(addFn, /\.into_int\(\)/, 'right operand of x + x may still consume via into_int()');

  // 2. Arena function for Node must NOT call sig__into on &'__a Node__Arena
  const arenaSigStart = modCode.indexOf(`fn ${M}_sig__arena_Node`);
  if (arenaSigStart >= 0) {
    const arenaSigEnd = modCode.indexOf('\n}\n', arenaSigStart);
    const arenaSig = modCode.slice(arenaSigStart, arenaSigEnd);
    assert.doesNotMatch(arenaSig, /sig__into/, 'arena-specialized formatter must not invoke heap-ADT __into companion');
  }

  // 3. Sink-only LetRec still optimizes to go__into; value-use LetRec preserves go binding
  const sinkFnStart = modCode.indexOf(`fn ${M}_renderSinkOnly__into`);
  if (sinkFnStart >= 0) {
    const sinkFnEnd = modCode.indexOf('\n}\n', sinkFnStart);
    assert.match(modCode.slice(sinkFnStart, sinkFnEnd), /purs_local_1_rec_0__into/, 'sink-only LetRec should still lower to __into');
  }

  // 4. Bitwise zshr of negative literal parenthesizes before cast
  const bitFn = modCode.slice(modCode.indexOf(`pub fn ${M}_bitwiseNeg`), modCode.indexOf(`pub fn ${M}_bitwiseEdge`));
  assert.doesNotMatch(bitFn, /-256 as u32/, 'negative literal must be parenthesized before u32 cast');

  // 5. Ord Number compare must test == before GT so NaN yields GT
  const cmp5Fn = modCode.slice(modCode.indexOf(`pub fn ${M}_cmpNum5`), modCode.indexOf(`pub fn ${M}_cmpNum3`));
  assert.match(cmp5Fn, /== __pb/, 'saturated ordNumberImpl must check equality before returning GT so NaN -> GT');
});

const root = fileURLToPath(new URL('../../', import.meta.url));
const runtime = join(root, 'runtime/perceus_ptr/src/lib.rs');

function buildAndRun(threaded) {
  const preludeRaw = codegenPreludeWithRenamesAndLayouts(emptyMap)(emptyMap)([]);
  const prelude = threaded ? threadedPrelude(preludeRaw) : preludeRaw;
  const body = threaded ? threadedRust(modCode) : modCode;
  const rc = threaded ? 'std::sync::Arc' : 'std::rc::Rc';

  const src = `${prelude}
extern crate self as purust_core;
#[path = ${JSON.stringify(runtime)}] mod perceus_ptr;

#[allow(non_snake_case)]
mod Purs_Data_Maybe {
    #[derive(Clone)]
    pub enum Maybe {
        Nothing,
        Just(crate::UnknownType),
    }
    impl Maybe {
        pub fn __purust_ctor_Nothing() -> ${rc}<Self> { ${rc}::new(Maybe::Nothing) }
    }
    pub fn Data_Maybe_Nothing() -> ${rc}<Maybe> { Maybe::__purust_ctor_Nothing() }
    pub fn Data_Maybe_Just(v: crate::UnknownType) -> ${rc}<Maybe> { ${rc}::new(Maybe::Just(v)) }
}
#[allow(non_snake_case)]
mod Purs_Data_Ordering {
    #[derive(Clone, Copy, PartialEq, Eq, Debug)]
    pub enum Ordering { LT, EQ, GT }
    impl Ordering {
        pub fn __purust_box(self) -> purust_core::Value { purust_core::Value::Class(${rc}::new(self)) }
        pub fn __purust_unbox(v: purust_core::Value) -> Self { *v.unwrap_class::<Self>() }
    }
    pub fn Data_Ordering_LT() -> Ordering { Ordering::LT }
    pub fn Data_Ordering_EQ() -> Ordering { Ordering::EQ }
    pub fn Data_Ordering_GT() -> Ordering { Ordering::GT }
}
#[allow(non_snake_case)]
mod Purs_Data_Show {
    pub fn Data_Show_showIntImpl(n: i64) -> purust_core::PursString {
        purust_core::PursString::from_std_string(n.to_string())
    }
}
use Purs_Data_Maybe::*;
use Purs_Data_Ordering::*;
use Purs_Data_Show::*;

${body}

fn main() {
    // 1. Multi-use Value::into_* across Int, Number, Boolean, Char, String
    assert_eq!(${M}_addSelfVal(mk_int(1073741824)), -2147483648);
    assert_eq!(${M}_addSelfVal(mk_int(21)), 42);
    assert_eq!(${M}_addSelfNumVal(mk_number(1.25)), 2.5);
    assert!(${M}_addSelfNumVal(mk_number(f64::NAN)).is_nan());
    let neg_zero = ${M}_addSelfNumVal(mk_number(-0.0));
    assert!(neg_zero == 0.0 && neg_zero.is_sign_negative());
    assert!(${M}_eqSelfNumVal(mk_number(3.5)));
    assert!(!${M}_eqSelfNumVal(mk_number(f64::NAN)));
    assert!(${M}_andSelfBoolVal(mk_bool(true)));
    assert!(!${M}_andSelfBoolVal(mk_bool(false)));
    assert!(${M}_eqSelfCharVal(mk_char('λ')));
    assert_eq!(${M}_appendSelfStrVal(Value::SharedString(PursString::from_static("ab"))), "abab");
    assert_eq!(${M}_alignDownVal(mk_int(13)), 8);

    // 2. Fused array_get_opt literal guard across Int, Number, Boolean, String
    let i_arr = mk_array(vec![mk_int(10), mk_int(125), mk_int(30)]);
    assert_eq!(${M}_optGuardInt(i_arr.clone(), 1), 3);
    assert_eq!(${M}_optGuardInt(i_arr.clone(), 0), 100);
    assert_eq!(${M}_optGuardInt(i_arr, 9), 109);

    let n_arr = mk_array(vec![mk_number(f64::NAN), mk_number(1.5), mk_number(-0.0)]);
    assert_eq!(${M}_optGuardNum(n_arr.clone(), 1), 4);
    assert_eq!(${M}_optGuardNum(n_arr.clone(), 0), 200);
    assert_eq!(${M}_optGuardNum(n_arr, 2), 202);

    let b_arr = mk_array(vec![mk_bool(false), mk_bool(true)]);
    assert_eq!(${M}_optGuardBool(b_arr.clone(), 1), 5);
    assert_eq!(${M}_optGuardBool(b_arr, 0), 300);

    let s_arr = mk_array(vec![Value::SharedString(PursString::from_static("no")), Value::SharedString(PursString::from_static("ok"))]);
    assert_eq!(${M}_optGuardStr(s_arr.clone(), 1), 6);
    assert_eq!(${M}_optGuardStr(s_arr, 0), 400);

    // 3. Arena ADT + StringInto
    assert_eq!(${M}_runArena(0), "[L(7,z)]");
    assert_eq!(${M}_runArena(2), "[B(B(L(7,z)|L(7,z))|B(L(7,z)|L(7,z)))]");

    // 4. StringInto LetRec value-use and sink-only use
    assert_eq!(${M}_callBothRenders(3), "|   x| [   ]");

    // 5. Negative literal bitwise and unary ops
    assert_eq!(${M}_bitwiseNeg(3), 536870880);
    assert_eq!(${M}_bitwiseEdge(0), 1073741824);
    assert_eq!(${M}_bitwiseEdge(1), 1);
    assert_eq!(${M}_bitwiseEdge(2), -64);
    assert_eq!(${M}_bitwiseEdge(3), -8);
    assert_eq!(${M}_bitwiseEdge(4), -2147483648);
    assert_eq!(${M}_bitwiseEdge(5), -241);
    assert_eq!(${M}_bitwiseUnary(0), 2147483647);
    assert_eq!(${M}_bitwiseUnary(1), -2147483648);
    assert_eq!(${M}_bitwiseUnary(2), 255);

    // 6. Ord Number IEEE-754 edge cases
    assert_eq!(${M}_cmpNum5(1.0, f64::NAN), Ordering::GT);
    assert_eq!(${M}_cmpNum5(f64::NAN, 1.0), Ordering::GT);
    assert_eq!(${M}_cmpNum5(f64::NAN, f64::NAN), Ordering::GT);
    assert_eq!(${M}_cmpNum5(-0.0, 0.0), Ordering::EQ);
    assert_eq!(${M}_cmpNum5(f64::NEG_INFINITY, f64::INFINITY), Ordering::LT);

    assert_eq!(${M}_cmpNum3(1.0, f64::NAN), Ordering::GT);
    assert_eq!(${M}_cmpNum3(f64::NAN, 1.0), Ordering::GT);
    assert_eq!(${M}_cmpNum3(-0.0, 0.0), Ordering::EQ);

    assert_eq!(${M}_cmpNumDict(1.0, f64::NAN), Ordering::GT);
    assert_eq!(${M}_cmpNumDict(f64::NAN, 1.0), Ordering::GT);
    assert_eq!(${M}_cmpNumDict(-0.0, 0.0), Ordering::EQ);
}
`;
  const dir = mkdtempSync(join(tmpdir(), `purust-p0-reg-${threaded ? 'arc' : 'rc'}-`));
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

test('P0 ownership, arena/StringInto, LetRec, bitwise, and OrdNumber regressions pass in Rc mode', () => {
  buildAndRun(false);
});

test('P0 ownership, arena/StringInto, LetRec, bitwise, and OrdNumber regressions pass in Arc (--threaded) mode', () => {
  buildAndRun(true);
});
