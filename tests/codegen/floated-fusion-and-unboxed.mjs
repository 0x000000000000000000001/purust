// Multi-type regression tests (Rc + Arc) for floated worker fusion, inlined Foreign.Object ST fusion,
// unboxed Option<&str> indexing on InlineStrArray, and EffectBind unboxed Maybe forwarding.
import assert from 'node:assert/strict';
import test from 'node:test';
import { mkdtempSync, readFileSync, writeFileSync, rmSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { spawnSync } from 'node:child_process';
import { fileURLToPath } from 'node:url';
import { codegenModuleWithLayouts, codegenPreludeWithRenamesAndLayouts } from '../../output/Purust.CodeGen/index.js';
import { valueEnumsForModule } from '../../output/Purust.DataLayout/index.js';
import { empty as emptyMap, fromFoldable as mapFromFoldable } from '../../output/Data.Map/index.js';
import { empty as emptySet, fromFoldable as setFromFoldable } from '../../output/Data.Set/index.js';
import { foldableArray } from '../../output/Data.Foldable/index.js';
import { ordString } from '../../output/Data.Ord/index.js';
import { Just, Nothing } from '../../output/Data.Maybe/index.js';
import { Tuple } from '../../output/Data.Tuple/index.js';
import {
  ADT, Any, Array as ArrTy, Boolean as Bool, Func, Int, LitArray, LitInt, LitNumber,
  LitString, Number as Num, Qualified, Record, Row, String as Str, SumType, Unit,
} from '../../output/PureScript.Backend.Optimizer.CoreFn/index.js';
import {
  Abs, Accessor, App, Branch, CtorSaturated, EffectBind, EffectDefer, EffectPure, Fail,
  GetCtorField, GetProp, Let, LetRec, Lit, Local, Op1, Op2, OpAdd, OpEq, OpGt, OpIntBitAnd, OpIntNum,
  OpIntOrd, OpIsTag, OpLt, OpSubtract, Pair, PrimOp, Typed, UncurriedApp, UncurriedEffectApp, Var,
} from '../../output/PureScript.Backend.Optimizer.Syntax/index.js';
import { threadedPrelude, threadedRust } from '../../src/Purust/Threading.js';

const M = 'FloatedFusionAndUnboxed';
const iTy = Int.value;
const nTy = Num.value;
const bTy = Bool.value;
const sTy = Str.value;
const uTy = Unit.value;
const anyTy = Any.value;

const listTy = new ADT('List', [M, 'List'], [anyTy]);
const nodeTy = new ADT('Node', [M, 'Node'], []);
const recKVTy = new Record(new Row([new Tuple('k', iTy), new Tuple('v', nTy)], Nothing.value));
const arrNodeTy = new ArrTy(nodeTy);
const maybeNodeTy = new ADT('Maybe', ['Data', 'Maybe', 'Maybe'], [nodeTy]);
const maybeTy = new ADT('Maybe', ['Data', 'Maybe', 'Maybe'], [anyTy]);
const maybeIntTy = new ADT('Maybe', ['Data', 'Maybe', 'Maybe'], [iTy]);
const maybeNumTy = new ADT('Maybe', ['Data', 'Maybe', 'Maybe'], [nTy]);
const maybeStrTy = new ADT('Maybe', ['Data', 'Maybe', 'Maybe'], [sTy]);
const tupleStrAnyTy = new ADT('Tuple', ['Data', 'Tuple', 'Tuple'], [sTy, anyTy]);
const arrTupleTy = new ArrTy(tupleStrAnyTy);
const arrStrTy = new ArrTy(sTy);
const arrIntTy = new ArrTy(iTy);
const arrNumTy = new ArrTy(nTy);
const arrAnyTy = new ArrTy(anyTy);
const stArrIntTy = new ADT('STArray', ['Data', 'Array', 'ST', 'STArray'], [anyTy, iTy]);
const stArrNumTy = new ADT('STArray', ['Data', 'Array', 'ST', 'STArray'], [anyTy, nTy]);
const stArrAnyTy = new ADT('STArray', ['Data', 'Array', 'ST', 'STArray'], [anyTy, anyTy]);

const q = (name, mod = M) => new Qualified(mod === null ? Nothing.value : new Just(mod), name);
const typed = (t, e) => new Typed(t, e);
const p = (name, lvl) => new Tuple(new Just(name), lvl);
const loc = (t, name, lvl) => typed(t, new Local(new Just(name), lvl));
const litI = n => typed(iTy, new Lit(new LitInt(n)));
const litS = s => typed(sTy, new Lit(new LitString(s)));
const litN = n => typed(nTy, new Lit(new LitNumber(n)));
const binI = (op, a, b) => typed(iTy, new PrimOp(new Op2(new OpIntNum(op), a, b)));
const ordI = (op, a, b) => typed(bTy, new PrimOp(new Op2(new OpIntOrd(op), a, b)));
const bitAnd = (a, b) => typed(iTy, new PrimOp(new Op2(OpIntBitAnd.value, a, b)));
const isTag = (ctor, a, mod = M) => typed(bTy, new PrimOp(new Op1(new OpIsTag(q(ctor, mod)), a)));
const getCtorField = (fTy, base, tyName, ctor, field, idx, mod = M) =>
  typed(fTy, new Accessor(base, new GetCtorField(q(ctor, mod), SumType.value, tyName, ctor, field, idx)));
const unitVal = typed(uTy, new Var(q('unit', 'Data.Unit')));

// 1. Floated LetRec ListFusion (PBO-floated range & filterEvens sharing bound level 2)
const listFoldlTy = new Func([new Func([anyTy, anyTy], anyTy), anyTy, listTy], anyTy);
const listFoldl = typed(listFoldlTy, new Abs([p('f', 0), p('acc', 1), p('xs', 2)],
  typed(anyTy, new Branch([
    new Pair(isTag('Nil', loc(listTy, 'xs', 2)), loc(anyTy, 'acc', 1)),
    new Pair(isTag('Cons', loc(listTy, 'xs', 2)),
      typed(anyTy, new App(new Var(q('foldl', M)), [
        loc(new Func([anyTy, anyTy], anyTy), 'f', 0),
        typed(anyTy, new App(loc(new Func([anyTy, anyTy], anyTy), 'f', 0), [
          loc(anyTy, 'acc', 1),
          getCtorField(anyTy, loc(listTy, 'xs', 2), 'List', 'Cons', 'value0', 0),
        ])),
        getCtorField(listTy, loc(listTy, 'xs', 2), 'List', 'Cons', 'value1', 1),
      ]))),
  ], new Fail('match')))));

// Producer worker uses bound level 2 (`curr`), while filter worker is bound AT level 2 (`goFilter`).
// Verifies binder-aware `hasFreeLevel` does not drop the producer when entering `LetRec 2`.
const floatedListSumTy = new Func([iTy], iTy);
const floatedListSum = typed(floatedListSumTy, new Abs([p('n', 0)],
  typed(iTy, new LetRec(1, [
    new Tuple('goRange', typed(new Func([iTy, listTy], listTy), new Abs([p('curr', 2), p('acc', 3)],
      typed(listTy, new Branch([
        new Pair(ordI(OpLt.value, loc(iTy, 'curr', 2), litI(1)), loc(listTy, 'acc', 3)),
      ], typed(listTy, new App(loc(new Func([iTy, listTy], listTy), 'goRange', 1), [
        binI(OpSubtract.value, loc(iTy, 'curr', 2), litI(1)),
        typed(listTy, new CtorSaturated(q('Cons', M), SumType.value, 'List', 'Cons', [
          new Tuple('value0', loc(iTy, 'curr', 2)),
          new Tuple('value1', loc(listTy, 'acc', 3)),
        ])),
      ]))))))),
  ], typed(iTy, new LetRec(2, [
    new Tuple('goFilter', typed(new Func([listTy, listTy], listTy), new Abs([p('xs', 3), p('acc', 4)],
      typed(listTy, new Branch([
        new Pair(isTag('Nil', loc(listTy, 'xs', 3)), loc(listTy, 'acc', 4)),
        new Pair(isTag('Cons', loc(listTy, 'xs', 3)),
          typed(listTy, new Branch([
            new Pair(ordI(OpEq.value, bitAnd(getCtorField(iTy, loc(listTy, 'xs', 3), 'List', 'Cons', 'value0', 0), litI(1)), litI(0)),
              typed(listTy, new App(loc(new Func([listTy, listTy], listTy), 'goFilter', 2), [
                getCtorField(listTy, loc(listTy, 'xs', 3), 'List', 'Cons', 'value1', 1),
                typed(listTy, new CtorSaturated(q('Cons', M), SumType.value, 'List', 'Cons', [
                  new Tuple('value0', getCtorField(iTy, loc(listTy, 'xs', 3), 'List', 'Cons', 'value0', 0)),
                  new Tuple('value1', loc(listTy, 'acc', 4)),
                ])),
              ]))),
          ], typed(listTy, new App(loc(new Func([listTy, listTy], listTy), 'goFilter', 2), [
            getCtorField(listTy, loc(listTy, 'xs', 3), 'List', 'Cons', 'value1', 1),
            loc(listTy, 'acc', 4),
          ]))))),
      ], new Fail('match')))))),
  ], typed(iTy, new App(new Var(q('foldl', M)), [
    typed(new Func([iTy, iTy], iTy), new Var(q('intAdd', 'Data.Semiring'))),
    litI(0),
    typed(listTy, new App(loc(new Func([listTy, listTy], listTy), 'goFilter', 2), [
      typed(listTy, new App(loc(new Func([iTy, listTy], listTy), 'goRange', 1), [
        loc(iTy, 'n', 0),
        typed(listTy, new CtorSaturated(q('Nil', M), SumType.value, 'List', 'Nil', [])),
      ])),
      typed(listTy, new CtorSaturated(q('Nil', M), SumType.value, 'List', 'Nil', [])),
    ])),
  ]))))))));

// 2. PBO-inlined Foreign.Object.runST (OST.new + ST.foreach over Data.Array.fromFoldable foldableArray + Let-wrapped OST.poke)
const mkRunStObj = (pairsLocal) =>
  typed(anyTy, new App(new Var(q('runST', 'Foreign.Object')), [
    typed(anyTy, new EffectDefer(
      typed(anyTy, new EffectBind(new Just('s'), 2,
        new Var(q('new', 'Foreign.Object.ST')),
        typed(anyTy, new EffectBind(Nothing.value, 3,
          typed(anyTy, new UncurriedApp(new Var(q('foreach', 'Control.Monad.ST.Internal')), [
            typed(arrTupleTy, new App(new Var(q('fromFoldable', 'Data.Array')), [
              new Var(q('foldableArray', 'Data.Foldable')),
              pairsLocal,
            ])),
            typed(new Func([tupleStrAnyTy], anyTy), new Abs([p('el', 4)],
              typed(anyTy, new EffectDefer(
                typed(anyTy, new Let(new Just('pokeAct'), 5,
                  typed(anyTy, new UncurriedApp(new Var(q('poke', 'Foreign.Object.ST')), [
                    getCtorField(sTy, loc(tupleStrAnyTy, 'el', 4), 'Tuple', 'Tuple', 'value0', 0, 'Data.Tuple'),
                    getCtorField(anyTy, loc(tupleStrAnyTy, 'el', 4), 'Tuple', 'Tuple', 'value1', 1, 'Data.Tuple'),
                    loc(anyTy, 's', 2),
                  ])),
                  typed(anyTy, new EffectBind(Nothing.value, 6,
                    loc(anyTy, 'pokeAct', 5),
                    typed(anyTy, new EffectPure(unitVal)))))))))),
          ])),
          typed(anyTy, new EffectPure(loc(anyTy, 's', 2))))))),
    )),
  ]));

const foreignObjFromSTSumTy = new Func([arrTupleTy], iTy);
const foreignObjFromSTSum = typed(foreignObjFromSTSumTy, new Abs([p('pairs', 0)],
  typed(iTy, new Let(new Just('obj'), 1,
    mkRunStObj(loc(arrTupleTy, 'pairs', 0)),
    typed(iTy, new App(new Var(q('fold', 'Foreign.Object')), [
      typed(new Func([iTy, sTy, iTy], iTy), new Abs([p('acc', 7), p('k', 8), p('v', 9)],
        binI(OpAdd.value, binI(OpAdd.value, loc(iTy, 'acc', 7), loc(iTy, 'v', 9)),
          typed(iTy, new App(new Var(q('length', 'Data.String.CodeUnits')), [loc(sTy, 'k', 8)]))))),
      litI(0),
      loc(anyTy, 'obj', 1),
    ]))))));

const foreignObjBuildTy = new Func([arrTupleTy], anyTy);
const foreignObjBuild = typed(foreignObjBuildTy, new Abs([p('pairs', 0)],
  mkRunStObj(loc(arrTupleTy, 'pairs', 0))));

// 3. UnboxedStrArray -> floated Array.index (UnboxedMaybeStrRef) -> fromMaybe "0" -> borrowed-string callee
const buildStrArrayTy = new Func([sTy, sTy, sTy], arrStrTy);
const buildStrArray = typed(buildStrArrayTy, new Abs([p('a', 0), p('b', 1), p('c', 2)],
  typed(arrStrTy, new LetRec(10, [
    new Tuple('go', typed(new Func([iTy, arrStrTy], arrStrTy), new Abs([p('i', 11), p('acc', 12)],
      typed(arrStrTy, new Branch([
        new Pair(ordI(OpGt.value, loc(iTy, 'i', 11), litI(2)), loc(arrStrTy, 'acc', 12)),
      ], typed(arrStrTy, new App(loc(new Func([iTy, arrStrTy], arrStrTy), 'go', 10), [
        binI(OpAdd.value, loc(iTy, 'i', 11), litI(1)),
        typed(arrStrTy, new App(new Var(q('snoc', 'Data.Array')), [
          loc(arrStrTy, 'acc', 12),
          typed(sTy, new Branch([
            new Pair(ordI(OpEq.value, loc(iTy, 'i', 11), litI(0)), loc(sTy, 'a', 0)),
            new Pair(ordI(OpEq.value, loc(iTy, 'i', 11), litI(1)), loc(sTy, 'b', 1)),
          ], loc(sTy, 'c', 2))),
        ])),
      ]))))))),
  ], typed(arrStrTy, new App(loc(new Func([iTy, arrStrTy], arrStrTy), 'go', 10), [
    litI(0),
    typed(arrStrTy, new Lit(new LitArray([]))),
  ]))))));

const strScoreTy = new Func([sTy], iTy);
const strScore = typed(strScoreTy, new Abs([p('s', 0)],
  typed(iTy, new App(new Var(q('length', 'Data.String.CodeUnits')), [loc(sTy, 's', 0)]))));

const splitStrFieldOrDefaultTy = new Func([sTy, sTy, sTy, iTy], iTy);
const splitStrFieldOrDefault = typed(splitStrFieldOrDefaultTy, new Abs([p('a', 0), p('b', 1), p('c', 2), p('idx', 3)],
  typed(iTy, new Let(new Just('fields'), 4,
    typed(arrStrTy, new App(new Var(q('buildStrArray', M)), [loc(sTy, 'a', 0), loc(sTy, 'b', 1), loc(sTy, 'c', 2)])),
    typed(iTy, new Let(new Just('mField'), 5,
      typed(maybeStrTy, new UncurriedApp(new Var(q('indexImpl', 'Data.Array')), [
        new Var(q('Just', 'Data.Maybe')),
        new Var(q('Nothing', 'Data.Maybe')),
        loc(arrStrTy, 'fields', 4),
        loc(iTy, 'idx', 3),
      ])),
      typed(iTy, new App(new Var(q('strScore', M)), [
        typed(sTy, new Branch([
          new Pair(isTag('Just', loc(maybeStrTy, 'mField', 5), 'Data.Maybe'),
            getCtorField(sTy, loc(maybeStrTy, 'mField', 5), 'Maybe', 'Just', 'value0', 0, 'Data.Maybe')),
        ], litS('0'))),
      ]))))))));

// 4. Forwarded UnboxedMaybe in EffectBind (ST.run + unsafeThaw + peek 0 -> EffectPure top -> EffectBind -> tag/field)
//    Tested across Int, Number (NaN/-0.0/Inf), and Record/Any payloads.
const mkPeekForwardRun = (arrTy, elemTy, stArrTy, mbElemTy, fallbackExpr) => {
  const peekCall = typed(anyTy, new UncurriedEffectApp(new Var(q('peekImpl', 'Data.Array.ST')), [
    new Var(q('Just', 'Data.Maybe')),
    new Var(q('Nothing', 'Data.Maybe')),
    litI(0),
    loc(stArrTy, 'h', 1),
  ]));
  const innerHelper = typed(anyTy, new EffectDefer(
    typed(anyTy, new EffectBind(new Just('p'), 3, peekCall,
      typed(anyTy, new EffectBind(Nothing.value, 4,
        typed(anyTy, new EffectPure(unitVal)),
        typed(anyTy, new EffectPure(loc(mbElemTy, 'p', 3)))))))));
  const resBranch = typed(elemTy, new Branch([
    new Pair(isTag('Just', loc(mbElemTy, 'top', 2), 'Data.Maybe'),
      getCtorField(elemTy, loc(mbElemTy, 'top', 2), 'Maybe', 'Just', 'value0', 0, 'Data.Maybe')),
  ], fallbackExpr));
  const stBody = typed(anyTy, new EffectDefer(
    typed(anyTy, new EffectBind(new Just('h'), 1,
      typed(stArrTy, new App(new Var(q('unsafeThaw', 'Data.Array.ST')), [loc(arrTy, 'arr', 0)])),
      typed(anyTy, new EffectBind(new Just('top'), 2, innerHelper,
        typed(anyTy, new EffectPure(resBranch))))))));
  return typed(new Func([arrTy], elemTy), new Abs([p('arr', 0)],
    typed(elemTy, new App(new Var(q('run', 'Control.Monad.ST.Internal')), [stBody]))));
};

const peekForwardIntTy = new Func([arrIntTy], iTy);
const peekForwardInt = mkPeekForwardRun(arrIntTy, iTy, stArrIntTy, maybeIntTy, litI(-999));

const peekForwardNumTy = new Func([arrNumTy], nTy);
const peekForwardNum = mkPeekForwardRun(arrNumTy, nTy, stArrNumTy, maybeNumTy, litN(-1.5));

const peekForwardAnyTy = new Func([arrAnyTy], maybeTy);
const peekForwardAny = (() => {
  const peekCall = typed(anyTy, new UncurriedEffectApp(new Var(q('peekImpl', 'Data.Array.ST')), [
    new Var(q('Just', 'Data.Maybe')),
    new Var(q('Nothing', 'Data.Maybe')),
    litI(0),
    loc(stArrAnyTy, 'h', 1),
  ]));
  const innerHelper = typed(anyTy, new EffectDefer(
    typed(anyTy, new EffectBind(new Just('p'), 3, peekCall,
      typed(anyTy, new EffectPure(loc(maybeTy, 'p', 3)))))));
  const resBranch = typed(maybeTy, new Branch([
    new Pair(isTag('Just', loc(maybeTy, 'top', 2), 'Data.Maybe'),
      typed(maybeTy, new CtorSaturated(q('Just', 'Data.Maybe'), SumType.value, 'Maybe', 'Just', [
        new Tuple('value0', getCtorField(anyTy, loc(maybeTy, 'top', 2), 'Maybe', 'Just', 'value0', 0, 'Data.Maybe')),
      ]))),
  ], typed(maybeTy, new CtorSaturated(q('Nothing', 'Data.Maybe'), SumType.value, 'Maybe', 'Nothing', []))));
  const stBody = typed(anyTy, new EffectDefer(
    typed(anyTy, new EffectBind(new Just('h'), 1,
      typed(stArrAnyTy, new App(new Var(q('unsafeThaw', 'Data.Array.ST')), [loc(arrAnyTy, 'arr', 0)])),
      typed(anyTy, new EffectBind(new Just('top'), 2, innerHelper,
        typed(anyTy, new EffectPure(resBranch))))))));
  return typed(peekForwardAnyTy, new Abs([p('arr', 0)],
    typed(maybeTy, new App(new Var(q('run', 'Control.Monad.ST.Internal')), [stBody]))));
})();

// 5. UnboxedMaybeRef borrowing an ADT payload (`&crate::Node` via `borrowedAdtVars`,
//    never `&crate::UnknownType` in `borrowedRefValVars`).
//    Using two adjacent index calls keeps both `Maybe Node` locals in `UnboxedMaybeRef`
//    (the exact shape produced by pairwise array comparisons / zips over ADTs).
const sumIndexedNodesTy = new Func([arrNodeTy, arrNodeTy, iTy], iTy);
const sumIndexedNodes = (() => {
  const goTy = new Func([iTy, iTy], iTy);
  const idxCallA = typed(maybeNodeTy, new UncurriedApp(new Var(q('indexImpl', 'Data.Array')), [
    new Var(q('Just', 'Data.Maybe')),
    new Var(q('Nothing', 'Data.Maybe')),
    loc(arrNodeTy, 'arrA', 0),
    loc(iTy, 'i', 4),
  ]));
  const idxCallB = typed(maybeNodeTy, new UncurriedApp(new Var(q('indexImpl', 'Data.Array')), [
    new Var(q('Just', 'Data.Maybe')),
    new Var(q('Nothing', 'Data.Maybe')),
    loc(arrNodeTy, 'arrB', 1),
    loc(iTy, 'i', 4),
  ]));
  const scoreOf = (nodeLoc, innerLvl) => {
    const innerScore = typed(iTy, new Branch([
      new Pair(isTag('LeafInt', loc(nodeTy, 'inner', innerLvl)),
        binI(OpAdd.value,
          getCtorField(iTy, loc(nodeTy, 'inner', innerLvl), 'Node', 'LeafInt', 'value0', 0),
          getCtorField(iTy, nodeLoc, 'Node', 'Branch', 'value1', 1))),
    ], getCtorField(iTy, nodeLoc, 'Node', 'Branch', 'value1', 1)));
    return typed(iTy, new Branch([
      new Pair(isTag('LeafInt', nodeLoc),
        getCtorField(iTy, nodeLoc, 'Node', 'LeafInt', 'value0', 0)),
      new Pair(isTag('LeafStr', nodeLoc),
        typed(iTy, new App(new Var(q('length', 'Data.String.CodeUnits')), [
          getCtorField(sTy, nodeLoc, 'Node', 'LeafStr', 'value0', 0),
        ]))),
      new Pair(isTag('LeafRec', nodeLoc),
        typed(iTy, new Accessor(
          getCtorField(recKVTy, nodeLoc, 'Node', 'LeafRec', 'value0', 0),
          new GetProp('k')))),
      new Pair(isTag('Branch', nodeLoc),
        typed(iTy, new Let(new Just('inner'), innerLvl,
          getCtorField(nodeTy, nodeLoc, 'Node', 'Branch', 'value0', 0),
          innerScore))),
    ], litI(0)));
  };
  const stepCall = typed(iTy, new App(loc(goTy, 'go', 3), [
    binI(OpAdd.value, loc(iTy, 'i', 4), litI(1)),
    binI(OpAdd.value, loc(iTy, 'acc', 5),
      binI(OpAdd.value, scoreOf(loc(nodeTy, 'nodeA', 8), 10), scoreOf(loc(nodeTy, 'nodeB', 9), 11))),
  ]));
  const mbBBranch = typed(iTy, new Branch([
    new Pair(isTag('Just', loc(maybeNodeTy, 'mbB', 7), 'Data.Maybe'),
      typed(iTy, new Let(new Just('nodeA'), 8,
        getCtorField(nodeTy, loc(maybeNodeTy, 'mbA', 6), 'Maybe', 'Just', 'value0', 0, 'Data.Maybe'),
        typed(iTy, new Let(new Just('nodeB'), 9,
          getCtorField(nodeTy, loc(maybeNodeTy, 'mbB', 7), 'Maybe', 'Just', 'value0', 0, 'Data.Maybe'),
          stepCall))))),
  ], loc(iTy, 'acc', 5)));
  const mbABranch = typed(iTy, new Branch([
    new Pair(isTag('Just', loc(maybeNodeTy, 'mbA', 6), 'Data.Maybe'), mbBBranch),
  ], loc(iTy, 'acc', 5)));
  const goBody = typed(iTy, new Branch([
    new Pair(ordI(OpLt.value, loc(iTy, 'i', 4), loc(iTy, 'n', 2)),
      typed(iTy, new Let(new Just('mbA'), 6, idxCallA,
        typed(iTy, new Let(new Just('mbB'), 7, idxCallB, mbABranch))))),
  ], loc(iTy, 'acc', 5)));
  const goFn = typed(goTy, new Abs([p('i', 4), p('acc', 5)], goBody));
  return typed(sumIndexedNodesTy, new Abs([p('arrA', 0), p('arrB', 1), p('n', 2)],
    typed(iTy, new LetRec(3, [new Tuple('go', goFn)],
      typed(iTy, new App(loc(goTy, 'go', 3), [litI(0), litI(0)]))))));
})();

const core = {
  name: M,
  classDecls: [],
  dataDecls: [
    {
      name: 'List',
      vars: ['a'],
      constructors: [
        { name: 'Nil', fields: [] },
        { name: 'Cons', fields: [anyTy, listTy] },
      ],
    },
    {
      name: 'Node',
      vars: [],
      constructors: [
        { name: 'LeafInt', fields: [iTy] },
        { name: 'LeafStr', fields: [sTy] },
        { name: 'LeafRec', fields: [recKVTy] },
        { name: 'Branch', fields: [nodeTy, iTy] },
      ],
    },
  ],
};
const valueEnums = valueEnumsForModule(core);
const arities = mapFromFoldable(ordString)(foldableArray)([
  new Tuple(`${M}_Nil`, listTy),
  new Tuple(`${M}_Cons`, new Func([anyTy, listTy], listTy)),
  new Tuple(`${M}_LeafInt`, new Func([iTy], nodeTy)),
  new Tuple(`${M}_LeafStr`, new Func([sTy], nodeTy)),
  new Tuple(`${M}_LeafRec`, new Func([recKVTy], nodeTy)),
  new Tuple(`${M}_Branch`, new Func([nodeTy, iTy], nodeTy)),
  new Tuple(`${M}_sumIndexedNodes`, sumIndexedNodesTy),
  new Tuple(`${M}_foldl`, listFoldlTy),
  new Tuple(`${M}_floatedListSum`, floatedListSumTy),
  new Tuple(`${M}_foreignObjFromSTSum`, foreignObjFromSTSumTy),
  new Tuple(`${M}_foreignObjBuild`, foreignObjBuildTy),
  new Tuple(`${M}_buildStrArray`, buildStrArrayTy),
  new Tuple(`${M}_strScore`, strScoreTy),
  new Tuple(`${M}_splitStrFieldOrDefault`, splitStrFieldOrDefaultTy),
  new Tuple(`${M}_peekForwardInt`, peekForwardIntTy),
  new Tuple(`${M}_peekForwardNum`, peekForwardNumTy),
  new Tuple(`${M}_peekForwardAny`, peekForwardAnyTy),
  new Tuple('Data_Maybe_Just', new Func([anyTy], maybeTy)),
  new Tuple('Data_Maybe_Nothing', maybeTy),
  new Tuple('Data_Tuple_Tuple', new Func([anyTy, anyTy], tupleStrAnyTy)),
  new Tuple('Data_Unit_unit', uTy),
  new Tuple('Data_Semiring_intAdd', new Func([iTy, iTy], iTy)),
  new Tuple('Data_Array_snoc', new Func([arrStrTy, sTy], arrStrTy)),
  new Tuple('Data_Array_indexImpl', new Func([new Func([anyTy], maybeTy), maybeTy, arrStrTy, iTy], maybeTy)),
  new Tuple('Data_Array_fromFoldable', new Func([anyTy, arrTupleTy], arrTupleTy)),
  new Tuple('Data_Foldable_foldableArray', anyTy),
  new Tuple('Data_Array_ST_unsafeThaw', new Func([arrAnyTy], anyTy)),
  new Tuple('Data_Array_ST_peekImpl', new Func([new Func([anyTy], maybeTy), maybeTy, iTy, anyTy], anyTy)),
  new Tuple('Control_Monad_ST_Internal_run', new Func([anyTy], anyTy)),
  new Tuple('Data_String_CodeUnits_length', new Func([sTy], iTy)),
  new Tuple('Foreign_Object_runST', new Func([anyTy], anyTy)),
  new Tuple('Foreign_Object_fold', new Func([new Func([anyTy, sTy, anyTy], anyTy), anyTy, anyTy], anyTy)),
  new Tuple('Foreign_Object_ST_new', anyTy),
  new Tuple('Foreign_Object_ST_poke', new Func([sTy, anyTy, anyTy], anyTy)),
  new Tuple('Control_Monad_ST_Internal_foreach', new Func([arrTupleTy, new Func([tupleStrAnyTy], anyTy)], anyTy)),
]);
const typedLayouts = emptyMap;
const shapes = setFromFoldable(foldableArray)(ordString)(['k,v']);
const modCode = codegenModuleWithLayouts(typedLayouts)({
  threaded: false,
  moduleValues: emptySet,
  moduleExports: emptySet,
  fieldRenames: emptyMap,
  knownRecordShapes: shapes,
  jsonSchemas: false,
  jsonLayouts: false,
  jsonArrays: false,
  uncurriedFns: emptySet,
  externalStrBorrowFns: emptyMap,
})(valueEnums)(arities)(emptyMap)(core)({
  name: M,
  foreign: emptySet,
  bindings: [
    { recursive: true, bindings: [new Tuple('foldl', listFoldl)] },
    {
      recursive: false,
      bindings: [
        new Tuple('floatedListSum', floatedListSum),
        new Tuple('foreignObjFromSTSum', foreignObjFromSTSum),
        new Tuple('foreignObjBuild', foreignObjBuild),
        new Tuple('buildStrArray', buildStrArray),
        new Tuple('strScore', strScore),
        new Tuple('splitStrFieldOrDefault', splitStrFieldOrDefault),
        new Tuple('peekForwardInt', peekForwardInt),
        new Tuple('peekForwardNum', peekForwardNum),
        new Tuple('peekForwardAny', peekForwardAny),
        new Tuple('sumIndexedNodes', sumIndexedNodes),
      ],
    },
  ],
});

test('structural codegen assertions for floated ListFusion, Foreign.Object runST fusion, UnboxedMaybeStrRef, and forwarded STArray.peek', () => {
  const listFn = modCode.slice(modCode.indexOf(`pub fn ${M}_floatedListSum`), modCode.indexOf(`pub fn ${M}_foreignObjFromSTSum`));
  assert.doesNotMatch(listFn, /List::Cons/, 'floatedListSum must fuse floated LetRec producer/filter into an allocation-free loop');
  assert.match(listFn, /wrapping_add/, 'floatedListSum must accumulate directly in i32/i64');

  const foSumFn = modCode.slice(modCode.indexOf(`pub fn ${M}_foreignObjFromSTSum`), modCode.indexOf(`pub fn ${M}_foreignObjBuild`));
  assert.match(foSumFn, /PurustFxBuildHasher/, 'foreignObjFromSTSum must fuse PBO-inlined Foreign.Object.runST into FlatForeignObject');
  assert.doesNotMatch(foSumFn, /Foreign_Object_ST_poke/, 'foreignObjFromSTSum must eliminate Foreign_Object_ST_poke');

  const foBuildFn = modCode.slice(modCode.indexOf(`pub fn ${M}_foreignObjBuild`), modCode.indexOf(`pub fn ${M}_buildStrArray`));
  assert.match(foBuildFn, /RecordFields::with_capacity_indexed/, 'foreignObjBuild must fuse PBO-inlined Foreign.Object.runST into indexed RecordFields');
  assert.doesNotMatch(foBuildFn, /Foreign_Object_ST_poke/, 'foreignObjBuild must eliminate Foreign_Object_ST_poke');

  const splitFn = modCode.slice(modCode.indexOf(`pub fn ${M}_splitStrFieldOrDefault`), modCode.indexOf(`pub fn ${M}_peekForwardInt`));
  assert.match(splitFn, /\.get_str\(/, 'splitStrFieldOrDefault must index InlineStrArray via get_str');
  assert.match(splitFn, /\.unwrap_or\("0"\)/, 'splitStrFieldOrDefault must lower fromMaybe on UnboxedMaybeStrRef via .unwrap_or("0")');
  assert.doesNotMatch(splitFn, /Purs_Data_Maybe::Maybe::Just/, 'splitStrFieldOrDefault must not box Maybe');

  const peekIntFn = modCode.slice(modCode.indexOf(`pub fn ${M}_peekForwardInt`), modCode.indexOf(`pub fn ${M}_peekForwardNum`));
  assert.doesNotMatch(peekIntFn, /Purs_Data_Maybe::Maybe::Just/, 'peekForwardInt must keep forwarded STArray.peek unboxed as Option<i64>');
  assert.match(peekIntFn, /\.is_some\(\)/, 'peekForwardInt must inspect forwarded Option directly');

  const peekNumFn = modCode.slice(modCode.indexOf(`pub fn ${M}_peekForwardNum`), modCode.indexOf(`pub fn ${M}_peekForwardAny`));
  assert.doesNotMatch(peekNumFn, /Purs_Data_Maybe::Maybe::Just/, 'peekForwardNum must keep forwarded STArray.peek unboxed as Option<f64>');

  const idxNodeFn = modCode.slice(modCode.indexOf(`pub fn ${M}_sumIndexedNodes`));
  assert.match(idxNodeFn, /let purs_local_\d+: &crate::Node = match/, 'sumIndexedNodes must borrow UnboxedMaybeRef ADT payload as &crate::Node via borrowedAdtVars');
  assert.match(idxNodeFn, /\.unwrap_class::<crate::Node>\(\)/, 'sumIndexedNodes must unwrap borrowed Value ref directly to &crate::Node');
  assert.doesNotMatch(idxNodeFn, /let purs_local_\d+: &crate::UnknownType/, 'sumIndexedNodes must not misclassify ADT payload as &crate::UnknownType');
});

const root = fileURLToPath(new URL('../../', import.meta.url));
const runtime = join(root, 'runtime/perceus_ptr/src/lib.rs');

function buildAndRun(threaded) {
  const preludeRaw = codegenPreludeWithRenamesAndLayouts(emptyMap)(typedLayouts)(['k,v']);
  const prelude = threaded ? threadedPrelude(preludeRaw) : preludeRaw;
  const body = threaded ? threadedRust(modCode) : modCode;
  const rc = threaded ? 'std::sync::Arc' : 'std::rc::Rc';

  const src = `${prelude}
extern crate self as purust_core;
#[path = ${JSON.stringify(runtime)}] mod perceus_ptr;

#[allow(non_snake_case)]
mod Purs_Data_Maybe {
    #[derive(Clone)]
    pub enum Maybe { Nothing, Just(crate::UnknownType) }
    impl Maybe {
        pub fn __purust_ctor_Nothing() -> ${rc}<Self> { ${rc}::new(Self::Nothing) }
    }
}
#[allow(non_snake_case)]
mod Purs_Data_Tuple {
    #[derive(Clone)]
    pub enum Tuple { Tuple(crate::UnknownType, crate::UnknownType) }
}
#[allow(non_snake_case)]
mod Purs_Foreign_Object {
    #[derive(Clone)]
    pub struct Object(pub purust_core::RecordFields);
    impl Object {
        pub fn from_fields(fields: purust_core::RecordFields) -> Self { Self(fields) }
    }
}
#[allow(non_snake_case)]
mod Purs_Data_Array_ST {
    pub fn Data_Array_ST_unsafeThaw_now(arr: crate::UnknownType) -> crate::UnknownType { arr }
    pub fn Data_Array_ST_peek_opt_now(idx: i64, arr: &crate::UnknownType) -> std::option::Option<crate::UnknownType> {
        arr.array_get_opt(idx)
    }
}
#[allow(non_snake_case)]
fn Data_Unit_unit() -> crate::UnknownType { crate::mk_unit(()) }
#[allow(non_snake_case)]
fn Data_String_CodeUnits_length(s: String) -> i64 { s.encode_utf16().count() as i64 }
#[allow(non_snake_case)]
fn Data_String_CodeUnits_length__sborrow(s: &str) -> i64 { s.encode_utf16().count() as i64 }

${body}

fn mk_pair(k: &str, v: Value) -> Value {
    Value::box_shared(${rc}::new(Purs_Data_Tuple::Tuple::Tuple(mk_string(k), v)))
}

fn main() {
    // 1. Floated LetRec ListFusion (positive, zero, negative bounds)
    assert_eq!(${M}_floatedListSum(0), 0);
    assert_eq!(${M}_floatedListSum(-5), 0);
    assert_eq!(${M}_floatedListSum(1), 0);
    assert_eq!(${M}_floatedListSum(10), 2 + 4 + 6 + 8 + 10);
    assert_eq!(${M}_floatedListSum(100), 2550);

    // 2. Foreign.Object.runST fusion: FlatForeignObject fold (duplicates + JS array-index keys)
    let pairs_int = mk_array(vec![
        mk_pair("b", mk_int(10)),
        mk_pair("10", mk_int(20)),
        mk_pair("2", mk_int(30)),
        mk_pair("b", mk_int(100)), // overwrite duplicate
        mk_pair("0", mk_int(5)),
    ]);
    // Unique keys: "0" (len 1, v=5), "2" (len 1, v=30), "10" (len 2, v=20), "b" (len 1, v=100)
    assert_eq!(${M}_foreignObjFromSTSum(pairs_int), 160);

    // Foreign.Object.runST fusion: indexed RecordFields with multi-type values (Int, NaN, -0.0, +Inf, String, Record, duplicate)
    let rec_val = Record_k_v::into_value(Record_k_v { k: Some(mk_int(7)), v: Some(mk_number(-0.0)) });
    let pairs_multi = mk_array(vec![
        mk_pair("int", mk_int(42)),
        mk_pair("nan", mk_number(f64::NAN)),
        mk_pair("neg0", mk_number(-0.0)),
        mk_pair("inf", mk_number(f64::INFINITY)),
        mk_pair("str", mk_string("café_🚀")),
        mk_pair("rec", rec_val),
        mk_pair("int", mk_int(99)), // overwrite
    ]);
    let obj_val = ${M}_foreignObjBuild(pairs_multi);
    let obj = obj_val.unwrap_class::<Purs_Foreign_Object::Object>();
    let rf = &obj.0;
    assert_eq!(rf.len(), 6);
    assert_eq!(rf.get("int").unwrap().unwrap_int(), 99);
    assert!(rf.get("nan").unwrap().unwrap_number().is_nan());
    let nz = rf.get("neg0").unwrap().unwrap_number();
    assert!(nz == 0.0 && nz.is_sign_negative());
    assert!(rf.get("inf").unwrap().unwrap_number().is_infinite());
    assert_eq!(rf.get("str").unwrap().unwrap_string_ref(), "café_🚀");
    let rv = rf.get("rec").unwrap();
    assert_eq!(rv.get_k().unwrap_int(), 7);
    assert!(rv.get_v().unwrap_number().is_sign_negative());

    // 3. UnboxedMaybeStrRef: in-bounds, out-of-bounds, negative index, UTF-16 surrogate pair
    let rocket: purust_core::PursString = purust_string_from_utf8("🚀").into();
    assert_eq!(${M}_splitStrFieldOrDefault("alpha".into(), "beta".into(), rocket.clone(), 0), 5);
    assert_eq!(${M}_splitStrFieldOrDefault("alpha".into(), "beta".into(), rocket.clone(), 1), 4);
    assert_eq!(${M}_splitStrFieldOrDefault("alpha".into(), "beta".into(), rocket, 2), 2);
    assert_eq!(${M}_splitStrFieldOrDefault("alpha".into(), "beta".into(), "c".into(), 5), 1);  // fallback "0"
    assert_eq!(${M}_splitStrFieldOrDefault("alpha".into(), "beta".into(), "c".into(), -1), 1); // fallback "0"

    // 4. Forwarded STArray.peek across Int, Number (NaN/-0.0/-Inf), and Record/Any (empty & non-empty)
    assert_eq!(${M}_peekForwardInt(Value::Int32Array(perceus_ptr::PerceusPtr::new(vec![]))), -999);
    assert_eq!(${M}_peekForwardInt(Value::Int32Array(perceus_ptr::PerceusPtr::new(vec![123, 456]))), 123);
    assert_eq!(${M}_peekForwardInt(Value::IntArray(perceus_ptr::PerceusPtr::new(vec![789_i64]))), 789);

    assert_eq!(${M}_peekForwardNum(Value::NumberArray(perceus_ptr::PerceusPtr::new(vec![]))), -1.5);
    assert!(${M}_peekForwardNum(Value::NumberArray(perceus_ptr::PerceusPtr::new(vec![f64::NAN]))).is_nan());
    let got_neg0 = ${M}_peekForwardNum(Value::NumberArray(perceus_ptr::PerceusPtr::new(vec![-0.0])));
    assert!(got_neg0 == 0.0 && got_neg0.is_sign_negative());
    let got_inf = ${M}_peekForwardNum(Value::NumberArray(perceus_ptr::PerceusPtr::new(vec![f64::NEG_INFINITY])));
    assert!(got_inf.is_infinite() && got_inf.is_sign_negative());

    assert!(matches!(${M}_peekForwardAny(mk_array(vec![])).as_ref(), Purs_Data_Maybe::Maybe::Nothing));
    let rec_item = Record_k_v::into_value(Record_k_v { k: Some(mk_int(55)), v: Some(mk_number(2.5)) });
    match ${M}_peekForwardAny(mk_array(vec![rec_item])).as_ref() {
        Purs_Data_Maybe::Maybe::Just(v) => {
            assert_eq!(v.get_k().unwrap_int(), 55);
            assert_eq!(v.get_v().unwrap_number(), 2.5);
        }
        _ => panic!("expected Just(record)"),
    }

    // 5. UnboxedMaybeRef ADT borrow across Int, String, Record(Number), nested ADT, and out-of-bounds
    let node_rec = Record_k_v::into_value(Record_k_v { k: Some(mk_int(17)), v: Some(mk_number(-0.0)) });
    let leaf_inner = ${rc}::new(Node::LeafInt(11));
    let nodes_a = mk_array(vec![
        Value::box_shared(${rc}::new(Node::LeafInt(10))),
        Value::box_shared(${rc}::new(Node::LeafStr(purust_string_from_utf8("🚀ab").into()))), // UTF-16 len = 4
        Value::box_shared(${rc}::new(Node::LeafRec(node_rec.clone()))),                        // k = 17
        Value::box_shared(${rc}::new(Node::Branch(leaf_inner, 5))),                            // 11 + 5 = 16
        Value::box_shared(${rc}::new(Node::Branch(${rc}::new(Node::LeafStr("x".into())), 3))), // fallback bonus = 3
    ]);
    let nodes_b = mk_array(vec![
        Value::box_shared(${rc}::new(Node::LeafInt(1))),
        Value::box_shared(${rc}::new(Node::LeafStr("hi".into()))),                             // len = 2
        Value::box_shared(${rc}::new(Node::LeafRec(node_rec))),                                // k = 17
        Value::box_shared(${rc}::new(Node::LeafInt(4))),
    ]);
    assert_eq!(${M}_sumIndexedNodes(nodes_a.clone(), nodes_b.clone(), 0), 0);
    assert_eq!(${M}_sumIndexedNodes(nodes_a.clone(), nodes_b.clone(), 4), (10 + 4 + 17 + 16) + (1 + 2 + 17 + 4));
    assert_eq!(${M}_sumIndexedNodes(nodes_a, nodes_b, 10), (10 + 4 + 17 + 16) + (1 + 2 + 17 + 4)); // stops cleanly on Nothing in arrB
}
`;
  const dir = mkdtempSync(join(tmpdir(), `purust-floated-ub-${threaded ? 'arc' : 'rc'}-`));
  try {
    const rsPath = join(dir, 'main.rs');
    const binPath = join(dir, 'main');
    writeFileSync(rsPath, src);
    const rustcArgs = [
      '--edition=2021', '-O', '-C', 'overflow-checks=yes', '-A', 'warnings',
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

test('floated fusion and unboxed forwarding passes execute cleanly in Rc mode', () => {
  buildAndRun(false);
});

test('floated fusion and unboxed forwarding passes execute cleanly in Arc (--threaded) mode', () => {
  buildAndRun(true);
});
