// Multi-type regression test (Rc + Arc/--threaded) for top-level `UnboxedMaybe`
// combined with `__vborrow` and zero-cost tail join-point (`Let` unit thunk)
// analysis in `computeValBorrowFns`.
// Covers Int, Number (incl. NaN/-0.0/+Inf/-Inf), String, Boolean, Record, and
// recursive ADT payloads, plus mutually-recursive guarded walkers returning
// `Maybe ADT`.
import assert from 'node:assert/strict';
import test from 'node:test';
import { mkdtempSync, writeFileSync, rmSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { spawnSync } from 'node:child_process';
import { fileURLToPath } from 'node:url';
import { codegenModuleWithOptions, codegenPrelude } from '../../output/Purust.CodeGen/index.js';
import { empty as emptyMap, fromFoldable as mapFromFoldable } from '../../output/Data.Map/index.js';
import { empty as emptySet, fromFoldable as setFromFoldable } from '../../output/Data.Set/index.js';
import { foldableArray } from '../../output/Data.Foldable/index.js';
import { ordString } from '../../output/Data.Ord/index.js';
import { Just, Nothing } from '../../output/Data.Maybe/index.js';
import { Tuple } from '../../output/Data.Tuple/index.js';
import {
  ADT, Any, Array as ArrTy, Boolean as Bool, Func, Int, LitArray, LitBoolean, LitInt, LitNumber, LitRecord, LitString,
  Number as Num, Prop, Qualified, Record, Row, String as Str, Unit as UnitTy,
} from '../../output/PureScript.Backend.Optimizer.CoreFn/index.js';
import {
  Abs, Accessor, App, Branch, CtorDef, CtorSaturated, GetCtorField, GetProp, Let, LetRec,
  Lit, Local, Op1, Op2, OpAdd, OpEq, OpGt, OpIntNum, OpIntOrd, OpIsTag,
  OpNumberNum, OpStringOrd, Pair, PrimOp, Typed, Update, Var,
} from '../../output/PureScript.Backend.Optimizer.Syntax/index.js';
import { threadedPrelude, threadedRust } from '../../src/Purust/Threading.js';

const M = 'UnboxedMaybeVborrow';
const iTy = Int.value;
const nTy = Num.value;
const sTy = Str.value;
const bTy = Bool.value;
const anyTy = Any.value;
const unitTy = UnitTy.value;
const maybeOf = t => new ADT('Maybe', ['Data', 'Maybe', 'Maybe'], [t]);
const nodeTy = new ADT('Node', [M, 'Node'], []);
const cfgTy = new Record(new Row([
  new Tuple('delta', nTy),
  new Tuple('enabled', bTy),
  new Tuple('limit', iTy),
  new Tuple('prefix', sTy),
], Nothing.value));
const pairRecTy = new Record(new Row([
  new Tuple('flag', bTy),
  new Tuple('label', sTy),
], Nothing.value));

const q = (mod, name) => new Qualified(mod === null ? Nothing.value : new Just(mod), name);
const typed = (t, e) => new Typed(t, e);
const param = (name, lvl) => new Tuple(new Just(name), lvl);
const loc = (t, name, lvl) => typed(t, new Local(new Just(name), lvl));
const litI = n => typed(iTy, new Lit(new LitInt(n)));
const litN = n => typed(nTy, new Lit(new LitNumber(n)));
const litB = b => typed(bTy, new Lit(new LitBoolean(b)));
const litS = s => typed(sTy, new Lit(new LitString(s)));
const unitVal = litI(0);
const getProp = (t, e, prop) => typed(t, new Accessor(e, new GetProp(prop)));
const addI = (a, b) => typed(iTy, new PrimOp(new Op2(new OpIntNum(OpAdd.value), a, b)));
const addN = (a, b) => typed(nTy, new PrimOp(new Op2(new OpNumberNum(OpAdd.value), a, b)));
const gtI = (a, b) => typed(bTy, new PrimOp(new Op2(new OpIntOrd(OpGt.value), a, b)));
const eqI = (a, b) => typed(bTy, new PrimOp(new Op2(new OpIntOrd(OpEq.value), a, b)));
const eqS = (a, b) => typed(bTy, new PrimOp(new Op2(new OpStringOrd(OpEq.value), a, b)));
const isTag = (mod, c, e) => typed(bTy, new PrimOp(new Op1(new OpIsTag(q(mod, c)), e)));
const ctorField = (mod, tName, cName, idx, t, e) =>
  typed(t, new Accessor(e, new GetCtorField(q(mod, cName), 'ProductType', tName, cName, 'value' + idx, idx)));

const justExpr = (t, v) => typed(maybeOf(t), new CtorSaturated(q('Data.Maybe', 'Just'), 'SumType', 'Maybe', 'Just', [new Tuple('value0', v)]));
const nothingVar = t => typed(maybeOf(t), new Var(q('Data.Maybe', 'Nothing')));

const mkLeaf = (n, x) => typed(nodeTy, new CtorSaturated(q(M, 'Leaf'), 'SumType', 'Node', 'Leaf', [new Tuple('value0', n), new Tuple('value1', x)]));
const mkBranch = (l, r) => typed(nodeTy, new CtorSaturated(q(M, 'Branch'), 'SumType', 'Node', 'Branch', [new Tuple('value0', l), new Tuple('value1', r)]));

// 1. Guarded unit join-point function returning `Maybe Int` with borrowed `&Value` cfg.
const pickInt = typed(
  new Func([cfgTy, iTy], maybeOf(iTy)),
  new Abs([param('cfg', 0), param('x', 1)],
    new Let(new Just('$join'), 2,
      new Abs([param('_', 3)],
        new Branch([
          new Pair(gtI(loc(iTy, 'x', 1), getProp(iTy, loc(cfgTy, 'cfg', 0), 'limit')), justExpr(iTy, addI(loc(iTy, 'x', 1), litI(10)))),
        ], nothingVar(iTy)),
      ),
      new Branch([
        new Pair(getProp(bTy, loc(cfgTy, 'cfg', 0), 'enabled'),
          new Branch([
            new Pair(eqI(loc(iTy, 'x', 1), litI(0)), justExpr(iTy, litI(99))),
          ], new App(loc(anyTy, '$join', 2), [unitVal]))),
      ], new App(loc(anyTy, '$join', 2), [unitVal])),
    ),
  ),
);

// 2. Guarded function returning `Maybe Number` (IEEE-754 NaN/-0.0/±Inf).
const pickNum = typed(
  new Func([cfgTy, nTy, bTy], maybeOf(nTy)),
  new Abs([param('cfg', 10), param('x', 11), param('take', 12)],
    new Branch([
      new Pair(loc(bTy, 'take', 12), justExpr(nTy, addN(loc(nTy, 'x', 11), getProp(nTy, loc(cfgTy, 'cfg', 10), 'delta')))),
    ], nothingVar(nTy)),
  ),
);

// 3. Function returning `Maybe String` + `Maybe Boolean` + `Maybe Record`.
const pickStr = typed(
  new Func([cfgTy, sTy], maybeOf(sTy)),
  new Abs([param('cfg', 20), param('s', 21)],
    new Branch([
      new Pair(eqS(loc(sTy, 's', 21), getProp(sTy, loc(cfgTy, 'cfg', 20), 'prefix')), justExpr(sTy, loc(sTy, 's', 21))),
    ], nothingVar(sTy)),
  ),
);

const pickRec = typed(
  new Func([cfgTy, bTy], maybeOf(pairRecTy)),
  new Abs([param('cfg', 30), param('ok', 31)],
    new Branch([
      new Pair(loc(bTy, 'ok', 31),
        justExpr(pairRecTy, typed(pairRecTy, new Lit(new LitRecord([
          new Prop('flag', getProp(bTy, loc(cfgTy, 'cfg', 30), 'enabled')),
          new Prop('label', getProp(sTy, loc(cfgTy, 'cfg', 30), 'prefix')),
        ]))))),
    ], nothingVar(pairRecTy)),
  ),
);

// 4. Mutually-recursive guarded ADT rewriter returning `Maybe Node` (`Option<Rc/Arc<Node>>`)
//    with borrowed `&Value` cfg threaded through BOTH functions and a tail join-point!
const rwNodeVar = new Var(q(M, 'rwNode'));
const rwChildVar = new Var(q(M, 'rwChild'));

const rwNode = typed(
  new Func([cfgTy, nodeTy], maybeOf(nodeTy)),
  new Abs([param('cfg', 40), param('nd', 41)],
    new Let(new Just('$fb'), 42,
      new Abs([param('_', 43)],
        new Branch([
          new Pair(isTag(M, 'Branch', loc(nodeTy, 'nd', 41)),
            new Let(new Just('lr'), 44,
              typed(maybeOf(nodeTy), new App(rwChildVar, [loc(cfgTy, 'cfg', 40), ctorField(M, 'Node', 'Branch', 0, nodeTy, loc(nodeTy, 'nd', 41))])),
              new Let(new Just('rr'), 45,
                typed(maybeOf(nodeTy), new App(rwChildVar, [loc(cfgTy, 'cfg', 40), ctorField(M, 'Node', 'Branch', 1, nodeTy, loc(nodeTy, 'nd', 41))])),
                new Branch([
                  new Pair(isTag('Data.Maybe', 'Just', loc(maybeOf(nodeTy), 'lr', 44)),
                    justExpr(nodeTy, mkBranch(
                      ctorField('Data.Maybe', 'Maybe', 'Just', 0, nodeTy, loc(maybeOf(nodeTy), 'lr', 44)),
                      new Branch([
                        new Pair(isTag('Data.Maybe', 'Just', loc(maybeOf(nodeTy), 'rr', 45)),
                          ctorField('Data.Maybe', 'Maybe', 'Just', 0, nodeTy, loc(maybeOf(nodeTy), 'rr', 45))),
                      ], ctorField(M, 'Node', 'Branch', 1, nodeTy, loc(nodeTy, 'nd', 41))),
                    ))),
                  new Pair(isTag('Data.Maybe', 'Just', loc(maybeOf(nodeTy), 'rr', 45)),
                    justExpr(nodeTy, mkBranch(
                      ctorField(M, 'Node', 'Branch', 0, nodeTy, loc(nodeTy, 'nd', 41)),
                      ctorField('Data.Maybe', 'Maybe', 'Just', 0, nodeTy, loc(maybeOf(nodeTy), 'rr', 45)),
                    ))),
                ], nothingVar(nodeTy)),
              ),
            )),
        ], nothingVar(nodeTy)),
      ),
      new Branch([
        new Pair(isTag(M, 'Leaf', loc(nodeTy, 'nd', 41)),
          new Branch([
            new Pair(getProp(bTy, loc(cfgTy, 'cfg', 40), 'enabled'),
              new Branch([
                new Pair(gtI(ctorField(M, 'Node', 'Leaf', 0, iTy, loc(nodeTy, 'nd', 41)), getProp(iTy, loc(cfgTy, 'cfg', 40), 'limit')),
                  justExpr(nodeTy, mkLeaf(
                    addI(ctorField(M, 'Node', 'Leaf', 0, iTy, loc(nodeTy, 'nd', 41)), litI(1)),
                    addN(ctorField(M, 'Node', 'Leaf', 1, nTy, loc(nodeTy, 'nd', 41)), getProp(nTy, loc(cfgTy, 'cfg', 40), 'delta')),
                  ))),
              ], new App(loc(anyTy, '$fb', 42), [unitVal]))),
          ], new App(loc(anyTy, '$fb', 42), [unitVal]))),
      ], new App(loc(anyTy, '$fb', 42), [unitVal])),
    ),
  ),
);

const rwChild = typed(
  new Func([cfgTy, nodeTy], maybeOf(nodeTy)),
  new Abs([param('cfg', 50), param('nd', 51)],
    new Branch([
      new Pair(getProp(bTy, loc(cfgTy, 'cfg', 50), 'enabled'),
        typed(maybeOf(nodeTy), new App(rwNodeVar, [loc(cfgTy, 'cfg', 50), loc(nodeTy, 'nd', 51)]))),
    ], nothingVar(nodeTy)),
  ),
);

// 5. Pass-through fixpoint wrapper (no direct field access on cfg; only passes
//    cfg to rwNode, verifying fixpoint __vborrow propagation).
const rwWrap = typed(
  new Func([cfgTy, nodeTy], maybeOf(nodeTy)),
  new Abs([param('cfg', 80), param('nd', 81)],
    typed(maybeOf(nodeTy), new App(rwNodeVar, [loc(cfgTy, 'cfg', 80), loc(nodeTy, 'nd', 81)])),
  ),
);

// 6. Direct singleton LetRec + inlined Data.Array.mapWithIndex calling rwWrap
//    (verifying LetRec + MapArray __vborrow propagation on both cfg and nodes).
const nodesArrTy = new ArrTy(nodeTy);
const rwArray = typed(
  new Func([cfgTy, nodesArrTy], maybeOf(nodesArrTy)),
  new Abs([param('cfg', 90), param('xs', 91)],
    new LetRec(92, [
      new Tuple('go',
        new Abs([param('i', 93)],
          new Let(new Just('elem'), 94,
            typed(maybeOf(nodeTy), new App(new Var(q('Data.Array', 'indexImpl')), [
              new Var(q('Data.Maybe', 'Just')),
              new Var(q('Data.Maybe', 'Nothing')),
              loc(nodesArrTy, 'xs', 91),
              loc(iTy, 'i', 93),
            ])),
            new Branch([
              new Pair(isTag('Data.Maybe', 'Just', loc(maybeOf(nodeTy), 'elem', 94)),
                new Let(new Just('res'), 95,
                  typed(maybeOf(nodeTy), new App(new Var(q(M, 'rwWrap')), [
                    loc(cfgTy, 'cfg', 90),
                    ctorField('Data.Maybe', 'Maybe', 'Just', 0, nodeTy, loc(maybeOf(nodeTy), 'elem', 94)),
                  ])),
                  new Branch([
                    new Pair(isTag('Data.Maybe', 'Just', loc(maybeOf(nodeTy), 'res', 95)),
                      justExpr(nodesArrTy,
                        typed(nodesArrTy, new App(new Var(q('Data.FunctorWithIndex', 'mapWithIndexArray')), [
                          new Abs([param('j', 96), param('el', 97)],
                            new Branch([
                              new Pair(eqI(loc(iTy, 'j', 96), loc(iTy, 'i', 93)),
                                ctorField('Data.Maybe', 'Maybe', 'Just', 0, nodeTy, loc(maybeOf(nodeTy), 'res', 95))),
                            ], loc(nodeTy, 'el', 97))),
                          loc(nodesArrTy, 'xs', 91),
                        ])))),
                  ], new App(loc(anyTy, 'go', 92), [addI(loc(iTy, 'i', 93), litI(1))]))),
              ),
            ], nothingVar(nodesArrTy)),
          ),
        ),
      ),
    ], new App(loc(anyTy, 'go', 92), [litI(0)])),
  ),
);

// 7. Negative test: updating cfg inside a direct LetRec must keep cfg owned
//    (NOT borrowed as &Value) so Perceus in-place reuse is never suppressed.
const updateCfg = typed(
  new Func([cfgTy, bTy], cfgTy),
  new Abs([param('cfg', 110), param('flag', 111)],
    new LetRec(112, [
      new Tuple('step',
        new Abs([param('n', 113)],
          new Branch([
            new Pair(gtI(loc(iTy, 'n', 113), litI(0)),
              new App(loc(anyTy, 'step', 112), [addI(loc(iTy, 'n', 113), litI(-1))])),
          ], typed(cfgTy, new Update(loc(cfgTy, 'cfg', 110), [new Prop('enabled', loc(bTy, 'flag', 111))]))),
        ),
      ),
    ], new App(loc(anyTy, 'step', 112), [litI(1)])),
  ),
);

// 8. Negative test: FoldArray initial accumulator must stay owned while array
//    input stays borrowed (&Value).
const intsArrTy = new ArrTy(iTy);
const foldCfg = typed(
  new Func([intsArrTy, cfgTy], cfgTy),
  new Abs([param('xs', 120), param('acc', 121)],
    new Branch([
      new Pair(eqI(typed(iTy, new App(new Var(q('Data.Array', 'length')), [loc(intsArrTy, 'xs', 120)])), litI(0)), loc(cfgTy, 'acc', 121)),
    ], new Let(new Just('acc1'), 122,
      typed(cfgTy, new App(new Var(q('Data.Foldable', 'foldlArray')), [
        new Abs([param('a', 123), param('n', 124)],
          typed(cfgTy, new Update(loc(cfgTy, 'a', 123), [new Prop('limit', addI(getProp(iTy, loc(cfgTy, 'a', 123), 'limit'), loc(iTy, 'n', 124)))]))),
        loc(cfgTy, 'acc', 121),
        loc(intsArrTy, 'xs', 120),
      ])),
      typed(cfgTy, new Update(loc(cfgTy, 'acc1', 122), [new Prop('enabled', litB(true))])),
    )),
  ),
);

// 9. Negative test: forwarding to a same-module mutating callee (`updateCfg`)
//    must propagate consumption and keep `cfg` owned (not `&Value`).
const updateCfgWrap = typed(
  new Func([cfgTy, bTy], cfgTy),
  new Abs([param('cfg', 130), param('flag', 131)],
    new Let(new Just('c1'), 132,
      typed(cfgTy, new App(new Var(q(M, 'updateCfg')), [loc(cfgTy, 'cfg', 130), loc(bTy, 'flag', 131)])),
      new Branch([
        new Pair(getProp(bTy, loc(cfgTy, 'cfg', 130), 'enabled'), loc(cfgTy, 'c1', 132)),
      ], loc(cfgTy, 'cfg', 130)),
    ),
  ),
);

// Caller exercising both unboxed (`Option<T>`) and boxed (`PerceusPtr<Maybe>`) paths.
const runAll = typed(
  new Func([cfgTy, nodeTy, iTy, nTy, sTy, bTy], iTy),
  new Abs([param('cfg', 60), param('nd', 61), param('x', 62), param('y', 63), param('s', 64), param('ok', 65)],
    new Let(new Just('mi'), 66, typed(maybeOf(iTy), new App(new Var(q(M, 'pickInt')), [loc(cfgTy, 'cfg', 60), loc(iTy, 'x', 62)])),
    new Let(new Just('mn'), 67, typed(maybeOf(nTy), new App(new Var(q(M, 'pickNum')), [loc(cfgTy, 'cfg', 60), loc(nTy, 'y', 63), loc(bTy, 'ok', 65)])),
    new Let(new Just('ms'), 68, typed(maybeOf(sTy), new App(new Var(q(M, 'pickStr')), [loc(cfgTy, 'cfg', 60), loc(sTy, 's', 64)])),
    new Let(new Just('mr'), 69, typed(maybeOf(pairRecTy), new App(new Var(q(M, 'pickRec')), [loc(cfgTy, 'cfg', 60), loc(bTy, 'ok', 65)])),
    new Let(new Just('md'), 70, typed(maybeOf(nodeTy), new App(new Var(q(M, 'rwWrap')), [loc(cfgTy, 'cfg', 60), loc(nodeTy, 'nd', 61)])),
    new Let(new Just('ma'), 71, typed(maybeOf(nodesArrTy), new App(new Var(q(M, 'rwArray')), [loc(cfgTy, 'cfg', 60), typed(nodesArrTy, new Lit(new LitArray([loc(nodeTy, 'nd', 61)])))])),
    new Let(new Just('uc'), 72, typed(cfgTy, new App(new Var(q(M, 'updateCfgWrap')), [loc(cfgTy, 'cfg', 60), loc(bTy, 'ok', 65)])),
    new Let(new Just('fc'), 73, typed(cfgTy, new App(new Var(q(M, 'foldCfg')), [typed(intsArrTy, new Lit(new LitArray([litI(1), litI(2)]))), loc(cfgTy, 'uc', 72)])),
      addI(
        new Branch([new Pair(isTag('Data.Maybe', 'Just', loc(maybeOf(iTy), 'mi', 66)), ctorField('Data.Maybe', 'Maybe', 'Just', 0, iTy, loc(maybeOf(iTy), 'mi', 66)))], litI(0)),
        addI(
          new Branch([new Pair(isTag('Data.Maybe', 'Just', loc(maybeOf(nTy), 'mn', 67)), litI(100))], litI(0)),
          addI(
            new Branch([new Pair(isTag('Data.Maybe', 'Just', loc(maybeOf(sTy), 'ms', 68)), litI(1000))], litI(0)),
            addI(
              new Branch([new Pair(isTag('Data.Maybe', 'Just', loc(maybeOf(pairRecTy), 'mr', 69)), litI(10000))], litI(0)),
              addI(
                new Branch([new Pair(isTag('Data.Maybe', 'Just', loc(maybeOf(nodeTy), 'md', 70)), litI(100000))], litI(0)),
                addI(
                  new Branch([new Pair(isTag('Data.Maybe', 'Just', loc(maybeOf(nodesArrTy), 'ma', 71)), litI(1000000))], litI(0)),
                  new Branch([new Pair(getProp(bTy, loc(cfgTy, 'uc', 72), 'enabled'),
                    new Branch([new Pair(gtI(getProp(iTy, loc(cfgTy, 'fc', 73), 'limit'), litI(5)), litI(10000000))], litI(0)))], litI(0)),
                ),
              ),
            ),
          ),
        ),
      ),
    )))))))),
  ),
);

const dataDecls = [{
  name: 'Node',
  vars: [],
  typeArgs: [],
  constructors: [
    { name: 'Leaf', fields: [iTy, nTy] },
    { name: 'Branch', fields: [nodeTy, nodeTy] },
  ],
}];

const arities = mapFromFoldable(ordString)(foldableArray)([
  new Tuple('Data_Maybe_Just', new Func([anyTy], maybeOf(anyTy))),
  new Tuple('Data_Maybe_Nothing', maybeOf(anyTy)),
  new Tuple('Data_Unit_unit', unitTy),
  new Tuple('Data_Array_indexImpl', new Func([anyTy, anyTy, anyTy, iTy], anyTy)),
  new Tuple('Data_Array_length', new Func([anyTy], iTy)),
  new Tuple('Data_FunctorWithIndex_mapWithIndexArray', new Func([anyTy, anyTy], anyTy)),
  new Tuple('Data_Foldable_foldlArray', new Func([anyTy, anyTy, anyTy], anyTy)),
  new Tuple(`${M}_Leaf`, new Func([iTy, nTy], nodeTy)),
  new Tuple(`${M}_Branch`, new Func([nodeTy, nodeTy], nodeTy)),
  new Tuple(`${M}_pickInt`, new Func([cfgTy, iTy], maybeOf(iTy))),
  new Tuple(`${M}_pickNum`, new Func([cfgTy, nTy, bTy], maybeOf(nTy))),
  new Tuple(`${M}_pickStr`, new Func([cfgTy, sTy], maybeOf(sTy))),
  new Tuple(`${M}_pickRec`, new Func([cfgTy, bTy], maybeOf(pairRecTy))),
  new Tuple(`${M}_rwNode`, new Func([cfgTy, nodeTy], maybeOf(nodeTy))),
  new Tuple(`${M}_rwChild`, new Func([cfgTy, nodeTy], maybeOf(nodeTy))),
  new Tuple(`${M}_rwWrap`, new Func([cfgTy, nodeTy], maybeOf(nodeTy))),
  new Tuple(`${M}_rwArray`, new Func([cfgTy, nodesArrTy], maybeOf(nodesArrTy))),
  new Tuple(`${M}_updateCfg`, new Func([cfgTy, bTy], cfgTy)),
  new Tuple(`${M}_foldCfg`, new Func([intsArrTy, cfgTy], cfgTy)),
  new Tuple(`${M}_updateCfgWrap`, new Func([cfgTy, bTy], cfgTy)),
  new Tuple(`${M}_runAll`, new Func([cfgTy, nodeTy, iTy, nTy, sTy, bTy], iTy)),
]);

const shapes = setFromFoldable(foldableArray)(ordString)([
  'delta,enabled,limit,prefix',
  'flag,label',
]);

const coreMod = {
  name: M,
  imports: [],
  exports: ['Leaf', 'Branch', 'pickInt', 'pickNum', 'pickStr', 'pickRec', 'rwNode', 'rwChild', 'rwWrap', 'rwArray', 'updateCfg', 'foldCfg', 'updateCfgWrap', 'runAll'],
  reExports: emptyMap,
  foreign: [],
  decls: [],
  dataDecls,
  classDecls: [],
  comments: [],
  path: `${M}.purs`,
  span: { start: { line: 1, column: 1 }, end: { line: 1, column: 1 } },
};

const generated = codegenModuleWithOptions({
  threaded: false,
  moduleValues: emptySet,
  moduleExports: setFromFoldable(foldableArray)(ordString)([
    'Leaf', 'Branch', 'pickInt', 'pickNum', 'pickStr', 'pickRec', 'rwNode', 'rwChild', 'rwWrap', 'rwArray', 'updateCfg', 'foldCfg', 'updateCfgWrap', 'runAll',
  ]),
  fieldRenames: emptyMap,
  knownRecordShapes: shapes,
  jsonSchemas: false,
  jsonLayouts: false,
  jsonArrays: false,
  uncurriedFns: emptySet,
  externalStrBorrowFns: emptyMap,
})(emptyMap)(arities)(emptyMap)(coreMod)({
  name: M,
  dataTypes: emptyMap,
  foreign: emptyMap,
  bindings: [
    { recursive: false, bindings: [
      new Tuple('Leaf', new CtorDef('SumType', 'Node', 'Leaf', ['value0', 'value1'])),
      new Tuple('Branch', new CtorDef('SumType', 'Node', 'Branch', ['value0', 'value1'])),
    ]},
    { recursive: false, bindings: [new Tuple('pickInt', pickInt), new Tuple('pickNum', pickNum), new Tuple('pickStr', pickStr), new Tuple('pickRec', pickRec)] },
    { recursive: true, bindings: [new Tuple('rwNode', rwNode), new Tuple('rwChild', rwChild)] },
    { recursive: false, bindings: [new Tuple('rwWrap', rwWrap), new Tuple('rwArray', rwArray), new Tuple('updateCfg', updateCfg), new Tuple('foldCfg', foldCfg), new Tuple('updateCfgWrap', updateCfgWrap)] },
    { recursive: false, bindings: [new Tuple('runAll', runAll)] },
  ],
});

test('UnboxedMaybe combines with __vborrow across guarded join-points and mutually-recursive ADTs', () => {
  assert.match(generated, /fn UnboxedMaybeVborrow_pickInt__unboxed\([^)]*: &crate::UnknownType[^)]*\) -> std::option::Option<i64>/);
  assert.match(generated, /fn UnboxedMaybeVborrow_pickInt__vborrow\([^)]*: &crate::UnknownType[^)]*\) -> std::rc::Rc<Purs_Data_Maybe::Maybe>/);
  assert.match(generated, /fn UnboxedMaybeVborrow_pickNum__unboxed\([^)]*: &crate::UnknownType[^)]*\) -> std::option::Option<f64>/);
  assert.match(generated, /fn UnboxedMaybeVborrow_pickStr__unboxed\([^)]*: &crate::UnknownType[^)]*\) -> std::option::Option<purust_core::PursString>/);
  assert.match(generated, /fn UnboxedMaybeVborrow_pickRec__unboxed\([^)]*: &crate::UnknownType[^)]*\) -> std::option::Option<crate::UnknownType>/);
  assert.match(generated, /fn UnboxedMaybeVborrow_rwNode__unboxed\([^)]*: &crate::UnknownType[^)]*\) -> std::option::Option<std::rc::Rc<crate::Node>>/);
  assert.match(generated, /fn UnboxedMaybeVborrow_rwChild__unboxed\([^)]*: &crate::UnknownType[^)]*\) -> std::option::Option<std::rc::Rc<crate::Node>>/);
  assert.match(generated, /fn UnboxedMaybeVborrow_rwWrap__unboxed\([^)]*: &crate::UnknownType[^)]*\) -> std::option::Option<std::rc::Rc<crate::Node>>/);
  assert.match(generated, /fn UnboxedMaybeVborrow_rwArray__unboxed\([^)]*: &crate::UnknownType, [^)]*: &crate::UnknownType\) -> std::option::Option<crate::UnknownType>/);
  assert.doesNotMatch(generated, /fn UnboxedMaybeVborrow_updateCfg__vborrow/, 'updated record param inside LetRec must stay owned for Perceus reuse');
  assert.doesNotMatch(generated, /fn UnboxedMaybeVborrow_updateCfgWrap__vborrow/, 'forwarding to consumed callee must keep param owned for Perceus reuse');
  assert.match(generated, /fn UnboxedMaybeVborrow_foldCfg__vborrow\([^)]*: &crate::UnknownType, mut [^)]*: crate::UnknownType\)/, 'FoldArray must keep init accumulator owned while borrowing array input');
  assert.doesNotMatch(generated, /Rc::new\(move|Arc::new\(move/, 'guarded join-point thunks must not allocate heap closures');
  assert.ok(generated.includes('Maybe::__purust_ctor_Nothing()'), 'expected immortal zero-alloc Nothing in boxed wrapper');
});

const prelude = codegenPrelude(shapes);

const runtime = fileURLToPath(new URL('../../runtime/perceus_ptr/src/lib.rs', import.meta.url));
const harness = `
fn main() {
    let mk_cfg = |delta: f64, enabled: bool, limit: i64, prefix: &str| {
        Record_delta_enabled_limit_prefix::into_value(Record_delta_enabled_limit_prefix {
            delta: Some(mk_number(delta)),
            enabled: Some(mk_bool(enabled)),
            limit: Some(mk_int(limit)),
            prefix: Some(mk_shared_string(prefix.to_string())),
            ..Default::default()
        })
    };
    let cfg = mk_cfg(0.5, true, 5, "ok");
    let tree = UnboxedMaybeVborrow_Branch(
        UnboxedMaybeVborrow_Leaf(10, 1.25),
        UnboxedMaybeVborrow_Leaf(2, -0.0),
    );
    assert_eq!(UnboxedMaybeVborrow_runAll(cfg.clone(), tree.clone(), 0, 2.5, PursString::from_str_slice("ok"), true), 11111199);
    assert_eq!(UnboxedMaybeVborrow_runAll(cfg.clone(), UnboxedMaybeVborrow_Leaf(1, 0.0), 3, 2.5, PursString::from_str_slice("no"), false), 0);

    // IEEE-754 edge cases: NaN, -0.0, +Inf, -Inf
    let cfg_neg0 = mk_cfg(-0.0, true, 0, "z");
    match UnboxedMaybeVborrow_pickNum(cfg_neg0.clone(), -0.0, true).as_ref() {
        Purs_Data_Maybe::Maybe::Just(v) => {
            let f = v.unwrap_number();
            assert!(f == 0.0 && f.is_sign_negative(), "expected -0.0");
        }
        _ => panic!("expected Just(-0.0)"),
    }
    match UnboxedMaybeVborrow_pickNum(cfg.clone(), f64::NAN, true).as_ref() {
        Purs_Data_Maybe::Maybe::Just(v) => assert!(v.unwrap_number().is_nan(), "expected NaN"),
        _ => panic!("expected Just(NaN)"),
    }
    match UnboxedMaybeVborrow_pickNum(cfg.clone(), f64::INFINITY, true).as_ref() {
        Purs_Data_Maybe::Maybe::Just(v) => assert!(v.unwrap_number().is_infinite() && v.unwrap_number().is_sign_positive()),
        _ => panic!("expected Just(+Inf)"),
    }
    match UnboxedMaybeVborrow_pickNum(cfg.clone(), f64::NEG_INFINITY, true).as_ref() {
        Purs_Data_Maybe::Maybe::Just(v) => assert!(v.unwrap_number().is_infinite() && v.unwrap_number().is_sign_negative()),
        _ => panic!("expected Just(-Inf)"),
    }
    assert!(matches!(UnboxedMaybeVborrow_pickNum(cfg.clone(), 1.0, false).as_ref(), Purs_Data_Maybe::Maybe::Nothing));

    // Mutually-recursive ADT rewrite result value check
    match UnboxedMaybeVborrow_rwNode(cfg.clone(), tree).as_ref() {
        Purs_Data_Maybe::Maybe::Just(v) => {
            let n = v.unwrap_class::<Node>();
            match n {
                Node::Branch(l, r) => {
                    assert!(matches!(l.as_ref(), Node::Leaf(11, x) if *x == 1.75));
                    assert!(matches!(r.as_ref(), Node::Leaf(2, x) if *x == 0.0 && x.is_sign_negative()));
                }
                _ => panic!("expected Branch"),
            }
        }
        _ => panic!("expected Just(Branch)"),
    }
    // Disabled cfg -> Nothing
    let cfg_off = mk_cfg(1.0, false, 5, "off");
    assert!(matches!(UnboxedMaybeVborrow_rwChild(cfg_off, UnboxedMaybeVborrow_Leaf(10, 1.0)).as_ref(), Purs_Data_Maybe::Maybe::Nothing));
}
`;

function compileAndRun(label, isThreaded) {
  const dir = mkdtempSync(join(tmpdir(), `purust-ubm-vb-${label}-`));
  try {
    const pre = isThreaded ? threadedPrelude(prelude) : prelude;
    const maybeModRaw = `#[allow(dead_code, non_snake_case)]
pub mod Purs_Data_Maybe {
    #[derive(Clone)]
    pub enum Maybe { Nothing, Just(crate::UnknownType) }
    impl Maybe {
        #[inline]
        pub fn __purust_ctor_Nothing() -> std::rc::Rc<Maybe> { std::rc::Rc::new(Maybe::Nothing) }
        #[inline]
        pub fn __purust_take(&mut self) -> std::option::Option<Self> { Some(std::mem::replace(self, Self::Nothing)) }
    }
    pub fn Data_Maybe_Nothing() -> std::rc::Rc<Maybe> { Maybe::__purust_ctor_Nothing() }
    pub fn Data_Maybe_Just(a0: crate::UnknownType) -> std::rc::Rc<Maybe> { std::rc::Rc::new(Maybe::Just(a0)) }
}
#[allow(dead_code, non_snake_case)]
pub fn Data_Array_length(a0: crate::UnknownType) -> i64 { a0.array_len() as i64 }
`;
    const strippedRaw = generated
      .replace(/^use Purs_Data_Maybe::\*;\s*$/m, '')
      .replace(/^use Purs_Data_Unit::\*;\s*$/m, '');
    const bodyAll = isThreaded ? threadedRust(maybeModRaw + '\n' + strippedRaw) : (maybeModRaw + '\n' + strippedRaw);
    const full = `${pre}
extern crate self as purust_core;
#[path = ${JSON.stringify(runtime)}]
mod perceus_ptr;
${bodyAll}
${harness}
`;
    const rs = join(dir, 'main.rs');
    const bin = join(dir, 'main');
    writeFileSync(rs, full);
    const args = ['--edition=2021', '-O', rs, '-o', bin];
    if (isThreaded) args.push('--cfg', 'feature="threaded"');
    const r = spawnSync('rustc', args, { encoding: 'utf8' });
    assert.equal(r.status, 0, `${label} rustc failed:\n${r.stderr}`);
    const run = spawnSync(bin, [], { encoding: 'utf8' });
    assert.equal(run.status, 0, `${label} run failed:\n${run.stderr}`);
  } finally {
    rmSync(dir, { recursive: true, force: true });
  }
}

test('UnboxedMaybe + __vborrow executes cleanly in Rc mode', () => compileAndRun('rc', false));
test('UnboxedMaybe + __vborrow executes cleanly in Arc (--threaded) mode', () => compileAndRun('arc', true));
