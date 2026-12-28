// Multi-type regression tests (Rc + Arc/--threaded) for:
// 1. Cross-module `pub fn <fn>__xunboxed` companions (`UnboxedRecord`, `UnboxedMaybe`
//    coexisting with local `__vborrow`, `UnboxedTuple` combined with `&str` `__sborrow`,
//    `UnboxedEither`, and `UnboxedStrArray`) across Int, Number (NaN/-0.0/+Inf/-Inf),
//    String, Boolean, Record, ADT, and erased newtype payloads.
// 2. Native `Data.Map.Internal.pop` (`__purust_map_pop_int`, `__purust_map_pop_str`
//    covering FlatStr7 / FlatStr7Int / FlatStr / AVL fallback, and `__purust_map_pop_by`
//    for Number and custom Ord ADT keys) across unique-ref and shared-ref COW paths.
import assert from 'node:assert/strict';
import test from 'node:test';
import { mkdtempSync, writeFileSync, rmSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { spawnSync } from 'node:child_process';
import { fileURLToPath } from 'node:url';
import {
  codegenModuleWithCross,
  codegenPrelude,
  computeModuleStrBorrowFns,
  computeModuleUnboxedRetFns,
} from '../../output/Purust.CodeGen/index.js';
import { emitMapRuntimeHelpers } from '../../output/Purust.MapIntrinsics/index.js';
import { empty as emptyMap, fromFoldable as mapFromFoldable } from '../../output/Data.Map/index.js';
import { empty as emptySet, fromFoldable as setFromFoldable } from '../../output/Data.Set/index.js';
import { foldableArray } from '../../output/Data.Foldable/index.js';
import { ordString } from '../../output/Data.Ord/index.js';
import { Just, Nothing } from '../../output/Data.Maybe/index.js';
import { Tuple } from '../../output/Data.Tuple/index.js';
import {
  ADT, Any, Array as ArrTy, Boolean as Bool, Func, Int, LitArray, LitBoolean, LitInt,
  LitNumber, LitRecord, LitString, Number as Num, Prop, Qualified, Record, Row, String as Str,
} from '../../output/PureScript.Backend.Optimizer.CoreFn/index.js';
import {
  Abs, Accessor, App, Branch, CtorSaturated, GetCtorField, GetProp, Let, LetRec, Lit, Local,
  Op1, Op2, OpAdd, OpArrayLength, OpEq, OpGt, OpIntNum, OpIntOrd, OpIsTag, OpNumberNum,
  OpStringAppend, OpStringOrd, Pair, PrimOp, Typed, Var,
} from '../../output/PureScript.Backend.Optimizer.Syntax/index.js';
import { threadedPrelude, threadedRust } from '../../src/Purust/Threading.js';

const P = 'Provider';
const C = 'Consumer';
const iTy = Int.value;
const nTy = Num.value;
const sTy = Str.value;
const bTy = Bool.value;
const anyTy = Any.value;

const maybeOf = t => new ADT('Maybe', ['Data', 'Maybe', 'Maybe'], [t]);
const tupleOf = (a, b) => new ADT('Tuple', ['Data', 'Tuple', 'Tuple'], [a, b]);
const eitherOf = (l, r) => new ADT('Either', ['Data', 'Either', 'Either'], [l, r]);
const mapTy = new ADT('Map', ['Data', 'Map', 'Internal', 'Map'], []);
const tagTy = new ADT('Tag', [P, 'Tag'], []);
const ordTy = new ADT('Ord', ['Data', 'Ord', 'Ord'], []);

const rec4Ty = new Record(new Row([
  new Tuple('active', bTy),
  new Tuple('count', iTy),
  new Tuple('label', sTy),
  new Tuple('score', nTy),
], Nothing.value));
const rec1Ty = new Record(new Row([
  new Tuple('tag', tagTy),
], Nothing.value));
const cfgTy = new Record(new Row([
  new Tuple('delta', nTy),
  new Tuple('limit', iTy),
], Nothing.value));

const q = (mod, name) => new Qualified(mod === null ? Nothing.value : new Just(mod), name);
const v = (mod, name) => new Var(q(mod, name));
const typed = (t, e) => new Typed(t, e);
const param = (name, lvl) => new Tuple(new Just(name), lvl);
const loc = (t, name, lvl) => typed(t, new Local(new Just(name), lvl));
const litI = n => typed(iTy, new Lit(new LitInt(n)));
const litN = n => typed(nTy, new Lit(new LitNumber(n)));
const litB = b => typed(bTy, new Lit(new LitBoolean(b)));
const litS = s => typed(sTy, new Lit(new LitString(s)));
const getProp = (t, e, prop) => typed(t, new Accessor(e, new GetProp(prop)));
const addI = (a, b) => typed(iTy, new PrimOp(new Op2(new OpIntNum(OpAdd.value), a, b)));
const subI = (a, b) => addI(a, litI(-1));
const addN = (a, b) => typed(nTy, new PrimOp(new Op2(new OpNumberNum(OpAdd.value), a, b)));
const gtI = (a, b) => typed(bTy, new PrimOp(new Op2(new OpIntOrd(OpGt.value), a, b)));
const eqI = (a, b) => typed(bTy, new PrimOp(new Op2(new OpIntOrd(OpEq.value), a, b)));
const eqS = (a, b) => typed(bTy, new PrimOp(new Op2(new OpStringOrd(OpEq.value), a, b)));
const catS = (a, b) => typed(sTy, new PrimOp(new Op2(OpStringAppend.value, a, b)));
const isTag = (mod, c, e) => typed(bTy, new PrimOp(new Op1(new OpIsTag(q(mod, c)), e)));
const ctorField = (mod, tName, cName, idx, t, e) =>
  typed(t, new Accessor(e, new GetCtorField(q(mod, cName), 'SumType', tName, cName, 'value' + idx, idx)));

const justExpr = (t, val) =>
  typed(maybeOf(t), new CtorSaturated(q('Data.Maybe', 'Just'), 'SumType', 'Maybe', 'Just', [new Tuple('value0', val)]));
const nothingVar = t => typed(maybeOf(t), new Var(q('Data.Maybe', 'Nothing')));
const tupleExpr = (aTy, bTy2, a, b) =>
  typed(tupleOf(aTy, bTy2), new CtorSaturated(q('Data.Tuple', 'Tuple'), 'ProductType', 'Tuple', 'Tuple', [
    new Tuple('value0', a),
    new Tuple('value1', b),
  ]));
const leftExpr = (lTy, rTy, val) =>
  typed(eitherOf(lTy, rTy), new CtorSaturated(q('Data.Either', 'Left'), 'SumType', 'Either', 'Left', [new Tuple('value0', val)]));
const rightExpr = (lTy, rTy, val) =>
  typed(eitherOf(lTy, rTy), new CtorSaturated(q('Data.Either', 'Right'), 'SumType', 'Either', 'Right', [new Tuple('value0', val)]));

// --- Provider module bindings ---

// 1. Cross-module 4-field UnboxedRecord (Bool, Int, String, Number with IEEE-754 edge cases)
const makeRec4 = typed(
  new Func([iTy, nTy, sTy, bTy], rec4Ty),
  new Abs([param('n', 0), param('x', 1), param('s', 2), param('ok', 3)],
    typed(rec4Ty, new Lit(new LitRecord([
      new Prop('active', loc(bTy, 'ok', 3)),
      new Prop('count', addI(loc(iTy, 'n', 0), litI(1))),
      new Prop('label', catS(loc(sTy, 's', 2), litS('!'))),
      new Prop('score', loc(nTy, 'x', 1)),
    ]))),
  ),
);

// 2. Cross-module 1-field UnboxedRecord holding an ADT
const makeRec1 = typed(
  new Func([iTy], rec1Ty),
  new Abs([param('n', 10)],
    new Branch([
      new Pair(gtI(loc(iTy, 'n', 10), litI(0)),
        typed(rec1Ty, new Lit(new LitRecord([
          new Prop('tag', typed(tagTy, new CtorSaturated(q(P, 'TagInt'), 'SumType', 'Tag', 'TagInt', [new Tuple('value0', loc(iTy, 'n', 10))]))),
        ])))),
    ], typed(rec1Ty, new Lit(new LitRecord([
      new Prop('tag', typed(tagTy, new CtorSaturated(q(P, 'TagEmpty'), 'SumType', 'Tag', 'TagEmpty', []))),
    ])))),
  ),
);

// 3. Cross-module UnboxedMaybe that ALSO qualifies for local __vborrow on `cfg`!
//    Ensures `fn Provider_pickWithVborrow__unboxed(cfg: &Value, ...)` stays untouched
//    while `pub fn Provider_pickWithVborrow__xunboxed(cfg: Value, ...)` bridges cleanly.
const pickWithVborrow = typed(
  new Func([cfgTy, iTy, nTy], maybeOf(nTy)),
  new Abs([param('cfg', 20), param('k', 21), param('x', 22)],
    new Branch([
      new Pair(gtI(loc(iTy, 'k', 21), getProp(iTy, loc(cfgTy, 'cfg', 20), 'limit')),
        justExpr(nTy, addN(loc(nTy, 'x', 22), getProp(nTy, loc(cfgTy, 'cfg', 20), 'delta')))),
    ], nothingVar(nTy)),
  ),
);

// Local caller of pickWithVborrow so computeValBorrowFns activates on it
const localUsePick = typed(
  new Func([cfgTy, iTy, nTy], nTy),
  new Abs([param('cfg', 30), param('k', 31), param('x', 32)],
    new Let(new Just('m'), 33,
      typed(maybeOf(nTy), new App(v(null, 'pickWithVborrow'), [loc(cfgTy, 'cfg', 30), loc(iTy, 'k', 31), loc(nTy, 'x', 32)])),
      new Branch([
        new Pair(isTag('Data.Maybe', 'Just', loc(maybeOf(nTy), 'm', 33)),
          ctorField('Data.Maybe', 'Maybe', 'Just', 0, nTy, loc(maybeOf(nTy), 'm', 33))),
      ], litN(-1.0)),
    ),
  ),
);

// 4. Cross-module UnboxedTuple combined with &str (__sborrow) parameter!
const pairFromBorrowedStr = typed(
  new Func([sTy, iTy], tupleOf(bTy, iTy)),
  new Abs([param('s', 40), param('n', 41)],
    tupleExpr(bTy, iTy, eqS(loc(sTy, 's', 40), litS('hit')), addI(loc(iTy, 'n', 41), litI(5))),
  ),
);

// 5. Cross-module UnboxedEither (Left String / Right Number)
const classifyEither = typed(
  new Func([iTy, nTy], eitherOf(sTy, nTy)),
  new Abs([param('k', 50), param('x', 51)],
    new Branch([
      new Pair(eqI(loc(iTy, 'k', 50), litI(0)), leftExpr(sTy, nTy, litS('zero'))),
    ], rightExpr(sTy, nTy, loc(nTy, 'x', 51))),
  ),
);

// 6. Cross-module UnboxedStrArray (`LetRec` snoc string loop returning `InlineStrArray`)
const buildStrs = typed(
  new Func([iTy, sTy], new ArrTy(sTy)),
  new Abs([param('n', 60), param('s', 61)],
    new LetRec(62, [
      new Tuple('go',
        new Abs([param('k', 63), param('acc', 64)],
          new Branch([
            new Pair(eqI(loc(iTy, 'k', 63), litI(0)), loc(new ArrTy(sTy), 'acc', 64)),
          ], new App(loc(anyTy, 'go', 62), [
            subI(loc(iTy, 'k', 63), litI(1)),
            typed(new ArrTy(sTy), new App(v('Data.Array', 'snoc'), [
              loc(new ArrTy(sTy), 'acc', 64),
              loc(sTy, 's', 61),
            ])),
          ])),
        ),
      ),
    ], new App(loc(anyTy, 'go', 62), [loc(iTy, 'n', 60), typed(new ArrTy(sTy), new Lit(new LitArray([])))])),
  ),
);

// --- Consumer module bindings ---

const consumeRec4 = typed(
  new Func([iTy, nTy, sTy, bTy], nTy),
  new Abs([param('n', 100), param('x', 101), param('s', 102), param('ok', 103)],
    new Let(new Just('r'), 104,
      typed(rec4Ty, new App(v(P, 'makeRec4'), [loc(iTy, 'n', 100), loc(nTy, 'x', 101), loc(sTy, 's', 102), loc(bTy, 'ok', 103)])),
      new Branch([
        new Pair(getProp(bTy, loc(rec4Ty, 'r', 104), 'active'),
          new Branch([
            new Pair(eqS(getProp(sTy, loc(rec4Ty, 'r', 104), 'label'), litS('ok!')),
              getProp(nTy, loc(rec4Ty, 'r', 104), 'score')),
          ], litN(42.0))),
      ], litN(-99.0)),
    ),
  ),
);

const consumeRec1 = typed(
  new Func([iTy], iTy),
  new Abs([param('n', 110)],
    new Let(new Just('r'), 111,
      typed(rec1Ty, new App(v(P, 'makeRec1'), [loc(iTy, 'n', 110)])),
      new Let(new Just('t'), 112,
        getProp(tagTy, loc(rec1Ty, 'r', 111), 'tag'),
        new Branch([
          new Pair(isTag(P, 'TagInt', loc(tagTy, 't', 112)),
            ctorField(P, 'Tag', 'TagInt', 0, iTy, loc(tagTy, 't', 112))),
        ], litI(-1)),
      ),
    ),
  ),
);

const consumeMaybe = typed(
  new Func([cfgTy, iTy, nTy], nTy),
  new Abs([param('cfg', 120), param('k', 121), param('x', 122)],
    new Let(new Just('m'), 123,
      typed(maybeOf(nTy), new App(v(P, 'pickWithVborrow'), [loc(cfgTy, 'cfg', 120), loc(iTy, 'k', 121), loc(nTy, 'x', 122)])),
      new Branch([
        new Pair(isTag('Data.Maybe', 'Just', loc(maybeOf(nTy), 'm', 123)),
          ctorField('Data.Maybe', 'Maybe', 'Just', 0, nTy, loc(maybeOf(nTy), 'm', 123))),
      ], litN(-7.5)),
    ),
  ),
);

const consumeTupleStr = typed(
  new Func([sTy, iTy], iTy),
  new Abs([param('s', 130), param('n', 131)],
    new Let(new Just('t'), 132,
      typed(tupleOf(bTy, iTy), new App(v(P, 'pairFromBorrowedStr'), [loc(sTy, 's', 130), loc(iTy, 'n', 131)])),
      new Branch([
        new Pair(ctorField('Data.Tuple', 'Tuple', 'Tuple', 0, bTy, loc(tupleOf(bTy, iTy), 't', 132)),
          addI(ctorField('Data.Tuple', 'Tuple', 'Tuple', 1, iTy, loc(tupleOf(bTy, iTy), 't', 132)), litI(100))),
      ], ctorField('Data.Tuple', 'Tuple', 'Tuple', 1, iTy, loc(tupleOf(bTy, iTy), 't', 132))),
    ),
  ),
);

const consumeEither = typed(
  new Func([iTy, nTy], nTy),
  new Abs([param('k', 140), param('x', 141)],
    new Let(new Just('e'), 142,
      typed(eitherOf(sTy, nTy), new App(v(P, 'classifyEither'), [loc(iTy, 'k', 140), loc(nTy, 'x', 141)])),
      new Branch([
        new Pair(isTag('Data.Either', 'Right', loc(eitherOf(sTy, nTy), 'e', 142)),
          ctorField('Data.Either', 'Either', 'Right', 0, nTy, loc(eitherOf(sTy, nTy), 'e', 142))),
      ], litN(-2.25)),
    ),
  ),
);

const consumeStrs = typed(
  new Func([iTy, sTy], iTy),
  new Abs([param('n', 150), param('s', 151)],
    new Let(new Just('xs'), 152,
      typed(new ArrTy(sTy), new App(v(P, 'buildStrs'), [loc(iTy, 'n', 150), loc(sTy, 's', 151)])),
      typed(iTy, new PrimOp(new Op1(OpArrayLength.value, loc(new ArrTy(sTy), 'xs', 152)))),
    ),
  ),
);

// Map.pop calls (Int, String, Number, custom Ord)
const popIntMap = typed(
  new Func([iTy, mapTy], maybeOf(tupleOf(anyTy, mapTy))),
  new Abs([param('k', 160), param('m', 161)],
    typed(maybeOf(tupleOf(anyTy, mapTy)), new App(v('Data.Map.Internal', 'pop'), [
      v('Data.Ord', 'ordInt'), loc(iTy, 'k', 160), loc(mapTy, 'm', 161),
    ])),
  ),
);
const popStrMap = typed(
  new Func([sTy, mapTy], maybeOf(tupleOf(anyTy, mapTy))),
  new Abs([param('k', 162), param('m', 163)],
    typed(maybeOf(tupleOf(anyTy, mapTy)), new App(v('Data.Map.Internal', 'pop'), [
      v('Data.Ord', 'ordString'), loc(sTy, 'k', 162), loc(mapTy, 'm', 163),
    ])),
  ),
);
const popNumMap = typed(
  new Func([nTy, mapTy], maybeOf(tupleOf(anyTy, mapTy))),
  new Abs([param('k', 164), param('m', 165)],
    typed(maybeOf(tupleOf(anyTy, mapTy)), new App(v('Data.Map.Internal', 'pop'), [
      v('Data.Ord', 'ordNumber'), loc(nTy, 'k', 164), loc(mapTy, 'm', 165),
    ])),
  ),
);
const popOrdMap = typed(
  new Func([ordTy, anyTy, mapTy], maybeOf(tupleOf(anyTy, mapTy))),
  new Abs([param('ord', 166), param('k', 167), param('m', 168)],
    typed(maybeOf(tupleOf(anyTy, mapTy)), new App(v('Data.Map.Internal', 'pop'), [
      loc(ordTy, 'ord', 166), loc(anyTy, 'k', 167), loc(mapTy, 'm', 168),
    ])),
  ),
);

const providerExports = [
  'TagEmpty', 'TagInt', 'makeRec4', 'makeRec1', 'pickWithVborrow', 'localUsePick',
  'pairFromBorrowedStr', 'classifyEither', 'buildStrs',
];
const consumerExports = [
  'consumeRec4', 'consumeRec1', 'consumeMaybe', 'consumeTupleStr',
  'consumeEither', 'consumeStrs', 'popIntMap', 'popStrMap', 'popNumMap', 'popOrdMap',
];

const arities = mapFromFoldable(ordString)(foldableArray)([
  new Tuple('Data_Maybe_Just', new Func([anyTy], maybeOf(anyTy))),
  new Tuple('Data_Maybe_Nothing', maybeOf(anyTy)),
  new Tuple('Data_Tuple_Tuple', new Func([anyTy, anyTy], tupleOf(anyTy, anyTy))),
  new Tuple('Data_Either_Left', new Func([anyTy], eitherOf(anyTy, anyTy))),
  new Tuple('Data_Either_Right', new Func([anyTy], eitherOf(anyTy, anyTy))),
  new Tuple('Data_Array_snoc', new Func([new ArrTy(anyTy), anyTy], new ArrTy(anyTy))),
  new Tuple('Data_Array_length', new Func([new ArrTy(anyTy)], iTy)),
  new Tuple('Data_Ord_ordInt', ordTy),
  new Tuple('Data_Ord_ordString', ordTy),
  new Tuple('Data_Ord_ordNumber', ordTy),
  new Tuple('Data_Map_Internal_Node', new Func([iTy, iTy, anyTy, anyTy, mapTy, mapTy], mapTy)),
  new Tuple('Data_Map_Internal_pop', new Func([ordTy, anyTy, mapTy], maybeOf(tupleOf(anyTy, mapTy)))),
  new Tuple(`${P}_TagInt`, new Func([iTy], tagTy)),
  new Tuple(`${P}_TagEmpty`, tagTy),
  new Tuple(`${P}_makeRec4`, new Func([iTy, nTy, sTy, bTy], rec4Ty)),
  new Tuple(`${P}_makeRec1`, new Func([iTy], rec1Ty)),
  new Tuple(`${P}_pickWithVborrow`, new Func([cfgTy, iTy, nTy], maybeOf(nTy))),
  new Tuple(`${P}_localUsePick`, new Func([cfgTy, iTy, nTy], nTy)),
  new Tuple(`${P}_pairFromBorrowedStr`, new Func([sTy, iTy], tupleOf(bTy, iTy))),
  new Tuple(`${P}_classifyEither`, new Func([iTy, nTy], eitherOf(sTy, nTy))),
  new Tuple(`${P}_buildStrs`, new Func([iTy, sTy], new ArrTy(sTy))),
  new Tuple(`${C}_consumeRec4`, new Func([iTy, nTy, sTy, bTy], nTy)),
  new Tuple(`${C}_consumeRec1`, new Func([iTy], iTy)),
  new Tuple(`${C}_consumeMaybe`, new Func([cfgTy, iTy, nTy], nTy)),
  new Tuple(`${C}_consumeTupleStr`, new Func([sTy, iTy], iTy)),
  new Tuple(`${C}_consumeEither`, new Func([iTy, nTy], nTy)),
  new Tuple(`${C}_consumeStrs`, new Func([iTy, sTy], iTy)),
  new Tuple(`${C}_popIntMap`, new Func([iTy, mapTy], maybeOf(tupleOf(anyTy, mapTy)))),
  new Tuple(`${C}_popStrMap`, new Func([sTy, mapTy], maybeOf(tupleOf(anyTy, mapTy)))),
  new Tuple(`${C}_popNumMap`, new Func([nTy, mapTy], maybeOf(tupleOf(anyTy, mapTy)))),
  new Tuple(`${C}_popOrdMap`, new Func([ordTy, anyTy, mapTy], maybeOf(tupleOf(anyTy, mapTy)))),
]);

const providerCoreFn = {
  name: P,
  exports: providerExports,
  dataDecls: [
    {
      name: 'Tag',
      vars: [],
      typeArgs: [],
      constructors: [
        { name: 'TagEmpty', fields: [] },
        { name: 'TagInt', fields: [iTy] },
      ],
    },
  ],
  classDecls: [],
  foreign: emptyMap,
};
const providerBackend = {
  name: P,
  dataDecls: providerCoreFn.dataDecls,
  foreign: emptyMap,
  bindings: [
    { recursive: false, bindings: [new Tuple('makeRec4', makeRec4)] },
    { recursive: false, bindings: [new Tuple('makeRec1', makeRec1)] },
    { recursive: false, bindings: [new Tuple('pickWithVborrow', pickWithVborrow)] },
    { recursive: false, bindings: [new Tuple('localUsePick', localUsePick)] },
    { recursive: false, bindings: [new Tuple('pairFromBorrowedStr', pairFromBorrowedStr)] },
    { recursive: false, bindings: [new Tuple('classifyEither', classifyEither)] },
    { recursive: false, bindings: [new Tuple('buildStrs', buildStrs)] },
  ],
};

const consumerCoreFn = {
  name: C,
  exports: consumerExports,
  dataDecls: [],
  classDecls: [],
  foreign: emptyMap,
};
const consumerBackend = {
  name: C,
  dataDecls: [],
  foreign: emptyMap,
  bindings: [
    { recursive: false, bindings: [new Tuple('consumeRec4', consumeRec4)] },
    { recursive: false, bindings: [new Tuple('consumeRec1', consumeRec1)] },
    { recursive: false, bindings: [new Tuple('consumeMaybe', consumeMaybe)] },
    { recursive: false, bindings: [new Tuple('consumeTupleStr', consumeTupleStr)] },
    { recursive: false, bindings: [new Tuple('consumeEither', consumeEither)] },
    { recursive: false, bindings: [new Tuple('consumeStrs', consumeStrs)] },
    { recursive: false, bindings: [new Tuple('popIntMap', popIntMap)] },
    { recursive: false, bindings: [new Tuple('popStrMap', popStrMap)] },
    { recursive: false, bindings: [new Tuple('popNumMap', popNumMap)] },
    { recursive: false, bindings: [new Tuple('popOrdMap', popOrdMap)] },
  ],
};

function generateModules(threaded) {
  const valueEnums = emptySet;
  const globalClassFields = emptyMap;
  const provStrBorrows = computeModuleStrBorrowFns(arities)(globalClassFields)(emptyMap)(providerCoreFn)(providerBackend);
  const provUnboxed = computeModuleUnboxedRetFns(emptyMap)(valueEnums)(arities)(globalClassFields)(emptyMap)(emptyMap)(providerCoreFn)(providerBackend);
  const knownShapes = setFromFoldable(foldableArray)(ordString)([
    'active,count,label,score',
    'tag',
    'delta,limit',
  ]);
  const makeOpts = (exportsList, extStrBorrows) => ({
    threaded,
    moduleValues: emptySet,
    moduleExports: setFromFoldable(foldableArray)(ordString)(exportsList),
    fieldRenames: emptyMap,
    knownRecordShapes: knownShapes,
    jsonSchemas: false,
    jsonLayouts: false,
    jsonArrays: false,
    uncurriedFns: emptySet,
    externalStrBorrowFns: extStrBorrows,
  });
  const provRs = codegenModuleWithCross(false)(false)(false)(true)(emptySet)(emptyMap)(emptyMap)(emptyMap)(emptyMap)(
    makeOpts(providerExports, emptyMap),
  )(valueEnums)(arities)(globalClassFields)(providerCoreFn)(providerBackend);
  const consRs = codegenModuleWithCross(false)(false)(false)(true)(emptySet)(emptyMap)(emptyMap)(provUnboxed)(emptyMap)(
    makeOpts(consumerExports, provStrBorrows),
  )(valueEnums)(arities)(globalClassFields)(consumerCoreFn)(consumerBackend);
  return { provRs, consRs };
}

test('cross-module __xunboxed and Map.pop structural codegen assertions', () => {
  const { provRs, consRs } = generateModules(false);
  // Provider emits pub __xunboxed for all 6 exported unboxed-return functions
  for (const fn of ['makeRec4', 'makeRec1', 'pickWithVborrow', 'pairFromBorrowedStr', 'classifyEither', 'buildStrs']) {
    assert.ok(provRs.includes(`pub fn ${P}_${fn}__xunboxed(`), `expected pub fn ${P}_${fn}__xunboxed in Provider:\n${provRs}`);
  }
  // Provider preserves private __vborrow on pickWithVborrow__unboxed alongside pub __xunboxed
  assert.match(provRs, /fn Provider_pickWithVborrow__unboxed\([^)]*: &crate::UnknownType/);
  // Provider emits &str parameter on pairFromBorrowedStr__xunboxed
  assert.match(provRs, /pub fn Provider_pairFromBorrowedStr__xunboxed\(mut purs_local_40: &str, mut purs_local_41: i64\) -> \(bool, i64\)/);
  // Consumer calls __xunboxed directly across modules
  for (const fn of ['makeRec4', 'makeRec1', 'pickWithVborrow', 'pairFromBorrowedStr', 'classifyEither', 'buildStrs']) {
    assert.ok(consRs.includes(`${P}_${fn}__xunboxed(`), `expected Consumer to call ${P}_${fn}__xunboxed:\n${consRs}`);
  }
  // Consumer emits native Map.pop intrinsics
  assert.ok(consRs.includes('__purust_map_pop_int('), 'expected native __purust_map_pop_int');
  assert.ok(consRs.includes('__purust_map_pop_str('), 'expected native __purust_map_pop_str');
  assert.ok(consRs.includes('__purust_map_pop_by('), 'expected native __purust_map_pop_by');
});

function buildAndRun(threaded) {
  const runtime = fileURLToPath(new URL('../../runtime/perceus_ptr/src/lib.rs', import.meta.url));
  const rc = threaded ? 'std::sync::Arc' : 'std::rc::Rc';
  const { provRs, consRs } = generateModules(threaded);
  const knownShapes = setFromFoldable(foldableArray)(ordString)([
    'active,count,label,score',
    'tag',
    'delta,limit',
  ]);
  const preludeRaw = codegenPrelude(knownShapes);
  const prelude = threaded ? threadedPrelude(preludeRaw) : preludeRaw;
  const provSrc = (threaded ? threadedRust(provRs) : provRs).replace(/crate::Tag/g, 'Tag');
  const consSrc = threaded ? threadedRust(consRs) : consRs;
  const mapMod = threaded ? threadedRust(emitMapRuntimeHelpers) : emitMapRuntimeHelpers;

  const src = `
#![allow(warnings)]
${prelude}
extern crate self as purust_core;
#[path = ${JSON.stringify(runtime)}] mod perceus_ptr;

#[allow(non_snake_case)]
pub mod Purs_Data_Ordering {
    #[derive(Clone, Copy, Debug, PartialEq, Eq)]
    pub enum Ordering { LT, EQ, GT }
    impl purust_core::PurustFreeze for Ordering {}
}
#[allow(non_snake_case)]
pub mod Purs_Data_Ord {
    use super::Purs_Data_Ordering::Ordering;
    #[derive(Clone)]
    pub struct Ord {
        pub compare: purust_core::Func2<crate::UnknownType, crate::UnknownType, Ordering>,
    }
    fn cmp_int(a: crate::UnknownType, b: crate::UnknownType) -> Ordering {
        match a.unwrap_int().cmp(&b.unwrap_int()) {
            std::cmp::Ordering::Less => Ordering::LT,
            std::cmp::Ordering::Equal => Ordering::EQ,
            std::cmp::Ordering::Greater => Ordering::GT,
        }
    }
    fn cmp_str(a: crate::UnknownType, b: crate::UnknownType) -> Ordering {
        match a.unwrap_string_ref().cmp(b.unwrap_string_ref()) {
            std::cmp::Ordering::Less => Ordering::LT,
            std::cmp::Ordering::Equal => Ordering::EQ,
            std::cmp::Ordering::Greater => Ordering::GT,
        }
    }
    fn cmp_num(a: crate::UnknownType, b: crate::UnknownType) -> Ordering {
        let x = a.unwrap_number();
        let y = b.unwrap_number();
        if x < y { Ordering::LT } else if x > y { Ordering::GT } else { Ordering::EQ }
    }
    pub fn Data_Ord_ordInt() -> ${rc}<Ord> { ${rc}::new(Ord { compare: purust_core::Func2::Static(cmp_int) }) }
    pub fn Data_Ord_ordString() -> ${rc}<Ord> { ${rc}::new(Ord { compare: purust_core::Func2::Static(cmp_str) }) }
    pub fn Data_Ord_ordNumber() -> ${rc}<Ord> { ${rc}::new(Ord { compare: purust_core::Func2::Static(cmp_num) }) }
}
#[allow(non_snake_case)]
pub mod Purs_Data_Maybe {
    #[derive(Clone)]
    pub enum Maybe { Nothing, Just(purust_core::Value) }
    impl Maybe {
        #[inline]
        pub fn __purust_ctor_Nothing() -> ${rc}<Maybe> { ${rc}::new(Maybe::Nothing) }
    }
    impl purust_core::PurustFreeze for Maybe {}
    purust_core::purust_impl_adt!(Maybe);
    pub fn Data_Maybe_Nothing() -> ${rc}<Maybe> { Maybe::__purust_ctor_Nothing() }
}
#[allow(non_snake_case)]
pub mod Purs_Data_Tuple {
    #[derive(Clone)]
    pub enum Tuple { Tuple(purust_core::Value, purust_core::Value) }
    impl purust_core::PurustFreeze for Tuple {}
    purust_core::purust_impl_adt!(Tuple);
}
#[allow(non_snake_case)]
pub mod Purs_Data_Either {
    #[derive(Clone)]
    pub enum Either { Left(purust_core::Value), Right(purust_core::Value) }
    impl purust_core::PurustFreeze for Either {}
    purust_core::purust_impl_adt!(Either);
}
#[allow(non_snake_case)]
pub mod Purs_Data_Array {
    pub fn Data_Array_snoc(arr: crate::UnknownType, x: crate::UnknownType) -> crate::UnknownType {
        let mut v: Vec<crate::UnknownType> = arr.array_iter().collect();
        v.push(x);
        crate::mk_array(v)
    }
}
#[allow(non_snake_case)]
pub mod Purs_Data_Map_Internal {
    use super::{Purs_Data_Maybe, Purs_Data_Tuple, Purs_Data_Ordering, Purs_Data_Ord};
    pub type UnknownType = crate::UnknownType;
    pub use crate::{mk_int, mk_bool, mk_unit, mk_array, mk_string};
    #[derive(Clone)]
    pub enum Map {
        Leaf,
        Node(i64, i64, crate::UnknownType, crate::UnknownType, ${rc}<Map>, ${rc}<Map>),
        IntWin(Box<__PurustDenseIntWin>),
        IntTree(__PurustCowBTree<i64>),
        PairTree(Box<__PurustPairMap>),
        StrTree(__PurustStrBTree),
        FlatStr(Vec<(crate::UnknownType, crate::UnknownType)>),
        FlatStr7(Vec<(u64, crate::UnknownType)>),
        FlatStr7Int(Vec<(u64, i64)>),
    }
    ${mapMod.replace(/std::rc::Rc/g, rc).replace(/crate::Map/g, 'Map')}
    purust_core::purust_impl_adt!(Map);
}
#[allow(non_snake_case)]
pub mod Purs_Provider {
    use super::{Purs_Data_Maybe, Purs_Data_Tuple, Purs_Data_Either, Purs_Data_Array};
    pub type UnknownType = crate::UnknownType;
    pub use crate::{mk_int, mk_number, mk_bool, mk_unit, mk_array, mk_string, Record_active_count_label_score, Record_tag, Record_delta_limit};
    ${provSrc}
}
pub use Purs_Data_Maybe::*;
pub use Purs_Data_Tuple::*;
pub use Purs_Data_Either::*;
pub use Purs_Data_Array::*;
pub use Purs_Data_Map_Internal::*;
pub use Purs_Provider::*;

${consSrc}

fn mk_cfg(limit: i64, delta: f64) -> purust_core::Value {
    purust_core::Record_delta_limit::into_value(purust_core::Record_delta_limit {
        delta: Some(crate::mk_number(delta)),
        limit: Some(crate::mk_int(limit)),
    })
}

fn unwrap_pop(m: ${rc}<Purs_Data_Maybe::Maybe>) -> Option<(purust_core::Value, ${rc}<Purs_Data_Map_Internal::Map>)> {
    match m.as_ref() {
        Purs_Data_Maybe::Maybe::Nothing => None,
        Purs_Data_Maybe::Maybe::Just(v) => {
            let tup = v.unwrap_class::<Purs_Data_Tuple::Tuple>();
            let Purs_Data_Tuple::Tuple::Tuple(val, rest) = tup;
            Some((val.clone(), rest.unwrap_class_shared::<Purs_Data_Map_Internal::Map>()))
        }
    }
}

fn main() {
    // 1. Cross-module 4-field UnboxedRecord (NaN, -0.0, +Inf, -Inf, Bool, String)
    let r_nan = ${C}_consumeRec4(1, f64::NAN, purust_core::PursString::from_str_slice("ok"), true);
    assert!(r_nan.is_nan());
    let r_negz = ${C}_consumeRec4(1, -0.0, purust_core::PursString::from_str_slice("ok"), true);
    assert!(r_negz == 0.0 && r_negz.is_sign_negative());
    let r_inf = ${C}_consumeRec4(1, f64::INFINITY, purust_core::PursString::from_str_slice("ok"), true);
    assert!(r_inf.is_infinite() && r_inf.is_sign_positive());
    let r_ninf = ${C}_consumeRec4(1, f64::NEG_INFINITY, purust_core::PursString::from_str_slice("ok"), true);
    assert!(r_ninf.is_infinite() && r_ninf.is_sign_negative());
    assert_eq!(${C}_consumeRec4(1, 3.5, purust_core::PursString::from_str_slice("nope"), true), 42.0);
    assert_eq!(${C}_consumeRec4(1, 3.5, purust_core::PursString::from_str_slice("ok"), false), -99.0);

    // 2. Cross-module 1-field UnboxedRecord holding ADT
    assert_eq!(${C}_consumeRec1(77), 77);
    assert_eq!(${C}_consumeRec1(0), -1);

    // 3. Cross-module UnboxedMaybe + local __vborrow coexistence
    let cfg = mk_cfg(10, 0.5);
    assert_eq!(${C}_consumeMaybe(cfg.clone(), 11, 2.0), 2.5);
    assert_eq!(${C}_consumeMaybe(cfg.clone(), 5, 2.0), -7.5);
    assert!(${C}_consumeMaybe(cfg.clone(), 20, f64::NAN).is_nan());
    assert_eq!(Purs_Provider::Provider_localUsePick(cfg.clone(), 11, 2.0), 2.5);
    assert_eq!(Purs_Provider::Provider_localUsePick(cfg, 5, 2.0), -1.0);

    // 4. Cross-module UnboxedTuple + &str (__sborrow)
    assert_eq!(${C}_consumeTupleStr(purust_core::PursString::from_str_slice("hit"), 7), 112);
    assert_eq!(${C}_consumeTupleStr(purust_core::PursString::from_str_slice("miss"), 7), 12);

    // 5. Cross-module UnboxedEither
    assert_eq!(${C}_consumeEither(0, 9.0), -2.25);
    let e_negz = ${C}_consumeEither(1, -0.0);
    assert!(e_negz == 0.0 && e_negz.is_sign_negative());
    assert!(${C}_consumeEither(1, f64::NAN).is_nan());

    // 6. Cross-module UnboxedStrArray
    assert_eq!(${C}_consumeStrs(3, purust_core::PursString::from_str_slice("alpha")), 3);
    assert_eq!(${C}_consumeStrs(0, purust_core::PursString::from_str_slice("alpha")), 0);

    // 7. Native Data.Map.Internal.pop on Int keys (IntWin + IntTree > 64 entries, unique & shared COW)
    let mut mi = ${rc}::new(Purs_Data_Map_Internal::Map::Leaf);
    for i in 0..80_i64 {
        mi = Purs_Data_Map_Internal::__purust_map_insert_int(i * 3, crate::mk_int(i * 10), mi);
    }
    let mi_snap = mi.clone();
    assert!(unwrap_pop(${C}_popIntMap(999, mi.clone())).is_none());
    let (v1, mi_after_cow) = unwrap_pop(${C}_popIntMap(30, mi.clone())).expect("pop 30 COW");
    assert_eq!(v1.unwrap_int(), 100);
    assert_eq!(Purs_Data_Map_Internal::__purust_map_sz(mi_after_cow.as_ref()), 79);
    // Original snapshot still intact (COW safety)
    assert_eq!(Purs_Data_Map_Internal::__purust_map_sz(mi_snap.as_ref()), 80);
    assert!(unwrap_pop(${C}_popIntMap(30, mi_after_cow.clone())).is_none());
    // Unique-ref in-place pop
    let (v2, mi_after_uniq) = unwrap_pop(${C}_popIntMap(0, mi_after_cow)).expect("pop 0 unique");
    assert_eq!(v2.unwrap_int(), 0);
    assert_eq!(Purs_Data_Map_Internal::__purust_map_sz(mi_after_uniq.as_ref()), 78);

    // 8. Native Data.Map.Internal.pop on String keys:
    //    (a) FlatStr7Int (<=7 bytes, Int vals)
    let mut ms7i = ${rc}::new(Purs_Data_Map_Internal::Map::Leaf);
    for (k, val) in [("a", 1), ("bc", 2), ("xyz", 3)] {
        ms7i = Purs_Data_Map_Internal::__purust_map_insert_str(k, crate::mk_int(val), ms7i);
    }
    let ms7i_snap = ms7i.clone();
    assert!(unwrap_pop(${C}_popStrMap(purust_core::PursString::from_str_slice("zzz"), ms7i.clone())).is_none());
    assert!(unwrap_pop(${C}_popStrMap(purust_core::PursString::from_str_slice("toolongkey"), ms7i.clone())).is_none());
    let (sv1, ms7i_cow) = unwrap_pop(${C}_popStrMap(purust_core::PursString::from_str_slice("bc"), ms7i)).expect("pop bc COW");
    assert_eq!(sv1.unwrap_int(), 2);
    assert_eq!(Purs_Data_Map_Internal::__purust_map_sz(ms7i_cow.as_ref()), 2);
    assert_eq!(Purs_Data_Map_Internal::__purust_map_sz(ms7i_snap.as_ref()), 3);
    let (sv2, ms7i_uniq) = unwrap_pop(${C}_popStrMap(purust_core::PursString::from_str_slice("a"), ms7i_cow)).expect("pop a uniq");
    assert_eq!(sv2.unwrap_int(), 1);
    assert_eq!(Purs_Data_Map_Internal::__purust_map_sz(ms7i_uniq.as_ref()), 1);

    //    (b) FlatStr7 (<=7 bytes, non-Int vals: Number) + FlatStr (>7 bytes)
    let mut ms_long = ${rc}::new(Purs_Data_Map_Internal::Map::Leaf);
    ms_long = Purs_Data_Map_Internal::__purust_map_insert_str("short", crate::mk_number(-0.0), ms_long);
    let (snz, ms_s7_rest) = unwrap_pop(${C}_popStrMap(purust_core::PursString::from_str_slice("short"), ms_long.clone())).expect("pop FlatStr7");
    assert!(snz.unwrap_number() == 0.0 && snz.unwrap_number().is_sign_negative());
    assert_eq!(Purs_Data_Map_Internal::__purust_map_sz(ms_s7_rest.as_ref()), 0);
    ms_long = Purs_Data_Map_Internal::__purust_map_insert_str("longer_key_1", crate::mk_string("v1"), ms_long);
    ms_long = Purs_Data_Map_Internal::__purust_map_insert_str("longer_key_2", crate::mk_string("v2"), ms_long);
    let ms_long_snap = ms_long.clone();
    let (sl1, ms_long_cow) = unwrap_pop(${C}_popStrMap(purust_core::PursString::from_str_slice("longer_key_1"), ms_long)).expect("pop FlatStr COW");
    assert_eq!(sl1.unwrap_string_ref(), "v1");
    assert_eq!(Purs_Data_Map_Internal::__purust_map_sz(ms_long_cow.as_ref()), 2);
    assert_eq!(Purs_Data_Map_Internal::__purust_map_sz(ms_long_snap.as_ref()), 3);

    //    (c) > 64 String keys (AVL fallback)
    let mut ms_big = ${rc}::new(Purs_Data_Map_Internal::Map::Leaf);
    for i in 0..75_i64 {
        let k = format!("key_{:03}_long", i);
        ms_big = Purs_Data_Map_Internal::__purust_map_insert_str(&k, crate::mk_int(i), ms_big);
    }
    let (sbv, ms_big_rest) = unwrap_pop(${C}_popStrMap(purust_core::PursString::from_str_slice("key_042_long"), ms_big)).expect("pop AVL str");
    assert_eq!(sbv.unwrap_int(), 42);
    assert_eq!(Purs_Data_Map_Internal::__purust_map_sz(ms_big_rest.as_ref()), 74);

    // 9. Native Data.Map.Internal.pop on Number keys (-Inf, -0.0, +Inf, finite) via ordNumber
    let ord_num = Purs_Data_Ord::Data_Ord_ordNumber();
    let cmp_num = Purs_Data_Map_Internal::__purust_map_ord_cmp(&ord_num);
    let mut mn = ${rc}::new(Purs_Data_Map_Internal::Map::Leaf);
    for (k, val) in [(f64::NEG_INFINITY, 1), (-0.0, 2), (2.5, 3), (f64::INFINITY, 4)] {
        mn = Purs_Data_Map_Internal::__purust_map_insert_by(&cmp_num, crate::mk_number(k), crate::mk_int(val), mn);
    }
    let mn_snap = mn.clone();
    assert!(unwrap_pop(${C}_popNumMap(99.0, mn.clone())).is_none());
    let (nv1, mn_rest) = unwrap_pop(${C}_popNumMap(0.0, mn)).expect("pop 0.0/-0.0");
    assert_eq!(nv1.unwrap_int(), 2);
    assert_eq!(Purs_Data_Map_Internal::__purust_map_sz(mn_rest.as_ref()), 3);
    assert_eq!(Purs_Data_Map_Internal::__purust_map_sz(mn_snap.as_ref()), 4);
    let (nv2, mn_rest2) = unwrap_pop(${C}_popNumMap(f64::NEG_INFINITY, mn_rest)).expect("pop -Inf");
    assert_eq!(nv2.unwrap_int(), 1);
    assert_eq!(Purs_Data_Map_Internal::__purust_map_sz(mn_rest2.as_ref()), 2);

    // 10. Native Data.Map.Internal.pop on custom Ord ADT keys (TagEmpty < TagInt n)
    let cmp_tag_fn = |a: crate::UnknownType, b: crate::UnknownType| -> Purs_Data_Ordering::Ordering {
        let ta = a.unwrap_class::<Purs_Provider::Tag>();
        let tb = b.unwrap_class::<Purs_Provider::Tag>();
        let rank = |t: &Purs_Provider::Tag| match t {
            Purs_Provider::Tag::TagEmpty => (0_i64, 0_i64),
            Purs_Provider::Tag::TagInt(n) => (1_i64, *n),
        };
        match rank(ta).cmp(&rank(tb)) {
            std::cmp::Ordering::Less => Purs_Data_Ordering::Ordering::LT,
            std::cmp::Ordering::Equal => Purs_Data_Ordering::Ordering::EQ,
            std::cmp::Ordering::Greater => Purs_Data_Ordering::Ordering::GT,
        }
    };
    let ord_tag = ${rc}::new(Purs_Data_Ord::Ord { compare: purust_core::Func2::Static(cmp_tag_fn) });
    let cmp_tag = Purs_Data_Map_Internal::__purust_map_ord_cmp(&ord_tag);
    let mk_tag_val = |t: Purs_Provider::Tag| purust_core::Value::box_shared(${rc}::new(t));
    let mut mt = ${rc}::new(Purs_Data_Map_Internal::Map::Leaf);
    mt = Purs_Data_Map_Internal::__purust_map_insert_by(&cmp_tag, mk_tag_val(Purs_Provider::Tag::TagEmpty), crate::mk_string("empty"), mt);
    mt = Purs_Data_Map_Internal::__purust_map_insert_by(&cmp_tag, mk_tag_val(Purs_Provider::Tag::TagInt(5)), crate::mk_string("five"), mt);
    mt = Purs_Data_Map_Internal::__purust_map_insert_by(&cmp_tag, mk_tag_val(Purs_Provider::Tag::TagInt(9)), crate::mk_string("nine"), mt);
    let mt_snap = mt.clone();
    assert!(unwrap_pop(${C}_popOrdMap(ord_tag.clone(), mk_tag_val(Purs_Provider::Tag::TagInt(7)), mt.clone())).is_none());
    let (tv1, mt_rest) = unwrap_pop(${C}_popOrdMap(ord_tag, mk_tag_val(Purs_Provider::Tag::TagInt(5)), mt)).expect("pop TagInt(5)");
    assert_eq!(tv1.unwrap_string_ref(), "five");
    assert_eq!(Purs_Data_Map_Internal::__purust_map_sz(mt_rest.as_ref()), 2);
    assert_eq!(Purs_Data_Map_Internal::__purust_map_sz(mt_snap.as_ref()), 3);

    println!("OK");
}
`;
  const dir = mkdtempSync(join(tmpdir(), `purust-xunboxed-pop-${threaded ? 'arc' : 'rc'}-`));
  try {
    const rsPath = join(dir, 'main.rs');
    const binPath = join(dir, 'main');
    writeFileSync(rsPath, src);
    const args = [rsPath, '-O', '--edition=2021', '-o', binPath];
    if (threaded) args.push('--cfg', 'feature="threaded"');
    const comp = spawnSync('rustc', args, { encoding: 'utf8' });
    assert.equal(comp.status, 0, `rustc failed:\n${comp.stderr}`);
    const run = spawnSync(binPath, [], { encoding: 'utf8' });
    assert.equal(run.status, 0, `binary failed:\n${run.stderr}`);
    assert.equal(run.stdout.trim(), 'OK');
  } finally {
    rmSync(dir, { recursive: true, force: true });
  }
}

test('cross-module __xunboxed and native Map.pop execute cleanly in Rc mode', () => {
  buildAndRun(false);
});

test('cross-module __xunboxed and native Map.pop execute cleanly in Arc (--threaded) mode', () => {
  buildAndRun(true);
});
