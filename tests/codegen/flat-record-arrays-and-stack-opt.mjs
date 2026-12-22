// Multi-type & IEEE-754 regression tests (Rc + Arc/--threaded) for Phase 14.2 general passes:
// 1. Flat contiguous typed record arrays (NativeArrayOwner::FlatRecords with inline FlatRecStorage,
//    preserving size_of::<Value>() == 24) across 1..5 field records: inline <=16B Copy records
//    AND >16B heap-boxed records (Vec4 32B, non-Copy Record with String + ADT + Boolean + Number + Int).
// 2. Perceus unique-owner in-place mutation vs shared copy-on-write on map and updateAt across
//    Int, Number (NaN/-0.0/+Inf/-Inf), String, and Record shapes, plus empty/1-elem/OOB/negative.
// 3. Polymorphic Array a operations on FlatRecords (len, index, slice, reverse, iter, unwrap_array, foldl).
// 4. Constant static-slice CAFs, inline constant record CAF, non-escaping local stack array promotion
//    ([T; K]), inline literal record-array indexing, unboxed closed-record let bindings,
//    FlatRecFns companions, and non-Copy record Update on directRecPtrVars.
import assert from 'node:assert/strict';
import test from 'node:test';
import { mkdtempSync, writeFileSync, rmSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { spawnSync } from 'node:child_process';
import { fileURLToPath } from 'node:url';
import { codegenModuleWithLayouts, codegenPreludeWithRenamesAndLayouts } from '../../output/Purust.CodeGen/index.js';
import { empty as emptyMap, fromFoldable as mapFromFoldable } from '../../output/Data.Map/index.js';
import { empty as emptySet, fromFoldable as setFromFoldable } from '../../output/Data.Set/index.js';
import { foldableArray } from '../../output/Data.Foldable/index.js';
import { ordString } from '../../output/Data.Ord/index.js';
import { Just, Nothing } from '../../output/Data.Maybe/index.js';
import { Tuple } from '../../output/Data.Tuple/index.js';
import {
  FieldBoolean, FieldInt, FieldNumber,
} from '../../output/Purust.Analysis.RecordLayouts/index.js';
import {
  ADT, Any, Array as Arr, Boolean as Bool, Func, Int, LitArray, LitBoolean, LitInt, LitNumber,
  LitRecord, LitString, Number as Num, Prop, Qualified, Record, Row, String as Str, TypeApp,
} from '../../output/PureScript.Backend.Optimizer.CoreFn/index.js';
import {
  Abs, Accessor, App, Branch, CtorSaturated, GetCtorField, GetProp, Let, Lit, Local,
  Op1, Op2, OpAdd, OpIntNum, OpIsTag, OpMultiply, OpNumberNum, Pair, PrimOp,
  Typed, UncurriedApp, Update, Var,
} from '../../output/PureScript.Backend.Optimizer.Syntax/index.js';
import { threadedPrelude, threadedRust } from '../../src/Purust/Threading.js';

const M = 'FlatRecSuite';
const iTy = Int.value;
const nTy = Num.value;
const sTy = Str.value;
const bTy = Bool.value;
const anyTy = Any.value;
const tagTy = new ADT('Tag', [M, 'Tag'], []);
const maybeOf = t => new TypeApp(new ADT('Maybe', ['Data.Maybe', 'Maybe'], []), [t]);

// 1-field inline (4B)
const rec1Ty = new Record(new Row([new Tuple('only', iTy)], Nothing.value));
// 2-field inline (8B)
const pairTy = new Record(new Row([new Tuple('hi', iTy), new Tuple('lo', iTy)], Nothing.value));
// 3-field inline (16B mixed Boolean/Number/Int)
const mixTy = new Record(new Row([
  new Tuple('active', bTy),
  new Tuple('energy', nTy),
  new Tuple('tag', iTy),
], Nothing.value));
// 4-field >16B (32B Vec4 all-Number)
const vec4Ty = new Record(new Row([
  new Tuple('w', nTy),
  new Tuple('x', nTy),
  new Tuple('y', nTy),
  new Tuple('z', nTy),
], Nothing.value));
// 5-field >16B non-Copy (ADT + Boolean + String + Number + Int)
const richTy = new Record(new Row([
  new Tuple('adt', tagTy),
  new Tuple('flag', bTy),
  new Tuple('label', sTy),
  new Tuple('score', nTy),
  new Tuple('step', iTy),
], Nothing.value));

const q = (name, mod = M) => new Qualified(mod === null ? Nothing.value : new Just(mod), name);
const typed = (t, e) => new Typed(t, e);
const p = (name, lvl) => new Tuple(new Just(name), lvl);
const loc = (t, name, lvl) => typed(t, new Local(new Just(name), lvl));
const litI = n => typed(iTy, new Lit(new LitInt(n)));
const litN = n => typed(nTy, new Lit(new LitNumber(n)));
const litS = s => typed(sTy, new Lit(new LitString(s)));
const litB = b => typed(bTy, new Lit(new LitBoolean(b)));
const addI = (a, b) => typed(iTy, new PrimOp(new Op2(new OpIntNum(OpAdd.value), a, b)));
const addN = (a, b) => typed(nTy, new PrimOp(new Op2(new OpNumberNum(OpAdd.value), a, b)));
const mulN = (a, b) => typed(nTy, new PrimOp(new Op2(new OpNumberNum(OpMultiply.value), a, b)));
const prop = (t, rec, k) => typed(t, new Accessor(rec, new GetProp(k)));
const mkTagA = n => typed(tagTy, new CtorSaturated(q('TagA'), 'ProductType', 'Tag', 'TagA', [new Tuple('value0', n)]));
const mkTagB = () => typed(tagTy, new CtorSaturated(q('TagB'), 'ProductType', 'Tag', 'TagB', []));

const arrayIndexImpl = (elTy, arr, idx) =>
  typed(maybeOf(elTy), new UncurriedApp(new Var(q('indexImpl', 'Data.Array')), [
    new Var(q('Just', 'Data.Maybe')),
    new Var(q('Nothing', 'Data.Maybe')),
    arr,
    idx,
  ]));

const fromMaybeIndex = (elTy, name, lvl, arr, idx, defExpr) =>
  new Let(new Just(name), lvl, arrayIndexImpl(elTy, arr, idx),
    typed(elTy, new Branch([
      new Pair(
        typed(bTy, new PrimOp(new Op1(new OpIsTag(q('Just', 'Data.Maybe')), loc(maybeOf(elTy), name, lvl)))),
        typed(elTy, new Accessor(loc(maybeOf(elTy), name, lvl), new GetCtorField(q('Just', 'Data.Maybe'), 'ProductType', 'Maybe', 'Just', 'value0', 0))),
      ),
    ], defExpr)));

// Constant inline record CAF & constant static-slice CAFs
const zeroPair = typed(pairTy, new Lit(new LitRecord([new Prop('hi', litI(0)), new Prop('lo', litI(0))])));
const zeroVec4 = typed(vec4Ty, new Lit(new LitRecord([
  new Prop('w', litN(0.0)), new Prop('x', litN(0.0)), new Prop('y', litN(0.0)), new Prop('z', litN(0.0)),
])));
const constInts = typed(new Arr(iTy), new Lit(new LitArray([litI(10), litI(20), litI(30), litI(40)])));
const constPairs = typed(new Arr(pairTy), new Lit(new LitArray([
  typed(pairTy, new Lit(new LitRecord([new Prop('hi', litI(1)), new Prop('lo', litI(2))]))),
  typed(pairTy, new Lit(new LitRecord([new Prop('hi', litI(3)), new Prop('lo', litI(4))]))),
  typed(pairTy, new Lit(new LitRecord([new Prop('hi', litI(5)), new Prop('lo', litI(6))]))),
])));

// FlatRecFns companions:
// 1. atPair :: Array Pair -> Int -> Pair
const atPair = typed(
  new Func([new Arr(pairTy), iTy], pairTy),
  new Abs([p('st', 0), p('i', 1)],
    fromMaybeIndex(pairTy, 'mb', 2, loc(new Arr(pairTy), 'st', 0), loc(iTy, 'i', 1), typed(pairTy, new Var(q('zeroPair')))),
  ),
);

// 2. addPair :: Pair -> Pair -> Pair
const addPair = typed(
  new Func([pairTy, pairTy], pairTy),
  new Abs([p('a', 10), p('b', 11)],
    typed(pairTy, new Lit(new LitRecord([
      new Prop('hi', addI(prop(iTy, loc(pairTy, 'a', 10), 'hi'), prop(iTy, loc(pairTy, 'b', 11), 'hi'))),
      new Prop('lo', addI(prop(iTy, loc(pairTy, 'a', 10), 'lo'), prop(iTy, loc(pairTy, 'b', 11), 'lo'))),
    ]))),
  ),
);

// 3. stepPairs :: Array Pair -> Array Pair
// Exercises top-level flat slice hoist, FlatRecFns, unboxed local closed-record let,
// stack [Record_hi_lo; 2] array, inline literal record-array match, ArrayBindArray -> PushFlatRec
const stepPairs = typed(
  new Func([new Arr(pairTy)], new Arr(pairTy)),
  new Abs([p('st', 20)],
    new Let(new Just('d0'), 21,
      typed(pairTy, new App(new Var(q('addPair')), [
        typed(pairTy, new App(new Var(q('atPair')), [loc(new Arr(pairTy), 'st', 20), litI(0)])),
        typed(pairTy, new App(new Var(q('atPair')), [loc(new Arr(pairTy), 'st', 20), litI(1)])),
      ])),
      new Let(new Just('d1'), 22,
        new Let(new Just('tmp'), 23,
          typed(pairTy, new App(new Var(q('atPair')), [loc(new Arr(pairTy), 'st', 20), litI(2)])),
          typed(pairTy, new Lit(new LitRecord([
            new Prop('hi', addI(prop(iTy, loc(pairTy, 'tmp', 23), 'hi'), litI(10))),
            new Prop('lo', addI(prop(iTy, loc(pairTy, 'tmp', 23), 'lo'), litI(20))),
          ]))),
        ),
        new Let(new Just('lut'), 24,
          typed(new Arr(pairTy), new Lit(new LitArray([loc(pairTy, 'd0', 21), loc(pairTy, 'd1', 22)]))),
          typed(new Arr(pairTy), new App(new Var(q('arrayBind', 'Control.Bind')), [
            typed(new Arr(iTy), new UncurriedApp(new Var(q('rangeImpl', 'Data.Array')), [litI(0), litI(2)])),
            typed(new Func([iTy], new Arr(pairTy)), new Abs([p('idx', 25)],
              new Let(new Just('picked'), 26,
                fromMaybeIndex(pairTy, 'mbL', 27, loc(new Arr(pairTy), 'lut', 24), loc(iTy, 'idx', 25), typed(pairTy, new Var(q('zeroPair')))),
                new Let(new Just('directLit'), 28,
                  fromMaybeIndex(pairTy, 'mbI', 29,
                    typed(new Arr(pairTy), new Lit(new LitArray([loc(pairTy, 'd0', 21), loc(pairTy, 'd1', 22)]))),
                    loc(iTy, 'idx', 25),
                    typed(pairTy, new Var(q('zeroPair'))),
                  ),
                  typed(new Arr(pairTy), new Lit(new LitArray([
                    typed(pairTy, new App(new Var(q('addPair')), [
                      typed(pairTy, new App(new Var(q('atPair')), [loc(new Arr(pairTy), 'st', 20), loc(iTy, 'idx', 25)])),
                      typed(pairTy, new App(new Var(q('addPair')), [loc(pairTy, 'picked', 26), loc(pairTy, 'directLit', 28)])),
                    ])),
                  ]))),
                ),
              ),
            )),
          ])),
        ),
      ),
    ),
  ),
);

// 4. >16B Vec4 flat map (Perceus unique reuse + shared copy) + IEEE-754 Numbers
const scaleVec4 = typed(
  new Func([nTy, new Arr(vec4Ty)], new Arr(vec4Ty)),
  new Abs([p('k', 40), p('xs', 41)],
    typed(new Arr(vec4Ty), new App(new Var(q('arrayMap', 'Data.Functor')), [
      typed(new Func([vec4Ty], vec4Ty), new Abs([p('v', 42)],
        typed(vec4Ty, new Lit(new LitRecord([
          new Prop('w', mulN(prop(nTy, loc(vec4Ty, 'v', 42), 'w'), loc(nTy, 'k', 40))),
          new Prop('x', addN(prop(nTy, loc(vec4Ty, 'v', 42), 'x'), loc(nTy, 'k', 40))),
          new Prop('y', mulN(prop(nTy, loc(vec4Ty, 'v', 42), 'y'), litN(0.5))),
          new Prop('z', prop(nTy, loc(vec4Ty, 'v', 42), 'z')),
        ]))),
      )),
      loc(new Arr(vec4Ty), 'xs', 41),
    ])),
  ),
);

// 5. >16B Vec4 FlatRecFn helper
const addVec4 = typed(
  new Func([vec4Ty, vec4Ty], vec4Ty),
  new Abs([p('a', 50), p('b', 51)],
    typed(vec4Ty, new Lit(new LitRecord([
      new Prop('w', addN(prop(nTy, loc(vec4Ty, 'a', 50), 'w'), prop(nTy, loc(vec4Ty, 'b', 51), 'w'))),
      new Prop('x', addN(prop(nTy, loc(vec4Ty, 'a', 50), 'x'), prop(nTy, loc(vec4Ty, 'b', 51), 'x'))),
      new Prop('y', addN(prop(nTy, loc(vec4Ty, 'a', 50), 'y'), prop(nTy, loc(vec4Ty, 'b', 51), 'y'))),
      new Prop('z', addN(prop(nTy, loc(vec4Ty, 'a', 50), 'z'), prop(nTy, loc(vec4Ty, 'b', 51), 'z'))),
    ]))),
  ),
);

// 6. >16B non-Copy Record (String + ADT + Boolean + Number + Int) flat map with record Update
const bumpRich = typed(
  new Func([iTy, new Arr(richTy)], new Arr(richTy)),
  new Abs([p('delta', 60), p('xs', 61)],
    typed(new Arr(richTy), new App(new Var(q('arrayMap', 'Data.Functor')), [
      typed(new Func([richTy], richTy), new Abs([p('r', 62)],
        typed(richTy, new Update(loc(richTy, 'r', 62), [
          new Prop('step', addI(prop(iTy, loc(richTy, 'r', 62), 'step'), loc(iTy, 'delta', 60))),
          new Prop('score', addN(prop(nTy, loc(richTy, 'r', 62), 'score'), litN(0.25))),
        ])),
      )),
      loc(new Arr(richTy), 'xs', 61),
    ])),
  ),
);

// 7. Build flat array of Rich records via LitArray
const mkRichArr = typed(
  new Func([sTy, nTy], new Arr(richTy)),
  new Abs([p('lbl', 70), p('sc', 71)],
    typed(new Arr(richTy), new Lit(new LitArray([
      typed(richTy, new Lit(new LitRecord([
        new Prop('adt', mkTagA(litI(7))),
        new Prop('flag', litB(true)),
        new Prop('label', loc(sTy, 'lbl', 70)),
        new Prop('score', loc(nTy, 'sc', 71)),
        new Prop('step', litI(1)),
      ]))),
      typed(richTy, new Lit(new LitRecord([
        new Prop('adt', mkTagB()),
        new Prop('flag', litB(false)),
        new Prop('label', litS('second')),
        new Prop('score', litN(-0.0)),
        new Prop('step', litI(2)),
      ]))),
    ]))),
  ),
);

// 8. Stack-promoted local Int literal array + constant CAF static slice read
const stackScalarIndex = typed(
  new Func([iTy], iTy),
  new Abs([p('k', 80)],
    new Let(new Just('localInts'), 81,
      typed(new Arr(iTy), new Lit(new LitArray([litI(100), litI(200), addI(loc(iTy, 'k', 80), litI(300))]))),
      addI(
        fromMaybeIndex(iTy, 'm1', 82, loc(new Arr(iTy), 'localInts', 81), loc(iTy, 'k', 80), litI(-1)),
        fromMaybeIndex(iTy, 'm2', 83, typed(new Arr(iTy), new Var(q('constInts'))), loc(iTy, 'k', 80), litI(-2)),
      ),
    ),
  ),
);

// 9. Mixed inline 16B record (Boolean/Number/Int) foldl over flat array
const sumMixEnergy = typed(
  new Func([new Arr(mixTy)], nTy),
  new Abs([p('xs', 90)],
    typed(nTy, new App(new Var(q('foldlArray', 'Data.Foldable')), [
      typed(new Func([nTy, mixTy], nTy), new Abs([p('acc', 91), p('el', 92)],
        typed(nTy, new Branch([
          new Pair(prop(bTy, loc(mixTy, 'el', 92), 'active'), addN(loc(nTy, 'acc', 91), prop(nTy, loc(mixTy, 'el', 92), 'energy'))),
        ], loc(nTy, 'acc', 91))),
      )),
      litN(0.0),
      loc(new Arr(mixTy), 'xs', 90),
    ])),
  ),
);

const mkMixArr = typed(
  new Func([nTy], new Arr(mixTy)),
  new Abs([p('e0', 100)],
    typed(new Arr(mixTy), new Lit(new LitArray([
      typed(mixTy, new Lit(new LitRecord([new Prop('active', litB(true)), new Prop('energy', loc(nTy, 'e0', 100)), new Prop('tag', litI(1))]))),
      typed(mixTy, new Lit(new LitRecord([new Prop('active', litB(false)), new Prop('energy', litN(999.0)), new Prop('tag', litI(2))]))),
      typed(mixTy, new Lit(new LitRecord([new Prop('active', litB(true)), new Prop('energy', litN(2.5)), new Prop('tag', litI(3))]))),
    ]))),
  ),
);

const mkRec1Arr = typed(
  new Func([iTy], new Arr(rec1Ty)),
  new Abs([p('v', 110)],
    typed(new Arr(rec1Ty), new Lit(new LitArray([
      typed(rec1Ty, new Lit(new LitRecord([new Prop('only', loc(iTy, 'v', 110))]))),
      typed(rec1Ty, new Lit(new LitRecord([new Prop('only', addI(loc(iTy, 'v', 110), litI(10)))]))),
    ]))),
  ),
);

const mkVec4Arr = typed(
  new Func([nTy, nTy, nTy, nTy], new Arr(vec4Ty)),
  new Abs([p('a', 120), p('b', 121), p('c', 122), p('d', 123)],
    typed(new Arr(vec4Ty), new Lit(new LitArray([
      typed(vec4Ty, new Lit(new LitRecord([
        new Prop('w', loc(nTy, 'a', 120)),
        new Prop('x', loc(nTy, 'b', 121)),
        new Prop('y', loc(nTy, 'c', 122)),
        new Prop('z', loc(nTy, 'd', 123)),
      ]))),
      typed(vec4Ty, new Lit(new LitRecord([
        new Prop('w', litN(1.0)),
        new Prop('x', litN(2.0)),
        new Prop('y', litN(4.0)),
        new Prop('z', litN(8.0)),
      ]))),
    ]))),
  ),
);

// 11. Option 2 stack-buffer + unique-owner ArrayBindArray reuse on >16B non-Copy Rich record (K = 3)
const defaultRich = typed(richTy, new Lit(new LitRecord([
  new Prop('adt', mkTagB()),
  new Prop('flag', litB(false)),
  new Prop('label', litS('def')),
  new Prop('score', litN(-0.0)),
  new Prop('step', litI(0)),
])));

const stepRichBind = typed(
  new Func([new Arr(richTy)], new Arr(richTy)),
  new Abs([p('xs', 130)],
    typed(new Arr(richTy), new App(new Var(q('arrayBind', 'Control.Bind')), [
      typed(new Arr(iTy), new UncurriedApp(new Var(q('rangeImpl', 'Data.Array')), [litI(0), litI(2)])),
      typed(new Func([iTy], new Arr(richTy)), new Abs([p('i', 131)],
        new Let(new Just('cur'), 132,
          fromMaybeIndex(richTy, 'mbR', 133, loc(new Arr(richTy), 'xs', 130), addI(loc(iTy, 'i', 131), litI(1)), typed(richTy, new Var(q('defaultRich')))),
          typed(new Arr(richTy), new Lit(new LitArray([
            typed(richTy, new Update(loc(richTy, 'cur', 132), [
              new Prop('step', addI(prop(iTy, loc(richTy, 'cur', 132), 'step'), litI(100))),
            ])),
          ]))),
        ),
      )),
    ])),
  ),
);

// 12. Option 2 stack-buffer + unique-owner ArrayBindArray reuse on mixed 16B record (Boolean/Number IEEE-754/Int, K = 3)
const defaultMix = typed(mixTy, new Lit(new LitRecord([
  new Prop('active', litB(false)),
  new Prop('energy', litN(-0.0)),
  new Prop('tag', litI(0)),
])));

const stepMixBind = typed(
  new Func([new Arr(mixTy)], new Arr(mixTy)),
  new Abs([p('xs', 140)],
    typed(new Arr(mixTy), new App(new Var(q('arrayBind', 'Control.Bind')), [
      typed(new Arr(iTy), new UncurriedApp(new Var(q('rangeImpl', 'Data.Array')), [litI(2), litI(0)])),
      typed(new Func([iTy], new Arr(mixTy)), new Abs([p('i', 141)],
        new Let(new Just('cur'), 142,
          fromMaybeIndex(mixTy, 'mbM', 143, loc(new Arr(mixTy), 'xs', 140), loc(iTy, 'i', 141), typed(mixTy, new Var(q('defaultMix')))),
          typed(new Arr(mixTy), new Lit(new LitArray([
            typed(mixTy, new Update(loc(mixTy, 'cur', 142), [
              new Prop('tag', addI(prop(iTy, loc(mixTy, 'cur', 142), 'tag'), litI(10))),
            ])),
          ]))),
        ),
      )),
    ])),
  ),
);

const shapesArr = [
  'only',
  'hi,lo',
  'active,energy,tag',
  'w,x,y,z',
  'adt,flag,label,score,step',
];
const shapes = setFromFoldable(foldableArray)(ordString)(shapesArr);

const typedLayouts = mapFromFoldable(ordString)(foldableArray)([
  new Tuple('Record_only', mapFromFoldable(ordString)(foldableArray)([
    new Tuple('only', FieldInt.value),
  ])),
  new Tuple('Record_hi_lo', mapFromFoldable(ordString)(foldableArray)([
    new Tuple('hi', FieldInt.value),
    new Tuple('lo', FieldInt.value),
  ])),
  new Tuple('Record_active_energy_tag', mapFromFoldable(ordString)(foldableArray)([
    new Tuple('active', FieldBoolean.value),
    new Tuple('energy', FieldNumber.value),
    new Tuple('tag', FieldInt.value),
  ])),
  new Tuple('Record_w_x_y_z', mapFromFoldable(ordString)(foldableArray)([
    new Tuple('w', FieldNumber.value),
    new Tuple('x', FieldNumber.value),
    new Tuple('y', FieldNumber.value),
    new Tuple('z', FieldNumber.value),
  ])),
  new Tuple('Record_adt_flag_label_score_step', mapFromFoldable(ordString)(foldableArray)([
    new Tuple('flag', FieldBoolean.value),
    new Tuple('score', FieldNumber.value),
    new Tuple('step', FieldInt.value),
  ])),
]);

const arities = mapFromFoldable(ordString)(foldableArray)([
  new Tuple(`${M}_TagA`, new Func([iTy], tagTy)),
  new Tuple(`${M}_TagB`, tagTy),
  new Tuple(`${M}_zeroPair`, pairTy),
  new Tuple(`${M}_zeroVec4`, vec4Ty),
  new Tuple(`${M}_constInts`, new Arr(iTy)),
  new Tuple(`${M}_constPairs`, new Arr(pairTy)),
  new Tuple(`${M}_atPair`, new Func([new Arr(pairTy), iTy], pairTy)),
  new Tuple(`${M}_addPair`, new Func([pairTy, pairTy], pairTy)),
  new Tuple(`${M}_stepPairs`, new Func([new Arr(pairTy)], new Arr(pairTy))),
  new Tuple(`${M}_scaleVec4`, new Func([nTy, new Arr(vec4Ty)], new Arr(vec4Ty))),
  new Tuple(`${M}_addVec4`, new Func([vec4Ty, vec4Ty], vec4Ty)),
  new Tuple(`${M}_bumpRich`, new Func([iTy, new Arr(richTy)], new Arr(richTy))),
  new Tuple(`${M}_mkRichArr`, new Func([sTy, nTy], new Arr(richTy))),
  new Tuple(`${M}_stackScalarIndex`, new Func([iTy], iTy)),
  new Tuple(`${M}_sumMixEnergy`, new Func([new Arr(mixTy)], nTy)),
  new Tuple(`${M}_mkMixArr`, new Func([nTy], new Arr(mixTy))),
  new Tuple(`${M}_mkRec1Arr`, new Func([iTy], new Arr(rec1Ty))),
  new Tuple(`${M}_mkVec4Arr`, new Func([nTy, nTy, nTy, nTy], new Arr(vec4Ty))),
  new Tuple(`${M}_defaultRich`, richTy),
  new Tuple(`${M}_stepRichBind`, new Func([new Arr(richTy)], new Arr(richTy))),
  new Tuple(`${M}_defaultMix`, mixTy),
  new Tuple(`${M}_stepMixBind`, new Func([new Arr(mixTy)], new Arr(mixTy))),
  new Tuple('Data_Array_indexImpl', new Func([new Func([anyTy], maybeOf(anyTy)), maybeOf(anyTy), new Arr(anyTy), iTy], maybeOf(anyTy))),
  new Tuple('Data_Array_rangeImpl', new Func([iTy, iTy], new Arr(iTy))),
  new Tuple('Data_Functor_arrayMap', new Func([new Func([anyTy], anyTy), new Arr(anyTy)], new Arr(anyTy))),
  new Tuple('Control_Bind_arrayBind', new Func([new Arr(anyTy), new Func([anyTy], new Arr(anyTy))], new Arr(anyTy))),
  new Tuple('Data_Foldable_foldlArray', new Func([new Func([anyTy, anyTy], anyTy), anyTy, new Arr(anyTy)], anyTy)),
]);

const coreMod = {
  name: M,
  decls: [],
  dataDecls: [{
    name: 'Tag',
    vars: [],
    typeVars: [],
    constructors: [
      { name: 'TagA', fields: [iTy] },
      { name: 'TagB', fields: [] },
    ],
  }],
  classDecls: [],
  imports: [],
  exports: [],
  reExports: emptyMap,
  foreign: [],
  comments: [],
  path: `${M}.purs`,
  span: { start: { line: 1, column: 1 }, end: { line: 1, column: 1 } },
};

const rustCode = codegenModuleWithLayouts(typedLayouts)({
  threaded: false,
  moduleValues: emptySet,
  moduleExports: setFromFoldable(foldableArray)(ordString)([
    'TagA', 'TagB',
    'zeroPair', 'zeroVec4', 'constInts', 'constPairs',
    'atPair', 'addPair', 'stepPairs',
    'scaleVec4', 'addVec4', 'bumpRich', 'mkRichArr',
    'stackScalarIndex', 'sumMixEnergy', 'mkMixArr', 'mkRec1Arr', 'mkVec4Arr',
    'defaultRich', 'stepRichBind', 'defaultMix', 'stepMixBind',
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
  foreign: emptySet,
  bindings: [
    { recursive: false, bindings: [new Tuple('zeroPair', zeroPair)] },
    { recursive: false, bindings: [new Tuple('zeroVec4', zeroVec4)] },
    { recursive: false, bindings: [new Tuple('constInts', constInts)] },
    { recursive: false, bindings: [new Tuple('constPairs', constPairs)] },
    { recursive: false, bindings: [new Tuple('atPair', atPair)] },
    { recursive: false, bindings: [new Tuple('addPair', addPair)] },
    { recursive: false, bindings: [new Tuple('stepPairs', stepPairs)] },
    { recursive: false, bindings: [new Tuple('scaleVec4', scaleVec4)] },
    { recursive: false, bindings: [new Tuple('addVec4', addVec4)] },
    { recursive: false, bindings: [new Tuple('bumpRich', bumpRich)] },
    { recursive: false, bindings: [new Tuple('mkRichArr', mkRichArr)] },
    { recursive: false, bindings: [new Tuple('stackScalarIndex', stackScalarIndex)] },
    { recursive: false, bindings: [new Tuple('sumMixEnergy', sumMixEnergy)] },
    { recursive: false, bindings: [new Tuple('mkMixArr', mkMixArr)] },
    { recursive: false, bindings: [new Tuple('mkRec1Arr', mkRec1Arr)] },
    { recursive: false, bindings: [new Tuple('mkVec4Arr', mkVec4Arr)] },
    { recursive: false, bindings: [new Tuple('defaultRich', defaultRich)] },
    { recursive: false, bindings: [new Tuple('stepRichBind', stepRichBind)] },
    { recursive: false, bindings: [new Tuple('defaultMix', defaultMix)] },
    { recursive: false, bindings: [new Tuple('stepMixBind', stepMixBind)] },
  ],
});

test('structural assertions: FlatRecords, FlatRecFns, static slices, stack arrays, and Vec4/Rich flat map', () => {
  const preludeSample = codegenPreludeWithRenamesAndLayouts(emptyMap)(typedLayouts)(shapesArr);
  assert.match(preludeSample, /Record_hi_lo\(InlineRec<Record_hi_lo>\)/, 'Record_hi_lo (8B) must be InlineRec');
  assert.match(preludeSample, /Record_active_energy_tag\(InlineRec<Record_active_energy_tag>\)/, 'Record_active_energy_tag (16B) must be InlineRec');
  assert.doesNotMatch(preludeSample, /Record_w_x_y_z\(InlineRec<Record_w_x_y_z>\)/, 'Record_w_x_y_z (32B >16B) must stay boxed in PurustRecord');
  assert.doesNotMatch(preludeSample, /Record_adt_flag_label_score_step\(InlineRec</, 'Record_adt_flag_label_score_step (>16B non-Copy) must stay boxed');
  assert.match(preludeSample, /impl FlatRecordElem for Record_w_x_y_z/, 'Vec4 (>16B) must implement FlatRecordElem');
  assert.match(preludeSample, /impl FlatRecordElem for Record_adt_flag_label_score_step/, 'Rich (>16B non-Copy) must implement FlatRecordElem');

  assert.match(rustCode, /fn FlatRecSuite_constInts__static_slice\(/, 'constInts should emit static slice companion');
  assert.match(rustCode, /fn FlatRecSuite_constPairs__static_slice\(/, 'constPairs should emit static slice companion');
  assert.match(rustCode, /fn FlatRecSuite_atPair__flatrec\(/, 'atPair should emit __flatrec companion');
  assert.match(rustCode, /fn FlatRecSuite_addPair__flatrec\(/, 'addPair should emit __flatrec companion');
  assert.match(rustCode, /fn FlatRecSuite_addVec4__flatrec\(/, 'addVec4 (>16B) should emit __flatrec companion');
  assert.match(rustCode, /__sa_arr_purs_local_\d+: \[i64; 3\]/, 'localInts should promote to stack [i64; 3]');
  assert.match(rustCode, /__sa_arr_purs_local_\d+: \[purust_core::Record_hi_lo; 2\]/, 'lut should promote to stack [Record_hi_lo; 2]');
  assert.match(rustCode, /try_mut_flat_records::<purust_core::Record_w_x_y_z>/, 'scaleVec4 (>16B) should emit Perceus flat map');
  assert.match(rustCode, /try_mut_flat_records::<purust_core::Record_adt_flag_label_score_step>/, 'bumpRich (>16B non-Copy) should emit Perceus flat map');
  assert.match(rustCode, /borrow_flat_records::<purust_core::Record_active_energy_tag>/, 'sumMixEnergy should use flat foldl fast path');
  assert.match(rustCode, /let mut __ab_buf: \[purust_core::Record_hi_lo; 3\]/, 'stepPairs should emit Option 2 stack buffer reuse');
  assert.match(rustCode, /let mut __ab_buf: \[purust_core::Record_adt_flag_label_score_step; 3\]/, 'stepRichBind (>16B non-Copy) should emit Option 2 stack buffer reuse');
  assert.match(rustCode, /let mut __ab_buf: \[purust_core::Record_active_energy_tag; 3\]/, 'stepMixBind (16B mixed) should emit Option 2 stack buffer reuse');
  assert.match(rustCode, /\.try_mut_flat_records::<purust_core::Record_adt_flag_label_score_step>\(\)\.filter\(\|__s\| __s\.len\(\) == 3\)/, 'Option 2 must guard reuse on exact len == K');
});

function runMode(threaded) {
  const dir = mkdtempSync(join(tmpdir(), `purust-flatrec-${threaded ? 'arc' : 'rc'}-`));
  try {
    const preludeRaw = codegenPreludeWithRenamesAndLayouts(emptyMap)(typedLayouts)(shapesArr);
    const preludeSrc = threaded ? threadedPrelude(preludeRaw) : preludeRaw;
    const modSrc = threaded ? threadedRust(rustCode) : rustCode;
    const runtime = fileURLToPath(new URL('../../runtime/perceus_ptr/src/lib.rs', import.meta.url));
    const threadedCheck = threaded ? `
    fn assert_send_sync<T: Send + Sync>() {}
    assert_send_sync::<Value>();
    let shared_rich = ${M}_mkRichArr(PursString::from_std_string("mt".into()), 1.5);
    let shared_v4 = ${M}_mkVec4Arr(1.0, 2.0, 3.0, 4.0);
    let handles: Vec<_> = (0..4).map(|tid| {
        let r_clone = shared_rich.clone();
        let v_clone = shared_v4.clone();
        std::thread::spawn(move || {
            let bumped = ${M}_bumpRich(tid as i64 + 1, r_clone);
            assert_eq!(bumped.array_get(0).get_step().unwrap_int(), 1 + tid as i64 + 1);
            assert_eq!(bumped.array_get(0).get_label().unwrap_string_ref(), "mt");
            let scaled = ${M}_scaleVec4(2.0, v_clone);
            assert_eq!(scaled.array_get(0).get_w().unwrap_number(), 2.0);
        })
    }).collect();
    for h in handles { h.join().unwrap(); }
    assert_eq!(shared_rich.array_get(0).get_step().unwrap_int(), 1);
    assert_eq!(shared_v4.array_get(0).get_w().unwrap_number(), 1.0);
` : '';
    const testHarness = `${preludeSrc}
extern crate self as purust_core;
#[path = ${JSON.stringify(runtime)}] mod perceus_ptr;

${modSrc}

fn main() {
    assert_eq!(std::mem::size_of::<Value>(), 24);
    assert_eq!(std::mem::size_of::<Record_hi_lo>(), 8);
    assert_eq!(std::mem::size_of::<Record_w_x_y_z>(), 32);

    // 1. stepPairs: FlatRecFns + stack array + inline lit array index + PushFlatRec
    let pairs = ${M}_constPairs();
    assert!(pairs.borrow_flat_records::<Record_hi_lo>().is_some());
    assert_eq!(pairs.array_len(), 3);
    let stepped = ${M}_stepPairs(pairs.clone());
    assert!(stepped.borrow_flat_records::<Record_hi_lo>().is_some());
    assert_eq!(stepped.array_len(), 3);
    // d0 = (1+3, 2+4) = (4,6); d1 = (5+10, 6+20) = (15,26)
    // idx 0 -> (1,2)+(8,12) = (9,14), idx 1 -> (3,4)+(30,52) = (33,56), idx 2 -> (5,6)+(0,0) = (5,6)
    assert_eq!(stepped.array_get(0).get_hi().unwrap_int(), 9);
    assert_eq!(stepped.array_get(0).get_lo().unwrap_int(), 14);
    assert_eq!(stepped.array_get(1).get_hi().unwrap_int(), 33);
    assert_eq!(stepped.array_get(1).get_lo().unwrap_int(), 56);
    assert_eq!(stepped.array_get(2).get_hi().unwrap_int(), 5);
    assert_eq!(stepped.array_get(2).get_lo().unwrap_int(), 6);
    assert_eq!(pairs.array_get(0).get_hi().unwrap_int(), 1);

    // 2. >16B Vec4: unique in-place map vs shared copy-on-write + IEEE-754 edge cases
    let v4 = ${M}_mkVec4Arr(f64::NAN, -0.0, f64::INFINITY, f64::NEG_INFINITY);
    assert!(v4.borrow_flat_records::<Record_w_x_y_z>().is_some());
    let v4_shared_res = ${M}_scaleVec4(2.0, v4.clone());
    assert!(v4_shared_res.borrow_flat_records::<Record_w_x_y_z>().is_some());
    assert!(v4_shared_res.array_get(0).get_w().unwrap_number().is_nan());
    assert_eq!(v4_shared_res.array_get(0).get_x().unwrap_number(), 2.0);
    assert!(v4_shared_res.array_get(0).get_y().unwrap_number().is_infinite() && v4_shared_res.array_get(0).get_y().unwrap_number().is_sign_positive());
    assert!(v4_shared_res.array_get(0).get_z().unwrap_number().is_infinite() && v4_shared_res.array_get(0).get_z().unwrap_number().is_sign_negative());
    assert_eq!(v4_shared_res.array_get(1).get_w().unwrap_number(), 2.0);
    assert_eq!(v4_shared_res.array_get(1).get_y().unwrap_number(), 2.0);
    let orig_x = v4.array_get(0).get_x().unwrap_number();
    assert!(orig_x == 0.0 && orig_x.is_sign_negative());
    assert_eq!(v4.array_get(1).get_w().unwrap_number(), 1.0);
    let v4_unique = ${M}_scaleVec4(3.0, v4);
    assert_eq!(v4_unique.array_get(1).get_w().unwrap_number(), 3.0);
    assert_eq!(v4_unique.array_get(1).get_x().unwrap_number(), 5.0);

    // 3. >16B non-Copy Rich record (String + ADT + Boolean + Number + Int): Update + aliasing + Drop
    let rich = ${M}_mkRichArr(PursString::from_std_string("hello".into()), 10.5);
    assert!(rich.borrow_flat_records::<Record_adt_flag_label_score_step>().is_some());
    let rich_aliased = ${M}_bumpRich(5, rich.clone());
    assert_eq!(rich_aliased.array_get(0).get_step().unwrap_int(), 6);
    assert_eq!(rich_aliased.array_get(0).get_score().unwrap_number(), 10.75);
    assert_eq!(rich_aliased.array_get(0).get_label().unwrap_string_ref(), "hello");
    assert_eq!(rich_aliased.array_get(0).get_flag().unwrap_bool(), true);
    assert_eq!(rich_aliased.array_get(1).get_step().unwrap_int(), 7);
    assert_eq!(rich_aliased.array_get(1).get_score().unwrap_number(), 0.25);
    assert_eq!(rich_aliased.array_get(1).get_label().unwrap_string_ref(), "second");
    assert_eq!(rich.array_get(0).get_step().unwrap_int(), 1);
    let rich_neg0 = rich.array_get(1).get_score().unwrap_number();
    assert!(rich_neg0 == 0.0 && rich_neg0.is_sign_negative());
    let rich_unique = ${M}_bumpRich(10, rich);
    assert_eq!(rich_unique.array_get(0).get_step().unwrap_int(), 11);

    // 4. Polymorphic Array a operations on FlatRecords: slice, reverse, updateAt (unique + shared + OOB/neg), iter, unwrap_array
    let r1 = ${M}_mkRec1Arr(7);
    assert!(r1.borrow_flat_records::<Record_only>().is_some());
    let sl1 = try_native_slice(1, 2, &r1).unwrap();
    assert!(sl1.borrow_flat_records::<Record_only>().is_some());
    assert_eq!(sl1.array_len(), 1);
    assert_eq!(sl1.array_get(0).get_only().unwrap_int(), 17);
    let sl_neg = try_native_slice(-1, 99, &r1).unwrap();
    assert_eq!(sl_neg.array_len(), 1);
    assert_eq!(sl_neg.array_get(0).get_only().unwrap_int(), 17);
    let sl_empty = try_native_slice(2, 1, &r1).unwrap();
    assert_eq!(sl_empty.array_len(), 0);
    assert!(sl_empty.array_get_opt(0).is_none());
    assert!(sl_empty.array_get_opt(-1).is_none());
    let rev = try_native_reverse(&r1).unwrap();
    assert!(rev.borrow_flat_records::<Record_only>().is_some());
    assert_eq!(rev.array_get(0).get_only().unwrap_int(), 17);
    assert_eq!(rev.array_get(1).get_only().unwrap_int(), 7);
    let new_el = Record_only::into_value(Record_only { only: 99, ..Default::default() });
    let upd_shared = r1.clone().array_update_at_or_self(0, new_el.clone()).ok().unwrap();
    assert!(upd_shared.borrow_flat_records::<Record_only>().is_some());
    assert_eq!(upd_shared.array_get(0).get_only().unwrap_int(), 99);
    assert_eq!(r1.array_get(0).get_only().unwrap_int(), 7);
    assert!(r1.clone().array_update_at_or_self(-1, new_el.clone()).is_err());
    assert!(r1.clone().array_update_at_or_self(2, new_el.clone()).is_err());
    let upd_unique = r1.array_update_at_or_self(1, new_el).ok().unwrap();
    assert_eq!(upd_unique.array_get(1).get_only().unwrap_int(), 99);
    assert_eq!(upd_unique.unwrap_array().len(), 2);
    let collected: Vec<i64> = upd_unique.array_iter().map(|v| v.get_only().unwrap_int()).collect();
    assert_eq!(collected, vec![7, 99]);

    // 5. Stack scalar arrays & static CAF slice (in-bounds, negative, OOB)
    assert_eq!(${M}_stackScalarIndex(0), 110);
    assert_eq!(${M}_stackScalarIndex(2), 332);
    assert_eq!(${M}_stackScalarIndex(-1), -3);
    assert_eq!(${M}_stackScalarIndex(99), -3);

    // 6. Mixed inline 16B record foldl fast path (including -0.0 / NaN)
    let mix = ${M}_mkMixArr(1.25);
    assert!(mix.borrow_flat_records::<Record_active_energy_tag>().is_some());
    assert_eq!(${M}_sumMixEnergy(mix), 3.75);
    assert!(${M}_sumMixEnergy(${M}_mkMixArr(f64::NAN)).is_nan());

    // 7. Option 2 stack-buffer + unique-owner ArrayBindArray reuse:
    //    (a) Unique owner with len == K=3 -> reuses backing allocation in place (same ptr!)
    let u_pairs = mk_flat_records(vec![
        Record_hi_lo { hi: 1, lo: 2 },
        Record_hi_lo { hi: 3, lo: 4 },
        Record_hi_lo { hi: 5, lo: 6 },
    ]);
    let u_pairs_ptr = u_pairs.borrow_flat_records::<Record_hi_lo>().unwrap().as_ptr();
    let u_pairs_out = ${M}_stepPairs(u_pairs);
    let u_pairs_out_ptr = u_pairs_out.borrow_flat_records::<Record_hi_lo>().unwrap().as_ptr();
    assert_eq!(u_pairs_ptr, u_pairs_out_ptr, "unique K=3 stepPairs must reuse flat slice in place");
    assert_eq!(u_pairs_out.array_get(0).get_hi().unwrap_int(), 9);
    assert_eq!(u_pairs_out.array_get(1).get_lo().unwrap_int(), 56);

    //    (b) Shared / aliased (refcount > 1, len == K=3) -> MUST NOT mutate original!
    let s_pairs = mk_flat_records(vec![
        Record_hi_lo { hi: 1, lo: 2 },
        Record_hi_lo { hi: 3, lo: 4 },
        Record_hi_lo { hi: 5, lo: 6 },
    ]);
    let s_pairs_ptr = s_pairs.borrow_flat_records::<Record_hi_lo>().unwrap().as_ptr();
    let s_pairs_out = ${M}_stepPairs(s_pairs.clone());
    let s_pairs_out_ptr = s_pairs_out.borrow_flat_records::<Record_hi_lo>().unwrap().as_ptr();
    assert_ne!(s_pairs_ptr, s_pairs_out_ptr, "aliased stepPairs must allocate fresh array");
    assert_eq!(s_pairs.array_get(0).get_hi().unwrap_int(), 1);
    assert_eq!(s_pairs.array_get(1).get_hi().unwrap_int(), 3);
    assert_eq!(s_pairs_out.array_get(0).get_hi().unwrap_int(), 9);

    //    (c) Size mismatch (len = 2 != 3, len = 0 empty, len = 4 != 3) -> MUST NOT mutate in place!
    let short_pairs = mk_flat_records(vec![
        Record_hi_lo { hi: 1, lo: 2 },
        Record_hi_lo { hi: 3, lo: 4 },
    ]);
    let short_out = ${M}_stepPairs(short_pairs);
    assert_eq!(short_out.array_len(), 3);
    assert_eq!(short_out.array_get(0).get_hi().unwrap_int(), 9);
    assert_eq!(short_out.array_get(1).get_hi().unwrap_int(), 23);
    let empty_pairs = mk_flat_records::<Record_hi_lo>(vec![]);
    let empty_out = ${M}_stepPairs(empty_pairs);
    assert_eq!(empty_out.array_len(), 3);
    let long_pairs = mk_flat_records(vec![
        Record_hi_lo { hi: 1, lo: 2 },
        Record_hi_lo { hi: 3, lo: 4 },
        Record_hi_lo { hi: 5, lo: 6 },
        Record_hi_lo { hi: 7, lo: 8 },
    ]);
    let long_out = ${M}_stepPairs(long_pairs);
    assert_eq!(long_out.array_len(), 3);

    //    (d) >16B non-Copy Rich record (String + ADT + Boolean + Number IEEE-754 + Int):
    //        unique reuse, aliased CoW, AND len != K fallback!
    let mk_rich3 = || mk_flat_records(vec![
        Record_adt_flag_label_score_step { adt: Some(Value::box_shared(${threaded ? 'std::sync::Arc' : 'std::rc::Rc'}::new(Tag::TagA(1)))), flag: true, label: Some(mk_shared_string("r0")), score: f64::NAN, step: 1 },
        Record_adt_flag_label_score_step { adt: Some(Value::box_shared(${threaded ? 'std::sync::Arc' : 'std::rc::Rc'}::new(Tag::TagB))), flag: false, label: Some(mk_shared_string("r1")), score: -0.0, step: 2 },
        Record_adt_flag_label_score_step { adt: Some(Value::box_shared(${threaded ? 'std::sync::Arc' : 'std::rc::Rc'}::new(Tag::TagA(3)))), flag: true, label: Some(mk_shared_string("r2")), score: f64::INFINITY, step: 3 },
    ]);
    let r3_shared = mk_rich3();
    let r3_shared_ptr = r3_shared.borrow_flat_records::<Record_adt_flag_label_score_step>().unwrap().as_ptr();
    let r3_shared_out = ${M}_stepRichBind(r3_shared.clone());
    assert_ne!(r3_shared_ptr, r3_shared_out.borrow_flat_records::<Record_adt_flag_label_score_step>().unwrap().as_ptr());
    assert_eq!(r3_shared.array_get(0).get_label().unwrap_string_ref(), "r0");
    assert_eq!(r3_shared.array_get(0).get_step().unwrap_int(), 1);
    assert_eq!(r3_shared_out.array_get(0).get_label().unwrap_string_ref(), "r1");
    assert_eq!(r3_shared_out.array_get(0).get_step().unwrap_int(), 102);
    assert!(r3_shared_out.array_get(0).get_score().unwrap_number() == 0.0 && r3_shared_out.array_get(0).get_score().unwrap_number().is_sign_negative());
    assert_eq!(r3_shared_out.array_get(1).get_label().unwrap_string_ref(), "r2");
    assert!(r3_shared_out.array_get(1).get_score().unwrap_number().is_infinite());
    assert_eq!(r3_shared_out.array_get(2).get_label().unwrap_string_ref(), "def");
    // Unique owner reuse on non-Copy Rich record
    let r3_uniq = mk_rich3();
    let r3_uniq_ptr = r3_uniq.borrow_flat_records::<Record_adt_flag_label_score_step>().unwrap().as_ptr();
    let r3_uniq_out = ${M}_stepRichBind(r3_uniq);
    assert_eq!(r3_uniq_ptr, r3_uniq_out.borrow_flat_records::<Record_adt_flag_label_score_step>().unwrap().as_ptr(), "unique non-Copy Rich K=3 must reuse in place");
    assert_eq!(r3_uniq_out.array_get(0).get_step().unwrap_int(), 102);
    // Size mismatch (len = 2 != 3) on non-Copy Rich record
    let r2_short = ${M}_mkRichArr(PursString::from_std_string("s0".into()), 4.5);
    let r2_short_out = ${M}_stepRichBind(r2_short);
    assert_eq!(r2_short_out.array_len(), 3);
    assert_eq!(r2_short_out.array_get(0).get_label().unwrap_string_ref(), "second");
    assert_eq!(r2_short_out.array_get(1).get_label().unwrap_string_ref(), "def");

    //    (e) Mixed 16B record (Boolean/Number IEEE-754/Int) descending range reuse + aliasing
    let m3 = mk_flat_records(vec![
        Record_active_energy_tag { active: true, energy: -0.0, tag: 1 },
        Record_active_energy_tag { active: false, energy: f64::NAN, tag: 2 },
        Record_active_energy_tag { active: true, energy: f64::NEG_INFINITY, tag: 3 },
    ]);
    let m3_out_shared = ${M}_stepMixBind(m3.clone());
    assert_eq!(m3.array_get(0).get_tag().unwrap_int(), 1);
    assert_eq!(m3_out_shared.array_get(0).get_tag().unwrap_int(), 13);
    assert!(m3_out_shared.array_get(0).get_energy().unwrap_number().is_infinite() && m3_out_shared.array_get(0).get_energy().unwrap_number().is_sign_negative());
    assert!(m3_out_shared.array_get(1).get_energy().unwrap_number().is_nan());
    let m3_z = m3_out_shared.array_get(2).get_energy().unwrap_number();
    assert!(m3_z == 0.0 && m3_z.is_sign_negative());
    let m3_ptr = m3.borrow_flat_records::<Record_active_energy_tag>().unwrap().as_ptr();
    let m3_out_uniq = ${M}_stepMixBind(m3);
    assert_eq!(m3_ptr, m3_out_uniq.borrow_flat_records::<Record_active_energy_tag>().unwrap().as_ptr(), "unique mixed 16B K=3 must reuse in place");
${threadedCheck}
    println!("OK");
}
`;
    const mainPath = join(dir, 'main.rs');
    const binPath = join(dir, 'test_bin');
    writeFileSync(mainPath, testHarness);
    const r2 = spawnSync('rustc', [
      '--edition=2021', '-O',
      ...(threaded ? ['--cfg', 'feature="threaded"'] : []),
      mainPath, '-o', binPath,
    ], { encoding: 'utf8' });
    assert.equal(r2.status, 0, `rustc (${threaded ? 'Arc' : 'Rc'}) failed:\n${r2.stderr}`);
    const run = spawnSync(binPath, [], { encoding: 'utf8', timeout: 15000 });
    assert.equal(run.status, 0, `run (${threaded ? 'Arc' : 'Rc'}) failed:\n${run.stderr}`);
    assert.equal(run.stdout.trim(), 'OK');
  } finally {
    rmSync(dir, { recursive: true, force: true });
  }
}

test('flat record arrays, stack promotion, FlatRecFns, and multi-type ops execute in Rc mode', () => {
  runMode(false);
});

test('flat record arrays, stack promotion, FlatRecFns, and concurrent sharing execute in Arc (--threaded) mode', () => {
  runMode(true);
});
