// Multi-type & IEEE-754 regression tests (Rc + Arc/--threaded) for Phase 16 unified
// closed-record representation, functions, local helpers, and TCO loops:
// 1. Nested FieldRecord embedding (depth 1..3, <= 64 B all-Copy child records) and
//    > 64 B child rejection (BigChild 72 B stays Option<Value>).
// 2. Physical stack bound (<= 2048 B): 1, 3, 12 (mixed Int/Number/Boolean/Char/String/
//    ValueEnum/heap ADT/newtype/nested Pt), 25 (nested 50 Ints = 200 B Copy), 64 fields
//    (256 B Copy), and > 2048 B over-budget fallback (65 boxed fields = 2080 B).
// 3. Generalized FlatRecFns: large bodies (> 120 AST nodes), scalar-returning readers,
//    0-rec-param > 4-field constructors, point-free betaApplyTopLetRec wrappers, and
//    self-recursive TCO companions.
// 4. Local LetRec TCO loops (stack closed-record params + LetRec Right binding),
//    top-level TCO closed-record unboxing, local direct closed-record helpers, and
//    ownedDirectRecVars zero-clone dead Update vs live-base aliasing preservation.
// 5. IEEE-754 NaN, -0.0 (verified via 1.0 / x == -Inf), +Inf, -Inf, and
//    const _: () = assert!(std::mem::size_of::<purust_core::Value>() == 24).
import assert from 'node:assert/strict';
import test from 'node:test';
import { mkdtempSync, writeFileSync, rmSync } from 'node:fs';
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
  FieldBoolean, FieldChar, FieldInt, FieldNumber, FieldRecord, FieldValueEnum,
  fromCopyLayouts, isAllCopyRecord, isInlineCopyRecord, isStackEligibleRecord, recordStackBytes,
} from '../../output/Purust.Analysis.RecordLayouts/index.js';
import {
  ADT, Any, Boolean as Bool, Char, Func, Int, LitBoolean, LitChar, LitInt, LitNumber,
  LitRecord, LitString, Number as Num, Prop, Qualified, Record, Row, String as Str,
} from '../../output/PureScript.Backend.Optimizer.CoreFn/index.js';
import {
  Abs, Accessor, App, Branch, CtorSaturated, GetProp, Let, LetRec, Lit, Local,
  Op2, OpAdd, OpCharOrd, OpEq, OpIntBitXor, OpIntNum, OpIntOrd, OpLt, OpLte, OpNumberNum,
  OpSubtract, Pair, PrimOp, Typed, Update, Var,
} from '../../output/PureScript.Backend.Optimizer.Syntax/index.js';
import { threadedPrelude, threadedRust } from '../../src/Purust/Threading.js';

const M = 'ClosedRecUnified';
const iTy = Int.value;
const nTy = Num.value;
const bTy = Bool.value;
const cTy = Char.value;
const sTy = Str.value;
const anyTy = Any.value;
const colorTy = new ADT('Color', [M, 'Color'], []);
const boxTagTy = new ADT('BoxTag', [M, 'BoxTag'], []);
// Newtype Meter wraps Number (erased to Number in CoreFn / ExprType)
const meterTy = nTy;

const q = (name, mod = M) => new Qualified(mod === null ? Nothing.value : new Just(mod), name);
const typed = (t, e) => new Typed(t, e);
const p = (name, lvl) => new Tuple(new Just(name), lvl);
const loc = (t, name, lvl) => typed(t, new Local(new Just(name), lvl));
const litI = n => typed(iTy, new Lit(new LitInt(n)));
const litN = n => typed(nTy, new Lit(new LitNumber(n)));
const litB = b => typed(bTy, new Lit(new LitBoolean(b)));
const litC = c => typed(cTy, new Lit(new LitChar(c)));
const litS = s => typed(sTy, new Lit(new LitString(s)));
const addI = (a, b) => typed(iTy, new PrimOp(new Op2(new OpIntNum(OpAdd.value), a, b)));
const subI = (a, b) => typed(iTy, new PrimOp(new Op2(new OpIntNum(OpSubtract.value), a, b)));
const xorI = (a, b) => typed(iTy, new PrimOp(new Op2(OpIntBitXor.value, a, b)));
const addN = (a, b) => typed(nTy, new PrimOp(new Op2(new OpNumberNum(OpAdd.value), a, b)));
const lteI = (a, b) => typed(bTy, new PrimOp(new Op2(new OpIntOrd(OpLte.value), a, b)));
const ltI = (a, b) => typed(bTy, new PrimOp(new Op2(new OpIntOrd(OpLt.value), a, b)));
const eqI = (a, b) => typed(bTy, new PrimOp(new Op2(new OpIntOrd(OpEq.value), a, b)));
const eqC = (a, b) => typed(bTy, new PrimOp(new Op2(new OpCharOrd(OpEq.value), a, b)));
const prop = (t, rec, k) => typed(t, new Accessor(rec, new GetProp(k)));
const mkRec = (ty, fields) => typed(ty, new Lit(new LitRecord(fields.map(([k, v]) => new Prop(k, v)))));
const updRec = (ty, base, fields) => typed(ty, new Update(base, fields.map(([k, v]) => new Prop(k, v))));
const mkColor = name => typed(colorTy, new CtorSaturated(q(name), 'SumType', 'Color', name, []));
const mkBoxTag = n => typed(boxTagTy, new CtorSaturated(q('BoxInt'), 'ProductType', 'BoxTag', 'BoxInt', [new Tuple('value0', n)]));

// --- Record shapes covering sizes 1, 2, 3, 8, 12, 25 (nested), depth-3, >64B child, 64, and >2048B ---

// 1-field (4B)
const rec1Keys = ['solo'];
const rec1Ty = new Record(new Row([new Tuple('solo', iTy)], Nothing.value));

// 2-field Lane (8B Copy, inline in Value, <= 64B embeddable)
const laneKeys = ['hi', 'lo'];
const laneTy = new Record(new Row([new Tuple('hi', iTy), new Tuple('lo', iTy)], Nothing.value));

// 2-field Pt (16B Copy, inline in Value, <= 64B embeddable)
const ptKeys = ['px', 'py'];
const ptTy = new Record(new Row([new Tuple('px', nTy), new Tuple('py', nTy)], Nothing.value));

// Depth-2 & Depth-3 nested Copy records (D1 -> D2 -> D3)
const d2Keys = ['bias', 'inner'];
const d2Ty = new Record(new Row([new Tuple('bias', iTy), new Tuple('inner', laneTy)], Nothing.value));
const d3Keys = ['mid', 'scale'];
const d3Ty = new Record(new Row([new Tuple('mid', d2Ty), new Tuple('scale', iTy)], Nothing.value));

// BigChild: 9 Numbers = 72B (> 64B child embed limit -> stays Option<Value> in parent)
const bigChildKeys = Array.from({ length: 9 }, (_, i) => `bc${i}`);
const bigChildTy = new Record(new Row(bigChildKeys.map(k => new Tuple(k, nTy)), Nothing.value));
const wrapBigKeys = ['big', 'tag'];
const wrapBigTy = new Record(new Row([new Tuple('big', bigChildTy), new Tuple('tag', iTy)], Nothing.value));

// 3-field mixed (16B Copy)
const mix3Keys = ['active', 'energy', 'tag'];
const mix3Ty = new Record(new Row([
  new Tuple('active', bTy), new Tuple('energy', nTy), new Tuple('tag', iTy),
], Nothing.value));

// 8-field all-Int (32B Copy) for 0-rec-param >4-field constructor test
const wide8Keys = Array.from({ length: 8 }, (_, i) => `w${i}`);
const wide8Ty = new Record(new Row(wide8Keys.map(k => new Tuple(k, iTy)), Nothing.value));

// 12-field mixed non-Copy (Int, Number, Boolean, Char, String, ValueEnum, heap ADT, newtype, nested Pt)
const mix12Keys = [
  'a0_int', 'a1_num', 'a2_bool', 'a3_ch', 'a4_str', 'a5_enum',
  'a6_adt', 'a7_meter', 'a8_pt', 'a9_pt2', 'b0_negz', 'b1_nan',
];
const mix12Ty = new Record(new Row([
  new Tuple('a0_int', iTy),
  new Tuple('a1_num', nTy),
  new Tuple('a2_bool', bTy),
  new Tuple('a3_ch', cTy),
  new Tuple('a4_str', sTy),
  new Tuple('a5_enum', colorTy),
  new Tuple('a6_adt', boxTagTy),
  new Tuple('a7_meter', meterTy),
  new Tuple('a8_pt', ptTy),
  new Tuple('a9_pt2', ptTy),
  new Tuple('b0_negz', nTy),
  new Tuple('b1_nan', nTy),
], Nothing.value));

// 25-field nested State25 (25 x Lane = 200B Copy)
const st25Keys = Array.from({ length: 25 }, (_, i) => `l${String(i).padStart(2, '0')}`);
const st25Ty = new Record(new Row(st25Keys.map(k => new Tuple(k, laneTy)), Nothing.value));

// 64-field all-Int Wide64 (64 x i32 = 256B Copy <= 2048B)
const wide64Keys = Array.from({ length: 64 }, (_, i) => `q${String(i).padStart(2, '0')}`);
const wide64Ty = new Record(new Row(wide64Keys.map(k => new Tuple(k, iTy)), Nothing.value));

// 65-field boxed HugeRec (65 x String/Option<Value> = 2080B > 2048B -> over-budget fallback!)
const huge65Keys = Array.from({ length: 65 }, (_, i) => `h${String(i).padStart(2, '0')}`);
const huge65Ty = new Record(new Row(huge65Keys.map(k => new Tuple(k, sTy)), Nothing.value));

// 5-field Nest5 (> 4 fields so localUnboxedRetFns uses UnboxedClosedRecord rather than tuple)
// combining scalar Int/Number/Boolean, embedded depth-3 D3 (FieldRecord), and boxed >64B BigChild
const nest5Keys = ['big', 'd3', 'flag', 'idx', 'val'];
const nest5Ty = new Record(new Row([
  new Tuple('big', bigChildTy),
  new Tuple('d3', d3Ty),
  new Tuple('flag', bTy),
  new Tuple('idx', iTy),
  new Tuple('val', nTy),
], Nothing.value));

const recName = keys => `Record_${[...keys].sort().join('_')}`;
const mkFieldMap = entries => mapFromFoldable(ordString)(foldableArray)(entries.map(([k, v]) => new Tuple(k, v)));

const coreMod = {
  name: M,
  decls: [],
  dataDecls: [
    {
      name: 'Color',
      vars: [],
      typeVars: [],
      constructors: [
        { name: 'Red', fields: [] },
        { name: 'Green', fields: [] },
        { name: 'Blue', fields: [] },
      ],
    },
    {
      name: 'BoxTag',
      vars: [],
      typeVars: [],
      constructors: [
        { name: 'BoxInt', fields: [iTy] },
      ],
    },
  ],
  classDecls: [],
  imports: [],
  exports: [],
  reExports: emptyMap,
  foreign: [],
  comments: [],
  path: `${M}.purs`,
  span: { start: { line: 1, column: 1 }, end: { line: 1, column: 1 } },
};

const valueEnums = valueEnumsForModule(coreMod);
const colorEnumId = 0;

// Construct TypedRecordLayouts reflecting the physical layout rules:
// - Lane (8B), Pt (16B) embed as FieldRecord (<= 64B Copy)
// - D2 (12B) embeds Lane (depth 1); D3 (16B) embeds D2 (depth 2)
// - BigChild (72B > 64B) is NOT embedded in WrapBig (big omitted -> Option<Value>)
// - State25 embeds 25x Lane (200B Copy)
// - Wide64 has 64x FieldInt (256B Copy <= 2048B)
// - Huge65 has 65 boxed String fields (2080B > 2048B -> stack-ineligible)
const typedLayouts = mapFromFoldable(ordString)(foldableArray)([
  new Tuple(recName(rec1Keys), mkFieldMap([['solo', FieldInt.value]])),
  new Tuple(recName(laneKeys), mkFieldMap([['hi', FieldInt.value], ['lo', FieldInt.value]])),
  new Tuple(recName(ptKeys), mkFieldMap([['px', FieldNumber.value], ['py', FieldNumber.value]])),
  new Tuple(recName(d2Keys), mkFieldMap([['bias', FieldInt.value], ['inner', new FieldRecord(recName(laneKeys), 8, 4)]])),
  new Tuple(recName(d3Keys), mkFieldMap([['mid', new FieldRecord(recName(d2Keys), 12, 4)], ['scale', FieldInt.value]])),
  new Tuple(recName(bigChildKeys), mkFieldMap(bigChildKeys.map(k => [k, FieldNumber.value]))),
  new Tuple(recName(wrapBigKeys), mkFieldMap([['tag', FieldInt.value]])),
  new Tuple(recName(mix3Keys), mkFieldMap([['active', FieldBoolean.value], ['energy', FieldNumber.value], ['tag', FieldInt.value]])),
  new Tuple(recName(wide8Keys), mkFieldMap(wide8Keys.map(k => [k, FieldInt.value]))),
  new Tuple(recName(mix12Keys), mkFieldMap([
    ['a0_int', FieldInt.value],
    ['a1_num', FieldNumber.value],
    ['a2_bool', FieldBoolean.value],
    ['a3_ch', FieldChar.value],
    ['a5_enum', new FieldValueEnum(M, 'Color', colorEnumId)],
    ['a7_meter', FieldNumber.value],
    ['a8_pt', new FieldRecord(recName(ptKeys), 16, 8)],
    ['a9_pt2', new FieldRecord(recName(ptKeys), 16, 8)],
    ['b0_negz', FieldNumber.value],
    ['b1_nan', FieldNumber.value],
  ])),
  new Tuple(recName(st25Keys), mkFieldMap(st25Keys.map(k => [k, new FieldRecord(recName(laneKeys), 8, 4)]))),
  new Tuple(recName(wide64Keys), mkFieldMap(wide64Keys.map(k => [k, FieldInt.value]))),
  new Tuple(recName(huge65Keys), mkFieldMap([])),
  new Tuple(recName(nest5Keys), mkFieldMap([
    ['d3', new FieldRecord(recName(d3Keys), 16, 4)],
    ['flag', FieldBoolean.value],
    ['idx', FieldInt.value],
    ['val', FieldNumber.value],
  ])),
]);

const shapesArr = [
  rec1Keys, laneKeys, ptKeys, d2Keys, d3Keys, bigChildKeys, wrapBigKeys,
  mix3Keys, wide8Keys, mix12Keys, st25Keys, wide64Keys, huge65Keys, nest5Keys,
].map(ks => [...ks].sort().join(','));
const shapes = setFromFoldable(foldableArray)(ordString)(shapesArr);

// --- Functions exercising every unified closed-record path ---

// 1. Depth-3 nested direct read + scalar return: readD3 :: D3 -> Int
const readD3Ty = new Func([d3Ty], iTy);
const readD3 = typed(readD3Ty, new Abs([p('d', 0)],
  addI(
    addI(
      prop(iTy, prop(laneTy, prop(d2Ty, loc(d3Ty, 'd', 0), 'mid'), 'inner'), 'hi'),
      prop(iTy, prop(laneTy, prop(d2Ty, loc(d3Ty, 'd', 0), 'mid'), 'inner'), 'lo'),
    ),
    addI(prop(iTy, prop(d2Ty, loc(d3Ty, 'd', 0), 'mid'), 'bias'), prop(iTy, loc(d3Ty, 'd', 0), 'scale')),
  )));

// 2. WrapBig (> 64B child stays boxed) read: readWrapBig :: WrapBig -> Number
const readWrapBigTy = new Func([wrapBigTy], nTy);
const readWrapBig = typed(readWrapBigTy, new Abs([p('w', 0)],
  addN(prop(nTy, prop(bigChildTy, loc(wrapBigTy, 'w', 0), 'big'), 'bc0'),
       prop(nTy, prop(bigChildTy, loc(wrapBigTy, 'w', 0), 'big'), 'bc8'))));

// 3. 0-rec-param >4-field constructor: mkWide8 :: Int -> Wide8
const mkWide8Ty = new Func([iTy], wide8Ty);
const mkWide8 = typed(mkWide8Ty, new Abs([p('k', 0)],
  mkRec(wide8Ty, wide8Keys.map((k, i) => [k, addI(loc(iTy, 'k', 0), litI(i))]))));

// 4. Scalar reader on Wide64 (64 fields = 256B <= 2048B): sumWide64 :: Wide64 -> Int
const sumWide64Ty = new Func([wide64Ty], iTy);
const sumWide64 = typed(sumWide64Ty, new Abs([p('w', 0)],
  wide64Keys.reduce((acc, k) => addI(acc, prop(iTy, loc(wide64Ty, 'w', 0), k)), litI(0))));

// 5. Large (> 120 AST nodes) closed-record step on State25 (25 nested Lanes = 200B Copy)
//    with a local non-recursive helper `mixLane` (LetRecGroup direct closed-record helper!)
const stepState25Ty = new Func([iTy, st25Ty], st25Ty);
const mixLaneTy = new Func([iTy, laneTy], laneTy);
const stepState25 = typed(stepState25Ty, new Abs([p('r', 0), p('s', 1)],
  new Let(new Just('mixLane'), 2,
    typed(mixLaneTy, new Abs([p('idx', 3), p('ln', 4)],
      mkRec(laneTy, [
        ['hi', xorI(prop(iTy, loc(laneTy, 'ln', 4), 'hi'), addI(loc(iTy, 'r', 0), loc(iTy, 'idx', 3)))],
        ['lo', addI(prop(iTy, loc(laneTy, 'ln', 4), 'lo'), addI(loc(iTy, 'idx', 3), litI(1)))],
      ]))),
    mkRec(st25Ty, st25Keys.map((k, idx) => [
      k,
      typed(laneTy, new App(loc(mixLaneTy, 'mixLane', 2), [
        litI(idx),
        prop(laneTy, loc(st25Ty, 's', 1), k),
      ])),
    ])))));

// 6. Point-free LetRec wrapper (betaApplyTopLetRec + local LetRec TCO closed-record loop!):
//    runState25 :: State25 -> State25 = go 0
const runState25Ty = new Func([st25Ty], st25Ty);
const goStTy = new Func([iTy, st25Ty], st25Ty);
const runState25 = typed(runState25Ty,
  new LetRec(1, [
    new Tuple('go', typed(goStTy, new Abs([p('r', 2), p('s', 3)],
      typed(st25Ty, new Branch([
        new Pair(lteI(litI(8), loc(iTy, 'r', 2)), loc(st25Ty, 's', 3)),
      ], typed(st25Ty, new App(loc(goStTy, 'go', 1), [
        addI(loc(iTy, 'r', 2), litI(1)),
        typed(st25Ty, new App(new Var(q('stepState25')), [loc(iTy, 'r', 2), loc(st25Ty, 's', 3)])),
      ]))))))),
  ], typed(runState25Ty, new App(loc(goStTy, 'go', 1), [litI(0)]))));

// 7. Local LetRec with Right binding (`let fin = loop 0 s in fin.l00.hi + fin.l24.lo`):
//    runAndDigest :: State25 -> Int
const runAndDigestTy = new Func([st25Ty], iTy);
const runAndDigest = typed(runAndDigestTy, new Abs([p('s0', 0)],
  new LetRec(1, [
    new Tuple('lp', typed(goStTy, new Abs([p('i', 2), p('st', 3)],
      typed(st25Ty, new Branch([
        new Pair(ltI(loc(iTy, 'i', 2), litI(4)),
          typed(st25Ty, new App(loc(goStTy, 'lp', 1), [
            addI(loc(iTy, 'i', 2), litI(1)),
            typed(st25Ty, new App(new Var(q('runState25')), [loc(st25Ty, 'st', 3)])),
          ]))),
      ], loc(st25Ty, 'st', 3)))))),
  ], new Let(new Just('fin'), 4,
    typed(st25Ty, new App(loc(goStTy, 'lp', 1), [litI(0), loc(st25Ty, 's0', 0)])),
    addI(
      prop(iTy, prop(laneTy, loc(st25Ty, 'fin', 4), 'l00'), 'hi'),
      prop(iTy, prop(laneTy, loc(st25Ty, 'fin', 4), 'l24'), 'lo'),
    )))));

// 8. Top-level self-recursive TCO on 12-field mixed non-Copy record (dead in-place Update!):
//    loopMix12 :: Int -> Mix12 -> Mix12
const loopMix12Ty = new Func([iTy, mix12Ty], mix12Ty);
const loopMix12 = typed(loopMix12Ty, new Abs([p('n', 0), p('m', 1)],
  typed(mix12Ty, new Branch([
    new Pair(lteI(loc(iTy, 'n', 0), litI(0)), loc(mix12Ty, 'm', 1)),
  ], typed(mix12Ty, new App(new Var(q('loopMix12')), [
    subI(loc(iTy, 'n', 0), litI(1)),
    updRec(mix12Ty, loc(mix12Ty, 'm', 1), [
      ['a0_int', addI(prop(iTy, loc(mix12Ty, 'm', 1), 'a0_int'), loc(iTy, 'n', 0))],
      ['a1_num', addN(prop(nTy, loc(mix12Ty, 'm', 1), 'a1_num'), litN(0.5))],
      ['a7_meter', addN(prop(meterTy, loc(mix12Ty, 'm', 1), 'a7_meter'), litN(0.25))],
      ['a8_pt', mkRec(ptTy, [
        ['px', addN(prop(nTy, prop(ptTy, loc(mix12Ty, 'm', 1), 'a8_pt'), 'px'), litN(1.0))],
        ['py', addN(prop(nTy, prop(ptTy, loc(mix12Ty, 'm', 1), 'a8_pt'), 'py'), litN(-0.5))],
      ])],
    ]),
  ]))))));

// 9. Aliasing check on non-Copy Mix12: update `m` while `m` is still live, return sum of old + new
//    aliasUpdateMix12 :: Mix12 -> Int
const aliasUpdateMix12Ty = new Func([mix12Ty], iTy);
const aliasUpdateMix12 = typed(aliasUpdateMix12Ty, new Abs([p('m', 0)],
  new Let(new Just('m2'), 1,
    updRec(mix12Ty, loc(mix12Ty, 'm', 0), [
      ['a0_int', addI(prop(iTy, loc(mix12Ty, 'm', 0), 'a0_int'), litI(100))],
      ['a4_str', litS('updated')],
      ['a6_adt', mkBoxTag(litI(99))],
    ]),
    addI(
      addI(prop(iTy, loc(mix12Ty, 'm', 0), 'a0_int'), prop(iTy, loc(mix12Ty, 'm2', 1), 'a0_int')),
      typed(iTy, new Branch([
        new Pair(eqI(prop(iTy, loc(mix12Ty, 'm', 0), 'a0_int'), prop(iTy, loc(mix12Ty, 'm2', 1), 'a0_int')), litI(-999)),
      ], litI(1))),
    ))));

// 10. Over-budget record (> 2048B = 65 boxed String fields): MUST fall back cleanly to boxed Value!
//     bumpHuge65 :: Huge65 -> Huge65
const bumpHuge65Ty = new Func([huge65Ty], huge65Ty);
const bumpHuge65 = typed(bumpHuge65Ty, new Abs([p('h', 0)],
  updRec(huge65Ty, loc(huge65Ty, 'h', 0), [['h00', litS('changed')], ['h64', litS('tail')]])));

// 11. 1-field and 3-field record functions (verify small sizes unified too)
const bumpRec1Ty = new Func([rec1Ty], rec1Ty);
const bumpRec1 = typed(bumpRec1Ty, new Abs([p('r', 0)],
  mkRec(rec1Ty, [['solo', addI(prop(iTy, loc(rec1Ty, 'r', 0), 'solo'), litI(7))]])));

const stepMix3Ty = new Func([iTy, mix3Ty], mix3Ty);
const stepMix3 = typed(stepMix3Ty, new Abs([p('k', 0), p('m', 1)],
  mkRec(mix3Ty, [
    ['active', prop(bTy, loc(mix3Ty, 'm', 1), 'active')],
    ['energy', addN(prop(nTy, loc(mix3Ty, 'm', 1), 'energy'), litN(0.5))],
    ['tag', addI(prop(iTy, loc(mix3Ty, 'm', 1), 'tag'), loc(iTy, 'k', 0))],
  ])));

// 12. UnboxedClosedRecord local scalar & nested projections (Helpers.purs bb2d608):
//     Local LetRec helper functions taking & returning closed records populate
//     reuseContext.localUnboxedFns with UnboxedClosedRecord, so `let u = helper ...`
//     binds `u` in unboxedVars as UnboxedClosedRecord (NOT directRecPtrVars).
//     a) Mix12: Int, Number, Boolean, Char, newtype, embedded FieldRecord (Pt),
//        IEEE-754 (-0.0, NaN, +-Inf), String, ValueEnum, and heap ADT.
const mkMix12LocalTy = new Func([iTy, mix12Ty], mix12Ty);
const letUnboxedMix12Ty = new Func([iTy, mix12Ty], mix12Ty);
const letUnboxedMix12 = typed(letUnboxedMix12Ty, new Abs([p('k', 0), p('m0', 1)],
  new LetRec(2, [
    new Tuple('mkLocal', typed(mkMix12LocalTy, new Abs([p('a', 3), p('m', 4)],
      updRec(mix12Ty, loc(mix12Ty, 'm', 4), [
        ['a0_int', addI(prop(iTy, loc(mix12Ty, 'm', 4), 'a0_int'), loc(iTy, 'a', 3))],
        ['a1_num', addN(prop(nTy, loc(mix12Ty, 'm', 4), 'a1_num'), litN(2.5))],
      ])))),
    new Tuple('mkBump', typed(mkMix12LocalTy, new Abs([p('a', 5), p('m', 6)],
      typed(mix12Ty, new App(loc(mkMix12LocalTy, 'mkLocal', 2), [loc(iTy, 'a', 5), loc(mix12Ty, 'm', 6)]))))),
  ], new Let(new Just('u'), 7,
    typed(mix12Ty, new App(loc(mkMix12LocalTy, 'mkBump', 2), [loc(iTy, 'k', 0), loc(mix12Ty, 'm0', 1)])),
    updRec(mix12Ty, loc(mix12Ty, 'u', 7), [
      ['a0_int', addI(
        prop(iTy, loc(mix12Ty, 'u', 7), 'a0_int'),
        typed(iTy, new Branch([
          new Pair(prop(bTy, loc(mix12Ty, 'u', 7), 'a2_bool'),
            typed(iTy, new Branch([
              new Pair(eqC(prop(cTy, loc(mix12Ty, 'u', 7), 'a3_ch'), litC('Z')), litI(10)),
            ], litI(1)))),
        ], litI(0))),
      )],
      ['a1_num', addN(
        addN(prop(nTy, loc(mix12Ty, 'u', 7), 'a1_num'), prop(meterTy, loc(mix12Ty, 'u', 7), 'a7_meter')),
        addN(
          prop(nTy, prop(ptTy, loc(mix12Ty, 'u', 7), 'a8_pt'), 'px'),
          prop(nTy, prop(ptTy, loc(mix12Ty, 'u', 7), 'a8_pt'), 'py'),
        ),
      )],
    ])))));

//     b) Nest5 (5 fields -> UnboxedClosedRecord via local LetRec helper) exercising:
//        - depth-4 embedded FieldRecord chain (n5.d3.mid.inner.hi)
//        - boxed >64B child record chain (n5.big.bc0 + n5.big.bc8)
//        - erased Any-typed UnboxedClosedRecord fallback (loc(anyTy, 'n5', 10).idx)
const mkNest5Ty = new Func([iTy, bigChildTy], nest5Ty);
const letUnboxedNestedTy = new Func([iTy, bigChildTy], nTy);
const letUnboxedNested = typed(letUnboxedNestedTy, new Abs([p('k', 0), p('bc', 1)],
  new LetRec(2, [
    new Tuple('mkN5', typed(mkNest5Ty, new Abs([p('a', 3), p('b', 4)],
      mkRec(nest5Ty, [
        ['big', loc(bigChildTy, 'b', 4)],
        ['d3', mkRec(d3Ty, [
          ['mid', mkRec(d2Ty, [
            ['bias', addI(loc(iTy, 'a', 3), litI(10))],
            ['inner', mkRec(laneTy, [['hi', addI(loc(iTy, 'a', 3), litI(1))], ['lo', addI(loc(iTy, 'a', 3), litI(2))]])],
          ])],
          ['scale', addI(loc(iTy, 'a', 3), litI(3))],
        ])],
        ['flag', litB(true)],
        ['idx', addI(loc(iTy, 'a', 3), litI(7))],
        ['val', litN(2.5)],
      ])))),
    new Tuple('wrapN5', typed(mkNest5Ty, new Abs([p('a', 5), p('b', 6)],
      typed(nest5Ty, new App(loc(mkNest5Ty, 'mkN5', 2), [loc(iTy, 'a', 5), loc(bigChildTy, 'b', 6)]))))),
  ], new Let(new Just('n5'), 7,
    typed(nest5Ty, new App(loc(mkNest5Ty, 'wrapN5', 2), [loc(iTy, 'k', 0), loc(bigChildTy, 'bc', 1)])),
    typed(nTy, new Branch([
      new Pair(prop(bTy, loc(nest5Ty, 'n5', 7), 'flag'),
        typed(nTy, new Branch([
          new Pair(
            eqI(
              prop(iTy, loc(anyTy, 'n5', 7), 'idx'),
              addI(
                prop(iTy, loc(nest5Ty, 'n5', 7), 'idx'),
                subI(
                  addI(
                    prop(iTy, prop(laneTy, prop(d2Ty, prop(d3Ty, loc(nest5Ty, 'n5', 7), 'd3'), 'mid'), 'inner'), 'hi'),
                    prop(iTy, prop(laneTy, prop(d2Ty, prop(d3Ty, loc(nest5Ty, 'n5', 7), 'd3'), 'mid'), 'inner'), 'lo'),
                  ),
                  addI(
                    prop(iTy, prop(laneTy, prop(d2Ty, prop(d3Ty, loc(nest5Ty, 'n5', 7), 'd3'), 'mid'), 'inner'), 'hi'),
                    prop(iTy, prop(laneTy, prop(d2Ty, prop(d3Ty, loc(nest5Ty, 'n5', 7), 'd3'), 'mid'), 'inner'), 'lo'),
                  ),
                ),
              ),
            ),
            addN(
              prop(nTy, loc(nest5Ty, 'n5', 7), 'val'),
              addN(
                prop(nTy, prop(bigChildTy, loc(nest5Ty, 'n5', 7), 'big'), 'bc0'),
                prop(nTy, prop(bigChildTy, loc(nest5Ty, 'n5', 7), 'big'), 'bc8'),
              ),
            )),
        ], litN(-999.0)))),
    ], litN(-888.0)))))));

const arities = mapFromFoldable(ordString)(foldableArray)([
  new Tuple(`${M}_Red`, colorTy),
  new Tuple(`${M}_Green`, colorTy),
  new Tuple(`${M}_Blue`, colorTy),
  new Tuple(`${M}_BoxInt`, new Func([iTy], boxTagTy)),
  new Tuple(`${M}_readD3`, readD3Ty),
  new Tuple(`${M}_readWrapBig`, readWrapBigTy),
  new Tuple(`${M}_mkWide8`, mkWide8Ty),
  new Tuple(`${M}_sumWide64`, sumWide64Ty),
  new Tuple(`${M}_stepState25`, stepState25Ty),
  new Tuple(`${M}_runState25`, runState25Ty),
  new Tuple(`${M}_runAndDigest`, runAndDigestTy),
  new Tuple(`${M}_loopMix12`, loopMix12Ty),
  new Tuple(`${M}_aliasUpdateMix12`, aliasUpdateMix12Ty),
  new Tuple(`${M}_bumpHuge65`, bumpHuge65Ty),
  new Tuple(`${M}_bumpRec1`, bumpRec1Ty),
  new Tuple(`${M}_stepMix3`, stepMix3Ty),
  new Tuple(`${M}_letUnboxedMix12`, letUnboxedMix12Ty),
  new Tuple(`${M}_letUnboxedNested`, letUnboxedNestedTy),
]);

const rustCode = codegenModuleWithLayouts(typedLayouts)({
  threaded: false,
  moduleValues: emptySet,
  moduleExports: setFromFoldable(foldableArray)(ordString)([
    'Red', 'Green', 'Blue', 'BoxInt',
    'readD3', 'readWrapBig', 'mkWide8', 'sumWide64',
    'stepState25', 'runState25', 'runAndDigest',
    'loopMix12', 'aliasUpdateMix12', 'bumpHuge65',
    'bumpRec1', 'stepMix3',
    'letUnboxedMix12', 'letUnboxedNested',
  ]),
  fieldRenames: emptyMap,
  knownRecordShapes: shapes,
  jsonSchemas: false,
  jsonLayouts: false,
  jsonArrays: false,
  uncurriedFns: emptySet,
  externalStrBorrowFns: emptyMap,
})(valueEnums)(arities)(emptyMap)(coreMod)({
  name: M,
  foreign: emptySet,
  bindings: [
    { recursive: false, bindings: [new Tuple('readD3', readD3)] },
    { recursive: false, bindings: [new Tuple('readWrapBig', readWrapBig)] },
    { recursive: false, bindings: [new Tuple('mkWide8', mkWide8)] },
    { recursive: false, bindings: [new Tuple('sumWide64', sumWide64)] },
    { recursive: false, bindings: [new Tuple('stepState25', stepState25)] },
    { recursive: false, bindings: [new Tuple('runState25', runState25)] },
    { recursive: false, bindings: [new Tuple('runAndDigest', runAndDigest)] },
    { recursive: true, bindings: [new Tuple('loopMix12', loopMix12)] },
    { recursive: false, bindings: [new Tuple('aliasUpdateMix12', aliasUpdateMix12)] },
    { recursive: false, bindings: [new Tuple('bumpHuge65', bumpHuge65)] },
    { recursive: false, bindings: [new Tuple('bumpRec1', bumpRec1)] },
    { recursive: false, bindings: [new Tuple('stepMix3', stepMix3)] },
    { recursive: false, bindings: [new Tuple('letUnboxedMix12', letUnboxedMix12)] },
    { recursive: false, bindings: [new Tuple('letUnboxedNested', letUnboxedNested)] },
  ],
});

test('structural assertions: physical bounds, nested FieldRecord, FlatRecFns, TCO, and >2048B fallback', () => {
  // Physical size & eligibility predicates
  const wrappedLayouts = fromCopyLayouts(typedLayouts);
  assert.equal(recordStackBytes(wrappedLayouts)(recName(laneKeys))(laneKeys), 8);
  assert.equal(isInlineCopyRecord(wrappedLayouts)(recName(laneKeys))(laneKeys), true);
  assert.equal(recordStackBytes(wrappedLayouts)(recName(st25Keys))(st25Keys), 200);
  assert.equal(isAllCopyRecord(wrappedLayouts)(recName(st25Keys))(st25Keys), true);
  assert.equal(isStackEligibleRecord(wrappedLayouts)(recName(st25Keys))(st25Keys), true);
  assert.equal(isInlineCopyRecord(wrappedLayouts)(recName(st25Keys))(st25Keys), false);
  assert.equal(recordStackBytes(wrappedLayouts)(recName(wide64Keys))(wide64Keys), 256);
  assert.equal(isStackEligibleRecord(wrappedLayouts)(recName(wide64Keys))(wide64Keys), true);
  assert.equal(recordStackBytes(wrappedLayouts)(recName(huge65Keys))(huge65Keys), 2080);
  assert.equal(isStackEligibleRecord(wrappedLayouts)(recName(huge65Keys))(huge65Keys), false);

  const preludeSample = codegenPreludeWithRenamesAndLayouts(emptyMap)(typedLayouts)(shapesArr);
  assert.match(preludeSample, /pub l00: Record_hi_lo,/, 'State25 must embed Lane directly');
  assert.match(preludeSample, /pub mid: Record_bias_inner,/, 'D3 must embed D2 directly (depth 2)');
  assert.match(preludeSample, /pub big: (?:std::option::)?Option<UnknownType>,/, 'WrapBig must keep >64B BigChild boxed');
  assert.match(preludeSample, /pub a8_pt: Record_px_py,/, 'Mix12 must embed Pt directly');
  assert.match(preludeSample, /pub a5_enum: u8,/, 'Mix12 must store Color as u8 FieldValueEnum');

  assert.match(rustCode, /fn ClosedRecUnified_readD3__flatrec\(/, 'scalar reader readD3 must emit __flatrec');
  assert.match(rustCode, /purs_local_0\.mid\.inner\.hi/, 'readD3__flatrec must read depth-3 nested field directly');
  assert.match(rustCode, /fn ClosedRecUnified_mkWide8__flatrec\(/, '0-rec-param >4-field constructor mkWide8 must emit __flatrec');
  assert.match(rustCode, /fn ClosedRecUnified_sumWide64__flatrec\(/, '64-field scalar reader sumWide64 must emit __flatrec');
  assert.match(rustCode, /fn ClosedRecUnified_stepState25__flatrec\(/, 'large State25 step must emit __flatrec');
  assert.match(rustCode, /fn purs_local_\d+(?:_s\d+)?_impl\([^)]*&purust_core::Record_hi_lo\) -> Record_hi_lo/, 'local helper mixLane must take &Record_hi_lo and return Record_hi_lo');
  assert.match(rustCode, /fn ClosedRecUnified_runState25__flatrec\(/, 'point-free LetRec wrapper runState25 must emit __flatrec');
  assert.match(rustCode, /fn ClosedRecUnified_runAndDigest__flatrec\(/, 'runAndDigest must emit __flatrec');
  assert.match(rustCode, /let mut __fr_purs_local_\d+[^:]*: purust_core::Record_l00_/, 'LetRec Right binding fin must stay unboxed on stack');
  assert.match(rustCode, /fn ClosedRecUnified_loopMix12__flatrec\(mut purs_local_0: i64, mut purs_local_1: purust_core::Record_/, 'self-rec TCO loopMix12 must emit owned rec_own __flatrec');
  assert.match(rustCode, /purs_local_1\.a0_int = /, 'dead owned Mix12 Update in TCO loop must mutate in place without cloning');
  assert.doesNotMatch(rustCode, /fn ClosedRecUnified_bumpHuge65__flatrec\(/, 'over-budget >2048B record must NOT emit __flatrec');
  // UnboxedClosedRecord direct scalar & nested projections (bb2d608)
  assert.match(rustCode, /let mut purs_local_7: Record_a0_int_/, 'letUnboxedMix12 must bind Mix12 in unboxedVars as UnboxedClosedRecord');
  assert.match(rustCode, /let mut purs_local_7: Record_big_d3_flag_idx_val/, 'letUnboxedNested must bind Nest5 in unboxedVars as UnboxedClosedRecord');
  assert.match(rustCode, /\/\* purust record: direct slot scalar \*\/\(\(\(purs_local_7\.a0_int\) as i64\)\)/, 'UnboxedClosedRecord Int scalar must read directly from stack struct');
  assert.match(rustCode, /\/\* purust record: direct slot scalar \*\/\(purs_local_7\.a2_bool\)/, 'UnboxedClosedRecord Boolean scalar must read directly from stack struct');
  assert.match(rustCode, /\/\* purust record: direct slot scalar \*\/\(purs_local_7\.a3_ch\)/, 'UnboxedClosedRecord Char scalar must read directly from stack struct');
  assert.match(rustCode, /\/\* purust record: direct slot scalar \*\/\(purs_local_7\.a7_meter\)/, 'UnboxedClosedRecord newtype/Number scalar must read directly from stack struct');
  assert.match(rustCode, /\/\* purust record: direct embedded scalar \*\/\(purs_local_7\.a8_pt\.px\)/, 'UnboxedClosedRecord embedded FieldRecord scalar must read directly');
  assert.match(rustCode, /\/\* purust record: direct embedded scalar \*\/\(\(\(purs_local_7\.d3\.mid\.inner\.hi\) as i64\)\)/, 'UnboxedClosedRecord depth-4 embedded scalar must read directly');
  assert.match(rustCode, /\/\* purust record: direct slot chain scalar \*\/\(\{ let __rb0 = \(purs_local_7\.big\.as_ref\(\)\.unwrap\(\)\)/, 'UnboxedClosedRecord boxed >64B child scalar chain must borrow Option<Value> cleanly');
  assert.doesNotMatch(rustCode, /&\(purs_local_7\)\.__purust_borrow_/, 'erased Any-typed UnboxedClosedRecord must never call __purust_borrow_* on stack struct');
});

function runMode(threaded) {
  const dir = mkdtempSync(join(tmpdir(), `purust-closedrec-${threaded ? 'arc' : 'rc'}-`));
  try {
    const preludeRaw = codegenPreludeWithRenamesAndLayouts(emptyMap)(typedLayouts)(shapesArr);
    const preludeSrc = threaded ? threadedPrelude(preludeRaw) : preludeRaw;
    const modSrc = threaded ? threadedRust(rustCode) : rustCode;
    const runtime = fileURLToPath(new URL('../../runtime/perceus_ptr/src/lib.rs', import.meta.url));
    const st25Name = recName(st25Keys);
    const wide64Name = recName(wide64Keys);
    const mix12Name = recName(mix12Keys);
    const huge65Name = recName(huge65Keys);
    const d2Name = recName(d2Keys);
    const d3Name = recName(d3Keys);
    const bigChildName = recName(bigChildKeys);
    const wrapBigName = recName(wrapBigKeys);
    const wide8Name = recName(wide8Keys);

    const threadedCheck = threaded ? `
    fn assert_send_sync<T: Send + Sync>() {}
    assert_send_sync::<Value>();
    let shared_m12 = mk_mix12(10, 1.5, -0.0, f64::NAN, "shared");
    let shared_st25 = mk_zero_st25();
    let shared_h65 = mk_huge65("orig");
    let handles: Vec<_> = (0..4).map(|tid| {
        let m_c = shared_m12.clone();
        let s_c = shared_st25.clone();
        let h_c = shared_h65.clone();
        std::thread::spawn(move || {
            let out_m = ${M}_loopMix12(tid as i64 + 5, m_c);
            let expected_sum = 10 + (tid as i64 + 5) * (tid as i64 + 6) / 2;
            assert_eq!(out_m.get_a0_int().unwrap_int(), expected_sum);
            assert_eq!(out_m.get_a4_str().unwrap_string_ref(), "shared");
            let b0 = out_m.get_b0_negz().unwrap_number();
            assert!(b0 == 0.0 && (1.0 / b0).is_infinite() && (1.0 / b0).is_sign_negative());
            assert!(out_m.get_b1_nan().unwrap_number().is_nan());
            let dig = ${M}_runAndDigest(s_c);
            assert_eq!(dig, expected_digest);
            let h2 = ${M}_bumpHuge65(h_c);
            assert_eq!(h2.get_h00().unwrap_string_ref(), "changed");
            assert_eq!(h2.get_h01().unwrap_string_ref(), "orig");
        })
    }).collect();
    for h in handles { h.join().unwrap(); }
    assert_eq!(shared_m12.get_a0_int().unwrap_int(), 10, "shared Mix12 must remain unmodified across threads");
    assert_eq!(shared_h65.get_h00().unwrap_string_ref(), "orig", "shared Huge65 must remain unmodified");
` : '';

    const harness = `${preludeSrc}
extern crate self as purust_core;
#[path = ${JSON.stringify(runtime)}] mod perceus_ptr;

${modSrc}

const _: () = assert!(std::mem::size_of::<purust_core::Value>() == 24);
fn assert_copy<T: Copy>() {}

fn mk_zero_st25() -> Value {
    purust_core::${st25Name}::into_value(purust_core::${st25Name}::default())
}

fn mk_mix12(a0: i32, a1: f64, negz: f64, nan_v: f64, label: &str) -> Value {
    let mut r = purust_core::${mix12Name}::default();
    r.a0_int = a0;
    r.a1_num = a1;
    r.a2_bool = true;
    r.a3_ch = 'Z';
    r.a4_str = Some(Value::String(label.to_string()));
    r.a5_enum = 1u8; // Green
    r.a6_adt = Some(Value::box_shared(${threaded ? 'std::sync::Arc' : 'std::rc::Rc'}::new(BoxTag::BoxInt(42))));
    r.a7_meter = 10.0;
    r.a8_pt = Record_px_py { px: 2.0, py: 3.0 };
    r.a9_pt2 = Record_px_py { px: f64::INFINITY, py: f64::NEG_INFINITY };
    r.b0_negz = negz;
    r.b1_nan = nan_v;
    purust_core::${mix12Name}::into_value(r)
}

fn mk_huge65(s: &str) -> Value {
    let mut r = purust_core::${huge65Name}::default();
    ${huge65Keys.map(k => `r.${k} = Some(Value::String(s.to_string()));`).join('\n    ')}
    purust_core::${huge65Name}::into_value(r)
}

fn main() {
    purust_core::__purust_init_value_enums([Color::__purust_box_u8], [Color::__purust_unbox_u8]);
    // 1. Static Copy & byte-size guarantees
    assert_copy::<Record_hi_lo>();
    assert_copy::<Record_px_py>();
    assert_copy::<${d3Name}>();
    assert_copy::<${st25Name}>();
    assert_copy::<${wide64Name}>();
    assert_eq!(std::mem::size_of::<Record_hi_lo>(), 8);
    assert_eq!(std::mem::size_of::<${st25Name}>(), 200);
    assert_eq!(std::mem::size_of::<${wide64Name}>(), 256);

    // 2. Depth-3 nested Copy record read
    let d3 = purust_core::${d3Name}::into_value(${d3Name} {
        mid: ${d2Name} { bias: 10, inner: Record_hi_lo { hi: 3, lo: 4 } },
        scale: 5,
    });
    assert_eq!(${M}_readD3(d3), 22);

    // 3. >64B child record stays boxed and preserves exact f64 values (+Inf, -Inf)
    let bc = purust_core::${bigChildName}::into_value(${bigChildName} {
        bc0: 12.5, bc1: 0.0, bc2: 0.0, bc3: 0.0, bc4: 0.0, bc5: 0.0, bc6: 0.0, bc7: 0.0, bc8: -2.25,
    });
    let wb = purust_core::${wrapBigName}::into_value(${wrapBigName} { big: Some(bc), tag: 9 });
    assert_eq!(${M}_readWrapBig(wb), 10.25);

    // 4. 0-rec-param >4-field constructor (Wide8)
    let w8 = ${M}_mkWide8(10);
    assert_eq!(w8.get_w0().unwrap_int(), 10);
    assert_eq!(w8.get_w7().unwrap_int(), 17);
    let w8_direct: ${wide8Name} = ${M}_mkWide8__flatrec(20);
    assert_eq!(w8_direct.w0, 20);
    assert_eq!(w8_direct.w7, 27);

    // 5. 64-field record (256B Copy <= 2048B)
    let mut w64 = ${wide64Name}::default();
    ${wide64Keys.map((k, i) => `w64.${k} = ${i + 1};`).join('\n    ')}
    assert_eq!(${M}_sumWide64(purust_core::${wide64Name}::into_value(w64)), 64 * 65 / 2);

    // 6. State25 (25 nested Lanes = 200B Copy): local helper + point-free LetRec TCO + Right LetRec
    // Expected for 4 * 8 = 32 rounds:
    // Each call to runState25 runs r = 0..8:
    //   l00.hi ^= (r + 0) for r=0..7 => 0^1^2^3^4^5^6^7 = 0 (over 4 calls: still 0)
    //   l24.lo += (24 + 1) = 25 per step => 25 * 8 * 4 = 800
    let expected_digest: i64 = 800;
    assert_eq!(${M}_runAndDigest(mk_zero_st25()), expected_digest);

    // 7. 12-field mixed non-Copy record: TCO dead in-place Update + IEEE-754 NaN / -0.0 / +-Inf + ValueEnum + ADT + Char + String + newtype
    let m0 = mk_mix12(5, 1.0, -0.0, f64::NAN, "keep-me");
    let m1 = ${M}_loopMix12(10, m0.clone());
    assert_eq!(m0.get_a0_int().unwrap_int(), 5, "original cloned Mix12 must stay unchanged");
    assert_eq!(m1.get_a0_int().unwrap_int(), 5 + 55);
    assert_eq!(m1.get_a1_num().unwrap_number(), 1.0 + 10.0 * 0.5);
    assert_eq!(m1.get_a2_bool().unwrap_bool(), true);
    assert_eq!(m1.get_a3_ch().unwrap_char(), 'Z');
    assert_eq!(m1.get_a4_str().unwrap_string_ref(), "keep-me");
    assert_eq!(m1.get_a7_meter().unwrap_number(), 10.0 + 10.0 * 0.25);
    let pt1 = m1.get_a8_pt();
    assert_eq!(pt1.get_px().unwrap_number(), 12.0);
    assert_eq!(pt1.get_py().unwrap_number(), -2.0);
    let pt2 = m1.get_a9_pt2();
    assert!(pt2.get_px().unwrap_number().is_infinite() && pt2.get_px().unwrap_number().is_sign_positive());
    assert!(pt2.get_py().unwrap_number().is_infinite() && pt2.get_py().unwrap_number().is_sign_negative());
    let negz = m1.get_b0_negz().unwrap_number();
    assert!(negz == 0.0 && (1.0 / negz).is_infinite() && (1.0 / negz).is_sign_negative(), "-0.0 sign bit must survive TCO record updates");
    assert!(m1.get_b1_nan().unwrap_number().is_nan(), "NaN must survive TCO record updates");
    assert!(matches!(m1.get_a5_enum().unwrap_class::<Color>(), Color::Green));
    assert!(matches!(m1.get_a6_adt().unwrap_class::<BoxTag>(), BoxTag::BoxInt(42)));

    // 8. Live-base aliasing preservation on non-Copy Mix12 Update
    // m.a0_int = 7, m2.a0_int = 107 => 7 + 107 + 1 = 115 (if aliased bug, would be 107 + 107 - 999)
    let m_alias = mk_mix12(7, 0.0, -0.0, f64::NAN, "orig");
    assert_eq!(${M}_aliasUpdateMix12(m_alias.clone()), 115);
    assert_eq!(m_alias.get_a0_int().unwrap_int(), 7);
    assert_eq!(m_alias.get_a4_str().unwrap_string_ref(), "orig");

    // 9. Over-budget record (>2048B = 65 boxed fields) clean boxed fallback
    let h0 = mk_huge65("init");
    let h1 = ${M}_bumpHuge65(h0.clone());
    assert_eq!(h0.get_h00().unwrap_string_ref(), "init");
    assert_eq!(h1.get_h00().unwrap_string_ref(), "changed");
    assert_eq!(h1.get_h32().unwrap_string_ref(), "init");
    assert_eq!(h1.get_h64().unwrap_string_ref(), "tail");

    // 10. 1-field and 3-field closed records
    let r1 = ${M}_bumpRec1(purust_core::Record_solo::into_value(Record_solo { solo: 3 }));
    assert_eq!(r1.get_solo().unwrap_int(), 10);
    let m3 = ${M}_stepMix3(4, purust_core::Record_active_energy_tag::into_value(Record_active_energy_tag { active: true, energy: -0.0, tag: 2 }));
    assert_eq!(m3.get_tag().unwrap_int(), 6);
    assert_eq!(m3.get_energy().unwrap_number(), 0.5);

    // 11. UnboxedClosedRecord local scalar & nested projections (Int/Number/Boolean/Char/newtype/FieldRecord/boxed child/IEEE-754/String/ValueEnum/ADT/erased Any fallback)
    let um0 = mk_mix12(5, 1.0, -0.0, f64::NAN, "unboxed-local");
    let um1 = ${M}_letUnboxedMix12(10, um0.clone());
    // mkLocal(10, um0): a0_int = 15, a1_num = 3.5, a7_meter = 10.0, a8_pt = (2.0, 3.0)
    // letUnboxedMix12: a0_int = 15 + 10 = 25, a1_num = 3.5 + 10.0 + 2.0 + 3.0 = 18.5
    assert_eq!(um0.get_a0_int().unwrap_int(), 5, "original cloned Mix12 must stay unchanged");
    assert_eq!(um1.get_a0_int().unwrap_int(), 25);
    assert_eq!(um1.get_a1_num().unwrap_number(), 18.5);
    assert_eq!(um1.get_a2_bool().unwrap_bool(), true);
    assert_eq!(um1.get_a3_ch().unwrap_char(), 'Z');
    assert_eq!(um1.get_a4_str().unwrap_string_ref(), "unboxed-local");
    let um_negz = um1.get_b0_negz().unwrap_number();
    assert!(um_negz == 0.0 && (1.0 / um_negz).is_infinite() && (1.0 / um_negz).is_sign_negative());
    assert!(um1.get_b1_nan().unwrap_number().is_nan());
    let um_pt2 = um1.get_a9_pt2();
    assert!(um_pt2.get_px().unwrap_number().is_infinite() && um_pt2.get_px().unwrap_number().is_sign_positive());
    assert!(um_pt2.get_py().unwrap_number().is_infinite() && um_pt2.get_py().unwrap_number().is_sign_negative());
    assert!(matches!(um1.get_a5_enum().unwrap_class::<Color>(), Color::Green));
    assert!(matches!(um1.get_a6_adt().unwrap_class::<BoxTag>(), BoxTag::BoxInt(42)));

    let bc_u = purust_core::${bigChildName}::into_value(${bigChildName} {
        bc0: 15.5, bc1: 0.0, bc2: 0.0, bc3: 0.0, bc4: 0.0, bc5: 0.0, bc6: 0.0, bc7: 0.0, bc8: -3.25,
    });
    assert_eq!(${M}_letUnboxedNested(2, bc_u), 14.75);

    ${threadedCheck}
}
`;

    const rsPath = join(dir, 'main.rs');
    const binPath = join(dir, 'main');
    writeFileSync(rsPath, harness);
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

test('unified closed-record fns, nested FieldRecord, TCO, IEEE-754, aliasing, and >2048B fallback in Rc mode', () => {
  runMode(false);
});

test('unified closed-record fns, nested FieldRecord, TCO, IEEE-754, aliasing, and >2048B fallback in Arc (--threaded) mode', () => {
  runMode(true);
});
