// Generalized multi-type regression tests for:
// 1. Multi-shape boxed record compile-time u16 field ID dispatch (__purust_v_borrow_id / borrow_id)
//    plus DynamicRecord fallback across Int, Number (NaN/-0.0/+-Inf), String (empty/SSO/heap/Unicode),
//    Boolean, nested Record, ADT, and newtype.
// 2. Array.filter, Array.any, Array.all, Array.foldl, Array.map (shared & unique), Array.mapMaybe:
//    element type refinement when callback param is Any, record-field-only element borrowing
//    (eliminating per-element Value clones on shared loops), and closure-capture safety guards.
// 3. Data.Map.insert (OrdString) with PursString keys (__purust_map_insert_purs_str) vs LitString
//    and StackStr guards, across empty/<=7B/8-15B/>15B/>32B/Unicode keys, overwrites, AVL promotion,
//    and persistent snapshot immutability.
// All tests execute in both Rc (single-threaded) and Arc (--threaded) modes.
import assert from 'node:assert/strict';
import test from 'node:test';
import { mkdtempSync, writeFileSync, rmSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { spawnSync } from 'node:child_process';
import { fileURLToPath } from 'node:url';
import { codegenModuleWithLayouts, codegenPreludeWithRenamesAndLayouts } from '../../output/Purust.CodeGen/index.js';
import { emitMapRuntimeHelpers } from '../../output/Purust.MapIntrinsics/index.js';
import { empty as emptyMap, fromFoldable as mapFromFoldable } from '../../output/Data.Map/index.js';
import { empty as emptySet, fromFoldable as setFromFoldable } from '../../output/Data.Set/index.js';
import { foldableArray } from '../../output/Data.Foldable/index.js';
import { ordString } from '../../output/Data.Ord/index.js';
import { Just, Nothing } from '../../output/Data.Maybe/index.js';
import { Tuple } from '../../output/Data.Tuple/index.js';
import { FieldInt, FieldNumber, FieldBoolean } from '../../output/Purust.Analysis.RecordLayouts/index.js';
import {
  ADT, Any, Array as ArrTy, Boolean as Bool, Func, Int, LitBoolean, LitInt, LitNumber, LitString,
  Number as Num, Qualified, Record, Row, String as Str, Unit,
} from '../../output/PureScript.Backend.Optimizer.CoreFn/index.js';
import {
  Abs, Accessor, App, Branch, CtorSaturated, GetProp, Let, Lit, Local, Op1, Op2, OpAdd, OpEq,
  OpGt, OpIntNum, OpIntOrd, OpIsTag, OpNumberNum, OpNumberOrd, OpStringAppend, OpStringOrd, Pair, PrimOp,
  Typed, UncurriedApp, Var,
} from '../../output/PureScript.Backend.Optimizer.Syntax/index.js';
import { threadedPrelude, threadedRust } from '../../src/Purust/Threading.js';

const M = 'RecordFieldIdArrayMapBorrow';
const iTy = Int.value;
const nTy = Num.value;
const bTy = Bool.value;
const sTy = Str.value;
const uTy = Unit.value;
const anyTy = Any.value;
const mapTy = new ADT('Map', ['Data', 'Map', 'Internal', 'Map'], [anyTy, anyTy]);
const maybeTy = new ADT('Maybe', ['Data', 'Maybe', 'Maybe'], [anyTy]);
const ordTy = new ADT('Ord', ['Data', 'Ord', 'Ord'], [anyTy]);

// Four distinct closed record shapes sharing "name" (and overlapping "val", "flag", "score"):
// Shape A: { flag :: Boolean, name :: String, score :: Number, val :: Int }
// Shape B: { adt :: Maybe, name :: String, nested :: { tag :: Int, text :: String }, val :: Int }
// Shape C: { extra :: Boolean, name :: String }
// Shape D (nested): { tag :: Int, text :: String }
const recNestedTy = new Record(new Row([
  new Tuple('tag', iTy),
  new Tuple('text', sTy),
], Nothing.value));

const recShapeATy = new Record(new Row([
  new Tuple('flag', bTy),
  new Tuple('name', sTy),
  new Tuple('score', nTy),
  new Tuple('val', iTy),
], Nothing.value));

const recShapeBTy = new Record(new Row([
  new Tuple('adt', maybeTy),
  new Tuple('name', sTy),
  new Tuple('nested', recNestedTy),
  new Tuple('val', iTy),
], Nothing.value));

const recShapeCTy = new Record(new Row([
  new Tuple('extra', bTy),
  new Tuple('name', sTy),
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
const gtN = (a, b) => typed(bTy, new PrimOp(new Op2(new OpNumberOrd(OpGt.value), a, b)));
const eqS = (a, b) => typed(bTy, new PrimOp(new Op2(new OpStringOrd(OpEq.value), a, b)));
const appS = (a, b) => typed(sTy, new PrimOp(new Op2(OpStringAppend.value, a, b)));
const getProp = (fTy, base, k) => typed(fTy, new Accessor(base, new GetProp(k)));

// 1. Polymorphic (open-row / Any) field readers over multi-shape boxed records:
//    readName :: forall r. { name :: String | r } -> String
//    readVal  :: forall r. { val :: Int | r } -> Int
const readNameTy = new Func([anyTy], sTy);
const readName = typed(readNameTy, new Abs([p('r', 0)],
  getProp(sTy, loc(anyTy, 'r', 0), 'name')));

const readValTy = new Func([anyTy], iTy);
const readVal = typed(readValTy, new Abs([p('r', 0)],
  getProp(iTy, loc(anyTy, 'r', 0), 'val')));

const readScoreTy = new Func([anyTy], nTy);
const readScore = typed(readScoreTy, new Abs([p('r', 0)],
  getProp(nTy, loc(anyTy, 'r', 0), 'score')));

const readAdtTy = new Func([anyTy], maybeTy);
const readAdt = typed(readAdtTy, new Abs([p('r', 0)],
  getProp(maybeTy, loc(anyTy, 'r', 0), 'adt')));

// 2. Array.filter with Any-typed callback param over Array ShapeA (only reads r.flag)
const filterFlagTy = new Func([new ArrTy(recShapeATy)], new ArrTy(recShapeATy));
const filterFlag = typed(filterFlagTy, new Abs([p('xs', 0)],
  typed(new ArrTy(recShapeATy), new App(new Var(q('filter', 'Data.Array')), [
    typed(new Func([anyTy], bTy), new Abs([p('el', 1)],
      getProp(bTy, loc(anyTy, 'el', 1), 'flag'))),
    loc(new ArrTy(recShapeATy), 'xs', 0),
  ]))));

// 3. Array.any with Any-typed callback param over Array ShapeA (reads r.score > threshold)
const anyScoreAboveTy = new Func([nTy, new ArrTy(recShapeATy)], bTy);
const anyScoreAbove = typed(anyScoreAboveTy, new Abs([p('lim', 0), p('xs', 1)],
  typed(bTy, new App(new Var(q('any', 'Data.Array')), [
    typed(new Func([anyTy], bTy), new Abs([p('el', 2)],
      gtN(getProp(nTy, loc(anyTy, 'el', 2), 'score'), loc(nTy, 'lim', 0)))),
    loc(new ArrTy(recShapeATy), 'xs', 1),
  ]))));

// 4. Array.all with Any-typed callback param over Array ShapeA (reads r.name == target)
const allNameEqTy = new Func([sTy, new ArrTy(recShapeATy)], bTy);
const allNameEq = typed(allNameEqTy, new Abs([p('want', 0), p('xs', 1)],
  typed(bTy, new App(new Var(q('all', 'Data.Array')), [
    typed(new Func([anyTy], bTy), new Abs([p('el', 2)],
      eqS(getProp(sTy, loc(anyTy, 'el', 2), 'name'), loc(sTy, 'want', 0)))),
    loc(new ArrTy(recShapeATy), 'xs', 1),
  ]))));

// 5. Array.map with Any-typed callback param over Array ShapeA (only reads r.name -> String)
const mapNamesTy = new Func([new ArrTy(recShapeATy)], new ArrTy(sTy));
const mapNames = typed(mapNamesTy, new Abs([p('xs', 0)],
  typed(new ArrTy(sTy), new App(new Var(q('arrayMap', 'Data.Functor')), [
    typed(new Func([anyTy], sTy), new Abs([p('el', 1)],
      getProp(sTy, loc(anyTy, 'el', 1), 'name'))),
    loc(new ArrTy(recShapeATy), 'xs', 0),
  ]))));

// 6. Array.map where callback CAPTURES the record parameter inside a closure:
//    must NOT borrow `el` as `&Value` across closure capture!
const mapThunksTy = new Func([new ArrTy(recShapeATy)], new ArrTy(new Func([uTy], sTy)));
const mapThunks = typed(mapThunksTy, new Abs([p('xs', 0)],
  typed(new ArrTy(new Func([uTy], sTy)), new App(new Var(q('arrayMap', 'Data.Functor')), [
    typed(new Func([anyTy], new Func([uTy], sTy)), new Abs([p('el', 1)],
      typed(new Func([uTy], sTy), new Abs([p('_u', 2)],
        getProp(sTy, loc(anyTy, 'el', 1), 'name'))))),
    loc(new ArrTy(recShapeATy), 'xs', 0),
  ]))));

// 7. Array.foldl over Array ShapeA summing r.val (Int) and r.score (Number)
const foldSumValTy = new Func([new ArrTy(recShapeATy)], iTy);
const foldSumVal = typed(foldSumValTy, new Abs([p('xs', 0)],
  typed(iTy, new UncurriedApp(new Var(q('foldlArray', 'Data.Foldable')), [
    typed(new Func([iTy, anyTy], iTy), new Abs([p('acc', 1), p('el', 2)],
      addI(loc(iTy, 'acc', 1), getProp(iTy, loc(anyTy, 'el', 2), 'val')))),
    litI(0),
    loc(new ArrTy(recShapeATy), 'xs', 0),
  ]))));

const foldSumScoreTy = new Func([new ArrTy(recShapeATy)], nTy);
const foldSumScore = typed(foldSumScoreTy, new Abs([p('xs', 0)],
  typed(nTy, new UncurriedApp(new Var(q('foldlArray', 'Data.Foldable')), [
    typed(new Func([nTy, anyTy], nTy), new Abs([p('acc', 1), p('el', 2)],
      addN(loc(nTy, 'acc', 1), getProp(nTy, loc(anyTy, 'el', 2), 'score')))),
    litN(0.0),
    loc(new ArrTy(recShapeATy), 'xs', 0),
  ]))));

// 8. Array.mapMaybe over Array ShapeB returning Just r.nested.text when r.val > 0
const mapMaybeTextTy = new Func([new ArrTy(recShapeBTy)], new ArrTy(sTy));
const mapMaybeText = typed(mapMaybeTextTy, new Abs([p('xs', 0)],
  typed(new ArrTy(sTy), new App(new Var(q('mapMaybe', 'Data.Array')), [
    typed(new Func([anyTy], maybeTy), new Abs([p('el', 1)],
      typed(maybeTy, new Branch([
        new Pair(
          typed(bTy, new PrimOp(new Op2(new OpIntOrd(OpGt.value), getProp(iTy, loc(anyTy, 'el', 1), 'val'), litI(0)))),
          typed(maybeTy, new CtorSaturated(q('Just', 'Data.Maybe'), 'Sum', 'Maybe', 'Just', [
            new Tuple('value0', getProp(sTy, getProp(recNestedTy, loc(anyTy, 'el', 1), 'nested'), 'text')),
          ])),
        ),
      ], typed(maybeTy, new CtorSaturated(q('Nothing', 'Data.Maybe'), 'Sum', 'Maybe', 'Nothing', [])))))),
    loc(new ArrTy(recShapeBTy), 'xs', 0),
  ]))));

// 9. Data.Map.insert (OrdString) with PursString key vs LitString key vs StackStr key
const insertPursKeyTy = new Func([sTy, anyTy, mapTy], mapTy);
const insertPursKey = typed(insertPursKeyTy, new Abs([p('k', 0), p('v', 1), p('m', 2)],
  typed(mapTy, new App(new Var(q('insert', 'Data.Map.Internal')), [
    new Var(q('ordString', 'Data.Ord')),
    loc(sTy, 'k', 0),
    loc(anyTy, 'v', 1),
    loc(mapTy, 'm', 2),
  ]))));

const insertLitKeyTy = new Func([anyTy, mapTy], mapTy);
const insertLitKey = typed(insertLitKeyTy, new Abs([p('v', 0), p('m', 1)],
  typed(mapTy, new App(new Var(q('insert', 'Data.Map.Internal')), [
    new Var(q('ordString', 'Data.Ord')),
    litS('static_key'),
    loc(anyTy, 'v', 0),
    loc(mapTy, 'm', 1),
  ]))));

const insertConcatKeyTy = new Func([sTy, anyTy, mapTy], mapTy);
const insertConcatKey = typed(insertConcatKeyTy, new Abs([p('suffix', 0), p('v', 1), p('m', 2)],
  typed(mapTy, new Let(
    new Just('k'), 3,
    appS(litS('pfx_'), loc(sTy, 'suffix', 0)),
    typed(mapTy, new App(new Var(q('insert', 'Data.Map.Internal')), [
      new Var(q('ordString', 'Data.Ord')),
      loc(sTy, 'k', 3),
      loc(anyTy, 'v', 1),
      loc(mapTy, 'm', 2),
    ])),
  ))));

// 10. Record string field borrowed directly in Map.lookup / Map.member / Map.insert (including aliasing rec.name + rec)
const lookupRecNameTy = new Func([recShapeATy, mapTy], maybeTy);
const lookupRecName = typed(lookupRecNameTy, new Abs([p('r', 0), p('m', 1)],
  typed(maybeTy, new App(new Var(q('lookup', 'Data.Map.Internal')), [
    new Var(q('ordString', 'Data.Ord')),
    getProp(sTy, loc(recShapeATy, 'r', 0), 'name'),
    loc(mapTy, 'm', 1),
  ]))));

const memberRecNameTy = new Func([recShapeATy, mapTy], bTy);
const memberRecName = typed(memberRecNameTy, new Abs([p('r', 0), p('m', 1)],
  typed(bTy, new App(new Var(q('member', 'Data.Map.Internal')), [
    new Var(q('ordString', 'Data.Ord')),
    getProp(sTy, loc(recShapeATy, 'r', 0), 'name'),
    loc(mapTy, 'm', 1),
  ]))));

const insertRecByNameTy = new Func([recShapeATy, mapTy], mapTy);
const insertRecByName = typed(insertRecByNameTy, new Abs([p('r', 0), p('m', 1)],
  typed(mapTy, new App(new Var(q('insert', 'Data.Map.Internal')), [
    new Var(q('ordString', 'Data.Ord')),
    getProp(sTy, loc(recShapeATy, 'r', 0), 'name'),
    loc(recShapeATy, 'r', 0),
    loc(mapTy, 'm', 1),
  ]))));

const tupleTy = new ADT('Tuple', ['Data', 'Tuple', 'Tuple'], [anyTy, anyTy]);

// Map.insertWith capturing `x` in combine AND passing `x` as val (both OrdInt & OrdString)
// Note: Data.Map.insertWith calls `combine existingVal newVal`.
const insertWithCapIntTy = new Func([iTy, anyTy, mapTy], mapTy);
const insertWithCapInt = typed(insertWithCapIntTy, new Abs([p('k', 0), p('x', 1), p('m', 2)],
  typed(mapTy, new App(new Var(q('insertWith', 'Data.Map.Internal')), [
    new Var(q('ordInt', 'Data.Ord')),
    typed(new Func([anyTy, anyTy], anyTy), new Abs([p('old', 3), p('_new', 4)],
      typed(tupleTy, new App(new Var(q('Tuple', 'Data.Tuple')), [
        loc(anyTy, 'x', 1),
        loc(anyTy, 'old', 3),
      ])))),
    loc(iTy, 'k', 0),
    loc(anyTy, 'x', 1),
    loc(mapTy, 'm', 2),
  ]))));

const insertWithCapStrTy = new Func([sTy, anyTy, mapTy], mapTy);
const insertWithCapStr = typed(insertWithCapStrTy, new Abs([p('k', 0), p('x', 1), p('m', 2)],
  typed(mapTy, new App(new Var(q('insertWith', 'Data.Map.Internal')), [
    new Var(q('ordString', 'Data.Ord')),
    typed(new Func([anyTy, anyTy], anyTy), new Abs([p('old', 3), p('_new', 4)],
      typed(tupleTy, new App(new Var(q('Tuple', 'Data.Tuple')), [
        loc(anyTy, 'x', 1),
        loc(anyTy, 'old', 3),
      ])))),
    loc(sTy, 'k', 0),
    loc(anyTy, 'x', 1),
    loc(mapTy, 'm', 2),
  ]))));
const arities = mapFromFoldable(ordString)(foldableArray)([
  new Tuple('Data_Maybe_Nothing', maybeTy),
  new Tuple('Data_Maybe_Just', new Func([anyTy], maybeTy)),
  new Tuple('Data_Tuple_Tuple', new Func([anyTy, anyTy], tupleTy)),
  new Tuple('Data_Map_Internal_Leaf', mapTy),
  new Tuple('Data_Map_Internal_Node', new Func([iTy, iTy, anyTy, anyTy, mapTy, mapTy], mapTy)),
  new Tuple('Data_Ord_ordInt', ordTy),
  new Tuple('Data_Ord_ordString', ordTy),
  new Tuple('Data_Unit_unit', uTy),
  new Tuple(`${M}_readName`, readNameTy),
  new Tuple(`${M}_readVal`, readValTy),
  new Tuple(`${M}_readScore`, readScoreTy),
  new Tuple(`${M}_readAdt`, readAdtTy),
  new Tuple(`${M}_filterFlag`, filterFlagTy),
  new Tuple(`${M}_anyScoreAbove`, anyScoreAboveTy),
  new Tuple(`${M}_allNameEq`, allNameEqTy),
  new Tuple(`${M}_mapNames`, mapNamesTy),
  new Tuple(`${M}_mapThunks`, mapThunksTy),
  new Tuple(`${M}_foldSumVal`, foldSumValTy),
  new Tuple(`${M}_foldSumScore`, foldSumScoreTy),
  new Tuple(`${M}_mapMaybeText`, mapMaybeTextTy),
  new Tuple(`${M}_insertPursKey`, insertPursKeyTy),
  new Tuple(`${M}_insertLitKey`, insertLitKeyTy),
  new Tuple(`${M}_insertConcatKey`, insertConcatKeyTy),
  new Tuple(`${M}_lookupRecName`, lookupRecNameTy),
  new Tuple(`${M}_memberRecName`, memberRecNameTy),
  new Tuple(`${M}_insertRecByName`, insertRecByNameTy),
  new Tuple(`${M}_insertWithCapInt`, insertWithCapIntTy),
  new Tuple(`${M}_insertWithCapStr`, insertWithCapStrTy),
]);

const shapeList = [
  'flag,name,score,val',
  'adt,name,nested,val',
  'extra,name',
  'tag,text',
];
const shapes = setFromFoldable(foldableArray)(ordString)(shapeList);

// Partially unboxed layouts: scalar fields unboxed, String/Record/ADT fields boxed.
const typedLayouts = mapFromFoldable(ordString)(foldableArray)([
  new Tuple('Record_flag_name_score_val', mapFromFoldable(ordString)(foldableArray)([
    new Tuple('flag', FieldBoolean.value),
    new Tuple('score', FieldNumber.value),
    new Tuple('val', FieldInt.value),
  ])),
  new Tuple('Record_adt_name_nested_val', mapFromFoldable(ordString)(foldableArray)([
    new Tuple('val', FieldInt.value),
  ])),
  new Tuple('Record_extra_name', mapFromFoldable(ordString)(foldableArray)([
    new Tuple('extra', FieldBoolean.value),
  ])),
  new Tuple('Record_tag_text', mapFromFoldable(ordString)(foldableArray)([
    new Tuple('tag', FieldInt.value),
  ])),
]);

const preludeRaw = codegenPreludeWithRenamesAndLayouts(emptyMap)(typedLayouts)(shapeList);
const generated = codegenModuleWithLayouts(typedLayouts)({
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
})(emptyMap)(arities)(emptyMap)(
  { name: M, dataDecls: [], classDecls: [] },
)({
  name: M,
  bindings: [
    { recursive: false, bindings: [
      new Tuple('readName', readName),
      new Tuple('readVal', readVal),
      new Tuple('readScore', readScore),
      new Tuple('readAdt', readAdt),
      new Tuple('filterFlag', filterFlag),
      new Tuple('anyScoreAbove', anyScoreAbove),
      new Tuple('allNameEq', allNameEq),
      new Tuple('mapNames', mapNames),
      new Tuple('mapThunks', mapThunks),
      new Tuple('foldSumVal', foldSumVal),
      new Tuple('foldSumScore', foldSumScore),
      new Tuple('mapMaybeText', mapMaybeText),
      new Tuple('insertPursKey', insertPursKey),
      new Tuple('insertLitKey', insertLitKey),
      new Tuple('insertConcatKey', insertConcatKey),
      new Tuple('lookupRecName', lookupRecName),
      new Tuple('memberRecName', memberRecName),
      new Tuple('insertRecByName', insertRecByName),
      new Tuple('insertWithCapInt', insertWithCapInt),
      new Tuple('insertWithCapStr', insertWithCapStr),
    ] },
  ],
});

const runtime = fileURLToPath(new URL('../../runtime/perceus_ptr/src/lib.rs', import.meta.url));

function extractFn(src, fnName) {
  const start = src.indexOf(`pub fn ${fnName}(`);
  assert.notEqual(start, -1, `missing function ${fnName}`);
  const next = src.indexOf('\npub fn ', start + 1);
  return next === -1 ? src.slice(start) : src.slice(start, next);
}

test('structural codegen: field-id vtable dispatch, borrowed array loops, and PursString map insert', () => {
  // 1. Prelude generates u16 borrow_id vtable dispatch for multi-shape fields ("name", "val")
  assert.match(preludeRaw, /pub borrow_id: for<'a> unsafe fn\(&'a PurustRecord, u16\) -> Option<std::borrow::Cow<'a, Value>>/,
    'RecordVTable must expose u16 borrow_id dispatch');
  assert.match(preludeRaw, /unsafe fn __purust_v_borrow_id<'a>\(/,
    'prelude must define __purust_v_borrow_id');
  assert.match(preludeRaw, /pub fn __purust_borrow_name\(&self\) -> std::borrow::Cow<'_, UnknownType> \{[\s\S]*?rec\.borrow_id\(/,
    'multi-shape __purust_borrow_name must dispatch through rec.borrow_id(FID)');
  assert.match(preludeRaw, /pub fn get_val\(&self\) -> UnknownType \{[\s\S]*?rec\.borrow_id\(/,
    'multi-shape get_val must dispatch through rec.borrow_id(FID)');

  // 2. Borrowed array loops on record-prop-only callbacks avoid cloning each element
  const filterFn = extractFn(generated, `${M}_filterFlag`);
  assert.match(filterFn, /__flt_arg: &crate::UnknownType|let purs_local_\d+ = __flt_el;/,
    'filterFlag must borrow record elements as &Value without cloning');
  assert.match(filterFn, /Record_flag_name_score_val::borrow_from_value/,
    'filterFlag must refine Any callback param from Array element type to direct Record_flag_name_score_val downcast');

  const anyFn = extractFn(generated, `${M}_anyScoreAbove`);
  assert.match(anyFn, /__aa_arg: &crate::UnknownType|__any_arg: &crate::UnknownType|let purs_local_\d+ = __aa_el;|let purs_local_\d+ = __any_el;/,
    'anyScoreAbove must borrow record elements as &Value without cloning');
  assert.match(anyFn, /Record_flag_name_score_val::borrow_from_value/,
    'anyScoreAbove must refine Any callback param to direct Record_flag_name_score_val downcast');

  const allFn = extractFn(generated, `${M}_allNameEq`);
  assert.match(allFn, /__aa_arg: &crate::UnknownType|__any_arg: &crate::UnknownType|let purs_local_\d+ = __aa_el;|let purs_local_\d+ = __any_el;/,
    'allNameEq must borrow record elements as &Value without cloning');
  assert.match(allFn, /Record_flag_name_score_val::borrow_from_value/,
    'allNameEq must refine Any callback param to direct Record_flag_name_score_val downcast');

  const mapNamesFn = extractFn(generated, `${M}_mapNames`);
  assert.match(mapNamesFn, /__map_arg: &crate::UnknownType|let purs_local_\d+ = __map_ref;/,
    'mapNames shared loop must borrow record elements as &Value without cloning');
  assert.doesNotMatch(mapNamesFn, /__map_ref\.clone\(\)/,
    'mapNames shared loop must never clone __map_ref');
  assert.match(mapNamesFn, /Record_flag_name_score_val::borrow_from_value/,
    'mapNames must refine Any callback param to direct Record_flag_name_score_val downcast');

  const mapThunksFn = extractFn(generated, `${M}_mapThunks`);
  assert.match(mapThunksFn, /__map_ref\.clone\(\)|__purust_map_boxed_cow\(/,
    'mapThunks captures element in a closure and must clone it safely');
  assert.doesNotMatch(mapThunksFn, /__purust_map_boxed_borrow\(/,
    'mapThunks must not borrow elements by reference across escaping closure');

  // 3. Map.insert OrdString lowers PursString keys to __purust_map_insert_purs_str,
  //    while LitString keys stay on __purust_map_insert_str
  const insPursFn = extractFn(generated, `${M}_insertPursKey`);
  assert.match(insPursFn, /__purust_map_insert_purs_str/,
    'insertPursKey must call __purust_map_insert_purs_str');

  const insLitFn = extractFn(generated, `${M}_insertLitKey`);
  assert.doesNotMatch(insLitFn, /__purust_map_insert_purs_str/,
    'insertLitKey must keep literal &str fast path');

  const lookupRecFn = extractFn(generated, `${M}_lookupRecName`);
  assert.match(lookupRecFn, /__mk_kcow.*Record_flag_name_score_val::borrow_from_value/,
    'lookupRecName must borrow closed-record string field without cloning');

  const memberRecFn = extractFn(generated, `${M}_memberRecName`);
  assert.match(memberRecFn, /__mk_kcow.*Record_flag_name_score_val::borrow_from_value/,
    'memberRecName must borrow closed-record string field without cloning');

  // 4. threadedRust rewrites std::rc::{Rc, Weak} and std::rc::Weak to std::sync
  const weakSrc = `use std::rc::{Rc, Weak};\nfn mk(x: Rc<i64>) -> std::rc::Weak<i64> { Rc::downgrade(&x) }`;
  const weakOut = threadedRust(weakSrc);
  assert.match(weakOut, /use std::sync::\{Arc as Rc, Weak\};/, 'threadedRust must rewrite use std::rc::{Rc, Weak};');
  assert.match(weakOut, /std::sync::Weak<i64>/, 'threadedRust must rewrite std::rc::Weak');
});

function buildAndRun(threaded) {
  const prelude = threaded ? threadedPrelude(preludeRaw) : preludeRaw;
  const mapMod = threaded ? threadedRust(emitMapRuntimeHelpers) : emitMapRuntimeHelpers;
  const body = threaded ? threadedRust(generated) : generated;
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
    impl Maybe { pub fn __purust_ctor_Nothing() -> ${rc}<Self> { ${rc}::new(Self::Nothing) } }
}

#[allow(non_snake_case)]
mod Purs_Data_Tuple {
    #[derive(Clone)]
    pub enum Tuple {
        Tuple(crate::UnknownType, crate::UnknownType),
    }
    pub fn Data_Tuple_Tuple(a: crate::UnknownType, b: crate::UnknownType) -> ${rc}<Tuple> {
        ${rc}::new(Tuple::Tuple(a, b))
    }
}
use Purs_Data_Tuple::*;

#[allow(non_snake_case)]
mod Purs_Data_Ordering {
    #[derive(Clone, Copy, PartialEq, Eq)]
    pub enum Ordering { LT, EQ, GT }
}

#[allow(non_snake_case)]
mod Purs_Data_Ord {
    use super::Purs_Data_Ordering::Ordering;
    #[derive(Clone)]
    pub struct Ord {
        pub compare: purust_core::Func2<crate::UnknownType, crate::UnknownType, Ordering>,
    }
    fn dummy_cmp(_a: crate::UnknownType, _b: crate::UnknownType) -> Ordering { Ordering::EQ }
    pub fn Data_Ord_ordString() -> ${rc}<Ord> { ${rc}::new(Ord { compare: purust_core::Func2::Static(dummy_cmp) }) }
}
use Purs_Data_Ord::*;

#[allow(non_snake_case)]
mod Purs_Data_Map_Internal {
    use super::Purs_Data_Maybe;
    use super::Purs_Data_Tuple;
    use super::Purs_Data_Ordering;
    use super::Purs_Data_Ord;
    pub type UnknownType = crate::UnknownType;
    pub use crate::{mk_int, mk_bool, mk_unit, mk_array};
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
}

${body}

fn mk_shape_a(flag: bool, name: &str, score: f64, val: i32) -> Value {
    Value::Record(PurustRecord::from_perceus(
        PerceusPtr::new(Record_flag_name_score_val {
            flag,
            name: Some(Value::String(name.to_string())),
            score,
            val,
        }),
        &__PURUST_VTABLE_Record_flag_name_score_val,
    ))
}

fn mk_shape_b(adt: Purs_Data_Maybe::Maybe, name: &str, tag: i32, text: &str, val: i32) -> Value {
    let nested = Value::Record(PurustRecord::from_perceus(
        PerceusPtr::new(Record_tag_text {
            tag,
            text: Some(Value::String(text.to_string())),
        }),
        &__PURUST_VTABLE_Record_tag_text,
    ));
    Value::Record(PurustRecord::from_perceus(
        PerceusPtr::new(Record_adt_name_nested_val {
            adt: Some(Value::box_shared(${rc}::new(adt))),
            name: Some(Value::String(name.to_string())),
            nested: Some(nested),
            val,
        }),
        &__PURUST_VTABLE_Record_adt_name_nested_val,
    ))
}

fn mk_shape_c(extra: bool, name: &str) -> Value {
    Value::Record(PurustRecord::from_perceus(
        PerceusPtr::new(Record_extra_name {
            extra,
            name: Some(Value::String(name.to_string())),
        }),
        &__PURUST_VTABLE_Record_extra_name,
    ))
}

fn main() {
    // 1. Multi-shape boxed record field-id dispatch + DynamicRecord widening fallback
    let a1 = mk_shape_a(true, "", f64::NAN, -7);
    let a2 = mk_shape_a(false, "short", -0.0, 42);
    let a3 = mk_shape_a(true, "a_very_long_heap_allocated_identifier_12345", f64::INFINITY, 100);
    let b1 = mk_shape_b(
        Purs_Data_Maybe::Maybe::Just(Value::String("inner_payload".to_string())),
        "héllo🚀",
        9,
        "nested_ok",
        77,
    );
    let b2 = mk_shape_b(Purs_Data_Maybe::Maybe::Nothing, "b_empty", 0, "skip", -3);
    let c1 = mk_shape_c(true, "shape_c_name");
    let dyn_rec = Value::record_raw([
        ("name".to_string(), Value::String("dynamic_widened".to_string())),
        ("val".to_string(), Value::Int(999)),
        ("score".to_string(), Value::Number(f64::NEG_INFINITY)),
        ("bonus".to_string(), Value::Bool(true)),
    ]);

    assert_eq!(${M}_readName(a1.clone()).as_str(), "");
    assert_eq!(${M}_readName(a2.clone()).as_str(), "short");
    assert_eq!(${M}_readName(a3.clone()).as_str(), "a_very_long_heap_allocated_identifier_12345");
    assert_eq!(${M}_readName(b1.clone()).as_str(), "héllo🚀");
    assert_eq!(${M}_readName(c1.clone()).as_str(), "shape_c_name");
    assert_eq!(${M}_readName(dyn_rec.clone()).as_str(), "dynamic_widened");

    assert_eq!(${M}_readVal(a1.clone()), -7);
    assert_eq!(${M}_readVal(a2.clone()), 42);
    assert_eq!(${M}_readVal(b1.clone()), 77);
    assert_eq!(${M}_readVal(dyn_rec.clone()), 999);

    assert!(${M}_readScore(a1.clone()).is_nan());
    let neg_zero = ${M}_readScore(a2.clone());
    assert_eq!(neg_zero, 0.0);
    assert!(neg_zero.is_sign_negative());
    assert!(${M}_readScore(a3.clone()).is_infinite() && ${M}_readScore(a3.clone()).is_sign_positive());
    assert!(${M}_readScore(dyn_rec.clone()).is_infinite() && ${M}_readScore(dyn_rec.clone()).is_sign_negative());

    match &*${M}_readAdt(b1.clone()) {
        Purs_Data_Maybe::Maybe::Just(v) => assert_eq!(v.as_str(), Some("inner_payload")),
        _ => panic!("expected Just"),
    }
    assert!(matches!(&*${M}_readAdt(b2.clone()), Purs_Data_Maybe::Maybe::Nothing));

    // 2. Array.filter / any / all / map / mapThunks / foldl / mapMaybe on shared and unique arrays
    let arr_a = mk_array(vec![
        mk_shape_a(true, "alpha", 1.5, 10),
        mk_shape_a(false, "beta", f64::NAN, 20),
        mk_shape_a(true, "gamma_long_identifier_exceeds_sso_16", -0.0, 30),
        mk_shape_a(false, "delta🚀", 5.25, -5),
    ]);
    // Keep a shared reference so shared array loops execute AND verify immutability.
    let arr_a_shared = arr_a.clone();
    let filtered = ${M}_filterFlag(arr_a.clone());
    assert_eq!(filtered.array_len(), 2);
    assert_eq!(arr_a_shared.array_len(), 4);

    assert!(${M}_anyScoreAbove(5.0, arr_a.clone()));
    assert!(!${M}_anyScoreAbove(10.0, arr_a.clone()));
    // NaN never satisfies score > lim
    let arr_nan = mk_array(vec![mk_shape_a(true, "nan", f64::NAN, 1)]);
    assert!(!${M}_anyScoreAbove(-1.0e300, arr_nan));

    let same_names = mk_array(vec![
        mk_shape_a(true, "same_key_é", 0.0, 1),
        mk_shape_a(false, "same_key_é", 1.0, 2),
    ]);
    assert!(${M}_allNameEq(PursString::from("same_key_é"), same_names.clone()));
    assert!(!${M}_allNameEq(PursString::from("alpha"), arr_a.clone()));

    // Shared mapNames + unique mapNames
    let names_shared = ${M}_mapNames(arr_a.clone());
    let names_vec: Vec<String> = names_shared.unwrap_array().iter().map(|v| v.unwrap_string()).collect();
    assert_eq!(names_vec, vec!["alpha", "beta", "gamma_long_identifier_exceeds_sso_16", "delta🚀"]);
    let names_unique = ${M}_mapNames(mk_array(vec![mk_shape_a(true, "solo", 2.0, 3)]));
    assert_eq!(names_unique.unwrap_array()[0].as_str(), Some("solo"));

    // Closure-capturing mapThunks: invoke each thunk twice to ensure owned capture survives
    let thunks = ${M}_mapThunks(arr_a.clone());
    let thunk_vals = thunks.unwrap_array();
    assert_eq!(thunk_vals.len(), 4);
    for (idx, expected) in ["alpha", "beta", "gamma_long_identifier_exceeds_sso_16", "delta🚀"].iter().enumerate() {
        let f = thunk_vals[idx].unwrap_func1();
        assert_eq!(f(Value::Unit).as_str(), Some(*expected));
        assert_eq!(f(Value::Unit).as_str(), Some(*expected));
    }

    // foldl Int sum and Number sum (with NaN propagation)
    assert_eq!(${M}_foldSumVal(arr_a.clone()), 55);
    assert!(${M}_foldSumScore(arr_a.clone()).is_nan());
    let finite_a = mk_array(vec![
        mk_shape_a(true, "a", 1.25, 1),
        mk_shape_a(true, "b", 2.5, 2),
        mk_shape_a(true, "c", -0.75, 3),
    ]);
    assert_eq!(${M}_foldSumScore(finite_a), 3.0);

    // mapMaybe over ShapeB (nested record + ADT)
    let arr_b = mk_array(vec![b1.clone(), b2.clone(), mk_shape_b(Purs_Data_Maybe::Maybe::Nothing, "c", 2, "kept", 5)]);
    let texts = ${M}_mapMaybeText(arr_b);
    let texts_vec: Vec<String> = texts.unwrap_array().iter().map(|v| v.unwrap_string()).collect();
    assert_eq!(texts_vec, vec!["nested_ok", "kept"]);

    // 3. Data.Map.insert (OrdString) with PursString keys: empty, <=7B, 8-15B, >15B, >32B, Unicode,
    //    overwrites, AVL promotion (>16 keys), and persistent snapshot immutability.
    let mut m: ${rc}<Purs_Data_Map_Internal::Map> = ${rc}::new(Purs_Data_Map_Internal::Map::Leaf);
    let keys: Vec<String> = vec![
        "".into(),
        "a".into(),
        "seven77".into(),
        "eight_88".into(),
        "fifteen_15bytes".into(),
        "sixteen_16_bytes".into(),
        "a_shared_string_longer_than_thirty_two_bytes_0123456789".into(),
        "héllo🚀world".into(),
    ];
    for (idx, k) in keys.iter().enumerate() {
        m = ${M}_insertPursKey(PursString::from(k.as_str()), Value::Int(idx as i64), m);
    }
    let snapshot = m.clone();
    // Overwrite existing keys and insert enough keys to exceed FlatStr capacity and promote to AVL Node
    m = ${M}_insertPursKey(PursString::from("seven77"), Value::Int(777), m);
    m = ${M}_insertPursKey(PursString::from("a_shared_string_longer_than_thirty_two_bytes_0123456789"), Value::Int(999), m);
    for i in 0..32 {
        let k = format!("avl_key_{i:02}_with_extra_payload");
        m = ${M}_insertPursKey(PursString::from(k.as_str()), Value::Int(1000 + i), m);
    }
    m = ${M}_insertLitKey(Value::Int(4242), m);
    m = ${M}_insertConcatKey(PursString::from("dyn"), Value::Int(5353), m);

    // Check snapshot was NOT mutated by later inserts or overwrites
    for (idx, k) in keys.iter().enumerate() {
        let hit = Purs_Data_Map_Internal::__purust_map_lookup_str_ref(k.as_str(), &snapshot);
        match hit {
            Some(v) => assert_eq!(v.unwrap_int(), idx as i64, "snapshot key {k:?}"),
            None => panic!("missing snapshot key {k:?}"),
        }
    }
    assert!(Purs_Data_Map_Internal::__purust_map_lookup_str_ref("static_key", &snapshot).is_none());

    // Check final map has overwritten + promoted + lit + concat keys
    let lookup_int = |map: &${rc}<Purs_Data_Map_Internal::Map>, k: &str| -> i64 {
        match Purs_Data_Map_Internal::__purust_map_lookup_str_ref(k, map) {
            Some(v) => v.unwrap_int(),
            None => panic!("missing final key {k:?}"),
        }
    };
    assert_eq!(lookup_int(&m, ""), 0);
    assert_eq!(lookup_int(&m, "a"), 1);
    assert_eq!(lookup_int(&m, "seven77"), 777);
    assert_eq!(lookup_int(&m, "eight_88"), 3);
    assert_eq!(lookup_int(&m, "fifteen_15bytes"), 4);
    assert_eq!(lookup_int(&m, "sixteen_16_bytes"), 5);
    assert_eq!(lookup_int(&m, "a_shared_string_longer_than_thirty_two_bytes_0123456789"), 999);
    assert_eq!(lookup_int(&m, "héllo🚀world"), 7);
    assert_eq!(lookup_int(&m, "static_key"), 4242);
    assert_eq!(lookup_int(&m, "pfx_dyn"), 5353);
    for i in 0..32 {
        let k = format!("avl_key_{i:02}_with_extra_payload");
        assert_eq!(lookup_int(&m, &k), 1000 + i);
    }

    // 4. Record string field borrowed in Map.lookup / Map.member / Map.insert (with aliasing)
    let mut rec_map: ${rc}<Purs_Data_Map_Internal::Map> = ${rc}::new(Purs_Data_Map_Internal::Map::Leaf);
    let ra1 = mk_shape_a(true, "short_r", 1.0, 11);
    let ra2 = mk_shape_a(false, "long_record_map_key_exceeds_sso_123456", 2.0, 22);
    let ra3 = mk_shape_a(true, "missing_key", 3.0, 33);
    rec_map = ${M}_insertRecByName(ra1.clone(), rec_map);
    rec_map = ${M}_insertRecByName(ra2.clone(), rec_map);
    assert!(${M}_memberRecName(ra1.clone(), rec_map.clone()));
    assert!(${M}_memberRecName(ra2.clone(), rec_map.clone()));
    assert!(!${M}_memberRecName(ra3.clone(), rec_map.clone()));
    match &*${M}_lookupRecName(ra2.clone(), rec_map.clone()) {
        Purs_Data_Maybe::Maybe::Just(v) => assert_eq!(${M}_readVal(v.clone()), 22),
        _ => panic!("expected Just for ra2"),
    }
    assert!(matches!(&*${M}_lookupRecName(ra3.clone(), rec_map.clone()), Purs_Data_Maybe::Maybe::Nothing));

    // 5. Map.insertWith where combine closure captures val variable (borrow + move safety)
    let mut iwm: ${rc}<Purs_Data_Map_Internal::Map> = ${rc}::new(Purs_Data_Map_Internal::Map::Leaf);
    iwm = ${M}_insertWithCapInt(7, Value::Int(10), iwm);
    iwm = ${M}_insertWithCapInt(7, Value::Int(20), iwm);
    match Purs_Data_Map_Internal::__purust_map_lookup_int_ref(7, &iwm) {
        Some(v) => {
            let Purs_Data_Tuple::Tuple::Tuple(ref a, ref b) = *v.unwrap_class::<Purs_Data_Tuple::Tuple>();
            assert_eq!(a.unwrap_int(), 20);
            assert_eq!(b.unwrap_int(), 10);
        }
        None => panic!("missing key 7 in insertWithCapInt"),
    }
    let mut swm: ${rc}<Purs_Data_Map_Internal::Map> = ${rc}::new(Purs_Data_Map_Internal::Map::Leaf);
    swm = ${M}_insertWithCapStr(PursString::from_str_slice("dup"), Value::Int(1), swm);
    swm = ${M}_insertWithCapStr(PursString::from_str_slice("dup"), Value::Int(2), swm);
    match Purs_Data_Map_Internal::__purust_map_lookup_str_ref("dup", &swm) {
        Some(v) => {
            let Purs_Data_Tuple::Tuple::Tuple(ref a, ref b) = *v.unwrap_class::<Purs_Data_Tuple::Tuple>();
            assert_eq!(a.unwrap_int(), 2);
            assert_eq!(b.unwrap_int(), 1);
        }
        None => panic!("missing key dup in insertWithCapStr"),
    }
}
`;

  const dir = mkdtempSync(join(tmpdir(), 'purust-rec-arr-map-'));
  try {
    const rsPath = join(dir, 'main.rs');
    const binPath = join(dir, 'main');
    writeFileSync(rsPath, src, 'utf8');
    const rustcArgs = ['--edition=2021', '-O', rsPath, '-o', binPath];
    if (threaded) rustcArgs.push('--cfg', 'feature="threaded"');
    const comp = spawnSync('rustc', rustcArgs, { encoding: 'utf8' });
    assert.equal(comp.status, 0, `rustc failed (threaded=${threaded}):\n${comp.stderr}`);
    const run = spawnSync(binPath, [], { encoding: 'utf8' });
    assert.equal(run.status, 0, `binary failed (threaded=${threaded}):\n${run.stderr}`);
  } finally {
    rmSync(dir, { recursive: true, force: true });
  }
}

test('record field-id dispatch, borrowed array loops, and PursString map insert execute cleanly in Rc mode', () => {
  buildAndRun(false);
});

test('record field-id dispatch, borrowed array loops, and PursString map insert execute cleanly in Arc (--threaded) mode', () => {
  buildAndRun(true);
});
