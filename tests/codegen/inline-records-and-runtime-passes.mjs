// Multi-type regression tests for inline records (<= 16B InlineRec + i32 FieldInt + u8 FieldValueEnum),
// Ctors in-place Value update & elseAfterOwnedFail, varsUsedInInt32Ops + safe charAt Int32 narrowing,
// top-level boxed array slice hoisting, DenseIntWin/CowMapOps upgrade & CoW, and runtime string/scratch
// helpers (TlsScratchVec<MaybeUninit<_>>, SmallStr, StackStr, InlineStrArray ManuallyDrop,
// StrCharTemplate direct-to-u64 packing, LinearStringMap short+long, charAt_fast_ascii) in Rc and Arc.
import assert from 'node:assert/strict';
import test from 'node:test';
import { mkdtempSync, readFileSync, writeFileSync, rmSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { join, resolve } from 'node:path';
import { spawnSync } from 'node:child_process';
import { fileURLToPath } from 'node:url';
import { codegenModuleWithLayouts, codegenPreludeWithRenamesAndLayouts } from '../../output/Purust.CodeGen/index.js';
import { valueEnumsForModule } from '../../output/Purust.DataLayout/index.js';
import { emitMapRuntimeHelpers } from '../../output/Purust.MapIntrinsics/index.js';
import { empty as emptyMap, fromFoldable as mapFromFoldable } from '../../output/Data.Map/index.js';
import { empty as emptySet, fromFoldable as setFromFoldable } from '../../output/Data.Set/index.js';
import { foldableArray } from '../../output/Data.Foldable/index.js';
import { ordString } from '../../output/Data.Ord/index.js';
import { Just, Nothing } from '../../output/Data.Maybe/index.js';
import { Tuple } from '../../output/Data.Tuple/index.js';
import {
  FieldBoolean, FieldChar, FieldInt, FieldNumber, FieldValueEnum,
} from '../../output/Purust.Analysis.RecordLayouts/index.js';
import {
  ADT, Any, Array as ArrTy, Boolean as Bool, Char, Func, Int, LitChar, LitInt, LitNumber,
  LitRecord, LitString, Number as Num, Prop, Qualified, Record, Row, String as Str, SumType, Unit,
} from '../../output/PureScript.Backend.Optimizer.CoreFn/index.js';
import {
  Abs, Accessor, App, Branch, CtorSaturated, Fail, GetCtorField, GetProp, Let, LetRec, Lit,
  Local, Op1, Op2, OpAdd, OpEq, OpGt, OpIntNum, OpIntOrd, OpIsTag, OpLt, OpMultiply, OpSubtract,
  Pair, PrimOp, Typed, UncurriedApp, Update, Var,
} from '../../output/PureScript.Backend.Optimizer.Syntax/index.js';
import { threadedPrelude, threadedRust } from '../../src/Purust/Threading.js';

const M = 'InlineRecAndRuntime';
const iTy = Int.value;
const nTy = Num.value;
const bTy = Bool.value;
const cTy = Char.value;
const sTy = Str.value;
const uTy = Unit.value;
const anyTy = Any.value;

const tagTy = new ADT('Tag', [M, 'Tag'], []);
const cellTy = new ADT('Cell', [M, 'Cell'], []);
const maybeTy = new ADT('Maybe', ['Data', 'Maybe', 'Maybe'], [anyTy]);
const maybeCharTy = new ADT('Maybe', ['Data', 'Maybe', 'Maybe'], [cTy]);
const recEnumTy = new Record(new Row([new Tuple('c', cTy), new Tuple('n', iTy), new Tuple('tag', tagTy)], Nothing.value));
const recNumTy = new Record(new Row([new Tuple('flag', bTy), new Tuple('num', nTy), new Tuple('val', iTy)], Nothing.value));
const recBigTy = new Record(new Row([new Tuple('a', nTy), new Tuple('b', nTy), new Tuple('label', sTy)], Nothing.value));

const q = (name, mod = M) => new Qualified(mod === null ? Nothing.value : new Just(mod), name);
const typed = (t, e) => new Typed(t, e);
const p = (name, lvl) => new Tuple(new Just(name), lvl);
const loc = (t, name, lvl) => typed(t, new Local(new Just(name), lvl));
const litI = n => typed(iTy, new Lit(new LitInt(n)));
const litN = n => typed(nTy, new Lit(new LitNumber(n)));
const litC = c => typed(cTy, new Lit(new LitChar(c)));
const litS = s => typed(sTy, new Lit(new LitString(s)));
const binI = (op, a, b) => typed(iTy, new PrimOp(new Op2(new OpIntNum(op), a, b)));
const ordI = (op, a, b) => typed(bTy, new PrimOp(new Op2(new OpIntOrd(op), a, b)));
const getProp = (fTy, base, k) => typed(fTy, new Accessor(base, new GetProp(k)));
const isTag = (ctor, a, mod = M) => typed(bTy, new PrimOp(new Op1(new OpIsTag(q(ctor, mod)), a)));
const getCtorField = (fTy, base, tyName, ctor, field, idx, mod = M) =>
  typed(fTy, new Accessor(base, new GetCtorField(q(ctor, mod), SumType.value, tyName, ctor, field, idx)));
const failExpr = new Fail('Pattern match failed');

// 1. Inline record with FieldValueEnum (u8) + FieldInt (i32) + FieldChar: read tag & update fields
const bumpRecEnumTy = new Func([recEnumTy], recEnumTy);
const bumpRecEnum = typed(bumpRecEnumTy, new Abs([p('r', 0)],
  typed(recEnumTy, new Branch([
    new Pair(
      isTag('Alpha', getProp(tagTy, loc(recEnumTy, 'r', 0), 'tag')),
      typed(recEnumTy, new Update(loc(recEnumTy, 'r', 0), [
        new Prop('n', binI(OpAdd.value, getProp(iTy, loc(recEnumTy, 'r', 0), 'n'), litI(1))),
        new Prop('tag', typed(tagTy, new CtorSaturated(q('Beta'), SumType.value, 'Tag', 'Beta', []))),
      ])),
    ),
  ], typed(recEnumTy, new Update(loc(recEnumTy, 'r', 0), [
    new Prop('n', binI(OpAdd.value, getProp(iTy, loc(recEnumTy, 'r', 0), 'n'), litI(10))),
    new Prop('tag', typed(tagTy, new CtorSaturated(q('Gamma'), SumType.value, 'Tag', 'Gamma', []))),
  ]))))));

// 2. ADT same-ctor in-place Value field update + single-field reuse (elseAfterOwnedFail)
const updateCellFirstTy = new Func([cellTy, anyTy], cellTy);
const updateCellFirst = typed(updateCellFirstTy, new Abs([p('c', 0), p('nv', 1)],
  typed(cellTy, new Branch([
    new Pair(
      isTag('PairCell', loc(cellTy, 'c', 0)),
      typed(cellTy, new CtorSaturated(q('PairCell'), SumType.value, 'Cell', 'PairCell', [
        new Tuple('value0', loc(anyTy, 'nv', 1)),
        new Tuple('value1', getCtorField(anyTy, loc(cellTy, 'c', 0), 'Cell', 'PairCell', 'value1', 1)),
      ])),
    ),
  ], loc(cellTy, 'c', 0)))));

const updateCellBothTy = new Func([cellTy, anyTy, anyTy], cellTy);
const updateCellBoth = typed(updateCellBothTy, new Abs([p('c', 0), p('v0', 1), p('v1', 2)],
  typed(cellTy, new Branch([
    new Pair(
      isTag('PairCell', loc(cellTy, 'c', 0)),
      typed(cellTy, new CtorSaturated(q('PairCell'), SumType.value, 'Cell', 'PairCell', [
        new Tuple('value0', loc(anyTy, 'v0', 1)),
        new Tuple('value1', loc(anyTy, 'v1', 2)),
      ])),
    ),
  ], typed(cellTy, new CtorSaturated(q('EmptyCell'), SumType.value, 'Cell', 'EmptyCell', []))))));

// 3. varsUsedInInt32Ops: non-small OpMultiply loop param must NOT be narrowed to i32
const mulOnlyLoopTy = new Func([iTy, iTy, iTy], iTy);
const mulOnlyLoop = typed(mulOnlyLoopTy, new Abs([p('n', 0), p('a', 1), p('b', 2)],
  typed(iTy, new LetRec(10, [
    new Tuple('go', typed(new Func([iTy, iTy], iTy), new Abs([p('k', 12), p('acc', 13)],
      typed(iTy, new Branch([
        new Pair(ordI(OpLt.value, loc(iTy, 'k', 12), litI(1)), loc(iTy, 'acc', 13)),
      ], typed(iTy, new App(loc(new Func([iTy, iTy], iTy), 'go', 10), [
        binI(OpSubtract.value, loc(iTy, 'k', 12), litI(1)),
        binI(OpMultiply.value, loc(iTy, 'acc', 13), loc(iTy, 'b', 2)),
      ]))))))),
  ], typed(iTy, new App(loc(new Func([iTy, iTy], iTy), 'go', 10), [loc(iTy, 'n', 0), loc(iTy, 'a', 1)]))))));

// 4. Safe charAt in unsafeInt32Vars: loop index used in OpAdd + SCU._charAt SHOULD narrow to i32
const countCharLoopTy = new Func([sTy, iTy], iTy);
const countCharLoop = typed(countCharLoopTy, new Abs([p('s', 0), p('len', 1)],
  typed(iTy, new LetRec(20, [
    new Tuple('loop', typed(new Func([iTy, iTy], iTy), new Abs([p('i', 22), p('acc', 23)],
      typed(iTy, new Branch([
        new Pair(ordI(OpGt.value, loc(iTy, 'i', 22), binI(OpSubtract.value, loc(iTy, 'len', 1), litI(1))), loc(iTy, 'acc', 23)),
      ], typed(iTy, new Let(new Just('mc'), 24,
        typed(maybeCharTy, new UncurriedApp(new Var(q('_charAt', 'Data.String.CodeUnits')), [
          new Var(q('Just', 'Data.Maybe')),
          new Var(q('Nothing', 'Data.Maybe')),
          loc(iTy, 'i', 22),
          loc(sTy, 's', 0),
        ])),
        typed(iTy, new Branch([
          new Pair(isTag('Just', loc(maybeCharTy, 'mc', 24), 'Data.Maybe'),
            typed(iTy, new App(loc(new Func([iTy, iTy], iTy), 'loop', 20), [
              binI(OpAdd.value, loc(iTy, 'i', 22), litI(1)),
              binI(OpAdd.value, loc(iTy, 'acc', 23), litI(1)),
            ]))),
        ], loc(iTy, 'acc', 23)))))))))),
  ], typed(iTy, new App(loc(new Func([iTy, iTy], iTy), 'loop', 20), [litI(0), litI(0)]))))));

// 5. Top-level boxed Array Record slice hoisting + O(1) slice OpArrayLength
const sumRecArrayTy = new Func([new ArrTy(recBigTy)], iTy);
const sumRecArray = typed(sumRecArrayTy, new Abs([p('xs', 0)],
  typed(iTy, new Let(new Just('n'), 1,
    typed(iTy, new App(new Var(q('length', 'Data.Array')), [loc(new ArrTy(recBigTy), 'xs', 0)])),
    typed(iTy, new LetRec(30, [
      new Tuple('go', typed(new Func([iTy, iTy], iTy), new Abs([p('i', 32), p('acc', 33)],
        typed(iTy, new Branch([
          new Pair(ordI(OpGt.value, loc(iTy, 'i', 32), binI(OpSubtract.value, loc(iTy, 'n', 1), litI(1))), loc(iTy, 'acc', 33)),
        ], typed(iTy, new Let(new Just('item'), 34,
          typed(maybeTy, new UncurriedApp(new Var(q('indexImpl', 'Data.Array')), [
            new Var(q('Just', 'Data.Maybe')),
            new Var(q('Nothing', 'Data.Maybe')),
            loc(new ArrTy(recBigTy), 'xs', 0),
            loc(iTy, 'i', 32),
          ])),
          typed(iTy, new Branch([
            new Pair(isTag('Just', loc(maybeTy, 'item', 34), 'Data.Maybe'),
              typed(iTy, new App(loc(new Func([iTy, iTy], iTy), 'go', 30), [
                binI(OpAdd.value, loc(iTy, 'i', 32), litI(1)),
                binI(OpAdd.value, loc(iTy, 'acc', 33), litI(1)),
              ]))),
          ], loc(iTy, 'acc', 33)))))))))),
    ], typed(iTy, new App(loc(new Func([iTy, iTy], iTy), 'go', 30), [litI(0), litI(0)]))))))));

const core = {
  name: M,
  classDecls: [],
  dataDecls: [
    { name: 'Tag', vars: [], constructors: [{ name: 'Alpha', fields: [] }, { name: 'Beta', fields: [] }, { name: 'Gamma', fields: [] }] },
    { name: 'Cell', vars: [], constructors: [{ name: 'EmptyCell', fields: [] }, { name: 'PairCell', fields: [anyTy, anyTy] }] },
  ],
};
const valueEnums = valueEnumsForModule(core);

const arities = mapFromFoldable(ordString)(foldableArray)([
  new Tuple('Data_Maybe_Nothing', maybeTy),
  new Tuple('Data_Maybe_Just', new Func([anyTy], maybeTy)),
  new Tuple('Data_Array_length', new Func([new ArrTy(anyTy)], iTy)),
  new Tuple('Data_Array_indexImpl', new Func([new Func([anyTy], maybeTy), maybeTy, new ArrTy(anyTy), iTy], maybeTy)),
  new Tuple('Data_String_CodeUnits__charAt', new Func([new Func([cTy], maybeCharTy), maybeCharTy, iTy, sTy], maybeCharTy)),
  new Tuple(`${M}_Alpha`, tagTy),
  new Tuple(`${M}_Beta`, tagTy),
  new Tuple(`${M}_Gamma`, tagTy),
  new Tuple(`${M}_EmptyCell`, cellTy),
  new Tuple(`${M}_PairCell`, new Func([anyTy, anyTy], cellTy)),
  new Tuple(`${M}_bumpRecEnum`, bumpRecEnumTy),
  new Tuple(`${M}_updateCellFirst`, updateCellFirstTy),
  new Tuple(`${M}_updateCellBoth`, updateCellBothTy),
  new Tuple(`${M}_mulOnlyLoop`, mulOnlyLoopTy),
  new Tuple(`${M}_countCharLoop`, countCharLoopTy),
  new Tuple(`${M}_sumRecArray`, sumRecArrayTy),
]);

const shapes = setFromFoldable(foldableArray)(ordString)(['c,n,tag', 'flag,num,val', 'a,b,label']);
const typedLayouts = mapFromFoldable(ordString)(foldableArray)([
  new Tuple('Record_c_n_tag', mapFromFoldable(ordString)(foldableArray)([
    new Tuple('c', FieldChar.value),
    new Tuple('n', FieldInt.value),
    new Tuple('tag', new FieldValueEnum(M, 'Tag', 0)),
  ])),
  new Tuple('Record_flag_num_val', mapFromFoldable(ordString)(foldableArray)([
    new Tuple('flag', FieldBoolean.value),
    new Tuple('num', FieldNumber.value),
    new Tuple('val', FieldInt.value),
  ])),
  new Tuple('Record_a_b_label', mapFromFoldable(ordString)(foldableArray)([
    new Tuple('a', FieldNumber.value),
    new Tuple('b', FieldNumber.value),
  ])),
]);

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
})(valueEnums)(arities)(emptyMap)(core)({
  name: M,
  bindings: [
    { recursive: false, bindings: [
      new Tuple('bumpRecEnum', bumpRecEnum),
      new Tuple('updateCellFirst', updateCellFirst),
      new Tuple('updateCellBoth', updateCellBoth),
      new Tuple('mulOnlyLoop', mulOnlyLoop),
      new Tuple('countCharLoop', countCharLoop),
      new Tuple('sumRecArray', sumRecArray),
    ] },
  ],
});

const root = fileURLToPath(new URL('../../', import.meta.url));
const runtime = join(root, 'runtime/perceus_ptr/src/lib.rs');
const scuRsPath = resolve(root, '../purust-strings/src/Data/String/CodeUnits.rs');
const scuCode = readFileSync(scuRsPath, 'utf8');

test('structural assertions for inline records, FieldValueEnum, Ctors reuse, varsUsedInInt32Ops, and boxed slice hoisting', () => {
  const preludeSample = codegenPreludeWithRenamesAndLayouts(emptyMap)(typedLayouts)(['c,n,tag', 'flag,num,val', 'a,b,label']);
  assert.match(preludeSample, /Record_c_n_tag\(InlineRec<Record_c_n_tag>\)/, 'Record_c_n_tag (<= 16B) must be stored in InlineRec');
  assert.match(preludeSample, /Record_flag_num_val\(InlineRec<Record_flag_num_val>\)/, 'Record_flag_num_val (16B) must be stored in InlineRec');
  assert.doesNotMatch(preludeSample, /Record_a_b_label\(InlineRec<Record_a_b_label>\)/, 'Record_a_b_label (> 16B) must stay boxed in PurustRecord');
  assert.match(preludeSample, /static __PURUST_VTABLE_Record_a_b_label: RecordVTable/, 'Record_a_b_label (> 16B) must emit a boxed PurustRecord vtable');
  assert.match(preludeSample, /pub tag: u8/, 'FieldValueEnum must be stored as u8 in closed record struct');
  assert.match(preludeSample, /pub n: i32/, 'FieldInt must be stored as i32 in closed record struct');

  // mulOnlyLoop: acc (level 13) is used ONLY in 64-bit int_mul, so acc must NOT be narrowed to i32 (only k, level 12, is!)
  const mulFn = generated.slice(generated.indexOf(`fn ${M}_mulOnlyLoop`), generated.indexOf(`fn ${M}_countCharLoop`));
  assert.match(mulFn, /let mut purs_local_12: i32 = purs_local_12 as i32;/, 'mulOnlyLoop counter k should narrow to i32');
  assert.doesNotMatch(mulFn, /let mut purs_local_13: i32 = purs_local_13 as i32;/, 'mulOnlyLoop acc (int_mul only) must NOT narrow to i32');

  // countCharLoop: loop index used in OpAdd + charAt SHOULD narrow to i32
  const charFn = generated.slice(generated.indexOf(`fn ${M}_countCharLoop`), generated.indexOf(`fn ${M}_sumRecArray`));
  assert.match(charFn, /let mut purs_local_\d+: i32 = purs_local_\d+ as i32;/, 'countCharLoop with charAt must narrow index to i32');

  // sumRecArray: top-level boxed Array Record should hoist slice & use O(1) .len()
  const arrFn = generated.slice(generated.indexOf(`fn ${M}_sumRecArray`));
  assert.match(arrFn, /boxed_array_slice_now/, 'sumRecArray must hoist top-level boxed array slice');
});

function buildAndRun(threaded) {
  const preludeRaw = codegenPreludeWithRenamesAndLayouts(emptyMap)(typedLayouts)(['c,n,tag', 'flag,num,val', 'a,b,label']);
  const prelude = threaded ? threadedPrelude(preludeRaw) : preludeRaw;
  const mapModRaw = emitMapRuntimeHelpers;
  const mapMod = threaded ? threadedRust(mapModRaw) : mapModRaw;
  const body = threaded ? threadedRust(generated) : generated;
  const rc = threaded ? 'std::sync::Arc' : 'std::rc::Rc';

  // Extract both charAt_fast_ascii and charAt_fast helpers from purust-strings/src/Data/String/CodeUnits.rs
  const idxAscii = scuCode.indexOf('pub fn Data_String_CodeUnits__charAt_fast_ascii');
  const idxFast = scuCode.indexOf('pub fn Data_String_CodeUnits__charAt_fast(');
  const charAtStart = Math.min(idxAscii, idxFast);
  const charAtEnd = scuCode.indexOf('pub fn Data_String_CodeUnits__charAt(');
  assert.ok(charAtStart > 0 && charAtEnd > charAtStart, 'Must locate charAt_fast helpers in purust-strings');
  const charAtHelpers = scuCode.slice(charAtStart, charAtEnd);

  const src = `${prelude}
extern crate self as purust_core;
#[path = ${JSON.stringify(runtime)}] mod perceus_ptr;

#[allow(non_snake_case)]
mod Purs_Data_Maybe {
    #[derive(Clone)]
    pub enum Maybe { Nothing, Just(crate::UnknownType) }
    impl Maybe { pub fn __purust_ctor_Nothing() -> ${rc}<Self> { ${rc}::new(Self::Nothing) } }
}
#[allow(non_snake_case)]
mod Purs_Data_Tuple {
    #[derive(Clone)]
    pub enum Tuple { Tuple(crate::UnknownType, crate::UnknownType) }
}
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
    pub fn Data_Ord_ordInt() -> ${rc}<Ord> { ${rc}::new(Ord { compare: purust_core::Func2::Static(dummy_cmp) }) }
    pub fn Data_Ord_ordString() -> ${rc}<Ord> { ${rc}::new(Ord { compare: purust_core::Func2::Static(dummy_cmp) }) }
}
#[allow(non_snake_case)]
mod Purs_Data_String_CodeUnits {
    ${charAtHelpers}
}
#[allow(non_snake_case)]
mod Purs_Data_Map_Internal {
    use super::Purs_Data_Maybe;
    use super::Purs_Data_Tuple;
    use super::Purs_Data_Ordering;
    use super::Purs_Data_Ord;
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
}

#[allow(non_snake_case)]
fn Data_Array_length(v: UnknownType) -> i64 { v.array_len() as i64 }

${body}

fn main() {
    // 1. Value size invariant + InlineRec + FieldInt (i32) + FieldValueEnum (u8) + IEEE-754 edge cases
    assert_eq!(std::mem::size_of::<Value>(), 24, "Value must stay 24 bytes on 64-bit");
    assert!(std::mem::size_of::<Record_c_n_tag>() <= 16);
    assert!(std::mem::size_of::<Record_flag_num_val>() <= 16);
    assert!(std::mem::size_of::<Record_a_b_label>() > 16);

    // Register ValueEnum bridge for Tag (enum id 0)
    purust_core::__purust_init_value_enums([Tag::__purust_box_u8], [Tag::__purust_unbox_u8]);

    let r0 = Record_c_n_tag::into_value(Record_c_n_tag { c: 'x', n: i32::MAX, tag: Tag::Alpha as u8 });
    let r0_alias = r0.clone();
    let r1 = InlineRecAndRuntime_bumpRecEnum(r0);
    // Original alias untouched; r1 wrapped i32::MAX + 1 == i32::MIN and switched Alpha -> Beta
    assert_eq!(r0_alias.get_n().unwrap_int(), i32::MAX as i64);
    assert!(matches!(*r0_alias.get_tag().unwrap_class::<Tag>(), Tag::Alpha));
    assert_eq!(r1.get_n().unwrap_int(), i32::MIN as i64);
    assert!(matches!(*r1.get_tag().unwrap_class::<Tag>(), Tag::Beta));
    let r2 = InlineRecAndRuntime_bumpRecEnum(r1);
    assert_eq!(r2.get_n().unwrap_int(), (i32::MIN as i64) + 10);
    assert!(matches!(*r2.get_tag().unwrap_class::<Tag>(), Tag::Gamma));

    // Dynamic widening of InlineRec with FieldValueEnum preserves enum & scalar fields
    let mut r_widen = r2.clone();
    r_widen.set_n(mk_string("dynamic_n"));
    assert_eq!(r_widen.get_n().unwrap_string_ref(), "dynamic_n");
    assert_eq!(r_widen.get_c().unwrap_char(), 'x');
    assert!(matches!(*r_widen.get_tag().unwrap_class::<Tag>(), Tag::Gamma));

    // IEEE-754 NaN, -0.0, +Inf, -Inf inside 16B InlineRec
    for &fv in &[f64::NAN, -0.0_f64, 0.0_f64, f64::INFINITY, f64::NEG_INFINITY, 1.5_f64] {
        let mut rn = Record_flag_num_val::into_value(Record_flag_num_val { flag: true, num: fv, val: i32::MIN });
        let got = rn.get_num().unwrap_number();
        if fv.is_nan() {
            assert!(got.is_nan());
        } else {
            assert_eq!(got.to_bits(), fv.to_bits(), "must preserve exact IEEE-754 bits including -0.0");
        }
        assert_eq!(rn.get_val().unwrap_int(), i32::MIN as i64);
        rn.set_val(mk_string("widened"));
        let got2 = rn.get_num().unwrap_number();
        if fv.is_nan() { assert!(got2.is_nan()); } else { assert_eq!(got2.to_bits(), fv.to_bits()); }
    }

    // 2. Ctors in-place Value field overwrite + elseAfterOwnedFail (unique vs shared Rc)
    let c_unique = ${rc}::new(Cell::PairCell(mk_int(10), mk_string("heap_payload_long_string_0123456789")));
    let ptr_before = ${rc}::as_ptr(&c_unique);
    let c_u1 = InlineRecAndRuntime_updateCellFirst(c_unique, mk_int(20));
    assert_eq!(${rc}::as_ptr(&c_u1), ptr_before, "unique Rc must reuse allocation in place");
    if let Cell::PairCell(ref a, ref b) = *c_u1 {
        assert_eq!(a.unwrap_int(), 20);
        assert_eq!(b.unwrap_string_ref(), "heap_payload_long_string_0123456789");
    } else { panic!("expected PairCell"); }

    let c_shared = c_u1.clone();
    let c_u2 = InlineRecAndRuntime_updateCellBoth(c_u1, mk_string("fresh_0"), mk_array(vec![mk_int(1), mk_int(2)]));
    assert_ne!(${rc}::as_ptr(&c_u2), ${rc}::as_ptr(&c_shared), "shared Rc must not mutate alias");
    if let Cell::PairCell(ref a, ref b) = *c_shared {
        assert_eq!(a.unwrap_int(), 20);
        assert_eq!(b.unwrap_string_ref(), "heap_payload_long_string_0123456789");
    } else { panic!("expected untouched shared PairCell"); }
    if let Cell::PairCell(ref a, ref b) = *c_u2 {
        assert_eq!(a.unwrap_string_ref(), "fresh_0");
        assert_eq!(b.array_len(), 2);
    } else { panic!("expected updated PairCell"); }

    // 3. varsUsedInInt32Ops (exact 32-bit int_mul wrapping on large inputs) + safe charAt Int32 loop
    assert_eq!(InlineRecAndRuntime_mulOnlyLoop(1, 100_000, 100_000), purust_core::int_mul(100_000, 100_000));
    assert_eq!(InlineRecAndRuntime_mulOnlyLoop(2, 7, 13), 7 * 13 * 13);
    assert_eq!(InlineRecAndRuntime_countCharLoop("hello".into(), 5), 5);
    assert_eq!(InlineRecAndRuntime_countCharLoop("café🚀".into(), 6), 5);
    assert_eq!(InlineRecAndRuntime_countCharLoop("".into(), 0), 0);

    // 4. Top-level boxed Array Record slice hoisting
    let big_rec = |x: f64, s: &str| Record_a_b_label::into_value(Record_a_b_label { a: x, b: -x, label: Some(mk_string(s)), ..Default::default() });
    let arr_rec = mk_array(vec![big_rec(1.0, "a"), big_rec(2.0, "b"), big_rec(3.0, "c")]);
    assert_eq!(InlineRecAndRuntime_sumRecArray(arr_rec), 3);
    assert_eq!(InlineRecAndRuntime_sumRecArray(empty_array()), 0);

    // 5. DenseIntWin unchecked bit-word ops + sliding window + IntTree upgrade + CoW sharing
    let mut dm = ${rc}::new(Purs_Data_Map_Internal::Map::Leaf);
    for i in 0..120_i64 {
        dm = Purs_Data_Map_Internal::__purust_map_insert_int(i, mk_int(i * 10), dm);
    }
    let dm_snap = dm.clone();
    // Sliding window past 1024 while popping min
    for i in 120..1300_i64 {
        let (m2, popped) = Purs_Data_Map_Internal::__purust_map_pop_min_int(dm);
        assert_eq!(popped.unwrap().0, i - 120);
        dm = Purs_Data_Map_Internal::__purust_map_insert_int(i, mk_int(i * 10), m2);
    }
    assert_eq!(Purs_Data_Map_Internal::__purust_map_sz(dm_snap.as_ref()), 120, "CoW snapshot must stay intact");
    assert_eq!(Purs_Data_Map_Internal::__purust_map_lookup_int_ref(0, dm_snap.as_ref()).unwrap().unwrap_int(), 0);
    assert_eq!(Purs_Data_Map_Internal::__purust_map_sz(dm.as_ref()), 120);
    assert_eq!(Purs_Data_Map_Internal::__purust_map_find_min_kv(dm.as_ref()).unwrap().0.unwrap_int(), 1180);
    // Rekey and update_existing_int
    assert!(Purs_Data_Map_Internal::__purust_map_update_existing_int(1200, &mut dm, |v| mk_int(v.unwrap_int() + 1)));
    assert_eq!(Purs_Data_Map_Internal::__purust_map_lookup_int_ref(1200, dm.as_ref()).unwrap().unwrap_int(), 12001);
    dm = Purs_Data_Map_Internal::__purust_map_rekey_int(1200, 1299, mk_int(777), dm);
    assert!(Purs_Data_Map_Internal::__purust_map_lookup_int_ref(1200, dm.as_ref()).is_none());
    assert_eq!(Purs_Data_Map_Internal::__purust_map_lookup_int_ref(1299, dm.as_ref()).unwrap().unwrap_int(), 777);
    // Wide-span upgrade to IntTree + negative key
    dm = Purs_Data_Map_Internal::__purust_map_insert_int(-5000, mk_int(-5), dm);
    dm = Purs_Data_Map_Internal::__purust_map_insert_int(1_000_000, mk_int(999), dm);
    assert_eq!(Purs_Data_Map_Internal::__purust_map_lookup_int_ref(-5000, dm.as_ref()).unwrap().unwrap_int(), -5);
    assert_eq!(Purs_Data_Map_Internal::__purust_map_lookup_int_ref(1_000_000, dm.as_ref()).unwrap().unwrap_int(), 999);

    // 6. TlsScratchVec<MaybeUninit<_>> pool reuse
    for round in 0..4_usize {
        let mut vu32 = TlsScratchVec::<std::mem::MaybeUninit<u32>>::uninit_len(64);
        let mut vi64 = TlsScratchVec::<std::mem::MaybeUninit<i64>>::uninit_len(64);
        let mut vusz = TlsScratchVec::<std::mem::MaybeUninit<usize>>::uninit_len(64);
        for i in 0..64 {
            vu32[i].write((i + round) as u32);
            vi64[i].write(-((i + round) as i64));
            vusz[i].write(i * 3 + round);
        }
        assert_eq!(unsafe { vu32[63].assume_init() }, (63 + round) as u32);
        assert_eq!(unsafe { vi64[63].assume_init() }, -((63 + round) as i64));
        assert_eq!(unsafe { vusz[63].assume_init() }, 63 * 3 + round);
    }

    // 7. StrCharTemplate::new direct-to-u64 bit-exact match for ALL 0 <= na, nb with na+1+nb <= 7
    let src_a = "abcdef";
    let src_b = "uvwxyz";
    for na in 0..=6 {
        for nb in 0..=(6 - na) {
            let a = &src_a[..na];
            let b = &src_b[..nb];
            let tpl = StrCharTemplate::new(a, b);
            for ch in ['a', 'Z', '0', '_'] {
                let pk = tpl.pack_char(ch);
                assert_ne!(pk, 0);
                let expected_str = format!("{a}{ch}{b}");
                let mut m = Purs_Data_Map_Internal::__PurustLinearStringMap::<i64>::from_singleton_str(&expected_str, 42);
                assert!(m.contains_key_packed(pk), "pack mismatch for na={na}, nb={nb}, ch={ch}");
                let bytes = pk.to_be_bytes();
                let n = (bytes[7] as usize) - 1;
                assert_eq!(unsafe { std::str::from_utf8_unchecked(bytes.get_unchecked(..n)) }, expected_str);
            }
            assert_eq!(tpl.pack_char('é'), 0, "non-ASCII char must spill to pk=0");
        }
    }
    assert_eq!(StrCharTemplate::new("abcd", "efg").pk_base, 0, "len 8 must spill to pk_base=0");

    // 8. SmallStr::from_packed7_or_str + StackStr + InlineStrArray (ManuallyDrop cold drop_heap)
    {
        let mut wl: Vec<(SmallStr, i64)> = Vec::with_capacity(2);
        let tpl = StrCharTemplate::new("a", "cd");
        wl.push((SmallStr::from_packed7_or_str(tpl.pack_char('b'), "abcd"), 1));
        wl.push((SmallStr::from_packed7_or_str(0, "inline_16_bytes!"), 2));
        wl.push((SmallStr::from_packed7_or_str(0, "heap_smallstr_exceeding_22_bytes_🚀"), 3));
        assert_eq!(wl.len(), 3);
        assert_eq!(wl[0].0.as_str(), "abcd");
        assert_eq!(wl[1].0.as_str(), "inline_16_bytes!");
        assert_eq!(wl[2].0.as_str(), "heap_smallstr_exceeding_22_bytes_🚀");
        assert_eq!(wl[2].0.clone().into_string(), "heap_smallstr_exceeding_22_bytes_🚀");
    }
    {
        let mut ss_in = StackStr::<64>::new();
        ss_in.push_str("short");
        assert_eq!(ss_in.clone().into_string(), "short");
        let mut ss_hp = StackStr::<64>::new();
        ss_hp.push_str(&"x".repeat(100));
        assert_eq!(ss_hp.len(), 100);
        let ss_hp_drop = ss_hp.clone();
        assert_eq!(ss_hp.into_string().len(), 100);
        drop(ss_hp_drop);
    }
    {
        // InlineStrArray finish_inline + >128B spill + >8-field spill + drop_heap
        let mut fia = InlineStrArray::new();
        let buf_ptr = match &mut fia {
            InlineStrArray::Inline { buf, .. } => buf.as_mut_ptr() as *mut u8,
            _ => unreachable!(),
        };
        unsafe { std::ptr::copy_nonoverlapping(b"hiworld".as_ptr(), buf_ptr, 7); }
        let mut ends = [0u8; 8];
        ends[0] = 2;
        ends[1] = 7;
        fia.finish_inline(7, ends, 2);
        assert_eq!(fia.get_str(0), Some("hi"));
        assert_eq!(fia.get_str(1), Some("world"));
        assert_eq!(fia.get_str(2), None);
        assert!(fia.is_ascii());
        // Spill via >8 fields
        for i in 0..10 { fia.push_str(&format!("f{i}")); }
        assert_eq!(fia.len(), 12);
        assert_eq!(fia.get_str(11), Some("f9"));
        // Spill via >128 bytes + non-ASCII
        let mut fia2 = InlineStrArray::new();
        fia2.push_str(&"z".repeat(140));
        fia2.push_str("café");
        assert!(!fia2.is_ascii());
        assert_eq!(fia2.get_str(0).unwrap().len(), 140);
        assert_eq!(fia2.get_str(1), Some("café"));
    }

    // 9. str_cu_take/drop_slice_ascii_unchecked + charAt_fast / charAt_fast_ascii edge cases
    unsafe {
        assert_eq!(str_cu_take_slice_ascii_unchecked(-5, "hello"), "");
        assert_eq!(str_cu_take_slice_ascii_unchecked(0, "hello"), "");
        assert_eq!(str_cu_take_slice_ascii_unchecked(2, "hello"), "he");
        assert_eq!(str_cu_take_slice_ascii_unchecked(99, "hello"), "hello");
        assert_eq!(str_cu_drop_slice_ascii_unchecked(-5, "hello"), "hello");
        assert_eq!(str_cu_drop_slice_ascii_unchecked(2, "hello"), "llo");
        assert_eq!(str_cu_drop_slice_ascii_unchecked(99, "hello"), "");
        assert_eq!(str_cu_drop_slice_ascii_unchecked(1, ""), "");
    }
    assert_eq!(Purs_Data_String_CodeUnits::Data_String_CodeUnits__charAt_fast_ascii(-1, "abc", true), None);
    assert_eq!(Purs_Data_String_CodeUnits::Data_String_CodeUnits__charAt_fast_ascii(i64::MIN, "abc", true), None);
    assert_eq!(Purs_Data_String_CodeUnits::Data_String_CodeUnits__charAt_fast_ascii(i64::MAX, "abc", true), None);
    assert_eq!(Purs_Data_String_CodeUnits::Data_String_CodeUnits__charAt_fast_ascii(0, "abc", true), Some('a'));
    assert_eq!(Purs_Data_String_CodeUnits::Data_String_CodeUnits__charAt_fast_ascii(3, "abc", true), None);
    assert_eq!(Purs_Data_String_CodeUnits::Data_String_CodeUnits__charAt_fast(0, "a🚀b"), Some('a'));
    assert_eq!(Purs_Data_String_CodeUnits::Data_String_CodeUnits__charAt_fast(1, "a🚀b"), Some('🚀'));
    assert_eq!(Purs_Data_String_CodeUnits::Data_String_CodeUnits__charAt_fast(2, "a🚀b"), Some('b'));
    assert_eq!(Purs_Data_String_CodeUnits::Data_String_CodeUnits__charAt_fast(3, "a🚀b"), None);

    // 10. LinearStringMap short + long paths (fold_values_sorted_long, into_map_with_long) + RoStrHashMap::from_str_slice
    let mut lm_short = Purs_Data_Map_Internal::__PurustLinearStringMap::<i64>::from_singleton_str("bbb", 2);
    assert!(lm_short.try_insert_if_absent_str("aaa", || 1));
    assert!(!lm_short.try_insert_if_absent_str("aaa", || 99));
    lm_short.combine_str("bbb", 10, &|x, y| x + y);
    assert_eq!(lm_short.fold_values_sorted(0_i64, |acc, &v| acc * 100 + v), 112);

    let mut lm_mix = Purs_Data_Map_Internal::__PurustLinearStringMap::<i64>::from_singleton_str("bbb", 2);
    lm_mix.insert_str("aaa", 1);
    lm_mix.insert_str("long_key_exceeding_7_bytes", 3);
    let mix_order = lm_mix.fold_values_sorted(Vec::<i64>::new(), |mut v, &x| { v.push(x); v });
    assert_eq!(mix_order, vec![1, 2, 3], "short+long keys must fold in exact lexicographical order");

    let mut lm_mix2 = Purs_Data_Map_Internal::__PurustLinearStringMap::<i64>::from_singleton_str("zzz", 9);
    lm_mix2.insert_str("long_key_middle", 5);
    let m_mix = lm_mix2.into_map_int();
    assert_eq!(Purs_Data_Map_Internal::__purust_map_fold_values_int(m_mix.as_ref(), 0_i64, |a, x| a * 10 + x), 59);

    let slice_arr = [mk_string("aa"), mk_string("long_vocab_word_12345"), mk_string("aa")];
    let ro = Purs_Data_Map_Internal::__PurustRoStrHashMap::from_str_slice(&slice_arr);
    assert_eq!(ro.len(), 2);
    assert!(ro.contains_key("aa"));
    assert!(ro.contains_key("long_vocab_word_12345"));
    assert!(!ro.contains_key("missing"));
}
`;

  const dir = mkdtempSync(join(tmpdir(), `purust-inline-rec-${threaded ? 'arc' : 'rc'}-`));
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

test('inline records, Ctors reuse, Int32 narrowing, and runtime passes execute cleanly in Rc mode', () => {
  buildAndRun(false);
});

test('inline records, Ctors reuse, Int32 narrowing, and runtime passes execute cleanly in Arc (--threaded) mode', () => {
  buildAndRun(true);
});
