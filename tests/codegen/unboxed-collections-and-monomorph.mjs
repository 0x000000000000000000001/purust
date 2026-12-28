// Generalized regression tests for unboxed collections, StackStr, uniform
// record layouts, FlatIntHashMap, unboxed tuple keys, and STArray workers
// under both Rc (single-threaded) and Arc (--threaded) modes:
// - Value::Int32Array / IntItems::Ints32 / purust_slice_eq_i32 / Perceus O(1) snoc & CoW
// - StackStr<64> (MaybeUninit<u8>, stack fast path, >64B heap spill, UTF-8, into_string)
// - Value::SharedString (>32B) equality, slicing & clone
// - RecordLayouts uniform-scalar typed closed record struct + DynamicRecord widening fallback
// - FromFoldableMapValuesArray (Array.fromFoldable :: Map k v -> Array v)
// - FlatIntHashMap (read-only foldl Map.insert OrdInt -> HashMap<i64, Value>)
// - UnboxedTuple (Int, Int) map key stack comparison & miss-only Rc<Tuple> boxing
// - STArray IIFE beta-reduction + Let aliasing in analyzeSTWorkerGroup
// - MapIntrinsics runtime helpers: __PurustRoStrHashMap, __purust_set_from_array_str,
//   __purust_map_values_to_array, __purust_inthm_lookup_by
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
  ADT, Any, Array as ArrTy, Boolean as Bool, Func, Int, LitInt, LitString,
  Number as Num, Prop, Qualified, Record, Row, String as Str, Unit,
} from '../../output/PureScript.Backend.Optimizer.CoreFn/index.js';
import {
  Abs, Accessor, App, Branch, CtorSaturated, EffectBind, EffectDefer, EffectPure, Fail, GetProp, Let, Lit,
  Local, Op1, Op2, OpAdd, OpEq, OpIntNum, OpIntOrd, OpIsTag, OpStringAppend, Pair, PrimOp,
  Typed, UncurriedApp, UncurriedEffectApp, Var,
} from '../../output/PureScript.Backend.Optimizer.Syntax/index.js';
import { threadedPrelude, threadedRust } from '../../src/Purust/Threading.js';

const M = 'UnboxedCollectionsGen';
const iTy = Int.value;
const nTy = Num.value;
const bTy = Bool.value;
const sTy = Str.value;
const uTy = Unit.value;
const anyTy = Any.value;
const mapTy = new ADT('Map', ['Data', 'Map', 'Internal', 'Map'], [anyTy, anyTy]);
const maybeTy = new ADT('Maybe', ['Data', 'Maybe', 'Maybe'], [anyTy]);
const tupleTy = new ADT('Tuple', ['Data', 'Tuple', 'Tuple'], [anyTy, anyTy]);
const ordTy = new ADT('Ord', ['Data', 'Ord', 'Ord'], [anyTy]);
const effUnitTy = new ADT('Effect', ['Effect', 'Effect'], [uTy]);
const recPairTy = new Record(new Row([new Tuple('k', iTy), new Tuple('v', iTy)], Nothing.value));
const recMixedTy = new Record(new Row([new Tuple('flag', bTy), new Tuple('score', nTy), new Tuple('tag', iTy)], Nothing.value));

const q = (name, mod = M) => new Qualified(mod === null ? Nothing.value : new Just(mod), name);
const typed = (t, e) => new Typed(t, e);
const p = (name, lvl) => new Tuple(new Just(name), lvl);
const loc = (t, name, lvl) => typed(t, new Local(new Just(name), lvl));
const litI = n => typed(iTy, new Lit(new LitInt(n)));
const litS = s => typed(sTy, new Lit(new LitString(s)));
const binI = (op, a, b) => typed(iTy, new PrimOp(new Op2(new OpIntNum(op), a, b)));
const ordI = (op, a, b) => typed(bTy, new PrimOp(new Op2(new OpIntOrd(op), a, b)));
const appS = (a, b) => typed(sTy, new PrimOp(new Op2(OpStringAppend.value, a, b)));
const getProp = (fTy, base, k) => typed(fTy, new Accessor(base, new GetProp(k)));
const isTag = (mod, ctor, a) => typed(bTy, new PrimOp(new Op1(new OpIsTag(q(ctor, mod)), a)));
const failExpr = new Fail('Pattern match failed');

// 1. FromFoldableMapValuesArray: Data.Array.fromFoldableImpl foldableMap.foldr m
const mapValsTy = new Func([mapTy], new ArrTy(anyTy));
const mapVals = typed(mapValsTy, new Abs([p('m', 0)],
  typed(new ArrTy(anyTy), new UncurriedApp(
    new Var(q('fromFoldableImpl', 'Data.Array')),
    [
      new Accessor(new Var(q('foldableMap', 'Data.Map.Internal')), new GetProp('foldr')),
      loc(mapTy, 'm', 0),
    ],
  ))));

// 2. FlatIntHashMap: let tbl = foldl (\acc el -> Map.insert el.k el acc) Map.empty xs in lookup qk tbl
const insStep = typed(new Func([mapTy, recPairTy], mapTy), new Abs([p('acc', 10), p('el', 11)],
  typed(mapTy, new App(new Var(q('insert', 'Data.Map.Internal')), [
    new Var(q('ordInt', 'Data.Ord')),
    getProp(iTy, loc(recPairTy, 'el', 11), 'k'),
    loc(recPairTy, 'el', 11),
    loc(mapTy, 'acc', 10),
  ]))));
const flatIntLookupTy = new Func([new ArrTy(recPairTy), iTy], maybeTy);
const flatIntLookup = typed(flatIntLookupTy, new Abs([p('xs', 0), p('qk', 1)],
  typed(maybeTy, new Let(
    new Just('tbl'), 2,
    typed(mapTy, new UncurriedApp(new Var(q('foldlArray', 'Data.Foldable')), [
      insStep,
      new Var(q('empty', 'Data.Map.Internal')),
      loc(new ArrTy(recPairTy), 'xs', 0),
    ])),
    typed(maybeTy, new App(new Var(q('lookup', 'Data.Map.Internal')), [
      new Var(q('ordInt', 'Data.Ord')),
      loc(iTy, 'qk', 1),
      loc(mapTy, 'tbl', 2),
    ])),
  ))));

// 3. UnboxedTuple (Int, Int) key in Map alter (lookup + insert hit/miss)
const ordTupleII = typed(ordTy, new App(new Var(q('ordTuple', 'Data.Tuple')), [
  new Var(q('ordInt', 'Data.Ord')),
  new Var(q('ordInt', 'Data.Ord')),
]));
const bumpPairTy = new Func([iTy, iTy, mapTy], mapTy);
const bumpPair = typed(bumpPairTy, new Abs([p('a', 0), p('b', 1), p('m', 2)],
  typed(mapTy, new Let(
    new Just('k'), 3,
    typed(tupleTy, new CtorSaturated(q('Tuple', 'Data.Tuple'), 'Product', 'Tuple', 'Tuple', [
      new Tuple('value0', loc(iTy, 'a', 0)),
      new Tuple('value1', loc(iTy, 'b', 1)),
    ])),
    typed(mapTy, new Let(
      new Just('hit'), 4,
      typed(maybeTy, new App(new Var(q('lookup', 'Data.Map.Internal')), [
        new Var(q('ordTupleII')),
        loc(tupleTy, 'k', 3),
        loc(mapTy, 'm', 2),
      ])),
      typed(mapTy, new Branch([
        new Pair(isTag('Data.Maybe', 'Just', loc(maybeTy, 'hit', 4)),
          typed(mapTy, new App(new Var(q('insert', 'Data.Map.Internal')), [
            new Var(q('ordTupleII')),
            loc(tupleTy, 'k', 3),
            litI(2),
            loc(mapTy, 'm', 2),
          ]))),
      ], typed(mapTy, new App(new Var(q('insert', 'Data.Map.Internal')), [
        new Var(q('ordTupleII')),
        loc(tupleTy, 'k', 3),
        litI(1),
        loc(mapTy, 'm', 2),
      ])))),
    )),
  ))));

// 4. StackStr<64> speculative concat (non-owned literal prefix) checked via Map.member + __ro_strmap companion
const checkConcatTy = new Func([sTy, sTy, mapTy], bTy);
const checkConcat = typed(checkConcatTy, new Abs([p('a', 0), p('b', 1), p('dict', 2)],
  typed(bTy, new Let(
    new Just('cand'), 3,
    appS(litS('k_'), appS(loc(sTy, 'a', 0), loc(sTy, 'b', 1))),
    typed(bTy, new App(new Var(q('member', 'Data.Map.Internal')), [
      new Var(q('ordString', 'Data.Ord')),
      loc(sTy, 'cand', 3),
      loc(mapTy, 'dict', 2),
    ])),
  ))));

// 5. STArray worker with direct lengthImpl + IIFE beta-reduction + Let aliasing
const stIifeWriteTy = new Func([iTy, anyTy], effUnitTy);
const stIifeWrite = typed(stIifeWriteTy, new Abs([p('idx', 0), p('arr', 1)],
  typed(effUnitTy, new EffectDefer(
    typed(effUnitTy, new EffectBind(
      new Just('n'), 5,
      typed(new ADT('Effect', ['Effect', 'Effect'], [iTy]), new UncurriedEffectApp(new Var(q('lengthImpl', 'Data.Array.ST')), [
        loc(anyTy, 'arr', 1),
      ])),
      typed(effUnitTy, new App(
        typed(new Func([iTy, anyTy], effUnitTy), new Abs([p('i2', 2)],
          typed(new Func([anyTy], effUnitTy), new Abs([p('a2', 3)],
            typed(effUnitTy, new EffectBind(
              new Just('_'), 4,
              typed(effUnitTy, new UncurriedEffectApp(new Var(q('pokeImpl', 'Data.Array.ST')), [
                loc(iTy, 'i2', 2),
                binI(OpAdd.value, loc(iTy, 'i2', 2), loc(iTy, 'n', 5)),
                loc(anyTy, 'a2', 3),
              ])),
              typed(effUnitTy, new EffectPure(typed(uTy, new Var(q('unit', 'Data.Unit'))))),
            )))))),
        [loc(iTy, 'idx', 0), loc(anyTy, 'arr', 1)],
      )),
    ))))));

// 6. SetFromFoldableArray OrdString -> __purust_set_from_array_str
const strSetFromArrTy = new Func([new ArrTy(sTy)], mapTy);
const strSetFromArr = typed(strSetFromArrTy, new Abs([p('xs', 0)],
  typed(mapTy, new App(new Var(q('fromFoldable', 'Data.Set')), [
    new Var(q('foldableArray', 'Data.Foldable')),
    new Var(q('ordString', 'Data.Ord')),
    loc(new ArrTy(sTy), 'xs', 0),
  ]))));

const arities = mapFromFoldable(ordString)(foldableArray)([
  new Tuple('Data_Maybe_Nothing', maybeTy),
  new Tuple('Data_Maybe_Just', new Func([anyTy], maybeTy)),
  new Tuple('Data_Tuple_Tuple', new Func([anyTy, anyTy], tupleTy)),
  new Tuple('Data_Map_Internal_Leaf', mapTy),
  new Tuple('Data_Map_Internal_Node', new Func([iTy, iTy, anyTy, anyTy, mapTy, mapTy], mapTy)),
  new Tuple('Data_Ord_ordInt', ordTy),
  new Tuple('Data_Ord_ordString', ordTy),
  new Tuple('Data_Tuple_ordTuple', new Func([ordTy, ordTy], ordTy)),
  new Tuple('Data_Unit_unit', uTy),
  new Tuple(`${M}_ordTupleII`, ordTy),
  new Tuple(`${M}_mapVals`, mapValsTy),
  new Tuple(`${M}_flatIntLookup`, flatIntLookupTy),
  new Tuple(`${M}_bumpPair`, bumpPairTy),
  new Tuple(`${M}_checkConcat`, checkConcatTy),
  new Tuple(`${M}_stIifeWrite`, stIifeWriteTy),
  new Tuple(`${M}_strSetFromArr`, strSetFromArrTy),
]);

const shapes = setFromFoldable(foldableArray)(ordString)(['k,v', 'flag,score,tag']);
const typedLayouts = mapFromFoldable(ordString)(foldableArray)([
  new Tuple('Record_k_v', mapFromFoldable(ordString)(foldableArray)([
    new Tuple('k', FieldInt.value),
    new Tuple('v', FieldInt.value),
  ])),
  new Tuple('Record_flag_score_tag', mapFromFoldable(ordString)(foldableArray)([
    new Tuple('flag', FieldBoolean.value),
    new Tuple('score', FieldNumber.value),
    new Tuple('tag', FieldInt.value),
  ])),
]);

const generated = codegenModuleWithLayouts(typedLayouts)({
  threaded: false,
  moduleValues: setFromFoldable(foldableArray)(ordString)([`${M}_ordTupleII`]),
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
      new Tuple('ordTupleII', ordTupleII),
      new Tuple('mapVals', mapVals),
      new Tuple('flatIntLookup', flatIntLookup),
      new Tuple('bumpPair', bumpPair),
      new Tuple('checkConcat', checkConcat),
      new Tuple('stIifeWrite', stIifeWrite),
      new Tuple('strSetFromArr', strSetFromArr),
    ] },
  ],
});

const runtime = fileURLToPath(new URL('../../runtime/perceus_ptr/src/lib.rs', import.meta.url));

test('unboxed collections and monomorphization structural codegen assertions', () => {
  assert.match(generated, /__purust_map_values_to_array/,
    'mapVals must lower Array.fromFoldable on Map to __purust_map_values_to_array');
  assert.match(generated, /__PurustFlatIntTable::from_pairs/,
    'flatIntLookup must lower read-only foldl Map.insert OrdInt to __PurustFlatIntTable');
  assert.match(generated, /__purust_inthm_lookup_by/,
    'flatIntLookup must query FlatIntHashMap via __purust_inthm_lookup_by');
  assert.match(generated, /let mut purs_local_\d+: \(i64, i64\) = \(/,
    'bumpPair must unbox (Int, Int) map key to stack tuple');
  assert.match(generated, /__mk_kt: \(i64, i64\)/,
    'bumpPair must compare stack (i64, i64) key without Rc<Tuple> on hit');
  assert.match(generated, /StackStr::<64>::new\(\)/,
    'checkConcat must lower speculative concat + Map.member to StackStr<64>');
  assert.match(generated, /fn UnboxedCollectionsGen_checkConcat__ro_strmap/,
    'checkConcat must emit __ro_strmap companion for read-only Map String param');
  assert.match(generated, /pub fn UnboxedCollectionsGen_stIifeWrite__st</,
    'stIifeWrite must pass analyzeSTWorkerGroup through IIFE beta-reduction + Let aliasing');
  assert.match(generated, /__purust_set_from_array_str/,
    'strSetFromArr must lower Set.fromFoldable OrdString to __purust_set_from_array_str');
});

function buildAndRun(threaded) {
  const preludeRaw = codegenPreludeWithRenamesAndLayouts(emptyMap)(typedLayouts)(['k,v', 'flag,score,tag']);
  const prelude = threaded ? threadedPrelude(preludeRaw) : preludeRaw;
  const mapModRaw = emitMapRuntimeHelpers;
  const mapMod = threaded ? threadedRust(mapModRaw) : mapModRaw;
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
mod Purs_Data_Tuple_Ord {
    use super::Purs_Data_Ord::{Ord, Data_Ord_ordInt};
    pub fn Data_Tuple_ordTuple(_a: ${rc}<Ord>, _b: ${rc}<Ord>) -> ${rc}<Ord> { Data_Ord_ordInt() }
}
use Purs_Data_Ord::*;
use Purs_Data_Tuple_Ord::*;

#[allow(non_snake_case)]
mod Purs_Data_Array_ST {
    use crate::perceus_ptr;
    use std::sync::Mutex;
    pub enum PurustSTBuf {
        Empty,
        Int32s(perceus_ptr::PerceusPtr<Vec<i32>>),
        Ints(perceus_ptr::PerceusPtr<Vec<i64>>),
        Numbers(perceus_ptr::PerceusPtr<Vec<f64>>),
        Boxed(perceus_ptr::PerceusPtr<Vec<crate::UnknownType>>),
    }
    impl PurustSTBuf {
        pub fn as_slice_bytes(&self) -> Option<&[u8]> { None }
        pub fn as_slice_int32s(&self) -> Option<&[i32]> { match self { Self::Empty => Some(&[][..]), Self::Int32s(v) => Some(v.as_slice()), _ => None } }
        pub fn ensure_slice_int32s(&mut self) -> Option<&[i32]> { self.as_slice_int32s() }
        pub fn as_slice_numbers(&self) -> Option<&[f64]> { match self { Self::Empty => Some(&[][..]), Self::Numbers(v) => Some(v.as_slice()), _ => None } }
        pub fn as_slice_boxed(&self) -> Option<&[crate::UnknownType]> { match self { Self::Empty => Some(&[][..]), Self::Boxed(v) => Some(v.as_slice()), _ => None } }
        pub fn try_mut_bytes(&mut self) -> Option<&mut Vec<u8>> { None }
        pub fn try_mut_int32s_or_empty(&mut self) -> Option<&mut Vec<i32>> { self.ensure_mut_int32s() }
        pub fn try_byte_guard(&mut self) -> Option<PurustSTByteGuard<'_>> { None }
        pub fn ensure_mut_int32s(&mut self) -> Option<&mut Vec<i32>> { if matches!(self, Self::Empty) { *self = Self::Int32s(perceus_ptr::PerceusPtr::new(Vec::new())); } match self { Self::Int32s(v) => Some(perceus_ptr::PerceusPtr::make_mut(v)), _ => None } }
        pub fn ensure_mut_numbers(&mut self) -> Option<&mut Vec<f64>> { if matches!(self, Self::Empty) { *self = Self::Numbers(perceus_ptr::PerceusPtr::new(Vec::new())); } match self { Self::Numbers(v) => Some(perceus_ptr::PerceusPtr::make_mut(v)), _ => None } }
        pub fn ensure_mut_boxed(&mut self) -> Option<&mut Vec<crate::UnknownType>> { if matches!(self, Self::Empty) { *self = Self::Boxed(perceus_ptr::PerceusPtr::new(Vec::new())); } match self { Self::Boxed(v) => Some(perceus_ptr::PerceusPtr::make_mut(v)), _ => None } }
    }
    #[allow(dead_code)]
    pub struct PurustSTByteGuard<'a> { _buf: &'a mut PurustSTBuf }
    impl<'a> PurustSTByteGuard<'a> {
        pub fn as_bytes_mut_slice(&mut self) -> Option<&mut [u8]> { None }
        pub fn len(&self) -> usize { 0 }
        pub fn reserve(&mut self, _n: usize) {}
        pub fn peek(&self, _i: i64) -> Option<i64> { None }
        pub fn peek_partial(&self, _i: i64) -> i64 { unreachable!() }
        pub fn poke(&mut self, _i: i64, _v: i64) -> bool { false }
        pub fn poke_partial(&mut self, _i: i64, _v: i64) { unreachable!() }
        pub fn push(&mut self, _v: i64) -> usize { unreachable!() }
        pub fn pop(&mut self) -> Option<i64> { None }
    }
    pub struct StCell(pub Mutex<PurustSTBuf>);
    impl StCell {
        pub fn lock(&self) -> std::sync::MutexGuard<'_, PurustSTBuf> { self.0.lock().unwrap() }
    }
    pub fn purust_st_array(v: &crate::UnknownType) -> ${rc}<StCell> {
        v.clone().into_class_shared::<StCell>()
    }
    pub fn Data_Array_ST_length_ref_now(arr: &crate::UnknownType) -> crate::UnknownType {
        let cell = purust_st_array(arr);
        let g = cell.lock();
        let n = match &*g { PurustSTBuf::Int32s(v) => v.len(), _ => 0 };
        crate::mk_int(n as i64)
    }
    pub fn Data_Array_ST_poke_ref_now(i: i64, val: crate::UnknownType, arr: &crate::UnknownType) -> crate::UnknownType {
        let cell = purust_st_array(arr);
        let mut g = cell.lock();
        if let PurustSTBuf::Int32s(ref mut rc) = *g {
            if let Ok(u) = usize::try_from(i) {
                let v = perceus_ptr::PerceusPtr::make_mut(rc);
                if u < v.len() { v[u] = val.unwrap_int() as i32; return crate::mk_bool(true); }
            }
        }
        crate::mk_bool(false)
    }
}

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
    ${mapMod.replace(/std::rc::Rc/g, rc).replace(/crate::Map/g, 'Map').replace(/Purs_Data_Maybe::/g, 'Purs_Data_Maybe::')}
}

#[allow(non_snake_case)]
#[inline(always)]
fn Data_Unit_unit() {}

${body}

fn main() {
    // 1. Int32Array + IntItems::Ints32 + purust_slice_eq_i32 + Perceus snoc CoW
    let a32 = mk_int32_array(vec![1, -2, 300000, i32::MIN, i32::MAX]);
    let b32 = mk_int32_array(vec![1, -2, 300000, i32::MIN, i32::MAX]);
    assert!(matches!(IntItems::from(&a32), IntItems::Ints32(s) if s.len() == 5));
    if let (IntItems::Ints32(sa), IntItems::Ints32(sb)) = (IntItems::from(&a32), IntItems::from(&b32)) {
        assert!(purust_slice_eq_i32(sa.as_slice(), sb.as_slice()));
    }
    let shared_copy = a32.clone();
    let snocced = purust_array_snoc(a32, mk_int(42));
    assert_eq!(shared_copy.array_len(), 5);
    assert_eq!(snocced.array_len(), 6);
    assert_eq!(snocced.array_get_opt(5).unwrap().unwrap_int(), 42);
    let snoc_unique = purust_array_snoc(snocced, mk_int(99));
    assert_eq!(snoc_unique.array_len(), 7);
    assert_eq!(snoc_unique.array_get_opt(6).unwrap().unwrap_int(), 99);

    // 2. StackStr<64> stack path + >64B heap spill + UTF-8
    let mut ss = StackStr::<64>::new();
    ss.push_str("hello ");
    ss.push_str("héllo 🚀");
    assert_eq!(ss.as_str(), "hello héllo 🚀");
    assert_eq!(ss.to_owned_string(), "hello héllo 🚀");
    let big = "a".repeat(80);
    ss.push_str(&big);
    assert_eq!(ss.as_str().len(), "hello héllo 🚀".len() + 80);
    let owned = ss.into_string();
    assert!(owned.ends_with(&big));

    // 3. Value::SharedString (>32B) + Value::String equality
    let long_s = "0123456789abcdef0123456789abcdef_extra";
    let vs = mk_string(long_s);
    assert_eq!(vs.unwrap_string_ref(), long_s);
    assert_eq!(vs.clone().into_string(), long_s);

    // 4. Typed uniform-scalar closed record (<= 16B InlineRec + i32 FieldInt) + DynamicRecord widening fallback
    assert_eq!(std::mem::size_of::<Value>(), 24);
    let mut r = Record_flag_score_tag::into_value(Record_flag_score_tag {
        flag: true,
        score: 3.5,
        tag: 42,
    });
    assert_eq!(r.get_flag().unwrap_bool(), true);
    assert_eq!(r.get_score().unwrap_number(), 3.5);
    assert_eq!(r.get_tag().unwrap_int(), 42);
    // Widening fallback: writing a non-scalar string into typed field converts to DynamicRecord cleanly
    r.set_tag(mk_string("widened"));
    assert_eq!(r.get_tag().unwrap_string_ref(), "widened");
    assert_eq!(r.get_flag().unwrap_bool(), true);
    assert_eq!(r.get_score().unwrap_number(), 3.5);

    // 5. FlatIntHashMap + FromFoldableMapValuesArray
    let rec = |k: i64, v: i64| Record_k_v::into_value(Record_k_v { k: k as i32, v: v as i32 });
    let xs = mk_array(vec![rec(30, 300), rec(10, 100), rec(20, 200), rec(10, 101)]);
    match &*UnboxedCollectionsGen_flatIntLookup(xs.clone(), 10) {
        Purs_Data_Maybe::Maybe::Just(v) => assert_eq!(v.get_v().unwrap_int(), 101),
        _ => panic!("expected Just for key 10"),
    }
    match &*UnboxedCollectionsGen_flatIntLookup(xs, 999) {
        Purs_Data_Maybe::Maybe::Nothing => {}
        _ => panic!("expected Nothing for key 999"),
    }

    // 6. UnboxedTuple (Int, Int) map key + FromFoldableMapValuesArray
    let mut m = ${rc}::new(Purs_Data_Map_Internal::Map::Leaf);
    m = UnboxedCollectionsGen_bumpPair(1, 2, m);
    m = UnboxedCollectionsGen_bumpPair(3, 4, m);
    m = UnboxedCollectionsGen_bumpPair(1, 2, m); // hit!
    let vals = UnboxedCollectionsGen_mapVals(m);
    assert_eq!(vals.array_len(), 2);
    assert_eq!(vals.array_get_opt(0).unwrap().unwrap_int(), 2);
    assert_eq!(vals.array_get_opt(1).unwrap().unwrap_int(), 1);

    // 7. Set.fromFoldable OrdString + StackStr<64> Map.member + __PurustRoStrHashMap
    let sset = UnboxedCollectionsGen_strSetFromArr(mk_array(vec![
        mk_string("k_foobar"),
        mk_string("alpha"),
        mk_string("k_foobar"),
        mk_string("zeta_long_key_exceeding_8_bytes"),
    ]));
    assert!(UnboxedCollectionsGen_checkConcat("foo".into(), "bar".into(), sset.clone()));
    assert!(!UnboxedCollectionsGen_checkConcat("foo".into(), "baz".into(), sset.clone()));
    let ro = Purs_Data_Map_Internal::__PurustRoStrHashMap::from_map(sset.as_ref());
    assert!(UnboxedCollectionsGen_checkConcat__ro_strmap("foo".into(), "bar".into(), &ro));
    assert!(!UnboxedCollectionsGen_checkConcat__ro_strmap("foo".into(), "baz".into(), &ro));
    assert!(ro.contains_key("alpha"));
    assert!(ro.contains_key("zeta_long_key_exceeding_8_bytes"));
    assert!(!ro.contains_key("missing"));

    // 8. STArray IIFE beta-reduction + Let aliasing (__st worker)
    let mut vec = vec![0_i32; 8];
    UnboxedCollectionsGen_stIifeWrite__st(3, &mut vec);
    assert_eq!(vec[3], 11);
}
`;

  const dir = mkdtempSync(join(tmpdir(), `purust-unboxed-coll-${threaded ? 'arc' : 'rc'}-`));
  try {
    const rsPath = join(dir, 'main.rs');
    const binPath = join(dir, 'main');
    writeFileSync(rsPath, src);
    const rustcArgs = ['--edition=2021', '-O', '-A', 'warnings', ...(threaded ? ['--cfg', 'feature="threaded"'] : []), rsPath, '-o', binPath];
    const compile = spawnSync('rustc', rustcArgs, { encoding: 'utf8' });
    assert.equal(compile.status, 0, `rustc (${threaded ? 'Arc' : 'Rc'}) failed:\n${compile.stderr}`);
    const run = spawnSync(binPath, [], { encoding: 'utf8' });
    assert.equal(run.status, 0, `binary (${threaded ? 'Arc' : 'Rc'}) failed:\n${run.stderr}`);
  } finally {
    rmSync(dir, { recursive: true, force: true });
  }
}

test('unboxed collections and monomorphization passes execute cleanly in Rc mode', () => {
  buildAndRun(false);
});

test('unboxed collections and monomorphization passes execute cleanly in Arc (--threaded) mode', () => {
  buildAndRun(true);
});
