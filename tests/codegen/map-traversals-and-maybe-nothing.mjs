// Generalized multi-type regression tests for:
// 1. Immortal Maybe::__purust_ctor_Nothing() across fused Option/Map intrinsics
// 2. Zero-clone ADT and closed-record field borrowing in FusedOptEmit.emitBorrowedAny
// 3. Native all-representation Map traversals (Leaf, Node, IntWin, IntTree, PairTree,
//    FlatStr, FlatStr7, FlatStr7Int) without __purust_map_as_avl_cow_slow:
//    __purust_map_foldr_entries, __purust_map_any_by, __purust_map_any_with_key_by,
//    __purust_map_filter_with_key_by/owned_by, __purust_map_map_values,
//    and Array.fromFoldable (Map.values / Map.keys) fusion.
// Exercises Int, Number (NaN, -0.0, +/-Inf, non-associative float fold order),
// String (ASCII + UTF-8), Boolean, Record, ADT, and newtype payloads in Rc and Arc modes.
import assert from 'node:assert/strict';
import test from 'node:test';
import { mkdtempSync, writeFileSync, rmSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { spawnSync } from 'node:child_process';
import { fileURLToPath } from 'node:url';
import { codegenModuleWithLayouts, codegenPreludeWithRenamesAndLayouts } from '../../output/Purust.CodeGen/index.js';
import { emitMapRuntimeHelpers, overrideMapBinding, overrideDataMapBinding, overrideMapValueBinding } from '../../output/Purust.MapIntrinsics/index.js';
import { empty as emptyMap, fromFoldable as mapFromFoldable } from '../../output/Data.Map/index.js';
import { empty as emptySet, fromFoldable as setFromFoldable } from '../../output/Data.Set/index.js';
import { foldableArray } from '../../output/Data.Foldable/index.js';
import { ordString } from '../../output/Data.Ord/index.js';
import { Just, Nothing } from '../../output/Data.Maybe/index.js';
import { Tuple } from '../../output/Data.Tuple/index.js';
import {
  ADT, Any, Array as ArrTy, Boolean as Bool, Func, Int, LitInt, Number as Num,
  Qualified, Record, Row, String as Str, SumType, Unit,
} from '../../output/PureScript.Backend.Optimizer.CoreFn/index.js';
import {
  Abs, Accessor, App, Branch, Fail, GetCtorField, GetProp, Let, Lit, Local, Op1, Op2, OpAdd, OpArrayLength, OpIntNum, OpIntOrd, OpIsTag, OpLt,
  Pair, PrimOp, Typed, Var,
} from '../../output/PureScript.Backend.Optimizer.Syntax/index.js';
import { threadedPrelude, threadedRust } from '../../src/Purust/Threading.js';

const M = 'MapTraversalGen';
const iTy = Int.value;
const anyTy = Any.value;
const mapTy = new ADT('Map', ['Data', 'Map', 'Internal', 'Map'], [anyTy, anyTy]);
const listTy = new ADT('List', ['Data', 'List', 'Types', 'List'], [anyTy]);
const maybeTy = new ADT('Maybe', ['Data', 'Maybe', 'Maybe'], [anyTy]);
const ordTy = new ADT('Ord', ['Data', 'Ord', 'Ord'], [anyTy]);
const foldTy = new ADT('Foldable', ['Data', 'Foldable', 'Foldable'], []);
const boxAdtTy = new ADT('BoxArr', [M, 'BoxArr'], [anyTy]);
const recArrTy = new Record(new Row([new Tuple('items', new ArrTy(anyTy)), new Tuple('tag', iTy)], Nothing.value));

const q = (name, mod = M) => new Qualified(mod === null ? Nothing.value : new Just(mod), name);
const typed = (t, e) => new Typed(t, e);
const p = (name, lvl) => new Tuple(new Just(name), lvl);
const loc = (t, name, lvl) => typed(t, new Local(new Just(name), lvl));
const failExpr = new Fail('Pattern match failed');

// 1. ADT field array index while ADT stays live (like NameIndex.lookup__pborrow / multi-use ADT)
const justVar = new Var(q('Just', 'Data.Maybe'));
const nothingVar = new Var(q('Nothing', 'Data.Maybe'));
const adtIdxBody = typed(maybeTy, new Branch([
  new Pair(
    typed(Bool.value, new PrimOp(new Op1(new OpIsTag(q('BoxArr', M)), loc(boxAdtTy, 'b', 0)))),
    typed(maybeTy, new Let(new Just('res'), 2,
      typed(maybeTy, new App(new Var(q('indexImpl', 'Data.Array')), [
        justVar,
        nothingVar,
        typed(anyTy, new Accessor(loc(boxAdtTy, 'b', 0), new GetCtorField(q('BoxArr', M), SumType.value, 'BoxArr', 'BoxArr', 'value1', 1))),
        loc(iTy, 'i', 1),
      ])),
      typed(maybeTy, new Branch([
        new Pair(
          typed(Bool.value, new PrimOp(new Op2(new OpIntOrd(OpLt.value),
            typed(iTy, new Accessor(loc(boxAdtTy, 'b', 0), new GetCtorField(q('BoxArr', M), SumType.value, 'BoxArr', 'BoxArr', 'value0', 0))),
            typed(iTy, new Lit(new LitInt(0))),
          ))),
          typed(maybeTy, nothingVar),
        ),
      ], loc(maybeTy, 'res', 2))),
    )),
  ),
], typed(maybeTy, nothingVar)));
const adtIdxTy = new Func([boxAdtTy, iTy], maybeTy);

// 1b. ADT field borrowed as array_get_opt receiver while dead ADT is also read inside index arg (regression for E0505)
const adtLastElemBody = typed(maybeTy, new Branch([
  new Pair(
    typed(Bool.value, new PrimOp(new Op1(new OpIsTag(q('BoxArr', M)), loc(boxAdtTy, 'b', 0)))),
    typed(maybeTy, new App(new Var(q('indexImpl', 'Data.Array')), [
      justVar,
      nothingVar,
      typed(anyTy, new Accessor(loc(boxAdtTy, 'b', 0), new GetCtorField(q('BoxArr', M), SumType.value, 'BoxArr', 'BoxArr', 'value1', 1))),
      typed(iTy, new PrimOp(new Op2(new OpIntNum(OpAdd.value),
        typed(iTy, new PrimOp(new Op1(OpArrayLength.value,
          typed(anyTy, new Accessor(loc(boxAdtTy, 'b', 0), new GetCtorField(q('BoxArr', M), SumType.value, 'BoxArr', 'BoxArr', 'value1', 1))),
        ))),
        typed(iTy, new Lit(new LitInt(-1))),
      ))),
    ])),
  ),
], typed(maybeTy, nothingVar)));
const adtLastElemTy = new Func([boxAdtTy], maybeTy);

// 2. Closed-record field array index: Data.Array.indexImpl Just Nothing rec.items idx
const recIdxBody = typed(maybeTy, new App(new Var(q('indexImpl', 'Data.Array')), [
  justVar,
  nothingVar,
  typed(anyTy, new Accessor(loc(recArrTy, 'r', 0), new GetProp('items'))),
  loc(iTy, 'i', 1),
]));
const recIdxTy = new Func([recArrTy, iTy], maybeTy);

// 3. Map.lookup returning immortal Maybe::Nothing on miss
const mapLookupBody = typed(maybeTy, new App(new Var(q('lookup', 'Data.Map.Internal')), [
  typed(ordTy, new Var(q('ordString', 'Data.Ord'))),
  loc(Str.value, 'k', 0),
  loc(mapTy, 'm', 1),
]));
const mapLookupTy = new Func([Str.value, mapTy], maybeTy);

// 4. Array.fromFoldable foldableList (Map.values m) -> __purust_map_values_to_array
const mapValsArrBody = typed(new ArrTy(anyTy), new App(new Var(q('fromFoldable', 'Data.Array')), [
  typed(foldTy, new Var(q('foldableList', 'Data.List.Types'))),
  typed(listTy, new App(new Var(q('values', 'Data.Map.Internal')), [loc(mapTy, 'm', 0)])),
]));
const mapValsArrTy = new Func([mapTy], new ArrTy(anyTy));

// 5. Array.fromFoldable foldableList (Map.keys m) -> __purust_map_keys_to_array
const mapKeysArrBody = typed(new ArrTy(anyTy), new App(new Var(q('fromFoldable', 'Data.Array')), [
  typed(foldTy, new Var(q('foldableList', 'Data.List.Types'))),
  typed(listTy, new App(new Var(q('keys', 'Data.Map.Internal')), [loc(mapTy, 'm', 0)])),
]));
const mapKeysArrTy = new Func([mapTy], new ArrTy(anyTy));

const arities = mapFromFoldable(ordString)(foldableArray)([
  new Tuple('Data_Array_indexImpl', new Func([anyTy, anyTy, new ArrTy(anyTy), iTy], maybeTy)),
  new Tuple('Data_Array_fromFoldable', new Func([foldTy, anyTy], new ArrTy(anyTy))),
  new Tuple('Data_Map_Internal_Node', new Func([iTy, iTy, anyTy, anyTy, mapTy, mapTy], mapTy)),
  new Tuple('Data_Map_Internal_Leaf', mapTy),
  new Tuple('Data_Map_Internal_lookup', new Func([ordTy, anyTy, mapTy], maybeTy)),
  new Tuple('Data_Map_Internal_values', new Func([mapTy], listTy)),
  new Tuple('Data_Map_Internal_keys', new Func([mapTy], listTy)),
  new Tuple('Data_Tuple_Tuple', new Func([anyTy, anyTy], new ADT('Tuple', ['Data', 'Tuple', 'Tuple'], [anyTy, anyTy]))),
  new Tuple('Data_Maybe_Just', new Func([anyTy], maybeTy)),
  new Tuple('Data_Maybe_Nothing', maybeTy),
  new Tuple('Data_Ord_ordInt', ordTy),
  new Tuple('Data_Ord_ordString', ordTy),
  new Tuple(`${M}_EmptyArr`, boxAdtTy),
  new Tuple(`${M}_BoxArr`, new Func([iTy, anyTy], boxAdtTy)),
]);

const coreFnMod = {
  name: M,
  dataDecls: [
    { name: 'BoxArr', constructors: [{ name: 'EmptyArr', fields: [] }, { name: 'BoxArr', fields: [iTy, anyTy] }] },
  ],
  classDecls: [],
};

const backendMod = {
  name: M,
  bindings: [
    { recursive: false, bindings: [new Tuple('adtIdx', typed(adtIdxTy, new Abs([p('b', 0), p('i', 1)], adtIdxBody)))] },
    { recursive: false, bindings: [new Tuple('adtLastElem', typed(adtLastElemTy, new Abs([p('b', 0)], adtLastElemBody)))] },
    { recursive: false, bindings: [new Tuple('recIdx', typed(recIdxTy, new Abs([p('r', 0), p('i', 1)], recIdxBody)))] },
    { recursive: false, bindings: [new Tuple('mapLookup', typed(mapLookupTy, new Abs([p('k', 0), p('m', 1)], mapLookupBody)))] },
    { recursive: false, bindings: [new Tuple('mapValsArr', typed(mapValsArrTy, new Abs([p('m', 0)], mapValsArrBody)))] },
    { recursive: false, bindings: [new Tuple('mapKeysArr', typed(mapKeysArrTy, new Abs([p('m', 0)], mapKeysArrBody)))] },
  ],
};

const shapes = setFromFoldable(foldableArray)(ordString)(['items,tag']);
const generated = codegenModuleWithLayouts(emptyMap)({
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
})(emptyMap)(arities)(emptyMap)(coreFnMod)(backendMod);
const runtime = fileURLToPath(new URL('../../runtime/perceus_ptr/src/lib.rs', import.meta.url));

test('immortal Maybe::Nothing, ADT/record borrow, and native Map traversals emit expected code', () => {
  const adtIdxBlock = generated.slice(generated.indexOf('fn MapTraversalGen_adtIdx'), generated.indexOf('pub fn MapTraversalGen_recIdx'));
  assert.ok(adtIdxBlock.includes('ref __f'), 'adtIdx must borrow ADT array field directly without cloning');
  assert.ok(adtIdxBlock.includes('=> __f, _ => unreachable!() } }).array_get_opt('), 'adtIdx must pass borrowed ADT array field directly to array_get_opt without cloning');
  assert.ok(adtIdxBlock.includes('Maybe::__purust_ctor_Nothing()'), 'adtIdx must return immortal Maybe::__purust_ctor_Nothing()');

  const recIdxBlock = generated.slice(generated.indexOf('pub fn MapTraversalGen_recIdx'), generated.indexOf('pub fn MapTraversalGen_mapLookup'));
  assert.ok(recIdxBlock.includes('borrow_from_value'), 'recIdx must borrow closed-record array field without cloning');
  assert.ok(recIdxBlock.includes('Maybe::__purust_ctor_Nothing()'), 'recIdx must return immortal Maybe::__purust_ctor_Nothing()');

  const mapLookupBlock = generated.slice(generated.indexOf('pub fn MapTraversalGen_mapLookup'), generated.indexOf('pub fn MapTraversalGen_mapValsArr'));
  assert.ok(mapLookupBlock.includes('Maybe::__purust_ctor_Nothing()'), 'mapLookup must return immortal Maybe::__purust_ctor_Nothing()');
  assert.ok(!mapLookupBlock.includes('Rc::new(Purs_Data_Maybe::Maybe::Nothing)'), 'mapLookup must not heap-allocate Maybe::Nothing');

  assert.ok(generated.includes('__purust_map_values_to_array'), 'Array.fromFoldable (Map.values m) must fuse to __purust_map_values_to_array');
  assert.ok(generated.includes('__purust_map_keys_to_array'), 'Array.fromFoldable (Map.keys m) must fuse to __purust_map_keys_to_array');

  const classFields = mapFromFoldable(ordString)(foldableArray)([
    new Tuple('Data_Functor_Functor', []),
    new Tuple('Data_Foldable_Foldable', []),
    new Tuple('Data_FoldableWithIndex_FoldableWithIndex', []),
    new Tuple('Data_Monoid_Monoid', []),
  ]);
  for (const [name, params, expectSub] of [
    ['values', ['m'], '__purust_map_foldr_entries'],
    ['keys', ['m'], '__purust_map_foldr_entries'],
    ['any', ['p', 'm'], '__purust_map_any_by'],
    ['anyWithKey', ['p', 'm'], '__purust_map_any_with_key_by'],
    ['filterKeys', ['o', 'p'], '__purust_map_filter_with_key_owned_by'],
    ['filterKeys', ['o', 'p', 'm'], '__purust_map_filter_with_key_owned_by'],
  ]) {
    const ov = overrideMapBinding(name)(params);
    assert.ok(ov instanceof Just && ov.value0.includes(expectSub), `overrideMapBinding(${name}) must emit ${expectSub}`);
  }
  for (const [name, expectSub] of [
    ['functorMap', '__purust_map_map_values'],
    ['foldableMap', '__purust_map_foldr_entries'],
    ['foldableWithIndexMap', '__purust_map_foldr_entries'],
  ]) {
    const ov = overrideMapValueBinding(classFields)(name);
    assert.ok(ov instanceof Just && ov.value0.includes(expectSub), `overrideMapValueBinding(${name}) must emit ${expectSub}`);
  }
  const dmKeys = overrideDataMapBinding('keys')(['m']);
  assert.ok(dmKeys instanceof Just && dmKeys.value0.includes('__purust_map_keys_to_set'), 'overrideDataMapBinding(keys) must emit __purust_map_keys_to_set');
});

function buildAndRun(threaded) {
  const preludeRaw = codegenPreludeWithRenamesAndLayouts(emptyMap)(emptyMap)(['items,tag']);
  const prelude = threaded ? threadedPrelude(preludeRaw) : preludeRaw;
  const mapModRaw = emitMapRuntimeHelpers.replaceAll('crate::Map', 'Map');
  const mapMod = threaded ? threadedRust(mapModRaw) : mapModRaw;
  const body = threaded ? threadedRust(generated) : generated;
  const rc = threaded ? 'std::sync::Arc' : 'std::rc::Rc';

  const src = `${prelude}
extern crate self as purust_core;
#[path = ${JSON.stringify(runtime)}] mod perceus_ptr;

#[allow(non_snake_case)]
mod Purs_Data_Maybe {
    #[derive(Clone)]
    pub enum Maybe { Nothing, Just(crate::UnknownType) }
    impl Maybe {
        pub fn __purust_ctor_Nothing() -> ${rc}<Self> {
            ${threaded
              ? `static CELL: std::sync::OnceLock<${rc}<Maybe>> = std::sync::OnceLock::new(); CELL.get_or_init(|| ${rc}::new(Maybe::Nothing)).clone()`
              : `std::thread_local! { static CELL: ${rc}<Maybe> = ${rc}::new(Maybe::Nothing); } CELL.with(${rc}::clone)`}
        }
    }
    pub fn Data_Maybe_Nothing() -> ${rc}<Maybe> { Maybe::__purust_ctor_Nothing() }
}
use Purs_Data_Maybe::Data_Maybe_Nothing;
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
    pub struct Ord { pub compare: purust_core::Func2<crate::UnknownType, crate::UnknownType, Ordering> }
    fn dummy_cmp(_a: crate::UnknownType, _b: crate::UnknownType) -> Ordering { Ordering::EQ }
    pub fn Data_Ord_ordInt() -> ${rc}<Ord> { ${rc}::new(Ord { compare: purust_core::Func2::Static(dummy_cmp) }) }
    pub fn Data_Ord_ordString() -> ${rc}<Ord> { ${rc}::new(Ord { compare: purust_core::Func2::Static(dummy_cmp) }) }
}
#[allow(non_snake_case)]
mod Purs_Data_Map_Internal {
    use super::purust_core;
    use super::perceus_ptr;
    use super::Purs_Data_Maybe;
    use super::Purs_Data_Tuple;
    use super::Purs_Data_Ordering;
    use super::Purs_Data_Ord;
    pub type UnknownType = crate::UnknownType;
    pub use crate::{mk_int, mk_bool, mk_unit, mk_array, mk_string, mk_number};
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
${mapMod}
}

${body}

#[derive(Clone, PartialEq, Debug)]
enum PayloadAdt { Alpha(i64), Beta(String) }
#[derive(Clone, PartialEq, Debug)]
struct NewtypeWrap(f64);

fn assert_vals_order(m: &Purs_Data_Map_Internal::Map, expected_keys: &[String], expected_vals: &[i64], tag: &str) {
    let mut fwd_k = Vec::new();
    let mut fwd_v = Vec::new();
    Purs_Data_Map_Internal::__purust_map_fold_entries(m, (), |_, k, v| {
        fwd_k.push(match k { Value::Int(i) => i.to_string(), Value::String(s) => s.as_str().to_string(), Value::SharedString(s) => s.as_str().to_string(), _ => "pair".to_string() });
        fwd_v.push(v.unwrap_int());
    });
    let mut rev_k = Vec::new();
    let mut rev_v = Vec::new();
    Purs_Data_Map_Internal::__purust_map_foldr_entries(m, (), |k, v, _| {
        rev_k.push(match k { Value::Int(i) => i.to_string(), Value::String(s) => s.as_str().to_string(), Value::SharedString(s) => s.as_str().to_string(), _ => "pair".to_string() });
        rev_v.push(v.unwrap_int());
    });
    assert_eq!(fwd_v, expected_vals, "{tag}: foldl order mismatch");
    let mut exp_rev_v = expected_vals.to_vec();
    exp_rev_v.reverse();
    assert_eq!(rev_v, exp_rev_v, "{tag}: foldr order mismatch");
    if !expected_keys.is_empty() {
        assert_eq!(fwd_k, expected_keys, "{tag}: foldl keys mismatch");
        let mut exp_rev_k = expected_keys.to_vec();
        exp_rev_k.reverse();
        assert_eq!(rev_k, exp_rev_k, "{tag}: foldr keys mismatch");
    }
}

fn main() {
    // 1. ADT field borrow & immortal Maybe::Nothing pointer identity
    let arr = mk_array(vec![mk_int(10), mk_number(-0.0), mk_string("café".into()), mk_bool(true)]);
    let bx = ${rc}::new(BoxArr::BoxArr(0, arr.clone()));
    match MapTraversalGen_adtIdx(bx.clone(), 0).as_ref() {
        Purs_Data_Maybe::Maybe::Just(v) => assert_eq!(v.unwrap_int(), 10),
        _ => panic!("expected Just(10)"),
    }
    let m_neg0 = MapTraversalGen_adtIdx(bx.clone(), 1);
    match m_neg0.as_ref() {
        Purs_Data_Maybe::Maybe::Just(v) => {
            let f = v.unwrap_number();
            assert_eq!(f, 0.0);
            assert!((1.0 / f).is_infinite() && (1.0 / f).is_sign_negative(), "must preserve -0.0");
        }
        _ => panic!("expected Just(-0.0)"),
    }
    let miss1 = MapTraversalGen_adtIdx(bx.clone(), 99);
    let miss2 = MapTraversalGen_adtIdx(bx.clone(), -1);
    assert!(${rc}::ptr_eq(&miss1, &miss2), "ADT index misses must share immortal Nothing");

    // 2. Closed-record field borrow & immortal Maybe::Nothing
    let rec = (purust_core::Record_items_tag { items: Some(arr.clone()), tag: Some(mk_int(7)) }).into_value();
    match MapTraversalGen_recIdx(rec.clone(), 2).as_ref() {
        Purs_Data_Maybe::Maybe::Just(v) => assert_eq!(v.unwrap_string_ref(), "café"),
        _ => panic!("expected Just(café)"),
    }
    let rmiss = MapTraversalGen_recIdx(rec.clone(), 42);
    assert!(${rc}::ptr_eq(&rmiss, &miss1), "record index miss must share immortal Nothing");

    // 3. Build all 8 Map representations and verify foldl, foldr, any, anyWithKey, filter, map_values, values/keys array fusion
    let leaf = ${rc}::new(Purs_Data_Map_Internal::Map::Leaf);
    assert_vals_order(&leaf, &[], &[], "Leaf");
    assert!(!Purs_Data_Map_Internal::__purust_map_any_by(&|_| true, &leaf));

    // IntWin (dense small ints)
    let mut m_win = leaf.clone();
    for (k, v) in [(5, 50), (1, 10), (3, 30), (2, 20), (4, 40)] {
        m_win = Purs_Data_Map_Internal::__purust_map_insert_int(k, mk_int(v), m_win);
    }
    assert!(matches!(m_win.as_ref(), Purs_Data_Map_Internal::Map::IntWin(_)));
    assert_vals_order(&m_win, &["1","2","3","4","5"].map(String::from), &[10,20,30,40,50], "IntWin");

    // IntTree (wide ints forcing B-tree upgrade)
    let mut m_tree = leaf.clone();
    for (k, v) in [(0, 1), (5000, 2), (10000, 3), (-5000, 0), (20000, 4)] {
        m_tree = Purs_Data_Map_Internal::__purust_map_insert_int(k, mk_int(v), m_tree);
    }
    assert!(matches!(m_tree.as_ref(), Purs_Data_Map_Internal::Map::IntTree(_)));
    assert_vals_order(&m_tree, &["-5000","0","5000","10000","20000"].map(String::from), &[0,1,2,3,4], "IntTree");

    // PairTree (FlatInt, FlatVal, and Tree)
    let mut m_pair_int = leaf.clone();
    for (p, v) in [((2, 1), 21), ((1, 2), 12), ((1, 1), 11)] {
        m_pair_int = Purs_Data_Map_Internal::__purust_map_insert_pair(p, mk_int(v), m_pair_int);
    }
    assert!(matches!(m_pair_int.as_ref(), Purs_Data_Map_Internal::Map::PairTree(_)));
    assert_vals_order(&m_pair_int, &[], &[11, 12, 21], "PairTree-FlatInt");

    let mut m_pair_val = leaf.clone();
    for (p, s) in [((2, 1), "b"), ((1, 1), "a"), ((3, 0), "c")] {
        m_pair_val = Purs_Data_Map_Internal::__purust_map_insert_pair(p, mk_string(s.into()), m_pair_val);
    }
    let mut p_fwd = Vec::new();
    Purs_Data_Map_Internal::__purust_map_fold_entries(&m_pair_val, (), |_, _, v| p_fwd.push(v.unwrap_string_ref().to_string()));
    let mut p_rev = Vec::new();
    Purs_Data_Map_Internal::__purust_map_foldr_entries(&m_pair_val, (), |_, v, _| p_rev.push(v.unwrap_string_ref().to_string()));
    assert_eq!(p_fwd, vec!["a", "b", "c"]);
    assert_eq!(p_rev, vec!["c", "b", "a"]);

    // FlatStr, FlatStr7, FlatStr7Int
    let flat_str = ${rc}::new(Purs_Data_Map_Internal::Map::FlatStr(vec![
        (mk_string("alpha_long_key".into()), mk_int(1)),
        (mk_string("beta_long_key".into()), mk_int(2)),
        (mk_string("gamma_long_key".into()), mk_int(3)),
    ]));
    assert_vals_order(&flat_str, &["alpha_long_key","beta_long_key","gamma_long_key"].map(String::from), &[1,2,3], "FlatStr");

    let mut m_str7int = leaf.clone();
    for (k, v) in [("cc", 3), ("aa", 1), ("bb", 2)] {
        m_str7int = Purs_Data_Map_Internal::__purust_map_insert_str(k, mk_int(v), m_str7int);
    }
    assert_vals_order(&m_str7int, &["aa","bb","cc"].map(String::from), &[1,2,3], "FlatStr7Int/Str");

    // MapLookup miss shares immortal Nothing
    let lmiss = MapTraversalGen_mapLookup(purust_core::PursString::from_str_slice("missing"), m_str7int.clone());
    assert!(${rc}::ptr_eq(&lmiss, &miss1), "Map.lookup miss must share immortal Nothing");

    // Array.fromFoldable (Map.values / Map.keys) fused calls
    let vals_arr = MapTraversalGen_mapValsArr(m_str7int.clone());
    let got_vals: Vec<i64> = vals_arr.array_iter().map(|v| v.unwrap_int()).collect();
    assert_eq!(got_vals, vec![1, 2, 3]);
    let keys_arr = MapTraversalGen_mapKeysArr(m_str7int.clone());
    let got_keys: Vec<String> = keys_arr.array_iter().map(|v| v.unwrap_string_ref().to_string()).collect();
    assert_eq!(got_keys, vec!["aa", "bb", "cc"]);

    // 4. Short-circuiting any / anyWithKey
    let mut visits = std::cell::Cell::new(0usize);
    let found = Purs_Data_Map_Internal::__purust_map_any_by(&|v| {
        visits.set(visits.get() + 1);
        v.unwrap_int() == 20
    }, &m_win);
    assert!(found);
    assert_eq!(visits.get(), 2, "any_by on IntWin must short-circuit after 2nd element");

    visits.set(0);
    let found_wk = Purs_Data_Map_Internal::__purust_map_any_with_key_by(&|k, v| {
        visits.set(visits.get() + 1);
        k.unwrap_string_ref() == "bb" && v.unwrap_int() == 2
    }, &m_str7int);
    assert!(found_wk);
    assert_eq!(visits.get(), 2, "any_with_key_by must short-circuit");

    // 5. filter_with_key_owned_by without AVL conversion on FlatStr & IntWin
    let filtered = Purs_Data_Map_Internal::__purust_map_filter_with_key_owned_by(&|k, _| k.unwrap_int() % 2 == 1, m_win.clone());
    assert_vals_order(&filtered, &["1","3","5"].map(String::from), &[10, 30, 50], "filtered IntWin");
    assert_vals_order(&m_win, &["1","2","3","4","5"].map(String::from), &[10,20,30,40,50], "original IntWin preserved");

    // 6. CoW map_values on shared maps with mixed types (IEEE-754 Numbers, Booleans, Records, ADTs, Newtypes)
    let m_shared = m_win.clone();
    let m_mapped = Purs_Data_Map_Internal::__purust_map_map_values(m_shared.clone(), |v| mk_int(v.unwrap_int() * 2));
    assert_vals_order(&m_mapped, &["1","2","3","4","5"].map(String::from), &[20,40,60,80,100], "mapped IntWin");
    assert_vals_order(&m_shared, &["1","2","3","4","5"].map(String::from), &[10,20,30,40,50], "CoW original preserved");

    // Non-associative IEEE-754 foldl vs foldr + NaN, -0.0, +/-Inf
    let mut m_num = leaf.clone();
    m_num = Purs_Data_Map_Internal::__purust_map_insert_int(1, mk_number(1e16), m_num);
    m_num = Purs_Data_Map_Internal::__purust_map_insert_int(2, mk_number(-1e16), m_num);
    m_num = Purs_Data_Map_Internal::__purust_map_insert_int(3, mk_number(1.0), m_num);
    let fl = Purs_Data_Map_Internal::__purust_map_fold_entries(&m_num, 0.0_f64, |acc, _, v| acc + v.unwrap_number());
    let fr = Purs_Data_Map_Internal::__purust_map_foldr_entries(&m_num, 0.0_f64, |_, v, acc| v.unwrap_number() + acc);
    assert_eq!(fl, 1.0, "foldl ((0 + 1e16) + -1e16) + 1.0 == 1.0");
    assert_eq!(fr, 0.0, "foldr 1e16 + (-1e16 + (1.0 + 0.0)) == 0.0 (non-associativity preserved)");

    let mut m_edge = leaf.clone();
    m_edge = Purs_Data_Map_Internal::__purust_map_insert_int(1, mk_number(f64::NAN), m_edge);
    m_edge = Purs_Data_Map_Internal::__purust_map_insert_int(2, mk_number(-0.0), m_edge);
    m_edge = Purs_Data_Map_Internal::__purust_map_insert_int(3, mk_number(f64::INFINITY), m_edge);
    m_edge = Purs_Data_Map_Internal::__purust_map_insert_int(4, mk_number(f64::NEG_INFINITY), m_edge);
    let edge_vals: Vec<f64> = Purs_Data_Map_Internal::__purust_map_values_to_array(&m_edge).array_iter().map(|v| v.unwrap_number()).collect();
    assert!(edge_vals[0].is_nan());
    assert!((1.0 / edge_vals[1]).is_infinite() && (1.0 / edge_vals[1]).is_sign_negative());
    assert!(edge_vals[2].is_infinite() && edge_vals[2].is_sign_positive());
    assert!(edge_vals[3].is_infinite() && edge_vals[3].is_sign_negative());

    // Record, Boolean, ADT, Newtype payloads in FlatStr map
    let mut m_mix = leaf.clone();
    m_mix = Purs_Data_Map_Internal::__purust_map_insert_str("a_bool", mk_bool(true), m_mix);
    m_mix = Purs_Data_Map_Internal::__purust_map_insert_str("b_rec", rec.clone(), m_mix);
    m_mix = Purs_Data_Map_Internal::__purust_map_insert_str("c_adt", Value::box_shared(${rc}::new(PayloadAdt::Beta("ok".into()))), m_mix);
    m_mix = Purs_Data_Map_Internal::__purust_map_insert_str("d_nt", Value::box_shared(${rc}::new(NewtypeWrap(3.5))), m_mix);
    let mix_keys: Vec<String> = Purs_Data_Map_Internal::__purust_map_keys_to_array(&m_mix).array_iter().map(|v| v.unwrap_string_ref().to_string()).collect();
    assert_eq!(mix_keys, vec!["a_bool", "b_rec", "c_adt", "d_nt"]);
    assert!(Purs_Data_Map_Internal::__purust_map_any_with_key_by(&|k, v| k.unwrap_string_ref() == "a_bool" && v.unwrap_bool(), &m_mix));

    // 7. Data.Map.keys -> __purust_map_keys_to_set across all representations (shared + unique, mixed payloads)
    let kset_mix = Purs_Data_Map_Internal::__purust_map_keys_to_set(m_mix.clone());
    let kset_mix_keys: Vec<String> = Purs_Data_Map_Internal::__purust_map_keys_to_array(&kset_mix).array_iter().map(|v| v.unwrap_string_ref().to_string()).collect();
    assert_eq!(kset_mix_keys, vec!["a_bool", "b_rec", "c_adt", "d_nt"]);
    assert!(Purs_Data_Map_Internal::__purust_map_any_with_key_by(&|k, v| k.unwrap_string_ref() == "a_bool" && v.unwrap_bool(), &m_mix), "shared FlatStr values preserved after keys_to_set");
    let kset_f7i = Purs_Data_Map_Internal::__purust_map_keys_to_set(m_str7int.clone());
    let kset_f7i_keys: Vec<String> = Purs_Data_Map_Internal::__purust_map_keys_to_array(&kset_f7i).array_iter().map(|v| v.unwrap_string_ref().to_string()).collect();
    assert_eq!(kset_f7i_keys, vec!["aa", "bb", "cc"]);
    let kset_win = Purs_Data_Map_Internal::__purust_map_keys_to_set(m_win.clone());
    assert_eq!(Purs_Data_Map_Internal::__purust_map_sz(&kset_win), 5);
    let kset_tree = Purs_Data_Map_Internal::__purust_map_keys_to_set(m_tree.clone());
    assert_eq!(Purs_Data_Map_Internal::__purust_map_sz(&kset_tree), 5);
    let kset_flat = Purs_Data_Map_Internal::__purust_map_keys_to_set(flat_str.clone());
    let kset_flat_keys: Vec<String> = Purs_Data_Map_Internal::__purust_map_keys_to_array(&kset_flat).array_iter().map(|v| v.unwrap_string_ref().to_string()).collect();
    assert_eq!(kset_flat_keys, vec!["alpha_long_key", "beta_long_key", "gamma_long_key"]);
    let kset_leaf = Purs_Data_Map_Internal::__purust_map_keys_to_set(leaf.clone());
    assert_eq!(Purs_Data_Map_Internal::__purust_map_sz(&kset_leaf), 0);

    // 8. Borrowed ADT field receiver + same ADT read in index expression (must compile & run without E0505)
    let box_last = ${rc}::new(BoxArr::BoxArr(1, mk_array(vec![mk_int(11), mk_int(22), mk_int(33)])));
    match MapTraversalGen_adtLastElem(box_last).as_ref() {
        Purs_Data_Maybe::Maybe::Just(v) => assert_eq!(v.unwrap_int(), 33),
        _ => panic!("expected Just(33)"),
    }
    assert!(matches!(MapTraversalGen_adtLastElem(${rc}::new(BoxArr::EmptyArr)).as_ref(), Purs_Data_Maybe::Maybe::Nothing));

    println!("MAP_TRAVERSAL_MAYBE_OK");
}
`;

  const dir = mkdtempSync(join(tmpdir(), `purust-map-trav-${threaded ? 'arc' : 'rc'}-`));
  try {
    const rsPath = join(dir, 'main.rs');
    const binPath = join(dir, 'main');
    writeFileSync(rsPath, src);
    const flags = ['-O', '--edition=2021', rsPath, '-o', binPath];
    if (threaded) flags.push('--cfg', 'feature="threaded"');
    const build = spawnSync('rustc', flags, { encoding: 'utf8' });
    assert.strictEqual(build.status, 0, `rustc (${threaded ? 'Arc' : 'Rc'}) failed:\n${build.stderr}`);
    const run = spawnSync(binPath, [], { encoding: 'utf8' });
    assert.strictEqual(run.status, 0, `run (${threaded ? 'Arc' : 'Rc'}) failed:\n${run.stderr}`);
    assert.strictEqual(run.stdout.trim(), 'MAP_TRAVERSAL_MAYBE_OK');
  } finally {
    rmSync(dir, { recursive: true, force: true });
  }
}

test('immortal Maybe::Nothing, ADT/record borrow, and native Map traversals execute cleanly in Rc mode', () => {
  buildAndRun(false);
});

test('immortal Maybe::Nothing, ADT/record borrow, and native Map traversals execute cleanly in Arc (--threaded) mode', () => {
  buildAndRun(true);
});
