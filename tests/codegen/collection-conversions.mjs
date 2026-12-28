// Generalized multi-type regression tests (Rc + Arc/--threaded) for:
// - Data.Array.fromFoldable on List (plain, List.reverse, fused map/filter)
// - Non-lambda Data.Foldable.foldl on List
// - Data.Set.toUnfoldable -> Array & Data.Array.fromFoldable on Set/Map
// - Data.Set.fromFoldable / Data.Map.Internal.fromFoldable from List (with map fusion)
// - Non-lambda foldl on Map/Set and foldlWithIndex on Map
// Tested across Int, Number (NaN, -0.0, +Inf, -Inf), String, Boolean, Record, ADT, and newtype.
import assert from 'node:assert/strict';
import test from 'node:test';
import { mkdtempSync, writeFileSync, rmSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { spawnSync } from 'node:child_process';
import { fileURLToPath } from 'node:url';
import { codegenModuleWithOptions, codegenPrelude } from '../../output/Purust.CodeGen/index.js';
import { emitMapRuntimeHelpers } from '../../output/Purust.MapIntrinsics/index.js';
import { empty as emptyMap, fromFoldable as mapFromFoldable } from '../../output/Data.Map/index.js';
import { empty as emptySet, fromFoldable as setFromFoldable } from '../../output/Data.Set/index.js';
import { foldableArray } from '../../output/Data.Foldable/index.js';
import { ordString } from '../../output/Data.Ord/index.js';
import { Just, Nothing } from '../../output/Data.Maybe/index.js';
import { Tuple } from '../../output/Data.Tuple/index.js';
import {
  ADT, Any, Array as ArrTy, Boolean as Bool, Func, Int, LitBoolean, LitInt,
  LitString, Number as Num, Qualified, Record, Row, String as Str,
} from '../../output/PureScript.Backend.Optimizer.CoreFn/index.js';
import {
  Abs, Accessor, App, GetProp, Lit, Local, Op2, OpAdd, OpGt, OpIntNum, OpIntOrd,
  OpStringAppend, PrimOp, Typed, Var,
} from '../../output/PureScript.Backend.Optimizer.Syntax/index.js';
import { threadedPrelude, threadedRust } from '../../src/Purust/Threading.js';

const M = 'CollectionConversions';
const iTy = Int.value;
const nTy = Num.value;
const sTy = Str.value;
const bTy = Bool.value;
const anyTy = Any.value;
const listTy = new ADT('List', ['Data', 'List', 'Types', 'List'], []);
const mapTy = new ADT('Map', ['Data', 'Map', 'Internal', 'Map'], []);
const tupleTy = new ADT('Tuple', ['Data', 'Tuple', 'Tuple'], []);
const maybeTy = new ADT('Maybe', ['Data', 'Maybe', 'Maybe'], []);
const itemTy = new ADT('Item', [M, 'Item'], []);
const recTy = new Record(new Row([
  new Tuple('flag', bTy),
  new Tuple('name', sTy),
  new Tuple('score', nTy),
], Nothing.value));

const q = (mod, name) => new Qualified(mod === null ? Nothing.value : new Just(mod), name);
const v = (mod, name) => new Var(q(mod, name));
const typed = (t, e) => new Typed(t, e);
const p = (name, lvl) => new Tuple(new Just(name), lvl);
const loc = (t, name, lvl) => typed(t, new Local(new Just(name), lvl));
const litI = n => typed(iTy, new Lit(new LitInt(n)));
const litS = s => typed(sTy, new Lit(new LitString(s)));
const addI = (a, b) => typed(iTy, new PrimOp(new Op2(new OpIntNum(OpAdd.value), a, b)));
const gtI = (a, b) => typed(bTy, new PrimOp(new Op2(new OpIntOrd(OpGt.value), a, b)));
const catS = (a, b) => typed(sTy, new PrimOp(new Op2(OpStringAppend.value, a, b)));

const varArrFromFoldable = v('Data.Array', 'fromFoldable');
const varListRev = v('Data.List', 'reverse');
const varListMap = v('Data.List.Types', 'listMap');
const varListFilter = v('Data.List', 'filter');
const varFoldableList = v('Data.List.Types', 'foldableList');
const varFoldableSet = v('Data.Set', 'foldableSet');
const varFoldableMap = v('Data.Map.Internal', 'foldableMap');
const varFoldableWithIdxMap = v('Data.Map.Internal', 'foldableWithIndexMap');
const varUnfoldableArray = v('Data.Unfoldable', 'unfoldableArray');
const varSetFromFoldable = v('Data.Set', 'fromFoldable');
const varSetToUnfoldable = v('Data.Set', 'toUnfoldable');
const varMapFromFoldable = v('Data.Map.Internal', 'fromFoldable');
const varFoldl = v('Data.Foldable', 'foldl');
const varFoldlWithIdx = v('Data.FoldableWithIndex', 'foldlWithIndex');
const varOrdStr = v('Data.Ord', 'ordString');
const varOrdInt = v('Data.Ord', 'ordInt');

// 1. Array.fromFoldable on List (plain, reversed, fused filter+map, reversed+map)
const listToArrPlain = typed(
  new Func([listTy], anyTy),
  new Abs([p('xs', 0)], typed(anyTy, new App(varArrFromFoldable, [varFoldableList, loc(listTy, 'xs', 0)]))),
);
const listRevToArr = typed(
  new Func([listTy], anyTy),
  new Abs([p('xs', 1)], typed(anyTy, new App(varArrFromFoldable, [
    varFoldableList,
    typed(listTy, new App(varListRev, [loc(listTy, 'xs', 1)])),
  ]))),
);
const listFilterMapToArr = typed(
  new Func([listTy], anyTy),
  new Abs([p('xs', 2)], typed(anyTy, new App(varArrFromFoldable, [
    varFoldableList,
    typed(listTy, new App(varListMap, [
      typed(new Func([iTy], iTy), new Abs([p('x', 3)], addI(loc(iTy, 'x', 3), litI(10)))),
      typed(listTy, new App(varListFilter, [
        typed(new Func([iTy], bTy), new Abs([p('y', 4)], gtI(loc(iTy, 'y', 4), litI(0)))),
        loc(listTy, 'xs', 2),
      ])),
    ])),
  ]))),
);
const listRevMapToArr = typed(
  new Func([listTy], anyTy),
  new Abs([p('xs', 5)], typed(anyTy, new App(varArrFromFoldable, [
    varFoldableList,
    typed(listTy, new App(varListRev, [
      typed(listTy, new App(varListMap, [
        typed(new Func([recTy], sTy), new Abs([p('r', 6)],
          typed(sTy, new Accessor(loc(recTy, 'r', 6), new GetProp('name'))))),
        loc(listTy, 'xs', 5),
      ])),
    ])),
  ]))),
);

// 2. Non-lambda foldl on List
const listFoldVar = typed(
  new Func([new Func([iTy, iTy], iTy), iTy, listTy], iTy),
  new Abs([p('step', 10), p('z', 11), p('xs', 12)],
    typed(iTy, new App(varFoldl, [varFoldableList, loc(new Func([iTy, iTy], iTy), 'step', 10), loc(iTy, 'z', 11), loc(listTy, 'xs', 12)]))),
);

// 3. Set.fromFoldable from List (fused with listMap on Record.name) and Set.toUnfoldable -> Array
const setFromListMapped = typed(
  new Func([listTy], mapTy),
  new Abs([p('xs', 20)], typed(mapTy, new App(varSetFromFoldable, [
    varFoldableList,
    varOrdStr,
    typed(listTy, new App(varListMap, [
      typed(new Func([recTy], sTy), new Abs([p('r', 21)],
        typed(sTy, new Accessor(loc(recTy, 'r', 21), new GetProp('name'))))),
      loc(listTy, 'xs', 20),
    ])),
  ]))),
);
const setToArr = typed(
  new Func([mapTy], anyTy),
  new Abs([p('s', 22)], typed(anyTy, new App(varSetToUnfoldable, [varUnfoldableArray, loc(mapTy, 's', 22)]))),
);
const arrFromSet = typed(
  new Func([mapTy], anyTy),
  new Abs([p('s', 23)], typed(anyTy, new App(varArrFromFoldable, [varFoldableSet, loc(mapTy, 's', 23)]))),
);
const arrFromMapVals = typed(
  new Func([mapTy], anyTy),
  new Abs([p('m', 24)], typed(anyTy, new App(varArrFromFoldable, [varFoldableMap, loc(mapTy, 'm', 24)]))),
);

// 4. Map.fromFoldable from List (String keys & Int keys)
const mapFromListStr = typed(
  new Func([listTy], mapTy),
  new Abs([p('xs', 30)], typed(mapTy, new App(varMapFromFoldable, [varOrdStr, varFoldableList, loc(listTy, 'xs', 30)]))),
);
const mapFromListInt = typed(
  new Func([listTy], mapTy),
  new Abs([p('xs', 31)], typed(mapTy, new App(varMapFromFoldable, [varOrdInt, varFoldableList, loc(listTy, 'xs', 31)]))),
);

// 5. Non-lambda foldl on Set & Map, and non-lambda foldlWithIndex on Map
const setFoldVar = typed(
  new Func([new Func([sTy, sTy], sTy), sTy, mapTy], sTy),
  new Abs([p('f', 40), p('z', 41), p('s', 42)],
    typed(sTy, new App(varFoldl, [varFoldableSet, loc(new Func([sTy, sTy], sTy), 'f', 40), loc(sTy, 'z', 41), loc(mapTy, 's', 42)]))),
);
const mapFoldVar = typed(
  new Func([new Func([iTy, iTy], iTy), iTy, mapTy], iTy),
  new Abs([p('f', 43), p('z', 44), p('m', 45)],
    typed(iTy, new App(varFoldl, [varFoldableMap, loc(new Func([iTy, iTy], iTy), 'f', 43), loc(iTy, 'z', 44), loc(mapTy, 'm', 45)]))),
);
const mapFoldIdxVar = typed(
  new Func([new Func([sTy, sTy, iTy], sTy), sTy, mapTy], sTy),
  new Abs([p('f', 46), p('z', 47), p('m', 48)],
    typed(sTy, new App(varFoldlWithIdx, [varFoldableWithIdxMap, loc(new Func([sTy, sTy, iTy], sTy), 'f', 46), loc(sTy, 'z', 47), loc(mapTy, 'm', 48)]))),
);

const arities = mapFromFoldable(ordString)(foldableArray)([
  new Tuple('Data_List_Types_Cons', new Func([anyTy, listTy], listTy)),
  new Tuple('Data_List_Types_Nil', listTy),
  new Tuple('Data_Map_Internal_Node', new Func([iTy, iTy, anyTy, anyTy, mapTy, mapTy], mapTy)),
  new Tuple('Data_Map_Internal_Leaf', mapTy),
  new Tuple('Data_Tuple_Tuple', new Func([anyTy, anyTy], tupleTy)),
  new Tuple('Data_Maybe_Just', new Func([anyTy], maybeTy)),
  new Tuple('Data_Maybe_Nothing', maybeTy),
  new Tuple('Data_Ord_ordInt', anyTy),
  new Tuple('Data_Ord_ordString', anyTy),
  new Tuple(`${M}_Boxed`, new Func([iTy], itemTy)),
  new Tuple(`${M}_Tagged`, new Func([sTy], itemTy)),
  new Tuple(`${M}_listToArrPlain`, new Func([listTy], anyTy)),
  new Tuple(`${M}_listRevToArr`, new Func([listTy], anyTy)),
  new Tuple(`${M}_listFilterMapToArr`, new Func([listTy], anyTy)),
  new Tuple(`${M}_listRevMapToArr`, new Func([listTy], anyTy)),
  new Tuple(`${M}_listFoldVar`, new Func([new Func([iTy, iTy], iTy), iTy, listTy], iTy)),
  new Tuple(`${M}_setFromListMapped`, new Func([listTy], mapTy)),
  new Tuple(`${M}_setToArr`, new Func([mapTy], anyTy)),
  new Tuple(`${M}_arrFromSet`, new Func([mapTy], anyTy)),
  new Tuple(`${M}_arrFromMapVals`, new Func([mapTy], anyTy)),
  new Tuple(`${M}_mapFromListStr`, new Func([listTy], mapTy)),
  new Tuple(`${M}_mapFromListInt`, new Func([listTy], mapTy)),
  new Tuple(`${M}_setFoldVar`, new Func([new Func([sTy, sTy], sTy), sTy, mapTy], sTy)),
  new Tuple(`${M}_mapFoldVar`, new Func([new Func([iTy, iTy], iTy), iTy, mapTy], iTy)),
  new Tuple(`${M}_mapFoldIdxVar`, new Func([new Func([sTy, sTy, iTy], sTy), sTy, mapTy], sTy)),
]);

const shapes = setFromFoldable(foldableArray)(ordString)(['flag,name,score']);
const dataDecls = [
  {
    name: 'Item',
    typeVars: [],
    constructors: [
      { name: 'Boxed', fields: [iTy] },
      { name: 'Tagged', fields: [sTy] },
    ],
  },
];
const bindings = [
  { recursive: false, bindings: [new Tuple('listToArrPlain', listToArrPlain)] },
  { recursive: false, bindings: [new Tuple('listRevToArr', listRevToArr)] },
  { recursive: false, bindings: [new Tuple('listFilterMapToArr', listFilterMapToArr)] },
  { recursive: false, bindings: [new Tuple('listRevMapToArr', listRevMapToArr)] },
  { recursive: false, bindings: [new Tuple('listFoldVar', listFoldVar)] },
  { recursive: false, bindings: [new Tuple('setFromListMapped', setFromListMapped)] },
  { recursive: false, bindings: [new Tuple('setToArr', setToArr)] },
  { recursive: false, bindings: [new Tuple('arrFromSet', arrFromSet)] },
  { recursive: false, bindings: [new Tuple('arrFromMapVals', arrFromMapVals)] },
  { recursive: false, bindings: [new Tuple('mapFromListStr', mapFromListStr)] },
  { recursive: false, bindings: [new Tuple('mapFromListInt', mapFromListInt)] },
  { recursive: false, bindings: [new Tuple('setFoldVar', setFoldVar)] },
  { recursive: false, bindings: [new Tuple('mapFoldVar', mapFoldVar)] },
  { recursive: false, bindings: [new Tuple('mapFoldIdxVar', mapFoldIdxVar)] },
];

const coreMod = {
  name: M,
  decls: [],
  dataDecls,
  classDecls: [],
  imports: [],
  exports: [],
  reExports: emptyMap,
  foreign: [],
  comments: [],
  path: `${M}.purs`,
  span: { start: { line: 1, column: 1 }, end: { line: 1, column: 1 } },
};

const generated = codegenModuleWithOptions({
  threaded: false,
  moduleValues: emptySet,
  moduleExports: setFromFoldable(foldableArray)(ordString)([
    'listToArrPlain', 'listRevToArr', 'listFilterMapToArr', 'listRevMapToArr',
    'listFoldVar', 'setFromListMapped', 'setToArr', 'arrFromSet', 'arrFromMapVals',
    'mapFromListStr', 'mapFromListInt', 'setFoldVar', 'mapFoldVar', 'mapFoldIdxVar',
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
  bindings,
});

test('codegen lowers collection conversions directly without foldableList/as_avl_cow overhead', () => {
  assert.ok(!generated.includes('Data_Array_fromFoldable('), 'should not call polymorphic Data_Array_fromFoldable');
  assert.ok(!generated.includes('Data_Set_toUnfoldable('), 'should not call polymorphic Data_Set_toUnfoldable');
  assert.ok(!generated.includes('Data_Set_fromFoldable('), 'should not call polymorphic Data_Set_fromFoldable');
  assert.ok(!generated.includes('Data_Map_Internal_fromFoldable('), 'should not call polymorphic Data_Map_Internal_fromFoldable');
  assert.ok(!generated.includes('Data_List_Types_foldableList('), 'should not dispatch through foldableList');
  assert.ok(!generated.includes('Data_List_reverse('), 'should fuse List.reverse into Vec::reverse');
  assert.ok(!generated.includes('Data_List_Types_listMap('), 'should fuse listMap into loops');
  assert.ok(!generated.includes('Data_List_filter('), 'should fuse List.filter into loops');
  assert.ok(generated.includes('__lf_out.reverse()'), 'expected in-place Vec::reverse');
  assert.ok(generated.includes('__purust_map_keys_to_array'), 'expected direct __purust_map_keys_to_array');
  assert.ok(generated.includes('__purust_map_values_to_array'), 'expected direct __purust_map_values_to_array');
  assert.ok(generated.includes('__purust_set_from_array_str'), 'expected direct __purust_set_from_array_str');
  assert.ok(generated.includes('__purust_map_from_array_str'), 'expected direct __purust_map_from_array_str');
  assert.ok(generated.includes('__purust_map_from_array_int'), 'expected direct __purust_map_from_array_int');
  assert.ok(generated.includes('__purust_map_fold_entries'), 'expected direct __purust_map_fold_entries');
});

function buildAndRun(threaded) {
  const runtime = fileURLToPath(new URL('../../runtime/perceus_ptr/src/lib.rs', import.meta.url));
  const rawPrelude = codegenPrelude(shapes);
  const prelude = threaded ? threadedPrelude(rawPrelude) : rawPrelude;
  const modSrc = threaded ? threadedRust(generated) : generated;
  const rc = threaded ? 'std::sync::Arc' : 'std::rc::Rc';
  const mapMod = threaded ? threadedRust(emitMapRuntimeHelpers) : emitMapRuntimeHelpers;

  const src = `#![allow(unused, non_snake_case, non_camel_case_types, unreachable_code, unreachable_patterns, clippy::all)]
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
    fn dummy_cmp(_a: crate::UnknownType, _b: crate::UnknownType) -> Ordering { Ordering::EQ }
    pub fn Data_Ord_ordInt() -> ${rc}<Ord> { ${rc}::new(Ord { compare: purust_core::Func2::Static(dummy_cmp) }) }
    pub fn Data_Ord_ordString() -> ${rc}<Ord> { ${rc}::new(Ord { compare: purust_core::Func2::Static(dummy_cmp) }) }
}
#[allow(non_snake_case)]
pub mod Purs_Data_Maybe {
    #[derive(Clone)]
    pub enum Maybe { Nothing, Just(purust_core::Value) }
    impl Maybe { pub fn __purust_ctor_Nothing() -> ${rc}<Self> { ${rc}::new(Self::Nothing) } }
    impl purust_core::PurustFreeze for Maybe {}
    purust_core::purust_impl_adt!(Maybe);
}
#[allow(non_snake_case)]
pub mod Purs_Data_Tuple {
    #[derive(Clone)]
    pub enum Tuple { Tuple(purust_core::Value, purust_core::Value) }
    impl purust_core::PurustFreeze for Tuple {}
    purust_core::purust_impl_adt!(Tuple);
}
#[allow(non_snake_case)]
pub mod Purs_Data_List_Types {
    #[derive(Clone)]
    pub enum List { Nil, Cons(purust_core::Value, ${rc}<List>) }
    impl purust_core::PurustFreeze for List {}
    purust_core::purust_impl_adt!(List);
    pub fn Data_List_Types_Nil() -> ${rc}<List> { ${rc}::new(List::Nil) }
}
#[allow(non_snake_case)]
pub mod Purs_Data_Map_Internal {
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
    purust_core::purust_impl_adt!(Map);
}
pub use Purs_Data_List_Types::*;
pub use Purs_Data_Map_Internal::*;
pub use Purs_Data_Tuple::*;
${modSrc}

fn mk_list(items: Vec<purust_core::Value>) -> ${rc}<Purs_Data_List_Types::List> {
    let mut cur = ${rc}::new(Purs_Data_List_Types::List::Nil);
    for v in items.into_iter().rev() {
        cur = ${rc}::new(Purs_Data_List_Types::List::Cons(v, cur));
    }
    cur
}
fn mk_rec(flag: bool, name: &str, score: f64) -> purust_core::Value {
    purust_core::Record_flag_name_score::into_value(purust_core::Record_flag_name_score {
        flag: Some(crate::mk_bool(flag)),
        name: Some(purust_core::Value::SharedString(purust_core::PursString::from_str_slice(name))),
        score: Some(crate::mk_number(score)),
    })
}
fn mk_pair(k: purust_core::Value, v: purust_core::Value) -> purust_core::Value {
    purust_core::Value::box_shared(${rc}::new(Purs_Data_Tuple::Tuple::Tuple(k, v)))
}

fn main() {
    // 1. List -> Array across Int, Number (NaN/-0.0/+-Inf), String, Boolean, Record, ADT, newtype (erased Int/String)
    let empty_arr = ${M}_listToArrPlain(mk_list(vec![]));
    assert_eq!(empty_arr.array_len(), 0);

    let nums = mk_list(vec![
        crate::mk_number(f64::NAN),
        crate::mk_number(-0.0),
        crate::mk_number(f64::INFINITY),
        crate::mk_number(f64::NEG_INFINITY),
        crate::mk_number(3.5),
    ]);
    let num_arr = ${M}_listToArrPlain(nums.clone());
    assert_eq!(num_arr.array_len(), 5);
    assert!(num_arr.array_get(0).unwrap_number().is_nan());
    let nz = num_arr.array_get(1).unwrap_number();
    assert!(nz == 0.0 && nz.is_sign_negative());
    assert!(num_arr.array_get(2).unwrap_number().is_infinite() && num_arr.array_get(2).unwrap_number().is_sign_positive());
    assert!(num_arr.array_get(3).unwrap_number().is_infinite() && num_arr.array_get(3).unwrap_number().is_sign_negative());
    assert_eq!(num_arr.array_get(4).unwrap_number(), 3.5);

    let num_rev = ${M}_listRevToArr(nums);
    assert_eq!(num_rev.array_get(0).unwrap_number(), 3.5);
    assert!(num_rev.array_get(3).unwrap_number().is_sign_negative());
    assert!(num_rev.array_get(4).unwrap_number().is_nan());

    let adts = mk_list(vec![
        purust_core::Value::box_shared(${rc}::new(crate::Item::Boxed(7))),
        purust_core::Value::box_shared(${rc}::new(crate::Item::Tagged(purust_core::PursString::from_str_slice("hi")))),
    ]);
    let adt_rev = ${M}_listRevToArr(adts);
    assert_eq!(adt_rev.array_len(), 2);
    assert!(matches!(adt_rev.array_get(0).unwrap_class::<crate::Item>(), crate::Item::Tagged(_)));
    assert!(matches!(adt_rev.array_get(1).unwrap_class::<crate::Item>(), crate::Item::Boxed(7)));

    let bools = mk_list(vec![crate::mk_bool(true), crate::mk_bool(false), crate::mk_bool(true)]);
    let bool_arr = ${M}_listToArrPlain(bools);
    assert_eq!(bool_arr.array_len(), 3);
    assert_eq!(bool_arr.array_get(0).unwrap_bool(), true);
    assert_eq!(bool_arr.array_get(1).unwrap_bool(), false);

    // Fused filter + map -> Array
    let ints = mk_list(vec![crate::mk_int(-2), crate::mk_int(1), crate::mk_int(0), crate::mk_int(5), crate::mk_int(3)]);
    let fm = ${M}_listFilterMapToArr(ints.clone());
    assert_eq!(fm.array_len(), 3);
    assert_eq!(fm.array_get(0).unwrap_int(), 11);
    assert_eq!(fm.array_get(1).unwrap_int(), 15);
    assert_eq!(fm.array_get(2).unwrap_int(), 13);

    // Fused reverse + map on Record -> Array
    let recs = mk_list(vec![
        mk_rec(true, "gamma", 1.0),
        mk_rec(false, "alpha", -0.0),
        mk_rec(true, "beta", f64::NAN),
        mk_rec(true, "alpha", 2.0),
    ]);
    let rev_names = ${M}_listRevMapToArr(recs.clone());
    assert_eq!(rev_names.array_len(), 4);
    assert_eq!(rev_names.array_get(0).unwrap_string_ref(), "alpha");
    assert_eq!(rev_names.array_get(1).unwrap_string_ref(), "beta");
    assert_eq!(rev_names.array_get(2).unwrap_string_ref(), "alpha");
    assert_eq!(rev_names.array_get(3).unwrap_string_ref(), "gamma");

    // 2. Non-lambda foldl on List
    let sub_step = purust_core::Func2::Shared(${rc}::new(|acc: i64, x: i64| -> i64 { acc * 10 + x }));
    let pos_ints = mk_list(vec![crate::mk_int(1), crate::mk_int(2), crate::mk_int(3)]);
    assert_eq!(${M}_listFoldVar(sub_step, 0, pos_ints), 123);

    // 3. Set.fromFoldable (listMap _.name recs) -> Set.toUnfoldable / Array.fromFoldable
    let name_set = ${M}_setFromListMapped(recs);
    let set_arr_1 = ${M}_setToArr(name_set.clone());
    let set_arr_2 = ${M}_arrFromSet(name_set.clone());
    for a in [&set_arr_1, &set_arr_2] {
        assert_eq!(a.array_len(), 3);
        assert_eq!(a.array_get(0).unwrap_string_ref(), "alpha");
        assert_eq!(a.array_get(1).unwrap_string_ref(), "beta");
        assert_eq!(a.array_get(2).unwrap_string_ref(), "gamma");
    }

    // 4. Map.fromFoldable from List (duplicate keys: last wins!) & Array.fromFoldable on Map
    let pairs_str = mk_list(vec![
        mk_pair(crate::mk_string("b"), crate::mk_int(1)),
        mk_pair(crate::mk_string("a"), crate::mk_int(2)),
        mk_pair(crate::mk_string("b"), crate::mk_int(9)),
        mk_pair(crate::mk_string("c"), crate::mk_int(4)),
    ]);
    let ms = ${M}_mapFromListStr(pairs_str);
    let vals = ${M}_arrFromMapVals(ms.clone());
    assert_eq!(vals.array_len(), 3);
    assert_eq!(vals.array_get(0).unwrap_int(), 2); // "a"
    assert_eq!(vals.array_get(1).unwrap_int(), 9); // "b" (last wins)
    assert_eq!(vals.array_get(2).unwrap_int(), 4); // "c"

    let pairs_int = mk_list(vec![
        mk_pair(crate::mk_int(30), crate::mk_number(-0.0)),
        mk_pair(crate::mk_int(10), crate::mk_number(f64::NAN)),
        mk_pair(crate::mk_int(20), crate::mk_number(f64::INFINITY)),
        mk_pair(crate::mk_int(10), crate::mk_number(f64::NEG_INFINITY)),
    ]);
    let mi = ${M}_mapFromListInt(pairs_int);
    let mi_vals = ${M}_arrFromMapVals(mi);
    assert_eq!(mi_vals.array_len(), 3);
    assert!(mi_vals.array_get(0).unwrap_number().is_infinite() && mi_vals.array_get(0).unwrap_number().is_sign_negative());
    assert!(mi_vals.array_get(1).unwrap_number().is_infinite() && mi_vals.array_get(1).unwrap_number().is_sign_positive());
    let v2 = mi_vals.array_get(2).unwrap_number();
    assert!(v2 == 0.0 && v2.is_sign_negative());

    // 5. Non-lambda foldl on Set, foldl on Map, foldlWithIndex on Map
    let join_s = purust_core::Func2::Shared(${rc}::new(|acc: purust_core::PursString, el: purust_core::PursString| -> purust_core::PursString {
        let mut s = acc.as_str().to_owned();
        if !s.is_empty() { s.push(','); }
        s.push_str(el.as_str());
        purust_core::PursString::from_std_string(s)
    }));
    assert_eq!(${M}_setFoldVar(join_s, purust_core::PursString::from_str_slice(""), name_set).as_str(), "alpha,beta,gamma");

    let sum_v = purust_core::Func2::Shared(${rc}::new(|acc: i64, v: i64| -> i64 { acc * 100 + v }));
    assert_eq!(${M}_mapFoldVar(sum_v, 0, ms.clone()), 20904);

    let join_kv = purust_core::Func3::Shared(${rc}::new(|k: purust_core::PursString, acc: purust_core::PursString, v: i64| -> purust_core::PursString {
        let mut s = acc.as_str().to_owned();
        if !s.is_empty() { s.push(';'); }
        s.push_str(k.as_str());
        s.push('=');
        s.push_str(&v.to_string());
        purust_core::PursString::from_std_string(s)
    }));
    assert_eq!(${M}_mapFoldIdxVar(join_kv, purust_core::PursString::from_str_slice(""), ms).as_str(), "a=2;b=9;c=4");

    println!("OK");
}
`;
  const dir = mkdtempSync(join(tmpdir(), `purust-coll-conv-${threaded ? 'arc' : 'rc'}-`));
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

test('collection conversions execute cleanly in Rc mode', () => {
  buildAndRun(false);
});

test('collection conversions execute cleanly in Arc (--threaded) mode', () => {
  buildAndRun(true);
});
