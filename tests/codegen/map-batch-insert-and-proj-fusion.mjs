// Multi-type regression tests (Rc + Arc/--threaded) for:
// 1. Write-only string-keyed Map.insert batch accumulation across simple & nested array folds
//    (Purust.CodeGen.Map.BatchStrInsert + __purust_map_insert_batch_str in EmitFoldMapBatch /
//    EmitFoldRec / EmitFoldRecAcc), covering Leaf, FlatStr7, FlatStr, and AVL Node regimes,
//    duplicate keys (keep-last), aliasing/immutability of base maps, and Int/Number (NaN, -0.0,
//    ±Inf)/String/Boolean/Record/ADT payloads.
// 2. Fusion of `map snd (Map.toUnfoldable m)` / `map fst (Map.toUnfoldable m)` /
//    `map (\(Tuple _ v) -> v) (Map.toUnfoldable m)` to `__purust_map_values_to_array` /
//    `__purust_map_keys_to_array`, plus `concatMap` (`targetArrayPush`) safety.
import assert from 'node:assert/strict';
import test from 'node:test';
import { mkdtempSync, writeFileSync, rmSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { spawnSync } from 'node:child_process';
import { fileURLToPath } from 'node:url';
import { codegenModuleWithOptions, codegenPreludeWithRenamesAndLayouts } from '../../output/Purust.CodeGen/index.js';
import { emitMapRuntimeHelpers } from '../../output/Purust.MapIntrinsics/index.js';
import { empty as emptyMap, fromFoldable as mapFromFoldable } from '../../output/Data.Map/index.js';
import { empty as emptySet, fromFoldable as setFromFoldable } from '../../output/Data.Set/index.js';
import { foldableArray } from '../../output/Data.Foldable/index.js';
import { ordString } from '../../output/Data.Ord/index.js';
import { Just, Nothing } from '../../output/Data.Maybe/index.js';
import { Tuple } from '../../output/Data.Tuple/index.js';
import {
  ADT, Any, Array as ArrTy, Boolean as BoolTy, Func, Int, LitInt, LitRecord,
  Prop, Qualified, Record, Row, String as Str,
} from '../../output/PureScript.Backend.Optimizer.CoreFn/index.js';
import {
  Abs, Accessor, App, Branch, GetCtorField, GetProp, Let, Lit, Local, Op2, OpAdd,
  OpIntNum, Pair, PrimOp, Typed, Var,
} from '../../output/PureScript.Backend.Optimizer.Syntax/index.js';
import { threadedPrelude, threadedRust } from '../../src/Purust/Threading.js';

const M = 'MapBatchProjFusion';
const iTy = Int.value;
const sTy = Str.value;
const bTy = BoolTy.value;
const anyTy = Any.value;
const mapTy = new ADT('Map', ['Data', 'Map', 'Internal', 'Map'], [sTy, anyTy]);
const tupleTy = new ADT('Tuple', ['Data', 'Tuple', 'Tuple'], [sTy, anyTy]);
const tupleArrTy = new ArrTy(tupleTy);
const grpRecTy = new Record(new Row([
  new Tuple('entries', tupleArrTy),
  new Tuple('name', sTy),
  new Tuple('skip', bTy),
  new Tuple('val', anyTy),
], Nothing.value));
const grpArrTy = new ArrTy(grpRecTy);
const accRecTy = new Record(new Row([
  new Tuple('count', iTy),
  new Tuple('graph', mapTy),
  new Tuple('shared', mapTy),
], Nothing.value));

const q = (mod, name) => new Qualified(new Just(mod), name);
const v = (mod, name) => new Var(q(mod, name));
const typed = (t, e) => new Typed(t, e);
const p = (name, lvl) => new Tuple(new Just(name), lvl);
const loc = (t, name, lvl) => typed(t, new Local(new Just(name), lvl));
const litI = n => typed(iTy, new Lit(new LitInt(n)));
const addI = (a, b) => typed(iTy, new PrimOp(new Op2(new OpIntNum(OpAdd.value), a, b)));

const ordStr = v('Data.Ord', 'ordString');
const mapInsert = (k, val, m) =>
  typed(mapTy, new App(v('Data.Map.Internal', 'insert'), [ordStr, k, val, m]));
const tupleFst = (e) => typed(anyTy, new Accessor(e, new GetCtorField(q('Data.Tuple', 'Tuple'), 'ProductType', 'Tuple', 'Tuple', 'value0', 0)));
const tupleSnd = (e) => typed(anyTy, new Accessor(e, new GetCtorField(q('Data.Tuple', 'Tuple'), 'ProductType', 'Tuple', 'Tuple', 'value1', 1)));

const innerInsertPairs = (mExpr, arrExpr, accLvl, elLvl) =>
  typed(mapTy, new App(v('Data.Foldable', 'foldlArray'), [
    typed(new Func([mapTy, tupleTy], mapTy), new Abs([p('m2', accLvl), p('kv', elLvl)],
      mapInsert(
        tupleFst(loc(tupleTy, 'kv', elLvl)),
        tupleSnd(loc(tupleTy, 'kv', elLvl)),
        loc(mapTy, 'm2', accLvl),
      ))),
    mExpr,
    arrExpr,
  ]));

// 1. Standalone nested fold: foldl (\m grp -> foldl (\m2 (Tuple k v) -> insert k v m2) m grp.entries) base grps
const nestedInsertFold = typed(
  new Func([mapTy, grpArrTy], mapTy),
  new Abs([p('base', 10), p('grps', 11)],
    typed(mapTy, new App(v('Data.Foldable', 'foldlArray'), [
      typed(new Func([mapTy, grpRecTy], mapTy), new Abs([p('acc', 12), p('grp', 13)],
        innerInsertPairs(
          loc(mapTy, 'acc', 12),
          typed(tupleArrTy, new Accessor(loc(grpRecTy, 'grp', 13), new GetProp('entries'))),
          14,
          15,
        ))),
      loc(mapTy, 'base', 10),
      loc(grpArrTy, 'grps', 11),
    ])),
  ),
);

// 2. Scalarized Let record accumulator with both direct insert + conditional nested fold insert
const recAccNestedInsert = typed(
  new Func([mapTy, mapTy, grpArrTy], accRecTy),
  new Abs([p('baseG', 20), p('baseS', 21), p('grps', 22)],
    new Let(new Just('res'), 23,
      typed(accRecTy, new App(v('Data.Foldable', 'foldlArray'), [
        typed(new Func([accRecTy, grpRecTy], accRecTy), new Abs([p('st', 24), p('grp', 25)],
          typed(accRecTy, new Lit(new LitRecord([
            new Prop('count', addI(typed(iTy, new Accessor(loc(accRecTy, 'st', 24), new GetProp('count'))), litI(1))),
            new Prop('graph', mapInsert(
              typed(sTy, new Accessor(loc(grpRecTy, 'grp', 25), new GetProp('name'))),
              typed(anyTy, new Accessor(loc(grpRecTy, 'grp', 25), new GetProp('val'))),
              typed(mapTy, new Accessor(loc(accRecTy, 'st', 24), new GetProp('graph'))),
            )),
            new Prop('shared', typed(mapTy, new Branch([
              new Pair(
                typed(bTy, new Accessor(loc(grpRecTy, 'grp', 25), new GetProp('skip'))),
                typed(mapTy, new Accessor(loc(accRecTy, 'st', 24), new GetProp('shared'))),
              ),
            ], innerInsertPairs(
              typed(mapTy, new Accessor(loc(accRecTy, 'st', 24), new GetProp('shared'))),
              typed(tupleArrTy, new Accessor(loc(grpRecTy, 'grp', 25), new GetProp('entries'))),
              26,
              27,
            )))),
          ]))))),
        typed(accRecTy, new Lit(new LitRecord([
          new Prop('count', litI(0)),
          new Prop('graph', loc(mapTy, 'baseG', 20)),
          new Prop('shared', loc(mapTy, 'baseS', 21)),
        ]))),
        loc(grpArrTy, 'grps', 22),
      ])),
      typed(accRecTy, new Lit(new LitRecord([
        new Prop('count', typed(iTy, new Accessor(loc(accRecTy, 'res', 23), new GetProp('count')))),
        new Prop('graph', typed(mapTy, new Accessor(loc(accRecTy, 'res', 23), new GetProp('graph')))),
        new Prop('shared', typed(mapTy, new Accessor(loc(accRecTy, 'res', 23), new GetProp('shared')))),
      ]))),
    ),
  ),
);

const mapToUnfoldable = (m) =>
  typed(tupleArrTy, new App(v('Data.Map.Internal', 'toUnfoldable'), [v('Data.Unfoldable', 'unfoldableArray'), m]));

// 3. map snd (Map.toUnfoldable m)
const mapSndToUnfoldable = typed(
  new Func([mapTy], new ArrTy(anyTy)),
  new Abs([p('m', 30)],
    typed(new ArrTy(anyTy), new App(v('Data.Functor', 'arrayMap'), [
      v('Data.Tuple', 'snd'),
      mapToUnfoldable(loc(mapTy, 'm', 30)),
    ])),
  ),
);

// 4. map fst (Map.toUnfoldable m)
const mapFstToUnfoldable = typed(
  new Func([mapTy], new ArrTy(sTy)),
  new Abs([p('m', 40)],
    typed(new ArrTy(sTy), new App(v('Data.Functor', 'map'), [
      v('Data.Functor', 'functorArray'),
      v('Data.Tuple', 'fst'),
      mapToUnfoldable(loc(mapTy, 'm', 40)),
    ])),
  ),
);

// 5. map (\(Tuple _ val) -> val) (Map.toUnfoldable m)
const mapLamSndToUnfoldable = typed(
  new Func([mapTy], new ArrTy(anyTy)),
  new Abs([p('m', 50)],
    typed(new ArrTy(anyTy), new App(v('Data.Functor', 'arrayMap'), [
      typed(new Func([tupleTy], anyTy), new Abs([p('t', 51)], tupleSnd(loc(tupleTy, 't', 51)))),
      mapToUnfoldable(loc(mapTy, 'm', 50)),
    ])),
  ),
);

// 6. concatMap (\m -> map snd (Map.toUnfoldable m)) ms (exercises targetArrayPush interaction)
const concatMapSndToUnfoldable = typed(
  new Func([new ArrTy(mapTy)], new ArrTy(anyTy)),
  new Abs([p('ms', 60)],
    typed(new ArrTy(anyTy), new App(v('Control.Bind', 'arrayBind'), [
      loc(new ArrTy(mapTy), 'ms', 60),
      typed(new Func([mapTy], new ArrTy(anyTy)), new Abs([p('m', 61)],
        typed(new ArrTy(anyTy), new App(v('Data.Functor', 'arrayMap'), [
          typed(new Func([tupleTy], anyTy), new Abs([p('t', 62)], tupleSnd(loc(tupleTy, 't', 62)))),
          mapToUnfoldable(loc(mapTy, 'm', 61)),
        ])),
      )),
    ])),
  ),
);

const arities = mapFromFoldable(ordString)(foldableArray)([
  new Tuple(`${M}_nestedInsertFold`, new Func([mapTy, grpArrTy], mapTy)),
  new Tuple(`${M}_recAccNestedInsert`, new Func([mapTy, mapTy, grpArrTy], accRecTy)),
  new Tuple(`${M}_mapSndToUnfoldable`, new Func([mapTy], new ArrTy(anyTy))),
  new Tuple(`${M}_mapFstToUnfoldable`, new Func([mapTy], new ArrTy(sTy))),
  new Tuple(`${M}_mapLamSndToUnfoldable`, new Func([mapTy], new ArrTy(anyTy))),
  new Tuple(`${M}_concatMapSndToUnfoldable`, new Func([new ArrTy(mapTy)], new ArrTy(anyTy))),
  new Tuple('Data_Foldable_foldlArray', new Func([Any.value, Any.value, Any.value], Any.value)),
  new Tuple('Control_Bind_arrayBind', new Func([Any.value, Any.value], Any.value)),
  new Tuple('Data_Functor_arrayMap', new Func([Any.value, Any.value], Any.value)),
  new Tuple('Data_Functor_map', new Func([Any.value, Any.value, Any.value], Any.value)),
  new Tuple('Data_Functor_functorArray', Any.value),
  new Tuple('Data_Unfoldable_unfoldableArray', Any.value),
  new Tuple('Data_Map_Internal_empty', mapTy),
  new Tuple('Data_Map_Internal_Node', mapTy),
  new Tuple('Data_Map_Internal_insert', new Func([Any.value, Any.value, Any.value, mapTy], mapTy)),
  new Tuple('Data_Map_Internal_toUnfoldable', new Func([Any.value, mapTy], Any.value)),
  new Tuple('Data_Tuple_Tuple', new Func([Any.value, Any.value], tupleTy)),
  new Tuple('Data_Tuple_fst', new Func([tupleTy], Any.value)),
  new Tuple('Data_Tuple_snd', new Func([tupleTy], Any.value)),
  new Tuple('Data_Maybe_Just', Any.value),
  new Tuple('Data_Ord_ordInt', Any.value),
  new Tuple('Data_Ord_ordString', Any.value),
]);

const shapes = setFromFoldable(foldableArray)(ordString)(['entries,name,skip,val', 'count,graph,shared', 'a,b']);
const coreMod = {
  name: M,
  decls: [],
  dataDecls: [],
  classDecls: [],
  imports: [],
  exports: [],
  reExports: emptyMap,
  foreign: [],
  comments: [],
  path: `${M}.purs`,
  span: { start: { line: 1, column: 1 }, end: { line: 1, column: 1 } },
};

const backendMod = {
  name: M,
  foreign: emptySet,
  bindings: [
    { recursive: false, bindings: [new Tuple('nestedInsertFold', nestedInsertFold)] },
    { recursive: false, bindings: [new Tuple('recAccNestedInsert', recAccNestedInsert)] },
    { recursive: false, bindings: [new Tuple('mapSndToUnfoldable', mapSndToUnfoldable)] },
    { recursive: false, bindings: [new Tuple('mapFstToUnfoldable', mapFstToUnfoldable)] },
    { recursive: false, bindings: [new Tuple('mapLamSndToUnfoldable', mapLamSndToUnfoldable)] },
    { recursive: false, bindings: [new Tuple('concatMapSndToUnfoldable', concatMapSndToUnfoldable)] },
  ],
};

function emitMod(threaded) {
  return codegenModuleWithOptions({
    threaded,
    moduleValues: emptySet,
    moduleExports: setFromFoldable(foldableArray)(ordString)([
      'nestedInsertFold', 'recAccNestedInsert', 'mapSndToUnfoldable',
      'mapFstToUnfoldable', 'mapLamSndToUnfoldable', 'concatMapSndToUnfoldable',
    ]),
    fieldRenames: emptyMap,
    knownRecordShapes: shapes,
    jsonSchemas: false,
    jsonLayouts: false,
    jsonArrays: false,
    uncurriedFns: emptySet,
    externalStrBorrowFns: emptyMap,
  })(emptyMap)(arities)(emptyMap)(coreMod)(backendMod);
}

function extractFn(code, fnName) {
  const m = code.match(new RegExp(`pub fn ${fnName}(?:__pborrow)?\\b[\\s\\S]*?(?=\\npub fn |\\npub const |\\n#\\[|$)`));
  assert.ok(m, `expected ${fnName} in generated Rust`);
  return m[0];
}

test('structural assertions: nested-fold batch Map.insert and Map.toUnfoldable projection fusion', () => {
  const code = emitMod(false);
  assert.match(extractFn(code, `${M}_nestedInsertFold`), /__purust_map_insert_batch_str/, 'nestedInsertFold must batch inserts');
  const recFn = extractFn(code, `${M}_recAccNestedInsert`);
  const batchMatches = recFn.match(/__purust_map_insert_batch_str/g) || [];
  assert.equal(batchMatches.length, 2, 'recAccNestedInsert must batch both graph and shared maps');
  assert.match(extractFn(code, `${M}_mapSndToUnfoldable`), /__purust_map_values_to_array/);
  assert.doesNotMatch(extractFn(code, `${M}_mapSndToUnfoldable`), /__purust_map_to_array/);
  assert.match(extractFn(code, `${M}_mapFstToUnfoldable`), /__purust_map_keys_to_array/);
  assert.doesNotMatch(extractFn(code, `${M}_mapFstToUnfoldable`), /__purust_map_to_array/);
  assert.match(extractFn(code, `${M}_mapLamSndToUnfoldable`), /__purust_map_values_to_array/);
  assert.doesNotMatch(extractFn(code, `${M}_mapLamSndToUnfoldable`), /__purust_map_to_array/);
});

const runtime = fileURLToPath(new URL('../../runtime/perceus_ptr/src/lib.rs', import.meta.url));

function runMode(threaded) {
  const tmp = mkdtempSync(join(tmpdir(), `purust-mapbatch-${threaded ? 'arc' : 'rc'}-`));
  try {
    const generated = emitMod(threaded);
    const preludeRaw = codegenPreludeWithRenamesAndLayouts(emptyMap)(emptyMap)(['entries,name,skip,val', 'count,graph,shared', 'a,b']);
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
    ${mapMod.replace(/crate::Map/g, 'Map')}
}

${body}

fn mk_tup(k: &str, v: Value) -> Value {
    Value::box_shared(${rc}::new(Purs_Data_Tuple::Tuple::Tuple(mk_string(k), v)))
}
fn mk_grp(name: &str, val: Value, skip: bool, entries: Vec<(&str, Value)>) -> Value {
    let arr = mk_array(entries.into_iter().map(|(k, v)| mk_tup(k, v)).collect());
    Value::record([
        ("entries", arr),
        ("name", mk_string(name)),
        ("skip", mk_bool(skip)),
        ("val", val),
    ])
}
fn lookup_str<'a>(m: &'a Purs_Data_Map_Internal::Map, k: &str) -> Option<Value> {
    Purs_Data_Map_Internal::__purust_map_lookup_str_cow(k, m).map(|c| c.into_owned())
}
fn check_avl_invariants(m: &Purs_Data_Map_Internal::Map) -> (i64, i64) {
    match m {
        Purs_Data_Map_Internal::Map::Leaf => (0, 0),
        Purs_Data_Map_Internal::Map::Node(h, sz, k, _, l, r) => {
            let (lh, lsz) = check_avl_invariants(l.as_ref());
            let (rh, rsz) = check_avl_invariants(r.as_ref());
            assert_eq!(*h, 1 + lh.max(rh), "AVL height mismatch at key {}", k.unwrap_string_ref());
            assert_eq!(*sz, 1 + lsz + rsz, "AVL size mismatch at key {}", k.unwrap_string_ref());
            assert!((lh - rh).abs() <= 1, "AVL balance violated ({} vs {}) at key {}", lh, rh, k.unwrap_string_ref());
            (*h, *sz)
        }
        _ => (0, Purs_Data_Map_Internal::__purust_map_sz(m)),
    }
}

fn main() {
    use Purs_Data_Map_Internal as M;
    let empty_m = ${rc}::new(M::Map::Leaf);

    // 1. Empty base + multi-type payloads + duplicate keep-last + UTF-8 + empty string key
    let rec_val = Value::record([("a", mk_int(7)), ("b", mk_string("ok"))]);
    let adt_just = Value::box_shared(${rc}::new(Purs_Data_Maybe::Maybe::Just(mk_int(123))));
    let adt_none = Value::box_shared(${rc}::new(Purs_Data_Maybe::Maybe::Nothing));
    let grps1 = mk_array(vec![
        mk_grp("g1", mk_int(1), false, vec![
            ("", mk_bool(true)),
            ("dup", mk_int(10)),
            ("nan", mk_number(f64::NAN)),
            ("neg0", mk_number(-0.0)),
            ("pos_inf", mk_number(f64::INFINITY)),
            ("neg_inf", mk_number(f64::NEG_INFINITY)),
            ("utf8_é🎉", mk_string("hello")),
        ]),
        mk_grp("g2", mk_int(2), false, vec![
            ("dup", mk_int(20)),
            ("rec", rec_val.clone()),
            ("just", adt_just.clone()),
            ("none", adt_none.clone()),
            ("dup", mk_int(30)),
        ]),
    ]);
    let m1 = MapBatchProjFusion_nestedInsertFold(empty_m.clone(), grps1.clone());
    assert_eq!(M::__purust_map_sz(empty_m.as_ref()), 0, "empty base must remain immutable");
    assert_eq!(M::__purust_map_sz(m1.as_ref()), 10);
    assert_eq!(lookup_str(m1.as_ref(), "").unwrap().unwrap_bool(), true);
    assert_eq!(lookup_str(m1.as_ref(), "dup").unwrap().unwrap_int(), 30, "duplicate key must keep last");
    assert!(lookup_str(m1.as_ref(), "nan").unwrap().unwrap_number().is_nan());
    let nz = lookup_str(m1.as_ref(), "neg0").unwrap().unwrap_number();
    assert!(nz == 0.0 && nz.is_sign_negative(), "-0.0 sign bit must be preserved");
    assert_eq!(lookup_str(m1.as_ref(), "pos_inf").unwrap().unwrap_number(), f64::INFINITY);
    assert_eq!(lookup_str(m1.as_ref(), "neg_inf").unwrap().unwrap_number(), f64::NEG_INFINITY);
    assert_eq!(lookup_str(m1.as_ref(), "utf8_é🎉").unwrap().unwrap_string_ref(), "hello");
    assert_eq!(lookup_str(m1.as_ref(), "rec").unwrap().get_a().unwrap_int(), 7);
    assert!(matches!(lookup_str(m1.as_ref(), "just").unwrap().unwrap_class::<Purs_Data_Maybe::Maybe>(), Purs_Data_Maybe::Maybe::Just(v) if v.unwrap_int() == 123));
    assert!(matches!(lookup_str(m1.as_ref(), "none").unwrap().unwrap_class::<Purs_Data_Maybe::Maybe>(), Purs_Data_Maybe::Maybe::Nothing));

    // 2. Large AVL base (200 keys) + small batch (4 keys -> divide-and-conquer AVL batch) + large batch (150 keys -> sorted merge rebuild)
    let mut big_avl = empty_m.clone();
    for i in 0..200_i64 {
        let k = format!("key_{:04}", i * 2);
        big_avl = M::__purust_map_insert_str(&k, mk_int(i), big_avl);
    }
    check_avl_invariants(big_avl.as_ref());
    let big_alias = big_avl.clone();
    let small_grps = mk_array(vec![
        mk_grp("s1", mk_int(1), false, vec![
            ("key_0001", mk_int(9001)),
            ("key_0010", mk_int(9010)),
            ("key_0201", mk_int(9201)),
            ("key_0999", mk_int(9999)),
        ]),
    ]);
    let after_small = MapBatchProjFusion_nestedInsertFold(big_avl.clone(), small_grps);
    check_avl_invariants(after_small.as_ref());
    assert_eq!(M::__purust_map_sz(after_small.as_ref()), 203);
    assert_eq!(lookup_str(after_small.as_ref(), "key_0001").unwrap().unwrap_int(), 9001);
    assert_eq!(lookup_str(after_small.as_ref(), "key_0010").unwrap().unwrap_int(), 9010);
    assert_eq!(lookup_str(after_small.as_ref(), "key_0201").unwrap().unwrap_int(), 9201);
    assert_eq!(lookup_str(after_small.as_ref(), "key_0999").unwrap().unwrap_int(), 9999);
    // Original aliased map must be completely untouched!
    assert_eq!(M::__purust_map_sz(big_alias.as_ref()), 200);
    assert_eq!(lookup_str(big_alias.as_ref(), "key_0010").unwrap().unwrap_int(), 5);
    assert!(lookup_str(big_alias.as_ref(), "key_0001").is_none());

    let mut large_entries: Vec<Value> = Vec::new();
    for i in 0..150_i64 {
        let k = format!("key_{:04}", i * 2 + 1);
        large_entries.push(mk_tup(&k, mk_int(10000 + i)));
    }
    large_entries.push(mk_tup("key_0020", mk_int(77777)));
    let large_grp = Value::record([
        ("entries", mk_array(large_entries)),
        ("name", mk_string("big")),
        ("skip", mk_bool(false)),
        ("val", mk_int(0)),
    ]);
    let after_large = MapBatchProjFusion_nestedInsertFold(big_avl.clone(), mk_array(vec![large_grp]));
    check_avl_invariants(after_large.as_ref());
    assert_eq!(M::__purust_map_sz(after_large.as_ref()), 350);
    assert_eq!(lookup_str(after_large.as_ref(), "key_0020").unwrap().unwrap_int(), 77777);
    assert_eq!(lookup_str(after_large.as_ref(), "key_0299").unwrap().unwrap_int(), 10149);
    assert_eq!(lookup_str(big_alias.as_ref(), "key_0020").unwrap().unwrap_int(), 10);

    // 3. Record accumulator with skip branch + both graph and shared batched
    let rec_grps = mk_array(vec![
        mk_grp("mod_a", mk_int(100), false, vec![("k1", mk_int(1)), ("k2", mk_int(2))]),
        mk_grp("mod_b", mk_int(200), true, vec![("k1", mk_int(999)), ("skipped", mk_int(999))]),
        mk_grp("mod_a", mk_int(300), false, vec![("k2", mk_int(22)), ("k3", mk_int(3))]),
    ]);
    let r_out = MapBatchProjFusion_recAccNestedInsert(m1.clone(), big_avl.clone(), rec_grps);
    assert_eq!(r_out.get_count().unwrap_int(), 3);
    let r_graph = r_out.get_graph().into_class_shared::<M::Map>();
    let r_shared = r_out.get_shared().into_class_shared::<M::Map>();
    assert_eq!(lookup_str(r_graph.as_ref(), "mod_a").unwrap().unwrap_int(), 300);
    assert_eq!(lookup_str(r_graph.as_ref(), "mod_b").unwrap().unwrap_int(), 200);
    assert_eq!(lookup_str(r_graph.as_ref(), "dup").unwrap().unwrap_int(), 30);
    assert_eq!(lookup_str(r_shared.as_ref(), "k1").unwrap().unwrap_int(), 1);
    assert_eq!(lookup_str(r_shared.as_ref(), "k2").unwrap().unwrap_int(), 22);
    assert_eq!(lookup_str(r_shared.as_ref(), "k3").unwrap().unwrap_int(), 3);
    assert!(lookup_str(r_shared.as_ref(), "skipped").is_none());
    check_avl_invariants(r_shared.as_ref());

    // 4. Projection fusion: map snd/fst/(\Tuple _ v -> v) (Map.toUnfoldable m) + concatMap
    let mut small_flat7 = empty_m.clone();
    small_flat7 = M::__purust_map_insert_str("b", mk_int(2), small_flat7);
    small_flat7 = M::__purust_map_insert_str("a", mk_int(1), small_flat7);
    small_flat7 = M::__purust_map_insert_str("c", mk_int(3), small_flat7);

    let ks = MapBatchProjFusion_mapFstToUnfoldable(small_flat7.clone());
    let ks_vec: Vec<String> = ks.array_iter().map(|v| v.unwrap_string()).collect();
    assert_eq!(ks_vec, vec!["a", "b", "c"]);

    let vs1 = MapBatchProjFusion_mapSndToUnfoldable(small_flat7.clone());
    let vs2 = MapBatchProjFusion_mapLamSndToUnfoldable(small_flat7.clone());
    let v1: Vec<i64> = vs1.array_iter().map(|v| v.unwrap_int()).collect();
    let v2: Vec<i64> = vs2.array_iter().map(|v| v.unwrap_int()).collect();
    assert_eq!(v1, vec![1, 2, 3]);
    assert_eq!(v2, vec![1, 2, 3]);

    // Also test on Leaf and large AVL Node
    let empty_vs = MapBatchProjFusion_mapSndToUnfoldable(empty_m.clone());
    assert_eq!(empty_vs.array_len(), 0);
    let avl_ks = MapBatchProjFusion_mapFstToUnfoldable(big_avl.clone());
    assert_eq!(avl_ks.array_len(), 200);
    assert_eq!(avl_ks.array_iter().next().unwrap().unwrap_string(), "key_0000");

    let cat_vs = MapBatchProjFusion_concatMapSndToUnfoldable(mk_array(vec![
        Value::box_shared(small_flat7.clone()),
        Value::box_shared(empty_m.clone()),
        Value::box_shared(small_flat7.clone()),
    ]));
    let cat_ints: Vec<i64> = cat_vs.array_iter().map(|v| v.unwrap_int()).collect();
    assert_eq!(cat_ints, vec![1, 2, 3, 1, 2, 3]);
}
`;
    const rsPath = join(tmp, 'main.rs');
    const binPath = join(tmp, 'test_bin');
    writeFileSync(rsPath, src);
    const rustcArgs = ['-O', '--edition', '2021', ...(threaded ? ['--cfg', 'feature="threaded"'] : []), rsPath, '-o', binPath];
    const compile = spawnSync('rustc', rustcArgs, { encoding: 'utf8' });
    assert.equal(compile.status, 0, `rustc failed (threaded=${threaded}):\n${compile.stderr}`);
    const run = spawnSync(binPath, [], { encoding: 'utf8' });
    assert.equal(run.status, 0, `test_bin failed (threaded=${threaded}):\n${run.stderr}`);
  } finally {
    rmSync(tmp, { recursive: true, force: true });
  }
}

test('Map batch insert and projection fusion (Rc)', () => runMode(false));
test('Map batch insert and projection fusion (Arc/--threaded)', () => runMode(true));
