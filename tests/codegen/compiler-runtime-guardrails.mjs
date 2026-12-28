// Anti-regression guardrails in both Rc and Arc (--threaded), Release (-O) and Debug (--dev):
// - Exhaustive Value::typed_ptr_identity / ptr_identity / same_identity / try_unwrap_class across
//   FastClass, ClassShared, Class, Array, IntArray, Int32Array, NumberArray, DynamicRecord, String,
//   Int, Number (NaN, -0.0, +0.0, +/-Inf), Bool, Char, Unit
// - arc_try_unwrap_fast / arc_get_mut_fast / arc_unwrap_or_clone_fast on unique vs shared Arc
// - Exhaustive Map helpers across all 8 variants (Leaf, IntWin, IntTree, PairTree, FlatStr7Int,
//   FlatStr7, FlatStr, Node) and boundary sizes (0, 1, 7, 8, 50), unique and shared CoW
// - Adaptive __PurustRoStrHashMap lazy (<=16 lookups) and materialized (>16 lookups) regimes
// - Direct mutual LetRec (escaping closure + partial application), ref-based CAF, nested LetRec
//   borrowed captures, and ReuseContextOps shadowing (enterClosureScope, clearNestedFnLocals)
import assert from 'node:assert/strict';
import test from 'node:test';
import { mkdtempSync, writeFileSync, rmSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { spawnSync } from 'node:child_process';
import { fileURLToPath } from 'node:url';
import { codegenModuleWithMode, codegenPreludeWithRenamesAndLayouts } from '../../output/Purust.CodeGen/index.js';
import { emitMapRuntimeHelpers } from '../../output/Purust.MapIntrinsics/index.js';
import { empty as emptyMap, fromFoldable as mapFromFoldable } from '../../output/Data.Map/index.js';
import { empty as emptySet, fromFoldable as setFromFoldable } from '../../output/Data.Set/index.js';
import { foldableArray } from '../../output/Data.Foldable/index.js';
import { ordString } from '../../output/Data.Ord/index.js';
import { Just, Nothing } from '../../output/Data.Maybe/index.js';
import { Tuple } from '../../output/Data.Tuple/index.js';
import {
  ADT, Any, Boolean as Bool, Func, Int, LitBoolean, LitInt, LitRecord, LitString,
  Prop, Qualified, Record, Row, String as Str, SumType,
} from '../../output/PureScript.Backend.Optimizer.CoreFn/index.js';
import {
  Abs, Accessor, App, Branch, GetCtorField, GetProp, Let, LetRec, Lit, Local, Op1, Op2, OpAdd, OpIsTag,
  OpEq, OpIntNum, OpIntOrd, OpLt, OpSubtract, Pair, PrimOp, Typed, Var,
} from '../../output/PureScript.Backend.Optimizer.Syntax/index.js';
import { threadedPrelude, threadedRust } from '../../src/Purust/Threading.js';

const M = 'CompilerGuardrails';
const iTy = Int.value;
const bTy = Bool.value;
const sTy = Str.value;
const anyTy = Any.value;
const recTy = new Record(new Row([new Tuple('base', iTy), new Tuple('tag', sTy)], Nothing.value));

const q = (name, mod = M) => new Qualified(mod === null ? Nothing.value : new Just(mod), name);
const typed = (t, e) => new Typed(t, e);
const p = (name, lvl) => new Tuple(new Just(name), lvl);
const loc = (t, name, lvl) => typed(t, new Local(new Just(name), lvl));
const litI = n => typed(iTy, new Lit(new LitInt(n)));
const litB = b => typed(bTy, new Lit(new LitBoolean(b)));
const litS = s => typed(sTy, new Lit(new LitString(s)));
const addI = (a, b) => typed(iTy, new PrimOp(new Op2(new OpIntNum(OpAdd.value), a, b)));
const subI = (a, b) => typed(iTy, new PrimOp(new Op2(new OpIntNum(OpSubtract.value), a, b)));
const eqI = (a, b) => typed(bTy, new PrimOp(new Op2(new OpIntOrd(OpEq.value), a, b)));
const ltI = (a, b) => typed(bTy, new PrimOp(new Op2(new OpIntOrd(OpLt.value), a, b)));
const getProp = (fTy, base, k) => typed(fTy, new Accessor(base, new GetProp(k)));

// 1. CAF binding referenced across closures and direct workers.
const sharedCaf = typed(recTy, new Lit(new LitRecord([
  new Prop('base', litI(100)),
  new Prop('tag', litS('caf')),
])));

// 2. Direct mutual LetRec where one member also escapes in a closure and is partially applied.
const mutualEscape = typed(new Func([iTy, iTy], iTy), new Abs([p('n', 0), p('bonus', 1)],
  typed(iTy, new LetRec(10, [
    new Tuple('isEven', typed(new Func([iTy, iTy], iTy), new Abs([p('k', 12), p('acc', 13)],
      typed(iTy, new Branch([
        new Pair(eqI(loc(iTy, 'k', 12), litI(0)), loc(iTy, 'acc', 13)),
      ], typed(iTy, new App(loc(new Func([iTy, iTy], iTy), 'isOdd', 10), [
        subI(loc(iTy, 'k', 12), litI(1)),
        addI(loc(iTy, 'acc', 13), litI(1)),
      ]))))))),
    new Tuple('isOdd', typed(new Func([iTy, iTy], iTy), new Abs([p('k', 14), p('acc', 15)],
      typed(iTy, new Branch([
        new Pair(eqI(loc(iTy, 'k', 14), litI(0)), subI(loc(iTy, 'acc', 15), litI(10))),
      ], typed(iTy, new App(loc(new Func([iTy, iTy], iTy), 'isEven', 10), [
        subI(loc(iTy, 'k', 14), litI(1)),
        addI(loc(iTy, 'acc', 15), litI(2)),
      ]))))))),
  ], typed(iTy, new Let(new Just('partialEven'), 20,
    typed(new Func([iTy], iTy), new App(loc(new Func([iTy, iTy], iTy), 'isEven', 10), [loc(iTy, 'n', 0)])),
    typed(iTy, new Let(new Just('wrapper'), 21,
      typed(new Func([iTy], iTy), new Abs([p('n', 22)],
        // Shadows outer parameter `n` inside closure boundary (`enterClosureScope`).
        addI(
          typed(iTy, new App(loc(new Func([iTy], iTy), 'partialEven', 20), [loc(iTy, 'n', 22)])),
          getProp(iTy, new Var(q('sharedCaf')), 'base'),
        ))),
      typed(iTy, new App(loc(new Func([iTy], iTy), 'wrapper', 21), [loc(iTy, 'bonus', 1)]))))))))))
;

// 3. Nested LetRec capturing a borrowed record/Value and shadowing the outer loop variable.
const nestedBorrowShadow = typed(new Func([recTy, iTy], iTy), new Abs([p('rec', 0), p('n', 1)],
  typed(iTy, new LetRec(30, [
    new Tuple('outer', typed(new Func([iTy, iTy], iTy), new Abs([p('i', 31), p('acc', 32)],
      typed(iTy, new Branch([
        new Pair(ltI(loc(iTy, 'i', 31), litI(1)), loc(iTy, 'acc', 32)),
      ], typed(iTy, new LetRec(35, [
        new Tuple('inner', typed(new Func([iTy, iTy], iTy), new Abs([p('i', 36), p('sub', 37)],
          typed(iTy, new Branch([
            new Pair(ltI(loc(iTy, 'i', 36), litI(1)), loc(iTy, 'sub', 37)),
          ], typed(iTy, new App(loc(new Func([iTy, iTy], iTy), 'inner', 35), [
            subI(loc(iTy, 'i', 36), litI(1)),
            addI(loc(iTy, 'sub', 37), getProp(iTy, loc(recTy, 'rec', 0), 'base')),
          ]))))))),
      ], typed(iTy, new App(loc(new Func([iTy, iTy], iTy), 'outer', 30), [
        subI(loc(iTy, 'i', 31), litI(1)),
        addI(
          loc(iTy, 'acc', 32),
          typed(iTy, new App(loc(new Func([iTy, iTy], iTy), 'inner', 35), [litI(2), litI(0)])),
        ),
      ]))))))))),
  ], typed(iTy, new App(loc(new Func([iTy, iTy], iTy), 'outer', 30), [loc(iTy, 'n', 1), litI(0)]))))));

// PBO exposes the same Leaf/Node branches in Map.size, Set.size and
// their callers. These functions must work for all map representations.
const mapTy = new ADT('Map', ['Data', 'Map', 'Internal', 'Map'], [anyTy, anyTy]);
const mapRef = loc(mapTy, 'm', 0);
const leaf = typed(bTy, new PrimOp(new Op1(new OpIsTag(q('Leaf', 'Data.Map.Internal')), mapRef)));
const sizeField = typed(iTy, new Accessor(mapRef,
  new GetCtorField(q('Node', 'Data.Map.Internal'), SumType.value, 'Map', 'Node', 'value1', 1)));
const query = (ty, empty, nonempty) => typed(new Func([mapTy], ty),
  new Abs([p('m', 0)], typed(ty, new Branch([new Pair(leaf, empty)], nonempty))));
const mapQueries = [
  new Tuple('size', query(iTy, litI(0), sizeField)),
  new Tuple('isEmpty', query(bTy, litB(true), litB(false))),
  new Tuple('sizePlusOne', query(iTy, addI(litI(0), litI(1)), addI(sizeField, litI(1)))),
  new Tuple('hasMany', query(bTy, ltI(litI(1), litI(0)), ltI(litI(1), sizeField))),
];

const coreMod = {
  name: M,
  path: `${M}.purs`,
  imports: [],
  exports: ['sharedCaf', 'mutualEscape', 'nestedBorrowShadow', ...mapQueries.map(pair => pair.value0)],
  reExports: emptyMap,
  decls: [],
  foreign: [],
  dataDecls: [],
  classDecls: [],
  comments: [],
  span: { start: { line: 1, column: 1 }, end: { line: 1, column: 1 } },
};

const shapes = setFromFoldable(foldableArray)(ordString)(['base,tag']);

const backendMod = {
  name: M,
  bindings: [
    {
      recursive: false,
      bindings: [
        ...mapQueries,
        new Tuple('sharedCaf', sharedCaf),
        new Tuple('mutualEscape', mutualEscape),
        new Tuple('nestedBorrowShadow', nestedBorrowShadow),
      ],
    },
  ],
};

const arities = mapFromFoldable(ordString)(foldableArray)([
  ...mapQueries.map(({value0: name, value1: value}) => new Tuple(`${M}_${name}`, value.value0)),
  new Tuple('Data_Map_Internal_Node', new Func([iTy, iTy, anyTy, anyTy, mapTy, mapTy], mapTy)),
  new Tuple('Data_Map_Internal_Leaf', mapTy),
  new Tuple('Data_Map_Internal_size', new Func([mapTy], iTy)),
  new Tuple('Data_Map_Internal_isEmpty', new Func([mapTy], bTy)),
  new Tuple('Data_Tuple_Tuple', anyTy),
  new Tuple('Data_Maybe_Just', anyTy),
  new Tuple('Data_Ord_ordInt', anyTy),
  new Tuple(`${M}_sharedCaf`, recTy),
  new Tuple(`${M}_mutualEscape`, new Func([iTy, iTy], iTy)),
  new Tuple(`${M}_nestedBorrowShadow`, new Func([recTy, iTy], iTy)),
]);

const runtime = fileURLToPath(new URL('../../runtime/perceus_ptr/src/lib.rs', import.meta.url));

function emitMod(threaded, devMode) {
  return codegenModuleWithMode(devMode)(emptySet)(emptyMap)(emptyMap)(emptyMap)({
    threaded,
    moduleValues: emptySet,
    moduleExports: setFromFoldable(foldableArray)(ordString)(['sharedCaf', 'mutualEscape', 'nestedBorrowShadow', ...mapQueries.map(pair => pair.value0)]),
    fieldRenames: emptyMap,
    knownRecordShapes: shapes,
    jsonSchemas: false,
    jsonLayouts: false,
    jsonArrays: false,
    uncurriedFns: emptySet,
    externalStrBorrowFns: emptyMap,
  })(emptyMap)(arities)(emptyMap)(coreMod)(backendMod);
}

function buildAndRun(threaded, devMode) {
  const generated = emitMod(threaded, devMode);
  assert.doesNotMatch(generated, /Data_Map_Internal_(?:size|isEmpty)\(/);
  const preludeRaw = codegenPreludeWithRenamesAndLayouts(emptyMap)(emptyMap)(['base,tag']);
  const prelude = threaded ? threadedPrelude(preludeRaw) : preludeRaw;
  const mapMod = threaded ? threadedRust(emitMapRuntimeHelpers) : emitMapRuntimeHelpers;
  const body = threaded ? threadedRust(generated) : generated;
  const rc = threaded ? 'std::sync::Arc' : 'std::rc::Rc';
  const anyDyn = threaded ? 'dyn std::any::Any + Send + Sync' : 'dyn std::any::Any';
  const cellNew = threaded ? 'std::sync::Mutex::new' : 'std::cell::RefCell::new';

  const arcTests = threaded ? `
    // 2. arc_*_fast unique vs shared behavior in Arc mode
    {
        let a = std::sync::Arc::new(vec![1_i64, 2, 3]);
        assert!(purust_core::arc_get_mut_fast(&mut { let mut x = std::sync::Arc::clone(&a); x }).is_none());
        let mut uniq = std::sync::Arc::new(vec![10_i64, 20]);
        purust_core::arc_get_mut_fast(&mut uniq).expect("unique Arc must allow get_mut_fast").push(30);
        assert_eq!(&*uniq, &[10, 20, 30]);

        let shared = std::sync::Arc::new(42_i64);
        let shared2 = std::sync::Arc::clone(&shared);
        assert!(purust_core::arc_try_unwrap_fast(shared2).is_err());
        assert_eq!(purust_core::arc_unwrap_or_clone_fast(std::sync::Arc::clone(&shared)), 42);
        assert_eq!(purust_core::arc_try_unwrap_fast(shared).ok(), Some(42));
    }
  ` : '';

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
    ${mapMod.replace(/std::rc::Rc/g, rc).replace(/crate::Map/g, 'Map')}
}

${body}

#[derive(Clone)]
struct BoxedTag(i64);
#[derive(Clone)]
struct OtherTag(i64);

fn main() {
    // 1. Exhaustive Value::typed_ptr_identity, ptr_identity, same_identity, and try_unwrap_class
    {
        let fc_rc = ${rc}::new(BoxedTag(7));
        let fc1 = Value::box_shared(fc_rc.clone());
        let fc2 = fc1.clone();
        let fc_distinct = Value::box_shared(${rc}::new(BoxedTag(7)));
        let cs1 = Value::ClassShared(${rc}::new(BoxedTag(9)) as ${rc}<${anyDyn}>);
        let cls1 = Value::Class(${rc}::new(${cellNew}(BoxedTag(11))));
        let other = Value::box_shared(${rc}::new(OtherTag(7)));

        assert!(fc1.typed_ptr_identity().is_some(), "FastClass must report typed_ptr_identity");
        assert_eq!(fc1.typed_ptr_identity(), fc2.typed_ptr_identity());
        assert_ne!(fc1.typed_ptr_identity(), fc_distinct.typed_ptr_identity());
        assert!(fc1.same_identity(&fc2));
        assert!(!fc1.same_identity(&fc_distinct));
        assert!(!fc1.same_identity(&other));
        assert_eq!(fc1.try_unwrap_class::<BoxedTag>().map(|t| t.0), Some(7));
        assert!(fc1.try_unwrap_class::<OtherTag>().is_none());
        assert_eq!(cs1.try_unwrap_class::<BoxedTag>().map(|t| t.0), Some(9));
        assert!(cs1.typed_ptr_identity().is_some());
        assert!(cls1.typed_ptr_identity().is_some());
        assert!(cls1.same_identity(&cls1.clone()));

        // Arrays & records
        let arr1 = mk_array(vec![mk_int(1), mk_int(2)]);
        let arr2 = arr1.clone();
        let arr3 = mk_array(vec![mk_int(1), mk_int(2)]);
        assert!(arr1.same_identity(&arr2));
        assert!(!arr1.same_identity(&arr3));

        let iarr1 = Value::IntArray(perceus_ptr::PerceusPtr::new(vec![1_i64, 2]));
        let i32arr1 = Value::Int32Array(perceus_ptr::PerceusPtr::new(vec![1_i32, 2]));
        let narr1 = Value::NumberArray(perceus_ptr::PerceusPtr::new(vec![1.5_f64, 2.5]));
        assert!(iarr1.same_identity(&iarr1.clone()));
        assert!(i32arr1.same_identity(&i32arr1.clone()));
        assert!(narr1.same_identity(&narr1.clone()));

        let dyn_rec = Value::DynamicRecord(perceus_ptr::PerceusPtr::new(RecordFields::new()));
        assert!(dyn_rec.same_identity(&dyn_rec.clone()));

        // Strings, scalars, and IEEE-754 edge cases (NaN, -0.0, +0.0, +/-Inf)
        assert!(mk_string("hello").same_identity(&mk_string("hello")));
        assert!(!mk_string("hello").same_identity(&mk_string("world")));
        assert!(mk_int(42).same_identity(&mk_int(42)));
        assert!(!mk_int(42).same_identity(&mk_int(43)));
        assert!(Value::Number(f64::NAN).same_identity(&Value::Number(f64::NAN)));
        assert!(!Value::Number(-0.0_f64).same_identity(&Value::Number(0.0_f64)));
        assert!(Value::Number(f64::INFINITY).same_identity(&Value::Number(f64::INFINITY)));
        assert!(!Value::Number(f64::INFINITY).same_identity(&Value::Number(f64::NEG_INFINITY)));
        assert!(Value::Unit.same_identity(&Value::Unit));
        assert!(Value::Bool(true).same_identity(&Value::Bool(true)));
        assert!(Value::Char('z').same_identity(&Value::Char('z')));
    }

    ${arcTests}

    // 3. Exhaustive Map helpers across boundary sizes (0, 1, 7, 8, 50) and all 8 representations
    use Purs_Data_Map_Internal::*;
    for &sz in &[0usize, 1, 7, 8, 50] {
        // 3a. Int keys: Leaf -> IntWin / IntTree
        let mut m_int = ${rc}::new(Map::Leaf);
        let mut expected_sum = 0_i64;
        for i in 0..sz {
            let k = (i as i64) * 3 - 5;
            let v = (i as i64) * 11 + 1;
            m_int = __purust_map_insert_int(k, mk_int(v), m_int);
            expected_sum += k + v;
        }
        // Keep a shared alias to exercise CoW paths on shared maps!
        let m_int_snap = m_int.clone();
        let visited_sum = __purust_map_fold_entries(m_int.as_ref(), 0_i64, |acc, k, v| acc + k.unwrap_int() + v.unwrap_int());
        assert_eq!(visited_sum, expected_sum, "Int map fold_entries mismatch at sz={sz}");
        let avl_int = __purust_map_as_avl_cow(m_int.as_ref());
        let avl_sum = __purust_map_fold_entries(avl_int.as_ref(), 0_i64, |acc, k, v| acc + k.unwrap_int() + v.unwrap_int());
        assert_eq!(avl_sum, expected_sum, "Int map as_avl_cow mismatch at sz={sz}");
        let m_int_mut = __purust_map_insert_int(999999, mk_int(7), m_int);
        assert!(!__purust_map_member_int(999999, m_int_snap.as_ref()), "CoW snapshot mutated at sz={sz}");
        assert!(__purust_map_member_int(999999, m_int_mut.as_ref()));

        // 3b. Short (<=7B) String keys with generic values (FlatStr7 -> Node) and Int values (FlatStr7Int)
        let mut m_s7 = ${rc}::new(Map::Leaf);
        let mut lsm_int = __PurustLinearStringMap::<i64>::new();
        let mut expected_s_sum = 0_i64;
        for i in 0..sz {
            let ks = format!("k{i:02}");
            let v = (i as i64) + 10;
            m_s7 = __purust_map_insert_str(&ks, mk_int(v), m_s7);
            lsm_int.insert_str(&ks, v);
            expected_s_sum += v;
        }
        let m_s7_int = lsm_int.into_map_int();
        assert_eq!(__purust_map_fold_entries(m_s7.as_ref(), 0_i64, |a, _, v| a + v.unwrap_int()), expected_s_sum);
        assert_eq!(__purust_map_fold_entries(m_s7_int.as_ref(), 0_i64, |a, _, v| a + v.unwrap_int()), expected_s_sum);
        assert_eq!(__purust_map_fold_values_int(m_s7_int.as_ref(), 0_i64, |a, v| a + v), expected_s_sum);
        if sz > 0 {
            assert_eq!(__purust_map_lookup_str_ref("k00", m_s7.as_ref()).map(|v| v.unwrap_int()), Some(10));
            assert_eq!(__purust_map_lookup_str_cow("k00", m_s7_int.as_ref()).map(|v| v.unwrap_int()), Some(10));
        }

        // 3c. Mixed short + long (>7B) String keys (FlatStr -> Node) + adaptive __PurustRoStrHashMap
        let mut m_mix = ${rc}::new(Map::Leaf);
        for i in 0..sz {
            let ks = if i % 2 == 0 { format!("s{i:02}") } else { format!("long_string_key_{i:03}") };
            m_mix = __purust_map_insert_str(&ks, mk_int((i as i64) * 5 + 3), m_mix);
        }
        // Adaptive RoStrHashMap: first 10 lookups stay in zero-alloc lazy mode, next 35 cross threshold!
        let ro_mix = __PurustRoStrHashMap::from_map(m_mix.as_ref());
        let ro_s7i = __PurustRoStrHashMap::from_map(m_s7_int.as_ref());
        for round in 0..45usize {
            let idx = if sz == 0 { 0 } else { round % sz };
            let ks_mix = if idx % 2 == 0 { format!("s{idx:02}") } else { format!("long_string_key_{idx:03}") };
            let got_mix = ro_mix.get_cow(&ks_mix).map(|v| v.unwrap_int());
            let want_mix = if sz == 0 { None } else { Some((idx as i64) * 5 + 3) };
            assert_eq!(got_mix, want_mix, "RoStrHashMap mix mismatch sz={sz} round={round}");
            assert!(!ro_mix.contains_key("definitely_missing_key"));

            let ks_s7 = format!("k{idx:02}");
            let got_s7 = ro_s7i.get_cow(&ks_s7).map(|v| v.unwrap_int());
            let want_s7 = if sz == 0 { None } else { Some((idx as i64) + 10) };
            assert_eq!(got_s7, want_s7, "RoStrHashMap FlatStr7Int mismatch sz={sz} round={round}");
        }

        // 3d. Combine from any Map variant via __PurustLinearStringMap::combine_from_map
        let mut comb = __PurustLinearStringMap::<i64>::new();
        comb.combine_from_map(m_s7.as_ref(), &|a, b| a + b);
        comb.combine_from_map(m_s7_int.as_ref(), &|a, b| a + b);
        let comb_sum = comb.fold_values_sorted(0_i64, |a, &v| a + v);
        assert_eq!(comb_sum, expected_s_sum * 2, "combine_from_map mismatch at sz={sz}");

        // 3e. Tuple (Int, Int) keys (PairTree)
        let mut m_pair = ${rc}::new(Map::Leaf);
        let mut expected_pair_sum = 0_i64;
        for i in 0..sz {
            let k1 = (i as i64) / 4;
            let k2 = (i as i64) % 4;
            let v = (i as i64) + 100;
            m_pair = __purust_map_insert_pair((k1, k2), mk_int(v), m_pair);
            expected_pair_sum += v;
        }
        assert_eq!(__purust_map_fold_entries(m_pair.as_ref(), 0_i64, |a, _, v| a + v.unwrap_int()), expected_pair_sum);
        for map in [m_int_snap, m_pair, m_mix, m_s7, m_s7_int] {
            assert_eq!(CompilerGuardrails_size(map.clone()), sz as i64);
            assert_eq!(CompilerGuardrails_isEmpty(map.clone()), sz == 0);
            assert_eq!(CompilerGuardrails_sizePlusOne(map.clone()), sz as i64 + 1);
            assert_eq!(CompilerGuardrails_hasMany(map), sz > 1);
        }
    }

    // 4. Direct mutual LetRec (escaping + partial app), CAF, nested borrowed LetRec + shadowing
    // isEven(4, bonus=5): 4->(3,6)->(2,8)->(1,9)->(0,11) => 11 + sharedCaf.base(100) = 111
    assert_eq!(CompilerGuardrails_mutualEscape(4, 5), 111);
    // isEven(3, bonus=5): 3->(2,6)->(1,8)->(0,9)->isOdd(0,9)=9-10=-1 => -1 + 100 = 99
    assert_eq!(CompilerGuardrails_mutualEscape(3, 5), 99);
    // nestedBorrowShadow(sharedCaf, 3): 3 outer steps * (2 inner steps * 100) = 600
    assert_eq!(CompilerGuardrails_nestedBorrowShadow(CompilerGuardrails_sharedCaf(), 3), 600);
}
`;

  const dir = mkdtempSync(join(tmpdir(), `purust-guardrails-${threaded ? 'arc' : 'rc'}-${devMode ? 'dev' : 'rel'}-`));
  try {
    const rsPath = join(dir, 'main.rs');
    const binPath = join(dir, 'main');
    writeFileSync(rsPath, src);
    const rustcArgs = [
      '--edition=2021',
      ...(devMode ? ['-C', 'opt-level=0'] : ['-O']),
      '-C', 'overflow-checks=yes', '-A', 'warnings',
      ...(threaded ? ['--cfg', 'feature="threaded"'] : []),
      rsPath, '-o', binPath,
    ];
    const compile = spawnSync('rustc', rustcArgs, { encoding: 'utf8' });
    assert.equal(compile.status, 0, `rustc (threaded=${threaded}, dev=${devMode}) failed:\n${compile.stderr}`);
    const run = spawnSync(binPath, [], { encoding: 'utf8' });
    assert.equal(run.status, 0, `binary (threaded=${threaded}, dev=${devMode}) failed:\n${run.stderr}`);
  } finally {
    rmSync(dir, { recursive: true, force: true });
  }
}

test('compiler/runtime guardrails pass in Rc Release mode', () => buildAndRun(false, false));
test('compiler/runtime guardrails pass in Rc --dev mode', () => buildAndRun(false, true));
test('compiler/runtime guardrails pass in Arc (--threaded) Release mode', () => buildAndRun(true, false));
test('compiler/runtime guardrails pass in Arc (--threaded) --dev mode', () => buildAndRun(true, true));
