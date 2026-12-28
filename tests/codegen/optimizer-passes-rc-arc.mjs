// Generalized regression tests for optimizer and runtime passes under both
// Rc (single-threaded) and Arc (--threaded) modes:
// - Loop-invariant Foreign.Object lock hoisting (hoistedForeignObjVars),
//   SharedRecord::lock_indexed / RecordFields::get_indexed, and borrowed scalar unwrap_int
// - PerceusPtr::make_mut / make_mut_slow unique in-place mutation vs shared CoW clone
// - empty_array() singleton sharing and purust_array_snoc / purust_array_snoc_slow CoW
// - StrCharTemplate, SmallStr, and InlineStrArray (ASCII, >7B fallback, UTF-8)
// - PairIntFlat (__PurustPairMap, insert, rekey, min/max, B-tree promotion, negative keys)
// - CowMapMinMax (__purust_map_pop_min_int, __purust_map_pop_max_int, pop_min/max_pair CoW)
// - __purust_map_fold_entries_str sorted borrowed-&str fold
// - Nullary ADT singleton sharing and wrapSTWorkerLockBlock label disambiguation
import assert from 'node:assert/strict';
import test from 'node:test';
import { mkdtempSync, writeFileSync, rmSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { spawnSync } from 'node:child_process';
import { fileURLToPath } from 'node:url';
import { codegenModuleWithLayouts, codegenPreludeWithRenamesAndLayouts } from '../../output/Purust.CodeGen/index.js';
import { emitMapRuntimeHelpers } from '../../output/Purust.MapIntrinsics/index.js';
import { wrapSTWorkerLockBlock } from '../../output/Purust.CodeGen.Array.Analysis/index.js';
import { STRetBoxed } from '../../output/Purust.CodeGen.Types/index.js';
import { empty as emptyMap, fromFoldable as mapFromFoldable } from '../../output/Data.Map/index.js';
import { empty as emptySet, singleton as setSingleton } from '../../output/Data.Set/index.js';
import { foldableArray } from '../../output/Data.Foldable/index.js';
import { ordString } from '../../output/Data.Ord/index.js';
import { Just, Nothing } from '../../output/Data.Maybe/index.js';
import { Tuple } from '../../output/Data.Tuple/index.js';
import {
  ADT, Any, Array as ArrTy, Boolean as Bool, Func, Int, LitInt, LitString,
  Prop, Qualified, Record as RecTy, Row, String as Str,
} from '../../output/PureScript.Backend.Optimizer.CoreFn/index.js';
import {
  Abs, Accessor, App, Branch, CtorSaturated, Fail, GetCtorField, GetProp, Let, Lit, Local, Op1, Op2, OpAdd,
  OpEq, OpIntNum, OpIntOrd, OpIsTag, OpStringAppend, OpSubtract, Pair, PrimOp, Typed, UncurriedApp, Update, Var,
} from '../../output/PureScript.Backend.Optimizer.Syntax/index.js';
import { SumType } from '../../output/PureScript.Backend.Optimizer.CoreFn/index.js';
import { threadedPrelude, threadedRust } from '../../src/Purust/Threading.js';

const M = 'OptimizerPassesRcArc';
const iTy = Int.value;
const bTy = Bool.value;
const sTy = Str.value;
const anyTy = Any.value;
const maybeIntTy = new ADT('Maybe', ['Data', 'Maybe', 'Maybe'], [iTy]);
const foIntTy = new ADT('Object', ['Foreign', 'Object', 'Object'], [iTy]);
const exprAdtTy = new ADT('Expr', [M, 'Expr'], []);

const q = (name, mod = M) => new Qualified(mod === null ? Nothing.value : new Just(mod), name);
const typed = (t, e) => new Typed(t, e);
const p = (name, lvl) => new Tuple(new Just(name), lvl);
const loc = (t, name, lvl) => typed(t, new Local(new Just(name), lvl));
const litI = n => typed(iTy, new Lit(new LitInt(n)));
const litS = s => typed(sTy, new Lit(new LitString(s)));
const addI = (a, b) => typed(iTy, new PrimOp(new Op2(new OpIntNum(OpAdd.value), a, b)));
const subI = (a, b) => typed(iTy, new PrimOp(new Op2(new OpIntNum(OpSubtract.value), a, b)));
const appS = (a, b) => typed(sTy, new PrimOp(new Op2(OpStringAppend.value, a, b)));
const eqI = (a, b) => typed(bTy, new PrimOp(new Op2(new OpIntOrd(OpEq.value), a, b)));
const isTag = (mod, ctor, a) => typed(bTy, new PrimOp(new Op1(new OpIsTag(q(ctor, mod)), a)));
const failExpr = new Fail('Pattern match failed');
const recAbcTy = new RecTy(new Row([new Tuple('a', sTy), new Tuple('b', iTy), new Tuple('c', iTy)], Nothing.value));
const getPropI = (base, k) => typed(iTy, new Accessor(base, new GetProp(k)));
const getPropS = (base, k) => typed(sTy, new Accessor(base, new GetProp(k)));

// 1. Loop-invariant Foreign.Object lookup inside FoldArray with scalar Int unwrap
const sumFoDirectStep = typed(new Func([iTy, sTy], iTy), new Abs([p('acc', 10), p('k', 11)],
  typed(iTy, new Let(
    new Just('hit'), 12,
    typed(maybeIntTy, new UncurriedApp(
      new Var(q('_lookup', 'Foreign.Object')),
      [
        new Var(q('Nothing', 'Data.Maybe')),
        new Var(q('Just', 'Data.Maybe')),
        loc(sTy, 'k', 11),
        loc(foIntTy, 'tbl', 0),
      ],
    )),
    typed(iTy, new Branch(
      [
        new Pair(
          isTag('Data.Maybe', 'Just', loc(maybeIntTy, 'hit', 12)),
          addI(
            loc(iTy, 'acc', 10),
            typed(iTy, new Accessor(
              loc(maybeIntTy, 'hit', 12),
              new GetCtorField(q('Just', 'Data.Maybe'), SumType.value, 'Maybe', 'Just', 'value0', 0),
            )),
          ),
        ),
      ],
      loc(iTy, 'acc', 10),
    )),
  ))));

const sumForeignObjTy = new Func([foIntTy, new ArrTy(sTy)], iTy);
const sumForeignObj = typed(sumForeignObjTy, new Abs([p('tbl', 0), p('keys', 1)],
  typed(iTy, new UncurriedApp(
    new Var(q('foldlArray', 'Data.Foldable')),
    [sumFoDirectStep, litI(0), loc(new ArrTy(sTy), 'keys', 1)],
  ))));

// 2. Nullary ADT singleton sharing + payload constructor
const mkExprTy = new Func([iTy], exprAdtTy);
const mkExprClean = typed(mkExprTy, new Abs([p('tag', 0)],
  typed(exprAdtTy, new Branch(
    [
      new Pair(
        eqI(loc(iTy, 'tag', 0), litI(0)),
        typed(exprAdtTy, new CtorSaturated(q('Zero'), SumType.value, 'Expr', 'Zero', [])),
      ),
      new Pair(
        eqI(loc(iTy, 'tag', 0), litI(1)),
        typed(exprAdtTy, new CtorSaturated(q('One'), SumType.value, 'Expr', 'One', [])),
      ),
    ],
    typed(exprAdtTy, new CtorSaturated(q('Val'), SumType.value, 'Expr', 'Val', [
      new Tuple('value0', loc(iTy, 'tag', 0)),
    ])),
  ))));

const evalExprTy = new Func([exprAdtTy], iTy);
const evalExpr = typed(evalExprTy, new Abs([p('e', 0)],
  typed(iTy, new Branch(
    [
      new Pair(isTag(M, 'Zero', loc(exprAdtTy, 'e', 0)), litI(0)),
      new Pair(isTag(M, 'One', loc(exprAdtTy, 'e', 0)), litI(1)),
      new Pair(
        isTag(M, 'Val', loc(exprAdtTy, 'e', 0)),
        typed(iTy, new Accessor(
          loc(exprAdtTy, 'e', 0),
          new GetCtorField(q('Val'), SumType.value, 'Expr', 'Val', 'value0', 0),
        )),
      ),
    ],
    failExpr,
  ))));

// 3. String template concat
const fmtTagTy = new Func([sTy], sTy);
const fmtTag = typed(fmtTagTy, new Abs([p('mid', 0)],
  appS(litS('pre:'), appS(loc(sTy, 'mid', 0), litS(':suf')))));

// 4. TcoRecordParam stack-returned closed-record companion (__rec_val)
const stepRecTy = new Func([iTy, recAbcTy], recAbcTy);
const stepRec = typed(stepRecTy, new Abs([p('n', 0)],
  typed(new Func([recAbcTy], recAbcTy), new Abs([p('r', 1)],
    typed(recAbcTy, new Branch(
      [new Pair(eqI(loc(iTy, 'n', 0), litI(0)), loc(recAbcTy, 'r', 1))],
      typed(recAbcTy, new App(
        new Var(q('stepRec')),
        [
          subI(loc(iTy, 'n', 0), litI(1)),
          typed(recAbcTy, new Update(loc(recAbcTy, 'r', 1), [
            new Prop('b', addI(getPropI(loc(recAbcTy, 'r', 1), 'b'), litI(1))),
            new Prop('c', addI(getPropI(loc(recAbcTy, 'r', 1), 'c'), litI(2))),
          ])),
        ],
      )),
    ))))));

const useStepRecTy = new Func([iTy, recAbcTy], iTy);
const useStepRec = typed(useStepRecTy, new Abs([p('n', 0), p('r', 1)],
  typed(iTy, new Let(
    new Just('r2'), 2,
    typed(recAbcTy, new App(new Var(q('stepRec')), [loc(iTy, 'n', 0), loc(recAbcTy, 'r', 1)])),
    addI(
      addI(getPropI(loc(recAbcTy, 'r2', 2), 'b'), getPropI(loc(recAbcTy, 'r2', 2), 'c')),
      getPropI(loc(recAbcTy, 'r', 1), 'b'),
    ),
  ))));

const arities = mapFromFoldable(ordString)(foldableArray)([
  new Tuple('Data_Maybe_Nothing', maybeIntTy),
  new Tuple('Data_Maybe_Just', new Func([anyTy], maybeIntTy)),
  new Tuple(`${M}_Zero`, exprAdtTy),
  new Tuple(`${M}_One`, exprAdtTy),
  new Tuple(`${M}_Val`, new Func([iTy], exprAdtTy)),
  new Tuple(`${M}_sumForeignObj`, sumForeignObjTy),
  new Tuple(`${M}_mkExpr`, mkExprTy),
  new Tuple(`${M}_evalExpr`, evalExprTy),
  new Tuple(`${M}_fmtTag`, fmtTagTy),
  new Tuple(`${M}_stepRec`, stepRecTy),
  new Tuple(`${M}_useStepRec`, useStepRecTy),
]);

const knownShapes = setSingleton('a,b,c');
const generated = codegenModuleWithLayouts(emptyMap)({
  threaded: false,
  moduleValues: emptySet,
  moduleExports: emptySet,
  fieldRenames: emptyMap,
  knownRecordShapes: knownShapes,
  jsonSchemas: false,
  jsonLayouts: false,
  jsonArrays: false,
  uncurriedFns: emptySet,
  externalStrBorrowFns: emptyMap,
})(emptyMap)(arities)(emptyMap)(
  {
    name: M,
    dataDecls: [
      {
        name: 'Expr',
        vars: [],
        constructors: [
          { name: 'Zero', fields: [] },
          { name: 'One', fields: [] },
          { name: 'Val', fields: [iTy] },
        ],
      },
    ],
    classDecls: [],
  },
)({
  name: M,
  dataTypes: emptyMap,
  foreign: emptyMap,
  bindings: [
    {
      recursive: true,
      bindings: [
        new Tuple('stepRec', stepRec),
      ],
    },
    {
      recursive: false,
      bindings: [
        new Tuple('sumForeignObj', sumForeignObj),
        new Tuple('mkExpr', mkExprClean),
        new Tuple('evalExpr', evalExpr),
        new Tuple('fmtTag', fmtTag),
        new Tuple('useStepRec', useStepRec),
      ],
    },
  ],
});
const runtime = fileURLToPath(new URL('../../runtime/perceus_ptr/src/lib.rs', import.meta.url));

test('hoisted Foreign.Object lock, get_indexed, and ST label disambiguation codegen checks', () => {
  assert.match(generated, /\.lock_indexed\(\)/,
    'sumForeignObj must hoist SharedRecord::lock_indexed() outside the FoldArray loop');
  assert.match(generated, /__fo_ref\.get_indexed\(/,
    'sumForeignObj must query the hoisted guard via get_indexed');
  assert.match(generated, /\.unwrap_int\(\)/,
    'sumForeignObj must unwrap borrowed &Value directly via unwrap_int() without cloning Value');

  assert.match(generated, /fn OptimizerPassesRcArc_stepRec__rec_val\([^)]*\) -> \(i64, i64\)/,
    'TcoRecordParam all-param-exit function must emit a scalar-delta __rec_val companion');
  assert.match(generated, /let \(mut __purust_rf_purs_local_\d+_b, mut __purust_rf_purs_local_\d+_c\): \(i64, i64\) = OptimizerPassesRcArc_stepRec__rec_val\(/,
    'Let caller must destructure scalar-delta __rec_val directly into registers with borrowed record argument');

  // Verify nested wrapSTWorkerLockBlock disambiguates labels cleanly
  const inner = wrapSTWorkerLockBlock(emptyMap)(emptyMap)(emptySet)(emptyMap)(M)('inner_w')(STRetBoxed.value)([])([])([])('()');
  const outer = wrapSTWorkerLockBlock(emptyMap)(emptyMap)(emptySet)(emptyMap)(M)('inner_w')(STRetBoxed.value)([])([])([])(inner);
  assert.match(outer, /'__purust_st_wblk_0:/, 'inner label must be emitted');
  assert.match(outer, /'__purust_st_wblk_0_n:/, 'outer nested label must be disambiguated with _n');
});

function buildAndRun(threaded) {
  const preludeRaw = codegenPreludeWithRenamesAndLayouts(emptyMap)(emptyMap)(['a,b,c']);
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
use Purs_Data_Ord::*;

#[allow(non_snake_case)]
mod Purs_Foreign_Object {
    pub type Object = purust_core::SharedRecord;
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

fn main() {
    // 1. PerceusPtr::make_mut (unique in-place vs shared CoW via make_mut_slow)
    let mut p_unique = perceus_ptr::PerceusPtr::new(vec![1_i64, 2, 3]);
    let addr_before = (&*p_unique) as *const Vec<i64>;
    perceus_ptr::PerceusPtr::make_mut(&mut p_unique).push(4);
    let addr_after = (&*p_unique) as *const Vec<i64>;
    assert_eq!(addr_before, addr_after, "unique PerceusPtr must mutate in place");
    assert_eq!(&*p_unique, &[1, 2, 3, 4]);

    let p_shared = p_unique.clone();
    perceus_ptr::PerceusPtr::make_mut(&mut p_unique).push(5);
    assert_eq!(&*p_shared, &[1, 2, 3, 4], "shared clone must stay untouched");
    assert_eq!(&*p_unique, &[1, 2, 3, 4, 5], "CoW mutation must update mutated handle");

    // 2. empty_array() singleton sharing + purust_array_snoc / purust_array_snoc_slow
    let e0 = empty_array();
    let e1 = empty_array();
    assert_eq!(e0.array_len(), 0);
    let a1 = purust_array_snoc(e0, mk_int(10));
    assert_eq!(e1.array_len(), 0, "empty_array singleton must remain immutable");
    let a2 = purust_array_snoc(a1, mk_int(20));
    let a2_copy = a2.clone();
    // Heterogeneous snoc triggers slow widening path with CoW
    let a3 = purust_array_snoc(a2, mk_string("widened"));
    assert_eq!(a2_copy.array_len(), 2);
    assert_eq!(a3.array_len(), 3);
    assert_eq!(a3.array_get_opt(2).unwrap().unwrap_string_ref(), "widened");

    // 3. StrCharTemplate, SmallStr, and InlineStrArray (ASCII, >7B, UTF-8)
    let tmpl = StrCharTemplate::new("k_", "_z");
    let pk = tmpl.pack_char('a');
    let sm = SmallStr::from_packed7_or_str(pk, "k_a_z");
    assert_eq!(sm.as_str(), "k_a_z");
    let sm_long = SmallStr::from_str("longer_than_seven_bytes_🚀");
    assert_eq!(sm_long.as_str(), "longer_than_seven_bytes_🚀");
    let mut isa = InlineStrArray::new();
    isa.push_str("alpha");
    isa.push_str("héllo");
    isa.push_str("omega_0123456789");
    assert_eq!(isa.len(), 3);
    assert_eq!(isa.get_str(0), Some("alpha"));
    assert_eq!(isa.get_str(1), Some("héllo"));
    assert_eq!(isa.get_str(2), Some("omega_0123456789"));
    let v_isa = isa.into_value();
    let isa2 = InlineStrArray::from_value(v_isa);
    assert_eq!(isa2.get_str(1), Some("héllo"));

    // 4. SharedRecord::lock_indexed + RecordFields::get_indexed + hoisted Foreign.Object loop
    let mut rf_small = RecordFields::new();
    rf_small.insert_str("a", mk_int(10));
    rf_small.insert_str("b", mk_int(25));
    let obj_small = ${rc}::new(SharedRecord::from_fields(rf_small));
    let keys_small = mk_array(vec![mk_string("a"), mk_string("missing"), mk_string("b"), mk_string("a")]);
    assert_eq!(OptimizerPassesRcArc_sumForeignObj(obj_small.clone(), keys_small), 45);

    let mut rf_big = RecordFields::new();
    for i in 0..32_i64 {
        rf_big.insert(format!("k{i}"), mk_int(i * 3));
    }
    let obj_big = ${rc}::new(SharedRecord::from_fields(rf_big));
    {
        let g = obj_big.lock_indexed();
        assert_eq!(g.get_indexed("k15").unwrap().unwrap_int(), 45);
        assert!(g.get_indexed("nope").is_none());
    }
    // Mutate after index build and confirm lock_indexed reflects updated entry
    obj_big.insert("k15".to_owned(), mk_int(100));
    let keys_big = mk_array(vec![mk_string("k0"), mk_string("k15"), mk_string("k31"), mk_string("missing")]);
    assert_eq!(OptimizerPassesRcArc_sumForeignObj(obj_big, keys_big), 0 + 100 + 93);

    // 5. PairIntFlat (__PurustPairMap): flat ops, negative keys, rekey, B-tree promotion
    let mut pm = Purs_Data_Map_Internal::__PurustPairMap::new();
    for i in -20..40_i64 {
        pm.insert((i, i * 2), mk_int(i + 100));
    }
    assert_eq!(pm.len(), 60);
    assert_eq!(pm.get_cow(&(-20, -40)).unwrap().unwrap_int(), 80);
    assert_eq!(pm.find_min_cow().unwrap().0, (-20, -40));
    assert_eq!(pm.find_max_cow().unwrap().0, (39, 78));
    pm.rekey((5, 10), (5, 11), mk_int(555));
    assert!(!pm.contains_key((5, 10)));
    assert_eq!(pm.get_cow(&(5, 11)).unwrap().unwrap_int(), 555);
    let min_popped = pm.pop_min().unwrap();
    assert_eq!(min_popped.0, (-20, -40));
    let max_popped = pm.pop_max().unwrap();
    assert_eq!(max_popped.0, (39, 78));
    assert_eq!(pm.len(), 58);

    // 6. CowMapMinMax CoW persistence + __purust_map_fold_entries_str
    let mut m_int = ${rc}::new(Purs_Data_Map_Internal::Map::Leaf);
    for k in [30_i64, 10, 20, 5, 40] {
        m_int = Purs_Data_Map_Internal::__purust_map_insert_int(k, mk_int(k * 10), m_int);
    }
    let m_int_snap = m_int.clone();
    let (m_after_min, popped_min) = Purs_Data_Map_Internal::__purust_map_pop_min_int(m_int);
    assert_eq!(popped_min.unwrap().0, 5);
    let (_, popped_max) = Purs_Data_Map_Internal::__purust_map_pop_max_int(m_after_min);
    assert_eq!(popped_max.unwrap().0, 40);
    // Snapshot still contains 5 and 40
    assert_eq!(Purs_Data_Map_Internal::__purust_map_pop_min_int(m_int_snap).1.unwrap().0, 5);

    let mut m_str = ${rc}::new(Purs_Data_Map_Internal::Map::Leaf);
    for (k, v) in [("zeta", 3), ("alpha", 1), ("héllo", 2)] {
        m_str = Purs_Data_Map_Internal::__purust_map_insert_str(k, mk_int(v), m_str);
    }
    let folded: Vec<(String, i64)> = Purs_Data_Map_Internal::__purust_map_fold_entries_str(
        m_str.as_ref(),
        Vec::new(),
        |mut acc, k, v| { acc.push((k.to_owned(), v.unwrap_int())); acc },
    );
    assert_eq!(folded, vec![
        ("alpha".to_owned(), 1),
        ("héllo".to_owned(), 2),
        ("zeta".to_owned(), 3),
    ]);

    // 7. Nullary ADT singleton sharing + payload evaluation + string template
    let z0 = OptimizerPassesRcArc_mkExpr(0);
    let z1 = OptimizerPassesRcArc_mkExpr(0);
    let o0 = OptimizerPassesRcArc_mkExpr(1);
    let v7 = OptimizerPassesRcArc_mkExpr(7);
    assert_eq!(OptimizerPassesRcArc_evalExpr(z0), 0);
    assert_eq!(OptimizerPassesRcArc_evalExpr(z1), 0);
    assert_eq!(OptimizerPassesRcArc_evalExpr(o0), 1);
    assert_eq!(OptimizerPassesRcArc_evalExpr(v7), 7);
    assert_eq!(OptimizerPassesRcArc_fmtTag("core".into()), "pre:core:suf");

    // 8. PairIntFlat FlatVal (non-Int payloads, alter_in_place_opt, rekey, pop_min/max, >128 B-tree promotion)
    let mut pmv = Purs_Data_Map_Internal::__PurustPairMap::new();
    for i in 0..80_i64 {
        let key = (i % 8, i / 8);
        pmv.alter_in_place_opt(key, |old| match old {
            None => (Some(mk_string(&format!("v{i}"))), ()),
            Some(_) => (Some(mk_string("dup")), ()),
        });
    }
    assert!(matches!(pmv, Purs_Data_Map_Internal::__PurustPairMap::FlatVal(_)));
    assert_eq!(pmv.len(), 80);
    assert_eq!(pmv.get_cow(&(3, 2)).unwrap().unwrap_string_ref(), "v19");
    pmv.alter_in_place_opt((3, 2), |old| {
        assert_eq!(old.unwrap().unwrap_string_ref(), "v19");
        (Some(mk_string("updated")), ())
    });
    assert_eq!(pmv.get_cow(&(3, 2)).unwrap().unwrap_string_ref(), "updated");
    pmv.rekey((3, 2), (9, 9), mk_string("rekeyed"));
    assert!(!pmv.contains_key((3, 2)));
    assert_eq!(pmv.get_cow(&(9, 9)).unwrap().unwrap_string_ref(), "rekeyed");
    pmv.map_values_mut(&mut |v| mk_string(&format!("m:{}", v.unwrap_string_ref())));
    assert_eq!(pmv.get_cow(&(9, 9)).unwrap().unwrap_string_ref(), "m:rekeyed");
    let popped_min_v = pmv.pop_min().unwrap();
    assert_eq!(popped_min_v.0, (0, 0));
    let popped_max_v = pmv.pop_max().unwrap();
    assert_eq!(popped_max_v.0, (9, 9));
    // Grow past __PURUST_PAIR_FLAT_VAL_MAX (128) to exercise B-tree promotion
    for i in 0..150_i64 {
        pmv.insert((100, i), mk_string(&format!("big{i}")));
    }
    assert!(matches!(pmv, Purs_Data_Map_Internal::__PurustPairMap::Tree(_)));
    assert_eq!(pmv.get_cow(&(100, 149)).unwrap().unwrap_string_ref(), "big149");
    assert_eq!(pmv.get_cow(&(1, 0)).unwrap().unwrap_string_ref(), "m:v1");

    // 9. TcoRecordParam __rec_val stack return with shared input record
    let orig_rec = purust_core::Record_a_b_c::into_value(Record_a_b_c {
        a: Some(mk_string("tag")),
        b: Some(mk_int(20)),
        c: Some(mk_int(30)),
    });
    let rec_sum = OptimizerPassesRcArc_useStepRec(5, orig_rec.clone());
    // r2 = { a: "tag", b: 25, c: 40 }, orig.b = 20 => 25 + 40 + 20 = 85
    assert_eq!(rec_sum, 85);
    assert_eq!(orig_rec.get_a().unwrap_string_ref(), "tag");
    assert_eq!(orig_rec.get_b().unwrap_int(), 20, "original shared record must remain unmodified");
}
`;

  const dir = mkdtempSync(join(tmpdir(), `purust-opt-passes-${threaded ? 'arc' : 'rc'}-`));
  try {
    const rsPath = join(dir, 'main.rs');
    const binPath = join(dir, 'main');
    writeFileSync(rsPath, src);
    const rustcArgs = [
      '--edition=2021', '-O', '-A', 'warnings', '-D', 'shadowing_label',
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

test('optimizer and runtime passes execute cleanly in Rc mode', () => {
  buildAndRun(false);
});

test('optimizer and runtime passes execute cleanly in Arc (--threaded) mode', () => {
  buildAndRun(true);
});
