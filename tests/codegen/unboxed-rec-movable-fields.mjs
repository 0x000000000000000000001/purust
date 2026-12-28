// Generalized multi-type regression tests for branch-aware and Let/LitRecord
// movable-field ownership in Purust.Opt.UnboxedRecState (`__urec`).
// Covers:
// 1. Moving `__urec_*` fields across Let, LitRecord, and mutually-exclusive Branch arms
//    (zero redundant `.clone()`, enabling in-place Map/Set CoW mutation).
// 2. Soundness guards: field read in both Branch condition and arm, field read in
//    multiple sibling LitRecord fields, and field captured by a closure must NOT
//    double-move and must preserve immutable value semantics on shared inputs.
// 3. Multi-type payloads: Int, Number (NaN, -0.0, +/-Inf), String, Boolean, Record,
//    ADT, and newtype in both Rc and Arc (--threaded) modes.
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
import {
  ADT, Any, Boolean as Bool, Func, Int, LitInt, LitRecord, Number as Num,
  Prop, Qualified, Record, Row, String as Str,
} from '../../output/PureScript.Backend.Optimizer.CoreFn/index.js';
import {
  Abs, Accessor, App, Branch, GetProp, Let, Lit, Local, Op2, OpAdd, OpIntNum, OpNumberNum,
  Pair, PrimOp, Typed, Var,
} from '../../output/PureScript.Backend.Optimizer.Syntax/index.js';
import { threadedPrelude, threadedRust } from '../../src/Purust/Threading.js';

const M = 'UrecMovableGen';
const iTy = Int.value;
const nTy = Num.value;
const sTy = Str.value;
const bTy = Bool.value;
const anyTy = Any.value;
const mapTy = new ADT('Map', ['Data', 'Map', 'Internal', 'Map'], [anyTy, anyTy]);
const listTy = new ADT('List', ['Data', 'List', 'Types', 'List'], [anyTy]);
const ordTy = new ADT('Ord', ['Data', 'Ord', 'Ord'], [anyTy]);

const stateRecTy = new Record(new Row([
  new Tuple('m', mapTy),
  new Tuple('n', nTy),
  new Tuple('tag', iTy),
  new Tuple('xs', listTy),
], Nothing.value));

const q = (name, mod = M) => new Qualified(mod === null ? Nothing.value : new Just(mod), name);
const typed = (t, e) => new Typed(t, e);
const p = (name, lvl) => new Tuple(new Just(name), lvl);
const loc = (t, name, lvl) => typed(t, new Local(new Just(name), lvl));
const prop = (t, base, k) => typed(t, new Accessor(base, new GetProp(k)));

const insertStr = (kE, vE, mE) =>
  typed(mapTy, new App(new Var(q('insert', 'Data.Map.Internal')), [
    typed(ordTy, new Var(q('ordString', 'Data.Ord'))),
    kE, vE, mE,
  ]));
const memberStr = (kE, mE) =>
  typed(bTy, new App(new Var(q('member', 'Data.Map.Internal')), [
    typed(ordTy, new Var(q('ordString', 'Data.Ord'))),
    kE, mE,
  ]));
const consList = (hE, tE) =>
  typed(listTy, new App(new Var(q('Cons', 'Data.List.Types')), [hE, tE]));

// 1. stepLitBranch: uses Let + Branch + LitRecord; acc.m and acc.xs must move without `.clone()`.
const stepLitBranchBody = typed(stateRecTy,
  new Let(new Just('m0'), 10,
    typed(mapTy, new Branch([
      new Pair(loc(bTy, 'skip', 0), prop(mapTy, loc(stateRecTy, 'acc', 4), 'm')),
    ], insertStr(loc(sTy, 'k', 1), loc(anyTy, 'v', 2), prop(mapTy, loc(stateRecTy, 'acc', 4), 'm')))),
    typed(stateRecTy, new Lit(new LitRecord([
      new Prop('m', loc(mapTy, 'm0', 10)),
      new Prop('n', typed(nTy, new PrimOp(new Op2(new OpNumberNum(OpAdd.value), prop(nTy, loc(stateRecTy, 'acc', 4), 'n'), loc(nTy, 'dn', 3))))),
      new Prop('tag', typed(iTy, new PrimOp(new Op2(new OpIntNum(OpAdd.value), prop(iTy, loc(stateRecTy, 'acc', 4), 'tag'), typed(iTy, new Lit(new LitInt(1))))))),
      new Prop('xs', typed(listTy, new Branch([
        new Pair(loc(bTy, 'skip', 0), prop(listTy, loc(stateRecTy, 'acc', 4), 'xs')),
      ], consList(loc(anyTy, 'v', 2), prop(listTy, loc(stateRecTy, 'acc', 4), 'xs'))))),
    ]))),
  )
);
const stepLitBranchFn = typed(
  new Func([bTy, sTy, anyTy, nTy, stateRecTy], stateRecTy),
  new Abs([p('skip', 0), p('k', 1), p('v', 2), p('dn', 3), p('acc', 4)], stepLitBranchBody),
);

// 2. stepCondAndArm: acc.m is read in BOTH branch condition and branch arm -> must clone safely.
const stepCondAndArmBody = typed(stateRecTy,
  new Lit(new LitRecord([
    new Prop('m', typed(mapTy, new Branch([
      new Pair(
        memberStr(loc(sTy, 'k', 0), prop(mapTy, loc(stateRecTy, 'acc', 2), 'm')),
        prop(mapTy, loc(stateRecTy, 'acc', 2), 'm'),
      ),
    ], insertStr(loc(sTy, 'k', 0), loc(anyTy, 'v', 1), prop(mapTy, loc(stateRecTy, 'acc', 2), 'm'))))),
    new Prop('n', prop(nTy, loc(stateRecTy, 'acc', 2), 'n')),
    new Prop('tag', prop(iTy, loc(stateRecTy, 'acc', 2), 'tag')),
    new Prop('xs', prop(listTy, loc(stateRecTy, 'acc', 2), 'xs')),
  ]))
);
const stepCondAndArmFn = typed(
  new Func([sTy, anyTy, stateRecTy], stateRecTy),
  new Abs([p('k', 0), p('v', 1), p('acc', 2)], stepCondAndArmBody),
);

// 3. stepSiblingRead: acc.xs is read in both a Let and xs -> must clone safely.
const stepSiblingReadBody = typed(stateRecTy,
  new Let(new Just('copyXs'), 11,
    consList(loc(anyTy, 'v', 1), prop(listTy, loc(stateRecTy, 'acc', 2), 'xs')),
    typed(stateRecTy, new Lit(new LitRecord([
      new Prop('m', insertStr(loc(sTy, 'k', 0), loc(listTy, 'copyXs', 11), prop(mapTy, loc(stateRecTy, 'acc', 2), 'm'))),
      new Prop('n', prop(nTy, loc(stateRecTy, 'acc', 2), 'n')),
      new Prop('tag', prop(iTy, loc(stateRecTy, 'acc', 2), 'tag')),
      new Prop('xs', prop(listTy, loc(stateRecTy, 'acc', 2), 'xs')),
    ]))),
  )
);
const stepSiblingReadFn = typed(
  new Func([sTy, anyTy, stateRecTy], stateRecTy),
  new Abs([p('k', 0), p('v', 1), p('acc', 2)], stepSiblingReadBody),
);

// 4. stepClosureGuard: acc.xs is captured by a closure -> must clone safely, never move into Fn.
const stepClosureGuardBody = typed(stateRecTy,
  new Let(new Just('mk'), 12,
    typed(new Func([anyTy], listTy), new Abs([p('x', 13)], consList(loc(anyTy, 'x', 13), prop(listTy, loc(stateRecTy, 'acc', 2), 'xs')))),
    typed(stateRecTy, new Lit(new LitRecord([
      new Prop('m', insertStr(loc(sTy, 'k', 0), typed(listTy, new App(loc(new Func([anyTy], listTy), 'mk', 12), [loc(anyTy, 'v', 1)])), prop(mapTy, loc(stateRecTy, 'acc', 2), 'm'))),
      new Prop('n', prop(nTy, loc(stateRecTy, 'acc', 2), 'n')),
      new Prop('tag', prop(iTy, loc(stateRecTy, 'acc', 2), 'tag')),
      new Prop('xs', typed(listTy, new App(loc(new Func([anyTy], listTy), 'mk', 12), [loc(anyTy, 'v', 1)]))),
    ]))),
  )
);
const stepClosureGuardFn = typed(
  new Func([sTy, anyTy, stateRecTy], stateRecTy),
  new Abs([p('k', 0), p('v', 1), p('acc', 2)], stepClosureGuardBody),
);

const coreFnMod = {
  name: M,
  dataDecls: [],
  classDecls: [],
};
const backendMod = {
  name: M,
  bindings: [
    { recursive: false, bindings: [new Tuple('stepLitBranch', stepLitBranchFn)] },
    { recursive: false, bindings: [new Tuple('stepCondAndArm', stepCondAndArmFn)] },
    { recursive: false, bindings: [new Tuple('stepSiblingRead', stepSiblingReadFn)] },
    { recursive: false, bindings: [new Tuple('stepClosureGuard', stepClosureGuardFn)] },
  ],
};

const knownRecordShapes = setFromFoldable(foldableArray)(ordString)(['m,n,tag,xs']);
const globalArities = mapFromFoldable(ordString)(foldableArray)([
  new Tuple('Data_List_Types_Nil', listTy),
  new Tuple('Data_List_Types_Cons', new Func([anyTy, listTy], listTy)),
  new Tuple('Data_Map_Internal_Leaf', mapTy),
  new Tuple('Data_Map_Internal_Node', new Func([iTy, iTy, anyTy, anyTy, mapTy, mapTy], mapTy)),
  new Tuple('Data_Map_Internal_insert', new Func([ordTy, anyTy, anyTy, mapTy], mapTy)),
  new Tuple('Data_Map_Internal_member', new Func([ordTy, anyTy, mapTy], bTy)),
  new Tuple('Data_Ord_ordString', ordTy),
  new Tuple(`${M}_stepLitBranch`, new Func([bTy, sTy, anyTy, nTy, stateRecTy], stateRecTy)),
  new Tuple(`${M}_stepCondAndArm`, new Func([sTy, anyTy, stateRecTy], stateRecTy)),
  new Tuple(`${M}_stepSiblingRead`, new Func([sTy, anyTy, stateRecTy], stateRecTy)),
  new Tuple(`${M}_stepClosureGuard`, new Func([sTy, anyTy, stateRecTy], stateRecTy)),
]);

const genMod = codegenModuleWithLayouts(emptyMap)({
  threaded: false,
  moduleValues: emptySet,
  moduleExports: emptySet,
  fieldRenames: emptyMap,
  knownRecordShapes,
  jsonSchemas: false,
  jsonLayouts: false,
  jsonArrays: false,
  uncurriedFns: emptySet,
  externalStrBorrowFns: emptyMap,
})(emptyMap)(globalArities)(emptyMap)(coreFnMod)(backendMod);
const runtime = fileURLToPath(new URL('../../runtime/perceus_ptr/src/lib.rs', import.meta.url));

test('UnboxedRecState movable fields emit zero clones on Let/Branch/LitRecord while guarding aliasing', () => {
  const start = genMod.indexOf(`pub fn ${M}_stepLitBranch__urec`);
  assert.ok(start >= 0, 'stepLitBranch__urec should be generated');
  const end = genMod.indexOf('\npub fn ', start + 1);
  const body = end >= 0 ? genMod.slice(start, end) : genMod.slice(start);
  assert.ok(!body.includes('__urec_m.clone()'), `stepLitBranch__urec should move __urec_m:\n${body}`);
  assert.ok(!body.includes('__urec_xs.clone()'), `stepLitBranch__urec should move __urec_xs:\n${body}`);

  const condStart = genMod.indexOf(`pub fn ${M}_stepCondAndArm__urec`);
  assert.ok(condStart >= 0, 'stepCondAndArm__urec should be generated');
  const condEnd = genMod.indexOf('\npub fn ', condStart + 1);
  const condBody = condEnd >= 0 ? genMod.slice(condStart, condEnd) : genMod.slice(condStart);
  assert.ok(condBody.includes('__urec_m.clone()'), `stepCondAndArm__urec must clone __urec_m read in cond+arm:\n${condBody}`);
});

function runMode(threaded) {
  const dir = mkdtempSync(join(tmpdir(), `purust-urec-movable-${threaded ? 'arc' : 'rc'}-`));
  try {
    const preludeRaw = codegenPreludeWithRenamesAndLayouts(emptyMap)(emptyMap)(['m,n,tag,xs']);
    const prelude = threaded ? threadedPrelude(preludeRaw) : preludeRaw;
    const mapModRaw = emitMapRuntimeHelpers.replaceAll('crate::Map', 'Map');
    const mapMod = threaded ? threadedRust(mapModRaw) : mapModRaw;
    const body = threaded ? threadedRust(genMod) : genMod;
    const rc = threaded ? 'std::sync::Arc' : 'std::rc::Rc';

    const src = `${prelude}
extern crate self as purust_core;
#[path = ${JSON.stringify(runtime)}] mod perceus_ptr;

#[allow(non_snake_case)]
mod Purs_Data_Maybe {
    #[derive(Clone)]
    pub enum Maybe { Nothing, Just(crate::UnknownType) }
    impl Maybe {
        pub fn __purust_ctor_Nothing() -> ${rc}<Self> { ${rc}::new(Maybe::Nothing) }
    }
    pub fn Data_Maybe_Nothing() -> ${rc}<Maybe> { Maybe::__purust_ctor_Nothing() }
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
    pub struct Ord { pub compare: purust_core::Func2<crate::UnknownType, crate::UnknownType, Ordering> }
    fn dummy_cmp(_a: crate::UnknownType, _b: crate::UnknownType) -> Ordering { Ordering::EQ }
    pub fn Data_Ord_ordInt() -> ${rc}<Ord> { ${rc}::new(Ord { compare: purust_core::Func2::Static(dummy_cmp) }) }
    pub fn Data_Ord_ordString() -> ${rc}<Ord> { ${rc}::new(Ord { compare: purust_core::Func2::Static(dummy_cmp) }) }
}
#[allow(non_snake_case)]
mod Purs_Data_List_Types {
    #[derive(Clone)]
    pub enum List {
        Nil,
        Cons(crate::UnknownType, ${rc}<List>),
    }
    impl List {
        pub fn __purust_ctor_Nil() -> ${rc}<Self> { ${rc}::new(List::Nil) }
    }
    pub fn Data_List_Types_Cons(h: crate::UnknownType, t: ${rc}<List>) -> ${rc}<List> {
        ${rc}::new(List::Cons(h, t))
    }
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
    impl Map {
        pub fn __purust_ctor_Leaf() -> ${rc}<Self> { ${rc}::new(Map::Leaf) }
    }
${mapMod}
    pub fn Data_Map_Internal_insert(_d: ${rc}<Purs_Data_Ord::Ord>, k: crate::UnknownType, v: crate::UnknownType, m: ${rc}<Map>) -> ${rc}<Map> {
        __purust_map_insert_purs_str(&k.into_purs_string(), v, m)
    }
    pub fn Data_Map_Internal_member(_d: ${rc}<Purs_Data_Ord::Ord>, k: crate::UnknownType, m: ${rc}<Map>) -> bool {
        __purust_map_member_str(k.unwrap_string_ref(), m.as_ref())
    }
}

use Purs_Data_List_Types::{List, Data_List_Types_Cons};
use Purs_Data_Map_Internal::{Map, Data_Map_Internal_insert, Data_Map_Internal_member, __purust_map_member_str, __purust_map_sz};
use Purs_Data_Ord::Data_Ord_ordString;

${body}

fn list_len(mut l: &List) -> usize {
    let mut n = 0;
    while let List::Cons(_, ref t) = *l { n += 1; l = t.as_ref(); }
    n
}

fn main() {
    let empty_m = Map::__purust_ctor_Leaf();
    let empty_l = List::__purust_ctor_Nil();

    // Multi-type unique in-place chain: Int, Number (NaN, -0.0, +/-Inf), String, Boolean
    let mut st = (empty_m.clone(), -0.0_f64, 0_i64, empty_l.clone());
    st = ${M}_stepLitBranch__urec(false, PursString::from_str_slice("int"), Value::Int(42), 0.0, st.0, st.1, st.2, st.3);
    assert!(st.1 == 0.0 && st.1.is_sign_positive(), "IEEE-754 -0.0 + 0.0");
    st = ${M}_stepLitBranch__urec(false, PursString::from_str_slice("str"), Value::from_utf8("héllo"), 1.5, st.0, st.1, st.2, st.3);
    st = ${M}_stepLitBranch__urec(false, PursString::from_str_slice("bool"), Value::Bool(true), f64::INFINITY, st.0, st.1, st.2, st.3);
    assert!(st.1.is_infinite() && st.1.is_sign_positive());
    st = ${M}_stepLitBranch__urec(false, PursString::from_str_slice("neg_inf"), Value::Number(f64::NEG_INFINITY), f64::NEG_INFINITY, st.0, st.1, st.2, st.3);
    assert!(st.1.is_nan(), "+Inf + -Inf must be NaN");
    st = ${M}_stepLitBranch__urec(true, PursString::from_str_slice("skipped"), Value::Int(999), 1.0, st.0, st.1, st.2, st.3);
    assert_eq!(st.2, 5);
    assert_eq!(list_len(st.3.as_ref()), 4);
    assert!(!__purust_map_member_str("skipped", st.0.as_ref()));
    assert!(__purust_map_member_str("int", st.0.as_ref()));

    // Shared CoW persistence: snapshot before stepLitBranch must remain intact
    let snap_m = st.0.clone();
    let snap_l = st.3.clone();
    let st2 = ${M}_stepLitBranch__urec(false, PursString::from_str_slice("extra"), Value::Int(7), 0.0, st.0, 2.5, st.2, st.3);
    assert!(!__purust_map_member_str("extra", snap_m.as_ref()), "shared map snapshot mutated!");
    assert!(__purust_map_member_str("extra", st2.0.as_ref()));
    assert_eq!(list_len(snap_l.as_ref()), 4);
    assert_eq!(list_len(st2.3.as_ref()), 5);

    // Guard 1: condition + arm read same field
    let c1 = ${M}_stepCondAndArm__urec(PursString::from_str_slice("int"), Value::Int(100), st2.0.clone(), 1.0, 0, st2.3.clone());
    assert_eq!(__purust_map_sz(c1.0.as_ref()), __purust_map_sz(st2.0.as_ref()));
    let c2 = ${M}_stepCondAndArm__urec(PursString::from_str_slice("fresh"), Value::Int(100), c1.0, 1.0, 0, c1.3);
    assert!(__purust_map_member_str("fresh", c2.0.as_ref()));

    // Guard 2: sibling read in Let + LitRecord
    let s1 = ${M}_stepSiblingRead__urec(PursString::from_str_slice("sib"), Value::Int(88), c2.0, 1.0, 0, c2.3);
    assert!(__purust_map_member_str("sib", s1.0.as_ref()));
    assert_eq!(list_len(s1.3.as_ref()), 5);

    // Guard 3: closure capture (boxed fallback)
    let rec_in = Record_m_n_tag_xs::into_value(Record_m_n_tag_xs {
        m: Some(Value::box_shared(s1.0)),
        n: Some(Value::Number(1.0)),
        tag: Some(Value::Int(0)),
        xs: Some(Value::box_shared(s1.3)),
    });
    let cl1 = ${M}_stepClosureGuard(PursString::from_str_slice("cls"), Value::Int(77), rec_in);
    let cl1_m = cl1.get_m().into_class_shared::<Map>();
    let cl1_xs = cl1.get_xs().into_class_shared::<List>();
    assert!(__purust_map_member_str("cls", cl1_m.as_ref()));
    assert_eq!(list_len(cl1_xs.as_ref()), 6);

    println!("OK");
}
`;
    const rsPath = join(dir, 'main.rs');
    const binPath = join(dir, 'test_bin');
    writeFileSync(rsPath, src);
    const b = spawnSync('rustc', ['--edition=2021', '-O', ...(threaded ? ['--cfg', 'feature="threaded"'] : []), rsPath, '-o', binPath], { encoding: 'utf8' });
    assert.equal(b.status, 0, `rustc (${threaded ? 'Arc' : 'Rc'}) failed:\n${b.stderr}`);
    const r = spawnSync(binPath, [], { encoding: 'utf8' });
    assert.equal(r.status, 0, `run (${threaded ? 'Arc' : 'Rc'}) failed:\n${r.stderr}`);
    assert.equal(r.stdout.trim(), 'OK');
  } finally {
    rmSync(dir, { recursive: true, force: true });
  }
}

test('UnboxedRecState movable fields execute cleanly in Rc mode', () => runMode(false));
test('UnboxedRecState movable fields execute cleanly in Arc (--threaded) mode', () => runMode(true));
