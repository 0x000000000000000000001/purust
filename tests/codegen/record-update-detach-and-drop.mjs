// Regression tests for hygienic nested record-update detaching, dead
// overwritten non-scalar field clearing before RHS evaluation, dead record
// literal reconstruction with same-named fields, and StackStr::cp_len,
// across Rc (single-threaded) and Arc (--threaded) modes and multiple types
// (String, Int, Number incl. NaN/-0.0/Inf, Boolean, Record, ADT, aliasing).
import assert from 'node:assert/strict';
import test from 'node:test';
import { mkdtempSync, writeFileSync, rmSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { spawnSync } from 'node:child_process';
import { fileURLToPath } from 'node:url';
import { codegenModuleWithOptions, codegenPrelude } from '../../output/Purust.CodeGen/index.js';
import { empty as emptyMap, fromFoldable as mapFromFoldable } from '../../output/Data.Map/index.js';
import { empty as emptySet, fromFoldable as setFromFoldable } from '../../output/Data.Set/index.js';
import { foldableArray } from '../../output/Data.Foldable/index.js';
import { ordString } from '../../output/Data.Ord/index.js';
import { Just, Nothing } from '../../output/Data.Maybe/index.js';
import { Tuple } from '../../output/Data.Tuple/index.js';
import {
  ADT, Any, Boolean as Bool, Func, Int, LitInt, LitRecord,
  Number as Num, Prop, Qualified, Record, Row,
} from '../../output/PureScript.Backend.Optimizer.CoreFn/index.js';
import {
  Abs, Accessor, App, CtorSaturated, GetProp, Lit, Local,
  Op2, OpAdd, OpIntNum, PrimOp, Typed, Update,
} from '../../output/PureScript.Backend.Optimizer.Syntax/index.js';
import { threadedPrelude, threadedRust } from '../../src/Purust/Threading.js';

const M = 'RecordDetachDrop';
const iTy = Int.value;
const nTy = Num.value;
const bTy = Bool.value;
const anyTy = Any.value;
const maybeTy = new ADT('Maybe', ['Data', 'Maybe', 'Maybe'], [anyTy]);
const fnAnyTy = new Func([anyTy], anyTy);

const innerRecTy = new Record(new Row([new Tuple('buffer', anyTy), new Tuple('tag', iTy)], Nothing.value));
const outerRecTy = new Record(new Row([new Tuple('buffer', innerRecTy), new Tuple('count', iTy)], Nothing.value));
const snapRecTy = new Record(new Row([
  new Tuple('buffer', anyTy),
  new Tuple('flag', bTy),
  new Tuple('snap', maybeTy),
  new Tuple('weight', nTy),
], Nothing.value));

const q = (name, mod = M) => new Qualified(mod === null ? Nothing.value : new Just(mod), name);
const typed = (t, e) => new Typed(t, e);
const p = (name, lvl) => new Tuple(new Just(name), lvl);
const loc = (t, name, lvl) => typed(t, new Local(new Just(name), lvl));
const litI = n => typed(iTy, new Lit(new LitInt(n)));
const binI = (op, a, b) => typed(iTy, new PrimOp(new Op2(new OpIntNum(op), a, b)));
const getProp = (fTy, base, k) => typed(fTy, new Accessor(base, new GetProp(k)));
const nothingVal = typed(maybeTy, new CtorSaturated(q('Nothing', 'Data.Maybe'), 'Sum', 'Maybe', 'Nothing', []));

// 1. Nested same-named record update:
//    st { count = st.count + 1, buffer = st.buffer { buffer = f (st.buffer.buffer) } }
const nestedUpdateTy = new Func([fnAnyTy, outerRecTy], outerRecTy);
const nestedUpdate = typed(nestedUpdateTy, new Abs([p('f', 0), p('st', 1)],
  typed(outerRecTy, new Update(loc(outerRecTy, 'st', 1), [
    new Prop('count', binI(OpAdd.value, getProp(iTy, loc(outerRecTy, 'st', 1), 'count'), litI(1))),
    new Prop('buffer', typed(innerRecTy, new Update(getProp(innerRecTy, loc(outerRecTy, 'st', 1), 'buffer'), [
      new Prop('buffer', typed(anyTy, new App(loc(fnAnyTy, 'f', 0), [
        getProp(anyTy, getProp(innerRecTy, loc(outerRecTy, 'st', 1), 'buffer'), 'buffer'),
      ]))),
    ]))),
  ]))));

// 2. Dead overwritten non-scalar field cleared before RHS evaluation:
//    st { snap = Nothing, buffer = f (st.buffer) }
const clearSnapTy = new Func([fnAnyTy, snapRecTy], snapRecTy);
const clearSnap = typed(clearSnapTy, new Abs([p('f', 0), p('st', 1)],
  typed(snapRecTy, new Update(loc(snapRecTy, 'st', 1), [
    new Prop('snap', nothingVal),
    new Prop('buffer', typed(anyTy, new App(loc(fnAnyTy, 'f', 0), [
      getProp(anyTy, loc(snapRecTy, 'st', 1), 'buffer'),
    ]))),
  ]))));

// 3. Dead record literal rebuild nested inside a same-named Update detach var:
//    st { buffer = { buffer: f (st.buffer.buffer), tag: st.buffer.tag + 1 } }
const nestedLitRebuildTy = new Func([fnAnyTy, outerRecTy], outerRecTy);
const nestedLitRebuild = typed(nestedLitRebuildTy, new Abs([p('f', 0), p('st', 1)],
  typed(outerRecTy, new Update(loc(outerRecTy, 'st', 1), [
    new Prop('buffer', typed(innerRecTy, new Lit(new LitRecord([
      new Prop('buffer', typed(anyTy, new App(loc(fnAnyTy, 'f', 0), [
        getProp(anyTy, getProp(innerRecTy, loc(outerRecTy, 'st', 1), 'buffer'), 'buffer'),
      ]))),
      new Prop('tag', binI(OpAdd.value, getProp(iTy, getProp(innerRecTy, loc(outerRecTy, 'st', 1), 'buffer'), 'tag'), litI(1))),
    ])))),
  ]))));

const arities = mapFromFoldable(ordString)(foldableArray)([
  new Tuple('Data_Maybe_Nothing', maybeTy),
  new Tuple('Data_Maybe_Just', new Func([anyTy], maybeTy)),
  new Tuple(`${M}_nestedUpdate`, nestedUpdateTy),
  new Tuple(`${M}_clearSnap`, clearSnapTy),
  new Tuple(`${M}_nestedLitRebuild`, nestedLitRebuildTy),
]);

const shapes = setFromFoldable(foldableArray)(ordString)([
  'buffer,tag',
  'buffer,count',
  'buffer,flag,snap,weight',
]);

const generated = codegenModuleWithOptions({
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
  foreign: emptyMap,
  dataDecls: [],
  bindings: [
    { recursive: false, bindings: [
      new Tuple('nestedUpdate', nestedUpdate),
      new Tuple('clearSnap', clearSnap),
      new Tuple('nestedLitRebuild', nestedLitRebuild),
    ] },
  ],
});

const runtime = fileURLToPath(new URL('../../runtime/perceus_ptr/src/lib.rs', import.meta.url));

test('structural codegen: hygienic nested detach and upfront dead-field clear', () => {
  assert.match(generated, /let mut __purust_upd_buffer_1\b/,
    'nested same-named record update must allocate a fresh detach variable instead of falling back to clone');
  assert.match(generated, /__rm\.snap = std::option::Option::None;\s*__rm\.buffer\.take\(\)\.unwrap\(\)/,
    'dead overwritten non-scalar field must be cleared before evaluating update RHS');
});

function buildAndRun(threaded) {
  const prelude = threaded ? threadedPrelude(codegenPrelude(shapes)) : codegenPrelude(shapes);
  const rc = threaded ? 'std::sync::Arc' : 'std::rc::Rc';
  const modBody = generated.replace(/^#!\[.*?\]\n/gm, '').replace(/^use purust_core::\*;\n/m, '').replace(/^use perceus_ptr::PerceusPtr;\n/m, '');
  const userMod = threaded ? threadedRust(modBody) : modBody;
  const src = `${prelude}
extern crate self as purust_core;
#[path = ${JSON.stringify(runtime)}] pub mod perceus_ptr;

#[allow(non_snake_case)]
pub mod Purs_Data_Maybe {
    use super::perceus_ptr;
    use super::purust_core;
    use super::purust_core::*;
    #[derive(Clone)]
    pub enum Maybe { Nothing, Just(Value) }
    impl Maybe {
        pub fn __purust_ctor_Nothing() -> ${rc}<Maybe> { ${rc}::new(Maybe::Nothing) }
    }
    impl purust_core::PurustFreeze for Maybe {
        fn freeze_immortal(&self) { if let Maybe::Just(v) = self { v.freeze_immortal(); } }
    }
    purust_core::purust_impl_adt!(Maybe);
}

#[allow(non_snake_case)]
pub mod Purs_${M} {
    use super::perceus_ptr;
    use super::purust_core;
    use super::purust_core::*;
    use super::Purs_Data_Maybe;
${userMod}
}

use Purs_Data_Maybe::Maybe;
use Purs_${M}::*;

fn mk_inner(buf: Value, tag: i64) -> Value {
    Record_buffer_tag::into_value(Record_buffer_tag {
        buffer: Some(buf),
        tag: Some(Value::Int(tag)),
        ..Default::default()
    })
}

fn mk_outer(buf: Value, tag: i64, count: i64) -> Value {
    Record_buffer_count::into_value(Record_buffer_count {
        buffer: Some(mk_inner(buf, tag)),
        count: Some(Value::Int(count)),
        ..Default::default()
    })
}

fn mk_snap(buf: Value, snap: Maybe, flag: bool, weight: f64) -> Value {
    Record_buffer_flag_snap_weight::into_value(Record_buffer_flag_snap_weight {
        buffer: Some(buf),
        flag: Some(Value::Bool(flag)),
        snap: Some(Value::box_shared(${rc}::new(snap))),
        weight: Some(Value::Number(weight)),
        ..Default::default()
    })
}

fn main() {
    // 1. Nested same-named String buffer update: in-place O(1) append when unaliased.
    let mut initial = String::with_capacity(4096);
    initial.push_str("0123456789abcdef_");
    let start_ptr = initial.as_ptr();
    let mut st = mk_outer(Value::SharedString(PursString::from_std_string(initial)), 1, 0);
    let append_x = Func1::Static(|v: Value| -> Value {
        Value::SharedString(v.into_purs_string().with_append(|sb| sb.push_str("ab")))
    });
    for _ in 0..1000 {
        st = ${M}_nestedUpdate(append_x.clone(), st);
    }
    let out_str = st.get_buffer().get_buffer().into_purs_string();
    assert_eq!(out_str.len(), 17 + 2000);
    assert_eq!(out_str.as_ptr(), start_ptr, "unique nested same-named String update must append in place without copying");
    assert_eq!(st.get_count().unwrap_int(), 1000);

    // 2. Aliasing safety for nested same-named update (outer alias + inner alias).
    let orig = mk_outer(Value::SharedString(PursString::from_str_slice("hello_world_012345")), 7, 10);
    let saved_outer = orig.clone();
    let updated = ${M}_nestedUpdate(append_x.clone(), orig);
    assert_eq!(saved_outer.get_buffer().get_buffer().unwrap_string_ref(), "hello_world_012345");
    assert_eq!(saved_outer.get_count().unwrap_int(), 10);
    assert_eq!(updated.get_buffer().get_buffer().unwrap_string_ref(), "hello_world_012345ab");
    assert_eq!(updated.get_count().unwrap_int(), 11);

    // 3. Dead overwritten non-scalar snap field cleared before RHS:
    //    snap holds a second ref to buffer; clearing snap first brings strong_count back to 1.
    let mut cap_str = String::with_capacity(1024);
    cap_str.push_str("snap_buffer_prefix_");
    let snap_ptr = cap_str.as_ptr();
    let shared_ps = PursString::from_std_string(cap_str);
    let shared_val = Value::SharedString(shared_ps);
    let st_snap = mk_snap(shared_val.clone(), Maybe::Just(shared_val), true, -0.0);
    let committed = ${M}_clearSnap(append_x.clone(), st_snap);
    let committed_ps = committed.get_buffer().into_purs_string();
    assert_eq!(committed_ps.as_str(), "snap_buffer_prefix_ab");
    assert_eq!(committed_ps.as_ptr(), snap_ptr, "clearing dead snap before RHS must restore strong_count == 1 for in-place append");
    assert!(matches!(committed.get_snap().unwrap_class::<Maybe>(), Maybe::Nothing));
    assert!(committed.get_flag().unwrap_bool());
    let w = committed.get_weight().unwrap_number();
    assert!(w == 0.0 && w.is_sign_negative(), "-0.0 sign bit must be preserved");

    // 4. Aliasing safety when outer record is shared across clearSnap:
    //    original snapshot and buffer must stay intact.
    let ps2 = PursString::from_str_slice("aliased_snapshot_012345");
    let v2 = Value::SharedString(ps2);
    let st_aliased = mk_snap(v2.clone(), Maybe::Just(v2), false, f64::NAN);
    let st_keep = st_aliased.clone();
    let st_next = ${M}_clearSnap(append_x.clone(), st_aliased);
    assert_eq!(st_next.get_buffer().unwrap_string_ref(), "aliased_snapshot_012345ab");
    assert!(matches!(st_next.get_snap().unwrap_class::<Maybe>(), Maybe::Nothing));
    assert_eq!(st_keep.get_buffer().unwrap_string_ref(), "aliased_snapshot_012345");
    match st_keep.get_snap().unwrap_class::<Maybe>() {
        Maybe::Just(s) => assert_eq!(s.unwrap_string_ref(), "aliased_snapshot_012345"),
        Maybe::Nothing => panic!("aliased outer record lost its snap field"),
    }
    assert!(st_keep.get_weight().unwrap_number().is_nan());

    // 5. Multi-type payloads (Int bounds, Number non-assoc/Inf/-0.0/NaN, Boolean, Record, ADT).
    let st_int = mk_outer(Value::Int(i32::MAX as i64), 1, 0);
    let inc_wrap = Func1::Static(|v: Value| Value::Int((v.into_int() as i32).wrapping_add(1) as i64));
    let st_int_out = ${M}_nestedUpdate(inc_wrap, st_int);
    assert_eq!(st_int_out.get_buffer().get_buffer().unwrap_int(), i32::MIN as i64);

    let st_num = mk_outer(Value::Number(0.1 + 0.2), 2, 0);
    let add_03 = Func1::Static(|v: Value| Value::Number(v.into_number() + 0.3));
    let st_num_out = ${M}_nestedUpdate(add_03, st_num);
    assert_eq!(st_num_out.get_buffer().get_buffer().unwrap_number().to_bits(), ((0.1_f64 + 0.2_f64) + 0.3_f64).to_bits());

    let st_inf = mk_snap(Value::Bool(true), Maybe::Nothing, true, f64::NEG_INFINITY);
    let flip_b = Func1::Static(|v: Value| Value::Bool(!v.into_bool()));
    let st_inf_out = ${M}_clearSnap(flip_b, st_inf);
    assert!(!st_inf_out.get_buffer().unwrap_bool());
    assert_eq!(st_inf_out.get_weight().unwrap_number(), f64::NEG_INFINITY);

    // 6. Nested dead record-literal rebuild with same-named field (LocalLitEmit).
    let mut cap_lit = String::with_capacity(512);
    cap_lit.push_str("lit_rebuild_prefix_");
    let lit_ptr = cap_lit.as_ptr();
    let st_lit = mk_outer(Value::SharedString(PursString::from_std_string(cap_lit)), 41, 0);
    let st_lit_out = ${M}_nestedLitRebuild(append_x, st_lit);
    let lit_ps = st_lit_out.get_buffer().get_buffer().into_purs_string();
    assert_eq!(lit_ps.as_str(), "lit_rebuild_prefix_ab");
    assert_eq!(lit_ps.as_ptr(), lit_ptr, "dead record literal rebuild inside same-named detach must keep strong_count == 1");
    assert_eq!(st_lit_out.get_buffer().get_tag().unwrap_int(), 42);

    // 7. StackStr::cp_len across inline ASCII, inline UTF-8 (with surrogate pair), and heap spillover.
    let mut ss = StackStr::<16>::new();
    assert_eq!(ss.cp_len(), 0);
    ss.push_str("hello");
    assert_eq!(ss.cp_len(), 5);
    assert_eq!(ss.cu_len(), 5);
    let u1 = purust_string_from_utf8("é🙂");
    ss.push_str(&u1);
    assert_eq!(ss.cp_len(), 7);
    assert_eq!(ss.cu_len(), 8);
    let u2 = purust_string_from_utf8("0123456789abcdef😀");
    ss.push_str(&u2);
    assert_eq!(ss.cp_len(), 24);
    assert_eq!(ss.cu_len(), 26);
}
`;

  const dir = mkdtempSync(join(tmpdir(), `purust-rec-detach-${threaded ? 'arc' : 'rc'}-`));
  try {
    const rsPath = join(dir, 'main.rs');
    const binPath = join(dir, 'main');
    writeFileSync(rsPath, src, 'utf8');
    const rustcArgs = ['--edition=2021', '-O', ...(threaded ? ['--cfg', 'feature="threaded"'] : []), rsPath, '-o', binPath];
    const comp = spawnSync('rustc', rustcArgs, { encoding: 'utf8' });
    assert.equal(comp.status, 0, `rustc failed (${threaded ? 'Arc' : 'Rc'}):\n${comp.stderr}`);
    const run = spawnSync(binPath, [], { encoding: 'utf8' });
    assert.equal(run.status, 0, `binary failed (${threaded ? 'Arc' : 'Rc'}):\n${run.stdout}\n${run.stderr}`);
  } finally {
    rmSync(dir, { recursive: true, force: true });
  }
}

test('hygienic nested record detach, dead-field drop, and StackStr::cp_len execute cleanly in Rc mode', () => buildAndRun(false));
test('hygienic nested record detach, dead-field drop, and StackStr::cp_len execute cleanly in Arc (--threaded) mode', () => buildAndRun(true));
