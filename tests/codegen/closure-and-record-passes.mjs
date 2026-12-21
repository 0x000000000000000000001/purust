// Generalized regression tests for branch collapse, record TCO, array fold,
// effect discard, and runtime formatting/comparison helpers
// under both Rc (single-threaded) and Arc (--threaded) modes:
// - Exhaustive 3-way & 2-way OpIntOrd branch collapse (min, max, 3-way compare, 2-way complement)
// - Native i32 narrowing in TCO loops with record Updates (wrap-around + out-of-i32 fallback)
// - FoldArray Maybe-latch early-exit + loop-invariant Any->Int unwrap hoisting (incl. empty-array safety)
// - SharedRecord::filter_map_entries (order, array-index keys, UTF-8/long keys)
// - Runtime helpers: purust_show_number_len (bit-exact vs purust_show_number_into incl. 2^47/2^51 boundary),
//   purust_show_string_into (LUT, numeric control + \& disambiguation, UTF-8, >4096B chunk boundary at idx 2047),
//   purust_slice_eq_i64, purust_str_count_prefix, purust_concat_string_slice, purust_decode_code_point_bytes.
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
  ADT, Any, Array as ArrTy, Boolean as Bool, Func, Int, LitInt,
  Prop, Qualified, Record, Row, Unit,
} from '../../output/PureScript.Backend.Optimizer.CoreFn/index.js';
import {
  Abs, Accessor, App, Branch, CtorSaturated, EffectBind, EffectPure, Fail, GetProp, Lit, Local,
  Op1, Op2, OpAdd, OpBooleanAnd, OpEq, OpGt, OpGte, OpIntBitXor, OpIntNum,
  OpIntOrd, OpIsTag, OpLt, OpMultiply, OpSubtract, Pair, PrimOp, Typed, UncurriedApp,
  Update, Var,
} from '../../output/PureScript.Backend.Optimizer.Syntax/index.js';
import { threadedPrelude, threadedRust } from '../../src/Purust/Threading.js';

const M = 'ClosureRecordPasses';
const iTy = Int.value;
const bTy = Bool.value;
const uTy = Unit.value;
const anyTy = Any.value;
const effUnitTy = new ADT('Effect', ['Effect', 'Effect'], [uTy]);
const maybeTy = new ADT('Maybe', ['Data', 'Maybe', 'Maybe'], [anyTy]);
const intArrTy = new ArrTy(iTy);
const stepRecTy = new Record(new Row([new Tuple('a', iTy), new Tuple('b', iTy)], Nothing.value));

const q = (name, mod = M) => new Qualified(mod === null ? Nothing.value : new Just(mod), name);
const typed = (t, e) => new Typed(t, e);
const p = (name, lvl) => new Tuple(new Just(name), lvl);
const loc = (t, name, lvl) => typed(t, new Local(new Just(name), lvl));
const litI = n => typed(iTy, new Lit(new LitInt(n)));
const binI = (op, a, b) => typed(iTy, new PrimOp(new Op2(new OpIntNum(op), a, b)));
const xorI = (a, b) => typed(iTy, new PrimOp(new Op2(OpIntBitXor.value, a, b)));
const ordI = (op, a, b) => typed(bTy, new PrimOp(new Op2(new OpIntOrd(op), a, b)));
const andB = (a, b) => typed(bTy, new PrimOp(new Op2(OpBooleanAnd.value, a, b)));
const isTagMod = (mod, ctor, a) => typed(bTy, new PrimOp(new Op1(new OpIsTag(q(ctor, mod)), a)));
const getProp = (fTy, base, k) => typed(fTy, new Accessor(base, new GetProp(k)));
const failExpr = new Fail('Pattern match failed');

// 1a. Exhaustive 3-way OpIntOrd min: (< -> x, == -> x, > -> y, Fail)
const minInt3Way = typed(new Func([iTy, iTy], iTy), new Abs([p('x', 0), p('y', 1)],
  typed(iTy, new Branch([
    new Pair(ordI(OpLt.value, loc(iTy, 'x', 0), loc(iTy, 'y', 1)), loc(iTy, 'x', 0)),
    new Pair(ordI(OpEq.value, loc(iTy, 'x', 0), loc(iTy, 'y', 1)), loc(iTy, 'x', 0)),
    new Pair(ordI(OpGt.value, loc(iTy, 'x', 0), loc(iTy, 'y', 1)), loc(iTy, 'y', 1)),
  ], failExpr))));

// 1b. Exhaustive 3-way OpIntOrd max with 1+expr arms: (< -> 1+y, == -> 1+x, > -> 1+x, Fail)
const maxPlus1 = typed(new Func([iTy, iTy], iTy), new Abs([p('x', 0), p('y', 1)],
  typed(iTy, new Branch([
    new Pair(ordI(OpLt.value, loc(iTy, 'x', 0), loc(iTy, 'y', 1)), binI(OpAdd.value, litI(1), loc(iTy, 'y', 1))),
    new Pair(ordI(OpEq.value, loc(iTy, 'x', 0), loc(iTy, 'y', 1)), binI(OpAdd.value, litI(1), loc(iTy, 'x', 0))),
    new Pair(ordI(OpGt.value, loc(iTy, 'x', 0), loc(iTy, 'y', 1)), binI(OpAdd.value, litI(1), loc(iTy, 'x', 0))),
  ], failExpr))));

// 1c. Exhaustive 3-way OpIntOrd distinct arms: (< -> -1, == -> 0, > -> 1, Fail)
const cmpSign = typed(new Func([iTy, iTy], iTy), new Abs([p('x', 0), p('y', 1)],
  typed(iTy, new Branch([
    new Pair(ordI(OpLt.value, loc(iTy, 'x', 0), loc(iTy, 'y', 1)), litI(-1)),
    new Pair(ordI(OpEq.value, loc(iTy, 'x', 0), loc(iTy, 'y', 1)), litI(0)),
    new Pair(ordI(OpGt.value, loc(iTy, 'x', 0), loc(iTy, 'y', 1)), litI(1)),
  ], failExpr))));

// 1d. Exhaustive 2-way OpIntOrd complement: (< -> 10, >= -> 20, Fail)
const cmp2Way = typed(new Func([iTy, iTy], iTy), new Abs([p('x', 0), p('y', 1)],
  typed(iTy, new Branch([
    new Pair(ordI(OpLt.value, loc(iTy, 'x', 0), loc(iTy, 'y', 1)), litI(10)),
    new Pair(ordI(OpGte.value, loc(iTy, 'x', 0), loc(iTy, 'y', 1)), litI(20)),
  ], failExpr))));

// 2. Record Update TCO loop with Int32 narrowing (a' = a + b, b' = b ^ 7)
const recStepTy = new Func([iTy, stepRecTy], stepRecTy);
const recStep = typed(recStepTy, new Abs([p('n', 0), p('r', 1)],
  typed(stepRecTy, new Branch([new Pair(ordI(OpEq.value, loc(iTy, 'n', 0), litI(0)), loc(stepRecTy, 'r', 1))],
    typed(stepRecTy, new App(new Var(q('recStep')), [
      binI(OpSubtract.value, loc(iTy, 'n', 0), litI(1)),
      typed(stepRecTy, new Update(loc(stepRecTy, 'r', 1), [
        new Prop('a', binI(OpAdd.value, getProp(iTy, loc(stepRecTy, 'r', 1), 'a'), getProp(iTy, loc(stepRecTy, 'r', 1), 'b'))),
        new Prop('b', xorI(getProp(iTy, loc(stepRecTy, 'r', 1), 'b'), litI(7))),
      ])),
    ]))))));

// 3. FoldArray Maybe-latch short-circuit + loop-invariant Any->Int unwrap hoisting
const nothingVal = typed(maybeTy, new CtorSaturated(q('Nothing', 'Data.Maybe'), 'Sum', 'Maybe', 'Nothing', []));
const justVal = v => typed(maybeTy, new CtorSaturated(q('Just', 'Data.Maybe'), 'Sum', 'Maybe', 'Just', [new Tuple('value0', v)]));
const foldFn = typed(new Func([maybeTy, iTy], maybeTy), new Abs([p('acc', 10), p('el', 11)],
  typed(maybeTy, new Branch([
    new Pair(
      andB(isTagMod('Data.Maybe', 'Nothing', loc(maybeTy, 'acc', 10)), ordI(OpEq.value, loc(iTy, 'el', 11), loc(anyTy, 'target', 0))),
      justVal(loc(iTy, 'el', 11)),
    ),
  ], loc(maybeTy, 'acc', 10)))));
const findTargetTy = new Func([anyTy, intArrTy], maybeTy);
const findTarget = typed(findTargetTy, new Abs([p('target', 0), p('arr', 1)],
  typed(maybeTy, new UncurriedApp(
    new Var(q('foldlArray', 'Data.Foldable')),
    [foldFn, nothingVal, loc(intArrTy, 'arr', 1)],
  ))));

// 4. Discarded scalar EffectBind avoids Value::Unit boxing + drop_in_place<Value>
const unitVal = typed(uTy, new Var(q('unit', 'Data.Unit')));
const discardEffTy = new Func([iTy], effUnitTy);
const discardEff = typed(discardEffTy, new Abs([p('x', 0)],
  typed(effUnitTy, new EffectBind(
    new Just('unused'), 1,
    typed(effUnitTy, new EffectPure(unitVal)),
    typed(effUnitTy, new EffectPure(unitVal)),
  ))));

// 5. Large literal OpIntNum OpMultiply emits exact inline f64 multiply
const mulLargeLitTy = new Func([iTy], iTy);
const mulLargeLit = typed(mulLargeLitTy, new Abs([p('x', 0)],
  binI(OpMultiply.value, loc(iTy, 'x', 0), litI(16777619))));

const arities = mapFromFoldable(ordString)(foldableArray)([
  new Tuple('Data_Maybe_Nothing', maybeTy),
  new Tuple('Data_Maybe_Just', new Func([anyTy], maybeTy)),
  new Tuple('Data_Unit_unit', uTy),
  new Tuple(`${M}_minInt3Way`, new Func([iTy, iTy], iTy)),
  new Tuple(`${M}_maxPlus1`, new Func([iTy, iTy], iTy)),
  new Tuple(`${M}_cmpSign`, new Func([iTy, iTy], iTy)),
  new Tuple(`${M}_cmp2Way`, new Func([iTy, iTy], iTy)),
  new Tuple(`${M}_recStep`, recStepTy),
  new Tuple(`${M}_findTarget`, findTargetTy),
  new Tuple(`${M}_discardEff`, discardEffTy),
  new Tuple(`${M}_mulLargeLit`, mulLargeLitTy),
]);

const shapes = setFromFoldable(foldableArray)(ordString)(['a,b']);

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
      new Tuple('minInt3Way', minInt3Way),
      new Tuple('maxPlus1', maxPlus1),
      new Tuple('cmpSign', cmpSign),
      new Tuple('cmp2Way', cmp2Way),
      new Tuple('findTarget', findTarget),
      new Tuple('discardEff', discardEff),
      new Tuple('mulLargeLit', mulLargeLit),
    ] },
    { recursive: true, bindings: [new Tuple('recStep', recStep)] },
  ],
});

const runtime = fileURLToPath(new URL('../../runtime/perceus_ptr/src/lib.rs', import.meta.url));

test('closure, record, and branch optimization structural codegen assertions', () => {
  // 1. Exhaustive OpIntOrd collapse eliminates Fail/unimplemented!() and folds min/max into 1 comparison
  assert.doesNotMatch(generated, /unimplemented!\(\)/, 'Exhaustive OpIntOrd branches must eliminate Fail default');
  assert.match(generated, /<= /, 'minInt3Way must collapse < and == into <=');

  // 2. Record Update TCO loop uses native i32 loop variables
  assert.match(generated, /let mut purs_local_\d+: i32 =/, 'recStep must narrow loop Int vars to i32');

  // 3. FoldArray Maybe-latch + invariant Any->Int unwrap hoist
  assert.match(generated, /__fl_found: std::option::Option<i64>/, 'findTarget must emit Option<i64> Maybe-latch');
  assert.match(generated, /if !__fl_ints\.is_empty\(\) \{\s+let mut purs_local_0: i64 = \(purs_local_0\)\.unwrap_int\(\);/,
    'findTarget must hoist Any->Int unwrap once inside !is_empty() guard');
  assert.match(generated, /break;/, 'findTarget must short-circuit with break');

  // 4. Discarded scalar EffectBind uses `let _ =` instead of `drop(crate::mk_unit(...))`
  assert.match(generated, /let _ = .*Data_Unit_unit\(\);/, 'discardEff must discard Unit without boxing Value::Unit');

  // 5. In-place scalar record field mutation + inline exact f64 mul for large literals
  assert.match(generated, /purust_core::Value::Int\(ref mut __sf\)/, 'recStep must mutate Int record fields in place');
  assert.match(generated, /as i32 as f64\) \* \(\((?:\/\*[^*]*\*\/)?16777619\) as i32 as f64\)/, 'mulLargeLit must lower large literal mul inline');
});

function buildAndRun(threaded) {
  const prelude = threaded ? threadedPrelude(codegenPrelude(shapes)) : codegenPrelude(shapes);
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
#[inline(always)]
fn Data_Unit_unit() {}

${body}

fn main() {
    // 1. Exhaustive OpIntOrd branch collapse
    let vals = [i32::MIN as i64, -100, -1, 0, 1, 100, i32::MAX as i64, 5_000_000_000, -5_000_000_000];
    for &x in &vals {
        for &y in &vals {
            assert_eq!(ClosureRecordPasses_minInt3Way(x, y), x.min(y), "min({}, {})", x, y);
            let exp_max = ((1_i32).wrapping_add(x.max(y) as i32)) as i64;
            assert_eq!(ClosureRecordPasses_maxPlus1(x, y), exp_max, "maxPlus1({}, {})", x, y);
            let exp_sgn = if x < y { -1 } else if x == y { 0 } else { 1 };
            assert_eq!(ClosureRecordPasses_cmpSign(x, y), exp_sgn, "cmpSign({}, {})", x, y);
            assert_eq!(ClosureRecordPasses_cmp2Way(x, y), if x < y { 10 } else { 20 }, "cmp2Way({}, {})", x, y);
        }
    }

    // 2. Record Update TCO loop with i32 narrowing (both normal wrap-around and out-of-i32 fallback)
    for (n, a0, b0) in [(0_i64, 10_i64, 20_i64), (1, i32::MAX as i64, 1), (50, 123456, -789), (5, 2_147_483_648_i64, 3)] {
        let r0 = Record_a_b::into_value(Record_a_b {
            a: Some(mk_int(a0)),
            b: Some(mk_int(b0)),
        });
        let out = ClosureRecordPasses_recStep(n, r0);
        let (mut ea, mut eb) = (a0, b0);
        for _ in 0..n {
            let na = ((ea as i32).wrapping_add(eb as i32)) as i64;
            let nb = ((eb as i32) ^ 7_i32) as i64;
            ea = na;
            eb = nb;
        }
        assert_eq!(out.__purust_borrow_a().unwrap_int(), ea, "recStep a ({}, {}, {})", n, a0, b0);
        assert_eq!(out.__purust_borrow_b().unwrap_int(), eb, "recStep b ({}, {}, {})", n, a0, b0);
    }

    // 3. FoldArray Maybe-latch + invariant Any->Int hoist (incl. empty array safety with non-Int target!)
    let empty_arr = mk_int_array(vec![]);
    let res_empty = ClosureRecordPasses_findTarget(Value::Unit, empty_arr);
    assert!(matches!(res_empty.as_ref(), Purs_Data_Maybe::Maybe::Nothing));

    let ints_arr = mk_int_array((1..=1000).collect());
    let res_hit = ClosureRecordPasses_findTarget(mk_int(777), ints_arr.clone());
    match res_hit.as_ref() {
        Purs_Data_Maybe::Maybe::Just(v) => assert_eq!(v.unwrap_int(), 777),
        _ => panic!("expected Just(777)"),
    }
    let res_miss = ClosureRecordPasses_findTarget(mk_int(-5), ints_arr);
    assert!(matches!(res_miss.as_ref(), Purs_Data_Maybe::Maybe::Nothing));

    let boxed_arr = mk_array(vec![mk_int(10), mk_int(20), mk_int(30)]);
    let res_boxed = ClosureRecordPasses_findTarget(mk_int(20), boxed_arr);
    match res_boxed.as_ref() {
        Purs_Data_Maybe::Maybe::Just(v) => assert_eq!(v.unwrap_int(), 20),
        _ => panic!("expected Just(20)"),
    }

    // 4. SharedRecord::filter_map_entries (normal + array-index ordering + long/UTF-8 keys)
    let sr = SharedRecord::from_entries(vec![
        ("b".to_string(), mk_int(2)),
        ("10".to_string(), mk_int(10)),
        ("2".to_string(), mk_int(3)),
        ("a_very_long_key_exceeding_22_bytes_inline".to_string(), mk_int(4)),
        ("clé_éà".to_string(), mk_int(5)),
    ]);
    let fm = sr.filter_map_entries(|_k, v| {
        let m = v.unwrap_int() * 3 + 1;
        if (m & 1) == 0 { Some(mk_int(m)) } else { None }
    });
    // Array indices sort numerically first ("2", "10"), then insertion order for non-indices ("clé_éà")
    // Values: b=2->7(drop), 10->31(drop), 2->10(keep), long=4->13(drop), clé=5->16(keep)
    let ents: Vec<(String, i64)> = fm.entries().into_iter().map(|(k, v)| (k, v.unwrap_int())).collect();
    assert_eq!(ents, vec![("2".to_string(), 10), ("clé_éà".to_string(), 16)]);

    // 5. purust_show_number_len bit-exact vs purust_show_number_into
    let nums: &[f64] = &[
        f64::NAN, f64::INFINITY, f64::NEG_INFINITY, 0.0, -0.0,
        0.25, 0.5, 0.75, 1.0, -0.25, -0.5, -0.75, -1.0,
        10.25, -10.75, 999.5, 1000.0,
        140_737_488_355_327.75,  // just below 2^47 quarter boundary
        140_737_488_355_328.0,   // 2^47 exact
        140_737_488_355_328.25,  // above 2^47 (falls out of quarter fast path)
        2_251_799_813_685_247.75, // 2^51 - 0.25 (shortest repr is .8, NOT .75!)
        9_007_199_254_740_991.0,
        9_007_199_254_740_992.0,
        1e-6, 1e-7, 1e-20, 1e7, 99_999_999.999_999, 1e8, 1e20, 1e21, -1e21,
        0.1, 0.2, 0.3, 0.123456, 12345.6789, -0.000015, 3.141592653589793,
        f64::MIN_POSITIVE, f64::MAX, -f64::MAX,
    ];
    for &n in nums {
        let mut s = String::new();
        purust_show_number_into(&mut s, n);
        assert_eq!(purust_show_number_len(n), s.len() as i64, "show_number_len({:?}) vs {:?}", n, s);
    }

    // 6. purust_show_string_into (LUT escapes, numeric controls + \& disambiguation, UTF-8, >4096B chunk boundary at 2047)
    let mut big_boundary = "a".repeat(2047);
    big_boundary.push('\\x00'); // slow-path escape right on chunk end index 2047!
    big_boundary.push('5');    // digit right after \0 -> must emit \0\&5
    big_boundary.push_str(&"line\\"a\\\\b\\tc\\n".repeat(300));
    let esc_ctrl = "\\"\\\\\\x07\\x08\\x09\\x0a\\x0b\\x0c\\x0d".to_string();
    let num_ctrl = "\\x005\\x00a\\x1f0\\x7f9\\x7fx".to_string();
    let str_cases: Vec<String> = vec![
        String::new(),
        "plain ascii 123".to_string(),
        esc_ctrl.clone(),
        num_ctrl.clone(),
        purust_string_from_utf8("héllo € 🚀"),
        big_boundary,
    ];
    for s in &str_cases {
        let mut out = String::new();
        purust_show_string_into(&mut out, s);
        if *s == num_ctrl {
            assert_eq!(out, r#""\\0\\&5\\0a\\31\\&0\\127\\&9\\127x""#);
        } else if *s == esc_ctrl {
            assert_eq!(out, r#""\\"\\\\\\a\\b\\t\\n\\v\\f\\r""#);
        }
        assert!(out.starts_with('"') && out.ends_with('"'));
    }
    // Specifically verify chunk boundary 2047 produced \0\&5 without clobbering buffer length
    let mut boundary_out = String::new();
    purust_show_string_into(&mut boundary_out, &str_cases[5]);
    assert!(boundary_out.starts_with(&format!(r#""{}\\0\\&5line\\"a\\\\b\\tc\\n"#, "a".repeat(2047))));

    // 7. purust_slice_eq_i64
    for len in 0..=15 {
        let a: Vec<i64> = (0..len as i64).collect();
        let b = a.clone();
        assert!(purust_slice_eq_i64(&a, &b));
        for diff_idx in 0..len {
            let mut c = a.clone();
            c[diff_idx] ^= 1;
            assert!(!purust_slice_eq_i64(&a, &c));
        }
    }
    assert!(!purust_slice_eq_i64(&[1, 2], &[1, 2, 3]));

    // 8. purust_str_count_prefix
    assert_eq!(purust_str_count_prefix("", |c| c.is_ascii_alphabetic()), 0);
    assert_eq!(purust_str_count_prefix("abc123", |c| c.is_ascii_alphabetic()), 3);
    assert_eq!(purust_str_count_prefix("abécd", |c| c.is_alphabetic()), 5);
    assert_eq!(purust_str_count_prefix("abé1", |c| c.is_alphabetic()), 3);

    // 9. purust_concat_string_slice
    let mut dst = String::from("pre:");
    let parts = vec![
        Value::String("foo".to_string()),
        Value::String(String::new()),
        Value::String("é🚀".to_string()),
        Value::String("bar".to_string()),
    ];
    purust_concat_string_slice(&mut dst, &parts);
    assert_eq!(dst, "pre:fooé🚀bar");

    // 10. purust_decode_code_point_bytes (on purust UTF-16-encoded string with surrogate pair)
    let s_utf8 = purust_string_from_utf8("Aé€🚀");
    let mut pos = 0usize;
    let mut cps = Vec::new();
    while let Some(cp) = purust_decode_code_point_bytes(s_utf8.as_bytes(), &mut pos) {
        cps.push(cp);
    }
    assert_eq!(cps, vec![0x41, 0xe9, 0x20ac, 0x1f680]);

    // 11. int_mul (|p|<=2^53 exact fast path + int_mul_slow exact f64 fallback) & mulLargeLit
    let mul_edges: &[i64] = &[
        0, 1, -1, 2, -2, 16777619, 1103515245, -1640531535, -2128831035,
        (1 << 26) - 1, 1 << 26, -(1 << 26),
        i32::MAX as i64, i32::MIN as i64, (i32::MAX - 1) as i64, (i32::MIN + 1) as i64,
    ];
    for &a in mul_edges {
        let ml = ClosureRecordPasses_mulLargeLit(a);
        assert_eq!(ml, int_mul(a, 16777619), "mulLargeLit({})", a);
        for &b in mul_edges {
            let expected = (((a as i32 as f64) * (b as i32 as f64)) as i64) as i32 as i64;
            assert_eq!(int_mul(a, b), expected, "int_mul({}, {})", a, b);
        }
    }

    // 12. sort_int_array_asc / sort_int_array_desc / sort_number_array_asc (shared + unique, asc/desc/unsorted/NaN)
    let test_vecs: &[Vec<i64>] = &[
        vec![],
        vec![42],
        vec![1, 2, 3, 4, 5, 6, 7, 8, 9],
        vec![9, 8, 7, 6, 5, 4, 3, 2, 1],
        vec![5, 5, 5, 5, 5],
        vec![3, -1, 4, 1, 5, -9, 2, 6, 5, 3, 5],
    ];
    for v in test_vecs {
        let mut exp_asc = v.clone();
        exp_asc.sort();
        let mut exp_desc = v.clone();
        exp_desc.sort_by(|a, b| b.cmp(a));
        // Unique PerceusPtr path
        let rc_u = perceus_ptr::PerceusPtr::new(v.clone());
        let val_u = Value::IntArray(perceus_ptr::PerceusPtr::clone(&rc_u));
        let out_asc_u = sort_int_array_asc(rc_u, val_u);
        assert_eq!(out_asc_u.int_array_slice_now().unwrap(), exp_asc.as_slice());
        // Shared PerceusPtr path (extra clone keeps strong_count > 1)
        let rc_s = perceus_ptr::PerceusPtr::new(v.clone());
        let keep = perceus_ptr::PerceusPtr::clone(&rc_s);
        let val_s = Value::IntArray(perceus_ptr::PerceusPtr::clone(&rc_s));
        let out_asc_s = sort_int_array_asc(rc_s, val_s);
        assert_eq!(out_asc_s.int_array_slice_now().unwrap(), exp_asc.as_slice());
        assert_eq!(keep.as_slice(), v.as_slice());
        // Desc
        let rc_d = perceus_ptr::PerceusPtr::new(v.clone());
        let val_d = Value::IntArray(perceus_ptr::PerceusPtr::clone(&rc_d));
        let out_desc = sort_int_array_desc(rc_d, val_d);
        assert_eq!(out_desc.int_array_slice_now().unwrap(), exp_desc.as_slice());
    }
    let num_desc = vec![5.5, 3.0, 2.0, -1.5, -10.0];
    let nrc = perceus_ptr::PerceusPtr::new(num_desc.clone());
    let nval = Value::NumberArray(perceus_ptr::PerceusPtr::clone(&nrc));
    let nout = sort_number_array_asc(nrc, nval);
    assert_eq!(nout.number_array_slice_now().unwrap(), &[-10.0, -1.5, 2.0, 3.0, 5.5]);
}
`;

  const dir = mkdtempSync(join(tmpdir(), `purust-closure-record-${threaded ? 'arc' : 'rc'}-`));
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

test('closure, record, and branch passes execute cleanly in Rc mode', () => buildAndRun(false));
test('closure, record, and branch passes execute cleanly in Arc (--threaded) mode', () => buildAndRun(true));
