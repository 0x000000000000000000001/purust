// Multi-type regression tests for Value::EmptyArray and PerceusPtr-backed arrays
// (Value::Array, Value::Int32Array, Value::IntArray, Value::NumberArray, PurustSTBuf)
// in both Rc (local) and Arc (--threaded) modes:
// - EmptyArray representation, identity, drop_fast, slice borrow, and snoc promotion
// - PerceusPtr contiguous perceus_raw() clone / drop_fast / drop_unique_perceus_slow
// - Multi-type coverage: Int (i32 & i64 bounds), Number (NaN, -0.0, +0.0, +/-Inf),
//   String (ASCII & UTF-16 surrogate pair), Boolean, Record, ADT, and newtype
// - Unique vs shared CoW on snoc, concatArray, sort_*_array_*, and STArray thaw/freeze
// - CAF freeze_immortal on PerceusPtr arrays and CoW fallback from immortal to mutable heap
import assert from 'node:assert/strict';
import test from 'node:test';
import { mkdtempSync, readFileSync, rmSync, writeFileSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { spawnSync } from 'node:child_process';
import { fileURLToPath } from 'node:url';
import { codegenPreludeWithRenamesAndLayouts } from '../../output/Purust.CodeGen/index.js';
import { empty as emptyMap } from '../../output/Data.Map/index.js';
import { threadedPrelude, threadedRust } from '../../src/Purust/Threading.js';

const rootDir = fileURLToPath(new URL('../..', import.meta.url));
const runtime = fileURLToPath(new URL('../../runtime/perceus_ptr/src/lib.rs', import.meta.url));
const semigroupRs = readFileSync(join(rootDir, '../purust-prelude/src/Data/Semigroup.rs'), 'utf8');
const stRs = readFileSync(join(rootDir, '../purust-arrays/src/Data/Array/ST.rs'), 'utf8');

function runMatrix(threaded) {
  const rawPrelude = codegenPreludeWithRenamesAndLayouts(emptyMap)(emptyMap)([
    'k,v',
    'index,value',
  ]);
  const prelude = threaded ? threadedPrelude(rawPrelude) : rawPrelude;
  const semigroup = threaded ? threadedRust(semigroupRs) : semigroupRs;
  const st = threaded ? threadedRust(stRs) : stRs;

  const src = `${prelude}
extern crate self as purust_core;
#[path = ${JSON.stringify(runtime)}] mod perceus_ptr;

#[derive(Clone, Debug, PartialEq)]
pub enum SampleAdt {
    TagA(i64),
    TagB(PursString),
}
impl PurustFreeze for SampleAdt {
    fn freeze_immortal(&self) {
        if let SampleAdt::TagB(s) = self { s.freeze_immortal(); }
    }
}
purust_impl_adt!(SampleAdt);

#[derive(Clone, Debug, PartialEq)]
pub struct SampleNewtype(pub i64);
impl PurustFreeze for SampleNewtype {}
purust_impl_adt!(SampleNewtype);

${semigroup}
${st}

fn main() {
    // 1. Value::EmptyArray across all mk_*_array constructors & drop_fast / same_identity
    let e0 = mk_array(vec![]);
    let e1 = mk_int32_array(vec![]);
    let e2 = mk_int_array(vec![]);
    let e3 = mk_number_array(vec![]);
    assert!(matches!(e0, Value::EmptyArray));
    assert!(matches!(e1, Value::EmptyArray));
    assert!(matches!(e2, Value::EmptyArray));
    assert!(matches!(e3, Value::EmptyArray));
    assert!(e0.same_identity(&e1));
    assert_eq!(e0.array_len(), 0);
    assert_eq!(e0.boxed_array_slice_now().unwrap().len(), 0);
    assert!(e0.array_get_opt(0).is_none());
    assert!(e0.is_copy_value());
    e0.clone().drop_fast();
    e1.drop_fast();
    e2.drop_fast();
    e3.drop_fast();

    // 2. snoc promotion from EmptyArray across Int32, Int64, Number (IEEE-754), String, Bool, Record, ADT, newtype
    let s_i32 = purust_array_snoc(Value::EmptyArray, mk_int(7));
    assert!(matches!(s_i32, Value::Int32Array(_)));
    let s_i32_shared = s_i32.clone();
    let s_i64 = purust_array_snoc(s_i32, mk_int(i32::MAX as i64 + 1));
    assert!(matches!(s_i64, Value::IntArray(_)));
    assert_eq!(s_i32_shared.array_len(), 1);
    assert_eq!(s_i64.int_array_slice_now().unwrap(), &[7_i64, i32::MAX as i64 + 1]);

    let s_num = purust_array_snoc(Value::EmptyArray, mk_number(-0.0));
    let s_num = purust_array_snoc(s_num, mk_number(f64::NAN));
    let s_num = purust_array_snoc(s_num, mk_number(f64::INFINITY));
    let s_num = purust_array_snoc(s_num, mk_number(f64::NEG_INFINITY));
    assert!(matches!(s_num, Value::NumberArray(_)));
    let ns = s_num.number_array_slice_now().unwrap();
    assert!(ns[0] == 0.0 && ns[0].is_sign_negative());
    assert!(ns[1].is_nan());
    assert!(ns[2].is_infinite() && ns[2].is_sign_positive());
    assert!(ns[3].is_infinite() && ns[3].is_sign_negative());

    let rec = Record_k_v::into_value(Record_k_v { k: Some(mk_string("🚀")), v: Some(mk_bool(true)) });
    let adt = Value::box_shared(adt_new(SampleAdt::TagB(PursString::from_str_slice("ok"))));
    let nty = Value::box_shared(adt_new(SampleNewtype(99)));
    let mixed = mk_array(vec![mk_string("hi"), mk_bool(false), rec.clone(), adt.clone(), nty.clone()]);
    assert!(matches!(mixed, Value::Array(_)));
    assert_eq!(mixed.array_len(), 5);
    assert_eq!(mixed.array_get(0).unwrap_string(), "hi");
    assert_eq!(mixed.array_get(1).unwrap_bool(), false);
    assert_eq!(mixed.array_get(2).get_k().unwrap_string(), "🚀");
    assert_eq!(mixed.array_get(2).get_v().unwrap_bool(), true);

    // 3. Unique vs shared CoW on Data_Semigroup_concatArray across all 4 variants + EmptyArray
    let a1 = mk_int32_array(vec![1, 2]);
    let a2 = mk_int32_array(vec![3, 4]);
    let a1_keep = a1.clone();
    let cat_shared = Data_Semigroup_concatArray(a1, a2.clone());
    assert_eq!(a1_keep.int32_array_slice_now().unwrap(), &[1, 2]);
    assert_eq!(cat_shared.int32_array_slice_now().unwrap(), &[1, 2, 3, 4]);
    let cat_unique = Data_Semigroup_concatArray(cat_shared, mk_int32_array(vec![5]));
    assert_eq!(cat_unique.int32_array_slice_now().unwrap(), &[1, 2, 3, 4, 5]);
    assert!(matches!(Data_Semigroup_concatArray(Value::EmptyArray, Value::EmptyArray), Value::EmptyArray));
    assert_eq!(Data_Semigroup_concatArray(Value::EmptyArray, a2.clone()).int32_array_slice_now().unwrap(), &[3, 4]);
    assert_eq!(Data_Semigroup_concatArray(a2, Value::EmptyArray).int32_array_slice_now().unwrap(), &[3, 4]);

    let big_i = Data_Semigroup_concatArray(
        mk_int_array(vec![i32::MIN as i64 - 1]),
        mk_int_array(vec![i32::MAX as i64 + 1]),
    );
    assert_eq!(big_i.int_array_slice_now().unwrap(), &[i32::MIN as i64 - 1, i32::MAX as i64 + 1]);

    let cat_num = Data_Semigroup_concatArray(mk_number_array(vec![-0.0]), mk_number_array(vec![1.5]));
    let cn = cat_num.number_array_slice_now().unwrap();
    assert!(cn[0] == 0.0 && cn[0].is_sign_negative() && cn[1] == 1.5);

    let cat_box = Data_Semigroup_concatArray(mk_array(vec![rec.clone()]), mk_array(vec![adt.clone(), nty.clone()]));
    assert_eq!(cat_box.array_len(), 3);

    // 4. PerceusPtr sort_* unique & shared paths + drop_fast
    let p_i32 = perceus_ptr::PerceusPtr::new(vec![4_i32, 1, 3, 2]);
    let v_i32 = Value::Int32Array(p_i32.clone());
    let sorted = sort_int32_array_asc(p_i32, v_i32);
    assert_eq!(sorted.int32_array_slice_now().unwrap(), &[1, 2, 3, 4]);
    sorted.drop_fast();

    // 5. STArray thaw (unique transfer + shared copy), poke, push, splice, freeze, unsafeFreeze
    let orig_shared = mk_int32_array(vec![10, 20, 30]);
    let st_from_shared = Data_Array_ST_thaw_now(orig_shared.clone());
    assert_eq!(Data_Array_ST_poke_now(1, mk_int(99), st_from_shared.clone()).unwrap_bool(), true);
    assert_eq!(orig_shared.int32_array_slice_now().unwrap(), &[10, 20, 30]);
    let frozen_shared = Data_Array_ST_freeze_now(st_from_shared.clone());
    assert_eq!(frozen_shared.int32_array_slice_now().unwrap(), &[10, 99, 30]);
    let spliced = Data_Array_ST_splice_now(1, 1, mk_int32_array(vec![77, 88]), st_from_shared.clone());
    assert_eq!(spliced.int32_array_slice_now().unwrap(), &[99]);
    let ufrozen = Data_Array_ST_unsafeFreeze_now(st_from_shared);
    assert_eq!(ufrozen.int32_array_slice_now().unwrap(), &[10, 77, 88, 30]);

    let st_empty = Data_Array_ST_new_now();
    assert!(matches!(Data_Array_ST_freeze_now(st_empty.clone()), Value::EmptyArray));
    assert!(matches!(Data_Array_ST_unsafeFreeze_now(st_empty), Value::EmptyArray));

    // Unique thaw moves without copying; mutating afterward works cleanly.
    let st_unique = Data_Array_ST_thaw_now(mk_array(vec![mk_string("a"), mk_string("b")]));
    Data_Array_ST_push_now(mk_string("c"), st_unique.clone());
    let frozen_str = Data_Array_ST_freeze_now(st_unique);
    assert_eq!(frozen_str.array_len(), 3);
    assert_eq!(frozen_str.array_get(2).unwrap_string(), "c");

    // 6. CAF freeze_immortal on PerceusPtr arrays + CoW safety when mutating immortal array
    let caf_arr = mk_array(vec![mk_string("const"), rec, adt, nty]);
    let caf_i32 = mk_int32_array(vec![1, 2, 3]);
    let caf_num = mk_number_array(vec![-0.0, 2.5]);
    caf_arr.freeze_immortal();
    caf_i32.freeze_immortal();
    caf_num.freeze_immortal();
    if let Value::Array(ref p) = caf_arr { assert!(p.is_immortal()); } else { panic!("expected Array"); }
    if let Value::Int32Array(ref p) = caf_i32 { assert!(p.is_immortal()); } else { panic!("expected Int32Array"); }
    if let Value::NumberArray(ref p) = caf_num { assert!(p.is_immortal()); } else { panic!("expected NumberArray"); }

    // Clones + drop_fast on immortal arrays must be no-op and never free.
    for _ in 0..8 {
        caf_arr.clone().drop_fast();
        caf_i32.clone().drop_fast();
        caf_num.clone().drop_fast();
    }
    // Mutating operations (snoc / concat / thaw) on immortal arrays must CoW cleanly.
    let caf_snoc = purust_array_snoc(caf_i32.clone(), mk_int(4));
    assert_eq!(caf_i32.int32_array_slice_now().unwrap(), &[1, 2, 3]);
    assert_eq!(caf_snoc.int32_array_slice_now().unwrap(), &[1, 2, 3, 4]);
    let caf_cat = Data_Semigroup_concatArray(caf_i32.clone(), mk_int32_array(vec![9]));
    assert_eq!(caf_i32.int32_array_slice_now().unwrap(), &[1, 2, 3]);
    assert_eq!(caf_cat.int32_array_slice_now().unwrap(), &[1, 2, 3, 9]);
    let caf_thaw = Data_Array_ST_thaw_now(caf_arr.clone());
    Data_Array_ST_push_now(mk_string("added"), caf_thaw.clone());
    assert_eq!(caf_arr.array_len(), 4);
    assert_eq!(Data_Array_ST_freeze_now(caf_thaw).array_len(), 5);

    // Explicitly drop remaining heap arrays via drop_fast.
    mixed.drop_fast();
    s_i32_shared.drop_fast();
    s_i64.drop_fast();
    s_num.drop_fast();
    a1_keep.drop_fast();
    cat_unique.drop_fast();
    big_i.drop_fast();
    cat_num.drop_fast();
    cat_box.drop_fast();
    orig_shared.drop_fast();
    frozen_shared.drop_fast();
    spliced.drop_fast();
    ufrozen.drop_fast();
    frozen_str.drop_fast();
    caf_snoc.drop_fast();
    caf_cat.drop_fast();
}
`;

  const dir = mkdtempSync(join(tmpdir(), `purust-perceus-arrays-${threaded ? 'arc' : 'rc'}-`));
  try {
    const rsPath = join(dir, 'main.rs');
    const binPath = join(dir, 'main');
    writeFileSync(rsPath, src, 'utf8');
    const rustcArgs = [
      '--edition=2021',
      '-O',
      '-A', 'warnings',
      ...(threaded ? ['--cfg', 'feature="threaded"'] : []),
      rsPath,
      '-o', binPath,
    ];
    const comp = spawnSync('rustc', rustcArgs, { encoding: 'utf8' });
    assert.equal(comp.status, 0, `rustc failed (${threaded ? 'Arc' : 'Rc'}):\n${comp.stderr}`);
    const run = spawnSync(binPath, [], { encoding: 'utf8' });
    assert.equal(run.status, 0, `binary failed (${threaded ? 'Arc' : 'Rc'}):\n${run.stdout}\n${run.stderr}`);
  } finally {
    rmSync(dir, { recursive: true, force: true });
  }
}

test('PerceusPtr arrays and Value::EmptyArray multi-type matrix executes cleanly in Rc mode', () => {
  runMatrix(false);
});

test('PerceusPtr arrays and Value::EmptyArray multi-type matrix executes cleanly in Arc (--threaded) mode', () => {
  runMatrix(true);
});
