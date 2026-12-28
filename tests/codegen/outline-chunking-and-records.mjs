// Multi-type regression tests for straight-line Let-chain outlining, large
// multi-arm Branch outlining, panic unwinding across __purust_outline,
// deduplicated record reflection helpers (__purust_dyn_{get,borrow,set}_slow),
// record fields named `slow`, and Record_a binary_search widening in Rc and Arc.
import assert from 'node:assert/strict';
import test from 'node:test';
import { mkdtempSync, writeFileSync, rmSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { spawnSync } from 'node:child_process';
import { fileURLToPath } from 'node:url';
import { codegenModuleWithLayouts, codegenPreludeWithRenamesAndLayouts } from '../../output/Purust.CodeGen/index.js';
import { valueEnumsForModule } from '../../output/Purust.DataLayout/index.js';
import { empty as emptyMap, fromFoldable as mapFromFoldable } from '../../output/Data.Map/index.js';
import { empty as emptySet, fromFoldable as setFromFoldable } from '../../output/Data.Set/index.js';
import { foldableArray } from '../../output/Data.Foldable/index.js';
import { ordString } from '../../output/Data.Ord/index.js';
import { Just, Nothing } from '../../output/Data.Maybe/index.js';
import { Tuple } from '../../output/Data.Tuple/index.js';
import {
  FieldBoolean, FieldInt, FieldNumber,
} from '../../output/Purust.Analysis.RecordLayouts/index.js';
import {
  ADT, Any, Boolean as Bool, Func, Int, LitBoolean, LitInt, LitNumber,
  LitRecord, LitString, Number as Num, Prop, Qualified, Record, Row, String as Str, SumType,
} from '../../output/PureScript.Backend.Optimizer.CoreFn/index.js';
import {
  Abs, Accessor, Branch, CtorSaturated, Fail, GetProp, Let, Lit, Local,
  Op1, Op2, OpAdd, OpEq, OpIntNum, OpIntOrd, OpIsTag, Pair, PrimOp, Typed,
} from '../../output/PureScript.Backend.Optimizer.Syntax/index.js';
import { threadedPrelude, threadedRust } from '../../src/Purust/Threading.js';

const M = 'OutlineAndRecords';
const iTy = Int.value;
const nTy = Num.value;
const bTy = Bool.value;
const sTy = Str.value;
const anyTy = Any.value;

const boxTy = new ADT('Parcel', [M, 'Parcel'], []);
const recSlowTy = new Record(new Row([
  new Tuple('flag', bTy),
  new Tuple('num', nTy),
  new Tuple('slow', sTy),
  new Tuple('val', iTy),
], Nothing.value));

const q = (name, mod = M) => new Qualified(mod === null ? Nothing.value : new Just(mod), name);
const typed = (t, e) => new Typed(t, e);
const p = (name, lvl) => new Tuple(new Just(name), lvl);
const loc = (t, name, lvl) => typed(t, new Local(new Just(name), lvl));
const litI = n => typed(iTy, new Lit(new LitInt(n)));
const litN = n => typed(nTy, new Lit(new LitNumber(n)));
const litB = b => typed(bTy, new Lit(new LitBoolean(b)));
const litS = s => typed(sTy, new Lit(new LitString(s)));
const binI = (op, a, b) => typed(iTy, new PrimOp(new Op2(new OpIntNum(op), a, b)));
const eqI = (a, b) => typed(bTy, new PrimOp(new Op2(new OpIntOrd(OpEq.value), a, b)));
const getProp = (fTy, base, k) => typed(fTy, new Accessor(base, new GetProp(k)));
const isTag = (ctor, a) => typed(bTy, new PrimOp(new Op1(new OpIsTag(q(ctor)), a)));

// 1. Long straight-line Let chain (36 bindings >= 32) carrying Int, Number,
//    String, Boolean, Record, and ADT across __purust_outline chunk boundaries,
//    including dead intermediate bindings that must be dropped cleanly.
function buildLongLetChain() {
  const baseBody = typed(recSlowTy, new Lit(new LitRecord([
    new Prop('flag', loc(bTy, 'flag', 2)),
    new Prop('num', loc(nTy, 'num', 1)),
    new Prop('slow', loc(sTy, 'label', 3)),
    new Prop('val', binI(OpAdd.value, loc(iTy, 's35', 39), loc(iTy, 'x', 0))),
  ])));
  let body = baseBody;
  for (let idx = 35; idx >= 0; idx--) {
    const lvl = 4 + idx;
    const val = idx === 0
      ? binI(OpAdd.value, loc(iTy, 'x', 0), litI(1))
      : idx % 9 === 5
        // Dead binding carrying an owned String/ADT to exercise drop semantics across chunks
        ? typed(boxTy, new CtorSaturated(q('Wrap'), SumType.value, 'Parcel', 'Wrap', [loc(sTy, 'label', 3)]))
        : binI(OpAdd.value, loc(iTy, `s${idx - 1}`, lvl - 1), litI(idx % 5 + 1));
    const nm = idx % 9 === 5 ? `dead_${idx}` : `s${idx}`;
    // Keep s35 live by referencing the previous live binding when idx-1 was dead
    const fixedVal = idx > 0 && (idx - 1) % 9 === 5
      ? binI(OpAdd.value, loc(iTy, `s${idx - 2}`, lvl - 2), litI(idx % 5 + 1))
      : val;
    body = typed(recSlowTy, new Let(new Just(nm), lvl, fixedVal, body));
  }
  return typed(new Func([iTy, nTy, bTy, sTy], recSlowTy),
    new Abs([p('x', 0), p('num', 1), p('flag', 2), p('label', 3)], body));
}

// 2. Large 7-arm Branch where each arm exceeds 300 AST nodes (triggers
//    purust_core::__purust_outline_branch in Branch.purs), plus an arm that panics
//    via Fail to verify catch_unwind across __purust_outline_branch.
function buildBigSum(baseExpr, startLvl, count, extraOffset) {
  let expr = binI(OpAdd.value, baseExpr, litI(extraOffset));
  for (let i = 0; i < count; i++) {
    expr = binI(OpAdd.value, expr, binI(OpAdd.value, litI(i + 1), litI(1)));
  }
  return expr;
}

const bigBranchTy = new Func([iTy, nTy, sTy, recSlowTy], recSlowTy);
const bigBranch = typed(bigBranchTy, new Abs([p('k', 0), p('num', 1), p('msg', 2), p('rec', 3)],
  typed(recSlowTy, new Branch([
    new Pair(
      eqI(loc(iTy, 'k', 0), litI(0)),
      typed(recSlowTy, new Lit(new LitRecord([
        new Prop('flag', litB(true)),
        new Prop('num', loc(nTy, 'num', 1)),
        new Prop('slow', loc(sTy, 'msg', 2)),
        new Prop('val', buildBigSum(getProp(iTy, loc(recSlowTy, 'rec', 3), 'val'), 10, 80, 100)),
      ]))),
    ),
    new Pair(
      eqI(loc(iTy, 'k', 0), litI(1)),
      typed(recSlowTy, new Let(new Just('w'), 20,
        typed(boxTy, new CtorSaturated(q('Wrap'), SumType.value, 'Parcel', 'Wrap', [loc(sTy, 'msg', 2)])),
        typed(recSlowTy, new Lit(new LitRecord([
          new Prop('flag', isTag('Wrap', loc(boxTy, 'w', 20))),
          new Prop('num', loc(nTy, 'num', 1)),
          new Prop('slow', litS('arm1-adt')),
          new Prop('val', buildBigSum(loc(iTy, 'k', 0), 21, 80, 200)),
        ]))))),
    ),
    new Pair(
      eqI(loc(iTy, 'k', 0), litI(2)),
      typed(recSlowTy, new Lit(new LitRecord([
        new Prop('flag', litB(false)),
        new Prop('num', litN(2.5)),
        new Prop('slow', getProp(sTy, loc(recSlowTy, 'rec', 3), 'slow')),
        new Prop('val', buildBigSum(getProp(iTy, loc(recSlowTy, 'rec', 3), 'val'), 30, 80, 300)),
      ]))),
    ),
    new Pair(
      eqI(loc(iTy, 'k', 0), litI(3)),
      typed(recSlowTy, new Branch([
        new Pair(eqI(buildBigSum(loc(iTy, 'k', 0), 41, 80, 400), litI(-99999)), loc(recSlowTy, 'rec', 3)),
      ], new Fail('outlined arm panic'))),
    ),
    new Pair(
      eqI(loc(iTy, 'k', 0), litI(4)),
      typed(recSlowTy, new Lit(new LitRecord([
        new Prop('flag', litB(true)),
        new Prop('num', litN(4.5)),
        new Prop('slow', loc(sTy, 'msg', 2)),
        new Prop('val', buildBigSum(loc(iTy, 'k', 0), 45, 80, 450)),
      ]))),
    ),
    new Pair(
      eqI(loc(iTy, 'k', 0), litI(5)),
      typed(recSlowTy, new Lit(new LitRecord([
        new Prop('flag', litB(false)),
        new Prop('num', litN(5.5)),
        new Prop('slow', loc(sTy, 'msg', 2)),
        new Prop('val', buildBigSum(loc(iTy, 'k', 0), 48, 80, 480)),
      ]))),
    ),
  ], typed(recSlowTy, new Lit(new LitRecord([
    new Prop('flag', litB(false)),
    new Prop('num', loc(nTy, 'num', 1)),
    new Prop('slow', loc(sTy, 'msg', 2)),
    new Prop('val', buildBigSum(loc(iTy, 'k', 0), 50, 80, 500)),
  ])))))));

// 3. ADT tag helper to keep Box emitted cleanly
const isWrapTy = new Func([boxTy], bTy);
const isWrap = typed(isWrapTy, new Abs([p('b', 0)], isTag('Wrap', loc(boxTy, 'b', 0))));

const longLetChain = buildLongLetChain();
const longLetChainTy = new Func([iTy, nTy, bTy, sTy], recSlowTy);

const core = {
  name: M,
  classDecls: [],
  dataDecls: [
    { name: 'Parcel', vars: [], constructors: [{ name: 'Empty', fields: [] }, { name: 'Wrap', fields: [sTy] }] },
  ],
};

const valueEnums = valueEnumsForModule(core);
const arities = mapFromFoldable(ordString)(foldableArray)([
  new Tuple(`${M}_Empty`, boxTy),
  new Tuple(`${M}_Wrap`, new Func([sTy], boxTy)),
  new Tuple(`${M}_longLetChain`, longLetChainTy),
  new Tuple(`${M}_bigBranch`, bigBranchTy),
  new Tuple(`${M}_isWrap`, isWrapTy),
]);

const shapeList = ['flag,num,slow,val', 'slow,tag,vals'];
const shapes = setFromFoldable(foldableArray)(ordString)(shapeList);
const typedLayouts = mapFromFoldable(ordString)(foldableArray)([
  new Tuple('Record_flag_num_slow_val', mapFromFoldable(ordString)(foldableArray)([
    new Tuple('flag', FieldBoolean.value),
    new Tuple('num', FieldNumber.value),
    new Tuple('val', FieldInt.value),
  ])),
]);

const generated = codegenModuleWithLayouts(typedLayouts)({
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
})(valueEnums)(arities)(emptyMap)(core)({
  name: M,
  bindings: [
    {
      recursive: false,
      bindings: [
        new Tuple('longLetChain', longLetChain),
        new Tuple('bigBranch', bigBranch),
        new Tuple('isWrap', isWrap),
      ],
    },
  ],
});

const root = fileURLToPath(new URL('../../', import.meta.url));
const runtime = join(root, 'runtime/perceus_ptr/src/lib.rs');

test('structural assertions for Let/Branch outlining and deduplicated record reflection', () => {
  const preludeSample = codegenPreludeWithRenamesAndLayouts(emptyMap)(typedLayouts)(shapeList);
  assert.match(preludeSample, /pub fn __purust_dyn_get_slow\(/);
  assert.match(preludeSample, /pub fn __purust_dyn_borrow_slow\(/);
  assert.match(preludeSample, /pub fn __purust_dyn_set_slow\(/);
  // Field literally named `slow` must not collide with the dynamic slow helpers.
  assert.match(preludeSample, /pub fn __purust_borrow_slow\(&self\)/);
  assert.match(preludeSample, /__PURUST_GENERIC_FIELDS\.binary_search/);

  const letFn = generated.slice(generated.indexOf(`fn ${M}_longLetChain`), generated.indexOf(`fn ${M}_bigBranch`));
  assert.match(letFn, /purust_core::__purust_outline\(/, 'long Let chain (>= 32) must chunk via __purust_outline');

  const brFn = generated.slice(generated.indexOf(`fn ${M}_bigBranch`), generated.indexOf(`fn ${M}_isWrap`));
  const branchOutlines = brFn.match(/purust_core::__purust_outline(?:_branch)?\(/g) ?? [];
  assert.ok(branchOutlines.length >= 4, `large multi-arm Branch must outline arms, got ${branchOutlines.length}`);
});

function buildAndRun(threaded) {
  const preludeRaw = codegenPreludeWithRenamesAndLayouts(emptyMap)(typedLayouts)(shapeList);
  const prelude = threaded ? threadedPrelude(preludeRaw) : preludeRaw;
  const body = threaded ? threadedRust(generated) : generated;

  const src = `${prelude}
extern crate self as purust_core;
#[path = ${JSON.stringify(runtime)}] mod perceus_ptr;

${body}

fn main() {
    // 1. Long outlined Let chain preserves Int, IEEE-754 Numbers (NaN, -0.0, +/-Inf),
    //    Boolean, String, and closed Record with field literally named "slow".
    let mut expected_delta: i64 = 1;
    for idx in 1..36_i64 {
        if idx % 9 != 5 {
            expected_delta += (idx % 5) + 1;
        }
    }
    for &fv in &[f64::NAN, -0.0_f64, 0.0_f64, f64::INFINITY, f64::NEG_INFINITY, 3.25_f64] {
        let out = OutlineAndRecords_longLetChain(10, fv, true, "hello-slow".into());
        assert_eq!(out.get_val().unwrap_int(), 10 + expected_delta + 10);
        assert!(out.get_flag().unwrap_bool());
        assert_eq!(out.get_slow().unwrap_string_ref(), "hello-slow");
        assert_eq!(out.__purust_borrow_slow().unwrap_string_ref(), "hello-slow");
        let got_n = out.get_num().unwrap_number();
        if fv.is_nan() { assert!(got_n.is_nan()); } else { assert_eq!(got_n.to_bits(), fv.to_bits()); }
    }

    // 2. Large outlined multi-arm Branch: Record arm, ADT arm, Int arm, default arm, and panic unwind arm.
    let base_rec = OutlineAndRecords_longLetChain(5, -0.0_f64, false, "seed".into());
    let base_val = base_rec.get_val().unwrap_int();
    let arm_extra: i64 = (0..80_i64).map(|i| i + 2).sum();

    let r0 = OutlineAndRecords_bigBranch(0, f64::NEG_INFINITY, "arm0".into(), base_rec.clone());
    assert_eq!(r0.get_val().unwrap_int(), base_val + 100 + arm_extra);
    assert_eq!(r0.get_slow().unwrap_string_ref(), "arm0");
    assert_eq!(r0.get_num().unwrap_number().to_bits(), f64::NEG_INFINITY.to_bits());

    let r1 = OutlineAndRecords_bigBranch(1, f64::NAN, "arm1".into(), base_rec.clone());
    assert!(r1.get_flag().unwrap_bool());
    assert!(r1.get_num().unwrap_number().is_nan());
    assert_eq!(r1.get_slow().unwrap_string_ref(), "arm1-adt");
    assert_eq!(r1.get_val().unwrap_int(), 1 + 200 + arm_extra);

    let r2 = OutlineAndRecords_bigBranch(2, 0.0, "arm2".into(), base_rec.clone());
    assert_eq!(r2.get_val().unwrap_int(), base_val + 300 + arm_extra);
    assert_eq!(r2.get_slow().unwrap_string_ref(), "seed");

    let r_def = OutlineAndRecords_bigBranch(99, -0.0_f64, "def".into(), base_rec.clone());
    assert_eq!(r_def.get_val().unwrap_int(), 99 + 500 + arm_extra);
    assert_eq!(r_def.get_num().unwrap_number().to_bits(), (-0.0_f64).to_bits());

    let caught = std::panic::catch_unwind(std::panic::AssertUnwindSafe(|| {
        let _ = OutlineAndRecords_bigBranch(3, 0.0, "boom".into(), base_rec.clone());
    }));
    assert!(caught.is_err(), "panic inside outlined branch arm must unwind cleanly");

    // 3. Record reflection slow helpers + CoW aliasing + Record_a binary_search & DynamicRecord widening.
    let mut rec_alias_src = base_rec.clone();
    let rec_alias_snap = rec_alias_src.clone();
    rec_alias_src.set_slow(mk_string("updated-slow"));
    assert_eq!(rec_alias_src.get_slow().unwrap_string_ref(), "updated-slow");
    assert_eq!(rec_alias_snap.get_slow().unwrap_string_ref(), "seed", "CoW must preserve alias");

    // Record_a generic fields (binary_search) + widening on unknown field + reserved tag/vals labels.
    let mut ra = Value::Record_a(perceus_ptr::PerceusPtr::new(Record_a::default()));
    ra = ra.__purust_set_field("slow", mk_string("generic-slow"));
    assert!(matches!(ra, Value::Record_a(_)), "known generic field stays in Record_a");
    assert_eq!(ra.get_slow().unwrap_string_ref(), "generic-slow");
    assert_eq!(ra.__purust_borrow_slow().unwrap_string_ref(), "generic-slow");

    // DynamicRecord widening + __purust_dyn_{get,borrow,set}_slow delegation.
    let mut dyn_rec = ra.__purust_set_field("extra_runtime_key", mk_int(42));
    assert!(matches!(dyn_rec, Value::DynamicRecord(_)), "unknown key widens Record_a to DynamicRecord");
    assert_eq!(dyn_rec.get_slow().unwrap_string_ref(), "generic-slow");
    assert_eq!(dyn_rec.__purust_get_field("extra_runtime_key").unwrap().unwrap_int(), 42);
    dyn_rec.set_slow(mk_string("dyn-updated"));
    assert_eq!(dyn_rec.get_slow().unwrap_string_ref(), "dyn-updated");

    // Reserved field names "tag" and "vals" keep direct reflection paths working cleanly.
    let mut r_res = Record_slow_tag_vals::into_value(Record_slow_tag_vals {
        slow: Some(mk_string("rs")),
        tag: Some(mk_int(7)),
        vals: Some(mk_int(9)),
    });
    assert_eq!(r_res.get_tag().unwrap_int(), 7);
    assert_eq!(r_res.get_vals().unwrap_int(), 9);
    r_res.set_tag(mk_int(77));
    assert_eq!(r_res.get_tag().unwrap_int(), 77);
}
`;

  const dir = mkdtempSync(join(tmpdir(), `purust-outline-rec-${threaded ? 'arc' : 'rc'}-`));
  try {
    const rsPath = join(dir, 'main.rs');
    const binPath = join(dir, 'main');
    writeFileSync(rsPath, src);
    const rustcArgs = [
      '--edition=2021', '-O', '-C', 'overflow-checks=yes', '-A', 'warnings',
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

test('outlined Let chains, outlined multi-arm Branches, and record reflection execute cleanly in Rc mode', () => {
  buildAndRun(false);
});

test('outlined Let chains, outlined multi-arm Branches, and record reflection execute cleanly in Arc (--threaded) mode', () => {
  buildAndRun(true);
});
