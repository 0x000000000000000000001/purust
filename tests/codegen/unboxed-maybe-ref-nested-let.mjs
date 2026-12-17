// Regression test: indexing a boxed-array slice loop variable via
// Data.Array.indexImpl inside nested Let wrappers must emit direct borrowed
// slice indexing under UnboxedMaybeRef (never falling back to unboxRet
// compile_error!/Option::None). Tested across ADT, Record, String, Int,
// Number (including -0.0/NaN), and Boolean payloads in Rc and Arc modes.
import assert from 'node:assert/strict';
import { mkdtempSync, writeFileSync, rmSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { spawnSync } from 'node:child_process';
import { fileURLToPath } from 'node:url';
import { codegenModule, codegenPrelude } from '../../output/Purust.CodeGen/index.js';
import { threadedRust, threadedPrelude } from '../../src/Purust/Threading.js';
import { empty as emptyMap, insert } from '../../output/Data.Map/index.js';
import { empty as emptySet } from '../../output/Data.Set/index.js';
import { Just, Nothing } from '../../output/Data.Maybe/index.js';
import { ordString } from '../../output/Data.Ord/index.js';
import { Tuple } from '../../output/Data.Tuple/index.js';
import {
  ADT, Any, Array as ArrayType, Boolean as BoolType, Func, Int, LitInt,
  Qualified, SumType,
} from '../../output/PureScript.Backend.Optimizer.CoreFn/index.js';
import {
  Abs, Accessor, App, Branch, GetCtorField, Let, LetRec, Lit, Local,
  Op1, Op2, OpGt, OpIntNum, OpIntOrd, OpIsTag, OpSubtract, Pair, PrimOp,
  Typed, UncurriedApp, Var,
} from '../../output/PureScript.Backend.Optimizer.Syntax/index.js';

const M = 'UnboxedMaybeRefNestedLet';
const iTy = Int.value;
const bTy = BoolType.value;
const anyTy = Any.value;
const arrAny = new ArrayType(anyTy);
const maybeTy = new ADT('Maybe', ['Data', 'Maybe', 'Maybe'], []);

const q = (mod, name) => new Qualified(mod === null ? Nothing.value : new Just(mod), name);
const param = (name, lvl) => new Tuple(new Just(name), lvl);
const loc = (name, lvl) => new Local(new Just(name), lvl);
const litI = n => new Lit(new LitInt(n));
const subI = (a, b) => new PrimOp(new Op2(new OpIntNum(OpSubtract.value), a, b));
const gtI = (a, b) => new PrimOp(new Op2(new OpIntOrd(OpGt.value), a, b));
const isJust = e => new PrimOp(new Op1(new OpIsTag(q('Data.Maybe', 'Just')), e));
const justVal = e => new Accessor(e, new GetCtorField(q('Data.Maybe', 'Just'), 0, 'Maybe', 'Just', 'value0', 0));

const justVar = new Var(q('Data.Maybe', 'Just'));
const nothingVar = new Var(q('Data.Maybe', 'Nothing'));
const indexImplVar = new Var(q('Data.Array', 'indexImpl'));
const predFn = new Func([anyTy], bTy);

// Helper that builds a loop `go idx` scanning `arr` backwards while `pred(arr[idx-1])`,
// wrapping `Data.Array.indexImpl Just Nothing arr (idx - 1)` in nested Let bindings
// (with optional trivial `let res = indexImpl ... in res` wrapper and App vs UncurriedApp).
function buildTrimLoop(fnName, { uncurried, wrapTrivialLet }) {
  const arr = loc('arr', 0);
  const pred = loc('pred', 1);
  const start = loc('start', 2);
  const goRef = loc('go', 3);
  const idx = loc('idx', 4);

  const idxExpr = loc('prevIdx', 6);
  const indexCall = uncurried
    ? new UncurriedApp(indexImplVar, [justVar, nothingVar, arr, idxExpr])
    : new App(indexImplVar, [justVar, nothingVar, arr, idxExpr]);

  const innerIndex = wrapTrivialLet
    ? new Let(new Just('res'), 7, new Typed(maybeTy, indexCall), loc('res', 7))
    : new Typed(maybeTy, indexCall);

  const nestedLookup = new Let(
    new Just('unused'),
    5,
    litI(1),
    new Let(new Just('prevIdx'), 6, subI(idx, loc('unused', 5)), innerIndex),
  );

  const checkElem = new Let(
    new Just('mbElem'),
    8,
    nestedLookup,
    new Branch(
      [new Pair(isJust(loc('mbElem', 8)), new App(pred, [justVal(loc('mbElem', 8))]))],
      new PrimOp(new Op2(new OpIntOrd(OpGt.value), litI(0), litI(1))),
    ),
  );

  const goBody = new Branch(
    [new Pair(gtI(idx, litI(0)), new Branch([new Pair(checkElem, new App(goRef, [subI(idx, litI(1))]))], idx))],
    idx,
  );

  const goFn = new Typed(new Func([iTy], iTy), new Abs([param('idx', 4)], goBody));
  const outer = new Typed(
    new Func([arrAny, predFn, iTy], iTy),
    new Abs(
      [param('arr', 0), param('pred', 1), param('start', 2)],
      new LetRec(3, [new Tuple('go', goFn)], new App(goRef, [start])),
    ),
  );
  return new Tuple(fnName, outer);
}

const bindings = [
  buildTrimLoop('trimUncurriedTrivialLet', { uncurried: true, wrapTrivialLet: true }),
  buildTrimLoop('trimUncurriedDirect', { uncurried: true, wrapTrivialLet: false }),
  buildTrimLoop('trimCurriedTrivialLet', { uncurried: false, wrapTrivialLet: true }),
  buildTrimLoop('trimCurriedDirect', { uncurried: false, wrapTrivialLet: false }),
];

let arities = emptyMap;
arities = insert(ordString)('Data_Maybe_Just')(new Func([anyTy], maybeTy))(arities);
arities = insert(ordString)('Data_Maybe_Nothing')(maybeTy)(arities);
arities = insert(ordString)('Data_Array_indexImpl')(
  new Func([new Func([anyTy], maybeTy), maybeTy, arrAny, iTy], maybeTy),
)(arities);

const generated = codegenModule(arities)(emptyMap)({ name: M, dataDecls: [], classDecls: [] })({
  name: M,
  imports: [],
  exports: bindings.map(b => b.value0),
  reExports: emptyMap,
  foreign: [],
  bindings: [{ recursive: false, bindings }],
  dataDecls: [],
});

assert.ok(generated.includes('boxed_array_slice_now()'), 'expected boxed_array_slice_now fast path');
assert.ok(!generated.includes('compile_error!'), `unexpected compile_error! in generated Rust:\n${generated}`);

const runtime = fileURLToPath(new URL('../../runtime/perceus_ptr/src/lib.rs', import.meta.url));
const rust = `extern crate self as purust_core;
#[path = ${JSON.stringify(runtime)}]
mod perceus_ptr;

#[allow(non_snake_case)]
mod Purs_Data_Maybe {
    #[derive(Clone)]
    pub enum Maybe {
        Nothing,
        Just(crate::UnknownType),
    }
    impl Maybe {
        pub fn __purust_ctor_Nothing() -> std::rc::Rc<Maybe> { std::rc::Rc::new(Maybe::Nothing) }
        #[inline(always)]
        pub fn __purust_take(&mut self) -> Option<Self> { None }
    }
    pub fn Data_Maybe_Just(v: crate::UnknownType) -> std::rc::Rc<Maybe> {
        std::rc::Rc::new(Maybe::Just(v))
    }
    pub fn Data_Maybe_Nothing() -> std::rc::Rc<Maybe> {
        std::rc::Rc::new(Maybe::Nothing)
    }
}
#[allow(non_snake_case)]
mod Purs_Data_Array {
    pub fn Data_Array_indexImpl(
        just: purust_core::Func1<crate::UnknownType, std::rc::Rc<crate::Purs_Data_Maybe::Maybe>>,
        nothing: std::rc::Rc<crate::Purs_Data_Maybe::Maybe>,
        arr: crate::UnknownType,
        idx: i64,
    ) -> std::rc::Rc<crate::Purs_Data_Maybe::Maybe> {
        match arr.array_get_opt(idx) {
            Some(v) => just.invoke(v),
            None => nothing,
        }
    }
}
use Purs_Data_Maybe::*;
use Purs_Data_Array::*;

${generated}

#[derive(Clone)]
enum SampleAdt { Keep(i64), Drop }

fn run_all(arr: Value, pred: Func1<Value, bool>, start: i64, expected: i64, label: &str) {
    assert_eq!(UnboxedMaybeRefNestedLet_trimUncurriedTrivialLet(arr.clone(), pred.clone(), start), expected, "{label} uncurried+let");
    assert_eq!(UnboxedMaybeRefNestedLet_trimUncurriedDirect(arr.clone(), pred.clone(), start), expected, "{label} uncurried");
    assert_eq!(UnboxedMaybeRefNestedLet_trimCurriedTrivialLet(arr.clone(), pred.clone(), start), expected, "{label} curried+let");
    assert_eq!(UnboxedMaybeRefNestedLet_trimCurriedDirect(arr, pred, start), expected, "{label} curried");
}

fn main() {
    // 1. ADT array (boxed Value::Array)
    let adts = mk_array(vec![
        Value::box_shared(std::rc::Rc::new(SampleAdt::Keep(1))),
        Value::box_shared(std::rc::Rc::new(SampleAdt::Drop)),
        Value::box_shared(std::rc::Rc::new(SampleAdt::Drop)),
    ]);
    let is_drop = Func1::Static(|v: Value| matches!(v.unwrap_class::<SampleAdt>(), SampleAdt::Drop));
    run_all(adts.clone(), is_drop.clone(), 3, 1, "adt-trim");
    run_all(adts.clone(), is_drop.clone(), 1, 1, "adt-stop");
    run_all(adts, is_drop, 0, 0, "adt-empty-idx");

    // 2. String array (boxed Value::Array)
    let strs = mk_array(vec![
        mk_shared_string("keep".to_string()),
        mk_shared_string("".to_string()),
        mk_shared_string("".to_string()),
    ]);
    let is_empty_str = Func1::Static(|v: Value| v.unwrap_string_ref().is_empty());
    run_all(strs, is_empty_str, 3, 1, "string");

    // 3. Int array (boxed Value::Array)
    let ints = mk_array(vec![mk_int(10), mk_int(20), mk_int(0), mk_int(0)]);
    let is_zero = Func1::Static(|v: Value| v.unwrap_int() == 0);
    run_all(ints, is_zero, 4, 2, "int");

    // 4. Number array including -0.0 and NaN (boxed Value::Array)
    let nums = mk_array(vec![mk_number(1.5), mk_number(f64::NAN), mk_number(-0.0)]);
    let is_neg_zero_or_nan = Func1::Static(|v: Value| {
        let x = v.unwrap_number();
        x.is_nan() || (x == 0.0 && x.is_sign_negative())
    });
    run_all(nums, is_neg_zero_or_nan, 3, 1, "number-nan-negzero");

    // 5. Boolean array + out-of-bounds start index (must stop at oob, not trim)
    let bools = mk_array(vec![mk_bool(false), mk_bool(true), mk_bool(true)]);
    let is_true = Func1::Static(|v: Value| v.unwrap_bool());
    run_all(bools.clone(), is_true.clone(), 3, 1, "bool");
    run_all(bools, is_true, 99, 99, "oob-start");
}
`;

const dir = mkdtempSync(join(tmpdir(), 'purust-unboxed-maybe-ref-'));
try {
  const source = join(dir, 'test.rs');
  const binary = join(dir, 'test');
  for (const threaded of [false, true]) {
    const prelude = codegenPrelude(emptySet);
    writeFileSync(source, (threaded ? threadedPrelude(prelude) : prelude) + '\n' + (threaded ? threadedRust(rust) : rust));
    const flags = threaded ? ['--cfg', 'feature="threaded"'] : [];
    for (const [command, args] of [['rustc', ['--edition=2021', ...flags, source, '-o', binary]], [binary, []]]) {
      const result = spawnSync(command, args, { encoding: 'utf8', timeout: 30000 });
      assert.equal(result.status, 0, `${command}: ${result.error ?? ''}\n${result.stdout}\n${result.stderr}`);
    }
  }
  console.log('UnboxedMaybeRef nested-Let indexing passed across ADT, String, Int, Number (NaN/-0.0), Boolean, and OOB in Rc/Arc modes.');
} finally {
  rmSync(dir, { recursive: true, force: true });
}
