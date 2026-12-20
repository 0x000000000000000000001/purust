// Multi-type regression test (Rc + Arc/--threaded) for unboxed local variables
// (UnboxedMaybe from local STArray peek inside ST.run) consumed both in a
// Maybe case-split and inside a Typed(Maybe) / untyped record literal field.
// Verifies LocalLitEmit and TypedArm never emit `.into_class_shared::<Maybe>()`
// on an already-boxed Rc<Maybe> / PerceusPtr<Maybe>, across Int, Number
// (incl. NaN/-0.0/±Inf), String, Boolean, Record, and ADT payloads.
import assert from 'node:assert/strict';
import { mkdtempSync, writeFileSync, rmSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { spawnSync } from 'node:child_process';
import { fileURLToPath } from 'node:url';
import { codegenModule, codegenPrelude } from '../../output/Purust.CodeGen/index.js';
import { threadedRust, threadedPrelude } from '../../src/Purust/Threading.js';
import { empty as emptyMap, insert } from '../../output/Data.Map/index.js';
import { fromFoldable as setFromFoldable } from '../../output/Data.Set/index.js';
import { foldableArray } from '../../output/Data.Foldable/index.js';
import { Just, Nothing } from '../../output/Data.Maybe/index.js';
import { ordString } from '../../output/Data.Ord/index.js';
import { Tuple } from '../../output/Data.Tuple/index.js';
import {
  ADT, Any, Boolean as BoolType, Func, Int, LitBoolean, LitInt,
  LitRecord, Prop, Qualified, Record, Row,
} from '../../output/PureScript.Backend.Optimizer.CoreFn/index.js';
import {
  Abs, App, Branch, CtorDef, EffectBind, EffectPure, Lit, Local, Op1, Op2, OpGt, OpIntOrd,
  OpIsTag, Pair, PrimOp, Typed, UncurriedEffectApp, Var,
} from '../../output/PureScript.Backend.Optimizer.Syntax/index.js';

const M = 'UnboxedLocalTyped';
const iTy = Int.value;
const bTy = BoolType.value;
const anyTy = Any.value;
const maybeTy = new ADT('Maybe', ['Data', 'Maybe', 'Maybe'], [anyTy]);
const stArrTy = new ADT('STArray', ['Data', 'Array', 'ST', 'STArray'], [anyTy, anyTy]);
const recOutTy = new Record(new Row([new Tuple('has', bTy), new Tuple('target', maybeTy)], Nothing.value));

const q = (mod, name) => new Qualified(mod === null ? Nothing.value : new Just(mod), name);
const param = (name, lvl) => new Tuple(new Just(name), lvl);
const loc = (name, lvl) => new Local(new Just(name), lvl);
const litI = n => new Lit(new LitInt(n));
const litB = b => new Lit(new LitBoolean(b));
const gtI = (a, b) => new PrimOp(new Op2(new OpIntOrd(OpGt.value), a, b));
const isJust = e => new PrimOp(new Op1(new OpIsTag(q('Data.Maybe', 'Just')), e));

const justVar = new Var(q('Data.Maybe', 'Just'));
const nothingVar = new Var(q('Data.Maybe', 'Nothing'));
const newArrVar = new Var(q('Data.Array.ST', 'new'));
const pushVar = new Var(q('Data.Array.ST', 'push'));
const peekImplVar = new Var(q('Data.Array.ST', 'peekImpl'));
const stRunVar = new Var(q('Control.Monad.ST.Internal', 'run'));

function buildPickFn(fnName, wrapTyped, viaBranch) {
  const x = loc('x', 0);
  const y = loc('y', 1);
  const idx = loc('idx', 2);
  const stArr = loc('stArr', 3);
  const tgt = loc('tgt', 6);

  const peekCall = new UncurriedEffectApp(peekImplVar, [justVar, nothingVar, idx, stArr]);
  const bindRhs = viaBranch
    ? new Branch([new Pair(gtI(idx, litI(-1)), peekCall)], new EffectPure(nothingVar))
    : peekCall;
  const hasExpr = new Branch([new Pair(isJust(tgt), litB(true))], litB(false));
  const targetExpr = wrapTyped ? new Typed(maybeTy, tgt) : tgt;
  const recLit = new Lit(new LitRecord([
    new Prop('has', hasExpr),
    new Prop('target', targetExpr),
  ]));
  const stBody = new EffectBind(
    new Just('stArr'),
    3,
    new Typed(stArrTy, newArrVar),
    new EffectBind(
      new Just('_p1'),
      4,
      new App(pushVar, [x, stArr]),
      new EffectBind(
        new Just('_p2'),
        5,
        new App(pushVar, [y, stArr]),
        new EffectBind(
          new Just('tgt'),
          6,
          bindRhs,
          new EffectPure(recLit),
        ),
      ),
    ),
  );
  const fnBody = new App(stRunVar, [stBody]);
  return new Tuple(
    fnName,
    new Typed(
      new Func([anyTy, anyTy, iTy], recOutTy),
      new Abs([param('x', 0), param('y', 1), param('idx', 2)], fnBody),
    ),
  );
}

const bindings = [
  buildPickFn('pickTyped', true, false),
  buildPickFn('pickUntyped', false, false),
];

let arities = emptyMap;
arities = insert(ordString)('Data_Maybe_Just')(new Func([anyTy], maybeTy))(arities);
arities = insert(ordString)('Data_Maybe_Nothing')(maybeTy)(arities);
arities = insert(ordString)('Data_Array_ST_new')(stArrTy)(arities);
arities = insert(ordString)('Data_Array_ST_push')(new Func([anyTy, stArrTy], iTy))(arities);
arities = insert(ordString)('Data_Array_ST_peekImpl')(new Func([anyTy, maybeTy, iTy, stArrTy], maybeTy))(arities);
arities = insert(ordString)('Control_Monad_ST_Internal_run')(new Func([anyTy], anyTy))(arities);

const generated = codegenModule(arities)(emptyMap)({ name: M, dataDecls: [], classDecls: [] })({
  name: M,
  imports: [],
  exports: bindings.map(b => b.value0),
  reExports: emptyMap,
  foreign: [],
  bindings: [{ recursive: false, bindings }],
  dataDecls: [],
});

assert.ok(generated.includes('__purust_starr_vec_'), `expected local STArray Vec lowering:\n${generated}`);
assert.ok(generated.includes('std::option::Option::Some(__ub_v)'), `expected UnboxedMaybe lowering:\n${generated}`);
assert.doesNotMatch(
  generated,
  /into_class_shared::<Purs_Data_Maybe::Maybe>\(\)/,
  `must not call into_class_shared::<Maybe>() on an already-boxed Rc<Maybe>:\n${generated}`,
);

const runtime = fileURLToPath(new URL('../../runtime/perceus_ptr/src/lib.rs', import.meta.url));
const rust = `extern crate self as purust_core;
#[path = ${JSON.stringify(runtime)}]
mod perceus_ptr;

#[allow(non_snake_case, non_camel_case_types, dead_code, unused_imports, unused_variables, unused_mut)]
pub mod Purs_Data_Maybe {
    #[derive(Clone)]
    pub enum Maybe { Just(crate::UnknownType), Nothing }
    impl Maybe {
        pub fn __purust_ctor_Nothing() -> std::rc::Rc<Maybe> { std::rc::Rc::new(Maybe::Nothing) }
        #[inline(always)]
        pub fn __purust_take(&mut self) -> Option<Self> { None }
    }
    pub fn Data_Maybe_Just(v: crate::UnknownType) -> std::rc::Rc<Maybe> { std::rc::Rc::new(Maybe::Just(v)) }
    pub fn Data_Maybe_Nothing() -> std::rc::Rc<Maybe> { std::rc::Rc::new(Maybe::Nothing) }
}
#[allow(non_snake_case, non_camel_case_types, dead_code, unused_imports, unused_variables, unused_mut)]
pub mod Purs_Control_Monad_ST_Internal {
    use super::*;
    pub fn Control_Monad_ST_Internal_run(f: Func1<Value, Value>) -> Value { f.invoke(Value::Unit) }
}
use Purs_Data_Maybe::*;
use Purs_Control_Monad_ST_Internal::*;

${generated}

#[derive(Clone, Debug, PartialEq)]
enum BoxAdt { Leaf(i64), Empty }

fn extract_maybe(rec: Value) -> (bool, Option<Value>) {
    let has = rec.get_has().unwrap_bool();
    let m = rec.get_target();
    let val = match m.unwrap_class::<Purs_Data_Maybe::Maybe>() {
        Purs_Data_Maybe::Maybe::Just(v) => Some(v.clone()),
        Purs_Data_Maybe::Maybe::Nothing => None,
    };
    assert_eq!(has, val.is_some());
    (has, val)
}

fn check_both(x: Value, y: Value, idx: i64, check: impl Fn(Option<Value>)) {
    check(extract_maybe(UnboxedLocalTyped_pickTyped(x.clone(), y.clone(), idx)).1);
    check(extract_maybe(UnboxedLocalTyped_pickUntyped(x, y, idx)).1);
}

fn main() {
    // 1. Int
    check_both(mk_int(10), mk_int(-42), 1, |v| assert_eq!(v.unwrap().unwrap_int(), -42));
    check_both(mk_int(10), mk_int(-42), -1, |v| assert!(v.is_none()));
    check_both(mk_int(10), mk_int(-42), 9, |v| assert!(v.is_none()));

    // 2. Number (NaN, -0.0, +Inf, -Inf)
    check_both(mk_number(f64::NAN), mk_number(-0.0), 0, |v| assert!(v.unwrap().unwrap_number().is_nan()));
    check_both(mk_number(f64::NAN), mk_number(-0.0), 1, |v| {
        let n = v.unwrap().unwrap_number();
        assert!(n == 0.0 && n.is_sign_negative());
    });
    check_both(mk_number(f64::INFINITY), mk_number(f64::NEG_INFINITY), 0, |v| {
        let n = v.unwrap().unwrap_number();
        assert!(n.is_infinite() && n.is_sign_positive());
    });
    check_both(mk_number(f64::INFINITY), mk_number(f64::NEG_INFINITY), 1, |v| {
        let n = v.unwrap().unwrap_number();
        assert!(n.is_infinite() && n.is_sign_negative());
    });

    // 3. String
    check_both(mk_shared_string("alpha".to_string()), mk_shared_string("beta".to_string()), 0, |v| {
        assert_eq!(v.unwrap().unwrap_string_ref(), "alpha");
    });
    check_both(mk_shared_string("alpha".to_string()), mk_shared_string("beta".to_string()), -1, |v| assert!(v.is_none()));

    // 4. Boolean
    check_both(mk_bool(true), mk_bool(false), 1, |v| assert!(!v.unwrap().unwrap_bool()));

    // 5. Record
    let r0 = Value::record_raw([("has", mk_bool(true))]);
    let r1 = Value::record_raw([("has", mk_bool(false))]);
    check_both(r0, r1, 0, |v| assert!(v.unwrap().get_has().unwrap_bool()));

    // 6. ADT
    let a0 = Value::box_shared(std::rc::Rc::new(BoxAdt::Leaf(7)));
    let a1 = Value::box_shared(std::rc::Rc::new(BoxAdt::Empty));
    check_both(a0.clone(), a1.clone(), 0, |v| assert_eq!(*v.unwrap().unwrap_class::<BoxAdt>(), BoxAdt::Leaf(7)));
    check_both(a0, a1, 1, |v| assert_eq!(*v.unwrap().unwrap_class::<BoxAdt>(), BoxAdt::Empty));
}
`;

const fields = setFromFoldable(foldableArray)(ordString)(['has,target', 'has']);
const dir = mkdtempSync(join(tmpdir(), 'purust-unboxed-local-typed-'));
try {
  const source = join(dir, 'test.rs');
  const binary = join(dir, 'test');
  for (const threaded of [false, true]) {
    const prelude = codegenPrelude(fields);
    writeFileSync(source, (threaded ? threadedPrelude(prelude) : prelude) + '\n' + (threaded ? threadedRust(rust) : rust));
    const flags = threaded ? ['--cfg', 'feature="threaded"'] : [];
    for (const [command, args] of [['rustc', ['--edition=2021', ...flags, source, '-o', binary]], [binary, []]]) {
      const result = spawnSync(command, args, { encoding: 'utf8', timeout: 30000 });
      assert.equal(result.status, 0, `${command} (threaded=${threaded}): ${result.error ?? ''}\n${result.stdout}\n${result.stderr}`);
    }
  }
  console.log('UnboxedLocalTyped passed across Int, Number (NaN/-0.0/±Inf), String, Boolean, Record, and ADT in Rc and Arc modes.');
} finally {
  rmSync(dir, { recursive: true, force: true });
}
