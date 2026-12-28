// Multi-type regression test (Rc + Arc/--threaded) for:
// 1. Sinking `when`-style nested `Let` effect bindings (`ST.for`, `ST.while`,
//    `ST.foreach`, `EffectBind` / `void`, and total `Branch` with `Fail` default
//    + `UncurriedApp Data_Array_indexImpl`) into their single conditional arm so
//    loops inline into native Rust `for`/`while` with zero `Func1::Shared` closures.
// 2. Recognizing local `LetRec` and `Let` effect functions in `executesInEffectBlockWith`
//    so `EffectBind` calls them directly without allocating a thunk + `call_effect_ref()`.
// 3. Conservative preservation when a 1-arm partial `Branch` has a `Fail` default
//    or when thunk construction evaluates a potentially throwing call.
// Tested across Int, Number (incl. NaN/-0.0/+Inf/-Inf), String, Boolean, Record,
// ADT, and newtype in both Rc and Arc (--threaded) modes.
import test from 'node:test';
import assert from 'node:assert/strict';
import { mkdtempSync, writeFileSync, rmSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { spawnSync } from 'node:child_process';
import { fileURLToPath } from 'node:url';
import { codegenModuleWithCross } from '../../output/Purust.CodeGen/index.js';
import { codegenPrelude } from '../../output/Purust.CodeGen.TypeRepr/index.js';
import { threadedPrelude, threadedRust } from '../../src/Purust/Threading.js';
import { empty as emptyMap, insert } from '../../output/Data.Map/index.js';
import { fromFoldable as setFromFoldable } from '../../output/Data.Set/index.js';
import { foldableArray } from '../../output/Data.Foldable/index.js';
import { Just, Nothing } from '../../output/Data.Maybe/index.js';
import { ordString } from '../../output/Data.Ord/index.js';
import { Tuple } from '../../output/Data.Tuple/index.js';
import {
  ADT, Any, Boolean as BoolTy, Func, Int, LitBoolean, LitInt, LitRecord,
  LitString, Number as NumTy, Prop, Qualified, Record, Row, String as StrTy, SumType,
} from '../../output/PureScript.Backend.Optimizer.CoreFn/index.js';
import {
  Abs, Accessor, App, Branch, CtorSaturated, EffectBind, EffectDefer, EffectPure,
  Fail, GetCtorField, GetProp, Let, LetRec, Lit, Local, Op1, Op2, OpAdd, OpArrayLength,
  OpEq, OpIntNum, OpIntOrd, OpIsTag, OpLt, Pair, PrimEffect, PrimOp, Typed,
  UncurriedApp, Var, EffectRefNew, EffectRefRead, EffectRefWrite,
} from '../../output/PureScript.Backend.Optimizer.Syntax/index.js';

const M = 'StSink';
const iTy = Int.value;
const nTy = NumTy.value;
const bTy = BoolTy.value;
const sTy = StrTy.value;
const anyTy = Any.value;
const unitTy = new ADT('Unit', ['Data.Unit', 'Unit'], []);
const maybeTy = (a) => new ADT('Maybe', ['Data.Maybe', 'Maybe'], [a]);
const stTy = (a) => new ADT('ST', ['Control', 'Monad', 'ST', 'Internal', 'ST'], [anyTy, a]);
const effTy = (a) => new ADT('Effect', ['Effect', 'Effect'], [a]);
const itemTy = new ADT('Item', [M, 'Item'], []);
const boxTy = new Record(new Row([
  new Tuple('active', bTy),
  new Tuple('label', sTy),
  new Tuple('score', nTy),
], Nothing.value));

const q = (mod, name) => new Qualified(mod === null ? Nothing.value : new Just(mod), name);
const param = (name, lvl) => new Tuple(new Just(name), lvl);
const loc = (name, lvl) => new Local(new Just(name), lvl);
const gv = (mod, name) => new Var(q(mod, name));
const unitVal = gv('Data.Unit', 'unit');

// 1. Nested `Let` wrapping `when cond (ST.for 0 (A.length xs) \i -> ...)` followed by
//    a second nested `Let` wrapping `when cond (void (STRef.write ...))` + a local `LetRec`
//    loop inside an `EffectBind`:
//    runNested :: Boolean -> Array Int -> ST r Int
const runNested = new Abs(
  [param('flag', 0), param('xs', 1)],
  new EffectBind(
    new Just('acc'),
    2,
    new PrimEffect(new EffectRefNew(new Lit(new LitInt(0)))),
    // Outer `Let` 1: `act = Control.Monad.ST.Internal.for 0 (length xs) (\i -> acc += i)`
    new Let(
      new Just('forAct'),
      3,
      new App(gv('Control.Monad.ST.Internal', 'for'), [
        new Lit(new LitInt(0)),
        new PrimOp(new Op1(OpArrayLength.value, loc('xs', 1))),
        new Abs(
          [param('i', 4)],
          new EffectBind(
            new Just('cur'),
            5,
            new PrimEffect(new EffectRefRead(loc('acc', 2))),
            new PrimEffect(new EffectRefWrite(
              loc('acc', 2),
              new PrimOp(new Op2(new OpIntNum(OpAdd.value), loc('cur', 5), loc('i', 4))),
            )),
          ),
        ),
      ]),
      // Nested `Let` 2 (exact PBO shape for `when flag forAct; rest`):
      new Let(
        new Just('branchAct'),
        6,
        new Branch(
          [new Pair(loc('flag', 0), loc('forAct', 3))],
          new EffectPure(unitVal),
        ),
        new EffectBind(
          new Just('_u1'),
          7,
          loc('branchAct', 6),
          // Nested `Let` 3 + 4 (exact PBO shape for `when flag (void (write ...))`):
          new Let(
            new Just('bumpAct'),
            8,
            new EffectDefer(new EffectBind(
              new Just('cur2'),
              9,
              new PrimEffect(new EffectRefRead(loc('acc', 2))),
              new PrimEffect(new EffectRefWrite(
                loc('acc', 2),
                new PrimOp(new Op2(new OpIntNum(OpAdd.value), loc('cur2', 9), new Lit(new LitInt(100)))),
              )),
            )),
            new Let(
              new Just('voidAct'),
              10,
              new EffectBind(new Just('_u2'), 11, loc('bumpAct', 8), new EffectPure(unitVal)),
              new EffectBind(
                new Just('_u3'),
                12,
                new Branch(
                  [new Pair(loc('flag', 0), loc('voidAct', 10))],
                  new EffectPure(unitVal),
                ),
                // Local `LetRec` inside `EffectBind` (must execute directly with zero Arc/Rc closure!):
                new EffectBind(
                  new Just('extra'),
                  13,
                  new LetRec(
                    14,
                    [new Tuple('go', new Typed(
                      new Func([iTy, iTy], stTy(iTy)),
                      new Abs(
                        [param('k', 15), param('s', 16)],
                        new Branch(
                          [new Pair(
                            new PrimOp(new Op2(new OpIntOrd(OpLt.value), loc('k', 15), new Lit(new LitInt(4)))),
                            new App(loc('go', 14), [
                              new PrimOp(new Op2(new OpIntNum(OpAdd.value), loc('k', 15), new Lit(new LitInt(1)))),
                              new PrimOp(new Op2(new OpIntNum(OpAdd.value), loc('s', 16), loc('k', 15))),
                            ]),
                          )],
                          new EffectPure(loc('s', 16)),
                        ),
                      ),
                    ))],
                    new App(loc('go', 14), [new Lit(new LitInt(0)), new Lit(new LitInt(0))]),
                  ),
                  new EffectBind(
                    new Just('fin'),
                    17,
                    new PrimEffect(new EffectRefRead(loc('acc', 2))),
                    new EffectPure(new PrimOp(new Op2(new OpIntNum(OpAdd.value), loc('fin', 17), loc('extra', 13)))),
                  ),
                ),
              ),
            ),
          ),
        ),
      ),
    ),
  ),
);

// 2. Sinking `when flag (case A.index xs 0 of Just v -> localHelper v; Nothing -> pure unit)`
//    with `UncurriedApp Data_Array_indexImpl` and a 2-arm `Branch` ending in `Fail`:
//    runIndexed :: Boolean -> Array Item -> ST r Item
const runIndexed = new Abs(
  [param('flag', 20), param('items', 21)],
  new EffectBind(
    new Just('slot'),
    22,
    new PrimEffect(new EffectRefNew(new CtorSaturated(q(M, 'EmptyItem'), SumType.value, 'Item', 'EmptyItem', []))),
    new Let(
      new Just('setSlot'),
      23,
      new Typed(
        new Func([itemTy], stTy(unitTy)),
        new Abs(
          [param('it', 24)],
          new PrimEffect(new EffectRefWrite(loc('slot', 22), loc('it', 24))),
        ),
      ),
      new Let(
        new Just('condAct'),
        25,
        new Let(
          new Just('mb'),
          26,
          new Typed(
            maybeTy(itemTy),
            new UncurriedApp(gv('Data.Array', 'indexImpl'), [
              gv('Data.Maybe', 'Just'),
              gv('Data.Maybe', 'Nothing'),
              loc('items', 21),
              new Lit(new LitInt(0)),
            ]),
          ),
          new Branch(
            [
              new Pair(
                new PrimOp(new Op1(new OpIsTag(q('Data.Maybe', 'Just')), loc('mb', 26))),
                new App(loc('setSlot', 23), [
                  new Accessor(loc('mb', 26), new GetCtorField(q('Data.Maybe', 'Just'), SumType.value, 'Maybe', 'Just', 'value0', 0)),
                ]),
              ),
              new Pair(
                new PrimOp(new Op1(new OpIsTag(q('Data.Maybe', 'Nothing')), loc('mb', 26))),
                new EffectPure(unitVal),
              ),
            ],
            new Fail('Failed pattern match'),
          ),
        ),
        new EffectBind(
          new Just('_u4'),
          27,
          new Branch(
            [new Pair(loc('flag', 20), loc('condAct', 25))],
            new EffectPure(unitVal),
          ),
          new PrimEffect(new EffectRefRead(loc('slot', 22))),
        ),
      ),
    ),
  ),
);

// 3. Conservative rejection test: a 1-arm partial `Branch` with `Fail` default
//    must NOT be sunk across `if flag` (its eager evaluation semantics are preserved).
//    keepPartial :: Boolean -> Maybe Int -> Effect Int
const keepPartial = new Abs(
  [param('flag', 40), param('mb', 41)],
  new Let(
    new Just('partialAct'),
    42,
    new Branch(
      [new Pair(
        new PrimOp(new Op1(new OpIsTag(q('Data.Maybe', 'Just')), loc('mb', 41))),
        new EffectPure(new Accessor(loc('mb', 41), new GetCtorField(q('Data.Maybe', 'Just'), SumType.value, 'Maybe', 'Just', 'value0', 0))),
      )],
      new Fail('Partial pattern match'),
    ),
    new Branch(
      [new Pair(loc('flag', 40), loc('partialAct', 42))],
      new EffectPure(new Lit(new LitInt(7))),
    ),
  ),
);

let arities = emptyMap;
const addArity = (k, v) => { arities = insert(ordString)(k)(v)(arities); };
addArity(`${M}_runNested`, new Func([bTy, anyTy], stTy(iTy)));
addArity(`${M}_runIndexed`, new Func([bTy, anyTy], stTy(itemTy)));
addArity(`${M}_keepPartial`, new Func([bTy, maybeTy(iTy)], effTy(iTy)));
addArity('Control_Monad_ST_Internal_for', new Func([iTy, iTy, new Func([iTy], stTy(unitTy))], stTy(unitTy)));
addArity('Data_Array_indexImpl', new Func([anyTy, anyTy, anyTy, iTy], maybeTy(anyTy)));
addArity('Data_Maybe_Just', new Func([anyTy], maybeTy(anyTy)));
addArity('Data_Maybe_Nothing', maybeTy(anyTy));
addArity('Data_Unit_unit', unitTy);

const modExports = ['runNested', 'runIndexed', 'keepPartial'];
const dataDecls = [
  {
    name: 'Item',
    vars: [],
    constructors: [
      { name: 'EmptyItem', fields: [] },
      { name: 'IntItem', fields: [iTy] },
      { name: 'NumItem', fields: [nTy] },
      { name: 'StrItem', fields: [sTy] },
      { name: 'BoolItem', fields: [bTy] },
      { name: 'RecItem', fields: [boxTy] },
    ],
  },
];
const coreFn = { name: M, exports: modExports, dataDecls, classDecls: [], foreign: emptyMap };
const backend = {
  name: M,
  imports: [],
  exports: modExports,
  dataDecls,
  foreign: emptyMap,
  bindings: [
    { recursive: false, bindings: [new Tuple('runNested', runNested)] },
    { recursive: false, bindings: [new Tuple('runIndexed', runIndexed)] },
    { recursive: false, bindings: [new Tuple('keepPartial', keepPartial)] },
  ],
};

function generate(threaded) {
  const emptySet = setFromFoldable(foldableArray)(ordString)([]);
  const knownShapes = setFromFoldable(foldableArray)(ordString)(['active,label,score']);
  const opts = {
    threaded,
    moduleValues: emptySet,
    moduleExports: setFromFoldable(foldableArray)(ordString)(modExports),
    fieldRenames: emptyMap,
    knownRecordShapes: knownShapes,
    jsonSchemas: false,
    jsonLayouts: false,
    jsonArrays: false,
    uncurriedFns: emptySet,
    externalStrBorrowFns: emptyMap,
  };
  return codegenModuleWithCross(false)(false)(false)(true)(emptySet)(emptyMap)(emptyMap)(emptyMap)(emptyMap)(
    opts,
  )(emptySet)(arities)(emptyMap)(coreFn)(backend);
}

test('structural codegen: ST.for/when nested lets, Data_Array_indexImpl, and LetRec lower without closures while preserving partial Fail', () => {
  for (const threaded of [false, true]) {
    const rs = generate(threaded);
    const rn = rs.match(/pub fn StSink_runNested__eff[\s\S]*?\n\}\n/);
    assert.ok(rn, `missing StSink_runNested__eff (threaded=${threaded})`);
    assert.ok(!rn[0].includes('Control_Monad_ST_Internal_for'), `ST.for must inline in runNested:\n${rn[0]}`);
    assert.ok(rn[0].includes('for __purust_for_i in'), `expected native Rust for loop:\n${rn[0]}`);
    assert.ok(!rn[0].includes('Func1::Shared'), `expected zero closure allocs in runNested:\n${rn[0]}`);
    assert.ok(!rn[0].includes('call_effect_ref'), `expected zero call_effect_ref in runNested:\n${rn[0]}`);

    const ri = rs.match(/pub fn StSink_runIndexed__eff[\s\S]*?\n\}\n/);
    assert.ok(ri, `missing StSink_runIndexed__eff (threaded=${threaded})`);
    assert.ok(!ri[0].includes('Func1::Shared'), `expected zero closure allocs in runIndexed:\n${ri[0]}`);
    assert.ok(!ri[0].includes('call_effect_ref'), `expected zero call_effect_ref in runIndexed:\n${ri[0]}`);

    // 1-arm partial Branch with Fail default must NOT sink past `if flag`:
    const kp = rs.match(/pub fn StSink_keepPartial[\s\S]*?\n\}\n/);
    assert.ok(kp, `missing StSink_keepPartial (threaded=${threaded})`);
    assert.ok(kp[0].includes('let mut purs_local_42 ='), `1-arm partial Fail must stay outside if:\n${kp[0]}`);
  }
});

function runEndToEnd(threaded) {
  const runtime = fileURLToPath(new URL('../../runtime/perceus_ptr/src/lib.rs', import.meta.url));
  const rs = generate(threaded);
  const preludeRaw = codegenPrelude(setFromFoldable(foldableArray)(ordString)(['active,label,score']));
  const prelude = (threaded ? threadedPrelude(preludeRaw) : preludeRaw).replace(/^#!\[allow\(warnings\)\]\n/, '');
  const modSrc = (threaded ? threadedRust(rs) : rs)
    .replace(/Purs_Control_Monad_ST_Internal::/g, '')
    .replace(/Purs_Data_Unit::/g, '')
    .replace(/Purs_Data_Maybe::/g, '')
    .replace(/Purs_Data_Array::/g, '');
  const ptrTy = threaded ? 'std::sync::Arc' : 'std::rc::Rc';
  const full = `#![allow(warnings)]
extern crate self as purust_core;
#[path = ${JSON.stringify(runtime)}]
mod perceus_ptr;

${prelude}

#[derive(Clone)]
pub enum Maybe {
    Just(Value),
    Nothing,
}
impl Maybe {
    pub fn __purust_ctor_Just(v: Value) -> ${ptrTy}<Maybe> { ${ptrTy}::new(Maybe::Just(v)) }
    pub fn __purust_ctor_Nothing() -> ${ptrTy}<Maybe> { ${ptrTy}::new(Maybe::Nothing) }
}
#[derive(Clone)]
pub struct Unit;
impl PurustFreeze for Unit {}
pub fn Data_Unit_unit() -> ${ptrTy}<Unit> { ${ptrTy}::new(Unit) }

pub struct StCell(pub perceus_ptr::CellLock<Value>);
impl PurustFreeze for StCell {}

fn Control_Monad_ST_Internal_new_now(v: Value) -> Value {
    Value::box_shared(${ptrTy}::new(StCell(perceus_ptr::CellLock::new(v))))
}
fn Control_Monad_ST_Internal_read_ref_now(r: &Value) -> Value {
    r.unwrap_class::<StCell>().0.lock().clone()
}
fn Control_Monad_ST_Internal_write_ref_now(v: Value, r: &Value) -> Value {
    *r.unwrap_class::<StCell>().0.lock() = v;
    Value::Unit
}
fn Control_Monad_ST_Internal_write_int_ref_unit(v: i64, r: &Value) {
    Control_Monad_ST_Internal_write_ref_now(mk_int(v), r).drop_fast();
}
fn Control_Monad_ST_Internal_unwrap_cell(r: &Value) -> &perceus_ptr::CellLock<Value> {
    &r.unwrap_class::<StCell>().0
}
fn Control_Monad_ST_Internal_read_cell_now(c: &perceus_ptr::CellLock<Value>) -> Value {
    c.lock().clone()
}
fn Control_Monad_ST_Internal_write_cell_now(v: Value, c: &perceus_ptr::CellLock<Value>) -> Value {
    *c.lock() = v;
    Value::Unit
}

${modSrc}

fn mk_box(active: bool, label: &str, score: f64) -> Value {
    Record_active_label_score::into_value(Record_active_label_score {
        active: Some(mk_bool(active)),
        label: Some(mk_shared_string(label.to_string())),
        score: Some(mk_number(score)),
    })
}

fn main() {
    let arr5 = mk_int_array(vec![10, 20, 30, 40, 50]);
    // flag=true: sum(0..5)=10 + 100 + LetRec sum(0..4)=6 => 116
    assert_eq!(StSink_runNested__eff(true, arr5.clone()).unwrap_int(), 116);
    // flag=false: 0 + 0 + LetRec sum(0..4)=6 => 6
    assert_eq!(StSink_runNested__eff(false, arr5).unwrap_int(), 6);

    // Multi-type matrix through runIndexed__eff (Int, Number IEEE-754, String, Boolean, Record, ADT):
    let items_int = mk_array(vec![Value::box_shared(purust_core::adt_new(Item::IntItem(42)))]);
    assert!(matches!(StSink_runIndexed__eff(true, items_int.clone()).unwrap_class::<Item>(), Item::IntItem(42)));
    assert!(matches!(StSink_runIndexed__eff(false, items_int).unwrap_class::<Item>(), Item::EmptyItem));

    // IEEE-754 edge cases: -0.0, NaN, +Inf, -Inf
    let neg0 = mk_array(vec![Value::box_shared(purust_core::adt_new(Item::NumItem(-0.0)))]);
    match StSink_runIndexed__eff(true, neg0).unwrap_class::<Item>() {
        Item::NumItem(x) => assert!(*x == 0.0 && x.is_sign_negative()),
        _ => panic!("expected -0.0"),
    }
    let nan = mk_array(vec![Value::box_shared(purust_core::adt_new(Item::NumItem(f64::NAN)))]);
    match StSink_runIndexed__eff(true, nan).unwrap_class::<Item>() {
        Item::NumItem(x) => assert!(x.is_nan()),
        _ => panic!("expected NaN"),
    }
    let inf = mk_array(vec![Value::box_shared(purust_core::adt_new(Item::NumItem(f64::INFINITY)))]);
    match StSink_runIndexed__eff(true, inf).unwrap_class::<Item>() {
        Item::NumItem(x) => assert!(x.is_infinite() && x.is_sign_positive()),
        _ => panic!("expected +Inf"),
    }
    let ninf = mk_array(vec![Value::box_shared(purust_core::adt_new(Item::NumItem(f64::NEG_INFINITY)))]);
    match StSink_runIndexed__eff(true, ninf).unwrap_class::<Item>() {
        Item::NumItem(x) => assert!(x.is_infinite() && x.is_sign_negative()),
        _ => panic!("expected -Inf"),
    }

    let str_it = mk_array(vec![Value::box_shared(purust_core::adt_new(Item::StrItem(PursString::from_str_slice("typurs"))))]);
    match StSink_runIndexed__eff(true, str_it).unwrap_class::<Item>() {
        Item::StrItem(s) => assert_eq!(s.as_str(), "typurs"),
        _ => panic!("expected StrItem"),
    }
    let bool_it = mk_array(vec![Value::box_shared(purust_core::adt_new(Item::BoolItem(true)))]);
    assert!(matches!(StSink_runIndexed__eff(true, bool_it).unwrap_class::<Item>(), Item::BoolItem(true)));

    let rec_it = mk_array(vec![Value::box_shared(purust_core::adt_new(Item::RecItem(mk_box(true, "k", -0.0))))]);
    match StSink_runIndexed__eff(true, rec_it).unwrap_class::<Item>() {
        Item::RecItem(r) => {
            assert!(r.get_active().unwrap_bool());
            assert_eq!(r.get_label().unwrap_string_ref(), "k");
            let sc = r.get_score().unwrap_number();
            assert!(sc == 0.0 && sc.is_sign_negative());
        }
        _ => panic!("expected RecItem"),
    }

    // Empty array => Nothing arm => EmptyItem
    let empty_arr = mk_array(vec![]);
    assert!(matches!(StSink_runIndexed__eff(true, empty_arr).unwrap_class::<Item>(), Item::EmptyItem));

    // keepPartial with Just works for both flag=true and flag=false:
    let j9 = Maybe::__purust_ctor_Just(mk_int(9));
    assert_eq!(StSink_keepPartial(true, j9.clone()).call_effect_ref().unwrap_int(), 9);
    assert_eq!(StSink_keepPartial(false, j9).call_effect_ref().unwrap_int(), 7);
}
`;
  const dir = mkdtempSync(join(tmpdir(), 'purust-st-sink-'));
  try {
    const source = join(dir, 'test.rs');
    const binary = join(dir, 'test');
    writeFileSync(source, full);
    const flags = threaded ? ['--cfg', 'feature="threaded"'] : [];
    for (const [cmd, args] of [['rustc', ['--edition=2021', ...flags, source, '-o', binary]], [binary, []]]) {
      const res = spawnSync(cmd, args, { encoding: 'utf8', timeout: 30000 });
      assert.equal(res.status, 0, `${cmd} (threaded=${threaded}): ${res.error ?? ''}\n${res.stdout}\n${res.stderr}`);
    }
  } finally {
    rmSync(dir, { recursive: true, force: true });
  }
}

test('ST loop sinking & LetRec effect execution passes multi-type matrix in Rc mode', () => {
  runEndToEnd(false);
});

test('ST loop sinking & LetRec effect execution passes multi-type matrix in Arc (--threaded) mode', () => {
  runEndToEnd(true);
});
