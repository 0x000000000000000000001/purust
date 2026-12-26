// Multi-type regression test (Rc + Arc/--threaded) for:
// 1. Borrowing captured `Value` (`&crate::UnknownType`), `Rc<ADT>` (`&std::rc::Rc<...>` /
//    `&perceus_ptr::PerceusPtr<...>`), and `FuncN` (`&purust_core::FuncN<...>`)
//    in `Effect`/`ST` `LetRecGroup` local helpers instead of cloning by value.
// 2. Borrowing captured `Func1`/`Func2` closures in pure recursive `LetRec` and
//    `LetRecGroup` helpers and invoking directly via `.invoke(...)` without cloning,
//    while safely cloning when escaping into deferred closures or partial apps.
// Tested across Int, Number (incl. NaN/-0.0/+Inf/-Inf), String, Boolean, Record,
// and ADT in both Rc and Arc (--threaded) modes.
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
  ADT, Any, Boolean as BoolTy, Func, Int, LitBoolean, LitInt,
  Number as NumTy, Qualified, Record, Row, String as StrTy, SumType,
} from '../../output/PureScript.Backend.Optimizer.CoreFn/index.js';
import {
  Abs, App, Branch, CtorSaturated, EffectBind, EffectPure,
  LetRec, Lit, Local, Op2, OpAdd, OpIntNum, OpIntOrd, OpLt, Pair,
  PrimEffect, PrimOp, Typed, EffectRefNew, EffectRefRead, EffectRefWrite,
} from '../../output/PureScript.Backend.Optimizer.Syntax/index.js';

const M = 'BorrowCaps';
const iTy = Int.value;
const nTy = NumTy.value;
const bTy = BoolTy.value;
const sTy = StrTy.value;
const anyTy = Any.value;
const stTy = (a) => new ADT('ST', ['Control', 'Monad', 'ST', 'Internal', 'ST'], [anyTy, a]);
const payloadTy = new ADT('Payload', [M, 'Payload'], []);
const recTy = new Record(new Row([
  new Tuple('active', bTy),
  new Tuple('label', sTy),
  new Tuple('score', nTy),
], Nothing.value));
const fn1Ty = new Func([iTy], iTy);
const fn2Ty = new Func([anyTy, anyTy], anyTy);
const q = (mod, name) => new Qualified(mod === null ? Nothing.value : new Just(mod), name);
const param = (name, lvl) => new Tuple(new Just(name), lvl);
const loc = (name, lvl) => new Local(new Just(name), lvl);

// 1. Mutually recursive ST LetRecGroup capturing a Value (`env`), an Rc<Payload> (`tag`),
//    an STRef (`acc`), and a Func1 (`stepFn`).
//    runStGroup :: Value -> Payload -> (Int -> Int) -> Int -> ST r Payload
const runStGroup = new Abs(
  [param('env', 0), param('tag', 1), param('stepFn', 2), param('limit', 3)],
  new EffectBind(
    new Just('acc'),
    4,
    new PrimEffect(new EffectRefNew(new Lit(new LitInt(0)))),
    new LetRec(
      5,
      [
        new Tuple(
          'stepA',
          new Typed(
            new Func([iTy], stTy(payloadTy)),
            new Abs(
              [param('k', 6)],
              new Branch(
                [
                  new Pair(
                    new PrimOp(new Op2(new OpIntOrd(OpLt.value), loc('k', 6), loc('limit', 3))),
                    new EffectBind(
                      new Just('cur'),
                      7,
                      new PrimEffect(new EffectRefRead(loc('acc', 4))),
                      new EffectBind(
                        new Just('_u'),
                        8,
                        new PrimEffect(new EffectRefWrite(
                          loc('acc', 4),
                          new PrimOp(new Op2(
                            new OpIntNum(OpAdd.value),
                            loc('cur', 7),
                            new App(loc('stepFn', 2), [loc('k', 6)]),
                          )),
                        )),
                        new App(loc('stepB', 5), [
                          new PrimOp(new Op2(new OpIntNum(OpAdd.value), loc('k', 6), new Lit(new LitInt(1)))),
                        ]),
                      ),
                    ),
                  ),
                ],
                new EffectPure(loc('tag', 1)),
              ),
            ),
          ),
        ),
        new Tuple(
          'stepB',
          new Typed(
            new Func([iTy], stTy(payloadTy)),
            new Abs(
              [param('k', 9)],
              new Branch(
                [
                  new Pair(
                    new PrimOp(new Op2(new OpIntOrd(OpLt.value), loc('k', 9), loc('limit', 3))),
                    new EffectBind(
                      new Just('cur'),
                      10,
                      new PrimEffect(new EffectRefRead(loc('acc', 4))),
                      new EffectBind(
                        new Just('_u2'),
                        11,
                        new PrimEffect(new EffectRefWrite(
                          loc('acc', 4),
                          new PrimOp(new Op2(
                            new OpIntNum(OpAdd.value),
                            loc('cur', 10),
                            new App(loc('stepFn', 2), [loc('k', 9)]),
                          )),
                        )),
                        new App(loc('stepA', 5), [
                          new PrimOp(new Op2(new OpIntNum(OpAdd.value), loc('k', 9), new Lit(new LitInt(1)))),
                        ]),
                      ),
                    ),
                  ),
                ],
                new EffectBind(
                  new Just('tot'),
                  12,
                  new PrimEffect(new EffectRefRead(loc('acc', 4))),
                  new EffectPure(new CtorSaturated(q(M, 'PairOut'), SumType.value, 'Payload', 'PairOut', [
                    new Tuple('value0', loc('tot', 12)),
                    new Tuple('value1', loc('env', 0)),
                    new Tuple('value2', loc('tag', 1)),
                  ])),
                ),
              ),
            ),
          ),
        ),
      ],
      new App(loc('stepA', 5), [new Lit(new LitInt(0))]),
    ),
  ),
);

// 2. Pure recursive LetRec capturing a Func2 (`combine`) + escaping deferred closure
//    combining multiple types without cloning `combine` on recursive steps.
//    runPureFunc :: (Value -> Value -> Value) -> Int -> Value -> Value
const runPureFunc = new Abs(
  [param('combine', 0), param('n', 1), param('seed', 2)],
  new LetRec(
    3,
    [
      new Tuple(
        'go',
        new Typed(
          new Func([iTy, anyTy], anyTy),
          new Abs(
            [param('k', 4), param('acc', 5)],
            new Branch(
              [
                new Pair(
                  new PrimOp(new Op2(new OpIntOrd(OpLt.value), new Lit(new LitInt(0)), loc('k', 4))),
                  new App(loc('go', 3), [
                    new PrimOp(new Op2(new OpIntNum(OpAdd.value), loc('k', 4), new Lit(new LitInt(-1)))),
                    new App(loc('combine', 0), [loc('acc', 5), loc('seed', 2)]),
                  ]),
                ),
              ],
              loc('acc', 5),
            ),
          ),
        ),
      ),
    ],
    new App(loc('go', 3), [loc('n', 1), loc('seed', 2)]),
  ),
);

// 3. Pure LetRec returning a closure that captures a borrowed Func1 (`f`), ensuring
//    borrowedFuncVars are safely cloned outside `move` closures.
//    makeEscaping :: (Int -> Int) -> Int -> (Int -> Int)
const makeEscaping = new Abs(
  [param('f', 0), param('k', 1)],
  new LetRec(
    2,
    [
      new Tuple(
        'build',
        new Typed(
          new Func([iTy], fn1Ty),
          new Abs(
            [param('i', 3)],
            new Branch(
              [
                new Pair(
                  new PrimOp(new Op2(new OpIntOrd(OpLt.value), new Lit(new LitInt(0)), loc('i', 3))),
                  new App(loc('build', 2), [
                    new PrimOp(new Op2(new OpIntNum(OpAdd.value), loc('i', 3), new Lit(new LitInt(-1)))),
                  ]),
                ),
              ],
              new Abs(
                [param('x', 4)],
                new App(loc('f', 0), [new App(loc('f', 0), [loc('x', 4)])]),
              ),
            ),
          ),
        ),
      ),
    ],
    new App(loc('build', 2), [loc('k', 1)]),
  ),
);

const modExports = ['runStGroup', 'runPureFunc', 'makeEscaping'];
const dataDecls = [
  {
    name: 'Payload',
    vars: [],
    constructors: [
      { name: 'IntVal', fields: [iTy] },
      { name: 'NumVal', fields: [nTy] },
      { name: 'StrVal', fields: [sTy] },
      { name: 'BoolVal', fields: [bTy] },
      { name: 'RecVal', fields: [recTy] },
      { name: 'PairOut', fields: [iTy, anyTy, payloadTy] },
    ],
  },
];

const arities = [
  ['BorrowCaps_runStGroup', new Func([anyTy, payloadTy, fn1Ty, iTy], stTy(payloadTy))],
  ['BorrowCaps_runPureFunc', new Func([fn2Ty, iTy, anyTy], anyTy)],
  ['BorrowCaps_makeEscaping', new Func([fn1Ty, iTy], fn1Ty)],
  ['BorrowCaps_PairOut', new Func([iTy, anyTy, payloadTy], payloadTy)],
].reduce((m, [k, v]) => insert(ordString)(k)(v)(m), emptyMap);

const coreFn = { name: M, exports: modExports, dataDecls, classDecls: [], foreign: emptyMap };
const backend = {
  name: M,
  imports: [],
  exports: modExports,
  dataDecls,
  foreign: emptyMap,
  bindings: [
    { recursive: false, bindings: [new Tuple('runStGroup', runStGroup)] },
    { recursive: false, bindings: [new Tuple('runPureFunc', runPureFunc)] },
    { recursive: false, bindings: [new Tuple('makeEscaping', makeEscaping)] },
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

function extractFn(src, name) {
  const idx = src.indexOf(`pub fn ${name}(`);
  assert.notEqual(idx, -1, `missing pub fn ${name}`);
  const next = src.indexOf('\npub fn ', idx + 1);
  return next === -1 ? src.slice(idx) : src.slice(idx, next);
}

test('structural: Effect/ST LetRecGroup and pure LetRec borrow Value, Rc<ADT>, and FuncN captures', () => {
  const generated = generate(false);
  const stBody = extractFn(generated, 'BorrowCaps_runStGroup__eff');
  assert.match(stBody, /fn purs_local_5_rec_0_impl\([^)]*purs_local_0: &crate::UnknownType/, 'ST LetRecGroup should borrow Value capture by &');
  assert.match(stBody, /fn purs_local_5_rec_0_impl\([^)]*purs_local_1: &std::rc::Rc<crate::Payload>/, 'ST LetRecGroup should borrow Rc<ADT> capture by &');
  assert.match(stBody, /fn purs_local_5_rec_0_impl\([^)]*purs_local_2: &purust_core::Func1<i64, i64>/, 'ST LetRecGroup should borrow Func1 capture by &');
  assert.match(stBody, /fn purs_local_5_rec_0_impl\([^)]*purs_local_4: &crate::UnknownType/, 'ST LetRecGroup should borrow STRef capture by &');
  assert.match(stBody, /\(purs_local_2\)\.invoke\(/, 'ST LetRecGroup should invoke borrowed Func1 directly without cloning');
  assert.match(stBody, /purs_local_5_rec_1_impl\(purs_local_0, purs_local_1, purs_local_2, purs_local_3\.clone\(\), purs_local_4,/, 'Mutual ST call should forward all borrowed captures without cloning');

  const pureBody = extractFn(generated, 'BorrowCaps_runPureFunc');
  assert.match(pureBody, /fn purs_local_3_rec_0_impl\([^)]*purs_local_0: &purust_core::Func2<crate::UnknownType, crate::UnknownType, crate::UnknownType>/, 'Pure LetRec should borrow Func2 capture by &');
  assert.match(pureBody, /fn purs_local_3_rec_0_impl\([^)]*purs_local_2: &crate::UnknownType/, 'Pure LetRec should borrow Value capture by &');
  assert.match(pureBody, /\(purs_local_0\)\.invoke\(/, 'Borrowed Func2 should invoke directly without cloning');

  const escBody = extractFn(generated, 'BorrowCaps_makeEscaping');
  assert.match(escBody, /fn purs_local_2_rec_0_impl\([^)]*purs_local_0: &purust_core::Func1<i64, i64>/, 'Escaping closure builder should still borrow Func1 during recursion');
  assert.match(escBody, /\(\*purs_local_0\)\.clone\(\)/, 'Escaping move closure must clone borrowed Func1 outside closure');
});

function runEndToEnd(threaded) {
  const runtime = fileURLToPath(new URL('../../runtime/perceus_ptr/src/lib.rs', import.meta.url));
  const generated = generate(threaded);
  const preludeRaw = codegenPrelude(setFromFoldable(foldableArray)(ordString)(['active,label,score']));
  const prelude = (threaded ? threadedPrelude(preludeRaw) : preludeRaw).replace(/^#!\[allow\(warnings\)\]\n/, '');
  const modSrc = (threaded ? threadedRust(generated) : generated)
    .replace(/Purs_Control_Monad_ST_Internal::/g, '');
  const ptrTy = threaded ? 'std::sync::Arc' : 'std::rc::Rc';
  const full = `#![allow(warnings)]
#[path = "${runtime}"]
mod perceus_ptr;

${prelude}
pub mod purust_core { pub use crate::*; }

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
fn Control_Monad_ST_Internal_read_int_ref_now(r: &Value) -> i64 { Control_Monad_ST_Internal_read_ref_now(r).into_int() }
fn Control_Monad_ST_Internal_read_number_ref_now(r: &Value) -> f64 { Control_Monad_ST_Internal_read_ref_now(r).into_number() }
fn Control_Monad_ST_Internal_read_bool_ref_now(r: &Value) -> bool { Control_Monad_ST_Internal_read_ref_now(r).into_bool() }
fn Control_Monad_ST_Internal_read_char_ref_now(r: &Value) -> char { Control_Monad_ST_Internal_read_ref_now(r).into_char() }
fn Control_Monad_ST_Internal_write_int_ref_unit(v: i64, r: &Value) { Control_Monad_ST_Internal_write_ref_now(mk_int(v), r).drop_fast(); }
fn Control_Monad_ST_Internal_write_number_ref_unit(v: f64, r: &Value) { Control_Monad_ST_Internal_write_ref_now(mk_number(v), r).drop_fast(); }
fn Control_Monad_ST_Internal_write_bool_ref_unit(v: bool, r: &Value) { Control_Monad_ST_Internal_write_ref_now(mk_bool(v), r).drop_fast(); }
fn Control_Monad_ST_Internal_write_char_ref_unit(v: char, r: &Value) { Control_Monad_ST_Internal_write_ref_now(mk_char(v), r).drop_fast(); }
fn Control_Monad_ST_Internal_read_int_cell_now(c: &perceus_ptr::CellLock<Value>) -> i64 { Control_Monad_ST_Internal_read_cell_now(c).into_int() }
fn Control_Monad_ST_Internal_write_int_cell_unit(v: i64, c: &perceus_ptr::CellLock<Value>) { Control_Monad_ST_Internal_write_cell_now(mk_int(v), c).drop_fast(); }

${modSrc}

fn mk_rec(active: bool, label: &str, score: f64) -> Value {
    Record_active_label_score::into_value(Record_active_label_score {
        active: Some(mk_bool(active)),
        label: Some(mk_shared_string(label.to_string())),
        score: Some(mk_number(score)),
    })
}

fn main() {
    let inc = Func1::Static(|x: i64| x + 1);
    // Odd limit=3 terminates in stepB -> PairOut(1+2+3=6, env, tag)
    let env_rec = mk_rec(true, "ok", -0.0);
    let tag_nan = purust_core::adt_new(Payload::NumVal(f64::NAN));
    let out = BorrowCaps_runStGroup__eff(env_rec.clone(), tag_nan, inc.clone(), 3);
    match out.unwrap_class::<Payload>() {
        Payload::PairOut(tot, env, tag) => {
            assert_eq!(*tot, 6);
            assert!(env.get_active().unwrap_bool());
            assert_eq!(env.get_label().unwrap_string_ref(), "ok");
            let sc = env.get_score().unwrap_number();
            assert!(sc == 0.0 && sc.is_sign_negative());
            assert!(matches!(tag.as_ref(), Payload::NumVal(x) if x.is_nan()));
        }
        _ => panic!("expected PairOut"),
    }

    // Even limit=4 terminates in stepA -> returns tag directly (Int, -0.0, +Inf, -Inf, String, Boolean, Record)
    for tag in [
        purust_core::adt_new(Payload::IntVal(99)),
        purust_core::adt_new(Payload::NumVal(-0.0)),
        purust_core::adt_new(Payload::NumVal(f64::INFINITY)),
        purust_core::adt_new(Payload::NumVal(f64::NEG_INFINITY)),
        purust_core::adt_new(Payload::StrVal(PursString::from_str_slice("typurs"))),
        purust_core::adt_new(Payload::BoolVal(false)),
        purust_core::adt_new(Payload::RecVal(mk_rec(false, "r", 3.5))),
    ] {
        let r = BorrowCaps_runStGroup__eff(mk_int(1), tag.clone(), inc.clone(), 4);
        match (r.unwrap_class::<Payload>(), tag.as_ref()) {
            (Payload::IntVal(a), Payload::IntVal(b)) => assert_eq!(a, b),
            (Payload::NumVal(a), Payload::NumVal(b)) => {
                assert_eq!(a.to_bits(), b.to_bits());
            }
            (Payload::StrVal(a), Payload::StrVal(b)) => assert_eq!(a.as_str(), b.as_str()),
            (Payload::BoolVal(a), Payload::BoolVal(b)) => assert_eq!(a, b),
            (Payload::RecVal(a), Payload::RecVal(b)) => {
                assert_eq!(a.get_label().unwrap_string_ref(), b.get_label().unwrap_string_ref());
            }
            _ => panic!("tag mismatch"),
        }
    }

    // Pure Func2 capture (both Static and Shared closures)
    let bias = 10i64;
    let add_shared = Func2::Shared(${ptrTy}::new(move |a: Value, b: Value| mk_int(a.unwrap_int() + b.unwrap_int() + bias)));
    assert_eq!(BorrowCaps_runPureFunc(add_shared, 3, mk_int(2)).unwrap_int(), 2 + 3 * (2 + 10));

    let cat_static = Func2::Static(|a: Value, b: Value| {
        mk_shared_string(format!("{}{}", a.unwrap_string_ref(), b.unwrap_string_ref()))
    });
    assert_eq!(BorrowCaps_runPureFunc(cat_static, 3, mk_shared_string("a".to_string())).unwrap_string_ref(), "aaaa");

    // Escaping closure built after recursion over borrowed Func1 (both Static and Shared)
    let k = 5i64;
    let sh = Func1::Shared(${ptrTy}::new(move |x: i64| x + k));
    let twice = BorrowCaps_makeEscaping(sh, 4);
    assert_eq!(twice.invoke(7), 17);
}
`;
  const dir = mkdtempSync(join(tmpdir(), 'purust-borrow-caps-'));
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

test('borrowed Effect/ST & FuncN captures execute cleanly across multi-type matrix in Rc mode', () => {
  runEndToEnd(false);
});

test('borrowed Effect/ST & FuncN captures execute cleanly across multi-type matrix in Arc (--threaded) mode', () => {
  runEndToEnd(true);
});
