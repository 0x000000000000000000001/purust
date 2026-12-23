// Regression test: nested array traverse / foldM blocks in Maybe and Either
// must emit depth-disambiguated Rust labels ('__purust_trav_0, '__purust_trav_1,
// '__purust_foldm_0, '__purust_foldm_1) so rustc never emits label-shadowing
// warnings while preserving inner and outer short-circuit semantics.
import assert from 'node:assert/strict';
import { mkdtempSync, writeFileSync, rmSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { spawnSync } from 'node:child_process';
import { codegenModule } from '../../output/Purust.CodeGen/index.js';
import { empty } from '../../output/Data.Map/index.js';
import { Just, Nothing } from '../../output/Data.Maybe/index.js';
import { Tuple } from '../../output/Data.Tuple/index.js';
import {
  ADT,
  Any,
  Array as ArrayType,
  Func,
  Int,
  LitInt,
  LitString,
  Qualified,
  String as StringType,
  SumType,
} from '../../output/PureScript.Backend.Optimizer.CoreFn/index.js';
import {
  Abs,
  App,
  Branch,
  CtorSaturated,
  Let,
  Lit,
  Local,
  Op2,
  OpAdd,
  OpGt,
  OpIntNum,
  OpIntOrd,
  Pair,
  PrimOp,
  Typed,
  Var,
} from '../../output/PureScript.Backend.Optimizer.Syntax/index.js';

const anyTy = Any.value;
const intTy = Int.value;
const strTy = StringType.value;
const maybeTy = new ADT('Maybe', ['Data', 'Maybe', 'Maybe'], []);
const eitherTy = new ADT('Either', ['Data', 'Either', 'Either'], []);
const arrAny = new ArrayType(anyTy);

const q = (mod, name) => new Qualified(new Just(mod), name);
const qVar = (mod, name) => new Var(q(mod, name));
const param = (name, lvl) => new Tuple(new Just(name), lvl);
const loc = (name, lvl) => new Local(new Just(name), lvl);
const litI = n => new Lit(new LitInt(n));
const litS = s => new Lit(new LitString(s));
const gtI = (a, b) => new PrimOp(new Op2(new OpIntOrd(OpGt.value), a, b));
const addI = (a, b) => new PrimOp(new Op2(new OpIntNum(OpAdd.value), a, b));

const ctorJust = v => new CtorSaturated(q('Data.Maybe', 'Just'), SumType.value, 'Maybe', 'Just', [new Tuple('value0', v)]);
const ctorNothing = () => new CtorSaturated(q('Data.Maybe', 'Nothing'), SumType.value, 'Maybe', 'Nothing', []);
const ctorRight = v => new CtorSaturated(q('Data.Either', 'Right'), SumType.value, 'Either', 'Right', [new Tuple('value0', v)]);
const ctorLeft = v => new CtorSaturated(q('Data.Either', 'Left'), SumType.value, 'Either', 'Left', [new Tuple('value0', v)]);

const travCall = (appDict, fn, arr, resTy) =>
  new Typed(resTy, new App(qVar('Data.Traversable', 'traverse'), [
    qVar('Data.Traversable', 'traversableArray'),
    appDict,
    fn,
    arr,
  ]));

const foldMCall = (monDict, fn, init, arr, resTy) =>
  new Typed(resTy, new App(qVar('Data.Foldable', 'foldM'), [
    qVar('Data.Foldable', 'foldableArray'),
    monDict,
    fn,
    init,
    arr,
  ]));

const appMaybe = qVar('Data.Maybe', 'applicativeMaybe');
const appEither = qVar('Data.Either', 'applicativeEither');
const monMaybe = qVar('Data.Maybe', 'monadMaybe');
const monEither = qVar('Data.Either', 'monadEither');

// 1. Nested Maybe traverse over Array (Array Int): inner rejects <= 0, outer preserves row.
const innerTravMaybe = travCall(
  appMaybe,
  new Typed(
    new Func([intTy], maybeTy),
    new Abs([param('x', 2)], new Branch([new Pair(gtI(loc('x', 2), litI(0)), ctorJust(addI(loc('x', 2), litI(1))))], ctorNothing())),
  ),
  loc('row', 1),
  maybeTy,
);
const nestedTraverseMaybe = new Tuple(
  'nestedTraverseMaybe',
  new Typed(
    new Func([arrAny], maybeTy),
    new Abs(
      [param('matrix', 0)],
      travCall(
        appMaybe,
        new Typed(new Func([arrAny], maybeTy), new Abs([param('row', 1)], new Let(new Just('inner'), 3, innerTravMaybe, loc('inner', 3)))),
        loc('matrix', 0),
        maybeTy,
      ),
    ),
  ),
);

// 2. Nested Either traverse with inner traverse inside BOTH arr expression and step body (String error).
const innerTravEitherStep = travCall(
  appEither,
  new Typed(
    new Func([intTy], eitherTy),
    new Abs([param('x', 2)], new Branch([new Pair(gtI(loc('x', 2), litI(0)), ctorRight(loc('x', 2)))], ctorLeft(litS('neg')))),
  ),
  loc('row', 1),
  eitherTy,
);
const nestedTraverseEither = new Tuple(
  'nestedTraverseEither',
  new Typed(
    new Func([arrAny], eitherTy),
    new Abs(
      [param('matrix', 0)],
      travCall(
        appEither,
        new Typed(new Func([arrAny], eitherTy), new Abs([param('row', 1)], innerTravEitherStep)),
        loc('matrix', 0),
        eitherTy,
      ),
    ),
  ),
);

// 3. Nested Maybe foldM summing a 2D array of positive Ints.
const innerFoldMMaybe = foldMCall(
  monMaybe,
  new Typed(
    new Func([intTy, intTy], maybeTy),
    new Abs(
      [param('s', 3), param('x', 4)],
      new Branch([new Pair(gtI(loc('x', 4), litI(0)), ctorJust(addI(loc('s', 3), loc('x', 4))))], ctorNothing()),
    ),
  ),
  loc('acc', 1),
  loc('row', 2),
  maybeTy,
);
const nestedFoldMMaybe = new Tuple(
  'nestedFoldMMaybe',
  new Typed(
    new Func([arrAny], maybeTy),
    new Abs(
      [param('matrix', 0)],
      foldMCall(
        monMaybe,
        new Typed(new Func([intTy, arrAny], maybeTy), new Abs([param('acc', 1), param('row', 2)], innerFoldMMaybe)),
        litI(0),
        loc('matrix', 0),
        maybeTy,
      ),
    ),
  ),
);

// 4. Higher-order traverse (non-lambda callback) nested inside a Maybe traverse.
const hoNestedTraverseMaybe = new Tuple(
  'hoNestedTraverseMaybe',
  new Typed(
    new Func([new Func([anyTy], anyTy), arrAny], maybeTy),
    new Abs(
      [param('f', 0), param('matrix', 1)],
      travCall(
        appMaybe,
        new Typed(
          new Func([arrAny], maybeTy),
          new Abs([param('row', 2)], travCall(appMaybe, loc('f', 0), loc('row', 2), maybeTy)),
        ),
        loc('matrix', 1),
        maybeTy,
      ),
    ),
  ),
);

// 5. Cross-nested Either foldM inside Maybe traverse.
const innerFoldMEither = foldMCall(
  monEither,
  new Typed(
    new Func([intTy, intTy], eitherTy),
    new Abs(
      [param('s', 2), param('x', 3)],
      new Branch([new Pair(gtI(loc('x', 3), litI(0)), ctorRight(addI(loc('s', 2), loc('x', 3))))], ctorLeft(litS('bad'))),
    ),
  ),
  litI(0),
  loc('row', 1),
  eitherTy,
);
const crossNestedTravFoldM = new Tuple(
  'crossNestedTravFoldM',
  new Typed(
    new Func([arrAny], maybeTy),
    new Abs(
      [param('matrix', 0)],
      travCall(
        appMaybe,
        new Typed(
          new Func([arrAny], maybeTy),
          new Abs([param('row', 1)], new Let(new Just('folded'), 4, innerFoldMEither, ctorJust(loc('folded', 4)))),
        ),
        loc('matrix', 0),
        maybeTy,
      ),
    ),
  ),
);

const generated = codegenModule(empty)(empty)(
  { name: 'NestedBlockLabels', dataDecls: [], classDecls: [] },
)({
  name: 'NestedBlockLabels',
  bindings: [{
    recursive: false,
    bindings: [
      nestedTraverseMaybe,
      nestedTraverseEither,
      nestedFoldMMaybe,
      hoNestedTraverseMaybe,
      crossNestedTravFoldM,
    ],
  }],
});

// Structural assertions: every nested label carries a distinct depth suffix.
assert.doesNotMatch(generated, /'__purust_trav:/, 'must not emit unsuffixed __purust_trav label');
assert.doesNotMatch(generated, /'__purust_foldm:/, 'must not emit unsuffixed __purust_foldm label');
assert.match(generated, /'__purust_trav_0:/, 'expected outer __purust_trav_0 label');
assert.match(generated, /'__purust_trav_1:/, 'expected inner __purust_trav_1 label');
assert.match(generated, /'__purust_foldm_0:/, 'expected outer __purust_foldm_0 label');
assert.match(generated, /'__purust_foldm_1:/, 'expected inner __purust_foldm_1 label');

// Compile with rustc (intentionally keeping label-shadowing warnings enabled) and execute.
const rustHarness = `
#![allow(non_snake_case, unused_mut, unused_variables, unused_parens, dead_code, unreachable_code)]
use std::rc::Rc;

mod purust_core {
    pub use crate::{IntItemsRef, PursString, Value};
    use std::ops::Deref;
    use std::rc::Rc;

    pub enum Func1<A, R> {
        Static(fn(A) -> R),
        Shared(Rc<dyn Fn(A) -> R>),
    }
    impl<A, R> Clone for Func1<A, R> {
        fn clone(&self) -> Self {
            match self {
                Self::Static(f) => Self::Static(*f),
                Self::Shared(f) => Self::Shared(f.clone()),
            }
        }
    }
    impl<A: 'static, R: 'static> Deref for Func1<A, R> {
        type Target = dyn Fn(A) -> R;
        fn deref(&self) -> &Self::Target {
            match self {
                Self::Static(f) => f,
                Self::Shared(f) => f.as_ref(),
            }
        }
    }
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct PursString(pub &'static str);
impl PursString {
    pub const fn from_static_inline_ascii(s: &'static str) -> Self { Self(s) }
}

pub enum IntItemsRef<'a> {
    Ints32(&'a [i32]),
    Ints(&'a [i64]),
    Other,
}
impl<'a> IntItemsRef<'a> {
    pub fn from(v: &'a Value) -> Self {
        match v {
            Value::Int32Array(a) => IntItemsRef::Ints32(a),
            Value::IntArray(a) => IntItemsRef::Ints(a),
            _ => IntItemsRef::Other,
        }
    }
}

#[derive(Clone)]
pub enum Value {
    Int(i64),
    SharedString(PursString),
    Int32Array(Rc<Vec<i32>>),
    IntArray(Rc<Vec<i64>>),
    Array(Rc<Vec<Value>>),
    Func1(purust_core::Func1<Value, Value>),
    Class(Rc<dyn std::any::Any>),
}

pub type UnknownType = Value;

impl Value {
    pub fn unwrap_int(&self) -> i64 {
        match self { Value::Int(n) => *n, _ => panic!("expected Int") }
    }
    pub fn into_int(self) -> i64 { self.unwrap_int() }
    pub fn box_shared<T: 'static>(v: Rc<T>) -> Value { Value::Class(v) }
    pub fn unwrap_func1(&self) -> purust_core::Func1<Value, Value> {
        match self { Value::Func1(f) => f.clone(), _ => panic!("expected Func1") }
    }
    pub fn unwrap_class_shared<T: 'static>(&self) -> Rc<T> {
        match self {
            Value::Class(c) => c.clone().downcast::<T>().expect("downcast failed"),
            _ => panic!("expected Class"),
        }
    }
    pub fn array_len(&self) -> usize {
        match self {
            Value::Int32Array(a) => a.len(),
            Value::IntArray(a) => a.len(),
            Value::Array(a) => a.len(),
            _ => panic!("expected Array"),
        }
    }
    pub fn array_iter(&self) -> std::vec::IntoIter<Value> {
        match self {
            Value::Int32Array(a) => a.iter().map(|&n| Value::Int(n as i64)).collect::<Vec<_>>().into_iter(),
            Value::IntArray(a) => a.iter().map(|&n| Value::Int(n)).collect::<Vec<_>>().into_iter(),
            Value::Array(a) => a.as_ref().clone().into_iter(),
            _ => panic!("expected Array"),
        }
    }
}

pub fn mk_int(n: i64) -> Value { Value::Int(n) }
pub fn mk_int32_array(v: Vec<i32>) -> Value { Value::Int32Array(Rc::new(v)) }
pub fn mk_array(v: Vec<Value>) -> Value { Value::Array(Rc::new(v)) }
pub fn mk_class_shared<T: 'static>(v: Rc<T>) -> Value { Value::Class(v) }

mod Purs_Data_Maybe {
    use super::*;
    pub enum Maybe {
        Just(UnknownType),
        Nothing,
    }
    impl Maybe {
        pub fn __purust_ctor_Nothing() -> Rc<Maybe> { Rc::new(Maybe::Nothing) }
    }
}

mod Purs_Data_Either {
    use super::*;
    pub enum Either {
        Left(UnknownType),
        Right(UnknownType),
    }
}

${generated}

fn row(xs: &[i32]) -> Value { mk_int32_array(xs.to_vec()) }
fn matrix(rows: Vec<Value>) -> Value { mk_array(rows) }

fn unwrap_ints(v: &Value) -> Vec<i64> {
    v.array_iter().map(|x| x.unwrap_int()).collect()
}

fn main() {
    // 1. Nested Maybe traverse: success and inner short-circuit.
    let ok_m = NestedBlockLabels_nestedTraverseMaybe(matrix(vec![row(&[1, 2]), row(&[3])]));
    match ok_m.as_ref() {
        Purs_Data_Maybe::Maybe::Just(v) => {
            let rows: Vec<Vec<i64>> = v.array_iter().map(|r| unwrap_ints(&r)).collect();
            assert_eq!(rows, vec![vec![2, 3], vec![4]]);
        }
        Purs_Data_Maybe::Maybe::Nothing => panic!("expected Just"),
    }
    let bad_m = NestedBlockLabels_nestedTraverseMaybe(matrix(vec![row(&[1, 2]), row(&[3, 0, 5])]));
    assert!(matches!(bad_m.as_ref(), Purs_Data_Maybe::Maybe::Nothing));

    // 2. Nested Either traverse: success and Left("neg").
    let ok_e = NestedBlockLabels_nestedTraverseEither(matrix(vec![row(&[4, 5]), row(&[6])]));
    match ok_e.as_ref() {
        Purs_Data_Either::Either::Right(v) => {
            let rows: Vec<Vec<i64>> = v.array_iter().map(|r| unwrap_ints(&r)).collect();
            assert_eq!(rows, vec![vec![4, 5], vec![6]]);
        }
        Purs_Data_Either::Either::Left(_) => panic!("expected Right"),
    }
    let bad_e = NestedBlockLabels_nestedTraverseEither(matrix(vec![row(&[4]), row(&[-1])]));
    match bad_e.as_ref() {
        Purs_Data_Either::Either::Left(Value::SharedString(PursString(s))) => assert_eq!(*s, "neg"),
        _ => panic!("expected Left(\\"neg\\")"),
    }

    // 3. Nested Maybe foldM: sum and short-circuit.
    let ok_f = NestedBlockLabels_nestedFoldMMaybe(matrix(vec![row(&[10, 20]), row(&[5, 7])]));
    match ok_f.as_ref() {
        Purs_Data_Maybe::Maybe::Just(v) => assert_eq!(v.unwrap_int(), 42),
        _ => panic!("expected Just(42)"),
    }
    let bad_f = NestedBlockLabels_nestedFoldMMaybe(matrix(vec![row(&[10]), row(&[0, 5])]));
    assert!(matches!(bad_f.as_ref(), Purs_Data_Maybe::Maybe::Nothing));

    // 4. Higher-order nested Maybe traverse.
    let cb = purust_core::Func1::Static(|v: Value| {
        let n = v.unwrap_int();
        if n > 0 { mk_class_shared(Rc::new(Purs_Data_Maybe::Maybe::Just(mk_int(n * 2)))) }
        else { mk_class_shared(Purs_Data_Maybe::Maybe::__purust_ctor_Nothing()) }
    });
    let ok_ho = NestedBlockLabels_hoNestedTraverseMaybe(cb.clone(), matrix(vec![row(&[2, 3])]));
    match ok_ho.as_ref() {
        Purs_Data_Maybe::Maybe::Just(v) => {
            let rows: Vec<Vec<i64>> = v.array_iter().map(|r| unwrap_ints(&r)).collect();
            assert_eq!(rows, vec![vec![4, 6]]);
        }
        _ => panic!("expected Just([[4, 6]])"),
    }
    let bad_ho = NestedBlockLabels_hoNestedTraverseMaybe(cb, matrix(vec![row(&[2, 0])]));
    assert!(matches!(bad_ho.as_ref(), Purs_Data_Maybe::Maybe::Nothing));

    // 5. Cross-nested Either foldM inside Maybe traverse.
    let cross = NestedBlockLabels_crossNestedTravFoldM(matrix(vec![row(&[1, 2]), row(&[3, -1])]));
    match cross.as_ref() {
        Purs_Data_Maybe::Maybe::Just(v) => {
            let items: Vec<Value> = v.array_iter().collect();
            assert_eq!(items.len(), 2);
            match items[0].unwrap_class_shared::<Purs_Data_Either::Either>().as_ref() {
                Purs_Data_Either::Either::Right(n) => assert_eq!(n.unwrap_int(), 3),
                _ => panic!("expected Right(3)"),
            }
            match items[1].unwrap_class_shared::<Purs_Data_Either::Either>().as_ref() {
                Purs_Data_Either::Either::Left(Value::SharedString(PursString(s))) => assert_eq!(*s, "bad"),
                _ => panic!("expected Left(\\"bad\\")"),
            }
        }
        _ => panic!("expected Just([Right(3), Left(\\"bad\\")])"),
    }
}
`;

const dir = mkdtempSync(join(tmpdir(), 'purust-nested-labels-'));
try {
  const srcPath = join(dir, 'main.rs');
  const binPath = join(dir, 'main');
  writeFileSync(srcPath, rustHarness);
  const compile = spawnSync('rustc', ['--edition=2021', srcPath, '-o', binPath], { encoding: 'utf8' });
  assert.equal(compile.status, 0, `rustc failed:\n${compile.stderr}`);
  assert.doesNotMatch(compile.stderr, /shadows a label name/, `unexpected label-shadowing warning:\n${compile.stderr}`);
  const run = spawnSync(binPath, [], { encoding: 'utf8' });
  assert.equal(run.status, 0, `binary failed:\n${run.stderr}`);
} finally {
  rmSync(dir, { recursive: true, force: true });
}

console.log('Nested traverse/foldM Rust block labels compile without shadowing warnings and preserve short-circuit semantics.');
