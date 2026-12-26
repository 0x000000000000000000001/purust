// Multi-type regression test (Rc + Arc/--threaded, dev + release) covering:
// 1. LetTailJoin fused Option guards (`OptArrayIndex`, `OptIntFromString`,
//    `OptFromString` incl. NaN/-0.0/±Inf), flat chained join flattening, and
//    outlined `#[inline(never)]` `__jp_step` clauses for large (>16) chains
//    returning Int, Number, String, Boolean, Record, and ADT payloads.
// 2. `devMode: true` vs `devMode: false` consistency for local STRef + LetRec
//    and FlatForeignObject lookup (including polymorphic `Any` return type).
// 3. Partial 3-arg `Data_Ord_ordStringImpl` emitting `PursString` params (not
//    stale `String`) and adapting cleanly to `Func2<Value, Value, Ordering>`.
import assert from 'node:assert/strict';
import test from 'node:test';
import { mkdtempSync, writeFileSync, rmSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { spawnSync } from 'node:child_process';
import { fileURLToPath } from 'node:url';
import { codegenModuleWithMode, codegenPrelude } from '../../output/Purust.CodeGen/index.js';
import { empty as emptyMap, fromFoldable as mapFromFoldable } from '../../output/Data.Map/index.js';
import { empty as emptySet, fromFoldable as setFromFoldable, singleton as singletonSet } from '../../output/Data.Set/index.js';
import { foldableArray } from '../../output/Data.Foldable/index.js';
import { ordString } from '../../output/Data.Ord/index.js';
import { ordTuple } from '../../output/Data.Tuple/index.js';
import { Just, Nothing } from '../../output/Data.Maybe/index.js';
import { Tuple } from '../../output/Data.Tuple/index.js';
import {
  ADT, Any, Array as ArrTy, Boolean as Bool, Func, Int, LitBoolean, LitInt, LitNumber,
  LitRecord, LitString, Number as Num, Prop, Qualified, Record, Row, String as Str, SumType,
} from '../../output/PureScript.Backend.Optimizer.CoreFn/index.js';
import {
  Abs, Accessor, App, Branch, CtorSaturated, EffectBind, EffectPure, GetCtorField, Let, LetRec,
  Lit, Local, Op1, Op2, OpAdd, OpArrayLength, OpEq, OpIntNum, OpIntOrd, OpIsTag,
  Pair, PrimOp, PrimUndefined, Typed, UncurriedApp, Var,
} from '../../output/PureScript.Backend.Optimizer.Syntax/index.js';
import { threadedPrelude, threadedRust } from '../../src/Purust/Threading.js';

const M = 'TailJoinFusionAndDevMode';
const iTy = Int.value;
const nTy = Num.value;
const sTy = Str.value;
const bTy = Bool.value;
const anyTy = Any.value;
const maybeTy = t => new ADT('Maybe', ['Data', 'Maybe', 'Maybe'], [t]);
const ordTy = new ADT('Ordering', ['Data', 'Ordering', 'Ordering'], []);
const objTy = new ADT('Object', ['Foreign', 'Object', 'Object'], []);
const tupleTy = (a, b) => new ADT('Tuple', ['Data', 'Tuple', 'Tuple'], [a, b]);
const boxTy = new ADT('ResBox', [M, 'ResBox'], []);
const recTy = new Record(new Row([
  new Tuple('flag', bTy),
  new Tuple('label', sTy),
  new Tuple('val', nTy),
], Nothing.value));

const q = (name, mod = M) => new Qualified(mod === null ? Nothing.value : new Just(mod), name);
const typed = (t, e) => new Typed(t, e);
const p = (name, lvl) => new Tuple(new Just(name), lvl);
const loc = (t, name, lvl) => typed(t, new Local(new Just(name), lvl));
const litI = n => typed(iTy, new Lit(new LitInt(n)));
const litN = n => typed(nTy, new Lit(new LitNumber(n)));
const litS = s => typed(sTy, new Lit(new LitString(s)));
const litB = b => typed(bTy, new Lit(new LitBoolean(b)));
const addI = (a, b) => typed(iTy, new PrimOp(new Op2(new OpIntNum(OpAdd.value), a, b)));
const decI = a => addI(a, litI(-1));
const eqI = (a, b) => typed(bTy, new PrimOp(new Op2(new OpIntOrd(OpEq.value), a, b)));
const arrLen = a => typed(iTy, new PrimOp(new Op1(OpArrayLength.value, a)));
const isJust = v => typed(bTy, new PrimOp(new Op1(new OpIsTag(q('Just', 'Data.Maybe')), v)));
const justField = v => typed(anyTy, new Accessor(v, new GetCtorField(q('Maybe', 'Data.Maybe'), SumType.value, 'Maybe', 'Just', 'value0', 0)));
const unitVal = typed(anyTy, PrimUndefined.value);

const arrIndexCall = (arr, idx) => typed(
  maybeTy(anyTy),
  new UncurriedApp(
    new Var(q('indexImpl', 'Data.Array')),
    [new Var(q('Just', 'Data.Maybe')), new Var(q('Nothing', 'Data.Maybe')), arr, idx],
  ),
);

const numFromStrCall = s => typed(
  maybeTy(nTy),
  new UncurriedApp(
    new Var(q('fromStringImpl', 'Data.Number')),
    [s, new Var(q('isFinite', 'Data.Number')), new Var(q('Just', 'Data.Maybe')), new Var(q('Nothing', 'Data.Maybe'))],
  ),
);

const intFromStrCall = s => typed(
  maybeTy(iTy),
  new UncurriedApp(
    new Var(q('fromStringAsImpl', 'Data.Int')),
    [new Var(q('Just', 'Data.Maybe')), new Var(q('Nothing', 'Data.Maybe')), litI(10), s],
  ),
);

// 1. Small 3-clause chained tail-join with OptArrayIndex + OptIntFromString + OptFromString
//    returning a multi-type Record { flag :: Boolean, label :: String, val :: Number }.
function makeSmallFusedChain() {
  const mkRec = (flag, label, val) => typed(recTy, new Lit(new LitRecord([
    new Prop('flag', flag),
    new Prop('label', label),
    new Prop('val', val),
  ])));
  const arr = loc(new ArrTy(anyTy), 'xs', 0);
  const s = loc(sTy, 's', 1);
  const n = loc(nTy, 'n', 2);

  // Final fallback returns { flag: false, label: "fallback", val: n } (preserves NaN/-0.0/±Inf)
  const fallback = mkRec(litB(false), litS('fallback'), n);

  // Clause 3: parse s as Number via OptFromString -> { flag: true, label: "num", val: parsed }
  const c3 = typed(recTy, new Let(new Just('f3'), 30,
    typed(new Func([anyTy], recTy), new Abs([p('_', 31)], fallback)),
    typed(recTy, new Let(new Just('mb3'), 32, numFromStrCall(s),
      typed(recTy, new Branch([
        new Pair(isJust(loc(maybeTy(nTy), 'mb3', 32)),
          mkRec(litB(true), litS('num'), typed(nTy, justField(loc(maybeTy(nTy), 'mb3', 32))))),
      ], typed(recTy, new App(loc(new Func([anyTy], recTy), 'f3', 30), [unitVal])))),
    )),
  ));

  // Clause 2: parse s as Int via OptIntFromString when xs.length == 1
  const c2 = typed(recTy, new Let(new Just('f2'), 20,
    typed(new Func([anyTy], recTy), new Abs([p('_', 21)], c3)),
    typed(recTy, new Branch([
      new Pair(eqI(arrLen(arr), litI(1)),
        typed(recTy, new Let(new Just('mb2'), 22, intFromStrCall(s),
          typed(recTy, new Branch([
            new Pair(isJust(loc(maybeTy(iTy), 'mb2', 22)),
              mkRec(litB(true), litS('int'), n)),
          ], typed(recTy, new App(loc(new Func([anyTy], recTy), 'f2', 20), [unitVal])))),
        ))),
    ], typed(recTy, new App(loc(new Func([anyTy], recTy), 'f2', 20), [unitVal])))),
  ));

  // Clause 1: index xs[0] via OptArrayIndex when xs.length == 2
  const c1 = typed(recTy, new Let(new Just('f1'), 10,
    typed(new Func([anyTy], recTy), new Abs([p('_', 11)], c2)),
    typed(recTy, new Branch([
      new Pair(eqI(arrLen(arr), litI(2)),
        typed(recTy, new Let(new Just('mb1'), 12, arrIndexCall(arr, litI(0)),
          typed(recTy, new Branch([
            new Pair(isJust(loc(maybeTy(anyTy), 'mb1', 12)),
              mkRec(litB(true), typed(sTy, justField(loc(maybeTy(anyTy), 'mb1', 12))), n)),
          ], typed(recTy, new App(loc(new Func([anyTy], recTy), 'f1', 10), [unitVal])))),
        ))),
    ], typed(recTy, new App(loc(new Func([anyTy], recTy), 'f1', 10), [unitVal])))),
  ));

  return typed(
    new Func([new ArrTy(anyTy), sTy, nTy], recTy),
    new Abs([p('xs', 0), p('s', 1), p('n', 2)], c1),
  );
}

// 2. Large 20-clause (>16) tail-join chain returning an ADT (`ResBox`) with
//    OptArrayIndex guards in every clause -> must outline via `__jp_step`!
function makeLargeOutlinedChain() {
  const arr = loc(new ArrTy(anyTy), 'xs', 0);
  const k = loc(iTy, 'k', 1);
  let cur = typed(boxTy, new CtorSaturated(q('Miss'), SumType.value, 'ResBox', 'Miss', []));
  for (let i = 20; i >= 1; i--) {
    const fLvl = 100 + i * 10;
    const mbLvl = fLvl + 2;
    const fName = `fail_${i}`;
    const mbName = `mb_${i}`;
    const hitExpr = typed(boxTy, new CtorSaturated(q('Hit'), SumType.value, 'ResBox', 'Hit', [
      new Tuple('value0', addI(typed(iTy, justField(loc(maybeTy(anyTy), mbName, mbLvl))), litI(i * 10))),
    ]));
    const callFail = typed(boxTy, new App(loc(new Func([anyTy], boxTy), fName, fLvl), [unitVal]));
    cur = typed(boxTy, new Let(new Just(fName), fLvl,
      typed(new Func([anyTy], boxTy), new Abs([p('_', fLvl + 1)], cur)),
      typed(boxTy, new Branch([
        new Pair(eqI(k, litI(i)),
          typed(boxTy, new Let(new Just(mbName), mbLvl, arrIndexCall(arr, litI(i - 1)),
            typed(boxTy, new Branch([
              new Pair(isJust(loc(maybeTy(anyTy), mbName, mbLvl)), hitExpr),
            ], callFail)),
          ))),
      ], callFail)),
    ));
  }
  return typed(new Func([new ArrTy(anyTy), iTy], boxTy), new Abs([p('xs', 0), p('k', 1)], cur));
}

// 3. Local STRef + LetRec loop inside an Effect/ST block (exercises devMode: true
//    no longer scalarizing `total` into `__purust_lref_` when `LetRec` isn't inlined).
const stRefLetRec = typed(
  new Func([iTy], iTy),
  new Abs([p('limit', 0)],
    typed(iTy, new App(new Var(q('run', 'Control.Monad.ST.Internal')), [
      typed(anyTy, new EffectBind(new Just('total'), 1,
        typed(anyTy, new App(new Var(q('new', 'Control.Monad.ST.Internal')), [litI(0)])),
        typed(anyTy, new LetRec(2, [
          new Tuple('go', typed(new Func([iTy], anyTy), new Abs([p('n', 3)],
            typed(anyTy, new Branch([
              new Pair(eqI(loc(iTy, 'n', 3), litI(0)),
                typed(anyTy, new App(new Var(q('read', 'Control.Monad.ST.Internal')), [loc(anyTy, 'total', 1)]))),
            ], typed(anyTy, new EffectBind(new Just('cur'), 4,
              typed(anyTy, new App(new Var(q('read', 'Control.Monad.ST.Internal')), [loc(anyTy, 'total', 1)])),
              typed(anyTy, new EffectBind(Nothing.value, 5,
                typed(anyTy, new App(new Var(q('write', 'Control.Monad.ST.Internal')), [addI(loc(iTy, 'cur', 4), loc(iTy, 'n', 3)), loc(anyTy, 'total', 1)])),
                typed(anyTy, new App(loc(new Func([iTy], anyTy), 'go', 2), [decI(loc(iTy, 'n', 3))])),
              )),
            )))),
          ))),
        ], typed(anyTy, new App(loc(new Func([iTy], anyTy), 'go', 2), [loc(iTy, 'limit', 0)])))),
      )),
    ])),
  ),
);

// 4. FlatForeignObject with polymorphic `Any` lookup return type (devMode + release).
const foLookupPoly = typed(
  new Func([new ArrTy(tupleTy(sTy, anyTy)), sTy], anyTy),
  new Abs([p('pairs', 0), p('key', 1)],
    typed(anyTy, new Let(new Just('obj'), 2,
      typed(objTy, new App(new Var(q('fromFoldable', 'Foreign.Object')), [
        new Var(q('foldableArray', 'Data.Foldable')),
        loc(new ArrTy(tupleTy(sTy, anyTy)), 'pairs', 0),
      ])),
      typed(anyTy, new App(new Var(q('lookup', 'Foreign.Object')), [
        loc(sTy, 'key', 1),
        loc(objTy, 'obj', 2),
      ])),
    )),
  ),
);

// 5. Partial 3-arg `Data_Ord_ordStringImpl` (both typed PursString->PursString->Ordering
//    and dynamically adapted Any->Any->Ordering), wrapped in a 1-arg getter so top-level
//    eta-expansion does not collapse the returned `Func2::Static`.
const ordStrDirect = typed(
  new Func([iTy], new Func([sTy, sTy], ordTy)),
  new Abs([p('_tag', 0)],
    typed(
      new Func([sTy, sTy], ordTy),
      new App(new Var(q('ordStringImpl', 'Data.Ord')), [
        new CtorSaturated(q('LT', 'Data.Ordering'), SumType.value, 'Ordering', 'LT', []),
        new CtorSaturated(q('EQ', 'Data.Ordering'), SumType.value, 'Ordering', 'EQ', []),
        new CtorSaturated(q('GT', 'Data.Ordering'), SumType.value, 'Ordering', 'GT', []),
      ]),
    ),
  ),
);

const ordStrDynamic = typed(
  new Func([iTy], new Func([anyTy, anyTy], ordTy)),
  new Abs([p('_tag', 0)],
    typed(
      new Func([anyTy, anyTy], ordTy),
      new App(new Var(q('ordStringImpl', 'Data.Ord')), [
        new CtorSaturated(q('LT', 'Data.Ordering'), SumType.value, 'Ordering', 'LT', []),
        new CtorSaturated(q('EQ', 'Data.Ordering'), SumType.value, 'Ordering', 'EQ', []),
        new CtorSaturated(q('GT', 'Data.Ordering'), SumType.value, 'Ordering', 'GT', []),
      ]),
    ),
  ),
);

const arities = mapFromFoldable(ordString)(foldableArray)([
  new Tuple('Data_Array_indexImpl', new Func([anyTy, anyTy, anyTy, iTy], maybeTy(anyTy))),
  new Tuple('Data_Number_fromStringImpl', new Func([sTy, anyTy, anyTy, anyTy], maybeTy(nTy))),
  new Tuple('Data_Int_fromStringAsImpl', new Func([anyTy, anyTy, iTy, sTy], maybeTy(iTy))),
  new Tuple('Data_Maybe_Just', new Func([anyTy], maybeTy(anyTy))),
  new Tuple('Data_Maybe_Nothing', maybeTy(anyTy)),
  new Tuple('Data_Tuple_Tuple', new Func([anyTy, anyTy], tupleTy(anyTy, anyTy))),
  new Tuple('Data_Ord_ordStringImpl', new Func([ordTy, ordTy, ordTy, sTy, sTy], ordTy)),
  new Tuple('Control_Monad_ST_Internal_run', new Func([anyTy], anyTy)),
  new Tuple('Control_Monad_ST_Internal_new', new Func([anyTy], anyTy)),
  new Tuple('Control_Monad_ST_Internal_read', new Func([anyTy], anyTy)),
  new Tuple('Control_Monad_ST_Internal_write', new Func([anyTy, anyTy], anyTy)),
  new Tuple('Foreign_Object_fromFoldable', new Func([anyTy, anyTy], objTy)),
  new Tuple('Foreign_Object_lookup', new Func([sTy, objTy], maybeTy(anyTy))),
  new Tuple(`${M}_Hit`, new Func([iTy], boxTy)),
  new Tuple(`${M}_Miss`, boxTy),
  new Tuple(`${M}_smallFusedChain`, new Func([new ArrTy(anyTy), sTy, nTy], recTy)),
  new Tuple(`${M}_largeOutlinedChain`, new Func([new ArrTy(anyTy), iTy], boxTy)),
  new Tuple(`${M}_stRefLetRec`, new Func([iTy], iTy)),
  new Tuple(`${M}_foLookupPoly`, new Func([new ArrTy(tupleTy(sTy, anyTy)), sTy], anyTy)),
  new Tuple(`${M}_ordStrDirect`, new Func([iTy], new Func([sTy, sTy], ordTy))),
  new Tuple(`${M}_ordStrDynamic`, new Func([iTy], new Func([anyTy, anyTy], ordTy))),
]);

const dataDecls = [
  { name: 'ResBox', constructors: [
    { name: 'Hit', fields: [iTy] },
    { name: 'Miss', fields: [] },
  ] },
];

const shapes = ['flag,label,val'];
const knownShapesSet = setFromFoldable(foldableArray)(ordString)(shapes);
const valueEnums = singletonSet(new Tuple('Data_Ordering', 'Ordering'));
const opts = {
  threaded: false,
  moduleValues: emptySet,
  moduleExports: emptySet,
  fieldRenames: emptyMap,
  knownRecordShapes: knownShapesSet,
  jsonSchemas: false,
  jsonLayouts: false,
  jsonArrays: false,
  uncurriedFns: emptySet,
  externalStrBorrowFns: emptyMap,
};
const coreMod = { name: M, dataDecls, classDecls: [] };
const backendMod = {
  name: M,
  imports: [],
  exports: ['smallFusedChain', 'largeOutlinedChain', 'stRefLetRec', 'foLookupPoly', 'ordStrDirect', 'ordStrDynamic'],
  bindings: [{
    recursive: false,
    bindings: [
      new Tuple('smallFusedChain', makeSmallFusedChain()),
      new Tuple('largeOutlinedChain', makeLargeOutlinedChain()),
      new Tuple('stRefLetRec', stRefLetRec),
      new Tuple('foLookupPoly', foLookupPoly),
      new Tuple('ordStrDirect', ordStrDirect),
      new Tuple('ordStrDynamic', ordStrDynamic),
    ],
  }],
};

const releaseCode = codegenModuleWithMode(false)(emptySet)(emptyMap)(emptyMap)(emptyMap)(opts)(valueEnums)(arities)(emptyMap)(coreMod)(backendMod);
const devCode = codegenModuleWithMode(true)(emptySet)(emptyMap)(emptyMap)(emptyMap)(opts)(valueEnums)(arities)(emptyMap)(coreMod)(backendMod);

test('structural codegen: LetTailJoin Option fusion, >16 clause outlining, devMode guards, and PursString ordStringImpl', () => {
  // Small chain fuses Option guards and flattens chained joins onto one ret label.
  const smallFn = releaseCode.slice(releaseCode.indexOf('pub fn TailJoinFusionAndDevMode_smallFusedChain'));
  const smallBody = smallFn.slice(0, smallFn.indexOf('\npub fn '));
  assert.match(smallBody, /if let std::option::Option::Some\(/, 'expected fused Option guard in smallFusedChain');
  assert.doesNotMatch(smallBody, /try_unwrap/, 'fused Option guards must avoid Rc::try_unwrap');
  assert.doesNotMatch(smallBody, /fn __jp_step/, 'small (<=16) tail-join chain must stay inline');

  // Large (>16) chain outlines clauses via `#[inline(never)] fn __jp_step`.
  const largeFn = releaseCode.slice(releaseCode.indexOf('pub fn TailJoinFusionAndDevMode_largeOutlinedChain'));
  const largeBody = largeFn.slice(0, largeFn.indexOf('\npub fn '));
  assert.match(largeBody, /#\[inline\(never\)\] fn __jp_step/, 'expected outlined __jp_step helper for >16 clauses');
  assert.match(largeBody, /if let std::option::Option::Some\(/, 'expected fused Option guards inside outlined clauses');

  // devMode must not emit __purust_lref_ inside a fn item or FlatForeignObject tuple.
  const devStFn = devCode.slice(devCode.indexOf('pub fn TailJoinFusionAndDevMode_stRefLetRec'));
  const devStBody = devStFn.slice(0, devStFn.indexOf('\npub fn '));
  assert.doesNotMatch(devStBody, /__purust_lref_/, 'devMode STRef+LetRec must not scalarize into __purust_lref_');
  const devFoFn = devCode.slice(devCode.indexOf('pub fn TailJoinFusionAndDevMode_foLookupPoly'));
  const devFoBody = devFoFn.slice(0, devFoFn.indexOf('\npub fn '));
  assert.doesNotMatch(devFoBody, /PurustFxBuildHasher/, 'devMode Foreign.Object must not emit FlatForeignObject tuple');

  // Release partial 3-arg ordStringImpl uses PursString, never stale String.
  assert.match(releaseCode, /\|_a0: purust_core::PursString, _a1: purust_core::PursString\|/, 'expected PursString params for ordStringImpl');
  assert.doesNotMatch(releaseCode, /\|_a0: String, _a1: String\|/, 'stale String params must not appear in ordStringImpl');
});

const runtime = fileURLToPath(new URL('../../runtime/perceus_ptr/src/lib.rs', import.meta.url));
const stubs = `
mod Purs_Data_Maybe {
    #[derive(Clone)]
    pub enum Maybe { Just(crate::UnknownType), Nothing }
    impl Maybe {
        pub fn __purust_ctor_Nothing() -> std::rc::Rc<Self> { std::rc::Rc::new(Maybe::Nothing) }
    }
    impl purust_core::PurustFreeze for Maybe {}
    purust_core::purust_impl_adt!(Maybe);
}
mod Purs_Data_Ordering {
    #[derive(Clone, Copy, Debug, PartialEq, Eq)]
    pub enum Ordering { LT, EQ, GT }
    impl purust_core::PurustFreeze for Ordering {}
    purust_core::purust_impl_adt!(Ordering);
}
mod Purs_Data_Tuple {
    #[derive(Clone)]
    pub enum Tuple { Tuple(crate::UnknownType, crate::UnknownType) }
    impl purust_core::PurustFreeze for Tuple {}
    purust_core::purust_impl_adt!(Tuple);
}
mod Purs_Data_Foldable {
    pub fn Data_Foldable_foldableArray() -> crate::UnknownType { crate::UnknownType::Unit }
}
mod Purs_Data_Number {
    pub fn Data_Number_isFinite() -> crate::UnknownType { crate::UnknownType::Unit }
    pub fn Data_Number_fromString_fast(s: &str) -> std::option::Option<f64> {
        s.parse::<f64>().ok().filter(|v| v.is_finite())
    }
    pub fn Data_Number_fromStringImpl(s: purust_core::PursString, _f: crate::UnknownType, _j: crate::UnknownType, _n: crate::UnknownType) -> std::rc::Rc<crate::Purs_Data_Maybe::Maybe> {
        match Data_Number_fromString_fast(s.as_str()) {
            Some(v) => std::rc::Rc::new(crate::Purs_Data_Maybe::Maybe::Just(crate::mk_number(v))),
            None => std::rc::Rc::new(crate::Purs_Data_Maybe::Maybe::Nothing),
        }
    }
}
mod Purs_Data_Int {
    pub fn Data_Int_fromStringAsImpl(_j: crate::UnknownType, _n: crate::UnknownType, radix: i64, s: purust_core::PursString) -> std::rc::Rc<crate::Purs_Data_Maybe::Maybe> {
        match i32::from_str_radix(s.as_str(), radix as u32) {
            Ok(v) => std::rc::Rc::new(crate::Purs_Data_Maybe::Maybe::Just(crate::mk_int(v as i64))),
            Err(_) => std::rc::Rc::new(crate::Purs_Data_Maybe::Maybe::Nothing),
        }
    }
}
mod Purs_Data_Array {
    pub fn Data_Array_indexImpl(_j: crate::UnknownType, _n: crate::UnknownType, arr: crate::UnknownType, idx: i64) -> std::rc::Rc<crate::Purs_Data_Maybe::Maybe> {
        match arr.array_get_opt(idx) {
            Some(v) => std::rc::Rc::new(crate::Purs_Data_Maybe::Maybe::Just(v)),
            None => std::rc::Rc::new(crate::Purs_Data_Maybe::Maybe::Nothing),
        }
    }
}
mod Purs_Data_Ord {
    pub fn Data_Ord_ordStringImpl(lt: crate::Purs_Data_Ordering::Ordering, eq: crate::Purs_Data_Ordering::Ordering, gt: crate::Purs_Data_Ordering::Ordering, a: purust_core::PursString, b: purust_core::PursString) -> crate::Purs_Data_Ordering::Ordering {
        match a.as_str().cmp(b.as_str()) {
            std::cmp::Ordering::Less => lt,
            std::cmp::Ordering::Equal => eq,
            std::cmp::Ordering::Greater => gt,
        }
    }
}
mod Purs_Control_Monad_ST_Internal {
    pub struct StCell(pub crate::perceus_ptr::CellLock<crate::UnknownType>);
    impl purust_core::PurustFreeze for StCell {}
    pub fn Control_Monad_ST_Internal_run(eff: crate::UnknownType) -> crate::UnknownType { eff.unwrap_func1()(crate::UnknownType::Unit) }
    pub fn Control_Monad_ST_Internal_new_now(v: crate::UnknownType) -> crate::UnknownType {
        crate::Value::box_shared(std::rc::Rc::new(StCell(crate::perceus_ptr::CellLock::new(v))))
    }
    pub fn Control_Monad_ST_Internal_read_ref_now(r: &crate::UnknownType) -> crate::UnknownType {
        r.unwrap_class::<StCell>().0.lock().clone()
    }
    pub fn Control_Monad_ST_Internal_write_ref_now(v: crate::UnknownType, r: &crate::UnknownType) -> crate::UnknownType {
        *r.unwrap_class::<StCell>().0.lock() = v.clone();
        v
    }
    pub fn Control_Monad_ST_Internal_read_int_ref_now(r: &crate::UnknownType) -> i64 { Control_Monad_ST_Internal_read_ref_now(r).into_int() }
    pub fn Control_Monad_ST_Internal_read_number_ref_now(r: &crate::UnknownType) -> f64 { Control_Monad_ST_Internal_read_ref_now(r).into_number() }
    pub fn Control_Monad_ST_Internal_read_bool_ref_now(r: &crate::UnknownType) -> bool { Control_Monad_ST_Internal_read_ref_now(r).into_bool() }
    pub fn Control_Monad_ST_Internal_read_char_ref_now(r: &crate::UnknownType) -> char { Control_Monad_ST_Internal_read_ref_now(r).into_char() }
    pub fn Control_Monad_ST_Internal_write_int_ref_unit(v: i64, r: &crate::UnknownType) { Control_Monad_ST_Internal_write_ref_now(crate::mk_int(v), r).drop_fast(); }
    pub fn Control_Monad_ST_Internal_write_number_ref_unit(v: f64, r: &crate::UnknownType) { Control_Monad_ST_Internal_write_ref_now(crate::mk_number(v), r).drop_fast(); }
    pub fn Control_Monad_ST_Internal_write_bool_ref_unit(v: bool, r: &crate::UnknownType) { Control_Monad_ST_Internal_write_ref_now(crate::mk_bool(v), r).drop_fast(); }
    pub fn Control_Monad_ST_Internal_write_char_ref_unit(v: char, r: &crate::UnknownType) { Control_Monad_ST_Internal_write_ref_now(crate::mk_char(v), r).drop_fast(); }
    pub fn Control_Monad_ST_Internal_new(v: crate::UnknownType) -> crate::UnknownType {
        crate::UnknownType::Func1(purust_core::Func1::Shared(std::rc::Rc::new(move |_| Control_Monad_ST_Internal_new_now(v.clone()))))
    }
    pub fn Control_Monad_ST_Internal_read(r: crate::UnknownType) -> crate::UnknownType {
        crate::UnknownType::Func1(purust_core::Func1::Shared(std::rc::Rc::new(move |_| Control_Monad_ST_Internal_read_ref_now(&r))))
    }
    pub fn Control_Monad_ST_Internal_write(v: crate::UnknownType, r: crate::UnknownType) -> crate::UnknownType {
        crate::UnknownType::Func1(purust_core::Func1::Shared(std::rc::Rc::new(move |_| Control_Monad_ST_Internal_write_ref_now(v.clone(), &r))))
    }
}
mod Purs_Foreign_Object {
    pub type Object = purust_core::SharedRecord;
    pub fn Foreign_Object_fromFoldable(_dict: crate::UnknownType, arr: crate::UnknownType) -> std::rc::Rc<Object> {
        let mut fields = purust_core::RecordFields::new();
        for el in arr.array_iter() {
            let crate::Purs_Data_Tuple::Tuple::Tuple(ref k, ref v) = *el.unwrap_class::<crate::Purs_Data_Tuple::Tuple>();
            fields.insert_str(k.unwrap_string_ref(), v.clone());
        }
        std::rc::Rc::new(purust_core::SharedRecord::from_fields(fields))
    }
    pub fn Foreign_Object_lookup(k: purust_core::PursString, obj: std::rc::Rc<Object>) -> std::rc::Rc<crate::Purs_Data_Maybe::Maybe> {
        match obj.get(k.as_str()) {
            Some(v) => std::rc::Rc::new(crate::Purs_Data_Maybe::Maybe::Just(v)),
            None => std::rc::Rc::new(crate::Purs_Data_Maybe::Maybe::Nothing),
        }
    }
}
use Purs_Data_Maybe::*;
use Purs_Data_Ordering::*;
use Purs_Data_Tuple::*;
use Purs_Data_Foldable::*;
use Purs_Data_Number::*;
use Purs_Data_Int::*;
use Purs_Data_Array::*;
use Purs_Data_Ord::*;
use Purs_Control_Monad_ST_Internal::*;
use Purs_Foreign_Object::*;
`;

const mainBody = `
fn main() {
    // 1. Small fused tail-join across String, Int, Number (incl. NaN, -0.0, ±Inf), Boolean, Record
    let r1 = TailJoinFusionAndDevMode_smallFusedChain(
        mk_array(vec![mk_shared_string("alpha"), mk_shared_string("beta")]),
        PursString::from_str_slice("ignored"),
        -0.0_f64,
    );
    assert_eq!(r1.__purust_field_borrow("flag").unwrap().unwrap_bool(), true);
    assert_eq!(r1.__purust_field_borrow("label").unwrap().unwrap_string_ref(), "alpha");
    let v1 = r1.__purust_field_borrow("val").unwrap().unwrap_number();
    assert!(v1 == 0.0 && v1.is_sign_negative());

    let r2 = TailJoinFusionAndDevMode_smallFusedChain(
        mk_array(vec![mk_int(1)]),
        PursString::from_str_slice("42"),
        f64::INFINITY,
    );
    assert_eq!(r2.__purust_field_borrow("label").unwrap().unwrap_string_ref(), "int");
    let v2 = r2.__purust_field_borrow("val").unwrap().unwrap_number();
    assert!(v2.is_infinite() && v2.is_sign_positive());

    let r3 = TailJoinFusionAndDevMode_smallFusedChain(
        mk_array(vec![]),
        PursString::from_str_slice("3.5"),
        f64::NAN,
    );
    assert_eq!(r3.__purust_field_borrow("label").unwrap().unwrap_string_ref(), "num");
    assert_eq!(r3.__purust_field_borrow("val").unwrap().unwrap_number(), 3.5);

    let r4 = TailJoinFusionAndDevMode_smallFusedChain(
        mk_array(vec![]),
        PursString::from_str_slice("nope"),
        f64::NEG_INFINITY,
    );
    assert_eq!(r4.__purust_field_borrow("flag").unwrap().unwrap_bool(), false);
    assert_eq!(r4.__purust_field_borrow("label").unwrap().unwrap_string_ref(), "fallback");
    let v4 = r4.__purust_field_borrow("val").unwrap().unwrap_number();
    assert!(v4.is_infinite() && v4.is_sign_negative());

    let r5 = TailJoinFusionAndDevMode_smallFusedChain(
        mk_array(vec![]),
        PursString::from_str_slice("nope"),
        f64::NAN,
    );
    assert!(r5.__purust_field_borrow("val").unwrap().unwrap_number().is_nan());

    // 2. Large (>16) outlined tail-join chain returning ADT
    let nums = mk_array((1..=20).map(|i| mk_int(i)).collect());
    match TailJoinFusionAndDevMode_largeOutlinedChain(nums.clone(), 1).as_ref() {
        ResBox::Hit(v) => assert_eq!(*v, 11),
        _ => panic!("expected Hit(11)"),
    }
    match TailJoinFusionAndDevMode_largeOutlinedChain(nums.clone(), 20).as_ref() {
        ResBox::Hit(v) => assert_eq!(*v, 220),
        _ => panic!("expected Hit(220)"),
    }
    match TailJoinFusionAndDevMode_largeOutlinedChain(nums, 99).as_ref() {
        ResBox::Miss => {}
        _ => panic!("expected Miss"),
    }

    // 3. STRef + LetRec loop (sum 1..=10 = 55)
    assert_eq!(TailJoinFusionAndDevMode_stRefLetRec(10), 55);

    // 4. Foreign.Object lookup returning polymorphic Any (Maybe)
    let pairs = mk_array(vec![
        Value::box_shared(std::rc::Rc::new(Tuple::Tuple(mk_shared_string("k"), mk_int(77)))),
    ]);
    let found = TailJoinFusionAndDevMode_foLookupPoly(pairs.clone(), PursString::from_str_slice("k"));
    match found.unwrap_class::<Maybe>() {
        Maybe::Just(v) => assert_eq!(v.unwrap_int(), 77),
        _ => panic!("expected Just(77)"),
    }
    let missing = TailJoinFusionAndDevMode_foLookupPoly(pairs, PursString::from_str_slice("z"));
    assert!(matches!(missing.unwrap_class::<Maybe>(), Maybe::Nothing));

    // 5. Partial 3-arg ordStringImpl (PursString direct & dynamic Value)
    let cmp_d = TailJoinFusionAndDevMode_ordStrDirect(0);
    assert_eq!(cmp_d(PursString::from_str_slice("a"), PursString::from_str_slice("b")), Ordering::LT);
    assert_eq!(cmp_d(PursString::from_str_slice("b"), PursString::from_str_slice("b")), Ordering::EQ);
    assert_eq!(cmp_d(PursString::from_str_slice("z"), PursString::from_str_slice("a")), Ordering::GT);

    let cmp_v = TailJoinFusionAndDevMode_ordStrDynamic(0);
    assert_eq!(cmp_v(mk_shared_string("a"), mk_shared_string("b")), Ordering::LT);
    assert_eq!(cmp_v(mk_shared_string("z"), mk_shared_string("a")), Ordering::GT);
}
`;

for (const [label, modCode] of [['release', releaseCode], ['dev', devCode]]) {
  for (const threaded of [false, true]) {
    test(`executes cleanly in ${label} mode (${threaded ? 'Arc' : 'Rc'})`, () => {
      const dir = mkdtempSync(join(tmpdir(), 'purust-tj-dev-'));
      try {
        const source = join(dir, 'test.rs');
        const binary = join(dir, 'test');
        const rawPrelude = codegenPrelude(knownShapesSet);
        const core = threaded ? threadedPrelude(rawPrelude) : rawPrelude;
        const body = `extern crate self as purust_core;\n#[path = ${JSON.stringify(runtime)}]\nmod perceus_ptr;\n${stubs}\n${modCode}\n${mainBody}`;
        writeFileSync(source, core + '\n' + (threaded ? threadedRust(body) : body));
        const flags = threaded ? ['--cfg', 'feature="threaded"'] : [];
        for (const [cmd, args] of [['rustc', ['--edition=2021', ...flags, source, '-o', binary]], [binary, []]]) {
          const res = spawnSync(cmd, args, { encoding: 'utf8', timeout: 30000 });
          assert.equal(res.status, 0, `${cmd} (${label}, threaded=${threaded}): ${res.error ?? ''}\n${res.stdout}\n${res.stderr}`);
        }
      } finally {
        rmSync(dir, { recursive: true, force: true });
      }
    });
  }
}
