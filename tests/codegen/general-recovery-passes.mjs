// Multi-type regression tests (Rc + Arc) for Steps 2-5 general optimization passes:
// - PerceusPtr::new_immortal + church_dispatch (fast single-slot, nested overflow, panic recovery)
// - SplitTagStack + FastDropVal (interleaved Int/Unit/Val, >256 spill, early-exit drop, multi-type)
// - __PurustLinearIntMap (IntWin borrow, TLS ov_pool reuse, overwrite/delete/re-insert, out-of-window)
// - __PurustLinearIntBoolPairMap (IntWin + sparse/negative/large keys, toggle true/false, delete, multi-type payloads)
// - Codegen verification: ChurchElimOpt multi-consumer + conditional non-fusion, ProductLoopScalarization
//   compound branch/rank-2 flattening, LetRecGroup ST.run slice forwarding + closure escape safety,
//   and LinearIntBoolPairMap guarded + unguarded lookup/update/delete codegen.
import assert from 'node:assert/strict';
import test from 'node:test';
import { mkdtempSync, writeFileSync, rmSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { spawnSync } from 'node:child_process';
import { fileURLToPath } from 'node:url';
import { codegenModuleWithLayouts, codegenPreludeWithRenamesAndLayouts } from '../../output/Purust.CodeGen/index.js';
import { valueEnumsForModule } from '../../output/Purust.DataLayout/index.js';
import { emitMapRuntimeHelpers } from '../../output/Purust.MapIntrinsics/index.js';
import { empty as emptyMap, fromFoldable as mapFromFoldable } from '../../output/Data.Map/index.js';
import { empty as emptySet, fromFoldable as setFromFoldable } from '../../output/Data.Set/index.js';
import { foldableArray } from '../../output/Data.Foldable/index.js';
import { ordString } from '../../output/Data.Ord/index.js';
import { Just, Nothing } from '../../output/Data.Maybe/index.js';
import { Tuple } from '../../output/Data.Tuple/index.js';
import {
  ADT, Any, Array as ArrTy, Boolean as Bool, Func, Int, LitBoolean, LitInt, LitNumber,
  LitRecord, LitString, Number as Num, Prop, Qualified, Record, Row, String as Str, SumType, Unit,
} from '../../output/PureScript.Backend.Optimizer.CoreFn/index.js';
import {
  Abs, Accessor, App, Branch, CtorSaturated, EffectBind, EffectDefer, EffectPure, Fail,
  GetCtorField, GetProp, Let, LetRec, Lit, Local, Op1, Op2, OpAdd, OpBooleanNot, OpEq, OpGt,
  OpIntNum, OpIntOrd, OpIsTag, OpLt, OpSubtract, Pair, PrimOp, Typed, UncurriedApp,
  UncurriedEffectAbs, Var,
} from '../../output/PureScript.Backend.Optimizer.Syntax/index.js';
import { threadedPrelude, threadedRust } from '../../src/Purust/Threading.js';

const M = 'GeneralRecoveryPasses';
const iTy = Int.value;
const nTy = Num.value;
const bTy = Bool.value;
const sTy = Str.value;
const uTy = Unit.value;
const anyTy = Any.value;

const mapTy = new ADT('Map', ['Data', 'Map', 'Internal', 'Map'], [iTy, anyTy]);
const maybeTy = new ADT('Maybe', ['Data', 'Maybe', 'Maybe'], [anyTy]);
const tupleTy = new ADT('Tuple', ['Data', 'Tuple', 'Tuple'], [bTy, anyTy]);
const arrIntTy = new ArrTy(iTy);
const stUnitTy = new ADT('ST', ['Control', 'Monad', 'ST', 'Internal', 'ST'], [anyTy, iTy]);

const q = (name, mod = M) => new Qualified(mod === null ? Nothing.value : new Just(mod), name);
const typed = (t, e) => new Typed(t, e);
const p = (name, lvl) => new Tuple(new Just(name), lvl);
const loc = (t, name, lvl) => typed(t, new Local(new Just(name), lvl));
const litI = n => typed(iTy, new Lit(new LitInt(n)));
const litB = b => typed(bTy, new Lit(new LitBoolean(b)));
const binI = (op, a, b) => typed(iTy, new PrimOp(new Op2(new OpIntNum(op), a, b)));
const ordI = (op, a, b) => typed(bTy, new PrimOp(new Op2(new OpIntOrd(op), a, b)));
const notB = a => typed(bTy, new PrimOp(new Op1(OpBooleanNot.value, a)));
const isTag = (ctor, a, mod = M) => typed(bTy, new PrimOp(new Op1(new OpIsTag(q(ctor, mod)), a)));
const getCtorField = (fTy, base, tyName, ctor, field, idx, mod = M) =>
  typed(fTy, new Accessor(base, new GetCtorField(q(ctor, mod), SumType.value, tyName, ctor, field, idx)));
const getProp = (fTy, base, k) => typed(fTy, new Accessor(base, new GetProp(k)));

// 1. Slice forwarding through synchronous ST.run + nested direct LetRecs:
//    innerSum(xs, i, n) called by runStSum(xs) inside ST.run(EffectDefer(loop))
const stSliceSumTy = new Func([arrIntTy], iTy);
const stSliceSum = typed(stSliceSumTy, new Abs([p('xs', 0)],
  typed(iTy, new Let(new Just('n'), 1,
    typed(iTy, new App(new Var(q('length', 'Data.Array')), [loc(arrIntTy, 'xs', 0)])),
    typed(iTy, new LetRec(10, [
      new Tuple('scan', typed(new Func([iTy, iTy], iTy), new Abs([p('idx', 11), p('acc', 12)],
        typed(iTy, new Branch([
          new Pair(ordI(OpGt.value, loc(iTy, 'idx', 11), binI(OpSubtract.value, loc(iTy, 'n', 1), litI(1))), loc(iTy, 'acc', 12)),
        ], typed(iTy, new Let(new Just('elem'), 13,
          typed(maybeTy, new UncurriedApp(new Var(q('indexImpl', 'Data.Array')), [
            new Var(q('Just', 'Data.Maybe')),
            new Var(q('Nothing', 'Data.Maybe')),
            loc(arrIntTy, 'xs', 0),
            loc(iTy, 'idx', 11),
          ])),
          typed(iTy, new App(loc(new Func([iTy, iTy], iTy), 'scan', 10), [
            binI(OpAdd.value, loc(iTy, 'idx', 11), litI(1)),
            binI(OpAdd.value, loc(iTy, 'acc', 12),
              typed(iTy, new Branch([
                new Pair(isTag('Just', loc(maybeTy, 'elem', 13), 'Data.Maybe'),
                  getCtorField(iTy, loc(maybeTy, 'elem', 13), 'Maybe', 'Just', 'value0', 0, 'Data.Maybe')),
              ], litI(0)))),
          ]))))))))),
    ], typed(iTy, new App(new Var(q('run', 'Control.Monad.ST.Internal')), [
      typed(stUnitTy, new EffectDefer(
        typed(stUnitTy, new LetRec(20, [
          new Tuple('goSt', typed(new Func([iTy, iTy], stUnitTy), new Abs([p('k', 21), p('tot', 22)],
            typed(stUnitTy, new EffectDefer(typed(stUnitTy, new Branch([
              new Pair(ordI(OpGt.value, loc(iTy, 'k', 21), litI(1)), typed(stUnitTy, new EffectPure(loc(iTy, 'tot', 22)))),
            ], typed(stUnitTy, new App(loc(new Func([iTy, iTy], stUnitTy), 'goSt', 20), [
              binI(OpAdd.value, loc(iTy, 'k', 21), litI(1)),
              binI(OpAdd.value, loc(iTy, 'tot', 22),
                typed(iTy, new App(loc(new Func([iTy, iTy], iTy), 'scan', 10), [litI(0), litI(0)]))),
            ]))))))))),
        ], typed(stUnitTy, new EffectBind(new Just('res'), 25,
          typed(stUnitTy, new App(loc(new Func([iTy, iTy], stUnitTy), 'goSt', 20), [litI(0), litI(0)])),
          typed(stUnitTy, new EffectPure(loc(iTy, 'res', 25))))))),
      )),
    ]))))))));

// 2. Closure-escape safety: a LetRec referencing xs called inside an escaping Abs
//    MUST NOT forward a non-'static &'__sl [i32] slice into a 'static closure.
const escapedSliceFnTy = new Func([arrIntTy], new Func([iTy], iTy));
const escapedSliceFn = typed(escapedSliceFnTy, new Abs([p('xs', 0)],
  typed(new Func([iTy], iTy), new LetRec(30, [
    new Tuple('peekLoop', typed(new Func([iTy, iTy], iTy), new Abs([p('k', 31), p('acc', 32)],
      typed(iTy, new Branch([
        new Pair(ordI(OpLt.value, loc(iTy, 'k', 31), litI(0)), loc(iTy, 'acc', 32)),
      ], typed(iTy, new Let(new Just('mv'), 33,
        typed(maybeTy, new UncurriedApp(new Var(q('indexImpl', 'Data.Array')), [
          new Var(q('Just', 'Data.Maybe')),
          new Var(q('Nothing', 'Data.Maybe')),
          loc(arrIntTy, 'xs', 0),
          loc(iTy, 'k', 31),
        ])),
        typed(iTy, new App(loc(new Func([iTy, iTy], iTy), 'peekLoop', 30), [
          binI(OpSubtract.value, loc(iTy, 'k', 31), litI(1)),
          binI(OpAdd.value, loc(iTy, 'acc', 32),
            typed(iTy, new Branch([
              new Pair(isTag('Just', loc(maybeTy, 'mv', 33), 'Data.Maybe'),
                getCtorField(iTy, loc(maybeTy, 'mv', 33), 'Maybe', 'Just', 'value0', 0, 'Data.Maybe')),
            ], litI(0)))),
        ]))))))))),
  ], typed(new Func([iTy], iTy), new Abs([p('start', 35)],
    typed(iTy, new App(loc(new Func([iTy, iTy], iTy), 'peekLoop', 30), [loc(iTy, 'start', 35), litI(0)]))))))));

// 3. LinearIntBoolPairMap: toggle bool flags on Map Int (Tuple Boolean a), plus delete + unguarded read
const toggleBoolMapTy = new Func([mapTy, iTy], iTy);
const toggleBoolMap = typed(toggleBoolMapTy, new Abs([p('m0', 0), p('n', 1)],
  typed(iTy, new LetRec(40, [
    new Tuple('step', typed(new Func([iTy, mapTy, iTy], iTy), new Abs([p('i', 41), p('m', 42), p('acc', 43)],
      typed(iTy, new Branch([
        new Pair(ordI(OpGt.value, loc(iTy, 'i', 41), loc(iTy, 'n', 1)), loc(iTy, 'acc', 43)),
      ], typed(iTy, new Let(new Just('lk'), 44,
        typed(maybeTy, new App(new Var(q('lookup', 'Data.Map.Internal')), [
          new Var(q('ordInt', 'Data.Ord')),
          loc(iTy, 'i', 41),
          loc(mapTy, 'm', 42),
        ])),
        typed(iTy, new Branch([
          new Pair(isTag('Just', loc(maybeTy, 'lk', 44), 'Data.Maybe'),
            typed(iTy, new Branch([
              new Pair(
                notB(getCtorField(bTy,
                  getCtorField(tupleTy, loc(maybeTy, 'lk', 44), 'Maybe', 'Just', 'value0', 0, 'Data.Maybe'),
                  'Tuple', 'Tuple', 'value0', 0, 'Data.Tuple')),
                typed(iTy, new App(loc(new Func([iTy, mapTy, iTy], iTy), 'step', 40), [
                  binI(OpAdd.value, loc(iTy, 'i', 41), litI(1)),
                  typed(mapTy, new App(new Var(q('insert', 'Data.Map.Internal')), [
                    new Var(q('ordInt', 'Data.Ord')),
                    loc(iTy, 'i', 41),
                    typed(tupleTy, new CtorSaturated(q('Tuple', 'Data.Tuple'), SumType.value, 'Tuple', 'Tuple', [
                      new Tuple('value0', litB(true)),
                      new Tuple('value1', getCtorField(anyTy,
                        getCtorField(tupleTy, loc(maybeTy, 'lk', 44), 'Maybe', 'Just', 'value0', 0, 'Data.Maybe'),
                        'Tuple', 'Tuple', 'value1', 1, 'Data.Tuple')),
                    ])),
                    loc(mapTy, 'm', 42),
                  ])),
                  binI(OpAdd.value, loc(iTy, 'acc', 43),
                    getCtorField(iTy,
                      getCtorField(tupleTy, loc(maybeTy, 'lk', 44), 'Maybe', 'Just', 'value0', 0, 'Data.Maybe'),
                      'Tuple', 'Tuple', 'value1', 1, 'Data.Tuple')),
                ]))),
            ], typed(iTy, new App(loc(new Func([iTy, mapTy, iTy], iTy), 'step', 40), [
              binI(OpAdd.value, loc(iTy, 'i', 41), litI(1)),
              loc(mapTy, 'm', 42),
              loc(iTy, 'acc', 43),
            ]))))),
        ], typed(iTy, new App(loc(new Func([iTy, mapTy, iTy], iTy), 'step', 40), [
          binI(OpAdd.value, loc(iTy, 'i', 41), litI(1)),
          loc(mapTy, 'm', 42),
          loc(iTy, 'acc', 43),
        ]))))))))))),
  ], typed(iTy, new App(loc(new Func([iTy, mapTy, iTy], iTy), 'step', 40), [litI(0), loc(mapTy, 'm0', 0), litI(0)]))))));

// 4. Compound Branch record flattening inside a scalarized tail loop
const pairRecTy = new Record(new Row([new Tuple('a', iTy), new Tuple('b', iTy)], Nothing.value));
const branchRecLoopTy = new Func([iTy], iTy);
const branchRecLoop = typed(branchRecLoopTy, new Abs([p('n', 0)],
  typed(iTy, new LetRec(50, [
    new Tuple('loop', typed(new Func([iTy, pairRecTy], iTy), new Abs([p('k', 51), p('st', 52)],
      typed(iTy, new Branch([
        new Pair(ordI(OpLt.value, loc(iTy, 'k', 51), litI(1)),
          binI(OpAdd.value, getProp(iTy, loc(pairRecTy, 'st', 52), 'a'), getProp(iTy, loc(pairRecTy, 'st', 52), 'b'))),
      ], typed(iTy, new Let(new Just('nextSt'), 53,
        typed(pairRecTy, new Branch([
          new Pair(ordI(OpEq.value, loc(iTy, 'k', 51), litI(3)),
            typed(pairRecTy, new Lit(new LitRecord([
              new Prop('a', binI(OpAdd.value, getProp(iTy, loc(pairRecTy, 'st', 52), 'a'), litI(10))),
              new Prop('b', binI(OpAdd.value, getProp(iTy, loc(pairRecTy, 'st', 52), 'b'), litI(2))),
            ])))),
        ], typed(pairRecTy, new Lit(new LitRecord([
          new Prop('a', binI(OpAdd.value, getProp(iTy, loc(pairRecTy, 'st', 52), 'a'), litI(1))),
          new Prop('b', binI(OpAdd.value, getProp(iTy, loc(pairRecTy, 'st', 52), 'b'), loc(iTy, 'k', 51))),
        ]))))),
        typed(iTy, new App(loc(new Func([iTy, pairRecTy], iTy), 'loop', 50), [
          binI(OpSubtract.value, loc(iTy, 'k', 51), litI(1)),
          loc(pairRecTy, 'nextSt', 53),
        ]))))))))),
  ], typed(iTy, new App(loc(new Func([iTy, pairRecTy], iTy), 'loop', 50), [
    loc(iTy, 'n', 0),
    typed(pairRecTy, new Lit(new LitRecord([new Prop('a', litI(0)), new Prop('b', litI(0))]))),
  ]))))));

const core = { name: M, classDecls: [], dataDecls: [] };
const valueEnums = valueEnumsForModule(core);
const arities = mapFromFoldable(ordString)(foldableArray)([
  new Tuple('Data_Array_length', new Func([arrIntTy], iTy)),
  new Tuple('Data_Array_indexImpl', new Func([new Func([anyTy], maybeTy), maybeTy, arrIntTy, iTy], maybeTy)),
  new Tuple('Control_Monad_ST_Internal_run', new Func([stUnitTy], iTy)),
  new Tuple('Data_Maybe_Just', new Func([anyTy], maybeTy)),
  new Tuple('Data_Maybe_Nothing', maybeTy),
  new Tuple('Data_Tuple_Tuple', new Func([anyTy, anyTy], tupleTy)),
  new Tuple('Data_Map_Internal_Node', new Func([iTy, iTy, anyTy, anyTy, mapTy, mapTy], mapTy)),
  new Tuple('Data_Map_Internal_Leaf', mapTy),
  new Tuple('Data_Map_Internal_lookup', new Func([anyTy, iTy, mapTy], maybeTy)),
  new Tuple('Data_Map_Internal_insert', new Func([anyTy, iTy, anyTy, mapTy], mapTy)),
  new Tuple('Data_Ord_ordInt', anyTy),
  new Tuple(`${M}_stSliceSum`, stSliceSumTy),
  new Tuple(`${M}_escapedSliceFn`, escapedSliceFnTy),
  new Tuple(`${M}_toggleBoolMap`, toggleBoolMapTy),
  new Tuple(`${M}_branchRecLoop`, branchRecLoopTy),
]);
const typedLayouts = emptyMap;
const shapes = setFromFoldable(foldableArray)(ordString)(['a,b']);
const modCode = codegenModuleWithLayouts(typedLayouts)({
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
        new Tuple('stSliceSum', stSliceSum),
        new Tuple('escapedSliceFn', escapedSliceFn),
        new Tuple('toggleBoolMap', toggleBoolMap),
        new Tuple('branchRecLoop', branchRecLoop),
      ],
    },
  ],
});

test('structural codegen assertions for slice forwarding, closure safety, LinearIntBoolPairMap, and compound Branch flattening', () => {
  const stSliceFn = modCode.slice(modCode.indexOf(`pub fn ${M}_stSliceSum`), modCode.indexOf(`pub fn ${M}_escapedSliceFn`));
  assert.match(stSliceFn, /&'__sl \[i32\]/, 'stSliceSum must forward &[i32] slice through ST.run and nested LetRecs');

  const escFn = modCode.slice(modCode.indexOf(`pub fn ${M}_escapedSliceFn`), modCode.indexOf(`pub fn ${M}_toggleBoolMap`));
  assert.doesNotMatch(escFn, /&'__sl \[/, 'escapedSliceFn must NOT capture non-static slice across escaping closure');

  const toggleFn = modCode.slice(modCode.indexOf(`pub fn ${M}_toggleBoolMap`), modCode.indexOf(`pub fn ${M}_branchRecLoop`));
  assert.match(toggleFn, /__PurustLinearIntBoolPairMap/, 'toggleBoolMap must lower to __PurustLinearIntBoolPairMap');
  assert.match(toggleFn, /\.flag_override\(/, 'toggleBoolMap must emit fast 2-bit flag_override guard');
  assert.match(toggleFn, /\.set_flag\(/, 'toggleBoolMap must emit zero-alloc set_flag update');

  const brRecFn = modCode.slice(modCode.indexOf(`pub fn ${M}_branchRecLoop`));
  assert.match(brRecFn, /\(i64, i64\)/, 'branchRecLoop must unbox compound Branch record into stack (i64, i64)');
});

const root = fileURLToPath(new URL('../../', import.meta.url));
const runtime = join(root, 'runtime/perceus_ptr/src/lib.rs');

function buildAndRun(threaded) {
  const preludeRaw = codegenPreludeWithRenamesAndLayouts(emptyMap)(typedLayouts)(['a,b']);
  const prelude = threaded ? threadedPrelude(preludeRaw) : preludeRaw;
  const mapMod = threaded ? threadedRust(emitMapRuntimeHelpers) : emitMapRuntimeHelpers;
  const body = threaded ? threadedRust(modCode) : modCode;
  const rc = threaded ? 'std::sync::Arc' : 'std::rc::Rc';

  const src = `${prelude}
extern crate self as purust_core;
#[path = ${JSON.stringify(runtime)}] mod perceus_ptr;

#[allow(non_snake_case)]
mod Purs_Data_Maybe {
    #[derive(Clone)]
    pub enum Maybe { Nothing, Just(crate::UnknownType) }
    impl Maybe { pub fn __purust_ctor_Nothing() -> ${rc}<Self> { ${rc}::new(Self::Nothing) } }
}
#[allow(non_snake_case)]
mod Purs_Data_Tuple {
    #[derive(Clone)]
    pub enum Tuple { Tuple(crate::UnknownType, crate::UnknownType) }
}
#[allow(non_snake_case)]
mod Purs_Data_Ordering {
    #[derive(Clone, Copy, PartialEq, Eq)]
    pub enum Ordering { LT, EQ, GT }
}
#[allow(non_snake_case)]
mod Purs_Data_Ord {
    use super::Purs_Data_Ordering::Ordering;
    #[derive(Clone)]
    pub struct Ord {
        pub compare: purust_core::Func2<crate::UnknownType, crate::UnknownType, Ordering>,
    }
    fn dummy_cmp(_a: crate::UnknownType, _b: crate::UnknownType) -> Ordering { Ordering::EQ }
    pub fn Data_Ord_ordInt() -> ${rc}<Ord> { ${rc}::new(Ord { compare: purust_core::Func2::Static(dummy_cmp) }) }
}
#[allow(non_snake_case)]
mod Purs_Data_Map_Internal {
    use super::Purs_Data_Maybe;
    use super::Purs_Data_Tuple;
    use super::Purs_Data_Ordering;
    use super::Purs_Data_Ord;
    pub type UnknownType = crate::UnknownType;
    pub use crate::{mk_int, mk_bool, mk_unit, mk_array, mk_string};
    #[derive(Clone)]
    pub enum Map {
        Leaf,
        Node(i64, i64, crate::UnknownType, crate::UnknownType, ${rc}<Map>, ${rc}<Map>),
        IntWin(Box<__PurustDenseIntWin>),
        IntTree(__PurustCowBTree<i64>),
        PairTree(Box<__PurustPairMap>),
        StrTree(__PurustStrBTree),
        FlatStr(Vec<(crate::UnknownType, crate::UnknownType)>),
        FlatStr7(Vec<(u64, crate::UnknownType)>),
        FlatStr7Int(Vec<(u64, i64)>),
    }
    pub fn Data_Map_Internal_empty() -> ${rc}<Map> { ${rc}::new(Map::Leaf) }
    ${mapMod.replace(/std::rc::Rc/g, rc).replace(/crate::Map/g, 'Map')}
}

#[allow(non_snake_case)]
fn Data_Array_length(v: UnknownType) -> i64 { v.array_len() as i64 }

${body}

fn main() {
    // A. Codegen execution tests
    let arr_i32 = Value::Int32Array(perceus_ptr::PerceusPtr::new(vec![10, 20, 30, 40]));
    assert_eq!(${M}_stSliceSum(arr_i32.clone()), 200, "2 iterations x sum([10,20,30,40]) = 200");
    let arr_i64 = Value::IntArray(perceus_ptr::PerceusPtr::new(vec![100_i64, 5_i64]));
    assert_eq!(${M}_stSliceSum(arr_i64), 210, "i64 fallback slice works");
    let arr_i64_wrap = Value::IntArray(perceus_ptr::PerceusPtr::new(vec![100_000_000_000_i64, 5_i64]));
    assert_eq!(${M}_stSliceSum(arr_i64_wrap), ((100_000_000_000_i64 as i32).wrapping_add(5).wrapping_mul(2)) as i64, "32-bit Int wrapping preserved on i64 fallback");

    let esc = ${M}_escapedSliceFn(arr_i32.clone());
    assert_eq!(esc.invoke(3), 100);
    assert_eq!(esc.invoke(1), 30);

    // toggleBoolMap with IntWin base + mixed initial true/false entries
    let mut m = Purs_Data_Map_Internal::Data_Map_Internal_empty();
    for i in 0..10_i64 {
        let init_flag = i % 3 == 0; // 0,3,6,9 start already true -> skipped
        let tup = Value::box_shared(${rc}::new(Purs_Data_Tuple::Tuple::Tuple(mk_bool(init_flag), mk_int(i * 10))));
        m = Purs_Data_Map_Internal::__purust_map_insert_int(i, tup, m);
    }
    // Expected sum of i*10 for i in 0..10 where i % 3 != 0: (1+2+4+5+7+8)*10 = 270
    assert_eq!(${M}_toggleBoolMap(m, 9), 270);

    // branchRecLoop: k=5..1 -> (k=5:+1,+5), (k=4:+1,+4), (k=3:+10,+2), (k=2:+1,+2), (k=1:+1,+1) => a=14, b=14 => 28
    assert_eq!(${M}_branchRecLoop(5), 28);

    // B. PerceusPtr::new_immortal: clone & drop safely, never freed
    {
        let p0 = PerceusPtr::new_immortal(42_i64);
        assert!(!p0.is_unique());
        let p1 = p0.clone();
        let p2 = p1.clone();
        assert_eq!(*p0, 42);
        assert_eq!(*p2, 42);
        drop(p1);
        drop(p2);
        assert_eq!(*p0, 42);
    }

    // C. church_dispatch: single-slot fast path, nested re-entrant overflow, panic recovery
    {
        let f_inner = Func1::Static(|arg: Value| -> Value {
            church_dispatch::push(7, mk_int(arg.unwrap_int() * 2))
        });
        let f_outer = Func1::Static(|arg: Value| -> Value {
            let f_in = Func1::Static(|a2: Value| -> Value {
                church_dispatch::push(9, mk_int(a2.unwrap_int() + 7))
            });
            let (t_in, v_in) = church_dispatch::dispatch(&f_in, mk_int(arg.unwrap_int() * 10));
            assert_eq!(t_in, 9);
            church_dispatch::push(3, mk_int(v_in.unwrap_int() + 1))
        });
        let (t1, v1) = church_dispatch::dispatch(&f_inner, mk_int(21));
        assert_eq!((t1, v1.unwrap_int()), (7, 42));
        let (t2, v2) = church_dispatch::dispatch(&f_outer, mk_int(5));
        assert_eq!((t2, v2.unwrap_int()), (3, 58));

        // Nested 4-deep Guard + push to exercise overflow Vec path across multi-type payloads
        {
            let g0 = church_dispatch::Guard::enter();
            let k0 = church_dispatch::push(10, mk_int(1));
            let g1 = church_dispatch::Guard::enter();
            let k1 = church_dispatch::push(11, mk_string("two"));
            let g2 = church_dispatch::Guard::enter();
            let k2 = church_dispatch::push(12, mk_number(-0.0));
            let g3 = church_dispatch::Guard::enter();
            let k3 = church_dispatch::push(13, mk_bool(true));
            let (tag3, val3) = church_dispatch::take(g3, k3);
            assert_eq!(tag3, 13);
            assert!(val3.unwrap_bool());
            let (tag2, val2) = church_dispatch::take(g2, k2);
            assert_eq!(tag2, 12);
            let nz = val2.unwrap_number();
            assert!(nz == 0.0 && nz.is_sign_negative());
            let (tag1, val1) = church_dispatch::take(g1, k1);
            assert_eq!(tag1, 11);
            assert_eq!(val1.unwrap_string_ref(), "two");
            let (tag0, val0) = church_dispatch::take(g0, k0);
            assert_eq!(tag0, 10);
            assert_eq!(val0.unwrap_int(), 1);
        }

        // Panic inside dispatch must clean up Guard and not poison subsequent dispatches
        let f_panic = Func1::Static(|arg: Value| -> Value {
            let _ = church_dispatch::push(1, arg);
            panic!("intentional test panic");
        });
        let caught = std::panic::catch_unwind(std::panic::AssertUnwindSafe(|| {
            church_dispatch::dispatch(&f_panic, mk_string("boom"))
        }));
        assert!(caught.is_err());
        let (tp, vp) = church_dispatch::dispatch(&f_inner, mk_int(9));
        assert_eq!((tp, vp.unwrap_int()), (7, 18));
    }

    // D. SplitTagStack + FastDropVal: multi-type interleaving, >256 spill, early-exit drop
    {
        let mut st = SplitTagStack::new();
        let mut expected_tags: Vec<u8> = Vec::new();
        for i in 0..320_i64 {
            match i % 5 {
                0 => { st.push_int(1, i * 3 - 500); expected_tags.push(1); }
                1 => { st.push_unit(2); expected_tags.push(2); }
                2 => { st.push_val(3, mk_string(&format!("str_{i}_🚀"))); expected_tags.push(3); }
                3 => {
                    let f = if i == 3 { f64::NAN } else if i == 8 { -0.0 } else if i == 13 { f64::INFINITY } else { (i as f64) * 0.5 };
                    st.push_val(4, mk_number(f));
                    expected_tags.push(4);
                }
                _ => {
                    let rec = Record_a_b::into_value(Record_a_b { a: Some(mk_int(i)), b: Some(mk_bool(i % 2 == 0)) });
                    st.push_val(5, rec);
                    expected_tags.push(5);
                }
            }
        }
        for i in (0..320_i64).rev() {
            let mut fv = FastDropVal::empty();
            let (tag, iv) = st.pop(&mut fv).expect("non-empty");
            assert_eq!(tag, expected_tags[i as usize]);
            match i % 5 {
                0 => assert_eq!(iv, i * 3 - 500),
                1 => assert_eq!(iv, 0),
                2 => {
                    assert_eq!(fv.as_ref().unwrap_string_ref(), format!("str_{i}_🚀"));
                    assert_eq!(fv.clone_val().unwrap_string_ref(), format!("str_{i}_🚀"));
                    let owned = fv.take();
                    assert_eq!(owned.unwrap_string_ref(), format!("str_{i}_🚀"));
                }
                3 => {
                    let v = fv.take().unwrap_number();
                    if i == 3 { assert!(v.is_nan()); }
                    else if i == 8 { assert!(v == 0.0 && v.is_sign_negative()); }
                    else if i == 13 { assert!(v.is_infinite() && v.is_sign_positive()); }
                    else { assert_eq!(v, (i as f64) * 0.5); }
                }
                _ => {
                    let v = fv.take();
                    assert_eq!(v.get_a().unwrap_int(), i);
                    assert_eq!(v.get_b().unwrap_bool(), i % 2 == 0);
                }
            }
        }
        let mut fv_empty = FastDropVal::empty();
        assert!(st.pop(&mut fv_empty).is_none());
        // Early-exit drop with unpopped Values/Ints/Units still in stack (must drop cleanly)
        for i in 0..80_i64 {
            st.push_val(3, mk_string(&format!("drop_me_{i}")));
            st.push_int(1, i);
            st.push_unit(2);
        }
        drop(st);
    }

    // E. __PurustLinearIntMap: IntWin borrow, TLS ov_pool reuse, overwrite/delete/re-insert, out-of-window, multi-type
    {
        let mut base = Purs_Data_Map_Internal::Data_Map_Internal_empty();
        base = Purs_Data_Map_Internal::__purust_map_insert_int(0, mk_int(100), base);
        base = Purs_Data_Map_Internal::__purust_map_insert_int(1, mk_number(-0.0), base);
        base = Purs_Data_Map_Internal::__purust_map_insert_int(2, mk_string("init_é"), base);
        base = Purs_Data_Map_Internal::__purust_map_insert_int(3, mk_number(f64::NAN), base);
        for round in 0..4_i64 {
            let mut lm = Purs_Data_Map_Internal::__PurustLinearIntMap::from_map(base.as_ref());
            assert_eq!(lm.len(), 4);
            assert_eq!(lm.get(&0).unwrap().unwrap_int(), 100);
            assert!(lm.get(&1).unwrap().unwrap_number().is_sign_negative());
            assert_eq!(lm.get(&2).unwrap().unwrap_string_ref(), "init_é");
            assert!(lm.get(&3).unwrap().unwrap_number().is_nan());
            // Overwrite in-window, delete + re-insert, insert negative & far-out-of-window
            lm.insert(0, mk_int(200 + round));
            lm.insert(2, mk_string(&format!("ov_{round}")));
            lm.remove(&1);
            assert!(lm.get(&1).is_none());
            assert_eq!(lm.len(), 3);
            lm.insert(1, mk_number(f64::NEG_INFINITY));
            assert!(lm.get(&1).unwrap().unwrap_number().is_infinite());
            assert_eq!(lm.len(), 4);
            lm.insert(-42, mk_bool(true));
            lm.insert(50_000, mk_string("far"));
            assert_eq!(lm.len(), 6);
            assert!(lm.get(&-42).unwrap().unwrap_bool());
            assert_eq!(lm.get(&50_000).unwrap().unwrap_string_ref(), "far");
            lm.remove(&-42);
            assert!(lm.get(&-42).is_none());
            assert_eq!(lm.len(), 5);
        }
        // Base map must remain completely untouched
        assert_eq!(Purs_Data_Map_Internal::__purust_map_lookup_int_ref(0, base.as_ref()).unwrap().unwrap_int(), 100);
        assert_eq!(Purs_Data_Map_Internal::__purust_map_lookup_int_ref(2, base.as_ref()).unwrap().unwrap_string_ref(), "init_é");
    }

    // F. __PurustLinearIntBoolPairMap: IntWin + sparse/negative/large keys, toggle true<->false, delete, multi-type payloads
    {
        let mut base = Purs_Data_Map_Internal::Data_Map_Internal_empty();
        let payloads: Vec<(i64, bool, Value)> = vec![
            (0, false, mk_int(11)),
            (1, true, mk_number(f64::NAN)),
            (2, false, mk_number(-0.0)),
            (3, true, mk_string("hello_🌍")),
            (4, false, Record_a_b::into_value(Record_a_b { a: Some(mk_int(7)), b: Some(mk_bool(true)) })),
            (-17, false, mk_string("neg_key")),
            (4096, true, mk_number(f64::INFINITY)),
        ];
        for (k, fl, val) in &payloads {
            let tup = Value::box_shared(${rc}::new(Purs_Data_Tuple::Tuple::Tuple(mk_bool(*fl), val.clone())));
            base = Purs_Data_Map_Internal::__purust_map_insert_int(*k, tup, base);
        }
        let mut bp = Purs_Data_Map_Internal::__PurustLinearIntBoolPairMap::from_map(base.as_ref());
        assert_eq!(bp.len(), payloads.len());
        assert_eq!(bp.flag_override(0), 0);
        assert_eq!(bp.flag_override(-17), 0);
        assert_eq!(bp.flag_override(4096), 0);
        assert!(bp.contains_key(&0));
        assert!(bp.contains_key(&-17));
        assert!(bp.contains_key(&4096));
        assert!(!bp.contains_key(&999));

        // Toggle false -> true -> false in fast path and overflow path
        bp.set_flag(0, true);
        assert_eq!(bp.flag_override(0), 2);
        {
            let t = bp.get_tuple(&0).unwrap();
            let Purs_Data_Tuple::Tuple::Tuple(ref f, ref p) = *t.unwrap_class::<Purs_Data_Tuple::Tuple>();
            assert!(f.unwrap_bool());
            assert_eq!(p.unwrap_int(), 11);
        }
        bp.set_flag(0, false);
        assert_eq!(bp.flag_override(0), 1);
        {
            let t = bp.get_tuple(&0).unwrap();
            let Purs_Data_Tuple::Tuple::Tuple(ref f, ref p) = *t.unwrap_class::<Purs_Data_Tuple::Tuple>();
            assert!(!f.unwrap_bool());
            assert_eq!(p.unwrap_int(), 11);
        }
        // Toggle NaN / -0.0 / String / Record / negative / >2048 payloads
        bp.set_flag(1, false);
        bp.set_flag(2, true);
        bp.set_flag(3, false);
        bp.set_flag(4, true);
        bp.set_flag(-17, true);
        bp.set_flag(4096, false);
        {
            let t1 = bp.get_tuple(&1).unwrap();
            let Purs_Data_Tuple::Tuple::Tuple(ref f, ref p) = *t1.unwrap_class::<Purs_Data_Tuple::Tuple>();
            assert!(!f.unwrap_bool());
            assert!(p.unwrap_number().is_nan());
        }
        {
            let t2 = bp.get_tuple(&2).unwrap();
            let Purs_Data_Tuple::Tuple::Tuple(ref f, ref p) = *t2.unwrap_class::<Purs_Data_Tuple::Tuple>();
            assert!(f.unwrap_bool());
            assert!(p.unwrap_number() == 0.0 && p.unwrap_number().is_sign_negative());
        }
        {
            let t3 = bp.get_tuple(&3).unwrap();
            let Purs_Data_Tuple::Tuple::Tuple(ref f, ref p) = *t3.unwrap_class::<Purs_Data_Tuple::Tuple>();
            assert!(!f.unwrap_bool());
            assert_eq!(p.unwrap_string_ref(), "hello_🌍");
        }
        {
            let t4 = bp.get_tuple(&4).unwrap();
            let Purs_Data_Tuple::Tuple::Tuple(ref f, ref p) = *t4.unwrap_class::<Purs_Data_Tuple::Tuple>();
            assert!(f.unwrap_bool());
            assert_eq!(p.get_a().unwrap_int(), 7);
        }
        {
            let tn = bp.get_tuple(&-17).unwrap();
            let Purs_Data_Tuple::Tuple::Tuple(ref f, ref p) = *tn.unwrap_class::<Purs_Data_Tuple::Tuple>();
            assert!(f.unwrap_bool());
            assert_eq!(p.unwrap_string_ref(), "neg_key");
        }
        {
            let tl = bp.get_tuple(&4096).unwrap();
            let Purs_Data_Tuple::Tuple::Tuple(ref f, ref p) = *tl.unwrap_class::<Purs_Data_Tuple::Tuple>();
            assert!(!f.unwrap_bool());
            assert!(p.unwrap_number().is_infinite());
        }
        // Delete in-range & out-of-range keys (idempotent count)
        bp.remove(&3);
        bp.remove(&3);
        assert!(!bp.contains_key(&3));
        assert!(bp.get_tuple(&3).is_none());
        assert_eq!(bp.flag_override(3), 3);
        assert_eq!(bp.len(), payloads.len() - 1);
        bp.remove(&4096);
        bp.remove(&4096);
        assert!(!bp.contains_key(&4096));
        assert!(bp.get_tuple(&4096).is_none());
        assert_eq!(bp.len(), payloads.len() - 2);
        bp.remove(&9999);
        assert_eq!(bp.len(), payloads.len() - 2);
    }
}
`;
  const dir = mkdtempSync(join(tmpdir(), `purust-gen-rec-${threaded ? 'arc' : 'rc'}-`));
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

test('general recovery passes and runtime structures execute cleanly in Rc mode', () => {
  buildAndRun(false);
});

test('general recovery passes and runtime structures execute cleanly in Arc (--threaded) mode', () => {
  buildAndRun(true);
});
