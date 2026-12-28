// Generalized multi-type regression tests (Rc + Arc/--threaded) for:
// - Top-level Value borrow companions (`__vborrow`) on read-only record/array helpers
// - Borrowed `&Value` / `&Rc<T>` captures in local `LetRec` workers (direct, group, general)
// - Short-circuit `Let`-sinking into `OpBooleanAnd` / `OpBooleanOr` RHS
// - `AnyAllArray` + `MapArray` with local `letrec` callback
// - Dead-record detach `is_unique()` fast path on unique vs shared records
// - Local partial-application fusion (`let p = f a in p b`)
// - Record with literal label named `field` (`__purust_field_borrow` hygiene)
import assert from 'node:assert/strict';
import test from 'node:test';
import { mkdtempSync, writeFileSync, rmSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { spawnSync } from 'node:child_process';
import { fileURLToPath } from 'node:url';
import { codegenModuleWithOptions, codegenPrelude } from '../../output/Purust.CodeGen/index.js';
import { scanRustExternalCrates } from '../../output/Purust.Cargo.Deps/index.js';
import { empty as emptyMap, fromFoldable as mapFromFoldable } from '../../output/Data.Map/index.js';
import { empty as emptySet, fromFoldable as setFromFoldable } from '../../output/Data.Set/index.js';
import { foldableArray } from '../../output/Data.Foldable/index.js';
import { ordString } from '../../output/Data.Ord/index.js';
import { Just, Nothing } from '../../output/Data.Maybe/index.js';
import { Tuple } from '../../output/Data.Tuple/index.js';
import {
  ADT, Any, Array as ArrTy, Boolean as Bool, Func, Int, LitBoolean, LitInt, LitNumber,
  LitRecord, LitString, Number as Num, Prop, Qualified, Record, Row, String as Str,
} from '../../output/PureScript.Backend.Optimizer.CoreFn/index.js';
import {
  Abs, Accessor, App, Branch, CtorSaturated, Fail, GetCtorField, GetProp, Let, LetRec,
  Lit, Local, Op1, Op2, OpAdd, OpBooleanAnd, OpBooleanNot, OpBooleanOr, OpEq, OpIntNum, OpIntOrd,
  OpIsTag, OpLt, OpNumberNum, Pair, PrimOp, Typed, UncurriedApp, Var,
} from '../../output/PureScript.Backend.Optimizer.Syntax/index.js';
import { threadedPrelude, threadedRust } from '../../src/Purust/Threading.js';

const M = 'BorrowedCapsShortCircuit';
const iTy = Int.value;
const nTy = Num.value;
const sTy = Str.value;
const bTy = Bool.value;
const anyTy = Any.value;
const treeTy = new ADT('Node', [M, 'Node'], []);
const recTy = new Record(new Row([
  new Tuple('field', iTy),
  new Tuple('flag', bTy),
  new Tuple('label', sTy),
  new Tuple('weight', nTy),
], Nothing.value));
const outRecTy = new Record(new Row([
  new Tuple('field', iTy),
  new Tuple('label', sTy),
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
const addN = (a, b) => typed(nTy, new PrimOp(new Op2(new OpNumberNum(OpAdd.value), a, b)));
const eqI = (a, b) => typed(bTy, new PrimOp(new Op2(new OpIntOrd(OpEq.value), a, b)));
const ltI = (a, b) => typed(bTy, new PrimOp(new Op2(new OpIntOrd(OpLt.value), a, b)));
const andB = (a, b) => typed(bTy, new PrimOp(new Op2(OpBooleanAnd.value, a, b)));
const orB = (a, b) => typed(bTy, new PrimOp(new Op2(OpBooleanOr.value, a, b)));
const notB = a => typed(bTy, new PrimOp(new Op1(OpBooleanNot.value, a)));
const getProp = (fTy, base, k) => typed(fTy, new Accessor(base, new GetProp(k)));
const failExpr = new Fail('Pattern match failed');

// 1. Top-level read-only Value helper (`__vborrow`) + record label literally named `field`.
const readFieldHelper = typed(new Func([recTy, iTy], iTy), new Abs([p('r', 0), p('k', 1)],
  typed(iTy, new Branch([
    new Pair(ltI(loc(iTy, 'k', 1), litI(0)), litI(0)),
  ], addI(getProp(iTy, loc(recTy, 'r', 0), 'field'), loc(iTy, 'k', 1))))));

// 2. Direct LetRec capturing a Value (`r :: recTy`) and an `Rc<Node>` (`t :: treeTy`).
const recLoopWithBorrowedCaps = typed(new Func([recTy, treeTy, iTy], iTy), new Abs([p('r', 0), p('t', 1), p('n', 2)],
  typed(iTy, new LetRec(3, [
    new Tuple('go', typed(new Func([iTy, iTy], iTy), new Abs([p('i', 4), p('acc', 5)],
      typed(iTy, new Branch([
        new Pair(ltI(loc(iTy, 'i', 4), litI(1)), loc(iTy, 'acc', 5)),
      ], typed(iTy, new App(loc(anyTy, 'go', 3), [
        addI(loc(iTy, 'i', 4), litI(-1)),
        addI(
          loc(iTy, 'acc', 5),
          addI(
            typed(iTy, new App(new Var(q('readFieldHelper')), [loc(recTy, 'r', 0), loc(iTy, 'i', 4)])),
            typed(iTy, new Branch([
              new Pair(typed(bTy, new PrimOp(new Op1(new OpIsTag(q('Leaf')), loc(treeTy, 't', 1)))),
                typed(iTy, new Accessor(loc(treeTy, 't', 1), new GetCtorField(q('Leaf'), 0, 'Node', 'Leaf', '_0', 0)))),
            ], litI(0))),
          ),
        ),
      ]))))))),
  ], typed(iTy, new App(loc(anyTy, 'go', 3), [loc(iTy, 'n', 2), litI(0)]))))));

// 3. Short-circuit Let-sinking into OpBooleanAnd / OpBooleanOr RHS (must NOT evaluate RHS when short-circuited).
const shortCircuitAnd = typed(new Func([iTy, iTy], bTy), new Abs([p('x', 0), p('y', 1)],
  typed(bTy, new Let(new Just('cond'), 2, eqI(loc(iTy, 'x', 0), litI(1)),
    typed(bTy, new Let(new Just('boomStep'), 3, typed(iTy, new App(new Var(q('explodeIfZero')), [loc(iTy, 'y', 1)])),
      typed(bTy, new Let(new Just('res'), 4,
        typed(bTy, new Let(new Just('rhs'), 5, eqI(loc(iTy, 'boomStep', 3), litI(7)),
          andB(loc(bTy, 'cond', 2), loc(bTy, 'rhs', 5)))),
        loc(bTy, 'res', 4)))))))));

const shortCircuitOr = typed(new Func([iTy, iTy], bTy), new Abs([p('x', 0), p('y', 1)],
  typed(bTy, new Let(new Just('cond'), 2, eqI(loc(iTy, 'x', 0), litI(1)),
    typed(bTy, new Let(new Just('boomStep'), 3, typed(iTy, new App(new Var(q('explodeIfZero')), [loc(iTy, 'y', 1)])),
      orB(loc(bTy, 'cond', 2), eqI(loc(iTy, 'boomStep', 3), litI(7)))))))));

// 3b. Chained intermediate boolean ops in a flat Let chain (mirrors PBO ANF output):
// ((x == 1 && explodeIfZero y == 7) || (x == 2 && explodeIfZero z == 9)) && (w == 1 || explodeIfZero q == 5)
const letChain = (bindings, body) =>
  bindings.reduceRight((acc, [name, lvl, val]) => typed(bTy, new Let(new Just(name), lvl, val, acc)), body);

const shortCircuitChained = typed(new Func([iTy, iTy, iTy, iTy, iTy], bTy),
  new Abs([p('x', 0), p('y', 1), p('z', 2), p('w', 3), p('q', 4)],
    letChain([
      ['a', 5, eqI(loc(iTy, 'x', 0), litI(1))],
      ['ey', 6, eqI(typed(iTy, new App(new Var(q('explodeIfZero')), [loc(iTy, 'y', 1)])), litI(7))],
      ['lhs1', 7, andB(loc(bTy, 'a', 5), loc(bTy, 'ey', 6))],
      ['b', 8, eqI(loc(iTy, 'x', 0), litI(2))],
      ['ez', 9, eqI(typed(iTy, new App(new Var(q('explodeIfZero')), [loc(iTy, 'z', 2)])), litI(9))],
      ['rhs1', 10, andB(loc(bTy, 'b', 8), loc(bTy, 'ez', 9))],
      ['left', 11, orB(loc(bTy, 'lhs1', 7), loc(bTy, 'rhs1', 10))],
      ['c', 12, eqI(loc(iTy, 'w', 3), litI(1))],
      ['eq', 13, eqI(typed(iTy, new App(new Var(q('explodeIfZero')), [loc(iTy, 'q', 4)])), litI(5))],
      ['right', 14, orB(loc(bTy, 'c', 12), loc(bTy, 'eq', 13))],
    ], andB(loc(bTy, 'left', 11), loc(bTy, 'right', 14)))));

// 3c. Alpha-capture safety: a kept shadowing binding (`v` at lvl 2) must prevent
// sinking an earlier binding (`rhsVal`) whose value reads the outer `v` (same name, lvl 2).
const shortCircuitShadowSafe = typed(new Func([iTy, iTy], bTy), new Abs([p('x', 0), p('y', 1)],
  typed(bTy, new Let(new Just('v'), 2, addI(loc(iTy, 'x', 0), litI(10)),
    typed(bTy, new Let(new Just('rhsVal'), 3, eqI(loc(iTy, 'v', 2), litI(15)),
      typed(bTy, new Let(new Just('v'), 2, addI(loc(iTy, 'y', 1), litI(100)),
        andB(eqI(loc(iTy, 'v', 2), litI(101)), loc(bTy, 'rhsVal', 3))))))))));

// 3d. Negated op + Branch head guard short-circuiting.
const shortCircuitNotAndBranch = typed(new Func([iTy, iTy], iTy), new Abs([p('x', 0), p('y', 1)],
  typed(iTy, new Let(new Just('c'), 2, eqI(loc(iTy, 'x', 0), litI(1)),
    typed(iTy, new Let(new Just('ey'), 3, eqI(typed(iTy, new App(new Var(q('explodeIfZero')), [loc(iTy, 'y', 1)])), litI(7)),
      typed(iTy, new Branch([
        new Pair(notB(andB(loc(bTy, 'c', 2), loc(bTy, 'ey', 3))), litI(42)),
      ], litI(99)))))))));

const explodeIfZero = typed(new Func([iTy], iTy), new Abs([p('v', 0)],
  typed(iTy, new Branch([
    new Pair(eqI(loc(iTy, 'v', 0), litI(0)), failExpr),
  ], loc(iTy, 'v', 0)))));

// 4. Dead-record projection to smaller record (`is_unique()` fast path on unique vs shared record).
const shrinkRecord = typed(new Func([recTy], outRecTy), new Abs([p('r', 0)],
  typed(outRecTy, new Lit(new LitRecord([
    new Prop('field', getProp(iTy, loc(recTy, 'r', 0), 'field')),
    new Prop('label', getProp(sTy, loc(recTy, 'r', 0), 'label')),
  ])))));

// 5. Local partial-app fusion (`let p = add2 a in p b`).
const fuseLocalPartial = typed(new Func([new Func([nTy, nTy], nTy), nTy, nTy], nTy),
  new Abs([p('f', 0), p('a', 1), p('b', 2)],
    typed(nTy, new Let(new Just('p'), 3,
      typed(new Func([nTy], nTy), new App(loc(new Func([nTy, nTy], nTy), 'f', 0), [loc(nTy, 'a', 1)])),
      typed(nTy, new App(loc(new Func([nTy], nTy), 'p', 3), [loc(nTy, 'b', 2)]))))));

// 3e. Pure outer Let before an intervening LetRec must sink past LetRec into && RHS.
const shortCircuitAcrossLetRec = typed(new Func([iTy, iTy, iTy], bTy), new Abs([p('x', 0), p('y', 1), p('n', 2)],
  typed(bTy, new Let(new Just('cond'), 3, eqI(loc(iTy, 'x', 0), litI(1)),
    typed(bTy, new Let(new Just('boomStep'), 4, eqI(typed(iTy, new App(new Var(q('explodeIfZero')), [loc(iTy, 'y', 1)])), litI(7)),
      typed(bTy, new LetRec(5, [
        new Tuple('go', typed(new Func([iTy], bTy), new Abs([p('k', 6)],
          typed(bTy, new Branch([
            new Pair(ltI(loc(iTy, 'k', 6), litI(1)), litB(true)),
          ], typed(bTy, new App(loc(anyTy, 'go', 5), [addI(loc(iTy, 'k', 6), litI(-1))]))))))),
      ], typed(bTy, new Let(new Just('res'), 7,
        andB(loc(bTy, 'cond', 3),
          andB(loc(bTy, 'boomStep', 4), typed(bTy, new App(loc(anyTy, 'go', 5), [loc(iTy, 'n', 2)])))),
        loc(bTy, 'res', 7)))))))))));

// 6. AnyAllArray with local LetRec callback (`Data.Array.anyImpl`).
const anyPositive = typed(new Func([new ArrTy(iTy)], bTy), new Abs([p('xs', 0)],
  typed(bTy, new LetRec(1, [
    new Tuple('pred', typed(new Func([iTy], bTy), new Abs([p('v', 2)],
      ltI(litI(0), loc(iTy, 'v', 2))))),
  ], typed(bTy, new UncurriedApp(new Var(q('anyImpl', 'Data.Array')), [
    loc(new Func([iTy], bTy), 'pred', 1),
    loc(new ArrTy(iTy), 'xs', 0),
  ]))))));

const arities = mapFromFoldable(ordString)(foldableArray)([
  new Tuple(`${M}_readFieldHelper`, new Func([recTy, iTy], iTy)),
  new Tuple(`${M}_recLoopWithBorrowedCaps`, new Func([recTy, treeTy, iTy], iTy)),
  new Tuple(`${M}_shortCircuitAnd`, new Func([iTy, iTy], bTy)),
  new Tuple(`${M}_shortCircuitOr`, new Func([iTy, iTy], bTy)),
  new Tuple(`${M}_shortCircuitChained`, new Func([iTy, iTy, iTy, iTy, iTy], bTy)),
  new Tuple(`${M}_shortCircuitShadowSafe`, new Func([iTy, iTy], bTy)),
  new Tuple(`${M}_shortCircuitNotAndBranch`, new Func([iTy, iTy], iTy)),
  new Tuple(`${M}_shortCircuitAcrossLetRec`, new Func([iTy, iTy, iTy], bTy)),
  new Tuple(`${M}_explodeIfZero`, new Func([iTy], iTy)),
  new Tuple(`${M}_shrinkRecord`, new Func([recTy], outRecTy)),
  new Tuple(`${M}_fuseLocalPartial`, new Func([new Func([nTy, nTy], nTy), nTy, nTy], nTy)),
  new Tuple(`${M}_anyPositive`, new Func([new ArrTy(iTy)], bTy)),
  new Tuple(`${M}_Leaf`, new Func([iTy], treeTy)),
  new Tuple(`${M}_Pair`, new Func([treeTy, treeTy], treeTy)),
  new Tuple('Data_Array_anyImpl', new Func([new Func([anyTy], bTy), new ArrTy(anyTy)], bTy)),
]);

const shapeList = ['field,flag,label,weight', 'field,label'];
const shapes = setFromFoldable(foldableArray)(ordString)(shapeList);
const dataDecls = [
  {
    name: 'Node',
    typeParams: [],
    constructors: [
      { name: 'Leaf', fields: [iTy] },
      { name: 'Pair', fields: [treeTy, treeTy] },
    ],
  },
];

const coreMod = {
  name: M,
  decls: [],
  dataDecls,
  classDecls: [],
  imports: [],
  exports: [],
  reExports: emptyMap,
  foreign: [],
  comments: [],
  path: `${M}.purs`,
  span: { start: { line: 1, column: 1 }, end: { line: 1, column: 1 } },
};

const generated = codegenModuleWithOptions({
  threaded: false,
  moduleValues: emptySet,
  moduleExports: setFromFoldable(foldableArray)(ordString)([
    'readFieldHelper', 'recLoopWithBorrowedCaps', 'shortCircuitAnd', 'shortCircuitOr',
    'shortCircuitChained', 'shortCircuitShadowSafe', 'shortCircuitNotAndBranch', 'shortCircuitAcrossLetRec',
    'explodeIfZero', 'shrinkRecord', 'fuseLocalPartial', 'anyPositive',
  ]),
  fieldRenames: emptyMap,
  knownRecordShapes: shapes,
  jsonSchemas: false,
  jsonLayouts: false,
  jsonArrays: false,
  uncurriedFns: emptySet,
  externalStrBorrowFns: emptyMap,
})(emptyMap)(arities)(emptyMap)(coreMod)({
  name: M,
  bindings: [
    {
      recursive: false,
      bindings: [
        new Tuple('explodeIfZero', explodeIfZero),
        new Tuple('readFieldHelper', readFieldHelper),
        new Tuple('recLoopWithBorrowedCaps', recLoopWithBorrowedCaps),
        new Tuple('shortCircuitAnd', shortCircuitAnd),
        new Tuple('shortCircuitOr', shortCircuitOr),
        new Tuple('shortCircuitChained', shortCircuitChained),
        new Tuple('shortCircuitShadowSafe', shortCircuitShadowSafe),
        new Tuple('shortCircuitNotAndBranch', shortCircuitNotAndBranch),
        new Tuple('shortCircuitAcrossLetRec', shortCircuitAcrossLetRec),
        new Tuple('shrinkRecord', shrinkRecord),
        new Tuple('fuseLocalPartial', fuseLocalPartial),
        new Tuple('anyPositive', anyPositive),
      ],
    },
  ],
});

const root = fileURLToPath(new URL('../../', import.meta.url));
const runtime = join(root, 'runtime/perceus_ptr/src/lib.rs');

test('structural assertions for __vborrow, borrowed LetRec captures, short-circuit Let sinking, and AnyAllArray', () => {
  assert.match(generated, /fn BorrowedCapsShortCircuit_readFieldHelper__vborrow\([^)]*: &crate::UnknownType/);
  assert.match(generated, /BorrowedCapsShortCircuit_readFieldHelper__vborrow\(purs_local_0,/);
  assert.match(generated, /fn purs_local_3_rec_0_impl\([^)]*: &crate::UnknownType, [^)]*: &std::rc::Rc<crate::Node>/);
  assert.match(generated, /Record_field_flag_label_weight::try_unique_mut_in_value/);
  assert.match(generated, /IntItemsRef::from\(&?__aa_arr\)/);
  assert.match(generated, /\(purs_local_0\)\.invoke\(purs_local_1, purs_local_2\)/);
  const andFn = generated.slice(
    generated.indexOf(`pub fn ${M}_shortCircuitAnd`),
    generated.indexOf(`pub fn ${M}_shortCircuitOr`),
  );
  assert.match(andFn, /&& \{[\s\S]*explodeIfZero/, 'shortCircuitAnd must sink explodeIfZero inside && RHS');
  const acrossFn = generated.slice(
    generated.indexOf(`pub fn ${M}_shortCircuitAcrossLetRec`),
    generated.indexOf(`pub fn ${M}_shrinkRecord`),
  );
  assert.match(acrossFn, /&& \{[\s\S]*explodeIfZero/, 'shortCircuitAcrossLetRec must sink explodeIfZero past LetRec into && RHS');
  assert.deepEqual(
    scanRustExternalCrates('pub fn f() -> &str { "purust_gpu::try_map_i32_resident()" }'),
    [],
    'string literal containing purust_gpu:: must not trigger purust_gpu crate dependency',
  );
  assert.deepEqual(
    scanRustExternalCrates('pub fn f() { purust_gpu::try_map_i32_resident(); }'),
    ['purust_gpu'],
    'actual purust_gpu:: call must trigger purust_gpu crate dependency',
  );
});

function buildAndRun(threaded) {
  const preludeRaw = codegenPrelude(shapes);
  const prelude = threaded ? threadedPrelude(preludeRaw) : preludeRaw;
  const body = threaded ? threadedRust(generated) : generated;

  const rcWrap = threaded ? 'std::sync::Arc::new' : 'std::rc::Rc::new';
  const src = `${prelude}
extern crate self as purust_core;
#[path = ${JSON.stringify(runtime)}] mod perceus_ptr;

${body}

fn mk_rec(f: i64, flag: bool, label: &str, w: f64) -> crate::UnknownType {
    purust_core::Record_field_flag_label_weight::into_value(purust_core::Record_field_flag_label_weight {
        field: Some(crate::mk_int(f)),
        flag: Some(crate::mk_bool(flag)),
        label: Some(purust_core::Value::SharedString(purust_core::PursString::from_str_slice(label))),
        weight: Some(crate::mk_number(w)),
    })
}

fn main() {
    let r = mk_rec(10, true, "ok-utf8-é", 2.5);
    let leaf = ${rcWrap}(crate::Node::Leaf(5));
    // 1 + 2: borrowed Value + Rc<Node> captures across 4 iterations: sum((10+i)+5, i=1..=4) = 70
    assert_eq!(${M}_recLoopWithBorrowedCaps(r.clone(), leaf.clone(), 4), 70);
    // 3: short-circuit And/Or MUST NOT call explodeIfZero(0)
    assert_eq!(${M}_shortCircuitAnd(0, 0), false);
    assert_eq!(${M}_shortCircuitAnd(1, 7), true);
    assert_eq!(${M}_shortCircuitAnd(1, 3), false);
    assert_eq!(${M}_shortCircuitOr(1, 0), true);
    assert_eq!(${M}_shortCircuitOr(0, 7), true);
    assert_eq!(${M}_shortCircuitOr(0, 3), false);
    // 3b: chained intermediate boolean ops MUST short-circuit every branch
    assert_eq!(${M}_shortCircuitChained(0, 0, 0, 0, 0), false);
    assert_eq!(${M}_shortCircuitChained(1, 7, 0, 1, 0), true);
    assert_eq!(${M}_shortCircuitChained(1, 7, 0, 0, 5), true);
    assert_eq!(${M}_shortCircuitChained(1, 3, 0, 0, 0), false);
    assert_eq!(${M}_shortCircuitChained(2, 0, 9, 1, 0), true);
    assert_eq!(${M}_shortCircuitChained(2, 0, 4, 0, 0), false);
    // 3c: shadowing binding must not be captured by sunk binding
    assert_eq!(${M}_shortCircuitShadowSafe(5, 1), true);
    assert_eq!(${M}_shortCircuitShadowSafe(4, 1), false);
    assert_eq!(${M}_shortCircuitShadowSafe(5, 2), false);
    // 3d: negated op and Branch head guard short-circuiting
    assert_eq!(${M}_shortCircuitNotAndBranch(0, 0), 42);
    assert_eq!(${M}_shortCircuitNotAndBranch(1, 7), 99);
    assert_eq!(${M}_shortCircuitNotAndBranch(1, 3), 42);
    // 3e: short-circuit across intervening LetRec MUST NOT call explodeIfZero(0)
    assert_eq!(${M}_shortCircuitAcrossLetRec(0, 0, 2), false);
    assert_eq!(${M}_shortCircuitAcrossLetRec(1, 7, 2), true);
    assert_eq!(${M}_shortCircuitAcrossLetRec(1, 3, 2), false);
    // 4: dead-record projection on both shared and unique records (preserving original on shared!)
    let shared_out = ${M}_shrinkRecord(r.clone());
    assert_eq!(shared_out.get_field().unwrap_int(), 10);
    assert_eq!(shared_out.get_label().unwrap_string_ref(), "ok-utf8-é");
    assert_eq!(r.get_field().unwrap_int(), 10);
    assert_eq!(r.get_label().unwrap_string_ref(), "ok-utf8-é");
    let uniq_out = ${M}_shrinkRecord(mk_rec(42, false, "unique", -0.0));
    assert_eq!(uniq_out.get_field().unwrap_int(), 42);
    assert_eq!(uniq_out.get_label().unwrap_string_ref(), "unique");
    // 5: local partial-app fusion with Number (including -0.0 / NaN edge cases)
    let add_fn = purust_core::Func2::Static((|a: f64, b: f64| a + b) as fn(f64, f64) -> f64);
    assert_eq!(${M}_fuseLocalPartial(add_fn.clone(), 1.25, 2.75), 4.0);
    assert!(${M}_fuseLocalPartial(add_fn, f64::NAN, 1.0).is_nan());
    // 6: AnyAllArray on Int32Array, IntArray, and Boxed Array
    assert_eq!(${M}_anyPositive(crate::mk_int32_array(vec![-3, 0, -1])), false);
    assert_eq!(${M}_anyPositive(crate::mk_int32_array(vec![-3, 0, 9])), true);
    assert_eq!(${M}_anyPositive(crate::mk_int_array(vec![-10, 0, 5])), true);
    assert_eq!(${M}_anyPositive(crate::mk_array(vec![crate::mk_int(-2), crate::mk_int(-1)])), false);
    println!("OK");
}
`;
  const dir = mkdtempSync(join(tmpdir(), `purust-bcsc-${threaded ? 'arc' : 'rc'}-`));
  try {
    const rsPath = join(dir, 'main.rs');
    const binPath = join(dir, 'main');
    writeFileSync(rsPath, src);
    const args = [rsPath, '-O', '--edition=2021', '-o', binPath];
    if (threaded) args.push('--cfg', 'feature="threaded"');
    const comp = spawnSync('rustc', args, { encoding: 'utf8' });
    assert.equal(comp.status, 0, `rustc failed:\n${comp.stderr}`);
    const run = spawnSync(binPath, [], { encoding: 'utf8' });
    assert.equal(run.status, 0, `binary failed:\n${run.stderr}`);
    assert.equal(run.stdout.trim(), 'OK');
  } finally {
    rmSync(dir, { recursive: true, force: true });
  }
}

test('borrowed captures, __vborrow, short-circuit Let sinking, and AnyAllArray execute cleanly in Rc mode', () => {
  buildAndRun(false);
});

test('borrowed captures, __vborrow, short-circuit Let sinking, and AnyAllArray execute cleanly in Arc (--threaded) mode', () => {
  buildAndRun(true);
});
