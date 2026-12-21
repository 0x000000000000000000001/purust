// Generalized multi-type regression tests (Rc + Arc/--threaded) for
// zero-allocation short-circuiting lowering of Boolean `Data.Foldable.foldMap`
// (Disj/Conj monoid dicts, both PBO-inlined and un-inlined), `Data.Foldable.any`/`all`,
// `Data.Array.any`/`all`, partial-app `foldMap` inlining, and `List` transform fusion.
import assert from 'node:assert/strict';
import test from 'node:test';
import { mkdtempSync, writeFileSync, rmSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { spawnSync } from 'node:child_process';
import { fileURLToPath } from 'node:url';
import { codegenModuleWithOptions, codegenPrelude } from '../../output/Purust.CodeGen/index.js';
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
  Abs, Accessor, App, Branch, CtorSaturated, Fail, GetCtorField, GetProp, Let,
  Lit, Local, Op1, Op2, OpAdd, OpBooleanAnd, OpBooleanNot, OpBooleanOr, OpEq, OpGt,
  OpIntNum, OpIntOrd, OpIsTag, OpNumberOrd, OpStringOrd, Pair, PrimOp, Typed,
  UncurriedApp, Var,
} from '../../output/PureScript.Backend.Optimizer.Syntax/index.js';
import { threadedPrelude, threadedRust } from '../../src/Purust/Threading.js';

const M = 'FoldableBoolAnyAll';
const iTy = Int.value;
const nTy = Num.value;
const sTy = Str.value;
const bTy = Bool.value;
const anyTy = Any.value;
const listTy = new ADT('List', ['Data', 'List', 'Types', 'List'], []);
const itemTy = new ADT('Item', [M, 'Item'], []);
const recTy = new Record(new Row([
  new Tuple('active', bTy),
  new Tuple('name', sTy),
  new Tuple('score', nTy),
], Nothing.value));

const q = (name, mod = M) => new Qualified(mod === null ? Nothing.value : new Just(mod), name);
const typed = (t, e) => new Typed(t, e);
const p = (name, lvl) => new Tuple(new Just(name), lvl);
const loc = (t, name, lvl) => typed(t, new Local(new Just(name), lvl));
const litI = n => typed(iTy, new Lit(new LitInt(n)));
const litN = n => typed(nTy, new Lit(new LitNumber(n)));
const litS = s => typed(sTy, new Lit(new LitString(s)));
const litB = b => typed(bTy, new Lit(new LitBoolean(b)));
const eqI = (a, b) => typed(bTy, new PrimOp(new Op2(new OpIntOrd(OpEq.value), a, b)));
const gtI = (a, b) => typed(bTy, new PrimOp(new Op2(new OpIntOrd(OpGt.value), a, b)));
const addI = (a, b) => typed(iTy, new PrimOp(new Op2(new OpIntNum(OpAdd.value), a, b)));
const eqN = (a, b) => typed(bTy, new PrimOp(new Op2(new OpNumberOrd(OpEq.value), a, b)));
const gtN = (a, b) => typed(bTy, new PrimOp(new Op2(new OpNumberOrd(OpGt.value), a, b)));
const eqS = (a, b) => typed(bTy, new PrimOp(new Op2(new OpStringOrd(OpEq.value), a, b)));
const orB = (a, b) => typed(bTy, new PrimOp(new Op2(OpBooleanOr.value, a, b)));
const andB = (a, b) => typed(bTy, new PrimOp(new Op2(OpBooleanAnd.value, a, b)));
const notB = (a) => typed(bTy, new PrimOp(new Op1(OpBooleanNot.value, a)));

const varFoldMap = new Var(q('foldMap', 'Data.Foldable'));
const varFoldableList = new Var(q('foldableList', 'Data.List.Types'));
const varFoldableArray = new Var(q('foldableArray', 'Data.Foldable'));
const varMonoidDisj = new Var(q('monoidDisj', 'Data.Monoid.Disj'));
const varMonoidConj = new Var(q('monoidConj', 'Data.Monoid.Conj'));
const varHaBool = new Var(q('heytingAlgebraBoolean', 'Data.HeytingAlgebra'));
const varAnyImpl = new Var(q('anyImpl', 'Data.Array'));
const varAllImpl = new Var(q('allImpl', 'Data.Array'));
const varFindIndexImpl = new Var(q('findIndexImpl', 'Data.Array'));
const varMaybeJust = new Var(q('Just', 'Data.Maybe'));
const ctorNothing = new CtorSaturated(q('Nothing', 'Data.Maybe'), 'Product', 'Maybe', 'Nothing', []);
const maybeTy = new ADT('Maybe', ['Data', 'Maybe', 'Maybe'], []);
const varListFilter = new Var(q('filter', 'Data.List'));
const varListMap = new Var(q('listMap', 'Data.List.Types'));

// PBO-inlined Monoid (Disj Boolean) / (Conj Boolean) dictionary literal
function mkInlinedBoolMonoid(isAll, baseLvl) {
  const sgVal = new Lit(new LitRecord([
    new Prop('append', typed(new Func([anyTy, anyTy], anyTy),
      new Abs([p('a', baseLvl + 1), p('b', baseLvl + 2)],
        isAll ? andB(loc(bTy, 'a', baseLvl + 1), loc(bTy, 'b', baseLvl + 2))
              : orB(loc(bTy, 'a', baseLvl + 1), loc(bTy, 'b', baseLvl + 2)),
      ),
    )),
  ]));
  const monVal = new Lit(new LitRecord([
    new Prop('mempty', litB(isAll)),
    new Prop('Semigroup0', new Abs([p('_', baseLvl + 3)], loc(anyTy, 'sg', baseLvl))),
  ]));
  return new Let(new Just('sg'), baseLvl, sgVal, monVal);
}

// Helper top-level 1-arg predicate (for direct Var lowering)
const isTaggedItem = typed(
  new Func([itemTy], bTy),
  new Abs([p('it', 0)],
    typed(bTy, new PrimOp(new Op1(new OpIsTag(q('Tagged')), loc(itemTy, 'it', 0)))),
  ),
);

// Helper top-level 2-arg predicate (for partial-app lowering)
const hasNamePrefix = typed(
  new Func([sTy, recTy], bTy),
  new Abs([p('want', 0), p('r', 1)],
    eqS(typed(sTy, new Accessor(loc(recTy, 'r', 1), new GetProp('name'))), loc(sTy, 'want', 0)),
  ),
);

// 1. PBO-inlined foldMap on List (Disj / any) over Records, with short-circuit panic sentinel:
//    If score == -999.0 is ever inspected after a matching element, it panics via Fail!
const listAnyRecShortCircuit = typed(
  new Func([listTy, sTy], bTy),
  new Abs([p('xs', 10), p('target', 11)],
    typed(bTy, new App(varFoldMap, [
      varFoldableList,
      mkInlinedBoolMonoid(false, 20),
      typed(new Func([recTy], bTy), new Abs([p('r', 12)],
        typed(bTy, new Branch([
          new Pair(
            eqN(typed(nTy, new Accessor(loc(recTy, 'r', 12), new GetProp('score'))), litN(-999.0)),
            typed(bTy, new Fail('short-circuit violated on List.any')),
          ),
        ], andB(
          typed(bTy, new Accessor(loc(recTy, 'r', 12), new GetProp('active'))),
          eqS(typed(sTy, new Accessor(loc(recTy, 'r', 12), new GetProp('name'))), loc(sTy, 'target', 11)),
        ))),
      )),
      loc(listTy, 'xs', 10),
    ])),
  ),
);

// 2. Un-inlined monoidConj on List (all) over Numbers (including NaN / -0.0 / Inf) + Let-bound partial-app foldMap:
//    Checks two lists via one `let allList = foldMap foldableList (monoidConj heytingAlgebraBoolean)`!
const listAllTwoPartialApp = typed(
  new Func([listTy, listTy], bTy),
  new Abs([p('xs', 30), p('ys', 31)],
    typed(bTy, new Let(new Just('allList'), 32,
      new App(varFoldMap, [
        varFoldableList,
        new App(varMonoidConj, [varHaBool]),
      ]),
      andB(
        typed(bTy, new App(loc(anyTy, 'allList', 32), [
          typed(new Func([nTy], bTy), new Abs([p('x', 33)],
            // x == x && x >= 0.0 (false for NaN and negative numbers, true for -0.0, +0.0, +Inf)
            andB(eqN(loc(nTy, 'x', 33), loc(nTy, 'x', 33)), orB(gtN(loc(nTy, 'x', 33), litN(0.0)), eqN(loc(nTy, 'x', 33), litN(0.0)))),
          )),
          loc(listTy, 'xs', 30),
        ])),
        typed(bTy, new App(loc(anyTy, 'allList', 32), [
          typed(new Func([iTy], bTy), new Abs([p('n', 34)],
            typed(bTy, new Branch([
              new Pair(eqI(loc(iTy, 'n', 34), litI(-999)), typed(bTy, new Fail('short-circuit violated on List.all'))),
            ], gtI(loc(iTy, 'n', 34), litI(0)))),
          )),
          loc(listTy, 'ys', 31),
        ])),
      ),
    )),
  ),
);

// 3. Fused List transform pipeline: `foldMap foldableList monoidDisj p (filter q (map f xs))`
const listFusedFilterMapAny = typed(
  new Func([listTy, iTy], bTy),
  new Abs([p('xs', 40), p('want', 41)],
    typed(bTy, new App(varFoldMap, [
      varFoldableList,
      mkInlinedBoolMonoid(false, 45),
      typed(new Func([iTy], bTy), new Abs([p('z', 42)], eqI(loc(iTy, 'z', 42), loc(iTy, 'want', 41)))),
      new App(varListFilter, [
        typed(new Func([iTy], bTy), new Abs([p('y', 43)], gtI(loc(iTy, 'y', 43), litI(0)))),
        new App(varListMap, [
          typed(new Func([iTy], iTy), new Abs([p('x', 44)], addI(loc(iTy, 'x', 44), litI(10)))),
          loc(listTy, 'xs', 40),
        ]),
      ]),
    ])),
  ),
);

// 4. Array `foldMap` (Disj/Conj) + `anyImpl`/`allImpl` with:
//    (a) Let-wrapped lambda, (b) top-level direct Var (isTaggedItem),
//    (c) partial application (hasNamePrefix want), (d) dynamic Func1 parameter!
const arrayAnyAllModes = typed(
  new Func([new ArrTy(itemTy), new ArrTy(recTy), sTy, new ArrTy(iTy), new Func([iTy], bTy)], bTy),
  new Abs([p('items', 50), p('recs', 51), p('want', 52), p('nums', 53), p('dynPred', 54)],
    andB(
      // (b) direct top-level Var on ADT array via Data.Array.anyImpl
      typed(bTy, new UncurriedApp(varAnyImpl, [
        new Var(q('isTaggedItem')),
        loc(new ArrTy(itemTy), 'items', 50),
      ])),
      andB(
        // (c) partial application on Record array via Data.Foldable.foldMap foldableArray (Disj)
        typed(bTy, new App(varFoldMap, [
          varFoldableArray,
          mkInlinedBoolMonoid(false, 60),
          new App(new Var(q('hasNamePrefix')), [loc(sTy, 'want', 52)]),
          loc(new ArrTy(recTy), 'recs', 51),
        ])),
        andB(
          // (a) Let-wrapped lambda via Data.Array.allImpl (evaluates outer let once)
          typed(bTy, new UncurriedApp(varAllImpl, [
            new Let(new Just('limit'), 55, litN(0.0),
              typed(new Func([recTy], bTy), new Abs([p('r', 56)],
                notB(gtN(loc(nTy, 'limit', 55), typed(nTy, new Accessor(loc(recTy, 'r', 56), new GetProp('score'))))),
              )),
            ),
            loc(new ArrTy(recTy), 'recs', 51),
          ])),
          // (d) dynamic Func1 parameter on Int array via Data.Foldable.foldMap foldableArray (Conj)
          typed(bTy, new App(varFoldMap, [
            varFoldableArray,
            mkInlinedBoolMonoid(true, 65),
            loc(new Func([iTy], bTy), 'dynPred', 54),
            loc(new ArrTy(iTy), 'nums', 53),
          ])),
        ),
      ),
    ),
  ),
);

// 5. Fused `Data.Array.elem` via `findIndexImpl Just Nothing (\s -> s == want) arr` branched on Nothing/Just:
//    Must emit zero `Data_Array_findIndexImpl`, zero `Maybe`, and `&str` borrowing (`unwrap_string_ref`).
const elemStrArray = typed(
  new Func([sTy, new ArrTy(sTy)], bTy),
  new Abs([p('want', 70), p('arr', 71)],
    typed(bTy, new Let(new Just('idx'), 72,
      typed(maybeTy, new UncurriedApp(varFindIndexImpl, [
        varMaybeJust,
        ctorNothing,
        typed(new Func([sTy], bTy), new Abs([p('s', 73)], eqS(loc(sTy, 's', 73), loc(sTy, 'want', 70)))),
        loc(new ArrTy(sTy), 'arr', 71),
      ])),
      typed(bTy, new Branch([
        new Pair(typed(bTy, new PrimOp(new Op1(new OpIsTag(q('Nothing', 'Data.Maybe')), loc(maybeTy, 'idx', 72)))), litB(false)),
        new Pair(typed(bTy, new PrimOp(new Op1(new OpIsTag(q('Just', 'Data.Maybe')), loc(maybeTy, 'idx', 72)))), litB(true)),
      ], typed(bTy, new Fail('unreachable')))),
    )),
  ),
);

// 6. `findIndexImpl` extracting the `Just` Int index (on Number with IEEE-754 edge cases)
//    plus partial-app predicate (`hasNamePrefix`) on Record array!
const findIndexNumOrNeg1 = typed(
  new Func([nTy, new ArrTy(nTy)], iTy),
  new Abs([p('want', 80), p('nums', 81)],
    typed(iTy, new Let(new Just('idx'), 82,
      typed(maybeTy, new UncurriedApp(varFindIndexImpl, [
        varMaybeJust,
        ctorNothing,
        typed(new Func([nTy], bTy), new Abs([p('x', 83)], eqN(loc(nTy, 'x', 83), loc(nTy, 'want', 80)))),
        loc(new ArrTy(nTy), 'nums', 81),
      ])),
      typed(iTy, new Branch([
        new Pair(
          typed(bTy, new PrimOp(new Op1(new OpIsTag(q('Just', 'Data.Maybe')), loc(maybeTy, 'idx', 82)))),
          typed(iTy, new Accessor(loc(maybeTy, 'idx', 82), new GetCtorField(q('Just', 'Data.Maybe'), 'Product', 'Maybe', 'Just', 'value0', 0))),
        ),
      ], litI(-1))),
    )),
  ),
);

const findRecIndexStandalone = typed(
  new Func([sTy, new ArrTy(recTy)], maybeTy),
  new Abs([p('want', 90), p('recs', 91)],
    typed(maybeTy, new UncurriedApp(varFindIndexImpl, [
      varMaybeJust,
      ctorNothing,
      new App(new Var(q('hasNamePrefix')), [loc(sTy, 'want', 90)]),
      loc(new ArrTy(recTy), 'recs', 91),
    ])),
  ),
);

const arities = mapFromFoldable(ordString)(foldableArray)([
  new Tuple('Data_List_Types_Cons', new Func([anyTy, listTy], listTy)),
  new Tuple('Data_List_Types_Nil', listTy),
  new Tuple('Data_Maybe_Just', new Func([anyTy], maybeTy)),
  new Tuple('Data_Maybe_Nothing', maybeTy),
  new Tuple('Data_Foldable_foldMap', new Func([anyTy, anyTy, new Func([anyTy], anyTy), anyTy], anyTy)),
  new Tuple(`${M}_Plain`, new Func([iTy], itemTy)),
  new Tuple(`${M}_Tagged`, new Func([sTy], itemTy)),
  new Tuple(`${M}_isTaggedItem`, new Func([itemTy], bTy)),
  new Tuple(`${M}_hasNamePrefix`, new Func([sTy, recTy], bTy)),
  new Tuple(`${M}_listAnyRecShortCircuit`, new Func([listTy, sTy], bTy)),
  new Tuple(`${M}_listAllTwoPartialApp`, new Func([listTy, listTy], bTy)),
  new Tuple(`${M}_listFusedFilterMapAny`, new Func([listTy, iTy], bTy)),
  new Tuple(`${M}_arrayAnyAllModes`, new Func([new ArrTy(itemTy), new ArrTy(recTy), sTy, new ArrTy(iTy), new Func([iTy], bTy)], bTy)),
  new Tuple(`${M}_elemStrArray`, new Func([sTy, new ArrTy(sTy)], bTy)),
  new Tuple(`${M}_findIndexNumOrNeg1`, new Func([nTy, new ArrTy(nTy)], iTy)),
  new Tuple(`${M}_findRecIndexStandalone`, new Func([sTy, new ArrTy(recTy)], maybeTy)),
]);

const shapes = setFromFoldable(foldableArray)(ordString)(['active,name,score']);
const dataDecls = [
  {
    name: 'Item',
    typeVars: [],
    constructors: [
      { name: 'Plain', fields: [iTy] },
      { name: 'Tagged', fields: [sTy] },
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
    'isTaggedItem',
    'hasNamePrefix',
    'listAnyRecShortCircuit',
    'listAllTwoPartialApp',
    'listFusedFilterMapAny',
    'arrayAnyAllModes',
    'elemStrArray',
    'findIndexNumOrNeg1',
    'findRecIndexStandalone',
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
        new Tuple('isTaggedItem', isTaggedItem),
        new Tuple('hasNamePrefix', hasNamePrefix),
        new Tuple('listAnyRecShortCircuit', listAnyRecShortCircuit),
        new Tuple('listAllTwoPartialApp', listAllTwoPartialApp),
        new Tuple('listFusedFilterMapAny', listFusedFilterMapAny),
        new Tuple('arrayAnyAllModes', arrayAnyAllModes),
        new Tuple('elemStrArray', elemStrArray),
        new Tuple('findIndexNumOrNeg1', findIndexNumOrNeg1),
        new Tuple('findRecIndexStandalone', findRecIndexStandalone),
      ],
    },
  ],
});

const root = fileURLToPath(new URL('../../', import.meta.url));
const runtime = join(root, 'runtime/perceus_ptr/src/lib.rs');

test('boolean foldMap and array any/all/findIndex emit zero-alloc short-circuiting loops with no Monoid or foldMap calls', () => {
  assert.doesNotMatch(generated, /Data_Foldable_foldMap/, 'must eliminate all boolean foldMap calls');
  assert.doesNotMatch(generated, /Data_Array_anyImpl|Data_Array_allImpl|Data_Array_findIndexImpl/, 'must eliminate all Array anyImpl/allImpl/findIndexImpl calls');
  assert.doesNotMatch(generated, /Monoid|Semigroup/, 'must eliminate Monoid/Semigroup dictionary allocations');
  assert.doesNotMatch(generated, /Func1::Shared/, 'must not heap-allocate closures for any/all/findIndex predicates');
  assert.match(generated, /while let Purs_Data_List_Types::List::Cons/, 'List any/all must borrow the List spine');
  assert.match(generated, /purust_core::IntItemsRef::from/, 'Array any/all/findIndex must dispatch through IntItemsRef');
  const elemFn = generated.slice(
    generated.indexOf(`pub fn ${M}_elemStrArray`),
    generated.indexOf(`pub fn ${M}_findIndexNumOrNeg1`),
  );
  assert.match(elemFn, /: &str = __fi_el\.unwrap_string_ref\(\)/, 'elemStrArray must borrow &str elements without cloning PursString');
  assert.doesNotMatch(elemFn, /Maybe::Just/, 'elemStrArray must fuse Maybe branch with zero Maybe allocation');
});

function buildAndRun(threaded) {
  const preludeRaw = codegenPrelude(shapes);
  const prelude = threaded ? threadedPrelude(preludeRaw) : preludeRaw;
  const body = threaded ? threadedRust(generated) : generated;

  const arcOrRc = threaded ? 'std::sync::Arc' : 'std::rc::Rc';
  const ptrNew = `${arcOrRc}::new`;

  const listModStub = `mod Purs_Data_List_Types {
    #[derive(Clone)]
    pub enum List { Nil, Cons(crate::UnknownType, ${arcOrRc}<List>) }
}
mod Purs_Data_Maybe {
    #[derive(Clone)]
    pub enum Maybe { Nothing, Just(crate::UnknownType) }
    impl Maybe { pub fn __purust_ctor_Nothing() -> ${arcOrRc}<Self> { ${arcOrRc}::new(Self::Nothing) } }
}`;

  const mkListFn = `fn mk_list(items: Vec<crate::UnknownType>) -> ${arcOrRc}<Purs_Data_List_Types::List> {
    let mut cur = ${arcOrRc}::new(Purs_Data_List_Types::List::Nil);
    for v in items.into_iter().rev() {
        cur = ${arcOrRc}::new(Purs_Data_List_Types::List::Cons(v, cur));
    }
    cur
}`;

  const src = `${prelude}
extern crate self as purust_core;
#[path = ${JSON.stringify(runtime)}] mod perceus_ptr;

${listModStub}

${body}

${mkListFn}

fn mk_rec(active: bool, name: &str, score: f64) -> crate::UnknownType {
    purust_core::Record_active_name_score::into_value(purust_core::Record_active_name_score {
        active: Some(crate::mk_bool(active)),
        name: Some(purust_core::Value::SharedString(purust_core::PursString::from_str_slice(name))),
        score: Some(crate::mk_number(score)),
    })
}

fn main() {
    // 1. List.any over Records with short-circuiting sentinel (-999.0 must NEVER be reached!)
    let recs_list = mk_list(vec![
        mk_rec(false, "hit", 1.0),
        mk_rec(true, "hit", 2.0),
        mk_rec(true, "bomb", -999.0),
    ]);
    assert!(${M}_listAnyRecShortCircuit(recs_list.clone(), purust_core::PursString::from_str_slice("hit")));
    assert!(!${M}_listAnyRecShortCircuit(mk_list(vec![]), purust_core::PursString::from_str_slice("hit")));
    assert!(!${M}_listAnyRecShortCircuit(mk_list(vec![mk_rec(false, "hit", 1.0)]), purust_core::PursString::from_str_slice("hit")));

    // 2. Partial-app List.all with IEEE-754 numbers (-0.0, +0.0, +Inf, NaN) + short-circuiting on Int list
    let good_nums = mk_list(vec![crate::mk_number(-0.0), crate::mk_number(0.0), crate::mk_number(f64::INFINITY)]);
    let nan_nums = mk_list(vec![crate::mk_number(1.0), crate::mk_number(f64::NAN)]);
    let neg_inf_nums = mk_list(vec![crate::mk_number(f64::NEG_INFINITY)]);
    let good_ints = mk_list(vec![crate::mk_int(1), crate::mk_int(2), crate::mk_int(3)]);
    let short_ints = mk_list(vec![crate::mk_int(1), crate::mk_int(0), crate::mk_int(-999)]);
    assert!(${M}_listAllTwoPartialApp(good_nums.clone(), good_ints.clone()));
    assert!(!${M}_listAllTwoPartialApp(nan_nums, good_ints.clone()));
    assert!(!${M}_listAllTwoPartialApp(neg_inf_nums, good_ints.clone()));
    assert!(!${M}_listAllTwoPartialApp(good_nums.clone(), short_ints));
    assert!(${M}_listAllTwoPartialApp(mk_list(vec![]), mk_list(vec![])));

    // 3. Fused filter + map + any on List (verifying continue advances cursor cleanly!)
    let mix_ints = mk_list(vec![crate::mk_int(-20), crate::mk_int(-15), crate::mk_int(-5), crate::mk_int(7)]);
    assert!(${M}_listFusedFilterMapAny(mix_ints.clone(), 5));
    assert!(${M}_listFusedFilterMapAny(mix_ints.clone(), 17));
    assert!(!${M}_listFusedFilterMapAny(mix_ints.clone(), -5));
    assert!(!${M}_listFusedFilterMapAny(mk_list(vec![]), 10));

    // 4. Array any/all across all 4 predicate modes (top-level Var, partial App, Let-wrapped lambda, dynamic Func1)
    let items_ok = crate::mk_array(vec![
        purust_core::Value::box_shared(${ptrNew}(crate::Item::Plain(1))),
        purust_core::Value::box_shared(${ptrNew}(crate::Item::Tagged(purust_core::PursString::from_str_slice("ok")))),
    ]);
    let items_no = crate::mk_array(vec![
        purust_core::Value::box_shared(${ptrNew}(crate::Item::Plain(1))),
    ]);
    let recs_ok = crate::mk_array(vec![
        mk_rec(true, "alpha", -0.0),
        mk_rec(false, "beta", f64::INFINITY),
    ]);
    let recs_nan = crate::mk_array(vec![
        mk_rec(true, "alpha", 1.0),
        mk_rec(true, "beta", f64::NAN),
    ]);
    let recs_neg = crate::mk_array(vec![
        mk_rec(true, "alpha", -1.0),
    ]);
    let nums_ok = crate::mk_array(vec![crate::mk_int(2), crate::mk_int(4), crate::mk_int(6)]);
    let nums_bad = crate::mk_array(vec![crate::mk_int(2), crate::mk_int(3), crate::mk_int(6)]);
    let is_even = purust_core::Func1::Shared(${arcOrRc}::new(|x: i64| -> bool { x % 2 == 0 }));

    assert!(${M}_arrayAnyAllModes(items_ok.clone(), recs_ok.clone(), purust_core::PursString::from_str_slice("beta"), nums_ok.clone(), is_even.clone()));
    assert!(!${M}_arrayAnyAllModes(items_no, recs_ok.clone(), purust_core::PursString::from_str_slice("beta"), nums_ok.clone(), is_even.clone()));
    assert!(!${M}_arrayAnyAllModes(items_ok.clone(), recs_ok.clone(), purust_core::PursString::from_str_slice("missing"), nums_ok.clone(), is_even.clone()));
    assert!(!${M}_arrayAnyAllModes(items_ok.clone(), recs_neg, purust_core::PursString::from_str_slice("alpha"), nums_ok.clone(), is_even.clone()));
    // Note: !(0.0 > NaN) is true (IEEE-754 NaN comparisons are always false!), verifying exact semantics!
    assert!(${M}_arrayAnyAllModes(items_ok.clone(), recs_nan, purust_core::PursString::from_str_slice("beta"), nums_ok.clone(), is_even.clone()));
    assert!(!${M}_arrayAnyAllModes(items_ok, recs_ok.clone(), purust_core::PursString::from_str_slice("beta"), nums_bad, is_even));

    // 5. Fused elemStrArray (&str borrow, zero Maybe)
    let strs = crate::mk_array(vec![
        purust_core::Value::SharedString(purust_core::PursString::from_str_slice("alpha")),
        purust_core::Value::SharedString(purust_core::PursString::from_str_slice("beta")),
        purust_core::Value::SharedString(purust_core::PursString::from_str_slice("gamma")),
    ]);
    assert!(${M}_elemStrArray(purust_core::PursString::from_str_slice("beta"), strs.clone()));
    assert!(!${M}_elemStrArray(purust_core::PursString::from_str_slice("delta"), strs.clone()));
    assert!(!${M}_elemStrArray(purust_core::PursString::from_str_slice("alpha"), crate::mk_array(vec![])));

    // 6. Fused findIndexNumOrNeg1 (IEEE-754: -0.0 == 0.0, NaN != NaN, +Inf == +Inf) + standalone findRecIndexStandalone
    let fnums = purust_core::Value::NumberArray(perceus_ptr::PerceusPtr::new(vec![f64::NAN, -0.0, 2.5, f64::INFINITY]));
    assert_eq!(${M}_findIndexNumOrNeg1(0.0, fnums.clone()), 1);
    assert_eq!(${M}_findIndexNumOrNeg1(-0.0, fnums.clone()), 1);
    assert_eq!(${M}_findIndexNumOrNeg1(f64::INFINITY, fnums.clone()), 3);
    assert_eq!(${M}_findIndexNumOrNeg1(f64::NAN, fnums.clone()), -1);
    assert_eq!(${M}_findIndexNumOrNeg1(9.0, fnums), -1);
    match ${M}_findRecIndexStandalone(purust_core::PursString::from_str_slice("beta"), recs_ok.clone()).as_ref() {
        Purs_Data_Maybe::Maybe::Just(v) => assert_eq!(v.unwrap_int(), 1),
        _ => panic!("expected Just(1)"),
    }
    match ${M}_findRecIndexStandalone(purust_core::PursString::from_str_slice("nope"), recs_ok).as_ref() {
        Purs_Data_Maybe::Maybe::Nothing => {}
        _ => panic!("expected Nothing"),
    }
    println!("OK");
}
`;
  const dir = mkdtempSync(join(tmpdir(), `purust-bool-fm-${threaded ? 'arc' : 'rc'}-`));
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

test('boolean foldMap and array any/all execute cleanly in Rc mode', () => {
  buildAndRun(false);
});

test('boolean foldMap and array any/all execute cleanly in Arc (--threaded) mode', () => {
  buildAndRun(true);
});
