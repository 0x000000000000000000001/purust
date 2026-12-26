// Multi-type & IEEE-754 regression tests (Rc + Arc/--threaded) for:
// 1. Local Prelude dictionary lowering (`let d = ordInt/ordNumber/ordString/ordChar/ordBoolean/
//    eqInt/eqNumber/eqString/eqChar/eqBoolean/semiringInt/ringInt`) + dead dict binding elision
//    + first-class dict fallback preservation.
// 2. Stopping flat let chains before local Abs/UncurriedAbs so non-escaping local helper functions
//    lower to zero-alloc static Rust `fn`s instead of heap-allocated `Func1::Shared`.
// 3. Multi-level nested record and ADT borrow chains (`adt.rec.inner.code`, `rec.mid.leaf.tag`)
//    emitting `std::borrow::Cow::Borrowed` with zero intermediate `.clone()` and working on
//    shared values + dynamic fallback records.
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
  ADT, Any, Boolean as Bool, Char, Func, Int, LitBoolean, LitInt, LitRecord, LitString,
  Number as Num, Prop, Qualified, Record, Row, String as Str,
} from '../../output/PureScript.Backend.Optimizer.CoreFn/index.js';
import {
  Abs, Accessor, App, Branch, CtorSaturated, Fail, GetCtorField, GetProp, Let,
  Lit, Local, Op1, Op2, OpAdd, OpBooleanNot, OpEq, OpGt, OpIntNum, OpIntOrd, OpIsTag,
  Pair, PrimOp, Typed, Var,
} from '../../output/PureScript.Backend.Optimizer.Syntax/index.js';
import { threadedPrelude, threadedRust } from '../../src/Purust/Threading.js';

const M = 'LocalPreludeNestedBorrow';
const iTy = Int.value;
const nTy = Num.value;
const sTy = Str.value;
const bTy = Bool.value;
const cTy = Char.value;
const anyTy = Any.value;
const ordTy = new ADT('Ordering', ['Data', 'Ordering', 'Ordering'], []);
const boxTy = new ADT('Carrier', [M, 'Carrier'], []);

const leafTy = new Record(new Row([
  new Tuple('code', iTy),
  new Tuple('flag', bTy),
  new Tuple('label', sTy),
  new Tuple('score', nTy),
], Nothing.value));

const midTy = new Record(new Row([
  new Tuple('leaf', leafTy),
  new Tuple('tag', sTy),
], Nothing.value));

const outerTy = new Record(new Row([
  new Tuple('mid', midTy),
  new Tuple('ver', iTy),
], Nothing.value));

const q = (name, mod = M) => new Qualified(mod === null ? Nothing.value : new Just(mod), name);
const typed = (t, e) => new Typed(t, e);
const p = (name, lvl) => new Tuple(new Just(name), lvl);
const loc = (t, name, lvl) => typed(t, new Local(new Just(name), lvl));
const litI = n => typed(iTy, new Lit(new LitInt(n)));
const litS = s => typed(sTy, new Lit(new LitString(s)));
const litB = b => typed(bTy, new Lit(new LitBoolean(b)));
const eqI = (a, b) => typed(bTy, new PrimOp(new Op2(new OpIntOrd(OpEq.value), a, b)));
const gtI = (a, b) => typed(bTy, new PrimOp(new Op2(new OpIntOrd(OpGt.value), a, b)));
const addI = (a, b) => typed(iTy, new PrimOp(new Op2(new OpIntNum(OpAdd.value), a, b)));
const notB = a => typed(bTy, new PrimOp(new Op1(OpBooleanNot.value, a)));
const isLT = e => typed(bTy, new PrimOp(new Op1(new OpIsTag(q('LT', 'Data.Ordering')), e)));
const isGT = e => typed(bTy, new PrimOp(new Op1(new OpIsTag(q('GT', 'Data.Ordering')), e)));
const isEQ = e => typed(bTy, new PrimOp(new Op1(new OpIsTag(q('EQ', 'Data.Ordering')), e)));

const dictCall = (dictLoc, meth, retTy, a, b) =>
  typed(retTy, new App(new Accessor(dictLoc, new GetProp(meth)), [a, b]));

// 1. Local Prelude dictionary aliases inside a Let chain across Int, Number, String, Char, Boolean
const cmpIntLocalDict = typed(
  new Func([iTy, iTy], iTy),
  new Abs([p('a', 0), p('b', 1)],
    new Let(new Just('pad'), 2, addI(loc(iTy, 'a', 0), litI(0)),
      new Let(new Just('dOrd'), 3, new Var(q('ordInt', 'Data.Ord')),
        new Let(new Just('dRing'), 4, new Var(q('ringInt', 'Data.Ring')),
          new Let(new Just('dSemi'), 5, new Var(q('semiringInt', 'Data.Semiring')),
            new Let(new Just('dEq'), 6, new Var(q('eqInt', 'Data.Eq')),
              typed(iTy, new Branch([
                new Pair(dictCall(loc(anyTy, 'dEq', 6), 'eq', bTy, loc(iTy, 'pad', 2), loc(iTy, 'b', 1)), litI(0)),
                new Pair(isLT(dictCall(loc(anyTy, 'dOrd', 3), 'compare', ordTy, loc(iTy, 'pad', 2), loc(iTy, 'b', 1))),
                  dictCall(loc(anyTy, 'dRing', 4), 'sub', iTy, loc(iTy, 'pad', 2), loc(iTy, 'b', 1))),
              ], dictCall(loc(anyTy, 'dSemi', 5), 'add', iTy, loc(iTy, 'pad', 2), loc(iTy, 'b', 1)))),
            ),
          ),
        ),
      ),
    ),
  ),
);

const cmpNumLocalDict = typed(
  new Func([nTy, nTy], iTy),
  new Abs([p('a', 10), p('b', 11)],
    new Let(new Just('dOrd'), 12, new Var(q('ordNumber', 'Data.Ord')),
      new Let(new Just('dEq'), 13, new Var(q('eqNumber', 'Data.Eq')),
        new Let(new Just('ordRes'), 14, dictCall(loc(anyTy, 'dOrd', 12), 'compare', ordTy, loc(nTy, 'a', 10), loc(nTy, 'b', 11)),
          typed(iTy, new Branch([
            new Pair(dictCall(loc(anyTy, 'dEq', 13), 'eq', bTy, loc(nTy, 'a', 10), loc(nTy, 'b', 11)), litI(0)),
            new Pair(isLT(loc(ordTy, 'ordRes', 14)), litI(-1)),
            new Pair(isGT(loc(ordTy, 'ordRes', 14)), litI(1)),
          ], litI(99))), // NaN: eq is false, ordNumberImpl returns GT -> 1 (matches JS x < y ? LT : x === y ? EQ : GT)
        ),
      ),
    ),
  ),
);

const cmpStrCharBoolLocalDict = typed(
  new Func([sTy, sTy, cTy, cTy, bTy, bTy], iTy),
  new Abs([p('sa', 20), p('sb', 21), p('ca', 22), p('cb', 23), p('ba', 24), p('bb', 25)],
    new Let(new Just('dOrdS'), 26, new Var(q('ordString', 'Data.Ord')),
      new Let(new Just('dEqS'), 27, new Var(q('eqString', 'Data.Eq')),
        new Let(new Just('dOrdC'), 28, new Var(q('ordChar', 'Data.Ord')),
          new Let(new Just('dOrdB'), 29, new Var(q('ordBoolean', 'Data.Ord')),
            new Let(new Just('dEqB'), 30, new Var(q('eqBoolean', 'Data.Eq')),
              addI(
                typed(iTy, new Branch([
                  new Pair(dictCall(loc(anyTy, 'dEqS', 27), 'eq', bTy, loc(sTy, 'sa', 20), loc(sTy, 'sb', 21)), litI(0)),
                  new Pair(isLT(dictCall(loc(anyTy, 'dOrdS', 26), 'compare', ordTy, loc(sTy, 'sa', 20), loc(sTy, 'sb', 21))), litI(1)),
                ], litI(2))),
                addI(
                  typed(iTy, new Branch([
                    new Pair(isLT(dictCall(loc(anyTy, 'dOrdC', 28), 'compare', ordTy, loc(cTy, 'ca', 22), loc(cTy, 'cb', 23))), litI(10)),
                    new Pair(isEQ(dictCall(loc(anyTy, 'dOrdC', 28), 'compare', ordTy, loc(cTy, 'ca', 22), loc(cTy, 'cb', 23))), litI(20)),
                  ], litI(30))),
                  typed(iTy, new Branch([
                    new Pair(dictCall(loc(anyTy, 'dEqB', 30), 'eq', bTy, loc(bTy, 'ba', 24), loc(bTy, 'bb', 25)), litI(100)),
                    new Pair(isLT(dictCall(loc(anyTy, 'dOrdB', 29), 'compare', ordTy, loc(bTy, 'ba', 24), loc(bTy, 'bb', 25))), litI(200)),
                  ], litI(300))),
                ),
              ),
            ),
          ),
        ),
      ),
    ),
  ),
);

// First-class dict fallback: passed to a helper function, so binding MUST NOT be elided.
const useDictFirstClass = typed(
  new Func([anyTy, iTy, iTy], ordTy),
  new Abs([p('d', 35), p('x', 36), p('y', 37)],
    dictCall(loc(anyTy, 'd', 35), 'compare', ordTy, loc(iTy, 'x', 36), loc(iTy, 'y', 37)),
  ),
);

const dictEscapesFallback = typed(
  new Func([iTy, iTy], iTy),
  new Abs([p('x', 38), p('y', 39)],
    new Let(new Just('dOrd'), 40, new Var(q('ordInt', 'Data.Ord')),
      new Let(new Just('r'), 41, typed(ordTy, new App(new Var(q('useDictFirstClass')), [loc(anyTy, 'dOrd', 40), loc(iTy, 'x', 38), loc(iTy, 'y', 39)])),
        typed(iTy, new Branch([
          new Pair(isLT(loc(ordTy, 'r', 41)), litI(-1)),
          new Pair(isGT(loc(ordTy, 'r', 41)), litI(1)),
        ], litI(0))),
      ),
    ),
  ),
);

// 2a. Small non-escaping local helper after a `let` (beta-inlined with zero closure alloc).
const localHelperAfterLet = typed(
  new Func([iTy, sTy], iTy),
  new Abs([p('x', 50), p('tag', 51)],
    new Let(new Just('base'), 52, addI(loc(iTy, 'x', 50), litI(5)),
      new Let(new Just('adjust'), 53,
        typed(new Func([bTy], iTy), new Abs([p('big', 54)],
          typed(iTy, new Branch([
            new Pair(loc(bTy, 'big', 54), addI(loc(iTy, 'base', 52), litI(100))),
          ], addI(loc(iTy, 'base', 52), litI(1)))),
        )),
        typed(iTy, new Branch([
          new Pair(gtI(loc(iTy, 'x', 50), litI(10)), typed(iTy, new App(loc(new Func([bTy], iTy), 'adjust', 53), [litB(true)]))),
          new Pair(gtI(loc(iTy, 'x', 50), litI(0)), typed(iTy, new App(loc(new Func([bTy], iTy), 'adjust', 53), [litB(false)]))),
        ], loc(iTy, 'base', 52))),
      ),
    ),
  ),
);

// 2b. Larger non-escaping local helper (3 call sites, not beta-inlined -> lowered to static `fn *_impl`).
const largeLocalHelperAfterLet = typed(
  new Func([iTy, iTy], iTy),
  new Abs([p('x', 80), p('y', 81)],
    new Let(new Just('base'), 82, addI(loc(iTy, 'x', 80), loc(iTy, 'y', 81)),
      new Let(new Just('step'), 83,
        typed(new Func([iTy], iTy), new Abs([p('k', 84)],
          new Let(new Just('a'), 85, addI(loc(iTy, 'base', 82), loc(iTy, 'k', 84)),
            new Let(new Just('b'), 86, addI(loc(iTy, 'a', 85), loc(iTy, 'a', 85)),
              new Let(new Just('c'), 87, addI(loc(iTy, 'b', 86), litI(7)),
                typed(iTy, new Branch([
                  new Pair(gtI(loc(iTy, 'c', 87), litI(50)), addI(loc(iTy, 'c', 87), litI(10))),
                  new Pair(gtI(loc(iTy, 'c', 87), litI(20)), addI(loc(iTy, 'c', 87), litI(3))),
                ], addI(loc(iTy, 'c', 87), litI(1)))),
              ),
            ),
          ),
        )),
        addI(
          typed(iTy, new App(loc(new Func([iTy], iTy), 'step', 83), [litI(1)])),
          addI(
            typed(iTy, new App(loc(new Func([iTy], iTy), 'step', 83), [litI(5)])),
            typed(iTy, new App(loc(new Func([iTy], iTy), 'step', 83), [litI(20)])),
          ),
        ),
      ),
    ),
  ),
);

// Escaping local closure after a let MUST still work properly (fallback to Func1::Shared).
const escapingClosureAfterLet = typed(
  new Func([iTy], new Func([iTy], iTy)),
  new Abs([p('x', 55)],
    new Let(new Just('base'), 56, addI(loc(iTy, 'x', 55), litI(3)),
      new Let(new Just('adder'), 57,
        typed(new Func([iTy], iTy), new Abs([p('y', 58)], addI(loc(iTy, 'base', 56), loc(iTy, 'y', 58)))),
        loc(new Func([iTy], iTy), 'adder', 57),
      ),
    ),
  ),
);

// 3. Multi-level nested record & ADT borrow chains:
//    carrier -> outer -> mid -> leaf -> { code, flag, label, score }
const carrierOuter = (cLoc) => typed(outerTy, new Accessor(cLoc, new GetCtorField(q('Carrier'), 'Product', 'Carrier', 'Carrier', 'value0', 0)));
const readNestedFromCarrier = typed(
  new Func([boxTy], iTy),
  new Abs([p('c', 60)],
    new Let(new Just('code'), 61,
      typed(iTy, new Accessor(
        typed(leafTy, new Accessor(
          typed(midTy, new Accessor(carrierOuter(loc(boxTy, 'c', 60)), new GetProp('mid'))),
          new GetProp('leaf'),
        )),
        new GetProp('code'),
      )),
      new Let(new Just('flag'), 62,
        typed(bTy, new Accessor(
          typed(leafTy, new Accessor(
            typed(midTy, new Accessor(carrierOuter(loc(boxTy, 'c', 60)), new GetProp('mid'))),
            new GetProp('leaf'),
          )),
          new GetProp('flag'),
        )),
        typed(iTy, new Branch([
          new Pair(loc(bTy, 'flag', 62), addI(loc(iTy, 'code', 61), litI(1000))),
        ], loc(iTy, 'code', 61))),
      ),
    ),
  ),
);

const readNestedScoreFromRecord = typed(
  new Func([outerTy], nTy),
  new Abs([p('o', 70)],
    typed(nTy, new Accessor(
      typed(leafTy, new Accessor(
        typed(midTy, new Accessor(loc(outerTy, 'o', 70), new GetProp('mid'))),
        new GetProp('leaf'),
      )),
      new GetProp('score'),
    )),
  ),
);

const readNestedLabelFromRecord = typed(
  new Func([outerTy], sTy),
  new Abs([p('o', 75)],
    typed(sTy, new Accessor(
      typed(leafTy, new Accessor(
        typed(midTy, new Accessor(loc(outerTy, 'o', 75), new GetProp('mid'))),
        new GetProp('leaf'),
      )),
      new GetProp('label'),
    )),
  ),
);

const arities = mapFromFoldable(ordString)(foldableArray)([
  new Tuple('Data_Ordering_LT', ordTy),
  new Tuple('Data_Ordering_EQ', ordTy),
  new Tuple('Data_Ordering_GT', ordTy),
  new Tuple(`${M}_Carrier`, new Func([outerTy], boxTy)),
  new Tuple(`${M}_cmpIntLocalDict`, new Func([iTy, iTy], iTy)),
  new Tuple(`${M}_cmpNumLocalDict`, new Func([nTy, nTy], iTy)),
  new Tuple(`${M}_cmpStrCharBoolLocalDict`, new Func([sTy, sTy, cTy, cTy, bTy, bTy], iTy)),
  new Tuple(`${M}_useDictFirstClass`, new Func([anyTy, iTy, iTy], ordTy)),
  new Tuple(`${M}_dictEscapesFallback`, new Func([iTy, iTy], iTy)),
  new Tuple(`${M}_localHelperAfterLet`, new Func([iTy, sTy], iTy)),
  new Tuple(`${M}_largeLocalHelperAfterLet`, new Func([iTy, iTy], iTy)),
  new Tuple(`${M}_escapingClosureAfterLet`, new Func([iTy], new Func([iTy], iTy))),
  new Tuple(`${M}_readNestedFromCarrier`, new Func([boxTy], iTy)),
  new Tuple(`${M}_readNestedScoreFromRecord`, new Func([outerTy], nTy)),
  new Tuple(`${M}_readNestedLabelFromRecord`, new Func([outerTy], sTy)),
]);

const shapes = setFromFoldable(foldableArray)(ordString)([
  'code,flag,label,score',
  'compare',
  'leaf,tag',
  'mid,ver',
]);

const dataDecls = [
  {
    name: 'Carrier',
    typeVars: [],
    constructors: [{ name: 'Carrier', fields: [outerTy] }],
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
    'cmpIntLocalDict',
    'cmpNumLocalDict',
    'cmpStrCharBoolLocalDict',
    'useDictFirstClass',
    'dictEscapesFallback',
    'localHelperAfterLet',
    'largeLocalHelperAfterLet',
    'escapingClosureAfterLet',
    'readNestedFromCarrier',
    'readNestedScoreFromRecord',
    'readNestedLabelFromRecord',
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
        new Tuple('cmpIntLocalDict', cmpIntLocalDict),
        new Tuple('cmpNumLocalDict', cmpNumLocalDict),
        new Tuple('cmpStrCharBoolLocalDict', cmpStrCharBoolLocalDict),
        new Tuple('useDictFirstClass', useDictFirstClass),
        new Tuple('dictEscapesFallback', dictEscapesFallback),
        new Tuple('localHelperAfterLet', localHelperAfterLet),
        new Tuple('largeLocalHelperAfterLet', largeLocalHelperAfterLet),
        new Tuple('escapingClosureAfterLet', escapingClosureAfterLet),
        new Tuple('readNestedFromCarrier', readNestedFromCarrier),
        new Tuple('readNestedScoreFromRecord', readNestedScoreFromRecord),
        new Tuple('readNestedLabelFromRecord', readNestedLabelFromRecord),
      ],
    },
  ],
});

function extractFn(code, fnName) {
  const start = code.indexOf(`pub fn ${fnName}(`);
  assert.notEqual(start, -1, `Expected ${fnName} in generated Rust`);
  const next = code.indexOf('\npub fn ', start + 1);
  return next === -1 ? code.slice(start) : code.slice(start, next);
}

function extractFnFamily(code, fnName) {
  const re = new RegExp(`(?:^|\\n)((?:pub )?fn ${fnName}[^\\n]*\\n[\\s\\S]*?)(?=\\n(?:#\\[inline\\]\\n)?(?:pub )?fn |$)`, 'g');
  const out = [];
  for (const m of code.matchAll(re)) out.push(m[1]);
  assert.ok(out.length > 0, `Expected ${fnName} in generated Rust`);
  return out.join('\n');
}

test('structural assertions: local Prelude dicts, flat-let Abs stopper, nested Cow borrow', () => {
  const cmpIntFn = extractFn(generated, `${M}_cmpIntLocalDict`);
  assert.doesNotMatch(cmpIntFn, /\.compare\)\.invoke/, 'cmpIntLocalDict must lower local ordInt.compare');
  assert.doesNotMatch(cmpIntFn, /\.eq\)\.invoke/, 'cmpIntLocalDict must lower local eqInt.eq');
  assert.doesNotMatch(cmpIntFn, /Data_Ord_ordInt\(\)/, 'cmpIntLocalDict must elide dead ordInt binding');
  assert.doesNotMatch(cmpIntFn, /Data_Ring_ringInt\(\)/, 'cmpIntLocalDict must elide dead ringInt binding');
  assert.doesNotMatch(cmpIntFn, /Data_Semiring_semiringInt\(\)/, 'cmpIntLocalDict must elide dead semiringInt binding');
  assert.doesNotMatch(cmpIntFn, /Data_Eq_eqInt\(\)/, 'cmpIntLocalDict must elide dead eqInt binding');

  const cmpNumFn = extractFn(generated, `${M}_cmpNumLocalDict`);
  assert.doesNotMatch(cmpNumFn, /\.compare\)\.invoke/, 'cmpNumLocalDict must lower local ordNumber.compare');
  assert.doesNotMatch(cmpNumFn, /Data_Ord_ordNumber\(\)/, 'cmpNumLocalDict must elide dead ordNumber binding');
  assert.doesNotMatch(cmpNumFn, /Data_Eq_eqNumber\(\)/, 'cmpNumLocalDict must elide dead eqNumber binding');

  const cmpScbFn = extractFn(generated, `${M}_cmpStrCharBoolLocalDict`);
  assert.doesNotMatch(cmpScbFn, /\.compare\)\.invoke/, 'cmpStrCharBoolLocalDict must lower ordString/ordChar/ordBoolean');
  assert.doesNotMatch(cmpScbFn, /\.eq\)\.invoke/, 'cmpStrCharBoolLocalDict must lower eqString/eqBoolean');
  assert.doesNotMatch(cmpScbFn, /Data_Ord_ordString\(\)/, 'must elide dead ordString binding');
  assert.doesNotMatch(cmpScbFn, /Data_Eq_eqString\(\)/, 'must elide dead eqString binding');

  const escDictFn = extractFn(generated, `${M}_dictEscapesFallback`);
  assert.match(escDictFn, /Data_Ord_ordInt\(\)/, 'escaping first-class dict binding must be preserved');

  const localHelperFn = extractFnFamily(generated, `${M}_localHelperAfterLet`);
  assert.doesNotMatch(localHelperFn, /Func1::Shared/, 'small non-escaping local Abs must not heap-allocate Func1::Shared');

  const largeLocalHelperFn = extractFnFamily(generated, `${M}_largeLocalHelperAfterLet`);
  assert.doesNotMatch(largeLocalHelperFn, /Func1::Shared/, 'larger non-escaping local Abs must not heap-allocate Func1::Shared');

  const nestedCarrierFn = extractFnFamily(generated, `${M}_readNestedFromCarrier`);
  assert.match(nestedCarrierFn, /Cow::Borrowed/, 'nested ADT->record->record read must borrow via Cow::Borrowed');
  assert.doesNotMatch(nestedCarrierFn, /\.mid\.as_ref\(\)\.unwrap\(\)\.clone\(\)/, 'must not clone intermediate mid record');
  assert.doesNotMatch(nestedCarrierFn, /\.leaf\.as_ref\(\)\.unwrap\(\)\.clone\(\)/, 'must not clone intermediate leaf record');

  const nestedScoreFn = extractFnFamily(generated, `${M}_readNestedScoreFromRecord`);
  assert.doesNotMatch(nestedScoreFn, /\.mid\.as_ref\(\)\.unwrap\(\)\.clone\(\)/, 'must not clone intermediate mid record');
  assert.doesNotMatch(nestedScoreFn, /\.leaf\.as_ref\(\)\.unwrap\(\)\.clone\(\)/, 'must not clone intermediate leaf record');

  const nestedLabelFn = extractFnFamily(generated, `${M}_readNestedLabelFromRecord`);
  assert.match(nestedLabelFn, /Cow::Borrowed/, 'nested record->record->record String read must borrow via Cow::Borrowed');
  assert.doesNotMatch(nestedLabelFn, /\.mid\.as_ref\(\)\.unwrap\(\)\.clone\(\)/, 'must not clone intermediate mid record');
  assert.doesNotMatch(nestedLabelFn, /\.leaf\.as_ref\(\)\.unwrap\(\)\.clone\(\)/, 'must not clone intermediate leaf record');
});

function runMode(threaded) {
  const dir = mkdtempSync(join(tmpdir(), `purust-local-prelude-${threaded ? 'arc' : 'rc'}-`));
  try {
    const preludeRaw = codegenPrelude(shapes);
    const preludeSrc = threaded ? threadedPrelude(preludeRaw) : preludeRaw;
    const modSrc = threaded ? threadedRust(generated) : generated;
    const runtime = fileURLToPath(new URL('../../runtime/perceus_ptr/src/lib.rs', import.meta.url));
    const ordStub = `mod Purs_Data_Ordering {
    #[derive(Clone, Copy, PartialEq, Eq, Debug)]
    pub enum Ordering { LT, EQ, GT }
}`;
    const arcOrRc = threaded ? 'std::sync::Arc' : 'std::rc::Rc';
    const testHarness = `${preludeSrc}
extern crate self as purust_core;
#[path = ${JSON.stringify(runtime)}] mod perceus_ptr;

${ordStub}

pub fn Data_Ord_ordInt() -> UnknownType {
    Record_compare::into_value(Record_compare {
        compare: Some(Value::Func2(Func2::Static(|a, b| {
            let x = a.into_int();
            let y = b.into_int();
            let o = if x < y { Purs_Data_Ordering::Ordering::LT } else if x > y { Purs_Data_Ordering::Ordering::GT } else { Purs_Data_Ordering::Ordering::EQ };
            Value::box_shared(${arcOrRc}::new(o))
        }))),
    })
}

${modSrc}

fn mk_nested(code: i64, flag: bool, label: &str, score: f64) -> UnknownType {
    let leaf = Record_code_flag_label_score::into_value(Record_code_flag_label_score {
        code: Some(mk_int(code)),
        flag: Some(mk_bool(flag)),
        label: Some(Value::SharedString(PursString::from_std_string(label.to_string()))),
        score: Some(mk_number(score)),
    });
    let mid = Record_leaf_tag::into_value(Record_leaf_tag {
        leaf: Some(leaf),
        tag: Some(Value::SharedString(PursString::from_static_inline_ascii("mid"))),
    });
    Record_mid_ver::into_value(Record_mid_ver {
        mid: Some(mid),
        ver: Some(mk_int(1)),
    })
}

fn mk_dynamic_nested(code: i64, flag: bool, label: &str, score: f64) -> UnknownType {
    let leaf = Value::record_raw(vec![
        ("code".to_string(), mk_int(code)),
        ("flag".to_string(), mk_bool(flag)),
        ("label".to_string(), Value::SharedString(PursString::from_std_string(label.to_string()))),
        ("score".to_string(), mk_number(score)),
        ("extra".to_string(), mk_int(7)),
    ]);
    let mid = Value::record_raw(vec![
        ("leaf".to_string(), leaf),
        ("tag".to_string(), Value::SharedString(PursString::from_static_inline_ascii("dyn"))),
        ("extra".to_string(), mk_int(8)),
    ]);
    Value::record_raw(vec![
        ("mid".to_string(), mid),
        ("ver".to_string(), mk_int(2)),
        ("extra".to_string(), mk_int(9)),
    ])
}

fn main() {
    // 1. Int local dicts + 32-bit wraparound
    assert_eq!(${M}_cmpIntLocalDict(5, 5), 0);
    assert_eq!(${M}_cmpIntLocalDict(3, 10), -7);
    assert_eq!(${M}_cmpIntLocalDict(10, 3), 13);
    assert_eq!(${M}_cmpIntLocalDict(2147483647, 1), -2147483648);
    assert_eq!(${M}_cmpIntLocalDict(-2147483648, 1), 2147483647);

    // 2. Number local dicts + IEEE-754 edge cases
    assert_eq!(${M}_cmpNumLocalDict(1.5, 1.5), 0);
    assert_eq!(${M}_cmpNumLocalDict(-0.0, 0.0), 0);
    assert_eq!(${M}_cmpNumLocalDict(-1.25, 2.5), -1);
    assert_eq!(${M}_cmpNumLocalDict(f64::INFINITY, 1.0), 1);
    assert_eq!(${M}_cmpNumLocalDict(f64::NEG_INFINITY, f64::INFINITY), -1);
    assert_eq!(${M}_cmpNumLocalDict(f64::NAN, 1.0), 1);
    assert_eq!(${M}_cmpNumLocalDict(f64::NAN, f64::NAN), 1);

    // 3. String / Char / Boolean local dicts
    let s = |x: &str| PursString::from_std_string(x.to_string());
    assert_eq!(${M}_cmpStrCharBoolLocalDict(s("abc"), s("abc"), 'a', 'b', false, true), 0 + 10 + 200);
    assert_eq!(${M}_cmpStrCharBoolLocalDict(s("alpha"), s("beta"), 'z', 'z', true, true), 1 + 20 + 100);
    assert_eq!(${M}_cmpStrCharBoolLocalDict(s("zeta"), s("beta"), 'z', 'a', true, false), 2 + 30 + 300);

    // 4. First-class escaping dict fallback
    assert_eq!(${M}_dictEscapesFallback(1, 2), -1);
    assert_eq!(${M}_dictEscapesFallback(2, 2), 0);
    assert_eq!(${M}_dictEscapesFallback(9, 2), 1);

    // 5. Non-escaping local helper after let + escaping closure fallback
    assert_eq!(${M}_localHelperAfterLet(20, s("hi")), 125);
    assert_eq!(${M}_localHelperAfterLet(5, s("hi")), 11);
    assert_eq!(${M}_localHelperAfterLet(0, s("hi")), 5);
    // step(k): base=10, a=10+k, b=2a, c=2a+7 -> k=1:c=29(+3=32), k=5:c=37(+3=40), k=20:c=67(+10=77) -> sum=149
    assert_eq!(${M}_largeLocalHelperAfterLet(4, 6), 149);
    let add10 = ${M}_escapingClosureAfterLet(7);
    assert_eq!(add10.invoke(5), 15);
    assert_eq!(add10.invoke(-10), 0);

    // 6. Nested ADT -> record -> record borrow chain (typed + shared + dynamic fallback + NaN/-0.0)
    let r1 = mk_nested(42, true, "hello", -0.0);
    let r1_shared = r1.clone();
    let c1 = adt_new(Carrier::Carrier(r1));
    let c1_shared = c1.clone();
    assert_eq!(${M}_readNestedFromCarrier(c1), 1042);
    assert_eq!(${M}_readNestedFromCarrier(c1_shared), 1042);
    let sc0 = ${M}_readNestedScoreFromRecord(r1_shared.clone());
    assert!(sc0 == 0.0 && sc0.is_sign_negative());
    assert_eq!(${M}_readNestedLabelFromRecord(r1_shared).as_str(), "hello");

    let r_nan = mk_nested(7, false, "nan", f64::NAN);
    assert!(${M}_readNestedScoreFromRecord(r_nan.clone()).is_nan());
    assert_eq!(${M}_readNestedFromCarrier(adt_new(Carrier::Carrier(r_nan))), 7);

    // Dynamic fallback records (non-closed shape with extra field)
    let rdyn = mk_dynamic_nested(88, true, "dynamic", f64::INFINITY);
    assert_eq!(${M}_readNestedFromCarrier(adt_new(Carrier::Carrier(rdyn.clone()))), 1088);
    assert!(${M}_readNestedScoreFromRecord(rdyn.clone()).is_infinite());
    assert_eq!(${M}_readNestedLabelFromRecord(rdyn).as_str(), "dynamic");

    println!("OK");
}
`;
    const mainPath = join(dir, 'main.rs');
    const binPath = join(dir, 'test_bin');
    writeFileSync(mainPath, testHarness);
    const r2 = spawnSync('rustc', [
      '--edition=2021', '-O',
      ...(threaded ? ['--cfg', 'feature="threaded"'] : []),
      mainPath, '-o', binPath,
    ], { encoding: 'utf8' });
    assert.equal(r2.status, 0, `rustc failed:\n${r2.stderr}`);
    const run = spawnSync(binPath, [], { encoding: 'utf8' });
    assert.equal(run.status, 0, run.stderr);
    assert.equal(run.stdout.trim(), 'OK');
  } finally {
    rmSync(dir, { recursive: true, force: true });
  }
}

test('local Prelude dict, flat-let Abs stopper, and nested Cow borrow execute cleanly in Rc mode', () => {
  runMode(false);
});

test('local Prelude dict, flat-let Abs stopper, and nested Cow borrow execute cleanly in Arc (--threaded) mode', () => {
  runMode(true);
});
