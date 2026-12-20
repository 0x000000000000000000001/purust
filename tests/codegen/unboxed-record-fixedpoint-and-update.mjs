// Multi-type & IEEE-754 regression tests (Rc + Arc/--threaded) for:
// 1. Fixed-point propagation of module-local `UnboxedRecord` companions across
//    chained and mutually-recursive functions (Int, Number incl. -0.0/NaN/Inf,
//    String, Boolean, ADT fields) + zero-alloc `Update` on unboxed record locals
//    (including 1-field and multi-field updates).
// 2. Boxed pass-through record parameters are NOT forced into UnboxedRecord.
// 3. Single-arm guard `if tiny then early else largeBody` does NOT outline
//    the hot `else` body behind `purust_core::__purust_outline`.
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
  ADT, Any, Boolean as Bool, Func, Int, LitBoolean, LitInt, LitRecord, LitString,
  Number as Num, Prop, Qualified, Record, Row, String as Str,
} from '../../output/PureScript.Backend.Optimizer.CoreFn/index.js';
import {
  Abs, Accessor, App, Branch, CtorSaturated, GetProp, Let, Lit, Local,
  Op2, OpAdd, OpEq, OpIntNum, OpIntOrd, OpLt, OpNumberNum, Pair, PrimOp, Typed,
  Update, Var,
} from '../../output/PureScript.Backend.Optimizer.Syntax/index.js';
import { threadedPrelude, threadedRust } from '../../src/Purust/Threading.js';

const M = 'UnboxedRecFixedPoint';
const iTy = Int.value;
const nTy = Num.value;
const sTy = Str.value;
const bTy = Bool.value;
const anyTy = Any.value;
const tagTy = new ADT('Tag', [M, 'Tag'], []);

const stateTy = new Record(new Row([
  new Tuple('tag', tagTy),
  new Tuple('pos', iTy),
  new Tuple('score', nTy),
  new Tuple('label', sTy),
], Nothing.value));

const oneTy = new Record(new Row([
  new Tuple('only', iTy),
], Nothing.value));

const q = (name, mod = M) => new Qualified(mod === null ? Nothing.value : new Just(mod), name);
const typed = (t, e) => new Typed(t, e);
const p = (name, lvl) => new Tuple(new Just(name), lvl);
const loc = (t, name, lvl) => typed(t, new Local(new Just(name), lvl));
const litI = n => typed(iTy, new Lit(new LitInt(n)));
const litS = s => typed(sTy, new Lit(new LitString(s)));
const litB = b => typed(bTy, new Lit(new LitBoolean(b)));
const addI = (a, b) => typed(iTy, new PrimOp(new Op2(new OpIntNum(OpAdd.value), a, b)));
const addN = (a, b) => typed(nTy, new PrimOp(new Op2(new OpNumberNum(OpAdd.value), a, b)));
const eqI = (a, b) => typed(bTy, new PrimOp(new Op2(new OpIntOrd(OpEq.value), a, b)));
const ltI = (a, b) => typed(bTy, new PrimOp(new Op2(new OpIntOrd(OpLt.value), a, b)));
const mkTagA = n => typed(tagTy, new CtorSaturated(q('TagA'), 'ProductType', 'Tag', 'TagA', [new Tuple('value0', n)]));
const mkTagB = b => typed(tagTy, new CtorSaturated(q('TagB'), 'ProductType', 'Tag', 'TagB', [new Tuple('value0', b)]));

// Leaf constructor returning 4-field closed record (ADT, Int, Number, String)
const mkLeaf = typed(
  new Func([iTy, nTy, sTy, bTy], stateTy),
  new Abs([p('k', 0), p('sc', 1), p('lbl', 2), p('flag', 3)],
    typed(stateTy, new Lit(new LitRecord([
      new Prop('tag', typed(tagTy, new Branch([new Pair(loc(bTy, 'flag', 3), mkTagB(litB(true)))], mkTagA(loc(iTy, 'k', 0))))),
      new Prop('pos', loc(iTy, 'k', 0)),
      new Prop('score', loc(nTy, 'sc', 1)),
      new Prop('label', loc(sTy, 'lbl', 2)),
    ]))),
  ),
);

// Mutually recursive pair: `stepA` tail-calls `stepB` or updates unboxed local from `mkLeaf`;
// `stepB` tail-calls `stepA` or `mkLeaf` (ZERO LitRecord directly in `stepB`, proves fixed-point!).
const stepA = typed(
  new Func([iTy, nTy, sTy], stateTy),
  new Abs([p('k', 10), p('sc', 11), p('lbl', 12)],
    typed(stateTy, new Branch([
      new Pair(ltI(loc(iTy, 'k', 10), litI(1)),
        new Let(new Just('base'), 13,
          typed(stateTy, new App(new Var(q('mkLeaf')), [loc(iTy, 'k', 10), loc(nTy, 'sc', 11), loc(sTy, 'lbl', 12), litB(false)])),
          typed(stateTy, new Update(loc(stateTy, 'base', 13), [
            new Prop('pos', addI(typed(iTy, new Accessor(loc(stateTy, 'base', 13), new GetProp('pos'))), litI(10))),
          ])),
        ),
      ),
    ], typed(stateTy, new App(new Var(q('stepB')), [addI(loc(iTy, 'k', 10), litI(-1)), addN(loc(nTy, 'sc', 11), loc(nTy, 'sc', 11)), loc(sTy, 'lbl', 12)])))),
  ),
);

const stepB = typed(
  new Func([iTy, nTy, sTy], stateTy),
  new Abs([p('k', 20), p('sc', 21), p('lbl', 22)],
    typed(stateTy, new Branch([
      new Pair(eqI(loc(iTy, 'k', 20), litI(0)),
        typed(stateTy, new App(new Var(q('mkLeaf')), [litI(77), loc(nTy, 'sc', 21), loc(sTy, 'lbl', 22), litB(true)])),
      ),
    ], typed(stateTy, new App(new Var(q('stepA')), [addI(loc(iTy, 'k', 20), litI(-1)), loc(nTy, 'sc', 21), loc(sTy, 'lbl', 22)])))),
  ),
);

// Caller consuming stepA's unboxed 4-tuple return
const runChain = typed(
  new Func([iTy, nTy, sTy], iTy),
  new Abs([p('k', 30), p('sc', 31), p('lbl', 32)],
    new Let(new Just('res'), 33,
      typed(stateTy, new App(new Var(q('stepA')), [loc(iTy, 'k', 30), loc(nTy, 'sc', 31), loc(sTy, 'lbl', 32)])),
      addI(typed(iTy, new Accessor(loc(stateTy, 'res', 33), new GetProp('pos'))), litI(1)),
    ),
  ),
);

const runChainScore = typed(
  new Func([iTy, nTy, sTy], nTy),
  new Abs([p('k', 35), p('sc', 36), p('lbl', 37)],
    new Let(new Just('res'), 38,
      typed(stateTy, new App(new Var(q('stepA')), [loc(iTy, 'k', 35), loc(nTy, 'sc', 36), loc(sTy, 'lbl', 37)])),
      typed(nTy, new Accessor(loc(stateTy, 'res', 38), new GetProp('score'))),
    ),
  ),
);

// 1-field unboxed record + Update (verifies trailing comma `(x,)` Rust 1-tuple syntax!)
const mkOne = typed(
  new Func([iTy], oneTy),
  new Abs([p('x', 40)], typed(oneTy, new Lit(new LitRecord([new Prop('only', loc(iTy, 'x', 40))])))),
);

const bumpOne = typed(
  new Func([iTy], oneTy),
  new Abs([p('x', 42)],
    new Let(new Just('r'), 43,
      typed(oneTy, new App(new Var(q('mkOne')), [loc(iTy, 'x', 42)])),
      typed(oneTy, new Update(loc(oneTy, 'r', 43), [
        new Prop('only', addI(typed(iTy, new Accessor(loc(oneTy, 'r', 43), new GetProp('only'))), litI(5))),
      ])),
    ),
  ),
);

const useOne = typed(
  new Func([iTy], iTy),
  new Abs([p('x', 45)],
    new Let(new Just('r'), 46,
      typed(oneTy, new App(new Var(q('bumpOne')), [loc(iTy, 'x', 45)])),
      typed(iTy, new Accessor(loc(oneTy, 'r', 46), new GetProp('only'))),
    ),
  ),
);

// Boxed pass-through parameter must NOT be forced into UnboxedRecord
const passThrough = typed(
  new Func([oneTy, bTy], oneTy),
  new Abs([p('rec', 50), p('flag', 51)],
    typed(oneTy, new Branch([
      new Pair(loc(bTy, 'flag', 51), typed(oneTy, new App(new Var(q('passThrough')), [loc(oneTy, 'rec', 50), litB(false)]))),
    ], loc(oneTy, 'rec', 50))),
  ),
);

// Single-arm guard (`if x == 0 then 0 else <large expression>`) must NOT emit `__purust_outline`
const buildBigExpr = (v, depth) => {
  let e = v;
  for (let i = 0; i < depth; i++) {
    e = addI(e, litI(1));
  }
  return e;
};
const guardedHotBody = typed(
  new Func([iTy], iTy),
  new Abs([p('x', 60)],
    typed(iTy, new Branch([
      new Pair(eqI(loc(iTy, 'x', 60), litI(0)), litI(0)),
    ], new Let(new Just('a'), 61, buildBigExpr(loc(iTy, 'x', 60), 320),
         new Let(new Just('b'), 62, buildBigExpr(loc(iTy, 'a', 61), 320),
           addI(loc(iTy, 'b', 62), litI(0)),
         ),
       ))),
  ),
);

const dataDecls = [
  {
    name: 'Tag',
    vars: [],
    typeVars: [],
    constructors: [
      { name: 'TagA', fields: [iTy] },
      { name: 'TagB', fields: [bTy] },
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

const arities = mapFromFoldable(ordString)(foldableArray)([
  new Tuple(`${M}_TagA`, new Func([iTy], tagTy)),
  new Tuple(`${M}_TagB`, new Func([bTy], tagTy)),
  new Tuple(`${M}_mkLeaf`, new Func([iTy, nTy, sTy, bTy], stateTy)),
  new Tuple(`${M}_stepA`, new Func([iTy, nTy, sTy], stateTy)),
  new Tuple(`${M}_stepB`, new Func([iTy, nTy, sTy], stateTy)),
  new Tuple(`${M}_runChain`, new Func([iTy, nTy, sTy], iTy)),
  new Tuple(`${M}_runChainScore`, new Func([iTy, nTy, sTy], nTy)),
  new Tuple(`${M}_mkOne`, new Func([iTy], oneTy)),
  new Tuple(`${M}_bumpOne`, new Func([iTy], oneTy)),
  new Tuple(`${M}_useOne`, new Func([iTy], iTy)),
  new Tuple(`${M}_passThrough`, new Func([oneTy, bTy], oneTy)),
  new Tuple(`${M}_guardedHotBody`, new Func([iTy], iTy)),
]);

const shapes = setFromFoldable(foldableArray)(ordString)([
  'label,pos,score,tag',
  'only',
]);

const rustCode = codegenModuleWithOptions({
  threaded: false,
  moduleValues: emptySet,
  moduleExports: setFromFoldable(foldableArray)(ordString)([
    'TagA', 'TagB',
    'mkLeaf', 'stepA', 'stepB', 'runChain', 'runChainScore',
    'mkOne', 'bumpOne', 'useOne', 'passThrough', 'guardedHotBody',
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
  foreign: emptySet,
  bindings: [
    { recursive: false, bindings: [new Tuple('mkLeaf', mkLeaf)] },
    { recursive: true, bindings: [new Tuple('stepA', stepA), new Tuple('stepB', stepB)] },
    { recursive: false, bindings: [new Tuple('runChain', runChain)] },
    { recursive: false, bindings: [new Tuple('runChainScore', runChainScore)] },
    { recursive: false, bindings: [new Tuple('mkOne', mkOne)] },
    { recursive: false, bindings: [new Tuple('bumpOne', bumpOne)] },
    { recursive: false, bindings: [new Tuple('useOne', useOne)] },
    { recursive: true, bindings: [new Tuple('passThrough', passThrough)] },
    { recursive: false, bindings: [new Tuple('guardedHotBody', guardedHotBody)] },
  ],
});

test('structural assertions: fixed-point UnboxedRecord, 1-tuple Update, passThrough excluded, hot guard not outlined', () => {
  assert.match(rustCode, /fn UnboxedRecFixedPoint_mkLeaf__unboxed\(/, 'mkLeaf should emit __unboxed');
  assert.match(rustCode, /fn UnboxedRecFixedPoint_stepA__unboxed\(/, 'stepA should emit __unboxed via fixed point');
  assert.match(rustCode, /fn UnboxedRecFixedPoint_stepB__unboxed\(/, 'stepB should emit __unboxed via fixed point');
  assert.match(rustCode, /fn UnboxedRecFixedPoint_bumpOne__unboxed\(/, 'bumpOne should emit 1-field __unboxed');
  assert.doesNotMatch(rustCode, /fn UnboxedRecFixedPoint_passThrough__unboxed\(/, 'passThrough returning boxed param must stay boxed');

  const guardFn = rustCode.slice(rustCode.indexOf('pub fn UnboxedRecFixedPoint_guardedHotBody('));
  assert.doesNotMatch(guardFn, /__purust_outline/, '1-arm guard with tiny then-branch must not outline hot else-branch');
});

function runMode(threaded) {
  const dir = mkdtempSync(join(tmpdir(), `purust-unboxed-fp-${threaded ? 'arc' : 'rc'}-`));
  try {
    const preludeRaw = codegenPrelude(shapes);
    const preludeSrc = threaded ? threadedPrelude(preludeRaw) : preludeRaw;
    const modSrc = threaded ? threadedRust(rustCode) : rustCode;
    const runtime = fileURLToPath(new URL('../../runtime/perceus_ptr/src/lib.rs', import.meta.url));
    const testHarness = `${preludeSrc}
extern crate self as purust_core;
#[path = ${JSON.stringify(runtime)}] mod perceus_ptr;

${modSrc}

fn main() {
    let s = |x: &str| PursString::from_std_string(x.to_string());
    // k = 0 -> stepA takes base case: mkLeaf(0) then pos += 10 -> pos=10 -> runChain = 11
    assert_eq!(${M}_runChain(0, -0.0, s("zero")), 11);
    let sc0 = ${M}_runChainScore(0, -0.0, s("zero"));
    assert!(sc0 == 0.0 && sc0.is_sign_negative());

    // k = 1 -> stepA -> stepB(0, 2*sc) -> mkLeaf(77) -> runChain = 78
    assert_eq!(${M}_runChain(1, 1.5, s("one")), 78);
    assert_eq!(${M}_runChainScore(1, 1.5, s("one")), 3.0);

    // k = 2 -> stepA(2) -> stepB(1, 2*sc) -> stepA(0, 2*sc) -> pos=10 -> runChain = 11
    assert_eq!(${M}_runChain(2, f64::INFINITY, s("inf")), 11);
    assert!(${M}_runChainScore(2, f64::INFINITY, s("inf")).is_infinite());
    assert!(${M}_runChainScore(2, f64::NAN, s("nan")).is_nan());

    // 1-field unboxed record + Update
    assert_eq!(${M}_useOne(37), 42);
    assert_eq!(${M}_useOne(-5), 0);

    // Pass-through boxed record still works
    let one = ${M}_mkOne(99);
    let pt = ${M}_passThrough(one, true);
    assert_eq!(pt.get_only().unwrap_int(), 99);

    // Guarded hot body
    assert_eq!(${M}_guardedHotBody(0), 0);
    assert_eq!(${M}_guardedHotBody(10), 650);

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

test('fixed-point UnboxedRecord, unboxed Update, and non-outlined guard execute in Rc mode', () => {
  runMode(false);
});

test('fixed-point UnboxedRecord, unboxed Update, and non-outlined guard execute in Arc (--threaded) mode', () => {
  runMode(true);
});
