// Multi-type regression tests (Rc + Arc/--threaded) for recursive and
// mutually-recursive `__vborrow` specialization:
//   1. Non-tail self-recursive tree/record walker (both invariant context and
//      varying Value node borrowed as `&Value`, zero Arc/Rc clones on recursive calls).
//   2. Self-recursive TCO loop with invariant Value config (`&Value`) and
//      varying accumulator (`mut i64` / `mut f64`), incl. IEEE-754 NaN/-0.0/±Inf.
//   3. Mutually-recursive pair (`evenRec` / `oddRec`) sharing a read-only Value
//      record parameter (`&Value`), calling each other via `__vborrow`.
//   4. Negative cases: closure-captured Value param and record-updated Value param
//      must NOT be borrowed as `&Value`.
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
  Any, Boolean as Bool, Func, Int, LitBoolean, LitInt, LitNumber, LitString,
  Number as Num, Prop, Qualified, Record, Row, String as Str,
} from '../../output/PureScript.Backend.Optimizer.CoreFn/index.js';
import {
  Abs, Accessor, App, Branch, GetProp, Lit, Local, Op2, OpAdd, OpBooleanAnd,
  OpEq, OpGt, OpIntNum, OpIntOrd, OpNumberNum, OpNumberOrd, OpStringOrd,
  OpSubtract, Pair, PrimOp, Typed, Update, Var,
} from '../../output/PureScript.Backend.Optimizer.Syntax/index.js';
import { threadedPrelude, threadedRust } from '../../src/Purust/Threading.js';

const M = 'RecursiveVborrow';
const iTy = Int.value;
const nTy = Num.value;
const sTy = Str.value;
const bTy = Bool.value;
const anyTy = Any.value;

const cfgTy = new Record(new Row([
  new Tuple('active', bTy),
  new Tuple('bias', nTy),
  new Tuple('factor', iTy),
  new Tuple('tag', sTy),
], Nothing.value));

const q = (name, mod = M) => new Qualified(mod === null ? Nothing.value : new Just(mod), name);
const typed = (t, e) => new Typed(t, e);
const p = (name, lvl) => new Tuple(new Just(name), lvl);
const loc = (t, name, lvl) => typed(t, new Local(new Just(name), lvl));
const litI = n => typed(iTy, new Lit(new LitInt(n)));
const litN = n => typed(nTy, new Lit(new LitNumber(n)));
const litB = b => typed(bTy, new Lit(new LitBoolean(b)));
const addI = (a, b) => typed(iTy, new PrimOp(new Op2(new OpIntNum(OpAdd.value), a, b)));
const subI = (a, b) => typed(iTy, new PrimOp(new Op2(new OpIntNum(OpSubtract.value), a, b)));
const addN = (a, b) => typed(nTy, new PrimOp(new Op2(new OpNumberNum(OpAdd.value), a, b)));
const eqI = (a, b) => typed(bTy, new PrimOp(new Op2(new OpIntOrd(OpEq.value), a, b)));
const gtI = (a, b) => typed(bTy, new PrimOp(new Op2(new OpIntOrd(OpGt.value), a, b)));
const eqN = (a, b) => typed(bTy, new PrimOp(new Op2(new OpNumberOrd(OpEq.value), a, b)));
const eqS = (a, b) => typed(bTy, new PrimOp(new Op2(new OpStringOrd(OpEq.value), a, b)));
const andB = (a, b) => typed(bTy, new PrimOp(new Op2(OpBooleanAnd.value, a, b)));
const getProp = (t, e, prop) => typed(t, new Accessor(e, new GetProp(prop)));

// 1. Self-recursive NON-TAIL tree/record walker:
//    Both `cfg` (invariant) and `node` (varying!) have repr `crate::UnknownType` (Value)
//    and no tail self-calls, so BOTH should be borrowed as `&Value` in `walkTree__vborrow`.
//    `node` is a dynamic Value record `{ kind :: Int, weight :: Number, left :: Any, right :: Any }`.
const walkTreeVar = new Var(q('walkTree'));
const walkTree = typed(
  new Func([cfgTy, anyTy], nTy),
  new Abs([p('cfg', 0), p('node', 1)],
    typed(nTy, new Branch([
      new Pair(
        eqI(getProp(iTy, loc(anyTy, 'node', 1), 'kind'), litI(0)),
        typed(nTy, new Branch([
          new Pair(
            getProp(bTy, loc(cfgTy, 'cfg', 0), 'active'),
            addN(
              getProp(nTy, loc(anyTy, 'node', 1), 'weight'),
              getProp(nTy, loc(cfgTy, 'cfg', 0), 'bias'),
            ),
          ),
        ], getProp(nTy, loc(anyTy, 'node', 1), 'weight'))),
      ),
    ],
      addN(
        typed(nTy, new App(walkTreeVar, [loc(cfgTy, 'cfg', 0), getProp(anyTy, loc(anyTy, 'node', 1), 'left')])),
        typed(nTy, new App(walkTreeVar, [loc(cfgTy, 'cfg', 0), getProp(anyTy, loc(anyTy, 'node', 1), 'right')])),
      ),
    )),
  ),
);

// 2. Self-recursive TCO loop:
//    `cfg` is invariant across tail calls -> borrowed `&Value`!
//    `n` and `acc` vary across tail calls -> owned `mut i64`, `mut f64` (TCO loop!).
const tcoSumVar = new Var(q('tcoSum'));
const tcoSum = typed(
  new Func([cfgTy, iTy, nTy], nTy),
  new Abs([p('cfg', 10), p('n', 11), p('acc', 12)],
    typed(nTy, new Branch([
      new Pair(
        gtI(loc(iTy, 'n', 11), litI(0)),
        typed(nTy, new App(tcoSumVar, [
          loc(cfgTy, 'cfg', 10),
          subI(loc(iTy, 'n', 11), litI(1)),
          typed(nTy, new Branch([
            new Pair(
              andB(
                getProp(bTy, loc(cfgTy, 'cfg', 10), 'active'),
                eqN(getProp(nTy, loc(cfgTy, 'cfg', 10), 'bias'), getProp(nTy, loc(cfgTy, 'cfg', 10), 'bias')),
              ),
              addN(loc(nTy, 'acc', 12), getProp(nTy, loc(cfgTy, 'cfg', 10), 'bias')),
            ),
          ], loc(nTy, 'acc', 12))),
        ])),
      ),
    ], loc(nTy, 'acc', 12))),
  ),
);

// 3. Mutually-recursive pair (`evenRec` / `oddRec`):
//    `cfg` is read-only Value (no String param so `__vborrow` fires instead of `__sborrow`),
//    passed to each other via `__vborrow`.
const evenRecVar = new Var(q('evenRec'));
const oddRecVar = new Var(q('oddRec'));
const evenRec = typed(
  new Func([cfgTy, iTy], iTy),
  new Abs([p('cfg', 20), p('k', 22)],
    typed(iTy, new Branch([
      new Pair(
        eqI(loc(iTy, 'k', 22), litI(0)),
        typed(iTy, new Branch([
          new Pair(
            eqS(getProp(sTy, loc(cfgTy, 'cfg', 20), 'tag'), typed(sTy, new Lit(new LitString('ok')))),
            getProp(iTy, loc(cfgTy, 'cfg', 20), 'factor'),
          ),
        ], litI(1))),
      ),
    ], typed(iTy, new App(oddRecVar, [loc(cfgTy, 'cfg', 20), subI(loc(iTy, 'k', 22), litI(1))])))),
  ),
);
const oddRec = typed(
  new Func([cfgTy, iTy], iTy),
  new Abs([p('cfg', 30), p('k', 32)],
    typed(iTy, new Branch([
      new Pair(
        eqI(loc(iTy, 'k', 32), litI(0)),
        litI(0),
      ),
    ], addI(
      litI(1),
      typed(iTy, new App(evenRecVar, [loc(cfgTy, 'cfg', 30), subI(loc(iTy, 'k', 32), litI(1))])),
    ))),
  ),
);

// 4. Negative cases:
//    (a) `capturedRec`: captures `cfg` in a returned closure -> must NOT emit `__vborrow`.
//    (b) `updatedRec`: updates `cfg` via record `Update` -> must NOT emit `__vborrow`.
const capturedRec = typed(
  new Func([cfgTy], new Func([iTy], iTy)),
  new Abs([p('cfg', 40)],
    typed(new Func([iTy], iTy), new Abs([p('x', 41)],
      addI(getProp(iTy, loc(cfgTy, 'cfg', 40), 'factor'), loc(iTy, 'x', 41)),
    )),
  ),
);

const updatedRec = typed(
  new Func([cfgTy, iTy], cfgTy),
  new Abs([p('cfg', 50), p('f', 51)],
    typed(cfgTy, new Branch([
      new Pair(
        getProp(bTy, loc(cfgTy, 'cfg', 50), 'active'),
        typed(cfgTy, new Update(loc(cfgTy, 'cfg', 50), [new Prop('factor', loc(iTy, 'f', 51))])),
      ),
    ], loc(cfgTy, 'cfg', 50))),
  ),
);

// Caller harness so all helpers are live & called intra-module
const runAll = typed(
  new Func([cfgTy, anyTy, iTy], nTy),
  new Abs([p('cfg', 60), p('tree', 61), p('n', 63)],
    addN(
      addN(
        typed(nTy, new App(walkTreeVar, [loc(cfgTy, 'cfg', 60), loc(anyTy, 'tree', 61)])),
        typed(nTy, new App(tcoSumVar, [loc(cfgTy, 'cfg', 60), loc(iTy, 'n', 63), litN(-0.0)])),
      ),
      typed(nTy, new Branch([
        new Pair(
          gtI(
            addI(
              typed(iTy, new App(evenRecVar, [loc(cfgTy, 'cfg', 60), loc(iTy, 'n', 63)])),
              typed(iTy, new App(new App(new Var(q('capturedRec')), [loc(cfgTy, 'cfg', 60)]), [litI(1)])),
            ),
            getProp(iTy, typed(cfgTy, new App(new Var(q('updatedRec')), [loc(cfgTy, 'cfg', 60), litI(9)])), 'factor'),
          ),
          litN(100.0),
        ),
      ], litN(0.0))),
    ),
  ),
);

const arities = mapFromFoldable(ordString)(foldableArray)([
  new Tuple(`${M}_walkTree`, new Func([cfgTy, anyTy], nTy)),
  new Tuple(`${M}_tcoSum`, new Func([cfgTy, iTy, nTy], nTy)),
  new Tuple(`${M}_evenRec`, new Func([cfgTy, iTy], iTy)),
  new Tuple(`${M}_oddRec`, new Func([cfgTy, iTy], iTy)),
  new Tuple(`${M}_capturedRec`, new Func([cfgTy], new Func([iTy], iTy))),
  new Tuple(`${M}_updatedRec`, new Func([cfgTy, iTy], cfgTy)),
  new Tuple(`${M}_runAll`, new Func([cfgTy, anyTy, iTy], nTy)),
]);

const shapes = setFromFoldable(foldableArray)(ordString)([
  'active,bias,factor,tag',
  'kind,left,right,weight',
]);

const coreMod = {
  name: M,
  imports: [],
  exports: ['walkTree', 'tcoSum', 'evenRec', 'oddRec', 'capturedRec', 'updatedRec', 'runAll'],
  reExports: emptyMap,
  foreign: [],
  decls: [],
  dataDecls: [],
  classDecls: [],
  comments: [],
  path: `${M}.purs`,
  span: { start: { line: 1, column: 1 }, end: { line: 1, column: 1 } },
};

const generated = codegenModuleWithOptions({
  threaded: false,
  moduleValues: emptySet,
  moduleExports: setFromFoldable(foldableArray)(ordString)([
    'walkTree', 'tcoSum', 'evenRec', 'oddRec', 'capturedRec', 'updatedRec', 'runAll',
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
  dataTypes: emptyMap,
  foreign: emptyMap,
  bindings: [
    { recursive: true, bindings: [new Tuple('walkTree', walkTree)] },
    { recursive: true, bindings: [new Tuple('tcoSum', tcoSum)] },
    { recursive: true, bindings: [new Tuple('evenRec', evenRec), new Tuple('oddRec', oddRec)] },
    {
      recursive: false,
      bindings: [
        new Tuple('capturedRec', capturedRec),
        new Tuple('updatedRec', updatedRec),
        new Tuple('runAll', runAll),
      ],
    },
  ],
});

const root = fileURLToPath(new URL('../../', import.meta.url));
const runtime = join(root, 'runtime/perceus_ptr/src/lib.rs');

test('recursive and mutually-recursive read-only Value params emit __vborrow while captured/updated params stay owned', () => {
  assert.match(
    generated,
    new RegExp(`fn ${M}_walkTree__vborrow\\(\\w+: &crate::UnknownType, \\w+: &crate::UnknownType\\)`),
    'non-tail self-recursive walkTree must borrow BOTH invariant cfg and varying node as &Value',
  );
  assert.match(
    generated,
    new RegExp(`${M}_walkTree__vborrow\\(purs_local_0, &\\(`),
    'walkTree recursive calls must pass cfg directly without re-borrowing or cloning',
  );
  assert.match(
    generated,
    new RegExp(`fn ${M}_tcoSum__vborrow\\(\\w+: &crate::UnknownType, mut \\w+: i64, mut \\w+: f64\\)`),
    'TCO self-recursive tcoSum must borrow invariant cfg as &Value while keeping varying params mutable',
  );
  assert.match(
    generated,
    new RegExp(`fn ${M}_evenRec__vborrow\\(\\w+: &crate::UnknownType,`),
    'mutually-recursive evenRec must emit __vborrow',
  );
  assert.match(
    generated,
    new RegExp(`fn ${M}_oddRec__vborrow\\(\\w+: &crate::UnknownType,`),
    'mutually-recursive oddRec must emit __vborrow',
  );
  assert.match(
    generated,
    new RegExp(`${M}_oddRec__vborrow\\(purs_local_20,`),
    'evenRec must call oddRec__vborrow passing cfg directly',
  );
  assert.match(
    generated,
    new RegExp(`${M}_evenRec__vborrow\\(purs_local_30,`),
    'oddRec must call evenRec__vborrow passing cfg directly',
  );
  assert.doesNotMatch(
    generated,
    new RegExp(`fn ${M}_capturedRec__vborrow`),
    'closure-captured param must NOT emit __vborrow',
  );
  assert.doesNotMatch(
    generated,
    new RegExp(`fn ${M}_updatedRec__vborrow`),
    'record-updated param must NOT emit __vborrow',
  );
});

function buildAndRun(threaded) {
  const preludeRaw = codegenPrelude(shapes);
  const prelude = threaded ? threadedPrelude(preludeRaw) : preludeRaw;
  const body = threaded ? threadedRust(generated) : generated;

  const src = `${prelude}
extern crate self as purust_core;
#[path = ${JSON.stringify(runtime)}] mod perceus_ptr;

${body}

fn mk_cfg(active: bool, bias: f64, factor: i64, tag: &str) -> crate::UnknownType {
    crate::Value::record([
        ("active", crate::mk_bool(active)),
        ("bias", crate::mk_number(bias)),
        ("factor", crate::mk_int(factor)),
        ("tag", purust_core::Value::SharedString(purust_core::PursString::from_str_slice(tag))),
    ])
}

fn mk_leaf(weight: f64) -> crate::UnknownType {
    crate::Value::record([
        ("kind", crate::mk_int(0)),
        ("left", crate::mk_int(0)),
        ("right", crate::mk_int(0)),
        ("weight", crate::mk_number(weight)),
    ])
}

fn mk_branch(left: crate::UnknownType, right: crate::UnknownType) -> crate::UnknownType {
    crate::Value::record([
        ("kind", crate::mk_int(1)),
        ("left", left),
        ("right", right),
        ("weight", crate::mk_number(0.0)),
    ])
}

fn main() {
    let tree = mk_branch(
        mk_branch(mk_leaf(1.5), mk_leaf(2.5)),
        mk_leaf(-0.0),
    );
    let cfg_ok = mk_cfg(true, 0.5, 10, "ok");
    // walkTree: (1.5+0.5) + (2.5+0.5) + (-0.0+0.5) = 5.5
    assert_eq!(${M}_walkTree(cfg_ok.clone(), tree.clone()), 5.5);

    // IEEE-754 edge cases: -0.0 preservation when inactive, NaN propagation, +Inf/-Inf
    let cfg_off = mk_cfg(false, f64::NAN, 3, "off");
    let leaf_neg0 = mk_leaf(-0.0);
    let r_neg0 = ${M}_walkTree(cfg_off.clone(), leaf_neg0);
    assert!(r_neg0 == 0.0 && r_neg0.is_sign_negative(), "expected -0.0, got {r_neg0}");

    let cfg_nan = mk_cfg(true, f64::NAN, 10, "ok");
    assert!(${M}_walkTree(cfg_nan.clone(), tree.clone()).is_nan());
    // In tcoSum, NaN == NaN is false so acc (-0.0) stays -0.0!
    let sum_nan = ${M}_tcoSum(cfg_nan.clone(), 5, -0.0);
    assert!(sum_nan == 0.0 && sum_nan.is_sign_negative(), "NaN guard must keep -0.0");

    let cfg_inf = mk_cfg(true, f64::INFINITY, 10, "ok");
    assert_eq!(${M}_tcoSum(cfg_inf, 3, 1.0), f64::INFINITY);
    assert_eq!(${M}_tcoSum(cfg_ok.clone(), 4, 0.0), 2.0);

    // Mutually-recursive evenRec / oddRec
    assert_eq!(${M}_evenRec(cfg_ok.clone(), 4), 12);
    assert_eq!(${M}_evenRec(cfg_off.clone(), 4), 3);
    assert_eq!(${M}_evenRec(cfg_ok.clone(), 3), 1);

    // Combined runAll exercising intra-module __vborrow + negative cases
    // walkTree=5.5, tcoSum=2.0, evenRec(4)=12 + captured(1)=11 = 23 > updated.factor(9) => +100.0
    assert_eq!(${M}_runAll(cfg_ok, tree, 4), 107.5);
    println!("OK");
}
`;
  const dir = mkdtempSync(join(tmpdir(), `purust-rec-vborrow-${threaded ? 'arc' : 'rc'}-`));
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

test('recursive and mutually-recursive __vborrow executes cleanly in Rc mode', () => {
  buildAndRun(false);
});

test('recursive and mutually-recursive __vborrow executes cleanly in Arc (--threaded) mode', () => {
  buildAndRun(true);
});
