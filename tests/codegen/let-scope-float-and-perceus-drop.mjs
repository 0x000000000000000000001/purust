// Multi-type & IEEE-754 regression tests (Rc + Arc/--threaded) for Purust.CodeGen.Expr.LetScope:
// 1. floatLetRhsLambda: `let f = (let y = v1 in \a b -> ...) in f x1 x2` floats `y` out and lowers
//    `f` to a direct local `fn` with zero `Func*::Shared` heap closure allocation, while preserving
//    alpha-equivalence when `y` is free in the outer body (no variable capture).
// 2. tightenDeadClosureLet: `let helper = \... -> ... rec ... in let v = branch in update rec v`
//    scopes `helper` inside `v`'s block so `helper` drops before `update rec v`, preserving
//    Perceus refcount == 1 (in-place update, zero clone) across Rc and Arc.
// 3. sinkPureAbsIntoBranch: `let cb = \x -> ... in if cond then fast else use cb` sinks `cb` into
//    the single arm that uses it (not allocated on the `fast` branch).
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
  ADT, Boolean as Bool, Func, Int, LitBoolean, LitInt, LitNumber, LitRecord, LitString,
  Number as Num, Prop, Qualified, Record, Row, String as Str,
} from '../../output/PureScript.Backend.Optimizer.CoreFn/index.js';
import {
  Abs, Accessor, App, Branch, CtorSaturated, GetProp, Let, Lit, Local,
  Op2, OpAdd, OpEq, OpIntNum, OpIntOrd, OpNumberNum, Pair, PrimOp, Typed,
  Update, Var,
} from '../../output/PureScript.Backend.Optimizer.Syntax/index.js';
import { threadedPrelude, threadedRust } from '../../src/Purust/Threading.js';

const M = 'LetScopeOpt';
const iTy = Int.value;
const nTy = Num.value;
const sTy = Str.value;
const bTy = Bool.value;
const tagTy = new ADT('Tag', [M, 'Tag'], []);

const recTy = new Record(new Row([
  new Tuple('tag', tagTy),
  new Tuple('count', iTy),
  new Tuple('score', nTy),
  new Tuple('name', sTy),
  new Tuple('ok', bTy),
], Nothing.value));

const q = (name, mod = M) => new Qualified(mod === null ? Nothing.value : new Just(mod), name);
const typed = (t, e) => new Typed(t, e);
const p = (name, lvl) => new Tuple(new Just(name), lvl);
const loc = (t, name, lvl) => typed(t, new Local(new Just(name), lvl));
const litI = n => typed(iTy, new Lit(new LitInt(n)));
const litN = n => typed(nTy, new Lit(new LitNumber(n)));
const litB = b => typed(bTy, new Lit(new LitBoolean(b)));
const addI = (a, b) => typed(iTy, new PrimOp(new Op2(new OpIntNum(OpAdd.value), a, b)));
const addN = (a, b) => typed(nTy, new PrimOp(new Op2(new OpNumberNum(OpAdd.value), a, b)));
const eqI = (a, b) => typed(bTy, new PrimOp(new Op2(new OpIntOrd(OpEq.value), a, b)));
const mkTagA = n => typed(tagTy, new CtorSaturated(q('TagA'), 'ProductType', 'Tag', 'TagA', [new Tuple('value0', n)]));
const mkTagB = s => typed(tagTy, new CtorSaturated(q('TagB'), 'ProductType', 'Tag', 'TagB', [new Tuple('value0', s)]));

// Helper that consumes a first-class closure so the closure cannot be lowered to a local fn.
const applyInt = typed(
  new Func([new Func([iTy], iTy), iTy], iTy),
  new Abs([p('fn', 0), p('x', 1)],
    typed(iTy, new App(loc(new Func([iTy], iTy), 'fn', 0), [loc(iTy, 'x', 1)])),
  ),
);

const applyNum = typed(
  new Func([new Func([nTy], nTy), nTy], nTy),
  new Abs([p('fn', 2), p('x', 3)],
    typed(nTy, new App(loc(new Func([nTy], nTy), 'fn', 2), [loc(nTy, 'x', 3)])),
  ),
);

// 1. floatLetRhsLambda: `let step = (let base = sc + 1.5 in \a b -> ...) in step x 0.5 + step 0 sc`
const floatLambdaCase = typed(
  new Func([iTy, nTy], nTy),
  new Abs([p('x', 10), p('sc', 11)],
    typed(nTy,
      new Let(new Just('step'), 12,
        typed(new Func([iTy, nTy], nTy),
          new Let(new Just('base'), 13,
            addN(loc(nTy, 'sc', 11), litN(1.5)),
            typed(new Func([iTy, nTy], nTy),
              new Abs([p('a', 14), p('b', 15)],
                addN(loc(nTy, 'base', 13), addN(loc(nTy, 'b', 15),
                  typed(nTy, new Branch([new Pair(eqI(loc(iTy, 'a', 14), litI(0)), litN(0.0))], litN(2.0))))),
              ),
            ),
          ),
        ),
        addN(
          typed(nTy, new App(loc(new Func([iTy, nTy], nTy), 'step', 12), [loc(iTy, 'x', 10), litN(0.5)])),
          typed(nTy, new App(loc(new Func([iTy, nTy], nTy), 'step', 12), [litI(0), loc(nTy, 'sc', 11)])),
        ),
      ),
    ),
  ),
);

// 1b. Capture safety: `y` IS free in `body` (same name as outer `y`), so floating MUST NOT happen.
const floatCaptureSafe = typed(
  new Func([iTy], iTy),
  new Abs([p('y', 20)],
    typed(iTy,
      new Let(new Just('f'), 21,
        typed(new Func([iTy], iTy),
          new Let(new Just('y'), 20,
            addI(loc(iTy, 'y', 20), litI(100)),
            typed(new Func([iTy], iTy),
              new Abs([p('z', 22)], addI(loc(iTy, 'y', 20), loc(iTy, 'z', 22))),
            ),
          ),
        ),
        addI(
          typed(iTy, new App(loc(new Func([iTy], iTy), 'f', 21), [litI(5)])),
          loc(iTy, 'y', 20),
        ),
      ),
    ),
  ),
);

// 2. tightenDeadClosureLet + sinkPureAbsIntoBranch
const tightenAndSinkCase = typed(
  new Func([recTy, bTy, iTy], recTy),
  new Abs([p('rec', 30), p('useLookup', 31), p('delta', 32)],
    typed(recTy,
      new Let(new Just('lookup'), 33,
        typed(new Func([iTy], iTy),
          new Abs([p('k', 34)],
            addI(typed(iTy, new Accessor(loc(recTy, 'rec', 30), new GetProp('count'))), loc(iTy, 'k', 34)),
          ),
        ),
        typed(recTy,
          new Let(new Just('nextVal'), 35,
            typed(iTy,
              new Branch([
                new Pair(loc(bTy, 'useLookup', 31),
                  typed(iTy, new App(new Var(q('applyInt')), [loc(new Func([iTy], iTy), 'lookup', 33), loc(iTy, 'delta', 32)])),
                ),
              ],
              addI(typed(iTy, new Accessor(loc(recTy, 'rec', 30), new GetProp('count'))), litI(1))),
            ),
            typed(recTy, new Update(loc(recTy, 'rec', 30), [new Prop('count', loc(iTy, 'nextVal', 35))])),
          ),
        ),
      ),
    ),
  ),
);

// 2b. Multi-arm tightenDeadClosureLet (closure used in 2 arms, dead in tail)
const tightenMultiArmCase = typed(
  new Func([recTy, iTy, nTy], recTy),
  new Abs([p('rec', 40), p('mode', 41), p('delta', 42)],
    typed(recTy,
      new Let(new Just('bump'), 43,
        typed(new Func([nTy], nTy),
          new Abs([p('d', 44)],
            addN(typed(nTy, new Accessor(loc(recTy, 'rec', 40), new GetProp('score'))), loc(nTy, 'd', 44)),
          ),
        ),
        typed(recTy,
          new Let(new Just('nextScore'), 45,
            typed(nTy,
              new Branch([
                new Pair(eqI(loc(iTy, 'mode', 41), litI(1)),
                  typed(nTy, new App(new Var(q('applyNum')), [loc(new Func([nTy], nTy), 'bump', 43), loc(nTy, 'delta', 42)])),
                ),
                new Pair(eqI(loc(iTy, 'mode', 41), litI(2)),
                  typed(nTy, new App(new Var(q('applyNum')), [loc(new Func([nTy], nTy), 'bump', 43), addN(loc(nTy, 'delta', 42), litN(1.0))])),
                ),
              ],
              typed(nTy, new Accessor(loc(recTy, 'rec', 40), new GetProp('score')))),
            ),
            typed(recTy, new Update(loc(recTy, 'rec', 40), [new Prop('score', loc(nTy, 'nextScore', 45))])),
          ),
        ),
      ),
    ),
  ),
);

const mkRec = typed(
  new Func([iTy, nTy, sTy, bTy], recTy),
  new Abs([p('c', 50), p('sc', 51), p('nm', 52), p('ok', 53)],
    typed(recTy, new Lit(new LitRecord([
      new Prop('tag', typed(tagTy, new Branch([new Pair(loc(bTy, 'ok', 53), mkTagB(loc(sTy, 'nm', 52)))], mkTagA(loc(iTy, 'c', 50))))),
      new Prop('count', loc(iTy, 'c', 50)),
      new Prop('score', loc(nTy, 'sc', 51)),
      new Prop('name', loc(sTy, 'nm', 52)),
      new Prop('ok', loc(bTy, 'ok', 53)),
    ]))),
  ),
);

const dataDecls = [{
  name: 'Tag',
  vars: [],
  typeVars: [],
  constructors: [
    { name: 'TagA', fields: [iTy] },
    { name: 'TagB', fields: [sTy] },
  ],
}];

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
  new Tuple(`${M}_TagB`, new Func([sTy], tagTy)),
  new Tuple(`${M}_applyInt`, new Func([new Func([iTy], iTy), iTy], iTy)),
  new Tuple(`${M}_applyNum`, new Func([new Func([nTy], nTy), nTy], nTy)),
  new Tuple(`${M}_floatLambdaCase`, new Func([iTy, nTy], nTy)),
  new Tuple(`${M}_floatCaptureSafe`, new Func([iTy], iTy)),
  new Tuple(`${M}_tightenAndSinkCase`, new Func([recTy, bTy, iTy], recTy)),
  new Tuple(`${M}_tightenMultiArmCase`, new Func([recTy, iTy, nTy], recTy)),
  new Tuple(`${M}_mkRec`, new Func([iTy, nTy, sTy, bTy], recTy)),
]);

const shapes = setFromFoldable(foldableArray)(ordString)([
  'count,name,ok,score,tag',
]);

const rustCode = codegenModuleWithOptions({
  threaded: false,
  moduleValues: emptySet,
  moduleExports: setFromFoldable(foldableArray)(ordString)([
    'TagA', 'TagB', 'applyInt', 'applyNum', 'floatLambdaCase', 'floatCaptureSafe',
    'tightenAndSinkCase', 'tightenMultiArmCase', 'mkRec',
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
    { recursive: false, bindings: [new Tuple('applyInt', applyInt)] },
    { recursive: false, bindings: [new Tuple('applyNum', applyNum)] },
    { recursive: false, bindings: [new Tuple('floatLambdaCase', floatLambdaCase)] },
    { recursive: false, bindings: [new Tuple('floatCaptureSafe', floatCaptureSafe)] },
    { recursive: false, bindings: [new Tuple('tightenAndSinkCase', tightenAndSinkCase)] },
    { recursive: false, bindings: [new Tuple('tightenMultiArmCase', tightenMultiArmCase)] },
    { recursive: false, bindings: [new Tuple('mkRec', mkRec)] },
  ],
});

function extractFn(code, fnName) {
  const m = code.match(new RegExp(`pub fn ${fnName}\\b[\\s\\S]*?(?=\\npub fn |\\npub const |\\n#\\[|$)`));
  assert.ok(m, `expected ${fnName} in generated Rust`);
  return m[0];
}

test('structural assertions: floatLetRhsLambda, tightenDeadClosureLet, sinkPureAbsIntoBranch', () => {
  const floatFn = extractFn(rustCode, `${M}_floatLambdaCase`);
  assert.doesNotMatch(floatFn, /Func2::Shared/, `expected no Func2::Shared heap closure:\n${floatFn}`);

  const sinkFn = extractFn(rustCode, `${M}_tightenAndSinkCase`);
  const ifPos = sinkFn.indexOf('if purs_local_31');
  const closurePos = sinkFn.indexOf('Func1::Shared');
  assert.ok(ifPos >= 0 && closurePos > ifPos, `expected closure sunk inside if branch:\n${sinkFn}`);

  const multiFn = extractFn(rustCode, `${M}_tightenMultiArmCase`);
  assert.match(multiFn, /let mut purs_local_45\s*=\s*\{[\s\S]*?let mut purs_local_43\s*=/, `expected bump (purs_local_43) scoped inside nextScore (purs_local_45) block:\n${multiFn}`);
});

function runMode(threaded) {
  const dir = mkdtempSync(join(tmpdir(), `purust-letscope-${threaded ? 'arc' : 'rc'}-`));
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
    // 1. floatLambdaCase with finite, -0.0, NaN, +Inf
    let r1 = ${M}_floatLambdaCase(1, 2.5);
    assert_eq!(r1, (2.5 + 1.5 + 0.5 + 2.0) + (2.5 + 1.5 + 2.5 + 0.0));
    let r_neg0 = ${M}_floatLambdaCase(0, -0.0);
    assert_eq!(r_neg0, (1.5 + 0.5 + 0.0) + (1.5 + 0.0 + 0.0));
    assert!(${M}_floatLambdaCase(1, f64::NAN).is_nan());
    let r_inf = ${M}_floatLambdaCase(0, f64::INFINITY);
    assert!(r_inf.is_infinite() && r_inf.is_sign_positive());

    // 1b. floatCaptureSafe: outer y=7, inner y=107, f(5)=112, + outer y=7 => 119 (NOT 219!)
    assert_eq!(${M}_floatCaptureSafe(7), 119);

    // 2. tightenAndSinkCase: verify both branches + -0.0 preservation
    let base1 = ${M}_mkRec(10, -0.0, s("alpha"), true);
    let out1 = ${M}_tightenAndSinkCase(base1, false, 5);
    assert_eq!(out1.get_count().unwrap_int(), 11);
    assert_eq!(out1.get_score().unwrap_number().to_bits(), (-0.0_f64).to_bits());
    assert_eq!(out1.get_name().unwrap_string().as_str(), "alpha");
    assert_eq!(out1.get_ok().unwrap_bool(), true);

    let base2 = ${M}_mkRec(10, 3.25, s("beta"), false);
    let out2 = ${M}_tightenAndSinkCase(base2, true, 7);
    assert_eq!(out2.get_count().unwrap_int(), 17);
    assert_eq!(out2.get_score().unwrap_number(), 3.25);

    // 2b. tightenMultiArmCase: all 3 arms + NaN
    let o3 = ${M}_tightenMultiArmCase(${M}_mkRec(1, 1.5, s("m1"), true), 1, 2.5);
    assert_eq!(o3.get_score().unwrap_number(), 4.0);
    let o4 = ${M}_tightenMultiArmCase(${M}_mkRec(2, 1.5, s("m2"), false), 2, 2.5);
    assert_eq!(o4.get_score().unwrap_number(), 5.0);
    let o5 = ${M}_tightenMultiArmCase(${M}_mkRec(3, f64::NAN, s("m3"), true), 99, 2.5);
    assert!(o5.get_score().unwrap_number().is_nan());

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
    assert.equal(r2.status, 0, `rustc failed (${threaded ? 'Arc' : 'Rc'}):\n${r2.stderr}`);
    const run = spawnSync(binPath, [], { encoding: 'utf8' });
    assert.equal(run.status, 0, run.stderr);
    assert.equal(run.stdout.trim(), 'OK');
  } finally {
    rmSync(dir, { recursive: true, force: true });
  }
}

test('LetScope passes execute cleanly in Rc mode', () => runMode(false));
test('LetScope passes execute cleanly in Arc (--threaded) mode', () => runMode(true));
