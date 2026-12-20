// Generalized multi-type regression tests (Rc + Arc/--threaded) for
// zero-cost labeled-block lowering of tail-only unit join-point thunks
// (`Purust.CodeGen.Expr.LetTailJoin` + `hasTailSelfCall` TCO integration).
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
  Abs, Accessor, App, Branch, CtorSaturated, EffectBind, EffectPure, Fail, GetCtorField, GetProp, Let, LetRec,
  Lit, Local, Op1, Op2, OpAdd, OpBooleanAnd, OpEq, OpIntNum, OpIntOrd, OpIsTag,
  OpNumberNum, OpNumberOrd, OpStringOrd, Pair, PrimOp, PrimUndefined, Typed, Var,
} from '../../output/PureScript.Backend.Optimizer.Syntax/index.js';
import { threadedPrelude, threadedRust } from '../../src/Purust/Threading.js';

const M = 'TailJoinBlocks';
const iTy = Int.value;
const nTy = Num.value;
const sTy = Str.value;
const bTy = Bool.value;
const anyTy = Any.value;
const boxTy = new ADT('ProbeBox', [M, 'ProbeBox'], []);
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
const addI = (a, b) => typed(iTy, new PrimOp(new Op2(new OpIntNum(OpAdd.value), a, b)));
const eqI = (a, b) => typed(bTy, new PrimOp(new Op2(new OpIntOrd(OpEq.value), a, b)));
const eqS = (a, b) => typed(bTy, new PrimOp(new Op2(new OpStringOrd(OpEq.value), a, b)));
const eqN = (a, b) => typed(bTy, new PrimOp(new Op2(new OpNumberOrd(OpEq.value), a, b)));
const andB = (a, b) => typed(bTy, new PrimOp(new Op2(OpBooleanAnd.value, a, b)));
const unitVal = typed(anyTy, PrimUndefined.value);

// Build a large (>64 AST node) pure join fallback expression so `inlineJoinThunk`
// declines to duplicate it and `tryEmitTailJoinBlock` must lower it directly.
function bigGuard(v, k) {
  let acc = eqI(v, litI(k));
  for (let i = 1; i <= 18; i++) {
    acc = andB(acc, eqI(addI(v, litI(i)), addI(litI(k), litI(i))));
  }
  return acc;
}

// 1. TCO loop with pattern-guard join thunk (exact `fieldNamed`-style shape):
//    Scans 0..n looking for target index `want`; if `i == n` and `flag`, checks an
//    inner `Let` guard before falling back to `$1 unit`; `$1` checks `bigGuard`
//    and tail-calls `go (i + 1)`. Must emit `loop {` and ZERO boxed closure!
const scanLoop = typed(
  new Func([iTy, iTy, bTy], boxTy),
  new Abs([p('n', 0), p('want', 1), p('flag', 2)],
    typed(boxTy, new LetRec(3, [
      new Tuple('go', typed(
        new Func([iTy], boxTy),
        new Abs([p('i', 4)],
          typed(boxTy, new Let(new Just('$1'), 5,
            typed(new Func([anyTy], boxTy), new Abs([p('_', 6)],
              typed(boxTy, new Branch([
                new Pair(
                  eqI(loc(iTy, 'i', 4), loc(iTy, 'n', 0)),
                  typed(boxTy, new CtorSaturated(q('Empty'), 'Product', 'ProbeBox', 'Empty', [])),
                ),
                new Pair(
                  bigGuard(loc(iTy, 'i', 4), 77777),
                  typed(boxTy, new CtorSaturated(q('Found'), 'Product', 'ProbeBox', 'Found', [new Tuple('value0', loc(iTy, 'i', 4))])),
                ),
                new Pair(
                  eqI(loc(iTy, 'i', 4), loc(iTy, 'want', 1)),
                  typed(boxTy, new CtorSaturated(q('Found'), 'Product', 'ProbeBox', 'Found', [new Tuple('value0', loc(iTy, 'i', 4))])),
                ),
              ], typed(boxTy, new App(loc(new Func([iTy], boxTy), 'go', 3), [addI(loc(iTy, 'i', 4), litI(1))])))),
            )),
            typed(boxTy, new Branch([
              new Pair(
                andB(eqI(loc(iTy, 'i', 4), loc(iTy, 'n', 0)), loc(bTy, 'flag', 2)),
                typed(boxTy, new Let(new Just('probe'), 7, addI(loc(iTy, 'want', 1), litI(1)),
                  typed(boxTy, new Branch([
                    new Pair(
                      eqI(loc(iTy, 'probe', 7), litI(0)),
                      typed(boxTy, new CtorSaturated(q('Found'), 'Product', 'ProbeBox', 'Found', [new Tuple('value0', litI(-99))])),
                    ),
                  ], typed(boxTy, new App(loc(new Func([anyTy], boxTy), '$1', 5), [unitVal])))),
                )),
              ),
            ], typed(boxTy, new App(loc(new Func([anyTy], boxTy), '$1', 5), [unitVal])))),
          )),
        )),
      ),
    ], typed(boxTy, new App(loc(new Func([iTy], boxTy), 'go', 3), [litI(0)])))),
  ),
);

// 2. Nested 3-level pattern-guard join chain (`$1`, `$2`, `$3`) on Record + Number + String + Boolean,
//    including IEEE-754 edge cases (`NaN`, `-0.0`, `±Inf`) and local variable shadowing!
const nestedChain = typed(
  new Func([recTy, iTy], nTy),
  new Abs([p('rec', 10), p('tag', 11)],
    typed(nTy, new Let(new Just('$1'), 12,
      // Outer fallback ($1): reads outer `rec.score` (tests shadowing safety!)
      typed(new Func([anyTy], nTy), new Abs([p('_', 13)],
        typed(nTy, new Branch([
          new Pair(bigGuard(loc(iTy, 'tag', 11), 99), litN(99.5)),
        ], typed(nTy, new Accessor(loc(recTy, 'rec', 10), new GetProp('score'))))),
      )),
      typed(nTy, new Let(new Just('$2'), 14,
        // Middle join ($2): checks `rec.name == "neg0"` (returns -0.0) else jumps to $1
        typed(new Func([anyTy], nTy), new Abs([p('_', 15)],
          typed(nTy, new Branch([
            new Pair(
              andB(bigGuard(loc(iTy, 'tag', 11), 2), eqS(typed(sTy, new Accessor(loc(recTy, 'rec', 10), new GetProp('name'))), litS('neg0'))),
              litN(-0.0),
            ),
            new Pair(
              eqS(typed(sTy, new Accessor(loc(recTy, 'rec', 10), new GetProp('name'))), litS('inf')),
              litN(Infinity),
            ),
          ], typed(nTy, new App(loc(new Func([anyTy], nTy), '$1', 12), [unitVal])))),
        )),
        // Inner guard: shadows `tag` inside arm before jumping to $2!
        typed(nTy, new Branch([
          new Pair(
            typed(bTy, new Accessor(loc(recTy, 'rec', 10), new GetProp('active'))),
            typed(nTy, new Let(new Just('tag'), 16, litI(999),
              typed(nTy, new Branch([
                new Pair(
                  andB(eqI(loc(iTy, 'tag', 16), litI(999)), eqN(typed(nTy, new Accessor(loc(recTy, 'rec', 10), new GetProp('score'))), litN(1.5))),
                  litN(100.25),
                ),
              ], typed(nTy, new App(loc(new Func([anyTy], nTy), '$2', 14), [unitVal])))),
            )),
          ),
        ], typed(nTy, new App(loc(new Func([anyTy], nTy), '$2', 14), [unitVal])))),
      )),
    )),
  ),
);

// 3. Effect-block tail join mixing `EffectPure` and indirect `Effect` closure calls.
//    Verifies `evalEffectCode` is applied to non-direct Effect leaves inside `'__jp_r`.
const effRecTy = anyTy;
const effFnTy = new Func([iTy], effRecTy);
const effectJoin = typed(
  new Func([recTy, effFnTy, iTy], effRecTy),
  new Abs([p('rec', 0), p('effFn', 1), p('mode', 2)],
    typed(effRecTy, new EffectBind(new Just('x'), 3,
      typed(anyTy, new EffectPure(loc(iTy, 'mode', 2))),
      typed(effRecTy, new Let(new Just('$1'), 4,
        typed(new Func([anyTy], effRecTy), new Abs([p('_', 5)],
          typed(effRecTy, new Branch([
            new Pair(bigGuard(loc(iTy, 'x', 3), 2), typed(effRecTy, new App(loc(effFnTy, 'effFn', 1), [litI(200)]))),
          ], typed(effRecTy, new EffectPure(loc(recTy, 'rec', 0))))))),
        typed(effRecTy, new Branch([
          new Pair(eqI(loc(iTy, 'x', 3), litI(0)), typed(effRecTy, new EffectPure(loc(recTy, 'rec', 0)))),
          new Pair(eqI(loc(iTy, 'x', 3), litI(1)), typed(effRecTy, new App(loc(effFnTy, 'effFn', 1), [litI(100)]))),
          new Pair(eqI(loc(iTy, 'x', 3), litI(99)), typed(effRecTy, new Branch([
            new Pair(eqI(loc(iTy, 'mode', 2), litI(0)), typed(effRecTy, new EffectPure(loc(recTy, 'rec', 0)))),
          ], typed(effRecTy, new App(loc(new Func([anyTy], effRecTy), '$1', 4), [unitVal]))))),
        ], typed(effRecTy, new App(loc(new Func([anyTy], effRecTy), '$1', 4), [unitVal]))))))))));

const shapes = setFromFoldable(foldableArray)(ordString)(['active,name,score']);
const arities = mapFromFoldable(ordString)(foldableArray)([
  new Tuple(`${M}_Found`, new Func([iTy], boxTy)),
  new Tuple(`${M}_scanLoop`, new Func([iTy, iTy, bTy], boxTy)),
  new Tuple(`${M}_nestedChain`, new Func([recTy, iTy], nTy)),
  new Tuple(`${M}_effectJoin`, new Func([recTy, effFnTy, iTy], effRecTy)),
]);
const dataDecls = [
  {
    name: 'ProbeBox',
    constructors: [
      { name: 'Empty', fields: [] },
      { name: 'Found', fields: [iTy] },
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
  moduleExports: setFromFoldable(foldableArray)(ordString)(['scanLoop', 'nestedChain', 'effectJoin']),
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
        new Tuple('scanLoop', scanLoop),
        new Tuple('nestedChain', nestedChain),
        new Tuple('effectJoin', effectJoin),
      ],
    },
  ],
});

const root = fileURLToPath(new URL('../../', import.meta.url));
const runtime = join(root, 'runtime/perceus_ptr/src/lib.rs');

test('tail-join lowering emits labeled blocks, TCO loop, and zero closure allocation', () => {
  const scanFn = generated.slice(
    generated.indexOf(`pub fn ${M}_scanLoop`),
    generated.indexOf(`pub fn ${M}_nestedChain`),
  );
  assert.match(scanFn, /loop \{/, 'scanLoop must compile as a TCO loop through the tail join');
  assert.match(scanFn, /'__jp_f_/, 'scanLoop must lower $1 as a labeled fallthrough block');
  assert.doesNotMatch(scanFn, /Func1::Shared/, 'scanLoop must not heap-allocate a closure for $1');

  const chainFn = generated.slice(
    generated.indexOf(`pub fn ${M}_nestedChain`),
    generated.indexOf(`pub fn ${M}_effectJoin`),
  );
  assert.match(chainFn, /'__jp_f_/, 'nestedChain must lower nested joins as labeled blocks');
  assert.doesNotMatch(chainFn, /Func1::Shared/, 'nestedChain must not heap-allocate closures for $1/$2');

  const effFnCode = generated.slice(generated.indexOf(`pub fn ${M}_effectJoin`));
  assert.match(effFnCode, /'__jp_f_/, 'effectJoin must lower $1 as a labeled block');
  assert.match(effFnCode, /call_effect_ref/, 'effectJoin must execute indirect Effect leaves via call_effect_ref');
});

function buildAndRun(threaded) {
  const preludeRaw = codegenPrelude(shapes);
  const prelude = threaded ? threadedPrelude(preludeRaw) : preludeRaw;
  const body = threaded ? threadedRust(generated) : generated;

  const src = `${prelude}
extern crate self as purust_core;
#[path = ${JSON.stringify(runtime)}] mod perceus_ptr;

${body}

fn mk_rec(active: bool, name: &str, score: f64) -> crate::UnknownType {
    purust_core::Record_active_name_score::into_value(purust_core::Record_active_name_score {
        active: Some(crate::mk_bool(active)),
        name: Some(purust_core::Value::SharedString(purust_core::PursString::from_str_slice(name))),
        score: Some(crate::mk_number(score)),
    })
}

fn main() {
    // 1. TCO scan over 50_000 iterations (would stack-overflow or allocate 50k closures without TCO + tail join)
    match ${M}_scanLoop(50_000, 49_999, false).as_ref() {
        crate::ProbeBox::Found(v) => assert_eq!(*v, 49_999),
        _ => panic!("expected Found(49999)"),
    }
    match ${M}_scanLoop(100, -1, true).as_ref() {
        crate::ProbeBox::Found(v) => assert_eq!(*v, -99),
        _ => panic!("expected Found(-99)"),
    }
    match ${M}_scanLoop(100, 500, true).as_ref() {
        crate::ProbeBox::Empty => {}
        _ => panic!("expected Empty"),
    }
    match ${M}_scanLoop(80_000, 79_999, false).as_ref() {
        crate::ProbeBox::Found(v) => assert_eq!(*v, 77777),
        _ => panic!("expected Found(77777)"),
    }

    // 2. Nested join chain with Record, String, Boolean, shadowing, and IEEE-754 edge cases
    assert_eq!(${M}_nestedChain(mk_rec(true, "x", 1.5), 1), 100.25);
    // Shadowing test: active=true shadows tag=999 inside arm, then falls back to $2 -> $1 which MUST see original tag=99!
    assert_eq!(${M}_nestedChain(mk_rec(true, "other", 3.0), 99), 99.5);
    // -0.0 sign preservation through $2
    let neg0 = ${M}_nestedChain(mk_rec(true, "neg0", 3.0), 2);
    assert!(neg0 == 0.0 && neg0.is_sign_negative(), "expected -0.0");
    // +Inf through $2
    let pos_inf = ${M}_nestedChain(mk_rec(false, "inf", 3.0), 0);
    assert!(pos_inf.is_infinite() && pos_inf.is_sign_positive());
    // NaN propagation through $1 fallback (and active=true guard score == 1.5 is false for NaN!)
    assert!(${M}_nestedChain(mk_rec(true, "other", f64::NAN), 0).is_nan());
    // -Inf propagation through $1 fallback
    let neg_inf = ${M}_nestedChain(mk_rec(false, "other", f64::NEG_INFINITY), 0);
    assert!(neg_inf.is_infinite() && neg_inf.is_sign_negative());

    // 3. Effect-block tail join: indirect Effect closure arm MUST execute (not return Func1)
    let make_eff_fn = || purust_core::Func1::Shared(${threaded ? 'std::sync::Arc' : 'std::rc::Rc'}::new(|v: i64| -> purust_core::Value {
        purust_core::Value::Func1(purust_core::Func1::Shared(${threaded ? 'std::sync::Arc' : 'std::rc::Rc'}::new(move |_u: purust_core::Value| -> purust_core::Value {
            mk_rec(true, "from_eff", v as f64)
        })))
    }));
    let r0 = ${M}_effectJoin(mk_rec(false, "orig", 1.0), make_eff_fn(), 0).call_effect_ref();
    assert_eq!(r0.__purust_field_borrow("name").unwrap().unwrap_string_ref(), "orig");
    let r1 = ${M}_effectJoin(mk_rec(false, "orig", 1.0), make_eff_fn(), 1).call_effect_ref();
    assert_eq!(r1.__purust_field_borrow("name").unwrap().unwrap_string_ref(), "from_eff");
    assert_eq!(r1.__purust_field_borrow("score").unwrap().unwrap_number(), 100.0);
    let r2 = ${M}_effectJoin(mk_rec(false, "orig", 1.0), make_eff_fn(), 2).call_effect_ref();
    assert_eq!(r2.__purust_field_borrow("name").unwrap().unwrap_string_ref(), "from_eff");
    assert_eq!(r2.__purust_field_borrow("score").unwrap().unwrap_number(), 200.0);
    let r3 = ${M}_effectJoin(mk_rec(false, "orig", 1.0), make_eff_fn(), 3).call_effect_ref();
    assert_eq!(r3.__purust_field_borrow("name").unwrap().unwrap_string_ref(), "orig");
    println!("OK");
}
`;
  const dir = mkdtempSync(join(tmpdir(), `purust-tjb-${threaded ? 'arc' : 'rc'}-`));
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

test('tail-join labeled blocks execute cleanly in Rc mode', () => {
  buildAndRun(false);
});

test('tail-join labeled blocks execute cleanly in Arc (--threaded) mode', () => {
  buildAndRun(true);
});
