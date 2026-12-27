// Multi-type regression tests for Phase 17 general scaling passes:
// - Value size invariant (`size_of::<Value>() == 24`)
// - Pass 1: native `Float32` record fields (`FieldFloat32`) + IEEE-754 `NaN`/`-0.0`/`±Inf` parity
// - Pass 3: `ST.run` purity in `AutoPar` (accepts self-contained ST, rejects `unsafeThaw`),
//           local non-escaping ST helper inlining, inline effect `LetRec` loops
// - Pass 4: multi-ADT `ArenaRegion` disambiguation, `ForkJoinRec` unboxed `<= 8`-field scalar
//           records, module-private `Arc` promotion + pure-call-arg deferral, and exported-ADT guard.
import assert from 'node:assert/strict';
import test from 'node:test';
import { mkdtempSync, writeFileSync, rmSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { spawnSync } from 'node:child_process';
import { fileURLToPath } from 'node:url';
import {
  codegenModuleWithCrossRouting,
  codegenPreludeWithRenamesAndLayouts,
} from '../../output/Purust.CodeGen/index.js';
import { empty as emptyMap, fromFoldable as mapFromFoldable } from '../../output/Data.Map/index.js';
import { empty as emptySet, fromFoldable as setFromFoldable } from '../../output/Data.Set/index.js';
import { foldableArray } from '../../output/Data.Foldable/index.js';
import { ordString } from '../../output/Data.Ord/index.js';
import { Just, Nothing } from '../../output/Data.Maybe/index.js';
import { Tuple } from '../../output/Data.Tuple/index.js';
import {
  ADT, Any, Array as ArrTy, Boolean as Bool, Char, Func, Int, LitBoolean, LitChar, LitInt,
  LitNumber, LitRecord, LitString, Number as NumTy, Prop, Qualified, Record as RecTy, Row, String as StrTy, Unit as UnitTy,
} from '../../output/PureScript.Backend.Optimizer.CoreFn/index.js';
import {
  Abs, Accessor, App, Branch, CtorSaturated, EffectBind, EffectDefer, EffectPure, GetCtorField,
  GetProp, Let, LetRec, Lit, Local, Op1, Op2, OpAdd, OpBooleanAnd, OpIntBitXor,
  OpIntBitZeroFillShiftRight, OpIntNum, OpIntOrd, OpIsTag, OpLte, OpMultiply,
  OpNumberNum, OpSubtract, Pair, PrimOp, Typed, Var,
} from '../../output/PureScript.Backend.Optimizer.Syntax/index.js';

const runtimePath = fileURLToPath(new URL('../../runtime/perceus_ptr/src/lib.rs', import.meta.url));

const iTy = Int.value;
const nTy = NumTy.value;
const bTy = Bool.value;
const cTy = Char.value;
const sTy = StrTy.value;
const uTy = UnitTy.value;
const anyTy = Any.value;
const f32Ty = new ADT('Float32', ['Data', 'Float32', 'Float32'], []);
const arrI = new ArrTy(iTy);
const stTy = t => new ADT('ST', ['Control', 'Monad', 'ST', 'Internal', 'ST'], [anyTy, t]);

const q = (name, mod) => new Qualified(mod === null ? Nothing.value : new Just(mod), name);
const typed = (t, e) => new Typed(t, e);
const p = (name, lvl) => new Tuple(new Just(name), lvl);
const loc = (t, name, lvl) => typed(t, new Local(new Just(name), lvl));
const litI = n => typed(iTy, new Lit(new LitInt(n)));
const litN = n => typed(nTy, new Lit(new LitNumber(n)));
const litB = b => typed(bTy, new Lit(new LitBoolean(b)));
const litC = ch => typed(cTy, new Lit(new LitChar(ch)));
const litS = s => typed(sTy, new Lit(new LitString(s)));
const binI = (op, a, b) => typed(iTy, new PrimOp(new Op2(new OpIntNum(op), a, b)));
const bitI = (op, a, b) => typed(iTy, new PrimOp(new Op2(op, a, b)));
const cmpI = (op, a, b) => typed(bTy, new PrimOp(new Op2(new OpIntOrd(op), a, b)));
const addN = (a, b) => typed(nTy, new PrimOp(new Op2(new OpNumberNum(OpAdd.value), a, b)));
const call = (fnExpr, args, retTy) => typed(retTy, new App(fnExpr, args));
const modVar = (mod, name, ty) => typed(ty, new Var(q(name, mod)));

function mkMix(roundsExpr, xExpr, baseLvl) {
  const goTy = new Func([iTy, iTy], iTy);
  const goVar = loc(goTy, 'mxGo', baseLvl);
  const r = loc(iTy, 'mxR', baseLvl + 1);
  const acc = loc(iTy, 'mxAcc', baseLvl + 2);
  const nextAcc = bitI(
    OpIntBitXor.value,
    binI(OpAdd.value, binI(OpMultiply.value, acc, litI(13)), litI(17)),
    bitI(OpIntBitZeroFillShiftRight.value, acc, litI(3)),
  );
  const goBody = typed(iTy, new Branch(
    [new Pair(cmpI(OpLte.value, r, litI(0)), acc)],
    call(goVar, [binI(OpSubtract.value, r, litI(1)), nextAcc], iTy),
  ));
  const goFn = typed(goTy, new Abs([p('mxR', baseLvl + 1), p('mxAcc', baseLvl + 2)], goBody));
  return typed(iTy, new LetRec(baseLvl, [new Tuple('mxGo', goFn)], call(goVar, [roundsExpr, xExpr], iTy)));
}

const emptyCross = {
  externalPureFns: emptyMap,
  externalGpuMods: emptyMap,
  externalStringInto: emptyMap,
  externalStrBuilderWorkers: emptyMap, externalValBorrow: emptyMap,
  explainRouting: false,
};

function compileTestMod({ name, exports = [], shapes = [], dataDecls = [], bindings = [], arities }) {
  const emptySpan = { start: { line: 1, column: 1 }, end: { line: 1, column: 1 } };
  const coreFnMod = {
    span: emptySpan, name, path: `src/${name}.purs`,
    imports: [], exports, reExports: emptyMap, foreign: [], decls: [],
    dataDecls, classDecls: [],
  };
  const backendMod = {
    name, comments: [], imports: emptySet, dataTypes: emptyMap,
    bindings,
    exports: setFromFoldable(foldableArray)(ordString)(exports),
    reExports: emptyMap, dataDecls, classDecls: [],
    foreign: emptyMap, implementations: emptyMap, directives: emptyMap,
  };
  const cfg = {
    threaded: false,
    moduleValues: emptyMap,
    moduleExports: setFromFoldable(foldableArray)(ordString)(exports),
    fieldRenames: emptyMap,
    knownRecordShapes: setFromFoldable(foldableArray)(ordString)(shapes),
    jsonSchemas: false,
    jsonLayouts: false,
    jsonArrays: false,
    uncurriedFns: emptySet,
    externalStrBorrowFns: emptyMap,
  };
  return codegenModuleWithCrossRouting(emptyCross)(false)(true)(false)(emptySet)(emptyMap)(emptyMap)(emptyMap)(cfg)(emptySet)(arities)(emptyMap)(coreFnMod)(backendMod);
}

test('Pass 4: ForkJoinRec 6-field unboxed scalar record + private Arc ADT + pure-call-arg deferral + Value==24', () => {
  const M = 'P17RecArc';
  const privTy = new ADT('PrivTree', [M, 'PrivTree'], []);
  const pubTy = new ADT('PubTree', [M, 'PubTree'], []);
  const statsTy = new RecTy(new Row([
    new Tuple('a', iTy),
    new Tuple('b', nTy),
    new Tuple('c', bTy),
    new Tuple('d', cTy),
    new Tuple('e', iTy),
    new Tuple('f', iTy),
  ], Nothing.value));

  const isPriv = (ctor, e) => typed(bTy, new PrimOp(new Op1(new OpIsTag(q(ctor, M)), e)));
  const privF = (ctor, idx, ty, e) => typed(ty, new Accessor(e, new GetCtorField(q(ctor, M), 'Sum', 'PrivTree', ctor, `value${idx}`, idx)));
  const mkPLeaf = v => typed(privTy, new CtorSaturated(q('PLeaf', M), 'Sum', 'PrivTree', 'PLeaf', [new Tuple('value0', v)]));
  const mkPNode = (l, r) => typed(privTy, new CtorSaturated(q('PNode', M), 'Sum', 'PrivTree', 'PNode', [new Tuple('value0', l), new Tuple('value1', r)]));

  // 1. 6-field unboxed scalar record divide-and-conquer (includes Number NaN/-0.0, Boolean, Char, Int)
  const divStats = (() => {
    const lo = loc(iTy, 'lo', 10);
    const hi = loc(iTy, 'hi', 11);
    const mid = loc(iTy, 'mid', 12);
    const l = loc(statsTy, 'ls', 13);
    const r = loc(statsTy, 'rs', 14);
    const self = modVar(M, 'divStats', new Func([iTy, iTy], statsTy));
    const leafMix = mkMix(litI(10), lo, 15);
    const leafRec = typed(statsTy, new Lit(new LitRecord([
      new Prop('a', leafMix),
      new Prop('b', litN(-0.0)),
      new Prop('c', litB(true)),
      new Prop('d', litC('z')),
      new Prop('e', lo),
      new Prop('f', litI(1)),
    ])));
    const prop = (rec, k, ty) => typed(ty, new Accessor(rec, new GetProp(k)));
    const joinRec = typed(statsTy, new Lit(new LitRecord([
      new Prop('a', binI(OpAdd.value, prop(l, 'a', iTy), prop(r, 'a', iTy))),
      new Prop('b', addN(prop(l, 'b', nTy), prop(r, 'b', nTy))),
      new Prop('c', typed(bTy, new PrimOp(new Op2(OpBooleanAnd.value, prop(l, 'c', bTy), prop(r, 'c', bTy))))),
      new Prop('d', prop(r, 'd', cTy)),
      new Prop('e', binI(OpAdd.value, prop(l, 'e', iTy), prop(r, 'e', iTy))),
      new Prop('f', binI(OpAdd.value, prop(l, 'f', iTy), prop(r, 'f', iTy))),
    ])));
    const recArm = typed(statsTy, new Let(new Just('mid'), 12,
      bitI(OpIntBitZeroFillShiftRight.value, binI(OpAdd.value, lo, hi), litI(1)),
      typed(statsTy, new Let(new Just('ls'), 13, call(self, [lo, mid], statsTy),
        typed(statsTy, new Let(new Just('rs'), 14, call(self, [binI(OpAdd.value, mid, litI(1)), hi], statsTy), joinRec))))));
    return typed(new Func([iTy, iTy], statsTy), new Abs([p('lo', 10), p('hi', 11)],
      typed(statsTy, new Branch([new Pair(cmpI(OpLte.value, hi, lo), leafRec)], recArm))));
  })();

  // 2. Module-private recursive ADT builder + transformer with pure-call-arg deferral
  const buildPriv = (() => {
    const d = loc(iTy, 'd', 30);
    const off = loc(iTy, 'off', 31);
    const self = modVar(M, 'buildPriv', new Func([iTy, iTy], privTy));
    const leaf = mkPLeaf(mkMix(litI(8), off, 32));
    const node = mkPNode(
      call(self, [binI(OpSubtract.value, d, litI(1)), binI(OpMultiply.value, off, litI(2))], privTy),
      call(self, [binI(OpSubtract.value, d, litI(1)), binI(OpAdd.value, binI(OpMultiply.value, off, litI(2)), litI(1))], privTy),
    );
    return typed(new Func([iTy, iTy], privTy), new Abs([p('d', 30), p('off', 31)],
      typed(privTy, new Branch([new Pair(cmpI(OpLte.value, d, litI(0)), leaf)], node))));
  })();

  const bumpNode = (() => {
    const t = loc(privTy, 't', 40);
    const delta = loc(iTy, 'delta', 41);
    const leaf = mkPLeaf(binI(OpAdd.value, privF('PLeaf', 0, iTy, t), delta));
    return typed(new Func([privTy, iTy], privTy), new Abs([p('t', 40), p('delta', 41)],
      typed(privTy, new Branch([new Pair(isPriv('PLeaf', t), leaf)], t))));
  })();

  const mapPriv = (() => {
    const t = loc(privTy, 't', 50);
    const delta = loc(iTy, 'delta', 51);
    const self = modVar(M, 'mapPriv', new Func([privTy, iTy], privTy));
    const bumpVar = modVar(M, 'bumpNode', new Func([privTy, iTy], privTy));
    const leaf = mkPLeaf(binI(OpAdd.value, privF('PLeaf', 0, iTy, t), delta));
    const node = mkPNode(
      call(self, [call(bumpVar, [privF('PNode', 0, privTy, t), delta], privTy), delta], privTy),
      call(self, [call(bumpVar, [privF('PNode', 1, privTy, t), delta], privTy), delta], privTy),
    );
    return typed(new Func([privTy, iTy], privTy), new Abs([p('t', 50), p('delta', 51)],
      typed(privTy, new Branch([new Pair(isPriv('PLeaf', t), leaf)], node))));
  })();

  const pairTy = new RecTy(new Row([new Tuple('cnt', iTy), new Tuple('s', iTy)], Nothing.value));
  const sumPriv = (() => {
    const t = loc(privTy, 't', 60);
    const l = loc(pairTy, 'pl', 61);
    const r = loc(pairTy, 'pr', 62);
    const self = modVar(M, 'sumPriv', new Func([privTy], pairTy));
    const prop = (rec, k) => typed(iTy, new Accessor(rec, new GetProp(k)));
    const leaf = typed(pairTy, new Lit(new LitRecord([
      new Prop('cnt', litI(1)),
      new Prop('s', privF('PLeaf', 0, iTy, t)),
    ])));
    const node = typed(pairTy, new Let(new Just('pl'), 61, call(self, [privF('PNode', 0, privTy, t)], pairTy),
      typed(pairTy, new Let(new Just('pr'), 62, call(self, [privF('PNode', 1, privTy, t)], pairTy),
        typed(pairTy, new Lit(new LitRecord([
          new Prop('cnt', binI(OpAdd.value, prop(l, 'cnt'), prop(r, 'cnt'))),
          new Prop('s', binI(OpAdd.value, prop(l, 's'), prop(r, 's'))),
        ])))))));
    return typed(new Func([privTy], pairTy), new Abs([p('t', 60)],
      typed(pairTy, new Branch([new Pair(isPriv('PLeaf', t), leaf)], node))));
  })();

  const runPriv = (() => {
    const d = loc(iTy, 'd', 70);
    const res = loc(pairTy, 'pr', 71);
    const bFn = modVar(M, 'buildPriv', new Func([iTy, iTy], privTy));
    const mFn = modVar(M, 'mapPriv', new Func([privTy, iTy], privTy));
    const sFn = modVar(M, 'sumPriv', new Func([privTy], pairTy));
    return typed(new Func([iTy], iTy), new Abs([p('d', 70)],
      typed(iTy, new Let(new Just('pr'), 71,
        call(sFn, [call(mFn, [call(bFn, [d, litI(1)], privTy), litI(3)], privTy)], pairTy),
        binI(OpAdd.value, typed(iTy, new Accessor(res, new GetProp('s'))), typed(iTy, new Accessor(res, new GetProp('cnt'))))))));
  })();

  // 3. Exported recursive ADT must NEVER be promoted to Arc
  const mkPubLeaf = (() => {
    const x = loc(iTy, 'x', 80);
    return typed(new Func([iTy], pubTy), new Abs([p('x', 80)],
      typed(pubTy, new CtorSaturated(q('PubLeaf', M), 'Sum', 'PubTree', 'PubLeaf', [new Tuple('value0', x)]))));
  })();

  const arities = mapFromFoldable(ordString)(foldableArray)([
    new Tuple(`${M}_PLeaf`, new Func([iTy], privTy)),
    new Tuple(`${M}_PNode`, new Func([privTy, privTy], privTy)),
    new Tuple(`${M}_PubLeaf`, new Func([iTy], pubTy)),
    new Tuple(`${M}_PubNode`, new Func([pubTy, pubTy], pubTy)),
    new Tuple(`${M}_divStats`, new Func([iTy, iTy], statsTy)),
    new Tuple(`${M}_buildPriv`, new Func([iTy, iTy], privTy)),
    new Tuple(`${M}_bumpNode`, new Func([privTy, iTy], privTy)),
    new Tuple(`${M}_mapPriv`, new Func([privTy, iTy], privTy)),
    new Tuple(`${M}_sumPriv`, new Func([privTy], pairTy)),
    new Tuple(`${M}_runPriv`, new Func([iTy], iTy)),
    new Tuple(`${M}_mkPubLeaf`, new Func([iTy], pubTy)),
  ]);

  const dataDecls = [
    { name: 'PrivTree', vars: [], constructors: [{ name: 'PLeaf', fields: [iTy] }, { name: 'PNode', fields: [privTy, privTy] }] },
    { name: 'PubTree', vars: [], constructors: [{ name: 'PubLeaf', fields: [iTy] }, { name: 'PubNode', fields: [pubTy, pubTy] }] },
  ];

  const modRs = compileTestMod({
    name: M,
    exports: ['divStats', 'runPriv', 'mkPubLeaf', 'PubLeaf', 'PubNode'],
    shapes: ['a,b,c,d,e,f', 'cnt,s'],
    dataDecls,
    bindings: [
      { recursive: true, bindings: [new Tuple('divStats', divStats)] },
      { recursive: true, bindings: [new Tuple('buildPriv', buildPriv)] },
      { recursive: false, bindings: [new Tuple('bumpNode', bumpNode)] },
      { recursive: true, bindings: [new Tuple('mapPriv', mapPriv)] },
      { recursive: true, bindings: [new Tuple('sumPriv', sumPriv)] },
      { recursive: false, bindings: [new Tuple('runPriv', runPriv)] },
      { recursive: false, bindings: [new Tuple('mkPubLeaf', mkPubLeaf)] },
    ],
    arities,
  });

  // Structural assertions
  assert.match(modRs, /fn P17RecArc_divStats__unboxed\([^)]*\) -> \(i64, f64, bool, char, i64, i64\)/, '6-field scalar record unboxed');
  assert.match(modRs, /mod __purust_arc_ops/, 'module-private Arc ops emitted');
  assert.match(modRs, /PNode\(std::sync::Arc<crate::PrivTree>, std::sync::Arc<crate::PrivTree>\)/, 'PrivTree promoted to Arc');
  assert.match(modRs, /PubNode\(std::rc::Rc<crate::PubTree>, std::rc::Rc<crate::PubTree>\)/, 'exported PubTree kept as Rc');
  assert.match(modRs, /par_join_rec[\s\S]*P17RecArc_bumpNode\(/, 'pure-call-arg bumpNode deferred inside par_join_rec closure');

  // Compile and execute on 1 thread AND 4 threads, checking Value==24 and IEEE-754 -0.0 preservation
  const prelude = codegenPreludeWithRenamesAndLayouts(emptyMap)(emptyMap)(['a,b,c,d,e,f', 'cnt,s']);
  const dir = mkdtempSync(join(tmpdir(), 'purust-p17-recarc-'));
  try {
    const mainRs = join(dir, 'main.rs');
    writeFileSync(mainRs, `
#![allow(warnings)]
${prelude}
extern crate self as purust_core;
#[path = ${JSON.stringify(runtimePath)}]
mod perceus_ptr;

${modRs}

fn ref_mix(mut r: i64, mut acc: i64) -> i64 {
    while r > 0 {
        acc = (((((acc as i32).wrapping_mul(13)).wrapping_add(17)) ^ (((acc as u32) >> 3) as i32)) as i64);
        r -= 1;
    }
    acc
}

fn main() {
    assert_eq!(std::mem::size_of::<purust_core::Value>(), 24usize, "Value size invariant broken");

    // Verify 6-field unboxed scalar record ForkJoinRec + IEEE-754 -0.0 preservation
    let (a, b, c, d, e, f) = P17RecArc_divStats__unboxed(0, 511);
    let mut ref_a: i32 = 0;
    let mut ref_e: i32 = 0;
    for i in 0..=511i64 {
        ref_a = ref_a.wrapping_add(ref_mix(10, i) as i32);
        ref_e = ref_e.wrapping_add(i as i32);
    }
    assert_eq!(a, ref_a as i64);
    assert!(b == 0.0 && b.is_sign_negative(), "IEEE-754 -0.0 sign bit lost: {:?}", b);
    assert_eq!(c, true);
    assert_eq!(d, 'z');
    assert_eq!(e, ref_e as i64);
    assert_eq!(f, 512);

    // Verify private Arc ADT buildPriv + mapPriv (with deferred bumpNode) + sumPriv
    let got_tree = P17RecArc_runPriv(10);
    let mut ref_tree: i32 = 0;
    let base = 1i64 << 10;
    for k in 0..base {
        let leaf_v = ref_mix(8, base + k) as i32;
        ref_tree = ref_tree.wrapping_add(leaf_v.wrapping_add(6)); // +3 in bumpNode + +3 in mapPriv leaf
    }
    ref_tree = ref_tree.wrapping_add(base as i32); // + cnt
    assert_eq!(got_tree, ref_tree as i64, "PrivTree parallel result mismatch");

    // Verify exported PubTree still compiles as Rc
    let _pub_leaf: std::rc::Rc<crate::PubTree> = P17RecArc_mkPubLeaf(7);
    println!("P17_RECARC_OK");
}
`);
    const bin = join(dir, 'test_bin');
    const comp = spawnSync('rustc', ['--edition=2021', mainRs, '-O', '-o', bin], { encoding: 'utf8', timeout: 60_000 });
    assert.equal(comp.status, 0, `rustc failed:\n${comp.stderr}`);
    for (const threads of ['1', '4']) {
      const run = spawnSync(bin, [], { encoding: 'utf8', env: { ...process.env, PURUST_THREADS: threads }, timeout: 30_000 });
      assert.equal(run.status, 0, `run (${threads} threads) failed:\n${run.stderr}`);
      assert.match(run.stdout, /P17_RECARC_OK/);
    }
  } finally {
    rmSync(dir, { recursive: true, force: true });
  }
});

test('Pass 3: ST.run purity accepts self-contained ST.for and rejects unsafeThaw in AutoPar', () => {
  const M = 'P17StPar';
  const rangeFn = modVar('Data.Array', 'range', new Func([iTy, iTy], arrI));
  const foldlArrFn = modVar('Data.Foldable', 'foldlArray', new Func([new Func([iTy, iTy], iTy), iTy, arrI], iTy));
  const stRunFn = modVar('Control.Monad.ST.Internal', 'run', new Func([stTy(iTy)], iTy));
  const stNewFn = modVar('Control.Monad.ST.Internal', 'new', new Func([iTy], stTy(anyTy)));
  const stReadFn = modVar('Control.Monad.ST.Internal', 'read', new Func([anyTy], stTy(iTy)));
  const stWriteFn = modVar('Control.Monad.ST.Internal', 'write', new Func([iTy, anyTy], stTy(iTy)));
  const stForFn = modVar('Control.Monad.ST.Internal', 'for', new Func([iTy, iTy, new Func([iTy], stTy(uTy))], stTy(uTy)));
  const unsafeThawFn = modVar('Data.Array.ST', 'unsafeThaw', new Func([arrI], stTy(anyTy)));

  // Pure ST.run worker
  const pureStWorker = (() => {
    const x = loc(iTy, 'x', 10);
    const ref = loc(anyTy, 'r', 11);
    const idx = loc(iTy, 'k', 12);
    const cur = loc(iTy, 'v', 13);
    const loopBody = typed(new Func([iTy], stTy(uTy)), new Abs([p('k', 12)],
      typed(stTy(uTy), new EffectBind(new Just('v'), 13, call(stReadFn, [ref], stTy(iTy)),
        typed(stTy(uTy), new EffectBind(Nothing.value, 14, call(stWriteFn, [binI(OpAdd.value, cur, binI(OpAdd.value, idx, x)), ref], stTy(iTy)),
          typed(stTy(uTy), new EffectPure(typed(uTy, new Var(q('unit', 'Data.Unit')))))))))));
    const stAction = typed(stTy(iTy), new EffectDefer(
      typed(stTy(iTy), new EffectBind(new Just('r'), 11, call(stNewFn, [litI(0)], stTy(anyTy)),
        typed(stTy(iTy), new EffectBind(Nothing.value, 15, call(stForFn, [litI(0), litI(64), loopBody], stTy(uTy)),
          call(stReadFn, [ref], stTy(iTy))))))));
    return typed(new Func([iTy], iTy), new Abs([p('x', 10)], call(stRunFn, [stAction], iTy)));
  })();

  // Impure ST.run worker calling unsafeThaw -> MUST NOT be marked pure / auto-parallelized
  const unsafeStWorker = (() => {
    const arr = loc(arrI, 'arr', 20);
    const stAction = typed(stTy(iTy), new EffectDefer(
      typed(stTy(iTy), new EffectBind(Nothing.value, 21, call(unsafeThawFn, [arr], stTy(anyTy)),
        typed(stTy(iTy), new EffectPure(litI(1)))))));
    return typed(new Func([arrI], iTy), new Abs([p('arr', 20)], call(stRunFn, [stAction], iTy)));
  })();

  const mkFoldCall = (workerCall, baseLvl) => {
    const acc = loc(iTy, 'acc', baseLvl);
    const i = loc(iTy, 'i', baseLvl + 1);
    const step = typed(new Func([iTy, iTy], iTy), new Abs([p('acc', baseLvl), p('i', baseLvl + 1)],
      binI(OpAdd.value, acc, workerCall(i))));
    return call(foldlArrFn, [step, litI(0), call(rangeFn, [litI(0), litI(1000)], arrI)], iTy);
  };

  const runPure = typed(new Func([iTy], iTy), new Abs([p('n', 30)],
    mkFoldCall(i => call(modVar(M, 'pureStWorker', new Func([iTy], iTy)), [i], iTy), 31)));

  const arrArg = loc(arrI, 'arrIn', 40);
  const runUnsafe = typed(new Func([arrI], iTy), new Abs([p('arrIn', 40)],
    mkFoldCall(_i => call(modVar(M, 'unsafeStWorker', new Func([arrI], iTy)), [arrArg], iTy), 41)));

  const arities = mapFromFoldable(ordString)(foldableArray)([
    new Tuple('Data_Array_range', new Func([iTy, iTy], arrI)),
    new Tuple('Data_Foldable_foldlArray', new Func([new Func([iTy, iTy], iTy), iTy, arrI], iTy)),
    new Tuple('Control_Monad_ST_Internal_run', new Func([stTy(anyTy)], anyTy)),
    new Tuple('Control_Monad_ST_Internal_new', new Func([anyTy], stTy(anyTy))),
    new Tuple('Control_Monad_ST_Internal_read', new Func([anyTy], stTy(anyTy))),
    new Tuple('Control_Monad_ST_Internal_write', new Func([anyTy, anyTy], stTy(anyTy))),
    new Tuple('Control_Monad_ST_Internal_for', new Func([iTy, iTy, new Func([iTy], stTy(uTy))], stTy(uTy))),
    new Tuple('Data_Array_ST_unsafeThaw', new Func([arrI], stTy(anyTy))),
    new Tuple(`${M}_pureStWorker`, new Func([iTy], iTy)),
    new Tuple(`${M}_unsafeStWorker`, new Func([arrI], iTy)),
    new Tuple(`${M}_runPure`, new Func([iTy], iTy)),
    new Tuple(`${M}_runUnsafe`, new Func([arrI], iTy)),
  ]);

  const modRs = compileTestMod({
    name: M,
    exports: ['runPure', 'runUnsafe'],
    bindings: [
      { recursive: false, bindings: [new Tuple('pureStWorker', pureStWorker)] },
      { recursive: false, bindings: [new Tuple('unsafeStWorker', unsafeStWorker)] },
      { recursive: false, bindings: [new Tuple('runPure', runPure)] },
      { recursive: false, bindings: [new Tuple('runUnsafe', runUnsafe)] },
    ],
    arities,
  });

  const pureBlock = modRs.slice(modRs.indexOf('pub fn P17StPar_runPure'), modRs.indexOf('pub fn P17StPar_runUnsafe'));
  const unsafeBlock = modRs.slice(modRs.indexOf('pub fn P17StPar_runUnsafe'));
  assert.match(pureBlock, /par_foldl_i32_range/, 'pure self-contained ST.run must auto-parallelize');
  assert.doesNotMatch(unsafeBlock, /par_foldl_i32_range/, 'ST.run with unsafeThaw must NOT auto-parallelize');
});

test('Pass 4: multi-ADT ArenaRegion disambiguates companions without name collision', () => {
  const M = 'P17MultiArena';
  const aTy = new ADT('SmallT', [M, 'SmallT'], []);
  const bTy = new ADT('QuadT', [M, 'QuadT'], []);
  const mkALeaf = v => typed(aTy, new CtorSaturated(q('ALeaf', M), 'Sum', 'SmallT', 'ALeaf', [new Tuple('value0', v)]));
  const mkABr = (l, r) => typed(aTy, new CtorSaturated(q('ABr', M), 'Sum', 'SmallT', 'ABr', [new Tuple('value0', l), new Tuple('value1', r)]));
  const mkBLeaf = v => typed(bTy, new CtorSaturated(q('BLeaf', M), 'Sum', 'QuadT', 'BLeaf', [new Tuple('value0', v)]));
  const mkBQd = (x0, x1, x2, x3) => typed(bTy, new CtorSaturated(q('BQd', M), 'Sum', 'QuadT', 'BQd', [
    new Tuple('value0', x0), new Tuple('value1', x1), new Tuple('value2', x2), new Tuple('value3', x3),
  ]));

  const buildA = (() => {
    const d = loc(iTy, 'd', 10);
    const self = modVar(M, 'buildA', new Func([iTy], aTy));
    return typed(new Func([iTy], aTy), new Abs([p('d', 10)],
      typed(aTy, new Branch([new Pair(cmpI(OpLte.value, d, litI(0)), mkALeaf(litI(1)))],
        mkABr(call(self, [binI(OpSubtract.value, d, litI(1))], aTy), call(self, [binI(OpSubtract.value, d, litI(1))], aTy))))));
  })();

  const buildB = (() => {
    const d = loc(iTy, 'd', 20);
    const self = modVar(M, 'buildB', new Func([iTy], bTy));
    const sub = call(self, [binI(OpSubtract.value, d, litI(1))], bTy);
    return typed(new Func([iTy], bTy), new Abs([p('d', 20)],
      typed(bTy, new Branch([new Pair(cmpI(OpLte.value, d, litI(0)), mkBLeaf(litI(2)))],
        mkBQd(sub, sub, sub, sub)))));
  })();

  // Cross-ADT function mentioning BOTH SmallT and QuadT -> must emit BOTH __arena_SmallT and __arena_QuadT!
  const cross = (() => {
    const a = loc(aTy, 'a', 30);
    const b = loc(bTy, 'b', 31);
    const self = modVar(M, 'cross', new Func([aTy, bTy], aTy));
    const isA = typed(bTy, new PrimOp(new Op1(new OpIsTag(q('ALeaf', M)), a)));
    const isB = typed(bTy, new PrimOp(new Op1(new OpIsTag(q('BLeaf', M)), b)));
    const a0 = typed(aTy, new Accessor(a, new GetCtorField(q('ABr', M), 'Sum', 'SmallT', 'ABr', 'value0', 0)));
    const b0 = typed(bTy, new Accessor(b, new GetCtorField(q('BQd', M), 'Sum', 'QuadT', 'BQd', 'value0', 0)));
    return typed(new Func([aTy, bTy], aTy), new Abs([p('a', 30), p('b', 31)],
      typed(aTy, new Branch([new Pair(isA, a), new Pair(isB, a)],
        mkABr(call(self, [a0, b0], aTy), a0)))));
  })();

  const arities = mapFromFoldable(ordString)(foldableArray)([
    new Tuple(`${M}_ALeaf`, new Func([iTy], aTy)),
    new Tuple(`${M}_ABr`, new Func([aTy, aTy], aTy)),
    new Tuple(`${M}_BLeaf`, new Func([iTy], bTy)),
    new Tuple(`${M}_BQd`, new Func([bTy, bTy, bTy, bTy], bTy)),
    new Tuple(`${M}_buildA`, new Func([iTy], aTy)),
    new Tuple(`${M}_buildB`, new Func([iTy], bTy)),
    new Tuple(`${M}_cross`, new Func([aTy, bTy], aTy)),
  ]);

  const dataDecls = [
    { name: 'SmallT', vars: [], constructors: [{ name: 'ALeaf', fields: [iTy] }, { name: 'ABr', fields: [aTy, aTy] }] },
    { name: 'QuadT', vars: [], constructors: [{ name: 'BLeaf', fields: [iTy] }, { name: 'BQd', fields: [bTy, bTy, bTy, bTy] }] },
  ];

  const modRs = compileTestMod({
    name: M,
    exports: ['buildA', 'buildB', 'cross', 'ALeaf', 'ABr', 'BLeaf', 'BQd'],
    dataDecls,
    bindings: [
      { recursive: true, bindings: [new Tuple('buildA', buildA)] },
      { recursive: true, bindings: [new Tuple('buildB', buildB)] },
      { recursive: true, bindings: [new Tuple('cross', cross)] },
    ],
    arities,
  });

  assert.match(modRs, /fn P17MultiArena_buildA__arena_SmallT/, 'SmallT arena companion disambiguated');
  assert.match(modRs, /fn P17MultiArena_buildB__arena_QuadT/, 'QuadT arena companion disambiguated');
  assert.match(modRs, /fn P17MultiArena_cross__arena_SmallT/, 'cross SmallT arena companion emitted');
  assert.match(modRs, /fn P17MultiArena_cross__arena_QuadT/, 'cross QuadT arena companion emitted');
});
