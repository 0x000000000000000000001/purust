// Phase 10: Work-stealing fork-join (`par_join`, `par_join_rec`, `RoSendPtr`, P-cores),
// `Control.Parallel` N-ary Applicative + `List`/`Map`/`NonEmptyArray` `parTraverse`/`parSequence`,
// automatic pure divide-and-conquer `ForkJoinRec` (scalar + read-only `&Adt` in Rc & Arc,
// trivial-body cost gate, `--no-auto-par`), and constant-small `map (range)` 0-wgpu hygiene.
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
  ADT, Any, Array as ArrTy, Boolean as Bool, Func, Int, LitInt, LitRecord,
  Prop, Qualified, Record as RecTy, Row,
} from '../../output/PureScript.Backend.Optimizer.CoreFn/index.js';
import {
  Abs, Accessor, App, Branch, GetCtorField, Let, LetRec, Lit, Local,
  Op1, Op2, OpAdd, OpBooleanAnd, OpIntBitXor, OpIntBitZeroFillShiftRight,
  OpIntNum, OpIntOrd, OpIsTag, OpLte, OpMultiply, OpSubtract, Pair, PrimOp, Typed, Var,
} from '../../output/PureScript.Backend.Optimizer.Syntax/index.js';
import { threadedPrelude, threadedRust } from '../../src/Purust/Threading.js';

const runtimePath = fileURLToPath(new URL('../../runtime/perceus_ptr/src/lib.rs', import.meta.url));

const iTy = Int.value;
const bTy = Bool.value;
const anyTy = Any.value;
const arrI = new ArrTy(iTy);
const treeTy = new ADT('P10Mod.Tree', ['P10Mod', 'Tree'], []);
const listTy = new ADT('Data.List.Types.List', ['Data', 'List', 'Types', 'List'], [iTy]);
const mapTy = new ADT('Data.Map.Internal.Map', ['Data', 'Map', 'Internal', 'Map'], [iTy, iTy]);
const neaTy = new ADT('Data.Array.NonEmpty.Internal.NonEmptyArray', ['Data', 'Array', 'NonEmpty', 'Internal', 'NonEmptyArray'], [iTy]);
const pairRecTy = new RecTy(new Row([new Tuple('a', iTy), new Tuple('b', iTy)], Nothing.value));
const arrPairRec = new ArrTy(pairRecTy);

const q = (name, mod) => new Qualified(mod === null ? Nothing.value : new Just(mod), name);
const typed = (t, e) => new Typed(t, e);
const p = (name, lvl) => new Tuple(new Just(name), lvl);
const loc = (t, name, lvl) => typed(t, new Local(new Just(name), lvl));
const litI = n => typed(iTy, new Lit(new LitInt(n)));
const binI = (op, a, b) => typed(iTy, new PrimOp(new Op2(new OpIntNum(op), a, b)));
const bitI = (op, a, b) => typed(iTy, new PrimOp(new Op2(op, a, b)));
const cmpI = (op, a, b) => typed(bTy, new PrimOp(new Op2(new OpIntOrd(op), a, b)));
const call = (fnExpr, args, retTy) => typed(retTy, new App(fnExpr, args));
const modVar = (mod, name, ty) => typed(ty, new Var(q(name, mod)));

function mkBitMixExpr(roundsExpr, xExpr, baseLvl) {
  const goTy = new Func([iTy, iTy], iTy);
  const goVar = loc(goTy, 'bmGo', baseLvl);
  const r = loc(iTy, 'bmR', baseLvl + 1);
  const acc = loc(iTy, 'bmAcc', baseLvl + 2);
  const nextAcc = bitI(
    OpIntBitXor.value,
    binI(OpAdd.value, binI(OpMultiply.value, acc, litI(13)), litI(17)),
    bitI(OpIntBitZeroFillShiftRight.value, acc, litI(3)),
  );
  const goBody = typed(iTy, new Branch(
    [new Pair(cmpI(OpLte.value, r, litI(0)), acc)],
    call(goVar, [binI(OpSubtract.value, r, litI(1)), nextAcc], iTy),
  ));
  const goFn = typed(goTy, new Abs([p('bmR', baseLvl + 1), p('bmAcc', baseLvl + 2)], goBody));
  return typed(iTy, new LetRec(baseLvl, [new Tuple('bmGo', goFn)], call(goVar, [roundsExpr, xExpr], iTy)));
}

function buildModule() {
  const M = 'P10Mod';
  const isTag = (ctor, e) => typed(bTy, new PrimOp(new Op1(new OpIsTag(q(ctor, M)), e)));
  const field = (ctor, idx, ty, e) => typed(ty, new Accessor(e, new GetCtorField(q(ctor, M), 'Sum', 'Tree', ctor, `value${idx}`, idx)));

  // 1. Scalar 2-way divide-and-conquer (works in both Rc and Arc)
  const divSum = (() => {
    const lo = loc(iTy, 'lo', 10);
    const hi = loc(iTy, 'hi', 11);
    const mid = loc(iTy, 'mid', 12);
    const self = modVar(M, 'divSum', new Func([iTy, iTy], iTy));
    const leafWork = mkBitMixExpr(litI(12), lo, 13);
    const recArm = typed(iTy, new Let(new Just('mid'), 12, bitI(OpIntBitZeroFillShiftRight.value, binI(OpAdd.value, lo, hi), litI(1)),
      binI(OpAdd.value,
        call(self, [lo, mid], iTy),
        call(self, [binI(OpAdd.value, mid, litI(1)), hi], iTy))));
    const body = typed(iTy, new Branch([new Pair(cmpI(OpLte.value, hi, lo), leafWork)], recArm));
    return typed(new Func([iTy, iTy], iTy), new Abs([p('lo', 10), p('hi', 11)], body));
  })();

  // 2. Read-only recursive ADT tree fold with heavy leaf compute -> RoSendPtr in Rc AND Arc
  const treeFold = (() => {
    const t = loc(treeTy, 't', 20);
    const self = modVar(M, 'treeFold', new Func([treeTy], iTy));
    const leafArm = mkBitMixExpr(litI(16), field('Leaf', 0, iTy, t), 21);
    const nodeArm = bitI(
      OpIntBitXor.value,
      binI(OpAdd.value,
        call(self, [field('Node', 0, treeTy, t)], iTy),
        call(self, [field('Node', 1, treeTy, t)], iTy)),
      field('Node', 2, iTy, t),
    );
    const body = typed(iTy, new Branch([new Pair(isTag('Leaf', t), leafArm)], nodeArm));
    return typed(new Func([treeTy], iTy), new Abs([p('t', 20)], body));
  })();

  // 3. Trivial 3-op tree checksum -> must be skipped by ForkJoinRec cost gate
  const treeTiny = (() => {
    const t = loc(treeTy, 't', 30);
    const self = modVar(M, 'treeTiny', new Func([treeTy], iTy));
    const leafArm = field('Leaf', 0, iTy, t);
    const nodeArm = binI(OpAdd.value,
      call(self, [field('Node', 0, treeTy, t)], iTy),
      call(self, [field('Node', 1, treeTy, t)], iTy));
    const body = typed(iTy, new Branch([new Pair(isTag('Leaf', t), leafArm)], nodeArm));
    return typed(new Func([treeTy], iTy), new Abs([p('t', 30)], body));
  })();

  // 3b. Short-circuiting `&&` predicate on a tree -> must NOT emit par_join_rec
  const treeAllPos = (() => {
    const t = loc(treeTy, 't', 35);
    const self = modVar(M, 'treeAllPos', new Func([treeTy], Bool.value));
    const leafArm = typed(Bool.value, new PrimOp(new Op2(new OpIntOrd(OpLte.value), litI(0), mkBitMixExpr(litI(16), field('Leaf', 0, iTy, t), 36))));
    const nodeArm = typed(Bool.value, new PrimOp(new Op2(OpBooleanAnd.value,
      call(self, [field('Node', 0, treeTy, t)], Bool.value),
      call(self, [field('Node', 1, treeTy, t)], Bool.value))));
    const body = typed(Bool.value, new Branch([new Pair(isTag('Leaf', t), leafArm)], nodeArm));
    return typed(new Func([treeTy], Bool.value), new Abs([p('t', 35)], body));
  })();

  // 4. Control.Parallel 4-way Applicative pure fork-join
  const parAp4 = (() => {
    const n = loc(iTy, 'n', 40);
    const par = e => call(modVar('Effect.Aff', '_parallel', anyTy), [e], anyTy);
    const pureAff = e => call(modVar('Effect.Aff', '_pure', anyTy), [e], anyTy);
    const seq = e => call(modVar('Effect.Aff', '_sequential', anyTy), [e], anyTy);
    const combine4 = typed(new Func([iTy, iTy, iTy, iTy], iTy), new Abs(
      [p('c0', 41), p('c1', 42), p('c2', 43), p('c3', 44)],
      binI(OpAdd.value, binI(OpAdd.value, loc(iTy, 'c0', 41), loc(iTy, 'c1', 42)),
        binI(OpAdd.value, loc(iTy, 'c2', 43), loc(iTy, 'c3', 44))),
    ));
    const b0 = par(pureAff(mkBitMixExpr(litI(16), binI(OpAdd.value, n, litI(1)), 45)));
    const b1 = par(pureAff(mkBitMixExpr(litI(16), binI(OpAdd.value, n, litI(2)), 50)));
    const b2 = par(pureAff(mkBitMixExpr(litI(16), binI(OpAdd.value, n, litI(3)), 55)));
    const b3 = par(pureAff(mkBitMixExpr(litI(16), binI(OpAdd.value, n, litI(4)), 60)));
    const m0 = call(modVar('Effect.Aff', '_parAffMap', anyTy), [combine4, b0], anyTy);
    const a1 = call(modVar('Effect.Aff', '_parAffApply', anyTy), [m0, b1], anyTy);
    const a2 = call(modVar('Effect.Aff', '_parAffApply', anyTy), [a1, b2], anyTy);
    const a3 = call(modVar('Effect.Aff', '_parAffApply', anyTy), [a2, b3], anyTy);
    return typed(new Func([iTy], anyTy), new Abs([p('n', 40)], seq(a3)));
  })();

  // 5. Effectful Control.Parallel Applicative -> must NOT emit par_join
  const parApImpure = (() => {
    const effA = loc(anyTy, 'effA', 70);
    const effB = loc(anyTy, 'effB', 71);
    const par = e => call(modVar('Effect.Aff', '_parallel', anyTy), [e], anyTy);
    const seq = e => call(modVar('Effect.Aff', '_sequential', anyTy), [e], anyTy);
    const add2 = typed(new Func([iTy, iTy], iTy), new Abs([p('x', 72), p('y', 73)], binI(OpAdd.value, loc(iTy, 'x', 72), loc(iTy, 'y', 73))));
    const m0 = call(modVar('Effect.Aff', '_parAffMap', anyTy), [add2, par(effA)], anyTy);
    const a1 = call(modVar('Effect.Aff', '_parAffApply', anyTy), [m0, par(effB)], anyTy);
    return typed(new Func([anyTy, anyTy], anyTy), new Abs([p('effA', 70), p('effB', 71)], seq(a1)));
  })();

  // 6. Control.Parallel parTraverse on List & Map & NonEmptyArray, plus Array parSequence <<< map
  const pureMixFn = lvl => typed(new Func([iTy], anyTy), new Abs([p('el', lvl)],
    call(modVar('Effect.Aff', '_parallel', anyTy), [
      call(modVar('Effect.Aff', '_pure', anyTy), [mkBitMixExpr(litI(16), loc(iTy, 'el', lvl), lvl + 1)], anyTy),
    ], anyTy)));

  const parList = typed(new Func([listTy], anyTy), new Abs([p('xs', 80)],
    call(modVar('Effect.Aff', '_sequential', anyTy), [
      call(modVar('Data.Traversable', 'traverse', anyTy), [
        modVar('Data.List.Types', 'traversableList', anyTy),
        modVar('Effect.Aff', 'applicativeParAff', anyTy),
        pureMixFn(81),
        loc(listTy, 'xs', 80),
      ], anyTy),
    ], anyTy)));

  const parMap = typed(new Func([mapTy], anyTy), new Abs([p('mp', 90)],
    call(modVar('Effect.Aff', '_sequential', anyTy), [
      call(modVar('Data.Traversable', 'traverse', anyTy), [
        modVar('Data.Map.Internal', 'traversableMap', anyTy),
        modVar('Effect.Aff', 'applicativeParAff', anyTy),
        pureMixFn(91),
        loc(mapTy, 'mp', 90),
      ], anyTy),
    ], anyTy)));

  const parNea = typed(new Func([arrI], anyTy), new Abs([p('nea', 100)],
    call(modVar('Effect.Aff', '_sequential', anyTy), [
      call(modVar('Data.Traversable', 'traverse', anyTy), [
        modVar('Data.Array.NonEmpty.Internal', 'traversableNonEmptyArray', anyTy),
        modVar('Effect.Aff', 'applicativeParAff', anyTy),
        pureMixFn(101),
        loc(arrI, 'nea', 100),
      ], anyTy),
    ], anyTy)));

  const parArrSeq = typed(new Func([arrI], anyTy), new Abs([p('xs', 110)],
    call(modVar('Effect.Aff', '_sequential', anyTy), [
      call(modVar('Data.Traversable', 'sequence', anyTy), [
        modVar('Data.Traversable', 'traversableArray', anyTy),
        modVar('Effect.Aff', 'applicativeParAff', anyTy),
        call(modVar('Data.Functor', 'arrayMap', anyTy), [pureMixFn(111), loc(arrI, 'xs', 110)], anyTy),
      ], anyTy),
    ], anyTy)));

  // 7. Constant small `map (\i -> { a: i, b: i + 1 }) (range 0 31)` -> 0 purust_gpu:: leak
  const smallConstRangeRec = typed(new Func([iTy], arrPairRec), new Abs([p('k', 120)],
    call(modVar('Data.Functor', 'arrayMap', anyTy), [
      typed(new Func([iTy], pairRecTy), new Abs([p('i', 121)],
        typed(pairRecTy, new Lit(new LitRecord([
          new Prop('a', loc(iTy, 'i', 121)),
          new Prop('b', binI(OpAdd.value, loc(iTy, 'i', 121), loc(iTy, 'k', 120))),
        ]))))),
      call(modVar('Data.Array', 'range', anyTy), [litI(0), litI(31)], arrI),
    ], arrPairRec)));

  const treeDecl = {
    name: 'Tree',
    vars: [],
    constructors: [
      { name: 'Leaf', fields: [iTy] },
      { name: 'Node', fields: [treeTy, treeTy, iTy] },
    ],
  };

  const emptySpan = { start: { line: 1, column: 1 }, end: { line: 1, column: 1 } };
  const exports = [
    'divSum', 'treeFold', 'treeTiny', 'treeAllPos', 'parAp4', 'parApImpure',
    'parList', 'parMap', 'parNea', 'parArrSeq', 'smallConstRangeRec',
  ];
  const coreFnMod = {
    span: emptySpan, name: M, path: 'src/P10Mod.purs',
    imports: [], exports, reExports: emptyMap, foreign: [], decls: [],
    dataDecls: [treeDecl], classDecls: [],
  };
  const backendMod = {
    name: M, comments: [], imports: emptySet, dataTypes: emptyMap,
    bindings: [
      { recursive: true, bindings: [new Tuple('divSum', divSum)] },
      { recursive: true, bindings: [new Tuple('treeFold', treeFold)] },
      { recursive: true, bindings: [new Tuple('treeTiny', treeTiny)] },
      { recursive: true, bindings: [new Tuple('treeAllPos', treeAllPos)] },
      { recursive: false, bindings: [new Tuple('parAp4', parAp4)] },
      { recursive: false, bindings: [new Tuple('parApImpure', parApImpure)] },
      { recursive: false, bindings: [new Tuple('parList', parList)] },
      { recursive: false, bindings: [new Tuple('parMap', parMap)] },
      { recursive: false, bindings: [new Tuple('parNea', parNea)] },
      { recursive: false, bindings: [new Tuple('parArrSeq', parArrSeq)] },
      { recursive: false, bindings: [new Tuple('smallConstRangeRec', smallConstRangeRec)] },
    ],
    exports: setFromFoldable(foldableArray)(ordString)(exports),
    reExports: emptyMap, dataDecls: [treeDecl], classDecls: [],
    foreign: emptyMap, implementations: emptyMap, directives: emptyMap,
  };
  return { coreFnMod, backendMod, exports };
}

function compileMod({ autoPar = true, autoGpu = true, threaded = false }) {
  const { coreFnMod, backendMod, exports } = buildModule();
  const arities = mapFromFoldable(ordString)(foldableArray)([
    new Tuple('Effect_Aff__pure', new Func([anyTy], anyTy)),
    new Tuple('Effect_Aff__sequential', new Func([anyTy], anyTy)),
    new Tuple('P10Mod_Leaf', new Func([iTy], treeTy)),
    new Tuple('P10Mod_Node', new Func([treeTy, treeTy, iTy], treeTy)),
    new Tuple('P10Mod_divSum', new Func([iTy, iTy], iTy)),
    new Tuple('P10Mod_treeFold', new Func([treeTy], iTy)),
    new Tuple('P10Mod_treeTiny', new Func([treeTy], iTy)),
    new Tuple('P10Mod_treeAllPos', new Func([treeTy], Bool.value)),
    new Tuple('P10Mod_parAp4', new Func([iTy], anyTy)),
    new Tuple('P10Mod_parApImpure', new Func([anyTy, anyTy], anyTy)),
    new Tuple('P10Mod_parList', new Func([listTy], anyTy)),
    new Tuple('P10Mod_parMap', new Func([mapTy], anyTy)),
    new Tuple('P10Mod_parNea', new Func([arrI], anyTy)),
    new Tuple('P10Mod_parArrSeq', new Func([arrI], anyTy)),
    new Tuple('P10Mod_smallConstRangeRec', new Func([iTy], arrPairRec)),
  ]);
  const cfg = {
    threaded,
    moduleValues: emptyMap,
    moduleExports: setFromFoldable(foldableArray)(ordString)(exports),
    fieldRenames: emptyMap,
    knownRecordShapes: emptySet,
    jsonSchemas: false,
    jsonLayouts: false,
    jsonArrays: false,
    uncurriedFns: emptySet,
    externalStrBorrowFns: emptyMap,
  };
  const crossRouting = { externalPureFns: emptyMap, externalGpuMods: emptyMap, externalStringInto: emptyMap, externalStrBuilderWorkers: emptyMap, externalValBorrow: emptyMap, explainRouting: false };
  return codegenModuleWithCrossRouting(crossRouting)(false)(autoPar)(autoGpu)(emptySet)(emptyMap)(emptyMap)(emptyMap)(cfg)(emptySet)(arities)(emptyMap)(coreFnMod)(backendMod);
}

function fnSlice(code, name) {
  const idx = code.indexOf(`fn ${name}`);
  assert.ok(idx >= 0, `expected fn ${name}`);
  const next = code.indexOf('\npub fn ', idx + 10);
  return next >= 0 ? code.slice(idx, next) : code.slice(idx);
}

test('Phase 10 emits ForkJoinRec (Rc & Arc), Control.Parallel fork-join & traversals, respects cost gate & --no-auto-par, and leaks 0 wgpu on small constant ranges', () => {
  const rcCode = compileMod({ autoPar: true, autoGpu: true, threaded: false });
  assert.match(fnSlice(rcCode, 'P10Mod_divSum'), /par_join_rec/, 'divSum should emit par_join_rec in Rc');
  assert.match(fnSlice(rcCode, 'P10Mod_treeFold'), /par_join_rec/, 'treeFold should emit par_join_rec in Rc');
  assert.match(fnSlice(rcCode, 'P10Mod_treeFold'), /RoSendPtr/, 'treeFold should emit zero-clone RoSendPtr in Rc');
  assert.ok(!fnSlice(rcCode, 'P10Mod_treeTiny').includes('par_join_rec'), 'trivial 3-op treeTiny must stay 1c');
  assert.ok(!fnSlice(rcCode, 'P10Mod_treeAllPos').includes('par_join_rec'), 'short-circuiting && treeAllPos must not emit par_join_rec');
  assert.ok(!fnSlice(rcCode, 'P10Mod_smallConstRangeRec').includes('purust_gpu::'), 'constant small range 0..31 must not pull in purust_gpu::');

  const arcCode = compileMod({ autoPar: true, autoGpu: true, threaded: true });
  assert.match(fnSlice(arcCode, 'P10Mod_divSum'), /par_join_rec/);
  assert.match(fnSlice(arcCode, 'P10Mod_treeFold'), /RoSendPtr/);
  assert.ok(!fnSlice(arcCode, 'P10Mod_treeAllPos').includes('par_join_rec'), 'short-circuiting && treeAllPos must not emit par_join_rec in Arc');
  assert.match(fnSlice(arcCode, 'P10Mod_parAp4'), /purust_aff_from_blocking/);
  assert.match(fnSlice(arcCode, 'P10Mod_parAp4'), /par_join\(/);
  assert.ok(!fnSlice(arcCode, 'P10Mod_parApImpure').includes('par_join('), 'effectful Aff Applicative must not use pure par_join');
  assert.match(fnSlice(arcCode, 'P10Mod_parList'), /par_map_slice/);
  assert.match(fnSlice(arcCode, 'P10Mod_parMap'), /__purust_map_as_avl_cow/);
  assert.match(fnSlice(arcCode, 'P10Mod_parMap'), /par_map_slice/);
  assert.match(fnSlice(arcCode, 'P10Mod_parNea'), /purust_aff_from_blocking/);
  assert.match(fnSlice(arcCode, 'P10Mod_parArrSeq'), /purust_aff_from_blocking/);

  const noPar = compileMod({ autoPar: false, autoGpu: true, threaded: true });
  assert.ok(!noPar.includes('par_join_rec'), '--no-auto-par must disable ForkJoinRec');
  assert.ok(!noPar.includes('par_join('), '--no-auto-par must disable Control.Parallel par_join');
  assert.ok(!noPar.includes('par_map_slice'), '--no-auto-par must disable List/Map par_map_slice');
});

for (const threaded of [false, true]) {
  test(`Phase 10 generated Rust (${threaded ? 'Arc' : 'Rc'}) compiles and executes with exact bit parity`, () => {
    const code = compileMod({ autoPar: true, autoGpu: false, threaded });
    const rawPrelude = codegenPreludeWithRenamesAndLayouts(emptyMap)(emptyMap)(['a,b']);
    const preludeSrc = threaded ? threadedPrelude(rawPrelude) : rawPrelude;
    const bodyRust = (threaded ? threadedRust(code) : code)
      .replace(/^#!\[allow\(warnings\)\]\n?/gm, '')
      .replace(/^#!\[recursion_limit[^\n]*\n?/gm, '')
      .replace(/^use perceus_ptr::PerceusPtr;\n?/gm, '')
      .replace(/^use purust_core::\*;\n?/gm, '')
      .replace(/^use Purs_[^;]+;\n?/gm, '');

    const ptr = threaded ? 'std::sync::Arc' : 'std::rc::Rc';
    const dir = mkdtempSync(join(tmpdir(), `purust-p10-${threaded ? 'arc' : 'rc'}-`));
    try {
      const mainRs = join(dir, 'main.rs');
      writeFileSync(mainRs, `
#![allow(warnings)]
${preludeSrc}
extern crate self as purust_core;
#[path = ${JSON.stringify(runtimePath)}]
mod perceus_ptr;
pub mod Purs_Effect_Aff {
    use crate::*;
    pub fn purust_aff_from_blocking(thunk: Value) -> Value { thunk.call_func1(Value::Unit) }
    pub fn Effect_Aff__pure(v: Value) -> Value { v }
    pub fn Effect_Aff__parallel() -> Value { Value::Func1(Func1::Static(|v| v)) }
    pub fn Effect_Aff__sequential(v: Value) -> Value { v }
    pub fn Effect_Aff__parAffMap() -> Value { Value::Func2(Func2::Static(|f, a| f.call_func1(a))) }
    pub fn Effect_Aff__parAffApply() -> Value { Value::Func2(Func2::Static(|f, a| f.call_func1(a))) }
    pub fn Effect_Aff_parallelAff() -> Value { Value::Unit }
    pub fn Effect_Aff_applicativeParAff() -> Value { Value::Unit }
}
pub mod Purs_Data_List_Types {
    use crate::*;
    #[derive(Clone)]
    pub enum List { Nil, Cons(UnknownType, ${ptr}<List>) }
    pub fn Data_List_Types_traversableList() -> Value { Value::Unit }
}
pub mod Purs_Data_Map_Internal {
    use crate::*;
    #[derive(Clone)]
    pub enum Map {
        Leaf,
        Node(i64, i64, UnknownType, UnknownType, ${ptr}<Map>, ${ptr}<Map>),
        OtherStub,
    }
    pub fn __purust_map_as_avl_cow(m: &Map) -> ${ptr}<Map> { ${ptr}::new(m.clone()) }
    pub fn Data_Map_Internal_traversableMap() -> Value { Value::Unit }
}
pub mod Purs_Data_Array_NonEmpty_Internal {
    use crate::*;
    pub fn Data_Array_NonEmpty_Internal_traversableNonEmptyArray() -> Value { Value::Unit }
}
pub mod Purs_Data_Traversable {
    use crate::*;
    pub fn Data_Traversable_traversableArray() -> Value { Value::Unit }
    pub fn Data_Traversable_traverse() -> Value { Value::Func4(Func4::Static(|_, _, _, xs| xs)) }
    pub fn Data_Traversable_sequence() -> Value { Value::Func3(Func3::Static(|_, _, xs| xs)) }
}
pub mod Purs_Data_Functor {
    use crate::*;
    pub fn Data_Functor_arrayMap() -> Value {
        Value::Func2(Func2::Static(|f, xs| {
            let mut out = Vec::with_capacity(xs.array_len());
            for i in 0..xs.array_len() { out.push(f.call_func1(xs.array_get(i))); }
            mk_array(out)
        }))
    }
}
pub mod Purs_Data_Array {
    use crate::*;
    pub fn Data_Array_range(lo: i64, hi: i64) -> Value {
        let mut out = Vec::new();
        if lo <= hi { for i in lo..=hi { out.push(mk_int(i)); } }
        mk_array(out)
    }
}
pub mod Purs_Control_Parallel {
    use crate::*;
    pub fn Control_Parallel_parTraverse() -> Value { Value::Func4(Func4::Static(|_, _, _, xs| xs)) }
    pub fn Control_Parallel_parSequence() -> Value { Value::Func3(Func3::Static(|_, _, xs| xs)) }
}
use Purs_Effect_Aff::*;
use Purs_Data_List_Types::*;
use Purs_Data_Map_Internal::*;
use Purs_Data_Array_NonEmpty_Internal::*;
use Purs_Data_Traversable::*;
use Purs_Data_Functor::*;
use Purs_Data_Array::*;
use Purs_Control_Parallel::*;
${bodyRust}

fn ref_mix(mut r: i64, mut acc: i64) -> i64 {
    while r > 0 {
        let a = ((acc as i32).wrapping_mul(13).wrapping_add(17)) ^ (((acc as u32).wrapping_shr(3)) as i32);
        acc = a as i64;
        r -= 1;
    }
    acc
}

fn build_tree(d: i32, seed: i64) -> ${ptr}<Tree> {
    if d <= 0 { ${ptr}::new(Tree::Leaf(seed)) }
    else { ${ptr}::new(Tree::Node(build_tree(d - 1, seed * 3 + 1), build_tree(d - 1, seed * 5 + 7), seed)) }
}

fn ref_tree_fold(t: &Tree) -> i64 {
    match t {
        Tree::Leaf(v) => ref_mix(16, *v),
        Tree::Node(l, r, v) => (((ref_tree_fold(l) as i32).wrapping_add(ref_tree_fold(r) as i32)) ^ (*v as i32)) as i64,
    }
}

fn main() {
    // 1. divSum ForkJoinRec (scalar)
    let mut ref_ds: i32 = 0;
    for i in 0..=1023i64 { ref_ds = ref_ds.wrapping_add(ref_mix(12, i) as i32); }
    let got_ds = P10Mod_divSum(0, 1023);
    assert_eq!(got_ds, ref_ds as i64, "divSum mismatch");

    // 2. treeFold ForkJoinRec (zero-clone RoSendPtr in both Rc and Arc)
    let tr = build_tree(10, 42);
    let ref_tf = ref_tree_fold(tr.as_ref());
    let got_tf = P10Mod_treeFold(tr.clone());
    assert_eq!(got_tf, ref_tf, "treeFold mismatch");

    // 3. parAp4 4-way Control.Parallel Applicative fork-join (Arc only; Rc keeps fallback)
    let ref_ap = (ref_mix(16, 101) as i32)
        .wrapping_add(ref_mix(16, 102) as i32)
        .wrapping_add(ref_mix(16, 103) as i32)
        .wrapping_add(ref_mix(16, 104) as i32) as i64;
    let got_ap = P10Mod_parAp4(100).unwrap_int();
    assert_eq!(got_ap, ref_ap, "parAp4 mismatch");

    // 4. parList & parMap exact order preservation (Arc)
    if ${threaded ? 'true' : 'false'} {
        let mut lst = ${ptr}::new(Purs_Data_List_Types::List::Nil);
        for i in (0..400i64).rev() {
            lst = ${ptr}::new(Purs_Data_List_Types::List::Cons(mk_int(i), lst));
        }
        let out_lst = P10Mod_parList(lst).into_class_shared::<Purs_Data_List_Types::List>();
        let mut cur = out_lst.as_ref();
        for i in 0..400i64 {
            match cur {
                Purs_Data_List_Types::List::Cons(h, t) => {
                    assert_eq!(h.unwrap_int(), ref_mix(16, i), "parList mismatch at {}", i);
                    cur = t.as_ref();
                }
                _ => panic!("parList truncated"),
            }
        }
        assert!(matches!(cur, Purs_Data_List_Types::List::Nil));

        fn mk_bst(lo: i64, hi: i64) -> ${ptr}<Purs_Data_Map_Internal::Map> {
            if lo > hi { return ${ptr}::new(Purs_Data_Map_Internal::Map::Leaf); }
            let mid = (lo + hi) / 2;
            let l = mk_bst(lo, mid - 1);
            let r = mk_bst(mid + 1, hi);
            ${ptr}::new(Purs_Data_Map_Internal::Map::Node(1, hi - lo + 1, mk_int(mid), mk_int(mid * 7 + 1), l, r))
        }
        let mp = mk_bst(0, 399);
        let out_mp = P10Mod_parMap(mp).into_class_shared::<Purs_Data_Map_Internal::Map>();
        fn check_bst(m: &Purs_Data_Map_Internal::Map, out: &mut Vec<(i64, i64)>) {
            if let Purs_Data_Map_Internal::Map::Node(_, _, k, v, l, r) = m {
                check_bst(l.as_ref(), out);
                out.push((k.unwrap_int(), v.unwrap_int()));
                check_bst(r.as_ref(), out);
            }
        }
        let mut pairs = Vec::new();
        check_bst(out_mp.as_ref(), &mut pairs);
        assert_eq!(pairs.len(), 400);
        for (i, (k, v)) in pairs.into_iter().enumerate() {
            assert_eq!(k, i as i64);
            assert_eq!(v, ref_mix(16, (i as i64) * 7 + 1));
        }
    }
    println!("PHASE10_CODEGEN_OK");
}
`);
      const bin = join(dir, 'test_bin');
      const rustcArgs = [mainRs, '-O', '-o', bin];
      if (threaded) rustcArgs.push('--cfg', 'feature="threaded"');
      const comp = spawnSync('rustc', rustcArgs, { encoding: 'utf8', timeout: 60_000 });
      assert.equal(comp.status, 0, `rustc failed:\n${comp.stderr}`);
      const run = spawnSync(bin, [], { encoding: 'utf8', timeout: 30_000 });
      assert.equal(run.status, 0, `run failed:\n${run.stderr}`);
      assert.match(run.stdout, /PHASE10_CODEGEN_OK/);
    } finally {
      rmSync(dir, { recursive: true, force: true });
    }
  });
}
