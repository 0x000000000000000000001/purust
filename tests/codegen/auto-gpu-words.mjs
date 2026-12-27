// Phase 9.4: Lazy VRAM residency (`GpuResidentWords`) for flat bit-exact
// `Array Record`, `Array (Tuple Int Int)`, and flat Sum `Array Adt`, plus
// partial `map f` specialization and `--no-gpu` / `Rc` + `Arc` codegen parity.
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
  Abs, Accessor, App, Branch, CtorSaturated, GetProp, Lit, Local, Op2, OpAdd,
  OpEq, OpIntBitAnd, OpIntBitXor, OpIntNum, OpIntOrd, OpSubtract, Pair, PrimOp,
  Typed, Var,
} from '../../output/PureScript.Backend.Optimizer.Syntax/index.js';
import { threadedPrelude, threadedRust } from '../../src/Purust/Threading.js';

const runtimePath = fileURLToPath(new URL('../../runtime/perceus_ptr/src/lib.rs', import.meta.url));

const iTy = Int.value;
const bTy = Bool.value;
const anyTy = Any.value;
const arrI = new ArrTy(iTy);
const cellTy = new RecTy(new Row([
  new Tuple('active', bTy),
  new Tuple('energy', iTy),
  new Tuple('val', iTy),
], Nothing.value));
const arrCell = new ArrTy(cellTy);
const opTy = new ADT('WordsMod.IntOp', ['WordsMod', 'IntOp'], []);
const arrOp = new ArrTy(opTy);

const q = (name, mod) => new Qualified(mod === null ? Nothing.value : new Just(mod), name);
const typed = (t, e) => new Typed(t, e);
const p = (name, lvl) => new Tuple(new Just(name), lvl);
const loc = (t, name, lvl) => typed(t, new Local(new Just(name), lvl));
const litI = n => typed(iTy, new Lit(new LitInt(n)));
const binI = (op, a, b) => typed(iTy, new PrimOp(new Op2(new OpIntNum(op), a, b)));
const bitI = (op, a, b) => typed(iTy, new PrimOp(new Op2(op, a, b)));
const eqI = (a, b) => typed(bTy, new PrimOp(new Op2(new OpIntOrd(OpEq.value), a, b)));
const call = (fnExpr, args, retTy) => typed(retTy, new App(fnExpr, args));
const modVar = (mod, name, ty) => typed(ty, new Var(q(name, mod)));

function buildModule() {
  const M = 'WordsMod';
  const cellVal = c => typed(iTy, new Accessor(c, new GetProp('val')));
  const cellEnergy = c => typed(iTy, new Accessor(c, new GetProp('energy')));
  const cellActive = c => typed(bTy, new Accessor(c, new GetProp('active')));

  const mkCell = typed(new Func([iTy], cellTy), new Abs([p('i', 1)],
    typed(cellTy, new Lit(new LitRecord([
      new Prop('val', binI(OpAdd.value, loc(iTy, 'i', 1), litI(7))),
      new Prop('energy', bitI(OpIntBitXor.value, loc(iTy, 'i', 1), litI(31))),
      new Prop('active', eqI(bitI(OpIntBitAnd.value, loc(iTy, 'i', 1), litI(1)), litI(0))),
    ])))));

  const stepCell = typed(new Func([cellTy], cellTy), new Abs([p('c', 2)],
    typed(cellTy, new Lit(new LitRecord([
      new Prop('val', binI(OpAdd.value, cellVal(loc(cellTy, 'c', 2)), cellEnergy(loc(cellTy, 'c', 2)))),
      new Prop('energy', bitI(OpIntBitXor.value, cellEnergy(loc(cellTy, 'c', 2)), litI(19))),
      new Prop('active', eqI(bitI(OpIntBitAnd.value, cellVal(loc(cellTy, 'c', 2)), litI(1)), litI(0))),
    ])))));

  const scoreCell = typed(new Func([cellTy], iTy), new Abs([p('c', 3)],
    typed(iTy, new Branch([new Pair(cellActive(loc(cellTy, 'c', 3)), bitI(OpIntBitXor.value, cellVal(loc(cellTy, 'c', 3)), cellEnergy(loc(cellTy, 'c', 3))))],
      binI(OpSubtract.value, cellVal(loc(cellTy, 'c', 3)), cellEnergy(loc(cellTy, 'c', 3)))))));

  const rangeCells = typed(new Func([iTy], arrCell), new Abs([p('n', 10)],
    call(modVar('Data.Functor', 'arrayMap', anyTy), [
      modVar(M, 'mkCell', new Func([iTy], cellTy)),
      call(modVar('Data.Array', 'range', anyTy), [litI(0), loc(iTy, 'n', 10)], arrI),
    ], arrCell)));

  const stepCells = typed(new Func([arrCell], arrCell), new Abs([p('cs', 11)],
    call(modVar('Data.Functor', 'arrayMap', anyTy), [
      modVar(M, 'stepCell', new Func([cellTy], cellTy)),
      loc(arrCell, 'cs', 11),
    ], arrCell)));

  const scoreCells = typed(new Func([arrCell], arrI), new Abs([p('cs', 12)],
    call(modVar('Data.Functor', 'arrayMap', anyTy), [
      modVar(M, 'scoreCell', new Func([cellTy], iTy)),
      loc(arrCell, 'cs', 12),
    ], arrI)));

  const partialStepCells = typed(new Func([arrCell], arrCell),
    call(modVar('Data.Functor', 'arrayMap', anyTy), [
      modVar(M, 'stepCell', new Func([cellTy], cellTy)),
    ], new Func([arrCell], arrCell)));

  const mkOp = typed(new Func([iTy], opTy), new Abs([p('i', 20)],
    typed(opTy, new Branch([
      new Pair(eqI(bitI(OpIntBitAnd.value, loc(iTy, 'i', 20), litI(1)), litI(0)),
        typed(opTy, new CtorSaturated(q('AddI', M), 'Product', 'IntOp', 'AddI', [
          new Tuple('value0', loc(iTy, 'i', 20)),
          new Tuple('value1', binI(OpAdd.value, loc(iTy, 'i', 20), litI(5))),
        ]))),
    ], typed(opTy, new CtorSaturated(q('ZeroI', M), 'Product', 'IntOp', 'ZeroI', []))))));

  const rangeOps = typed(new Func([iTy], arrOp), new Abs([p('n', 21)],
    call(modVar('Data.Functor', 'arrayMap', anyTy), [
      modVar(M, 'mkOp', new Func([iTy], opTy)),
      call(modVar('Data.Array', 'range', anyTy), [litI(0), loc(iTy, 'n', 21)], arrI),
    ], arrOp)));

  const opDecl = {
    name: 'IntOp',
    vars: [],
    constructors: [
      { name: 'AddI', fields: [iTy, iTy] },
      { name: 'ZeroI', fields: [] },
    ],
  };

  const emptySpan = { start: { line: 1, column: 1 }, end: { line: 1, column: 1 } };
  const coreFnMod = {
    span: emptySpan, name: M, path: 'src/WordsMod.purs',
    imports: [],
    exports: ['mkCell', 'stepCell', 'scoreCell', 'rangeCells', 'stepCells', 'scoreCells', 'partialStepCells', 'mkOp', 'rangeOps'],
    reExports: emptyMap, foreign: [], decls: [], dataDecls: [opDecl], classDecls: [],
  };
  const backendMod = {
    name: M, comments: [], imports: emptySet, dataTypes: emptyMap,
    bindings: [
      { recursive: false, bindings: [new Tuple('mkCell', mkCell)] },
      { recursive: false, bindings: [new Tuple('stepCell', stepCell)] },
      { recursive: false, bindings: [new Tuple('scoreCell', scoreCell)] },
      { recursive: false, bindings: [new Tuple('rangeCells', rangeCells)] },
      { recursive: false, bindings: [new Tuple('stepCells', stepCells)] },
      { recursive: false, bindings: [new Tuple('scoreCells', scoreCells)] },
      { recursive: false, bindings: [new Tuple('partialStepCells', partialStepCells)] },
      { recursive: false, bindings: [new Tuple('mkOp', mkOp)] },
      { recursive: false, bindings: [new Tuple('rangeOps', rangeOps)] },
    ],
    exports: setFromFoldable(foldableArray)(ordString)([
      'mkCell', 'stepCell', 'scoreCell', 'rangeCells', 'stepCells', 'scoreCells', 'partialStepCells', 'mkOp', 'rangeOps',
    ]),
    reExports: emptyMap, dataDecls: [opDecl], classDecls: [],
    foreign: emptyMap, implementations: emptyMap, directives: emptyMap,
  };
  return { coreFnMod, backendMod };
}

const cellShapeKey = 'active,energy,val';

function compileMod({ autoPar = true, autoGpu = true, threaded = false }) {
  const { coreFnMod, backendMod } = buildModule();
  const arities = mapFromFoldable(ordString)(foldableArray)([
    new Tuple('WordsMod_AddI', new Func([iTy, iTy], opTy)),
    new Tuple('WordsMod_mkCell', new Func([iTy], cellTy)),
    new Tuple('WordsMod_stepCell', new Func([cellTy], cellTy)),
    new Tuple('WordsMod_scoreCell', new Func([cellTy], iTy)),
    new Tuple('WordsMod_rangeCells', new Func([iTy], arrCell)),
    new Tuple('WordsMod_stepCells', new Func([arrCell], arrCell)),
    new Tuple('WordsMod_scoreCells', new Func([arrCell], arrI)),
    new Tuple('WordsMod_partialStepCells', new Func([arrCell], arrCell)),
    new Tuple('WordsMod_mkOp', new Func([iTy], opTy)),
    new Tuple('WordsMod_rangeOps', new Func([iTy], arrOp)),
  ]);
  const cfg = {
    threaded,
    moduleValues: emptyMap,
    moduleExports: setFromFoldable(foldableArray)(ordString)([
      'mkCell', 'stepCell', 'scoreCell', 'rangeCells', 'stepCells', 'scoreCells', 'partialStepCells', 'mkOp', 'rangeOps',
    ]),
    fieldRenames: emptyMap,
    knownRecordShapes: setFromFoldable(foldableArray)(ordString)([cellShapeKey]),
    jsonSchemas: false,
    jsonLayouts: false,
    jsonArrays: false,
    uncurriedFns: emptySet,
    externalStrBorrowFns: emptyMap,
  };
  const crossRouting = { externalPureFns: emptyMap, externalGpuMods: emptyMap, externalStringInto: emptyMap, externalStrBuilderWorkers: emptyMap, externalValBorrow: emptyMap, explainRouting: false };
  const ctorTypes = mapFromFoldable(ordString)(foldableArray)([
    new Tuple('WordsMod_AddI', [iTy, iTy]),
  ]);
  const code = codegenModuleWithCrossRouting(crossRouting)(false)(autoPar)(autoGpu)(emptySet)(emptyMap)(ctorTypes)(emptyMap)(cfg)(emptySet)(arities)(emptyMap)(coreFnMod)(backendMod);
  return { code, coreFnMod };
}

test('Phase 9.4 codegen emits consistent structural layout hash for Record, Sum ADT, and partial map', () => {
  const { code } = compileMod({ autoPar: true, autoGpu: true });
  assert.match(code, /try_map_range_to_words_resident/);
  assert.match(code, /try_map_words_to_words_resident/);
  assert.match(code, /try_map_words_to_i32_resident/);
  assert.match(code, /is_gpu_resident_words/);
  // Range producer and words->words consumer MUST share identical structural layout hash for Record
  const rangeHashMatch = code.match(/try_map_range_to_words_resident\([^)]+,\s*3usize,\s*(0x[0-9a-f]+u64)/);
  const wordsInHashMatch = code.match(/try_map_words_to_words_resident\([^)]+,\s*3usize,\s*(0x[0-9a-f]+u64),\s*3usize,\s*(0x[0-9a-f]+u64)/);
  const wordsOutHashMatch = code.match(/try_map_words_to_i32_resident\([^)]+,\s*3usize,\s*(0x[0-9a-f]+u64)/);
  assert.ok(rangeHashMatch, 'expected range->words hash for 3-word record');
  assert.ok(wordsInHashMatch, 'expected words->words hash for 3-word record');
  assert.ok(wordsOutHashMatch, 'expected words->i32 hash for 3-word record');
  assert.equal(rangeHashMatch[1], wordsInHashMatch[1], 'range output hash must equal words->words input hash');
  assert.equal(wordsInHashMatch[1], wordsInHashMatch[2], 'stepCell input and output hashes must match');
  assert.equal(wordsInHashMatch[2], wordsOutHashMatch[1], 'scoreCell input hash must match stepCell output hash');

  // Partial `map stepCell` must be specialized instead of calling Data_Functor_arrayMap
  const partialFnStart = code.indexOf('WordsMod_partialStepCells');
  assert.ok(partialFnStart >= 0, 'partialStepCells must be emitted');
  const partialSlice = code.slice(partialFnStart, partialFnStart + 3000);
  assert.ok(!partialSlice.includes('Data_Functor_arrayMap'), 'partial map should be specialized');
  assert.match(partialSlice, /try_map_words_to_words_resident/, 'partial map should route to GpuResidentWords');

  // --no-gpu must emit zero GPU calls
  const { code: noGpuCode } = compileMod({ autoPar: true, autoGpu: false });
  assert.ok(!noGpuCode.includes('purust_gpu::'), '--no-gpu must not emit purust_gpu calls');
});

for (const threaded of [false, true]) {
  test(`Phase 9.4 generated Rust (${threaded ? 'Arc/--threaded' : 'Rc'}) compiles & matches scalar semantics`, () => {
    const { code } = compileMod({ autoPar: true, autoGpu: true, threaded });
    const rawPrelude = codegenPreludeWithRenamesAndLayouts(emptyMap)(emptyMap)([cellShapeKey]);
    const preludeSrc = threaded ? threadedPrelude(rawPrelude) : rawPrelude;
    const bodyRust = (threaded ? threadedRust(code) : code)
      .replace(/^#!\[allow\(warnings\)\]\n?/gm, '')
      .replace(/^#!\[recursion_limit[^\n]*\n?/gm, '')
      .replace(/^use perceus_ptr::PerceusPtr;\n?/gm, '')
      .replace(/^use purust_core::\*;\n?/gm, '')
      .replace(/^use Purs_[^;]+;\n?/gm, '');

    const dir = mkdtempSync(join(tmpdir(), `purust-p94-${threaded ? 'arc' : 'rc'}-`));
    try {
      const stubGpuSrc = `
pub mod purust_gpu {
use crate::Value;
pub fn effective_gpu_min_len(base: usize, _: bool) -> usize { base }
pub fn is_gpu_resident_words(_v: &Value, _expected_hash: u64) -> bool { false }
pub fn is_gpu_resident_i32(_v: &Value) -> bool { false }
pub fn try_map_range_to_words_resident(_id: &str, _wgsl: &str, _wg: u32, _lo: i64, _hi: i64, _inc: bool, _p: Option<&[u8]>, _sw: usize, _lh: u64, _u: fn(&[i32]) -> Vec<Value>) -> Option<Value> { None }
pub fn try_map_i32_to_words_resident(_id: &str, _wgsl: &str, _wg: u32, _arr: &Value, _p: Option<&[u8]>, _sw: usize, _lh: u64, _u: fn(&[i32]) -> Vec<Value>) -> Option<Value> { None }
pub fn try_map_words_to_words_resident(_id: &str, _wgsl: &str, _wg: u32, _arr: &Value, _p: Option<&[u8]>, _isw: usize, _ilh: u64, _osw: usize, _olh: u64, _pk: impl Fn(&Value) -> Option<Vec<i32>>, _u: fn(&[i32]) -> Vec<Value>) -> Option<Value> { None }
pub fn try_map_words_to_i32_resident(_id: &str, _wgsl: &str, _wg: u32, _arr: &Value, _p: Option<&[u8]>, _isw: usize, _ilh: u64, _pk: impl Fn(&Value) -> Option<Vec<i32>>) -> Option<Value> { None }
}
`;
      const mainRs = join(dir, 'main.rs');
      writeFileSync(mainRs, `
#![allow(warnings)]
${preludeSrc}
extern crate self as purust_core;
#[path = ${JSON.stringify(runtimePath)}]
mod perceus_ptr;
${stubGpuSrc}
${bodyRust}
fn main() {
    let cells = WordsMod_rangeCells(10);
    let stepped1 = WordsMod_stepCells(cells.clone());
    let stepped2 = WordsMod_partialStepCells(cells);
    let s1 = WordsMod_scoreCells(stepped1);
    let s2 = WordsMod_scoreCells(stepped2);
    assert_eq!(s1.array_len(), 11);
    for i in 0..11 {
        assert_eq!(s1.array_get(i).unwrap_int(), s2.array_get(i).unwrap_int());
    }
    let ops = WordsMod_rangeOps(10);
    assert_eq!(ops.array_len(), 11);
    println!("OK");
}
`);
      const binPath = join(dir, 'test_bin');
      const rustcArgs = ['--edition=2021', mainRs, '-o', binPath];
      if (threaded) rustcArgs.push('--cfg', 'feature="threaded"');
      const rMain = spawnSync('rustc', rustcArgs, { encoding: 'utf8' });
      assert.equal(rMain.status, 0, rMain.stderr);
      const run = spawnSync(binPath, [], { encoding: 'utf8' });
      assert.equal(run.status, 0, run.stderr);
      assert.equal(run.stdout.trim(), 'OK');
    } finally {
      rmSync(dir, { recursive: true, force: true });
    }
  });
}
