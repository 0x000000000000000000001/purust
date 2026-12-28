// Phase 9.2: 3-tier Data.Array.filter and Data.Array.mapMaybe GPU stream compaction,
// Number strict CPU-only rejection, --no-gpu, --explain-routing, and Rc/Arc execution parity.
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
import { extractAndStripRoutingLines } from '../../output/Purust.CodeGen.Array.ExplainRouting/index.js';
import { empty as emptyMap, fromFoldable as mapFromFoldable } from '../../output/Data.Map/index.js';
import { empty as emptySet, fromFoldable as setFromFoldable } from '../../output/Data.Set/index.js';
import { foldableArray } from '../../output/Data.Foldable/index.js';
import { ordString } from '../../output/Data.Ord/index.js';
import { Just, Nothing } from '../../output/Data.Maybe/index.js';
import { Tuple } from '../../output/Data.Tuple/index.js';
import {
  ADT, Any, Array as ArrTy, Boolean as Bool, Func, Int, LitInt, LitNumber,
  Number as NumTy, Qualified, SumType,
} from '../../output/PureScript.Backend.Optimizer.CoreFn/index.js';
import {
  Abs, App, Branch, CtorSaturated, Let, LetRec, Lit, Local, Op2, OpAdd, OpEq,
  OpGt, OpIntBitShiftLeft, OpIntBitXor, OpIntBitZeroFillShiftRight, OpIntNum,
  OpIntOrd, OpMultiply, OpNumberNum, OpNumberOrd, OpSubtract, Pair, PrimOp, Typed, Var,
} from '../../output/PureScript.Backend.Optimizer.Syntax/index.js';
import { threadedPrelude, threadedRust } from '../../src/Purust/Threading.js';

const runtimePath = fileURLToPath(new URL('../../runtime/perceus_ptr/src/lib.rs', import.meta.url));

const iTy = Int.value;
const nTy = NumTy.value;
const bTy = Bool.value;
const anyTy = Any.value;
const arrI = new ArrTy(iTy);
const arrN = new ArrTy(nTy);
const maybeIntTy = new ADT('Data.Maybe.Maybe', ['Data', 'Maybe'], [iTy]);

const q = (name, mod) => new Qualified(mod === null ? Nothing.value : new Just(mod), name);
const typed = (t, e) => new Typed(t, e);
const p = (name, lvl) => new Tuple(new Just(name), lvl);
const loc = (t, name, lvl) => typed(t, new Local(new Just(name), lvl));
const litI = n => typed(iTy, new Lit(new LitInt(n)));
const litN = n => typed(nTy, new Lit(new LitNumber(n)));
const binI = (op, a, b) => typed(iTy, new PrimOp(new Op2(new OpIntNum(op), a, b)));
const bitI = (op, a, b) => typed(iTy, new PrimOp(new Op2(op, a, b)));
const ordI = (op, a, b) => typed(bTy, new PrimOp(new Op2(new OpIntOrd(op), a, b)));
const binN = (op, a, b) => typed(nTy, new PrimOp(new Op2(new OpNumberNum(op), a, b)));
const ordN = (op, a, b) => typed(bTy, new PrimOp(new Op2(new OpNumberOrd(op), a, b)));
const call = (fnExpr, args, retTy) => typed(retTy, new App(fnExpr, args));
const modVar = (mod, name, ty) => typed(ty, new Var(q(name, mod)));

const mkJustI = v => typed(maybeIntTy, new CtorSaturated(q('Just', 'Data.Maybe'), SumType.value, 'Maybe', 'Just', [new Tuple('value0', v)]));
const mkNothingI = () => typed(maybeIntTy, new CtorSaturated(q('Nothing', 'Data.Maybe'), SumType.value, 'Maybe', 'Nothing', []));

function heavyHash(xExpr, baseLvl) {
  return typed(iTy, new LetRec(baseLvl, [new Tuple('go', typed(new Func([iTy, iTy], iTy),
    new Abs([p('r', baseLvl + 1), p('h', baseLvl + 2)],
      typed(iTy, new Branch([new Pair(ordI(OpEq.value, loc(iTy, 'r', baseLvl + 1), litI(0)), loc(iTy, 'h', baseLvl + 2))],
        call(loc(new Func([iTy, iTy], iTy), 'go', baseLvl), [
          binI(OpSubtract.value, loc(iTy, 'r', baseLvl + 1), litI(1)),
          binI(OpAdd.value,
            bitI(OpIntBitXor.value, loc(iTy, 'h', baseLvl + 2), bitI(OpIntBitZeroFillShiftRight.value, loc(iTy, 'h', baseLvl + 2), litI(7))),
            bitI(OpIntBitShiftLeft.value, loc(iTy, 'r', baseLvl + 1), litI(2))),
        ], iTy))))))],
    call(loc(new Func([iTy, iTy], iTy), 'go', baseLvl), [litI(14), binI(OpAdd.value, xExpr, litI(17))], iTy)));
}

function buildCompactModule() {
  const M = 'CmpMod';
  const filterHeavy = typed(new Func([iTy, arrI], arrI),
    new Abs([p('thresh', 10), p('xs', 11)],
      call(modVar('Data.Array', 'filter', anyTy), [
        typed(new Func([iTy], bTy), new Abs([p('x', 12)],
          ordI(OpGt.value, heavyHash(loc(iTy, 'x', 12), 20), loc(iTy, 'thresh', 10)))),
        loc(arrI, 'xs', 11),
      ], arrI)));

  const mapMaybeHeavy = typed(new Func([iTy, arrI], arrI),
    new Abs([p('thresh', 30), p('xs', 31)],
      call(modVar('Data.Array', 'mapMaybe', anyTy), [
        typed(new Func([iTy], maybeIntTy), new Abs([p('x', 32)],
          typed(maybeIntTy, new Let(new Just('h'), 33, heavyHash(loc(iTy, 'x', 32), 40),
            typed(maybeIntTy, new Branch([
              new Pair(ordI(OpGt.value, loc(iTy, 'h', 33), loc(iTy, 'thresh', 30)),
                mkJustI(bitI(OpIntBitXor.value, loc(iTy, 'h', 33), loc(iTy, 'x', 32)))),
            ], mkNothingI())))))),
        loc(arrI, 'xs', 31),
      ], arrI)));

  const filterNumCpu = typed(new Func([arrN], arrN),
    new Abs([p('xs', 50)],
      call(modVar('Data.Array', 'filter', anyTy), [
        typed(new Func([nTy], bTy), new Abs([p('x', 51)],
          ordN(OpGt.value,
            typed(nTy, new LetRec(60, [new Tuple('go', typed(new Func([iTy, nTy], nTy),
              new Abs([p('r', 61), p('v', 62)],
                typed(nTy, new Branch([new Pair(ordI(OpEq.value, loc(iTy, 'r', 61), litI(0)), loc(nTy, 'v', 62))],
                  call(loc(new Func([iTy, nTy], nTy), 'go', 60), [
                    binI(OpSubtract.value, loc(iTy, 'r', 61), litI(1)),
                    binN(OpAdd.value, binN(OpMultiply.value, loc(nTy, 'v', 62), litN(0.5)), litN(0.25)),
                  ], nTy))))))],
              call(loc(new Func([iTy, nTy], nTy), 'go', 60), [litI(16), loc(nTy, 'x', 51)], nTy))),
            litN(0.5)))),
        loc(arrN, 'xs', 50),
      ], arrN)));

  const emptySpan = { start: { line: 1, column: 1 }, end: { line: 1, column: 1 } };
  const coreFnMod = {
    span: emptySpan, name: M, path: 'src/CmpMod.purs',
    imports: [], exports: ['filterHeavy', 'mapMaybeHeavy', 'filterNumCpu'],
    reExports: emptyMap, foreign: [], decls: [], dataDecls: [], classDecls: [],
  };
  const backendMod = {
    name: M, comments: [], imports: emptySet, dataTypes: emptyMap,
    bindings: [
      { recursive: false, bindings: [new Tuple('filterHeavy', filterHeavy)] },
      { recursive: false, bindings: [new Tuple('mapMaybeHeavy', mapMaybeHeavy)] },
      { recursive: false, bindings: [new Tuple('filterNumCpu', filterNumCpu)] },
    ],
    exports: setFromFoldable(foldableArray)(ordString)(['filterHeavy', 'mapMaybeHeavy', 'filterNumCpu']),
    reExports: emptyMap, dataDecls: [], classDecls: [],
    foreign: emptyMap, implementations: emptyMap, directives: emptyMap,
  };
  return { coreFnMod, backendMod };
}

function compileCmp({ autoGpu = true, threaded = false, explainRouting = false }) {
  const { coreFnMod, backendMod } = buildCompactModule();
  const arities = mapFromFoldable(ordString)(foldableArray)([
    new Tuple('CmpMod_filterHeavy', new Func([iTy, arrI], arrI)),
    new Tuple('CmpMod_mapMaybeHeavy', new Func([iTy, arrI], arrI)),
    new Tuple('CmpMod_filterNumCpu', new Func([arrN], arrN)),
  ]);
  const cfg = {
    threaded,
    moduleValues: emptyMap,
    moduleExports: setFromFoldable(foldableArray)(ordString)(['filterHeavy', 'mapMaybeHeavy', 'filterNumCpu']),
    fieldRenames: emptyMap,
    knownRecordShapes: emptySet,
    jsonSchemas: false,
    jsonLayouts: false,
    jsonArrays: false,
    uncurriedFns: emptySet,
    externalStrBorrowFns: emptyMap,
  };
  const crossRouting = { externalPureFns: emptyMap, externalGpuMods: emptyMap, externalStringInto: emptyMap, externalStrBuilderWorkers: emptyMap, externalValBorrow: emptyMap, explainRouting };
  return codegenModuleWithCrossRouting(crossRouting)(false)(true)(autoGpu)(emptySet)(emptyMap)(emptyMap)(emptyMap)(cfg)(emptySet)(arities)(emptyMap)(coreFnMod)(backendMod);
}

function fnSlice(code, name) {
  const vb = code.indexOf(`pub fn ${name}__vborrow(`);
  const idx = vb >= 0 ? vb : code.indexOf(`pub fn ${name}(`);
  assert.ok(idx >= 0, `expected ${name}`);
  const next = code.indexOf('\npub fn ', idx + 10);
  return next >= 0 ? code.slice(idx, next) : code.slice(idx);
}

test('Phase 9.2: filter & mapMaybe GPU compaction, Number rejection, --no-gpu, --explain-routing', () => {
  const code = compileCmp({ autoGpu: true, threaded: false, explainRouting: true });
  const { code: clean, lines } = extractAndStripRoutingLines(code);
  assert.ok(!clean.includes('@PURUST_ROUTING'));

  const fltCode = fnSlice(clean, 'CmpMod_filterHeavy');
  assert.match(fltCode, /purust_gpu::try_filter_i32_resident\(/, 'filterHeavy emits GPU filter compaction');
  assert.match(fltCode, /purust_par::par_filter_copy_slice\(/, 'filterHeavy emits CPU Nc fallback');

  const mmCode = fnSlice(clean, 'CmpMod_mapMaybeHeavy');
  assert.match(mmCode, /purust_gpu::try_map_maybe_i32_resident\(/, 'mapMaybeHeavy emits GPU mapMaybe compaction');

  const numCode = fnSlice(clean, 'CmpMod_filterNumCpu');
  assert.match(numCode, /purust_par::par_filter_copy_slice\(/, 'filterNumCpu routes to CPU Nc');
  assert.doesNotMatch(numCode, /purust_gpu::/, 'filterNumCpu must NEVER route to GPU');

  assert.ok(lines.some(l => l.includes('Data.Array.filter:') && l.includes('tier=GPU')), `expected GPU filter line: ${lines.join(' | ')}`);
  assert.ok(lines.some(l => l.includes('Data.Array.mapMaybe:') && l.includes('tier=GPU')), `expected GPU mapMaybe line: ${lines.join(' | ')}`);
  assert.ok(lines.some(l => l.includes('Data.Array.filter:') && l.includes('tier=Nc_CPU') && l.includes('NonBitExactGpuType(Number)')), `expected Number filter reject: ${lines.join(' | ')}`);

  const noGpu = compileCmp({ autoGpu: false, threaded: false, explainRouting: false });
  assert.doesNotMatch(noGpu, /purust_gpu::/, '--no-gpu emits zero purust_gpu');
});

for (const threaded of [false, true]) {
  test(`Phase 9.2: generated filter & mapMaybe Rust compiles & matches oracle in ${threaded ? 'Arc' : 'Rc'} mode`, () => {
    const dir = mkdtempSync(join(tmpdir(), `purust-phase92-${threaded ? 'arc' : 'rc'}-`));
    try {
      const code = compileCmp({ autoGpu: false, threaded, explainRouting: false });
      const preludeRaw = codegenPreludeWithRenamesAndLayouts(emptyMap)(emptyMap)([]);
      const prelude = threaded ? threadedPrelude(preludeRaw) : preludeRaw;
      const modCode = threaded ? threadedRust(code) : code;

      const harness = `#![allow(warnings)]
${prelude}
extern crate self as purust_core;
#[path = ${JSON.stringify(runtimePath)}]
mod perceus_ptr;
${modCode}

fn hash_ref(x: i32) -> i32 {
  let mut h = x.wrapping_add(17);
  for r in (1..=14i32).rev() {
    h = (h ^ ((h as u32) >> 7) as i32).wrapping_add(r.wrapping_shl(2));
  }
  h
}

fn main() {
  let xs_vec: Vec<i32> = (0..50003i32).map(|i| i.wrapping_mul(37).wrapping_sub(900)).collect();
  let xs = crate::mk_int32_array(xs_vec.clone());

  // 0% kept
  assert_eq!(CmpMod_filterHeavy(i32::MAX as i64, xs.clone()).array_len(), 0);
  // 100% kept
  assert_eq!(CmpMod_filterHeavy(i32::MIN as i64, xs.clone()).array_len(), xs_vec.len());
  // Mixed exact order
  let flt = CmpMod_filterHeavy(0, xs.clone());
  let exp_f: Vec<i32> = xs_vec.iter().copied().filter(|&x| hash_ref(x) > 0).collect();
  match purust_core::IntItemsRef::from(&flt) {
    purust_core::IntItemsRef::Ints32(s) => assert_eq!(s, exp_f.as_slice()),
    _ => panic!("expected Ints32 filter"),
  }
  // mapMaybe exact order
  let mm = CmpMod_mapMaybeHeavy(0, xs.clone());
  let exp_m: Vec<i32> = xs_vec.iter().copied().filter_map(|x| { let h = hash_ref(x); if h > 0 { Some(h ^ x) } else { None } }).collect();
  match purust_core::IntItemsRef::from(&mm) {
    purust_core::IntItemsRef::Ints32(s) => assert_eq!(s, exp_m.as_slice()),
    _ => panic!("expected Ints32 mapMaybe"),
  }
  // 1-element edge case
  let one = crate::mk_int32_array(vec![42]);
  assert_eq!(CmpMod_filterHeavy(i32::MIN as i64, one.clone()).array_len(), 1);
  assert_eq!(CmpMod_filterHeavy(i32::MAX as i64, one).array_len(), 0);
  // Number filter strict IEEE-754 parity
  let ns = vec![f64::NAN, -0.0, f64::INFINITY, f64::NEG_INFINITY, 100.0, -100.0];
  let nf = CmpMod_filterNumCpu(crate::mk_number_array(ns));
  match purust_core::IntItemsRef::from(&nf) {
    purust_core::IntItemsRef::Numbers(s) => {
      assert_eq!(s.len(), 2);
      assert!(s[0].is_infinite() && s[0].is_sign_positive());
      assert_eq!(s[1], 100.0);
    }
    _ => panic!("expected Numbers filter"),
  }
  println!("PHASE92_OK");
}
`;
      const srcPath = join(dir, 'main.rs');
      const binPath = join(dir, 'test_bin');
      writeFileSync(srcPath, harness);
      const rustcArgs = ['--edition=2021', '-O', srcPath, '-o', binPath];
      if (threaded) rustcArgs.push('--cfg', 'feature="threaded"');
      const r2 = spawnSync('rustc', rustcArgs, { encoding: 'utf8' });
      assert.equal(r2.status, 0, `rustc failed:\n${r2.stderr}`);
      const r3 = spawnSync(binPath, [], { encoding: 'utf8' });
      assert.equal(r3.status, 0, `binary failed:\n${r3.stderr}`);
      assert.match(r3.stdout, /PHASE92_OK/);
    } finally {
      rmSync(dir, { recursive: true, force: true });
    }
  });
}
