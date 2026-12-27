// Phase 9.5: Adjacent WGSL/array fusion (`map >>> map >>> map`, `filter <<< map`)
// and VRAM-preserving structural ops (`slice`/`reverse`/`concat`/`<>`) via
// `purust_core::try_native_*` with zero `purust_gpu::` references on non-GPU code.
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
  Any, Array as ArrTy, Boolean as Bool, Func, Int, LitInt, Qualified,
} from '../../output/PureScript.Backend.Optimizer.CoreFn/index.js';
import {
  Abs, App, Lit, Local, Op2, OpAdd, OpEq, OpIntBitAnd, OpIntBitXor, OpIntNum,
  OpIntOrd, OpMultiply, PrimOp, Typed, UncurriedApp, Var,
} from '../../output/PureScript.Backend.Optimizer.Syntax/index.js';
import { threadedPrelude, threadedRust } from '../../src/Purust/Threading.js';

const runtimePath = fileURLToPath(new URL('../../runtime/perceus_ptr/src/lib.rs', import.meta.url));

const iTy = Int.value;
const bTy = Bool.value;
const anyTy = Any.value;
const arrI = new ArrTy(iTy);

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
  const M = 'FusionStructMod';
  const f1 = typed(new Func([iTy], iTy), new Abs([p('x', 1)], binI(OpAdd.value, binI(OpMultiply.value, loc(iTy, 'x', 1), litI(3)), litI(1))));
  const f2 = typed(new Func([iTy], iTy), new Abs([p('x', 2)], bitI(OpIntBitXor.value, loc(iTy, 'x', 2), litI(17))));
  const f3 = typed(new Func([iTy], iTy), new Abs([p('x', 3)], binI(OpAdd.value, loc(iTy, 'x', 3), litI(9))));
  const isOdd = typed(new Func([iTy], bTy), new Abs([p('x', 4)], eqI(bitI(OpIntBitAnd.value, loc(iTy, 'x', 4), litI(1)), litI(1))));

  const arrMap = (fn, xs) => call(modVar('Data.Functor', 'arrayMap', anyTy), [fn, xs], arrI);
  const arrFilter = (pred, xs) => call(modVar('Data.Array', 'filter', anyTy), [pred, xs], arrI);

  const mapChain = typed(new Func([arrI], arrI), new Abs([p('xs', 10)],
    arrMap(modVar(M, 'f3', new Func([iTy], iTy)),
      arrMap(modVar(M, 'f2', new Func([iTy], iTy)),
        arrMap(modVar(M, 'f1', new Func([iTy], iTy)), loc(arrI, 'xs', 10))))));

  const mapRangeChain = typed(new Func([iTy], arrI), new Abs([p('n', 11)],
    arrMap(modVar(M, 'f3', new Func([iTy], iTy)),
      arrMap(modVar(M, 'f2', new Func([iTy], iTy)),
        arrMap(modVar(M, 'f1', new Func([iTy], iTy)),
          call(modVar('Data.Array', 'range', anyTy), [litI(0), loc(iTy, 'n', 11)], arrI))))));

  const filterOfMap = typed(new Func([arrI], arrI), new Abs([p('xs', 12)],
    arrFilter(modVar(M, 'isOdd', new Func([iTy], bTy)),
      arrMap(modVar(M, 'f1', new Func([iTy], iTy)), loc(arrI, 'xs', 12)))));

  const sliceRevCat = typed(new Func([arrI, arrI], arrI), new Abs([p('a', 13), p('b', 14)],
    call(modVar('Data.Semigroup', 'concatArray', anyTy), [
      call(modVar('Data.Array', 'reverse', anyTy), [
        typed(arrI, new UncurriedApp(modVar('Data.Array', 'sliceImpl', anyTy), [litI(1), litI(4), loc(arrI, 'a', 13)])),
      ], arrI),
      loc(arrI, 'b', 14),
    ], arrI)));

  const emptySpan = { start: { line: 1, column: 1 }, end: { line: 1, column: 1 } };
  const exports = ['f1', 'f2', 'f3', 'isOdd', 'mapChain', 'mapRangeChain', 'filterOfMap', 'sliceRevCat'];
  const coreFnMod = {
    span: emptySpan, name: M, path: 'src/FusionStructMod.purs',
    imports: [], exports, reExports: emptyMap, foreign: [], decls: [], dataDecls: [], classDecls: [],
  };
  const backendMod = {
    name: M, comments: [], imports: emptySet, dataTypes: emptyMap,
    bindings: [
      { recursive: false, bindings: [new Tuple('f1', f1)] },
      { recursive: false, bindings: [new Tuple('f2', f2)] },
      { recursive: false, bindings: [new Tuple('f3', f3)] },
      { recursive: false, bindings: [new Tuple('isOdd', isOdd)] },
      { recursive: false, bindings: [new Tuple('mapChain', mapChain)] },
      { recursive: false, bindings: [new Tuple('mapRangeChain', mapRangeChain)] },
      { recursive: false, bindings: [new Tuple('filterOfMap', filterOfMap)] },
      { recursive: false, bindings: [new Tuple('sliceRevCat', sliceRevCat)] },
    ],
    exports: setFromFoldable(foldableArray)(ordString)(exports),
    reExports: emptyMap, dataDecls: [], classDecls: [],
    foreign: emptyMap, implementations: emptyMap, directives: emptyMap,
  };
  return { coreFnMod, backendMod, exports };
}

function compileMod({ autoPar = true, autoGpu = true, threaded = false }) {
  const { coreFnMod, backendMod, exports } = buildModule();
  const arities = mapFromFoldable(ordString)(foldableArray)([
    new Tuple('FusionStructMod_f1', new Func([iTy], iTy)),
    new Tuple('FusionStructMod_f2', new Func([iTy], iTy)),
    new Tuple('FusionStructMod_f3', new Func([iTy], iTy)),
    new Tuple('FusionStructMod_isOdd', new Func([iTy], bTy)),
    new Tuple('FusionStructMod_mapChain', new Func([arrI], arrI)),
    new Tuple('FusionStructMod_mapRangeChain', new Func([iTy], arrI)),
    new Tuple('FusionStructMod_filterOfMap', new Func([arrI], arrI)),
    new Tuple('FusionStructMod_sliceRevCat', new Func([arrI, arrI], arrI)),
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
  const idx = code.indexOf(`pub fn ${name}(`);
  assert.ok(idx >= 0, `expected ${name}`);
  const next = code.indexOf('\npub fn ', idx + 10);
  return next >= 0 ? code.slice(idx, next) : code.slice(idx);
}

test('Phase 9.5 fuses map>>>map>>>map, map(range)>>>map, filter<<<map and emits zero-wgpu try_native_* structural hooks', () => {
  const code = compileMod({ autoPar: true, autoGpu: true });
  // mapChain fuses 3 maps into ONE loop (only 1 mk_int32_array per fast arm, no nested __map_out allocations)
  const mc = fnSlice(code, 'FusionStructMod_mapChain');
  assert.match(mc, /__fuse_v_0/);
  assert.match(mc, /__fuse_v_1/);
  assert.match(mc, /FusionStructMod_f1/);
  assert.match(mc, /FusionStructMod_f2/);
  assert.match(mc, /FusionStructMod_f3/);

  // mapRangeChain fuses 3 maps directly onto range (single __mr_lo/__mr_hi loop)
  const mrc = fnSlice(code, 'FusionStructMod_mapRangeChain');
  assert.match(mrc, /__mr_lo/);
  assert.match(mrc, /__fuse_v_0/);
  assert.match(mrc, /__fuse_v_1/);

  // filterOfMap fuses filter(map(...)) into MapMaybe (__mm_out) with zero intermediate map array
  const fm = fnSlice(code, 'FusionStructMod_filterOfMap');
  assert.match(fm, /__mm_out/);
  assert.match(fm, /__fuse_fm_0/);
  assert.doesNotMatch(fm, /__map_out/);

  // sliceRevCat delegates to purust_core::purust_array_* (which invoke try_native_*) and NEVER references purust_gpu::
  const src = fnSlice(code, 'FusionStructMod_sliceRevCat');
  assert.match(src, /purust_core::purust_array_slice/);
  assert.match(src, /purust_core::purust_array_reverse/);
  assert.match(src, /purust_core::purust_array_concat_pair/);
  const prelude = codegenPreludeWithRenamesAndLayouts(emptyMap)(emptyMap)([]);
  assert.match(prelude, /try_native_slice/);
  assert.match(prelude, /try_native_reverse/);
  assert.match(prelude, /try_native_concat_pair/);
  assert.ok(!code.includes('purust_gpu::'), 'cheap module with structural ops must NOT emit any purust_gpu:: ref');
});

for (const threaded of [false, true]) {
  test(`Phase 9.5 generated Rust (${threaded ? 'Arc' : 'Rc'}) compiles and matches exact semantics`, () => {
    const code = compileMod({ autoPar: true, autoGpu: true, threaded });
    const rawPrelude = codegenPreludeWithRenamesAndLayouts(emptyMap)(emptyMap)([]);
    const preludeSrc = threaded ? threadedPrelude(rawPrelude) : rawPrelude;
    const bodyRust = (threaded ? threadedRust(code) : code)
      .replace(/^#!\[allow\(warnings\)\]\n?/gm, '')
      .replace(/^#!\[recursion_limit[^\n]*\n?/gm, '')
      .replace(/^use perceus_ptr::PerceusPtr;\n?/gm, '')
      .replace(/^use purust_core::\*;\n?/gm, '')
      .replace(/^use Purs_[^;]+;\n?/gm, '');

    const dir = mkdtempSync(join(tmpdir(), `purust-p95-${threaded ? 'arc' : 'rc'}-`));
    try {
      const mainRs = join(dir, 'main.rs');
      writeFileSync(mainRs, `
#![allow(warnings)]
${preludeSrc}
extern crate self as purust_core;
#[path = ${JSON.stringify(runtimePath)}]
mod perceus_ptr;
pub mod Purs_Data_Array {
    use crate::*;
    pub fn Data_Array_sliceImpl() -> Value {
        Value::Func3(Func3::Static(|s, e, xs| {
            let len = xs.array_len() as i64;
            let norm = |i: i64| if i < 0 { (len + i).max(0) } else { i.min(len) } as usize;
            let st = norm(s.unwrap_int());
            let en = norm(e.unwrap_int()).max(st);
            match IntItemsRef::from(&xs) {
                IntItemsRef::Ints32(v) => mk_int32_array(v[st..en].to_vec()),
                _ => mk_array(xs.array_iter().skip(st).take(en - st).collect()),
            }
        }))
    }
    pub fn Data_Array_reverse(xs: Value) -> Value {
        match IntItemsRef::from(&xs) {
            IntItemsRef::Ints32(v) => mk_int32_array(v.iter().rev().copied().collect()),
            _ => mk_array(xs.array_iter().rev().collect()),
        }
    }
}
pub mod Purs_Data_Semigroup {
    use crate::*;
    pub fn Data_Semigroup_concatArray(a: Value, b: Value) -> Value {
        let mut out: Vec<i32> = Vec::new();
        for x in a.array_iter() { out.push(x.unwrap_int() as i32); }
        for x in b.array_iter() { out.push(x.unwrap_int() as i32); }
        mk_int32_array(out)
    }
}
${bodyRust}
fn main() {
    let xs = mk_int32_array(vec![0, 1, 2, 3, 4, 5]);
    let mc = FusionStructMod_mapChain(xs.clone());
    let mrc = FusionStructMod_mapRangeChain(5);
    let exp: Vec<i32> = (0..=5).map(|x: i32| ((x * 3 + 1) ^ 17) + 9).collect();
    for i in 0..6 {
        assert_eq!(mc.array_get(i).unwrap_int() as i32, exp[i]);
        assert_eq!(mrc.array_get(i).unwrap_int() as i32, exp[i]);
    }
    let fm = FusionStructMod_filterOfMap(xs.clone());
    let exp_fm: Vec<i32> = (0..=5).map(|x: i32| x * 3 + 1).filter(|&y| (y & 1) == 1).collect();
    assert_eq!(fm.array_len(), exp_fm.len());
    for i in 0..exp_fm.len() {
        assert_eq!(fm.array_get(i).unwrap_int() as i32, exp_fm[i]);
    }
    let src = FusionStructMod_sliceRevCat(mk_int32_array(vec![10, 20, 30, 40, 50]), mk_int32_array(vec![99]));
    let exp_src = vec![40i32, 30, 20, 99];
    assert_eq!(src.array_len(), exp_src.len());
    for i in 0..exp_src.len() {
        assert_eq!(src.array_get(i).unwrap_int() as i32, exp_src[i]);
    }
    println!("PHASE95_OK");
}
`);
      const binPath = join(dir, 'test_bin');
      const rustcArgs = ['--edition=2021', mainRs, '-o', binPath];
      if (threaded) rustcArgs.push('--cfg', 'feature="threaded"');
      const r = spawnSync('rustc', rustcArgs, { encoding: 'utf8' });
      assert.equal(r.status, 0, r.stderr);
      const run = spawnSync(binPath, [], { encoding: 'utf8' });
      assert.equal(run.status, 0, run.stderr);
      assert.equal(run.stdout.trim(), 'PHASE95_OK');
    } finally {
      rmSync(dir, { recursive: true, force: true });
    }
  });
}
