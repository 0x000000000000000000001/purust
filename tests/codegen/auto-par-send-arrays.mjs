// Multi-type regression tests for:
// 1. Array.bind over Data.Array.range (ascending, descending, nested 2D ranges with pre-allocated capacity)
// 2. Inter-module pure CAFs (thread_local! in Rc mode) + fixpoint helper chains
// 3. Rc-mode RoSendPtr parallel map over Array (Array Int), Array (Array Number) (IEEE-754 NaN/-0.0/+-Inf),
//    and Array String, including empty inner arrays and bit-exact parity (1c === Nc) in Rc & Arc.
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
import { computeModuleRoutingExports } from '../../output/Purust.CodeGen.Array.AutoPar/index.js';
import { empty as emptyMap, fromFoldable as mapFromFoldable } from '../../output/Data.Map/index.js';
import { empty as emptySet, fromFoldable as setFromFoldable } from '../../output/Data.Set/index.js';
import { foldableArray } from '../../output/Data.Foldable/index.js';
import { ordString } from '../../output/Data.Ord/index.js';
import { Just, Nothing } from '../../output/Data.Maybe/index.js';
import { Tuple } from '../../output/Data.Tuple/index.js';
import {
  Ann, Any, Array as ArrTy, Func, Int, LitArray, LitInt, LitNumber, LitString,
  Number as NumTy, Qualified, String as StrTy,
} from '../../output/PureScript.Backend.Optimizer.CoreFn/index.js';
import {
  Abs, App, Lit, Local, Op2, OpAdd, OpIntBitXor, OpIntNum, OpMultiply, OpNumberNum,
  OpStringAppend, PrimOp, Typed, Var,
} from '../../output/PureScript.Backend.Optimizer.Syntax/index.js';
import { threadedPrelude, threadedRust } from '../../src/Purust/Threading.js';

const runtimePath = fileURLToPath(new URL('../../runtime/perceus_ptr/src/lib.rs', import.meta.url));

const iTy = Int.value;
const nTy = NumTy.value;
const sTy = StrTy.value;
const anyTy = Any.value;
const arrI = new ArrTy(iTy);
const arrN = new ArrTy(nTy);
const arrS = new ArrTy(sTy);
const arrArrI = new ArrTy(arrI);
const arrArrN = new ArrTy(arrN);

const q = (name, mod) => new Qualified(mod === null ? Nothing.value : new Just(mod), name);
const typed = (t, e) => new Typed(t, e);
const p = (name, lvl) => new Tuple(new Just(name), lvl);
const loc = (t, name, lvl) => typed(t, new Local(new Just(name), lvl));
const litI = n => typed(iTy, new Lit(new LitInt(n)));
const litN = n => typed(nTy, new Lit(new LitNumber(n)));
const litS = s => typed(sTy, new Lit(new LitString(s)));
const binI = (op, a, b) => typed(iTy, new PrimOp(new Op2(new OpIntNum(op), a, b)));
const bitI = (op, a, b) => typed(iTy, new PrimOp(new Op2(op, a, b)));
const binN = (op, a, b) => typed(nTy, new PrimOp(new Op2(new OpNumberNum(op), a, b)));
const catS = (a, b) => typed(sTy, new PrimOp(new Op2(OpStringAppend.value, a, b)));
const call = (fnExpr, args, retTy) => typed(retTy, new App(fnExpr, args));
const modVar = (mod, name, ty) => typed(ty, new Var(q(name, mod)));

const arrayRange = (lo, hi) =>
  call(modVar('Data.Array', 'range', new Func([iTy, iTy], arrI)), [lo, hi], arrI);
const arrayBind = (arr, fn, outArrTy) =>
  call(modVar('Control.Bind', 'arrayBind', anyTy), [arr, fn], outArrTy);
const arrayMap = (fn, arr, outArrTy) =>
  call(modVar('Data.Functor', 'arrayMap', anyTy), [fn, arr], outArrTy);
const arrayFoldl = (fn, init, arr, retTy) =>
  call(modVar('Data.Foldable', 'foldlArray', anyTy), [fn, init, arr], retTy);

const emptySpan = { start: { line: 1, column: 1 }, end: { line: 1, column: 1 } };
const mkCoreFnMod = name => ({
  name,
  imports: [],
  exports: [],
  reExports: emptyMap,
  foreign: emptyMap,
  decls: [],
  dataDecls: [],
  classDecls: [],
  comments: [],
  path: `${name}.purs`,
  span: emptySpan,
});

// Pure helper module with a non-scalar CAF (`lut :: Array Int`) and forward-referenced helpers.
function buildLibMod() {
  // lut = [7, 13, 29, 43]
  const lutExpr = typed(arrI, new Lit(new LitArray([litI(7), litI(13), litI(29), litI(43)])));

  // transformInts :: Array Int -> Array Int  (references `mixByte` defined BELOW it + `lut` CAF!)
  const tiBody = typed(
    new Func([arrI], arrI),
    new Abs([p('xs', 0)],
      arrayMap(
        typed(new Func([iTy], iTy), new Abs([p('x', 1)],
          call(modVar('SendLib', 'mixByte', new Func([iTy], iTy)), [loc(iTy, 'x', 1)], iTy))),
        loc(arrI, 'xs', 0),
        arrI,
      )),
  );

  // mixByte :: Int -> Int (heavy loop via foldl over range 0..31 using `lut` CAF)
  const mbBody = typed(
    new Func([iTy], iTy),
    new Abs([p('x', 0)],
      arrayFoldl(
        typed(new Func([iTy, iTy], iTy), new Abs([p('acc', 1), p('k', 2)],
          bitI(OpIntBitXor.value,
            binI(OpAdd.value, binI(OpMultiply.value, loc(iTy, 'acc', 1), litI(31)), loc(iTy, 'k', 2)),
            call(modVar('Data.Array', 'length', new Func([arrI], iTy)), [modVar('SendLib', 'lut', arrI)], iTy),
          ))),
        loc(iTy, 'x', 0),
        arrayRange(litI(0), litI(31)),
        iTy,
      )),
  );

  // transformNums :: Array Number -> Array Number (preserves IEEE-754 NaN / -0.0 / +-Inf)
  const tnBody = typed(
    new Func([arrN], arrN),
    new Abs([p('xs', 0)],
      arrayMap(
        typed(new Func([nTy], nTy), new Abs([p('x', 1)],
          binN(OpAdd.value, loc(nTy, 'x', 1), litN(0.0)))),
        loc(arrN, 'xs', 0),
        arrN,
      )),
  );

  // transformStr :: String -> String (calls heavy mixByte so ops >= 32)
  const tsBody = typed(
    new Func([sTy], sTy),
    new Abs([p('s', 0)],
      catS(loc(sTy, 's', 0),
        catS(litS(':'),
          call(modVar('Data.Show', 'showIntImpl', new Func([iTy], sTy)),
            [call(modVar('SendLib', 'mixByte', new Func([iTy], iTy)),
              [call(modVar('Data.String.CodeUnits', 'length', new Func([sTy], iTy)), [loc(sTy, 's', 0)], iTy)], iTy)],
            sTy)))),
  );

  return {
    name: 'SendLib',
    comments: [],
    imports: emptySet,
    exports: setFromFoldable(foldableArray)(ordString)(['lut', 'transformInts', 'mixByte', 'transformNums', 'transformStr']),
    reExports: emptyMap,
    foreign: emptyMap,
    dataTypes: emptyMap,
    dataDecls: [],
    classDecls: [],
    implementations: emptyMap,
    directives: emptyMap,
    bindings: [
      { recursive: false, bindings: [new Tuple('transformInts', tiBody)] },
      { recursive: false, bindings: [new Tuple('lut', lutExpr)] },
      { recursive: false, bindings: [new Tuple('mixByte', mbBody)] },
      { recursive: false, bindings: [new Tuple('transformNums', tnBody)] },
      { recursive: false, bindings: [new Tuple('transformStr', tsBody)] },
    ],
  };
}

function buildMainMod() {
  // nestedRange2D :: Int -> Array Int  (do y <- range 0 3; x <- range 2 0; pure (y * 10 + x + bias))
  const nested2D = typed(
    new Func([iTy], arrI),
    new Abs([p('bias', 0)],
      arrayBind(
        arrayRange(litI(0), litI(3)),
        typed(new Func([iTy], arrI), new Abs([p('y', 1)],
          arrayBind(
            arrayRange(litI(2), litI(0)),
            typed(new Func([iTy], arrI), new Abs([p('x', 2)],
              typed(arrI, new Lit(new LitArray([
                binI(OpAdd.value, binI(OpAdd.value, binI(OpMultiply.value, loc(iTy, 'y', 1), litI(10)), loc(iTy, 'x', 2)), loc(iTy, 'bias', 0)),
              ]))))),
            arrI,
          ))),
        arrI,
      )),
  );

  // mapIntArrays :: Array (Array Int) -> Array (Array Int)
  const mapIntArrays = typed(
    new Func([arrArrI], arrArrI),
    new Abs([p('xss', 0)],
      arrayMap(
        typed(new Func([arrI], arrI), new Abs([p('xs', 1)],
          call(modVar('SendLib', 'transformInts', new Func([arrI], arrI)), [loc(arrI, 'xs', 1)], arrI))),
        loc(arrArrI, 'xss', 0),
        arrArrI,
      )),
  );

  // mapNumArrays :: Array (Array Number) -> Array (Array Number)
  const mapNumArrays = typed(
    new Func([arrArrN], arrArrN),
    new Abs([p('xss', 0)],
      arrayMap(
        typed(new Func([arrN], arrN), new Abs([p('xs', 1)],
          call(modVar('SendLib', 'transformNums', new Func([arrN], arrN)), [loc(arrN, 'xs', 1)], arrN))),
        loc(arrArrN, 'xss', 0),
        arrArrN,
      )),
  );

  // mapStrings :: Array String -> Array String
  const mapStrings = typed(
    new Func([arrS], arrS),
    new Abs([p('ss', 0)],
      arrayMap(
        typed(new Func([sTy], sTy), new Abs([p('s', 1)],
          call(modVar('SendLib', 'transformStr', new Func([sTy], sTy)), [loc(sTy, 's', 1)], sTy))),
        loc(arrS, 'ss', 0),
        arrS,
      )),
  );

  return {
    name: 'SendMain',
    comments: [],
    imports: emptySet,
    exports: setFromFoldable(foldableArray)(ordString)(['nestedRange2D', 'mapIntArrays', 'mapNumArrays', 'mapStrings']),
    reExports: emptyMap,
    foreign: emptyMap,
    dataTypes: emptyMap,
    dataDecls: [],
    classDecls: [],
    implementations: emptyMap,
    directives: emptyMap,
    bindings: [
      { recursive: false, bindings: [new Tuple('nestedRange2D', nested2D)] },
      { recursive: false, bindings: [new Tuple('mapIntArrays', mapIntArrays)] },
      { recursive: false, bindings: [new Tuple('mapNumArrays', mapNumArrays)] },
      { recursive: false, bindings: [new Tuple('mapStrings', mapStrings)] },
    ],
  };
}

function buildArities() {
  return mapFromFoldable(ordString)(foldableArray)([
    new Tuple('Data_Array_range', new Func([iTy, iTy], arrI)),
    new Tuple('Data_Array_length', new Func([arrI], iTy)),
    new Tuple('Data_Show_showIntImpl', new Func([iTy], sTy)),
    new Tuple('Data_String_CodeUnits_length', new Func([sTy], iTy)),
    new Tuple('SendLib_lut', arrI),
    new Tuple('SendLib_transformInts', new Func([arrI], arrI)),
    new Tuple('SendLib_mixByte', new Func([iTy], iTy)),
    new Tuple('SendLib_transformNums', new Func([arrN], arrN)),
    new Tuple('SendLib_transformStr', new Func([sTy], sTy)),
    new Tuple('SendMain_nestedRange2D', new Func([iTy], arrI)),
    new Tuple('SendMain_mapIntArrays', new Func([arrArrI], arrArrI)),
    new Tuple('SendMain_mapNumArrays', new Func([arrArrN], arrArrN)),
    new Tuple('SendMain_mapStrings', new Func([arrS], arrS)),
  ]);
}

function emitBoth(threaded) {
  const arities = buildArities();
  const libMod = buildLibMod();
  const mainMod = buildMainMod();
  const libCoreFn = mkCoreFnMod('SendLib');
  const mainCoreFn = mkCoreFnMod('SendMain');
  const libExports = computeModuleRoutingExports(emptyMap)(arities)(emptyMap)(libCoreFn)(libMod);
  const mkCfg = (exportsArr) => ({
    threaded,
    moduleValues: emptyMap,
    moduleExports: setFromFoldable(foldableArray)(ordString)(exportsArr),
    fieldRenames: emptyMap,
    knownRecordShapes: emptySet,
    jsonSchemas: false,
    jsonLayouts: false,
    jsonArrays: false,
    uncurriedFns: emptySet,
    externalStrBorrowFns: emptyMap,
  });
  const libRsRaw = codegenModuleWithCrossRouting({ externalPureFns: emptyMap, externalGpuMods: emptyMap, externalStringInto: emptyMap, externalStrBuilderWorkers: emptyMap, externalValBorrow: emptyMap, explainRouting: false })(false)(true)(false)(emptySet)(emptyMap)(emptyMap)(emptyMap)(mkCfg(['lut', 'transformInts', 'mixByte', 'transformNums', 'transformStr']))(emptySet)(arities)(emptyMap)(libCoreFn)(libMod);
  const mainRsRaw = codegenModuleWithCrossRouting({ externalPureFns: libExports.pureFns, externalGpuMods: emptyMap, externalStringInto: emptyMap, externalStrBuilderWorkers: emptyMap, externalValBorrow: emptyMap, explainRouting: false })(false)(true)(false)(emptySet)(emptyMap)(emptyMap)(emptyMap)(mkCfg(['nestedRange2D', 'mapIntArrays', 'mapNumArrays', 'mapStrings']))(emptySet)(arities)(emptyMap)(mainCoreFn)(mainMod);
  const libRs = threaded ? threadedRust(libRsRaw) : libRsRaw;
  const mainRs = threaded ? threadedRust(mainRsRaw) : mainRsRaw;
  return { libExports, libRs, mainRs };
}

test('structural codegen: Array.bind range fusion + cross-module pure CAFs + Rc RoSendPtr map', () => {
  const { libExports, mainRs } = emitBoth(false);
  // 1. Array.bind over Data.Array.range eliminates range allocation & pre-allocates capacity 4*3=12
  assert.doesNotMatch(mainRs, /Data_Array_rangeImpl/, 'nested Array.bind(range) must not allocate range arrays');
  assert.match(mainRs, /with_capacity\(12\)/, 'nested constant 4x3 range bind must pre-allocate capacity 12');

  // 2. Cross-module fixpoint + thread_local CAF purity recognized SendLib_transformInts/Nums/Str
  assert.ok(libExports.pureFns.constructor.name !== 'Leaf', 'SendLib exports pureFns');
  assert.match(mainRs, /RoSendPtr/, 'Rc mapIntArrays/mapNumArrays/mapStrings must use RoSendPtr');
  assert.match(mainRs, /purust_array_into_int32_vec/, 'Rc mapIntArrays moves output Vec<i32> via Rc::try_unwrap');
  assert.match(mainRs, /purust_array_into_number_vec/, 'Rc mapNumArrays moves output Vec<f64> via Rc::try_unwrap');
  assert.match(mainRs, /par_map_slice/, 'Rc parallel map emitted');
});

for (const threaded of [false, true]) {
  const mode = threaded ? 'Arc' : 'Rc';
  test(`execute & verify bit-exact parity (${mode}): nested range bind + parallel Array(Array Int/Number/String) + IEEE-754`, () => {
    const { libRs, mainRs } = emitBoth(threaded);
    const basePrelude = codegenPreludeWithRenamesAndLayouts(emptySet)(emptyMap)([]);
    const prelude = threaded ? threadedPrelude(basePrelude) : basePrelude;
    const cleanMod = s => s.replace(/^#!\[.*?\]\s*\n/gm, '').replace(/^use purust_core::\*;\s*\n/gm, '').replace(/^use perceus_ptr::PerceusPtr;\s*\n/gm, '');

    const src = `${prelude}
extern crate self as purust_core;
#[path = ${JSON.stringify(runtimePath)}]
mod perceus_ptr;

#[allow(non_snake_case)]
pub fn Data_Array_length(xs: UnknownType) -> i64 { xs.array_len() as i64 }
#[allow(non_snake_case)]
pub fn Data_Show_showIntImpl(n: i64) -> PursString { PursString::from(n.to_string()) }
#[allow(non_snake_case)]
pub fn Data_String_CodeUnits_length(s: PursString) -> i64 { s.cu_len() }

${cleanMod(libRs).replace(/Purs_Data_Array::/g, 'crate::').replace(/Purs_Data_Show::/g, 'crate::').replace(/Purs_Data_String_CodeUnits::/g, 'crate::')}
${cleanMod(mainRs).replace(/Purs_SendLib::/g, 'crate::').replace(/Purs_Data_Array::/g, 'crate::')}

fn main() {
    // 1. Nested ascending + descending range bind
    let grid = SendMain_nestedRange2D(5);
    let expected = [7, 6, 5, 17, 16, 15, 27, 26, 25, 37, 36, 35];
    assert_eq!(grid.array_len(), expected.len());
    for (i, &e) in expected.iter().enumerate() {
        assert_eq!(grid.array_get(i).unwrap_int(), e, "grid mismatch at {}", i);
    }

    // 2. Parallel Array (Array Int) including empty inner arrays
    let n_int = 4096usize;
    let mut in_ints = Vec::with_capacity(n_int);
    for i in 0..n_int {
        if i % 37 == 0 {
            in_ints.push(empty_array());
        } else {
            in_ints.push(mk_int32_array(vec![i as i32, (i * 7) as i32, -((i as i32) + 3)]));
        }
    }
    let out_ints = SendMain_mapIntArrays(mk_array(in_ints.clone()));
    assert_eq!(out_ints.array_len(), n_int);
    let mut int_hash: i64 = 0;
    for i in 0..n_int {
        let got = out_ints.array_get(i);
        let exp = SendLib_transformInts(in_ints[i].clone());
        assert_eq!(got.array_len(), exp.array_len(), "int len mismatch at {}", i);
        for j in 0..exp.array_len() {
            let gv = got.array_get(j).unwrap_int();
            let ev = exp.array_get(j).unwrap_int();
            assert_eq!(gv, ev, "int elem mismatch at ({},{})", i, j);
            int_hash = int_hash.wrapping_mul(31).wrapping_add(gv);
        }
    }

    // 3. Parallel Array (Array Number) with IEEE-754 NaN, -0.0, +0.0, +Inf, -Inf + empty
    let n_num = 512usize;
    let mut in_nums = Vec::with_capacity(n_num);
    for i in 0..n_num {
        if i % 41 == 0 {
            in_nums.push(empty_array());
        } else {
            let v = match i % 5 {
                0 => f64::NAN,
                1 => -0.0_f64,
                2 => f64::INFINITY,
                3 => f64::NEG_INFINITY,
                _ => (i as f64) * 0.25 - 10.5,
            };
            in_nums.push(mk_number_array(vec![v, (i as f64) * 0.5]));
        }
    }
    let out_nums = SendMain_mapNumArrays(mk_array(in_nums.clone()));
    assert_eq!(out_nums.array_len(), n_num);
    for i in 0..n_num {
        let got = out_nums.array_get(i);
        let exp = SendLib_transformNums(in_nums[i].clone());
        assert_eq!(got.array_len(), exp.array_len());
        for j in 0..exp.array_len() {
            let gb = got.array_get(j).unwrap_number().to_bits();
            let eb = exp.array_get(j).unwrap_number().to_bits();
            if exp.array_get(j).unwrap_number().is_nan() {
                assert!(got.array_get(j).unwrap_number().is_nan());
            } else {
                assert_eq!(gb, eb, "IEEE-754 bit mismatch at ({},{})", i, j);
            }
        }
    }

    // 4. Parallel Array String
    let n_str = 4096usize;
    let in_strs: Vec<UnknownType> = (0..n_str).map(|i| Value::String(format!("item_{}", i))).collect();
    let out_strs = SendMain_mapStrings(mk_array(in_strs.clone()));
    assert_eq!(out_strs.array_len(), n_str);
    for i in 0..n_str {
        let gs = out_strs.array_get(i).as_str().unwrap().to_owned();
        let es = SendLib_transformStr(PursString::from_str_slice(in_strs[i].as_str().unwrap())).as_str().to_owned();
        assert_eq!(gs, es, "str mismatch at {}", i);
    }

    println!("OK|{}", int_hash);
}
`;
    const dir = mkdtempSync(join(tmpdir(), `purust-send-arr-${mode}-`));
    try {
      const rsPath = join(dir, 'main.rs');
      const binPath = join(dir, 'main');
      writeFileSync(rsPath, src, 'utf8');
      const rustcArgs = ['--edition=2021', '-O', ...(threaded ? ['--cfg', 'feature="threaded"'] : []), rsPath, '-o', binPath];
      const comp = spawnSync('rustc', rustcArgs, { encoding: 'utf8' });
      assert.equal(comp.status, 0, `rustc failed (${mode}):\n${comp.stderr}`);

      const run1c = spawnSync(binPath, [], { env: { ...process.env, PURUST_NO_AUTO_PAR: '1' }, encoding: 'utf8' });
      assert.equal(run1c.status, 0, `1c failed (${mode}): ${run1c.stderr}`);

      const runPar = spawnSync(binPath, [], { env: { ...process.env, PURUST_ROUTE_TRACE: '1' }, encoding: 'utf8' });
      assert.equal(runPar.status, 0, `par failed (${mode}): ${runPar.stderr}`);
      assert.equal(runPar.stdout.trim(), run1c.stdout.trim(), `1c !== par (${mode})`);
      assert.match(runPar.stderr, /\[purust-route\] tier=cpu-par op=map len=4096/, `must dispatch parallel map (${mode})`);
    } finally {
      rmSync(dir, { recursive: true, force: true });
    }
  });
}
