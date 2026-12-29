// Regression test: partially applied `map` / `mapWithIndex` under AutoPar
// calling lifted local `LetRec` helpers (both zero-capture and capturing,
// across Int, String, and Record values) must expand `localDirectFns` captures
// instead of cloning the lifted helper name (`E0425`).
import assert from 'node:assert/strict';
import { mkdtempSync, writeFileSync, rmSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { spawnSync } from 'node:child_process';
import { fileURLToPath } from 'node:url';
import {
  codegenModuleWithAutoPar,
  codegenPrelude,
} from '../../output/Purust.CodeGen/index.js';
import { empty as emptyMap, fromFoldable as mapFromFoldable } from '../../output/Data.Map/index.js';
import { empty as emptySet, singleton as setSingleton } from '../../output/Data.Set/index.js';
import { foldableArray } from '../../output/Data.Foldable/index.js';
import { ordString } from '../../output/Data.Ord/index.js';
import { Just, Nothing } from '../../output/Data.Maybe/index.js';
import { Tuple } from '../../output/Data.Tuple/index.js';
import {
  Any, Array as ArrTy, Boolean as Bool, Func, Int, LitInt, LitRecord, LitString,
  Prop, Qualified, Record, Row, String as StrTy,
} from '../../output/PureScript.Backend.Optimizer.CoreFn/index.js';
import {
  Abs, Accessor, App, Branch, GetProp, LetRec, Lit, Local,
  Op2, OpAdd, OpEq, OpIntNum, OpIntOrd, OpStringAppend, OpSubtract,
  Pair, PrimOp, Typed, Var,
} from '../../output/PureScript.Backend.Optimizer.Syntax/index.js';
import { threadedPrelude, threadedRust } from '../../src/Purust/Threading.js';

const runtimePath = fileURLToPath(new URL('../../runtime/perceus_ptr/src/lib.rs', import.meta.url));
const M = 'AutoParPartialLocalFn';
const iTy = Int.value;
const sTy = StrTy.value;
const bTy = Bool.value;
const anyTy = Any.value;
const arrI = new ArrTy(iTy);
const arrS = new ArrTy(sTy);
const recTy = new Record(new Row([new Tuple('k', sTy), new Tuple('n', iTy)], Nothing.value));
const arrRec = new ArrTy(recTy);

const q = (name, mod = M) => new Qualified(mod === null ? Nothing.value : new Just(mod), name);
const typed = (t, e) => new Typed(t, e);
const p = (name, lvl) => new Tuple(new Just(name), lvl);
const loc = (t, name, lvl) => typed(t, new Local(new Just(name), lvl));
const litI = n => typed(iTy, new Lit(new LitInt(n)));
const litS = s => typed(sTy, new Lit(new LitString(s)));
const binI = (op, a, b) => typed(iTy, new PrimOp(new Op2(new OpIntNum(op), a, b)));
const eqI = (a, b) => typed(bTy, new PrimOp(new Op2(new OpIntOrd(OpEq.value), a, b)));
const catS = (a, b) => typed(sTy, new PrimOp(new Op2(OpStringAppend.value, a, b)));
const getProp = (fTy, base, k) => typed(fTy, new Accessor(base, new GetProp(k)));
const call = (fnExpr, args, retTy) => typed(retTy, new App(fnExpr, args));
const modVar = (mod, name, ty) => typed(ty, new Var(q(name, mod)));

const arrayMapTy = new Func([new Func([anyTy], anyTy), new ArrTy(anyTy)], new ArrTy(anyTy));
const mapIdxTy = new Func([new Func([iTy, anyTy], anyTy), new ArrTy(anyTy)], new ArrTy(anyTy));
const arrayMapVar = modVar('Data.Functor', 'arrayMap', arrayMapTy);
const mapIdxVar = modVar('Data.FunctorWithIndex', 'mapWithIndexArray', mapIdxTy);

// 1. Zero-capture lifted LetRec helper called inside partially applied `arrayMap` (Int)
const mkZeroCapIntMapper = typed(new Func([iTy], new Func([arrI], arrI)), new Abs([p('dummy', 0)],
  typed(new Func([arrI], arrI), new LetRec(1, [
    new Tuple('sumDown', typed(new Func([iTy, iTy], iTy), new Abs([p('k', 2), p('acc', 3)],
      typed(iTy, new Branch([new Pair(eqI(loc(iTy, 'k', 2), litI(0)), loc(iTy, 'acc', 3))],
        call(loc(new Func([iTy, iTy], iTy), 'sumDown', 1), [
          binI(OpSubtract.value, loc(iTy, 'k', 2), litI(1)),
          binI(OpAdd.value, loc(iTy, 'acc', 3), loc(iTy, 'k', 2)),
        ], iTy))))))
  ],
  call(arrayMapVar, [
    typed(new Func([iTy], iTy), new Abs([p('x', 4)],
      call(loc(new Func([iTy, iTy], iTy), 'sumDown', 1), [loc(iTy, 'x', 4), litI(0)], iTy)))
  ], new Func([arrI], arrI))))));

// 2. Capturing lifted LetRec helper called inside partially applied `arrayMap` (String + Record)
const mkCapStrMapper = typed(new Func([sTy], new Func([arrS], arrS)), new Abs([p('tag', 10)],
  typed(new Func([arrS], arrS), new LetRec(11, [
    new Tuple('repeatTag', typed(new Func([iTy, sTy], sTy), new Abs([p('n', 12), p('cur', 13)],
      typed(sTy, new Branch([new Pair(eqI(loc(iTy, 'n', 12), litI(0)), loc(sTy, 'cur', 13))],
        call(loc(new Func([iTy, sTy], sTy), 'repeatTag', 11), [
          binI(OpSubtract.value, loc(iTy, 'n', 12), litI(1)),
          catS(loc(sTy, 'tag', 10), loc(sTy, 'cur', 13)),
        ], sTy))))))
  ],
  call(arrayMapVar, [
    typed(new Func([sTy], sTy), new Abs([p('s', 14)],
      call(loc(new Func([iTy, sTy], sTy), 'repeatTag', 11), [litI(2), loc(sTy, 's', 14)], sTy)))
  ], new Func([arrS], arrS))))));

// 3. Zero-capture lifted LetRec helper called inside partially applied `mapWithIndexArray` (Record)
const mkZeroCapRecIdxMapper = typed(new Func([iTy], new Func([arrRec], arrRec)), new Abs([p('unused', 20)],
  typed(new Func([arrRec], arrRec), new LetRec(21, [
    new Tuple('bump', typed(new Func([iTy, iTy], iTy), new Abs([p('rem', 22), p('v', 23)],
      typed(iTy, new Branch([new Pair(eqI(loc(iTy, 'rem', 22), litI(0)), loc(iTy, 'v', 23))],
        call(loc(new Func([iTy, iTy], iTy), 'bump', 21), [
          binI(OpSubtract.value, loc(iTy, 'rem', 22), litI(1)),
          binI(OpAdd.value, loc(iTy, 'v', 23), litI(1)),
        ], iTy))))))
  ],
  call(mapIdxVar, [
    typed(new Func([iTy, recTy], recTy), new Abs([p('idx', 24), p('r', 25)],
      typed(recTy, new Lit(new LitRecord([
        new Prop('k', catS(getProp(sTy, loc(recTy, 'r', 25), 'k'), litS('!'))),
        new Prop('n', call(loc(new Func([iTy, iTy], iTy), 'bump', 21), [
          loc(iTy, 'idx', 24),
          getProp(iTy, loc(recTy, 'r', 25), 'n'),
        ], iTy)),
      ])))))
  ], new Func([arrRec], arrRec))))));

const arities = mapFromFoldable(ordString)(foldableArray)([
  new Tuple('Data_Functor_arrayMap', arrayMapTy),
  new Tuple('Data_FunctorWithIndex_mapWithIndexArray', mapIdxTy),
  new Tuple(`${M}_mkZeroCapIntMapper`, new Func([iTy], new Func([arrI], arrI))),
  new Tuple(`${M}_mkCapStrMapper`, new Func([sTy], new Func([arrS], arrS))),
  new Tuple(`${M}_mkZeroCapRecIdxMapper`, new Func([iTy], new Func([arrRec], arrRec))),
]);

const mod = {
  name: M,
  bindings: [{
    recursive: false,
    bindings: [
      new Tuple('mkZeroCapIntMapper', mkZeroCapIntMapper),
      new Tuple('mkCapStrMapper', mkCapStrMapper),
      new Tuple('mkZeroCapRecIdxMapper', mkZeroCapRecIdxMapper),
    ],
  }],
};

const dir = mkdtempSync(join(tmpdir(), 'purust-autopar-partial-local-fn-'));
try {
  for (const threaded of [false, true]) {
    const options = {
      threaded,
      moduleValues: emptySet,
      moduleExports: emptySet,
      fieldRenames: emptyMap,
      knownRecordShapes: emptySet,
      jsonSchemas: false,
      jsonLayouts: false,
      jsonArrays: false,
      uncurriedFns: emptySet,
      externalStrBorrowFns: emptyMap,
    };
    const generated = codegenModuleWithAutoPar(false)(true)(emptySet)(emptyMap)(emptyMap)(emptyMap)(options)(emptyMap)(arities)(emptyMap)({ name: M, dataDecls: [], classDecls: [] })(mod);
    assert.ok(!generated.includes('__pmap_cap_purs_local_1 '), `Should not capture zero-capture lifted fn purs_local_1:\n${generated}`);
    assert.ok(!generated.includes('__pmap_cap_purs_local_11'), `Should not capture lifted fn purs_local_11:\n${generated}`);
    assert.ok(!generated.includes('__pmap_cap_purs_local_21'), `Should not capture zero-capture lifted fn purs_local_21:\n${generated}`);
    assert.ok(generated.includes('__pmap_cap_purs_local_10'), `Should capture outer variable purs_local_10 referenced by purs_local_11:\n${generated}`);

    const prelude = codegenPrelude(setSingleton('k,n'));
    const harness = `
fn main() {
    let f_int = AutoParPartialLocalFn_mkZeroCapIntMapper(0);
    let ints = mk_int_array(vec![0_i64, 1, 3, 5]);
    let out_int = f_int.invoke(ints);
    let got_int: Vec<i64> = out_int.array_iter().map(|v| v.into_int()).collect();
    assert_eq!(got_int, vec![0, 1, 6, 15]);

    let f_str = AutoParPartialLocalFn_mkCapStrMapper(PursString::from_static("x:"));
    let strs = mk_array(vec![Value::SharedString(PursString::from_static("a")), Value::SharedString(PursString::from_static("b"))]);
    let out_str = f_str.invoke(strs);
    let got_str: Vec<String> = out_str.array_iter().map(|v| v.into_purs_string().as_str().to_string()).collect();
    assert_eq!(got_str, vec!["x:x:a".to_string(), "x:x:b".to_string()]);

    let f_rec = AutoParPartialLocalFn_mkZeroCapRecIdxMapper(0);
    let mk_rec = |k: &'static str, n: i64| -> Value {
        Record_k_n::into_value(Record_k_n {
            k: Some(Value::SharedString(PursString::from_static(k))),
            n: Some(mk_int(n)),
            ..Default::default()
        })
    };
    let recs = mk_array(vec![mk_rec("a", 10), mk_rec("b", 20), mk_rec("c", 30)]);
    let out_rec = f_rec.invoke(recs);
    let got_rec: Vec<(String, i64)> = out_rec.array_iter().map(|v| {
        (v.get_k().into_purs_string().as_str().to_string(), v.get_n().into_int())
    }).collect();
    assert_eq!(got_rec, vec![("a!".to_string(), 10), ("b!".to_string(), 21), ("c!".to_string(), 32)]);
}
`;
    const rsPath = join(dir, threaded ? 'arc.rs' : 'rc.rs');
    const binPath = rsPath + '.bin';
    const src = `${threaded ? threadedPrelude(prelude) : prelude}
extern crate self as purust_core;
#[path = ${JSON.stringify(runtimePath)}] mod perceus_ptr;
${threaded ? threadedRust(generated + harness) : generated + harness}`;
    writeFileSync(rsPath, src);
    for (const [cmd, args] of [
      ['rustc', ['--edition=2021', '-Awarnings', ...(threaded ? ['--cfg', 'feature="threaded"'] : []), rsPath, '-o', binPath]],
      [binPath, []],
    ]) {
      const r = spawnSync(cmd, args, { encoding: 'utf8', timeout: 30000 });
      assert.equal(r.status, 0, `${cmd} failed (threaded=${threaded}):\n${r.stderr}\n${r.stdout}`);
    }
  }
  console.log('AutoPar partial map/mapWithIndex expands lifted localDirectFns captures cleanly in Rc/Arc.');
} finally {
  rmSync(dir, { recursive: true, force: true });
}
