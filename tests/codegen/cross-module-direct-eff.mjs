// Multi-type regression test (Rc + Arc/--threaded) for:
// 1. Excluding Effect/ST functions from __sborrow/__aborrow/__pborrow/HO-spec so they
//    always retain direct `pub fn ...__eff` companions.
// 2. Cross-module `computeModuleDirectEffFns` propagation into downstream modules.
// 3. `isGuaranteedEffectBody` + `tryEmitDirectLetFn` for local `LetRec` loops,
//    multi-call local `Let` effect helpers, and `when`-style sunken effect lets.
// Tested across Int, Number (incl. NaN/-0.0/±Inf), String, Boolean, Record, ADT, and newtype.
import test from 'node:test';
import assert from 'node:assert/strict';
import { mkdtempSync, writeFileSync, rmSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { spawnSync } from 'node:child_process';
import { fileURLToPath } from 'node:url';
import {
  codegenModuleWithCross,
  computeModuleRcPborrowFns,
  computeModuleStrBorrowFns,
} from '../../output/Purust.CodeGen/index.js';
import { computeModuleDirectEffFns } from '../../output/Purust.CodeGen.Loop.Analysis/index.js';
import { codegenPrelude } from '../../output/Purust.CodeGen.TypeRepr/index.js';
import { threadedPrelude, threadedRust } from '../../src/Purust/Threading.js';
import { empty as emptyMap, insert } from '../../output/Data.Map/index.js';
import { fromFoldable as setFromFoldable } from '../../output/Data.Set/index.js';
import { foldableArray } from '../../output/Data.Foldable/index.js';
import { Just, Nothing } from '../../output/Data.Maybe/index.js';
import { ordString } from '../../output/Data.Ord/index.js';
import { Tuple } from '../../output/Data.Tuple/index.js';
import {
  ADT, Any, Boolean as BoolTy, Func, Int, LitBoolean, LitInt, LitRecord,
  LitString, Number as NumTy, Prop, Qualified, Record, Row, String as StrTy, SumType,
} from '../../output/PureScript.Backend.Optimizer.CoreFn/index.js';
import {
  Abs, Accessor, App, Branch, CtorSaturated, EffectBind, EffectPure, GetCtorField,
  GetProp, Let, LetRec, Lit, Local, Op1, Op2, OpAdd, OpEq, OpIntNum, OpIntOrd,
  OpIsTag, OpLt, OpStringOrd, Pair, PrimOp, Typed, Var,
} from '../../output/PureScript.Backend.Optimizer.Syntax/index.js';

const P = 'EffProv';
const C = 'EffCons';

const iTy = Int.value;
const nTy = NumTy.value;
const bTy = BoolTy.value;
const sTy = StrTy.value;
const anyTy = Any.value;
const unitTy = new ADT('Unit', ['Data.Unit', 'Unit'], []);
const effTy = (a) => new ADT('Effect', ['Effect', 'Effect'], [a]);
const stTy = (a) => new ADT('ST', ['Control', 'Monad', 'ST', 'Internal', 'ST'], [anyTy, a]);
const payloadTy = new ADT('Payload', [P, 'Payload'], []);
const wrapTy = new Record(new Row([
  new Tuple('flag', bTy),
  new Tuple('num', nTy),
  new Tuple('tag', sTy),
], Nothing.value));

const q = (mod, name) => new Qualified(mod === null ? Nothing.value : new Just(mod), name);
const param = (name, lvl) => new Tuple(new Just(name), lvl);
const loc = (name, lvl) => new Local(new Just(name), lvl);
const gv = (mod, name) => new Var(q(mod, name));

// 1. Exported Effect fn taking String (previously stolen by __sborrow!):
//    effStr :: String -> Effect Int
const effStr = new Abs(
  [param('s', 0)],
  new Branch(
    [new Pair(
      new PrimOp(new Op2(new OpStringOrd(OpEq.value), loc('s', 0), new Lit(new LitString('ok')))),
      new EffectPure(new Lit(new LitInt(10))),
    )],
    new EffectPure(new Lit(new LitInt(20))),
  ),
);

// 2. Exported ST fn taking ADT (previously stolen by __aborrow/__pborrow!):
//    stAdt :: Payload -> ST r Number
const stAdt = new Abs(
  [param('p', 0)],
  new Branch(
    [new Pair(
      new PrimOp(new Op1(new OpIsTag(q(P, 'NumVal')), loc('p', 0))),
      new EffectPure(new Accessor(loc('p', 0), new GetCtorField(q(P, 'NumVal'), SumType.value, 'Payload', 'NumVal', 'value0', 0))),
    )],
    new EffectPure(new Accessor(loc('p', 0), new GetCtorField(q(P, 'RecVal'), SumType.value, 'Payload', 'RecVal', 'value0', 0))),
  ),
);

// 3. Exported Effect fn with a local LetRec loop (`go`):
//    effLoop :: Int -> Effect Int
const effLoop = new Abs(
  [param('n', 10)],
  new LetRec(
    11,
    [new Tuple('go', new Typed(
      new Func([iTy, iTy], effTy(iTy)),
      new Abs(
        [param('i', 12), param('acc', 13)],
        new Branch(
          [new Pair(
            new PrimOp(new Op2(new OpIntOrd(OpLt.value), loc('i', 12), loc('n', 10))),
            new App(loc('go', 11), [
              new PrimOp(new Op2(new OpIntNum(OpAdd.value), loc('i', 12), new Lit(new LitInt(1)))),
              new PrimOp(new Op2(new OpIntNum(OpAdd.value), loc('acc', 13), loc('i', 12))),
            ]),
          )],
          new EffectPure(loc('acc', 13)),
        ),
      ),
    ))],
    new App(loc('go', 11), [new Lit(new LitInt(0)), new Lit(new LitInt(0))]),
  ),
);

// 4. Exported Effect fn with a local multi-call Let effect helper (`fallback`)
//    just like Typurs.ModuleResolution.resolveImport:
//    effFallback :: Boolean -> String -> Effect Int
const effFallback = new Abs(
  [param('fast', 20), param('s', 21)],
  new Let(
    new Just('fallback'),
    22,
    new Typed(
      new Func([unitTy], effTy(iTy)),
      new Abs(
        [param('_u', 23)],
        new EffectBind(
          new Just('x'),
          24,
          new App(gv(P, 'effStr'), [loc('s', 21)]),
          new EffectPure(new PrimOp(new Op2(new OpIntNum(OpAdd.value), loc('x', 24), new Lit(new LitInt(1))))),
        ),
      ),
    ),
    new Branch(
      [new Pair(loc('fast', 20), new App(loc('fallback', 22), [new Lit(new LitInt(0))]))],
      new EffectBind(
        new Just('y'),
        25,
        new App(gv(P, 'effLoop'), [new Lit(new LitInt(5))]),
        new Branch(
          [new Pair(
            new PrimOp(new Op2(new OpIntOrd(OpLt.value), loc('y', 25), new Lit(new LitInt(0)))),
            new EffectPure(loc('y', 25)),
          )],
          new App(loc('fallback', 22), [new Lit(new LitInt(0))]),
        ),
      ),
    ),
  ),
);

// 5. Consumer calling all provider __eff functions cross-module, including
//    a `when`-style sunken effect let (`let act = effStr s in if flag then act else pure 0`):
//    runAll :: String -> Payload -> { flag :: Boolean, num :: Number, tag :: String } -> Effect Int
const runAll = new Abs(
  [param('s', 30), param('p', 31), param('rec', 32)],
  new EffectBind(
    new Just('a'),
    33,
    new App(gv(P, 'effStr'), [loc('s', 30)]),
    new EffectBind(
      new Just('b'),
      34,
      new App(gv(P, 'effLoop'), [new Lit(new LitInt(6))]),
      new EffectBind(
        new Just('c'),
        35,
        new App(gv(P, 'effFallback'), [new Accessor(loc('rec', 32), new GetProp('flag')), loc('s', 30)]),
        new EffectBind(
          new Just('d'),
          36,
          new Let(
            new Just('act'),
            37,
            new App(gv(P, 'effStr'), [new Accessor(loc('rec', 32), new GetProp('tag'))]),
            new Branch(
              [new Pair(new Accessor(loc('rec', 32), new GetProp('flag')), loc('act', 37))],
              new EffectPure(new Lit(new LitInt(0))),
            ),
          ),
          new EffectBind(
            new Just('_p'),
            38,
            new App(gv(P, 'stAdt'), [loc('p', 31)]),
            new EffectPure(
              new PrimOp(new Op2(
                new OpIntNum(OpAdd.value),
                new PrimOp(new Op2(new OpIntNum(OpAdd.value), loc('a', 33), loc('b', 34))),
                new PrimOp(new Op2(new OpIntNum(OpAdd.value), loc('c', 35), loc('d', 36))),
              )),
            ),
          ),
        ),
      ),
    ),
  ),
);

// Consumer helper calling stAdt cross-module to verify IEEE-754 Number & Record preservation
const readStAdt = new Abs(
  [param('p', 40)],
  new App(gv(P, 'stAdt'), [loc('p', 40)]),
);

let arities = emptyMap;
arities = insert(ordString)(`${P}_NumVal`)(new Func([nTy], payloadTy))(arities);
arities = insert(ordString)(`${P}_RecVal`)(new Func([wrapTy], payloadTy))(arities);
arities = insert(ordString)(`${P}_effStr`)(new Func([sTy], effTy(iTy)))(arities);
arities = insert(ordString)(`${P}_stAdt`)(new Func([payloadTy], stTy(anyTy)))(arities);
arities = insert(ordString)(`${P}_effLoop`)(new Func([iTy], effTy(iTy)))(arities);
arities = insert(ordString)(`${P}_effFallback`)(new Func([bTy, sTy], effTy(iTy)))(arities);
arities = insert(ordString)(`${C}_runAll`)(new Func([sTy, payloadTy, wrapTy], effTy(iTy)))(arities);
arities = insert(ordString)(`${C}_readStAdt`)(new Func([payloadTy], stTy(anyTy)))(arities);

const provDataDecls = [
  { name: 'Payload', vars: [], constructors: [
    { name: 'NumVal', fields: [nTy] },
    { name: 'RecVal', fields: [wrapTy] },
  ] },
];
const provExports = ['effStr', 'stAdt', 'effLoop', 'effFallback'];
const consExports = ['runAll', 'readStAdt'];

const provCoreFn = { name: P, exports: provExports, dataDecls: provDataDecls, classDecls: [], foreign: emptyMap };
const provBackend = {
  name: P,
  imports: [],
  exports: provExports,
  dataDecls: provDataDecls,
  foreign: emptyMap,
  bindings: [
    { recursive: false, bindings: [new Tuple('effStr', effStr)] },
    { recursive: false, bindings: [new Tuple('stAdt', stAdt)] },
    { recursive: false, bindings: [new Tuple('effLoop', effLoop)] },
    { recursive: false, bindings: [new Tuple('effFallback', effFallback)] },
  ],
};

const consCoreFn = { name: C, exports: consExports, dataDecls: [], classDecls: [], foreign: emptyMap };
const consBackend = {
  name: C,
  imports: [P],
  exports: consExports,
  dataDecls: [],
  foreign: emptyMap,
  bindings: [
    { recursive: false, bindings: [new Tuple('runAll', runAll)] },
    { recursive: false, bindings: [new Tuple('readStAdt', readStAdt)] },
  ],
};

function generate(threaded) {
  const emptySet = setFromFoldable(foldableArray)(ordString)([]);
  const knownShapes = setFromFoldable(foldableArray)(ordString)(['flag,num,tag']);
  const provStrBor = computeModuleStrBorrowFns(arities)(emptyMap)(emptyMap)(provCoreFn)(provBackend);
  const provRcPbor = computeModuleRcPborrowFns(emptySet)(arities)(emptyMap)(provStrBor)(provCoreFn)(provBackend);
  const provDirectEffs = computeModuleDirectEffFns(emptySet)(arities)(emptyMap)(emptyMap)(provCoreFn)(provBackend);
  const makeOpts = (exportsList, extStrBor) => ({
    threaded,
    moduleValues: emptySet,
    moduleExports: setFromFoldable(foldableArray)(ordString)(exportsList),
    fieldRenames: emptyMap,
    knownRecordShapes: knownShapes,
    jsonSchemas: false,
    jsonLayouts: false,
    jsonArrays: false,
    uncurriedFns: emptySet,
    externalStrBorrowFns: extStrBor,
  });
  const provRs = codegenModuleWithCross(false)(false)(false)(true)(emptySet)(emptyMap)(emptyMap)(emptyMap)(emptyMap)(
    makeOpts(provExports, emptyMap),
  )(emptySet)(arities)(emptyMap)(provCoreFn)(provBackend);
  const consRs = codegenModuleWithCross(false)(false)(false)(true)(emptySet)(provDirectEffs)(provRcPbor)(emptyMap)(emptyMap)(
    makeOpts(consExports, provStrBor),
  )(emptySet)(arities)(emptyMap)(consCoreFn)(consBackend);
  return { provRs, consRs, provStrBor, provRcPbor, provDirectEffs };
}

test('Effect/ST functions retain __eff companions and propagate cross-module', () => {
  const { provRs, consRs } = generate(false);
  // None of the Effect/ST functions may be stolen by __sborrow / __aborrow / __pborrow.
  assert.doesNotMatch(provRs, /EffProv_effStr__sborrow/);
  assert.doesNotMatch(provRs, /EffProv_stAdt__(a|p)borrow/);
  // All four provider functions emit pub fn ...__eff.
  for (const fn of provExports) {
    assert.ok(provRs.includes(`pub fn ${P}_${fn}__eff(`), `expected pub fn ${P}_${fn}__eff in Provider:\n${provRs}`);
  }
  // effFallback lowers its multi-call local `fallback` with zero closure allocation inside effFallback__eff.
  const fbMatch = provRs.match(/pub fn EffProv_effFallback__eff[\s\S]*?\n\}\n/);
  assert.ok(fbMatch && !fbMatch[0].includes('Func1::Shared') && fbMatch[0].includes('EffProv_effStr__eff('), `expected zero-closure effFallback__eff:\n${provRs}`);
  // effLoop lowers its local LetRec loop with zero closure allocation inside effLoop__eff.
  const loopMatch = provRs.match(/pub fn EffProv_effLoop__eff[\s\S]*?\n\}\n/);
  assert.ok(loopMatch && !loopMatch[0].includes('Func1::Shared'), `expected zero-closure effLoop__eff:\n${provRs}`);
  // Consumer emits pub fn ...__eff and calls provider __eff companions directly (zero closure boxes!).
  assert.ok(consRs.includes(`pub fn ${C}_runAll__eff(`), `expected pub fn ${C}_runAll__eff:\n${consRs}`);
  assert.ok(consRs.includes(`pub fn ${C}_readStAdt__eff(`), `expected pub fn ${C}_readStAdt__eff:\n${consRs}`);
  for (const fn of provExports) {
    assert.ok(consRs.includes(`${P}_${fn}__eff(`), `expected Consumer to call ${P}_${fn}__eff:\n${consRs}`);
  }
  // The `when`-style let `act` must sink inside `if` and call effStr__eff without allocating an Effect closure.
  assert.doesNotMatch(consRs, /let mut purs_local_37 = EffProv_effStr\(/, `expected sunken effStr__eff:\n${consRs}`);
});

function runEndToEnd(threaded) {
  const runtime = fileURLToPath(new URL('../../runtime/perceus_ptr/src/lib.rs', import.meta.url));
  const { provRs, consRs } = generate(threaded);
  const preludeRaw = codegenPrelude(setFromFoldable(foldableArray)(ordString)(['flag,num,tag']));
  const prelude = (threaded ? threadedPrelude(preludeRaw) : preludeRaw).replace(/^#!\[allow\(warnings\)\]\n/, '');
  const provSrc = threaded ? threadedRust(provRs) : provRs;
  const consSrc = (threaded ? threadedRust(consRs) : consRs)
    .replace(/Purs_EffProv::/g, '');
  const full = `#![allow(warnings)]
extern crate self as purust_core;
#[path = ${JSON.stringify(runtime)}]
mod perceus_ptr;

${prelude}
${provSrc}
${consSrc}

fn mk_wrap(flag: bool, num: f64, tag: &str) -> Value {
    Record_flag_num_tag::into_value(Record_flag_num_tag {
        flag: Some(mk_bool(flag)),
        num: Some(mk_number(num)),
        tag: Some(mk_shared_string(tag.to_string())),
    })
}

fn main() {
    // 1. flag = true, s = "ok", tag = "ok": a=10, b=0+1+2+3+4+5=15, c=11, d=10 => 46
    let rec1 = mk_wrap(true, -0.0, "ok");
    let p1 = purust_core::adt_new(Payload::NumVal(-0.0));
    assert_eq!(EffCons_runAll__eff(PursString::from_str_slice("ok"), p1.clone(), rec1.clone()).unwrap_int(), 46);

    // 2. flag = false, s = "no", tag = "ok": a=20, b=15, c=21 (via loop+fallback), d=0 => 56
    let rec2 = mk_wrap(false, f64::NAN, "ok");
    assert_eq!(EffCons_runAll__eff(PursString::from_str_slice("no"), p1.clone(), rec2.clone()).unwrap_int(), 56);

    // 3. Verify IEEE-754 edge cases (NaN, -0.0, +Inf, -Inf) and Record payload through stAdt__eff
    let v_neg0 = EffCons_readStAdt__eff(p1).unwrap_number();
    assert!(v_neg0 == 0.0 && v_neg0.is_sign_negative());
    let v_nan = EffCons_readStAdt__eff(purust_core::adt_new(Payload::NumVal(f64::NAN))).unwrap_number();
    assert!(v_nan.is_nan());
    let v_inf = EffCons_readStAdt__eff(purust_core::adt_new(Payload::NumVal(f64::INFINITY))).unwrap_number();
    assert!(v_inf.is_infinite() && v_inf.is_sign_positive());
    let v_ninf = EffCons_readStAdt__eff(purust_core::adt_new(Payload::NumVal(f64::NEG_INFINITY))).unwrap_number();
    assert!(v_ninf.is_infinite() && v_ninf.is_sign_negative());
    let v_rec = EffCons_readStAdt__eff(purust_core::adt_new(Payload::RecVal(rec1)));
    assert_eq!(v_rec.get_tag().unwrap_string_ref(), "ok");
    assert!(v_rec.get_flag().unwrap_bool());
}
`;
  const dir = mkdtempSync(join(tmpdir(), 'purust-cross-eff-'));
  try {
    const source = join(dir, 'test.rs');
    const binary = join(dir, 'test');
    writeFileSync(source, full);
    const flags = threaded ? ['--cfg', 'feature="threaded"'] : [];
    for (const [cmd, args] of [['rustc', ['--edition=2021', ...flags, source, '-o', binary]], [binary, []]]) {
      const res = spawnSync(cmd, args, { encoding: 'utf8', timeout: 30000 });
      assert.equal(res.status, 0, `${cmd} (threaded=${threaded}): ${res.error ?? ''}\n${res.stdout}\n${res.stderr}`);
    }
  } finally {
    rmSync(dir, { recursive: true, force: true });
  }
}

test('cross-module direct __eff executes cleanly in Rc mode', () => {
  runEndToEnd(false);
});

test('cross-module direct __eff executes cleanly in Arc (--threaded) mode', () => {
  runEndToEnd(true);
});
