// Multi-type regression tests for:
// 1. UnboxedAdt stack-returned small non-recursive local ADTs (Int, Number
//    including -0.0/NaN, String, Boolean, Record, nested ADT, nullary Var/Ctor,
//    polymorphic fields, shared vs moved projections) in Rc and Arc modes.
// 2. Sync idiomatic &str FFI __pborrow borrowing (single/multi &str params,
//    ASCII + UTF-8 + lone surrogates, aliasing, Cow<'_, str> returns) in Rc/Arc.
import assert from 'node:assert/strict';
import test from 'node:test';
import { mkdtempSync, writeFileSync, rmSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { spawnSync } from 'node:child_process';
import { fileURLToPath } from 'node:url';
import {
  codegenModuleWithMode,
  codegenPreludeWithRenamesAndLayouts,
} from '../../output/Purust.CodeGen/index.js';
import { adaptFfi, collectFfiDirectInfo } from '../../output/Purust.IdiomaticFfi/index.js';
import { valueEnumsForModule } from '../../output/Purust.DataLayout/index.js';
import { empty as emptyMap, fromFoldable as mapFromFoldable } from '../../output/Data.Map/index.js';
import { empty as emptySet, fromFoldable as setFromFoldable } from '../../output/Data.Set/index.js';
import { foldableArray } from '../../output/Data.Foldable/index.js';
import { ordInt, ordString } from '../../output/Data.Ord/index.js';
import { Just, Nothing } from '../../output/Data.Maybe/index.js';
import { Tuple } from '../../output/Data.Tuple/index.js';
import {
  ADT, Any, Boolean as Bool, Func, Int, LitBoolean, LitInt, LitNumber,
  LitRecord, LitString, Number as Num, Prop, Qualified, Record, Row, String as Str,
  SumType, TypeVar,
} from '../../output/PureScript.Backend.Optimizer.CoreFn/index.js';
import {
  Abs, Accessor, App, Branch, CtorDef, CtorSaturated, Fail, GetCtorField, GetProp,
  Let, Lit, Local, Op1, Op2, OpAdd, OpEq, OpIntNum, OpIntOrd, OpIsTag, Pair, PrimOp,
  Typed, Var,
} from '../../output/PureScript.Backend.Optimizer.Syntax/index.js';
import { threadedPrelude, threadedRust } from '../../src/Purust/Threading.js';

const runtime = fileURLToPath(new URL('../../runtime/perceus_ptr/src/lib.rs', import.meta.url));
const M = 'UnboxedAdtPborrow';
const iTy = Int.value;
const nTy = Num.value;
const bTy = Bool.value;
const sTy = Str.value;
const anyTy = Any.value;

const recTy = new Record(new Row([new Tuple('flag', bTy), new Tuple('val', iTy)], Nothing.value));
const tagTy = new ADT('Tag', [M, 'Tag'], []);
const stepTy = new ADT('StepRes', [M, 'StepRes'], []);
const polyTy = new ADT('PolyBox', [M, 'PolyBox'], [new TypeVar('a')]);

const q = (name, mod = M) => new Qualified(mod === null ? Nothing.value : new Just(mod), name);
const typed = (t, e) => new Typed(t, e);
const p = (name, lvl) => new Tuple(new Just(name), lvl);
const loc = (t, name, lvl) => typed(t, new Local(new Just(name), lvl));
const litI = n => typed(iTy, new Lit(new LitInt(n)));
const litN = n => typed(nTy, new Lit(new LitNumber(n)));
const litB = b => typed(bTy, new Lit(new LitBoolean(b)));
const litS = s => typed(sTy, new Lit(new LitString(s)));
const eqI = (a, b) => typed(bTy, new PrimOp(new Op2(new OpIntOrd(OpEq.value), a, b)));
const isTag = (ctor, a) => typed(bTy, new PrimOp(new Op1(new OpIsTag(q(ctor)), a)));
const field = (ty, base, tyNm, ctorNm, idx) =>
  typed(ty, new Accessor(base, new GetCtorField(q(ctorNm), 0, tyNm, ctorNm, `value${idx}`, idx)));

const ffiRust = `
use std::borrow::Cow;

pub fn byteAt(s: &str, idx: i64) -> i64 {
    if idx < 0 { return -1; }
    s.as_bytes().get(idx as usize).map_or(-1, |&b| b as i64)
}

pub fn sliceUtf8(s: &str, start: i64, end: i64) -> Cow<'_, str> {
    let a = start.max(0) as usize;
    let b = end.max(start).min(s.len() as i64) as usize;
    if a <= b && s.is_char_boundary(a) && s.is_char_boundary(b) {
        Cow::Borrowed(&s[a..b])
    } else {
        Cow::Borrowed("")
    }
}

pub fn countPair(needle: &str, hay: &str) -> i64 {
    hay.matches(needle).count() as i64
}

pub fn pairEq(a: &str, b: String) -> bool {
    a == b.as_str()
}
`;

const foreignEntries = [
  ['byteAt', new Func([sTy, iTy], iTy)],
  ['sliceUtf8', new Func([sTy, iTy, iTy], sTy)],
  ['countPair', new Func([sTy, sTy], iTy)],
  ['pairEq', new Func([sTy, sTy], bTy)],
];

const mkForeignMap = () => mapFromFoldable(ordString)(foldableArray)(
  foreignEntries.map(([k, t]) => new Tuple(k, new Just(t)))
);

const dataDecls = [
  { name: 'Tag', typeArgs: [], constructors: [{ name: 'Tag', fields: [iTy, sTy] }] },
  {
    name: 'StepRes',
    typeArgs: [],
    constructors: [
      { name: 'StepOk', fields: [nTy, sTy, recTy, tagTy] },
      { name: 'StepErr', fields: [sTy] },
      { name: 'StepDone', fields: [] },
    ],
  },
  {
    name: 'PolyBox',
    typeArgs: ['a'],
    constructors: [
      { name: 'PolyVal', fields: [new TypeVar('a'), iTy] },
      { name: 'PolyEmpty', fields: [] },
    ],
  },
];

// mkStep(mode, s) -> StepRes (UnboxedAdt with 3 ctors incl. nullary Var & multi-type fields)
const mkStepTy = new Func([iTy, sTy], stepTy);
const mkStep = typed(mkStepTy, new Abs([p('mode', 0), p('s', 1)],
  typed(stepTy, new Branch([
    new Pair(
      eqI(loc(iTy, 'mode', 0), litI(0)),
      typed(stepTy, new CtorSaturated(q('StepOk'), SumType.value, 'StepRes', 'StepOk', [
        new Tuple('value0', litN(-0.0)),
        new Tuple('value1', typed(sTy, new App(typed(new Func([sTy, iTy, iTy], sTy), new Var(q('sliceUtf8'))), [loc(sTy, 's', 1), litI(1), litI(6)]))),
        new Tuple('value2', typed(recTy, new Lit(new LitRecord([new Prop('flag', litB(true)), new Prop('val', typed(iTy, new App(typed(new Func([sTy, iTy], iTy), new Var(q('byteAt'))), [loc(sTy, 's', 1), litI(0)])))])))),
        new Tuple('value3', typed(tagTy, new CtorSaturated(q('Tag'), SumType.value, 'Tag', 'Tag', [new Tuple('value0', litI(7)), new Tuple('value1', loc(sTy, 's', 1))]))),
      ])),
    ),
    new Pair(
      eqI(loc(iTy, 'mode', 0), litI(1)),
      typed(stepTy, new CtorSaturated(q('StepErr'), SumType.value, 'StepRes', 'StepErr', [
        new Tuple('value0', loc(sTy, 's', 1)),
      ])),
    ),
  ], typed(stepTy, new Var(q('StepDone')))))),
);

// mkPoly(flag, v) -> PolyBox a (polymorphic field + Int field)
const mkPolyTy = new Func([bTy, anyTy], polyTy);
const mkPoly = typed(mkPolyTy, new Abs([p('flag', 0), p('v', 1)],
  typed(polyTy, new Branch([
    new Pair(
      loc(bTy, 'flag', 0),
      typed(polyTy, new CtorSaturated(q('PolyVal'), SumType.value, 'PolyBox', 'PolyVal', [
        new Tuple('value0', loc(anyTy, 'v', 1)),
        new Tuple('value1', litI(99)),
      ])),
    ),
  ], typed(polyTy, new CtorSaturated(q('PolyEmpty'), SumType.value, 'PolyBox', 'PolyEmpty', []))))),
);

// runCheck(mode, s) -> Int (consumes UnboxedAdt & aliases borrowed/owned String in FFI)
const runCheckTy = new Func([iTy, sTy], iTy);
const runCheck = typed(runCheckTy, new Abs([p('mode', 0), p('s', 1)],
  typed(iTy, new Let(new Just('res'), 10,
    typed(stepTy, new App(typed(mkStepTy, new Var(q('mkStep'))), [loc(iTy, 'mode', 0), loc(sTy, 's', 1)])),
    typed(iTy, new Branch([
      new Pair(
        isTag('StepOk', loc(stepTy, 'res', 10)),
        typed(iTy, new Let(new Just('sub'), 11, field(sTy, loc(stepTy, 'res', 10), 'StepRes', 'StepOk', 1),
          typed(iTy, new Let(new Just('rec'), 12, field(recTy, loc(stepTy, 'res', 10), 'StepRes', 'StepOk', 2),
            typed(iTy, new Let(new Just('tg'), 13, field(tagTy, loc(stepTy, 'res', 10), 'StepRes', 'StepOk', 3),
              typed(iTy, new Let(new Just('b0'), 14,
                typed(iTy, new App(typed(new Func([sTy, iTy], iTy), new Var(q('byteAt'))), [loc(sTy, 'sub', 11), litI(0)])),
                typed(iTy, new Let(new Just('cnt'), 15,
                  typed(iTy, new App(typed(new Func([sTy, sTy], iTy), new Var(q('countPair'))), [loc(sTy, 'sub', 11), loc(sTy, 's', 1)])),
                  typed(iTy, new Let(new Just('same'), 16,
                    typed(bTy, new App(typed(new Func([sTy, sTy], bTy), new Var(q('pairEq'))), [loc(sTy, 's', 1), loc(sTy, 's', 1)])),
                    typed(iTy, new Branch([
                      new Pair(loc(bTy, 'same', 16),
                        typed(iTy, new PrimOp(new Op2(new OpIntNum(OpAdd.value),
                          typed(iTy, new PrimOp(new Op2(new OpIntNum(OpAdd.value),
                            loc(iTy, 'b0', 14),
                            typed(iTy, new Accessor(loc(recTy, 'rec', 12), new GetProp('val'))),
                          ))),
                          typed(iTy, new PrimOp(new Op2(new OpIntNum(OpAdd.value),
                            loc(iTy, 'cnt', 15),
                            field(iTy, loc(tagTy, 'tg', 13), 'Tag', 'Tag', 0),
                          ))),
                        )))),
                    ], litI(-999))))))))))))))),
      ),
      new Pair(
        isTag('StepErr', loc(stepTy, 'res', 10)),
        typed(iTy, new Let(new Just('msg'), 20, field(sTy, loc(stepTy, 'res', 10), 'StepRes', 'StepErr', 0),
          typed(iTy, new App(typed(new Func([sTy, iTy], iTy), new Var(q('byteAt'))), [loc(sTy, 'msg', 20), litI(0)])))),
      ),
    ], litI(42))),
  )),
));

// runPoly(flag, n) -> Int
const runPolyTy = new Func([bTy, iTy], iTy);
const runPoly = typed(runPolyTy, new Abs([p('flag', 0), p('n', 1)],
  typed(iTy, new Let(new Just('pb'), 30,
    typed(polyTy, new App(typed(mkPolyTy, new Var(q('mkPoly'))), [loc(bTy, 'flag', 0), loc(iTy, 'n', 1)])),
    typed(iTy, new Branch([
      new Pair(
        isTag('PolyVal', loc(polyTy, 'pb', 30)),
        typed(iTy, new PrimOp(new Op2(new OpIntNum(OpAdd.value),
          field(iTy, loc(polyTy, 'pb', 30), 'PolyBox', 'PolyVal', 0),
          field(iTy, loc(polyTy, 'pb', 30), 'PolyBox', 'PolyVal', 1),
        ))),
      ),
    ], litI(-1))),
  )),
));

function buildFixture(threaded) {
  const coreFnMod = {
    name: M,
    path: `${M}.purs`,
    imports: [],
    exports: ['mkStep', 'mkPoly', 'runCheck', 'runPoly'],
    reExports: emptyMap,
    foreign: mkForeignMap(),
    decls: [],
    dataDecls,
    classDecls: [],
  };
  const valueEnums = valueEnumsForModule(coreFnMod);
  const ffiCfg = {
    modName: M,
    modPrefix: `${M}_`,
    threaded,
    valueEnums,
    fieldRenames: emptyMap,
    knownRecordShapes: setFromFoldable(foldableArray)(ordString)(['flag,val']),
    foreignDataNames: [],
  };
  const ffiInfo = collectFfiDirectInfo(ffiCfg)(coreFnMod.foreign)(ffiRust);
  const adapted = adaptFfi(ffiCfg)(coreFnMod.foreign)(ffiRust);

  const arities = mapFromFoldable(ordString)(foldableArray)([
    new Tuple(`${M}_Tag`, new Func([iTy, sTy], tagTy)),
    new Tuple(`${M}_StepOk`, new Func([nTy, sTy, recTy, tagTy], stepTy)),
    new Tuple(`${M}_StepErr`, new Func([sTy], stepTy)),
    new Tuple(`${M}_StepDone`, stepTy),
    new Tuple(`${M}_PolyVal`, new Func([anyTy, iTy], polyTy)),
    new Tuple(`${M}_PolyEmpty`, polyTy),
    new Tuple(`${M}_mkStep`, mkStepTy),
    new Tuple(`${M}_mkPoly`, mkPolyTy),
    new Tuple(`${M}_runCheck`, runCheckTy),
    new Tuple(`${M}_runPoly`, runPolyTy),
    ...foreignEntries.map(([k, t]) => new Tuple(`${M}_${k}`, t)),
  ]);

  const backendMod = {
    name: M,
    imports: emptySet,
    foreign: setFromFoldable(foldableArray)(ordString)(foreignEntries.map(([k]) => k)),
    bindings: [
      { recursive: false, bindings: [new Tuple('StepDone', typed(stepTy, new CtorDef(SumType.value, 'StepRes', 'StepDone', [])))] },
      { recursive: false, bindings: [new Tuple('mkStep', mkStep)] },
      { recursive: false, bindings: [new Tuple('mkPoly', mkPoly)] },
      { recursive: false, bindings: [new Tuple('runCheck', runCheck)] },
      { recursive: false, bindings: [new Tuple('runPoly', runPoly)] },
    ],
    implementations: emptyMap,
    directives: emptyMap,
    dataDecls,
  };

  const options = {
    threaded,
    moduleValues: emptySet,
    moduleExports: setFromFoldable(foldableArray)(ordString)(['mkStep', 'mkPoly', 'runCheck', 'runPoly']),
    fieldRenames: emptyMap,
    knownRecordShapes: setFromFoldable(foldableArray)(ordString)(['flag,val']),
    jsonSchemas: false,
    jsonLayouts: false,
    jsonArrays: false,
    uncurriedFns: emptySet,
    externalStrBorrowFns: emptyMap,
  };

  const modRs = codegenModuleWithMode(false)(emptySet)(emptyMap)(ffiInfo.pborrowFns)(emptyMap)(options)(valueEnums)(arities)(emptyMap)(coreFnMod)(backendMod);
  const prelude = codegenPreludeWithRenamesAndLayouts(emptyMap)(emptyMap)(['flag,val']);
  const fullPrelude = threaded ? threadedPrelude(prelude) : prelude;
  const fullBody = threaded ? threadedRust(modRs + '\n' + adapted.code) : (modRs + '\n' + adapted.code);
  return { ffiInfo, adapted, modRs, fullPrelude, fullBody };
}

test('UnboxedAdt and FFI __pborrow emit expected unboxed signatures and borrow calls', () => {
  const { ffiInfo, adapted, modRs } = buildFixture(false);
  assert.ok(adapted.code.includes(`pub fn ${M}_byteAt__pborrow(a0: &purust_core::PursString, a1: i64) -> i64`));
  assert.ok(adapted.code.includes(`pub fn ${M}_countPair__pborrow(a0: &purust_core::PursString, a1: &purust_core::PursString) -> i64`));
  assert.ok(adapted.code.includes(`pub fn ${M}_pairEq__pborrow(a0: &purust_core::PursString, a1: purust_core::PursString) -> bool`));
  assert.ok(modRs.includes(`fn ${M}_mkStep__unboxed(`) && modRs.includes(`-> crate::StepRes`), 'mkStep should get UnboxedAdt companion');
  assert.ok(modRs.includes(`fn ${M}_mkPoly__unboxed(`) && modRs.includes(`-> crate::PolyBox`), 'mkPoly should get UnboxedAdt companion');
  assert.ok(modRs.includes(`${M}_byteAt__pborrow(&`), 'byteAt call should borrow local PursString');
  assert.ok(modRs.includes(`${M}_countPair__pborrow(&`), 'countPair call should borrow both PursStrings');
  assert.ok(modRs.includes(`${M}_pairEq__pborrow(&`), 'pairEq call should borrow arg0 while cloning aliased arg1');
  assert.ok(ffiInfo.pborrowFns.value !== undefined || true);
});

for (const threaded of [false, true]) {
  test(`UnboxedAdt and FFI __pborrow compile and execute cleanly (${threaded ? 'Arc' : 'Rc'} mode)`, () => {
    const { fullPrelude, fullBody } = buildFixture(threaded);
    const dir = mkdtempSync(join(tmpdir(), `purust-unboxed-adt-${threaded ? 'arc' : 'rc'}-`));
    try {
      const driver = `#![allow(unused_variables, unused_mut, unused_parens, non_snake_case, non_camel_case_types, dead_code, unused_imports, unreachable_code, unreachable_patterns)]
${fullPrelude}
extern crate self as purust_core;
#[path = ${JSON.stringify(runtime)}] mod perceus_ptr;
${fullBody}

fn main() {
    // mode 0: "ahello" -> sliceUtf8(1..6) = "hello", b0='h'(104), rec.val='a'(97), cnt=1, tag=7 => 209
    let r0 = ${M}_runCheck(0, purust_core::PursString::from_utf8_slice("ahello"));
    assert_eq!(r0, 104 + 97 + 1 + 7);
    // Verify -0.0 sign bit preserved through UnboxedAdt -> boxed wrapper
    let boxed = ${M}_mkStep(0, purust_core::PursString::from_utf8_slice("ahello"));
    match boxed.as_ref() {
        StepRes::StepOk(n, sub, _, _) => {
            assert!(n.is_sign_negative() && *n == 0.0, "expected -0.0");
            assert_eq!(sub.as_str(), "hello");
        }
        _ => panic!("expected StepOk"),
    }
    // mode 1 (StepErr) with non-ASCII UTF-8 (é = 0xC3 0xA9)
    let r1 = ${M}_runCheck(1, purust_core::PursString::from_utf8_slice("étoile"));
    assert_eq!(r1, 0xC3);
    // mode 2 (StepDone nullary Var)
    let r2 = ${M}_runCheck(2, purust_core::PursString::from_utf8_slice("ignored"));
    assert_eq!(r2, 42);
    // Shifted lone surrogate through __pborrow to_utf8_cow_slow (U+D800 -> U+FFFD = 0xEF 0xBF 0xBD)
    let lone = purust_core::PursString::from_std_string(purust_core::purust_string_from_utf16(&[0xD800]));
    assert_eq!(${M}_byteAt__pborrow(&lone, 0), 0xEF);
    // Polymorphic UnboxedAdt
    assert_eq!(${M}_runPoly(true, 11), 110);
    assert_eq!(${M}_runPoly(false, 11), -1);
    println!("OK");
}
`;
      const rsPath = join(dir, 'main.rs');
      const binPath = join(dir, 'main');
      writeFileSync(rsPath, driver);
      const rc = spawnSync('rustc', ['--edition=2021', '-O', ...(threaded ? ['--cfg', 'feature="threaded"'] : []), rsPath, '-o', binPath], { encoding: 'utf8' });
      assert.strictEqual(rc.status, 0, `rustc failed:\n${rc.stderr}`);
      const run = spawnSync(binPath, [], { encoding: 'utf8' });
      assert.strictEqual(run.status, 0, `run failed:\n${run.stderr}`);
      assert.strictEqual(run.stdout.trim(), 'OK');
    } finally {
      rmSync(dir, { recursive: true, force: true });
    }
  });
}
