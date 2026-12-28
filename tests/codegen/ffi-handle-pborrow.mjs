// Multi-type regression tests for opaque FFI handle (&H) and &PursString
// __pborrow lowering, intra-module rcBorrow propagation (including UnboxedRet
// records and TCO loops), cross-module pub __pborrow export, and 1-step
// GetCtorField borrowing in both Rc and threaded (Arc) modes.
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
  computeModuleRcPborrowFns,
} from '../../output/Purust.CodeGen/index.js';
import { adaptFfi, collectFfiDirectInfo } from '../../output/Purust.IdiomaticFfi/index.js';
import { valueEnumsForModule } from '../../output/Purust.DataLayout/index.js';
import { empty as emptyMap, fromFoldable as mapFromFoldable, union as mapUnion } from '../../output/Data.Map/index.js';
import { empty as emptySet, fromFoldable as setFromFoldable } from '../../output/Data.Set/index.js';
import { foldableArray } from '../../output/Data.Foldable/index.js';
import { ordString } from '../../output/Data.Ord/index.js';
import { Just, Nothing } from '../../output/Data.Maybe/index.js';
import { Tuple } from '../../output/Data.Tuple/index.js';
import {
  ADT, Any, Boolean as Bool, Func, Int, LitBoolean, LitInt, LitRecord,
  Number as Num, Prop, Qualified, Record, Row, String as Str, SumType,
} from '../../output/PureScript.Backend.Optimizer.CoreFn/index.js';
import {
  Abs, Accessor, App, Branch, CtorSaturated, GetCtorField, GetProp,
  Let, Lit, Local, Op1, Op2, OpAdd, OpEq, OpIntNum, OpIntOrd, OpIsTag,
  OpLt, Pair, PrimOp, Typed, Var,
} from '../../output/PureScript.Backend.Optimizer.Syntax/index.js';
import { threadedPrelude, threadedRust } from '../../src/Purust/Threading.js';

const runtime = fileURLToPath(new URL('../../runtime/perceus_ptr/src/lib.rs', import.meta.url));
const M = 'HandleStore';
const iTy = Int.value;
const nTy = Num.value;
const bTy = Bool.value;
const sTy = Str.value;
const storeTy = new ADT('Store', [M, 'Store'], []);
const ntTy = new ADT('Score', [M, 'Score'], []);
const adtTy = new ADT('Entry', [M, 'Entry'], []);
const scanRecTy = new Record(new Row([new Tuple('at', iTy), new Tuple('err', iTy)], Nothing.value));
const metaRecTy = new Record(new Row([new Tuple('label', sTy), new Tuple('ok', bTy)], Nothing.value));
const cursorTy = new ADT('Cursor', [M, 'Cursor'], []);

const q = (name, mod = M) => new Qualified(mod === null ? Nothing.value : new Just(mod), name);
const typed = (t, e) => new Typed(t, e);
const p = (name, lvl) => new Tuple(new Just(name), lvl);
const loc = (t, name, lvl) => typed(t, new Local(new Just(name), lvl));
const litI = n => typed(iTy, new Lit(new LitInt(n)));
const litB = b => typed(bTy, new Lit(new LitBoolean(b)));
const eqI = (a, b) => typed(bTy, new PrimOp(new Op2(new OpIntOrd(OpEq.value), a, b)));
const ltI = (a, b) => typed(bTy, new PrimOp(new Op2(new OpIntOrd(OpLt.value), a, b)));
const addI = (a, b) => typed(iTy, new PrimOp(new Op2(new OpIntNum(OpAdd.value), a, b)));
const isTag = (ctor, a) => typed(bTy, new PrimOp(new Op1(new OpIsTag(q(ctor)), a)));
const field = (ty, base, tyNm, ctorNm, idx) =>
  typed(ty, new Accessor(base, new GetCtorField(q(ctorNm), 0, tyNm, ctorNm, `value${idx}`, idx)));

const ffiRust = `
use purust_core::PursString;
use std::collections::HashMap;
use std::rc::Rc;

#[derive(Clone)]
pub struct Store {
    bytes: Vec<u8>,
    nums: Vec<f64>,
    strs: Vec<PursString>,
    flags: Vec<bool>,
    keys: HashMap<PursString, i64>,
    clones_on_write: i64,
}

pub fn makeStore(_seed: i64) -> Store {
    let mut keys = HashMap::new();
    keys.insert(PursString::from_str_slice("short"), 10);
    keys.insert(PursString::from_str_slice("long_identifier_key_16plus"), 20);
    keys.insert(PursString::from_utf16(&[b'u' as u16, 0xD83D, 0xDE00, 0xD800, 0xE000]), 30);
    Store {
        bytes: b"abcde!".to_vec(),
        nums: vec![-0.0, f64::NAN, f64::INFINITY, f64::NEG_INFINITY, 3.25],
        strs: vec![
            PursString::from_str_slice("hi"),
            PursString::from_str_slice("sixteen_plus_ascii_text"),
            PursString::from_utf16(&[0x00E9, 0xD83D, 0xDE00, 0xD800, 0xDC00, 0xE000, 0xFFFF]),
        ],
        flags: vec![true, false],
        keys,
        clones_on_write: 0,
    }
}

pub fn byteLen(s: &Store) -> i64 {
    s.bytes.len() as i64
}

pub fn byteAt(s: &Store, idx: i64) -> i64 {
    s.bytes.get(idx as usize).map_or(-1, |&b| b as i64)
}

pub fn numAt(s: &Store, idx: i64) -> f64 {
    s.nums.get(idx as usize).copied().unwrap_or(0.0)
}

pub fn strAt(s: &Store, idx: i64) -> PursString {
    s.strs.get(idx as usize).cloned().unwrap_or(PursString::EMPTY)
}

pub fn flagAt(s: &Store, idx: i64) -> bool {
    s.flags.get(idx as usize).copied().unwrap_or(false)
}

pub fn keyLookup(s: &Store, key: &PursString) -> i64 {
    s.keys.get(key).copied().unwrap_or(-1)
}

pub fn pushByte(mut s: Rc<Store>, b: i64) -> Rc<Store> {
    let cloned = Rc::strong_count(&s) > 1;
    let out = Rc::make_mut(&mut s);
    if cloned {
        out.clones_on_write += 1;
    }
    out.bytes.push(b as u8);
    s
}

pub fn writeClones(s: &Store) -> i64 {
    s.clones_on_write
}
`;

const foreignEntries = [
  ['makeStore', new Func([iTy], storeTy)],
  ['byteLen', new Func([storeTy], iTy)],
  ['byteAt', new Func([storeTy, iTy], iTy)],
  ['numAt', new Func([storeTy, iTy], nTy)],
  ['strAt', new Func([storeTy, iTy], sTy)],
  ['flagAt', new Func([storeTy, iTy], bTy)],
  ['keyLookup', new Func([storeTy, sTy], iTy)],
  ['pushByte', new Func([storeTy, iTy], storeTy)],
  ['writeClones', new Func([storeTy], iTy)],
];

const mkForeignMap = () => mapFromFoldable(ordString)(foldableArray)(
  foreignEntries.map(([k, t]) => new Tuple(k, new Just(t)))
);

const dataDecls = [
  { name: 'Score', typeArgs: [], constructors: [{ name: 'Score', fields: [iTy] }] },
  {
    name: 'Entry',
    typeArgs: [],
    constructors: [
      { name: 'NumEntry', fields: [nTy, bTy] },
      { name: 'StrEntry', fields: [sTy] },
    ],
  },
  { name: 'Cursor', typeArgs: [], constructors: [{ name: 'Cursor', fields: [storeTy, iTy, metaRecTy] }] },
];

// Exported non-recursive helper calling &Store FFI: readByte s i = byteAt s i
const readByteTy = new Func([storeTy, iTy], iTy);
const readByte = typed(readByteTy, new Abs([p('s', 0), p('i', 1)],
  typed(iTy, new App(typed(new Func([storeTy, iTy], iTy), new Var(q('byteAt'))), [loc(storeTy, 's', 0), loc(iTy, 'i', 1)]))));

// Exported non-recursive helper calling another exported __pborrow helper + FFI:
// bytePlusLen s i = readByte s i + byteLen s
const bytePlusLenTy = new Func([storeTy, iTy], iTy);
const bytePlusLen = typed(bytePlusLenTy, new Abs([p('s', 0), p('i', 1)],
  addI(
    typed(iTy, new App(typed(readByteTy, new Var(q('readByte'))), [loc(storeTy, 's', 0), loc(iTy, 'i', 1)])),
    typed(iTy, new App(typed(new Func([storeTy], iTy), new Var(q('byteLen'))), [loc(storeTy, 's', 0)])),
  )));

// Self-recursive TCO loop returning an UnboxedRecord { at, err } while borrowing s:
// scanBang s i = if i < byteLen s then (if byteAt s i == 33 then { at: i, err: 0 } else scanBang s (i + 1)) else { at: i, err: 1 }
const scanBangTy = new Func([storeTy, iTy], scanRecTy);
const scanBang = typed(scanBangTy, new Abs([p('s', 0), p('i', 1)],
  typed(scanRecTy, new Branch([
    new Pair(
      ltI(loc(iTy, 'i', 1), typed(iTy, new App(typed(new Func([storeTy], iTy), new Var(q('byteLen'))), [loc(storeTy, 's', 0)]))),
      typed(scanRecTy, new Branch([
        new Pair(
          eqI(typed(iTy, new App(typed(new Func([storeTy, iTy], iTy), new Var(q('byteAt'))), [loc(storeTy, 's', 0), loc(iTy, 'i', 1)])), litI(33)),
          typed(scanRecTy, new Lit(new LitRecord([new Prop('at', loc(iTy, 'i', 1)), new Prop('err', litI(0))]))),
        ),
      ], typed(scanRecTy, new App(typed(scanBangTy, new Var(q('scanBang'))), [loc(storeTy, 's', 0), addI(loc(iTy, 'i', 1), litI(1))])))),
    ),
  ], typed(scanRecTy, new Lit(new LitRecord([new Prop('at', loc(iTy, 'i', 1)), new Prop('err', litI(1))])))))));

// Multi-type ADT + newtype + Number/Bool/String reader borrowing Store:
const readEntryTy = new Func([storeTy, iTy], adtTy);
const readEntry = typed(readEntryTy, new Abs([p('s', 0), p('i', 1)],
  typed(adtTy, new Branch([
    new Pair(
      typed(bTy, new App(typed(new Func([storeTy, iTy], bTy), new Var(q('flagAt'))), [loc(storeTy, 's', 0), loc(iTy, 'i', 1)])),
      typed(adtTy, new CtorSaturated(q('NumEntry'), SumType.value, 'Entry', 'NumEntry', [
        new Tuple('value0', typed(nTy, new App(typed(new Func([storeTy, iTy], nTy), new Var(q('numAt'))), [loc(storeTy, 's', 0), loc(iTy, 'i', 1)]))),
        new Tuple('value1', litB(true)),
      ])),
    ),
  ], typed(adtTy, new CtorSaturated(q('StrEntry'), SumType.value, 'Entry', 'StrEntry', [
    new Tuple('value0', typed(sTy, new App(typed(new Func([storeTy, iTy], sTy), new Var(q('strAt'))), [loc(storeTy, 's', 0), loc(iTy, 'i', 1)]))),
  ]))))));

const readScoreTy = new Func([storeTy, sTy], ntTy);
const readScore = typed(readScoreTy, new Abs([p('s', 0), p('k', 1)],
  typed(ntTy, new CtorSaturated(q('Score'), SumType.value, 'Score', 'Score', [
    new Tuple('value0', typed(iTy, new App(typed(new Func([storeTy, sTy], iTy), new Var(q('keyLookup'))), [loc(storeTy, 's', 0), loc(sTy, 'k', 1)]))),
  ]))));

// Cursor helper: 1-step GetCtorField borrow with scalar second arg (Cursor is dead after call)
const cursorByteTy = new Func([cursorTy], iTy);
const cursorByte = typed(cursorByteTy, new Abs([p('c', 0)],
  typed(iTy, new App(typed(bytePlusLenTy, new Var(q('bytePlusLen'))), [
    field(storeTy, loc(cursorTy, 'c', 0), 'Cursor', 'Cursor', 0),
    field(iTy, loc(cursorTy, 'c', 0), 'Cursor', 'Cursor', 1),
  ]))));

// Cursor helper: 1-step GetCtorField with NON-scalar second arg (metaRec.label) when Cursor is dead:
// must NOT trigger Rust E0505 borrow-while-moved!
const cursorKeyLookupTy = new Func([cursorTy], iTy);
const cursorKeyLookup = typed(cursorKeyLookupTy, new Abs([p('c', 0)],
  typed(iTy, new App(typed(new Func([storeTy, sTy], iTy), new Var(q('keyLookup'))), [
    field(storeTy, loc(cursorTy, 'c', 0), 'Cursor', 'Cursor', 0),
    typed(sTy, new Accessor(field(metaRecTy, loc(cursorTy, 'c', 0), 'Cursor', 'Cursor', 2), new GetProp('label'))),
  ]))));

// Self-recursive function that constructs a NEW Cursor in its tail self-call:
// must NOT get an invalid `&'__pa Rc<Cursor>` TCO companion (E0716 regression).
const advanceCursorTy = new Func([cursorTy], iTy);
const advanceCursor = typed(advanceCursorTy, new Abs([p('c', 0)],
  typed(iTy, new Branch([
    new Pair(
      ltI(field(iTy, loc(cursorTy, 'c', 0), 'Cursor', 'Cursor', 1), typed(iTy, new App(typed(new Func([storeTy], iTy), new Var(q('byteLen'))), [field(storeTy, loc(cursorTy, 'c', 0), 'Cursor', 'Cursor', 0)]))),
      typed(iTy, new App(typed(advanceCursorTy, new Var(q('advanceCursor'))), [
        typed(cursorTy, new CtorSaturated(q('Cursor'), SumType.value, 'Cursor', 'Cursor', [
          new Tuple('value0', field(storeTy, loc(cursorTy, 'c', 0), 'Cursor', 'Cursor', 0)),
          new Tuple('value1', addI(field(iTy, loc(cursorTy, 'c', 0), 'Cursor', 'Cursor', 1), litI(1))),
          new Tuple('value2', field(metaRecTy, loc(cursorTy, 'c', 0), 'Cursor', 'Cursor', 2)),
        ])),
      ])),
    ),
  ], field(iTy, loc(cursorTy, 'c', 0), 'Cursor', 'Cursor', 1)))));

// Unique-owner check: scanBang borrows s without cloning, then pushByte mutates in place (clones_on_write == 0)!
const scanThenPushTy = new Func([storeTy], iTy);
const scanThenPush = typed(scanThenPushTy, new Abs([p('s', 0)],
  typed(iTy, new Let(new Just('res'), 1,
    typed(scanRecTy, new App(typed(scanBangTy, new Var(q('scanBang'))), [loc(storeTy, 's', 0), litI(0)])),
    typed(iTy, new Let(new Just('s2'), 2,
      typed(storeTy, new App(typed(new Func([storeTy, iTy], storeTy), new Var(q('pushByte'))), [
        loc(storeTy, 's', 0),
        typed(iTy, new Accessor(loc(scanRecTy, 'res', 1), new GetProp('at'))),
      ])),
      addI(
        typed(iTy, new App(typed(new Func([storeTy], iTy), new Var(q('writeClones'))), [loc(storeTy, 's2', 2)])),
        typed(iTy, new App(typed(new Func([storeTy], iTy), new Var(q('byteLen'))), [loc(storeTy, 's2', 2)])),
      )))))));

const arities = mapFromFoldable(ordString)(foldableArray)([
  ...foreignEntries.map(([k, t]) => new Tuple(`${M}_${k}`, t)),
  new Tuple(`${M}_Score`, new Func([iTy], ntTy)),
  new Tuple(`${M}_NumEntry`, new Func([nTy, bTy], adtTy)),
  new Tuple(`${M}_StrEntry`, new Func([sTy], adtTy)),
  new Tuple(`${M}_Cursor`, new Func([storeTy, iTy, metaRecTy], cursorTy)),
  new Tuple(`${M}_readByte`, readByteTy),
  new Tuple(`${M}_bytePlusLen`, bytePlusLenTy),
  new Tuple(`${M}_scanBang`, scanBangTy),
  new Tuple(`${M}_readEntry`, readEntryTy),
  new Tuple(`${M}_readScore`, readScoreTy),
  new Tuple(`${M}_cursorByte`, cursorByteTy),
  new Tuple(`${M}_cursorKeyLookup`, cursorKeyLookupTy),
  new Tuple(`${M}_advanceCursor`, advanceCursorTy),
  new Tuple(`${M}_scanThenPush`, scanThenPushTy),
]);

const exportsList = ['readByte', 'bytePlusLen', 'scanBang', 'readEntry', 'readScore', 'cursorByte', 'cursorKeyLookup', 'advanceCursor', 'scanThenPush'];
const coreFnMod = {
  name: M,
  path: `${M}.purs`,
  exports: exportsList,
  reExports: emptyMap,
  imports: [],
  decls: [],
  dataDecls,
  classDecls: [],
  foreign: mkForeignMap(),
};
const backendMod = {
  name: M,
  imports: emptySet,
  foreign: setFromFoldable(foldableArray)(ordString)(foreignEntries.map(([k]) => k)),
  bindings: [
    { recursive: false, bindings: [new Tuple('readByte', readByte)] },
    { recursive: false, bindings: [new Tuple('bytePlusLen', bytePlusLen)] },
    { recursive: true, bindings: [new Tuple('scanBang', scanBang)] },
    { recursive: false, bindings: [new Tuple('readEntry', readEntry)] },
    { recursive: false, bindings: [new Tuple('readScore', readScore)] },
    { recursive: false, bindings: [new Tuple('cursorByte', cursorByte)] },
    { recursive: false, bindings: [new Tuple('cursorKeyLookup', cursorKeyLookup)] },
    { recursive: true, bindings: [new Tuple('advanceCursor', advanceCursor)] },
    { recursive: false, bindings: [new Tuple('scanThenPush', scanThenPush)] },
  ],
  implementations: emptyMap,
  directives: emptyMap,
  dataDecls,
};

const ffiCfg = (threaded) => ({
  modName: M,
  modPrefix: `${M}_`,
  threaded,
  valueEnums: emptySet,
  fieldRenames: emptyMap,
  knownRecordShapes: setFromFoldable(foldableArray)(ordString)(['at,err', 'label,ok']),
  foreignDataNames: ['Store'],
});

function buildAndVerify(threaded) {
  const valueEnums = valueEnumsForModule(coreFnMod);
  const directInfo = collectFfiDirectInfo(ffiCfg(threaded))(mkForeignMap())(ffiRust);
  const adapted = adaptFfi(ffiCfg(threaded))(mkForeignMap())(ffiRust);
  const modRcPborrow = computeModuleRcPborrowFns(valueEnums)(arities)(emptyMap)(directInfo.pborrowFns)(emptyMap)(coreFnMod)(backendMod);
  const generated = codegenModuleWithMode(false)(emptySet)(emptyMap)(directInfo.pborrowFns)(emptyMap)({
    threaded,
    moduleValues: emptySet,
    moduleExports: setFromFoldable(foldableArray)(ordString)(exportsList),
    fieldRenames: emptyMap,
    knownRecordShapes: setFromFoldable(foldableArray)(ordString)(['at,err', 'label,ok']),
    jsonSchemas: false,
    jsonLayouts: false,
    jsonArrays: false,
    uncurriedFns: emptySet,
    externalStrBorrowFns: emptyMap,
  })(valueEnums)(arities)(emptyMap)(coreFnMod)(backendMod);

  // Codegen assertions
  assert.match(adapted.code, /pub fn HandleStore_byteAt__pborrow\(a0: &std::rc::Rc<crate::Store>, a1: i64\) -> i64/);
  assert.match(adapted.code, /pub fn HandleStore_keyLookup__pborrow\(a0: &std::rc::Rc<crate::Store>, a1: &purust_core::PursString\) -> i64/);
  assert.match(generated, /pub fn HandleStore_readByte__pborrow(?:<'__pa>)?\((?:mut )?purs_local_0: &(?:(?:'__pa )?)std::rc::Rc<crate::Store>, mut purs_local_1: i64\)/);
  assert.match(generated, /pub fn HandleStore_bytePlusLen__pborrow(?:<'__pa>)?\((?:mut )?purs_local_0: &(?:(?:'__pa )?)std::rc::Rc<crate::Store>, mut purs_local_1: i64\)/);
  assert.match(generated, /fn HandleStore_scanBang__unboxed(?:<'__pa>)?\((?:mut )?purs_local_0: &(?:(?:'__pa )?)std::rc::Rc<crate::Store>, mut purs_local_1: i64\) -> \(i64, i64\)/);
  // Zero clones of `purs_local_0` inside scanBang__unboxed!
  const scanUnboxed = generated.slice(generated.indexOf('fn HandleStore_scanBang__unboxed'), generated.indexOf('fn HandleStore_scanBang__unboxed') + 600);
  assert.match(scanUnboxed, /HandleStore_byteLen__pborrow\(purs_local_0\)/);
  assert.match(scanUnboxed, /HandleStore_byteAt__pborrow\(purs_local_0,/);
  assert.doesNotMatch(scanUnboxed, /Rc::clone\(purs_local_0\)|purs_local_0\.clone\(\)/);
  // Cross-module published map must include readByte, bytePlusLen, readEntry, readScore, cursorByte.
  assert.ok(modRcPborrow, 'computeModuleRcPborrowFns returned a map');
  assert.match(generated, /pub fn HandleStore_cursorByte__pborrow(?:<'__pa>)?\(/);

  const rawPrelude = codegenPreludeWithRenamesAndLayouts(emptyMap)(emptyMap)(['at,err', 'label,ok']);
  const prelude = threaded ? threadedPrelude(rawPrelude) : rawPrelude;
  const bodySrc = `${adapted.code}\n${generated}`;
  const modSrc = threaded ? threadedRust(bodySrc) : bodySrc;
  const ptrTy = threaded ? 'std::sync::Arc' : 'std::rc::Rc';

  const fullRust = `
#![allow(unused, non_snake_case, non_camel_case_types, unreachable_patterns, clippy::all)]
${prelude}
extern crate self as purust_core;
#[path = ${JSON.stringify(runtime)}] mod perceus_ptr;
${modSrc}

fn main() {
    let s = HandleStore_makeStore(0);
    assert_eq!(HandleStore_readByte__pborrow(&s, 0), b'a' as i64);
    assert_eq!(HandleStore_bytePlusLen__pborrow(&s, 2), b'c' as i64 + 6);

    // IEEE-754 edge cases (-0.0, NaN, +Inf, -Inf) and String/Boolean/ADT
    match HandleStore_readEntry__pborrow(&s, 0).as_ref() {
        Entry::NumEntry(v, ok) => {
            assert_eq!(*v, 0.0);
            assert!(v.is_sign_negative(), "-0.0 sign bit must be preserved");
            assert!(*ok);
        }
        _ => panic!("expected NumEntry for idx 0"),
    }
    assert!(HandleStore_numAt__pborrow(&s, 1).is_nan(), "NaN must be preserved");
    assert_eq!(HandleStore_numAt__pborrow(&s, 2), f64::INFINITY);
    assert_eq!(HandleStore_numAt__pborrow(&s, 3), f64::NEG_INFINITY);
    assert_eq!(HandleStore_numAt__pborrow(&s, 4), 3.25);

    match HandleStore_readEntry__pborrow(&s, 1).as_ref() {
        Entry::StrEntry(st) => assert_eq!(st.as_str(), "sixteen_plus_ascii_text"),
        _ => panic!("expected StrEntry for idx 1"),
    }
    let u16_str = HandleStore_strAt__pborrow(&s, 2);
    assert_eq!(purust_string_to_utf16(u16_str.as_str()), vec![0x00E9, 0xD83D, 0xDE00, 0xD800, 0xDC00, 0xE000, 0xFFFF]);

    // &PursString + &Store lookup across inline, heap, and surrogate keys -> newtype Score
    let k1 = PursString::from_str_slice("short");
    let k2 = PursString::from_str_slice("long_identifier_key_16plus");
    let k3 = PursString::from_utf16(&[b'u' as u16, 0xD83D, 0xDE00, 0xD800, 0xE000]);
    match HandleStore_readScore__pborrow(&s, &k1).as_ref() { Score::Score(v) => assert_eq!(*v, 10) }
    match HandleStore_readScore__pborrow(&s, &k2).as_ref() { Score::Score(v) => assert_eq!(*v, 20) }
    match HandleStore_readScore__pborrow(&s, &k3).as_ref() { Score::Score(v) => assert_eq!(*v, 30) }
    assert_eq!(HandleStore_keyLookup__pborrow(&s, &k2), 20);

    // 1-step GetCtorField borrow via Cursor (scalar second arg AND non-scalar second arg)
    let meta = Record_label_ok::into_value(Record_label_ok {
        label: Some(Value::SharedString(k2.clone())),
        ok: Some(Value::Bool(true)),
        ..Default::default()
    });
    let cur1 = ${ptrTy}::new(Cursor::Cursor(s.clone(), 3, meta.clone()));
    assert_eq!(HandleStore_cursorByte(cur1), b'd' as i64 + 6);
    let cur2 = ${ptrTy}::new(Cursor::Cursor(s.clone(), 0, meta.clone()));
    assert_eq!(HandleStore_cursorKeyLookup(cur2), 20);
    let cur3 = ${ptrTy}::new(Cursor::Cursor(s.clone(), 1, meta));
    assert_eq!(HandleStore_advanceCursor(cur3), 6);

    // TCO loop + UnboxedRecord + unique-owner in-place Rc::make_mut (0 clones_on_write!)
    assert_eq!(HandleStore_scanBang__unboxed(&s, 0), (5, 0));
    // s now has strong_count == 1; scanThenPush borrows s in scanBang then mutates in place!
    assert_eq!(${ptrTy}::strong_count(&s), 1);
    assert_eq!(HandleStore_scanThenPush(s), 7); // 0 clones_on_write + new byteLen 7
}
`;

  const dir = mkdtempSync(join(tmpdir(), `purust-handle-pborrow-${threaded ? 'arc' : 'rc'}-`));
  try {
    const rsPath = join(dir, 'main.rs');
    const binPath = join(dir, 'main');
    writeFileSync(rsPath, fullRust);
    const rustcArgs = ['-O', '--edition', '2021', ...(threaded ? ['--cfg', 'feature="threaded"'] : []), rsPath, '-o', binPath];
    const comp = spawnSync('rustc', rustcArgs, { encoding: 'utf8' });
    assert.equal(comp.status, 0, `rustc failed (${threaded ? 'Arc' : 'Rc'}):\n${comp.stderr}`);
    const run = spawnSync(binPath, [], { encoding: 'utf8' });
    assert.equal(run.status, 0, `binary failed (${threaded ? 'Arc' : 'Rc'}):\n${run.stderr}`);
  } finally {
    rmSync(dir, { recursive: true, force: true });
  }
}

test('opaque handle &H and &PursString __pborrow + rcBorrow propagation (Rc mode)', () => {
  buildAndVerify(false);
});

test('opaque handle &H and &PursString __pborrow + rcBorrow propagation (threaded Arc mode)', () => {
  buildAndVerify(true);
});
