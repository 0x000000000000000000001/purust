// Multi-type & IEEE-754 regression tests (Rc + Arc/--threaded, arena records on/off) for:
// 1. Outlined `#[cold] #[inline(never)]` slow fallback helpers (`__purust_dyn_get_slow`,
//    `__purust_dyn_borrow_slow`, `__purust_dyn_set_slow`, `get_*_slow`, `__purust_borrow_*_slow`,
//    `set_*_slow`, `__purust_materialize_*`) on specialized closed records and widened `Value::Record`.
// 2. Threaded default arena allocation (`PerceusPtr::new_arena`) for non-mutated closed records
//    vs heap allocation (`PerceusPtr::new`) for mutated closed records and `arenaRecords: false`.
// 3. Correct semantics across Int, Number (incl. -0.0, NaN, +Inf, -Inf), String, Boolean,
//    nested Record, ADT, newtype, widened DynamicRecord, and cross-thread arena reads.
import assert from 'node:assert/strict';
import test from 'node:test';
import { mkdtempSync, writeFileSync, rmSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { spawnSync } from 'node:child_process';
import { fileURLToPath } from 'node:url';
import { codegenModuleWithOptions } from '../../output/Purust.CodeGen/index.js';
import { codegenPreludeWithRenamesLayoutsAndUsage } from '../../output/Purust.CodeGen.TypeRepr/index.js';
import { empty as emptyMap, fromFoldable as mapFromFoldable } from '../../output/Data.Map/index.js';
import { empty as emptySet, fromFoldable as setFromFoldable } from '../../output/Data.Set/index.js';
import { foldableArray } from '../../output/Data.Foldable/index.js';
import { ordString } from '../../output/Data.Ord/index.js';
import { Just, Nothing } from '../../output/Data.Maybe/index.js';
import { Tuple } from '../../output/Data.Tuple/index.js';
import {
  ADT, Any, Boolean as Bool, Func, Int, LitBoolean, LitInt, LitRecord, LitString,
  Number as Num, Prop, Qualified, Record, Row, String as Str,
} from '../../output/PureScript.Backend.Optimizer.CoreFn/index.js';
import {
  Abs, Accessor, CtorSaturated, GetProp, Lit, Local, Typed, Update,
} from '../../output/PureScript.Backend.Optimizer.Syntax/index.js';
import { threadedPrelude, threadedRust } from '../../src/Purust/Threading.js';

const M = 'ColdRecordFallbacks';
const iTy = Int.value;
const nTy = Num.value;
const sTy = Str.value;
const bTy = Bool.value;
const anyTy = Any.value;
const adtTy = new ADT('Payload', [M, 'Payload'], []);
// Newtype over Int erases to Int at CoreFn/Backend IR level.
const newtypeIdTy = iTy;

const metaTy = new Record(new Row([
  new Tuple('flag', bTy),
  new Tuple('tag', sTy),
], Nothing.value));

const itemTy = new Record(new Row([
  new Tuple('adt', adtTy),
  new Tuple('count', iTy),
  new Tuple('id', newtypeIdTy),
  new Tuple('meta', metaTy),
  new Tuple('score', nTy),
  new Tuple('text', sTy),
], Nothing.value));

const mutBoxTy = new Record(new Row([
  new Tuple('label', sTy),
  new Tuple('val', iTy),
], Nothing.value));

const q = (name, mod = M) => new Qualified(mod === null ? Nothing.value : new Just(mod), name);
const typed = (t, e) => new Typed(t, e);
const p = (name, lvl) => new Tuple(new Just(name), lvl);
const loc = (t, name, lvl) => typed(t, new Local(new Just(name), lvl));

const mkItem = typed(
  new Func([adtTy, iTy, newtypeIdTy, metaTy, nTy, sTy], itemTy),
  new Abs([p('a', 0), p('c', 1), p('id', 2), p('m', 3), p('sc', 4), p('tx', 5)],
    typed(itemTy, new Lit(new LitRecord([
      new Prop('adt', loc(adtTy, 'a', 0)),
      new Prop('count', loc(iTy, 'c', 1)),
      new Prop('id', loc(newtypeIdTy, 'id', 2)),
      new Prop('meta', loc(metaTy, 'm', 3)),
      new Prop('score', loc(nTy, 'sc', 4)),
      new Prop('text', loc(sTy, 'tx', 5)),
    ]))),
  ),
);

const mkMeta = typed(
  new Func([bTy, sTy], metaTy),
  new Abs([p('fl', 10), p('tg', 11)],
    typed(metaTy, new Lit(new LitRecord([
      new Prop('flag', loc(bTy, 'fl', 10)),
      new Prop('tag', loc(sTy, 'tg', 11)),
    ]))),
  ),
);

const mkMutBox = typed(
  new Func([sTy, iTy], mutBoxTy),
  new Abs([p('lbl', 20), p('v', 21)],
    typed(mutBoxTy, new Lit(new LitRecord([
      new Prop('label', loc(sTy, 'lbl', 20)),
      new Prop('val', loc(iTy, 'v', 21)),
    ]))),
  ),
);

const updateMutBox = typed(
  new Func([mutBoxTy, iTy], mutBoxTy),
  new Abs([p('box', 25), p('nv', 26)],
    typed(mutBoxTy, new Update(loc(mutBoxTy, 'box', 25), [
      new Prop('val', loc(iTy, 'nv', 26)),
    ])),
  ),
);

// Reads through an erased `Any` value to exercise slow fallback accessors on both
// specialized records and widened `Value::Record` values.
const readScoreAny = typed(
  new Func([anyTy], nTy),
  new Abs([p('r', 30)],
    typed(nTy, new Accessor(loc(anyTy, 'r', 30), new GetProp('score'))),
  ),
);

const readCountTyped = typed(
  new Func([itemTy], iTy),
  new Abs([p('r', 32)],
    typed(iTy, new Accessor(loc(itemTy, 'r', 32), new GetProp('count'))),
  ),
);

const readTextTyped = typed(
  new Func([itemTy], sTy),
  new Abs([p('r', 34)],
    typed(sTy, new Accessor(loc(itemTy, 'r', 34), new GetProp('text'))),
  ),
);

const readMetaFlagTyped = typed(
  new Func([itemTy], bTy),
  new Abs([p('r', 36)],
    typed(bTy, new Accessor(typed(metaTy, new Accessor(loc(itemTy, 'r', 36), new GetProp('meta'))), new GetProp('flag'))),
  ),
);

const mkEmpty = typed(
  adtTy,
  new CtorSaturated(q('Empty'), 'SumType', 'Payload', 'Empty', []),
);

const mkWrap = typed(
  new Func([iTy], adtTy),
  new Abs([p('n', 40)],
    typed(adtTy, new CtorSaturated(q('Wrap'), 'SumType', 'Payload', 'Wrap', [new Tuple('value0', loc(iTy, 'n', 40))])),
  ),
);

const dataDecls = [
  {
    name: 'Payload',
    vars: [],
    typeVars: [],
    constructors: [
      { name: 'Empty', fields: [] },
      { name: 'Wrap', fields: [iTy] },
    ],
  },
];

const coreMod = {
  name: M,
  decls: [],
  dataDecls,
  classDecls: [],
  imports: [],
  exports: [],
  reExports: emptyMap,
  foreign: [],
  comments: [],
  path: `${M}.purs`,
  span: { start: { line: 1, column: 1 }, end: { line: 1, column: 1 } },
};

const arities = mapFromFoldable(ordString)(foldableArray)([
  new Tuple(`${M}_Empty`, adtTy),
  new Tuple(`${M}_Wrap`, new Func([iTy], adtTy)),
  new Tuple(`${M}_mkItem`, new Func([adtTy, iTy, newtypeIdTy, metaTy, nTy, sTy], itemTy)),
  new Tuple(`${M}_mkMeta`, new Func([bTy, sTy], metaTy)),
  new Tuple(`${M}_mkMutBox`, new Func([sTy, iTy], mutBoxTy)),
  new Tuple(`${M}_updateMutBox`, new Func([mutBoxTy, iTy], mutBoxTy)),
  new Tuple(`${M}_readScoreAny`, new Func([anyTy], nTy)),
  new Tuple(`${M}_readCountTyped`, new Func([itemTy], iTy)),
  new Tuple(`${M}_readTextTyped`, new Func([itemTy], sTy)),
  new Tuple(`${M}_readMetaFlagTyped`, new Func([itemTy], bTy)),
]);

const shapeList = [
  'adt,count,id,meta,score,text',
  'flag,tag',
  'label,val',
];
const shapes = setFromFoldable(foldableArray)(ordString)(shapeList);

const rustCode = codegenModuleWithOptions({
  threaded: false,
  moduleValues: emptySet,
  moduleExports: setFromFoldable(foldableArray)(ordString)([
    'Empty', 'Wrap', 'mkEmpty', 'mkWrap',
    'mkItem', 'mkMeta', 'mkMutBox', 'updateMutBox',
    'readScoreAny', 'readCountTyped', 'readTextTyped', 'readMetaFlagTyped',
  ]),
  fieldRenames: emptyMap,
  knownRecordShapes: shapes,
  jsonSchemas: false,
  jsonLayouts: false,
  jsonArrays: false,
  uncurriedFns: emptySet,
  externalStrBorrowFns: emptyMap,
})(emptyMap)(arities)(emptyMap)(coreMod)({
  name: M,
  foreign: emptySet,
  bindings: [
    { recursive: false, bindings: [new Tuple('mkEmpty', mkEmpty)] },
    { recursive: false, bindings: [new Tuple('mkWrap', mkWrap)] },
    { recursive: false, bindings: [new Tuple('mkItem', mkItem)] },
    { recursive: false, bindings: [new Tuple('mkMeta', mkMeta)] },
    { recursive: false, bindings: [new Tuple('mkMutBox', mkMutBox)] },
    { recursive: false, bindings: [new Tuple('updateMutBox', updateMutBox)] },
    { recursive: false, bindings: [new Tuple('readScoreAny', readScoreAny)] },
    { recursive: false, bindings: [new Tuple('readCountTyped', readCountTyped)] },
    { recursive: false, bindings: [new Tuple('readTextTyped', readTextTyped)] },
    { recursive: false, bindings: [new Tuple('readMetaFlagTyped', readMetaFlagTyped)] },
  ],
});

function makeUsage(arenaRecords) {
  return new Just({
    structs: emptySet,
    getMethods: emptySet,
    borrowMethods: emptySet,
    setMethods: emptySet,
    materializeMethods: emptySet,
    mutatedStructs: setFromFoldable(foldableArray)(ordString)(['Record_label_val']),
    pruneUnused: false,
    arenaRecords,
  });
}

test('structural assertions: #[cold] slow fallbacks and arena vs heap record allocation', () => {
  const arenaPrelude = codegenPreludeWithRenamesLayoutsAndUsage(makeUsage(true))(emptyMap)(emptyMap)(shapeList);
  const heapPrelude = codegenPreludeWithRenamesLayoutsAndUsage(makeUsage(false))(emptyMap)(emptyMap)(shapeList);

  // Cold fallback methods exist and are annotated #[cold] #[inline(never)]
  assert.match(arenaPrelude, /#\[cold\] #\[inline\(never\)\]\n\s+pub fn __purust_dyn_get_slow\(/);
  assert.match(arenaPrelude, /#\[cold\] #\[inline\(never\)\]\n\s+pub fn __purust_dyn_borrow_slow\(/);
  assert.match(arenaPrelude, /#\[cold\] #\[inline\(never\)\]\n\s+pub fn __purust_dyn_set_slow\(/);
  assert.match(arenaPrelude, /#\[cold\] #\[inline\(never\)\]\n\s+pub fn __purust_borrow_score_slow\(/);
  assert.match(arenaPrelude, /#\[cold\]\n\s+#\[inline\(never\)\]\n\s+pub fn __purust_materialize_Record_adt_count_id_meta_score_text\(/);
  assert.match(arenaPrelude, /pub fn get_score\(&self\) -> UnknownType \{\n[\s\S]*?self\.__purust_dyn_get_slow\("score"\)/);
  assert.match(arenaPrelude, /pub fn set_val\(&mut self, val: UnknownType\) \{\n[\s\S]*?self\.__purust_dyn_set_slow\("val", val\)/);

  // Non-mutated Record_adt_count_id_meta_score_text uses arena when arenaRecords=true, heap when false
  const itemImplArena = arenaPrelude.slice(arenaPrelude.indexOf('impl Record_adt_count_id_meta_score_text {'), arenaPrelude.indexOf('impl Record_flag_tag {'));
  assert.match(itemImplArena, /perceus_ptr::PerceusPtr::new_arena\(self\)/, 'non-mutated record must allocate in PhaseArena when arenaRecords=true');

  const itemImplHeap = heapPrelude.slice(heapPrelude.indexOf('impl Record_adt_count_id_meta_score_text {'), heapPrelude.indexOf('impl Record_flag_tag {'));
  assert.match(itemImplHeap, /perceus_ptr::PerceusPtr::new\(self\)/, 'non-mutated record must allocate on heap when arenaRecords=false');
  assert.doesNotMatch(itemImplHeap, /new_arena\(self\)/, 'arenaRecords=false opt-out must not use new_arena');

  // Mutated Record_label_val ALWAYS allocates on heap even when arenaRecords=true
  const mutImplArena = arenaPrelude.slice(arenaPrelude.indexOf('impl Record_label_val {'));
  assert.match(mutImplArena, /perceus_ptr::PerceusPtr::new\(self\)/, 'mutated record must allocate on heap for in-place COW reuse');
  assert.doesNotMatch(mutImplArena.slice(0, 600), /new_arena\(self\)/, 'mutated record must not use new_arena');
});

function runMode({ threaded, arenaRecords }) {
  const dir = mkdtempSync(join(tmpdir(), `purust-cold-rec-${threaded ? (arenaRecords ? 'arc-arena' : 'arc-heap') : 'rc'}-`));
  try {
    const preludeRaw = codegenPreludeWithRenamesLayoutsAndUsage(makeUsage(arenaRecords))(emptyMap)(emptyMap)(shapeList);
    const preludeSrc = threaded ? threadedPrelude(preludeRaw) : preludeRaw;
    const modSrc = threaded ? threadedRust(rustCode) : rustCode;
    const runtime = fileURLToPath(new URL('../../runtime/perceus_ptr/src/lib.rs', import.meta.url));
    const arenaGuardSetup = threaded
      ? 'let _phase_arena = perceus_ptr::PhaseArena::enter();'
      : '';
    const threadedCheck = threaded
      ? `
    // Verify immutable arena-allocated record can be safely read across threads.
    let shared_item = item_neg0.clone();
    let results = std::thread::scope(|s| {
        let h1 = s.spawn(|| ${M}_readCountTyped(shared_item.clone()));
        let h2 = s.spawn(|| ${M}_readTextTyped(shared_item.clone()));
        let h3 = s.spawn(|| ${M}_readMetaFlagTyped(shared_item.clone()));
        (h1.join().unwrap(), h2.join().unwrap(), h3.join().unwrap())
    });
    assert_eq!(results.0, i32::MIN as i64);
    assert_eq!(results.1.as_str(), "héllo-λ");
    assert_eq!(results.2, true);
`
      : '';
    const testHarness = `${preludeSrc}
extern crate self as purust_core;
#[path = ${JSON.stringify(runtime)}] mod perceus_ptr;

${modSrc}

fn main() {
    ${arenaGuardSetup}
    let s = |x: &str| PursString::from_std_string(x.to_string());

    // Multi-type records with IEEE-754 edge values (-0.0, NaN, +Inf, -Inf), Int extremes, UTF-8 String, Bool, ADT, newtype
    let m_true = ${M}_mkMeta(true, s("t"));
    let m_false = ${M}_mkMeta(false, s("f"));
    let item_neg0 = ${M}_mkItem(${M}_mkWrap(42), i32::MIN as i64, 7, m_true.clone(), -0.0_f64, s("héllo-λ"));
    let item_nan = ${M}_mkItem(${M}_mkEmpty(), i32::MAX as i64, 0, m_false.clone(), f64::NAN, s("nan"));
    let item_inf = ${M}_mkItem(${M}_mkWrap(-1), 0, -99, m_true.clone(), f64::INFINITY, s("inf"));
    let item_ninf = ${M}_mkItem(${M}_mkWrap(1), -1, 100, m_false.clone(), f64::NEG_INFINITY, s("ninf"));

    let sc_neg0 = ${M}_readScoreAny(item_neg0.clone());
    assert!(sc_neg0 == 0.0 && sc_neg0.is_sign_negative(), "-0.0 sign bit must be preserved");
    assert!(${M}_readScoreAny(item_nan.clone()).is_nan(), "NaN must be preserved");
    let sc_inf = ${M}_readScoreAny(item_inf.clone());
    assert!(sc_inf.is_infinite() && sc_inf.is_sign_positive(), "+Inf must be preserved");
    let sc_ninf = ${M}_readScoreAny(item_ninf.clone());
    assert!(sc_ninf.is_infinite() && sc_ninf.is_sign_negative(), "-Inf must be preserved");

    assert_eq!(${M}_readCountTyped(item_neg0.clone()), i32::MIN as i64);
    assert_eq!(${M}_readCountTyped(item_nan.clone()), i32::MAX as i64);
    assert_eq!(${M}_readTextTyped(item_neg0.clone()).as_str(), "héllo-λ");
    assert_eq!(${M}_readMetaFlagTyped(item_neg0.clone()), true);
    assert_eq!(${M}_readMetaFlagTyped(item_nan.clone()), false);

    // Mutated record update (heap-allocated even when arenaRecords=true)
    let box0 = ${M}_mkMutBox(s("alpha"), 10);
    let box1 = ${M}_updateMutBox(box0.clone(), 99);
    assert_eq!(box0.get_val().unwrap_int(), 10, "original persistent record unchanged");
    assert_eq!(box1.get_val().unwrap_int(), 99, "updated record has new value");
    assert_eq!(box1.get_label().unwrap_purs_string().as_str(), "alpha");

    // Widened DynamicRecord exercising #[cold] slow paths:
    // __purust_dyn_get_slow, __purust_dyn_borrow_slow, __purust_dyn_set_slow, __purust_materialize_*
    let mut widened = box1.clone();
    widened.__purust_dyn_set_slow("extra", Value::Number(-0.0_f64));
    assert!(matches!(widened, Value::DynamicRecord(_)), "setting unknown field must widen to Value::DynamicRecord");
    let extra_val = widened.__purust_dyn_get_slow("extra").unwrap_number();
    assert!(extra_val == 0.0 && extra_val.is_sign_negative());
    assert_eq!(widened.__purust_dyn_borrow_slow("label").unwrap_purs_string().as_str(), "alpha");
    assert_eq!(widened.get_val().unwrap_int(), 99);
    widened.set_val(Value::Int(123));
    assert_eq!(widened.get_val().unwrap_int(), 123);

    // Widened DynamicRecord carrying item fields passed to typed accessor -> cold fallback path!
    let mut dyn_item = item_neg0.clone();
    dyn_item.__purust_dyn_set_slow("extra_field", Value::Bool(true));
    assert!(matches!(dyn_item, Value::DynamicRecord(_)));
    let dyn_sc = ${M}_readScoreAny(dyn_item.clone());
    assert!(dyn_sc == 0.0 && dyn_sc.is_sign_negative());
    assert_eq!(${M}_readCountTyped(dyn_item.clone()), i32::MIN as i64);
    assert_eq!(${M}_readTextTyped(dyn_item.clone()).as_str(), "héllo-λ");
    assert_eq!(${M}_readMetaFlagTyped(dyn_item.clone()), true);
    let materialized = dyn_item.__purust_materialize_Record_adt_count_id_meta_score_text();
    assert_eq!(materialized.count.as_ref().unwrap().unwrap_int(), i32::MIN as i64);

    ${threadedCheck}
    println!("OK");
}
`;
    const mainPath = join(dir, 'main.rs');
    const binPath = join(dir, 'test_bin');
    writeFileSync(mainPath, testHarness);
    const r2 = spawnSync('rustc', [
      '--edition=2021', '-O',
      ...(threaded ? ['--cfg', 'feature="threaded"'] : []),
      mainPath, '-o', binPath,
    ], { encoding: 'utf8' });
    assert.equal(r2.status, 0, `rustc failed:\n${r2.stderr}`);
    const run = spawnSync(binPath, [], { encoding: 'utf8' });
    assert.equal(run.status, 0, run.stderr);
    assert.equal(run.stdout.trim(), 'OK');
  } finally {
    rmSync(dir, { recursive: true, force: true });
  }
}

test('cold record fallbacks execute across all types in Rc mode', () => {
  runMode({ threaded: false, arenaRecords: false });
});

test('cold record fallbacks & arena records execute across all types in Arc (--threaded) default mode', () => {
  runMode({ threaded: true, arenaRecords: true });
});

test('cold record fallbacks execute across all types in Arc (--threaded) with arenaRecords=false opt-out', () => {
  runMode({ threaded: true, arenaRecords: false });
});
