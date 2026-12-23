// Multi-type regression test (Rc + Arc/--threaded) for reclaimable PhaseArena:
// 1. Multi-ctor immutable ADTs emit `purust_impl_arena_adt!` -> `purust_impl_perceus_arena_adt!`
//    while 1-ctor ADTs (`Cursor`) keep `purust_impl_adt!` -> `purust_impl_perceus_adt!`.
// 2. Non-mutated boxed records emit `PerceusPtr::new_arena`, while mutated records
//    (`U:<struct>` from `make_mut_in_value` / `try_unique_mut_in_value`) keep `PerceusPtr::new`.
// 3. Multi-type payloads (Int, Number including NaN/-0.0/±Inf, String, Boolean, Record, ADT),
//    `with_immortal_heap` pausing, COW `make_mut`, multi-thread sharing, and full payload
//    destructor reclamation on `PhaseArena` drop.
import assert from 'node:assert/strict';
import { mkdtempSync, writeFileSync, rmSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { spawnSync } from 'node:child_process';
import { fileURLToPath } from 'node:url';
import { codegenModuleWithOptions } from '../../output/Purust.CodeGen/index.js';
import { codegenPreludeWithRenamesLayoutsAndUsage } from '../../output/Purust.CodeGen.TypeRepr/index.js';
import { extractModulePerceusInfo, computePerceusPlan } from '../../output/Purust.PerceusLowering/index.js';
import { parseCoreUsageTokens, scanPurustCoreUsageRaw } from '../../output/Purust.Threading/index.js';
import { threadedModuleRust, threadedPrelude, threadedRust } from '../../src/Purust/Threading.js';
import { empty as emptyMap, insert } from '../../output/Data.Map/index.js';
import { fromFoldable as setFromFoldable } from '../../output/Data.Set/index.js';
import { foldableArray } from '../../output/Data.Foldable/index.js';
import { Just, Nothing } from '../../output/Data.Maybe/index.js';
import { ordString } from '../../output/Data.Ord/index.js';
import { Tuple } from '../../output/Data.Tuple/index.js';
import {
  ADT, Any, Boolean as BoolTy, Func, Int, LitRecord,
  Prop, Qualified, Record, Row, String as StrTy, SumType,
} from '../../output/PureScript.Backend.Optimizer.CoreFn/index.js';
import {
  Abs, Accessor, CtorSaturated, GetProp, Lit, Local, Typed, Update,
} from '../../output/PureScript.Backend.Optimizer.Syntax/index.js';

const M = 'PhaseArenaTest';
const iTy = Int.value;
const bTy = BoolTy.value;
const sTy = StrTy.value;
const anyTy = Any.value;
const exprTy = new ADT('Expr', [M, 'Expr'], []);
const cursorTy = new ADT('Cursor', [M, 'Cursor'], []);
const immRecTy = new Record(new Row([
  new Tuple('flag', bTy),
  new Tuple('label', sTy),
  new Tuple('val', anyTy),
], Nothing.value));
const mutRecTy = new Record(new Row([
  new Tuple('a', iTy),
  new Tuple('b', anyTy),
], Nothing.value));

const q = (mod, name) => new Qualified(mod === null ? Nothing.value : new Just(mod), name);
const param = (name, lvl) => new Tuple(new Just(name), lvl);
const loc = (name, lvl) => new Local(new Just(name), lvl);

const mkLeaf = new Abs(
  [param('x', 0)],
  new CtorSaturated(q(M, 'Leaf'), SumType.value, 'Expr', 'Leaf', [new Tuple('value0', loc('x', 0))]),
);
const mkPair = new Abs(
  [param('l', 0), param('r', 1)],
  new CtorSaturated(q(M, 'Pair'), SumType.value, 'Expr', 'Pair', [
    new Tuple('value0', loc('l', 0)),
    new Tuple('value1', loc('r', 1)),
  ]),
);
const mkCursor = new Abs(
  [param('pos', 0), param('payload', 1)],
  new CtorSaturated(q(M, 'Cursor'), SumType.value, 'Cursor', 'Cursor', [
    new Tuple('value0', loc('pos', 0)),
    new Tuple('value1', loc('payload', 1)),
  ]),
);
const mkImmRec = new Abs(
  [param('flag', 0), param('label', 1), param('val', 2)],
  new Lit(new LitRecord([
    new Prop('flag', loc('flag', 0)),
    new Prop('label', loc('label', 1)),
    new Prop('val', loc('val', 2)),
  ])),
);
const mkMutRec = new Abs(
  [param('a', 0), param('b', 1)],
  new Lit(new LitRecord([
    new Prop('a', loc('a', 0)),
    new Prop('b', loc('b', 1)),
  ])),
);
const bumpMutRec = new Abs(
  [param('r', 0), param('next', 1)],
  new Update(new Typed(mutRecTy, loc('r', 0)), [
    new Prop('a', loc('next', 1)),
    new Prop('b', loc('next', 1)),
  ]),
);
const readImmVal = new Abs(
  [param('r', 0)],
  new Accessor(loc('r', 0), new GetProp('val')),
);

let arities = emptyMap;
arities = insert(ordString)(`${M}_Leaf`)(new Func([anyTy], exprTy))(arities);
arities = insert(ordString)(`${M}_Pair`)(new Func([exprTy, exprTy], exprTy))(arities);
arities = insert(ordString)(`${M}_Cursor`)(new Func([iTy, anyTy], cursorTy))(arities);
arities = insert(ordString)(`${M}_mkLeaf`)(new Func([anyTy], exprTy))(arities);
arities = insert(ordString)(`${M}_mkPair`)(new Func([exprTy, exprTy], exprTy))(arities);
arities = insert(ordString)(`${M}_mkCursor`)(new Func([iTy, anyTy], cursorTy))(arities);
arities = insert(ordString)(`${M}_mkImmRec`)(new Func([bTy, sTy, anyTy], immRecTy))(arities);
arities = insert(ordString)(`${M}_mkMutRec`)(new Func([iTy, anyTy], mutRecTy))(arities);
arities = insert(ordString)(`${M}_bumpMutRec`)(new Func([mutRecTy, iTy], mutRecTy))(arities);
arities = insert(ordString)(`${M}_readImmVal`)(new Func([immRecTy], anyTy))(arities);

const dataDecls = [
  { name: 'Expr', constructors: [
    { name: 'Leaf', fields: [anyTy] },
    { name: 'Pair', fields: [exprTy, exprTy] },
  ] },
  { name: 'Cursor', constructors: [
    { name: 'Cursor', fields: [iTy, anyTy] },
  ] },
];

const shapes = ['a,b', 'flag,label,val'];
const emptySet = setFromFoldable(foldableArray)(ordString)([]);
const knownShapesSet = setFromFoldable(foldableArray)(ordString)(shapes);
const generated = codegenModuleWithOptions({
  threaded: false,
  moduleValues: emptySet,
  moduleExports: emptySet,
  fieldRenames: emptyMap,
  knownRecordShapes: knownShapesSet,
  jsonSchemas: true,
  jsonLayouts: true,
  jsonArrays: true,
  uncurriedFns: emptySet,
  externalStrBorrowFns: emptyMap,
})(emptySet)(arities)(emptyMap)({ name: M, dataDecls, classDecls: [] })({
  name: M,
  imports: [],
  exports: ['mkLeaf', 'mkPair', 'mkCursor', 'mkImmRec', 'mkMutRec', 'bumpMutRec', 'readImmVal'],
  bindings: [{
    recursive: false,
    bindings: [
      new Tuple('mkLeaf', mkLeaf),
      new Tuple('mkPair', mkPair),
      new Tuple('mkCursor', mkCursor),
      new Tuple('mkImmRec', mkImmRec),
      new Tuple('mkMutRec', mkMutRec),
      new Tuple('bumpMutRec', bumpMutRec),
      new Tuple('readImmVal', readImmVal),
    ],
  }],
});

// Codegen assertions: Expr gets arena ADT macro, Cursor keeps standard ADT macro.
assert.match(generated, /purust_core::purust_impl_arena_adt!\(Expr\);/, `expected arena ADT macro for Expr:\n${generated}`);
assert.match(generated, /purust_core::purust_impl_adt!\(Cursor\);/, `expected standard ADT macro for 1-ctor Cursor:\n${generated}`);
assert.doesNotMatch(generated, /purust_impl_arena_adt!\(Cursor\)/, `1-ctor Cursor must not use arena macro:\n${generated}`);

// Perceus lowering must rewrite Expr -> purust_impl_perceus_arena_adt! and Cursor -> purust_impl_perceus_adt!.
const pInfo = extractModulePerceusInfo(M)(generated);
const pPlan = computePerceusPlan(insert(ordString)(M)(pInfo)(emptyMap));
const threadedMod = threadedModuleRust(M)(pPlan.perceusTypes)(false)(generated);
assert.match(threadedMod, /purust_core::purust_impl_perceus_arena_adt!\(Expr\);/, `expected perceus arena macro for Expr:\n${threadedMod}`);
assert.match(threadedMod, /purust_core::purust_impl_perceus_adt!\(Cursor\);/, `expected perceus standard macro for Cursor:\n${threadedMod}`);

// Usage scanner must detect mutated Record_a_b (U:Record_a_b) and keep Record_flag_label_val arena-eligible.
const usageTokens = scanPurustCoreUsageRaw([generated]);
assert.ok(usageTokens.includes('U:Record_a_b'), `expected U:Record_a_b in usage tokens: ${usageTokens.join(', ')}`);
assert.ok(!usageTokens.includes('U:Record_flag_label_val'), `Record_flag_label_val must not be marked mutated: ${usageTokens.join(', ')}`);
const usage = { ...parseCoreUsageTokens(usageTokens), pruneUnused: false, arenaRecords: true };
const threadedCore = threadedPrelude(codegenPreludeWithRenamesLayoutsAndUsage(new Just(usage))(emptyMap)(emptyMap)(shapes));
assert.match(
  threadedCore,
  /impl Record_flag_label_val[\s\S]*?PerceusPtr::new_arena\(self\)/,
  'immutable Record_flag_label_val must allocate via PerceusPtr::new_arena',
);
assert.match(
  threadedCore,
  /impl Record_a_b[\s\S]*?PerceusPtr::new\(self\)/,
  'mutated Record_a_b must allocate via PerceusPtr::new',
);

const runtime = fileURLToPath(new URL('../../runtime/perceus_ptr/src/lib.rs', import.meta.url));
const makeHarness = (modCode, isThreaded) => `extern crate self as purust_core;
#[path = ${JSON.stringify(runtime)}]
mod perceus_ptr;

${modCode}

struct TrackDrop(std::sync::Arc<std::sync::atomic::AtomicUsize>);
impl Drop for TrackDrop {
    fn drop(&mut self) {
        self.0.fetch_add(1, std::sync::atomic::Ordering::SeqCst);
    }
}

fn check_payload(payload: Value, verify: impl Fn(&Value)) {
    let rec = PhaseArenaTest_mkImmRec(true, PursString::from_str_slice("lbl"), payload.clone());
    let got = PhaseArenaTest_readImmVal(rec.clone());
    verify(&got);
    let leaf = PhaseArenaTest_mkLeaf(payload);
    match leaf.as_ref() {
        Expr::Leaf(v) => verify(v),
        _ => panic!("expected Leaf"),
    }
}

fn main() {
    let drops = std::sync::Arc::new(std::sync::atomic::AtomicUsize::new(0));
    let _escaped = {
        let _arena = perceus_ptr::PhaseArena::enter();

        // 1. Multi-type payloads (Int, Number incl. NaN/-0.0/±Inf, String, Boolean, Record, ADT)
        check_payload(mk_int(-42), |v| assert_eq!(v.unwrap_int(), -42));
        check_payload(mk_number(f64::NAN), |v| assert!(v.unwrap_number().is_nan()));
        check_payload(mk_number(-0.0), |v| { let n = v.unwrap_number(); assert!(n == 0.0 && n.is_sign_negative()); });
        check_payload(mk_number(f64::INFINITY), |v| assert!(v.unwrap_number().is_infinite() && v.unwrap_number().is_sign_positive()));
        check_payload(mk_number(f64::NEG_INFINITY), |v| assert!(v.unwrap_number().is_infinite() && v.unwrap_number().is_sign_negative()));
        check_payload(mk_shared_string("arena-str".to_string()), |v| assert_eq!(v.unwrap_string_ref(), "arena-str"));
        check_payload(mk_bool(false), |v| assert!(!v.unwrap_bool()));
        check_payload(
            Record_a_b::into_value(Record_a_b { a: Some(mk_int(1)), b: Some(mk_bool(true)) }),
            |v| assert_eq!(v.get_a().unwrap_int(), 1),
        );
        let nested = PhaseArenaTest_mkPair(PhaseArenaTest_mkLeaf(mk_int(10)), PhaseArenaTest_mkLeaf(mk_int(20)));
        ${isThreaded ? `
        // In threaded mode, Expr is PerceusPtr with STICKY_COUNT inside the arena; Cursor stays count=1.
        assert_eq!(perceus_ptr::PerceusPtr::strong_count(&nested), perceus_ptr::PerceusPtr::<Expr>::STICKY_COUNT as usize);
        let cur = PhaseArenaTest_mkCursor(1, mk_int(2));
        assert_eq!(perceus_ptr::PerceusPtr::strong_count(&cur), 1);
        assert!(cur.is_unique());

        // with_immortal_heap pauses the arena so immortal allocations survive arena drop.
        let immortal_leaf = purust_core::module_values::with_immortal_heap(|| PhaseArenaTest_mkLeaf(mk_int(777)));
        assert_eq!(perceus_ptr::PerceusPtr::strong_count(&immortal_leaf), 1);

        // Mutated Record_a_b stays unique and updates in-place; immutable Record_flag_label_val COW-clones cleanly.
        let mut imm = PhaseArenaTest_mkImmRec(true, PursString::from_str_slice("orig"), mk_int(5));
        let imm_copy = imm.clone();
        {
            let m = Record_flag_label_val::make_mut_in_value(&mut imm).expect("Record_flag_label_val");
            m.val = Some(mk_int(99));
        }
        assert_eq!(PhaseArenaTest_readImmVal(imm).unwrap_int(), 99);
        assert_eq!(PhaseArenaTest_readImmVal(imm_copy).unwrap_int(), 5);

        let mut_rec = Record_a_b::into_value(Record_a_b { a: Some(mk_int(1)), b: Some(mk_int(2)) });
        let bumped = PhaseArenaTest_bumpMutRec(mut_rec, 3);
        assert_eq!(bumped.get_a().unwrap_int(), 3);

        // Cross-thread sharing + cloning of arena-allocated ADT & record.
        let shared_expr = nested.clone();
        let shared_rec = PhaseArenaTest_mkImmRec(false, PursString::from_str_slice("mt"), mk_int(55));
        let mut handles = Vec::new();
        for _ in 0..4 {
            let e = shared_expr.clone();
            let r = shared_rec.clone();
            handles.push(std::thread::spawn(move || {
                for _ in 0..64 {
                    let _e2 = e.clone();
                    let _r2 = r.clone();
                    assert_eq!(PhaseArenaTest_readImmVal(_r2).unwrap_int(), 55);
                }
                let local_leaf = PhaseArenaTest_mkLeaf(mk_int(9));
                assert_eq!(perceus_ptr::PerceusPtr::strong_count(&local_leaf), perceus_ptr::PerceusPtr::<Expr>::STICKY_COUNT as usize);
            }));
        }
        for h in handles { h.join().unwrap(); }
        ` : `
        let mut_rec = Record_a_b::into_value(Record_a_b { a: Some(mk_int(1)), b: Some(mk_int(2)) });
        let bumped = PhaseArenaTest_bumpMutRec(mut_rec, 3);
        assert_eq!(bumped.get_a().unwrap_int(), 3);
        let _ = nested;
        `}

        // Verify arena payload destructors run on PhaseArena drop!
        {
            let payload = Value::Class(std::rc::Rc::new(TrackDrop(drops.clone())));
            let _arena_rec = PhaseArenaTest_mkImmRec(true, PursString::from_str_slice("drop"), payload);
            let payload2 = Value::Class(std::rc::Rc::new(TrackDrop(drops.clone())));
            let _arena_leaf = PhaseArenaTest_mkLeaf(payload2);
            ${isThreaded ? `assert_eq!(drops.load(std::sync::atomic::Ordering::SeqCst), 0);` : ''}
        }
        ${isThreaded ? 'immortal_leaf' : '()'}
    };
    assert_eq!(drops.load(std::sync::atomic::Ordering::SeqCst), 2, "all arena payloads must drop when PhaseArena exits");
    ${isThreaded ? `
    // Immortal leaf allocated while paused must remain valid after arena drop!
    match _escaped.as_ref() {
        Expr::Leaf(v) => assert_eq!(v.unwrap_int(), 777),
        _ => panic!("immortal leaf corrupted"),
    }
    ` : ''}
}
`;

const dir = mkdtempSync(join(tmpdir(), 'purust-phase-arena-'));
try {
  const source = join(dir, 'test.rs');
  const binary = join(dir, 'test');
  for (const threaded of [false, true]) {
    const coreUsage = { ...usage, arenaRecords: threaded };
    const rawCore = codegenPreludeWithRenamesLayoutsAndUsage(new Just(coreUsage))(emptyMap)(emptyMap)(shapes);
    const core = threaded ? threadedPrelude(rawCore) : rawCore;
    const modSrc = threaded ? threadedMod : generated;
    const body = makeHarness(modSrc, threaded);
    const full = core + '\n' + (threaded ? threadedRust(body) : body);
    writeFileSync(source, full);
    const flags = threaded ? ['--cfg', 'feature="threaded"'] : [];
    for (const [command, args] of [['rustc', ['--edition=2021', ...flags, source, '-o', binary]], [binary, []]]) {
      const result = spawnSync(command, args, { encoding: 'utf8', timeout: 30000 });
      assert.equal(result.status, 0, `${command} (threaded=${threaded}): ${result.error ?? ''}\n${result.stdout}\n${result.stderr}`);
    }
  }
  console.log('PhaseArena codegen + runtime test passed across Int, Number (NaN/-0.0/±Inf), String, Boolean, Record, ADT, pause, COW, multithreading, and drop reclamation in Rc and Arc modes.');
} finally {
  rmSync(dir, { recursive: true, force: true });
}
