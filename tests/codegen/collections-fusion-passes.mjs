// Generalized regression tests for Sprint optimization passes under both Rc and Arc:
// - Fast u32 positive-divisor OpMod (exact across all i64/i32 edge cases)
// - FieldKey::Inline SSO + PurustFxHasher (<=22B, 23B, long, UTF-8 keys)
// - Invariant record field hoisting & TCO scalar record params (0-iter peel,
//   simultaneous swap, read-only &str/Int, Perceus uniqueness)
// - In-place TRMC List filter (unique = 0 allocs, shared = immutable original,
//   partially shared suffix, empty list skips Int capture unwrap, inverted branch
//   order, closure predicate, monomorphic IntList, 50k elements stack-safe,
//   and cross-thread Arc sharing in threaded mode).
import assert from 'node:assert/strict';
import { mkdtempSync, writeFileSync, rmSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { spawnSync } from 'node:child_process';
import { fileURLToPath } from 'node:url';
import { codegenModule, codegenPrelude } from '../../output/Purust.CodeGen/index.js';
import { empty as emptyMap, fromFoldable as mapFromFoldable } from '../../output/Data.Map/index.js';
import { empty as emptySet, fromFoldable as setFromFoldable } from '../../output/Data.Set/index.js';
import { foldableArray } from '../../output/Data.Foldable/index.js';
import { ordString } from '../../output/Data.Ord/index.js';
import { Just, Nothing } from '../../output/Data.Maybe/index.js';
import { Tuple } from '../../output/Data.Tuple/index.js';
import {
  ADT, Any, Boolean as Bool, Func, Int, LitBoolean, LitInt, LitRecord,
  Prop, Qualified, Record, Row, String as StrTy,
} from '../../output/PureScript.Backend.Optimizer.CoreFn/index.js';
import {
  Abs, Accessor, App, Branch, CtorSaturated, GetCtorField, GetProp,
  Let, LetRec, Lit, Local, Op1, Op2, OpAdd, OpBooleanNot, OpEq, OpIntNum,
  OpIntOrd, OpIsTag, OpMod, OpSubtract, Pair, PrimOp, Typed, Update, Var,
} from '../../output/PureScript.Backend.Optimizer.Syntax/index.js';
import { threadedPrelude, threadedRust } from '../../src/Purust/Threading.js';

const M = 'GenOpt';
const iTy = Int.value;
const bTy = Bool.value;
const sTy = StrTy.value;
const anyTy = Any.value;
const listTy = new ADT('List', [M, 'List'], [anyTy]);
const intListTy = new ADT('IntList', [M, 'IntList'], []);
const recSwapTy = new Record(new Row([new Tuple('r0', iTy), new Tuple('r1', iTy), new Tuple('tag', sTy)], Nothing.value));

const q = (name, mod = M) => new Qualified(mod === null ? Nothing.value : new Just(mod), name);
const typed = (t, e) => new Typed(t, e);
const p = (name, lvl) => new Tuple(new Just(name), lvl);
const loc = (t, name, lvl) => typed(t, new Local(new Just(name), lvl));
const litI = n => typed(iTy, new Lit(new LitInt(n)));
const binI = (op, a, b) => typed(iTy, new PrimOp(new Op2(new OpIntNum(op), a, b)));
const eqI = (a, b) => typed(bTy, new PrimOp(new Op2(new OpIntOrd(OpEq.value), a, b)));
const notB = a => typed(bTy, new PrimOp(new Op1(OpBooleanNot.value, a)));
const isTag = (ctor, a) => typed(bTy, new PrimOp(new Op1(new OpIsTag(q(ctor)), a)));
const ctorField = (tyName, ctor, idx, fTy, base) =>
  typed(fTy, new Accessor(base, new GetCtorField(q(tyName), 'Product', tyName, ctor, `value${idx}`, idx)));
const getProp = (fTy, base, k) => typed(fTy, new Accessor(base, new GetProp(k)));
const ctorSat = (tyName, ctor, retTy, fields) =>
  typed(retTy, new CtorSaturated(q(tyName), 'Product', tyName, ctor, fields));

// 1. Fast u32 OpMod
const modFn = typed(new Func([iTy, iTy], iTy), new Abs([p('a', 0), p('b', 1)],
  binI(OpMod.value, loc(iTy, 'a', 0), loc(iTy, 'b', 1))));

// 2. Invariant record hoisting + TCO scalar record simultaneous swap (r0 = s.r1 + cfg.step, r1 = s.r0)
const cfgTy = new Record(new Row([new Tuple('step', iTy), new Tuple('label', sTy)], Nothing.value));
const swapRecTy = new Func([iTy, cfgTy, recSwapTy], recSwapTy);
const swapRec = typed(swapRecTy, new Abs([p('n', 0), p('cfg', 1), p('st', 2)],
  typed(recSwapTy, new Branch([new Pair(eqI(loc(iTy, 'n', 0), litI(0)), loc(recSwapTy, 'st', 2))],
    typed(recSwapTy, new App(new Var(q('swapRec')), [
      binI(OpSubtract.value, loc(iTy, 'n', 0), litI(1)),
      loc(cfgTy, 'cfg', 1),
      typed(recSwapTy, new Update(loc(recSwapTy, 'st', 2), [
        new Prop('r0', binI(OpAdd.value, getProp(iTy, loc(recSwapTy, 'st', 2), 'r1'), getProp(iTy, loc(cfgTy, 'cfg', 1), 'step'))),
        new Prop('r1', getProp(iTy, loc(recSwapTy, 'st', 2), 'r0')),
      ])),
    ]))))));

// 4a. In-place TRMC List filter with Int capture (poly List, like sieve filter)
const filterDivByTy = new Func([anyTy, listTy], listTy);
const filterDivBy = typed(filterDivByTy, new Abs([p('d', 0), p('xs0', 1)],
  typed(listTy, new LetRec(10, [new Tuple('go', typed(new Func([listTy], listTy),
    new Abs([p('xs', 11)],
      typed(listTy, new Branch([new Pair(isTag('Nil', loc(listTy, 'xs', 11)), loc(listTy, 'xs', 11))],
        typed(listTy, new Branch([new Pair(
          notB(eqI(binI(OpMod.value, ctorField('List', 'Cons', 0, anyTy, loc(listTy, 'xs', 11)), loc(anyTy, 'd', 0)), litI(0))),
          ctorSat('List', 'Cons', listTy, [
            new Tuple('value0', ctorField('List', 'Cons', 0, anyTy, loc(listTy, 'xs', 11))),
            new Tuple('value1', typed(listTy, new App(loc(new Func([listTy], listTy), 'go', 10), [ctorField('List', 'Cons', 1, listTy, loc(listTy, 'xs', 11))]))),
          ]),
        )],
        typed(listTy, new App(loc(new Func([listTy], listTy), 'go', 10), [ctorField('List', 'Cons', 1, listTy, loc(listTy, 'xs', 11))])))))))))],
    typed(listTy, new App(loc(new Func([listTy], listTy), 'go', 10), [loc(listTy, 'xs0', 1)]))))));

// 4b. In-place TRMC List filter with INVERTED branch order (drop on true, keep on false) & closure predicate
const filterDropIfTy = new Func([new Func([anyTy], bTy), listTy], listTy);
const filterDropIf = typed(filterDropIfTy, new Abs([p('pred', 0), p('xs0', 1)],
  typed(listTy, new LetRec(20, [new Tuple('go', typed(new Func([listTy], listTy),
    new Abs([p('xs', 21)],
      typed(listTy, new Branch([new Pair(isTag('Nil', loc(listTy, 'xs', 21)), ctorSat('List', 'Nil', listTy, []))],
        typed(listTy, new Branch([new Pair(
          typed(bTy, new App(loc(new Func([anyTy], bTy), 'pred', 0), [ctorField('List', 'Cons', 0, anyTy, loc(listTy, 'xs', 21))])),
          typed(listTy, new App(loc(new Func([listTy], listTy), 'go', 20), [ctorField('List', 'Cons', 1, listTy, loc(listTy, 'xs', 21))])),
        )],
        ctorSat('List', 'Cons', listTy, [
          new Tuple('value0', ctorField('List', 'Cons', 0, anyTy, loc(listTy, 'xs', 21))),
          new Tuple('value1', typed(listTy, new App(loc(new Func([listTy], listTy), 'go', 20), [ctorField('List', 'Cons', 1, listTy, loc(listTy, 'xs', 21))]))),
        ]))))))))],
    typed(listTy, new App(loc(new Func([listTy], listTy), 'go', 20), [loc(listTy, 'xs0', 1)]))))));

// 4c. In-place TRMC filter on a MONOMORPHIC IntList ADT (with Let-bound head & tail)
const filterIntListTy = new Func([iTy, intListTy], intListTy);
const ilGoCall = typed(intListTy, new App(loc(new Func([intListTy], intListTy), 'go', 30), [loc(intListTy, 't', 33)]));
const ilConsKeep = ctorSat('IntList', 'ICons', intListTy, [
  new Tuple('value0', loc(iTy, 'h', 32)),
  new Tuple('value1', ilGoCall),
]);
const ilConsBranch = typed(intListTy, new Branch([
  new Pair(eqI(binI(OpMod.value, loc(iTy, 'h', 32), loc(iTy, 'd', 0)), litI(0)), ilConsKeep),
], ilGoCall));
const ilLetT = typed(intListTy, new Let(new Just('t'), 33, ctorField('IntList', 'ICons', 1, intListTy, loc(intListTy, 'xs', 31)), ilConsBranch));
const ilLetH = typed(intListTy, new Let(new Just('h'), 32, ctorField('IntList', 'ICons', 0, iTy, loc(intListTy, 'xs', 31)), ilLetT));
const ilOuterBranch = typed(intListTy, new Branch([new Pair(isTag('INil', loc(intListTy, 'xs', 31)), loc(intListTy, 'xs', 31))], ilLetH));
const filterIntList = typed(filterIntListTy, new Abs([p('d', 0), p('xs0', 1)],
  typed(intListTy, new LetRec(30, [new Tuple('go', typed(new Func([intListTy], intListTy), new Abs([p('xs', 31)], ilOuterBranch)))],
    typed(intListTy, new App(loc(new Func([intListTy], intListTy), 'go', 30), [loc(intListTy, 'xs0', 1)]))))));

const arities = mapFromFoldable(ordString)(foldableArray)([
  new Tuple(`${M}_Nil`, listTy),
  new Tuple(`${M}_Cons`, new Func([anyTy, listTy], listTy)),
  new Tuple(`${M}_INil`, intListTy),
  new Tuple(`${M}_ICons`, new Func([iTy, intListTy], intListTy)),
  new Tuple(`${M}_modFn`, new Func([iTy, iTy], iTy)),
  new Tuple(`${M}_swapRec`, swapRecTy),
  new Tuple(`${M}_filterDivBy`, filterDivByTy),
  new Tuple(`${M}_filterDropIf`, filterDropIfTy),
  new Tuple(`${M}_filterIntList`, filterIntListTy),
]);

const dataDecls = [
  { name: 'List', vars: [], constructors: [{ name: 'Nil', fields: [] }, { name: 'Cons', fields: [anyTy, listTy] }] },
  { name: 'IntList', vars: [], constructors: [{ name: 'INil', fields: [] }, { name: 'ICons', fields: [iTy, intListTy] }] },
];

const generated = codegenModule(arities)(emptyMap)(
  { name: M, dataDecls, classDecls: [] },
)({
  name: M,
  foreign: emptyMap,
  dataDecls,
  bindings: [
    { recursive: false, bindings: [new Tuple('modFn', modFn)] },
    { recursive: true, bindings: [new Tuple('swapRec', swapRec)] },
    { recursive: false, bindings: [
      new Tuple('filterDivBy', filterDivBy),
      new Tuple('filterDropIf', filterDropIf),
      new Tuple('filterIntList', filterIntList),
    ] },
  ],
});

// Structural assertions verifying the passes actually fired!
assert.match(generated, /u32::MAX as u64/, 'OpMod must emit u32 positive-divisor fast path');
assert.match(generated, /__trmc_head/, 'TRMC List filter must lower to iterative pointer-splicing loop');
assert.match(generated, /let purs_local_\d+: i64 = \(purs_local_\d+\)\.unwrap_int\(\);/, 'TRMC filter must hoist Any-typed Int capture once');
assert.match(generated, /__tsr_/, 'swapRec must scalarize simultaneous-swap record parameters');

const shapes = setFromFoldable(foldableArray)(ordString)(['label,step', 'r0,r1,tag']);
const runtime = fileURLToPath(new URL('../../runtime/perceus_ptr/src/lib.rs', import.meta.url));

function harness(threaded) {
  const prelude = threaded ? threadedPrelude(codegenPrelude(shapes)) : codegenPrelude(shapes);
  const body = threaded ? threadedRust(generated) : generated;
  const rc = threaded ? 'std::sync::Arc' : 'std::rc::Rc';
  const threadTest = threaded ? `
    // Verify Arc TRMC filter across threads (shared original stays immutable on other thread)
    let shared_arc = mk_list(&(1..=200).collect::<Vec<_>>());
    let shared_clone = ${rc}::clone(&shared_arc);
    let handle = std::thread::spawn(move || {
        let filtered = GenOpt_filterDivBy(mk_int(3), shared_clone);
        collect_list(&filtered)
    });
    let res = handle.join().unwrap();
    let expected: Vec<i64> = (1..=200).filter(|x| x % 3 != 0).collect();
    assert_eq!(res, expected);
    assert_eq!(collect_list(&shared_arc), (1..=200).collect::<Vec<_>>());
  ` : '';

  return `${prelude}
use std::alloc::{GlobalAlloc, Layout, System};
use std::sync::atomic::{AtomicBool, AtomicUsize, Ordering};
struct Counter;
static TRACK: AtomicBool = AtomicBool::new(false);
static ALLOCS: AtomicUsize = AtomicUsize::new(0);
unsafe impl GlobalAlloc for Counter {
    unsafe fn alloc(&self, layout: Layout) -> *mut u8 {
        if TRACK.load(Ordering::Relaxed) { ALLOCS.fetch_add(1, Ordering::Relaxed); }
        System.alloc(layout)
    }
    unsafe fn dealloc(&self, p: *mut u8, layout: Layout) { System.dealloc(p, layout); }
}
#[global_allocator] static ALLOCATOR: Counter = Counter;

extern crate self as purust_core;
#[path = ${JSON.stringify(runtime)}] mod perceus_ptr;
${body}

fn mk_list(xs: &[i64]) -> ${rc}<List> {
    let mut cur = ${rc}::new(List::Nil);
    for &x in xs.iter().rev() {
        cur = ${rc}::new(List::Cons(mk_int(x), cur));
    }
    cur
}
fn collect_list(mut xs: &List) -> Vec<i64> {
    let mut out = Vec::new();
    while let List::Cons(ref h, ref t) = *xs {
        out.push(h.unwrap_int());
        xs = t.as_ref();
    }
    out
}
fn mk_int_list(xs: &[i64]) -> ${rc}<IntList> {
    let mut cur = ${rc}::new(IntList::INil);
    for &x in xs.iter().rev() {
        cur = ${rc}::new(IntList::ICons(x, cur));
    }
    cur
}
fn collect_int_list(mut xs: &IntList) -> Vec<i64> {
    let mut out = Vec::new();
    while let IntList::ICons(h, ref t) = *xs {
        out.push(h);
        xs = t.as_ref();
    }
    out
}

fn main() {
    // 1. OpMod exhaustive edge cases (i32 + out-of-i32 i64)
    let mod_cases: &[(i64, i64)] = &[
        (0, 0), (5, 0), (-5, 0),
        (0, 1), (7, 1), (-7, 1), (i32::MIN as i64, 1), (i32::MAX as i64, 1),
        (0, -1), (7, -1), (-7, -1), (i32::MIN as i64, -1), (i32::MAX as i64, -1),
        (17, 5), (-17, 5), (17, -5), (-17, -5),
        (i32::MIN as i64, 3), (i32::MIN as i64, -3), (i32::MIN as i64, i32::MAX as i64),
        (i32::MAX as i64, 97), (i32::MAX as i64, i32::MIN as i64),
        (2147483648_i64, 3), (-2147483649_i64, 3), (5_000_000_000_i64, 7), (5_000_000_000_i64, 3_000_000_000_i64),
    ];
    for &(a, b) in mod_cases {
        let expect = a.checked_rem_euclid(b).unwrap_or(0);
        assert_eq!(GenOpt_modFn(a, b), expect, "modFn({}, {})", a, b);
    }

    // 2. FieldKey::Inline SSO + PurustFxHasher boundary lengths (0, 1, 22, 23, 64, UTF-8)
    let mut rf = RecordFields::new();
    let keys = [
        "",
        "a",
        "exactly_22_bytes_key!!",
        "exactly_23_bytes_key!!!",
        "a_very_long_record_field_name_exceeding_inline_storage_capacity_64b",
        "clé_utf8_éàç_🚀_22b",
        "clé_utf8_éàç_🚀_exceeds_22_bytes_inline_threshold",
    ];
    assert!(matches!(FieldKey::from_str_inline("exactly_22_bytes_key!!"), FieldKey::Inline(_, _)));
    assert!(!matches!(FieldKey::from_str_inline("exactly_23_bytes_key!!!"), FieldKey::Inline(_, _)));
    for (idx, &k) in keys.iter().enumerate() {
        rf.insert(k.to_string(), mk_int(idx as i64 * 10 + 1));
    }
    assert_eq!(rf.len(), keys.len());
    for (idx, &k) in keys.iter().enumerate() {
        assert_eq!(rf.get(k).unwrap().unwrap_int(), idx as i64 * 10 + 1);
    }
    rf.insert("exactly_22_bytes_key!!".to_string(), mk_int(999));
    assert_eq!(rf.get("exactly_22_bytes_key!!").unwrap().unwrap_int(), 999);
    rf.remove("exactly_23_bytes_key!!!");
    assert!(rf.get("exactly_23_bytes_key!!!").is_none());

    // 3. Invariant record hoisting + TCO scalar record swap (0-iter peel + simultaneous swap)
    let cfg = Value::Record_label_step(perceus_ptr::PerceusPtr::new(Record_label_step {
        label: Some(Value::String("ok".to_string())),
        step: Some(mk_int(3)),
    }));
    let st0 = Value::Record_r0_r1_tag(perceus_ptr::PerceusPtr::new(Record_r0_r1_tag {
        r0: Some(mk_int(10)),
        r1: Some(mk_int(20)),
        tag: Some(Value::String("keep".to_string())),
    }));
    // 0-iter peel must not inspect cfg (even a dummy Value::Unit) and must not allocate!
    ALLOCS.store(0, Ordering::Relaxed);
    TRACK.store(true, Ordering::Relaxed);
    let st_zero = GenOpt_swapRec(0, Value::Unit, st0.clone());
    TRACK.store(false, Ordering::Relaxed);
    assert_eq!(ALLOCS.load(Ordering::Relaxed), 0, "0-iter peel must not allocate");
    assert_eq!(st_zero.__purust_borrow_r0().unwrap_int(), 10);
    assert_eq!(st_zero.__purust_borrow_r1().unwrap_int(), 20);
    assert_eq!(st_zero.__purust_borrow_tag().unwrap_string_ref(), "keep");

    for n in [1_i64, 2, 5, 100] {
        let mut er0 = 10_i64;
        let mut er1 = 20_i64;
        for _ in 0..n {
            let nr0 = er1 + 3;
            let nr1 = er0;
            er0 = nr0;
            er1 = nr1;
        }
        let res = GenOpt_swapRec(n, cfg.clone(), st0.clone());
        assert_eq!(res.__purust_borrow_r0().unwrap_int(), er0);
        assert_eq!(res.__purust_borrow_r1().unwrap_int(), er1);
        assert_eq!(res.__purust_borrow_tag().unwrap_string_ref(), "keep");
        assert_eq!(st0.__purust_borrow_r0().unwrap_int(), 10, "original shared record immutable");
    }

    // 5. In-place TRMC List filter
    // 5a. Empty list must NOT unwrap Int capture (passing Value::Unit proves lazy capture!)
    let empty_res = GenOpt_filterDivBy(Value::Unit, ${rc}::new(List::Nil));
    assert!(matches!(empty_res.as_ref(), List::Nil));

    // 5b. Unique list -> ZERO heap allocations!
    let uniq = mk_list(&(1..=100).collect::<Vec<_>>());
    ALLOCS.store(0, Ordering::Relaxed);
    TRACK.store(true, Ordering::Relaxed);
    let filtered_uniq = GenOpt_filterDivBy(mk_int(3), uniq);
    TRACK.store(false, Ordering::Relaxed);
    assert_eq!(ALLOCS.load(Ordering::Relaxed), 0, "unique TRMC list filter must perform 0 allocations");
    assert_eq!(collect_list(&filtered_uniq), (1..=100).filter(|x| x % 3 != 0).collect::<Vec<_>>());

    // 5c. All-kept and all-dropped on unique lists -> 0 allocations!
    let uniq_keep = mk_list(&[1, 2, 4, 5]);
    ALLOCS.store(0, Ordering::Relaxed);
    TRACK.store(true, Ordering::Relaxed);
    let kept_all = GenOpt_filterDivBy(mk_int(3), uniq_keep);
    TRACK.store(false, Ordering::Relaxed);
    assert_eq!(ALLOCS.load(Ordering::Relaxed), 0);
    assert_eq!(collect_list(&kept_all), vec![1, 2, 4, 5]);

    let uniq_drop = mk_list(&[3, 6, 9, 12]);
    ALLOCS.store(0, Ordering::Relaxed);
    TRACK.store(true, Ordering::Relaxed);
    let dropped_all = GenOpt_filterDivBy(mk_int(3), uniq_drop);
    TRACK.store(false, Ordering::Relaxed);
    assert_eq!(ALLOCS.load(Ordering::Relaxed), 0);
    assert!(collect_list(&dropped_all).is_empty());

    // 5d. Shared list -> original completely immutable!
    let shared = mk_list(&[1, 2, 3, 4, 5, 6, 7, 8, 9]);
    let filtered_shared = GenOpt_filterDivBy(mk_int(2), ${rc}::clone(&shared));
    assert_eq!(collect_list(&filtered_shared), vec![1, 3, 5, 7, 9]);
    assert_eq!(collect_list(&shared), vec![1, 2, 3, 4, 5, 6, 7, 8, 9]);

    // 5e. Partially unique prefix + shared suffix -> suffix immutable!
    let shared_tail = mk_list(&[4, 5, 6, 7]);
    let partial = ${rc}::new(List::Cons(mk_int(1), ${rc}::new(List::Cons(mk_int(2), ${rc}::new(List::Cons(mk_int(3), ${rc}::clone(&shared_tail)))))));
    let filtered_partial = GenOpt_filterDivBy(mk_int(2), partial);
    assert_eq!(collect_list(&filtered_partial), vec![1, 3, 5, 7]);
    assert_eq!(collect_list(&shared_tail), vec![4, 5, 6, 7]);

    // 5f. Inverted branch polarity + closure predicate
    let pred = Func1::Static(|v: Value| v.unwrap_int() % 2 == 0);
    let inv_uniq = mk_list(&[1, 2, 3, 4, 5, 6]);
    ALLOCS.store(0, Ordering::Relaxed);
    TRACK.store(true, Ordering::Relaxed);
    let inv_res = GenOpt_filterDropIf(pred, inv_uniq);
    TRACK.store(false, Ordering::Relaxed);
    assert_eq!(ALLOCS.load(Ordering::Relaxed), 0);
    assert_eq!(collect_list(&inv_res), vec![1, 3, 5]);

    // 5g. Monomorphic IntList ADT (unique + shared)
    let il_uniq = mk_int_list(&[1, 2, 3, 4, 5, 6, 9]);
    ALLOCS.store(0, Ordering::Relaxed);
    TRACK.store(true, Ordering::Relaxed);
    let il_res = GenOpt_filterIntList(3, il_uniq);
    TRACK.store(false, Ordering::Relaxed);
    assert_eq!(ALLOCS.load(Ordering::Relaxed), 0);
    assert_eq!(collect_int_list(&il_res), vec![3, 6, 9]);
    let il_shared = mk_int_list(&[1, 2, 3, 4, 5, 6]);
    let il_sres = GenOpt_filterIntList(2, ${rc}::clone(&il_shared));
    assert_eq!(collect_int_list(&il_sres), vec![2, 4, 6]);
    assert_eq!(collect_int_list(&il_shared), vec![1, 2, 3, 4, 5, 6]);

    // 5h. Stack-safety on 50,000-element list (unique AND shared)
    let big_vals: Vec<i64> = (1..=50_000).collect();
    let big_shared = mk_list(&big_vals);
    let big_sres = GenOpt_filterDivBy(mk_int(5), ${rc}::clone(&big_shared));
    assert_eq!(collect_list(&big_sres).len(), 40_000);
    assert_eq!(collect_list(&big_shared).len(), 50_000);
    let big_ures = GenOpt_filterDivBy(mk_int(5), big_shared);
    assert_eq!(collect_list(&big_ures).len(), 40_000);

    ${threadTest}
}
`;
}

const directory = mkdtempSync(join(tmpdir(), 'purust-gen-opt-'));
try {
  for (const [mode, threaded] of [['normal', false], ['threaded', true]]) {
    const rsPath = join(directory, `${mode}.rs`);
    const binPath = join(directory, mode);
    writeFileSync(rsPath, harness(threaded));
    for (const [cmd, args] of [
      ['rustc', ['--edition=2021', '-C', 'opt-level=1', '-C', 'overflow-checks=yes', ...(threaded ? ['--cfg', 'feature="threaded"'] : []), rsPath, '-o', binPath]],
      [binPath, []],
    ]) {
      const res = spawnSync(cmd, args, { encoding: 'utf8' });
      assert.equal(res.status, 0, `${mode} ${cmd}: ${res.error ?? ''}\n${res.stdout}\n${res.stderr}`);
    }
  }
  console.log('General optimization passes: u32 OpMod, FieldKey SSO, invariant/swap record loops, and TRMC List filter (0-alloc unique, immutable shared, 50k stack-safe) passed in Rc and Arc.');
} finally {
  rmSync(directory, { recursive: true, force: true });
}
