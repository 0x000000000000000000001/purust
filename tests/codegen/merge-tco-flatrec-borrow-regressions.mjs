// Multi-type regression tests (Rc + Arc/--threaded) for fixes from the edge-router merge:
// 1. Non-tail recursive calls inside `concatArray` / `reverse` / `slice` inside a mixed TCO loop
//    (`AutoGpuFusion.emitNativeStructArrayCall` must clear TCO via `argLoopContext mbLoop`).
// 2. Nested `FlatRecords` `map`-in-`map` slot variable hygiene (`__fr_slot_<elParam>`).
// 3. `FlatRecFns` record parameter referenced inside a local `LetRec` (must not emit `&Record_*`
//    captured across a `'static` closure / `LetRec`).
// 4. Direct field access on an `UnboxedClosedRecord` local returned by a closed-record helper.
import assert from 'node:assert/strict';
import test from 'node:test';
import { mkdtempSync, writeFileSync, rmSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { spawnSync } from 'node:child_process';
import { fileURLToPath } from 'node:url';
import { codegenModuleWithOptions, codegenPrelude } from '../../output/Purust.CodeGen/index.js';
import { empty as emptyMap, fromFoldable as mapFromFoldable } from '../../output/Data.Map/index.js';
import { empty as emptySet, fromFoldable as setFromFoldable } from '../../output/Data.Set/index.js';
import { foldableArray } from '../../output/Data.Foldable/index.js';
import { ordString } from '../../output/Data.Ord/index.js';
import { Just, Nothing } from '../../output/Data.Maybe/index.js';
import { Tuple } from '../../output/Data.Tuple/index.js';
import {
  ADT, Any, Array as ArrTy, Boolean as Bool, Func, Int, LitArray, LitBoolean, LitInt, LitNumber,
  LitRecord, LitString, Number as Num, Prop, Qualified, Record, Row, String as Str,
} from '../../output/PureScript.Backend.Optimizer.CoreFn/index.js';
import {
  Abs, Accessor, App, Branch, CtorSaturated, Fail, GetCtorField, GetProp, Let, LetRec,
  Lit, Local, Op1, Op2, OpAdd, OpIntNum, OpIntOrd, OpIsTag, OpLte, OpNumberNum, Pair, PrimOp, Typed, Var,
} from '../../output/PureScript.Backend.Optimizer.Syntax/index.js';
import { threadedPrelude, threadedRust } from '../../src/Purust/Threading.js';

const M = 'MergeTcoFlatRecRegressions';
const iTy = Int.value;
const nTy = Num.value;
const sTy = Str.value;
const bTy = Bool.value;
const anyTy = Any.value;

const itemRecTy = new Record(new Row([
  new Tuple('flag', bTy),
  new Tuple('id', iTy),
  new Tuple('label', sTy),
  new Tuple('score', nTy),
], Nothing.value));

const boxRecTy = new Record(new Row([
  new Tuple('items', new ArrTy(itemRecTy)),
  new Tuple('tag', sTy),
], Nothing.value));

const smallRecTy = new Record(new Row([
  new Tuple('head', iTy),
  new Tuple('weight', nTy),
], Nothing.value));

const treeTy = new ADT('ExprTree', [M, 'ExprTree'], []);

const q = (name, mod = M) => new Qualified(mod === null ? Nothing.value : new Just(mod), name);
const typed = (t, e) => new Typed(t, e);
const p = (name, lvl) => new Tuple(new Just(name), lvl);
const loc = (t, name, lvl) => typed(t, new Local(new Just(name), lvl));
const litI = n => typed(iTy, new Lit(new LitInt(n)));
const litN = n => typed(nTy, new Lit(new LitNumber(n)));
const litS = s => typed(sTy, new Lit(new LitString(s)));
const litB = b => typed(bTy, new Lit(new LitBoolean(b)));
const prop = (t, target, name) => typed(t, new Accessor(target, new GetProp(name)));
const addI = (a, b) => typed(iTy, new PrimOp(new Op2(new OpIntNum(OpAdd.value), a, b)));
const addN = (a, b) => typed(nTy, new PrimOp(new Op2(new OpNumberNum(OpAdd.value), a, b)));
const lteI = (a, b) => typed(bTy, new PrimOp(new Op2(new OpIntOrd(OpLte.value), a, b)));
const isTag = (e, ctor) => typed(bTy, new PrimOp(new Op1(new OpIsTag(q(ctor)), e)));
const ctorField = (t, e, ctor, i) => typed(t, new Accessor(e, new GetCtorField(q(ctor), 0, 'ExprTree', ctor, `_${i}`, i)));

// 1. Mixed TCO + non-tail concatArray/reverse/slice recursion (mirrors Mu.Check.collectTExprConstraints)
const collectTree = typed(
  new Func([treeTy], new ArrTy(itemRecTy)),
  new Abs([p('root', 0)],
    new LetRec(1, [
      new Tuple('go', typed(
        new Func([treeTy], new ArrTy(itemRecTy)),
        new Abs([p('node', 2)],
          new Branch([
            new Pair(
              isTag(loc(treeTy, 'node', 2), 'Empty'),
              typed(new ArrTy(itemRecTy), new Lit(new LitArray([]))),
            ),
            new Pair(
              isTag(loc(treeTy, 'node', 2), 'Wrap'),
              // True tail call: forces `go` into a TCO `loop { ... }`
              typed(new ArrTy(itemRecTy), new App(loc(new Func([treeTy], new ArrTy(itemRecTy)), 'go', 1), [
                ctorField(treeTy, loc(treeTy, 'node', 2), 'Wrap', 0),
              ])),
            ),
            new Pair(
              isTag(loc(treeTy, 'node', 2), 'Tag'),
              // Non-tail call on RHS of concatArray (`[item] <> go inner`)
              typed(new ArrTy(itemRecTy), new App(new Var(q('concatArray', 'Data.Semigroup')), [
                typed(new ArrTy(itemRecTy), new Lit(new LitArray([
                  ctorField(itemRecTy, loc(treeTy, 'node', 2), 'Tag', 0),
                ]))),
                typed(new ArrTy(itemRecTy), new App(loc(new Func([treeTy], new ArrTy(itemRecTy)), 'go', 1), [
                  ctorField(treeTy, loc(treeTy, 'node', 2), 'Tag', 1),
                ])),
              ])),
            ),
            new Pair(
              isTag(loc(treeTy, 'node', 2), 'Pair'),
              // Non-tail calls on BOTH sides of concatArray (`go a <> go b`)
              typed(new ArrTy(itemRecTy), new App(new Var(q('concatArray', 'Data.Semigroup')), [
                typed(new ArrTy(itemRecTy), new App(loc(new Func([treeTy], new ArrTy(itemRecTy)), 'go', 1), [
                  ctorField(treeTy, loc(treeTy, 'node', 2), 'Pair', 0),
                ])),
                typed(new ArrTy(itemRecTy), new App(loc(new Func([treeTy], new ArrTy(itemRecTy)), 'go', 1), [
                  ctorField(treeTy, loc(treeTy, 'node', 2), 'Pair', 1),
                ])),
              ])),
            ),
            new Pair(
              isTag(loc(treeTy, 'node', 2), 'Rev'),
              // Non-tail call inside Data.Array.reverse
              typed(new ArrTy(itemRecTy), new App(new Var(q('reverse', 'Data.Array')), [
                typed(new ArrTy(itemRecTy), new App(loc(new Func([treeTy], new ArrTy(itemRecTy)), 'go', 1), [
                  ctorField(treeTy, loc(treeTy, 'node', 2), 'Rev', 0),
                ])),
              ])),
            ),
            new Pair(
              isTag(loc(treeTy, 'node', 2), 'TakeOne'),
              // Non-tail call inside Data.Array.slice
              typed(new ArrTy(itemRecTy), new App(new Var(q('slice', 'Data.Array')), [
                litI(0),
                litI(1),
                typed(new ArrTy(itemRecTy), new App(loc(new Func([treeTy], new ArrTy(itemRecTy)), 'go', 1), [
                  ctorField(treeTy, loc(treeTy, 'node', 2), 'TakeOne', 0),
                ])),
              ])),
            ),
          ], typed(new ArrTy(itemRecTy), new Fail('unreachable'))),
        ),
      )),
    ],
      typed(new ArrTy(itemRecTy), new App(loc(new Func([treeTy], new ArrTy(itemRecTy)), 'go', 1), [loc(treeTy, 'root', 0)])),
    ),
  ),
);

// 2. Nested FlatRecords map-in-map (same/nested directRecPtrVars slots)
const bumpNestedBoxes = typed(
  new Func([iTy, new ArrTy(boxRecTy)], new ArrTy(boxRecTy)),
  new Abs([p('delta', 10), p('boxes', 11)],
    typed(new ArrTy(boxRecTy), new App(new Var(q('arrayMap', 'Data.Functor')), [
      typed(new Func([boxRecTy], boxRecTy), new Abs([p('bx', 12)],
        typed(boxRecTy, new Lit(new LitRecord([
          new Prop('items', typed(new ArrTy(itemRecTy), new App(new Var(q('arrayMap', 'Data.Functor')), [
            typed(new Func([itemRecTy], itemRecTy), new Abs([p('it', 13)],
              typed(itemRecTy, new Lit(new LitRecord([
                new Prop('flag', prop(bTy, loc(itemRecTy, 'it', 13), 'flag')),
                new Prop('id', addI(prop(iTy, loc(itemRecTy, 'it', 13), 'id'), loc(iTy, 'delta', 10))),
                new Prop('label', prop(sTy, loc(itemRecTy, 'it', 13), 'label')),
                new Prop('score', addN(prop(nTy, loc(itemRecTy, 'it', 13), 'score'), litN(0.5))),
              ]))),
            )),
            prop(new ArrTy(itemRecTy), loc(boxRecTy, 'bx', 12), 'items'),
          ]))),
          new Prop('tag', prop(sTy, loc(boxRecTy, 'bx', 12), 'tag')),
        ]))),
      )),
      loc(new ArrTy(boxRecTy), 'boxes', 11),
    ])),
  ),
);

// 3. FlatRecFn candidate whose record param is captured by a local LetRec
const sumWithRecParamInLetRec = typed(
  new Func([smallRecTy, iTy], iTy),
  new Abs([p('cfg', 20), p('n', 21)],
    new LetRec(22, [
      new Tuple('step', typed(
        new Func([iTy, iTy], iTy),
        new Abs([p('k', 23), p('acc', 24)],
          new Branch([
            new Pair(lteI(loc(iTy, 'k', 23), litI(0)), loc(iTy, 'acc', 24)),
          ],
            typed(iTy, new App(loc(new Func([iTy, iTy], iTy), 'step', 22), [
              addI(loc(iTy, 'k', 23), litI(-1)),
              addI(loc(iTy, 'acc', 24), prop(iTy, loc(smallRecTy, 'cfg', 20), 'head')),
            ])),
          ),
        ),
      )),
    ],
      typed(iTy, new App(loc(new Func([iTy, iTy], iTy), 'step', 22), [loc(iTy, 'n', 21), litI(0)])),
    ),
  ),
);

// 4. Closed-record returning helper consumed via direct field reads (UnboxedClosedRecord in Accessors.purs)
const mkSmallRec = typed(
  new Func([iTy, nTy], smallRecTy),
  new Abs([p('h', 30), p('w', 31)],
    typed(smallRecTy, new Lit(new LitRecord([
      new Prop('head', addI(loc(iTy, 'h', 30), litI(1))),
      new Prop('weight', addN(loc(nTy, 'w', 31), litN(0.25))),
    ]))),
  ),
);

const useSmallRec = typed(
  new Func([iTy, nTy], nTy),
  new Abs([p('h', 40), p('w', 41)],
    new Let(new Just('rec'), 42,
      typed(smallRecTy, new App(new Var(q('mkSmallRec')), [loc(iTy, 'h', 40), loc(nTy, 'w', 41)])),
      new Branch([
        new Pair(lteI(prop(iTy, loc(smallRecTy, 'rec', 42), 'head'), litI(5)), prop(nTy, loc(smallRecTy, 'rec', 42), 'weight')),
      ], addN(prop(nTy, loc(smallRecTy, 'rec', 42), 'weight'), litN(10.0))),
    ),
  ),
);

const arities = mapFromFoldable(ordString)(foldableArray)([
  new Tuple(`${M}_Empty`, treeTy),
  new Tuple(`${M}_Wrap`, new Func([treeTy], treeTy)),
  new Tuple(`${M}_Tag`, new Func([itemRecTy, treeTy], treeTy)),
  new Tuple(`${M}_Pair`, new Func([treeTy, treeTy], treeTy)),
  new Tuple(`${M}_Rev`, new Func([treeTy], treeTy)),
  new Tuple(`${M}_TakeOne`, new Func([treeTy], treeTy)),
  new Tuple(`${M}_collectTree`, new Func([treeTy], new ArrTy(itemRecTy))),
  new Tuple(`${M}_bumpNestedBoxes`, new Func([iTy, new ArrTy(boxRecTy)], new ArrTy(boxRecTy))),
  new Tuple(`${M}_sumWithRecParamInLetRec`, new Func([smallRecTy, iTy], iTy)),
  new Tuple(`${M}_mkSmallRec`, new Func([iTy, nTy], smallRecTy)),
  new Tuple(`${M}_useSmallRec`, new Func([iTy, nTy], nTy)),
  new Tuple('Data_Semigroup_concatArray', new Func([new ArrTy(anyTy), new ArrTy(anyTy)], new ArrTy(anyTy))),
  new Tuple('Data_Array_reverse', new Func([new ArrTy(anyTy)], new ArrTy(anyTy))),
  new Tuple('Data_Array_slice', new Func([iTy, iTy, new ArrTy(anyTy)], new ArrTy(anyTy))),
  new Tuple('Data_Functor_arrayMap', new Func([new Func([anyTy], anyTy), new ArrTy(anyTy)], new ArrTy(anyTy))),
]);

const shapes = setFromFoldable(foldableArray)(ordString)([
  'flag,id,label,score',
  'items,tag',
  'head,weight',
]);

const dataDecls = [
  {
    name: 'ExprTree',
    typeParams: [],
    constructors: [
      { name: 'Empty', fields: [] },
      { name: 'Wrap', fields: [treeTy] },
      { name: 'Tag', fields: [itemRecTy, treeTy] },
      { name: 'Pair', fields: [treeTy, treeTy] },
      { name: 'Rev', fields: [treeTy] },
      { name: 'TakeOne', fields: [treeTy] },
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

const generated = codegenModuleWithOptions({
  threaded: false,
  moduleValues: emptySet,
  moduleExports: setFromFoldable(foldableArray)(ordString)([
    'collectTree', 'bumpNestedBoxes', 'sumWithRecParamInLetRec', 'mkSmallRec', 'useSmallRec',
  ]),
  fieldRenames: emptyMap,
  knownRecordShapes: shapes,
  jsonSchemas: false,
  jsonLayouts: false,
  jsonArrays: false,
  uncurriedFns: emptySet,
  externalStrBorrowFns: emptyMap,
  autoPar: true,
})(emptyMap)(arities)(emptyMap)(coreMod)({
  name: M,
  bindings: [
    {
      recursive: false,
      bindings: [
        new Tuple('mkSmallRec', mkSmallRec),
        new Tuple('collectTree', collectTree),
        new Tuple('bumpNestedBoxes', bumpNestedBoxes),
        new Tuple('sumWithRecParamInLetRec', sumWithRecParamInLetRec),
        new Tuple('useSmallRec', useSmallRec),
      ],
    },
  ],
});

const root = fileURLToPath(new URL('../../', import.meta.url));
const runtime = join(root, 'runtime/perceus_ptr/src/lib.rs');

test('structural assertions: non-tail concatArray/reverse/slice in TCO loop and nested flat-record slots', () => {
  const collectSrc = generated.slice(
    generated.indexOf(`pub fn ${M}_collectTree`),
    generated.indexOf(`pub fn ${M}_bumpNestedBoxes`),
  );
  // Wrap must still be TCO (`continue;`), while __gc_a/__gc_b/__gr_arr/__gs_arr must NOT emit `continue;`
  assert.match(collectSrc, /loop \{/, 'collectTree should emit a TCO loop for Wrap');
  assert.doesNotMatch(collectSrc, /let __gc_a = \{[^}]*continue;/, '__gc_a must not emit TCO continue');
  assert.doesNotMatch(collectSrc, /let __gc_b = \{[^}]*continue;/, '__gc_b must not emit TCO continue');
  assert.doesNotMatch(collectSrc, /let __gr_arr = \{[^}]*continue;/, '__gr_arr must not emit TCO continue');
  assert.doesNotMatch(collectSrc, /let __gs_arr = \{[^}]*continue;/, '__gs_arr must not emit TCO continue');

  const bumpSrc = generated.slice(
    generated.indexOf(`pub fn ${M}_bumpNestedBoxes`),
    generated.indexOf(`pub fn ${M}_sumWithRecParamInLetRec`),
  );
  assert.match(bumpSrc, /__fr_slot_/, 'nested flat-record map must use distinct per-element slot variables');
});

function buildAndRun(threaded) {
  const preludeRaw = codegenPrelude(shapes);
  const prelude = threaded ? threadedPrelude(preludeRaw) : preludeRaw;
  const body = threaded ? threadedRust(generated) : generated;

  const harness = `#![allow(unused_variables, unused_mut, dead_code, non_snake_case, non_camel_case_types, unreachable_code, unused_parens, unused_imports)]
${prelude}
extern crate self as purust_core;
mod Purs_Data_Semigroup {
    use crate::*;
    pub fn Data_Semigroup_concatArray(a: Value, b: Value) -> Value {
        let mut out = a.array_iter().collect::<Vec<_>>();
        out.extend(b.array_iter());
        mk_array(out)
    }
}
mod Purs_Data_Array {
    use crate::*;
    pub fn Data_Array_reverse(a: Value) -> Value {
        let mut out = a.array_iter().collect::<Vec<_>>();
        out.reverse();
        mk_array(out)
    }
    pub fn Data_Array_slice(s: i64, e: i64, a: Value) -> Value {
        let items = a.array_iter().collect::<Vec<_>>();
        let len = items.len() as i64;
        let lo = s.clamp(0, len) as usize;
        let hi = e.clamp(lo as i64, len) as usize;
        mk_array(items[lo..hi].to_vec())
    }
}
${body}

fn mk_item(id: i64, label: &str, score: f64, flag: bool) -> Value {
    Record_flag_id_label_score::into_value(Record_flag_id_label_score {
        flag: Some(Value::Bool(flag)),
        id: Some(Value::Int(id)),
        label: Some(Value::SharedString(PursString::from_utf8_slice(label))),
        score: Some(Value::Number(score)),
    })
}

fn item_id(v: &Value) -> i64 {
    Record_flag_id_label_score::borrow_from_value(v).unwrap().id.as_ref().unwrap().unwrap_int()
}

fn item_score(v: &Value) -> f64 {
    Record_flag_id_label_score::borrow_from_value(v).unwrap().score.as_ref().unwrap().unwrap_number()
}

fn main() {
    // 1. Mixed TCO + non-tail concatArray/reverse/slice tree collection
    let i1 = mk_item(1, "a", 1.25, true);
    let i2 = mk_item(2, "b", -0.0, false);
    let i3 = mk_item(3, "c", f64::NAN, true);
    let i4 = mk_item(4, "d", 4.5, false);

    let t = adt_new(ExprTree::Pair(
        adt_new(ExprTree::Wrap(adt_new(ExprTree::Tag(i1, adt_new(ExprTree::Empty))))),
        adt_new(ExprTree::Pair(
            adt_new(ExprTree::Rev(adt_new(ExprTree::Pair(
                adt_new(ExprTree::Tag(i2, adt_new(ExprTree::Empty))),
                adt_new(ExprTree::Tag(i3, adt_new(ExprTree::Empty))),
            )))),
            adt_new(ExprTree::TakeOne(adt_new(ExprTree::Pair(
                adt_new(ExprTree::Tag(i4, adt_new(ExprTree::Empty))),
                adt_new(ExprTree::Tag(mk_item(5, "e", 5.0, true), adt_new(ExprTree::Empty))),
            )))),
        )),
    ));
    let collected = ${M}_collectTree(t).array_iter().collect::<Vec<_>>();
    let ids: Vec<i64> = collected.iter().map(item_id).collect();
    assert_eq!(ids, vec![1, 3, 2, 4], "collectTree must preserve all non-tail concatArray/reverse/slice branches");
    assert!(item_score(&collected[1]).is_nan(), "NaN must survive flat-record collection");
    assert!(item_score(&collected[2]).is_sign_negative() && item_score(&collected[2]) == 0.0, "-0.0 sign must survive");

    // 2. Nested flat-record map-in-map
    let box_arr = mk_flat_records(vec![
        Record_items_tag {
            items: Some(mk_flat_records(vec![
                Record_flag_id_label_score { flag: Some(Value::Bool(true)), id: Some(Value::Int(10)), label: Some(Value::SharedString(PursString::from_utf8_slice("x"))), score: Some(Value::Number(1.0)) },
                Record_flag_id_label_score { flag: Some(Value::Bool(false)), id: Some(Value::Int(20)), label: Some(Value::SharedString(PursString::from_utf8_slice("y"))), score: Some(Value::Number(2.0)) },
            ])),
            tag: Some(Value::SharedString(PursString::from_utf8_slice("b0"))),
        },
    ]);
    let bumped = ${M}_bumpNestedBoxes(7, box_arr);
    let boxes = bumped.borrow_flat_records::<Record_items_tag>().expect("outer flat records");
    assert_eq!(boxes.len(), 1);
    let inner = boxes[0].items.as_ref().unwrap().borrow_flat_records::<Record_flag_id_label_score>().expect("inner flat records");
    assert_eq!(inner[0].id.as_ref().unwrap().unwrap_int(), 17);
    assert_eq!(inner[1].id.as_ref().unwrap().unwrap_int(), 27);
    assert_eq!(inner[0].score.as_ref().unwrap().unwrap_number(), 1.5);

    // 3. FlatRecFn with LetRec capture
    let cfg = Record_head_weight::into_value(Record_head_weight {
        head: Some(Value::Int(6)),
        weight: Some(Value::Number(1.0)),
    });
    assert_eq!(${M}_sumWithRecParamInLetRec(cfg, 4), 24);

    // 4. UnboxedClosedRecord field read
    assert_eq!(${M}_useSmallRec(3, 1.5), 1.75);
    assert_eq!(${M}_useSmallRec(8, 1.5), 11.75);
    println!("OK");
}
`;

  const dir = mkdtempSync(join(tmpdir(), 'purust-merge-tco-'));
  try {
    const src = join(dir, 'main.rs');
    const rlib = join(dir, 'libperceus_ptr.rlib');
    const bin = join(dir, 'main');
    writeFileSync(src, harness);
    const rlibArgs = ['--edition=2021', '--crate-type=lib', '--crate-name=perceus_ptr', runtime, '-o', rlib];
    if (threaded) rlibArgs.push('--cfg', 'feature="threaded"');
    const rlibRes = spawnSync('rustc', rlibArgs, { encoding: 'utf8' });
    assert.equal(rlibRes.status, 0, `perceus_ptr build failed:\n${rlibRes.stderr}`);
    const res = spawnSync('rustc', ['--edition=2021', '-O', src, '--extern', `perceus_ptr=${rlib}`, '-o', bin], { encoding: 'utf8' });
    assert.equal(res.status, 0, `rustc failed (threaded=${threaded}):\n${res.stderr}`);
    const run = spawnSync(bin, { encoding: 'utf8' });
    assert.equal(run.status, 0, `binary failed (threaded=${threaded}):\n${run.stderr}`);
    assert.equal(run.stdout.trim(), 'OK');
  } finally {
    rmSync(dir, { recursive: true, force: true });
  }
}

test('merge TCO, nested flat-record map, FlatRecFn+LetRec, and UnboxedClosedRecord execute in Rc mode', () => {
  buildAndRun(false);
});

test('merge TCO, nested flat-record map, FlatRecFn+LetRec, and UnboxedClosedRecord execute in Arc (--threaded) mode', () => {
  buildAndRun(true);
});
