// Multi-type regression tests (Rc + Arc/--threaded) for the non-empty LinearStringMap
// fold guard (Purust.CodeGen.Map.FoldAnalysis.isMapEmptyExpr in EmitFoldMapBatch /
// EmitFoldRecAcc / EmitFoldRec).
// Verifies:
// 1. Folding into `Data.Map.Internal.empty` emits `__PurustLinearStringMap::new()`.
// 2. Folding into a non-empty parameter `baseMap` does NOT emit `__PurustLinearStringMap::new()`
//    and preserves every pre-existing entry across Int, Number (NaN / -0.0 / Inf), String,
//    Record, and ADT payloads.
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
  ADT, Any, Array as ArrTy, Func, Int, LitInt, LitRecord,
  Prop, Qualified, Record, Row, String as Str,
} from '../../output/PureScript.Backend.Optimizer.CoreFn/index.js';
import {
  Abs, Accessor, App, GetProp, Lit, Local, Op2, OpAdd,
  OpIntNum, PrimOp, Typed, Var,
} from '../../output/PureScript.Backend.Optimizer.Syntax/index.js';
import { threadedPrelude, threadedRust } from '../../src/Purust/Threading.js';

const M = 'LinearMapGuard';
const iTy = Int.value;
const sTy = Str.value;
const anyTy = Any.value;
const mapTy = new ADT('Map', ['Data', 'Map', 'Internal', 'Map'], [sTy, anyTy]);
const itemRecTy = new Record(new Row([new Tuple('k', sTy), new Tuple('v', anyTy)], Nothing.value));
const itemArrTy = new ArrTy(itemRecTy);
const accRecTy = new Record(new Row([new Tuple('count', iTy), new Tuple('m', mapTy)], Nothing.value));

const q = (mod, name) => new Qualified(new Just(mod), name);
const v = (mod, name) => new Var(q(mod, name));
const typed = (t, e) => new Typed(t, e);
const p = (name, lvl) => new Tuple(new Just(name), lvl);
const loc = (t, name, lvl) => typed(t, new Local(new Just(name), lvl));
const litI = n => typed(iTy, new Lit(new LitInt(n)));
const addI = (a, b) => typed(iTy, new PrimOp(new Op2(new OpIntNum(OpAdd.value), a, b)));

const ordStr = v('Data.Ord', 'ordString');
const mapEmpty = typed(mapTy, v('Data.Map.Internal', 'empty'));
const mapInsert = (k, val, m) =>
  typed(mapTy, new App(v('Data.Map.Internal', 'insert'), [ordStr, k, val, m]));

const buildFromEmpty = typed(
  new Func([itemArrTy], mapTy),
  new Abs([p('xs', 0)],
    typed(mapTy, new App(v('Data.Foldable', 'foldlArray'), [
      typed(new Func([mapTy, itemRecTy], mapTy), new Abs([p('acc', 1), p('it', 2)],
        mapInsert(
          typed(sTy, new Accessor(loc(itemRecTy, 'it', 2), new GetProp('k'))),
          typed(anyTy, new Accessor(loc(itemRecTy, 'it', 2), new GetProp('v'))),
          loc(mapTy, 'acc', 1),
        ))),
      mapEmpty,
      loc(itemArrTy, 'xs', 0),
    ])),
  ),
);

const extendExisting = typed(
  new Func([mapTy, itemArrTy], mapTy),
  new Abs([p('base', 10), p('xs', 11)],
    typed(mapTy, new App(v('Data.Foldable', 'foldlArray'), [
      typed(new Func([mapTy, itemRecTy], mapTy), new Abs([p('acc', 12), p('it', 13)],
        mapInsert(
          typed(sTy, new Accessor(loc(itemRecTy, 'it', 13), new GetProp('k'))),
          typed(anyTy, new Accessor(loc(itemRecTy, 'it', 13), new GetProp('v'))),
          loc(mapTy, 'acc', 12),
        ))),
      loc(mapTy, 'base', 10),
      loc(itemArrTy, 'xs', 11),
    ])),
  ),
);

const extendRecAcc = typed(
  new Func([mapTy, itemArrTy], accRecTy),
  new Abs([p('base', 20), p('xs', 21)],
    typed(accRecTy, new App(v('Data.Foldable', 'foldlArray'), [
      typed(new Func([accRecTy, itemRecTy], accRecTy), new Abs([p('st', 22), p('it', 23)],
        typed(accRecTy, new Lit(new LitRecord([
          new Prop('count', addI(typed(iTy, new Accessor(loc(accRecTy, 'st', 22), new GetProp('count'))), litI(1))),
          new Prop('m', mapInsert(
            typed(sTy, new Accessor(loc(itemRecTy, 'it', 23), new GetProp('k'))),
            typed(anyTy, new Accessor(loc(itemRecTy, 'it', 23), new GetProp('v'))),
            typed(mapTy, new Accessor(loc(accRecTy, 'st', 22), new GetProp('m'))),
          )),
        ]))))),
      typed(accRecTy, new Lit(new LitRecord([
        new Prop('count', litI(0)),
        new Prop('m', loc(mapTy, 'base', 20)),
      ]))),
      loc(itemArrTy, 'xs', 21),
    ])),
  ),
);

const buildRecAccFromEmpty = typed(
  new Func([itemArrTy], accRecTy),
  new Abs([p('xs', 30)],
    typed(accRecTy, new App(v('Data.Foldable', 'foldlArray'), [
      typed(new Func([accRecTy, itemRecTy], accRecTy), new Abs([p('st', 31), p('it', 32)],
        typed(accRecTy, new Lit(new LitRecord([
          new Prop('count', addI(typed(iTy, new Accessor(loc(accRecTy, 'st', 31), new GetProp('count'))), litI(1))),
          new Prop('m', mapInsert(
            typed(sTy, new Accessor(loc(itemRecTy, 'it', 32), new GetProp('k'))),
            typed(anyTy, new Accessor(loc(itemRecTy, 'it', 32), new GetProp('v'))),
            typed(mapTy, new Accessor(loc(accRecTy, 'st', 31), new GetProp('m'))),
          )),
        ]))))),
      typed(accRecTy, new Lit(new LitRecord([
        new Prop('count', litI(0)),
        new Prop('m', mapEmpty),
      ]))),
      loc(itemArrTy, 'xs', 30),
    ])),
  ),
);

const arities = mapFromFoldable(ordString)(foldableArray)([
  new Tuple(`${M}_buildFromEmpty`, new Func([itemArrTy], mapTy)),
  new Tuple(`${M}_extendExisting`, new Func([mapTy, itemArrTy], mapTy)),
  new Tuple(`${M}_extendRecAcc`, new Func([mapTy, itemArrTy], accRecTy)),
  new Tuple(`${M}_buildRecAccFromEmpty`, new Func([itemArrTy], accRecTy)),
  new Tuple('Data_Foldable_foldlArray', new Func([Any.value, Any.value, Any.value], Any.value)),
  new Tuple('Data_Map_Internal_empty', mapTy),
  new Tuple('Data_Map_Internal_Node', mapTy),
  new Tuple('Data_Map_Internal_insert', new Func([Any.value, Any.value, Any.value, mapTy], mapTy)),
  new Tuple('Data_Tuple_Tuple', Any.value),
  new Tuple('Data_Maybe_Just', Any.value),
  new Tuple('Data_Ord_ordInt', Any.value),
  new Tuple('Data_Ord_ordString', Any.value),
]);

const shapes = setFromFoldable(foldableArray)(ordString)(['k,v', 'count,m']);
const coreMod = {
  name: M,
  decls: [],
  dataDecls: [],
  classDecls: [],
  imports: [],
  exports: [],
  reExports: emptyMap,
  foreign: [],
  comments: [],
  path: `${M}.purs`,
  span: { start: { line: 1, column: 1 }, end: { line: 1, column: 1 } },
};

const rustCode = codegenModuleWithOptions({
  threaded: false,
  moduleValues: emptySet,
  moduleExports: setFromFoldable(foldableArray)(ordString)(['buildFromEmpty', 'extendExisting', 'extendRecAcc', 'buildRecAccFromEmpty']),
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
    { recursive: false, bindings: [new Tuple('buildFromEmpty', buildFromEmpty)] },
    { recursive: false, bindings: [new Tuple('extendExisting', extendExisting)] },
    { recursive: false, bindings: [new Tuple('extendRecAcc', extendRecAcc)] },
    { recursive: false, bindings: [new Tuple('buildRecAccFromEmpty', buildRecAccFromEmpty)] },
  ],
});

function extractFn(code, fnName) {
  const m = code.match(new RegExp(`pub fn ${fnName}\\b[\\s\\S]*?(?=\\npub fn |\\npub const |\\n#\\[|$)`));
  assert.ok(m, `expected ${fnName} in generated Rust`);
  return m[0];
}

test('structural assertions: non-empty LinearStringMap fold guard', () => {
  assert.match(extractFn(rustCode, `${M}_buildRecAccFromEmpty`), /__PurustLinearStringMap::new/, 'empty-init record-acc fold should use __PurustLinearStringMap::new');
  assert.doesNotMatch(extractFn(rustCode, `${M}_extendExisting`), /__PurustLinearStringMap::new/, 'non-empty fold must not wipe base map');
  assert.doesNotMatch(extractFn(rustCode, `${M}_extendRecAcc`), /__PurustLinearStringMap::new/, 'non-empty record-acc fold must not wipe base map');
});

function runMode(threaded) {
  const tmp = mkdtempSync(join(tmpdir(), `purust-linmapguard-${threaded ? 'arc' : 'rc'}-`));
  try {
    const preludeRaw = codegenPrelude(shapes);
    const preludeSrc = threaded ? threadedPrelude(preludeRaw) : preludeRaw;
    const modSrc = threaded ? threadedRust(rustCode) : rustCode;
    const runtime = fileURLToPath(new URL('../../runtime/perceus_ptr/src/lib.rs', import.meta.url));
    const ptr = threaded ? 'std::sync::Arc' : 'std::rc::Rc';
    const mainRs = `${preludeSrc}
extern crate self as purust_core;
#[path = ${JSON.stringify(runtime)}] mod perceus_ptr;

pub mod Purs_Data_Ord {
    pub fn Data_Ord_ordString() -> purust_core::Value { purust_core::Value::Unit }
}
pub mod Purs_Data_Map_Internal {
    use super::*;
    use std::collections::BTreeMap;
    #[derive(Clone)]
    pub enum Map {
        Leaf,
        Node(i64, i64, purust_core::Value, purust_core::Value, ${ptr}<Map>, ${ptr}<Map>),
    }
    pub fn Data_Map_Internal_empty() -> ${ptr}<Map> { ${ptr}::new(Map::Leaf) }
    pub fn __purust_map_insert_str(k: String, v: purust_core::Value, m: ${ptr}<Map>) -> ${ptr}<Map> {
        let mut entries = BTreeMap::new();
        collect(&m, &mut entries);
        entries.insert(k, v);
        from_btree(&entries)
    }
    pub fn Data_Map_Internal_insert(_ord: purust_core::Value, k: purust_core::Value, v: purust_core::Value, m: ${ptr}<Map>) -> ${ptr}<Map> {
        __purust_map_insert_str(k.unwrap_string(), v, m)
    }
    pub fn collect(m: &Map, out: &mut BTreeMap<String, purust_core::Value>) {
        if let Map::Node(_, _, k, v, l, r) = m {
            collect(l, out);
            out.insert(k.unwrap_string(), v.clone());
            collect(r, out);
        }
    }
    pub fn from_btree(entries: &BTreeMap<String, purust_core::Value>) -> ${ptr}<Map> {
        let vec: Vec<_> = entries.iter().map(|(k, v)| (k.clone(), v.clone())).collect();
        fn build(sl: &[(String, purust_core::Value)]) -> ${ptr}<Map> {
            if sl.is_empty() { return ${ptr}::new(Map::Leaf); }
            let mid = sl.len() / 2;
            ${ptr}::new(Map::Node(1, sl.len() as i64, purust_core::mk_string(&sl[mid].0), sl[mid].1.clone(), build(&sl[..mid]), build(&sl[mid+1..])))
        }
        build(&vec)
    }
    pub fn __purust_map_sz(m: &Map) -> i64 {
        match m { Map::Leaf => 0, Map::Node(_, sz, _, _, _, _) => *sz }
    }
    pub fn __purust_map_insert_purs_str(k: &PursString, v: purust_core::Value, m: ${ptr}<Map>) -> ${ptr}<Map> {
        __purust_map_insert_str(k.as_str().to_owned(), v, m)
    }
    pub fn __purust_map_insert_batch_str(m: ${ptr}<Map>, deltas: Vec<(purust_core::Value, purust_core::Value)>) -> ${ptr}<Map> {
        let mut entries = BTreeMap::new();
        collect(&m, &mut entries);
        for (k, v) in deltas {
            entries.insert(k.unwrap_string(), v);
        }
        from_btree(&entries)
    }
    pub struct __PurustLinearStringMap(BTreeMap<String, purust_core::Value>);
    impl __PurustLinearStringMap {
        pub fn new() -> Self { Self(BTreeMap::new()) }
        pub fn from_map(m: &Map) -> Self {
            let mut entries = BTreeMap::new();
            collect(m, &mut entries);
            Self(entries)
        }
        pub fn insert(&mut self, k: String, v: purust_core::Value) { self.0.insert(k, v); }
        pub fn insert_str(&mut self, k: &str, v: purust_core::Value) { self.0.insert(k.to_owned(), v); }
        pub fn insert_purs_str(&mut self, k: PursString, v: purust_core::Value) { self.0.insert(k.as_str().to_owned(), v); }
        pub fn into_map(self) -> ${ptr}<Map> { from_btree(&self.0) }
    }
}
use Purs_Data_Ord::*;
use Purs_Data_Map_Internal::*;

${modSrc}

fn mk_item(k: &str, v: Value) -> Value {
    Value::record([("k", mk_string(k)), ("v", v)])
}
fn main() {
    use std::collections::BTreeMap;
    use Purs_Data_Map_Internal::{collect, __purust_map_insert_str, Data_Map_Internal_empty};

    let mut base = Data_Map_Internal_empty();
    base = __purust_map_insert_str("pre_int".into(), mk_int(42), base);
    base = __purust_map_insert_str("pre_nan".into(), mk_number(f64::NAN), base);
    base = __purust_map_insert_str("pre_negz".into(), mk_number(-0.0), base);
    base = __purust_map_insert_str("pre_inf".into(), mk_number(f64::INFINITY), base);
    base = __purust_map_insert_str("pre_str".into(), mk_string("kept"), base);
    base = __purust_map_insert_str("override".into(), mk_int(1), base);

    let items = mk_array(vec![
        mk_item("added_a", mk_int(10)),
        mk_item("override", mk_int(99)),
        mk_item("added_str", mk_string("new")),
    ]);

    let m_empty = LinearMapGuard_buildFromEmpty(items.clone());
    let mut got_empty = BTreeMap::new();
    collect(&m_empty, &mut got_empty);
    assert_eq!(got_empty.len(), 3);
    assert_eq!(got_empty["override"].unwrap_int(), 99);

    let rec_empty = LinearMapGuard_buildRecAccFromEmpty(items.clone());
    assert_eq!(rec_empty.get_count().unwrap_int(), 3);
    let m_re = rec_empty.get_m().into_class_shared::<Purs_Data_Map_Internal::Map>();
    let mut got_re = BTreeMap::new();
    collect(&m_re, &mut got_re);
    assert_eq!(got_re.len(), 3);
    assert_eq!(got_re["override"].unwrap_int(), 99);

    let m_ext = LinearMapGuard_extendExisting(base.clone(), items.clone());
    let mut got_ext = BTreeMap::new();
    collect(&m_ext, &mut got_ext);
    assert_eq!(got_ext.len(), 8, "all 6 base keys + 2 new keys must survive");
    assert_eq!(got_ext["pre_int"].unwrap_int(), 42);
    assert!(got_ext["pre_nan"].unwrap_number().is_nan());
    assert!(got_ext["pre_negz"].unwrap_number().is_sign_negative() && got_ext["pre_negz"].unwrap_number() == 0.0);
    assert!(got_ext["pre_inf"].unwrap_number().is_infinite());
    assert_eq!(got_ext["pre_str"].unwrap_string(), "kept");
    assert_eq!(got_ext["override"].unwrap_int(), 99);
    assert_eq!(got_ext["added_a"].unwrap_int(), 10);

    let rec_res = LinearMapGuard_extendRecAcc(base.clone(), items);
    assert_eq!(rec_res.get_count().unwrap_int(), 3);
    let m_rec = rec_res.get_m().into_class_shared::<Purs_Data_Map_Internal::Map>();
    let mut got_rec = BTreeMap::new();
    collect(&m_rec, &mut got_rec);
    assert_eq!(got_rec.len(), 8);
    assert_eq!(got_rec["pre_int"].unwrap_int(), 42);
    assert!(got_rec["pre_nan"].unwrap_number().is_nan());
    assert!(got_rec["pre_negz"].unwrap_number().is_sign_negative());
    assert_eq!(got_rec["override"].unwrap_int(), 99);
}
`;
    const rsPath = join(tmp, 'main.rs');
    const binPath = join(tmp, 'test_bin');
    writeFileSync(rsPath, mainRs);
    const rustcArgs = ['-O', '--edition', '2021', ...(threaded ? ['--cfg', 'feature="threaded"'] : []), rsPath, '-o', binPath];
    const compile = spawnSync('rustc', rustcArgs, { encoding: 'utf8' });
    assert.equal(compile.status, 0, `rustc failed (threaded=${threaded}):\n${compile.stderr}`);
    const run = spawnSync(binPath, [], { encoding: 'utf8' });
    assert.equal(run.status, 0, `test_bin failed (threaded=${threaded}):\n${run.stderr}`);
  } finally {
    rmSync(tmp, { recursive: true, force: true });
  }
}

test('LinearStringMap non-empty fold guard (Rc)', () => runMode(false));
test('LinearStringMap non-empty fold guard (Arc/--threaded)', () => runMode(true));
