// Multi-type regression tests (Rc + Arc/--threaded) for LinearStringMap fused `alter_str`
// in Purust.CodeGen.Map.EmitStringChain when the Map value type is a non-record boxed type
// (ADT/List, Int, Number incl. NaN/-0.0/Inf, String, Boolean) or a closed Record.
// Verifies that `jBound` keeps non-closed-record alter_str payloads typed as boxed `Value`
// (Any) rather than unboxed Rust types (`PerceusPtr<List>`, `i64`, `f64`, `PursString`, `bool`).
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
  ADT, Any, Array as ArrTy, Boolean as BoolTy, Func, Int, LitInt, LitNumber, LitRecord,
  LitString, Number as NumTy, Prop, Qualified, Record, Row, String as StrTy,
} from '../../output/PureScript.Backend.Optimizer.CoreFn/index.js';
import {
  Abs, Accessor, App, Branch, CtorSaturated, GetCtorField, GetProp, Let, Lit, Local,
  Op1, Op2, OpAdd, OpBooleanAnd, OpIntNum, OpIsTag, OpNumberNum, OpStringAppend, Pair, PrimOp, Typed, Var,
} from '../../output/PureScript.Backend.Optimizer.Syntax/index.js';
import { threadedPrelude, threadedRust } from '../../src/Purust/Threading.js';

const M = 'LinearMapAlterTypes';
const iTy = Int.value;
const nTy = NumTy.value;
const sTy = StrTy.value;
const bTy = BoolTy.value;
const anyTy = Any.value;
const listTy = new ADT('List', ['Data', 'List', 'Types', 'List'], [iTy]);
const recValTy = new Record(new Row([new Tuple('sum', iTy), new Tuple('cnt', iTy)], Nothing.value));

const q = (mod, name) => new Qualified(new Just(mod), name);
const v = (mod, name) => new Var(q(mod, name));
const typed = (t, e) => new Typed(t, e);
const p = (name, lvl) => new Tuple(new Just(name), lvl);
const loc = (t, name, lvl) => typed(t, new Local(new Just(name), lvl));
const litI = n => typed(iTy, new Lit(new LitInt(n)));
const litS = s => typed(sTy, new Lit(new LitString(s)));

const ordStr = v('Data.Ord', 'ordString');
const mapEmpty = mTy => typed(mTy, v('Data.Map.Internal', 'empty'));
const mapLookup = (valTy, k, m) =>
  typed(new ADT('Maybe', ['Data', 'Maybe', 'Maybe'], [valTy]),
    new App(v('Data.Map.Internal', 'lookup'), [ordStr, k, m]));
const mapInsert = (mTy, k, val, m) =>
  typed(mTy, new App(v('Data.Map.Internal', 'insert'), [ordStr, k, val, m]));
const isJust = e => typed(bTy, new PrimOp(new Op1(new OpIsTag(q('Data.Maybe', 'Just')), e)));
const justPayload = (valTy, e) =>
  typed(valTy, new Accessor(e, new GetCtorField(q('Data.Maybe', 'Just'), 'SumType', 'Maybe', 'Just', 'value0', 0)));

const mkGroupFn = (baseLvl, valTy, initExpr, combineExpr) => {
  const mTy = new ADT('Map', ['Data', 'Map', 'Internal', 'Map'], [sTy, valTy]);
  const itemTy = new Record(new Row([new Tuple('k', sTy), new Tuple('v', valTy)], Nothing.value));
  const arrTy = new ArrTy(itemTy);
  const kExpr = typed(sTy, new Accessor(loc(itemTy, 'it', baseLvl + 2), new GetProp('k')));
  const vExpr = typed(valTy, new Accessor(loc(itemTy, 'it', baseLvl + 2), new GetProp('v')));
  const mVar = loc(new ADT('Maybe', ['Data', 'Maybe', 'Maybe'], [valTy]), 'lk', baseLvl + 3);
  const accVar = loc(mTy, 'acc', baseLvl + 1);
  return typed(
    new Func([arrTy], mTy),
    new Abs([p('xs', baseLvl)],
      typed(mTy, new App(v('Data.Foldable', 'foldlArray'), [
        typed(new Func([mTy, itemTy], mTy), new Abs([p('acc', baseLvl + 1), p('it', baseLvl + 2)],
          typed(mTy, new Let(new Just('lk'), baseLvl + 3, mapLookup(valTy, kExpr, accVar),
            typed(mTy, new Branch([
              new Pair(isJust(mVar), mapInsert(mTy, kExpr, combineExpr(justPayload(valTy, mVar), vExpr), accVar)),
            ], mapInsert(mTy, kExpr, initExpr(vExpr), accVar))),
          )))),
        mapEmpty(mTy),
        loc(arrTy, 'xs', baseLvl),
      ])),
    ),
  );
};

const nilList = typed(listTy, new CtorSaturated(q('Data.List.Types', 'Nil'), 'SumType', 'List', 'Nil', []));
const consList = (h, t) =>
  typed(listTy, new CtorSaturated(q('Data.List.Types', 'Cons'), 'SumType', 'List', 'Cons', [new Tuple('value0', h), new Tuple('value1', t)]));

const groupList = (() => {
  const mTy = new ADT('Map', ['Data', 'Map', 'Internal', 'Map'], [sTy, listTy]);
  const itemTy = new Record(new Row([new Tuple('k', sTy), new Tuple('v', iTy)], Nothing.value));
  const arrTy = new ArrTy(itemTy);
  const kExpr = typed(sTy, new Accessor(loc(itemTy, 'it', 2), new GetProp('k')));
  const vExpr = typed(iTy, new Accessor(loc(itemTy, 'it', 2), new GetProp('v')));
  const mVar = loc(new ADT('Maybe', ['Data', 'Maybe', 'Maybe'], [listTy]), 'lk', 3);
  const accVar = loc(mTy, 'acc', 1);
  return typed(
    new Func([arrTy], mTy),
    new Abs([p('xs', 0)],
      typed(mTy, new App(v('Data.Foldable', 'foldlArray'), [
        typed(new Func([mTy, itemTy], mTy), new Abs([p('acc', 1), p('it', 2)],
          typed(mTy, new Let(new Just('lk'), 3, mapLookup(listTy, kExpr, accVar),
            typed(mTy, new Branch([
              new Pair(isJust(mVar), mapInsert(mTy, kExpr, consList(vExpr, justPayload(listTy, mVar)), accVar)),
            ], mapInsert(mTy, kExpr, consList(vExpr, nilList), accVar))),
          )))),
        mapEmpty(mTy),
        loc(arrTy, 'xs', 0),
      ])),
    ),
  );
})();

const groupInt = mkGroupFn(10, iTy, x => x, (prev, cur) =>
  typed(iTy, new PrimOp(new Op2(new OpIntNum(OpAdd.value), prev, cur))));
const groupNum = mkGroupFn(20, nTy, x => x, (prev, cur) =>
  typed(nTy, new PrimOp(new Op2(new OpNumberNum(OpAdd.value), prev, cur))));
const groupStr = mkGroupFn(30, sTy, x => x, (prev, cur) =>
  typed(sTy, new PrimOp(new Op2(OpStringAppend.value,
    typed(sTy, new PrimOp(new Op2(OpStringAppend.value, prev, litS(',')))), cur))));
const groupBool = mkGroupFn(40, bTy, x => x, (prev, cur) =>
  typed(bTy, new PrimOp(new Op2(OpBooleanAnd.value, prev, cur))));
const groupRec = mkGroupFn(50, recValTy, x => x, (prev, cur) =>
  typed(recValTy, new Lit(new LitRecord([
    new Prop('sum', typed(iTy, new PrimOp(new Op2(new OpIntNum(OpAdd.value),
      typed(iTy, new Accessor(prev, new GetProp('sum'))),
      typed(iTy, new Accessor(cur, new GetProp('sum'))))))),
    new Prop('cnt', typed(iTy, new PrimOp(new Op2(new OpIntNum(OpAdd.value),
      typed(iTy, new Accessor(prev, new GetProp('cnt'))),
      typed(iTy, new Accessor(cur, new GetProp('cnt'))))))),
  ]))));

const mapTyOf = vt => new ADT('Map', ['Data', 'Map', 'Internal', 'Map'], [sTy, vt]);
const itemTyOf = vt => new Record(new Row([new Tuple('k', sTy), new Tuple('v', vt)], Nothing.value));
const arities = mapFromFoldable(ordString)(foldableArray)([
  new Tuple(`${M}_groupList`, new Func([new ArrTy(itemTyOf(iTy))], mapTyOf(listTy))),
  new Tuple(`${M}_groupInt`, new Func([new ArrTy(itemTyOf(iTy))], mapTyOf(iTy))),
  new Tuple(`${M}_groupNum`, new Func([new ArrTy(itemTyOf(nTy))], mapTyOf(nTy))),
  new Tuple(`${M}_groupStr`, new Func([new ArrTy(itemTyOf(sTy))], mapTyOf(sTy))),
  new Tuple(`${M}_groupBool`, new Func([new ArrTy(itemTyOf(bTy))], mapTyOf(bTy))),
  new Tuple(`${M}_groupRec`, new Func([new ArrTy(itemTyOf(recValTy))], mapTyOf(recValTy))),
  new Tuple('Data_Foldable_foldlArray', new Func([anyTy, anyTy, anyTy], anyTy)),
  new Tuple('Data_Map_Internal_empty', mapTyOf(anyTy)),
  new Tuple('Data_Map_Internal_Node', mapTyOf(anyTy)),
  new Tuple('Data_Map_Internal_insert', new Func([anyTy, anyTy, anyTy, mapTyOf(anyTy)], mapTyOf(anyTy))),
  new Tuple('Data_Map_Internal_lookup', new Func([anyTy, anyTy, mapTyOf(anyTy)], new ADT('Maybe', ['Data', 'Maybe', 'Maybe'], [anyTy]))),
  new Tuple('Data_List_Types_Cons', new Func([anyTy, listTy], listTy)),
  new Tuple('Data_List_Types_Nil', listTy),
  new Tuple('Data_Maybe_Just', new Func([anyTy], new ADT('Maybe', ['Data', 'Maybe', 'Maybe'], [anyTy]))),
  new Tuple('Data_Maybe_Nothing', new ADT('Maybe', ['Data', 'Maybe', 'Maybe'], [anyTy])),
  new Tuple('Data_Tuple_Tuple', anyTy),
  new Tuple('Data_Ord_ordInt', anyTy),
  new Tuple('Data_Ord_ordString', anyTy),
]);
const shapes = setFromFoldable(foldableArray)(ordString)(['k,v', 'cnt,sum']);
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
  moduleExports: setFromFoldable(foldableArray)(ordString)(['groupList', 'groupInt', 'groupNum', 'groupStr', 'groupBool', 'groupRec']),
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
    { recursive: false, bindings: [new Tuple('groupList', groupList)] },
    { recursive: false, bindings: [new Tuple('groupInt', groupInt)] },
    { recursive: false, bindings: [new Tuple('groupNum', groupNum)] },
    { recursive: false, bindings: [new Tuple('groupStr', groupStr)] },
    { recursive: false, bindings: [new Tuple('groupBool', groupBool)] },
    { recursive: false, bindings: [new Tuple('groupRec', groupRec)] },
  ],
});

test('structural assertions: alter_str emitted for boxed value types', () => {
  assert.match(rustCode, /\.alter_str\(/, 'expected fused .alter_str( in generated Rust');
});

function runMode(threaded) {
  const tmp = mkdtempSync(join(tmpdir(), `purust-lsm-alter-${threaded ? 'arc' : 'rc'}-`));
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
pub mod Purs_Data_Maybe {
    #[derive(Clone)]
    pub enum Maybe { Nothing, Just(purust_core::Value) }
}
pub mod Purs_Data_List_Types {
    use super::*;
    #[derive(Clone)]
    pub enum List { Nil, Cons(purust_core::Value, ${ptr}<List>) }
    impl List {
        pub fn __purust_ctor_Nil() -> ${ptr}<List> { ${ptr}::new(List::Nil) }
    }
    pub fn to_vec(mut xs: &List) -> Vec<i64> {
        let mut out = Vec::new();
        while let List::Cons(h, t) = xs {
            out.push(h.unwrap_int());
            xs = t.as_ref();
        }
        out
    }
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
    pub fn __purust_map_lookup_str_cow<'a>(k: &str, m: &'a Map) -> Option<std::borrow::Cow<'a, purust_core::Value>> {
        let mut cur = m;
        while let Map::Node(_, _, nk, nv, l, r) = cur {
            match k.cmp(nk.unwrap_string_ref()) {
                std::cmp::Ordering::Less => cur = l,
                std::cmp::Ordering::Greater => cur = r,
                std::cmp::Ordering::Equal => return Some(std::borrow::Cow::Borrowed(nv)),
            }
        }
        None
    }
    pub fn __purust_map_insert_str(k: &str, v: purust_core::Value, m: ${ptr}<Map>) -> ${ptr}<Map> {
        let mut entries = BTreeMap::new();
        collect(&m, &mut entries);
        entries.insert(k.to_owned(), v);
        from_btree(&entries)
    }
    pub fn __purust_map_insert_purs_str(k: &PursString, v: purust_core::Value, m: ${ptr}<Map>) -> ${ptr}<Map> {
        __purust_map_insert_str(k.as_str(), v, m)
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
    pub struct __PurustLinearStringMap(BTreeMap<String, purust_core::Value>);
    impl __PurustLinearStringMap {
        pub fn new() -> Self { Self(BTreeMap::new()) }
        pub fn from_map(m: &Map) -> Self {
            let mut entries = BTreeMap::new();
            collect(m, &mut entries);
            Self(entries)
        }
        pub fn alter_str<F>(&mut self, k: &str, f: F)
        where F: FnOnce(Option<purust_core::Value>) -> Option<purust_core::Value> {
            let prev = self.0.remove(k);
            if let Some(next) = f(prev) {
                self.0.insert(k.to_owned(), next);
            }
        }
        pub fn into_map(self) -> ${ptr}<Map> { from_btree(&self.0) }
    }
    pub struct __PurustLinearStringIntMap(BTreeMap<String, i64>);
    impl __PurustLinearStringIntMap {
        pub fn new() -> Self { Self(BTreeMap::new()) }
        pub fn alter_str_copy<F>(&mut self, k: &str, f: F)
        where F: FnOnce(Option<i64>) -> Option<i64> {
            let prev = self.0.remove(k);
            if let Some(next) = f(prev) {
                self.0.insert(k.to_owned(), next);
            }
        }
        pub fn into_map(self) -> ${ptr}<Map> {
            let mut entries = BTreeMap::new();
            for (k, v) in self.0 { entries.insert(k, purust_core::mk_int(v)); }
            from_btree(&entries)
        }
    }
    pub struct __PurustLinearStringCopyMap<V>(BTreeMap<String, V>);
    impl<V: Copy + Default> __PurustLinearStringCopyMap<V> {
        pub fn new() -> Self { Self(BTreeMap::new()) }
        pub fn alter_str_copy<F>(&mut self, k: &str, f: F)
        where F: FnOnce(Option<V>) -> Option<V> {
            let prev = self.0.remove(k);
            if let Some(next) = f(prev) {
                self.0.insert(k.to_owned(), next);
            }
        }
        pub fn into_map_with<F: Fn(V) -> purust_core::Value>(self, to_val: F) -> ${ptr}<Map> {
            let mut entries = BTreeMap::new();
            for (k, v) in self.0 { entries.insert(k, to_val(v)); }
            from_btree(&entries)
        }
    }
}
use Purs_Data_Ord::*;
use Purs_Data_Maybe::*;
use Purs_Data_List_Types::*;
use Purs_Data_Map_Internal::*;

${modSrc}

fn mk_item(k: &str, v: Value) -> Value {
    Record_k_v::into_value(Record_k_v { k: Some(mk_string(k)), v: Some(v) })
}
fn main() {
    use std::collections::BTreeMap;

    // 1. ADT (List Int) — >= 16 entries to exercise LinearStringMap fast path + < 16 fallback
    let mut list_items = Vec::new();
    for i in 0..20i64 {
        list_items.push(mk_item(&format!("k{}", i % 4), mk_int(i)));
    }
    let ml = LinearMapAlterTypes_groupList(mk_array(list_items));
    let mut gl = BTreeMap::new();
    collect(&ml, &mut gl);
    assert_eq!(to_vec(gl["k1"].unwrap_class::<List>()), vec![17, 13, 9, 5, 1]);

    // 2. Int
    let mut int_items = Vec::new();
    for i in 0..20i64 {
        int_items.push(mk_item(&format!("k{}", i % 4), mk_int(i)));
    }
    let mi = LinearMapAlterTypes_groupInt(mk_array(int_items));
    let mut gi = BTreeMap::new();
    collect(&mi, &mut gi);
    assert_eq!(gi["k2"].unwrap_int(), 2 + 6 + 10 + 14 + 18);

    // 3. Number (incl. NaN, -0.0, Inf)
    let mut num_items = Vec::new();
    for i in 0..16i64 {
        num_items.push(mk_item(&format!("n{}", i % 4), mk_number(0.5)));
    }
    num_items.push(mk_item("neg0", mk_number(-0.0)));
    num_items.push(mk_item("neg0", mk_number(-0.0)));
    num_items.push(mk_item("nan", mk_number(f64::NAN)));
    num_items.push(mk_item("nan", mk_number(1.0)));
    num_items.push(mk_item("inf", mk_number(f64::INFINITY)));
    num_items.push(mk_item("inf", mk_number(1.0)));
    let mn = LinearMapAlterTypes_groupNum(mk_array(num_items));
    let mut gn = BTreeMap::new();
    collect(&mn, &mut gn);
    assert_eq!(gn["n0"].unwrap_number(), 2.0);
    assert!(gn["neg0"].unwrap_number() == 0.0 && gn["neg0"].unwrap_number().is_sign_negative());
    assert!(gn["nan"].unwrap_number().is_nan());
    assert!(gn["inf"].unwrap_number().is_infinite() && gn["inf"].unwrap_number().is_sign_positive());

    // 4. String
    let mut str_items = Vec::new();
    for i in 0..18i64 {
        str_items.push(mk_item(&format!("s{}", i % 3), mk_string(&i.to_string())));
    }
    let ms = LinearMapAlterTypes_groupStr(mk_array(str_items));
    let mut gs = BTreeMap::new();
    collect(&ms, &mut gs);
    assert_eq!(gs["s1"].unwrap_string(), "1,4,7,10,13,16");

    // 5. Boolean
    let mut bool_items = Vec::new();
    for i in 0..18i64 {
        bool_items.push(mk_item(&format!("b{}", i % 2), mk_bool(i % 2 == 0)));
    }
    let mb = LinearMapAlterTypes_groupBool(mk_array(bool_items));
    let mut gb = BTreeMap::new();
    collect(&mb, &mut gb);
    assert_eq!(gb["b0"].unwrap_bool(), true);
    assert_eq!(gb["b1"].unwrap_bool(), false);

    // 6. Closed Record
    let mut rec_items = Vec::new();
    for i in 0..20i64 {
        let r = Record_cnt_sum::into_value(Record_cnt_sum { cnt: Some(mk_int(1)), sum: Some(mk_int(i)) });
        rec_items.push(mk_item(&format!("r{}", i % 4), r));
    }
    let mr = LinearMapAlterTypes_groupRec(mk_array(rec_items));
    let mut gr = BTreeMap::new();
    collect(&mr, &mut gr);
    assert_eq!(gr["r2"].get_sum().unwrap_int(), 50);
    assert_eq!(gr["r2"].get_cnt().unwrap_int(), 5);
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

test('LinearStringMap alter_str multi-type payloads (Rc)', () => runMode(false));
test('LinearStringMap alter_str multi-type payloads (Arc/--threaded)', () => runMode(true));
