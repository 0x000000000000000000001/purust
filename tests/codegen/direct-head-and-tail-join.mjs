// Multi-type regression test (Rc + Arc/--threaded) covering:
// 1. LetTailJoin non-falling-through arm ownership (no spurious .clone() on move-out
//    accumulator live only in the fallback joinBody).
// 2. LetTailJoin short-circuit Let sinking (RHS work not evaluated when LHS is false).
// 3. UnboxedRecRet with passthrough Local fallback across Int, Number (NaN/-0.0/±Inf),
//    String, Boolean, Record, and ADT payloads.
// 4. Boxing box_shared <-> into_class_shared round-trip elimination without breaking
//    unsafeCoerce between distinct ADTs.
// 5. LetRecFoldEmit dead value alias in Map folds (Map String Adt must never call
//    unwrap_string_ref on an unused non-String value).
import assert from 'node:assert/strict';
import { mkdtempSync, writeFileSync, rmSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { spawnSync } from 'node:child_process';
import { fileURLToPath } from 'node:url';
import { codegenModule, codegenPrelude } from '../../output/Purust.CodeGen/index.js';
import { threadedRust, threadedPrelude } from '../../src/Purust/Threading.js';
import { empty as emptyMap, insert } from '../../output/Data.Map/index.js';
import { fromFoldable as setFromFoldable } from '../../output/Data.Set/index.js';
import { foldableArray } from '../../output/Data.Foldable/index.js';
import { Just, Nothing } from '../../output/Data.Maybe/index.js';
import { ordString } from '../../output/Data.Ord/index.js';
import { Tuple } from '../../output/Data.Tuple/index.js';
import {
  ADT, Any, Array as ArrayTy, Boolean as BoolTy, Func, Int, LitArray, LitBoolean, LitInt,
  LitRecord, Number as NumTy, Prop, Qualified, Record, Row, String as StrTy, SumType, Unit as UnitTy,
} from '../../output/PureScript.Backend.Optimizer.CoreFn/index.js';
import {
  Abs, Accessor, App, Branch, CtorSaturated, Fail, GetCtorField, GetProp, Let, LetRec,
  Lit, Local, Op1, Op2, OpAdd, OpBooleanAnd, OpEq, OpIntNum, OpIntOrd, OpIsTag, OpLt,
  Pair, PrimOp, Typed, Var,
} from '../../output/PureScript.Backend.Optimizer.Syntax/index.js';

const M = 'DirectHeadAndTailJoin';
const iTy = Int.value;
const nTy = NumTy.value;
const bTy = BoolTy.value;
const sTy = StrTy.value;
const uTy = UnitTy.value;
const anyTy = Any.value;
const arrAny = new ArrayTy(anyTy);
const mapTy = new ADT('Map', ['Data', 'Map', 'Internal', 'Map'], [sTy, anyTy]);
const ordStrTy = new ADT('Ord', ['Data', 'Ord', 'Ord'], [sTy]);
const boxATy = new ADT('BoxA', [M, 'BoxA'], []);
const boxBTy = new ADT('BoxB', [M, 'BoxB'], []);
const stepRecTy = new Record(new Row([
  new Tuple('flag', bTy),
  new Tuple('payload', anyTy),
  new Tuple('tag', iTy),
  new Tuple('val', boxATy),
], Nothing.value));

const q = (mod, name) => new Qualified(mod === null ? Nothing.value : new Just(mod), name);
const param = (name, lvl) => new Tuple(new Just(name), lvl);
const loc = (name, lvl) => new Local(new Just(name), lvl);
const litI = n => new Lit(new LitInt(n));
const litB = b => new Lit(new LitBoolean(b));
const eqI = (a, b) => new PrimOp(new Op2(new OpIntOrd(OpEq.value), a, b));
const ltI = (a, b) => new PrimOp(new Op2(new OpIntOrd(OpLt.value), a, b));
const addI = (a, b) => new PrimOp(new Op2(new OpIntNum(OpAdd.value), a, b));
const andB = (a, b) => new PrimOp(new Op2(OpBooleanAnd.value, a, b));

const unitVal = new Var(q('Data.Unit', 'unit'));
const snocVar = new Var(q('Data.Array', 'snoc'));
const insertVar = new Var(q('Data.Map.Internal', 'insert'));
const ordStrVar = new Var(q('Data.Ord', 'ordString'));

// 1. UnboxedRecRet with passthrough Local fallback + box_shared <-> into_class_shared round-trip
const passthroughStep = new Abs(
  [param('flag', 0), param('cur', 1)],
  new Branch(
    [
      new Pair(
        loc('flag', 0),
        new Lit(new LitRecord([
          new Prop('flag', litB(true)),
          new Prop('payload', new Accessor(loc('cur', 1), new GetProp('payload'))),
          new Prop('tag', litI(7)),
          new Prop('val', new CtorSaturated(q(M, 'BoxA'), SumType.value, 'BoxA', 'BoxA', [new Tuple('value0', litI(99))])),
        ])),
      ),
      new Pair(
        new Accessor(loc('cur', 1), new GetProp('flag')),
        new Lit(new LitRecord([
          new Prop('flag', litB(false)),
          new Prop('payload', new Accessor(loc('cur', 1), new GetProp('payload'))),
          new Prop('tag', litI(11)),
          new Prop('val', new Typed(boxATy, new Accessor(loc('cur', 1), new GetProp('val')))),
        ])),
      ),
    ],
    loc('cur', 1),
  ),
);

const usePassthrough = new Abs(
  [param('flag', 0), param('cur', 1)],
  new Let(
    new Just('r'), 2,
    new App(new Var(q(M, 'passthroughStep')), [loc('flag', 0), loc('cur', 1)]),
    new Lit(new LitRecord([
      new Prop('flag', new Accessor(loc('r', 2), new GetProp('flag'))),
      new Prop('payload', new Accessor(loc('r', 2), new GetProp('payload'))),
      new Prop('tag', new Accessor(loc('r', 2), new GetProp('tag'))),
      new Prop('val', new Typed(boxATy, new Accessor(loc('r', 2), new GetProp('val')))),
    ])),
  ),
);

// 2. Tail-join guarded TCO loop with snoc (non-falling-through arm must move acc)
//    + short-circuiting Let inside tail-join spine.
const bomb = new Abs([param('x', 0)], new Fail('short-circuit violated'));

const guardedCollect = new Abs(
  [param('n', 0)],
  new LetRec(
    1,
    [new Tuple('go', new Abs(
      [param('i', 2), param('acc', 3)],
      new Let(
        new Just('fail'), 4,
        new Abs([param('_u', 5)], loc('acc', 3)),
        new Branch(
          [new Pair(
            ltI(loc('i', 2), loc('n', 0)),
            new Let(
              new Just('lhs'), 6,
              eqI(loc('i', 2), litI(-1)),
              new Let(
                new Just('rhsWork'), 7,
                new App(new Var(q(M, 'bomb')), [loc('i', 2)]),
                new Let(
                  new Just('cond'), 8,
                  andB(loc('lhs', 6), loc('rhsWork', 7)),
                  new Branch(
                    [new Pair(loc('cond', 8), new App(loc('fail', 4), [unitVal]))],
                    new App(loc('go', 1), [addI(loc('i', 2), litI(1)), new App(snocVar, [loc('acc', 3), loc('i', 2)])]),
                  ),
                ),
              ),
            ),
          )],
          new App(loc('fail', 4), [unitVal]),
        ),
      ),
    ))],
    new App(loc('go', 1), [litI(0), new Lit(new LitArray([]))]),
  ),
);

// 3. Map fold with dead value alias (value is BoxA ADT, NOT String!)
const mapKeysOnly = new Abs(
  [param('m', 0)],
  new LetRec(
    1,
    [new Tuple('go', new Abs(
      [param('acc', 2), param('node', 3)],
      new Branch(
        [
          new Pair(
            new PrimOp(new Op1(new OpIsTag(q('Data.Map.Internal', 'Leaf')), loc('node', 3))),
            loc('acc', 2),
          ),
          new Pair(
            new PrimOp(new Op1(new OpIsTag(q('Data.Map.Internal', 'Node')), loc('node', 3))),
            new App(loc('go', 1), [
              new Let(
                new Just('k'), 4,
                new Accessor(loc('node', 3), new GetCtorField(q('Data.Map.Internal', 'Node'), SumType.value, 'Map', 'Node', 'value2', 2)),
                new Let(
                  new Just('v'), 5,
                  new Accessor(loc('node', 3), new GetCtorField(q('Data.Map.Internal', 'Node'), SumType.value, 'Map', 'Node', 'value3', 3)),
                  new Let(
                    new Just('deadAlias'), 6,
                    loc('v', 5),
                    new App(insertVar, [
                      ordStrVar,
                      loc('k', 4),
                      unitVal,
                      new App(loc('go', 1), [
                        loc('acc', 2),
                        new Accessor(loc('node', 3), new GetCtorField(q('Data.Map.Internal', 'Node'), SumType.value, 'Map', 'Node', 'value4', 4)),
                      ]),
                    ]),
                  ),
                ),
              ),
              new Accessor(loc('node', 3), new GetCtorField(q('Data.Map.Internal', 'Node'), SumType.value, 'Map', 'Node', 'value5', 5)),
            ]),
          ),
        ],
        new Fail('non-exhaustive Map'),
      ),
    ))],
    new App(loc('go', 1), [new Var(q('Data.Map.Internal', 'Leaf')), loc('m', 0)]),
  ),
);

// 4. Distinct ADT unsafeCoerce guard: BoxA -> Any -> BoxB must still compile
const distinctCoerce = new Abs(
  [param('flag', 0), param('a', 1), param('b', 2)],
  new Branch(
    [new Pair(loc('flag', 0), new Typed(boxBTy, new Typed(anyTy, loc('a', 1))))],
    loc('b', 2),
  ),
);

let arities = emptyMap;
arities = insert(ordString)(`${M}_BoxA`)(new Func([iTy], boxATy))(arities);
arities = insert(ordString)(`${M}_BoxB`)(new Func([iTy], boxBTy))(arities);
arities = insert(ordString)(`${M}_passthroughStep`)(new Func([bTy, stepRecTy], stepRecTy))(arities);
arities = insert(ordString)(`${M}_usePassthrough`)(new Func([bTy, stepRecTy], stepRecTy))(arities);
arities = insert(ordString)(`${M}_bomb`)(new Func([iTy], bTy))(arities);
arities = insert(ordString)(`${M}_guardedCollect`)(new Func([iTy], arrAny))(arities);
arities = insert(ordString)(`${M}_mapKeysOnly`)(new Func([mapTy], mapTy))(arities);
arities = insert(ordString)(`${M}_distinctCoerce`)(new Func([bTy, boxATy, boxBTy], boxBTy))(arities);
arities = insert(ordString)('Data_Unit_unit')(uTy)(arities);
arities = insert(ordString)('Data_Array_snoc')(new Func([arrAny, anyTy], arrAny))(arities);
arities = insert(ordString)('Data_Map_Internal_Leaf')(mapTy)(arities);
arities = insert(ordString)('Data_Map_Internal_Node')(new Func([iTy, iTy, anyTy, anyTy, mapTy, mapTy], mapTy))(arities);
arities = insert(ordString)('Data_Map_Internal_insert')(new Func([ordStrTy, anyTy, anyTy, mapTy], mapTy))(arities);
arities = insert(ordString)('Data_Ord_ordString')(ordStrTy)(arities);

const bindings = [
  new Tuple('passthroughStep', passthroughStep),
  new Tuple('usePassthrough', usePassthrough),
  new Tuple('bomb', bomb),
  new Tuple('guardedCollect', guardedCollect),
  new Tuple('mapKeysOnly', mapKeysOnly),
  new Tuple('distinctCoerce', distinctCoerce),
];

const dataDecls = [
  { name: 'BoxA', constructors: [{ name: 'BoxA', fields: [iTy] }] },
  { name: 'BoxB', constructors: [{ name: 'BoxB', fields: [iTy] }] },
];

const generated = codegenModule(arities)(emptyMap)({ name: M, dataDecls, classDecls: [] })({
  name: M,
  imports: [],
  exports: ['passthroughStep', 'usePassthrough', 'guardedCollect', 'mapKeysOnly', 'distinctCoerce'],
  bindings: [{ recursive: false, bindings }],
});

// Structural assertions:
assert.ok(generated.includes(`${M}_passthroughStep__unboxed`), `expected passthroughStep__unboxed companion:\n${generated}`);
const usePassthroughBody = generated.slice(
  generated.indexOf(`pub fn ${M}_usePassthrough`),
  generated.indexOf(`pub fn ${M}_bomb`),
);
assert.doesNotMatch(
  usePassthroughBody,
  /into_class_shared::<crate::BoxA>\(\)/,
  `must eliminate box_shared <-> into_class_shared round-trip on BoxA in usePassthrough:\n${usePassthroughBody}`,
);
assert.match(
  generated,
  /(?:purust_array_into_boxed_vec\(purs_local_3\)|__sv_purs_local_3\.push\()/,
  `guarded TCO snoc loop must not clone accumulator:\n${generated}`,
);
assert.match(
  generated,
  /\(purs_local_6 && \{[\s\S]*DirectHeadAndTailJoin_bomb/,
  `LetTailJoin must sink rhsWork into RHS of &&:\n${generated}`,
);
assert.ok(
  generated.includes('__purust_map_fold_entries_str'),
  `expected specialized string-key map fold in mapKeysOnly:\n${generated}`,
);
assert.doesNotMatch(
  generated,
  /__fm_v_ref\.unwrap_string_ref\(\)/,
  `dead non-String alias in Map fold must never unwrap_string_ref:\n${generated}`,
);

const runtime = fileURLToPath(new URL('../../runtime/perceus_ptr/src/lib.rs', import.meta.url));
const rust = `extern crate self as purust_core;
#[path = ${JSON.stringify(runtime)}]
mod perceus_ptr;

#[allow(non_snake_case, non_camel_case_types, dead_code, unused_imports, unused_variables, unused_mut)]
pub mod Purs_Data_Unit {
    pub fn Data_Unit_unit() {}
}
#[allow(non_snake_case, non_camel_case_types, dead_code, unused_imports, unused_variables, unused_mut)]
pub mod Purs_Data_Ord {
    pub fn Data_Ord_ordString() -> crate::UnknownType { crate::Value::Unit }
}
#[allow(non_snake_case, non_camel_case_types, dead_code, unused_imports, unused_variables, unused_mut)]
pub mod Purs_Data_Map_Internal {
    use super::*;
    #[derive(Clone)]
    pub enum Map {
        Leaf,
        Node(i64, i64, Value, Value, std::rc::Rc<Map>, std::rc::Rc<Map>),
    }
    pub fn Data_Map_Internal_Leaf() -> std::rc::Rc<Map> { std::rc::Rc::new(Map::Leaf) }
    pub fn __purust_map_fold_entries_str<B, F>(m: &Map, acc: B, mut f: F) -> B
    where F: FnMut(B, &str, &Value) -> B {
        fn go<B, F: FnMut(B, &str, &Value) -> B>(m: &Map, acc: B, f: &mut F) -> B {
            match m {
                Map::Leaf => acc,
                Map::Node(_, _, k, v, l, r) => {
                    let a1 = go(l.as_ref(), acc, f);
                    let a2 = f(a1, k.unwrap_string_ref(), v);
                    go(r.as_ref(), a2, f)
                }
            }
        }
        go(m, acc, &mut f)
    }
    pub fn __purust_map_insert_str(k: &str, v: Value, m: std::rc::Rc<Map>) -> std::rc::Rc<Map> {
        std::rc::Rc::new(Map::Node(1, 1, Value::SharedString(PursString::from_str_slice(k)), v, m, Data_Map_Internal_Leaf()))
    }
    pub fn Data_Map_Internal_insert(_ord: Value, k: Value, v: Value, m: std::rc::Rc<Map>) -> std::rc::Rc<Map> {
        __purust_map_insert_str(k.unwrap_string_ref(), v, m)
    }
    pub fn count_nodes(m: &Map) -> usize {
        match m {
            Map::Leaf => 0,
            Map::Node(_, _, _, _, l, r) => 1 + count_nodes(l) + count_nodes(r),
        }
    }
}
use Purs_Data_Unit::*;
use Purs_Data_Ord::*;
use Purs_Data_Map_Internal::*;

${generated}

fn mk_step(flag: bool, payload: Value, tag: i64, box_n: i64) -> Value {
    Record_flag_payload_tag_val::into_value(Record_flag_payload_tag_val {
        flag: Some(mk_bool(flag)),
        payload: Some(payload),
        tag: Some(mk_int(tag)),
        val: Some(Value::box_shared(std::rc::Rc::new(BoxA::BoxA(box_n)))),
        ..Default::default()
    })
}

fn check_payload(payload: Value, verify: impl Fn(&Value)) {
    let cur = mk_step(false, payload.clone(), 3, 42);
    let r_pass = DirectHeadAndTailJoin_usePassthrough(false, cur.clone());
    assert_eq!(r_pass.get_tag().unwrap_int(), 3);
    assert_eq!(match *r_pass.get_val().unwrap_class::<BoxA>() { BoxA::BoxA(n) => n }, 42);
    verify(&r_pass.get_payload());

    let r_set = DirectHeadAndTailJoin_usePassthrough(true, cur);
    assert_eq!(r_set.get_tag().unwrap_int(), 7);
    assert_eq!(match *r_set.get_val().unwrap_class::<BoxA>() { BoxA::BoxA(n) => n }, 99);
    verify(&r_set.get_payload());
}

fn main() {
    // Multi-type UnboxedRecRet passthrough: Int, Number (NaN/-0.0/±Inf), String, Boolean, Record, ADT
    check_payload(mk_int(-123), |v| assert_eq!(v.unwrap_int(), -123));
    check_payload(mk_number(f64::NAN), |v| assert!(v.unwrap_number().is_nan()));
    check_payload(mk_number(-0.0), |v| { let n = v.unwrap_number(); assert!(n == 0.0 && n.is_sign_negative()); });
    check_payload(mk_number(f64::INFINITY), |v| assert!(v.unwrap_number().is_infinite() && v.unwrap_number().is_sign_positive()));
    check_payload(mk_number(f64::NEG_INFINITY), |v| assert!(v.unwrap_number().is_infinite() && v.unwrap_number().is_sign_negative()));
    check_payload(mk_shared_string("hello".to_string()), |v| assert_eq!(v.unwrap_string_ref(), "hello"));
    check_payload(mk_bool(true), |v| assert!(v.unwrap_bool()));
    check_payload(Value::record_raw([("tag", mk_int(5))]), |v| assert_eq!(v.get_tag().unwrap_int(), 5));
    check_payload(Value::box_shared(std::rc::Rc::new(BoxB::BoxB(88))), |v| {
        assert_eq!(match *v.unwrap_class::<BoxB>() { BoxB::BoxB(n) => n }, 88);
    });

    // Guarded tail-join collect + short-circuiting (must NOT call bomb!)
    let collected = DirectHeadAndTailJoin_guardedCollect(5);
    let items = collected.unwrap_array();
    assert_eq!(items.len(), 5);
    for (i, item) in items.iter().enumerate() {
        assert_eq!(item.unwrap_int(), i as i64);
    }

    // Map fold with non-String ADT values + dead value alias must NOT panic
    let m0 = Data_Map_Internal_Leaf();
    let m1 = __purust_map_insert_str("a", Value::box_shared(std::rc::Rc::new(BoxA::BoxA(1))), m0);
    let m2 = __purust_map_insert_str("b", Value::box_shared(std::rc::Rc::new(BoxA::BoxA(2))), m1);
    let keys = DirectHeadAndTailJoin_mapKeysOnly(m2);
    assert_eq!(count_nodes(keys.as_ref()), 2);

    // Distinct ADT coercion fallback (untaken branch compiles cleanly, taken branch returns BoxB)
    let coerced = DirectHeadAndTailJoin_distinctCoerce(
        false,
        std::rc::Rc::new(BoxA::BoxA(1)),
        std::rc::Rc::new(BoxB::BoxB(77)),
    );
    assert_eq!(match *coerced { BoxB::BoxB(n) => n }, 77);
}
`;

const fields = setFromFoldable(foldableArray)(ordString)(['flag,payload,tag,val', 'tag']);
const dir = mkdtempSync(join(tmpdir(), 'purust-direct-head-tail-join-'));
try {
  const source = join(dir, 'test.rs');
  const binary = join(dir, 'test');
  for (const threaded of [false, true]) {
    const prelude = codegenPrelude(fields);
    writeFileSync(source, (threaded ? threadedPrelude(prelude) : prelude) + '\n' + (threaded ? threadedRust(rust) : rust));
    const flags = threaded ? ['--cfg', 'feature="threaded"'] : [];
    for (const [command, args] of [['rustc', ['--edition=2021', ...flags, source, '-o', binary]], [binary, []]]) {
      const result = spawnSync(command, args, { encoding: 'utf8', timeout: 30000 });
      assert.equal(result.status, 0, `${command} (threaded=${threaded}): ${result.error ?? ''}\n${result.stdout}\n${result.stderr}`);
    }
  }
  console.log('DirectHeadAndTailJoin passed across Int, Number (NaN/-0.0/±Inf), String, Boolean, Record, ADT, and Map folds in Rc and Arc modes.');
} finally {
  rmSync(dir, { recursive: true, force: true });
}
