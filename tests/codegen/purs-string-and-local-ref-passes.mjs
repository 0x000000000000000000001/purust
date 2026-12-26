import assert from 'node:assert/strict';
import test from 'node:test';
import { mkdtempSync, rmSync, writeFileSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { spawnSync } from 'node:child_process';
import { fileURLToPath } from 'node:url';
import { codegenModuleWithLayouts, codegenPreludeWithRenamesAndLayouts } from '../../output/Purust.CodeGen/index.js';
import { threadedPrelude, threadedRust } from '../../output/Purust.Threading/index.js';
import { empty as emptyMap, fromFoldable as mapFromFoldable } from '../../output/Data.Map/index.js';
import { empty as emptySet, fromFoldable as setFromFoldable } from '../../output/Data.Set/index.js';
import { foldableArray } from '../../output/Data.Foldable/index.js';
import { ordString } from '../../output/Data.Ord/index.js';
import { Just, Nothing } from '../../output/Data.Maybe/index.js';
import { Tuple } from '../../output/Data.Tuple/index.js';
import {
  ADT, Any, Boolean as BoolTy, Func, Int, LitBoolean, LitInt, LitRecord, LitString,
  Prop, Qualified, String as StrTy, Unit,
} from '../../output/PureScript.Backend.Optimizer.CoreFn/index.js';
import {
  Abs, App, Branch, EffectBind, EffectDefer, EffectPure, EffectRefNew,
  EffectRefRead, EffectRefWrite, Let, Lit, Local, Op2, OpAdd, OpEq, OpIntNum,
  OpIntOrd, OpLt, Pair, PrimEffect, PrimOp, Typed, Var,
} from '../../output/PureScript.Backend.Optimizer.Syntax/index.js';

const M = 'PursStringAndLocalRef';
const q = (m, n) => new Qualified(new Just(m), n);
const v = (m, n) => new Var(q(m, n));
const loc = (n, l) => new Local(new Just(n), l);
const p = (n, l) => new Tuple(new Just(n), l);
const litI = (n) => new Lit(new LitInt(n));
const litB = (b) => new Lit(new LitBoolean(b));
const litS = (s) => new Lit(new LitString(s));
const app = (fn, args) => new App(fn, args);
const typed = (ty, e) => new Typed(ty, e);

// 1. Single-use local Abs + alias beta-reduction:
//    let f = \x -> a == x in let g = f in g b
const singleUseAbsTy = new Func([Int.value, Int.value], BoolTy.value);
const singleUseAbs = typed(singleUseAbsTy, new Abs([p('a', 0), p('b', 1)],
  new Let(new Just('f'), 2,
    new Abs([p('x', 3)], new PrimOp(new Op2(new OpIntOrd(OpEq.value), loc('a', 0), loc('x', 3)))),
    new Let(new Just('g'), 4,
      typed(new Func([Int.value], BoolTy.value), loc('f', 2)),
      app(loc('g', 4), [loc('b', 1)])))));

// 2. Local non-escaping STRef String + STRef Boolean inside Control.Monad.ST.Internal.while
//    (mirrors PureScript.CST.Lexer.many's ST loop without heap STRef allocations)
const stWhileTy = new Func([StrTy.value, Int.value], StrTy.value);
const stWhile = typed(stWhileTy, new Abs([p('initS', 0), p('n', 1)],
  app(v('Control.Monad.ST.Internal', 'run'), [
    new EffectDefer(
      new EffectBind(new Just('sRef'), 2, new PrimEffect(new EffectRefNew(loc('initS', 0))),
        new EffectBind(new Just('keepRef'), 3, new PrimEffect(new EffectRefNew(litB(true))),
          new EffectBind(new Just('cntRef'), 4, new PrimEffect(new EffectRefNew(litI(0))),
            new EffectBind(Nothing.value, 5,
              app(v('Control.Monad.ST.Internal', 'while'), [
                new EffectDefer(new PrimEffect(new EffectRefRead(loc('keepRef', 3)))),
                new EffectDefer(
                  new EffectBind(new Just('i'), 6, new PrimEffect(new EffectRefRead(loc('cntRef', 4))),
                    new Branch([
                      new Pair(
                        new PrimOp(new Op2(new OpIntOrd(OpLt.value), loc('i', 6), loc('n', 1))),
                        new EffectBind(new Just('cur'), 7, new PrimEffect(new EffectRefRead(loc('sRef', 2))),
                          new EffectBind(Nothing.value, 8,
                            new PrimEffect(new EffectRefWrite(loc('sRef', 2), app(v('Data.Semigroup', 'concatString'), [loc('cur', 7), litS('!')]))),
                            new EffectBind(Nothing.value, 9,
                              new PrimEffect(new EffectRefWrite(loc('cntRef', 4), new PrimOp(new Op2(new OpIntNum(OpAdd.value), loc('i', 6), litI(1))))),
                              new EffectPure(v('Data.Unit', 'unit')))))),
                    ],
                    new EffectBind(Nothing.value, 10,
                      new PrimEffect(new EffectRefWrite(loc('keepRef', 3), litB(false))),
                      new EffectPure(v('Data.Unit', 'unit')))))),
              ]),
              new PrimEffect(new EffectRefRead(loc('sRef', 2)))))))),
  ])));

// 3. Single-use Branch-App beta reduction:
//    (if flag then (\x -> x + 1) else (\x -> x + 10)) n
const branchAppTy = new Func([BoolTy.value, Int.value], Int.value);
const branchApp = typed(branchAppTy, new Abs([p('flag', 0), p('n', 1)],
  app(
    new Branch([
      new Pair(loc('flag', 0), new Abs([p('x', 2)], new PrimOp(new Op2(new OpIntNum(OpAdd.value), loc('x', 2), litI(1))))),
    ],
    new Abs([p('y', 3)], new PrimOp(new Op2(new OpIntNum(OpAdd.value), loc('y', 3), litI(10))))),
    [loc('n', 1)])));

// 4. Class dictionary LitRecord inside a Let must NOT be misclassified as UnboxedRecord:
const dictAdtTy = new ADT(`${M}.MiniEq`, [M, 'MiniEq'], []);
const dictLetTy = new Func([Int.value], Int.value);
const dictLet = typed(dictLetTy, new Abs([p('n', 0)],
  new Let(new Just('d'), 1,
    typed(dictAdtTy, new Lit(new LitRecord([
      new Prop('tag', typed(new Func([Int.value], Int.value), new Abs([p('x', 2)], new PrimOp(new Op2(new OpIntNum(OpAdd.value), loc('x', 2), litI(5)))))),
    ]))),
    app(v(M, 'useDict'), [loc('d', 1), loc('n', 0)]))));

const arities = mapFromFoldable(ordString)(foldableArray)([
  new Tuple(`${M}_singleUseAbs`, singleUseAbsTy),
  new Tuple(`${M}_stWhile`, stWhileTy),
  new Tuple(`${M}_branchApp`, branchAppTy),
  new Tuple(`${M}_dictLet`, dictLetTy),
  new Tuple(`${M}_useDict`, new Func([dictAdtTy, Int.value], Int.value)),
  new Tuple('Control_Monad_ST_Internal_run', new Func([Any.value], Any.value)),
  new Tuple('Control_Monad_ST_Internal_while', new Func([Any.value, Any.value], Unit.value)),
  new Tuple('Data_Semigroup_concatString', new Func([StrTy.value, StrTy.value], StrTy.value)),
  new Tuple('Data_Unit_unit', Unit.value),
]);

const modCode = codegenModuleWithLayouts(emptyMap)({
  threaded: false,
  moduleValues: emptySet,
  moduleExports: emptySet,
  fieldRenames: emptyMap,
  knownRecordShapes: emptySet,
  jsonSchemas: false,
  jsonLayouts: false,
  jsonArrays: false,
  uncurriedFns: emptySet,
  externalStrBorrowFns: emptyMap,
})(emptyMap)(arities)(emptyMap)({
  name: M,
  dataDecls: [],
  classDecls: [{
    name: 'MiniEq',
    vars: [],
    methods: [new Tuple('tag', new Func([Int.value], Int.value))],
    superclasses: [],
  }],
})({
  name: M,
  foreign: emptySet,
  bindings: [{
    recursive: false,
    bindings: [
      new Tuple('singleUseAbs', singleUseAbs),
      new Tuple('stWhile', stWhile),
      new Tuple('branchApp', branchApp),
      new Tuple('dictLet', dictLet),
    ],
  }],
});

test('structural codegen assertions for single-use Abs/Branch beta-reduction, class dict LitRecord, and local STRef scalarization', () => {
  const absFn = modCode.slice(modCode.indexOf(`pub fn ${M}_singleUseAbs`), modCode.indexOf(`pub fn ${M}_stWhile`));
  assert.doesNotMatch(absFn, /Func1::Shared/, 'single-use local Abs + alias must beta-reduce without allocating an Rc closure');

  const stFn = modCode.slice(modCode.indexOf(`pub fn ${M}_stWhile`), modCode.indexOf(`pub fn ${M}_branchApp`));
  assert.doesNotMatch(stFn, /Control_Monad_ST_Internal_new_now/, 'non-escaping local STRef String/Boolean/Int in while loop must scalarize to stack locals');
  assert.match(stFn, /let mut __purust_lref_purs_local_2: crate::UnknownType/, 'STRef String must scalarize to stack UnknownType local');
  assert.match(stFn, /let mut __purust_lref_purs_local_3: bool = true;/, 'STRef Boolean must scalarize to stack bool local');
  assert.match(stFn, /while __purust_lref_purs_local_3 \{/, 'ST.while reading a scalarized STRef Boolean must loop directly on bool');
  assert.match(stFn, /let mut __purust_lref_purs_local_4: i64/, 'STRef Int must scalarize to stack i64 local');

  const branchFn = modCode.slice(modCode.indexOf(`pub fn ${M}_branchApp`), modCode.indexOf(`pub fn ${M}_dictLet`));
  assert.doesNotMatch(branchFn, /Func1::Shared/, 'single-use Branch-App must beta-reduce arms without closure allocation');

  const dictFn = modCode.slice(modCode.indexOf(`pub fn ${M}_dictLet`));
  assert.match(dictFn, /MiniEq\s*\{/, 'class dictionary LitRecord must emit typed class struct, never UnboxedRecord');
  assert.doesNotMatch(dictFn, /__purust_ur_/, 'class dictionary LitRecord must not be misclassified as UnboxedRecord');
});

const root = fileURLToPath(new URL('../../', import.meta.url));
const runtime = join(root, 'runtime/perceus_ptr/src/lib.rs');

function buildAndRun(threaded) {
  const preludeRaw = codegenPreludeWithRenamesAndLayouts(emptyMap)(emptyMap)([]);
  const prelude = threaded ? threadedPrelude(preludeRaw) : preludeRaw;
  const body = threaded ? threadedRust(modCode) : modCode;
  const rc = threaded ? 'std::sync::Arc' : 'std::rc::Rc';

  const src = `${prelude}
extern crate self as purust_core;
#[path = ${JSON.stringify(runtime)}] mod perceus_ptr;

#[allow(non_snake_case)]
mod Purs_Data_Unit {
    pub fn Data_Unit_unit() -> () { () }
}
#[allow(non_snake_case)]
mod Purs_Data_Semigroup {
    pub fn Data_Semigroup_concatString(a: purust_core::PursString, b: purust_core::PursString) -> purust_core::PursString {
        a.append_str(b.as_str())
    }
}
use Purs_Data_Unit::*;
use Purs_Data_Semigroup::*;

pub fn ${M}_useDict(d: ${rc}<crate::MiniEq>, n: i64) -> i64 {
    (d.tag)(n)
}

${body}

fn main() {
    // 1. Single-use Abs + alias beta-reduction
    assert!(${M}_singleUseAbs(42, 42));
    assert!(!${M}_singleUseAbs(42, 7));

    // 1b. Single-use Branch-App and class dictionary LitRecord
    assert_eq!(${M}_branchApp(true, 5), 6);
    assert_eq!(${M}_branchApp(false, 5), 15);
    assert_eq!(${M}_dictLet(10), 15);

    // 2. Scalarized STRef String + Boolean + Int inside ST.while (inline + heap + Unicode)
    assert_eq!(${M}_stWhile("hi".into(), 0), "hi");
    assert_eq!(${M}_stWhile("hi".into(), 3), "hi!!!");
    assert_eq!(${M}_stWhile("0123456789abcdef_long".into(), 4), "0123456789abcdef_long!!!!");
    assert_eq!(${M}_stWhile("café🚀".into(), 2), "café🚀!!");

    // 3. PursString invariants: SSO, static (>15B), shared Rc slices, COW append, cp_len/cu_len, surrogates
    assert_eq!(std::mem::size_of::<PursString>(), 16);
    let s_inline = PursString::from_static("hello");
    assert_eq!(s_inline.cu_len(), 5);
    assert_eq!(s_inline.cp_len(), 5);
    assert!(!s_inline.needs_drop());

    let s_static_ascii = PursString::from_static("0123456789abcdef_static_ascii");
    assert_eq!(s_static_ascii.cu_len(), 29);
    assert_eq!(s_static_ascii.cp_len(), 29);
    assert!(s_static_ascii.is_ascii_fast());
    assert!(!s_static_ascii.needs_drop());
    let s_static_sub = s_static_ascii.slice_bytes(10, 29);
    assert_eq!(s_static_sub, "abcdef_static_ascii");
    assert_eq!(s_static_sub.cp_len(), 19);

    let s_static_uni = PursString::from_static("héllo_wörld_unicode_literal_🚀");
    assert!(!s_static_uni.is_ascii_fast());
    assert_eq!(s_static_uni.cp_len(), 29);

    // Surrogate pair (😀 = 2 UTF-16 code units, 1 code point) and shifted BMP (U+E000)
    let emoji = PursString::from_std_string(purust_string_from_utf8("a😀b\u{e000}c"));
    assert_eq!(emoji.cu_len(), 6);
    assert_eq!(emoji.cp_len(), 5);
    assert_eq!(Value::SharedString(emoji.clone()).str_cu_length(), 6);
    assert_eq!(Value::SharedString(emoji.clone()).str_cp_length(), 5);

    // Shared slice + COW append aliasing check
    let base = PursString::from_std_string("0123456789abcdef_shared_buf".to_owned());
    let snap = base.clone();
    let appended = base.append_str("_tail");
    assert_eq!(snap, "0123456789abcdef_shared_buf");
    assert_eq!(appended, "0123456789abcdef_shared_buf_tail");
    assert_eq!(appended.clone().drop_cu(10), "abcdef_shared_buf_tail");
    assert_eq!(appended.clone().take_cu(16), "0123456789abcdef");
    assert_eq!(appended.slice_cu(10, 16), "abcdef");
    assert_eq!(String::from("abcdef"), appended.slice_cu(10, 16));

    // 3b. PursString::to_utf8_cow and from_utf8_owned across ASCII, BMP, shifted U+E000, and astral emoji
    assert!(matches!(s_inline.to_utf8_cow(), std::borrow::Cow::Borrowed("hello")));
    assert!(matches!(s_static_ascii.to_utf8_cow(), std::borrow::Cow::Borrowed("0123456789abcdef_static_ascii")));
    let bmp_ps = PursString::from_utf8_owned("café_λ_→".to_owned());
    assert!(matches!(bmp_ps.to_utf8_cow(), std::borrow::Cow::Borrowed("café_λ_→")));
    let astral_ps = PursString::from_utf8_owned("a😀b\u{e000}c".to_owned());
    assert_eq!(astral_ps.to_utf8_cow().as_ref(), "a😀b\u{e000}c");

    // 3c. Legacy FFI SharedString normalization
    let norm_s = purust_core::purust_normalize_ffi_value(Value::SharedString(PursString::from_static("pg_param")));
    assert!(matches!(norm_s, Value::String(ref s) if s == "pg_param"));
    let norm_i = purust_core::purust_normalize_ffi_value(mk_int(99));
    assert_eq!(norm_i.unwrap_int(), 99);
    let norm_src = [Value::SharedString(PursString::from_static("x")), mk_int(7)];
    let norm_vec = purust_core::purust_normalize_ffi_slice(&norm_src);
    assert!(matches!(&norm_vec[0], Value::String(s) if s == "x"));
    assert_eq!(norm_vec[1].unwrap_int(), 7);

    // 4. call_funcN_slow: over-saturated (Func3 via call_func2/call_func1) and under-saturated (Func1 via call_func2)
    let f3 = Value::Func3(Func3::Static(|a, b, c| mk_int(a.unwrap_int() * 100 + b.unwrap_int() * 10 + c.unwrap_int())));
    let p1 = f3.call_func1(mk_int(1));
    assert_eq!(p1.call_func2(mk_int(2), mk_int(3)).unwrap_int(), 123);
    let p2 = f3.call_func2(mk_int(4), mk_int(5));
    assert_eq!(p2.call_func1(mk_int(6)).unwrap_int(), 456);

    let f_curried = Value::Func1(Func1::Static(|a| {
        Value::Func1(Func1::Shared(${rc}::new(move |b: Value| mk_int(a.unwrap_int() + b.unwrap_int()))))
    }));
    assert_eq!(f_curried.call_func2(mk_int(17), mk_int(25)).unwrap_int(), 42);
}
`;
  const dir = mkdtempSync(join(tmpdir(), `purust-pstr-lref-${threaded ? 'arc' : 'rc'}-`));
  try {
    const rsPath = join(dir, 'main.rs');
    const binPath = join(dir, 'main');
    writeFileSync(rsPath, src);
    const rustcArgs = [
      '--edition=2021', '-O', '-A', 'warnings',
      ...(threaded ? ['--cfg', 'feature="threaded"'] : []),
      rsPath, '-o', binPath,
    ];
    const compile = spawnSync('rustc', rustcArgs, { encoding: 'utf8' });
    assert.equal(compile.status, 0, `rustc (${threaded ? 'Arc' : 'Rc'}) failed:\n${compile.stderr}`);
    const run = spawnSync(binPath, [], { encoding: 'utf8' });
    assert.equal(run.status, 0, `binary (${threaded ? 'Arc' : 'Rc'}) failed:\n${run.stderr}`);
  } finally {
    rmSync(dir, { recursive: true, force: true });
  }
}

test('PursString, local STRef scalarization, single-use Abs beta-reduction, and call_funcN_slow pass in Rc mode', () => {
  buildAndRun(false);
});

test('PursString, local STRef scalarization, single-use Abs beta-reduction, and call_funcN_slow pass in Arc (--threaded) mode', () => {
  buildAndRun(true);
});
