// Regression test for native Data.Float32.Float32 -> f32 type rendering
// (PureScript oracle vs TypeRepr.rs native FFI) and Float32 dictionary/FFI boxing.
import assert from 'node:assert/strict';
import { mkdtempSync, readFileSync, writeFileSync, rmSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { spawnSync } from 'node:child_process';
import { fileURLToPath } from 'node:url';
import {
  codegenExprTypeWithValueEnums,
  codegenModuleWithValueEnums,
  codegenPrelude,
} from '../../output/Purust.CodeGen/index.js';
import { opaqueForeignTypeKey } from '../../output/Purust.DataLayout/index.js';
import { empty as emptyMap, insert as insertMap } from '../../output/Data.Map/index.js';
import { empty as emptySet, insert as insertSet } from '../../output/Data.Set/index.js';
import { ordString } from '../../output/Data.Ord/index.js';
import { ordTuple, Tuple } from '../../output/Data.Tuple/index.js';
import { Just } from '../../output/Data.Maybe/index.js';
import {
  ADT,
  Any,
  Func,
  Int,
  LitInt,
  Number as NumberType,
  Qualified,
} from '../../output/PureScript.Backend.Optimizer.CoreFn/index.js';
import {
  Abs,
  App,
  Lit,
  Local,
  Typed,
  Var,
} from '../../output/PureScript.Backend.Optimizer.Syntax/index.js';
import { runtimeHelpers } from '../../src/Purust/Utf16.js';

const ordKey = ordTuple(ordString)(ordString);
let layoutFacts = emptySet;
layoutFacts = insertSet(ordKey)(opaqueForeignTypeKey('Data.Float32')('Float32'))(layoutFacts);
layoutFacts = insertSet(ordKey)(opaqueForeignTypeKey('Data.Float32')('OpaqueOther'))(layoutFacts);
layoutFacts = insertSet(ordKey)(new Tuple('M', 'ValEnum'))(layoutFacts);

const f32Ty = new ADT('Float32', ['Data', 'Float32', 'Float32'], []);
const f32DottedTy = new ADT('Float32', ['Data.Float32', 'Float32'], []);
const f32OtherTy = new ADT('Other', ['Data', 'Float32', 'Other'], []);
const f32OpaqueOtherTy = new ADT('OpaqueOther', ['Data', 'Float32', 'OpaqueOther'], []);
const voidTy = new ADT('Void', ['Data', 'Void', 'Void'], []);
const pipesXTy = new ADT('X', ['Pipes', 'Internal', 'X'], []);
const valEnumTy = new ADT('ValEnum', ['M', 'ValEnum'], []);

// 1. Verify PureScript reference maps Data.Float32.Float32 -> f32 even when
//    $opaque$Float32 is present in layoutFacts (from foreign import data).
for (const current of ['Data_Float32', 'Consumer']) {
  for (const isRet of [false, true]) {
    assert.equal(codegenExprTypeWithValueEnums(layoutFacts)(current)(isRet)(f32Ty), 'f32');
    assert.equal(codegenExprTypeWithValueEnums(layoutFacts)(current)(isRet)(f32DottedTy), 'f32');
    assert.equal(
      codegenExprTypeWithValueEnums(layoutFacts)(current)(isRet)(f32OtherTy),
      current === 'Data_Float32' ? 'std::rc::Rc<crate::Other>' : 'std::rc::Rc<Purs_Data_Float32::Other>',
    );
    assert.equal(
      codegenExprTypeWithValueEnums(layoutFacts)(current)(isRet)(f32OpaqueOtherTy),
      'crate::UnknownType',
    );
  }
}

// 2. Compile and run the REAL purust_codegen_render_adt from src/Purust/CodeGen/TypeRepr.rs
//    and check exact parity with codegenExprTypeWithValueEnums.
const typeReprRs = readFileSync(new URL('../../src/Purust/CodeGen/TypeRepr.rs', import.meta.url), 'utf8');
const sanitizeFn = typeReprRs.match(/^pub\(crate\) fn purust_codegen_sanitize_ident\([\s\S]*?^\}/m)?.[0];
const renderAdtFn = typeReprRs.match(/^fn purust_codegen_render_adt\([\s\S]*?^\}/m)?.[0];
assert(sanitizeFn, 'purust_codegen_sanitize_ident must exist in TypeRepr.rs');
assert(renderAdtFn, 'purust_codegen_render_adt must exist in TypeRepr.rs');

const nativeCases = [
  ['Data_Float32', 'Float32', ['Data', 'Float32', 'Float32'], 'Some("f32")'],
  ['Consumer', 'Float32', ['Data', 'Float32', 'Float32'], 'Some("f32")'],
  ['Data_Float32', 'Float32', ['Data.Float32', 'Float32'], 'Some("f32")'],
  ['Consumer', 'Float32', ['Data.Float32', 'Float32'], 'Some("f32")'],
  ['Data_Float32', 'Other', ['Data', 'Float32', 'Other'], 'Some("std::rc::Rc<crate::Other>")'],
  ['Consumer', 'Other', ['Data', 'Float32', 'Other'], 'Some("std::rc::Rc<Purs_Data_Float32::Other>")'],
  ['Consumer', 'OpaqueOther', ['Data', 'Float32', 'OpaqueOther'], 'Some("crate::UnknownType")'],
  ['Consumer', 'Void', ['Data', 'Void', 'Void'], 'Some("purust_core::Void")'],
  ['Consumer', 'X', ['Pipes', 'Internal', 'X'], 'Some("purust_core::Void")'],
  ['Consumer', 'ArrayBuffer', ['Data', 'ArrayBuffer', 'Types', 'ArrayBuffer'], 'None'],
  ['Consumer', 'ArrayView', ['Data', 'ArrayBuffer', 'Types', 'ArrayView'], 'None'],
  ['M', 'ValEnum', ['M', 'ValEnum'], 'Some("crate::ValEnum")'],
  ['Consumer', 'ValEnum', ['M', 'ValEnum'], 'Some("Purs_M::ValEnum")'],
];
// Sanity-check every non-delegated native expectation against PureScript oracle.
for (const [current, cls, fqn, expected] of nativeCases) {
  if (!expected.startsWith('Some(')) continue;
  const unwrapped = expected.slice(6, -2);
  const psActual = codegenExprTypeWithValueEnums(layoutFacts)(current)(false)(new ADT(cls, fqn, []));
  assert.equal(psActual, unwrapped, `PureScript oracle mismatch for ${current} / ${fqn.join('.')}`);
}

const directory = mkdtempSync(join(tmpdir(), 'purust-float32-render-'));
try {
  const nativeDriver = `
#![allow(non_snake_case, dead_code, unused_variables)]
${runtimeHelpers}
#[derive(Clone)]
enum Value {
    Str(String),
    Arr(Vec<Value>),
}
impl Value {
    fn as_str(&self) -> Option<&str> {
        match self {
            Value::Str(s) => Some(s.as_str()),
            _ => None,
        }
    }
}
mod Purs_Data_Map_Internal {
    pub struct Map {
        pub entries: Vec<(String, String)>,
    }
}
fn purust_codegen_string_array(v: &Value) -> Option<&[Value]> {
    match v {
        Value::Arr(xs) => Some(xs.as_slice()),
        _ => None,
    }
}
fn purust_codegen_layout_contains(enums: &Purs_Data_Map_Internal::Map, module: &str, name: &str) -> bool {
    enums.entries.iter().any(|(m, n)| m == module && n == name)
}
fn purust_codegen_layout_contains_opaque(enums: &Purs_Data_Map_Internal::Map, module: &str, name: &str) -> bool {
    let key = format!("$opaque\${}", name);
    enums.entries.iter().any(|(m, n)| m == module && n == &key)
}
${sanitizeFn}
${renderAdtFn}
fn mk_fqn(parts: &[&str]) -> Value {
    Value::Arr(parts.iter().map(|s| Value::Str((*s).to_string())).collect())
}
fn main() {
    let enums = Purs_Data_Map_Internal::Map {
        entries: vec![
            ("Data_Float32".to_string(), "$opaque$Float32".to_string()),
            ("Data_Float32".to_string(), "$opaque$OpaqueOther".to_string()),
            ("M".to_string(), "ValEnum".to_string()),
        ],
    };
    ${nativeCases
      .map(
        ([current, cls, fqn, expected]) =>
          `assert_eq!(purust_codegen_render_adt(&enums, ${JSON.stringify(current)}, ${JSON.stringify(cls)}, &mk_fqn(&[${fqn.map((p) => JSON.stringify(p)).join(', ')}])).as_deref(), ${expected});`,
      )
      .join('\n    ')}
    println!("native purust_codegen_render_adt: ${nativeCases.length} parity cases passed");
}
`;
  writeFileSync(join(directory, 'native_check.rs'), nativeDriver);
  const nativeBin = join(directory, 'native_check');
  const buildNative = spawnSync('rustc', ['--edition=2021', '-O', join(directory, 'native_check.rs'), '-o', nativeBin], {
    encoding: 'utf8',
    timeout: 120000,
  });
  assert.equal(buildNative.status, 0, buildNative.error?.message ?? buildNative.stderr);
  const runNative = spawnSync(nativeBin, [], { encoding: 'utf8', timeout: 120000 });
  assert.equal(runNative.status, 0, runNative.error?.message ?? runNative.stderr);

  // 3. End-to-end codegen + execution of a Data.Float32 module with opaque foreign
  //    data, unboxed FFI wrappers, and boxed Any/Value dictionary round-trips.
  const q = (name) => new Qualified(new Just('Data.Float32'), name);
  const local = (name, level) => new Local(new Just(name), level);
  const param = (name, level) => new Tuple(new Just(name), level);
  const binding = (name, type, expr) => new Tuple(name, new Typed(type, expr));

  const bindings = [
    // recip :: Float32 -> Float32 = \x -> div (fromInt 1) x
    binding(
      'recip',
      new Func([f32Ty], f32Ty),
      new Abs(
        [param('x', 0)],
        new Typed(
          f32Ty,
          new App(new Var(q('div')), [
            new Typed(f32Ty, new App(new Var(q('fromInt')), [new Typed(Int.value, new Lit(new LitInt(1)))])),
            new Typed(f32Ty, local('x', 0)),
          ]),
        ),
      ),
    ),
    // boxF32 :: Float32 -> Any = \x -> x
    binding('boxF32', new Func([f32Ty], Any.value), new Abs([param('x', 0)], new Typed(f32Ty, local('x', 0)))),
    // unboxF32 :: Any -> Float32 = \v -> v
    binding('unboxF32', new Func([Any.value], f32Ty), new Abs([param('v', 0)], new Typed(Any.value, local('v', 0)))),
    // toNum :: Float32 -> Number = \x -> toNumber x
    binding(
      'toNum',
      new Func([f32Ty], NumberType.value),
      new Abs([param('x', 0)], new Typed(NumberType.value, new App(new Var(q('toNumber')), [new Typed(f32Ty, local('x', 0))]))),
    ),
  ];

  let arities = emptyMap;
  for (const [name, ty] of [
    ['fromInt', new Func([Int.value], f32Ty)],
    ['div', new Func([f32Ty, f32Ty], f32Ty)],
    ['toNumber', new Func([f32Ty], NumberType.value)],
    ...bindings.map((b) => [b.value0, b.value1.value0]),
  ]) {
    arities = insertMap(ordString)(`Data_Float32_${name}`)(ty)(arities);
  }

  const core = { name: 'Data.Float32', classDecls: [], dataDecls: [] };
  const generated = codegenModuleWithValueEnums(layoutFacts)(arities)(emptyMap)(core)({
    name: 'Data.Float32',
    bindings: [{ recursive: false, bindings }],
  });
  assert.match(generated, /pub fn Data_Float32_recip\([^)]*f32[^)]*\) -> f32/);
  assert.match(generated, /pub fn Data_Float32_boxF32\([^)]*f32[^)]*\) -> crate::UnknownType/);
  assert.match(generated, /pub fn Data_Float32_unboxF32\([^)]*crate::UnknownType[^)]*\) -> f32/);

  const runtime = fileURLToPath(new URL('../../runtime/perceus_ptr/src/lib.rs', import.meta.url));
  const e2eSrc = `${codegenPrelude(emptySet)}
extern crate self as purust_core;
#[path = ${JSON.stringify(runtime)}]
mod perceus_ptr;
#[inline(always)] pub fn Data_Float32_fromInt(n: i64) -> f32 { n as f32 }
#[inline(always)] pub fn Data_Float32_div(a: f32, b: f32) -> f32 { a / b }
#[inline(always)] pub fn Data_Float32_toNumber(x: f32) -> f64 { x as f64 }
${generated}
fn main() {
    assert_eq!(Data_Float32_recip(2.0_f32), 0.5_f32);
    assert_eq!(Data_Float32_recip(-0.0_f32), f32::NEG_INFINITY);
    assert!(Data_Float32_recip(f32::NAN).is_nan());
    assert_eq!(Data_Float32_recip(f32::INFINITY).to_bits(), 0.0_f32.to_bits());
    assert_eq!(Data_Float32_recip(f32::NEG_INFINITY).to_bits(), (-0.0_f32).to_bits());
    for &x in &[0.0_f32, -0.0_f32, 1.5_f32, f32::INFINITY, f32::NEG_INFINITY, f32::NAN] {
        let rt = Data_Float32_unboxF32(Data_Float32_boxF32(x));
        if x.is_nan() {
            assert!(rt.is_nan());
        } else {
            assert_eq!(rt.to_bits(), x.to_bits());
        }
    }
    assert_eq!(Data_Float32_toNum(0.25_f32), 0.25_f64);
    println!("Float32 e2e codegen + boxing parity passed");
}
`;
  writeFileSync(join(directory, 'e2e.rs'), e2eSrc);
  const e2eBin = join(directory, 'e2e');
  const buildE2e = spawnSync('rustc', ['--edition=2021', '-O', join(directory, 'e2e.rs'), '-o', e2eBin], {
    encoding: 'utf8',
    timeout: 120000,
  });
  assert.equal(buildE2e.status, 0, buildE2e.error?.message ?? buildE2e.stderr);
  const runE2e = spawnSync(e2eBin, [], { encoding: 'utf8', timeout: 120000 });
  assert.equal(runE2e.status, 0, runE2e.error?.message ?? runE2e.stderr);
} finally {
  rmSync(directory, { recursive: true, force: true });
}
