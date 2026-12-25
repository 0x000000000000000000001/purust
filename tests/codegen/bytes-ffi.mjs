// End-to-end and structural tests for native `Data.ArrayBuffer.Types.ArrayBuffer`
// and `Data.ArrayBuffer.Types.Uint8Array` (`ArrayView Uint8`) runtime and idiomatic
// Rust FFI support across pure, Effect, Option, Result/Either, Rc, and --threaded (Arc).
import assert from 'node:assert/strict';
import test from 'node:test';
import { mkdirSync, mkdtempSync, writeFileSync, rmSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { spawnSync } from 'node:child_process';
import { fileURLToPath } from 'node:url';
import { fromFoldable as mapFromFoldable, empty as emptyMap } from '../../output/Data.Map/index.js';
import { empty as emptySet } from '../../output/Data.Set/index.js';
import { foldableArray } from '../../output/Data.Foldable/index.js';
import { ordString } from '../../output/Data.Ord/index.js';
import { Just } from '../../output/Data.Maybe/index.js';
import { Tuple } from '../../output/Data.Tuple/index.js';
import {
  ADT, Any, Array as ArrTy, Func, Int, String as Str, TypeApp,
} from '../../output/PureScript.Backend.Optimizer.CoreFn/index.js';
import {
  codegenExprTypeWithValueEnums,
  codegenPrelude,
} from '../../output/Purust.CodeGen/index.js';
import { boxUnbox } from '../../output/Purust.CodeGen.TypeRepr/index.js';
import {
  isArrayBufferType,
  isNativeBytesType,
  isUint8ArrayType,
} from '../../output/Purust.DataLayout/index.js';
import { adaptFfi } from '../../output/Purust.IdiomaticFfi/index.js';
import { threadedPrelude, threadedRust } from '../../src/Purust/Threading.js';

const root = fileURLToPath(new URL('../../', import.meta.url));
const runtime = join(root, 'runtime/perceus_ptr/src/lib.rs');
const launcher = join(root, 'bin/purust');

const abTy = new ADT('ArrayBuffer', ['Data', 'ArrayBuffer', 'Types', 'ArrayBuffer'], []);
const uint8Tag = new ADT('Uint8', ['Data', 'ArrayBuffer', 'Types', 'Uint8'], []);
const int32Tag = new ADT('Int32', ['Data', 'ArrayBuffer', 'Types', 'Int32'], []);
const u8AdtTy = new ADT('ArrayView', ['Data', 'ArrayBuffer', 'Types', 'ArrayView'], [uint8Tag]);
const u8AppTy = new TypeApp(new ADT('ArrayView', ['Data', 'ArrayBuffer', 'Types', 'ArrayView'], []), [uint8Tag]);
const i32ViewTy = new TypeApp(new ADT('ArrayView', ['Data', 'ArrayBuffer', 'Types', 'ArrayView'], []), [int32Tag]);
const dataViewTy = new ADT('DataView', ['Data', 'ArrayBuffer', 'Types', 'DataView'], []);

const effTy = inner => new ADT('Effect', ['Effect', 'Effect'], [inner]);
const maybeTy = inner => new ADT('Maybe', ['Data', 'Maybe', 'Maybe'], [inner]);
const eitherTy = (l, r) => new ADT('Either', ['Data', 'Either', 'Either'], [l, r]);

const baseCfg = {
  modName: 'BytesDemo',
  modPrefix: 'BytesDemo_',
  threaded: false,
  valueEnums: emptySet,
  fieldRenames: emptyMap,
  knownRecordShapes: emptySet,
  foreignDataNames: [],
};

const mkForeigns = entries =>
  mapFromFoldable(ordString)(foldableArray)(entries.map(([k, ty]) => new Tuple(k, new Just(ty))));

test('canonical type predicates and Rust ABI rendering distinguish ArrayBuffer/Uint8Array from other foreign types', () => {
  assert.equal(isArrayBufferType(abTy), true);
  assert.equal(isUint8ArrayType(abTy), false);
  assert.equal(isNativeBytesType(abTy), true);

  assert.equal(isArrayBufferType(u8AdtTy), false);
  assert.equal(isUint8ArrayType(u8AdtTy), true);
  assert.equal(isNativeBytesType(u8AdtTy), true);

  assert.equal(isUint8ArrayType(u8AppTy), true);
  assert.equal(isNativeBytesType(u8AppTy), true);

  // Non-Uint8 ArrayView and DataView remain ordinary foreign handles.
  assert.equal(isNativeBytesType(i32ViewTy), false);
  assert.equal(isNativeBytesType(dataViewTy), false);

  const render = ty => codegenExprTypeWithValueEnums(emptySet)('BytesDemo')(true)(ty);
  assert.equal(render(abTy), 'std::rc::Rc<Vec<u8>>');
  assert.equal(render(u8AdtTy), 'std::rc::Rc<Vec<u8>>');
  assert.equal(render(u8AppTy), 'std::rc::Rc<Vec<u8>>');
  assert.equal(render(i32ViewTy), 'std::rc::Rc<Purs_Data_ArrayBuffer_Types::ArrayView>');
  assert.equal(render(dataViewTy), 'std::rc::Rc<Purs_Data_ArrayBuffer_Types::DataView>');

  // Boxing/unboxing uses zero-allocation FastClass / into_bytes helpers.
  const boxed = boxUnbox(emptyMap)(emptySet)(emptyMap)('BytesDemo')(Any.value)(abTy)('buf');
  assert.equal(boxed, 'purust_core::Value::box_shared(buf)');
  const unboxed = boxUnbox(emptyMap)(emptySet)(emptyMap)('BytesDemo')(u8AppTy)(Any.value)('val');
  assert.equal(unboxed, '(val).into_bytes()');
});

const idiomaticBytesRust = `
use std::borrow::Cow;

pub fn makeBytes(seed: i64, len: i64) -> Vec<u8> {
    (0..len.max(0) as usize)
        .map(|i| ((seed as usize + i) & 0xff) as u8)
        .collect()
}

pub fn xorBytes(mask: i64, data: &[u8]) -> Vec<u8> {
    let m = (mask & 0xff) as u8;
    data.iter().map(|b| b ^ m).collect()
}

pub fn xorOwned(mask: i64, mut data: Vec<u8>) -> Vec<u8> {
    let m = (mask & 0xff) as u8;
    for b in &mut data {
        *b ^= m;
    }
    data
}

pub fn sumVecRef(data: &Vec<u8>) -> i64 {
    data.iter().map(|&b| b as i64).sum()
}

pub fn sliceTail(data: &[u8]) -> &[u8] {
    if data.is_empty() { data } else { &data[1..] }
}

pub fn cowXorFirst(data: Cow<'_, [u8]>) -> i64 {
    data.first().copied().map_or(-1, |b| b as i64)
}

pub fn asRefLen(data: impl AsRef<[u8]>) -> i64 {
    data.as_ref().len() as i64
}

pub fn maybeNonEmpty(data: &[u8]) -> Option<Vec<u8>> {
    if data.is_empty() { None } else { Some(data.to_vec()) }
}

pub fn optSliceSum(data: Option<&[u8]>) -> i64 {
    match data {
        Some(s) => s.iter().map(|&b| b as i64).sum(),
        None => -1,
    }
}

pub fn optVecRefLen(data: Option<&Vec<u8>>) -> i64 {
    match data {
        Some(v) => v.len() as i64,
        None => -1,
    }
}

pub fn checkedXor(mask: i64, data: &[u8]) -> Result<Vec<u8>, String> {
    if mask < 0 || mask > 255 {
        return Err(format!("invalid mask: {}", mask));
    }
    Ok(xorBytes(mask, data))
}

pub fn effectXor(mask: i64, data: &[u8]) -> Vec<u8> {
    xorBytes(mask, data)
}

pub fn effectCheckedXor(mask: i64, data: &[u8]) -> Result<Vec<u8>, String> {
    checkedXor(mask, data)
}

pub fn effectMaybeBytes(data: &Vec<u8>) -> Option<Vec<u8>> {
    if data.is_empty() { None } else { Some(data.clone()) }
}

pub fn arrayIntXor(mask: i64, data: &[u8]) -> Vec<u8> {
    xorBytes(mask, data)
}
`;

const foreignEntries = [
  ['makeBytes', new Func([Int.value, Int.value], abTy)],
  ['xorBytes', new Func([Int.value, u8AppTy], abTy)],
  ['xorOwned', new Func([Int.value, abTy], u8AppTy)],
  ['sumVecRef', new Func([u8AdtTy], Int.value)],
  ['sliceTail', new Func([abTy], u8AppTy)],
  ['cowXorFirst', new Func([u8AppTy], Int.value)],
  ['asRefLen', new Func([abTy], Int.value)],
  ['maybeNonEmpty', new Func([u8AppTy], maybeTy(abTy))],
  ['optSliceSum', new Func([maybeTy(abTy)], Int.value)],
  ['optVecRefLen', new Func([maybeTy(u8AppTy)], Int.value)],
  ['checkedXor', new Func([Int.value, u8AppTy], eitherTy(Str.value, abTy))],
  ['effectXor', new Func([Int.value, abTy], effTy(u8AppTy))],
  ['effectCheckedXor', new Func([Int.value, u8AppTy], effTy(abTy))],
  ['effectMaybeBytes', new Func([abTy], effTy(maybeTy(u8AppTy)))],
  ['arrayIntXor', new Func([Int.value, new ArrTy(Int.value)], new ArrTy(Int.value))],
];

test('idiomatic FFI bridge emits zero-copy borrows, __pborrow, Result/Option/Effect adapters without use Purs_...', () => {
  const res = adaptFfi(baseCfg)(mkForeigns(foreignEntries))(idiomaticBytesRust);
  assert.equal(res.isIdiomatic, true);
  assert.doesNotMatch(idiomaticBytesRust, /Purs_/);

  // Pure `&[u8]` and `&Vec<u8>` borrow without cloning and emit `__pborrow` companions.
  assert.match(res.code, /pub fn BytesDemo_xorBytes__pborrow\(a0: i64, a1: &std::rc::Rc<Vec<u8>>\) -> std::rc::Rc<Vec<u8>>/);
  assert.match(res.code, /__purust_ffi::xorBytes\(a0, \(a1\)\.as_slice\(\)\)/);
  assert.match(res.code, /pub fn BytesDemo_sumVecRef__pborrow\(a0: &std::rc::Rc<Vec<u8>>\) -> i64/);
  assert.match(res.code, /__purust_ffi::sumVecRef\(&\*\*a0\)/);
  assert.match(res.code, /__purust_ffi::xorOwned\(a0, purust_core::bytes_to_vec\(a1\)\)/);
  assert.match(res.code, /purust_core::mk_bytes_shared\(\(__res\)\.to_vec\(\)\)/);
  assert.match(res.code, /purust_core::mk_bytes\(__v\)/);
  // Array Int path still produces Value arrays, not Rc<Vec<u8>>.
  assert.match(res.code, /pub fn BytesDemo_arrayIntXor\(a0: i64, a1: crate::UnknownType\) -> crate::UnknownType/);
});

const stubs = `
mod Purs_Data_Maybe {
    #[derive(Clone)]
    pub enum Maybe { Just(crate::UnknownType), Nothing }
    impl purust_core::PurustFreeze for Maybe {}
    purust_core::purust_impl_adt!(Maybe);
}
mod Purs_Data_Either {
    #[derive(Clone)]
    pub enum Either { Left(crate::UnknownType), Right(crate::UnknownType) }
    impl purust_core::PurustFreeze for Either {}
    purust_core::purust_impl_adt!(Either);
}
use Purs_Data_Maybe::*;
use Purs_Data_Either::*;
`;

function rustMainBody(threaded) {
  const sendSyncCheck = threaded
    ? `
    fn assert_send_sync<T: Send + Sync + 'static>() {}
    assert_send_sync::<std::sync::Arc<Vec<u8>>>();
    let moved = xored.clone();
    let handle = std::thread::spawn(move || BytesDemo_sumVecRef(moved));
    assert_eq!(handle.join().unwrap(), (10 ^ 0x55) + (11 ^ 0x55) + (12 ^ 0x55) + (13 ^ 0x55));
`
    : '';
  return `
fn main() {
    let raw = BytesDemo_makeBytes(10, 4); // [10, 11, 12, 13]
    assert_eq!(raw.as_slice(), &[10, 11, 12, 13]);

    // Pure &[u8] -> Vec<u8> via both owned and __pborrow entrypoints
    let xored = BytesDemo_xorBytes__pborrow(0x55, &raw);
    let expected: Vec<u8> = vec![10 ^ 0x55, 11 ^ 0x55, 12 ^ 0x55, 13 ^ 0x55];
    assert_eq!(xored.as_slice(), expected.as_slice());
    let back = BytesDemo_xorOwned(0x55, xored.clone());
    assert_eq!(back.as_slice(), &[10, 11, 12, 13]);

    // &Vec<u8>, &[u8] return, Cow<'_, [u8]>, impl AsRef<[u8]>
    assert_eq!(BytesDemo_sumVecRef__pborrow(&raw), 46);
    assert_eq!(BytesDemo_sliceTail__pborrow(&raw).as_slice(), &[11, 12, 13]);
    assert_eq!(BytesDemo_cowXorFirst__pborrow(&raw), 10);
    assert_eq!(BytesDemo_asRefLen__pborrow(&raw), 4);

    // Option<Vec<u8>> return + Option<&[u8]> / Option<&Vec<u8>> params
    let some_bytes = BytesDemo_maybeNonEmpty__pborrow(&raw);
    assert_eq!(BytesDemo_optSliceSum(some_bytes.clone()), 46);
    assert_eq!(BytesDemo_optVecRefLen(some_bytes), 4);
    let empty = BytesDemo_makeBytes(0, 0);
    let none_bytes = BytesDemo_maybeNonEmpty__pborrow(&empty);
    assert_eq!(BytesDemo_optSliceSum(none_bytes.clone()), -1);
    assert_eq!(BytesDemo_optVecRefLen(none_bytes), -1);

    // Pure Result<Vec<u8>, String> -> Either String ArrayBuffer
    match BytesDemo_checkedXor(0x55, raw.clone()).as_ref() {
        Either::Right(v) => assert_eq!(v.bytes_slice(), expected.as_slice()),
        Either::Left(_) => panic!("expected Right"),
    }
    match BytesDemo_checkedXor(300, raw.clone()).as_ref() {
        Either::Left(e) => assert_eq!(e.unwrap_string_ref(), "invalid mask: 300"),
        Either::Right(_) => panic!("expected Left"),
    }

    // Effect Vec<u8>, Effect Option<Vec<u8>>, Effect Result<Vec<u8>, String> (Ok + Err)
    let eff_ok = BytesDemo_effectXor(0x55, raw.clone()).call_effect_ref();
    assert_eq!(eff_ok.bytes_slice(), expected.as_slice());
    let eff_res_ok = BytesDemo_effectCheckedXor(0x55, raw.clone()).call_effect_ref();
    assert_eq!(eff_res_ok.into_bytes().as_slice(), expected.as_slice());
    let eff_opt = BytesDemo_effectMaybeBytes(raw.clone()).call_effect_ref();
    match eff_opt.unwrap_class::<Maybe>() {
        Maybe::Just(v) => assert_eq!(v.bytes_slice(), &[10, 11, 12, 13]),
        Maybe::Nothing => panic!("expected Just"),
    }
    {
        let err = std::panic::catch_unwind(std::panic::AssertUnwindSafe(|| {
            let _ = BytesDemo_effectCheckedXor(999, raw.clone()).call_effect_ref();
        })).expect_err("expected Err from effectCheckedXor(999) to raise");
        let msg = err
            .downcast_ref::<std::sync::Arc<purust_core::PurustExceptionError>>()
            .map(|e| e.message.as_str())
            .unwrap_or("");
        assert_eq!(msg, "invalid mask: 999");
    }

    // Array Int -> Array Int via &[u8] -> Vec<u8> remains intact
    let arr_in = mk_int_array(vec![1, 2, 3]);
    let arr_out = BytesDemo_arrayIntXor(0x0f, arr_in);
    assert_eq!(arr_out.array_len(), 3);
    assert_eq!(arr_out.array_get_int(0), 1 ^ 0x0f);
    assert_eq!(arr_out.array_get_int(2), 3 ^ 0x0f);
${sendSyncCheck}
    println!("BYTES_FFI_OK");
}
`;
}

for (const threaded of [false, true]) {
  test(`idiomatic bytes FFI compiles and executes cleanly in ${threaded ? 'threaded (Arc)' : 'single-threaded (Rc)'} mode`, () => {
    const cfg = { ...baseCfg, threaded };
    const adapted = adaptFfi(cfg)(mkForeigns(foreignEntries))(idiomaticBytesRust);
    assert.equal(adapted.isIdiomatic, true);
    const dir = mkdtempSync(join(tmpdir(), `purust-bytes-ffi-${threaded ? 'arc' : 'rc'}-`));
    try {
      const source = join(dir, 'test.rs');
      const binary = join(dir, 'test');
      const rawPrelude = codegenPrelude(emptySet);
      const core = threaded ? threadedPrelude(rawPrelude) : rawPrelude;
      const body = `extern crate self as purust_core;\n#[path = ${JSON.stringify(runtime)}]\nmod perceus_ptr;\n${stubs}\n${adapted.code}\n${rustMainBody(threaded)}`;
      writeFileSync(source, core + '\n' + (threaded ? threadedRust(body) : body));
      const flags = threaded ? ['--cfg', 'feature="threaded"'] : [];
      const comp = spawnSync('rustc', ['--edition=2021', ...flags, source, '-o', binary], { encoding: 'utf8', timeout: 30000 });
      assert.equal(comp.status, 0, `rustc failed:\n${comp.stderr}`);
      const run = spawnSync(binary, [], { encoding: 'utf8', timeout: 30000 });
      assert.equal(run.status, 0, `binary failed:\n${run.stderr}`);
      assert.equal(run.stdout.trim(), 'BYTES_FFI_OK');
    } finally {
      rmSync(dir, { recursive: true, force: true });
    }
  });
}

test('full end-to-end purust CLI build and execution with standard Data.ArrayBuffer.Types (no Types.rs) in Rc and --threaded modes', () => {
  const dir = mkdtempSync(join(tmpdir(), 'purust-bytes-e2e-'));
  try {
    mkdirSync(join(dir, 'src/Data/ArrayBuffer'), { recursive: true });
    mkdirSync(join(dir, 'src/Data'), { recursive: true });

    // Standard PureScript Data.ArrayBuffer.Types module WITHOUT any Types.rs file.
    writeFileSync(join(dir, 'src/Data/ArrayBuffer/Types.purs'), `module Data.ArrayBuffer.Types where

foreign import data ArrayBuffer :: Type
foreign import data DataView :: Type
foreign import data ArrayView :: ArrayViewType -> Type

data ArrayViewType

foreign import data Int8 :: ArrayViewType
foreign import data Int16 :: ArrayViewType
foreign import data Int32 :: ArrayViewType
foreign import data Uint8 :: ArrayViewType
foreign import data Uint16 :: ArrayViewType
foreign import data Uint32 :: ArrayViewType
foreign import data Uint8Clamped :: ArrayViewType
foreign import data Float32 :: ArrayViewType
foreign import data Float64 :: ArrayViewType

type Uint8Array = ArrayView Uint8
type Int32Array = ArrayView Int32
`);

    writeFileSync(join(dir, 'src/Data/Maybe.purs'), `module Data.Maybe where

data Maybe a = Nothing | Just a
`);

    writeFileSync(join(dir, 'src/Data/Either.purs'), `module Data.Either where

data Either a b = Left a | Right b
`);

    writeFileSync(join(dir, 'src/Effect.purs'), `module Effect where

foreign import data Effect :: Type -> Type
foreign import pureE :: forall a. a -> Effect a
foreign import bindE :: forall a b. Effect a -> (a -> Effect b) -> Effect b
`);

    writeFileSync(join(dir, 'src/Effect.rs'), `
pub fn Effect_pureE(a: crate::UnknownType) -> crate::UnknownType {
    crate::Value::Func1(purust_core::Func1::Shared(std::rc::Rc::new(move |_| a.clone())))
}

pub fn Effect_bindE(a: crate::UnknownType, f: crate::UnknownType) -> crate::UnknownType {
    crate::Value::Func1(purust_core::Func1::Shared(std::rc::Rc::new(move |_| {
        let v = a.unwrap_func1()(crate::Value::Unit);
        let next = f.unwrap_func1()(v);
        next.unwrap_func1()(crate::Value::Unit)
    })))
}
`);

    writeFileSync(join(dir, 'src/Main.purs'), `module Main where

import Data.ArrayBuffer.Types (ArrayBuffer, Uint8Array)
import Data.Either (Either(..))
import Data.Maybe (Maybe(..))
import Effect (Effect, bindE, pureE)

data Done = Done

foreign import makeU8 :: Int -> Int -> Uint8Array
foreign import xorBytes :: Int -> Uint8Array -> ArrayBuffer
foreign import xorOwned :: Int -> ArrayBuffer -> Uint8Array
foreign import sumBytes :: Uint8Array -> Int
foreign import tailBytes :: ArrayBuffer -> Uint8Array
foreign import maybeBytes :: Uint8Array -> Maybe ArrayBuffer
foreign import checkedXor :: Int -> Uint8Array -> Either String ArrayBuffer
foreign import effectXor :: Int -> ArrayBuffer -> Effect Uint8Array
foreign import effectChecked :: Int -> Uint8Array -> Effect ArrayBuffer
foreign import printLine :: String -> Effect Done
foreign import showInt :: Int -> String

main :: Effect Done
main =
  let
    src = makeU8 10 4
    ab = xorBytes 85 src
    u8 = xorOwned 85 ab
    tail = tailBytes ab
    s1 = sumBytes u8
    s2 = sumBytes tail
    s3 = case maybeBytes u8 of
      Just b -> sumBytes (tailBytes b)
      Nothing -> -1
    s4 = case checkedXor 85 u8 of
      Right b -> sumBytes (xorOwned 85 b)
      Left _ -> -1
    s5 = case checkedXor 999 u8 of
      Left _ -> 1
      Right _ -> 0
  in
    bindE (effectXor 85 ab) \\effU8 ->
      bindE (effectChecked 85 effU8) \\effAb ->
        let
          s6 = sumBytes (xorOwned 85 effAb)
        in
          bindE (printLine (showInt s1)) \\_ ->
            bindE (printLine (showInt s2)) \\_ ->
              bindE (printLine (showInt s3)) \\_ ->
                bindE (printLine (showInt s4)) \\_ ->
                  bindE (printLine (showInt s5)) \\_ ->
                    bindE (printLine (showInt s6)) \\_ ->
                      pureE Done
`);

    // Pure idiomatic Rust FFI with ZERO `use Purs_...`!
    writeFileSync(join(dir, 'src/Main.rs'), `
pub fn makeU8(seed: i64, len: i64) -> Vec<u8> {
    (0..len.max(0) as usize)
        .map(|i| ((seed as usize + i) & 0xff) as u8)
        .collect()
}

pub fn xorBytes(mask: i64, data: &[u8]) -> Vec<u8> {
    let m = (mask & 0xff) as u8;
    data.iter().map(|b| b ^ m).collect()
}

pub fn xorOwned(mask: i64, mut data: Vec<u8>) -> Vec<u8> {
    let m = (mask & 0xff) as u8;
    for b in &mut data {
        *b ^= m;
    }
    data
}

pub fn sumBytes(data: &Vec<u8>) -> i64 {
    data.iter().map(|&b| b as i64).sum()
}

pub fn tailBytes(data: &[u8]) -> &[u8] {
    if data.is_empty() { data } else { &data[1..] }
}

pub fn maybeBytes(data: &[u8]) -> Option<Vec<u8>> {
    if data.is_empty() { None } else { Some(data.to_vec()) }
}

pub fn checkedXor(mask: i64, data: &[u8]) -> Result<Vec<u8>, String> {
    if mask < 0 || mask > 255 {
        return Err(format!("bad mask: {}", mask));
    }
    Ok(xorBytes(mask, data))
}

pub fn effectXor(mask: i64, data: &[u8]) -> Vec<u8> {
    xorBytes(mask, data)
}

pub fn effectChecked(mask: i64, data: &[u8]) -> Result<Vec<u8>, String> {
    checkedXor(mask, data)
}

pub fn printLine(s: &str) {
    println!("{}", s);
}

pub fn showInt(n: i64) -> String {
    n.to_string()
}
`);

    const env = { ...process.env, PURUST_JS: '1' };
    const sources = [
      join(dir, 'src/Data/ArrayBuffer/Types.purs'),
      join(dir, 'src/Data/Maybe.purs'),
      join(dir, 'src/Data/Either.purs'),
      join(dir, 'src/Effect.purs'),
      join(dir, 'src/Main.purs'),
    ];
    const sourceFlags = sources.flatMap(s => ['--sources', s]);
    // [10,11,12,13] sum = 46; tail of xor(85, [10,11,12,13]) = [94,89,88] sum = 271;
    // tail of [10,11,12,13] = [11,12,13] sum = 36; s4 = 46; s5 = 1; s6 = 46.
    const expectedOut = ['46', '271', '36', '46', '1', '46'].join('\n');

    for (const threaded of [false, true]) {
      const tag = threaded ? 'threaded' : 'rc';
      const outDir = join(dir, `out-${tag}`);
      const binPath = join(dir, `app-${tag}`);
      const args = [
        '--dev',
        ...(threaded ? ['--threaded'] : []),
        ...sourceFlags,
        '--out', outDir,
        '--main', 'Main',
        '--bin', binPath,
      ];
      const build = spawnSync(launcher, args, { cwd: dir, env, encoding: 'utf8', timeout: 180_000 });
      assert.equal(build.status, 0, `purust build (${tag}) failed:\n${build.stdout}\n${build.stderr}`);
      const exec = spawnSync(binPath, [], { cwd: dir, encoding: 'utf8', timeout: 30_000 });
      assert.equal(exec.status, 0, `app (${tag}) failed:\n${exec.stdout}\n${exec.stderr}`);
      assert.equal(exec.stdout.trim(), expectedOut, `unexpected output in ${tag} mode`);
    }
  } finally {
    rmSync(dir, { recursive: true, force: true });
  }
});
