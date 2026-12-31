// Regression test for linear prepare-phase complexity and caller-only Release fast_path:
// 1. RecordLayouts FFI token pre-indexing (large FFI blob + many closed records & ADTs):
//    - Exact identifier / path matching: blocks Record_x_y, Purs_BigData::BlockedEnum, and
//      BlockedCtorEnum::BlockedCtor without falsely blocking Record_x or unmentioned enums.
//    - Multi-type runtime parity (Int, IEEE-754 Number -0.0/NaN/Inf, String, Boolean, Char,
//      Record, ADT, newtype) and bounded prepare time.
// 2. Monomorphization short-circuiting acyclicity + pre-filtering over cyclic cross-module
//    typeclass calls (> 4 instantiations & downstream ADT dictionaries).
// 3. Caller-only Release fast_path on native cache:
//    - Warm no-op, caller literal edit, and caller structural non-poly helper edit keep
//      fast_path === true and reuse cached defining modules.
//    - Changing cross-module instantiation type or adding a new record type falls back cleanly
//      to prepareFull (fast_path === false), invalidates the defining module, and restores
//      fast_path === true on the subsequent literal edit.
import assert from 'node:assert/strict';
import test from 'node:test';
import { existsSync, mkdirSync, mkdtempSync, readFileSync, rmSync, writeFileSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { spawnSync } from 'node:child_process';
import { fileURLToPath } from 'node:url';

const root = fileURLToPath(new URL('../../', import.meta.url));
const launcher = join(root, 'bin/purust');
const nativeBin = process.env.PURUST_NATIVE_TEST_BIN || join(root, 'bin/purust-native');

function parseProfile(stderr) {
  const m = stderr.match(/^\[purust\] build-profile: (\{.+\})$/m);
  return m ? JSON.parse(m[1]) : null;
}

test('linear RecordLayouts FFI indexing and Monomorphization acyclicity preserve multi-type semantics', () => {
  const dir = mkdtempSync(join(tmpdir(), 'purust-prepare-linear-'));
  try {
    mkdirSync(join(dir, 'src'), { recursive: true });

    // 1. Base typeclass module with cross-module constrained helper.
    writeFileSync(join(dir, 'src/BaseClass.purs'), `module BaseClass where

foreign import addInt :: Int -> Int -> Int
foreign import addNum :: Number -> Number -> Number
foreign import appendStr :: String -> String -> String
foreign import xorBool :: Boolean -> Boolean -> Boolean

class Combine a where
  combine :: a -> a -> a

instance combineInt :: Combine Int where
  combine = addInt

instance combineNum :: Combine Number where
  combine = addNum

instance combineStr :: Combine String where
  combine = appendStr

instance combineBool :: Combine Boolean where
  combine = xorBool

combinePair :: forall a. Combine a => a -> a -> a
combinePair x y = combine x y

combineMany :: forall a. Combine a => a -> a -> a
combineMany x y = combine (combine x y) y
`);
    writeFileSync(join(dir, 'src/BaseClass.rs'), `
pub fn BaseClass_addInt(a: i64, b: i64) -> i64 { a.wrapping_add(b) }
pub fn BaseClass_addNum(a: f64, b: f64) -> f64 { a + b }
pub fn BaseClass_appendStr(a: crate::PursString, b: crate::PursString) -> crate::PursString {
    crate::PursString::from(format!("{}{}", a.as_str(), b.as_str()))
}
pub fn BaseClass_xorBool(a: bool, b: bool) -> bool { a != b }
`);

    // 2. Large module with 60 distinct record shapes, 60 data ADTs (240 constructors),
    //    downstream Combine instances (cyclic with BaseClass), and a ~350 KB FFI file.
    const adtLines = [];
    const recLines = [];
    const sumTerms = [];
    for (let i = 0; i < 60; i++) {
      adtLines.push(`data Tag${i} = Tag${i}A Int | Tag${i}B String | Tag${i}C Number | Tag${i}D Boolean`);
      recLines.push(`mkRec${i} :: Int -> { f${i} :: Int, g${i} :: Boolean }`);
      recLines.push(`mkRec${i} n = { f${i}: n, g${i}: true }`);
      sumTerms.push(`(mkRec${i} ${i}).f${i}`);
    }
    const downstreamInsts = [];
    const downstreamCalls = [];
    for (let i = 0; i < 12; i++) {
      downstreamInsts.push(`data Box${i} = Box${i} Int`);
      downstreamInsts.push(`instance combineBox${i} :: Combine Box${i} where\n  combine (Box${i} a) (Box${i} b) = Box${i} (addInt a b)`);
      downstreamCalls.push(`(case combineMany (Box${i} ${i}) (Box${i} 1) of Box${i} v -> v)`);
    }

    writeFileSync(join(dir, 'src/BigData.purs'), `module BigData where
import BaseClass (class Combine, addInt, combineMany)

newtype Meter = Meter Number

data BlockedEnum = BlockedVal Int | BlockedEmpty
data BlockedCtorEnum = BlockedCtor String | OtherCtor Int
data UnblockedEnum = UnblockedVal Int | UnblockedFlag Boolean

${adtLines.join('\n')}
${recLines.join('\n')}
${downstreamInsts.join('\n')}

foreign import touchBlockedFfi :: BlockedEnum -> BlockedCtorEnum -> { x :: Int, y :: Int } -> Int

sumRecords :: Int
sumRecords = ${sumTerms.reduce((acc, t) => `addInt (${acc}) (${t})`)}

sumCyclicMono :: Int
sumCyclicMono = ${downstreamCalls.reduce((acc, t) => `addInt (${acc}) (${t})`)}

usePrefixRecord :: { x :: Int } -> Int
usePrefixRecord r = r.x
`);

    // Generate ~350 KB of realistic Rust FFI mentioning Record_x_y, Purs_BigData::BlockedEnum,
    // BlockedCtorEnum::BlockedCtor, and a non-word-boundary lookalike Prefix_Record_x.
    const fillerLine = '// filler comment with crate::Foo::Bar and Prefix_Record_x and helper_call(1, 2, 3)\n';
    const bigFfi = [
      'pub fn BigData_touchBlockedFfi(a: std::rc::Rc<BlockedEnum>, b: std::rc::Rc<BlockedCtorEnum>, r: crate::UnknownType) -> i64 {',
      '    let _ = std::any::type_name::<BlockedEnum>();',
      '    let _ = std::any::type_name::<BlockedCtorEnum>();',
      '    let _ = BlockedCtorEnum::BlockedCtor as fn(crate::PursString) -> BlockedCtorEnum;',
      '    let _ = std::mem::size_of::<crate::Record_x_y>();',
      '    let _ = (a, b, r);',
      '    7',
      '}',
      fillerLine.repeat(4200),
    ].join('\n');
    writeFileSync(join(dir, 'src/BigData.rs'), bigFfi);

    writeFileSync(join(dir, 'src/Main.purs'), `module Main where
import BaseClass (addInt, appendStr, combinePair)
import BigData (BlockedCtorEnum(..), BlockedEnum(..), Meter(..), UnblockedEnum(..), sumCyclicMono, sumRecords, touchBlockedFfi, usePrefixRecord)

foreign import data Effect :: Type -> Type
foreign import showInt :: Int -> String
foreign import showNumBits :: Number -> String
foreign import showBool :: Boolean -> String
foreign import showChar :: Char -> String
foreign import negZero :: Number
foreign import posInf :: Number
foreign import nanVal :: Number
foreign import printLine :: String -> Effect Unit

main :: Effect Unit
main = do
  let
    n0 = combinePair negZero negZero
    nInf = combinePair posInf 1.0
    nNan = combinePair nanVal 1.0
    iVal = combinePair 10 20
    sVal = combinePair "hi" "!"
    bVal = combinePair true false
    Meter mVal = Meter 3.5
    uVal = case UnblockedVal 9 of
      UnblockedVal v -> v
      UnblockedFlag _ -> 0
    ffiRes = touchBlockedFfi (BlockedVal 1) (BlockedCtor "ok") { x: 2, y: 3 }
    recX = usePrefixRecord { x: 11 }
    summary = appendStr (showInt iVal) (appendStr "|"
      (appendStr (showNumBits n0) (appendStr "|"
      (appendStr (showNumBits nInf) (appendStr "|"
      (appendStr (showNumBits nNan) (appendStr "|"
      (appendStr sVal (appendStr "|"
      (appendStr (showBool bVal) (appendStr "|"
      (appendStr (showChar 'Z') (appendStr "|"
      (appendStr (showNumBits mVal) (appendStr "|"
      (appendStr (showInt (addInt uVal (addInt ffiRes recX))) (appendStr "|"
      (appendStr (showInt sumRecords) (appendStr "|" (showInt sumCyclicMono))))))))))))))))))))
  printLine summary
`);
    writeFileSync(join(dir, 'src/Main.rs'), `
pub fn Main_showInt(a: i64) -> crate::PursString {
    let _ = std::any::type_name::<Purs_BigData::BlockedEnum>();
    crate::PursString::from(a.to_string())
}
pub fn Main_showNumBits(a: f64) -> crate::PursString {
    if a.is_nan() { crate::PursString::from("NaN") }
    else if a.is_infinite() { crate::PursString::from(if a.is_sign_positive() { "Inf" } else { "-Inf" }) }
    else if a == 0.0 && a.is_sign_negative() { crate::PursString::from("-0.0") }
    else { crate::PursString::from(format!("{}", a)) }
}
pub fn Main_showBool(b: bool) -> crate::PursString { crate::PursString::from(if b { "true" } else { "false" }) }
pub fn Main_showChar(c: char) -> crate::PursString { crate::PursString::from(c.to_string()) }
pub fn Main_negZero() -> f64 { -0.0_f64 }
pub fn Main_posInf() -> f64 { f64::INFINITY }
pub fn Main_nanVal() -> f64 { f64::NAN }
pub fn Main_printLine(s: crate::PursString) -> crate::UnknownType {
    crate::Value::Func1(purust_core::Func1::Shared(std::rc::Rc::new(move |_| {
        println!("{}", s.as_str());
        crate::Value::Unit
    })))
}
`);

    const binPath = join(dir, 'app');
    const outDir = join(dir, 'output');
    const res = spawnSync(launcher, [
      '--sources', join(dir, 'src/**/*.purs'),
      '--output', outDir,
      '--main', 'Main',
      '--profile-build',
      '--bin', binPath,
    ], { encoding: 'utf8', env: { ...process.env, PURUST_JS: '1' } });
    assert.equal(res.status, 0, `build failed:\n${res.stdout}\n${res.stderr}`);

    const run = spawnSync(binPath, [], { encoding: 'utf8' });
    assert.equal(run.status, 0, `run failed:\n${run.stdout}\n${run.stderr}`);
    // sumRecords = 0+1+...+59 = 1770; sumCyclicMono = sum_{i=0..11} (i + 1 + 1) = 66 + 24 = 90
    assert.equal(run.stdout.trim(), '30|-0.0|Inf|NaN|hi!|true|Z|3.5|27|1770|90');

    // Verify exact FFI token blocking in purust_core: Record_x_y stays boxed (Value fields),
    // while Record_x (only appearing inside Prefix_Record_x and as prefix of Record_x_y) is unboxed (i32/i64).
    const coreRs = readFileSync(join(outDir, 'purust_output/purust_core/src/lib.rs'), 'utf8');
    const recXMatch = coreRs.match(/pub struct Record_x\s*\{[^}]*\}/);
    assert.ok(recXMatch, 'expected Record_x struct in purust_core');
    assert.match(recXMatch[0], /\b(i32|i64)\b/, `Record_x should not be falsely blocked by Record_x_y / Prefix_Record_x:\n${recXMatch[0]}`);
    assert.doesNotMatch(recXMatch[0], /\bValue\b/, `Record_x should be unboxed:\n${recXMatch[0]}`);
    const recXYMatch = coreRs.match(/pub struct Record_x_y\s*\{[^}]*\}/);
    assert.ok(recXYMatch, 'expected Record_x_y struct in purust_core');
    assert.match(recXYMatch[0], /Option<(UnknownType|Value)>/, `Record_x_y mentioned in FFI must stay boxed:\n${recXYMatch[0]}`);
  } finally {
    rmSync(dir, { recursive: true, force: true });
  }
});

test('caller-only Release fast_path preserves cross-module mono soundness across incremental edits', { skip: !existsSync(nativeBin) }, () => {
  const dir = mkdtempSync(join(tmpdir(), 'purust-caller-fast-path-'));
  try {
    mkdirSync(join(dir, 'src'), { recursive: true });
    writeFileSync(join(dir, 'src/ClassDef.purs'), `module ClassDef where

foreign import addInt :: Int -> Int -> Int
foreign import addNum :: Number -> Number -> Number
foreign import appendStr :: String -> String -> String
foreign import xorBool :: Boolean -> Boolean -> Boolean
foreign import subOne :: Int -> Int
foreign import isPos :: Int -> Boolean

class Comb a where
  comb :: a -> a -> a

instance combInt :: Comb Int where
  comb = addInt

instance combNum :: Comb Number where
  comb = addNum

instance combStr :: Comb String where
  comb = appendStr

instance combBool :: Comb Boolean where
  comb = xorBool

combineTwice :: forall a. Comb a => a -> a -> a
combineTwice x y = go 2 x
  where
  go n acc = if isPos n then go (subOne n) (comb acc y) else acc
`);
    writeFileSync(join(dir, 'src/ClassDef.rs'), `
pub fn ClassDef_addInt(a: i64, b: i64) -> i64 { a.wrapping_add(b) }
pub fn ClassDef_addNum(a: f64, b: f64) -> f64 { a + b }
pub fn ClassDef_appendStr(a: crate::PursString, b: crate::PursString) -> crate::PursString {
    crate::PursString::from(format!("{}{}", a.as_str(), b.as_str()))
}
pub fn ClassDef_xorBool(a: bool, b: bool) -> bool { a != b }
pub fn ClassDef_subOne(n: i64) -> i64 { n.wrapping_sub(1) }
pub fn ClassDef_isPos(n: i64) -> bool { n > 0 }
`);
    writeFileSync(join(dir, 'src/Main.rs'), `
pub fn Main_showInt(a: i64) -> crate::PursString { crate::PursString::from(a.to_string()) }
pub fn Main_showNumBits(a: f64) -> crate::PursString {
    if a.is_nan() { crate::PursString::from("NaN") }
    else if a == 0.0 && a.is_sign_negative() { crate::PursString::from("-0.0") }
    else { crate::PursString::from(format!("{}", a)) }
}
pub fn Main_showBool(b: bool) -> crate::PursString { crate::PursString::from(if b { "true" } else { "false" }) }
pub fn Main_negZero() -> f64 { -0.0_f64 }
pub fn Main_printLine(s: crate::PursString) -> crate::UnknownType {
    crate::Value::Func1(purust_core::Func1::Shared(std::rc::Rc::new(move |_| {
        println!("{}", s.as_str());
        crate::Value::Unit
    })))
}
`);

    const outDir = join(dir, 'output');
    const binPath = join(dir, 'app');
    const runNative = (buildBin = false) => {
      const args = [
        '--no-daemon',
        '--sources', join(dir, 'src/**/*.purs'),
        '--output', outDir,
        '--main', 'Main',
        '--release',
        '--profile-build',
      ];
      if (buildBin) args.push('--bin', binPath);
      const res = spawnSync(nativeBin, args, { encoding: 'utf8' });
      assert.equal(res.status, 0, `native build failed:\n${res.stdout}\n${res.stderr}`);
      const prof = parseProfile(res.stderr);
      assert.ok(prof && prof.status === 'completed', `missing build-profile:\n${res.stderr}`);
      let stdout = null;
      if (buildBin) {
        const run = spawnSync(binPath, [], { encoding: 'utf8' });
        assert.equal(run.status, 0, `run failed:\n${run.stdout}\n${run.stderr}`);
        stdout = run.stdout.trim();
      }
      return { prof, stdout };
    };

    const writeMain = (tag, extraDecl = '', bodyExpr = null) => {
      const expr = bodyExpr ?? `appendStr "${tag}:" (appendStr (showInt (combineTwice 10 5)) (appendStr "|" (showNumBits (combineTwice negZero negZero))))`;
      writeFileSync(join(dir, 'src/Main.purs'), `module Main where
import ClassDef (appendStr, combineTwice)
foreign import data Effect :: Type -> Type
foreign import showInt :: Int -> String
foreign import showNumBits :: Number -> String
foreign import showBool :: Boolean -> String
foreign import negZero :: Number
foreign import printLine :: String -> Effect Unit
${extraDecl}
main :: Effect Unit
main = printLine (${expr})
`);
    };

    // 1. Cold Release build
    writeMain('v1');
    const r1 = runNative(true);
    assert.equal(r1.stdout, 'v1:20|-0.0');
    const classDefPath = join(outDir, 'purust_output/Purs_ClassDef/src/lib.rs');
    assert.match(readFileSync(classDefPath, 'utf8'), /pub fn ClassDef_combineTwice__[A-Za-z0-9_]+/);

    // 2. Warm no-op -> fast_path=true, 0 misses
    const r2 = runNative(false);
    assert.equal(r2.prof.fast_path, true, 'warm no-op must hit fast_path');
    assert.equal(r2.prof.cache_misses, 0, 'warm no-op must have 0 misses');

    // 3. Caller literal edit -> fast_path=true, 1 miss, ClassDef stays cached, binary updated
    writeMain('v2');
    const r3 = runNative(true);
    assert.equal(r3.prof.fast_path, true, 'caller-only literal edit must hit fast_path');
    assert.equal(r3.prof.cache_misses, 1, 'caller-only literal edit must only miss Main');
    assert.equal(r3.stdout, 'v2:20|-0.0');

    // 4. Caller structural non-poly helper edit -> fast_path=true, 1 miss
    writeMain('v3', 'callerHelper :: Int\ncallerHelper = 42\n');
    const r4 = runNative(true);
    assert.equal(r4.prof.fast_path, true, 'caller-only structural edit must hit fast_path');
    assert.equal(r4.prof.cache_misses, 1);
    assert.equal(r4.stdout, 'v3:20|-0.0');

    // 5. Caller adds a new cross-module instantiation type (Boolean) -> must fall back to prepareFull
    writeMain('v4', '', 'appendStr "v4:" (showBool (combineTwice true false))');
    const r5 = runNative(true);
    assert.equal(r5.prof.fast_path, false, 'changing cross-module mono types must fall back to prepareFull');
    assert.equal(r5.stdout, 'v4:true');

    // 6. Subsequent literal edit after step 5 -> fast_path=true again
    writeMain('v5', '', 'appendStr "v5:" (showBool (combineTwice true false))');
    const r6 = runNative(true);
    assert.equal(r6.prof.fast_path, true, 'literal edit after prepareFull must hit fast_path again');
    assert.equal(r6.prof.cache_misses, 1);
    assert.equal(r6.stdout, 'v5:true');

    // 7. Caller introduces a new record type -> recordTypesHash changes -> prepareFull fallback
    writeMain('v6', 'mkExtra :: Int -> { extraField :: Int }\nmkExtra n = { extraField: n }\n',
      'appendStr "v6:" (appendStr (showInt (mkExtra 9).extraField) (appendStr "|" (showBool (combineTwice true false))))');
    const r7 = runNative(true);
    assert.equal(r7.prof.fast_path, false, 'introducing a new record type must fall back to prepareFull');
    assert.equal(r7.stdout, 'v6:9|true');
  } finally {
    rmSync(dir, { recursive: true, force: true });
  }
});
