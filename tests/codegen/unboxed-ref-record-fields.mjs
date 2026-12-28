// Multi-type regression test for unboxed non-Copy closed-record fields:
// - FieldString: uniform String fields stored directly as PursString (16B)
// - FieldBoxedRecord: uniform non-Copy closed child records stored as Option<PerceusPtr<Record_Child>> (8B)
// - FieldPerceus: uniform Perceus-eligible ADT fields stored as Option<PurustPerceus> (16B, threaded mode)
// Verifies structural layouts in purust_core/src/lib.rs (including FFI and Record.Unsafe
// exclusion guards), chained reads (env.cold.tree / env.cold.label / env.cold.count),
// nested updates under both unique ownership and aliased sharing, string comparisons,
// ADT pattern matching, IEEE-754 edge values (-0.0, NaN, +/-Inf), newtypes, and
// CAF/freeze_immortal in Release (Rc), --dev, and --threaded (Arc + PerceusPtr) modes.
import assert from 'node:assert/strict';
import test from 'node:test';
import { mkdirSync, mkdtempSync, readFileSync, rmSync, writeFileSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { spawnSync } from 'node:child_process';
import { fileURLToPath } from 'node:url';

const root = fileURLToPath(new URL('../../', import.meta.url));
const launcher = join(root, 'bin/purust');

function writeFixture(dir) {
  mkdirSync(join(dir, 'src/Data'), { recursive: true });
  mkdirSync(join(dir, 'src/Record'), { recursive: true });

  writeFileSync(join(dir, 'src/Effect.purs'), `module Effect (Effect) where
foreign import data Effect :: Type -> Type
`);

  writeFileSync(join(dir, 'src/Data/Unit.purs'), `module Data.Unit (Unit, unit) where
foreign import data Unit :: Type
foreign import unit :: Unit
`);
  writeFileSync(join(dir, 'src/Data/Unit.rs'), `pub fn Data_Unit_unit() -> () { () }
`);

  writeFileSync(join(dir, 'src/Record/Unsafe.purs'), `module Record.Unsafe (unsafeGet) where
foreign import unsafeGet :: forall r a. String -> Record r -> a
`);
  writeFileSync(join(dir, 'src/Record/Unsafe.rs'), `pub fn Record_Unsafe_unsafeGet(k: purust_core::PursString, r: crate::UnknownType) -> crate::UnknownType {
    r.__purust_get_field(k.as_str()).unwrap()
}
`);

  writeFileSync(join(dir, 'src/Main.purs'), `module Main (main) where

import Effect (Effect)
import Data.Unit (Unit)
import Record.Unsafe (unsafeGet)

foreign import printLine :: String -> Effect Unit
foreign import intToStr :: Int -> String
foreign import numToStr :: Number -> String
foreign import boolToStr :: Boolean -> String
foreign import charToStr :: Char -> String
foreign import concatStr :: String -> String -> String
foreign import eqStr :: String -> String -> Boolean
foreign import addInt :: Int -> Int -> Int
foreign import negZero :: Number
foreign import nanVal :: Number
foreign import posInf :: Number
foreign import negInf :: Number
foreign import isNegZero :: Number -> Boolean
foreign import isNanNum :: Number -> Boolean
foreign import ffiTouchRec :: FfiRec -> String

data Tree
  = Empty
  | Branch String Int Tree Tree

newtype WrapTree = WrapTree Tree

type Cold =
  { label :: String
  , count :: Int
  , ratio :: Number
  , active :: Boolean
  , ch :: Char
  , tree :: Tree
  , wtree :: WrapTree
  }

type Env =
  { tag :: String
  , cold :: Cold
  , extra :: Tree
  }

type FfiRec =
  { ffiLabel :: String
  , ffiCount :: Int
  }

type DynRec =
  { dynLabel :: String
  , dynCount :: Int
  }

sumTree :: Tree -> Int
sumTree t = case t of
  Empty -> 0
  Branch _ n l r -> addInt n (addInt (sumTree l) (sumTree r))

treeRoot :: Tree -> String
treeRoot t = case t of
  Empty -> "empty"
  Branch s _ _ _ -> s

unwrapTree :: WrapTree -> Tree
unwrapTree (WrapTree t) = t

baseCold :: Cold
baseCold =
  { label: "init"
  , count: 10
  , ratio: 1.5
  , active: true
  , ch: 'K'
  , tree: Branch "root" 5 (Branch "left" 2 Empty Empty) (Branch "right" 3 Empty Empty)
  , wtree: WrapTree (Branch "wrap" 7 Empty Empty)
  }

baseEnv :: Env
baseEnv =
  { tag: "v1"
  , cold: baseCold
  , extra: Branch "ext" 4 Empty Empty
  }

bumpEnv :: Env -> String -> Int -> Env
bumpEnv env nextLbl delta =
  env
    { tag = concatStr env.tag nextLbl
    , cold = env.cold
        { label = concatStr env.cold.label nextLbl
        , count = addInt env.cold.count delta
        , tree = Branch nextLbl delta env.cold.tree Empty
        }
    }

describeEnv :: Env -> String
describeEnv env =
  concatStr env.tag
    (concatStr "|"
      (concatStr env.cold.label
        (concatStr "|"
          (concatStr (intToStr env.cold.count)
            (concatStr "|"
              (concatStr (numToStr env.cold.ratio)
                (concatStr "|"
                  (concatStr (boolToStr env.cold.active)
                    (concatStr "|"
                      (concatStr (charToStr env.cold.ch)
                        (concatStr "|"
                          (concatStr (treeRoot env.cold.tree)
                            (concatStr ":"
                              (concatStr (intToStr (sumTree env.cold.tree))
                                (concatStr "|"
                                  (concatStr (intToStr (sumTree (unwrapTree env.cold.wtree)))
                                    (concatStr "|" (intToStr (sumTree env.extra)))))))))))))))))))

checkAliasAndUnique :: Env -> String
checkAliasAndUnique e0 =
  let
    -- Shared parent: e0 stays alive while e1 mutates e0.cold
    e1 = bumpEnv e0 "-a" 11
    -- Unique chain: e2 consumes intermediate uniquely
    e2 = bumpEnv (bumpEnv e1 "-b" 100) "-c" 200
    sameLbl = eqStr e0.cold.label "init"
    diffLbl = eqStr e1.cold.label "init-a"
  in
    concatStr (describeEnv e0)
      (concatStr "\\n"
        (concatStr (describeEnv e1)
          (concatStr "\\n"
            (concatStr (describeEnv e2)
              (concatStr "\\n"
                (concatStr (boolToStr sameLbl) (concatStr "," (boolToStr diffLbl))))))))

checkEdgeNumbers :: Cold -> String
checkEdgeNumbers c0 =
  let
    cNz = c0 { ratio = negZero }
    cNan = c0 { ratio = nanVal }
    cInf = c0 { ratio = posInf }
    cNInf = c0 { ratio = negInf }
  in
    concatStr (boolToStr (isNegZero cNz.ratio))
      (concatStr ","
        (concatStr (boolToStr (isNanNum cNan.ratio))
          (concatStr ","
            (concatStr (numToStr cInf.ratio)
              (concatStr "," (numToStr cNInf.ratio))))))

checkExclusions :: String
checkExclusions =
  let
    fr :: FfiRec
    fr = { ffiLabel: "ffi-ok", ffiCount: 3 }
    dr :: DynRec
    dr = { dynLabel: "dyn-ok", dynCount: 9 }
    dynVal :: String
    dynVal = unsafeGet "dynLabel" dr
  in
    concatStr (ffiTouchRec fr) (concatStr "|" dynVal)

main :: Effect Unit
main =
  printLine
    (concatStr (checkAliasAndUnique baseEnv)
      (concatStr "\\n"
        (concatStr (checkEdgeNumbers baseCold)
          (concatStr "\\n" checkExclusions))))
`);

  writeFileSync(join(dir, 'src/Main.rs'), `pub fn printLine(s: &str) {
    println!("{}", s);
}
pub fn intToStr(n: i64) -> String { n.to_string() }
pub fn numToStr(n: f64) -> String {
    if n.is_nan() { "NaN".to_string() }
    else if n.is_infinite() { if n.is_sign_negative() { "-Infinity".to_string() } else { "Infinity".to_string() } }
    else { format!("{}", n) }
}
pub fn boolToStr(b: bool) -> String { if b { "true".to_string() } else { "false".to_string() } }
pub fn charToStr(c: char) -> String { c.to_string() }
pub fn concatStr(a: &str, b: &str) -> String {
    let mut s = String::with_capacity(a.len() + b.len());
    s.push_str(a);
    s.push_str(b);
    s
}
pub fn eqStr(a: &str, b: &str) -> bool { a == b }
pub fn addInt(a: i64, b: i64) -> i64 { a.wrapping_add(b) }
pub fn negZero() -> f64 { -0.0 }
pub fn nanVal() -> f64 { f64::NAN }
pub fn posInf() -> f64 { f64::INFINITY }
pub fn negInf() -> f64 { f64::NEG_INFINITY }
pub fn isNegZero(n: f64) -> bool { n == 0.0 && n.is_sign_negative() }
pub fn isNanNum(n: f64) -> bool { n.is_nan() }
pub fn ffiTouchRec(r: crate::UnknownType) -> String {
    let lbl = r.__purust_get_field("ffiLabel").unwrap().unwrap_string();
    let cnt = r.__purust_get_field("ffiCount").unwrap().unwrap_int();
    format!("{}:{}", lbl, cnt)
}
`);
}

test('unboxed FieldString, FieldBoxedRecord, and FieldPerceus record fields compile and run in Release, --dev, and --threaded', () => {
  const dir = mkdtempSync(join(tmpdir(), 'purust-unboxed-ref-fields-'));
  try {
    writeFixture(dir);
    const expected = [
      'v1|init|10|1.5|true|K|root:10|7|4',
      'v1-a|init-a|21|1.5|true|K|-a:21|7|4',
      'v1-a-b-c|init-a-b-c|321|1.5|true|K|-c:321|7|4',
      'true,true',
      'true,true,Infinity,-Infinity',
      'ffi-ok:3|dyn-ok',
    ].join('\n');

    const variants = [
      { name: 'release', extraFlags: [], threaded: false, dev: false },
      { name: 'dev', extraFlags: ['--dev'], threaded: false, dev: true },
      { name: 'threaded-release', extraFlags: ['--threaded'], threaded: true, dev: false },
    ];

    for (const v of variants) {
      const outDir = join(dir, `out-${v.name}`);
      const binPath = join(dir, `bin-${v.name}`);
      const build = spawnSync(
        launcher,
        [
          '--main', 'Main',
          '--no-daemon',
          '--no-cache',
          '--sources', 'src/**/*.purs',
          '--output', outDir,
          '-o', binPath,
          ...v.extraFlags,
        ],
        { cwd: dir, encoding: 'utf8', timeout: 240000 }
      );
      assert.equal(
        build.status,
        0,
        `[${v.name}] build failed:\nSTDOUT:\n${build.stdout}\nSTDERR:\n${build.stderr}`
      );

      const coreRs = readFileSync(join(outDir, 'purust_output/purust_core/src/lib.rs'), 'utf8');
      if (!v.dev) {
        assert.match(coreRs, /pub label: PursString,/, `[${v.name}] Cold.label must unbox to PursString`);
        assert.match(coreRs, /pub tag: PursString,/, `[${v.name}] Env.tag must unbox to PursString`);
        assert.match(
          coreRs,
          /pub cold: Option<perceus_ptr::PerceusPtr<Record_active_ch_count_label_ratio_tree_wtree>>,/,
          `[${v.name}] Env.cold must unbox to Option<PerceusPtr<Record_Cold>>`
        );
        // FFI-exposed and Record.Unsafe-exposed records must NOT be unboxed.
        assert.match(
          coreRs,
          /pub ffiLabel: Option<UnknownType>,/,
          `[${v.name}] FfiRec must stay boxed (excluded by foreign import)`
        );
        assert.match(
          coreRs,
          /pub dynLabel: Option<UnknownType>,/,
          `[${v.name}] DynRec must stay boxed (excluded by Record.Unsafe.unsafeGet)`
        );
        if (v.threaded) {
          assert.match(
            coreRs,
            /pub tree: Option<PurustPerceus>,/,
            `[${v.name}] Cold.tree must unbox to Option<PurustPerceus> in threaded mode`
          );
          assert.match(
            coreRs,
            /pub wtree: Option<PurustPerceus>,/,
            `[${v.name}] Cold.wtree (newtype over ADT) must unbox to Option<PurustPerceus> in threaded mode`
          );
          assert.match(
            coreRs,
            /pub extra: Option<PurustPerceus>,/,
            `[${v.name}] Env.extra must unbox to Option<PurustPerceus> in threaded mode`
          );
        } else {
          assert.match(
            coreRs,
            /pub tree: Option<UnknownType>,/,
            `[${v.name}] Cold.tree must stay Option<UnknownType> in single-threaded Rc mode`
          );
        }
      }

      const run = spawnSync(binPath, [], { cwd: dir, encoding: 'utf8', timeout: 30000 });
      assert.equal(run.status, 0, `[${v.name}] binary failed:\n${run.stderr}`);
      assert.equal(run.stdout.trimEnd(), expected, `[${v.name}] output mismatch`);
    }
  } finally {
    rmSync(dir, { recursive: true, force: true });
  }
});
