// Multi-type regression test for Perceus dead-base record disassembly on
// unboxed record returns (`UnboxedRecord` / `UnboxedClosedRecord`) and nested
// record updates, covering Int, Number (NaN, -0.0, +0.0, +/-Inf), String,
// Boolean, nested Record, ADT, and newtype, plus shared/aliased record fallback,
// in both single-threaded (Rc) and --threaded (Arc) modes.
import assert from 'node:assert/strict';
import test from 'node:test';
import { mkdirSync, mkdtempSync, readFileSync, rmSync, writeFileSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { spawnSync } from 'node:child_process';
import { fileURLToPath } from 'node:url';

const root = fileURLToPath(new URL('../../', import.meta.url));
const launcher = join(root, 'bin/purust');

test('Unboxed record returns disassemble dead record bases uniquely across types and preserve aliased inputs', () => {
  const dir = mkdtempSync(join(tmpdir(), 'purust-unboxed-rec-disasm-'));
  try {
    mkdirSync(join(dir, 'src/Data'), { recursive: true });
    mkdirSync(join(dir, 'src/Record'), { recursive: true });

    writeFileSync(join(dir, 'src/Effect.purs'), `module Effect (Effect) where
foreign import data Effect :: Type -> Type
`);

    writeFileSync(join(dir, 'src/Data/Unit.purs'), `module Data.Unit (Unit, unit) where
foreign import data Unit :: Type
foreign import unit :: Unit
`);
    writeFileSync(join(dir, 'src/Data/Unit.rs'), `pub fn Data_Unit_unit() -> () {
    ()
}
`);

    writeFileSync(join(dir, 'src/Record/Unsafe.purs'), `module Record.Unsafe (unsafeGet) where
foreign import unsafeGet :: forall r a. String -> Record r -> a
`);
    writeFileSync(join(dir, 'src/Record/Unsafe.rs'), `pub fn Record_Unsafe_unsafeGet(k: crate::UnknownType, r: crate::UnknownType) -> crate::UnknownType {
    r.__purust_get_field(k.unwrap_string_ref()).unwrap()
}
`);

    writeFileSync(join(dir, 'src/Main.purs'), `module Main (main, stepOuter, probeUnique, List, Payload, Tag) where

import Effect (Effect)
import Data.Unit (Unit)

foreign import printLine :: String -> Effect Unit
foreign import seqEff :: Effect Unit -> Effect Unit -> Effect Unit
foreign import showInt :: Int -> String
foreign import showBool :: Boolean -> String
foreign import showNumBits :: Number -> String
foreign import addInt :: Int -> Int -> Int
foreign import eqInt :: Int -> Int -> Boolean
foreign import concatStr :: String -> String -> String
foreign import opaqueInt :: Int -> Int
foreign import nanVal :: Number
foreign import negZeroVal :: Number
foreign import posZeroVal :: Number
foreign import posInfVal :: Number
foreign import negInfVal :: Number
foreign import strongCount :: forall a. a -> Int

data List a = Nil | Cons a (List a)

data Payload
  = PEmpty
  | PLeaf Int String
  | PNode Payload Payload

newtype Tag = Tag String

type Inner =
  { count :: Int
  , num :: Number
  , flag :: Boolean
  , label :: String
  , items :: List Int
  , payload :: Payload
  , tag :: Tag
  }

type Outer =
  { inner :: Inner
  , trail :: List String
  , aux :: List Int
  }

listLen :: forall a. List a -> Int
listLen xs = go 0 xs
  where
  go acc Nil = acc
  go acc (Cons _ rest) = go (addInt acc 1) rest

sumList :: List Int -> Int
sumList xs = go 0 xs
  where
  go acc Nil = acc
  go acc (Cons h t) = go (addInt acc h) t

payloadTag :: Payload -> String
payloadTag PEmpty = "E"
payloadTag (PLeaf n s) = concatStr (showInt n) (concatStr ":" s)
payloadTag (PNode l r) = concatStr "(" (concatStr (payloadTag l) (concatStr "," (concatStr (payloadTag r) ")")))

unTag :: Tag -> String
unTag (Tag s) = s

-- Multi-field record return triggers UnboxedRecord specialization (recordInto shape)
-- and updates both the outer record and nested inner record.
stepOuter :: Int -> Number -> Boolean -> String -> Tag -> Outer -> Outer
stepOuter k v fl s tg b =
  let
    nextInner = b.inner
      { count = addInt b.inner.count k
      , num = v
      , flag = fl
      , label = concatStr b.inner.label s
      , items = Cons k b.inner.items
      , payload = PNode (PLeaf k s) b.inner.payload
      , tag = tg
      }
  in
    { inner: nextInner
    , trail: Cons s b.trail
    , aux: Cons k b.aux
    }

-- Probe strong_count of detached fields inside an unboxed-return updater.
-- When the input Outer is uniquely owned, b.trail (moved once into strongCount)
-- and b.aux (moved once) must arrive with strong_count == 1 after dead-base disassembly.
probeUnique :: Int -> Outer -> { inner :: Inner, rcTrail :: Int, rcAux :: Int }
probeUnique k b =
  let
    nextInner = b.inner { count = addInt b.inner.count k, items = Cons k b.inner.items }
  in
    { inner: nextInner
    , rcTrail: strongCount b.trail
    , rcAux: strongCount b.aux
    }

-- Loop of unique updates: each iteration moves Outer into stepOuter.
runLoop :: Int -> Outer -> Outer
runLoop n acc =
  if eqInt n 0 then acc
  else runLoop (addInt n (-1)) (stepOuter n 1.5 true "x" (Tag "loop") acc)

mkOuter :: Int -> Number -> Boolean -> String -> String -> Outer
mkOuter seed num fl lbl tg =
  { inner:
      { count: seed
      , num
      , flag: fl
      , label: lbl
      , items: Cons seed (Cons (addInt seed 1) Nil)
      , payload: PLeaf seed lbl
      , tag: Tag tg
      }
  , trail: Cons (concatStr lbl "1") (Cons (concatStr lbl "2") Nil)
  , aux: Cons (addInt seed 10) Nil
  }

summarize :: Outer -> String
summarize o =
  concatStr "c="
    (concatStr (showInt o.inner.count)
      (concatStr "|n="
        (concatStr (showNumBits o.inner.num)
          (concatStr "|f="
            (concatStr (showBool o.inner.flag)
              (concatStr "|l="
                (concatStr o.inner.label
                  (concatStr "|it="
                    (concatStr (showInt (sumList o.inner.items))
                      (concatStr "|p="
                        (concatStr (payloadTag o.inner.payload)
                          (concatStr "|tg="
                            (concatStr (unTag o.inner.tag)
                              (concatStr "|tr="
                                (concatStr (showInt (listLen o.trail))
                                  (concatStr "|ax=" (showInt (sumList o.aux))))))))))))))))))

main :: Effect Unit
main =
  let
    s0 = opaqueInt 10
    s1 = opaqueInt 100

    -- 1. Fresh uniquely owned Outer -> probe strong_count of detached fields
    fresh = mkOuter s0 0.0 false "u" "u0"
    probedUniq = probeUnique (opaqueInt 3) fresh

    -- 2. Shared / aliased Outer: must NOT mutate sharedBase or sharedBase.inner!
    sharedBase = mkOuter s1 negZeroVal true "orig" "origTag"
    probedShared = probeUnique (opaqueInt 5) sharedBase
    derived1 = stepOuter (opaqueInt 1) nanVal false ":1" (Tag "d1") sharedBase
    derived2 = stepOuter (opaqueInt 2) posInfVal true ":2" (Tag "d2") sharedBase
    derived3 = stepOuter (opaqueInt 3) negInfVal false ":3" (Tag "d3") derived2
    derived4 = stepOuter (opaqueInt 4) posZeroVal true ":4" (Tag "d4") derived3

    -- 3. Multi-step unique loop
    loopInit = mkOuter s0 2.25 false "init" "t0"
    looped = runLoop (opaqueInt 20) loopInit
  in
    seqEff (printLine (concatStr "uniq_rc=" (concatStr (showInt probedUniq.rcTrail) (concatStr "," (showInt probedUniq.rcAux))))) (
    seqEff (printLine (concatStr "shared_rc=" (concatStr (showInt probedShared.rcTrail) (concatStr "," (showInt probedShared.rcAux))))) (
    seqEff (printLine (concatStr "shared_after=" (summarize sharedBase))) (
    seqEff (printLine (concatStr "derived1=" (summarize derived1))) (
    seqEff (printLine (concatStr "derived2=" (summarize derived2))) (
    seqEff (printLine (concatStr "derived3=" (summarize derived3))) (
    seqEff (printLine (concatStr "derived4=" (summarize derived4))) (
    printLine (concatStr "looped=" (summarize looped)))))))))
`);

    writeFileSync(join(dir, 'src/Main.rs'), `use std::rc::Rc;

pub fn Main_printLine(s: crate::PursString) -> crate::UnknownType {
    crate::Value::Func1(purust_core::Func1::Shared(Rc::new(move |_| {
        println!("{}", s.as_str());
        crate::Value::Unit
    })))
}
pub fn Main_seqEff(a: crate::UnknownType, b: crate::UnknownType) -> crate::UnknownType {
    crate::Value::Func1(purust_core::Func1::Shared(Rc::new(move |_| {
        let _ = a.unwrap_func1()(crate::Value::Unit);
        b.unwrap_func1()(crate::Value::Unit)
    })))
}
pub fn Main_showInt(x: i64) -> crate::PursString { crate::PursString::from(x.to_string()) }
pub fn Main_showBool(b: bool) -> crate::PursString { crate::PursString::from(if b { "true" } else { "false" }) }
pub fn Main_showNumBits(x: f64) -> crate::PursString {
    if x.is_nan() { crate::PursString::from("NaN") } else { crate::PursString::from(format!("{:016x}", x.to_bits())) }
}
pub fn Main_addInt(a: i64, b: i64) -> i64 { a.wrapping_add(b) }
pub fn Main_eqInt(a: i64, b: i64) -> bool { a == b }
pub fn Main_concatStr(a: crate::PursString, b: crate::PursString) -> crate::PursString {
    crate::PursString::from(format!("{}{}", a.as_str(), b.as_str()))
}
pub fn Main_opaqueInt(x: i64) -> i64 { std::hint::black_box(x) }
pub fn Main_nanVal() -> f64 { f64::NAN }
pub fn Main_negZeroVal() -> f64 { -0.0_f64 }
pub fn Main_posZeroVal() -> f64 { 0.0_f64 }
pub fn Main_posInfVal() -> f64 { f64::INFINITY }
pub fn Main_negInfVal() -> f64 { f64::NEG_INFINITY }
pub fn Main_strongCount(v: crate::UnknownType) -> i64 {
    let rc: Rc<crate::List> = v.into_class_shared::<crate::List>();
    Rc::strong_count(&rc) as i64
}
`);

    const runMode = (mode, extraArgs) => {
      const outDir = join(dir, `out-${mode}`);
      const binPath = join(dir, `bin-${mode}`);
      const res = spawnSync(launcher, [
        '--sources', join(dir, 'src/**/*.purs'),
        '--out', outDir,
        '--bin', binPath,
        '--main', 'Main',
        ...extraArgs,
      ], { cwd: dir, encoding: 'utf8', timeout: 180000, env: { ...process.env, PURUST_JS: '1', PURUST_NO_PRUNE: '1' } });
      assert.equal(res.status, 0, `${mode} build failed:\n${res.stdout}\n${res.stderr}`);

      const mainRs = readFileSync(join(outDir, 'Purs_Main/src/lib.rs'), 'utf8');
      const stepIdx = mainRs.indexOf('fn Main_stepOuter__unboxed(');
      assert.notEqual(stepIdx, -1, `${mode}: expected Main_stepOuter__unboxed in generated Rust`);
      const nextPubIdx = mainRs.indexOf('\npub fn Main_stepOuter(', stepIdx);
      assert.notEqual(nextPubIdx, -1, `${mode}: expected pub fn Main_stepOuter wrapper`);
      const stepBody = mainRs.slice(stepIdx, nextPubIdx);

      // Structural check: unboxed record return disassembles dead input record via try_unique_mut_in_value + drop(_base)
      // and preserves nested Inner struct layout for in-place make_mut_in_value.
      assert.match(stepBody, /try_unique_mut_in_value\(&mut _base/, `${mode}: stepOuter__unboxed must disassemble dead base via try_unique_mut_in_value`);
      assert.match(stepBody, /drop\(_base/, `${mode}: stepOuter__unboxed must drop _base early before building fields`);
      assert.match(stepBody, /make_mut_in_value\(&mut _base/, `${mode}: nested b.inner update must preserve closed-record layout via make_mut_in_value`);

      const runRes = spawnSync(binPath, [], { encoding: 'utf8', timeout: 30000 });
      assert.equal(runRes.status, 0, `${mode} exec failed:\n${runRes.stdout}\n${runRes.stderr}`);
      const lines = runRes.stdout.trim().split('\n');
      const byKey = Object.fromEntries(lines.map((l) => {
        const i = l.indexOf('=');
        return [l.slice(0, i), l.slice(i + 1)];
      }));

      // Uniquely owned Outer passes detached fields with exact strong_count == 1!
      assert.equal(byKey.uniq_rc, '1,1', `${mode}: unique Outer must deliver Rc==1 on detached fields, got ${byKey.uniq_rc}`);
      const [sT, sA] = byKey.shared_rc.split(',').map(Number);
      assert.ok(sT >= 2 && sA >= 2, `${mode}: shared Outer should have strong_count >= 2, got ${byKey.shared_rc}`);

      // Original sharedBase must be completely untouched (including -0.0 bit pattern 8000000000000000)
      assert.equal(
        byKey.shared_after,
        'c=100|n=8000000000000000|f=true|l=orig|it=201|p=100:orig|tg=origTag|tr=2|ax=110',
        `${mode}: sharedBase was mutated!`
      );
      assert.equal(
        byKey.derived1,
        'c=101|n=NaN|f=false|l=orig:1|it=202|p=(1::1,100:orig)|tg=d1|tr=3|ax=111',
        `${mode}: derived1 mismatch`
      );
      assert.equal(
        byKey.derived2,
        'c=102|n=7ff0000000000000|f=true|l=orig:2|it=203|p=(2::2,100:orig)|tg=d2|tr=3|ax=112',
        `${mode}: derived2 mismatch`
      );
      assert.equal(
        byKey.derived3,
        'c=105|n=fff0000000000000|f=false|l=orig:2:3|it=206|p=(3::3,(2::2,100:orig))|tg=d3|tr=4|ax=115',
        `${mode}: derived3 mismatch`
      );
      assert.equal(
        byKey.derived4,
        'c=109|n=0000000000000000|f=true|l=orig:2:3:4|it=210|p=(4::4,(3::3,(2::2,100:orig)))|tg=d4|tr=5|ax=119',
        `${mode}: derived4 mismatch`
      );
      // 10 + (1..20) = 220; items: 10+11+(1..20)=231; trail: 2+20=22; aux: 20+(1..20)=230
      assert.ok(byKey.looped.startsWith('c=220|n=3ff8000000000000|f=true|l=initxxxxxxxxxxxxxxxxxxxx|it=231|'), `${mode}: looped prefix mismatch: ${byKey.looped}`);
      assert.ok(byKey.looped.endsWith('|tg=loop|tr=22|ax=230'), `${mode}: looped suffix mismatch: ${byKey.looped}`);
    };

    runMode('rc', []);
    runMode('arc', ['--threaded']);
  } finally {
    rmSync(dir, { recursive: true, force: true });
  }
});
