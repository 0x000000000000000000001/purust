// Multi-type regression test for borrowing local unboxed STArrays across
// read-only `STArray.unsafeFreeze` / `STArray.freeze` snapshots (as in
// `Data.Array.nubBy`), covering Int, Number (NaN, -0.0, +0.0, +/-Inf),
// String, Boolean, Record, ADT, and newtype, plus aliasing/escape fallbacks,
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

test('STArray.unsafeFreeze / freeze read-only loops borrow without cloning across types and preserve aliasing fallbacks', () => {
  const dir = mkdtempSync(join(tmpdir(), 'purust-starr-freeze-borrow-'));
  try {
    mkdirSync(join(dir, 'src/Control/Monad/ST'), { recursive: true });
    mkdirSync(join(dir, 'src/Data/Array'), { recursive: true });
    mkdirSync(join(dir, 'src/Partial'), { recursive: true });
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

    writeFileSync(join(dir, 'src/Data/Maybe.purs'), `module Data.Maybe (Maybe(..)) where
data Maybe a = Nothing | Just a
`);

    writeFileSync(join(dir, 'src/Partial/Unsafe.purs'), `module Partial.Unsafe (unsafePartial) where
foreign import _unsafePartial :: forall a. (Partial => a) -> a
unsafePartial :: forall a. (Partial => a) -> a
unsafePartial = _unsafePartial
`);
    writeFileSync(join(dir, 'src/Partial/Unsafe.rs'), `pub fn Partial_Unsafe__unsafePartial(f: purust_core::Func1<crate::UnknownType, crate::UnknownType>) -> crate::UnknownType {
    f(crate::Value::Unit)
}
`);

    writeFileSync(join(dir, 'src/Control/Monad/ST/Internal.purs'), `module Control.Monad.ST.Internal
  ( ST
  , Region
  , run
  , bind_
  , pure_
  , for
  ) where

import Data.Unit (Unit)

foreign import data Region :: Type
foreign import data ST :: Region -> Type -> Type

foreign import run :: forall a. (forall r. ST r a) -> a
foreign import bind_ :: forall r a b. ST r a -> (a -> ST r b) -> ST r b
foreign import pure_ :: forall r a. a -> ST r a
foreign import for :: forall r a. Int -> Int -> (Int -> ST r a) -> ST r Unit
`);
    writeFileSync(join(dir, 'src/Control/Monad/ST/Internal.rs'), `use std::rc::Rc;

// Suppress auto-emitted ref/modify fallback shims in minimal test stub:
// Control_Monad_ST_Internal_unwrap_cell Control_Monad_ST_Internal_modifyImpl_sv Control_Monad_ST_Internal_read_now
fn st_action(f: impl Fn() -> crate::UnknownType + 'static) -> crate::UnknownType {
    crate::Value::Func1(purust_core::Func1::Shared(Rc::new(move |_| f())))
}
pub fn Control_Monad_ST_Internal_run(f: crate::UnknownType) -> crate::UnknownType {
    f.unwrap_func1()(crate::Value::Unit)
}
pub fn Control_Monad_ST_Internal_bind_(ma: crate::UnknownType, f: crate::UnknownType) -> crate::UnknownType {
    st_action(move || {
        let a = ma.unwrap_func1()(crate::Value::Unit);
        f.unwrap_func1()(a).unwrap_func1()(crate::Value::Unit)
    })
}
pub fn Control_Monad_ST_Internal_pure_(a: crate::UnknownType) -> crate::UnknownType {
    st_action(move || a.clone())
}
pub fn Control_Monad_ST_Internal_for(lo: i64, hi: i64, f: crate::UnknownType) -> crate::UnknownType {
    st_action(move || {
        let mut i = lo;
        while i < hi {
            let _ = f.unwrap_func1()(crate::mk_int(i)).unwrap_func1()(crate::Value::Unit);
            i += 1;
        }
        crate::Value::Unit
    })
}
`);

    writeFileSync(join(dir, 'src/Data/Array.purs'), `module Data.Array
  ( length
  , index
  , last
  , unsafeIndex
  , indexImpl
  , unsafeIndexImpl
  ) where

import Data.Maybe (Maybe(..))

foreign import length :: forall a. Array a -> Int
foreign import indexImpl :: forall a. (forall r. r -> Maybe r) -> (forall r. Maybe r) -> Array a -> Int -> Maybe a
foreign import unsafeIndexImpl :: forall a. Array a -> Int -> a

index :: forall a. Array a -> Int -> Maybe a
index = indexImpl Just Nothing

last :: forall a. Array a -> Maybe a
last xs = index xs (subInt (length xs) 1)

unsafeIndex :: forall a. Partial => Array a -> Int -> a
unsafeIndex = unsafeIndexImpl

foreign import subInt :: Int -> Int -> Int
`);
    writeFileSync(join(dir, 'src/Data/Array.rs'), `pub fn Data_Array_length(arr: crate::UnknownType) -> i64 {
    arr.array_len() as i64
}
pub fn Data_Array_indexImpl(just: crate::UnknownType, nothing: crate::UnknownType, arr: crate::UnknownType, idx: i64) -> crate::UnknownType {
    if idx < 0 || (idx as usize) >= arr.array_len() {
        return nothing;
    }
    just.unwrap_func1()(arr.array_get(idx as usize))
}
pub fn Data_Array_unsafeIndexImpl(arr: crate::UnknownType, idx: i64) -> crate::UnknownType {
    arr.array_get(idx as usize)
}
pub fn Data_Array_subInt(a: i64, b: i64) -> i64 {
    (a as i32).wrapping_sub(b as i32) as i64
}
`);

    writeFileSync(join(dir, 'src/Data/Array/ST.purs'), `module Data.Array.ST
  ( STArray
  , new
  , push
  , freeze
  , unsafeFreeze
  ) where

import Control.Monad.ST.Internal (ST)

foreign import data STArray :: Control.Monad.ST.Internal.Region -> Type -> Type

foreign import new :: forall h a. ST h (STArray h a)
foreign import push :: forall h a. a -> STArray h a -> ST h Int
foreign import freeze :: forall h a. STArray h a -> ST h (Array a)
foreign import unsafeFreeze :: forall h a. STArray h a -> ST h (Array a)
`);
    writeFileSync(join(dir, 'src/Data/Array/ST.rs'), `use std::rc::Rc;

// Suppress auto-emitted _now shims for unused ST ops in minimal test stub:
// Data_Array_ST_peek_now Data_Array_ST_poke_ref_now Data_Array_ST_sort_by_inline
struct LocalStBuf(perceus_ptr::CellLock<Vec<crate::UnknownType>>);

fn st_action(f: impl Fn() -> crate::UnknownType + 'static) -> crate::UnknownType {
    crate::Value::Func1(purust_core::Func1::Shared(Rc::new(move |_| f())))
}

pub fn Data_Array_ST_new_now() -> crate::UnknownType {
    crate::Value::Class(Rc::new(LocalStBuf(perceus_ptr::CellLock::new(Vec::new()))))
}
pub fn Data_Array_ST_new() -> crate::UnknownType {
    st_action(Data_Array_ST_new_now)
}
pub fn Data_Array_ST_push_now(v: crate::UnknownType, arr: crate::UnknownType) -> crate::UnknownType {
    let b = arr.unwrap_class_shared::<LocalStBuf>();
    let mut vec = b.0.lock();
    vec.push(v);
    crate::mk_int(vec.len() as i64)
}
pub fn Data_Array_ST_push_ref_now(v: crate::UnknownType, arr: &crate::UnknownType) -> crate::UnknownType {
    Data_Array_ST_push_now(v, arr.clone())
}
pub fn Data_Array_ST_push(v: crate::UnknownType, arr: crate::UnknownType) -> crate::UnknownType {
    st_action(move || Data_Array_ST_push_now(v.clone(), arr.clone()))
}
pub fn Data_Array_ST_freeze_now(arr: crate::UnknownType) -> crate::UnknownType {
    let b = arr.unwrap_class_shared::<LocalStBuf>();
    let vec = b.0.lock().clone();
    crate::mk_array(vec)
}
pub fn Data_Array_ST_freeze(arr: crate::UnknownType) -> crate::UnknownType {
    st_action(move || Data_Array_ST_freeze_now(arr.clone()))
}
pub fn Data_Array_ST_unsafeFreeze_now(arr: crate::UnknownType) -> crate::UnknownType {
    Data_Array_ST_freeze_now(arr)
}
pub fn Data_Array_ST_unsafeFreeze(arr: crate::UnknownType) -> crate::UnknownType {
    Data_Array_ST_freeze(arr)
}
`);

    writeFileSync(join(dir, 'src/Main.purs'), `module Main where

import Control.Monad.ST.Internal as ST
import Data.Array as Array
import Data.Array.ST as STArray
import Data.Maybe (Maybe(..))
import Data.Unit (Unit, unit)
import Effect (Effect)
import Partial.Unsafe (unsafePartial)
import Record.Unsafe as RU

foreign import addInt :: Int -> Int -> Int
foreign import subInt :: Int -> Int -> Int
foreign import divInt :: Int -> Int -> Int
foreign import modInt :: Int -> Int -> Int
foreign import eqInt :: Int -> Int -> Boolean
foreign import eqStr :: String -> String -> Boolean
foreign import eqBool :: Boolean -> Boolean -> Boolean
foreign import eqNumBits :: Number -> Number -> Boolean
foreign import showInt :: Int -> String
foreign import showNumBits :: Number -> String
foreign import appendStr :: String -> String -> String
foreign import printLine :: String -> Effect Unit
foreign import seqEff :: Effect Unit -> Effect Unit -> Effect Unit
foreign import nanVal :: Number
foreign import negZeroVal :: Number
foreign import posZeroVal :: Number
foreign import posInfVal :: Number
foreign import negInfVal :: Number
foreign import intToNum :: Int -> Number

infixr 5 appendStr as <>

newtype WrapInt = WrapInt Int
data Item = ILeaf Int | IPair String Boolean

eqItem :: Item -> Item -> Boolean
eqItem (ILeaf a) (ILeaf b) = eqInt a b
eqItem (IPair s1 b1) (IPair s2 b2) = if eqStr s1 s2 then eqBool b1 b2 else false
eqItem _ _ = false

-- Generic nubBy-like loop using STArray.unsafeFreeze + Array.last
nubAdjacentBy :: forall a. (a -> a -> Boolean) -> Array a -> Array a
nubAdjacentBy eqFn xs = ST.run (
  ST.bind_ STArray.new \\out ->
  ST.bind_ (ST.for 0 (Array.length xs) \\i ->
    let x = unsafePartial (Array.unsafeIndex xs i)
    in ST.bind_ (STArray.unsafeFreeze out) \\arr ->
       case Array.last arr of
         Just prev ->
           if eqFn x prev then ST.pure_ unit
           else ST.bind_ (STArray.push x out) \\_ -> ST.pure_ unit
         Nothing ->
           ST.bind_ (STArray.push x out) \\_ -> ST.pure_ unit
  ) \\_ ->
  STArray.unsafeFreeze out
)

-- Direct freeze loop reading length + unsafeIndex on unboxed Int STArray
freezeIntLoop :: Int -> Int
freezeIntLoop n = Array.length (ST.run (
  ST.bind_ STArray.new \\out ->
  ST.bind_ (STArray.push 1 out) \\_ ->
  ST.bind_ (ST.for 0 n \\i ->
    ST.bind_ (STArray.freeze out) \\snap ->
    let len = Array.length snap
        prev = unsafePartial (Array.unsafeIndex snap (subInt len 1))
    in ST.bind_ (STArray.push (addInt prev i) out) \\_ -> ST.pure_ unit
  ) \\_ ->
  STArray.unsafeFreeze out
))

-- Direct freeze loop on Number (including IEEE-754 edge values)
freezeNumLoop :: Array Number -> Array Number
freezeNumLoop xs = nubAdjacentBy eqNumBits xs

-- Direct freeze loop on String
freezeStrLoop :: Array String -> Array String
freezeStrLoop xs = nubAdjacentBy eqStr xs

-- Direct freeze loop on Boolean
freezeBoolLoop :: Array Boolean -> Array Boolean
freezeBoolLoop xs = nubAdjacentBy eqBool xs

-- Direct freeze loop on Record
freezeRecLoop :: Int -> Int
freezeRecLoop n = Array.length (ST.run (
  ST.bind_ STArray.new \\out ->
  ST.bind_ (ST.for 0 n \\i ->
    let r = { k: divInt i 2, tag: modInt i 3 }
    in ST.bind_ (STArray.unsafeFreeze out) \\snap ->
       case Array.last snap of
         Just prev ->
           if eqInt prev.k r.k then ST.pure_ unit
           else ST.bind_ (STArray.push r out) \\_ -> ST.pure_ unit
         Nothing ->
           ST.bind_ (STArray.push r out) \\_ -> ST.pure_ unit
  ) \\_ ->
  STArray.unsafeFreeze out
))

-- Direct freeze loop on ADT
freezeAdtLoop :: Array Item -> Array Item
freezeAdtLoop xs = nubAdjacentBy eqItem xs

-- Direct freeze loop on newtype
freezeNewtypeLoop :: Array WrapInt -> Array WrapInt
freezeNewtypeLoop xs = nubAdjacentBy (\\(WrapInt a) (WrapInt b) -> eqInt a b) xs

-- Push reading from frozen snapshot as argument (frozen dies before push mutates)
pushFromFrozen :: Int -> Int
pushFromFrozen n = Array.length (ST.run (
  ST.bind_ STArray.new \\out ->
  ST.bind_ (STArray.push 10 out) \\_ ->
  ST.bind_ (ST.for 0 n \\_ ->
    ST.bind_ (STArray.freeze out) \\snap ->
    let nextVal = case Array.last snap of
          Just v -> addInt v 1
          Nothing -> 0
    in ST.bind_ (STArray.push nextVal out) \\_ -> ST.pure_ unit
  ) \\_ ->
  STArray.unsafeFreeze out
))

-- Aliasing fallback 1: freeze read AFTER push on same STArray MUST clone
aliasPushAfterFreeze :: Int
aliasPushAfterFreeze = ST.run (
  ST.bind_ STArray.new \\out ->
  ST.bind_ (STArray.push 10 out) \\_ ->
  ST.bind_ (STArray.push 20 out) \\_ ->
  ST.bind_ (STArray.freeze out) \\snap ->
  ST.bind_ (STArray.push 30 out) \\_ ->
  ST.bind_ (STArray.unsafeFreeze out) \\after ->
  let snapLen = Array.length snap
      afterLen = Array.length after
      snapLast = case Array.last snap of
        Just v -> v
        Nothing -> -1
  in ST.pure_ (addInt (addInt (addInt snapLen (addInt snapLen 0)) afterLen) snapLast)
)

-- Aliasing fallback 2: freeze read AFTER push via local alias \`let out2 = out\` MUST clone
aliasLetAliasPush :: Int
aliasLetAliasPush = ST.run (
  ST.bind_ STArray.new \\out ->
  let out2 = out
  in ST.bind_ (STArray.push 1 out) \\_ ->
     ST.bind_ (STArray.freeze out) \\snap ->
     ST.bind_ (STArray.push 2 out2) \\_ ->
     ST.bind_ (STArray.unsafeFreeze out) \\after ->
     ST.pure_ (addInt (addInt (Array.length snap) (Array.length snap)) (Array.length after))
)

-- Aliasing fallback 3: double freeze where first snapshot stays live MUST NOT be emptied by second freeze
aliasDoubleFreeze :: Int
aliasDoubleFreeze = ST.run (
  ST.bind_ STArray.new \\out ->
  ST.bind_ (STArray.push 7 out) \\_ ->
  ST.bind_ (STArray.push 8 out) \\_ ->
  ST.bind_ (STArray.freeze out) \\snap1 ->
  ST.bind_ (STArray.freeze out) \\snap2 ->
  ST.pure_ (addInt (Array.length snap1) (Array.length snap2))
)

-- Aliasing fallback 4: escaping frozen snapshot in closure MUST clone
aliasEscapeClosure :: Int
aliasEscapeClosure = ST.run (
  ST.bind_ STArray.new \\out ->
  ST.bind_ (STArray.push 5 out) \\_ ->
  ST.bind_ (STArray.freeze out) \\snap ->
  let f = \\_ -> Array.length snap
  in ST.bind_ (STArray.push 6 out) \\_ ->
     ST.bind_ (STArray.unsafeFreeze out) \\after ->
     ST.pure_ (addInt (f unit) (Array.length after))
)

-- Aliasing fallback 5: local helper mutating STArray while frozen snapshot is live MUST clone
aliasHelperMut :: Int
aliasHelperMut = ST.run (
  ST.bind_ STArray.new \\out ->
  let pushN 0 = ST.pure_ unit
      pushN k = ST.bind_ (STArray.push k out) \\_ -> pushN (subInt k 1)
  in ST.bind_ (STArray.push 1 out) \\_ ->
     ST.bind_ (STArray.freeze out) \\snap ->
     ST.bind_ (pushN 3) \\_ ->
     ST.bind_ (STArray.unsafeFreeze out) \\after ->
     ST.pure_ (addInt (Array.length snap) (Array.length after))
)

mkIntArr :: Int -> Array Int
mkIntArr n = ST.run (
  ST.bind_ STArray.new \\out ->
  ST.bind_ (ST.for 0 n \\i -> ST.bind_ (STArray.push (divInt i 2) out) \\_ -> ST.pure_ unit) \\_ ->
  STArray.unsafeFreeze out
)

joinNums :: Array Number -> String
joinNums xs = go 0 ""
  where
  n = Array.length xs
  go i acc =
    if eqInt i n then acc
    else go (addInt i 1) (acc <> showNumBits (unsafePartial (Array.unsafeIndex xs i)) <> ",")

main :: Effect Unit
main =
  let ints = nubAdjacentBy eqInt (mkIntArr 8000)
      nums = freezeNumLoop [ nanVal, nanVal, negZeroVal, posZeroVal, posZeroVal, posInfVal, posInfVal, negInfVal ]
      strs = freezeStrLoop [ "a", "a", "b", "c", "c", "a" ]
      bools = freezeBoolLoop [ true, true, false, false, true ]
      recs = freezeRecLoop 4000
      adts = freezeAdtLoop [ ILeaf 1, ILeaf 1, IPair "x" true, IPair "x" true, IPair "x" false ]
      nts = freezeNewtypeLoop [ WrapInt 4, WrapInt 4, WrapInt 5, WrapInt 5, WrapInt 4 ]
      fInt = freezeIntLoop 4000
      pFz = pushFromFrozen 100
      a1 = aliasPushAfterFreeze
      a2 = aliasLetAliasPush
      a3 = aliasDoubleFreeze
      a4 = aliasEscapeClosure
      a5 = aliasHelperMut
  in seqEff (printLine ("ints=" <> showInt (Array.length ints)))
    (seqEff (printLine ("nums=" <> showInt (Array.length nums) <> ":" <> joinNums nums))
    (seqEff (printLine ("strs=" <> showInt (Array.length strs)))
    (seqEff (printLine ("bools=" <> showInt (Array.length bools)))
    (seqEff (printLine ("recs=" <> showInt recs))
    (seqEff (printLine ("adts=" <> showInt (Array.length adts)))
    (seqEff (printLine ("nts=" <> showInt (Array.length nts)))
    (seqEff (printLine ("fInt=" <> showInt fInt))
    (seqEff (printLine ("pFz=" <> showInt pFz))
    (seqEff (printLine ("a1=" <> showInt a1))
    (seqEff (printLine ("a2=" <> showInt a2))
    (seqEff (printLine ("a3=" <> showInt a3))
    (seqEff (printLine ("a4=" <> showInt a4))
            (printLine ("a5=" <> showInt a5))))))))))))))
`);

    writeFileSync(join(dir, 'src/Main.rs'), `use std::rc::Rc;
pub fn Main_addInt(a: i64, b: i64) -> i64 { (a as i32).wrapping_add(b as i32) as i64 }
pub fn Main_subInt(a: i64, b: i64) -> i64 { (a as i32).wrapping_sub(b as i32) as i64 }
pub fn Main_divInt(a: i64, b: i64) -> i64 { (a as i32).wrapping_div(b as i32) as i64 }
pub fn Main_modInt(a: i64, b: i64) -> i64 { (a as i32).wrapping_rem(b as i32) as i64 }
pub fn Main_eqInt(a: i64, b: i64) -> bool { a == b }
pub fn Main_eqStr(a: crate::PursString, b: crate::PursString) -> bool { a == b }
pub fn Main_eqBool(a: bool, b: bool) -> bool { a == b }
pub fn Main_eqNumBits(a: f64, b: f64) -> bool {
    if a.is_nan() && b.is_nan() { true } else { a.to_bits() == b.to_bits() }
}
pub fn Main_showInt(a: i64) -> crate::PursString { crate::PursString::from(a.to_string()) }
pub fn Main_showNumBits(a: f64) -> crate::PursString {
    if a.is_nan() { crate::PursString::from("NaN") }
    else if a.is_infinite() { crate::PursString::from(if a.is_sign_negative() { "-Inf" } else { "+Inf" }) }
    else if a == 0.0 { crate::PursString::from(if a.is_sign_negative() { "-0.0" } else { "+0.0" }) }
    else { crate::PursString::from(format!("{}", a)) }
}
pub fn Main_appendStr(a: crate::PursString, b: crate::PursString) -> crate::PursString {
    crate::PursString::from(format!("{}{}", a.as_str(), b.as_str()))
}
pub fn Main_printLine(s: crate::PursString) -> crate::UnknownType {
    crate::Value::Func1(purust_core::Func1::Shared(Rc::new(move |_| { println!("{}", s.as_str()); crate::Value::Unit })))
}
pub fn Main_seqEff(a: crate::UnknownType, b: crate::UnknownType) -> crate::UnknownType {
    crate::Value::Func1(purust_core::Func1::Shared(Rc::new(move |_| {
        let _ = a.unwrap_func1()(crate::Value::Unit);
        b.unwrap_func1()(crate::Value::Unit)
    })))
}
pub fn Main_nanVal() -> f64 { f64::NAN }
pub fn Main_negZeroVal() -> f64 { -0.0_f64 }
pub fn Main_posZeroVal() -> f64 { 0.0_f64 }
pub fn Main_posInfVal() -> f64 { f64::INFINITY }
pub fn Main_negInfVal() -> f64 { f64::NEG_INFINITY }
pub fn Main_intToNum(a: i64) -> f64 { a as f64 }
`);

    for (const threaded of [false, true]) {
      const mode = threaded ? 'threaded' : 'rc';
      const outDir = join(dir, `out-${mode}`);
      const binPath = join(dir, `app-${mode}`);
      const args = [
        ...(threaded ? ['--threaded'] : []),
        '--sources', join(dir, 'src/**/*.purs'),
        '--out', outDir,
        '--main', 'Main',
        '--bin', binPath,
      ];
      const buildRes = spawnSync(launcher, args, {
        encoding: 'utf8',
        env: { ...process.env, PURUST_JS: '1' },
      });
      assert.equal(buildRes.status, 0, `${mode} build failed:\n${buildRes.stdout}\n${buildRes.stderr}`);

      const runRes = spawnSync(binPath, [], { encoding: 'utf8' });
      assert.equal(runRes.status, 0, `${mode} run failed:\n${runRes.stdout}\n${runRes.stderr}`);

      const expected = [
        'ints=4000',
        'nums=5:NaN,-0.0,+0.0,+Inf,-Inf,',
        'strs=4',
        'bools=3',
        'recs=2000',
        'adts=3',
        'nts=3',
        'fInt=4001',
        'pFz=101',
        'a1=27',
        'a2=4',
        'a3=4',
        'a4=3',
        'a5=5',
      ].join('\n');
      assert.equal(runRes.stdout.trim(), expected, `${mode} output mismatch`);

      // Structural check: read-only freeze loops must NOT clone the STArray backing Vec.
      const mainRs = readFileSync(join(outDir, 'Purs_Main/src/lib.rs'), 'utf8');
      for (const fnName of ['pub fn Main_nubAdjacentBy', 'pub fn Main_freezeIntLoop', 'pub fn Main_freezeRecLoop']) {
        const start = mainRs.indexOf(fnName);
        assert.ok(start >= 0, `${mode}: missing ${fnName} in generated Rust`);
        const nextPub = mainRs.indexOf('\npub fn ', start + fnName.length);
        const body = nextPub >= 0 ? mainRs.slice(start, nextPub) : mainRs.slice(start);
        assert.ok(
          !body.includes('__purust_starr_vec_purs_local_') || !/__purust_starr_vec_[a-zA-Z0-9_]+\.clone\(\)/.test(body),
          `${mode}: ${fnName} unexpectedly clones STArray backing Vec:\n${body}`,
        );
      }
    }
  } finally {
    rmSync(dir, { recursive: true, force: true });
  }
});
