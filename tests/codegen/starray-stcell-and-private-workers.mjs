// Multi-type regression & codegen test for Vague 1:
// - STCell zero-atomic STArray/STRef in Rc and --threaded (Arc) modes
// - Direct owned Vec<T> PurustSTBuf with lazy Shared* COW on aliased unsafeFreeze / unsafeThaw / clone
// - Inter-procedural & local private helper &mut Vec<T> unboxing (non-recursive let, recursive letrec,
//   mutually recursive module helpers, ST.for/ST.while loops, STRef cursor alongside STArray)
// - Multi-type coverage: Int, Number (NaN, -0.0, +0.0, +/-Inf), String, Boolean, Record, ADT, newtype
// - Aliasing safety fallback when passing the same mutable STArray twice to a 2-array helper
import assert from 'node:assert/strict';
import test from 'node:test';
import { mkdirSync, mkdtempSync, readFileSync, rmSync, writeFileSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { spawnSync } from 'node:child_process';
import { fileURLToPath } from 'node:url';

const root = fileURLToPath(new URL('../../', import.meta.url));
const launcher = join(root, 'bin/purust');
const realStInternalRs = readFileSync(join(root, '../purust-st/src/Control/Monad/ST/Internal.rs'), 'utf8');
const realStUncurriedRs = readFileSync(join(root, '../purust-st/src/Control/Monad/ST/Uncurried.rs'), 'utf8');
const realArrayStRs = readFileSync(join(root, '../purust-arrays/src/Data/Array/ST.rs'), 'utf8');

test('Vague 1: STCell + owned PurustSTBuf + local/module private STArray workers across types and aliasing', () => {
  const dir = mkdtempSync(join(tmpdir(), 'purust-v1-stcell-workers-'));
  try {
    mkdirSync(join(dir, 'src/Control/Monad/ST'), { recursive: true });
    mkdirSync(join(dir, 'src/Data/Array'), { recursive: true });
    mkdirSync(join(dir, 'src/Record'), { recursive: true });

    writeFileSync(join(dir, 'src/Record/Unsafe.purs'), `module Record.Unsafe (unsafeGet) where
foreign import unsafeGet :: forall r a. String -> Record r -> a
`);
    writeFileSync(join(dir, 'src/Record/Unsafe.rs'), `pub fn Record_Unsafe_unsafeGet(k: crate::UnknownType, r: crate::UnknownType) -> crate::UnknownType {
    r.__purust_get_field(k.unwrap_string_ref()).unwrap()
}
`);

    writeFileSync(join(dir, 'src/Effect.purs'), `module Effect (Effect) where
foreign import data Effect :: Type -> Type
`);
    writeFileSync(join(dir, 'src/Data/Unit.purs'), `module Data.Unit (Unit, unit) where
foreign import data Unit :: Type
foreign import unit :: Unit
`);
    writeFileSync(join(dir, 'src/Data/Unit.rs'), `pub fn Data_Unit_unit() -> () { () }
`);
    writeFileSync(join(dir, 'src/Data/Maybe.purs'), `module Data.Maybe (Maybe(..)) where
data Maybe a = Nothing | Just a
`);

    writeFileSync(join(dir, 'src/Control/Monad/ST/Internal.purs'), `module Control.Monad.ST.Internal
  ( Region
  , ST
  , STRef
  , run
  , bind_
  , pure_
  , map_
  , for
  , while
  , new
  , read
  , write
  , modifyImpl
  ) where

import Data.Unit (Unit)

foreign import data Region :: Type
foreign import data ST :: Region -> Type -> Type
foreign import data STRef :: Region -> Type -> Type

foreign import run :: forall a. (forall r. ST r a) -> a
foreign import bind_ :: forall r a b. ST r a -> (a -> ST r b) -> ST r b
foreign import pure_ :: forall r a. a -> ST r a
foreign import map_ :: forall r a b. (a -> b) -> ST r a -> ST r b
foreign import for :: forall r a. Int -> Int -> (Int -> ST r a) -> ST r Unit
foreign import while :: forall r a. ST r Boolean -> ST r a -> ST r Unit
foreign import new :: forall a r. a -> ST r (STRef r a)
foreign import read :: forall a r. STRef r a -> ST r a
foreign import write :: forall a r. a -> STRef r a -> ST r a
foreign import modifyImpl :: forall r a b. (a -> { state :: a, value :: b }) -> STRef r a -> ST r b
`);
    writeFileSync(join(dir, 'src/Control/Monad/ST/Internal.rs'), realStInternalRs);

    writeFileSync(join(dir, 'src/Control/Monad/ST/Uncurried.purs'), `module Control.Monad.ST.Uncurried
  ( STFn1, STFn2, STFn3, STFn4
  , runSTFn1, runSTFn2, runSTFn3, runSTFn4
  ) where

import Control.Monad.ST.Internal (Region, ST)

foreign import data STFn1 :: Type -> Region -> Type -> Type
foreign import data STFn2 :: Type -> Type -> Region -> Type -> Type
foreign import data STFn3 :: Type -> Type -> Type -> Region -> Type -> Type
foreign import data STFn4 :: Type -> Type -> Type -> Type -> Region -> Type -> Type

foreign import runSTFn1 :: forall a h r. STFn1 a h r -> a -> ST h r
foreign import runSTFn2 :: forall a b h r. STFn2 a b h r -> a -> b -> ST h r
foreign import runSTFn3 :: forall a b c h r. STFn3 a b c h r -> a -> b -> c -> ST h r
foreign import runSTFn4 :: forall a b c d h r. STFn4 a b c d h r -> a -> b -> c -> d -> ST h r
`);
    writeFileSync(join(dir, 'src/Control/Monad/ST/Uncurried.rs'), realStUncurriedRs);

    writeFileSync(join(dir, 'src/Data/Array/ST.purs'), `module Data.Array.ST
  ( STArray
  , new
  , peek
  , poke
  , push
  , pop
  , length
  , freeze
  , thaw
  , clone
  , unsafeFreeze
  , unsafeThaw
  , peekImpl
  , pokeImpl
  , pushImpl
  , popImpl
  , lengthImpl
  , freezeImpl
  , thawImpl
  , cloneImpl
  , unsafeFreezeImpl
  , unsafeThawImpl
  , Assoc
  , toAssocArray
  , toAssocArrayImpl
  ) where

import Control.Monad.ST.Internal (Region, ST)
import Control.Monad.ST.Uncurried (STFn1, STFn2, STFn3, STFn4, runSTFn1, runSTFn2, runSTFn3, runSTFn4)
import Data.Maybe (Maybe(..))

foreign import data STArray :: Region -> Type -> Type

foreign import new :: forall h a. ST h (STArray h a)
foreign import peekImpl :: forall h a r. STFn4 (a -> r) r Int (STArray h a) h r
foreign import pokeImpl :: forall h a. STFn3 Int a (STArray h a) h Boolean
foreign import pushImpl :: forall h a. STFn2 a (STArray h a) h Int
foreign import popImpl :: forall h a r. STFn3 (a -> r) r (STArray h a) h r
foreign import lengthImpl :: forall h a. STFn1 (STArray h a) h Int
foreign import freezeImpl :: forall h a. STFn1 (STArray h a) h (Array a)
foreign import thawImpl :: forall h a. STFn1 (Array a) h (STArray h a)
foreign import cloneImpl :: forall h a. STFn1 (STArray h a) h (STArray h a)
foreign import unsafeFreezeImpl :: forall h a. STFn1 (STArray h a) h (Array a)
foreign import unsafeThawImpl :: forall h a. STFn1 (Array a) h (STArray h a)

peek :: forall h a. Int -> STArray h a -> ST h (Maybe a)
peek = runSTFn4 peekImpl Just Nothing

poke :: forall h a. Int -> a -> STArray h a -> ST h Boolean
poke = runSTFn3 pokeImpl

push :: forall h a. a -> STArray h a -> ST h Int
push = runSTFn2 pushImpl

pop :: forall h a. STArray h a -> ST h (Maybe a)
pop = runSTFn3 popImpl Just Nothing

length :: forall h a. STArray h a -> ST h Int
length = runSTFn1 lengthImpl

freeze :: forall h a. STArray h a -> ST h (Array a)
freeze = runSTFn1 freezeImpl

thaw :: forall h a. Array a -> ST h (STArray h a)
thaw = runSTFn1 thawImpl

clone :: forall h a. STArray h a -> ST h (STArray h a)
clone = runSTFn1 cloneImpl

unsafeFreeze :: forall h a. STArray h a -> ST h (Array a)
unsafeFreeze = runSTFn1 unsafeFreezeImpl

type Assoc a = { value :: a, index :: Int }
foreign import toAssocArrayImpl :: forall h a. STFn1 (STArray h a) h (Array (Assoc a))

toAssocArray :: forall h a. STArray h a -> ST h (Array (Assoc a))
toAssocArray = runSTFn1 toAssocArrayImpl

unsafeThaw :: forall h a. Array a -> ST h (STArray h a)
unsafeThaw = runSTFn1 unsafeThawImpl
`);
    writeFileSync(join(dir, 'src/Data/Array/ST.rs'), realArrayStRs);

    writeFileSync(join(dir, 'src/Main.purs'), `module Main where

import Control.Monad.ST.Internal as ST
import Data.Array.ST as STArray
import Data.Maybe (Maybe(..))
import Data.Unit (Unit, unit)
import Effect (Effect)
import Record.Unsafe as RU

foreign import addInt :: Int -> Int -> Int
foreign import subInt :: Int -> Int -> Int
foreign import mulInt :: Int -> Int -> Int
foreign import ltInt :: Int -> Int -> Boolean
foreign import eqInt :: Int -> Int -> Boolean
foreign import arrLen :: forall a. Array a -> Int
foreign import arrAt :: forall a. Array a -> Int -> a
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

infixr 5 appendStr as <>

newtype WrapTag = WrapTag Int
data Token = TInt Int | TStr String

-- 1. Local non-recursive private helper taking STArray (Int) + ST.for loop
localHelperInts :: Int -> Array Int
localHelperInts n = ST.run (
  ST.bind_ STArray.new \\arr ->
  let
    pushPair :: forall r. STArray.STArray r Int -> Int -> Int -> ST.ST r Unit
    pushPair a x y =
      ST.bind_ (STArray.push x a) \\_ ->
      ST.bind_ (STArray.push y a) \\_ ->
      ST.pure_ unit
  in
    ST.bind_ (ST.for 0 n \\i -> pushPair arr i (mulInt i 2)) \\_ ->
    STArray.unsafeFreeze arr
)

-- 2. Local recursive private helper (union-find find + path compression) taking STArray
localUnionFind :: Int -> Int
localUnionFind n = ST.run (
  ST.bind_ STArray.new \\parent ->
  let
    initLoop :: forall r. STArray.STArray r Int -> Int -> ST.ST r Unit
    initLoop a k =
      ST.for 0 k \\i ->
        ST.bind_ (STArray.push (if eqInt i 0 then 0 else subInt i 1) a) \\_ ->
        ST.pure_ unit

    findRoot :: forall r. STArray.STArray r Int -> Int -> ST.ST r Int
    findRoot a x =
      ST.bind_ (STArray.peek x a) \\mp ->
      case mp of
        Just p ->
          if eqInt p x then ST.pure_ x
          else
            ST.bind_ (findRoot a p) \\root ->
            ST.bind_ (STArray.poke x root a) \\_ ->
            ST.pure_ root
        Nothing -> ST.pure_ x
  in
    ST.bind_ (initLoop parent n) \\_ ->
    ST.bind_ (findRoot parent (subInt n 1)) \\r1 ->
    ST.bind_ (findRoot parent (subInt n 1)) \\r2 ->
    ST.bind_ (STArray.peek (subInt n 1) parent) \\compressed ->
    let cVal = case compressed of
          Just v -> v
          Nothing -> -1
    in ST.pure_ (addInt (addInt r1 r2) cVal)
)

-- 3. Private helper combining STRef cursor + STArray (lexer-style) with ST.while
lexerHelper :: Int -> Array Token
lexerHelper n = ST.run (
  ST.bind_ STArray.new \\toks ->
  ST.bind_ (ST.new 0) \\posRef ->
  let
    emitLoop :: forall r. ST.STRef r Int -> STArray.STArray r Token -> Int -> ST.ST r Unit
    emitLoop ref arr limit =
      ST.while
        (ST.bind_ (ST.read ref) \\p -> ST.pure_ (ltInt p limit))
        (ST.bind_ (ST.read ref) \\p ->
         ST.bind_ (STArray.push (if eqInt p 2 then TStr "two" else TInt p) arr) \\_ ->
         ST.bind_ (ST.write (addInt p 1) ref) \\_ ->
         ST.pure_ unit)
  in
    ST.bind_ (emitLoop posRef toks n) \\_ ->
    STArray.unsafeFreeze toks
)

-- 4. Mutually recursive module-level ST helpers
mutEven :: forall r. STArray.STArray r Int -> Int -> ST.ST r Unit
mutEven arr n =
  if ltInt n 0 then ST.pure_ unit
  else
    ST.bind_ (STArray.push n arr) \\_ ->
    mutOdd arr (subInt n 1)

mutOdd :: forall r. STArray.STArray r Int -> Int -> ST.ST r Unit
mutOdd arr n =
  if ltInt n 0 then ST.pure_ unit
  else
    ST.bind_ (STArray.push (mulInt n 10) arr) \\_ ->
    mutEven arr (subInt n 1)

runMutual :: Int -> Array Int
runMutual n = ST.run (
  ST.bind_ STArray.new \\arr ->
  ST.bind_ (mutEven arr n) \\_ ->
  STArray.unsafeFreeze arr
)

-- 5. Multi-type private helpers: Number (IEEE-754), String, Boolean, Record, newtype
localNums :: Array Number
localNums = ST.run (
  ST.bind_ STArray.new \\arr ->
  let
    addVal :: forall r. STArray.STArray r Number -> Number -> ST.ST r Unit
    addVal a x = ST.bind_ (STArray.push x a) \\_ -> ST.pure_ unit
  in
    ST.bind_ (addVal arr nanVal) \\_ ->
    ST.bind_ (addVal arr negZeroVal) \\_ ->
    ST.bind_ (addVal arr posZeroVal) \\_ ->
    ST.bind_ (addVal arr posInfVal) \\_ ->
    ST.bind_ (addVal arr negInfVal) \\_ ->
    STArray.unsafeFreeze arr
)

localMixed :: { strs :: Int, bools :: Int, recs :: Int, nts :: Int }
localMixed =
  let
    strs = ST.run (
      ST.bind_ STArray.new \\a ->
      let addS :: forall r. STArray.STArray r String -> String -> ST.ST r Unit
          addS x s = ST.bind_ (STArray.push s x) \\_ -> ST.pure_ unit
      in ST.bind_ (addS a "alpha") \\_ ->
         ST.bind_ (addS a "béta🚀") \\_ ->
         STArray.unsafeFreeze a
    )
    bools = ST.run (
      ST.bind_ STArray.new \\a ->
      let addB :: forall r. STArray.STArray r Boolean -> Boolean -> ST.ST r Unit
          addB x b = ST.bind_ (STArray.push b x) \\_ -> ST.pure_ unit
      in ST.bind_ (addB a true) \\_ ->
         ST.bind_ (addB a false) \\_ ->
         ST.bind_ (addB a true) \\_ ->
         STArray.unsafeFreeze a
    )
    recs = ST.run (
      ST.bind_ STArray.new \\a ->
      let addR :: forall r. STArray.STArray r { k :: Int, v :: Boolean } -> Int -> Boolean -> ST.ST r Unit
          addR x k v = ST.bind_ (STArray.push { k, v } x) \\_ -> ST.pure_ unit
      in ST.bind_ (addR a 1 true) \\_ ->
         ST.bind_ (addR a 2 false) \\_ ->
         STArray.unsafeFreeze a
    )
    nts = ST.run (
      ST.bind_ STArray.new \\a ->
      let addN :: forall r. STArray.STArray r WrapTag -> WrapTag -> ST.ST r Unit
          addN x w = ST.bind_ (STArray.push w x) \\_ -> ST.pure_ unit
      in ST.bind_ (addN a (WrapTag 7)) \\_ ->
         ST.bind_ (addN a (WrapTag 8)) \\_ ->
         STArray.unsafeFreeze a
    )
  in { strs: arrLen strs, bools: arrLen bools, recs: arrLen recs, nts: arrLen nts }

-- 6. Aliasing safety fallback: 2-array mutable helper called with SAME STArray twice
swapMut :: forall r. STArray.STArray r Int -> STArray.STArray r Int -> Int -> Int -> ST.ST r Unit
swapMut a b i j =
  ST.bind_ (STArray.peek i a) \\mi ->
  ST.bind_ (STArray.peek j b) \\mj ->
  case mi, mj of
    Just vi, Just vj ->
      ST.bind_ (STArray.poke i vj a) \\_ ->
      ST.bind_ (STArray.poke j vi b) \\_ ->
      ST.pure_ unit
    _, _ -> ST.pure_ unit

testAliasedTwoArg :: Array Int
testAliasedTwoArg = ST.run (
  ST.bind_ STArray.new \\arr ->
  ST.bind_ (STArray.push 10 arr) \\_ ->
  ST.bind_ (STArray.push 20 arr) \\_ ->
  ST.bind_ (swapMut arr arr 0 1) \\_ ->
  STArray.unsafeFreeze arr
)

-- 7. Shared* COW invariants: aliased unsafeFreeze + subsequent mutation, shared unsafeThaw + clone
testCowInvariants :: String
testCowInvariants = ST.run (
  ST.bind_ STArray.new \\arr ->
  ST.bind_ (STArray.push 1 arr) \\_ ->
  ST.bind_ (STArray.push 2 arr) \\_ ->
  ST.bind_ (STArray.clone arr) \\cloned ->
  ST.bind_ (STArray.push 99 cloned) \\_ ->
  ST.bind_ (STArray.unsafeFreeze arr) \\frozen1 ->
  -- Mutate arr AFTER unsafeFreeze: frozen1 must stay [1, 2], arr becomes [1, 2, 3]
  ST.bind_ (STArray.push 3 arr) \\_ ->
  ST.bind_ (STArray.unsafeFreeze arr) \\frozen2 ->
  -- Shared unsafeThaw on frozen1 while frozen1 stays live: mutating thawed must NOT corrupt frozen1
  ST.bind_ (STArray.unsafeThaw frozen1) \\thawed ->
  ST.bind_ (STArray.poke 0 77 thawed) \\_ ->
  ST.bind_ (STArray.unsafeFreeze thawed) \\frozen3 ->
  ST.bind_ (STArray.unsafeFreeze cloned) \\frozenCloned ->
  ST.pure_ (
    showInt (arrLen frozen1) <> ":" <> showInt (arrAt frozen1 0) <> "," <> showInt (arrAt frozen1 1) <> "|" <>
    showInt (arrLen frozen2) <> ":" <> showInt (arrAt frozen2 2) <> "|" <>
    showInt (arrLen frozen3) <> ":" <> showInt (arrAt frozen3 0) <> "|" <>
    showInt (arrLen frozenCloned) <> ":" <> showInt (arrAt frozenCloned 2)
  )
)

joinNums :: Array Number -> String
joinNums xs = go 0 ""
  where
  n = arrLen xs
  go i acc =
    if eqInt i n then acc
    else go (addInt i 1) (acc <> showNumBits (arrAt xs i) <> ",")

sumInts :: Array Int -> Int
sumInts xs = go 0 0
  where
  n = arrLen xs
  go i acc = if eqInt i n then acc else go (addInt i 1) (addInt acc (arrAt xs i))

main :: Effect Unit
main =
  let ints = localHelperInts 5
      uf = localUnionFind 16
      toks = lexerHelper 4
      muts = runMutual 4
      nums = localNums
      mixed = localMixed
      aliased = testAliasedTwoArg
      cow = testCowInvariants
      tok2 = case arrAt toks 2 of
        TStr s -> s
        TInt _ -> "bad"
  in seqEff (printLine ("ints=" <> showInt (arrLen ints) <> ":" <> showInt (sumInts ints)))
    (seqEff (printLine ("uf=" <> showInt uf))
    (seqEff (printLine ("toks=" <> showInt (arrLen toks) <> ":" <> tok2))
    (seqEff (printLine ("muts=" <> showInt (arrLen muts) <> ":" <> showInt (sumInts muts)))
    (seqEff (printLine ("nums=" <> joinNums nums))
    (seqEff (printLine ("mixed=" <> showInt mixed.strs <> "," <> showInt mixed.bools <> "," <> showInt mixed.recs <> "," <> showInt mixed.nts))
    (seqEff (printLine ("aliased=" <> showInt (arrAt aliased 0) <> "," <> showInt (arrAt aliased 1)))
            (printLine ("cow=" <> cow))))))))
`);

    writeFileSync(join(dir, 'src/Main.rs'), `use std::rc::Rc;
pub fn Main_addInt(a: i64, b: i64) -> i64 { (a as i32).wrapping_add(b as i32) as i64 }
pub fn Main_subInt(a: i64, b: i64) -> i64 { (a as i32).wrapping_sub(b as i32) as i64 }
pub fn Main_mulInt(a: i64, b: i64) -> i64 { (a as i32).wrapping_mul(b as i32) as i64 }
pub fn Main_ltInt(a: i64, b: i64) -> bool { a < b }
pub fn Main_eqInt(a: i64, b: i64) -> bool { a == b }
pub fn Main_arrLen(a: crate::UnknownType) -> i64 { a.array_len() as i64 }
pub fn Main_arrAt(a: crate::UnknownType, i: i64) -> crate::UnknownType { a.array_get(i as usize) }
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
        'ints=10:30',
        'uf=0',
        'toks=4:two',
        'muts=5:46',
        'nums=NaN,-0.0,+0.0,+Inf,-Inf,',
        'mixed=2,3,2,2',
        'aliased=20,10',
        'cow=2:1,2|3:3|2:77|3:99',
      ].join('\n');
      assert.equal(runRes.stdout.trim(), expected, `${mode} output mismatch`);

      // Structural codegen verification:
      // 1. STArray and STRef use zero-atomic STCell, never CellLock.
      const stArrRs = readFileSync(join(outDir, 'Purs_Data_Array_ST/src/lib.rs'), 'utf8');
      const stIntRs = readFileSync(join(outDir, 'Purs_Control_Monad_ST_Internal/src/lib.rs'), 'utf8');
      assert.ok(stArrRs.includes('perceus_ptr::STCell<PurustSTBuf>'), `${mode}: STArray must use STCell`);
      assert.ok(!stArrRs.includes('CellLock'), `${mode}: STArray must not use CellLock`);
      assert.ok(stIntRs.includes('perceus_ptr::STCell<crate::UnknownType>'), `${mode}: STRef must use STCell`);
      assert.ok(!stIntRs.includes('CellLock'), `${mode}: STRef must not use CellLock`);

      // 2. Local private helpers & mutually recursive module workers unbox STArray to &mut Vec<T>.
      const mainRs = readFileSync(join(outDir, 'Purs_Main/src/lib.rs'), 'utf8');
      assert.ok(mainRs.includes('pub fn Main_mutEven__st') && mainRs.includes('pub fn Main_mutOdd__st'),
        `${mode}: mutually recursive ST helpers must generate __st workers`);
      assert.ok(mainRs.includes('pub fn Main_swapMut__st'),
        `${mode}: 2-array helper swapMut must generate __st worker`);
      const sliceFn = (name) => {
        const start = mainRs.indexOf(`pub fn ${name}`);
        assert.ok(start >= 0, `${mode}: missing ${name}`);
        const end = mainRs.indexOf('\npub fn ', start + 20);
        return end >= 0 ? mainRs.slice(start, end) : mainRs.slice(start);
      };
      // Verify localUnionFind generates local recursive __st worker & unboxes parent into stack Vec<i32>!
      const ufBody = sliceFn('Main_localUnionFind');
      assert.ok(ufBody.includes('_impl__st') && ufBody.includes('&mut std::vec::Vec<i32>') && !ufBody.includes('Data_Array_ST_new_now'),
        `${mode}: localUnionFind must unbox parent STArray via local recursive __st worker:\n${ufBody}`);
      // Verify runMutual (or Main_main when PBO inlines the 3-line wrapper) unboxes arr into stack Vec<i32> and calls Main_mutEven__st directly!
      const rmBody = mainRs.includes('pub fn Main_runMutual') ? sliceFn('Main_runMutual') : sliceFn('Main_main');
      assert.ok(rmBody.includes('Main_mutEven__st') && !rmBody.includes('Data_Array_ST_new_now'),
        `${mode}: runMutual must unbox arr and call Main_mutEven__st directly:\n${rmBody}`);
      // Verify localHelperInts and lexerHelper unbox STArray without Data_Array_ST_new_now!
      for (const fnNm of ['Main_localHelperInts', 'Main_lexerHelper', 'Main_localNums', 'Main_localMixed']) {
        const b = sliceFn(fnNm);
        assert.ok(!b.includes('Data_Array_ST_new_now'),
          `${mode}: ${fnNm} must unbox local STArray without Data_Array_ST_new_now:\n${b}`);
      }
      // Verify testAliasedTwoArg safely falls back when passing the same STArray twice!
      const aliasBody = sliceFn('Main_testAliasedTwoArg');
      assert.ok(aliasBody.includes('Data_Array_ST_new_now'),
        `${mode}: testAliasedTwoArg must fall back cleanly on aliased mutable args:\n${aliasBody}`);
    }
  } finally {
    rmSync(dir, { recursive: true, force: true });
  }
});
