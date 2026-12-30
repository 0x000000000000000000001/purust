// Multi-type regression test for LetBorrow active-worker gating:
// - When an ST.for / Array.unsafeIndex read binds an ADT or boxed Value and passes it
//   to a callee with an STArray worker (`__st` taking `&Adt` / `&Value`) AND a fallback
//   `__eff_rb` / `__eff` companion taking owned `Rc<Adt>` / `Value`, the fast path inside
//   `ensure_mut_boxed()` keeps zero-clone `&Adt` borrowing while the fallback path outside
//   `ensure_mut_boxed()` cleanly extracts owned `Rc<Adt>` instead of emitting `&Adt` (E0308).
// - Covers mixed fast + fallback paths (single-element `len == 1` branch, `ST.for` loop,
//   aliased two-STArray fallback forcing runtime execution of the non-`__st` path, and a
//   `stringInto` callee outside a `targetStrOut` sink) across Int, Number (including -0.0,
//   NaN, +Inf, -Inf), String, Boolean, Record, recursive ADT, and newtype payloads in
//   Release (Rc), --dev, and --threaded (Arc) modes.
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

function writeFixture(dir) {
  mkdirSync(join(dir, 'src/Control/Monad/ST'), { recursive: true });
  mkdirSync(join(dir, 'src/Data/Array'), { recursive: true });
  mkdirSync(join(dir, 'src/Data/String'), { recursive: true });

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
  ( Region, ST, STRef
  , run, bind_, pure_, map_, for, new, read, write, modifyImpl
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

foreign import runSTFn1 :: forall a r b. STFn1 a r b -> a -> ST r b
foreign import runSTFn2 :: forall a b r c. STFn2 a b r c -> a -> b -> ST r c
foreign import runSTFn3 :: forall a b c r d. STFn3 a b c r d -> a -> b -> c -> ST r d
foreign import runSTFn4 :: forall a b c d r e. STFn4 a b c d r e -> a -> b -> c -> d -> ST r e
`);
  writeFileSync(join(dir, 'src/Control/Monad/ST/Uncurried.rs'), realStUncurriedRs);

  writeFileSync(join(dir, 'src/Data/Array/ST.purs'), `module Data.Array.ST
  ( STArray
  , Assoc
  , new
  , push
  , pushImpl
  , unsafeFreeze
  , unsafeFreezeImpl
  , length
  , lengthImpl
  , toAssocArray
  , toAssocArrayImpl
  ) where

import Control.Monad.ST.Internal (Region, ST)
import Control.Monad.ST.Uncurried (STFn1, STFn2, runSTFn1, runSTFn2)

foreign import data STArray :: Region -> Type -> Type
type Assoc a = { value :: a, index :: Int }
foreign import new :: forall a r. ST r (STArray r a)
foreign import pushImpl :: forall a r. STFn2 a (STArray r a) r Int
foreign import unsafeFreezeImpl :: forall a r. STFn1 (STArray r a) r (Array a)
foreign import lengthImpl :: forall a r. STFn1 (STArray r a) r Int
foreign import toAssocArrayImpl :: forall a r. STFn1 (STArray r a) r (Array (Assoc a))

push :: forall a r. a -> STArray r a -> ST r Int
push = runSTFn2 pushImpl

unsafeFreeze :: forall a r. STArray r a -> ST r (Array a)
unsafeFreeze = runSTFn1 unsafeFreezeImpl

length :: forall a r. STArray r a -> ST r Int
length = runSTFn1 lengthImpl

toAssocArray :: forall a r. STArray r a -> ST r (Array (Assoc a))
toAssocArray = runSTFn1 toAssocArrayImpl
`);
  writeFileSync(join(dir, 'src/Data/Array/ST.rs'), realArrayStRs);

  writeFileSync(join(dir, 'src/Data/Array.purs'), `module Data.Array (length, unsafeIndexImpl) where

foreign import length :: forall a. Array a -> Int
foreign import unsafeIndexImpl :: forall a. Array a -> Int -> a
`);
  writeFileSync(join(dir, 'src/Data/Array.rs'), `pub fn Data_Array_length(arr: crate::UnknownType) -> i64 { arr.array_len() as i64 }
pub fn Data_Array_unsafeIndexImpl(arr: crate::UnknownType, i: i64) -> crate::UnknownType { arr.array_get(i as usize) }
`);

  writeFileSync(join(dir, 'src/Data/String/Common.purs'), `module Data.String.Common (joinWith) where

foreign import joinWith :: String -> Array String -> String
`);
  writeFileSync(join(dir, 'src/Data/String/Common.rs'), `pub fn Data_String_Common_joinWith(sep: purust_core::PursString, arr: crate::UnknownType) -> purust_core::PursString {
    let mut out = String::new();
    let sep_s = sep.as_str();
    let mut first = true;
    for el in arr.array_iter() {
        if !first { out.push_str(sep_s); }
        first = false;
        out.push_str(el.unwrap_string_ref());
    }
    purust_core::PursString::from_std_string(out)
}
`);

  writeFileSync(join(dir, 'src/Writer.purs'), `module Writer
  ( Tag(..)
  , EntryRec
  , Block(..)
  , renderAll
  , renderAliasedFallback
  , renderStringIntoNonSink
  ) where

import Control.Monad.ST.Internal as ST
import Data.Array as Array
import Data.Array.ST as STA
import Data.String.Common (joinWith)
import Data.Unit (Unit, unit)

foreign import showInt :: Int -> String
foreign import showNum :: Number -> String
foreign import showBool :: Boolean -> String
foreign import eqInt :: Int -> Int -> Boolean
foreign import concatStr :: String -> String -> String

newtype Tag = Tag String

type EntryRec =
  { label :: String
  , weight :: Number
  , active :: Boolean
  , count :: Int
  }

data Block
  = BNull
  | BPlain (Array String)
  | BInt Int
  | BNum Number
  | BBool Boolean
  | BTag Tag
  | BRec EntryRec
  | BGroup (Array Block)
  | BListItem (Array Block)

-- Mutual ST writer matching Pandoc.Writer.Html (renderBlock / renderBlockList / renderListItem):
-- renderBlock gets a __st worker taking &Block plus a fallback __eff_rb taking Rc<Block>.
renderInlines :: forall r. STA.STArray r String -> Array String -> ST.ST r Unit
renderInlines buf xs =
  ST.for 0 (Array.length xs) (\\i ->
    let s = Array.unsafeIndexImpl xs i
    in ST.map_ (\\_ -> unit) (STA.push s buf)
  )

renderBlock :: forall r. STA.STArray r String -> Block -> ST.ST r Unit
renderBlock buf blk = case blk of
  BNull -> ST.pure_ unit
  BPlain xs -> renderInlines buf xs
  BInt n -> ST.map_ (\\_ -> unit) (STA.push (concatStr "i:" (showInt n)) buf)
  BNum x -> ST.map_ (\\_ -> unit) (STA.push (concatStr "n:" (showNum x)) buf)
  BBool b -> ST.map_ (\\_ -> unit) (STA.push (concatStr "b:" (showBool b)) buf)
  BTag (Tag t) -> ST.map_ (\\_ -> unit) (STA.push (concatStr "t:" t) buf)
  BRec r ->
    ST.bind_ (STA.push (concatStr "r:" r.label) buf) (\\_ ->
    ST.bind_ (STA.push (concatStr "/" (showNum r.weight)) buf) (\\_ ->
    ST.bind_ (STA.push (concatStr "/" (showBool r.active)) buf) (\\_ ->
      ST.map_ (\\_ -> unit) (STA.push (concatStr "/" (showInt r.count)) buf))))
  BGroup bs ->
    ST.bind_ (STA.push "[" buf) (\\_ ->
    ST.bind_ (renderBlockList buf bs) (\\_ ->
      ST.map_ (\\_ -> unit) (STA.push "]" buf)))
  BListItem bs -> renderListItem buf bs

-- Pattern 1: single-element Array.unsafeIndex branch (len == 1 -> renderBlock buf b0)
renderListItem :: forall r. STA.STArray r String -> Array Block -> ST.ST r Unit
renderListItem buf bs =
  ST.bind_ (STA.push "<li>" buf) (\\_ ->
    let n = Array.length bs
    in ST.bind_
      (if eqInt n 0 then ST.pure_ unit
       else if eqInt n 1 then
         let b0 = Array.unsafeIndexImpl bs 0
         in case b0 of
           BPlain xs -> renderInlines buf xs
           _ -> renderBlock buf b0
       else renderBlockList buf bs)
      (\\_ -> ST.map_ (\\_ -> unit) (STA.push "</li>" buf)))

-- Pattern 2: ST.for loop with STRef separator + Array.unsafeIndex -> renderBlock buf blk
renderBlockList :: forall r. STA.STArray r String -> Array Block -> ST.ST r Unit
renderBlockList buf bs =
  ST.bind_ (ST.new true) (\\firstRef ->
    ST.for 0 (Array.length bs) (\\i ->
      let blk = Array.unsafeIndexImpl bs i
      in case blk of
        BNull -> ST.pure_ unit
        _ ->
          ST.bind_ (ST.read firstRef) (\\isFirst ->
          ST.bind_ (if isFirst then ST.pure_ unit else ST.map_ (\\_ -> unit) (STA.push "|" buf)) (\\_ ->
          ST.bind_ (ST.write false firstRef) (\\_ ->
            renderBlock buf blk)))))

-- Pattern 3: two-STArray helper called with aliased (buf, buf), forcing runtime execution
-- of the fallback non-__st path where ensure_mut_boxed() disjoint check is bypassed.
renderTwoBufs :: forall r. STA.STArray r String -> STA.STArray r String -> Array Block -> ST.ST r Unit
renderTwoBufs bufA bufB bs =
  ST.for 0 (Array.length bs) (\\i ->
    let blk = Array.unsafeIndexImpl bs i
    in ST.bind_ (renderBlock bufA blk) (\\_ ->
      ST.map_ (\\_ -> unit) (STA.push ";" bufB)))

-- Pattern 4: string-building helper (eligible for stringIntoFns) called OUTSIDE targetStrOut
-- on an Array.unsafeIndex ADT element.
summarizeBlock :: Block -> String
summarizeBlock blk = case blk of
  BNull -> "null"
  BPlain xs -> concatStr "p(" (concatStr (joinWith "," xs) ")")
  BInt n -> concatStr "i(" (concatStr (showInt n) ")")
  BNum x -> concatStr "n(" (concatStr (showNum x) ")")
  BBool b -> concatStr "b(" (concatStr (showBool b) ")")
  BTag (Tag t) -> concatStr "t(" (concatStr t ")")
  BRec r -> concatStr "r(" (concatStr r.label ")")
  BGroup bs -> concatStr "g(" (concatStr (showInt (Array.length bs)) ")")
  BListItem bs -> concatStr "li(" (concatStr (showInt (Array.length bs)) ")")

renderAll :: Array Block -> String
renderAll bs = joinWith "" (ST.run (
  ST.bind_ STA.new (\\buf ->
  ST.bind_ (renderBlockList buf bs) (\\_ ->
    STA.unsafeFreeze buf))
))

renderAliasedFallback :: Array Block -> String
renderAliasedFallback bs = joinWith "" (ST.run (
  ST.bind_ STA.new (\\buf ->
  ST.bind_ (renderTwoBufs buf buf bs) (\\_ ->
    STA.unsafeFreeze buf))
))

renderStringIntoNonSink :: Array Block -> Int -> String
renderStringIntoNonSink bs idx =
  let blk = Array.unsafeIndexImpl bs idx
      s = summarizeBlock blk
  in concatStr "<" (concatStr s ">")
`);

  writeFileSync(join(dir, 'src/Writer.rs'), `pub fn showInt(n: i32) -> String { n.to_string() }
pub fn showNum(x: f64) -> String {
    if x.is_nan() { "NaN".to_owned() }
    else if x.is_infinite() { if x.is_sign_positive() { "Inf".to_owned() } else { "-Inf".to_owned() } }
    else if x == 0.0 && x.is_sign_negative() { "-0.0".to_owned() }
    else { format!("{}", x) }
}
pub fn showBool(b: bool) -> String { if b { "true".to_owned() } else { "false".to_owned() } }
pub fn eqInt(a: i32, b: i32) -> bool { a == b }
pub fn concatStr(a: &str, b: &str) -> String { format!("{}{}", a, b) }
`);

  writeFileSync(join(dir, 'src/Main.purs'), `module Main (main) where

import Effect (Effect)
import Data.Unit (Unit)
import Writer (Block(..), Tag(..), renderAll, renderAliasedFallback, renderStringIntoNonSink)

foreign import printLine :: String -> Effect Unit
foreign import negZero :: Number
foreign import nanVal :: Number
foreign import posInf :: Number
foreign import negInf :: Number

main :: Effect Unit
main =
  let
    blocks =
      [ BNull
      , BInt 42
      , BNum negZero
      , BNum nanVal
      , BNum posInf
      , BNum negInf
      , BBool true
      , BTag (Tag "v1")
      , BRec { label: "alpha", weight: 2.5, active: false, count: 7 }
      , BListItem [ BPlain [ "hi", "!" ] ]
      , BListItem [ BInt 9 ]
      , BGroup [ BNull, BTag (Tag "in"), BListItem [ BNum 1.25, BBool false ] ]
      ]
    aliasBlocks = [ BInt 3, BTag (Tag "ok") ]
    s1 = renderAll blocks
    s2 = renderAliasedFallback aliasBlocks
    s3 = renderStringIntoNonSink blocks 8
  in
    printLine (concat3 s1 "\\n" s2 "\\n" s3)

foreign import concat3 :: String -> String -> String -> String -> String -> String
`);

  writeFileSync(join(dir, 'src/Main.rs'), `pub fn printLine(s: &str) { println!("{}", s); }
pub fn negZero() -> f64 { -0.0 }
pub fn nanVal() -> f64 { f64::NAN }
pub fn posInf() -> f64 { f64::INFINITY }
pub fn negInf() -> f64 { f64::NEG_INFINITY }
pub fn concat3(a: &str, b: &str, c: &str, d: &str, e: &str) -> String {
    format!("{}{}{}{}{}", a, b, c, d, e)
}
`);
}

test('ST worker borrowed ADT fast path vs __eff_rb owned fallback across types and modes', () => {
  const dir = mkdtempSync(join(tmpdir(), 'purust-st-worker-adt-fallback-'));
  try {
    writeFixture(dir);
    const expected = [
      'i:42|n:-0.0|n:NaN|n:Inf|n:-Inf|b:true|t:v1|r:alpha/2.5/false/7|<li>hi!</li>|<li>i:9</li>|[t:in|<li>n:1.25|b:false</li>]',
      'i:3;t:ok;',
      '<r(alpha)>',
    ].join('\n');

    const variants = [
      { name: 'release', extraFlags: [], dev: false },
      { name: 'dev', extraFlags: ['--dev'], dev: true },
      { name: 'threaded-release', extraFlags: ['--threaded'], dev: false },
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
        {
          cwd: dir,
          encoding: 'utf8',
          timeout: 240000,
          env: { ...process.env, PURUST_JS: '1', CARGO_BUILD_JOBS: '2', RAYON_NUM_THREADS: '2' },
        }
      );
      assert.equal(
        build.status,
        0,
        `[${v.name}] build failed:\nSTDOUT:\n${build.stdout}\nSTDERR:\n${build.stderr}`
      );

      if (!v.dev) {
        const writerRs = readFileSync(join(outDir, 'purust_output/Purs_Writer/src/lib.rs'), 'utf8');
        assert.match(
          writerRs,
          /Writer_renderBlock__st</,
          `[${v.name}] renderBlock should emit __st worker taking borrowed &Block`
        );
        assert.match(
          writerRs,
          /Writer_renderBlock__eff_rb</,
          `[${v.name}] renderBlock should also emit __eff_rb fallback`
        );
      }

      const run = spawnSync(binPath, [], { cwd: dir, encoding: 'utf8', timeout: 30000 });
      assert.equal(run.status, 0, `[${v.name}] binary failed:\n${run.stderr}`);
      assert.equal(run.stdout.trimEnd(), expected, `[${v.name}] output mismatch`);
    }
  } finally {
    rmSync(dir, { recursive: true, force: true });
  }
});
