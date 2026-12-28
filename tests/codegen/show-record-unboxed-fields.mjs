// Multi-type regression test for `Data.Show.showRecord` on closed records
// containing unboxed fields (`FieldValueEnum`, custom-`Show` `newtype` over
// `Int`/`Boolean`, nested closed `Record` (`FieldRecord`), primitive `Int`,
// `Number` including `-0.0`/`NaN`/`±Inf`, `Boolean`, `Char`, `String`, and
// boxed ADTs), plus record updates, in Release (`Rc`), `--dev`, and `--threaded`
// (`Arc`) modes. Ensures `Cow::Owned` emitted for unboxed fields with non-prim
// `Show` instances carries an explicit `Cow<'_, crate::UnknownType>` annotation
// so `rustc` never rejects `.into_owned()` with E0282.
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
  mkdirSync(join(dir, 'src/Type'), { recursive: true });

  writeFileSync(join(dir, 'src/Effect.purs'), `module Effect (Effect) where
foreign import data Effect :: Type -> Type
`);

  writeFileSync(join(dir, 'src/Data/Unit.purs'), `module Data.Unit (Unit, unit) where
foreign import data Unit :: Type
foreign import unit :: Unit
`);
  writeFileSync(join(dir, 'src/Data/Unit.rs'), `pub fn Data_Unit_unit() -> () { () }
`);

  writeFileSync(join(dir, 'src/Data/Semigroup.purs'), `module Data.Semigroup (class Semigroup, append, (<>)) where
class Semigroup a where
  append :: a -> a -> a
infixr 5 append as <>
instance semigroupString :: Semigroup String where
  append = concatString
foreign import concatString :: String -> String -> String
`);
  writeFileSync(join(dir, 'src/Data/Semigroup.rs'), `pub fn concatString(a: &str, b: &str) -> String {
    let mut s = String::with_capacity(a.len() + b.len());
    s.push_str(a);
    s.push_str(b);
    s
}
`);

  writeFileSync(join(dir, 'src/Type/Proxy.purs'), `module Type.Proxy (Proxy(..)) where
data Proxy :: forall k. k -> Type
data Proxy a = Proxy
`);

  writeFileSync(join(dir, 'src/Data/Symbol.purs'), `module Data.Symbol (class IsSymbol, reflectSymbol) where
import Prim.Symbol as Prim
import Type.Proxy (Proxy)
class IsSymbol :: Symbol -> Constraint
class IsSymbol sym where
  reflectSymbol :: Proxy sym -> String
`);

  writeFileSync(join(dir, 'src/Record/Unsafe.purs'), `module Record.Unsafe (unsafeGet) where
foreign import unsafeGet :: forall r a. String -> Record r -> a
`);
  writeFileSync(join(dir, 'src/Record/Unsafe.rs'), `pub fn Record_Unsafe_unsafeGet(k: purust_core::PursString, r: crate::UnknownType) -> crate::UnknownType {
    r.__purust_get_field(k.as_str()).unwrap()
}
`);

  writeFileSync(join(dir, 'src/Data/Show.purs'), `module Data.Show
  ( class Show
  , show
  , class ShowRecordFields
  , showRecordFields
  ) where

import Data.Semigroup ((<>))
import Data.Symbol (class IsSymbol, reflectSymbol)
import Prim.Row (class Nub)
import Prim.RowList as RL
import Record.Unsafe (unsafeGet)
import Type.Proxy (Proxy(..))

class Show a where
  show :: a -> String

instance showBoolean :: Show Boolean where
  show true = "true"
  show false = "false"

instance showInt :: Show Int where
  show = showIntImpl

instance showNumber :: Show Number where
  show = showNumberImpl

instance showChar :: Show Char where
  show = showCharImpl

instance showString :: Show String where
  show = showStringImpl

instance showRecord ::
  ( Nub rs rs
  , RL.RowToList rs ls
  , ShowRecordFields ls rs
  ) =>
  Show (Record rs) where
  show record = "{" <> showRecordFields (Proxy :: Proxy ls) record <> "}"

class ShowRecordFields :: RL.RowList Type -> Row Type -> Constraint
class ShowRecordFields rowlist row where
  showRecordFields :: Proxy rowlist -> Record row -> String

instance showRecordFieldsNil :: ShowRecordFields RL.Nil row where
  showRecordFields _ _ = ""
else
instance showRecordFieldsConsNil ::
  ( IsSymbol key
  , Show focus
  ) =>
  ShowRecordFields (RL.Cons key focus RL.Nil) row where
  showRecordFields _ record = " " <> key <> ": " <> show focus <> " "
    where
    key = reflectSymbol (Proxy :: Proxy key)
    focus = unsafeGet key record :: focus
else
instance showRecordFieldsCons ::
  ( IsSymbol key
  , ShowRecordFields rowlistTail row
  , Show focus
  ) =>
  ShowRecordFields (RL.Cons key focus rowlistTail) row where
  showRecordFields _ record = " " <> key <> ": " <> show focus <> "," <> tail
    where
    key = reflectSymbol (Proxy :: Proxy key)
    focus = unsafeGet key record :: focus
    tail = showRecordFields (Proxy :: Proxy rowlistTail) record

foreign import showIntImpl :: Int -> String
foreign import showNumberImpl :: Number -> String
foreign import showCharImpl :: Char -> String
foreign import showStringImpl :: String -> String
`);
  writeFileSync(join(dir, 'src/Data/Show.rs'), `pub fn showIntImpl(n: i64) -> String {
    let mut s = String::new();
    purust_core::purust_show_int_into(&mut s, n);
    s
}
pub fn showNumberImpl(n: f64) -> String {
    let mut s = String::new();
    purust_core::purust_show_number_into(&mut s, n);
    s
}
pub fn showCharImpl(c: char) -> String {
    let mut s = String::new();
    purust_core::purust_show_char_into(&mut s, c);
    s
}
pub fn showStringImpl(v: &str) -> String {
    let mut s = String::new();
    purust_core::purust_show_string_into(&mut s, v);
    s
}
`);

  writeFileSync(join(dir, 'src/Main.purs'), `module Main (main, showCfg, showUpdated, Visibility(..), Score(..), Flag(..), Payload(..)) where

import Effect (Effect)
import Data.Unit (Unit)
import Data.Semigroup ((<>))
import Data.Show (class Show, show)

foreign import printLine :: String -> Effect Unit
foreign import negZero :: Number
foreign import nanVal :: Number
foreign import posInf :: Number

data Visibility
  = Visible
  | Hidden
  | Internal
  | Deprecated

instance showVisibility :: Show Visibility where
  show Visible = "Visible"
  show Hidden = "Hidden"
  show Internal = "Internal"
  show Deprecated = "Deprecated"

newtype Score = Score Int

instance showScore :: Show Score where
  show (Score n) = "Score(" <> show n <> ")"

newtype Flag = Flag Boolean

instance showFlag :: Show Flag where
  show (Flag b) = if b then "Flag(on)" else "Flag(off)"

data Payload
  = Empty
  | Leaf Int String

instance showPayload :: Show Payload where
  show Empty = "Empty"
  show (Leaf n s) = "Leaf(" <> show n <> "," <> s <> ")"

type Inner =
  { code :: Int
  , label :: String
  }

type Config =
  { active :: Boolean
  , flag :: Flag
  , id :: Int
  , inner :: Inner
  , name :: String
  , payload :: Payload
  , ratio :: Number
  , score :: Score
  , tag :: Char
  , vis :: Visibility
  }

type Mini =
  { mId :: Int
  , mScore :: Score
  , mVis :: Visibility
  }

showCfg :: Config -> String
showCfg cfg = show cfg

showUpdated :: Mini -> String
showUpdated m = show (m { mVis = Hidden, mId = 99 })

main :: Effect Unit
main =
  let
    base :: Config
    base =
      { active: true
      , flag: Flag true
      , id: 42
      , inner: { code: 7, label: "ok" }
      , name: "alpha"
      , payload: Leaf 3 "x"
      , ratio: 1.5
      , score: Score 99
      , tag: 'Z'
      , vis: Internal
      }
    edge :: Config
    edge =
      { active: false
      , flag: Flag false
      , id: -2147483648
      , inner: { code: 0, label: "" }
      , name: "line\\n2"
      , payload: Empty
      , ratio: negZero
      , score: Score (-1)
      , tag: 'a'
      , vis: Deprecated
      }
    infCfg :: Config
    infCfg = base { ratio = posInf, vis = Hidden }
    nanCfg :: Config
    nanCfg = base { ratio = nanVal, vis = Visible }
    mini :: Mini
    mini = { mId: 1, mVis: Visible, mScore: Score 7 }
  in
    printLine
      ( showCfg base <> "\\n"
          <> showCfg edge <> "\\n"
          <> showCfg infCfg <> "\\n"
          <> showCfg nanCfg <> "\\n"
          <> showUpdated mini
      )
`);

  writeFileSync(join(dir, 'src/Main.rs'), `pub fn printLine(s: &str) {
    println!("{}", s);
}
pub fn negZero() -> f64 { -0.0 }
pub fn nanVal() -> f64 { f64::NAN }
pub fn posInf() -> f64 { f64::INFINITY }
`);
}

test('showRecord on closed records with unboxed ValueEnum, newtype, nested record, and primitive fields compiles and runs in Release, --dev, and --threaded', () => {
  const dir = mkdtempSync(join(tmpdir(), 'purust-show-record-unboxed-'));
  try {
    writeFixture(dir);
    const expected = [
      '{ active: true, flag: Flag(on), id: 42, inner: { code: 7, label: "ok" }, name: "alpha", payload: Leaf(3,x), ratio: 1.5, score: Score(99), tag: \'Z\', vis: Internal }',
      '{ active: false, flag: Flag(off), id: -2147483648, inner: { code: 0, label: "" }, name: "line\\n2", payload: Empty, ratio: 0.0, score: Score(-1), tag: \'a\', vis: Deprecated }',
      '{ active: true, flag: Flag(on), id: 42, inner: { code: 7, label: "ok" }, name: "alpha", payload: Leaf(3,x), ratio: Infinity, score: Score(99), tag: \'Z\', vis: Hidden }',
      '{ active: true, flag: Flag(on), id: 42, inner: { code: 7, label: "ok" }, name: "alpha", payload: Leaf(3,x), ratio: NaN, score: Score(99), tag: \'Z\', vis: Visible }',
      '{ mId: 99, mScore: Score(7), mVis: Hidden }',
    ].join('\n');

    const variants = [
      { name: 'release', extraFlags: [], checkFastPath: true },
      { name: 'dev', extraFlags: ['--dev'], checkFastPath: false },
      { name: 'threaded-release', extraFlags: ['--threaded'], checkFastPath: true },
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

      if (v.checkFastPath) {
        const mainRs = readFileSync(join(outDir, 'purust_output/Purs_Main/src/lib.rs'), 'utf8');
        assert.match(
          mainRs,
          /borrow_from_value\(&/,
          `[${v.name}] expected closed-record showRecord fast path in Purs_Main.rs`
        );
        assert.match(
          mainRs,
          /let __sr_v: std::borrow::Cow<'_, crate::UnknownType> = std::borrow::Cow::Owned\(/,
          `[${v.name}] expected typed Cow<'_, crate::UnknownType>::Owned for unboxed non-prim Show fields`
        );
      }

      const run = spawnSync(binPath, [], { cwd: dir, encoding: 'utf8', timeout: 30000 });
      assert.equal(run.status, 0, `[${v.name}] binary failed:\n${run.stderr}`);
      assert.equal(run.stdout.trimEnd(), expected, `[${v.name}] showRecord output mismatch`);
    }
  } finally {
    rmSync(dir, { recursive: true, force: true });
  }
});
