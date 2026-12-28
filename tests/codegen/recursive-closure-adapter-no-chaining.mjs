// Regression test for recursive higher-order typeclass methods (e.g. List Bind)
// and mutually-recursive monomorphic/polymorphic helpers across Int, Number
// (including NaN, -0.0, +/-Inf), String, Boolean, Record, ADT, and newtype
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

test('recursive dictionary Bind and mutual recursion stay O(n) with zero closure chaining across types in Rc and Arc', () => {
  const dir = mkdtempSync(join(tmpdir(), 'purust-bind-no-chain-'));
  try {
    mkdirSync(join(dir, 'src/Record'), { recursive: true });

    writeFileSync(join(dir, 'src/Effect.purs'), `module Effect (Effect) where
foreign import data Effect :: Type -> Type
`);

    writeFileSync(join(dir, 'src/Record/Unsafe.purs'), `module Record.Unsafe (unsafeGet) where
foreign import unsafeGet :: forall r a. String -> Record r -> a
`);

    writeFileSync(join(dir, 'src/Record/Unsafe.rs'), `pub fn Record_Unsafe_unsafeGet(k: crate::UnknownType, r: crate::UnknownType) -> crate::UnknownType {
    r.__purust_get_field(k.unwrap_string_ref()).unwrap()
}
`);

    writeFileSync(join(dir, 'src/Main.purs'), `module Main where
import Effect (Effect)
import Record.Unsafe as RU

foreign import addInt :: Int -> Int -> Int
foreign import subInt :: Int -> Int -> Int
foreign import addNum :: Number -> Number -> Number
foreign import appendStr :: String -> String -> String
foreign import showInt :: Int -> String
foreign import showNumBits :: Number -> String
foreign import printLine :: String -> Effect Unit
foreign import seqEff :: Effect Unit -> Effect Unit -> Effect Unit
foreign import nanVal :: Number
foreign import negZeroVal :: Number
foreign import posInfVal :: Number
foreign import negInfVal :: Number

infixr 5 appendStr as <>

data List a = Nil | Cons a (List a)

appendList :: forall a. List a -> List a -> List a
appendList Nil ys = ys
appendList (Cons x xs) ys = Cons x (appendList xs ys)

class Bind m where
  bind :: forall a b. m a -> (a -> m b) -> m b

instance bindList :: Bind List where
  bind Nil _ = Nil
  bind (Cons x xs) f = appendList (f x) (bind xs f)

-- Mutually recursive monomorphic helper + dictionary instance
data List2 a = Nil2 | Cons2 a (List2 a)

appendList2 :: forall a. List2 a -> List2 a -> List2 a
appendList2 Nil2 ys = ys
appendList2 (Cons2 x xs) ys = Cons2 x (appendList2 xs ys)

myBind2 :: forall a b. List2 a -> (a -> List2 b) -> List2 b
myBind2 Nil2 _ = Nil2
myBind2 (Cons2 x xs) f = appendList2 (f x) (bind xs f)

instance bindList2 :: Bind List2 where
  bind = myBind2

newtype Tag = Tag Int
data Payload = PLeaf Int | PPair String Boolean

mkList :: Int -> List Int
mkList n = go n Nil
  where
  go 0 acc = acc
  go k acc = go (subInt k 1) (Cons k acc)

mkList2 :: Int -> List2 Int
mkList2 n = go n Nil2
  where
  go 0 acc = acc
  go k acc = go (subInt k 1) (Cons2 k acc)

sumList :: List Int -> Int
sumList = go 0
  where
  go acc Nil = acc
  go acc (Cons x xs) = go (addInt acc x) xs

sumList2 :: List2 Int -> Int
sumList2 = go 0
  where
  go acc Nil2 = acc
  go acc (Cons2 x xs) = go (addInt acc x) xs

joinNumBits :: List Number -> String
joinNumBits Nil = ""
joinNumBits (Cons x xs) = showNumBits x <> "," <> joinNumBits xs

joinStrs :: List String -> String
joinStrs Nil = ""
joinStrs (Cons x xs) = x <> "|" <> joinStrs xs

countTrue :: List Boolean -> Int
countTrue Nil = 0
countTrue (Cons true xs) = addInt 1 (countTrue xs)
countTrue (Cons false xs) = countTrue xs

sumRecords :: List { k :: Int, flag :: Boolean } -> Int
sumRecords Nil = 0
sumRecords (Cons r xs) = addInt (if r.flag then r.k else 0) (sumRecords xs)

sumPayloads :: List Payload -> Int
sumPayloads Nil = 0
sumPayloads (Cons (PLeaf v) xs) = addInt v (sumPayloads xs)
sumPayloads (Cons (PPair _ b) xs) = addInt (if b then 10 else 1) (sumPayloads xs)

sumTags :: List Tag -> Int
sumTags Nil = 0
sumTags (Cons (Tag v) xs) = addInt v (sumTags xs)

-- Top-level CAF holding an adapted closure inside a dictionary/record stored
-- in thread-local module_values::Cell so TLS teardown exercises Guard::drop
-- after __purust_func_adapters::TABLE destruction.
newtype BoxFn = BoxFn (Int -> Int)

mkBoxFn :: Int -> BoxFn
mkBoxFn k = BoxFn (\\x -> addInt x k)

cafBoxDict :: { apply :: Int -> Int }
cafBoxDict =
  let BoxFn f = mkBoxFn 10
  in { apply: f }

main :: Effect Unit
main =
  let
    -- Large N=12000 tests O(n) scaling (O(n^2) took >1s at 12k)
    i1 = sumList (bind (mkList 12000) (\\x -> Cons x Nil))
    i2 = sumList2 (bind (mkList2 12000) (\\x -> Cons2 x Nil2))
    cafV = cafBoxDict.apply 32
    -- Multi-type coverage: Number (NaN, -0.0, +/-Inf), String, Boolean, Record, ADT, newtype
    nums = Cons nanVal (Cons negZeroVal (Cons posInfVal (Cons negInfVal Nil)))
    numOut = joinNumBits (bind nums (\\x -> Cons x Nil))
    strs = bind (Cons "a" (Cons "bc" Nil)) (\\s -> Cons (s <> "!") Nil)
    bools = bind (Cons true (Cons false (Cons true Nil))) (\\b -> Cons b Nil)
    recs = bind (Cons { k: 3, flag: true } (Cons { k: 5, flag: false } (Cons { k: 7, flag: true } Nil))) (\\r -> Cons r Nil)
    adts = bind (Cons (PLeaf 4) (Cons (PPair "x" true) (Cons (PPair "y" false) Nil))) (\\p -> Cons p Nil)
    tags = bind (Cons (Tag 2) (Cons (Tag 9) Nil)) (\\(Tag t) -> Cons (Tag (addInt t 1)) Nil)
    summary = showInt i1
      <> ";" <> showInt i2
      <> ";" <> numOut
      <> ";" <> joinStrs strs
      <> ";" <> showInt (countTrue bools)
      <> ";" <> showInt (sumRecords recs)
      <> ";" <> showInt (sumPayloads adts)
      <> ";" <> showInt (sumTags tags)
      <> ";" <> showInt cafV
  in seqEff (printLine summary) (printLine "ok")
`);

    writeFileSync(join(dir, 'src/Main.rs'), `pub fn addInt(a: i64, b: i64) -> i64 { a.wrapping_add(b) }
pub fn subInt(a: i64, b: i64) -> i64 { a.wrapping_sub(b) }
pub fn addNum(a: f64, b: f64) -> f64 { a + b }
pub fn appendStr(a: &str, b: &str) -> String { format!("{}{}", a, b) }
pub fn showInt(n: i64) -> String { n.to_string() }
pub fn showNumBits(n: f64) -> String {
    if n.is_nan() { "NaN".to_string() }
    else { format!("{:016x}", n.to_bits()) }
}
pub fn printLine(s: &str) { println!("{}", s); }
pub fn seqEff(a: impl Fn() -> (), b: impl Fn() -> ()) { a(); b(); }
pub fn nanVal() -> f64 { f64::NAN }
pub fn negZeroVal() -> f64 { -0.0_f64 }
pub fn posInfVal() -> f64 { f64::INFINITY }
pub fn negInfVal() -> f64 { f64::NEG_INFINITY }
`);

    const env = { ...process.env, PURUST_JS: '1' };
    const sources = [
      join(dir, 'src/Effect.purs'),
      join(dir, 'src/Record/Unsafe.purs'),
      join(dir, 'src/Main.purs'),
    ];
    const sourceFlags = sources.flatMap(s => ['--sources', s]);
    const expectedLine1 = [
      '72006000',
      '72006000',
      'NaN,8000000000000000,7ff0000000000000,fff0000000000000,',
      'a!|bc!|',
      '2',
      '10',
      '15',
      '13',
      '42',
    ].join(';');

    for (const threaded of [false, true]) {
      const tag = threaded ? 'arc' : 'rc';
      const outDir = join(dir, `out-${tag}`);
      const binPath = join(dir, `app-${tag}`);
      const args = [
        ...(threaded ? ['--threaded'] : []),
        ...sourceFlags,
        '--out', outDir,
        '--main', 'Main',
        '--bin', binPath,
      ];
      const build = spawnSync(launcher, args, { cwd: dir, env, encoding: 'utf8', timeout: 180_000 });
      assert.equal(build.status, 0, `purust build (${tag}) failed:\n${build.stdout}\n${build.stderr}`);

      // Structural check: Main_bindList must forward callback directly without wrapping it.
      const mainRs = readFileSync(join(outDir, 'Purs_Main/src/lib.rs'), 'utf8');
      const bindIdx = mainRs.indexOf('pub fn Main_bindList(');
      assert.ok(bindIdx >= 0, `Main_bindList missing in ${tag} output`);
      const bindBody = mainRs.slice(bindIdx, mainRs.indexOf('\n}\n', bindIdx) + 3);
      assert.ok(!bindBody.includes('::adapted('), `Main_bindList (${tag}) must not wrap callback:\n${bindBody}`);
      assert.ok(!bindBody.includes('Func1::Shared('), `Main_bindList (${tag}) must not allocate Func1::Shared:\n${bindBody}`);

      const t0 = performance.now();
      const exec = spawnSync(binPath, [], { cwd: dir, encoding: 'utf8', timeout: 30_000 });
      const elapsedMs = performance.now() - t0;
      assert.equal(exec.status, 0, `app (${tag}) failed:\n${exec.stdout}\n${exec.stderr}`);
      assert.equal(exec.stdout.trim(), `${expectedLine1}\nok`, `unexpected output in ${tag}`);
      assert.ok(elapsedMs < 3000, `expected linear execution (<3000ms) in ${tag}, got ${elapsedMs.toFixed(1)}ms`);
    }
  } finally {
    rmSync(dir, { recursive: true, force: true });
  }
});
