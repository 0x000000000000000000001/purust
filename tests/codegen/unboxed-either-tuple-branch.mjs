// Multi-type regression test (Rc + Arc/--threaded) for `UnboxedEitherTuple` and
// `UnboxedRightTupleUnpacked` branch unpacking (`Branch.purs`), zero-clone
// `Array.length` / array indexing / string comparison / string append on
// unpacked right tuples, re-boxing via `boxUnboxedRet` / `convertUnboxedRet`,
// `EffectDefer` / `EffectBind` guards in `onlyRtUses`, and multi-use cloning
// across Int, Number (including NaN, -0.0, +Infinity, -Infinity), String,
// Boolean, Record, ADT, Array, and newtype payloads.
import assert from 'node:assert/strict';
import test from 'node:test';
import { mkdirSync, mkdtempSync, readFileSync, rmSync, writeFileSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { spawnSync } from 'node:child_process';
import { fileURLToPath } from 'node:url';
import { empty as emptyMap, fromFoldable as mapFromFoldable } from '../../output/Data.Map/index.js';
import { empty as emptySet, singleton as singletonSet } from '../../output/Data.Set/index.js';
import { foldableArray } from '../../output/Data.Foldable/index.js';
import { ordString } from '../../output/Data.Ord/index.js';
import { Just, Nothing } from '../../output/Data.Maybe/index.js';
import { Tuple } from '../../output/Data.Tuple/index.js';
import { Any, Int, Qualified, String as Str } from '../../output/PureScript.Backend.Optimizer.CoreFn/index.js';
import { Accessor, GetCtorField, Local } from '../../output/PureScript.Backend.Optimizer.Syntax/index.js';
import { UnboxedEitherTuple, UnboxedRightTupleUnpacked } from '../../output/Purust.CodeGen.Types/index.js';
import { boxUnboxedRet, unboxedVarRustIdent } from '../../output/Purust.CodeGen.TypeRepr.UnboxedRet/index.js';
import { unboxedVarRefValExpr, unboxedVarStrRefExpr } from '../../output/Purust.CodeGen.Ir.UnboxedVars/index.js';
import { convertUnboxedRet, matchUnboxedVarField, matchUnboxedVarTagTest } from '../../output/Purust.CodeGen.Loop.UnboxedRet/index.js';
import { emptyTypedRecordLayouts } from '../../output/Purust.Analysis.RecordLayouts/index.js';

const root = fileURLToPath(new URL('../../', import.meta.url));
const launcher = join(root, 'bin/purust');
const htdocsPurust = join(root, '..');

function collectSources() {
  const spagoP = join(root, '.spago/p');
  return [
    join(htdocsPurust, 'purust-arrays/src/**/*.purs'),
    join(htdocsPurust, 'purust-console/src/**/*.purs'),
    join(htdocsPurust, 'purust-effect/src/**/*.purs'),
    join(htdocsPurust, 'purust-enums/src/**/*.purs'),
    join(htdocsPurust, 'purust-foldable-traversable/src/**/*.purs'),
    join(htdocsPurust, 'purust-functions/src/**/*.purs'),
    join(htdocsPurust, 'purust-integers/src/**/*.purs'),
    join(htdocsPurust, 'purust-numbers/src/**/*.purs'),
    join(htdocsPurust, 'purust-partial/src/**/*.purs'),
    join(htdocsPurust, 'purust-prelude/src/**/*.purs'),
    join(htdocsPurust, 'purust-record/src/**/*.purs'),
    join(htdocsPurust, 'purust-refs/src/**/*.purs'),
    join(htdocsPurust, 'purust-st/src/**/*.purs'),
    join(htdocsPurust, 'purust-strings/src/**/*.purs'),
    join(htdocsPurust, 'purust-unfoldable/src/**/*.purs'),
    join(htdocsPurust, 'purust-unsafe-coerce/src/**/*.purs'),
    join(spagoP, 'bifunctors-6.1.0/src/**/*.purs'),
    join(spagoP, 'const-6.0.0/src/**/*.purs'),
    join(spagoP, 'contravariant-6.0.0/src/**/*.purs'),
    join(spagoP, 'control-6.0.0/src/**/*.purs'),
    join(spagoP, 'distributive-6.0.0/src/**/*.purs'),
    join(spagoP, 'either-6.1.0/src/**/*.purs'),
    join(spagoP, 'exists-6.0.0/src/**/*.purs'),
    join(spagoP, 'functors-5.0.0/src/**/*.purs'),
    join(spagoP, 'gen-4.0.0/src/**/*.purs'),
    join(spagoP, 'identity-6.0.0/src/**/*.purs'),
    join(spagoP, 'invariant-6.0.0/src/**/*.purs'),
    join(spagoP, 'lazy-6.0.0/src/**/*.purs'),
    join(spagoP, 'lists-7.0.0/src/**/*.purs'),
    join(spagoP, 'maybe-6.0.0/src/**/*.purs'),
    join(spagoP, 'newtype-5.0.0/src/**/*.purs'),
    join(spagoP, 'nonempty-7.0.0/src/**/*.purs'),
    join(spagoP, 'orders-6.0.0/src/**/*.purs'),
    join(spagoP, 'profunctor-6.0.1/src/**/*.purs'),
    join(spagoP, 'safe-coerce-2.0.0/src/**/*.purs'),
    join(spagoP, 'tailrec-6.1.0/src/**/*.purs'),
    join(spagoP, 'tuples-7.0.0/src/**/*.purs'),
    join(spagoP, 'type-equality-4.0.1/src/**/*.purs'),
  ];
}

test('UnboxedEitherTuple and UnboxedRightTupleUnpacked handle Array.length, indexing, multi-use, reboxing, effects, and multi-type payloads in Rc and threaded modes', () => {
  const dir = mkdtempSync(join(tmpdir(), 'purust-either-tuple-branch-'));
  try {
    mkdirSync(join(dir, 'src'), { recursive: true });

    // Cross-module Provider returning unboxed Either e (Tuple a b) companions
    // (mirrors PureScript.CST.Parser.Monad.runParser -> PureScript.CST.parseModule).
    writeFileSync(join(dir, 'src/Provider.purs'), `module Provider
  ( Payload(..)
  , Wrapped(..)
  , Meta
  , runPoly
  , parseRecovered
  , produceStrings
  , produceNumbers
  , produceMetaAdt
  , produceNested
  , produceUnusedLeft
  ) where

import Prelude
import Data.Either (Either(..))
import Data.Tuple (Tuple(..))

data Payload
  = PLeaf Int String
  | PNode Boolean Payload

newtype Wrapped = Wrapped String

type Meta =
  { label :: String
  , count :: Int
  , flag :: Boolean
  , tags :: Array String
  }

-- Polymorphic Either e (Tuple a b): mirrors PureScript.CST.Parser.Monad.runParser
-- where the unboxed tuple fields have erased \`Any\` (crate::UnknownType) repr.
-- Top-level recursion prevents cross-module inlining so Consumer calls Provider_runPoly__xunboxed.
runPoly :: forall e a b. Int -> e -> a -> b -> Either e (Tuple a b)
runPoly steps err a b
  | steps < 0 = Left err
  | steps == 0 = Right (Tuple a b)
  | otherwise = runPoly (steps - 1) err a b

parseRecovered :: Int -> Either String (Tuple String (Array String))
parseRecovered k =
  if k < 0 then Left ("bad:" <> show k)
  else if k == 0 then Right (Tuple "clean" [])
  else Right (Tuple ("ok:" <> show k) [ "e0", "e" <> show k ])

produceStrings :: Int -> Either String (Tuple String String)
produceStrings k =
  if k < 0 then Left ("err-" <> show k)
  else Right (Tuple ("alpha-" <> show k) ("beta-" <> show (k + 1)))

produceNumbers :: Int -> Number -> Number -> Either String (Tuple Number Number)
produceNumbers k x y =
  if k < 0 then Left "neg-k"
  else Right (Tuple x y)

produceMetaAdt :: Int -> Either String (Tuple Meta (Tuple Payload Wrapped))
produceMetaAdt k =
  if k < 0 then Left "meta-fail"
  else
    let
      meta = { label: "m" <> show k, count: k * 3, flag: mod k 2 == 0, tags: if k == 0 then [] else [ "t0", "t1", "t" <> show k ] }
      pay = if k == 0 then PLeaf 7 "z" else PNode true (PLeaf k "inner")
    in Right (Tuple meta (Tuple pay (Wrapped ("w:" <> show k))))

produceNested :: Int -> Either String (Tuple (Array Int) (Array String))
produceNested k =
  if k < 0 then Left "nested-err"
  else Right (Tuple [ k, k + 10, k + 20 ] [ "s" <> show k, "tail" ])

produceUnusedLeft :: Int -> Either String (Tuple Int Boolean)
produceUnusedLeft k =
  if k < 0 then Left "ignored-left"
  else Right (Tuple (k + 5) (k > 2))
`);

    // Middle Consumer module (mirrors PureScript.CST calling PureScript.CST.Parser.Monad.runParser)
    writeFileSync(join(dir, 'src/Consumer.purs'), `module Consumer
  ( Outcome(..)
  , checkPolyCst
  ) where

import Prelude
import Data.Array as A
import Data.Either (Either(..))
import Data.Tuple (Tuple(..))
import Provider (runPoly)

data Outcome a
  = Succeeded a
  | SucceededWithErrors a (Array String)
  | Failed String

-- Exact PureScript.CST.parseModule shape (polymorphic runPoly -> UnboxedEitherTuple Any Any Any)
-- with Array.length on snd (Right x), then both fst and snd used in then-branch, fst in else-branch.
checkPolyCst :: Int -> String -> String -> Array String -> Outcome String
checkPolyCst steps err val errs =
  if steps == (-999) then Failed ("sentinel:" <> err <> ":" <> val <> ":" <> show (A.length errs))
  else case runPoly steps err val errs of
    Right (Tuple parsed es) ->
      if A.length es > 0 then SucceededWithErrors parsed es
      else Succeeded parsed
    Left e -> Failed e
`);

    writeFileSync(join(dir, 'src/Main.purs'), `module Main where

import Prelude
import Consumer (Outcome(..), checkPolyCst)
import Data.Array as A
import Data.Either (Either(..))
import Data.Maybe (fromMaybe)
import Data.Number as Num
import Data.Tuple (Tuple(..), fst, snd)
import Effect (Effect)
import Effect.Console (log)
import Effect.Ref as Ref
import Provider
  ( Meta
  , Payload(..)
  , Wrapped(..)
  , parseRecovered
  , produceMetaAdt
  , produceNested
  , produceNumbers
  , produceStrings
  , produceUnusedLeft
  )

showOutcome :: Outcome String -> String
showOutcome = case _ of
  Succeeded a -> "Ok:" <> a
  SucceededWithErrors a errs -> "Warn:" <> a <> ":" <> show (A.length errs) <> ":" <> fromMaybe "-" (A.index errs 0)
  Failed e -> "Fail:" <> e

-- 2. Concrete UnboxedEitherTuple with Array.length, Array.index, and multi-use of non-Copy String + Array
checkConcreteRecovered :: Int -> String
checkConcreteRecovered k =
  case parseRecovered k of
    Right (Tuple v es) ->
      let
        n = A.length es
        headErr = fromMaybe "none" (A.index es 0)
      in
        if n > 0 then v <> "|" <> show n <> "|" <> headErr <> "|" <> v <> "|" <> show (A.length es)
        else v <> "|empty|" <> v
    Left err -> "L:" <> err

-- 3. Non-Copy String multi-use: string append, ==, compare (FusedOptEmit ordStringImpl), show
checkStrings :: Int -> String
checkStrings k =
  case produceStrings k of
    Right (Tuple a b) ->
      let
        eqFlag = a == b
        ordTag = case compare a b of
          LT -> "LT"
          EQ -> "EQ"
          GT -> "GT"
        ordRev = case compare b a of
          LT -> "LT"
          EQ -> "EQ"
          GT -> "GT"
      in a <> "/" <> b <> "/" <> a <> "/" <> show eqFlag <> "/" <> ordTag <> "/" <> ordRev <> "/" <> show a
    Left e -> "LS:" <> e

-- 4. IEEE-754 Number edge cases: NaN, -0.0, +Infinity, -Infinity, binary fractions
describeNum :: Number -> String
describeNum x
  | Num.isNaN x = "NaN"
  | x == Num.infinity = "+Inf"
  | x == (-Num.infinity) = "-Inf"
  | x == 0.0 && (1.0 / x) < 0.0 = "-0.0"
  | x == 0.0 = "+0.0"
  | otherwise = show x

checkNumbers :: Int -> Number -> Number -> String
checkNumbers k x y =
  case produceNumbers k x y of
    Right (Tuple a b) ->
      describeNum a <> "," <> describeNum b <> "," <> describeNum (a + b) <> "," <> show (a == b)
    Left e -> "LN:" <> e

-- 5. Record + ADT + newtype + Array inside Right (Tuple ...) with multiple field reads
describePayload :: Payload -> String
describePayload = case _ of
  PLeaf n s -> "Leaf(" <> show n <> "," <> s <> ")"
  PNode b inner -> "Node(" <> show b <> "," <> describePayload inner <> ")"

checkMetaAdt :: Int -> String
checkMetaAdt k =
  case produceMetaAdt k of
    Right (Tuple m (Tuple p (Wrapped w))) ->
      let
        tagCount = A.length m.tags
        firstTag = fromMaybe "empty" (A.index m.tags 0)
      in
        m.label <> ":" <> show m.count <> ":" <> show m.flag <> ":" <> show tagCount <> ":" <> firstTag <> ":" <> describePayload p <> ":" <> w <> ":" <> m.label
    Left e -> "LM:" <> e

-- 6. Re-boxing / forwarding: returning the whole Either or the inner Tuple from a branch
--    (exercises boxUnboxedRet / convertUnboxedRet / matchUnboxedVarField "right" on unpacked & packed vars)
forwardOrRebuild :: Int -> Either String (Tuple String String)
forwardOrRebuild k =
  let res = produceStrings k
  in case res of
    Right (Tuple a b) ->
      if a == "alpha-2" then res
      else Right (Tuple (a <> "!") (b <> "!"))
    Left _ -> res

extractRightTuple :: Int -> Tuple (Array Int) (Array String)
extractRightTuple k =
  case produceNested k of
    Right t ->
      if A.length (fst t) > 0 && A.length (snd t) > 0 then t
      else Tuple [] []
    Left _ -> Tuple [] []

-- 7. Unused Left payload (shrinkUnusedLeft -> UnboxedEitherTuple Unit Int Boolean)
checkUnusedLeft :: Int -> String
checkUnusedLeft k =
  case produceUnusedLeft k of
    Right (Tuple n b) -> show (n + n) <> ":" <> show b <> ":" <> show (if b then n * 2 else n - 1)
    Left _ -> "fallback"

-- 8. Effect block + deferred Effect closure referencing Right (Tuple ...) fields
--    (exercises EffectDefer and EffectBind guards in Branch.onlyRtUses and disjointTupleMoveVars)
checkEffectRight :: Ref.Ref String -> Int -> Effect String
checkEffectRight ref k = do
  let res = produceStrings k
  case res of
    Right (Tuple a b) -> do
      let action = Ref.write (a <> "+" <> b) ref
      action
      cur <- Ref.read ref
      pure (cur <> "|" <> a <> "|" <> b)
    Left e -> do
      Ref.write ("err:" <> e) ref
      Ref.read ref

-- 9. Nested array indexing + length on both tuple elements
checkNestedArrays :: Int -> String
checkNestedArrays k =
  case produceNested k of
    Right (Tuple ints strs) ->
      let
        li = A.length ints
        ls = A.length strs
        i1 = fromMaybe (-1) (A.index ints 1)
        s0 = fromMaybe "?" (A.index strs 0)
        s1 = fromMaybe "?" (A.index strs 1)
      in show li <> ":" <> show ls <> ":" <> show i1 <> ":" <> s0 <> ":" <> s1
    Left e -> "LNA:" <> e

main :: Effect Unit
main = do
  log ("poly0=" <> showOutcome (checkPolyCst 2 "e" "mod0" []))
  log ("poly1=" <> showOutcome (checkPolyCst 3 "e" "mod1" [ "w1", "w2" ]))
  log ("polyL=" <> showOutcome (checkPolyCst (-1) "boom" "modX" [ "w" ]))
  log ("conc0=" <> checkConcreteRecovered 0)
  log ("conc2=" <> checkConcreteRecovered 2)
  log ("concL=" <> checkConcreteRecovered (-1))
  log ("str1=" <> checkStrings 1)
  log ("strL=" <> checkStrings (-3))
  log ("numFrac=" <> checkNumbers 1 0.5 (-1.25))
  log ("numNegZero=" <> checkNumbers 1 (-0.0) (-0.0))
  log ("numNaN=" <> checkNumbers 1 Num.nan 1.0)
  log ("numInf=" <> checkNumbers 1 Num.infinity (-Num.infinity))
  log ("numL=" <> checkNumbers (-1) 1.0 2.0)
  log ("meta0=" <> checkMetaAdt 0)
  log ("meta2=" <> checkMetaAdt 2)
  log ("metaL=" <> checkMetaAdt (-1))
  log ("fwd2=" <> case forwardOrRebuild 2 of
    Right (Tuple a b) -> a <> "," <> b
    Left e -> "L:" <> e)
  log ("fwd3=" <> case forwardOrRebuild 3 of
    Right (Tuple a b) -> a <> "," <> b
    Left e -> "L:" <> e)
  log ("fwdL=" <> case forwardOrRebuild (-2) of
    Right (Tuple a b) -> a <> "," <> b
    Left e -> "L:" <> e)
  let Tuple ni ns = extractRightTuple 4
  log ("ext=" <> show (A.length ni) <> ":" <> show (fromMaybe 0 (A.index ni 2)) <> ":" <> fromMaybe "" (A.index ns 0))
  log ("ul1=" <> checkUnusedLeft 1)
  log ("ul4=" <> checkUnusedLeft 4)
  log ("ulL=" <> checkUnusedLeft (-1))
  ref <- Ref.new ""
  ef1 <- checkEffectRight ref 7
  efL <- checkEffectRight ref (-5)
  log ("eff=" <> ef1 <> ";" <> efL)
  log ("arr=" <> checkNestedArrays 3 <> ";" <> checkNestedArrays (-1))
`);

    const sources = collectSources();
    const expected = [
      'poly0=Ok:mod0',
      'poly1=Warn:mod1:2:w1',
      'polyL=Fail:boom',
      'conc0=clean|empty|clean',
      'conc2=ok:2|2|e0|ok:2|2',
      'concL=L:bad:-1',
      'str1=alpha-1/beta-2/alpha-1/false/LT/GT/"alpha-1"',
      'strL=LS:err--3',
      'numFrac=0.5,-1.25,-0.75,false',
      'numNegZero=-0.0,-0.0,-0.0,true',
      'numNaN=NaN,1.0,NaN,false',
      'numInf=+Inf,-Inf,NaN,false',
      'numL=LN:neg-k',
      'meta0=m0:0:true:0:empty:Leaf(7,z):w:0:m0',
      'meta2=m2:6:true:3:t0:Node(true,Leaf(2,inner)):w:2:m2',
      'metaL=LM:meta-fail',
      'fwd2=alpha-2,beta-3',
      'fwd3=alpha-3!,beta-4!',
      'fwdL=L:err--2',
      'ext=3:24:s4',
      'ul1=12:false:5',
      'ul4=18:true:18',
      'ulL=fallback',
      'eff=alpha-7+beta-8|alpha-7|beta-8;err:err--5',
      'arr=3:2:13:s3:tail;LNA:nested-err',
    ].join('\n');

    for (const mode of ['rc', 'threaded']) {
      const outDir = join(dir, `out-${mode}`);
      const binPath = join(dir, `bin-${mode}`);
      const args = [
        '--release',
        '--no-gpu',
        '--no-auto-par',
        ...(mode === 'threaded' ? ['--threaded'] : []),
        '--main', 'Main',
        '--output', outDir,
        '-o', binPath,
        '--sources', join(dir, 'src/**/*.purs'),
        ...sources.flatMap((s) => ['--sources', s]),
      ];
      const build = spawnSync(launcher, args, {
        cwd: dir,
        encoding: 'utf8',
        env: { ...process.env, PURUST_JS: process.env.PURUST_JS ?? '1', CARGO_BUILD_JOBS: '2', GOMAXPROCS: '2', RAYON_NUM_THREADS: '2' },
      });
      assert.equal(build.status, 0, `${mode} build failed:\n${build.stdout}\n${build.stderr}`);

      const mainRs = readFileSync(join(outDir, 'purust_output/Purs_Main/src/lib.rs'), 'utf8');
      const consumerRs = readFileSync(join(outDir, 'purust_output/Purs_Consumer/src/lib.rs'), 'utf8');
      assert.ok(mainRs.includes('__purust_ut_'), `${mode}: expected __purust_ut_ unpacked right tuple in Main`);

      // Verify Consumer_checkPolyCst calls Provider_runPoly__xunboxed and uses
      // zero-clone (&__purust_ut_...).array_len() rather than reboxing Either::Right
      const polyMatch = /(?:pub )?fn Consumer_checkPolyCst\w*\(/.exec(consumerRs);
      assert.ok(polyMatch, `${mode}: missing Consumer_checkPolyCst in:\n${consumerRs}`);
      const polyStart = polyMatch.index;
      const polyEnd = consumerRs.indexOf('\n}\n', polyStart);
      const polyBody = consumerRs.slice(polyStart, polyEnd > polyStart ? polyEnd : undefined);
      assert.ok(polyBody.includes('Provider_runPoly__xunboxed('), `${mode}: expected Provider_runPoly__xunboxed call in Consumer_checkPolyCst:\n${polyBody}`);
      assert.ok(polyBody.includes('__purust_ut_'), `${mode}: expected __purust_ut_ in Consumer_checkPolyCst:\n${polyBody}`);
      assert.ok(polyBody.includes('.array_len()'), `${mode}: expected direct .array_len() in Consumer_checkPolyCst:\n${polyBody}`);
      assert.ok(!polyBody.includes('Either::Right('), `${mode}: Consumer_checkPolyCst must not rebox Either::Right for Array.length:\n${polyBody}`);

      const run = spawnSync(binPath, [], { cwd: dir, encoding: 'utf8' });
      assert.equal(run.status, 0, `${mode} execution failed:\n${run.stdout}\n${run.stderr}`);
      assert.equal(run.stdout.trim(), expected, `${mode} runtime mismatch:\n${run.stdout}`);
    }
  } finally {
    rmSync(dir, { recursive: true, force: true });
  }
});

test('UnboxedRightTupleUnpacked IR helpers target tupVar for reboxing, conversion, tag tests, and field borrows', () => {
  const unpackedAny = new UnboxedRightTupleUnpacked('__purust_ut_x', Any.value, Any.value);
  const unpackedStrInt = new UnboxedRightTupleUnpacked('__purust_ut_s', Str.value, Int.value);
  const eitherTupAny = new UnboxedEitherTuple(Any.value, Any.value, Any.value);
  const eitherTupStrInt = new UnboxedEitherTuple(Str.value, Str.value, Int.value);

  assert.equal(unboxedVarRustIdent('x')(unpackedAny), '__purust_ut_x');
  assert.equal(unboxedVarRustIdent('x')(eitherTupAny), 'x');

  // boxUnboxedRet destructures the supplied tuple ident (tupVar), never the moved Result var
  const boxed = boxUnboxedRet(emptyTypedRecordLayouts)(emptyMap)(emptySet)(emptyMap)('Main')(unpackedAny)('__purust_ut_x.clone()');
  assert.ok(boxed.includes('let (__ub_0, __ub_1) = __purust_ut_x.clone();'), boxed);
  assert.ok(boxed.includes('Either::Right('), boxed);

  // convertUnboxedRet from UnboxedRightTupleUnpacked to UnboxedEitherTuple wraps into Result::Ok
  const conv = convertUnboxedRet(emptyTypedRecordLayouts)(emptyMap)(emptySet)(emptyMap)('Main')(unpackedAny)(eitherTupAny)('__purust_ut_x');
  assert.ok(conv.includes('std::result::Result::Ok('), conv);
  assert.ok(conv.includes('__purust_ut_x'), conv);

  const uvMap = mapFromFoldable(ordString)(foldableArray)([
    new Tuple('x', unpackedAny),
    new Tuple('s', unpackedStrInt),
    new Tuple('e', eitherTupStrInt),
  ]);

  // Tag tests on UnboxedRightTupleUnpacked fold to static booleans
  const locX = new Local(new Just('x'), 0);
  const locS = new Local(new Just('s'), 1);
  const locE = new Local(new Just('e'), 2);
  assert.deepEqual(matchUnboxedVarTagTest(uvMap)('Data_Either')('Right')(locX), new Just('true'));
  assert.deepEqual(matchUnboxedVarTagTest(uvMap)('Data_Either')('Left')(locX), new Just('false'));

  const q = (m, n) => new Qualified(new Just(m), n);
  const rightOf = (e) => new Accessor(e, new GetCtorField(q('Data.Either', 'Right'), 'SumType', 'Either', 'Right', 'value0', 0));
  const tupleSlot = (idx, e) => new Accessor(e, new GetCtorField(q('Data.Tuple', 'Tuple'), 'ProductType', 'Tuple', 'Tuple', 'value' + idx, idx));

  // matchUnboxedVarField on Right x emits directly from __purust_ut_x without referencing moved x
  const rightDead = matchUnboxedVarField(emptyMap)(emptySet)('Main')(emptyMap)(uvMap)(emptySet)(rightOf(locX));
  assert.ok(rightDead instanceof Just && rightDead.value0.includes('__purust_ut_x') && !rightDead.value0.includes('match x'), String(rightDead));
  const rightAlive = matchUnboxedVarField(emptyMap)(emptySet)('Main')(emptyMap)(uvMap)(singletonSet('x'))(rightOf(locX));
  assert.ok(rightAlive instanceof Just && rightAlive.value0.includes('__purust_ut_x.0.clone()') && rightAlive.value0.includes('__purust_ut_x.1.clone()'), String(rightAlive));

  // unboxedVarRefValExpr borrows (&__purust_ut_x.1) with zero clones
  const refVal = unboxedVarRefValExpr(emptySet)('Main')(uvMap)(tupleSlot(1, rightOf(locX)));
  assert.ok(refVal instanceof Just && refVal.value0.refExpr === '(&__purust_ut_x.1)', String(refVal));

  // unboxedVarStrRefExpr borrows &str from both UnboxedRightTupleUnpacked and UnboxedEitherTuple
  const strUnpacked = unboxedVarStrRefExpr(emptySet)('Main')(uvMap)(tupleSlot(0, rightOf(locS)));
  assert.ok(strUnpacked instanceof Just && strUnpacked.value0.strRef === '(__purust_ut_s).0.as_str()', String(strUnpacked));
  const strPacked = unboxedVarStrRefExpr(emptySet)('Main')(uvMap)(tupleSlot(0, rightOf(locE)));
  assert.ok(strPacked instanceof Just && strPacked.value0.strRef.includes('std::result::Result::Ok((ref __f, _)) => __f.as_str()'), String(strPacked));
});
