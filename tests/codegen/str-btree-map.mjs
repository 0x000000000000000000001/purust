// Comprehensive multi-type regression test (Rc + Arc/--threaded) for Map::StrTree
// (__PurustStrBTree): persistent copy-on-write prefix-keyed B-tree for Data.Map String a
// and Data.Set String.
// Covers:
// - Sizes across every transition boundary: 0, 1, 11, 12, 31, 32, 33, 64, 65, 120, 121, 500, 1500
// - Shared 8-byte prefixes, embedded NUL bytes, empty string, multi-byte UTF-8 (accents, CJK, emoji)
// - Unique & shared (CoW persistent) insert, delete (down to empty, triggering borrow/merge/collapse),
//   pop, alter, map, filter/filterKeys/filterWithKey, union (left-biased, small/large/equal/ptr_eq),
//   unionWith, intersection, difference, fromFoldable (duplicates keep-last), foldl/foldr,
//   keys/values/toUnfoldable, findMin/findMax, Eq, and Data.Set String
// - Multi-type values: Int, Number (including -0.0, NaN, +Inf, -Inf), String, Boolean, Record, ADT, newtype
// - Codegen shape verification: StrTree, __PurustStrBTree, __purust_map_union_str, __purust_map_alter_opt_str
import assert from 'node:assert/strict';
import test from 'node:test';
import { mkdirSync, mkdtempSync, readFileSync, rmSync, writeFileSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { spawnSync } from 'node:child_process';
import { fileURLToPath } from 'node:url';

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
    join(htdocsPurust, 'purust-ordered-collections/src/**/*.purs'),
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

test('Map::StrTree preserves exact Ord String semantics, CoW persistence, and multi-type payloads in Rc and --threaded modes', () => {
  const dir = mkdtempSync(join(tmpdir(), 'purust-str-btree-'));
  try {
    mkdirSync(join(dir, 'src'), { recursive: true });
    writeFileSync(join(dir, 'src/Main.purs'), `module Main (main) where

import Prelude
import Data.Array as A
import Data.Foldable (foldl, foldr)
import Data.FoldableWithIndex (foldlWithIndex, foldrWithIndex)
import Data.FunctorWithIndex (mapWithIndex)
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe)
import Data.Number as Num
import Data.Set as Set
import Data.Tuple (Tuple(..), fst, snd)
import Effect (Effect)
import Effect.Console (log)

data Payload
  = PEmpty
  | PNode String Int Boolean

derive instance Eq Payload

newtype WrapPayload = WrapPayload Payload

derive instance Eq WrapPayload

type Info =
  { label :: String
  , score :: Number
  , flag :: Boolean
  , payload :: WrapPayload
  }

pad4 :: Int -> String
pad4 n
  | n < 10 = "000" <> show n
  | n < 100 = "00" <> show n
  | n < 1000 = "0" <> show n
  | otherwise = show n

-- Deterministic scrambled key generator mixing short, shared 8-byte prefix,
-- long (>15B heap PursString), and UTF-8 keys.
makeKey :: Int -> String
makeKey i = case mod i 5 of
  0 -> "k" <> show i
  1 -> "prefix08_" <> pad4 i
  2 -> "long_shared_prefix_identifier_" <> pad4 i
  3 -> "caf\\x00e9_\\x6f22\\x5b57_" <> pad4 i
  _ -> "a" <> pad4 i <> "_tail"

buildSeq :: Int -> Map.Map String Int
buildSeq n = go 0 Map.empty
  where
  go i m
    | i >= n = m
    | otherwise =
        let idx = mod (i * 37 + 13) n
        in go (i + 1) (Map.insert (makeKey idx) idx m)

deleteRange :: Int -> Int -> Int -> Map.Map String Int -> Map.Map String Int
deleteRange n from to m0 = go from m0
  where
  go i m
    | i >= to = m
    | otherwise =
        let idx = mod (i * 53 + 7) n
        in go (i + 1) (Map.delete (makeKey idx) m)

checkSorted :: Array String -> Boolean
checkSorted arr = go 1
  where
  len = A.length arr
  go i
    | i >= len = true
    | otherwise = case A.index arr (i - 1), A.index arr i of
        Just a, Just b -> a < b && go (i + 1)
        _, _ -> false

-- Force non-inlined union / alter helpers to verify codegen shape
unionMaps :: Map.Map String Int -> Map.Map String Int -> Map.Map String Int
unionMaps a b = Map.union a b

alterInc :: String -> Map.Map String Int -> Map.Map String Int
alterInc k m = Map.alter (case _ of
  Nothing -> Just 1
  Just v -> if v > 100 then Nothing else Just (v + 1)) k m

-- 0..(n-1) helper (Data.Array.range is inclusive & bidirectional in PureScript)
iota :: Int -> Array Int
iota n
  | n <= 0 = []
  | otherwise = A.range 0 (n - 1)

-- Static CAF to exercise PurustFreeze on StrTree
staticBigMap :: Map.Map String Int
staticBigMap = Map.fromFoldable (map (\\i -> Tuple ("static_prefix_" <> pad4 i) i) (iota 151))

main :: Effect Unit
main = do
  -- 1. Sizes across every transition boundary: 0, 1, 11, 12, 31, 32, 33, 64, 65, 120, 121, 500
  let sizes = [0, 1, 11, 12, 31, 32, 33, 64, 65, 120, 121, 500]
  let seqOk = A.all (\\n ->
        let m = buildSeq n
            ks = A.fromFoldable (Map.keys m)
            vs = A.fromFoldable (Map.values m)
            allPresent = A.all (\\i -> Map.lookup (makeKey i) m == Just i && Map.member (makeKey i) m) (iota n)
            absentOk = Map.lookup "nonexistent_key" m == Nothing && not (Map.member "nonexistent_key" m)
            fromArr = Map.fromFoldable (map (\\i -> Tuple (makeKey i) i) (iota n))
            eqOk = m == fromArr
            minMaxOk = case Map.findMin m, Map.findMax m, A.head ks, A.last ks of
              Nothing, Nothing, Nothing, Nothing -> n == 0
              Just lo, Just hi, Just hk, Just lk -> lo.key == hk && hi.key == lk && Map.lookup lo.key m == Just lo.value && Map.lookup hi.key m == Just hi.value
              _, _, _, _ -> false
            revOk = foldrWithIndex (\\k _ acc -> A.cons k acc) [] m == ks
            fwdOk = foldlWithIndex (\\k acc _ -> A.snoc acc k) [] m == ks
        in Map.size m == n && Map.isEmpty m == (n == 0) && A.length ks == n && A.length vs == n && checkSorted ks && allPresent && absentOk && eqOk && minMaxOk && revOk && fwdOk) sizes

  -- 2. Large 3-level B-tree (1500 entries via fromFoldable with duplicates keep-last)
  let pairs1500 = map (\\i -> Tuple ("p8_same_" <> pad4 (mod i 1500)) i) (iota 1600)
  let big1500 = Map.fromFoldable pairs1500
  let big1500Ok =
        Map.size big1500 == 1500
          && Map.lookup "p8_same_0000" big1500 == Just 1500
          && Map.lookup "p8_same_0099" big1500 == Just 1599
          && Map.lookup "p8_same_0100" big1500 == Just 100
          && Map.lookup "p8_same_1499" big1500 == Just 1499
          && checkSorted (A.fromFoldable (Map.keys big1500))

  -- 3. NUL-byte, empty string, shared 8-byte prefix, and UTF-8 ordering edge cases
  let edgeKeys =
        [ "", "\\x0000", "\\x0000a", "a", "a\\x0000", "a\\x0000\\x0000", "aa"
        , "abcdefg", "abcdefg\\x0000", "abcdefgh", "abcdefgh\\x0000", "abcdefgha", "abcdefgi"
        , "caf\\x00e9", "cr\\x00e8me", "\\x6f22\x5b57", "\\x6f22\x5b58", "z"
        ]
  let padEdges = map (\\i -> Tuple ("pad_edge_" <> pad4 i) (1000 + i)) (iota 60)
  let edgeMap = foldl (\\m (Tuple k v) -> Map.insert k v m) (Map.fromFoldable padEdges) (A.mapWithIndex (\\i k -> Tuple k i) edgeKeys)
  let edgeOk =
        A.all (\\i -> case A.index edgeKeys i of
          Just k -> Map.lookup k edgeMap == Just i
          Nothing -> false) (iota (A.length edgeKeys))
          && checkSorted (A.fromFoldable (Map.keys edgeMap))
          && Map.size edgeMap == (A.length edgeKeys + 60)

  -- 4. CoW persistence across insert, delete (down to empty!), pop, alter, map, filter, union
  let base500 = buildSeq 500
  let mIns = foldl (\\m i -> Map.insert ("extra_key_" <> pad4 i) (i + 5000) m) base500 (iota 80)
  let mDelHalf = deleteRange 500 0 250 base500
  let mDelAll = deleteRange 500 0 500 base500
  let mPop = case Map.pop (makeKey 17) base500 of
        Just (Tuple v rest) -> v == 17 && Map.size rest == 499 && not (Map.member (makeKey 17) rest)
        Nothing -> false
  let mAlt1 = alterInc (makeKey 42) (alterInc "brand_new_alter_key" base500)
  let mAltDel = alterInc (makeKey 200) (Map.insert (makeKey 200) 101 base500)
  let mMapped = map (\\v -> v * 2 + 1) base500
  let mMapIdx = mapWithIndex (\\k v -> if k == makeKey 10 then v + 777 else v * 3) base500
  let mFilt = Map.filterWithKey (\\_ v -> mod v 3 == 0) base500
  let mFiltKeys = Map.filterKeys (\\k -> k < "m") base500
  let small10 = Map.fromFoldable (map (\\i -> Tuple (makeKey i) (9000 + i)) (iota 10))
  let other300 = Map.fromFoldable (map (\\i -> Tuple (makeKey (i + 200)) (7000 + i)) (iota 300))
  let uSmallIntoBig = unionMaps base500 small10
  let uBigIntoSmall = unionMaps small10 base500
  let uSelf = unionMaps base500 base500
  let uEq = unionMaps base500 (buildSeq 400)
  let uWith = Map.unionWith (+) base500 small10
  let inter = Map.intersection base500 small10
  let interBig = Map.intersection base500 other300
  let interWith = Map.intersectionWith (+) base500 other300
  let diff = Map.difference base500 small10
  let diffBig = Map.difference base500 other300
  let cowOk =
        -- base500 MUST remain 100% untouched!
        Map.size base500 == 500
          && Map.lookup (makeKey 0) base500 == Just 0
          && Map.lookup (makeKey 17) base500 == Just 17
          && Map.lookup (makeKey 42) base500 == Just 42
          && Map.lookup (makeKey 200) base500 == Just 200
          && Map.lookup "brand_new_alter_key" base500 == Nothing
          -- Derived maps exact
          && Map.size mIns == 580 && Map.lookup "extra_key_0079" mIns == Just 5079
          && Map.size mDelHalf == 250 && checkSorted (A.fromFoldable (Map.keys mDelHalf))
          && Map.size mDelAll == 0 && Map.isEmpty mDelAll
          && mPop
          && Map.lookup (makeKey 42) mAlt1 == Just 43 && Map.lookup "brand_new_alter_key" mAlt1 == Just 1
          && Map.lookup (makeKey 200) mAltDel == Nothing && Map.size mAltDel == 499
          && Map.lookup (makeKey 10) mMapped == Just 21 && Map.size mMapped == 500
          && Map.lookup (makeKey 10) mMapIdx == Just 787 && Map.lookup (makeKey 11) mMapIdx == Just 33 && Map.size mMapIdx == 500
          && Map.size mFilt == 167 && checkSorted (A.fromFoldable (Map.keys mFilt))
          && checkSorted (A.fromFoldable (Map.keys mFiltKeys))
          -- Left-biased union checks
          && Map.lookup (makeKey 5) uSmallIntoBig == Just 5 && Map.size uSmallIntoBig == 500
          && Map.lookup (makeKey 5) uBigIntoSmall == Just 9005 && Map.lookup (makeKey 50) uBigIntoSmall == Just 50 && Map.size uBigIntoSmall == 500
          && uSelf == base500
          && Map.size uEq == 500
          && Map.lookup (makeKey 5) uWith == Just 9010
          && Map.size inter == 10 && Map.lookup (makeKey 5) inter == Just 5
          && Map.size interBig == 300 && Map.lookup (makeKey 250) interBig == Just 250 && Map.lookup (makeKey 50) interBig == Nothing
          && Map.size interWith == 300 && Map.lookup (makeKey 250) interWith == Just 7300
          && Map.size diff == 490 && Map.lookup (makeKey 5) diff == Nothing && Map.lookup (makeKey 50) diff == Just 50
          && Map.size diffBig == 200 && Map.lookup (makeKey 199) diffBig == Just 199 && Map.lookup (makeKey 200) diffBig == Nothing

  -- 5. Multi-type payloads (Number IEEE-754 edge values, Record, ADT, newtype, String, Boolean)
  let numMap = foldl (\\m i ->
        let v = case mod i 5 of
              0 -> -0.0
              1 -> Num.nan
              2 -> Num.infinity
              3 -> negate Num.infinity
              _ -> 1.5
        in Map.insert ("num_key_" <> pad4 i) v m) Map.empty (iota 80)
  let numOk =
        Map.size numMap == 80
          && (case Map.lookup "num_key_0000" numMap of
                Just x -> x == 0.0 && (1.0 / x) == negate Num.infinity
                Nothing -> false)
          && (case Map.lookup "num_key_0001" numMap of
                Just x -> Num.isNaN x
                Nothing -> false)
          && Map.lookup "num_key_0002" numMap == Just Num.infinity
          && Map.lookup "num_key_0003" numMap == Just (negate Num.infinity)
          && Map.lookup "num_key_0004" numMap == Just 1.5

  let recMap = foldl (\\m i ->
        Map.insert ("rec_key_" <> pad4 i)
          { label: "lbl_" <> show i
          , score: if mod i 2 == 0 then 0.25 else -0.5
          , flag: mod i 2 == 0
          , payload: WrapPayload (if mod i 3 == 0 then PEmpty else PNode ("n" <> show i) i (mod i 2 == 0))
          } m) Map.empty (iota 90)
  let recOk =
        Map.size recMap == 90
          && (case Map.lookup "rec_key_0045" recMap of
                Just r -> r.label == "lbl_45" && r.score == -0.5 && not r.flag && r.payload == WrapPayload PEmpty
                Nothing -> false)
          && (case Map.lookup "rec_key_0046" recMap of
                Just r -> r.label == "lbl_46" && r.score == 0.25 && r.flag && r.payload == WrapPayload (PNode "n46" 46 true)
                Nothing -> false)

  -- 6. Data.Set String (> 32 entries), Data.Map.keys, and static CAF freeze
  let set100 = Set.fromFoldable (map (\\i -> "set_item_" <> pad4 i) (iota 100))
  let setDel = Set.delete "set_item_0050" set100
  let keysSet = Map.keys base500
  let setOk =
        Set.size set100 == 100 && Set.member "set_item_0050" set100
          && Set.size setDel == 99 && not (Set.member "set_item_0050" setDel)
          && Set.size keysSet == 500 && Set.member (makeKey 42) keysSet && not (Set.member "missing" keysSet)
          && Map.size staticBigMap == 151 && Map.lookup "static_prefix_0150" staticBigMap == Just 150

  -- 7. lookupGE / lookupGT / lookupLE / lookupLT across ALL keys + gaps + bounds on 200-key StrTree and small maps
  let ord200 = Map.fromFoldable (map (\\i -> Tuple ("ord_pfx_" <> pad4 (i * 2)) (i * 2)) (iota 200))
  let ordSmall = Map.fromFoldable (map (\\i -> Tuple ("s" <> pad4 (i * 2)) (i * 2)) (iota 10))
  let ordCheck m pfx n =
        let allExact = A.all (\\i ->
              let k = pfx <> pad4 (i * 2)
                  geOk = map _.key (Map.lookupGE k m) == Just k
                  leOk = map _.key (Map.lookupLE k m) == Just k
                  gtExpected = if i + 1 < n then Just (pfx <> pad4 ((i + 1) * 2)) else Nothing
                  ltExpected = if i > 0 then Just (pfx <> pad4 ((i - 1) * 2)) else Nothing
                  gtOk = map _.key (Map.lookupGT k m) == gtExpected
                  ltOk = map _.key (Map.lookupLT k m) == ltExpected
                  -- Also test strictly between k(i) and k(i+1) using odd number i*2+1
                  mid = pfx <> pad4 (i * 2 + 1)
                  midGe = map _.key (Map.lookupGE mid m) == gtExpected
                  midGt = map _.key (Map.lookupGT mid m) == gtExpected
                  midLe = map _.key (Map.lookupLE mid m) == Just k
                  midLt = map _.key (Map.lookupLT mid m) == Just k
              in geOk && leOk && gtOk && ltOk && midGe && midGt && midLe && midLt) (iota n)
            beforeMin = map _.key (Map.lookupGE "" m) == Just (pfx <> "0000")
              && map _.key (Map.lookupGT "" m) == Just (pfx <> "0000")
              && map _.key (Map.lookupLE "" m) == Nothing
              && map _.key (Map.lookupLT "" m) == Nothing
            afterMax = map _.key (Map.lookupGE "zzz" m) == Nothing
              && map _.key (Map.lookupGT "zzz" m) == Nothing
              && map _.key (Map.lookupLE "zzz" m) == Just (pfx <> pad4 ((n - 1) * 2))
              && map _.key (Map.lookupLT "zzz" m) == Just (pfx <> pad4 ((n - 1) * 2))
        in allExact && beforeMin && afterMax
  let ordEmpty :: Map.Map String Int
      ordEmpty = Map.empty
  let ordEmptyOk =
        map _.key (Map.lookupGE "a" ordEmpty) == Nothing
          && map _.key (Map.lookupGT "a" ordEmpty) == Nothing
          && map _.key (Map.lookupLE "a" ordEmpty) == Nothing
          && map _.key (Map.lookupLT "a" ordEmpty) == Nothing
  -- Also test update, insertWith, mapMaybeWithKey, filter on StrTree
  let upd1 = Map.update (\\v -> Just (v + 1000)) "ord_pfx_0020" ord200
  let upd2 = Map.update (\\_ -> Nothing) "ord_pfx_0020" ord200
  let updMiss = Map.update (\\v -> Just (v + 1)) "ord_pfx_9999" ord200
  let insW = Map.insertWith (+) "ord_pfx_0020" 5 (Map.insertWith (+) "ord_pfx_9999" 77 ord200)
  let mmwk = Map.mapMaybeWithKey (\\_ v -> if mod v 4 == 0 then Just (v + 1) else Nothing) ord200
  let filtV = Map.filter (\\v -> v < 20) ord200
  let ordOk =
        ordCheck ord200 "ord_pfx_" 200
          && ordCheck ordSmall "s" 10
          && ordEmptyOk
          && Map.lookup "ord_pfx_0020" ord200 == Just 20
          && Map.lookup "ord_pfx_0020" upd1 == Just 1020
          && Map.lookup "ord_pfx_0020" upd2 == Nothing && Map.size upd2 == 199
          && Map.size updMiss == 200
          && Map.lookup "ord_pfx_0020" insW == Just 25 && Map.lookup "ord_pfx_9999" insW == Just 77 && Map.size insW == 201
          && Map.size mmwk == 100 && Map.lookup "ord_pfx_0004" mmwk == Just 5 && Map.lookup "ord_pfx_0002" mmwk == Nothing
          && Map.size filtV == 10

  log ("seq=" <> show seqOk <> " big1500=" <> show big1500Ok <> " edge=" <> show edgeOk <> " cow=" <> show cowOk <> " num=" <> show numOk <> " rec=" <> show recOk <> " set=" <> show setOk <> " ord=" <> show ordOk)
`);

    const sources = collectSources();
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
        env: { ...process.env, PURUST_JS: '1', CARGO_BUILD_JOBS: '4' },
      });
      assert.equal(build.status, 0, `${mode} build failed:\n${build.stdout}\n${build.stderr}`);

      const mapRs = readFileSync(join(outDir, 'purust_output/Purs_Data_Map_Internal/src/lib.rs'), 'utf8');
      assert.ok(mapRs.includes('StrTree(__PurustStrBTree)'), `${mode}: missing Map::StrTree variant`);
      assert.ok(mapRs.includes('pub struct __PurustStrBTree'), `${mode}: missing __PurustStrBTree struct`);

      const mainRs = readFileSync(join(outDir, 'purust_output/Purs_Main/src/lib.rs'), 'utf8');
      assert.ok(mainRs.includes('__purust_map_union_str'), `${mode}: expected __purust_map_union_str in Main`);
      assert.ok(mainRs.includes('__purust_map_alter_opt_str'), `${mode}: expected __purust_map_alter_opt_str in Main`);
      assert.ok(mainRs.includes('__purust_map_intersection_str'), `${mode}: expected __purust_map_intersection_str in Main`);
      assert.ok(mainRs.includes('__purust_map_difference_str'), `${mode}: expected __purust_map_difference_str in Main`);

      const run = spawnSync(binPath, [], { cwd: dir, encoding: 'utf8' });
      assert.equal(run.status, 0, `${mode} execution failed:\n${run.stdout}\n${run.stderr}`);
      assert.equal(
        run.stdout.trim(),
        'seq=true big1500=true edge=true cow=true num=true rec=true set=true ord=true',
        `${mode} unexpected output: ${run.stdout}`
      );
    }
  } finally {
    rmSync(dir, { recursive: true, force: true });
  }
});
