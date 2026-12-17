module GeneralCollectionsOpt where

import Prelude

import Data.Array as Array
import Data.Either (Either(..))
import Data.Foldable (foldl, foldr, intercalate)
import Data.FoldableWithIndex (foldlWithIndex)
import Data.List (List(..))
import Data.List as List
import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe)
import Data.Set (Set)
import Data.Set as Set
import Data.String.CodeUnits as SCU
import Data.Tuple (Tuple(..))
import Effect (Effect)
import Effect.Console (log)
import Foreign.Object as Object

-- 1. Two-mode __PurustIntSet (dense, negative, wide-span sparse)
testIntSet :: Array Int -> Array Int -> Array Int -> Array Int -> Int
testIntSet aArr bArr sp1Arr sp2Arr =
  let
    a = Set.fromFoldable aArr
    b = Set.fromFoldable bArr
    u = Set.union a b
    inter = Set.intersection a b
    diff = Set.difference a b
    hits = foldl (\acc x -> if Set.member x u then acc + 1 else acc) 0 aArr
    sp1 = Set.fromFoldable sp1Arr
    sp2 = Set.fromFoldable sp2Arr
    spU = Set.union sp1 sp2
    spI = Set.intersection sp1 sp2
    spD = Set.difference sp1 sp2
  in
    foldl (\acc x -> acc + x) 0 u
      + foldl (\acc x -> acc + x) 0 inter
      + foldl (\acc x -> acc + x) 0 diff
      + foldl (\acc x -> acc + x) 0 spU
      + foldl (\acc x -> acc + x) 0 spI
      + foldl (\acc x -> acc + x) 0 spD
      + hits
      + Set.size spU

-- 2. Banker's Queue with custom field names (inbox/outbox), non-empty initial front+back
type CustomQ a = { inbox :: List a, outbox :: List a }

popQ :: forall a. CustomQ a -> Maybe (Tuple a (CustomQ a))
popQ q = case q.outbox of
  Cons x xs -> Just (Tuple x (q { outbox = xs }))
  Nil -> case List.reverse q.inbox of
    Cons x xs -> Just (Tuple x { inbox: Nil, outbox: xs })
    Nil -> Nothing

drainBfs :: Int -> CustomQ Int -> Int
drainBfs = go 0
  where
  go acc limit q = case popQ q of
    Nothing -> acc
    Just (Tuple x q') ->
      if x < limit then
        go (acc + x) limit (q' { inbox = Cons (x + 1) q'.inbox })
      else
        go (acc + x) limit q'

testBankersQueue :: Int
testBankersQueue =
  -- Non-empty initial BOTH outbox (front) and inbox (back, reversed on drain!)
  let q0 = { outbox: Cons 1 (Cons 2 Nil), inbox: Cons 4 (Cons 3 Nil) }
  in drainBfs 5 q0

-- 3. FlatStrIntBorrowedHashMap: unionWith (+) over Array (Map String Int)
testStrIntMap :: Array (Map String Int) -> Int
testStrIntMap maps =
  let
    merged = Array.foldl (\acc small -> Map.unionWith (+) acc small) Map.empty maps
    sumVals = foldl (\acc x -> acc + x) 0 merged
    hit = case Map.lookup "clé_é" merged of
      Just v -> v
      Nothing -> -1000
    miss = case Map.lookup "missing" merged of
      Just v -> v
      Nothing -> 1
  in
    sumVals + hit + miss

-- 4. FlatTupleBorrowedIntHashMap + LinearTupleIntStrMapBorrowedInt (duplicates, negatives, cond delete)
testTupleIntStrMap :: Array (Tuple Int String) -> Array (Tuple Int String) -> Int
testTupleIntStrMap ks delKs =
  let
    m0 = foldl (\m k -> Map.alter (\cur -> Just (fromMaybe 0 cur + 1)) k m) Map.empty ks
    m1 = foldl (\m k -> if fromMaybe 0 (Map.lookup k m) >= 2 then Map.delete k m else m) m0 delKs
    hitSum = foldl (\acc k -> acc + fromMaybe 0 (Map.lookup k m1)) 0 ks
    foldSum = foldlWithIndex (\(Tuple a _) acc v -> acc + a * 7 + v) 0 m1
  in
    hitSum + foldSum

-- 5. FlatForeignObject: overwrite (last wins) + JS array-index key ordering ("0", "2", "10", "a")
testForeignObject :: String
testForeignObject =
  let
    obj = Object.fromFoldable
      [ Tuple "10" 1
      , Tuple "a" 2
      , Tuple "2" 3
      , Tuple "0" 4
      , Tuple "2" 99
      ]
    ks = Object.keys obj
    v2 = case Object.lookup "2" obj of
      Just v -> show v
      Nothing -> "err"
  in
    Array.intercalate "," ks <> ":" <> v2

-- 6. Endo list builder deforestation (right-nested Cons builder + List.foldl)
buildEndo :: Int -> Int -> List Int -> List Int
buildEndo bias n acc =
  if n <= 0 then acc
  else Cons (n + bias) (buildEndo bias (n - 1) acc)

testEndoFold :: Int
testEndoFold =
  foldl (\a x -> a * 3 + x) 0 (buildEndo 10 8 Nil)

-- 7. RevAccListBuilder + general LinearIntMap + StackListParam (dense, pre-flagged true, sparse, empty)
type NodeRec = { id :: Int, weight :: Int, tag :: Int, deps :: Array Int }

visitGraph :: Map Int (Tuple Boolean NodeRec) -> List (Either NodeRec Int) -> List NodeRec
visitGraph = go Nil
  where
  go acc idx = case _ of
    Cons (Left item) stk ->
      go (Cons item acc) idx stk
    Cons (Right key) stk
      | Just (Tuple visited item) <- Map.lookup key idx
      , not visited ->
          let
            idx' = Map.insert key (Tuple true item) idx
            stk' = foldr (Cons <<< Right) (Cons (Left item) stk) item.deps
          in
            go acc idx' stk'
    Cons _ stk ->
      go acc idx stk
    Nil ->
      List.reverse acc

testRevAccAndBoolFlag :: Int
testRevAccAndBoolFlag =
  let
    n0 = { id: 0, weight: 10, tag: 1, deps: [] }
    n1 = { id: 1, weight: 20, tag: 2, deps: [ 0 ] }
    n2 = { id: 2, weight: 30, tag: 3, deps: [ 1, 0 ] }
    -- Node 3 is PRE-FLAGGED visited = true; must NOT be emitted!
    n3 = { id: 3, weight: 999, tag: 9, deps: [ 2 ] }
    denseMap = Map.fromFoldable
      [ Tuple 0 (Tuple false n0)
      , Tuple 1 (Tuple false n1)
      , Tuple 2 (Tuple false n2)
      , Tuple 3 (Tuple true n3)
      ]
    denseRoots = Cons (Right 2) (Cons (Right 3) (Cons (Right 999) Nil))
    -- Deforested foldl call
    h1 = foldl (\a it -> a * 17 + it.id * 5 + it.weight + it.tag) 0 (visitGraph denseMap denseRoots)
    -- Direct materialized List call (must produce identical hash!)
    mat = visitGraph denseMap denseRoots
    h2 = List.length mat
    -- Wide-span sparse keys (-1000000000, 42, 1000000000) -> exercises HashSet fallback
    s0 = { id: -1000000000, weight: 7, tag: 1, deps: [] }
    s1 = { id: 42, weight: 11, tag: 2, deps: [ -1000000000 ] }
    s2 = { id: 1000000000, weight: 13, tag: 3, deps: [ 42 ] }
    sparseMap = Map.fromFoldable
      [ Tuple (-1000000000) (Tuple false s0)
      , Tuple 42 (Tuple false s1)
      , Tuple 1000000000 (Tuple false s2)
      ]
    sparseRoots = Cons (Right 1000000000) Nil
    h3 = foldl (\a it -> a * 13 + it.weight + it.tag) 0 (visitGraph sparseMap sparseRoots)
    -- Empty worklist & empty map
    h4 = foldl (\a it -> a + it.weight) 77 (visitGraph Map.empty Nil)
  in
    h1 + h2 * 100000 + h3 + h4

-- 8. SCU.charAt ASCII fast path + UTF-16 surrogate pair / non-ASCII fallback
countCharMatches :: String -> Int
countCharMatches s0 = go s0 0 0
  where
  go s i acc =
    case SCU.charAt i s of
      Just c | c == 'a' || c == 'é' -> go s (i + 1) (acc + 1)
      Just _ -> go s (i + 1) acc
      Nothing -> acc

testCharAt :: Int
testCharAt =
  let
    ascii = countCharMatches "abracadabra"
    nonAscii = countCharMatches "café_🚀_aé"
    oob = case SCU.charAt 99 "abc" of
      Nothing -> 1
      Just _ -> 0
    neg = case SCU.charAt (-1) "abc" of
      Nothing -> 1
      Just _ -> 0
  in
    ascii * 100 + nonAscii * 10 + oob + neg

-- 9. List.foldl over Map.values / Map.keys (FlatStr, IntTree, transformed filter, small batch fold into large Map)
testFlatMapListFolds :: Int
testFlatMapListFolds =
  let
    strEntries = map (\i -> Tuple ("key_" <> show i) (if mod i 3 == 0 then Nothing else Just (i * 2))) (Array.range 1 25)
    strMap = Map.fromFoldable strEntries
    strMap2 = Array.foldl (\m k -> Map.insert k (Just 10) m) strMap [ "extra_a", "extra_b" ]
    valSum = foldl (\acc mv -> acc + fromMaybe 0 mv) 0 (Map.values strMap2)
    keyCount = foldl (\acc k -> acc + SCU.length k) 0 (Map.keys strMap2)
    filtSum = foldl (\acc mv -> acc + fromMaybe 0 mv) 0 (List.filter (\mv -> case mv of
      Just n -> n > 20
      Nothing -> false) (Map.values strMap2))
    intEntries = map (\i -> Tuple (i * 3) ("v" <> show i)) (Array.range 1 25)
    intMap = Map.fromFoldable intEntries
    intKeySum = foldl (\acc k -> acc + k) 0 (Map.keys intMap)
    intValLen = foldl (\acc s -> acc + SCU.length s) 0 (Map.values intMap)
  in
    valSum + keyCount + filtSum + intKeySum + intValLen

-- Both the original tail and a freshly pushed head must drive key borrows.
walk :: Array String -> Array String
walk names = go Set.empty Nil (List.fromFoldable names)
  where
  go _ result Nil = Array.fromFoldable (List.reverse result)
  go seen result (Cons name rest)
    | Set.member name seen = go seen result rest
    | otherwise =
        let extra = if name == "a" then ["x"] else []
        in go (Set.insert name seen) (Cons name result) (foldr Cons rest extra)

readKeys :: Map.Map String Int -> Array String -> Array String
readKeys table names = go Nil (List.fromFoldable names)
  where
  go result Nil = Array.fromFoldable (List.reverse result)
  go result (Cons name rest) =
    let extra = if name == "a" then ["x"] else []
        n = case Map.lookup name table of
          Just v -> v
          Nothing -> 0
    in go (Cons ("[" <> show name <> "]=" <> show n <> ":" <> show (compare name "b")) result) (foldr Cons rest extra)

main :: Effect Unit
main = do
  let
    m1 = Map.fromFoldable [ Tuple "alpha" 10, Tuple "beta" 20, Tuple "clé_é" 5 ]
    m2 = Map.fromFoldable [ Tuple "beta" 3, Tuple "gamma" 7, Tuple "clé_é" 11 ]
    m3 = Map.empty :: Map String Int
    ks =
      [ Tuple (-2) "x"
      , Tuple 0 "a"
      , Tuple 0 "a"
      , Tuple 1 "b"
      , Tuple 1 "b"
      , Tuple 1 "b"
      , Tuple 2 "c"
      ]
    delKeys = [ Tuple 0 "a", Tuple 1 "b", Tuple (-2) "x", Tuple 99 "none" ]
  log ("intset=" <> show (testIntSet (Array.range (-50) 100) (Array.range 0 150) [ -1000000000, 0, 42, 1000000000 ] [ 42, 99, 1000000000 ]))
  log ("bq=" <> show testBankersQueue)
  log ("strint=" <> show (testStrIntMap [ m1, m2, m3 ]))
  log ("tuplemap=" <> show (testTupleIntStrMap ks delKeys))
  log ("fobj=" <> testForeignObject)
  log ("endo=" <> show testEndoFold)
  log ("revacc=" <> show testRevAccAndBoolFlag)
  log ("charat=" <> show testCharAt)
  log ("flatmapfold=" <> show testFlatMapListFolds)
  log ("walk=" <> show (walk [ "a", "b", "b", "c" ]))
  log ("keys=" <> intercalate "," (readKeys (Map.insert "x" 2 (Map.singleton "a" 1)) [ "a", "b", "c" ]))
