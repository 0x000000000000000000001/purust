module CompilerRuntimeParity where

import Prelude

import Data.Array as Array
import Data.Foldable (foldl)
import Data.FoldableWithIndex (foldlWithIndex)
import Data.Int (toNumber)
import Data.Map as Map
import Data.Maybe (fromMaybe)
import Data.Number as Number
import Data.Tuple (Tuple(..))
import Effect (Effect)
import Effect.Console (log)

data CustomKey
  = KAlpha Int
  | KBeta String Int

derive instance eqCustomKey :: Eq CustomKey
derive instance ordCustomKey :: Ord CustomKey

type EnvRec = { scale :: Int, tag :: String }

sharedCaf :: EnvRec
sharedCaf = { scale: 7, tag: "caf" }

-- Boundary sizes: 0, 1, 7, 8, 50 across Int, short String, mixed String+Unicode, (Int, Int), and ADT keys.
testMapSize :: Int -> String
testMapSize sz =
  let
    idxs = if sz <= 0 then [] else Array.range 0 (sz - 1)

    -- 1. Int keys
    mInt0 = Map.fromFoldable (map (\i -> Tuple (i * 3 - 5) (i * 11 + 1)) idxs)
    mInt1 = Map.insert 999 42 mInt0
    mInt2 = Map.delete 999 mInt1
    mIntU = Map.unionWith (+) mInt0 (Map.singleton 1 100)
    intSum = foldlWithIndex (\k acc v -> acc + k + v) 0 mInt2
    intArrLen = Array.length (Map.toUnfoldable mIntU :: Array (Tuple Int Int))
    intHit = fromMaybe (-1) (Map.lookup 1 mIntU)
    intMem = if Map.member 999 mInt0 then 1 else 0

    -- 2. Short <=7B String -> Int keys
    mS7 = Map.fromFoldable (map (\i -> Tuple ("k" <> show i) (i + 10)) idxs)
    s7Sum = foldlWithIndex (\_ acc v -> acc + v) 0 mS7
    s7Hit = fromMaybe (-1) (Map.lookup "k0" mS7)

    -- 3. Mixed short + long (>7B) + Unicode String keys
    mkKey i =
      if mod i 3 == 0 then "s" <> show i
      else if mod i 3 == 1 then "long_string_key_" <> show i
      else "café_" <> show i
    mMix = Map.fromFoldable (map (\i -> Tuple (mkKey i) (i * 5 + 3)) idxs)
    mMix2 = Map.delete (mkKey 0) (Map.insert "extra_long_unicode_🚀" 77 mMix)
    mixSum = foldlWithIndex (\_ acc v -> acc + v) 0 mMix2

    -- Adaptive read-only String map lookup loop: both short (5 <= 16) and hot (45 > 16) loops
    roQuery m rounds =
      let
        go r acc =
          if r <= 0 then acc
          else
            let
              idx = if sz == 0 then 0 else mod r sz
              hit = fromMaybe 0 (Map.lookup (mkKey idx) m)
              miss = if Map.member "missing_key_xyz" m then 10000 else 0
            in
              go (r - 1) (acc + hit + miss)
      in
        go rounds 0
    roShort = roQuery mMix 5
    roHot = roQuery mMix 45

    -- 4. Tuple (Int, Int) keys
    mPair = Map.fromFoldable (map (\i -> Tuple (Tuple (div i 4) (mod i 4)) (i + 100)) idxs)
    pairSum = foldlWithIndex (\(Tuple a b) acc v -> acc + a + b + v) 0 mPair

    -- 5. Custom ADT keys
    mkAdt i = if mod i 2 == 0 then KAlpha i else KBeta ("b" <> show i) i
    mAdt = Map.fromFoldable (map (\i -> Tuple (mkAdt i) (i * 2 + 1)) idxs)
    adtSum = foldlWithIndex (\_ acc v -> acc + v) 0 mAdt
    adtMem = if Map.member (KAlpha 0) mAdt then 1 else 0
  in
    show sz
      <> ":" <> show intSum
      <> "," <> show intArrLen
      <> "," <> show intHit
      <> "," <> show intMem
      <> "," <> show s7Sum
      <> "," <> show s7Hit
      <> "," <> show mixSum
      <> "," <> show roShort
      <> "," <> show roHot
      <> "," <> show pairSum
      <> "," <> show adtSum
      <> "," <> show adtMem

-- Direct mutual LetRec with escaping closure, partial application, and CAF reference.
mutualEscapeTest :: Int -> Int -> Int
mutualEscapeTest n bonus =
  let
    evenStep k acc =
      if k == 0 then acc
      else oddStep (k - 1) (acc + 1)

    oddStep k acc =
      if k == 0 then acc - 10
      else evenStep (k - 1) (acc + 2)

    partialEven = evenStep n
    wrapper x = partialEven x + sharedCaf.scale
  in
    wrapper bonus

-- Multi-binding LetRec + nested LetRec with borrowed record capture and local shadowing.
nestedBorrowShadow :: EnvRec -> Int -> Int
nestedBorrowShadow env count =
  let
    outer i acc =
      if i <= 0 then acc
      else
        let
          inner i' sub =
            if i' <= 0 then sub
            else inner (i' - 1) (sub + env.scale)
        in
          outer (i - 1) (acc + inner 3 0)
  in
    outer count 0

-- IEEE-754 edge cases: NaN, -0.0 vs +0.0, +/-Infinity.
ieeeTest :: String
ieeeTest =
  let
    nanVal = Number.nan
    negZero = -0.0
    posZero = 0.0
    infVal = Number.infinity
    negInf = -Number.infinity
    nanEq = nanVal == nanVal
    zeroEq = negZero == posZero
    negZeroSign = (1.0 / negZero) == negInf
    posZeroSign = (1.0 / posZero) == infVal
    sumFinite = foldl (\a i -> a + toNumber i * 0.5) 0.0 (Array.range 1 10)
  in
    show nanEq <> "," <> show zeroEq <> "," <> show negZeroSign <> "," <> show posZeroSign <> "," <> show sumFinite

main :: Effect Unit
main = do
  log ("map0=" <> testMapSize 0)
  log ("map1=" <> testMapSize 1)
  log ("map7=" <> testMapSize 7)
  log ("map8=" <> testMapSize 8)
  log ("map50=" <> testMapSize 50)
  log ("mutual=" <> show (mutualEscapeTest 4 5) <> "," <> show (mutualEscapeTest 3 5))
  log ("nested=" <> show (nestedBorrowShadow sharedCaf 4) <> "," <> show (nestedBorrowShadow { scale: 11, tag: "alt" } 3))
  log ("ieee=" <> ieeeTest)
