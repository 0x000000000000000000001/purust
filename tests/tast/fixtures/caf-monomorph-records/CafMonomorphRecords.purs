-- @inline CafMonomorphRecords.cafInt never
-- @inline CafMonomorphRecords.cafNum never
-- @inline CafMonomorphRecords.cafStr never
-- @inline CafMonomorphRecords.cafRec never
-- @inline CafMonomorphRecords.cafAdt never
-- @inline CafMonomorphRecords.unwindPermuted never
-- @inline CafMonomorphRecords.nestedUpdate never
-- @inline CafMonomorphRecords.fn2InLetRec never
-- @inline CafMonomorphRecords.foldRecState never
module CafMonomorphRecords where

import Prelude

import Data.Array as Array
import Data.Function.Uncurried (Fn2, mkFn2, runFn2)

foreign import bumpInt :: Int -> Int
foreign import bumpNum :: Number -> Number
foreign import bumpStr :: String -> String
foreign import getBumps :: Unit -> Int

newtype Tag = Tag String

data Parcel a = Parcel a Int

data Chain a = Empty | Link a (Chain a)

-- 1. Leading-Let CAF memoization across Int, Number, String, Boolean, Record, ADT, newtype.
cafInt :: Int -> Int
cafInt =
  let base = bumpInt 10
  in \x -> base + x

cafNum :: Number -> Number
cafNum =
  let base = bumpNum 1.5
  in \x -> base + x

cafStr :: String -> String
cafStr =
  let pfx = bumpStr "caf:"
  in \s -> pfx <> s

cafRec :: Int -> { count :: Int, weight :: Number, label :: String, ok :: Boolean }
cafRec =
  let seed = { count: bumpInt 7, weight: 2.25, label: "ok", ok: true }
  in \delta -> seed { count = seed.count + delta }

cafAdt :: Int -> Parcel Tag
cafAdt =
  let box = Parcel (Tag (bumpStr "tag:")) 42
  in \n -> case box of
    Parcel t k -> Parcel t (k + n)

-- 2. AdtMonomorph row-field permutation consistency (different label orderings).
type PosAB = { a :: Int, b :: String, c :: Number, d :: Boolean }
type PosBA = { d :: Boolean, b :: String, c :: Number, a :: Int }

data Step
  = Done (Chain PosAB)
  | More PosAB (Chain PosAB)

mkChainAB :: Int -> Chain PosAB
mkChainAB n
  | n <= 0 = Empty
  | otherwise = Link { a: n, b: "x", c: 0.5, d: n `mod` 2 == 0 } (mkChainAB (n - 1))

unwindPermuted :: Int -> Chain PosAB -> Step
unwindPermuted limit stk = go limit stk
  where
  go :: Int -> Chain PosBA -> Step
  go 0 xs = Done xs
  go k Empty = Done Empty
  go k (Link h t)
    | h.a == limit = More { a: h.a, b: h.b, c: h.c, d: h.d } t
    | otherwise = go (k - 1) t

sumChain :: Chain PosAB -> Int
sumChain Empty = 0
sumChain (Link h t) = h.a + (if h.d then 1 else 0) + sumChain t

-- 3. Nested record update _base hygiene across multiple field types.
type Inner = { x :: Int, y :: Number, tag :: String, flag :: Boolean }
type Outer = { inner :: Inner, count :: Int, label :: String }

nestedUpdate :: Outer -> Int -> Number -> String -> Boolean -> Outer
nestedUpdate o dx dy tag flag =
  o
    { inner = o.inner { x = o.inner.x + dx, y = o.inner.y + dy, tag = tag, flag = flag }
    , count = o.count + 1
    , label = o.label <> ":" <> tag
    }

-- 4. Uncurried Fn2 captured inside nested recursive let and returned closure.
fn2InLetRec :: Int -> Int
fn2InLetRec n =
  let
    step :: Fn2 Int Int Int
    step = mkFn2 (\a b -> a + b)

    go :: Int -> Int -> Int
    go 0 acc = acc
    go k acc =
      let f = \z -> runFn2 step acc z
      in go (k - 1) (f k)
  in
    go n 0

-- 5. Array foldl over records with unboxed record state updates.
type Item = { k :: Int, w :: Number, tag :: String, ok :: Boolean }
type Acc = { sumK :: Int, sumW :: Number, lastTag :: String, allOk :: Boolean }

foldRecState :: Array Item -> Acc
foldRecState items =
  Array.foldl
    (\acc item ->
      if item.ok then
        acc { sumK = acc.sumK + item.k, sumW = acc.sumW + item.w, lastTag = item.tag }
      else
        acc { allOk = false, lastTag = item.tag }
    )
    { sumK: 0, sumW: 0.0, lastTag: "", allOk: true }
    items

runAll :: Unit -> String
runAll _ =
  let
    i1 = cafInt 1
    i2 = cafInt 2
    i3 = cafInt 3
    n1 = cafNum 0.5
    n2 = cafNum (-0.0)
    nNaN = cafNum (0.0 / 0.0)
    nInf = cafNum (1.0 / 0.0)
    s1 = cafStr "a"
    s2 = cafStr "b"
    r1 = cafRec 1
    r2 = cafRec 5
    a1 = cafAdt 1
    a2 = cafAdt 2
    adtStr = case a1, a2 of
      Parcel (Tag t1) k1, Parcel (Tag t2) k2 -> t1 <> show k1 <> "," <> t2 <> show k2
    stepStr = case unwindPermuted 3 (mkChainAB 4) of
      More h rest -> show h.a <> ":" <> show (sumChain rest)
      Done _ -> "done"
    o0 = { inner: { x: 10, y: 1.25, tag: "init", flag: false }, count: 1, label: "root" }
    o1 = nestedUpdate o0 5 0.75 "next" true
    nestedStr = show o1.count <> "|" <> o1.label <> "|" <> show o1.inner.x <> "|" <> show o1.inner.y <> "|" <> o1.inner.tag <> "|" <> show o1.inner.flag
    f2 = fn2InLetRec 10
    acc = foldRecState
      [ { k: 3, w: 1.5, tag: "a", ok: true }
      , { k: 7, w: 2.5, tag: "b", ok: false }
      , { k: 4, w: 0.5, tag: "c", ok: true }
      ]
    foldStr = show acc.sumK <> "|" <> show acc.sumW <> "|" <> acc.lastTag <> "|" <> show acc.allOk
  in
    show [ i1, i2, i3 ]
      <> ";" <> show [ n1, n2 ] <> "," <> show (nNaN /= nNaN) <> "," <> show (nInf > 1.0e300)
      <> ";" <> s1 <> "," <> s2
      <> ";" <> show r1.count <> "," <> show r2.count <> "," <> show r1.weight <> "," <> show r1.ok
      <> ";" <> adtStr
      <> ";" <> stepStr
      <> ";" <> nestedStr
      <> ";" <> show f2
      <> ";" <> foldStr
