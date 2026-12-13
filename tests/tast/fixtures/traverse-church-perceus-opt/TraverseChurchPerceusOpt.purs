module TraverseChurchPerceusOpt where

import Prelude

import Data.Array as Array
import Data.Either (Either(..))
import Data.Foldable (foldl)
import Data.Int (rem)
import Data.Maybe (Maybe(..))
import Data.Number as Number
import Data.Traversable (traverse)
import Data.Tuple (Tuple(..))
import Effect (Effect)
import Effect.Console (log)
import Effect.Ref as Ref

-- 1. Const-traverse monoids across Int, Boolean, Number (IEEE-754 non-assoc), String, Record
newtype AddInt = AddInt Int
instance Semigroup AddInt where
  append (AddInt a) (AddInt b) = AddInt (a + b)
instance Monoid AddInt where
  mempty = AddInt 0

newtype AddNum = AddNum Number
instance Semigroup AddNum where
  append (AddNum a) (AddNum b) = AddNum (a + b)
instance Monoid AddNum where
  mempty = AddNum 0.0

newtype AllBool = AllBool Boolean
instance Semigroup AllBool where
  append (AllBool a) (AllBool b) = AllBool (a && b)
instance Monoid AllBool where
  mempty = AllBool true

newtype RecMonoid = RecMonoid { count :: Int, tag :: String }
instance Semigroup RecMonoid where
  append (RecMonoid a) (RecMonoid b) = RecMonoid { count: a.count + b.count, tag: a.tag <> b.tag }
instance Monoid RecMonoid where
  mempty = RecMonoid { count: 0, tag: "" }

newtype ConstApp :: Type -> Type -> Type
newtype ConstApp a b = ConstApp a
instance Functor (ConstApp a) where
  map _ (ConstApp x) = ConstApp x
instance Semigroup a => Apply (ConstApp a) where
  apply (ConstApp x) (ConstApp y) = ConstApp (x <> y)
instance Monoid a => Applicative (ConstApp a) where
  pure _ = ConstApp mempty

foldMapConst :: forall m a. Monoid m => (a -> m) -> Array a -> m
foldMapConst f xs = case traverse (\x -> ConstApp (f x)) xs of
  ConstApp m -> m

testConstTraverse :: String
testConstTraverse =
  let
    recs =
      [ { n: 10, x: 1.0e16, s: "a", flag: true }
      , { n: 20, x: -1.0e16, s: "é", flag: true }
      , { n: 30, x: 1.0, s: "z", flag: true }
      ]
    AddInt intSum = foldMapConst (\r -> AddInt r.n) recs
    AllBool allTrue = foldMapConst (\r -> AllBool r.flag) recs
    AllBool hasFalse = foldMapConst (\r -> AllBool (r.n < 25)) recs
    AddNum numNonAssoc = foldMapConst (\r -> AddNum r.x) recs
    -- IEEE-754 edge cases: -0.0, NaN, +Inf, -Inf
    AddNum negZero = foldMapConst AddNum [ -0.0, -0.0 ]
    negZeroSign = if (1.0 / negZero) < 0.0 then "neg0" else "pos0"
    AddNum nanRes = foldMapConst AddNum [ 1.0, Number.nan, 2.0 ]
    AddNum posInf = foldMapConst AddNum [ 1.0, Number.infinity, 2.0 ]
    AddNum negInf = foldMapConst AddNum [ 1.0, -Number.infinity, 2.0 ]
    strCat = foldMapConst _.s recs
    RecMonoid rm = foldMapConst (\r -> RecMonoid { count: r.n, tag: r.s }) recs
  in
    show intSum
      <> "," <> show allTrue
      <> "," <> show hasFalse
      <> "," <> show numNonAssoc
      <> "," <> negZeroSign
      <> "," <> show (Number.isNaN nanRes)
      <> "," <> show (posInf == Number.infinity)
      <> "," <> show (negInf == -Number.infinity)
      <> "," <> strCat
      <> "," <> show rm.count <> ":" <> rm.tag

-- 2. COW Maybe traverse: unique in-place, shared/aliased preservation, early Nothing, Int/Number arrays
type BoxItem = { id :: Int, inner :: { val :: Int, ratio :: Number, label :: String } }

mkItems :: Int -> Array BoxItem
mkItems n = Array.mapWithIndex
  (\i _ -> { id: i + 1, inner: { val: (i + 1) * 3, ratio: if i == 0 then -0.0 else 0.5, label: "x" <> show i } })
  (Array.replicate n 0)

bumpOrKeep :: Boolean -> Array BoxItem -> Array BoxItem
bumpOrKeep failOnDiv5 xs =
  case traverse
    (\it ->
      if failOnDiv5 && mod it.inner.val 5 == 0 then Nothing
      else Just (it { inner = it.inner { val = it.inner.val + 1 } })
    )
    xs of
    Just updated -> updated
    Nothing -> xs

bumpItemsMaybe :: Boolean -> Array BoxItem -> Maybe (Array BoxItem)
bumpItemsMaybe failOnDiv5 xs =
  traverse
    (\it ->
      if failOnDiv5 && rem it.inner.val 5 == 0 then Nothing
      else Just (it { inner = it.inner { val = it.inner.val + 1 } })
    )
    xs

sumItems :: Array BoxItem -> Int
sumItems = foldl (\acc it -> acc + it.inner.val) 0

testTraverseCow :: Boolean -> String
testTraverseCow dynFalse =
  let
    dynTrue = not dynFalse
    -- Unique array updated twice in-place via COW traverse
    u0 = mkItems 4
    u1 = bumpOrKeep dynFalse u0
    u2 = bumpOrKeep dynFalse u1
    -- Shared/aliased array: orig must remain untouched
    orig = mkItems 4
    sharedUpdated = bumpOrKeep dynFalse orig
    -- Early Nothing: origFail must remain completely untouched
    origFail = mkItems 5
    keptFail = bumpOrKeep dynTrue origFail
    failRes = case bumpItemsMaybe dynTrue origFail of
      Just a -> sumItems a
      Nothing -> -1
    -- Non-boxed Int array and Number array fallback (with -0.0 and NaN)
    intArrRes = case traverse (\x -> if x < 0 then Nothing else Just (x * 2)) [ 1, 2, 3, 4 ] of
      Just ys -> foldl (+) 0 ys
      Nothing -> -1
    intArrFail = case traverse (\x -> if x == 3 then Nothing else Just (x * 2)) [ 1, 2, 3, 4 ] of
      Just _ -> 1
      Nothing -> 0
    numArrRes = case traverse (\x -> Just (x + 0.0)) [ -0.0, 1.5, Number.nan ] of
      Just ys ->
        let
          n0 = case Array.index ys 0 of
            Just v -> if (1.0 / v) < 0.0 then "p" else "z"
            Nothing -> "e"
          n2 = case Array.index ys 2 of
            Just v -> show (Number.isNaN v)
            Nothing -> "e"
        in n0 <> ":" <> n2
      Nothing -> "none"
  in
    show (sumItems u2)
      <> "," <> show (sumItems orig)
      <> "," <> show (sumItems sharedUpdated)
      <> "," <> show failRes
      <> "," <> show (sumItems keptFail)
      <> "," <> show (sumItems origFail)
      <> "," <> show intArrRes
      <> "," <> show intArrFail
      <> "," <> numArrRes

-- 3. Church / Boehm-Berarducci eliminator (Pass 1 fusion + dynamic church_dispatch + re-entrancy)
type EventHandlers r =
  { onInt :: Int -> r
  , onNum :: Number -> r
  , onStr :: String -> r
  , onRec :: { a :: Int, b :: String } -> r
  , onPair :: Tuple Int Int -> r
  , onMaybe :: Maybe Int -> r
  }

newtype Event = Event (forall r. EventHandlers r -> r)

evInt :: Int -> Event
evInt x = Event (\h -> h.onInt x)

evNum :: Number -> Event
evNum x = Event (\h -> h.onNum x)

evStr :: String -> Event
evStr s = Event (\h -> h.onStr s)

evRec :: { a :: Int, b :: String } -> Event
evRec r = Event (\h -> h.onRec r)

evPair :: Tuple Int Int -> Event
evPair t = Event (\h -> h.onPair t)

evMaybe :: Maybe Int -> Event
evMaybe m = Event (\h -> h.onMaybe m)

-- Multi-capture dynamic dispatch with re-entrant nested Church call
evalEvent :: Int -> String -> Event -> Event -> { acc :: Int, log :: String }
evalEvent scale prefix fallbackEv (Event run) =
  run
    { onInt: \x -> { acc: x * scale, log: prefix <> "I" }
    , onNum: \x ->
        let v = if Number.isNaN x then -9 else if x == Number.infinity then 99 else if (1.0 / x) < 0.0 then -1 else 7
        in { acc: v * scale, log: prefix <> "N" }
    , onStr: \s -> { acc: scale, log: prefix <> s }
    , onRec: \r ->
        -- Re-entrant nested Church dispatch inside a handler!
        let inner = evalEvent 1 "R" (evInt 0) fallbackEv
        in { acc: r.a * scale + inner.acc, log: prefix <> r.b <> inner.log }
    , onPair: \(Tuple x y) -> { acc: (x + y) * scale, log: prefix <> "P" }
    , onMaybe: \m -> case m of
        Just v -> { acc: v * scale, log: prefix <> "J" }
        Nothing -> { acc: 0, log: prefix <> "Z" }
    }

mkEventTable :: Array Event
mkEventTable =
  [ evInt 5
  , evNum Number.nan
  , evNum (-0.0)
  , evStr "hi"
  , evRec { a: 4, b: "ok" }
  , evPair (Tuple 10 20)
  , evMaybe (Just 13)
  , evMaybe Nothing
  ]

testChurchDispatch :: String
testChurchDispatch =
  let
    -- Pass 1 fused branch-of-Abs call
    fused i =
      let ev = if rem i 2 == 0 then evInt (i + 1) else evPair (Tuple i 2)
      in (evalEvent 2 "" (evInt 0) ev).acc
    fusedSum = fused 0 + fused 1 + fused 2 + fused 3
    -- Dynamic table dispatch (including re-entrant evRec)
    fallback = evInt 7
    res = foldl
      (\st ev ->
        let r = evalEvent 3 "" fallback ev
        in { acc: st.acc + r.acc, log: st.log <> r.log <> ";" }
      )
      { acc: 0, log: "" }
      mkEventTable
    -- Discarded/multi-call handler check (handler invoked twice, returning second)
    doubleEv = Event (\h -> let _ = h.onInt 1 in h.onInt 2)
    dbl = evalEvent 10 "" fallback doubleEv
  in
    show fusedSum <> "," <> show res.acc <> "," <> res.log <> "," <> show dbl.acc

-- 4. ProductLoopScalarization + nested Perceus reuse + OnceCell constant Ctors + UnboxedMaybe + Tuple partial-move
data Choice = CInt Int | CNum Number | CStr String

type LoopState =
  { step :: Int
  , accNum :: Number
  , flag :: Boolean
  , text :: String
  , item :: Either String { tag :: Int, choice :: Maybe Choice }
  }

bumpChoice :: Choice -> Choice
bumpChoice = case _ of
  CInt k -> CInt (k + 3)
  CNum x -> CNum (x + 0.5)
  CStr s -> CStr (s <> "!")

runLoop :: Int -> Int -> LoopState -> LoopState
runLoop i n st
  | i >= n = st
  | otherwise =
      let
        mAdj = if rem i 2 == 0 then Just (i + 1) else Nothing
        adj = case mAdj of
          Just v -> v
          Nothing -> 0
        nextItem = case st.item of
          Right rec ->
            let
              nextChoice = case rec.choice of
                Just ch -> Just (bumpChoice ch)
                Nothing -> Nothing
            in Right (rec { tag = rec.tag + adj, choice = nextChoice })
          Left err -> Left err
      in
        runLoop (i + 1) n
          { step: st.step + 1
          , accNum: st.accNum + 0.25
          , flag: not st.flag
          , text: if i < 3 then st.text <> "a" else st.text
          , item: nextItem
          }

constJustCtor :: Int -> Maybe Choice
constJustCtor k = if k == 0 then Just (CInt 10) else Just (CInt 20)

bumpMaybeChoice :: Maybe Choice -> Maybe Choice
bumpMaybeChoice = case _ of
  Just c -> Just (bumpChoice c)
  Nothing -> Nothing

testPerceusAndLoop :: String
testPerceusAndLoop =
  let
    -- Unique loop state with nested Either -> Record -> Maybe -> Choice
    st0 =
      { step: 0
      , accNum: -0.0
      , flag: false
      , text: ""
      , item: Right { tag: 1, choice: Just (CInt 10) }
      }
    -- Keep an alias to st0 to prove shared input is NEVER mutated in place!
    st1 = runLoop 0 6 st0
    readChoice it = case it of
      Right r -> case r.choice of
        Just (CInt k) -> r.tag * 100 + k
        _ -> -1
      Left _ -> -2
    -- Constant CtorSaturated OnceCell caching: mutating result must never corrupt cached constant!
    c0 = constJustCtor 0
    c1 = bumpMaybeChoice c0
    c2 = constJustCtor 0
    c3 = bumpMaybeChoice c2
    readM = case _ of
      Just (CInt k) -> k
      _ -> -1
    -- Tuple partial-move (unique vs shared)
    mkPair k = Tuple { v: k, s: "p" } (k * 2)
    tUnique = mkPair 7
    resUnique = case tUnique of
      Tuple r n -> (r { v = r.v + n }).v
    tShared = mkPair 9
    resShared = case tShared of
      Tuple r n -> (r { v = r.v + n }).v
    origShared = case tShared of
      Tuple r _ -> r.v
  in
    show st1.step
      <> "," <> show st1.accNum
      <> "," <> show st1.flag
      <> "," <> st1.text
      <> "," <> show (readChoice st1.item)
      <> "," <> show (readChoice st0.item)
      <> "," <> show (readM c1)
      <> "," <> show (readM c2)
      <> "," <> show (readM c3)
      <> "," <> show resUnique
      <> "," <> show resShared
      <> "," <> show origShared

-- 5. Single-use Effect thunk sinking in branches (must execute exactly once, in order)
testEffectThunk :: Effect String
testEffectThunk = do
  ref <- Ref.new 0
  let
    runBranch flag =
      let
        act = do
          _ <- Ref.modify (_ + 10) ref
          pure 1
      in
        if flag then act else pure 0
  a <- runBranch false
  v1 <- Ref.read ref
  b <- runBranch true
  v2 <- Ref.read ref
  pure (show a <> "," <> show v1 <> "," <> show b <> "," <> show v2)

main :: Effect Unit
main = do
  flagRef <- Ref.new false
  dynFalse <- Ref.read flagRef
  log ("const=" <> testConstTraverse)
  log ("cow=" <> testTraverseCow dynFalse)
  log ("church=" <> testChurchDispatch)
  log ("perceus=" <> testPerceusAndLoop)
  effRes <- testEffectThunk
  log ("eff=" <> effRes)
