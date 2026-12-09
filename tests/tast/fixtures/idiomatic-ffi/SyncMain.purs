module SyncMain where

import Prelude
import Data.Either (Either(..))
import Data.Enum (toEnum)
import Data.Function.Uncurried (runFn2)
import Data.Maybe (Maybe(..), fromMaybe)
import Data.Nullable (notNull, null, toMaybe)
import Data.String.CodeUnits as SCU
import Data.Tuple (Tuple(..))
import Effect (Effect)
import Effect.Console (log)
import Effect.Exception (message, try)
import Effect.Ref as Ref
import Effect.Uncurried (mkEffectFn1, runEffectFn2)
import IdiomaticSync as I
import LegacyMod as L

check :: Boolean -> String -> Effect Unit
check true _ = pure unit
check false label = log ("FAIL:" <> label)

main :: Effect Unit
main = do
  check (I.greeting == "héllo 🦀") "const greeting"
  check (I.magicNumber == 42) "const magicNumber"
  -- Memoized 0-arg pure value preserves singleton identity
  s1 <- I.bumpHandle I.singleton 5
  s2 <- I.readHandle I.singleton
  check (s1 == 105 && s2 == 105) "singleton identity"
  -- Pure primitives, UTF-8, lossless RawString
  check (I.add 19 23 == 42) "add"
  check (I.echoUtf8 "café 🦀" == "echo:café 🦀") "echoUtf8"
  let loneSurrogate = SCU.singleton (fromMaybe 'x' (toEnum 0xD83D))
  check (I.roundTripRaw loneSurrogate == loneSurrogate) "roundTripRaw surrogate"
  -- Maybe, Nullable, Either
  check (I.maybeDouble (Just 21) == Just 42) "maybeDouble Just"
  check (I.maybeDouble Nothing == Nothing) "maybeDouble Nothing"
  check (toMaybe (I.nullableLen (notNull "héllo")) == Just 5) "nullableLen Some"
  check (toMaybe (I.nullableLen null) == Nothing) "nullableLen None"
  check (I.parsePositive 4 == Right 40) "parsePositive Right"
  check (I.parsePositive (-2) == Left "non-positive:-2") "parsePositive Left"
  -- Arrays
  check (I.sumSlice [1, 2, 3, 4, 5] == 15) "sumSlice"
  check (I.upperAll ["a", "bc", "é"] == ["A", "BC", "É"]) "upperAll"
  -- Nested closed record <-> pub struct
  let recOut = I.transformRecord { displayName: "hi", inner: { retryCount: 2, enabled: true }, tags: ["ps"] }
  check (recOut.displayName == "hi!" && recOut.inner.retryCount == 3 && recOut.inner.enabled == false && recOut.tags == ["ps", "rust"]) "transformRecord"
  -- Reserved Rust keywords
  check (I.match "ok" == "matched:ok") "r#match"
  check (I.loop 10 == 17) "r#loop"
  check (I.self 6 == 18) "purust:export self"
  check (I.super "ok" == "super:ok") "purust_export super"
  check (I.crate 23 == 123) "purust(name = crate)"
  -- Polymorphic generics & Tuple bridging
  check (I.firstOr 99 [7, 8, 9] == 7) "firstOr Int non-empty"
  check (I.firstOr 99 [] == 99) "firstOr Int empty"
  check (I.firstOr "fallback" ["alpha", "beta"] == "alpha") "firstOr String"
  check (I.swapPair (Tuple "hello" 42) == Tuple 42 "hello") "swapPair"
  check (I.mapItems (_ * 3) [1, 2, 4] == [3, 6, 12]) "mapItems Int"
  check (I.splitLabel (Tuple "tag" 21) == Tuple 42 "[tag]") "splitLabel"
  -- Lazy & replayable Effect
  let tickAction = I.nextTick
  t1 <- tickAction
  t2 <- tickAction
  check (t1 == 1 && t2 == 2) "lazy replayable Effect"
  -- Opaque handle & parameterized handle via type synonym
  h <- I.newHandle 10
  h1 <- I.bumpHandle h 7
  h2 <- I.readHandle h
  check (h1 == 17 && h2 == 17) "opaque handle"
  box <- I.makeIntBox 99
  boxVal <- I.readIntBox box
  check (boxVal == 99) "parameterized handle synonym"
  -- Fallible Effect & void Effect
  I.voidEffect
  rOk <- try (I.fallibleEffect true)
  rErr <- try (I.fallibleEffect false)
  check (case rOk of
    Right "worked 🦀" -> true
    _ -> false) "fallibleEffect Ok"
  check (case rErr of
    Left e -> message e == "boom-effect"
    _ -> false) "fallibleEffect Err"
  -- Uncurried Fn2 & EffectFn2
  check (runFn2 I.uncurriedAdd 13 29 == 42) "uncurriedAdd"
  uOk <- try (runEffectFn2 I.uncurriedBoom true "yay")
  uErr <- try (runEffectFn2 I.uncurriedBoom false "nope")
  check (case uOk of
    Right "ok:yay" -> true
    _ -> false) "uncurriedBoom Ok"
  check (case uErr of
    Left e -> message e == "err:nope"
    _ -> false) "uncurriedBoom Err"
  -- Typed callbacks (curried Effect, EffectFn1, pure)
  cbRef <- Ref.new ""
  cbN <- I.invokeEffectCb (\s -> do
    Ref.write s cbRef
    pure (SCU.length s)) "hello"
  cbSeen <- Ref.read cbRef
  check (cbSeen == "cb:hello" && cbN == 8) "invokeEffectCb"
  efnRef <- Ref.new ""
  I.invokeEffectFn1 (mkEffectFn1 \s -> Ref.write s efnRef) "world"
  efnSeen <- Ref.read efnRef
  check (efnSeen == "efn1:world") "invokeEffectFn1"
  check (I.invokePureCb (\n -> n * 5) 8 == 41) "invokePureCb"
  -- Local type alias for Result<T, E>
  aOk <- try (I.aliasedResult true)
  aErr <- try (I.aliasedResult false)
  check (case aOk of
    Right 77 -> true
    _ -> false) "aliasedResult Ok"
  check (case aErr of
    Left e -> message e == "alias-err"
    _ -> false) "aliasedResult Err"
  -- Legacy FFI coexistence
  check (L.legacyAdd 20 22 == 1042) "legacy coexistence"
  log "IDIOMATIC_SYNC_OK"
