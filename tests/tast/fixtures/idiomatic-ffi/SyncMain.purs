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
  -- Case B1: &mut H, borrowed returns (&str, &[i64], &[u8]), Option<&mut H>, Display Err, aliasing, reentrancy
  mc1 <- I.newMutCounter 10 "abc"
  mc2 <- I.newMutCounter 5 "xyz"
  b1 <- I.bumpMut mc1 4
  r1 <- I.readMut mc1
  lbl <- I.peekLabel mc1
  hist <- I.peekHistory mc1
  bytes <- I.peekBytes mc1
  check (b1 == 14 && r1 == 14 && lbl == "abc" && hist == [10, 14] && bytes == [97, 98, 99]) "MutCounter basics and borrowed returns"
  mbSome <- I.maybeBumpMut (Just mc1) 6
  mbNone <- I.maybeBumpMut Nothing 6
  check (mbSome == 20 && mbNone == (-1)) "Option<&mut MutCounter>"
  -- Custom Display error must NOT poison Mutex in threaded mode
  chkErr <- try (I.checkedBumpMut mc1 (-3))
  check (case chkErr of
    Left e -> message e == "custom:negative"
    _ -> false) "checkedBumpMut CustomErr"
  chkOk <- I.checkedBumpMut mc1 2
  check (chkOk == 22) "checkedBumpMut usable after Err (no poisoning)"
  -- Distinct merge succeeds, aliased merge fails cleanly without deadlock or poisoning
  mDistinct <- I.mergeMut mc1 mc2
  check (mDistinct == 27) "mergeMut distinct"
  mAlias <- try (I.mergeMut mc1 mc1)
  check (case mAlias of
    Left e -> message e == "MutCounter is already borrowed"
    _ -> false) "mergeMut aliased no deadlock"
  afterAlias <- I.bumpMut mc1 3
  check (afterAlias == 30) "MutCounter usable after aliased error"
  -- Callback reentrancy (caught inside callback keeps handle usable)
  reentErrRef <- Ref.new ""
  I.withMutCallback mc1 do
    r <- try (I.bumpMut mc1 1)
    case r of
      Left e -> Ref.write (message e) reentErrRef
      Right _ -> Ref.write "unexpected-ok" reentErrRef
  reentMsg <- Ref.read reentErrRef
  afterCb <- I.readMut mc1
  check (reentMsg == "MutCounter is already borrowed" && afterCb == 41) "callback reentrancy caught"
  -- Callback reentrancy (uncaught inside callback propagates cleanly)
  mcThrow <- I.newMutCounter 1 "tmp"
  uncaughtReent <- try (I.withMutCallback mcThrow (void (I.bumpMut mcThrow 1)))
  check (case uncaughtReent of
    Left e -> message e == "MutCounter is already borrowed"
    _ -> false) "callback reentrancy uncaught"
  -- Case B2: &mut H + by-value consume (Hasher)
  hasher <- I.newHasher
  I.updateHasher hasher "ab"
  I.updateHasher hasher "cd"
  hlen <- I.peekHasherLen hasher
  digest <- I.finalizeHasher hasher
  check (hlen == 4 && digest == "abcd") "Hasher normal lifecycle"
  hDouble <- try (I.finalizeHasher hasher)
  hAfterMut <- try (I.updateHasher hasher "ef")
  hAfterRead <- try (I.peekHasherLen hasher)
  check (case hDouble of
    Left e -> message e == "Hasher already consumed"
    _ -> false) "Hasher double consume"
  check (case hAfterMut of
    Left e -> message e == "Hasher already consumed"
    _ -> false) "Hasher mut after consume"
  check (case hAfterRead of
    Left e -> message e == "Hasher already consumed"
    _ -> false) "Hasher read after consume"
  -- Case B2 opt-out: #[derive(Clone)] + &mut H stays reusable
  cc <- I.newCloneCounter 10
  I.bumpCloneCounter cc
  cs1 <- I.snapshotCloneCounter cc
  I.bumpCloneCounter cc
  cs2 <- I.snapshotCloneCounter cc
  cs3 <- I.snapshotCloneCounter cc
  check (cs1 == 11 && cs2 == 12 && cs3 == 12) "CloneCounter not auto-consumed"
  -- Case C: // purust:consume (OneShotToken) + CopyId negative control
  tok <- I.newOneShot "42"
  tok1 <- I.claimOneShot tok
  tok2 <- try (I.claimOneShot tok)
  check (tok1 == "tok:42") "OneShotToken first claim"
  check (case tok2 of
    Left e -> message e == "OneShotToken already consumed"
    _ -> false) "OneShotToken second claim rejected"
  cid <- I.newCopyId 9001
  cid1 <- I.readCopyId cid
  cid2 <- I.readCopyId cid
  check (cid1 == 9001 && cid2 == 9001) "CopyId reusable across calls"
  -- Phase 5 ergonomic multi-form String/Array variants + zero-copy f64 slice
  check (I.cowSliceToBox [1, 2, 3] == [2, 4, 6]) "cowSliceToBox"
  check (I.asRefSliceToIter [4, 5] == [5, 6]) "asRefSliceToIter"
  check (I.iterSliceToVec [2, 5] == [6, 15]) "iterSliceToVec"
  check (I.smartSlicesLen [1, 2] [3, 4, 5] [6] == 6) "smartSlicesLen"
  check (I.cowStrToBox "hi 🦀" == "cow:hi 🦀") "cowStrToBox"
  check (I.asRefIntoStr "foo" "bar" == "foo+bar") "asRefIntoStr"
  check (I.sumF64Slice [1.5, 2.25, 0.25] == 4.0) "sumF64Slice"
  -- Phase 6: lossless UTF-16 &[u16] / Vec<u16>, generic <R> ADT return, and Box<dyn Any>
  let loneSurrogate = SCU.singleton (fromMaybe 'x' (toEnum 0xD800))
  let mixedUtf16 = "hi " <> loneSurrogate <> " 🦀"
  check (I.utf16Echo mixedUtf16 == mixedUtf16) "utf16Echo preserves lone surrogates and emoji"
  check (I.sumU16Array [10, 20, 30] == 60) "sumU16Array keeps Array Int semantics"
  check (I.chooseEither Left Right 21 == Right 42) "chooseEither generic <R> Right"
  check (I.chooseEither Left Right (-3) == Left "negative") "chooseEither generic <R> Left"
  check (I.opaqueApply (\n -> Right (n + 1)) 41 == (Right 42 :: Either String Int)) "opaqueApply Int -> Either"
  check (I.opaqueApply (\r -> { x: r.x + 1, s: r.s <> "!" }) { x: 5, s: "ok" } == { x: 6, s: "ok!" }) "opaqueApply Record"
  check (I.opaqueApply (\x -> x * 2.0) (-0.0) == 0.0) "opaqueApply Number -0.0"
  log "IDIOMATIC_SYNC_OK"
