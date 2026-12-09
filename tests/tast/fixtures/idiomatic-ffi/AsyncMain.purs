module AsyncMain where

import Prelude
import Data.Array as Array
import Data.Either (Either(..))
import Data.Time.Duration (Milliseconds(..))
import Effect (Effect)
import Effect.Aff (Aff, attempt, delay, forkAff, killFiber, launchAff_)
import Effect.Aff.Compat (fromEffectFnAff)
import Effect.Class (liftEffect)
import Effect.Console (log)
import Effect.Exception (error, message, throw)
import Effect.Ref as Ref
import IdiomaticAsync as A

check :: Boolean -> String -> Aff Unit
check true _ = pure unit
check false label = liftEffect (log ("FAIL:" <> label))

main :: Effect Unit
main = launchAff_ do
  -- Basic async fn Ok & Err
  okRes <- fromEffectFnAff (A.greetAsync "café 🦀")
  check (okRes == "async:café 🦀") "greetAsync Ok"
  errRes <- attempt (fromEffectFnAff (A.greetAsync "fail"))
  check (case errRes of
    Left e -> message e == "async-boom"
    _ -> false) "greetAsync Err"

  -- Async fn without Result
  n <- fromEffectFnAff (A.asyncNoErr 21)
  check (n == 42) "asyncNoErr"

  -- Sync EffectFnAff (zero spawn)
  s <- fromEffectFnAff (A.fastSyncAff "fast")
  check (s == "sync:fast") "fastSyncAff"

  -- Synchronous pre-spawn setup preserves exact call order
  q <- liftEffect A.newQueue
  r1 <- fromEffectFnAff (A.orderedPush q "first")
  r2 <- fromEffectFnAff (A.orderedPush q "second")
  check (r1 == "1:first" && r2 == "2:second") "orderedPush"

  -- Cooperative cancellation via leading CancelToken
  coopFlag <- liftEffect A.newFlag
  fCoop <- forkAff (fromEffectFnAff (A.waitCoopCancel coopFlag))
  delay (Milliseconds 20.0)
  killFiber (error "stop coop") fCoop
  delay (Milliseconds 30.0)
  coopDone <- liftEffect (A.readFlag coopFlag)
  check coopDone "coop CancelToken"

  -- Leak-free cooperative async cleanup via tokio::sync::oneshot::Receiver<()>
  oneshotFlag <- liftEffect A.newFlag
  fOneshot <- forkAff (fromEffectFnAff (A.waitCoopOneshot oneshotFlag))
  delay (Milliseconds 20.0)
  killFiber (error "stop oneshot") fOneshot
  delay (Milliseconds 30.0)
  oneshotDone <- liftEffect (A.readFlag oneshotFlag)
  check oneshotDone "coop oneshot::Receiver<()>"

  -- Leak-free cooperative polling via pure Rust std Arc<AtomicBool>
  atomicFlag <- liftEffect A.newFlag
  fAtomic <- forkAff (fromEffectFnAff (A.waitCoopAtomic atomicFlag))
  delay (Milliseconds 20.0)
  killFiber (error "stop atomic") fAtomic
  delay (Milliseconds 30.0)
  atomicDone <- liftEffect (A.readFlag atomicFlag)
  check atomicDone "coop Arc<AtomicBool>"

  -- Automatic cancellation via Tokio abort()
  abortFlag <- liftEffect A.newFlag
  fAbort <- forkAff (fromEffectFnAff (A.waitAutoAbort abortFlag))
  delay (Milliseconds 20.0)
  killFiber (error "stop abort") fAbort
  delay (Milliseconds 30.0)
  abortDone <- liftEffect (A.readFlag abortFlag)
  check abortDone "auto abort DropGuard"

  -- Background stream delivering serially on Aff microtasks
  seenRef <- liftEffect (Ref.new [])
  fromEffectFnAff (A.startStream ["one", "two", "three"] (\item -> Ref.modify_ (\xs -> Array.snoc xs item) seenRef))
  delay (Milliseconds 50.0)
  seen <- liftEffect (Ref.read seenRef)
  check (seen == ["one", "two", "three"]) "spawn_background + run_on_microtask order"

  -- Callback exception prevents post-callback ack
  ackFlag <- liftEffect A.newFlag
  beforePoison <- liftEffect (Ref.new [])
  fromEffectFnAff (A.startStreamCountAck ["ok", "poison", "after"] ackFlag (\item -> do
    when (item == "poison") (throw "reject-poison")
    Ref.modify_ (\xs -> Array.snoc xs item) beforePoison
  ))
  delay (Milliseconds 50.0)
  acked <- liftEffect (A.readFlag ackFlag)
  kept <- liftEffect (Ref.read beforePoison)
  check (not acked && kept == ["ok"]) "microtask exception stops before ack"

  liftEffect (log "IDIOMATIC_ASYNC_OK")
