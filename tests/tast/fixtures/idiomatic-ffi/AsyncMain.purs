module AsyncMain where

import Prelude
import Data.Array as Array
import Data.Either (Either(..))
import Data.Time.Duration (Milliseconds(..))
import Effect (Effect)
import Effect.Aff (Aff, attempt, delay, forkAff, generalBracket, killFiber, launchAff_)
import Effect.Aff.Compat (fromEffectFnAff)
import Effect.Class (liftEffect)
import Effect.Console (log)
import Effect.Exception (error, message, throw)
import Effect.Ref as Ref
import Effect.Uncurried (mkEffectFn1)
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

  -- Case B1 async: &mut AsyncClient (tokio::sync::Mutex), sync try_lock, and aliased merge without deadlock
  c1 <- liftEffect (A.newAsyncClient 10)
  c2 <- liftEffect (A.newAsyncClient 5)
  cs1 <- fromEffectFnAff (A.asyncStep c1 3)
  csSync <- liftEffect (A.peekAsyncClientSync c1)
  cmDistinct <- fromEffectFnAff (A.asyncMerge c1 c2)
  check (cs1 == 13 && csSync == 13 && cmDistinct == 18) "AsyncClient step, sync peek, distinct merge"
  cmAlias <- attempt (fromEffectFnAff (A.asyncMerge c1 c1))
  check (case cmAlias of
    Left e -> message e == "AsyncClient is already borrowed"
    _ -> false) "AsyncClient aliased merge no deadlock"
  csAfter <- fromEffectFnAff (A.asyncStep c1 2)
  check (csAfter == 20) "AsyncClient usable after aliased error"

  -- Case B2 async: Tx lifecycle (query -> commit -> double commit / query rejected)
  txOkFlag <- liftEffect A.newFlag
  tx1 <- liftEffect (A.beginTx txOkFlag)
  q1 <- fromEffectFnAff (A.queryTx tx1 "q1")
  q2 <- fromEffectFnAff (A.queryTx tx1 "q2")
  committed <- fromEffectFnAff (A.commitTx tx1)
  check (q1 == "ok:q1" && q2 == "ok:q2" && committed == "q1;q2") "Tx normal lifecycle"
  txDoubleCommit <- attempt (fromEffectFnAff (A.commitTx tx1))
  txQueryAfter <- attempt (fromEffectFnAff (A.queryTx tx1 "q3"))
  check (case txDoubleCommit of
    Left e -> message e == "Tx already consumed"
    _ -> false) "Tx double commit rejected"
  check (case txQueryAfter of
    Left e -> message e == "Tx already consumed"
    _ -> false) "Tx query after commit rejected"

  -- Aff killFiber cancellation during slowQueryTx (&mut Tx) releases lock for generalBracket rollback
  rbFlag <- liftEffect A.newFlag
  txFiber <- forkAff $ generalBracket (liftEffect (A.beginTx rbFlag))
    { killed: \_ tx -> fromEffectFnAff (A.rollbackTx tx)
    , failed: \_ tx -> fromEffectFnAff (A.rollbackTx tx)
    , completed: \_ tx -> void (fromEffectFnAff (A.commitTx tx))
    }
    (\tx -> fromEffectFnAff (A.slowQueryTx tx))
  delay (Milliseconds 20.0)
  killFiber (error "abort slow query") txFiber
  delay (Milliseconds 30.0)
  rbDone <- liftEffect (A.readFlag rbFlag)
  check rbDone "killFiber during async &mut Tx releases lock for generalBracket rollback"

  -- Case B2 async consume-only: CommitOnlyTx uses std::sync::Mutex (released before .await)
  co <- liftEffect (A.newCommitOnly "hi")
  liftEffect (A.appendCommitOnly co "-world")
  coOut <- fromEffectFnAff (A.finishCommitOnly co)
  coDup <- attempt (fromEffectFnAff (A.finishCommitOnly co))
  check (coOut == "hi-world") "CommitOnlyTx finish"
  check (case coDup of
    Left e -> message e == "CommitOnlyTx already consumed"
    _ -> false) "CommitOnlyTx double finish rejected"

  -- Phase 6: leak-free background Future + async microtask callback + BoxFuture + Arc<dyn Fn(Box<dyn Any>)>
  seenIdioRef <- liftEffect (Ref.new [])
  fromEffectFnAff (A.startStreamIdiomatic ["alpha", "beta", "gamma"] (mkEffectFn1 (\item -> Ref.modify_ (\xs -> Array.snoc xs item) seenIdioRef)))
  delay (Milliseconds 50.0)
  seenIdio <- liftEffect (Ref.read seenIdioRef)
  check (seenIdio == ["alpha", "beta", "gamma"]) "startStreamIdiomatic order"

  ackIdioFlag <- liftEffect A.newFlag
  beforePoisonIdio <- liftEffect (Ref.new [])
  fromEffectFnAff (A.startStreamIdiomaticAck ["ok", "poison", "after"] ackIdioFlag (mkEffectFn1 (\item -> do
    when (item == "poison") (throw "reject-idio-poison")
    Ref.modify_ (\xs -> Array.snoc xs item) beforePoisonIdio
  )))
  delay (Milliseconds 50.0)
  ackedIdio <- liftEffect (A.readFlag ackIdioFlag)
  keptIdio <- liftEffect (Ref.read beforePoisonIdio)
  check (not ackedIdio && keptIdio == ["ok"]) "startStreamIdiomaticAck stops before ack"

  bq <- liftEffect A.newQueue
  br1 <- fromEffectFnAff (A.boxedFuturePush bq "x")
  br2 <- fromEffectFnAff (A.boxedFuturePush bq "y")
  check (br1 == "box:1:x" && br2 == "box:2:y") "boxedFuturePush"

  check (A.routeAny (\n -> Right (n + 10)) 32 == Right 42) "routeAny Box<dyn Any + Send + Sync> -> Either"
  check (A.routeAny (\str -> Left ("err:" <> str)) "bad" == Left "err:bad") "routeAny String -> Left"

  liftEffect (log "IDIOMATIC_ASYNC_OK")
