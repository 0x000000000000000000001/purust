-- | Incremental mtime-preserving workspace file writer and concurrent codegen emitter.
module Purust.Emission (withEmitter, withEffectEmitter) where

import Prelude

import Data.Array as Array
import Data.Either (either)
import Data.Foldable (for_)
import Data.List (List(..))
import Data.Maybe (Maybe(..))
import Effect (Effect)
import Effect.Aff (Aff, attempt, forkAff, joinFiber, supervise, throwError)
import Effect.Class (liftEffect)
import Effect.Ref as Ref
import Purust.Parallel as Parallel

-- Only the coordinator owns the queue and publishes results. Workers return
-- immutable generated modules; up to `jobs` may be in flight. Joining the
-- oldest result preserves publication order and applies backpressure without
-- an unbounded output buffer. Supervision encloses producer, workers and drain.
withEmitter
  :: forall a b
   . Int
  -> (a -> Aff b)
  -> (b -> Aff Unit)
  -> ((a -> Aff Unit) -> Aff Unit)
  -> Aff Unit
withEmitter jobs generate publish produce = supervise do
  pending <- liftEffect (Ref.new [])
  let
    publishOldest = do
      queued <- liftEffect (Ref.read pending)
      case Array.uncons queued of
        Nothing -> pure unit
        Just { head, tail } -> do
          outcome <- joinFiber head
          liftEffect (Ref.write tail pending)
          value <- either throwError pure outcome
          publish value
    enqueue input
      | jobs <= 1 = generate input >>= publish
      | otherwise = do
          queued <- liftEffect (Ref.read pending)
          when (Array.length queued >= jobs) publishOldest
          -- Keep failure as a result until the coordinator observes it. A
          -- worker must not report an unhandled error before its ordered join.
          fiber <- forkAff (attempt do
            -- Defer construction too: a pure generator may do substantial
            -- work before returning its Aff, or throw while constructing it.
            liftEffect (pure unit)
            generate input)
          liftEffect (Ref.modify_ (flip Array.snoc fiber) pending)
    finish = do
      queued <- liftEffect (Ref.read pending)
      unless (Array.null queued) do
        publishOldest
        finish
  produce enqueue
  finish

-- Non-blocking Effect emitter backed by a native Go goroutine worker pool.
-- Enqueue returns immediately without head-of-line blocking; futures are
-- drained in canonical submission order after production completes.
withEffectEmitter
  :: forall a b
   . Int
  -> (a -> Effect b)
  -> (b -> Effect Unit)
  -> ((a -> Aff Unit) -> Aff Unit)
  -> Aff Unit
withEffectEmitter jobs generate publish produce = do
  if jobs <= 1 || not Parallel.isNative then
    produce (\input -> liftEffect (generate input >>= publish))
  else do
    pool <- liftEffect (Parallel.newJobPool jobs)
    pendingRef <- liftEffect (Ref.new (Nil :: List (Parallel.Future b)))
    let
      enqueue input = liftEffect do
        fut <- Parallel.spawnFuture pool (\_ -> generate input)
        Ref.modify_ (Cons fut) pendingRef
    produce enqueue
    liftEffect do
      futs <- Array.reverse <<< Array.fromFoldable <$> Ref.read pendingRef
      for_ futs \fut -> do
        value <- Parallel.awaitFuture fut
        publish value
