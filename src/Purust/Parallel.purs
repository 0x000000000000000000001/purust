-- | Host-backed parallelism primitives (Go goroutines on native, sequential on JS).
module Purust.Parallel
  ( JobPool
  , Future
  , isNative
  , defaultJobs
  , newJobPool
  , forkRaw
  , completeJob
  , failJob
  , awaitJob
  , spawnFuture
  , awaitFuture
  , parMapEffect
  ) where

import Prelude

import Effect (Effect)

foreign import data JobPool :: Type
foreign import data AnyFuture :: Type

newtype Future :: Type -> Type
newtype Future a = Future AnyFuture

foreign import isNative :: Boolean
foreign import defaultJobs :: Effect Int
foreign import newJobPool :: Int -> Effect JobPool
foreign import forkRaw :: JobPool -> Effect Unit -> Effect Unit
foreign import completeJobImpl :: forall a. JobPool -> a -> Effect Unit
foreign import failJob :: JobPool -> String -> Effect Unit
foreign import awaitJobImpl :: forall a. JobPool -> Effect a
foreign import spawnFutureImpl :: forall a. JobPool -> (Unit -> Effect a) -> Effect AnyFuture
foreign import awaitFutureImpl :: forall a. AnyFuture -> Effect a
foreign import parMapEffectImpl :: forall a b. Int -> (a -> Effect b) -> Array a -> Effect (Array b)

completeJob :: forall a. JobPool -> a -> Effect Unit
completeJob = completeJobImpl

awaitJob :: forall a. JobPool -> Effect a
awaitJob = awaitJobImpl

spawnFuture :: forall a. JobPool -> (Unit -> Effect a) -> Effect (Future a)
spawnFuture pool task = Future <$> spawnFutureImpl pool task

awaitFuture :: forall a. Future a -> Effect a
awaitFuture (Future f) = awaitFutureImpl f

parMapEffect :: forall a b. Int -> (a -> Effect b) -> Array a -> Effect (Array b)
parMapEffect = parMapEffectImpl
