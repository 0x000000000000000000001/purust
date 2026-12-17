module IdiomaticAsync where

import Prelude
import Data.Either (Either)
import Effect (Effect)
import Effect.Aff.Compat (EffectFnAff)
import Effect.Uncurried (EffectFn1)

foreign import data CancelFlag :: Type
foreign import data OrderedQueue :: Type
foreign import data AsyncClient :: Type
foreign import data Tx :: Type
foreign import data CommitOnlyTx :: Type

foreign import newFlag :: Effect CancelFlag
foreign import readFlag :: CancelFlag -> Effect Boolean
foreign import newQueue :: Effect OrderedQueue
foreign import greetAsync :: String -> EffectFnAff String
foreign import asyncNoErr :: Int -> EffectFnAff Int
foreign import fastSyncAff :: String -> EffectFnAff String
foreign import orderedPush :: OrderedQueue -> String -> EffectFnAff String
foreign import waitCoopCancel :: CancelFlag -> EffectFnAff String
foreign import waitCoopOneshot :: CancelFlag -> EffectFnAff String
foreign import waitCoopAtomic :: CancelFlag -> EffectFnAff String
foreign import waitAutoAbort :: CancelFlag -> EffectFnAff String
foreign import startStream :: Array String -> (String -> Effect Unit) -> EffectFnAff Unit
foreign import startStreamCountAck :: Array String -> CancelFlag -> (String -> Effect Unit) -> EffectFnAff Unit
foreign import newAsyncClient :: Int -> Effect AsyncClient
foreign import asyncStep :: AsyncClient -> Int -> EffectFnAff Int
foreign import peekAsyncClientSync :: AsyncClient -> Effect Int
foreign import asyncMerge :: AsyncClient -> AsyncClient -> EffectFnAff Int
foreign import beginTx :: CancelFlag -> Effect Tx
foreign import queryTx :: Tx -> String -> EffectFnAff String
foreign import slowQueryTx :: Tx -> EffectFnAff String
foreign import commitTx :: Tx -> EffectFnAff String
foreign import rollbackTx :: Tx -> EffectFnAff Unit
foreign import newCommitOnly :: String -> Effect CommitOnlyTx
foreign import appendCommitOnly :: CommitOnlyTx -> String -> Effect Unit
foreign import finishCommitOnly :: CommitOnlyTx -> EffectFnAff String
foreign import startStreamIdiomatic :: Array String -> EffectFn1 String Unit -> EffectFnAff Unit
foreign import startStreamIdiomaticAck :: Array String -> CancelFlag -> EffectFn1 String Unit -> EffectFnAff Unit
foreign import boxedFuturePush :: OrderedQueue -> String -> EffectFnAff String
foreign import routeAny :: forall a. (a -> Either String Int) -> a -> Either String Int
