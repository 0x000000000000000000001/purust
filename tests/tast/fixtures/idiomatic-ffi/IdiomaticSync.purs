module IdiomaticSync where

import Prelude
import Data.Either (Either)
import Data.Function.Uncurried (Fn2)
import Data.Maybe (Maybe)
import Data.Nullable (Nullable)
import Data.Tuple (Tuple)
import Effect (Effect)
import Effect.Uncurried (EffectFn1, EffectFn2)

foreign import data CounterHandle :: Type
foreign import data BoxHandle :: Type -> Type
foreign import data MutCounter :: Type
foreign import data Hasher :: Type
foreign import data CloneCounter :: Type
foreign import data OneShotToken :: Type
foreign import data CopyId :: Type

type IntBox = BoxHandle Int

type Inner =
  { retryCount :: Int
  , enabled :: Boolean
  }

type Outer =
  { displayName :: String
  , inner :: Inner
  , tags :: Array String
  }

foreign import greeting :: String
foreign import magicNumber :: Int
foreign import singleton :: CounterHandle
foreign import add :: Int -> Int -> Int
foreign import echoUtf8 :: String -> String
foreign import roundTripRaw :: String -> String
foreign import maybeDouble :: Maybe Int -> Maybe Int
foreign import nullableLen :: Nullable String -> Nullable Int
foreign import parsePositive :: Int -> Either String Int
foreign import sumSlice :: Array Int -> Int
foreign import upperAll :: Array String -> Array String
foreign import transformRecord :: Outer -> Outer
foreign import match :: String -> String
foreign import loop :: Int -> Int
foreign import self :: Int -> Int
foreign import super :: String -> String
foreign import crate :: Int -> Int
foreign import firstOr :: forall a. a -> Array a -> a
foreign import swapPair :: forall a b. Tuple a b -> Tuple b a
foreign import mapItems :: forall a b. (a -> b) -> Array a -> Array b
foreign import splitLabel :: Tuple String Int -> Tuple Int String
foreign import nextTick :: Effect Int
foreign import newHandle :: Int -> Effect CounterHandle
foreign import bumpHandle :: CounterHandle -> Int -> Effect Int
foreign import readHandle :: CounterHandle -> Effect Int
foreign import fallibleEffect :: Boolean -> Effect String
foreign import voidEffect :: Effect Unit
foreign import makeIntBox :: Int -> Effect IntBox
foreign import readIntBox :: IntBox -> Effect Int
foreign import uncurriedAdd :: Fn2 Int Int Int
foreign import uncurriedBoom :: EffectFn2 Boolean String String
foreign import invokeEffectCb :: (String -> Effect Int) -> String -> Effect Int
foreign import invokeEffectFn1 :: EffectFn1 String Unit -> String -> Effect Unit
foreign import invokePureCb :: (Int -> Int) -> Int -> Int
foreign import aliasedResult :: Boolean -> Effect Int
foreign import newMutCounter :: Int -> String -> Effect MutCounter
foreign import bumpMut :: MutCounter -> Int -> Effect Int
foreign import readMut :: MutCounter -> Effect Int
foreign import peekLabel :: MutCounter -> Effect String
foreign import peekHistory :: MutCounter -> Effect (Array Int)
foreign import peekBytes :: MutCounter -> Effect (Array Int)
foreign import maybeBumpMut :: Maybe MutCounter -> Int -> Effect Int
foreign import checkedBumpMut :: MutCounter -> Int -> Effect Int
foreign import mergeMut :: MutCounter -> MutCounter -> Effect Int
foreign import withMutCallback :: MutCounter -> Effect Unit -> Effect Unit
foreign import newHasher :: Effect Hasher
foreign import updateHasher :: Hasher -> String -> Effect Unit
foreign import peekHasherLen :: Hasher -> Effect Int
foreign import finalizeHasher :: Hasher -> Effect String
foreign import newCloneCounter :: Int -> Effect CloneCounter
foreign import bumpCloneCounter :: CloneCounter -> Effect Unit
foreign import snapshotCloneCounter :: CloneCounter -> Effect Int
foreign import newOneShot :: String -> Effect OneShotToken
foreign import claimOneShot :: OneShotToken -> Effect String
foreign import newCopyId :: Int -> Effect CopyId
foreign import readCopyId :: CopyId -> Effect Int
foreign import cowSliceToBox :: Array Int -> Array Int
foreign import asRefSliceToIter :: Array Int -> Array Int
foreign import iterSliceToVec :: Array Int -> Array Int
foreign import smartSlicesLen :: Array Int -> Array Int -> Array Int -> Int
foreign import cowStrToBox :: String -> String
foreign import asRefIntoStr :: String -> String -> String
foreign import sumF64Slice :: Array Number -> Number
foreign import utf16Echo :: String -> String
foreign import sumU16Array :: Array Int -> Int
foreign import chooseEither :: (String -> Either String Int) -> (Int -> Either String Int) -> Int -> Either String Int
foreign import opaqueApply :: forall a b. (a -> b) -> a -> b


