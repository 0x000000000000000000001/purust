-- | Primitive binary wire combinators shared across native cache serializers.
module Purust.Cache.Wire.Primitives
  ( writeBool
  , readBool
  , writeMaybe
  , readMaybe
  , writeArray
  , readArray
  , readNea
  , writeMap
  , readMap
  , writeSet
  , readSet
  , writeQualIdent
  , readQualIdent
  , writeCtorType
  , readCtorType
  ) where

import Prelude

import Data.Array as Array
import Data.Array.NonEmpty (NonEmptyArray)
import Data.Array.NonEmpty as NonEmptyArray
import Data.List (List(..))
import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (Maybe(..))
import Data.Set (Set)
import Data.Set as Set
import Data.Tuple (Tuple(..))
import Effect (Effect, foreachE)
import PureScript.Backend.Optimizer.CoreFn
  ( ConstructorType(..)
  , Ident(..)
  , ModuleName(..)
  , Qualified(..)
  )
import Purust.Cache.Bin
  ( BinReader
  , BinWriter
  , failReader
  , readStr
  , readU8
  , readVarInt
  , readerOk
  , writeStr
  , writeU8
  , writeVarInt
  )

writeBool :: BinWriter -> Boolean -> Effect Unit
writeBool w b = writeU8 w (if b then 1 else 0)

readBool :: BinReader -> Effect Boolean
readBool r = readU8 r >>= case _ of
  0 -> pure false
  1 -> pure true
  _ -> do
    failReader r
    pure false

writeMaybe :: forall a. BinWriter -> (BinWriter -> a -> Effect Unit) -> Maybe a -> Effect Unit
writeMaybe w f = case _ of
  Nothing -> writeU8 w 0
  Just x -> do
    writeU8 w 1
    f w x

readMaybe :: forall a. BinReader -> (BinReader -> Effect a) -> Effect (Maybe a)
readMaybe r f = readU8 r >>= case _ of
  0 -> pure Nothing
  1 -> Just <$> f r
  _ -> do
    failReader r
    pure Nothing

writeArray :: forall a. BinWriter -> (BinWriter -> a -> Effect Unit) -> Array a -> Effect Unit
writeArray w f xs = do
  writeVarInt w (Array.length xs)
  foreachE xs (f w)

readArray :: forall a. BinReader -> (BinReader -> Effect a) -> Effect (Array a)
readArray r f = do
  n <- readVarInt r
  if n < 0 then do
    failReader r
    pure []
  else if n == 0 then pure []
  else go n 0 Nil
  where
  go n i acc
    | i >= n = pure (Array.reverse (Array.fromFoldable acc))
    | otherwise = do
        ok <- readerOk r
        if not ok then pure []
        else do
          x <- f r
          go n (i + 1) (Cons x acc)

readNea :: forall a. BinReader -> a -> (BinReader -> Effect a) -> Effect (NonEmptyArray a)
readNea r fallback f = do
  xs <- readArray r f
  case NonEmptyArray.fromArray xs of
    Just nea -> pure nea
    Nothing -> do
      failReader r
      pure (NonEmptyArray.singleton fallback)

writeMap
  :: forall k v
   . BinWriter
  -> (BinWriter -> k -> Effect Unit)
  -> (BinWriter -> v -> Effect Unit)
  -> Map k v
  -> Effect Unit
writeMap w fk fv m = writeArray w writeEntry (Map.toUnfoldable m :: Array _)
  where
  writeEntry w' (Tuple k v) = do
    fk w' k
    fv w' v

readMap
  :: forall k v
   . Ord k
  => BinReader
  -> (BinReader -> Effect k)
  -> (BinReader -> Effect v)
  -> Effect (Map k v)
readMap r fk fv = Map.fromFoldable <$> readArray r readEntry
  where
  readEntry r' = do
    k <- fk r'
    v <- fv r'
    pure (Tuple k v)

writeSet :: forall a. BinWriter -> (BinWriter -> a -> Effect Unit) -> Set a -> Effect Unit
writeSet w f s = writeArray w f (Set.toUnfoldable s :: Array _)

readSet :: forall a. Ord a => BinReader -> (BinReader -> Effect a) -> Effect (Set a)
readSet r f = Set.fromFoldable <$> readArray r f

writeQualIdent :: BinWriter -> Qualified Ident -> Effect Unit
writeQualIdent w (Qualified mbMod (Ident ident)) = do
  writeMaybe w (\w' (ModuleName m) -> writeStr w' m) mbMod
  writeStr w ident

readQualIdent :: BinReader -> Effect (Qualified Ident)
readQualIdent r = do
  mbMod <- readMaybe r (\r' -> ModuleName <$> readStr r')
  ident <- readStr r
  pure (Qualified mbMod (Ident ident))

writeCtorType :: BinWriter -> ConstructorType -> Effect Unit
writeCtorType w = writeU8 w <<< case _ of
  ProductType -> 0
  SumType -> 1

readCtorType :: BinReader -> Effect ConstructorType
readCtorType r = readU8 r >>= case _ of
  0 -> pure ProductType
  1 -> pure SumType
  _ -> do
    failReader r
    pure ProductType
