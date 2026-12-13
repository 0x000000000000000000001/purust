-- | Interned `ExprType` DAG binary encoder and decoder for native cache files.
module Purust.Cache.Wire.ExprType
  ( WireReader
  , openWireReader
  , wireReaderAtEnd
  , writeExprType
  , readExprType
  ) where

import Prelude

import Data.Array as Array
import Data.List (List(..))
import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (Maybe(..))
import Data.Tuple (Tuple(..))
import Effect (Effect)
import PureScript.Backend.Optimizer.CoreFn (ExprType(..))
import Purust.Cache.Bin
  ( BinBytes
  , BinReader
  , BinWriter
  , beginTypeNode
  , binBytesOk
  , checkTypeStreamEnd
  , commitTypeNode
  , failReader
  , lookupTypePtr
  , newReader
  , readStr
  , readU8
  , readVarInt
  , readerAtEnd
  , readerOk
  , readerTypeCount
  , readerTypeStream
  , writeStr
  , writeTypeRef
  , writeU8
  )
import Purust.Cache.Wire.Primitives (readArray, readMaybe, writeArray, writeMaybe)

type WireReader =
  { r :: BinReader
  , types :: Array ExprType
  }

openWireReader :: BinBytes -> Effect (Maybe WireReader)
openWireReader bytes =
  if not (binBytesOk bytes) then pure Nothing
  else do
    r <- newReader bytes
    ok0 <- readerOk r
    if not ok0 then pure Nothing
    else do
      count <- readerTypeCount r
      types <-
        if count <= 0 then pure []
        else do
          ts <- readerTypeStream r
          decoded <- decodeTypeTable ts count
          checkTypeStreamEnd r
          pure decoded
      ok1 <- readerOk r
      pure (if ok1 then Just { r, types } else Nothing)

wireReaderAtEnd :: WireReader -> Effect Boolean
wireReaderAtEnd wr = readerAtEnd wr.r

writeExprType :: BinWriter -> ExprType -> Effect Unit
writeExprType w ty = do
  idx <- internExprType w ty
  writeTypeRef w idx

internExprType :: BinWriter -> ExprType -> Effect Int
internExprType w ty = do
  hit <- lookupTypePtr w ty
  if hit >= 0 then pure hit
  else encodeTypeNode w ty

mapEffectArray :: forall a b. (a -> Effect b) -> Array a -> Effect (Array b)
mapEffectArray f xs = go 0 Nil
  where
  n = Array.length xs
  go i acc
    | i >= n = pure (Array.reverse (Array.fromFoldable acc))
    | otherwise = case Array.index xs i of
        Nothing -> pure (Array.reverse (Array.fromFoldable acc))
        Just x -> do
          y <- f x
          go (i + 1) (Cons y acc)

encodeTypeNode :: BinWriter -> ExprType -> Effect Int
encodeTypeNode w ty = case ty of
  Int -> emitSimple 0
  Number -> emitSimple 1
  String -> emitSimple 2
  Char -> emitSimple 3
  Boolean -> emitSimple 4
  Unit -> emitSimple 5
  Any -> emitSimple 6
  TypeLevelString s -> emitWith \nw -> do
    writeU8 nw 7
    writeStr nw s
  Array t -> do
    id_ <- internExprType w t
    emitWith \nw -> do
      writeU8 nw 8
      writeTypeRef nw id_
  TypeVar s -> emitWith \nw -> do
    writeU8 nw 9
    writeStr nw s
  ADT name parts args -> do
    argIds <- mapEffectArray (internExprType w) args
    emitWith \nw -> do
      writeU8 nw 10
      writeStr nw name
      writeArray nw writeStr parts
      writeArray nw writeTypeRef argIds
  TypeApp fn args -> do
    fnId <- internExprType w fn
    argIds <- mapEffectArray (internExprType w) args
    emitWith \nw -> do
      writeU8 nw 11
      writeTypeRef nw fnId
      writeArray nw writeTypeRef argIds
  Func args ret -> do
    argIds <- mapEffectArray (internExprType w) args
    retId <- internExprType w ret
    emitWith \nw -> do
      writeU8 nw 12
      writeArray nw writeTypeRef argIds
      writeTypeRef nw retId
  _ -> encodeTypeNodeCompound w ty
  where
  emitSimple tag = emitWith \nw -> writeU8 nw tag
  emitWith fill = do
    nw <- beginTypeNode w
    fill nw
    commitTypeNode w ty

encodeTypeNodeCompound :: BinWriter -> ExprType -> Effect Int
encodeTypeNodeCompound w ty = case ty of
  Row fields tail -> do
    fieldIds <- mapEffectArray (\(Tuple k t) -> Tuple k <$> internExprType w t) fields
    tailId <- case tail of
      Nothing -> pure Nothing
      Just t -> Just <$> internExprType w t
    emitWith \nw -> do
      writeU8 nw 13
      writeArray nw
        ( \w' (Tuple k id_) -> do
            writeStr w' k
            writeTypeRef w' id_
        )
        fieldIds
      writeMaybe nw writeTypeRef tailId
  Record t -> do
    id_ <- internExprType w t
    emitWith \nw -> do
      writeU8 nw 14
      writeTypeRef nw id_
  ForAll vars t -> do
    tId <- internExprType w t
    emitWith \nw -> do
      writeU8 nw 15
      writeArray nw writeStr vars
      writeTypeRef nw tId
  TypeLam vars t -> do
    tId <- internExprType w t
    emitWith \nw -> do
      writeU8 nw 17
      writeArray nw writeStr vars
      writeTypeRef nw tId
  ConstrainedType cs t -> do
    cIds <- mapEffectArray
      (\(Tuple cls args) -> Tuple cls <$> mapEffectArray (internExprType w) args)
      cs
    tId <- internExprType w t
    emitWith \nw -> do
      writeU8 nw 16
      writeArray nw
        ( \w' (Tuple cls aIds) -> do
            writeArray w' writeStr cls
            writeArray w' writeTypeRef aIds
        )
        cIds
      writeTypeRef nw tId
  _ -> emitWith \nw -> writeU8 nw 6
  where
  emitWith fill = do
    nw <- beginTypeNode w
    fill nw
    commitTypeNode w ty

decodeTypeTable :: BinReader -> Int -> Effect (Array ExprType)
decodeTypeTable r count = go 0 Map.empty
  where
  go i acc
    | i >= count = pure (Array.fromFoldable (Map.values acc))
    | otherwise = do
        ok <- readerOk r
        if not ok then pure []
        else do
          ty <- decodeTypeNode r acc
          go (i + 1) (Map.insert i ty acc)

decodeTypeNode :: BinReader -> Map Int ExprType -> Effect ExprType
decodeTypeNode r seen = readU8 r >>= case _ of
  0 -> pure Int
  1 -> pure Number
  2 -> pure String
  3 -> pure Char
  4 -> pure Boolean
  5 -> pure Unit
  6 -> pure Any
  7 -> TypeLevelString <$> readStr r
  8 -> Array <$> readRef r
  9 -> TypeVar <$> readStr r
  10 -> do
    name <- readStr r
    parts <- readArray r readStr
    args <- readArray r readRef
    pure (ADT name parts args)
  11 -> do
    fn <- readRef r
    args <- readArray r readRef
    pure (TypeApp fn args)
  12 -> do
    args <- readArray r readRef
    ret <- readRef r
    pure (Func args ret)
  13 -> do
    fields <- readArray r \r' -> do
      k <- readStr r'
      v <- readRef r'
      pure (Tuple k v)
    tail <- readMaybe r readRef
    pure (Row fields tail)
  14 -> Record <$> readRef r
  15 -> do
    vars <- readArray r readStr
    t <- readRef r
    pure (ForAll vars t)
  16 -> do
    cs <- readArray r \r' -> do
      cls <- readArray r' readStr
      args <- readArray r' readRef
      pure (Tuple cls args)
    t <- readRef r
    pure (ConstrainedType cs t)
  17 -> do
    vars <- readArray r readStr
    t <- readRef r
    pure (TypeLam vars t)
  _ -> do
    failReader r
    pure Any
  where
  readRef r' = do
    idx <- readVarInt r'
    case Map.lookup idx seen of
      Just ty -> pure ty
      Nothing -> do
        failReader r'
        pure Any

readExprType :: WireReader -> Effect ExprType
readExprType wr = do
  idx <- readVarInt wr.r
  case Array.index wr.types idx of
    Just ty -> pure ty
    Nothing -> do
      failReader wr.r
      pure Any
