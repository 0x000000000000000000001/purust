-- | Binary wire primitives, string interning, ExprType DAG table, sectioned
-- | cache I/O, and thread-safe runtime state for the native module cache.
module Purust.Cache.Bin
  ( BinWriter
  , BinReader
  , BinBytes
  , TypeHashCache
  , LiveState
  , ImplMemo
  , newWriter
  , newTypeHashCache
  , newHashWriter
  , writeU8
  , writeVarInt
  , writeF64
  , writeStr
  , writeTypeRef
  , finishWriter
  , lookupTypePtr
  , beginTypeNode
  , commitTypeNode
  , newReader
  , readerTypeCount
  , readerTypeStream
  , checkTypeStreamEnd
  , readU8
  , readVarInt
  , readF64
  , readStr
  , readerOk
  , readerAtEnd
  , failReader
  , binBytesOk
  , saveCacheFile
  , loadCacheMeta
  , loadCacheCode
  , loadCacheImpl
  , removeCacheFile
  , readBinFile
  , writeBinFileAtomic
  , fileMatchesSha256
  , sha256Utf8
  , sha256BinBytes
  , exeFingerprint
  , fileStamp
  , newLiveState
  , freezeLiveState
  , setOwnerImplHashes
  , lookupImplHash
  , setOwnerIfaceHash
  , lookupIfaceHash
  , recordHit
  , wasHit
  , newImplMemo
  , getOrLoad
  ) where

import Prelude

import Effect (Effect)
import PureScript.Backend.Optimizer.CoreFn (ExprType)

foreign import data BinWriter :: Type
foreign import data BinReader :: Type
foreign import data BinBytes :: Type
foreign import data TypeHashCache :: Type
foreign import data LiveState :: Type
foreign import data ImplMemo :: Type

foreign import newWriter :: Effect BinWriter
foreign import newTypeHashCache :: Effect TypeHashCache
foreign import newHashWriter :: TypeHashCache -> Effect BinWriter
foreign import writeU8 :: BinWriter -> Int -> Effect Unit
foreign import writeVarInt :: BinWriter -> Int -> Effect Unit
foreign import writeF64 :: BinWriter -> Number -> Effect Unit
foreign import writeStr :: BinWriter -> String -> Effect Unit
foreign import writeTypeRef :: BinWriter -> Int -> Effect Unit
foreign import finishWriter :: BinWriter -> Effect BinBytes

foreign import lookupTypePtr :: BinWriter -> ExprType -> Effect Int
foreign import beginTypeNode :: BinWriter -> Effect BinWriter
foreign import commitTypeNode :: BinWriter -> ExprType -> Effect Int

foreign import newReader :: BinBytes -> Effect BinReader
foreign import readerTypeCount :: BinReader -> Effect Int
foreign import readerTypeStream :: BinReader -> Effect BinReader
foreign import checkTypeStreamEnd :: BinReader -> Effect Unit
foreign import readU8 :: BinReader -> Effect Int
foreign import readVarInt :: BinReader -> Effect Int
foreign import readF64 :: BinReader -> Effect Number
foreign import readStr :: BinReader -> Effect String
foreign import readerOk :: BinReader -> Effect Boolean
foreign import readerAtEnd :: BinReader -> Effect Boolean
foreign import failReader :: BinReader -> Effect Unit
foreign import binBytesOk :: BinBytes -> Boolean

foreign import saveCacheFile
  :: String -> String -> String -> BinBytes -> BinBytes -> BinBytes -> Effect Boolean

foreign import loadCacheMeta :: String -> String -> String -> Effect BinBytes
foreign import loadCacheCode :: String -> String -> String -> Effect BinBytes
foreign import loadCacheImpl :: String -> String -> String -> Effect BinBytes
foreign import removeCacheFile :: String -> String -> Effect Unit
foreign import readBinFile :: String -> Effect BinBytes
foreign import writeBinFileAtomic :: String -> BinBytes -> Effect Boolean
foreign import fileMatchesSha256 :: String -> String -> Effect Boolean
foreign import sha256Utf8 :: String -> String
foreign import sha256BinBytes :: BinBytes -> String
foreign import exeFingerprint :: Effect String
foreign import fileStamp :: String -> Effect String

foreign import newLiveState :: Effect LiveState
foreign import freezeLiveState :: LiveState -> Effect Unit
foreign import setOwnerImplHashes
  :: LiveState -> String -> Array String -> Array String -> Effect Unit
foreign import lookupImplHash :: LiveState -> String -> String -> Effect String
foreign import setOwnerIfaceHash :: LiveState -> String -> String -> Effect Unit
foreign import lookupIfaceHash :: LiveState -> String -> Effect String
foreign import recordHit :: LiveState -> String -> Effect Unit
foreign import wasHit :: LiveState -> String -> Effect Boolean

foreign import newImplMemo :: Effect ImplMemo
foreign import getOrLoadImpl :: forall a. ImplMemo -> String -> (Unit -> Effect a) -> Effect a

getOrLoad :: forall a. ImplMemo -> String -> (Unit -> Effect a) -> Effect a
getOrLoad = getOrLoadImpl
