-- | Binary wire codecs for PBO `BackendAnalysis`, `Usage`, `DataTypeMeta`,
-- | and `ExternImpl` records.
module Purust.Cache.Wire.Analysis
  ( writeAnalysis
  , readAnalysis
  , writeExternImpl
  , readExternImpl
  ) where

import Prelude

import Data.Map as Map
import Data.Tuple (Tuple(..))
import Effect (Effect)
import PureScript.Backend.Optimizer.Analysis
  ( BackendAnalysis(..)
  , Capture(..)
  , Complexity(..)
  , ResultTerm(..)
  , Usage(..)
  )
import PureScript.Backend.Optimizer.CoreFn
  ( ConstructorType(..)
  , Ident(..)
  , Prop(..)
  , ProperName(..)
  )
import PureScript.Backend.Optimizer.Semantics (DataTypeMeta, ExternImpl(..))
import PureScript.Backend.Optimizer.Syntax (Level(..))
import Purust.Cache.Bin
  ( BinReader
  , BinWriter
  , failReader
  , readStr
  , readU8
  , readVarInt
  , writeStr
  , writeU8
  , writeVarInt
  )
import Purust.Cache.Wire.ExprType (WireReader, readExprType, writeExprType)
import Purust.Cache.Wire.Primitives
  ( readArray
  , readBool
  , readCtorType
  , readMap
  , readMaybe
  , readQualIdent
  , readSet
  , writeArray
  , writeBool
  , writeCtorType
  , writeMap
  , writeMaybe
  , writeQualIdent
  , writeSet
  )
import Purust.Cache.Wire.Syntax (readNeutralExpr, writeNeutralExpr)

writeUsage :: BinWriter -> Usage -> Effect Unit
writeUsage w (Usage u) = do
  writeVarInt w u.total
  writeU8 w case u.captured of
    CaptureNone -> 0
    CaptureBranch -> 1
    CaptureClosure -> 2
  writeSet w writeVarInt u.arities
  writeVarInt w u.call
  writeVarInt w u.access
  writeVarInt w u.case
  writeVarInt w u.update

readUsage :: BinReader -> Effect Usage
readUsage r = do
  total <- readVarInt r
  captured <- readU8 r >>= case _ of
    0 -> pure CaptureNone
    1 -> pure CaptureBranch
    2 -> pure CaptureClosure
    _ -> do
      failReader r
      pure CaptureNone
  arities <- readSet r readVarInt
  call <- readVarInt r
  access <- readVarInt r
  case_ <- readVarInt r
  update <- readVarInt r
  pure $ Usage { total, captured, arities, call, access, case: case_, update }

writeAnalysis :: BinWriter -> BackendAnalysis -> Effect Unit
writeAnalysis w (BackendAnalysis a) = do
  writeMap w (\w' (Level lvl) -> writeVarInt w' lvl) writeUsage a.usages
  writeVarInt w a.size
  writeU8 w case a.complexity of
    Trivial -> 0
    Deref -> 1
    KnownSize -> 2
    NonTrivial -> 3
  writeArray w writeUsage a.args
  writeBool w a.rewrite
  writeSet w writeQualIdent a.deps
  writeU8 w case a.result of
    KnownNeutral -> 0
    Unknown -> 1
  writeBool w a.externs

readAnalysis :: BinReader -> Effect BackendAnalysis
readAnalysis r = do
  usages <- readMap r (\r' -> Level <$> readVarInt r') readUsage
  size <- readVarInt r
  complexity <- readU8 r >>= case _ of
    0 -> pure Trivial
    1 -> pure Deref
    2 -> pure KnownSize
    3 -> pure NonTrivial
    _ -> do
      failReader r
      pure Trivial
  args <- readArray r readUsage
  rewrite <- readBool r
  deps <- readSet r readQualIdent
  result <- readU8 r >>= case _ of
    0 -> pure KnownNeutral
    1 -> pure Unknown
    _ -> do
      failReader r
      pure Unknown
  externs <- readBool r
  pure $ BackendAnalysis { usages, size, complexity, args, rewrite, deps, result, externs }

writeDataTypeMeta :: BinWriter -> DataTypeMeta -> Effect Unit
writeDataTypeMeta w dt = do
  writeMap w (\w' (Ident s) -> writeStr w' s) writeCtor dt.constructors
  writeVarInt w dt.size
  where
  writeCtor w' cm = do
    writeArray w' writeStr cm.fields
    writeVarInt w' cm.tag

readDataTypeMeta :: BinReader -> Effect DataTypeMeta
readDataTypeMeta r = do
  constructors <- readMap r (\r' -> Ident <$> readStr r') readCtor
  size <- readVarInt r
  pure { constructors, size }
  where
  readCtor r' = do
    fields <- readArray r' readStr
    tag <- readVarInt r'
    pure { fields, tag }

writeExternImpl :: BinWriter -> ExternImpl -> Effect Unit
writeExternImpl w = case _ of
  ExternExpr deps expr -> do
    writeU8 w 0
    writeArray w writeQualIdent deps
    writeNeutralExpr w expr
  ExternDict deps mbTy props -> do
    writeU8 w 1
    writeArray w writeQualIdent deps
    writeMaybe w writeExprType mbTy
    writeArray w writeDictProp props
  ExternCtor dt ct (ProperName pn) (Ident id_) fields -> do
    writeU8 w 2
    writeDataTypeMeta w dt
    writeCtorType w ct
    writeStr w pn
    writeStr w id_
    writeArray w writeStr fields
  where
  writeDictProp w' (Prop k (Tuple an expr)) = do
    writeStr w' k
    writeAnalysis w' an
    writeNeutralExpr w' expr

readExternImpl :: WireReader -> Effect ExternImpl
readExternImpl wr = readU8 wr.r >>= case _ of
  0 -> do
    deps <- readArray wr.r readQualIdent
    expr <- readNeutralExpr wr
    pure (ExternExpr deps expr)
  1 -> do
    deps <- readArray wr.r readQualIdent
    mbTy <- readMaybe wr.r (\_ -> readExprType wr)
    props <- readArray wr.r readDictProp
    pure (ExternDict deps mbTy props)
  2 -> do
    dt <- readDataTypeMeta wr.r
    ct <- readCtorType wr.r
    pn <- readStr wr.r
    id_ <- readStr wr.r
    fields <- readArray wr.r readStr
    pure (ExternCtor dt ct (ProperName pn) (Ident id_) fields)
  _ -> do
    failReader wr.r
    pure (ExternCtor { constructors: Map.empty, size: 0 } ProductType (ProperName "") (Ident "") [])
  where
  readDictProp r' = do
    k <- readStr r'
    an <- readAnalysis r'
    expr <- readNeutralExpr wr
    pure (Prop k (Tuple an expr))
