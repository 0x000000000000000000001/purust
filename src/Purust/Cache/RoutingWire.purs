-- | Binary wire codecs and deterministic hashing for Phase 8 cross-module
-- | `PureFnInfo` summaries and compact `GpuExportMod` slices in `.purust-cache`.
module Purust.Cache.RoutingWire
  ( writePureFns
  , readPureFns
  , writeGpuExportMod
  , readGpuExportMod
  , writeSTWorkers
  , readSTWorkers
  , writeStringIntoFns
  , readStringIntoFns
  , writeStrBuilderWorkers
  , readStrBuilderWorkers
  , insertMaybeGpuExport
  , transitiveDepOwners
  ) where

import Prelude

import Data.Array as Array
import Data.Foldable (foldl)
import Data.List (List(..), (:))
import Data.List as List
import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe)
import Data.Newtype (unwrap)
import Data.Set as Set
import Data.Tuple (Tuple(..))
import Effect (Effect)
import PureScript.Backend.Optimizer.CoreFn (DataConstructor, DataDecl, Ident(..), ModuleName(..))
import Purust.Cache.Bin (BinReader, BinWriter, failReader, readStr, readU8, readVarInt, writeStr, writeU8, writeVarInt)
import Purust.Cache.Wire.ExprType (WireReader, readExprType, writeExprType)
import Purust.Cache.Wire.Primitives (readArray, readBool, readMap, readMaybe, readSet, writeArray, writeBool, writeMap, writeMaybe, writeSet)
import Purust.Cache.Wire.Syntax (readNeutralExpr, writeNeutralExpr)
import Purust.CodeGen.Array.RoutingTypes (GpuExportMod, PureFnInfo, STArrElemKind(..), STWorkerParam, STWorkerRetKind(..), STWorkerSpec, StrBuilderWorkerSpec, StringIntoSpec)

writePureFnInfo :: BinWriter -> PureFnInfo -> Effect Unit
writePureFnInfo w info = do
  writeVarInt w info.cost
  writeBool w info.hasLoop
  writeBool w info.sendSyncRc
  writeBool w info.sendSyncArc
  writeBool w info.wgslEligible

readPureFnInfo :: BinReader -> Effect PureFnInfo
readPureFnInfo r = do
  cost <- readVarInt r
  hasLoop <- readBool r
  sendSyncRc <- readBool r
  sendSyncArc <- readBool r
  wgslEligible <- readBool r
  pure { cost, hasLoop, sendSyncRc, sendSyncArc, wgslEligible }

writePureFns :: BinWriter -> Map String PureFnInfo -> Effect Unit
writePureFns w = writeMap w writeStr writePureFnInfo

readPureFns :: BinReader -> Effect (Map String PureFnInfo)
readPureFns r = readMap r readStr readPureFnInfo

writeDataCtor :: BinWriter -> DataConstructor -> Effect Unit
writeDataCtor w c = do
  writeStr w c.name
  writeArray w writeExprType c.fields

readDataCtor :: WireReader -> Effect DataConstructor
readDataCtor wr = do
  name <- readStr wr.r
  fields <- readArray wr.r (\_ -> readExprType wr)
  pure { name, fields }

writeDataDecl :: BinWriter -> DataDecl -> Effect Unit
writeDataDecl w d = do
  writeStr w d.name
  writeArray w writeStr d.vars
  writeArray w writeDataCtor d.constructors

readDataDecl :: WireReader -> Effect DataDecl
readDataDecl wr = do
  name <- readStr wr.r
  vars <- readArray wr.r readStr
  constructors <- readArray wr.r (\_ -> readDataCtor wr)
  pure { name, vars, constructors }

writeGpuExportMod :: BinWriter -> Maybe GpuExportMod -> Effect Unit
writeGpuExportMod w = writeMaybe w \w' g -> do
  let ModuleName mn = g.name
  writeStr w' mn
  writeArray w' writeDataDecl g.dataDecls
  writeArray w' (\w'' (Tuple (Ident n) expr) -> writeStr w'' n *> writeNeutralExpr w'' expr) g.bindings
  writeMap w' writeStr writeExprType g.arities
  writeSet w' writeStr g.newtypeTypes
  writeSet w' writeStr g.newtypeCtors

readGpuExportMod :: WireReader -> Effect (Maybe GpuExportMod)
readGpuExportMod wr = readMaybe wr.r \_ -> do
  mn <- readStr wr.r
  dataDecls <- readArray wr.r (\_ -> readDataDecl wr)
  bindings <- readArray wr.r (\_ -> do
    n <- readStr wr.r
    expr <- readNeutralExpr wr
    pure (Tuple (Ident n) expr)
  )
  arities <- readMap wr.r readStr (\_ -> readExprType wr)
  newtypeTypes <- readSet wr.r readStr
  newtypeCtors <- readSet wr.r readStr
  pure { name: ModuleName mn, dataDecls, bindings, arities, newtypeTypes, newtypeCtors }

writeSTArrElemKind :: BinWriter -> STArrElemKind -> Effect Unit
writeSTArrElemKind w = case _ of
  STArrInt -> writeU8 w 0
  STArrNumber -> writeU8 w 1
  STArrBool -> writeU8 w 2
  STArrBoxed -> writeU8 w 3
  STArrAdt mn fqn inner -> do
    writeU8 w 4
    writeStr w mn
    writeArray w writeStr fqn
    writeStr w inner
  STArrByte -> writeU8 w 5
  STArrByteGuard -> writeU8 w 0

readSTArrElemKind :: BinReader -> Effect STArrElemKind
readSTArrElemKind r = readU8 r >>= case _ of
  0 -> pure STArrInt
  1 -> pure STArrNumber
  2 -> pure STArrBool
  3 -> pure STArrBoxed
  4 -> STArrAdt <$> readStr r <*> readArray r readStr <*> readStr r
  5 -> pure STArrByte
  _ -> failReader r *> pure STArrBoxed

writeSTWorkerParam :: BinWriter -> STWorkerParam -> Effect Unit
writeSTWorkerParam w p = do
  writeVarInt w p.paramIdx
  writeSTArrElemKind w p.elemKind
  writeBool w p.readOnly

readSTWorkerParam :: BinReader -> Effect STWorkerParam
readSTWorkerParam r = do
  paramIdx <- readVarInt r
  elemKind <- readSTArrElemKind r
  readOnly <- readBool r
  pure { paramIdx, elemKind, readOnly }

writeSTWorkerRetKind :: BinWriter -> STWorkerRetKind -> Effect Unit
writeSTWorkerRetKind w = case _ of
  STRetBoxed -> writeU8 w 0
  STRetScalar t -> writeU8 w 1 *> writeExprType w t
  STRetRecord fs -> writeU8 w 2 *> writeArray w (\w' (Tuple k t) -> writeStr w' k *> writeExprType w' t) fs

readSTWorkerRetKind :: WireReader -> Effect STWorkerRetKind
readSTWorkerRetKind wr = readU8 wr.r >>= case _ of
  0 -> pure STRetBoxed
  1 -> STRetScalar <$> readExprType wr
  2 -> STRetRecord <$> readArray wr.r (\r' -> Tuple <$> readStr r' <*> readExprType wr)
  _ -> failReader wr.r *> pure STRetBoxed

writeSTWorkerSpec :: BinWriter -> STWorkerSpec -> Effect Unit
writeSTWorkerSpec w s = do
  writeStr w s.workerName
  writeVarInt w s.arity
  writeSet w writeVarInt s.borrowedRefParams
  writeArray w writeSTWorkerParam s.stParams
  writeSTWorkerRetKind w s.retKind
  writeBool w s.hasByteWorker

readSTWorkerSpec :: WireReader -> Effect STWorkerSpec
readSTWorkerSpec wr = do
  workerName <- readStr wr.r
  arity <- readVarInt wr.r
  borrowedRefParams <- readSet wr.r readVarInt
  stParams <- readArray wr.r readSTWorkerParam
  retKind <- readSTWorkerRetKind wr
  hasByteWorker <- readBool wr.r
  pure { workerName, arity, captures: [], borrowedRefCaps: Set.empty, borrowedRefParams, stParams, borrowedAdtParam: Nothing, retKind, hasByteWorker }

writeSTWorkers :: BinWriter -> Map String STWorkerSpec -> Effect Unit
writeSTWorkers w = writeMap w writeStr writeSTWorkerSpec

readSTWorkers :: WireReader -> Effect (Map String STWorkerSpec)
readSTWorkers wr = readMap wr.r readStr (\_ -> readSTWorkerSpec wr)

writeStringIntoSpec :: BinWriter -> StringIntoSpec -> Effect Unit
writeStringIntoSpec w s = do
  writeVarInt w s.arity
  writeStr w s.fnPath
  writeBool w s.isPublic
  writeMaybe w (\w' st -> writeSet w' writeVarInt st) s.strBorrow
  writeSet w writeVarInt s.valBorrow
  writeArray w writeVarInt s.asciiIdxs

readStringIntoSpec :: BinReader -> Effect StringIntoSpec
readStringIntoSpec r = do
  arity <- readVarInt r
  fnPath <- readStr r
  isPublic <- readBool r
  strBorrow <- readMaybe r (\r' -> readSet r' readVarInt)
  valBorrow <- readSet r readVarInt
  asciiIdxs <- readArray r readVarInt
  pure { arity, fnPath, isPublic, adtBorrow: Nothing, strBorrow, valBorrow, asciiIdxs }

writeStringIntoFns :: BinWriter -> Map String StringIntoSpec -> Effect Unit
writeStringIntoFns w = writeMap w writeStr writeStringIntoSpec

readStringIntoFns :: BinReader -> Effect (Map String StringIntoSpec)
readStringIntoFns r = readMap r readStr readStringIntoSpec

writeStrBuilderWorkerSpec :: BinWriter -> StrBuilderWorkerSpec -> Effect Unit
writeStrBuilderWorkerSpec w s = do
  writeStr w s.workerName
  writeVarInt w s.arity
  writeVarInt w s.sbParamIdx
  writeArray w writeSTWorkerParam s.otherStParams
  writeSet w writeVarInt s.borrowedRefParams
  writeBool w s.discardsRet

readStrBuilderWorkerSpec :: BinReader -> Effect StrBuilderWorkerSpec
readStrBuilderWorkerSpec r = do
  workerName <- readStr r
  arity <- readVarInt r
  sbParamIdx <- readVarInt r
  otherStParams <- readArray r readSTWorkerParam
  borrowedRefParams <- readSet r readVarInt
  discardsRet <- readBool r
  pure { workerName, arity, sbParamIdx, otherStParams, borrowedAdtParam: Nothing, borrowedRefParams, captures: [], discardsRet }

writeStrBuilderWorkers :: BinWriter -> Map String StrBuilderWorkerSpec -> Effect Unit
writeStrBuilderWorkers w = writeMap w writeStr writeStrBuilderWorkerSpec

readStrBuilderWorkers :: BinReader -> Effect (Map String StrBuilderWorkerSpec)
readStrBuilderWorkers r = readMap r readStr readStrBuilderWorkerSpec

insertMaybeGpuExport :: Maybe GpuExportMod -> Map String GpuExportMod -> Map String GpuExportMod
insertMaybeGpuExport mb m = case mb of
  Just g -> Map.insert (unwrap g.name) g m
  Nothing -> m

transitiveDepOwners :: Map String (Array String) -> Array String -> Array String
transitiveDepOwners depsByMod seeds =
  Array.fromFoldable (go (Set.fromFoldable seeds) (List.fromFoldable seeds))
  where
  go seen = case _ of
    Nil -> seen
    Cons cur tail ->
      let
        nextDeps = fromMaybe [] (Map.lookup cur depsByMod)
        step acc d =
          if Set.member d acc.s then acc
          else { s: Set.insert d acc.s, q: d : acc.q }
        res = foldl step { s: seen, q: tail } nextDeps
      in go res.s res.q
