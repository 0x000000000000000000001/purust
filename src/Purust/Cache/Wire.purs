-- | Sectioned binary wire codecs for purust native module-cache metadata,
-- | emitted Rust payloads, PBO implementations, and Release global-state snapshots.
module Purust.Cache.Wire
  ( ImplHash
  , ReadImpl
  , ReadDirective
  , ReadIface
  , CachedFfiDirectEff
  , CachedMeta
  , CachedRust
  , GlobalCacheState
  , encodeMeta
  , decodeMeta
  , encodeRust
  , decodeRust
  , encodeImpls
  , decodeImpls
  , encodeGlobalState
  , decodeGlobalState
  , hashImplementations
  , hashInterface
  , emptyHeaderModule
  ) where

import Prelude

import Data.Array as Array
import Data.List (List(..))
import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (Maybe(..))
import Data.Set (Set)
import Data.Set as Set
import Data.Tuple (Tuple(..))
import Effect (Effect)
import PureScript.Backend.Optimizer.Convert (BackendImplementations, BackendModule)
import PureScript.Backend.Optimizer.CoreFn (ExprType, Ident(..), ModuleName, Qualified(..))
import PureScript.Backend.Optimizer.Semantics
  ( EvalRef(..)
  , InlineAccessor(..)
  , InlineDirective(..)
  , InlineDirectiveMap
  )
import PureScript.Backend.Optimizer.Syntax (Level(..))
import Purust.Analysis.ASTCollector (ShapeOccurrence)
import Purust.Analysis.RecordLayouts (RecordFieldKind(..), RecordRefFieldKind(..), TypedRecordLayouts(..), blockedEnumsOf, boxableRecordStructsOf, copyLayoutsOf, refLayoutsOf, wideMaybeFieldsOf)
import Purust.Cache.Bin
  ( BinBytes
  , BinReader
  , BinWriter
  , failReader
  , finishWriter
  , newHashWriter
  , newTypeHashCache
  , newWriter
  , readStr
  , readU8
  , readVarInt
  , sha256BinBytes
  , writeStr
  , writeU8
  , writeVarInt
  )
import Purust.Cache.RoutingWire (readGpuExportMod, readPureFns, readSTWorkers, readStrBuilderWorkers, readStringIntoFns, writeGpuExportMod, writePureFns, writeSTWorkers, writeStrBuilderWorkers, writeStringIntoFns)
import Purust.Cache.Wire.Analysis (readAnalysis, readExternImpl, writeAnalysis, writeExternImpl)
import Purust.CodeGen.Array.RoutingTypes (GpuExportMod, PureFnInfo, STWorkerSpec, StrBuilderWorkerSpec, StringIntoSpec)
import Purust.Cache.Wire.ExprType (WireReader, openWireReader, readExprType, wireReaderAtEnd, writeExprType)
import Purust.CodeGen.Types (UnboxedRetKind(..))
import Purust.Threading (FfiExportSummary, FfiThreadingSummary)
import Purust.Threading.Reachability (ModuleReachabilitySummary, ValueRef)
import Purust.Cache.Wire.Primitives
  ( readArray
  , readBool
  , readMap
  , readMaybe
  , readQualIdent
  , readSet
  , writeArray
  , writeBool
  , writeMap
  , writeMaybe
  , writeQualIdent
  , writeSet
  )

type ImplHash = { ident :: String, hash :: String }
type ReadImpl = { owner :: String, ident :: String, expectedHash :: String }
type ReadIface = { owner :: String, expectedHash :: String }

type ReadDirective =
  { owner :: String
  , ident :: String
  , expected :: Maybe (Map InlineAccessor InlineDirective)
  }

type CachedFfiDirectEff =
  { name :: String
  , effName :: String
  , argTypes :: Array ExprType
  , isST :: Boolean
  , borrowedRefParams :: Set Int
  }

type CachedMeta =
  { moduleName :: String
  , exports :: Array String
  , imports :: Array String
  , ffiThreadingReason :: Maybe String
  , reachability :: ModuleReachabilitySummary
  , ffiRecordStructs :: Array String
  , arities :: Map String ExprType
  , classFields :: Map String (Array (Tuple String ExprType))
  , valueEnums :: Set (Tuple String String)
  , uncurriedFns :: Set String
  , shapes :: Array ShapeOccurrence
  , postPboShapes :: Array ShapeOccurrence
  , classShapes :: Array String
  , classLabels :: Array String
  , strBorrowFns :: Map String (Set Int)
  , phantomFunctors :: Set String
  , ffiDirectEffs :: Array CachedFfiDirectEff
  , pureDirectEffs :: Array CachedFfiDirectEff
  , ffiPborrowFns :: Map String (Set Int)
  , rcPborrowFns :: Map String (Set Int)
  , unboxedRetFns :: Map String UnboxedRetKind
  , pureFns :: Map String PureFnInfo
  , gpuExport :: Maybe GpuExportMod
  , stWorkers :: Map String STWorkerSpec
  , stringIntoFns :: Map String StringIntoSpec
  , strBuilderWorkers :: Map String StrBuilderWorkerSpec
  , valBorrowFns :: Map String (Set Int)
  , monoSigHash :: String
  , recordTypesHash :: String
  , postPboDeclRefs :: Map String (Array ValueRef)
  , postPboWhole :: Boolean
  , postPboLiveDecls :: Set String
  , postPboExtDecls :: Set String
  , coreUsageTokens :: Array String
  , crateImports :: Array String
  , directDeps :: Array String
  , codeSize :: Int
  , cargo :: String
  , hasFfi :: Boolean
  , hasSpecAccessor :: Boolean
  , libRsSha :: String
  , cargoTomlSha :: String
  , interfaceHash :: String
  , globalLayoutHash :: String
  , directives :: InlineDirectiveMap
  , implHashes :: Array ImplHash
  , readImpls :: Array ReadImpl
  , readDirectives :: Array ReadDirective
  , depIfaces :: Array ReadIface
  }

type CachedRust =
  { code :: String
  , imports :: Array String
  , cargo :: String
  }

type GlobalCacheState =
  { contextKey :: String
  , monoSigByMod :: Map String String
  , recordTypesByMod :: Map String String
  , monoSpecIndex :: Map String (Set String)
  , crossMonoTagByMod :: Map String String
  , typedRecordLayouts :: TypedRecordLayouts
  }

emptyHeaderModule :: ModuleName -> InlineDirectiveMap -> BackendModule
emptyHeaderModule name directives =
  { name
  , comments: []
  , imports: Set.empty
  , dataTypes: Map.empty
  , bindings: []
  , exports: Set.empty
  , reExports: Set.empty
  , dataDecls: []
  , classDecls: []
  , foreign: Map.empty
  , implementations: Map.empty
  , directives
  }

writeEvalRef :: BinWriter -> EvalRef -> Effect Unit
writeEvalRef w = case _ of
  EvalExtern qi -> do
    writeU8 w 0
    writeQualIdent w qi
  EvalLocal mbId (Level lvl) -> do
    writeU8 w 1
    writeMaybe w (\w' (Ident s) -> writeStr w' s) mbId
    writeVarInt w lvl

readEvalRef :: BinReader -> Effect EvalRef
readEvalRef r = readU8 r >>= case _ of
  0 -> EvalExtern <$> readQualIdent r
  1 -> do
    mbId <- readMaybe r (\r' -> Ident <$> readStr r')
    lvl <- readVarInt r
    pure (EvalLocal mbId (Level lvl))
  _ -> do
    failReader r
    pure (EvalLocal Nothing (Level 0))

writeInlineAccessor :: BinWriter -> InlineAccessor -> Effect Unit
writeInlineAccessor w = case _ of
  InlineProp s -> do
    writeU8 w 0
    writeStr w s
  InlineSpineProp s -> do
    writeU8 w 1
    writeStr w s
  InlineRef -> writeU8 w 2

readInlineAccessor :: BinReader -> Effect InlineAccessor
readInlineAccessor r = readU8 r >>= case _ of
  0 -> InlineProp <$> readStr r
  1 -> InlineSpineProp <$> readStr r
  2 -> pure InlineRef
  _ -> do
    failReader r
    pure InlineRef

writeInlineDirective :: BinWriter -> InlineDirective -> Effect Unit
writeInlineDirective w = case _ of
  InlineDefault -> writeU8 w 0
  InlineNever -> writeU8 w 1
  InlineAlways -> writeU8 w 2
  InlineArity n -> do
    writeU8 w 3
    writeVarInt w n

readInlineDirective :: BinReader -> Effect InlineDirective
readInlineDirective r = readU8 r >>= case _ of
  0 -> pure InlineDefault
  1 -> pure InlineNever
  2 -> pure InlineAlways
  3 -> InlineArity <$> readVarInt r
  _ -> do
    failReader r
    pure InlineDefault

writeDirEntries :: BinWriter -> Map InlineAccessor InlineDirective -> Effect Unit
writeDirEntries w = writeMap w writeInlineAccessor writeInlineDirective

readDirEntries :: BinReader -> Effect (Map InlineAccessor InlineDirective)
readDirEntries r = readMap r readInlineAccessor readInlineDirective

writeShapeOcc :: BinWriter -> ShapeOccurrence -> Effect Unit
writeShapeOcc w occ = do
  writeBool w occ.literal
  writeStr w occ.shape

readShapeOcc :: BinReader -> Effect ShapeOccurrence
readShapeOcc r = do
  literal <- readBool r
  shape <- readStr r
  pure { literal, shape }

writeFfiDirectEff :: BinWriter -> CachedFfiDirectEff -> Effect Unit
writeFfiDirectEff w eff = do
  writeStr w eff.name
  writeStr w eff.effName
  writeArray w writeExprType eff.argTypes
  writeBool w eff.isST
  writeSet w writeVarInt eff.borrowedRefParams

readFfiDirectEff :: WireReader -> Effect CachedFfiDirectEff
readFfiDirectEff wr = do
  name <- readStr wr.r
  effName <- readStr wr.r
  argTypes <- readArray wr.r (\_ -> readExprType wr)
  isST <- readBool wr.r
  borrowedRefParams <- readSet wr.r readVarInt
  pure { name, effName, argTypes, isST, borrowedRefParams }

writeClassFields :: BinWriter -> Map String (Array (Tuple String ExprType)) -> Effect Unit
writeClassFields w = writeMap w writeStr \w' fs ->
  writeArray w' (\w'' (Tuple k ty) -> writeStr w'' k *> writeExprType w'' ty) fs

readClassFields :: WireReader -> Effect (Map String (Array (Tuple String ExprType)))
readClassFields wr = readMap wr.r readStr \r' ->
  readArray r' \r'' -> do
    k <- readStr r''
    ty <- readExprType wr
    pure (Tuple k ty)

writeRecordFieldKind :: BinWriter -> RecordFieldKind -> Effect Unit
writeRecordFieldKind w = case _ of
  FieldInt -> writeU8 w 0
  FieldNumber -> writeU8 w 1
  FieldBoolean -> writeU8 w 2
  FieldChar -> writeU8 w 3
  FieldValueEnum mn en cnt -> do
    writeU8 w 4
    writeStr w mn
    writeStr w en
    writeVarInt w cnt
  FieldRecord sn bytes align -> do
    writeU8 w 5
    writeStr w sn
    writeVarInt w bytes
    writeVarInt w align
  FieldFloat32 -> writeU8 w 6

readRecordFieldKind :: BinReader -> Effect RecordFieldKind
readRecordFieldKind r = readU8 r >>= case _ of
  0 -> pure FieldInt
  1 -> pure FieldNumber
  2 -> pure FieldBoolean
  3 -> pure FieldChar
  4 -> do
    mn <- readStr r
    en <- readStr r
    cnt <- readVarInt r
    pure (FieldValueEnum mn en cnt)
  5 -> do
    sn <- readStr r
    bytes <- readVarInt r
    align <- readVarInt r
    pure (FieldRecord sn bytes align)
  6 -> pure FieldFloat32
  _ -> do
    failReader r
    pure FieldInt

writeRecordRefFieldKind :: BinWriter -> RecordRefFieldKind -> Effect Unit
writeRecordRefFieldKind w = case _ of
  FieldString -> writeU8 w 0
  FieldBoxedRecord sn -> do
    writeU8 w 1
    writeStr w sn
  FieldPerceus -> writeU8 w 2
  FieldBoxedArray -> writeU8 w 3

readRecordRefFieldKind :: BinReader -> Effect RecordRefFieldKind
readRecordRefFieldKind r = readU8 r >>= case _ of
  0 -> pure FieldString
  1 -> FieldBoxedRecord <$> readStr r
  2 -> pure FieldPerceus
  3 -> pure FieldBoxedArray
  _ -> do
    failReader r
    pure FieldString

-- | Compute a deterministic SHA-256 fingerprint of a module's codegen-visible interface.
writeUnboxedRetKind :: BinWriter -> UnboxedRetKind -> Effect Unit
writeUnboxedRetKind w = case _ of
  UnboxedTuple t0 t1 -> writeU8 w 0 *> writeExprType w t0 *> writeExprType w t1
  UnboxedEither l r -> writeU8 w 1 *> writeExprType w l *> writeExprType w r
  UnboxedEitherTuple l t0 t1 -> writeU8 w 2 *> writeExprType w l *> writeExprType w t0 *> writeExprType w t1
  UnboxedMaybe t -> writeU8 w 3 *> writeExprType w t
  UnboxedRecord fs -> writeU8 w 4 *> writeArray w (\w' (Tuple k t) -> writeStr w' k *> writeExprType w' t) fs
  UnboxedStrArray -> writeU8 w 5
  _ -> writeU8 w 255

readUnboxedRetKind :: WireReader -> Effect UnboxedRetKind
readUnboxedRetKind wr = readU8 wr.r >>= case _ of
  0 -> UnboxedTuple <$> readExprType wr <*> readExprType wr
  1 -> UnboxedEither <$> readExprType wr <*> readExprType wr
  2 -> UnboxedEitherTuple <$> readExprType wr <*> readExprType wr <*> readExprType wr
  3 -> UnboxedMaybe <$> readExprType wr
  4 -> UnboxedRecord <$> readArray wr.r (\r' -> Tuple <$> readStr r' <*> readExprType wr)
  5 -> pure UnboxedStrArray
  _ -> failReader wr.r *> pure UnboxedStrArray

hashInterface
  :: Map String ExprType
  -> Map String (Array (Tuple String ExprType))
  -> Set (Tuple String String)
  -> Set String
  -> Map String (Set Int)
  -> Set String
  -> Array CachedFfiDirectEff
  -> Array CachedFfiDirectEff
  -> Map String (Set Int)
  -> Map String (Set Int)
  -> Map String UnboxedRetKind
  -> Map String PureFnInfo
  -> Maybe GpuExportMod
  -> Map String STWorkerSpec
  -> Map String StringIntoSpec
  -> Map String StrBuilderWorkerSpec
  -> Map String (Set Int)
  -> Effect String
hashInterface arities classFields valueEnums uncurriedFns strBorrowFns phantomFunctors ffiDirectEffs pureDirectEffs ffiPborrowFns rcPborrowFns unboxedRetFns pureFns gpuExport stWorkers stringIntoFns strBuilderWorkers valBorrowFns = do
  tc <- newTypeHashCache
  w <- newHashWriter tc
  writeMap w writeStr writeExprType arities
  writeClassFields w classFields
  writeSet w (\w' (Tuple a b) -> writeStr w' a *> writeStr w' b) valueEnums
  writeSet w writeStr uncurriedFns
  writeMap w writeStr (\w' s -> writeSet w' writeVarInt s) strBorrowFns
  writeSet w writeStr phantomFunctors
  writeArray w writeFfiDirectEff ffiDirectEffs
  writeArray w writeFfiDirectEff pureDirectEffs
  writeMap w writeStr (\w' s -> writeSet w' writeVarInt s) ffiPborrowFns
  writeMap w writeStr (\w' s -> writeSet w' writeVarInt s) rcPborrowFns
  writeMap w writeStr writeUnboxedRetKind unboxedRetFns
  writePureFns w pureFns
  writeGpuExportMod w gpuExport
  writeSTWorkers w stWorkers
  writeStringIntoFns w stringIntoFns
  writeStrBuilderWorkers w strBuilderWorkers
  writeMap w writeStr (\w' s -> writeSet w' writeVarInt s) valBorrowFns
  sha256BinBytes <$> finishWriter w

writeValueRef :: BinWriter -> ValueRef -> Effect Unit
writeValueRef w r = writeStr w r.mod *> writeStr w r.ident

readValueRef :: BinReader -> Effect ValueRef
readValueRef r = { mod: _, ident: _ } <$> readStr r <*> readStr r

writeFfiExportSummary :: BinWriter -> FfiExportSummary -> Effect Unit
writeFfiExportSummary w e = do
  writeStr w e.name
  writeStr w e.fullName
  writeBool w e.threaded
  writeArray w writeStr e.crates
  writeArray w (\w' hr -> writeStr w' hr.modKey *> writeStr w' hr.sym) e.helperRefs

readFfiExportSummary :: BinReader -> Effect FfiExportSummary
readFfiExportSummary r = do
  name <- readStr r
  fullName <- readStr r
  threaded <- readBool r
  crates <- readArray r readStr
  helperRefs <- readArray r \r' -> { modKey: _, sym: _ } <$> readStr r' <*> readStr r'
  pure { name, fullName, threaded, crates, helperRefs }

writeFfiThreadingSummary :: BinWriter -> FfiThreadingSummary -> Effect Unit
writeFfiThreadingSummary w s = do
  writeBool w s.canSplit
  writeBool w s.wholeThreaded
  writeArray w writeStr s.wholeCrates
  writeArray w writeFfiExportSummary s.exports

readFfiThreadingSummary :: BinReader -> Effect FfiThreadingSummary
readFfiThreadingSummary r = do
  canSplit <- readBool r
  wholeThreaded <- readBool r
  wholeCrates <- readArray r readStr
  exports <- readArray r readFfiExportSummary
  pure { canSplit, wholeThreaded, wholeCrates, exports }

writeReachability :: BinWriter -> ModuleReachabilitySummary -> Effect Unit
writeReachability w s = do
  writeStr w s.name
  writeArray w writeStr s.exports
  writeArray w writeStr s.foreignNames
  writeMap w writeStr (\w' vs -> writeArray w' writeValueRef vs) s.declRefs
  writeFfiThreadingSummary w s.ffiSummary

readReachability :: BinReader -> Effect ModuleReachabilitySummary
readReachability r = do
  name <- readStr r
  exports <- readArray r readStr
  foreignNames <- readArray r readStr
  declRefs <- readMap r readStr (\r' -> readArray r' readValueRef)
  ffiSummary <- readFfiThreadingSummary r
  pure { name, exports, foreignNames, declRefs, ffiSummary }

encodeMeta :: CachedMeta -> Effect BinBytes
encodeMeta m = do
  w <- newWriter
  writeStr w m.moduleName
  writeArray w writeStr m.exports
  writeArray w writeStr m.imports
  writeMaybe w writeStr m.ffiThreadingReason
  writeReachability w m.reachability
  writeArray w writeStr m.ffiRecordStructs
  writeMap w writeStr writeExprType m.arities
  writeClassFields w m.classFields
  writeSet w (\w' (Tuple a b) -> writeStr w' a *> writeStr w' b) m.valueEnums
  writeSet w writeStr m.uncurriedFns
  writeArray w writeShapeOcc m.shapes
  writeArray w writeShapeOcc m.postPboShapes
  writeArray w writeStr m.classShapes
  writeArray w writeStr m.classLabels
  writeMap w writeStr (\w' s -> writeSet w' writeVarInt s) m.strBorrowFns
  writeSet w writeStr m.phantomFunctors
  writeArray w writeFfiDirectEff m.ffiDirectEffs
  writeArray w writeFfiDirectEff m.pureDirectEffs
  writeMap w writeStr (\w' s -> writeSet w' writeVarInt s) m.ffiPborrowFns
  writeMap w writeStr (\w' s -> writeSet w' writeVarInt s) m.rcPborrowFns
  writeMap w writeStr writeUnboxedRetKind m.unboxedRetFns
  writePureFns w m.pureFns
  writeGpuExportMod w m.gpuExport
  writeSTWorkers w m.stWorkers
  writeStringIntoFns w m.stringIntoFns
  writeStrBuilderWorkers w m.strBuilderWorkers
  writeMap w writeStr (\w' s -> writeSet w' writeVarInt s) m.valBorrowFns
  writeStr w m.monoSigHash
  writeStr w m.recordTypesHash
  writeMap w writeStr (\w' vs -> writeArray w' writeValueRef vs) m.postPboDeclRefs
  writeBool w m.postPboWhole
  writeSet w writeStr m.postPboLiveDecls
  writeSet w writeStr m.postPboExtDecls
  writeArray w writeStr m.coreUsageTokens
  writeArray w writeStr m.crateImports
  writeArray w writeStr m.directDeps
  writeVarInt w m.codeSize
  writeStr w m.cargo
  writeBool w m.hasFfi
  writeBool w m.hasSpecAccessor
  writeStr w m.libRsSha
  writeStr w m.cargoTomlSha
  writeStr w m.interfaceHash
  writeStr w m.globalLayoutHash
  writeMap w writeEvalRef writeDirEntries m.directives
  writeArray w (\w' h -> writeStr w' h.ident *> writeStr w' h.hash) m.implHashes
  writeArray w (\w' ri -> writeStr w' ri.owner *> writeStr w' ri.ident *> writeStr w' ri.expectedHash) m.readImpls
  writeArray w (\w' rd -> writeStr w' rd.owner *> writeStr w' rd.ident *> writeMaybe w' writeDirEntries rd.expected) m.readDirectives
  writeArray w (\w' di -> writeStr w' di.owner *> writeStr w' di.expectedHash) m.depIfaces
  finishWriter w

decodeMeta :: BinBytes -> Effect (Maybe CachedMeta)
decodeMeta bytes = openWireReader bytes >>= case _ of
  Nothing -> pure Nothing
  Just wr -> do
    let r = wr.r
    moduleName <- readStr r
    exports <- readArray r readStr
    imports <- readArray r readStr
    ffiThreadingReason <- readMaybe r readStr
    reachability <- readReachability r
    ffiRecordStructs <- readArray r readStr
    arities <- readMap r readStr (\_ -> readExprType wr)
    classFields <- readClassFields wr
    valueEnums <- readSet r (\r' -> Tuple <$> readStr r' <*> readStr r')
    uncurriedFns <- readSet r readStr
    shapes <- readArray r readShapeOcc
    postPboShapes <- readArray r readShapeOcc
    classShapes <- readArray r readStr
    classLabels <- readArray r readStr
    strBorrowFns <- readMap r readStr (\r' -> readSet r' readVarInt)
    phantomFunctors <- readSet r readStr
    ffiDirectEffs <- readArray r (\_ -> readFfiDirectEff wr)
    pureDirectEffs <- readArray r (\_ -> readFfiDirectEff wr)
    ffiPborrowFns <- readMap r readStr (\r' -> readSet r' readVarInt)
    rcPborrowFns <- readMap r readStr (\r' -> readSet r' readVarInt)
    unboxedRetFns <- readMap r readStr (\_ -> readUnboxedRetKind wr)
    pureFns <- readPureFns r
    gpuExport <- readGpuExportMod wr
    stWorkers <- readSTWorkers wr
    stringIntoFns <- readStringIntoFns r
    strBuilderWorkers <- readStrBuilderWorkers r
    valBorrowFns <- readMap r readStr (\r' -> readSet r' readVarInt)
    monoSigHash <- readStr r
    recordTypesHash <- readStr r
    postPboDeclRefs <- readMap r readStr (\r' -> readArray r' readValueRef)
    postPboWhole <- readBool r
    postPboLiveDecls <- readSet r readStr
    postPboExtDecls <- readSet r readStr
    coreUsageTokens <- readArray r readStr
    crateImports <- readArray r readStr
    directDeps <- readArray r readStr
    codeSize <- readVarInt r
    cargo <- readStr r
    hasFfi <- readBool r
    hasSpecAccessor <- readBool r
    libRsSha <- readStr r
    cargoTomlSha <- readStr r
    interfaceHash <- readStr r
    globalLayoutHash <- readStr r
    directives <- readMap r readEvalRef readDirEntries
    implHashes <- readArray r \r' -> do
      ident <- readStr r'
      hash <- readStr r'
      pure { ident, hash }
    readImpls <- readArray r \r' -> do
      owner <- readStr r'
      ident <- readStr r'
      expectedHash <- readStr r'
      pure { owner, ident, expectedHash }
    readDirectives <- readArray r \r' -> do
      owner <- readStr r'
      ident <- readStr r'
      expected <- readMaybe r' readDirEntries
      pure { owner, ident, expected }
    depIfaces <- readArray r \r' -> do
      owner <- readStr r'
      expectedHash <- readStr r'
      pure { owner, expectedHash }
    done <- wireReaderAtEnd wr
    pure $ if not done then Nothing else Just
      { moduleName, exports, imports, ffiThreadingReason, reachability, ffiRecordStructs
      , arities, classFields, valueEnums, uncurriedFns, shapes, postPboShapes, classShapes
      , classLabels, strBorrowFns, phantomFunctors, ffiDirectEffs, pureDirectEffs, ffiPborrowFns, rcPborrowFns, unboxedRetFns
      , pureFns, gpuExport, stWorkers, stringIntoFns, strBuilderWorkers, valBorrowFns
      , monoSigHash, recordTypesHash, postPboDeclRefs, postPboWhole, postPboLiveDecls, postPboExtDecls, coreUsageTokens, crateImports, directDeps, codeSize, cargo
      , hasFfi, hasSpecAccessor, libRsSha, cargoTomlSha, interfaceHash
      , globalLayoutHash, directives, implHashes, readImpls, readDirectives
      , depIfaces
      }

encodeRust :: CachedRust -> Effect BinBytes
encodeRust rust = do
  w <- newWriter
  writeStr w rust.code
  writeArray w writeStr rust.imports
  writeStr w rust.cargo
  finishWriter w

decodeRust :: BinBytes -> Effect (Maybe CachedRust)
decodeRust bytes = openWireReader bytes >>= case _ of
  Nothing -> pure Nothing
  Just wr -> do
    code <- readStr wr.r
    imports <- readArray wr.r readStr
    cargo <- readStr wr.r
    done <- wireReaderAtEnd wr
    pure (if done then Just { code, imports, cargo } else Nothing)

encodeImpls :: BackendImplementations -> Effect BinBytes
encodeImpls impls = do
  w <- newWriter
  writeMap w writeQualIdent (\w' (Tuple an ex) -> writeAnalysis w' an *> writeExternImpl w' ex) impls
  finishWriter w

decodeImpls :: BinBytes -> Effect (Maybe BackendImplementations)
decodeImpls bytes = openWireReader bytes >>= case _ of
  Nothing -> pure Nothing
  Just wr -> do
    impls <- readMap wr.r readQualIdent \r' -> do
      an <- readAnalysis r'
      ex <- readExternImpl wr
      pure (Tuple an ex)
    done <- wireReaderAtEnd wr
    pure (if done then Just impls else Nothing)

encodeGlobalState :: GlobalCacheState -> Effect BinBytes
encodeGlobalState st = do
  w <- newWriter
  writeStr w st.contextKey
  writeMap w writeStr writeStr st.monoSigByMod
  writeMap w writeStr writeStr st.recordTypesByMod
  writeMap w writeStr (\w' ks -> writeSet w' writeStr ks) st.monoSpecIndex
  writeMap w writeStr writeStr st.crossMonoTagByMod
  writeMap w writeStr (\w' fm -> writeMap w' writeStr writeRecordFieldKind fm) (copyLayoutsOf st.typedRecordLayouts)
  writeMap w writeStr (\w' fm -> writeMap w' writeStr writeRecordRefFieldKind fm) (refLayoutsOf st.typedRecordLayouts)
  writeSet w writeStr (blockedEnumsOf st.typedRecordLayouts)
  writeSet w writeStr (boxableRecordStructsOf st.typedRecordLayouts)
  writeSet w writeStr (wideMaybeFieldsOf st.typedRecordLayouts)
  finishWriter w

decodeGlobalState :: BinBytes -> Effect (Maybe GlobalCacheState)
decodeGlobalState bytes = openWireReader bytes >>= case _ of
  Nothing -> pure Nothing
  Just wr -> do
    contextKey <- readStr wr.r
    monoSigByMod <- readMap wr.r readStr readStr
    recordTypesByMod <- readMap wr.r readStr readStr
    monoSpecIndex <- readMap wr.r readStr (\r' -> readSet r' readStr)
    crossMonoTagByMod <- readMap wr.r readStr readStr
    copyLayouts <- readMap wr.r readStr (\r' -> readMap r' readStr readRecordFieldKind)
    refLayouts <- readMap wr.r readStr (\r' -> readMap r' readStr readRecordRefFieldKind)
    blockedEnums <- readSet wr.r readStr
    boxableRecordStructs <- readSet wr.r readStr
    wideMaybeFields <- readSet wr.r readStr
    let typedRecordLayouts = TypedRecordLayouts { copy: copyLayouts, ref: refLayouts, blockedEnums, boxableRecordStructs, wideMaybeFields }
    done <- wireReaderAtEnd wr
    pure $ if not done then Nothing else Just
      { contextKey, monoSigByMod, recordTypesByMod, monoSpecIndex, crossMonoTagByMod, typedRecordLayouts }

hashImplementations :: BackendImplementations -> Effect (Array ImplHash)
hashImplementations impls = do
  typeCache <- newTypeHashCache
  go typeCache (Map.toUnfoldable impls :: Array _) 0 Nil
  where
  go typeCache entries i acc = case Array.index entries i of
    Nothing -> pure (Array.reverse (Array.fromFoldable acc))
    Just (Tuple (Qualified _ (Ident ident)) (Tuple an ex)) -> do
      w <- newHashWriter typeCache
      writeAnalysis w an
      writeExternImpl w ex
      bytes <- finishWriter w
      go typeCache entries (i + 1) (Cons { ident, hash: sha256BinBytes bytes } acc)
