-- | Per-module metadata extraction and Release global-invariance fingerprints
-- | shared between cold builds and incremental native cache hits.
module Purust.Cache.ModuleSummary
  ( ModuleSummary
  , FastPathCheck
  , computeModuleSummary
  , computePreMonoHashes
  , classifyFastPathDirty
  , hashGlobalLayout
  , emptyStubModule
  , scanCacheInput
  , sanitizeModKey
  , canonicalShape
  , dedupShapes
  ) where

import Prelude

import Data.Array as Array
import Data.Either (Either(..))
import Data.Foldable (foldl)
import Data.List as List
import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe)
import Data.Newtype (unwrap)
import Data.Set (Set)
import Data.Set as Set
import Data.String as String
import Data.String.Pattern (Pattern(..), Replacement(..))
import Data.Tuple (Tuple(..))
import Effect (Effect)
import Effect.Exception as Exception
import Mu.Api as Mu
import PureScript.Backend.Optimizer.CoreFn
  ( Ann(..)
  , Bind(..)
  , Binder(..)
  , Binding(..)
  , CaseAlternative(..)
  , CaseGuard(..)
  , Expr(..)
  , ExprType(..)
  , Guard(..)
  , Ident(..)
  , Import(..)
  , Module(..)
  , ModuleName(..)
  , Prop(..)
  , Qualified(..)
  , importName
  )
import PureScript.Backend.Optimizer.FfiSupport (findFfiFile)
import Purust.Analysis.ASTCollector as ASTCollector
import Purust.Analysis.ClassFields (superclassFields)
import Purust.Analysis.ModuleMetadata (buildGlobalArities, buildGlobalClassFields, buildGlobalUncurriedFns)
import Purust.Cache.Store (ModuleCacheInput)
import Purust.Cache.Wire (GlobalCacheState)
import Purust.Cargo.Deps (checkLegacyCargoSidecar)
import Purust.Analysis.RecordLayouts (RecordFieldKind(..), RecordRefFieldKind(..), TypedRecordLayouts, blockedEnumsOf, boxableRecordStructsOf, copyLayoutsOf, refLayoutsOf, wideMaybeFieldsOf)
import Purust.Cache.Bin as Bin
import Purust.Cache.Wire.ExprType (writeExprType)
import Purust.Cache.Wire.Primitives (writeArray, writeMap)
import Purust.DataLayout (ValueEnums, foreignHandleKey, opaqueEmptyTypesForModules, opaqueForeignTypeKey, opaqueTypeSynonymsForSource, valueEnumsForModules)
import Purust.ForeignTypes (foreignUnboundTypes)
import Purust.Threading (ffiRequiresThreaded, scanPurustCoreUsageRaw)
import Purust.Threading.Reachability (ModuleReachabilitySummary, extractModuleReachabilitySummary)

type ModuleSummary =
  { exports :: Array String
  , imports :: Array String
  , ffiThreadingReason :: Maybe String
  , reachability :: ModuleReachabilitySummary
  , ffiRecordStructs :: Array String
  , arities :: Map String ExprType
  , classFields :: Map String (Array (Tuple String ExprType))
  , valueEnums :: ValueEnums
  , uncurriedFns :: Set String
  , shapes :: Array ASTCollector.ShapeOccurrence
  , classShapes :: Array String
  , classLabels :: Array String
  , monoSigHash :: String
  , recordTypesHash :: String
  }

computeModuleSummary :: Boolean -> Module Ann -> String -> String -> Effect ModuleSummary
computeModuleSummary devMode mod@(Module m) source ffiContent = do
  let
    dotted = unwrap m.name
    modName = String.replaceAll (Pattern ".") (Replacement "_") dotted
    singleList = List.singleton mod
    arities = buildGlobalArities singleList
    classFields = buildGlobalClassFields singleList
    uncurriedFns = buildGlobalUncurriedFns singleList
    defined = Set.fromFoldable (map _.name m.dataDecls <> map _.name m.classDecls)
    valueEnums = Set.unions
      [ valueEnumsForModules singleList
      , Set.fromFoldable (map (opaqueForeignTypeKey modName) (foreignUnboundTypes source ffiContent))
      , opaqueTypeSynonymsForSource modName defined source
      , Set.fromFoldable (map (foreignHandleKey dotted) (foreignUnboundTypes source ""))
      , opaqueEmptyTypesForModules singleList
      ]
    shapes = ASTCollector.collectRecordShapesModule mod
    classShapes = Array.mapMaybe (\cd ->
      let labels = map (\(Tuple n _) -> n) (Array.concat [ superclassFields cd, cd.methods ])
      in if Array.null labels then Nothing else Just (String.joinWith "," labels)
    ) m.classDecls
    classLabels = Array.concatMap (\cd ->
      map (\(Tuple n _) -> n) (Array.concat [ superclassFields cd, cd.methods ])
    ) m.classDecls
    ffiThreadingReason =
      if ffiRequiresThreaded ffiContent then Just (dotted <> ".rs async FFI") else Nothing
    reachability = extractModuleReachabilitySummary mod ffiContent
    ffiRecordStructs =
      if ffiContent == "" then []
      else Array.mapMaybe (\tok ->
        if String.take 2 tok == "S:" then Just (String.drop 2 tok) else Nothing
      ) (scanPurustCoreUsageRaw [ ffiContent ])
  monoSigHash <- if devMode then pure "" else computeMonoSigHash mod arities
  recordTypesHash <- if devMode then pure "" else computeRecordTypesHash mod
  pure
    { exports: map unwrap m.exports
    , imports: map (unwrap <<< importName) m.imports
    , ffiThreadingReason
    , reachability
    , ffiRecordStructs
    , arities
    , classFields
    , valueEnums
    , uncurriedFns
    , shapes
    , classShapes
    , classLabels
    , monoSigHash
    , recordTypesHash
    }

computePreMonoHashes :: Module Ann -> Effect { monoSigHash :: String, recordTypesHash :: String }
computePreMonoHashes mod = do
  let arities = buildGlobalArities (List.singleton mod)
  monoSigHash <- computeMonoSigHash mod arities
  recordTypesHash <- computeRecordTypesHash mod
  pure { monoSigHash, recordTypesHash }

type FastPathCheck =
  { layouts :: TypedRecordLayouts
  , callerMods :: Set String
  , specIndex :: Map String (Set String)
  , crossTags :: Map String String
  }

classifyFastPathDirty :: Int -> GlobalCacheState -> Array (Tuple String ModuleSummary) -> Maybe FastPathCheck
classifyFastPathDirty orderedCount gst dirtySumsArr
  | Map.size gst.monoSigByMod /= orderedCount = Nothing
  | otherwise = map (\callerMods ->
      { layouts: gst.typedRecordLayouts
      , callerMods
      , specIndex: gst.monoSpecIndex
      , crossTags: gst.crossMonoTagByMod
      }) (Array.foldl step (Just Set.empty) dirtySumsArr)
  where
  step acc (Tuple nm sum) = do
    cSet <- acc
    if Map.lookup nm gst.recordTypesByMod /= Just sum.recordTypesHash then Nothing
    else case Map.lookup nm gst.monoSigByMod of
      Just h | h == sum.monoSigHash -> Just cSet
      Just h | h == ("CALLER:" <> sum.monoSigHash) -> Just (Set.insert nm cSet)
      _ -> Nothing

computeMonoSigHash :: Module Ann -> Map String ExprType -> Effect String
computeMonoSigHash (Module m) arities = do
  tc <- Bin.newTypeHashCache
  w <- Bin.newHashWriter tc
  writeArray w (\w' d -> do
    Bin.writeStr w' d.name
    writeArray w' Bin.writeStr d.vars
    writeArray w' (\w'' c -> Bin.writeStr w'' c.name *> writeArray w'' writeExprType c.fields) d.constructors
  ) m.dataDecls
  writeArray w (\w' c -> do
    Bin.writeStr w' c.name
    writeArray w' (\w'' (Tuple n t) -> Bin.writeStr w'' n *> writeExprType w'' t) c.methods
  ) m.classDecls
  let selfMod = unwrap m.name
      selfPrefix = String.replaceAll (Pattern ".") (Replacement "_") selfMod <> "_"
      polyArities = Map.filter isPolyOrConstrained arities
      polyLocalNames = Set.fromFoldable (Array.mapMaybe (String.stripPrefix (Pattern selfPrefix)) (Array.fromFoldable (Map.keys polyArities)))
  writeMap w Bin.writeStr writeExprType polyArities
  emitExtCallSites selfMod polyLocalNames w m.decls
  Bin.sha256BinBytes <$> Bin.finishWriter w

isPolyOrConstrained :: ExprType -> Boolean
isPolyOrConstrained = go
  where
  go = case _ of
    ForAll _ _ -> true
    ConstrainedType cs _ | not (Array.null cs) -> true
    TypeVar _ -> true
    Func as r -> Array.any go as || go r
    ADT _ _ as -> Array.any go as
    Array t -> go t
    Record r -> go r
    Row ps tl -> Array.any (\(Tuple _ t) -> go t) ps || fromMaybe false (map go tl)
    TypeApp f as -> go f || Array.any go as
    TypeLam _ t -> go t
    _ -> false

emitExtCallSites :: String -> Set String -> Bin.BinWriter -> Array (Bind Ann) -> Effect Unit
emitExtCallSites selfMod polyLocalNames w decls = Array.foldM (\_ bn -> onBind bn) unit decls
  where
  onBind = case _ of
    NonRec (Binding _ _ e) -> onExpr e
    Rec bs -> Array.foldM (\_ (Binding _ _ e) -> onExpr e) unit bs
  onAnn (Ann a) = case a.type of
    Just ty -> writeExprType w ty
    Nothing -> Bin.writeStr w ""
  onExpr = case _ of
    ExprVar ann (Qualified (Just (ModuleName mn)) (Ident id_))
      | mn /= selfMod || Set.member id_ polyLocalNames -> Bin.writeStr w (mn <> "." <> id_) *> onAnn ann
    ExprVar ann (Qualified Nothing (Ident id_))
      | Set.member id_ polyLocalNames -> Bin.writeStr w (selfMod <> "." <> id_) *> onAnn ann
    ExprVar _ _ -> pure unit
    ExprLit _ lit -> Array.foldM (\_ e -> onExpr e) unit (Array.fromFoldable lit)
    ExprApp _ f x -> onExpr f *> onExpr x
    ExprAbs _ _ b -> onExpr b
    ExprTypeApp _ i ty -> onExpr i *> Bin.writeStr w "@" *> writeExprType w ty
    ExprAccessor _ i field -> onExpr i *> Bin.writeStr w ("." <> field)
    ExprUpdate _ b ps -> onExpr b *> Array.foldM (\_ (Prop _ v) -> onExpr v) unit ps
    ExprConstructor _ _ _ _ -> pure unit
    ExprLet _ bs b -> Array.foldM (\_ bn -> onBind bn) unit bs *> onExpr b
    ExprCase _ ss alts ->
      Array.foldM (\_ s -> onExpr s) unit ss *>
      Array.foldM (\_ (CaseAlternative _ g) -> case g of
        Unconditional e -> onExpr e
        Guarded gs -> Array.foldM (\_ (Guard c e) -> onExpr c *> onExpr e) unit gs
      ) unit alts

computeRecordTypesHash :: Module Ann -> Effect String
computeRecordTypesHash (Module m) = do
  tc <- Bin.newTypeHashCache
  w <- Bin.newHashWriter tc
  Array.foldM (\_ bn -> emitRecBind w bn) unit m.decls
  Array.foldM (\_ (Tuple _ mbTy) -> case mbTy of
    Just ty -> emitRecTypes w ty
    Nothing -> pure unit
  ) unit (Map.toUnfoldable m.foreign :: Array _)
  Array.foldM (\_ d -> Array.foldM (\_ c -> Array.foldM (\_ t -> emitRecTypes w t) unit c.fields) unit d.constructors) unit m.dataDecls
  Array.foldM (\_ c -> Array.foldM (\_ (Tuple _ t) -> emitRecTypes w t) unit c.methods) unit m.classDecls
  Bin.sha256BinBytes <$> Bin.finishWriter w

emitRecTypes :: Bin.BinWriter -> ExprType -> Effect Unit
emitRecTypes w ty = case ty of
  Record row -> writeExprType w (Record row)
  Row _ _ -> writeExprType w ty
  Array t -> emitRecTypes w t
  ADT _ _ as -> Array.foldM (\_ a -> emitRecTypes w a) unit as
  TypeApp f as -> emitRecTypes w f *> Array.foldM (\_ a -> emitRecTypes w a) unit as
  Func as r -> Array.foldM (\_ a -> emitRecTypes w a) unit as *> emitRecTypes w r
  ForAll _ t -> emitRecTypes w t
  TypeLam _ t -> emitRecTypes w t
  ConstrainedType cs t ->
    Array.foldM (\_ (Tuple _ as) -> Array.foldM (\_ a -> emitRecTypes w a) unit as) unit cs *> emitRecTypes w t
  _ -> pure unit

emitRecAnn :: Bin.BinWriter -> Ann -> Effect Unit
emitRecAnn w (Ann a) = case a.type of
  Just ty -> emitRecTypes w ty
  Nothing -> pure unit

emitRecBinder :: Bin.BinWriter -> Binder Ann -> Effect Unit
emitRecBinder w = case _ of
  BinderNull ann -> emitRecAnn w ann
  BinderVar ann _ -> emitRecAnn w ann
  BinderNamed ann _ b -> emitRecAnn w ann *> emitRecBinder w b
  BinderConstructor ann _ _ bs -> emitRecAnn w ann *> Array.foldM (\_ b -> emitRecBinder w b) unit bs
  BinderLit ann lit -> emitRecAnn w ann *> Array.foldM (\_ b -> emitRecBinder w b) unit (Array.fromFoldable lit)

emitRecBind :: Bin.BinWriter -> Bind Ann -> Effect Unit
emitRecBind w = case _ of
  NonRec (Binding ann _ e) -> emitRecAnn w ann *> emitRecExpr w e
  Rec bs -> Array.foldM (\_ (Binding ann _ e) -> emitRecAnn w ann *> emitRecExpr w e) unit bs

emitRecExpr :: Bin.BinWriter -> Expr Ann -> Effect Unit
emitRecExpr w = case _ of
  ExprVar ann _ -> emitRecAnn w ann
  ExprLit ann lit -> emitRecAnn w ann *> Array.foldM (\_ e -> emitRecExpr w e) unit (Array.fromFoldable lit)
  ExprApp ann f x -> emitRecAnn w ann *> emitRecExpr w f *> emitRecExpr w x
  ExprAbs ann _ b -> emitRecAnn w ann *> emitRecExpr w b
  ExprTypeApp ann i ty -> emitRecAnn w ann *> emitRecTypes w ty *> emitRecExpr w i
  ExprAccessor ann i _ -> emitRecAnn w ann *> emitRecExpr w i
  ExprUpdate ann b ps -> emitRecAnn w ann *> emitRecExpr w b *> Array.foldM (\_ (Prop _ v) -> emitRecExpr w v) unit ps
  ExprConstructor ann _ _ _ -> emitRecAnn w ann
  ExprLet ann bs b -> emitRecAnn w ann *> Array.foldM (\_ bn -> emitRecBind w bn) unit bs *> emitRecExpr w b
  ExprCase ann ss alts ->
    emitRecAnn w ann
      *> Array.foldM (\_ s -> emitRecExpr w s) unit ss
      *> Array.foldM (\_ (CaseAlternative bs g) ->
           Array.foldM (\_ b -> emitRecBinder w b) unit bs *> case g of
             Unconditional e -> emitRecExpr w e
             Guarded gs -> Array.foldM (\_ (Guard c e) -> emitRecExpr w c *> emitRecExpr w e) unit gs
         ) unit alts

hashGlobalLayout
  :: Boolean
  -> Map String String
  -> Set String
  -> TypedRecordLayouts
  -> String
hashGlobalLayout threaded fieldRenameMap activeKnownRecordShapes typedRecordLayouts =
  let
    renStr = String.joinWith "," $ map (\(Tuple k v) -> k <> "=" <> v) (Map.toUnfoldable fieldRenameMap :: Array _)
    shapesStr = String.joinWith ";" (Set.toUnfoldable activeKnownRecordShapes :: Array _)
    kindTag = case _ of
      FieldInt -> "I"
      FieldNumber -> "N"
      FieldFloat32 -> "F"
      FieldBoolean -> "B"
      FieldChar -> "C"
      FieldValueEnum mn en id_ -> "E:" <> mn <> ":" <> en <> ":" <> show id_
      FieldRecord sn b a -> "R:" <> sn <> ":" <> show b <> ":" <> show a
    refKindTag = case _ of
      FieldString -> "S"
      FieldBoxedRecord sn -> "BR:" <> sn
      FieldPerceus -> "P"
      FieldBoxedArray -> "BA"
    layoutsStr = String.joinWith ";" $ map (\(Tuple sn fm) ->
      sn <> ":" <> String.joinWith "," (map (\(Tuple f fk) -> f <> "=" <> kindTag fk) (Map.toUnfoldable fm :: Array _))
    ) (Map.toUnfoldable (copyLayoutsOf typedRecordLayouts) :: Array _)
    refLayoutsStr = String.joinWith ";" $ map (\(Tuple sn fm) ->
      sn <> ":" <> String.joinWith "," (map (\(Tuple f rk) -> f <> "=" <> refKindTag rk) (Map.toUnfoldable fm :: Array _))
    ) (Map.toUnfoldable (refLayoutsOf typedRecordLayouts) :: Array _)
    blockedEnumsStr = String.joinWith ";" (Set.toUnfoldable (blockedEnumsOf typedRecordLayouts) :: Array _)
    boxableRecsStr = String.joinWith ";" (Set.toUnfoldable (boxableRecordStructsOf typedRecordLayouts) :: Array _)
    wideMaybeStr = String.joinWith ";" (Set.toUnfoldable (wideMaybeFieldsOf typedRecordLayouts) :: Array _)
  in
    Bin.sha256Utf8 (String.joinWith "\x00" [ "layout-v3", show threaded, renStr, shapesStr, layoutsStr, refLayoutsStr, blockedEnumsStr, boxableRecsStr, wideMaybeStr ])

emptyStubModule :: String -> Array String -> Module Ann
emptyStubModule name imports =
  let emptySpan = { path: "", start: { line: 0, column: 0 }, end: { line: 0, column: 0 } }
  in Module
    { name: ModuleName name
    , path: ""
    , span: emptySpan
    , comments: []
    , imports: map (\dep -> Import (Ann { span: emptySpan, meta: Nothing, type: Nothing, sourceUsage: Nothing }) (ModuleName dep)) imports
    , exports: []
    , reExports: []
    , decls: []
    , foreign: Map.empty
    , dataDecls: []
    , classDecls: []
    }

scanCacheInput :: Maybe String -> Mu.ModuleManifestEntry -> Effect ModuleCacheInput
scanCacheInput ffiDir entry = do
  overrideRes <- case ffiDir of
    Nothing -> pure Nothing
    Just dir -> do
      let rel = String.replaceAll (Pattern ".") (Replacement "/") entry.name <> ".rs"
          p1 = dir <> "/" <> rel
          p2 = dir <> "/src/" <> rel
      s1 <- Bin.fileStamp p1
      if s1 /= "" then pure (Just (Tuple p1 s1))
      else do
        s2 <- Bin.fileStamp p2
        pure (if s2 /= "" then Just (Tuple p2 s2) else Nothing)
  Tuple ffiPath ffiStamp <- case overrideRes of
    Just (Tuple p st) -> pure (Tuple (Just p) st)
    Nothing -> do
      let adjRs = case String.stripSuffix (Pattern ".purs") entry.path of
            Just base -> base <> ".rs"
            Nothing -> ""
      adjStamp <- if adjRs == "" then pure "" else Bin.fileStamp adjRs
      if adjStamp /= "" then pure (Tuple (Just adjRs) adjStamp)
      else case ffiDir of
        Nothing -> pure (Tuple Nothing "")
        Just _ -> findFfiFile ".rs" [] ffiDir entry.name (Just entry.path) >>= case _ of
          Nothing -> pure (Tuple Nothing "")
          Just p -> Tuple (Just p) <$> Bin.fileStamp p
  case ffiPath of
    Just p -> checkLegacyCargoSidecar p >>= case _ of
      Left err -> Exception.throw err
      Right _ -> pure unit
    Nothing -> pure unit
  pure
    { name: entry.name
    , path: entry.path
    , digest: entry.digest
    , deps: entry.deps
    , ffiPath
    , ffiStamp
    }

sanitizeModKey :: String -> String
sanitizeModKey = String.replaceAll (Pattern ".") (Replacement "_")

canonicalShape :: String -> String
canonicalShape shape =
  String.joinWith "," (Array.nub (Array.sortBy compare (Array.filter (not <<< String.null) (String.split (Pattern ",") shape))))

dedupShapes :: Array { literal :: Boolean, shape :: String } -> Array { literal :: Boolean, shape :: String }
dedupShapes occs =
  (foldl (\acc occ ->
    let k = Tuple occ.literal occ.shape
    in if Set.member k acc.seen then acc
       else { seen: Set.insert k acc.seen, out: Array.snoc acc.out occ }
  ) { seen: Set.empty, out: [] } occs).out
