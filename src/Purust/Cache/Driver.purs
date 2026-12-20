-- | Observation-driven incremental build driver for the native Go host.
-- | Combines lazy `mu` cache materialization, per-module metadata preloading,
-- | PBO early-cutoff validation, and incremental Cargo workspace emission.
module Purust.Cache.Driver
  ( runCachedBuild
  ) where

import Prelude

import Data.Array as Array
import Data.Either (Either(..))
import Data.Foldable (foldl)
import Data.Int as Int
import Data.List as List
import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe, isJust, maybe)
import Data.Newtype (unwrap)
import Data.Set (Set)
import Data.Set as Set
import Data.String as String
import Data.String.Pattern (Pattern(..), Replacement(..))
import Data.Traversable (for_)
import Data.Tuple (Tuple(..))
import Effect (Effect)
import Effect.Aff (Aff, attempt, runAff_, throwError)
import Effect.Class (liftEffect)
import Effect.Console (error)
import Effect.Exception as Exception
import Effect.Ref as Ref
import Main.Options (CliOptions)
import Mu.Api as Mu
import PureScript.Backend.Optimizer.Builder (buildModulesParallelWithBindingLookupAndProfile, untypedPrivateGlobals)
import PureScript.Backend.Optimizer.Convert (BackendModule)
import PureScript.Backend.Optimizer.CoreFn (Ann, ExprType, Ident, Module(..), Qualified)
import PureScript.Backend.Optimizer.FfiSupport (findFfiFile)
import PureScript.Backend.Optimizer.Observation as Observation
import PureScript.Backend.Optimizer.Semantics (EvalRef(..), InlineAccessor(..), InlineDirective(..), OptimizationProfile(..))
import PureScript.Backend.Optimizer.Semantics as Semantics
import PureScript.Backend.Optimizer.Semantics.Foreign (coreForeignSemantics)
import Purust.Analysis.ModuleMetadata (chooseRecordShapes)
import Purust.Analysis.RecordLayouts (TypedRecordLayouts, computeTypedRecordLayouts)
import Purust.Cache.Bin as Bin
import Purust.Cargo.Deps (checkLegacyCargoSidecar, loadCargoCatalog)
import Purust.Cache.ModuleSummary (ModuleSummary, computeModuleSummary, emptyStubModule, hashGlobalLayout)
import Purust.Cache.RoutingWire (insertMaybeGpuExport, transitiveDepOwners)
import Purust.Cache.Store (LoadedEntry, ModuleCacheInput, NativeSession)
import Purust.Cache.Store as Store
import Purust.Cache.Wire (CachedFfiDirectEff, CachedMeta, hashImplementations, hashInterface)
import Purust.CodeGen (computeModuleRcPborrowFns, computeModuleStrBorrowFns, fieldRenames, recordStructName)
import Purust.CodeGen.Array.AutoPar (computeModuleRoutingExports)
import Purust.CodeGen.Array.EmitConstTraverse (computeModulePhantomFunctors)
import Purust.CodeGen.Array.RoutingTypes (GpuExportMod, PureFnInfo)
import Purust.Emission (withEffectEmitter)
import Purust.EmitModule (ModuleInput, EmittedModuleResult, generateModuleRust, hashDirectives, loadStandardDirectives, readModuleInput)
import Purust.ForeignTypes (foreignUnboundTypes)
import Purust.Frontend.Compile (LazyFrontendResult, runMuFrontendLazy)
import Purust.IdiomaticFfi (collectFfiDirectInfo)
import Purust.Metrics as Metrics
import Purust.Opt.AdtMonomorph (monomorphizeAdts)
import Purust.Opt.DecoderSchemas (decoderSchemaDirectives)
import Purust.Opt.Monomorphization (addModuleTypes, buildGlobalTypes, monomorphizeLocalConstrained)
import Purust.Parallel as Parallel
import Purust.Threading (detectThreadedReasonFromPrecomputed, scanPurustCoreUsageRaw)
import Purust.Workspace (WorkspaceModule(..), emitWorkspaceIncremental)

type PreparedData =
  { usedFastPath :: Boolean
  , freshModules :: Map String (Module Ann)
  , freshInputs :: Map String ModuleInput
  , freshSummaries :: Map String ModuleSummary
  , monoSigByMod :: Map String String
  , recordTypesByMod :: Map String String
  , typedRecordLayouts :: TypedRecordLayouts
  , allShapes :: Array String
  , fieldRenameMap :: Map String String
  , activeKnownRecordShapes :: Set String
  , globalArities :: Map String ExprType
  , globalClassFields :: Map String (Array (Tuple String ExprType))
  , globalValueEnums :: Set (Tuple String String)
  , globalUncurriedFns :: Set String
  , ffiDirectByMod :: Map String { effs :: Array CachedFfiDirectEff, pborrows :: Map String (Set Int) }
  , threaded :: Boolean
  , autoThreadedReason :: Maybe String
  , globalLayoutHash :: String
  }

runCachedBuild
  :: CliOptions
  -> Boolean
  -> (String -> Effect Unit)
  -> Number
  -> Aff Unit
runCachedBuild opts pruneToMain logProgress tRunStart = do
  tFeStart <- liftEffect Metrics.now
  lazy <- Metrics.measureVerbose "mu frontend" \_ ->
    runMuFrontendLazy
      { workspaceDir: "."
      , spagoMode: opts.explicitSpago || Array.null opts.sources
      , spagoTest: opts.spagoTest
      , spagoPackage: opts.spagoPackage
      , sources: opts.sources
      , outputDir: opts.sourceDir
      , emitTcorefn: false
      , forceBuild: opts.forceBuild
      , jsonErrors: opts.jsonErrors
      , censorCodes: opts.censorCodes
      , strictWarnings: opts.strictWarnings
      , mainModule: if opts.explicitMain then Just opts.mainModule else Nothing
      , pruneToMain
      , quiet: opts.quiet || opts.jsonErrors
      }
  tFeEnd <- liftEffect Metrics.now
  go (Array.length lazy.orderedKeys + 1) lazy tFeStart tFeEnd
  where
  go retriesLeft lazy tFeStart tFeEnd = do
    res <- attempt (runCachedAttempt opts lazy logProgress tRunStart tFeStart tFeEnd)
    case res of
      Right _ -> pure unit
      Left err
        | retriesLeft > 0 && String.contains (Pattern Store.cacheCorruptMarker) (Exception.message err) ->
            go (retriesLeft - 1) lazy tFeStart tFeEnd
        | otherwise -> throwError err

runCachedAttempt
  :: CliOptions
  -> LazyFrontendResult
  -> (String -> Effect Unit)
  -> Number
  -> Number
  -> Number
  -> Aff Unit
runCachedAttempt opts lazy logProgress tRunStart tFeStart tFeEnd = do
  cargoCatalog <- liftEffect (loadCargoCatalog opts.cargoToml) >>= case _ of
    Left err -> throwError (Exception.error err)
    Right c -> pure c
  jobs <- liftEffect Parallel.defaultJobs
  exeFp <- liftEffect Bin.exeFingerprint
  baseDirectives0 <- loadStandardDirectives false Map.empty
  let directivesHash0 = hashDirectives baseDirectives0
      entryByName = Map.fromFoldable (map (\e -> Tuple e.name e) lazy.moduleEntries)
      orderedEntries = Array.mapMaybe (\k -> Map.lookup k entryByName) lazy.orderedKeys
  cacheInputs <- liftEffect $ Parallel.parMapEffect jobs (scanCacheInput opts.ffiDir) orderedEntries
  let ffiPaths = Map.fromFoldable $ Array.mapMaybe (\ci -> map (\p -> Tuple (sanitizeModKey ci.name) p) ci.ffiPath) cacheInputs
      depsByMod = Map.fromFoldable $ map (\ci -> Tuple ci.name ci.deps) cacheInputs
  session <- case Store.prepareSession
    { outputDir: opts.sourceDir
    , outDir: opts.outDir
    , devMode: opts.devMode
    , threadedFlag: opts.threadedFlag
    , singleThreadedFlag: opts.singleThreadedFlag
    , rewriteLimit: opts.rewriteLimit
    , monomorphize: opts.monomorphize
    , jsonSchemas: opts.jsonSchemas
    , jsonLayouts: opts.jsonLayouts
    , jsonArrays: opts.jsonArrays
    , autoPar: opts.autoPar
    , autoGpu: opts.autoGpu
    , directivesHash: directivesHash0
    , baseDirectives: baseDirectives0
    , cargoKeysHash: Bin.sha256Utf8 $ String.joinWith "," $ Array.sort $ map _.cargoKey (Array.fromFoldable (Map.values cargoCatalog.userDeps))
    , exeFingerprint: exeFp
    }
    cacheInputs of
      Left err -> throwError (Exception.error err)
      Right s -> pure s

  rawLoaded <- liftEffect $ Store.preloadMeta jobs session
  prep <- prepareBuildData opts jobs lazy session rawLoaded
  case prep.autoThreadedReason of
    Just reason -> liftEffect $ logProgress ("[purust] auto-enabled --threaded (" <> reason <> " detected)")
    Nothing -> pure unit
  let directives = if opts.devMode then baseDirectives0 else decoderSchemaDirectives opts.jsonSchemas prep.globalArities baseDirectives0
      session' = session { baseDirectives = directives }
  preloaded <- liftEffect $ Store.promotePrefix session' prep.globalLayoutHash rawLoaded
  let hasCandidates = not (Map.isEmpty preloaded.candidates)

  tPrepEnd <- liftEffect Metrics.now

  -- Initialize per-module cross-module maps with proven cache hits.
  let provenEntries = if opts.devMode then [] else Array.mapMaybe (flip Map.lookup preloaded.loaded) (Set.toUnfoldable preloaded.provenHits :: Array String)
  -- In `--dev`, publish fresh modules' interface hashes up front so early cutoff
  -- can validate downstream candidates as soon as PBO finishes a fresh module.
  when (opts.devMode && hasCandidates) $ liftEffect do
    for_ (Map.toUnfoldable prep.freshSummaries :: Array (Tuple String ModuleSummary)) \(Tuple nm sum) -> do
      ih <- hashInterface sum.arities sum.classFields sum.valueEnums sum.uncurriedFns Map.empty Set.empty [] Map.empty Map.empty Map.empty Nothing
      Store.publishOwnerIfaceHash preloaded.live nm ih

  strBorrowFnsRef <- liftEffect $ Ref.new (foldl (\acc e -> Map.union e.meta.strBorrowFns acc) Map.empty provenEntries)
  rcPborrowFnsRef <- liftEffect $ Ref.new (foldl (\acc e -> Map.union e.meta.rcPborrowFns acc) Map.empty provenEntries)
  phantomFunctorsRef <- liftEffect $ Ref.new (foldl (\acc e -> Set.union e.meta.phantomFunctors acc) Set.empty provenEntries)
  pureFnsRef <- liftEffect $ Ref.new (foldl (\acc e -> Map.union e.meta.pureFns acc) Map.empty provenEntries)
  gpuModsRef <- liftEffect $ Ref.new (foldl (\acc e -> insertMaybeGpuExport e.meta.gpuExport acc) Map.empty provenEntries)
  readsRef <- liftEffect $ Ref.new (Map.empty :: Map String Observation.Reads)
  freshEmittedRef <- liftEffect $ Ref.new (Map.empty :: Map String { res :: EmittedModuleResult, backend :: BackendModule, modBorrow :: Map String (Set Int), modRcPborrow :: Map String (Set Int), modPhantom :: Set String, modPureFns :: Map String PureFnInfo, modGpuExport :: Maybe GpuExportMod, coreFn :: Module Ann })
  restoredRef <- liftEffect $ Ref.new (Map.empty :: Map String LoadedEntry)
  modTimingsRef <- liftEffect $ Ref.new ([] :: Array { name :: String, ms :: Int })

  let
    ffiDirectEffFns = Map.fromFoldable $ Array.concatMap (\info ->
      map (\d -> Tuple d.name
        { effName: d.effName
        , argTypes: d.argTypes
        , isST: d.isST
        , inlineSpec: Nothing
        , tailRecSpec: Nothing
        , intRefParam: Nothing
        }) info.effs
    ) (Array.fromFoldable (Map.values prep.ffiDirectByMod))
    ffiPborrowFns = foldl (\acc info -> Map.union info.pborrows acc) Map.empty (Map.values prep.ffiDirectByMod)
    emitEnv =
      { devMode: opts.devMode
      , threaded: prep.threaded
      , tracePhases: opts.tracePhases
      , profileBuild: opts.profileBuild
      , jsonSchemas: opts.jsonSchemas
      , jsonLayouts: opts.jsonLayouts
      , jsonArrays: opts.jsonArrays
      , autoPar: opts.autoPar, autoGpu: opts.autoGpu, explainRouting: opts.explainRouting
      , fieldRenameMap: prep.fieldRenameMap
      , activeKnownRecordShapes: prep.activeKnownRecordShapes
      , typedRecordLayouts: prep.typedRecordLayouts
      , globalValueEnums: prep.globalValueEnums
      , globalArities: prep.globalArities
      , globalClassFields: prep.globalClassFields
      , globalUncurriedFns: prep.globalUncurriedFns
      , ffiDirectEffFns
      , ffiPborrowFns
      , logProgress
      }
    lookupOrReadInput :: Module Ann -> Effect ModuleInput
    lookupOrReadInput mod@(Module m) = case Map.lookup (unwrap m.name) prep.freshInputs of
      Just inp -> pure inp
      Nothing -> do
        Tuple _ inp <- readModuleInput opts.ffiDir mod
        pure inp
    lookupOrComputeSummary :: Module Ann -> ModuleInput -> Effect ModuleSummary
    lookupOrComputeSummary mod@(Module m) inp =
      let dotted = unwrap m.name
      in case Map.lookup dotted prep.freshSummaries of
        Just s -> pure s
        Nothing -> case Map.lookup dotted rawLoaded of
          Just e -> pure
            { exports: e.meta.exports
            , imports: e.meta.imports
            , ffiThreadingReason: e.meta.ffiThreadingReason
            , ffiRecordStructs: e.meta.ffiRecordStructs
            , arities: e.meta.arities
            , classFields: e.meta.classFields
            , valueEnums: e.meta.valueEnums
            , uncurriedFns: e.meta.uncurriedFns
            , shapes: e.meta.shapes
            , classShapes: e.meta.classShapes
            , classLabels: e.meta.classLabels
            , monoSigHash: e.meta.monoSigHash
            , recordTypesHash: e.meta.recordTypesHash
            }
          Nothing -> computeModuleSummary opts.devMode mod inp.source inp.ffiContent
    modulesList = List.fromFoldable $ map (\name ->
      case Map.lookup name prep.freshModules of
        Just m -> m
        Nothing -> case Map.lookup name rawLoaded of
          Just e -> emptyStubModule name e.meta.imports
          Nothing -> emptyStubModule name []
    ) session.orderedNames
    prepareFresh mod@(Module m) =
      if m.path /= "" || not (Array.null m.decls) || not (Map.isEmpty m.foreign) then pure mod
      else liftEffect (lazy.materializeOne (unwrap m.name)) >>= case _ of
        Left err -> throwError (Exception.error err)
        Right realMod -> pure realMod

  pboPool <- liftEffect $ Parallel.newJobPool jobs
  let
    scheduler =
      { fork: \job -> liftEffect $ Parallel.forkRaw pboPool $ runAff_
          ( case _ of
              Left err -> Parallel.failJob pboPool (Exception.message err)
              Right done -> do
                when (hasCandidates && not done.cached && Set.isEmpty done.pendingDeps) do
                  let name = unwrap done.backendMod.name
                  hashes <- hashImplementations done.backendMod.implementations
                  Store.publishOwnerImplHashes preloaded.live name hashes
                  when (not opts.devMode) do
                    curBor <- Ref.read strBorrowFnsRef
                    curRcPbor <- Ref.read rcPborrowFnsRef
                    curPureFns <- Ref.read pureFnsRef
                    let modBor = computeModuleStrBorrowFns prep.globalArities prep.globalClassFields curBor done.coreFnModule done.backendMod
                        modRcPbor = computeModuleRcPborrowFns prep.globalValueEnums prep.globalArities (Map.union ffiPborrowFns curRcPbor) modBor done.coreFnModule done.backendMod
                        modPhan = computeModulePhantomFunctors done.backendMod
                        modRout = computeModuleRoutingExports prep.globalValueEnums prep.globalArities curPureFns done.coreFnModule done.backendMod
                        ffiD = fromMaybe { effs: [], pborrows: Map.empty } (Map.lookup name prep.ffiDirectByMod)
                    inp <- lookupOrReadInput done.coreFnModule
                    sum <- lookupOrComputeSummary done.coreFnModule inp
                    ih <- hashInterface sum.arities sum.classFields sum.valueEnums sum.uncurriedFns modBor modPhan ffiD.effs ffiD.pborrows modRcPbor modRout.pureFns modRout.gpuExport
                    Store.publishOwnerIfaceHash preloaded.live name ih
                Parallel.completeJob pboPool done
          )
          (job unit)
      , await: liftEffect $ Parallel.awaitJob pboPool
      }
    observer =
      { onSkipModule: \buildEnv (Module m) view ->
          liftEffect $ Store.validateCandidate session' preloaded buildEnv.moduleIndex m.name view
      , onReads: \_ (Module m) reads ->
          liftEffect $ Ref.modify_ (Map.insert (unwrap m.name) reads) readsRef
      }
    onReuse _ _ backendMod = liftEffect do
      let name = unwrap backendMod.name
      case Map.lookup name preloaded.loaded of
        Just entry -> do
          when (not opts.devMode) do
            when (not (Map.isEmpty entry.meta.strBorrowFns)) $ Ref.modify_ (Map.union entry.meta.strBorrowFns) strBorrowFnsRef
            when (not (Map.isEmpty entry.meta.rcPborrowFns)) $ Ref.modify_ (Map.union entry.meta.rcPborrowFns) rcPborrowFnsRef
            when (not (Set.isEmpty entry.meta.phantomFunctors)) $ Ref.modify_ (Set.union entry.meta.phantomFunctors) phantomFunctorsRef
            when (not (Map.isEmpty entry.meta.pureFns)) $ Ref.modify_ (Map.union entry.meta.pureFns) pureFnsRef
            Ref.modify_ (insertMaybeGpuExport entry.meta.gpuExport) gpuModsRef
          Ref.modify_ (Map.insert name entry) restoredRef
        Nothing -> Exception.throw (Store.cacheCorruptMarker <> ": missing restored entry for " <> name)
    generate { coreFnMod, backendMod, externalStrBorrowFns, externalRcPborrowFns, externalPhantomFunctors, crossRouting, modBorrow, modRcPborrow, modPhantom, modPureFns, modGpuExport } = do
      inp <- lookupOrReadInput coreFnMod
      res <- generateModuleRust emitEnv inp coreFnMod backendMod externalStrBorrowFns externalRcPborrowFns externalPhantomFunctors crossRouting
      pure { res, backend: backendMod, modBorrow, modRcPborrow, modPhantom, modPureFns, modGpuExport, coreFn: coreFnMod }
    publish item = do
      when opts.profileBuild $
        Ref.modify_ (\xs -> Array.snoc xs { name: item.res.dotted, ms: item.res.elapsed }) modTimingsRef
      Ref.modify_ (Map.insert item.res.dotted item) freshEmittedRef

  Metrics.measureVerbose "optimize + generate" \_ ->
    withEffectEmitter jobs generate publish \enqueue ->
      buildModulesParallelWithBindingLookupAndProfile
        (if opts.devMode then Dev else Release)
        Nothing
        preloaded.restoredHeaders
        preloaded.schedulingHints
        prepareFresh
        (Just (Store.loadCachedImpls session' preloaded))
        (Just observer)
        onReuse
        { jobs, scheduler, onStats: Nothing }
        { directives
        , rewriteLimit: opts.rewriteLimit
        , analyzeCustom: \_ _ -> Nothing
        , foreignSemantics: coreForeignSemantics
        , traceIdents: Set.empty
        , onPrepareModule: \_ mod@(Module m) -> do
            when opts.tracePhases $ liftEffect $ logProgress ("[purust] optimize " <> unwrap m.name)
            pure mod
        , onSkipModule: \_ _ -> pure Nothing
        , onCodegenModule: \_ coreFnMod backendMod _ -> do
            curBorrowFns <- if opts.devMode then pure Map.empty else liftEffect $ Ref.read strBorrowFnsRef
            curRcPborrowFns <- if opts.devMode then pure Map.empty else liftEffect $ Ref.read rcPborrowFnsRef
            curPhantomFunctors <- if opts.devMode then pure Set.empty else liftEffect $ Ref.read phantomFunctorsRef
            curPureFns <- if opts.devMode then pure Map.empty else liftEffect $ Ref.read pureFnsRef
            curGpuMods <- if opts.devMode then pure Map.empty else liftEffect $ Ref.read gpuModsRef
            let modBorrow = if opts.devMode then Map.empty else computeModuleStrBorrowFns prep.globalArities prep.globalClassFields curBorrowFns coreFnMod backendMod
                modRcPborrow = if opts.devMode then Map.empty else computeModuleRcPborrowFns prep.globalValueEnums prep.globalArities (Map.union ffiPborrowFns curRcPborrowFns) modBorrow coreFnMod backendMod
                modPhantom = if opts.devMode then Set.empty else computeModulePhantomFunctors backendMod
                modRout = if opts.devMode then { pureFns: Map.empty, gpuExport: Nothing } else computeModuleRoutingExports prep.globalValueEnums prep.globalArities curPureFns coreFnMod backendMod
            when (not opts.devMode) $ liftEffect do
              when (not (Map.isEmpty modBorrow)) $ Ref.modify_ (Map.union modBorrow) strBorrowFnsRef
              when (not (Map.isEmpty modRcPborrow)) $ Ref.modify_ (Map.union modRcPborrow) rcPborrowFnsRef
              when (not (Set.isEmpty modPhantom)) $ Ref.modify_ (Set.union modPhantom) phantomFunctorsRef
              when (not (Map.isEmpty modRout.pureFns)) $ Ref.modify_ (Map.union modRout.pureFns) pureFnsRef
              Ref.modify_ (insertMaybeGpuExport modRout.gpuExport) gpuModsRef
            enqueue { coreFnMod, backendMod, externalStrBorrowFns: curBorrowFns, externalRcPborrowFns: curRcPborrowFns, externalPhantomFunctors: curPhantomFunctors, crossRouting: { externalPureFns: curPureFns, externalGpuMods: curGpuMods, explainRouting: opts.explainRouting }, modBorrow, modRcPborrow, modPhantom, modPureFns: modRout.pureFns, modGpuExport: modRout.gpuExport }
        }
        modulesList

  tOptEnd <- liftEffect Metrics.now

  -- Assemble workspace entries (CachedOnDisk for hits already on disk; FreshModule for new/missing).
  { cacheHits, cacheMisses, cacheStores } <- Metrics.measureVerbose "finalize + emit" \_ -> liftEffect do
    freshMap <- Ref.read freshEmittedRef
    restoredMap <- Ref.read restoredRef
    readsMap <- Ref.read readsRef
    let
      restoredEntries = Map.toUnfoldable restoredMap :: Array (Tuple String LoadedEntry)
      freshEntries = Map.toUnfoldable freshMap :: Array _
    restoredWs <- Parallel.parMapEffect jobs (\(Tuple name entry) -> do
      let key = sanitizeModKey name
      if entry.diskOk then
        pure $ Tuple key (CachedOnDisk
          { crateImports: entry.meta.crateImports
          , directDeps: entry.meta.directDeps
          , codeSize: entry.meta.codeSize
          , cargo: entry.meta.cargo
          , coreUsageTokens: entry.meta.coreUsageTokens
          , hasSpecAccessor: entry.meta.hasSpecAccessor
          , hasFfi: entry.meta.hasFfi
          , exports: entry.meta.exports
          , dottedName: name
          })
      else do
        rust <- Store.loadCachedRustOrFail session' entry
        pure $ Tuple key (FreshModule rust entry.meta.coreUsageTokens entry.meta.hasFfi)
    ) restoredEntries
    freshTokens <- Parallel.parMapEffect jobs (\(Tuple name item) ->
      pure $ Tuple name (scanPurustCoreUsageRaw [ item.res.generated.code ])
    ) freshEntries
    let freshTokensMap = Map.fromFoldable freshTokens
        freshWs = map (\(Tuple name item) ->
          Tuple item.res.modKey (FreshModule item.res.generated (fromMaybe [] (Map.lookup name freshTokensMap)) item.res.hasFfi)
        ) freshEntries
        allWsMods = Map.union (Map.fromFoldable freshWs) (Map.fromFoldable restoredWs)
        moduleExports = Map.fromFoldable $
          map (\(Tuple name item) ->
            let Module m = item.coreFn
            in Tuple item.res.modKey { dotted: name, exports: map unwrap m.exports }
          ) freshEntries
          <> map (\(Tuple name entry) ->
            Tuple (sanitizeModKey name) { dotted: name, exports: entry.meta.exports }
          ) restoredEntries
        postPboShapes =
          Array.concatMap (\(Tuple _ item) -> item.res.shapes) freshEntries
            <> Array.concatMap (\(Tuple _ entry) -> entry.meta.postPboShapes) restoredEntries
        canonicalShapeKey s =
          String.joinWith "," (Array.sortBy compare (Array.nub (Array.filter (not <<< String.null) (String.split (Pattern ",") s))))
        existingShapeKeys = Set.fromFoldable (map canonicalShapeKey prep.allShapes)
        missingPostPbo = Array.filter (\occ -> not (Set.member (canonicalShapeKey occ.shape) existingShapeKeys)) postPboShapes
        finalShapes = if Array.null missingPostPbo then prep.allShapes else prep.allShapes <> chooseRecordShapes missingPostPbo
    let keyToDotted = Map.fromFoldable (map (\n -> Tuple (sanitizeModKey n) n) session.orderedNames)
        loadCachedRustForKey modKey = case Map.lookup modKey keyToDotted >>= flip Map.lookup restoredMap of
          Nothing -> pure Nothing
          Just entry -> Just <$> Store.loadCachedRustOrFail session' entry
    writtenShas <- emitWorkspaceIncremental
      { outDir: opts.outDir
      , devMode: opts.devMode
      , threaded: prep.threaded
      , mainModule: opts.mainModule
      , cargoCatalog
      , ffiPaths
      , fieldRenameMap: prep.fieldRenameMap
      , typedRecordLayouts: prep.typedRecordLayouts
      , allShapes: finalShapes
      , globalArities: prep.globalArities
      , moduleExports
      , allModules: allWsMods
      , loadCachedRust: loadCachedRustForKey
      }
    -- Build FreshSaveInput list and persist to .purust-cache in parallel.
    saveInputs <- Parallel.parMapEffect jobs (\(Tuple name item) -> do
      inp <- lookupOrReadInput item.coreFn
      sum <- lookupOrComputeSummary item.coreFn inp
      let modKey = item.res.modKey
          shas = fromMaybe { libRsSha: "", cargoTomlSha: "", directDeps: [], codeSize: 0 } (Map.lookup modKey writtenShas)
          ffiD = fromMaybe { effs: [], pborrows: Map.empty } (Map.lookup name prep.ffiDirectByMod)
          toks = fromMaybe [] (Map.lookup name freshTokensMap)
          hasSpec = String.contains (Pattern ("pub fn " <> modKey <> "_spec()")) item.res.generated.code
          myIdx = fromMaybe 0 (Map.lookup name session'.indexByName)
          isEarlierDep d = d /= name && maybe false (_ < myIdx) (Map.lookup d session'.indexByName)
          rawDeps = Array.nub $ sum.imports <> Array.mapMaybe (\k -> Map.lookup k keyToDotted) item.res.generated.imports
          depOwners = Array.filter isEarlierDep $ if String.contains (Pattern "purust_gpu_runtime") item.res.generated.code then transitiveDepOwners depsByMod rawDeps else rawDeps
          modDirectives = foldl (\acc qual ->
            let ref = EvalExtern qual
            in case Semantics.lookupDirective ref acc, Semantics.lookupDirective ref directives of
              Nothing, Nothing -> Semantics.insertDirective ref InlineRef InlineAlways acc
              _, _ -> acc
          ) item.backend.directives (Set.toUnfoldable (untypedPrivateGlobals item.coreFn) :: Array (Qualified Ident))
      ih <- hashInterface sum.arities sum.classFields sum.valueEnums sum.uncurriedFns item.modBorrow item.modPhantom ffiD.effs ffiD.pborrows item.modRcPborrow item.modPureFns item.modGpuExport
      let meta :: CachedMeta
          meta =
            { moduleName: name
            , exports: sum.exports
            , imports: sum.imports
            , ffiThreadingReason: sum.ffiThreadingReason
            , ffiRecordStructs: sum.ffiRecordStructs
            , arities: sum.arities
            , classFields: sum.classFields
            , valueEnums: sum.valueEnums
            , uncurriedFns: sum.uncurriedFns
            , shapes: dedupShapes sum.shapes
            , postPboShapes: dedupShapes item.res.shapes
            , classShapes: sum.classShapes
            , classLabels: sum.classLabels
            , strBorrowFns: item.modBorrow
            , phantomFunctors: item.modPhantom
            , ffiDirectEffs: ffiD.effs
            , ffiPborrowFns: ffiD.pborrows
            , rcPborrowFns: item.modRcPborrow
            , pureFns: item.modPureFns, gpuExport: item.modGpuExport
            , monoSigHash: sum.monoSigHash
            , recordTypesHash: sum.recordTypesHash
            , coreUsageTokens: toks
            , crateImports: item.res.generated.imports
            , directDeps: shas.directDeps
            , codeSize: shas.codeSize
            , cargo: item.res.generated.cargo
            , hasFfi: item.res.hasFfi
            , hasSpecAccessor: hasSpec
            , libRsSha: shas.libRsSha
            , cargoTomlSha: shas.cargoTomlSha
            , interfaceHash: ih
            , globalLayoutHash: prep.globalLayoutHash
            , directives: modDirectives
            , implHashes: []
            , readImpls: []
            , readDirectives: []
            , depIfaces: []
            }
      pure
        { name
        , meta
        , rust: item.res.generated
        , backend: item.backend
        , reads: Map.lookup name readsMap
        , depOwners
        }
    ) freshEntries
    stores <- Store.storeFreshModules jobs session' preloaded.live hasCandidates saveInputs
    when (not opts.devMode && not prep.usedFastPath) $ void $
      Store.saveGlobalState session'
        { contextKey: session.contextKey
        , monoSigByMod: prep.monoSigByMod
        , recordTypesByMod: prep.recordTypesByMod
        , typedRecordLayouts: prep.typedRecordLayouts
        }
    pure { cacheHits: Map.size restoredMap, cacheMisses: Map.size freshMap, cacheStores: stores }

  tWsEnd <- liftEffect Metrics.now

  when opts.profileBuild $ liftEffect do
    timings <- Ref.read modTimingsRef
    let
      topSlow = Array.take 10 (Array.sortBy (\a b -> compare b.ms a.ms) timings)
      slowJson = "[" <> String.joinWith "," (map (\r -> "{\"name\":" <> show r.name <> ",\"ms\":" <> show r.ms <> "}") topSlow) <> "]"
      modeStr = if opts.devMode then "dev" else "release"
      firstMiss = if cacheMisses == 0 then "" else fromMaybe "" (Store.firstPromoteMissReason session' prep.globalLayoutHash rawLoaded preloaded)
      profJson =
        "{\"status\":\"completed\""
          <> ",\"mode\":" <> show modeStr
          <> ",\"threaded\":" <> (if prep.threaded then "true" else "false")
          <> ",\"modules\":" <> show (Array.length session'.orderedNames)
          <> ",\"proven_hits\":" <> show (Set.size preloaded.provenHits)
          <> ",\"cache_hits\":" <> show cacheHits
          <> ",\"cache_misses\":" <> show cacheMisses
          <> ",\"cache_stores\":" <> show cacheStores
          <> ",\"first_miss\":" <> show firstMiss
          <> ",\"fast_path\":" <> (if prep.usedFastPath then "true" else "false")
          <> ",\"frontend_ms\":" <> show (Int.round (tFeEnd - tFeStart))
          <> ",\"prepare_ms\":" <> show (Int.round (tPrepEnd - tFeEnd))
          <> ",\"optimize_emit_ms\":" <> show (Int.round (tOptEnd - tPrepEnd))
          <> ",\"workspace_ms\":" <> show (Int.round (tWsEnd - tOptEnd))
          <> ",\"total_ms\":" <> show (Int.round (tWsEnd - tRunStart))
          <> ",\"slowest_modules\":" <> slowJson
          <> "}"
    error ("[purust] build-profile: " <> profJson)

prepareBuildData
  :: CliOptions
  -> Int
  -> LazyFrontendResult
  -> NativeSession
  -> Map String LoadedEntry
  -> Aff PreparedData
prepareBuildData opts jobs lazy session rawLoaded = do
  let missingFromCache = Array.filter (\k -> not (Map.member k lazy.compiledMap) && not (Map.member k rawLoaded)) lazy.orderedKeys
  if Array.null missingFromCache then do
    let dirtyMods = Array.mapMaybe (\k -> Map.lookup k lazy.compiledMap) lazy.orderedKeys
    dirtyInputsArr <- liftEffect $ Parallel.parMapEffect jobs (readModuleInput opts.ffiDir) dirtyMods
    let dirtyInputs = Map.fromFoldable dirtyInputsArr
    dirtySumsArr <- liftEffect $ Parallel.parMapEffect jobs (\mod@(Module m) -> do
      let dotted = unwrap m.name
          inp = fromMaybe { source: "", ffiPath: Nothing, ffiContent: "" } (Map.lookup dotted dirtyInputs)
      s <- computeModuleSummary opts.devMode mod inp.source inp.ffiContent
      pure (Tuple dotted s)
    ) dirtyMods
    let dirtySummaries = Map.fromFoldable dirtySumsArr
    fastLayouts <-
      if opts.devMode then pure (Just Map.empty)
      else liftEffect $ Store.loadGlobalState session >>= case _ of
        Nothing -> pure Nothing
        Just gst ->
          let ok = Array.all (\(Tuple nm sum) ->
                Map.lookup nm gst.monoSigByMod == Just sum.monoSigHash
                  && Map.lookup nm gst.recordTypesByMod == Just sum.recordTypesHash
              ) dirtySumsArr
          in pure (if ok then Just gst.typedRecordLayouts else Nothing)
    case fastLayouts of
      Just layouts ->
        liftEffect $ pure $ finalizePrepared opts true lazy.compiledMap dirtyInputs dirtySummaries rawLoaded Map.empty Map.empty layouts session.orderedNames
      Nothing ->
        prepareFull opts jobs lazy rawLoaded session.orderedNames
  else
    prepareFull opts jobs lazy rawLoaded session.orderedNames

prepareFull
  :: CliOptions
  -> Int
  -> LazyFrontendResult
  -> Map String LoadedEntry
  -> Array String
  -> Aff PreparedData
prepareFull opts jobs lazy rawLoaded orderedNames = do
  let missingKeys = Array.filter (\k -> not (Map.member k lazy.compiledMap)) orderedNames
  matMap <- lazy.materializeKeys missingKeys
  let fullMap = Map.union lazy.compiledMap matMap
      rawList = List.fromFoldable (Array.mapMaybe (\k -> Map.lookup k fullMap) orderedNames)
      preMonoArr = List.toUnfoldable rawList :: Array (Module Ann)
      preMonoMap =
        if opts.devMode then Map.empty
        else Map.fromFoldable $ map (\(Module m) ->
          Tuple (unwrap m.name) { declCount: Array.length m.decls, dataCount: Array.length m.dataDecls }
        ) preMonoArr
      monoList =
        if opts.devMode then rawList
        else
          let
            gt0 = buildGlobalTypes preMonoArr
            mono1 = monomorphizeLocalConstrained gt0 rawList
            gt1 = Array.foldl (\acc mod@(Module m) ->
              case Map.lookup (unwrap m.name) preMonoMap of
                Just p | Array.length m.decls == p.declCount -> acc
                _ -> addModuleTypes acc mod
            ) gt0 (Array.fromFoldable mono1)
          in monomorphizeAdts gt1 mono1
      finalArr = List.toUnfoldable monoList :: Array (Module Ann)
  inputsArr <- liftEffect $ Parallel.parMapEffect jobs (readModuleInput opts.ffiDir) finalArr
  let inputsMap = Map.fromFoldable inputsArr
  sumsArr <- liftEffect $ Parallel.parMapEffect jobs (\mod@(Module m) -> do
    let dotted = unwrap m.name
        inp = fromMaybe { source: "", ffiPath: Nothing, ffiContent: "" } (Map.lookup dotted inputsMap)
    s <- computeModuleSummary opts.devMode mod inp.source inp.ffiContent
    pure (Tuple dotted s)
  ) finalArr
  let sumsMap = Map.fromFoldable sumsArr
      freshModMap = Map.fromFoldable (map (\m@(Module r) -> Tuple (unwrap r.name) m) finalArr)
      monoSigByMod = Map.fromFoldable $ map (\(Module m) ->
        let dotted = unwrap m.name
            pre = Map.lookup dotted preMonoMap
            cur = Map.lookup dotted sumsMap
            changed = case pre of
              Just p -> Array.length m.decls /= p.declCount || Array.length m.dataDecls /= p.dataCount
              Nothing -> true
        in Tuple dotted (if changed then "MODIFIED" else fromMaybe "" (map _.monoSigHash cur))
      ) finalArr
      recordTypesByMod = Map.fromFoldable $ map (\(Tuple k s) -> Tuple k s.recordTypesHash) sumsArr
      allFfiContent = String.joinWith "\n" (map (\(Tuple _ inp) -> inp.ffiContent) inputsArr)
      shapeOccs = Array.concatMap (\(Tuple _ s) -> s.shapes) sumsArr
      classShapeOccs = Array.concatMap (\(Tuple _ s) -> map (\sh -> { literal: false, shape: sh }) s.classShapes) sumsArr
      allShapes = chooseRecordShapes (shapeOccs <> classShapeOccs)
      shapeLabels = Set.fromFoldable (Array.filter (not <<< String.null) (Array.concatMap (String.split (Pattern ",")) allShapes))
      classLabels = Set.fromFoldable (Array.concatMap (\(Tuple _ s) -> s.classLabels) sumsArr)
      fieldRenameMap = fieldRenames (Set.union shapeLabels classLabels)
      knownRecordShapes = Set.fromFoldable $ map canonicalShape allShapes
      classStructs = Set.fromFoldable (map (\occ -> recordStructName fieldRenameMap (String.split (Pattern ",") occ.shape)) classShapeOccs)
      renamedStructs = Set.fromFoldable $ Array.mapMaybe (\shape ->
        let labels = String.split (Pattern ",") shape
        in if Array.any (\l -> fromMaybe l (Map.lookup l fieldRenameMap) /= l) labels
           then Just (recordStructName fieldRenameMap labels) else Nothing
      ) (Array.fromFoldable knownRecordShapes)
      typedRecordLayouts = if opts.devMode then Map.empty else computeTypedRecordLayouts (recordStructName fieldRenameMap) (Set.union classStructs renamedStructs) allFfiContent finalArr
  liftEffect $ pure $ finalizePrepared opts false freshModMap inputsMap sumsMap rawLoaded monoSigByMod recordTypesByMod typedRecordLayouts orderedNames

finalizePrepared
  :: CliOptions
  -> Boolean
  -> Map String (Module Ann)
  -> Map String ModuleInput
  -> Map String ModuleSummary
  -> Map String LoadedEntry
  -> Map String String
  -> Map String String
  -> TypedRecordLayouts
  -> Array String
  -> PreparedData
finalizePrepared opts usedFastPath freshModules freshInputs freshSummaries rawLoaded monoSigByMod recordTypesByMod typedRecordLayouts orderedNames =
  let
    metaFor name = case Map.lookup name freshSummaries of
      Just s -> Just
        { imports: s.imports
        , ffiThreadingReason: s.ffiThreadingReason
        , ffiRecordStructs: s.ffiRecordStructs
        , arities: s.arities
        , classFields: s.classFields
        , valueEnums: s.valueEnums
        , uncurriedFns: s.uncurriedFns
        , shapes: s.shapes
        , classShapes: s.classShapes
        , classLabels: s.classLabels
        }
      Nothing -> map (\e ->
        { imports: e.meta.imports
        , ffiThreadingReason: e.meta.ffiThreadingReason
        , ffiRecordStructs: e.meta.ffiRecordStructs
        , arities: e.meta.arities
        , classFields: e.meta.classFields
        , valueEnums: e.meta.valueEnums
        , uncurriedFns: e.meta.uncurriedFns
        , shapes: e.meta.shapes
        , classShapes: e.meta.classShapes
        , classLabels: e.meta.classLabels
        }) (Map.lookup name rawLoaded)
    allMetas = Array.mapMaybe (\n -> map (Tuple n) (metaFor n)) orderedNames
    shapeOccs = Array.concatMap (\(Tuple _ m) -> m.shapes) allMetas
    classShapeOccs = Array.concatMap (\(Tuple _ m) -> map (\sh -> { literal: false, shape: sh }) m.classShapes) allMetas
    allShapes = chooseRecordShapes (shapeOccs <> classShapeOccs)
    shapeLabels = Set.fromFoldable (Array.filter (not <<< String.null) (Array.concatMap (String.split (Pattern ",")) allShapes))
    classLabels = Set.fromFoldable (Array.concatMap (\(Tuple _ m) -> m.classLabels) allMetas)
    fieldRenameMap = fieldRenames (Set.union shapeLabels classLabels)
    knownRecordShapes = Set.fromFoldable $ map canonicalShape allShapes
    ffiStructsSet = Set.fromFoldable (Array.concatMap (\(Tuple _ m) -> m.ffiRecordStructs) allMetas)
    activeKnownRecordShapes =
      if not opts.devMode then knownRecordShapes
      else Set.filter (\shape -> Set.member (recordStructName fieldRenameMap (String.split (Pattern ",") shape)) ffiStructsSet) knownRecordShapes
    globalArities = foldl (\acc (Tuple _ m) -> Map.union m.arities acc) Map.empty allMetas
    globalClassFields = foldl (\acc (Tuple _ m) -> Map.union m.classFields acc) Map.empty allMetas
    globalValueEnums = foldl (\acc (Tuple _ m) -> Set.union m.valueEnums acc) Set.empty allMetas
    globalUncurriedFns = foldl (\acc (Tuple _ m) -> Set.union m.uncurriedFns acc) Set.empty allMetas
    autoThreadedReason =
      if opts.threadedFlag || opts.singleThreadedFlag then Nothing
      else detectThreadedReasonFromPrecomputed opts.mainModule $
        map (\(Tuple name m) -> { name, imports: m.imports, ffiReason: m.ffiThreadingReason }) allMetas
    threaded = opts.threadedFlag || (not opts.singleThreadedFlag && isJust autoThreadedReason)
    ffiDirectByMod =
      if opts.devMode then Map.empty
      else Map.fromFoldable $ Array.mapMaybe (\name ->
        case Map.lookup name freshModules of
          Just (Module m) ->
            let modName = sanitizeModKey name
                inp = fromMaybe { source: "", ffiPath: Nothing, ffiContent: "" } (Map.lookup name freshInputs)
                info =
                  if inp.ffiContent == "" || Map.isEmpty m.foreign then { effs: [], pborrows: Map.empty }
                  else
                    let r = collectFfiDirectInfo
                          { modName, modPrefix: modName <> "_", threaded, valueEnums: globalValueEnums
                          , fieldRenames: fieldRenameMap, knownRecordShapes, foreignDataNames: foreignUnboundTypes inp.source ""
                          }
                          m.foreign inp.ffiContent
                    in { effs: map (\d -> { name: d.name, effName: d.effName, argTypes: d.argTypes, isST: d.noFastExn }) r.directEffs, pborrows: r.pborrowFns }
            in Just (Tuple name info)
          Nothing -> map (\e -> Tuple name { effs: e.meta.ffiDirectEffs, pborrows: e.meta.ffiPborrowFns }) (Map.lookup name rawLoaded)
      ) orderedNames
    globalLayoutHash = hashGlobalLayout threaded fieldRenameMap activeKnownRecordShapes typedRecordLayouts
  in
    { usedFastPath
    , freshModules
    , freshInputs
    , freshSummaries
    , monoSigByMod
    , recordTypesByMod
    , typedRecordLayouts
    , allShapes
    , fieldRenameMap
    , activeKnownRecordShapes
    , globalArities
    , globalClassFields
    , globalValueEnums
    , globalUncurriedFns
    , ffiDirectByMod
    , threaded
    , autoThreadedReason
    , globalLayoutHash
    }

scanCacheInput :: Maybe String -> Mu.ModuleManifestEntry -> Effect ModuleCacheInput
scanCacheInput ffiDir entry = do
  let adjRs = case String.stripSuffix (Pattern ".purs") entry.path of
        Just base -> base <> ".rs"
        Nothing -> ""
  adjStamp <- if adjRs == "" then pure "" else Bin.fileStamp adjRs
  Tuple ffiPath ffiStamp <-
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
