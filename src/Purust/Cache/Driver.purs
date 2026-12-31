-- | Observation-driven incremental build driver for the native Go host.
-- | Combines lazy `mu` cache materialization, per-module metadata preloading,
-- | PBO early-cutoff validation, and incremental Cargo workspace emission.
module Purust.Cache.Driver
  ( runCachedBuild
  , runCachedBuildWithWarm
  ) where

import Prelude

import Data.Array as Array
import Data.Either (Either(..))
import Data.Foldable (foldl)
import Data.FunctorWithIndex (mapWithIndex)
import Data.Int as Int
import Data.List as List
import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe, isJust, maybe)
import Data.Newtype (unwrap)
import Data.Set (Set)
import Data.Set as Set
import Data.String as String
import Data.String.Pattern (Pattern(..))
import Data.Traversable (for_)
import Data.Tuple (Tuple(..))
import Effect (Effect)
import Effect.Aff (Aff, attempt, runAff_, throwError)
import Effect.Class (liftEffect)
import Effect.Console (error)
import Effect.Exception as Exception
import Effect.Ref (Ref)
import Effect.Ref as Ref
import Main.Options (CliOptions)
import Node.Process as Process
import PureScript.Backend.Optimizer.Builder (untypedPrivateGlobals)
import PureScript.Backend.Optimizer.Cache as PboCache
import PureScript.Backend.Optimizer.CoreFn (Ann, ExprType, Ident, Module(..), Qualified)
import PureScript.Backend.Optimizer.Observation as Observation
import PureScript.Backend.Optimizer.Semantics (EvalRef(..), InlineAccessor(..), InlineDirective(..))
import PureScript.Backend.Optimizer.Semantics as Semantics
import Purust.Analysis.ModuleMetadata (chooseRecordShapes)
import Purust.Analysis.PurlogDemand (PurlogDemandResult, applyDemandTag, computePurlogDemand, emptyPurlogDemand, formatDemandSummary, matchesDemandTag, pruneModuleWithDemand, tagMonoSigMap)
import Purust.Analysis.RecordLayouts (TypedRecordLayouts, computeTypedRecordLayoutsWith, emptyTypedRecordLayouts)
import Purust.Cache.Bin as Bin
import Purust.Cargo.Deps (loadCargoCatalog)
import Purust.Cache.ModuleSummary (ModuleSummary, canonicalShape, classifyFastPathDirty, computeModuleSummary, computePreMonoHashes, dedupShapes, emptyStubModule, hashGlobalLayout, sanitizeModKey, scanCacheInput)
import Purust.Cache.RoutingWire (insertMaybeGpuExport, transitiveDepOwners)
import Purust.Cache.PostPbo (EmittedEntry, runPostPboOptimizeAndGenerate, runStandardOptimizeAndGenerate)
import Purust.Cache.Store (DaemonWarmState, LoadedEntry, NativeSession, emptyDaemonWarmState)
import Purust.Cache.Store as Store
import Purust.Cache.Wire (CachedFfiDirectEff, CachedMeta, GlobalCacheState, hashImplementations, hashInterface)
import Purust.CodeGen (fieldRenames, recordStructName)
import Purust.EmitModule (ModuleInput, cachedToDirectEffMap, computeModuleCross, directEffMapToCached, emptyCrossModState, hashDirectives, loadStandardDirectives, mergeCrossModState, readModuleInput)
import Purust.ForeignTypes (foreignUnboundTypes)
import Purust.Frontend.Compile (LazyFrontendResult, runMuFrontendLazy)
import Purust.IdiomaticFfi (collectFfiDirectInfo)
import Purust.Metrics as Metrics
import Purust.Opt.AdtMonomorph (monomorphizeAdts)
import Purust.Opt.DecoderSchemas (decoderSchemaDirectives)
import Purust.Opt.Monomorphization (addModuleTypes, buildGlobalTypes, monomorphizeLocalConstrainedWithInfo, rewriteCallerModule)
import Purust.Parallel as Parallel
import Purust.Threading (scanPurustCoreUsageRaw)
import Purust.Threading.Reachability (computeSingleThreadedKeepByMod, computeValueReachability, serializeSingleThreadedKeep)
import Purust.Workspace (WorkspaceModule(..), emitWorkspaceIncremental)

type PreparedData =
  { usedFastPath :: Boolean
  , freshModules :: Map String (Module Ann)
  , freshInputs :: Map String ModuleInput
  , freshSummaries :: Map String ModuleSummary
  , monoSigByMod :: Map String String
  , effectiveMonoSigByMod :: Map String String
  , recordTypesByMod :: Map String String
  , monoSpecIndex :: Map String (Set String)
  , crossMonoTagByMod :: Map String String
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
  , singleThreadedKeepByMod :: Map String (Array String)
  , globalLayoutHash :: String
  , purlogDemand :: PurlogDemandResult
  }

runCachedBuild :: CliOptions -> Boolean -> (String -> Effect Unit) -> Number -> Aff Unit
runCachedBuild = runCachedBuildWithWarm Nothing

runCachedBuildWithWarm
  :: Maybe (Ref DaemonWarmState) -> CliOptions -> Boolean -> (String -> Effect Unit) -> Number -> Aff Unit
runCachedBuildWithWarm mbWarmRef opts pruneToMain logProgress tRunStart = do
  tFeStart <- liftEffect Metrics.now
  warm0 <- liftEffect $ maybe (pure emptyDaemonWarmState) Ref.read mbWarmRef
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
      , warmCache: warm0.muCache
      , cachedProject: warm0.project
      , cachedProjectPruned: warm0.projectPruned
      }
  liftEffect $ for_ mbWarmRef \r ->
    Ref.modify_ (\st -> st { muCache = lazy.warmCache, project = Just lazy.spagoProject, projectPruned = lazy.usedFast, moduleNames = lazy.orderedKeys }) r
  tFeEnd <- liftEffect Metrics.now
  go (Array.length lazy.orderedKeys + 1) lazy tFeStart tFeEnd
  where
  go retriesLeft lazy tFeStart tFeEnd = do
    res <- attempt (runCachedAttempt mbWarmRef opts pruneToMain lazy logProgress tRunStart tFeStart tFeEnd)
    case res of
      Right _ -> pure unit
      Left err
        | retriesLeft > 0 && String.contains (Pattern Store.cacheCorruptMarker) (Exception.message err) ->
            go (retriesLeft - 1) lazy tFeStart tFeEnd
        | otherwise -> throwError err

runCachedAttempt
  :: Maybe (Ref DaemonWarmState) -> CliOptions -> Boolean -> LazyFrontendResult -> (String -> Effect Unit) -> Number -> Number -> Number -> Aff Unit
runCachedAttempt mbWarmRef opts pruneToMain lazy logProgress tRunStart tFeStart tFeEnd = do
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

  warmState <- liftEffect $ maybe (pure emptyDaemonWarmState) Ref.read mbWarmRef
  noPurlogEnv <- liftEffect $ Process.lookupEnv "PURUST_NO_PURLOG"
  noPostPboEnv <- liftEffect $ Process.lookupEnv "PURUST_NO_POST_PBO_DEMAND"
  let usePurlog = not opts.devMode && not opts.libMode && pruneToMain && noPurlogEnv /= Just "1"
      usePostPbo = usePurlog && noPostPboEnv /= Just "1"
  { loaded: rawLoaded, warmMeta: preloadedWarmMeta } <- liftEffect $ Store.preloadMetaWithWarm jobs session warmState.metaCache
  prep <- prepareBuildData opts usePurlog jobs lazy session rawLoaded warmState.globalState
  case prep.autoThreadedReason of
    Just reason -> liftEffect $ logProgress ("[purust] auto-enabled --threaded (" <> reason <> " detected)")
    Nothing -> pure unit
  when (prep.purlogDemand.enabled && opts.verbose) $ liftEffect $ logProgress (formatDemandSummary prep.purlogDemand)
  let directives = if opts.devMode then baseDirectives0 else decoderSchemaDirectives opts.jsonSchemas prep.globalArities baseDirectives0
      session' = session { baseDirectives = directives }
      validLoaded =
        if opts.devMode then rawLoaded
        else if prep.usedFastPath then Map.filterWithKey (\name e -> matchesDemandTag prep.purlogDemand name e.meta.monoSigHash) rawLoaded
        else Map.filterWithKey (\name e -> Map.lookup name prep.effectiveMonoSigByMod == Just e.meta.monoSigHash) rawLoaded
  preloaded <- liftEffect $ Store.promotePrefix session' prep.globalLayoutHash validLoaded
  let hasCandidates = not (Map.isEmpty preloaded.candidates)

  tPrepEnd <- liftEffect Metrics.now

  -- Initialize per-module cross-module maps with proven cache hits.
  let provenEntries = if opts.devMode then [] else Array.mapMaybe (flip Map.lookup preloaded.loaded) (Set.toUnfoldable preloaded.provenHits :: Array String)
  -- In `--dev`, publish fresh modules' interface hashes up front so early cutoff
  -- can validate downstream candidates as soon as PBO finishes a fresh module.
  when (opts.devMode && hasCandidates) $ liftEffect do
    for_ (Map.toUnfoldable prep.freshSummaries :: Array (Tuple String ModuleSummary)) \(Tuple nm sum) -> do
      ih <- hashInterface sum.arities sum.classFields sum.valueEnums sum.uncurriedFns Map.empty Set.empty [] [] Map.empty Map.empty Map.empty Map.empty Nothing Map.empty Map.empty Map.empty Map.empty
      Store.publishOwnerIfaceHash preloaded.live nm ih

  let entryCross e =
        { strBorrow: e.meta.strBorrowFns
        , rcPborrow: e.meta.rcPborrowFns
        , unboxedRet: e.meta.unboxedRetFns
        , phantom: e.meta.phantomFunctors
        , directEffs: cachedToDirectEffMap e.meta.pureDirectEffs
        , pureFns: e.meta.pureFns
        , gpuMods: insertMaybeGpuExport e.meta.gpuExport Map.empty
        , gpuExport: e.meta.gpuExport, stWorkers: e.meta.stWorkers, stringInto: e.meta.stringIntoFns, strBuilderWorkers: e.meta.strBuilderWorkers, valBorrow: e.meta.valBorrowFns
        }
  crossRef <- liftEffect $ Ref.new (foldl (\acc e -> mergeCrossModState (entryCross e) acc) emptyCrossModState provenEntries)
  readsRef <- liftEffect $ Ref.new (Map.empty :: Map String Observation.Reads)
  freshEmittedRef <- liftEffect $ Ref.new (Map.empty :: Map String EmittedEntry)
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
        , borrowedRefParams: d.borrowedRefParams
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
      , keepSingleThreadedFfiByMod: prep.singleThreadedKeepByMod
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
            , reachability: e.meta.reachability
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
        Just m -> pruneModuleWithDemand prep.purlogDemand m
        Nothing -> case Map.lookup name rawLoaded of
          Just e -> emptyStubModule name e.meta.imports
          Nothing -> emptyStubModule name []
    ) session.orderedNames
    prepareFresh mod@(Module m) =
      if m.path /= "" || not (Array.null m.decls) || not (Map.isEmpty m.foreign) then pure mod
      else liftEffect (lazy.materializeOne (unwrap m.name)) >>= case _ of
        Left err -> throwError (Exception.error err)
        Right realMod -> pure (pruneModuleWithDemand prep.purlogDemand realMod)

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
                    curCross <- Ref.read crossRef
                    let modCross = computeModuleCross emitEnv curCross done.coreFnModule done.backendMod
                        ffiD = fromMaybe { effs: [], pborrows: Map.empty } (Map.lookup name prep.ffiDirectByMod)
                    inp <- lookupOrReadInput done.coreFnModule
                    sum <- lookupOrComputeSummary done.coreFnModule inp
                    ih <- hashInterface sum.arities sum.classFields sum.valueEnums sum.uncurriedFns modCross.strBorrow modCross.phantom ffiD.effs (directEffMapToCached modCross.directEffs) ffiD.pborrows modCross.rcPborrow modCross.unboxedRet modCross.pureFns modCross.gpuExport modCross.stWorkers modCross.stringInto modCross.strBuilderWorkers modCross.valBorrow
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
          when (not opts.devMode) $
            Ref.modify_ (mergeCrossModState (entryCross entry)) crossRef
          Ref.modify_ (Map.insert name entry) restoredRef
        Nothing -> Exception.throw (Store.cacheCorruptMarker <> ": missing restored entry for " <> name)
    publish item = do
      when opts.profileBuild $
        Ref.modify_ (\xs -> Array.snoc xs { name: item.res.dotted, ms: item.res.elapsed }) modTimingsRef
      Ref.modify_ (Map.insert item.res.dotted item) freshEmittedRef

  Metrics.measureVerbose "optimize + generate" \_ ->
    if not usePostPbo then
      runStandardOptimizeAndGenerate
        { jobs, devMode: opts.devMode, tracePhases: opts.tracePhases, rewriteLimit: opts.rewriteLimit
        , directives, preloaded, prepareFresh, loadCachedImpls: Store.loadCachedImpls session' preloaded
        , observer, onReuse: \_ m b -> onReuse unit m b, scheduler, emitEnv, crossRef
        , lookupOrReadInput, publish, logProgress, modulesList
        }
    else
      runPostPboOptimizeAndGenerate
        { jobs, mainModule: opts.mainModule, verbose: opts.verbose, tracePhases: opts.tracePhases, rewriteLimit: opts.rewriteLimit
        , orderedNames: session.orderedNames, directives, preloaded, prepareFresh
        , loadCachedImpls: Store.loadCachedImpls session' preloaded, observer, onReuse: \_ m b -> onReuse unit m b
        , scheduler, emitEnv, crossRef, restoredRef
        , baseReachFor: \name -> case Map.lookup name prep.freshSummaries of
            Just s -> Just s.reachability
            Nothing -> map _.meta.reachability (Map.lookup name rawLoaded)
        , lookupOrReadInput, publish, logProgress, modulesList
        }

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
      , libMode: opts.libMode
      , libName: opts.libName
      , mainModule: opts.mainModule
      , pruneUnreachable: true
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
      let pureEffsCached = directEffMapToCached item.modCross.directEffs
      ih <- hashInterface sum.arities sum.classFields sum.valueEnums sum.uncurriedFns item.modCross.strBorrow item.modCross.phantom ffiD.effs pureEffsCached ffiD.pborrows item.modCross.rcPborrow item.modCross.unboxedRet item.modCross.pureFns item.modCross.gpuExport item.modCross.stWorkers item.modCross.stringInto item.modCross.strBuilderWorkers item.modCross.valBorrow
      let meta :: CachedMeta
          meta =
            { moduleName: name
            , exports: sum.exports
            , imports: sum.imports
            , ffiThreadingReason: sum.ffiThreadingReason
            , reachability: sum.reachability
            , ffiRecordStructs: sum.ffiRecordStructs
            , arities: sum.arities
            , classFields: sum.classFields
            , valueEnums: sum.valueEnums
            , uncurriedFns: sum.uncurriedFns
            , shapes: dedupShapes sum.shapes
            , postPboShapes: dedupShapes item.res.shapes
            , classShapes: sum.classShapes
            , classLabels: sum.classLabels
            , strBorrowFns: item.modCross.strBorrow
            , phantomFunctors: item.modCross.phantom
            , ffiDirectEffs: ffiD.effs
            , pureDirectEffs: pureEffsCached
            , ffiPborrowFns: ffiD.pborrows
            , rcPborrowFns: item.modCross.rcPborrow
            , unboxedRetFns: item.modCross.unboxedRet
            , pureFns: item.modCross.pureFns, gpuExport: item.modCross.gpuExport, stWorkers: item.modCross.stWorkers, stringIntoFns: item.modCross.stringInto, strBuilderWorkers: item.modCross.strBuilderWorkers, valBorrowFns: item.modCross.valBorrow
            , monoSigHash: applyDemandTag prep.purlogDemand name (fromMaybe sum.monoSigHash (Map.lookup name prep.effectiveMonoSigByMod))
            , recordTypesHash: sum.recordTypesHash
            , postPboDeclRefs: item.postPboRefs
            , postPboWhole: item.postPboWhole
            , postPboLiveDecls: item.postPboLive
            , postPboExtDecls: item.postPboExt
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
    storeRes <- Store.storeFreshModulesWithMeta jobs session' preloaded.live hasCandidates saveInputs
    let newGlobalState =
          if not opts.devMode && not prep.usedFastPath then
            Just { contextKey: session.contextKey, monoSigByMod: prep.monoSigByMod, recordTypesByMod: prep.recordTypesByMod, monoSpecIndex: prep.monoSpecIndex, crossMonoTagByMod: prep.crossMonoTagByMod, typedRecordLayouts: prep.typedRecordLayouts }
          else Nothing
    for_ newGlobalState \gst -> void $ Store.saveGlobalState session' gst
    for_ mbWarmRef \r -> do
      let reemitted = Array.filter (\e -> not e.diskOk) (Array.fromFoldable (Map.values restoredMap))
      updatedWarmMeta <- Store.refreshWarmMeta session' preloadedWarmMeta storeRes.savedMetas reemitted
      Ref.modify_ (\st -> st
        { metaCache = updatedWarmMeta
        , globalState = maybe st.globalState Just newGlobalState
        , resolvedFfiPaths = Array.fromFoldable (Map.values ffiPaths)
        }) r
    pure { cacheHits: Map.size restoredMap, cacheMisses: Map.size freshMap, cacheStores: storeRes.stored }

  liftEffect PboCache.beginPurmetaBuild
  tWsEnd <- liftEffect Metrics.now

  when opts.profileBuild $ liftEffect do
    timings <- Ref.read modTimingsRef
    let
      topSlow = Array.take 10 (Array.sortBy (\a b -> compare b.ms a.ms) timings)
      slowJson = "[" <> String.joinWith "," (map (\r -> "{\"name\":" <> show r.name <> ",\"ms\":" <> show r.ms <> "}") topSlow) <> "]"
      modeStr = if opts.devMode then "dev" else "release"
      firstMiss = if cacheMisses == 0 then "" else fromMaybe "" (Store.firstPromoteMissReason session' prep.globalLayoutHash validLoaded preloaded)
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
  :: CliOptions -> Boolean -> Int -> LazyFrontendResult -> NativeSession -> Map String LoadedEntry -> Maybe GlobalCacheState -> Aff PreparedData
prepareBuildData opts usePurlog jobs lazy session rawLoaded warmGlobalState = do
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
    fastCheck <-
      if opts.devMode then pure (Just { layouts: emptyTypedRecordLayouts, callerMods: Set.empty, specIndex: Map.empty, crossTags: Map.empty })
      else liftEffect $ Store.loadGlobalStateWithWarm session warmGlobalState >>= case _ of
        Nothing -> pure Nothing
        Just gst -> pure (classifyFastPathDirty (Array.length session.orderedNames) gst dirtySumsArr)
    case fastCheck of
      Just fc -> do
        let rewrittenMap =
              if Set.isEmpty fc.callerMods then lazy.compiledMap
              else mapWithIndex (\nm mod -> if Set.member nm fc.callerMods then rewriteCallerModule fc.specIndex mod else mod) lazy.compiledMap
            callerModsToSum = Array.mapMaybe (\nm -> Tuple nm <$> Map.lookup nm rewrittenMap) (Array.fromFoldable fc.callerMods)
        rewrittenSumsArr <- liftEffect $ Parallel.parMapEffect jobs (\(Tuple nm mod) -> do
          let inp = fromMaybe { source: "", ffiPath: Nothing, ffiContent: "" } (Map.lookup nm dirtyInputs)
          Tuple nm <$> computeModuleSummary opts.devMode mod inp.source inp.ffiContent
        ) callerModsToSum
        let finalDirtySummaries = Map.union (Map.fromFoldable rewrittenSumsArr) dirtySummaries
            fastEffective = mapWithIndex (\nm sum -> sum.monoSigHash <> fromMaybe "" (Map.lookup nm fc.crossTags)) finalDirtySummaries
        liftEffect $ pure $ finalizePrepared opts usePurlog true Nothing rewrittenMap dirtyInputs finalDirtySummaries rawLoaded Map.empty fastEffective Map.empty Map.empty Map.empty fc.layouts session.orderedNames
      Nothing ->
        prepareFull opts usePurlog jobs lazy rawLoaded session.orderedNames
  else
    prepareFull opts usePurlog jobs lazy rawLoaded session.orderedNames

prepareFull :: CliOptions -> Boolean -> Int -> LazyFrontendResult -> Map String LoadedEntry -> Array String -> Aff PreparedData
prepareFull opts usePurlog jobs lazy rawLoaded orderedNames = do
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
      monoResult =
        if opts.devMode then { modules: rawList, modifiedMods: Set.empty, instantiatedMods: Set.empty, crossMonoSpecsByMod: Map.empty, monoSpecIndex: Map.empty }
        else
          let
            gt0 = buildGlobalTypes preMonoArr
            mono1Res = monomorphizeLocalConstrainedWithInfo gt0 rawList
            gt1 = Array.foldl (\acc mod@(Module m) ->
              case Map.lookup (unwrap m.name) preMonoMap of
                Just p | Array.length m.decls == p.declCount -> acc
                _ -> addModuleTypes acc mod
            ) gt0 (Array.fromFoldable mono1Res.modules)
          in { modules: monomorphizeAdts gt1 mono1Res.modules, modifiedMods: mono1Res.modifiedMods, instantiatedMods: mono1Res.instantiatedMods, crossMonoSpecsByMod: mono1Res.crossMonoSpecsByMod, monoSpecIndex: mono1Res.monoSpecIndex }
      finalArr = List.toUnfoldable monoResult.modules :: Array (Module Ann)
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
      isDefiningMod dotted m =
        Set.member dotted monoResult.instantiatedMods || case Map.lookup dotted preMonoMap of
          Just p -> Array.length m.decls /= p.declCount || Array.length m.dataDecls /= p.dataCount
          Nothing -> true
      callerOnlyNames =
        if opts.devMode then []
        else Array.mapMaybe (\(Module m) ->
          let dotted = unwrap m.name
          in if not (isDefiningMod dotted m) && Set.member dotted monoResult.modifiedMods then Just dotted else Nothing
        ) finalArr
  callerPreHashesArr <- liftEffect $ Parallel.parMapEffect jobs (\dotted ->
    case Map.lookup dotted fullMap of
      Just preMod -> Tuple dotted <$> computePreMonoHashes preMod
      Nothing -> pure (Tuple dotted { monoSigHash: "", recordTypesHash: "" })
  ) callerOnlyNames
  let callerPreHashes = Map.fromFoldable callerPreHashesArr
      monoSigByMod = Map.fromFoldable $ map (\(Module m) ->
        let dotted = unwrap m.name
        in Tuple dotted $ if isDefiningMod dotted m then "MODIFIED"
           else maybe (fromMaybe "" (map _.monoSigHash (Map.lookup dotted sumsMap))) (\h -> "CALLER:" <> h.monoSigHash) (Map.lookup dotted callerPreHashes)
      ) finalArr
      crossMonoTagByMod = Map.mapMaybe (\specs -> if Array.null specs then Nothing else Just (":cm:" <> Bin.sha256Utf8 (String.joinWith "\x00" (Array.sort specs)))) monoResult.crossMonoSpecsByMod
      effectiveMonoSigByMod = Map.fromFoldable $ map (\(Tuple dotted s) -> Tuple dotted (s.monoSigHash <> fromMaybe "" (Map.lookup dotted crossMonoTagByMod))) sumsArr
      recordTypesByMod = Map.fromFoldable $ map (\(Tuple k s) -> Tuple k (maybe s.recordTypesHash _.recordTypesHash (Map.lookup k callerPreHashes))) sumsArr
      allFfiContent = String.joinWith "\n" (map (\(Tuple _ inp) -> inp.ffiContent) inputsArr)
      shapeOccs = Array.concatMap (\(Tuple _ s) -> s.shapes) sumsArr
      classShapeOccs = Array.concatMap (\(Tuple _ s) -> map (\sh -> { literal: false, shape: sh }) s.classShapes) sumsArr
      allShapes = chooseRecordShapes (shapeOccs <> classShapeOccs)
      shapeLabels = Set.fromFoldable (Array.filter (not <<< String.null) (Array.concatMap (String.split (Pattern ",")) allShapes))
      classLabels = Set.fromFoldable (Array.concatMap (\(Tuple _ s) -> s.classLabels) sumsArr)
      fieldRenameMap = fieldRenames (Set.union shapeLabels classLabels)
      knownRecordShapes = Set.fromFoldable $ map canonicalShape allShapes
      classStructs = Set.fromFoldable (map (\occ -> recordStructName fieldRenameMap (String.split (Pattern ",") occ.shape)) classShapeOccs)
      collidingStructs =
        (Array.foldl (\acc shape ->
          let sn = recordStructName fieldRenameMap (String.split (Pattern ",") shape)
          in if Set.member sn acc.seen
               then acc { dup = Set.insert sn acc.dup }
               else acc { seen = Set.insert sn acc.seen }
        ) { seen: Set.empty, dup: Set.empty } (Array.fromFoldable knownRecordShapes)).dup
      knownStructNames = Set.fromFoldable (map (\shape -> recordStructName fieldRenameMap (String.split (Pattern ",") shape)) (Array.fromFoldable knownRecordShapes))
      ffiByMod = Map.fromFoldable (map (\(Tuple k inp) -> Tuple k inp.ffiContent) inputsArr)
      earlyAutoThreadedReason =
        if opts.threadedFlag || opts.singleThreadedFlag then Nothing
        else if opts.libMode then Just "--lib"
        else (computeValueReachability opts.mainModule (map (\(Tuple _ s) -> s.reachability) sumsArr)).threadedReason
      earlyThreaded = opts.threadedFlag || (not opts.singleThreadedFlag && isJust earlyAutoThreadedReason)
      typedRecordLayouts = if opts.devMode then emptyTypedRecordLayouts else computeTypedRecordLayoutsWith earlyThreaded ffiByMod knownStructNames (recordStructName fieldRenameMap) (Set.union classStructs collidingStructs) allFfiContent finalArr
  liftEffect $ pure $ finalizePrepared opts usePurlog false (Just earlyAutoThreadedReason) freshModMap inputsMap sumsMap rawLoaded monoSigByMod effectiveMonoSigByMod recordTypesByMod monoResult.monoSpecIndex crossMonoTagByMod typedRecordLayouts orderedNames

finalizePrepared
  :: CliOptions
  -> Boolean
  -> Boolean
  -> Maybe (Maybe String)
  -> Map String (Module Ann)
  -> Map String ModuleInput
  -> Map String ModuleSummary
  -> Map String LoadedEntry
  -> Map String String
  -> Map String String
  -> Map String String
  -> Map String (Set String)
  -> Map String String
  -> TypedRecordLayouts
  -> Array String
  -> PreparedData
finalizePrepared opts usePurlog usedFastPath precomputedThreaded freshModules freshInputs freshSummaries rawLoaded monoSigByMod effectiveMonoSigByMod recordTypesByMod monoSpecIndex crossMonoTagByMod typedRecordLayouts orderedNames =
  let
    metaFor name = case Map.lookup name freshSummaries of
      Just s -> Just
        { imports: s.imports
        , ffiThreadingReason: s.ffiThreadingReason
        , reachability: s.reachability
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
        , reachability: e.meta.reachability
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
    allReachSummaries = map (\(Tuple _ m) -> m.reachability) allMetas
    autoThreadedReason = case precomputedThreaded of
      Just r -> r
      Nothing ->
        if opts.threadedFlag || opts.singleThreadedFlag then Nothing
        else if opts.libMode then Just "--lib"
        else (computeValueReachability opts.mainModule allReachSummaries).threadedReason
    purlogDemand =
      if not usePurlog then emptyPurlogDemand
      else computePurlogDemand opts.mainModule allReachSummaries
    effectiveMonoSigByMod' = tagMonoSigMap purlogDemand effectiveMonoSigByMod
    threaded = opts.threadedFlag || (not opts.singleThreadedFlag && isJust autoThreadedReason)
    singleThreadedKeepByMod = if opts.singleThreadedFlag then computeSingleThreadedKeepByMod opts.mainModule allReachSummaries else Map.empty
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
                    in { effs: map (\d -> { name: d.name, effName: d.effName, argTypes: d.argTypes, isST: d.noFastExn, borrowedRefParams: Set.empty }) r.directEffs, pborrows: r.pborrowFns }
            in Just (Tuple name info)
          Nothing -> map (\e -> Tuple name { effs: e.meta.ffiDirectEffs, pborrows: e.meta.ffiPborrowFns }) (Map.lookup name rawLoaded)
      ) orderedNames
    globalLayoutHash0 = hashGlobalLayout threaded fieldRenameMap activeKnownRecordShapes typedRecordLayouts
    globalLayoutHash = if Map.isEmpty singleThreadedKeepByMod then globalLayoutHash0 else Bin.sha256Utf8 (globalLayoutHash0 <> "\nkeep-st-ffi:" <> serializeSingleThreadedKeep singleThreadedKeepByMod)
  in
    { usedFastPath
    , freshModules
    , freshInputs
    , freshSummaries
    , monoSigByMod
    , effectiveMonoSigByMod: effectiveMonoSigByMod'
    , recordTypesByMod
    , monoSpecIndex
    , crossMonoTagByMod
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
    , singleThreadedKeepByMod
    , globalLayoutHash
    , purlogDemand
    }
