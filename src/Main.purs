-- | CLI entrypoint and end-to-end PureScript-to-Rust compilation pipeline.
module Main where

import Prelude

import Data.Array as Array
import Data.Either (Either(..))
import Data.Foldable (foldl)
import Data.Int as Int
import Data.List as List
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe, isJust)
import Data.Newtype (unwrap)
import Data.Set as Set
import Data.String as String
import Data.String.Pattern (Pattern(..), Replacement(..))
import Data.Traversable (for_)
import Data.Tuple (Tuple(..))
import Effect (Effect)
import Effect.Aff (Aff, runAff_, throwError)
import Effect.Class (liftEffect)
import Effect.Console (error)
import Effect.Exception as Exception
import Effect.Ref (Ref)
import Effect.Ref as Ref
import Main.Init (runInit)
import Main.Options (CliOptions, parseCliOptionsEffect)
import Node.FS.Sync as FS
import Node.Process as Process
import PureScript.Backend.Optimizer.App (coreFnModulesFromOutput)
import PureScript.Backend.Optimizer.Cache as PboCache
import PureScript.Backend.Optimizer.Convert (BackendModule)
import PureScript.Backend.Optimizer.CoreFn (Ann, Module(..))
import PureScript.Backend.Optimizer.Semantics (OptimizationProfile(..))
import PureScript.Backend.Optimizer.Semantics.Foreign (coreForeignSemantics)
import Purust.Analysis.ASTCollector as Purust.ASTCollector
import Purust.Analysis.ClassFields (superclassFields)
import Purust.Analysis.ModuleMetadata (buildGlobalArities, buildGlobalClassFields, buildGlobalUncurriedFns, chooseRecordShapes)
import Purust.Analysis.PurlogDemand (computePurlogDemand, emptyPurlogDemand, extractBackendDeclRefs, formatDemandSummary, formatPostPboDemandSummary, pruneBackendModuleWithDemand, pruneModuleWithDemand)
import Purust.Analysis.RecordLayouts (computeTypedRecordLayoutsWith, emptyTypedRecordLayouts)
import Purust.Build (buildModulesInScopeWithProfile)
import Purust.CLI (usageText)
import Purust.Cache.Driver (runCachedBuildWithWarm)
import Purust.Cache.Store (DaemonWarmState)
import Purust.Cargo.Deps (loadCargoCatalog)
import Purust.CodeGen (fieldRenames, recordStructName)
import Purust.Daemon as Daemon
import Purust.DataLayout (opaqueEmptyTypesForModules, opaqueForeignTypeKey, opaqueTypeSynonymsForSource, foreignHandleKey, valueEnumsForModules)
import Purust.Emission (withEffectEmitter)
import Purust.EmitModule (CrossModState, computeModuleCross, emptyCrossModState, generateModuleRust, loadStandardDirectives, mergeCrossModState, readModuleInput)
import Purust.ForeignTypes (foreignUnboundTypes)
import Purust.Frontend.Compile (runMuFrontend)
import Purust.Frontend.MuHost as MuHost
import Purust.Frontend.Watch as Watch
import Purust.Host.Cargo as Cargo
import Purust.IdiomaticFfi (collectFfiDirectInfo)
import Purust.Metrics as Metrics
import Purust.Opt.AdtMonomorph (monomorphizeAdts)
import Purust.Opt.Monomorphization (buildGlobalTypes, monomorphizeLocalConstrained, monomorphizeModules)
import Purust.Parallel as Parallel
import Purust.Threading.Reachability (computeSingleThreadedKeepByMod, computeValueReachability, extractModuleReachabilitySummary)
import Purust.Version (purustVersion)
import Purust.Workspace (GeneratedModule, emitWorkspace)

foreign import cliArgs :: Effect (Array String)
foreign import startCpuProfile :: Effect Unit
foreign import stopCpuProfile :: Effect Unit
foreign import exitFailure :: Effect Unit
foreign import exitSuccess :: Effect Unit

main :: Effect Unit
main = do
  args <- cliArgs
  case Array.uncons args of
    Just { head: "daemon", tail } ->
      Daemon.runDaemonCommand exitFailure runBuildForDaemon tail
    _ ->
      if Array.elem "--help" args || Array.elem "-h" args then
        MuHost.printLine (usageText purustVersion)
      else if Array.elem "--version" args || Array.elem "-V" args || Array.elem "-v" args then
        MuHost.printLine ("purust " <> purustVersion)
      else case Array.uncons args of
        Just { head: "init", tail } ->
          runInit exitFailure tail
        _ ->
          parseCliOptionsEffect args >>= case _ of
            Left err -> do
              error ("[purust] error: " <> err)
              exitFailure
            Right opts -> do
              envDaemon <- Daemon.daemonEnvEnabled
              noCacheEnv <- Process.lookupEnv "PURUST_NO_CACHE"
              let
                useDaemon =
                  not opts.watchMode
                    && not opts.noDaemon
                    && (opts.daemon || (envDaemon && not opts.fromCorefn && noCacheEnv /= Just "1"))
              if useDaemon then do
                dRes <- Daemon.runViaDaemonClient opts.daemonSocket args
                if not dRes.fallback then
                  Daemon.exitWithCode dRes.exitCode
                else
                  runLocal false opts
              else
                runLocal true opts
  where
  runLocal allowDaemonTip opts = do
    startCpuProfile
    runAff_ onComplete $ runCli allowDaemonTip opts

  runBuildForDaemon :: Maybe (Ref DaemonWarmState) -> CliOptions -> Effect Int
  runBuildForDaemon mbWarmRef opts = do
    Metrics.setVerbosity opts.quiet opts.verbose
    Daemon.runAffSync (Metrics.measure "backend total" \_ -> void (runMainWithWarm mbWarmRef opts)) >>= case _ of
      Right _ -> pure 0
      Left err -> do
        error ("[purust] error: " <> err)
        pure 1

  onComplete = case _ of
    Right _ -> do
      stopCpuProfile
      exitSuccess
    Left err -> do
      stopCpuProfile
      error ("[purust] error: " <> Exception.message err)
      exitFailure

runCli :: Boolean -> CliOptions -> Aff Unit
runCli allowDaemonTip opts = do
  liftEffect $ Metrics.setVerbosity opts.quiet opts.verbose

  if opts.watchMode then
    Watch.run
      { spagoMode: opts.explicitSpago || Array.null opts.sources
      , spagoTest: opts.spagoTest
      , spagoPackage: opts.spagoPackage
      , sources: opts.sources
      , ffiDirectory: opts.ffiDir
      , cargoToml: opts.cargoToml
      }
      (Metrics.measure "backend total" \_ -> void (runMainWithWarm Nothing opts))
  else do
    liftEffect MuHost.enableBatchMode
    psPhaseMs <- Metrics.measure "backend total" \_ -> runMainWithWarm Nothing opts
    when
      ( allowDaemonTip
          && Daemon.isDaemonSupported
          && not opts.quiet
          && not opts.jsonErrors
          && not opts.profileBuild
          && not opts.noDaemon
          && psPhaseMs >= 250.0
      )
      $ liftEffect do
          tty <- Daemon.isInteractiveStderr
          when tty $
            error "[purust] tip: pass --daemon (or set PURUST_DAEMON=1) for faster incremental rebuilds"

runMainWithWarm :: Maybe (Ref DaemonWarmState) -> CliOptions -> Aff Number
runMainWithWarm mbWarmRef opts = do
  tRunStart <- liftEffect Metrics.now
  let logProgress msg = unless (opts.quiet || opts.jsonErrors) $ Metrics.logSummary msg
  liftEffect $ logProgress ("[purust] compiling " <> opts.mainModule <> (if opts.devMode then " [dev]" else ""))
  noPruneEnv <- liftEffect $ Process.lookupEnv "PURUST_NO_PRUNE"
  noCacheEnv <- liftEffect $ Process.lookupEnv "PURUST_NO_CACHE"
  let pruneToMain = opts.explicitMain && noPruneEnv /= Just "1"

  useMu <- liftEffect $
    if opts.explicitSpago || not (Array.null opts.sources) then pure true
    else if opts.fromCorefn then pure false
    else do
      hasYaml <- MuHost.fileExists "spago.yaml"
      if not hasYaml then pure false
      else do
        hasCorefn <- MuHost.hasCorefnOutput opts.sourceDir
        pure (not hasCorefn)

  let useNativeCache =
        Parallel.isNative
          && useMu
          && not opts.emitTcorefn
          && not opts.forceBuild
          && not opts.monomorphize
          && not opts.explainRouting
          && noCacheEnv /= Just "1"

  if useNativeCache then
    runCachedBuildWithWarm mbWarmRef opts pruneToMain logProgress tRunStart
  else
    runUncachedBuild mbWarmRef opts useMu pruneToMain logProgress tRunStart

  tPsEnd <- liftEffect Metrics.now

  case opts.buildBinary of
    Just binPath -> do
      Metrics.measure "cargo build" \_ -> do
        errMsg <- liftEffect $ Cargo.buildCargoBinary opts.outDir "purust_output" (not opts.devMode) binPath (opts.quiet || opts.jsonErrors) opts.locked
        when (errMsg /= "") $
          throwError (Exception.error errMsg)
      liftEffect $ logProgress ("[purust] built executable: " <> binPath)
    Nothing ->
      liftEffect $ logProgress
        ((if opts.libMode then "[purust] generated Rust library crate: " else "[purust] generated Rust workspace: ") <> opts.outDir)
  pure (tPsEnd - tRunStart)

runUncachedBuild :: Maybe (Ref DaemonWarmState) -> CliOptions -> Boolean -> Boolean -> (String -> Effect Unit) -> Number -> Aff Unit
runUncachedBuild mbWarmRef opts useMu pruneToMain logProgress tRunStart = do
  let
    { devMode
    , threadedFlag
    , singleThreadedFlag
    , quiet
    , rewriteLimit
    , monomorphize
    , tracePhases
    , profileBuild
    , jsonSchemas
    , jsonLayouts
    , jsonArrays
    , autoPar
    , autoGpu
    , explainRouting
    , jsonErrors
    , ffiDir
    , cargoToml
    , explicitMain
    , mainModule
    , sourceDir
    , outDir
    , libMode
    , libName
    , sources
    , explicitSpago
    , spagoTest
    , spagoPackage
    , emitTcorefn
    , forceBuild
    , strictWarnings
    , censorCodes
    } = opts
  cargoCatalog <- liftEffect (loadCargoCatalog cargoToml) >>= case _ of
    Left err -> throwError (Exception.error err)
    Right c -> pure c
  modTimingsRef <- liftEffect $ Ref.new ([] :: Array { name :: String, ms :: Int })

  tFeStart <- liftEffect Metrics.now
  loadedModules <-
    if useMu then Metrics.measureVerbose "mu frontend" \_ -> do
      let spagoMode = explicitSpago || Array.null sources
      warm0 <- liftEffect case mbWarmRef of
        Nothing -> pure Nothing
        Just r -> Just <$> Ref.read r
      res <- runMuFrontend
        { workspaceDir: "."
        , spagoMode
        , spagoTest
        , spagoPackage
        , sources
        , outputDir: sourceDir
        , emitTcorefn
        , forceBuild
        , jsonErrors
        , censorCodes
        , strictWarnings
        , mainModule: if explicitMain then Just mainModule else Nothing
        , pruneToMain
        , quiet: quiet || jsonErrors
        , warmCache: warm0 >>= _.muCache
        , cachedProject: warm0 >>= _.project
        , cachedProjectPruned: fromMaybe false (map _.projectPruned warm0)
        }
      liftEffect case mbWarmRef of
        Nothing -> pure unit
        Just r ->
          Ref.modify_ (\st -> st { muCache = res.warmCache, project = Just res.spagoProject, projectPruned = res.usedFast, moduleNames = map _.name res.moduleEntries }) r
      pure res.modules
    else do
      dirExists <- liftEffect $ FS.exists sourceDir
      when (not dirExists) $
        throwError (Exception.error
          ("no spago.yaml, --sources, or prebuilt '" <> sourceDir <> "/' directory found. Run 'purust init' to create a starter project or 'purust --help' for usage."))
      Metrics.measureVerbose "load TAST + sort" \_ -> coreFnModulesFromOutput sourceDir
  tFeEnd <- liftEffect Metrics.now

  let monoModules = if monomorphize
        then monomorphizeModules (buildGlobalTypes (Array.fromFoldable loadedModules)) loadedModules
        else if not devMode
          then monomorphizeLocalConstrained (buildGlobalTypes (Array.fromFoldable loadedModules)) loadedModules
          else loadedModules
  let finalModules = if not devMode
        then monomorphizeAdts (buildGlobalTypes (Array.fromFoldable monoModules)) monoModules
        else monoModules

  let finalModulesArr = List.toUnfoldable finalModules :: Array (Module Ann)
  let shapeOccurrences = Array.concat (MuHost.parMap Purust.ASTCollector.collectRecordShapesModule finalModulesArr)
  let classShapeOccurrences = Array.concatMap (\(Module mod) -> Array.concatMap (\classDecl ->
        let labels = map (\(Tuple n _) -> n) (Array.concat [ superclassFields classDecl, classDecl.methods ])
        in if Array.null labels then [] else [ { literal: false, shape: String.joinWith "," labels } ])
        mod.classDecls) finalModulesArr
  let allShapes = chooseRecordShapes (shapeOccurrences <> classShapeOccurrences)
  let shapeLabels = Set.fromFoldable (Array.filter (not <<< String.null)
        (Array.concatMap (\shape -> String.split (Pattern ",") shape) allShapes))
  let classLabels = foldl (\acc (Module mod) -> foldl (\a classDecl ->
        Set.union a (Set.fromFoldable (map (\(Tuple n _) -> n)
          (Array.concat [ superclassFields classDecl, classDecl.methods ])))) acc mod.classDecls) Set.empty finalModules
  let fieldRenameMap = fieldRenames (Set.union shapeLabels classLabels)
  let knownRecordShapes = Set.fromFoldable $ map (\shape ->
        String.joinWith "," (Array.nub (Array.sortBy compare (Array.filter (not <<< String.null) (String.split (Pattern ",") shape))))
      ) allShapes

  prepared <- Metrics.measureVerbose "prepare" \_ -> do
    let globalArities = buildGlobalArities finalModules
    let globalClassFields = buildGlobalClassFields finalModules
    prepJobs <- liftEffect Parallel.defaultJobs
    inputs <- liftEffect $ Parallel.parMapEffect prepJobs (readModuleInput ffiDir) finalModulesArr
    let moduleInputs = Map.fromFoldable inputs
    let allFfiContent = String.joinWith "\n" (map (\(Tuple _ inp) -> inp.ffiContent) inputs)
    let activeKnownRecordShapes =
          if not devMode then knownRecordShapes
          else Set.filter (\shape ->
            let sn = recordStructName fieldRenameMap (String.split (Pattern ",") shape)
            in String.contains (Pattern sn) allFfiContent
          ) knownRecordShapes
    let classStructs = Set.fromFoldable (map (\occ -> recordStructName fieldRenameMap (String.split (Pattern ",") occ.shape)) classShapeOccurrences)
    let collidingStructs =
          (Array.foldl (\acc shape ->
            let sn = recordStructName fieldRenameMap (String.split (Pattern ",") shape)
            in if Set.member sn acc.seen
                 then acc { dup = Set.insert sn acc.dup }
                 else acc { seen = Set.insert sn acc.seen }
          ) { seen: Set.empty, dup: Set.empty } (Array.fromFoldable knownRecordShapes)).dup
    let knownStructNames = Set.fromFoldable (map (\shape -> recordStructName fieldRenameMap (String.split (Pattern ",") shape)) (Array.fromFoldable knownRecordShapes))
    let ffiByMod = Map.fromFoldable (map (\(Tuple k inp) -> Tuple k inp.ffiContent) inputs)
    let earlyAutoThreadedReason =
          if threadedFlag || singleThreadedFlag then Nothing
          else if libMode then Just "--lib"
          else (computeValueReachability mainModule $ map (\mod@(Module m) ->
            let dotted = unwrap m.name
                ffiContent = fromMaybe "" (map _.ffiContent (Map.lookup dotted moduleInputs))
            in extractModuleReachabilitySummary mod ffiContent
          ) finalModulesArr).threadedReason
    let earlyThreaded = threadedFlag || (not singleThreadedFlag && isJust earlyAutoThreadedReason)
    let typedRecordLayouts = if devMode then emptyTypedRecordLayouts else computeTypedRecordLayoutsWith earlyThreaded ffiByMod knownStructNames (recordStructName fieldRenameMap) (Set.union classStructs collidingStructs) allFfiContent finalModulesArr
    let opaqueForeignTypes = Set.fromFoldable $ Array.concat $ MuHost.parMap
          (\(Tuple dotted input) ->
            let modName = String.replaceAll (Pattern ".") (Replacement "_") dotted
            in map (opaqueForeignTypeKey modName) (foreignUnboundTypes input.source input.ffiContent))
          inputs
    let definedTypesByMod = Map.fromFoldable $ map (\(Module m) ->
          Tuple (unwrap m.name) (Set.fromFoldable (map _.name m.dataDecls <> map _.name m.classDecls))
        ) finalModulesArr
    let opaqueTypeSynonyms = Set.fromFoldable $ Array.concat $ MuHost.parMap
          (\(Tuple dotted input) ->
            let modName = String.replaceAll (Pattern ".") (Replacement "_") dotted
                defined = fromMaybe Set.empty (Map.lookup dotted definedTypesByMod)
            in Array.fromFoldable (opaqueTypeSynonymsForSource modName defined input.source))
          inputs
    let globalValueEnums = Set.unions
          [ valueEnumsForModules finalModules
          , opaqueForeignTypes
          , opaqueTypeSynonyms
          , Set.fromFoldable $ Array.concatMap
              (\(Tuple dotted input) -> map (foreignHandleKey dotted) (foreignUnboundTypes input.source ""))
              inputs
          , opaqueEmptyTypesForModules finalModules
          ]
    directives <- loadStandardDirectives jsonSchemas globalArities
    let globalUncurriedFns = buildGlobalUncurriedFns finalModules
    modulesRef <- liftEffect $ Ref.new (Map.empty :: Map.Map String GeneratedModule)
    extraShapesRef <- liftEffect $ Ref.new (Map.empty :: Map.Map String (Array Purust.ASTCollector.ShapeOccurrence))
    crossRef <- liftEffect $ Ref.new emptyCrossModState
    pure { globalArities, globalClassFields, globalValueEnums, globalUncurriedFns, directives, modulesRef, extraShapesRef, crossRef, moduleInputs, typedRecordLayouts, activeKnownRecordShapes }

  let { globalArities, globalClassFields, globalValueEnums, globalUncurriedFns, directives, modulesRef, extraShapesRef, crossRef, moduleInputs, typedRecordLayouts, activeKnownRecordShapes } = prepared
  noPurlogEnv <- liftEffect $ Process.lookupEnv "PURUST_NO_PURLOG"
  noPostPboEnv <- liftEffect $ Process.lookupEnv "PURUST_NO_POST_PBO_DEMAND"
  let
    reachSummaries = map (\mod@(Module m) ->
      let dotted = unwrap m.name
          ffiContent = fromMaybe "" (map _.ffiContent (Map.lookup dotted moduleInputs))
      in extractModuleReachabilitySummary mod ffiContent
    ) finalModulesArr
    autoThreadedReason =
      if threadedFlag || singleThreadedFlag then Nothing
      else if libMode then Just "--lib"
      else (computeValueReachability mainModule reachSummaries).threadedReason
    usePurlog = not devMode && not libMode && pruneToMain && noPurlogEnv /= Just "1"
    usePostPbo = usePurlog && noPostPboEnv /= Just "1"
    purlogDemand =
      if usePurlog then computePurlogDemand mainModule reachSummaries
      else emptyPurlogDemand
    prunedModules =
      if purlogDemand.enabled then map (pruneModuleWithDemand purlogDemand) finalModules
      else finalModules
    threaded = threadedFlag || (not singleThreadedFlag && isJust autoThreadedReason)
    keepSingleThreadedFfiByMod =
      if not singleThreadedFlag then Map.empty
      else computeSingleThreadedKeepByMod mainModule reachSummaries
    ffiDirectInfos = if devMode then [] else Array.catMaybes (MuHost.parMap (\(Module m) ->
      let dotted = unwrap m.name
          modName = String.replaceAll (Pattern ".") (Replacement "_") dotted
          ffiContent = fromMaybe "" (map _.ffiContent (Map.lookup dotted moduleInputs))
          source = fromMaybe "" (map _.source (Map.lookup dotted moduleInputs))
      in if ffiContent == "" || Map.isEmpty m.foreign then Nothing
         else Just $ collectFfiDirectInfo
           { modName, modPrefix: modName <> "_", threaded, valueEnums: globalValueEnums
           , fieldRenames: fieldRenameMap, knownRecordShapes, foreignDataNames: foreignUnboundTypes source ""
           }
           m.foreign ffiContent
    ) finalModulesArr)
    ffiDirectEffFns = Map.fromFoldable $ Array.concatMap (\info ->
      map (\d -> Tuple d.name
        { effName: d.effName, argTypes: d.argTypes, isST: d.noFastExn
        , inlineSpec: Nothing, tailRecSpec: Nothing, intRefParam: Nothing, borrowedRefParams: Set.empty
        }) info.directEffs
    ) ffiDirectInfos
    ffiPborrowFns = Array.foldl (\acc info -> Map.union info.pborrowFns acc) Map.empty ffiDirectInfos
  case autoThreadedReason of
    Just reason -> liftEffect $ logProgress ("[purust] auto-enabled --threaded (" <> reason <> " detected)")
    Nothing -> pure unit
  when (purlogDemand.enabled && opts.verbose) $ liftEffect $ logProgress (formatDemandSummary purlogDemand)
  tPrepEnd <- liftEffect Metrics.now

  let emitEnv =
        { devMode, threaded, tracePhases, profileBuild, jsonSchemas, jsonLayouts, jsonArrays, autoPar, autoGpu, explainRouting
        , fieldRenameMap, activeKnownRecordShapes, typedRecordLayouts
        , globalValueEnums, globalArities, globalClassFields, globalUncurriedFns, ffiDirectEffFns, ffiPborrowFns, keepSingleThreadedFfiByMod, logProgress
        }
  prunedFinalRef <- liftEffect $ Ref.new finalModules
  Metrics.measureVerbose "optimize + generate" \_ -> do
    let
      generate { coreFnMod: mod@(Module m), backendMod, externalCross } = do
        input <- case Map.lookup (unwrap m.name) moduleInputs of
          Just value -> pure value
          Nothing -> Exception.throw ("Missing prepared module inputs: " <> unwrap m.name)
        generateModuleRust emitEnv input mod backendMod externalCross
      publish res = do
        when profileBuild $
          Ref.modify_ (\xs -> Array.snoc xs { name: res.dotted, ms: res.elapsed }) modTimingsRef
        Ref.modify_ (Map.insert res.modKey res.generated) modulesRef
        when (not (Array.null res.shapes)) $
          Ref.modify_ (Map.insert res.modKey res.shapes) extraShapesRef
    emitJobs <- liftEffect Parallel.defaultJobs
    if not usePostPbo then
      withEffectEmitter emitJobs generate publish \enqueue ->
        buildModulesInScopeWithProfile (if devMode then Dev else Release)
          { directives
          , rewriteLimit
          , analyzeCustom: \_ _ -> Nothing
          , foreignSemantics: coreForeignSemantics
          , traceIdents: Set.empty
          , onPrepareModule: \_ mod@(Module m) -> do
              when tracePhases $ liftEffect $ logProgress ("[purust] optimize " <> unwrap m.name)
              pure mod
          , onSkipModule: \_ _ -> pure Nothing
          , onCodegenModule: \_ coreFnMod backendMod _ -> do
              curCross <- if devMode then pure emptyCrossModState else liftEffect $ Ref.read crossRef
              when (not devMode) do
                let modCross = computeModuleCross emitEnv curCross coreFnMod backendMod
                liftEffect $ Ref.modify_ (mergeCrossModState modCross) crossRef
              enqueue { coreFnMod, backendMod, externalCross: curCross }
          }
          prunedModules
    else do
      -- Stage 1: Optimize all modules with PBO and collect BackendModules.
      optListRef <- liftEffect $ Ref.new ([] :: Array { coreFnMod :: Module Ann, backendMod :: BackendModule, externalCross :: CrossModState })
      buildModulesInScopeWithProfile Release
        { directives
        , rewriteLimit
        , analyzeCustom: \_ _ -> Nothing
        , foreignSemantics: coreForeignSemantics
        , traceIdents: Set.empty
        , onPrepareModule: \_ mod@(Module m) -> do
            when tracePhases $ liftEffect $ logProgress ("[purust] optimize " <> unwrap m.name)
            pure mod
        , onSkipModule: \_ _ -> pure Nothing
        , onCodegenModule: \_ coreFnMod backendMod _ -> do
            curCross <- liftEffect $ Ref.read crossRef
            let modCross = computeModuleCross emitEnv curCross coreFnMod backendMod
            liftEffect do
              Ref.modify_ (mergeCrossModState modCross) crossRef
              Ref.modify_ (\xs -> Array.snoc xs { coreFnMod, backendMod, externalCross: curCross }) optListRef
        }
        prunedModules
      -- Stage 2: Solve whole-program Post-PBO Purlog.Demand over BackendModules.
      optList <- liftEffect $ Ref.read optListRef
      refsArr <- liftEffect $ Parallel.parMapEffect emitJobs (\item ->
        pure (Tuple (unwrap item.backendMod.name) (extractBackendDeclRefs item.backendMod))
      ) optList
      let refsMap = Map.fromFoldable refsArr
          postSummaries = map (\s ->
            case Map.lookup s.name refsMap of
              Just refs -> s { declRefs = refs }
              Nothing -> s
          ) reachSummaries
          postPboDemand = computePurlogDemand mainModule postSummaries
      when (postPboDemand.enabled && opts.verbose) $ liftEffect $ logProgress (formatPostPboDemandSummary postPboDemand)
      -- Stage 3: Prune BackendModules with post-PBO demand and emit Rust in parallel.
      let prunedItems = map (\item ->
            let p = pruneBackendModuleWithDemand postPboDemand item.coreFnMod item.backendMod
            in { coreFnMod: p.coreFnMod, backendMod: p.backendMod, externalCross: item.externalCross }
          ) optList
          prunedCoreMap = Map.fromFoldable (map (\it -> let Module m = it.coreFnMod in Tuple (unwrap m.name) it.coreFnMod) prunedItems)
      liftEffect $ Ref.write (map (\m@(Module r) -> fromMaybe m (Map.lookup (unwrap r.name) prunedCoreMap)) finalModules) prunedFinalRef
      emittedArr <- liftEffect $ Parallel.parMapEffect emitJobs generate prunedItems
      liftEffect $ for_ emittedArr publish

  tOptEnd <- liftEffect Metrics.now
  Metrics.measureVerbose "finalize + emit" \_ -> liftEffect do
    allModules <- Ref.read modulesRef
    prunedFinalModules <- Ref.read prunedFinalRef
    extraShapesMap <- Ref.read extraShapesRef
    let postPboShapes = Array.concat (Array.fromFoldable (Map.values extraShapesMap))
    let canonicalShapeKey s =
          String.joinWith "," (Array.sortBy compare (Array.nub (Array.filter (not <<< String.null) (String.split (Pattern ",") s))))
    let existingShapeKeys = Set.fromFoldable (map canonicalShapeKey allShapes)
    let missingPostPbo = Array.filter (\occ -> not (Set.member (canonicalShapeKey occ.shape) existingShapeKeys)) postPboShapes
    let finalShapes =
          if Array.null missingPostPbo then allShapes
          else allShapes <> chooseRecordShapes missingPostPbo
    let ffiPaths = Map.fromFoldable $ Array.mapMaybe (\(Tuple dotted inp) ->
          map (\p -> Tuple (String.replaceAll (Pattern ".") (Replacement "_") dotted) p) inp.ffiPath
        ) (Map.toUnfoldable moduleInputs :: Array _)
    case mbWarmRef of
      Nothing -> pure unit
      Just r -> Ref.modify_ (\st -> st { resolvedFfiPaths = Array.fromFoldable (Map.values ffiPaths) }) r
    emitWorkspace
      { outDir, devMode, threaded, libMode, libName, mainModule, pruneUnreachable: useMu, cargoCatalog, ffiPaths, fieldRenameMap, typedRecordLayouts
      , allShapes: finalShapes, globalArities, finalModules: prunedFinalModules, allModules
      }
    PboCache.beginPurmetaBuild
  tWsEnd <- liftEffect Metrics.now

  when profileBuild $ liftEffect do
    modCount <- map Map.size (Ref.read modulesRef)
    timings <- Ref.read modTimingsRef
    let
      topSlow = Array.take 10 (Array.sortBy (\a b -> compare b.ms a.ms) timings)
      slowJson = "[" <> String.joinWith "," (map (\r -> "{\"name\":" <> show r.name <> ",\"ms\":" <> show r.ms <> "}") topSlow) <> "]"
      modeStr = if devMode then "dev" else "release"
      profJson =
        "{\"status\":\"completed\""
          <> ",\"mode\":" <> show modeStr
          <> ",\"threaded\":" <> (if threaded then "true" else "false")
          <> ",\"modules\":" <> show modCount
          <> ",\"frontend_ms\":" <> show (Int.round (tFeEnd - tFeStart))
          <> ",\"prepare_ms\":" <> show (Int.round (tPrepEnd - tFeEnd))
          <> ",\"optimize_emit_ms\":" <> show (Int.round (tOptEnd - tPrepEnd))
          <> ",\"workspace_ms\":" <> show (Int.round (tWsEnd - tOptEnd))
          <> ",\"total_ms\":" <> show (Int.round (tWsEnd - tRunStart))
          <> ",\"slowest_modules\":" <> slowJson
          <> "}"
    error ("[purust] build-profile: " <> profJson)
