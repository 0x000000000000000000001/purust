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
import Data.Tuple (Tuple(..))
import Effect (Effect)
import Effect.Aff (Aff, runAff_, throwError)
import Effect.Class (liftEffect)
import Effect.Console (error)
import Effect.Exception as Exception
import Effect.Ref as Ref
import Main.Init (runInit)
import Main.Options (CliOptions, parseCliOptions)
import Node.FS.Sync as FS
import Node.Process as Process
import PureScript.Backend.Optimizer.App (coreFnModulesFromOutput)
import PureScript.Backend.Optimizer.CoreFn (Ann, Module(..), importName)
import PureScript.Backend.Optimizer.Semantics (OptimizationProfile(..))
import PureScript.Backend.Optimizer.Semantics.Foreign (coreForeignSemantics)
import Purust.Analysis.ASTCollector as Purust.ASTCollector
import Purust.Analysis.ClassFields (superclassFields)
import Purust.Analysis.ModuleMetadata (buildGlobalArities, buildGlobalClassFields, buildGlobalUncurriedFns, chooseRecordShapes)
import Purust.Analysis.RecordLayouts (computeTypedRecordLayouts)
import Purust.Build (buildModulesInScopeWithProfile)
import Purust.CLI (usageText)
import Purust.Cache.Driver (runCachedBuild)
import Purust.Cache.RoutingWire (insertMaybeGpuExport)
import Purust.Cargo.Deps (loadCargoCatalog)
import Purust.CodeGen (computeModuleRcPborrowFns, computeModuleStrBorrowFns, fieldRenames, recordStructName)
import Purust.CodeGen.Array.AutoPar (computeModuleRoutingExports)
import Purust.CodeGen.Array.EmitConstTraverse (computeModulePhantomFunctors)
import Purust.CodeGen.Array.RoutingTypes (GpuExportMod, PureFnInfo)
import Purust.DataLayout (opaqueEmptyTypesForModules, opaqueForeignTypeKey, opaqueTypeSynonymsForSource, foreignHandleKey, valueEnumsForModules)
import Purust.Emission (withEffectEmitter)
import Purust.EmitModule (generateModuleRust, loadStandardDirectives, readModuleInput)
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
import Purust.Threading (detectThreadedReason)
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
  if Array.elem "--help" args || Array.elem "-h" args then
    MuHost.printLine (usageText purustVersion)
  else if Array.elem "--version" args || Array.elem "-V" args || Array.elem "-v" args then
    MuHost.printLine ("purust " <> purustVersion)
  else case Array.uncons args of
    Just { head: "init", tail } ->
      runInit exitFailure tail
    _ -> do
      startCpuProfile
      runAff_ onComplete $ runCli args
  where
  onComplete = case _ of
    Right _ -> do
      stopCpuProfile
      exitSuccess
    Left err -> do
      stopCpuProfile
      error ("[purust] error: " <> Exception.message err)
      exitFailure

runCli :: Array String -> Aff Unit
runCli args = do
  opts <- parseCliOptions args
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
      (Metrics.measure "backend total" \_ -> runMain opts)
  else do
    liftEffect MuHost.enableBatchMode
    Metrics.measure "backend total" \_ -> runMain opts

runMain :: CliOptions -> Aff Unit
runMain opts = do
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
    runCachedBuild opts pruneToMain logProgress tRunStart
  else
    runUncachedBuild opts useMu pruneToMain logProgress tRunStart

  case opts.buildBinary of
    Just binPath -> do
      Metrics.measure "cargo build" \_ -> do
        errMsg <- liftEffect $ Cargo.buildCargoBinary opts.outDir "purust_output" (not opts.devMode) binPath (opts.quiet || opts.jsonErrors)
        when (errMsg /= "") $
          throwError (Exception.error errMsg)
      liftEffect $ logProgress ("[purust] built executable: " <> binPath)
    Nothing ->
      liftEffect $ logProgress ("[purust] generated Rust workspace: " <> opts.outDir)

runUncachedBuild :: CliOptions -> Boolean -> Boolean -> (String -> Effect Unit) -> Number -> Aff Unit
runUncachedBuild opts useMu pruneToMain logProgress tRunStart = do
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
        }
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
    let renamedStructs = Set.fromFoldable $ Array.mapMaybe (\shape ->
          let labels = String.split (Pattern ",") shape
          in if Array.any (\l -> fromMaybe l (Map.lookup l fieldRenameMap) /= l) labels
             then Just (recordStructName fieldRenameMap labels)
             else Nothing
        ) (Array.fromFoldable knownRecordShapes)
    let typedRecordLayouts = if devMode then Map.empty else computeTypedRecordLayouts (recordStructName fieldRenameMap) (Set.union classStructs renamedStructs) allFfiContent finalModulesArr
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
    strBorrowFnsRef <- liftEffect $ Ref.new (Map.empty :: Map.Map String (Set.Set Int))
    rcPborrowFnsRef <- liftEffect $ Ref.new (Map.empty :: Map.Map String (Set.Set Int))
    phantomFunctorsRef <- liftEffect $ Ref.new (Set.empty :: Set.Set String)
    pureFnsRef <- liftEffect $ Ref.new (Map.empty :: Map.Map String PureFnInfo)
    gpuModsRef <- liftEffect $ Ref.new (Map.empty :: Map.Map String GpuExportMod)
    pure { globalArities, globalClassFields, globalValueEnums, globalUncurriedFns, directives, modulesRef, extraShapesRef, strBorrowFnsRef, rcPborrowFnsRef, phantomFunctorsRef, pureFnsRef, gpuModsRef, moduleInputs, typedRecordLayouts, activeKnownRecordShapes }

  let { globalArities, globalClassFields, globalValueEnums, globalUncurriedFns, directives, modulesRef, extraShapesRef, strBorrowFnsRef, rcPborrowFnsRef, phantomFunctorsRef, pureFnsRef, gpuModsRef, moduleInputs, typedRecordLayouts, activeKnownRecordShapes } = prepared
  let
    autoThreadedReason =
      if threadedFlag || singleThreadedFlag then Nothing
      else detectThreadedReason mainModule $ map (\(Module m) ->
        let dotted = unwrap m.name
            ffiContent = fromMaybe "" (map _.ffiContent (Map.lookup dotted moduleInputs))
        in { name: dotted, imports: map (unwrap <<< importName) m.imports, ffiContent }
      ) finalModulesArr
    threaded = threadedFlag || (not singleThreadedFlag && isJust autoThreadedReason)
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
        , inlineSpec: Nothing, tailRecSpec: Nothing, intRefParam: Nothing
        }) info.directEffs
    ) ffiDirectInfos
    ffiPborrowFns = Array.foldl (\acc info -> Map.union info.pborrowFns acc) Map.empty ffiDirectInfos
  case autoThreadedReason of
    Just reason -> liftEffect $ logProgress ("[purust] auto-enabled --threaded (" <> reason <> " detected)")
    Nothing -> pure unit
  tPrepEnd <- liftEffect Metrics.now

  let emitEnv =
        { devMode, threaded, tracePhases, profileBuild, jsonSchemas, jsonLayouts, jsonArrays, autoPar, autoGpu, explainRouting
        , fieldRenameMap, activeKnownRecordShapes, typedRecordLayouts
        , globalValueEnums, globalArities, globalClassFields, globalUncurriedFns, ffiDirectEffFns, ffiPborrowFns, logProgress
        }
  Metrics.measureVerbose "optimize + generate" \_ -> do
    let
      generate { coreFnMod: mod@(Module m), backendMod, externalStrBorrowFns, externalRcPborrowFns, externalPhantomFunctors, crossRouting } = do
        input <- case Map.lookup (unwrap m.name) moduleInputs of
          Just value -> pure value
          Nothing -> Exception.throw ("Missing prepared module inputs: " <> unwrap m.name)
        generateModuleRust emitEnv input mod backendMod externalStrBorrowFns externalRcPborrowFns externalPhantomFunctors crossRouting
      publish res = do
        when profileBuild $
          Ref.modify_ (\xs -> Array.snoc xs { name: res.dotted, ms: res.elapsed }) modTimingsRef
        Ref.modify_ (Map.insert res.modKey res.generated) modulesRef
        when (not (Array.null res.shapes)) $
          Ref.modify_ (Map.insert res.modKey res.shapes) extraShapesRef
    emitJobs <- liftEffect Parallel.defaultJobs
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
            curBorrowFns <- if devMode then pure Map.empty else liftEffect $ Ref.read strBorrowFnsRef
            curRcPborrowFns <- if devMode then pure Map.empty else liftEffect $ Ref.read rcPborrowFnsRef
            curPhantomFunctors <- if devMode then pure Set.empty else liftEffect $ Ref.read phantomFunctorsRef
            curPureFns <- if devMode then pure Map.empty else liftEffect $ Ref.read pureFnsRef
            curGpuMods <- if devMode then pure Map.empty else liftEffect $ Ref.read gpuModsRef
            when (not devMode) do
              let modBorrowFns = computeModuleStrBorrowFns globalArities globalClassFields curBorrowFns coreFnMod backendMod
              when (not (Map.isEmpty modBorrowFns)) $
                liftEffect $ Ref.modify_ (Map.union modBorrowFns) strBorrowFnsRef
              let modRcPborrowFns = computeModuleRcPborrowFns globalValueEnums globalArities (Map.union ffiPborrowFns curRcPborrowFns) modBorrowFns coreFnMod backendMod
              when (not (Map.isEmpty modRcPborrowFns)) $
                liftEffect $ Ref.modify_ (Map.union modRcPborrowFns) rcPborrowFnsRef
              let modPhantomFunctors = computeModulePhantomFunctors backendMod
              when (not (Set.isEmpty modPhantomFunctors)) $
                liftEffect $ Ref.modify_ (Set.union modPhantomFunctors) phantomFunctorsRef
              let modRout = computeModuleRoutingExports globalValueEnums globalArities curPureFns coreFnMod backendMod
              when (not (Map.isEmpty modRout.pureFns)) $
                liftEffect $ Ref.modify_ (Map.union modRout.pureFns) pureFnsRef
              liftEffect $ Ref.modify_ (insertMaybeGpuExport modRout.gpuExport) gpuModsRef
            enqueue { coreFnMod, backendMod, externalStrBorrowFns: curBorrowFns, externalRcPborrowFns: curRcPborrowFns, externalPhantomFunctors: curPhantomFunctors, crossRouting: { externalPureFns: curPureFns, externalGpuMods: curGpuMods, explainRouting } }
        }
        finalModules

  tOptEnd <- liftEffect Metrics.now
  Metrics.measureVerbose "finalize + emit" \_ -> liftEffect do
    allModules <- Ref.read modulesRef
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
    emitWorkspace
      { outDir, devMode, threaded, mainModule, cargoCatalog, ffiPaths, fieldRenameMap, typedRecordLayouts
      , allShapes: finalShapes, globalArities, finalModules, allModules
      }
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
