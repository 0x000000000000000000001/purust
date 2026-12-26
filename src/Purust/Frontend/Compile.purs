-- | Runs the embedded `mu` PureScript frontend and manages `.mu-cache`.
module Purust.Frontend.Compile
  ( FrontendConfig
  , FrontendResult
  , LazyFrontendResult
  , defaultFrontendConfig
  , runMuFrontend
  , runMuFrontendLazy
  ) where

import Prelude

import Data.Array as Array
import Data.Either (Either(..))
import Data.Foldable (foldl, for_)
import Data.List (List(..))
import Data.List as List
import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe, isJust)
import Data.Set (Set)
import Data.Set as Set
import Data.String as String
import Data.String.Pattern (Pattern(..))
import Data.Tuple (Tuple(..))
import Effect (Effect)
import Effect.Aff (Aff, throwError)
import Effect.Class (liftEffect)
import Effect.Exception (error)
import Effect.Ref as Ref
import Mu.Api as Mu
import PureScript.Backend.Optimizer.CoreFn (Ann, Module)
import PureScript.Backend.Optimizer.CoreFn.Sort (sortModules)
import Purust.Frontend.MuBridge (muModuleToCoreFn)
import Purust.Frontend.MuHost as Host
import Purust.Frontend.SpagoSources (SpagoProject, discoverSpagoProject)
import Purust.Metrics as Metrics

type FrontendConfig =
  { workspaceDir :: String
  , spagoMode :: Boolean
  , spagoTest :: Boolean
  , spagoPackage :: Maybe String
  , sources :: Array String
  , outputDir :: String
  , emitTcorefn :: Boolean
  , forceBuild :: Boolean
  , jsonErrors :: Boolean
  , censorCodes :: Array String
  , strictWarnings :: Boolean
  , mainModule :: Maybe String
  , pruneToMain :: Boolean
  , quiet :: Boolean
  , warmCache :: Maybe Mu.WarmMuCache
  , cachedProject :: Maybe SpagoProject
  , cachedProjectPruned :: Boolean
  }

type FrontendResult =
  { modules :: List (Module Ann)
  , packageDirs :: Array String
  , moduleEntries :: Array Mu.ModuleManifestEntry
  , warmCache :: Maybe Mu.WarmMuCache
  , spagoProject :: SpagoProject
  , usedFast :: Boolean
  }

type LazyFrontendResult =
  { orderedKeys :: Array String
  , moduleEntries :: Array Mu.ModuleManifestEntry
  , packageDirs :: Array String
  , compiledMap :: Map String (Module Ann)
  , materializeKeys :: Array String -> Aff (Map String (Module Ann))
  , materializeOne :: String -> Effect (Either String (Module Ann))
  , warmCache :: Maybe Mu.WarmMuCache
  , spagoProject :: SpagoProject
  , usedFast :: Boolean
  }

type ScopePaths =
  { scopeKey :: String
  , scopePath :: String
  , fastScopePath :: String
  , pkgNameStr :: String
  }

defaultFrontendConfig :: FrontendConfig
defaultFrontendConfig =
  { workspaceDir: "."
  , spagoMode: true
  , spagoTest: false
  , spagoPackage: Nothing
  , sources: []
  , outputDir: "output"
  , emitTcorefn: false
  , forceBuild: false
  , jsonErrors: false
  , censorCodes: []
  , strictWarnings: false
  , mainModule: Nothing
  , pruneToMain: false
  , quiet: false
  , warmCache: Nothing
  , cachedProject: Nothing
  , cachedProjectPruned: false
  }

-- | Run the embedded `mu` typed frontend directly in memory and return topologically
-- | sorted PBO `Module Ann` values with zero `corefn.json` I/O on the hot path.
runMuFrontend :: FrontendConfig -> Aff FrontendResult
runMuFrontend config = do
  lazy <- runMuFrontendLazy config
  let missingKeys = Array.filter (\k -> not (Map.member k lazy.compiledMap)) lazy.orderedKeys
  matMap <- lazy.materializeKeys missingKeys
  let
    fullMap = Map.union lazy.compiledMap matMap
    orderedMods = Array.mapMaybe (\k -> Map.lookup k fullMap) lazy.orderedKeys
  pure
    { modules: sortModules (List.fromFoldable orderedMods)
    , packageDirs: lazy.packageDirs
    , moduleEntries: lazy.moduleEntries
    , warmCache: lazy.warmCache
    , spagoProject: lazy.spagoProject
    , usedFast: lazy.usedFast
    }

-- | Run `mu` with fast-scope discovery and return freshly compiled modules plus
-- | lazy on-demand materializers for cached modules (zero eager decoding on hits).
runMuFrontendLazy :: FrontendConfig -> Aff LazyFrontendResult
runMuFrontendLazy config = do
  let
    paths = buildScopePaths config
    muOpts = compileOptions config paths
  runCtx <- compileWithFastScope config paths muOpts
  res <- requireCompileResult config runCtx.proj runCtx.muRes
  let
    targetEntries = selectModuleEntries config res.moduleEntries
    targetSet = Set.fromFoldable (map _.name targetEntries)
    targetOrderedKeys = Array.filter (\k -> Set.member k targetSet) res.orderedKeys
    targetCompiled = Array.filter (\m -> Set.member m.modKey targetSet) res.compiled
    compiledMap = mergeConvertedModules Map.empty targetCompiled
    reachablePaths = map _.path targetEntries
  when
    ( config.spagoMode && Array.null config.sources && paths.scopeKey /= ""
        && (not runCtx.usedFast || Array.length reachablePaths /= Array.length runCtx.proj.files)
    )
    ( liftEffect $ void $
        Host.saveFastSpagoScope paths.fastScopePath paths.scopeKey "spago.yaml" "spago.lock"
          config.spagoTest
          paths.pkgNameStr
          runCtx.proj.packageDirs
          runCtx.proj.censorWarnings
          reachablePaths
    )
  when (not config.quiet) do
    let
      compiledCount = Map.size compiledMap
      totalCount = Array.length targetOrderedKeys
      cachedCount = totalCount - compiledCount
      allTotalCount = Array.length res.moduleEntries
      prunedNote =
        if totalCount < allTotalCount then
          " [pruned " <> show totalCount <> "/" <> show allTotalCount <> "]"
        else ""
    liftEffect $ Metrics.logSummary
      ( "[purust] mu: " <> show compiledCount <> " compiled, " <> show cachedCount <> " cached ("
          <> show totalCount
          <> " total)"
          <> prunedNote
          <> (if config.emitTcorefn then " [+tcorefn]" else " [in-memory]")
      )
  mat <- liftEffect $ makeMaterializer muOpts compiledMap
  pure
    { orderedKeys: targetOrderedKeys
    , moduleEntries: targetEntries
    , packageDirs: runCtx.proj.packageDirs
    , compiledMap
    , materializeKeys: mat.materializeKeys
    , materializeOne: mat.materializeOne
    , warmCache: res.warmCache
    , spagoProject: runCtx.proj
    , usedFast: runCtx.usedFast
    }

buildScopePaths :: FrontendConfig -> ScopePaths
buildScopePaths config =
  let
    cacheDir = config.outputDir <> "/.mu-cache"
    scopeKey = case config.mainModule of
      Just mainMod | config.pruneToMain && mainMod /= "" -> mainMod
      _ -> ""
  in
    { scopeKey
    , scopePath: cacheDir <> "/prune-scope.txt"
    , fastScopePath: cacheDir <> "/spago-fast-v1.json"
    , pkgNameStr: fromMaybe "" config.spagoPackage
    }

compileOptions :: FrontendConfig -> ScopePaths -> Mu.CompileOptions
compileOptions config paths =
  let
    prePruneFilter =
      if paths.scopeKey == "" then Nothing
      else Just
        { scopeKey: paths.scopeKey
        , select: \nodes -> pure (reachableNames paths.scopeKey nodes)
        }
  in
    (Mu.defaultCompileOptions config.outputDir)
      { cacheDir = Just (config.outputDir <> "/.mu-cache")
      , emitCoreFnJson = config.emitTcorefn
      , skipSourceUsage = not config.emitTcorefn
      , quiet = true
      , expandGlobs = false
      , forceAll = config.forceBuild
      , pruneFilter = prePruneFilter
      , warmCache = config.warmCache
      }

compileWithFastScope
  :: FrontendConfig
  -> ScopePaths
  -> Mu.CompileOptions
  -> Aff
       { proj :: SpagoProject
       , muRes :: Either (Array Mu.Diagnostic) Mu.CompileResult
       , usedFast :: Boolean
       }
compileWithFastScope config paths muOpts =
  case config.cachedProject of
    Just proj | not config.forceBuild && not (Array.null proj.files) -> do
      resCached <- liftEffect (Mu.compileFilesWithHost Host.muHost muOpts proj.files)
      case resCached of
        Right res -> pure { proj, muRes: Right res, usedFast: config.cachedProjectPruned }
        Left _ | config.cachedProjectPruned -> compileFull
        Left errs -> pure { proj, muRes: Left errs, usedFast: false }
    _ -> do
      fastHit <-
        if config.spagoMode && Array.null config.sources && not config.forceBuild && paths.scopeKey /= "" then
          liftEffect $ Host.tryFastSpagoScope paths.fastScopePath paths.scopePath paths.scopeKey
            "spago.yaml"
            "spago.lock"
            config.spagoTest
            paths.pkgNameStr
        else pure { ok: false, files: [], packageDirs: [], censorWarnings: [] }
      if fastHit.ok then do
        resFast <- liftEffect (Mu.compileFilesWithHost Host.muHost muOpts fastHit.files)
        case resFast of
          Right res -> pure
            { proj:
                { files: fastHit.files
                , packageDirs: fastHit.packageDirs
                , censorWarnings: fastHit.censorWarnings
                }
            , muRes: Right res
            , usedFast: true
            }
          Left _ -> compileFull
      else compileFull
  where
  compileFull = do
    proj <- discoverSources config
    muRes <- liftEffect (Mu.compileFilesWithHost Host.muHost muOpts proj.files)
    pure { proj, muRes, usedFast: false }

discoverSources :: FrontendConfig -> Aff SpagoProject
discoverSources config = do
  project <-
    if config.spagoMode then do
      res <- liftEffect
        ( discoverSpagoProject
            { includeTests: config.spagoTest
            , packageName: config.spagoPackage
            , workspaceDir: config.workspaceDir
            }
        )
      case res of
        Left err -> throwError (error err)
        Right proj -> pure proj
    else pure { files: [], packageDirs: [], censorWarnings: [] }
  explicitFiles <-
    if Array.null config.sources then pure []
    else liftEffect (Host.expandGlobs config.sources)
  let allFiles = dedupPreserve (project.files <> explicitFiles)
  when (Array.null allFiles) $
    throwError (error "purust: no PureScript source files found for --spago/--sources")
  pure (project { files = allFiles })

requireCompileResult
  :: FrontendConfig
  -> SpagoProject
  -> Either (Array Mu.Diagnostic) Mu.CompileResult
  -> Aff Mu.CompileResult
requireCompileResult config project = case _ of
  Left diags -> do
    liftEffect do
      if config.jsonErrors then
        Host.printLine (Mu.diagnosticsToPursJson [] diags)
      else
        for_ diags \d -> Host.printErrLine (Mu.formatDiagnosticText d)
    throwError (error ("mu frontend failed with " <> show (Array.length diags) <> " error(s)"))
  Right res -> do
    let
      censorSet = Set.fromFoldable (config.censorCodes <> project.censorWarnings)
      isSpagoLibraryWarning = case _ of
        Just fp ->
          String.indexOf (Pattern ".spago/p/") fp == Just 0
            || isJust (String.indexOf (Pattern "/.spago/p/") fp)
        Nothing -> false
      filteredWarnings =
        Array.filter (\w -> not (Set.member w.code censorSet) && not (isSpagoLibraryWarning w.filename)) res.warnings
    liftEffect do
      if config.jsonErrors then
        Host.printLine (Mu.diagnosticsToPursJson filteredWarnings [])
      else
        for_ filteredWarnings \w -> Host.printErrLine (Mu.formatDiagnosticText w)
    when (config.strictWarnings && not (Array.null filteredWarnings)) $
      throwError (error ("mu frontend failed under --strict with " <> show (Array.length filteredWarnings) <> " warning(s)"))
    pure res

makeMaterializer
  :: Mu.CompileOptions
  -> Map String (Module Ann)
  -> Effect
       { materializeKeys :: Array String -> Aff (Map String (Module Ann))
       , materializeOne :: String -> Effect (Either String (Module Ann))
       }
makeMaterializer muOpts initialCompiled = do
  lock <- Host.newMuLock
  sessionRef <- Ref.new (Nothing :: Maybe Mu.CacheSession)
  loadedRef <- Ref.new initialCompiled
  let
    ensureSession = Ref.read sessionRef >>= case _ of
      Just s -> pure (Right s)
      Nothing -> Mu.openCacheSessionWithHost Host.muHost muOpts >>= case _ of
        Left err -> pure (Left err)
        Right s -> Ref.write (Just s) sessionRef *> pure (Right s)

    materializeBatchSync keys = Host.withMuLock lock \_ -> do
      cur <- Ref.read loadedRef
      let missing = Array.filter (\k -> not (Map.member k cur)) keys
      if Array.null missing then pure (Right cur)
      else ensureSession >>= case _ of
        Left err -> pure (Left err)
        Right sess -> Mu.materializeFromSessionWithHost Host.muHost sess missing Map.empty >>=
          case _ of
            Left errs ->
              pure (Left ("mu cache materialization failed: " <> show (Array.length errs) <> " error(s)"))
            Right res -> do
              Ref.write (Just res.session) sessionRef
              let updated = mergeConvertedModules cur res.modules
              Ref.write updated loadedRef
              pure (Right updated)

    materializeKeys keys =
      if Array.null keys then pure Map.empty
      else liftEffect (materializeBatchSync keys) >>= case _ of
        Left err -> throwError (error err)
        Right m -> pure m

    materializeOne name = materializeBatchSync [ name ] >>= case _ of
      Left err -> pure (Left err)
      Right m -> pure case Map.lookup name m of
        Just mod -> Right mod
        Nothing -> Left ("mu cache did not materialize module: " <> name)
  pure { materializeKeys, materializeOne }

selectModuleEntries :: FrontendConfig -> Array Mu.ModuleManifestEntry -> Array Mu.ModuleManifestEntry
selectModuleEntries config entries = case config.mainModule of
  Just mainMod | config.pruneToMain && mainMod /= "" ->
    let keep = reachableFromEntries mainMod entries
    in Array.filter (\e -> Set.member e.name keep) entries
  _ -> entries

mergeConvertedModules :: Map String (Module Ann) -> Array Mu.CompiledModuleMem -> Map String (Module Ann)
mergeConvertedModules initial modules =
  let pairs = Host.parMap (\m -> Tuple m.modKey (muModuleToCoreFn m.coreModule)) modules
  in foldl (\acc (Tuple key value) -> Map.insert key value acc) initial pairs

reachableNames :: String -> Array { name :: String, path :: String, depsCsv :: String } -> Set String
reachableNames root nodes =
  let
    allSet = Set.fromFoldable (map _.name nodes)
    depMap = foldl
      (\acc n ->
        let ds = Array.filter (_ /= "") (String.split (Pattern ",") n.depsCsv)
        in Map.insert n.name ds acc)
      Map.empty
      nodes
  in
    if not (Map.member root depMap) then allSet
    else
      let reached = collectReachable depMap Set.empty (List.singleton root)
      in if Set.member "Test.Spec.Discovery" reached then allSet else reached

reachableFromEntries :: String -> Array Mu.ModuleManifestEntry -> Set String
reachableFromEntries root entries =
  let
    allSet = Set.fromFoldable (map _.name entries)
    depMap = foldl (\acc e -> Map.insert e.name e.deps acc) Map.empty entries
  in
    if not (Map.member root depMap) then allSet
    else
      let reached = collectReachable depMap Set.empty (List.singleton root)
      in if Set.member "Test.Spec.Discovery" reached then allSet else reached

collectReachable :: Map String (Array String) -> Set String -> List String -> Set String
collectReachable depMap = go
  where
  go visited = case _ of
    Nil -> visited
    Cons cur rest ->
      if Set.member cur visited then go visited rest
      else
        let
          visited' = Set.insert cur visited
          next = case Map.lookup cur depMap of
            Nothing -> rest
            Just ds -> foldl (\q d -> if Set.member d visited' then q else Cons d q) rest ds
        in
          go visited' next

dedupPreserve :: Array String -> Array String
dedupPreserve xs =
  (foldl
    (\acc x ->
      if Set.member x acc.seen then acc
      else { seen: Set.insert x acc.seen, out: Array.snoc acc.out x }
    )
    { seen: Set.empty, out: [] }
    xs).out
