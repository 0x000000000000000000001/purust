-- | Runs the embedded `mu` PureScript frontend and manages `.mu-cache`.
module Purust.Frontend.Compile
  ( FrontendConfig
  , FrontendResult
  , defaultFrontendConfig
  , runMuFrontend
  ) where

import Prelude

import Data.Array as Array
import Data.Either (Either(..))
import Data.Foldable (foldl, for_)
import Data.List (List)
import Data.List as List
import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (Maybe(..), isJust)
import Data.Set (Set)
import Data.Set as Set
import Data.String as String
import Data.String.Pattern (Pattern(..))
import Data.Tuple (Tuple(..))
import Effect.Aff (Aff, throwError)
import Effect.Class (liftEffect)
import Effect.Exception (error)
import Mu.Api as Mu
import PureScript.Backend.Optimizer.CoreFn (Ann, Module)
import PureScript.Backend.Optimizer.CoreFn.Sort (sortModules)
import Purust.Frontend.MuBridge (muModuleToCoreFn)
import Purust.Frontend.MuHost as Host
import Purust.Frontend.SpagoSources (discoverSpagoProject)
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
  }

type FrontendResult =
  { modules :: List (Module Ann)
  , packageDirs :: Array String
  , moduleEntries :: Array Mu.ModuleManifestEntry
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
  }

-- | Run the embedded `mu` typed frontend directly in memory and return topologically
-- | sorted PBO `Module Ann` values with zero `corefn.json` I/O on the hot path.
runMuFrontend :: FrontendConfig -> Aff FrontendResult
runMuFrontend config = do
  spagoProj <-
    if config.spagoMode then do
      res <- liftEffect (discoverSpagoProject { includeTests: config.spagoTest, packageName: config.spagoPackage, workspaceDir: config.workspaceDir })
      case res of
        Left err -> throwError (error err)
        Right proj -> pure proj
    else pure { files: [], packageDirs: [], censorWarnings: [] }
  explicitFiles <-
    if Array.null config.sources then pure []
    else liftEffect (Host.expandGlobs config.sources)
  let
    allFiles = dedupPreserve (spagoProj.files <> explicitFiles)
  when (Array.null allFiles) $
    throwError (error "purust: no PureScript source files found for --spago/--sources")

  let
    outputDir = config.outputDir
    cacheDir = outputDir <> "/.mu-cache"
    censorSet :: Set String
    censorSet = Set.fromFoldable (config.censorCodes <> spagoProj.censorWarnings)
    prePruneFilter = case config.mainModule of
      Just mainMod | config.pruneToMain && mainMod /= "" ->
        Just
          { scopeKey: mainMod
          , select: \nodes -> pure (reachableNames mainMod nodes)
          }
      _ -> Nothing
    muOpts =
      (Mu.defaultCompileOptions outputDir)
        { cacheDir = Just cacheDir
        , emitCoreFnJson = config.emitTcorefn
        , quiet = true
        , expandGlobs = false
        , forceAll = config.forceBuild
        , pruneFilter = prePruneFilter
        }

  muRes <- liftEffect (Mu.compileFilesWithHost Host.muHost muOpts allFiles)
  case muRes of
    Left diags -> do
      liftEffect do
        if config.jsonErrors then
          Host.printLine (Mu.diagnosticsToPursJson [] diags)
        else
          for_ diags \d -> Host.printErrLine (Mu.formatDiagnosticText d)
      throwError (error ("mu frontend failed with " <> show (Array.length diags) <> " error(s)"))
    Right res -> do
      let
        isSpagoLibraryWarning :: Maybe String -> Boolean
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

      let
        targetEntries = case config.mainModule of
          Just mainMod | config.pruneToMain && mainMod /= "" ->
            let
              keep = reachableFromEntries mainMod res.moduleEntries
            in
              Array.filter (\e -> Set.member e.name keep) res.moduleEntries
          _ -> res.moduleEntries
        targetSet = Set.fromFoldable (map _.name targetEntries)
        targetOrderedKeys = Array.filter (\k -> Set.member k targetSet) res.orderedKeys
        targetCompiled = Array.filter (\m -> Set.member m.modKey targetSet) res.compiled
        compiledPairs = Host.parMap (\m -> Tuple m.modKey (muModuleToCoreFn m.coreModule)) targetCompiled
        compiledMap = foldl (\m (Tuple k v) -> Map.insert k v m) Map.empty compiledPairs
        missingKeys = Array.filter (\k -> not (Map.member k compiledMap)) targetOrderedKeys

      fullMap <-
        if Array.null missingKeys then pure compiledMap
        else do
          eSess <- liftEffect (Mu.openCacheSessionWithHost Host.muHost muOpts)
          case eSess of
            Left err -> throwError (error err)
            Right sess -> do
              matRes <- liftEffect (Mu.materializeFromSessionWithHost Host.muHost sess missingKeys Map.empty)
              case matRes of
                Left errs -> throwError (error ("mu cache materialization failed: " <> show (Array.length errs) <> " error(s)"))
                Right r -> do
                  let
                    matPairs = Host.parMap (\m -> Tuple m.modKey (muModuleToCoreFn m.coreModule)) r.modules
                  pure (foldl (\m (Tuple k v) -> Map.insert k v m) compiledMap matPairs)

      when (not config.quiet) do
        let
          compiledCount = Map.size compiledMap
          cachedCount = Array.length missingKeys
          totalCount = Array.length targetOrderedKeys
          allTotalCount = Array.length res.moduleEntries
          prunedNote =
            if totalCount < allTotalCount then
              " [pruned " <> show totalCount <> "/" <> show allTotalCount <> "]"
            else ""
        liftEffect $ Metrics.logSummary
          ("[purust] mu: " <> show compiledCount <> " compiled, " <> show cachedCount <> " cached (" <> show totalCount <> " total)"
            <> prunedNote
            <> (if config.emitTcorefn then " [+tcorefn]" else " [in-memory]"))

      let
        orderedMods = Array.mapMaybe (\k -> Map.lookup k fullMap) targetOrderedKeys
        sortedMods = sortModules (List.fromFoldable orderedMods)

      pure
        { modules: sortedMods
        , packageDirs: spagoProj.packageDirs
        , moduleEntries: targetEntries
        }

reachableNames :: String -> Array { name :: String, path :: String, depsCsv :: String } -> Set String
reachableNames root nodes =
  let
    allSet = Set.fromFoldable (map _.name nodes)
    depMap :: Map String (Array String)
    depMap =
      foldl
        (\acc n ->
          let ds = Array.filter (_ /= "") (String.split (Pattern ",") n.depsCsv)
          in Map.insert n.name ds acc
        )
        Map.empty
        nodes
  in
    if not (Map.member root depMap) then
      allSet
    else
      let
        reached = bfsDeps depMap Set.empty [ root ]
      in
        -- AOT spec discovery registers every module exporting `spec` in the
        -- workspace, so keep the full workspace when Test.Spec.Discovery is used.
        if Set.member "Test.Spec.Discovery" reached then allSet else reached

reachableFromEntries :: String -> Array Mu.ModuleManifestEntry -> Set String
reachableFromEntries root entries =
  let
    allSet = Set.fromFoldable (map _.name entries)
    depMap :: Map String (Array String)
    depMap = foldl (\acc e -> Map.insert e.name e.deps acc) Map.empty entries
  in
    if not (Map.member root depMap) then
      allSet
    else
      let
        reached = bfsDeps depMap Set.empty [ root ]
      in
        if Set.member "Test.Spec.Discovery" reached then allSet else reached

bfsDeps :: Map String (Array String) -> Set String -> Array String -> Set String
bfsDeps depMap visited queue = case Array.uncons queue of
  Nothing -> visited
  Just { head: cur, tail: rest } ->
    if Set.member cur visited then
      bfsDeps depMap visited rest
    else
      let
        visited' = Set.insert cur visited
        deps = case Map.lookup cur depMap of
          Nothing -> []
          Just ds -> Array.filter (\d -> not (Set.member d visited')) ds
      in
        bfsDeps depMap visited' (rest <> deps)

dedupPreserve :: Array String -> Array String
dedupPreserve xs =
  (foldl
    (\acc x ->
      if Set.member x acc.seen then acc
      else { seen: Set.insert x acc.seen, out: Array.snoc acc.out x }
    )
    { seen: Set.empty, out: [] }
    xs).out
