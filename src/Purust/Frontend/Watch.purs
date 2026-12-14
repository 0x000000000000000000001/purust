-- | Foreground `--watch` rebuild loop triggered by source and manifest changes.
module Purust.Frontend.Watch
  ( WatchConfig
  , run
  ) where

import Prelude

import Data.Array as Array
import Data.Either (Either(..))
import Data.Foldable (foldl)
import Data.Maybe (Maybe(..))
import Data.Set as Set
import Data.String as String
import Data.String.CodeUnits as SCU
import Data.String.Pattern (Pattern(..))
import Data.Traversable (traverse)
import Effect.Aff (Aff, attempt)
import Effect.Class (liftEffect)
import Effect.Console as Console
import Effect.Exception (message)
import Purust.Cargo.Toml (parentDir)
import Purust.Frontend.MuHost as Host
import Purust.Frontend.SpagoSources (discoverSpagoProject)
import Purust.Host.Watch (waitForSourceChange)

type WatchConfig =
  { spagoMode :: Boolean
  , spagoTest :: Boolean
  , spagoPackage :: Maybe String
  , sources :: Array String
  , ffiDirectory :: Maybe String
  , cargoToml :: Maybe String
  }

-- | Explicit foreground `--watch` mode (zero background daemon).
-- | Rebuilds incrementally on `.purs`, `.rs`, `Cargo.toml`, `Cargo.lock`,
-- | `spago.yaml`, or `spago.lock` changes and exits cleanly on Ctrl+C.
run :: WatchConfig -> Aff Unit -> Aff Unit
run config compileOnce = do
  let
    discoverWatchedFiles :: Aff (Array String)
    discoverWatchedFiles = do
      { spagoPurs, spagoRustGlobs } <-
        if config.spagoMode then do
          res <- liftEffect (discoverSpagoProject { includeTests: config.spagoTest, packageName: config.spagoPackage, workspaceDir: "." })
          pure case res of
            Right proj ->
              let
                localDirs = Array.filter (not <<< isSpagoCacheDir) proj.packageDirs
                rustGlobs =
                  Array.concatMap
                    (\dir ->
                      [ joinWatchPath dir "src/**/*.rs" ]
                        <> (if config.spagoTest then [ joinWatchPath dir "test/**/*.rs" ] else [])
                    )
                    localDirs
              in
                { spagoPurs: proj.files, spagoRustGlobs: rustGlobs }
            Left _ ->
              { spagoPurs: []
              , spagoRustGlobs:
                  [ "src/**/*.rs" ]
                    <> (if config.spagoTest then [ "test/**/*.rs" ] else [])
              }
        else
          pure { spagoPurs: [], spagoRustGlobs: [] }

      spagoManifests <-
        if config.spagoMode then liftEffect do
          hasYaml <- Host.fileExists "spago.yaml"
          hasLock <- Host.fileExists "spago.lock"
          pure ((if hasYaml then [ "spago.yaml" ] else []) <> (if hasLock then [ "spago.lock" ] else []))
        else
          pure []

      explicitPurs <-
        if Array.null config.sources then pure []
        else liftEffect (Host.expandGlobs config.sources)

      explicitCompanionRust <-
        if Array.null explicitPurs then pure []
        else liftEffect do
          let candidates = Array.concatMap pursToRustPaths explicitPurs
          checked <- traverse (\p -> map (\ex -> if ex then Just p else Nothing) (Host.fileExists p)) candidates
          pure (Array.catMaybes checked)

      cargoManifests <- liftEffect do
        let
          tomlPath = case config.cargoToml of
            Just p -> p
            Nothing -> "Cargo.toml"
          lockPath = joinWatchPath (parentDir tomlPath) "Cargo.lock"
        hasToml <- Host.fileExists tomlPath
        hasLock <- Host.fileExists lockPath
        pure ((if hasToml then [ tomlPath ] else []) <> (if hasLock then [ lockPath ] else []))

      let
        ffiGlobs = case config.ffiDirectory of
          Just dir | dir /= "" && dir /= "../" && dir /= ".." ->
            [ joinWatchPath dir "**/*.rs" ]
          _ -> []
        allRustGlobs = dedupPreserve (spagoRustGlobs <> ffiGlobs)

      discoveredRust <-
        if Array.null allRustGlobs then pure []
        else liftEffect (Host.expandGlobs allRustGlobs)

      let
        allFiles = dedupPreserve (spagoPurs <> explicitPurs <> discoveredRust <> explicitCompanionRust <> spagoManifests <> cargoManifests)
      if Array.null allFiles then
        liftEffect (Host.expandGlobs [ "src/**/*.purs", "test/**/*.purs", "src/**/*.rs", "test/**/*.rs" ])
      else
        pure allFiles

    runOne :: Aff Unit
    runOne = do
      outcome <- attempt compileOnce
      case outcome of
        Right _ -> pure unit
        Left err ->
          liftEffect $ Console.error ("[purust] --watch build error: " <> message err)

    loop :: Aff Unit
    loop = do
      files <- discoverWatchedFiles
      liftEffect $ Console.error ("[purust] --watch: watching " <> show (Array.length files) <> " file(s) (Ctrl+C to stop)")
      changed <- liftEffect (waitForSourceChange files 150)
      if not changed then
        liftEffect $ Console.error "[purust] --watch: stopped cleanly"
      else do
        liftEffect $ Console.error "[purust] --watch: change detected, rebuilding..."
        runOne
        loop

  runOne
  loop

isSpagoCacheDir :: String -> Boolean
isSpagoCacheDir dir =
  String.contains (Pattern ".spago/") dir || String.contains (Pattern "/.spago") dir

joinWatchPath :: String -> String -> String
joinWatchPath dir rel =
  let
    clean = trimTrailingSlash dir
  in
    if clean == "" || clean == "." then rel else clean <> "/" <> rel
  where
  trimTrailingSlash s =
    if SCU.length s > 1 && SCU.takeRight 1 s == "/" then trimTrailingSlash (SCU.dropRight 1 s) else s

pursToRustPaths :: String -> Array String
pursToRustPaths p =
  if SCU.takeRight 5 p == ".purs" then
    [ SCU.dropRight 5 p <> ".rs" ]
  else []

dedupPreserve :: Array String -> Array String
dedupPreserve xs =
  (foldl
    (\acc x ->
      if Set.member x acc.seen then acc
      else { seen: Set.insert x acc.seen, out: Array.snoc acc.out x }
    )
    { seen: Set.empty, out: [] }
    xs).out
