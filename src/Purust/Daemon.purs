-- | Persistent Unix-socket build daemon (`purust daemon` / `purust --daemon`).
-- | Keeps warm in-memory Spago project discovery, `mu` interfaces, PBO metadata,
-- | and workspace file snapshots across invocations for sub-5ms no-op rebuilds
-- | and fast incremental rebuilds with byte-identical outputs to cold CLI builds.
module Purust.Daemon
  ( isDaemonSupported
  , daemonEnvEnabled
  , isInteractiveStderr
  , defaultSocketPath
  , runDaemonCommand
  , runViaDaemonClient
  , runAffSync
  , exitWithCode
  , stripDaemonFlags
  ) where

import Prelude

import Data.Array as Array
import Data.Either (Either(..))
import Data.Foldable (foldl, for_)
import Data.Int as Int
import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe, maybe)
import Data.Set as Set
import Data.String as String
import Data.String.CodeUnits as SCU
import Data.String.Pattern (Pattern(..), Replacement(..))
import Data.Traversable (traverse)
import Data.Tuple (Tuple(..))
import Effect (Effect)
import Effect.Aff (Aff, runAff_)
import Effect.Console as Console
import Effect.Exception (catchException, message, throwException)
import Effect.Ref (Ref)
import Effect.Ref as Ref
import Main.Options (CliOptions, parseCliOptionsEffect)
import Mu.Api (StatItem, emptyWarmMuCache)
import Mu.Module.Externs (decodeManifestWith)
import Node.Process as Process
import Purust.Cache.Store (DaemonWarmState, emptyDaemonWarmState)
import Purust.Cargo.Toml (parentDir)
import Purust.Frontend.MuHost as Host
import Purust.Frontend.SpagoSources (SpagoProject)
import Purust.Metrics as Metrics

foreign import data DaemonServer :: Type
foreign import data DaemonConn :: Type
foreign import data DaemonLatch :: Type

type StartResult =
  { ok :: Boolean
  , alreadyRunning :: Boolean
  , message :: String
  }

type StopResult =
  { ok :: Boolean
  , wasRunning :: Boolean
  , message :: String
  }

type StatusResult =
  { running :: Boolean
  , message :: String
  }

type ClientBuildResult =
  { fallback :: Boolean
  , exitCode :: Int
  }

type BindServerResult =
  { ok :: Boolean
  , error :: String
  , server :: DaemonServer
  }

type DaemonReq =
  { kind :: String
  , cwd :: String
  , args :: Array String
  , envPairs :: Array String
  , conn :: DaemonConn
  }

type CaptureResult =
  { exitCode :: Int
  , stdout :: String
  , stderr :: String
  }

type LatchResult =
  { ok :: Boolean
  , error :: String
  }

foreign import isDaemonSupported :: Boolean
foreign import daemonEnvEnabled :: Effect Boolean
foreign import isInteractiveStderr :: Effect Boolean
foreign import exitProcessArena :: Effect Unit
foreign import currentWorkingDir :: Effect String
foreign import defaultSocketPath :: Effect String
foreign import daemonStart :: String -> Effect StartResult
foreign import daemonStop :: String -> Effect StopResult
foreign import daemonStatus :: String -> Effect StatusResult
foreign import daemonClientBuild :: String -> Array String -> Effect ClientBuildResult
foreign import daemonBind :: String -> Effect BindServerResult
foreign import daemonAccept :: DaemonServer -> Effect DaemonReq
foreign import daemonReplyStatus :: DaemonConn -> DaemonServer -> Int -> Effect Unit
foreign import daemonReplyStop :: DaemonConn -> Effect Unit
foreign import daemonReplyBuild :: DaemonConn -> Int -> String -> String -> Effect Unit
foreign import daemonCloseServer :: DaemonServer -> Effect Unit
foreign import runCapturedInDirImpl :: String -> Array String -> (Unit -> Effect Int) -> Effect CaptureResult
foreign import newLatch :: Effect DaemonLatch
foreign import signalLatch :: DaemonLatch -> Boolean -> String -> Effect Unit
foreign import waitLatch :: DaemonLatch -> Effect LatchResult
foreign import exitWithCode :: Int -> Effect Unit

maxCachedWorkspaces :: Int
maxCachedWorkspaces = 4

type CachedWorkspace =
  { outScopeKey :: String
  , projectKey :: String
  , moduleNames :: Array String
  , structPaths :: Array String
  , structStats :: Array StatItem
  , watchedPaths :: Array String
  , watchedStats :: Array StatItem
  , cachedStdout :: String
  , cachedStderr :: String
  , lastUsed :: Int
  }

type WarmScopeEntry =
  { state :: DaemonWarmState
  , projectKey :: String
  , lastUsed :: Int
  }

-- | Block synchronously on an `Aff Unit` inside the daemon server thread.
runAffSync :: Aff Unit -> Effect (Either String Unit)
runAffSync aff = do
  latch <- newLatch
  runAff_
    ( case _ of
        Right _ -> signalLatch latch false ""
        Left err -> signalLatch latch true (message err)
    )
    aff
  res <- waitLatch latch
  pure (if res.ok then Right unit else Left res.error)

-- | Client fast-path for `purust --daemon ...`: strips `--daemon` / `--socket`
-- | flags, auto-starts the daemon if needed, streams stdout/stderr, and returns
-- | whether the caller should fall back to an in-process build.
runViaDaemonClient
  :: Maybe String -> Array String -> Effect { fallback :: Boolean, exitCode :: Int }
runViaDaemonClient mbSocket rawArgs
  | not isDaemonSupported = pure { fallback: true, exitCode: 0 }
  | otherwise = do
      sockPath <- resolveSocket mbSocket
      let forwarded = stripDaemonFlags rawArgs
      daemonClientBuild sockPath forwarded

-- | Dispatch `purust daemon <start|stop|status|serve> [--socket <path>]`.
runDaemonCommand
  :: Effect Unit
  -> (Maybe (Ref DaemonWarmState) -> CliOptions -> Effect Int)
  -> Array String
  -> Effect Unit
runDaemonCommand exitFailure runBuild rawTail =
  if Array.elem "--help" rawTail || Array.elem "-h" rawTail then
    Host.printLine daemonUsageText
  else if not isDaemonSupported then do
    Console.error "[purust] error: persistent daemon mode requires the native Unix purust binary"
    exitFailure
  else case parseDaemonSubcommand rawTail of
    Left err -> do
      Console.error ("[purust] error: " <> err)
      exitFailure
    Right cmd -> do
      sockPath <- resolveSocket cmd.socket
      case cmd.action of
        "start" -> do
          res <- daemonStart sockPath
          if res.ok then Host.printLine res.message
          else do
            Console.error ("[purust] error: " <> res.message)
            exitFailure
        "stop" -> do
          res <- daemonStop sockPath
          if res.ok then Host.printLine res.message
          else do
            Console.error ("[purust] error: " <> res.message)
            exitFailure
        "status" -> do
          res <- daemonStatus sockPath
          Host.printLine res.message
          when (not res.running) exitFailure
        "serve" ->
          runServe exitFailure runBuild sockPath
        other -> do
          Console.error ("[purust] error: unknown daemon action: " <> other <> " (expected: start, stop, status)")
          exitFailure

daemonUsageText :: String
daemonUsageText = String.joinWith "\n"
  [ "Usage: purust daemon <action> [--socket <path>]"
  , ""
  , "Actions:"
  , "  start     Start the background build daemon for this purust binary"
  , "  stop      Stop the running build daemon and remove its Unix socket"
  , "  status    Print daemon PID, uptime, request count, and cached workspaces"
  , ""
  , "Environment variables:"
  , "  PURUST_DAEMON=1              Enable daemon mode by default (ignored when CI=true)"
  , "  PURUST_DAEMON_SOCKET=<path>  Override default socket path"
  , "  PURUST_DAEMON_IDLE_SECS=<n>  Idle auto-shutdown timeout in seconds (default: 1800, 0 disables)"
  ]

runServe
  :: Effect Unit
  -> (Maybe (Ref DaemonWarmState) -> CliOptions -> Effect Int)
  -> String
  -> Effect Unit
runServe exitFailure runBuild sockPath = do
  exitProcessArena
  bindRes <- daemonBind sockPath
  if not bindRes.ok then do
    Console.error ("[purust] error: " <> bindRes.error)
    exitFailure
  else do
    cacheRef <- Ref.new (Map.empty :: Map String CachedWorkspace)
    warmRef <- Ref.new (Map.empty :: Map String WarmScopeEntry)
    tickRef <- Ref.new 0
    serveLoop bindRes.server cacheRef warmRef tickRef runBuild

serveLoop
  :: DaemonServer
  -> Ref (Map String CachedWorkspace)
  -> Ref (Map String WarmScopeEntry)
  -> Ref Int
  -> (Maybe (Ref DaemonWarmState) -> CliOptions -> Effect Int)
  -> Effect Unit
serveLoop server cacheRef warmRef tickRef runBuild = do
  req <- daemonAccept server
  case req.kind of
    "eof" ->
      daemonCloseServer server
    "stop" -> do
      daemonReplyStop req.conn
      daemonCloseServer server
    "status" -> do
      wsCount <- Map.size <$> Ref.read cacheRef
      daemonReplyStatus req.conn server wsCount
      serveLoop server cacheRef warmRef tickRef runBuild
    "build" -> do
      reply <- handleBuildRequest cacheRef warmRef tickRef runBuild req.cwd req.args req.envPairs
      daemonReplyBuild req.conn reply.exitCode reply.stdout reply.stderr
      serveLoop server cacheRef warmRef tickRef runBuild
    _ ->
      serveLoop server cacheRef warmRef tickRef runBuild

handleBuildRequest
  :: Ref (Map String CachedWorkspace)
  -> Ref (Map String WarmScopeEntry)
  -> Ref Int
  -> (Maybe (Ref DaemonWarmState) -> CliOptions -> Effect Int)
  -> String
  -> Array String
  -> Array String
  -> Effect CaptureResult
handleBuildRequest cacheRef warmRef tickRef runBuild cwd rawArgs envPairs = do
  t0 <- Metrics.now
  let cleanArgs = stripDaemonFlags rawArgs
  parseCliOptionsEffect cleanArgs >>= case _ of
    Left err ->
      pure { exitCode: 1, stdout: "", stderr: "[purust] error: " <> err <> "\n" }
    Right opts0 -> do
      let
        quietFlag = Array.elem "--quiet" cleanArgs || Array.elem "-q" cleanArgs
        verboseFlag = Array.elem "--verbose" cleanArgs
        envQuiet = lookupEnvPair "PURUST_QUIET" envPairs
        envVerbose = lookupEnvPair "PURUST_VERBOSE" envPairs
        noCache = lookupEnvPair "PURUST_NO_CACHE" envPairs == Just "1"
        noPrune = lookupEnvPair "PURUST_NO_PRUNE" envPairs == Just "1"
        envTrace = lookupEnvPair "PURUST_TRACE_PHASES" envPairs == Just "1"
        opts = opts0
          { quiet = quietFlag || (not verboseFlag && envQuiet == Just "1")
          , verbose = verboseFlag || (not quietFlag && envVerbose == Just "1")
          , tracePhases = opts0.tracePhases || envTrace
          }
        absSource = resolveAgainst cwd opts.sourceDir
        absOut = resolveAgainst cwd opts.outDir
        outScopeKey = cwd <> "\x00" <> absSource <> "\x00" <> absOut
        envSig = buildEnvSig envPairs
        bKey = buildKey cwd absSource absOut envSig opts
        pKey = projectKey cwd noPrune opts
        eligibleNoOp =
          not opts.forceBuild
            && not noCache
            && not opts.fromCorefn
            && not opts.emitTcorefn
            && not opts.profileBuild
            && not opts.tracePhases
            && not opts.explainRouting
            && not opts.jsonErrors
            && not opts.verbose
      mbPrev <-
        if noCache || opts.fromCorefn then pure Nothing
        else Map.lookup bKey <$> Ref.read cacheRef
      hitOk <- case mbPrev of
        Just entry | eligibleNoOp && not (Array.null entry.watchedPaths) -> do
          curStats <- Host.statFilesPar entry.watchedPaths
          pure (statsMatch entry.watchedStats curStats)
        _ -> pure false
      case mbPrev of
        Just entry | hitOk -> do
          tick <- Ref.modify (_ + 1) tickRef
          Ref.modify_ (Map.insert bKey (entry { lastUsed = tick })) cacheRef
          Ref.modify_
            ( \wm -> case Map.lookup outScopeKey wm of
                Just w -> Map.insert outScopeKey (w { lastUsed = tick }) wm
                Nothing -> wm
            )
            warmRef
          t1 <- Metrics.now
          let
            summaryStderr =
              if opts.quiet then ""
              else
                "[purust] compiling " <> opts.mainModule <> (if opts.devMode then " [dev]" else "") <> "\n"
                  <> (case opts.buildBinary of
                        Just binPath -> "[purust] built executable: " <> binPath <> "\n"
                        Nothing -> (if opts.libMode then "[purust] generated Rust library crate: " else "[purust] generated Rust workspace: ") <> opts.outDir <> "\n")
                  <> "[purust] backend total: " <> show (Int.round (t1 - t0)) <> " ms (daemon no-op)\n"
          pure
            { exitCode: 0
            , stdout: ""
            , stderr: summaryStderr
            }
        _ -> do
          let manifestPath = joinPath (joinPath absSource ".mu-cache") "manifest.txt"
          manifestExists <- Host.fileExists manifestPath
          canReusePaths <- case mbPrev of
            Just prev
              | manifestExists && not opts.forceBuild && prev.projectKey == pKey && not (Array.null prev.structPaths) -> do
                  curStruct <- Host.statFilesPar prev.structPaths
                  pure (statsMatch prev.structStats curStruct)
            _ -> pure false
          -- Evict any stale no-op snapshots sharing this output scope before building.
          Ref.modify_ (evictOutScope outScopeKey) cacheRef
          reqWarmRef <-
            if noCache || opts.fromCorefn then
              pure Nothing
            else if opts.forceBuild || not manifestExists then
              Just <$> Ref.new (emptyDaemonWarmState { muCache = Just emptyWarmMuCache })
            else do
              warmMap <- Ref.read warmRef
              let
                baseState = case Map.lookup outScopeKey warmMap of
                  Just w ->
                    let
                      proj = if canReusePaths && w.projectKey == pKey then w.state.project else Nothing
                    in w.state { project = proj }
                  Nothing ->
                    emptyDaemonWarmState { muCache = Just emptyWarmMuCache }
              Just <$> Ref.new baseState
          captured <- runCapturedInDirImpl cwd envPairs (\_ -> withForwardedEnv envPairs (runBuild reqWarmRef opts))
          when (captured.exitCode == 0 && not noCache && not opts.fromCorefn) do
            tick <- Ref.modify (_ + 1) tickRef
            finalWarm <- case reqWarmRef of
              Just r -> do
                ws <- Ref.read r
                Ref.modify_
                  ( enforceLruCap maxCachedWorkspaces <<< Map.insert outScopeKey
                      { state: ws, projectKey: pKey, lastUsed: tick }
                  )
                  warmRef
                pure (Just ws)
              Nothing -> pure Nothing
            let
              curModNames = maybe [] _.moduleNames finalWarm
              curFfiPaths = maybe [] _.resolvedFfiPaths finalWarm
              curProj = finalWarm >>= _.project
              sameModSet = case mbPrev of
                Just prev -> canReusePaths && not (Array.null curModNames) && prev.moduleNames == curModNames
                Nothing -> false
            mbSnapshot <-
              if sameModSet then case mbPrev of
                Just prev -> do
                  newStats <- Host.statFilesPar prev.watchedPaths
                  pure $ Just
                    ( prev
                        { watchedStats = newStats
                        , cachedStdout = captured.stdout
                        , cachedStderr = stripTimingFooter captured.stderr
                        , lastUsed = tick
                        }
                    )
                Nothing -> snapshotWorkspace cwd absSource absOut opts pKey curProj curModNames curFfiPaths tick captured
              else
                snapshotWorkspace cwd absSource absOut opts pKey curProj curModNames curFfiPaths tick captured
            case mbSnapshot of
              Just entry ->
                Ref.modify_ (enforceLruCap maxCachedWorkspaces <<< Map.insert bKey entry) cacheRef
              Nothing -> pure unit
          pure captured
  where
  maybe def f = case _ of
    Nothing -> def
    Just x -> f x

snapshotWorkspace
  :: String
  -> String
  -> String
  -> CliOptions
  -> String
  -> Maybe SpagoProject
  -> Array String
  -> Array String
  -> Int
  -> CaptureResult
  -> Effect (Maybe CachedWorkspace)
snapshotWorkspace cwd absSource absOut opts pKey mbProj modNames resolvedFfi tick captured = do
  let manifestPath = joinPath (joinPath absSource ".mu-cache") "manifest.txt"
  mRes <- Host.readTextFile manifestPath
  if not mRes.ok then pure Nothing
  else case decodeManifestWith Host.muHost.perf mRes.value of
    Left _ -> pure Nothing
    Right entries ->
      if Array.null entries then pure Nothing
      else do
        let
          useSpago = opts.explicitSpago || Array.null opts.sources
          manifestFiles =
            if useSpago then
              [ resolveAgainst cwd "spago.yaml"
              , resolveAgainst cwd "spago.lock"
              ]
            else []
          cargoTomlPath = case opts.cargoToml of
            Just p -> resolveAgainst cwd p
            Nothing -> resolveAgainst cwd "Cargo.toml"
          cargoLockPath = joinPath (parentDir cargoTomlPath) "Cargo.lock"
          cargoFiles = [ cargoTomlPath, cargoLockPath ]
          pursPaths = map (\e -> resolveAgainst cwd e.sourcePath) entries
          localDirs = collectLocalWatchPaths cwd useSpago opts.spagoTest opts.sources mbProj pursPaths
          companionRsCandidates = Array.mapMaybe pursToRsPath pursPaths
        compStats <-
          if Array.null companionRsCandidates then pure []
          else Host.statFilesPar companionRsCandidates
        let
          existingCompRs = Array.mapMaybe (\s -> if s.exists then Just s.path else Nothing) compStats
          resolvedFfiAbs = map (resolveAgainst cwd) (Array.filter (_ /= "") resolvedFfi)
          explicitFfiDirAbs = case opts.explicitFfiDir of
            Just d | d /= "" && d /= ".." && d /= "../" -> [ resolveAgainst cwd d ]
            _ -> []
        ffiGlobRs <-
          if Array.null explicitFfiDirAbs then pure []
          else Host.expandGlobs (map (\d -> joinPath d "**/*.rs") explicitFfiDirAbs)
        let
          ffiSubDirs = Array.concatMap (\d -> Array.concatMap (ancestorDirs d) ffiGlobRs) explicitFfiDirAbs
          mainKey = String.replaceAll (Pattern ".") (Replacement "_") opts.mainModule
          mainCrateDir = joinPath absOut ("Purs_" <> mainKey)
          binVerify = case opts.buildBinary of
            Just b -> [ resolveAgainst cwd b ]
            Nothing -> []
          outVerify =
            [ absSource
            , manifestPath
            , absOut
            , joinPath absOut "Cargo.toml"
            , joinPath absOut (if opts.libMode then "src/lib.rs" else "src/main.rs")
            , joinPath absOut "purust_core/src/lib.rs"
            , joinPath absOut "perceus_ptr/Cargo.toml"
            , joinPath absOut ".purust-groups.tsv"
            , joinPath mainCrateDir "Cargo.toml"
            , joinPath mainCrateDir "src/lib.rs"
            ] <> binVerify
          structPaths = dedupPreserve
            (manifestFiles <> cargoFiles <> localDirs <> explicitFfiDirAbs <> ffiSubDirs <> existingCompRs <> resolvedFfiAbs <> ffiGlobRs)
          watchedPaths = dedupPreserve (structPaths <> pursPaths <> outVerify)
        watchedStats <- Host.statFilesPar watchedPaths
        let structStats = Array.take (Array.length structPaths) watchedStats
        pure $ Just
          { outScopeKey: cwd <> "\x00" <> absSource <> "\x00" <> absOut
          , projectKey: pKey
          , moduleNames: if Array.null modNames then map _.modKey entries else modNames
          , structPaths
          , structStats
          , watchedPaths
          , watchedStats
          , cachedStdout: captured.stdout
          , cachedStderr: stripTimingFooter captured.stderr
          , lastUsed: tick
          }

enforceLruCap
  :: forall r. Int -> Map String { lastUsed :: Int | r } -> Map String { lastUsed :: Int | r }
enforceLruCap cap cache =
  if Map.size cache <= cap then cache
  else case findOldest (Map.toUnfoldable cache :: Array (Tuple String { lastUsed :: Int | r })) of
    Nothing -> cache
    Just oldestKey -> enforceLruCap cap (Map.delete oldestKey cache)
  where
  findOldest entries =
    map _.key $ foldl
      ( \acc (Tuple k v) -> case acc of
          Nothing -> Just { key: k, used: v.lastUsed }
          Just best -> if v.lastUsed < best.used then Just { key: k, used: v.lastUsed } else acc
      )
      Nothing
      entries

evictOutScope :: String -> Map String CachedWorkspace -> Map String CachedWorkspace
evictOutScope scopeKey cache =
  foldl
    (\acc (Tuple k v) -> if v.outScopeKey == scopeKey then acc else Map.insert k v acc)
    Map.empty
    (Map.toUnfoldable cache :: Array (Tuple String CachedWorkspace))

statsMatch :: Array StatItem -> Array StatItem -> Boolean
statsMatch a b =
  Array.length a == Array.length b && go 0 (Array.length a)
  where
  go i n
    | i >= n = true
    | otherwise = case Array.index a i, Array.index b i of
        Just x, Just y ->
          x.exists == y.exists && x.mtimeNs == y.mtimeNs && x.size == y.size && go (i + 1) n
        _, _ -> false

stripTimingFooter :: String -> String
stripTimingFooter s =
  let
    lines = String.split (Pattern "\n") s
    filtered = Array.filter
      (\l -> not (SCU.take 23 l == "[purust] backend total:"))
      lines
    joined = String.joinWith "\n" filtered
  in
    if joined == "" || joined == "\n" then "" else joined

projectKey :: String -> Boolean -> CliOptions -> String
projectKey cwd noPrune opts =
  String.joinWith "\x1f"
    [ cwd
    , if opts.explicitSpago || Array.null opts.sources then "sp1" else "sp0"
    , if opts.spagoTest then "st1" else "st0"
    , fromMaybe "" opts.spagoPackage
    , String.joinWith "\x1e" opts.sources
    , if opts.explicitMain then "em1:" <> opts.mainModule else "em0"
    , if noPrune then "np1" else "np0"
    ]

buildKey :: String -> String -> String -> String -> CliOptions -> String
buildKey cwd absSource absOut envSig opts =
  String.joinWith "\x1f"
    [ cwd
    , absSource
    , absOut
    , fromMaybe "" (map (resolveAgainst cwd) opts.buildBinary)
    , if opts.libMode then "lib1" else "lib0"
    , fromMaybe "" opts.libName
    , if opts.devMode then "dev" else "rel"
    , if opts.threadedFlag then "t1" else "t0"
    , if opts.singleThreadedFlag then "st1" else "st0"
    , if opts.monomorphize then "m1" else "m0"
    , if opts.jsonSchemas then "js1" else "js0"
    , if opts.jsonLayouts then "jl1" else "jl0"
    , if opts.jsonArrays then "ja1" else "ja0"
    , if opts.autoPar then "ap1" else "ap0"
    , if opts.autoGpu then "ag1" else "ag0"
    , if opts.locked then "lk1" else "lk0"
    , if opts.explicitSpago then "es1" else "es0"
    , if opts.spagoTest then "spt1" else "spt0"
    , fromMaybe "" opts.spagoPackage
    , String.joinWith "\x1e" opts.sources
    , fromMaybe "" (map (resolveAgainst cwd) opts.explicitFfiDir)
    , fromMaybe "" (map (resolveAgainst cwd) opts.cargoToml)
    , if opts.explicitMain then "em1" else "em0"
    , opts.mainModule
    , if opts.strictWarnings then "sw1" else "sw0"
    , String.joinWith "," (Array.sort opts.censorCodes)
    , show opts.rewriteLimit
    , envSig
    ]

buildEnvSig :: Array String -> String
buildEnvSig envPairs =
  let
    ignored p =
      SCU.take 13 p == "PURUST_QUIET="
        || SCU.take 15 p == "PURUST_VERBOSE="
        || SCU.take 12 p == "PURUST_JOBS="
  in String.joinWith "\x1e" (Array.sort (Array.filter (not <<< ignored) envPairs))

forwardedEnvVars :: Array String
forwardedEnvVars =
  [ "PURUST_QUIET"
  , "PURUST_VERBOSE"
  , "PURUST_NO_PRUNE"
  , "PURUST_NO_CACHE"
  , "PURUST_JOBS"
  , "PURUST_MONOMORPHIZE"
  , "PURUST_TRACE_PHASES"
  , "PURUST_REWRITE_LIMIT"
  , "PURUST_RELEASE_LTO"
  , "PURUST_ARENA_RECORDS"
  , "PURUST_GROUP_THRESHOLD"
  , "PURUST_PGO_GENERATE"
  , "PURUST_PGO_USE"
  , "PURUST_PGO_GEN_LTO"
  , "PURUST_RELEASE_STRIP"
  , "CARGO_TARGET_DIR"
  , "RUSTFLAGS"
  , "CFLAGS"
  ]

-- | Mirror forwarded client env vars into `Node.Process`'s cached env table
-- | (in addition to `std::env` updated by `runCapturedInDirImpl`) and restore
-- | original values on normal return or exception.
withForwardedEnv :: forall a. Array String -> Effect a -> Effect a
withForwardedEnv envPairs action = do
  saved <- traverse (\k -> Tuple k <$> Process.lookupEnv k) forwardedEnvVars
  for_ forwardedEnvVars \k -> case lookupEnvPair k envPairs of
    Just v -> Process.setEnv k v
    Nothing -> Process.unsetEnv k
  let
    restore = for_ saved \(Tuple k mb) -> case mb of
      Just v -> Process.setEnv k v
      Nothing -> Process.unsetEnv k
  res <- catchException (\err -> restore *> throwException err) action
  restore
  pure res

lookupEnvPair :: String -> Array String -> Maybe String
lookupEnvPair name pairs =
  let prefix = Pattern (name <> "=")
  in Array.findMap (String.stripPrefix prefix) pairs

resolveSocket :: Maybe String -> Effect String
resolveSocket = case _ of
  Just s | s /= "" -> pure s
  _ -> defaultSocketPath

parseDaemonSubcommand :: Array String -> Either String { action :: String, socket :: Maybe String }
parseDaemonSubcommand args = case Array.uncons args of
  Nothing -> Left "missing daemon action (expected: start, stop, status)"
  Just { head: action, tail } -> do
    sock <- parseFlags 0 Nothing tail
    pure { action, socket: sock }
  where
  parseFlags i sock arr
    | i >= Array.length arr = Right sock
    | otherwise = case Array.index arr i of
        Nothing -> Right sock
        Just "--socket" -> case Array.index arr (i + 1) of
          Just v | v /= "" -> parseFlags (i + 2) (Just v) arr
          _ -> Left "Missing value for --socket"
        Just a -> case String.stripPrefix (Pattern "--socket=") a of
          Just v | v /= "" -> parseFlags (i + 1) (Just v) arr
          Just _ -> Left "Missing value for --socket"
          Nothing -> Left ("Unknown daemon option: " <> a)

stripDaemonFlags :: Array String -> Array String
stripDaemonFlags args = go 0 []
  where
  n = Array.length args
  go i acc
    | i >= n = acc
    | otherwise = case Array.index args i of
        Nothing -> acc
        Just "--daemon" -> go (i + 1) acc
        Just "--no-daemon" -> go (i + 1) acc
        Just "--socket" -> go (i + 2) acc
        Just a | SCU.take 9 a == "--socket=" -> go (i + 1) acc
        Just a -> go (i + 1) (Array.snoc acc a)

resolveAgainst :: String -> String -> String
resolveAgainst cwd p
  | SCU.take 1 p == "/" = p
  | p == "." || p == "" = cwd
  | SCU.take 2 p == "./" = joinPath cwd (SCU.drop 2 p)
  | otherwise = joinPath cwd p

joinPath :: String -> String -> String
joinPath a b
  | a == "" || a == "." = b
  | SCU.takeRight 1 a == "/" = a <> b
  | otherwise = a <> "/" <> b

parentDirOf :: String -> Maybe String
parentDirOf p = case String.lastIndexOf (Pattern "/") p of
  Nothing -> Nothing
  Just idx | idx <= 0 -> Nothing
  Just idx -> Just (SCU.take idx p)

isUnderRoot :: String -> String -> Boolean
isUnderRoot root path =
  let prefix = if SCU.takeRight 1 root == "/" then root else root <> "/"
  in SCU.take (SCU.length prefix) path == prefix

ancestorDirs :: String -> String -> Array String
ancestorDirs root path =
  if isUnderRoot root path then go path []
  else case parentDirOf path of
    Nothing -> []
    Just par -> [ par ]
  where
  go cur acc = case parentDirOf cur of
    Nothing -> acc
    Just par ->
      if par == root then
        if Array.null acc then [ par ] else acc
      else if isUnderRoot root par then
        go par (Array.snoc acc par)
      else
        Array.snoc acc par

globStaticRoot :: String -> String -> Maybe String
globStaticRoot cwd pat =
  let
    cut = foldl minMaybe Nothing
      [ String.indexOf (Pattern "*") pat
      , String.indexOf (Pattern "?") pat
      , String.indexOf (Pattern "[") pat
      ]
  in
    case cut of
      Nothing -> parentDirOf (resolveAgainst cwd pat)
      Just i ->
        let prefix = trimSlash (SCU.take i pat)
        in if prefix == "" then Just cwd else Just (resolveAgainst cwd prefix)
  where
  minMaybe Nothing x = x
  minMaybe x Nothing = x
  minMaybe (Just a) (Just b) = Just (min a b)

  trimSlash s =
    if SCU.length s > 1 && SCU.takeRight 1 s == "/" then trimSlash (SCU.dropRight 1 s)
    else s

collectLocalWatchPaths :: String -> Boolean -> Boolean -> Array String -> Maybe SpagoProject -> Array String -> Array String
collectLocalWatchPaths cwd useSpago spagoTest sources mbProj pursPaths =
  let
    globRoots = Array.mapMaybe (globStaticRoot cwd) sources
    pkgLocalDirs = maybe [] (\proj -> Array.mapMaybe (\d -> if isSpagoCachePath d then Nothing else Just (resolveAgainst cwd d)) proj.packageDirs) mbProj
    pkgWatch = Array.concatMap (\d ->
      [ joinPath d "spago.yaml", joinPath d "src" ]
        <> (if spagoTest then [ joinPath d "test" ] else [])
        <> (if d == cwd then [] else ancestorDirs cwd d)) pkgLocalDirs
    defaultRoots = (if useSpago then [ resolveAgainst cwd "src" ] else []) <> (if spagoTest then [ resolveAgainst cwd "test" ] else [])
    localRoots = dedupPreserve (globRoots <> pkgLocalDirs)
    pursDirs = Array.concatMap (\p -> if isSpagoCachePath p then [] else ancestorDirs cwd p <> Array.concatMap (\r -> if isUnderRoot r p then ancestorDirs r p else []) localRoots) pursPaths
  in dedupPreserve (pursDirs <> defaultRoots <> globRoots <> pkgWatch)

isSpagoCachePath :: String -> Boolean
isSpagoCachePath p = String.contains (Pattern "/.spago/") p || SCU.take 7 p == ".spago/"

pursToRsPath :: String -> Maybe String
pursToRsPath p = if SCU.takeRight 5 p == ".purs" then Just (SCU.dropRight 5 p <> ".rs") else Nothing

dedupPreserve :: Array String -> Array String
dedupPreserve xs = (foldl (\acc x -> if Set.member x acc.seen then acc else { seen: Set.insert x acc.seen, out: Array.snoc acc.out x }) { seen: Set.empty, out: [] } xs).out
