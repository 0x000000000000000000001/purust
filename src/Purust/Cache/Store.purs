-- | Observation-driven persistent disk cache store for the native Go host.
-- | Preloads module metadata in parallel, promotes prefix hits directly to
-- | PBO restored headers, and validates post-edit candidates via early cutoff.
module Purust.Cache.Store
  ( CacheContext
  , ModuleCacheInput
  , NativeSession
  , LoadedEntry
  , WarmMetaEntry
  , DaemonWarmState
  , emptyDaemonWarmState
  , PreloadedBuild
  , FreshSaveInput
  , SavedMetaRecord
  , cacheCorruptMarker
  , prepareSession
  , preloadMeta
  , preloadMetaWithWarm
  , promotePrefix
  , firstPromoteMissReason
  , publishOwnerImplHashes
  , publishOwnerIfaceHash
  , validateCandidate
  , loadCachedImpls
  , loadCachedRustOrFail
  , storeFreshModules
  , storeFreshModulesWithMeta
  , refreshWarmMeta
  , loadGlobalState
  , loadGlobalStateWithWarm
  , saveGlobalState
  ) where

import Prelude

import Data.Array as Array
import Data.Either (Either(..), either)
import Data.Foldable (all, foldM, foldl)
import Data.List (List(..))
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
import Effect (Effect, foreachE)
import Effect.Exception (error, throwException)
import Effect.Ref as Ref
import Mu.Api (WarmMuCache)
import PureScript.Backend.Optimizer.Convert (BackendImplementations, BackendModule)
import PureScript.Backend.Optimizer.CoreFn (Ident(..), ModuleName(..), Qualified(..))
import PureScript.Backend.Optimizer.Observation as Observation
import PureScript.Backend.Optimizer.Semantics (EvalRef(..), InlineDirectiveMap)
import PureScript.Backend.Optimizer.Semantics as Semantics
import Purust.Cache.Bin as Bin
import Purust.Cache.Wire
  ( CachedMeta
  , CachedRust
  , GlobalCacheState
  , ImplHash
  , decodeGlobalState
  , decodeImpls
  , decodeMeta
  , decodeRust
  , emptyHeaderModule
  , encodeGlobalState
  , encodeImpls
  , encodeMeta
  , encodeRust
  , hashImplementations
  )
import Purust.Frontend.MuHost as Host
import Purust.Frontend.SpagoSources (SpagoProject)
import Purust.Parallel as Parallel
import Purust.Workspace.Grouping as Grouping

cacheCorruptMarker :: String
cacheCorruptMarker = "__PURUST_NATIVE_CACHE_CORRUPT__"

type CacheContext =
  { outputDir :: String
  , outDir :: String
  , devMode :: Boolean
  , threadedFlag :: Boolean
  , singleThreadedFlag :: Boolean
  , rewriteLimit :: Int
  , monomorphize :: Boolean
  , jsonSchemas :: Boolean
  , jsonLayouts :: Boolean
  , jsonArrays :: Boolean
  , autoPar :: Boolean
  , autoGpu :: Boolean
  , directivesHash :: String
  , baseDirectives :: InlineDirectiveMap
  , cargoKeysHash :: String
  , exeFingerprint :: String
  }

type ModuleCacheInput =
  { name :: String
  , path :: String
  , digest :: String
  , deps :: Array String
  , ffiPath :: Maybe String
  , ffiStamp :: String
  }

type NativeSession =
  { directory :: String
  , outDir :: String
  , contextKey :: String
  , baseDirectives :: InlineDirectiveMap
  , selfKeys :: Map String String
  , orderedNames :: Array String
  , indexByName :: Map String Int
  }

type LoadedEntry =
  { name :: String
  , selfKey :: String
  , meta :: CachedMeta
  , diskOk :: Boolean
  }

type WarmMetaEntry =
  { meta :: CachedMeta
  , rsPath :: String
  , rsStamp :: String
  , tomlPath :: String
  , tomlStamp :: String
  }

type DaemonWarmState =
  { muCache :: Maybe WarmMuCache
  , project :: Maybe SpagoProject
  , projectPruned :: Boolean
  , metaCache :: Map String WarmMetaEntry
  , globalState :: Maybe GlobalCacheState
  , moduleNames :: Array String
  , resolvedFfiPaths :: Array String
  }

emptyDaemonWarmState :: DaemonWarmState
emptyDaemonWarmState =
  { muCache: Nothing
  , project: Nothing
  , projectPruned: false
  , metaCache: Map.empty
  , globalState: Nothing
  , moduleNames: []
  , resolvedFfiPaths: []
  }

type SavedMetaRecord =
  { selfKey :: String
  , name :: String
  , meta :: CachedMeta
  }

type PreloadedBuild =
  { live :: Bin.LiveState
  , implMemo :: Bin.ImplMemo
  , loaded :: Map String LoadedEntry
  , restoredHeaders :: Map String BackendModule
  , candidates :: Map String LoadedEntry
  , schedulingHints :: Map String (Array String)
  , provenHits :: Set String
  }

type FreshSaveInput =
  { name :: String
  , meta :: CachedMeta
  , rust :: CachedRust
  , backend :: BackendModule
  , reads :: Maybe Observation.Reads
  , depOwners :: Array String
  }

hashContext :: CacheContext -> String
hashContext ctx =
  Bin.sha256Utf8 $ String.joinWith "\x00"
    [ "purust/native-cache-v6"
    , ctx.exeFingerprint
    , show ctx.devMode
    , show ctx.threadedFlag
    , show ctx.singleThreadedFlag
    , show ctx.rewriteLimit
    , show ctx.monomorphize
    , show ctx.jsonSchemas
    , show ctx.jsonLayouts
    , show ctx.jsonArrays
    , show ctx.autoPar
    , show ctx.autoGpu
    , ctx.directivesHash
    , ctx.cargoKeysHash
    ]

hashSelfKey :: String -> ModuleCacheInput -> Array String -> String
hashSelfKey contextKey m deps =
  Bin.sha256Utf8 $ String.joinWith "\x00"
    [ contextKey
    , m.name
    , m.digest
    , fromMaybe "" m.ffiPath
    , m.ffiStamp
    , String.joinWith "," deps
    ]

prepareSession :: CacheContext -> Array ModuleCacheInput -> Either String NativeSession
prepareSession ctx modules = do
  names <- foldl addUnique (Right Map.empty) (Array.mapWithIndex Tuple modules)
  depsSorted <- Array.foldM (checkDeps names) [] (Array.mapWithIndex Tuple modules)
  let
    contextKey = hashContext ctx
    orderedNames = map _.name modules
    indexByName = Map.fromFoldable (Array.mapWithIndex (\i n -> Tuple n i) orderedNames)
    selfKeys = Map.fromFoldable $
      Array.zipWith (\m deps -> Tuple m.name (hashSelfKey contextKey m deps)) modules depsSorted
  pure
    { directory: ctx.outputDir <> "/.purust-cache"
    , outDir: ctx.outDir
    , contextKey
    , baseDirectives: ctx.baseDirectives
    , selfKeys
    , orderedNames
    , indexByName
    }
  where
  addUnique acc (Tuple i m) = do
    seen <- acc
    if m.name == "" || Map.member m.name seen then
      Left ("Empty or duplicate cache module: " <> m.name)
    else Right (Map.insert m.name i seen)
  checkDeps names acc (Tuple i m) =
    let ds = Array.sort <<< Array.nub <<< Array.filter (_ /= m.name) $ m.deps
    in case Array.find (\d -> maybe false (_ >= i) (Map.lookup d names)) ds of
      Just bad -> Left ("Cache dependency " <> bad <> " must precede " <> m.name)
      Nothing -> Right (Array.snoc acc ds)

diskPathsFor
  :: Map String String
  -> String
  -> String
  -> String
  -> { rsPath :: String, tomlPath :: String, pruned :: Boolean }
diskPathsFor savedGroups outDir name libRsSha =
  let
    san = String.replaceAll (Pattern ".") (Replacement "_") name
    soloName = "Purs_" <> san
  in
    case Map.lookup san savedGroups of
      Just g | g /= soloName ->
        { rsPath: outDir <> "/" <> g <> "/src/mods/Purs_" <> san <> ".rs"
        , tomlPath: ""
        , pruned: false
        }
      Nothing | not (Map.isEmpty savedGroups) && libRsSha == "" ->
        { rsPath: "", tomlPath: "", pruned: true }
      _ ->
        let modDir = outDir <> "/" <> soloName
        in { rsPath: modDir <> "/src/lib.rs", tomlPath: modDir <> "/Cargo.toml", pruned: false }

preloadMeta :: Int -> NativeSession -> Effect (Map String LoadedEntry)
preloadMeta jobs session = _.loaded <$> preloadMetaWithWarm jobs session Map.empty

preloadMetaWithWarm
  :: Int
  -> NativeSession
  -> Map String WarmMetaEntry
  -> Effect { loaded :: Map String LoadedEntry, warmMeta :: Map String WarmMetaEntry }
preloadMetaWithWarm jobs session warmIn = do
  threshold <- Grouping.readGroupThreshold
  savedGroups <-
    if Array.length session.orderedNames > threshold then Grouping.loadSavedGroupMap session.outDir
    else pure Map.empty
  let
    -- Partition modules into warm RAM candidates vs cold disk loads.
    classify name = case Map.lookup name session.selfKeys of
      Nothing -> Nothing
      Just selfKey -> case Map.lookup selfKey warmIn of
        Just w | w.meta.moduleName == name ->
          let paths = diskPathsFor savedGroups session.outDir name w.meta.libRsSha
          in
            if paths.pruned || (w.rsPath == paths.rsPath && w.tomlPath == paths.tomlPath && w.rsStamp /= "") then
              Just (Left { name, selfKey, warm: w, paths })
            else
              Just (Right { name, selfKey })
        _ -> Just (Right { name, selfKey })
    classified = Array.mapMaybe classify session.orderedNames
    warmHits = Array.mapMaybe (either Just (const Nothing)) classified
    coldNames = Array.mapMaybe (either (const Nothing) Just) classified
    pathsToStat = Array.concatMap (\h ->
      if h.paths.pruned then []
      else (if h.paths.rsPath /= "" then [ h.paths.rsPath ] else [])
        <> (if h.paths.tomlPath /= "" then [ h.paths.tomlPath ] else [])
    ) warmHits
  statItems <- if Array.null pathsToStat then pure [] else Host.statFilesPar pathsToStat
  let
    statMap = Map.fromFoldable $ map (\s ->
      Tuple s.path (if s.exists then show s.size <> ":" <> s.mtimeNs else "")
    ) statItems
  warmResolved <- Parallel.parMapEffect jobs (\h -> do
    if h.paths.pruned then
      pure { entry: { name: h.name, selfKey: h.selfKey, meta: h.warm.meta, diskOk: true }, warm: Just (Tuple h.selfKey h.warm) }
    else
      let
        rsCur = fromMaybe "" (Map.lookup h.paths.rsPath statMap)
        tomlCur = if h.paths.tomlPath == "" then "" else fromMaybe "" (Map.lookup h.paths.tomlPath statMap)
        stampsOk = rsCur /= "" && rsCur == h.warm.rsStamp && (h.paths.tomlPath == "" || tomlCur == h.warm.tomlStamp)
      in
        if stampsOk then
          pure { entry: { name: h.name, selfKey: h.selfKey, meta: h.warm.meta, diskOk: true }, warm: Just (Tuple h.selfKey h.warm) }
        else do
          ok <- verifyDiskHashes h.paths h.warm.meta
          if ok then do
            rsSt <- if h.paths.rsPath == "" then pure "" else Bin.fileStamp h.paths.rsPath
            tomlSt <- if h.paths.tomlPath == "" then pure "" else Bin.fileStamp h.paths.tomlPath
            let w' = h.warm { rsStamp = rsSt, tomlStamp = tomlSt }
            pure { entry: { name: h.name, selfKey: h.selfKey, meta: h.warm.meta, diskOk: true }, warm: Just (Tuple h.selfKey w') }
          else
            pure { entry: { name: h.name, selfKey: h.selfKey, meta: h.warm.meta, diskOk: false }, warm: Just (Tuple h.selfKey (h.warm { rsStamp = "", tomlStamp = "" })) }
  ) warmHits
  coldResolved <- Parallel.parMapEffect jobs (loadOne savedGroups) coldNames
  let
    coldPairs = Array.catMaybes coldResolved
    loaded = Map.fromFoldable $
      map (\r -> Tuple r.entry.name r.entry) warmResolved
        <> map (\r -> Tuple r.entry.name r.entry) coldPairs
    warmMeta = Map.fromFoldable $
      Array.mapMaybe _.warm warmResolved
        <> Array.mapMaybe _.warm coldPairs
  pure { loaded, warmMeta }
  where
  verifyDiskHashes paths meta
    | paths.pruned = pure true
    | paths.tomlPath == "" = Bin.fileMatchesSha256 paths.rsPath meta.libRsSha
    | otherwise = do
        rsOk <- Bin.fileMatchesSha256 paths.rsPath meta.libRsSha
        if rsOk then Bin.fileMatchesSha256 paths.tomlPath meta.cargoTomlSha else pure false

  loadOne savedGroups { name, selfKey } = do
    bytes <- Bin.loadCacheMeta session.directory selfKey name
    mbMeta <- decodeMeta bytes
    case mbMeta of
      Just meta | meta.moduleName == name -> do
        let paths = diskPathsFor savedGroups session.outDir name meta.libRsSha
        diskOk <- verifyDiskHashes paths meta
        wEntry <-
          if diskOk && not paths.pruned then do
            rsSt <- if paths.rsPath == "" then pure "" else Bin.fileStamp paths.rsPath
            tomlSt <- if paths.tomlPath == "" then pure "" else Bin.fileStamp paths.tomlPath
            pure $ Just (Tuple selfKey { meta, rsPath: paths.rsPath, rsStamp: rsSt, tomlPath: paths.tomlPath, tomlStamp: tomlSt })
          else if paths.pruned then
            pure $ Just (Tuple selfKey { meta, rsPath: "", rsStamp: "", tomlPath: "", tomlStamp: "" })
          else
            pure $ Just (Tuple selfKey { meta, rsPath: paths.rsPath, rsStamp: "", tomlPath: paths.tomlPath, tomlStamp: "" })
        pure (Just { entry: { name, selfKey, meta, diskOk }, warm: wEntry })
      _ -> pure Nothing

promotePrefix
  :: NativeSession
  -> String
  -> Map String LoadedEntry
  -> Effect PreloadedBuild
promotePrefix session globalLayoutHash rawLoaded = do
  live <- Bin.newLiveState
  implMemo <- Bin.newImplMemo
  let
    loaded = Map.filter (\e -> e.meta.globalLayoutHash == globalLayoutHash) rawLoaded
    step acc (Tuple idx name) = case Map.lookup name loaded of
      Nothing -> acc
      Just entry ->
        if canProvePrefix session acc.proven acc.implMaps loaded idx entry.meta then
          acc
            { proven = Set.insert name acc.proven
            , implMaps = Map.insert name (implHashMap entry.meta.implHashes) acc.implMaps
            , headers = Map.insert name (emptyHeaderModule (ModuleName name) entry.meta.directives) acc.headers
            }
        else
          acc
            { candidates = Map.insert name entry acc.candidates
            , hints = Map.insert name (candidateOwners entry.meta) acc.hints
            }
    res = foldl step
      { proven: Set.empty
      , implMaps: Map.empty
      , headers: Map.empty
      , candidates: Map.empty
      , hints: Map.empty
      }
      (Array.mapWithIndex Tuple session.orderedNames)
  for_ (Set.toUnfoldable res.proven :: Array String) \name ->
    case Map.lookup name loaded of
      Just entry -> do
        publishOwnerImplHashes live name entry.meta.implHashes
        publishOwnerIfaceHash live name entry.meta.interfaceHash
        Bin.recordHit live name
      Nothing -> pure unit
  pure
    { live
    , implMemo
    , loaded
    , restoredHeaders: res.headers
    , candidates: res.candidates
    , schedulingHints: res.hints
    , provenHits: res.proven
    }
  where
  implHashMap hs = Map.fromFoldable (map (\h -> Tuple h.ident h.hash) hs)

canProvePrefix
  :: NativeSession
  -> Set String
  -> Map String (Map String String)
  -> Map String LoadedEntry
  -> Int
  -> CachedMeta
  -> Boolean
canProvePrefix session proven implMaps loaded idx meta =
  all checkImpl meta.readImpls
    && all checkDir meta.readDirectives
    && all checkIface meta.depIfaces
  where
  isEarlier owner = maybe false (_ < idx) (Map.lookup owner session.indexByName)
  checkImpl ri
    | isEarlier ri.owner =
        Set.member ri.owner proven
          && (fromMaybe "" (Map.lookup ri.owner implMaps >>= Map.lookup ri.ident) == ri.expectedHash)
    | otherwise = ri.expectedHash == ""
  checkDir rd
    | isEarlier rd.owner = Set.member rd.owner proven
    | otherwise =
        let ref = EvalExtern (Qualified (Just (ModuleName rd.owner)) (Ident rd.ident))
        in Semantics.lookupDirective ref session.baseDirectives == rd.expected
  checkIface di
    | isEarlier di.owner =
        Set.member di.owner proven
          && (map (\e -> e.meta.interfaceHash) (Map.lookup di.owner loaded) == Just di.expectedHash)
    | otherwise = di.expectedHash == ""

candidateOwners :: CachedMeta -> Array String
candidateOwners meta =
  Array.nub $ map _.owner meta.readImpls <> map _.owner meta.readDirectives <> map _.owner meta.depIfaces

firstPromoteMissReason
  :: NativeSession
  -> String
  -> Map String LoadedEntry
  -> PreloadedBuild
  -> Maybe String
firstPromoteMissReason session globalLayoutHash rawLoaded preloaded =
  Array.findMap check (Array.mapWithIndex Tuple session.orderedNames)
  where
  proven = preloaded.provenHits
  implMaps = Map.fromFoldable $ Array.mapMaybe (\n ->
    map (\e -> Tuple n (Map.fromFoldable (map (\h -> Tuple h.ident h.hash) e.meta.implHashes))) (Map.lookup n preloaded.loaded)
  ) (Set.toUnfoldable proven :: Array String)
  check (Tuple idx name)
    | Set.member name proven = Nothing
    | otherwise = case Map.lookup name rawLoaded of
        Nothing -> Just (name <> ":not-cached")
        Just e
          | e.meta.globalLayoutHash /= globalLayoutHash -> Just (name <> ":layout-mismatch")
          | otherwise ->
              let
                isEarlier owner = maybe false (_ < idx) (Map.lookup owner session.indexByName)
                badImpl = Array.find (\ri ->
                  if isEarlier ri.owner then
                    not (Set.member ri.owner proven)
                      || fromMaybe "" (Map.lookup ri.owner implMaps >>= Map.lookup ri.ident) /= ri.expectedHash
                  else ri.expectedHash /= ""
                ) e.meta.readImpls
                badDir = Array.find (\rd ->
                  if isEarlier rd.owner then not (Set.member rd.owner proven)
                  else
                    let ref = EvalExtern (Qualified (Just (ModuleName rd.owner)) (Ident rd.ident))
                    in Semantics.lookupDirective ref session.baseDirectives /= rd.expected
                ) e.meta.readDirectives
                badIface = Array.find (\di ->
                  if isEarlier di.owner then
                    not (Set.member di.owner proven)
                      || map (\oe -> oe.meta.interfaceHash) (Map.lookup di.owner preloaded.loaded) /= Just di.expectedHash
                  else di.expectedHash /= ""
                ) e.meta.depIfaces
              in case badImpl, badDir, badIface of
                Just ri, _, _ -> Just (name <> ":impl(" <> ri.owner <> "." <> ri.ident <> ")")
                _, Just rd, _ -> Just (name <> ":dir(" <> rd.owner <> "." <> rd.ident <> ")")
                _, _, Just di -> Just (name <> ":iface(" <> di.owner <> ")")
                _, _, _ -> Just (name <> ":unknown")

publishOwnerImplHashes :: Bin.LiveState -> String -> Array ImplHash -> Effect Unit
publishOwnerImplHashes live owner hashes =
  Bin.setOwnerImplHashes live owner (map _.ident hashes) (map _.hash hashes)

publishOwnerIfaceHash :: Bin.LiveState -> String -> String -> Effect Unit
publishOwnerIfaceHash live owner hash =
  Bin.setOwnerIfaceHash live owner hash

validateCandidate
  :: NativeSession
  -> PreloadedBuild
  -> Int
  -> ModuleName
  -> Observation.View
  -> Effect (Maybe BackendModule)
validateCandidate session preloaded curIdx modName view =
  case Map.lookup (unwrap modName) preloaded.candidates of
    Nothing -> pure Nothing
    Just entry -> do
      let
        name = entry.name
        meta = entry.meta
        isEarlier owner = maybe false (_ < curIdx) (Map.lookup owner session.indexByName)
      awaitUnavailable view (Array.filter isEarlier (candidateOwners meta))
      waiting <- view.pending
      if waiting then pure (Just (emptyHeaderModule modName meta.directives))
      else do
        matched <- verifyMetaReads preloaded.live view isEarlier meta
        waitingAfter <- view.pending
        if waitingAfter then pure (Just (emptyHeaderModule modName meta.directives))
        else if matched then do
          publishOwnerImplHashes preloaded.live name meta.implHashes
          publishOwnerIfaceHash preloaded.live name meta.interfaceHash
          Bin.recordHit preloaded.live name
          pure (Just (emptyHeaderModule modName meta.directives))
        else pure Nothing

awaitUnavailable :: Observation.View -> Array String -> Effect Unit
awaitUnavailable view owners = do
  touchRef <- Ref.new 0
  for_ owners \owner ->
    unless (view.availableOwner owner) do
      let found = isJust (view.directive (Qualified (Just (ModuleName owner)) (Ident "")))
      Ref.modify_ (\c -> c + if found then 1 else 2) touchRef

verifyMetaReads
  :: Bin.LiveState -> Observation.View -> (String -> Boolean) -> CachedMeta -> Effect Boolean
verifyMetaReads live view isEarlier meta = do
  implsOk <- foldM checkImpl true meta.readImpls
  if not implsOk || not (all checkDir meta.readDirectives) then pure false
  else foldM checkIface true meta.depIfaces
  where
  checkImpl false _ = pure false
  checkImpl true ri
    | isEarlier ri.owner = (_ == ri.expectedHash) <$> Bin.lookupImplHash live ri.owner ri.ident
    | otherwise = pure (ri.expectedHash == "")
  checkDir rd =
    view.directive (Qualified (Just (ModuleName rd.owner)) (Ident rd.ident)) == rd.expected
  checkIface false _ = pure false
  checkIface true di
    | isEarlier di.owner = (_ == di.expectedHash) <$> Bin.lookupIfaceHash live di.owner
    | otherwise = pure (di.expectedHash == "")

loadCachedImpls :: NativeSession -> PreloadedBuild -> String -> Effect BackendImplementations
loadCachedImpls session preloaded ownerName =
  Bin.getOrLoad preloaded.implMemo ownerName \_ -> case Map.lookup ownerName preloaded.loaded of
    Nothing -> throwException (error (cacheCorruptMarker <> ": missing owner " <> ownerName))
    Just entry -> do
      bytes <- Bin.loadCacheImpl session.directory entry.selfKey ownerName
      decodeImpls bytes >>= case _ of
        Just impls -> pure impls
        Nothing -> do
          Bin.removeCacheFile session.directory entry.selfKey
          throwException (error (cacheCorruptMarker <> ": corrupt impl section for " <> ownerName))

loadCachedRustOrFail :: NativeSession -> LoadedEntry -> Effect CachedRust
loadCachedRustOrFail session entry = do
  bytes <- Bin.loadCacheCode session.directory entry.selfKey entry.name
  decodeRust bytes >>= case _ of
    Just rust -> pure rust
    Nothing -> do
      Bin.removeCacheFile session.directory entry.selfKey
      throwException (error (cacheCorruptMarker <> ": corrupt code section for " <> entry.name))

storeFreshModules
  :: Int
  -> NativeSession
  -> Bin.LiveState
  -> Boolean
  -> Array FreshSaveInput
  -> Effect Int
storeFreshModules jobs session live alreadyHashed fresh =
  _.stored <$> storeFreshModulesWithMeta jobs session live alreadyHashed fresh

storeFreshModulesWithMeta
  :: Int
  -> NativeSession
  -> Bin.LiveState
  -> Boolean
  -> Array FreshSaveInput
  -> Effect { stored :: Int, savedMetas :: Array SavedMetaRecord }
storeFreshModulesWithMeta jobs session live alreadyHashed fresh = do
  implHashMap <-
    if alreadyHashed then pure Map.empty
    else do
      pairs <- Parallel.parMapEffect jobs (\item -> Tuple item.name <$> hashImplementations item.backend.implementations) fresh
      foreachE pairs \(Tuple name hashes) ->
        Bin.setOwnerImplHashes live name (map _.ident hashes) (map _.hash hashes)
      pure (Map.fromFoldable pairs)
  foreachE fresh \item ->
    Bin.setOwnerIfaceHash live item.name item.meta.interfaceHash
  Bin.freezeLiveState live
  results <- Parallel.parMapEffect jobs (saveOne implHashMap) fresh
  let savedMetas = Array.catMaybes results
  pure { stored: Array.length savedMetas, savedMetas }
  where
  saveOne implHashMap item = case Map.lookup item.name session.selfKeys of
    Nothing -> pure Nothing
    Just selfKey -> do
      hashes <- case Map.lookup item.name implHashMap of
        Just hs -> pure hs
        Nothing -> hashImplementations item.backend.implementations
      mbReadImpls <- case item.reads of
        Nothing -> pure (Just [])
        Just reads -> collectReadImpls live reads.implementations
      depIfaces <- collectDepIfaces live item.depOwners
      case mbReadImpls of
        Nothing -> pure Nothing
        Just readImpls -> do
          let
            readDirectives = case item.reads of
              Nothing -> []
              Just reads -> Array.mapMaybe (\(Tuple (Qualified mbMod (Ident ident)) expected) ->
                map (\(ModuleName owner) -> { owner, ident, expected }) mbMod
              ) (Map.toUnfoldable reads.directives :: Array _)
            finalMeta = item.meta
              { implHashes = hashes
              , readImpls = readImpls
              , readDirectives = readDirectives
              , depIfaces = depIfaces
              }
          metaBytes <- encodeMeta finalMeta
          codeBytes <- encodeRust item.rust
          implBytes <- encodeImpls item.backend.implementations
          ok <- Bin.saveCacheFile session.directory selfKey item.name metaBytes codeBytes implBytes
          pure (if ok then Just { selfKey, name: item.name, meta: finalMeta } else Nothing)

refreshWarmMeta
  :: NativeSession
  -> Map String WarmMetaEntry
  -> Array SavedMetaRecord
  -> Array LoadedEntry
  -> Effect (Map String WarmMetaEntry)
refreshWarmMeta session prevWarm savedMetas reemitted = do
  threshold <- Grouping.readGroupThreshold
  savedGroups <-
    if Array.length session.orderedNames > threshold then Grouping.loadSavedGroupMap session.outDir
    else pure Map.empty
  let
    toStatRecs =
      map (\r -> { selfKey: r.selfKey, name: r.name, meta: r.meta }) savedMetas
        <> map (\e -> { selfKey: e.selfKey, name: e.name, meta: e.meta }) reemitted
    withPaths = map (\r -> { rec: r, paths: diskPathsFor savedGroups session.outDir r.name r.meta.libRsSha }) toStatRecs
    pathsToStat = Array.concatMap (\x ->
      if x.paths.pruned then []
      else (if x.paths.rsPath /= "" then [ x.paths.rsPath ] else [])
        <> (if x.paths.tomlPath /= "" then [ x.paths.tomlPath ] else [])
    ) withPaths
  statItems <- if Array.null pathsToStat then pure [] else Host.statFilesPar pathsToStat
  let
    statMap = Map.fromFoldable $ map (\s ->
      Tuple s.path (if s.exists then show s.size <> ":" <> s.mtimeNs else "")
    ) statItems
    freshEntries = Map.fromFoldable $ map (\x ->
      Tuple x.rec.selfKey
        { meta: x.rec.meta
        , rsPath: x.paths.rsPath
        , rsStamp: if x.paths.rsPath == "" then "" else fromMaybe "" (Map.lookup x.paths.rsPath statMap)
        , tomlPath: x.paths.tomlPath
        , tomlStamp: if x.paths.tomlPath == "" then "" else fromMaybe "" (Map.lookup x.paths.tomlPath statMap)
        }
    ) withPaths
    liveKeys = Set.fromFoldable (Array.fromFoldable (Map.values session.selfKeys))
    keptPrev = Map.filterKeys (\k -> Set.member k liveKeys) prevWarm
  pure (Map.union freshEntries keptPrev)

collectReadImpls
  :: Bin.LiveState
  -> Map (Qualified Ident) Boolean
  -> Effect (Maybe (Array { owner :: String, ident :: String, expectedHash :: String }))
collectReadImpls live readsMap =
  go (Map.toUnfoldable readsMap :: Array _) 0 Nil
  where
  go entries i acc = case Array.index entries i of
    Nothing -> pure (Just (Array.reverse (Array.fromFoldable acc)))
    Just (Tuple (Qualified mbMod (Ident ident)) found) -> case mbMod of
      Nothing -> go entries (i + 1) acc
      Just (ModuleName owner) ->
        if not found then
          go entries (i + 1) (Cons { owner, ident, expectedHash: "" } acc)
        else do
          h <- Bin.lookupImplHash live owner ident
          if h == "" then pure Nothing
          else go entries (i + 1) (Cons { owner, ident, expectedHash: h } acc)

collectDepIfaces :: Bin.LiveState -> Array String -> Effect (Array { owner :: String, expectedHash :: String })
collectDepIfaces live owners = go 0 Nil
  where
  uniq = Array.sort (Array.nub owners)
  n = Array.length uniq
  go i acc
    | i >= n = pure (Array.reverse (Array.fromFoldable acc))
    | otherwise = case Array.index uniq i of
        Nothing -> go (i + 1) acc
        Just owner -> do
          h <- Bin.lookupIfaceHash live owner
          go (i + 1) (Cons { owner, expectedHash: h } acc)

loadGlobalState :: NativeSession -> Effect (Maybe GlobalCacheState)
loadGlobalState session = do
  bytes <- Bin.readBinFile (session.directory <> "/global-state.bin")
  decodeGlobalState bytes >>= case _ of
    Just st | st.contextKey == session.contextKey -> pure (Just st)
    _ -> pure Nothing

loadGlobalStateWithWarm :: NativeSession -> Maybe GlobalCacheState -> Effect (Maybe GlobalCacheState)
loadGlobalStateWithWarm session = case _ of
  Just st | st.contextKey == session.contextKey -> pure (Just st)
  _ -> loadGlobalState session

saveGlobalState :: NativeSession -> GlobalCacheState -> Effect Boolean
saveGlobalState session st = do
  bytes <- encodeGlobalState st
  Bin.writeBinFileAtomic (session.directory <> "/global-state.bin") bytes
