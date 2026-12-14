-- | Acyclic DAG crate grouping for large Rust workspaces.
-- | Partitions PureScript modules into shallow level-banded, weakly-connected
-- | crate groups while keeping the entrypoint module isolated as a leaf crate.
module Purust.Workspace.Grouping
  ( GroupNode
  , GroupPlan
  , defaultGroupThreshold
  , readGroupThreshold
  , groupsFilePath
  , loadSavedGroupMap
  , saveGroupMap
  , partitionWorkspaceGroups
  , partitionWorkspaceGroupsFor
  , computeOrReuseGroupPlan
  , parseCargoDepMap
  , mergeGroupCargoDeps
  , wrapGroupedModuleSource
  , emitGroupLibRs
  , crateRefFor
  , reachableModules
  ) where

import Prelude

import Data.Array as Array
import Data.Foldable (foldl)
import Data.FunctorWithIndex (mapWithIndex)
import Data.Int as Int
import Data.List (List(..))
import Data.List as List
import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe, maybe)
import Data.Set (Set)
import Data.Set as Set
import Data.String as String
import Data.String.Pattern (Pattern(..), Replacement(..))
import Data.Tuple (Tuple(..))
import Effect (Effect)
import Node.Encoding (Encoding(..))
import Node.FS.Sync as FS
import Node.Process as Process
import Purust.Dependencies as Dependencies

type GroupNode =
  { deps :: Array String
  , codeSize :: Int
  , cargo :: String
  , needsFancyRegex :: Boolean
  , needsTokio :: Boolean
  }

type GroupPlan =
  { modToGroup :: Map String String
  , groupMembers :: Map String (Array String)
  , groupOrder :: Array String
  , repartitioned :: Boolean
  }

-- Default module count above which Cargo crates are grouped (matches the
-- large-workspace threshold in `Purust.Workspace`).
defaultGroupThreshold :: Int
defaultGroupThreshold = 512

type BandBudgets =
  { bandBytes :: Int
  , shardBytes :: Int
  , maxCompBytes :: Int
  , soloModBytes :: Int
  , soloLevelBytes :: Int
  }

-- Compute tier-stratified star-splitting budgets:
-- - In `--dev` (`opt-level = 0`), single-threaded rustc frontend dominates, so
--   smaller crates maximize multi-core frontend parallelism.
-- - In Release (`opt-level = 3`), LLVM codegen parallelizes across CGUs, so
--   shallower foundation bands reduce serial rmeta hops while `soloModBytes`
--   keeps heavy individual hub modules isolated.
budgetsForTotalBytes :: Boolean -> Int -> BandBudgets
budgetsForTotalBytes devMode totalBytes =
  let
    baseRef = 22 * 1024 * 1024
    rawPct = if totalBytes <= baseRef then 100 else (totalBytes / 1024) * 100 / (baseRef / 1024)
    pct = min 220 (max 100 rawPct)
    scale kb = (kb * pct / 100) * 1024
    scaleCap capKb kb = min (capKb * 1024) (scale kb)
  in
    if devMode then
      { bandBytes: scaleCap 2200 1800
      , shardBytes: scaleCap 360 320
      , maxCompBytes: scaleCap 900 800
      , soloModBytes: scaleCap 400 350
      , soloLevelBytes: scaleCap 1200 1000
      }
    else
      { bandBytes: scale 4200
      , shardBytes: scaleCap 1100 600
      , maxCompBytes: scaleCap 3400 1800
      , soloModBytes: scaleCap 700 400
      , soloLevelBytes: scaleCap 3400 1800
      }

readGroupThreshold :: Effect Int
readGroupThreshold =
  Process.lookupEnv "PURUST_GROUP_THRESHOLD" <#> case _ of
    Just raw -> case Int.fromString (String.trim raw) of
      Just n | n >= 0 -> n
      _ -> defaultGroupThreshold
    Nothing -> defaultGroupThreshold

groupsFilePath :: String -> String
groupsFilePath outDir = outDir <> "/.purust-groups.tsv"

loadSavedGroupMap :: String -> Effect (Map String String)
loadSavedGroupMap outDir = do
  let path = groupsFilePath outDir
  exists <- FS.exists path
  if not exists then pure Map.empty
  else do
    raw <- FS.readTextFile UTF8 path
    pure $ Map.fromFoldable $ Array.mapMaybe parseLine (String.split (Pattern "\n") raw)
  where
  parseLine line =
    case String.split (Pattern "\t") (String.trim line) of
      [ modKey, grp ] | modKey /= "" && grp /= "" -> Just (Tuple modKey grp)
      _ -> Nothing

saveGroupMap :: String -> Map String String -> Effect Unit
saveGroupMap outDir modToGroup = do
  let
    rows = map (\(Tuple k g) -> k <> "\t" <> g) (Map.toUnfoldable modToGroup :: Array (Tuple String String))
    body = String.joinWith "\n" rows <> "\n"
    path = groupsFilePath outDir
  exists <- FS.exists path
  if exists then do
    prev <- FS.readTextFile UTF8 path
    when (prev /= body) (FS.writeTextFile UTF8 path body)
  else
    FS.writeTextFile UTF8 path body

-- | Compute the set of modules reachable from the given root module keys via
-- | `deps`, excluding unreachable modules from grouped Cargo crates.
reachableModules :: Array String -> Map String GroupNode -> Set String
reachableModules roots nodes =
  let
    validRoots = Array.filter (\r -> Map.member r nodes) roots
    initVisited = Set.fromFoldable validRoots
  in bfs initVisited (List.fromFoldable validRoots)
  where
  bfs visited Nil = visited
  bfs visited (Cons u rest) =
    let
      ds = maybe [] _.deps (Map.lookup u nodes)
      step st d =
        if not (Map.member d nodes) || Set.member d st.visited then st
        else { visited: Set.insert d st.visited, queue: Cons d st.queue }
      next = foldl step { visited, queue: rest } ds
    in bfs next.visited next.queue

-- | Load an existing `.purust-groups.tsv` when still valid for the current
-- | module set, acyclicity, and Cargo dependency compatibility; otherwise
-- | compute and persist a fresh partition.
computeOrReuseGroupPlan
  :: Boolean
  -> String
  -> String
  -> Map String GroupNode
  -> Effect GroupPlan
computeOrReuseGroupPlan devMode outDir mainKey nodes = do
  saved <- loadSavedGroupMap outDir
  if isValidSavedPlan mainKey nodes saved then do
    let plan = buildPlanFromMap mainKey saved false
    pure plan
  else do
    let fresh = partitionWorkspaceGroupsFor devMode mainKey nodes
    saveGroupMap outDir fresh.modToGroup
    pure fresh

-- | Pure Tier-Stratified Band-Component Star-Splitting DAG partitioner.
-- | Keeps `mainKey` in its own solo leaf crate `Purs_<mainKey>` so edits to the
-- | entry module recompile only one crate, stratifies modules by reverse-reach
-- | fanout tier (guaranteed acyclic because reverse reachability strictly
-- | increases along every dependency edge), and partitions each tier into
-- | shallow, parallel-friendly crates `purs_g000`, `purs_g001`, ...
partitionWorkspaceGroups :: String -> Map String GroupNode -> GroupPlan
partitionWorkspaceGroups = partitionWorkspaceGroupsFor false

partitionWorkspaceGroupsFor :: Boolean -> String -> Map String GroupNode -> GroupPlan
partitionWorkspaceGroupsFor devMode mainKey nodes =
  let
    otherKeys = Array.filter (_ /= mainKey) (Array.fromFoldable (Map.keys nodes))
    totalMods = max 1 (Map.size nodes)
    budgets = budgetsForTotalBytes devMode (sumSizes nodes otherKeys)
    rreach = computeReverseReach nodes
    tierOf m = moduleFanoutTier totalMods (fromMaybe 0 (Map.lookup m rreach))
    tierGroups t =
      let
        tKeys = Array.filter (\m -> tierOf m == t) otherKeys
      in
        if Array.null tKeys then []
        else
          let
            levels = computeLevels nodes tKeys
            byLevel = foldl (\acc m ->
              let lvl = fromMaybe 1 (Map.lookup m levels)
              in Map.alter (Just <<< maybe [ m ] (\xs -> Array.snoc xs m)) lvl acc
            ) Map.empty tKeys
            initialBands = formInitialBands budgets nodes (Map.toUnfoldable byLevel :: Array (Tuple Int (Array String)))
          in Array.concatMap (processBand budgets nodes levels) initialBands
    rawGroups = Array.concatMap tierGroups [ 2, 1, 0 ]
    groupPairs = Array.mapWithIndex (\i grp -> Tuple (formatGroupName i) (Array.sort grp)) rawGroups
    soloName = "Purs_" <> mainKey
    hasMain = Map.member mainKey nodes
    modToGroup0 = foldl (\acc (Tuple gname ms) ->
      foldl (\a m -> Map.insert m gname a) acc ms
    ) Map.empty groupPairs
    modToGroup = if hasMain then Map.insert mainKey soloName modToGroup0 else modToGroup0
  in
    buildPlanFromMap mainKey modToGroup true

buildPlanFromMap :: String -> Map String String -> Boolean -> GroupPlan
buildPlanFromMap mainKey modToGroup repartitioned =
  let
    soloName = "Purs_" <> mainKey
    grouped = foldl (\acc (Tuple m g) ->
      Map.alter (Just <<< maybe [ m ] (\xs -> Array.snoc xs m)) g acc
    ) Map.empty (Map.toUnfoldable modToGroup :: Array (Tuple String String))
    groupMembers = map Array.sort grouped
    allNames = Array.sort (Array.fromFoldable (Map.keys groupMembers))
    nonSolo = Array.filter (_ /= soloName) allNames
    groupOrder = if Map.member soloName groupMembers then Array.snoc nonSolo soloName else nonSolo
  in
    { modToGroup
    , groupMembers
    , groupOrder
    , repartitioned
    }

isValidSavedPlan :: String -> Map String GroupNode -> Map String String -> Boolean
isValidSavedPlan mainKey nodes saved =
  not (Map.isEmpty saved)
    && Map.size saved == Map.size nodes
    && allMapped
    && mainIsSolo
    && cargoCompatible
    && isAcyclicGroups nodes saved
  where
  soloName = "Purs_" <> mainKey
  nodeKeys = Array.fromFoldable (Map.keys nodes)
  allMapped = Array.all (\k -> Map.member k saved) nodeKeys
  mainIsSolo =
    if Map.member mainKey nodes then
      Map.lookup mainKey saved == Just soloName
        && Array.all (\(Tuple m g) -> g /= soloName || m == mainKey) (Map.toUnfoldable saved :: Array (Tuple String String))
    else true
  byGroup = foldl (\acc (Tuple m g) ->
    Map.alter (Just <<< maybe [ m ] (\xs -> Array.snoc xs m)) g acc
  ) Map.empty (Map.toUnfoldable saved :: Array (Tuple String String))
  cargoCompatible = Array.all (groupCargoCompatible nodes) (Array.fromFoldable (Map.values byGroup))

isAcyclicGroups :: Map String GroupNode -> Map String String -> Boolean
isAcyclicGroups nodes modToGroup =
  let
    groups = Array.nub (Array.fromFoldable (Map.values modToGroup))
    edges = foldl (\acc (Tuple m node) ->
      case Map.lookup m modToGroup of
        Nothing -> acc
        Just mg -> foldl (\a d ->
          case Map.lookup d modToGroup of
            Just dg | dg /= mg ->
              Map.alter (Just <<< maybe (Set.singleton dg) (Set.insert dg)) mg a
            _ -> a
        ) acc node.deps
    ) (Map.fromFoldable (map (\g -> Tuple g Set.empty) groups)) (Map.toUnfoldable nodes :: Array (Tuple String GroupNode))
    rdeps = foldl (\acc (Tuple u ds) ->
      foldl (\a d -> Map.alter (Just <<< maybe [ u ] (\xs -> Array.snoc xs u)) d a) acc (Set.toUnfoldable ds :: Array String)
    ) Map.empty (Map.toUnfoldable edges :: Array (Tuple String (Set String)))
    indeg0 = map Set.size edges
    ready0 = List.fromFoldable (Array.filter (\g -> fromMaybe 0 (Map.lookup g indeg0) == 0) groups)
    visited = kahn rdeps indeg0 ready0 0
  in visited == Array.length groups
  where
  kahn _ _ Nil count = count
  kahn rdeps indeg (Cons u rest) count =
    let
      nexts = fromMaybe [] (Map.lookup u rdeps)
      step acc v =
        let d = fromMaybe 0 (Map.lookup v acc.indeg) - 1
            indeg' = Map.insert v d acc.indeg
            queue' = if d == 0 then Cons v acc.queue else acc.queue
        in { indeg: indeg', queue: queue' }
      after = foldl step { indeg, queue: rest } nexts
    in kahn rdeps after.indeg after.queue (count + 1)

computeLevels :: Map String GroupNode -> Array String -> Map String Int
computeLevels nodes keys =
  let
    keySet = Set.fromFoldable keys
    step acc k = (go Set.empty acc k).memo
    go visiting memo k =
      case Map.lookup k memo of
        Just lvl -> { lvl, memo }
        Nothing ->
          if Set.member k visiting then { lvl: 1, memo }
          else
            let
              visiting' = Set.insert k visiting
              deps = maybe [] (\n -> Array.filter (\d -> Set.member d keySet && d /= k) n.deps) (Map.lookup k nodes)
              res = foldl (\st d ->
                let r = go visiting' st.memo d
                in { maxD: max st.maxD r.lvl, memo: r.memo }
              ) { maxD: 0, memo } deps
              myLvl = res.maxD + 1
            in { lvl: myLvl, memo: Map.insert k myLvl res.memo }
  in foldl step Map.empty keys

computeReverseReach :: Map String GroupNode -> Map String Int
computeReverseReach nodes =
  let
    emptyGraph = map (\_ -> Set.empty) nodes
    rdeps = foldl (\acc (Tuple m node) ->
      foldl (\a d ->
        if d == m || not (Map.member d nodes) then a
        else Map.alter (Just <<< maybe (Set.singleton m) (Set.insert m)) d a
      ) acc node.deps
    ) emptyGraph (Map.toUnfoldable nodes :: Array (Tuple String GroupNode))
    closed = Dependencies.transitiveImports rdeps
  in mapWithIndex (\k s -> Set.size (Set.delete k s)) closed

formInitialBands :: BandBudgets -> Map String GroupNode -> Array (Tuple Int (Array String)) -> Array (Array String)
formInitialBands budgets nodes levelEntries =
  let
    hasHeavySolo ms = Array.any (\m -> maybe 0 _.codeSize (Map.lookup m nodes) >= budgets.soloModBytes) ms
    step acc (Tuple _ ms) =
      let sz = sumSizes nodes ms
      in
        if sz >= budgets.soloLevelBytes || hasHeavySolo ms then
          let bands' = if Array.null acc.cur then acc.bands else Array.snoc acc.bands acc.cur
          in { bands: Array.snoc bands' ms, cur: [], curSz: 0 }
        else if not (Array.null acc.cur) && acc.curSz + sz > budgets.bandBytes then
          { bands: Array.snoc acc.bands acc.cur, cur: ms, curSz: sz }
        else
          { bands: acc.bands, cur: acc.cur <> ms, curSz: acc.curSz + sz }
    done = foldl step { bands: [], cur: [], curSz: 0 } levelEntries
  in if Array.null done.cur then done.bands else Array.snoc done.bands done.cur

processBand :: BandBudgets -> Map String GroupNode -> Map String Int -> Array String -> Array (Array String)
processBand budgets nodes levels band =
  let
    comps = connectedComponents nodes band
    hasGiantMultiLevel = Array.any (\c -> sumSizes nodes c > budgets.maxCompBytes && distinctLevelCount levels c > 1) comps
  in
    if hasGiantMultiLevel then
      let
        lvls = Array.sort (Array.nub (map (\m -> fromMaybe 1 (Map.lookup m levels)) band))
        cut = chooseBestLevelCut nodes levels band lvls
        loSet = Set.fromFoldable (Array.take cut lvls)
        lo = Array.filter (\m -> Set.member (fromMaybe 1 (Map.lookup m levels)) loSet) band
        hi = Array.filter (\m -> not (Set.member (fromMaybe 1 (Map.lookup m levels)) loSet)) band
      in
        if Array.null lo || Array.null hi then packComponents budgets nodes comps
        else processBand budgets nodes levels lo <> processBand budgets nodes levels hi
    else
      packComponents budgets nodes comps

chooseBestLevelCut :: Map String GroupNode -> Map String Int -> Array String -> Array Int -> Int
chooseBestLevelCut nodes levels band lvls =
  let
    n = Array.length lvls
    candidates = Array.range 1 (n - 1)
    scoreCut k =
      let
        loSet = Set.fromFoldable (Array.take k lvls)
        lo = Array.filter (\m -> Set.member (fromMaybe 1 (Map.lookup m levels)) loSet) band
        hi = Array.filter (\m -> not (Set.member (fromMaybe 1 (Map.lookup m levels)) loSet)) band
        loCs = connectedComponents nodes lo
        hiCs = connectedComponents nodes hi
        maxComp = max (maxCompSize nodes loCs) (maxCompSize nodes hiCs)
        imbalance = absInt (sumSizes nodes lo - sumSizes nodes hi)
      in { k, maxComp, imbalance }
    pick best cand =
      if cand.maxComp < best.maxComp || (cand.maxComp == best.maxComp && cand.imbalance < best.imbalance) then cand
      else best
  in
    case Array.uncons (map scoreCut candidates) of
      Nothing -> 1
      Just { head, tail } -> (foldl pick head tail).k

moduleFanoutTier :: Int -> Int -> Int
moduleFanoutTier totalMods reach =
  if reach * 20 >= totalMods * 9 then 2
  else if reach * 20 >= totalMods * 3 then 1
  else 0

packComponents :: BandBudgets -> Map String GroupNode -> Array (Array String) -> Array (Array String)
packComponents budgets nodes comps =
  let
    sorted = Array.sortBy compareComp comps
    placeBin bins comp =
      let
        s = sumSizes nodes comp
        cDeps = combinedCargoMap nodes comp
        isSolo = s >= budgets.soloModBytes
      in
        if isSolo then Array.snoc bins { mods: comp, sz: s, cargo: cDeps, solo: true }
        else
          case Array.findIndex (\b -> not b.solo && b.sz + s <= budgets.shardBytes && cargoMapsCompatible b.cargo cDeps) bins of
            Just idx ->
              fromMaybe bins (Array.modifyAt idx (\b -> { mods: b.mods <> comp, sz: b.sz + s, cargo: Map.union b.cargo cDeps, solo: false }) bins)
            Nothing ->
              Array.snoc bins { mods: comp, sz: s, cargo: cDeps, solo: false }
    packed = foldl placeBin [] sorted
  -- Schedule largest crates first within each parallel band (LPT order) so Cargo
  -- starts heavy compilation units immediately rather than trailing at the end.
  in map _.mods (Array.sortBy (\a b -> compare (negate a.sz) (negate b.sz)) packed)
  where
  compKey c =
    let rep = fromMaybe "" (Array.head (Array.sort c))
    in { negSz: negate (sumSizes nodes c), rep }
  compareComp a b =
    let ka = compKey a
        kb = compKey b
    in case compare ka.negSz kb.negSz of
      EQ -> compare ka.rep kb.rep
      ord -> ord

connectedComponents :: Map String GroupNode -> Array String -> Array (Array String)
connectedComponents nodes ms =
  let
    mset = Set.fromFoldable ms
    addEdge acc u v = Map.alter (Just <<< maybe [ v ] (\xs -> Array.snoc xs v)) u acc
    adj = foldl (\acc m ->
      let ds = maybe [] (\n -> Array.filter (\d -> Set.member d mset && d /= m) n.deps) (Map.lookup m nodes)
      in foldl (\a d -> addEdge (addEdge a m d) d m) acc ds
    ) Map.empty ms
    step acc m =
      if Set.member m acc.seen then acc
      else
        let r = bfs adj (Set.insert m acc.seen) (Cons m Nil) []
        in { seen: r.seen, comps: Array.snoc acc.comps r.comp }
  in (foldl step { seen: Set.empty, comps: [] } ms).comps
  where
  bfs _ seen Nil comp = { seen, comp }
  bfs adj seen (Cons u rest) comp =
    let
      nbrs = fromMaybe [] (Map.lookup u adj)
      step st w =
        if Set.member w st.seen then st
        else { seen: Set.insert w st.seen, queue: Cons w st.queue }
      after = foldl step { seen, queue: rest } nbrs
    in bfs adj after.seen after.queue (Array.snoc comp u)

sumSizes :: Map String GroupNode -> Array String -> Int
sumSizes nodes = foldl (\acc m -> acc + maybe 0 _.codeSize (Map.lookup m nodes)) 0

maxCompSize :: Map String GroupNode -> Array (Array String) -> Int
maxCompSize nodes = foldl (\acc c -> max acc (sumSizes nodes c)) 0

distinctLevelCount :: Map String Int -> Array String -> Int
distinctLevelCount levels ms = Set.size (Set.fromFoldable (map (\m -> fromMaybe 1 (Map.lookup m levels)) ms))

absInt :: Int -> Int
absInt n = if n < 0 then negate n else n

formatGroupName :: Int -> String
formatGroupName i =
  let s = show i
      pad = if i < 10 then "00" else if i < 100 then "0" else ""
  in "purs_g" <> pad <> s

-- | Parse single-line `crate-name = ...` Cargo dependency entries keyed by
-- | normalized crate name (`_` normalized to `-`).
parseCargoDepMap :: String -> Map String String
parseCargoDepMap raw =
  foldl addLine Map.empty (String.split (Pattern "\n") raw)
  where
  addLine acc line =
    let trimmed = String.trim line
    in
      if trimmed == "" || String.take 1 trimmed == "#" then acc
      else case String.indexOf (Pattern "=") trimmed of
        Nothing -> acc
        Just idx ->
          let key = String.replaceAll (Pattern "_") (Replacement "-") (String.trim (String.take idx trimmed))
          in if key == "" then acc else Map.insert key trimmed acc

combinedCargoMap :: Map String GroupNode -> Array String -> Map String String
combinedCargoMap nodes =
  foldl (\acc m -> case Map.lookup m nodes of
    Nothing -> acc
    Just n -> Map.union acc (parseCargoDepMap n.cargo)
  ) Map.empty

cargoMapsCompatible :: Map String String -> Map String String -> Boolean
cargoMapsCompatible a b =
  Array.all (\(Tuple k v) -> case Map.lookup k a of
    Nothing -> true
    Just existing -> existing == v
  ) (Map.toUnfoldable b :: Array (Tuple String String))

groupCargoCompatible :: Map String GroupNode -> Array String -> Boolean
groupCargoCompatible nodes ms =
  (foldl step { ok: true, seen: Map.empty } ms).ok
  where
  step st m
    | not st.ok = st
    | otherwise = case Map.lookup m nodes of
        Nothing -> st
        Just n ->
          let dm = parseCargoDepMap n.cargo
          in if cargoMapsCompatible st.seen dm then { ok: true, seen: Map.union st.seen dm }
             else { ok: false, seen: st.seen }

-- | Merge and deduplicate external Cargo dependencies across all modules in a
-- | group crate.
mergeGroupCargoDeps
  :: Boolean
  -> Array { modKey :: String, cargo :: String, needsFancyRegex :: Boolean, needsTokio :: Boolean }
  -> String
mergeGroupCargoDeps threaded items =
  let
    needsFancy = Array.any _.needsFancyRegex items
    needsRegexAuto = Array.any (\it -> it.modKey == "Data_String_Regex") items
    rawMap = foldl (\acc it -> Map.union acc (parseCargoDepMap it.cargo)) Map.empty items
    needsTokio = threaded && Array.any _.needsTokio items && not (Map.member "tokio" rawMap)
    withFancy = if needsFancy then Map.insert "fancy-regex" "fancy-regex = \"0.13\"" rawMap else rawMap
    withRegex = if needsRegexAuto then Map.insert "regex-automata" "regex-automata = { version = \"0.4\", default-features = false, features = [\"alloc\", \"syntax\", \"meta\", \"nfa\", \"dfa\", \"hybrid\"] }" withFancy else withFancy
    withTokio = if needsTokio then Map.insert "tokio" "tokio = { version = \"1.53.1\", features = [\"rt-multi-thread\", \"time\", \"sync\", \"macros\"] }" withRegex else withRegex
    lines = Array.fromFoldable (Map.values withTokio)
  in if Array.null lines then "" else String.joinWith "\n" lines <> "\n"

-- | Resolve how external crates (such as root `src/main.rs`) qualify a module.
crateRefFor :: Map String String -> String -> String
crateRefFor modToGroup modKey =
  case Map.lookup modKey modToGroup of
    Just g | g /= "Purs_" <> modKey -> g <> "::Purs_" <> modKey
    _ -> "Purs_" <> modKey

-- | Emit `purs_gXXX/src/lib.rs` declaring all member modules via `#[path]`.
emitGroupLibRs :: Array String -> String
emitGroupLibRs memberKeys =
  let
    header =
      [ "#![allow(warnings)]"
      , "#![recursion_limit = \"512\"]"
      , "pub use purust_core::*;"
      , "pub use perceus_ptr::PerceusPtr;"
      ]
    decls = Array.concatMap (\k ->
      [ "#[path = \"mods/Purs_" <> k <> ".rs\"]"
      , "pub mod Purs_" <> k <> ";"
      ]
    ) (Array.sort memberKeys)
  in String.joinWith "\n" (header <> decls) <> "\n"

-- | Wrap a generated PureScript module's Rust code so it compiles cleanly
-- | inside a grouped crate (or as a leaf crate depending on grouped crates)
-- | without regex-rewriting `Purs_*::` references in the body.
wrapGroupedModuleSource
  :: String
  -> String
  -> Boolean
  -> Array String
  -> Map String String
  -> String
  -> String
wrapGroupedModuleSource modKey myGroup isSubmod depKeys modToGroup rawSrc =
  let
    filteredLines = Array.filter keepLine (String.split (Pattern "\n") rawSrc)
    body0 = String.joinWith "\n" filteredLines
    body1 = if isSubmod then rewriteCrateOutsideFfi body0 else body0
    selfAlias = if isSubmod then [ "#[allow(unused_imports)] use self as Purs_" <> modKey <> ";" ] else []
    sortedDeps = Array.sort (Array.nub (Array.filter (_ /= modKey) depKeys))
    depAliasOf d =
      let prefix = case Map.lookup d modToGroup of
            Just dg | dg == myGroup -> "crate"
            Just dg | dg /= "Purs_" <> d -> dg
            _ -> "Purs_" <> d
      in if prefix == "Purs_" <> d then
           { modAlias: Nothing, globUse: "use Purs_" <> d <> "::*;" }
         else
           { modAlias: Just ("#[allow(unused_imports)] use " <> prefix <> "::Purs_" <> d <> ";")
           , globUse: "#[allow(unused_imports)] use " <> prefix <> "::Purs_" <> d <> "::*;"
           }
    depImports = map depAliasOf sortedDeps
    depModAliases = Array.mapMaybe _.modAlias depImports
    modAliases = selfAlias <> depModAliases
    headerLines = modAliases <> map _.globUse depImports
    headerBlock = if Array.null headerLines then "" else String.joinWith "\n" headerLines <> "\n"
    body2 =
      if String.contains (Pattern "use purust_core::*;\n") body1 then
        String.replace (Pattern "use purust_core::*;\n") (Replacement ("use purust_core::*;\n" <> headerBlock)) body1
      else
        headerBlock <> body1
    ffiSelfAlias = if isSubmod then [ "#[allow(unused_imports)] use super as Purs_" <> modKey <> ";" ] else []
    ffiAliases = ffiSelfAlias <> depModAliases
    ffiAliasBlock = if Array.null ffiAliases then "" else String.joinWith "\n" ffiAliases <> "\n"
    body3 =
      if ffiAliasBlock /= "" && String.contains (Pattern "mod __purust_ffi {\n") body2 then
        String.replace (Pattern "mod __purust_ffi {\n") (Replacement ("mod __purust_ffi {\n" <> ffiAliasBlock)) body2
      else body2
  in body3
  where
  keepLine l =
    let t = String.trim l
    in not ((isSubmod && String.take 3 t == "#![")
         || (String.indexOf (Pattern "use Purs_") t == Just 0 && String.contains (Pattern "::*;\x00") (t <> "\x00")))

-- Replace `crate::` with `self::` everywhere outside the verbatim user body of
-- `mod __purust_ffi { ... } // __purust_ffi_end`.
rewriteCrateOutsideFfi :: String -> String
rewriteCrateOutsideFfi src =
  let
    startMark = "mod __purust_ffi {\n"
    endMark = "\n} // __purust_ffi_end"
    rep = String.replaceAll (Pattern "crate::") (Replacement "self::")
  in case String.indexOf (Pattern startMark) src of
    Nothing -> rep src
    Just sIdx ->
      let
        before = String.take sIdx src
        rest = String.drop sIdx src
      in case String.indexOf (Pattern endMark) rest of
        Nothing -> rep before <> rest
        Just eIdx ->
          let
            ffiBlock = String.take eIdx rest
            after = String.drop eIdx rest
          in rep before <> ffiBlock <> rep after
