-- | Multi-threaded `Rc` -> `Arc` / Tokio source rewriting and automatic reachability-based `--threaded` detection.
module Purust.Threading
  ( threadedRust
  , threadedModuleRust
  , threadedPrelude
  , rustModules
  , directRustDeps
  , scanPurustCoreUsage
  , scanPurustCoreUsageRaw
  , parseCoreUsageTokens
  , CoreUsageFilter
  , FfiHelperRef
  , FfiExportSummary
  , FfiThreadingSummary
  , PrunedFfiResult
  , threadedRuntimeModules
  , threadedRuntimeModKeys
  , analyzeFfiSummary
  , pruneFfiForSingleThreaded
  , detectThreadedReason
  , detectThreadedReasonFromPrecomputed
  , ffiRequiresThreaded
  ) where

import Prelude

import Data.Array as Array
import Data.Foldable (foldl)
import Data.Map as Map
import Data.Maybe (Maybe(..))
import Data.Set as Set
import Data.String as String
import Data.String.Pattern (Pattern(..), Replacement(..))
import Data.Tuple (Tuple(..))

-- The Rust scanner preserves literals and comments, including user strings.
foreign import threadedRust :: String -> String
foreign import threadedModuleRust :: String -> Array String -> Boolean -> String -> String
foreign import threadedPrelude :: String -> String
foreign import rustModules :: String -> Array String
foreign import directRustDeps :: Array String -> String -> Array String
foreign import scanPurustCoreUsageRaw :: Array String -> Array String

type FfiHelperRef =
  { modKey :: String
  , sym :: String
  }

type FfiExportSummary =
  { name :: String
  , fullName :: String
  , threaded :: Boolean
  , crates :: Array String
  , helperRefs :: Array FfiHelperRef
  }

type FfiThreadingSummary =
  { canSplit :: Boolean
  , wholeThreaded :: Boolean
  , wholeCrates :: Array String
  , exports :: Array FfiExportSummary
  }

type PrunedFfiResult =
  { pruned :: Boolean
  , code :: String
  , omittedExports :: Array String
  }

foreign import analyzeFfiSummary :: String -> String -> FfiThreadingSummary
foreign import pruneFfiForSingleThreaded :: String -> String -> Array String -> PrunedFfiResult

type CoreUsageFilter =
  { structs :: Set.Set String
  , getMethods :: Set.Set String
  , borrowMethods :: Set.Set String
  , setMethods :: Set.Set String
  , materializeMethods :: Set.Set String
  , mutatedStructs :: Set.Set String
  , pruneUnused :: Boolean
  , arenaRecords :: Boolean
  }

scanPurustCoreUsage :: Array String -> CoreUsageFilter
scanPurustCoreUsage sources = parseCoreUsageTokens (scanPurustCoreUsageRaw sources)

parseCoreUsageTokens :: Array String -> CoreUsageFilter
parseCoreUsageTokens tokens =
  foldl addTag
    { structs: Set.empty
    , getMethods: Set.empty
    , borrowMethods: Set.empty
    , setMethods: Set.empty
    , materializeMethods: Set.empty
    , mutatedStructs: Set.empty
    , pruneUnused: true
    , arenaRecords: false
    }
    tokens
  where
  addTag acc tag =
    let body = String.drop 2 tag
    in case String.take 2 tag of
      "S:" -> acc { structs = Set.insert body acc.structs }
      "G:" -> acc { getMethods = Set.insert body acc.getMethods }
      "B:" -> acc { borrowMethods = Set.insert body acc.borrowMethods }
      "W:" -> acc { setMethods = Set.insert body acc.setMethods }
      "M:" -> acc { materializeMethods = Set.insert body acc.materializeMethods }
      "U:" -> acc { mutatedStructs = Set.insert body acc.mutatedStructs }
      _ -> acc

type ThreadingModuleInfo =
  { name :: String
  , imports :: Array String
  , ffiContent :: String
  }

-- Modules whose Rust runtime or FFI requires `Arc` / `Send + Sync` / Tokio.
threadedRuntimeModules :: Set.Set String
threadedRuntimeModules = Set.fromFoldable
  [ "Effect.Aff"
  , "Effect.Aff.Compat"
  , "Effect.Aff.AVar"
  , "Effect.AVar"
  , "Control.Promise"
  , "Node.FS.Aff"
  , "Node.FS.Async"
  , "Node.HTTP"
  , "Node.HTTP.Server"
  , "Node.HTTP.Client"
  , "Node.Net"
  , "Node.Net.Server"
  , "Node.Net.Socket"
  , "Node.Stream"
  , "Node.ChildProcess"
  , "Node.UnsafeChildProcess.Unsafe"
  , "Test.Spec.Discovery"
  ]

threadedRuntimeModKeys :: Array String
threadedRuntimeModKeys =
  map (String.replaceAll (Pattern ".") (Replacement "_")) (Set.toUnfoldable threadedRuntimeModules)

-- | Inspect modules reachable from `mainModule` and return the first trigger
-- | that requires `--threaded` (`Arc` + Tokio), or `Nothing` for pure sync code.
detectThreadedReason :: String -> Array ThreadingModuleInfo -> Maybe String
detectThreadedReason mainModule mods =
  detectThreadedReasonFromPrecomputed mainModule $
    map (\m ->
      { name: m.name
      , imports: m.imports
      , ffiReason: if ffiRequiresThreaded m.ffiContent then Just (m.name <> ".rs async FFI") else Nothing
      }) mods

detectThreadedReasonFromPrecomputed
  :: String
  -> Array { name :: String, imports :: Array String, ffiReason :: Maybe String }
  -> Maybe String
detectThreadedReasonFromPrecomputed mainModule mods =
  let
    byName = Map.fromFoldable (map (\m -> Tuple m.name m) mods)
    reachable =
      if Map.member mainModule byName then
        collectReachablePre byName (Set.singleton mainModule) [ mainModule ]
      else
        Set.fromFoldable (map _.name mods)
    ordered = Set.toUnfoldable reachable :: Array String
    byRuntimeMod = Array.find (\name -> Set.member name threadedRuntimeModules) ordered
  in
    case byRuntimeMod of
      Just m -> Just m
      Nothing ->
        Array.findMap (\name -> Map.lookup name byName >>= _.ffiReason) ordered

collectReachablePre
  :: Map.Map String { name :: String, imports :: Array String, ffiReason :: Maybe String }
  -> Set.Set String
  -> Array String
  -> Set.Set String
collectReachablePre byName visited queue = case Array.uncons queue of
  Nothing -> visited
  Just { head, tail } ->
    case Map.lookup head byName of
      Nothing -> collectReachablePre byName visited tail
      Just info ->
        let
          step acc dep =
            if Set.member dep acc.vis then acc
            else { vis: Set.insert dep acc.vis, q: Array.snoc acc.q dep }
          next = foldl step { vis: visited, q: tail } info.imports
        in
          collectReachablePre byName next.vis next.q

ffiRequiresThreaded :: String -> Boolean
ffiRequiresThreaded src
  | String.null src = false
  | otherwise =
      let
        codeLines = map stripLineComment (String.split (Pattern "\n") src)
      in
        Array.any (\line ->
          String.contains (Pattern "pub async fn ") line
            || String.contains (Pattern "purust_core::aff") line
            || String.contains (Pattern "CancelToken") line
            || String.contains (Pattern "tokio::") line
            || String.contains (Pattern "thread::spawn") line
            || String.contains (Pattern "thread::Builder") line
            || String.contains (Pattern "rayon::") line
        ) codeLines

stripLineComment :: String -> String
stripLineComment line = case String.indexOf (Pattern "//") line of
  Just i -> String.take i line
  Nothing -> line
