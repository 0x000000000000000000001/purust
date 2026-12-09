-- | Multi-threaded `Rc` -> `Arc` / Tokio source rewriting and automatic reachability-based `--threaded` detection.
module Purust.Threading
  ( threadedRust
  , threadedPrelude
  , rustModules
  , detectThreadedReason
  ) where

import Prelude

import Data.Array as Array
import Data.Foldable (foldl)
import Data.Map as Map
import Data.Maybe (Maybe(..))
import Data.Set as Set
import Data.String as String
import Data.String.Pattern (Pattern(..))
import Data.Tuple (Tuple(..))

-- The Rust scanner preserves literals and comments, including user strings.
foreign import threadedRust :: String -> String
foreign import threadedPrelude :: String -> String
foreign import rustModules :: String -> Array String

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

-- | Inspect modules reachable from `mainModule` and return the first trigger
-- | that requires `--threaded` (`Arc` + Tokio), or `Nothing` for pure sync code.
detectThreadedReason :: String -> Array ThreadingModuleInfo -> Maybe String
detectThreadedReason mainModule mods =
  let
    byName = Map.fromFoldable (map (\m -> Tuple m.name m) mods)
    reachable =
      if Map.member mainModule byName then
        collectReachable byName (Set.singleton mainModule) [ mainModule ]
      else
        Set.fromFoldable (map _.name mods)
    ordered = Set.toUnfoldable reachable :: Array String
    byRuntimeMod = Array.find (\name -> Set.member name threadedRuntimeModules) ordered
  in
    case byRuntimeMod of
      Just m -> Just m
      Nothing ->
        Array.findMap (\name -> case Map.lookup name byName of
          Just info | ffiRequiresThreaded info.ffiContent -> Just (name <> ".rs async FFI")
          _ -> Nothing
        ) ordered

collectReachable
  :: Map.Map String ThreadingModuleInfo
  -> Set.Set String
  -> Array String
  -> Set.Set String
collectReachable byName visited queue = case Array.uncons queue of
  Nothing -> visited
  Just { head, tail } ->
    case Map.lookup head byName of
      Nothing -> collectReachable byName visited tail
      Just info ->
        let
          step acc dep =
            if Set.member dep acc.vis then acc
            else { vis: Set.insert dep acc.vis, q: Array.snoc acc.q dep }
          next = foldl step { vis: visited, q: tail } info.imports
        in
          collectReachable byName next.vis next.q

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
            || String.contains (Pattern "rayon::") line
        ) codeLines

stripLineComment :: String -> String
stripLineComment line = case String.indexOf (Pattern "//") line of
  Just i -> String.take i line
  Nothing -> line
