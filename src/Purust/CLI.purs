module Purust.CLI (collectOptionValues, firstOptionValue, usageText) where

import Prelude

import Data.Array as Array
import Data.Maybe (Maybe(..))
import Data.String as String
import Data.String.Pattern (Pattern(..))

collectOptionValues :: String -> Array String -> Array String
collectOptionValues flag args = go 0 []
  where
  n = Array.length args
  eqPrefix = Pattern (flag <> "=")
  go i acc
    | i >= n = acc
    | otherwise = case Array.index args i of
        Just a | a == flag ->
          case Array.index args (i + 1) of
            Just v -> go (i + 2) (Array.snoc acc v)
            Nothing -> acc
        Just a -> case String.stripPrefix eqPrefix a of
          Just v -> go (i + 1) (Array.snoc acc v)
          Nothing -> go (i + 1) acc
        _ -> go (i + 1) acc

firstOptionValue :: String -> Array String -> Maybe String
firstOptionValue flag args = Array.head (collectOptionValues flag args)

usageText :: String
usageText =
  """purust — Autonomous PureScript-to-Rust compiler (embedded mu + PBO)

Usage:
  purust [options]

Options:
  --main <Module>         Entry module name (default: Main)
  --output <dir>          Build and cache directory (default: output)
  --out <dir>             Rust output crate directory (default: <output>/purust_output)
  --source <dir>          Alias of --output (TAST/cache directory)
  --ffi-dir <dir>         Additional Rust FFI search directory (default: ../)
  --threaded              Emit multi-threaded Arc/Tokio Rust code
  --monomorphize          Enable PBO monomorphization pass
  --spago                 Compile Spago project directly via embedded mu
  --spago-test            Include test/**/*.purs when compiling a Spago project
  --spago-package <name>  Select a workspace package from spago.lock
  --sources <glob>        Compile explicit .purs file(s)/glob via mu (repeatable)
  --from-corefn           Read pre-generated TAST corefn.json files from --source
  --emit-tcorefn          Also emit corefn.json files when compiling via mu
  --force                 Bypass .mu-cache and recompile all modules
  --strict                Fail on compiler warnings
  --censor-codes <csv>    Comma-separated warning codes to silence
  --json-errors           Emit diagnostics as JSON
  --trace-phases          Print per-module optimize/codegen progress
  -h, --help              Show this help message"""
