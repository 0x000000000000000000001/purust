-- | Command-line option parsing helpers and CLI usage text.
module Purust.CLI
  ( collectOptionValues
  , firstOptionValue
  , firstOptionValueOf
  , usageText
  ) where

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

firstOptionValueOf :: Array String -> Array String -> Maybe String
firstOptionValueOf flags args =
  Array.findMap (\flag -> firstOptionValue flag args) flags

usageText :: String -> String
usageText version = String.joinWith "\n"
  [ "purust " <> version <> ": Autonomous PureScript-to-Rust compiler (embedded mu + PBO + Rust codegen)"
  , ""
  , "Usage:"
  , "  purust [options]                      Compile PureScript to Rust (and optionally build executable)"
  , "  purust init [dir] [--force]           Create a ready-to-run starter project"
  , "  purust daemon <start|stop|status>     Manage the opt-in persistent build daemon"
  , ""
  , "Quick examples:"
  , "  purust init hello && cd hello && purust --main Main -o hello && ./hello"
  , "  purust --main Main -o app               Build a native Rust executable from a Spago project"
  , "  purust --dev --daemon --main Main -o app Fast incremental rebuilds with warm in-memory caches"
  , "  purust --dev --watch --main Main -o app Fast incremental dev build + file watcher"
  , "  purust --sources \"src/**/*.purs\" --main Main -o app"
  , ""
  , "Common options:"
  , "  --main <Module>         Entry module (default: Main; prunes unreachable modules)"
  , "  --output <dir>          Build and cache directory (default: output)"
  , "  --out <dir>             Rust workspace output directory (default: <output>/purust_output)"
  , "  -o, --bin <path>        Compile with Cargo and write the final executable to <path>"
  , "  --build                 Compile with Cargo and write the executable to <output>/app"
  , "  --lib                   Emit an embeddable Rust library crate (src/lib.rs, no main/allocator)"
  , "  --lib-name <name>       Package name for --lib (implies --lib; default: purust_output)"
  , "  --dev                   Fast development profile (cargo debug build, no monomorphization)"
  , "  --release               Optimized release profile (default: cargo --release)"
  , "  --monomorphize          Enable PBO monomorphization pass"
  , "  --watch                 Foreground watch mode: rebuild incrementally on source changes"
  , "  --daemon                Use the opt-in persistent build daemon (auto-starts, warm in-memory caches)"
  , "  --no-daemon             Disable persistent daemon mode (overrides PURUST_DAEMON=1)"
  , "  --socket <path>         Override the Unix socket path used by --daemon / purust daemon"
  , "  --force                 Bypass .mu-cache and recompile all modules"
  , "  --ffi-dir, --ffi <dir>  Additional directory to search for .rs FFI files (default: ../)"
  , "  --cargo-toml <path>     Root Cargo.toml for third-party Rust FFI crates (default: ./Cargo.toml if present)"
  , "  --locked                Pass --locked to cargo build (require an up-to-date Cargo.lock)"
  , ""
  , "Frontend & input options:"
  , "  --spago                 Discover sources from spago.yaml / spago.lock (auto-enabled)"
  , "  --spago-test            Include test/**/*.purs and test dependencies"
  , "  --spago-package <name>  Select one package in a multi-package Spago workspace"
  , "  --sources <glob>        Compile explicit .purs file globs (repeatable)"
  , "  --source <dir>          Alias of --output (TAST/cache directory)"
  , "  --from-corefn           Read pre-generated <output>/*/corefn.json instead of running mu"
  , "  --emit-tcorefn          Also write <output>/<Module>/corefn.json alongside in-memory IR"
  , "  --json-errors           Emit compiler diagnostics as PureScript-compatible JSON"
  , "  --censor-codes <codes>  Suppress comma-separated warning codes (repeatable)"
  , "  --strict                Treat warnings as errors"
  , "  --rewrite-limit <n>     Optimizer rewrite budget (default: 10000)"
  , "  --no-auto-par           Disable automatic multi-core CPU routing on pure Data.Array ops"
  , "  --no-gpu                Disable automatic GPU WGSL routing (zero wgpu dependency)"
  , "  --explain-routing       Print per-site CPU/GPU routing decisions and rejection reasons"
  , ""
  , "Other options:"
  , "  --profile-build         Emit a JSON build-profile summary line to stderr"
  , "  --trace-phases          Print per-module optimize/codegen progress"
  , "  --verbose               Print detailed internal phase timing diagnostics"
  , "  -q, --quiet             Suppress progress and timing lines (errors/warnings only)"
  , "  -v, -V, --version       Print version and exit"
  , "  -h, --help              Show this help and exit"
  , ""
  , "Docs: https://github.com/0x000000000000000000001/purust/blob/main/docs/cli.md"
  ]
