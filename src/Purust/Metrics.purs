-- | Phase timing, verbosity control, and `--profile-build` diagnostics.
module Purust.Metrics
  ( now
  , measure
  , measureVerbose
  , setVerbosity
  , isQuiet
  , isVerbose
  , logSummary
  , logVerbose
  ) where

import Prelude

import Data.Either (Either(..), either)
import Data.Int as Int
import Effect (Effect)
import Effect.Aff (Aff, attempt, throwError)
import Effect.Class (liftEffect)
import Effect.Console as Console

-- Milliseconds from a monotonic clock; only the clock is host-specific.
foreign import now :: Effect Number

-- Process-wide verbosity state (mirrors PURUST_QUIET / PURUST_VERBOSE).
foreign import setVerbosity :: Boolean -> Boolean -> Effect Unit
foreign import isQuiet :: Effect Boolean
foreign import isVerbose :: Effect Boolean

logSummary :: String -> Effect Unit
logSummary line = do
  quiet <- isQuiet
  unless quiet $ Console.error line

logVerbose :: String -> Effect Unit
logVerbose line = do
  quiet <- isQuiet
  verbose <- isVerbose
  when (verbose && not quiet) $ Console.error line

-- Delay construction of the action until after the first clock read.
-- Nested phases are included in the outer total; they are not additive to it.
measure :: forall a. String -> (Unit -> Aff a) -> Aff a
measure = measureWith false

-- Internal sub-phase timing: omitted in default concise mode unless the phase
-- fails, and always reported when `--verbose` / `PURUST_VERBOSE=1` is active.
measureVerbose :: forall a. String -> (Unit -> Aff a) -> Aff a
measureVerbose = measureWith true

measureWith :: forall a. Boolean -> String -> (Unit -> Aff a) -> Aff a
measureWith verboseOnly label action = do
  started <- liftEffect now
  result <- attempt (pure unit >>= action)
  ended <- liftEffect now
  let
    failed = case result of
      Left _ -> true
      Right _ -> false
    status = if failed then " (failed)" else ""
  liftEffect do
    quiet <- isQuiet
    verbose <- isVerbose
    when (not quiet && (not verboseOnly || verbose || failed)) do
      Console.error $ "[purust] " <> label <> ": "
        <> show (Int.round (ended - started)) <> " ms" <> status
  either throwError pure result
