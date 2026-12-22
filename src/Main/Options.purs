-- | Command-line flag parsing, validation, and environment resolution for the purust driver.
module Main.Options
  ( CliOptions
  , parseCliOptions
  , parsePositiveInt
  ) where

import Prelude

import Data.Array as Array
import Data.Char (toCharCode)
import Data.Maybe (Maybe(..), fromMaybe, isJust)
import Data.String as String
import Data.String.CodeUnits as SCU
import Data.String.Pattern (Pattern(..))
import Effect.Aff (Aff, throwError)
import Effect.Class (liftEffect)
import Effect.Exception as Exception
import Node.Process as Process
import Purust.CLI (collectOptionValues, firstOptionValue, firstOptionValueOf)

type CliOptions =
  { devMode :: Boolean
  , threadedFlag :: Boolean
  , singleThreadedFlag :: Boolean
  , quiet :: Boolean
  , verbose :: Boolean
  , rewriteLimit :: Int
  , watchMode :: Boolean
  , monomorphize :: Boolean
  , tracePhases :: Boolean
  , profileBuild :: Boolean
  , jsonSchemas :: Boolean
  , jsonLayouts :: Boolean
  , jsonArrays :: Boolean
  , autoPar :: Boolean
  , autoGpu :: Boolean
  , explainRouting :: Boolean
  , jsonErrors :: Boolean
  , ffiDir :: Maybe String
  , cargoToml :: Maybe String
  , explicitMain :: Boolean
  , mainModule :: String
  , sourceDir :: String
  , outDir :: String
  , buildBinary :: Maybe String
  , sources :: Array String
  , explicitSpago :: Boolean
  , spagoTest :: Boolean
  , fromCorefn :: Boolean
  , spagoPackage :: Maybe String
  , emitTcorefn :: Boolean
  , forceBuild :: Boolean
  , strictWarnings :: Boolean
  , censorCodes :: Array String
  }

parseCliOptions :: Array String -> Aff CliOptions
parseCliOptions args = do
  let devMode = Array.elem "--dev" args
  let releaseFlag = Array.elem "--release" args
  when (devMode && releaseFlag) $
    throwError (Exception.error "--dev and --release cannot be used together")

  let threadedFlag = Array.elem "--threaded" args
  let singleThreadedFlag = Array.elem "--single-threaded" args
  when (threadedFlag && singleThreadedFlag) $
    throwError (Exception.error "--threaded and --single-threaded cannot be used together")

  let quietFlag = Array.elem "--quiet" args || Array.elem "-q" args
  let verboseFlag = Array.elem "--verbose" args
  when (quietFlag && verboseFlag) $
    throwError (Exception.error "--quiet and --verbose cannot be used together")

  envQuiet <- liftEffect $ Process.lookupEnv "PURUST_QUIET"
  envVerbose <- liftEffect $ Process.lookupEnv "PURUST_VERBOSE"
  let quiet = quietFlag || (not verboseFlag && envQuiet == Just "1")
  let verbose = verboseFlag || (not quietFlag && envVerbose == Just "1")

  rewriteLimit <- case firstOptionValue "--rewrite-limit" args of
    Nothing -> pure 10000
    Just raw -> case parsePositiveInt raw of
      Just n -> pure n
      Nothing -> throwError (Exception.error ("--rewrite-limit must be a positive integer, got: " <> raw))

  let explicitMainArg = firstOptionValue "--main" args
  let explicitMain = isJust explicitMainArg
  let mainModule = fromMaybe "Main" explicitMainArg
  let explicitSpagoTest = Array.elem "--spago-test" args
  let spagoTest = explicitSpagoTest || (explicitMain && (mainModule == "Test" || String.indexOf (Pattern "Test.") mainModule == Just 0))
  let explicitSpago = Array.elem "--spago" args || explicitSpagoTest
  let sourceDir = case firstOptionValue "--output" args of
        Just d -> d
        Nothing -> fromMaybe "output" (firstOptionValue "--source" args)
  let outDir = fromMaybe (sourceDir <> "/purust_output") (firstOptionValue "--out" args)
  let buildBinary = case firstOptionValueOf [ "-o", "--bin" ] args of
        Just p -> Just p
        Nothing -> if Array.elem "--build" args then Just (sourceDir <> "/app") else Nothing
  let ffiDir = case firstOptionValueOf [ "--ffi-dir", "--ffi" ] args of
        Just d -> Just d
        Nothing -> Just "../"
  let cargoToml = firstOptionValue "--cargo-toml" args
  let censorCodes =
        Array.concatMap
          (\v -> Array.filter (_ /= "") (map String.trim (String.split (Pattern ",") v)))
          (collectOptionValues "--censor-codes" args)

  pure
    { devMode
    , threadedFlag
    , singleThreadedFlag
    , quiet
    , verbose
    , rewriteLimit
    , watchMode: Array.elem "--watch" args
    , monomorphize: not devMode && Array.elem "--monomorphize" args
    , tracePhases: Array.elem "--trace-phases" args
    , profileBuild: Array.elem "--profile-build" args
    , jsonSchemas: not (Array.elem "--no-json-schemas" args)
    , jsonLayouts: not (Array.elem "--no-json-layouts" args)
    , jsonArrays: not (Array.elem "--no-json-arrays" args)
    , autoPar: not (Array.elem "--no-auto-par" args)
    , autoGpu: not (Array.elem "--no-gpu" args)
    , explainRouting: Array.elem "--explain-routing" args
    , jsonErrors: Array.elem "--json-errors" args
    , ffiDir
    , cargoToml
    , explicitMain
    , mainModule
    , sourceDir
    , outDir
    , buildBinary
    , sources: collectOptionValues "--sources" args
    , explicitSpago
    , spagoTest
    , fromCorefn: Array.elem "--from-corefn" args
    , spagoPackage: firstOptionValue "--spago-package" args
    , emitTcorefn: Array.elem "--emit-tcorefn" args
    , forceBuild: Array.elem "--force" args
    , strictWarnings: Array.elem "--strict" args
    , censorCodes
    }

parsePositiveInt :: String -> Maybe Int
parsePositiveInt raw =
  let chars = SCU.toCharArray raw
  in if Array.null chars then Nothing
     else case go 0 0 chars of
       Just n | n > 0 -> Just n
       _ -> Nothing
  where
  go acc idx chars = case Array.index chars idx of
    Nothing -> Just acc
    Just c ->
      let code = toCharCode c
      in if code >= 48 && code <= 57 then
           go (acc * 10 + (code - 48)) (idx + 1) chars
         else
           Nothing
