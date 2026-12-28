-- | Command-line flag parsing, validation, and environment resolution for the purust driver.
module Main.Options
  ( CliOptions
  , parseCliOptions
  , parseCliOptionsEffect
  , parsePositiveInt
  ) where

import Prelude

import Data.Array as Array
import Data.Char (toCharCode)
import Data.Either (Either(..))
import Data.Maybe (Maybe(..), fromMaybe, isJust)
import Data.String as String
import Data.String.CodeUnits as SCU
import Data.String.Pattern (Pattern(..))
import Effect (Effect)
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
  , daemon :: Boolean
  , noDaemon :: Boolean
  , daemonSocket :: Maybe String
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
  , explicitFfiDir :: Maybe String
  , cargoToml :: Maybe String
  , explicitMain :: Boolean
  , mainModule :: String
  , sourceDir :: String
  , outDir :: String
  , buildBinary :: Maybe String
  , libMode :: Boolean
  , libName :: Maybe String
  , sources :: Array String
  , explicitSpago :: Boolean
  , spagoTest :: Boolean
  , fromCorefn :: Boolean
  , spagoPackage :: Maybe String
  , emitTcorefn :: Boolean
  , forceBuild :: Boolean
  , strictWarnings :: Boolean
  , locked :: Boolean
  , censorCodes :: Array String
  }

parseCliOptions :: Array String -> Aff CliOptions
parseCliOptions args =
  liftEffect (parseCliOptionsEffect args) >>= case _ of
    Left err -> throwError (Exception.error err)
    Right opts -> pure opts

parseCliOptionsEffect :: Array String -> Effect (Either String CliOptions)
parseCliOptionsEffect args = do
  let devMode = Array.elem "--dev" args
  let releaseFlag = Array.elem "--release" args
  let threadedFlag = Array.elem "--threaded" args
  let singleThreadedFlag = Array.elem "--single-threaded" args
  let quietFlag = Array.elem "--quiet" args || Array.elem "-q" args
  let verboseFlag = Array.elem "--verbose" args
  let daemon = Array.elem "--daemon" args
  let noDaemon = Array.elem "--no-daemon" args
  let watchMode = Array.elem "--watch" args
  let daemonSocket = firstOptionValue "--socket" args
  let libNameRaw = firstOptionValue "--lib-name" args
  let libMode = Array.elem "--lib" args || isJust libNameRaw

  if devMode && releaseFlag then
    pure (Left "--dev and --release cannot be used together")
  else if threadedFlag && singleThreadedFlag then
    pure (Left "--threaded and --single-threaded cannot be used together")
  else if quietFlag && verboseFlag then
    pure (Left "--quiet and --verbose cannot be used together")
  else if daemon && noDaemon then
    pure (Left "--daemon and --no-daemon cannot be used together")
  else if daemon && watchMode then
    pure (Left "--daemon and --watch cannot be used together")
  else do
    envQuiet <- Process.lookupEnv "PURUST_QUIET"
    envVerbose <- Process.lookupEnv "PURUST_VERBOSE"
    let quiet = quietFlag || (not verboseFlag && envQuiet == Just "1")
    let verbose = verboseFlag || (not quietFlag && envVerbose == Just "1")

    case parseRewriteLimit args of
      Left err -> pure (Left err)
      Right rewriteLimit -> do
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
        if libMode && isJust buildBinary then
          pure (Left "--lib cannot be used with -o/--bin/--build; link the generated library crate from your host Cargo.toml")
        else case validateLibName libNameRaw of
          Left err -> pure (Left err)
          Right libName -> do
            let explicitFfiDir = firstOptionValueOf [ "--ffi-dir", "--ffi" ] args
            let ffiDir = case explicitFfiDir of
                  Just d -> Just d
                  Nothing -> Just "../"
            let cargoToml = firstOptionValue "--cargo-toml" args
            let censorCodes =
                  Array.concatMap
                    (\v -> Array.filter (_ /= "") (map String.trim (String.split (Pattern ",") v)))
                    (collectOptionValues "--censor-codes" args)
            pure $ Right
              { devMode
              , threadedFlag
              , singleThreadedFlag
              , quiet
              , verbose
              , rewriteLimit
              , watchMode
              , daemon
              , noDaemon
              , daemonSocket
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
              , explicitFfiDir
              , cargoToml
              , explicitMain
              , mainModule
              , sourceDir
              , outDir
              , buildBinary
              , libMode
              , libName
              , sources: collectOptionValues "--sources" args
              , explicitSpago
              , spagoTest
              , fromCorefn: Array.elem "--from-corefn" args
              , spagoPackage: firstOptionValue "--spago-package" args
              , emitTcorefn: Array.elem "--emit-tcorefn" args
              , forceBuild: Array.elem "--force" args
              , strictWarnings: Array.elem "--strict" args
              , locked: Array.elem "--locked" args
              , censorCodes
              }
  where
  parseRewriteLimit a = case firstOptionValue "--rewrite-limit" a of
    Nothing -> Right 10000
    Just raw -> case parsePositiveInt raw of
      Just n -> Right n
      Nothing -> Left ("--rewrite-limit must be a positive integer, got: " <> raw)

  validateLibName = case _ of
    Nothing -> Right Nothing
    Just raw ->
      let chars = SCU.toCharArray raw
          isAlpha c = let n = toCharCode c in (n >= 65 && n <= 90) || (n >= 97 && n <= 122)
          isDigit c = let n = toCharCode c in n >= 48 && n <= 57
          isStart c = isAlpha c || c == '_'
          isRest c = isAlpha c || isDigit c || c == '_' || c == '-'
      in case Array.uncons chars of
        Just { head, tail } | isStart head && Array.all isRest tail -> Right (Just raw)
        _ -> Left ("--lib-name must be a valid Cargo package name ([A-Za-z_][A-Za-z0-9_-]*), got: " <> raw)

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
