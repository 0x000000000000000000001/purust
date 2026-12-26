-- | Project scaffolder (`purust init [dir] [--force]`).
module Main.Init
  ( runInit
  ) where

import Prelude

import Data.Array as Array
import Data.Maybe (Maybe(..), fromMaybe)
import Data.String as String
import Data.String.CodeUnits as SCU
import Data.String.Pattern (Pattern(..))
import Effect (Effect)
import Effect.Console (error)
import Node.Process as Process
import Purust.Frontend.MuHost as MuHost

runInit :: Effect Unit -> Array String -> Effect Unit
runInit exitFailure initArgs = do
  let
    force = Array.elem "--force" initArgs
    unknownFlags = Array.filter (\a -> a /= "--force" && SCU.take 1 a == "-") initArgs
    positionals = Array.filter (\a -> SCU.take 1 a /= "-") initArgs
  case Array.head unknownFlags of
    Just bad -> do
      error ("[purust] error: unknown option for init: " <> bad <> " (expected: purust init [dir] [--force])")
      exitFailure
    Nothing ->
      if Array.length positionals > 1 then do
        error "[purust] error: purust init accepts at most one directory argument"
        exitFailure
      else do
        cwd <- Process.cwd
        let
          rawDir = fromMaybe "." (Array.head positionals)
          dir = trimTrailingSlashes rawDir
          inCurrent = dir == "" || dir == "."
          joinDir rel = if inCurrent then rel else dir <> "/" <> rel
          pkgName = sanitizePackageName (baseName (if inCurrent then cwd else dir))
          srcDir = joinDir "src"
          files =
            [ { path: joinDir "spago.yaml", content: starterSpagoYaml pkgName }
            , { path: joinDir "src/Main.purs", content: starterMainPurs }
            , { path: joinDir "src/Main.rs", content: starterMainRs }
            , { path: joinDir ".gitignore", content: starterGitignore pkgName }
            ]
        conflict <-
          if force then pure Nothing
          else findFirstExisting (map _.path files)
        case conflict of
          Just existing -> do
            error ("[purust] error: " <> existing <> " already exists (pass --force to overwrite)")
            exitFailure
          Nothing -> do
            mkRes <- MuHost.mkdirAll srcDir
            if not mkRes.ok then do
              error ("[purust] error: failed to create " <> srcDir <> ": " <> mkRes.error)
              exitFailure
            else do
              writeErr <- writeAllFiles files
              case writeErr of
                Just err -> do
                  error ("[purust] error: " <> err)
                  exitFailure
                Nothing -> do
                  let
                    locLabel = if inCurrent then "current directory" else dir <> "/"
                    cdStep = if inCurrent then [] else [ "  cd " <> dir ]
                  MuHost.printLine $ String.joinWith "\n" $
                    [ "Initialized purust project in " <> locLabel
                    , "  " <> joinDir "spago.yaml"
                    , "  " <> joinDir "src/Main.purs"
                    , "  " <> joinDir "src/Main.rs"
                    , "  " <> joinDir ".gitignore"
                    , ""
                    , "Next steps:"
                    ] <> cdStep <>
                    [ "  purust --main Main -o " <> pkgName
                    , "  ./" <> pkgName
                    , ""
                    , "Fast dev loop:"
                    , "  purust --dev --daemon --main Main -o " <> pkgName
                    , "  purust --dev --watch --main Main -o " <> pkgName
                    ]

findFirstExisting :: Array String -> Effect (Maybe String)
findFirstExisting paths = go 0
  where
  go i = case Array.index paths i of
    Nothing -> pure Nothing
    Just p -> do
      ex <- MuHost.fileExists p
      if ex then pure (Just p) else go (i + 1)

writeAllFiles :: Array { path :: String, content :: String } -> Effect (Maybe String)
writeAllFiles files = go 0
  where
  go i = case Array.index files i of
    Nothing -> pure Nothing
    Just f -> do
      res <- MuHost.writeTextFile f.path f.content
      if not res.ok then pure (Just ("failed to write " <> f.path <> ": " <> res.error))
      else go (i + 1)

trimTrailingSlashes :: String -> String
trimTrailingSlashes s =
  if SCU.length s > 1 && SCU.takeRight 1 s == "/" then
    trimTrailingSlashes (SCU.dropRight 1 s)
  else s

baseName :: String -> String
baseName p =
  let parts = Array.filter (_ /= "") (String.split (Pattern "/") p)
  in fromMaybe "hello" (Array.last parts)

sanitizePackageName :: String -> String
sanitizePackageName raw =
  let
    lower = String.toLower raw
    chars = SCU.toCharArray lower
    keep c =
      (c >= 'a' && c <= 'z') || (c >= '0' && c <= '9') || c == '-'
    cleaned = SCU.fromCharArray (map (\c -> if keep c then c else '-') chars)
    trimmed = trimHyphens cleaned
  in
    if trimmed == "" then "hello" else trimmed
  where
  trimHyphens s =
    let
      s1 = if SCU.take 1 s == "-" then trimHyphens (SCU.drop 1 s) else s
    in
      if SCU.takeRight 1 s1 == "-" then trimHyphens (SCU.dropRight 1 s1) else s1

starterSpagoYaml :: String -> String
starterSpagoYaml name = String.joinWith "\n"
  [ "package:"
  , "  name: " <> name
  , "  dependencies: []"
  , ""
  ]

starterMainPurs :: String
starterMainPurs = String.joinWith "\n"
  [ "module Main where"
  , ""
  , "foreign import data Effect :: Type -> Type"
  , "data Unit = Unit"
  , ""
  , "-- Pure PureScript ADT and tail-recursive loop (compiled to native Rust)"
  , "data Greeting = Hello String"
  , ""
  , "message :: Greeting -> String"
  , "message (Hello target) = target"
  , ""
  , "fib :: Int -> Int"
  , "fib n = go n 0 1"
  , "  where"
  , "  go 0 a _ = a"
  , "  go k a b = go (subInt k 1) b (addInt a b)"
  , ""
  , "-- Native Rust FFI implemented in src/Main.rs"
  , "foreign import addInt :: Int -> Int -> Int"
  , "foreign import subInt :: Int -> Int -> Int"
  , "foreign import printReport :: String -> Int -> Effect Unit"
  , ""
  , "main :: Effect Unit"
  , "main = printReport (message (Hello \"PureScript\")) (fib 10)"
  , ""
  ]

starterMainRs :: String
starterMainRs = String.joinWith "\n"
  [ "pub fn addInt(a: i32, b: i32) -> i32 {"
  , "    a.wrapping_add(b)"
  , "}"
  , ""
  , "pub fn subInt(a: i32, b: i32) -> i32 {"
  , "    a.wrapping_sub(b)"
  , "}"
  , ""
  , "pub fn printReport(greeting: &str, fib10: i32) {"
  , "    println!(\"Hello from purust, {greeting}! fib(10) = {fib10}\");"
  , "}"
  , ""
  ]

starterGitignore :: String -> String
starterGitignore binName = String.joinWith "\n"
  [ "output/"
  , ".spago/"
  , binName
  , ""
  ]
