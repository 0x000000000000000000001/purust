-- | Exposes embedded `perceus_ptr` crate and microtask runtime sources.
module Purust.Runtime (writeRuntime, writeTextFileIfChanged, runtimeDependency, microtasksSource) where

import Prelude

import Data.Foldable (traverse_)
import Effect (Effect)
import Node.Encoding (Encoding(..))
import Node.FS.Sync as FS

foreign import runtimeFiles :: Array { path :: String, content :: String }
foreign import microtasksSource :: String

-- | Write a UTF-8 file only when absent or changed so Cargo preserves
-- | incremental build timestamps across rebuilds.
writeTextFileIfChanged :: String -> String -> Effect Unit
writeTextFileIfChanged path content = do
  exists <- FS.exists path
  if exists then do
    previous <- FS.readTextFile UTF8 path
    when (previous /= content) (FS.writeTextFile UTF8 path content)
  else
    FS.writeTextFile UTF8 path content

writeRuntime :: String -> Effect Unit
writeRuntime outDir = do
  let runtimeDir = outDir <> "/perceus_ptr"
  traverse_ (\directory -> do
    exists <- FS.exists directory
    when (not exists) (FS.mkdir directory)
    ) [ runtimeDir, runtimeDir <> "/src" ]
  traverse_ (\file -> writeTextFileIfChanged (runtimeDir <> "/" <> file.path) file.content) runtimeFiles

runtimeDependency :: Boolean -> String -> String
runtimeDependency threaded relativePath =
  "perceus_ptr = { path = \"" <> relativePath <> "\""
    <> (if threaded then ", features = [\"threaded\"]" else "") <> " }\n"
