module AsyncConcurrencyParity where

import Prelude

import Data.Array as Array
import Data.Traversable (traverse)
import Effect (Effect)
import Effect.Aff (Aff, forkAff, joinFiber, launchAff_)
import Effect.Aff.AVar as AVar
import Effect.Class (liftEffect)
import Effect.Console (log)
import Node.Encoding (Encoding(..))
import Node.FS.Aff as FSAff
import Node.FS.Perms (mkPerms, read, write, all)
import Node.Process as Process
import Data.Maybe (fromMaybe)

runScenario :: String -> Aff Unit
runScenario baseDir = do
  -- 1. Non-blocking Node.FS.Aff mkdir' + writeTextFile + rename + readTextFile + unlink + rmdir
  let subDir = baseDir <> "/sub"
  let srcFile = subDir <> "/a.txt"
  let dstFile = subDir <> "/b.txt"
  FSAff.mkdir' subDir { recursive: true, mode: mkPerms all read write }
  FSAff.writeTextFile UTF8 srcFile "hello-parity"
  FSAff.rename srcFile dstFile
  content <- FSAff.readTextFile UTF8 dstFile
  FSAff.unlink dstFile
  FSAff.rmdir subDir

  -- 2. Aff AVar + joinFiber fan-out woken from an actively driving fiber
  gate <- AVar.empty
  fibers <- traverse (\i -> forkAff do
    v <- AVar.read gate
    pure (v + i)
  ) (Array.range 1 8)
  AVar.put 10 gate
  results <- traverse joinFiber fibers
  let total = Array.foldl (+) 0 results
  liftEffect (log ("async=" <> content <> ":" <> show total))

main :: Effect Unit
main = launchAff_ do
  mbDir <- liftEffect (Process.lookupEnv "PURUST_PARITY_TMPDIR")
  runScenario (fromMaybe "/tmp/purust-async-parity-fallback" mbDir)
