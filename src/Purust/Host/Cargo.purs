-- | Invokes `cargo build` and atomically installs compiled executables.
module Purust.Host.Cargo
  ( buildCargoBinary
  ) where

import Effect (Effect)

-- | Run `cargo build [--release] [--locked]` for the generated workspace at `outDir`,
-- | then atomically copy the resulting `binName` executable to `outputPath`.
-- | Returns `""` on success or an error message on failure.
foreign import buildCargoBinary
  :: String -> String -> Boolean -> String -> Boolean -> Boolean -> Effect String
