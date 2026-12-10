-- | Parses and validates `.rs.cargo.json` companion crate dependency manifests.
module Purust.FfiCargo (loadFfiCargo) where

import Effect (Effect)

foreign import loadFfiCargo :: String -> Effect String
