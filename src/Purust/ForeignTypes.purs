-- | Extracts `foreign import data` declarations from PureScript source files.
module Purust.ForeignTypes (foreignTypeForwards, foreignUnboundTypes) where

foreign import foreignTypeForwards :: String -> String -> String
foreign import foreignUnboundTypes :: String -> String -> Array String
