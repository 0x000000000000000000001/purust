-- | Public entrypoint for idiomatic Rust FFI adaptation.
-- | Implementation lives under `Purust.Ffi.{Lexer, Parser, Bridge}`.
module Purust.IdiomaticFfi
  ( module Bridge
  ) where

import Purust.Ffi.Bridge (AdaptedFfi, FfiDirectEff, IdiomaticFfiConfig, adaptFfi, collectFfiDirectEffs, collectFfiDirectInfo) as Bridge
