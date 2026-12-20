-- | Facade re-exporting Data.List intrinsic matching, TCO producer/consumer analysis, and native Rust runtime helpers.
module Purust.ListIntrinsics
  ( module Purust.ListIntrinsics.Match
  , module Purust.ListIntrinsics.TcoAnalysis
  , module Purust.ListIntrinsics.Runtime
  ) where

import Purust.ListIntrinsics.Match (ListCall(..), ListEqKind(..), ListOrdKind(..), ListTransform(..), MatchedListProducer, TcoListConsumer, TcoListProducer, classifyBoolFoldMapMonoid, hasStandardListAdt, matchListIntrinsicCall, peelListTransforms)
import Purust.ListIntrinsics.Runtime (emitListRuntimeHelpers, emitListTypesRuntimeHelpers, overrideListBinding, overrideListTypesBinding)
import Purust.ListIntrinsics.TcoAnalysis (analyzeTcoListConsumer, analyzeTcoListProducer, matchListProducerExpr)
