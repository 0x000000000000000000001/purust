-- | Facade re-exporting Map/Set intrinsic, string-map chain, scalarized fold-record, and flat-map emitters.
module Purust.CodeGen.Map.Emit
  ( module Purust.CodeGen.Map.EmitCalls
  , module Purust.CodeGen.Map.EmitStringChain
  , module Purust.CodeGen.Map.EmitFoldRec
  , module Purust.CodeGen.Map.EmitFlatMap
  ) where

import Purust.CodeGen.Map.EmitCalls (emitMapIntrinsicCall, emitMapIntrinsicCallMode, emitMapIntrinsicUnboxed)
import Purust.CodeGen.Map.EmitFlatMap (emitFlatMapProducer)
import Purust.CodeGen.Map.EmitFoldRec (emitScalarizedFoldRecordLet)
import Purust.CodeGen.Map.EmitStringChain (emitLinearStringMapChain, emitLinearStringMapStandaloneLeaf, emitLinearStringMapStrKey, tryEmitFusedLetLeaf)
