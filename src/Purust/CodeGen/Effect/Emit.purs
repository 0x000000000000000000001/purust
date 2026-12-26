-- | Facade re-exporting ST counted loops, Ref/Effect loops, TailRec, StateT traverse, and STArray operation emitters.
module Purust.CodeGen.Effect.Emit
  ( module Purust.CodeGen.Effect.EmitCountedLoop
  , module Purust.CodeGen.Effect.EmitLoops
  , module Purust.CodeGen.Effect.EmitTailRec
  , module Purust.CodeGen.Effect.EmitStateTraverse
  , module Purust.CodeGen.Effect.EmitSTOps
  ) where

import Purust.CodeGen.Effect.EmitCountedLoop (emitSTCountedLoop)
import Purust.CodeGen.Effect.EmitLoops (emitInlineEffectLoop, emitInlineRefModify, emitScalarLoopAssign, emitTailRecPure)
import Purust.CodeGen.Effect.EmitSTOps (emitDiscardedIntCellEffect, emitLocalValRefRead, emitLocalValRefWrite, emitSTArrPartialPeekExpr, emitSTArrPartialPokeExpr, emitSTArrPokeExpr, emitValRefApp, tryEmitSTWorkerCall)
import Purust.CodeGen.Effect.EmitStateTraverse (emitDirectStateIdTraverse)
import Purust.CodeGen.Effect.EmitTailRec (emitTailRecEffect)
