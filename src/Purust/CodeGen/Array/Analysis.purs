-- | Array view-loop, exception/effect, and ST worker analysis facade.
module Purust.CodeGen.Array.Analysis
  ( module ViewLoopAnalysisReExport
  , module ExnEffectAnalysisReExport
  , module STWorkerHelpersReExport
  , module STWorkerAnalysisReExport
  ) where

import Purust.CodeGen.Array.ViewLoopAnalysis (analyzeCyclicViewLoop, collectHoistableLoopArrays, collectHoistableLoopArraysMany, indexReadArrays, intViewCandidate, wrapHoistedLoopArraySlices, wrapHoistedLoopArraySlicesMulti) as ViewLoopAnalysisReExport
import Purust.CodeGen.Array.ExnEffectAnalysis (executesInEffectBlock, executesInEffectBlockWith, inlineEffectLet, inlineEffectLetWith, inlineSingleCurriedEffectLet, isEffectArrayIntrinsic, isGuaranteedEffectBody, maySetFastExn, maySetFastExnWith, mayThrowInTryWith, pureExprMayThrowWith) as ExnEffectAnalysisReExport
import Purust.CodeGen.Array.STWorkerHelpers (hoistUntouchedPropsForBoxedPoke, inferEffectScalarLeafTyWith, matchActiveSTWorkerCall, onlyBorrowedRefValUses, wrapSTWorkerLockBlock) as STWorkerHelpersReExport
import Purust.CodeGen.Array.STWorkerAnalysis (analyzeSTWorkerGroup, computeModuleSTWorkers) as STWorkerAnalysisReExport
