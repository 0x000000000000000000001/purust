-- | Facade re-exporting flat, linear, read-only, and tuple map loop analyzers and fold-step extractors.
module Purust.CodeGen.Map.Analysis
  ( module Purust.CodeGen.Map.FoldAnalysis
  , module Purust.CodeGen.Map.FlatMapAnalysis
  , module Purust.CodeGen.Map.LinearAnalysis
  ) where

import Purust.CodeGen.Map.FoldAnalysis (computeLocalFoldStepFns, extractInOrderMapFoldLetRec, extractMapAlterOpt, extractMapKeysOrValsExpr, inlineFoldStepFn, inlineFoldStepFnWithLimit, inlineRecHelperCall, isLinearStringMapBody, isLinearStringMapReadOnly, isLinearStringMapRecField, matchInlinedMapSizeOrEmptyBranch, matchStrMapUnionFold, matchTupleMapBatchPipeline, matchTupleMapBatchPipelineFrom, matchTupleMapBatchStep, unrollLinearStringMapChain)
import Purust.CodeGen.Map.FlatMapAnalysis (matchFlatMapLet)
import Purust.CodeGen.Map.LinearAnalysis (analyzeLinearLoopMap, emitLinearLoopMapInit, isFlagOnlyIntTupleMap, matchLinearLoopMapUpdate)
