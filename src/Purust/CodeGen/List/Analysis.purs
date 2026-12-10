-- | Stack-list and two-list queue analysis facade.
module Purust.CodeGen.List.Analysis
  ( module StackListAnalysisReExport
  , module TwoListQueueAnalysisReExport
  ) where

import Purust.CodeGen.List.StackListAnalysis (analyzeLazyStackListBranch, analyzeStackListParam, emitStackListInit, emitStackListPop, isListConsCtor, isListHeadExpr, isListTailExpr, matchStackListHeadAccess, matchStackListTagTest, matchStackListUpdate) as StackListAnalysisReExport
import Purust.CodeGen.List.TwoListQueueAnalysis (analyzeTwoListQueueParam, emitTwoListQueueInit, matchTwoListPopHelper, matchTwoListPopLet, matchTwoListQueueLetUpdate, matchTwoListQueueUpdate, queueAliasesFor, rewriteTwoListPopJustArm) as TwoListQueueAnalysisReExport
