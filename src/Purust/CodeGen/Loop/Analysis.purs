-- | Loop borrowing, ownership, scalar-rec, closed-cell, and unboxed-return analysis facade.
module Purust.CodeGen.Loop.Analysis
  ( module OwnershipReExport
  , module ScalarRecReExport
  , module BorrowFnsReExport
  , module RcPborrowReExport
  , module ClosedCellReExport
  , module UnboxedRetReExport
  , module CrossUnboxedRetReExport
  ) where

import Purust.CodeGen.Loop.Ownership (FusedRegexMatchMode(..), borrowedReadVars, canDirectSlotMutate, canScalarizeLocalIntRef, canScalarizeLocalScalarRef, canScalarizeLocalValRef, computeDirectEffFns, computeModuleDirectEffFns, consumedConstructorSource, extractFusedRegexMatchFirstBranch, extractFusedRegexMatchFirstLenBranch, isBorrowableLocal, onlyBorrowedRefPropUses, onlyBorrowedRefPropUsesInEff, ownedFieldSources, reuseTestedNullaries, rewriteOwnedFields) as OwnershipReExport
import Purust.CodeGen.Loop.ScalarRec (analyzeScalarTailRecRecord, betaApplyTopLetRec, extractLetRecAbs, tailRecPureCall) as ScalarRecReExport
import Purust.CodeGen.Loop.BorrowFns (computeAdtBorrowFns, computeLocalAndExportedStrBorrowFns, computeModuleStrBorrowFns, computeStrBorrowFns, computeValBorrowFns) as BorrowFnsReExport
import Purust.CodeGen.Loop.RcPborrow (computeModuleRcPborrowFns, computeModuleRcPborrowWithExports) as RcPborrowReExport
import Purust.CodeGen.Loop.ClosedCell (analyzeClosedLoopCellWithSelf, analyzeClosedLoopCellWithSelfMany, wrapClosedLoopCell, wrapClosedLoopCellMany, wrapClosedLoopCellWithSelf, wrapClosedLoopCellWithSelfParams) as ClosedCellReExport
import Purust.CodeGen.Loop.UnboxedRet (computeCowStrTupleFns, computeUnboxedRetFns, convertUnboxedRet, detectCompoundUnboxedLetKind, detectUnboxedLetKind, emitUnboxedVarAs, matchUnboxedVarBorrowedAdt, matchUnboxedVarField, matchUnboxedVarTagTest) as UnboxedRetReExport
import Purust.CodeGen.Loop.CrossUnboxedRet (computeModuleUnboxedRetFns, computeModuleUnboxedRetFnsWithExports, isCrossModuleUnboxedKind) as CrossUnboxedRetReExport
