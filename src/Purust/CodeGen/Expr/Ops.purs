-- | Record update, branch, and primitive operator emission facade.
module Purust.CodeGen.Expr.Ops
  ( module UpdateReExport
  , module BranchReExport
  , module PrimOp1ReExport
  , module PrimOp2ReExport
  ) where

import Purust.CodeGen.Expr.Update (emitUpdateArm) as UpdateReExport
import Purust.CodeGen.Expr.Branch (emitBranchArm) as BranchReExport
import Purust.CodeGen.Expr.PrimOp1 (emitPrimOp1Arm) as PrimOp1ReExport
import Purust.CodeGen.Expr.PrimOp2 (emitPrimOp2Arm) as PrimOp2ReExport
