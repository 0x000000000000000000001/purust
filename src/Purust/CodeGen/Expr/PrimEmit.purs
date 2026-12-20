-- | Primitive, Foreign.Object, Record, String, Ord, and fused-Option emission facade.
module Purust.CodeGen.Expr.PrimEmit
  ( module ForeignObjEmitReExport
  , module RecordPrimEmitReExport
  , module StringAppendEmitReExport
  , module FusedOptEmitReExport
  , module StringIntrinsicEmitReExport
  ) where

import Purust.CodeGen.Expr.ForeignObjEmit (emitForeignObjectIntrinsicCall) as ForeignObjEmitReExport
import Purust.CodeGen.Expr.RecordPrimEmit (emitRecordIntrinsicCall) as RecordPrimEmitReExport
import Purust.CodeGen.Expr.StringAppendEmit (emitStringAppendChain, tryEmitStackStrAppend) as StringAppendEmitReExport
import Purust.CodeGen.Expr.FusedOptEmit (emitBoxedFusedOptCall, emitInlineOrdImplCall, emitFusedOptExpr, emitUnboxedFusedOptCall) as FusedOptEmitReExport
import Purust.CodeGen.Expr.StringIntrinsicEmit (emitStringIntrinsicCall) as StringIntrinsicEmitReExport
