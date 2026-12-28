-- | Primitive STRef new/read/write effect arm for expression emission.
module Purust.CodeGen.Expr.EffectRefs
  ( emitPrimEffectArm
  ) where

import Prelude
import Data.Map as Map
import Data.Maybe (Maybe(..))
import Data.Set as Set
import PureScript.Backend.Optimizer.CoreFn (ExprType(..))
import PureScript.Backend.Optimizer.Semantics (NeutralExpr)
import PureScript.Backend.Optimizer.Syntax (BackendEffect(..))
import Purust.CodeGen.Effect.Emit (emitLocalValRefRead, emitLocalValRefWrite)
import Purust.CodeGen.Effect.RefBorrowEmit (emitBorrowedFieldCall, emitScalarRefReadExpr)
import Purust.CodeGen.Ir.Core (inferTypeExpr)
import Purust.CodeGen.TypeRepr (boxUnbox, freeVariables, localVarName)
import Purust.CodeGen.Types (ExprCtx)

emitPrimEffectArm :: ExprCtx -> BackendEffect NeutralExpr -> String
emitPrimEffectArm { emitExpr, renames, valueEnums, currentMod, allZeroArity, reuseContext, boxCtx, aritiesMap, globalClassFields, bound, alive } operation =
    let prefix = if currentMod == "Control_Monad_ST_Internal" then "crate::" else "Purs_Control_Monad_ST_Internal::"
        operand otherAlive value = boxUnbox renames valueEnums globalClassFields currentMod Any
          (inferTypeExpr currentMod aritiesMap globalClassFields bound value)
          (emitExpr renames valueEnums currentMod allZeroArity boxCtx Nothing aritiesMap globalClassFields bound otherAlive false value)
        intSTRef refExpr = localVarName refExpr >>= \nm -> case Map.lookup nm reuseContext.intRefVars of
          Just h | h.isST -> Just h
          _ -> Nothing
        valSTRef refExpr = localVarName refExpr >>= \nm -> case Map.lookup nm reuseContext.valRefVars of
          Just h | h.isST -> Just h
          _ -> Nothing
        hoistedSTRef refExpr = localVarName refExpr >>= \nm -> case Map.lookup nm reuseContext.hoistedRefs of
          Just h | h.isST -> Just h.cellVar
          _ -> Nothing
    in case operation of
      EffectRefRead reference | Just h <- intSTRef reference ->
        if reuseContext.targetUnboxedEffScalar == Just Int then h.valVar
        else "crate::mk_int(" <> h.valVar <> ")"
      EffectRefRead reference | Just h <- valSTRef reference ->
        emitLocalValRefRead reuseContext.targetUnboxedEffScalar h
      EffectRefWrite reference value | Just h <- intSTRef reference ->
        let valRaw = emitExpr renames valueEnums currentMod allZeroArity boxCtx Nothing aritiesMap globalClassFields bound alive false value
            valInt = boxUnbox renames valueEnums globalClassFields currentMod Int (inferTypeExpr currentMod aritiesMap globalClassFields bound value) valRaw
            markWr = case h.trackWritten of
              Just wv -> wv <> " = true; "
              Nothing -> ""
        in "{ let __rw_v: i64 = " <> valInt <> "; " <> h.valVar <> " = __rw_v; " <> markWr <> "crate::mk_int(__rw_v) }"
      EffectRefWrite reference value | Just h <- valSTRef reference ->
        emitLocalValRefWrite emitExpr renames valueEnums currentMod allZeroArity boxCtx aritiesMap globalClassFields bound alive h value
      EffectRefNew value -> prefix <> "Control_Monad_ST_Internal_new_now(" <> operand alive value <> ")"
      EffectRefRead reference ->
        emitScalarRefReadExpr emitExpr renames valueEnums currentMod allZeroArity reuseContext boxCtx aritiesMap globalClassFields bound alive true reference
      EffectRefWrite reference value ->
        let valCode = operand (Set.union alive (freeVariables reference)) value
        in case hoistedSTRef reference of
          Just cellVar -> prefix <> "Control_Monad_ST_Internal_write_cell_now(" <> valCode <> ", &" <> cellVar <> ")"
          Nothing -> case emitBorrowedFieldCall renames valueEnums currentMod reuseContext aritiesMap globalClassFields bound reference (\rArg -> prefix <> "Control_Monad_ST_Internal_write_ref_now(__rw_v, " <> rArg <> ")") of
            Just blk -> "{ let __rw_v = " <> valCode <> "; " <> blk <> " }"
            Nothing -> prefix <> "Control_Monad_ST_Internal_write_now(" <> valCode <> ", " <> operand alive reference <> ")"
