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
import Purust.CodeGen.Ir.Core (inferTypeExpr)
import Purust.CodeGen.TypeRepr (boxUnbox, codegenExprTypeWithValueEnums, freeVariables, localVarName)
import Purust.CodeGen.Types (ExprCtx)

emitPrimEffectArm :: ExprCtx -> BackendEffect NeutralExpr -> String
emitPrimEffectArm { emitExpr, renames, valueEnums, currentMod, allZeroArity, reuseContext, aritiesMap, globalClassFields, bound, alive } operation =
    let prefix = if currentMod == "Control_Monad_ST_Internal" then "crate::" else "Purs_Control_Monad_ST_Internal::"
        operand otherAlive value = boxUnbox renames valueEnums globalClassFields currentMod Any
          (inferTypeExpr currentMod aritiesMap globalClassFields bound value)
          (emitExpr renames valueEnums currentMod allZeroArity reuseContext Nothing aritiesMap globalClassFields bound otherAlive false value)
        intSTRef refExpr = localVarName refExpr >>= \nm -> case Map.lookup nm reuseContext.intRefVars of
          Just h | h.isST -> Just h
          _ -> Nothing
        valSTRef refExpr = localVarName refExpr >>= \nm -> case Map.lookup nm reuseContext.valRefVars of
          Just h | h.isST -> Just h
          _ -> Nothing
        hoistedSTRef refExpr = localVarName refExpr >>= \nm -> case Map.lookup nm reuseContext.hoistedRefs of
          Just h | h.isST -> Just h.cellVar
          _ -> Nothing
        borrowedSTRef refExpr = case localVarName refExpr of
          Just nm | codegenExprTypeWithValueEnums valueEnums currentMod false (inferTypeExpr currentMod aritiesMap globalClassFields bound refExpr) == "crate::UnknownType" ->
            Just nm
          _ -> Nothing
    in case operation of
      EffectRefRead reference | Just h <- intSTRef reference ->
        "crate::mk_int(" <> h.valVar <> ")"
      EffectRefRead reference | Just h <- valSTRef reference ->
        h.valVar <> ".clone()"
      EffectRefWrite reference value | Just h <- intSTRef reference ->
        let valRaw = emitExpr renames valueEnums currentMod allZeroArity reuseContext Nothing aritiesMap globalClassFields bound alive false value
            valInt = boxUnbox renames valueEnums globalClassFields currentMod Int (inferTypeExpr currentMod aritiesMap globalClassFields bound value) valRaw
            markWr = case h.trackWritten of
              Just wv -> wv <> " = true; "
              Nothing -> ""
        in "{ let __rw_v: i64 = " <> valInt <> "; " <> h.valVar <> " = __rw_v; " <> markWr <> "crate::mk_int(__rw_v) }"
      EffectRefWrite reference value | Just h <- valSTRef reference ->
        "{ let __rw_v: crate::UnknownType = " <> operand alive value <> "; " <> h.valVar <> " = __rw_v.clone(); __rw_v }"
      _ ->
        let call = case operation of
              EffectRefNew value -> "Control_Monad_ST_Internal_new_now(" <> operand alive value <> ")"
              EffectRefRead reference -> case hoistedSTRef reference of
                Just cellVar -> "Control_Monad_ST_Internal_read_cell_now(&" <> cellVar <> ")"
                Nothing -> case borrowedSTRef reference of
                  Just nm -> "Control_Monad_ST_Internal_read_ref_now(&" <> nm <> ")"
                  Nothing -> "Control_Monad_ST_Internal_read_now(" <> operand alive reference <> ")"
              EffectRefWrite reference value ->
                let valCode = operand (Set.union alive (freeVariables reference)) value
                in case hoistedSTRef reference of
                  Just cellVar -> "Control_Monad_ST_Internal_write_cell_now(" <> valCode <> ", &" <> cellVar <> ")"
                  Nothing -> case borrowedSTRef reference of
                    Just nm -> "Control_Monad_ST_Internal_write_ref_now(" <> valCode <> ", &" <> nm <> ")"
                    Nothing -> "Control_Monad_ST_Internal_write_now(" <> valCode <> ", " <> operand alive reference <> ")"
        in prefix <> call
