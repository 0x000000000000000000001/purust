-- | Inline emission for `Effect.Exception.catchException` and `Effect.Exception.try`.
module Purust.CodeGen.Effect.ExceptionEmit
  ( emitInlineCatchException
  ) where

import Prelude
import PureScript.Backend.Optimizer.Syntax (BackendSyntax(..))
import PureScript.Backend.Optimizer.Semantics (NeutralExpr(..))
import Purust.DataLayout (ValueEnums)
import PureScript.Backend.Optimizer.CoreFn (ExprType(..), Ident(..))
import Data.Array.NonEmpty as NonEmptyArray
import Data.Newtype (unwrap)
import Data.Tuple (Tuple(..))
import Data.Set as Set
import Data.Map as Map
import Data.Maybe (Maybe(..))
import Purust.CodeGen.Types (ReuseContext, EmitExprFn)
import Purust.CodeGen.TypeRepr (boxUnbox, stripCodegenWrappers, directCallName, freeVariables, sanitizeIdent)
import Purust.CodeGen.Ir.Core (inferTypeExpr)
import Purust.CodeGen.Ir.Analysis (stripEffectLambda, evalEffectCode)
import Purust.CodeGen.Array.Analysis (mayThrowInTryWith, executesInEffectBlockWith)

emitInlineCatchException ::
  EmitExprFn ->
  Map.Map String String ->
  ValueEnums ->
  String ->
  Set.Set String ->
  ReuseContext ->
  Map.Map String ExprType ->
  Map.Map String (Array (Tuple String ExprType)) ->
  Map.Map String ExprType ->
  Set.Set String ->
  NeutralExpr ->
  Array NeutralExpr ->
  Maybe String
emitInlineCatchException emitExpr renames valueEnums currentMod allZeroArity reuseContext aritiesMap globalClassFields bound alive fn args =
  case directCallName currentMod fn, args of
    Just "Effect_Exception_catchException", [ handler, action ] ->
      let
        exnPrefix = if currentMod == "Effect_Exception" then "crate::" else "Purs_Effect_Exception::"
        execEff effBound effAlive effExpr =
          let realEff = stripEffectLambda effExpr
          in if executesInEffectBlockWith reuseContext currentMod realEff then
               emitExpr renames valueEnums currentMod allZeroArity reuseContext Nothing aritiesMap globalClassFields effBound effAlive true realEff
             else
               evalEffectCode (boxUnbox renames valueEnums globalClassFields currentMod Any
                 (inferTypeExpr currentMod aritiesMap globalClassFields effBound realEff)
                 (emitExpr renames valueEnums currentMod allZeroArity reuseContext Nothing aritiesMap globalClassFields effBound effAlive false realEff))
        actionAlive = Set.union alive (freeVariables handler)
        actionCode = execEff bound actionAlive action
      in case stripCodegenWrappers handler of
        NeutralExpr (Abs params inner)
          | [ Tuple mbId lvl ] <- NonEmptyArray.toArray params ->
              let errName = case mbId of
                    Just (Ident n) -> sanitizeIdent n
                    Nothing -> "lvl_" <> show (unwrap lvl)
                  innerReal = stripEffectLambda inner
                  innerVars = freeVariables innerReal
                  handlerBound = if errName == "_" then bound else Map.insert errName Any bound
                  bindErr =
                    if errName /= "_" && Set.member errName innerVars
                      then "let mut " <> errName <> ": crate::UnknownType = __purust_exn_err;\n        "
                      else "drop(__purust_exn_err);\n        "
                  handlerCode = execEff handlerBound alive innerReal
              in Just
                ( "match " <> exnPrefix <> "purust_exception_try_fast(|| { " <> actionCode <> " }) {\n" <>
                  "    std::result::Result::Ok(__purust_exn_ok) => __purust_exn_ok,\n" <>
                  "    std::result::Result::Err(__purust_exn_err) => {\n        " <> bindErr <> handlerCode <> "\n    }\n}"
                )
        _ ->
          let handlerAlive = Set.union alive (freeVariables action)
              handlerRaw = emitExpr renames valueEnums currentMod allZeroArity reuseContext Nothing aritiesMap globalClassFields bound handlerAlive false handler
              handlerCode = boxUnbox renames valueEnums globalClassFields currentMod (Func [ Any ] Any) (inferTypeExpr currentMod aritiesMap globalClassFields bound handler) handlerRaw
          in Just
            ( "{\n    let __purust_exn_handler = " <> handlerCode <> ";\n" <>
              "    match " <> exnPrefix <> "purust_exception_try_fast(|| { " <> actionCode <> " }) {\n" <>
              "        std::result::Result::Ok(__purust_exn_ok) => __purust_exn_ok,\n" <>
              "        std::result::Result::Err(__purust_exn_err) => " <> evalEffectCode "(__purust_exn_handler)(__purust_exn_err)" <> ",\n" <>
              "    }\n}"
            )
    Just "Effect_Exception_try", [ action ]
      | Map.member "Data_Either_Right" aritiesMap && Map.member "Data_Either_Left" aritiesMap ->
        let
          exnPrefix = if currentMod == "Effect_Exception" then "crate::" else "Purs_Effect_Exception::"
          eitherPrefix = if currentMod == "Data_Either" then "crate::" else "Purs_Data_Either::"
          realAction = stripEffectLambda action
          actionCode =
            if executesInEffectBlockWith reuseContext currentMod realAction then
              emitExpr renames valueEnums currentMod allZeroArity reuseContext Nothing aritiesMap globalClassFields bound alive true realAction
            else
              evalEffectCode (boxUnbox renames valueEnums globalClassFields currentMod Any
                (inferTypeExpr currentMod aritiesMap globalClassFields bound realAction)
                (emitExpr renames valueEnums currentMod allZeroArity reuseContext Nothing aritiesMap globalClassFields bound alive false realAction))
        in if not (mayThrowInTryWith reuseContext currentMod realAction) then
             Just ("purust_core::Value::box_shared(std::rc::Rc::new(" <> eitherPrefix <> "Either::Right(" <> actionCode <> ")))")
           else
             Just
               ( "match " <> exnPrefix <> "purust_exception_try_fast(|| { " <> actionCode <> " }) {\n" <>
                 "    std::result::Result::Ok(__purust_exn_ok) => purust_core::Value::box_shared(std::rc::Rc::new(" <> eitherPrefix <> "Either::Right(__purust_exn_ok))),\n" <>
                 "    std::result::Result::Err(__purust_exn_err) => purust_core::Value::box_shared(std::rc::Rc::new(" <> eitherPrefix <> "Either::Left(__purust_exn_err))),\n" <>
                 "}"
               )
    _, _ -> Nothing
