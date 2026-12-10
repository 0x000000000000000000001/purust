-- | Iterative tail-recursion-modulo-cons (TRMC) spine lowering with Perceus in-place reuse.
module Purust.CodeGen.List.TrmcEmit
  ( tryEmitTopTrmcSpine
  ) where

import Prelude
import Control.Alternative (guard)
import PureScript.Backend.Optimizer.Syntax (BackendSyntax(..), BackendAccessor(..), BackendOperator(..), BackendOperator1(..), Pair(..))
import PureScript.Backend.Optimizer.Semantics (NeutralExpr(..))
import Purust.DataLayout (ValueEnums)
import PureScript.Backend.Optimizer.CoreFn (ExprType, Ident(..), ModuleName(..), Qualified(..))
import Data.String as String
import Data.String.CodeUnits as SCU
import Data.Array as Array
import Data.Array.NonEmpty as NonEmptyArray
import Data.Tuple (Tuple(..))
import Data.Set as Set
import Data.Map as Map
import Data.String.Pattern (Pattern(..), Replacement(..))
import Data.Maybe (Maybe(..))
import Purust.CodeGen.Types (ReuseContext, EmitExprFn)
import Purust.CodeGen.TypeRepr (codegenExprTypeWithValueEnums, boxUnbox, extractAllArgTypes, extractFinalRetType, exprChildren, boundNames, stripCodegenWrappers, directCallName, inlineLeadingJoins, localVarName, freeVariables, sanitizeIdent)
import Purust.CodeGen.Ir.Core (inferTypeExpr)

tryEmitTopTrmcSpine
  :: EmitExprFn -> Map.Map String String
  -> ValueEnums
  -> String
  -> Set.Set String
  -> ReuseContext
  -> Map.Map String ExprType
  -> Map.Map String (Array (Tuple String ExprType))
  -> Map.Map String ExprType
  -> String
  -> Array String
  -> Array ExprType
  -> ExprType
  -> NeutralExpr
  -> Maybe String
tryEmitTopTrmcSpine emitExpr renames valueEnums currentMod allZeroArity reuseContext aritiesMap globalClassFields bound identName deduped argTypes retType body = do
  p0Raw <- Array.index deduped 0
  p0Ty <- Array.index argTypes 0
  let p0 = sanitizeIdent p0Raw
      p0Repr = codegenExprTypeWithValueEnums valueEnums currentMod false p0Ty
      retRepr = codegenExprTypeWithValueEnums valueEnums currentMod true retType
  guard (p0 /= "_" && String.indexOf (Pattern "std::rc::Rc<") p0Repr == Just 0 && SCU.takeRight 1 p0Repr == ">" && retRepr == p0Repr)
  guard (not (Set.member p0 (boundNames body)))
  let innerAdt = SCU.dropRight 1 (SCU.drop 12 p0Repr)
      modOf mbM = case mbM of
        Just (ModuleName mn) -> String.replaceAll (Pattern ".") (Replacement "_") mn
        Nothing -> currentMod
      matchTagOnP0 e = case stripCodegenWrappers e of
        NeutralExpr (PrimOp (Op1 (OpIsTag (Qualified mbM (Ident cn))) a))
          | localVarName a == Just p0 -> Just { modName: modOf mbM, ctorName: sanitizeIdent cn }
        _ -> Nothing
      isFailExpr e = case stripCodegenWrappers e of
        NeutralExpr (Fail _) -> true
        _ -> false
      mentionsSelf e@(NeutralExpr syn) = case syn of
        Var _ -> directCallName currentMod e == Just identName
        _ -> Array.any mentionsSelf (exprChildren e)
      isFieldAcc tagMod tagCn idx e = case stripCodegenWrappers e of
        NeutralExpr (Accessor base (GetCtorField (Qualified mbM _) _ _ (Ident cn) _ fIdx)) ->
          localVarName base == Just p0 && modOf mbM == tagMod && sanitizeIdent cn == tagCn && fIdx == idx
        _ -> false
      isSelfRecCallOn tagMod tagCn idx e =
        let checkCall f as =
              directCallName currentMod f == Just identName
                && Array.length as == Array.length deduped
                && case Array.index as 0 of
                     Just a0 -> isFieldAcc tagMod tagCn idx a0
                     Nothing -> false
                && Array.all (\j -> case Array.index as j, Array.index deduped j of
                     Just aj, Just pj -> localVarName aj == Just (sanitizeIdent pj)
                     _, _ -> false) (Array.range 1 (Array.length deduped - 1))
        in case stripCodegenWrappers e of
          NeutralExpr (App f as) -> checkCall f (NonEmptyArray.toArray as)
          NeutralExpr (UncurriedApp f as) -> checkCall f as
          _ -> false
      tryBranchPair tag recArm baseArm = do
        guard (not (mentionsSelf baseArm))
        case stripCodegenWrappers recArm of
          NeutralExpr (CtorSaturated (Qualified mbC _) _ _ (Ident cn) fields)
            | modOf mbC == tag.modName && sanitizeIdent cn == tag.ctorName && Array.length fields >= 2 -> do
                let nFields = Array.length fields
                    recIdxs = Array.filter (\i -> case Array.index fields i of
                      Just (Tuple _ fe) -> isSelfRecCallOn tag.modName tag.ctorName i fe
                      Nothing -> false) (Array.range 0 (nFields - 1))
                case recIdxs of
                  [ recIdx ] -> do
                    let otherOk = Array.all (\i -> i == recIdx || case Array.index fields i of
                          Just (Tuple _ fe) -> isFieldAcc tag.modName tag.ctorName i fe
                          Nothing -> false) (Array.range 0 (nFields - 1))
                    guard otherOk
                    ctorTy <- Map.lookup (tag.modName <> "_" <> tag.ctorName) aritiesMap
                    let ctorArgTys = extractAllArgTypes ctorTy
                    guard (Array.length ctorArgTys == nFields)
                    guard (codegenExprTypeWithValueEnums valueEnums currentMod false (extractFinalRetType ctorTy) == p0Repr)
                    recFieldTy <- Array.index ctorArgTys recIdx
                    guard (codegenExprTypeWithValueEnums valueEnums currentMod false recFieldTy == p0Repr)
                    let sibIdxs = Array.filter (_ /= recIdx) (Array.range 0 (nFields - 1))
                        sibTys = Array.mapMaybe (\i -> map (codegenExprTypeWithValueEnums valueEnums currentMod false) (Array.index ctorArgTys i)) sibIdxs
                    guard (Array.length sibTys == Array.length sibIdxs)
                    pure { tag, recIdx, nFields, sibIdxs, sibTys, baseArm }
                  _ -> Nothing
          _ -> Nothing
  spec <- case stripCodegenWrappers (inlineLeadingJoins body) of
    NeutralExpr (Branch bs def) -> case NonEmptyArray.toArray bs of
      [ Pair c1 a1 ] -> do
        t1 <- matchTagOnP0 c1
        tryBranchPair t1 a1 def
      [ Pair c1 a1, Pair c2 a2 ] | isFailExpr def ->
        case matchTagOnP0 c1 >>= \t1 -> tryBranchPair t1 a1 a2 of
          Just r -> Just r
          Nothing -> matchTagOnP0 c2 >>= \t2 -> tryBranchPair t2 a2 a1
      _ -> Nothing
    _ -> Nothing
  let baseUsesP0 = Set.member p0 (freeVariables spec.baseArm)
  mbDummy <- if baseUsesP0 then map Just (Map.lookup innerAdt reuseContext.localTakeDummies) else Just Nothing
  let baseRaw = emitExpr renames valueEnums currentMod allZeroArity reuseContext Nothing aritiesMap globalClassFields bound Set.empty false spec.baseArm
      baseTy = inferTypeExpr currentMod aritiesMap globalClassFields bound spec.baseArm
      baseCode = boxUnbox renames valueEnums globalClassFields currentMod retType baseTy baseRaw
      ctorPath = innerAdt <> "::" <> spec.tag.ctorName
      mutPatArgs = String.joinWith ", " (map (\i -> if i == spec.recIdx then "__trmc_next" else "_") (Array.range 0 (spec.nFields - 1)))
      refPatArgs = String.joinWith ", " (map (\i -> if i == spec.recIdx then "ref __trmc_next" else "ref __trmc_f_" <> show i) (Array.range 0 (spec.nFields - 1)))
      rebuildArgs = String.joinWith ", " (map (\i -> if i == spec.recIdx then "__trmc_res" else "__trmc_f_" <> show i) (Array.range 0 (spec.nFields - 1)))
      frameTy = case spec.sibTys of
        [ t0 ] -> t0
        ts -> "(" <> String.joinWith ", " ts <> ")"
      framePush = case spec.sibIdxs of
        [ i0 ] -> "__trmc_f_" <> show i0 <> ".clone()"
        is -> "(" <> String.joinWith ", " (map (\i -> "__trmc_f_" <> show i <> ".clone()") is) <> ")"
      framePat = case spec.sibIdxs of
        [ i0 ] -> "__trmc_f_" <> show i0
        is -> "(" <> String.joinWith ", " (map (\i -> "__trmc_f_" <> show i) is) <> ")"
      dummyDecl = case mbDummy of
        Just d -> "    std::thread_local! { static __TRMC_DUMMY: std::rc::Rc<" <> innerAdt <> "> = std::rc::Rc::new(" <> d <> "); }\n"
        Nothing -> ""
      leafUnique = case mbDummy of
        Just _ -> "            let mut " <> p0 <> " = std::mem::replace(__trmc_cur, __TRMC_DUMMY.with(std::rc::Rc::clone));\n            *__trmc_cur = " <> baseCode <> ";\n"
        Nothing -> "            *__trmc_cur = " <> baseCode <> ";\n"
      leafShared = if baseUsesP0
        then "            let mut __trmc_res = { let mut " <> p0 <> " = std::rc::Rc::clone(__trmc_scan); " <> baseCode <> " };\n"
        else "            let mut __trmc_res = " <> baseCode <> ";\n"
  pure $
    "    if !matches!((" <> p0 <> ").as_ref(), " <> ctorPath <> "(..)) {\n" <>
    "        return " <> baseCode <> ";\n" <>
    "    }\n" <>
    dummyDecl <>
    "    let mut __trmc_head = " <> p0 <> ";\n" <>
    "    let mut __trmc_cur: &mut std::rc::Rc<" <> innerAdt <> "> = &mut __trmc_head;\n" <>
    "    loop {\n" <>
    "        if !matches!(__trmc_cur.as_ref(), " <> ctorPath <> "(..)) {\n" <>
    leafUnique <>
    "            break;\n" <>
    "        }\n" <>
    "        if std::rc::Rc::strong_count(__trmc_cur) == 1 {\n" <>
    "            match std::rc::Rc::get_mut({ __trmc_cur }).unwrap() {\n" <>
    "                " <> ctorPath <> "(" <> mutPatArgs <> ") => { __trmc_cur = __trmc_next; }\n" <>
    "                _ => unreachable!(),\n" <>
    "            }\n" <>
    "        } else {\n" <>
    "            let mut __trmc_frames: std::vec::Vec<" <> frameTy <> "> = std::vec::Vec::new();\n" <>
    "            let mut __trmc_scan: &std::rc::Rc<" <> innerAdt <> "> = __trmc_cur;\n" <>
    "            while let " <> ctorPath <> "(" <> refPatArgs <> ") = *__trmc_scan.as_ref() {\n" <>
    "                __trmc_frames.push(" <> framePush <> ");\n" <>
    "                __trmc_scan = __trmc_next;\n" <>
    "            }\n" <>
    leafShared <>
    "            for " <> framePat <> " in __trmc_frames.into_iter().rev() {\n" <>
    "                __trmc_res = std::rc::Rc::new(" <> ctorPath <> "(" <> rebuildArgs <> "));\n" <>
    "            }\n" <>
    "            *__trmc_cur = __trmc_res;\n" <>
    "            break;\n" <>
    "        }\n" <>
    "    }\n" <>
    "    __trmc_head"
