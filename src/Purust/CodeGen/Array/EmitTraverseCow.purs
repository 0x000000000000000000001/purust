-- | Pure-preflight copy-on-write in-place lowering for `TraverseArray { kind: ArrayMonadMaybe }`.
module Purust.CodeGen.Array.EmitTraverseCow
  ( tryEmitCowTraverseMaybe
  ) where

import Prelude
import Control.Alternative (guard)
import Data.Array as Array
import Data.Array.NonEmpty as NonEmptyArray
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe, isJust, isNothing)
import Data.Set as Set
import Data.String as String
import Data.String.Pattern (Pattern(..), Replacement(..))
import Data.Tuple (Tuple(..))
import PureScript.Backend.Optimizer.CoreFn (ExprType(..), Ident(..), ModuleName(..), Qualified(..))
import PureScript.Backend.Optimizer.Semantics (NeutralExpr(..))
import PureScript.Backend.Optimizer.Syntax (BackendSyntax(..), Pair(..))
import Purust.CodeGen.Array.Analysis (executesInEffectBlockWith, onlyBorrowedRefValUses, pureExprMayThrowWith)
import Purust.CodeGen.Ir.Analysis (argLoopContext, continuesLoop, evalEffectCode, extractFusedPeekBranchGuarded)
import Purust.CodeGen.Ir.Core (alwaysDiverges, inferTypeExpr, shadowReuseVars)
import Purust.CodeGen.TypeRepr (arrayIntrinsicCall, boundNames, boxUnbox, codegenExprTypeWithValueEnums, exprChildren, extractAbsParams, extractAllArgTypes, freeVariables, localVarName, sanitizeIdent, stripCodegenWrappers, unwrapType)
import Purust.CodeGen.Types (ArrayIntrinsic(..), ArrayMonadKind(..), ExprCtx, LoopContext, UnboxedRetKind(..))

hasEffectSyntax :: NeutralExpr -> Boolean
hasEffectSyntax e = case stripCodegenWrappers e of
  NeutralExpr (EffectBind _ _ _ _) -> true
  NeutralExpr (EffectPure _) -> true
  NeutralExpr (EffectDefer _) -> true
  NeutralExpr (PrimEffect _) -> true
  NeutralExpr (UncurriedEffectAbs _ _) -> true
  NeutralExpr (UncurriedEffectApp _ _) -> true
  _ -> Array.any hasEffectSyntax (exprChildren e)

isMaybeNothingCtor :: String -> NeutralExpr -> Boolean
isMaybeNothingCtor currentMod e = case stripCodegenWrappers e of
  NeutralExpr (CtorSaturated (Qualified mbM _) _ _ (Ident cn) fs) ->
    let m = case mbM of
          Just (ModuleName mn) -> String.replaceAll (Pattern ".") (Replacement "_") mn
          Nothing -> currentMod
    in m == "Data_Maybe" && sanitizeIdent cn == "Nothing" && Array.null fs
  _ -> false

extractMaybeJustCtor :: String -> NeutralExpr -> Maybe NeutralExpr
extractMaybeJustCtor currentMod e = case stripCodegenWrappers e of
  NeutralExpr (CtorSaturated (Qualified mbM _) _ _ (Ident cn) [ Tuple _ v ]) ->
    let m = case mbM of
          Just (ModuleName mn) -> String.replaceAll (Pattern ".") (Replacement "_") mn
          Nothing -> currentMod
    in if m == "Data_Maybe" && sanitizeIdent cn == "Just" then Just v else Nothing
  _ -> Nothing

extractGuardedStep
  :: String
  -> NeutralExpr
  -> Maybe { failCond :: NeutralExpr, invertCond :: Boolean, updateExpr :: NeutralExpr }
extractGuardedStep currentMod stepBody = case stripCodegenWrappers stepBody of
  NeutralExpr (Branch bs def) -> case NonEmptyArray.toArray bs of
    [ Pair cond arm1 ] ->
      if isMaybeNothingCtor currentMod arm1 then
        map (\upd -> { failCond: cond, invertCond: false, updateExpr: upd }) (extractMaybeJustCtor currentMod def)
      else if isMaybeNothingCtor currentMod def then
        map (\upd -> { failCond: cond, invertCond: true, updateExpr: upd }) (extractMaybeJustCtor currentMod arm1)
      else Nothing
    _ -> Nothing
  _ -> Nothing

tryEmitCowTraverseMaybe
  :: ExprCtx
  -> String
  -> Map.Map String ExprType
  -> Maybe LoopContext
  -> NeutralExpr
  -> NeutralExpr
  -> Maybe String
tryEmitCowTraverseMaybe { emitExpr, renames, valueEnums, currentMod, allZeroArity, reuseContext, boxCtx, mbLoop, aritiesMap, globalClassFields, bound, alive, inEffectBlock } name newBound newMbLoop val body = do
  guard (not (isJust reuseContext.targetArrayPush))
  guard (isNothing reuseContext.inPlaceCompact)
  guard (isNothing reuseContext.activeArena)
  guard (Map.member "Data_Maybe_Just" aritiesMap && Map.member "Data_Maybe_Nothing" aritiesMap)
  spec <- case stripCodegenWrappers val of
    NeutralExpr (App fn args) -> arrayIntrinsicCall currentMod inEffectBlock fn (NonEmptyArray.toArray args)
    NeutralExpr (UncurriedApp fn args) -> arrayIntrinsicCall currentMod inEffectBlock fn args
    _ -> Nothing
  { fExpr, arrExpr } <- case spec of
    TraverseArray { kind: ArrayMonadMaybe, withIndex: false, fn, arr } -> Just { fExpr: fn, arrExpr: arr }
    _ -> Nothing
  arrNm <- localVarName arrExpr
  guard (arrNm /= name)
  guard (not (Set.member arrNm reuseContext.borrowedRefValVars))
  guard (not (Set.member arrNm reuseContext.borrowedAdtVars))
  guard (not (Set.member arrNm reuseContext.borrowedRcAdtVars))
  guard (not (Set.member arrNm reuseContext.borrowedStrVars))
  guard (not (Set.member arrNm reuseContext.stackStrVars))
  guard (not (Map.member arrNm reuseContext.unboxedVars))
  guard (not (Map.member arrNm reuseContext.unboxedRecStateVars))
  guard (not (Map.member arrNm reuseContext.snocVecParams))
  guard (not (Map.member arrNm reuseContext.snocStrParams))
  guard (not (Map.member arrNm reuseContext.stackListParams))
  guard (not (Map.member arrNm reuseContext.twoListQueues))
  guard (not (Map.member arrNm reuseContext.worklistStrIntParams))
  guard (not (Map.member arrNm reuseContext.intSTArrVars))
  guard (not (Map.member arrNm reuseContext.intArraySliceVars))
  guard (not (Map.member arrNm reuseContext.numArraySliceVars))
  guard (not (Map.member arrNm reuseContext.boxedArraySliceVars))
  guard (not (Map.member arrNm reuseContext.adtArraySliceVars))
  guard (not (Map.member arrNm reuseContext.directRecPtrVars))
  guard (not (Map.member arrNm reuseContext.scalarizedRecExitVars))
  guard (not (Map.member arrNm reuseContext.borrowedTupleVars))
  guard (not (Map.member arrNm reuseContext.linearLoopMaps))
  guard (not (Map.member arrNm reuseContext.flatMapVars))
  guard (not (Map.member arrNm reuseContext.intRefVars))
  let arrTy = inferTypeExpr currentMod aritiesMap globalClassFields bound arrExpr
  guard (codegenExprTypeWithValueEnums valueEnums currentMod false arrTy == "crate::UnknownType")
  let fieldVar = "__purust_ctrav_" <> name
  guard (not (Set.member fieldVar (boundNames body)))
  guard (not (Set.member fieldVar (freeVariables body)))
  guard (not (Set.member fieldVar alive))
  br <- extractFusedPeekBranchGuarded name fieldVar body
  guard (isNothing br.guard)
  let ajAlive = case reuseContext.altFailJoin of
        Just aj -> aj.fbAlive
        Nothing -> Set.empty
  guard (not (Set.member arrNm alive))
  guard (not (Set.member arrNm ajAlive))
  guard (not (Set.member arrNm (freeVariables fExpr)))
  guard (not (Set.member arrNm (freeVariables br.justArm)))
  Tuple params stepBody <- extractAbsParams 1 fExpr
  elParam <- Array.index params 0
  guard (elParam /= "_" && elParam /= arrNm && elParam /= fieldVar)
  step <- extractGuardedStep currentMod stepBody
  guard (not (hasEffectSyntax step.failCond))
  guard (not (hasEffectSyntax step.updateExpr))
  guard (not (pureExprMayThrowWith currentMod step.failCond))
  guard (onlyBorrowedRefValUses currentMod reuseContext.stWorkerSpecs elParam step.failCond)
  let argTys = extractAllArgTypes (inferTypeExpr currentMod aritiesMap globalClassFields bound fExpr)
      elTy0 = fromMaybe Any (Array.index argTys 0)
      elTy = case unwrapType elTy0 of
        Any -> case unwrapType arrTy of
          Array elemT -> case unwrapType elemT of
            Record (Row _ Nothing) -> elemT
            _ -> elTy0
          _ -> elTy0
        _ -> elTy0
  guard (codegenExprTypeWithValueEnums valueEnums currentMod false elTy == "crate::UnknownType")
  let loopBound = Map.insert elParam elTy bound
      outElemTy = inferTypeExpr currentMod aritiesMap globalClassFields loopBound step.updateExpr
  guard (unwrapType outElemTy /= Int && unwrapType outElemTy /= Number)
  let outerStepFree = Set.delete elParam (freeVariables stepBody)
      justFvs = freeVariables br.justArm
      nothingFvs = freeVariables br.nothingArm
      preflightAlive = Set.unions [ alive, ajAlive, justFvs, nothingFvs, outerStepFree ]
      preflightReuse0 = shadowReuseVars [ elParam ] boxCtx
      preflightReuse = preflightReuse0 { borrowedRefValVars = Set.insert elParam preflightReuse0.borrowedRefValVars }
      condRaw = emitExpr renames valueEnums currentMod allZeroArity preflightReuse (argLoopContext mbLoop) aritiesMap globalClassFields loopBound preflightAlive false step.failCond
      condBool = boxUnbox renames valueEnums globalClassFields currentMod Boolean (inferTypeExpr currentMod aritiesMap globalClassFields loopBound step.failCond) condRaw
      failTest = if step.invertCond then "!(" <> condBool <> ")" else condBool
      updReuse = shadowReuseVars [ elParam ] boxCtx
      updAlive = Set.delete elParam (Set.unions [ alive, ajAlive, justFvs, Set.delete elParam (freeVariables step.updateExpr) ])
      updRaw = emitExpr renames valueEnums currentMod allZeroArity updReuse (argLoopContext mbLoop) aritiesMap globalClassFields loopBound updAlive false step.updateExpr
      updVal = boxUnbox renames valueEnums globalClassFields currentMod Any outElemTy updRaw
      fallbackAlive = Set.unions [ alive, ajAlive, justFvs, nothingFvs ]
      fallbackCode = emitExpr renames valueEnums currentMod allZeroArity (boxCtx { targetUnboxedRet = Just (UnboxedMaybe Any) }) (argLoopContext mbLoop) aritiesMap globalClassFields bound fallbackAlive false val
      resArrTy = case unwrapType outElemTy of
        Record (Row _ Nothing) -> Array outElemTy
        _ -> case unwrapType arrTy of
          Array _ -> arrTy
          _ -> Any
      justBound = Map.insert fieldVar resArrTy bound
      justReuse = shadowReuseVars [ fieldVar ] reuseContext
      branchExprTy = inferTypeExpr currentMod aritiesMap globalClassFields newBound body
      genArm armReuse armBound armExpr =
        if continuesLoop currentMod newMbLoop armExpr || alwaysDiverges armExpr || isJust armReuse.targetUnboxedRet || isJust armReuse.targetUnboxedEffScalar || isJust armReuse.altFailJoin then
          emitExpr renames valueEnums currentMod allZeroArity armReuse newMbLoop aritiesMap globalClassFields armBound alive inEffectBlock armExpr
        else if inEffectBlock then
          if executesInEffectBlockWith armReuse currentMod armExpr then
            emitExpr renames valueEnums currentMod allZeroArity armReuse newMbLoop aritiesMap globalClassFields armBound alive true armExpr
          else
            let raw = emitExpr renames valueEnums currentMod allZeroArity armReuse newMbLoop aritiesMap globalClassFields armBound alive false armExpr
            in evalEffectCode (boxUnbox renames valueEnums globalClassFields currentMod Any (inferTypeExpr currentMod aritiesMap globalClassFields armBound armExpr) raw)
        else
          let raw = emitExpr renames valueEnums currentMod allZeroArity armReuse newMbLoop aritiesMap globalClassFields armBound alive false armExpr
          in boxUnbox renames valueEnums globalClassFields currentMod branchExprTy (inferTypeExpr currentMod aritiesMap globalClassFields armBound armExpr) raw
      justCode = genArm justReuse justBound br.justArm
      nothingCode = genArm reuseContext bound br.nothingArm
  pure $
    "{\n" <>
    "    let __cow_trav_res: std::option::Option<crate::UnknownType> = if let std::option::Option::Some(__cow_sl) = (&" <> arrNm <> ").boxed_array_slice_now() {\n" <>
    "        let mut __cow_ok = true;\n" <>
    "        for __cow_el in __cow_sl.iter() {\n" <>
    "            let " <> elParam <> ": &crate::UnknownType = __cow_el;\n" <>
    "            if " <> failTest <> " { __cow_ok = false; break; }\n" <>
    "        }\n" <>
    "        if __cow_ok {\n" <>
    "            let __cow_owned = std::mem::replace(&mut " <> arrNm <> ", purust_core::Value::Unit);\n" <>
    "            match __cow_owned {\n" <>
    "                purust_core::Value::Array(mut __cow_rc) => if let std::option::Option::Some(__cow_vec) = std::rc::Rc::get_mut(&mut __cow_rc) {\n" <>
    "                    for __cow_slot in __cow_vec.iter_mut() {\n" <>
    "                        let mut " <> elParam <> " = std::mem::replace(__cow_slot, purust_core::Value::Unit);\n" <>
    "                        *__cow_slot = " <> updVal <> ";\n" <>
    "                    }\n" <>
    "                    std::option::Option::Some(purust_core::Value::Array(__cow_rc))\n" <>
    "                } else {\n" <>
    "                    let mut __cow_out: std::vec::Vec<crate::UnknownType> = std::vec::Vec::with_capacity(__cow_rc.len());\n" <>
    "                    for __cow_ref in __cow_rc.iter() {\n" <>
    "                        let mut " <> elParam <> " = __cow_ref.clone();\n" <>
    "                        __cow_out.push(" <> updVal <> ");\n" <>
    "                    }\n" <>
    "                    std::option::Option::Some(crate::mk_array(__cow_out))\n" <>
    "                },\n" <>
    "                _ => unreachable!(),\n" <>
    "            }\n" <>
    "        } else {\n" <>
    "            std::option::Option::None\n" <>
    "        }\n" <>
    "    } else {\n" <>
    "        " <> fallbackCode <> "\n" <>
    "    };\n" <>
    "    if let std::option::Option::Some(mut " <> fieldVar <> ") = __cow_trav_res {\n" <>
    "        " <> justCode <> "\n" <>
    "    } else {\n" <>
    "        " <> nothingCode <> "\n" <>
    "    }\n" <>
    "}"
