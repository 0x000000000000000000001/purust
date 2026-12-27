-- | Pre-loop slice bounds-check elision emitters for ST.for and ST.while loops.
module Purust.CodeGen.Loop.SliceBceEffectEmit
  ( tryWrapForSliceBce
  , tryWrapWhileSliceBce
  ) where

import Prelude
import Control.Alternative (guard)
import Data.Array as Array
import Data.Array.NonEmpty as NonEmptyArray
import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (Maybe(..), isNothing)
import Data.Set (Set)
import Data.Set as Set
import Data.Tuple (Tuple(..))
import PureScript.Backend.Optimizer.CoreFn (ExprType(..), Literal(..))
import PureScript.Backend.Optimizer.Semantics (NeutralExpr(..))
import PureScript.Backend.Optimizer.Syntax (BackendEffect(..), BackendSyntax(..), Pair(..))
import Purust.CodeGen.Array.Analysis (executesInEffectBlockWith, inferEffectScalarLeafTyWith)
import Purust.CodeGen.Ir.Analysis (wrapColdFallback)
import Purust.CodeGen.Ir.Core (inferTypeExpr)
import Purust.CodeGen.Loop.SliceBceAnalysis (matchLimitGuard, scanArmSliceReads, sliceVarsOf)
import Purust.CodeGen.Loop.SliceBceEmit (buildBceGuard, isNonEmptyScan, limitExprCode, matchVarPlusPosConst, mkArmBceCtx)
import Purust.CodeGen.ReuseContextOps (borrowValueLocalExpr)
import Purust.CodeGen.TypeRepr (boxUnbox, directCallName, exprChildren, freeVariables, localIdentOf, localVarName, stripCodegenWrappers, unwrapType)
import Purust.CodeGen.Types (EmitExprFn, ReuseContext)
import Purust.DataLayout (ValueEnums)

tryWrapForSliceBce
  :: String
  -> ReuseContext
  -> Map String ExprType
  -> String
  -> NeutralExpr
  -> (ReuseContext -> String)
  -> String
  -> Maybe String
tryWrapForSliceBce currentMod r loopBound idxName innerReal emitForLoop fallbackLoop = do
  let sliceMap = sliceVarsOf r
  guard (not r.devMode && isNothing r.sliceBce && idxName /= "_" && not (Map.isEmpty sliceMap))
  let invVars = Set.fromFoldable $ Array.mapMaybe (\(Tuple nm ty) ->
        if nm /= "_" && nm /= idxName && unwrapType ty == Int
           && not (Map.member nm sliceMap) && not (Map.member nm r.intSTArrVars)
           && not (Map.member nm r.intRefVars) && not (Map.member nm r.valRefVars)
          then Just nm else Nothing
      ) (Map.toUnfoldable loopBound :: Array (Tuple String ExprType))
      scan = scanArmSliceReads currentMod sliceMap (Set.singleton idxName) invVars Nothing (-1) innerReal
  guard (isNonEmptyScan scan)
  let built = buildBceGuard identity idxName "__purust_for_lo" "__purust_for_hi" true sliceMap scan
      bce = mkArmBceCtx idxName Set.empty invVars (Set.singleton idxName) 1 built.baseVarMap scan
      fastCode = emitForLoop (r { sliceBce = Just bce })
  pure $
    "if " <> built.guardExpr <> " {\n" <>
    built.baseDecls <>
    "        " <> fastCode <> "\n" <>
    "    } else {\n" <>
    "        " <> wrapColdFallback fallbackLoop <> "\n" <>
    "    }"

matchSTRefRead :: String -> NeutralExpr -> Maybe String
matchSTRefRead currentMod e = case stripCodegenWrappers e of
  NeutralExpr (EffectDefer inner) -> matchSTRefRead currentMod inner
  NeutralExpr (PrimEffect (EffectRefRead refE)) -> localVarName refE
  NeutralExpr (App fn args)
    | directCallName currentMod fn == Just "Control_Monad_ST_Internal_read"
    , [ refE ] <- NonEmptyArray.toArray args -> localVarName refE
  NeutralExpr (UncurriedEffectApp fn [ refE ])
    | directCallName currentMod fn == Just "Control_Monad_ST_Internal_read" -> localVarName refE
  _ -> Nothing

matchSTRefWrite :: String -> NeutralExpr -> Maybe { ref :: String, val :: NeutralExpr }
matchSTRefWrite currentMod e = case stripCodegenWrappers e of
  NeutralExpr (EffectDefer inner) -> matchSTRefWrite currentMod inner
  NeutralExpr (PrimEffect (EffectRefWrite refE valE)) ->
    map (\r -> { ref: r, val: valE }) (localVarName refE)
  NeutralExpr (App fn args)
    | directCallName currentMod fn == Just "Control_Monad_ST_Internal_write"
    , [ valE, refE ] <- NonEmptyArray.toArray args ->
        map (\r -> { ref: r, val: valE }) (localVarName refE)
  NeutralExpr (UncurriedEffectApp fn [ valE, refE ])
    | directCallName currentMod fn == Just "Control_Monad_ST_Internal_write" ->
        map (\r -> { ref: r, val: valE }) (localVarName refE)
  _ -> Nothing

checkRefWritesOnlyStep :: String -> String -> String -> NeutralExpr -> { ok :: Boolean, maxStep :: Int }
checkRefWritesOnlyStep currentMod rVar idxLocal = go Map.empty
  where
  failRes = { ok: false, maxStep: 0 }
  okRes = { ok: true, maxStep: 0 }
  merge a b = { ok: a.ok && b.ok, maxStep: max a.maxStep b.maxStep }
  resolveStep aliases e = case matchVarPlusPosConst idxLocal e of
    Just step -> Just step
    Nothing -> localVarName e >>= flip Map.lookup aliases
  go aliases e@(NeutralExpr syn) = case matchSTRefRead currentMod e of
    Just rv | rv == rVar -> okRes
    _ -> case matchSTRefWrite currentMod e of
      Just w | w.ref == rVar ->
        if Set.member rVar (freeVariables w.val) then failRes
        else case resolveStep aliases w.val of
          Just step -> { ok: true, maxStep: step }
          Nothing -> failRes
      _ -> case syn of
        Local mbId lvl -> if localIdentOf mbId lvl == rVar then failRes else okRes
        Let mbId lvl val body ->
          let nm = localIdentOf mbId lvl
              rv = go aliases val
              aliases' = case matchVarPlusPosConst idxLocal val of
                Just k | nm /= idxLocal && nm /= rVar -> Map.insert nm k aliases
                _ -> Map.delete nm aliases
          in if nm == rVar then rv
             else if nm == idxLocal then if Set.member rVar (freeVariables body) then failRes else rv
             else merge rv (go aliases' body)
        EffectBind mbId lvl val body ->
          let nm = localIdentOf mbId lvl
              rv = go aliases val
              aliases' = Map.delete nm aliases
          in if nm == rVar then rv
             else if nm == idxLocal then if Set.member rVar (freeVariables body) then failRes else rv
             else merge rv (go aliases' body)
        Abs _ _ -> if Set.member rVar (freeVariables e) then failRes else okRes
        UncurriedAbs _ _ -> if Set.member rVar (freeVariables e) then failRes else okRes
        UncurriedEffectAbs _ _ -> if Set.member rVar (freeVariables e) then failRes else okRes
        LetRec _ _ _ -> if Set.member rVar (freeVariables e) then failRes else okRes
        _ -> Array.foldl (\acc ch -> merge acc (go aliases ch)) okRes (exprChildren e)

onlySafeEffectsForRef :: String -> String -> NeutralExpr -> Boolean
onlySafeEffectsForRef currentMod rVar = go
  where
  safeFn nm =
    nm == "Data_Array_unsafeIndexImpl"
      || nm == "Data_Array_ST_poke"
      || nm == "Data_Array_ST_pokeImpl"
      || nm == "Data_Array_ST_peek"
      || nm == "Data_Array_ST_peekImpl"
      || nm == "Data_Array_ST_Partial_poke"
      || nm == "Data_Array_ST_Partial_pokeImpl"
      || nm == "Data_Array_ST_Partial_peek"
      || nm == "Data_Array_ST_Partial_peekImpl"
      || nm == "Data_Array_ST_push"
      || nm == "Data_Array_ST_pushAll"
      || nm == "Data_Array_ST_pushAllImpl"
  go e@(NeutralExpr syn) = case matchSTRefRead currentMod e of
    Just _ -> true
    Nothing -> case matchSTRefWrite currentMod e of
      Just w -> w.ref == rVar && go w.val
      Nothing -> case syn of
        Lit _ -> true
        Local _ _ -> true
        Var _ -> true
        Typed _ inner -> go inner
        PrimOp _ -> Array.all go (exprChildren e)
        Accessor base _ -> go base
        Let _ _ val body -> go val && go body
        Branch pairs fb -> Array.all (\(Pair c a) -> go c && go a) (NonEmptyArray.toArray pairs) && go fb
        EffectPure inner -> go inner
        EffectBind _ _ val body -> go val && go body
        EffectDefer inner -> go inner
        App fn args -> case directCallName currentMod fn of
          Just nm | safeFn nm -> Array.all go (NonEmptyArray.toArray args)
          _ -> false
        UncurriedApp fn args -> case directCallName currentMod fn of
          Just nm | safeFn nm -> Array.all go args
          _ -> false
        UncurriedEffectApp fn args -> case directCallName currentMod fn of
          Just nm | safeFn nm -> Array.all go args
          _ -> false
        _ -> false

refNeverWrittenOrEscaped :: String -> String -> NeutralExpr -> Boolean
refNeverWrittenOrEscaped currentMod rVar = go
  where
  go e@(NeutralExpr syn) = case matchSTRefRead currentMod e of
    Just rv | rv == rVar -> true
    _ -> case syn of
      Local mbId lvl -> localIdentOf mbId lvl /= rVar
      Let mbId lvl val body -> go val && (localIdentOf mbId lvl == rVar || go body)
      EffectBind mbId lvl val body -> go val && (localIdentOf mbId lvl == rVar || go body)
      Abs _ _ -> not (Set.member rVar (freeVariables e))
      UncurriedAbs _ _ -> not (Set.member rVar (freeVariables e))
      UncurriedEffectAbs _ _ -> not (Set.member rVar (freeVariables e))
      LetRec _ _ _ -> not (Set.member rVar (freeVariables e))
      _ -> Array.all go (exprChildren e)

isPureFalse :: NeutralExpr -> Boolean
isPureFalse e = case stripCodegenWrappers e of
  NeutralExpr (EffectPure inner) -> case stripCodegenWrappers inner of
    NeutralExpr (Lit (LitBoolean false)) -> true
    _ -> false
  NeutralExpr (Lit (LitBoolean false)) -> true
  _ -> false

tryWrapWhileSliceBce
  :: { emitExpr :: EmitExprFn
     , renames :: Map String String
     , valueEnums :: ValueEnums
     , currentMod :: String
     , allZeroArity :: Set String
     , r :: ReuseContext
     , aritiesMap :: Map String ExprType
     , globalClassFields :: Map String (Array (Tuple String ExprType))
     , bound :: Map String ExprType
     , loopAlive :: Set String
     , condReal :: NeutralExpr
     , bodyReal :: NeutralExpr
     , emitBodyStmt :: ReuseContext -> String
     , fallbackWhile :: String
     }
  -> Maybe String
tryWrapWhileSliceBce inp = do
  let r = inp.r
      sliceMap = sliceVarsOf r
  guard (not r.devMode && isNothing r.sliceBce && not (Map.isEmpty sliceMap))
  let invVars = Set.fromFoldable $ Array.mapMaybe (\(Tuple nm ty) ->
        if nm /= "_" && unwrapType ty == Int
           && not (Map.member nm sliceMap) && not (Map.member nm r.intSTArrVars)
           && not (Map.member nm r.intRefVars) && not (Map.member nm r.valRefVars)
          then Just nm else Nothing
      ) (Map.toUnfoldable inp.bound :: Array (Tuple String ExprType))
      unwrapCondBranch e = case stripCodegenWrappers e of
        NeutralExpr (Branch branches fb)
          | [ Pair cmp arm0 ] <- NonEmptyArray.toArray branches -> Just { cmp, arm0, fb }
        NeutralExpr (Let mbB lvlB cmpVal bodyB) -> case stripCodegenWrappers bodyB of
          NeutralExpr (Branch branches fb)
            | [ Pair cond0 arm0 ] <- NonEmptyArray.toArray branches
            , bVar <- localIdentOf mbB lvlB
            , localVarName cond0 == Just bVar
            , not (Set.member bVar (freeVariables arm0))
            , not (Set.member bVar (freeVariables fb)) -> Just { cmp: cmpVal, arm0, fb }
          _ -> Nothing
        _ -> Nothing
      resolveRefAccess rVar = case Map.lookup rVar r.intRefVars of
        Just refInfo | refInfo.isST ->
          Just { isUnscalarized: false, initDecl: "", startExpr: refInfo.valVar, readExpr: refInfo.valVar }
        Just _ -> Nothing
        Nothing ->
          if not (Map.member rVar r.valRefVars) && not (Map.member rVar sliceMap) && not (Map.member rVar r.intSTArrVars) then
            let readCall = "Purs_Control_Monad_ST_Internal::Control_Monad_ST_Internal_read_int_ref_now(" <> borrowValueLocalExpr r rVar <> ")"
            in Just { isUnscalarized: true, initDecl: "    let __bce_p0: i64 = " <> readCall <> ";\n", startExpr: "__bce_p0", readExpr: readCall }
          else Nothing
  case stripCodegenWrappers inp.condReal of
    NeutralExpr (EffectBind mbId lvl readE condBody)
      | Just rVar <- matchSTRefRead inp.currentMod readE
      , Just refAcc <- resolveRefAccess rVar ->
          let idxLocal = localIdentOf mbId lvl
          in if idxLocal == "_" then Nothing
             else case unwrapCondBranch condBody of
               Just { cmp, arm0, fb } -> do
                 g <- matchLimitGuard (Set.singleton idxLocal) invVars cmp
                 guard (isNothing g.restCond && not (Set.member rVar (freeVariables cmp)))
                 Tuple exitIsThen guardedArm <-
                   if g.inv && isPureFalse arm0 then Just (Tuple true fb)
                   else if not g.inv && isPureFalse fb then Just (Tuple false arm0)
                   else Nothing
                 let wr = checkRefWritesOnlyStep inp.currentMod rVar idxLocal guardedArm
                 guard (wr.ok && wr.maxStep >= 1 && refNeverWrittenOrEscaped inp.currentMod rVar inp.bodyReal)
                 guard (not refAcc.isUnscalarized || (onlySafeEffectsForRef inp.currentMod rVar guardedArm && onlySafeEffectsForRef inp.currentMod rVar inp.bodyReal))
                 let cBound = Map.insert idxLocal Int inp.bound
                 guard (executesInEffectBlockWith r inp.currentMod guardedArm && inferEffectScalarLeafTyWith inp.valueEnums inp.currentMod r inp.aritiesMap inp.globalClassFields cBound guardedArm == Just Boolean)
                 let scan = scanArmSliceReads inp.currentMod sliceMap (Set.singleton idxLocal) invVars (Just { idxVar: idxLocal, limit: g.limit }) g.adj guardedArm
                 guard (isNonEmptyScan scan)
                 limCode <- limitExprCode identity g.limit
                 let built = buildBceGuard identity idxLocal refAcc.startExpr limCode false sliceMap scan
                     bce = mkArmBceCtx idxLocal Set.empty invVars (Set.singleton idxLocal) (max wr.maxStep (max g.maxGuardK scan.maxGuardK)) built.baseVarMap scan
                     cAlive = Set.union inp.loopAlive (freeVariables guardedArm)
                     cmpCtx = r { sliceBce = Just (bce { provenAffine = Map.empty, provenStatic = Map.empty }), targetUnboxedRet = Nothing, targetArrayPush = Nothing, targetStrOut = Nothing, targetUnboxedEffScalar = Nothing }
                     cmpRaw = inp.emitExpr inp.renames inp.valueEnums inp.currentMod inp.allZeroArity cmpCtx Nothing inp.aritiesMap inp.globalClassFields cBound cAlive false cmp
                     cmpCode = boxUnbox inp.renames inp.valueEnums inp.globalClassFields inp.currentMod Boolean (inferTypeExpr inp.currentMod inp.aritiesMap inp.globalClassFields cBound cmp) cmpRaw
                     armCtx = r { sliceBce = Just bce, targetUnboxedEffScalar = Just Boolean, targetUnboxedRet = Nothing, targetArrayPush = Nothing, targetStrOut = Nothing }
                     armCode = inp.emitExpr inp.renames inp.valueEnums inp.currentMod inp.allZeroArity armCtx Nothing inp.aritiesMap inp.globalClassFields cBound inp.loopAlive true guardedArm
                     condBlock =
                       "{\n        let mut " <> idxLocal <> ": i64 = " <> refAcc.readExpr <> ";\n" <>
                       (if exitIsThen
                         then "        if " <> cmpCode <> " { false } else { " <> armCode <> " }\n    }"
                         else "        if " <> cmpCode <> " { " <> armCode <> " } else { false }\n    }")
                 pure $
                   "{\n" <> refAcc.initDecl <> "    if " <> built.guardExpr <> " {\n" <>
                   built.baseDecls <>
                   "        while " <> condBlock <> " {\n            " <> inp.emitBodyStmt r <> "\n        }\n" <>
                   "        crate::Value::Unit\n" <>
                   "    } else {\n" <>
                   "        " <> wrapColdFallback inp.fallbackWhile <> "\n" <>
                   "    }\n}"
               Nothing -> case stripCodegenWrappers condBody of
                 NeutralExpr (EffectPure cmp) -> do
                   g <- matchLimitGuard (Set.singleton idxLocal) invVars cmp
                   guard (not g.inv && isNothing g.restCond && not (Set.member rVar (freeVariables cmp)))
                   case stripCodegenWrappers inp.bodyReal of
                     NeutralExpr (EffectBind mbId2 lvl2 readE2 bodyRest)
                       | matchSTRefRead inp.currentMod readE2 == Just rVar -> do
                           let idxLocal2 = localIdentOf mbId2 lvl2
                           guard (idxLocal2 /= "_")
                           let wr = checkRefWritesOnlyStep inp.currentMod rVar idxLocal2 bodyRest
                           guard (wr.ok && wr.maxStep >= 1 && executesInEffectBlockWith r inp.currentMod bodyRest)
                           guard (not refAcc.isUnscalarized || onlySafeEffectsForRef inp.currentMod rVar bodyRest)
                           let scan = scanArmSliceReads inp.currentMod sliceMap (Set.singleton idxLocal2) invVars (Just { idxVar: idxLocal2, limit: g.limit }) g.adj bodyRest
                           guard (isNonEmptyScan scan)
                           limCode <- limitExprCode identity g.limit
                           let built = buildBceGuard identity idxLocal2 refAcc.startExpr limCode false sliceMap scan
                               bce = mkArmBceCtx idxLocal2 Set.empty invVars (Set.singleton idxLocal2) (max wr.maxStep (max g.maxGuardK scan.maxGuardK)) built.baseVarMap scan
                               cBound = Map.insert idxLocal Int inp.bound
                               cmpCtx = r { targetUnboxedRet = Nothing, targetArrayPush = Nothing, targetStrOut = Nothing, targetUnboxedEffScalar = Nothing }
                               cmpRaw = inp.emitExpr inp.renames inp.valueEnums inp.currentMod inp.allZeroArity cmpCtx Nothing inp.aritiesMap inp.globalClassFields cBound inp.loopAlive false cmp
                               cmpCode = boxUnbox inp.renames inp.valueEnums inp.globalClassFields inp.currentMod Boolean (inferTypeExpr inp.currentMod inp.aritiesMap inp.globalClassFields cBound cmp) cmpRaw
                               condBlock = "{ let mut " <> idxLocal <> ": i64 = " <> refAcc.readExpr <> "; " <> cmpCode <> " }"
                               bBound = Map.insert idxLocal2 Int inp.bound
                               bodyCtx = r { sliceBce = Just bce, targetUnboxedRet = Nothing, targetArrayPush = Nothing, targetStrOut = Nothing, targetUnboxedEffScalar = Nothing }
                               bodyCode = inp.emitExpr inp.renames inp.valueEnums inp.currentMod inp.allZeroArity bodyCtx Nothing inp.aritiesMap inp.globalClassFields bBound inp.loopAlive true bodyRest
                           pure $
                             "{\n" <> refAcc.initDecl <> "    if " <> built.guardExpr <> " {\n" <>
                             built.baseDecls <>
                             "        while " <> condBlock <> " {\n            let mut " <> idxLocal2 <> ": i64 = " <> refAcc.readExpr <> ";\n            (" <> bodyCode <> ").drop_fast();\n        }\n" <>
                             "        crate::Value::Unit\n" <>
                             "    } else {\n" <>
                             "        " <> wrapColdFallback inp.fallbackWhile <> "\n" <>
                             "    }\n}"
                     _ -> Nothing
                 _ -> Nothing
    _ -> Nothing
