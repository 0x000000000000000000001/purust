-- | Pre-loop slice bounds-check elision emitters for ST.for and ST.while loops.
module Purust.CodeGen.Loop.SliceBceEffectEmit
  ( tryWrapForSliceBce
  , tryWrapWhileSliceBce
  ) where

import Prelude
import Control.Alternative (guard)
import Data.Array as Array
import Data.Array.NonEmpty as NonEmptyArray
import Data.Foldable (foldl)
import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (Maybe(..), isNothing, maybe)
import Data.Set (Set)
import Data.Set as Set
import Data.String as String
import Data.Tuple (Tuple(..))
import PureScript.Backend.Optimizer.CoreFn (ExprType(..), Literal(..))
import PureScript.Backend.Optimizer.Semantics (NeutralExpr(..))
import PureScript.Backend.Optimizer.Syntax (BackendEffect(..), BackendOperator(..), BackendOperator2(..), BackendOperatorNum(..), BackendOperatorOrd(..), BackendSyntax(..), Pair(..))
import Purust.CodeGen.Array.Analysis (executesInEffectBlockWith, inferEffectScalarLeafTyWith)
import Purust.CodeGen.Ir.Core (inferTypeExpr)
import Purust.CodeGen.Loop.SliceBceAnalysis (emptySliceReadScan, matchLimitGuard, matchSliceReadForBce, mergeSliceReadScan, nonResizedSTArrVars, scanArmSliceReads, sliceVarsOf)
import Purust.CodeGen.Loop.SliceBceEmit (buildBceGuard, isNonEmptyScan, limitExprCode, matchVarPlusPosConst, mkArmBceCtx)
import Purust.CodeGen.ReuseContextOps (borrowValueLocalExpr)
import Purust.CodeGen.TypeRepr (boxUnbox, directCallName, exprChildren, freeVariables, localIdentOf, localVarName, stripCodegenWrappers, unwrapType)
import Purust.CodeGen.Types (EmitExprFn, ReuseContext, SliceBceInvBase)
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
  let sliceMap = Map.union (sliceVarsOf r) (nonResizedSTArrVars currentMod r [ innerReal ])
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
    "        purust_core::cold_hint();\n" <>
    "        " <> fallbackLoop <> "\n" <>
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
  NeutralExpr (EffectDefer inner) -> isPureFalse inner
  NeutralExpr (UncurriedEffectAbs [] inner) -> isPureFalse inner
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
     , emitCondExpr :: ReuseContext -> String
     , emitBodyStmt :: ReuseContext -> String
     , fallbackWhile :: String
     }
  -> Maybe String
tryWrapWhileSliceBce inp = do
  let r = inp.r
      sliceMap = Map.union (sliceVarsOf r) (nonResizedSTArrVars inp.currentMod r [ inp.condReal, inp.bodyReal ])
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
      tryStaticOnly _ =
        let sCond = scanArmSliceReads inp.currentMod sliceMap Set.empty Set.empty Nothing (-1) inp.condReal
            sBody = scanArmSliceReads inp.currentMod sliceMap Set.empty Set.empty Nothing (-1) inp.bodyReal
            stMap = (mergeSliceReadScan sCond sBody).static
        in if Map.isEmpty stMap then Nothing
           else
             let guards = Array.mapMaybe (\(Tuple arrNm maxIdx) ->
                   map (\sv -> show maxIdx <> "_usize < " <> sv <> ".len()") (Map.lookup arrNm sliceMap)
                 ) (Map.toUnfoldable stMap :: Array (Tuple String Int))
                 bce = mkArmBceCtx "" Set.empty Set.empty Set.empty 0 Map.empty (emptySliceReadScan { static = stMap })
                 bCtx = r { sliceBce = Just bce }
             in if Array.null guards then Nothing
                else Just $
                  "if " <> String.joinWith " && " guards <> " {\n" <>
                  "        while " <> inp.emitCondExpr bCtx <> " {\n            " <> inp.emitBodyStmt bCtx <> "\n        }\n" <>
                  "        crate::Value::Unit\n" <>
                  "    } else {\n" <>
                  "        purust_core::cold_hint();\n" <>
                  "        " <> inp.fallbackWhile <> "\n" <>
                  "    }"
      monotonicMb = case stripCodegenWrappers inp.condReal of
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
                       "        purust_core::cold_hint();\n" <>
                       "        " <> inp.fallbackWhile <> "\n" <>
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
                                 "        purust_core::cold_hint();\n" <>
                                 "        " <> inp.fallbackWhile <> "\n" <>
                                 "    }\n}"
                         _ -> Nothing
                     _ -> Nothing
        _ -> Nothing
      -- Strategy U: Unsigned-range `ST.while (read r <= hi)` / `(read r < hi)`
      -- with arbitrary writes to `r`. Checks `(r as u64) <= (hi as u64)` in a
      -- single instruction and falls back cleanly if `r` ever goes negative.
      tryUnsignedRangeWhile _ = case stripCodegenWrappers inp.condReal of
        NeutralExpr (EffectBind mbId lvl readE condBody)
          | Just rVar <- matchSTRefRead inp.currentMod readE
          , Just refAcc <- resolveRefAccess rVar
          , not refAcc.isUnscalarized
          , NeutralExpr (EffectPure cmp) <- stripCodegenWrappers condBody -> do
              let idxLocal = localIdentOf mbId lvl
              guard (idxLocal /= "_")
              g <- matchLimitGuard (Set.singleton idxLocal) invVars cmp
              guard (not g.inv && isNothing g.restCond && g.maxGuardK == 0 && (g.adj == 0 || g.adj == -1))
              guard (not (Set.member rVar (freeVariables cmp)))
              case stripCodegenWrappers inp.bodyReal of
                NeutralExpr (EffectBind mbId2 lvl2 readE2 bodyRest)
                  | matchSTRefRead inp.currentMod readE2 == Just rVar -> do
                      let idxLocal2 = localIdentOf mbId2 lvl2
                      guard (idxLocal2 /= "_" && executesInEffectBlockWith r inp.currentMod bodyRest)
                      let scanRaw = scanArmSliceReads inp.currentMod sliceMap (Set.singleton idxLocal2) invVars (Just { idxVar: idxLocal2, limit: g.limit }) g.adj bodyRest
                          safeAffine = Map.mapMaybeWithKey (\(Tuple _ (Tuple (Tuple iv sc) mbB)) rg ->
                            if iv == idxLocal2 && sc == 1 && isNothing mbB && rg.maxOff >= 0 then
                              Just (rg { minOff = max 0 rg.minOff })
                            else Nothing
                          ) scanRaw.affine
                      guard (not (Map.isEmpty safeAffine))
                      limCode <- limitExprCode identity g.limit
                      let collectNonNegInvs e = case stripCodegenWrappers e of
                            NeutralExpr (PrimOp (Op2 (OpIntOrd op) a b))
                              | op == OpLt || op == OpGte || op == OpLte || op == OpGt ->
                                  let pick x = case localVarName x of
                                        Just v | Set.member v invVars && Just v /= localVarName g.limit -> Set.singleton v
                                        _ -> Set.empty
                                  in Set.union (pick a) (pick b)
                            _ -> foldl (\acc ch -> Set.union acc (collectNonNegInvs ch)) Set.empty (exprChildren e)
                          nnInvs = Array.take 4 (Array.fromFoldable (collectNonNegInvs bodyRest))
                          affGuards = Array.mapMaybe (\(Tuple (Tuple arrNm _) rg) ->
                            Map.lookup arrNm sliceMap <#> \sv ->
                              let hiAdj = if rg.maxAdjOff == 0 then limCode
                                          else if rg.maxAdjOff > 0 then "(" <> limCode <> " + " <> show rg.maxAdjOff <> "_i64)"
                                          else "(" <> limCode <> " - " <> show (-rg.maxAdjOff) <> "_i64)"
                              in "(" <> hiAdj <> " as usize) < " <> sv <> ".len()"
                          ) (Map.toUnfoldable safeAffine :: Array (Tuple (Tuple String (Tuple (Tuple String Int) (Maybe SliceBceInvBase))) { minOff :: Int, maxOff :: Int, maxAdjOff :: Int }))
                          stGuards = Array.mapMaybe (\(Tuple arrNm maxIdx) ->
                            Map.lookup arrNm sliceMap <#> \sv -> show maxIdx <> "_usize < " <> sv <> ".len()"
                          ) (Map.toUnfoldable scanRaw.static :: Array (Tuple String Int))
                          nnGuards = map (\v -> v <> " >= 0_i64") nnInvs
                          allGuards = [ "(" <> limCode <> ") >= 0_i64", "(" <> limCode <> ") <= 2147483000_i64" ] <> affGuards <> stGuards <> nnGuards
                          uOp = if g.adj == -1 then "<" else "<="
                          cleanScan = { affine: safeAffine, static: scanRaw.static, maxGuardK: 0 }
                          bce0 = mkArmBceCtx idxLocal2 (Set.singleton idxLocal2) invVars Set.empty 0 Map.empty cleanScan
                          nnSet = Set.fromFoldable (nnInvs <> Array.fromFoldable (localVarName g.limit))
                          bce = bce0 { nonNegVars = nnSet }
                          cBound = Map.insert idxLocal Int inp.bound
                          cmpCtx = r { targetUnboxedRet = Nothing, targetArrayPush = Nothing, targetStrOut = Nothing, targetUnboxedEffScalar = Nothing }
                          cmpRaw = inp.emitExpr inp.renames inp.valueEnums inp.currentMod inp.allZeroArity cmpCtx Nothing inp.aritiesMap inp.globalClassFields cBound inp.loopAlive false cmp
                          cmpCode = boxUnbox inp.renames inp.valueEnums inp.globalClassFields inp.currentMod Boolean (inferTypeExpr inp.currentMod inp.aritiesMap inp.globalClassFields cBound cmp) cmpRaw
                          bBound = Map.insert idxLocal2 Int inp.bound
                          bodyCtx = r { sliceBce = Just bce, targetUnboxedRet = Nothing, targetArrayPush = Nothing, targetStrOut = Nothing, targetUnboxedEffScalar = Nothing }
                          bodyCode = inp.emitExpr inp.renames inp.valueEnums inp.currentMod inp.allZeroArity bodyCtx Nothing inp.aritiesMap inp.globalClassFields bBound inp.loopAlive true bodyRest
                      pure $
                        "if " <> String.joinWith " && " allGuards <> " {\n" <>
                        "        while { let mut " <> idxLocal <> ": i64 = " <> refAcc.readExpr <> "; (" <> idxLocal <> " as u64) " <> uOp <> " ((" <> limCode <> ") as u64) } {\n" <>
                        "            let mut " <> idxLocal2 <> ": i64 = " <> refAcc.readExpr <> ";\n" <>
                        "            (" <> bodyCode <> ").drop_fast();\n" <>
                        "        }\n" <>
                        "        if { let mut " <> idxLocal <> ": i64 = " <> refAcc.readExpr <> "; " <> cmpCode <> " } {\n" <>
                        "            purust_core::cold_hint();\n" <>
                        "            " <> inp.fallbackWhile <> "\n" <>
                        "        } else {\n" <>
                        "            crate::Value::Unit\n" <>
                        "        }\n" <>
                        "    } else {\n" <>
                        "        purust_core::cold_hint();\n" <>
                        "        " <> inp.fallbackWhile <> "\n" <>
                        "    }"
                _ -> Nothing
        _ -> Nothing
      -- Strategy D: Decreasing `STRef` (`cur >= lo && exit > 0`) with optional
      -- bounded auxiliary `STRef` (`cur + len` / `cur + len - 1` where `len < maxLen`).
      tryDecreasingBoundedWhile _ = case stripCodegenWrappers inp.condReal of
        NeutralExpr (EffectBind mbId lvl readE condBody)
          | Just curRef <- matchSTRefRead inp.currentMod readE
          , Just curInfo <- Map.lookup curRef r.intRefVars
          , curInfo.isST -> do
              let curCond = localIdentOf mbId lvl
              guard (curCond /= "_")
              { cmp, arm0, fb } <- unwrapCondBranch condBody
              let matchLower e = case stripCodegenWrappers e of
                    NeutralExpr (PrimOp (Op2 (OpIntOrd op) a b)) ->
                      let isPureLo x = case stripCodegenWrappers x of
                            NeutralExpr (Lit (LitInt n)) -> n >= 0 && n <= 2147483000
                            _ -> maybe false (\v -> Set.member v invVars) (localVarName x)
                      in case localVarName a == Just curCond && isPureLo b, localVarName b == Just curCond && isPureLo a of
                        true, _ | op == OpLt -> Just { lo: b, exitOnThen: true }
                        true, _ | op == OpGte -> Just { lo: b, exitOnThen: false }
                        _, true | op == OpGt -> Just { lo: a, exitOnThen: true }
                        _, true | op == OpLte -> Just { lo: a, exitOnThen: false }
                        _, _ -> Nothing
                    _ -> Nothing
              loMatch <- matchLower cmp
              let contArm = if loMatch.exitOnThen then (if isPureFalse arm0 then Just fb else Nothing)
                            else (if isPureFalse fb then Just arm0 else Nothing)
              exitBranch <- contArm
              let isZeroLit e = case stripCodegenWrappers e of
                    NeutralExpr (Lit (LitInt 0)) -> true
                    _ -> false
                  matchExitGt0 e = case stripCodegenWrappers e of
                    NeutralExpr (EffectDefer inner) -> matchExitGt0 inner
                    NeutralExpr (UncurriedEffectAbs [] inner) -> matchExitGt0 inner
                    NeutralExpr (EffectBind mbE lvlE rExitE exitBody)
                      | Just exRef <- matchSTRefRead inp.currentMod rExitE
                      , Just exInfo <- Map.lookup exRef r.intRefVars
                      , exInfo.isST
                      , exRef /= curRef ->
                          case stripCodegenWrappers exitBody of
                            NeutralExpr (EffectPure cmpE) ->
                              let exVar = localIdentOf mbE lvlE
                              in case stripCodegenWrappers cmpE of
                                NeutralExpr (PrimOp (Op2 (OpIntOrd OpGt) a b))
                                  | localVarName a == Just exVar && isZeroLit b -> Just exRef
                                NeutralExpr (PrimOp (Op2 (OpIntOrd OpLt) a b))
                                  | isZeroLit a && localVarName b == Just exVar -> Just exRef
                                _ -> Nothing
                            _ -> Nothing
                    _ -> Nothing
              exitRef <- matchExitGt0 exitBranch
              let stripEffWraps ex = case stripCodegenWrappers ex of
                    NeutralExpr (EffectDefer inner) -> stripEffWraps inner
                    NeutralExpr (UncurriedEffectAbs [] inner) -> stripEffWraps inner
                    other -> other
              case stripEffWraps inp.bodyReal of
                NeutralExpr (EffectBind mbId2 lvl2 readE2 bodyRest)
                  | matchSTRefRead inp.currentMod readE2 == Just curRef -> do
                      let curBody = localIdentOf mbId2 lvl2
                      guard (curBody /= "_" && executesInEffectBlockWith r inp.currentMod bodyRest)
                      let isDecreasingVal vE = case stripCodegenWrappers vE of
                            NeutralExpr (Lit (LitInt n)) -> n < 0
                            NeutralExpr (PrimOp (Op2 (OpIntNum OpSubtract) a b))
                              | localVarName a == Just curBody
                              , NeutralExpr (Lit (LitInt k)) <- stripCodegenWrappers b -> k >= 0
                            NeutralExpr (Branch pairs defE)
                              | [ Pair cE tE ] <- NonEmptyArray.toArray pairs ->
                                  let isNegLit x = case stripCodegenWrappers x of
                                        NeutralExpr (Lit (LitInt n)) -> n < 0
                                        _ -> false
                                  in case stripCodegenWrappers cE of
                                    NeutralExpr (PrimOp (Op2 (OpIntOrd OpGte) x y))
                                      | localVarName y == Just curBody, Just nx <- localVarName x ->
                                          isNegLit tE && localVarName defE == Just nx
                                    NeutralExpr (PrimOp (Op2 (OpIntOrd OpLte) x y))
                                      | localVarName x == Just curBody, Just ny <- localVarName y ->
                                          isNegLit tE && localVarName defE == Just ny
                                    NeutralExpr (PrimOp (Op2 (OpIntOrd OpLt) x y))
                                      | localVarName y == Just curBody, Just nx <- localVarName x ->
                                          localVarName tE == Just nx && isNegLit defE
                                    _ -> false
                            _ -> false
                          checkCurDec e@(NeutralExpr syn) = case matchSTRefRead inp.currentMod e of
                            Just rv | rv == curRef -> true
                            _ -> case matchSTRefWrite inp.currentMod e of
                              Just w | w.ref == curRef -> not (Set.member curRef (freeVariables w.val)) && isDecreasingVal w.val
                              _ -> case syn of
                                Local mbI lv -> localIdentOf mbI lv /= curRef
                                Let mbI lv v b -> checkCurDec v && (localIdentOf mbI lv == curRef || checkCurDec b)
                                EffectBind mbI lv v b -> checkCurDec v && (localIdentOf mbI lv == curRef || checkCurDec b)
                                EffectDefer inner -> checkCurDec inner
                                UncurriedEffectAbs [] inner -> checkCurDec inner
                                Abs _ _ -> not (Set.member curRef (freeVariables e))
                                UncurriedAbs _ _ -> not (Set.member curRef (freeVariables e))
                                UncurriedEffectAbs _ _ -> not (Set.member curRef (freeVariables e))
                                LetRec _ _ _ -> not (Set.member curRef (freeVariables e))
                                _ -> Array.all checkCurDec (exprChildren e)
                      guard (checkCurDec bodyRest)
                      let scanRaw = scanArmSliceReads inp.currentMod sliceMap (Set.singleton curBody) invVars Nothing 0 bodyRest
                          safeAffine = Map.mapMaybeWithKey (\(Tuple _ (Tuple (Tuple iv sc) mbB)) rg ->
                            if iv == curBody && sc == 1 && isNothing mbB && rg.maxOff >= 0 then
                              Just (rg { minOff = max 0 rg.minOff })
                            else Nothing
                          ) scanRaw.affine
                          findLenReads e = case stripEffWraps e of
                            NeutralExpr (EffectBind mbI lv valE rest) ->
                              let nm = localIdentOf mbI lv
                                  here = case matchSTRefRead inp.currentMod valE of
                                    Just lRef | lRef /= curRef && lRef /= exitRef && nm /= "_" ->
                                      case Map.lookup lRef r.intRefVars of
                                        Just li | li.isST -> [ { lenRef: lRef, lenVar: nm, lenStart: li.valVar, scope: rest } ]
                                        _ -> []
                                    _ -> []
                              in here <> findLenReads rest
                            _ -> []
                          scanSumReads lVar e =
                            let matchSumOff ix = case stripCodegenWrappers ix of
                                  NeutralExpr (PrimOp (Op2 (OpIntNum OpAdd) a b)) ->
                                    if (localVarName a == Just curBody && localVarName b == Just lVar) || (localVarName a == Just lVar && localVarName b == Just curBody) then Just 0
                                    else case stripCodegenWrappers b of
                                      NeutralExpr (Lit (LitInt k)) | k >= -1 && k <= 0 -> map (_ + k) (matchSumOff a)
                                      _ -> Nothing
                                  NeutralExpr (PrimOp (Op2 (OpIntNum OpSubtract) a b)) ->
                                    case stripCodegenWrappers b of
                                      NeutralExpr (Lit (LitInt k)) | k == 1 -> map (_ - 1) (matchSumOff a)
                                      _ -> Nothing
                                  _ -> Nothing
                                goS acc ex =
                                  let sub = foldl goS acc (exprChildren ex)
                                  in case matchSliceReadForBce inp.currentMod ex of
                                    Just rd | Map.member rd.arrNm sliceMap -> case matchSumOff rd.idxE of
                                      Just off | off >= -1 && off <= 0 ->
                                        let upd = case Map.lookup rd.arrNm sub of
                                              Nothing -> { minOff: off, maxOff: off }
                                              Just pr -> { minOff: min pr.minOff off, maxOff: max pr.maxOff off }
                                        in Map.insert rd.arrNm upd sub
                                      _ -> sub
                                    _ -> sub
                            in goS Map.empty e
                          exitNeverPositive e = case matchSTRefWrite inp.currentMod e of
                            Just w | w.ref == exitRef -> case stripCodegenWrappers w.val of
                              NeutralExpr (Lit (LitInt n)) -> n <= 0
                              NeutralExpr (PrimOp (Op2 (OpIntNum OpSubtract) _ rhs)) -> case stripCodegenWrappers rhs of
                                NeutralExpr (Lit (LitInt k)) -> k >= 1
                                _ -> false
                              _ -> false
                            _ -> Array.all exitNeverPositive (exprChildren e)
                          verifyLenRef cand = do
                            guard (exitNeverPositive bodyRest)
                            let sumMap = scanSumReads cand.lenVar cand.scope
                            guard (not (Map.isEmpty sumMap))
                            let setsExitZero e = case stripEffWraps e of
                                  NeutralExpr (EffectBind _ _ v rest) ->
                                    (case matchSTRefWrite inp.currentMod v of
                                      Just w -> w.ref == exitRef && isZeroLit w.val
                                      Nothing -> false) || setsExitZero rest
                                  other -> case matchSTRefWrite inp.currentMod other of
                                    Just w -> w.ref == exitRef && isZeroLit w.val
                                    Nothing -> false
                                findExitMaxVars varNm e = case stripEffWraps e of
                                  NeutralExpr (EffectBind _ _ _ rest) -> findExitMaxVars varNm rest
                                  NeutralExpr (Let _ _ _ rest) -> findExitMaxVars varNm rest
                                  NeutralExpr (Branch pairs _)
                                    | [ Pair cE tE ] <- NonEmptyArray.toArray pairs
                                    , setsExitZero tE ->
                                        let collectGe c = case stripCodegenWrappers c of
                                              NeutralExpr (PrimOp (Op2 OpBooleanOr a b)) -> collectGe a <> collectGe b
                                              NeutralExpr (PrimOp (Op2 (OpIntOrd OpGte) a b)) | localVarName a == Just varNm ->
                                                Array.fromFoldable (localVarName b >>= \mv -> if Set.member mv invVars then Just mv else Nothing)
                                              NeutralExpr (PrimOp (Op2 (OpIntOrd OpLte) a b)) | localVarName b == Just varNm ->
                                                Array.fromFoldable (localVarName a >>= \mv -> if Set.member mv invVars then Just mv else Nothing)
                                              _ -> []
                                            vs = Array.nub (collectGe cE)
                                        in if Array.null vs then Nothing else Just vs
                                  _ -> Nothing
                                refMentions rNm ex = Set.member rNm (freeVariables ex)
                                comb m1 m2 = case m1, m2 of
                                  Nothing, x -> Just x
                                  x, Nothing -> Just x
                                  Just a, Just b | a == b -> Just (Just a)
                                  _, _ -> Nothing
                                checkWrites gtVars ex = case stripEffWraps ex of
                                  NeutralExpr (EffectBind _ _ v rest) ->
                                    case matchSTRefWrite inp.currentMod v of
                                      Just w | w.ref == cand.lenRef ->
                                        case localVarName w.val of
                                          Just nw | Set.member nw gtVars && not (refMentions cand.lenRef rest) ->
                                            findExitMaxVars nw rest <#> Just
                                          _ -> Nothing
                                      _ -> checkWrites gtVars v >>= \m1 -> checkWrites gtVars rest >>= comb m1
                                  NeutralExpr (Branch pairs defE) ->
                                    let checkArm (Pair cE aE) =
                                          let gtVars' = case stripCodegenWrappers cE of
                                                NeutralExpr (PrimOp (Op2 (OpIntOrd OpGt) a b))
                                                  | localVarName b == Just cand.lenVar, Just nw <- localVarName a -> Set.insert nw gtVars
                                                NeutralExpr (PrimOp (Op2 (OpIntOrd OpLt) a b))
                                                  | localVarName a == Just cand.lenVar, Just nw <- localVarName b -> Set.insert nw gtVars
                                                _ -> gtVars
                                          in checkWrites gtVars' aE
                                    in foldl (\accM p -> accM >>= \a -> checkArm p >>= comb a) (Just Nothing) (NonEmptyArray.toArray pairs)
                                         >>= \a -> checkWrites gtVars defE >>= comb a
                                  other ->
                                    if not (refMentions cand.lenRef other) then Just Nothing
                                    else case matchSTRefWrite inp.currentMod other of
                                      Just w | w.ref == cand.lenRef -> Nothing
                                      _ -> case matchSTRefRead inp.currentMod other of
                                        Just rv | rv == cand.lenRef -> Nothing
                                        _ -> foldl (\accM ch -> accM >>= \a -> checkWrites gtVars ch >>= comb a) (Just Nothing) (exprChildren other)
                            mbMaxVars <- checkWrites Set.empty cand.scope
                            maxVars <- mbMaxVars
                            pure { lenRef: cand.lenRef, lenStart: cand.lenStart, maxVars, sumMap }
                          verifiedLens = Array.mapMaybe verifyLenRef (findLenReads bodyRest)
                      guard (not (Map.isEmpty safeAffine) || not (Array.null verifiedLens))
                      loCode <- limitExprCode identity loMatch.lo
                      let affGuards = Array.mapMaybe (\(Tuple (Tuple arrNm _) rg) ->
                            Map.lookup arrNm sliceMap <#> \sv ->
                              let hiE = if rg.maxOff == 0 then curInfo.valVar else "(" <> curInfo.valVar <> " + " <> show rg.maxOff <> "_i64)"
                              in "(" <> hiE <> " as usize) < " <> sv <> ".len()"
                          ) (Map.toUnfoldable safeAffine :: Array (Tuple (Tuple String (Tuple (Tuple String Int) (Maybe SliceBceInvBase))) { minOff :: Int, maxOff :: Int, maxAdjOff :: Int }))
                          stGuards = Array.mapMaybe (\(Tuple arrNm maxIdx) ->
                            Map.lookup arrNm sliceMap <#> \sv -> show maxIdx <> "_usize < " <> sv <> ".len()"
                          ) (Map.toUnfoldable scanRaw.static :: Array (Tuple String Int))
                          lenGuards = Array.concatMap (\vl ->
                            let maxExpr = case Array.uncons vl.maxVars of
                                  Just { head, tail } -> foldl (\acc v -> "(" <> acc <> ").min(" <> v <> ")") head tail
                                  Nothing -> "0_i64"
                                baseGs = [ vl.lenStart <> " >= 1_i64", vl.lenStart <> " < " <> maxExpr, maxExpr <> " >= 1_i64", maxExpr <> " <= 2147483000_i64" ]
                                arrGs = Array.mapMaybe (\(Tuple arrNm rg) ->
                                  Map.lookup arrNm sliceMap <#> \sv ->
                                    let endE = if rg.maxOff == 0 then "(" <> curInfo.valVar <> " + " <> maxExpr <> ")"
                                               else "(" <> curInfo.valVar <> " + " <> maxExpr <> " - " <> show (-rg.maxOff) <> "_i64)"
                                    in "(" <> endE <> " as usize) <= " <> sv <> ".len()"
                                ) (Map.toUnfoldable vl.sumMap :: Array (Tuple String { minOff :: Int, maxOff :: Int }))
                            in baseGs <> arrGs
                          ) verifiedLens
                          allGuards = [ "(" <> loCode <> ") >= 0_i64", curInfo.valVar <> " >= 0_i64", curInfo.valVar <> " <= 2147483000_i64" ] <> affGuards <> stGuards <> lenGuards
                          refSumMap = Map.fromFoldable (map (\vl ->
                            Tuple vl.lenRef (map (\(Tuple arrNm rg) -> { arrNm, baseVar: curBody, minOff: rg.minOff, maxOff: rg.maxOff }) (Map.toUnfoldable vl.sumMap :: Array (Tuple String { minOff :: Int, maxOff :: Int })))
                          ) verifiedLens)
                          cleanScan = { affine: safeAffine, static: scanRaw.static, maxGuardK: 0 }
                          bce0 = mkArmBceCtx curBody (Set.singleton curBody) invVars Set.empty 0 Map.empty cleanScan
                          bce = bce0 { boundedRefSums = refSumMap }
                          bBound = Map.insert curBody Int inp.bound
                          bodyCtx = r { sliceBce = Just bce, targetUnboxedRet = Nothing, targetArrayPush = Nothing, targetStrOut = Nothing, targetUnboxedEffScalar = Nothing }
                          bodyCode = inp.emitExpr inp.renames inp.valueEnums inp.currentMod inp.allZeroArity bodyCtx Nothing inp.aritiesMap inp.globalClassFields bBound inp.loopAlive true bodyRest
                      pure $
                        "if " <> String.joinWith " && " allGuards <> " {\n" <>
                        "        while " <> inp.emitCondExpr r <> " {\n" <>
                        "            let mut " <> curBody <> ": i64 = " <> curInfo.valVar <> ";\n" <>
                        "            (" <> bodyCode <> ").drop_fast();\n" <>
                        "        }\n" <>
                        "        crate::Value::Unit\n" <>
                        "    } else {\n" <>
                        "        purust_core::cold_hint();\n" <>
                        "        " <> inp.fallbackWhile <> "\n" <>
                        "    }"
                _ -> Nothing
        _ -> Nothing
  case monotonicMb of
    Just code -> Just code
    Nothing -> case tryUnsignedRangeWhile unit of
      Just code -> Just code
      Nothing -> case tryDecreasingBoundedWhile unit of
        Just code -> Just code
        Nothing -> tryStaticOnly unit
