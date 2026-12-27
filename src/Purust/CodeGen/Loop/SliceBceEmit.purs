-- | Pre-loop slice bounds-check elision guard builder and pure TCO emitter.
module Purust.CodeGen.Loop.SliceBceEmit
  ( BuiltBceGuard
  , isNonEmptyScan
  , buildBceGuard
  , mkArmBceCtx
  , matchVarPlusPosConst
  , limitExprCode
  , tryWrapTcoSliceBce
  ) where

import Prelude
import Control.Alternative (guard)
import Data.Array as Array
import Data.Array.NonEmpty as NonEmptyArray
import Data.Foldable (foldMap)
import Data.FunctorWithIndex (mapWithIndex)
import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe, isJust, isNothing)
import Data.Set (Set)
import Data.Set as Set
import Data.String as String
import Data.String.Pattern (Pattern(..))
import Data.Tuple (Tuple(..))
import PureScript.Backend.Optimizer.CoreFn (ExprType(..), Literal(..))
import PureScript.Backend.Optimizer.Semantics (NeutralExpr(..))
import PureScript.Backend.Optimizer.Syntax (BackendOperator(..), BackendOperator2(..), BackendOperatorNum(..), BackendSyntax(..), Pair(..))
import Purust.CodeGen.Ir.Analysis (continuesLoop, wrapColdFallback)
import Purust.CodeGen.Ir.Core (inferTypeExpr, tcoLoopHead)
import Purust.CodeGen.Loop.SliceBceAnalysis (SliceReadScan, emptySliceReadScan, invBaseRustExpr, invBaseVars, matchLimitGuard, mergeSliceReadScan, sameLimitExpr, scanArmSliceReads, sliceVarsOf)
import Purust.CodeGen.TypeRepr (boxUnbox, codegenExprTypeWithValueEnums, directCallName, exprChildren, freeVariables, localIdentOf, localVarName, sanitizeIdent, stripCodegenWrappers, unboxedRetRustType, unwrapType)
import Purust.CodeGen.Types (EmitExprFn, LoopContext, ReuseContext, SliceBceContext, SliceBceInvBase(..), UnboxedRetKind(..))
import Purust.DataLayout (ValueEnums)

type BuiltBceGuard =
  { guardExpr :: String
  , baseDecls :: String
  , baseVarMap :: Map SliceBceInvBase String
  }

isNonEmptyScan :: SliceReadScan -> Boolean
isNonEmptyScan sc = not (Map.isEmpty sc.affine) || not (Map.isEmpty sc.static)

buildBceGuard
  :: (String -> String)
  -> String
  -> String
  -> String
  -> Boolean
  -> Map String String
  -> SliceReadScan
  -> BuiltBceGuard
buildBceGuard asI64 idxVar startExpr limitCode strictHi sliceMap totalScan =
  let
    affineEntries = Map.toUnfoldable totalScan.affine :: Array (Tuple (Tuple String (Tuple (Tuple String Int) (Maybe SliceBceInvBase))) { minOff :: Int, maxOff :: Int, maxAdjOff :: Int })
    distinctBases = Array.nub $ Array.mapMaybe (\(Tuple (Tuple _ (Tuple _ mbB)) _) -> mbB) affineEntries
    basePairs = Array.mapWithIndex (\i b -> Tuple b ("__bce_base_" <> show i)) distinctBases
    baseVarMap = Map.fromFoldable basePairs
    hasDiffOrSum = Array.any (\b -> case b of
      BceInvDiff _ _ -> true
      BceInvSum _ _ -> true
      _ -> false) distinctBases
    hasAnyBase = not (Array.null distinctBases)
    maxScale = Array.foldl (\acc (Tuple (Tuple _ (Tuple (Tuple _ sc) _)) _) -> max acc sc) 1 affineEntries
    invMaxLim = if hasDiffOrSum then "536870000_i64" else "1073741000_i64"
    maxLim = show ((if hasDiffOrSum then 536870000 else if hasAnyBase then 1073741000 else 2147483000) / maxScale) <> "_i64"
    usedCoVars = Array.nub $ Array.mapMaybe (\(Tuple (Tuple _ (Tuple (Tuple iv _) _)) _) -> if iv == idxVar then Nothing else Just iv) affineEntries
    usedInvVars = Array.nub $ Array.concatMap invBaseVars distinctBases
    hiCmp = if strictHi then " > " else " >= "
    globalGuards =
      [ "(" <> startExpr <> ") >= 0_i64"
      , "(" <> limitCode <> ")" <> hiCmp <> "(" <> startExpr <> ")"
      , "(" <> limitCode <> ") <= " <> maxLim
      ]
    coGuards = Array.concatMap (\c ->
      let c64 = asI64 c
      in [ "(" <> c64 <> ") >= 0_i64"
         , "((" <> c64 <> ") + ((" <> limitCode <> ") - (" <> startExpr <> "))) <= " <> maxLim
         ]
    ) usedCoVars
    invGuards = map (\v ->
      let v64 = asI64 v
      in "(" <> v64 <> ") >= -" <> invMaxLim <> " && (" <> v64 <> ") <= " <> invMaxLim
    ) usedInvVars
    scaleMul sc e = if sc == 1 then e else "(" <> e <> " * " <> show sc <> "_i64)"
    addOff e off
      | off == 0 = e
      | off > 0 = "(" <> e <> " + " <> show off <> "_i64)"
      | otherwise = "(" <> e <> " - " <> show (-off) <> "_i64)"
    affineGuards = Array.mapMaybe (\(Tuple (Tuple arrNm (Tuple (Tuple iv sc) mbBase)) rg) ->
      Map.lookup arrNm sliceMap <#> \sv ->
        let basePrefix = case mbBase of
              Nothing -> ""
              Just b -> invBaseRustExpr asI64 b <> " + "
            ivMinE = scaleMul sc (if iv == idxVar then startExpr else asI64 iv)
            ivMaxE = scaleMul sc (if iv == idxVar then limitCode else "((" <> asI64 iv <> ") + ((" <> limitCode <> ") - (" <> startExpr <> ")))")
            minIdxE = addOff (basePrefix <> ivMinE) rg.minOff
            maxIdxE = addOff (basePrefix <> ivMaxE) rg.maxAdjOff
        in "(" <> minIdxE <> ") >= 0_i64 && ((" <> maxIdxE <> ") as usize) < " <> sv <> ".len()"
    ) affineEntries
    staticGuards = Array.mapMaybe (\(Tuple arrNm maxIdx) ->
      Map.lookup arrNm sliceMap <#> \sv -> show maxIdx <> "_usize < " <> sv <> ".len()"
    ) (Map.toUnfoldable totalScan.static :: Array (Tuple String Int))
    baseDecls = foldMap (\(Tuple b bv) ->
      "        let " <> bv <> ": i64 = " <> invBaseRustExpr asI64 b <> ";\n"
    ) basePairs
    guardExpr = String.joinWith " && " (globalGuards <> coGuards <> invGuards <> affineGuards <> staticGuards)
  in { guardExpr, baseDecls, baseVarMap }

mkArmBceCtx
  :: String
  -> Set String
  -> Set String
  -> Set String
  -> Int
  -> Map SliceBceInvBase String
  -> SliceReadScan
  -> SliceBceContext
mkArmBceCtx idxVar coVars invVars nonOverflowVars maxSafeStep baseVarMap armScan =
  { idxVar
  , coVars
  , invVars
  , nonOverflowVars
  , maxSafeStep
  , aliases: Map.empty
  , staticRangeVars: Map.empty
  , provenAffine: mapWithIndex (\(Tuple _ (Tuple _ mbB)) rg ->
      { minOff: rg.minOff, maxOff: rg.maxOff, baseVar: mbB >>= flip Map.lookup baseVarMap }
    ) armScan.affine
  , provenStatic: armScan.static
  , readAliases: Map.empty
  , diffAliases: Map.empty
  , nonNegVars: Set.empty
  , provenSum: Map.empty
  , boundedRefSums: Map.empty
  }

matchVarPlusPosConst :: String -> NeutralExpr -> Maybe Int
matchVarPlusPosConst varNm expr = case stripCodegenWrappers expr of
  NeutralExpr (PrimOp (Op2 (OpIntNum OpAdd) a b)) ->
    case localVarName a, stripCodegenWrappers b of
      Just v, NeutralExpr (Lit (LitInt k)) | v == varNm && k >= 1 && k <= 64 -> Just k
      _, _ -> case stripCodegenWrappers a, localVarName b of
        NeutralExpr (Lit (LitInt k)), Just v | v == varNm && k >= 1 && k <= 64 -> Just k
        _, _ -> Nothing
  _ -> Nothing

limitExprCode :: (String -> String) -> NeutralExpr -> Maybe String
limitExprCode asI64 e = case stripCodegenWrappers e of
  NeutralExpr (Lit (LitInt n)) -> Just (show n <> "_i64")
  _ -> map asI64 (localVarName e)

tryWrapTcoSliceBce
  :: { emitExpr :: EmitExprFn
     , renames :: Map String String
     , valueEnums :: ValueEnums
     , currentMod :: String
     , allZeroArity :: Set String
     , curReuse :: ReuseContext
     , lCtx :: Maybe LoopContext
     , aritiesMap :: Map String ExprType
     , globalClassFields :: Map String (Array (Tuple String ExprType))
     , loopBound :: Map String ExprType
     , loopLive :: Set String
     , loopName :: String
     , params :: Array String
     , varyingVars :: Set String
     , retType :: ExprType
     , mbUnboxedRet :: Maybe UnboxedRetKind
     , body :: NeutralExpr
     , fallbackLoopCode :: String
     }
  -> Maybe String
tryWrapTcoSliceBce inp = do
  let r = inp.curReuse
      sliceMap = sliceVarsOf r
  guard (not r.devMode && isNothing r.sliceBce && not (Map.isEmpty sliceMap))
  lc <- inp.lCtx
  guard (lc.tco && isNothing lc.view)
  let sanParams = map sanitizeIdent inp.params
      i32Set = lc.int32Vars
      asI64 v = if Set.member v i32Set then "(" <> v <> " as i64)" else v
      isSelfRef e = directCallName inp.currentMod e == Just inp.loopName || localVarName e == Just inp.loopName
      containsSelf e = isSelfRef e || Array.any containsSelf (exprChildren e)
      invVars = Set.fromFoldable $ Array.mapMaybe (\(Tuple nm ty) ->
        if nm /= "_" && not (Set.member nm inp.varyingVars) && unwrapType ty == Int
           && not (Map.member nm sliceMap) && not (Map.member nm r.intSTArrVars) && not (Map.member nm r.intRefVars)
          then Just nm else Nothing
      ) (Map.toUnfoldable inp.loopBound :: Array (Tuple String ExprType))
      candIdxVars = Set.fromFoldable $ Array.mapMaybe (\p ->
        if p /= "_" && Set.member p inp.varyingVars && unwrapType (fromMaybe Any (Map.lookup p inp.loopBound)) == Int
           && not (Map.member p sliceMap) && not (Map.member p r.intSTArrVars) && not (Map.member p r.intRefVars)
          then Just p else Nothing
      ) sanParams
  Tuple branches fallback <- case stripCodegenWrappers inp.body of
    NeutralExpr (Branch bs fb) -> Just (Tuple (NonEmptyArray.toArray bs) fb)
    _ -> Nothing
  let tryFirstGuardedRestExit = do
        { head: Pair c0 a0, tail: restBrs } <- Array.uncons branches
        guard (not (Array.null restBrs) && not (containsSelf c0) && not (containsSelf fallback))
        guard (Array.all (\(Pair c a) -> not (containsSelf c) && not (containsSelf a)) restBrs)
        g0 <- matchLimitGuard candIdxVars invVars c0
        guard (not g0.inv)
        let go0 = case g0.restCond, stripCodegenWrappers c0 of
              Just _, NeutralExpr (PrimOp (Op2 OpBooleanAnd lhs _)) -> lhs
              _, _ -> c0
            restPlans = map (\(Pair c a) -> { cond: c, guardOnly: c, restCond: Nothing, arm: a, guarded: false, adj: 0 }) restBrs
        pure { idxVar: g0.idxVar, limit: g0.limit, fbLimit: Nothing, maxGuardK: g0.maxGuardK
             , arms: Array.cons { cond: c0, guardOnly: go0, restCond: g0.restCond, arm: a0, guarded: true, adj: g0.adj } restPlans
             , fbGuarded: false, fbAdj: 0 }
  plan <- case branches of
    [ Pair cond arm0 ] -> do
      g <- matchLimitGuard candIdxVars invVars cond
      if g.inv then do
        guard (isNothing g.restCond && not (containsSelf cond) && not (containsSelf arm0))
        pure { idxVar: g.idxVar, limit: g.limit, fbLimit: Nothing, maxGuardK: g.maxGuardK
             , arms: [ { cond, guardOnly: cond, restCond: Nothing, arm: arm0, guarded: false, adj: 0 } ]
             , fbGuarded: true, fbAdj: g.adj }
      else do
        guard (not (containsSelf cond) && not (containsSelf fallback))
        let guardOnly = case g.restCond, stripCodegenWrappers cond of
              Just _, NeutralExpr (PrimOp (Op2 OpBooleanAnd a _)) -> a
              _, _ -> cond
        pure { idxVar: g.idxVar, limit: g.limit, fbLimit: Nothing, maxGuardK: g.maxGuardK
             , arms: [ { cond, guardOnly, restCond: g.restCond, arm: arm0, guarded: true, adj: g.adj } ]
             , fbGuarded: false, fbAdj: 0 }
    [ Pair c0 a0, Pair c1 a1 ] ->
      let trySameLimit = do
            guard (not (containsSelf fallback) && not (containsSelf c0) && not (containsSelf c1))
            g0 <- matchLimitGuard candIdxVars invVars c0
            g1 <- matchLimitGuard candIdxVars invVars c1
            guard (not g0.inv && not g1.inv && g1.idxVar == g0.idxVar && sameLimitExpr g1.limit g0.limit)
            let go0 = case g0.restCond, stripCodegenWrappers c0 of
                  Just _, NeutralExpr (PrimOp (Op2 OpBooleanAnd lhs _)) -> lhs
                  _, _ -> c0
                go1 = case g1.restCond, stripCodegenWrappers c1 of
                  Just _, NeutralExpr (PrimOp (Op2 OpBooleanAnd lhs _)) -> lhs
                  _, _ -> c1
            pure { idxVar: g0.idxVar, limit: g0.limit, fbLimit: Nothing, maxGuardK: max g0.maxGuardK g1.maxGuardK
                 , arms: [ { cond: c0, guardOnly: go0, restCond: g0.restCond, arm: a0, guarded: true, adj: g0.adj }
                         , { cond: c1, guardOnly: go1, restCond: g1.restCond, arm: a1, guarded: true, adj: g1.adj } ]
                 , fbGuarded: false, fbAdj: 0 }
          tryTwoTier = do
            guard (not (containsSelf c0) && not (containsSelf c1) && not (containsSelf a1))
            g0 <- matchLimitGuard candIdxVars invVars c0
            g1 <- matchLimitGuard candIdxVars invVars c1
            guard (not g0.inv && g1.inv && isNothing g1.restCond && g1.idxVar == g0.idxVar)
            let go0 = case g0.restCond, stripCodegenWrappers c0 of
                  Just _, NeutralExpr (PrimOp (Op2 OpBooleanAnd lhs _)) -> lhs
                  _, _ -> c0
            pure { idxVar: g0.idxVar, limit: g0.limit, fbLimit: Just g1.limit, maxGuardK: max g0.maxGuardK g1.maxGuardK
                 , arms: [ { cond: c0, guardOnly: go0, restCond: g0.restCond, arm: a0, guarded: true, adj: g0.adj }
                         , { cond: c1, guardOnly: c1, restCond: Nothing, arm: a1, guarded: false, adj: 0 } ]
                 , fbGuarded: true, fbAdj: g1.adj }
      in case trySameLimit of
        Just p -> Just p
        Nothing -> case tryTwoTier of
          Just p -> Just p
          Nothing -> tryFirstGuardedRestExit
    _ ->
      let tryAllSameLimit = do
            guard (not (containsSelf fallback))
            firstPair <- Array.head branches
            let Pair firstCond _ = firstPair
            g0 <- matchLimitGuard candIdxVars invVars firstCond
            guard (not g0.inv)
            parsedArms <- Array.foldM (\acc (Pair c a) -> do
              guard (not (containsSelf c))
              g <- matchLimitGuard candIdxVars invVars c
              guard (not g.inv && g.idxVar == g0.idxVar && sameLimitExpr g.limit g0.limit)
              let guardOnly = case g.restCond, stripCodegenWrappers c of
                    Just _, NeutralExpr (PrimOp (Op2 OpBooleanAnd lhs _)) -> lhs
                    _, _ -> c
              pure (Array.snoc acc { cond: c, guardOnly, restCond: g.restCond, arm: a, guarded: true, adj: g.adj, maxGuardK: g.maxGuardK })
            ) [] branches
            let maxGK = Array.foldl (\acc x -> max acc x.maxGuardK) 0 parsedArms
            pure { idxVar: g0.idxVar, limit: g0.limit, fbLimit: Nothing, maxGuardK: maxGK
                 , arms: map (\x -> { cond: x.cond, guardOnly: x.guardOnly, restCond: x.restCond, arm: x.arm, guarded: x.guarded, adj: x.adj }) parsedArms
                 , fbGuarded: false, fbAdj: 0 }
      in case tryAllSameLimit of
        Just p -> Just p
        Nothing -> tryFirstGuardedRestExit
  idxParamIdx <- Array.findIndex (_ == plan.idxVar) sanParams
  limCode <- limitExprCode asI64 plan.limit
  fbLimCodeMb <- case plan.fbLimit of
    Nothing -> Just Nothing
    Just fl -> map Just (limitExprCode asI64 fl)
  let coCands = Array.mapMaybe (\(Tuple i p) ->
        if i /= idxParamIdx && Set.member p candIdxVars then Just (Tuple i p) else Nothing
      ) (Array.mapWithIndex Tuple sanParams)
      initCoSet = Set.fromFoldable (map (\(Tuple _ p) -> p) coCands)
      checkCall sh aliases args =
        let resolveStep v e = case matchVarPlusPosConst v e of
              Just k -> Just k
              Nothing -> localVarName e >>= \nm -> Map.lookup nm aliases >>= \al ->
                if al.iv == v && al.off >= 1 && al.off <= 64 then Just al.off else Nothing
        in if Array.length args /= Array.length sanParams || Set.member plan.idxVar sh || Array.any containsSelf args then
          { ok: false, hasStep: false, maxStep: 0, coSet: Set.empty }
        else case Array.index args idxParamIdx >>= resolveStep plan.idxVar of
          Nothing -> { ok: false, hasStep: false, maxStep: 0, coSet: Set.empty }
          Just step ->
            let validCo = Set.fromFoldable $ Array.mapMaybe (\(Tuple ci cp) ->
                  if not (Set.member cp sh) && (Array.index args ci >>= resolveStep cp) == Just step
                    then Just cp else Nothing
                ) coCands
            in { ok: true, hasStep: true, maxStep: step, coSet: validCo }
      mergeStep a b =
        { ok: a.ok && b.ok
        , hasStep: a.hasStep || b.hasStep
        , maxStep: max a.maxStep b.maxStep
        , coSet: if not a.hasStep then b.coSet else if not b.hasStep then a.coSet else Set.intersection a.coSet b.coSet
        }
      emptyStep = { ok: true, hasStep: false, maxStep: 0, coSet: initCoSet }
      allStepIvs = Set.insert plan.idxVar initCoSet
      checkBody sh aliases e = case stripCodegenWrappers e of
        NeutralExpr (App fn args) | isSelfRef fn -> checkCall sh aliases (NonEmptyArray.toArray args)
        NeutralExpr (UncurriedApp fn args) | isSelfRef fn -> checkCall sh aliases args
        NeutralExpr (Let mbId lvl val b) ->
          if containsSelf val then { ok: false, hasStep: false, maxStep: 0, coSet: Set.empty }
          else
            let nm = localIdentOf mbId lvl
                sh' = Set.insert nm sh
                alClean = Map.filter (\al -> al.iv /= nm) (Map.delete nm aliases)
                mbAl = Array.findMap (\iv ->
                  if Set.member iv sh then Nothing
                  else map (\k -> { iv, off: k }) (matchVarPlusPosConst iv val)
                ) (Array.fromFoldable allStepIvs)
                al' = case mbAl of
                  Just al | al.iv /= nm -> Map.insert nm al alClean
                  _ -> alClean
            in checkBody sh' al' b
        NeutralExpr (Branch bs fb) ->
          Array.foldl (\acc (Pair c a) ->
            if containsSelf c then { ok: false, hasStep: false, maxStep: 0, coSet: Set.empty }
            else mergeStep acc (checkBody sh aliases a)
          ) (checkBody sh aliases fb) (NonEmptyArray.toArray bs)
        _ -> if containsSelf e then { ok: false, hasStep: false, maxStep: 0, coSet: Set.empty } else emptyStep
      guardedExprs =
        Array.mapMaybe (\a -> if a.guarded then Just a.arm else Nothing) plan.arms
        <> (if plan.fbGuarded then [ fallback ] else [])
      stepRes = Array.foldl (\acc e -> mergeStep acc (checkBody Set.empty Map.empty e)) emptyStep guardedExprs
  guard (stepRes.ok && stepRes.hasStep)
  let coVars = stepRes.coSet
      ivVars = Set.insert plan.idxVar coVars
      outerG = Just { idxVar: plan.idxVar, limit: plan.limit }
      fbOuterG = Just { idxVar: plan.idxVar, limit: fromMaybe plan.limit plan.fbLimit }
      armScans = map (\a ->
        if not a.guarded then emptySliceReadScan
        else
          let s1 = scanArmSliceReads inp.currentMod sliceMap ivVars invVars outerG a.adj a.arm
          in case a.restCond of
            Just rc -> mergeSliceReadScan (scanArmSliceReads inp.currentMod sliceMap ivVars invVars outerG a.adj rc) s1
            Nothing -> s1
      ) plan.arms
      fbScan = if plan.fbGuarded then scanArmSliceReads inp.currentMod sliceMap ivVars invVars fbOuterG plan.fbAdj fallback else emptySliceReadScan
      totalScan = Array.foldl mergeSliceReadScan fbScan armScans
  guard (isNonEmptyScan totalScan)
  let built = case fbLimCodeMb of
        Nothing -> buildBceGuard asI64 plan.idxVar (asI64 plan.idxVar) limCode false sliceMap totalScan
        Just fbLimCode ->
          let startE = asI64 plan.idxVar
              arm0Scan = fromMaybe emptySliceReadScan (Array.head armScans)
              arm0Adj = fromMaybe (-1) (map _.adj (Array.head plan.arms))
              b0 = buildBceGuard asI64 plan.idxVar startE limCode false sliceMap arm0Scan
              b1 = buildBceGuard asI64 plan.idxVar startE fbLimCode false sliceMap fbScan
              -- Only allow 2-tier empty-skip guard when no distinct invariant base decls conflict
              hasBases = not (Map.isEmpty b0.baseVarMap) || not (Map.isEmpty b1.baseVarMap)
              skip0 = if arm0Adj < 0 then " <= " else " < "
              skip1 = if plan.fbAdj < 0 then " <= " else " < "
              g0Str = "((" <> limCode <> ")" <> skip0 <> "(" <> startE <> ") || (" <> b0.guardExpr <> "))"
              g1Str = "((" <> fbLimCode <> ")" <> skip1 <> "(" <> startE <> ") || (" <> b1.guardExpr <> "))"
          in if hasBases then
               { guardExpr: "false", baseDecls: "", baseVarMap: Map.empty }
             else
               { guardExpr: "(" <> startE <> ") >= 0_i64 && " <> g0Str <> " && " <> g1Str, baseDecls: "", baseVarMap: Map.empty }
  guard (built.guardExpr /= "false")
  let usedCo = Set.fromFoldable $ Array.mapMaybe (\(Tuple (Tuple _ (Tuple (Tuple iv _) _)) _) -> if iv == plan.idxVar then Nothing else Just iv)
        (Map.toUnfoldable totalScan.affine :: Array (Tuple (Tuple String (Tuple (Tuple String Int) (Maybe SliceBceInvBase))) { minOff :: Int, maxOff :: Int, maxAdjOff :: Int }))
      nonOv = Set.insert plan.idxVar usedCo
      maxSafe = max stepRes.maxStep (max plan.maxGuardK totalScan.maxGuardK)
      condNoBce = r { sliceBce = Just (mkArmBceCtx plan.idxVar usedCo invVars nonOv maxSafe built.baseVarMap emptySliceReadScan) }
      emitArmBody armCtx armE =
        let raw = inp.emitExpr inp.renames inp.valueEnums inp.currentMod inp.allZeroArity armCtx inp.lCtx inp.aritiesMap inp.globalClassFields inp.loopBound inp.loopLive false armE
        in if continuesLoop inp.currentMod inp.lCtx armE || isJust inp.mbUnboxedRet then raw
           else boxUnbox inp.renames inp.valueEnums inp.globalClassFields inp.currentMod inp.retType (inferTypeExpr inp.currentMod inp.aritiesMap inp.globalClassFields inp.loopBound armE) raw
      emitCond cCtx cAlive cE =
        let cleanCtx = cCtx { targetUnboxedRet = Nothing, targetArrayPush = Nothing, targetStrOut = Nothing, targetUnboxedEffScalar = Nothing }
            raw = inp.emitExpr inp.renames inp.valueEnums inp.currentMod inp.allZeroArity cleanCtx (map (\l -> l { tco = false }) inp.lCtx) inp.aritiesMap inp.globalClassFields inp.loopBound cAlive false cE
        in boxUnbox inp.renames inp.valueEnums inp.globalClassFields inp.currentMod Boolean (inferTypeExpr inp.currentMod inp.aritiesMap inp.globalClassFields inp.loopBound cE) raw
      allBranchFvs = Array.foldl (\acc a -> Set.union acc (Set.union (freeVariables a.cond) (freeVariables a.arm))) (freeVariables fallback) plan.arms
      condAlive = Set.union inp.loopLive allBranchFvs
      renderedArms = Array.zipWith (\a sc ->
        let armCtx = if a.guarded && isNonEmptyScan sc
              then r { sliceBce = Just (mkArmBceCtx plan.idxVar usedCo invVars nonOv maxSafe built.baseVarMap sc) }
              else if a.guarded then condNoBce else r
            condCode = case a.restCond of
              Nothing -> emitCond (if a.guarded then condNoBce else r) condAlive a.cond
              Just rc ->
                let lhsCode = emitCond condNoBce condAlive a.guardOnly
                    rhsCode = emitCond armCtx condAlive rc
                in "(" <> lhsCode <> " && " <> rhsCode <> ")"
        in "if " <> condCode <> " {\n        " <> emitArmBody armCtx a.arm <> "\n    }"
      ) plan.arms armScans
      fbCtx = if plan.fbGuarded && isNonEmptyScan fbScan
        then r { sliceBce = Just (mkArmBceCtx plan.idxVar usedCo invVars nonOv maxSafe built.baseVarMap fbScan) }
        else if plan.fbGuarded then condNoBce else r
      fastBranch = String.joinWith " else " renderedArms <> " else {\n        " <> emitArmBody fbCtx fallback <> "\n    }"
      fastLoop = tcoLoopHead inp.loopName fastBranch <> "\n            break " <> fastBranch <> ";\n        }"
      retRefOk = case inp.mbUnboxedRet of
        Just UnboxedMaybeRef -> false
        Just UnboxedMaybeStrRef -> false
        Just (UnboxedMaybeAdtRef _) -> false
        _ -> true
      canOutlineColdFn =
        Array.null lc.captures
          && retRefOk
          && not (String.contains (Pattern "return ") inp.fallbackLoopCode)
          && not (String.contains (Pattern "break '") inp.fallbackLoopCode)
          && not (String.contains (Pattern "continue '") inp.fallbackLoopCode)
          && Map.isEmpty r.intSTArrVars
          && Map.isEmpty r.intRefVars
          && Map.isEmpty r.valRefVars
          && Map.isEmpty r.directRecPtrVars
          && Map.isEmpty r.ownedDirectRecVars
          && Map.isEmpty r.unboxedVars
          && Map.isEmpty r.borrowedTupleVars
          && Map.isEmpty r.flatRecSliceVars
          && Map.isEmpty r.adtArraySliceVars
          && Map.isEmpty r.borrowedFrozenSTArrs
          && Map.isEmpty r.stackListParams
          && Map.isEmpty r.twoListQueues
          && Map.isEmpty r.snocVecParams
          && Map.isEmpty r.snocStrParams
          && Map.isEmpty r.worklistTupleParams
          && Map.isEmpty r.linearLoopMaps
          && Map.isEmpty r.flatMapVars
          && Map.isEmpty r.unboxedRecStateVars
          && Map.isEmpty r.scalarizedRecExitVars
          && Map.isEmpty r.knownAsciiStrVars
          && Map.isEmpty r.asciiStrByteSliceVars
          && Map.isEmpty r.localDirectFns
          && Map.isEmpty r.localAdtBorrowLoops
          && Map.isEmpty r.localArenaRecLoops
          && Map.isEmpty r.localConstDicts
          && Map.isEmpty r.hoistedCtorFields
          && Map.isEmpty r.downcastAdtVars
          && Map.isEmpty r.downcastMaybeAdtVars
          && Map.isEmpty r.hoistedRefs
          && Set.isEmpty r.borrowedAdtVars
          && Set.isEmpty r.borrowedRcAdtVars
          && Set.isEmpty r.borrowedFuncVars
          && Set.isEmpty r.borrowedStrVars
          && Set.isEmpty r.stackStrVars
          && Set.isEmpty r.stackStrAccParams
          && Set.isEmpty r.localInt32Vars
          && Set.isEmpty r.sliceOnlyIntVars
          && isNothing r.activeArena
          && isNothing r.activeScopedEnv
          && Set.subset (freeVariables inp.body) (Set.fromFoldable sanParams)
      coldElseCode =
        if not canOutlineColdFn then wrapColdFallback inp.fallbackLoopCode
        else
          let activeParams = Array.filter (_ /= "_") sanParams
              pDecls = map (\p ->
                if Set.member p i32Set then "mut " <> p <> ": i32"
                else if Set.member p r.borrowedRefValVars then p <> ": &crate::UnknownType"
                else "mut " <> p <> ": " <> codegenExprTypeWithValueEnums inp.valueEnums inp.currentMod true (fromMaybe Any (Map.lookup p inp.loopBound))
              ) activeParams
              slEntries = Array.mapWithIndex Tuple (Map.toUnfoldable sliceMap :: Array (Tuple String String))
              slGens = Array.mapMaybe (\(Tuple k (Tuple arrNm _)) ->
                if Set.member arrNm r.polyIntSliceVars then Just ("__BceSl" <> show k <> ": purust_core::PurustIntSlice") else Nothing
              ) slEntries
              slDecls = map (\(Tuple k (Tuple arrNm sv)) ->
                let tyStr =
                      if Set.member arrNm r.polyIntSliceVars then "__BceSl" <> show k
                      else if Set.member arrNm r.byteSliceVars then "&[u8]"
                      else if Set.member arrNm r.int32SliceVars then "&[i32]"
                      else if Map.member arrNm r.intArraySliceVars then "&[i64]"
                      else if Map.member arrNm r.numArraySliceVars then "&[f64]"
                      else if Map.member arrNm r.f32ArraySliceVars then "&[f32]"
                      else "&[crate::UnknownType]"
                in sv <> ": " <> tyStr
              ) slEntries
              pArgs = map (\p ->
                if Map.member p sliceMap && not (Set.member p r.borrowedRefValVars) && not (Set.member p i32Set)
                  then p <> ".clone()" else p
              ) activeParams
              slArgs = map (\(Tuple _ (Tuple _ sv)) -> sv) slEntries
              genStr = if Array.null slGens then "" else "<" <> String.joinWith ", " slGens <> ">"
              retTyStr = case inp.mbUnboxedRet of
                Just urk -> unboxedRetRustType inp.valueEnums inp.currentMod urk
                Nothing -> codegenExprTypeWithValueEnums inp.valueEnums inp.currentMod true inp.retType
              retSig = if retTyStr == "" then "" else " -> " <> retTyStr
          in "#[cold]\n        #[inline(never)]\n        fn __purust_bce_slow" <> genStr <> "(" <> String.joinWith ", " (pDecls <> slDecls) <> ")" <> retSig <> " {\n            " <> inp.fallbackLoopCode <> "\n        }\n        __purust_bce_slow(" <> String.joinWith ", " (pArgs <> slArgs) <> ")"
  pure $
    "if " <> built.guardExpr <> " {\n" <>
    built.baseDecls <>
    "        " <> fastLoop <> "\n" <>
    "    } else {\n" <>
    "        " <> coldElseCode <> "\n" <>
    "    }"
