-- | Purity, Send/Sync capture eligibility, static cost estimation, and associative Int fold matching for 2-tier CPU auto-parallelism.
module Purust.CodeGen.Array.AutoPar
  ( PureFnInfo
  , ParOpKind(..)
  , ParPlan
  , FoldAssocOp(..)
  , computeModulePureFns
  , analyzeParBody
  , isScalarCopyType
  , isValueSendSync
  , planFromCost
  , parOutKind
  , matchAssocIntFold
  , foldAssocCombineRust
  , hasSpecialLocalCapture
  , hasSpecialLocalCaptureExceptSlices
  , isPureExprWith
  , estimateExprCost
  , wrapParMapSlice
  , wrapParFilterSlice
  , wrapParZipSlice
  , wrapParFoldSlice
  , wrapParFoldRange
  ) where

import Prelude

import Data.Array as Array
import Data.Array.NonEmpty as NonEmptyArray
import Data.Foldable (foldl)
import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe, isJust)
import Data.Set (Set)
import Data.Set as Set
import Data.String as String
import Data.String.Pattern (Pattern(..), Replacement(..))
import Data.Tuple (Tuple(..))
import PureScript.Backend.Optimizer.CoreFn (ExprType(..), Ident(..), Literal(..), ModuleName(..), Prop(..), Qualified(..))
import PureScript.Backend.Optimizer.Semantics (NeutralExpr(..))
import PureScript.Backend.Optimizer.Syntax (BackendOperator(..), BackendOperator2(..), BackendOperatorNum(..), BackendOperatorOrd(..), BackendSyntax(..), Pair(..))
import Purust.CodeGen.Ir.Analysis (matchFusedOptCall)
import Purust.CodeGen.Ir.Int32 (exprSmallIntBound)
import Purust.CodeGen.TypeRepr (directCallName, extractAllArgTypes, extractFinalRetType, freeVariables, localIdentOf, localVarName, sanitizeIdent, stripCodegenWrappers, unwrapType)
import Purust.CodeGen.Types (FusedOptCall(..), ReuseContext)
import Purust.DataLayout (ValueEnums, isOpaqueForeignType, isValueEnum)

type PureFnInfo =
  { cost :: Int
  , hasLoop :: Boolean
  , sendSyncRc :: Boolean
  }

data ParOpKind
  = ParMap
  | ParZipWith
  | ParFilter
  | ParFold

derive instance eqParOpKind :: Eq ParOpKind

type ParPlan =
  { minLen :: Int
  , minChunk :: Int
  , estimatedOps :: Int
  , hasLoop :: Boolean
  }

data FoldAssocOp
  = FoldAddI32
  | FoldMulI32
  | FoldBitAndI32
  | FoldBitOrI32
  | FoldBitXorI32
  | FoldMinI32
  | FoldMaxI32

derive instance eqFoldAssocOp :: Eq FoldAssocOp

type CostEst = { ops :: Int, hasLoop :: Boolean }

-- | Returns true when a PureScript type compiles to a `Copy + Send + Sync` Rust
-- | scalar type in both single-threaded (`Rc`) and multi-threaded (`Arc`) modes.
isScalarCopyType :: ValueEnums -> String -> ExprType -> Boolean
isScalarCopyType valueEnums _ ty = case unwrapType ty of
  Int -> true
  Number -> true
  Boolean -> true
  Char -> true
  Unit -> true
  ADT className fqn _ ->
    let modName = String.replaceAll (Pattern ".") (Replacement "_") (String.joinWith "_" (Array.dropEnd 1 fqn))
        actualName = fromMaybe className (Array.last fqn)
    in not (isEffectOrForbiddenMod modName)
         && not (isOpaqueForeignType valueEnums modName actualName)
         && isValueEnum valueEnums modName actualName
  _ -> false

-- | Returns true when a captured variable or value of type `ty` is safe to share
-- | across worker threads in the current ownership mode (`threaded`).
isValueSendSync :: Boolean -> ValueEnums -> String -> ExprType -> Boolean
isValueSendSync threaded valueEnums currentMod ty
  | isScalarCopyType valueEnums currentMod ty = true
  | not threaded = false
  | otherwise = isThreadedSafeType ty

isThreadedSafeType :: ExprType -> Boolean
isThreadedSafeType ty = case unwrapType ty of
  Int -> true
  Number -> true
  Boolean -> true
  Char -> true
  Unit -> true
  String -> true
  Any -> true
  Array elemTy -> isThreadedSafeType elemTy
  Record (Row fields _) -> Array.all (\(Tuple _ fty) -> isThreadedSafeType fty) fields
  ADT className fqn args ->
    let modName = String.replaceAll (Pattern ".") (Replacement "_") (String.joinWith "_" (Array.dropEnd 1 fqn))
        actualName = fromMaybe className (Array.last fqn)
    in not (isEffectOrForbiddenMod modName)
         && not (modName == "Foreign" && actualName == "Foreign")
         && Array.all isThreadedSafeType args
  Func args ret -> Array.all isThreadedSafeType args && isThreadedSafeType ret
  _ -> false

isEffectOrForbiddenMod :: String -> Boolean
isEffectOrForbiddenMod modName =
  modName == "Effect"
    || modName == "Effect_Aff"
    || modName == "Effect_Aff_AVar"
    || modName == "Effect_Aff_Compat"
    || modName == "Effect_AVar"
    || modName == "Effect_Console"
    || modName == "Effect_Exception"
    || modName == "Effect_Exception_Unsafe"
    || modName == "Effect_Ref"
    || modName == "Effect_Uncurried"
    || modName == "Effect_Unsafe"
    || modName == "Control_Monad_ST"
    || modName == "Control_Monad_ST_Internal"
    || modName == "Control_Monad_ST_Ref"
    || modName == "Control_Monad_ST_Uncurried"
    || modName == "Data_Array_ST"
    || modName == "Data_Array_ST_Iterator"
    || modName == "Foreign_Object_ST"
    || modName == "Partial"
    || modName == "Partial_Unsafe"
    || modName == "Unsafe_Coerce"
    || modName == "Debug"
    || modName == "Debug_Trace"
    || String.indexOf (Pattern "Node_") modName == Just 0

hasPartialConstraint :: ExprType -> Boolean
hasPartialConstraint = case _ of
  ForAll _ inner -> hasPartialConstraint inner
  ConstrainedType cs inner ->
    Array.any (\(Tuple cls _) -> cls == [ "Prim", "Partial" ]) cs || hasPartialConstraint inner
  _ -> false

-- | Known pure, non-trapping standard library functions and their per-call cost.
knownPureExternalCost :: String -> Maybe Int
knownPureExternalCost name
  | String.indexOf (Pattern "Data_Int_Bits_") name == Just 0 = Just 1
  | name == "Data_EuclideanRing_intDiv" || name == "Data_EuclideanRing_intMod" = Just 4
  | name == "Data_Semiring_intAdd" || name == "Data_Ring_intSub" = Just 1
  | name == "Data_Semiring_intMul" = Just 2
  | name == "Data_Int_toNumber" || name == "Data_Int_even" || name == "Data_Int_odd" = Just 1
  | name == "Data_Int_floor" || name == "Data_Int_ceil" || name == "Data_Int_round" || name == "Data_Int_trunc" = Just 2
  | name == "Data_Int_pow" = Just 16
  | name == "Data_Number_abs" || name == "Data_Number_floor" || name == "Data_Number_ceil"
      || name == "Data_Number_round" || name == "Data_Number_trunc"
      || name == "Data_Number_isFinite" || name == "Data_Number_isNaN"
      || name == "Data_Number_min" || name == "Data_Number_max" = Just 2
  | String.indexOf (Pattern "Data_Number_") name == Just 0 = Just 16
  | String.indexOf (Pattern "Math_") name == Just 0 = Just 16
  | name == "Data_Ord_abs" || name == "Data_Ord_min" || name == "Data_Ord_max" || name == "Data_Ord_clamp" = Just 2
  | name == "Data_Boolean_otherwise" = Just 0
  | name == "Control_Category_identity" = Just 0
  | name == "Data_Function_const" || name == "Data_Function_flip" = Just 0
  | name == "Data_Array_length" = Just 1
  | name == "Data_Array_index" || name == "Data_Array_indexImpl" = Just 3
  | otherwise = Nothing

isUnreachableFallback :: NeutralExpr -> Boolean
isUnreachableFallback e = case stripCodegenWrappers e of
  NeutralExpr (Fail _) -> true
  NeutralExpr PrimUndefined -> true
  _ -> false

-- | Compute per-module summaries of pure top-level functions (2 passes for local helper chains).
computeModulePureFns
  :: ValueEnums
  -> String
  -> Map String ExprType
  -> Array { recursive :: Boolean, bindings :: Array (Tuple Ident NeutralExpr) }
  -> Map String PureFnInfo
computeModulePureFns valueEnums currentMod aritiesMap groups =
  let
    pass prev = foldl (\acc g ->
      let selfNames = if g.recursive then Set.fromFoldable (map (\(Tuple (Ident nm) _) -> currentMod <> "_" <> sanitizeIdent nm) g.bindings) else Set.empty
      in foldl (\m (Tuple (Ident nm) expr) ->
        let fullName = currentMod <> "_" <> sanitizeIdent nm
        in case Map.lookup fullName aritiesMap of
          Nothing -> m
          Just rawTy ->
            let args = extractAllArgTypes rawTy
                retTy = extractFinalRetType rawTy
                sigOk = not (hasPartialConstraint rawTy)
                  && Array.all isThreadedSafeType args
                  && isThreadedSafeType retTy
                isPureScalarConst = Array.null args && isScalarCopyType valueEnums currentMod retTy
                rcOk = Array.all (isScalarCopyType valueEnums currentMod) args
                  && isScalarCopyType valueEnums currentMod retTy
                unwrappedBody = stripLeadingLambdas expr
                knownMap = Map.union m prev
                pureBody = isPureExprWith currentMod knownMap selfNames unwrappedBody
            in if sigOk && (not (Array.null args) || isPureScalarConst) && pureBody then
                 let est0 = if isPureScalarConst then { ops: 0, hasLoop: false } else estimateExprCost currentMod knownMap selfNames unwrappedBody
                     est = if g.recursive then
                             let trip = fromMaybe 16 (extractLoopTripHint "" unwrappedBody unwrappedBody)
                                 scaled = min 50000 (max 1 est0.ops * trip)
                             in { ops: max 32 scaled, hasLoop: true }
                           else est0
                 in Map.insert fullName { cost: min 50000 est.ops, hasLoop: est.hasLoop, sendSyncRc: rcOk } m
               else m
      ) acc g.bindings
    ) Map.empty groups
    p1 = pass Map.empty
  in pass p1

stripLeadingLambdas :: NeutralExpr -> NeutralExpr
stripLeadingLambdas e = case stripCodegenWrappers e of
  NeutralExpr (Abs _ body) -> stripLeadingLambdas body
  NeutralExpr (UncurriedAbs _ body) -> stripLeadingLambdas body
  other -> other

-- | Conservative purity and non-trapping check for parallel worker bodies.
isPureExprWith :: String -> Map String PureFnInfo -> Set String -> NeutralExpr -> Boolean
isPureExprWith currentMod pureFns allowedRec = go Set.empty
  where
  go localBinds expr = case stripCodegenWrappers expr of
    NeutralExpr (Local _ _) -> true
    NeutralExpr (Lit lit) -> case lit of
      LitArray elems -> Array.all (go localBinds) elems
      LitRecord props -> Array.all (\(Prop _ v) -> go localBinds v) props
      _ -> true
    NeutralExpr (Var q@(Qualified mbMod (Ident nm))) ->
      let fullName = case mbMod of
            Just (ModuleName m) -> String.replaceAll (Pattern ".") (Replacement "_") m <> "_" <> sanitizeIdent nm
            Nothing -> currentMod <> "_" <> sanitizeIdent nm
          modStr = case mbMod of
            Just (ModuleName m) -> String.replaceAll (Pattern ".") (Replacement "_") m
            Nothing -> currentMod
      in not (isEffectOrForbiddenMod modStr)
           && (Map.member fullName pureFns
                 || Set.member fullName allowedRec
                 || isJust (knownPureExternalCost fullName)
                 || isPureCtorVar q)
    NeutralExpr (PrimOp op) -> case op of
      Op1 _ a -> go localBinds a
      Op2 op2 a b -> case op2 of
        -- Indexing an arbitrary captured array in parallel is safe only if the
        -- capture itself passed `isValueSendSync` (checked separately on outerFree).
        OpArrayIndex -> go localBinds a && go localBinds b
        _ -> go localBinds a && go localBinds b
    NeutralExpr (CtorSaturated (Qualified mbMod _) _ _ _ fields) ->
      let modStr = case mbMod of
            Just (ModuleName m) -> String.replaceAll (Pattern ".") (Replacement "_") m
            Nothing -> currentMod
      in not (isEffectOrForbiddenMod modStr)
           && Array.all (\(Tuple _ e) -> go localBinds e) fields
    NeutralExpr (Accessor target _) -> go localBinds target
    NeutralExpr (Update target props) ->
      go localBinds target && Array.all (\(Prop _ v) -> go localBinds v) props
    NeutralExpr (Let mbId lvl val body) ->
      let nm = localIdentOf mbId lvl
      in go localBinds val && go (Set.insert nm localBinds) body
    NeutralExpr (LetRec _ binds body) ->
      let recNames = foldl (\s (Tuple (Ident n) _) -> Set.insert (sanitizeIdent n) s) localBinds (NonEmptyArray.toArray binds)
      in Array.all (\(Tuple _ rhs) -> go recNames (stripLeadingLambdas rhs)) (NonEmptyArray.toArray binds)
           && go recNames body
    NeutralExpr (Branch branches fallback) ->
      Array.all (\(Pair c b) -> go localBinds c && go localBinds b) (NonEmptyArray.toArray branches)
        && (isUnreachableFallback fallback || go localBinds fallback)
    NeutralExpr (App fn args) ->
      case matchFusedOptCall currentMod expr of
        Just (OptArrayIndex arrE idxE) -> go localBinds arrE && go localBinds idxE
        _ ->
          let fnOk = case localVarName fn of
                Just nm -> Set.member nm localBinds
                Nothing -> go localBinds fn
          in fnOk && Array.all (go localBinds) (NonEmptyArray.toArray args)
    NeutralExpr (UncurriedApp fn args) ->
      case matchFusedOptCall currentMod expr of
        Just (OptArrayIndex arrE idxE) -> go localBinds arrE && go localBinds idxE
        _ ->
          let fnOk = case localVarName fn of
                Just nm -> Set.member nm localBinds
                Nothing -> go localBinds fn
          in fnOk && Array.all (go localBinds) args
    -- Reject Effects, ST, Fail (outside unreachable Branch fallback), closures, dynamic CtorDef, PrimUndefined
    _ -> false

  isPureCtorVar (Qualified mbMod (Ident nm)) =
    let modStr = case mbMod of
          Just (ModuleName m) -> String.replaceAll (Pattern ".") (Replacement "_") m
          Nothing -> currentMod
        firstCh = String.take 1 nm
    in not (isEffectOrForbiddenMod modStr) && firstCh >= "A" && firstCh <= "Z"

-- | Check whether a variable name in `outerFree` has any non-standard local representation
-- | in `ReuseContext` that cannot be captured by a `Sync` closure.
hasSpecialLocalCapture :: ReuseContext -> String -> Boolean
hasSpecialLocalCapture r v =
  hasSpecialLocalCaptureExceptSlices r v
    || Set.member v r.borrowedRefValVars
    || Map.member v r.intArraySliceVars
    || Set.member v r.int32SliceVars
    || Set.member v r.sliceOnlyIntVars
    || Map.member v r.numArraySliceVars

-- | Same as `hasSpecialLocalCapture`, excluding read-only flat slice vars (`&[i32]`/`&[i64]`/`&[f64]`)
-- | and `&Value` borrow params (`borrowedRefValVars`), which `AutoParCaps`/`AutoGpuCaps`
-- | borrow directly as read-only `&Value` or slices.
hasSpecialLocalCaptureExceptSlices :: ReuseContext -> String -> Boolean
hasSpecialLocalCaptureExceptSlices r v =
  Map.member v r.hoistedRefs
    || Map.member v r.intRefVars
    || Map.member v r.valRefVars
    || Map.member v r.intSTArrVars
    || Set.member v r.borrowedStrVars
    || Set.member v r.stackStrVars
    || Map.member v r.packedStr7Vars
    || Set.member v r.borrowedAdtVars
    || Set.member v r.borrowedRcAdtVars
    || Set.member v r.borrowedFuncVars
    || Map.member v r.directRecPtrVars
    || Map.member v r.borrowedTupleVars
    || Map.member v r.unboxedTupleElemVars
    || Map.member v r.worklistTupleParams
    || Map.member v r.worklistNextVars
    || Map.member v r.flatMapVars
    || Map.member v r.hoistedForeignObjVars
    || Map.member v r.linearLoopMaps
    || Map.member v r.linearMapScalarRec
    || Map.member v r.stackListParams
    || Map.member v r.twoListQueues
    || Map.member v r.snocVecParams
    || Map.member v r.snocStrParams
    || Set.member v r.stackStrAccParams
    || Map.member v r.unboxedVars
    || Map.member v r.unboxedRecStateVars
    || Map.member v r.boxedArraySliceVars
    || Map.member v r.adtArraySliceVars
    || Map.member v r.downcastAdtVars
    || Map.member v r.downcastMaybeAdtVars
    || Map.member v r.hoistedCtorFields
    || Map.member v r.scalarizedRecExitVars
    || Map.member v r.deferredDirectEffVars
    || Map.member v r.localDirectFns
    || Map.member v r.localRangeFns
    || Map.member v r.hoParamVars
    || Map.member v r.lazySelfVars

-- | Estimate per-element ALU cost and loop presence for threshold calibration.
estimateExprCost :: String -> Map String PureFnInfo -> Set String -> NeutralExpr -> CostEst
estimateExprCost currentMod pureFns allowedRec = go
  where
  addC a b = { ops: min 50000 (a.ops + b.ops), hasLoop: a.hasLoop || b.hasLoop }
  maxC a b = { ops: max a.ops b.ops, hasLoop: a.hasLoop || b.hasLoop }
  go expr = case stripCodegenWrappers expr of
    NeutralExpr (Local _ _) -> { ops: 0, hasLoop: false }
    NeutralExpr (Lit lit) -> case lit of
      LitArray elems -> foldl (\a e -> addC a (go e)) { ops: 1, hasLoop: false } elems
      LitRecord props -> foldl (\a (Prop _ e) -> addC a (go e)) { ops: 1, hasLoop: false } props
      _ -> { ops: 0, hasLoop: false }
    NeutralExpr (Var (Qualified mbMod (Ident nm))) ->
      let fullName = case mbMod of
            Just (ModuleName m) -> String.replaceAll (Pattern ".") (Replacement "_") m <> "_" <> sanitizeIdent nm
            Nothing -> currentMod <> "_" <> sanitizeIdent nm
      in case Map.lookup fullName pureFns of
           Just info -> { ops: info.cost, hasLoop: info.hasLoop }
           Nothing -> case knownPureExternalCost fullName of
             Just c -> { ops: c, hasLoop: false }
             Nothing -> if Set.member fullName allowedRec then { ops: 1, hasLoop: true } else { ops: 1, hasLoop: false }
    NeutralExpr (PrimOp op) -> case op of
      Op1 _ a -> addC { ops: 1, hasLoop: false } (go a)
      Op2 op2 a b ->
        let w = case op2 of
              OpIntNum OpMultiply -> 2
              OpIntNum OpDivide -> 4
              OpIntNum OpMod -> 4
              OpNumberNum OpDivide -> 3
              _ -> 1
        in addC { ops: w, hasLoop: false } (addC (go a) (go b))
    NeutralExpr (App fn args) ->
      case matchFusedOptCall currentMod expr of
        Just (OptArrayIndex arrE idxE) -> addC { ops: 3, hasLoop: false } (addC (go arrE) (go idxE))
        _ ->
          let fc = go fn
              ac = foldl (\a e -> addC a (go e)) { ops: 0, hasLoop: false } (NonEmptyArray.toArray args)
          in addC { ops: 1, hasLoop: false } (addC fc ac)
    NeutralExpr (UncurriedApp fn args) ->
      case matchFusedOptCall currentMod expr of
        Just (OptArrayIndex arrE idxE) -> addC { ops: 3, hasLoop: false } (addC (go arrE) (go idxE))
        _ ->
          let fc = go fn
              ac = foldl (\a e -> addC a (go e)) { ops: 0, hasLoop: false } args
          in addC { ops: 1, hasLoop: false } (addC fc ac)
    NeutralExpr (CtorSaturated _ _ _ _ fields) ->
      foldl (\a (Tuple _ e) -> addC a (go e)) { ops: 1, hasLoop: false } fields
    NeutralExpr (Accessor target _) -> addC { ops: 1, hasLoop: false } (go target)
    NeutralExpr (Update target props) ->
      foldl (\a (Prop _ e) -> addC a (go e)) (addC { ops: 1, hasLoop: false } (go target)) props
    NeutralExpr (Let _ _ val body) -> addC (go val) (go body)
    NeutralExpr (LetRec _ binds body) ->
      let loopsC = foldl (\acc (Tuple (Ident bName) rhs) ->
            let raw = go (stripLeadingLambdas rhs)
                trip = fromMaybe 16 (extractLoopTripHint (sanitizeIdent bName) rhs body)
                scaled = min 50000 (max 1 raw.ops * trip)
            in addC acc { ops: max 32 scaled, hasLoop: true }
          ) { ops: 0, hasLoop: false } (NonEmptyArray.toArray binds)
      in addC loopsC (go body)
    NeutralExpr (Branch branches fallback) ->
      let conds = foldl (\a (Pair c _) -> addC a (go c)) { ops: 0, hasLoop: false } (NonEmptyArray.toArray branches)
          arms = foldl (\a (Pair _ b) -> maxC a (go b)) { ops: 0, hasLoop: false } (NonEmptyArray.toArray branches)
          fb = if isUnreachableFallback fallback then { ops: 0, hasLoop: false } else go fallback
      in addC { ops: 2, hasLoop: false } (addC conds (maxC arms fb))
    _ -> { ops: 0, hasLoop: false }

extractLoopTripHint :: String -> NeutralExpr -> NeutralExpr -> Maybe Int
extractLoopTripHint bindName rhs body = case goRhs rhs of
  Just k -> Just k
  Nothing -> findInitTrip body
  where
  goRhs e = case stripCodegenWrappers e of
    NeutralExpr (Abs _ b) -> goRhs b
    NeutralExpr (UncurriedAbs _ b) -> goRhs b
    NeutralExpr (Let _ _ _ b) -> goRhs b
    NeutralExpr (Branch branches _) ->
      Array.findMap (\(Pair c _) -> findCmpBound c) (NonEmptyArray.toArray branches)
    _ -> Nothing
  findCmpBound e = case stripCodegenWrappers e of
    NeutralExpr (PrimOp (Op2 (OpIntOrd _) a b)) ->
      case stripCodegenWrappers a, stripCodegenWrappers b of
        NeutralExpr (Lit (LitInt k)), _ | k >= 4 && k <= 4096 -> Just k
        _, NeutralExpr (Lit (LitInt k)) | k >= 4 && k <= 4096 -> Just k
        _, _ -> Nothing
    NeutralExpr (PrimOp (Op2 OpBooleanAnd a b)) -> case findCmpBound a of
      Just k -> Just k
      Nothing -> findCmpBound b
    NeutralExpr (PrimOp (Op2 OpBooleanOr a b)) -> case findCmpBound a of
      Just k -> Just k
      Nothing -> findCmpBound b
    _ -> Nothing
  -- For countdown loops (`go 64 x0` with `k <= 0`), recover the initial count literal.
  findInitTrip e = case stripCodegenWrappers e of
    NeutralExpr (App fn args)
      | localVarName fn == Just bindName ->
          Array.findMap matchLitTrip (NonEmptyArray.toArray args)
    NeutralExpr (UncurriedApp fn args)
      | localVarName fn == Just bindName ->
          Array.findMap matchLitTrip args
    NeutralExpr (Let _ _ _ b) -> findInitTrip b
    _ -> Nothing
  matchLitTrip a = case stripCodegenWrappers a of
    NeutralExpr (Lit (LitInt k)) | k >= 4 && k <= 4096 -> Just k
    _ -> Nothing

-- | Master eligibility and threshold planner for 2-tier CPU auto-parallelism.
analyzeParBody
  :: ValueEnums
  -> String
  -> ReuseContext
  -> Map String ExprType
  -> Array String
  -> ParOpKind
  -> NeutralExpr
  -> Maybe ParPlan
analyzeParBody valueEnums currentMod reuseContext bound localParams opKind body
  | not reuseContext.autoPar = Nothing
  | isJust reuseContext.activeArena = Nothing
  | isJust reuseContext.activeScopedEnv = Nothing
  | otherwise =
      let
        paramSet = Set.fromFoldable (Array.filter (_ /= "_") localParams)
        outerFvs = Set.difference (freeVariables body) paramSet
        capturesOk = Array.all (\v ->
          not (hasSpecialLocalCapture reuseContext v)
            && case Map.lookup v bound of
                 Just vTy -> isValueSendSync reuseContext.threadedMode valueEnums currentMod vTy
                 Nothing -> false
        ) (Array.fromFoldable outerFvs)
        pureOk = isPureExprWith currentMod reuseContext.localPureFns Set.empty body
      in
        if not capturesOk || not pureOk then Nothing
        else
          let
            est = estimateExprCost currentMod reuseContext.localPureFns Set.empty body
          in
            Just (planFromCost opKind est.ops est.hasLoop)

planFromCost :: ParOpKind -> Int -> Boolean -> ParPlan
planFromCost opKind rawOps hasLoop =
  let
    effOps = max 1 (if hasLoop then max 32 rawOps else rawOps)
    minLen = case opKind of
      ParMap ->
        let cMin = max 64 ((1800000 + effOps - 1) / effOps)
        in if effOps <= 4 then max 200000 cMin
           else if effOps <= 12 then max 64000 cMin
           else cMin
      ParZipWith ->
        let cMin = max 64 ((1800000 + effOps - 1) / effOps)
        in if effOps <= 4 then max 200000 cMin
           else if effOps <= 12 then max 64000 cMin
           else cMin
      ParFilter ->
        let cMin = max 128 ((2200000 + effOps - 1) / effOps)
        in if effOps <= 8 then max 100000 cMin
           else cMin
      ParFold ->
        let cMin = max 128 ((2200000 + effOps - 1) / effOps)
        in if effOps <= 4 then max 500000 cMin
           else if effOps <= 12 then max 64000 cMin
           else cMin
    minChunk = max 16 (min 4096 (minLen / 16))
  in
    { minLen, minChunk, estimatedOps: effOps, hasLoop }

parOutKind
  :: Boolean
  -> ValueEnums
  -> String
  -> ExprType
  -> Maybe { elemTy :: ExprType, isInt32 :: Boolean, wrap :: String -> String }
parOutKind threaded valueEnums currentMod outTy = case unwrapType outTy of
  Int -> Just { elemTy: Int, isInt32: true, wrap: \v -> "crate::mk_int32_array(" <> v <> ")" }
  Number -> Just { elemTy: Number, isInt32: false, wrap: \v -> "crate::mk_number_array(" <> v <> ")" }
  Boolean | not threaded ->
    Just { elemTy: Boolean, isInt32: false, wrap: \v -> "crate::mk_array(" <> v <> ".into_iter().map(purust_core::Value::Bool).collect())" }
  Char | not threaded ->
    Just { elemTy: Char, isInt32: false, wrap: \v -> "crate::mk_array(" <> v <> ".into_iter().map(purust_core::Value::Char).collect())" }
  _ | not threaded && isScalarCopyType valueEnums currentMod outTy ->
    case unwrapType outTy of
      Unit -> Just { elemTy: Unit, isInt32: false, wrap: \v -> "crate::mk_array(" <> v <> ".into_iter().map(|_| purust_core::Value::Unit).collect())" }
      _ -> Just { elemTy: outTy, isInt32: false, wrap: \v -> "crate::mk_array(" <> v <> ".into_iter().map(|__pe| __pe.__purust_box()).collect())" }
  _ | threaded && isValueSendSync true valueEnums currentMod outTy ->
    Just { elemTy: Any, isInt32: false, wrap: \v -> "crate::mk_array(" <> v <> ")" }
  _ -> Nothing

-- | Match associative 32-bit Int fold steps `op acc elemExpr` (or `op elemExpr acc`)
-- | where `accParam` does not appear free in `elemExpr`.
-- | Strictly excludes `Number` (`f64`) to preserve IEEE-754 non-associativity.
-- | `OpMultiply` is accepted only when `elemExpr` is proven within `[-2^21, 2^21]`
-- | so sequential JS `int_mul` matches exact associative 32-bit `wrapping_mul`.
matchAssocIntFold :: String -> String -> NeutralExpr -> Maybe { op :: FoldAssocOp, elemExpr :: NeutralExpr }
matchAssocIntFold currentMod accParam rawBody
  | accParam == "_" = Nothing
  | otherwise = go rawBody
  where
  splitSym a b =
    if localVarName a == Just accParam && not (Set.member accParam (freeVariables b)) then Just b
    else if localVarName b == Just accParam && not (Set.member accParam (freeVariables a)) then Just a
    else Nothing
  go e = case stripCodegenWrappers e of
    NeutralExpr (PrimOp (Op2 (OpIntNum OpAdd) a b)) ->
      map (\elemExpr -> { op: FoldAddI32, elemExpr }) (splitSym a b)
    NeutralExpr (PrimOp (Op2 (OpIntNum OpMultiply) a b)) ->
      case splitSym a b of
        Just elemExpr | isJust (exprSmallIntBound elemExpr) -> Just { op: FoldMulI32, elemExpr }
        _ -> Nothing
    NeutralExpr (PrimOp (Op2 OpIntBitAnd a b)) ->
      map (\elemExpr -> { op: FoldBitAndI32, elemExpr }) (splitSym a b)
    NeutralExpr (PrimOp (Op2 OpIntBitOr a b)) ->
      map (\elemExpr -> { op: FoldBitOrI32, elemExpr }) (splitSym a b)
    NeutralExpr (PrimOp (Op2 OpIntBitXor a b)) ->
      map (\elemExpr -> { op: FoldBitXorI32, elemExpr }) (splitSym a b)
    NeutralExpr (App fn args) -> matchBitOrOrdCall fn (NonEmptyArray.toArray args)
    NeutralExpr (UncurriedApp fn args) -> matchBitOrOrdCall fn args
    NeutralExpr (Let mbId lvl val inner)
      | not (Set.member accParam (freeVariables val)) ->
          let nm = localIdentOf mbId lvl
          in if nm == accParam || nm == "_" then Nothing
             else map (\m -> m { elemExpr = NeutralExpr (Let mbId lvl val m.elemExpr) }) (go inner)
    NeutralExpr (Branch branches def) -> case NonEmptyArray.toArray branches of
      [ Pair cond arm ] -> matchMinMaxBranch cond arm def
      _ -> Nothing
    _ -> Nothing

  matchBitOrOrdCall fn args = case directCallName currentMod fn, args of
    Just "Data_Int_Bits_and", [ a, b ] -> map (\elemExpr -> { op: FoldBitAndI32, elemExpr }) (splitSym a b)
    Just "Data_Int_Bits_or", [ a, b ] -> map (\elemExpr -> { op: FoldBitOrI32, elemExpr }) (splitSym a b)
    Just "Data_Int_Bits_xor", [ a, b ] -> map (\elemExpr -> { op: FoldBitXorI32, elemExpr }) (splitSym a b)
    Just "Data_Ord_min", [ dict, a, b ]
      | directCallName currentMod dict == Just "Data_Ord_ordInt" ->
          map (\elemExpr -> { op: FoldMinI32, elemExpr }) (splitSym a b)
    Just "Data_Ord_max", [ dict, a, b ]
      | directCallName currentMod dict == Just "Data_Ord_ordInt" ->
          map (\elemExpr -> { op: FoldMaxI32, elemExpr }) (splitSym a b)
    _, _ -> Nothing

  matchMinMaxBranch cond arm def = case stripCodegenWrappers cond of
    NeutralExpr (PrimOp (Op2 (OpIntOrd ordOp) lhs rhs)) ->
      let
        isAcc x = localVarName x == Just accParam
        checkWith other isLtLike accOnTrue =
          if Set.member accParam (freeVariables other) then Nothing
          else
            let op = if isLtLike == accOnTrue then FoldMinI32 else FoldMaxI32
            in Just { op, elemExpr: other }
        ltLike = ordOp == OpLt || ordOp == OpLte
        gtLike = ordOp == OpGt || ordOp == OpGte
      in
        if not (ltLike || gtLike) then Nothing
        else if isAcc lhs && isAcc arm && sameSimpleExpr rhs def then
          checkWith rhs ltLike true
        else if isAcc lhs && isAcc def && sameSimpleExpr rhs arm then
          checkWith rhs ltLike false
        else if isAcc rhs && isAcc arm && sameSimpleExpr lhs def then
          checkWith lhs gtLike true
        else if isAcc rhs && isAcc def && sameSimpleExpr lhs arm then
          checkWith lhs gtLike false
        else Nothing
    _ -> Nothing

  sameSimpleExpr x y = case stripCodegenWrappers x, stripCodegenWrappers y of
    NeutralExpr (Local _ _), NeutralExpr (Local _ _) -> localVarName x == localVarName y
    NeutralExpr (Lit (LitInt a)), NeutralExpr (Lit (LitInt b)) -> a == b
    _, _ -> false

foldAssocCombineRust :: FoldAssocOp -> String
foldAssocCombineRust = case _ of
  FoldAddI32 -> "|__pa: i32, __pb: i32| __pa.wrapping_add(__pb)"
  FoldMulI32 -> "|__pa: i32, __pb: i32| __pa.wrapping_mul(__pb)"
  FoldBitAndI32 -> "|__pa: i32, __pb: i32| __pa & __pb"
  FoldBitOrI32 -> "|__pa: i32, __pb: i32| __pa | __pb"
  FoldBitXorI32 -> "|__pa: i32, __pb: i32| __pa ^ __pb"
  FoldMinI32 -> "|__pa: i32, __pb: i32| __pa.min(__pb)"
  FoldMaxI32 -> "|__pa: i32, __pb: i32| __pa.max(__pb)"

wrapParMapSlice :: ParPlan -> Boolean -> String -> String -> String -> (String -> String) -> String -> String
wrapParMapSlice plan withIndex sliceVar elemPat closureBody wrapOut seqArm =
  let
    parFn = if withIndex then "par_map_indexed_slice" else "par_map_slice"
    parParams = if withIndex then "|__map_i, " <> elemPat <> "|" else "|" <> elemPat <> "|"
    parCall = "purust_core::purust_par::" <> parFn <> "(" <> sliceVar <> ", " <> show plan.minChunk <> "usize, " <> parParams <> " {\n" <> closureBody <> "\n            })"
  in
    "if " <> sliceVar <> ".len() >= " <> show plan.minLen <> "usize {\n"
      <> "            " <> wrapOut parCall <> "\n"
      <> "        } else {\n"
      <> seqArm <> "\n"
      <> "        }"

wrapParFilterSlice :: ParPlan -> Boolean -> String -> String -> String -> String -> String -> String
wrapParFilterSlice plan isCopy sliceVar elemPat predBody wrapFn seqArm =
  let
    parFn = if isCopy then "par_filter_copy_slice" else "par_filter_clone_slice"
    parCall = "purust_core::purust_par::" <> parFn <> "(" <> sliceVar <> ", " <> show plan.minChunk <> "usize, |" <> elemPat <> "| {\n" <> predBody <> "\n            })"
  in
    "if " <> sliceVar <> ".len() >= " <> show plan.minLen <> "usize {\n"
      <> "            " <> wrapFn <> "(" <> parCall <> ")\n"
      <> "        } else {\n"
      <> seqArm <> "\n"
      <> "        }"

wrapParZipSlice :: ParPlan -> String -> String -> String -> String -> String -> (String -> String) -> String -> String
wrapParZipSlice plan sliceA sliceB lenVar paramsPat closureBody wrapOut seqArm =
  let
    parCall = "purust_core::purust_par::par_zip_with_slice(&" <> sliceA <> "[.." <> lenVar <> "], &" <> sliceB <> "[.." <> lenVar <> "], " <> show plan.minChunk <> "usize, |" <> paramsPat <> "| {\n" <> closureBody <> "\n            })"
  in
    "if " <> lenVar <> " >= " <> show plan.minLen <> "usize {\n"
      <> "            " <> wrapOut parCall <> "\n"
      <> "        } else {\n"
      <> seqArm <> "\n"
      <> "        }"

wrapParFoldSlice :: ParPlan -> FoldAssocOp -> String -> String -> String -> String -> String
wrapParFoldSlice plan assocOp sliceVar paramsPat mapBody seqArm =
  "if " <> sliceVar <> ".len() >= " <> show plan.minLen <> "usize && ((__fl_acc as i32) as i64) == __fl_acc {\n"
    <> "            __fl_acc = purust_core::purust_par::par_foldl_i32_slice(" <> sliceVar <> ", __fl_acc as i32, " <> show plan.minChunk <> "usize, |" <> paramsPat <> "| {\n" <> mapBody <> "\n            }, " <> foldAssocCombineRust assocOp <> ") as i64;\n"
    <> "        } else {\n"
    <> seqArm <> "\n"
    <> "        }"

wrapParFoldRange :: ParPlan -> FoldAssocOp -> Boolean -> String -> String -> String -> String
wrapParFoldRange plan assocOp bidir paramName mapBody seqArm =
  let
    bidirStr = if bidir then "true" else "false"
    lenExpr =
      if bidir then
        "if __rf_lo <= __rf_hi { (__rf_hi as i128 - __rf_lo as i128 + 1) as u64 } else { (__rf_lo as i128 - __rf_hi as i128 + 1) as u64 }"
      else
        "if __rf_lo <= __rf_hi { (__rf_hi as i128 - __rf_lo as i128 + 1) as u64 } else { 0u64 }"
  in
    "    let __rf_par_len: u64 = " <> lenExpr <> ";\n"
      <> "    if __rf_par_len >= " <> show plan.minLen <> "u64 && ((__fl_acc as i32) as i64) == __fl_acc {\n"
      <> "        __fl_acc = purust_core::purust_par::par_foldl_i32_range(__rf_lo, __rf_hi, " <> bidirStr <> ", __fl_acc as i32, " <> show plan.minChunk <> "usize, |" <> paramName <> ": i64| {\n" <> mapBody <> "\n        }, " <> foldAssocCombineRust assocOp <> ") as i64;\n"
      <> "    } else {\n"
      <> seqArm
      <> "    }\n"
