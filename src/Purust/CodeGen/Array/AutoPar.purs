-- | Purity, Send/Sync capture eligibility, static cost estimation, and associative Int fold matching for 2-tier CPU auto-parallelism.
module Purust.CodeGen.Array.AutoPar
  ( module ExportRoutingTypes
  , module ExportAutoParFold
  , ParOpKind(..)
  , ParPlan
  , computeModulePureFns
  , computeModulePureFnsWithExternal
  , computeModuleRoutingExports
  , analyzeParBody
  , isScalarCopyType
  , isValueSendSync
  , planFromCost
  , parOutKind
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
import Data.Maybe (Maybe(..), fromMaybe, isJust, maybe)
import Data.Newtype (unwrap)
import Data.Set (Set)
import Data.Set as Set
import Data.String as String
import Data.String.Pattern (Pattern(..), Replacement(..))
import Data.Tuple (Tuple(..))
import PureScript.Backend.Optimizer.Convert (BackendModule)
import PureScript.Backend.Optimizer.CoreFn (Ann, ExprType(..), Ident(..), Literal(..), Module, ModuleName(..), Prop(..), Qualified(..))
import PureScript.Backend.Optimizer.Semantics (NeutralExpr(..))
import PureScript.Backend.Optimizer.Syntax (BackendOperator(..), BackendOperator2(..), BackendOperatorNum(..), BackendSyntax(..), Pair(..))
import Purust.CodeGen.Array.AutoGpuClosure (extractGpuExportMod, isWgslEligibleBinding)
import Purust.CodeGen.Array.AutoParFold (FoldAssocOp(..), foldAssocCombineRust, matchAssocIntFold) as ExportAutoParFold
import Purust.CodeGen.Array.AutoParFold (FoldAssocOp, foldAssocCombineRust)
import Purust.CodeGen.Array.RoutingTypes (GpuExportMod, PureFnInfo)
import Purust.CodeGen.Array.RoutingTypes (PureFnInfo) as ExportRoutingTypes
import Purust.CodeGen.Ir.Analysis (matchFusedOptCall)
import Purust.CodeGen.TypeRepr (directCallName, extractAllArgTypes, extractFinalRetType, freeVariables, localIdentOf, localVarName, sanitizeIdent, stripCodegenWrappers, unwrapType)
import Purust.CodeGen.Types (FusedOptCall(..), ReuseContext)
import Purust.CodeGen.TypeRepr.Render (float32ExprType, isFloat32Type)
import Purust.DataLayout (ValueEnums, isOpaqueForeignType, isValueEnum)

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
    in (modName == "Data_Float32" && actualName == "Float32")
         || (not (isEffectOrForbiddenMod modName)
               && not (isOpaqueForeignType valueEnums modName actualName)
               && isValueEnum valueEnums modName actualName)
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
  | name == "Data_EuclideanRing_intDiv" || name == "Data_EuclideanRing_intMod" || name == "Data_EuclideanRing_numDiv" = Just 4
  | name == "Data_Semiring_intAdd" || name == "Data_Ring_intSub" || name == "Data_Semiring_numAdd" || name == "Data_Ring_numSub" = Just 1
  | name == "Data_Semiring_intMul" || name == "Data_Semiring_numMul" = Just 2
  | name == "Data_Int_imul" = Just 1
  | name == "Data_Int_quot" || name == "Data_Int_rem" = Just 4
  | name == "Data_Int_toNumber" || name == "Data_Int_even" || name == "Data_Int_odd" = Just 1
  | name == "Data_Int_floor" || name == "Data_Int_ceil" || name == "Data_Int_round" || name == "Data_Int_trunc" = Just 2
  | name == "Data_Int_pow" = Just 16
  | name == "Data_Number_abs" || name == "Data_Number_floor" || name == "Data_Number_ceil"
      || name == "Data_Number_round" || name == "Data_Number_trunc"
      || name == "Data_Number_isFinite" || name == "Data_Number_isNaN"
      || name == "Data_Number_min" || name == "Data_Number_max" = Just 2
  | name == "Data_Float32_add" || name == "Data_Float32_sub" || name == "Data_Float32_mul"
      || name == "Data_Float32_neg" || name == "Data_Float32_abs"
      || name == "Data_Float32_min" || name == "Data_Float32_max"
      || name == "Data_Float32_eq" || name == "Data_Float32_lt" || name == "Data_Float32_lte"
      || name == "Data_Float32_gt" || name == "Data_Float32_gte"
      || name == "Data_Float32_fromNumber" || name == "Data_Float32_toNumber"
      || name == "Data_Float32_fromInt" || name == "Data_Float32_floorToInt" = Just 2
  | name == "Data_Float32_div" || name == "Data_Float32_sqrt" || name == "Data_Float32_clamp"
      || name == "Data_Float32_floor" || name == "Data_Float32_ceil" || name == "Data_Float32_round" = Just 4
  | String.indexOf (Pattern "Data_Float32_") name == Just 0 = Just 12
  | String.indexOf (Pattern "Data_Number_") name == Just 0 = Just 16
  | String.indexOf (Pattern "Math_") name == Just 0 = Just 16
  | name == "Data_Ord_abs" || name == "Data_Ord_min" || name == "Data_Ord_max" || name == "Data_Ord_clamp" = Just 2
  | name == "Data_Boolean_otherwise" = Just 0
  | name == "Control_Category_identity" || name == "Control_Semigroupoid_compose" = Just 0
  | name == "Data_Function_const" || name == "Data_Function_flip" = Just 0
  | name == "Data_Array_length" || name == "Data_Array_null" = Just 1
  | name == "Data_Array_index" || name == "Data_Array_indexImpl"
      || name == "Data_Array_head" || name == "Data_Array_tail"
      || name == "Data_Array_last" || name == "Data_Array_init"
      || name == "Data_Array_uncons" || name == "Data_Array_unsnoc"
      || name == "Data_Array_singleton" = Just 3
  | name == "Data_Array_slice" || name == "Data_Array_sliceImpl"
      || name == "Data_Array_take" || name == "Data_Array_drop"
      || name == "Data_Array_takeEnd" || name == "Data_Array_dropEnd"
      || name == "Data_Array_range" || name == "Data_Array_rangeImpl"
      || name == "Data_Array_replicate" || name == "Data_Array_replicateImpl"
      || name == "Data_Array_snoc" || name == "Data_Array_snocImpl" || name == "Data_Array_cons"
      || name == "Data_Array_updateAt" || name == "Data_Array__updateAt"
      || name == "Data_Array_insertAt" || name == "Data_Array__insertAt"
      || name == "Data_Array_deleteAt" || name == "Data_Array__deleteAt"
      || name == "Data_Array_concat" || name == "Data_Array_catMaybes"
      || name == "Data_Array_zip" || name == "Data_Array_unzip"
      || name == "Data_Array_reverse" || name == "Data_Semigroup_concatArray" = Just 8
  | isPureArrayLoopCombinator name = Just 16
  | name == "Data_Array_sortBy" || name == "Data_Array_sortByImpl" || name == "Data_Array_sortImpl" = Just 32
  | name == "Data_String_CodeUnits_length" || name == "Data_String_CodeUnits_singleton"
      || name == "Data_String_CodeUnits_toCharArray" || name == "Data_String_CodeUnits_fromCharArray"
      || name == "Data_Semigroup_concatString" = Just 4
  | name == "Data_Enum_fromEnum" || name == "Data_Enum_toEnum" = Just 2
  | name == "Data_Show_showIntImpl" || name == "Data_Show_showNumberImpl" = Just 4
  | name == "Data_Ord_ordIntImpl" || name == "Data_Ord_ordStringImpl"
      || name == "Data_Ord_ordNumberImpl" || name == "Data_Ord_ordBooleanImpl"
      || name == "Data_Ord_ordCharImpl" || name == "Data_Ord_compare"
      || name == "Data_Ordering_semigroupOrdering" || name == "Data_Semigroup_append" = Just 2
  | otherwise = Nothing

isPureArrayLoopCombinator :: String -> Boolean
isPureArrayLoopCombinator name =
  name == "Data_Functor_arrayMap"
    || name == "Data_FunctorWithIndex_mapWithIndexArray"
    || name == "Data_Array_filter"
    || name == "Data_Array_filterImpl"
    || name == "Data_Array_concatMap"
    || name == "Data_Array_mapMaybe"
    || name == "Data_Array_zipWith"
    || name == "Data_Array_zipWithImpl"
    || name == "Control_Bind_arrayBind"
    || name == "Data_Foldable_foldlArray"
    || name == "Data_Foldable_foldrArray"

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
  computeModulePureFnsWithExternal valueEnums currentMod aritiesMap Map.empty groups

-- | Cross-module purity & cost propagation: computes pure summaries for `currentMod`
-- | while consulting already-computed upstream `externalPureFns`. Returns only the
-- | newly computed entries for `currentMod` (for compact per-module cache persistence).
computeModulePureFnsWithExternal
  :: ValueEnums
  -> String
  -> Map String ExprType
  -> Map String PureFnInfo
  -> Array { recursive :: Boolean, bindings :: Array (Tuple Ident NeutralExpr) }
  -> Map String PureFnInfo
computeModulePureFnsWithExternal valueEnums currentMod aritiesMap externalPureFns groups =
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
                isPureConst = Array.null args && isThreadedSafeType retTy
                rcOk =
                  if Array.null args then isPureConst
                  else Array.all (isScalarCopyType valueEnums currentMod) args
                    && isScalarCopyType valueEnums currentMod retTy
                unwrappedBody = stripLeadingLambdas expr
                knownMap = Map.union (Map.union m prev) externalPureFns
                pureBody = isPureExprWith currentMod knownMap selfNames unwrappedBody
            in if sigOk && (not (Array.null args) || isPureConst) && pureBody then
                 let est0 = if isPureConst then { ops: 0, hasLoop: false } else estimateExprCost currentMod knownMap selfNames unwrappedBody
                     est = if g.recursive then
                             let trip = fromMaybe 16 (extractLoopTripHint "" unwrappedBody unwrappedBody)
                                 scaled = min 50000 (max 1 est0.ops * trip)
                             in { ops: max 32 scaled, hasLoop: true }
                           else est0
                     wgslOk = not g.recursive && isWgslEligibleBinding currentMod knownMap Set.empty rawTy expr
                 in Map.insert fullName
                      { cost: min 50000 est.ops
                      , hasLoop: est.hasLoop
                      , sendSyncRc: rcOk
                      , sendSyncArc: sigOk
                      , wgslEligible: wgslOk
                      } m
               else m
      ) acc g.bindings
    ) Map.empty groups
    fixpoint remaining prev =
      if remaining <= 0 then prev
      else
        let next = pass prev
        in if Map.size next <= Map.size prev then next
           else fixpoint (remaining - 1) next
    p1 = pass Map.empty
  in fixpoint 7 p1

-- | Compute per-module cross-module routing exports (`pureFns` + minimal `GpuExportMod`)
-- | for topological propagation and incremental cache persistence.
computeModuleRoutingExports
  :: ValueEnums
  -> Map String ExprType
  -> Map String PureFnInfo
  -> Module Ann
  -> BackendModule
  -> { pureFns :: Map String PureFnInfo, gpuExport :: Maybe GpuExportMod }
computeModuleRoutingExports valueEnums aritiesMap externalPureFns coreFnMod backendMod =
  let
    modNameStr = String.replaceAll (Pattern ".") (Replacement "_") (unwrap backendMod.name)
    pureFns = computeModulePureFnsWithExternal valueEnums modNameStr aritiesMap externalPureFns backendMod.bindings
    gpuExport = extractGpuExportMod coreFnMod backendMod aritiesMap pureFns
  in { pureFns, gpuExport }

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
    NeutralExpr (Abs ps body) ->
      let binds' = foldl (\s (Tuple mbId lvl) -> Set.insert (localIdentOf mbId lvl) s) localBinds (NonEmptyArray.toArray ps)
      in go binds' body
    NeutralExpr (UncurriedAbs ps body) ->
      let binds' = foldl (\s (Tuple mbId lvl) -> Set.insert (localIdentOf mbId lvl) s) localBinds ps
      in go binds' body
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
        Just (OptArrayUpdateAt idxE valE arrE) -> go localBinds idxE && go localBinds valE && go localBinds arrE
        _ ->
          let fnOk = case localVarName fn of
                Just nm -> Set.member nm localBinds
                Nothing -> go localBinds fn
          in fnOk && Array.all (go localBinds) (NonEmptyArray.toArray args)
    NeutralExpr (UncurriedApp fn args) ->
      case matchFusedOptCall currentMod expr of
        Just (OptArrayIndex arrE idxE) -> go localBinds arrE && go localBinds idxE
        Just (OptArrayUpdateAt idxE valE arrE) -> go localBinds idxE && go localBinds valE && go localBinds arrE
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
    || Map.member v r.f32ArraySliceVars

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
        Just (OptArrayUpdateAt idxE valE arrE) -> addC { ops: 8, hasLoop: false } (addC (go idxE) (addC (go valE) (go arrE)))
        _ ->
          let fc = go fn
              ac = foldl (\a e -> addC a (go e)) { ops: 0, hasLoop: false } (NonEmptyArray.toArray args)
              isLoopComb = maybe false isPureArrayLoopCombinator (directCallName currentMod fn)
          in if isLoopComb then
               addC { ops: min 50000 (max 32 (ac.ops * 8)), hasLoop: true } fc
             else addC { ops: 1, hasLoop: false } (addC fc ac)
    NeutralExpr (UncurriedApp fn args) ->
      case matchFusedOptCall currentMod expr of
        Just (OptArrayIndex arrE idxE) -> addC { ops: 3, hasLoop: false } (addC (go arrE) (go idxE))
        Just (OptArrayUpdateAt idxE valE arrE) -> addC { ops: 8, hasLoop: false } (addC (go idxE) (addC (go valE) (go arrE)))
        _ ->
          let fc = go fn
              ac = foldl (\a e -> addC a (go e)) { ops: 0, hasLoop: false } args
              isLoopComb = maybe false isPureArrayLoopCombinator (directCallName currentMod fn)
          in if isLoopComb then
               addC { ops: min 50000 (max 32 (ac.ops * 8)), hasLoop: true } fc
             else addC { ops: 1, hasLoop: false } (addC fc ac)
    NeutralExpr (Abs _ body) -> go body
    NeutralExpr (UncurriedAbs _ body) -> go body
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
  -> Maybe { elemTy :: ExprType, isInt32 :: Boolean, elemWrap :: String -> String, wrap :: String -> String }
parOutKind threaded valueEnums currentMod outTy = case unwrapType outTy of
  Int -> Just { elemTy: Int, isInt32: true, elemWrap: identity, wrap: \v -> "crate::mk_int32_array(" <> v <> ")" }
  Number -> Just { elemTy: Number, isInt32: false, elemWrap: identity, wrap: \v -> "crate::mk_number_array(" <> v <> ")" }
  _ | isFloat32Type outTy -> Just { elemTy: float32ExprType, isInt32: false, elemWrap: identity, wrap: \v -> "crate::mk_float32_array(" <> v <> ")" }
  Boolean | not threaded ->
    Just { elemTy: Boolean, isInt32: false, elemWrap: identity, wrap: \v -> "crate::mk_array(" <> v <> ".into_iter().map(purust_core::Value::Bool).collect())" }
  Char | not threaded ->
    Just { elemTy: Char, isInt32: false, elemWrap: identity, wrap: \v -> "crate::mk_array(" <> v <> ".into_iter().map(purust_core::Value::Char).collect())" }
  String | not threaded ->
    Just
      { elemTy: String
      , isInt32: false
      , elemWrap: \e -> "(" <> e <> ").as_str().to_owned()"
      , wrap: \v -> "crate::mk_array(" <> v <> ".into_iter().map(purust_core::Value::String).collect())"
      }
  Array el | not threaded -> case unwrapType el of
    Int -> Just
      { elemTy: Any
      , isInt32: false
      , elemWrap: \e -> "purust_core::purust_array_into_int32_vec(" <> e <> ")"
      , wrap: \v -> "crate::mk_array(" <> v <> ".into_iter().map(crate::mk_int32_array).collect())"
      }
    Number -> Just
      { elemTy: Any
      , isInt32: false
      , elemWrap: \e -> "purust_core::purust_array_into_number_vec(" <> e <> ")"
      , wrap: \v -> "crate::mk_array(" <> v <> ".into_iter().map(crate::mk_number_array).collect())"
      }
    _ | isFloat32Type el -> Just
      { elemTy: Any
      , isInt32: false
      , elemWrap: \e -> "purust_core::purust_array_into_float32_vec(" <> e <> ")"
      , wrap: \v -> "crate::mk_array(" <> v <> ".into_iter().map(crate::mk_float32_array).collect())"
      }
    _ -> Nothing
  _ | not threaded && isScalarCopyType valueEnums currentMod outTy ->
    case unwrapType outTy of
      Unit -> Just { elemTy: Unit, isInt32: false, elemWrap: identity, wrap: \v -> "crate::mk_array(" <> v <> ".into_iter().map(|_| purust_core::Value::Unit).collect())" }
      _ -> Just { elemTy: outTy, isInt32: false, elemWrap: identity, wrap: \v -> "crate::mk_array(" <> v <> ".into_iter().map(|__pe| __pe.__purust_box()).collect())" }
  _ | threaded && isValueSendSync true valueEnums currentMod outTy ->
    Just { elemTy: Any, isInt32: false, elemWrap: identity, wrap: \v -> "crate::mk_array(" <> v <> ")" }
  _ -> Nothing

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
