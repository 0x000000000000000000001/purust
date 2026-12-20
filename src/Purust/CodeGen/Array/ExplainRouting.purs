-- | Phase 8.3 `--explain-routing` diagnostics for CPU/GPU auto-routing decisions.
-- | Zero runtime or compile-time cost when `reuseContext.explainRouting == false`.
module Purust.CodeGen.Array.ExplainRouting
  ( markerPrefix
  , extractAndStripRoutingLines
  , prependRoutingNote
  , prependStmtNote
  , explainMapSite
  , explainRangeMapSite
  , explainFilterSite
  , explainMapMaybeSite
  , explainZipWithSite
  , explainFoldSite
  , explainRangeFoldSite
  , explainScanlSite
  , explainParAffSite
  ) where

import Prelude

import Data.Array as Array
import Data.Array.NonEmpty as NonEmptyArray
import Data.Foldable (foldl)
import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (Maybe(..), isJust, isNothing)
import Data.Set as Set
import Data.String as String
import Data.String.Pattern (Pattern(..), Replacement(..))
import Data.Tuple (Tuple(..))
import PureScript.Backend.Optimizer.CoreFn (ExprType(..), Ident(..), Literal(..), ModuleName(..), Prop(..), Qualified(..))
import PureScript.Backend.Optimizer.Semantics (NeutralExpr(..))
import PureScript.Backend.Optimizer.Syntax (BackendOperator(..), BackendSyntax(..), Pair(..))
import Purust.CodeGen.Array.AutoGpu (gpuWorthTrying)
import Purust.CodeGen.Array.AutoGpuClosure (hasLargeConstIntMulAcross)
import Purust.CodeGen.Array.AutoPar (ParPlan, estimateExprCost, isValueSendSync)
import Purust.CodeGen.TypeRepr (freeVariables, sanitizeIdent, stripCodegenWrappers, unwrapType)
import Purust.CodeGen.Types (ReuseContext)
import Purust.DataLayout (ValueEnums)

markerPrefix :: String
markerPrefix = "// @PURUST_ROUTING "

-- | Extract `@PURUST_ROUTING` diagnostic lines from generated Rust code and strip them.
-- | Only called by `EmitModule` when `--explain-routing` is enabled.
extractAndStripRoutingLines :: String -> { code :: String, lines :: Array String }
extractAndStripRoutingLines src =
  let
    allLines = String.split (Pattern "\n") src
    step acc line = case String.stripPrefix (Pattern markerPrefix) (String.trim line) of
      Just msg -> acc { lines = Array.snoc acc.lines msg }
      Nothing -> acc { kept = Array.snoc acc.kept line }
    res = foldl step { kept: [], lines: [] } allLines
  in
    { code: String.joinWith "\n" res.kept, lines: res.lines }

prependRoutingNote :: Boolean -> String -> String -> String
prependRoutingNote enabled note code
  | not enabled = code
  | otherwise = case String.stripPrefix (Pattern "{\n") code of
      Just rest -> "{\n" <> markerPrefix <> note <> "\n" <> rest
      Nothing -> "{\n" <> markerPrefix <> note <> "\n" <> code <> "\n}"

prependStmtNote :: Boolean -> String -> String -> String
prependStmtNote enabled note code =
  if not enabled then code else markerPrefix <> note <> "\n" <> code

modLabel :: String -> String
modLabel = String.replaceAll (Pattern "_") (Replacement ".")

fmtCost :: { ops :: Int, hasLoop :: Boolean } -> String
fmtCost c = show c.ops <> if c.hasLoop then "+loop" else ""

fmtType :: ExprType -> String
fmtType ty = case unwrapType ty of
  Int -> "Int"
  Number -> "Number"
  Boolean -> "Boolean"
  String -> "String"
  Char -> "Char"
  Unit -> "Unit"
  Array el -> "Array(" <> fmtType el <> ")"
  Record _ -> "Record"
  ADT name _ _ -> name
  Func _ _ -> "Func"
  Any -> "Any"
  _ -> "Other"

isEffectMod :: String -> Boolean
isEffectMod m =
  m == "Effect" || m == "Effect_Aff" || m == "Effect_Ref" || m == "Effect_Console"
    || m == "Effect_Exception" || m == "Effect_Unsafe" || m == "Control_Monad_ST"
    || m == "Control_Monad_ST_Internal" || m == "Data_Array_ST" || m == "Partial"
    || m == "Partial_Unsafe" || m == "Unsafe_Coerce" || m == "Debug" || m == "Debug_Trace"
    || String.indexOf (Pattern "Node_") m == Just 0

isKnownPureStd :: String -> Boolean
isKnownPureStd n =
  String.indexOf (Pattern "Data_Int_") n == Just 0
    || String.indexOf (Pattern "Data_Number_") n == Just 0
    || String.indexOf (Pattern "Data_Float32_") n == Just 0
    || String.indexOf (Pattern "Math_") n == Just 0
    || n == "Data_EuclideanRing_intDiv" || n == "Data_EuclideanRing_intMod"
    || n == "Data_Semiring_intAdd" || n == "Data_Ring_intSub" || n == "Data_Semiring_intMul"
    || n == "Data_Ord_abs" || n == "Data_Ord_min" || n == "Data_Ord_max" || n == "Data_Ord_clamp"
    || n == "Data_Array_length" || n == "Data_Array_null"
    || n == "Data_Array_index" || n == "Data_Array_indexImpl"
    || n == "Data_Array_slice" || n == "Data_Array_sliceImpl"
    || n == "Data_Array_take" || n == "Data_Array_drop" || n == "Data_Array_takeEnd" || n == "Data_Array_dropEnd"
    || n == "Data_Array_range" || n == "Data_Array_rangeImpl"
    || n == "Data_Array_replicate" || n == "Data_Array_replicateImpl"
    || n == "Data_Array_updateAt" || n == "Data_Array__updateAt"
    || n == "Data_Array_insertAt" || n == "Data_Array__insertAt"
    || n == "Data_Array_deleteAt" || n == "Data_Array__deleteAt"
    || n == "Data_Array_concat" || n == "Data_Array_concatMap" || n == "Data_Array_catMaybes"
    || n == "Data_Array_head" || n == "Data_Array_tail" || n == "Data_Array_last" || n == "Data_Array_init"
    || n == "Data_Array_cons" || n == "Data_Array_snoc" || n == "Data_Array_snocImpl"
    || n == "Data_Array_uncons" || n == "Data_Array_unsnoc" || n == "Data_Array_singleton"
    || n == "Data_Array_zip" || n == "Data_Array_unzip" || n == "Data_Array_reverse"
    || n == "Data_Array_filter" || n == "Data_Array_filterImpl" || n == "Data_Array_mapMaybe"
    || n == "Data_Array_zipWith" || n == "Data_Array_zipWithImpl"
    || n == "Data_Functor_arrayMap" || n == "Data_FunctorWithIndex_mapWithIndexArray"
    || n == "Control_Bind_arrayBind" || n == "Data_Foldable_foldlArray" || n == "Data_Foldable_foldrArray"
    || n == "Data_Semigroup_concatArray" || n == "Data_Semigroup_concatString"
    || n == "Data_String_CodeUnits_length" || n == "Data_String_CodeUnits_singleton"
    || n == "Data_String_CodeUnits_toCharArray" || n == "Data_String_CodeUnits_fromCharArray"
    || n == "Data_Enum_fromEnum" || n == "Data_Enum_toEnum"
    || n == "Data_Boolean_otherwise" || n == "Control_Category_identity" || n == "Control_Semigroupoid_compose"
    || n == "Data_Function_const" || n == "Data_Function_flip"

-- | Find the first impurity or unknown external call in a body for diagnostics.
findBodyReject :: String -> ReuseContext -> NeutralExpr -> Maybe String
findBodyReject currentMod ctx = go
  where
  go e = case stripCodegenWrappers e of
    NeutralExpr (PrimEffect _) -> Just "ImpureEffect"
    NeutralExpr (EffectBind _ _ _ _) -> Just "ImpureEffect"
    NeutralExpr (EffectPure _) -> Just "ImpureEffect"
    NeutralExpr (EffectDefer _) -> Just "ImpureEffect"
    NeutralExpr (UncurriedEffectAbs _ _) -> Just "ImpureEffect"
    NeutralExpr (UncurriedEffectApp _ _) -> Just "ImpureEffect"
    NeutralExpr (Var (Qualified mbMod (Ident nm))) ->
      let
        modStr = case mbMod of
          Just (ModuleName m) -> String.replaceAll (Pattern ".") (Replacement "_") m
          Nothing -> currentMod
        fullName = modStr <> "_" <> sanitizeIdent nm
        firstCh = String.take 1 nm
      in
        if isEffectMod modStr then Just ("ImpureEffect(" <> modStr <> "." <> nm <> ")")
        else if (firstCh >= "A" && firstCh <= "Z") || Map.member fullName ctx.localPureFns || isKnownPureStd fullName then Nothing
        else Just ("UnknownExternalCall(" <> modStr <> "." <> nm <> ")")
    NeutralExpr (Lit (LitArray es)) -> Array.findMap go es
    NeutralExpr (Lit (LitRecord ps)) -> Array.findMap (\(Prop _ v) -> go v) ps
    NeutralExpr (PrimOp (Op1 _ a)) -> go a
    NeutralExpr (PrimOp (Op2 _ a b)) -> case go a of
      Just r -> Just r
      Nothing -> go b
    NeutralExpr (App fn args) -> case go fn of
      Just r -> Just r
      Nothing -> Array.findMap go (NonEmptyArray.toArray args)
    NeutralExpr (UncurriedApp fn args) -> case go fn of
      Just r -> Just r
      Nothing -> Array.findMap go args
    NeutralExpr (Abs _ b) -> go b
    NeutralExpr (UncurriedAbs _ b) -> go b
    NeutralExpr (Accessor t _) -> go t
    NeutralExpr (Update t ps) -> case go t of
      Just r -> Just r
      Nothing -> Array.findMap (\(Prop _ v) -> go v) ps
    NeutralExpr (CtorSaturated (Qualified mbMod _) _ _ _ fs) ->
      let modStr = case mbMod of
            Just (ModuleName m) -> String.replaceAll (Pattern ".") (Replacement "_") m
            Nothing -> currentMod
      in if isEffectMod modStr then Just ("ImpureEffect(" <> modStr <> ")")
         else Array.findMap (\(Tuple _ v) -> go v) fs
    NeutralExpr (Let _ _ v b) -> case go v of
      Just r -> Just r
      Nothing -> go b
    NeutralExpr (LetRec _ bs b) -> case Array.findMap (\(Tuple _ rhs) -> go rhs) (NonEmptyArray.toArray bs) of
      Just r -> Just r
      Nothing -> go b
    NeutralExpr (Branch bs fb) ->
      case Array.findMap (\(Pair c a) -> case go c of
        Just r -> Just r
        Nothing -> go a) (NonEmptyArray.toArray bs) of
        Just r -> Just r
        Nothing -> case stripCodegenWrappers fb of
          NeutralExpr (Fail _) -> Nothing
          NeutralExpr PrimUndefined -> Nothing
          _ -> go fb
    _ -> Nothing

diagnoseParReject
  :: ValueEnums -> String -> ReuseContext -> Map String ExprType -> Array String -> NeutralExpr -> String
diagnoseParReject valueEnums currentMod ctx bound localParams body
  | not ctx.autoPar = "DisabledByFlag"
  | isJust ctx.activeArena || isJust ctx.activeScopedEnv = "ScopedArenaContext"
  | otherwise = case findBodyReject currentMod ctx body of
      Just r -> r
      Nothing ->
        let
          paramSet = Set.fromFoldable (Array.filter (_ /= "_") localParams)
          outerFree = Set.difference (freeVariables body) paramSet
          badCap = Array.find (\v -> case Map.lookup v bound of
            Just ty -> not (isValueSendSync ctx.threadedMode valueEnums currentMod ty)
            Nothing -> true
          ) (Array.fromFoldable outerFree)
        in case badCap of
          Just v ->
            let tyNote = case Map.lookup v bound of
                  Just ty -> ":" <> fmtType ty
                  Nothing -> ""
            in "UnsupportedCaptureType(" <> v <> tyNote <> ")"
          Nothing ->
            let est = estimateExprCost currentMod ctx.localPureFns Set.empty body
            in if not est.hasLoop && est.ops < 16 then "BelowCostThreshold(ops=" <> show est.ops <> ")"
               else "UnsupportedBodyShape"

diagnoseGpuReject :: String -> ReuseContext -> ParPlan -> ExprType -> ExprType -> NeutralExpr -> String
diagnoseGpuReject currentMod ctx plan inTy outTy body
  | isNothing ctx.gpuCtx = "DisabledByFlag"
  | unwrapType inTy == Number || unwrapType outTy == Number = "NonBitExactGpuType(Number)"
  | unwrapType inTy == String || unwrapType outTy == String = "NonBitExactGpuType(String)"
  | unwrapType inTy == Char || unwrapType outTy == Char = "NonBitExactGpuType(Char)"
  | not (gpuWorthTrying plan) = "BelowCostThreshold(ops=" <> show plan.estimatedOps <> ")"
  | Just bm <- ctx.gpuCtx, hasLargeConstIntMulAcross currentMod ctx.extGpuMods bm body = "LargeConstIntMul"
  | otherwise = "WgslIneligible"

explainMapSite
  :: ValueEnums -> String -> ReuseContext -> Map String ExprType -> Boolean -> Array String
  -> ExprType -> ExprType -> NeutralExpr -> Maybe ParPlan -> Maybe Int -> String -> String
explainMapSite valueEnums currentMod ctx bound withIndex params inTy outTy body parMb gpuMinMb code
  | not ctx.explainRouting || String.contains (Pattern markerPrefix) code = code
  | otherwise =
      let
        op = if withIndex then "Data.Array.mapWithIndex" else "Data.Array.map"
        hasGpu = isJust gpuMinMb || String.contains (Pattern "purust_gpu::") code
        note = case parMb, hasGpu of
          Just p, true ->
            modLabel currentMod <> " " <> op <> ": tier=GPU cost=" <> fmtCost { ops: p.estimatedOps, hasLoop: p.hasLoop }
              <> " minLen=" <> show p.minLen <> case gpuMinMb of
                   Just gmin -> " gpuMinLen=" <> show gmin
                   Nothing -> ""
          Just p, false ->
            modLabel currentMod <> " " <> op <> ": tier=Nc_CPU cost=" <> fmtCost { ops: p.estimatedOps, hasLoop: p.hasLoop }
              <> " minLen=" <> show p.minLen <> " gpuReject=" <> diagnoseGpuReject currentMod ctx p inTy outTy body
          Nothing, _ ->
            let est = estimateExprCost currentMod ctx.localPureFns Set.empty body
                reason = if isJust ctx.targetArrayPush then "PushTargetFused"
                         else diagnoseParReject valueEnums currentMod ctx bound params body
            in modLabel currentMod <> " " <> op <> ": tier=1c cost=" <> fmtCost est <> " reason=" <> reason
      in prependRoutingNote true note code

explainRangeMapSite
  :: ValueEnums -> String -> ReuseContext -> Map String ExprType -> Boolean -> Array String
  -> ExprType -> NeutralExpr -> Maybe ParPlan -> Maybe Int -> String -> String
explainRangeMapSite valueEnums currentMod ctx bound withIndex params outTy body parMb gpuMinMb code
  | not ctx.explainRouting = code
  | otherwise =
      let
        op = if withIndex then "Data.Array.mapWithIndex(range)" else "Data.Array.map(range)"
        note = case parMb, gpuMinMb of
          Just p, Just gmin ->
            modLabel currentMod <> " " <> op <> ": tier=GPU cost=" <> fmtCost { ops: p.estimatedOps, hasLoop: p.hasLoop }
              <> " minLen=" <> show p.minLen <> " gpuMinLen=" <> show gmin
          Just p, Nothing ->
            modLabel currentMod <> " " <> op <> ": tier=Nc_CPU cost=" <> fmtCost { ops: p.estimatedOps, hasLoop: p.hasLoop }
              <> " minLen=" <> show p.minLen <> " gpuReject=" <> diagnoseGpuReject currentMod ctx p Int outTy body
          Nothing, _ ->
            let est = estimateExprCost currentMod ctx.localPureFns Set.empty body
            in modLabel currentMod <> " " <> op <> ": tier=1c cost=" <> fmtCost est
                 <> " reason=" <> diagnoseParReject valueEnums currentMod ctx bound params body
      in prependRoutingNote true note code

explainFilterSite
  :: ValueEnums -> String -> ReuseContext -> Map String ExprType -> Array String
  -> ExprType -> NeutralExpr -> Maybe ParPlan -> Maybe Int -> String -> String
explainFilterSite valueEnums currentMod ctx bound params elTy body parMb gpuMinMb code
  | not ctx.explainRouting = code
  | otherwise =
      let
        note = case parMb, gpuMinMb of
          Just p, Just gmin ->
            modLabel currentMod <> " Data.Array.filter: tier=GPU cost="
              <> fmtCost { ops: p.estimatedOps, hasLoop: p.hasLoop } <> " minLen=" <> show p.minLen <> " gpuMinLen=" <> show gmin
          Just p, Nothing ->
            modLabel currentMod <> " Data.Array.filter: tier=Nc_CPU cost="
              <> fmtCost { ops: p.estimatedOps, hasLoop: p.hasLoop } <> " minLen=" <> show p.minLen
              <> " gpuReject=" <> diagnoseGpuReject currentMod ctx p elTy Boolean body
          Nothing, _ ->
            let est = estimateExprCost currentMod ctx.localPureFns Set.empty body
                reason = if isJust ctx.targetArrayPush then "PushTargetFused"
                         else diagnoseParReject valueEnums currentMod ctx bound params body
            in modLabel currentMod <> " Data.Array.filter: tier=1c cost=" <> fmtCost est <> " reason=" <> reason
      in prependRoutingNote true note code

explainMapMaybeSite
  :: ValueEnums -> String -> ReuseContext -> Map String ExprType -> Array String
  -> ExprType -> ExprType -> NeutralExpr -> Maybe ParPlan -> Maybe Int -> String -> String
explainMapMaybeSite valueEnums currentMod ctx bound params elTy outTy body parMb gpuMinMb code
  | not ctx.explainRouting = code
  | otherwise =
      let
        note = case parMb, gpuMinMb of
          Just p, Just gmin ->
            modLabel currentMod <> " Data.Array.mapMaybe: tier=GPU cost="
              <> fmtCost { ops: p.estimatedOps, hasLoop: p.hasLoop } <> " minLen=" <> show p.minLen <> " gpuMinLen=" <> show gmin
          Just p, Nothing ->
            modLabel currentMod <> " Data.Array.mapMaybe: tier=1c cost="
              <> fmtCost { ops: p.estimatedOps, hasLoop: p.hasLoop }
              <> " gpuReject=" <> diagnoseGpuReject currentMod ctx p elTy outTy body
          Nothing, _ ->
            let est = estimateExprCost currentMod ctx.localPureFns Set.empty body
                reason = if isJust ctx.targetArrayPush then "PushTargetFused"
                         else diagnoseParReject valueEnums currentMod ctx bound params body
            in modLabel currentMod <> " Data.Array.mapMaybe: tier=1c cost=" <> fmtCost est <> " reason=" <> reason
      in prependRoutingNote true note code

explainZipWithSite
  :: ValueEnums -> String -> ReuseContext -> Map String ExprType -> Array String
  -> ExprType -> ExprType -> NeutralExpr -> Maybe ParPlan -> Maybe Int -> String -> String
explainZipWithSite valueEnums currentMod ctx bound params inTy outTy body parMb gpuMinMb code
  | not ctx.explainRouting = code
  | otherwise =
      let
        note = case parMb, gpuMinMb of
          Just p, Just gmin ->
            modLabel currentMod <> " Data.Array.zipWith: tier=GPU cost="
              <> fmtCost { ops: p.estimatedOps, hasLoop: p.hasLoop } <> " minLen=" <> show p.minLen <> " gpuMinLen=" <> show gmin
          Just p, Nothing ->
            modLabel currentMod <> " Data.Array.zipWith: tier=Nc_CPU cost="
              <> fmtCost { ops: p.estimatedOps, hasLoop: p.hasLoop } <> " minLen=" <> show p.minLen
              <> " gpuReject=" <> diagnoseGpuReject currentMod ctx p inTy outTy body
          Nothing, _ ->
            let est = estimateExprCost currentMod ctx.localPureFns Set.empty body
            in modLabel currentMod <> " Data.Array.zipWith: tier=1c cost=" <> fmtCost est
                 <> " reason=" <> diagnoseParReject valueEnums currentMod ctx bound params body
      in prependRoutingNote true note code

explainFoldSite
  :: ValueEnums -> String -> ReuseContext -> Map String ExprType -> Boolean -> ExprType -> ExprType
  -> Array String -> NeutralExpr -> Maybe ParPlan -> Maybe Int -> String -> String
explainFoldSite valueEnums currentMod ctx bound isRight accTy elTy params body parMb gpuMinMb code
  | not ctx.explainRouting = code
  | otherwise =
      let
        op = if isRight then "Data.Array.foldr" else "Data.Array.foldl"
        note = case parMb, gpuMinMb of
          Just p, Just gmin ->
            modLabel currentMod <> " " <> op <> ": tier=GPU cost=" <> fmtCost { ops: p.estimatedOps, hasLoop: p.hasLoop }
              <> " minLen=" <> show p.minLen <> " gpuMinLen=" <> show gmin
          Just p, Nothing ->
            modLabel currentMod <> " " <> op <> ": tier=Nc_CPU cost=" <> fmtCost { ops: p.estimatedOps, hasLoop: p.hasLoop }
              <> " minLen=" <> show p.minLen <> " gpuReject=" <> diagnoseGpuReject currentMod ctx p elTy accTy body
          Nothing, _ ->
            let est = estimateExprCost currentMod ctx.localPureFns Set.empty body
                reason =
                  if not ctx.autoPar then "DisabledByFlag"
                  else if isRight then "FoldrSequential"
                  else if unwrapType accTy == Number then "NonAssocFloatFold"
                  else if unwrapType accTy /= Int then "NonAssocFold(" <> fmtType accTy <> ")"
                  else case findBodyReject currentMod ctx body of
                    Just r -> r
                    Nothing ->
                      let capOrCost = diagnoseParReject valueEnums currentMod ctx bound params body
                      in if capOrCost == "UnsupportedBodyShape" then "NonAssocFold" else capOrCost
            in modLabel currentMod <> " " <> op <> ": tier=1c cost=" <> fmtCost est <> " reason=" <> reason
      in prependRoutingNote true note code

explainRangeFoldSite
  :: ValueEnums -> String -> ReuseContext -> Map String ExprType -> Boolean -> ExprType
  -> Array String -> NeutralExpr -> Maybe ParPlan -> Maybe Int -> String -> String
explainRangeFoldSite valueEnums currentMod ctx bound isRight accTy params body parMb gpuMinMb code
  | not ctx.explainRouting || String.contains (Pattern markerPrefix) code = code
  | otherwise =
      let
        op = if isRight then "Data.Array.foldr(range)" else "Data.Array.foldl(range)"
        hasGpu = isJust gpuMinMb || String.contains (Pattern "purust_gpu::") code
        note = case parMb, hasGpu of
          Just p, true ->
            modLabel currentMod <> " " <> op <> ": tier=GPU cost=" <> fmtCost { ops: p.estimatedOps, hasLoop: p.hasLoop }
              <> " minLen=" <> show p.minLen <> case gpuMinMb of
                   Just gmin -> " gpuMinLen=" <> show gmin
                   Nothing -> ""
          Just p, false ->
            modLabel currentMod <> " " <> op <> ": tier=Nc_CPU cost=" <> fmtCost { ops: p.estimatedOps, hasLoop: p.hasLoop }
              <> " minLen=" <> show p.minLen <> " gpuReject=" <> diagnoseGpuReject currentMod ctx p Int accTy body
          Nothing, _ ->
            let est = estimateExprCost currentMod ctx.localPureFns Set.empty body
                reason =
                  if not ctx.autoPar then "DisabledByFlag"
                  else if isRight then "FoldrSequential"
                  else if unwrapType accTy == Number then "NonAssocFloatFold"
                  else if unwrapType accTy /= Int then "NonAssocFold(" <> fmtType accTy <> ")"
                  else case findBodyReject currentMod ctx body of
                    Just r -> r
                    Nothing ->
                      let capOrCost = diagnoseParReject valueEnums currentMod ctx bound params body
                      in if capOrCost == "UnsupportedBodyShape" then "NonAssocFold" else capOrCost
            in modLabel currentMod <> " " <> op <> ": tier=1c cost=" <> fmtCost est <> " reason=" <> reason
      in prependStmtNote true note code

explainScanlSite
  :: String -> ReuseContext -> ExprType -> ExprType -> Boolean -> Boolean -> String -> String
explainScanlSite currentMod ctx accTy elTy isPar isGpu code
  | not ctx.explainRouting = code
  | otherwise =
      let
        note =
          if isGpu then
            modLabel currentMod <> " Data.Array.scanl: tier=GPU minLen=262144 gpuMinLen=2000000"
          else if isPar then
            modLabel currentMod <> " Data.Array.scanl: tier=Nc_CPU minLen=262144 gpuReject=DisabledByFlag"
          else
            let reason =
                  if not ctx.autoPar then "DisabledByFlag"
                  else if unwrapType accTy == Number then "NonAssocFloatScan"
                  else if unwrapType accTy /= Int || (unwrapType elTy /= Int && unwrapType elTy /= Any) then "NonAssocScan(" <> fmtType accTy <> ")"
                  else "NonAssocScanOp"
            in modLabel currentMod <> " Data.Array.scanl: tier=1c reason=" <> reason
      in prependRoutingNote true note code

explainParAffSite
  :: ValueEnums -> String -> ReuseContext -> Map String ExprType -> Boolean -> Array String
  -> NeutralExpr -> Maybe ParPlan -> String -> String
explainParAffSite valueEnums currentMod ctx bound withIndex params body parMb code
  | not ctx.explainRouting = code
  | otherwise =
      let
        op = if withIndex then "Effect.Aff.parTraverseWithIndex" else "Effect.Aff.parTraverse"
        note = case parMb of
          Just p ->
            modLabel currentMod <> " " <> op <> ": tier=Nc_CPU cost="
              <> fmtCost { ops: p.estimatedOps, hasLoop: p.hasLoop } <> " minLen=" <> show p.minLen
          Nothing ->
            let reason =
                  if not ctx.autoPar then "DisabledByFlag"
                  else if not ctx.threadedMode then "RequiresThreadedMode"
                  else case findBodyReject currentMod ctx body of
                    Just r -> r
                    Nothing ->
                      let r = diagnoseParReject valueEnums currentMod ctx bound params body
                      in if r == "UnsupportedBodyShape" then "EffectfulAffParTraverse" else r
            in modLabel currentMod <> " " <> op <> ": tier=Aff_Async reason=" <> reason
      in prependRoutingNote true note code
