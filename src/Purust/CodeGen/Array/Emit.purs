-- | Array intrinsic dispatcher delegating to basic, mapMaybe, unfold, traverse, fold, sort, and ParAff emitters.
module Purust.CodeGen.Array.Emit
  ( emitArrayIntrinsic
  , emitPartialArrayIntrinsic
  ) where

import Prelude

import Data.Array as Array
import Data.Array.NonEmpty as NonEmptyArray
import Data.Foldable (foldMap)
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe, isJust, isNothing)
import Data.Set as Set
import Data.Tuple (Tuple(..))
import PureScript.Backend.Optimizer.CoreFn (ExprType(..), Ident(..))
import PureScript.Backend.Optimizer.Semantics (NeutralExpr(..))
import PureScript.Backend.Optimizer.Syntax (BackendSyntax(..), Level(..))
import Purust.CodeGen.Array.AutoGpuFusion (emitNativeStructArrayCall, fuseAdjacentArrayIntrinsic)
import Purust.CodeGen.Array.ParParallel (tryEmitControlParallel)
import Purust.CodeGen.Array.AutoPar (ParOpKind(..), analyzeParBody, hasSpecialLocalCapture)
import Purust.CodeGen.Array.ExplainRouting (explainParAffSite)
import Purust.CodeGen.Array.EmitAnyAll (emitAnyAllArray)
import Purust.CodeGen.Array.EmitBasic (emitArrayBasic)
import Purust.CodeGen.Array.EmitFold (emitFoldArray)
import Purust.CodeGen.Array.EmitMapMaybe (emitArrayMapMaybe)
import Purust.CodeGen.Array.EmitSort (emitArraySort)
import Purust.CodeGen.Array.EmitScanl (emitScanlArray)
import Purust.CodeGen.Array.EmitUnfold (emitArrayUnfold)
import Purust.CodeGen.Array.TraverseEmit (emitArrayTraverseOrFoldM)
import Purust.CodeGen.Ir.Analysis (argLoopContext)
import Purust.CodeGen.Ir.Core (closureCloneOutsideExpr, enterClosureScope, inferTypeExpr)
import Purust.CodeGen.Ir.Simplify (expandLocalFnCaptures)
import Purust.CodeGen.TypeRepr (boxUnbox, directCallName, extractAllArgTypes, extractDirectAbsParams, freeVariables, stripCodegenWrappers)
import Purust.CodeGen.Types (ArrayIntrinsic(..), EmitExprFn, LoopContext, ReuseContext)
import Purust.DataLayout (ValueEnums)

emitArrayIntrinsic ::
  EmitExprFn ->
  Map.Map String String ->
  ValueEnums ->
  String ->
  Set.Set String ->
  ReuseContext ->
  Maybe LoopContext ->
  Map.Map String ExprType ->
  Map.Map String (Array (Tuple String ExprType)) ->
  Map.Map String ExprType ->
  Set.Set String ->
  ExprType ->
  ArrayIntrinsic ->
  String
emitArrayIntrinsic emitExpr renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound alive appTy rawSpec =
  let spec = fuseAdjacentArrayIntrinsic currentMod aritiesMap globalClassFields bound rawSpec
  in case spec of
    SnocArray _ -> emitArrayBasic emitExpr renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound alive appTy spec
    EnumFromToIntArray _ _ -> emitArrayBasic emitExpr renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound alive appTy spec
    UnzipArray _ -> emitArrayBasic emitExpr renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound alive appTy spec
    MapArray _ -> emitArrayBasic emitExpr renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound alive appTy spec
    FilterArray _ -> emitArrayBasic emitExpr renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound alive appTy spec
    AnyAllArray anyAllSpec -> emitAnyAllArray emitExpr renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound alive appTy anyAllSpec
    MapMaybeArray _ -> emitArrayMapMaybe emitExpr renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound alive appTy spec
    ArrayBindArray _ -> emitArrayMapMaybe emitExpr renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound alive appTy spec
    PartitionArray _ -> emitArrayMapMaybe emitExpr renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound alive appTy spec
    SpanArray _ -> emitArrayMapMaybe emitExpr renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound alive appTy spec
    ZipWithArray _ -> emitArrayMapMaybe emitExpr renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound alive appTy spec
    NubArray _ -> emitArrayMapMaybe emitExpr renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound alive appTy spec
    EqArray _ -> emitArrayMapMaybe emitExpr renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound alive appTy spec
    FromFoldableIdentityArray _ -> emitArrayUnfold emitExpr renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound alive appTy spec
    FromFoldableMapValuesArray _ -> emitArrayUnfold emitExpr renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound alive appTy spec
    UnfoldrArray _ -> emitArrayUnfold emitExpr renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound alive appTy spec
    FoldWithIndexArrayPartial _ -> emitArrayUnfold emitExpr renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound alive appTy spec
    TraverseArray _ -> emitArrayTraverseOrFoldM emitExpr renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound alive appTy spec
    FoldMArray _ -> emitArrayTraverseOrFoldM emitExpr renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound alive appTy spec
    FoldWithIndexArray _ -> emitArrayTraverseOrFoldM emitExpr renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound alive appTy spec
    FoldArray foldSpec -> emitFoldArray emitExpr renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound alive appTy foldSpec
    FoldMapStringArray _ -> emitArraySort emitExpr renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound alive appTy spec
    JoinWithMapArray _ -> emitArraySort emitExpr renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound alive appTy spec
    SortArray _ -> emitArraySort emitExpr renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound alive appTy spec
    SortWithArray _ -> emitArraySort emitExpr renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound alive appTy spec
    ScanlArray scanSpec -> emitScanlArray emitExpr renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound alive appTy scanSpec
    ParAffPureMap { withIndex, fn, arr, rawTrav } ->
      let
        affPrefix = if currentMod == "Effect_Aff" then "crate::" else "Purs_Effect_Aff::"
        argLoop = argLoopContext mbLoop
        baseCtx = reuseContext { targetArrayPush = Nothing, targetUnboxedRet = Nothing }
        fallback =
          let raw = emitExpr renames valueEnums currentMod allZeroArity baseCtx argLoop aritiesMap globalClassFields bound alive false rawTrav
              boxed = boxUnbox renames valueEnums globalClassFields currentMod Any (inferTypeExpr currentMod aritiesMap globalClassFields bound rawTrav) raw
          in affPrefix <> "Effect_Aff__sequential(" <> boxed <> ")"
        arity = if withIndex then 2 else 1
        planMb =
          if reuseContext.threadedMode && reuseContext.autoPar && isNothing reuseContext.activeArena && isNothing reuseContext.activeScopedEnv then
            extractDirectAbsParams arity fn >>= \(Tuple params body) ->
              analyzeParBody valueEnums currentMod baseCtx bound params ParMap body <#> \plan -> { params, plan }
          else Nothing
      in case planMb of
        Nothing -> explainParAffSite valueEnums currentMod baseCtx bound withIndex [] fn Nothing fallback
        Just { params, plan } ->
          let
            arrRaw = emitExpr renames valueEnums currentMod allZeroArity baseCtx argLoop aritiesMap globalClassFields bound (Set.union alive (freeVariables fn)) false arr
            arrTy = inferTypeExpr currentMod aritiesMap globalClassFields bound arr
            arrCode = boxUnbox renames valueEnums globalClassFields currentMod Any arrTy arrRaw
            paramSet = Set.fromFoldable (Array.filter (_ /= "_") params)
            innerCtx = enterClosureScope params baseCtx
            expandedFvs = expandLocalFnCaptures innerCtx.localDirectFns (Set.difference (freeVariables fn) paramSet)
            capVars = Array.filter (\v -> Map.member v bound) (Array.sort (Array.fromFoldable expandedFvs))
            capSaves = foldMap (\v -> "    let __paff_cap_" <> v <> " = " <> closureCloneOutsideExpr baseCtx v <> ";\n") capVars
            capInline = foldMap (\v -> "        let mut " <> v <> " = __paff_cap_" <> v <> ";\n") capVars
            capAsync = foldMap (\v -> "        let mut " <> v <> " = __paff_cap_" <> v <> ".clone();\n") capVars
            arrRunExpr = NeutralExpr (Typed arrTy (NeutralExpr (Local (Just (Ident "paff_arr_run")) (Level (-95)))))
            innerBound = Map.insert "paff_arr_run" arrTy bound
            innerAlive = Set.fromFoldable capVars
            mapCode = emitArrayBasic emitExpr renames valueEnums currentMod allZeroArity innerCtx Nothing aritiesMap globalClassFields innerBound innerAlive (Array Any) (MapArray { withIndex, fn, arr: arrRunExpr })
          in explainParAffSite valueEnums currentMod baseCtx bound withIndex params fn (Just plan) $
            "{\n"
              <> "    let __paff_arr = " <> arrCode <> ";\n"
              <> capSaves
              <> "    if __paff_arr.array_len() < " <> show plan.minLen <> "usize {\n"
              <> "        let paff_arr_run = __paff_arr;\n"
              <> capInline
              <> "        " <> affPrefix <> "Effect_Aff__pure(" <> mapCode <> ")\n"
              <> "    } else {\n"
              <> "        " <> affPrefix <> "purust_aff_from_blocking(purust_core::Value::Func1(purust_core::Func1::Shared(std::rc::Rc::new(move |_| {\n"
              <> "            let paff_arr_run = __paff_arr.clone();\n"
              <> capAsync
              <> "            " <> mapCode <> "\n"
              <> "        }))))\n"
              <> "    }\n"
              <> "}"

-- | Specialize partially applied `map f` / `mapWithIndex f` under `autoPar`
-- | (e.g. `iterateN k (map stepCell)` or `map f >>> map g`) into a `Func1` closure
-- | whose body emits the full 3-tier CPU/GPU `MapArray` intrinsic rather than
-- | falling back to boxed `Data_Functor_arrayMap`.
emitPartialArrayIntrinsic ::
  EmitExprFn ->
  Map.Map String String ->
  ValueEnums ->
  String ->
  Set.Set String ->
  ReuseContext ->
  Maybe LoopContext ->
  Map.Map String ExprType ->
  Map.Map String (Array (Tuple String ExprType)) ->
  Map.Map String ExprType ->
  Set.Set String ->
  ExprType ->
  NeutralExpr ->
  Array NeutralExpr ->
  Maybe String
emitPartialArrayIntrinsic emitExpr renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound alive appTy fn argsArr
  | not reuseContext.autoPar = Nothing
  | isJust reuseContext.activeArena || isJust reuseContext.activeScopedEnv = Nothing
  | isJust reuseContext.targetArrayPush || isJust reuseContext.targetUnboxedRet = Nothing
  | otherwise = case emitNativeStructArrayCall emitExpr renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound alive appTy fn argsArr of
      Just structCode -> Just structCode
      Nothing -> case directCallName currentMod fn, argsArr of
        Just "Data_Functor_arrayMap", [ f ] -> emitPartialMap false f
        Just "Data_FunctorWithIndex_mapWithIndexArray", [ f ] -> emitPartialMap true f
        Just "Effect_Aff__sequential", [ inner ] ->
          tryEmitControlParallel emitExpr renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound alive inner
            <#> boxUnbox renames valueEnums globalClassFields currentMod appTy Any
        Just "Control_Parallel_Class_sequential", [ dict, inner ]
          | directCallName currentMod dict == Just "Effect_Aff_parallelAff" ->
              tryEmitControlParallel emitExpr renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound alive inner
                <#> boxUnbox renames valueEnums globalClassFields currentMod appTy Any
        _, _ -> Nothing
  where
  isAtomicArg e = case stripCodegenWrappers e of
    NeutralExpr (Local _ _) -> true
    NeutralExpr (Lit _) -> true
    NeutralExpr (Var _) -> true
    _ -> false

  etaCallback withIndex f =
    let
      arity = if withIndex then 2 else 1
      fTy = inferTypeExpr currentMod aritiesMap globalClassFields bound f
      p0Id = Just (Ident "__purust_arr_el0")
      p1Id = Just (Ident "__purust_arr_el1")
      pId = Just (Ident "__purust_arr_el")
      mkWrap target args =
        let
          bs = if withIndex then NonEmptyArray.cons' (Tuple p0Id (Level (-1))) [ Tuple p1Id (Level (-2)) ] else NonEmptyArray.singleton (Tuple pId (Level (-1)))
          eta = NeutralExpr (Abs bs (NeutralExpr (App target args)))
        in NeutralExpr (Typed fTy eta)
      etaLocals =
        if withIndex then [ NeutralExpr (Local p0Id (Level (-1))), NeutralExpr (Local p1Id (Level (-2))) ]
        else [ NeutralExpr (Local pId (Level (-1))) ]
    in
      if isJust (extractDirectAbsParams arity f) then Just { f': f, fTy }
      else if isJust (directCallName currentMod f) then
        map (\as -> { f': mkWrap f as, fTy }) (NonEmptyArray.fromArray etaLocals)
      else case stripCodegenWrappers f of
        NeutralExpr (App g partialArgs)
          | Just gName <- directCallName currentMod g
          , Just gTy <- Map.lookup gName aritiesMap
          , Array.length (extractAllArgTypes gTy) >= NonEmptyArray.length partialArgs + arity
          , Array.all isAtomicArg (NonEmptyArray.toArray partialArgs) ->
              let fullArgs = Array.foldl NonEmptyArray.snoc partialArgs etaLocals
              in Just { f': mkWrap g fullArgs, fTy }
        _ -> Nothing

  emitPartialMap withIndex f = do
    { f', fTy } <- etaCallback withIndex f
    let
      arity = if withIndex then 2 else 1
      params = case extractDirectAbsParams arity f' of
        Just (Tuple ps _) -> ps
        Nothing -> []
      paramSet = Set.fromFoldable (Array.filter (_ /= "_") params)
      innerCtx = enterClosureScope (Array.cons "pmap_arr_in" params) reuseContext
      rawFvs = Set.difference (freeVariables f') paramSet
      callsSliceLocalFn = Array.any (\v -> case Map.lookup v innerCtx.localDirectFns of
        Just lf -> not (Set.isEmpty lf.intSliceCaps) || not (Set.isEmpty lf.numSliceCaps) || not (Set.isEmpty lf.f32SliceCaps) || not (Set.isEmpty lf.boxedSliceCaps)
        Nothing -> false) (Array.fromFoldable rawFvs)
      expandedFvs = expandLocalFnCaptures innerCtx.localDirectFns rawFvs
      isCloneableOuterVar v =
        not (hasSpecialLocalCapture reuseContext v)
          || Set.member v reuseContext.borrowedRefValVars
          || Set.member v reuseContext.borrowedRcAdtVars
          || Set.member v reuseContext.borrowedFuncVars
          || Set.member v reuseContext.borrowedPursStrVars
          || Set.member v reuseContext.borrowedStrVars
          || Map.member v reuseContext.directRecPtrVars
      capVars = Array.filter (\v -> Map.member v bound) (Array.sort (Array.fromFoldable expandedFvs))
    if callsSliceLocalFn || not (Array.all isCloneableOuterVar capVars) then Nothing
    else
      let
        arrElTy = fromMaybe Any (Array.index (extractAllArgTypes fTy) (if withIndex then 1 else 0))
        arrTy = Array arrElTy
        arrLocal = NeutralExpr (Typed arrTy (NeutralExpr (Local (Just (Ident "pmap_arr_in")) (Level (-96)))))
        innerBound = Map.insert "pmap_arr_in" arrTy bound
        innerAlive = Set.fromFoldable capVars
        mapCode = emitArrayBasic emitExpr renames valueEnums currentMod allZeroArity innerCtx Nothing aritiesMap globalClassFields innerBound innerAlive (Array Any) (MapArray { withIndex, fn: f', arr: arrLocal })
        closureCode =
          if Array.null capVars then
            "purust_core::Func1::Static(|mut pmap_arr_in: crate::UnknownType| -> crate::UnknownType {\n" <> mapCode <> "\n} as fn(crate::UnknownType) -> crate::UnknownType)"
          else
            let
              capSaves = foldMap (\v -> "    let __pmap_cap_" <> v <> " = " <> closureCloneOutsideExpr reuseContext v <> ";\n") capVars
              capLoads = foldMap (\v -> "        let mut " <> v <> " = __pmap_cap_" <> v <> ".clone();\n") capVars
            in "{\n" <> capSaves <> "    purust_core::Func1::Shared(std::rc::Rc::new(move |mut pmap_arr_in: crate::UnknownType| -> crate::UnknownType {\n" <> capLoads <> mapCode <> "\n    }))\n}"
      in Just (boxUnbox renames valueEnums globalClassFields currentMod appTy (Func [ Any ] Any) closureCode)
