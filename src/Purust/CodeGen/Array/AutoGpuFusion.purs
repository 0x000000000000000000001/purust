-- | Phase 9.5: Adjacent array intrinsic fusion (`map >>> map`, `map (range) >>> map`,
-- | `filter <<< map`) and zero-overhead VRAM structural array ops (`slice`/`take`/`drop`,
-- | `reverse`, `concat`/`append`) via `purust_core::try_native_*` (0 `purust_gpu::` refs
-- | so non-GPU / `Stable` workspaces never pull `wgpu`).
module Purust.CodeGen.Array.AutoGpuFusion
  ( fuseAdjacentArrayIntrinsic
  , emitNativeStructArrayCall
  ) where

import Prelude

import Data.Array as Array
import Data.Array.NonEmpty as NonEmptyArray
import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe, isJust)
import Data.Set as Set
import Data.Tuple (Tuple(..))
import PureScript.Backend.Optimizer.CoreFn (ConstructorType(..), ExprType(..), Ident(..), ModuleName(..), ProperName(..), Qualified(..))
import PureScript.Backend.Optimizer.Semantics (NeutralExpr(..))
import PureScript.Backend.Optimizer.Syntax (BackendSyntax(..), Level(..), Pair(..))
import Purust.CodeGen.Ir.Analysis (argLoopContext)
import Purust.CodeGen.Ir.Core (inferTypeExpr)
import Purust.CodeGen.TypeRepr (arrayIntrinsicCallWithArities, boxUnbox, directCallName, extractAllArgTypes, freeVariables, localIdentOf, stripCodegenWrappers, unwrapType)
import Purust.CodeGen.TypeRepr.AlphaSubst (alphaRenameInternalBinders, substLocalVars)
import Purust.CodeGen.Types (ArrayIntrinsic(..), EmitExprFn, LoopContext, ReuseContext)
import Purust.DataLayout (ValueEnums)

-- | Conservative purity check for fusion: rejects Effect/ST/unsafe/Fail nodes.
isPureFuseExpr :: String -> NeutralExpr -> Boolean
isPureFuseExpr currentMod = go
  where
  go (NeutralExpr syn) = case syn of
    EffectBind _ _ _ _ -> false
    EffectDefer _ -> false
    EffectPure _ -> false
    PrimEffect _ -> false
    UncurriedEffectAbs _ _ -> false
    UncurriedEffectApp _ _ -> false
    Fail _ -> false
    Var _ -> case directCallName currentMod (NeutralExpr syn) of
      Just nm ->
        not (nm == "Effect_Unsafe_unsafePerformEffect" || nm == "Control_Monad_ST_Internal_run" || nm == "Partial_Unsafe_unsafeCrashWith")
      Nothing -> true
    _ -> Array.all go (Array.fromFoldable syn)

isRangeArrExpr :: String -> NeutralExpr -> Boolean
isRangeArrExpr currentMod e = case stripCodegenWrappers e of
  NeutralExpr (App pFn _) -> case directCallName currentMod pFn of
    Just "Data_Array_range" -> true
    Just "Data_Array_rangeImpl" -> true
    Just "Data_Enum_enumFromTo" -> true
    _ -> false
  NeutralExpr (UncurriedApp pFn _) -> case directCallName currentMod pFn of
    Just "Data_Array_range" -> true
    Just "Data_Array_rangeImpl" -> true
    _ -> false
  _ -> false

-- | Extract exact `(Maybe Ident, Level)` binders and body for a 1- or 2-arg lambda.
extractBinders :: Int -> NeutralExpr -> Maybe { binders :: Array (Tuple (Maybe Ident) Level), body :: NeutralExpr }
extractBinders targetArity = go []
  where
  go acc e = case stripCodegenWrappers e of
    NeutralExpr (Abs bs body) ->
      let next = acc <> NonEmptyArray.toArray bs
      in if Array.length next == targetArity then Just { binders: next, body }
         else if Array.length next < targetArity then go next body
         else Nothing
    NeutralExpr (UncurriedAbs bs body) ->
      let next = acc <> bs
      in if Array.length next == targetArity then Just { binders: next, body }
         else Nothing
    _ -> Nothing

matchInnerArrayIntrinsic :: Map String ExprType -> String -> NeutralExpr -> Maybe ArrayIntrinsic
matchInnerArrayIntrinsic aritiesMap currentMod e = case stripCodegenWrappers e of
  NeutralExpr (App pFn pArgs) -> arrayIntrinsicCallWithArities aritiesMap currentMod false pFn (NonEmptyArray.toArray pArgs)
  NeutralExpr (UncurriedApp pFn pArgs) -> arrayIntrinsicCallWithArities aritiesMap currentMod false pFn pArgs
  _ -> Nothing

-- | Recursively fuse adjacent pure `map >>> map` chains (including `map (range) >>> map`)
-- | into a single `MapArray`, and fuse `filter <<< map` (on non-range inputs with `Int` output)
-- | into a single `MapMaybeArray` pass.
fuseAdjacentArrayIntrinsic
  :: String
  -> Map String ExprType
  -> Map String (Array (Tuple String ExprType))
  -> Map String ExprType
  -> ArrayIntrinsic
  -> ArrayIntrinsic
fuseAdjacentArrayIntrinsic currentMod aritiesMap globalClassFields bound = go 0
  where
  go :: Int -> ArrayIntrinsic -> ArrayIntrinsic
  go depth spec
    | depth >= 8 = spec
    | otherwise = case spec of
        MapArray { withIndex: w2, fn: f2, arr: inner } ->
          case matchInnerArrayIntrinsic aritiesMap currentMod inner of
            Just innerSpec@(MapArray _) ->
              case go (depth + 1) innerSpec of
                MapArray { withIndex: w1, fn: f1, arr: xs } ->
                  fromMaybe spec (tryFuseMaps depth w1 f1 w2 f2 xs)
                _ -> spec
            _ -> spec
        FilterArray { pred, arr: inner } ->
          case matchInnerArrayIntrinsic aritiesMap currentMod inner of
            Just innerSpec@(MapArray _) ->
              case go (depth + 1) innerSpec of
                MapArray { withIndex: false, fn: f1, arr: xs }
                  | not (isRangeArrExpr currentMod xs) ->
                      fromMaybe spec (tryFuseFilterMap depth f1 pred xs)
                _ -> spec
            _ -> spec
        _ -> spec

  tryFuseMaps depth w1 f1 w2 f2 xs
    | not (isPureFuseExpr currentMod f1 && isPureFuseExpr currentMod f2) = Nothing
    | otherwise = do
        let ar1 = if w1 then 2 else 1
            ar2 = if w2 then 2 else 1
        e1 <- extractBinders ar1 f1
        e2 <- extractBinders ar2 f2
        let
          f1Ty = inferTypeExpr currentMod aritiesMap globalClassFields bound f1
          f2Ty = inferTypeExpr currentMod aritiesMap globalClassFields bound f2
          f1Args = extractAllArgTypes f1Ty
          f2Args = extractAllArgTypes f2Ty
          el1Ty = fromMaybe Any (Array.index f1Args (if w1 then 1 else 0))
          el1Binder@(Tuple el1Id el1Lvl) = fromMaybe (Tuple Nothing (Level (-1))) (Array.index e1.binders (if w1 then 1 else 0))
          Tuple el2Id el2Lvl = fromMaybe (Tuple Nothing (Level (-1))) (Array.index e2.binders (if w2 then 1 else 0))
          el1Name = localIdentOf el1Id el1Lvl
          el2Name = localIdentOf el2Id el2Lvl
          b1Bound =
            let b0 = if w1 then
                  case Array.index e1.binders 0 of
                    Just (Tuple iId iLvl) -> Map.insert (localIdentOf iId iLvl) Int bound
                    Nothing -> bound
                  else bound
            in if el1Name /= "_" then Map.insert el1Name el1Ty b0 else b0
          out1Ty = inferTypeExpr currentMod aritiesMap globalClassFields b1Bound e1.body
          el2Ty = case unwrapType (fromMaybe Any (Array.index f2Args (if w2 then 1 else 0))) of
            Any -> out1Ty
            t -> t
          b2Bound =
            let b0 = if w2 then
                  case Array.index e2.binders 0 of
                    Just (Tuple iId iLvl) -> Map.insert (localIdentOf iId iLvl) Int bound
                    Nothing -> bound
                  else bound
            in if el2Name /= "_" then Map.insert el2Name el2Ty b0 else b0
          out2Ty = inferTypeExpr currentMod aritiesMap globalClassFields b2Bound e2.body
          f2Free = freeVariables e2.body
          b2Clean = alphaRenameInternalBinders ("fm" <> show depth) e2.body
          freshName = "__fuse_v_" <> show depth
          freshId = Just (Ident freshName)
          freshLvl = Level (-120 - depth)
          baseSubst = if el2Name /= "_" then Map.singleton el2Name (Tuple freshId freshLvl) else Map.empty
        if el1Name /= "_" && Set.member el1Name (Set.delete el2Name f2Free) then Nothing
        else if not w1 && not w2 then do
          let
            b2Sub = substLocalVars baseSubst b2Clean
            fusedBody = NeutralExpr (Let freshId freshLvl (NeutralExpr (Typed out1Ty e1.body)) b2Sub)
            fusedFn = NeutralExpr (Typed (Func [ el1Ty ] out2Ty) (NeutralExpr (Abs (NonEmptyArray.singleton el1Binder) fusedBody)))
          Just (MapArray { withIndex: false, fn: fusedFn, arr: xs })
        else if w1 && not w2 then do
          idx1@(Tuple i1Id i1Lvl) <- Array.index e1.binders 0
          let i1Name = localIdentOf i1Id i1Lvl
          if i1Name /= "_" && Set.member i1Name (Set.delete el2Name f2Free) then Nothing
          else do
            let
              b2Sub = substLocalVars baseSubst b2Clean
              fusedBody = NeutralExpr (Let freshId freshLvl (NeutralExpr (Typed out1Ty e1.body)) b2Sub)
              fusedFn = NeutralExpr (Typed (Func [ Int, el1Ty ] out2Ty) (NeutralExpr (Abs (NonEmptyArray.cons' idx1 [ el1Binder ]) fusedBody)))
            Just (MapArray { withIndex: true, fn: fusedFn, arr: xs })
        else if not w1 && w2 then do
          idx2@(Tuple i2Id i2Lvl) <- Array.index e2.binders 0
          let i2Name = localIdentOf i2Id i2Lvl
          if i2Name /= "_" && (i2Name == el1Name || Set.member i2Name (freeVariables e1.body)) then Nothing
          else do
            let
              b2Sub = substLocalVars baseSubst b2Clean
              fusedBody = NeutralExpr (Let freshId freshLvl (NeutralExpr (Typed out1Ty e1.body)) b2Sub)
              fusedFn = NeutralExpr (Typed (Func [ Int, el1Ty ] out2Ty) (NeutralExpr (Abs (NonEmptyArray.cons' idx2 [ el1Binder ]) fusedBody)))
            Just (MapArray { withIndex: true, fn: fusedFn, arr: xs })
        else do
          idx1@(Tuple i1Id i1Lvl) <- Array.index e1.binders 0
          Tuple i2Id i2Lvl <- Array.index e2.binders 0
          let i1Name = localIdentOf i1Id i1Lvl
              i2Name = localIdentOf i2Id i2Lvl
          if i1Name /= "_" && Set.member i1Name (Set.delete i2Name (Set.delete el2Name f2Free)) then Nothing
          else do
            let
              idxSubst = if i2Name /= "_" then Map.insert i2Name idx1 baseSubst else baseSubst
              b2Sub = substLocalVars idxSubst b2Clean
              fusedBody = NeutralExpr (Let freshId freshLvl (NeutralExpr (Typed out1Ty e1.body)) b2Sub)
              fusedFn = NeutralExpr (Typed (Func [ Int, el1Ty ] out2Ty) (NeutralExpr (Abs (NonEmptyArray.cons' idx1 [ el1Binder ]) fusedBody)))
            Just (MapArray { withIndex: true, fn: fusedFn, arr: xs })

  tryFuseFilterMap depth f1 pred xs
    | not (isPureFuseExpr currentMod f1 && isPureFuseExpr currentMod pred) = Nothing
    | otherwise = do
        e1 <- extractBinders 1 f1
        ep <- extractBinders 1 pred
        el1Binder@(Tuple el1Id el1Lvl) <- Array.index e1.binders 0
        Tuple pId pLvl <- Array.index ep.binders 0
        let
          f1Args = extractAllArgTypes (inferTypeExpr currentMod aritiesMap globalClassFields bound f1)
          el1Ty = fromMaybe Any (Array.index f1Args 0)
          el1Name = localIdentOf el1Id el1Lvl
          pName = localIdentOf pId pLvl
          b1Bound = if el1Name /= "_" then Map.insert el1Name el1Ty bound else bound
          out1Ty = unwrapType (inferTypeExpr currentMod aritiesMap globalClassFields b1Bound e1.body)
        if out1Ty /= Int then Nothing
        else if el1Name /= "_" && Set.member el1Name (Set.delete pName (freeVariables ep.body)) then Nothing
        else do
          let
            freshName = "__fuse_fm_" <> show depth
            freshId = Just (Ident freshName)
            freshLvl = Level (-140 - depth)
            pClean = alphaRenameInternalBinders ("ff" <> show depth) ep.body
            pSubst = if pName /= "_" then Map.singleton pName (Tuple freshId freshLvl) else Map.empty
            condExpr = substLocalVars pSubst pClean
            maybeIntTy = ADT "Data.Maybe.Maybe" [ "Data", "Maybe", "Maybe" ] [ Int ]
            justExpr = NeutralExpr (Typed maybeIntTy (NeutralExpr (CtorSaturated (Qualified (Just (ModuleName "Data.Maybe")) (Ident "Just")) ProductType (ProperName "Maybe") (Ident "Just") [ Tuple "value0" (NeutralExpr (Typed Int (NeutralExpr (Local freshId freshLvl)))) ])))
            nothingExpr = NeutralExpr (Typed maybeIntTy (NeutralExpr (CtorSaturated (Qualified (Just (ModuleName "Data.Maybe")) (Ident "Nothing")) ProductType (ProperName "Maybe") (Ident "Nothing") [])))
            branchExpr = NeutralExpr (Typed maybeIntTy (NeutralExpr (Branch (NonEmptyArray.singleton (Pair condExpr justExpr)) nothingExpr)))
            fusedBody = NeutralExpr (Let freshId freshLvl (NeutralExpr (Typed Int e1.body)) branchExpr)
            fusedFn = NeutralExpr (Typed (Func [ el1Ty ] maybeIntTy) (NeutralExpr (Abs (NonEmptyArray.singleton el1Binder) fusedBody)))
          Just (MapMaybeArray { fn: fusedFn, arr: xs })

-- | Emit VRAM-preserving structural array calls (`slice`/`sliceImpl`, `reverse`,
-- | `concatArray`, `concat`) via `purust_core::try_native_*`.
-- | Emits zero `purust_gpu::` references so `wgpu` is never pulled into `Stable` builds.
emitNativeStructArrayCall ::
  EmitExprFn ->
  Map String String ->
  ValueEnums ->
  String ->
  Set.Set String ->
  ReuseContext ->
  Maybe LoopContext ->
  Map String ExprType ->
  Map String (Array (Tuple String ExprType)) ->
  Map String ExprType ->
  Set.Set String ->
  ExprType ->
  NeutralExpr ->
  Array NeutralExpr ->
  Maybe String
emitNativeStructArrayCall emitExpr renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound alive appTy fn argsArr
  | not reuseContext.autoPar = Nothing
  | isJust reuseContext.activeArena || isJust reuseContext.activeScopedEnv = Nothing
  | isJust reuseContext.targetArrayPush || isJust reuseContext.targetUnboxedRet = Nothing
  | otherwise =
      let
        arrPfx = if currentMod == "Data_Array" then "crate::" else "Purs_Data_Array::"
        semiPfx = if currentMod == "Data_Semigroup" then "crate::" else "Purs_Data_Semigroup::"
        argLoop = argLoopContext mbLoop
        boxWith targetTy curAlive expr =
          let raw = emitExpr renames valueEnums currentMod allZeroArity reuseContext argLoop aritiesMap globalClassFields bound curAlive false expr
          in boxUnbox renames valueEnums globalClassFields currentMod targetTy (inferTypeExpr currentMod aritiesMap globalClassFields bound expr) raw
        wrapRet code = boxUnbox renames valueEnums globalClassFields currentMod appTy Any code
      in case directCallName currentMod fn, argsArr of
        Just "Data_Array_sliceImpl", [ sE, eE, aE ] ->
          let sCode = boxWith Int (Set.unions [ alive, freeVariables eE, freeVariables aE ]) sE
              eCode = boxWith Int (Set.union alive (freeVariables aE)) eE
              aCode = boxWith Any alive aE
          in Just $ wrapRet $
            "{\n    let __gs_s: i64 = " <> sCode <> ";\n"
              <> "    let __gs_e: i64 = " <> eCode <> ";\n"
              <> "    let __gs_arr = " <> aCode <> ";\n"
              <> "    if let std::option::Option::Some(__gv) = purust_core::try_native_slice(__gs_s, __gs_e, &__gs_arr) { __gv } else { (" <> arrPfx <> "Data_Array_sliceImpl()).call_func3(crate::mk_int(__gs_s), crate::mk_int(__gs_e), __gs_arr) }\n}"
        Just "Data_Array_slice", [ sE, eE, aE ] ->
          let sCode = boxWith Int (Set.unions [ alive, freeVariables eE, freeVariables aE ]) sE
              eCode = boxWith Int (Set.union alive (freeVariables aE)) eE
              aCode = boxWith Any alive aE
          in Just $ wrapRet $
            "{\n    let __gs_s: i64 = " <> sCode <> ";\n"
              <> "    let __gs_e: i64 = " <> eCode <> ";\n"
              <> "    let __gs_arr = " <> aCode <> ";\n"
              <> "    if let std::option::Option::Some(__gv) = purust_core::try_native_slice(__gs_s, __gs_e, &__gs_arr) { __gv } else { " <> arrPfx <> "Data_Array_slice(__gs_s, __gs_e, __gs_arr) }\n}"
        Just "Data_Array_reverse", [ aE ] ->
          let aCode = boxWith Any alive aE
          in Just $ wrapRet $
            "{\n    let __gr_arr = " <> aCode <> ";\n"
              <> "    if let std::option::Option::Some(__gv) = purust_core::try_native_reverse(&__gr_arr) { __gv } else { " <> arrPfx <> "Data_Array_reverse(__gr_arr) }\n}"
        Just "Data_Semigroup_concatArray", [ aE, bE ] ->
          let aCode = boxWith Any (Set.union alive (freeVariables bE)) aE
              bCode = boxWith Any alive bE
          in Just $ wrapRet $
            "{\n    let __gc_a = " <> aCode <> ";\n"
              <> "    let __gc_b = " <> bCode <> ";\n"
              <> "    if let std::option::Option::Some(__gv) = purust_core::try_native_concat_pair(&__gc_a, &__gc_b) { __gv } else { " <> semiPfx <> "Data_Semigroup_concatArray(__gc_a, __gc_b) }\n}"
        Just "Data_Array_concat", [ xsE ] ->
          let xsCode = boxWith Any alive xsE
          in Just $ wrapRet $
            "{\n    let __gcm_xs = " <> xsCode <> ";\n"
              <> "    if let std::option::Option::Some(__gv) = purust_core::try_native_concat_many(&__gcm_xs) { __gv } else { " <> arrPfx <> "Data_Array_concat(__gcm_xs) }\n}"
        _, _ -> Nothing
