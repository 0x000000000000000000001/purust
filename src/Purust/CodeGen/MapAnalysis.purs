-- | Flat, linear, read-only, and tuple map loop analyzers and fold-step extractors.
module Purust.CodeGen.MapAnalysis
  ( extractMapAlterOpt
  , computeLocalFoldStepFns
  , inlineFoldStepFn
  , isLinearStringMapReadOnly
  , unrollLinearStringMapChain
  , isLinearStringMapBody
  , isLinearStringMapRecField
  , extractInOrderMapFoldLetRec
  , matchTupleMapBatchStep
  , matchTupleMapBatchPipelineFrom
  , matchTupleMapBatchPipeline
  , extractMapKeysOrValsExpr
  , matchStrMapUnionFold
  , matchInlinedMapSizeOrEmptyBranch
  , matchFlatMapLet
  , matchLinearLoopMapUpdate
  , emitLinearLoopMapInit
  , isFlagOnlyIntTupleMap
  , analyzeLinearLoopMap
  , analyzeRoDenseIntMaps
  , computeRoStrMapFns
  ) where

import Prelude
import Control.Alternative (guard)
import PureScript.Backend.Optimizer.Syntax (BackendSyntax(..), BackendAccessor(..), BackendOperator(..), BackendOperator1(..), Pair(..), Level(..))
import PureScript.Backend.Optimizer.Syntax as Syn
import PureScript.Backend.Optimizer.Convert (BackendBindingGroup)
import PureScript.Backend.Optimizer.Semantics (NeutralExpr(..))
import Purust.DataLayout (ValueEnums)
import Purust.ListIntrinsics (ListCall(..))
import Purust.ListIntrinsics as ListIntrinsics
import Purust.MapIntrinsics (KeyOrd(..), MapCall(..), MapStream(..))
import Purust.MapIntrinsics as MapIntrinsics
import PureScript.Backend.Optimizer.CoreFn (ExprType(..), Ident(..), Literal(..), ModuleName(..), ProperName(..), Prop(..), Qualified(..))
import PureScript.Backend.Optimizer.CoreFn as CoreFn
import Data.Array as Array
import Data.Array.NonEmpty as NonEmptyArray
import Data.Traversable (traverse)
import Data.Newtype (unwrap)
import Data.Tuple (Tuple(..))
import Data.Set as Set
import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe, isJust, isNothing)
import Purust.CodeGen.Types (FlatMapKind(..), LinearLoopMapKind(..), LinearLoopMapInfo, ReuseContext, ArrayIntrinsic(..), FusedOptCall(..), LinearStrMapOp(..), TupleMapBatchStep(..), TupleMapBatchPipeline, FlatMapSource(..), LinearMapUpdate(..))
import Purust.CodeGen.TypeRepr (unwrapType, codegenExprTypeWithValueEnums, exprMentionsVar, extractAllArgTypes, extractAbsParams, exprChildren, boundNames, stripCodegenWrappers, directCallName, inlineJoinThunk, extractDirectAbsParams, arrayIntrinsicCall, localVarName, extractFoldStep2, freeVariables, sanitizeIdent)
import Purust.CodeGen.IrCore (exprSizeWithin, inferTypeExpr, dedupArgs)
import Purust.CodeGen.IrAnalysis (extractFusedPeekBranch, matchFusedOptCall)

extractMapAlterOpt :: NeutralExpr -> Maybe { fieldVar :: String, someArm :: Maybe NeutralExpr, noneArm :: Maybe NeutralExpr }
extractMapAlterOpt alterExpr =
  let extractMaybeOptArm armExpr = case stripCodegenWrappers armExpr of
        NeutralExpr (CtorSaturated (Qualified (Just (ModuleName "Data.Maybe")) _) _ (ProperName "Maybe") (Ident "Just") [ Tuple _ v ]) ->
          Just (Just v)
        NeutralExpr (CtorSaturated (Qualified (Just (ModuleName "Data.Maybe")) _) _ (ProperName "Maybe") (Ident "Nothing") []) ->
          Just Nothing
        NeutralExpr (Var (Qualified (Just (ModuleName "Data.Maybe")) (Ident "Nothing"))) ->
          Just Nothing
        _ -> Nothing
  in case extractDirectAbsParams 1 alterExpr of
    Just (Tuple [ curP ] aBody) ->
      let fieldVar = "__purust_alter_" <> curP
      in case stripCodegenWrappers aBody of
        NeutralExpr (CtorSaturated (Qualified (Just (ModuleName "Data.Maybe")) _) _ (ProperName "Maybe") (Ident "Just") [ Tuple _ inner ]) ->
          case extractFusedPeekBranch curP fieldVar inner of
            Just br -> Just { fieldVar, someArm: Just br.justArm, noneArm: Just br.nothingArm }
            Nothing -> Nothing
        _ -> case extractFusedPeekBranch curP fieldVar aBody of
          Just br -> do
            sArm <- extractMaybeOptArm br.justArm
            nArm <- extractMaybeOptArm br.nothingArm
            pure { fieldVar, someArm: sArm, noneArm: nArm }
          Nothing -> Nothing
    _ -> Nothing

-- | Collect non-recursive same-module 2-argument functions suitable for inlining
-- | into `FoldArray` steps (unlocking closed-record accumulator unboxing and
-- | linear map promotion without leaking allocations across call boundaries).
computeLocalFoldStepFns
  :: String
  -> Map.Map String ExprType
  -> Array (BackendBindingGroup Ident NeutralExpr)
  -> Map.Map String { params :: Array String, argTypes :: Array ExprType, body :: NeutralExpr }
computeLocalFoldStepFns modNameStr aritiesMap groups =
  let
    hasLetRec (NeutralExpr syn) = case syn of
      LetRec _ _ _ -> true
      _ -> Array.any hasLetRec (exprChildren (NeutralExpr syn))
    extractOne g =
      if g.recursive then []
      else Array.mapMaybe (\(Tuple (Ident rawNm) expr) ->
        let identName = modNameStr <> "_" <> sanitizeIdent rawNm
        in case Map.lookup identName aritiesMap of
          Nothing -> Nothing
          Just fnTy ->
            let argTypes = extractAllArgTypes fnTy
            in if rawNm == "main" || Array.length argTypes /= 2 || not (exprSizeWithin 220 expr) || hasLetRec expr then Nothing
               else case extractAbsParams 2 expr of
                 Just (Tuple params body) ->
                   let san = map sanitizeIdent params
                   in case san of
                     [ p0, p1 ] | p0 /= "_" && p1 /= "_" && p0 /= p1 ->
                       Just (Tuple identName { params: san, argTypes, body })
                     _ -> Nothing
                 Nothing -> Nothing
      ) g.bindings
  in Map.fromFoldable (Array.concatMap extractOne groups)

-- | Inline a same-module 2-arg function referenced directly as a `FoldArray` step,
-- | alpha-renaming parameters and all internal binders to prevent capture.
inlineFoldStepFn
  :: String
  -> Map.Map String { params :: Array String, argTypes :: Array ExprType, body :: NeutralExpr }
  -> NeutralExpr
  -> Maybe (Tuple (Array String) NeutralExpr)
inlineFoldStepFn currentMod stepMap fExpr = do
  nm <- directCallName currentMod fExpr
  info <- Map.lookup nm stepMap
  case info.params of
    [ p0, p1 ] ->
      let
        identOf mbId lvl = case mbId of
          Just (Ident n) -> sanitizeIdent n
          Nothing -> "lvl_" <> show (unwrap lvl)
        initMap = Map.fromFoldable [ Tuple p0 "__fls_p0", Tuple p1 "__fls_p1" ]
        freshen tag rmap e@(NeutralExpr syn) = case syn of
          Local mbId lvl ->
            let orig = identOf mbId lvl
            in case Map.lookup orig rmap of
              Just fresh -> NeutralExpr (Local (Just (Ident fresh)) (Level (-960)))
              Nothing -> e
          Let mbId lvl v b ->
            let orig = identOf mbId lvl
                fresh = "__fls_" <> tag <> "_" <> orig
                v' = freshen (tag <> "v") rmap v
                b' = freshen (tag <> "b") (Map.insert orig fresh rmap) b
            in NeutralExpr (Let (Just (Ident fresh)) (Level (-960)) v' b')
          EffectBind mbId lvl v b ->
            let orig = identOf mbId lvl
                fresh = "__fls_" <> tag <> "_" <> orig
                v' = freshen (tag <> "v") rmap v
                b' = freshen (tag <> "b") (Map.insert orig fresh rmap) b
            in NeutralExpr (EffectBind (Just (Ident fresh)) (Level (-960)) v' b')
          Abs ps b ->
            let psArr = NonEmptyArray.toArray ps
                ren = Array.mapWithIndex (\i (Tuple m l) ->
                  let orig = identOf m l
                      fresh = "__fls_" <> tag <> "a" <> show i <> "_" <> orig
                  in { orig, fresh }) psArr
                rmap' = Array.foldl (\acc r -> Map.insert r.orig r.fresh acc) rmap ren
                ps' = map (\r -> Tuple (Just (Ident r.fresh)) (Level (-960))) ren
            in case NonEmptyArray.fromArray ps' of
              Just ne -> NeutralExpr (Abs ne (freshen (tag <> "a") rmap' b))
              Nothing -> e
          UncurriedAbs ps b ->
            let ren = Array.mapWithIndex (\i (Tuple m l) ->
                  let orig = identOf m l
                      fresh = "__fls_" <> tag <> "u" <> show i <> "_" <> orig
                  in { orig, fresh }) ps
                rmap' = Array.foldl (\acc r -> Map.insert r.orig r.fresh acc) rmap ren
                ps' = map (\r -> Tuple (Just (Ident r.fresh)) (Level (-960))) ren
            in NeutralExpr (UncurriedAbs ps' (freshen (tag <> "u") rmap' b))
          UncurriedEffectAbs ps b ->
            let ren = Array.mapWithIndex (\i (Tuple m l) ->
                  let orig = identOf m l
                      fresh = "__fls_" <> tag <> "e" <> show i <> "_" <> orig
                  in { orig, fresh }) ps
                rmap' = Array.foldl (\acc r -> Map.insert r.orig r.fresh acc) rmap ren
                ps' = map (\r -> Tuple (Just (Ident r.fresh)) (Level (-960))) ren
            in NeutralExpr (UncurriedEffectAbs ps' (freshen (tag <> "e") rmap' b))
          Branch pairs def ->
            let pArr = NonEmptyArray.toArray pairs
                pArr' = Array.mapWithIndex (\i (Pair c b) -> Pair (freshen (tag <> "c" <> show i) rmap c) (freshen (tag <> "r" <> show i) rmap b)) pArr
            in case NonEmptyArray.fromArray pArr' of
              Just ne -> NeutralExpr (Branch ne (freshen (tag <> "d") rmap def))
              Nothing -> e
          _ -> NeutralExpr (map (freshen tag rmap) syn)
      in Just (Tuple [ "__fls_p0", "__fls_p1" ] (freshen "0" initMap info.body))
    _ -> Nothing

isLinearStringMapReadOnly :: String -> Map.Map String KeyOrd -> String -> NeutralExpr -> Boolean
isLinearStringMapReadOnly currentMod localOrdKinds targetVar = go
  where
  identOf mbId lvl = case mbId of
    Just (Ident n) -> sanitizeIdent n
    Nothing -> "lvl_" <> show (unwrap lvl)
  checkCall fn args =
    case directCallName currentMod fn, args of
      Just fnNm, [ mp ]
        | (fnNm == "Data_Map_Internal_size" || fnNm == "Data_Set_size"
            || fnNm == "Data_Map_Internal_isEmpty" || fnNm == "Data_Set_isEmpty")
        , localVarName mp == Just targetVar -> true
      _, _ -> case MapIntrinsics.matchMapIntrinsicCall currentMod localOrdKinds true true fn args of
        Just (MapLookup { keyKind: Just OrdString, key, map: mp })
          | localVarName mp == Just targetVar -> go key
        Just (MapMember { keyKind: Just OrdString, key, map: mp })
          | localVarName mp == Just targetVar -> go key
        _ -> go fn && Array.all go args
  go e@(NeutralExpr syn) =
    if not (Set.member targetVar (freeVariables e)) then true
    else case syn of
      Typed _ inner -> go inner
      Syn.TypeApp inner _ -> go inner
      App fn args -> checkCall fn (NonEmptyArray.toArray args)
      UncurriedApp fn args -> checkCall fn args
      Local mbId lvl -> identOf mbId lvl /= targetVar
      Let mbId lvl v b -> go v && (identOf mbId lvl == targetVar || go b)
      EffectBind mbId lvl v b -> go v && (identOf mbId lvl == targetVar || go b)
      Abs ps _ -> Array.any (\(Tuple m l) -> identOf m l == targetVar) (NonEmptyArray.toArray ps)
      UncurriedAbs ps _ -> Array.any (\(Tuple m l) -> identOf m l == targetVar) ps
      UncurriedEffectAbs ps _ -> Array.any (\(Tuple m l) -> identOf m l == targetVar) ps
      LetRec _ bs _ -> Array.any (\(Tuple (Ident n) _) -> sanitizeIdent n == targetVar) (NonEmptyArray.toArray bs)
      _ -> Array.all go (exprChildren e)

unrollLinearStringMapChain
  :: String
  -> Map.Map String KeyOrd
  -> String
  -> NeutralExpr
  -> Maybe { ops :: Array LinearStrMapOp, sawMut :: Boolean }
unrollLinearStringMapChain currentMod localOrdKinds targetVar = go
  where
  ro = isLinearStringMapReadOnly currentMod localOrdKinds targetVar
  fromCall fn args = case MapIntrinsics.matchMapIntrinsicCall currentMod localOrdKinds true true fn args of
    Just (MapInsert { keyKind: Just OrdString, key, val, map: inner })
      | ro key && ro val ->
          map (\r -> { ops: Array.snoc r.ops (LsmInsert key val), sawMut: true }) (go inner)
    Just (MapDelete { keyKind: Just OrdString, key, map: inner })
      | ro key ->
          map (\r -> { ops: Array.snoc r.ops (LsmDelete key), sawMut: true }) (go inner)
    Just (MapAlter { keyKind: Just OrdString, alterFn, key, map: mp })
      | localVarName mp == Just targetVar
      , not (Set.member targetVar (freeVariables key))
      , not (Set.member targetVar (freeVariables alterFn))
      , isJust (extractMapAlterOpt alterFn) ->
          Just { ops: [ LsmAlter key alterFn ], sawMut: true }
    Just (MapInsertWith { keyKind: Just OrdString, combine, key, val, map: mp })
      | localVarName mp == Just targetVar
      , not (Set.member targetVar (freeVariables combine))
      , not (Set.member targetVar (freeVariables key))
      , not (Set.member targetVar (freeVariables val)) ->
          Just { ops: [ LsmInsertWith combine key val ], sawMut: true }
    _ -> Nothing
  go e = case stripCodegenWrappers e of
    NeutralExpr (Local _ _) | localVarName e == Just targetVar ->
      Just { ops: [], sawMut: false }
    NeutralExpr (App fn args) -> fromCall fn (NonEmptyArray.toArray args)
    NeutralExpr (UncurriedApp fn args) -> fromCall fn args
    _ -> Nothing

isLinearStringMapBody :: String -> Map.Map String KeyOrd -> String -> NeutralExpr -> Boolean
isLinearStringMapBody currentMod localOrdKinds targetVar root =
  case go root of
    Just sawMut -> sawMut
    Nothing -> false
  where
  ro = isLinearStringMapReadOnly currentMod localOrdKinds targetVar
  identOf mbId lvl = case mbId of
    Just (Ident n) -> sanitizeIdent n
    Nothing -> "lvl_" <> show (unwrap lvl)
  go e = case stripCodegenWrappers e of
    NeutralExpr (Fail _) -> Just false
    NeutralExpr (Branch pairs def) -> do
      guard (Array.all (\(Pair c _) -> ro c) (NonEmptyArray.toArray pairs))
      dMut <- go def
      pMuts <- traverse (\(Pair _ arm) -> go arm) (NonEmptyArray.toArray pairs)
      pure (dMut || Array.any identity pMuts)
    NeutralExpr (Let mbId lvl v b) ->
      let nm = identOf mbId lvl
      in if nm == targetVar || not (ro v) then Nothing else go b
    _ -> map _.sawMut (unrollLinearStringMapChain currentMod localOrdKinds targetVar e)

isLinearStringMapRecField :: String -> Map.Map String KeyOrd -> String -> String -> String -> NeutralExpr -> Boolean
isLinearStringMapRecField currentMod localOrdKinds accParam fieldKey targetVar root =
  case go root of
    Just sawMut -> sawMut
    Nothing -> false
  where
  ro = isLinearStringMapReadOnly currentMod localOrdKinds targetVar
  identOf mbId lvl = case mbId of
    Just (Ident n) -> sanitizeIdent n
    Nothing -> "lvl_" <> show (unwrap lvl)
  go e = case stripCodegenWrappers e of
    NeutralExpr (Fail _) -> Just false
    NeutralExpr (Local _ _) | localVarName e == Just accParam -> Just false
    NeutralExpr (Lit (LitRecord outProps)) -> do
      let otherOk = Array.all (\(Prop k v) -> k == fieldKey || ro v) outProps
      guard otherOk
      case Array.find (\(Prop k _) -> k == fieldKey) outProps of
        Just (Prop _ fv) -> map _.sawMut (unrollLinearStringMapChain currentMod localOrdKinds targetVar fv)
        Nothing -> Just false
    NeutralExpr (Branch pairs def) -> do
      guard (Array.all (\(Pair c _) -> ro c) (NonEmptyArray.toArray pairs))
      dMut <- go def
      pMuts <- traverse (\(Pair _ arm) -> go arm) (NonEmptyArray.toArray pairs)
      pure (dMut || Array.any identity pMuts)
    NeutralExpr (Let mbId lvl v b) ->
      let nm = identOf mbId lvl
      in if nm == targetVar || not (ro v) then Nothing else go b
    _ -> Nothing

-- | Match a local recursive in-order `Map` fold:
-- |   go acc Leaf = acc
-- |   go acc (Node _ _ k v l r) = go (step (go acc l) k v) r
-- | When invoked on a `FlatSortedMap` (`Vec<(Value, Value)>`), this lowers
-- | directly to a flat linear `for` loop over the sorted slice.
extractInOrderMapFoldLetRec
  :: String
  -> Array String
  -> NeutralExpr
  -> Maybe { accIdx :: Int, mapIdx :: Int, accParam :: String, stepExpr :: NeutralExpr }
extractInOrderMapFoldLetRec fnName params body =
  let
    matchSelfCall e = case stripCodegenWrappers e of
      NeutralExpr (App f as) | localVarName f == Just fnName -> Just (NonEmptyArray.toArray as)
      NeutralExpr (UncurriedApp f as) | localVarName f == Just fnName -> Just as
      _ -> Nothing
    isMapTag tag nm e = case stripCodegenWrappers e of
      NeutralExpr (PrimOp (Op1 (OpIsTag (Qualified (Just (ModuleName "Data.Map.Internal")) (Ident c))) scrut))
        | c == tag && localVarName scrut == Just nm -> true
      NeutralExpr (PrimOp (Op1 (OpIsTag (Qualified Nothing (Ident c))) scrut))
        | c == tag && localVarName scrut == Just nm -> true
      _ -> false
    isMapField idx nm e = case stripCodegenWrappers e of
      NeutralExpr (Accessor base (GetCtorField _ _ (ProperName "Map") (Ident "Node") _ i))
        | i == idx && localVarName base == Just nm -> true
      _ -> false
    rewriteStep accParam mapParam accIdx mapIdx = go
      where
      go e@(NeutralExpr syn) = case matchSelfCall e of
        Just cArgs
          | Array.length cArgs == 2
          , Just a0 <- Array.index cArgs accIdx
          , Just m0 <- Array.index cArgs mapIdx
          , localVarName a0 == Just accParam
          , isMapField 4 mapParam m0 ->
              Just { selfCount: 1, expr: NeutralExpr (Local (Just (Ident accParam)) (Level (-940))) }
          | otherwise -> Nothing
        Nothing ->
          if isMapField 2 mapParam e then
            Just { selfCount: 0, expr: NeutralExpr (Local (Just (Ident "__fm_k")) (Level (-941))) }
          else if isMapField 3 mapParam e then
            Just { selfCount: 0, expr: NeutralExpr (Local (Just (Ident "__fm_v")) (Level (-942))) }
          else case syn of
            Local _ _
              | localVarName e == Just mapParam || localVarName e == Just fnName -> Nothing
              | otherwise -> Just { selfCount: 0, expr: e }
            Typed ty inner -> map (\r -> r { expr = NeutralExpr (Typed ty r.expr) }) (go inner)
            Syn.TypeApp inner ts -> map (\r -> r { expr = NeutralExpr (Syn.TypeApp r.expr ts) }) (go inner)
            PrimOp (Op1 op a) -> map (\r -> r { expr = NeutralExpr (PrimOp (Op1 op r.expr)) }) (go a)
            PrimOp (Op2 op a b) -> do
              ra <- go a
              rb <- go b
              pure { selfCount: ra.selfCount + rb.selfCount, expr: NeutralExpr (PrimOp (Op2 op ra.expr rb.expr)) }
            App f as -> do
              rf <- go f
              ras <- traverse go as
              let tot = Array.foldl (\acc r -> acc + r.selfCount) rf.selfCount (NonEmptyArray.toArray ras)
              pure { selfCount: tot, expr: NeutralExpr (App rf.expr (map _.expr ras)) }
            UncurriedApp f as -> do
              rf <- go f
              ras <- traverse go as
              let tot = Array.foldl (\acc r -> acc + r.selfCount) rf.selfCount ras
              pure { selfCount: tot, expr: NeutralExpr (UncurriedApp rf.expr (map _.expr ras)) }
            Accessor base acc -> map (\r -> r { expr = NeutralExpr (Accessor r.expr acc) }) (go base)
            Branch pairs def -> do
              rps <- traverse (\(Pair c b) -> do
                rc <- go c
                rb <- go b
                pure { selfCount: rc.selfCount + rb.selfCount, pair: Pair rc.expr rb.expr }) pairs
              rd <- go def
              let tot = Array.foldl (\acc r -> acc + r.selfCount) rd.selfCount (NonEmptyArray.toArray rps)
              pure { selfCount: tot, expr: NeutralExpr (Branch (map _.pair rps) rd.expr) }
            Let mId l v b ->
              let lNm = case mId of
                    Just (Ident n) -> sanitizeIdent n
                    Nothing -> "lvl_" <> show (unwrap l)
              in if lNm == mapParam || lNm == fnName || lNm == accParam || lNm == "__fm_k" || lNm == "__fm_v" then Nothing
                 else do
                   rv <- go v
                   rb <- go b
                   pure { selfCount: rv.selfCount + rb.selfCount, expr: NeutralExpr (Let mId l rv.expr rb.expr) }
            _ ->
              if Set.member mapParam (freeVariables e) || Set.member fnName (freeVariables e) then Nothing
              else Just { selfCount: 0, expr: e }
    tryOrientation accIdx mapIdx = do
      accP <- map sanitizeIdent (Array.index params accIdx)
      mapP <- map sanitizeIdent (Array.index params mapIdx)
      guard (accP /= "_" && mapP /= "_" && accP /= mapP)
      case stripCodegenWrappers body of
        NeutralExpr (Branch pairs _) -> case NonEmptyArray.toArray pairs of
          [ Pair c1 a1, Pair c2 a2 ]
            | isMapTag "Leaf" mapP c1 && localVarName a1 == Just accP && isMapTag "Node" mapP c2 -> do
                callArgs <- matchSelfCall a2
                guard (Array.length callArgs == 2)
                stepArg <- Array.index callArgs accIdx
                rightArg <- Array.index callArgs mapIdx
                guard (isMapField 5 mapP rightArg)
                rw <- rewriteStep accP mapP accIdx mapIdx stepArg
                guard (rw.selfCount == 1)
                pure { accIdx, mapIdx, accParam: accP, stepExpr: rw.expr }
            | isMapTag "Node" mapP c1 && isMapTag "Leaf" mapP c2 && localVarName a2 == Just accP -> do
                callArgs <- matchSelfCall a1
                guard (Array.length callArgs == 2)
                stepArg <- Array.index callArgs accIdx
                rightArg <- Array.index callArgs mapIdx
                guard (isMapField 5 mapP rightArg)
                rw <- rewriteStep accP mapP accIdx mapIdx stepArg
                guard (rw.selfCount == 1)
                pure { accIdx, mapIdx, accParam: accP, stepExpr: rw.expr }
          _ -> Nothing
        _ -> Nothing
  in if Array.length params /= 2 then Nothing
     else case tryOrientation 0 1 of
       Just r -> Just r
       Nothing -> tryOrientation 1 0

matchTupleMapBatchStep
  :: String
  -> Map String KeyOrd
  -> Boolean
  -> NeutralExpr
  -> NeutralExpr
  -> Maybe TupleMapBatchStep
matchTupleMapBatchStep currentMod localOrdKinds hasMapAdt fExpr arr =
  if not hasMapAdt then Nothing
  else case extractFoldStep2 fExpr of
    Just (Tuple [ accParam, elParam ] stepBody) | accParam /= "_" && elParam /= "_" ->
      let matchCall e = case stripCodegenWrappers e of
            NeutralExpr (App bFn bArgs) -> MapIntrinsics.matchMapIntrinsicCall currentMod localOrdKinds true true bFn (NonEmptyArray.toArray bArgs)
            NeutralExpr (UncurriedApp bFn bArgs) -> MapIntrinsics.matchMapIntrinsicCall currentMod localOrdKinds true true bFn bArgs
            _ -> Nothing
          isDeleteOf e = case matchCall e of
            Just (MapDelete { keyKind: Just OrdTupleIntStr, key, map: mp }) ->
              localVarName mp == Just accParam && localVarName key == Just elParam
            _ -> false
          condReadsAccOnly e@(NeutralExpr syn) = case syn of
            Typed _ inner -> condReadsAccOnly inner
            Syn.TypeApp inner _ -> condReadsAccOnly inner
            Local _ _ -> localVarName e /= Just accParam
            App cFn cArgs -> checkCondCall cFn (NonEmptyArray.toArray cArgs)
            UncurriedApp cFn cArgs -> checkCondCall cFn cArgs
            Abs _ _ -> not (exprMentionsVar accParam e)
            UncurriedAbs _ _ -> not (exprMentionsVar accParam e)
            UncurriedEffectAbs _ _ -> not (exprMentionsVar accParam e)
            LetRec _ _ _ -> not (exprMentionsVar accParam e)
            _ -> Array.all condReadsAccOnly (exprChildren e)
          checkCondCall cFn cArgs = case MapIntrinsics.matchMapIntrinsicCall currentMod localOrdKinds true true cFn cArgs of
            Just (MapLookup { keyKind: Just OrdTupleIntStr, key, map: mp })
              | localVarName mp == Just accParam -> condReadsAccOnly key
            Just (MapMember { keyKind: Just OrdTupleIntStr, key, map: mp })
              | localVarName mp == Just accParam -> condReadsAccOnly key
            _ -> not (Set.member accParam (freeVariables cFn)) && Array.all condReadsAccOnly cArgs
      in case matchCall stepBody of
        Just (MapAlter { keyKind: Just OrdTupleIntStr, alterFn, key, map: mp })
          | localVarName mp == Just accParam
          , localVarName key == Just elParam
          , not (Set.member accParam (freeVariables alterFn))
          , not (Set.member elParam (freeVariables alterFn))
          , Just optInfo <- extractMapAlterOpt alterFn ->
              Just (BatchAlterTuple { accParam, elParam, arr, fieldVar: optInfo.fieldVar, someArm: optInfo.someArm, noneArm: optInfo.noneArm, stepBody })
        _ -> case stripCodegenWrappers stepBody of
          NeutralExpr (Branch bs def) | [ Pair cond arm ] <- NonEmptyArray.toArray bs ->
            if isDeleteOf arm && localVarName def == Just accParam && condReadsAccOnly cond then
              Just (BatchCondDeleteTuple { accParam, elParam, arr, cond, deleteOnTrue: true, stepBody })
            else if isDeleteOf def && localVarName arm == Just accParam && condReadsAccOnly cond then
              Just (BatchCondDeleteTuple { accParam, elParam, arr, cond, deleteOnTrue: false, stepBody })
            else Nothing
          _ -> Nothing
    _ -> Nothing

matchTupleMapBatchPipelineFrom
  :: String
  -> Map String KeyOrd
  -> Boolean
  -> Array TupleMapBatchStep
  -> NeutralExpr
  -> TupleMapBatchPipeline
matchTupleMapBatchPipelineFrom currentMod localOrdKinds hasMapAdt accSteps curInit =
  let foldMb = case stripCodegenWrappers curInit of
        NeutralExpr (App fFn fArgs) -> case arrayIntrinsicCall currentMod false fFn (NonEmptyArray.toArray fArgs) of
          Just (FoldArray r) | not r.isRight -> Just r
          _ -> Nothing
        NeutralExpr (UncurriedApp fFn fArgs) -> case arrayIntrinsicCall currentMod false fFn fArgs of
          Just (FoldArray r) | not r.isRight -> Just r
          _ -> Nothing
        _ -> Nothing
  in case foldMb of
    Just r -> case matchTupleMapBatchStep currentMod localOrdKinds hasMapAdt r.fn r.arr of
      Just prevStep -> matchTupleMapBatchPipelineFrom currentMod localOrdKinds hasMapAdt (Array.cons prevStep accSteps) r.init
      Nothing -> { init: curInit, steps: accSteps }
    Nothing -> { init: curInit, steps: accSteps }

matchTupleMapBatchPipeline
  :: String
  -> Map String KeyOrd
  -> Boolean
  -> NeutralExpr
  -> Maybe TupleMapBatchPipeline
matchTupleMapBatchPipeline currentMod localOrdKinds hasMapAdt expr =
  let foldMb = case stripCodegenWrappers expr of
        NeutralExpr (App fFn fArgs) -> case arrayIntrinsicCall currentMod false fFn (NonEmptyArray.toArray fArgs) of
          Just (FoldArray r) | not r.isRight -> Just r
          _ -> Nothing
        NeutralExpr (UncurriedApp fFn fArgs) -> case arrayIntrinsicCall currentMod false fFn fArgs of
          Just (FoldArray r) | not r.isRight -> Just r
          _ -> Nothing
        _ -> Nothing
  in case foldMb of
    Just r -> case matchTupleMapBatchStep currentMod localOrdKinds hasMapAdt r.fn r.arr of
      Just step -> Just (matchTupleMapBatchPipelineFrom currentMod localOrdKinds hasMapAdt [ step ] r.init)
      Nothing -> Nothing
    Nothing -> Nothing

-- | Keep a local `let`-bound `Map` / `Set` in a flat sorted `Vec` (`Vec<i64>`
-- | for `OrdInt` sets, `HashMap<__PurustFlatStrKey, Value>` for `OrdString`
-- | maps, or `Vec<(Value, Value)>` for other maps) whenever all uses in the
-- | continuation are read-only intrinsics (`size`, `member`, `lookup`, set
-- | algebra, or in-order folds), avoiding AVL `Rc<Map::Node>` construction.
extractMapKeysOrValsExpr :: Boolean -> NeutralExpr -> Maybe { mapExpr :: NeutralExpr, fieldIdx :: Int }
extractMapKeysOrValsExpr hasMapAdt e =
  if not hasMapAdt then Nothing
  else case stripCodegenWrappers e of
    NeutralExpr (LetRec _ binds lrBody) -> case NonEmptyArray.toArray binds of
      [ Tuple (Ident goRaw) goVal ] ->
        let goSan = sanitizeIdent goRaw
            isNilExpr ex = case stripCodegenWrappers ex of
              NeutralExpr (CtorSaturated (Qualified (Just (ModuleName "Data.List.Types")) _) _ (ProperName "List") (Ident "Nil") []) -> true
              NeutralExpr (Var (Qualified (Just (ModuleName "Data.List.Types")) (Ident "Nil"))) -> true
              _ -> false
            call2 ex = case stripCodegenWrappers ex of
              NeutralExpr (App cf ca) | localVarName cf == Just goSan, [ a0, a1 ] <- NonEmptyArray.toArray ca -> Just (Tuple a0 a1)
              NeutralExpr (UncurriedApp cf [ a0, a1 ]) | localVarName cf == Just goSan -> Just (Tuple a0 a1)
              _ -> Nothing
            isMapTag ctor mVar ex = case stripCodegenWrappers ex of
              NeutralExpr (PrimOp (Op1 (OpIsTag (Qualified (Just (ModuleName "Data.Map.Internal")) (Ident c))) target)) ->
                c == ctor && localVarName target == Just mVar
              _ -> false
            isNodeField idx mVar ex = case stripCodegenWrappers ex of
              NeutralExpr (Accessor target (GetCtorField (Qualified (Just (ModuleName "Data.Map.Internal")) _) _ (ProperName "Map") (Ident "Node") _ fi)) ->
                fi == idx && localVarName target == Just mVar
              _ -> false
        in case call2 lrBody, extractDirectAbsParams 2 goVal of
          Just (Tuple mapArg nilArg), Just (Tuple [ mP, accP' ] goBody) | isNilExpr nilArg ->
            case stripCodegenWrappers goBody of
              NeutralExpr (Branch brs _) -> case NonEmptyArray.toArray brs of
                [ Pair c1 b1, Pair c2 b2 ]
                  | isMapTag "Leaf" mP c1 && localVarName b1 == Just accP' && isMapTag "Node" mP c2 ->
                      case call2 b2 of
                        Just (Tuple leftArg consArg) | isNodeField 4 mP leftArg ->
                          case stripCodegenWrappers consArg of
                            NeutralExpr (CtorSaturated (Qualified (Just (ModuleName "Data.List.Types")) _) _ (ProperName "List") (Ident "Cons") [ Tuple _ itemArg, Tuple _ tailArg ]) ->
                              case call2 tailArg of
                                Just (Tuple rightArg tailAcc)
                                  | isNodeField 5 mP rightArg && localVarName tailAcc == Just accP' ->
                                      if isNodeField 2 mP itemArg then Just { mapExpr: mapArg, fieldIdx: 2 }
                                      else if isNodeField 3 mP itemArg then Just { mapExpr: mapArg, fieldIdx: 3 }
                                      else Nothing
                                _ -> Nothing
                            _ -> Nothing
                        _ -> Nothing
                _ -> Nothing
              _ -> Nothing
          _, _ -> Nothing
      _ -> Nothing
    _ -> Nothing

matchStrMapUnionFold
  :: String
  -> Map String KeyOrd
  -> Boolean
  -> NeutralExpr
  -> Maybe { init :: NeutralExpr, arr :: NeutralExpr, combine :: NeutralExpr }
matchStrMapUnionFold currentMod localOrdKinds hasMapAdt expr =
  if not hasMapAdt then Nothing
  else
    let foldMb = case stripCodegenWrappers expr of
          NeutralExpr (App fFn fArgs) -> case arrayIntrinsicCall currentMod false fFn (NonEmptyArray.toArray fArgs) of
            Just (FoldArray r) | not r.isRight -> Just r
            _ -> Nothing
          NeutralExpr (UncurriedApp fFn fArgs) -> case arrayIntrinsicCall currentMod false fFn fArgs of
            Just (FoldArray r) | not r.isRight -> Just r
            _ -> Nothing
          _ -> Nothing
    in case foldMb of
      Just r -> case extractFoldStep2 r.fn of
        Just (Tuple [ accParam, elParam ] stepBody) | accParam /= "_" && elParam /= "_" ->
          let callMb = case stripCodegenWrappers stepBody of
                NeutralExpr (App bFn bArgs) -> MapIntrinsics.matchMapIntrinsicCall currentMod localOrdKinds true true bFn (NonEmptyArray.toArray bArgs)
                NeutralExpr (UncurriedApp bFn bArgs) -> MapIntrinsics.matchMapIntrinsicCall currentMod localOrdKinds true true bFn bArgs
                _ -> Nothing
          in case callMb of
            Just (MapUnionWith { keyKind: Just OrdString, combine, left, right })
              | localVarName left == Just accParam
              , localVarName right == Just elParam
              , not (Set.member accParam (freeVariables combine))
              , not (Set.member elParam (freeVariables combine)) ->
                  Just { init: r.init, arr: r.arr, combine }
            _ -> Nothing
        _ -> Nothing
      Nothing -> Nothing

matchInlinedMapSizeOrEmptyBranch :: String -> NeutralExpr -> Maybe { isSize :: Boolean, mapVar :: String }
matchInlinedMapSizeOrEmptyBranch currentMod expr =
  let isMapCtor name q = case q of
        Qualified (Just (ModuleName "Data.Map.Internal")) (Ident c) -> c == name
        Qualified Nothing (Ident c) | currentMod == "Data_Map_Internal" -> c == name
        _ -> false
      isTagOf name e = case stripCodegenWrappers e of
        NeutralExpr (PrimOp (Op1 (OpIsTag q) scrut)) | isMapCtor name q -> localVarName scrut
        _ -> Nothing
      isLitInt0 e = case stripCodegenWrappers e of
        NeutralExpr (Lit (LitInt 0)) -> true
        _ -> false
      isLitBool b e = case stripCodegenWrappers e of
        NeutralExpr (Lit (LitBoolean v)) -> v == b
        _ -> false
      isNodeSzField targetVar e = case stripCodegenWrappers e of
        NeutralExpr (Accessor base (GetCtorField (Qualified mbMod _) _ _ (Ident "Node") _ 1))
          | mbMod == Just (ModuleName "Data.Map.Internal") || (isNothing mbMod && currentMod == "Data_Map_Internal") ->
              localVarName base == Just targetVar
        _ -> false
      isFailExpr e = case stripCodegenWrappers e of
        NeutralExpr (Fail _) -> true
        _ -> false
      checkPair v leafArm nodeArm =
        if isLitInt0 leafArm && isNodeSzField v nodeArm then Just { isSize: true, mapVar: v }
        else if isLitBool true leafArm && isLitBool false nodeArm then Just { isSize: false, mapVar: v }
        else Nothing
  in case stripCodegenWrappers expr of
    NeutralExpr (Branch pairs def) -> case NonEmptyArray.toArray pairs of
      [ Pair c0 b0, Pair c1 b1 ] | isFailExpr def ->
        case isTagOf "Leaf" c0, isTagOf "Node" c1 of
          Just v0, Just v1 | v0 == v1 -> checkPair v0 b0 b1
          _, _ -> case isTagOf "Node" c0, isTagOf "Leaf" c1 of
            Just v0, Just v1 | v0 == v1 -> checkPair v0 b1 b0
            _, _ -> Nothing
      [ Pair c0 b0 ] ->
        case isTagOf "Leaf" c0 of
          Just v0 -> checkPair v0 b0 def
          Nothing -> case isTagOf "Node" c0 of
            Just v0 -> checkPair v0 def b0
            Nothing -> Nothing
      _ -> Nothing
    _ -> Nothing

matchFlatMapLet
  :: String
  -> ReuseContext
  -> Map.Map String ExprType
  -> String
  -> NeutralExpr
  -> NeutralExpr
  -> Maybe { kind :: FlatMapKind, source :: FlatMapSource }
matchFlatMapLet currentMod reuseContext aritiesMap name val body =
  let
    hasMapAdt = Map.member "Data_Map_Internal_Node" aritiesMap
      && Map.member "Data_Tuple_Tuple" aritiesMap
      && Map.member "Data_Maybe_Just" aritiesMap
      && Map.member "Data_Ord_ordInt" aritiesMap
    matchCallOf e = case stripCodegenWrappers e of
      NeutralExpr (App f as) -> Just (Tuple f (NonEmptyArray.toArray as))
      NeutralExpr (UncurriedApp f as) -> Just (Tuple f as)
      _ -> Nothing
    isStrHashStream = case _ of
      StreamFromArray { keyKind: Just OrdString } -> true
      StreamFromArrayWith { keyKind: Just OrdString } -> true
      StreamUnion { keyKind: Just OrdString, left, right } -> isStrHashStream left && isStrHashStream right
      StreamUnionWith { keyKind: Just OrdString, left, right } -> isStrHashStream left && isStrHashStream right
      StreamFilterWithKey { source } -> isStrHashStream source
      _ -> false
    hasTupleAdt = Map.member "Data_Tuple_Tuple" aritiesMap
    matchForeignObjectFromArray e =
      if not hasTupleAdt then Nothing
      else case matchCallOf e of
        Just (Tuple f [ foldDict, arr ])
          | directCallName currentMod f == Just "Foreign_Object_fromFoldable"
          , directCallName currentMod foldDict == Just "Data_Foldable_foldableArray" ->
              Just { kind: FlatForeignObject, source: FlatMapForeignObjectFromArray { arr } }
        _ -> Nothing
    isEmptyMapInit e = case stripCodegenWrappers e of
      NeutralExpr (Var (Qualified (Just (ModuleName "Data.Map.Internal")) (Ident "empty"))) -> true
      NeutralExpr (Var (Qualified Nothing (Ident "empty"))) | currentMod == "Data_Map_Internal" -> true
      NeutralExpr (CtorSaturated (Qualified (Just (ModuleName "Data.Map.Internal")) _) _ _ (Ident "Leaf") []) -> true
      _ -> false
    isIntTuplePipe pipe =
      isEmptyMapInit pipe.init && Array.all (\s -> case s of
        BatchAlterTuple r ->
          let okSome = case r.someArm of
                Nothing -> true
                Just e -> unwrapType (inferTypeExpr currentMod aritiesMap Map.empty (Map.singleton r.fieldVar Int) e) == Int
              okNone = case r.noneArm of
                Nothing -> true
                Just e -> unwrapType (inferTypeExpr currentMod aritiesMap Map.empty Map.empty e) == Int
          in okSome && okNone
        BatchCondDeleteTuple _ -> true
      ) pipe.steps
    isIntCombineFn combine = case directCallName currentMod combine of
      Just "Data_Semiring_intAdd" -> true
      Just "Data_Ring_intSub" -> true
      Just "Data_Semiring_intMul" -> true
      _ -> case extractDirectAbsParams 2 combine of
        Just (Tuple [ p0, p1 ] cBody) ->
          let cTy = inferTypeExpr currentMod aritiesMap Map.empty Map.empty combine
              cArgTys = extractAllArgTypes cTy
              p0Ty = fromMaybe Any (Array.index cArgTys 0)
              p1Ty = fromMaybe Any (Array.index cArgTys 1)
              cBound = Map.insert p1 Int (Map.insert p0 Int Map.empty)
              retTy = unwrapType (inferTypeExpr currentMod aritiesMap Map.empty cBound cBody)
          in unwrapType p0Ty == Int && unwrapType p1Ty == Int && retTy == Int
        _ -> false
    matchIntMapInsertFold e =
      let foldMb = case stripCodegenWrappers e of
            NeutralExpr (App fFn fArgs) -> case arrayIntrinsicCall currentMod false fFn (NonEmptyArray.toArray fArgs) of
              Just (FoldArray r) | not r.isRight && isEmptyMapInit r.init -> Just r
              _ -> Nothing
            NeutralExpr (UncurriedApp fFn fArgs) -> case arrayIntrinsicCall currentMod false fFn fArgs of
              Just (FoldArray r) | not r.isRight && isEmptyMapInit r.init -> Just r
              _ -> Nothing
            _ -> Nothing
      in case foldMb of
        Just r -> case extractFoldStep2 r.fn of
          Just (Tuple [ accParam, elParam ] stepBody) | accParam /= "_" && elParam /= "_" ->
            let callMb = case stripCodegenWrappers stepBody of
                  NeutralExpr (App bFn bArgs) -> MapIntrinsics.matchMapIntrinsicCall currentMod reuseContext.localOrdKinds true true bFn (NonEmptyArray.toArray bArgs)
                  NeutralExpr (UncurriedApp bFn bArgs) -> MapIntrinsics.matchMapIntrinsicCall currentMod reuseContext.localOrdKinds true true bFn bArgs
                  _ -> Nothing
            in case callMb of
              Just (MapInsert { keyKind: Just OrdInt, key, val: vExpr, map: mp })
                | localVarName mp == Just accParam
                , not (exprMentionsVar accParam key)
                , not (exprMentionsVar accParam vExpr) ->
                    Just { kind: FlatIntHashMap, source: FlatMapIntInsertFold { accParam, elParam, arr: r.arr, keyExpr: key, valExpr: vExpr } }
              _ -> Nothing
          _ -> Nothing
        Nothing -> Nothing
    producerKind knownFlat e =
      case matchForeignObjectFromArray e of
        Just fo -> Just fo
        Nothing -> if not hasMapAdt then Nothing else
          case matchTupleMapBatchPipeline currentMod reuseContext.localOrdKinds hasMapAdt e of
            Just pipe ->
              let k = if isIntTuplePipe pipe then FlatTupleBorrowedIntHashMap else FlatTupleHashMap
              in Just { kind: k, source: FlatMapTupleBatch pipe }
            Nothing -> case matchStrMapUnionFold currentMod reuseContext.localOrdKinds hasMapAdt e of
              Just ufold ->
                let k = if isIntCombineFn ufold.combine then FlatStrIntBorrowedHashMap else FlatStrBorrowedHashMap
                in Just { kind: k, source: FlatMapStrUnionFold ufold }
              Nothing -> case matchIntMapInsertFold e of
                Just imf -> Just imf
                Nothing -> do
                  Tuple f as <- matchCallOf e
                  call <- MapIntrinsics.matchMapIntrinsicCall currentMod reuseContext.localOrdKinds hasMapAdt true f as
                  let isFlatIntSet x = case localVarName x of
                        Just nm -> Map.lookup nm knownFlat == Just FlatIntSet
                        Nothing -> false
                      st = MapIntrinsics.matchMapStream currentMod reuseContext.localOrdKinds hasMapAdt true e
                  if isStrHashStream st then
                    Just { kind: FlatStrHashMap, source: FlatMapCall { fn: f, args: as } }
                  else case call of
                    SetFromFoldableArray { keyKind: Just OrdInt } ->
                      Just { kind: FlatIntSet, source: FlatMapCall { fn: f, args: as } }
                    MapUnion { keyKind: Just OrdInt, left, right } | isFlatIntSet left && isFlatIntSet right ->
                      Just { kind: FlatIntSet, source: FlatMapCall { fn: f, args: as } }
                    MapIntersection { keyKind: Just OrdInt, left, right } | isFlatIntSet left && isFlatIntSet right ->
                      Just { kind: FlatIntSet, source: FlatMapCall { fn: f, args: as } }
                    MapDifference { keyKind: Just OrdInt, left, right } | isFlatIntSet left && isFlatIntSet right ->
                      Just { kind: FlatIntSet, source: FlatMapCall { fn: f, args: as } }
                    MapFromFoldableArray _ ->
                      Just { kind: FlatSortedMap, source: FlatMapCall { fn: f, args: as } }
                    MapFromFoldableWithArray _ ->
                      Just { kind: FlatSortedMap, source: FlatMapCall { fn: f, args: as } }
                    _ ->
                      if MapIntrinsics.mapStreamDepth st >= 2 then Just { kind: FlatSortedMap, source: FlatMapCall { fn: f, args: as } }
                      else Nothing

    identOf mbId lvl = case mbId of
      Just (Ident n) -> sanitizeIdent n
      Nothing -> "lvl_" <> show (unwrap lvl)

    isSafeIn knownFlat flatFoldLoops targetName targetKind = go knownFlat flatFoldLoops
      where
      go kf ffl e@(NeutralExpr syn) = case syn of
            Typed _ inner -> go kf ffl inner
            Syn.TypeApp inner _ -> go kf ffl inner
            EffectPure inner -> go kf ffl inner
            Local _ _ -> localVarName e /= Just targetName
            Let mId l v b ->
              let lNm = identOf mId l
              in if lNm == targetName then go kf ffl v
                 else case producerKind kf v of
                   Just prod
                     | not (Set.member lNm (boundNames b))
                     , isSafeIn (Map.insert lNm prod.kind kf) ffl lNm prod.kind b ->
                         let kf' = Map.insert lNm prod.kind kf
                             vOk = if exprMentionsVar targetName v
                                   then prod.kind == FlatIntSet && targetKind == FlatIntSet
                                   else true
                         in vOk && go kf' ffl b
                   _ -> go kf ffl v && go kf ffl b
            LetRec _ bs b -> case NonEmptyArray.toArray bs of
              [ Tuple (Ident rRaw) rVal ]
                | rNm <- sanitizeIdent rRaw
                , not (exprMentionsVar targetName rVal)
                , Just (Tuple rPs rBody) <- case stripCodegenWrappers rVal of
                    NeutralExpr (Abs ps ib) -> Just (Tuple (map (\(Tuple m l) -> identOf m l) (NonEmptyArray.toArray ps)) ib)
                    NeutralExpr (UncurriedAbs ps ib) -> Just (Tuple (map (\(Tuple m l) -> identOf m l) ps) ib)
                    _ -> Nothing
                , Just fmSpec <- extractInOrderMapFoldLetRec rNm rPs rBody
                , targetKind == FlatSortedMap || targetKind == FlatStrHashMap || targetKind == FlatStrBorrowedHashMap || targetKind == FlatStrIntBorrowedHashMap || targetKind == FlatTupleHashMap || targetKind == FlatTupleBorrowedIntHashMap ->
                    let allCallsFlat = checkCalls b
                          where
                          checkCalls ce = case matchCallOf ce of
                            Just (Tuple cf cas) | localVarName cf == Just rNm && Array.length cas == 2 ->
                              let okArg = case Array.index cas fmSpec.mapIdx >>= localVarName of
                                    Just nm -> Map.lookup nm kf == Just targetKind
                                    Nothing -> false
                              in okArg && Array.all checkCalls cas
                            _ -> Array.all checkCalls (exprChildren ce)
                    in allCallsFlat && go kf (Map.insert rNm { mapIdx: fmSpec.mapIdx, flatKind: targetKind } ffl) b
              _ -> not (exprMentionsVar targetName e)
            Abs _ _ -> not (exprMentionsVar targetName e)
            UncurriedAbs _ _ -> not (exprMentionsVar targetName e)
            UncurriedEffectAbs _ _ -> not (exprMentionsVar targetName e)
            Branch _ _ | targetKind /= FlatForeignObject, Just br <- matchInlinedMapSizeOrEmptyBranch currentMod e, br.mapVar == targetName -> true
            _ -> case matchCallOf e of
              Just (Tuple f as) ->
                let checkFoOp = if targetKind /= FlatForeignObject then false else
                      case matchFusedOptCall currentMod e of
                        Just (OptForeignObjectLookup kExpr oExpr) | localVarName oExpr == Just targetName -> go kf ffl kExpr
                        _ -> case directCallName currentMod f, as of
                          Just "Foreign_Object_size", [ obj ] | localVarName obj == Just targetName -> true
                          Just "Foreign_Object_isEmpty", [ obj ] | localVarName obj == Just targetName -> true
                          Just "Foreign_Object_member", [ k, obj ] | localVarName obj == Just targetName -> go kf ffl k
                          Just "Foreign_Object_lookup", [ k, obj ] | localVarName obj == Just targetName -> go kf ffl k
                          Just "Foreign_Object_fold", [ cb, initE, obj ] | localVarName obj == Just targetName ->
                            case extractDirectAbsParams 3 cb of
                              Just (Tuple ps fBody) | not (Array.elem targetName ps) -> go kf ffl initE && go kf ffl fBody
                              _ -> false
                          _, _ -> false
                    checkSize = if targetKind == FlatForeignObject then false else case directCallName currentMod f, as of
                      Just fnNm, [ mp ] | (fnNm == "Data_Map_Internal_size" || fnNm == "Data_Set_size" || fnNm == "Data_Map_Internal_isEmpty" || fnNm == "Data_Set_isEmpty") && localVarName mp == Just targetName -> true
                      _, _ -> false
                    checkFlatLoopCall = case localVarName f >>= \fnNm -> Map.lookup fnNm ffl of
                      Just fm | Array.length as == 2 ->
                        Array.all (\(Tuple idx a) -> if idx == fm.mapIdx && localVarName a == Just targetName then true else go kf ffl a) (Array.mapWithIndex Tuple as)
                      _ -> false
                    checkFoldArray = case arrayIntrinsicCall currentMod false f as of
                      Just (FoldArray { fn: fExpr, init, arr }) -> case extractFoldStep2 fExpr of
                        Just (Tuple ps sBody) | not (Array.elem targetName ps) ->
                          go kf ffl init && go kf ffl arr && go kf ffl sBody
                        _ -> false
                      _ -> false
                    checkMapFold = if targetKind == FlatIntHashMap || targetKind == FlatStrHashMap || targetKind == FlatStrBorrowedHashMap || targetKind == FlatStrIntBorrowedHashMap || targetKind == FlatTupleHashMap || targetKind == FlatTupleBorrowedIntHashMap || targetKind == FlatForeignObject then false else
                      let checkMapFoldParts isWithIdx stepFn initExpr srcExpr =
                            let stOk = case if isWithIdx then extractDirectAbsParams 3 stepFn else extractDirectAbsParams 2 stepFn of
                                  Just (Tuple ps sBody) | not (Array.elem targetName ps) -> go kf ffl sBody
                                  _ -> false
                                stream = MapIntrinsics.matchMapStream currentMod reuseContext.localOrdKinds hasMapAdt true srcExpr
                                sameFlat x = case localVarName x of
                                  Just nm -> Map.lookup nm kf == Just targetKind
                                  Nothing -> false
                                srcOk = case stream of
                                  StreamLeaf mExpr -> localVarName mExpr == Just targetName
                                  StreamIntersection { keyKind, left: StreamLeaf l, right: StreamLeaf r } ->
                                    sameFlat l && sameFlat r && (targetKind == FlatSortedMap || keyKind == Just OrdInt)
                                  StreamDifference { keyKind, left: StreamLeaf l, right: StreamLeaf r } ->
                                    sameFlat l && sameFlat r && (targetKind == FlatSortedMap || keyKind == Just OrdInt)
                                  StreamUnsafeDifference { keyKind, left: StreamLeaf l, right: StreamLeaf r } ->
                                    sameFlat l && sameFlat r && (targetKind == FlatSortedMap || keyKind == Just OrdInt)
                                  _ -> false
                            in stOk && srcOk && go kf ffl initExpr
                      in case stripCodegenWrappers f, as of
                        NeutralExpr (Accessor foldDict (GetProp propName)), [ stepFn, initExpr, srcExpr ]
                          | (propName == "foldl" && (directCallName currentMod foldDict == Just "Data_Set_foldableSet" || directCallName currentMod foldDict == Just "Data_Map_Internal_foldableMap"))
                            || (propName == "foldlWithIndex" && directCallName currentMod foldDict == Just "Data_Map_Internal_foldableWithIndexMap") ->
                              checkMapFoldParts (propName == "foldlWithIndex") stepFn initExpr srcExpr
                        _, _ -> case ListIntrinsics.matchListIntrinsicCall currentMod true true f as of
                          Just (ListFoldl { foldFn: stepFn, init: initExpr, list })
                            | Just { mapExpr: srcExpr, fieldIdx } <- extractMapKeysOrValsExpr hasMapAdt list
                            , (fieldIdx == 2 || targetKind == FlatSortedMap) ->
                                checkMapFoldParts false stepFn initExpr srcExpr
                          _ -> false
                    checkMapOp = if targetKind == FlatForeignObject then false else case MapIntrinsics.matchMapIntrinsicCall currentMod reuseContext.localOrdKinds hasMapAdt true f as of
                      Just (MapMember { keyKind, key, map: mp })
                        | localVarName mp == Just targetName ->
                            (((targetKind == FlatIntSet || targetKind == FlatIntHashMap) && keyKind == Just OrdInt)
                              || ((targetKind == FlatStrHashMap || targetKind == FlatStrBorrowedHashMap || targetKind == FlatStrIntBorrowedHashMap) && keyKind == Just OrdString)
                              || ((targetKind == FlatTupleHashMap || targetKind == FlatTupleBorrowedIntHashMap) && keyKind == Just OrdTupleIntStr)
                              || targetKind == FlatSortedMap) && go kf ffl key
                      Just (MapLookup { keyKind, key, map: mp })
                        | localVarName mp == Just targetName ->
                            ((targetKind == FlatIntHashMap && keyKind == Just OrdInt)
                              || ((targetKind == FlatStrHashMap || targetKind == FlatStrBorrowedHashMap || targetKind == FlatStrIntBorrowedHashMap) && keyKind == Just OrdString)
                              || ((targetKind == FlatTupleHashMap || targetKind == FlatTupleBorrowedIntHashMap) && keyKind == Just OrdTupleIntStr)
                              || targetKind == FlatSortedMap) && go kf ffl key
                      _ -> false
                in checkFoOp || checkSize || checkFlatLoopCall || checkFoldArray || checkMapFold || checkMapOp
                     || (go kf ffl f && Array.all (go kf ffl) as)
              Nothing -> Array.all (go kf ffl) (exprChildren e)
  in case producerKind reuseContext.flatMapVars val of
       Just prod
         | not (Set.member name (boundNames body))
         , isSafeIn (Map.insert name prod.kind reuseContext.flatMapVars) reuseContext.flatMapFoldLoops name prod.kind body ->
             Just prod
       _ -> Nothing

matchLinearLoopMapUpdate
  :: String
  -> Map String KeyOrd
  -> Map String LinearLoopMapInfo
  -> LinearLoopMapInfo
  -> NeutralExpr
  -> Maybe LinearMapUpdate
matchLinearLoopMapUpdate currentMod localOrdKinds linearMaps lm expr =
  let hasSameAlias e = case localVarName e >>= \nm -> Map.lookup nm linearMaps of
        Just info -> info.varName == lm.varName
        Nothing -> false
      fromCall fn args = case MapIntrinsics.matchMapIntrinsicCall currentMod localOrdKinds true true fn args of
        Just (MapInsert { keyKind: Just OrdInt, key, val, map: mp }) | lm.kind /= LinearStringMap && hasSameAlias mp ->
          Just (LinearUpdInsert key val)
        Just (MapDelete { keyKind: Just OrdInt, key, map: mp }) | lm.kind /= LinearStringMap && hasSameAlias mp ->
          Just (LinearUpdDelete key)
        Just (MapInsert { keyKind: Just OrdString, key, val, map: mp }) | lm.kind == LinearStringMap && hasSameAlias mp ->
          Just (LinearUpdInsert key val)
        Just (MapDelete { keyKind: Just OrdString, key, map: mp }) | lm.kind == LinearStringMap && hasSameAlias mp ->
          Just (LinearUpdDelete key)
        _ -> Nothing
  in if hasSameAlias expr then Just LinearUpdSame
     else case stripCodegenWrappers expr of
       NeutralExpr (App fn args) -> fromCall fn (NonEmptyArray.toArray args)
       NeutralExpr (UncurriedApp fn args) -> fromCall fn args
       _ -> Nothing

emitLinearLoopMapInit :: forall r. String -> { paramName :: String, kind :: LinearLoopMapKind, varName :: String | r } -> String
emitLinearLoopMapInit currentMod lm =
  let mapPrefix = if currentMod == "Data_Map_Internal" then "crate::" else "Purs_Data_Map_Internal::"
  in case lm.kind of
    LinearIntSet ->
      "let mut " <> lm.varName <> ": " <> mapPrefix <> "__PurustLinearIntSet = " <> mapPrefix <> "__PurustLinearIntSet::from_map(" <> lm.paramName <> ".as_ref());\n        drop(" <> lm.paramName <> ");\n        "
    LinearIntMap ->
      "let mut " <> lm.varName <> ": " <> mapPrefix <> "__PurustLinearIntMap<'_> = " <> mapPrefix <> "__PurustLinearIntMap::from_map(" <> lm.paramName <> ".as_ref());\n        "
    LinearIntFlagMap ->
      "let mut " <> lm.varName <> ": " <> mapPrefix <> "__PurustLinearIntFlagMap<'_> = " <> mapPrefix <> "__PurustLinearIntFlagMap::from_map(" <> lm.paramName <> ".as_ref());\n        "
    LinearRoDenseIntMap ->
      "let " <> lm.varName <> ": " <> mapPrefix <> "__PurustDenseIntBorrow<'_> = " <> mapPrefix <> "__PurustDenseIntBorrow::from_map(" <> lm.paramName <> ".as_ref());\n        "
    LinearRoStrHashMap ->
      "let " <> lm.varName <> ": " <> mapPrefix <> "__PurustRoStrHashMap<'_> = " <> mapPrefix <> "__PurustRoStrHashMap::from_map(" <> lm.paramName <> ".as_ref());\n        "
    LinearStringMap ->
      "let mut " <> lm.varName <> ": " <> mapPrefix <> "__PurustLinearStringMap = " <> mapPrefix <> "__PurustLinearStringMap::from_map(" <> lm.paramName <> ".as_ref());\n        "
    LinearTupleIntStrMap -> ""
    LinearTupleIntStrMapFlat -> ""
    LinearTupleIntStrMapBorrowedInt -> ""

-- | Check whether a linear `Map Int v` loop parameter actually has static type
-- | `Map Int (Tuple Boolean _)`, has no `delete` updates, uses every `lookup`
-- | exclusively as a fused `Maybe` branch reading only `Tuple_0`/`Tuple_1`,
-- | and only performs `insert k (Tuple flag snd)` updates where `k` and `snd`
-- | come from an enclosing lookup of `k` in the same linear map (so only the
-- | boolean flag mutates while the payload `snd` stays borrowed from the base).
isFlagOnlyIntTupleMap
  :: String
  -> Map String KeyOrd
  -> Map String ExprType
  -> Map String (Array (Tuple String ExprType))
  -> Map String ExprType
  -> String
  -> NeutralExpr
  -> Boolean
isFlagOnlyIntTupleMap currentMod localOrdKinds aritiesMap globalClassFields initBound pSan innerExpr =
  let
    hasMapAdt = Map.member "Data_Map_Internal_Node" aritiesMap
      && Map.member "Data_Tuple_Tuple" aritiesMap
      && Map.member "Data_Maybe_Just" aritiesMap
      && Map.member "Data_Ord_ordInt" aritiesMap
    stripFA (ForAll _ inner) = stripFA inner
    stripFA t = t
    extractMapValTy ty = case stripFA ty of
      ADT "Map" _ [ _, el ] -> Just el
      CoreFn.TypeApp f [ _, el ] -> case unwrapType f of
        ADT "Map" _ _ -> Just el
        _ -> Nothing
      CoreFn.TypeApp f [ el ] -> case stripFA f of
        CoreFn.TypeApp g _ -> case unwrapType g of
          ADT "Map" _ _ -> Just el
          _ -> Nothing
        ADT "Map" _ _ -> Just el
        _ -> Nothing
      _ -> Nothing
    isTupleBoolTy ty = case stripFA ty of
      ADT "Tuple" _ [ a, _ ] -> unwrapType a == Boolean
      CoreFn.TypeApp f [ a, _ ] -> case unwrapType f of
        ADT "Tuple" _ _ -> unwrapType a == Boolean
        _ -> false
      CoreFn.TypeApp f [ _ ] -> case stripFA f of
        CoreFn.TypeApp g [ a ] -> case unwrapType g of
          ADT "Tuple" _ _ -> unwrapType a == Boolean
          _ -> false
        ADT "Tuple" _ [ a ] -> unwrapType a == Boolean
        _ -> false
      _ -> false
    paramTyOk = case Map.lookup pSan initBound >>= extractMapValTy of
      Just valTy -> isTupleBoolTy valTy
      Nothing -> true
    identOf mbId lvl = case mbId of
      Just (Ident nm) -> sanitizeIdent nm
      Nothing -> "lvl_" <> show (unwrap lvl)
    overlaps s1 s2 = not (Set.isEmpty (Set.intersection s1 s2))
    isTupleMod mbM = mbM == Just (ModuleName "Data.Tuple") || (isNothing mbM && currentMod == "Data_Tuple")
    sameKeyExpr a b = case stripCodegenWrappers a, stripCodegenWrappers b of
      NeutralExpr (Local _ _), NeutralExpr (Local _ _) -> localVarName a == localVarName b && isJust (localVarName a)
      NeutralExpr (Accessor ba (GetCtorField _ _ _ (Ident ca) _ ia)), NeutralExpr (Accessor bb (GetCtorField _ _ _ (Ident cb) _ ib)) ->
        ca == cb && ia == ib && sameKeyExpr ba bb
      NeutralExpr (Accessor ba (GetProp pa)), NeutralExpr (Accessor bb (GetProp pb)) ->
        pa == pb && sameKeyExpr ba bb
      NeutralExpr (Lit (LitInt ia)), NeutralExpr (Lit (LitInt ib)) -> ia == ib
      _, _ -> false
    matchTupleField fieldVar idx e = case stripCodegenWrappers e of
      NeutralExpr (Accessor base (GetCtorField (Qualified mbM _) _ _ (Ident cn) _ fIdx))
        | isTupleMod mbM && sanitizeIdent cn == "Tuple" && fIdx == idx
        , localVarName base == Just fieldVar -> true
      _ -> false
    matchTupleCtor e = case stripCodegenWrappers e of
      NeutralExpr (CtorSaturated _ _ _ (Ident "Tuple") [ Tuple _ bE, Tuple _ sE ]) -> Just (Tuple bE sE)
      NeutralExpr (App fn args)
        | directCallName currentMod fn == Just "Data_Tuple_Tuple"
        , [ bE, sE ] <- NonEmptyArray.toArray args -> Just (Tuple bE sE)
      NeutralExpr (UncurriedApp fn [ bE, sE ])
        | directCallName currentMod fn == Just "Data_Tuple_Tuple" -> Just (Tuple bE sE)
      _ -> Nothing
    checkFieldUses fieldVar e@(NeutralExpr syn) = case syn of
      Typed _ inner -> checkFieldUses fieldVar inner
      Syn.TypeApp inner _ -> checkFieldUses fieldVar inner
      PrimOp (Op1 (OpIsTag (Qualified mbM (Ident cn))) subj)
        | isTupleMod mbM && sanitizeIdent cn == "Tuple" && localVarName subj == Just fieldVar -> true
      Accessor base (GetCtorField (Qualified mbM _) _ _ (Ident cn) _ fIdx)
        | isTupleMod mbM && sanitizeIdent cn == "Tuple" && (fIdx == 0 || fIdx == 1)
        , localVarName base == Just fieldVar -> true
      Local mbId lvl -> identOf mbId lvl /= fieldVar
      Abs _ _ -> not (exprMentionsVar fieldVar e)
      UncurriedAbs _ _ -> not (exprMentionsVar fieldVar e)
      UncurriedEffectAbs _ _ -> not (exprMentionsVar fieldVar e)
      LetRec _ _ _ -> not (exprMentionsVar fieldVar e)
      _ -> Array.all (checkFieldUses fieldVar) (exprChildren e)
    -- activeLookups: array of { keyExpr, fieldVar, sndAliases }
    pruneActive nm active =
      Array.mapMaybe (\lk ->
        if nm == lk.fieldVar || Set.member nm (freeVariables lk.keyExpr) then Nothing
        else Just (lk { sndAliases = Set.delete nm lk.sndAliases })
      ) active
    checkSndExpr active e =
      Array.any (\lk ->
        matchTupleField lk.fieldVar 1 e
          || case localVarName e of
               Just v -> Set.member v lk.sndAliases
               Nothing -> false
      ) active
    checkExpr curBound aliases active e@(NeutralExpr syn) = case syn of
      Typed _ inner -> checkExpr curBound aliases active inner
      Syn.TypeApp inner _ -> checkExpr curBound aliases active inner
      Let mbId lvl v b ->
        let nm = identOf mbId lvl
        in case inlineJoinThunk nm v b of
          Just inlined -> checkExpr curBound aliases active inlined
          Nothing ->
            let fusedMb = case stripCodegenWrappers v of
                  NeutralExpr (App lFn lArgs) ->
                    MapIntrinsics.matchMapIntrinsicCall currentMod localOrdKinds hasMapAdt true lFn (NonEmptyArray.toArray lArgs)
                  NeutralExpr (UncurriedApp lFn lArgs) ->
                    MapIntrinsics.matchMapIntrinsicCall currentMod localOrdKinds hasMapAdt true lFn lArgs
                  _ -> Nothing
            in case fusedMb of
              Just (MapLookup { keyKind: Just OrdInt, key, map: mp })
                | Just mpNm <- localVarName mp
                , Set.member mpNm aliases ->
                    let fieldVar = "__purust_mlookup_" <> nm
                    in case extractFusedPeekBranch nm fieldVar b of
                      Just br ->
                        let keyOk = checkExpr curBound aliases active key
                            nothingOk = checkExpr curBound aliases active br.nothingArm
                            fieldOk = checkFieldUses fieldVar br.justArm
                            justActive = Array.cons { keyExpr: key, fieldVar, sndAliases: Set.empty } (pruneActive fieldVar active)
                            justBound = Map.insert fieldVar Any curBound
                            justOk = checkExpr justBound (Set.delete fieldVar aliases) justActive br.justArm
                        in keyOk && nothingOk && fieldOk && justOk
                      Nothing -> false
              _ ->
                let vCall = case stripCodegenWrappers v of
                      NeutralExpr (App fn args) -> MapIntrinsics.matchMapIntrinsicCall currentMod localOrdKinds hasMapAdt true fn (NonEmptyArray.toArray args)
                      NeutralExpr (UncurriedApp fn args) -> MapIntrinsics.matchMapIntrinsicCall currentMod localOrdKinds hasMapAdt true fn args
                      _ -> Nothing
                in case vCall of
                  Just (MapInsert { keyKind: Just OrdInt, key, val: vIns, map: mp })
                    | Just mpNm <- localVarName mp
                    , Set.member mpNm aliases ->
                        checkInsert curBound aliases active key vIns
                          && let nextBound = Map.insert nm (inferTypeExpr currentMod aritiesMap globalClassFields curBound v) curBound
                                 nextAliases = Set.insert nm aliases
                             in checkExpr nextBound nextAliases (pruneActive nm active) b
                  Just (MapDelete { keyKind: Just OrdInt, map: mp })
                    | Just mpNm <- localVarName mp
                    , Set.member mpNm aliases -> false
                  _ ->
                    let vOk = checkExpr curBound aliases active v
                        nextBound = Map.insert nm (inferTypeExpr currentMod aritiesMap globalClassFields curBound v) curBound
                        nextAliases = case localVarName v of
                          Just src | Set.member src aliases -> Set.insert nm aliases
                          _ -> Set.delete nm aliases
                        nextActive0 = pruneActive nm active
                        nextActive = map (\lk ->
                          if matchTupleField lk.fieldVar 1 v then lk { sndAliases = Set.insert nm lk.sndAliases }
                          else lk
                        ) nextActive0
                    in vOk && checkExpr nextBound nextAliases nextActive b
      App fn args -> checkCall curBound aliases active fn (NonEmptyArray.toArray args)
      UncurriedApp fn args -> checkCall curBound aliases active fn args
      Branch pairs def ->
        Array.all (\(Pair c b) -> checkExpr curBound aliases active c && checkExpr curBound aliases active b) (NonEmptyArray.toArray pairs)
          && checkExpr curBound aliases active def
      Abs _ _ -> not (overlaps aliases (freeVariables e))
      UncurriedAbs _ _ -> not (overlaps aliases (freeVariables e))
      UncurriedEffectAbs _ _ -> not (overlaps aliases (freeVariables e))
      LetRec _ _ _ -> not (overlaps aliases (freeVariables e))
      _ -> Array.all (checkExpr curBound aliases active) (exprChildren e)
    checkInsert curBound aliases active key vIns =
      case matchTupleCtor vIns of
        Just (Tuple bExpr sExpr) ->
          let matchingLks = Array.filter (\lk -> sameKeyExpr key lk.keyExpr) active
              flagOk = case stripCodegenWrappers bExpr of
                NeutralExpr (Lit (LitBoolean _)) -> true
                _ -> unwrapType (inferTypeExpr currentMod aritiesMap globalClassFields curBound bExpr) == Boolean
          in not (Array.null matchingLks)
             && flagOk
             && checkSndExpr matchingLks sExpr
             && checkExpr curBound aliases active key
             && checkExpr curBound aliases active bExpr
        Nothing -> false
    checkCall curBound aliases active fn args =
      case MapIntrinsics.matchMapIntrinsicCall currentMod localOrdKinds hasMapAdt true fn args of
        Just (MapLookup { keyKind: Just OrdInt, map: mp })
          | Just mpNm <- localVarName mp, Set.member mpNm aliases -> false
        Just (MapDelete { keyKind: Just OrdInt, map: mp })
          | Just mpNm <- localVarName mp, Set.member mpNm aliases -> false
        Just (MapInsert { keyKind: Just OrdInt, key, val: vIns, map: mp })
          | Just mpNm <- localVarName mp, Set.member mpNm aliases ->
              checkInsert curBound aliases active key vIns
        _ -> checkExpr curBound aliases active fn && Array.all (checkExpr curBound aliases active) args
  in hasMapAdt && paramTyOk && checkExpr initBound (Set.singleton pSan) [] innerExpr

-- | Detect a non-escaping linear `Map Int v` / `Set Int` parameter of a
-- | tail-recursive local worker whose uses are exclusively key lookups/member
-- | tests/size queries and linear `insert`/`delete` updates fed back into the
-- | loop parameter (directly or through a scalarized `FoldArray` record).
analyzeLinearLoopMap
  :: ValueEnums
  -> String
  -> Map String KeyOrd
  -> Map String ExprType
  -> Map String (Array (Tuple String ExprType))
  -> Map String ExprType
  -> String
  -> Array (Tuple String ExprType)
  -> NeutralExpr
  -> Maybe { paramIdx :: Int, paramName :: String, kind :: LinearLoopMapKind, varName :: String }
analyzeLinearLoopMap valueEnums currentMod localOrdKinds aritiesMap globalClassFields innerBound fnName paramPairs innerExpr =
  let
    hasMapAdt = Map.member "Data_Map_Internal_Node" aritiesMap
      && Map.member "Data_Tuple_Tuple" aritiesMap
      && Map.member "Data_Maybe_Just" aritiesMap
      && (Map.member "Data_Ord_ordInt" aritiesMap || Map.member "Data_Ord_ordString" aritiesMap)
    mapPrefix = if currentMod == "Data_Map_Internal" then "crate::" else "Purs_Data_Map_Internal::"
    mapRustRepr = "std::rc::Rc<" <> mapPrefix <> "Map>"
    arity = Array.length paramPairs
    identOf mbId lvl = case mbId of
      Just (Ident nm) -> sanitizeIdent nm
      Nothing -> "lvl_" <> show (unwrap lvl)
    isUnitExpr e = case stripCodegenWrappers e of
      NeutralExpr (Var (Qualified (Just (ModuleName "Data.Unit")) (Ident "unit"))) -> true
      NeutralExpr (Var (Qualified Nothing (Ident "unit"))) | currentMod == "Data_Unit" -> true
      NeutralExpr PrimUndefined -> true
      _ -> false
    overlaps s1 s2 = not (Set.isEmpty (Set.intersection s1 s2))
    mergeKeyOrd Nothing x = Just x
    mergeKeyOrd x Nothing = Just x
    mergeKeyOrd (Just a) (Just b) = if a == b then Just (Just a) else Nothing
    mergeStM a b = map (\ko -> { sawLookup: a.sawLookup || b.sawLookup, sawUpdate: a.sawUpdate || b.sawUpdate, sawExitReturn: a.sawExitReturn || b.sawExitReturn, keyOrd: ko }) (mergeKeyOrd a.keyOrd b.keyOrd)
    foldStM initSt xs = Array.foldl (\acc r -> acc >>= \a -> mergeStM a r) (Just initSt) xs
    zeroSt = { sawLookup: false, sawUpdate: false, sawExitReturn: false, keyOrd: Nothing }

    -- Verify every occurrence of `fnName` in `innerExpr` is a saturated tail self-call.
    checkTailOnlyCalls isTail e@(NeutralExpr syn) =
      if not (Set.member fnName (freeVariables e)) then Just false
      else case syn of
        Typed _ inner -> checkTailOnlyCalls isTail inner
        Syn.TypeApp inner _ -> checkTailOnlyCalls isTail inner
        App fn args
          | localVarName fn == Just fnName ->
              if isTail && NonEmptyArray.length args == arity
                 && Array.all (\a -> not (Set.member fnName (freeVariables a))) (NonEmptyArray.toArray args)
              then Just true
              else Nothing
        UncurriedApp fn args
          | localVarName fn == Just fnName ->
              if isTail && Array.length args == arity
                 && Array.all (\a -> not (Set.member fnName (freeVariables a))) args
              then Just true
              else Nothing
        Branch pairs def -> do
          let pArr = NonEmptyArray.toArray pairs
          if Array.any (\(Pair c _) -> Set.member fnName (freeVariables c)) pArr then Nothing
          else do
            rs <- traverse (\(Pair _ b) -> checkTailOnlyCalls isTail b) pArr
            rd <- checkTailOnlyCalls isTail def
            pure (rd || Array.any identity rs)
        Let mbId lvl v b ->
          let nm = identOf mbId lvl
          in case inlineJoinThunk nm v b of
            Just inlined -> checkTailOnlyCalls isTail inlined
            Nothing ->
              if Set.member fnName (freeVariables v) then Nothing
              else if nm == fnName then Just false
              else checkTailOnlyCalls isTail b
        _ -> Nothing

    checkReadOnly aliases e@(NeutralExpr syn) =
      if not (overlaps aliases (freeVariables e)) then Just zeroSt
      else case syn of
        Typed _ inner -> checkReadOnly aliases inner
        Syn.TypeApp inner _ -> checkReadOnly aliases inner
        Local mbId lvl -> if Set.member (identOf mbId lvl) aliases then Nothing else Just zeroSt
        App fn args -> checkReadOnlyCall aliases fn (NonEmptyArray.toArray args)
        UncurriedApp fn args -> checkReadOnlyCall aliases fn args
        Branch pairs def -> do
          rs <- traverse (\(Pair c b) -> do
            rc <- checkReadOnly aliases c
            rb <- checkReadOnly aliases b
            mergeStM rc rb) (NonEmptyArray.toArray pairs)
          rd <- checkReadOnly aliases def
          foldStM rd rs
        Let mbId lvl v b -> do
          rv <- checkReadOnly aliases v
          let nm = identOf mbId lvl
          if Set.member nm aliases then pure rv
          else checkReadOnly aliases b >>= mergeStM rv
        Abs _ _ -> Nothing
        UncurriedAbs _ _ -> Nothing
        UncurriedEffectAbs _ _ -> Nothing
        LetRec _ _ _ -> Nothing
        _ -> do
          rs <- traverse (checkReadOnly aliases) (exprChildren e)
          foldStM zeroSt rs

    checkReadOnlyCall aliases fn args =
      case directCallName currentMod fn, args of
        Just fnNm, [ mp ]
          | (fnNm == "Data_Map_Internal_size" || fnNm == "Data_Set_size"
              || fnNm == "Data_Map_Internal_isEmpty" || fnNm == "Data_Set_isEmpty")
          , Just nm <- localVarName mp
          , Set.member nm aliases -> Just zeroSt
        _, _ -> case MapIntrinsics.matchMapIntrinsicCall currentMod localOrdKinds true true fn args of
          Just (MapMember { keyKind: Just ko, key, map: mp })
            | (ko == OrdInt || ko == OrdString), Just nm <- localVarName mp, Set.member nm aliases ->
                checkReadOnly aliases key >>= mergeStM (zeroSt { keyOrd = Just ko })
          Just (MapLookup { keyKind: Just ko, key, map: mp })
            | (ko == OrdInt || ko == OrdString), Just nm <- localVarName mp, Set.member nm aliases ->
                checkReadOnly aliases key >>= mergeStM (zeroSt { sawLookup = true, keyOrd = Just ko })
          _ ->
            if overlaps aliases (freeVariables fn) then Nothing
            else do
              rs <- traverse (checkReadOnly aliases) args
              foldStM zeroSt rs

    checkLinearUpdate aliases e =
      case localVarName e of
        Just nm | Set.member nm aliases -> Just zeroSt
        _ ->
          let fromCall fn args = case MapIntrinsics.matchMapIntrinsicCall currentMod localOrdKinds true true fn args of
                Just (MapInsert { keyKind: Just ko, key, val, map: mp })
                  | (ko == OrdInt || ko == OrdString), Just nm <- localVarName mp, Set.member nm aliases -> do
                      rk <- checkReadOnly aliases key
                      rv <- checkReadOnly aliases val
                      rkv <- mergeStM rk rv
                      mergeStM rkv { sawLookup: not (isUnitExpr val), sawUpdate: true, sawExitReturn: false, keyOrd: Just ko }
                Just (MapDelete { keyKind: Just ko, key, map: mp })
                  | (ko == OrdInt || ko == OrdString), Just nm <- localVarName mp, Set.member nm aliases -> do
                      rk <- checkReadOnly aliases key
                      mergeStM rk { sawLookup: false, sawUpdate: true, sawExitReturn: false, keyOrd: Just ko }
                _ -> Nothing
          in case stripCodegenWrappers e of
            NeutralExpr (App fn args) -> fromCall fn (NonEmptyArray.toArray args)
            NeutralExpr (UncurriedApp fn args) -> fromCall fn args
            _ -> Nothing

    checkScalarFoldLet pIdx aliases letName val body =
      let foldMb = case stripCodegenWrappers val of
            NeutralExpr (App fFn fArgs) -> case arrayIntrinsicCall currentMod false fFn (NonEmptyArray.toArray fArgs) of
              Just (FoldArray r) | not r.isRight -> Just r
              _ -> Nothing
            NeutralExpr (UncurriedApp fFn fArgs) -> case arrayIntrinsicCall currentMod false fFn fArgs of
              Just (FoldArray r) | not r.isRight -> Just r
              _ -> Nothing
            _ -> Nothing
      in case foldMb of
        Just fSpec -> case extractFoldStep2 fSpec.fn, stripCodegenWrappers fSpec.init of
          Just (Tuple params stepBody), NeutralExpr (Lit (LitRecord initProps))
            | Array.length initProps >= 1 && Array.length initProps <= 8 ->
                let accParam = fromMaybe "_" (Array.index params 0)
                    elParam = fromMaybe "_" (Array.index params 1)
                    keys = Set.fromFoldable (map (\(Prop k _) -> k) initProps)
                    isAliasExpr v = case localVarName v of
                      Just nm -> Set.member nm aliases
                      Nothing -> false
                    aliasProps = Array.filter (\(Prop _ v) -> isAliasExpr v) initProps
                    otherProps = Array.filter (\(Prop _ v) -> not (isAliasExpr v)) initProps
                    onlyReadsRecProps e@(NeutralExpr syn') = case syn' of
                      Typed _ inner -> onlyReadsRecProps inner
                      Syn.TypeApp inner _ -> onlyReadsRecProps inner
                      Accessor base (GetProp k) | localVarName base == Just letName -> Set.member k keys
                      Local mbId' lvl' -> identOf mbId' lvl' /= letName
                      Let mbId' lvl' v b -> onlyReadsRecProps v && (identOf mbId' lvl' == letName || onlyReadsRecProps b)
                      EffectBind mbId' lvl' v b -> onlyReadsRecProps v && (identOf mbId' lvl' == letName || onlyReadsRecProps b)
                      Abs ps b -> Array.any (\(Tuple m l) -> identOf m l == letName) (NonEmptyArray.toArray ps) || onlyReadsRecProps b
                      UncurriedAbs ps b -> Array.any (\(Tuple m l) -> identOf m l == letName) ps || onlyReadsRecProps b
                      UncurriedEffectAbs ps b -> Array.any (\(Tuple m l) -> identOf m l == letName) ps || onlyReadsRecProps b
                      LetRec _ bs b -> Array.any (\(Tuple (Ident n) _) -> sanitizeIdent n == letName) (NonEmptyArray.toArray bs) || (Array.all (\(Tuple _ v) -> onlyReadsRecProps v) (NonEmptyArray.toArray bs) && onlyReadsRecProps b)
                      _ -> Array.all onlyReadsRecProps (exprChildren e)
                in case aliasProps of
                  [ Prop aliasKey _ ]
                    | accParam /= "_"
                    , not (overlaps aliases (freeVariables stepBody))
                    , not (overlaps aliases (freeVariables body))
                    , Set.member letName (freeVariables body)
                    , onlyReadsRecProps body -> do
                        rArr <- checkReadOnly aliases fSpec.arr
                        rOthers <- traverse (\(Prop _ pv) -> checkReadOnly aliases pv) otherProps
                        let fieldVar = "__fl_r_" <> letName <> "_" <> sanitizeIdent aliasKey
                            replaceProp targetVar e@(NeutralExpr syn') = case syn' of
                              Typed ty inner -> case stripCodegenWrappers inner of
                                NeutralExpr (Accessor base (GetProp k))
                                  | localVarName base == Just targetVar && k == aliasKey ->
                                      NeutralExpr (Typed ty (NeutralExpr (Local (Just (Ident fieldVar)) (Level (-925)))))
                                _ -> NeutralExpr (Typed ty (replaceProp targetVar inner))
                              Syn.TypeApp inner t -> NeutralExpr (Syn.TypeApp (replaceProp targetVar inner) t)
                              Accessor base (GetProp k)
                                | localVarName base == Just targetVar && k == aliasKey ->
                                    NeutralExpr (Local (Just (Ident fieldVar)) (Level (-925)))
                              App f as -> NeutralExpr (App (replaceProp targetVar f) (map (replaceProp targetVar) as))
                              UncurriedApp f as -> NeutralExpr (UncurriedApp (replaceProp targetVar f) (map (replaceProp targetVar) as))
                              PrimOp (Op1 op a) -> NeutralExpr (PrimOp (Op1 op (replaceProp targetVar a)))
                              PrimOp (Op2 op a b) -> NeutralExpr (PrimOp (Op2 op (replaceProp targetVar a) (replaceProp targetVar b)))
                              Branch ps d -> NeutralExpr (Branch (map (\(Pair c b) -> Pair (replaceProp targetVar c) (replaceProp targetVar b)) ps) (replaceProp targetVar d))
                              Let lId lLvl lV lB ->
                                if identOf lId lLvl == targetVar then NeutralExpr (Let lId lLvl (replaceProp targetVar lV) lB)
                                else NeutralExpr (Let lId lLvl (replaceProp targetVar lV) (replaceProp targetVar lB))
                              Lit (LitRecord ps) -> NeutralExpr (Lit (LitRecord (map (\(Prop k v) -> Prop k (replaceProp targetVar v)) ps)))
                              Lit (LitArray xs) -> NeutralExpr (Lit (LitArray (map (replaceProp targetVar) xs)))
                              Accessor base acc -> NeutralExpr (Accessor (replaceProp targetVar base) acc)
                              Update base ps -> NeutralExpr (Update (replaceProp targetVar base) (map (\(Prop k v) -> Prop k (replaceProp targetVar v)) ps))
                              CtorSaturated q ct tn cn fs -> NeutralExpr (CtorSaturated q ct tn cn (map (\(Tuple k v) -> Tuple k (replaceProp targetVar v)) fs))
                              _ -> e
                            stepAliases = Set.singleton fieldVar
                            matchNestedFold curAcc e = case stripCodegenWrappers e of
                              NeutralExpr (App fFn fArgs) -> case arrayIntrinsicCall currentMod false fFn (NonEmptyArray.toArray fArgs) of
                                Just (FoldArray r) | not r.isRight, localVarName r.init == Just curAcc -> Just r
                                _ -> Nothing
                              NeutralExpr (UncurriedApp fFn fArgs) -> case arrayIntrinsicCall currentMod false fFn fArgs of
                                Just (FoldArray r) | not r.isRight, localVarName r.init == Just curAcc -> Just r
                                _ -> Nothing
                              _ -> Nothing
                            checkStepLeaf e = checkStepLeafFor accParam e
                            checkStepLeafFor curAcc e = case matchNestedFold curAcc e of
                              Just inF -> case extractFoldStep2 inF.fn of
                                Just (Tuple inPs inBody)
                                  | Just inAcc <- Array.index inPs 0
                                  , Just inEl <- Array.index inPs 1
                                  , inAcc /= "_"
                                  , inAcc /= fieldVar
                                  , inEl /= fieldVar
                                  , not (Set.member fieldVar (freeVariables inBody)) -> do
                                      rInArr <- checkReadOnly stepAliases (replaceProp curAcc inF.arr)
                                      rInBody <- checkStepLeafFor inAcc inBody
                                      mergeStM rInArr rInBody
                                _ -> Nothing
                              Nothing -> case stripCodegenWrappers e of
                                NeutralExpr (Local _ _) | localVarName e == Just curAcc -> Just zeroSt
                                NeutralExpr (Lit (LitRecord outProps))
                                  | Array.length outProps == Array.length initProps
                                  , Array.all (\(Prop k _) -> Set.member k keys) outProps -> do
                                      rs <- traverse (\(Prop k v) ->
                                        let v' = replaceProp curAcc v
                                        in if k == aliasKey then checkLinearUpdate stepAliases v'
                                           else checkReadOnly stepAliases v'
                                      ) outProps
                                      foldStM zeroSt rs
                                NeutralExpr (Update base outProps)
                                  | localVarName base == Just curAcc
                                  , Array.all (\(Prop k _) -> Set.member k keys) outProps -> do
                                      rs <- traverse (\(Prop k v) ->
                                        let v' = replaceProp curAcc v
                                        in if k == aliasKey then checkLinearUpdate stepAliases v'
                                           else checkReadOnly stepAliases v'
                                      ) outProps
                                      foldStM zeroSt rs
                                NeutralExpr (Branch ps d) -> do
                                  rs <- traverse (\(Pair c b) -> do
                                    rc <- checkReadOnly stepAliases (replaceProp curAcc c)
                                    rb <- checkStepLeafFor curAcc b
                                    mergeStM rc rb) (NonEmptyArray.toArray ps)
                                  rd <- checkStepLeafFor curAcc d
                                  foldStM rd rs
                                NeutralExpr (Let lId lLvl lV lB)
                                  | identOf lId lLvl /= curAcc -> do
                                      rv <- checkReadOnly stepAliases (replaceProp curAcc lV)
                                      rb <- checkStepLeafFor curAcc lB
                                      mergeStM rv rb
                                _ -> Nothing
                        if elParam == fieldVar || Set.member fieldVar (freeVariables stepBody) || Set.member fieldVar (freeVariables body)
                        then Nothing
                        else do
                          rStep <- checkStepLeaf stepBody
                          rCont <- checkTail pIdx stepAliases (replaceProp letName body)
                          r1 <- mergeStM rArr rStep
                          r2 <- mergeStM r1 rCont
                          foldStM r2 rOthers
                  _ -> Nothing
          _, _ -> Nothing
        Nothing -> Nothing

    checkTail pIdx aliases e@(NeutralExpr syn) = case syn of
      Typed _ inner -> checkTail pIdx aliases inner
      Syn.TypeApp inner _ -> checkTail pIdx aliases inner
      Branch pairs def -> do
        rs <- traverse (\(Pair c b) -> do
          rc <- checkReadOnly aliases c
          rb <- checkTail pIdx aliases b
          mergeStM rc rb) (NonEmptyArray.toArray pairs)
        rd <- checkTail pIdx aliases def
        foldStM rd rs
      App fn args
        | localVarName fn == Just fnName && NonEmptyArray.length args == arity -> do
            rs <- traverse (\(Tuple idx a) -> if idx == pIdx then checkLinearUpdate aliases a else checkReadOnly aliases a)
              (Array.mapWithIndex Tuple (NonEmptyArray.toArray args))
            foldStM zeroSt rs
      UncurriedApp fn args
        | localVarName fn == Just fnName && Array.length args == arity -> do
            rs <- traverse (\(Tuple idx a) -> if idx == pIdx then checkLinearUpdate aliases a else checkReadOnly aliases a)
              (Array.mapWithIndex Tuple args)
            foldStM zeroSt rs
      Let mbId lvl v b ->
        let nm = identOf mbId lvl
        in case inlineJoinThunk nm v b of
          Just inlined -> checkTail pIdx aliases inlined
          Nothing -> case checkScalarFoldLet pIdx aliases nm v b of
            Just r -> Just r
            Nothing -> case checkLinearUpdate aliases v of
              Just rv | rv.sawUpdate && not (overlaps aliases (freeVariables b)) ->
                checkTail pIdx (Set.singleton nm) b >>= mergeStM rv
              _ -> do
                rv <- checkReadOnly aliases v
                if Set.member nm aliases then pure rv
                else checkTail pIdx aliases b >>= mergeStM rv
      _ -> case localVarName e of
        Just nm | Set.member nm aliases -> Just (zeroSt { sawExitReturn = true })
        _ -> checkReadOnly aliases e

  in if not hasMapAdt || checkTailOnlyCalls true innerExpr /= Just true then Nothing
     else Array.findMap (\(Tuple i (Tuple pRaw pTy)) ->
       let pSan = sanitizeIdent pRaw
           repr = codegenExprTypeWithValueEnums valueEnums currentMod false pTy
       in if pSan /= "_" && repr == mapRustRepr then
            case checkTail i (Set.singleton pSan) innerExpr of
              Just st | st.sawUpdate && st.keyOrd == Just OrdString ->
                Just
                  { paramIdx: i
                  , paramName: pSan
                  , kind: LinearStringMap
                  , varName: "__lm_" <> pSan
                  }
              Just st | st.sawUpdate && not st.sawExitReturn && st.keyOrd /= Just OrdString ->
                let isFlagOnly = st.sawLookup && isFlagOnlyIntTupleMap currentMod localOrdKinds aritiesMap globalClassFields innerBound pSan innerExpr
                    kind = if isFlagOnly then LinearIntFlagMap else if st.sawLookup then LinearIntMap else LinearIntSet
                in Just
                  { paramIdx: i
                  , paramName: pSan
                  , kind
                  , varName: "__lm_" <> pSan
                  }
              _ -> Nothing
          else Nothing
     ) (Array.mapWithIndex Tuple paramPairs)

-- | Detect read-only captured `Map Int v` or `Map String v` values in a
-- | tail-recursive local worker that are only queried via `lookup` / `member`
-- | (or passed to a same-module `roStrMapFns` helper), hoisting a dense/hash
-- | borrowed table once before the loop.
analyzeRoDenseIntMaps
  :: ValueEnums
  -> String
  -> Map String KeyOrd
  -> Map String { paramIdx :: Int }
  -> Map String ExprType
  -> String
  -> Array (Tuple String ExprType)
  -> NeutralExpr
  -> Array { paramName :: String, kind :: LinearLoopMapKind, varName :: String }
analyzeRoDenseIntMaps valueEnums currentMod localOrdKinds roStrMapFns aritiesMap fnName capPairs innerExpr =
  let
    hasMapAdt = Map.member "Data_Map_Internal_Node" aritiesMap
      && Map.member "Data_Tuple_Tuple" aritiesMap
      && Map.member "Data_Maybe_Just" aritiesMap
      && (Map.member "Data_Ord_ordInt" aritiesMap || Map.member "Data_Ord_ordString" aritiesMap)
    mapPrefix = if currentMod == "Data_Map_Internal" then "crate::" else "Purs_Data_Map_Internal::"
    mapRustRepr = "std::rc::Rc<" <> mapPrefix <> "Map>"
    identOf mbId lvl = case mbId of
      Just (Ident nm) -> sanitizeIdent nm
      Nothing -> "lvl_" <> show (unwrap lvl)
    hasSelfLoop e@(NeutralExpr syn) =
      if not (Set.member fnName (freeVariables e)) then false
      else case syn of
        Typed _ inner -> hasSelfLoop inner
        Syn.TypeApp inner _ -> hasSelfLoop inner
        App fn _ | localVarName fn == Just fnName -> true
        UncurriedApp fn _ | localVarName fn == Just fnName -> true
        Branch pairs def ->
          Array.any (\(Pair _ b) -> hasSelfLoop b) (NonEmptyArray.toArray pairs) || hasSelfLoop def
        Let mbId lvl v b ->
          let nm = identOf mbId lvl
          in case inlineJoinThunk nm v b of
            Just inlined -> hasSelfLoop inlined
            Nothing -> if nm == fnName then false else hasSelfLoop b
        _ -> false
    checkRo isStr cSan e@(NeutralExpr syn) =
      if not (Set.member cSan (freeVariables e)) then Just false
      else case syn of
        Typed _ inner -> checkRo isStr cSan inner
        Syn.TypeApp inner _ -> checkRo isStr cSan inner
        Local mbId lvl -> if identOf mbId lvl == cSan then Nothing else Just false
        App fn args -> checkRoCall isStr cSan fn (NonEmptyArray.toArray args)
        UncurriedApp fn args -> checkRoCall isStr cSan fn args
        Branch pairs def -> do
          rs <- traverse (\(Pair c b) -> (||) <$> checkRo isStr cSan c <*> checkRo isStr cSan b) (NonEmptyArray.toArray pairs)
          rd <- checkRo isStr cSan def
          pure (rd || Array.any identity rs)
        Let mbId lvl v b -> do
          rv <- checkRo isStr cSan v
          let nm = identOf mbId lvl
          if nm == cSan then pure rv
          else (rv || _) <$> checkRo isStr cSan b
        Abs _ _ -> Nothing
        UncurriedAbs _ _ -> Nothing
        UncurriedEffectAbs _ _ -> Nothing
        LetRec _ _ _ -> Nothing
        _ -> do
          rs <- traverse (checkRo isStr cSan) (exprChildren e)
          pure (Array.any identity rs)
    checkRoCall isStr cSan fn args =
      let wantOrd = if isStr then OrdString else OrdInt
          checkFusedFn arE fE = do
            ra <- checkRo isStr cSan arE
            case extractDirectAbsParams 1 fE of
              Just (Tuple ps b) -> if Array.elem cSan ps then pure ra else (ra || _) <$> checkRo isStr cSan b
              Nothing -> Nothing
      in case MapIntrinsics.matchMapIntrinsicCall currentMod localOrdKinds true true fn args of
        Just (MapLookup { keyKind: Just ko, key, map: mp })
          | ko == wantOrd && localVarName mp == Just cSan -> map (const true) (checkRo isStr cSan key)
        Just (MapMember { keyKind: Just ko, key, map: mp })
          | ko == wantOrd && localVarName mp == Just cSan -> map (const true) (checkRo isStr cSan key)
        _ -> case arrayIntrinsicCall currentMod false fn args of
          Just (MapArray { fn: fE, arr: arE }) -> checkFusedFn arE fE
          Just (FilterArray { pred: fE, arr: arE }) -> checkFusedFn arE fE
          Just (MapMaybeArray { fn: fE, arr: arE }) -> checkFusedFn arE fE
          Just (ArrayBindArray { fn: fE, arr: arE }) -> checkFusedFn arE fE
          Just (FoldArray { isRight: false, fn: fE, init: iE, arr: arE }) -> do
            ra <- checkRo isStr cSan arE
            ri <- checkRo isStr cSan iE
            case extractFoldStep2 fE of
              Just (Tuple ps b) -> if Array.elem cSan ps then pure (ra || ri) else (\rb -> ra || ri || rb) <$> checkRo isStr cSan b
              Nothing -> Nothing
          _ -> case isStr, directCallName currentMod fn >>= \fNm -> Map.lookup fNm roStrMapFns of
            true, Just ro
              | Just mapArg <- Array.index args ro.paramIdx
              , localVarName mapArg == Just cSan -> do
                  rs <- traverse (\(Tuple idx a) -> if idx == ro.paramIdx then Just true else checkRo isStr cSan a) (Array.mapWithIndex Tuple args)
                  pure (Array.any identity rs)
            _, _ ->
              if Set.member cSan (freeVariables fn) then Nothing
              else do
                rs <- traverse (checkRo isStr cSan) args
                pure (Array.any identity rs)
  in if not hasMapAdt || not (hasSelfLoop innerExpr) then []
     else Array.mapMaybe (\(Tuple cRaw cTy) ->
       let cSan = sanitizeIdent cRaw
           repr = codegenExprTypeWithValueEnums valueEnums currentMod false cTy
       in if cSan /= "_" && repr == mapRustRepr then
            if checkRo false cSan innerExpr == Just true then
              Just { paramName: cSan, kind: LinearRoDenseIntMap, varName: "__ro_" <> cSan }
            else if checkRo true cSan innerExpr == Just true then
              Just { paramName: cSan, kind: LinearRoStrHashMap, varName: "__ro_" <> cSan }
            else Nothing
          else Nothing
     ) capPairs

computeRoStrMapFns
  :: forall r
   . ValueEnums
  -> String
  -> Map String KeyOrd
  -> Map String ExprType
  -> Array { recursive :: Boolean, bindings :: Array (Tuple Ident NeutralExpr) | r }
  -> Map String { paramIdx :: Int }
computeRoStrMapFns valueEnums modNameStr localOrdKinds aritiesMap groups =
  let
    hasMapAdt = Map.member "Data_Map_Internal_Node" aritiesMap
      && Map.member "Data_Tuple_Tuple" aritiesMap
      && Map.member "Data_Maybe_Just" aritiesMap
      && Map.member "Data_Ord_ordString" aritiesMap
    mapPrefix = if modNameStr == "Data_Map_Internal" then "crate::" else "Purs_Data_Map_Internal::"
    mapRustRepr = "std::rc::Rc<" <> mapPrefix <> "Map>"
    identOf mbId lvl = case mbId of
      Just (Ident nm) -> sanitizeIdent nm
      Nothing -> "lvl_" <> show (unwrap lvl)
    checkRoStr pSan e@(NeutralExpr syn) =
      if not (Set.member pSan (freeVariables e)) then Just false
      else case syn of
        Typed _ inner -> checkRoStr pSan inner
        Syn.TypeApp inner _ -> checkRoStr pSan inner
        Local mbId lvl -> if identOf mbId lvl == pSan then Nothing else Just false
        App fn args -> checkCall pSan fn (NonEmptyArray.toArray args)
        UncurriedApp fn args -> checkCall pSan fn args
        Branch pairs def -> do
          rs <- traverse (\(Pair c b) -> (||) <$> checkRoStr pSan c <*> checkRoStr pSan b) (NonEmptyArray.toArray pairs)
          rd <- checkRoStr pSan def
          pure (rd || Array.any identity rs)
        Let mbId lvl v b -> do
          rv <- checkRoStr pSan v
          let nm = identOf mbId lvl
          if nm == pSan then pure rv
          else (rv || _) <$> checkRoStr pSan b
        Abs _ _ -> Nothing
        UncurriedAbs _ _ -> Nothing
        UncurriedEffectAbs _ _ -> Nothing
        LetRec _ _ _ -> Nothing
        _ -> do
          rs <- traverse (checkRoStr pSan) (exprChildren e)
          pure (Array.any identity rs)
    checkCall pSan fn args =
      let checkFused arE fE = do
            ra <- checkRoStr pSan arE
            case extractDirectAbsParams 1 fE of
              Just (Tuple ps b) -> if Array.elem pSan ps then pure ra else (ra || _) <$> checkRoStr pSan b
              Nothing -> Nothing
      in case MapIntrinsics.matchMapIntrinsicCall modNameStr localOrdKinds true true fn args of
        Just (MapLookup { keyKind: Just OrdString, key, map: mp })
          | localVarName mp == Just pSan -> map (const true) (checkRoStr pSan key)
        Just (MapMember { keyKind: Just OrdString, key, map: mp })
          | localVarName mp == Just pSan -> map (const true) (checkRoStr pSan key)
        _ -> case arrayIntrinsicCall modNameStr false fn args of
          Just (MapArray { fn: fE, arr: arE }) -> checkFused arE fE
          Just (FilterArray { pred: fE, arr: arE }) -> checkFused arE fE
          Just (MapMaybeArray { fn: fE, arr: arE }) -> checkFused arE fE
          Just (ArrayBindArray { fn: fE, arr: arE }) -> checkFused arE fE
          Just (FoldArray { isRight: false, fn: fE, init: iE, arr: arE }) -> do
            ra <- checkRoStr pSan arE
            ri <- checkRoStr pSan iE
            case extractFoldStep2 fE of
              Just (Tuple ps b) -> if Array.elem pSan ps then pure (ra || ri) else (\rb -> ra || ri || rb) <$> checkRoStr pSan b
              Nothing -> Nothing
          _ ->
            if Set.member pSan (freeVariables fn) then Nothing
            else do
              rs <- traverse (checkRoStr pSan) args
              pure (Array.any identity rs)
  in if not hasMapAdt || modNameStr == "Data_Map_Internal" then Map.empty
     else Map.fromFoldable $ Array.concatMap (\g ->
       if g.recursive then []
       else Array.mapMaybe (\(Tuple (Ident rawNm) expr) ->
         let identName = modNameStr <> "_" <> sanitizeIdent rawNm
             fnTy = fromMaybe Any (Map.lookup identName aritiesMap)
             argTypes = extractAllArgTypes fnTy
             innerExpr = case expr of
               NeutralExpr (Typed _ inner) -> inner
               _ -> expr
         in if rawNm == "main" || Array.null argTypes then Nothing
            else case extractAbsParams (Array.length argTypes) innerExpr of
              Just (Tuple params body) ->
                let deduped = dedupArgs params
                in Array.findMap (\(Tuple i (Tuple pRaw ty)) ->
                  let pSan = sanitizeIdent pRaw
                      repr = codegenExprTypeWithValueEnums valueEnums modNameStr false ty
                  in if pSan /= "_" && repr == mapRustRepr && checkRoStr pSan body == Just true
                     then Just (Tuple identName { paramIdx: i })
                     else Nothing
                ) (Array.mapWithIndex Tuple (Array.zip deduped argTypes))
              Nothing -> Nothing
       ) g.bindings
     ) groups
