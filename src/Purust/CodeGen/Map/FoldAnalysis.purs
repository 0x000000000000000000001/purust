-- | Map alter-option extraction, fold-step inlining, linear string-map checks, and tuple-map batch pattern matching.
module Purust.CodeGen.Map.FoldAnalysis
  ( extractMapAlterOpt
  , computeLocalFoldStepFns
  , freshenInlinedExpr
  , inlineFoldStepFn
  , inlineFoldStepFnWithLimit
  , inlineRecHelperCall
  , isLinearStringMapReadOnly
  , unrollLinearStringMapChain
  , isLinearStringMapBody
  , isLinearStringMapRecField
  , isMapEmptyExpr
  , extractInOrderMapFoldLetRec
  , matchTupleMapBatchStep
  , matchTupleMapBatchPipelineFrom
  , matchTupleMapBatchPipeline
  , extractMapKeysOrValsExpr
  , matchStrMapUnionFold
  , matchInlinedMapSizeOrEmptyBranch
  ) where

import Prelude
import Control.Alternative (guard)
import PureScript.Backend.Optimizer.Syntax (BackendSyntax(..), BackendAccessor(..), BackendOperator(..), BackendOperator1(..), Pair(..), Level(..))
import PureScript.Backend.Optimizer.Syntax as Syn
import PureScript.Backend.Optimizer.Convert (BackendBindingGroup)
import PureScript.Backend.Optimizer.Semantics (NeutralExpr(..))
import Purust.MapIntrinsics (KeyOrd(..), MapCall(..))
import Purust.MapIntrinsics as MapIntrinsics
import PureScript.Backend.Optimizer.CoreFn (ExprType, Ident(..), Literal(..), ModuleName(..), Prop(..), ProperName(..), Qualified(..))
import Data.Array as Array
import Data.Array.NonEmpty as NonEmptyArray
import Data.Traversable (traverse)
import Data.Newtype (unwrap)
import Data.Tuple (Tuple(..))
import Data.Set as Set
import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (Maybe(..), isJust, isNothing)
import Purust.CodeGen.Types (ArrayIntrinsic(..), LinearStrMapOp(..), TupleMapBatchPipeline, TupleMapBatchStep(..))
import Purust.CodeGen.TypeRepr (arrayIntrinsicCall, directCallName, exprChildren, exprMentionsVar, extractAbsParams, extractAllArgTypes, extractDirectAbsParams, extractFoldStep2, freeVariables, localVarName, sanitizeIdent, stripCodegenWrappers)
import Purust.CodeGen.Ir.Core (exprSizeWithin)
import Purust.CodeGen.Ir.Analysis (extractFusedPeekBranch)

isMapEmptyExpr :: String -> NeutralExpr -> Boolean
isMapEmptyExpr currentMod e = case stripCodegenWrappers e of
  NeutralExpr (Var (Qualified mbM (Ident "empty"))) ->
    mbM == Just (ModuleName "Data.Map.Internal") || (isNothing mbM && currentMod == "Data_Map_Internal")
  NeutralExpr (CtorSaturated (Qualified mbM _) _ (ProperName "Map") (Ident "Leaf") []) ->
    mbM == Just (ModuleName "Data.Map.Internal") || (isNothing mbM && currentMod == "Data_Map_Internal")
  _ -> false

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

-- | Collect non-recursive same-module functions (arity 1..4) suitable for
-- | inlining into `FoldArray` steps and scalarized record fold leaves.
computeLocalFoldStepFns
  :: String
  -> Map.Map String ExprType
  -> Array (BackendBindingGroup Ident NeutralExpr)
  -> Map.Map String { params :: Array String, argTypes :: Array ExprType, body :: NeutralExpr }
computeLocalFoldStepFns modNameStr aritiesMap groups =
  let
    extractOne g =
      if g.recursive then []
      else Array.mapMaybe (\(Tuple (Ident rawNm) expr) ->
        let identName = modNameStr <> "_" <> sanitizeIdent rawNm
        in case Map.lookup identName aritiesMap of
          Nothing -> Nothing
          Just fnTy ->
            let argTypes = extractAllArgTypes fnTy
                arity = Array.length argTypes
            in if rawNm == "main" || arity < 1 || arity > 4 || not (exprSizeWithin 1200 expr) then Nothing
               else case extractAbsParams arity expr of
                 Just (Tuple params body) ->
                   let san = map sanitizeIdent params
                       distinct = Array.length (Array.nub san) == arity
                   in if distinct && Array.all (\p -> p /= "_") san then
                        Just (Tuple identName { params: san, argTypes, body })
                      else Nothing
                 Nothing -> Nothing
      ) g.bindings
  in Map.fromFoldable (Array.concatMap extractOne groups)

freshenInlinedExpr :: String -> Map.Map String String -> NeutralExpr -> NeutralExpr
freshenInlinedExpr prefix initMap = freshen "0" initMap
  where
  identOf mbId lvl = case mbId of
    Just (Ident n) -> sanitizeIdent n
    Nothing -> "lvl_" <> show (unwrap lvl)
  freshen tag rmap e@(NeutralExpr syn) = case syn of
    Local mbId lvl ->
      let orig = identOf mbId lvl
      in case Map.lookup orig rmap of
        Just fresh -> NeutralExpr (Local (Just (Ident fresh)) (Level (-960)))
        Nothing -> e
    Let mbId lvl v b ->
      let orig = identOf mbId lvl
          fresh = prefix <> tag <> "_" <> orig
          v' = freshen (tag <> "v") rmap v
          b' = freshen (tag <> "b") (Map.insert orig fresh rmap) b
      in NeutralExpr (Let (Just (Ident fresh)) (Level (-960)) v' b')
    EffectBind mbId lvl v b ->
      let orig = identOf mbId lvl
          fresh = prefix <> tag <> "_" <> orig
          v' = freshen (tag <> "v") rmap v
          b' = freshen (tag <> "b") (Map.insert orig fresh rmap) b
      in NeutralExpr (EffectBind (Just (Ident fresh)) (Level (-960)) v' b')
    Abs ps b ->
      let psArr = NonEmptyArray.toArray ps
          ren = Array.mapWithIndex (\i (Tuple m l) ->
            let orig = identOf m l
                fresh = prefix <> tag <> "a" <> show i <> "_" <> orig
            in { orig, fresh }) psArr
          rmap' = Array.foldl (\acc r -> Map.insert r.orig r.fresh acc) rmap ren
          ps' = map (\r -> Tuple (Just (Ident r.fresh)) (Level (-960))) ren
      in case NonEmptyArray.fromArray ps' of
        Just ne -> NeutralExpr (Abs ne (freshen (tag <> "a") rmap' b))
        Nothing -> e
    UncurriedAbs ps b ->
      let ren = Array.mapWithIndex (\i (Tuple m l) ->
            let orig = identOf m l
                fresh = prefix <> tag <> "u" <> show i <> "_" <> orig
            in { orig, fresh }) ps
          rmap' = Array.foldl (\acc r -> Map.insert r.orig r.fresh acc) rmap ren
          ps' = map (\r -> Tuple (Just (Ident r.fresh)) (Level (-960))) ren
      in NeutralExpr (UncurriedAbs ps' (freshen (tag <> "u") rmap' b))
    UncurriedEffectAbs ps b ->
      let ren = Array.mapWithIndex (\i (Tuple m l) ->
            let orig = identOf m l
                fresh = prefix <> tag <> "e" <> show i <> "_" <> orig
            in { orig, fresh }) ps
          rmap' = Array.foldl (\acc r -> Map.insert r.orig r.fresh acc) rmap ren
          ps' = map (\r -> Tuple (Just (Ident r.fresh)) (Level (-960))) ren
      in NeutralExpr (UncurriedEffectAbs ps' (freshen (tag <> "e") rmap' b))
    LetRec lvl bs b ->
      let bsArr = NonEmptyArray.toArray bs
          ren = Array.mapWithIndex (\i (Tuple (Ident origRaw) _) ->
            let orig = sanitizeIdent origRaw
                fresh = prefix <> tag <> "lr" <> show i <> "_" <> orig
            in { orig, fresh }) bsArr
          rmap' = Array.foldl (\acc r -> Map.insert r.orig r.fresh acc) rmap ren
          bs' = Array.zipWith (\r (Tuple _ v) -> Tuple (Ident r.fresh) (freshen (tag <> "lv" <> r.orig) rmap' v)) ren bsArr
      in case NonEmptyArray.fromArray bs' of
        Just ne -> NeutralExpr (LetRec lvl ne (freshen (tag <> "lb") rmap' b))
        Nothing -> e
    Branch pairs def ->
      let pArr = NonEmptyArray.toArray pairs
          pArr' = Array.mapWithIndex (\i (Pair c b) -> Pair (freshen (tag <> "c" <> show i) rmap c) (freshen (tag <> "r" <> show i) rmap b)) pArr
      in case NonEmptyArray.fromArray pArr' of
        Just ne -> NeutralExpr (Branch ne (freshen (tag <> "d") rmap def))
        Nothing -> e
    _ -> NeutralExpr (map (freshen tag rmap) syn)

-- | Inline a same-module 2-arg function referenced directly as a `FoldArray` step,
-- | alpha-renaming parameters and all internal binders to prevent capture.
inlineFoldStepFnWithLimit
  :: Int
  -> String
  -> Map.Map String { params :: Array String, argTypes :: Array ExprType, body :: NeutralExpr }
  -> NeutralExpr
  -> Maybe (Tuple (Array String) NeutralExpr)
inlineFoldStepFnWithLimit maxNodes currentMod stepMap fExpr = do
  nm <- directCallName currentMod fExpr
  info <- Map.lookup nm stepMap
  guard (exprSizeWithin maxNodes info.body)
  case info.params of
    [ p0, p1 ] ->
      let initMap = Map.fromFoldable [ Tuple p0 "__fls_p0", Tuple p1 "__fls_p1" ]
      in Just (Tuple [ "__fls_p0", "__fls_p1" ] (freshenInlinedExpr "__fls_" initMap info.body))
    _ -> Nothing

inlineFoldStepFn
  :: String
  -> Map.Map String { params :: Array String, argTypes :: Array ExprType, body :: NeutralExpr }
  -> NeutralExpr
  -> Maybe (Tuple (Array String) NeutralExpr)
inlineFoldStepFn = inlineFoldStepFnWithLimit 220

-- | Inline a same-module non-recursive helper call in tail position of a
-- | scalarized fold record step when `curAcc` appears directly as one argument.
inlineRecHelperCall
  :: String
  -> Map.Map String { params :: Array String, argTypes :: Array ExprType, body :: NeutralExpr }
  -> String
  -> String
  -> NeutralExpr
  -> Maybe NeutralExpr
inlineRecHelperCall currentMod stepMap curAcc tag e = do
  Tuple fn args <- case stripCodegenWrappers e of
    NeutralExpr (App f as) -> Just (Tuple f (NonEmptyArray.toArray as))
    NeutralExpr (UncurriedApp f as) -> Just (Tuple f as)
    _ -> Nothing
  nm <- directCallName currentMod fn
  info <- Map.lookup nm stepMap
  guard (Array.length info.params == Array.length args && exprSizeWithin 640 info.body)
  let accIndices = Array.mapMaybe (\(Tuple i a) -> if localVarName a == Just curAcc then Just i else Nothing) (Array.mapWithIndex Tuple args)
  accIdx <- case accIndices of
    [ idx ] -> Just idx
    _ -> Nothing
  guard (Array.all (\(Tuple i a) -> i == accIdx || not (Set.member curAcc (freeVariables a))) (Array.mapWithIndex Tuple args))
  let prefix = "__flh_" <> tag <> "_"
      argBindings = Array.mapWithIndex (\i (Tuple p a) ->
        if i == accIdx then { orig: p, fresh: curAcc, val: Nothing }
        else { orig: p, fresh: prefix <> "a" <> show i <> "_" <> p, val: Just a }
      ) (Array.zip info.params args)
      initMap = Map.fromFoldable (map (\b -> Tuple b.orig b.fresh) argBindings)
      body' = freshenInlinedExpr prefix initMap info.body
      wrapped = Array.foldr (\b acc -> case b.val of
        Nothing -> acc
        Just v -> NeutralExpr (Let (Just (Ident b.fresh)) (Level (-965)) v acc)
      ) body' argBindings
  pure wrapped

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
            Just (MapDelete { keyKind: Just (OrdTuple OrdInt OrdString), key, map: mp }) ->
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
            Just (MapLookup { keyKind: Just (OrdTuple OrdInt OrdString), key, map: mp })
              | localVarName mp == Just accParam -> condReadsAccOnly key
            Just (MapMember { keyKind: Just (OrdTuple OrdInt OrdString), key, map: mp })
              | localVarName mp == Just accParam -> condReadsAccOnly key
            _ -> not (Set.member accParam (freeVariables cFn)) && Array.all condReadsAccOnly cArgs
      in case matchCall stepBody of
        Just (MapAlter { keyKind: Just (OrdTuple OrdInt OrdString), alterFn, key, map: mp })
          | localVarName mp == Just accParam
          , localVarName key == Just elParam
          , not (Set.member accParam (freeVariables alterFn))
          , not (Set.member elParam (freeVariables alterFn))
          , Just optInfo <- extractMapAlterOpt alterFn ->
              Just (BatchAlterTuple { accParam, elParam, arr, fieldVar: optInfo.fieldVar, someArm: optInfo.someArm, noneArm: optInfo.noneArm, stepBody })
        _ ->
          let peelCondLets lets e = case stripCodegenWrappers e of
                NeutralExpr (Let mbId lvl v b) ->
                  let lNm = case mbId of
                        Just (Ident n) -> sanitizeIdent n
                        Nothing -> "lvl_" <> show (unwrap lvl)
                  in if lNm /= accParam && lNm /= elParam && condReadsAccOnly v then
                       peelCondLets (Array.snoc lets { mbId, lvl, lNm, val: v }) b
                     else { lets, body: e }
                _ -> { lets, body: e }
              rewrapCond lets c = Array.foldr (\l acc -> NeutralExpr (Let l.mbId l.lvl l.val acc)) c lets
              peeled = peelCondLets [] stepBody
              letNames = Set.fromFoldable (map _.lNm peeled.lets)
              noLetUse e = Set.isEmpty (Set.intersection letNames (freeVariables e))
          in case stripCodegenWrappers peeled.body of
            NeutralExpr (Branch bs def) | [ Pair cond arm ] <- NonEmptyArray.toArray bs ->
              if isDeleteOf arm && localVarName def == Just accParam && condReadsAccOnly cond && noLetUse arm && noLetUse def then
                Just (BatchCondDeleteTuple { accParam, elParam, arr, cond: rewrapCond peeled.lets cond, deleteOnTrue: true, stepBody })
              else if isDeleteOf def && localVarName arm == Just accParam && condReadsAccOnly cond && noLetUse arm && noLetUse def then
                Just (BatchCondDeleteTuple { accParam, elParam, arr, cond: rewrapCond peeled.lets cond, deleteOnTrue: false, stepBody })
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
    NeutralExpr (App fn args) | [ mapArg ] <- NonEmptyArray.toArray args -> case stripCodegenWrappers fn of
      NeutralExpr (Var (Qualified (Just (ModuleName "Data.Set")) (Ident "toList"))) -> Just { mapExpr: mapArg, fieldIdx: 2 }
      NeutralExpr (Var (Qualified (Just (ModuleName "Data.Map.Internal")) (Ident "keys"))) -> Just { mapExpr: mapArg, fieldIdx: 2 }
      NeutralExpr (Var (Qualified (Just (ModuleName "Data.Map.Internal")) (Ident "values"))) -> Just { mapExpr: mapArg, fieldIdx: 3 }
      _ -> Nothing
    NeutralExpr (UncurriedApp fn [ mapArg ]) -> case stripCodegenWrappers fn of
      NeutralExpr (Var (Qualified (Just (ModuleName "Data.Set")) (Ident "toList"))) -> Just { mapExpr: mapArg, fieldIdx: 2 }
      NeutralExpr (Var (Qualified (Just (ModuleName "Data.Map.Internal")) (Ident "keys"))) -> Just { mapExpr: mapArg, fieldIdx: 2 }
      NeutralExpr (Var (Qualified (Just (ModuleName "Data.Map.Internal")) (Ident "values"))) -> Just { mapExpr: mapArg, fieldIdx: 3 }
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
