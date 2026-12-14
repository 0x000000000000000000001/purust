-- | Read-only dense Int-map and string-map function analysis.
module Purust.CodeGen.Map.RoAnalysis
  ( analyzeRoDenseIntMaps
  , computeRoStrMapFns
  ) where

import Prelude
import PureScript.Backend.Optimizer.Syntax (BackendSyntax(..), Pair(..))
import PureScript.Backend.Optimizer.Syntax as Syn
import PureScript.Backend.Optimizer.Semantics (NeutralExpr(..))
import Purust.DataLayout (ValueEnums)
import Purust.MapIntrinsics (KeyOrd(..), MapCall(..))
import Purust.MapIntrinsics as MapIntrinsics
import PureScript.Backend.Optimizer.CoreFn (ExprType(..), Ident(..))
import Data.Array as Array
import Data.Array.NonEmpty as NonEmptyArray
import Data.Traversable (traverse)
import Data.Newtype (unwrap)
import Data.Tuple (Tuple(..))
import Data.Set as Set
import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe)
import Purust.CodeGen.Types (ArrayIntrinsic(..), LinearLoopMapKind(..))
import Purust.CodeGen.TypeRepr (arrayIntrinsicCall, codegenExprTypeWithValueEnums, directCallName, exprChildren, extractAbsParams, extractAllArgTypes, extractDirectAbsParams, extractFoldStep2, freeVariables, inlineJoinThunk, localVarName, sanitizeIdent, stripCodegenWrappers)
import Purust.CodeGen.Ir.Core (dedupArgs)

analyzeRoDenseIntMaps
  :: ValueEnums
  -> String
  -> Map String KeyOrd
  -> Map String { paramIdx :: Int, arity :: Int }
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
              | Array.length args == ro.arity
              , Just mapArg <- Array.index args ro.paramIdx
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
  -> Map String { paramIdx :: Int, arity :: Int }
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
    peelLetRecAbs :: NeutralExpr -> Tuple (Array String) NeutralExpr
    peelLetRecAbs = go []
      where
      go acc e = case stripCodegenWrappers e of
        NeutralExpr (Abs ps b) ->
          go (acc <> map (\(Tuple mbId lvl) -> identOf mbId lvl) (NonEmptyArray.toArray ps)) b
        NeutralExpr (UncurriedAbs ps b) ->
          go (acc <> map (\(Tuple mbId lvl) -> identOf mbId lvl) ps) b
        other -> Tuple acc other
    directOnly :: String -> Int -> NeutralExpr -> Boolean
    directOnly fnSan ar e@(NeutralExpr syn) =
      if not (Set.member fnSan (freeVariables e)) then true
      else case syn of
        Typed _ inner -> directOnly fnSan ar inner
        Syn.TypeApp inner _ -> directOnly fnSan ar inner
        Local mbId lvl -> identOf mbId lvl /= fnSan
        App fn args ->
          if localVarName fn == Just fnSan then
            NonEmptyArray.length args == ar && Array.all (directOnly fnSan ar) (NonEmptyArray.toArray args)
          else directOnly fnSan ar fn && Array.all (directOnly fnSan ar) (NonEmptyArray.toArray args)
        UncurriedApp fn args ->
          if localVarName fn == Just fnSan then
            Array.length args == ar && Array.all (directOnly fnSan ar) args
          else directOnly fnSan ar fn && Array.all (directOnly fnSan ar) args
        Let mbId lvl v b ->
          directOnly fnSan ar v && (identOf mbId lvl == fnSan || directOnly fnSan ar b)
        _ -> Array.all (directOnly fnSan ar) (exprChildren e)
    isDirectCallTo fnSan ar e = case stripCodegenWrappers e of
      NeutralExpr (App fn args) ->
        localVarName fn == Just fnSan && NonEmptyArray.length args == ar
          && Array.all (\a -> not (Set.member fnSan (freeVariables a))) (NonEmptyArray.toArray args)
      NeutralExpr (UncurriedApp fn args) ->
        localVarName fn == Just fnSan && Array.length args == ar
          && Array.all (\a -> not (Set.member fnSan (freeVariables a))) args
      _ -> false
    isDirectLetRecBody fnSan ar b = isDirectCallTo fnSan ar b || case stripCodegenWrappers b of
      NeutralExpr (Let _ _ callE rest) ->
        isDirectCallTo fnSan ar callE && not (Set.member fnSan (freeVariables rest))
      _ -> false
    checkRoStr knownRo pSan e@(NeutralExpr syn) =
      if not (Set.member pSan (freeVariables e)) then Just false
      else case syn of
        Typed _ inner -> checkRoStr knownRo pSan inner
        Syn.TypeApp inner _ -> checkRoStr knownRo pSan inner
        Local mbId lvl -> if identOf mbId lvl == pSan then Nothing else Just false
        App fn args -> checkCall knownRo pSan fn (NonEmptyArray.toArray args)
        UncurriedApp fn args -> checkCall knownRo pSan fn args
        Branch pairs def -> do
          rs <- traverse (\(Pair c b) -> (||) <$> checkRoStr knownRo pSan c <*> checkRoStr knownRo pSan b) (NonEmptyArray.toArray pairs)
          rd <- checkRoStr knownRo pSan def
          pure (rd || Array.any identity rs)
        Let mbId lvl v b -> do
          rv <- checkRoStr knownRo pSan v
          let nm = identOf mbId lvl
          if nm == pSan then pure rv
          else (rv || _) <$> checkRoStr knownRo pSan b
        Abs _ _ -> Nothing
        UncurriedAbs _ _ -> Nothing
        UncurriedEffectAbs _ _ -> Nothing
        LetRec _ binds lrBody -> case NonEmptyArray.toArray binds of
          [ Tuple (Ident lrRaw) lrVal ] ->
            let lrSan = sanitizeIdent lrRaw
                Tuple lrPs lrIn = peelLetRecAbs lrVal
                ar = Array.length lrPs
            in if lrSan == pSan || ar == 0 || Array.elem pSan lrPs
                  || not (Set.member lrSan (freeVariables lrVal))
                  || not (directOnly lrSan ar lrIn)
                  || not (isDirectLetRecBody lrSan ar lrBody)
               then Nothing
               else (||) <$> checkRoStr knownRo pSan lrIn <*> checkRoStr knownRo pSan lrBody
          _ -> Nothing
        _ -> do
          rs <- traverse (checkRoStr knownRo pSan) (exprChildren e)
          pure (Array.any identity rs)
    checkCall knownRo pSan fn args =
      let checkFused arE fE = do
            ra <- checkRoStr knownRo pSan arE
            case extractDirectAbsParams 1 fE of
              Just (Tuple ps b) -> if Array.elem pSan ps then pure ra else (ra || _) <$> checkRoStr knownRo pSan b
              Nothing -> Nothing
      in case MapIntrinsics.matchMapIntrinsicCall modNameStr localOrdKinds true true fn args of
        Just (MapLookup { keyKind: Just OrdString, key, map: mp })
          | localVarName mp == Just pSan -> map (const true) (checkRoStr knownRo pSan key)
        Just (MapMember { keyKind: Just OrdString, key, map: mp })
          | localVarName mp == Just pSan -> map (const true) (checkRoStr knownRo pSan key)
        _ -> case arrayIntrinsicCall modNameStr false fn args of
          Just (MapArray { fn: fE, arr: arE }) -> checkFused arE fE
          Just (FilterArray { pred: fE, arr: arE }) -> checkFused arE fE
          Just (MapMaybeArray { fn: fE, arr: arE }) -> checkFused arE fE
          Just (ArrayBindArray { fn: fE, arr: arE }) -> checkFused arE fE
          Just (FoldArray { isRight: false, fn: fE, init: iE, arr: arE }) -> do
            ra <- checkRoStr knownRo pSan arE
            ri <- checkRoStr knownRo pSan iE
            case extractFoldStep2 fE of
              Just (Tuple ps b) -> if Array.elem pSan ps then pure (ra || ri) else (\rb -> ra || ri || rb) <$> checkRoStr knownRo pSan b
              Nothing -> Nothing
          _ -> case directCallName modNameStr fn >>= \fNm -> Map.lookup fNm knownRo of
            Just ro
              | Array.length args == ro.arity
              , Just mapArg <- Array.index args ro.paramIdx
              , localVarName mapArg == Just pSan -> do
                  rs <- traverse (\(Tuple idx a) -> if idx == ro.paramIdx then Just true else checkRoStr knownRo pSan a) (Array.mapWithIndex Tuple args)
                  pure (Array.any identity rs)
            _ ->
              if Set.member pSan (freeVariables fn) then Nothing
              else do
                rs <- traverse (checkRoStr knownRo pSan) args
                pure (Array.any identity rs)
    runPass knownRo = Map.fromFoldable $ Array.concatMap (\g ->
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
                 in if pSan /= "_" && repr == mapRustRepr && checkRoStr knownRo pSan body == Just true
                    then Just (Tuple identName { paramIdx: i, arity: Array.length argTypes })
                    else Nothing
               ) (Array.mapWithIndex Tuple (Array.zip deduped argTypes))
             Nothing -> Nothing
      ) g.bindings
    ) groups
  in if not hasMapAdt || modNameStr == "Data_Map_Internal" then Map.empty
     else let pass1 = runPass Map.empty in runPass pass1
