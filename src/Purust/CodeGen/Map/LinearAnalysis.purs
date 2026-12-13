-- | Linear loop-map update detection, initialization emission, and flag-only tuple-map loop analysis.
module Purust.CodeGen.Map.LinearAnalysis
  ( matchLinearLoopMapUpdate
  , emitLinearLoopMapInit
  , isFlagOnlyIntTupleMap
  , analyzeLinearLoopMap
  ) where

import Prelude
import PureScript.Backend.Optimizer.Syntax (BackendSyntax(..), BackendAccessor(..), BackendOperator(..), BackendOperator1(..), Pair(..), Level(..))
import PureScript.Backend.Optimizer.Syntax as Syn
import PureScript.Backend.Optimizer.Semantics (NeutralExpr(..))
import Purust.DataLayout (ValueEnums)
import Purust.MapIntrinsics (KeyOrd(..), MapCall(..))
import Purust.MapIntrinsics as MapIntrinsics
import PureScript.Backend.Optimizer.CoreFn (ExprType(..), Ident(..), Literal(..), ModuleName(..), Prop(..), ProperName(..), Qualified(..))
import PureScript.Backend.Optimizer.CoreFn as CoreFn
import Data.Array as Array
import Data.Array.NonEmpty as NonEmptyArray
import Data.Traversable (traverse)
import Data.Newtype (unwrap)
import Data.Tuple (Tuple(..))
import Data.Set as Set
import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe, isJust, isNothing, maybe)
import Purust.CodeGen.Types (ArrayIntrinsic(..), LinearLoopMapInfo, LinearLoopMapKind(..), LinearMapUpdate(..))
import Purust.CodeGen.TypeRepr (arrayIntrinsicCall, codegenExprTypeWithValueEnums, directCallName, exprChildren, exprMentionsVar, extractFoldStep2, freeVariables, inlineJoinThunk, localVarName, sanitizeIdent, stripCodegenWrappers, unwrapType)
import Purust.CodeGen.Ir.Core (inferTypeExpr)
import Purust.CodeGen.Ir.Analysis (extractFusedPeekBranch)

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
        Just (MapInsert { keyKind: Just OrdInt, key, val, map: mp }) | lm.kind /= LinearStringMap && lm.kind /= LinearStringIntMap && hasSameAlias mp ->
          Just (LinearUpdInsert key val)
        Just (MapDelete { keyKind: Just OrdInt, key, map: mp }) | lm.kind /= LinearStringMap && lm.kind /= LinearStringIntMap && hasSameAlias mp ->
          Just (LinearUpdDelete key)
        Just (MapInsert { keyKind: Just OrdString, key, val, map: mp }) | (lm.kind == LinearStringMap || lm.kind == LinearStringIntMap) && hasSameAlias mp ->
          Just (LinearUpdInsert key val)
        Just (MapDelete { keyKind: Just OrdString, key, map: mp }) | (lm.kind == LinearStringMap || lm.kind == LinearStringIntMap) && hasSameAlias mp ->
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
    LinearStringIntMap ->
      "let mut " <> lm.varName <> ": " <> mapPrefix <> "__PurustLinearStringMap<i64> = " <> mapPrefix <> "__PurustLinearStringMap::from_map_int(" <> lm.paramName <> ".as_ref());\n        "
    LinearTupleIntStrMap -> ""
    LinearTupleIntStrMapFlat -> ""
    LinearTupleIntStrMapBorrowedInt -> ""
    LinearPairIntHashMap -> ""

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
  -> Map String ExprType
  -> Array (Array NeutralExpr)
  -> String
  -> Array (Tuple String ExprType)
  -> NeutralExpr
  -> Maybe { paramIdx :: Int, paramName :: String, kind :: LinearLoopMapKind, varName :: String }
analyzeLinearLoopMap valueEnums currentMod localOrdKinds aritiesMap globalClassFields outerBound innerBound entryCalls fnName paramPairs innerExpr =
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
    mergeStM a b = map (\ko -> { sawLookup: a.sawLookup || b.sawLookup, sawUpdate: a.sawUpdate || b.sawUpdate, sawExitReturn: a.sawExitReturn || b.sawExitReturn, allIntInserts: a.allIntInserts && b.allIntInserts, keyOrd: ko }) (mergeKeyOrd a.keyOrd b.keyOrd)
    foldStM initSt xs = Array.foldl (\acc r -> acc >>= \a -> mergeStM a r) (Just initSt) xs
    zeroSt = { sawLookup: false, sawUpdate: false, sawExitReturn: false, allIntInserts: true, keyOrd: Nothing }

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
                      let valIsInt = unwrapType (inferTypeExpr currentMod aritiesMap globalClassFields innerBound val) == Int
                      mergeStM rkv { sawLookup: not (isUnitExpr val), sawUpdate: true, sawExitReturn: false, allIntInserts: valIsInt, keyOrd: Just ko }
                Just (MapDelete { keyKind: Just ko, key, map: mp })
                  | (ko == OrdInt || ko == OrdString), Just nm <- localVarName mp, Set.member nm aliases -> do
                      rk <- checkReadOnly aliases key
                      mergeStM rk { sawLookup: false, sawUpdate: true, sawExitReturn: false, allIntInserts: true, keyOrd: Just ko }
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
                let stripFA' (ForAll _ inner) = stripFA' inner
                    stripFA' t = t
                    isIntValMapTy ty = case stripFA' ty of
                      ADT "Map" _ [ _, el ] -> unwrapType el == Int
                      CoreFn.TypeApp f [ _, el ] -> case unwrapType f of
                        ADT "Map" _ _ -> unwrapType el == Int
                        _ -> false
                      CoreFn.TypeApp f [ el ] -> case stripFA' f of
                        CoreFn.TypeApp g _ -> case unwrapType g of
                          ADT "Map" _ _ -> unwrapType el == Int
                          _ -> false
                        ADT "Map" _ _ -> unwrapType el == Int
                        _ -> false
                      _ -> false
                    isMapMod mbM = mbM == Just (ModuleName "Data.Map.Internal") || (isNothing mbM && currentMod == "Data_Map_Internal")
                    isLeafE leafAliases e0 = case stripCodegenWrappers e0 of
                      NeutralExpr (Var (Qualified mbM (Ident "empty"))) -> isMapMod mbM
                      NeutralExpr (CtorSaturated (Qualified mbM _) _ (ProperName "Map") (Ident "Leaf") []) -> isMapMod mbM
                      _ -> maybe false (\nm -> Set.member nm leafAliases) (localVarName e0)
                    matchSingletonVal leafAliases e0 = case stripCodegenWrappers e0 of
                      NeutralExpr (Let lId lLvl lVal lBody) | isLeafE leafAliases lVal ->
                        matchSingletonVal (Set.insert (identOf lId lLvl) leafAliases) lBody
                      NeutralExpr (CtorSaturated (Qualified mbM _) _ (ProperName "Map") (Ident "Node") [ _, _, _, Tuple _ vE, Tuple _ lE, Tuple _ rE ])
                        | isMapMod mbM && isLeafE leafAliases lE && isLeafE leafAliases rE -> Just vE
                      NeutralExpr (App fn as)
                        | directCallName currentMod fn == Just "Data_Map_Internal_singleton"
                        , [ _, vE ] <- NonEmptyArray.toArray as -> Just vE
                      _ -> Nothing
                    entryArgIsIntMap argE =
                      isLeafE Set.empty argE
                      || case matchSingletonVal Set.empty argE of
                           Just vE -> unwrapType (inferTypeExpr currentMod aritiesMap globalClassFields outerBound vE) == Int
                           Nothing -> isIntValMapTy (inferTypeExpr currentMod aritiesMap globalClassFields outerBound argE)
                    entryArgsAllInt = not (Array.null entryCalls) && Array.all (\cArgs -> maybe false entryArgIsIntMap (Array.index cArgs i)) entryCalls
                    strKind = if isIntValMapTy pTy || (st.allIntInserts && entryArgsAllInt) then LinearStringIntMap else LinearStringMap
                in Just
                  { paramIdx: i
                  , paramName: pSan
                  , kind: strKind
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
