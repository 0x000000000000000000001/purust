-- | Linear loop-map update detection and initialization emission.
module Purust.CodeGen.Map.LinearAnalysis
  ( matchLinearLoopMapUpdate
  , emitLinearLoopMapInit
  , analyzeLinearLoopMap
  ) where

import Prelude
import PureScript.Backend.Optimizer.Syntax (BackendAccessor(..), BackendOperator(..), BackendOperator1(..), BackendOperator2(..), BackendSyntax(..), Level(..), Pair(..))
import PureScript.Backend.Optimizer.Syntax as Syn
import PureScript.Backend.Optimizer.Semantics (NeutralExpr(..))
import Purust.CodeGen.Ir.FusedBranches (extractFusedPeekBranch)
import Purust.CodeGen.Ir.UnboxedVars (extractTupleCtorArgs)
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
import Data.Maybe (Maybe(..), fromMaybe, isNothing, maybe)
import Purust.CodeGen.Types (ArrayIntrinsic(..), LinearLoopMapInfo, LinearLoopMapKind(..), LinearMapUpdate(..))
import Purust.CodeGen.TypeRepr (arrayIntrinsicCall, codegenExprTypeWithValueEnums, directCallName, exprChildren, extractFoldStep2, freeVariables, inlineJoinThunk, localVarName, sanitizeIdent, stripCodegenWrappers, unwrapType)
import Purust.CodeGen.Ir.Core (inferTypeExpr)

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
    LinearIntBoolPairMap ->
      "let mut " <> lm.varName <> ": " <> mapPrefix <> "__PurustLinearIntBoolPairMap<'_> = " <> mapPrefix <> "__PurustLinearIntBoolPairMap::from_map(" <> lm.paramName <> ".as_ref());\n        "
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
    LinearFoldHashMap _ -> ""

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

    isBoolPairFlagOnly pSan =
      let
        isTupleMod mbM = mbM == Just (ModuleName "Data.Tuple") || (isNothing mbM && currentMod == "Data_Tuple")
        samePureKey a b = case stripCodegenWrappers a, stripCodegenWrappers b of
          NeutralExpr (Local _ _), NeutralExpr (Local _ _) -> localVarName a == localVarName b
          NeutralExpr (Lit (LitInt x)), NeutralExpr (Lit (LitInt y)) -> x == y
          NeutralExpr (Accessor b1 (GetCtorField _ _ _ (Ident c1) _ i1)), NeutralExpr (Accessor b2 (GetCtorField _ _ _ (Ident c2) _ i2)) ->
            c1 == c2 && i1 == i2 && samePureKey b1 b2
          NeutralExpr (Accessor b1 (GetProp k1)), NeutralExpr (Accessor b2 (GetProp k2)) ->
            k1 == k2 && samePureKey b1 b2
          _, _ -> false
        isTupleSndOf targetVar e = case stripCodegenWrappers e of
          NeutralExpr (Accessor base (GetCtorField (Qualified mbM _) _ (ProperName tNm) (Ident cNm) _ 1)) ->
            isTupleMod mbM && sanitizeIdent tNm == "Tuple" && sanitizeIdent cNm == "Tuple" && localVarName base == Just targetVar
          _ -> false
        isBoolValExpr curB e = case stripCodegenWrappers e of
          NeutralExpr (Lit (LitBoolean _)) -> true
          NeutralExpr (PrimOp (Op1 OpBooleanNot _)) -> true
          NeutralExpr (PrimOp (Op2 OpBooleanAnd _ _)) -> true
          NeutralExpr (PrimOp (Op2 OpBooleanOr _ _)) -> true
          NeutralExpr (PrimOp (Op2 (OpIntOrd _) _ _)) -> true
          NeutralExpr (PrimOp (Op2 (OpNumberOrd _) _ _)) -> true
          NeutralExpr (PrimOp (Op2 (OpStringOrd _) _ _)) -> true
          NeutralExpr (PrimOp (Op2 (OpCharOrd _) _ _)) -> true
          NeutralExpr (PrimOp (Op2 (OpBooleanOrd _) _ _)) -> true
          _ -> unwrapType (inferTypeExpr currentMod aritiesMap globalClassFields curB e) == Boolean
        shadowCtx nm ctx =
          let dropSh m = Map.filter (\k -> not (Set.member nm (freeVariables k))) (Map.delete nm m)
          in { justMap: dropSh ctx.justMap, sndMap: dropSh ctx.sndMap }
        checkInsertCall aliases ctx curB fn args =
          case MapIntrinsics.matchMapIntrinsicCall currentMod localOrdKinds true true fn args of
            Just (MapInsert { keyKind: Just OrdInt, key, val, map: mp })
              | Just nm <- localVarName mp, Set.member nm aliases ->
                  case extractTupleCtorArgs currentMod val of
                    Just (Tuple bExpr pExpr)
                      | isBoolValExpr curB bExpr ->
                          let payloadMatches =
                                Array.any (\(Tuple jv jk) -> isTupleSndOf jv pExpr && samePureKey jk key) (Map.toUnfoldable ctx.justMap :: Array (Tuple String NeutralExpr))
                                  || maybe false (\sv -> maybe false (\sk -> samePureKey sk key) (Map.lookup sv ctx.sndMap)) (localVarName pExpr)
                          in if payloadMatches then Just true else Nothing
                    _ -> Nothing
            Just (MapInsert { map: mp })
              | Just nm <- localVarName mp, Set.member nm aliases -> Nothing
            _ -> Just false
        go aliases ctx curB e@(NeutralExpr syn) = case syn of
          Typed _ inner -> go aliases ctx curB inner
          Syn.TypeApp inner _ -> go aliases ctx curB inner
          Branch pairs def -> do
            rs <- traverse (\(Pair c b) -> do
              rc <- go aliases ctx curB c
              rb <- go aliases ctx curB b
              pure (rc || rb)) (NonEmptyArray.toArray pairs)
            rd <- go aliases ctx curB def
            pure (rd || Array.any identity rs)
          App fn args -> do
            rHere <- checkInsertCall aliases ctx curB fn (NonEmptyArray.toArray args)
            rf <- go aliases ctx curB fn
            ra <- traverse (go aliases ctx curB) (NonEmptyArray.toArray args)
            pure (rHere || rf || Array.any identity ra)
          UncurriedApp fn args -> do
            rHere <- checkInsertCall aliases ctx curB fn args
            rf <- go aliases ctx curB fn
            ra <- traverse (go aliases ctx curB) args
            pure (rHere || rf || Array.any identity ra)
          Let mbId lvl v b ->
            let nm = identOf mbId lvl
            in case inlineJoinThunk nm v b of
              Just inlined -> go aliases ctx curB inlined
              Nothing ->
                let lookupCall = case stripCodegenWrappers v of
                      NeutralExpr (App lFn lArgs) -> MapIntrinsics.matchMapIntrinsicCall currentMod localOrdKinds true true lFn (NonEmptyArray.toArray lArgs)
                      NeutralExpr (UncurriedApp lFn lArgs) -> MapIntrinsics.matchMapIntrinsicCall currentMod localOrdKinds true true lFn lArgs
                      _ -> Nothing
                    ctxAfterShadow = shadowCtx nm ctx
                    curB' = Map.insert nm (inferTypeExpr currentMod aritiesMap globalClassFields curB v) curB
                in case lookupCall of
                  Just (MapLookup { keyKind: Just OrdInt, key, map: mp })
                    | Just mNm <- localVarName mp, Set.member mNm aliases
                    , Just br <- extractFusedPeekBranch nm ("__bp_chk_" <> nm) b -> do
                        let fv = "__bp_chk_" <> nm
                            justCtx = ctxAfterShadow { justMap = Map.insert fv key ctxAfterShadow.justMap }
                        rj <- go aliases justCtx curB' br.justArm
                        rn <- go aliases ctxAfterShadow curB' br.nothingArm
                        pure (rj || rn)
                  _ -> do
                    rv <- go aliases ctx curB v
                    let ctx' = case Array.find (\(Tuple jv _) -> isTupleSndOf jv v) (Map.toUnfoldable ctx.justMap :: Array (Tuple String NeutralExpr)) of
                          Just (Tuple _ jk) -> ctxAfterShadow { sndMap = Map.insert nm jk ctxAfterShadow.sndMap }
                          Nothing -> ctxAfterShadow
                    let aliases' = if rv then Set.singleton nm else aliases
                        ctxNext = if rv then { justMap: Map.empty, sndMap: Map.empty } else ctx'
                    rb <- go aliases' ctxNext curB' b
                    pure (rv || rb)
          _ -> do
            rs <- traverse (go aliases ctx curB) (exprChildren e)
            pure (Array.any identity rs)
      in go (Set.singleton pSan) { justMap: Map.empty, sndMap: Map.empty } innerBound innerExpr == Just true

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
                let kind =
                      if not st.sawLookup then LinearIntSet
                      else if st.keyOrd == Just OrdInt && isBoolPairFlagOnly pSan then LinearIntBoolPairMap
                      else LinearIntMap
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
