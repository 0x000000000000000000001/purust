-- | General helpers for persistent COW Data.Map.Internal::Map codegen:
-- | standard Map detection, inlined size/isEmpty recognition, and inlined functorMap.map recognition.
module Purust.Opt.MapCowHelpers
  ( InlinedMapSizeMatch(..)
  , InlinedMapMapValues
  , hasStandardMapIn
  , isStandardMapAdtIn
  , isStandardMapReprIn
  , matchInlinedMapSizeOrEmptyExpr
  , matchInlinedMapMapValuesLetRec
  , extractMapValPayloadTy
  ) where

import Prelude
import PureScript.Backend.Optimizer.CoreFn (ExprType(..), Ident(..), Literal(..), ModuleName(..), ProperName(..), Prop(..), Qualified(..))
import PureScript.Backend.Optimizer.CoreFn as CoreFn
import PureScript.Backend.Optimizer.Semantics (NeutralExpr(..))
import PureScript.Backend.Optimizer.Syntax (BackendAccessor(..), BackendOperator(..), BackendOperator1(..), BackendOperator2, BackendSyntax(..), Level(..), Pair(..))
import PureScript.Backend.Optimizer.Syntax as Syn
import Data.Array.NonEmpty as NonEmptyArray
import Data.Map as Map
import Data.Maybe (Maybe(..), isNothing)
import Data.Newtype (unwrap)
import Data.Set as Set
import Data.Traversable (traverse)
import Data.Tuple (Tuple(..))
import Purust.CodeGen.Ir.Core (eqPureKeyExpr)
import Purust.CodeGen.TypeRepr (localVarName, sanitizeIdent, stripCodegenWrappers, unwrapType, freeVariables)

hasStandardMapIn :: Map.Map String ExprType -> Boolean
hasStandardMapIn aritiesMap =
  Map.member "Data_Map_Internal_Node" aritiesMap
    && Map.member "Data_Tuple_Tuple" aritiesMap
    && Map.member "Data_Maybe_Just" aritiesMap
    && Map.member "Data_Ord_ordInt" aritiesMap

isStandardMapAdtIn :: Map.Map String ExprType -> String -> String -> Boolean
isStandardMapAdtIn aritiesMap modName className =
  modName == "Data_Map_Internal"
    && className == "Map"
    && hasStandardMapIn aritiesMap

isStandardMapReprIn :: Map.Map String ExprType -> String -> String -> Boolean
isStandardMapReprIn aritiesMap currentMod repr =
  hasStandardMapIn aritiesMap
    && repr == ("std::rc::Rc<" <> (if currentMod == "Data_Map_Internal" then "crate::Map" else "Purs_Data_Map_Internal::Map") <> ">")

data InlinedMapSizeMatch
  = InlinedMapSize NeutralExpr
  | InlinedMapIsEmpty NeutralExpr Boolean
  | InlinedMapSizeOp2Left BackendOperator2 NeutralExpr NeutralExpr
  | InlinedMapSizeOp2Right BackendOperator2 NeutralExpr NeutralExpr

-- | Match PBO-inlined `Data.Map.Internal.size` or `Data.Map.Internal.isEmpty` branches,
-- | including case-of-case distributed binary operations like `size m >= cap`.
matchInlinedMapSizeOrEmptyExpr :: String -> NeutralExpr -> Maybe InlinedMapSizeMatch
matchInlinedMapSizeOrEmptyExpr currentMod expr =
  let
    isMapCtor name q = case q of
      Qualified (Just (ModuleName "Data.Map.Internal")) (Ident c) -> c == name
      Qualified Nothing (Ident c) | currentMod == "Data_Map_Internal" -> c == name
      _ -> false
    extractTagExpr name e = case stripCodegenWrappers e of
      NeutralExpr (PrimOp (Op1 (OpIsTag q) scrut)) | isMapCtor name q -> Just scrut
      _ -> Nothing
    isLitInt0 e = case stripCodegenWrappers e of
      NeutralExpr (Lit (LitInt 0)) -> true
      _ -> false
    litBool e = case stripCodegenWrappers e of
      NeutralExpr (Lit (LitBoolean v)) -> Just v
      _ -> Nothing
    isNodeSzField mapExpr e = case stripCodegenWrappers e of
      NeutralExpr (Accessor base (GetCtorField (Qualified mbMod _) _ _ (Ident "Node") _ 1))
        | mbMod == Just (ModuleName "Data.Map.Internal") || (isNothing mbMod && currentMod == "Data_Map_Internal") ->
            eqPureKeyExpr base mapExpr
      _ -> false
    isFailExpr e = case stripCodegenWrappers e of
      NeutralExpr (Fail _) -> true
      _ -> false
    checkPair mExpr leafArm nodeArm =
      if isLitInt0 leafArm && isNodeSzField mExpr nodeArm then
        Just (InlinedMapSize mExpr)
      else case litBool leafArm, litBool nodeArm of
        Just true, Just false -> Just (InlinedMapIsEmpty mExpr false)
        Just false, Just true -> Just (InlinedMapIsEmpty mExpr true)
        _, _ -> case stripCodegenWrappers leafArm, stripCodegenWrappers nodeArm of
          NeutralExpr (PrimOp (Op2 op1 l1 r1)), NeutralExpr (PrimOp (Op2 op2 l2 r2))
            | op1 == op2 ->
                if isLitInt0 l1 && isNodeSzField mExpr l2 && eqPureKeyExpr r1 r2 then
                  Just (InlinedMapSizeOp2Left op1 mExpr r1)
                else if isLitInt0 r1 && isNodeSzField mExpr r2 && eqPureKeyExpr l1 l2 then
                  Just (InlinedMapSizeOp2Right op1 l1 mExpr)
                else Nothing
          _, _ -> Nothing
  in case stripCodegenWrappers expr of
    NeutralExpr (Branch pairs def) -> case NonEmptyArray.toArray pairs of
      [ Pair c0 b0, Pair c1 b1 ] | isFailExpr def ->
        case extractTagExpr "Leaf" c0, extractTagExpr "Node" c1 of
          Just m0, Just m1 | eqPureKeyExpr m0 m1 -> checkPair m0 b0 b1
          _, _ -> case extractTagExpr "Node" c0, extractTagExpr "Leaf" c1 of
            Just m0, Just m1 | eqPureKeyExpr m0 m1 -> checkPair m0 b1 b0
            _, _ -> Nothing
      [ Pair c0 b0 ] ->
        case extractTagExpr "Leaf" c0 of
          Just m0 -> checkPair m0 b0 def
          Nothing -> case extractTagExpr "Node" c0 of
            Just m0 -> checkPair m0 def b0
            Nothing -> Nothing
      _ -> Nothing
    _ -> Nothing

type InlinedMapMapValues =
  { fnName :: String
  , valPlaceholder :: String
  , valBody :: NeutralExpr
  , mapArg :: NeutralExpr
  }

-- | Match PBO-inlined `Data.Map.Internal.functorMap.map` recursive traversal:
-- |   let rec go = \m -> case m of
-- |     Leaf -> Leaf (or m)
-- |     Node h sz k v l r -> Node h sz k <body(v)> (go l) (go r)
-- |   in go <mapArg>
matchInlinedMapMapValuesLetRec
  :: String
  -> Array (Tuple Ident NeutralExpr)
  -> NeutralExpr
  -> Maybe InlinedMapMapValues
matchInlinedMapMapValuesLetRec currentMod bindsArray lrBody = case bindsArray of
  [ Tuple (Ident fnRaw) fnVal ] ->
    let
      fnName = sanitizeIdent fnRaw
      valPlaceholder = "__purust_mv_" <> fnName
      isMapMod mbMod = mbMod == Just (ModuleName "Data.Map.Internal") || (isNothing mbMod && currentMod == "Data_Map_Internal")
      isMapTag tag nm e = case stripCodegenWrappers e of
        NeutralExpr (PrimOp (Op1 (OpIsTag (Qualified mbMod (Ident c))) scrut))
          | isMapMod mbMod && c == tag && localVarName scrut == Just nm -> true
        _ -> false
      isMapLeafCtor nm e =
        localVarName e == Just nm || case stripCodegenWrappers e of
          NeutralExpr (CtorSaturated (Qualified mbMod (Ident "Leaf")) _ _ _ []) | isMapMod mbMod -> true
          NeutralExpr (Var (Qualified mbMod (Ident "Leaf"))) | isMapMod mbMod -> true
          _ -> false
      isNodeField idx nm e = case stripCodegenWrappers e of
        NeutralExpr (Accessor base (GetCtorField (Qualified mbMod _) _ (ProperName "Map") (Ident "Node") _ i))
          | isMapMod mbMod && i == idx && localVarName base == Just nm -> true
        _ -> false
      isRecCallOnField idx nm e = case stripCodegenWrappers e of
        NeutralExpr (App f as)
          | localVarName f == Just fnName
          , [ a0 ] <- NonEmptyArray.toArray as -> isNodeField idx nm a0
        NeutralExpr (UncurriedApp f [ a0 ])
          | localVarName f == Just fnName -> isNodeField idx nm a0
        _ -> false
      extractSingleArg fnE = case stripCodegenWrappers fnE of
        NeutralExpr (Abs ps b) -> case NonEmptyArray.toArray ps of
          [ Tuple mbId lvl ] ->
            let pNm = case mbId of
                  Just (Ident s) -> sanitizeIdent s
                  Nothing -> "lvl_" <> show (unwrap lvl)
            in Just (Tuple pNm b)
          _ -> Nothing
        NeutralExpr (UncurriedAbs [ Tuple mbId lvl ] b) ->
          let pNm = case mbId of
                Just (Ident s) -> sanitizeIdent s
                Nothing -> "lvl_" <> show (unwrap lvl)
          in Just (Tuple pNm b)
        _ -> Nothing
      extractEntryArg bodyE = case stripCodegenWrappers bodyE of
        NeutralExpr (App f as)
          | localVarName f == Just fnName
          , [ a0 ] <- NonEmptyArray.toArray as
          , not (Set.member fnName (freeVariables a0)) -> Just a0
        NeutralExpr (UncurriedApp f [ a0 ])
          | localVarName f == Just fnName
          , not (Set.member fnName (freeVariables a0)) -> Just a0
        _ -> Nothing
      identOf mbId lvl = case mbId of
        Just (Ident s) -> sanitizeIdent s
        Nothing -> "lvl_" <> show (unwrap lvl)
      rewriteVal mapParam = go
        where
        go e@(NeutralExpr syn) =
          if isNodeField 3 mapParam e then
            Just (NeutralExpr (Local (Just (Ident valPlaceholder)) (Level (-951))))
          else case syn of
            Local mbId lvl ->
              let nm = identOf mbId lvl
              in if nm == mapParam || nm == fnName then Nothing else Just e
            Var _ -> Just e
            CtorDef _ _ _ _ -> Just e
            PrimUndefined -> Just e
            Fail _ -> Just e
            Lit lit -> case lit of
              LitArray xs -> map (NeutralExpr <<< Lit <<< LitArray) (traverse go xs)
              LitRecord ps -> map (NeutralExpr <<< Lit <<< LitRecord) (traverse (\(Prop k v) -> map (Prop k) (go v)) ps)
              _ -> Just e
            Typed ty inner -> map (NeutralExpr <<< Typed ty) (go inner)
            Syn.TypeApp inner ts -> map (\i -> NeutralExpr (Syn.TypeApp i ts)) (go inner)
            PrimOp (Op1 op a) -> map (NeutralExpr <<< PrimOp <<< Op1 op) (go a)
            PrimOp (Op2 op a b) -> (\ra rb -> NeutralExpr (PrimOp (Op2 op ra rb))) <$> go a <*> go b
            App f as -> (\rf ras -> NeutralExpr (App rf ras)) <$> go f <*> traverse go as
            UncurriedApp f as -> (\rf ras -> NeutralExpr (UncurriedApp rf ras)) <$> go f <*> traverse go as
            Accessor base acc -> map (\rb -> NeutralExpr (Accessor rb acc)) (go base)
            Update base ps -> (\rb rps -> NeutralExpr (Update rb rps)) <$> go base <*> traverse (\(Prop k v) -> map (Prop k) (go v)) ps
            CtorSaturated q ct tn cn fs -> map (NeutralExpr <<< CtorSaturated q ct tn cn) (traverse (\(Tuple k v) -> map (Tuple k) (go v)) fs)
            Branch bs def ->
              (\rbs rd -> NeutralExpr (Branch rbs rd))
                <$> traverse (\(Pair c b) -> Pair <$> go c <*> go b) bs
                <*> go def
            Let mbId lvl v b ->
              let bNm = identOf mbId lvl
              in (\rv rb -> NeutralExpr (Let mbId lvl rv rb))
                <$> go v
                <*> (if bNm == mapParam || bNm == fnName then Just b else go b)
            _ ->
              if Set.member mapParam (freeVariables e) || Set.member fnName (freeVariables e) then Nothing
              else Just e
    in do
      Tuple mapParam fnBody <- extractSingleArg fnVal
      mapArg <- extractEntryArg lrBody
      case stripCodegenWrappers fnBody of
        NeutralExpr (Branch pairs def) ->
          let
            arms = case NonEmptyArray.toArray pairs of
              [ Pair c0 b0, Pair c1 b1 ] | NeutralExpr (Fail _) <- stripCodegenWrappers def ->
                if isMapTag "Leaf" mapParam c0 && isMapTag "Node" mapParam c1 then Just (Tuple b0 b1)
                else if isMapTag "Node" mapParam c0 && isMapTag "Leaf" mapParam c1 then Just (Tuple b1 b0)
                else Nothing
              [ Pair c0 b0 ] ->
                if isMapTag "Leaf" mapParam c0 then Just (Tuple b0 def)
                else if isMapTag "Node" mapParam c0 then Just (Tuple def b0)
                else Nothing
              _ -> Nothing
          in case arms of
            Just (Tuple leafArm nodeArm) | isMapLeafCtor mapParam leafArm ->
              case stripCodegenWrappers nodeArm of
                NeutralExpr (CtorSaturated (Qualified mbMod (Ident "Node")) _ _ _ fs)
                  | isMapMod mbMod
                  , [ Tuple _ f0, Tuple _ f1, Tuple _ f2, Tuple _ f3, Tuple _ f4, Tuple _ f5 ] <- fs
                  , isNodeField 0 mapParam f0
                  , isNodeField 1 mapParam f1
                  , isNodeField 2 mapParam f2
                  , isRecCallOnField 4 mapParam f4
                  , isRecCallOnField 5 mapParam f5 -> do
                      valBody <- rewriteVal mapParam f3
                      pure { fnName, valPlaceholder, valBody, mapArg }
                _ -> Nothing
            _ -> Nothing
        _ -> Nothing
  _ -> Nothing

extractMapValPayloadTy :: ExprType -> Maybe ExprType
extractMapValPayloadTy ty = case stripForAll ty of
  ADT "Map" _ [ _, el ] -> Just el
  CoreFn.TypeApp f [ _, el ] -> case unwrapType f of
    ADT "Map" _ _ -> Just el
    _ -> Nothing
  CoreFn.TypeApp f [ el ] -> case stripForAll f of
    CoreFn.TypeApp g _ -> case unwrapType g of
      ADT "Map" _ _ -> Just el
      _ -> Nothing
    ADT "Map" _ _ -> Just el
    _ -> Nothing
  _ -> Nothing
  where
  stripForAll (ForAll _ inner) = stripForAll inner
  stripForAll t = t
