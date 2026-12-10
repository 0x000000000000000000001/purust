-- | General STArray effect optimizations: borrowed read-only peeks, swap fusion,
-- | and unboxed Maybe effect return detection.
module Purust.Opt.STArrayOpt
  ( STArrInfo
  , STArrSwapPlan
  , peelImmediateAbs
  , returnsPureVar
  , isUnboxedMaybeEffExpr
  , extractUnboxedMaybeElemKind
  , extractReadOnlyBoxedPeekArr
  , varDeadBeforeSTArrMutation
  , matchSTArrSwapBind
  , shiftFromPowerOfTwoMask
  ) where

import Prelude
import Control.Alternative (guard)
import Data.Array as Array
import Data.Array.NonEmpty as NonEmptyArray
import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (Maybe(..), isJust)
import Data.Newtype (unwrap)
import Data.Set as Set
import Data.String as String
import Data.String.Pattern (Pattern(..), Replacement(..))
import PureScript.Backend.Optimizer.CoreFn (Ident(..), ModuleName(..), Qualified(..))
import PureScript.Backend.Optimizer.Semantics (NeutralExpr(..))
import PureScript.Backend.Optimizer.Syntax (BackendAccessor(..), BackendSyntax(..), Level, Pair(..))
import Purust.CodeGen.Ir.Core (alwaysDiverges, eqPureKeyExpr, extractPeekImplCall, extractPopImplCall, isMaybeNothing)
import Purust.CodeGen.TypeRepr (directCallName, exprChildren, freeVariables, localVarName, sanitizeIdent, stripCodegenWrappers)
import Purust.CodeGen.Types (STArrElemKind(..))

type STArrInfo = { vecVar :: String, elemKind :: STArrElemKind, readOnly :: Boolean }

type STArrSwapPlan =
  { arrNm :: String
  , stInfo :: STArrInfo
  , va :: String
  , vb :: String
  , idxA :: NeutralExpr
  , idxB :: NeutralExpr
  , mbCond :: Maybe { cond :: NeutralExpr, elseArm :: NeutralExpr }
  , rest :: NeutralExpr
  }

peelImmediateAbs :: Int -> NeutralExpr -> Maybe NeutralExpr
peelImmediateAbs 0 e = Just e
peelImmediateAbs n e = case stripCodegenWrappers e of
  NeutralExpr (Abs ps inner)
    | len <- NonEmptyArray.length ps
    , n >= len -> peelImmediateAbs (n - len) inner
  NeutralExpr (UncurriedAbs ps inner) | Array.length ps == n -> Just inner
  _ -> Nothing

stripEffDefer :: NeutralExpr -> NeutralExpr
stripEffDefer e = case stripCodegenWrappers e of
  NeutralExpr (EffectDefer inner) -> stripEffDefer inner
  NeutralExpr (UncurriedEffectAbs [] inner) -> stripEffDefer inner
  other -> other

returnsPureVar :: String -> NeutralExpr -> Boolean
returnsPureVar targetVar expr = case stripEffDefer expr of
  NeutralExpr (EffectPure p) -> localVarName p == Just targetVar
  NeutralExpr (EffectBind mbId lvl _ b) ->
    let nm = binderName mbId lvl
    in nm /= targetVar && returnsPureVar targetVar b
  NeutralExpr (Let mbId lvl _ b) ->
    let nm = binderName mbId lvl
    in nm /= targetVar && returnsPureVar targetVar b
  NeutralExpr (Branch bs def) ->
    let arms = Array.snoc (map (\(Pair _ a) -> a) (NonEmptyArray.toArray bs)) def
    in Array.all (\a -> alwaysDiverges a || returnsPureVar targetVar a) arms
      && Array.any (returnsPureVar targetVar) arms
  _ -> false

isUnboxedMaybeEffExpr :: String -> NeutralExpr -> Boolean
isUnboxedMaybeEffExpr currentMod expr = case stripEffDefer expr of
  NeutralExpr (App fn args) ->
    case peelImmediateAbs (NonEmptyArray.length args) fn of
      Just absBody -> isUnboxedMaybeEffExpr currentMod absBody
      Nothing -> false
  NeutralExpr (Let _ _ _ b) -> isUnboxedMaybeEffExpr currentMod b
  NeutralExpr (EffectBind mbId lvl v b) ->
    let nm = binderName mbId lvl
    in isUnboxedMaybeEffExpr currentMod b
      || (isUnboxedMaybeEffExpr currentMod v && returnsPureVar nm b)
  NeutralExpr (Branch bs def) ->
    let arms = Array.snoc (map (\(Pair _ a) -> a) (NonEmptyArray.toArray bs)) def
    in Array.all (\a -> isUnboxedMaybeEffExpr currentMod a || alwaysDiverges a || case stripEffDefer a of
         NeutralExpr (EffectPure p) -> isMaybeNothing currentMod p
         _ -> false) arms
      && Array.any (isUnboxedMaybeEffExpr currentMod) arms
  other -> isJust (extractPeekImplCall currentMod other) || isJust (extractPopImplCall currentMod other)

extractUnboxedMaybeElemKind :: String -> Map String STArrInfo -> NeutralExpr -> Maybe STArrElemKind
extractUnboxedMaybeElemKind currentMod stArrs expr = go expr
  where
  go e = case stripEffDefer e of
    NeutralExpr (App fn args) ->
      peelImmediateAbs (NonEmptyArray.length args) fn >>= go
    NeutralExpr (Let _ _ _ b) -> go b
    NeutralExpr (EffectBind mbId lvl v b) ->
      let nm = binderName mbId lvl
      in if returnsPureVar nm b then go v else go b
    NeutralExpr (Branch bs def) ->
      let arms = Array.snoc (map (\(Pair _ a) -> a) (NonEmptyArray.toArray bs)) def
          isNothingOrDiv a = alwaysDiverges a || case stripEffDefer a of
            NeutralExpr (EffectPure p) -> isMaybeNothing currentMod p
            _ -> false
          ks = Array.mapMaybe (\a -> if isNothingOrDiv a then Nothing else go a) arms
      in if Array.all (\a -> isNothingOrDiv a || isJust (go a)) arms then
           case Array.nub ks of
             [ single ] -> Just single
             _ -> Nothing
         else Nothing
    other -> case extractPeekImplCall currentMod other of
      Just pc -> localVarName pc.arr >>= \nm -> map _.elemKind (Map.lookup nm stArrs)
      Nothing -> case extractPopImplCall currentMod other of
        Just popc -> localVarName popc.arr >>= \nm -> map _.elemKind (Map.lookup nm stArrs)
        Nothing -> Nothing

extractReadOnlyBoxedPeekArr :: String -> Map String STArrInfo -> NeutralExpr -> Maybe String
extractReadOnlyBoxedPeekArr currentMod stArrs expr = go expr
  where
  go e = case stripEffDefer e of
    NeutralExpr (Branch bs def) ->
      let arms = Array.snoc (map (\(Pair _ a) -> a) (NonEmptyArray.toArray bs)) def
          isNothingArm a = case stripEffDefer a of
            NeutralExpr (EffectPure p) -> isMaybeNothing currentMod p
            _ -> false
          peekArrs = Array.mapMaybe (\a -> if isNothingArm a then Nothing else go a) arms
      in if Array.all (\a -> isNothingArm a || isJust (go a)) arms
           then case Array.nub peekArrs of
             [ arrNm ] -> Just arrNm
             _ -> Nothing
           else Nothing
    other -> do
      pc <- extractPeekImplCall currentMod other
      arrNm <- localVarName pc.arr
      stInfo <- Map.lookup arrNm stArrs
      guard (case stInfo.elemKind of
        STArrBoxed -> true
        STArrAdt _ _ _ -> true
        _ -> false)
      pure arrNm

varDeadBeforeSTArrMutation :: String -> Map String STArrInfo -> String -> String -> NeutralExpr -> Boolean
varDeadBeforeSTArrMutation currentMod stArrs arrNm targetVar expr = go expr
  where
  go e =
    if not (Set.member targetVar (freeVariables e)) then true
    else case stripEffDefer e of
      NeutralExpr (EffectPure _) -> true
      NeutralExpr (Let mbId lvl _ b) ->
        let nm = binderName mbId lvl
        in nm == targetVar || go b
      NeutralExpr (EffectBind mbId lvl v b) ->
        let nm = binderName mbId lvl
        in case extractReadOnlyBoxedPeekArr currentMod stArrs v of
             Just pArr | pArr == arrNm && not (Set.member targetVar (freeVariables v)) ->
               nm == targetVar || go b
             _ -> false
      NeutralExpr (Branch bs def) ->
        let arms = Array.snoc (map (\(Pair _ a) -> a) (NonEmptyArray.toArray bs)) def
        in Array.all go arms
      _ -> false

extractPokeVoid :: String -> NeutralExpr -> Maybe { idx :: NeutralExpr, val :: NeutralExpr, arr :: NeutralExpr }
extractPokeVoid currentMod expr = case stripEffDefer expr of
  NeutralExpr (EffectBind _ _ inner tailE) ->
    case stripEffDefer tailE of
      NeutralExpr (EffectPure _) -> extractRawPoke inner
      _ -> Nothing
  other -> extractRawPoke other
  where
  extractRawPoke e = case stripEffDefer e of
    NeutralExpr (UncurriedEffectApp fn [ idx, val, arr ])
      | directCallName currentMod fn == Just "Data_Array_ST_pokeImpl" ->
          Just { idx, val, arr }
    _ -> Nothing

matchJustPayload :: String -> NeutralExpr -> Maybe String
matchJustPayload currentMod expr = case stripCodegenWrappers expr of
  NeutralExpr (Accessor base (GetCtorField (Qualified mbMod _) _ _ (Ident cn) _ 0)) ->
    let m = case mbMod of
          Just (ModuleName mn) -> String.replaceAll (Pattern ".") (Replacement "_") mn
          Nothing -> currentMod
    in if m == "Data_Maybe" && sanitizeIdent cn == "Just" then localVarName base else Nothing
  _ -> Nothing

matchSwapTwoPokes
  :: String
  -> String
  -> String
  -> String
  -> NeutralExpr
  -> NeutralExpr
  -> NeutralExpr
  -> Maybe NeutralExpr
matchSwapTwoPokes currentMod arrNm va vb idxA idxB expr = case stripEffDefer expr of
  NeutralExpr (EffectBind _ _ p1 rest1) -> case stripEffDefer rest1 of
    NeutralExpr (EffectBind _ _ p2 rest) -> do
      pk1 <- extractPokeVoid currentMod p1
      pk2 <- extractPokeVoid currentMod p2
      guard (localVarName pk1.arr == Just arrNm && localVarName pk2.arr == Just arrNm)
      v1 <- matchJustPayload currentMod pk1.val
      v2 <- matchJustPayload currentMod pk2.val
      let fwd = v1 == vb && v2 == va && eqPureKeyExpr pk1.idx idxA && eqPureKeyExpr pk2.idx idxB
          rev = v1 == va && v2 == vb && eqPureKeyExpr pk1.idx idxB && eqPureKeyExpr pk2.idx idxA
      guard (fwd || rev)
      guard (not (Set.member va (freeVariables rest)) && not (Set.member vb (freeVariables rest)))
      pure rest
    _ -> Nothing
  _ -> Nothing

matchSTArrSwapBind
  :: String
  -> Map String STArrInfo
  -> String
  -> NeutralExpr
  -> NeutralExpr
  -> Maybe STArrSwapPlan
matchSTArrSwapBind currentMod stArrs va realVal1 body1 = do
  pc1 <- extractPeekImplCall currentMod realVal1
  arrNm <- localVarName pc1.arr
  stInfo <- Map.lookup arrNm stArrs
  guard (not stInfo.readOnly)
  case stripEffDefer body1 of
    NeutralExpr (EffectBind mbId2 lvl2 val2 body2) -> do
      let vb = binderName mbId2 lvl2
      guard (vb /= va)
      pc2 <- extractPeekImplCall currentMod (stripEffDefer val2)
      guard (localVarName pc2.arr == Just arrNm)
      guard (not (Set.member va (freeVariables pc2.idx)))
      guard (not (Set.member va (freeVariables pc1.idx)) && not (Set.member vb (freeVariables pc1.idx)))
      guard (not (Set.member vb (freeVariables pc2.idx)))
      case stripEffDefer body2 of
        NeutralExpr (Branch bs elseArm)
          | [ Pair cond thenArm ] <- NonEmptyArray.toArray bs -> do
              guard (not (Set.member va (freeVariables elseArm)) && not (Set.member vb (freeVariables elseArm)))
              guard (not (exprCallsEffect cond))
              rest <- matchSwapTwoPokes currentMod arrNm va vb pc1.idx pc2.idx thenArm
              pure { arrNm, stInfo, va, vb, idxA: pc1.idx, idxB: pc2.idx, mbCond: Just { cond, elseArm }, rest }
        other -> do
          rest <- matchSwapTwoPokes currentMod arrNm va vb pc1.idx pc2.idx other
          pure { arrNm, stInfo, va, vb, idxA: pc1.idx, idxB: pc2.idx, mbCond: Nothing, rest }
    _ -> Nothing

exprCallsEffect :: NeutralExpr -> Boolean
exprCallsEffect e = case stripCodegenWrappers e of
  NeutralExpr (EffectBind _ _ _ _) -> true
  NeutralExpr (EffectDefer _) -> true
  NeutralExpr (EffectPure _) -> true
  NeutralExpr (PrimEffect _) -> true
  NeutralExpr (UncurriedEffectApp _ _) -> true
  _ -> Array.any exprCallsEffect (exprChildren e)

binderName :: Maybe Ident -> Level -> String
binderName mbId lvl = case mbId of
  Just (Ident n) -> sanitizeIdent n
  Nothing -> "lvl_" <> show (unwrap lvl)

shiftFromPowerOfTwoMask :: Int -> Maybe Int
shiftFromPowerOfTwoMask mask = go 0 mask
  where
  go k m
    | m == 0 = Just k
    | m > 0 && mod m 2 == 1 = go (k + 1) (div m 2)
    | otherwise = Nothing
