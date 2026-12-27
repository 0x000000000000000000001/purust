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
  , varForwardedToTagOrField
  , extractForwardedUnboxedMaybe
  , resolveUnboxedMaybeEff
  , matchSTArrSwapBind
  , SameIdxScalarPokeItem
  , SameIdxScalarPokeGroup
  , matchSameIdxScalarPokeGroup
  , shiftFromPowerOfTwoMask
  ) where

import Prelude
import Control.Alternative (guard)
import Data.Array as Array
import Data.Array.NonEmpty as NonEmptyArray
import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (Maybe(..), isJust, isNothing)
import Data.Newtype (unwrap)
import Data.Set as Set
import Data.String as String
import Data.String.Pattern (Pattern(..), Replacement(..))
import Data.Tuple (Tuple(..))
import PureScript.Backend.Optimizer.CoreFn (ExprType(..), Ident(..), ModuleName(..), Qualified(..))
import PureScript.Backend.Optimizer.Semantics (NeutralExpr(..))
import PureScript.Backend.Optimizer.Syntax (BackendAccessor(..), BackendSyntax(..), Level, Pair(..))
import Purust.CodeGen.Ir.Core (alwaysDiverges, eqPureKeyExpr, extractPeekImplCall, extractPopImplCall, isMaybeNothing)
import Purust.CodeGen.Ir.FusedBranches (extractFusedPeekLet)
import Purust.CodeGen.TypeRepr (directCallName, exprChildren, freeVariables, isEffectNode, localVarName, sanitizeIdent, stArrElemType, stripCodegenWrappers)
import Purust.CodeGen.Types (STArrElemKind(..), UnboxedRetKind(..))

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

type SameIdxScalarPokeItem =
  { arrNm :: String
  , stInfo :: STArrInfo
  , letName :: String
  , valExpr :: NeutralExpr
  }

type SameIdxScalarPokeGroup =
  { idxNm :: String
  , items :: Array SameIdxScalarPokeItem
  , tailRest :: NeutralExpr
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

-- | True when `targetVar` is only forwarded via `EffectPure targetVar` into a
-- | subsequent `EffectBind` whose bound variable is inspected by tag/field
-- | (e.g. an inlined/floated `ST` helper like `top <- peek 0 h; ...; pure top`).
varForwardedToTagOrField :: (String -> NeutralExpr -> Boolean) -> String -> NeutralExpr -> Boolean
varForwardedToTagOrField usesTagOrField = go
  where
  go target e = case stripEffDefer e of
    NeutralExpr (Let mbId lvl v b) ->
      let nm = binderName mbId lvl
      in not (Set.member target (freeVariables v)) && nm /= target && go target b
    NeutralExpr (EffectBind mbId lvl v b) ->
      let nm = binderName mbId lvl
      in if returnsPureVar target v && not (Set.member target (freeVariables b)) then
           usesTagOrField nm b || go nm b
         else
           not (Set.member target (freeVariables v)) && nm /= target && go target b
    _ -> false

-- | Recognizes an effect block that unconditionally returns an already-unboxed
-- | `UnboxedMaybe` local variable via `EffectPure`.
extractForwardedUnboxedMaybe :: Map String UnboxedRetKind -> NeutralExpr -> Maybe UnboxedRetKind
extractForwardedUnboxedMaybe unboxedVars = go Set.empty
  where
  go shadowed e = case stripEffDefer e of
    NeutralExpr (EffectPure p) -> case localVarName p of
      Just nm | not (Set.member nm shadowed) -> case Map.lookup nm unboxedVars of
        Just uk@(UnboxedMaybe _) -> Just uk
        _ -> Nothing
      _ -> Nothing
    NeutralExpr (EffectBind mbId lvl _ b) -> go (Set.insert (binderName mbId lvl) shadowed) b
    NeutralExpr (Let mbId lvl _ b) -> go (Set.insert (binderName mbId lvl) shadowed) b
    _ -> Nothing

resolveUnboxedMaybeEff
  :: String
  -> Map String STArrInfo
  -> Map String UnboxedRetKind
  -> Maybe UnboxedRetKind
  -> (String -> NeutralExpr -> Boolean)
  -> String
  -> NeutralExpr
  -> NeutralExpr
  -> Maybe UnboxedRetKind
resolveUnboxedMaybeEff currentMod stArrs unboxedVars targetUnboxedRet usesTagOrField name realVal effBody =
  let
    directUse = usesTagOrField name effBody
    wantsUnboxedMaybe =
      directUse
        || varForwardedToTagOrField usesTagOrField name effBody
        || (case targetUnboxedRet of
              Just (UnboxedMaybe _) -> returnsPureVar name effBody
              _ -> false)
  in if not wantsUnboxedMaybe then Nothing
     else case extractForwardedUnboxedMaybe unboxedVars realVal of
       Just uk -> Just uk
       Nothing | isUnboxedMaybeEffExpr currentMod realVal ->
         case extractReadOnlyBoxedPeekArr currentMod stArrs realVal of
           Just arrNm | directUse && isNothing targetUnboxedRet
             && varDeadBeforeSTArrMutation currentMod stArrs arrNm name effBody ->
               case Map.lookup arrNm stArrs of
                 Just { elemKind: STArrAdt _ _ inner } -> Just (UnboxedMaybeAdtRef inner)
                 _ -> Just UnboxedMaybeRef
           _ -> case extractUnboxedMaybeElemKind currentMod stArrs realVal of
             Just ek -> Just (UnboxedMaybe (stArrElemType ek))
             Nothing -> Just (UnboxedMaybe Any)
       Nothing -> Nothing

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

peelImmediateAbsBindings :: Array NeutralExpr -> NeutralExpr -> Maybe { binds :: Array (Tuple String NeutralExpr), body :: NeutralExpr }
peelImmediateAbsBindings args0 fn0 = go args0 [] fn0
  where
  go args acc e =
    if Array.null args then Just { binds: acc, body: e }
    else case stripCodegenWrappers e of
      NeutralExpr (Abs ps inner) ->
        let pArr = NonEmptyArray.toArray ps
            len = Array.length pArr
        in if Array.length args >= len then
             let zipped = Array.zipWith (\(Tuple mbId lvl) arg -> Tuple (binderName mbId lvl) arg) pArr (Array.take len args)
             in go (Array.drop len args) (acc <> zipped) inner
           else Nothing
      NeutralExpr (UncurriedAbs ps inner) | Array.length ps == Array.length args ->
        let zipped = Array.zipWith (\(Tuple mbId lvl) arg -> Tuple (binderName mbId lvl) arg) ps args
        in Just { binds: acc <> zipped, body: inner }
      _ -> Nothing

extractUnboxedMaybeElemKind :: String -> Map String STArrInfo -> NeutralExpr -> Maybe STArrElemKind
extractUnboxedMaybeElemKind currentMod stArrs expr = go stArrs expr
  where
  bindAlias env nm valE = case localVarName valE >>= \a -> Map.lookup a env of
    Just info -> Map.insert nm info env
    Nothing -> Map.delete nm env
  go env e = case stripEffDefer e of
    NeutralExpr (App fn args) ->
      peelImmediateAbsBindings (NonEmptyArray.toArray args) fn >>= \{ binds, body } ->
        let env' = Array.foldl (\m (Tuple nm arg) -> bindAlias m nm arg) env binds
        in go env' body
    NeutralExpr (UncurriedApp fn args) ->
      peelImmediateAbsBindings args fn >>= \{ binds, body } ->
        let env' = Array.foldl (\m (Tuple nm arg) -> bindAlias m nm arg) env binds
        in go env' body
    NeutralExpr (Let mbId lvl v b) ->
      go (bindAlias env (binderName mbId lvl) v) b
    NeutralExpr (EffectBind mbId lvl v b) ->
      let nm = binderName mbId lvl
      in if returnsPureVar nm b then go env v
         else
           let env' = case stripEffDefer v of
                 NeutralExpr (EffectPure p) -> bindAlias env nm p
                 _ -> Map.delete nm env
           in go env' b
    NeutralExpr (Branch bs def) ->
      let arms = Array.snoc (map (\(Pair _ a) -> a) (NonEmptyArray.toArray bs)) def
          isNothingOrDiv a = alwaysDiverges a || case stripEffDefer a of
            NeutralExpr (EffectPure p) -> isMaybeNothing currentMod p
            _ -> false
          ks = Array.mapMaybe (\a -> if isNothingOrDiv a then Nothing else go env a) arms
      in if Array.all (\a -> isNothingOrDiv a || isJust (go env a)) arms then
           case Array.nub ks of
             [ single ] -> Just single
             _ -> Nothing
         else Nothing
    other -> case extractPeekImplCall currentMod other of
      Just pc -> localVarName pc.arr >>= \nm -> map _.elemKind (Map.lookup nm env)
      Nothing -> case extractPopImplCall currentMod other of
        Just popc -> localVarName popc.arr >>= \nm -> map _.elemKind (Map.lookup nm env)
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
  guard (not stInfo.readOnly && stInfo.elemKind /= STArrByteGuard)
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

-- | Match 1 or more consecutive same-index scalar STArray peeks on distinct
-- | mutable arrays followed by matching pokes on those exact arrays at the same
-- | index. Each item's update expression must only read its own peeked scalar
-- | (independent per-array read-modify-write), preserving exact out-of-bounds
-- | semantics even if the arrays have different lengths.
matchSameIdxScalarPokeGroup
  :: String
  -> (NeutralExpr -> Boolean)
  -> Map String STArrInfo
  -> { arr :: NeutralExpr, idx :: NeutralExpr }
  -> String
  -> { letName :: String, justVal :: NeutralExpr, nothingVal :: NeutralExpr, rest :: NeutralExpr }
  -> Maybe SameIdxScalarPokeGroup
matchSameIdxScalarPokeGroup currentMod mayThrow stArrs firstPeek firstFieldVar firstPl = do
  let
    isMutableScalar info =
      not info.readOnly && (info.elemKind == STArrInt || info.elemKind == STArrByte || info.elemKind == STArrNumber || info.elemKind == STArrBool)
  idxNm <- localVarName firstPeek.idx
  arr0 <- localVarName firstPeek.arr
  st0 <- Map.lookup arr0 stArrs
  guard (isMutableScalar st0)
  guard (localVarName firstPl.justVal == Just firstFieldVar && firstPl.letName /= idxNm && firstPl.letName /= arr0 && not (mayThrow firstPl.nothingVal))
  let
    stripEff e = case stripCodegenWrappers e of
      NeutralExpr (EffectDefer inner) -> stripEff inner
      NeutralExpr (Abs _ inner) -> stripEff inner
      NeutralExpr (UncurriedEffectAbs _ inner) -> stripEff inner
      NeutralExpr (Let ident l v innerBody) -> NeutralExpr (Let ident l v (stripEff innerBody))
      NeutralExpr (LetRec l bindings innerBody) -> NeutralExpr (LetRec l bindings (stripEff innerBody))
      other -> other
    extractPoke e = case stripEff e of
      NeutralExpr (UncurriedEffectApp fn [ iE, vE, aE ])
        | directCallName currentMod fn == Just "Data_Array_ST_pokeImpl" -> Just { iE, vE, aE }
      NeutralExpr (App fn args)
        | directCallName currentMod fn == Just "Data_Array_ST_poke"
        , [ iE, vE, aE ] <- NonEmptyArray.toArray args -> Just { iE, vE, aE }
      NeutralExpr (EffectBind bId bLvl pVal pCont) ->
        let bNm = binderName bId bLvl
            contPure = case stripCodegenWrappers pCont of
              NeutralExpr (EffectPure v) -> not (isEffectNode v) && not (mayThrow v)
              other -> not (isEffectNode other) && not (mayThrow other)
        in if not (Set.member bNm (freeVariables pCont)) && contPure then extractPoke pVal else Nothing
      _ -> Nothing
    collectPeeks acc seenArrs seenLets curE =
      if Array.length acc >= 6 then { peeks: acc, rest: curE }
      else case stripCodegenWrappers curE of
        NeutralExpr (EffectBind mbId lvl v b) ->
          let nm = binderName mbId lvl
              rv = stripEff v
              fv = "__purust_peek_" <> nm
              nextPeek = do
                pk <- extractPeekImplCall currentMod rv
                guard (localVarName pk.idx == Just idxNm)
                aNm <- localVarName pk.arr
                guard (not (Set.member aNm seenArrs))
                stInfo <- Map.lookup aNm stArrs
                guard (isMutableScalar stInfo)
                pl <- extractFusedPeekLet nm fv b
                guard (not (isEffectNode pl.justVal) && not (isEffectNode pl.nothingVal))
                guard (localVarName pl.justVal == Just fv && pl.letName /= idxNm && not (Set.member pl.letName seenLets) && not (Set.member pl.letName seenArrs) && pl.letName /= aNm)
                guard (not (mayThrow pl.nothingVal))
                pure { arrNm: aNm, stInfo, letName: pl.letName, rest: pl.rest }
          in case nextPeek of
            Just p -> collectPeeks (Array.snoc acc { arrNm: p.arrNm, stInfo: p.stInfo, letName: p.letName }) (Set.insert p.arrNm seenArrs) (Set.insert p.letName seenLets) p.rest
            Nothing -> { peeks: acc, rest: curE }
        _ -> { peeks: acc, rest: curE }
    collected = collectPeeks [ { arrNm: arr0, stInfo: st0, letName: firstPl.letName } ] (Set.singleton arr0) (Set.singleton firstPl.letName) firstPl.rest
    peekByArr = Map.fromFoldable (map (\p -> Tuple p.arrNm p) collected.peeks)
    allArrSet = Set.fromFoldable (map _.arrNm collected.peeks)
    allLetSet = Set.fromFoldable (map _.letName collected.peeks)
    n = Array.length collected.peeks
    collectPokes rem pokedArrs items curE
      | rem == 0 = Just { items, tailRest: curE }
      | otherwise = case stripCodegenWrappers curE of
          NeutralExpr (EffectBind bId bLvl pVal tRest) -> do
            let bNm = binderName bId bLvl
            guard (not (Set.member bNm (freeVariables tRest)))
            pk <- extractPoke pVal
            guard (localVarName pk.iE == Just idxNm)
            aNm <- localVarName pk.aE
            guard (not (Set.member aNm pokedArrs))
            pInfo <- Map.lookup aNm peekByArr
            let vFvs = freeVariables pk.vE
            guard (Set.isEmpty (Set.intersection allArrSet vFvs))
            guard (not (isEffectNode pk.vE) && not (mayThrow pk.vE))
            let otherLets = Set.delete pInfo.letName allLetSet
            guard (Set.isEmpty (Set.intersection otherLets vFvs))
            collectPokes (rem - 1) (Set.insert aNm pokedArrs) (Array.snoc items { arrNm: aNm, stInfo: pInfo.stInfo, letName: pInfo.letName, valExpr: pk.vE }) tRest
          _ -> Nothing
  res <- collectPokes n Set.empty [] collected.rest
  let tailFvs = freeVariables res.tailRest
  guard (Set.isEmpty (Set.intersection allLetSet tailFvs))
  pure { idxNm, items: res.items, tailRest: res.tailRest }
