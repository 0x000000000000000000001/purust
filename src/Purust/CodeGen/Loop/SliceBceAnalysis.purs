-- | Sound index offset, static-range, and alias analysis for pre-loop slice bounds-check elision.
module Purust.CodeGen.Loop.SliceBceAnalysis
  ( SliceReadScan
  , BceLimitGuard
  , sliceVarsOf
  , nonResizedSTArrVars
  , invBaseDependsOn
  , invBaseVars
  , invBaseRustExpr
  , resolveBceIndexWith
  , resolveBceIndex
  , resolveStaticRangeWith
  , refineStaticRangesForCond
  , refineSliceBceForCond
  , matchSliceReadForBce
  , matchBceTrackedLet
  , shadowSliceBce
  , updateSliceBceForLet
  , updateSliceBceForEffectBind
  , emitBceUsizeIndex
  , matchBceNoOverflowAdd
  , matchLimitGuard
  , sameLimitExpr
  , scanArmSliceReads
  , emptySliceReadScan
  , mergeSliceReadScan
  ) where

import Prelude
import Data.Array as Array
import Data.Array.NonEmpty as NonEmptyArray
import Data.Int.Bits as IntBits
import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (Maybe(..), isNothing, maybe)
import Data.Set (Set)
import Data.Set as Set
import Data.Tuple (Tuple(..))
import PureScript.Backend.Optimizer.CoreFn (Literal(..))
import PureScript.Backend.Optimizer.Semantics (NeutralExpr(..))
import PureScript.Backend.Optimizer.Syntax (BackendEffect(..), BackendOperator(..), BackendOperator2(..), BackendOperatorNum(..), BackendOperatorOrd(..), BackendSyntax(..), Pair(..))
import Purust.CodeGen.TypeRepr (directCallName, exprChildren, freeVariables, localIdentOf, localVarName, stripCodegenWrappers)
import Purust.CodeGen.Types (ReuseContext, STArrElemKind(..), SliceBceContext, SliceBceIdx, SliceBceInvBase(..))

type SliceReadScan =
  { affine :: Map (Tuple String (Tuple (Tuple String Int) (Maybe SliceBceInvBase))) { minOff :: Int, maxOff :: Int, maxAdjOff :: Int }
  , static :: Map String Int
  , maxGuardK :: Int
  }

type BceLimitGuard =
  { idxVar :: String
  , limit :: NeutralExpr
  , adj :: Int
  , inv :: Boolean
  , maxGuardK :: Int
  , restCond :: Maybe NeutralExpr
  }

emptySliceReadScan :: SliceReadScan
emptySliceReadScan = { affine: Map.empty, static: Map.empty, maxGuardK: 0 }

mergeSliceReadScan :: SliceReadScan -> SliceReadScan -> SliceReadScan
mergeSliceReadScan a b =
  { affine: Map.unionWith
      (\x y -> { minOff: min x.minOff y.minOff, maxOff: max x.maxOff y.maxOff, maxAdjOff: max x.maxAdjOff y.maxAdjOff })
      a.affine b.affine
  , static: Map.unionWith max a.static b.static
  , maxGuardK: max a.maxGuardK b.maxGuardK
  }

sliceVarsOf :: ReuseContext -> Map String String
sliceVarsOf r =
  Map.unions
    [ r.intArraySliceVars
    , r.numArraySliceVars
    , r.f32ArraySliceVars
    , r.boxedArraySliceVars
    , r.asciiStrByteSliceVars
    , map _.sliceVar r.flatRecSliceVars
    ]

-- | Collect locked `intSTArrVars` (excluding `STArrByteGuard`) whose length
-- | cannot change during `roots` (every mention is a direct `peek`/`poke`/
-- | `Partial.peek`/`Partial.poke`/`length` with no `push`/`pop`/`splice` or
-- | escaping call), making pre-loop slice BCE sound on their backing `Vec`/slice.
nonResizedSTArrVars :: String -> ReuseContext -> Array NeutralExpr -> Map String String
nonResizedSTArrVars currentMod r roots =
  if Map.isEmpty r.intSTArrVars then Map.empty
  else
    let
      candidates = Map.filter (\st -> st.elemKind /= STArrByteGuard) r.intSTArrVars
      okVar arrNm = Array.all (go arrNm) roots
      checkSTCall arrNm fn argsArr = case directCallName currentMod fn, argsArr of
        Just "Data_Array_ST_length", [ aE ] | localVarName aE == Just arrNm -> true
        Just "Data_Array_ST_lengthImpl", [ aE ] | localVarName aE == Just arrNm -> true
        Just "Data_Array_ST_Partial_peek", [ iE, aE ] | localVarName aE == Just arrNm -> go arrNm iE
        Just "Data_Array_ST_Partial_peek", [ dE, iE, aE ] | localVarName aE == Just arrNm -> go arrNm dE && go arrNm iE
        Just "Data_Array_ST_Partial_peekImpl", [ iE, aE ] | localVarName aE == Just arrNm -> go arrNm iE
        Just "Data_Array_ST_peek", [ iE, aE ] | localVarName aE == Just arrNm -> go arrNm iE
        Just "Data_Array_ST_peekImpl", [ jE, nE, iE, aE ] | localVarName aE == Just arrNm -> go arrNm jE && go arrNm nE && go arrNm iE
        Just "Data_Array_ST_poke", [ iE, vE, aE ] | localVarName aE == Just arrNm -> go arrNm iE && go arrNm vE
        Just "Data_Array_ST_pokeImpl", [ iE, vE, aE ] | localVarName aE == Just arrNm -> go arrNm iE && go arrNm vE
        Just "Data_Array_ST_Partial_poke", [ iE, vE, aE ] | localVarName aE == Just arrNm -> go arrNm iE && go arrNm vE
        Just "Data_Array_ST_Partial_poke", [ dE, iE, vE, aE ] | localVarName aE == Just arrNm -> go arrNm dE && go arrNm iE && go arrNm vE
        Just "Data_Array_ST_Partial_pokeImpl", [ iE, vE, aE ] | localVarName aE == Just arrNm -> go arrNm iE && go arrNm vE
        _, _ -> go arrNm fn && Array.all (go arrNm) argsArr
      go arrNm e@(NeutralExpr syn) =
        if not (Set.member arrNm (freeVariables e)) then true
        else case syn of
          Local mbId lvl -> localIdentOf mbId lvl /= arrNm
          Let mbId lvl val body -> go arrNm val && (localIdentOf mbId lvl == arrNm || go arrNm body)
          EffectBind mbId lvl val body -> go arrNm val && (localIdentOf mbId lvl == arrNm || go arrNm body)
          EffectDefer inner -> go arrNm inner
          UncurriedEffectAbs [] inner -> go arrNm inner
          App fn args -> checkSTCall arrNm fn (NonEmptyArray.toArray args)
          UncurriedApp fn args -> checkSTCall arrNm fn args
          UncurriedEffectApp fn args -> checkSTCall arrNm fn args
          Abs _ _ -> false
          UncurriedAbs _ _ -> false
          UncurriedEffectAbs _ _ -> false
          LetRec _ _ _ -> false
          _ -> Array.all (go arrNm) (exprChildren e)
    in Map.fromFoldable $ Array.mapMaybe (\(Tuple nm st) ->
         if okVar nm then Just (Tuple nm st.vecVar) else Nothing
       ) (Map.toUnfoldable candidates :: Array _)

invBaseDependsOn :: String -> SliceBceInvBase -> Boolean
invBaseDependsOn s = case _ of
  BceInvVar b -> b == s
  BceInvDiff b d -> b == s || d == s
  BceInvSum b d -> b == s || d == s
  BceInvNeg d -> d == s

invBaseVars :: SliceBceInvBase -> Array String
invBaseVars = case _ of
  BceInvVar b -> [ b ]
  BceInvDiff b d -> [ b, d ]
  BceInvSum b d -> [ b, d ]
  BceInvNeg d -> [ d ]

invBaseRustExpr :: (String -> String) -> SliceBceInvBase -> String
invBaseRustExpr asI64 = case _ of
  BceInvVar b -> asI64 b
  BceInvDiff b d -> "(" <> asI64 b <> " - " <> asI64 d <> ")"
  BceInvSum b d -> "(" <> asI64 b <> " + " <> asI64 d <> ")"
  BceInvNeg d -> "(-" <> asI64 d <> ")"

resolveBceIndexWith
  :: Set String
  -> Set String
  -> Map String SliceBceIdx
  -> NeutralExpr
  -> Maybe SliceBceIdx
resolveBceIndexWith ivVars invVars aliases = go
  where
  checkOff n = if n >= (-64) && n <= 64 then Just n else Nothing
  addInvBase base bv = case base of
    Nothing -> Just (BceInvVar bv)
    Just (BceInvVar b0) -> Just (BceInvSum b0 bv)
    _ -> Nothing
  subInvBase base bv = case base of
    Nothing -> Just (BceInvNeg bv)
    Just (BceInvVar b0) -> Just (BceInvDiff b0 bv)
    _ -> Nothing
  go e = case stripCodegenWrappers e of
    NeutralExpr (Local _ _) -> case localVarName e of
      Just nm | Set.member nm ivVars -> Just { iv: nm, scale: 1, base: Nothing, off: 0 }
      Just nm -> Map.lookup nm aliases
      Nothing -> Nothing
    NeutralExpr (PrimOp (Op2 OpIntBitShiftLeft a b)) ->
      case go a, stripCodegenWrappers b of
        Just ra, NeutralExpr (Lit (LitInt s))
          | isNothing ra.base && ra.off == 0 && s >= 1 && s <= 4 ->
              let factor = case s of
                    1 -> 2
                    2 -> 4
                    3 -> 8
                    _ -> 16
                  sc = ra.scale * factor
              in if sc <= 16 then Just (ra { scale = sc }) else Nothing
        _, _ -> Nothing
    NeutralExpr (PrimOp (Op2 (OpIntNum OpMultiply) a b)) ->
      let tryMul x y = case go x, stripCodegenWrappers y of
            Just rx, NeutralExpr (Lit (LitInt m))
              | isNothing rx.base && rx.off == 0 && m >= 2 && m <= 16 && rx.scale * m <= 16 ->
                  Just (rx { scale = rx.scale * m })
            _, _ -> Nothing
      in case tryMul a b of
        Just r -> Just r
        Nothing -> tryMul b a
    NeutralExpr (PrimOp (Op2 (OpIntNum OpAdd) a b)) ->
      case go a, stripCodegenWrappers b of
        Just ra, NeutralExpr (Lit (LitInt k)) -> map (\o -> ra { off = o }) (checkOff (ra.off + k))
        Just ra, _ -> case localVarName b of
          Just bv | Set.member bv invVars -> map (\nb -> ra { base = Just nb }) (addInvBase ra.base bv)
          _ -> Nothing
        Nothing, _ -> case stripCodegenWrappers a, go b of
          NeutralExpr (Lit (LitInt k)), Just rb -> map (\o -> rb { off = o }) (checkOff (k + rb.off))
          _, Just rb -> case localVarName a of
            Just bv | Set.member bv invVars -> map (\nb -> rb { base = Just nb }) (addInvBase rb.base bv)
            _ -> Nothing
          _, _ -> Nothing
    NeutralExpr (PrimOp (Op2 (OpIntNum OpSubtract) a b)) ->
      case go a, stripCodegenWrappers b of
        Just ra, NeutralExpr (Lit (LitInt k)) -> map (\o -> ra { off = o }) (checkOff (ra.off - k))
        Just ra, _ -> case localVarName b of
          Just bv | Set.member bv invVars -> map (\nb -> ra { base = Just nb }) (subInvBase ra.base bv)
          _ -> Nothing
        _, _ -> Nothing
    _ -> Nothing

resolveBceIndex :: SliceBceContext -> NeutralExpr -> Maybe SliceBceIdx
resolveBceIndex bce = resolveBceIndexWith (Set.insert bce.idxVar bce.coVars) bce.invVars bce.aliases

pow2ShiftMask :: Int -> Maybe Int
pow2ShiftMask s
  | s < 16 || s > 31 = Nothing
  | otherwise = Just (go (32 - s) 1 - 1)
  where
  go 0 acc = acc
  go n acc = go (n - 1) (acc * 2)

resolveStaticRangeWith :: Map String { lo :: Int, hi :: Int } -> NeutralExpr -> Maybe { lo :: Int, hi :: Int }
resolveStaticRangeWith staticVars = go
  where
  maxBound = 1048576
  go e = case stripCodegenWrappers e of
    NeutralExpr (Lit (LitInt k)) | k >= 0 && k <= maxBound -> Just { lo: k, hi: k }
    NeutralExpr (Local _ _) -> do
      rg <- localVarName e >>= flip Map.lookup staticVars
      if rg.lo >= 0 && rg.lo <= rg.hi && rg.hi <= maxBound then Just rg else Nothing
    NeutralExpr (PrimOp (Op2 OpIntBitAnd a b)) ->
      let maskLit x = case stripCodegenWrappers x of
            NeutralExpr (Lit (LitInt m)) | m >= 0 && m <= 65535 -> Just { lo: 0, hi: m }
            _ -> Nothing
      in case maskLit a of
        Just r -> Just r
        Nothing -> maskLit b
    NeutralExpr (PrimOp (Op2 OpIntBitZeroFillShiftRight a b)) ->
      case stripCodegenWrappers b of
        NeutralExpr (Lit (LitInt s)) | s >= 0 && s <= 31 ->
          case go a of
            Just ra | ra.lo >= 0 && ra.lo <= ra.hi ->
              Just { lo: IntBits.zshr ra.lo s, hi: IntBits.zshr ra.hi s }
            _ -> map (\m -> { lo: 0, hi: m }) (pow2ShiftMask s)
        _ -> Nothing
    NeutralExpr (PrimOp (Op2 (OpIntNum OpMod) _ b)) ->
      case stripCodegenWrappers b of
        NeutralExpr (Lit (LitInt m)) | m >= 1 && m <= 65535 -> Just { lo: 0, hi: m - 1 }
        _ -> Nothing
    NeutralExpr (PrimOp (Op2 (OpIntNum OpAdd) a b)) -> do
      ra <- go a
      rb <- go b
      if ra.lo >= 0 && rb.lo >= 0 && ra.hi + rb.hi <= maxBound
        then Just { lo: ra.lo + rb.lo, hi: ra.hi + rb.hi }
        else Nothing
    NeutralExpr (PrimOp (Op2 (OpIntNum OpSubtract) a b)) -> do
      ra <- go a
      rb <- go b
      if ra.lo >= rb.hi && ra.hi <= maxBound
        then Just { lo: ra.lo - rb.hi, hi: ra.hi - rb.lo }
        else Nothing
    _ -> Nothing

-- | Refine known non-negative integer ranges under a dominating branch condition
-- | (or its negation when `neg == true` on a single-branch `else` arm).
refineStaticRangesForCond :: Boolean -> NeutralExpr -> Map String { lo :: Int, hi :: Int } -> Map String { lo :: Int, hi :: Int }
refineStaticRangesForCond neg cond m0 = go neg cond m0
  where
  maxInt = 2147483647
  tightenHi nm k m = case Map.lookup nm m of
    Just rg -> Map.insert nm (rg { hi = min rg.hi k }) m
    Nothing -> m
  tightenLo nm k m =
    if k < 0 then m
    else case Map.lookup nm m of
      Just rg -> Map.insert nm (rg { lo = max rg.lo k }) m
      Nothing -> Map.insert nm { lo: k, hi: maxInt } m
  tightenEq nm k m =
    if k >= 0 && k <= 1048576 then
      case Map.lookup nm m of
        Just rg -> Map.insert nm { lo: max rg.lo k, hi: min rg.hi k } m
        Nothing -> Map.insert nm { lo: k, hi: k } m
    else m
  applyOrd op nm k m = case op of
    OpLte -> tightenHi nm k m
    OpLt | k > -maxInt -> tightenHi nm (k - 1) m
    OpGte -> tightenLo nm k m
    OpGt | k < maxInt -> tightenLo nm (k + 1) m
    OpEq -> tightenEq nm k m
    _ -> m
  flipOrd = case _ of
    OpLt -> OpGt
    OpGt -> OpLt
    OpLte -> OpGte
    OpGte -> OpLte
    OpEq -> OpEq
    OpNotEq -> OpNotEq
  negOrd = case _ of
    OpLt -> OpGte
    OpLte -> OpGt
    OpGt -> OpLte
    OpGte -> OpLt
    OpEq -> OpNotEq
    OpNotEq -> OpEq
  go isNeg e m = case stripCodegenWrappers e of
    NeutralExpr (PrimOp (Op2 OpBooleanAnd a b)) | not isNeg ->
      go false b (go false a m)
    NeutralExpr (PrimOp (Op2 (OpIntOrd op) a b)) ->
      let effOp = if isNeg then negOrd op else op
      in case localVarName a, stripCodegenWrappers b of
        Just nm, NeutralExpr (Lit (LitInt k)) -> applyOrd effOp nm k m
        _, _ -> case stripCodegenWrappers a, localVarName b of
          NeutralExpr (Lit (LitInt k)), Just nm -> applyOrd (flipOrd effOp) nm k m
          _, _ -> m
    _ -> m

matchSliceReadForBce :: String -> NeutralExpr -> Maybe { arrNm :: String, idxE :: NeutralExpr }
matchSliceReadForBce currentMod e = case stripCodegenWrappers e of
  NeutralExpr (PrimOp (Op2 OpArrayIndex arrE idxE)) ->
    map (\arrNm -> { arrNm, idxE }) (localVarName arrE)
  NeutralExpr (App fn args)
    | directCallName currentMod fn == Just "Data_Array_unsafeIndexImpl"
    , [ arrE, idxE ] <- NonEmptyArray.toArray args ->
        map (\arrNm -> { arrNm, idxE }) (localVarName arrE)
  NeutralExpr (UncurriedApp fn [ arrE, idxE ])
    | directCallName currentMod fn == Just "Data_Array_unsafeIndexImpl" ->
        map (\arrNm -> { arrNm, idxE }) (localVarName arrE)
  NeutralExpr (App fn args)
    | directCallName currentMod fn == Just "Data_Array_unsafeIndex"
    , [ _, arrE, idxE ] <- NonEmptyArray.toArray args ->
        map (\arrNm -> { arrNm, idxE }) (localVarName arrE)
  _ -> Nothing

matchBceDiff :: NeutralExpr -> Maybe { lhs :: String, rhs :: String }
matchBceDiff e = case stripCodegenWrappers e of
  NeutralExpr (PrimOp (Op2 (OpIntNum OpSubtract) a b)) ->
    case localVarName a, localVarName b of
      Just lhs, Just rhs | lhs /= rhs -> Just { lhs, rhs }
      _, _ -> Nothing
  _ -> Nothing

matchBceTrackedLet :: String -> NeutralExpr -> Maybe Unit
matchBceTrackedLet currentMod val = case matchSliceReadForBce currentMod val of
  Just _ -> Just unit
  Nothing -> map (\_ -> unit) (matchBceDiff val)

refineSliceBceForCond :: Boolean -> NeutralExpr -> SliceBceContext -> SliceBceContext
refineSliceBceForCond initNeg cond bce0 =
  let bce1 = bce0 { staticRangeVars = refineStaticRangesForCond initNeg cond bce0.staticRangeVars }
      flipOrd = case _ of
        OpLt -> OpGt
        OpLte -> OpGte
        OpGt -> OpLt
        OpGte -> OpLte
        OpEq -> OpEq
        OpNotEq -> OpNotEq
      negOrd = case _ of
        OpLt -> OpGte
        OpLte -> OpGt
        OpGt -> OpLte
        OpGte -> OpLt
        OpEq -> OpNotEq
        OpNotEq -> OpEq
      promoteBounded v coVar bce =
        if v == coVar || not (Set.member v bce.nonNegVars) || not (Set.member coVar bce.coVars) || Set.member v bce.coVars then bce
        else
          let extra = Array.mapMaybe (\(Tuple (Tuple arrNm (Tuple (Tuple iv sc) mbB)) pr) ->
                if iv == coVar && sc == 1 && isNothing mbB && pr.minOff >= 0 then
                  Just (Tuple (Tuple arrNm (Tuple (Tuple v 1) Nothing)) pr)
                else Nothing
              ) (Map.toUnfoldable bce.provenAffine :: Array (Tuple (Tuple String (Tuple (Tuple String Int) (Maybe SliceBceInvBase))) { minOff :: Int, maxOff :: Int, baseVar :: Maybe String }))
          in if Array.null extra then bce
             else bce
               { coVars = Set.insert v bce.coVars
               , provenAffine = Map.union bce.provenAffine (Map.fromFoldable extra)
               }
      applyCmp effOp a b bce =
        let applyNorm op x y b0 =
              let b1 = case localVarName x, stripCodegenWrappers y of
                    Just v, NeutralExpr (Lit (LitInt k)) ->
                      case op of
                        OpGte | k >= 0 -> b0 { nonNegVars = Set.insert v b0.nonNegVars }
                        OpGt | k >= -1 -> b0 { nonNegVars = Set.insert v b0.nonNegVars }
                        OpEq | k >= 0 -> b0 { nonNegVars = Set.insert v b0.nonNegVars }
                        _ -> b0
                    Just v, _ -> case localVarName y of
                      Just yNm ->
                        let bNn = if Set.member yNm b0.nonNegVars && (op == OpGte || op == OpGt || op == OpEq)
                                  then b0 { nonNegVars = Set.insert v b0.nonNegVars }
                                  else b0
                        in if (op == OpLt || op == OpLte) && Set.member yNm bNn.coVars
                           then promoteBounded v yNm bNn
                           else bNn
                      Nothing -> b0
                    _, _ -> b0
              in case op, stripCodegenWrappers y of
                OpGt, NeutralExpr (Lit (LitInt 0)) ->
                  case matchBceDiff x of
                    Just d -> promoteBounded d.rhs d.lhs b1
                    Nothing -> case localVarName x >>= flip Map.lookup b1.diffAliases of
                      Just d -> promoteBounded d.rhs d.lhs b1
                      Nothing -> b1
                OpGte, NeutralExpr (Lit (LitInt 0)) ->
                  case matchBceDiff x of
                    Just d -> promoteBounded d.rhs d.lhs b1
                    Nothing -> case localVarName x >>= flip Map.lookup b1.diffAliases of
                      Just d -> promoteBounded d.rhs d.lhs b1
                      Nothing -> b1
                _, _ -> b1
        in applyNorm (flipOrd effOp) b a (applyNorm effOp a b bce)
      go isNeg e bce = case stripCodegenWrappers e of
        NeutralExpr (PrimOp (Op2 OpBooleanAnd l r)) | not isNeg -> go false r (go false l bce)
        NeutralExpr (PrimOp (Op2 OpBooleanOr l r)) | isNeg -> go true r (go true l bce)
        NeutralExpr (PrimOp (Op2 (OpIntOrd op) a b)) ->
          applyCmp (if isNeg then negOrd op else op) a b bce
        _ -> bce
  in go initNeg cond bce1

shadowSliceBce :: String -> SliceBceContext -> Maybe SliceBceContext
shadowSliceBce s bce =
  if s == bce.idxVar || Set.member s bce.coVars then Nothing
  else Just $ bce
    { invVars = Set.delete s bce.invVars
    , nonOverflowVars = Set.delete s bce.nonOverflowVars
    , aliases = Map.filter (\idx -> idx.iv /= s && not (maybe false (invBaseDependsOn s) idx.base)) (Map.delete s bce.aliases)
    , staticRangeVars = Map.delete s bce.staticRangeVars
    , provenAffine = Map.filterWithKey (\(Tuple arrNm (Tuple (Tuple iv _) mbBase)) _ ->
        arrNm /= s && iv /= s && not (maybe false (invBaseDependsOn s) mbBase)) bce.provenAffine
    , provenStatic = Map.delete s bce.provenStatic
    , readAliases = Map.filter (\ra -> ra.arrNm /= s && not (Set.member s (freeVariables ra.idxE))) (Map.delete s bce.readAliases)
    , diffAliases = Map.filter (\d -> d.lhs /= s && d.rhs /= s) (Map.delete s bce.diffAliases)
    , nonNegVars = Set.delete s bce.nonNegVars
    , provenSum = Map.filterWithKey (\(Tuple arrNm (Tuple v1 v2)) _ -> arrNm /= s && v1 /= s && v2 /= s) bce.provenSum
    , boundedRefSums = Map.delete s (map (Array.filter (\br -> br.arrNm /= s && br.baseVar /= s)) bce.boundedRefSums)
    }

updateSliceBceForLet :: String -> String -> NeutralExpr -> SliceBceContext -> Maybe SliceBceContext
updateSliceBceForLet currentMod name val bce =
  let mbIdx = resolveBceIndex bce val
      mbStatic = resolveStaticRangeWith bce.staticRangeVars val
      mbRead = matchSliceReadForBce currentMod val
      mbDiff = matchBceDiff val
  in shadowSliceBce name bce <#> \bce1 ->
    let aliases' = case mbIdx of
          Just idx | idx.iv /= name && not (maybe false (invBaseDependsOn name) idx.base) ->
            Map.insert name idx bce1.aliases
          _ -> bce1.aliases
        static' = case mbStatic of
          Just rg -> Map.insert name rg bce1.staticRangeVars
          Nothing -> bce1.staticRangeVars
        reads' = case mbRead of
          Just ra | ra.arrNm /= name && not (Set.member name (freeVariables ra.idxE)) ->
            Map.insert name ra bce1.readAliases
          _ -> bce1.readAliases
        diffs' = case mbDiff of
          Just d | d.lhs /= name && d.rhs /= name -> Map.insert name d bce1.diffAliases
          _ -> bce1.diffAliases
    in bce1 { aliases = aliases', staticRangeVars = static', readAliases = reads', diffAliases = diffs' }

updateSliceBceForEffectBind :: String -> String -> NeutralExpr -> SliceBceContext -> Maybe SliceBceContext
updateSliceBceForEffectBind currentMod name realVal bce =
  let matchRef e = case stripCodegenWrappers e of
        NeutralExpr (EffectDefer inner) -> matchRef inner
        NeutralExpr (PrimEffect (EffectRefRead refE)) -> localVarName refE
        NeutralExpr (App fn args)
          | directCallName currentMod fn == Just "Control_Monad_ST_Internal_read"
          , [ refE ] <- NonEmptyArray.toArray args -> localVarName refE
        NeutralExpr (UncurriedEffectApp fn [ refE ])
          | directCallName currentMod fn == Just "Control_Monad_ST_Internal_read" -> localVarName refE
        _ -> Nothing
      mbEntries = if Map.isEmpty bce.boundedRefSums then Nothing else matchRef realVal >>= flip Map.lookup bce.boundedRefSums
  in shadowSliceBce name bce <#> \bce1 ->
    case mbEntries of
      Just entries | name /= "_" ->
        let added = Map.fromFoldable (map (\br -> Tuple (Tuple br.arrNm (Tuple br.baseVar name)) { minOff: br.minOff, maxOff: br.maxOff }) entries)
        in bce1 { provenSum = Map.union bce1.provenSum added }
      _ -> bce1

emitBceUsizeIndex :: Set String -> SliceBceContext -> String -> NeutralExpr -> Maybe String
emitBceUsizeIndex int32s bce arrNm idxExpr =
  case resolveBceIndex bce idxExpr of
    Just idx ->
      case Map.lookup (Tuple arrNm (Tuple (Tuple idx.iv idx.scale) idx.base)) bce.provenAffine of
        Just pr | idx.off >= pr.minOff && idx.off <= pr.maxOff ->
          case pr.baseVar of
            Nothing ->
              let ivU = if idx.scale == 1 then "(" <> idx.iv <> " as usize)"
                        else "((" <> idx.iv <> " as usize) * " <> show idx.scale <> "_usize)"
              in Just $ if idx.off == 0 then ivU
                   else if idx.off > 0 then "(" <> ivU <> " + " <> show idx.off <> "_usize)"
                   else "(" <> ivU <> " - " <> show (-idx.off) <> "_usize)"
            Just bv ->
              let raw64 = if Set.member idx.iv int32s then "(" <> idx.iv <> " as i64)" else idx.iv
                  iv64 = if idx.scale == 1 then raw64 else "(" <> raw64 <> " * " <> show idx.scale <> "_i64)"
              in Just $ if idx.off == 0 then "((" <> bv <> " + " <> iv64 <> ") as usize)"
                   else if idx.off > 0 then "((" <> bv <> " + " <> iv64 <> " + " <> show idx.off <> "_i64) as usize)"
                   else "((" <> bv <> " + " <> iv64 <> " - " <> show (-idx.off) <> "_i64) as usize)"
        _ -> checkSumOrStatic
    Nothing -> checkSumOrStatic
  where
  matchSumWithOff e = case stripCodegenWrappers e of
    NeutralExpr (PrimOp (Op2 (OpIntNum OpAdd) a b)) ->
      case localVarName a, localVarName b of
        Just v1, Just v2 -> Just { v1, v2, off: 0 }
        _, _ -> case stripCodegenWrappers b of
          NeutralExpr (Lit (LitInt k)) -> matchSumWithOff a <#> \r -> r { off = r.off + k }
          _ -> case stripCodegenWrappers a of
            NeutralExpr (Lit (LitInt k)) -> matchSumWithOff b <#> \r -> r { off = r.off + k }
            _ -> Nothing
    NeutralExpr (PrimOp (Op2 (OpIntNum OpSubtract) a b)) ->
      case stripCodegenWrappers b of
        NeutralExpr (Lit (LitInt k)) -> matchSumWithOff a <#> \r -> r { off = r.off - k }
        _ -> Nothing
    _ -> Nothing
  checkSumOrStatic =
    let sumHit = if Map.isEmpty bce.provenSum then Nothing else do
          s <- matchSumWithOff idxExpr
          let lookupPair x y = Map.lookup (Tuple arrNm (Tuple x y)) bce.provenSum
          pr <- case lookupPair s.v1 s.v2 of
            Just p -> Just p
            Nothing -> lookupPair s.v2 s.v1
          if s.off >= pr.minOff && s.off <= pr.maxOff then
            let v1s = if Set.member s.v1 int32s then "(" <> s.v1 <> " as i64)" else s.v1
                v2s = if Set.member s.v2 int32s then "(" <> s.v2 <> " as i64)" else s.v2
                offStr = if s.off == 0 then "" else if s.off > 0 then " + " <> show s.off <> "_i64" else " - " <> show (-s.off) <> "_i64"
            in Just ("((" <> v1s <> " + " <> v2s <> offStr <> ") as usize)")
          else Nothing
    in case sumHit of
      Just u -> Just u
      Nothing -> case resolveStaticRangeWith bce.staticRangeVars idxExpr, Map.lookup arrNm bce.provenStatic of
        Just rg, Just maxIdx | rg.lo >= 0 && rg.hi <= maxIdx -> Just "__BCE_STATIC__"
        _, _ -> Nothing

matchBceNoOverflowAdd :: Set String -> SliceBceContext -> NeutralExpr -> NeutralExpr -> Maybe String
matchBceNoOverflowAdd int32s bce a b =
  let tryPair varE litE = case localVarName varE, stripCodegenWrappers litE of
        Just v, NeutralExpr (Lit (LitInt k))
          | Set.member v bce.nonOverflowVars && k >= 0 && k <= bce.maxSafeStep ->
              if Set.member v int32s then Nothing
              else Just ("(" <> v <> " + " <> show k <> "_i64)")
        _, _ -> Nothing
  in case tryPair a b of
    Just s -> Just s
    Nothing -> tryPair b a

matchLimitGuard :: Set String -> Set String -> NeutralExpr -> Maybe BceLimitGuard
matchLimitGuard candIdxVars invVars = go
  where
  isPureLimit e = case stripCodegenWrappers e of
    NeutralExpr (Lit (LitInt n)) -> n >= 0 && n <= 2147483000
    _ -> case localVarName e of
      Just v -> Set.member v invVars
      Nothing -> false
  matchIdxPlusK e = case stripCodegenWrappers e of
    NeutralExpr (Local _ _) -> case localVarName e of
      Just v | Set.member v candIdxVars -> Just { idxVar: v, k: 0 }
      _ -> Nothing
    NeutralExpr (PrimOp (Op2 (OpIntNum OpAdd) a b)) ->
      case localVarName a, stripCodegenWrappers b of
        Just v, NeutralExpr (Lit (LitInt k)) | Set.member v candIdxVars && k >= 0 && k <= 64 -> Just { idxVar: v, k }
        _, _ -> case stripCodegenWrappers a, localVarName b of
          NeutralExpr (Lit (LitInt k)), Just v | Set.member v candIdxVars && k >= 0 && k <= 64 -> Just { idxVar: v, k }
          _, _ -> Nothing
    _ -> Nothing
  matchCmp op a b = case matchIdxPlusK a, isPureLimit b, matchIdxPlusK b, isPureLimit a of
    Just lhs, true, _, _ -> case op of
      OpLt -> Just { idxVar: lhs.idxVar, limit: b, adj: -lhs.k - 1, inv: false, maxGuardK: lhs.k, restCond: Nothing }
      OpLte -> Just { idxVar: lhs.idxVar, limit: b, adj: -lhs.k, inv: false, maxGuardK: lhs.k, restCond: Nothing }
      OpGte -> Just { idxVar: lhs.idxVar, limit: b, adj: -lhs.k - 1, inv: true, maxGuardK: lhs.k, restCond: Nothing }
      OpGt -> Just { idxVar: lhs.idxVar, limit: b, adj: -lhs.k, inv: true, maxGuardK: lhs.k, restCond: Nothing }
      _ -> Nothing
    _, _, Just rhs, true -> case op of
      OpGt -> Just { idxVar: rhs.idxVar, limit: a, adj: -rhs.k - 1, inv: false, maxGuardK: rhs.k, restCond: Nothing }
      OpGte -> Just { idxVar: rhs.idxVar, limit: a, adj: -rhs.k, inv: false, maxGuardK: rhs.k, restCond: Nothing }
      OpLte -> Just { idxVar: rhs.idxVar, limit: a, adj: -rhs.k - 1, inv: true, maxGuardK: rhs.k, restCond: Nothing }
      OpLt -> Just { idxVar: rhs.idxVar, limit: a, adj: -rhs.k, inv: true, maxGuardK: rhs.k, restCond: Nothing }
      _ -> Nothing
    _, _, _, _ -> Nothing
  go e = case stripCodegenWrappers e of
    NeutralExpr (PrimOp (Op2 (OpIntOrd op) a b)) -> matchCmp op a b
    NeutralExpr (PrimOp (Op2 OpBooleanAnd a b)) ->
      case go a of
        Just g | not g.inv && isNothing g.restCond -> Just (g { restCond = Just b })
        _ -> Nothing
    _ -> Nothing

sameLimitExpr :: NeutralExpr -> NeutralExpr -> Boolean
sameLimitExpr a b = case stripCodegenWrappers a, stripCodegenWrappers b of
  NeutralExpr (Lit (LitInt x)), NeutralExpr (Lit (LitInt y)) -> x == y
  _, _ -> case localVarName a, localVarName b of
    Just x, Just y -> x == y
    _, _ -> false

scanArmSliceReads
  :: String
  -> Map String String
  -> Set String
  -> Set String
  -> Maybe { idxVar :: String, limit :: NeutralExpr }
  -> Int
  -> NeutralExpr
  -> SliceReadScan
scanArmSliceReads currentMod sliceMap0 ivVars0 invVars0 outerGuard armAdj0 =
  go sliceMap0 ivVars0 invVars0 Map.empty Map.empty armAdj0
  where
  guardActive ivs invs = case outerGuard of
    Nothing -> Nothing
    Just og ->
      let limOk = case localVarName og.limit of
            Just lv -> Set.member lv invs
            Nothing -> true
      in if Set.member og.idxVar ivs && limOk then Just og else Nothing
  extractTighterPos og invs = goC
    where
    goC e = case stripCodegenWrappers e of
      NeutralExpr (PrimOp (Op2 OpBooleanAnd a b)) ->
        case goC a, goC b of
          Just ra, Just rb -> Just { adj: min ra.adj rb.adj, maxK: max ra.maxK rb.maxK }
          Just ra, Nothing -> Just ra
          Nothing, Just rb -> Just rb
          Nothing, Nothing -> Nothing
      _ -> case matchLimitGuard (Set.singleton og.idxVar) invs e of
        Just g | not g.inv && g.idxVar == og.idxVar && sameLimitExpr g.limit og.limit ->
          Just { adj: g.adj, maxK: g.maxGuardK }
        _ -> Nothing
  extractTighterInv og invs e = case matchLimitGuard (Set.singleton og.idxVar) invs e of
    Just g | g.inv && isNothing g.restCond && g.idxVar == og.idxVar && sameLimitExpr g.limit og.limit ->
      Just { adj: g.adj, maxK: g.maxGuardK }
    _ -> Nothing
  recordRead slices ivs invs aliases staticVars curAdj arrE idxE =
    let sub = mergeSliceReadScan (go slices ivs invs aliases staticVars curAdj arrE) (go slices ivs invs aliases staticVars curAdj idxE)
        here = case localVarName arrE of
          Just arrNm | Map.member arrNm slices ->
            case resolveBceIndexWith ivs invs aliases idxE of
              Just idx ->
                emptySliceReadScan
                  { affine = Map.singleton (Tuple arrNm (Tuple (Tuple idx.iv idx.scale) idx.base)) { minOff: idx.off, maxOff: idx.off, maxAdjOff: idx.scale * curAdj + idx.off } }
              Nothing -> case resolveStaticRangeWith staticVars idxE of
                Just rg | rg.lo >= 0 && rg.lo <= rg.hi -> emptySliceReadScan { static = Map.singleton arrNm rg.hi }
                _ -> emptySliceReadScan
          _ -> emptySliceReadScan
    in mergeSliceReadScan sub here
  go slices ivs invs aliases staticVars curAdj e@(NeutralExpr syn) = case syn of
    PrimOp (Op2 OpArrayIndex arrE idxE) -> recordRead slices ivs invs aliases staticVars curAdj arrE idxE
    App fn args -> case directCallName currentMod fn, NonEmptyArray.toArray args of
      Just "Data_Array_unsafeIndexImpl", [ arrE, idxE ] -> recordRead slices ivs invs aliases staticVars curAdj arrE idxE
      Just "Data_Array_unsafeIndex", [ _, arrE, idxE ] -> recordRead slices ivs invs aliases staticVars curAdj arrE idxE
      Just "Data_Array_index", [ arrE, idxE ] -> recordRead slices ivs invs aliases staticVars curAdj arrE idxE
      Just "Data_Array_indexImpl", [ _, _, arrE, idxE ] -> recordRead slices ivs invs aliases staticVars curAdj arrE idxE
      Just "Data_String_CodeUnits_charAt", [ idxE, strE ] -> recordRead slices ivs invs aliases staticVars curAdj strE idxE
      Just "Data_String_CodeUnits__charAt", [ _, _, idxE, strE ] -> recordRead slices ivs invs aliases staticVars curAdj strE idxE
      Just "Data_Array_ST_Partial_peek", [ idxE, arrE ] -> recordRead slices ivs invs aliases staticVars curAdj arrE idxE
      Just "Data_Array_ST_Partial_peek", [ _, idxE, arrE ] -> recordRead slices ivs invs aliases staticVars curAdj arrE idxE
      Just "Data_Array_ST_peek", [ idxE, arrE ] -> recordRead slices ivs invs aliases staticVars curAdj arrE idxE
      Just "Data_Array_ST_poke", [ idxE, valE, arrE ] -> mergeSliceReadScan (recordRead slices ivs invs aliases staticVars curAdj arrE idxE) (go slices ivs invs aliases staticVars curAdj valE)
      Just "Data_Array_ST_Partial_poke", [ idxE, valE, arrE ] -> mergeSliceReadScan (recordRead slices ivs invs aliases staticVars curAdj arrE idxE) (go slices ivs invs aliases staticVars curAdj valE)
      Just "Data_Array_ST_Partial_poke", [ _, idxE, valE, arrE ] -> mergeSliceReadScan (recordRead slices ivs invs aliases staticVars curAdj arrE idxE) (go slices ivs invs aliases staticVars curAdj valE)
      _, _ -> Array.foldl (\acc ch -> mergeSliceReadScan acc (go slices ivs invs aliases staticVars curAdj ch)) emptySliceReadScan (exprChildren e)
    UncurriedApp fn args -> case directCallName currentMod fn, args of
      Just "Data_Array_unsafeIndexImpl", [ arrE, idxE ] -> recordRead slices ivs invs aliases staticVars curAdj arrE idxE
      Just "Data_Array_indexImpl", [ _, _, arrE, idxE ] -> recordRead slices ivs invs aliases staticVars curAdj arrE idxE
      Just "Data_String_CodeUnits__charAt", [ _, _, idxE, strE ] -> recordRead slices ivs invs aliases staticVars curAdj strE idxE
      _, _ -> Array.foldl (\acc ch -> mergeSliceReadScan acc (go slices ivs invs aliases staticVars curAdj ch)) emptySliceReadScan (exprChildren e)
    UncurriedEffectApp fn args -> case directCallName currentMod fn, args of
      Just "Data_Array_ST_Partial_peekImpl", [ idxE, arrE ] -> recordRead slices ivs invs aliases staticVars curAdj arrE idxE
      Just "Data_Array_ST_peekImpl", [ _, _, idxE, arrE ] -> recordRead slices ivs invs aliases staticVars curAdj arrE idxE
      Just "Data_Array_ST_pokeImpl", [ idxE, valE, arrE ] -> mergeSliceReadScan (recordRead slices ivs invs aliases staticVars curAdj arrE idxE) (go slices ivs invs aliases staticVars curAdj valE)
      Just "Data_Array_ST_Partial_pokeImpl", [ idxE, valE, arrE ] -> mergeSliceReadScan (recordRead slices ivs invs aliases staticVars curAdj arrE idxE) (go slices ivs invs aliases staticVars curAdj valE)
      _, _ -> Array.foldl (\acc ch -> mergeSliceReadScan acc (go slices ivs invs aliases staticVars curAdj ch)) emptySliceReadScan (exprChildren e)
    Branch pairs fb ->
      let pairsArr = NonEmptyArray.toArray pairs
          mbOg = guardActive ivs invs
          scanCond c = case stripCodegenWrappers c of
            NeutralExpr (PrimOp (Op2 OpBooleanAnd a b)) ->
              let staticB = refineStaticRangesForCond false a staticVars
              in case mbOg >>= \og -> extractTighterPos og invs a of
                Just t ->
                  let sA = go slices ivs invs aliases staticVars curAdj a
                      sB = go slices ivs invs aliases staticB (min curAdj t.adj) b
                  in mergeSliceReadScan (sA { maxGuardK = max sA.maxGuardK t.maxK }) sB
                Nothing ->
                  mergeSliceReadScan (go slices ivs invs aliases staticVars curAdj a) (go slices ivs invs aliases staticB curAdj b)
            _ -> go slices ivs invs aliases staticVars curAdj c
          pairScan = Array.foldl (\acc (Pair c arm) ->
            let sC = scanCond c
                staticArm = refineStaticRangesForCond false c staticVars
                sA = case mbOg >>= \og -> extractTighterPos og invs c of
                  Just t ->
                    let r = go slices ivs invs aliases staticArm (min curAdj t.adj) arm
                    in r { maxGuardK = max r.maxGuardK t.maxK }
                  Nothing -> go slices ivs invs aliases staticArm curAdj arm
            in mergeSliceReadScan acc (mergeSliceReadScan sC sA)
          ) emptySliceReadScan pairsArr
          fbScan = case pairsArr of
            [ Pair c _ ] ->
              let staticFb = refineStaticRangesForCond true c staticVars
              in case mbOg >>= \og -> extractTighterInv og invs c of
                Just t ->
                  let r = go slices ivs invs aliases staticFb (min curAdj t.adj) fb
                  in r { maxGuardK = max r.maxGuardK t.maxK }
                Nothing -> go slices ivs invs aliases staticFb curAdj fb
            _ -> go slices ivs invs aliases staticVars curAdj fb
      in mergeSliceReadScan pairScan fbScan
    Let mbId lvl val body ->
      let nm = localIdentOf mbId lvl
          vScan = go slices ivs invs aliases staticVars curAdj val
          mbIdx = resolveBceIndexWith ivs invs aliases val
          mbSt = resolveStaticRangeWith staticVars val
          slices' = Map.delete nm slices
          ivs' = Set.delete nm ivs
          invs' = Set.delete nm invs
          cleanAl = Map.filter (\idx -> idx.iv /= nm && not (maybe false (invBaseDependsOn nm) idx.base)) (Map.delete nm aliases)
          aliases' = case mbIdx of
            Just idx | idx.iv /= nm && not (maybe false (invBaseDependsOn nm) idx.base) -> Map.insert nm idx cleanAl
            _ -> cleanAl
          static' = case mbSt of
            Just rg -> Map.insert nm rg (Map.delete nm staticVars)
            Nothing -> Map.delete nm staticVars
      in mergeSliceReadScan vScan (go slices' ivs' invs' aliases' static' curAdj body)
    EffectBind mbId lvl val body ->
      let nm = localIdentOf mbId lvl
          vScan = go slices ivs invs aliases staticVars curAdj val
          slices' = Map.delete nm slices
          ivs' = Set.delete nm ivs
          invs' = Set.delete nm invs
          aliases' = Map.filter (\idx -> idx.iv /= nm && not (maybe false (invBaseDependsOn nm) idx.base)) (Map.delete nm aliases)
          static' = Map.delete nm staticVars
      in mergeSliceReadScan vScan (go slices' ivs' invs' aliases' static' curAdj body)
    Abs _ _ -> emptySliceReadScan
    UncurriedAbs _ _ -> emptySliceReadScan
    UncurriedEffectAbs ps inner ->
      if Array.null ps then go slices ivs invs aliases staticVars curAdj inner else emptySliceReadScan
    LetRec _ _ _ -> emptySliceReadScan
    _ -> Array.foldl (\acc ch -> mergeSliceReadScan acc (go slices ivs invs aliases staticVars curAdj ch)) emptySliceReadScan (exprChildren e)
