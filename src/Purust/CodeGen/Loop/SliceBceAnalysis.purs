-- | Sound index offset, static-range, and alias analysis for pre-loop slice bounds-check elision.
module Purust.CodeGen.Loop.SliceBceAnalysis
  ( SliceReadScan
  , BceLimitGuard
  , sliceVarsOf
  , invBaseDependsOn
  , invBaseVars
  , invBaseRustExpr
  , resolveBceIndexWith
  , resolveBceIndex
  , resolveStaticRangeWith
  , shadowSliceBce
  , updateSliceBceForLet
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
import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (Maybe(..), isNothing, maybe)
import Data.Set (Set)
import Data.Set as Set
import Data.Tuple (Tuple(..))
import PureScript.Backend.Optimizer.CoreFn (Literal(..))
import PureScript.Backend.Optimizer.Semantics (NeutralExpr(..))
import PureScript.Backend.Optimizer.Syntax (BackendOperator(..), BackendOperator2(..), BackendOperatorNum(..), BackendOperatorOrd(..), BackendSyntax(..), Pair(..))
import Purust.CodeGen.TypeRepr (directCallName, exprChildren, localIdentOf, localVarName, stripCodegenWrappers)
import Purust.CodeGen.Types (ReuseContext, SliceBceContext, SliceBceIdx, SliceBceInvBase(..))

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
    NeutralExpr (Local _ _) -> localVarName e >>= flip Map.lookup staticVars
    NeutralExpr (PrimOp (Op2 OpIntBitAnd a b)) ->
      let maskLit x = case stripCodegenWrappers x of
            NeutralExpr (Lit (LitInt m)) | m >= 0 && m <= 65535 -> Just { lo: 0, hi: m }
            _ -> Nothing
      in case maskLit a of
        Just r -> Just r
        Nothing -> maskLit b
    NeutralExpr (PrimOp (Op2 OpIntBitZeroFillShiftRight _ b)) ->
      case stripCodegenWrappers b of
        NeutralExpr (Lit (LitInt s)) -> map (\m -> { lo: 0, hi: m }) (pow2ShiftMask s)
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
    }

updateSliceBceForLet :: String -> NeutralExpr -> SliceBceContext -> Maybe SliceBceContext
updateSliceBceForLet name val bce =
  let mbIdx = resolveBceIndex bce val
      mbStatic = resolveStaticRangeWith bce.staticRangeVars val
  in shadowSliceBce name bce <#> \bce1 ->
    let aliases' = case mbIdx of
          Just idx | idx.iv /= name && not (maybe false (invBaseDependsOn name) idx.base) ->
            Map.insert name idx bce1.aliases
          _ -> bce1.aliases
        static' = case mbStatic of
          Just rg -> Map.insert name rg bce1.staticRangeVars
          Nothing -> bce1.staticRangeVars
    in bce1 { aliases = aliases', staticRangeVars = static' }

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
        _ -> checkStatic
    Nothing -> checkStatic
  where
  checkStatic = case resolveStaticRangeWith bce.staticRangeVars idxExpr, Map.lookup arrNm bce.provenStatic of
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
                Just rg | rg.lo >= 0 -> emptySliceReadScan { static = Map.singleton arrNm rg.hi }
                _ -> emptySliceReadScan
          _ -> emptySliceReadScan
    in mergeSliceReadScan sub here
  go slices ivs invs aliases staticVars curAdj e@(NeutralExpr syn) = case syn of
    PrimOp (Op2 OpArrayIndex arrE idxE) -> recordRead slices ivs invs aliases staticVars curAdj arrE idxE
    App fn args -> case directCallName currentMod fn, NonEmptyArray.toArray args of
      Just "Data_Array_unsafeIndexImpl", [ arrE, idxE ] -> recordRead slices ivs invs aliases staticVars curAdj arrE idxE
      Just "Data_Array_index", [ arrE, idxE ] -> recordRead slices ivs invs aliases staticVars curAdj arrE idxE
      Just "Data_Array_indexImpl", [ _, _, arrE, idxE ] -> recordRead slices ivs invs aliases staticVars curAdj arrE idxE
      Just "Data_String_CodeUnits_charAt", [ idxE, strE ] -> recordRead slices ivs invs aliases staticVars curAdj strE idxE
      Just "Data_String_CodeUnits__charAt", [ _, _, idxE, strE ] -> recordRead slices ivs invs aliases staticVars curAdj strE idxE
      _, _ -> Array.foldl (\acc ch -> mergeSliceReadScan acc (go slices ivs invs aliases staticVars curAdj ch)) emptySliceReadScan (exprChildren e)
    UncurriedApp fn args -> case directCallName currentMod fn, args of
      Just "Data_Array_unsafeIndexImpl", [ arrE, idxE ] -> recordRead slices ivs invs aliases staticVars curAdj arrE idxE
      Just "Data_Array_indexImpl", [ _, _, arrE, idxE ] -> recordRead slices ivs invs aliases staticVars curAdj arrE idxE
      Just "Data_String_CodeUnits__charAt", [ _, _, idxE, strE ] -> recordRead slices ivs invs aliases staticVars curAdj strE idxE
      _, _ -> Array.foldl (\acc ch -> mergeSliceReadScan acc (go slices ivs invs aliases staticVars curAdj ch)) emptySliceReadScan (exprChildren e)
    Branch pairs fb ->
      let pairsArr = NonEmptyArray.toArray pairs
          mbOg = guardActive ivs invs
          scanCond c = case mbOg, stripCodegenWrappers c of
            Just og, NeutralExpr (PrimOp (Op2 OpBooleanAnd a b)) ->
              case extractTighterPos og invs a of
                Just t ->
                  let sA = go slices ivs invs aliases staticVars curAdj a
                      sB = go slices ivs invs aliases staticVars (min curAdj t.adj) b
                  in mergeSliceReadScan (sA { maxGuardK = max sA.maxGuardK t.maxK }) sB
                Nothing -> go slices ivs invs aliases staticVars curAdj c
            _, _ -> go slices ivs invs aliases staticVars curAdj c
          pairScan = Array.foldl (\acc (Pair c arm) ->
            let sC = scanCond c
                sA = case mbOg >>= \og -> extractTighterPos og invs c of
                  Just t ->
                    let r = go slices ivs invs aliases staticVars (min curAdj t.adj) arm
                    in r { maxGuardK = max r.maxGuardK t.maxK }
                  Nothing -> go slices ivs invs aliases staticVars curAdj arm
            in mergeSliceReadScan acc (mergeSliceReadScan sC sA)
          ) emptySliceReadScan pairsArr
          fbScan = case pairsArr, mbOg of
            [ Pair c _ ], Just og | Just t <- extractTighterInv og invs c ->
              let r = go slices ivs invs aliases staticVars (min curAdj t.adj) fb
              in r { maxGuardK = max r.maxGuardK t.maxK }
            _, _ -> go slices ivs invs aliases staticVars curAdj fb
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
    UncurriedEffectAbs _ _ -> emptySliceReadScan
    LetRec _ _ _ -> emptySliceReadScan
    _ -> Array.foldl (\acc ch -> mergeSliceReadScan acc (go slices ivs invs aliases staticVars curAdj ch)) emptySliceReadScan (exprChildren e)
