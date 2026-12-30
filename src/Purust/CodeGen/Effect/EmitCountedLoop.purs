-- | Emits counted integer ST/Effect loops with unboxed STArray slicing and affine index hoisting.
module Purust.CodeGen.Effect.EmitCountedLoop
  ( emitSTCountedLoop
  ) where

import Prelude
import Control.Alternative (guard)
import PureScript.Backend.Optimizer.Syntax (BackendAccessor(..), BackendOperator(..), BackendOperator1(..), BackendOperator2(..), BackendOperatorNum(..), BackendOperatorOrd(..), BackendSyntax(..), Pair(..))
import PureScript.Backend.Optimizer.Semantics (NeutralExpr(..))
import Purust.DataLayout (ValueEnums)
import PureScript.Backend.Optimizer.CoreFn (ExprType(..), Ident(..), Literal(..), ProperName(..))
import Data.Array as Array
import Data.Array.NonEmpty as NonEmptyArray
import Data.String as String
import Data.Foldable (foldMap)
import Data.Newtype (unwrap)
import Data.Tuple (Tuple(..))
import Data.Set (Set)
import Data.Set as Set
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe, isJust)
import Purust.CodeGen.Types (CountedAffineIdx(..), CountedLoopBounds, EmitExprFn, FusedOptCall(..), LoopContext, ReuseContext, STArrElemKind(..))
import Purust.CodeGen.TypeRepr (boundNames, boxUnbox, directCallName, exprChildren, freeVariables, isEffectNode, localVarName, sanitizeIdent, stArrElemRustType, stripCodegenWrappers, unwrapType)
import Purust.CodeGen.Ir.Core (bodyUsesInt32Ops, exprSmallIntBound, extractPartialPokeCall, extractPeekImplCall, hasTailSelfCall, inferTypeExpr, isExactInt32Mul)
import Purust.CodeGen.Ir.Analysis (activeInt32Vars, evalEffectCode, extractFusedPeekBranch, extractFusedPeekLet, matchBoundedLocalExpr, matchFusedOptCall, resolveAffineOffsetWith, resolveBoundedRoIdxWith, resolveCountedOffsetWith, resolveInvariantOffsetWith, wrapColdFallback)
import Purust.CodeGen.Array.Analysis (executesInEffectBlockWith, maySetFastExnWith)
import Purust.CodeGen.ReuseContextOps (isNarrowIntSlice)

emitSTCountedLoop
  :: EmitExprFn -> Map.Map String String
  -> ValueEnums
  -> String
  -> Set.Set String
  -> ReuseContext
  -> Maybe LoopContext
  -> Map.Map String ExprType
  -> Map.Map String (Array (Tuple String ExprType))
  -> Map.Map String ExprType
  -> Set.Set String
  -> String
  -> Array String
  -> Set.Set String
  -> NeutralExpr
  -> String
  -> String
emitSTCountedLoop emitExpr renames valueEnums currentMod allZeroArity r stLoop aritiesMap globalClassFields effBound loopBodyAlive loopName effParams effVarying stEffBody fallbackLoop =
  let sanParams = map sanitizeIdent effParams
      identOf mbId lvl = case mbId of
        Just (Ident n) -> sanitizeIdent n
        Nothing -> "lvl_" <> show (unwrap lvl)
      stripEff e = case stripCodegenWrappers e of
        NeutralExpr (EffectDefer inner) -> stripEff inner
        other -> other
      stripEffectDefer e@(NeutralExpr effectSyntax) = case effectSyntax of
        EffectDefer inner -> stripEffectDefer inner
        Abs _ inner -> stripEffectDefer inner
        UncurriedEffectAbs _ inner -> stripEffectDefer inner
        Let ident l v innerBody -> NeutralExpr (Let ident l v (stripEffectDefer innerBody))
        LetRec l bindings innerBody -> NeutralExpr (LetRec l bindings (stripEffectDefer innerBody))
        Typed ty inner -> NeutralExpr (Typed ty (stripEffectDefer inner))
        _ -> e
      extractPokeCall expr = case extractPartialPokeCall currentMod expr of
        Just pk -> Just pk
        Nothing -> case stripCodegenWrappers expr of
          NeutralExpr (App fn args) -> case directCallName currentMod fn, NonEmptyArray.toArray args of
            Just "Data_Array_ST_poke", [ idxE, valE, arrE ] -> Just { idx: idxE, val: valE, arr: arrE }
            _, _ -> Nothing
          NeutralExpr (UncurriedEffectApp fn args) -> case directCallName currentMod fn, args of
            Just "Data_Array_ST_pokeImpl", [ idxE, valE, arrE ] -> Just { idx: idxE, val: valE, arr: arrE }
            _, _ -> Nothing
          _ -> Nothing
      isSelfRef e = directCallName currentMod e == Just loopName || localVarName e == Just loopName
      containsSelfRef e = isSelfRef e || Array.any containsSelfRef (exprChildren e)
      mbPlan = do
        let invariantIntVars = Set.fromFoldable $ Array.mapMaybe (\(Tuple nm ty) ->
              if nm /= "_" && not (Set.member nm effVarying) && unwrapType ty == Int then Just nm
              else Nothing
            ) (Map.toUnfoldable effBound :: Array (Tuple String ExprType))
            isPureBound e = case stripCodegenWrappers e of
              NeutralExpr (Lit (LitInt _)) -> true
              _ -> case localVarName e of
                Just v -> Set.member v invariantIntVars
                Nothing -> false
            isIdxCand e = case localVarName e of
              Just v
                | v /= "_"
                , Set.member v effVarying
                , unwrapType (fromMaybe Any (Map.lookup v effBound)) == Int
                , not (Map.member v r.intSTArrVars)
                , not (Map.member v r.intArraySliceVars)
                , not (Map.member v r.numArraySliceVars) -> Just v
              _ -> Nothing
            isCopyScalarVar v =
              let ty = unwrapType (fromMaybe Any (Map.lookup v effBound))
              in v /= "_"
                 && (ty == Int || ty == Number || ty == Boolean || ty == Char)
                 && not (Map.member v r.intSTArrVars)
                 && not (Map.member v r.intArraySliceVars)
                 && not (Map.member v r.numArraySliceVars)
        hdr <- case stripEff stEffBody of
          NeutralExpr (Branch branches fallback) -> case NonEmptyArray.toArray branches of
            [ Pair cond arm0 ] -> case stripCodegenWrappers cond of
              NeutralExpr (PrimOp (Op2 (OpIntOrd OpGt) a b)) ->
                case isIdxCand a, isPureBound b, isIdxCand b, isPureBound a of
                  Just v, true, _, _ -> Just { idxVar: v, hiExpr: b, inclusive: true, exitArm: arm0, contArm: fallback }
                  _, _, Just v, true -> Just { idxVar: v, hiExpr: a, inclusive: false, exitArm: fallback, contArm: arm0 }
                  _, _, _, _ -> Nothing
              NeutralExpr (PrimOp (Op2 (OpIntOrd OpGte) a b)) ->
                case isIdxCand a, isPureBound b, isIdxCand b, isPureBound a of
                  Just v, true, _, _ -> Just { idxVar: v, hiExpr: b, inclusive: false, exitArm: arm0, contArm: fallback }
                  _, _, Just v, true -> Just { idxVar: v, hiExpr: a, inclusive: true, exitArm: fallback, contArm: arm0 }
                  _, _, _, _ -> Nothing
              NeutralExpr (PrimOp (Op2 (OpIntOrd OpLt) a b)) ->
                case isIdxCand a, isPureBound b, isIdxCand b, isPureBound a of
                  Just v, true, _, _ -> Just { idxVar: v, hiExpr: b, inclusive: false, exitArm: fallback, contArm: arm0 }
                  _, _, Just v, true -> Just { idxVar: v, hiExpr: a, inclusive: true, exitArm: arm0, contArm: fallback }
                  _, _, _, _ -> Nothing
              NeutralExpr (PrimOp (Op2 (OpIntOrd OpLte) a b)) ->
                case isIdxCand a, isPureBound b, isIdxCand b, isPureBound a of
                  Just v, true, _, _ -> Just { idxVar: v, hiExpr: b, inclusive: true, exitArm: fallback, contArm: arm0 }
                  _, _, Just v, true -> Just { idxVar: v, hiExpr: a, inclusive: false, exitArm: arm0, contArm: fallback }
                  _, _, _, _ -> Nothing
              _ -> Nothing
            _ -> Nothing
          _ -> Nothing
        let idxVar = hdr.idxVar
        idxParamIdx <- Array.findIndex (_ == idxVar) sanParams
        guard (Array.all (\v -> v == idxVar || isCopyScalarVar v) (Array.fromFoldable effVarying))
        guard (not (hasTailSelfCall currentMod stLoop hdr.exitArm))
        guard (not (maySetFastExnWith r currentMod hdr.contArm))
        let stepFail = { ok: false, hasStep: false, hasEarlyExit: false }
            mergeSteps a b = { ok: a.ok && b.ok, hasStep: a.hasStep || b.hasStep, hasEarlyExit: a.hasEarlyExit || b.hasEarlyExit }
            checkSelfCall inv aliases argsArr =
              let ok = Array.length argsArr == Array.length sanParams
                    && Array.all (\a -> not (containsSelfRef a)) argsArr
                    && (Array.index argsArr idxParamIdx >>= resolveCountedOffsetWith idxVar inv aliases) == Just { base: Nothing, off: 1 }
                    && Array.all (\(Tuple i p) ->
                         i == idxParamIdx || p == "_" || Set.member p effVarying || (Array.index argsArr i >>= localVarName) == Just p
                       ) (Array.mapWithIndex Tuple sanParams)
              in { ok, hasStep: ok, hasEarlyExit: false }
            checkTailSteps inv aliases expr = case stripEff expr of
              NeutralExpr (Let mbId lvl val body) ->
                let nm = identOf mbId lvl
                    inv' = Set.delete nm inv
                    cleanAliases = Map.filter (\co -> co.base /= Just nm) (Map.delete nm aliases)
                    aliases' = case resolveCountedOffsetWith idxVar inv aliases val of
                      Just co | co.base /= Just nm -> Map.insert nm co cleanAliases
                      _ -> cleanAliases
                in if nm /= idxVar && nm /= loopName && not (containsSelfRef val) then checkTailSteps inv' aliases' body else stepFail
              NeutralExpr (EffectBind mbId lvl val body) ->
                let nm = identOf mbId lvl
                    inv' = Set.delete nm inv
                    aliases' = Map.filter (\co -> co.base /= Just nm) (Map.delete nm aliases)
                in if nm /= idxVar && nm /= loopName && not (containsSelfRef val) then checkTailSteps inv' aliases' body else stepFail
              NeutralExpr (LetRec _ bs body) ->
                let names = map (\(Tuple (Ident n) _) -> sanitizeIdent n) (NonEmptyArray.toArray bs)
                    valsOk = Array.all (\(Tuple _ v) -> not (containsSelfRef v)) (NonEmptyArray.toArray bs)
                    inv' = Array.foldl (\s nm -> Set.delete nm s) inv names
                    aliases' = Array.foldl (\m nm -> Map.filter (\co -> co.base /= Just nm) (Map.delete nm m)) aliases names
                in if not (Array.elem idxVar names) && not (Array.elem loopName names) && valsOk then checkTailSteps inv' aliases' body else stepFail
              NeutralExpr (Branch bs fb) ->
                Array.foldl (\acc (Pair c b) ->
                  if not (containsSelfRef c) then mergeSteps acc (checkTailSteps inv aliases b) else stepFail
                ) (checkTailSteps inv aliases fb) (NonEmptyArray.toArray bs)
              NeutralExpr (App fn args) | isSelfRef fn -> checkSelfCall inv aliases (NonEmptyArray.toArray args)
              NeutralExpr (UncurriedApp fn argsArr) | isSelfRef fn -> checkSelfCall inv aliases argsArr
              leaf ->
                if not (containsSelfRef leaf) && (isEffectNode leaf || executesInEffectBlockWith r currentMod leaf)
                  then { ok: true, hasStep: false, hasEarlyExit: true }
                  else stepFail
            tailStepInfo = checkTailSteps invariantIntVars Map.empty hdr.contArm
        guard (tailStepInfo.ok && tailStepInfo.hasStep)
        let emptyAcc =
              { intSlices: Map.empty
              , numSlices: Map.empty
              , stArrs: Map.empty
              , stRoSlices: Map.empty :: Map.Map (Tuple String (Maybe String)) { minOff :: Int, maxOff :: Int }
              , stAffine: Set.empty :: Set (Tuple String CountedAffineIdx)
              , invIntReads: Set.empty :: Set (Tuple String (Tuple String Int))
              , invNumReads: Set.empty :: Set (Tuple String (Tuple String Int))
              , boundedUsed: Map.empty :: Map.Map String { needEqHi :: Set String, needEqHiConst :: Set Int, needInRange :: Set String }
              , badInt: Set.empty
              , badNum: Set.empty
              , badST: Set.empty
              , shadowedST: Set.empty
              }
            mergeRanges mpA mpB =
              let conflicts = Set.fromFoldable $ Array.mapMaybe (\(Tuple k va) ->
                    case Map.lookup k mpB of
                      Just vb | va.base /= vb.base -> Just k
                      _ -> Nothing
                  ) (Map.toUnfoldable mpA :: Array (Tuple String { base :: Maybe String, minOff :: Int, maxOff :: Int }))
                  merged = Map.unionWith (\x y -> { base: x.base, minOff: min x.minOff y.minOff, maxOff: max x.maxOff y.maxOff }) mpA mpB
              in Tuple merged conflicts
            mergeAcc a b =
              let Tuple mInt cInt = mergeRanges a.intSlices b.intSlices
                  Tuple mNum cNum = mergeRanges a.numSlices b.numSlices
                  Tuple mST cST = mergeRanges a.stArrs b.stArrs
              in { intSlices: mInt
                 , numSlices: mNum
                 , stArrs: mST
                 , stRoSlices: Map.unionWith (\x y -> { minOff: min x.minOff y.minOff, maxOff: max x.maxOff y.maxOff }) a.stRoSlices b.stRoSlices
                 , stAffine: Set.union a.stAffine b.stAffine
                 , invIntReads: Set.union a.invIntReads b.invIntReads
                 , invNumReads: Set.union a.invNumReads b.invNumReads
                 , boundedUsed: Map.unionWith (\x y -> { needEqHi: Set.union x.needEqHi y.needEqHi, needEqHiConst: Set.union x.needEqHiConst y.needEqHiConst, needInRange: Set.union x.needInRange y.needInRange }) a.boundedUsed b.boundedUsed
                 , badInt: Set.union cInt (Set.union a.badInt b.badInt)
                 , badNum: Set.union cNum (Set.union a.badNum b.badNum)
                 , badST: Set.union cST (Set.union a.badST b.badST)
                 , shadowedST: Set.union a.shadowedST b.shadowedST
                 }
            disqualifyFvs e acc =
              let fvs = freeVariables e
                  hitST = Set.filter (\nm -> Map.member nm r.intSTArrVars) fvs
              in acc { badST = Set.union hitST acc.badST }
            cleanAff nm affMap = Map.filter (\aff -> case aff of
              AffRowMajor x -> x.rowVar /= nm && x.strideVar /= nm
              AffColMajor x -> x.strideVar /= nm && x.colVar /= nm
            ) (Map.delete nm affMap)
            cleanBound nm bMap = Map.filter (\req -> not (Set.member nm req.needEqHi) && not (Set.member nm req.needInRange)) (Map.delete nm bMap)
            cleanBAlias nm baMap = Map.filter (\br -> br.base /= Just nm && br.local /= nm) (Map.delete nm baMap)
            scan inv aliases affAliases bVars bAliases e = case stripCodegenWrappers e of
              NeutralExpr (EffectBind mbId lvl val body) ->
                let nm = identOf mbId lvl
                    realVal = stripEffectDefer val
                    fieldVar = "__purust_peek_" <> nm
                    isFusedPeek = case extractPeekImplCall currentMod realVal of
                      Just _ ->
                        isJust (extractFusedPeekBranch nm fieldVar body)
                          || (case extractFusedPeekLet nm fieldVar body of
                                Just pl -> not (isEffectNode pl.justVal) && not (isEffectNode pl.nothingVal)
                                Nothing -> false)
                      Nothing -> false
                    inv' = Set.delete nm inv
                    aliases' = Map.filter (\co -> co.base /= Just nm) (Map.delete nm aliases)
                    affAliases' = cleanAff nm affAliases
                    bVars' = cleanBound nm bVars
                    bAliases' = cleanBAlias nm bAliases
                    shadowBad = if Map.member nm r.intSTArrVars then Set.singleton nm else Set.empty
                in case isFusedPeek, extractPeekImplCall currentMod realVal of
                  true, Just pk ->
                    let idxAcc = scan inv aliases affAliases bVars bAliases pk.idx
                        arrAcc = case localVarName pk.arr >>= \arrNm -> map (Tuple arrNm) (Map.lookup arrNm r.intSTArrVars) of
                          Just (Tuple arrNm si) ->
                            case resolveCountedOffsetWith idxVar inv aliases pk.idx of
                              Just co ->
                                emptyAcc
                                  { stArrs = Map.singleton arrNm { base: co.base, minOff: co.off, maxOff: co.off }
                                  , stRoSlices = if si.readOnly then Map.singleton (Tuple arrNm co.base) { minOff: co.off, maxOff: co.off } else Map.empty
                                  }
                              Nothing -> case resolveBoundedRoIdxWith inv (Map.keys bVars) bAliases pk.idx of
                                Just br | si.readOnly, Just req <- Map.lookup br.local bVars ->
                                  emptyAcc
                                    { stArrs = Map.singleton arrNm { base: br.base, minOff: 0, maxOff: 0 }
                                    , stRoSlices = Map.singleton (Tuple arrNm br.base) { minOff: 0, maxOff: 0 }
                                    , boundedUsed = Map.singleton br.local req
                                    }
                                _ -> case resolveAffineOffsetWith currentMod idxVar inv aliases affAliases pk.idx of
                                  Just aff | si.readOnly -> emptyAcc { stAffine = Set.singleton (Tuple arrNm aff), badST = Set.singleton arrNm }
                                  _ -> emptyAcc { badST = Set.singleton arrNm }
                          _ -> scan inv aliases affAliases bVars bAliases pk.arr
                        bodyAcc = scan inv' aliases' affAliases' bVars' bAliases' body
                        res = mergeAcc (mergeAcc idxAcc arrAcc) bodyAcc
                    in res { badST = Set.union shadowBad res.badST, shadowedST = Set.union shadowBad res.shadowedST }
                  _, _ ->
                    let valAcc = scan inv aliases affAliases bVars bAliases realVal
                        bodyAcc = scan inv' aliases' affAliases' bVars' bAliases' body
                        res = mergeAcc valAcc bodyAcc
                    in res { badST = Set.union shadowBad res.badST, shadowedST = Set.union shadowBad res.shadowedST }
              NeutralExpr (Let mbId lvl val body) ->
                let nm = identOf mbId lvl
                    valAcc = scan inv aliases affAliases bVars bAliases val
                    inv' = Set.delete nm inv
                    cleanAliases = Map.filter (\co -> co.base /= Just nm) (Map.delete nm aliases)
                    aliases' = case resolveCountedOffsetWith idxVar inv aliases val of
                      Just co | co.base /= Just nm -> Map.insert nm co cleanAliases
                      _ -> cleanAliases
                    cAff = cleanAff nm affAliases
                    affAliases' = case resolveAffineOffsetWith currentMod idxVar inv aliases affAliases val of
                      Just aff -> Map.insert nm aff cAff
                      Nothing -> cAff
                    cBV = cleanBound nm bVars
                    bVars' = case matchBoundedLocalExpr idxVar inv val of
                      Just req -> Map.insert nm req cBV
                      Nothing -> cBV
                    cBA = cleanBAlias nm bAliases
                    bAliases' = case resolveBoundedRoIdxWith inv (Map.keys bVars) bAliases val of
                      Just br | br.base /= Just nm && br.local /= nm -> Map.insert nm br cBA
                      _ -> cBA
                    shadowBad = if Map.member nm r.intSTArrVars then Set.singleton nm else Set.empty
                    bodyAcc = scan inv' aliases' affAliases' bVars' bAliases' body
                    res = mergeAcc valAcc bodyAcc
                in res { badST = Set.union shadowBad res.badST, shadowedST = Set.union shadowBad res.shadowedST }
              NeutralExpr (Abs _ _) -> disqualifyFvs e emptyAcc
              NeutralExpr (UncurriedAbs _ _) -> disqualifyFvs e emptyAcc
              NeutralExpr (UncurriedEffectAbs _ _) -> disqualifyFvs e emptyAcc
              NeutralExpr (LetRec _ _ _) -> disqualifyFvs e emptyAcc
              NeutralExpr (Local _ _) -> case localVarName e of
                Just nm | Map.member nm r.intSTArrVars -> emptyAcc { badST = Set.singleton nm }
                _ -> emptyAcc
              NeutralExpr (App fn args) | isSelfRef fn && NonEmptyArray.length args == Array.length sanParams ->
                Array.foldl (\acc (Tuple i a) ->
                  case Array.index sanParams i of
                    Just p | p /= idxVar && Set.member p effVarying -> mergeAcc acc (scan inv aliases affAliases bVars bAliases a)
                    _ -> acc
                ) emptyAcc (Array.mapWithIndex Tuple (NonEmptyArray.toArray args))
              NeutralExpr (UncurriedApp fn args) | isSelfRef fn && Array.length args == Array.length sanParams ->
                Array.foldl (\acc (Tuple i a) ->
                  case Array.index sanParams i of
                    Just p | p /= idxVar && Set.member p effVarying -> mergeAcc acc (scan inv aliases affAliases bVars bAliases a)
                    _ -> acc
                ) emptyAcc (Array.mapWithIndex Tuple args)
              stripped -> case extractPokeCall stripped of
                Just pk ->
                  let idxAcc = scan inv aliases affAliases bVars bAliases pk.idx
                      valAcc = scan inv aliases affAliases bVars bAliases pk.val
                      arrAcc = case localVarName pk.arr of
                        Just arrNm | Just si <- Map.lookup arrNm r.intSTArrVars, not si.readOnly ->
                          case resolveCountedOffsetWith idxVar inv aliases pk.idx of
                            Just co -> emptyAcc { stArrs = Map.singleton arrNm { base: co.base, minOff: co.off, maxOff: co.off } }
                            Nothing -> emptyAcc { badST = Set.singleton arrNm }
                        Just arrNm | Map.member arrNm r.intSTArrVars ->
                          emptyAcc { badST = Set.singleton arrNm }
                        _ -> scan inv aliases affAliases bVars bAliases pk.arr
                  in mergeAcc (mergeAcc idxAcc valAcc) arrAcc
                Nothing ->
                  let optAcc = case matchFusedOptCall currentMod stripped of
                        Just (OptArrayIndex arrE idxE) ->
                          case localVarName arrE, resolveCountedOffsetWith idxVar inv aliases idxE of
                            Just arrNm, Just co | Map.member arrNm r.intArraySliceVars && not (Set.member arrNm r.polyIntSliceVars) ->
                              emptyAcc { intSlices = Map.singleton arrNm { base: co.base, minOff: co.off, maxOff: co.off } }
                            Just arrNm, Just co | Map.member arrNm r.numArraySliceVars ->
                              emptyAcc { numSlices = Map.singleton arrNm { base: co.base, minOff: co.off, maxOff: co.off } }
                            Just arrNm, Nothing -> case resolveInvariantOffsetWith inv idxE of
                              Just iv | Map.member arrNm r.intArraySliceVars && not (Set.member arrNm r.polyIntSliceVars) ->
                                emptyAcc { invIntReads = Set.singleton (Tuple arrNm (Tuple iv.baseVar iv.off)) }
                              Just iv | Map.member arrNm r.numArraySliceVars ->
                                emptyAcc { invNumReads = Set.singleton (Tuple arrNm (Tuple iv.baseVar iv.off)) }
                              _ -> emptyAcc
                            _, _ -> emptyAcc
                        _ -> emptyAcc
                  in Array.foldl (\acc ch -> mergeAcc acc (scan inv aliases affAliases bVars bAliases ch)) optAcc (exprChildren stripped)
            scanned = scan invariantIntVars Map.empty Map.empty Map.empty Map.empty hdr.contArm
            provenIntEntries = Array.mapMaybe (\(Tuple arrNm rng) ->
              if Set.member arrNm scanned.badInt then Nothing
              else map (\sv -> Tuple arrNm { srcVar: sv, sliceVar: "__st_ub_i_" <> arrNm, base: rng.base, minOff: rng.minOff, maxOff: rng.maxOff })
                (Map.lookup arrNm r.intArraySliceVars)
            ) (Map.toUnfoldable scanned.intSlices :: Array (Tuple String { base :: Maybe String, minOff :: Int, maxOff :: Int }))
            provenNumEntries = Array.mapMaybe (\(Tuple arrNm rng) ->
              if Set.member arrNm scanned.badNum then Nothing
              else map (\sv -> Tuple arrNm { srcVar: sv, sliceVar: "__st_ub_n_" <> arrNm, base: rng.base, minOff: rng.minOff, maxOff: rng.maxOff })
                (Map.lookup arrNm r.numArraySliceVars)
            ) (Map.toUnfoldable scanned.numSlices :: Array (Tuple String { base :: Maybe String, minOff :: Int, maxOff :: Int }))
            provenSTEntries = Array.mapMaybe (\(Tuple arrNm rng) ->
              if Set.member arrNm scanned.badST then Nothing
              else Map.lookup arrNm r.intSTArrVars >>= \si ->
                if si.elemKind == STArrByteGuard then Nothing
                else Just (Tuple arrNm { srcVar: si.vecVar, sliceVar: "__st_ub_s_" <> arrNm, base: rng.base, elemKind: si.elemKind, readOnly: si.readOnly, minOff: rng.minOff, maxOff: rng.maxOff })
            ) (Map.toUnfoldable scanned.stArrs :: Array (Tuple String { base :: Maybe String, minOff :: Int, maxOff :: Int }))
            provenSTArrNames = Set.fromFoldable (map (\(Tuple k _) -> k) provenSTEntries)
            provenSTRoEntries = Array.catMaybes $ Array.mapWithIndex (\idx (Tuple (Tuple arrNm mbBase) rng) ->
              if Set.member arrNm scanned.shadowedST || Set.member arrNm provenSTArrNames || rng.minOff < (-1000000) || rng.maxOff > 1000000 then Nothing
              else case Map.lookup arrNm r.intSTArrVars of
                Just si | si.readOnly && si.elemKind /= STArrByteGuard ->
                  Just { arrNm, base: mbBase, srcVar: si.vecVar, sliceVar: "__st_ub_ro_" <> show idx, elemKind: si.elemKind, minOff: rng.minOff, maxOff: rng.maxOff }
                _ -> Nothing
            ) (Map.toUnfoldable scanned.stRoSlices :: Array (Tuple (Tuple String (Maybe String)) { minOff :: Int, maxOff :: Int }))
            provenSTAffineArr = Array.mapWithIndex (\idx (Tuple arrNm aff) ->
              Map.lookup arrNm r.intSTArrVars >>= \si ->
                if si.elemKind == STArrByteGuard then Nothing
                else
                  let slVar = "__st_aff_s_" <> arrNm
                      kOffE off =
                        if off == 0 then "__rng_j"
                        else if off > 0 then "(__rng_j + " <> show off <> "_usize)"
                        else "(__rng_j - " <> show (-off) <> "_usize)"
                      idxExpr = case aff of
                        AffRowMajor x -> "__st_aff_b_" <> show idx <> " + " <> kOffE x.off
                        AffColMajor x -> kOffE x.off <> " * __st_aff_st_" <> show idx <> " + __st_aff_c_" <> show idx
                  in Just { idx, arrNm, aff, srcVar: si.vecVar, sliceVar: slVar, elemKind: si.elemKind, indexExpr: idxExpr }
            ) (Array.fromFoldable scanned.stAffine)
            provenSTAffineEntries = Array.catMaybes provenSTAffineArr
            provenInvIntEntries = Array.catMaybes $ Array.mapWithIndex (\idx (Tuple arrNm (Tuple bv off)) ->
              map (\sv -> { idx, arrNm, baseVar: bv, off, srcVar: sv, isI32: isNarrowIntSlice r arrNm, hoistedVar: "__st_inv_i_" <> show idx })
                (Map.lookup arrNm r.intArraySliceVars)
            ) (Array.fromFoldable scanned.invIntReads)
            provenInvNumEntries = Array.catMaybes $ Array.mapWithIndex (\idx (Tuple arrNm (Tuple bv off)) ->
              map (\sv -> { idx, arrNm, baseVar: bv, off, srcVar: sv, hoistedVar: "__st_inv_n_" <> show idx })
                (Map.lookup arrNm r.numArraySliceVars)
            ) (Array.fromFoldable scanned.invNumReads)
            invIntKeysSet = Set.fromFoldable (map (\x -> Tuple x.arrNm (Tuple x.baseVar x.off)) provenInvIntEntries)
            collectMulHits =
              let hitOperand invVars invReadVars e = case stripCodegenWrappers e of
                    NeutralExpr (Fail _) -> Just { vars: Set.empty, reads: Set.empty }
                    NeutralExpr (PrimOp (Op1 OpIntNegate x)) -> hitOperand invVars invReadVars x
                    NeutralExpr (Local _ _)
                      | Just nm <- localVarName e
                      , Set.member nm invVars -> Just { vars: Set.singleton nm, reads: Set.empty }
                    NeutralExpr (Accessor base (GetCtorField _ _ (ProperName "Maybe") (Ident "Just") _ 0))
                      | Just nm <- localVarName base
                      , Just k <- Map.lookup nm invReadVars -> Just { vars: Set.empty, reads: Set.singleton k }
                    NeutralExpr (Branch bs fb) -> do
                      hFb <- hitOperand invVars invReadVars fb
                      Array.foldl (\mbAcc (Pair _ arm) -> do
                        acc <- mbAcc
                        hArm <- hitOperand invVars invReadVars arm
                        pure { vars: Set.union acc.vars hArm.vars, reads: Set.union acc.reads hArm.reads }
                      ) (Just hFb) (NonEmptyArray.toArray bs)
                    other ->
                      if isJust (exprSmallIntBound other) then Just { vars: Set.empty, reads: Set.empty }
                      else Nothing
                  mergeH a b = { vars: Set.union a.vars b.vars, reads: Set.union a.reads b.reads }
                  goM invVars aliases affAliases invReadVars e = case stripCodegenWrappers e of
                    NeutralExpr (EffectBind mbId lvl val body) ->
                      let nm = identOf mbId lvl
                          inv' = Set.delete nm invVars
                          aliases' = Map.filter (\co -> co.base /= Just nm) (Map.delete nm aliases)
                          aff' = cleanAff nm affAliases
                          ir' = Map.delete nm invReadVars
                      in mergeH (goM invVars aliases affAliases invReadVars (stripEffectDefer val)) (goM inv' aliases' aff' ir' body)
                    NeutralExpr (Let mbId lvl val body) ->
                      let nm = identOf mbId lvl
                          isPureIdx = isJust (resolveCountedOffsetWith idxVar invVars aliases val) || isJust (resolveAffineOffsetWith currentMod idxVar invVars aliases affAliases val)
                          valH = if isPureIdx then { vars: Set.empty, reads: Set.empty } else goM invVars aliases affAliases invReadVars val
                          inv' = Set.delete nm invVars
                          cAliases = Map.filter (\co -> co.base /= Just nm) (Map.delete nm aliases)
                          aliases' = case resolveCountedOffsetWith idxVar invVars aliases val of
                            Just co | co.base /= Just nm -> Map.insert nm co cAliases
                            _ -> cAliases
                          cAff = cleanAff nm affAliases
                          aff' = case resolveAffineOffsetWith currentMod idxVar invVars aliases affAliases val of
                            Just aff -> Map.insert nm aff cAff
                            Nothing -> cAff
                          ir' = case matchFusedOptCall currentMod val of
                            Just (OptArrayIndex arrE idxE)
                              | Just arrNm <- localVarName arrE
                              , Just iv <- resolveInvariantOffsetWith invVars idxE
                              , k <- Tuple arrNm (Tuple iv.baseVar iv.off)
                              , Set.member k invIntKeysSet -> Map.insert nm k invReadVars
                            _ -> Map.delete nm invReadVars
                      in mergeH valH (goM inv' aliases' aff' ir' body)
                    NeutralExpr (Abs _ _) -> { vars: Set.empty, reads: Set.empty }
                    NeutralExpr (UncurriedAbs _ _) -> { vars: Set.empty, reads: Set.empty }
                    NeutralExpr (UncurriedEffectAbs _ _) -> { vars: Set.empty, reads: Set.empty }
                    NeutralExpr (LetRec _ _ _) -> { vars: Set.empty, reads: Set.empty }
                    NeutralExpr (PrimOp (Op2 (OpIntNum OpMultiply) a b)) ->
                      let chH = mergeH (goM invVars aliases affAliases invReadVars a) (goM invVars aliases affAliases invReadVars b)
                      in if isExactInt32Mul a b then chH
                         else case hitOperand invVars invReadVars a of
                           Just ha | not (Set.isEmpty ha.vars && Set.isEmpty ha.reads) -> mergeH ha chH
                           _ -> case hitOperand invVars invReadVars b of
                             Just hb | not (Set.isEmpty hb.vars && Set.isEmpty hb.reads) -> mergeH hb chH
                             _ -> chH
                    other -> Array.foldl (\acc ch -> mergeH acc (goM invVars aliases affAliases invReadVars ch)) { vars: Set.empty, reads: Set.empty } (exprChildren other)
              in goM invariantIntVars Map.empty Map.empty Map.empty (stripEff hdr.contArm)
            collectClosureCaptures e = case stripCodegenWrappers e of
              NeutralExpr (EffectBind _ _ val body) ->
                Set.union (collectClosureCaptures (stripEffectDefer val)) (collectClosureCaptures body)
              NeutralExpr (Branch bs fb) ->
                Array.foldl (\s (Pair c arm) -> Set.union s (Set.union (collectClosureCaptures c) (collectClosureCaptures (stripEff arm)))) (collectClosureCaptures (stripEff fb)) (NonEmptyArray.toArray bs)
              NeutralExpr (Abs ps b) ->
                Set.difference (freeVariables b) (Set.fromFoldable (map (\(Tuple m l) -> identOf m l) (NonEmptyArray.toArray ps)))
              NeutralExpr (UncurriedAbs ps b) ->
                Set.difference (freeVariables b) (Set.fromFoldable (map (\(Tuple m l) -> identOf m l) ps))
              NeutralExpr (UncurriedEffectAbs ps b) ->
                Set.difference (freeVariables b) (Set.fromFoldable (map (\(Tuple m l) -> identOf m l) ps))
              NeutralExpr (EffectDefer b) -> freeVariables b
              NeutralExpr (LetRec _ bs b) ->
                let ns = Set.fromFoldable (map (\(Tuple (Ident n) _) -> sanitizeIdent n) (NonEmptyArray.toArray bs))
                in Set.difference (Set.union (freeVariables b) (Array.foldl (\s (Tuple _ v) -> Set.union s (freeVariables v)) Set.empty (NonEmptyArray.toArray bs))) ns
              _ -> Array.foldl (\s ch -> Set.union s (collectClosureCaptures ch)) Set.empty (exprChildren e)
            contFvs = freeVariables hdr.contArm
            contBoundNames = boundNames hdr.contArm
            contClosureCaps = collectClosureCaptures (stripEff hdr.contArm)
            alreadyI32 = activeInt32Vars r stLoop
            narrowI32Vars =
              if not (bodyUsesInt32Ops currentMod hdr.contArm) then []
              else Array.mapMaybe (\(Tuple nm ty) ->
                if nm /= "_"
                  && nm /= idxVar
                  && unwrapType ty == Int
                  && Set.member nm contFvs
                  && not (Map.member nm r.intSTArrVars)
                  && not (Map.member nm r.intRefVars)
                  && not (Map.member nm r.valRefVars)
                  && not (Map.member nm r.intArraySliceVars)
                  && not (Map.member nm r.numArraySliceVars)
                  && not (Map.member nm r.boxedArraySliceVars)
                  && not (Map.member nm r.adtArraySliceVars)
                  && not (Set.member nm alreadyI32)
                  && not (Set.member nm contClosureCaps)
                  && not (Set.member nm contBoundNames)
                then Just nm
                else Nothing
              ) (Map.toUnfoldable effBound :: Array (Tuple String ExprType))
        guard (not (Array.null provenIntEntries && Array.null provenNumEntries && Array.null provenSTEntries && Array.null provenSTRoEntries && Array.null provenSTAffineEntries && Array.null provenInvIntEntries && Array.null provenInvNumEntries))
        let allMinOffs =
              map (\(Tuple _ x) -> x.minOff) provenIntEntries
              <> map (\(Tuple _ x) -> x.minOff) provenNumEntries
              <> map (\(Tuple _ x) -> x.minOff) provenSTEntries
              <> map (\x -> case x.aff of
                   AffRowMajor a -> a.off
                   AffColMajor a -> a.off) provenSTAffineEntries
            minStart = Array.foldl (\m off -> max m (-off)) 0 allMinOffs
            provenBoundedVars = Map.keys scanned.boundedUsed
            boundedEqHi = Array.foldl (\s req -> Set.union s req.needEqHi) Set.empty (Array.fromFoldable (Map.values scanned.boundedUsed))
            boundedEqHiConst = Array.foldl (\s req -> Set.union s req.needEqHiConst) Set.empty (Array.fromFoldable (Map.values scanned.boundedUsed))
            boundedInRange = Array.foldl (\s req -> Set.union s req.needInRange) Set.empty (Array.fromFoldable (Map.values scanned.boundedUsed))
            needZeroStart = not (Set.isEmpty provenBoundedVars)
            clb :: CountedLoopBounds
            clb =
              { idxVar
              , usizeVar: "__rng_j"
              , invariantIntVars
              , idxAliases: Map.empty
              , affineAliases: Map.empty
              , provenIntSlices: Map.fromFoldable (map (\(Tuple k v) -> Tuple k { sliceVar: v.sliceVar, base: v.base, minOff: v.minOff, maxOff: v.maxOff }) provenIntEntries)
              , provenNumSlices: Map.fromFoldable (map (\(Tuple k v) -> Tuple k { sliceVar: v.sliceVar, base: v.base, minOff: v.minOff, maxOff: v.maxOff }) provenNumEntries)
              , provenSTArrs: Map.fromFoldable (map (\(Tuple k v) -> Tuple k { sliceVar: v.sliceVar, base: v.base, elemKind: v.elemKind, readOnly: v.readOnly, minOff: v.minOff, maxOff: v.maxOff }) provenSTEntries)
              , provenSTRoSlices: Map.fromFoldable (map (\x -> Tuple (Tuple x.arrNm x.base) { sliceVar: x.sliceVar, elemKind: x.elemKind, minOff: x.minOff, maxOff: x.maxOff }) provenSTRoEntries)
              , provenSTAffine: Map.fromFoldable (map (\x -> Tuple (Tuple x.arrNm x.aff) { sliceVar: x.sliceVar, elemKind: x.elemKind, indexExpr: x.indexExpr }) provenSTAffineEntries)
              , provenInvIntReads: Map.fromFoldable (map (\x -> Tuple (Tuple x.arrNm (Tuple x.baseVar x.off)) x.hoistedVar) provenInvIntEntries)
              , guardedInvIntReads: Set.empty
              , provenInvNumReads: Map.fromFoldable (map (\x -> Tuple (Tuple x.arrNm (Tuple x.baseVar x.off)) x.hoistedVar) provenInvNumEntries)
              , boundedRoVars: provenBoundedVars
              , boundedRoIdxAliases: Map.empty
              }
        pure { idxVar, hdr, minStart, hasEarlyExit: tailStepInfo.hasEarlyExit, provenIntEntries, provenNumEntries, provenSTEntries, provenSTRoEntries, provenSTAffineEntries, provenInvIntEntries, provenInvNumEntries, clb, narrowI32Vars, mulInvVars: collectMulHits.vars, mulInvReads: collectMulHits.reads, needZeroStart, boundedEqHi, boundedEqHiConst, boundedInRange }
  in case mbPlan of
    Nothing -> fallbackLoop
    Just plan ->
      let hiRaw = emitExpr renames valueEnums currentMod allZeroArity (r { targetUnboxedRet = Nothing, targetUnboxedEffScalar = Nothing }) Nothing aritiesMap globalClassFields effBound loopBodyAlive false plan.hdr.hiExpr
          hiCode = boxUnbox renames valueEnums globalClassFields currentMod Int (inferTypeExpr currentMod aritiesMap globalClassFields effBound plan.hdr.hiExpr) hiRaw
          hiInclExpr = if plan.hdr.inclusive then "__st_hi_raw" else "__st_hi_raw.wrapping_sub(1)"
          baseVarsUsed = Set.fromFoldable $
            Array.mapMaybe (\(Tuple _ x) -> x.base) plan.provenIntEntries
            <> Array.mapMaybe (\(Tuple _ x) -> x.base) plan.provenNumEntries
            <> Array.mapMaybe (\(Tuple _ x) -> x.base) plan.provenSTEntries
            <> Array.mapMaybe _.base plan.provenSTRoEntries
          roSumExpr mbBase idxExpr off =
            let bSum = case mbBase of
                  Nothing -> idxExpr
                  Just bv -> "(" <> bv <> " + " <> idxExpr <> ")"
            in if off == 0 then bSum
               else if off > 0 then "(" <> bSum <> " + " <> show off <> "_i64)"
               else "(" <> bSum <> " - " <> show (-off) <> "_i64)"
          roGuards = map (\x ->
            let loE = roSumExpr x.base plan.idxVar x.minOff
                hiE = roSumExpr x.base "__st_hi_incl" x.maxOff
            in loE <> " >= 0_i64 && (" <> hiE <> " as usize) < " <> x.srcVar <> ".len()"
          ) plan.provenSTRoEntries
          hiMaxBound = if Set.isEmpty baseVarsUsed && Array.null plan.provenSTAffineEntries then "2147483640_i64" else "1073741820_i64"
          baseGuards = map (\bv -> bv <> " >= 0_i64 && " <> bv <> " < 1073741820_i64") (Array.fromFoldable baseVarsUsed)
          endExprFor mbBase maxOff =
            let baseSum = case mbBase of
                  Nothing -> "__st_hi_incl"
                  Just bv -> "(" <> bv <> " + __st_hi_incl)"
            in if maxOff == 0 then "(" <> baseSum <> " as usize)"
               else if maxOff > 0 then "((" <> baseSum <> " + " <> show maxOff <> "_i64) as usize)"
               else "((" <> baseSum <> " - " <> show (-maxOff) <> "_i64) as usize)"
          endExclExprFor mbBase maxOff =
            let baseLen = case mbBase of
                  Nothing -> "__rng_end_excl"
                  Just bv -> "((" <> bv <> " as usize) + __rng_end_excl)"
            in if maxOff == 0 then baseLen
               else if maxOff > 0 then "(" <> baseLen <> " + " <> show maxOff <> "_usize)"
               else "(" <> baseLen <> " - " <> show (-maxOff) <> "_usize)"
          sliceRange mbBase maxOff = case mbBase of
            Nothing -> ".." <> endExclExprFor Nothing maxOff
            Just bv -> "(" <> bv <> " as usize).." <> endExclExprFor (Just bv) maxOff
          invIdxExpr bv off =
            if off == 0 then bv
            else if off > 0 then "(" <> bv <> ".wrapping_add(" <> show off <> "_i64))"
            else "(" <> bv <> ".wrapping_sub(" <> show (-off) <> "_i64))"
          affEndIdxExpr aff = case aff of
            AffRowMajor a ->
              let hiS = if a.off == 0 then "__st_hi_incl" else if a.off > 0 then "(__st_hi_incl + " <> show a.off <> "_i64)" else "(__st_hi_incl - " <> show (-a.off) <> "_i64)"
              in "(" <> a.rowVar <> " * " <> a.strideVar <> " + " <> hiS <> ")"
            AffColMajor a ->
              let hiS = if a.off == 0 then "__st_hi_incl" else if a.off > 0 then "(__st_hi_incl + " <> show a.off <> "_i64)" else "(__st_hi_incl - " <> show (-a.off) <> "_i64)"
              in "(" <> hiS <> " * " <> a.strideVar <> " + " <> a.colVar <> ")"
          affGuards = map (\x -> case x.aff of
            AffRowMajor a ->
              let loS = if a.off == 0 then plan.idxVar else if a.off > 0 then "(" <> plan.idxVar <> " + " <> show a.off <> "_i64)" else "(" <> plan.idxVar <> " - " <> show (-a.off) <> "_i64)"
              in a.rowVar <> " >= 0_i64 && " <> a.rowVar <> " <= 46340_i64 && " <> a.strideVar <> " > 0_i64 && " <> a.strideVar <> " <= 46340_i64 && (" <> a.rowVar <> " * " <> a.strideVar <> " + " <> loS <> ") >= 0_i64 && (" <> affEndIdxExpr x.aff <> " as usize) < " <> x.srcVar <> ".len()"
            AffColMajor a ->
              let loS = if a.off == 0 then plan.idxVar else if a.off > 0 then "(" <> plan.idxVar <> " + " <> show a.off <> "_i64)" else "(" <> plan.idxVar <> " - " <> show (-a.off) <> "_i64)"
                  hiS = if a.off == 0 then "__st_hi_incl" else if a.off > 0 then "(__st_hi_incl + " <> show a.off <> "_i64)" else "(__st_hi_incl - " <> show (-a.off) <> "_i64)"
              in a.strideVar <> " > 0_i64 && " <> a.strideVar <> " <= 46340_i64 && " <> a.colVar <> " >= 0_i64 && " <> a.colVar <> " <= 1073741820_i64 && " <> hiS <> " <= 46340_i64 && (" <> loS <> " * " <> a.strideVar <> " + " <> a.colVar <> ") >= 0_i64 && (" <> affEndIdxExpr x.aff <> " as usize) < " <> x.srcVar <> ".len()"
          ) plan.provenSTAffineEntries
          invIntGuards = map (\x ->
            let ie = invIdxExpr x.baseVar x.off
            in ie <> " >= 0_i64 && (" <> ie <> " as usize) < " <> x.srcVar <> ".len()"
          ) plan.provenInvIntEntries
          invNumGuards = map (\x ->
            let ie = invIdxExpr x.baseVar x.off
            in ie <> " >= 0_i64 && (" <> ie <> " as usize) < " <> x.srcVar <> ".len()"
          ) plan.provenInvNumEntries
          lenChecks =
            map (\(Tuple _ x) -> endExprFor x.base x.maxOff <> " < " <> x.srcVar <> ".len()") plan.provenIntEntries
            <> map (\(Tuple _ x) -> endExprFor x.base x.maxOff <> " < " <> x.srcVar <> ".len()") plan.provenNumEntries
            <> map (\(Tuple _ x) -> endExprFor x.base x.maxOff <> " < " <> x.srcVar <> ".len()") plan.provenSTEntries
          i32Guards = map (\v -> "((" <> v <> " as i32) as i64) == " <> v) plan.narrowI32Vars
          boundedGuards =
            (if plan.needZeroStart then [ plan.idxVar <> " == 0_i64" ] else [])
            <> map (\v -> v <> " == __st_hi_incl") (Array.fromFoldable plan.boundedEqHi)
            <> map (\k -> show k <> "_i64 == __st_hi_incl") (Array.fromFoldable plan.boundedEqHiConst)
            <> map (\v -> v <> " >= 0_i64 && " <> v <> " <= __st_hi_incl") (Array.fromFoldable plan.boundedInRange)
          condExpr =
            plan.idxVar <> " >= " <> show plan.minStart <> "_i64"
            <> " && __st_hi_incl >= " <> plan.idxVar
            <> " && __st_hi_incl < " <> hiMaxBound
            <> foldMap (\c -> " && " <> c) boundedGuards
            <> foldMap (\c -> " && " <> c) i32Guards
            <> foldMap (\c -> " && " <> c) baseGuards
            <> foldMap (\c -> " && " <> c) lenChecks
            <> foldMap (\c -> " && " <> c) roGuards
            <> foldMap (\c -> " && " <> c) affGuards
            <> foldMap (\c -> " && " <> c) invIntGuards
            <> foldMap (\c -> " && " <> c) invNumGuards
          affArrGroups = Array.foldl (\acc x ->
            let prev = fromMaybe { srcVar: x.srcVar, sliceVar: x.sliceVar, elemKind: x.elemKind, ends: [] } (Map.lookup x.arrNm acc)
            in Map.insert x.arrNm (prev { ends = Array.snoc prev.ends ("(" <> affEndIdxExpr x.aff <> " as usize + 1_usize)") }) acc
          ) Map.empty plan.provenSTAffineEntries
          affSliceBinds =
            foldMap (\(Tuple _ g) ->
              let elemTy = stArrElemRustType g.elemKind
                  maxEnd = Array.foldl (\cur e -> if cur == "" then e else cur <> ".max(" <> e <> ")") "" g.ends
              in "        let " <> g.sliceVar <> ": &[" <> elemTy <> "] = &" <> g.srcVar <> "[.." <> maxEnd <> "];\n"
            ) (Map.toUnfoldable affArrGroups :: Array (Tuple String { srcVar :: String, sliceVar :: String, elemKind :: STArrElemKind, ends :: Array String }))
            <> foldMap (\x -> case x.aff of
              AffRowMajor a ->
                "        let __st_aff_b_" <> show x.idx <> ": usize = (" <> a.rowVar <> " * " <> a.strideVar <> ") as usize;\n"
              AffColMajor a ->
                "        let __st_aff_st_" <> show x.idx <> ": usize = " <> a.strideVar <> " as usize;\n"
                <> "        let __st_aff_c_" <> show x.idx <> ": usize = " <> a.colVar <> " as usize;\n"
            ) plan.provenSTAffineEntries
          invHoistBinds =
            foldMap (\x ->
              let ie = invIdxExpr x.baseVar x.off
                  elem = x.srcVar <> "[" <> ie <> " as usize]"
                  val = if x.isI32 then "(" <> elem <> " as i64)" else elem
              in "        let " <> x.hoistedVar <> ": i64 = " <> val <> ";\n"
            ) plan.provenInvIntEntries
            <> foldMap (\x ->
              let ie = invIdxExpr x.baseVar x.off
              in "        let " <> x.hoistedVar <> ": f64 = " <> x.srcVar <> "[" <> ie <> " as usize];\n"
            ) plan.provenInvNumEntries
          sliceBinds =
            foldMap (\(Tuple arrNm x) ->
              let elemTy = if Set.member arrNm r.byteSliceVars then "u8" else if Set.member arrNm r.int32SliceVars then "i32" else "i64"
              in "        let " <> x.sliceVar <> ": &[" <> elemTy <> "] = &" <> x.srcVar <> "[" <> sliceRange x.base x.maxOff <> "];\n"
            ) plan.provenIntEntries
            <> foldMap (\(Tuple _ x) ->
              "        let " <> x.sliceVar <> ": &[f64] = &" <> x.srcVar <> "[" <> sliceRange x.base x.maxOff <> "];\n"
            ) plan.provenNumEntries
            <> foldMap (\(Tuple _ x) ->
              let elemTy = stArrElemRustType x.elemKind
              in if x.readOnly then
                   "        let " <> x.sliceVar <> ": &[" <> elemTy <> "] = &" <> x.srcVar <> "[" <> sliceRange x.base x.maxOff <> "];\n"
                 else
                   "        let " <> x.sliceVar <> ": &mut [" <> elemTy <> "] = &mut " <> x.srcVar <> "[" <> sliceRange x.base x.maxOff <> "];\n"
            ) plan.provenSTEntries
            <> foldMap (\x ->
              let elemTy = stArrElemRustType x.elemKind
                  loE = roSumExpr x.base plan.idxVar x.minOff
                  hiE = roSumExpr x.base "__st_hi_incl" (x.maxOff + 1)
              in "        let " <> x.sliceVar <> ": &[" <> elemTy <> "] = &" <> x.srcVar <> "[(" <> loE <> " as usize)..(" <> hiE <> " as usize)];\n"
            ) plan.provenSTRoEntries
            <> affSliceBinds
            <> invHoistBinds
          startBind = if Array.null plan.provenSTRoEntries then "" else "        let __rng_start: usize = " <> (if plan.needZeroStart then "0_usize" else plan.idxVar <> " as usize") <> ";\n"
          loopStartExpr = if plan.needZeroStart then "0_usize" else if Array.null plan.provenSTRoEntries then "(" <> plan.idxVar <> " as usize)" else "__rng_start"
          narrowI32Decls = foldMap (\v -> "        let mut " <> v <> ": i32 = " <> v <> " as i32;\n") plan.narrowI32Vars
          widenI32Decls = foldMap (\v -> "        let mut " <> v <> ": i64 = " <> v <> " as i64;\n") plan.narrowI32Vars
          earlyLabel = "'__purust_rng_early_" <> show r.labelDepth
          provenIntSTArrs = Array.foldl (\acc (Tuple arrNm x) ->
            case x.base of
              Nothing -> case Map.lookup arrNm acc of
                Just stI -> Map.insert arrNm (stI { vecVar = x.sliceVar }) acc
                Nothing -> acc
              Just _ -> acc
          ) r.intSTArrVars plan.provenSTEntries
          baseContReuse = r
            { countedLoopBounds = Just plan.clb
            , intSTArrVars = provenIntSTArrs
            , localInt32Vars = Set.union r.localInt32Vars (Set.fromFoldable plan.narrowI32Vars)
            , labelDepth = if plan.hasEarlyExit then r.labelDepth + 1 else r.labelDepth
            }
          emitForWith ctx =
            let bodyCode = emitExpr renames valueEnums currentMod allZeroArity ctx stLoop aritiesMap globalClassFields effBound loopBodyAlive true plan.hdr.contArm
            in if plan.hasEarlyExit then
                 earlyLabel <> ": {\n"
                 <> "            for __rng_j in " <> loopStartExpr <> "..__rng_end_excl {\n"
                 <> "                let mut " <> plan.idxVar <> ": i64 = __rng_j as i64;\n"
                 <> "                #[allow(unreachable_code)]\n"
                 <> "                { let __rng_ret = { " <> bodyCode <> " }; break " <> earlyLabel <> " std::option::Option::Some(__rng_ret); }\n"
                 <> "            }\n"
                 <> "            std::option::Option::None\n"
                 <> "        }"
               else
                 "        for __rng_j in " <> loopStartExpr <> "..__rng_end_excl {\n"
                 <> "            let mut " <> plan.idxVar <> ": i64 = __rng_j as i64;\n"
                 <> "            #[allow(unreachable_code)]\n"
                 <> "            let _ = { " <> bodyCode <> " };\n"
                 <> "        }\n"
          smallMulConds =
            map (\v -> "((" <> v <> ".wrapping_add(2097152_i64) as u64) <= 4194304_u64)") (Array.fromFoldable plan.mulInvVars)
            <> Array.mapMaybe (\x ->
              if Set.member (Tuple x.arrNm (Tuple x.baseVar x.off)) plan.mulInvReads then
                Just ("((" <> x.hoistedVar <> ".wrapping_add(2097152_i64) as u64) <= 4194304_u64)")
              else Nothing
            ) plan.provenInvIntEntries
          forLoopCode =
            if Array.null smallMulConds then
              narrowI32Decls
              <> (if plan.hasEarlyExit then "        let __rng_early = " <> emitForWith baseContReuse <> ";\n" else emitForWith baseContReuse)
              <> widenI32Decls
            else
              let fastMulReuse = baseContReuse
                    { countedLoopBounds = Just (plan.clb { guardedInvIntReads = plan.mulInvReads })
                    , smallMulIntVars = Set.union baseContReuse.smallMulIntVars plan.mulInvVars
                    }
                  mulGuard = String.joinWith " && " smallMulConds
              in "        let __st_small_mul: bool = " <> mulGuard <> ";\n"
                 <> narrowI32Decls
                 <> (if plan.hasEarlyExit then "        let __rng_early = if __st_small_mul {\n            " else "        if __st_small_mul {\n")
                 <> emitForWith fastMulReuse
                 <> (if plan.hasEarlyExit then "\n        } else {\n            " else "        } else {\n")
                 <> emitForWith baseContReuse
                 <> (if plan.hasEarlyExit then "\n        };\n" else "        }\n")
                 <> widenI32Decls
          exitLoop = map (\l -> l { tco = false }) stLoop
          exitRaw = emitExpr renames valueEnums currentMod allZeroArity r exitLoop aritiesMap globalClassFields effBound loopBodyAlive true plan.hdr.exitArm
          exitCode =
            if executesInEffectBlockWith r currentMod plan.hdr.exitArm || isEffectNode plan.hdr.exitArm || isJust r.targetUnboxedEffScalar || isJust r.targetUnboxedRet then exitRaw
            else evalEffectCode (boxUnbox renames valueEnums globalClassFields currentMod Any (inferTypeExpr currentMod aritiesMap globalClassFields effBound plan.hdr.exitArm) exitRaw)
          afterLoopCode =
            if plan.hasEarlyExit then
              "        match __rng_early {\n"
              <> "            std::option::Option::Some(__rng_v) => __rng_v,\n"
              <> "            std::option::Option::None => {\n"
              <> "                " <> plan.idxVar <> " = __rng_end_excl as i64;\n"
              <> "                " <> exitCode <> "\n"
              <> "            }\n"
              <> "        }\n"
            else
              "        " <> plan.idxVar <> " = __rng_end_excl as i64;\n"
              <> "        " <> exitCode <> "\n"
      in "{\n"
         <> "    let __st_hi_raw: i64 = " <> hiCode <> ";\n"
         <> "    let __st_hi_incl: i64 = " <> hiInclExpr <> ";\n"
         <> "    if " <> condExpr <> " {\n"
         <> "        let __rng_end_excl: usize = (__st_hi_incl + 1_i64) as usize;\n"
         <> startBind
         <> sliceBinds
         <> forLoopCode
         <> afterLoopCode
         <> "    } else {\n"
         <> "        " <> wrapColdFallback fallbackLoop <> "\n"
         <> "    }\n"
         <> "}"
