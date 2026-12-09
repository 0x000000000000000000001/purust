-- | ST counted loops, mutable ref/STArray updates, pure/Effect TailRec, CPS defunctionalization, and direct StateT traverse.
module Purust.CodeGen.EffectEmit
  ( emitSTCountedLoop
  , emitInlineRefModify
  , emitInlineEffectLoop
  , emitScalarLoopAssign
  , emitTailRecPure
  , emitTailRecEffect
  , tryEmitCpsDefunc
  , emitDirectStateIdTraverse
  , emitSTArrPokeExpr
  , tryEmitSTWorkerCall
  , emitDiscardedIntCellEffect
  ) where

import Prelude
import Control.Alternative (guard)
import PureScript.Backend.Optimizer.Syntax (BackendSyntax(..), BackendAccessor(..), BackendOperator(..), BackendOperator2(..), BackendOperatorNum(..), BackendOperatorOrd(..), BackendEffect(..), Pair(..), Level(..))
import PureScript.Backend.Optimizer.Syntax as Syn
import PureScript.Backend.Optimizer.Semantics (NeutralExpr(..))
import Purust.RecordLayouts (lookupRecordFieldKind)
import Purust.DataLayout (ValueEnums, isValueEnum)
import PureScript.Backend.Optimizer.CoreFn (ExprType(..), Ident(..), Literal(..), ModuleName(..), ProperName(..), Prop(..), Qualified(..))
import Data.String as String
import Data.Array as Array
import Data.Array.NonEmpty as NonEmptyArray
import Data.Foldable (foldMap)
import Data.Traversable (traverse)
import Data.Newtype (unwrap)
import Data.Tuple (Tuple(..))
import Data.Set (Set)
import Data.Set as Set
import Data.Map as Map
import Data.String.Pattern (Pattern(..), Replacement(..))
import Data.Maybe (Maybe(..), fromMaybe, isJust, isNothing)
import Purust.CodeGen.Types (UnboxedRetKind(..), STArrElemKind(..), STWorkerRetKind(..), STWorkerSpec, CountedLoopBounds, ReuseContext, LoopContext, InlineEffectLoop(..), PureTailRecKind(..), ScalarFieldInfo, FusedOptCall(..), CpsTree(..), EmitExprFn)
import Purust.CodeGen.TypeRepr (stArrElemType, stArrElemRustType, stArrStoreVal, stArrGetOpt, stArrGetOptTyped, isUnboxedRecordScalarTy, emitRecordFieldMut, boxScalarForRecordSetter, boxSTWorkerRet, closedRecordStruct, unwrapType, codegenExprTypeWithValueEnums, boxUnbox, extractAllArgTypes, extractFinalRetType, exprChildren, stripCodegenWrappers, directCallName, isEffectNode, extractDirectAbsParams, localVarName, freeVariables, fieldBase, recordFieldIdent, sanitizeIdent, sharedAdtUnboxInner, normalizeUnboxedFieldTy, unboxedRetRustType)
import Purust.CodeGen.IrCore (hasTailSelfCall, extractPeekImplCall, extractTryImplCall, extractStateValueBody, inferTypeExpr, isStateIdAppExpr, eqPureKeyExpr, matchIntRefRead, shadowReuseVars)
import Purust.CodeGen.IrAnalysis (argLoopContext, copyScalarType, stripEffectLambda, resolveCountedOffsetWith, resolveCountedOffset, countedUsizeExpr, extractFusedPeekBranch, extractFusedTryBranch, extractFusedPeekLet, expandSmallDirectEffCalls, evalEffectCode, extractTailRecCallback, matchFusedOptCall, onlyCtorFieldOrTagReads, varUsesTagOrField)
import Purust.CodeGen.IrSimplify (inlineRefModifyCall, hoistLoopAsciiStrs, detectBoxedAdtSwitch, expandLocalFnCaptures)
import Purust.CodeGen.ArrayAnalysis (maySetFastExnWith, maySetFastExn, mayThrowInTryWith, inlineEffectLetWith, wrapHoistedLoopArraySlices, executesInEffectBlockWith, matchActiveSTWorkerCall, inferEffectScalarLeafTyWith, expandLocalCtorHelpers)
import Purust.CodeGen.LoopAnalysis (analyzeScalarTailRecRecord, analyzeClosedLoopCellWithSelf, wrapClosedLoopCell, onlyBorrowedRefPropUses, detectUnboxedLetKind)
import Purust.CodeGen.PrimEmit (emitFusedOptExpr)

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
      extractPokeCall expr = case stripCodegenWrappers expr of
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
        let allTailStepByOne inv aliases expr = case stripEff expr of
              NeutralExpr (Let mbId lvl val body) ->
                let nm = identOf mbId lvl
                    inv' = Set.delete nm inv
                    cleanAliases = Map.filter (\co -> co.base /= Just nm) (Map.delete nm aliases)
                    aliases' = case resolveCountedOffsetWith idxVar inv aliases val of
                      Just co | co.base /= Just nm -> Map.insert nm co cleanAliases
                      _ -> cleanAliases
                in nm /= idxVar && nm /= loopName && not (containsSelfRef val) && allTailStepByOne inv' aliases' body
              NeutralExpr (EffectBind mbId lvl val body) ->
                let nm = identOf mbId lvl
                    inv' = Set.delete nm inv
                    aliases' = Map.filter (\co -> co.base /= Just nm) (Map.delete nm aliases)
                in nm /= idxVar && nm /= loopName && not (containsSelfRef val) && allTailStepByOne inv' aliases' body
              NeutralExpr (LetRec _ bs body) ->
                let names = map (\(Tuple (Ident n) _) -> sanitizeIdent n) (NonEmptyArray.toArray bs)
                    valsOk = Array.all (\(Tuple _ v) -> not (containsSelfRef v)) (NonEmptyArray.toArray bs)
                    inv' = Array.foldl (\s nm -> Set.delete nm s) inv names
                    aliases' = Array.foldl (\m nm -> Map.filter (\co -> co.base /= Just nm) (Map.delete nm m)) aliases names
                in not (Array.elem idxVar names) && not (Array.elem loopName names) && valsOk && allTailStepByOne inv' aliases' body
              NeutralExpr (Branch bs fb) ->
                allTailStepByOne inv aliases fb && Array.all (\(Pair c b) -> not (containsSelfRef c) && allTailStepByOne inv aliases b) (NonEmptyArray.toArray bs)
              NeutralExpr (App fn args) ->
                let argsArr = NonEmptyArray.toArray args
                in isSelfRef fn
                  && Array.length argsArr == Array.length sanParams
                  && Array.all (\a -> not (containsSelfRef a)) argsArr
                  && (Array.index argsArr idxParamIdx >>= resolveCountedOffsetWith idxVar inv aliases) == Just { base: Nothing, off: 1 }
                  && Array.all (\(Tuple i p) ->
                       i == idxParamIdx || p == "_" || Set.member p effVarying || (Array.index argsArr i >>= localVarName) == Just p
                     ) (Array.mapWithIndex Tuple sanParams)
              NeutralExpr (UncurriedApp fn argsArr) ->
                isSelfRef fn
                  && Array.length argsArr == Array.length sanParams
                  && Array.all (\a -> not (containsSelfRef a)) argsArr
                  && (Array.index argsArr idxParamIdx >>= resolveCountedOffsetWith idxVar inv aliases) == Just { base: Nothing, off: 1 }
                  && Array.all (\(Tuple i p) ->
                       i == idxParamIdx || p == "_" || Set.member p effVarying || (Array.index argsArr i >>= localVarName) == Just p
                     ) (Array.mapWithIndex Tuple sanParams)
              _ -> false
        guard (allTailStepByOne invariantIntVars Map.empty hdr.contArm)
        let emptyAcc = { intSlices: Map.empty, numSlices: Map.empty, stArrs: Map.empty, badInt: Set.empty, badNum: Set.empty, badST: Set.empty }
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
                 , badInt: Set.union cInt (Set.union a.badInt b.badInt)
                 , badNum: Set.union cNum (Set.union a.badNum b.badNum)
                 , badST: Set.union cST (Set.union a.badST b.badST)
                 }
            disqualifyFvs e acc =
              let fvs = freeVariables e
                  hitST = Set.filter (\nm -> Map.member nm r.intSTArrVars) fvs
              in acc { badST = Set.union hitST acc.badST }
            scan inv aliases e = case stripCodegenWrappers e of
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
                    shadowBad = if Map.member nm r.intSTArrVars then Set.singleton nm else Set.empty
                in case isFusedPeek, extractPeekImplCall currentMod realVal of
                  true, Just pk ->
                    let idxAcc = scan inv aliases pk.idx
                        arrAcc = case localVarName pk.arr of
                          Just arrNm | Map.member arrNm r.intSTArrVars ->
                            case resolveCountedOffsetWith idxVar inv aliases pk.idx of
                              Just co -> emptyAcc { stArrs = Map.singleton arrNm { base: co.base, minOff: co.off, maxOff: co.off } }
                              Nothing -> emptyAcc { badST = Set.singleton arrNm }
                          _ -> scan inv aliases pk.arr
                        bodyAcc = scan inv' aliases' body
                        res = mergeAcc (mergeAcc idxAcc arrAcc) bodyAcc
                    in res { badST = Set.union shadowBad res.badST }
                  _, _ ->
                    let valAcc = scan inv aliases realVal
                        bodyAcc = scan inv' aliases' body
                        res = mergeAcc valAcc bodyAcc
                    in res { badST = Set.union shadowBad res.badST }
              NeutralExpr (Let mbId lvl val body) ->
                let nm = identOf mbId lvl
                    valAcc = scan inv aliases val
                    inv' = Set.delete nm inv
                    cleanAliases = Map.filter (\co -> co.base /= Just nm) (Map.delete nm aliases)
                    aliases' = case resolveCountedOffsetWith idxVar inv aliases val of
                      Just co | co.base /= Just nm -> Map.insert nm co cleanAliases
                      _ -> cleanAliases
                    shadowBad = if Map.member nm r.intSTArrVars then Set.singleton nm else Set.empty
                    bodyAcc = scan inv' aliases' body
                    res = mergeAcc valAcc bodyAcc
                in res { badST = Set.union shadowBad res.badST }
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
                    Just p | p /= idxVar && Set.member p effVarying -> mergeAcc acc (scan inv aliases a)
                    _ -> acc
                ) emptyAcc (Array.mapWithIndex Tuple (NonEmptyArray.toArray args))
              NeutralExpr (UncurriedApp fn args) | isSelfRef fn && Array.length args == Array.length sanParams ->
                Array.foldl (\acc (Tuple i a) ->
                  case Array.index sanParams i of
                    Just p | p /= idxVar && Set.member p effVarying -> mergeAcc acc (scan inv aliases a)
                    _ -> acc
                ) emptyAcc (Array.mapWithIndex Tuple args)
              stripped -> case extractPokeCall stripped of
                Just pk ->
                  let idxAcc = scan inv aliases pk.idx
                      valAcc = scan inv aliases pk.val
                      arrAcc = case localVarName pk.arr of
                        Just arrNm | Just si <- Map.lookup arrNm r.intSTArrVars, not si.readOnly ->
                          case resolveCountedOffsetWith idxVar inv aliases pk.idx of
                            Just co -> emptyAcc { stArrs = Map.singleton arrNm { base: co.base, minOff: co.off, maxOff: co.off } }
                            Nothing -> emptyAcc { badST = Set.singleton arrNm }
                        Just arrNm | Map.member arrNm r.intSTArrVars ->
                          emptyAcc { badST = Set.singleton arrNm }
                        _ -> scan inv aliases pk.arr
                  in mergeAcc (mergeAcc idxAcc valAcc) arrAcc
                Nothing ->
                  let optAcc = case matchFusedOptCall currentMod stripped of
                        Just (OptArrayIndex arrE idxE) ->
                          case localVarName arrE, resolveCountedOffsetWith idxVar inv aliases idxE of
                            Just arrNm, Just co | Map.member arrNm r.intArraySliceVars ->
                              emptyAcc { intSlices = Map.singleton arrNm { base: co.base, minOff: co.off, maxOff: co.off } }
                            Just arrNm, Just co | Map.member arrNm r.numArraySliceVars ->
                              emptyAcc { numSlices = Map.singleton arrNm { base: co.base, minOff: co.off, maxOff: co.off } }
                            _, _ -> emptyAcc
                        _ -> emptyAcc
                  in Array.foldl (\acc ch -> mergeAcc acc (scan inv aliases ch)) optAcc (exprChildren stripped)
            scanned = scan invariantIntVars Map.empty hdr.contArm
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
              else map (\si -> Tuple arrNm { srcVar: si.vecVar, sliceVar: "__st_ub_s_" <> arrNm, base: rng.base, elemKind: si.elemKind, readOnly: si.readOnly, minOff: rng.minOff, maxOff: rng.maxOff })
                (Map.lookup arrNm r.intSTArrVars)
            ) (Map.toUnfoldable scanned.stArrs :: Array (Tuple String { base :: Maybe String, minOff :: Int, maxOff :: Int }))
        guard (not (Array.null provenIntEntries && Array.null provenNumEntries && Array.null provenSTEntries))
        let allMinOffs =
              map (\(Tuple _ x) -> x.minOff) provenIntEntries
              <> map (\(Tuple _ x) -> x.minOff) provenNumEntries
              <> map (\(Tuple _ x) -> x.minOff) provenSTEntries
            minStart = Array.foldl (\m off -> max m (-off)) 0 allMinOffs
            clb :: CountedLoopBounds
            clb =
              { idxVar
              , usizeVar: "__rng_j"
              , invariantIntVars
              , idxAliases: Map.empty
              , provenIntSlices: Map.fromFoldable (map (\(Tuple k v) -> Tuple k { sliceVar: v.sliceVar, base: v.base, minOff: v.minOff, maxOff: v.maxOff }) provenIntEntries)
              , provenNumSlices: Map.fromFoldable (map (\(Tuple k v) -> Tuple k { sliceVar: v.sliceVar, base: v.base, minOff: v.minOff, maxOff: v.maxOff }) provenNumEntries)
              , provenSTArrs: Map.fromFoldable (map (\(Tuple k v) -> Tuple k { sliceVar: v.sliceVar, base: v.base, elemKind: v.elemKind, readOnly: v.readOnly, minOff: v.minOff, maxOff: v.maxOff }) provenSTEntries)
              }
        pure { idxVar, hdr, minStart, provenIntEntries, provenNumEntries, provenSTEntries, clb }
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
          hiMaxBound = if Set.isEmpty baseVarsUsed then "2147483640_i64" else "1073741820_i64"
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
          lenChecks =
            map (\(Tuple _ x) -> endExprFor x.base x.maxOff <> " < " <> x.srcVar <> ".len()") plan.provenIntEntries
            <> map (\(Tuple _ x) -> endExprFor x.base x.maxOff <> " < " <> x.srcVar <> ".len()") plan.provenNumEntries
            <> map (\(Tuple _ x) -> endExprFor x.base x.maxOff <> " < " <> x.srcVar <> ".len()") plan.provenSTEntries
          condExpr =
            plan.idxVar <> " >= " <> show plan.minStart <> "_i64"
            <> " && __st_hi_incl >= " <> plan.idxVar
            <> " && __st_hi_incl < " <> hiMaxBound
            <> foldMap (\c -> " && " <> c) baseGuards
            <> foldMap (\c -> " && " <> c) lenChecks
          sliceBinds =
            foldMap (\(Tuple arrNm x) ->
              let elemTy = if Set.member arrNm r.int32SliceVars then "i32" else "i64"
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
          contReuse = r { countedLoopBounds = Just plan.clb }
          contCode = emitExpr renames valueEnums currentMod allZeroArity contReuse stLoop aritiesMap globalClassFields effBound loopBodyAlive true plan.hdr.contArm
          exitLoop = map (\l -> l { tco = false }) stLoop
          exitRaw = emitExpr renames valueEnums currentMod allZeroArity r exitLoop aritiesMap globalClassFields effBound loopBodyAlive true plan.hdr.exitArm
          exitCode =
            if executesInEffectBlockWith r currentMod plan.hdr.exitArm || isEffectNode plan.hdr.exitArm || isJust r.targetUnboxedEffScalar || isJust r.targetUnboxedRet then exitRaw
            else evalEffectCode (boxUnbox renames valueEnums globalClassFields currentMod Any (inferTypeExpr currentMod aritiesMap globalClassFields effBound plan.hdr.exitArm) exitRaw)
      in "{\n"
         <> "    let __st_hi_raw: i64 = " <> hiCode <> ";\n"
         <> "    let __st_hi_incl: i64 = " <> hiInclExpr <> ";\n"
         <> "    if " <> condExpr <> " {\n"
         <> "        let __rng_end_excl: usize = (__st_hi_incl + 1_i64) as usize;\n"
         <> sliceBinds
         <> "        for __rng_j in (" <> plan.idxVar <> " as usize)..__rng_end_excl {\n"
         <> "            let mut " <> plan.idxVar <> ": i64 = __rng_j as i64;\n"
         <> "            #[allow(unreachable_code)]\n"
         <> "            let _ = { " <> contCode <> " };\n"
         <> "        }\n"
         <> "        " <> plan.idxVar <> " = __rng_end_excl as i64;\n"
         <> "        " <> exitCode <> "\n"
         <> "    } else {\n"
         <> "        " <> fallbackLoop <> "\n"
         <> "    }\n"
         <> "}"

emitInlineRefModify ::
  EmitExprFn ->
  Map.Map String String ->
  ValueEnums ->
  String ->
  Set.Set String ->
  ReuseContext ->
  Map.Map String ExprType ->
  Map.Map String (Array (Tuple String ExprType)) ->
  Map.Map String ExprType ->
  Set.Set String ->
  { kind :: String, fnPrefix :: String, cb :: NeutralExpr, ref :: NeutralExpr } ->
  String
emitInlineRefModify emitExpr renames valueEnums currentMod allZeroArity reuseContext aritiesMap globalClassFields bound alive spec =
  let
    isST = String.contains (Pattern "ST_Internal") spec.fnPrefix
    targetScalar = reuseContext.targetUnboxedEffScalar
    baseCtx = reuseContext { targetUnboxedEffScalar = Nothing }
    wrapScalar code = case targetScalar of
      Just sTy -> boxUnbox renames valueEnums globalClassFields currentMod sTy Any code
      Nothing -> code
    refMode = case localVarName spec.ref of
      Just nm -> case Map.lookup nm baseCtx.hoistedRefs of
        Just h | h.isST == isST -> { bind: "", arg: "&" <> h.cellVar, suffix: "cell_" }
        _ | codegenExprTypeWithValueEnums valueEnums currentMod false (inferTypeExpr currentMod aritiesMap globalClassFields bound spec.ref) == "crate::UnknownType" ->
          { bind: "", arg: "&" <> nm, suffix: "ref_" }
        _ -> { bind: "owned", arg: "__purust_ref", suffix: "" }
      Nothing -> { bind: "owned", arg: "__purust_ref", suffix: "" }
  in case stripCodegenWrappers spec.cb of
    NeutralExpr (Abs params cbBody)
      | [ Tuple mbId lvl ] <- NonEmptyArray.toArray params ->
          let pName = case mbId of
                Just (Ident n) -> sanitizeIdent n
                Nothing -> "lvl_" <> show (unwrap lvl)
              cbTy = inferTypeExpr currentMod aritiesMap globalClassFields bound spec.cb
              pTy = fromMaybe Any (Array.head (extractAllArgTypes cbTy))
              intRefMatch = localVarName spec.ref >>= \nm -> case Map.lookup nm baseCtx.intRefVars of
                Just h | h.isST == isST -> Just h
                _ -> Nothing
          in case intRefMatch of
            Just h ->
              let markWr = case h.trackWritten of
                    Just wv -> wv <> " = true;\n    "
                    Nothing -> ""
                  effPTy = if unwrapType pTy == Int then Int else Any
                  cbBound = if pName == "_" then bound else Map.insert pName effPTy bound
                  paramBind =
                    if pName == "_" then ""
                    else if unwrapType pTy == Int then "let mut " <> pName <> ": i64 = " <> h.valVar <> ";\n    "
                    else "let mut " <> pName <> " = crate::mk_int(" <> h.valVar <> ");\n    "
              in case spec.kind, extractStateValueBody cbBody of
                "modifyImpl", Just sv ->
                  let
                    valTargetTy = fromMaybe Any targetScalar
                    renderLets st idx = case Array.index sv.lets idx of
                      Nothing ->
                        let stateAlive = Set.union alive (freeVariables sv.valueExpr)
                            stateRaw = emitExpr renames valueEnums currentMod allZeroArity baseCtx Nothing aritiesMap globalClassFields st.bound stateAlive false sv.stateExpr
                            stateInt = boxUnbox renames valueEnums globalClassFields currentMod Int (inferTypeExpr currentMod aritiesMap globalClassFields st.bound sv.stateExpr) stateRaw
                            valRaw = emitExpr renames valueEnums currentMod allZeroArity baseCtx Nothing aritiesMap globalClassFields st.bound alive false sv.valueExpr
                            valCode = boxUnbox renames valueEnums globalClassFields currentMod valTargetTy (inferTypeExpr currentMod aritiesMap globalClassFields st.bound sv.valueExpr) valRaw
                        in st.code <> "let __rm_s: i64 = " <> stateInt <> ";\n    let __rm_v = " <> valCode <> ";\n    " <> h.valVar <> " = __rm_s;\n    " <> markWr <> "__rm_v"
                      Just entry ->
                        let restVars = Array.foldl (\acc l -> Set.union acc (freeVariables l.val)) (Set.union (freeVariables sv.stateExpr) (freeVariables sv.valueExpr)) (Array.drop (idx + 1) sv.lets)
                            entryAlive = Set.union alive restVars
                            entryCode = emitExpr renames valueEnums currentMod allZeroArity baseCtx Nothing aritiesMap globalClassFields st.bound entryAlive false entry.val
                            entryTy = inferTypeExpr currentMod aritiesMap globalClassFields st.bound entry.val
                            deadStmt = if Set.member entry.name restVars then "" else "    drop(" <> entry.name <> ");\n"
                        in renderLets { code: st.code <> "let mut " <> entry.name <> " = " <> entryCode <> ";\n" <> deadStmt <> "    ", bound: Map.insert entry.name entryTy st.bound } (idx + 1)
                    svBody = renderLets { code: paramBind, bound: cbBound } 0
                  in "{\n    " <> svBody <> "\n}"
                "modify_", _ ->
                  let bodyRaw = emitExpr renames valueEnums currentMod allZeroArity baseCtx Nothing aritiesMap globalClassFields cbBound alive false cbBody
                      nextInt = boxUnbox renames valueEnums globalClassFields currentMod Int (inferTypeExpr currentMod aritiesMap globalClassFields cbBound cbBody) bodyRaw
                  in "{\n    " <> paramBind <> h.valVar <> " = " <> nextInt <> ";\n    " <> markWr <> "purust_core::Value::Unit\n}"
                _, _ ->
                  let bodyRaw = emitExpr renames valueEnums currentMod allZeroArity baseCtx Nothing aritiesMap globalClassFields cbBound alive false cbBody
                      nextInt = boxUnbox renames valueEnums globalClassFields currentMod Int (inferTypeExpr currentMod aritiesMap globalClassFields cbBound cbBody) bodyRaw
                      retVal = case targetScalar of
                        Just sTy -> boxUnbox renames valueEnums globalClassFields currentMod sTy Int h.valVar
                        Nothing -> "crate::mk_int(" <> h.valVar <> ")"
                  in "{\n    " <> paramBind <> h.valVar <> " = " <> nextInt <> ";\n    " <> markWr <> retVal <> "\n}"
            Nothing ->
              let aliveForRef = Set.union alive (Set.delete pName (freeVariables cbBody))
                  refBind = if refMode.bind == "owned" then
                      let refRaw = emitExpr renames valueEnums currentMod allZeroArity baseCtx Nothing aritiesMap globalClassFields bound aliveForRef false spec.ref
                          refCode = boxUnbox renames valueEnums globalClassFields currentMod Any (inferTypeExpr currentMod aritiesMap globalClassFields bound spec.ref) refRaw
                      in "    let __purust_ref = " <> refCode <> ";\n"
                    else ""
                  cbBound = if pName == "_" then bound else Map.insert pName pTy bound
                  paramBind = if pName == "_" then "let _ = __purust_ref_cur;\n" else "let mut " <> pName <> " = " <> boxUnbox renames valueEnums globalClassFields currentMod pTy Any "__purust_ref_cur" <> ";\n"
              in case spec.kind, extractStateValueBody cbBody of
                "modifyImpl", Just sv ->
                  let
                    renderLets st idx = case Array.index sv.lets idx of
                      Nothing ->
                        let stateAlive = Set.union alive (freeVariables sv.valueExpr)
                            stateRaw = emitExpr renames valueEnums currentMod allZeroArity baseCtx Nothing aritiesMap globalClassFields st.bound stateAlive false sv.stateExpr
                            stateCode = boxUnbox renames valueEnums globalClassFields currentMod Any (inferTypeExpr currentMod aritiesMap globalClassFields st.bound sv.stateExpr) stateRaw
                            valRaw = emitExpr renames valueEnums currentMod allZeroArity baseCtx Nothing aritiesMap globalClassFields st.bound alive false sv.valueExpr
                            valCode = boxUnbox renames valueEnums globalClassFields currentMod Any (inferTypeExpr currentMod aritiesMap globalClassFields st.bound sv.valueExpr) valRaw
                        in st.code <> "    (" <> stateCode <> ", " <> valCode <> ")"
                      Just entry ->
                        let restVars = Array.foldl (\acc l -> Set.union acc (freeVariables l.val)) (Set.union (freeVariables sv.stateExpr) (freeVariables sv.valueExpr)) (Array.drop (idx + 1) sv.lets)
                            entryAlive = Set.union alive restVars
                            entryCode = emitExpr renames valueEnums currentMod allZeroArity baseCtx Nothing aritiesMap globalClassFields st.bound entryAlive false entry.val
                            entryTy = inferTypeExpr currentMod aritiesMap globalClassFields st.bound entry.val
                            deadStmt = if Set.member entry.name restVars then "" else "    drop(" <> entry.name <> ");\n"
                        in renderLets { code: st.code <> "    let mut " <> entry.name <> " = " <> entryCode <> ";\n" <> deadStmt, bound: Map.insert entry.name entryTy st.bound } (idx + 1)
                    svBody = renderLets { code: paramBind, bound: cbBound } 0
                  in wrapScalar ("{\n" <> refBind <> "    " <> spec.fnPrefix <> "modifyImpl_" <> refMode.suffix <> "sv(|mut __purust_ref_cur: crate::UnknownType| -> (crate::UnknownType, crate::UnknownType) {\n    " <> svBody <> "\n    }, " <> refMode.arg <> ")\n}")
                _, _ ->
                  let bodyRaw = emitExpr renames valueEnums currentMod allZeroArity baseCtx Nothing aritiesMap globalClassFields cbBound alive false cbBody
                      bodyCode = boxUnbox renames valueEnums globalClassFields currentMod Any (inferTypeExpr currentMod aritiesMap globalClassFields cbBound cbBody) bodyRaw
                      helperName = case spec.kind of
                        "modify_" -> spec.fnPrefix <> "modify__" <> refMode.suffix <> "inline"
                        "modify" -> spec.fnPrefix <> "modify_" <> refMode.suffix <> "inline"
                        _ -> spec.fnPrefix <> "modifyImpl_" <> refMode.suffix <> "inline"
                  in wrapScalar ("{\n" <> refBind <> "    " <> helperName <> "(|mut __purust_ref_cur: crate::UnknownType| -> crate::UnknownType {\n    " <> paramBind <> "    " <> bodyCode <> "\n    }, " <> refMode.arg <> ")\n}")
    _ ->
      let aliveForCb = Set.union alive (freeVariables spec.ref)
          cbRaw = emitExpr renames valueEnums currentMod allZeroArity baseCtx Nothing aritiesMap globalClassFields bound aliveForCb false spec.cb
          cbCode = boxUnbox renames valueEnums globalClassFields currentMod (Func [ Any ] Any) (inferTypeExpr currentMod aritiesMap globalClassFields bound spec.cb) cbRaw
          refBind = if refMode.bind == "owned" then
              let refRaw = emitExpr renames valueEnums currentMod allZeroArity baseCtx Nothing aritiesMap globalClassFields bound alive false spec.ref
                  refCode = boxUnbox renames valueEnums globalClassFields currentMod Any (inferTypeExpr currentMod aritiesMap globalClassFields bound spec.ref) refRaw
              in "    let __purust_ref = " <> refCode <> ";\n"
            else ""
      in case spec.kind of
        "modify_" -> "{\n" <> refBind <> "    let __purust_ref_cb = " <> cbCode <> ";\n    " <> spec.fnPrefix <> "modify__" <> refMode.suffix <> "inline(|__purust_ref_cur| (__purust_ref_cb)(__purust_ref_cur), " <> refMode.arg <> ")\n}"
        "modify" -> wrapScalar ("{\n" <> refBind <> "    let __purust_ref_cb = " <> cbCode <> ";\n    " <> spec.fnPrefix <> "modify_" <> refMode.suffix <> "inline(|__purust_ref_cur| (__purust_ref_cb)(__purust_ref_cur), " <> refMode.arg <> ")\n}")
        _ ->
          let refRaw = emitExpr renames valueEnums currentMod allZeroArity baseCtx Nothing aritiesMap globalClassFields bound alive false spec.ref
              refCode = boxUnbox renames valueEnums globalClassFields currentMod Any (inferTypeExpr currentMod aritiesMap globalClassFields bound spec.ref) refRaw
          in wrapScalar (spec.fnPrefix <> "modifyImpl_now(" <> cbCode <> ", " <> refCode <> ")")

emitInlineEffectLoop ::
  EmitExprFn ->
  Map.Map String String ->
  ValueEnums ->
  String ->
  Set.Set String ->
  ReuseContext ->
  Map.Map String ExprType ->
  Map.Map String (Array (Tuple String ExprType)) ->
  Map.Map String ExprType ->
  Set.Set String ->
  InlineEffectLoop ->
  String
emitInlineEffectLoop emitExpr renames valueEnums currentMod allZeroArity reuseContext aritiesMap globalClassFields bound alive loopSpec =
  let
    execEff effCtx effBound effAlive effExpr =
      let realEff = stripEffectLambda effExpr
      in if executesInEffectBlockWith effCtx currentMod realEff then
           emitExpr renames valueEnums currentMod allZeroArity effCtx Nothing aritiesMap globalClassFields effBound effAlive true realEff
         else
           evalEffectCode (boxUnbox renames valueEnums globalClassFields currentMod Any
             (inferTypeExpr currentMod aritiesMap globalClassFields effBound realEff)
             (emitExpr renames valueEnums currentMod allZeroArity effCtx Nothing aritiesMap globalClassFields effBound effAlive false realEff))
  in case loopSpec of
    InlineForLoop isEff lo hi body ->
      let aliveForLo = Set.union alive (Set.union (freeVariables hi) (freeVariables body))
          aliveForHi = Set.union alive (freeVariables body)
          loCode = boxUnbox renames valueEnums globalClassFields currentMod Int (inferTypeExpr currentMod aritiesMap globalClassFields bound lo)
            (emitExpr renames valueEnums currentMod allZeroArity reuseContext Nothing aritiesMap globalClassFields bound aliveForLo false lo)
          hiCode = boxUnbox renames valueEnums globalClassFields currentMod Int (inferTypeExpr currentMod aritiesMap globalClassFields bound hi)
            (emitExpr renames valueEnums currentMod allZeroArity reuseContext Nothing aritiesMap globalClassFields bound aliveForHi false hi)
          exnCheck = if isEff then "        if purust_core::fast_exn::has_pending() { break; }\n" else ""
      in case stripCodegenWrappers body of
        NeutralExpr (Abs params inner)
          | [ Tuple mbId lvl ] <- NonEmptyArray.toArray params ->
              let idxName = case mbId of
                    Just (Ident n) -> sanitizeIdent n
                    Nothing -> "lvl_" <> show (unwrap lvl)
                  innerReal = expandSmallDirectEffCalls currentMod reuseContext.directEffFns (stripEffectLambda inner)
                  loopAlive = Set.union alive (Set.delete idxName (freeVariables innerReal))
                  loopBound = if idxName == "_" then bound else Map.insert idxName Int bound
                  bindIdx = if idxName == "_" then "" else "        let mut " <> idxName <> ": i64 = __purust_for_i;\n"
                  loopParams = if idxName == "_" then Set.empty else Set.singleton idxName
                  hasCell = isJust (analyzeClosedLoopCellWithSelf Nothing valueEnums currentMod reuseContext aritiesMap globalClassFields loopBound loopParams innerReal)
                  emitForLoop ctx isClosed =
                    let emitCore r =
                          let stepStmt = case if isClosed then emitDiscardedIntCellEffect emitExpr renames valueEnums currentMod allZeroArity r aritiesMap globalClassFields loopBound loopAlive innerReal else Nothing of
                                Just s -> "        " <> s <> ";\n"
                                Nothing -> "        drop(" <> execEff r loopBound loopAlive innerReal <> ");\n"
                              chk = if isClosed then "" else exnCheck
                          in "for __purust_for_i in __purust_for_lo..__purust_for_hi {\n" <> bindIdx <> stepStmt <> chk <> "    }\n    crate::Value::Unit"
                    in if isClosed || not hasCell then
                         wrapHoistedLoopArraySlices valueEnums currentMod globalClassFields ctx loopBound loopParams innerReal emitCore
                       else emitCore ctx
                  wrappedFor = wrapClosedLoopCell valueEnums currentMod reuseContext aritiesMap globalClassFields loopBound loopParams innerReal emitForLoop
              in "{\n    let __purust_for_lo: i64 = " <> loCode <> ";\n    let __purust_for_hi: i64 = " <> hiCode <> ";\n    " <> wrappedFor <> "\n}"
        _ ->
          let fnRaw = emitExpr renames valueEnums currentMod allZeroArity reuseContext Nothing aritiesMap globalClassFields bound alive false body
              fnCode = boxUnbox renames valueEnums globalClassFields currentMod (Func [ Int ] Any) (inferTypeExpr currentMod aritiesMap globalClassFields bound body) fnRaw
          in "{\n    let __purust_for_lo: i64 = " <> loCode <> ";\n    let __purust_for_hi: i64 = " <> hiCode <> ";\n    let __purust_for_fn = " <> fnCode <> ";\n    for __purust_for_i in __purust_for_lo..__purust_for_hi {\n        drop(" <> evalEffectCode "(__purust_for_fn)(__purust_for_i)" <> ");\n" <> exnCheck <> "    }\n    crate::Value::Unit\n}"
    InlineWhileLoop isEff cond body ->
      let condReal = stripEffectLambda cond
          bodyReal = stripEffectLambda body
          loopAlive = Set.union alive (Set.union (freeVariables condReal) (freeVariables bodyReal))
          condCode = execEff reuseContext bound loopAlive condReal
          bodyCode = execEff reuseContext bound loopAlive bodyReal
      in if isEff then
        "{\n    loop {\n        let __purust_w_cond = " <> condCode <> ";\n        if purust_core::fast_exn::has_pending() || !__purust_w_cond.unwrap_bool() { break; }\n        drop(" <> bodyCode <> ");\n        if purust_core::fast_exn::has_pending() { break; }\n    }\n    crate::Value::Unit\n}"
      else
        "{\n    while (" <> condCode <> ").unwrap_bool() {\n        drop(" <> bodyCode <> ");\n    }\n    crate::Value::Unit\n}"
    InlineUntilLoop isEff cond ->
      let condReal = stripEffectLambda cond
          loopAlive = Set.union alive (freeVariables condReal)
          condCode = execEff reuseContext bound loopAlive condReal
      in if isEff then
        "{\n    loop {\n        let __purust_u_cond = " <> condCode <> ";\n        if purust_core::fast_exn::has_pending() || __purust_u_cond.unwrap_bool() { break; }\n    }\n    crate::Value::Unit\n}"
      else
        "{\n    while !(" <> condCode <> ").unwrap_bool() {}\n    crate::Value::Unit\n}"
    InlineForeachLoop isEff arr body ->
      let aliveForArr = Set.union alive (freeVariables body)
          arrRaw = emitExpr renames valueEnums currentMod allZeroArity reuseContext Nothing aritiesMap globalClassFields bound aliveForArr false arr
          arrCode = boxUnbox renames valueEnums globalClassFields currentMod Any (inferTypeExpr currentMod aritiesMap globalClassFields bound arr) arrRaw
          exnCheck = if isEff then "            if purust_core::fast_exn::has_pending() { break; }\n" else ""
      in case stripCodegenWrappers body of
        NeutralExpr (Abs params inner)
          | [ Tuple mbId lvl ] <- NonEmptyArray.toArray params ->
              let elName = case mbId of
                    Just (Ident n) -> sanitizeIdent n
                    Nothing -> "lvl_" <> show (unwrap lvl)
                  cbTy = inferTypeExpr currentMod aritiesMap globalClassFields bound body
                  elTy = fromMaybe Any (Array.head (extractAllArgTypes cbTy))
                  innerReal = expandSmallDirectEffCalls currentMod reuseContext.directEffFns (stripEffectLambda inner)
                  loopAlive = Set.union alive (Set.delete elName (freeVariables innerReal))
                  loopBound = if elName == "_" then bound else Map.insert elName elTy bound
                  bindElBoxed = if elName == "_" then "" else "            let mut " <> elName <> " = " <> boxUnbox renames valueEnums globalClassFields currentMod elTy Any "__purust_fe_el" <> ";\n"
                  bindElInt = if elName == "_" then "" else if unwrapType elTy == Int then "            let mut " <> elName <> ": i64 = __purust_fe_el;\n" else "            let mut " <> elName <> " = " <> boxUnbox renames valueEnums globalClassFields currentMod elTy Any "crate::mk_int(__purust_fe_el)" <> ";\n"
                  loopParams = if elName == "_" then Set.empty else Set.singleton elName
                  hasCell = isJust (analyzeClosedLoopCellWithSelf Nothing valueEnums currentMod reuseContext aritiesMap globalClassFields loopBound loopParams innerReal)
                  emitForeach ctx isClosed =
                    let emitCore r =
                          let stepStmt = case if isClosed then emitDiscardedIntCellEffect emitExpr renames valueEnums currentMod allZeroArity r aritiesMap globalClassFields loopBound loopAlive innerReal else Nothing of
                                Just s -> "            " <> s <> ";\n"
                                Nothing -> "            drop(" <> execEff r loopBound loopAlive innerReal <> ");\n"
                              chk = if isClosed then "" else exnCheck
                          in "match purust_core::IntItems::from(&__purust_fe_arr) {\n        purust_core::IntItems::Ints32(__purust_fe_ints) => {\n            for &__purust_fe_el32 in __purust_fe_ints.iter() {\n                let __purust_fe_el: i64 = __purust_fe_el32 as i64;\n" <> bindElInt <> stepStmt <> chk <> "            }\n        }\n        purust_core::IntItems::Ints(__purust_fe_ints) => {\n            for &__purust_fe_el in __purust_fe_ints.iter() {\n" <> bindElInt <> stepStmt <> chk <> "            }\n        }\n        _ => {\n            for __purust_fe_el in __purust_fe_arr.array_iter() {\n" <> bindElBoxed <> stepStmt <> chk <> "            }\n        }\n    }\n    crate::Value::Unit"
                    in if isClosed || not hasCell then
                         wrapHoistedLoopArraySlices valueEnums currentMod globalClassFields ctx loopBound loopParams innerReal emitCore
                       else emitCore ctx
                  wrappedFe = wrapClosedLoopCell valueEnums currentMod reuseContext aritiesMap globalClassFields loopBound loopParams innerReal emitForeach
              in "{\n    let __purust_fe_arr = " <> arrCode <> ";\n    " <> wrappedFe <> "\n}"
        _ ->
          let fnRaw = emitExpr renames valueEnums currentMod allZeroArity reuseContext Nothing aritiesMap globalClassFields bound alive false body
              fnCode = boxUnbox renames valueEnums globalClassFields currentMod (Func [ Any ] Any) (inferTypeExpr currentMod aritiesMap globalClassFields bound body) fnRaw
          in "{\n    let __purust_fe_arr = " <> arrCode <> ";\n    let __purust_fe_fn = " <> fnCode <> ";\n    for __purust_fe_el in __purust_fe_arr.array_iter() {\n        drop(" <> evalEffectCode "(__purust_fe_fn)(__purust_fe_el)" <> ");\n" <> exnCheck <> "    }\n    crate::Value::Unit\n}"

emitScalarLoopAssign
  :: EmitExprFn -> Map.Map String String
  -> ValueEnums
  -> String
  -> Set.Set String
  -> ReuseContext
  -> Map.Map String ExprType
  -> Map.Map String (Array (Tuple String ExprType))
  -> Map.Map String ExprType
  -> Set.Set String
  -> Map.Map String ScalarFieldInfo
  -> String
  -> NeutralExpr
  -> String
emitScalarLoopAssign emitExpr renames valueEnums currentMod allZeroArity reuseContext aritiesMap globalClassFields curBound curAlive fieldMap label nextExpr =
  let props = case stripCodegenWrappers nextExpr of
        NeutralExpr (Lit (LitRecord ps)) -> ps
        NeutralExpr (Update _ ps) -> ps
        _ -> []
      evalProps = Array.mapWithIndex (\i (Prop k v) ->
        let subFree = Array.foldl (\acc (Prop _ sv) -> Set.union acc (freeVariables sv)) Set.empty (Array.drop (i + 1) props)
            vAlive = Set.union curAlive subFree
            fInfo = fromMaybe { key: k, varName: "__trf_missing", ty: Any, initExpr: v } (Map.lookup k fieldMap)
            vRaw = emitExpr renames valueEnums currentMod allZeroArity reuseContext Nothing aritiesMap globalClassFields curBound vAlive false v
            vTy = inferTypeExpr currentMod aritiesMap globalClassFields curBound v
            vCode = boxUnbox renames valueEnums globalClassFields currentMod fInfo.ty vTy vRaw
            tyStr = codegenExprTypeWithValueEnums valueEnums currentMod true fInfo.ty
            tmpName = "__trn_" <> show i
        in { tmpDecl: "let " <> tmpName <> ": " <> tyStr <> " = " <> vCode <> "; ", assignStmt: fInfo.varName <> " = " <> tmpName <> "; " }
      ) props
  in "{ " <> foldMap _.tmpDecl evalProps <> foldMap _.assignStmt evalProps <> "continue " <> label <> "; }"

emitTailRecPure ::
  EmitExprFn ->
  Map.Map String String ->
  ValueEnums ->
  String ->
  Set.Set String ->
  ReuseContext ->
  Map.Map String ExprType ->
  Map.Map String (Array (Tuple String ExprType)) ->
  Map.Map String ExprType ->
  Set.Set String ->
  ExprType ->
  { kind :: PureTailRecKind, callback :: NeutralExpr, seed :: NeutralExpr } ->
  String
emitTailRecPure emitExpr renames valueEnums currentMod allZeroArity reuseContext aritiesMap globalClassFields bound alive appTy { kind, callback, seed } =
  let
    stepPrefix = if currentMod == "Control_Monad_Rec_Class" then "crate::" else "Purs_Control_Monad_Rec_Class::"
    eitherPrefix = if currentMod == "Data_Either" then "crate::" else "Purs_Data_Either::"
    maybePrefix = if currentMod == "Data_Maybe" then "crate::" else "Purs_Data_Maybe::"
    eitherAdt = ADT "Either" [ "Data", "Either", "Either" ] []
    maybeAdt = ADT "Maybe" [ "Data", "Maybe", "Maybe" ] []
  in case extractTailRecCallback currentMod Map.empty aritiesMap globalClassFields bound callback of
    Nothing -> "unimplemented!()"
    Just { trParamName, paramTy, stepBody, preludeLets, innerBound } ->
      let
        label = "'__purust_trp_" <> trParamName
        paramTyStr = codegenExprTypeWithValueEnums valueEnums currentMod true paramTy
        scalarPlan = analyzeScalarTailRecRecord currentMod aritiesMap globalClassFields innerBound trParamName seed stepBody false
        effectiveBody = case scalarPlan of
          Just sp -> sp.rewrittenBody
          Nothing -> stepBody
        outerFree = Set.delete trParamName (freeVariables stepBody)
        seedAlive = Set.union alive outerFree
        preludeNames = map _.name preludeLets
        bodyReuse = if Array.null preludeNames then reuseContext else shadowReuseVars preludeNames reuseContext
        preludeCode =
          let emitPre i accBound = case Array.index preludeLets i of
                Nothing -> ""
                Just pl ->
                  let remFree = Array.foldl (\s p -> Set.union s (freeVariables p.val)) (Set.union (freeVariables seed) outerFree) (Array.drop (i + 1) preludeLets)
                      plAlive = Set.union alive remFree
                      plRaw = emitExpr renames valueEnums currentMod allZeroArity reuseContext Nothing aritiesMap globalClassFields accBound plAlive false pl.val
                  in "    let mut " <> pl.name <> " = " <> plRaw <> ";\n" <> emitPre (i + 1) (Map.insert pl.name pl.ty accBound)
          in emitPre 0 bound
        scalarFieldVars = case scalarPlan of
          Just sp -> Set.fromFoldable (map _.varName sp.fields)
          Nothing -> Set.empty
        seedDecls = case scalarPlan of
          Just sp ->
            String.joinWith "" (Array.mapWithIndex (\i f ->
              let subFree = Array.foldl (\acc nf -> Set.union acc (freeVariables nf.initExpr)) Set.empty (Array.drop (i + 1) sp.fields)
                  fAlive = Set.union seedAlive subFree
                  fRaw = emitExpr renames valueEnums currentMod allZeroArity bodyReuse Nothing aritiesMap globalClassFields innerBound fAlive false f.initExpr
                  fCode = boxUnbox renames valueEnums globalClassFields currentMod f.ty (inferTypeExpr currentMod aritiesMap globalClassFields innerBound f.initExpr) fRaw
                  fTyStr = codegenExprTypeWithValueEnums valueEnums currentMod true f.ty
              in "    let mut " <> f.varName <> ": " <> fTyStr <> " = " <> fCode <> ";\n"
            ) sp.fields)
          Nothing ->
            let seedRaw = emitExpr renames valueEnums currentMod allZeroArity bodyReuse Nothing aritiesMap globalClassFields innerBound seedAlive false seed
                seedCode = boxUnbox renames valueEnums globalClassFields currentMod paramTy (inferTypeExpr currentMod aritiesMap globalClassFields innerBound seed) seedRaw
            in "    let mut " <> trParamName <> ": " <> paramTyStr <> " = " <> seedCode <> ";\n"
        loopBound = case scalarPlan of
          Just sp -> Array.foldl (\b f -> Map.insert f.varName f.ty b) innerBound sp.fields
          Nothing -> Map.insert trParamName paramTy innerBound
        loopAlive = Set.union scalarFieldVars (Set.delete trParamName (Set.union alive outerFree))

        matchStepForDone stepValCode wrapDone =
          "{ let __tr_step = (" <> stepValCode <> ").unwrap_class_shared::<" <> stepPrefix <> "Step>(); match __tr_step.as_ref() { " <>
          stepPrefix <> "Step::Loop(__tr_next) => { " <> trParamName <> " = " <> boxUnbox renames valueEnums globalClassFields currentMod paramTy Any "__tr_next.clone()" <> "; continue " <> label <> "; } " <>
          stepPrefix <> "Step::Done(__tr_done) => break " <> label <> " " <> wrapDone "__tr_done.clone()" <> ", } }"

        emitLoopUpdate curBound curAlive nextExpr = case scalarPlan of
          Just sp -> emitScalarLoopAssign emitExpr renames valueEnums currentMod allZeroArity bodyReuse aritiesMap globalClassFields curBound curAlive sp.fieldMap label nextExpr
          Nothing ->
            let nextRaw = emitExpr renames valueEnums currentMod allZeroArity bodyReuse Nothing aritiesMap globalClassFields curBound curAlive false nextExpr
                nextCode = boxUnbox renames valueEnums globalClassFields currentMod paramTy (inferTypeExpr currentMod aritiesMap globalClassFields curBound nextExpr) nextRaw
            in "{ " <> trParamName <> " = " <> nextCode <> "; continue " <> label <> "; }"

        genPureStep curBound curAlive e = case stripCodegenWrappers e of
          NeutralExpr (Branch branches def) ->
            let bsArr = NonEmptyArray.toArray branches
                parts = Array.mapWithIndex (\i (Pair cond armBody) ->
                  let rest = Array.drop (i + 1) bsArr
                      varsRest = Array.foldl (\acc (Pair c b) -> Set.union acc (Set.union (freeVariables c) (freeVariables b))) (freeVariables def) rest
                      condRaw = emitExpr renames valueEnums currentMod allZeroArity bodyReuse Nothing aritiesMap globalClassFields curBound (Set.union curAlive (Set.union (freeVariables armBody) varsRest)) false cond
                      condCode = boxUnbox renames valueEnums globalClassFields currentMod Boolean (inferTypeExpr currentMod aritiesMap globalClassFields curBound cond) condRaw
                  in "if " <> condCode <> " {\n        " <> genPureStep curBound curAlive armBody <> "\n    }"
                ) bsArr
            in String.joinWith " else " parts <> " else {\n        " <> genPureStep curBound curAlive def <> "\n    }"
          NeutralExpr (Let mbId lvl val body)
            | fromMaybe ("lvl_" <> show (unwrap lvl)) (map (\(Ident n) -> sanitizeIdent n) mbId) /= trParamName ->
                let bName = case mbId of
                      Just (Ident n) -> sanitizeIdent n
                      Nothing -> "lvl_" <> show (unwrap lvl)
                in if localVarName body == Just bName && not (Set.member bName (freeVariables val)) then
                     genPureStep curBound curAlive val
                   else
                     let bodyVars = freeVariables body
                         valCode = emitExpr renames valueEnums currentMod allZeroArity bodyReuse Nothing aritiesMap globalClassFields curBound (Set.union curAlive bodyVars) false val
                         valTy = inferTypeExpr currentMod aritiesMap globalClassFields curBound val
                         deadCode = if Set.member bName bodyVars then "" else "    drop(" <> bName <> ");\n"
                     in "{\n    let mut " <> bName <> " = " <> valCode <> ";\n" <> deadCode <> "    " <> genPureStep (Map.insert bName valTy curBound) curAlive body <> "\n}"
          NeutralExpr (Fail _) -> "unimplemented!()"
          inner -> case kind, inner of
            TailRecEither, NeutralExpr (CtorSaturated _ _ (ProperName "Either") (Ident "Left") [ Tuple _ errExpr ]) ->
              let errRaw = emitExpr renames valueEnums currentMod allZeroArity bodyReuse Nothing aritiesMap globalClassFields curBound curAlive false errExpr
                  errCode = boxUnbox renames valueEnums globalClassFields currentMod Any (inferTypeExpr currentMod aritiesMap globalClassFields curBound errExpr) errRaw
              in "break " <> label <> " std::rc::Rc::new(" <> eitherPrefix <> "Either::Left(" <> errCode <> "));"
            TailRecEither, NeutralExpr (CtorSaturated _ _ (ProperName "Either") (Ident "Right") [ Tuple _ stepVal ]) ->
              case stripCodegenWrappers stepVal of
                NeutralExpr (CtorSaturated _ _ _ (Ident "Loop") [ Tuple _ nextExpr ]) ->
                  emitLoopUpdate curBound curAlive nextExpr
                NeutralExpr (CtorSaturated _ _ _ (Ident "Done") [ Tuple _ doneExpr ]) ->
                  let doneRaw = emitExpr renames valueEnums currentMod allZeroArity bodyReuse Nothing aritiesMap globalClassFields curBound curAlive false doneExpr
                      doneCode = boxUnbox renames valueEnums globalClassFields currentMod Any (inferTypeExpr currentMod aritiesMap globalClassFields curBound doneExpr) doneRaw
                  in "break " <> label <> " std::rc::Rc::new(" <> eitherPrefix <> "Either::Right(" <> doneCode <> "));"
                _ ->
                  let svRaw = emitExpr renames valueEnums currentMod allZeroArity bodyReuse Nothing aritiesMap globalClassFields curBound curAlive false stepVal
                      svCode = boxUnbox renames valueEnums globalClassFields currentMod Any (inferTypeExpr currentMod aritiesMap globalClassFields curBound stepVal) svRaw
                  in matchStepForDone svCode (\d -> "std::rc::Rc::new(" <> eitherPrefix <> "Either::Right(" <> d <> "))")
            TailRecMaybe, NeutralExpr (CtorSaturated _ _ (ProperName "Maybe") (Ident "Nothing") []) ->
              "break " <> label <> " std::rc::Rc::new(" <> maybePrefix <> "Maybe::Nothing);"
            TailRecMaybe, NeutralExpr (CtorSaturated _ _ (ProperName "Maybe") (Ident "Just") [ Tuple _ stepVal ]) ->
              case stripCodegenWrappers stepVal of
                NeutralExpr (CtorSaturated _ _ _ (Ident "Loop") [ Tuple _ nextExpr ]) ->
                  emitLoopUpdate curBound curAlive nextExpr
                NeutralExpr (CtorSaturated _ _ _ (Ident "Done") [ Tuple _ doneExpr ]) ->
                  let doneRaw = emitExpr renames valueEnums currentMod allZeroArity bodyReuse Nothing aritiesMap globalClassFields curBound curAlive false doneExpr
                      doneCode = boxUnbox renames valueEnums globalClassFields currentMod Any (inferTypeExpr currentMod aritiesMap globalClassFields curBound doneExpr) doneRaw
                  in "break " <> label <> " std::rc::Rc::new(" <> maybePrefix <> "Maybe::Just(" <> doneCode <> "));"
                _ ->
                  let svRaw = emitExpr renames valueEnums currentMod allZeroArity bodyReuse Nothing aritiesMap globalClassFields curBound curAlive false stepVal
                      svCode = boxUnbox renames valueEnums globalClassFields currentMod Any (inferTypeExpr currentMod aritiesMap globalClassFields curBound stepVal) svRaw
                  in matchStepForDone svCode (\d -> "std::rc::Rc::new(" <> maybePrefix <> "Maybe::Just(" <> d <> "))")
            TailRecEither, _ ->
              let eRaw = emitExpr renames valueEnums currentMod allZeroArity bodyReuse Nothing aritiesMap globalClassFields curBound curAlive false inner
                  eCode = boxUnbox renames valueEnums globalClassFields currentMod eitherAdt (inferTypeExpr currentMod aritiesMap globalClassFields curBound inner) eRaw
              in "{ let __tr_e: std::rc::Rc<" <> eitherPrefix <> "Either> = " <> eCode <> "; match __tr_e.as_ref() { " <> eitherPrefix <> "Either::Left(__tr_l) => break " <> label <> " std::rc::Rc::new(" <> eitherPrefix <> "Either::Left(__tr_l.clone())), " <> eitherPrefix <> "Either::Right(__tr_r) => " <> matchStepForDone "__tr_r.clone()" (\d -> "std::rc::Rc::new(" <> eitherPrefix <> "Either::Right(" <> d <> "))") <> " } }"
            TailRecMaybe, _ ->
              let mRaw = emitExpr renames valueEnums currentMod allZeroArity bodyReuse Nothing aritiesMap globalClassFields curBound curAlive false inner
                  mCode = boxUnbox renames valueEnums globalClassFields currentMod maybeAdt (inferTypeExpr currentMod aritiesMap globalClassFields curBound inner) mRaw
              in "{ let __tr_m: std::rc::Rc<" <> maybePrefix <> "Maybe> = " <> mCode <> "; match __tr_m.as_ref() { " <> maybePrefix <> "Maybe::Nothing => break " <> label <> " std::rc::Rc::new(" <> maybePrefix <> "Maybe::Nothing), " <> maybePrefix <> "Maybe::Just(__tr_j) => " <> matchStepForDone "__tr_j.clone()" (\d -> "std::rc::Rc::new(" <> maybePrefix <> "Maybe::Just(" <> d <> "))") <> " } }"

        retAdt = case kind of
          TailRecEither -> eitherAdt
          TailRecMaybe -> maybeAdt
        loopCode =
          "{\n" <> preludeCode <> seedDecls <> "    " <>
          label <> ": loop {\n        " <> genPureStep loopBound loopAlive effectiveBody <> "\n    }\n}"
      in boxUnbox renames valueEnums globalClassFields currentMod appTy retAdt loopCode

emitTailRecEffect ::
  EmitExprFn ->
  Map.Map String String ->
  ValueEnums ->
  String ->
  Set.Set String ->
  ReuseContext ->
  Map.Map String ExprType ->
  Map.Map String (Array (Tuple String ExprType)) ->
  Map.Map String ExprType ->
  Set.Set String ->
  Boolean ->
  NeutralExpr ->
  NeutralExpr ->
  String
emitTailRecEffect emitExpr renames valueEnums currentMod allZeroArity reuseContext aritiesMap globalClassFields bound alive inEffectBlock callback seed =
  let
    stepPrefix = if currentMod == "Control_Monad_Rec_Class" then "crate::" else "Purs_Control_Monad_Rec_Class::"
    stripDefer :: NeutralExpr -> NeutralExpr
    stripDefer e@(NeutralExpr syntax) = case syntax of
      EffectDefer inner -> stripDefer inner
      Typed _ inner -> stripDefer inner
      Syn.TypeApp inner _ -> stripDefer inner
      _ -> e
    stripBindDefer :: NeutralExpr -> NeutralExpr
    stripBindDefer e@(NeutralExpr effectSyntax) = case effectSyntax of
      EffectDefer inner -> stripBindDefer inner
      Abs _ inner -> stripBindDefer inner
      UncurriedEffectAbs _ inner -> stripBindDefer inner
      Let ident l v innerBody -> NeutralExpr (Let ident l v (stripBindDefer innerBody))
      LetRec l bindings innerBody -> NeutralExpr (LetRec l bindings (stripBindDefer innerBody))
      Typed ty inner -> NeutralExpr (Typed ty (stripBindDefer inner))
      _ -> e
  in case extractTailRecCallback currentMod reuseContext.directEffFns aritiesMap globalClassFields bound callback of
    Just { trParamName, paramTy, stepBody: rawStepBody, preludeLets, innerBound } ->
      let
        stepBody = expandSmallDirectEffCalls currentMod reuseContext.directEffFns rawStepBody
        label = "'__purust_tr_" <> trParamName
        paramTyStr = codegenExprTypeWithValueEnums valueEnums currentMod true paramTy
        scalarPlan = analyzeScalarTailRecRecord currentMod aritiesMap globalClassFields innerBound trParamName seed stepBody true
        effectiveBody = case scalarPlan of
          Just sp -> sp.rewrittenBody
          Nothing -> stepBody
        outerFree = Set.delete trParamName (freeVariables stepBody)
        seedAlive = Set.union alive outerFree
        preludeNames = map _.name preludeLets
        baseReuse = if Array.null preludeNames then reuseContext else shadowReuseVars preludeNames reuseContext
        preludeCode =
          let emitPre i accBound = case Array.index preludeLets i of
                Nothing -> ""
                Just pl ->
                  let remFree = Array.foldl (\s p -> Set.union s (freeVariables p.val)) (Set.union (freeVariables seed) outerFree) (Array.drop (i + 1) preludeLets)
                      plAlive = Set.union alive remFree
                      plRaw = emitExpr renames valueEnums currentMod allZeroArity reuseContext Nothing aritiesMap globalClassFields accBound plAlive false pl.val
                  in "    let mut " <> pl.name <> " = " <> plRaw <> ";\n" <> emitPre (i + 1) (Map.insert pl.name pl.ty accBound)
          in emitPre 0 bound
        scalarFieldVars = case scalarPlan of
          Just sp -> Set.fromFoldable (map _.varName sp.fields)
          Nothing -> Set.empty
        loopBound = case scalarPlan of
          Just sp -> Array.foldl (\b f -> Map.insert f.varName f.ty b) innerBound sp.fields
          Nothing -> Map.insert trParamName paramTy innerBound
        loopAlive = Set.union scalarFieldVars (Set.delete trParamName (Set.union alive outerFree))

        -- Hoist loop-invariant STRef / Effect.Ref downcasts (`unwrap_cell`) out
        -- of the loop body so every iteration accesses `&PurustSTRef` / `&PurustRef`
        -- directly without cloning `Value::Class` or repeating `dyn Any` downcasts.
        collectLoopRefUses :: NeutralExpr -> { st :: Set String, eff :: Set String, shadowed :: Set String }
        collectLoopRefUses = go
          where
          emptyU = { st: Set.empty, eff: Set.empty, shadowed: Set.empty }
          mergeU a b = { st: Set.union a.st b.st, eff: Set.union a.eff b.eff, shadowed: Set.union a.shadowed b.shadowed }
          nameOf mbId lvl = case mbId of
            Just (Ident n) -> sanitizeIdent n
            Nothing -> "lvl_" <> show (unwrap lvl)
          go e@(NeutralExpr syn) = case syn of
            PrimEffect (EffectRefRead ref) ->
              let base = go ref
              in case localVarName ref of
                Just nm -> base { st = Set.insert nm base.st }
                Nothing -> base
            PrimEffect (EffectRefWrite ref val) ->
              let base = mergeU (go ref) (go val)
              in case localVarName ref of
                Just nm -> base { st = Set.insert nm base.st }
                Nothing -> base
            App fn args ->
              let argsArr = NonEmptyArray.toArray args
                  base = Array.foldl (\acc a -> mergeU acc (go a)) (go fn) argsArr
              in case directCallName currentMod fn, Array.last argsArr >>= localVarName of
                Just nm, Just rVar
                  | nm == "Control_Monad_ST_Internal_read" || nm == "Control_Monad_ST_Internal_write"
                    || nm == "Control_Monad_ST_Internal_modifyImpl" || nm == "Control_Monad_ST_Internal_modify"
                    || nm == "Control_Monad_ST_Internal_modify_" ->
                      base { st = Set.insert rVar base.st }
                  | nm == "Effect_Ref_read" || nm == "Effect_Ref_write"
                    || nm == "Effect_Ref_modifyImpl" || nm == "Effect_Ref_modify"
                    || nm == "Effect_Ref_modify_" ->
                      base { eff = Set.insert rVar base.eff }
                _, _ -> base
            Let mbId lvl v b ->
              let m = mergeU (go v) (go b)
              in m { shadowed = Set.insert (nameOf mbId lvl) m.shadowed }
            EffectBind mbId lvl v b ->
              let m = mergeU (go v) (go b)
              in m { shadowed = Set.insert (nameOf mbId lvl) m.shadowed }
            LetRec _ binds b ->
              let m = Array.foldl (\acc (Tuple (Ident n) v) -> let r = mergeU acc (go v) in r { shadowed = Set.insert (sanitizeIdent n) r.shadowed }) (go b) (NonEmptyArray.toArray binds)
              in m
            _ -> Array.foldl (\acc child -> mergeU acc (go child)) emptyU (exprChildren e)

        refUses = collectLoopRefUses stepBody
        canHoistRef nm =
          nm /= trParamName
            && not (Set.member nm refUses.shadowed)
            && not (Map.member nm baseReuse.hoistedRefs)
            && case Map.lookup nm innerBound of
                 Just ty -> codegenExprTypeWithValueEnums valueEnums currentMod false ty == "crate::UnknownType"
                 Nothing -> false
        stHoistVars = Array.filter (\nm -> canHoistRef nm && not (Set.member nm refUses.eff)) (Array.fromFoldable refUses.st)
        effHoistVars = Array.filter (\nm -> canHoistRef nm && not (Set.member nm refUses.st)) (Array.fromFoldable refUses.eff)
        stPrefix = if currentMod == "Control_Monad_ST_Internal" then "crate::" else "Purs_Control_Monad_ST_Internal::"
        effRefPrefix = if currentMod == "Effect_Ref" then "crate::" else "Purs_Effect_Ref::"
        newHoistedEntries =
          map (\nm -> Tuple nm { cellVar: "__purust_cell_" <> nm, isST: true }) stHoistVars
          <> map (\nm -> Tuple nm { cellVar: "__purust_cell_" <> nm, isST: false }) effHoistVars
        loopReuseContext = baseReuse { hoistedRefs = Map.union (Map.fromFoldable newHoistedEntries) baseReuse.hoistedRefs }
        hoistDecls =
          String.joinWith "" (map (\nm -> "    let __purust_cell_" <> nm <> " = " <> stPrefix <> "Control_Monad_ST_Internal_unwrap_cell(&" <> nm <> ");\n") stHoistVars)
          <> String.joinWith "" (map (\nm -> "    let __purust_cell_" <> nm <> " = " <> effRefPrefix <> "Effect_Ref_unwrap_cell(&" <> nm <> ");\n") effHoistVars)

        matchStepExpr :: String -> String
        matchStepExpr stepBoxed =
          "{\n            let __tr_val = " <> stepBoxed <> ";\n" <>
          "            if purust_core::fast_exn::has_pending() { break " <> label <> " purust_core::Value::Unit; }\n" <>
          "            let __tr_step = __tr_val.unwrap_class_shared::<" <> stepPrefix <> "Step>();\n" <>
          "            match __tr_step.as_ref() {\n" <>
          "                " <> stepPrefix <> "Step::Loop(__tr_next) => { " <> trParamName <> " = " <> boxUnbox renames valueEnums globalClassFields currentMod paramTy Any "__tr_next.clone()" <> "; continue " <> label <> "; }\n" <>
          "                " <> stepPrefix <> "Step::Done(__tr_done) => break " <> label <> " __tr_done.clone(),\n" <>
          "            }\n        }"

        genStepBody :: Maybe { rangeLabel :: String, doneVar :: String, inBoundsPeek :: Maybe { arrVar :: String, idxExpr :: String } } -> ReuseContext -> Map.Map String ExprType -> Set.Set String -> NeutralExpr -> String
        genStepBody mbRange curReuse curBound curAlive stepExpr = case stripDefer stepExpr of
          NeutralExpr (EffectPure stepVal) -> case stripCodegenWrappers stepVal of
            NeutralExpr (CtorSaturated _ _ _ (Ident "Loop") [ Tuple _ nextExpr ]) ->
              case mbRange of
                Just r -> "continue " <> r.rangeLabel <> ";"
                Nothing -> case scalarPlan of
                  Just sp -> emitScalarLoopAssign emitExpr renames valueEnums currentMod allZeroArity curReuse aritiesMap globalClassFields curBound curAlive sp.fieldMap label nextExpr
                  Nothing ->
                    let nextRaw = emitExpr renames valueEnums currentMod allZeroArity curReuse Nothing aritiesMap globalClassFields curBound curAlive false nextExpr
                        nextTy = inferTypeExpr currentMod aritiesMap globalClassFields curBound nextExpr
                        nextCode = boxUnbox renames valueEnums globalClassFields currentMod paramTy nextTy nextRaw
                    in "{ " <> trParamName <> " = " <> nextCode <> "; continue " <> label <> "; }"
            NeutralExpr (CtorSaturated _ _ _ (Ident "Done") [ Tuple _ doneExpr ]) ->
              let doneRaw = emitExpr renames valueEnums currentMod allZeroArity curReuse Nothing aritiesMap globalClassFields curBound curAlive false doneExpr
                  doneTy = inferTypeExpr currentMod aritiesMap globalClassFields curBound doneExpr
                  doneCode = boxUnbox renames valueEnums globalClassFields currentMod Any doneTy doneRaw
              in case mbRange of
                Just r -> "{ " <> r.doneVar <> " = std::option::Option::Some(" <> doneCode <> "); break " <> r.rangeLabel <> "; }"
                Nothing -> "break " <> label <> " " <> doneCode <> ";"
            _ ->
              let svRaw = emitExpr renames valueEnums currentMod allZeroArity curReuse Nothing aritiesMap globalClassFields curBound curAlive false stepVal
                  svTy = inferTypeExpr currentMod aritiesMap globalClassFields curBound stepVal
                  svBoxed = boxUnbox renames valueEnums globalClassFields currentMod Any svTy svRaw
              in matchStepExpr svBoxed
          NeutralExpr (EffectBind mbId lvl val cont) ->
            let bName = case mbId of
                  Just (Ident n) -> sanitizeIdent n
                  Nothing -> "lvl_" <> show (unwrap lvl)
                realVal = stripBindDefer val
                fusedTry = do
                  actionRaw <- extractTryImplCall currentMod realVal
                  let rightVar = "__purust_try_r_" <> bName
                      leftVar = "__purust_try_l_" <> bName
                  branches <- extractFusedTryBranch bName rightVar leftVar cont
                  pure { action: stripEffectLambda actionRaw, rightVar, leftVar, branches }
                fusedPeek = do
                  peekCall <- extractPeekImplCall currentMod realVal
                  let fieldVar = "__purust_peek_" <> bName
                  branches <- extractFusedPeekBranch bName fieldVar cont
                  pure { peekCall, fieldVar, branches }
                fusedPeekLet = do
                  peekCall <- extractPeekImplCall currentMod realVal
                  let fieldVar = "__purust_peek_" <> bName
                  pl <- extractFusedPeekLet bName fieldVar cont
                  guard (pl.letName /= trParamName && not (isEffectNode pl.justVal) && not (isEffectNode pl.nothingVal))
                  pure { peekCall, fieldVar, pl }
            in case fusedTry, fusedPeek, fusedPeekLet of
              Just { action, rightVar, leftVar, branches }, _, _ ->
                let
                  exnPrefix = if currentMod == "Effect_Exception" then "crate::" else "Purs_Effect_Exception::"
                  rightVars = freeVariables branches.rightArm
                  leftVars = freeVariables branches.leftArm
                  rReuse = shadowReuseVars [ rightVar ] curReuse
                  lReuse = shadowReuseVars [ leftVar ] curReuse
                in if not (mayThrowInTryWith curReuse currentMod action) then
                  let
                    aliveForAct = Set.union curAlive rightVars
                    mbActScalar =
                      if Set.member rightVar rightVars then
                        inferEffectScalarLeafTyWith valueEnums currentMod curReuse aritiesMap globalClassFields curBound action
                      else Nothing
                  in case mbActScalar of
                    Just sTy ->
                      let actCode = emitExpr renames valueEnums currentMod allZeroArity (curReuse { targetUnboxedEffScalar = Just sTy, targetUnboxedRet = Nothing }) Nothing aritiesMap globalClassFields curBound aliveForAct true action
                          sTyStr = codegenExprTypeWithValueEnums valueEnums currentMod true sTy
                      in "{\n    let mut " <> rightVar <> ": " <> sTyStr <> " = " <> actCode <> ";\n    " <> genStepBody mbRange rReuse (Map.insert rightVar sTy curBound) curAlive branches.rightArm <> "\n}"
                    Nothing ->
                      let actExecInline = executesInEffectBlockWith curReuse currentMod action
                          rawAct =
                            if actExecInline then
                              emitExpr renames valueEnums currentMod allZeroArity curReuse Nothing aritiesMap globalClassFields curBound aliveForAct true action
                            else
                              boxUnbox renames valueEnums globalClassFields currentMod Any (inferTypeExpr currentMod aritiesMap globalClassFields curBound action)
                                (emitExpr renames valueEnums currentMod allZeroArity curReuse Nothing aritiesMap globalClassFields curBound aliveForAct false action)
                          actCode = if actExecInline then rawAct else evalEffectCode rawAct
                          bindAct = if Set.member rightVar rightVars then "    let mut " <> rightVar <> ": crate::UnknownType = " <> actCode <> ";\n" else "    drop(" <> actCode <> ");\n"
                      in "{\n" <> bindAct <> "    " <> genStepBody mbRange rReuse (Map.insert rightVar Any curBound) curAlive branches.rightArm <> "\n}"
                else
                  let
                    aliveForAct = Set.union curAlive (Set.union rightVars leftVars)
                    actExecInline = executesInEffectBlockWith curReuse currentMod action
                    rawAct =
                      if actExecInline then
                        emitExpr renames valueEnums currentMod allZeroArity curReuse Nothing aritiesMap globalClassFields curBound aliveForAct true action
                      else
                        boxUnbox renames valueEnums globalClassFields currentMod Any (inferTypeExpr currentMod aritiesMap globalClassFields curBound action)
                          (emitExpr renames valueEnums currentMod allZeroArity curReuse Nothing aritiesMap globalClassFields curBound aliveForAct false action)
                    actCode = if actExecInline then rawAct else evalEffectCode rawAct
                    rPat = if Set.member rightVar rightVars then "mut " <> rightVar else "_"
                    lPat = if Set.member leftVar leftVars then "mut " <> leftVar else "_"
                  in "match " <> exnPrefix <> "purust_exception_try_fast(|| { " <> actCode <> " }) {\n    std::result::Result::Ok(" <> rPat <> ") => {\n        " <> genStepBody mbRange rReuse (Map.insert rightVar Any curBound) curAlive branches.rightArm <> "\n    }\n    std::result::Result::Err(" <> lPat <> ") => {\n        " <> genStepBody mbRange lReuse (Map.insert leftVar Any curBound) curAlive branches.leftArm <> "\n    }\n}"
              Nothing, Just { peekCall, fieldVar, branches }, _ ->
                let
                  arrPrefix = if currentMod == "Data_Array_ST" then "crate::" else "Purs_Data_Array_ST::"
                  branchVars = Set.union (freeVariables branches.justArm) (freeVariables branches.nothingArm)
                  aliveForIdx = Set.union curAlive (Set.union (freeVariables peekCall.arr) branchVars)
                  idxRaw = emitExpr renames valueEnums currentMod allZeroArity curReuse Nothing aritiesMap globalClassFields curBound aliveForIdx false peekCall.idx
                  idxCode = boxUnbox renames valueEnums globalClassFields currentMod Int (inferTypeExpr currentMod aritiesMap globalClassFields curBound peekCall.idx) idxRaw
                  arrRefCode = case localVarName peekCall.arr of
                    Just arrVar -> "&" <> arrVar
                    Nothing ->
                      let arrRaw = emitExpr renames valueEnums currentMod allZeroArity curReuse Nothing aritiesMap globalClassFields curBound (Set.union curAlive branchVars) false peekCall.arr
                      in "&(" <> boxUnbox renames valueEnums globalClassFields currentMod Any (inferTypeExpr currentMod aritiesMap globalClassFields curBound peekCall.arr) arrRaw <> ")"
                  justBound = Map.insert fieldVar Any curBound
                in case localVarName peekCall.arr >>= \nm -> map (Tuple nm) (Map.lookup nm curReuse.intSTArrVars) of
                  Just (Tuple arrNm stInfo) ->
                    case mbRange >>= _.inBoundsPeek of
                      Just ib | ib.arrVar == arrNm && stInfo.elemKind == STArrInt && localVarName peekCall.idx == Just trParamName ->
                        "{\n        let mut " <> fieldVar <> ": i64 = " <> stInfo.vecVar <> "[" <> ib.idxExpr <> "] as i64;\n        " <>
                        genStepBody mbRange curReuse (Map.insert fieldVar Int curBound) curAlive branches.justArm <> "\n    }"
                      _ ->
                        "if let std::option::Option::Some(mut " <> fieldVar <> ") = " <> stArrGetOpt stInfo idxCode <> " {\n        " <>
                        genStepBody mbRange curReuse (Map.insert fieldVar (stArrElemType stInfo.elemKind) curBound) curAlive branches.justArm <> "\n    } else {\n        " <>
                        genStepBody mbRange curReuse curBound curAlive branches.nothingArm <> "\n    }"
                  Nothing ->
                    "if let std::option::Option::Some(mut " <> fieldVar <> ") = " <> arrPrefix <> "Data_Array_ST_peek_now(" <> idxCode <> ", " <> arrRefCode <> ") {\n        " <>
                    genStepBody mbRange curReuse justBound curAlive branches.justArm <> "\n    } else {\n        " <>
                    genStepBody mbRange curReuse curBound curAlive branches.nothingArm <> "\n    }"
              Nothing, Nothing, Just { peekCall, fieldVar, pl } ->
                let
                  arrPrefix = if currentMod == "Data_Array_ST" then "crate::" else "Purs_Data_Array_ST::"
                  restVars = freeVariables pl.rest
                  branchVars = Set.union (freeVariables pl.justVal) (Set.union (freeVariables pl.nothingVal) restVars)
                  aliveForIdx = Set.union curAlive (Set.union (freeVariables peekCall.arr) branchVars)
                  idxRaw = emitExpr renames valueEnums currentMod allZeroArity curReuse Nothing aritiesMap globalClassFields curBound aliveForIdx false peekCall.idx
                  idxCode = boxUnbox renames valueEnums globalClassFields currentMod Int (inferTypeExpr currentMod aritiesMap globalClassFields curBound peekCall.idx) idxRaw
                  arrRefCode = case localVarName peekCall.arr of
                    Just arrVar -> "&" <> arrVar
                    Nothing ->
                      let arrRaw = emitExpr renames valueEnums currentMod allZeroArity curReuse Nothing aritiesMap globalClassFields curBound (Set.union curAlive branchVars) false peekCall.arr
                      in "&(" <> boxUnbox renames valueEnums globalClassFields currentMod Any (inferTypeExpr currentMod aritiesMap globalClassFields curBound peekCall.arr) arrRaw <> ")"
                  mbStInfo = localVarName peekCall.arr >>= \nm -> Map.lookup nm curReuse.intSTArrVars
                  fieldTy = case mbStInfo of
                    Just stInfo -> stArrElemType stInfo.elemKind
                    Nothing -> Any
                  justBound = Map.insert fieldVar fieldTy curBound
                  jTy = inferTypeExpr currentMod aritiesMap globalClassFields justBound pl.justVal
                  nTy = inferTypeExpr currentMod aritiesMap globalClassFields curBound pl.nothingVal
                  isSimpleValTy t = case unwrapType t of
                    Int -> true
                    Number -> true
                    Boolean -> true
                    Char -> true
                    String -> true
                    _ -> isJust (closedRecordStruct renames curReuse.knownRecordShapes t)
                  letTy =
                    if unwrapType jTy == Any && isSimpleValTy nTy then nTy
                    else if unwrapType nTy == Any && isSimpleValTy jTy then jTy
                    else if codegenExprTypeWithValueEnums valueEnums currentMod true jTy == codegenExprTypeWithValueEnums valueEnums currentMod true nTy then jTy
                    else Any
                  letTyStr = codegenExprTypeWithValueEnums valueEnums currentMod true letTy
                  armAlive = Set.union curAlive restVars
                  justRaw = emitExpr renames valueEnums currentMod allZeroArity curReuse Nothing aritiesMap globalClassFields justBound armAlive false pl.justVal
                  justCode = boxUnbox renames valueEnums globalClassFields currentMod letTy jTy justRaw
                  nothingRaw = emitExpr renames valueEnums currentMod allZeroArity curReuse Nothing aritiesMap globalClassFields curBound armAlive false pl.nothingVal
                  nothingCode = boxUnbox renames valueEnums globalClassFields currentMod letTy nTy nothingRaw
                  mbPeekRecStruct =
                    if localVarName pl.justVal == Just fieldVar then map _.structName (closedRecordStruct renames curReuse.knownRecordShapes letTy)
                    else Nothing
                  peekOptExpr = case mbStInfo of
                    Just stInfo -> stArrGetOptTyped mbPeekRecStruct stInfo idxCode
                    Nothing -> arrPrefix <> "Data_Array_ST_peek_now(" <> idxCode <> ", " <> arrRefCode <> ")"
                  nextReuse = shadowReuseVars [ pl.letName ] curReuse
                  nextBound = Map.insert pl.letName letTy curBound
                  deadCode = if Set.member pl.letName restVars then "" else "    drop(" <> pl.letName <> ");\n"
                in "{\n    let mut " <> pl.letName <> ": " <> letTyStr <> " = if let std::option::Option::Some(mut " <> fieldVar <> ") = " <> peekOptExpr <> " {\n        " <> justCode <> "\n    } else {\n        " <> nothingCode <> "\n    };\n" <> deadCode <> "    " <> genStepBody mbRange nextReuse nextBound curAlive pl.rest <> "\n}"
              Nothing, Nothing, Nothing ->
                let
                  valExecutesInline = executesInEffectBlockWith curReuse currentMod realVal
                  aliveForVal = Set.union curAlive (freeVariables cont)
                  contVars = freeVariables cont
                  mbIntReadVar = matchIntRefRead currentMod curReuse realVal
                  valTy = inferTypeExpr currentMod aritiesMap globalClassFields curBound val
                  boundTy = case mbIntReadVar of
                    Just _ -> Int
                    Nothing -> case unwrapType valTy of
                      ADT _ _ [t] -> t
                      _ -> Any
                  mbUnboxedSTRecEff =
                    if Set.member bName contVars
                      && isNothing mbIntReadVar
                      && not (maySetFastExnWith curReuse currentMod realVal)
                    then case matchActiveSTWorkerCall currentMod curReuse realVal of
                      Just (STRetRecord fs) -> Just (UnboxedRecord fs)
                      _ -> Nothing
                    else Nothing
                  mbUnboxedScalarEff =
                    if Set.member bName contVars
                      && isNothing mbIntReadVar
                      && isNothing mbUnboxedSTRecEff
                      && not (maySetFastExnWith curReuse currentMod realVal)
                    then case inferEffectScalarLeafTyWith valueEnums currentMod curReuse aritiesMap globalClassFields curBound realVal of
                      Just sTy | unwrapType boundTy == Any || unwrapType boundTy == sTy -> Just sTy
                      _ -> Nothing
                    else Nothing
                  nextBound = Map.insert bName (fromMaybe boundTy mbUnboxedScalarEff) curBound
                  exnBreak = case mbRange of
                    Just r -> "{ " <> r.doneVar <> " = std::option::Option::Some(purust_core::Value::Unit); break " <> r.rangeLabel <> "; }"
                    Nothing -> "break " <> label <> " purust_core::Value::Unit;"
                  bindStmt =
                    if maySetFastExnWith curReuse currentMod realVal then
                      let rawValCode =
                            if valExecutesInline then
                              emitExpr renames valueEnums currentMod allZeroArity curReuse Nothing aritiesMap globalClassFields curBound aliveForVal true realVal
                            else
                              boxUnbox renames valueEnums globalClassFields currentMod Any (inferTypeExpr currentMod aritiesMap globalClassFields curBound realVal)
                                (emitExpr renames valueEnums currentMod allZeroArity curReuse Nothing aritiesMap globalClassFields curBound aliveForVal true realVal)
                          valCode = if valExecutesInline then rawValCode else evalEffectCode rawValCode
                      in if Set.member bName contVars
                           then "    let __purust_eff_val = " <> valCode <> ";\n    if purust_core::fast_exn::has_pending() { " <> exnBreak <> " }\n    let mut " <> bName <> " = " <> boxUnbox renames valueEnums globalClassFields currentMod boundTy Any "__purust_eff_val" <> ";\n"
                           else "    drop(" <> valCode <> ");\n    if purust_core::fast_exn::has_pending() { " <> exnBreak <> " }\n"
                    else
                      if Set.member bName contVars then
                        case mbIntReadVar, mbUnboxedSTRecEff, mbUnboxedScalarEff of
                          Just rv, _, _ -> "    let mut " <> bName <> ": i64 = " <> rv <> ";\n"
                          Nothing, Just uk, _ ->
                            let uValCode = emitExpr renames valueEnums currentMod allZeroArity (curReuse { targetUnboxedRet = Just uk, targetUnboxedEffScalar = Nothing }) Nothing aritiesMap globalClassFields curBound aliveForVal true realVal
                            in "    let mut " <> bName <> ": " <> unboxedRetRustType valueEnums currentMod uk <> " = " <> uValCode <> ";\n"
                          Nothing, Nothing, Just sTy ->
                            let sValCode = emitExpr renames valueEnums currentMod allZeroArity (curReuse { targetUnboxedEffScalar = Just sTy, targetUnboxedRet = Nothing }) Nothing aritiesMap globalClassFields curBound aliveForVal true realVal
                                sTyStr = codegenExprTypeWithValueEnums valueEnums currentMod true sTy
                            in "    let mut " <> bName <> ": " <> sTyStr <> " = " <> sValCode <> ";\n"
                          Nothing, Nothing, Nothing ->
                            let rawValCode =
                                  if valExecutesInline then
                                    emitExpr renames valueEnums currentMod allZeroArity curReuse Nothing aritiesMap globalClassFields curBound aliveForVal true realVal
                                  else
                                    boxUnbox renames valueEnums globalClassFields currentMod Any (inferTypeExpr currentMod aritiesMap globalClassFields curBound realVal)
                                      (emitExpr renames valueEnums currentMod allZeroArity curReuse Nothing aritiesMap globalClassFields curBound aliveForVal true realVal)
                                valCode = if valExecutesInline then rawValCode else evalEffectCode rawValCode
                            in "    let mut " <> bName <> " = " <> boxUnbox renames valueEnums globalClassFields currentMod boundTy Any valCode <> ";\n"
                      else
                        case emitDiscardedIntCellEffect emitExpr renames valueEnums currentMod allZeroArity curReuse aritiesMap globalClassFields curBound aliveForVal realVal of
                          Just stmt -> "    " <> stmt <> ";\n"
                          Nothing ->
                            case inferEffectScalarLeafTyWith valueEnums currentMod curReuse aritiesMap globalClassFields curBound realVal of
                              Just sTy ->
                                let sValCode = emitExpr renames valueEnums currentMod allZeroArity (curReuse { targetUnboxedEffScalar = Just sTy, targetUnboxedRet = Nothing }) Nothing aritiesMap globalClassFields curBound aliveForVal true realVal
                                in "    let _ = " <> sValCode <> ";\n"
                              Nothing ->
                                let rawValCode =
                                      if valExecutesInline then
                                        emitExpr renames valueEnums currentMod allZeroArity curReuse Nothing aritiesMap globalClassFields curBound aliveForVal true realVal
                                      else
                                        boxUnbox renames valueEnums globalClassFields currentMod Any (inferTypeExpr currentMod aritiesMap globalClassFields curBound realVal)
                                          (emitExpr renames valueEnums currentMod allZeroArity curReuse Nothing aritiesMap globalClassFields curBound aliveForVal true realVal)
                                    valCode = if valExecutesInline then rawValCode else evalEffectCode rawValCode
                                in "    drop(" <> valCode <> ");\n"
                  baseNextReuse = shadowReuseVars [ bName ] curReuse
                  nextReuse = case mbUnboxedSTRecEff of
                    Just uk -> baseNextReuse { unboxedVars = Map.insert bName uk baseNextReuse.unboxedVars }
                    Nothing -> baseNextReuse
                in "{\n" <> bindStmt <> "    " <> genStepBody mbRange nextReuse nextBound curAlive cont <> "\n}"
          NeutralExpr (Branch branches def) ->
            let branchesArr = NonEmptyArray.toArray branches
                mbAdtSwitch = detectBoxedAdtSwitch valueEnums currentMod curReuse aritiesMap globalClassFields curBound branchesArr def
                effReuse = case mbAdtSwitch of
                  Just sw -> sw.nextReuse
                  Nothing -> curReuse
                branchStrs = Array.mapWithIndex (\i (Pair cond armBody) ->
                  let rest = Array.drop (i + 1) branchesArr
                      varsRest = Array.foldl (\acc (Pair c b) -> Set.union acc (Set.union (freeVariables c) (freeVariables b))) (freeVariables def) rest
                      aliveCond = Set.union curAlive (Set.union (freeVariables armBody) varsRest)
                      condRaw = emitExpr renames valueEnums currentMod allZeroArity effReuse Nothing aritiesMap globalClassFields curBound aliveCond false cond
                      condTy = inferTypeExpr currentMod aritiesMap globalClassFields curBound cond
                      condCode = boxUnbox renames valueEnums globalClassFields currentMod Boolean condTy condRaw
                  in "if " <> condCode <> " {\n        " <> genStepBody mbRange effReuse curBound curAlive armBody <> "\n    }"
                ) branchesArr
                chainCode = String.joinWith " else " branchStrs <> " else {\n        " <> genStepBody mbRange effReuse curBound curAlive def <> "\n    }"
            in case mbAdtSwitch of
              Just sw -> "{\n    " <> sw.bindStmt <> chainCode <> "\n}"
              Nothing -> chainCode
          NeutralExpr (Let mbId lvl val body)
            | fromMaybe ("lvl_" <> show (unwrap lvl)) (map (\(Ident n) -> sanitizeIdent n) mbId) /= trParamName ->
                let bName = case mbId of
                      Just (Ident n) -> sanitizeIdent n
                      Nothing -> "lvl_" <> show (unwrap lvl)
                in case stripDefer body of
                  NeutralExpr (EffectPure inner)
                    | localVarName inner == Just bName && not (Set.member bName (freeVariables val)) ->
                        genStepBody mbRange curReuse curBound curAlive (NeutralExpr (EffectPure val))
                  _ -> case inlineEffectLetWith curReuse currentMod bName val body of
                    Just inlinedEff -> genStepBody mbRange curReuse curBound curAlive inlinedEff
                    Nothing ->
                      let bodyVars = freeVariables body
                          aliveForVal = Set.union curAlive bodyVars
                          valTy = inferTypeExpr currentMod aritiesMap globalClassFields curBound val
                          nextBound = Map.insert bName valTy curBound
                          deadCode = if Set.member bName bodyVars then "" else "    drop(" <> bName <> ");\n"
                          baseNextReuse = shadowReuseVars [ bName ] curReuse
                          mbUnboxedVal = if varUsesTagOrField bName body
                            then detectUnboxedLetKind valueEnums currentMod curReuse aritiesMap globalClassFields curBound val
                            else Nothing
                          mbBorrowedRefJust =
                            if Set.member bName bodyVars && onlyBorrowedRefPropUses bName body then
                              case stripCodegenWrappers val of
                                NeutralExpr (Accessor optBase (GetCtorField _ _ (ProperName "Maybe") (Ident "Just") _ 0))
                                  | Just optNm <- localVarName optBase
                                  , Map.lookup optNm curReuse.unboxedVars == Just UnboxedMaybeRef ->
                                      Just optNm
                                _ -> Nothing
                            else Nothing
                      in case mbUnboxedVal, mbBorrowedRefJust of
                        Just uk, _ ->
                          let Tuple optPre optValCode = case uk, matchFusedOptCall currentMod val of
                                UnboxedMaybe Int, Just (OptArrayIndex arrExpr idxExpr)
                                  | Just arrNm <- localVarName arrExpr
                                  , Just sv <- Map.lookup arrNm curReuse.intArraySliceVars ->
                                      let idxRaw = emitExpr renames valueEnums currentMod allZeroArity curReuse Nothing aritiesMap globalClassFields curBound aliveForVal false idxExpr
                                          idxCode = boxUnbox renames valueEnums globalClassFields currentMod Int (inferTypeExpr currentMod aritiesMap globalClassFields curBound idxExpr) idxRaw
                                          getSfx = if Set.member arrNm curReuse.int32SliceVars then ".copied().map(|__x| __x as i64)" else ".copied()"
                                      in Tuple "" ("{ let __ia_i: i64 = " <> idxCode <> "; if __ia_i >= 0 { " <> sv <> ".get(__ia_i as usize)" <> getSfx <> " } else { std::option::Option::None } }")
                                UnboxedMaybe Number, Just (OptArrayIndex arrExpr idxExpr)
                                  | Just arrNm <- localVarName arrExpr
                                  , Just sv <- Map.lookup arrNm curReuse.numArraySliceVars ->
                                      let idxRaw = emitExpr renames valueEnums currentMod allZeroArity curReuse Nothing aritiesMap globalClassFields curBound aliveForVal false idxExpr
                                          idxCode = boxUnbox renames valueEnums globalClassFields currentMod Int (inferTypeExpr currentMod aritiesMap globalClassFields curBound idxExpr) idxRaw
                                      in Tuple "" ("{ let __na_i: i64 = " <> idxCode <> "; if __na_i >= 0 { " <> sv <> ".get(__na_i as usize).copied() } else { std::option::Option::None } }")
                                UnboxedMaybeRef, Just (OptArrayIndex arrExpr idxExpr)
                                  | Just arrNm <- localVarName arrExpr
                                  , Just sv <- Map.lookup arrNm curReuse.boxedArraySliceVars ->
                                      let idxRaw = emitExpr renames valueEnums currentMod allZeroArity curReuse Nothing aritiesMap globalClassFields curBound aliveForVal false idxExpr
                                          idxCode = boxUnbox renames valueEnums globalClassFields currentMod Int (inferTypeExpr currentMod aritiesMap globalClassFields curBound idxExpr) idxRaw
                                      in Tuple "" ("{ let __ba_i: i64 = " <> idxCode <> "; if __ba_i >= 0 { " <> sv <> ".get(__ba_i as usize) } else { std::option::Option::None } }")
                                UnboxedMaybeAdtRef _, Just (OptArrayIndex arrExpr idxExpr)
                                  | Just arrNm <- localVarName arrExpr
                                  , Just ai <- Map.lookup arrNm curReuse.adtArraySliceVars ->
                                      let idxRaw = emitExpr renames valueEnums currentMod allZeroArity curReuse Nothing aritiesMap globalClassFields curBound aliveForVal false idxExpr
                                          idxCode = boxUnbox renames valueEnums globalClassFields currentMod Int (inferTypeExpr currentMod aritiesMap globalClassFields curBound idxExpr) idxRaw
                                          getExpr = if ai.isScalarAdt then ai.sliceVar <> ".get(__ba_i as usize)" else ai.sliceVar <> ".get(__ba_i as usize).copied()"
                                      in Tuple "" ("{ let __ba_i: i64 = " <> idxCode <> "; if __ba_i >= 0 { " <> getExpr <> " } else { std::option::Option::None } }")
                                UnboxedMaybe _, Just optCall ->
                                  emitFusedOptExpr emitExpr renames valueEnums currentMod allZeroArity curReuse Nothing aritiesMap globalClassFields curBound aliveForVal optCall
                                _, _ ->
                                  Tuple "" (emitExpr renames valueEnums currentMod allZeroArity (curReuse { targetUnboxedRet = Just uk }) Nothing aritiesMap globalClassFields curBound aliveForVal false val)
                          in "{\n    " <> optPre <> "let mut " <> bName <> ": " <> unboxedRetRustType valueEnums currentMod uk <> " = " <> optValCode <> ";\n" <> deadCode <> "    " <> genStepBody mbRange (baseNextReuse { unboxedVars = Map.insert bName uk baseNextReuse.unboxedVars }) nextBound curAlive body <> "\n}"
                        Nothing, Just optNm ->
                          "{\n    let " <> bName <> ": &crate::UnknownType = match " <> optNm <> " { std::option::Option::Some(__uf) => __uf, _ => unreachable!() };\n    " <> genStepBody mbRange (baseNextReuse { borrowedRefValVars = Set.insert bName baseNextReuse.borrowedRefValVars }) nextBound curAlive body <> "\n}"
                        Nothing, Nothing ->
                          let valCode = emitExpr renames valueEnums currentMod allZeroArity curReuse Nothing aritiesMap globalClassFields curBound aliveForVal false val
                          in "{\n    let mut " <> bName <> " = " <> valCode <> ";\n" <> deadCode <> "    " <> genStepBody mbRange baseNextReuse nextBound curAlive body <> "\n}"
          NeutralExpr (Fail _) -> "unimplemented!()"
          other ->
            let ran =
                  if executesInEffectBlockWith curReuse currentMod other then
                    emitExpr renames valueEnums currentMod allZeroArity curReuse Nothing aritiesMap globalClassFields curBound curAlive true other
                  else
                    evalEffectCode (boxUnbox renames valueEnums globalClassFields currentMod Any (inferTypeExpr currentMod aritiesMap globalClassFields curBound other)
                      (emitExpr renames valueEnums currentMod allZeroArity curReuse Nothing aritiesMap globalClassFields curBound curAlive false other))
            in matchStepExpr ran

        -- Detect a monotonic `+1` upper-bounded `tailRecM` loop on a single `Int`
        -- counter so we can run a guarded non-wrapping `i32` range loop (allowing
        -- LLVM SCEV trip-count analysis, vectorization, and `Vec::try_reserve`).
        monotonicRangeSpec =
          let
            isParamPlusOne e = case stripCodegenWrappers e of
              NeutralExpr (PrimOp (Op2 (OpIntNum OpAdd) a b)) ->
                (localVarName a == Just trParamName && isLitIntOne b)
                  || (localVarName b == Just trParamName && isLitIntOne a)
              _ -> false
            isLitIntOne e = case stripCodegenWrappers e of
              NeutralExpr (Lit (LitInt 1)) -> true
              _ -> false
            isPureBound e =
              not (Set.member trParamName (freeVariables e))
                && not (isEffectNode e)
                && case stripCodegenWrappers e of
                  NeutralExpr (Local _ _) -> true
                  NeutralExpr (Lit (LitInt _)) -> true
                  NeutralExpr (Accessor a (GetProp _)) -> isJust (localVarName a)
                  _ -> false
            allDoneOnly e = case stripDefer e of
              NeutralExpr (EffectPure sv) -> case stripCodegenWrappers sv of
                NeutralExpr (CtorSaturated _ _ _ (Ident "Done") [ _ ]) -> true
                _ -> false
              NeutralExpr (EffectBind mbId lvl _ cont) ->
                let bn = fromMaybe ("lvl_" <> show (unwrap lvl)) (map (\(Ident n) -> sanitizeIdent n) mbId)
                in bn /= trParamName && allDoneOnly cont
              NeutralExpr (Branch bs d) ->
                Array.all (\(Pair _ b) -> allDoneOnly b) (NonEmptyArray.toArray bs) && allDoneOnly d
              NeutralExpr (Let mbId lvl _ b) ->
                let bn = fromMaybe ("lvl_" <> show (unwrap lvl)) (map (\(Ident n) -> sanitizeIdent n) mbId)
                in bn /= trParamName && allDoneOnly b
              NeutralExpr (Fail _) -> true
              _ -> false
            allStepPlusOneOrDone e = case stripDefer e of
              NeutralExpr (EffectPure sv) -> case stripCodegenWrappers sv of
                NeutralExpr (CtorSaturated _ _ _ (Ident "Loop") [ Tuple _ nx ]) -> isParamPlusOne nx
                NeutralExpr (CtorSaturated _ _ _ (Ident "Done") [ _ ]) -> true
                _ -> false
              NeutralExpr (EffectBind mbId lvl _ cont) ->
                let bn = fromMaybe ("lvl_" <> show (unwrap lvl)) (map (\(Ident n) -> sanitizeIdent n) mbId)
                in bn /= trParamName && allStepPlusOneOrDone cont
              NeutralExpr (Branch bs d) ->
                Array.all (\(Pair _ b) -> allStepPlusOneOrDone b) (NonEmptyArray.toArray bs) && allStepPlusOneOrDone d
              NeutralExpr (Let mbId lvl _ b) ->
                let bn = fromMaybe ("lvl_" <> show (unwrap lvl)) (map (\(Ident n) -> sanitizeIdent n) mbId)
                in bn /= trParamName && allStepPlusOneOrDone b
              NeutralExpr (Fail _) -> true
              _ -> false
            collectUncondPushes e = case stripDefer e of
              NeutralExpr (EffectPure sv) -> case stripCodegenWrappers sv of
                NeutralExpr (CtorSaturated _ _ _ (Ident "Loop") [ Tuple _ nx ]) | isParamPlusOne nx -> Just []
                _ -> Nothing
              NeutralExpr (EffectBind mbId lvl val cont) ->
                let bn = fromMaybe ("lvl_" <> show (unwrap lvl)) (map (\(Ident n) -> sanitizeIdent n) mbId)
                    rv = stripBindDefer val
                    pushedArr =
                      if Set.member bn (freeVariables cont) || maySetFastExn currentMod rv then []
                      else case stripCodegenWrappers rv of
                        NeutralExpr (App fn args)
                          | directCallName currentMod fn == Just "Data_Array_ST_push"
                          , [ _, arrE ] <- NonEmptyArray.toArray args
                          , Just nm <- localVarName arrE -> [ nm ]
                        NeutralExpr (UncurriedEffectApp fn [ _, arrE ])
                          | directCallName currentMod fn == Just "Data_Array_ST_pushImpl"
                          , Just nm <- localVarName arrE -> [ nm ]
                        _ -> []
                in map (\rest -> pushedArr <> rest) (collectUncondPushes cont)
              _ -> Nothing
          in if unwrapType paramTy /= Int || isJust scalarPlan then Nothing
             else case stripDefer effectiveBody of
               NeutralExpr (Branch bs def) | [ Pair cond thenArm ] <- NonEmptyArray.toArray bs ->
                 let matched = case stripCodegenWrappers cond of
                       NeutralExpr (PrimOp (Op2 (OpIntOrd OpGt) a b))
                         | localVarName a == Just trParamName && isPureBound b -> Just { boundExpr: b, inclusive: true, exitArm: thenArm, contArm: def }
                         | localVarName b == Just trParamName && isPureBound a -> Just { boundExpr: a, inclusive: false, exitArm: def, contArm: thenArm }
                       NeutralExpr (PrimOp (Op2 (OpIntOrd OpGte) a b))
                         | localVarName a == Just trParamName && isPureBound b -> Just { boundExpr: b, inclusive: false, exitArm: thenArm, contArm: def }
                         | localVarName b == Just trParamName && isPureBound a -> Just { boundExpr: a, inclusive: true, exitArm: def, contArm: thenArm }
                       NeutralExpr (PrimOp (Op2 (OpIntOrd OpLt) a b))
                         | localVarName a == Just trParamName && isPureBound b -> Just { boundExpr: b, inclusive: false, exitArm: def, contArm: thenArm }
                         | localVarName b == Just trParamName && isPureBound a -> Just { boundExpr: a, inclusive: true, exitArm: thenArm, contArm: def }
                       NeutralExpr (PrimOp (Op2 (OpIntOrd OpLte) a b))
                         | localVarName a == Just trParamName && isPureBound b -> Just { boundExpr: b, inclusive: true, exitArm: def, contArm: thenArm }
                         | localVarName b == Just trParamName && isPureBound a -> Just { boundExpr: a, inclusive: false, exitArm: thenArm, contArm: def }
                       _ -> Nothing
                 in case matched of
                   Just m | allDoneOnly m.exitArm && allStepPlusOneOrDone m.contArm ->
                     Just { boundExpr: m.boundExpr, inclusive: m.inclusive, exitArm: m.exitArm, contArm: m.contArm, uncondPushArrs: fromMaybe [] (collectUncondPushes m.contArm) }
                   _ -> Nothing
               _ -> Nothing

        loopParamNames = Set.insert trParamName (case scalarPlan of
          Just sp -> Set.fromFoldable (map _.varName sp.fields)
          Nothing -> Set.empty)
        asciiHoist = hoistLoopAsciiStrs currentMod loopReuseContext loopBound loopParamNames effectiveBody
        hasClosedCell = isJust (analyzeClosedLoopCellWithSelf Nothing valueEnums currentMod asciiHoist.reuse aritiesMap globalClassFields loopBound loopParamNames effectiveBody)
        emitTailRecCore ctx =
          let fallbackLoop = label <> ": loop {\n        " <> genStepBody Nothing ctx loopBound loopAlive effectiveBody <> "\n    }"
          in case monotonicRangeSpec of
              Nothing -> fallbackLoop
              Just mr ->
                let bAlive = Set.union loopAlive (Set.union (freeVariables mr.exitArm) (freeVariables mr.contArm))
                    bRaw = emitExpr renames valueEnums currentMod allZeroArity ctx Nothing aritiesMap globalClassFields loopBound bAlive false mr.boundExpr
                    bCode = boxUnbox renames valueEnums globalClassFields currentMod Int (inferTypeExpr currentMod aritiesMap globalClassFields loopBound mr.boundExpr) bRaw
                    rangeLabel = label <> "_r"
                    doneVar = "__purust_tr_done_" <> trParamName
                    upperGuard = if mr.inclusive then "__tr_bound < (i32::MAX as i64)" else "__tr_bound <= (i32::MAX as i64)"
                    endExclDecl = if mr.inclusive then "let __tr_end_excl: i32 = (__tr_bound + 1) as i32;" else "let __tr_end_excl: i32 = __tr_bound as i32;"
                    postParamExpr = "if __tr_start < __tr_end_excl { __tr_end_excl as i64 } else { " <> trParamName <> " }"
                    reserveCode =
                      let uniqArrs = Array.nub mr.uncondPushArrs
                          vecs = Array.mapMaybe (\a -> Map.lookup a ctx.intSTArrVars >>= \si -> if si.readOnly then Nothing else Just si.vecVar) uniqArrs
                      in if Array.null vecs then ""
                         else
                           "if __tr_start < __tr_end_excl { let __tr_cnt: usize = ((__tr_end_excl as i64) - (__tr_start as i64)) as usize; " <> String.joinWith " " (map (\v -> "let _ = " <> v <> ".try_reserve(__tr_cnt);") vecs) <> " }\n        "
                    onlySafePeekPoke arrVar = goPP
                      where
                      goPP e@(NeutralExpr syn) =
                        if not (Set.member arrVar (freeVariables e)) then true
                        else case syn of
                          Typed _ inner -> goPP inner
                          Syn.TypeApp inner _ -> goPP inner
                          EffectDefer inner -> goPP inner
                          App fn args -> case directCallName currentMod fn, NonEmptyArray.toArray args of
                            Just "Data_Array_ST_poke", [ idxE, valE, aE ] | localVarName aE == Just arrVar -> goPP idxE && goPP valE
                            Just "Data_Array_ST_peek", [ idxE, aE ] | localVarName aE == Just arrVar -> goPP idxE
                            _, _ -> false
                          UncurriedEffectApp fn args -> case directCallName currentMod fn, args of
                            Just "Data_Array_ST_pokeImpl", [ idxE, valE, aE ] | localVarName aE == Just arrVar -> goPP idxE && goPP valE
                            Just "Data_Array_ST_peekImpl", [ _, _, idxE, aE ] | localVarName aE == Just arrVar -> goPP idxE
                            _, _ -> false
                          Local _ _ -> false
                          Abs _ _ -> false
                          UncurriedAbs _ _ -> false
                          UncurriedEffectAbs _ _ -> false
                          LetRec _ _ _ -> false
                          _ -> Array.all goPP (exprChildren e)
                    peekSliceOpt = case stripDefer mr.contArm of
                      NeutralExpr (EffectBind mbId lvl val cont) ->
                        let bName = fromMaybe ("lvl_" <> show (unwrap lvl)) (map (\(Ident n) -> sanitizeIdent n) mbId)
                            rv = stripBindDefer val
                        in do
                          peekCall <- extractPeekImplCall currentMod rv
                          _ <- extractFusedPeekBranch bName ("__purust_peek_" <> bName) cont
                          arrVar <- localVarName peekCall.arr
                          stInfo <- Map.lookup arrVar ctx.intSTArrVars
                          if stInfo.elemKind == STArrInt && localVarName peekCall.idx == Just trParamName && onlySafePeekPoke arrVar mr.contArm then
                            Just { arrVar, vecVar: stInfo.vecVar, readOnly: stInfo.readOnly }
                          else Nothing
                      _ -> Nothing
                    stepRangeCode = genStepBody (Just { rangeLabel, doneVar, inBoundsPeek: Nothing }) ctx loopBound loopAlive mr.contArm
                    normalForLoop =
                      rangeLabel <> ": for __tr_i32 in __tr_start..__tr_end_excl {\n        " <>
                      "        let mut " <> trParamName <> ": i64 = __tr_i32 as i64;\n        " <>
                      "        " <> stepRangeCode <> "\n        " <>
                      "    }"
                    rangeLoopCode = case peekSliceOpt of
                      Just { arrVar, vecVar, readOnly } ->
                        let fastStepCode = genStepBody (Just { rangeLabel, doneVar, inBoundsPeek: Just { arrVar, idxExpr: "__tr_u" } }) ctx loopBound loopAlive mr.contArm
                            sliceBind = if readOnly
                              then "let " <> vecVar <> ": &[i32] = &" <> vecVar <> "[..(__tr_end_excl as usize)];"
                              else "let " <> vecVar <> ": &mut [i32] = &mut " <> vecVar <> "[..(__tr_end_excl as usize)];"
                        in "if __tr_start >= 0 && __tr_end_excl >= 0 && (__tr_end_excl as usize) <= " <> vecVar <> ".len() {\n        " <>
                           "        " <> sliceBind <> "\n        " <>
                           "        " <> rangeLabel <> ": for __tr_u in (__tr_start as usize)..(__tr_end_excl as usize) {\n        " <>
                           "            let mut " <> trParamName <> ": i64 = __tr_u as i64;\n        " <>
                           "            " <> fastStepCode <> "\n        " <>
                           "        }\n        " <>
                           "    } else {\n        " <>
                           "        " <> normalForLoop <> "\n        " <>
                           "    }"
                      Nothing -> normalForLoop
                    exitCode = case stripDefer mr.exitArm of
                      NeutralExpr (EffectPure sv) -> case stripCodegenWrappers sv of
                        NeutralExpr (CtorSaturated _ _ _ (Ident "Done") [ Tuple _ doneExpr ]) ->
                          let doneRaw = emitExpr renames valueEnums currentMod allZeroArity ctx Nothing aritiesMap globalClassFields loopBound loopAlive false doneExpr
                              doneTy = inferTypeExpr currentMod aritiesMap globalClassFields loopBound doneExpr
                          in boxUnbox renames valueEnums globalClassFields currentMod Any doneTy doneRaw
                        _ -> label <> ": loop { " <> genStepBody Nothing ctx loopBound loopAlive mr.exitArm <> " }"
                      _ -> label <> ": loop { " <> genStepBody Nothing ctx loopBound loopAlive mr.exitArm <> " }"
                in "{\n        let __tr_bound: i64 = " <> bCode <> ";\n        " <>
                   "if " <> trParamName <> " >= (i32::MIN as i64) && " <> trParamName <> " <= (i32::MAX as i64) && __tr_bound >= (i32::MIN as i64) && " <> upperGuard <> " {\n        " <>
                   "    let __tr_start: i32 = " <> trParamName <> " as i32;\n        " <>
                   "    " <> endExclDecl <> "\n        " <>
                   "    " <> reserveCode <>
                   "    let mut " <> doneVar <> ": std::option::Option<crate::UnknownType> = std::option::Option::None;\n        " <>
                   "    " <> rangeLoopCode <> "\n        " <>
                   "    if let std::option::Option::Some(__tr_d) = " <> doneVar <> " { __tr_d } else { " <> trParamName <> " = " <> postParamExpr <> "; " <> exitCode <> " }\n        " <>
                   "} else {\n        " <>
                   "    " <> fallbackLoop <> "\n        " <>
                   "}\n    }"
        wrappedLoopCode = asciiHoist.decls <> wrapClosedLoopCell valueEnums currentMod asciiHoist.reuse aritiesMap globalClassFields loopBound loopParamNames effectiveBody
          (\ctx isFast ->
            if isFast || not hasClosedCell then
              wrapHoistedLoopArraySlices valueEnums currentMod globalClassFields ctx loopBound loopParamNames effectiveBody emitTailRecCore
            else emitTailRecCore ctx)
        inBlockSeedDecls = case scalarPlan of
          Just sp ->
            String.joinWith "" (Array.mapWithIndex (\i f ->
              let subFree = Array.foldl (\acc nf -> Set.union acc (freeVariables nf.initExpr)) Set.empty (Array.drop (i + 1) sp.fields)
                  fAlive = Set.union seedAlive subFree
                  fRaw = emitExpr renames valueEnums currentMod allZeroArity baseReuse Nothing aritiesMap globalClassFields innerBound fAlive false f.initExpr
                  fCode = boxUnbox renames valueEnums globalClassFields currentMod f.ty (inferTypeExpr currentMod aritiesMap globalClassFields innerBound f.initExpr) fRaw
                  fTyStr = codegenExprTypeWithValueEnums valueEnums currentMod true f.ty
              in "    let mut " <> f.varName <> ": " <> fTyStr <> " = " <> fCode <> ";\n"
            ) sp.fields)
          Nothing ->
            let seedRaw = emitExpr renames valueEnums currentMod allZeroArity baseReuse Nothing aritiesMap globalClassFields innerBound seedAlive false seed
                seedTy = inferTypeExpr currentMod aritiesMap globalClassFields innerBound seed
                seedCode = boxUnbox renames valueEnums globalClassFields currentMod paramTy seedTy seedRaw
            in "    let mut " <> trParamName <> ": " <> paramTyStr <> " = " <> seedCode <> ";\n"
        deferredSeedDecls = case scalarPlan of
          Just sp ->
            let outside = String.joinWith "" (Array.mapWithIndex (\i f ->
                  let subFree = Array.foldl (\acc nf -> Set.union acc (freeVariables nf.initExpr)) Set.empty (Array.drop (i + 1) sp.fields)
                      fAlive = Set.union seedAlive subFree
                      fRaw = emitExpr renames valueEnums currentMod allZeroArity baseReuse Nothing aritiesMap globalClassFields innerBound fAlive false f.initExpr
                      fCode = boxUnbox renames valueEnums globalClassFields currentMod f.ty (inferTypeExpr currentMod aritiesMap globalClassFields innerBound f.initExpr) fRaw
                      fTyStr = codegenExprTypeWithValueEnums valueEnums currentMod true f.ty
                  in "    let __purust_tr_seed_" <> show i <> ": " <> fTyStr <> " = " <> fCode <> ";\n"
                ) sp.fields)
                inside = String.joinWith "" (Array.mapWithIndex (\i f ->
                  let fTyStr = codegenExprTypeWithValueEnums valueEnums currentMod true f.ty
                  in "        let mut " <> f.varName <> ": " <> fTyStr <> " = __purust_tr_seed_" <> show i <> ".clone();\n"
                ) sp.fields)
            in { outside, inside }
          Nothing ->
            let seedRaw = emitExpr renames valueEnums currentMod allZeroArity baseReuse Nothing aritiesMap globalClassFields innerBound seedAlive false seed
                seedTy = inferTypeExpr currentMod aritiesMap globalClassFields innerBound seed
                seedCode = boxUnbox renames valueEnums globalClassFields currentMod paramTy seedTy seedRaw
            in { outside: "    let __purust_tr_seed: " <> paramTyStr <> " = " <> seedCode <> ";\n"
               , inside: "        let mut " <> trParamName <> ": " <> paramTyStr <> " = __purust_tr_seed.clone();\n" }
      in
        if inEffectBlock then
          "{\n" <> preludeCode <> inBlockSeedDecls <> hoistDecls <> "    " <> wrappedLoopCode <> "\n}"
        else
          let
            expandedOuter = expandLocalFnCaptures baseReuse.localDirectFns outerFree
            captureVars = Array.filter (\v -> not (Map.member v aritiesMap) && not (Set.member v allZeroArity)) (Array.fromFoldable expandedOuter)
            toCloneOutside = Array.filter (\v -> Set.member v alive) captureVars
            outsideClones = String.joinWith "" (map (\v -> "    let mut " <> sanitizeIdent v <> " = " <> sanitizeIdent v <> ".clone();\n") toCloneOutside)
            insideClones = String.joinWith "" (map (\v -> "        let mut " <> sanitizeIdent v <> " = " <> sanitizeIdent v <> ".clone();\n") captureVars)
          in
            "{\n" <> preludeCode <> deferredSeedDecls.outside <>
            outsideClones <>
            "    purust_core::Value::Func1(purust_core::Func1::Shared(std::rc::Rc::new(move |mut _u: crate::UnknownType| -> crate::UnknownType {\n" <>
            insideClones <>
            hoistDecls <>
            deferredSeedDecls.inside <>
            "        " <> wrappedLoopCode <> "\n" <>
            "    })))\n}"
    Nothing ->
      let
        directEffMatch = case stripCodegenWrappers callback of
          NeutralExpr (App fn args) -> do
            fName <- directCallName currentMod fn
            info <- Map.lookup fName reuseContext.directEffFns
            let pArgs = NonEmptyArray.toArray args
            guard (Array.length pArgs + 1 == Array.length info.argTypes)
            pure { info, pArgs }
          NeutralExpr (Var _) -> do
            fName <- directCallName currentMod callback
            info <- Map.lookup fName reuseContext.directEffFns
            guard (Array.length info.argTypes == 1)
            pure { info, pArgs: [] }
          _ -> Nothing
        cbAlive = Set.union alive (freeVariables seed)
        seedRaw = emitExpr renames valueEnums currentMod allZeroArity reuseContext Nothing aritiesMap globalClassFields bound alive false seed
        seedTy = inferTypeExpr currentMod aritiesMap globalClassFields bound seed
        seedCode = boxUnbox renames valueEnums globalClassFields currentMod Any seedTy seedRaw
      in case directEffMatch of
        Just { info, pArgs } ->
          let
            lastArgTy = fromMaybe Any (Array.last info.argTypes)
            preDecls = String.joinWith "" (Array.mapWithIndex (\i aE ->
              let expTy = fromMaybe Any (Array.index info.argTypes i)
                  subFree = Array.foldl (\acc x -> Set.union acc (freeVariables x)) (freeVariables seed) (Array.drop (i + 1) pArgs)
                  aAlive = Set.union alive subFree
                  aRaw = emitExpr renames valueEnums currentMod allZeroArity reuseContext Nothing aritiesMap globalClassFields bound aAlive false aE
                  aTy = inferTypeExpr currentMod aritiesMap globalClassFields bound aE
                  aCode = boxUnbox renames valueEnums globalClassFields currentMod expTy aTy aRaw
                  expTyStr = codegenExprTypeWithValueEnums valueEnums currentMod true expTy
              in "    let __tr_pre_" <> show i <> ": " <> expTyStr <> " = " <> aCode <> ";\n"
            ) pArgs)
            callArgs = Array.snoc (Array.mapWithIndex (\i _ -> "__tr_pre_" <> show i <> ".clone()") pArgs)
              (boxUnbox renames valueEnums globalClassFields currentMod lastArgTy Any "__tr_state")
            directLoopCore seedExpr =
              "let mut __tr_state: purust_core::Value = " <> seedExpr <> ";\n" <>
              "        loop {\n" <>
              "            let __tr_val: purust_core::Value = " <> info.effName <> "(" <> String.joinWith ", " callArgs <> ");\n" <>
              "            if purust_core::fast_exn::has_pending() { break purust_core::Value::Unit; }\n" <>
              "            let __tr_step = __tr_val.unwrap_class_shared::<" <> stepPrefix <> "Step>();\n" <>
              "            match __tr_step.as_ref() {\n" <>
              "                " <> stepPrefix <> "Step::Loop(__tr_next) => { __tr_state = __tr_next.clone(); }\n" <>
              "                " <> stepPrefix <> "Step::Done(__tr_done) => break __tr_done.clone(),\n" <>
              "            }\n" <>
              "        }"
          in if inEffectBlock then
            "{\n" <> preDecls <> "        " <> directLoopCore seedCode <> "\n    }"
          else
            "{\n" <> preDecls <>
            "    let __purust_tr_seed: purust_core::Value = " <> seedCode <> ";\n" <>
            "    purust_core::Value::Func1(purust_core::Func1::Shared(std::rc::Rc::new(move |mut _u: crate::UnknownType| -> crate::UnknownType {\n" <>
            "        " <> directLoopCore "__purust_tr_seed.clone()" <> "\n" <>
            "    })))\n}"
        Nothing ->
          let
            cbRaw = emitExpr renames valueEnums currentMod allZeroArity reuseContext Nothing aritiesMap globalClassFields bound cbAlive false callback
            cbTy = inferTypeExpr currentMod aritiesMap globalClassFields bound callback
            cbCode = boxUnbox renames valueEnums globalClassFields currentMod Any cbTy cbRaw
            loopCore cbExpr seedExpr =
              "let __tr_cb = (" <> cbExpr <> ").unwrap_func1();\n" <>
              "        let mut __tr_state: purust_core::Value = " <> seedExpr <> ";\n" <>
              "        loop {\n" <>
              "            let __tr_eff: purust_core::Value = __tr_cb(__tr_state);\n" <>
              "            let __tr_val: purust_core::Value = " <> evalEffectCode "__tr_eff" <> ";\n" <>
              "            if purust_core::fast_exn::has_pending() { break purust_core::Value::Unit; }\n" <>
              "            let __tr_step = __tr_val.unwrap_class_shared::<" <> stepPrefix <> "Step>();\n" <>
              "            match __tr_step.as_ref() {\n" <>
              "                " <> stepPrefix <> "Step::Loop(__tr_next) => { __tr_state = __tr_next.clone(); }\n" <>
              "                " <> stepPrefix <> "Step::Done(__tr_done) => break __tr_done.clone(),\n" <>
              "            }\n" <>
              "        }"
          in
            if inEffectBlock then
              "{\n        " <> loopCore cbCode seedCode <> "\n    }"
            else
              "{\n    let __purust_tr_cb: purust_core::Value = " <> cbCode <> ";\n" <>
              "    let __purust_tr_seed: purust_core::Value = " <> seedCode <> ";\n" <>
              "    purust_core::Value::Func1(purust_core::Func1::Shared(std::rc::Rc::new(move |mut _u: crate::UnknownType| -> crate::UnknownType {\n" <>
              "        " <> loopCore "__purust_tr_cb.clone()" "__purust_tr_seed.clone()" <> "\n" <>
              "    })))\n}"

tryEmitCpsDefunc
  :: EmitExprFn -> Map.Map String String
  -> ValueEnums
  -> String
  -> Set.Set String
  -> ReuseContext
  -> Map.Map String ExprType
  -> Map.Map String (Array (Tuple String ExprType))
  -> Map.Map String ExprType
  -> String
  -> Array String
  -> Array ExprType
  -> ExprType
  -> NeutralExpr
  -> Maybe String
tryEmitCpsDefunc emitExpr renames valueEnums modNameStr allZeroArity reuseContext aritiesMap globalClassFields bound identName params argTypes retType body =
  let
    nParams = Array.length params
    retRepr = codegenExprTypeWithValueEnums valueEnums modNameStr true retType
    findContIdx i
      | i < 0 = Nothing
      | otherwise = case Array.index params i, Array.index argTypes i of
          Just pName, Just pTy | sanitizeIdent pName /= "_" ->
            case unwrapType pTy of
              Func [ resTy ] rTy
                | codegenExprTypeWithValueEnums valueEnums modNameStr true rTy == retRepr ->
                    Just { idx: i, param: sanitizeIdent pName, resTy }
              _ -> findContIdx (i - 1)
          _, _ -> findContIdx (i - 1)
  in if nParams < 2 then Nothing
     else case findContIdx (nParams - 1) of
       Nothing -> Nothing
       Just contInfo ->
         let
           contIdx = contInfo.idx
           contParam = contInfo.param
           resTy = contInfo.resTy
           nonContIndices = Array.filter (_ /= contIdx) (Array.range 0 (nParams - 1))
           nonContParams = Array.mapMaybe (\i -> map sanitizeIdent (Array.index params i)) nonContIndices
           nonContTypes = Array.mapMaybe (\i -> Array.index argTypes i) nonContIndices
           noCont e = not (Set.member contParam (freeVariables e))
           dropAt idx arr = Array.take idx arr <> Array.drop (idx + 1) arr

           analyze :: Map.Map String ExprType -> Int -> NeutralExpr -> Maybe { tree :: CpsTree, frames :: Array { frameIdx :: Int, resParam :: String, nextArgs :: Array NeutralExpr, captures :: Array (Tuple String ExprType) }, hasRet :: Boolean }
           analyze curBound nextIdx e = case stripCodegenWrappers e of
             NeutralExpr (Branch pairs def) -> do
               let pArr = NonEmptyArray.toArray pairs
               guard (Array.all (\(Pair c _) -> noCont c) pArr)
               st <- Array.foldl (\mbAcc (Pair c arm) -> do
                 acc <- mbAcc
                 r <- analyze curBound acc.nextIdx arm
                 pure { pairs: Array.snoc acc.pairs (Tuple c r.tree), frames: acc.frames <> r.frames, nextIdx: acc.nextIdx + Array.length r.frames, hasRet: acc.hasRet || r.hasRet }
               ) (Just { pairs: [], frames: [], nextIdx, hasRet: false }) pArr
               rd <- analyze curBound st.nextIdx def
               pure { tree: CpsBranch st.pairs rd.tree, frames: st.frames <> rd.frames, hasRet: st.hasRet || rd.hasRet }
             NeutralExpr (Let mbId lvl v b) -> do
               guard (noCont v)
               let nm = case mbId of
                     Just (Ident n) -> sanitizeIdent n
                     Nothing -> "lvl_" <> show (unwrap lvl)
               guard (nm /= contParam)
               let vTy = inferTypeExpr modNameStr aritiesMap globalClassFields curBound v
               rb <- analyze (Map.insert nm vTy curBound) nextIdx b
               pure { tree: CpsLet nm vTy v rb.tree, frames: rb.frames, hasRet: rb.hasRet }
             NeutralExpr (App fn args) ->
               let argsArr = NonEmptyArray.toArray args
               in if localVarName fn == Just contParam && Array.length argsArr == 1 then
                    case Array.index argsArr 0 of
                      Just valExpr | noCont valExpr ->
                        Just { tree: CpsReturn valExpr, frames: [], hasRet: true }
                      _ -> Nothing
                  else if directCallName modNameStr fn == Just identName && Array.length argsArr == nParams then
                    case Array.index argsArr contIdx of
                      Just contArg ->
                        let otherArgs = dropAt contIdx argsArr
                        in if not (Array.all noCont otherArgs) then Nothing
                           else if localVarName contArg == Just contParam then
                             Just { tree: CpsTail otherArgs, frames: [], hasRet: false }
                           else case stripCodegenWrappers contArg of
                             NeutralExpr (Abs rParams innerCall)
                               | [ Tuple rMbId rLvl ] <- NonEmptyArray.toArray rParams
                               , NeutralExpr (App innerFn innerArgs) <- stripCodegenWrappers innerCall
                               , directCallName modNameStr innerFn == Just identName
                               , innerArr <- NonEmptyArray.toArray innerArgs
                               , Array.length innerArr == nParams
                               , Just innerCont <- Array.index innerArr contIdx
                               , localVarName innerCont == Just contParam
                               , nextArgs <- dropAt contIdx innerArr
                               , Array.all noCont nextArgs ->
                                   let resParam = case rMbId of
                                         Just (Ident n) -> sanitizeIdent n
                                         Nothing -> "lvl_" <> show (unwrap rLvl)
                                       nextFvs = Set.delete resParam (Set.delete contParam (Array.foldl (\a x -> Set.union a (freeVariables x)) Set.empty nextArgs))
                                       capNames = Array.filter (\v -> Map.member v curBound) (Array.fromFoldable nextFvs)
                                       captures = Array.mapMaybe (\v -> map (\t -> Tuple v t) (Map.lookup v curBound)) capNames
                                       -- Make sure no unbound local escaped
                                       allResolved = Array.all (\v -> Map.member v curBound || Map.member v aritiesMap || Set.member v allZeroArity) (Array.fromFoldable nextFvs)
                                   in if allResolved then
                                        let frame = { frameIdx: nextIdx, resParam, nextArgs, captures }
                                        in Just { tree: CpsPush { frameIdx: nextIdx, callArgs: otherArgs, resParam, nextArgs, captures }, frames: [ frame ], hasRet: false }
                                      else Nothing
                             _ -> Nothing
                      Nothing -> Nothing
                  else Nothing
             _ -> Nothing
         in case analyze bound 0 body of
           Just parsed | parsed.hasRet && not (Array.null parsed.frames) ->
             let
               allCopyFrames = Array.all (\f -> Array.all (\(Tuple _ ty) -> copyScalarType valueEnums modNameStr ty) f.captures) parsed.frames
               frameEnumDef =
                 (if allCopyFrames then "#[derive(Clone, Copy)]\n" else "") <>
                 "enum __PurustCpsFrame {\n" <>
                 String.joinWith "" (map (\f ->
                   let fieldTys = map (\(Tuple _ ty) -> codegenExprTypeWithValueEnums valueEnums modNameStr false ty) f.captures
                   in "    F" <> show f.frameIdx <> "(" <> String.joinWith ", " fieldTys <> "),\n"
                 ) parsed.frames) <>
                 "}\n"
               stackInit =
                 if allCopyFrames then
                   "let mut __cps_inline: [std::mem::MaybeUninit<__PurustCpsFrame>; 128] = unsafe { std::mem::MaybeUninit::uninit().assume_init() };\n" <>
                   "let mut __cps_len: usize = 0;\n" <>
                   "let mut __cps_overflow: std::vec::Vec<__PurustCpsFrame> = std::vec::Vec::new();\n"
                 else
                   "let mut __cps_stack: std::vec::Vec<__PurustCpsFrame> = std::vec::Vec::new();\n"
               pushFrameCode frameExpr =
                 if allCopyFrames then
                   "if __cps_len < 128 { __cps_inline[__cps_len].write(" <> frameExpr <> "); __cps_len += 1; } else { __cps_overflow.push(" <> frameExpr <> "); }"
                 else
                   "__cps_stack.push(" <> frameExpr <> ");"
               popExpr =
                 if allCopyFrames then
                   "if !__cps_overflow.is_empty() { __cps_overflow.pop() } else if __cps_len > 0 { __cps_len -= 1; std::option::Option::Some(unsafe { __cps_inline[__cps_len].assume_init_read() }) } else { std::option::Option::None }"
                 else
                   "__cps_stack.pop()"
               emitParamUpdates curBound curAlive argExprs =
                 let argFrees = map freeVariables argExprs
                     isInv i = case Array.index nonContParams i, Array.index argExprs i of
                       Just pName, Just aExpr -> pName /= "_" && localVarName aExpr == Just pName
                       _, _ -> false
                     invSet = Set.fromFoldable $ Array.mapMaybe (\i -> if isInv i then Array.index nonContParams i else Nothing) (Array.range 0 (Array.length nonContParams - 1))
                     tmps = Array.mapWithIndex (\i aExpr ->
                       if isInv i then ""
                       else
                         let subF = Array.drop (i + 1) argFrees
                             aAlive = Set.union invSet (Set.union curAlive (Array.foldl Set.union Set.empty subF))
                             pTy = fromMaybe Any (Array.index nonContTypes i)
                             raw = emitExpr renames valueEnums modNameStr allZeroArity reuseContext Nothing aritiesMap globalClassFields curBound aAlive false aExpr
                             aTy = inferTypeExpr modNameStr aritiesMap globalClassFields curBound aExpr
                             conv = boxUnbox renames valueEnums globalClassFields modNameStr pTy aTy raw
                         in "        let __cps_t_" <> show i <> " = " <> conv <> ";\n"
                     ) argExprs
                     assigns = Array.mapWithIndex (\i pName ->
                       if isInv i then ""
                       else "        " <> pName <> " = __cps_t_" <> show i <> ";\n"
                     ) nonContParams
                 in String.joinWith "" tmps <> String.joinWith "" assigns
               emitPopArms = String.joinWith "" (map (\f ->
                 let patNames = Array.mapWithIndex (\j _ -> "__cps_c_" <> show j) f.captures
                     capBinds = String.joinWith "" (Array.mapWithIndex (\j (Tuple cName _) ->
                       "                let mut " <> cName <> " = __cps_c_" <> show j <> ";\n"
                     ) f.captures)
                     armBound = Map.insert f.resParam resTy (Array.foldl (\b (Tuple cName cTy) -> Map.insert cName cTy b) bound f.captures)
                     argFrees = map freeVariables f.nextArgs
                     nextVals = Array.mapWithIndex (\i aExpr ->
                       let subF = Array.drop (i + 1) argFrees
                           aAlive = Array.foldl Set.union Set.empty subF
                           pTy = fromMaybe Any (Array.index nonContTypes i)
                           raw = emitExpr renames valueEnums modNameStr allZeroArity reuseContext Nothing aritiesMap globalClassFields armBound aAlive false aExpr
                           aTy = inferTypeExpr modNameStr aritiesMap globalClassFields armBound aExpr
                       in boxUnbox renames valueEnums globalClassFields modNameStr pTy aTy raw
                     ) f.nextArgs
                     tupleBinds = String.joinWith ", " (Array.mapWithIndex (\i _ -> "__cps_n_" <> show i) nonContParams)
                     tupleAssigns = String.joinWith "" (Array.mapWithIndex (\i pName ->
                       "            " <> pName <> " = __cps_n_" <> show i <> ";\n"
                     ) nonContParams)
                 in "        __PurustCpsFrame::F" <> show f.frameIdx <> "(" <> String.joinWith ", " patNames <> ") => {\n" <>
                    "            let (" <> tupleBinds <> ",) = {\n" <>
                    capBinds <>
                    (if f.resParam /= "_" then "                let mut " <> f.resParam <> " = __cps_val;\n" else "                drop(__cps_val);\n") <>
                    "                (" <> String.joinWith ", " nextVals <> ",)\n" <>
                    "            };\n" <>
                    tupleAssigns <>
                    "            continue;\n" <>
                    "        }\n"
               ) parsed.frames)
               emitTree curBound tree = case tree of
                 CpsReturn valExpr ->
                   let vRaw = emitExpr renames valueEnums modNameStr allZeroArity reuseContext Nothing aritiesMap globalClassFields curBound Set.empty false valExpr
                       vTy = inferTypeExpr modNameStr aritiesMap globalClassFields curBound valExpr
                       vCode = boxUnbox renames valueEnums globalClassFields modNameStr resTy vTy vRaw
                   in "{\n    let __cps_val = " <> vCode <> ";\n" <>
                      "    if let std::option::Option::Some(__cps_frame) = (" <> popExpr <> ") {\n" <>
                      "        match __cps_frame {\n" <> emitPopArms <> "        }\n" <>
                      "    } else {\n" <>
                      "        break (" <> contParam <> ").invoke(__cps_val);\n" <>
                      "    }\n}"
                 CpsTail args ->
                   "{\n" <> emitParamUpdates curBound Set.empty args <> "        continue;\n    }"
                 CpsPush p ->
                   let capSet = Set.fromFoldable (map (\(Tuple c _) -> c) p.captures)
                       capArgs = String.joinWith ", " (map (\(Tuple cName cTy) ->
                         if copyScalarType valueEnums modNameStr cTy then cName else cName <> ".clone()"
                       ) p.captures)
                       frameExpr = "__PurustCpsFrame::F" <> show p.frameIdx <> "(" <> capArgs <> ")"
                       updates = emitParamUpdates curBound capSet p.callArgs
                   in "{\n    let __cps_new_frame = " <> frameExpr <> ";\n" <>
                      "    " <> pushFrameCode "__cps_new_frame" <> "\n" <>
                      updates <>
                      "        continue;\n    }"
                 CpsBranch pairs def ->
                   let emitBr idx = case Array.index pairs idx of
                         Nothing -> emitTree curBound def
                         Just (Tuple cond arm) ->
                           let cRaw = emitExpr renames valueEnums modNameStr allZeroArity reuseContext Nothing aritiesMap globalClassFields curBound (Set.fromFoldable (Map.keys curBound)) false cond
                               cTy = inferTypeExpr modNameStr aritiesMap globalClassFields curBound cond
                               cCode = boxUnbox renames valueEnums globalClassFields modNameStr Boolean cTy cRaw
                           in "if " <> cCode <> " {\n" <> emitTree curBound arm <> "\n} else {\n" <> emitBr (idx + 1) <> "\n}"
                   in emitBr 0
                 CpsLet nm vTy vExpr nextTree ->
                   let vRaw = emitExpr renames valueEnums modNameStr allZeroArity reuseContext Nothing aritiesMap globalClassFields curBound (Set.fromFoldable (Map.keys curBound)) false vExpr
                   in "{\n    let mut " <> nm <> " = " <> vRaw <> ";\n" <> emitTree (Map.insert nm vTy curBound) nextTree <> "\n}"
             in Just ("{\n" <> frameEnumDef <> stackInit <> "loop {\n    " <> emitTree bound parsed.tree <> "\n}\n}")
           _ -> Nothing

-- | Direct imperative state-threading lowering for a same-module `Traversable`
-- | dictionary's `traverse` applied to a `StateT s Identity` `Applicative` and
-- | run on an initial state `stArg`. Eliminates intermediate `StateT` closures,
-- | curried constructor `Func1::Shared` wrappers, and unused branch bindings.
emitDirectStateIdTraverse
  :: EmitExprFn -> Maybe (Tuple ExprType ExprType)
  -> Map.Map String String
  -> ValueEnums
  -> String
  -> Set.Set String
  -> ReuseContext
  -> Map.Map String ExprType
  -> Map.Map String (Array (Tuple String ExprType))
  -> Map.Map String ExprType
  -> Set.Set String
  -> ExprType
  -> NeutralExpr
  -> Array NeutralExpr
  -> Maybe String
emitDirectStateIdTraverse emitExpr mbUnboxedTuple renames valueEnums currentMod allZeroArity reuseContext aritiesMap globalClassFields bound alive appTy fn args =
  let
    matched = case stripCodegenWrappers fn, args of
      NeutralExpr (Accessor dictBase (GetProp "traverse")), [ appDict, fArg, xArg, stArg ]
        | Just dictName <- directCallName currentMod dictBase
        , Just trav <- Map.lookup dictName reuseContext.localTraversables
        , isStateIdAppExpr currentMod reuseContext appDict ->
            Just { trav, fArg, xArg, stArg }
      NeutralExpr (App innerFn innerArgs), [ stArg ]
        | NeutralExpr (Accessor dictBase (GetProp "traverse")) <- stripCodegenWrappers innerFn
        , Just dictName <- directCallName currentMod dictBase
        , Just trav <- Map.lookup dictName reuseContext.localTraversables
        , [ appDict, fArg, xArg ] <- NonEmptyArray.toArray innerArgs
        , isStateIdAppExpr currentMod reuseContext appDict ->
            Just { trav, fArg, xArg, stArg }
      _, _ -> Nothing
    matchedArray = case matched of
      Just _ -> Nothing
      Nothing -> case stripCodegenWrappers fn, args of
        NeutralExpr (Accessor dictBase (GetProp "traverse")), [ appDict, fArg, arrArg, stArg ]
          | directCallName currentMod dictBase == Just "Data_Traversable_traversableArray"
          , isStateIdAppExpr currentMod reuseContext appDict ->
              Just { fArg, arrArg, stArg }
        NeutralExpr (App innerFn innerArgs), [ stArg ]
          | NeutralExpr (Accessor dictBase (GetProp "traverse")) <- stripCodegenWrappers innerFn
          , directCallName currentMod dictBase == Just "Data_Traversable_traversableArray"
          , [ appDict, fArg, arrArg ] <- NonEmptyArray.toArray innerArgs
          , isStateIdAppExpr currentMod reuseContext appDict ->
              Just { fArg, arrArg, stArg }
        _, _ -> Nothing
  in case matched, matchedArray of
    Nothing, Nothing -> Nothing
    Nothing, Just { fArg, arrArg, stArg } ->
      if not (Map.member "Data_Tuple_Tuple" aritiesMap) then Nothing
      else
        let
          tuplePrefix = if currentMod == "Data_Tuple" then "crate::" else "Purs_Data_Tuple::"
          tupleTy = ADT "Tuple" [ "Data", "Tuple", "Tuple" ] []
          stRawTy = inferTypeExpr currentMod aritiesMap globalClassFields bound stArg
          stEffTy = case unwrapType stRawTy, directStateFn of
            Any, Just df | unwrapType df.stArgTy /= Any -> df.stArgTy
            _, _ -> stRawTy
          stTy = normalizeUnboxedFieldTy valueEnums currentMod globalClassFields stEffTy
          stTyStr = codegenExprTypeWithValueEnums valueEnums currentMod true stTy
          stVar = "__ta_st"
          arrVar = "__ta_arr"
          outVar = "__ta_out"
          elVar = "__ta_el"
          fBindVar = "__ta_fn"
          directStateFn = case directCallName currentMod fArg of
            Just fnName -> case Map.lookup fnName aritiesMap of
              Just fnTy ->
                let retRepr = codegenExprTypeWithValueEnums valueEnums currentMod true (extractFinalRetType fnTy)
                in case extractAllArgTypes fnTy of
                  [ elArgTy, stArgTy ] | retRepr == "std::rc::Rc<" <> tuplePrefix <> "Tuple>" ->
                    Just { name: fnName, elArgTy, stArgTy }
                  _ -> Nothing
              Nothing -> Nothing
            Nothing -> Nothing
          arrAlive = Set.union alive (Set.union (freeVariables fArg) (freeVariables stArg))
          mbBorrowArr = case stripCodegenWrappers arrArg of
            NeutralExpr (Accessor base (GetCtorField (Qualified mbM _) _ (ProperName tyStr) cIdent _ fIdx))
              | Just bNm <- localVarName base
              , not (Map.member bNm reuseContext.unboxedVars)
              , not (Set.member bNm (freeVariables fArg))
              , not (Set.member bNm (freeVariables stArg))
              , bMod <- case mbM of
                  Just (ModuleName mn) -> String.replaceAll (Pattern ".") (Replacement "_") mn
                  Nothing -> currentMod
              , not (isValueEnum valueEnums bMod tyStr)
              , Just innerAdt <- sharedAdtUnboxInner valueEnums currentMod globalClassFields (inferTypeExpr currentMod aritiesMap globalClassFields bound base) ->
                  let cFqn = bMod <> "_" <> sanitizeIdent (unwrap cIdent)
                      declaredFTy = case Map.lookup cFqn aritiesMap of
                        Just cTy -> fromMaybe Any (Array.index (extractAllArgTypes cTy) fIdx)
                        Nothing -> Any
                      fRepr = codegenExprTypeWithValueEnums valueEnums currentMod false declaredFTy
                      bRef = if Set.member bNm reuseContext.borrowedAdtVars then bNm else "(" <> bNm <> ").as_ref()"
                      bCtor = sanitizeIdent (unwrap cIdent)
                      matchPats = String.joinWith ", " (map (\i -> if i == fIdx then "ref __bf" else "_") (Array.range 0 fIdx)) <> ", .."
                  in if fRepr == "crate::UnknownType" || fRepr == "purust_core::Value" then
                       Just ("{ match " <> bRef <> " { " <> innerAdt <> "::" <> bCtor <> "(" <> matchPats <> ") => __bf, _ => unreachable!() } }")
                     else Nothing
            _ -> Nothing
          arrCode = case mbBorrowArr of
            Just bCode -> bCode
            Nothing ->
              let arrRaw = emitExpr renames valueEnums currentMod allZeroArity reuseContext Nothing aritiesMap globalClassFields bound arrAlive false arrArg
                  arrTy = inferTypeExpr currentMod aritiesMap globalClassFields bound arrArg
              in boxUnbox renames valueEnums globalClassFields currentMod Any arrTy arrRaw
          stRaw = emitExpr renames valueEnums currentMod allZeroArity reuseContext Nothing aritiesMap globalClassFields bound (Set.union alive (freeVariables fArg)) false stArg
          stInitCode = boxUnbox renames valueEnums globalClassFields currentMod stTy stRawTy stRaw
          resArrExpr = "crate::mk_array(" <> outVar <> ")"
          finalRet = case mbUnboxedTuple of
            Just (Tuple t0 t1) ->
              let r0 = boxUnbox renames valueEnums globalClassFields currentMod t0 Any resArrExpr
                  r1 = boxUnbox renames valueEnums globalClassFields currentMod t1 stTy stVar
              in "(" <> r0 <> ", " <> r1 <> ")"
            Nothing ->
              let stBoxedFinal = boxUnbox renames valueEnums globalClassFields currentMod Any stTy stVar
              in "std::rc::Rc::new(" <> tuplePrefix <> "Tuple::Tuple(" <> resArrExpr <> ", " <> stBoxedFinal <> "))"
          wrapResult body =
            let fullCode = "{\n    let " <> arrVar <> " = " <> arrCode <> ";\n    let mut " <> stVar <> ": " <> stTyStr <> " = " <> stInitCode <> ";\n    let mut " <> outVar <> ": std::vec::Vec<crate::UnknownType> = std::vec::Vec::with_capacity(" <> arrVar <> ".array_len());\n" <> body <> "    " <> finalRet <> "\n}"
            in Just (if isJust mbUnboxedTuple then fullCode else boxUnbox renames valueEnums globalClassFields currentMod appTy tupleTy fullCode)
        in case directStateFn of
          Just df ->
            let elRepr = codegenExprTypeWithValueEnums valueEnums currentMod false df.elArgTy
                elBorrowOk = Array.elem elRepr [ "i64", "f64", "bool", "char", "()" ]
                elArgCode = boxUnbox renames valueEnums globalClassFields currentMod df.elArgTy Any elVar
                stArgCode = boxUnbox renames valueEnums globalClassFields currentMod df.stArgTy stTy stVar
                stepStmt = case Map.lookup df.name reuseContext.unboxedRetFns of
                  Just (UnboxedTuple d0 d1) ->
                    let vBox = boxUnbox renames valueEnums globalClassFields currentMod Any d0 "__st_v"
                        sConv = boxUnbox renames valueEnums globalClassFields currentMod stTy d1 "__st_s"
                    in "{ let (__st_v, __st_s) = " <> df.name <> "__unboxed(" <> elArgCode <> ", " <> stArgCode <> "); " <> stVar <> " = " <> sConv <> "; " <> outVar <> ".push(" <> vBox <> "); }"
                  _ ->
                    let stUnbox = boxUnbox renames valueEnums globalClassFields currentMod stTy Any "__st_s"
                        stUnboxClone = boxUnbox renames valueEnums globalClassFields currentMod stTy Any "__st_s.clone()"
                    in "{ let __st_tup = " <> df.name <> "(" <> elArgCode <> ", " <> stArgCode <> "); let (__st_v, __st_next) = match std::rc::Rc::try_unwrap(__st_tup) { std::result::Result::Ok(" <> tuplePrefix <> "Tuple::Tuple(__st_a, __st_s)) => (__st_a, " <> stUnbox <> "), std::result::Result::Err(__st_r) => match __st_r.as_ref() { " <> tuplePrefix <> "Tuple::Tuple(__st_a, __st_s) => (__st_a.clone(), " <> stUnboxClone <> ") } }; " <> stVar <> " = __st_next; " <> outVar <> ".push(__st_v); }"
                sliceLoop = if elBorrowOk then
                  "        for " <> elVar <> " in __ta_sl.iter() { " <> stepStmt <> " }\n"
                else
                  "        for __ta_ref in __ta_sl.iter() { let " <> elVar <> " = __ta_ref.clone(); " <> stepStmt <> " }\n"
                body =
                  "    if let std::option::Option::Some(__ta_sl) = " <> arrVar <> ".boxed_array_slice_now() {\n" <>
                  sliceLoop <>
                  "    } else {\n" <>
                  "        for " <> elVar <> " in " <> arrVar <> ".array_iter() { " <> stepStmt <> " }\n" <>
                  "    }\n"
            in wrapResult body
          Nothing -> case extractDirectAbsParams 1 fArg of
            Just (Tuple [ gp ] gBody) ->
              let gArgTy = fromMaybe Any (Array.index (extractAllArgTypes (inferTypeExpr currentMod aritiesMap globalClassFields bound fArg)) 0)
                  gArgRepr = codegenExprTypeWithValueEnums valueEnums currentMod false gArgTy
                  gBorrowOk = Array.elem gArgRepr [ "i64", "f64", "bool", "char", "()" ]
                  mbBorrowAdt = if gp /= "_" && onlyCtorFieldOrTagReads gp gBody
                    then sharedAdtUnboxInner valueEnums currentMod globalClassFields gArgTy
                    else Nothing
                  stLocalExpr = NeutralExpr (Typed stTy (NeutralExpr (Local (Just (Ident stVar)) (Level (-971)))))
                  appliedStep = expandLocalCtorHelpers currentMod reuseContext.localCtorHelpers reuseContext.localRecordHelpers (NeutralExpr (App gBody (NonEmptyArray.singleton stLocalExpr)))
                  stepBound = Map.insert stVar stTy (if gp /= "_" then Map.insert gp gArgTy bound else bound)
                  stepReuse0 = shadowReuseVars (if gp /= "_" then [ gp, stVar ] else [ stVar ]) reuseContext
                  stepReuse = case mbBorrowAdt of
                    Just _ -> stepReuse0 { borrowedAdtVars = Set.insert gp stepReuse0.borrowedAdtVars, targetUnboxedRet = Just (UnboxedTuple Any stTy) }
                    Nothing -> stepReuse0 { targetUnboxedRet = Just (UnboxedTuple Any stTy) }
                  stepAlive = Set.delete stVar (Set.union alive (Set.delete gp (freeVariables appliedStep)))
                  stepCode = emitExpr renames valueEnums currentMod allZeroArity stepReuse Nothing aritiesMap globalClassFields stepBound stepAlive false appliedStep
                  bindSlice = case mbBorrowAdt of
                    Just innerAdt -> "let " <> gp <> ": &" <> innerAdt <> " = (" <> elVar <> ").unwrap_class::<" <> innerAdt <> ">(); "
                    Nothing -> if gp /= "_" then "let mut " <> gp <> " = " <> boxUnbox renames valueEnums globalClassFields currentMod gArgTy Any (if gBorrowOk then elVar else elVar <> ".clone()") <> "; " else ""
                  bindBoxed = case mbBorrowAdt of
                    Just innerAdt -> "let __ta_own = (" <> elVar <> ").unwrap_class_shared::<" <> innerAdt <> ">(); let " <> gp <> ": &" <> innerAdt <> " = __ta_own.as_ref(); "
                    Nothing -> if gp /= "_" then "let mut " <> gp <> " = " <> boxUnbox renames valueEnums globalClassFields currentMod gArgTy Any elVar <> "; " else ""
                  stepBody = "let (__st_v, __st_s) = " <> stepCode <> "; " <> stVar <> " = __st_s; " <> outVar <> ".push(__st_v);"
                  body =
                    "    if let std::option::Option::Some(__ta_sl) = " <> arrVar <> ".boxed_array_slice_now() {\n" <>
                    "        for " <> elVar <> " in __ta_sl.iter() { " <> bindSlice <> stepBody <> " }\n" <>
                    "    } else {\n" <>
                    "        for " <> elVar <> " in " <> arrVar <> ".array_iter() { " <> bindBoxed <> stepBody <> " }\n" <>
                    "    }\n"
              in wrapResult body
            _ ->
              let fRaw = emitExpr renames valueEnums currentMod allZeroArity reuseContext Nothing aritiesMap globalClassFields bound (Set.union alive (Set.union (freeVariables arrArg) (freeVariables stArg))) false fArg
                  fTy = inferTypeExpr currentMod aritiesMap globalClassFields bound fArg
                  fBind = "    let " <> fBindVar <> " = " <> boxUnbox renames valueEnums globalClassFields currentMod (Func [ Any ] Any) fTy fRaw <> ";\n"
                  stBoxed = boxUnbox renames valueEnums globalClassFields currentMod Any stTy stVar
                  stUnbox = boxUnbox renames valueEnums globalClassFields currentMod stTy Any "__st_s"
                  stUnboxClone = boxUnbox renames valueEnums globalClassFields currentMod stTy Any "__st_s.clone()"
                  stepStmt = "{ let __st_tup = ((" <> fBindVar <> ").invoke(" <> elVar <> ")).call_func1(" <> stBoxed <> ").unwrap_class_shared::<" <> tuplePrefix <> "Tuple>(); let (__st_v, __st_next) = match std::rc::Rc::try_unwrap(__st_tup) { std::result::Result::Ok(" <> tuplePrefix <> "Tuple::Tuple(__st_a, __st_s)) => (__st_a, " <> stUnbox <> "), std::result::Result::Err(__st_r) => match __st_r.as_ref() { " <> tuplePrefix <> "Tuple::Tuple(__st_a, __st_s) => (__st_a.clone(), " <> stUnboxClone <> ") } }; " <> stVar <> " = __st_next; " <> outVar <> ".push(__st_v); }"
                  body = fBind <>
                    "    if let std::option::Option::Some(__ta_sl) = " <> arrVar <> ".boxed_array_slice_now() {\n" <>
                    "        for __ta_ref in __ta_sl.iter() { let " <> elVar <> " = __ta_ref.clone(); " <> stepStmt <> " }\n" <>
                    "    } else {\n" <>
                    "        for " <> elVar <> " in " <> arrVar <> ".array_iter() { " <> stepStmt <> " }\n" <>
                    "    }\n"
              in wrapResult body
    Just { trav, fArg, xArg, stArg }, _ ->
      if not (Map.member "Data_Tuple_Tuple" aritiesMap) then Nothing
      else
        let
          tuplePrefix = if currentMod == "Data_Tuple" then "crate::" else "Purs_Data_Tuple::"
          tupleTy = ADT "Tuple" [ "Data", "Tuple", "Tuple" ] []
          stTy = inferTypeExpr currentMod aritiesMap globalClassFields bound stArg
          stTyStr = codegenExprTypeWithValueEnums valueEnums currentMod true stTy
          -- Check if `fArg` is a direct 2-arg top-level state function `f(el, st) -> Rc<Tuple>`
          directStateFn = case directCallName currentMod fArg of
            Just fnName -> case Map.lookup fnName aritiesMap of
              Just fnTy ->
                let retRepr = codegenExprTypeWithValueEnums valueEnums currentMod true (extractFinalRetType fnTy)
                in case extractAllArgTypes fnTy of
                  [ elArgTy, stArgTy ] | retRepr == "std::rc::Rc<" <> tuplePrefix <> "Tuple>" ->
                    Just { name: fnName, elArgTy, stArgTy }
                  _ -> Nothing
              Nothing -> Nothing
            Nothing -> Nothing
          stVar = "__st_cur"
          fBindVar = "__st_fn"
          xTy = trav.xTy
          xTyStr = codegenExprTypeWithValueEnums valueEnums currentMod true xTy

          -- Peel `apply (apply (... (map g a0) ...) a_{k-1}) a_k` under StateT Identity
          peelApplyChain env e = case stripCodegenWrappers e of
            NeutralExpr (App h as)
              | NeutralExpr (Accessor b (GetProp "apply")) <- stripCodegenWrappers h
              , Just bNm <- localVarName b
              , Set.member bNm env.applyVars
              , [ ff, fa ] <- NonEmptyArray.toArray as -> do
                  inner <- peelApplyChain env ff
                  pure (inner { args = Array.snoc inner.args fa })
              | NeutralExpr (Accessor b (GetProp "map")) <- stripCodegenWrappers h
              , Just bNm <- localVarName b
              , Set.member bNm env.functorVars
              , [ g, fa ] <- NonEmptyArray.toArray as ->
                  Just { fn: g, args: [ fa ] }
            _ -> Nothing

          isAppMethod env mName h = case stripCodegenWrappers h of
            NeutralExpr (Accessor b (GetProp m)) | m == mName ->
              case localVarName b of
                Just nm -> Set.member nm env.appVars
                Nothing -> false
            _ -> false

          isTravArrayCall env h as = case stripCodegenWrappers h, as of
            _, [ g, arr ]
              | Just nm <- localVarName h
              , Set.member nm env.travArrayVars -> Just { g, arr }
            NeutralExpr (Accessor dictB (GetProp "traverse")), [ aDict, g, arr ]
              | directCallName currentMod dictB == Just "Data_Traversable_traversableArray"
              , Just aNm <- localVarName aDict
              , Set.member aNm env.appVars -> Just { g, arr }
            _, _ -> Nothing

          emitUnpackTuple tupleCode =
            let stUnbox = boxUnbox renames valueEnums globalClassFields currentMod stTy Any "__st_s"
                stUnboxClone = boxUnbox renames valueEnums globalClassFields currentMod stTy Any "__st_s.clone()"
            in "{ let __st_tup = " <> tupleCode <> "; " <>
               "let (__st_v, __st_next) = match std::rc::Rc::try_unwrap(__st_tup) { " <>
               "std::result::Result::Ok(" <> tuplePrefix <> "Tuple::Tuple(__st_a, __st_s)) => (__st_a, " <> stUnbox <> "), " <>
               "std::result::Result::Err(__st_r) => match __st_r.as_ref() { " <> tuplePrefix <> "Tuple::Tuple(__st_a, __st_s) => (__st_a.clone(), " <> stUnboxClone <> ") } }; " <>
               stVar <> " = __st_next; __st_v }"

          emitStateCall curReuse curBound curAlive argExpr =
            case directStateFn of
              Just df ->
                let argTy = inferTypeExpr currentMod aritiesMap globalClassFields curBound argExpr
                    typedArgExpr = if unwrapType df.elArgTy /= Any && unwrapType argTy == Any then NeutralExpr (Typed df.elArgTy argExpr) else argExpr
                    argRaw = emitExpr renames valueEnums currentMod allZeroArity curReuse Nothing aritiesMap globalClassFields curBound curAlive false typedArgExpr
                    argConv = if unwrapType df.elArgTy /= Any && unwrapType argTy == Any then argRaw
                              else boxUnbox renames valueEnums globalClassFields currentMod df.elArgTy argTy argRaw
                    stConv = boxUnbox renames valueEnums globalClassFields currentMod df.stArgTy stTy stVar
                in case Map.lookup df.name reuseContext.unboxedRetFns of
                     Just (UnboxedTuple d0 d1) ->
                       let stUnbox = boxUnbox renames valueEnums globalClassFields currentMod stTy d1 "__st_s"
                           valBox = boxUnbox renames valueEnums globalClassFields currentMod Any d0 "__st_v"
                       in "{ let (__st_v, __st_s) = " <> df.name <> "__unboxed(" <> argConv <> ", " <> stConv <> "); " <> stVar <> " = " <> stUnbox <> "; " <> valBox <> " }"
                     _ ->
                       emitUnpackTuple (df.name <> "(" <> argConv <> ", " <> stConv <> ")")
              Nothing ->
                let argRaw = emitExpr renames valueEnums currentMod allZeroArity curReuse Nothing aritiesMap globalClassFields curBound curAlive false argExpr
                    argTy = inferTypeExpr currentMod aritiesMap globalClassFields curBound argExpr
                    argBoxed = boxUnbox renames valueEnums globalClassFields currentMod Any argTy argRaw
                    stBoxed = boxUnbox renames valueEnums globalClassFields currentMod Any stTy stVar
                in emitUnpackTuple ("((" <> fBindVar <> ").invoke(" <> argBoxed <> ")).call_func1(" <> stBoxed <> ").unwrap_class_shared::<" <> tuplePrefix <> "Tuple>()")

          emitAppliedFnRes targetTy curReuse curBound curAlive gExpr valVars =
            let varExprs = map (\v -> NeutralExpr (Local (Just (Ident v)) (Level (-950)))) valVars
                extBound = Array.foldl (\b v -> Map.insert v Any b) curBound valVars
                -- Flatten `App (Var q) partialArgs` + `varExprs` into direct saturated call
                synthApp = case stripCodegenWrappers gExpr of
                  NeutralExpr (App gHead gPartial)
                    | Just _ <- directCallName currentMod gHead ->
                        case NonEmptyArray.fromArray (NonEmptyArray.toArray gPartial <> varExprs) of
                          Just allArgs -> NeutralExpr (App gHead allArgs)
                          Nothing -> gExpr
                  _ -> case NonEmptyArray.fromArray varExprs of
                    Just allArgs -> NeutralExpr (App gExpr allArgs)
                    Nothing -> gExpr
                raw = emitExpr renames valueEnums currentMod allZeroArity curReuse Nothing aritiesMap globalClassFields extBound curAlive false synthApp
                ty = inferTypeExpr currentMod aritiesMap globalClassFields extBound synthApp
            in boxUnbox renames valueEnums globalClassFields currentMod targetTy ty raw

          emitBorrowedCtorArrField curReuse curBound arrExpr = case stripCodegenWrappers arrExpr of
            NeutralExpr (Accessor base (GetCtorField (Qualified mbMod _) _ _ cIdent _ fIdx))
              | Just bNm <- localVarName base
              , Just bTy <- Map.lookup bNm curBound
              , Just innerAdt <- sharedAdtUnboxInner valueEnums currentMod globalClassFields bTy ->
                  let bMod = case mbMod of
                        Just (ModuleName mn) -> String.replaceAll (Pattern ".") (Replacement "_") mn
                        Nothing -> currentMod
                      bFqn = bMod <> "_" <> sanitizeIdent (unwrap cIdent)
                      declaredFTy = case Map.lookup bFqn aritiesMap of
                        Just cTy -> fromMaybe Any (Array.index (extractAllArgTypes cTy) fIdx)
                        Nothing -> Any
                      fRepr = codegenExprTypeWithValueEnums valueEnums currentMod false declaredFTy
                      bRef = if Set.member bNm curReuse.borrowedAdtVars then bNm else "(" <> bNm <> ").as_ref()"
                      bCtor = sanitizeIdent (unwrap cIdent)
                      matchPats = String.joinWith ", " (map (\i -> if i == fIdx then "ref __bf" else "_") (Array.range 0 fIdx)) <> ", .."
                  in if fRepr == "crate::UnknownType" || fRepr == "purust_core::Value" then
                       Just ("{ match " <> bRef <> " { " <> innerAdt <> "::" <> bCtor <> "(" <> matchPats <> ") => __bf, _ => unreachable!() } }")
                     else Nothing
            _ -> Nothing

          emitStateVal targetTy env curBound curAlive depth e =
            let curReuse = if Set.isEmpty env.borrowedAdts then reuseContext else reuseContext { borrowedAdtVars = Set.union env.borrowedAdts reuseContext.borrowedAdtVars }
            in case stripCodegenWrappers e of
            NeutralExpr (Let mbId lvl lVal lBody) ->
              let lName = case mbId of
                    Just (Ident n) -> sanitizeIdent n
                    Nothing -> "lvl_" <> show (unwrap lvl)
                  isApply0 = case stripCodegenWrappers lVal of
                    NeutralExpr (App ah _) -> case stripCodegenWrappers ah of
                      NeutralExpr (Accessor ab (GetProp "Apply0")) ->
                        case localVarName ab of
                          Just nm -> Set.member nm env.appVars
                          Nothing -> false
                      _ -> false
                    _ -> false
                  isFunctor0 = case stripCodegenWrappers lVal of
                    NeutralExpr (App fh _) -> case stripCodegenWrappers fh of
                      NeutralExpr (Accessor fb (GetProp "Functor0")) ->
                        case localVarName fb of
                          Just nm -> Set.member nm env.applyVars
                          Nothing -> case stripCodegenWrappers fb of
                            NeutralExpr (App ah _) -> case stripCodegenWrappers ah of
                              NeutralExpr (Accessor ab (GetProp "Apply0")) ->
                                case localVarName ab of
                                  Just nm -> Set.member nm env.appVars
                                  Nothing -> false
                              _ -> false
                            _ -> false
                      _ -> false
                    _ -> false
                  isTravArrPartial = case stripCodegenWrappers lVal of
                    NeutralExpr (App th tArgs)
                      | NeutralExpr (Accessor tb (GetProp "traverse")) <- stripCodegenWrappers th
                      , directCallName currentMod tb == Just "Data_Traversable_traversableArray"
                      , [ a0 ] <- NonEmptyArray.toArray tArgs
                      , Just aNm <- localVarName a0
                      , Set.member aNm env.appVars -> true
                    _ -> false
              in if isApply0 then emitStateVal targetTy (env { applyVars = Set.insert lName env.applyVars }) curBound curAlive depth lBody
                 else if isFunctor0 then emitStateVal targetTy (env { functorVars = Set.insert lName env.functorVars }) curBound curAlive depth lBody
                 else if isTravArrPartial then emitStateVal targetTy (env { travArrayVars = Set.insert lName env.travArrayVars }) curBound curAlive depth lBody
                 else do
                   let vAlive = Set.union curAlive (freeVariables lBody)
                       vRaw = emitExpr renames valueEnums currentMod allZeroArity curReuse Nothing aritiesMap globalClassFields curBound vAlive false lVal
                       vTy = inferTypeExpr currentMod aritiesMap globalClassFields curBound lVal
                   bodyCode <- emitStateVal targetTy env (Map.insert lName vTy curBound) curAlive depth lBody
                   pure ("{ let mut " <> lName <> " = " <> vRaw <> "; " <> bodyCode <> " }")
            NeutralExpr (Branch pairs def) ->
              let pArr = NonEmptyArray.toArray pairs
                  goBr idx = case Array.index pArr idx of
                    Nothing -> emitStateVal targetTy env curBound curAlive depth def
                    Just (Pair cond arm) -> do
                      let restFvs = Set.union (freeVariables arm) (Set.union (freeVariables def) (Array.foldl (\a (Pair c2 b2) -> Set.union a (Set.union (freeVariables c2) (freeVariables b2))) Set.empty (Array.drop (idx + 1) pArr)))
                          cAlive = Set.union curAlive restFvs
                          cRaw = emitExpr renames valueEnums currentMod allZeroArity curReuse Nothing aritiesMap globalClassFields curBound cAlive false cond
                          cTy = inferTypeExpr currentMod aritiesMap globalClassFields curBound cond
                          cCode = boxUnbox renames valueEnums globalClassFields currentMod Boolean cTy cRaw
                      armCode <- emitStateVal targetTy env curBound curAlive depth arm
                      elseCode <- goBr (idx + 1)
                      pure ("if " <> cCode <> " {\n    " <> armCode <> "\n} else {\n    " <> elseCode <> "\n}")
              in goBr 0
            NeutralExpr (Fail _) -> Just "unimplemented!()"
            NeutralExpr (App h as) ->
              let asArr = NonEmptyArray.toArray as
              in if isAppMethod env "pure" h && Array.length asArr == 1 then
                   case Array.index asArr 0 of
                     Just vExpr ->
                       let raw = emitExpr renames valueEnums currentMod allZeroArity curReuse Nothing aritiesMap globalClassFields curBound curAlive false vExpr
                           ty = inferTypeExpr currentMod aritiesMap globalClassFields curBound vExpr
                       in Just (boxUnbox renames valueEnums globalClassFields currentMod targetTy ty raw)
                     Nothing -> Nothing
                 else if localVarName h == Just trav.fParam && Array.length asArr == 1 then
                   case Array.index asArr 0 of
                     Just aExpr -> Just (boxUnbox renames valueEnums globalClassFields currentMod targetTy Any (emitStateCall curReuse curBound curAlive aExpr))
                     Nothing -> Nothing
                 else case isTravArrayCall env h asArr of
                   Just { g, arr } ->
                     let arrAlive = Set.union curAlive (freeVariables g)
                         mbBorrowArr = emitBorrowedCtorArrField curReuse curBound arr
                         arrCode = case mbBorrowArr of
                           Just bCode -> bCode
                           Nothing ->
                             let arrRaw = emitExpr renames valueEnums currentMod allZeroArity curReuse Nothing aritiesMap globalClassFields curBound arrAlive false arr
                                 arrTy = inferTypeExpr currentMod aritiesMap globalClassFields curBound arr
                             in boxUnbox renames valueEnums globalClassFields currentMod Any arrTy arrRaw
                         elVar = "__ta_el_" <> show depth
                         outVar = "__ta_out_" <> show depth
                         arrVar = "__ta_arr_" <> show depth
                     in if localVarName g == Just trav.fParam then
                          let callEl = emitStateCall curReuse (Map.insert elVar Any curBound) curAlive (NeutralExpr (Local (Just (Ident elVar)) (Level (-960 - depth))))
                              elBorrowOk = case directStateFn of
                                Just df ->
                                  let r = codegenExprTypeWithValueEnums valueEnums currentMod false df.elArgTy
                                  in Array.elem r [ "i64", "f64", "bool", "char", "()" ]
                                Nothing -> false
                              elSharedAdtMb = directStateFn >>= \df ->
                                map (\innerAdt -> { innerAdt, elArgTy: df.elArgTy }) (sharedAdtUnboxInner valueEnums currentMod globalClassFields df.elArgTy)
                              sliceLoop = if elBorrowOk then
                                "for " <> elVar <> " in __ta_sl.iter() { " <> outVar <> ".push(" <> callEl <> "); } "
                              else case elSharedAdtMb of
                                Just adtInfo ->
                                  let callElAdt = emitStateCall curReuse (Map.insert elVar adtInfo.elArgTy curBound) curAlive (NeutralExpr (Local (Just (Ident elVar)) (Level (-960 - depth))))
                                  in "for __ta_ref in __ta_sl.iter() { let " <> elVar <> " = (__ta_ref).unwrap_class_shared::<" <> adtInfo.innerAdt <> ">(); " <> outVar <> ".push(" <> callElAdt <> "); } "
                                Nothing ->
                                  "for __ta_ref in __ta_sl.iter() { let " <> elVar <> " = __ta_ref.clone(); " <> outVar <> ".push(" <> callEl <> "); } "
                          in Just $
                            "{ let " <> arrVar <> " = " <> arrCode <> "; " <>
                            "let mut " <> outVar <> ": std::vec::Vec<crate::UnknownType> = std::vec::Vec::with_capacity(" <> arrVar <> ".array_len()); " <>
                            "if let std::option::Option::Some(__ta_sl) = " <> arrVar <> ".boxed_array_slice_now() { " <>
                            sliceLoop <>
                            "} else { for " <> elVar <> " in " <> arrVar <> ".array_iter() { " <> outVar <> ".push(" <> callEl <> "); } } " <>
                            boxUnbox renames valueEnums globalClassFields currentMod targetTy Any ("crate::mk_array(" <> outVar <> ")") <> " }"
                        else case extractDirectAbsParams 1 g of
                          Just (Tuple [ gp ] gBody) -> do
                            let gArgTy = fromMaybe Any (Array.index (extractAllArgTypes (inferTypeExpr currentMod aritiesMap globalClassFields curBound g)) 0)
                                gBound = if gp /= "_" then Map.insert gp gArgTy curBound else curBound
                                gOuter = Set.delete gp (freeVariables gBody)
                                gAlive = Set.delete gp (Set.union curAlive gOuter)
                                gArgRepr = codegenExprTypeWithValueEnums valueEnums currentMod false gArgTy
                                gBorrowOk = Array.elem gArgRepr [ "i64", "f64", "bool", "char", "()" ]
                                mbBorrowAdt = if gp /= "_" && onlyCtorFieldOrTagReads gp gBody
                                  then sharedAdtUnboxInner valueEnums currentMod globalClassFields gArgTy
                                  else Nothing
                                gEnv = case mbBorrowAdt of
                                  Just _ -> env { borrowedAdts = Set.insert gp env.borrowedAdts }
                                  Nothing -> env
                            stepCode <- emitStateVal Any gEnv gBound gAlive (depth + 1) gBody
                            let bindBoxed = case mbBorrowAdt of
                                  Just innerAdt -> "let __ta_own_" <> show depth <> " = (" <> elVar <> ").unwrap_class_shared::<" <> innerAdt <> ">(); let " <> gp <> ": &" <> innerAdt <> " = __ta_own_" <> show depth <> ".as_ref(); "
                                  Nothing -> if gp /= "_" then "let mut " <> gp <> " = " <> boxUnbox renames valueEnums globalClassFields currentMod gArgTy Any elVar <> "; " else ""
                                bindSlice = case mbBorrowAdt of
                                  Just innerAdt -> "let " <> gp <> ": &" <> innerAdt <> " = (" <> elVar <> ").unwrap_class::<" <> innerAdt <> ">(); "
                                  Nothing -> if gp /= "_" then "let mut " <> gp <> " = " <> boxUnbox renames valueEnums globalClassFields currentMod gArgTy Any (if gBorrowOk then elVar else elVar <> ".clone()") <> "; " else ""
                            pure $
                              "{ let " <> arrVar <> " = " <> arrCode <> "; " <>
                              "let mut " <> outVar <> ": std::vec::Vec<crate::UnknownType> = std::vec::Vec::with_capacity(" <> arrVar <> ".array_len()); " <>
                              "if let std::option::Option::Some(__ta_sl) = " <> arrVar <> ".boxed_array_slice_now() { " <>
                              "for " <> elVar <> " in __ta_sl.iter() { " <> bindSlice <> outVar <> ".push(" <> stepCode <> "); } " <>
                              "} else { for " <> elVar <> " in " <> arrVar <> ".array_iter() { " <> bindBoxed <> outVar <> ".push(" <> stepCode <> "); } } " <>
                              boxUnbox renames valueEnums globalClassFields currentMod targetTy Any ("crate::mk_array(" <> outVar <> ")") <> " }"
                          _ -> Nothing
                   Nothing -> case peelApplyChain env e of
                     Just chain -> do
                       let nArgs = Array.length chain.args
                           argFrees = map freeVariables chain.args
                           valVars = Array.mapWithIndex (\i _ -> "__stv_" <> show depth <> "_" <> show i) chain.args
                       argBinds <- Array.foldl (\mbAcc i -> do
                         acc <- mbAcc
                         fa <- Array.index chain.args i
                         let subF = Array.drop (i + 1) argFrees
                             faAlive = Set.union (freeVariables chain.fn) (Set.union curAlive (Array.foldl Set.union Set.empty subF))
                         vCode <- emitStateVal Any env curBound faAlive (depth + 1) fa
                         let vNm = fromMaybe "__stv" (Array.index valVars i)
                         pure (acc <> "let " <> vNm <> ": crate::UnknownType = " <> vCode <> "; ")
                       ) (Just "") (Array.range 0 (nArgs - 1))
                       let finalApp = emitAppliedFnRes targetTy curReuse curBound curAlive chain.fn valVars
                       pure ("{ " <> argBinds <> finalApp <> " }")
                     Nothing -> Nothing
            _ -> Nothing

          initEnv = { appVars: Set.singleton trav.appParam, applyVars: Set.empty, functorVars: Set.empty, travArrayVars: Set.empty, borrowedAdts: Set.empty }
          travBound = Map.insert trav.xParam xTy Map.empty
          resTargetTy = case mbUnboxedTuple of
            Just (Tuple t0 _) -> t0
            Nothing -> Any
          resTargetTyStr = codegenExprTypeWithValueEnums valueEnums currentMod true resTargetTy
        in case emitStateVal resTargetTy initEnv travBound Set.empty 0 trav.body of
          Nothing -> Nothing
          Just bodyValCode ->
            let
              fNeeded = isNothing directStateFn
              fBindCode = if fNeeded then
                let fRaw = emitExpr renames valueEnums currentMod allZeroArity reuseContext Nothing aritiesMap globalClassFields bound (Set.union alive (Set.union (freeVariables xArg) (freeVariables stArg))) false fArg
                    fTy = inferTypeExpr currentMod aritiesMap globalClassFields bound fArg
                in "    let " <> fBindVar <> " = " <> boxUnbox renames valueEnums globalClassFields currentMod (Func [ Any ] Any) fTy fRaw <> ";\n"
                else ""
              xRaw = emitExpr renames valueEnums currentMod allZeroArity reuseContext Nothing aritiesMap globalClassFields bound (Set.union alive (freeVariables stArg)) false xArg
              xArgTy = inferTypeExpr currentMod aritiesMap globalClassFields bound xArg
              xCode = boxUnbox renames valueEnums globalClassFields currentMod xTy xArgTy xRaw
              stRaw = emitExpr renames valueEnums currentMod allZeroArity reuseContext Nothing aritiesMap globalClassFields bound alive false stArg
              stBoxedFinal = boxUnbox renames valueEnums globalClassFields currentMod Any stTy stVar
              fullCode =
                "{\n" <> fBindCode <>
                "    let mut " <> trav.xParam <> ": " <> xTyStr <> " = " <> xCode <> ";\n" <>
                "    let mut " <> stVar <> ": " <> stTyStr <> " = " <> stRaw <> ";\n" <>
                "    let __st_res: " <> resTargetTyStr <> " = " <> bodyValCode <> ";\n" <>
                (case mbUnboxedTuple of
                  Just (Tuple _ t1) ->
                    let r1 = boxUnbox renames valueEnums globalClassFields currentMod t1 stTy stVar
                    in "    (__st_res, " <> r1 <> ")\n}"
                  Nothing ->
                    "    std::rc::Rc::new(" <> tuplePrefix <> "Tuple::Tuple(__st_res, " <> stBoxedFinal <> "))\n}")
            in Just (if isJust mbUnboxedTuple then fullCode else boxUnbox renames valueEnums globalClassFields currentMod appTy tupleTy fullCode)

emitSTArrPokeExpr
  :: EmitExprFn -> Map.Map String String
  -> ValueEnums
  -> String
  -> Set.Set String
  -> ReuseContext
  -> Map.Map String ExprType
  -> Map.Map String (Array (Tuple String ExprType))
  -> Map.Map String ExprType
  -> Set.Set String
  -> Boolean
  -> { vecVar :: String, elemKind :: STArrElemKind, readOnly :: Boolean }
  -> String
  -> NeutralExpr
  -> NeutralExpr
  -> String
emitSTArrPokeExpr emitExpr renames valueEnums currentMod allZeroArity boxCtx aritiesMap globalClassFields bound alive returnBool stInfo arrNm idxE valE =
  let retTrue = if returnBool then "purust_core::Value::Bool(true)" else ""
      directSlotPoke = case stInfo.elemKind, stripCodegenWrappers valE of
        STArrBoxed, NeutralExpr (Update baseE props)
          | Just baseNm <- localVarName baseE
          , Just dr <- Map.lookup baseNm boxCtx.directRecPtrVars
          , dr.isMut
          , Just slot <- dr.stSlot
          , slot.arrNm == arrNm
          , eqPureKeyExpr slot.idxExpr idxE
          , Array.all (\(Prop k _) -> Set.member k dr.fieldSet) props ->
              let stagedMeta = Array.mapWithIndex (\i (Prop k v) ->
                    let laterVars = Array.foldl (\acc (Prop _ sv) -> Set.union acc (freeVariables sv)) alive (Array.drop (i + 1) props)
                        vRaw = emitExpr renames valueEnums currentMod allZeroArity boxCtx Nothing aritiesMap globalClassFields bound laterVars false v
                        vTy = inferTypeExpr currentMod aritiesMap globalClassFields bound v
                        sTy = if isUnboxedRecordScalarTy vTy then unwrapType vTy else Any
                    in { idx: i, key: k, sTy, decl: "let __st_u_" <> show i <> " = " <> boxUnbox renames valueEnums globalClassFields currentMod sTy vTy vRaw <> ";" }
                  ) props
                  directAssigns = map (\m ->
                    emitRecordFieldMut (lookupRecordFieldKind boxCtx.typedRecordLayouts dr.structName m.key) dr.ptrVar (recordFieldIdent renames m.key) m.sTy ("__st_u_" <> show m.idx)
                  ) stagedMeta
              in Just ("{ " <> String.joinWith " " (map _.decl stagedMeta) <> " " <> String.joinWith " " directAssigns <> " " <> retTrue <> " }")
        _, _ -> Nothing
      provenPoke = do
        clb <- boxCtx.countedLoopBounds
        ps <- Map.lookup arrNm clb.provenSTArrs
        if ps.readOnly then Nothing else do
          co <- resolveCountedOffset clb idxE
          if co.base == ps.base && co.off >= ps.minOff && co.off <= ps.maxOff then
            let valRaw = emitExpr renames valueEnums currentMod allZeroArity boxCtx Nothing aritiesMap globalClassFields bound alive false valE
                valConv = boxUnbox renames valueEnums globalClassFields currentMod (stArrElemType ps.elemKind) (inferTypeExpr currentMod aritiesMap globalClassFields bound valE) valRaw
            in Just ("{ let __st_v: " <> stArrElemRustType ps.elemKind <> " = " <> stArrStoreVal ps.elemKind valConv <> "; " <> ps.sliceVar <> "[" <> countedUsizeExpr clb co.off <> "] = __st_v; " <> retTrue <> " }")
          else Nothing
  in case directSlotPoke of
    Just directMut -> directMut
    Nothing -> case provenPoke of
      Just directCode -> directCode
      Nothing ->
        let idxRaw = emitExpr renames valueEnums currentMod allZeroArity boxCtx Nothing aritiesMap globalClassFields bound (Set.union alive (freeVariables valE)) false idxE
            idxInt = boxUnbox renames valueEnums globalClassFields currentMod Int (inferTypeExpr currentMod aritiesMap globalClassFields bound idxE) idxRaw
            elseArm = if returnBool then " else { purust_core::Value::Bool(false) }" else ""
            normalPoke =
              let valRaw = emitExpr renames valueEnums currentMod allZeroArity boxCtx Nothing aritiesMap globalClassFields bound alive false valE
                  valConv = boxUnbox renames valueEnums globalClassFields currentMod (stArrElemType stInfo.elemKind) (inferTypeExpr currentMod aritiesMap globalClassFields bound valE) valRaw
              in "{ let __st_i: i64 = " <> idxInt <> "; let __st_v: " <> stArrElemRustType stInfo.elemKind <> " = " <> stArrStoreVal stInfo.elemKind valConv <> "; if let std::result::Result::Ok(__u) = usize::try_from(__st_i) { if let std::option::Option::Some(__slot) = " <> stInfo.vecVar <> ".get_mut(__u) { *__slot = __st_v; " <> retTrue <> " }" <> elseArm <> " }" <> elseArm <> " }"
        in case stInfo.elemKind, stripCodegenWrappers valE of
          STArrBoxed, NeutralExpr (Update baseE props)
            | Just baseNm <- localVarName baseE
            , baseNm /= arrNm
            , not (Set.member baseNm alive)
            , not (Set.member baseNm (freeVariables idxE))
            , not (Set.member arrNm (freeVariables valE))
            , not (Set.member baseNm boxCtx.borrowedRefValVars)
            , not (Set.member baseNm boxCtx.borrowedAdtVars)
            , not (Set.member baseNm boxCtx.borrowedRcAdtVars)
            , codegenExprTypeWithValueEnums valueEnums currentMod false (inferTypeExpr currentMod aritiesMap globalClassFields bound baseE) == "crate::UnknownType" ->
                let propsArr = props
                    stagedMeta = Array.mapWithIndex (\i (Prop k v) ->
                      let laterVars = Array.foldl (\acc (Prop _ sv) -> Set.union acc (freeVariables sv)) (Set.insert baseNm alive) (Array.drop (i + 1) propsArr)
                          vRaw = emitExpr renames valueEnums currentMod allZeroArity boxCtx Nothing aritiesMap globalClassFields bound laterVars false v
                          vTy = inferTypeExpr currentMod aritiesMap globalClassFields bound v
                          sTy = if isUnboxedRecordScalarTy vTy then unwrapType vTy else Any
                      in { idx: i, key: k, sTy, decl: "let __st_u_" <> show i <> " = " <> boxUnbox renames valueEnums globalClassFields currentMod sTy vTy vRaw <> ";" }
                    ) propsArr
                    stagedVals = map _.decl stagedMeta
                    fallbackSetters = map (\m ->
                      "_base.set_" <> fieldBase renames m.key <> "(" <> boxScalarForRecordSetter m.sTy ("__st_u_" <> show m.idx) <> ");"
                    ) stagedMeta
                    baseTy = inferTypeExpr currentMod aritiesMap globalClassFields bound baseE
                    slotBody = case closedRecordStruct renames boxCtx.knownRecordShapes baseTy of
                      Just rec | Array.all (\m -> Set.member m.key rec.fieldSet) stagedMeta ->
                        let directAssigns = map (\m ->
                              emitRecordFieldMut (lookupRecordFieldKind boxCtx.typedRecordLayouts rec.structName m.key) "__rm" (recordFieldIdent renames m.key) m.sTy ("__st_u_" <> show m.idx)
                            ) stagedMeta
                            directStr = String.joinWith " " directAssigns
                        in "match (&mut *__slot, " <> baseNm <> ") { (purust_core::Value::" <> rec.structName <> "(ref mut __sr), purust_core::Value::" <> rec.structName <> "(__br)) if std::ptr::eq(&**__sr, &*__br) => { drop(__br); let __rm = perceus_ptr::PerceusPtr::make_mut(__sr); " <> directStr <> " } (__s, mut _base) => { *__s = purust_core::Value::Unit; if let purust_core::Value::" <> rec.structName <> "(ref mut __rr) = _base { let __rm = perceus_ptr::PerceusPtr::make_mut(__rr); " <> directStr <> " } else { " <> String.joinWith " " fallbackSetters <> " } std::mem::forget(std::mem::replace(__s, _base)); } }"
                      _ ->
                        "*__slot = purust_core::Value::Unit; let mut _base = " <> baseNm <> "; " <> String.joinWith " " fallbackSetters <> " std::mem::forget(std::mem::replace(__slot, _base));"
                in "{ let __st_i: i64 = " <> idxInt <> "; " <> String.joinWith " " stagedVals <> " if let std::result::Result::Ok(__u) = usize::try_from(__st_i) { if let std::option::Option::Some(__slot) = " <> stInfo.vecVar <> ".get_mut(__u) { " <> slotBody <> " " <> retTrue <> " }" <> elseArm <> " }" <> elseArm <> " }"
          _, _ -> normalPoke

tryEmitSTWorkerCall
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
  -> STWorkerSpec
  -> Array String
  -> Array ExprType
  -> Array NeutralExpr
  -> Maybe { code :: String, alreadyUnboxed :: Boolean }
tryEmitSTWorkerCall emitExpr renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound alive stSpec capCodes paramTypes argsArr =
  let boxCtx = reuseContext { targetUnboxedRet = Nothing, targetUnboxedEffScalar = Nothing }
  in if Array.length argsArr /= stSpec.arity || Map.isEmpty boxCtx.intSTArrVars then Nothing
  else
    let resolvedSt = traverse (\sp -> do
          arg <- Array.index argsArr sp.paramIdx
          aNm <- localVarName arg
          stInfo <- Map.lookup aNm boxCtx.intSTArrVars
          guard (stInfo.elemKind == sp.elemKind && (not stInfo.readOnly || sp.readOnly))
          pure { paramIdx: sp.paramIdx, nm: aNm, ro: sp.readOnly, vecVar: stInfo.vecVar }
        ) stSpec.stParams
    in case resolvedSt of
      Nothing -> Nothing
      Just stArgs ->
        let noAliasConflict = Array.all (\i -> case Array.index stArgs i of
              Nothing -> true
              Just a -> Array.all (\b -> a.nm /= b.nm || (a.ro && b.ro)) (Array.drop (i + 1) stArgs)
            ) (Array.range 0 (Array.length stArgs - 1))
        in if not noAliasConflict then Nothing
           else
             let resolvedMap = Map.fromFoldable (map (\r -> Tuple r.paramIdx r) stArgs)
                 argsFree = map freeVariables argsArr
                 argCodes = Array.mapWithIndex (\i arg ->
                   case Map.lookup i resolvedMap of
                     Just r -> if r.ro then "&" <> r.vecVar <> "[..]" else "&mut *" <> r.vecVar
                     Nothing ->
                       let subsequent = Array.drop (i + 1) argsFree
                           aliveForArg = Set.union alive (Array.foldl Set.union Set.empty subsequent)
                           argCode = emitExpr renames valueEnums currentMod allZeroArity boxCtx (argLoopContext mbLoop) aritiesMap globalClassFields bound aliveForArg false arg
                           argTy = inferTypeExpr currentMod aritiesMap globalClassFields bound arg
                           expectedArgTy = fromMaybe Any (Array.index paramTypes i)
                       in boxUnbox renames valueEnums globalClassFields currentMod expectedArgTy argTy argCode
                 ) argsArr
                 rawCall = stSpec.workerName <> "(" <> String.joinWith ", " (capCodes <> argCodes) <> ")"
                 wantsUnboxed = case stSpec.retKind, reuseContext.targetUnboxedEffScalar, reuseContext.targetUnboxedRet of
                   STRetScalar sTy, Just tTy, _ | sTy == tTy -> true
                   STRetRecord fs, _, Just (UnboxedRecord tfs) | fs == tfs -> true
                   _, _, _ -> false
             in if wantsUnboxed then
                  Just { code: rawCall, alreadyUnboxed: true }
                else
                  Just { code: boxSTWorkerRet reuseContext.typedRecordLayouts renames valueEnums globalClassFields currentMod stSpec.retKind rawCall, alreadyUnboxed: false }

-- | Emit a statement of Rust type `()` (avoiding temporary `Value` boxing and
-- | out-of-line `drop_in_place<Value>` calls) for discarded effects acting on
-- | an unboxed closed-loop `Ref`/`STRef` or `STArray`.
emitDiscardedIntCellEffect
  :: EmitExprFn -> Map.Map String String
  -> ValueEnums
  -> String
  -> Set.Set String
  -> ReuseContext
  -> Map.Map String ExprType
  -> Map.Map String (Array (Tuple String ExprType))
  -> Map.Map String ExprType
  -> Set.Set String
  -> NeutralExpr
  -> Maybe String
emitDiscardedIntCellEffect emitExpr renames valueEnums currentMod allZeroArity reuseContext aritiesMap globalClassFields bound alive = go bound
  where
  emitInt curB curAlive e =
    let raw = emitExpr renames valueEnums currentMod allZeroArity reuseContext Nothing aritiesMap globalClassFields curB curAlive false e
    in boxUnbox renames valueEnums globalClassFields currentMod Int (inferTypeExpr currentMod aritiesMap globalClassFields curB e) raw

  emitRefWrite curB h valE =
    let valInt = emitInt curB alive valE
        markWr = case h.trackWritten of
          Just wv -> " " <> wv <> " = true;"
          Nothing -> ""
    in "{ " <> h.valVar <> " = " <> valInt <> ";" <> markWr <> " }"

  emitSTArrPoke curB stInfo arrNm idxE valE =
    emitSTArrPokeExpr emitExpr renames valueEnums currentMod allZeroArity reuseContext aritiesMap globalClassFields curB alive false stInfo arrNm idxE valE

  emitSTArrPush curB stInfo valE =
    let valRaw = emitExpr renames valueEnums currentMod allZeroArity reuseContext Nothing aritiesMap globalClassFields curB alive false valE
        valConv = boxUnbox renames valueEnums globalClassFields currentMod (stArrElemType stInfo.elemKind) (inferTypeExpr currentMod aritiesMap globalClassFields curB valE) valRaw
    in "{ let __st_v: " <> stArrElemRustType stInfo.elemKind <> " = " <> stArrStoreVal stInfo.elemKind valConv <> "; " <> stInfo.vecVar <> ".push(__st_v); }"

  go curB expr = case stripCodegenWrappers expr of
    NeutralExpr (EffectDefer inner) -> go curB inner
    NeutralExpr (PrimEffect (EffectRefWrite refE valE))
      | Just nm <- localVarName refE
      , Just h <- Map.lookup nm reuseContext.intRefVars
      , h.isST -> Just (emitRefWrite curB h valE)
    NeutralExpr (App fn args) ->
      let argsArr = NonEmptyArray.toArray args
      in case directCallName currentMod fn, argsArr of
        Just "Control_Monad_ST_Internal_write", [ valE, refE ]
          | Just nm <- localVarName refE
          , Just h <- Map.lookup nm reuseContext.intRefVars
          , h.isST -> Just (emitRefWrite curB h valE)
        Just "Effect_Ref_write", [ valE, refE ]
          | Just nm <- localVarName refE
          , Just h <- Map.lookup nm reuseContext.intRefVars
          , not h.isST -> Just (emitRefWrite curB h valE)
        Just "Data_Array_ST_poke", [ idxE, valE, arrE ]
          | Just nm <- localVarName arrE
          , Just stInfo <- Map.lookup nm reuseContext.intSTArrVars
          , not stInfo.readOnly ->
              Just (emitSTArrPoke curB stInfo nm idxE valE)
        Just "Data_Array_ST_push", [ valE, arrE ]
          | Just nm <- localVarName arrE
          , Just stInfo <- Map.lookup nm reuseContext.intSTArrVars
          , not stInfo.readOnly ->
              Just (emitSTArrPush curB stInfo valE)
        _, _ -> case inlineRefModifyCall currentMod fn argsArr of
          Just spec
            | isST <- String.contains (Pattern "ST_Internal") spec.fnPrefix
            , Just nm <- localVarName spec.ref
            , Just h <- Map.lookup nm reuseContext.intRefVars
            , h.isST == isST
            , NeutralExpr (Abs params cbBody) <- stripCodegenWrappers spec.cb
            , [ Tuple mbId lvl ] <- NonEmptyArray.toArray params ->
                let pName = case mbId of
                      Just (Ident n) -> sanitizeIdent n
                      Nothing -> "lvl_" <> show (unwrap lvl)
                    markWr = case h.trackWritten of
                      Just wv -> " " <> wv <> " = true;"
                      Nothing -> ""
                    cbBound = if pName == "_" then curB else Map.insert pName Int curB
                    paramBind = if pName == "_" then "" else "let mut " <> pName <> ": i64 = " <> h.valVar <> "; "
                in case spec.kind, extractStateValueBody cbBody of
                  "modifyImpl", Just sv ->
                    let renderLets st idx = case Array.index sv.lets idx of
                          Nothing ->
                            let stateInt = emitInt st.bound alive sv.stateExpr
                            in st.code <> h.valVar <> " = " <> stateInt <> ";" <> markWr
                          Just entry ->
                            let restVars = Array.foldl (\acc l -> Set.union acc (freeVariables l.val)) (freeVariables sv.stateExpr) (Array.drop (idx + 1) sv.lets)
                                entryAlive = Set.union alive restVars
                                entryCode = emitExpr renames valueEnums currentMod allZeroArity reuseContext Nothing aritiesMap globalClassFields st.bound entryAlive false entry.val
                                entryTy = inferTypeExpr currentMod aritiesMap globalClassFields st.bound entry.val
                                deadStmt = if Set.member entry.name restVars then "" else "drop(" <> entry.name <> "); "
                            in renderLets { code: st.code <> "let mut " <> entry.name <> " = " <> entryCode <> "; " <> deadStmt, bound: Map.insert entry.name entryTy st.bound } (idx + 1)
                    in Just ("{ " <> renderLets { code: paramBind, bound: cbBound } 0 <> " }")
                  _, _ ->
                    let nextInt = emitInt cbBound alive cbBody
                    in Just ("{ " <> paramBind <> h.valVar <> " = " <> nextInt <> ";" <> markWr <> " }")
          _ -> Nothing
    NeutralExpr (UncurriedEffectApp fn args) -> case directCallName currentMod fn, args of
      Just "Data_Array_ST_pokeImpl", [ idxE, valE, arrE ]
        | Just nm <- localVarName arrE
        , Just stInfo <- Map.lookup nm reuseContext.intSTArrVars
        , not stInfo.readOnly ->
            Just (emitSTArrPoke curB stInfo nm idxE valE)
      Just "Data_Array_ST_pushImpl", [ valE, arrE ]
        | Just nm <- localVarName arrE
        , Just stInfo <- Map.lookup nm reuseContext.intSTArrVars
        , not stInfo.readOnly ->
            Just (emitSTArrPush curB stInfo valE)
      _, _ -> Nothing
    NeutralExpr (EffectBind mbId lvl v cont) ->
      let bn = case mbId of
            Just (Ident n) -> sanitizeIdent n
            Nothing -> "lvl_" <> show (unwrap lvl)
          rv = stripEffectLambda v
      in case matchIntRefRead currentMod reuseContext rv of
        Just valVar ->
          let nextB = if bn == "_" then curB else Map.insert bn Int curB
              bindPrefix = if bn == "_" then "" else "let mut " <> bn <> ": i64 = " <> valVar <> "; "
          in map (\rest -> "{ " <> bindPrefix <> rest <> "; }") (go nextB cont)
        Nothing -> Nothing
    _ -> Nothing
