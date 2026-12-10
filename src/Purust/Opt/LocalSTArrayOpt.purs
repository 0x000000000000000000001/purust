-- | Local non-escaping `STArray.new` unboxing into a stack-owned `Vec<T>`.
-- | Eliminates `PurustSTBuf` lock/unlock dispatch and unlocks `Vec<Rc<Adt>>`
-- | (`STArrAdt`) storage for locally constructed mutable arrays.
module Purust.Opt.LocalSTArrayOpt
  ( isSTArrayNewCall
  , analyzeLocalSTArray
  ) where

import Prelude
import Control.Alternative (guard)
import Data.Array as Array
import Data.Array.NonEmpty as NonEmptyArray
import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe)
import Data.Set (Set)
import Data.Set as Set
import Data.Tuple (Tuple(..))
import PureScript.Backend.Optimizer.CoreFn (ExprType(..))
import PureScript.Backend.Optimizer.Semantics (NeutralExpr(..))
import PureScript.Backend.Optimizer.Syntax (BackendSyntax(..), Pair(..))
import PureScript.Backend.Optimizer.Syntax as Syn
import Purust.CodeGen.Ir.Core (extractPeekImplCall, extractPopImplCall, inferTypeExpr)
import Purust.CodeGen.TypeRepr (directCallName, freeVariables, localIdentOf, localVarName, stArrElemKindFromType, stripCodegenWrappers, unwrapType)
import Purust.CodeGen.Types (ReuseContext, STArrElemKind(..))
import Purust.DataLayout (ValueEnums)

type ScanRes =
  { hints :: Set STArrElemKind
  , workerKinds :: Set STArrElemKind
  , hasOp :: Boolean
  }

emptyRes :: ScanRes
emptyRes = { hints: Set.empty, workerKinds: Set.empty, hasOp: false }

mergeRes :: ScanRes -> ScanRes -> ScanRes
mergeRes a b =
  { hints: Set.union a.hints b.hints
  , workerKinds: Set.union a.workerKinds b.workerKinds
  , hasOp: a.hasOp || b.hasOp
  }


isSTArrayNewCall :: String -> NeutralExpr -> Boolean
isSTArrayNewCall currentMod expr = case stripCodegenWrappers expr of
  NeutralExpr (EffectDefer inner) -> isSTArrayNewCall currentMod inner
  NeutralExpr (UncurriedEffectAbs [] inner) -> isSTArrayNewCall currentMod inner
  NeutralExpr (Var _) -> directCallName currentMod expr == Just "Data_Array_ST_new"
  NeutralExpr (UncurriedEffectApp fn args) ->
    Array.null args && directCallName currentMod fn == Just "Data_Array_ST_new"
  _ -> false

analyzeLocalSTArray
  :: ValueEnums
  -> String
  -> ReuseContext
  -> Map String ExprType
  -> Map String (Array (Tuple String ExprType))
  -> Map String ExprType
  -> String
  -> ExprType
  -> NeutralExpr
  -> Maybe STArrElemKind
analyzeLocalSTArray valueEnums currentMod reuseContext aritiesMap globalClassFields bound targetVar valTy body = do
  let
    isPureNoTarget e = not (Set.member targetVar (freeVariables e))

    hintFromExpr curBound e =
      stArrElemKindFromType valueEnums currentMod globalClassFields
        (inferTypeExpr currentMod aritiesMap globalClassFields curBound e)

    declHint = case unwrapType valTy of
      ADT _ _ args -> case Array.last args of
        Just arrTy -> case unwrapType arrTy of
          ADT _ _ aArgs -> Array.last aArgs >>= stArrElemKindFromType valueEnums currentMod globalClassFields
          _ -> Nothing
        Nothing -> Nothing
      _ -> Nothing

    checkWorkerCall fn argsArr = do
      calleeNm <- case localVarName fn of
        Just nm -> Just nm
        Nothing -> directCallName currentMod fn
      stSpec <- Map.lookup calleeNm reuseContext.stWorkerSpecs
      guard (Array.length argsArr == stSpec.arity)
      guard (not (Array.elem targetVar stSpec.captures))
      let stParamMap = Map.fromFoldable (map (\p -> Tuple p.paramIdx p) stSpec.stParams)
          step mbAcc (Tuple i arg) = do
            acc <- mbAcc
            case Map.lookup i stParamMap of
              Just sp -> do
                aNm <- localVarName arg
                if aNm == targetVar then
                  pure (Array.snoc acc sp)
                else do
                  stInfo <- Map.lookup aNm reuseContext.intSTArrVars
                  guard (stInfo.elemKind == sp.elemKind && (not stInfo.readOnly || sp.readOnly))
                  pure acc
              Nothing -> do
                guard (isPureNoTarget arg)
                pure acc
      matched <- Array.foldl step (Just []) (Array.mapWithIndex Tuple argsArr)
      guard (not (Array.null matched))
      guard (Array.length matched == 1 || Array.all _.readOnly matched)
      let wks = Set.fromFoldable (map _.elemKind matched)
      pure { hints: wks, workerKinds: wks, hasOp: true }

    go :: Map String ExprType -> NeutralExpr -> Maybe ScanRes
    go curBound e@(NeutralExpr syn) =
      if isPureNoTarget e then Just emptyRes
      else case syn of
        Typed _ inner -> go curBound inner
        Syn.TypeApp inner _ -> go curBound inner
        EffectDefer inner -> go curBound inner
        UncurriedEffectAbs [] inner -> go curBound inner
        Local _ _ -> Nothing
        Abs _ _ -> Nothing
        UncurriedAbs _ _ -> Nothing
        UncurriedEffectAbs _ _ -> Nothing
        LetRec _ _ _ -> Nothing
        EffectPure p -> if isPureNoTarget p then Just emptyRes else Nothing
        Let mbId lvl v b -> do
          guard (isPureNoTarget v)
          let nm = localIdentOf mbId lvl
          if nm == targetVar then Just emptyRes
          else
            let vTy = inferTypeExpr currentMod aritiesMap globalClassFields curBound v
            in go (Map.insert nm vTy curBound) b
        EffectBind mbId lvl v b -> do
          r1 <- go curBound v
          let nm = localIdentOf mbId lvl
          if nm == targetVar then Just r1
          else do
            let vTy = inferTypeExpr currentMod aritiesMap globalClassFields curBound v
                bTy = case unwrapType vTy of
                  ADT _ _ [ t ] -> t
                  _ -> Any
            r2 <- go (Map.insert nm bTy curBound) b
            pure (mergeRes r1 r2)
        Branch pairs def -> do
          guard (Array.all (\(Pair c _) -> isPureNoTarget c) (NonEmptyArray.toArray pairs))
          rDef <- go curBound def
          Array.foldl (\mbAcc (Pair _ arm) -> do
            acc <- mbAcc
            rArm <- go curBound arm
            pure (mergeRes acc rArm)
          ) (Just rDef) (NonEmptyArray.toArray pairs)
        UncurriedEffectApp fn args ->
          case extractPeekImplCall currentMod e of
            Just pc | localVarName pc.arr == Just targetVar && isPureNoTarget pc.idx ->
              Just { hints: Set.empty, workerKinds: Set.empty, hasOp: true }
            _ -> case extractPopImplCall currentMod e of
              Just popc | localVarName popc.arr == Just targetVar ->
                Just { hints: Set.empty, workerKinds: Set.empty, hasOp: true }
              _ -> case directCallName currentMod fn, args of
                Just "Data_Array_ST_pokeImpl", [ idxE, valE, arrE ]
                  | localVarName arrE == Just targetVar && isPureNoTarget idxE && isPureNoTarget valE ->
                      let h = fromMaybe Set.empty (map Set.singleton (hintFromExpr curBound valE))
                      in Just { hints: h, workerKinds: Set.empty, hasOp: true }
                Just "Data_Array_ST_pushImpl", [ valE, arrE ]
                  | localVarName arrE == Just targetVar && isPureNoTarget valE ->
                      let h = fromMaybe Set.empty (map Set.singleton (hintFromExpr curBound valE))
                      in Just { hints: h, workerKinds: Set.empty, hasOp: true }
                Just "Data_Array_ST_lengthImpl", [ arrE ]
                  | localVarName arrE == Just targetVar ->
                      Just { hints: Set.empty, workerKinds: Set.empty, hasOp: true }
                Just fnNm, [ arrE ]
                  | (fnNm == "Data_Array_ST_unsafeFreezeImpl" || fnNm == "Data_Array_ST_freezeImpl")
                  , localVarName arrE == Just targetVar ->
                      Just { hints: Set.empty, workerKinds: Set.empty, hasOp: true }
                _, _ -> Nothing
        App fn args ->
          let argsArr = NonEmptyArray.toArray args
          in case directCallName currentMod fn, argsArr of
            Just "Data_Array_ST_poke", [ idxE, valE, arrE ]
              | localVarName arrE == Just targetVar && isPureNoTarget idxE && isPureNoTarget valE ->
                  let h = fromMaybe Set.empty (map Set.singleton (hintFromExpr curBound valE))
                  in Just { hints: h, workerKinds: Set.empty, hasOp: true }
            Just "Data_Array_ST_push", [ valE, arrE ]
              | localVarName arrE == Just targetVar && isPureNoTarget valE ->
                  let h = fromMaybe Set.empty (map Set.singleton (hintFromExpr curBound valE))
                  in Just { hints: h, workerKinds: Set.empty, hasOp: true }
            Just "Data_Array_ST_length", [ arrE ]
              | localVarName arrE == Just targetVar ->
                  Just { hints: Set.empty, workerKinds: Set.empty, hasOp: true }
            Just fnNm, [ arrE ]
              | (fnNm == "Data_Array_ST_unsafeFreeze" || fnNm == "Data_Array_ST_freeze")
              , localVarName arrE == Just targetVar ->
                  Just { hints: Set.empty, workerKinds: Set.empty, hasOp: true }
            _, _ -> checkWorkerCall fn argsArr
        UncurriedApp fn args -> checkWorkerCall fn args
        _ -> Nothing

  res <- go bound body
  guard res.hasOp
  case Array.fromFoldable res.workerKinds of
    [ wk ] ->
      if wk == STArrBoxed then Just STArrBoxed
      else if Set.isEmpty (Set.delete wk res.hints) then Just wk
      else Nothing
    [] ->
      let allHints = case declHint of
            Just h -> Set.insert h res.hints
            Nothing -> res.hints
      in if Set.member STArrBoxed allHints then Just STArrBoxed
         else case Array.fromFoldable allHints of
           [ single ] -> Just single
           _ -> Just STArrBoxed
    _ -> Nothing
