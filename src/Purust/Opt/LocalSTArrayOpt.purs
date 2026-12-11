-- | Local non-escaping `STArray.new` and `STArray.thaw (Array.replicate n v)`
-- | unboxing into stack-owned `Vec<T>` values with joint group validation.
-- | Eliminates `PurustSTBuf` lock/unlock dispatch and intermediate replicate copies.
module Purust.Opt.LocalSTArrayOpt
  ( LocalSTArrayInit(..)
  , isSTArrayNewCall
  , matchArrayReplicateCall
  , extractLocalSTArrayInit
  , inlineReplicateIntoThawLet
  , analyzeLocalSTArray
  , analyzeLocalSTArrayGroup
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


data LocalSTArrayInit
  = LocalSTEmpty
  | LocalSTReplicate NeutralExpr NeutralExpr

isSTArrayNewCall :: String -> NeutralExpr -> Boolean
isSTArrayNewCall currentMod expr = case stripCodegenWrappers expr of
  NeutralExpr (EffectDefer inner) -> isSTArrayNewCall currentMod inner
  NeutralExpr (UncurriedEffectAbs [] inner) -> isSTArrayNewCall currentMod inner
  NeutralExpr (Var _) -> directCallName currentMod expr == Just "Data_Array_ST_new"
  NeutralExpr (UncurriedEffectApp fn args) ->
    Array.null args && directCallName currentMod fn == Just "Data_Array_ST_new"
  _ -> false

matchArrayReplicateCall :: String -> NeutralExpr -> Maybe { count :: NeutralExpr, val :: NeutralExpr }
matchArrayReplicateCall currentMod expr = case stripCodegenWrappers expr of
  NeutralExpr (UncurriedApp fn [ count, val ])
    | directCallName currentMod fn == Just "Data_Array_replicateImpl" -> Just { count, val }
  NeutralExpr (App fn args)
    | [ count, val ] <- NonEmptyArray.toArray args
    , directCallName currentMod fn == Just "Data_Array_replicate" -> Just { count, val }
  _ -> Nothing

extractLocalSTArrayInit :: String -> NeutralExpr -> Maybe LocalSTArrayInit
extractLocalSTArrayInit currentMod expr =
  if isSTArrayNewCall currentMod expr then Just LocalSTEmpty
  else case stripCodegenWrappers expr of
    NeutralExpr (EffectDefer inner) -> extractLocalSTArrayInit currentMod inner
    NeutralExpr (UncurriedEffectAbs [] inner) -> extractLocalSTArrayInit currentMod inner
    NeutralExpr (UncurriedEffectApp fn [ arrE ])
      | fnNm <- directCallName currentMod fn
      , fnNm == Just "Data_Array_ST_thawImpl" || fnNm == Just "Data_Array_ST_unsafeThawImpl" ->
          map (\r -> LocalSTReplicate r.count r.val) (matchArrayReplicateCall currentMod arrE)
    NeutralExpr (App fn args)
      | [ arrE ] <- NonEmptyArray.toArray args
      , fnNm <- directCallName currentMod fn
      , fnNm == Just "Data_Array_ST_thaw" || fnNm == Just "Data_Array_ST_unsafeThaw" ->
          map (\r -> LocalSTReplicate r.count r.val) (matchArrayReplicateCall currentMod arrE)
    _ -> Nothing

inlineReplicateIntoThawLet :: String -> String -> NeutralExpr -> NeutralExpr -> Maybe NeutralExpr
inlineReplicateIntoThawLet currentMod letName letVal letBody = do
  _ <- matchArrayReplicateCall currentMod letVal
  goBody letBody
  where
  goBody e = case stripCodegenWrappers e of
    NeutralExpr (EffectDefer inner) -> goBody inner
    NeutralExpr (UncurriedEffectAbs [] inner) -> goBody inner
    NeutralExpr (EffectBind mbId lvl ebVal ebCont)
      | not (Set.member letName (freeVariables ebCont)) -> do
          rewritten <- replaceThawTarget ebVal
          pure (NeutralExpr (EffectBind mbId lvl rewritten ebCont))
    _ -> Nothing
  replaceThawTarget e = case stripCodegenWrappers e of
    NeutralExpr (EffectDefer inner) -> map (NeutralExpr <<< EffectDefer) (replaceThawTarget inner)
    NeutralExpr (UncurriedEffectAbs [] inner) -> map (NeutralExpr <<< UncurriedEffectAbs []) (replaceThawTarget inner)
    NeutralExpr (UncurriedEffectApp fn [ arrE ])
      | fnNm <- directCallName currentMod fn
      , (fnNm == Just "Data_Array_ST_thawImpl" || fnNm == Just "Data_Array_ST_unsafeThawImpl")
      , localVarName arrE == Just letName ->
          Just (NeutralExpr (UncurriedEffectApp fn [ letVal ]))
    NeutralExpr (App fn args)
      | [ arrE ] <- NonEmptyArray.toArray args
      , fnNm <- directCallName currentMod fn
      , (fnNm == Just "Data_Array_ST_thaw" || fnNm == Just "Data_Array_ST_unsafeThaw")
      , localVarName arrE == Just letName ->
          Just (NeutralExpr (App fn (NonEmptyArray.singleton letVal)))
    _ -> Nothing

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
analyzeLocalSTArray valueEnums currentMod reuseContext aritiesMap globalClassFields bound targetVar valTy body =
  analyzeLocalSTArrayWith valueEnums currentMod reuseContext aritiesMap globalClassFields bound reuseContext.intSTArrVars targetVar valTy LocalSTEmpty body

analyzeLocalSTArrayGroup
  :: ValueEnums
  -> String
  -> ReuseContext
  -> Map String ExprType
  -> Map String (Array (Tuple String ExprType))
  -> Map String ExprType
  -> String
  -> ExprType
  -> LocalSTArrayInit
  -> NeutralExpr
  -> Maybe STArrElemKind
analyzeLocalSTArrayGroup valueEnums currentMod reuseContext aritiesMap globalClassFields bound firstVar firstValTy firstInit firstBody =
  let
    initFvs = case _ of
      LocalSTEmpty -> Set.empty
      LocalSTReplicate nE vE -> Set.union (freeVariables nE) (freeVariables vE)
    collectGroup curBound seenVars acc expr = case stripCodegenWrappers expr of
      NeutralExpr (EffectDefer inner) -> collectGroup curBound seenVars acc inner
      NeutralExpr (UncurriedEffectAbs [] inner) -> collectGroup curBound seenVars acc inner
      NeutralExpr (Let mbId lvl v rest) ->
        let nm = localIdentOf mbId lvl
        in case inlineReplicateIntoThawLet currentMod nm v rest of
          Just rewritten -> collectGroup curBound seenVars acc rewritten
          Nothing -> { items: acc, body: expr }
      NeutralExpr (EffectBind mbId lvl v rest)
        | nm <- localIdentOf mbId lvl
        , not (Set.member nm seenVars)
        , Just init <- extractLocalSTArrayInit currentMod v
        , Set.isEmpty (Set.intersection seenVars (initFvs init)) ->
            let vTy = inferTypeExpr currentMod aritiesMap globalClassFields curBound v
                nextBound = Map.insert nm Any curBound
                item = { name: nm, valTy: vTy, init, itemBound: curBound, scopeBody: rest }
            in collectGroup nextBound (Set.insert nm seenVars) (Array.snoc acc item) rest
      _ -> { items: acc, body: expr }
    firstItem = { name: firstVar, valTy: firstValTy, init: firstInit, itemBound: bound, scopeBody: firstBody }
    collected = collectGroup (Map.insert firstVar Any bound) (Set.singleton firstVar) [ firstItem ] firstBody
  in case collected.items of
    [ single ] ->
      analyzeLocalSTArrayWith valueEnums currentMod reuseContext aritiesMap globalClassFields single.itemBound reuseContext.intSTArrVars single.name single.valTy single.init single.scopeBody
    items ->
      let
        hintFromInit curBound = case _ of
          LocalSTEmpty -> Nothing
          LocalSTReplicate _ vE ->
            stArrElemKindFromType valueEnums currentMod globalClassFields
              (inferTypeExpr currentMod aritiesMap globalClassFields curBound vE)
        declHintOf valTy = case unwrapType valTy of
          ADT _ _ args -> case Array.last args of
            Just arrTy -> case unwrapType arrTy of
              ADT _ _ aArgs -> Array.last aArgs >>= stArrElemKindFromType valueEnums currentMod globalClassFields
              _ -> Nothing
            Nothing -> Nothing
          _ -> Nothing
        workerHintMap = goW collected.body
          where
          goW (NeutralExpr syn) = case syn of
            App fn args ->
              let argsArr = NonEmptyArray.toArray args
                  here = callHints fn argsArr
              in Array.foldl Map.union here (map goW argsArr)
            UncurriedApp fn args ->
              let here = callHints fn args
              in Array.foldl Map.union here (map goW args)
            Typed _ inner -> goW inner
            Syn.TypeApp inner _ -> goW inner
            EffectDefer inner -> goW inner
            EffectBind _ _ v b -> Map.union (goW v) (goW b)
            Let _ _ v b -> Map.union (goW v) (goW b)
            Branch pairs def ->
              Array.foldl (\m (Pair _ arm) -> Map.union m (goW arm)) (goW def) (NonEmptyArray.toArray pairs)
            _ -> Map.empty
          callHints fn argsArr = case (case localVarName fn of
              Just nm -> Just nm
              Nothing -> directCallName currentMod fn) >>= flip Map.lookup reuseContext.stWorkerSpecs of
            Just stSpec | Array.length argsArr == stSpec.arity ->
              Map.fromFoldable $ Array.mapMaybe (\sp ->
                Array.index argsArr sp.paramIdx >>= localVarName <#> \aNm -> Tuple aNm sp.elemKind
              ) stSpec.stParams
            _ -> Map.empty
        initialActive = Map.fromFoldable (map (\it ->
          let k = case hintFromInit it.itemBound it.init of
                Just hk -> hk
                Nothing -> case Map.lookup it.name workerHintMap of
                  Just wk -> wk
                  Nothing -> fromMaybe STArrBoxed (declHintOf it.valTy)
          in Tuple it.name k
        ) items)
        fixpoint fuel active =
          if fuel <= 0 then Map.empty
          else
            let stEnv = Map.union
                  (Map.fromFoldable (map (\(Tuple nm k) -> Tuple nm { vecVar: "", elemKind: k, readOnly: false }) (Map.toUnfoldable active :: Array (Tuple String STArrElemKind))))
                  reuseContext.intSTArrVars
                nextActive = Map.fromFoldable $ Array.mapMaybe (\it ->
                  if not (Map.member it.name active) then Nothing
                  else map (Tuple it.name) (analyzeLocalSTArrayWith valueEnums currentMod reuseContext aritiesMap globalClassFields it.itemBound stEnv it.name it.valTy it.init it.scopeBody)
                ) items
            in if nextActive == active then active else fixpoint (fuel - 1) nextActive
        finalActive = fixpoint (Array.length items * 2 + 2) initialActive
      in Map.lookup firstVar finalActive

analyzeLocalSTArrayWith
  :: ValueEnums
  -> String
  -> ReuseContext
  -> Map String ExprType
  -> Map String (Array (Tuple String ExprType))
  -> Map String ExprType
  -> Map String { vecVar :: String, elemKind :: STArrElemKind, readOnly :: Boolean }
  -> String
  -> ExprType
  -> LocalSTArrayInit
  -> NeutralExpr
  -> Maybe STArrElemKind
analyzeLocalSTArrayWith valueEnums currentMod reuseContext aritiesMap globalClassFields bound stArrEnv targetVar valTy initKind body = do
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
                  stInfo <- Map.lookup aNm stArrEnv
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
  let initHint = case initKind of
        LocalSTEmpty -> Nothing
        LocalSTReplicate _ vE -> hintFromExpr bound vE
      allResHints = case initHint of
        Just ih -> Set.insert ih res.hints
        Nothing -> res.hints
  case Array.fromFoldable res.workerKinds of
    [ wk ] ->
      if wk == STArrBoxed then Just STArrBoxed
      else if Set.isEmpty (Set.delete wk allResHints) then Just wk
      else Nothing
    [] ->
      let allHints = case declHint of
            Just h -> Set.insert h allResHints
            Nothing -> allResHints
      in if Set.member STArrBoxed allHints then Just STArrBoxed
         else case Array.fromFoldable allHints of
           [ single ] -> Just single
           _ -> Just STArrBoxed
    _ -> Nothing
