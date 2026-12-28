-- | Borrowed frozen STArray analysis helpers extracted from `Purust.Opt.LocalSTArrayOpt`.
module Purust.Opt.LocalSTArrayBorrow
  ( extractSTFreezeTarget
  , canBorrowFrozenSTArr
  , matchBorrowedFrozenSTArr
  ) where

import Prelude
import Control.Alternative (guard)
import Data.Array as Array
import Data.Array.NonEmpty as NonEmptyArray
import Data.Map as Map
import Data.Maybe (Maybe(..))
import Data.Set as Set
import PureScript.Backend.Optimizer.Semantics (NeutralExpr(..))
import PureScript.Backend.Optimizer.Syntax (BackendEffect(..), BackendOperator(..), BackendOperator1(..), BackendOperator2(..), BackendSyntax(..), Pair(..))
import Purust.CodeGen.Ir.Analysis (matchFusedOptCall)
import Purust.CodeGen.TypeRepr (directCallName, exprChildren, freeVariables, localIdentOf, localVarName, stripCodegenWrappers)
import Purust.CodeGen.Types (FusedOptCall(..), ReuseContext, STArrElemKind)

extractSTFreezeTarget :: String -> NeutralExpr -> Maybe NeutralExpr
extractSTFreezeTarget currentMod expr = case stripCodegenWrappers expr of
  NeutralExpr (App fn args)
    | [ arrE ] <- NonEmptyArray.toArray args
    , Just fnNm <- directCallName currentMod fn
    , fnNm == "Data_Array_ST_unsafeFreeze" || fnNm == "Data_Array_ST_freeze" ->
        Just arrE
  NeutralExpr (UncurriedEffectApp fn args)
    | [ arrE ] <- args
    , Just fnNm <- directCallName currentMod fn
    , fnNm == "Data_Array_ST_unsafeFreezeImpl" || fnNm == "Data_Array_ST_freezeImpl" ->
        Just arrE
  _ -> Nothing

-- | Allow borrowing a local unboxed STArray directly in place of an intermediate
-- | `STArray.unsafeFreeze` / `STArray.freeze` clone when every reference to the
-- | frozen binding is a pure non-escaping array read (length / index) and no
-- | potentially-mutating effect (including aliased pushes/pokes, helper calls, or
-- | a second freeze that could `std::mem::take` the Vec) executes while live.
canBorrowFrozenSTArr :: String -> (NeutralExpr -> NeutralExpr) -> String -> NeutralExpr -> Boolean
canBorrowFrozenSTArr currentMod stripDefer frozenNm = goSeq
  where
  onlySafePureReads :: NeutralExpr -> Boolean
  onlySafePureReads e =
    if not (Set.member frozenNm (freeVariables e)) then true
    else case matchFusedOptCall currentMod e of
      Just (OptArrayIndex a idx) | localVarName a == Just frozenNm ->
        onlySafePureReads idx
      _ -> case stripCodegenWrappers e of
        NeutralExpr (PrimOp (Op1 OpArrayLength a)) | localVarName a == Just frozenNm -> true
        NeutralExpr (App fn args)
          | directCallName currentMod fn == Just "Data_Array_length"
          , [ a ] <- NonEmptyArray.toArray args
          , localVarName a == Just frozenNm -> true
        NeutralExpr (PrimOp (Op2 OpArrayIndex a idx)) | localVarName a == Just frozenNm ->
          onlySafePureReads idx
        NeutralExpr (Local _ _) -> false
        NeutralExpr (Abs _ _) -> false
        NeutralExpr (UncurriedAbs _ _) -> false
        NeutralExpr (UncurriedEffectAbs _ _) -> false
        NeutralExpr (EffectDefer _) -> false
        NeutralExpr (EffectBind _ _ _ _) -> false
        NeutralExpr (EffectPure _) -> false
        NeutralExpr (PrimEffect _) -> false
        NeutralExpr (UncurriedEffectApp _ _) -> false
        NeutralExpr (LetRec _ _ _) -> false
        NeutralExpr (Let mbId lvl v rest) ->
          onlySafePureReads v
            && (if localIdentOf mbId lvl == frozenNm then true else onlySafePureReads rest)
        NeutralExpr (Branch branches def) ->
          Array.all (\(Pair c b) -> onlySafePureReads c && onlySafePureReads b) (NonEmptyArray.toArray branches)
            && onlySafePureReads def
        stripped ->
          Array.all onlySafePureReads (exprChildren stripped)

  isReadOnlyEff :: NeutralExpr -> Boolean
  isReadOnlyEff eff = case stripCodegenWrappers eff of
    NeutralExpr (EffectPure v) -> onlySafePureReads v
    NeutralExpr (PrimEffect (EffectRefRead r)) -> onlySafePureReads r
    NeutralExpr (UncurriedEffectApp fn args) ->
      case directCallName currentMod fn, args of
        Just "Data_Array_ST_lengthImpl", [ a ] -> onlySafePureReads a
        Just "Data_Array_ST_peekImpl", [ justFn, nothingVal, idxE, a ] ->
          onlySafePureReads justFn && onlySafePureReads nothingVal && onlySafePureReads idxE && onlySafePureReads a
        Just "Data_Array_ST_Partial_peekImpl", [ idxE, a ] ->
          onlySafePureReads idxE && onlySafePureReads a
        _, _ -> false
    NeutralExpr (App fn args) ->
      case directCallName currentMod fn, NonEmptyArray.toArray args of
        Just "Data_Array_ST_length", [ a ] -> onlySafePureReads a
        Just "Data_Array_ST_peek", [ idxE, a ] -> onlySafePureReads idxE && onlySafePureReads a
        Just "Data_Array_ST_Partial_peek", [ _, idxE, a ] -> onlySafePureReads idxE && onlySafePureReads a
        Just "Data_Array_ST_Partial_peek", [ idxE, a ] -> onlySafePureReads idxE && onlySafePureReads a
        _, _ -> false
    _ -> false

  goSeq :: NeutralExpr -> Boolean
  goSeq e =
    if not (Set.member frozenNm (freeVariables e)) then true
    else case stripCodegenWrappers e of
      NeutralExpr (Let mbId lvl v rest) ->
        onlySafePureReads v
          && (if localIdentOf mbId lvl == frozenNm then true else goSeq rest)
      NeutralExpr (EffectBind mbId lvl effVal rest) ->
        let realEff = stripDefer effVal
            liveInRest = localIdentOf mbId lvl /= frozenNm && Set.member frozenNm (freeVariables rest)
        in if liveInRest then
             isReadOnlyEff realEff && goSeq rest
           else
             goSeq realEff
      NeutralExpr (Branch branches def) ->
        Array.all (\(Pair c b) -> onlySafePureReads c && goSeq b) (NonEmptyArray.toArray branches)
          && goSeq def
      NeutralExpr (EffectPure v) ->
        onlySafePureReads v
      NeutralExpr (PrimEffect op) ->
        Array.all onlySafePureReads (exprChildren (NeutralExpr (PrimEffect op)))
      NeutralExpr (UncurriedEffectApp fn args) ->
        onlySafePureReads fn && Array.all onlySafePureReads args
      NeutralExpr (App fn args) ->
        onlySafePureReads fn && Array.all onlySafePureReads (NonEmptyArray.toArray args)
      _ ->
        onlySafePureReads e

matchBorrowedFrozenSTArr
  :: String
  -> (NeutralExpr -> NeutralExpr)
  -> ReuseContext
  -> String
  -> NeutralExpr
  -> NeutralExpr
  -> Maybe { vecVar :: String, elemKind :: STArrElemKind, readOnly :: Boolean }
matchBorrowedFrozenSTArr currentMod stripDefer reuseContext name realVal body = do
  arrE <- extractSTFreezeTarget currentMod realVal
  arrNm <- localVarName arrE
  stInfo <- Map.lookup arrNm reuseContext.intSTArrVars
  guard (not (Array.any (\dr -> dr.isMut && map _.arrNm dr.stSlot == Just arrNm) (Array.fromFoldable (Map.values reuseContext.directRecPtrVars))))
  guard (name /= "_" && Set.member name (freeVariables body))
  guard (canBorrowFrozenSTArr currentMod stripDefer name body)
  pure stInfo
