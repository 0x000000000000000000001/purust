-- | Phase 6.2 Tier 2 CPU read-only flat-array capture analysis (`Array Int` -> `&[i32]`,
-- | `Array Number` -> `&[f64]`) in both `Rc` and `Arc` modes, plus `par_map_range` wrappers.
module Purust.CodeGen.Array.AutoParCaps
  ( ParSliceCapKind(..)
  , ParSliceCap
  , ParCapPlan
  , analyzeParBodyWithCaps
  , applyParSliceCaps
  , wrapParSliceCaptures
  , wrapParSliceOpt
  , wrapParMapRange
  ) where

import Prelude

import Data.Array as Array
import Data.Foldable (foldl)
import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (Maybe(..), isJust)
import Data.Set as Set
import Data.String as String
import PureScript.Backend.Optimizer.CoreFn (ExprType(..))
import PureScript.Backend.Optimizer.Semantics (NeutralExpr)
import Purust.CodeGen.Array.AutoPar (ParOpKind, ParPlan, estimateExprCost, hasSpecialLocalCapture, hasSpecialLocalCaptureExceptSlices, isPureExprWith, isValueSendSync, planFromCost)
import Purust.CodeGen.Array.IntSliceCaps (onlyUsedAsIntArraySlice)
import Purust.CodeGen.TypeRepr (freeVariables, unwrapType)
import Purust.CodeGen.TypeRepr.Render (isFloat32Type)
import Purust.CodeGen.Types (ReuseContext)
import Purust.DataLayout (ValueEnums)

data ParSliceCapKind
  = ParCapInt32
  | ParCapInt64
  | ParCapNumber
  | ParCapFloat32

derive instance eqParSliceCapKind :: Eq ParSliceCapKind

type ParSliceCap =
  { varName :: String
  , sliceVar :: String
  , kind :: ParSliceCapKind
  , needsExtract :: Boolean
  , isBorrowedRef :: Boolean
  }

type ParCapPlan =
  { plan :: ParPlan
  , sliceCaps :: Array ParSliceCap
  }

-- | Like `AutoPar.analyzeParBody`, additionally accepting up to 4 read-only captured
-- | `Array Int` (`&[i32]`/`&[i64]`) or `Array Number` (`&[f64]`) variables even in
-- | default `Rc` mode by extracting `Copy + Send + Sync` slices before entering `purust_par`.
analyzeParBodyWithCaps
  :: ValueEnums
  -> String
  -> ReuseContext
  -> Map String ExprType
  -> Array String
  -> ParOpKind
  -> NeutralExpr
  -> Maybe ParCapPlan
analyzeParBodyWithCaps valueEnums currentMod reuseContext bound localParams opKind body
  | not reuseContext.autoPar = Nothing
  | isJust reuseContext.activeArena = Nothing
  | isJust reuseContext.activeScopedEnv = Nothing
  | otherwise =
      let
        paramSet = Set.fromFoldable (Array.filter (_ /= "_") localParams)
        outerFvs = Array.sort (Array.fromFoldable (Set.difference (freeVariables body) paramSet))
        trySliceCap caps v vTy =
          if Array.length caps >= 4 || hasSpecialLocalCaptureExceptSlices reuseContext v then Nothing
          else case unwrapType vTy of
            Array elemTy -> case unwrapType elemTy of
              Int | onlyUsedAsIntArraySlice currentMod v body ->
                case Map.lookup v reuseContext.intArraySliceVars of
                  Just existingSv ->
                    if Set.member v reuseContext.byteSliceVars || Set.member v reuseContext.polyIntSliceVars then Nothing
                    else
                      let k = if Set.member v reuseContext.int32SliceVars then ParCapInt32 else ParCapInt64
                      in Just (Array.snoc caps { varName: v, sliceVar: existingSv, kind: k, needsExtract: false, isBorrowedRef: false })
                  Nothing ->
                    let sv = "__purust_pcap_" <> show (Array.length caps)
                    in Just (Array.snoc caps { varName: v, sliceVar: sv, kind: ParCapInt32, needsExtract: true, isBorrowedRef: Set.member v reuseContext.borrowedRefValVars })
              Number | onlyUsedAsIntArraySlice currentMod v body ->
                case Map.lookup v reuseContext.numArraySliceVars of
                  Just existingSv ->
                    Just (Array.snoc caps { varName: v, sliceVar: existingSv, kind: ParCapNumber, needsExtract: false, isBorrowedRef: false })
                  Nothing ->
                    let sv = "__purust_pcap_" <> show (Array.length caps)
                    in Just (Array.snoc caps { varName: v, sliceVar: sv, kind: ParCapNumber, needsExtract: true, isBorrowedRef: Set.member v reuseContext.borrowedRefValVars })
              _ | isFloat32Type elemTy && onlyUsedAsIntArraySlice currentMod v body ->
                case Map.lookup v reuseContext.f32ArraySliceVars of
                  Just existingSv ->
                    Just (Array.snoc caps { varName: v, sliceVar: existingSv, kind: ParCapFloat32, needsExtract: false, isBorrowedRef: false })
                  Nothing ->
                    let sv = "__purust_pcap_" <> show (Array.length caps)
                    in Just (Array.snoc caps { varName: v, sliceVar: sv, kind: ParCapFloat32, needsExtract: true, isBorrowedRef: Set.member v reuseContext.borrowedRefValVars })
              _ -> Nothing
            _ -> Nothing
        classify acc v = do
          caps <- acc
          vTy <- Map.lookup v bound
          case trySliceCap caps v vTy of
            Just caps' -> Just caps'
            Nothing ->
              if not (hasSpecialLocalCapture reuseContext v)
                && isValueSendSync reuseContext.threadedMode valueEnums currentMod vTy
              then Just caps
              else Nothing
      in case foldl classify (Just []) outerFvs of
        Nothing -> Nothing
        Just sliceCaps
          | Array.length sliceCaps > 4 -> Nothing
          | not (isPureExprWith currentMod reuseContext.localPureFns Set.empty body) -> Nothing
          | otherwise ->
              let est = estimateExprCost currentMod reuseContext.localPureFns Set.empty body
              in Just { plan: planFromCost opKind est.ops est.hasLoop, sliceCaps }

-- | Install extracted read-only slice captures into the parallel worker's `ReuseContext`.
-- | Sets `sliceOnlyIntVars` so inner `LetRec` loops pass `&[i32]`/`&[i64]` instead of `Rc<Value>`.
applyParSliceCaps :: Array ParSliceCap -> ReuseContext -> ReuseContext
applyParSliceCaps caps ctx0 =
  foldl addOne ctx0 caps
  where
  addOne r c = case c.kind of
    ParCapInt32 ->
      r { intArraySliceVars = Map.insert c.varName c.sliceVar r.intArraySliceVars
        , int32SliceVars = Set.insert c.varName r.int32SliceVars
        , byteSliceVars = Set.delete c.varName r.byteSliceVars
        , polyIntSliceVars = Set.delete c.varName r.polyIntSliceVars
        , sliceOnlyIntVars = Set.insert c.varName r.sliceOnlyIntVars
        , borrowedRefValVars = Set.delete c.varName r.borrowedRefValVars
        }
    ParCapInt64 ->
      r { intArraySliceVars = Map.insert c.varName c.sliceVar r.intArraySliceVars
        , int32SliceVars = Set.delete c.varName r.int32SliceVars
        , byteSliceVars = Set.delete c.varName r.byteSliceVars
        , polyIntSliceVars = Set.delete c.varName r.polyIntSliceVars
        , sliceOnlyIntVars = Set.insert c.varName r.sliceOnlyIntVars
        , borrowedRefValVars = Set.delete c.varName r.borrowedRefValVars
        }
    ParCapNumber ->
      r { numArraySliceVars = Map.insert c.varName c.sliceVar r.numArraySliceVars
        , sliceOnlyIntVars = Set.insert c.varName r.sliceOnlyIntVars
        , borrowedRefValVars = Set.delete c.varName r.borrowedRefValVars
        }
    ParCapFloat32 ->
      r { f32ArraySliceVars = Map.insert c.varName c.sliceVar r.f32ArraySliceVars
        , sliceOnlyIntVars = Set.insert c.varName r.sliceOnlyIntVars
        , borrowedRefValVars = Set.delete c.varName r.borrowedRefValVars
        }

-- | Wrap a parallel CPU arm with `extract_i32_slice` / `extract_f64_slice` guards for
-- | any captured arrays that are not already slices, falling back cleanly to `seqArm`.
wrapParSliceCaptures :: Array ParSliceCap -> String -> String -> String
wrapParSliceCaptures caps parArm seqArm =
  let
    toExtract = Array.filter _.needsExtract caps
  in
    if Array.null toExtract then parArm
    else
      let
        pats = map (\c -> "std::option::Option::Some(" <> c.sliceVar <> ")") toExtract
        exprs = map (\c ->
          let fn = case c.kind of
                ParCapNumber -> "purust_core::purust_par::extract_f64_slice"
                ParCapFloat32 -> "purust_core::purust_par::extract_f32_slice"
                _ -> "purust_core::purust_par::extract_i32_slice"
              refArg = if c.isBorrowedRef then c.varName else "&" <> c.varName
          in fn <> "(" <> refArg <> ")"
        ) toExtract
        patTuple = case pats of
          [ p ] -> p
          _ -> "(" <> String.joinWith ", " pats <> ")"
        exprTuple = case exprs of
          [ e ] -> e
          _ -> "(" <> String.joinWith ", " exprs <> ")"
      in
        "if let " <> patTuple <> " = " <> exprTuple <> " {\n"
          <> parArm <> "\n"
          <> "} else {\n"
          <> seqArm <> "\n"
          <> "}"

-- | Like `wrapParSliceCaptures`, returning `Option<UnknownType>` (`None` on fallback)
-- | so callers with an outer fallback arm avoid duplicating sequential code.
wrapParSliceOpt :: Array ParSliceCap -> String -> String
wrapParSliceOpt caps someExpr =
  wrapParSliceCaptures caps ("std::option::Option::Some(" <> someExpr <> ")") "std::option::Option::None"

-- | Wrap a 2-tier CPU parallel `map[WithIndex] f (range lo hi)` arm (`__mr_lo`, `__mr_hi`, `__mr_len`).
wrapParMapRange
  :: ParCapPlan
  -> Boolean
  -> Boolean
  -> String
  -> String
  -> (String -> String)
  -> String
  -> String
wrapParMapRange capPlan bidir withIndex elemPat closureBody wrapOut seqArm =
  let
    plan = capPlan.plan
    bidirStr = if bidir then "true" else "false"
    parParams = if withIndex then "|__map_i, " <> elemPat <> "|" else "|_, " <> elemPat <> "|"
    parCall = "purust_core::purust_par::par_map_range(__mr_lo, __mr_hi, " <> bidirStr <> ", " <> show plan.minChunk <> "usize, " <> parParams <> " {\n" <> closureBody <> "\n            })"
    parArm = wrapParSliceCaptures capPlan.sliceCaps (wrapOut parCall) seqArm
  in
    "if __mr_len >= " <> show plan.minLen <> "u64 {\n"
      <> "            " <> parArm <> "\n"
      <> "        } else {\n"
      <> seqArm <> "\n"
      <> "        }"
