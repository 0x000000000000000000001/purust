-- | Loop variance analysis and affine/counted array index offset resolution.
module Purust.CodeGen.Ir.CountedLoop
  ( varyingLoopParams
  , resolveCountedOffsetWith
  , resolveCountedOffset
  , resolveInvariantOffsetWith
  , resolveAffineOffsetWith
  , resolveAffineOffset
  , countedUsizeExpr
  ) where

import Prelude
import Data.Array as Array
import Data.Array.NonEmpty as NonEmptyArray
import Data.Map as Map
import Data.Maybe (Maybe(..), isNothing)
import Data.Set as Set
import Data.Tuple (Tuple(..))
import PureScript.Backend.Optimizer.CoreFn (Literal(..))
import PureScript.Backend.Optimizer.Semantics (NeutralExpr(..))
import PureScript.Backend.Optimizer.Syntax (BackendOperator(..), BackendOperator2(..), BackendOperatorNum(..), BackendSyntax(..))
import Purust.CodeGen.TypeRepr (directCallName, exprChildren, localVarName, sanitizeIdent, stripCodegenWrappers)
import Purust.CodeGen.Types (CountedAffineIdx(..), CountedLoopBounds, CountedOffset)

varyingLoopParams :: String -> String -> Array String -> NeutralExpr -> Set.Set String
varyingLoopParams currentMod loopName params rootBody =
  let
    sanParams = map sanitizeIdent params
    go e@(NeutralExpr syn) = case syn of
      App fn args
        | directCallName currentMod fn == Just loopName || localVarName fn == Just loopName ->
            let argsArr = NonEmptyArray.toArray args
                here = Set.fromFoldable $ Array.mapMaybe (\(Tuple i p) ->
                  if p == "_" then Nothing
                  else if (Array.index argsArr i >>= localVarName) == Just p then Nothing
                  else Just p
                ) (Array.mapWithIndex Tuple sanParams)
            in Array.foldl (\s a -> Set.union s (go a)) here argsArr
      UncurriedApp fn args
        | directCallName currentMod fn == Just loopName || localVarName fn == Just loopName ->
            let here = Set.fromFoldable $ Array.mapMaybe (\(Tuple i p) ->
                  if p == "_" then Nothing
                  else if (Array.index args i >>= localVarName) == Just p then Nothing
                  else Just p
                ) (Array.mapWithIndex Tuple sanParams)
            in Array.foldl (\s a -> Set.union s (go a)) here args
      _ -> Array.foldl (\s ch -> Set.union s (go ch)) Set.empty (exprChildren e)
  in go rootBody

resolveCountedOffsetWith :: String -> Set.Set String -> Map.Map String CountedOffset -> NeutralExpr -> Maybe CountedOffset
resolveCountedOffsetWith idxVar invariantIntVars idxAliases expr =
  let checkRange n = if n >= (-4) && n <= 4 then Just n else Nothing
      go e = case stripCodegenWrappers e of
        NeutralExpr (Local _ _) -> case localVarName e of
          Just nm | nm == idxVar -> Just { base: Nothing, off: 0 }
          Just nm -> Map.lookup nm idxAliases
          Nothing -> Nothing
        NeutralExpr (PrimOp (Op2 (OpIntNum OpAdd) a b)) ->
          case go a, stripCodegenWrappers b of
            Just ra, NeutralExpr (Lit (LitInt k)) -> map (\o -> ra { off = o }) (checkRange (ra.off + k))
            Just ra, _ | isNothing ra.base -> case localVarName b of
              Just bv | Set.member bv invariantIntVars -> Just (ra { base = Just bv })
              _ -> Nothing
            _, _ -> case stripCodegenWrappers a, go b of
              NeutralExpr (Lit (LitInt k)), Just rb -> map (\o -> rb { off = o }) (checkRange (k + rb.off))
              _, Just rb | isNothing rb.base -> case localVarName a of
                Just bv | Set.member bv invariantIntVars -> Just (rb { base = Just bv })
                _ -> Nothing
              _, _ -> Nothing
        NeutralExpr (PrimOp (Op2 (OpIntNum OpSubtract) a b)) ->
          case go a, stripCodegenWrappers b of
            Just ra, NeutralExpr (Lit (LitInt k)) -> map (\o -> ra { off = o }) (checkRange (ra.off - k))
            _, _ -> Nothing
        _ -> Nothing
  in go expr

resolveCountedOffset :: CountedLoopBounds -> NeutralExpr -> Maybe CountedOffset
resolveCountedOffset clb = resolveCountedOffsetWith clb.idxVar clb.invariantIntVars clb.idxAliases

resolveInvariantOffsetWith :: Set.Set String -> NeutralExpr -> Maybe { baseVar :: String, off :: Int }
resolveInvariantOffsetWith invariantIntVars expr =
  let checkRange n = if n >= (-4) && n <= 4 then Just n else Nothing
      go e = case stripCodegenWrappers e of
        NeutralExpr (Local _ _) -> case localVarName e of
          Just nm | Set.member nm invariantIntVars -> Just { baseVar: nm, off: 0 }
          _ -> Nothing
        NeutralExpr (PrimOp (Op2 (OpIntNum OpAdd) a b)) ->
          case go a, stripCodegenWrappers b of
            Just ra, NeutralExpr (Lit (LitInt k)) -> map (\o -> ra { off = o }) (checkRange (ra.off + k))
            _, _ -> case stripCodegenWrappers a, go b of
              NeutralExpr (Lit (LitInt k)), Just rb -> map (\o -> rb { off = o }) (checkRange (k + rb.off))
              _, _ -> Nothing
        NeutralExpr (PrimOp (Op2 (OpIntNum OpSubtract) a b)) ->
          case go a, stripCodegenWrappers b of
            Just ra, NeutralExpr (Lit (LitInt k)) -> map (\o -> ra { off = o }) (checkRange (ra.off - k))
            _, _ -> Nothing
        _ -> Nothing
  in go expr

resolveAffineOffsetWith
  :: String
  -> String
  -> Set.Set String
  -> Map.Map String CountedOffset
  -> Map.Map String CountedAffineIdx
  -> NeutralExpr
  -> Maybe CountedAffineIdx
resolveAffineOffsetWith currentMod idxVar invariantIntVars idxAliases affineAliases expr =
  let matchMul e = case stripCodegenWrappers e of
        NeutralExpr (PrimOp (Op2 (OpIntNum OpMultiply) a b)) -> Just (Tuple a b)
        NeutralExpr (App fn args)
          | directCallName currentMod fn == Just "Data_Semiring_intMul"
          , [ a, b ] <- NonEmptyArray.toArray args -> Just (Tuple a b)
        NeutralExpr (UncurriedApp fn [ a, b ])
          | directCallName currentMod fn == Just "Data_Semiring_intMul" -> Just (Tuple a b)
        _ -> Nothing
      isInvVar e = case localVarName e of
        Just nm | Set.member nm invariantIntVars -> Just nm
        _ -> Nothing
      matchRowMul e = do
        Tuple a b <- matchMul e
        r <- isInvVar a
        s <- isInvVar b
        pure (Tuple r s)
      matchColMul e = do
        Tuple a b <- matchMul e
        case resolveCountedOffsetWith idxVar invariantIntVars idxAliases a, isInvVar b of
          Just co, Just s | isNothing co.base -> Just { strideVar: s, off: co.off }
          _, _ -> case isInvVar a, resolveCountedOffsetWith idxVar invariantIntVars idxAliases b of
            Just s, Just co | isNothing co.base -> Just { strideVar: s, off: co.off }
            _, _ -> Nothing
  in case stripCodegenWrappers expr of
    NeutralExpr (Local _ _) -> localVarName expr >>= \nm -> Map.lookup nm affineAliases
    NeutralExpr (PrimOp (Op2 (OpIntNum OpAdd) a b)) ->
      case matchRowMul a, resolveCountedOffsetWith idxVar invariantIntVars idxAliases b of
        Just (Tuple rowVar strideVar), Just co | isNothing co.base -> Just (AffRowMajor { rowVar, strideVar, off: co.off })
        _, _ -> case resolveCountedOffsetWith idxVar invariantIntVars idxAliases a, matchRowMul b of
          Just co, Just (Tuple rowVar strideVar) | isNothing co.base -> Just (AffRowMajor { rowVar, strideVar, off: co.off })
          _, _ -> case matchColMul a, isInvVar b of
            Just cm, Just colVar -> Just (AffColMajor { strideVar: cm.strideVar, colVar, off: cm.off })
            _, _ -> case isInvVar a, matchColMul b of
              Just colVar, Just cm -> Just (AffColMajor { strideVar: cm.strideVar, colVar, off: cm.off })
              _, _ -> Nothing
    _ -> Nothing

resolveAffineOffset :: String -> CountedLoopBounds -> NeutralExpr -> Maybe CountedAffineIdx
resolveAffineOffset currentMod clb = resolveAffineOffsetWith currentMod clb.idxVar clb.invariantIntVars clb.idxAliases clb.affineAliases

countedUsizeExpr :: CountedLoopBounds -> Int -> String
countedUsizeExpr clb off
  | off == 0 = clb.usizeVar
  | off > 0 = clb.usizeVar <> " + " <> show off
  | otherwise = clb.usizeVar <> " - " <> show (-off)
