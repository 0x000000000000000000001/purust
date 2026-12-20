-- | Scope-preserving Let transformations for direct lambda lowering and Perceus reuse:
-- | 1. Float `Let x (Let y v1 v2) body` -> `Let y v1 (Let x v2 body)` when `v2` is a lambda,
-- |    exposing curried/partially-applied local helpers to direct `fn` lowering.
-- | 2. Narrow `Let x abs (Let y rhs tail)` -> `Let y (Let x abs rhs) tail` when `x` is dead
-- |    in `tail` and captures a variable still live in `tail`, dropping the closure before
-- |    `tail` runs so Perceus in-place reuse sees refcount == 1.
-- | 3. Sink pure `Let x abs (Branch bs def)` into the single branch arm that references `x`.
module Purust.CodeGen.Expr.LetScope
  ( floatLetRhsLambda
  , tightenDeadClosureLet
  , sinkPureAbsIntoBranch
  ) where

import Prelude
import Data.Array as Array
import Data.Array.NonEmpty as NonEmptyArray
import Data.Map as Map
import Data.Maybe (Maybe(..))
import Data.Set as Set
import PureScript.Backend.Optimizer.CoreFn (Ident)
import PureScript.Backend.Optimizer.Semantics (NeutralExpr(..))
import PureScript.Backend.Optimizer.Syntax (BackendSyntax(..), Level, Pair(..))
import Purust.CodeGen.Ir.Simplify (expandLocalFnCaptures)
import Purust.CodeGen.TypeRepr (freeVariables, isEffectNode, localIdentOf, stripCodegenWrappers)

isPureAbs :: NeutralExpr -> Boolean
isPureAbs e = case stripCodegenWrappers e of
  NeutralExpr (Abs _ _) -> true
  NeutralExpr (UncurriedAbs _ _) -> true
  _ -> false

innerIsPureAbs :: Int -> NeutralExpr -> Boolean
innerIsPureAbs depth _ | depth > 8 = false
innerIsPureAbs depth e = case stripCodegenWrappers e of
  NeutralExpr (Abs _ _) -> true
  NeutralExpr (UncurriedAbs _ _) -> true
  NeutralExpr (Let _ _ v b) -> not (isEffectNode v) && innerIsPureAbs (depth + 1) b
  _ -> false

-- | Float `Let x (Let y v1 v2) body` -> `Let y v1 (Let x v2 body)` when `v2`
-- | (after any further pure Lets) is a pure lambda, preserving outer `Typed`.
floatLetRhsLambda
  :: forall r
   . Map.Map String { captures :: Array String | r }
  -> Maybe Ident
  -> Level
  -> NeutralExpr
  -> NeutralExpr
  -> Maybe NeutralExpr
floatLetRhsLambda localDirectFns mbId lvl val body =
  let xName = localIdentOf mbId lvl
      rewrap tyMb inner = case tyMb of
        Just ty -> NeutralExpr (Typed ty inner)
        Nothing -> inner
      extract e = case e of
        NeutralExpr (Typed ty (NeutralExpr (Let yId yLvl v1 v2))) ->
          Just { tyMb: Just ty, yId, yLvl, v1, v2 }
        NeutralExpr (Let yId yLvl v1 v2) ->
          Just { tyMb: Nothing, yId, yLvl, v1, v2 }
        _ -> Nothing
  in case extract val of
    Just { tyMb, yId, yLvl, v1, v2 }
      | not (isEffectNode v1)
      , innerIsPureAbs 0 v2 ->
          let yName = localIdentOf yId yLvl
              bodyFvs = expandLocalFnCaptures localDirectFns (freeVariables body)
          in if yName /= xName && not (Set.member yName bodyFvs) then
               Just (NeutralExpr (Let yId yLvl v1 (NeutralExpr (Let mbId lvl (rewrap tyMb v2) body))))
             else Nothing
    _ -> Nothing

-- | Narrow the lexical lifetime of a pure closure `Let` (and any immediately
-- | following pure closure `Let`s that also die in `tail`) into the RHS of the
-- | next non-lambda `Let` when the closure captures a variable live in `tail`.
tightenDeadClosureLet
  :: forall r
   . Map.Map String { captures :: Array String | r }
  -> Maybe Ident
  -> Level
  -> NeutralExpr
  -> NeutralExpr
  -> Maybe NeutralExpr
tightenDeadClosureLet localDirectFns mbId lvl val body =
  if not (isPureAbs val) then Nothing
  else
    let xName = localIdentOf mbId lvl
        fvsOf e = expandLocalFnCaptures localDirectFns (freeVariables e)
        extractTypedLet e = case e of
          NeutralExpr (Typed ty (NeutralExpr (Let yId yLvl v b))) ->
            Just { tyMb: Just ty, yId, yLvl, v, b }
          NeutralExpr (Let yId yLvl v b) ->
            Just { tyMb: Nothing, yId, yLvl, v, b }
          _ -> Nothing
        rewrap tyMb inner = case tyMb of
          Just ty -> NeutralExpr (Typed ty inner)
          Nothing -> inner
        collect depth seenNames midLets curExpr =
          if depth >= 4 then Nothing
          else case extractTypedLet curExpr of
            Nothing -> Nothing
            Just { tyMb, yId, yLvl, v, b } ->
              let yName = localIdentOf yId yLvl
              in if yName == "_" || Set.member yName seenNames then Nothing
                 else if isPureAbs v then
                   -- Intermediate pure closure: keep scanning only if unwrapped (no outer Typed).
                   case tyMb of
                     Nothing ->
                       collect (depth + 1) (Set.insert yName seenNames)
                         (Array.snoc midLets { mbId: yId, lvl: yLvl, name: yName, val: v }) b
                     Just _ -> Nothing
                 else if innerIsPureAbs 0 v then
                   -- Do not wrap into a Let-wrapped lambda (would fight floatLetRhsLambda).
                   Nothing
                 else
                   let tailFvs = fvsOf b
                       allClosureNames = Array.cons xName (map _.name midLets)
                       noneInTail = Array.all (\nm -> not (Set.member nm tailFvs)) allClosureNames
                   in if not noneInTail then Nothing
                      else
                        let usedInPrefix =
                              Set.member xName (fvsOf v)
                                || Array.any (\ml -> Set.member xName (fvsOf ml.val)) midLets
                            closureCaptures =
                              Array.foldl (\acc ml -> Set.union acc (fvsOf ml.val)) (fvsOf val) midLets
                            sharesLiveWithTail = not (Set.isEmpty (Set.intersection closureCaptures tailFvs))
                        in if usedInPrefix && sharesLiveWithTail then
                             let innerRhs = NeutralExpr (Let mbId lvl val
                                   (Array.foldr (\ml acc -> NeutralExpr (Let ml.mbId ml.lvl ml.val acc)) v midLets))
                             in Just (rewrap tyMb (NeutralExpr (Let yId yLvl innerRhs b)))
                           else Nothing
    in if xName == "_" then Nothing
       else collect 0 (Set.singleton xName) [] body

-- | Sink a pure closure `Let x abs (Branch bs def)` into the single branch arm
-- | where `x` is referenced, when `x` is not used in any branch condition.
sinkPureAbsIntoBranch
  :: forall r
   . Map.Map String { captures :: Array String | r }
  -> Maybe Ident
  -> Level
  -> NeutralExpr
  -> NeutralExpr
  -> Maybe NeutralExpr
sinkPureAbsIntoBranch localDirectFns mbId lvl val body =
  if not (isPureAbs val) then Nothing
  else
    let xName = localIdentOf mbId lvl
        mentions e = Set.member xName (expandLocalFnCaptures localDirectFns (freeVariables e))
        extractBranch e = case e of
          NeutralExpr (Typed ty (NeutralExpr (Branch bs def))) -> Just { tyMb: Just ty, bs, def }
          NeutralExpr (Branch bs def) -> Just { tyMb: Nothing, bs, def }
          _ -> Nothing
        rewrap tyMb inner = case tyMb of
          Just ty -> NeutralExpr (Typed ty inner)
          Nothing -> inner
    in if xName == "_" then Nothing
       else case extractBranch body of
         Nothing -> Nothing
         Just { tyMb, bs, def } ->
           let bsArr = NonEmptyArray.toArray bs
               usedInCond = Array.any (\(Pair c _) -> mentions c) bsArr
           in if usedInCond then Nothing
              else
                let armHits = Array.mapWithIndex (\i (Pair _ a) -> if mentions a then Just i else Nothing) bsArr
                    hitIndices = Array.catMaybes armHits
                    inDef = mentions def
                    totalHits = Array.length hitIndices + (if inDef then 1 else 0)
                in if totalHits /= 1 then Nothing
                   else if inDef then
                     Just (rewrap tyMb (NeutralExpr (Branch bs (NeutralExpr (Let mbId lvl val def)))))
                   else case Array.head hitIndices of
                     Just targetIdx ->
                       let bsArr' = Array.mapWithIndex (\i p@(Pair c a) ->
                             if i == targetIdx then Pair c (NeutralExpr (Let mbId lvl val a)) else p) bsArr
                       in map (\bs' -> rewrap tyMb (NeutralExpr (Branch bs' def))) (NonEmptyArray.fromArray bsArr')
                     Nothing -> Nothing
