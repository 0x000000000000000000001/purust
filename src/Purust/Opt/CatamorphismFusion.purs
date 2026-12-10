-- | General catamorphism-producer deforestation (hylomorphism fusion).
-- |
-- | Recognizes pure total structural catamorphisms `eval :: T -> Int` over a
-- | module-local recursive ADT `T` and closed pure producer families returning
-- | `T` directly or wrapped in standard containers (`Either`, `Maybe`, `Tuple`).
-- | Synthesizes specialized workers replacing `T` with `Int` and every `T`
-- | constructor with `eval`'s algebra, eliminating intermediate ADT allocation
-- | while preserving original bindings intact.
module Purust.Opt.CatamorphismFusion
  ( optimizeCatamorphismFusion
  ) where

import Prelude
import Data.Array as Array
import Data.Foldable (foldMap, foldl)
import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (Maybe(..))
import Data.Newtype (unwrap)
import Data.Set (Set)
import Data.Set as Set
import Data.String as String
import Data.String.Pattern (Pattern(..), Replacement(..))
import Data.Tuple (Tuple(..), fst, snd)
import PureScript.Backend.Optimizer.Convert (BackendBindingGroup, BackendModule)
import PureScript.Backend.Optimizer.CoreFn (ExprType, Ident, ModuleName)
import PureScript.Backend.Optimizer.Semantics (NeutralExpr)
import Purust.Opt.CatamorphismFusion.Analysis (FusionPlan, closeReachable, recognizeConsumer)
import Purust.Opt.CatamorphismFusion.Producer (buildFusionPlan)
import Purust.Opt.CatamorphismFusion.Sites (rewriteExprWithPlans)

optimizeCatamorphismFusion
  :: (String -> String)
  -> Set String
  -> BackendModule
  -> { bindings :: Array (BackendBindingGroup Ident NeutralExpr)
     , arities :: Map String ExprType
     }
optimizeCatamorphismFusion sanitize reservedGlobals mod =
  let
    allBindings = Array.concatMap _.bindings mod.bindings
    recursiveSingle = Array.mapMaybe
      (\group -> case group.recursive, group.bindings of
        true, [ binding ] | not (Map.member (fst binding) mod.foreign) -> Just binding
        _, _ -> Nothing)
      mod.bindings
    consumers = Array.mapMaybe (\(Tuple name value) -> recognizeConsumer mod name value) recursiveSingle
  in
    if Array.null consumers then
      { bindings: mod.bindings, arities: Map.empty }
    else
      let
        existingNames = Set.union reservedGlobals $
          Set.fromFoldable (map (sanitize <<< unwrap <<< fst) allBindings <> map (sanitize <<< unwrap) (Array.fromFoldable (Map.keys mod.foreign)))
        built = foldl
          (\acc consumer ->
            case buildFusionPlan sanitize mod acc.reserved allBindings consumer of
              Nothing -> acc
              Just { plan, reserved } -> { reserved, plans: Array.snoc acc.plans plan })
          { reserved: existingNames, plans: [] }
          consumers
      in
        if Array.null built.plans then
          { bindings: mod.bindings, arities: Map.empty }
        else
          let
            rewritten = map
              (\group -> group
                { bindings = map (\(Tuple name value) ->
                    Tuple name (rewriteExprWithPlans mod.name built.plans value)) group.bindings
                })
              mod.bindings
            usedWorkers = foldMap (foldMap (_.used <<< snd) <<< _.bindings) rewritten
            emitted = Array.concatMap (collectReachableGroups sanitize mod.name mod.bindings usedWorkers) built.plans
            emittedGroups = map _.group emitted
            emittedArities = foldl (\m x -> Map.union x.arities m) Map.empty emitted
            originalGroups = map
              (\group -> group { bindings = map (\(Tuple name r) -> Tuple name r.expr) group.bindings })
              rewritten
          in
            if Array.null emittedGroups then
              { bindings: mod.bindings, arities: Map.empty }
            else
              { bindings: emittedGroups <> originalGroups
              , arities: emittedArities
              }

collectReachableGroups
  :: (String -> String)
  -> ModuleName
  -> Array (BackendBindingGroup Ident NeutralExpr)
  -> Set Ident
  -> FusionPlan
  -> Array { group :: BackendBindingGroup Ident NeutralExpr, arities :: Map String ExprType }
collectReachableGroups sanitize modName origGroups usedWorkers plan =
  let
    modPrefix = String.replaceAll (Pattern ".") (Replacement "_") (unwrap modName) <> "_"
    workerToOrig :: Map Ident Ident
    workerToOrig = Map.fromFoldable $
      map (\p -> Tuple p.info.worker p.info.name) (Array.fromFoldable (Map.values plan.allProducers))

    seedOrigs :: Array Ident
    seedOrigs = Array.mapMaybe (\w -> Map.lookup w workerToOrig) (Array.fromFoldable usedWorkers)

    reachable :: Set Ident
    reachable = closeReachable plan.allProducers (Set.fromFoldable seedOrigs) seedOrigs
  in
    if Set.isEmpty reachable then
      []
    else
      Array.mapMaybe
        (\group ->
          let
            cloned = Array.mapMaybe
              (\(Tuple origName _) ->
                if Set.member origName reachable then
                  map (\p -> { binding: Tuple p.info.worker p.binding, key: modPrefix <> sanitize (unwrap p.info.worker), ty: p.info.workerType }) (Map.lookup origName plan.allProducers)
                else
                  Nothing)
              group.bindings
          in
            if Array.null cloned then Nothing
            else Just
              { group: { recursive: group.recursive, bindings: map _.binding cloned }
              , arities: Map.fromFoldable (map (\c -> Tuple c.key c.ty) cloned)
              })
        origGroups
