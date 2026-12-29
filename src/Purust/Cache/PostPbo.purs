-- | Whole-program Post-PBO `Purlog.Demand` stage and incremental wake-up
-- | coordinator for cached Release builds.
module Purust.Cache.PostPbo
  ( FreshOptEntry
  , EmittedEntry
  , runStandardOptimizeAndGenerate
  , runPostPboOptimizeAndGenerate
  ) where

import Prelude

import Data.Array as Array
import Data.Either (Either(..))
import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe)
import Data.Newtype (unwrap)
import Data.Set (Set)
import Data.Set as Set
import Data.Traversable (for_)
import Data.Tuple (Tuple(..))
import Effect (Effect)
import Effect.Aff (Aff, runAff_)
import Effect.Class (liftEffect)
import Effect.Exception as Exception
import Effect.Ref (Ref)
import Effect.Ref as Ref
import Data.List (List)
import PureScript.Backend.Optimizer.Builder (BuildObservation, JobScheduler, buildModulesParallelWithBindingLookupAndProfile)
import PureScript.Backend.Optimizer.Convert (BackendImplementations, BackendModule)
import PureScript.Backend.Optimizer.CoreFn (Ann, Module(..), ModuleName(..))
import PureScript.Backend.Optimizer.Semantics (InlineDirectiveMap, OptimizationProfile(..))
import PureScript.Backend.Optimizer.Semantics.Foreign (coreForeignSemantics)
import Purust.Analysis.PurlogDemand
  ( computePurlogDemand
  , extractBackendDeclRefs
  , formatPostPboDemandSummary
  , isCachedPostPboSound
  , pruneBackendModuleWithDemand
  )
import Purust.Cache.Store (LoadedEntry, PreloadedBuild)
import Purust.Cache.Wire (emptyHeaderModule)
import Purust.Emission (withEffectEmitter)
import Purust.EmitModule (CrossModState, EmitEnv, EmittedModuleResult, ModuleInput, computeModuleCross, emptyCrossModState, generateModuleRust, mergeCrossModState)
import Purust.Parallel as Parallel
import Purust.Threading.Reachability (ModuleReachabilitySummary, ValueRef)

type FreshOptEntry =
  { coreFnMod :: Module Ann
  , backendMod :: BackendModule
  , externalCross :: CrossModState
  , modCross :: CrossModState
  }

type EmittedEntry =
  { res :: EmittedModuleResult
  , backend :: BackendModule
  , modCross :: CrossModState
  , coreFn :: Module Ann
  , postPboRefs :: Map String (Array ValueRef)
  , postPboWhole :: Boolean
  , postPboLive :: Set String
  , postPboExt :: Set String
  }

-- | Standard single-stage PBO + Rust codegen path (used for `--dev`, `--lib`,
-- | and `PURUST_NO_POST_PBO_DEMAND=1`).
runStandardOptimizeAndGenerate
  :: { jobs :: Int
     , devMode :: Boolean
     , tracePhases :: Boolean
     , rewriteLimit :: Int
     , directives :: InlineDirectiveMap
     , preloaded :: PreloadedBuild
     , prepareFresh :: Module Ann -> Aff (Module Ann)
     , loadCachedImpls :: String -> Effect BackendImplementations
     , observer :: BuildObservation Aff
     , onReuse :: Unit -> Module Ann -> BackendModule -> Aff Unit
     , scheduler :: JobScheduler Aff
     , emitEnv :: EmitEnv
     , crossRef :: Ref CrossModState
     , lookupOrReadInput :: Module Ann -> Effect ModuleInput
     , publish :: EmittedEntry -> Effect Unit
     , logProgress :: String -> Effect Unit
     , modulesList :: List (Module Ann)
     }
  -> Aff Unit
runStandardOptimizeAndGenerate cfg =
  let
    generate { coreFnMod, backendMod, externalCross, modCross } = do
      inp <- cfg.lookupOrReadInput coreFnMod
      res <- generateModuleRust cfg.emitEnv inp coreFnMod backendMod externalCross
      pure { res, backend: backendMod, modCross, coreFn: coreFnMod, postPboRefs: Map.empty, postPboWhole: true, postPboLive: Set.empty, postPboExt: Set.empty }
  in
    withEffectEmitter cfg.jobs generate cfg.publish \enqueue ->
      buildModulesParallelWithBindingLookupAndProfile
        (if cfg.devMode then Dev else Release)
        Nothing
        cfg.preloaded.restoredHeaders
        cfg.preloaded.schedulingHints
        cfg.prepareFresh
        (Just cfg.loadCachedImpls)
        (Just cfg.observer)
        (\_ m b -> cfg.onReuse unit m b)
        { jobs: cfg.jobs, scheduler: cfg.scheduler, onStats: Nothing }
        { directives: cfg.directives
        , rewriteLimit: cfg.rewriteLimit
        , analyzeCustom: \_ _ -> Nothing
        , foreignSemantics: coreForeignSemantics
        , traceIdents: Set.empty
        , onPrepareModule: \_ mod@(Module m) -> do
            when cfg.tracePhases $ liftEffect $ cfg.logProgress ("[purust] optimize " <> unwrap m.name)
            pure mod
        , onSkipModule: \_ _ -> pure Nothing
        , onCodegenModule: \_ coreFnMod backendMod _ -> do
            curCross <- if cfg.devMode then pure emptyCrossModState else liftEffect $ Ref.read cfg.crossRef
            modCross <- if cfg.devMode then pure emptyCrossModState else do
              let mc = computeModuleCross cfg.emitEnv curCross coreFnMod backendMod
              liftEffect $ Ref.modify_ (mergeCrossModState mc) cfg.crossRef
              pure mc
            enqueue { coreFnMod, backendMod, externalCross: curCross, modCross }
        }
        cfg.modulesList

-- | Run Release PBO optimization, solve whole-program Post-PBO `Purlog.Demand`
-- | across fresh and restored modules (waking up any cached crate whose live or
-- | exported set grew), prune unreachable post-PBO bindings, and emit Rust in parallel.
runPostPboOptimizeAndGenerate
  :: { jobs :: Int
     , mainModule :: String
     , verbose :: Boolean
     , tracePhases :: Boolean
     , rewriteLimit :: Int
     , orderedNames :: Array String
     , directives :: InlineDirectiveMap
     , preloaded :: PreloadedBuild
     , prepareFresh :: Module Ann -> Aff (Module Ann)
     , loadCachedImpls :: String -> Effect BackendImplementations
     , observer :: BuildObservation Aff
     , onReuse :: Unit -> Module Ann -> BackendModule -> Aff Unit
     , scheduler :: JobScheduler Aff
     , emitEnv :: EmitEnv
     , crossRef :: Ref CrossModState
     , restoredRef :: Ref (Map String LoadedEntry)
     , baseReachFor :: String -> Maybe ModuleReachabilitySummary
     , lookupOrReadInput :: Module Ann -> Effect ModuleInput
     , publish :: EmittedEntry -> Effect Unit
     , logProgress :: String -> Effect Unit
     , modulesList :: List (Module Ann)
     }
  -> Aff Unit
runPostPboOptimizeAndGenerate cfg = do
  -- Stage 1: Parallel PBO optimization (collects optimized BackendModules).
  freshOptRef <- liftEffect $ Ref.new (Map.empty :: Map String FreshOptEntry)
  buildModulesParallelWithBindingLookupAndProfile
    Release
    Nothing
    cfg.preloaded.restoredHeaders
    cfg.preloaded.schedulingHints
    cfg.prepareFresh
    (Just cfg.loadCachedImpls)
    (Just cfg.observer)
    (\_ m b -> cfg.onReuse unit m b)
    { jobs: cfg.jobs, scheduler: cfg.scheduler, onStats: Nothing }
    { directives: cfg.directives
    , rewriteLimit: cfg.rewriteLimit
    , analyzeCustom: \_ _ -> Nothing
    , foreignSemantics: coreForeignSemantics
    , traceIdents: Set.empty
    , onPrepareModule: \_ mod@(Module m) -> do
        when cfg.tracePhases $ liftEffect $ cfg.logProgress ("[purust] optimize " <> unwrap m.name)
        pure mod
    , onSkipModule: \_ _ -> pure Nothing
    , onCodegenModule: \_ coreFnMod backendMod _ -> do
        curCross <- liftEffect $ Ref.read cfg.crossRef
        let modCross = computeModuleCross cfg.emitEnv curCross coreFnMod backendMod
        liftEffect do
          Ref.modify_ (mergeCrossModState modCross) cfg.crossRef
          Ref.modify_ (Map.insert (unwrap backendMod.name) { coreFnMod, backendMod, externalCross: curCross, modCross }) freshOptRef
    }
    cfg.modulesList

  -- Stage 2: Whole-program Post-PBO Purlog.Demand over BackendModules
  -- (with incremental wake-up soundness for previously pruned cached crates).
  let
    solvePostPbo freshRefsMap restMap =
      let
        summaries = Array.mapMaybe (\name ->
          map (\base ->
            case Map.lookup name freshRefsMap of
              Just refs -> base { declRefs = refs }
              Nothing -> case Map.lookup name restMap of
                Just entry | not (Map.isEmpty entry.meta.postPboDeclRefs) ->
                  base { declRefs = entry.meta.postPboDeclRefs }
                _ -> base
          ) (cfg.baseReachFor name)
        ) cfg.orderedNames
      in
        computePurlogDemand cfg.mainModule summaries

  freshOpt0 <- liftEffect $ Ref.read freshOptRef
  restored0 <- liftEffect $ Ref.read cfg.restoredRef
  freshRefsArr0 <- liftEffect $ Parallel.parMapEffect cfg.jobs (\(Tuple name opt) ->
    pure (Tuple name (extractBackendDeclRefs opt.backendMod))
  ) (Map.toUnfoldable freshOpt0 :: Array _)
  let freshRefs0 = Map.fromFoldable freshRefsArr0
      postPboDemand0 = solvePostPbo freshRefs0 restored0
      wokenNames = Array.mapMaybe (\(Tuple name entry) ->
        if isCachedPostPboSound postPboDemand0 name entry.meta then Nothing else Just name
      ) (Map.toUnfoldable restored0 :: Array _)

  { freshOptFinal, freshRefsFinal, postPboDemand } <-
    if Array.null wokenNames then
      pure { freshOptFinal: freshOpt0, freshRefsFinal: freshRefs0, postPboDemand: postPboDemand0 }
    else do
      let wokenSet = Set.fromFoldable wokenNames
          restoredKept = Map.filterKeys (\k -> not (Set.member k wokenSet)) restored0
          skipHeaders = Map.union
            (Map.fromFoldable (map (\(Tuple n o) -> Tuple n o.backendMod) (Map.toUnfoldable freshOpt0 :: Array _)))
            (Map.fromFoldable (map (\(Tuple n e) ->
              Tuple n (fromMaybe (emptyHeaderModule (ModuleName n) e.meta.directives) (Map.lookup n cfg.preloaded.restoredHeaders))
            ) (Map.toUnfoldable restoredKept :: Array _)))
          loadImplsWake owner = case Map.lookup owner freshOpt0 of
            Just o -> pure o.backendMod.implementations
            Nothing -> cfg.loadCachedImpls owner
      liftEffect $ Ref.write restoredKept cfg.restoredRef
      wakePool <- liftEffect $ Parallel.newJobPool cfg.jobs
      let wakeScheduler =
            { fork: \job -> liftEffect $ Parallel.forkRaw wakePool $ runAff_
                (case _ of
                  Left err -> Parallel.failJob wakePool (Exception.message err)
                  Right done -> Parallel.completeJob wakePool done)
                (job unit)
            , await: liftEffect $ Parallel.awaitJob wakePool
            }
      buildModulesParallelWithBindingLookupAndProfile
        Release
        Nothing
        skipHeaders
        Map.empty
        cfg.prepareFresh
        (Just loadImplsWake)
        Nothing
        (\_ _ _ -> pure unit)
        { jobs: cfg.jobs, scheduler: wakeScheduler, onStats: Nothing }
        { directives: cfg.directives
        , rewriteLimit: cfg.rewriteLimit
        , analyzeCustom: \_ _ -> Nothing
        , foreignSemantics: coreForeignSemantics
        , traceIdents: Set.empty
        , onPrepareModule: \_ mod -> pure mod
        , onSkipModule: \_ (Module m) -> pure (Map.lookup (unwrap m.name) skipHeaders)
        , onCodegenModule: \_ coreFnMod backendMod _ -> do
            curCross <- liftEffect $ Ref.read cfg.crossRef
            let modCross = computeModuleCross cfg.emitEnv curCross coreFnMod backendMod
            liftEffect do
              Ref.modify_ (mergeCrossModState modCross) cfg.crossRef
              Ref.modify_ (Map.insert (unwrap backendMod.name) { coreFnMod, backendMod, externalCross: curCross, modCross }) freshOptRef
        }
        cfg.modulesList
      freshOpt1 <- liftEffect $ Ref.read freshOptRef
      restored1 <- liftEffect $ Ref.read cfg.restoredRef
      wokenRefsArr <- liftEffect $ Parallel.parMapEffect cfg.jobs (\name ->
        case Map.lookup name freshOpt1 of
          Just opt -> pure (Just (Tuple name (extractBackendDeclRefs opt.backendMod)))
          Nothing -> pure Nothing
      ) wokenNames
      let freshRefs1 = Map.union (Map.fromFoldable (Array.catMaybes wokenRefsArr)) freshRefs0
          postPboDemand1 = solvePostPbo freshRefs1 restored1
      pure { freshOptFinal: freshOpt1, freshRefsFinal: freshRefs1, postPboDemand: postPboDemand1 }

  when (postPboDemand.enabled && cfg.verbose) $
    liftEffect $ cfg.logProgress (formatPostPboDemandSummary postPboDemand)

  -- Stage 3: Prune BackendModules with post-PBO demand and emit Rust in parallel.
  emittedArr <- liftEffect $ Parallel.parMapEffect cfg.jobs (\(Tuple name opt) -> do
    let pruned = pruneBackendModuleWithDemand postPboDemand opt.coreFnMod opt.backendMod
        rawRefs = fromMaybe Map.empty (Map.lookup name freshRefsFinal)
        isWhole = not postPboDemand.enabled || Set.member name postPboDemand.wholeReachableMods
        liveDecls = fromMaybe Set.empty (Map.lookup name postPboDemand.reachableDeclsByMod)
        extDecls = fromMaybe Set.empty (Map.lookup name postPboDemand.extDemandedByMod)
    inp <- cfg.lookupOrReadInput pruned.coreFnMod
    res <- generateModuleRust cfg.emitEnv inp pruned.coreFnMod pruned.backendMod opt.externalCross
    pure { res, backend: opt.backendMod, modCross: opt.modCross, coreFn: pruned.coreFnMod, postPboRefs: rawRefs, postPboWhole: isWhole, postPboLive: liveDecls, postPboExt: extDecls }
  ) (Map.toUnfoldable freshOptFinal :: Array _)
  liftEffect $ for_ emittedArr cfg.publish
