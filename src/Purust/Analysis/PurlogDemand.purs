-- | Whole-program Release declaration reachability, cross-module companion
-- | demand, and single-caller multiplicity analysis powered by shared
-- | `Purlog.Demand` (100 % pure PureScript, zero-FFI SoA semi-naive Datalog).
-- |
-- | Runs only in `--release` with `--main <Module>` (never in `--dev` or `--lib`).
module Purust.Analysis.PurlogDemand
  ( PurlogDemandResult
  , PurlogDemandStats
  , emptyPurlogDemand
  , computePurlogDemand
  , demandHashForModule
  , formatDemandSummary
  , formatPostPboDemandSummary
  , matchesDemandTag
  , applyDemandTag
  , tagMonoSigMap
  , pruneModuleWithDemand
  , extractBackendDeclRefs
  , pruneBackendModuleWithDemand
  , isCachedPostPboSound
  ) where

import Prelude

import Data.Array as Array
import Data.Foldable (foldl)
import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe)
import Data.Newtype (unwrap)
import Data.Set (Set)
import Data.Set as Set
import Data.String as String
import Data.String.Pattern (Pattern(..), Replacement(..))
import Data.Tuple (Tuple(..))
import PureScript.Backend.Optimizer.Convert (BackendModule)
import PureScript.Backend.Optimizer.CoreFn
  ( Ann
  , Bind(..)
  , Binding(..)
  , Expr(..)
  , Ident(..)
  , Module(..)
  , Qualified(..)
  )
import PureScript.Backend.Optimizer.Semantics (NeutralExpr(..))
import PureScript.Backend.Optimizer.Syntax (BackendAccessor(..), BackendSyntax(..))
import Purlog.Demand
  ( DemandResult
  , DemandStats
  , ModuleFacts
  , defaultPolicy
  , emptyDemand
  , solveDemand
  )
import Purust.Cache.Bin as Bin
import Purust.CodeGen.TypeRepr.Names (sanitizeIdentPure)
import Purust.Threading.Reachability (ModuleReachabilitySummary, ValueRef)

type PurlogDemandStats = DemandStats

type PurlogDemandResult = DemandResult

emptyPurlogDemand :: PurlogDemandResult
emptyPurlogDemand = emptyDemand

modKeyOf :: String -> String
modKeyOf = String.replaceAll (Pattern ".") (Replacement "_")

-- | Core runtime/prelude modules whose helpers may be synthesized directly by
-- | PBO or Rust codegen when the module itself becomes reachable.
intrinsicWholeOnReachMods :: Set String
intrinsicWholeOnReachMods = Set.fromFoldable
  [ "Control.Applicative"
  , "Control.Apply"
  , "Control.Bind"
  , "Control.Category"
  , "Control.Monad"
  , "Control.Monad.Rec.Class"
  , "Control.Monad.ST.Internal"
  , "Control.Monad.ST.Ref"
  , "Control.Monad.ST.Uncurried"
  , "Control.Semigroupoid"
  , "Data.Argonaut.Decode.Internal.Record"
  , "Data.Array.ST"
  , "Data.Array.ST.Partial"
  , "Data.Boolean"
  , "Data.Bounded"
  , "Data.Char"
  , "Data.Either"
  , "Data.Eq"
  , "Data.EuclideanRing"
  , "Data.Float32"
  , "Data.Function"
  , "Data.Functor"
  , "Data.HeytingAlgebra"
  , "Data.Int"
  , "Data.Int.Bits"
  , "Data.Lazy"
  , "Data.Maybe"
  , "Data.Number"
  , "Data.Ord"
  , "Data.Ordering"
  , "Data.Ring"
  , "Data.Semigroup"
  , "Data.Semiring"
  , "Data.String.CodeUnits"
  , "Data.String.Common"
  , "Data.String.Regex"
  , "Data.String.Unsafe"
  , "Data.Tuple"
  , "Data.Unit"
  , "Effect"
  , "Effect.Aff"
  , "Effect.Exception"
  , "Effect.Ref"
  , "Effect.Uncurried"
  , "Effect.Unsafe"
  , "Foreign.Object.ST"
  , "Partial.Unsafe"
  , "Record.Builder"
  , "Record.Unsafe"
  , "Record.Unsafe.Union"
  , "Unsafe.Coerce"
  ]

-- | Specific helpers synthesized by codegen/opt passes when a larger stdlib
-- | module becomes reachable (without disabling dead-code pruning of its other
-- | unused bindings).
conditionalStdlibHelpers :: Map String (Array String)
conditionalStdlibHelpers = Map.fromFoldable
  [ Tuple "Data.List" [ "reverse", "filter", "length", "sortBy", "groupBy", "zipWith" ]
  , Tuple "Data.List.Types" [ "Cons", "Nil", "listMap", "functorList", "foldableList", "traversableList" ]
  , Tuple "Data.Map.Internal" [ "empty", "functorMap", "foldableMap" ]
  , Tuple "Control.Monad.State.Trans" [ "applicativeStateT", "applyStateT", "monadStateT", "bindStateT", "functorStateT", "monadStateStateT" ]
  , Tuple "Data.Foldable" [ "foldl", "foldr", "foldMap", "foldMapDefaultL", "foldMapDefaultR", "foldM", "all", "any", "foldableArray", "foldlArray", "foldrArray" ]
  , Tuple "Data.FoldableWithIndex" [ "foldlWithIndex", "foldrWithIndex", "foldableWithIndexArray" ]
  , Tuple "Data.Traversable" [ "traverse", "sequence", "scanl", "traversableArray", "traverseArrayImpl" ]
  , Tuple "Data.TraversableWithIndex" [ "traverseWithIndex", "traverseWithIndexDefault", "traversableWithIndexArray" ]
  , Tuple "Data.FunctorWithIndex" [ "mapWithIndex", "mapWithIndexArray", "functorWithIndexArray" ]
  , Tuple "Data.Unfoldable" [ "unfoldr", "unfoldrArrayImpl", "replicate", "unfoldableArray" ]
  , Tuple "Data.Unfoldable1" [ "unfoldable1Array" ]
  , Tuple "Data.Enum" [ "enumFromTo", "enumInt", "fromEnum", "toEnum", "charToEnum", "toCharCode" ]
  ]

-- | Extra whole-module dependencies required by codegen runtime helpers when
-- | a specific module is reached (e.g. `emitMapRuntimeHelpers` in `Data.Map.Internal`).
-- | Note: `Data.List.Types` and `Data.NonEmpty` constructors are always kept and
-- | synthesized `Data.List.Types` helpers are rooted selectively above, avoiding
-- | pulling hundreds of KB of unused `NonEmptyList` instances.
conditionalWholeDeps :: Map String (Array String)
conditionalWholeDeps = Map.fromFoldable
  [ Tuple "Data.Map.Internal" [ "Data.Tuple", "Data.Maybe", "Data.Ord", "Data.Ordering" ]
  , Tuple "Control.Monad.State.Trans" [ "Data.Identity", "Data.Tuple" ]
  ]

-- | Solve whole-program declaration reachability, cross-module export demand,
-- | and live single-caller multiplicity via shared `Purlog.Demand.solveDemand`.
computePurlogDemand :: String -> Array ModuleReachabilitySummary -> PurlogDemandResult
computePurlogDemand mainModule summaries =
  let
    modNameByKey = Map.fromFoldable (map (\s -> Tuple (modKeyOf s.name) s.name) summaries)
    sanToRawByMod = Map.fromFoldable $ map (\s ->
      let
        allNames = Array.fromFoldable (Map.keys s.declRefs) <> s.foreignNames <> s.exports
        m = foldl (\acc nm -> Map.insert (sanitizeIdentPure nm) nm acc) Map.empty allNames
      in Tuple s.name m
    ) summaries
    resolveRawIdent modName shortSym =
      case Map.lookup modName sanToRawByMod >>= Map.lookup shortSym of
        Just raw -> raw
        Nothing -> shortSym
    hasSpecDiscovery = Array.any (\s -> s.name == "Test.Spec.Discovery") summaries
    facts :: Array ModuleFacts
    facts = map (\s ->
      { name: s.name
      , exports: s.exports
      , foreignNames: s.foreignNames
      , declRefs: s.declRefs
      }
    ) summaries

    acc0 =
      { rootWholeMods: [] :: Array String
      , wholeOnReachMods: intrinsicWholeOnReachMods
      , modWholeTargets: [] :: Array { fromMod :: String, toMod :: String }
      , modHelperRefs: [] :: Array { fromMod :: String, target :: { mod :: String, ident :: String } }
      }

    collected = foldl (\acc s ->
      let
        unsplitFfi = not s.ffiSummary.canSplit
        -- Only mark an FFI-bearing module `wholeOnReach` when its `.rs` file
        -- could not be split/parsed cleanly. Parseable `.rs` files (`canSplit`)
        -- expose exact cross-module and same-module (`__ffi_self__`) helperRefs.
        wholeOnReach1 =
          if unsplitFfi then Set.insert s.name acc.wholeOnReachMods
          else acc.wholeOnReachMods
        unsplitTargets =
          if unsplitFfi then
            Array.mapMaybe (\mk -> map (\tMod -> { fromMod: s.name, toMod: tMod }) (Map.lookup mk modNameByKey)) s.ffiSummary.wholeCrates
          else []
        ffiTargets =
          if unsplitFfi then []
          else
            Array.concatMap (\exp ->
              let
                helperCrateSet = Set.fromFoldable (map _.modKey exp.helperRefs)
              in
                -- Only mark a referenced crate `whole` when the FFI uses a
                -- bare crate import without specific `Purs_Mod::sym` helperRefs.
                Array.mapMaybe (\mk ->
                  if Set.member mk helperCrateSet then Nothing
                  else map (\tMod -> { fromMod: s.name, toMod: tMod }) (Map.lookup mk modNameByKey)
                ) exp.crates
            ) s.ffiSummary.exports
        ffiHelpers =
          if unsplitFfi then []
          else
            Array.concatMap (\exp ->
              Array.mapMaybe (\hr ->
                map (\tMod ->
                  let pfx = hr.modKey <> "_"
                      shortSym = fromMaybe hr.sym (String.stripPrefix (Pattern pfx) hr.sym)
                      rawIdent = resolveRawIdent tMod shortSym
                  in { fromMod: s.name, target: { mod: tMod, ident: rawIdent } }
                ) (Map.lookup hr.modKey modNameByKey)
              ) exp.helperRefs
            ) s.ffiSummary.exports
        condTargets =
          case Map.lookup s.name conditionalWholeDeps of
            Just deps -> map (\dep -> { fromMod: s.name, toMod: dep }) deps
            Nothing -> []
        condHelpers =
          case Map.lookup s.name conditionalStdlibHelpers of
            Just hNames ->
              Array.mapMaybe (\hNm ->
                if Map.member hNm s.declRefs || Array.elem hNm s.foreignNames then
                  Just { fromMod: s.name, target: { mod: s.name, ident: hNm } }
                else Nothing
              ) hNames
            Nothing -> []
        specHelpers =
          if hasSpecDiscovery && s.name /= "Test.Spec.Discovery" && Array.elem "spec" s.exports then
            [ { fromMod: "Test.Spec.Discovery", target: { mod: s.name, ident: "spec" } } ]
          else []
      in
        { rootWholeMods: acc.rootWholeMods
        , wholeOnReachMods: wholeOnReach1
        , modWholeTargets: acc.modWholeTargets <> unsplitTargets <> ffiTargets <> condTargets
        , modHelperRefs: acc.modHelperRefs <> ffiHelpers <> condHelpers <> specHelpers
        }
    ) acc0 summaries

    policy = (defaultPolicy mainModule)
      { rootWholeMods = collected.rootWholeMods
      , wholeOnReachMods = collected.wholeOnReachMods
      , modWholeTargets = collected.modWholeTargets
      , modHelperRefs = collected.modHelperRefs
      }
  in
    solveDemand policy facts

-- | Stable per-module cache fingerprint capturing the module's live and
-- | externally demanded declaration sets so incremental cache hits stay sound.
demandHashForModule :: PurlogDemandResult -> String -> String
demandHashForModule demand modName =
  if not demand.enabled then
    "ALL"
  else if Set.member modName demand.wholeReachableMods then
    "WHOLE"
  else
    let
      live = Array.sort (Array.fromFoldable (fromMaybe Set.empty (Map.lookup modName demand.reachableDeclsByMod)))
      ext = Array.sort (Array.fromFoldable (fromMaybe Set.empty (Map.lookup modName demand.extDemandedByMod)))
    in
      if Array.null live && Array.null ext then
        "EMPTY"
      else
        Bin.sha256Utf8 (String.joinWith "," live <> "\x00" <> String.joinWith "," ext)

formatDemandSummary :: PurlogDemandResult -> String
formatDemandSummary demand =
  let st = demand.stats
  in "[purust] purlog demand: live=" <> show st.liveDecls <> "/" <> show st.totalDecls
       <> " dead=" <> show st.deadDecls <> " ext=" <> show st.liveExtDemanded
       <> " wholeMods=" <> show st.wholeMods

formatPostPboDemandSummary :: PurlogDemandResult -> String
formatPostPboDemandSummary demand =
  let st = demand.stats
  in "[purust] purlog post-pbo demand: live=" <> show st.liveDecls <> "/" <> show st.totalDecls
       <> " dead=" <> show st.deadDecls <> " ext=" <> show st.liveExtDemanded
       <> " wholeMods=" <> show st.wholeMods

matchesDemandTag :: PurlogDemandResult -> String -> String -> Boolean
matchesDemandTag demand modName monoSigHash =
  if not demand.enabled then not (String.contains (Pattern ":pl:") monoSigHash)
  else String.contains (Pattern (":pl:" <> demandHashForModule demand modName)) monoSigHash

applyDemandTag :: PurlogDemandResult -> String -> String -> String
applyDemandTag demand modName rawSig =
  let base = case String.indexOf (Pattern ":pl:") rawSig of
        Just i -> String.take i rawSig
        Nothing -> rawSig
  in if not demand.enabled then base else base <> ":pl:" <> demandHashForModule demand modName

tagMonoSigMap :: PurlogDemandResult -> Map String String -> Map String String
tagMonoSigMap demand sigs =
  if not demand.enabled then sigs
  else Map.fromFoldable (map (\(Tuple name sig) -> Tuple name (applyDemandTag demand name sig)) (Map.toUnfoldable sigs :: Array _))

isCtorExpr :: Expr Ann -> Boolean
isCtorExpr = case _ of
  ExprConstructor _ _ _ _ -> true
  ExprTypeApp _ inner _ -> isCtorExpr inner
  _ -> false

isCtorNeutralExpr :: NeutralExpr -> Boolean
isCtorNeutralExpr (NeutralExpr syn) = case syn of
  CtorDef _ _ _ _ -> true
  Typed _ inner -> isCtorNeutralExpr inner
  _ -> false

collectCoreFnCtorNames :: Array (Bind Ann) -> Set String
collectCoreFnCtorNames = foldl collectCtors Set.empty
  where
  collectCtors acc = case _ of
    NonRec (Binding _ (Ident nm) e) -> if isCtorExpr e then Set.insert nm acc else acc
    Rec bs -> foldl (\a (Binding _ (Ident nm) e) -> if isCtorExpr e then Set.insert nm a else a) acc bs

-- | Prune unreachable non-constructor bindings from a `CoreFn` module and narrow
-- | `exports` to externally demanded symbols so dead `pub` cross-module companions
-- | are never generated for module-internal bindings.
pruneModuleWithDemand :: PurlogDemandResult -> Module Ann -> Module Ann
pruneModuleWithDemand demand mod@(Module m) =
  if not demand.enabled then
    mod
  else
    let
      dotted = unwrap m.name
    in
      if Set.member dotted demand.wholeReachableMods then
        mod
      else
        let
          liveSet = fromMaybe Set.empty (Map.lookup dotted demand.reachableDeclsByMod)
          extSet = fromMaybe Set.empty (Map.lookup dotted demand.extDemandedByMod)
          ctorNames = collectCoreFnCtorNames m.decls
          keepBinding (Binding _ (Ident nm) e) = Set.member nm liveSet || isCtorExpr e
          prunedDecls = Array.mapMaybe (\bind -> case bind of
            NonRec b -> if keepBinding b then Just (NonRec b) else Nothing
            Rec bs ->
              let kept = Array.filter keepBinding bs
              in if Array.null kept then Nothing else Just (Rec kept)
          ) m.decls
          prunedExports = Array.filter (\id_@(Ident nm) ->
            Set.member nm extSet || Map.member id_ m.foreign || Set.member nm ctorNames
          ) m.exports
        in
          Module (m { decls = prunedDecls, exports = prunedExports })

-- | Extract exact post-PBO global value references from an optimized
-- | `BackendModule` (after cross-module inlining, dictionary projection
-- | elimination, beta-reduction, and local specialization).
extractBackendDeclRefs :: BackendModule -> Map String (Array ValueRef)
extractBackendDeclRefs backendMod =
  let
    selfMod = unwrap backendMod.name
    addQual mbMod (Ident nm) acc =
      Set.insert { mod: fromMaybe selfMod (map unwrap mbMod), ident: nm } acc
    collectNeutral acc (NeutralExpr syn) =
      let
        acc1 = case syn of
          Var (Qualified mbMod id_) -> addQual mbMod id_ acc
          CtorSaturated (Qualified mbMod id_) _ _ _ _ -> addQual mbMod id_ acc
          Accessor _ (GetCtorField (Qualified mbMod id_) _ _ _ _ _) -> addQual mbMod id_ acc
          _ -> acc
      in
        foldl collectNeutral acc1 syn
  in
    foldl (\acc grp ->
      foldl (\m (Tuple (Ident nm) expr) ->
        Map.insert nm (Array.fromFoldable (collectNeutral Set.empty expr)) m
      ) acc grp.bindings
    ) Map.empty backendMod.bindings

-- | Prune unreachable post-PBO bindings from an optimized `BackendModule` and
-- | narrow both `BackendModule.exports` and `CoreFn.Module.exports` to the
-- | surviving externally demanded symbols before Rust code generation.
pruneBackendModuleWithDemand
  :: PurlogDemandResult
  -> Module Ann
  -> BackendModule
  -> { coreFnMod :: Module Ann, backendMod :: BackendModule }
pruneBackendModuleWithDemand demand coreFnMod@(Module m) backendMod =
  if not demand.enabled then
    { coreFnMod, backendMod }
  else
    let
      dotted = unwrap backendMod.name
    in
      if Set.member dotted demand.wholeReachableMods then
        { coreFnMod, backendMod }
      else
        let
          liveSet = fromMaybe Set.empty (Map.lookup dotted demand.reachableDeclsByMod)
          extSet = fromMaybe Set.empty (Map.lookup dotted demand.extDemandedByMod)
          ctorNames = collectCoreFnCtorNames m.decls
          keepPair (Tuple (Ident nm) expr) =
            Set.member nm liveSet || Set.member nm ctorNames || isCtorNeutralExpr expr
          prunedGroups = Array.mapMaybe (\grp ->
            let kept = Array.filter keepPair grp.bindings
            in if Array.null kept then Nothing else Just (grp { bindings = kept })
          ) backendMod.bindings
          keepExport id_@(Ident nm) =
            Set.member nm extSet || Map.member id_ backendMod.foreign || Set.member nm ctorNames
          prunedCoreExports = Array.filter keepExport m.exports
          prunedBackendExports = Set.filter keepExport backendMod.exports
        in
          { coreFnMod: Module (m { exports = prunedCoreExports })
          , backendMod: backendMod { bindings = prunedGroups, exports = prunedBackendExports }
          }

-- | Verify whether a cached on-disk Rust crate generated with `(cachedWhole,
-- | cachedLive, cachedExt)` still contains every binding and public export
-- | demanded by the new post-PBO `PurlogDemandResult` (sound subset check).
isCachedPostPboSound
  :: forall r
   . PurlogDemandResult
  -> String
  -> { postPboWhole :: Boolean, postPboLiveDecls :: Set String, postPboExtDecls :: Set String | r }
  -> Boolean
isCachedPostPboSound demand modName cached =
  if not demand.enabled then
    cached.postPboWhole
  else if cached.postPboWhole then
    true
  else if Set.member modName demand.wholeReachableMods then
    false
  else
    let
      needLive = fromMaybe Set.empty (Map.lookup modName demand.reachableDeclsByMod)
      needExt = fromMaybe Set.empty (Map.lookup modName demand.extDemandedByMod)
    in
      Set.subset needLive cached.postPboLiveDecls
        && Set.subset needExt cached.postPboExtDecls
