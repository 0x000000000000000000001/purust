-- | Value-binding and FFI-item reachability analysis for automatic `--threaded`
-- | detection and single-threaded dead FFI pruning.
module Purust.Threading.Reachability
  ( ValueRef
  , ModuleReachabilitySummary
  , ReachabilityResult
  , emptyFfiSummary
  , extractModuleReachabilitySummary
  , computeValueReachability
  , computeSingleThreadedKeepByMod
  , serializeSingleThreadedKeep
  ) where

import Prelude

import Data.Array as Array
import Data.Foldable (foldl)
import Data.List (List(..), (:))
import Data.List as List
import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe)
import Data.Newtype (unwrap)
import Data.Set (Set)
import Data.Set as Set
import Data.String as String
import Data.String.Pattern (Pattern(..), Replacement(..))
import Data.Tuple (Tuple(..))
import PureScript.Backend.Optimizer.CoreFn
  ( Ann
  , Bind(..)
  , Binder(..)
  , Binding(..)
  , CaseAlternative(..)
  , CaseGuard(..)
  , Expr(..)
  , Guard(..)
  , Ident(..)
  , Module(..)
  , ModuleName(..)
  , Prop(..)
  , Qualified(..)
  )
import Purust.CodeGen.TypeRepr.Names (sanitizeIdentPure)
import Purust.Threading (FfiThreadingSummary, analyzeFfiSummary, threadedRuntimeModKeys, threadedRuntimeModules)

type ValueRef =
  { mod :: String
  , ident :: String
  }

type ModuleReachabilitySummary =
  { name :: String
  , exports :: Array String
  , foreignNames :: Array String
  , declRefs :: Map String (Array ValueRef)
  , ffiSummary :: FfiThreadingSummary
  }

type ReachabilityResult =
  { reachableModules :: Set String
  , reachableBindings :: Map String (Set String)
  , reachableFfiHelpers :: Map String (Set String)
  , threadedReason :: Maybe String
  }

emptyFfiSummary :: FfiThreadingSummary
emptyFfiSummary =
  { canSplit: true
  , wholeThreaded: false
  , wholeCrates: []
  , exports: []
  }

modKeyOf :: String -> String
modKeyOf = String.replaceAll (Pattern ".") (Replacement "_")

-- | Extract per-declaration value references (excluding type-only imports) and
-- | per-export FFI threading/crate metadata from a CoreFn module.
extractModuleReachabilitySummary :: Module Ann -> String -> ModuleReachabilitySummary
extractModuleReachabilitySummary (Module m) ffiContent =
  let
    selfMod = unwrap m.name
    selfModKey = modKeyOf selfMod
    modPrefix = selfModKey <> "_"
    declRefs = foldl (addBind selfMod) Map.empty m.decls
    foreignNames = map unwrap (Array.fromFoldable (Map.keys m.foreign))
    ffiSummary0 = analyzeFfiSummary modPrefix ffiContent
    -- Detect same-module PureScript helpers invoked directly from the sibling `.rs`
    -- FFI file (e.g. `Data_JSDate_toInstant`) so FFI-bearing modules with `canSplit`
    -- can be pruned safely at declaration granularity without missing FFI callbacks.
    selfHelperRefs =
      if ffiContent == "" || not ffiSummary0.canSplit then []
      else
        Array.mapMaybe (\nm ->
          let fullSym = modPrefix <> sanitizeIdentPure nm
          in if String.contains (Pattern fullSym) ffiContent
               then Just { modKey: selfModKey, sym: fullSym }
               else Nothing
        ) (Array.fromFoldable (Map.keys declRefs))
    ffiSummary =
      if Array.null selfHelperRefs then ffiSummary0
      else ffiSummary0
        { exports = Array.snoc ffiSummary0.exports
            { name: "__ffi_self__"
            , fullName: ""
            , threaded: false
            , crates: []
            , helperRefs: selfHelperRefs
            }
        }
  in
    { name: selfMod
    , exports: map unwrap m.exports
    , foreignNames
    , declRefs
    , ffiSummary
    }

addBind :: String -> Map String (Array ValueRef) -> Bind Ann -> Map String (Array ValueRef)
addBind selfMod acc = case _ of
  NonRec (Binding _ (Ident nm) expr) ->
    Map.insert nm (Array.fromFoldable (collectExprRefs selfMod Set.empty expr)) acc
  Rec bs ->
    foldl (\m (Binding _ (Ident nm) expr) ->
      Map.insert nm (Array.fromFoldable (collectExprRefs selfMod Set.empty expr)) m
    ) acc bs

collectExprRefs :: String -> Set String -> Expr Ann -> Set ValueRef
collectExprRefs selfMod locals = go locals
  where
  go loc = case _ of
    ExprVar _ (Qualified (Just (ModuleName mn)) (Ident id_)) ->
      Set.singleton { mod: mn, ident: id_ }
    ExprVar _ (Qualified Nothing (Ident id_)) ->
      if Set.member id_ loc then Set.empty
      else Set.singleton { mod: selfMod, ident: id_ }
    ExprLit _ lit ->
      foldl (\acc e -> Set.union acc (go loc e)) Set.empty lit
    ExprConstructor _ _ _ _ -> Set.empty
    ExprAccessor _ e _ -> go loc e
    ExprUpdate _ e ps ->
      foldl (\acc (Prop _ v) -> Set.union acc (go loc v)) (go loc e) ps
    ExprAbs _ (Ident p) body -> go (Set.insert p loc) body
    ExprTypeApp _ e _ -> go loc e
    ExprApp _ f x -> Set.union (go loc f) (go loc x)
    ExprLet _ binds body ->
      let
        bindLocs = foldl (\s b -> case b of
          NonRec (Binding _ (Ident nm) _) -> Set.insert nm s
          Rec bs -> foldl (\s2 (Binding _ (Ident nm) _) -> Set.insert nm s2) s bs
        ) loc binds
        bindRefs = foldl (\acc b -> case b of
          NonRec (Binding _ _ e) -> Set.union acc (go loc e)
          Rec bs -> foldl (\a2 (Binding _ _ e) -> Set.union a2 (go bindLocs e)) acc bs
        ) Set.empty binds
      in Set.union bindRefs (go bindLocs body)
    ExprCase _ scs alts ->
      let scRefs = foldl (\acc s -> Set.union acc (go loc s)) Set.empty scs
      in foldl (\acc (CaseAlternative bs g) ->
        let
          bRes = foldl collectBinder { loc, refs: Set.empty } bs
          gRefs = case g of
            Unconditional e -> go bRes.loc e
            Guarded gs -> foldl (\a (Guard c e) -> Set.union a (Set.union (go bRes.loc c) (go bRes.loc e))) Set.empty gs
        in Set.unions [ acc, bRes.refs, gRefs ]
      ) scRefs alts

  collectBinder st = case _ of
    BinderNull _ -> st
    BinderVar _ (Ident nm) -> st { loc = Set.insert nm st.loc }
    BinderNamed _ (Ident nm) b -> collectBinder (st { loc = Set.insert nm st.loc }) b
    BinderLit _ lit -> foldl collectBinder st lit
    BinderConstructor _ (Qualified mbMod _) (Qualified _ (Ident ctorId)) bs ->
      let
        refs' = case mbMod of
          Just (ModuleName mn) -> Set.insert { mod: mn, ident: ctorId } st.refs
          Nothing -> st.refs
      in foldl collectBinder (st { refs = refs' }) bs

data WorkItem
  = WorkBinding String String
  | WorkModuleWhole String
  | WorkFfiHelper String String

-- | Compute value-level and FFI-item-level reachability starting from
-- | `mainModule.main` (or all exports of `mainModule` when `main` is absent).
computeValueReachability :: String -> Array ModuleReachabilitySummary -> ReachabilityResult
computeValueReachability mainModule summaries =
  let
    byName = Map.fromFoldable (map (\s -> Tuple s.name { sum: s, foreignSet: Set.fromFoldable s.foreignNames }) summaries)
    keyToName = Map.fromFoldable (map (\s -> Tuple (modKeyOf s.name) s.name) summaries)
    resolveModKey mk = fromMaybe (String.replaceAll (Pattern "_") (Replacement ".") mk) (Map.lookup mk keyToName)
    specEntries = Array.mapMaybe (\s ->
      if s.name /= "Test.Spec.Discovery" && Array.elem "spec" s.exports
      then Just (WorkBinding s.name "spec")
      else Nothing
    ) summaries
    initialQueue = List.fromFoldable $ case Map.lookup mainModule byName of
      Nothing -> map (\s -> WorkModuleWhole s.name) summaries
      Just { sum: mainSum, foreignSet } ->
        if Map.member "main" mainSum.declRefs || Set.member "main" foreignSet then
          [ WorkBinding mainModule "main" ]
        else
          let roots = if Array.null mainSum.exports
                then Array.fromFoldable (Map.keys mainSum.declRefs) <> mainSum.foreignNames
                else mainSum.exports
          in map (WorkBinding mainModule) roots

    initState =
      { reachableModules: Set.empty
      , visitedBindings: Map.empty :: Map String (Set String)
      , visitedWhole: Set.empty :: Set String
      , visitedHelpers: Map.empty :: Map String (Set String)
      , specAdded: false
      , ffiThreadedMods: Set.empty :: Set String
      }

    addBinding st m id_ =
      let cur = fromMaybe Set.empty (Map.lookup m st.visitedBindings)
      in if Set.member id_ cur then Tuple st false
         else Tuple (st { reachableModules = Set.insert m st.reachableModules, visitedBindings = Map.insert m (Set.insert id_ cur) st.visitedBindings }) true

    addHelper st m sym =
      let cur = fromMaybe Set.empty (Map.lookup m st.visitedHelpers)
      in if Set.member sym cur then Tuple st false
         else Tuple (st { reachableModules = Set.insert m st.reachableModules, visitedHelpers = Map.insert m (Set.insert sym cur) st.visitedHelpers }) true

    pushRefs q refs = foldl (\acc r -> WorkBinding r.mod r.ident : acc) q refs

    enqueueSpecIfNeeded st m q =
      if m == "Test.Spec.Discovery" && not st.specAdded then
        { st: st { specAdded = true }, q: foldl (flip Cons) q specEntries }
      else { st, q }

    stepFfiExport st m ffiSum targetName q =
      if not ffiSum.canSplit then
        let st1 = if ffiSum.wholeThreaded then st { ffiThreadedMods = Set.insert m st.ffiThreadedMods } else st
            q1 = foldl (\acc mk -> WorkModuleWhole (resolveModKey mk) : acc) q ffiSum.wholeCrates
        in { st: st1, q: q1 }
      else
        let san = sanitizeIdentPure targetName
            matched = Array.filter (\e -> e.name == targetName || e.name == san || e.fullName == targetName) ffiSum.exports
        in foldl (\acc exp ->
          let st1 = if exp.threaded then acc.st { ffiThreadedMods = Set.insert m acc.st.ffiThreadedMods } else acc.st
              q1 = foldl (\qAcc mk ->
                let dm = resolveModKey mk
                    syms = Array.mapMaybe (\hr -> if hr.modKey == mk then Just hr.sym else Nothing) exp.helperRefs
                in if Array.null syms then WorkModuleWhole dm : qAcc
                   else foldl (\qa sym -> WorkFfiHelper dm sym : qa) qAcc syms
              ) acc.q exp.crates
          in { st: st1, q: q1 }
        ) { st, q } matched

    walk st = case _ of
      Nil -> st
      Cons head tail -> case head of
        WorkBinding m id_ ->
          let Tuple st0 isNew = addBinding st m id_
          in if not isNew then walk st0 tail
             else
               let sp = enqueueSpecIfNeeded st0 m tail
               in case Map.lookup m byName of
                 Nothing -> walk sp.st sp.q
                 Just { sum: s, foreignSet } ->
                   let
                     q1 = case Map.lookup id_ s.declRefs of
                       Just refs -> pushRefs sp.q refs
                       Nothing -> sp.q
                   in if Set.member id_ foreignSet then
                        let res = stepFfiExport sp.st m s.ffiSummary id_ q1
                        in walk res.st res.q
                      else
                        walk sp.st q1
        WorkFfiHelper m sym ->
          let Tuple st0 isNew = addHelper st m sym
          in if not isNew then walk st0 tail
             else
               let sp = enqueueSpecIfNeeded st0 m tail
               in case Map.lookup m byName of
                 Nothing -> walk sp.st sp.q
                 Just { sum: s } ->
                   let modPrefix = modKeyOf m <> "_"
                       shortSym = fromMaybe sym (String.stripPrefix (Pattern modPrefix) sym)
                       q1 = case Map.lookup shortSym s.declRefs of
                         Just refs -> pushRefs sp.q refs
                         Nothing -> sp.q
                       res = stepFfiExport sp.st m s.ffiSummary sym q1
                   in walk res.st res.q
        WorkModuleWhole m ->
          if Set.member m st.visitedWhole then walk st tail
          else
            let st0 = st { reachableModules = Set.insert m st.reachableModules, visitedWhole = Set.insert m st.visitedWhole }
                sp = enqueueSpecIfNeeded st0 m tail
            in case Map.lookup m byName of
              Nothing -> walk sp.st sp.q
              Just { sum: s } ->
                let st1 = if s.ffiSummary.wholeThreaded then sp.st { ffiThreadedMods = Set.insert m sp.st.ffiThreadedMods } else sp.st
                    q1 = foldl (\acc k -> WorkBinding m k : acc) sp.q (Map.keys s.declRefs)
                    q2 = foldl (\acc fn -> WorkBinding m fn : acc) q1 s.foreignNames
                    q3 = foldl (\acc mk -> WorkModuleWhole (resolveModKey mk) : acc) q2 s.ffiSummary.wholeCrates
                in walk st1 q3

    finalSt = walk initState initialQueue
    orderedMods = Set.toUnfoldable finalSt.reachableModules :: Array String
    byRuntimeMod = Array.find (\nm -> Set.member nm threadedRuntimeModules) orderedMods
    threadedReason = case byRuntimeMod of
      Just m -> Just m
      Nothing ->
        map (\m -> m <> ".rs async FFI") (Array.head (Set.toUnfoldable finalSt.ffiThreadedMods :: Array String))
  in
    { reachableModules: finalSt.reachableModules
    , reachableBindings: finalSt.visitedBindings
    , reachableFfiHelpers: finalSt.visitedHelpers
    , threadedReason
    }

-- | For explicit `--single-threaded` builds, identify reachable foreign exports
-- | and FFI helper symbols inside modules touching threaded runtime markers or
-- | crates so `pruneFfiForSingleThreadedKeeping` preserves actually called
-- | functions instead of replacing them with `unimplemented!()`.
computeSingleThreadedKeepByMod :: String -> Array ModuleReachabilitySummary -> Map String (Array String)
computeSingleThreadedKeepByMod mainMod summaries =
  let
    reach = computeValueReachability mainMod summaries
    threadedModKeySet = Set.fromFoldable threadedRuntimeModKeys
  in
    Map.fromFoldable $ Array.mapMaybe (\s ->
      let touchesThreaded = s.ffiSummary.wholeThreaded || Array.any (\mk -> Set.member mk threadedModKeySet) s.ffiSummary.wholeCrates
      in if not touchesThreaded then Nothing
         else
           let visBindings = fromMaybe Set.empty (Map.lookup s.name reach.reachableBindings)
               visHelpers = fromMaybe Set.empty (Map.lookup s.name reach.reachableFfiHelpers)
               reachedForeigns = Array.filter (\fn -> Set.member fn visBindings) s.foreignNames
               keptNames = Array.nub $ Array.concatMap (\fn -> [ fn, sanitizeIdentPure fn ]) reachedForeigns <> Array.fromFoldable visHelpers
           in if Array.null keptNames then Nothing else Just (Tuple s.name keptNames)
    ) summaries

serializeSingleThreadedKeep :: Map String (Array String) -> String
serializeSingleThreadedKeep keepByMod =
  String.joinWith ";" (map (\(Tuple m ks) -> m <> "=" <> String.joinWith "," (Array.sort ks)) (Map.toUnfoldable keepByMod :: Array _))
