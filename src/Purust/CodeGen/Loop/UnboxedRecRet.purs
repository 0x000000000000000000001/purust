-- | Fixed-point analysis for module-local unboxed closed-record return companions.
module Purust.CodeGen.Loop.UnboxedRecRet
  ( RecRetCandidate
  , refineUnboxedRecordFns
  ) where

import Prelude
import Data.Array as Array
import Data.Array.NonEmpty as NonEmptyArray
import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (Maybe(..), maybe)
import Data.Set (Set)
import Data.Set as Set
import Data.Tuple (Tuple(..))
import PureScript.Backend.Optimizer.CoreFn (ExprType, Ident(..), Literal(..), Prop(..))
import PureScript.Backend.Optimizer.Semantics (NeutralExpr(..))
import PureScript.Backend.Optimizer.Syntax (BackendSyntax(..), Pair(..))
import Purust.CodeGen.TypeRepr (directCallName, extractAllArgTypes, localIdentOf, localVarName, sanitizeIdent, stripCodegenWrappers)
import Purust.CodeGen.Types (UnboxedRetKind(..))

type RecRetCandidate =
  { keys :: Array String
  , keySet :: Set String
  , uk :: UnboxedRetKind
  , body :: NeutralExpr
  , arity :: Int
  }

refineUnboxedRecordFns :: String -> Map String UnboxedRetKind -> Map String ExprType -> Map String RecRetCandidate -> Map String UnboxedRetKind
refineUnboxedRecordFns modNameStr externalUnboxedRetFns aritiesMap initRecCands
  | Map.isEmpty initRecCands = Map.empty
  | otherwise =
      let
        lookupExternalRec callee = case Map.lookup callee externalUnboxedRetFns, Map.lookup callee aritiesMap of
          Just (UnboxedRecord fs), Just ty -> Just { keys: map (\(Tuple k _) -> k) fs, arity: Array.length (extractAllArgTypes ty) }
          _, _ -> Nothing
        evalRecCand activeMap cand =
          let
            rhsInfo localFns letRecVars e = case stripCodegenWrappers e of
              NeutralExpr (Lit (LitRecord rps))
                | Array.length rps == Array.length cand.keys
                , Set.fromFoldable (map (\(Prop k _) -> k) rps) == cand.keySet ->
                    Just { sawLit: true, deps: Set.empty }
              NeutralExpr (App f as) ->
                case directCallName modNameStr f of
                  Just callee
                    | Just c <- Map.lookup callee activeMap
                    , c.keys == cand.keys && NonEmptyArray.length as == c.arity ->
                        Just { sawLit: false, deps: Set.singleton callee }
                    | Just ext <- lookupExternalRec callee
                    , ext.keys == cand.keys && NonEmptyArray.length as == ext.arity ->
                        Just { sawLit: true, deps: Set.empty }
                  _ -> case localVarName f of
                    Just ln | Set.member ln localFns -> Just { sawLit: false, deps: Set.empty }
                    _ -> Nothing
              NeutralExpr (UncurriedApp f as) ->
                case directCallName modNameStr f of
                  Just callee
                    | Just c <- Map.lookup callee activeMap
                    , c.keys == cand.keys && Array.length as == c.arity ->
                        Just { sawLit: false, deps: Set.singleton callee }
                    | Just ext <- lookupExternalRec callee
                    , ext.keys == cand.keys && Array.length as == ext.arity ->
                        Just { sawLit: true, deps: Set.empty }
                  _ -> case localVarName f of
                    Just ln | Set.member ln localFns -> Just { sawLit: false, deps: Set.empty }
                    _ -> Nothing
              NeutralExpr (Update base _) -> case localVarName base of
                Just bn -> Map.lookup bn letRecVars
                Nothing -> Nothing
              _ -> Nothing
            mergeRes a b =
              { ok: a.ok && b.ok
              , sawLit: a.sawLit || b.sawLit
              , direct: a.direct + b.direct
              , boxed: a.boxed + b.boxed
              , deps: Set.union a.deps b.deps
              }
            walk localFns letRecVars e = case stripCodegenWrappers e of
              NeutralExpr (Lit (LitRecord rps)) ->
                if Array.length rps == Array.length cand.keys
                  && Set.fromFoldable (map (\(Prop k _) -> k) rps) == cand.keySet
                then { ok: true, sawLit: true, direct: 1, boxed: 0, deps: Set.empty }
                else { ok: false, sawLit: false, direct: 0, boxed: 1, deps: Set.empty }
              NeutralExpr (Branch bs def) ->
                let rs = map (\(Pair _ b) -> walk localFns letRecVars b) (NonEmptyArray.toArray bs)
                    rd = walk localFns letRecVars def
                in Array.foldl mergeRes rd rs
              NeutralExpr (Let mbId lvl val b) ->
                let nm = localIdentOf mbId lvl
                    nextVars = case rhsInfo localFns letRecVars val of
                      Just info -> Map.insert nm info letRecVars
                      Nothing -> Map.delete nm letRecVars
                in walk localFns nextVars b
              NeutralExpr (LetRec _ lbs lbody) ->
                let lbArr = NonEmptyArray.toArray lbs
                    newLocalFns = Array.foldl (\s (Tuple (Ident nm) _) -> Set.insert (sanitizeIdent nm) s) localFns lbArr
                    peelAbs e' = case stripCodegenWrappers e' of
                      NeutralExpr (Abs _ b') -> peelAbs b'
                      NeutralExpr (UncurriedAbs _ b') -> b'
                      _ -> e'
                    rbs = map (\(Tuple _ bExpr) -> walk newLocalFns letRecVars (peelAbs bExpr)) lbArr
                    rb = walk newLocalFns letRecVars lbody
                in Array.foldl mergeRes rb rbs
              NeutralExpr (App f as) ->
                case directCallName modNameStr f of
                  Just callee
                    | Just c <- Map.lookup callee activeMap
                    , c.keys == cand.keys && NonEmptyArray.length as == c.arity ->
                        { ok: true, sawLit: false, direct: 1, boxed: 0, deps: Set.singleton callee }
                    | Just ext <- lookupExternalRec callee
                    , ext.keys == cand.keys && NonEmptyArray.length as == ext.arity ->
                        { ok: true, sawLit: true, direct: 1, boxed: 0, deps: Set.empty }
                  _ -> case localVarName f of
                    Just ln | Set.member ln localFns ->
                      { ok: true, sawLit: false, direct: 1, boxed: 0, deps: Set.empty }
                    _ -> { ok: true, sawLit: false, direct: 0, boxed: 1, deps: Set.empty }
              NeutralExpr (UncurriedApp f as) ->
                case directCallName modNameStr f of
                  Just callee
                    | Just c <- Map.lookup callee activeMap
                    , c.keys == cand.keys && Array.length as == c.arity ->
                        { ok: true, sawLit: false, direct: 1, boxed: 0, deps: Set.singleton callee }
                    | Just ext <- lookupExternalRec callee
                    , ext.keys == cand.keys && Array.length as == ext.arity ->
                        { ok: true, sawLit: true, direct: 1, boxed: 0, deps: Set.empty }
                  _ -> case localVarName f of
                    Just ln | Set.member ln localFns ->
                      { ok: true, sawLit: false, direct: 1, boxed: 0, deps: Set.empty }
                    _ -> { ok: true, sawLit: false, direct: 0, boxed: 1, deps: Set.empty }
              NeutralExpr (Local _ _) -> case localVarName e >>= \nm -> Map.lookup nm letRecVars of
                Just info ->
                  { ok: true, sawLit: info.sawLit, direct: 1, boxed: 0, deps: info.deps }
                Nothing -> { ok: true, sawLit: false, direct: 0, boxed: 1, deps: Set.empty }
              NeutralExpr (Update base _) -> case localVarName base >>= \nm -> Map.lookup nm letRecVars of
                Just info ->
                  { ok: true, sawLit: info.sawLit, direct: 1, boxed: 0, deps: info.deps }
                Nothing -> { ok: true, sawLit: false, direct: 0, boxed: 1, deps: Set.empty }
              NeutralExpr (Fail _) -> { ok: true, sawLit: false, direct: 0, boxed: 0, deps: Set.empty }
              _ -> { ok: false, sawLit: false, direct: 0, boxed: 1, deps: Set.empty }
            r = walk Set.empty Map.empty cand.body
            valid = r.ok && r.direct > 0 && (r.boxed == 0 || (r.sawLit && r.direct >= r.boxed))
          in { valid, sawLit: r.sawLit, deps: r.deps }

        refine activeMap =
          let evals = map (evalRecCand activeMap) activeMap
              survivors = Map.filterWithKey (\k _ -> maybe false _.valid (Map.lookup k evals)) activeMap
          in if Map.size survivors == Map.size activeMap then { cands: survivors, evals }
             else refine survivors

        refined = refine initRecCands
        evalEntries = Map.toUnfoldable refined.evals :: Array (Tuple String { valid :: Boolean, sawLit :: Boolean, deps :: Set String })
        seedLit = Set.fromFoldable (Array.mapMaybe (\(Tuple k ev) -> if ev.sawLit then Just k else Nothing) evalEntries)
        growLit litSet =
          let next = Array.foldl (\s (Tuple k ev) ->
                if Set.member k s then s
                else if Array.any (\d -> Set.member d s) (Array.fromFoldable ev.deps) then Set.insert k s
                else s) litSet evalEntries
          in if Set.size next == Set.size litSet then litSet else growLit next
        liveLit = growLit seedLit
        candEntries = Map.toUnfoldable refined.cands :: Array (Tuple String RecRetCandidate)
      in Map.fromFoldable (Array.mapMaybe (\(Tuple k c) -> if Set.member k liveLit then Just (Tuple k c.uk) else Nothing) candEntries)
