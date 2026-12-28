-- | ASCII string-op relevance fixpoint and transitive dead private companion pruning.
module Purust.CodeGen.CompanionPruning
  ( computeAsciiBorrowMaps
  , pruneDeadPrivateCompanions
  ) where

import Prelude
import Data.Array as Array
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe)
import Data.Set as Set
import Data.String as String
import Data.String.Pattern (Pattern(..), Replacement(..))
import Data.Tuple (Tuple(..))
import PureScript.Backend.Optimizer.Convert (BackendBindingGroup)
import PureScript.Backend.Optimizer.CoreFn (ExprType, Ident(..), ModuleName(..), Qualified(..))
import PureScript.Backend.Optimizer.Semantics (NeutralExpr(..))
import PureScript.Backend.Optimizer.Syntax (BackendSyntax(..))
import Purust.CodeGen.Bindings (PrivateCompanion)
import Purust.CodeGen.Ir.Core (dedupArgs, inferTypeExpr)
import Purust.CodeGen.Ir.Analysis (paramIsInvariantInSelfCalls)
import Purust.CodeGen.TypeRepr (exprChildren, extractAbsParams, extractAllArgTypes, sanitizeIdent)
import Purust.CodeGen.Types (UnboxedRetKind)

-- | Compute `unboxedAsciiFns` and `sborrowAsciiFns`, only specializing string-borrowing
-- | functions with `const __PURUST_ASCII_i: bool` when their body (or a transitive local
-- | callee) performs an ASCII-sensitive string op.
computeAsciiBorrowMaps
  :: Boolean
  -> ModuleName
  -> String
  -> Map.Map String ExprType
  -> Map.Map String (Array (Tuple String ExprType))
  -> Map.Map String (Set.Set Int)
  -> Map.Map String UnboxedRetKind
  -> Set.Set String
  -> Set.Set String
  -> Array (BackendBindingGroup Ident NeutralExpr)
  -> { unboxedAsciiFns :: Map.Map String (Array Int), sborrowAsciiFns :: Map.Map String (Array Int) }
computeAsciiBorrowMaps devMode modName modNameStr globalAritiesMap globalClassFields strBorrowFns localUnboxedRetFns privateWorkerSet fnIterSet namedGroups =
  let
    hasAsciiStrOp =
      not devMode
        && (Map.member "Data_String_CodeUnits__charAt" globalAritiesMap
            || Map.member "Data_String_CodeUnits_slice" globalAritiesMap
            || Map.member "Data_String_CodeUnits__indexOfStartingAt" globalAritiesMap
            || Map.member "Data_String_CodeUnits__lastIndexOf" globalAritiesMap
            || Map.member "Data_String_CodeUnits__lastIndexOfStartingAt" globalAritiesMap)
    asciiRelevantFns =
      if not hasAsciiStrOp then Set.empty
      else
        let isDirectAsciiFqn fqn =
              String.indexOf (Pattern "Data_String_CodeUnits_") fqn == Just 0
                || String.indexOf (Pattern "Data_String_CodePoints_") fqn == Just 0
                || String.indexOf (Pattern "Data_String_Common_") fqn == Just 0
                || String.indexOf (Pattern "Data_String_Unsafe_") fqn == Just 0
                || fqn == "Data_Array_snoc"
            scanExpr e = case e of
              NeutralExpr (Var (Qualified mbMod (Ident nm))) ->
                let fqn = case mbMod of
                      Just (ModuleName mn) -> String.replaceAll (Pattern ".") (Replacement "_") mn <> "_" <> sanitizeIdent nm
                      Nothing -> modNameStr <> "_" <> sanitizeIdent nm
                    isLocal = mbMod == Nothing || mbMod == Just modName
                in { direct: isDirectAsciiFqn fqn, locals: if isLocal then Set.singleton fqn else Set.empty }
              _ ->
                Array.foldl (\acc ch ->
                  let r = scanExpr ch
                  in { direct: acc.direct || r.direct, locals: Set.union acc.locals r.locals }
                ) { direct: false, locals: Set.empty } (exprChildren e)
            infos = Array.concatMap (\g -> map (\(Tuple (Ident rawNm) bExpr) ->
              let idNm = modNameStr <> "_" <> sanitizeIdent rawNm
                  s = scanExpr bExpr
              in { idNm, direct: s.direct, locals: s.locals }
            ) g.bindings) namedGroups
            initSet = Set.fromFoldable (Array.mapMaybe (\x -> if x.direct then Just x.idNm else Nothing) infos)
            rest = Array.filter (not <<< _.direct) infos
            fixpoint cur pending =
              if Set.isEmpty cur || Array.null pending then cur
              else
                let part = Array.partition (\x -> not (Set.isEmpty (Set.intersection x.locals cur))) pending
                in if Array.null part.yes then cur
                   else fixpoint (Set.union cur (Set.fromFoldable (map _.idNm part.yes))) part.no
        in fixpoint initSet rest
    invariantStrIdxs isSelfRec idNm bExpr sIdxs =
      let sorted = Array.sort (Array.fromFoldable sIdxs)
      in if not isSelfRec then sorted
         else
           let fnTy = fromMaybe (inferTypeExpr modNameStr globalAritiesMap globalClassFields Map.empty bExpr) (Map.lookup idNm globalAritiesMap)
               argTypes = extractAllArgTypes fnTy
               innerE = case bExpr of
                 NeutralExpr (Typed _ inner) -> inner
                 _ -> bExpr
           in case extractAbsParams (Array.length argTypes) innerE of
             Just (Tuple ps body) ->
               let dedupPs = dedupArgs ps
               in Array.filter (\i -> case Array.index dedupPs i of
                 Just p -> paramIsInvariantInSelfCalls modNameStr idNm i (sanitizeIdent p) body
                 Nothing -> false) sorted
             Nothing -> []
    collectMap wantUnboxed =
      if Set.isEmpty asciiRelevantFns then Map.empty
      else Map.fromFoldable $ Array.concatMap (\g ->
        let isSelfRecGroup = g.recursive && Array.length g.bindings == 1
        in Array.mapMaybe (\(Tuple (Ident rawNm) bExpr) ->
             let idNm = modNameStr <> "_" <> sanitizeIdent rawNm
                 unboxedOk = if wantUnboxed then Map.member idNm localUnboxedRetFns && not (Set.member idNm fnIterSet) else not (Map.member idNm localUnboxedRetFns)
             in if Set.member idNm asciiRelevantFns && unboxedOk && rawNm /= "main" && not (Set.member idNm privateWorkerSet) then
                  case Map.lookup idNm strBorrowFns of
                    Just sIdxs | not (Set.isEmpty sIdxs) ->
                      let inv = invariantStrIdxs isSelfRecGroup idNm bExpr sIdxs
                      in if Array.null inv then Nothing else Just (Tuple idNm inv)
                    _ -> Nothing
                else Nothing
           ) g.bindings
      ) namedGroups
  in { unboxedAsciiFns: collectMap true, sborrowAsciiFns: collectMap false }

-- | Keep only private companions transitively referenced from `rootChunks`.
pruneDeadPrivateCompanions :: Boolean -> Array String -> Array PrivateCompanion -> Array String
pruneDeadPrivateCompanions pruneCompanions rootChunks allPrivateComps =
  if not pruneCompanions then map _.code allPrivateComps
  else go rootChunks [] allPrivateComps
  where
  go worklist kept remaining =
    if Array.null worklist || Array.null remaining then kept
    else
      let haystack = String.joinWith "\n" worklist
          isRef c = Array.any (\nm -> String.contains (Pattern nm) haystack) c.names
          part = Array.partition isRef remaining
      in if Array.null part.yes then kept
         else
           let newCodes = map _.code part.yes
           in go newCodes (kept <> newCodes) part.no
