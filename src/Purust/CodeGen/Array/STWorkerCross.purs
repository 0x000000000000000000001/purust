-- | Cross-module STArray worker computation, safe export filtering, and
-- | synced exported/local `DirectEffFnInfo` borrowed-ref computation.
module Purust.CodeGen.Array.STWorkerCross
  ( computeModuleSTWorkersWithExternal
  , computeModuleSTWorkersWithBorrows
  , computeModuleExportedSTWorkers
  , computeSyncedLocalDirectEffFns
  , refineLocalDirectEffBorrows
  ) where

import Prelude
import Data.Array as Array
import Data.FunctorWithIndex (mapWithIndex)
import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe, isNothing)
import Data.Newtype (unwrap)
import Data.Set (Set)
import Data.Set as Set
import Data.String as String
import Data.String.Pattern (Pattern(..), Replacement(..))
import Data.Tuple (Tuple(..))
import PureScript.Backend.Optimizer.Convert (BackendBindingGroup, BackendModule)
import PureScript.Backend.Optimizer.CoreFn (Ann, ExprType(..), Ident(..), Module(..))
import PureScript.Backend.Optimizer.Semantics (NeutralExpr(..))
import PureScript.Backend.Optimizer.Syntax (BackendSyntax(..))
import Purust.CodeGen.Array.STWorkerAnalysis (analyzeSTWorkerGroup)
import Purust.CodeGen.Ir.Core (dedupArgs)
import Purust.CodeGen.Ir.Analysis (expandSmallDirectEffCalls)
import Purust.CodeGen.Loop.EffBorrow (computeEffBorrowedRefParams, refineSTWorkersBorrowedRefParams)
import Purust.CodeGen.Loop.Ownership (computeDirectEffFns)
import Purust.CodeGen.TypeRepr (codegenExprTypeWithValueEnums, extractAbsParams, sanitizeIdent)
import Purust.CodeGen.Types (DirectEffFnInfo, STArrElemKind(..), STWorkerRetKind(..), STWorkerSpec, UnboxedRetKind)
import Purust.DataLayout (ValueEnums)

computeModuleSTWorkersWithExternal
  :: ValueEnums
  -> String
  -> Map String ExprType
  -> Map String (Array (Tuple String ExprType))
  -> Map String DirectEffFnInfo
  -> Map String STWorkerSpec
  -> Array (BackendBindingGroup Ident NeutralExpr)
  -> Map String STWorkerSpec
computeModuleSTWorkersWithExternal valueEnums modNameStr globalAritiesMap globalClassFields directEffFns externalSTWorkers namedGroups =
  computeModuleSTWorkersWithBorrows valueEnums modNameStr globalAritiesMap globalClassFields Set.empty directEffFns externalSTWorkers Map.empty namedGroups

computeModuleSTWorkersWithBorrows
  :: ValueEnums
  -> String
  -> Map String ExprType
  -> Map String (Array (Tuple String ExprType))
  -> Set String
  -> Map String DirectEffFnInfo
  -> Map String STWorkerSpec
  -> Map String (Set Int)
  -> Array (BackendBindingGroup Ident NeutralExpr)
  -> Map String STWorkerSpec
computeModuleSTWorkersWithBorrows valueEnums modNameStr globalAritiesMap globalClassFields exportedNames directEffFns externalSTWorkers valBorrowFns namedGroups =
  let
    effGroups = Array.mapMaybe (\g ->
      let ds = Array.mapMaybe (\(Tuple (Ident rawNm) expr) ->
            let rawIdent = sanitizeIdent rawNm
                identName = modNameStr <> "_" <> rawIdent
            in case Map.lookup identName directEffFns of
              Nothing -> Nothing
              Just effInfo ->
                let arity = Array.length effInfo.argTypes
                    innerExpr = case expr of
                      NeutralExpr (Typed _ inner) -> inner
                      _ -> expr
                in case extractAbsParams arity innerExpr of
                  Just (Tuple rawParams body) ->
                    let deduped = map sanitizeIdent (dedupArgs rawParams)
                        expanded = expandSmallDirectEffCalls modNameStr directEffFns body
                    in Just
                         { name: identName
                         , workerName: identName <> "__st"
                         , captures: []
                         , params: deduped
                         , argTypes: effInfo.argTypes
                         , outerBound: Map.empty
                         , body: expanded
                         }
                  Nothing -> Nothing
          ) g.bindings
      in if Array.null ds then Nothing else Just ds
    ) namedGroups
    effDecls = Array.concat effGroups
    goPass depth acc =
      if depth <= 0 || Array.null effGroups then acc
      else
        let next = Array.foldl (\cur grp ->
              let missing = Array.filter (\d -> not (Map.member d.name cur)) grp
              in if Array.null missing then cur
                 else
                   let grpRes = analyzeSTWorkerGroup valueEnums modNameStr globalAritiesMap globalClassFields directEffFns cur Map.empty grp
                   in if not (Map.isEmpty grpRes) then Map.union grpRes cur
                      else if Array.length missing == 1 then cur
                      else Array.foldl (\c d ->
                        if Map.member d.name c then c
                        else Map.union (analyzeSTWorkerGroup valueEnums modNameStr globalAritiesMap globalClassFields directEffFns c Map.empty [ d ]) c
                      ) cur missing
            ) acc effGroups
        in if Map.size next == Map.size acc then acc else goPass (depth - 1) next
    baseSpecs = goPass 3 externalSTWorkers
  in refineSTWorkersBorrowedRefParams valueEnums modNameStr exportedNames directEffFns valBorrowFns effDecls baseSpecs

-- | Compute local `DirectEffFnInfo` entries whose `borrowedRefParams` for
-- | exported bindings match `computeModuleDirectEffFns` (computed on raw
-- | `backendMod.bindings`) and whose non-exported bindings also leverage
-- | intra-module `valBorrowFns` and `stWorkerSpecs`.
computeSyncedLocalDirectEffFns
  :: ValueEnums
  -> String
  -> Map String ExprType
  -> Map String (Array (Tuple String ExprType))
  -> Set String
  -> Boolean
  -> Boolean
  -> Boolean
  -> Map String DirectEffFnInfo
  -> Set Ident
  -> Array (BackendBindingGroup Ident NeutralExpr)
  -> Array (BackendBindingGroup Ident NeutralExpr)
  -> Map String DirectEffFnInfo
computeSyncedLocalDirectEffFns valueEnums modNameStr globalAritiesMap globalClassFields blockedNames hasStandardMap hasStandardListTypes hasStandardListMod externalDirectEffFns exportedIdents rawBindings namedGroups =
  let exportedFull = Set.map (\(Ident n) -> modNameStr <> "_" <> sanitizeIdent n) exportedIdents
      localAll = computeDirectEffFns valueEnums modNameStr globalAritiesMap globalClassFields blockedNames hasStandardMap hasStandardListTypes hasStandardListMod externalDirectEffFns namedGroups
      rawExported =
        if hasStandardMap || hasStandardListTypes || hasStandardListMod || Set.isEmpty exportedFull then Map.empty
        else computeDirectEffFns valueEnums modNameStr globalAritiesMap globalClassFields Set.empty false false false externalDirectEffFns rawBindings
  in mapWithIndex (\k info ->
       if Set.member k exportedFull then
         case Map.lookup k rawExported of
           Just rInfo -> info { borrowedRefParams = rInfo.borrowedRefParams }
           Nothing -> info { borrowedRefParams = Set.empty }
       else info
     ) localAll

-- | Enrich non-exported local `DirectEffFnInfo` entries with `borrowedRefParams`
-- | discovered using intra-module `valBorrowFns` and `stWorkerSpecs`.
refineLocalDirectEffBorrows
  :: ValueEnums
  -> String
  -> Set Ident
  -> Map String DirectEffFnInfo
  -> Map String STWorkerSpec
  -> Map String (Set Int)
  -> Map String DirectEffFnInfo
  -> Array (BackendBindingGroup Ident NeutralExpr)
  -> Map String DirectEffFnInfo
refineLocalDirectEffBorrows valueEnums modNameStr exportedIdents externalDirectEffFns stWorkerSpecs valBorrowFns localEffs namedGroups =
  let exportedFull = Set.map (\(Ident n) -> modNameStr <> "_" <> sanitizeIdent n) exportedIdents
      allBase = Map.union localEffs externalDirectEffFns
      nonExpCands = Array.concatMap (\g ->
        Array.mapMaybe (\(Tuple (Ident rawNm) expr) ->
          let identName = modNameStr <> "_" <> sanitizeIdent rawNm
          in if Set.member identName exportedFull then Nothing
             else case Map.lookup identName localEffs of
               Nothing -> Nothing
               Just info ->
                 let innerExpr = case expr of
                       NeutralExpr (Typed _ inner) -> inner
                       _ -> expr
                 in case extractAbsParams (Array.length info.argTypes) innerExpr of
                   Just (Tuple rawParams body) ->
                     Just { identName, argTypes: info.argTypes, params: map sanitizeIdent (dedupArgs rawParams), body }
                   Nothing -> Nothing
        ) g.bindings
      ) namedGroups
      refined = computeEffBorrowedRefParams valueEnums modNameStr allBase stWorkerSpecs valBorrowFns nonExpCands
  in mapWithIndex (\k info ->
       if Set.member k exportedFull then info
       else info { borrowedRefParams = Set.union info.borrowedRefParams (fromMaybe Set.empty (Map.lookup k refined)) }
     ) localEffs

-- | Compute exported STArray worker specs whose Rust parameter and return
-- | signatures are crate-independent and guaranteed to match the module's
-- | generated `pub fn <name>__st` companion.
computeModuleExportedSTWorkers
  :: ValueEnums
  -> Map String ExprType
  -> Map String (Array (Tuple String ExprType))
  -> Map String DirectEffFnInfo
  -> Map String STWorkerSpec
  -> Map String (Set Int)
  -> Map String (Set Int)
  -> Map String UnboxedRetKind
  -> Map String DirectEffFnInfo
  -> Module Ann
  -> BackendModule
  -> Map String STWorkerSpec
computeModuleExportedSTWorkers valueEnums globalAritiesMap globalClassFields externalDirectEffs externalSTWorkers modBor modRcPbor modUnb modEff (Module coreFnMod) backendMod =
  let
    modNameStr = String.replaceAll (Pattern ".") (Replacement "_") (unwrap backendMod.name)
    isSimpleCrossRepr r =
      r == "i64" || r == "f64" || r == "bool" || r == "char" || r == "()" || r == "crate::UnknownType"
    isSimpleScalarTy = case _ of
      Int -> true
      Number -> true
      Boolean -> true
      Char -> true
      Unit -> true
      _ -> false
    isSafeRetKind = case _ of
      STRetBoxed -> true
      STRetScalar t -> isSimpleScalarTy t
      STRetRecord fs -> Array.all (\(Tuple _ t) -> isSimpleScalarTy t) fs
    isSafeElemKind = case _ of
      STArrAdt _ _ _ -> false
      _ -> true
  in if modNameStr == "Data_Map_Internal" || modNameStr == "Data_Map" || modNameStr == "Data_List_Types" || modNameStr == "Data_List" then Map.empty
     else
       let exportedNames = Set.fromFoldable (map (\(Ident n) -> modNameStr <> "_" <> sanitizeIdent n) coreFnMod.exports)
           localFullEff = computeDirectEffFns valueEnums modNameStr globalAritiesMap globalClassFields Set.empty false false false externalDirectEffs backendMod.bindings
           allEff = Map.union localFullEff externalDirectEffs
           computed = computeModuleSTWorkersWithExternal valueEnums modNameStr globalAritiesMap globalClassFields allEff externalSTWorkers backendMod.bindings
           keep k spec =
             if not (Set.member k exportedNames)
               || Map.member k externalSTWorkers
               || Map.member k modBor
               || Map.member k modRcPbor
               || Map.member k modUnb
               || not (Array.null spec.captures)
               || not (Set.isEmpty spec.borrowedRefCaps)
               || not (isNothing spec.borrowedAdtParam)
               || not (Array.all (\sp -> isSafeElemKind sp.elemKind) spec.stParams)
               || not (isSafeRetKind spec.retKind)
             then Nothing
             else case Map.lookup k modEff of
               Just effInfo
                 | Array.all (\ty -> isSimpleCrossRepr (codegenExprTypeWithValueEnums valueEnums modNameStr true ty)) effInfo.argTypes ->
                     Just (spec { workerName = "Purs_" <> modNameStr <> "::" <> spec.workerName })
               _ -> Nothing
       in Map.mapMaybeWithKey keep computed
