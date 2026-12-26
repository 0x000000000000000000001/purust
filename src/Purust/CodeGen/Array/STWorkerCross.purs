-- | Cross-module STArray worker computation and safe export filtering.
module Purust.CodeGen.Array.STWorkerCross
  ( computeModuleSTWorkersWithExternal
  , computeModuleExportedSTWorkers
  ) where

import Prelude
import Data.Array as Array
import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (Maybe(..), isNothing)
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
  let
    effDecls = Array.concatMap (\g ->
      Array.mapMaybe (\(Tuple (Ident rawNm) expr) ->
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
    ) namedGroups
    goPass depth acc =
      if depth <= 0 || Array.null effDecls then acc
      else
        let next = Array.foldl (\cur d ->
              if Map.member d.name cur then cur
              else Map.union (analyzeSTWorkerGroup valueEnums modNameStr globalAritiesMap globalClassFields directEffFns cur Map.empty [ d ]) cur
            ) acc effDecls
        in if Map.size next == Map.size acc then acc else goPass (depth - 1) next
  in goPass 3 externalSTWorkers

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
