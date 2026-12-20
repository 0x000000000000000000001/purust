-- | Cross-module exported unboxed return (`pub fn <fn>__xunboxed`) analysis.
module Purust.CodeGen.Loop.CrossUnboxedRet
  ( isCrossModuleUnboxedKind
  , computeModuleUnboxedRetFnsWithExports
  , computeModuleUnboxedRetFns
  ) where

import Prelude
import Data.Array as Array
import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe, isJust)
import Data.Newtype (unwrap)
import Data.Set (Set)
import Data.Set as Set
import Data.String as String
import Data.String.Pattern (Pattern(..), Replacement(..))
import Data.Tuple (Tuple(..))
import PureScript.Backend.Optimizer.Convert (BackendModule)
import PureScript.Backend.Optimizer.CoreFn (Ann, ExprType(..), Ident(..), Module(..))
import PureScript.Backend.Optimizer.Semantics (NeutralExpr(..))
import PureScript.Backend.Optimizer.Syntax (BackendSyntax(..))
import Purust.CodeGen.Ir.Core (dedupArgs)
import Purust.CodeGen.Ir.Simplify (tryBranchEtaLift, tryCurriedEffectWorker)
import Purust.CodeGen.Loop.ScalarRec (betaApplyTopLetRec)
import Purust.CodeGen.Loop.UnboxedRecRet (refineUnboxedRecordFns)
import Purust.CodeGen.TypeRepr (classifyExprTypeUnboxed, codegenExprTypeWithValueEnums, extractAbsParams, extractAllArgTypes, extractFinalRetType, leadingAbsArity, normalizeUnboxedFieldTy, recordStructName, sanitizeIdent, stripCodegenWrappers, unwrapType)
import Purust.CodeGen.Types (UnboxedRetKind(..))
import Purust.DataLayout (ValueEnums)
import Purust.Opt.LoopVecOpt (extractArrayElemTy, isSnocStrRetBody)

isCrossModuleUnboxedKind :: UnboxedRetKind -> Boolean
isCrossModuleUnboxedKind = case _ of
  UnboxedTuple _ _ -> true
  UnboxedEither _ _ -> true
  UnboxedEitherTuple _ _ _ -> true
  UnboxedMaybe _ -> true
  UnboxedRecord _ -> true
  UnboxedStrArray -> true
  _ -> false

-- | Compute exported `pub fn <fn>__xunboxed` companions for a module in
-- | topological order. Excludes native-overridden stdlib modules, functions
-- | published via `__pborrow`, and recursive functions with `String` arguments
-- | (which keep local `&str` recursion), guaranteeing 100% cross-module ABI parity.
computeModuleUnboxedRetFns
  :: Map String String
  -> ValueEnums
  -> Map String ExprType
  -> Map String (Array (Tuple String ExprType))
  -> Map String (Set Int)
  -> Map String UnboxedRetKind
  -> Module Ann
  -> BackendModule
  -> Map String UnboxedRetKind
computeModuleUnboxedRetFns renames valueEnums aritiesMap globalClassFields modRcPborrowFns externalUnboxedRetFns (Module coreFnMod) backendMod =
  computeModuleUnboxedRetFnsWithExports renames valueEnums aritiesMap globalClassFields (Set.fromFoldable coreFnMod.exports) (Map.keys modRcPborrowFns) externalUnboxedRetFns backendMod

computeModuleUnboxedRetFnsWithExports
  :: Map String String
  -> ValueEnums
  -> Map String ExprType
  -> Map String (Array (Tuple String ExprType))
  -> Set Ident
  -> Set String
  -> Map String UnboxedRetKind
  -> BackendModule
  -> Map String UnboxedRetKind
computeModuleUnboxedRetFnsWithExports renames valueEnums aritiesMap globalClassFields exportedIdents pborrowKeys externalUnboxedRetFns backendMod =
  let
    modNameStr = String.replaceAll (Pattern ".") (Replacement "_") (unwrap backendMod.name)
    skipMod =
      modNameStr == "Data_Tuple"
        || modNameStr == "Data_Either"
        || modNameStr == "Data_Maybe"
        || modNameStr == "Data_Map_Internal"
        || modNameStr == "Data_List_Types"
        || modNameStr == "Data_List"
  in if skipMod then Map.empty
     else
       let
         isCtorDefExpr e = case stripCodegenWrappers e of
           NeutralExpr (CtorDef _ _ _ _) -> true
           _ -> false
         analyzeGroup g = Array.mapMaybe (\(Tuple ident@(Ident rawName) expr) ->
           let rawIdentName = sanitizeIdent rawName
               identName = modNameStr <> "_" <> rawIdentName
               inferredType = fromMaybe Any (Map.lookup identName aritiesMap)
               argTypes = extractAllArgTypes inferredType
               arity = Array.length argTypes
               retType = extractFinalRetType inferredType
               innerExpr = case expr of
                 NeutralExpr (Typed _ i) -> i
                 _ -> expr
               isSelfRec = g.recursive && Array.length g.bindings == 1
               extracted = case extractAbsParams arity innerExpr of
                 Just res -> Just res
                 Nothing | isSelfRec ->
                   tryBranchEtaLift modNameStr identName rawIdentName aritiesMap globalClassFields argTypes innerExpr
                 Nothing -> Nothing
               paramsArr = case extracted of
                 Just (Tuple p _) -> p
                 Nothing -> Array.mapWithIndex (\i _ -> "a" <> show i) argTypes
               deduped = dedupArgs paramsArr
               prefixArity = leadingAbsArity expr
               betaBody = case extracted of
                 Just (Tuple _ body) ->
                   let bound = Map.fromFoldable (Array.zip deduped argTypes)
                   in if isSelfRec && isJust (tryCurriedEffectWorker modNameStr identName rawIdentName aritiesMap globalClassFields bound deduped argTypes retType body)
                      then Nothing
                      else Just body
                 Nothing ->
                   if isSelfRec then Nothing
                   else if prefixArity > 0 && prefixArity < arity then
                     case extractAbsParams prefixArity expr of
                       Just (Tuple prefixParams body) ->
                         let prefixBound = Map.fromFoldable (Array.filter (\(Tuple nm _) -> nm /= "_") (Array.zip prefixParams (Array.take prefixArity argTypes)))
                             remTypes = Array.drop prefixArity argTypes
                             argNames = Array.mapWithIndex (\i _ -> "__purust_arg_" <> show i) remTypes
                         in betaApplyTopLetRec modNameStr aritiesMap globalClassFields prefixBound retType argNames remTypes body
                       Nothing -> Nothing
                   else
                     let argNames = Array.mapWithIndex (\i _ -> "__purust_arg_" <> show i) argTypes
                     in betaApplyTopLetRec modNameStr aritiesMap globalClassFields Map.empty retType argNames argTypes expr
               hasRecStrArg = g.recursive && Array.any (\t -> unwrapType t == String) argTypes
               isExportedCand = rawIdentName /= "main"
                 && Set.member ident exportedIdents
                 && arity >= 1
                 && not (isCtorDefExpr expr)
                 && not (Set.member identName pborrowKeys)
                 && not hasRecStrArg
                 && Array.all (_ /= "_") deduped
                 && isJust betaBody
           in if rawIdentName /= "main"
                 && arity >= 1
                 && not (isCtorDefExpr expr)
                 && Array.all (_ /= "_") deduped
                 && isJust betaBody
              then
                let mbDirect = classifyExprTypeUnboxed valueEnums modNameStr aritiesMap globalClassFields retType
                in case mbDirect, betaBody, unwrapType retType of
                  Nothing, Just body, Record (Row ps Nothing)
                    | Array.length ps >= 1 && Array.length ps <= 4 ->
                        let sortedPs = Array.sortWith (\(Tuple k _) -> k) ps
                            keys = map (\(Tuple k _) -> k) sortedPs
                            keySet = Set.fromFoldable keys
                            norm = normalizeUnboxedFieldTy valueEnums modNameStr globalClassFields
                        in if Set.size keySet == Array.length keys && recordStructName renames keys /= "Record_a" then
                             Just { identName, isExportedCand, direct: Nothing, recCand: Just { keys, keySet, uk: UnboxedRecord (map (\(Tuple k t) -> Tuple k (norm t)) sortedPs), body, arity } }
                           else Nothing
                  Nothing, Just body, _
                    | isExportedCand
                    , isJust extracted
                    , extractArrayElemTy retType == Just String
                    , isSnocStrRetBody valueEnums modNameStr body ->
                        Just { identName, isExportedCand, direct: Just UnboxedStrArray, recCand: Nothing }
                  Just uk, _, _ | isExportedCand ->
                    let retRepr = codegenExprTypeWithValueEnums valueEnums modNameStr true retType
                        isSelfAdtRewrite = isSelfRec && Array.any (\t -> codegenExprTypeWithValueEnums valueEnums modNameStr true t == retRepr) argTypes
                    in if isSelfAdtRewrite then Nothing
                       else Just { identName, isExportedCand, direct: Just uk, recCand: Nothing }
                  _, _, _ -> Nothing
              else Nothing
         ) g.bindings
         allAnalyzed = Array.concatMap analyzeGroup backendMod.bindings
         exportedKeys = Set.fromFoldable (Array.mapMaybe (\x -> if x.isExportedCand then Just x.identName else Nothing) allAnalyzed)
         directMap = Map.fromFoldable (Array.mapMaybe (\x -> map (Tuple x.identName) x.direct) allAnalyzed)
         initRecCands = Map.fromFoldable (Array.mapMaybe (\x -> map (Tuple x.identName) x.recCand) allAnalyzed)
         refinedRecs = Map.filterKeys (\k -> Set.member k exportedKeys) (refineUnboxedRecordFns modNameStr externalUnboxedRetFns aritiesMap initRecCands)
       in Map.filter isCrossModuleUnboxedKind (Map.union directMap refinedRecs)
