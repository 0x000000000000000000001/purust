-- | Multi-parameter read-only `Rc<T>` (including `Map`), `PursString`, and
-- | `Value` (`Record`/`Array`/`TypeVar`) borrow specialization analysis
-- | propagated bottom-up across modules (`__pborrow`).
module Purust.CodeGen.Loop.RcPborrow
  ( computeRcPborrowFns
  , computeModuleRcPborrowFns
  , computeModuleRcPborrowWithExports
  ) where

import Prelude
import Data.Array as Array
import Data.Array.NonEmpty as NonEmptyArray
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe, isJust, maybe)
import Data.Newtype (unwrap)
import Data.Set as Set
import Data.String as String
import Data.String.CodeUnits as SCU
import Data.String.Pattern (Pattern(..), Replacement(..))
import Data.Tuple (Tuple(..))
import PureScript.Backend.Optimizer.Convert (BackendBindingGroup, BackendModule)
import PureScript.Backend.Optimizer.CoreFn (Ann, ExprType(..), Ident(..), Module(..), ModuleName(..), ProperName(..), Qualified(..))
import PureScript.Backend.Optimizer.Semantics (NeutralExpr(..))
import PureScript.Backend.Optimizer.Syntax (BackendAccessor(..), BackendOperator(..), BackendOperator1(..), BackendOperator2(..), BackendSyntax(..))
import PureScript.Backend.Optimizer.Syntax as Syn
import Purust.CodeGen.Ir.Analysis (isEffectOrSTType, varyingLoopParams)
import Purust.CodeGen.Ir.Core (dedupArgs, directSelfCallsOnly, exprSizeWithin, hasTailSelfCall)
import Purust.CodeGen.Ir.Simplify (tryCurriedEffectWorker)
import Purust.CodeGen.Loop.BorrowFns (computeStrBorrowFns)
import Purust.CodeGen.TypeRepr (codegenExprTypeWithValueEnums, directCallName, exprChildren, exprMentionsVar, extractAbsParams, extractAllArgTypes, extractFinalRetType, freeVariables, isEffectNode, localVarName, sanitizeIdent, stripCodegenWrappers, unwrapType)
import Purust.DataLayout (ValueEnums)
import Purust.Opt.MapCowHelpers (isStandardMapReprIn)

isReadOnlyMapFn :: String -> Boolean
isReadOnlyMapFn fnNm =
  fnNm == "Data_Map_Internal_lookup"
    || fnNm == "Data_Map_Internal_member"
    || fnNm == "Data_Map_Internal_size"
    || fnNm == "Data_Map_Internal_isEmpty"
    || fnNm == "Data_Map_Internal_keys"
    || fnNm == "Data_Map_Internal_values"
    || fnNm == "Data_Map_Internal_toUnfoldable"
    || fnNm == "Data_Map_Internal_foldl"
    || fnNm == "Data_Map_Internal_foldr"
    || fnNm == "Data_Map_Internal_findMin"
    || fnNm == "Data_Map_Internal_findMax"
    || fnNm == "Data_Map_Internal_lookupLE"
    || fnNm == "Data_Map_Internal_lookupGE"
    || fnNm == "Data_Map_Internal_lookupLT"
    || fnNm == "Data_Map_Internal_lookupGT"
    || fnNm == "Data_Set_member"
    || fnNm == "Data_Set_size"
    || fnNm == "Data_Set_isEmpty"

isReadOnlyMapKeyFn :: String -> Boolean
isReadOnlyMapKeyFn fnNm =
  fnNm == "Data_Map_Internal_lookup"
    || fnNm == "Data_Map_Internal_member"
    || fnNm == "Data_Map_Internal_lookupLE"
    || fnNm == "Data_Map_Internal_lookupGE"
    || fnNm == "Data_Map_Internal_lookupLT"
    || fnNm == "Data_Map_Internal_lookupGT"
    || fnNm == "Data_Set_member"

readOnlyArrayParamIdx :: String -> Int -> Maybe Int
readOnlyArrayParamIdx fnNm nArgs = case fnNm, nArgs of
  "Data_Array_length", 1 -> Just 0
  "Data_Array_unsafeIndexImpl", 2 -> Just 0
  "Data_Array_indexImpl", 4 -> Just 2
  "Data_Array_slice", 3 -> Just 2
  _, _ -> Nothing

-- | Bottom-up fixpoint for pure functions whose `Rc<T>` (including `Map` and ADTs)
-- | or `PursString` parameters are strictly read-only (borrowed by `__pborrow`
-- | callees, `OpIsTag`/`GetCtorField`, read-only `Map` operations, or recursive
-- | self-calls), never captured in closures, and invariant across TCO tail calls.
computeRcPborrowFns
  :: ValueEnums
  -> String
  -> Map.Map String ExprType
  -> Map.Map String (Array (Tuple String ExprType))
  -> Map.Map String (Set.Set Int)
  -> Set.Set String
  -> Boolean
  -> Set.Set Ident
  -> Array (BackendBindingGroup Ident NeutralExpr)
  -> Map.Map String (Set.Set Int)
computeRcPborrowFns valueEnums modNameStr aritiesMap globalClassFields externalPborrows excluded exportedOnly exportedIdents groups =
  let
    identOf mbId lvl = case mbId of
      Just (Ident n) -> sanitizeIdent n
      Nothing -> "lvl_" <> show (unwrap lvl)
    isFuncRet ty = case unwrapType ty of
      Func _ _ -> true
      _ -> false
    isScalarRet ty = case unwrapType ty of
      Int -> true
      Number -> true
      Boolean -> true
      Char -> true
      String -> true
      _ -> false
    constructsRepr targetRepr = goC
      where
      goC e@(NeutralExpr syn) = case syn of
        CtorSaturated (Qualified mbM _) _ (ProperName tNm) _ _ ->
          let m = case mbM of
                Just (ModuleName mn) -> String.replaceAll (Pattern ".") (Replacement "_") mn
                Nothing -> modNameStr
              r = "std::rc::Rc<" <> (if m == modNameStr then "crate::" else "Purs_" <> m <> "::") <> sanitizeIdent tNm <> ">"
          in r == targetRepr || Array.any goC (exprChildren e)
        _ -> Array.any goC (exprChildren e)
    candidates = Array.concatMap (\g ->
      let isSelfRec = g.recursive && Array.length g.bindings == 1
      in Array.mapMaybe (\(Tuple ident@(Ident rawNm) expr) ->
           let rawIdentName = sanitizeIdent rawNm
               identName = modNameStr <> "_" <> rawIdentName
               fnTy = fromMaybe Any (Map.lookup identName aritiesMap)
               argTypes = extractAllArgTypes fnTy
               retType = extractFinalRetType fnTy
               retRepr = codegenExprTypeWithValueEnums valueEnums modNameStr true retType
               innerExpr = case expr of
                 NeutralExpr (Typed _ inner) -> inner
                 _ -> expr
           in if rawNm == "main"
                 || Set.member identName excluded
                 || Array.null argTypes
                 || isEffectOrSTType retType
                 || isFuncRet retType
                 || isEffectNode innerExpr
              then Nothing
              else case extractAbsParams (Array.length argTypes) innerExpr of
                Just (Tuple params body)
                  | not (isEffectNode body)
                  , exprSizeWithin 60000 body ->
                      let deduped = dedupArgs params
                          bound = Map.fromFoldable (Array.zip deduped argTypes)
                          isCurriedEff = isSelfRec && isJust (tryCurriedEffectWorker modNameStr identName rawIdentName aritiesMap globalClassFields bound deduped argTypes retType body)
                          mbLoop = if isSelfRec then Just { name: identName, params: deduped, view: Nothing, tco: true, impl: Nothing, captures: [], int32Vars: Set.empty } else Nothing
                          tailVarying =
                            if isSelfRec && hasTailSelfCall modNameStr mbLoop body then
                              varyingLoopParams modNameStr identName deduped body
                            else Set.empty
                          rcParams = Array.mapMaybe (\(Tuple i (Tuple pNm ty)) ->
                            let pSan = sanitizeIdent pNm
                                repr = codegenExprTypeWithValueEnums valueEnums modNameStr false ty
                                isRc = String.indexOf (Pattern "std::rc::Rc<") repr == Just 0 && SCU.takeRight 1 repr == ">"
                                isMap = isRc && isStandardMapReprIn aritiesMap modNameStr repr
                                isPursStr = repr == "purust_core::PursString"
                                isVal = repr == "crate::UnknownType"
                            in if pSan /= "_"
                                  && (isRc || isPursStr || isVal)
                                  && not (Set.member pSan tailVarying)
                                  && exprMentionsVar pSan body
                                  && localVarName (stripCodegenWrappers body) /= Just pSan
                                  && not (isRc && repr == retRepr && constructsRepr repr body)
                               then Just { paramIdx: i, pSan, isMap, isPursStr, isVal }
                               else Nothing
                          ) (Array.mapWithIndex Tuple (Array.zip deduped argTypes))
                      in if isCurriedEff
                            || Array.null rcParams
                            || not (Array.any (not <<< _.isVal) rcParams)
                            || (isSelfRec && String.indexOf (Pattern "std::rc::Rc<crate::") retRepr == Just 0 && constructsRepr retRepr body)
                            || (isSelfRec && isScalarRet retType && case rcParams of
                                  [ rp ] -> not rp.isMap && not rp.isPursStr && not rp.isVal
                                  _ -> false)
                         then Nothing
                         else Just { ident, identName, isSelfRec, body, rcParams }
                _ -> Nothing
         ) g.bindings
    ) groups
    calleeArity fnNm = maybe 0 (Array.length <<< extractAllArgTypes) (Map.lookup fnNm aritiesMap)
    isDirectOrFieldOf pName a =
      localVarName a == Just pName || case stripCodegenWrappers a of
        NeutralExpr (Accessor base (GetCtorField _ _ _ _ _ _)) -> localVarName base == Just pName
        _ -> false
    rootOf e = case stripCodegenWrappers e of
      NeutralExpr (Accessor b (GetProp _)) -> rootOf b
      _ -> localVarName e
    stripLeadingAbs = goA []
      where
      goA acc e = case stripCodegenWrappers e of
        NeutralExpr (Abs ps body) ->
          let pNames = map (\(Tuple mbId lvl) -> identOf mbId lvl) (NonEmptyArray.toArray ps)
          in goA (acc <> pNames) body
        NeutralExpr (UncurriedAbs ps body) ->
          let pNames = map (\(Tuple mbId lvl) -> identOf mbId lvl) ps
          in goA (acc <> pNames) body
        other -> Tuple acc other
    matchDirectLetRec bs b = case NonEmptyArray.toArray bs of
      [ Tuple (Ident n) val ] ->
        let nSan = sanitizeIdent n
        in if not (Set.member nSan (freeVariables val)) then Just { nSan, params: [], lrBody: val }
           else
             let Tuple params lrBody = stripLeadingAbs val
                 ar = Array.length params
             in if ar > 0 && directSelfCallsOnly nSan ar lrBody && directSelfCallsOnly nSan ar b
                  then Just { nSan, params, lrBody }
                  else Nothing
      _ -> Nothing
    onlyPborrowUse pborrowMap mbSelf pName pIdx isMap isPursStr isVal = go
      where
      checkCall fn args =
        let nArgs = Array.length args
        in case directCallName modNameStr fn of
          Just fnNm | calleeArity fnNm == nArgs ->
            if Just fnNm == mbSelf then
              Array.all (\(Tuple j a) -> (j == pIdx && (if isVal || isPursStr then localVarName a == Just pName else isDirectOrFieldOf pName a)) || go a) (Array.mapWithIndex Tuple args)
            else if isMap && isReadOnlyMapFn fnNm && nArgs >= 1 then
              Array.all (\(Tuple j a) -> (j == nArgs - 1 && localVarName a == Just pName) || go a) (Array.mapWithIndex Tuple args)
            else if isPursStr && isReadOnlyMapKeyFn fnNm && nArgs >= 2 then
              Array.all (\(Tuple j a) -> (j == nArgs - 2 && localVarName a == Just pName) || go a) (Array.mapWithIndex Tuple args)
            else if isVal && isJust (readOnlyArrayParamIdx fnNm nArgs) then
              case readOnlyArrayParamIdx fnNm nArgs of
                Just arrIdx -> Array.all (\(Tuple j a) -> (j == arrIdx && localVarName a == Just pName) || go a) (Array.mapWithIndex Tuple args)
                Nothing -> go fn && Array.all go args
            else
              let allowed = fromMaybe Set.empty (Map.lookup fnNm pborrowMap)
              in if Set.isEmpty allowed then go fn && Array.all go args
                 else Array.all (\(Tuple j a) -> (Set.member j allowed && localVarName a == Just pName) || go a) (Array.mapWithIndex Tuple args)
          _ -> go fn && Array.all go args
      go e@(NeutralExpr syn) = if isEffectNode e then not (exprMentionsVar pName e) else case syn of
        Typed _ inner -> go inner
        Syn.TypeApp inner _ -> go inner
        Update base _ | isVal && rootOf base == Just pName -> false
        PrimOp (Op1 (OpIsTag _) a) | not isPursStr && not isVal && localVarName a == Just pName -> true
        Accessor base (GetCtorField _ _ _ _ _ _) | not isPursStr && not isVal && localVarName base == Just pName -> true
        Accessor base (GetProp _) | isVal && localVarName base == Just pName -> true
        Accessor base (GetIndex _) | isVal && localVarName base == Just pName -> true
        PrimOp (Op1 OpArrayLength a) | isVal && localVarName a == Just pName -> true
        PrimOp (Op2 OpArrayIndex a b) | isVal && localVarName a == Just pName -> go b
        PrimOp (Op2 (OpStringOrd _) l r) | isPursStr ->
          (localVarName l == Just pName || go l) && (localVarName r == Just pName || go r)
        App fn as -> checkCall fn (NonEmptyArray.toArray as)
        UncurriedApp fn args -> checkCall fn args
        Local mbId lvl -> identOf mbId lvl /= pName
        Let mbId lvl v b -> go v && (identOf mbId lvl == pName || go b)
        Abs _ _ -> not (exprMentionsVar pName e)
        UncurriedAbs _ _ -> not (exprMentionsVar pName e)
        UncurriedEffectAbs _ _ -> not (exprMentionsVar pName e)
        LetRec _ bs b ->
          let bsArr = NonEmptyArray.toArray bs
              shadowed = Array.any (\(Tuple (Ident n) _) -> sanitizeIdent n == pName) bsArr
          in case (if isPursStr then Nothing else matchDirectLetRec bs b) of
            Just lr ->
              let shadowedLr = lr.nSan == pName || Array.elem pName lr.params
              in (shadowedLr || go lr.lrBody) && (lr.nSan == pName || go b)
            Nothing -> Array.all (\(Tuple _ v) -> not (exprMentionsVar pName v)) bsArr && (shadowed || go b)
        _ -> Array.all go (exprChildren e)
    hasPborrowUse pborrowMap pName isMap isPursStr isVal = go
      where
      checkCall fn args =
        let nArgs = Array.length args
        in (case directCallName modNameStr fn of
          Just fnNm | calleeArity fnNm == nArgs ->
            if isMap && isReadOnlyMapFn fnNm && nArgs >= 1 then
              maybe false (\a -> localVarName a == Just pName) (Array.index args (nArgs - 1))
            else if isPursStr && isReadOnlyMapKeyFn fnNm && nArgs >= 2 then
              maybe false (\a -> localVarName a == Just pName) (Array.index args (nArgs - 2))
            else if isVal && isJust (readOnlyArrayParamIdx fnNm nArgs) then
              case readOnlyArrayParamIdx fnNm nArgs of
                Just arrIdx -> maybe false (\a -> localVarName a == Just pName) (Array.index args arrIdx)
                Nothing -> false
            else case Map.lookup fnNm pborrowMap of
              Just idxs ->
                Array.any (\(Tuple j a) -> Set.member j idxs && (if isVal then localVarName a == Just pName else isDirectOrFieldOf pName a)) (Array.mapWithIndex Tuple args)
              Nothing -> false
          _ -> false)
        || go fn || Array.any go args
      go e@(NeutralExpr syn) = if isEffectNode e then false else case syn of
        Typed _ inner -> go inner
        Syn.TypeApp inner _ -> go inner
        PrimOp (Op1 (OpIsTag _) a) | not isPursStr && not isVal && localVarName a == Just pName -> true
        Accessor base (GetCtorField _ _ _ _ _ _) | not isPursStr && not isVal && localVarName base == Just pName -> true
        Accessor base (GetProp _) | isVal && localVarName base == Just pName -> true
        Accessor base (GetIndex _) | isVal && localVarName base == Just pName -> true
        PrimOp (Op1 OpArrayLength a) | isVal && localVarName a == Just pName -> true
        PrimOp (Op2 OpArrayIndex a _) | isVal && localVarName a == Just pName -> true
        App fn as -> checkCall fn (NonEmptyArray.toArray as)
        UncurriedApp fn args -> checkCall fn args
        Let mbId lvl v b -> go v || (identOf mbId lvl /= pName && go b)
        Abs _ _ -> false
        UncurriedAbs _ _ -> false
        UncurriedEffectAbs _ _ -> false
        LetRec _ bs b -> case (if isPursStr then Nothing else matchDirectLetRec bs b) of
          Just lr ->
            let shadowedLr = lr.nSan == pName || Array.elem pName lr.params
            in (not shadowedLr && go lr.lrBody) || (lr.nSan /= pName && go b)
          Nothing -> false
        _ -> Array.any go (exprChildren e)
    initRes = Map.fromFoldable (map (\c -> Tuple c.identName (Set.fromFoldable (map _.paramIdx c.rcParams))) candidates)
    step curRes =
      let pborrowMap = Map.union externalPborrows curRes
      in Array.foldl (\acc c ->
        case Map.lookup c.identName curRes of
          Nothing -> acc
          Just curIdxs ->
            let mbSelf = if c.isSelfRec then Just c.identName else Nothing
                keptParams = Array.filter (\rp ->
                  Set.member rp.paramIdx curIdxs
                    && hasPborrowUse pborrowMap rp.pSan rp.isMap rp.isPursStr rp.isVal c.body
                    && onlyPborrowUse pborrowMap mbSelf rp.pSan rp.paramIdx rp.isMap rp.isPursStr rp.isVal c.body
                ) c.rcParams
                kept = Set.fromFoldable (map _.paramIdx keptParams)
            in if Set.isEmpty kept || not (Array.any (not <<< _.isVal) keptParams) then acc else Map.insert c.identName kept acc
      ) Map.empty candidates
    fixpoint n cur
      | n <= 0 = cur
      | otherwise =
          let next = step cur
          in if next == cur then cur else fixpoint (n - 1) next
    exportedNameSet = Set.fromFoldable (Array.mapMaybe (\c -> if Set.member c.ident exportedIdents then Just c.identName else Nothing) candidates)
    resolved = if Array.null candidates then Map.empty else fixpoint 6 initRes
  in if exportedOnly then Map.filterKeys (\k -> Set.member k exportedNameSet) resolved else resolved

-- | Compute cross-module exported `__pborrow` companions for pure functions
-- | that borrow read-only `Rc<T>` (including `Map` and ADTs) or `PursString` params.
computeModuleRcPborrowWithExports
  :: ValueEnums
  -> Map.Map String ExprType
  -> Map.Map String (Array (Tuple String ExprType))
  -> Map.Map String (Set.Set Int)
  -> Map.Map String (Set.Set Int)
  -> Set.Set Ident
  -> BackendModule
  -> Map.Map String (Set.Set Int)
computeModuleRcPborrowWithExports valueEnums aritiesMap globalClassFields externalPborrows externalStrBorrowFns exportedIdents backendMod =
  let modNameStr = String.replaceAll (Pattern ".") (Replacement "_") (unwrap backendMod.name)
      skipMod =
        modNameStr == "Data_Tuple"
          || modNameStr == "Data_Either"
          || modNameStr == "Data_Maybe"
          || modNameStr == "Data_Map_Internal"
          || modNameStr == "Data_Map"
          || modNameStr == "Data_List_Types"
          || modNameStr == "Data_List"
          || modNameStr == "Data_Array"
          || modNameStr == "Data_String_CodeUnits"
          || modNameStr == "Data_String_CodePoints"
          || modNameStr == "Data_String_Common"
      rawStrBorrowKeys =
        Map.keys (computeStrBorrowFns modNameStr aritiesMap globalClassFields externalStrBorrowFns exportedIdents backendMod.bindings)
  in if skipMod then Map.empty
     else computeRcPborrowFns valueEnums modNameStr aritiesMap globalClassFields externalPborrows rawStrBorrowKeys true exportedIdents backendMod.bindings

computeModuleRcPborrowFns
  :: ValueEnums
  -> Map.Map String ExprType
  -> Map.Map String (Array (Tuple String ExprType))
  -> Map.Map String (Set.Set Int)
  -> Map.Map String (Set.Set Int)
  -> Module Ann
  -> BackendModule
  -> Map.Map String (Set.Set Int)
computeModuleRcPborrowFns valueEnums aritiesMap globalClassFields externalPborrows externalStrBorrowFns (Module coreFnMod) backendMod =
  computeModuleRcPborrowWithExports valueEnums aritiesMap globalClassFields externalPborrows externalStrBorrowFns (Set.fromFoldable coreFnMod.exports) backendMod
