-- | Read-only `Rc<T>` opaque-handle and ADT borrow specialization analysis
-- | propagated bottom-up from FFI `__pborrow` functions across modules.
module Purust.CodeGen.Loop.RcPborrow
  ( RcBorrowSpec
  , computeRcPborrowFns
  , computeModuleRcPborrowFns
  ) where

import Prelude
import Data.Array as Array
import Data.Array.NonEmpty as NonEmptyArray
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe, maybe)
import Data.Newtype (unwrap)
import Data.Set as Set
import Data.String as String
import Data.String.CodeUnits as SCU
import Data.String.Pattern (Pattern(..), Replacement(..))
import Data.Tuple (Tuple(..))
import PureScript.Backend.Optimizer.Convert (BackendBindingGroup, BackendModule)
import PureScript.Backend.Optimizer.CoreFn (Ann, ExprType(..), Ident(..), Module(..))
import PureScript.Backend.Optimizer.Semantics (NeutralExpr(..))
import PureScript.Backend.Optimizer.Syntax (BackendAccessor(..), BackendOperator(..), BackendOperator1(..), BackendSyntax(..))
import PureScript.Backend.Optimizer.Syntax as Syn
import Purust.CodeGen.Ir.Core (dedupArgs)
import Purust.CodeGen.TypeRepr (codegenExprTypeWithValueEnums, directCallName, exprChildren, exprMentionsVar, extractAbsParams, extractAllArgTypes, extractFinalRetType, isEffectNode, localVarName, sanitizeIdent, stripCodegenWrappers, unwrapType)
import Purust.DataLayout (ValueEnums)
import Purust.Opt.MapCowHelpers (isStandardMapReprIn)

type RcBorrowSpec = { paramIdx :: Int, adtRepr :: String, innerAdt :: String, rcBorrow :: Boolean }

-- | Bottom-up fixpoint for pure functions whose `Rc<T>` parameter (opaque FFI
-- | handle or ADT wrapping one) is only borrowed by `ffiPborrowFns`, recursive
-- | self-calls, or other read-only `rcBorrow` callees.
computeRcPborrowFns
  :: ValueEnums
  -> String
  -> Map.Map String ExprType
  -> Map.Map String (Set.Set Int)
  -> Set.Set String
  -> Boolean
  -> Set.Set Ident
  -> Array (BackendBindingGroup Ident NeutralExpr)
  -> Map.Map String RcBorrowSpec
computeRcPborrowFns valueEnums modNameStr aritiesMap externalPborrows excluded exportedNonRecOnly exportedIdents groups =
  if Map.isEmpty externalPborrows then Map.empty
  else
    let
      identOf mbId lvl = case mbId of
        Just (Ident n) -> sanitizeIdent n
        Nothing -> "lvl_" <> show (unwrap lvl)
      isEffectRetTy ty = case unwrapType ty of
        ADT _ fqn _ -> Array.last fqn == Just "Effect"
        _ -> false
      hasFuncArg = Array.any (\ty -> case unwrapType ty of
        Func _ _ -> true
        _ -> false)
      hasAbsOrLetRec e@(NeutralExpr syn) = case syn of
        Abs _ _ -> true
        UncurriedAbs _ _ -> true
        UncurriedEffectAbs _ _ -> true
        LetRec _ _ _ -> true
        _ -> Array.any hasAbsOrLetRec (exprChildren e)
      candidates = Array.concatMap (\g ->
        let isSelfRec = g.recursive && Array.length g.bindings == 1
        in if exportedNonRecOnly && g.recursive then []
           else if g.recursive && not isSelfRec then []
           else Array.mapMaybe (\(Tuple ident@(Ident rawNm) expr) ->
             let identName = modNameStr <> "_" <> sanitizeIdent rawNm
                 fnTy = fromMaybe Any (Map.lookup identName aritiesMap)
                 argTypes = extractAllArgTypes fnTy
                 retType = extractFinalRetType fnTy
                 retRepr = codegenExprTypeWithValueEnums valueEnums modNameStr true retType
                 innerExpr = case expr of
                   NeutralExpr (Typed _ inner) -> inner
                   _ -> expr
             in if rawNm == "main"
                   || Set.member identName excluded
                   || (exportedNonRecOnly && not (Set.member ident exportedIdents))
                   || Array.null argTypes
                   || isEffectRetTy retType
                   || isEffectNode innerExpr
                   || (exportedNonRecOnly && hasFuncArg argTypes)
                then Nothing
                else case extractAbsParams (Array.length argTypes) innerExpr of
                  Just (Tuple params body)
                    | not (isEffectNode body)
                    , not exportedNonRecOnly || not (hasAbsOrLetRec body) ->
                        let deduped = dedupArgs params
                            rcParams = Array.mapMaybe (\(Tuple i (Tuple pNm ty)) ->
                              let pSan = sanitizeIdent pNm
                                  repr = codegenExprTypeWithValueEnums valueEnums modNameStr false ty
                              in if pSan /= "_"
                                    && String.indexOf (Pattern "std::rc::Rc<") repr == Just 0
                                    && SCU.takeRight 1 repr == ">"
                                    && not (isStandardMapReprIn aritiesMap modNameStr repr)
                                    && repr /= retRepr
                                 then Just { paramIdx: i, pSan, adtRepr: repr, innerAdt: SCU.dropRight 1 (SCU.drop 12 repr) }
                                 else Nothing
                            ) (Array.mapWithIndex Tuple (Array.zip deduped argTypes))
                        in if Array.null rcParams then Nothing
                           else Just { identName, isSelfRec, body, rcParams }
                  _ -> Nothing
           ) g.bindings
      ) groups
      calleeArity fnNm = maybe 0 (Array.length <<< extractAllArgTypes) (Map.lookup fnNm aritiesMap)
      isDirectOrFieldOf pName a =
        localVarName a == Just pName || case stripCodegenWrappers a of
          NeutralExpr (Accessor base (GetCtorField _ _ _ _ _ _)) -> localVarName base == Just pName
          _ -> false
      onlyPborrowUse pborrowMap mbSelf pName pIdx = go
        where
        checkCall fn args =
          case directCallName modNameStr fn of
            Just fnNm | calleeArity fnNm == Array.length args ->
              if Just fnNm == mbSelf then
                Array.all (\(Tuple j a) -> if j == pIdx then localVarName a == Just pName else go a) (Array.mapWithIndex Tuple args)
              else
                let allowed = fromMaybe Set.empty (Map.lookup fnNm pborrowMap)
                in if Set.isEmpty allowed then go fn && Array.all go args
                   else Array.all (\(Tuple j a) -> (Set.member j allowed && localVarName a == Just pName) || go a) (Array.mapWithIndex Tuple args)
            _ -> go fn && Array.all go args
        go e@(NeutralExpr syn) = if isEffectNode e then not (exprMentionsVar pName e) else case syn of
          Typed _ inner -> go inner
          Syn.TypeApp inner _ -> go inner
          PrimOp (Op1 (OpIsTag _) a) | localVarName a == Just pName -> true
          Accessor base (GetCtorField _ _ _ _ _ _) | localVarName base == Just pName -> true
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
            in Array.all (\(Tuple _ v) -> not (exprMentionsVar pName v)) bsArr && (shadowed || go b)
          _ -> Array.all go (exprChildren e)
      hasPborrowCall pborrowMap pName = go
        where
        checkCall fn args =
          (case directCallName modNameStr fn of
            Just fnNm | Just idxs <- Map.lookup fnNm pborrowMap, calleeArity fnNm == Array.length args ->
              Array.any (\(Tuple j a) -> Set.member j idxs && isDirectOrFieldOf pName a) (Array.mapWithIndex Tuple args)
            _ -> false)
          || go fn || Array.any go args
        go e@(NeutralExpr syn) = if isEffectNode e then false else case syn of
          Typed _ inner -> go inner
          Syn.TypeApp inner _ -> go inner
          App fn as -> checkCall fn (NonEmptyArray.toArray as)
          UncurriedApp fn args -> checkCall fn args
          Let mbId lvl v b -> go v || (identOf mbId lvl /= pName && go b)
          Abs _ _ -> false
          UncurriedAbs _ _ -> false
          UncurriedEffectAbs _ _ -> false
          LetRec _ _ _ -> false
          _ -> Array.any go (exprChildren e)
      step curRes =
        let pborrowMap = Map.union externalPborrows (map (\ab -> Set.singleton ab.paramIdx) curRes)
        in Array.foldl (\acc c ->
          if Map.member c.identName acc then acc
          else
            let mbSelf = if c.isSelfRec then Just c.identName else Nothing
            in case Array.find (\rp -> hasPborrowCall pborrowMap rp.pSan c.body && onlyPborrowUse pborrowMap mbSelf rp.pSan rp.paramIdx c.body) c.rcParams of
              Just rp -> Map.insert c.identName { paramIdx: rp.paramIdx, adtRepr: rp.adtRepr, innerAdt: rp.innerAdt, rcBorrow: true } acc
              Nothing -> acc
        ) curRes candidates
      fixpoint n cur
        | n <= 0 = cur
        | otherwise =
            let next = step cur
            in if Map.size next == Map.size cur then cur else fixpoint (n - 1) next
    in if Array.null candidates then Map.empty else fixpoint 6 Map.empty

-- | Compute cross-module exported `__pborrow` companions for non-recursive pure
-- | functions that borrow an `Rc<T>` opaque FFI handle or ADT wrapping one.
computeModuleRcPborrowFns
  :: ValueEnums
  -> Map.Map String ExprType
  -> Map.Map String (Set.Set Int)
  -> Map.Map String (Set.Set Int)
  -> Module Ann
  -> BackendModule
  -> Map.Map String (Set.Set Int)
computeModuleRcPborrowFns valueEnums aritiesMap externalPborrows modStrBorrowFns (Module coreFnMod) backendMod =
  let modNameStr = String.replaceAll (Pattern ".") (Replacement "_") (unwrap backendMod.name)
  in if modNameStr == "Data_Map_Internal" || modNameStr == "Data_List_Types" || modNameStr == "Data_List" then Map.empty
     else
       let exportedIdents = Set.fromFoldable coreFnMod.exports
           found = computeRcPborrowFns valueEnums modNameStr aritiesMap externalPborrows (Map.keys modStrBorrowFns) true exportedIdents backendMod.bindings
       in map (\ab -> Set.singleton ab.paramIdx) found
