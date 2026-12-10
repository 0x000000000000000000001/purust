-- | Endo list builder discovery and TRMC list-filter analysis.
module Purust.CodeGen.List.FilterAnalysis
  ( computeEndoListBuilders
  , analyzeTrmcListFilter
  ) where

import Prelude
import PureScript.Backend.Optimizer.Syntax (BackendSyntax(..), BackendAccessor(..), BackendOperator(..), BackendOperator1(..), BackendOperator2(..), Pair(..))
import PureScript.Backend.Optimizer.Syntax as Syn
import PureScript.Backend.Optimizer.Convert (BackendBindingGroup)
import PureScript.Backend.Optimizer.Semantics (NeutralExpr(..))
import Purust.DataLayout (ValueEnums)
import PureScript.Backend.Optimizer.CoreFn (ExprType(..), Ident(..), ModuleName(..), Qualified(..))
import PureScript.Backend.Optimizer.CoreFn as CoreFn
import Data.String as String
import Data.String.CodeUnits as SCU
import Data.String.Pattern (Pattern(..), Replacement(..))
import Data.Array as Array
import Data.Array.NonEmpty as NonEmptyArray
import Data.Newtype (unwrap)
import Data.Tuple (Tuple(..))
import Data.Set as Set
import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe)
import Purust.CodeGen.Types (TrmcListFilterSpec)
import Purust.CodeGen.TypeRepr (unwrapType, codegenExprTypeWithValueEnums, extractAllArgTypes, extractFinalRetType, extractAbsParams, exprChildren, boundNames, stripCodegenWrappers, directCallName, inlineLeadingJoins, localVarName, freeVariables, sanitizeIdent)
import Purust.CodeGen.Ir.Core (dedupArgs, substLocalVar)

computeEndoListBuilders
  :: String
  -> Map String ExprType
  -> Array (BackendBindingGroup Ident NeutralExpr)
  -> Map String { params :: Array (Tuple String ExprType), accParam :: String, body :: NeutralExpr }
computeEndoListBuilders modNameStr aritiesMap groups =
  let
    isListTy ty = case unwrapType ty of
      ADT _ [ "Data", "List", "Types", "List" ] _ -> true
      CoreFn.TypeApp (ADT _ [ "Data", "List", "Types", "List" ] _) _ -> true
      _ -> false
    matchCons e = case stripCodegenWrappers e of
      NeutralExpr (CtorSaturated (Qualified (Just (ModuleName "Data.List.Types")) _) _ _ (Ident "Cons") [ Tuple _ el, Tuple _ rest ]) ->
        Just { el, rest }
      NeutralExpr (App f as)
        | directCallName modNameStr f == Just "Data_List_Types_Cons"
        , [ el, rest ] <- NonEmptyArray.toArray as ->
            Just { el, rest }
      _ -> Nothing
    isValidBuilder fnName arity accParam = go
      where
      noAccOrSelf e = not (Set.member accParam (freeVariables e)) && not (mentionsSelf e)
      mentionsSelf e =
        directCallName modNameStr e == Just fnName || Array.any mentionsSelf (exprChildren e)
      go e = case stripCodegenWrappers e of
        NeutralExpr (Fail _) -> true
        NeutralExpr (Local _ _) -> localVarName e == Just accParam
        _ -> case matchCons e of
          Just c -> noAccOrSelf c.el && go c.rest
          Nothing -> case stripCodegenWrappers e of
            NeutralExpr (App fn args)
              | directCallName modNameStr fn == Just fnName && NonEmptyArray.length args == arity ->
                  let as = NonEmptyArray.toArray args
                  in case Array.unsnoc as of
                    Just { init: preArgs, last: restArg } -> Array.all noAccOrSelf preArgs && go restArg
                    Nothing -> false
            NeutralExpr (Branch bs def) ->
              Array.all (\(Pair c b) -> noAccOrSelf c && go b) (NonEmptyArray.toArray bs) && go def
            NeutralExpr (Let mbId lvl v b) ->
              let nm = case mbId of
                    Just (Ident n) -> sanitizeIdent n
                    Nothing -> "lvl_" <> show (unwrap lvl)
              in nm /= accParam && noAccOrSelf v && go b
            _ -> false
    analyzeGroup g = case g.recursive, g.bindings of
      true, [ Tuple (Ident rawNm) expr ] ->
        let fnName = modNameStr <> "_" <> sanitizeIdent rawNm
            fnTy = fromMaybe Any (Map.lookup fnName aritiesMap)
            argTys = extractAllArgTypes fnTy
            retTy = extractFinalRetType fnTy
            arity = Array.length argTys
            innerExpr = case expr of
              NeutralExpr (Typed _ i) -> i
              _ -> expr
        in if arity < 2 || not (isListTy retTy) then Nothing
           else case Array.unsnoc argTys, extractAbsParams arity innerExpr of
             Just { init: preTys, last: accTy }, Just (Tuple params body)
               | isListTy accTy ->
                   let deduped = dedupArgs params
                   in case Array.unsnoc deduped of
                     Just { init: prePs, last: rawAccP } ->
                       let accParam = sanitizeIdent rawAccP
                           prePairs = Array.zip (map sanitizeIdent prePs) preTys
                       in if accParam /= "_" && Array.all (\(Tuple p _) -> p /= "_") prePairs && isValidBuilder fnName arity accParam body
                          then Just (Tuple fnName { params: prePairs, accParam, body })
                          else Nothing
                     Nothing -> Nothing
             _, _ -> Nothing
      _, _ -> Nothing
  in Map.fromFoldable (Array.mapMaybe analyzeGroup groups)

-- | Detect a 1-parameter recursive filter `LetRec` over any 2-constructor
-- | `Nil() | Cons(head, tail)` list ADT so it lowers to an iterative,
-- | stack-safe, in-place TRMC pointer-splicing loop (zero allocation on unique
-- | lists, immutable shared-suffix rebuild on shared lists).
analyzeTrmcListFilter
  :: ValueEnums
  -> String
  -> Map.Map String ExprType
  -> String
  -> Array (Tuple String ExprType)
  -> Array (Tuple String ExprType)
  -> ExprType
  -> NeutralExpr
  -> Maybe TrmcListFilterSpec
analyzeTrmcListFilter valueEnums currentMod aritiesMap fnName paramPairs capPairs refinedRetType innerExpr =
  case paramPairs of
    [ Tuple pRaw pTy ] ->
      let
        pSan = sanitizeIdent pRaw
        listRepr = codegenExprTypeWithValueEnums valueEnums currentMod false pTy
        retRepr = codegenExprTypeWithValueEnums valueEnums currentMod true refinedRetType
        isBoxedAdt = pSan /= "_"
          && String.indexOf (Pattern "std::rc::Rc<") listRepr == Just 0
          && SCU.takeRight 1 listRepr == ">"
          && retRepr == listRepr
        innerAdt = SCU.dropRight 1 (SCU.drop 12 listRepr)
        identOf mbId lvl = case mbId of
          Just (Ident n) -> sanitizeIdent n
          Nothing -> "lvl_" <> show (unwrap lvl)
        modOf mbM = case mbM of
          Just (ModuleName mn) -> String.replaceAll (Pattern ".") (Replacement "_") mn
          Nothing -> currentMod
        matchTagOnP e = case stripCodegenWrappers e of
          NeutralExpr (PrimOp (Op1 (OpIsTag (Qualified mbM (Ident cn))) a))
            | localVarName a == Just pSan -> Just { modName: modOf mbM, ctorName: sanitizeIdent cn }
          _ -> Nothing
        isNilReturn nilMod nilCn e = case stripCodegenWrappers e of
          NeutralExpr (Local _ _) -> localVarName e == Just pSan
          NeutralExpr (CtorSaturated (Qualified mbM _) _ _ (Ident cn) fs) ->
            Array.null fs && modOf mbM == nilMod && sanitizeIdent cn == nilCn
          NeutralExpr (Var _) -> directCallName currentMod e == Just (nilMod <> "_" <> nilCn)
          _ -> false
        isFailExpr e = case stripCodegenWrappers e of
          NeutralExpr (Fail _) -> true
          _ -> false
        extractNilAndCons = case stripCodegenWrappers (inlineLeadingJoins innerExpr) of
          NeutralExpr (Branch bs def) -> case NonEmptyArray.toArray bs of
            [ Pair c1 a1 ] -> case matchTagOnP c1 of
              Just t1 | isNilReturn t1.modName t1.ctorName a1 ->
                Just { nilMod: t1.modName, nilCn: t1.ctorName, consArm: def }
              _ -> Nothing
            [ Pair c1 a1, Pair c2 a2 ] -> case matchTagOnP c1, matchTagOnP c2 of
              Just t1, Just _ | isNilReturn t1.modName t1.ctorName a1 && (isFailExpr def || isNilReturn t1.modName t1.ctorName def) ->
                Just { nilMod: t1.modName, nilCn: t1.ctorName, consArm: a2 }
              Just _, Just t2 | isNilReturn t2.modName t2.ctorName a2 && (isFailExpr def || isNilReturn t2.modName t2.ctorName def) ->
                Just { nilMod: t2.modName, nilCn: t2.ctorName, consArm: a1 }
              _, _ -> Nothing
            _ -> Nothing
          _ -> Nothing
        isHeadAcc consMod consCn e = case stripCodegenWrappers e of
          NeutralExpr (Accessor base (GetCtorField (Qualified mbM _) _ _ (Ident cn) _ 0)) ->
            localVarName base == Just pSan && modOf mbM == consMod && sanitizeIdent cn == consCn
          _ -> false
        isTailAcc consMod consCn e = case stripCodegenWrappers e of
          NeutralExpr (Accessor base (GetCtorField (Qualified mbM _) _ _ (Ident cn) _ 1)) ->
            localVarName base == Just pSan && modOf mbM == consMod && sanitizeIdent cn == consCn
          _ -> false
        findConsTagFromArm nilMod e = go e
          where
          go x@(NeutralExpr syn) = case syn of
            CtorSaturated (Qualified mbM _) _ _ (Ident cn) [ _, _ ] | modOf mbM == nilMod ->
              Just (sanitizeIdent cn)
            App fn args | NonEmptyArray.length args == 2 -> case directCallName currentMod fn of
              Just fqn | String.indexOf (Pattern (nilMod <> "_")) fqn == Just 0 ->
                Just (SCU.drop (SCU.length nilMod + 1) fqn)
              _ -> Array.findMap go (exprChildren x)
            _ -> Array.findMap go (exprChildren x)
        validateAdt nilMod nilCn consCn =
          let nilFqn = nilMod <> "_" <> nilCn
              consFqn = nilMod <> "_" <> consCn
          in case Map.lookup nilFqn aritiesMap, Map.lookup consFqn aritiesMap of
            Just nilTy, Just consTy
              | Array.null (extractAllArgTypes nilTy)
              , codegenExprTypeWithValueEnums valueEnums currentMod false (extractFinalRetType nilTy) == listRepr
              , [ headTy, tailTy ] <- extractAllArgTypes consTy
              , codegenExprTypeWithValueEnums valueEnums currentMod false tailTy == listRepr
              , codegenExprTypeWithValueEnums valueEnums currentMod false (extractFinalRetType consTy) == listRepr ->
                  Just { headRustTy: codegenExprTypeWithValueEnums valueEnums currentMod false headTy }
            _, _ -> Nothing
        peelConsLets consMod consCn headAliases tailAliases e = case stripCodegenWrappers e of
          NeutralExpr (Let mbId lvl v b) ->
            let nm = identOf mbId lvl
            in if nm /= "_" && nm /= pSan && nm /= fnName && not (Set.member nm (boundNames b)) then
                 if isHeadAcc consMod consCn v then
                   peelConsLets consMod consCn (Map.insert nm v headAliases) tailAliases b
                 else if isTailAcc consMod consCn v then
                   peelConsLets consMod consCn headAliases (Set.insert nm tailAliases) b
                 else { headAliases, tailAliases, body: e }
               else { headAliases, tailAliases, body: e }
          _ -> { headAliases, tailAliases, body: e }
        isHeadExpr consMod consCn headAliases e =
          isHeadAcc consMod consCn e || case localVarName e of
            Just nm -> Map.member nm headAliases
            Nothing -> false
        isTailExpr consMod consCn tailAliases e =
          isTailAcc consMod consCn e || case localVarName e of
            Just nm -> Set.member nm tailAliases
            Nothing -> false
        isSelfTailCall consMod consCn tailAliases e = case stripCodegenWrappers e of
          NeutralExpr (App fn args)
            | localVarName fn == Just fnName
            , [ a ] <- NonEmptyArray.toArray args -> isTailExpr consMod consCn tailAliases a
          NeutralExpr (UncurriedApp fn [ a ])
            | localVarName fn == Just fnName -> isTailExpr consMod consCn tailAliases a
          _ -> false
        isKeepArm consMod consCn headAliases tailAliases e = case stripCodegenWrappers e of
          NeutralExpr (CtorSaturated (Qualified mbM _) _ _ (Ident cn) [ Tuple _ h, Tuple _ r ])
            | modOf mbM == consMod && sanitizeIdent cn == consCn ->
                isHeadExpr consMod consCn headAliases h && isSelfTailCall consMod consCn tailAliases r
          NeutralExpr (App fn args)
            | directCallName currentMod fn == Just (consMod <> "_" <> consCn)
            , [ h, r ] <- NonEmptyArray.toArray args ->
                isHeadExpr consMod consCn headAliases h && isSelfTailCall consMod consCn tailAliases r
          _ -> false
        predOnlyReadsHead consMod consCn e@(NeutralExpr syn) =
          if not (Set.member pSan (freeVariables e)) then true
          else if isHeadAcc consMod consCn e then true
          else case syn of
            Typed _ inner -> predOnlyReadsHead consMod consCn inner
            Syn.TypeApp inner _ -> predOnlyReadsHead consMod consCn inner
            Local _ _ -> false
            Abs _ _ -> false
            UncurriedAbs _ _ -> false
            UncurriedEffectAbs _ _ -> false
            LetRec _ _ _ -> false
            _ -> Array.all (predOnlyReadsHead consMod consCn) (exprChildren e)
        varUsedOnlyAsInt target expr =
          Set.member target (freeVariables expr) && not (Set.member target (boundNames expr)) && go expr
          where
          isIntBinOp = case _ of
            OpIntNum _ -> true
            OpIntOrd _ -> true
            OpIntBitAnd -> true
            OpIntBitOr -> true
            OpIntBitXor -> true
            OpIntBitShiftLeft -> true
            OpIntBitShiftRight -> true
            OpIntBitZeroFillShiftRight -> true
            _ -> false
          go e@(NeutralExpr syn) =
            if not (Set.member target (freeVariables e)) then true
            else case syn of
              Typed ty inner | unwrapType ty == Int && localVarName inner == Just target -> true
              Typed _ inner -> go inner
              Syn.TypeApp inner _ -> go inner
              PrimOp (Op1 op a)
                | (op == OpIntNegate || op == OpIntBitNot) ->
                    localVarName a == Just target || go a
              PrimOp (Op2 op a b)
                | isIntBinOp op ->
                    (localVarName a == Just target || go a) && (localVarName b == Just target || go b)
              Local _ _ -> false
              Abs _ _ -> false
              UncurriedAbs _ _ -> false
              UncurriedEffectAbs _ _ -> false
              LetRec _ _ _ -> false
              _ -> Array.all go (exprChildren e)
      in if not isBoxedAdt then Nothing
         else do
           nc <- extractNilAndCons
           consCn <- findConsTagFromArm nc.nilMod nc.consArm
           adtMeta <- validateAdt nc.nilMod nc.nilCn consCn
           let peeled = peelConsLets nc.nilMod consCn Map.empty Set.empty nc.consArm
           case stripCodegenWrappers peeled.body of
             NeutralExpr (Branch bs armB) | [ Pair rawPred armA ] <- NonEmptyArray.toArray bs ->
               let keepA = isKeepArm nc.nilMod consCn peeled.headAliases peeled.tailAliases armA
                   dropB = isSelfTailCall nc.nilMod consCn peeled.tailAliases armB
                   dropA = isSelfTailCall nc.nilMod consCn peeled.tailAliases armA
                   keepB = isKeepArm nc.nilMod consCn peeled.headAliases peeled.tailAliases armB
                   substPred = Array.foldl (\acc (Tuple hNm hVal) -> substLocalVar hNm hVal acc) rawPred (Map.toUnfoldable peeled.headAliases :: Array (Tuple String NeutralExpr))
                   predFvs = freeVariables substPred
                   predOk = not (Set.member fnName predFvs)
                     && Set.isEmpty (Set.intersection peeled.tailAliases predFvs)
                     && predOnlyReadsHead nc.nilMod consCn substPred
                     && not (Set.member pSan (boundNames substPred))
                   hoistedIntCaps = Array.mapMaybe (\(Tuple c cTy) ->
                     let cSan = sanitizeIdent c
                         cRepr = codegenExprTypeWithValueEnums valueEnums currentMod false cTy
                     in if cRepr == "crate::UnknownType" && varUsedOnlyAsInt cSan substPred then Just cSan else Nothing
                   ) capPairs
               in if predOk && keepA && dropB then
                    Just
                      { paramName: pSan
                      , innerAdt
                      , nilRust: nc.nilCn
                      , consRust: consCn
                      , headRustTy: adtMeta.headRustTy
                      , predExpr: substPred
                      , invertPred: false
                      , hoistedIntCaps
                      }
                  else if predOk && dropA && keepB then
                    Just
                      { paramName: pSan
                      , innerAdt
                      , nilRust: nc.nilCn
                      , consRust: consCn
                      , headRustTy: adtMeta.headRustTy
                      , predExpr: substPred
                      , invertPred: true
                      , hoistedIntCaps
                      }
                  else Nothing
             _ -> Nothing
    _ -> Nothing
