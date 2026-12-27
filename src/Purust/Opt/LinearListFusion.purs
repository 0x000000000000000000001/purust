-- | General fusion for head-peel filter transformers over singly-linked Int lists
-- | composed with ascending range producers and strict left-fold consumers:
-- |   fold step init (headPeel (range lo hi))
-- |
-- | When the filter predicate is pure divisibility (`x mod h /= 0`) and `lo >= 2`,
-- | emits an exact algebraic marking loop on a stack/heap byte slice (odd-only
-- | when `lo == 2`, general `[lo..=hi]` when `lo > 2`), applying any head
-- | transform and any fold step. For `lo < 2` or arbitrary predicates, emits an
-- | exact stack/heap flat-buffer compaction loop with zero intermediate `Rc`
-- | list nodes.
module Purust.Opt.LinearListFusion
  ( computeLinearListFns
  , matchRangeWorker
  , tryEmitFusedHeadPeelFold
  ) where

import Prelude
import Control.Alternative (guard)
import Data.Array as Array
import Data.Array.NonEmpty as NonEmptyArray
import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe)
import Data.Set (Set)
import Data.Set as Set
import Data.String as String
import Data.String.CodeUnits as SCU
import Data.String.Pattern (Pattern(..), Replacement(..))
import Data.Tuple (Tuple(..))
import PureScript.Backend.Optimizer.Convert (BackendBindingGroup)
import PureScript.Backend.Optimizer.CoreFn (ExprType(..), Ident(..), Literal(..), ModuleName(..), Prop(..), Qualified(..))
import PureScript.Backend.Optimizer.CoreFn as CF
import PureScript.Backend.Optimizer.Semantics (NeutralExpr(..))
import PureScript.Backend.Optimizer.Syntax (BackendAccessor(..), BackendOperator(..), BackendOperator1(..), BackendOperator2(..), BackendOperatorNum(..), BackendOperatorOrd(..), BackendSyntax(..), Level(..), Pair(..))
import PureScript.Backend.Optimizer.Syntax as Syn
import Purust.CodeGen.Expr.AbsEmit (emitInt32Expr)
import Purust.CodeGen.Ir.Core (dedupArgs, inferTypeExpr, unsafeInt32Vars)
import Purust.CodeGen.List.FilterAnalysis (analyzeTrmcListFilter)
import Purust.CodeGen.TypeRepr (localIdentOf, boundNames, boxUnbox, codegenExprTypeWithValueEnums, directCallName, exprChildren, extractAbsParams, extractAllArgTypes, extractFinalRetType, freeVariables, inlineLeadingJoins, localVarName, sanitizeIdent, stripCodegenWrappers, unwrapType)
import Purust.CodeGen.Types (EmitExprFn, HeadPeelListFn, LocalRangeFn, RangeListFn, ReuseContext)
import Purust.DataLayout (ValueEnums)

modStr :: String -> Maybe ModuleName -> String
modStr currentMod = case _ of
  Just (ModuleName mn) -> String.replaceAll (Pattern ".") (Replacement "_") mn
  Nothing -> currentMod


isFailExpr :: NeutralExpr -> Boolean
isFailExpr e = case stripCodegenWrappers e of
  NeutralExpr (Fail _) -> true
  _ -> false

matchTagOn :: String -> String -> NeutralExpr -> Maybe { modName :: String, ctorName :: String }
matchTagOn currentMod target e = case stripCodegenWrappers e of
  NeutralExpr (PrimOp (Op1 (OpIsTag (Qualified mbM (Ident cn))) a))
    | localVarName a == Just target -> Just { modName: modStr currentMod mbM, ctorName: sanitizeIdent cn }
  _ -> Nothing

isNilCtorExpr :: String -> String -> String -> Maybe String -> NeutralExpr -> Boolean
isNilCtorExpr currentMod nilMod nilCn mbSelfVar e = case stripCodegenWrappers e of
  NeutralExpr (Local _ _) -> case mbSelfVar of
    Just sv -> localVarName e == Just sv
    Nothing -> false
  NeutralExpr (CtorSaturated (Qualified mbM _) _ _ (Ident cn) fs) ->
    Array.null fs && modStr currentMod mbM == nilMod && sanitizeIdent cn == nilCn
  NeutralExpr (Var _) -> directCallName currentMod e == Just (nilMod <> "_" <> nilCn)
  _ -> false

matchConsApp :: String -> String -> String -> NeutralExpr -> Maybe (Tuple NeutralExpr NeutralExpr)
matchConsApp currentMod nilMod consCn e = case stripCodegenWrappers e of
  NeutralExpr (CtorSaturated (Qualified mbM _) _ _ (Ident cn) [ Tuple _ h, Tuple _ t ])
    | modStr currentMod mbM == nilMod && sanitizeIdent cn == consCn -> Just (Tuple h t)
  NeutralExpr (App fn args)
    | directCallName currentMod fn == Just (nilMod <> "_" <> consCn)
    , [ h, t ] <- NonEmptyArray.toArray args -> Just (Tuple h t)
  NeutralExpr (UncurriedApp fn [ h, t ])
    | directCallName currentMod fn == Just (nilMod <> "_" <> consCn) -> Just (Tuple h t)
  _ -> Nothing

isCtorFieldOn :: String -> String -> String -> String -> Int -> NeutralExpr -> Boolean
isCtorFieldOn currentMod baseVar consMod consCn idx e = case stripCodegenWrappers e of
  NeutralExpr (Accessor base (GetCtorField (Qualified mbM _) _ _ (Ident cn) _ fIdx)) ->
    fIdx == idx && localVarName base == Just baseVar && modStr currentMod mbM == consMod && sanitizeIdent cn == consCn
  _ -> false

validateIntListAdt :: ValueEnums -> String -> Map String ExprType -> ExprType -> String -> String -> String -> String -> Boolean
validateIntListAdt valueEnums currentMod aritiesMap listTy listRepr nilMod nilCn consCn =
  let
    listTyHasIntArg = case unwrapType listTy of
      CF.ADT _ _ [ a ] -> unwrapType a == Int
      CF.TypeApp _ [ a ] -> unwrapType a == Int
      _ -> false
    headIsInt headTy =
      unwrapType headTy == Int
        || (listTyHasIntArg && case unwrapType headTy of
             TypeVar _ -> true
             Any -> true
             _ -> false)
  in case Map.lookup (nilMod <> "_" <> nilCn) aritiesMap, Map.lookup (nilMod <> "_" <> consCn) aritiesMap of
    Just nilTy, Just consTy ->
      Array.null (extractAllArgTypes nilTy)
        && codegenExprTypeWithValueEnums valueEnums currentMod false (extractFinalRetType nilTy) == listRepr
        && case extractAllArgTypes consTy of
          [ headTy, tailTy ] ->
            headIsInt headTy
              && codegenExprTypeWithValueEnums valueEnums currentMod false tailTy == listRepr
              && codegenExprTypeWithValueEnums valueEnums currentMod false (extractFinalRetType consTy) == listRepr
          _ -> false
    _, _ -> false

isDivisibilityPred :: String -> String -> String -> String -> String -> NeutralExpr -> Boolean
isDivisibilityPred currentMod consMod consCn elemListVar headVar predExpr =
  let
    isX e = isCtorFieldOn currentMod elemListVar consMod consCn 0 e
    isD e = localVarName e == Just headVar
    isModXD e = case stripCodegenWrappers e of
      NeutralExpr (PrimOp (Op2 (OpIntNum OpMod) a b)) -> isX a && isD b
      NeutralExpr (App fn args)
        | directCallName currentMod fn == Just "Data_EuclideanRing_intMod"
        , [ a, b ] <- NonEmptyArray.toArray args -> isX a && isD b
      NeutralExpr (UncurriedApp fn [ a, b ])
        | directCallName currentMod fn == Just "Data_EuclideanRing_intMod" -> isX a && isD b
      _ -> false
    isZero e = case stripCodegenWrappers e of
      NeutralExpr (Lit (LitInt 0)) -> true
      _ -> false
    isEqZero e = case stripCodegenWrappers e of
      NeutralExpr (PrimOp (Op2 (OpIntOrd OpEq) a b)) ->
        (isModXD a && isZero b) || (isZero a && isModXD b)
      _ -> false
  in case stripCodegenWrappers predExpr of
    NeutralExpr (PrimOp (Op1 OpBooleanNot inner)) -> isEqZero inner
    NeutralExpr (PrimOp (Op2 (OpIntOrd OpNotEq) a b)) ->
      (isModXD a && isZero b) || (isZero a && isModXD b)
    _ -> false

replaceHeadAndVar :: String -> String -> String -> String -> Maybe (Tuple String String) -> NeutralExpr -> NeutralExpr
replaceHeadAndVar currentMod baseVar consMod consCn mbExtraVar = go
  where
  mkIntVar nm lvl = NeutralExpr (Typed Int (NeutralExpr (Local (Just (Ident nm)) (Level lvl))))
  go e@(NeutralExpr syn) = case syn of
    Typed ty inner -> NeutralExpr (Typed ty (go inner))
    Syn.TypeApp inner t -> NeutralExpr (Syn.TypeApp (go inner) t)
    Accessor base (GetCtorField (Qualified mbM _) _ _ (Ident cn) _ 0)
      | localVarName base == Just baseVar && modStr currentMod mbM == consMod && sanitizeIdent cn == consCn ->
          mkIntVar "__hp_el" (-951)
    Local _ _ -> case mbExtraVar of
      Just (Tuple oldNm newNm) | localVarName e == Just oldNm -> mkIntVar newNm (-952)
      _ -> e
    PrimOp (Op1 op a) -> NeutralExpr (PrimOp (Op1 op (go a)))
    PrimOp (Op2 op a b) -> NeutralExpr (PrimOp (Op2 op (go a) (go b)))
    App fn args -> NeutralExpr (App (go fn) (map go args))
    UncurriedApp fn args -> NeutralExpr (UncurriedApp (go fn) (map go args))
    CtorSaturated q ct tn cn fs -> NeutralExpr (CtorSaturated q ct tn cn (map (\(Tuple k v) -> Tuple k (go v)) fs))
    Lit (LitArray xs) -> NeutralExpr (Lit (LitArray (map go xs)))
    Lit (LitRecord ps) -> NeutralExpr (Lit (LitRecord (map (\(Prop k v) -> Prop k (go v)) ps)))
    Update base ps -> NeutralExpr (Update (go base) (map (\(Prop k v) -> Prop k (go v)) ps))
    Branch bs def -> NeutralExpr (Branch (map (\(Pair c b) -> Pair (go c) (go b)) bs) (go def))
    Let mbId lvl v b ->
      let nm = localIdentOf mbId lvl
          stopExtra = case mbExtraVar of
            Just (Tuple oldNm _) -> nm == oldNm
            Nothing -> false
      in if nm == baseVar || stopExtra then NeutralExpr (Let mbId lvl (go v) b)
         else NeutralExpr (Let mbId lvl (go v) (go b))
    _ -> e

-- | Match a descending tail-recursive range worker RHS:
-- |   \i acc -> if i < lo then acc else self(i - 1, Cons(i, acc))
matchRangeWorker :: String -> String -> NeutralExpr -> Maybe LocalRangeFn
matchRangeWorker currentMod rSan rVal = case extractAbsParams 2 rVal of
  Just (Tuple ps rBody) -> case dedupArgs ps of
    [ pI, pAcc ] | pI /= "_" && pAcc /= "_" ->
      case stripCodegenWrappers (inlineLeadingJoins rBody) of
        NeutralExpr (Branch bs def) | [ Pair cond exitArm ] <- NonEmptyArray.toArray bs ->
          let
            mbLo = case stripCodegenWrappers cond of
              NeutralExpr (PrimOp (Op2 (OpIntOrd OpLt) a b))
                | localVarName a == Just pI && not (Set.member pI (freeVariables b)) && not (Set.member pAcc (freeVariables b)) -> Just b
              NeutralExpr (PrimOp (Op2 (OpIntOrd OpGt) a b))
                | localVarName b == Just pI && not (Set.member pI (freeVariables a)) && not (Set.member pAcc (freeVariables a)) -> Just a
              _ -> Nothing
            isDec1 e = case stripCodegenWrappers e of
              NeutralExpr (PrimOp (Op2 (OpIntNum OpSubtract) a b))
                | localVarName a == Just pI, NeutralExpr (Lit (LitInt 1)) <- stripCodegenWrappers b -> true
              _ -> false
            matchAnyCons e = case stripCodegenWrappers e of
              NeutralExpr (CtorSaturated (Qualified mbM _) _ _ (Ident cn) [ Tuple _ h, Tuple _ t ]) ->
                Just { consFqn: modStr currentMod mbM <> "_" <> sanitizeIdent cn, h, t }
              NeutralExpr (App fn args) | [ h, t ] <- NonEmptyArray.toArray args ->
                map (\fqn -> { consFqn: fqn, h, t }) (directCallName currentMod fn)
              NeutralExpr (UncurriedApp fn [ h, t ]) ->
                map (\fqn -> { consFqn: fqn, h, t }) (directCallName currentMod fn)
              _ -> Nothing
            mbConsFqn = case stripCodegenWrappers def of
              NeutralExpr (App fn args)
                | localVarName fn == Just rSan
                , [ nxtI, nxtAcc ] <- NonEmptyArray.toArray args
                , isDec1 nxtI
                , Just c <- matchAnyCons nxtAcc
                , localVarName c.h == Just pI && localVarName c.t == Just pAcc -> Just c.consFqn
              NeutralExpr (UncurriedApp fn [ nxtI, nxtAcc ])
                | localVarName fn == Just rSan
                , isDec1 nxtI
                , Just c <- matchAnyCons nxtAcc
                , localVarName c.h == Just pI && localVarName c.t == Just pAcc -> Just c.consFqn
              _ -> Nothing
          in case mbLo, mbConsFqn of
            Just loE, Just consFqn | localVarName exitArm == Just pAcc ->
              Just { consFqn, loExpr: loE }
            _, _ -> Nothing
        _ -> Nothing
    _ -> Nothing
  Nothing -> Nothing

-- | Match a descending tail-recursive range LetRec:
-- |   letrec go(i, acc) = if i < lo then acc else go(i - 1, Cons(i, acc)) in go(hi, Nil)
-- | producing `[lo, lo+1, ..., hi]` in ascending order.
matchRangeLetRec :: String -> String -> String -> String -> NeutralExpr -> Maybe { loExpr :: NeutralExpr, hiExpr :: NeutralExpr }
matchRangeLetRec currentMod nilMod nilCn consCn expr = case stripCodegenWrappers expr of
  NeutralExpr (LetRec _ binds body)
    | [ Tuple (Ident rRaw) rVal ] <- NonEmptyArray.toArray binds ->
        let rSan = sanitizeIdent rRaw
            rCall = case stripCodegenWrappers body of
              NeutralExpr (App fn args)
                | localVarName fn == Just rSan
                , [ a0, a1 ] <- NonEmptyArray.toArray args -> Just (Tuple a0 a1)
              NeutralExpr (UncurriedApp fn [ a0, a1 ])
                | localVarName fn == Just rSan -> Just (Tuple a0 a1)
              _ -> Nothing
        in case matchRangeWorker currentMod rSan rVal, rCall of
          Just rw, Just (Tuple hiArg nilArg)
            | rw.consFqn == nilMod <> "_" <> consCn && isNilCtorExpr currentMod nilMod nilCn Nothing nilArg ->
                Just { loExpr: rw.loExpr, hiExpr: hiArg }
          _, _ -> Nothing
  _ -> Nothing

-- | Analyze module-local head-peel list transformers and range list producers.
computeLinearListFns
  :: ValueEnums
  -> String
  -> Map String ExprType
  -> Array (BackendBindingGroup Ident NeutralExpr)
  -> { headPeelListFns :: Map String HeadPeelListFn, rangeListFns :: Map String RangeListFn }
computeLinearListFns valueEnums currentMod aritiesMap groups =
  let
    analyzeHeadPeel g = case g.bindings of
      [ Tuple (Ident rawName) bExpr ] | g.recursive ->
        let fnName = currentMod <> "_" <> sanitizeIdent rawName
            fnTy = fromMaybe Any (Map.lookup fnName aritiesMap)
            argTys = extractAllArgTypes fnTy
            retTy = extractFinalRetType fnTy
        in case argTys of
          [ pTy ] ->
            let listRepr = codegenExprTypeWithValueEnums valueEnums currentMod false pTy
                retRepr = codegenExprTypeWithValueEnums valueEnums currentMod true retTy
                isBoxed = String.indexOf (Pattern "std::rc::Rc<") listRepr == Just 0 && SCU.takeRight 1 listRepr == ">" && retRepr == listRepr
            in if not isBoxed then Nothing
               else case extractAbsParams 1 bExpr of
                 Just (Tuple [ pRaw ] body) ->
                   let pSan = sanitizeIdent pRaw
                       nilAndCons = case stripCodegenWrappers (inlineLeadingJoins body) of
                         NeutralExpr (Branch bs def) -> case NonEmptyArray.toArray bs of
                           [ Pair c1 a1 ] -> case matchTagOn currentMod pSan c1 of
                             Just t1 | isNilCtorExpr currentMod t1.modName t1.ctorName (Just pSan) a1 ->
                               Just { nilMod: t1.modName, nilCn: t1.ctorName, consArm: def }
                             _ -> Nothing
                           [ Pair c1 a1, Pair c2 a2 ] -> case matchTagOn currentMod pSan c1, matchTagOn currentMod pSan c2 of
                             Just t1, Just t2
                               | isNilCtorExpr currentMod t1.modName t1.ctorName (Just pSan) a1
                               , (isFailExpr def || isNilCtorExpr currentMod t1.modName t1.ctorName (Just pSan) def)
                               , t2.modName == t1.modName ->
                                 Just { nilMod: t1.modName, nilCn: t1.ctorName, consArm: a2 }
                             Just t1, Just t2
                               | isNilCtorExpr currentMod t2.modName t2.ctorName (Just pSan) a2
                               , (isFailExpr def || isNilCtorExpr currentMod t2.modName t2.ctorName (Just pSan) def)
                               , t1.modName == t2.modName ->
                                 Just { nilMod: t2.modName, nilCn: t2.ctorName, consArm: a1 }
                             _, _ -> Nothing
                           _ -> Nothing
                         _ -> Nothing
                       findConsCn nilMod e = go e
                         where
                         go x@(NeutralExpr syn) = case syn of
                           CtorSaturated (Qualified mbM _) _ _ (Ident cn) [ _, _ ] | modStr currentMod mbM == nilMod -> Just (sanitizeIdent cn)
                           App fn args | NonEmptyArray.length args == 2 -> case directCallName currentMod fn of
                             Just fqn | String.indexOf (Pattern (nilMod <> "_")) fqn == Just 0 -> Just (SCU.drop (SCU.length nilMod + 1) fqn)
                             _ -> Array.findMap go (exprChildren x)
                           _ -> Array.findMap go (exprChildren x)
                   in do
                     nc <- nilAndCons
                     consCn <- findConsCn nc.nilMod nc.consArm
                     guard (validateIntListAdt valueEnums currentMod aritiesMap pTy listRepr nc.nilMod nc.nilCn consCn)
                     -- Peel optional `let h = head(p)` / `let t = tail(p)` before `Cons headOut (self filterArg)`
                     let peelLets headVars tailVars e = case stripCodegenWrappers e of
                           NeutralExpr (Let mbId lvl v b) ->
                             let nm = localIdentOf mbId lvl
                             in if nm /= "_" && nm /= pSan && not (Set.member nm (boundNames b)) then
                                  if isCtorFieldOn currentMod pSan nc.nilMod consCn 0 v then
                                    peelLets (Array.snoc headVars nm) tailVars b
                                  else if isCtorFieldOn currentMod pSan nc.nilMod consCn 1 v then
                                    peelLets headVars (Set.insert nm tailVars) b
                                  else { headVars, tailVars, expr: e }
                                else { headVars, tailVars, expr: e }
                           _ -> { headVars, tailVars, expr: e }
                         peeled = peelLets [] Set.empty nc.consArm
                         isTailRef tVars e = isCtorFieldOn currentMod pSan nc.nilMod consCn 1 e
                           || maybe false (\nm -> Set.member nm tVars) (localVarName e)
                     Tuple headOut selfCall <- matchConsApp currentMod nc.nilMod consCn peeled.expr
                     let peeledSelf = peelLets peeled.headVars peeled.tailVars selfCall
                         matchSelfCall e = case stripCodegenWrappers e of
                           NeutralExpr (App fn args)
                             | directCallName currentMod fn == Just fnName
                             , [ a ] <- NonEmptyArray.toArray args -> Just a
                           NeutralExpr (UncurriedApp fn [ a ])
                             | directCallName currentMod fn == Just fnName -> Just a
                           _ -> Nothing
                     { filterArg, headVars: fHeadVars, tailVars: fTailVars } <- case matchSelfCall peeledSelf.expr of
                       Just a ->
                         let pf = peelLets peeledSelf.headVars peeledSelf.tailVars a
                         in Just { filterArg: pf.expr, headVars: pf.headVars, tailVars: pf.tailVars }
                       Nothing -> case stripCodegenWrappers peeledSelf.expr of
                         NeutralExpr (LetRec fLvl fBinds fBody) ->
                           let pb = peelLets peeledSelf.headVars peeledSelf.tailVars fBody
                           in map (\a ->
                                let pf = peelLets pb.headVars pb.tailVars a
                                in { filterArg: NeutralExpr (LetRec fLvl fBinds pf.expr), headVars: pf.headVars, tailVars: pf.tailVars }
                              ) (matchSelfCall pb.expr)
                         _ -> Nothing
                     headVar <- Array.head fHeadVars
                     let peeledF = { headVars: fHeadVars, tailVars: fTailVars, expr: filterArg }
                     let headOutIsId = localVarName headOut == Just headVar || isCtorFieldOn currentMod pSan nc.nilMod consCn 0 headOut
                         headOutClean = replaceHeadAndVar currentMod pSan nc.nilMod consCn Nothing headOut
                         headOutFvs = freeVariables headOutClean
                     guard (headOutIsId || Set.subset headOutFvs (Set.fromFoldable [ headVar, "__hp_el" ]))
                     -- Match inline TRMC filter `LetRec filterGo (\ys -> ...) (filterGo tailRef)`
                     -- OR `ListFusion.buildOrderedFilter`'s 2-arg wrapper:
                     -- `LetRec outer (\xs _ -> LetRec inner (\ys -> ...) (inner xs)) (outer tailRef Nil)`.
                     let matchFilterSpec expr = case stripCodegenWrappers expr of
                           NeutralExpr (LetRec _ fBinds fBody)
                             | [ Tuple (Ident fRaw) fVal ] <- NonEmptyArray.toArray fBinds ->
                                 let fSan = sanitizeIdent fRaw
                                 in case stripCodegenWrappers fBody of
                                   NeutralExpr (App fn args)
                                     | localVarName fn == Just fSan
                                     , [ a ] <- NonEmptyArray.toArray args
                                     , isTailRef peeledF.tailVars a -> Just (Tuple fSan fVal)
                                   NeutralExpr (UncurriedApp fn [ a ])
                                     | localVarName fn == Just fSan
                                     , isTailRef peeledF.tailVars a -> Just (Tuple fSan fVal)
                                   NeutralExpr (App fn args)
                                     | localVarName fn == Just fSan
                                     , [ a, nilA ] <- NonEmptyArray.toArray args
                                     , isTailRef peeledF.tailVars a
                                     , isNilCtorExpr currentMod nc.nilMod nc.nilCn Nothing nilA ->
                                         case extractAbsParams 2 fVal of
                                           Just (Tuple [ xsRaw, _ ] outerBody) ->
                                             let xsSan = sanitizeIdent xsRaw
                                             in case stripCodegenWrappers outerBody of
                                               NeutralExpr (LetRec _ iBinds iBody)
                                                 | [ Tuple (Ident iRaw) iVal ] <- NonEmptyArray.toArray iBinds ->
                                                     let iSan = sanitizeIdent iRaw
                                                     in case stripCodegenWrappers iBody of
                                                       NeutralExpr (App iFn iArgs)
                                                         | localVarName iFn == Just iSan
                                                         , [ ia ] <- NonEmptyArray.toArray iArgs
                                                         , localVarName ia == Just xsSan -> Just (Tuple iSan iVal)
                                                       _ -> Nothing
                                               _ -> Nothing
                                           _ -> Nothing
                                   _ -> Nothing
                           _ -> Nothing
                     Tuple fSan fVal <- matchFilterSpec peeledF.expr
                     Tuple ysPs fInner <- extractAbsParams 1 fVal
                     ysRaw <- Array.head ysPs
                     let ysSan = sanitizeIdent ysRaw
                     tfSpec <- analyzeTrmcListFilter valueEnums currentMod aritiesMap fSan [ Tuple ysSan pTy ] [ Tuple headVar Int ] retTy fInner
                     let expectedInner = SCU.dropRight 1 (SCU.drop 12 listRepr)
                     guard (tfSpec.innerAdt == expectedInner)
                     let effPred = if tfSpec.invertPred then NeutralExpr (PrimOp (Op1 OpBooleanNot tfSpec.predExpr)) else tfSpec.predExpr
                         predFvs = Set.delete tfSpec.paramName (Set.delete headVar (freeVariables effPred))
                     guard (Array.all (\v -> Map.member v aritiesMap) (Array.fromFoldable predFvs))
                     let isDiv = isDivisibilityPred currentMod nc.nilMod consCn tfSpec.paramName headVar effPred
                     pure (Tuple fnName
                       { listRepr
                       , nilMod: nc.nilMod
                       , nilCn: nc.nilCn
                       , consCn
                       , headVar
                       , elemListVar: tfSpec.paramName
                       , headOutExpr: headOutClean
                       , headOutIsId
                       , predExpr: effPred
                       , isDivisibility: isDiv
                       })
                 _ -> Nothing
          _ -> Nothing
      _ -> Nothing

    analyzeRange g = case g.bindings of
      [ Tuple (Ident rawName) bExpr ] | not g.recursive ->
        let fnName = currentMod <> "_" <> sanitizeIdent rawName
            fnTy = fromMaybe Any (Map.lookup fnName aritiesMap)
            argTys = extractAllArgTypes fnTy
            retTy = extractFinalRetType fnTy
        in case argTys of
          [ t0, t1 ] | unwrapType t0 == Int && unwrapType t1 == Int ->
            let listRepr = codegenExprTypeWithValueEnums valueEnums currentMod true retTy
                isBoxed = String.indexOf (Pattern "std::rc::Rc<") listRepr == Just 0 && SCU.takeRight 1 listRepr == ">"
            in if not isBoxed then Nothing
               else case extractAbsParams 2 bExpr of
                 Just (Tuple [ p0Raw, p1Raw ] body) ->
                   let p0 = sanitizeIdent p0Raw
                       p1 = sanitizeIdent p1Raw
                       -- Find Nil/Cons from LetRec body
                       findCtors e = case stripCodegenWrappers e of
                         NeutralExpr (LetRec _ binds lBody)
                           | [ Tuple (Ident _) rVal ] <- NonEmptyArray.toArray binds ->
                               let nilMb = case stripCodegenWrappers lBody of
                                     NeutralExpr (App _ args) | [ _, nArg ] <- NonEmptyArray.toArray args ->
                                       case stripCodegenWrappers nArg of
                                         NeutralExpr (CtorSaturated (Qualified mbM _) _ _ (Ident cn) []) -> Just { nilMod: modStr currentMod mbM, nilCn: sanitizeIdent cn }
                                         _ -> Nothing
                                     _ -> Nothing
                                   consMb nilM = go rVal
                                     where
                                     go x@(NeutralExpr syn) = case syn of
                                       CtorSaturated (Qualified mbM _) _ _ (Ident cn) [ _, _ ] | modStr currentMod mbM == nilM -> Just (sanitizeIdent cn)
                                       _ -> Array.findMap go (exprChildren x)
                               in do
                                 n <- nilMb
                                 c <- consMb n.nilMod
                                 pure { nilMod: n.nilMod, nilCn: n.nilCn, consCn: c }
                         _ -> Nothing
                   in do
                     ct <- findCtors body
                     guard (validateIntListAdt valueEnums currentMod aritiesMap retTy listRepr ct.nilMod ct.nilCn ct.consCn)
                     rg <- matchRangeLetRec currentMod ct.nilMod ct.nilCn ct.consCn body
                     if localVarName rg.loExpr == Just p0 && localVarName rg.hiExpr == Just p1 then
                       Just (Tuple fnName { listRepr, nilMod: ct.nilMod, nilCn: ct.nilCn, consCn: ct.consCn, loIdx: 0, hiIdx: 1 })
                     else if localVarName rg.loExpr == Just p1 && localVarName rg.hiExpr == Just p0 then
                       Just (Tuple fnName { listRepr, nilMod: ct.nilMod, nilCn: ct.nilCn, consCn: ct.consCn, loIdx: 1, hiIdx: 0 })
                     else Nothing
                 _ -> Nothing
          _ -> Nothing
      _ -> Nothing

  in
    { headPeelListFns: Map.fromFoldable (Array.mapMaybe analyzeHeadPeel groups)
    , rangeListFns: Map.fromFoldable (Array.mapMaybe analyzeRange groups)
    }

maybe :: forall a b. b -> (a -> b) -> Maybe a -> b
maybe def f = case _ of
  Nothing -> def
  Just x -> f x

-- | Try to fuse a local tail-recursive fold LetRec applied to `headPeel(range(lo, hi))`
-- | into a zero-allocation Rust loop.
tryEmitFusedHeadPeelFold
  :: EmitExprFn
  -> Map String String
  -> ValueEnums
  -> String
  -> Set String
  -> ReuseContext
  -> Map String ExprType
  -> Map String (Array (Tuple String ExprType))
  -> Map String ExprType
  -> Set String
  -> String
  -> Array (Tuple String ExprType)
  -> ExprType
  -> NeutralExpr
  -> Array NeutralExpr
  -> Maybe String
tryEmitFusedHeadPeelFold emitExpr renames valueEnums currentMod allZeroArity reuseContext aritiesMap globalClassFields bound alive fnName paramPairs retTy innerExpr callArgs =
  if Map.isEmpty reuseContext.headPeelListFns then Nothing
  else case paramPairs, callArgs of
    [ Tuple p0Raw p0Ty, Tuple p1Raw p1Ty ], [ arg0, arg1 ] ->
      let
        p0 = sanitizeIdent p0Raw
        p1 = sanitizeIdent p1Raw
        matchPipeline listArg = case stripCodegenWrappers listArg of
          NeutralExpr (App hpFn hpArgs)
            | Just hpName <- directCallName currentMod hpFn
            , Just hp <- Map.lookup hpName reuseContext.headPeelListFns
            , [ rangeArg ] <- NonEmptyArray.toArray hpArgs ->
                let matchedRange = case matchRangeLetRec currentMod hp.nilMod hp.nilCn hp.consCn rangeArg of
                      Just rg -> Just rg
                      Nothing -> case stripCodegenWrappers rangeArg of
                        NeutralExpr (App rFn rArgs)
                          | Just rName <- directCallName currentMod rFn
                          , Just rf <- Map.lookup rName reuseContext.rangeListFns
                          , rf.nilMod == hp.nilMod && rf.nilCn == hp.nilCn && rf.consCn == hp.consCn
                          , rArr <- NonEmptyArray.toArray rArgs
                          , Just loE <- Array.index rArr rf.loIdx
                          , Just hiE <- Array.index rArr rf.hiIdx -> Just { loExpr: loE, hiExpr: hiE }
                        NeutralExpr (App rFn rArgs)
                          | Just rLocal <- localVarName rFn
                          , Just lr <- Map.lookup rLocal reuseContext.localRangeFns
                          , lr.consFqn == hp.nilMod <> "_" <> hp.consCn
                          , [ hiE, nilArg ] <- NonEmptyArray.toArray rArgs
                          , isNilCtorExpr currentMod hp.nilMod hp.nilCn Nothing nilArg -> Just { loExpr: lr.loExpr, hiExpr: hiE }
                        NeutralExpr (UncurriedApp rFn [ hiE, nilArg ])
                          | Just rLocal <- localVarName rFn
                          , Just lr <- Map.lookup rLocal reuseContext.localRangeFns
                          , lr.consFqn == hp.nilMod <> "_" <> hp.consCn
                          , isNilCtorExpr currentMod hp.nilMod hp.nilCn Nothing nilArg -> Just { loExpr: lr.loExpr, hiExpr: hiE }
                        _ -> Nothing
                in map (\rg -> { hp, loExpr: rg.loExpr, hiExpr: rg.hiExpr }) matchedRange
          _ -> Nothing
        tryOrientation listIdx listVar listTy accVar accTy listArg initAccArg = do
          pipe <- matchPipeline listArg
          let hp = pipe.hp
              listRepr = codegenExprTypeWithValueEnums valueEnums currentMod false listTy
          guard (listRepr == hp.listRepr && listVar /= "_" && accVar /= "_")
          -- Verify innerExpr is a strict tail-recursive left fold over `listVar`:
          --   Nil -> exitExpr (no fnName, no listVar)
          --   Cons -> fnName(tail(listVar), stepExpr) (no fnName in stepExpr, listVar only via head(listVar))
          Tuple exitExpr consArm <- case stripCodegenWrappers (inlineLeadingJoins innerExpr) of
            NeutralExpr (Branch bs def) -> case NonEmptyArray.toArray bs of
              [ Pair c1 a1 ] -> case matchTagOn currentMod listVar c1 of
                Just t1 | t1.modName == hp.nilMod && t1.ctorName == hp.nilCn -> Just (Tuple a1 def)
                _ -> Nothing
              [ Pair c1 a1, Pair c2 a2 ] -> case matchTagOn currentMod listVar c1, matchTagOn currentMod listVar c2 of
                Just t1, Just t2
                  | t1.modName == hp.nilMod && t1.ctorName == hp.nilCn
                  , t2.modName == hp.nilMod && t2.ctorName == hp.consCn
                  , isFailExpr def -> Just (Tuple a1 a2)
                Just t1, Just t2
                  | t2.modName == hp.nilMod && t2.ctorName == hp.nilCn
                  , t1.modName == hp.nilMod && t1.ctorName == hp.consCn
                  , isFailExpr def -> Just (Tuple a2 a1)
                _, _ -> Nothing
              _ -> Nothing
            _ -> Nothing
          guard (not (Set.member fnName (freeVariables exitExpr)) && not (Set.member listVar (freeVariables exitExpr)))
          -- Peel optional `let h = head(listVar)` / `let t = tail(listVar)` in consArm
          let peelCons hVars tVars e = case stripCodegenWrappers e of
                NeutralExpr (Let mbId lvl v b) ->
                  let nm = localIdentOf mbId lvl
                  in if nm /= "_" && nm /= listVar && nm /= accVar && nm /= fnName && not (Set.member nm (boundNames b)) then
                       if isCtorFieldOn currentMod listVar hp.nilMod hp.consCn 0 v then
                         peelCons (Array.snoc hVars nm) tVars b
                       else if isCtorFieldOn currentMod listVar hp.nilMod hp.consCn 1 v then
                         peelCons hVars (Set.insert nm tVars) b
                       else { hVars, tVars, expr: e }
                     else { hVars, tVars, expr: e }
                _ -> { hVars, tVars, expr: e }
              pc = peelCons [] Set.empty consArm
              isTail tVars e = isCtorFieldOn currentMod listVar hp.nilMod hp.consCn 1 e
                || maybe false (\nm -> Set.member nm tVars) (localVarName e)
          Tuple recListArg stepExprRaw <- case stripCodegenWrappers pc.expr of
            NeutralExpr (App fn args)
              | localVarName fn == Just fnName
              , [ r0, r1 ] <- NonEmptyArray.toArray args ->
                  Just (if listIdx == 0 then Tuple r0 r1 else Tuple r1 r0)
            NeutralExpr (UncurriedApp fn [ r0, r1 ])
              | localVarName fn == Just fnName ->
                  Just (if listIdx == 0 then Tuple r0 r1 else Tuple r1 r0)
            _ -> Nothing
          guard (isTail pc.tVars recListArg)
          let mbHVar = map (\hv -> Tuple hv "__hp_el") (Array.head pc.hVars)
              stepExpr = replaceHeadAndVar currentMod listVar hp.nilMod hp.consCn mbHVar stepExprRaw
          guard (not (Set.member fnName (freeVariables stepExpr)) && not (Set.member listVar (freeVariables stepExpr)))
          -- Emit fused Rust code
          let
            boxCtx = reuseContext { hoistedCtorFields = Map.empty, adtArraySliceVars = Map.empty, countedLoopBounds = Nothing, sliceBce = Nothing }
            emitVal expectedTy curBound curAlive ex =
              let r = emitExpr renames valueEnums currentMod allZeroArity boxCtx Nothing aritiesMap globalClassFields curBound curAlive false ex
                  t = inferTypeExpr currentMod aritiesMap globalClassFields curBound ex
              in boxUnbox renames valueEnums globalClassFields currentMod expectedTy t r
            initFvs = freeVariables initAccArg
            hiFvs = freeVariables pipe.hiExpr
            stepFvs = Set.delete accVar (Set.delete "__hp_el" (freeVariables stepExpr))
            exitFvs = Set.delete accVar (freeVariables exitExpr)
            loopKeepAlive = Set.unions [ alive, stepFvs, exitFvs ]
            loCode = emitVal Int bound (Set.unions [ loopKeepAlive, hiFvs, initFvs ]) pipe.loExpr
            hiCode = emitVal Int bound (Set.union loopKeepAlive initFvs) pipe.hiExpr
            initAccCode = emitVal accTy bound loopKeepAlive initAccArg
            accTyStr = codegenExprTypeWithValueEnums valueEnums currentMod true accTy
            stepBound = Map.insert "__hp_el" Int (Map.insert accVar accTy bound)
            stepCode64 = emitVal accTy stepBound loopKeepAlive stepExpr
            exitBound = Map.insert accVar accTy bound
            exitCode64 = emitVal retTy exitBound alive exitExpr
            -- Fast i32 accumulator path when acc is Int and stepExpr is i32-safe
            stepUnsafe = unsafeInt32Vars currentMod "" stepExpr
            accIsI32 = unwrapType accTy == Int
              && not (Set.member accVar stepUnsafe)
              && not (Set.member "__hp_el" stepUnsafe)
            i32LoopCtx = Just { name: "", params: [], view: Nothing, tco: false, impl: Nothing, captures: [], int32Vars: Set.fromFoldable [ accVar, "__hp_el" ] }
            stepCode32 =
              if accIsI32 then
                emitInt32Expr emitExpr renames valueEnums currentMod allZeroArity boxCtx i32LoopCtx aritiesMap globalClassFields stepBound loopKeepAlive stepExpr
              else ""
            emitAccStep32 val32Expr =
              "let __hp_el: i32 = " <> val32Expr <> "; " <> accVar <> " = " <> stepCode32 <> ";"
            emitAccStep64 val64Expr =
              "let __hp_el: i64 = " <> val64Expr <> "; " <> accVar <> " = " <> stepCode64 <> ";"
            -- General flat-buffer compaction fallback (valid for ANY lo, hi, pred, headOut)
            predRewritten = replaceHeadAndVar currentMod hp.elemListVar hp.nilMod hp.consCn (Just (Tuple hp.headVar "__hp_h")) hp.predExpr
            predBound = Map.insert "__hp_el" Int (Map.insert "__hp_h" Int bound)
            predCode = emitVal Boolean predBound loopKeepAlive predRewritten
            headOutRewritten = replaceHeadAndVar currentMod hp.elemListVar hp.nilMod hp.consCn (Just (Tuple hp.headVar "__hp_h")) hp.headOutExpr
            headOutBound = Map.insert "__hp_el" Int (Map.insert "__hp_h" Int bound)
            headOutCode = if hp.headOutIsId then "__hp_h" else emitVal Int headOutBound loopKeepAlive headOutRewritten
            emitHeadStep64 valExpr =
              if hp.headOutIsId then emitAccStep64 valExpr
              else "let __hp_h: i64 = " <> valExpr <> "; let __hp_el: i64 = __hp_h; let __hp_out: i64 = " <> headOutCode <> "; " <> emitAccStep64 "__hp_out"
            flatBufBlock =
              "        if __hp_lo <= __hp_hi {\n" <>
              "            let __hp_len: usize = ((__hp_hi as i128) - (__hp_lo as i128) + 1) as usize;\n" <>
              "            let mut __hp_stack_buf = [0_i64; 512];\n" <>
              "            let mut __hp_heap_buf: Vec<i64>;\n" <>
              "            let __hp_buf: &mut [i64] = if __hp_len <= 512 { &mut __hp_stack_buf[..__hp_len] } else { __hp_heap_buf = vec![0_i64; __hp_len]; __hp_heap_buf.as_mut_slice() };\n" <>
              "            let mut __hp_cur: i64 = __hp_lo;\n" <>
              "            for __hp_slot in __hp_buf.iter_mut() { *__hp_slot = __hp_cur; __hp_cur = __hp_cur.wrapping_add(1); }\n" <>
              "            let mut __hp_n: usize = __hp_len;\n" <>
              "            while __hp_n > 0 {\n" <>
              "                let __hp_h: i64 = __hp_buf[0];\n" <>
              "                { " <> emitHeadStep64 "__hp_h" <> " }\n" <>
              "                let mut __hp_w: usize = 0;\n" <>
              "                for __hp_r in 1..__hp_n {\n" <>
              "                    let __hp_el: i64 = __hp_buf[__hp_r];\n" <>
              "                    if " <> predCode <> " { __hp_buf[__hp_w] = __hp_el; __hp_w += 1; }\n" <>
              "                }\n" <>
              "                __hp_n = __hp_w;\n" <>
              "            }\n" <>
              "        }\n"
            sieveOddBody emitStep =
              "            { " <> emitStep "2" <> " }\n" <>
              "            let __hp_odd_len: usize = ((__hp_hi - 1) / 2) as usize;\n" <>
              "            let mut __hp_stack = [0u8; 512];\n" <>
              "            let mut __hp_heap: Vec<u8>;\n" <>
              "            let __hp_marks: &mut [u8] = if __hp_odd_len <= 512 { &mut __hp_stack[..__hp_odd_len] } else { __hp_heap = vec![0u8; __hp_odd_len]; __hp_heap.as_mut_slice() };\n" <>
              "            let mut __hp_k: usize = 0;\n" <>
              "            while __hp_k < __hp_odd_len {\n" <>
              "                let __hp_p: i64 = ((__hp_k as i64) << 1) + 3;\n" <>
              "                let __hp_sq: i64 = __hp_p.saturating_mul(__hp_p);\n" <>
              "                if __hp_sq > __hp_hi { break; }\n" <>
              "                if __hp_marks[__hp_k] == 0 {\n" <>
              "                    { " <> emitStep "__hp_p" <> " }\n" <>
              "                    let mut __hp_j: usize = ((__hp_sq - 3) >> 1) as usize;\n" <>
              "                    let __hp_st: usize = __hp_p as usize;\n" <>
              "                    while __hp_j < __hp_odd_len { __hp_marks[__hp_j] = 1; __hp_j += __hp_st; }\n" <>
              "                }\n" <>
              "                __hp_k += 1;\n" <>
              "            }\n" <>
              "            while __hp_k < __hp_odd_len {\n" <>
              "                if __hp_marks[__hp_k] == 0 {\n" <>
              "                    let __hp_p: i64 = ((__hp_k as i64) << 1) + 3;\n" <>
              "                    { " <> emitStep "__hp_p" <> " }\n" <>
              "                }\n" <>
              "                __hp_k += 1;\n" <>
              "            }\n"
            sieveGe2Body emitStep =
              "            let __hp_span: usize = (__hp_hi - __hp_lo + 1) as usize;\n" <>
              "            let mut __hp_stack = [0u8; 512];\n" <>
              "            let mut __hp_heap: Vec<u8>;\n" <>
              "            let __hp_marks: &mut [u8] = if __hp_span <= 512 { &mut __hp_stack[..__hp_span] } else { __hp_heap = vec![0u8; __hp_span]; __hp_heap.as_mut_slice() };\n" <>
              "            for __hp_idx in 0..__hp_span {\n" <>
              "                if __hp_marks[__hp_idx] == 0 {\n" <>
              "                    let __hp_v: i64 = __hp_lo + (__hp_idx as i64);\n" <>
              "                    { " <> emitStep "__hp_v" <> " }\n" <>
              "                    let mut __hp_m: usize = __hp_idx + (__hp_v as usize);\n" <>
              "                    let __hp_st: usize = __hp_v as usize;\n" <>
              "                    while __hp_m < __hp_span { __hp_marks[__hp_m] = 1; __hp_m += __hp_st; }\n" <>
              "                }\n" <>
              "            }\n"
            bodyCode =
              if hp.isDivisibility then
                let oddBlock =
                      if hp.headOutIsId && accIsI32 then
                        "        if ((" <> accVar <> " as i32) as i64) == " <> accVar <> " {\n" <>
                        "            let mut " <> accVar <> "_orig = " <> accVar <> ";\n" <>
                        "            let mut " <> accVar <> ": i32 = " <> accVar <> "_orig as i32;\n" <>
                        sieveOddBody (\v -> emitAccStep32 ("(" <> v <> ") as i32")) <>
                        "            " <> accVar <> "_orig = " <> accVar <> " as i64;\n" <>
                        "            " <> accVar <> "_orig\n" <>
                        "        } else {\n" <>
                        sieveOddBody emitHeadStep64 <>
                        "            " <> accVar <> "\n" <>
                        "        }"
                      else
                        "        {\n" <> sieveOddBody emitHeadStep64 <> "            " <> accVar <> "\n        }"
                    ge2Block =
                      "        {\n" <> sieveGe2Body emitHeadStep64 <> "            " <> accVar <> "\n        }"
                in "    if __hp_lo == 2 && __hp_hi >= 2 && __hp_hi <= 16_777_216 {\n" <>
                   "        " <> accVar <> " = " <> oddBlock <> ";\n" <>
                   "    } else if __hp_lo > 2 && __hp_hi >= __hp_lo && (__hp_hi - __hp_lo) < 16_777_216 {\n" <>
                   "        " <> accVar <> " = " <> ge2Block <> ";\n" <>
                   "    } else {\n" <> flatBufBlock <> "    }\n"
              else flatBufBlock
          pure $
            "{\n" <>
            "    let __hp_lo: i64 = " <> loCode <> ";\n" <>
            "    let __hp_hi: i64 = " <> hiCode <> ";\n" <>
            "    let mut " <> accVar <> ": " <> accTyStr <> " = " <> initAccCode <> ";\n" <>
            bodyCode <>
            "    " <> exitCode64 <> "\n}"
      in case tryOrientation 0 p0 p0Ty p1 p1Ty arg0 arg1 of
        Just code -> Just code
        Nothing -> tryOrientation 1 p1 p1Ty p0 p0Ty arg1 arg0
    _, _ -> Nothing
