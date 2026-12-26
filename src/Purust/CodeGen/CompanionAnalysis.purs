-- | Discovery of HO-specialized companions, reflexive Eq workers, and reverse-accumulator list builders.
module Purust.CodeGen.CompanionAnalysis
  ( computeHoSpecFns
  , computeLocalEqWorkers
  , computeRevAccListBuilders
  ) where

import Prelude
import Control.Alternative (guard)
import PureScript.Backend.Optimizer.Syntax (BackendSyntax(..), BackendAccessor(..), BackendOperator(..), BackendOperator1(..), BackendOperator2(..), BackendOperatorOrd(..), Pair(..))
import PureScript.Backend.Optimizer.Syntax as Syn
import PureScript.Backend.Optimizer.Convert (BackendBindingGroup)
import PureScript.Backend.Optimizer.Semantics (NeutralExpr(..))
import Purust.DataLayout (ValueEnums)
import PureScript.Backend.Optimizer.CoreFn (ExprType(..), Ident(..), Literal(..), ModuleName(..), Prop(..), Qualified(..))
import PureScript.Backend.Optimizer.CoreFn as CoreFn
import Data.String as String
import Data.Array as Array
import Data.Array.NonEmpty as NonEmptyArray
import Data.Traversable (traverse)
import Data.Newtype (unwrap)
import Data.Tuple (Tuple(..))
import Data.Set (Set)
import Data.Set as Set
import Data.Map (Map)
import Data.Map as Map
import Data.String.Pattern (Pattern(..), Replacement(..))
import Data.Maybe (Maybe(..), fromMaybe, isJust)
import Purust.CodeGen.Types (UnboxedRetKind, RevAccListBuilder)
import Purust.CodeGen.TypeRepr (boundNames, codegenExprTypeWithValueEnums, directCallName, exprChildren, extractAbsParams, extractAllArgTypes, extractFinalRetType, freeVariables, inlineJoinThunk, leadingAbsArity, localVarName, sanitizeIdent, stripCodegenWrappers, unwrapType)
import Purust.CodeGen.Ir.Analysis (isEffectOrSTType)
import Purust.CodeGen.Ir.Core (exprSizeWithin, extractUncurriedAbs, isClassDictType, inferTypeExpr, dedupArgs)
import Purust.CodeGen.Loop.Analysis (betaApplyTopLetRec, extractLetRecAbs)

computeHoSpecFns
  :: ValueEnums
  -> String
  -> Map String ExprType
  -> Map String (Array (Tuple String ExprType))
  -> Map String (Set Int)
  -> Map String { paramIdx :: Int, adtRepr :: String, innerAdt :: String, rcBorrow :: Boolean }
  -> Map String UnboxedRetKind
  -> Set String
  -> Set String
  -> Array (BackendBindingGroup Ident NeutralExpr)
  -> Map String { hoParams :: Map Int { argTys :: Array ExprType, retTy :: ExprType }, isCountedIter :: Boolean, isBorrowedDyn :: Boolean }
computeHoSpecFns _valueEnums modNameStr aritiesMap globalClassFields strBorrowFns adtBorrowFns unboxedRetFns privateWorkers functionIterators groups =
  let
    calledFns = Array.foldl (\acc g -> Array.foldl (\s (Tuple _ e) -> Set.union s (collectDirectCalls e)) acc g.bindings) Set.empty groups
    collectDirectCalls e@(NeutralExpr syn) = case syn of
      App fn args ->
        let s0 = case directCallName modNameStr fn of
              Just nm -> Set.singleton nm
              Nothing -> Set.empty
        in Set.union s0 (Array.foldl (\a x -> Set.union a (collectDirectCalls x)) (collectDirectCalls fn) (NonEmptyArray.toArray args))
      UncurriedApp fn args ->
        let s0 = case directCallName modNameStr fn of
              Just nm -> Set.singleton nm
              Nothing -> Set.empty
        in Set.union s0 (Array.foldl (\a x -> Set.union a (collectDirectCalls x)) (collectDirectCalls fn) args)
      _ -> Array.foldl (\a x -> Set.union a (collectDirectCalls x)) Set.empty (exprChildren e)

    isCtorDefExpr e = case stripCodegenWrappers e of
      NeutralExpr (CtorDef _ _ _ _) -> true
      _ -> false

    containsLetRec e@(NeutralExpr syn) = case syn of
      LetRec _ _ _ -> true
      _ -> Array.any containsLetRec (exprChildren e)

    isHoLeafTy allowRecArr t = case unwrapType t of
      Int -> true
      Number -> true
      Boolean -> true
      Char -> true
      Unit -> true
      String -> true
      Any -> true
      TypeVar _ -> allowRecArr
      ADT _ _ _ -> not (isClassDictType globalClassFields t)
      Record _ -> allowRecArr && not (isClassDictType globalClassFields t)
      Array _ -> allowRecArr
      _ -> false

    hoSigOf allowRecArr ty = case unwrapType ty of
      Func fArgs fRet
        | Array.length fArgs >= 1 && Array.length fArgs <= 2
        , Array.all (isHoLeafTy allowRecArr) fArgs && isHoLeafTy allowRecArr fRet ->
            Just { argTys: fArgs, retTy: fRet }
      _ -> Nothing

    identOf mbId lvl = case mbId of
      Just (Ident n) -> sanitizeIdent n
      Nothing -> "lvl_" <> show (unwrap lvl)

    -- Prove a function parameter `pName` (at index `paramIdx` of `identName`
    -- with total arity `totalArity`) never escapes `rootBody`: every use is
    -- either a direct saturated call `pName(a1..ak)` or forwarded unchanged in
    -- slot `paramIdx` of a self-recursive call `identName(..., pName, ...)`.
    hoParamNonEscaping identName totalArity pName paramIdx pArity rootBody =
      let go e@(NeutralExpr syn) =
            if not (Set.member pName (freeVariables e)) then true
            else case syn of
              Typed _ inn -> go inn
              Syn.TypeApp inn _ -> go inn
              App fn argsNe ->
                let args = NonEmptyArray.toArray argsNe
                in if localVarName fn == Just pName && Array.length args == pArity then
                     Array.all go args
                   else if directCallName modNameStr fn == Just identName
                        && Array.length args == totalArity
                        && (Array.index args paramIdx >>= localVarName) == Just pName then
                     Array.all (\(Tuple j a) -> j == paramIdx || go a) (Array.mapWithIndex Tuple args)
                   else
                     go fn && Array.all go args
              UncurriedApp fn args ->
                if localVarName fn == Just pName && Array.length args == pArity then
                  Array.all go args
                else
                  go fn && Array.all go args
              Local mbId lvl -> identOf mbId lvl /= pName
              Let mbId lvl v b -> go v && (identOf mbId lvl == pName || go b)
              EffectBind mbId lvl v b -> go v && (identOf mbId lvl == pName || go b)
              Abs ps b ->
                if Array.any (\(Tuple m l) -> identOf m l == pName) (NonEmptyArray.toArray ps) then true
                else not (Set.member pName (freeVariables b))
              UncurriedAbs ps b ->
                if Array.any (\(Tuple m l) -> identOf m l == pName) ps then true
                else not (Set.member pName (freeVariables b))
              UncurriedEffectAbs ps b ->
                if Array.any (\(Tuple m l) -> identOf m l == pName) ps then true
                else not (Set.member pName (freeVariables b))
              LetRec _ _ _ -> not (Set.member pName (freeVariables e))
              _ -> Array.all go (exprChildren e)
      in go rootBody

    analyzeGroup g = Array.mapMaybe (\(Tuple (Ident rawName) expr) ->
      let rawIdentName = sanitizeIdent rawName
          identName = modNameStr <> "_" <> rawIdentName
          inferredType = fromMaybe Any (Map.lookup identName aritiesMap)
          argTypes = extractAllArgTypes inferredType
          arity = Array.length argTypes
          retType = extractFinalRetType inferredType
          innerExpr = case expr of
            NeutralExpr (Typed _ i) -> i
            _ -> expr
          isCounted = Set.member identName functionIterators
          hoParamsGeneric = Map.fromFoldable (Array.mapMaybe (\(Tuple i ty) -> map (Tuple i) (hoSigOf false ty)) (Array.mapWithIndex Tuple argTypes))
          hoParamsWide = Map.fromFoldable (Array.mapMaybe (\(Tuple i ty) -> map (Tuple i) (hoSigOf true ty)) (Array.mapWithIndex Tuple argTypes))
          extractedDirect = case extractAbsParams arity innerExpr of
            Just (Tuple params body) | dedup <- dedupArgs params, Array.all (_ /= "_") dedup -> Just (Tuple dedup body)
            _ -> Nothing
          supportedNonRec = case extractedDirect of
            Just _ -> true
            Nothing ->
              let prefixArity = leadingAbsArity expr
              in if prefixArity > 0 && prefixArity < arity then
                   case extractAbsParams prefixArity expr of
                     Just (Tuple prefixParams body) ->
                       let prefixBound = Map.fromFoldable (Array.filter (\(Tuple nm _) -> nm /= "_") (Array.zip prefixParams (Array.take prefixArity argTypes)))
                           remTypes = Array.drop prefixArity argTypes
                           argNames = Array.mapWithIndex (\i _ -> "__purust_arg_" <> show i) remTypes
                       in isJust (betaApplyTopLetRec modNameStr aritiesMap globalClassFields prefixBound retType argNames remTypes body)
                     Nothing -> false
                 else false
          nonEscapingHoParams = case extractedDirect of
            Nothing -> Map.empty
            Just (Tuple dedup body) ->
              Map.fromFoldable $ Array.mapMaybe (\(Tuple i sig) ->
                case Array.index dedup i of
                  Just pNm | hoParamNonEscaping identName arity pNm i (Array.length sig.argTys) body ->
                    Just (Tuple i sig)
                  _ -> Nothing
              ) (Map.toUnfoldable hoParamsWide :: Array (Tuple Int { argTys :: Array ExprType, retTy :: ExprType }))
          isSelfRecSingle = g.recursive && Array.length g.bindings == 1
      in if rawIdentName /= "main"
            && arity >= 1
            && not (isEffectOrSTType retType)
            && not (isCtorDefExpr expr)
            && not (Set.member identName privateWorkers)
            && not (Map.member identName strBorrowFns)
            && not (Map.member identName unboxedRetFns)
            && Set.member identName calledFns
         then
           if not (Map.member identName adtBorrowFns) && isCounted && argTypes == [ Int, Func [ Int ] Int, Int ] && retType == Int && not (Map.isEmpty hoParamsGeneric) then
             Just (Tuple identName { hoParams: Map.singleton 1 { argTys: [ Int ], retTy: Int }, isCountedIter: true, isBorrowedDyn: false })
           else if not (Map.member identName adtBorrowFns) && not g.recursive && not (containsLetRec expr) && supportedNonRec && not (Map.isEmpty hoParamsGeneric) && exprSizeWithin 60 expr then
             Just (Tuple identName { hoParams: hoParamsGeneric, isCountedIter: false, isBorrowedDyn: false })
           else if (not g.recursive || isSelfRecSingle) && not (containsLetRec expr) && not (Map.isEmpty nonEscapingHoParams) && exprSizeWithin 260 expr then
             Just (Tuple identName { hoParams: nonEscapingHoParams, isCountedIter: false, isBorrowedDyn: true })
           else if not (Map.member identName adtBorrowFns) && not g.recursive && not (containsLetRec expr) && supportedNonRec && not (Map.isEmpty hoParamsGeneric) && exprSizeWithin 200 expr then
             Just (Tuple identName { hoParams: hoParamsGeneric, isCountedIter: false, isBorrowedDyn: false })
           else Nothing
         else Nothing
    ) g.bindings
  in Map.fromFoldable (Array.concatMap analyzeGroup groups)

computeLocalEqWorkers
  :: forall r
   . ValueEnums
  -> String
  -> Map String ExprType
  -> Map String (Array (Tuple String ExprType))
  -> Array { recursive :: Boolean, bindings :: Array (Tuple Ident NeutralExpr) | r }
  -> Map String { workerName :: String, enumName :: String, adtTy :: ExprType, param0 :: String, param1 :: String, body :: NeutralExpr, reflexive :: Boolean }
computeLocalEqWorkers valueEnums modNameStr aritiesMap globalClassFields groups =
  let
    identOf mbId lvl = case mbId of
      Just (Ident n) -> sanitizeIdent n
      Nothing -> "lvl_" <> show (unwrap lvl)
    onlyBorrowedEqParam dictFqn p root = go root
      where
      go e@(NeutralExpr syn) =
        if not (Set.member p (freeVariables e)) then true
        else case syn of
          Typed _ inner -> go inner
          Syn.TypeApp inner _ -> go inner
          PrimOp (Op1 (OpIsTag _) a) | localVarName a == Just p -> true
          Accessor base (GetCtorField _ _ _ _ _ _) | localVarName base == Just p -> true
          App fn args
            | NeutralExpr (Accessor dBase (GetProp "eq")) <- stripCodegenWrappers fn
            , directCallName modNameStr dBase == Just dictFqn
            , [ a0, a1 ] <- NonEmptyArray.toArray args ->
                (localVarName a0 == Just p || go a0) && (localVarName a1 == Just p || go a1)
          Local mbId lvl -> identOf mbId lvl /= p
          Let mbId lvl v b -> go v && (identOf mbId lvl == p || go b)
          EffectBind mbId lvl v b -> go v && (identOf mbId lvl == p || go b)
          Abs ps b -> Array.any (\(Tuple m l) -> identOf m l == p) (NonEmptyArray.toArray ps) || go b
          UncurriedAbs ps b -> Array.any (\(Tuple m l) -> identOf m l == p) ps || go b
          UncurriedEffectAbs ps b -> Array.any (\(Tuple m l) -> identOf m l == p) ps || go b
          LetRec _ bs b ->
            Array.any (\(Tuple (Ident n) _) -> sanitizeIdent n == p) (NonEmptyArray.toArray bs)
              || (Array.all (\(Tuple _ v) -> go v) (NonEmptyArray.toArray bs) && go b)
          _ -> Array.all go (exprChildren e)
    isReflexiveEqBody dictFqn p0 p1 root =
      let
        extractTagTest p e = case stripCodegenWrappers e of
          NeutralExpr (PrimOp (Op1 (OpIsTag (Qualified _ (Ident c))) subj)) | localVarName subj == Just p -> Just (sanitizeIdent c)
          _ -> Nothing
        splitAnds e = case stripCodegenWrappers e of
          NeutralExpr (PrimOp (Op2 OpBooleanAnd l r)) -> splitAnds l <> splitAnds r
          other -> [ other ]
        isSameFieldEq ctor e = case stripCodegenWrappers e of
          NeutralExpr (PrimOp (Op2 op l r)) ->
            let okOp = case op of
                  OpIntOrd OpEq -> true
                  OpCharOrd OpEq -> true
                  OpBooleanOrd OpEq -> true
                  OpStringOrd OpEq -> true
                  _ -> false
            in okOp && case stripCodegenWrappers l, stripCodegenWrappers r of
              NeutralExpr (Accessor b0 (GetCtorField _ _ _ (Ident c0) _ i0)), NeutralExpr (Accessor b1 (GetCtorField _ _ _ (Ident c1) _ i1)) ->
                sanitizeIdent c0 == ctor && sanitizeIdent c1 == ctor && i0 == i1
                  && ((localVarName b0 == Just p0 && localVarName b1 == Just p1) || (localVarName b0 == Just p1 && localVarName b1 == Just p0))
              _, _ -> false
          NeutralExpr (App fn args) -> case stripCodegenWrappers fn, NonEmptyArray.toArray args of
            NeutralExpr (Accessor dBase (GetProp "eq")), [ l, r ] ->
              let okDict = case directCallName modNameStr dBase of
                    Just nm | nm == dictFqn -> true
                    Just "Data_Eq_eqInt" -> true
                    Just "Data_Eq_eqChar" -> true
                    Just "Data_Eq_eqBoolean" -> true
                    Just "Data_Eq_eqString" -> true
                    _ -> case stripCodegenWrappers dBase of
                      NeutralExpr (App df das) -> case directCallName modNameStr df, NonEmptyArray.toArray das of
                        Just "Data_Eq_eqArray", [ d0 ] -> directCallName modNameStr d0 == Just dictFqn
                        Just "Data_Map_Internal_eqMap", [ dk, dv ] ->
                          (directCallName modNameStr dk == Just "Data_Eq_eqString" || directCallName modNameStr dk == Just "Data_Eq_eqInt")
                            && directCallName modNameStr dv == Just dictFqn
                        _, _ -> false
                      _ -> false
              in okDict && case stripCodegenWrappers l, stripCodegenWrappers r of
                NeutralExpr (Accessor b0 (GetCtorField _ _ _ (Ident c0) _ i0)), NeutralExpr (Accessor b1 (GetCtorField _ _ _ (Ident c1) _ i1)) ->
                  sanitizeIdent c0 == ctor && sanitizeIdent c1 == ctor && i0 == i1
                    && ((localVarName b0 == Just p0 && localVarName b1 == Just p1) || (localVarName b0 == Just p1 && localVarName b1 == Just p0))
                _, _ -> false
            _, _ -> false
          _ -> false
        checkArm ctor bodyExpr =
          let cs = splitAnds bodyExpr
          in case Array.uncons cs of
            Just { head: h, tail: t } ->
              extractTagTest p1 h == Just ctor && Array.all (isSameFieldEq ctor) t
            Nothing -> false
        checkFallback defExpr =
          let cs = splitAnds defExpr
          in case Array.uncons cs of
            Just { head: h, tail: t } -> case extractTagTest p0 h of
              Just ctor -> case Array.uncons t of
                Just { head: h2, tail: t2 } -> extractTagTest p1 h2 == Just ctor && Array.all (isSameFieldEq ctor) t2
                Nothing -> false
              Nothing -> false
            Nothing -> false
      in case stripCodegenWrappers root of
        NeutralExpr (Branch brs def) ->
          Array.all (\(Pair c b) -> case extractTagTest p0 c of
            Just ctor -> checkArm ctor b
            Nothing -> false
          ) (NonEmptyArray.toArray brs)
            && (case stripCodegenWrappers def of
                  NeutralExpr (Lit (LitBoolean false)) -> true
                  _ -> checkFallback def)
        _ -> false
    checkBinding (Tuple (Ident rawNm) bExpr) =
      let dictFqn = modNameStr <> "_" <> sanitizeIdent rawNm
          inferredTy = inferTypeExpr modNameStr aritiesMap globalClassFields Map.empty bExpr
          isEqDict = case unwrapType inferredTy of
            ADT _ fqn _ ->
              let dMod = String.replaceAll (Pattern ".") (Replacement "_") (String.joinWith "_" (Array.dropEnd 1 fqn))
                  dNm = sanitizeIdent (fromMaybe "" (Array.last fqn))
              in dMod == "Data_Eq" && dNm == "Eq"
            _ -> false
      in if not isEqDict || modNameStr == "Data_Eq" then Nothing
         else case stripCodegenWrappers bExpr of
           NeutralExpr (Lit (LitRecord [ Prop "eq" eqVal ])) -> do
             let eqValTy = inferTypeExpr modNameStr aritiesMap globalClassFields Map.empty eqVal
                 argTys = extractAllArgTypes eqValTy
             t0 <- Array.index argTys 0
             t1 <- Array.index argTys 1
             guard (t0 == t1)
             let repr0 = codegenExprTypeWithValueEnums valueEnums modNameStr false t0
             guard (String.indexOf (Pattern "std::rc::Rc<") repr0 == Just 0 && String.drop (String.length repr0 - 1) repr0 == ">")
             let enumName = String.drop 12 (String.take (String.length repr0 - 1) repr0)
             Tuple params eqBody <- case extractAbsParams 2 eqVal of
               Just (Tuple [ a, b ] eb) -> Just (Tuple [ sanitizeIdent a, sanitizeIdent b ] eb)
               _ -> case extractUncurriedAbs eqVal of
                 Just (Tuple [ Tuple m0 l0, Tuple m1 l1 ] eb) -> Just (Tuple [ identOf m0 l0, identOf m1 l1 ] eb)
                 _ -> Nothing
             p0 <- Array.index params 0
             p1 <- Array.index params 1
             guard (p0 /= "_" && p1 /= "_" && p0 /= p1)
             guard (onlyBorrowedEqParam dictFqn p0 eqBody && onlyBorrowedEqParam dictFqn p1 eqBody)
             let reflexive = isReflexiveEqBody dictFqn p0 p1 eqBody
             pure (Tuple dictFqn { workerName: dictFqn <> "__eq", enumName, adtTy: t0, param0: p0, param1: p1, body: eqBody, reflexive })
           _ -> Nothing
  in Map.fromFoldable (Array.concatMap (Array.mapMaybe checkBinding <<< _.bindings) groups)

-- | Detect top-level tail-recursive `Cons`-accumulator + `Data.List.reverse`
-- | list producers (`go Nil ...` pushing elements via `Cons elem acc` and
-- | exiting via `Data.List.reverse acc`). Because elements are pushed in exact
-- | left-to-right order before `reverse`, `List.foldl step init (builder args)`
-- | can be deforested by replacing `acc` with the fold accumulator and fusing
-- | `step` directly into the `LetRec` loop (inheriting all `directSingletonLetRec`
-- | passes such as `LinearIntMap`, `StackListParam`, and `i32` vars).
computeRevAccListBuilders
  :: String
  -> Map.Map String ExprType
  -> Map.Map String (Array (Tuple String ExprType))
  -> Array { recursive :: Boolean, bindings :: Array (Tuple Ident NeutralExpr) }
  -> Map.Map String RevAccListBuilder
computeRevAccListBuilders modNameStr aritiesMap globalClassFields groups =
  let
    hasList = Map.member "Data_List_Types_Cons" aritiesMap
      && Map.member "Data_List_Types_Nil" aritiesMap
      && Map.member "Data_List_reverse" aritiesMap
    isListTy ty = case unwrapType ty of
      ADT _ [ "Data", "List", "Types", "List" ] _ -> true
      CoreFn.TypeApp (ADT _ [ "Data", "List", "Types", "List" ] _) _ -> true
      _ -> false
    isListMod mbM = case mbM of
      Just (ModuleName "Data.List.Types") -> true
      Nothing -> modNameStr == "Data_List_Types"
      _ -> false
    isNilExpr e = case stripCodegenWrappers e of
      NeutralExpr (CtorSaturated (Qualified mbM _) _ _ (Ident "Nil") fs) -> Array.null fs && isListMod mbM
      _ -> directCallName modNameStr e == Just "Data_List_Types_Nil"
    matchConsOf accParam e = case stripCodegenWrappers e of
      NeutralExpr (CtorSaturated (Qualified mbM _) _ _ (Ident "Cons") [ Tuple _ el, Tuple _ rest ])
        | isListMod mbM && localVarName rest == Just accParam -> Just el
      NeutralExpr (App cFn cArgs)
        | directCallName modNameStr cFn == Just "Data_List_Types_Cons"
        , [ el, rest ] <- NonEmptyArray.toArray cArgs
        , localVarName rest == Just accParam -> Just el
      _ -> Nothing
    isReverseOf accParam e = case stripCodegenWrappers e of
      NeutralExpr (App rFn rArgs)
        | directCallName modNameStr rFn == Just "Data_List_reverse"
        , [ a ] <- NonEmptyArray.toArray rArgs
        , localVarName a == Just accParam -> true
      NeutralExpr (UncurriedApp rFn [ a ])
        | directCallName modNameStr rFn == Just "Data_List_reverse"
        , localVarName a == Just accParam -> true
      _ -> false
    identOf mbId lvl = case mbId of
      Just (Ident n) -> sanitizeIdent n
      Nothing -> "lvl_" <> show (unwrap lvl)
    checkBody lrName arity accIdx accParam = go
      where
      noAccOrSelf e = not (Set.member accParam (freeVariables e)) && not (Set.member lrName (freeVariables e))
      go e@(NeutralExpr syn) = case syn of
        Typed _ inner -> go inner
        Syn.TypeApp inner _ -> go inner
        Fail _ -> Just false
        Branch bs def -> do
          rs <- traverse (\(Pair c b) -> if noAccOrSelf c then go b else Nothing) (NonEmptyArray.toArray bs)
          rd <- go def
          pure (rd || Array.any identity rs)
        Let mbId lvl v b ->
          let nm = identOf mbId lvl
          in case inlineJoinThunk nm v b of
            Just inlined -> go inlined
            Nothing ->
              if nm == lrName || nm == accParam || not (noAccOrSelf v) then Nothing
              else go b
        App fn args
          | localVarName fn == Just lrName && NonEmptyArray.length args == arity ->
              checkCallArgs (NonEmptyArray.toArray args)
        UncurriedApp fn args
          | localVarName fn == Just lrName && Array.length args == arity ->
              checkCallArgs args
        _ ->
          if isReverseOf accParam e then Just false
          else Nothing
      checkCallArgs argsArr =
        let checkArg (Tuple i a) =
              if i == accIdx then
                if localVarName a == Just accParam then Just false
                else case matchConsOf accParam a of
                  Just el | noAccOrSelf el -> Just true
                  _ -> Nothing
              else if noAccOrSelf a then Just false
              else Nothing
        in map (Array.any identity) (traverse checkArg (Array.mapWithIndex Tuple argsArr))
    extractOne g =
      if g.recursive || not hasList then []
      else Array.mapMaybe (\(Tuple (Ident rawName) expr) ->
        let fnName = modNameStr <> "_" <> sanitizeIdent rawName
        in case Map.lookup fnName aritiesMap of
          Just fnTy | isListTy (extractFinalRetType fnTy) ->
            let argTys = extractAllArgTypes fnTy
                nArgs = Array.length argTys
                retTy = extractFinalRetType fnTy
            in if nArgs == 0 then Nothing
               else
                 let outerMb = case extractAbsParams nArgs expr of
                       Just (Tuple pNames body) ->
                         let ded = dedupArgs pNames
                         in Just { outerParams: Array.zip ded argTys, body }
                       Nothing ->
                         let pArity = leadingAbsArity expr
                             remTys = Array.drop pArity argTys
                             remNames = Array.mapWithIndex (\i _ -> "__ra_eta_" <> show i) remTys
                         in if pArity == 0 then
                              map (\b -> { outerParams: Array.zip remNames argTys, body: b })
                                (betaApplyTopLetRec modNameStr aritiesMap globalClassFields Map.empty retTy remNames remTys expr)
                            else case extractAbsParams pArity expr of
                              Just (Tuple pNames subBody) ->
                                let dedP = dedupArgs pNames
                                    pBound = Map.fromFoldable (Array.zip dedP (Array.take pArity argTys))
                                in map (\b -> { outerParams: Array.zip (dedP <> remNames) argTys, body: b })
                                     (betaApplyTopLetRec modNameStr aritiesMap globalClassFields pBound retTy remNames remTys subBody)
                              Nothing -> Nothing
                 in case outerMb of
                   Nothing -> Nothing
                   Just { outerParams, body } ->
                     let outerSet = Set.fromFoldable (map (\(Tuple p _) -> sanitizeIdent p) outerParams)
                     in if not (Set.isEmpty (Set.difference (freeVariables body) outerSet)) then Nothing
                        else case stripCodegenWrappers body of
                          NeutralExpr (LetRec _ lrBinds lrEntry) -> case NonEmptyArray.toArray lrBinds of
                            [ Tuple (Ident lrRaw) lrVal ] ->
                              let lrSan = sanitizeIdent lrRaw
                                  outerBound = Map.fromFoldable (map (\(Tuple p t) -> Tuple (sanitizeIdent p) t) outerParams)
                                  lrValTy = inferTypeExpr modNameStr aritiesMap globalClassFields outerBound lrVal
                              in case extractLetRecAbs lrValTy lrVal of
                                Just lrInfo ->
                                  let lrArity = Array.length lrInfo.params
                                      lrParams = Array.zip (map sanitizeIdent lrInfo.params) lrInfo.argTypes
                                      entryMb = case stripCodegenWrappers lrEntry of
                                        NeutralExpr (App eFn eArgs)
                                          | localVarName eFn == Just lrSan && NonEmptyArray.length eArgs == lrArity ->
                                              Just (NonEmptyArray.toArray eArgs)
                                        NeutralExpr (UncurriedApp eFn eArgs)
                                          | localVarName eFn == Just lrSan && Array.length eArgs == lrArity ->
                                              Just eArgs
                                        _ -> Nothing
                                  in case entryMb of
                                    Nothing -> Nothing
                                    Just entryArgs ->
                                      if Array.any (\a -> Set.member lrSan (freeVariables a)) entryArgs then Nothing
                                      else Array.findMap (\(Tuple accIdx (Tuple accParam accTy)) ->
                                        case Array.index entryArgs accIdx of
                                          Just initArg
                                            | accParam /= "_"
                                            , isListTy accTy
                                            , isNilExpr initArg
                                            , not (Set.member accParam outerSet)
                                            , not (Set.member accParam (boundNames lrInfo.body))
                                            , not (Set.member lrSan (boundNames lrInfo.body))
                                            , checkBody lrSan lrArity accIdx accParam lrInfo.body == Just true ->
                                                Just (Tuple fnName
                                                  { outerParams: map (\(Tuple p t) -> Tuple (sanitizeIdent p) t) outerParams
                                                  , lrName: lrSan
                                                  , lrParams
                                                  , lrIsUncurried: lrInfo.isUncurried
                                                  , accIdx
                                                  , accParam
                                                  , lrBody: lrInfo.body
                                                  , entryArgs
                                                  })
                                          _ -> Nothing
                                      ) (Array.mapWithIndex Tuple lrParams)
                                Nothing -> Nothing
                            _ -> Nothing
                          _ -> Nothing
          _ -> Nothing
      ) g.bindings
  in Map.fromFoldable (Array.concatMap extractOne groups)
