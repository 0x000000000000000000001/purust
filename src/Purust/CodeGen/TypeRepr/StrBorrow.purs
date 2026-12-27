-- | Escape and borrow-safety analysis for `&str` string parameters and slices.
module Purust.CodeGen.TypeRepr.StrBorrow
  ( strVarIsBorrowSafe
  , selfStrArgsOutliveLoop
  ) where

import Prelude
import Data.Array as Array
import Data.Array.NonEmpty as NonEmptyArray
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe)
import Data.Set as Set
import Data.Tuple (Tuple(..))
import PureScript.Backend.Optimizer.CoreFn (ExprType, Ident(..), Literal(..), Prop(..))
import PureScript.Backend.Optimizer.Semantics (NeutralExpr(..))
import PureScript.Backend.Optimizer.Syntax (BackendOperator(..), BackendOperator2(..), BackendSyntax(..), Pair(..))
import PureScript.Backend.Optimizer.Syntax as Syn
import Purust.CodeGen.TypeRepr.ExprUtils (directCallName, exprChildren, exprMentionsVar, extractDirectAbsParams, extractFoldStep2, extractFusedUnconsBranch, freeVariables, isEffectNode, localVarName, stripCodegenWrappers)
import Purust.CodeGen.TypeRepr.InlineCtorBranch (inlineCtorBranchLet)
import Purust.CodeGen.TypeRepr.InlineJoin (inlineJoinThunk, inlineLeadingJoins)
import Purust.CodeGen.TypeRepr.InlinePartialApp (inlinePartialAppLet)
import Purust.CodeGen.TypeRepr.Matchers (arrayIntrinsicCall)
import Purust.CodeGen.TypeRepr.Names (localIdentOfPure, sanitizeIdentPure)
import Purust.CodeGen.Types (ArrayIntrinsic(..))
import Purust.MapIntrinsics (KeyOrd(..), MapCall(..))
import Purust.MapIntrinsics as MapIntrinsics

-- | Check whether a `String` variable `targetVar` is used exclusively in
-- | read-only `&str` positions (string intrinsics, `OpStringOrd`, calls to
-- | `&str`-borrowing functions, or a local recursive worker's `&str` param).
strVarIsBorrowSafe
  :: String
  -> Map.Map String ExprType
  -> Map.Map String (Set.Set Int)
  -> Maybe { name :: String, arity :: Int, safeIdx :: Int }
  -> String
  -> NeutralExpr
  -> Boolean
strVarIsBorrowSafe currentMod aritiesMap strFns mbSelf targetVar = go targetVar
  where

  matchStrStreamArr e = case stripCodegenWrappers e of
    NeutralExpr (App pFn pArgs) -> case directCallName currentMod pFn, NonEmptyArray.toArray pArgs of
      Just "Data_String_CodePoints_toCodePointArray", [ s ] -> Just s
      Just "Data_String_CodePoints__toCodePointArray", [ _, _, s ] -> Just s
      Just "Data_String_CodeUnits_toCharArray", [ s ] -> Just s
      _, _ -> Nothing
    NeutralExpr (UncurriedApp pFn pArgs) -> case directCallName currentMod pFn, pArgs of
      Just "Data_String_CodePoints_toCodePointArray", [ s ] -> Just s
      Just "Data_String_CodePoints__toCodePointArray", [ _, _, s ] -> Just s
      Just "Data_String_CodeUnits_toCharArray", [ s ] -> Just s
      _, _ -> Nothing
    _ -> Nothing

  matchMapToCharArr e =
    let check mFn mArgs = case directCallName currentMod mFn, mArgs of
          Just "Data_Functor_arrayMap", [ fArg, toCharE ] ->
            case stripCodegenWrappers toCharE of
              NeutralExpr (App tFn tArgs) | directCallName currentMod tFn == Just "Data_String_CodeUnits_toCharArray", [ sArg ] <- NonEmptyArray.toArray tArgs -> Just { fArg, sArg }
              NeutralExpr (UncurriedApp tFn tArgs) | directCallName currentMod tFn == Just "Data_String_CodeUnits_toCharArray", [ sArg ] <- tArgs -> Just { fArg, sArg }
              _ -> Nothing
          _, _ -> Nothing
    in case stripCodegenWrappers e of
      NeutralExpr (App mFn mArgs) -> check mFn (NonEmptyArray.toArray mArgs)
      NeutralExpr (UncurriedApp mFn mArgs) -> check mFn mArgs
      _ -> Nothing

  isDropSubslice v e =
    localVarName e == Just v || case stripCodegenWrappers e of
      NeutralExpr (App dFn dArgs)
        | (directCallName currentMod dFn == Just "Data_String_CodeUnits_drop"
            || directCallName currentMod dFn == Just "Data_String_CodeUnits_take")
        , [ nE, baseE ] <- NonEmptyArray.toArray dArgs ->
            go v nE && isDropSubslice v baseE
      NeutralExpr (UncurriedApp dFn dArgs)
        | (directCallName currentMod dFn == Just "Data_String_CodeUnits_drop"
            || directCallName currentMod dFn == Just "Data_String_CodeUnits_take")
        , [ nE, baseE ] <- dArgs ->
            go v nE && isDropSubslice v baseE
      _ -> false

  go v e = goMode false v e
  goMode isSubslice v e@(NeutralExpr syn) = if isEffectNode e then not (exprMentionsVar v e) else case syn of
        Typed _ inner -> goMode isSubslice v inner
        Syn.TypeApp inner _ -> goMode isSubslice v inner
        Local mbId lvl -> localIdentOfPure mbId lvl /= v
        Var _ -> true
        Fail _ -> true
        PrimUndefined -> true
        Lit (LitArray xs) -> Array.all (goMode isSubslice v) xs
        Lit (LitRecord ps) -> Array.all (\(Prop _ pv) -> goMode isSubslice v pv) ps
        Lit _ -> true
        CtorSaturated _ _ _ _ fs -> Array.all (\(Tuple _ fv) -> goMode isSubslice v fv) fs
        Accessor base _ -> goMode isSubslice v base
        PrimOp (Op1 _ a) -> goMode isSubslice v a
        PrimOp (Op2 (OpStringOrd _) a b) ->
          (isDropSubslice v a || goMode isSubslice v a) && (isDropSubslice v b || goMode isSubslice v b)
        PrimOp (Op2 OpStringAppend a b) ->
          ((isSubslice && localVarName a == Just v) || goMode isSubslice v a) && (localVarName b == Just v || goMode isSubslice v b)
        PrimOp (Op2 _ a b) -> goMode isSubslice v a && goMode isSubslice v b
        App fn args ->
          let argsArr = NonEmptyArray.toArray args
              checkSelf = case mbSelf of
                Just s | localVarName fn == Just s.name && Array.length argsArr == s.arity ->
                  Array.all (\(Tuple i a) -> if i == s.safeIdx && isDropSubslice v a then true else goMode isSubslice v a) (Array.mapWithIndex Tuple argsArr)
                _ -> false
          in if checkSelf then true
             else case MapIntrinsics.matchMapIntrinsicCall currentMod Map.empty true true fn argsArr of
               Just (MapMember { keyKind: Just OrdString, key, map: mp }) ->
                 (localVarName key == Just v || goMode isSubslice v key) && goMode isSubslice v mp
               Just (MapLookup { keyKind: Just OrdString, key, map: mp }) ->
                 (localVarName key == Just v || goMode isSubslice v key) && goMode isSubslice v mp
               Just (MapInsert { keyKind: Just OrdString, key, val: vl, map: mp }) ->
                 (localVarName key == Just v || goMode isSubslice v key) && goMode isSubslice v vl && goMode isSubslice v mp
               Just (MapDelete { keyKind: Just OrdString, key, map: mp }) ->
                 (localVarName key == Just v || goMode isSubslice v key) && goMode isSubslice v mp
               Just (MapAlter { keyKind: Just OrdString, alterFn, key, map: mp }) ->
                 goMode isSubslice v alterFn && (localVarName key == Just v || goMode isSubslice v key) && goMode isSubslice v mp
               Just (MapInsertWith { keyKind: Just OrdString, combine, key, val: vl, map: mp }) ->
                 goMode isSubslice v combine && (localVarName key == Just v || goMode isSubslice v key) && goMode isSubslice v vl && goMode isSubslice v mp
               _ -> case arrayIntrinsicCall currentMod false fn argsArr of
                 Just (MapArray { fn: fE, arr: arE }) ->
                   goMode isSubslice v arE && fromMaybe false (map (\(Tuple ps b) -> Array.elem v ps || goMode isSubslice v b) (extractDirectAbsParams 1 fE))
                 Just (FilterArray { pred: fE, arr: arE }) ->
                   goMode isSubslice v arE && fromMaybe false (map (\(Tuple ps b) -> Array.elem v ps || goMode isSubslice v b) (extractDirectAbsParams 1 fE))
                 Just (MapMaybeArray { fn: fE, arr: arE }) ->
                   goMode isSubslice v arE && fromMaybe false (map (\(Tuple ps b) -> Array.elem v ps || goMode isSubslice v b) (extractDirectAbsParams 1 fE))
                 Just (ArrayBindArray { fn: fE, arr: arE }) ->
                   goMode isSubslice v arE && fromMaybe false (map (\(Tuple ps b) -> Array.elem v ps || goMode isSubslice v b) (extractDirectAbsParams 1 fE))
                 Just (JoinWithMapArray { sep: sE, fn: fE, arr: arE }) ->
                   let sepOk = localVarName sE == Just v || goMode isSubslice v sE
                       fnOk = case extractDirectAbsParams 1 fE of
                         Just (Tuple ps b) -> Array.elem v ps || goMode isSubslice v b
                         Nothing -> goMode isSubslice v fE
                   in sepOk && goMode isSubslice v arE && fnOk
                 Just (FoldArray { isRight: false, fn: fE, init: iE, arr: arE }) ->
                   let arrOk = case matchStrStreamArr arE of
                         Just sE -> localVarName sE == Just v || goMode isSubslice v sE
                         Nothing -> goMode isSubslice v arE
                       fnOk = case extractFoldStep2 fE of
                         Just (Tuple ps b) -> Array.elem v ps || goMode isSubslice v b
                         Nothing -> goMode isSubslice v fE
                   in arrOk && goMode isSubslice v iE && fnOk
                 _ -> case directCallName currentMod fn, argsArr of
                   Just "Data_String_Common_split", [ patE, sE ] ->
                     (localVarName patE == Just v || goMode isSubslice v patE) && (localVarName sE == Just v || goMode isSubslice v sE)
                   Just "Data_String_CodeUnits_charAt", [ idxE, sE ] ->
                     goMode isSubslice v idxE && (localVarName sE == Just v || goMode isSubslice v sE)
                   Just "Data_String_CodeUnits_indexOf", [ patE, sE ] ->
                     (localVarName patE == Just v || goMode isSubslice v patE) && (localVarName sE == Just v || goMode isSubslice v sE)
                   Just "Data_String_CodeUnits_indexOf_prime", [ patE, startE, sE ] ->
                     (localVarName patE == Just v || goMode isSubslice v patE) && goMode isSubslice v startE && (localVarName sE == Just v || goMode isSubslice v sE)
                   Just "Data_String_CodeUnits_lastIndexOf", [ patE, sE ] ->
                     (localVarName patE == Just v || goMode isSubslice v patE) && (localVarName sE == Just v || goMode isSubslice v sE)
                   Just "Data_String_CodeUnits_lastIndexOf_prime", [ patE, startE, sE ] ->
                     (localVarName patE == Just v || goMode isSubslice v patE) && goMode isSubslice v startE && (localVarName sE == Just v || goMode isSubslice v sE)
                   Just "Data_String_CodeUnits_length", [ sE ] ->
                     localVarName sE == Just v || goMode isSubslice v sE
                   Just "Data_String_CodeUnits_countPrefix", [ predE, sE ] ->
                     goMode isSubslice v predE && (localVarName sE == Just v || goMode isSubslice v sE)
                   Just "Data_String_CodeUnits_slice", [ bE, eE, sE ] ->
                     goMode isSubslice v bE && goMode isSubslice v eE && (localVarName sE == Just v || goMode isSubslice v sE)
                   Just "Data_String_CodePoints_toCodePointArray", [ sE ] ->
                     localVarName sE == Just v || goMode isSubslice v sE
                   Just "Data_String_CodePoints__toCodePointArray", [ _, _, sE ] ->
                     localVarName sE == Just v || goMode isSubslice v sE
                   Just "Data_Int_fromString", [ sE ] ->
                     localVarName sE == Just v || goMode isSubslice v sE
                   Just "Data_Int_fromStringAsImpl", [ jE, nE, rE, sE ] ->
                     goMode isSubslice v jE && goMode isSubslice v nE && goMode isSubslice v rE && (localVarName sE == Just v || goMode isSubslice v sE)
                   Just "Data_Number_fromStringImpl", [ sE, finE, jE, nE ] ->
                     (localVarName sE == Just v || goMode isSubslice v sE) && goMode isSubslice v finE && goMode isSubslice v jE && goMode isSubslice v nE
                   Just "Data_String_Regex_test", [ rE, sE ] ->
                     goMode isSubslice v rE && (localVarName sE == Just v || goMode isSubslice v sE)
                   Just "Data_String_Regex_match", [ rE, sE ] ->
                     goMode isSubslice v rE && (localVarName sE == Just v || goMode isSubslice v sE)
                   Just "Data_String_Regex_replace", [ rE, repE, sE ] ->
                     goMode isSubslice v rE && (localVarName repE == Just v || goMode isSubslice v repE) && (localVarName sE == Just v || goMode isSubslice v sE)
                   Just "Data_String_Regex_replace_prime", [ rE, cbE, sE ] ->
                     goMode isSubslice v rE && goMode isSubslice v cbE && (localVarName sE == Just v || goMode isSubslice v sE)
                   Just "Foreign_Object_lookup", [ kE, oE ] ->
                     (localVarName kE == Just v || goMode isSubslice v kE) && goMode isSubslice v oE
                   Just "Data_String_CodeUnits_fromCharArray", [ mapArg ]
                     | Just { fArg, sArg } <- matchMapToCharArr mapArg ->
                         goMode isSubslice v fArg && (localVarName sArg == Just v || goMode isSubslice v sArg)
                   Just fNm, _ | Just sIdxs <- Map.lookup fNm strFns ->
                     Array.all (\(Tuple i a) -> if Set.member i sIdxs && isDropSubslice v a then true else goMode isSubslice v a) (Array.mapWithIndex Tuple argsArr)
                   _, _ -> goMode isSubslice v fn && Array.all (goMode isSubslice v) argsArr
        UncurriedApp fn argsArr ->
          case MapIntrinsics.matchMapIntrinsicCall currentMod Map.empty true true fn argsArr of
            Just (MapMember { keyKind: Just OrdString, key, map: mp }) ->
              (localVarName key == Just v || goMode isSubslice v key) && goMode isSubslice v mp
            Just (MapLookup { keyKind: Just OrdString, key, map: mp }) ->
              (localVarName key == Just v || goMode isSubslice v key) && goMode isSubslice v mp
            Just (MapInsert { keyKind: Just OrdString, key, val: vl, map: mp }) ->
              (localVarName key == Just v || goMode isSubslice v key) && goMode isSubslice v vl && goMode isSubslice v mp
            Just (MapDelete { keyKind: Just OrdString, key, map: mp }) ->
              (localVarName key == Just v || goMode isSubslice v key) && goMode isSubslice v mp
            Just (MapAlter { keyKind: Just OrdString, alterFn, key, map: mp }) ->
              goMode isSubslice v alterFn && (localVarName key == Just v || goMode isSubslice v key) && goMode isSubslice v mp
            Just (MapInsertWith { keyKind: Just OrdString, combine, key, val: vl, map: mp }) ->
              goMode isSubslice v combine && (localVarName key == Just v || goMode isSubslice v key) && goMode isSubslice v vl && goMode isSubslice v mp
            _ -> case directCallName currentMod fn, argsArr of
              Just "Data_String_Common_split", [ patE, sE ] ->
                (localVarName patE == Just v || goMode isSubslice v patE) && (localVarName sE == Just v || goMode isSubslice v sE)
              Just "Data_String_CodeUnits__charAt", [ _, _, idxE, sE ] ->
                goMode isSubslice v idxE && (localVarName sE == Just v || goMode isSubslice v sE)
              Just "Data_String_CodeUnits__indexOf", [ _, _, patE, sE ] ->
                (localVarName patE == Just v || goMode isSubslice v patE) && (localVarName sE == Just v || goMode isSubslice v sE)
              Just "Data_String_CodeUnits__indexOfStartingAt", [ _, _, patE, startE, sE ] ->
                (localVarName patE == Just v || goMode isSubslice v patE) && goMode isSubslice v startE && (localVarName sE == Just v || goMode isSubslice v sE)
              Just "Data_String_CodeUnits__lastIndexOf", [ _, _, patE, sE ] ->
                (localVarName patE == Just v || goMode isSubslice v patE) && (localVarName sE == Just v || goMode isSubslice v sE)
              Just "Data_String_CodeUnits__lastIndexOfStartingAt", [ _, _, patE, startE, sE ] ->
                (localVarName patE == Just v || goMode isSubslice v patE) && goMode isSubslice v startE && (localVarName sE == Just v || goMode isSubslice v sE)
              Just "Data_String_CodeUnits_length", [ sE ] ->
                localVarName sE == Just v || goMode isSubslice v sE
              Just "Data_String_CodeUnits_slice", [ bE, eE, sE ] ->
                goMode isSubslice v bE && goMode isSubslice v eE && (localVarName sE == Just v || goMode isSubslice v sE)
              Just "Data_String_CodePoints_toCodePointArray", [ sE ] ->
                localVarName sE == Just v || goMode isSubslice v sE
              Just "Data_String_CodePoints__toCodePointArray", [ _, _, sE ] ->
                localVarName sE == Just v || goMode isSubslice v sE
              Just "Data_Int_fromStringAsImpl", [ jE, nE, rE, sE ] ->
                goMode isSubslice v jE && goMode isSubslice v nE && goMode isSubslice v rE && (localVarName sE == Just v || goMode isSubslice v sE)
              Just "Data_Number_fromStringImpl", [ sE, finE, jE, nE ] ->
                (localVarName sE == Just v || goMode isSubslice v sE) && goMode isSubslice v finE && goMode isSubslice v jE && goMode isSubslice v nE
              Just "Foreign_Object__lookup", [ nE, jE, kE, oE ] ->
                goMode isSubslice v nE && goMode isSubslice v jE && (localVarName kE == Just v || goMode isSubslice v kE) && goMode isSubslice v oE
              _, _ -> goMode isSubslice v fn && Array.all (goMode isSubslice v) argsArr
        Let mbId lvl val b ->
          let lNm = localIdentOfPure mbId lvl
              isUnconsOfV = case stripCodegenWrappers val of
                NeutralExpr (App uFn uArgs)
                  | directCallName currentMod uFn == Just "Data_String_CodeUnits_uncons"
                  , [ sE ] <- NonEmptyArray.toArray uArgs
                  , localVarName sE == Just v -> true
                _ -> false
              mbCuSliceOfV = case stripCodegenWrappers val of
                NeutralExpr (App cFn cArgs)
                  | (directCallName currentMod cFn == Just "Data_String_CodeUnits_take" || directCallName currentMod cFn == Just "Data_String_CodeUnits_drop")
                  , [ nE, sE ] <- NonEmptyArray.toArray cArgs
                  , localVarName sE == Just v -> Just nE
                NeutralExpr (UncurriedApp cFn cArgs)
                  | (directCallName currentMod cFn == Just "Data_String_CodeUnits_take" || directCallName currentMod cFn == Just "Data_String_CodeUnits_drop")
                  , [ nE, sE ] <- cArgs
                  , localVarName sE == Just v -> Just nE
                _ -> Nothing
          in case inlineJoinThunk lNm val b of
            Just inlined -> goMode isSubslice v inlined
            Nothing -> case inlinePartialAppLet currentMod aritiesMap Map.empty lNm val b of
              Just inlined -> goMode isSubslice v inlined
              Nothing -> case inlineCtorBranchLet lNm mbId lvl val b of
                Just inlined -> goMode isSubslice v inlined
                Nothing ->
                  if isUnconsOfV then
                    let hv = "__purust_uc_h_" <> lNm
                        tv = "__purust_uc_t_" <> lNm
                    in case extractFusedUnconsBranch lNm hv tv b of
                      Just br ->
                        (lNm == v || (goMode isSubslice v br.nothingArm && goMode isSubslice v br.justArm)) && goMode isSubslice tv br.justArm
                      Nothing -> false
                  else case mbCuSliceOfV of
                    Just nE ->
                      goMode isSubslice v nE && (lNm == v || goMode isSubslice v b) && goMode true lNm b
                    Nothing ->
                      if localVarName val == Just v then
                        (lNm == v || goMode isSubslice v b) && goMode isSubslice lNm b
                      else
                        goMode isSubslice v val && (lNm == v || goMode isSubslice v b)
        Branch pairs def ->
          Array.all (\(Pair c b) -> goMode isSubslice v c && goMode isSubslice v b) (NonEmptyArray.toArray pairs) && goMode isSubslice v def
        LetRec _ bs bRaw ->
          let b = inlineLeadingJoins bRaw
          in case NonEmptyArray.toArray bs of
            [ Tuple (Ident wRaw) wVal ] ->
              let wSan = sanitizeIdentPure wRaw
              in if wSan == v then true
                 else
                   let hasLeadAbs x = case stripCodegenWrappers x of
                         NeutralExpr (Abs _ _) -> true
                         NeutralExpr (Let _ _ _ lb) -> hasLeadAbs lb
                         _ -> false
                       peelAll acc lets x = case stripCodegenWrappers x of
                         NeutralExpr (Abs ps inner) -> peelAll (acc <> map (\(Tuple m l) -> localIdentOfPure m l) (NonEmptyArray.toArray ps)) lets inner
                         NeutralExpr (Let m l lv lb) | hasLeadAbs lb -> peelAll acc (Array.snoc lets { mbId: m, lvl: l, val: lv }) lb
                         other -> { params: acc, body: Array.foldr (\lt a -> NeutralExpr (Let lt.mbId lt.lvl lt.val a)) other lets }
                       { params: wParams, body: wBodyRaw } = peelAll [] [] wVal
                       wBody = inlineLeadingJoins wBodyRaw
                       wArity = Array.length wParams
                       recvIdxs = Array.nub (collectPassedIdx wSan wArity (Set.singleton v) b)
                   in if Array.null recvIdxs then
                        go v wBody && go v b
                      else case recvIdxs of
                        [ idx ] -> case Array.index wParams idx of
                          Just wp | wp /= "_" && wp /= v ->
                            strVarIsBorrowSafe currentMod aritiesMap strFns (Just { name: wSan, arity: wArity, safeIdx: idx }) wp wBody
                              && selfStrArgsOutliveLoop currentMod aritiesMap wSan wArity idx (Set.fromFoldable [ wp, v ]) wBody
                              && strVarIsBorrowSafe currentMod aritiesMap strFns (Just { name: wSan, arity: wArity, safeIdx: idx }) v wBody
                              && strVarIsBorrowSafe currentMod aritiesMap strFns (Just { name: wSan, arity: wArity, safeIdx: idx }) v b
                          _ -> false
                        _ -> false
            _ -> not (exprMentionsVar v e)
        _ -> not (exprMentionsVar v e)

  collectPassedIdx wName wArity = goFind
    where
    goFind aliases e@(NeutralExpr syn)
      | Set.isEmpty (Set.intersection aliases (freeVariables e)) = []
      | otherwise = case syn of
          Typed _ inner -> goFind aliases inner
          Syn.TypeApp inner _ -> goFind aliases inner
          App fn args
            | localVarName fn == Just wName && NonEmptyArray.length args == wArity ->
                Array.mapMaybe (\(Tuple i a) -> case localVarName a of
                  Just nm | Set.member nm aliases -> Just i
                  _ -> Nothing) (Array.mapWithIndex Tuple (NonEmptyArray.toArray args))
          Let mbId lvl val b ->
            let lNm = localIdentOfPure mbId lvl
                nextAliases = case localVarName val of
                  Just nm | Set.member nm aliases -> Set.insert lNm aliases
                  _ -> Set.delete lNm aliases
            in goFind aliases val <> goFind nextAliases b
          Branch pairs def ->
            Array.concatMap (\(Pair c b) -> goFind aliases c <> goFind aliases b) (NonEmptyArray.toArray pairs) <> goFind aliases def
          _ -> Array.concatMap (goFind aliases) (exprChildren e)

-- | Verify that every recursive self-call to `wName` passes a `'__ps`-lived
-- | expression (an existing `'__ps` borrowed string, a `take`/`drop`/`uncons`
-- | subslice of one, or a `'static` string literal) at parameter `safeIdx`.
-- | Prevents reassigning a `&'__ps str` TCO loop variable to a loop-local string.
selfStrArgsOutliveLoop
  :: String
  -> Map.Map String ExprType
  -> String
  -> Int
  -> Int
  -> Set.Set String
  -> NeutralExpr
  -> Boolean
selfStrArgsOutliveLoop currentMod aritiesMap wName wArity safeIdx = go
  where
  isLifetimeExpr liveVars e = case stripCodegenWrappers e of
    NeutralExpr (Lit (LitString _)) -> true
    NeutralExpr (Local mbId lvl) -> Set.member (localIdentOfPure mbId lvl) liveVars
    NeutralExpr (App dFn dArgs)
      | (directCallName currentMod dFn == Just "Data_String_CodeUnits_drop"
          || directCallName currentMod dFn == Just "Data_String_CodeUnits_take")
      , [ _, baseE ] <- NonEmptyArray.toArray dArgs ->
          isLifetimeExpr liveVars baseE
    NeutralExpr (UncurriedApp dFn dArgs)
      | (directCallName currentMod dFn == Just "Data_String_CodeUnits_drop"
          || directCallName currentMod dFn == Just "Data_String_CodeUnits_take")
      , [ _, baseE ] <- dArgs ->
          isLifetimeExpr liveVars baseE
    _ -> false

  checkCall liveVars fn argsArr =
    let selfOk =
          if localVarName fn == Just wName && Array.length argsArr == wArity then
            case Array.index argsArr safeIdx of
              Just a -> isLifetimeExpr liveVars a
              Nothing -> false
          else true
    in selfOk && go liveVars fn && Array.all (go liveVars) argsArr

  go liveVars e@(NeutralExpr syn) = case syn of
    Typed _ inner -> go liveVars inner
    Syn.TypeApp inner _ -> go liveVars inner
    App fn args -> checkCall liveVars fn (NonEmptyArray.toArray args)
    UncurriedApp fn args -> checkCall liveVars fn args
    Let mbId lvl val b ->
      let lNm = localIdentOfPure mbId lvl
      in case inlineJoinThunk lNm val b of
        Just inlined -> go liveVars inlined
        Nothing -> case inlinePartialAppLet currentMod aritiesMap Map.empty lNm val b of
          Just inlined -> go liveVars inlined
          Nothing -> case inlineCtorBranchLet lNm mbId lvl val b of
            Just inlined -> go liveVars inlined
            Nothing ->
              let isUnconsOfLive = case stripCodegenWrappers val of
                    NeutralExpr (App uFn uArgs)
                      | directCallName currentMod uFn == Just "Data_String_CodeUnits_uncons"
                      , [ sE ] <- NonEmptyArray.toArray uArgs ->
                          isLifetimeExpr liveVars sE
                    _ -> false
              in if isUnconsOfLive then
                   let hv = "__purust_uc_h_" <> lNm
                       tv = "__purust_uc_t_" <> lNm
                   in case extractFusedUnconsBranch lNm hv tv b of
                     Just br ->
                       let baseLive = Set.delete lNm liveVars
                       in go liveVars val && go baseLive br.nothingArm && go (Set.insert tv baseLive) br.justArm
                     Nothing -> go liveVars val && go (Set.delete lNm liveVars) b
                 else
                   let nextLive =
                         if isLifetimeExpr liveVars val then Set.insert lNm liveVars
                         else Set.delete lNm liveVars
                   in go liveVars val && go nextLive b
    EffectBind mbId lvl val b ->
      go liveVars val && go (Set.delete (localIdentOfPure mbId lvl) liveVars) b
    Abs ps b ->
      let shadowed = Set.fromFoldable (map (\(Tuple m l) -> localIdentOfPure m l) (NonEmptyArray.toArray ps))
      in go (Set.difference liveVars shadowed) b
    UncurriedAbs ps b ->
      let shadowed = Set.fromFoldable (map (\(Tuple m l) -> localIdentOfPure m l) ps)
      in go (Set.difference liveVars shadowed) b
    UncurriedEffectAbs ps b ->
      let shadowed = Set.fromFoldable (map (\(Tuple m l) -> localIdentOfPure m l) ps)
      in go (Set.difference liveVars shadowed) b
    LetRec _ bs b ->
      let shadowed = Set.fromFoldable (map (\(Tuple (Ident n) _) -> sanitizeIdentPure n) (NonEmptyArray.toArray bs))
          nextLive = Set.difference liveVars shadowed
      in Array.all (\(Tuple _ v) -> go nextLive v) (NonEmptyArray.toArray bs) && go nextLive b
    _ -> Array.all (go liveVars) (exprChildren e)
