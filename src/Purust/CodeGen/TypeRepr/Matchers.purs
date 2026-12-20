-- | Recognizers for Ordering/Eq/Sort dictionaries, Map values folds, and Data.Array intrinsics.
module Purust.CodeGen.TypeRepr.Matchers
  ( classifyOrderingTag
  , classifySortOrdDict
  , classifySortCompareFn
  , extractSortByKeyFn
  , classifyEqElemDict
  , classifyEqElemFn
  , isMapValuesFoldrExpr
  , arrayIntrinsicCall
  , arrayIntrinsicCallWithArities
  ) where

import Prelude
import Control.Alternative (guard)
import Data.Array as Array
import Data.Array.NonEmpty as NonEmptyArray
import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe, isJust)
import Data.Newtype (unwrap)
import Data.Set as Set
import Data.Tuple (Tuple(..))
import PureScript.Backend.Optimizer.CoreFn (ExprType(..), Ident(..), Literal(..), ModuleName(..), ProperName(..), Qualified(..))
import PureScript.Backend.Optimizer.Semantics (NeutralExpr(..))
import PureScript.Backend.Optimizer.Syntax (BackendAccessor(..), BackendOperator(..), BackendOperator1(..), BackendSyntax(..), Level(..), Pair(..))
import PureScript.Backend.Optimizer.Syntax as Syn
import Purust.CodeGen.TypeRepr.ExprUtils (directCallName, extractDirectAbsParams, extractFoldStep2, freeVariables, localVarName, stripCodegenWrappers)
import Purust.CodeGen.TypeRepr.Names (sanitizeIdentPure)
import Purust.CodeGen.TypeRepr.Render (extractAllArgTypes, unwrapType)
import Purust.CodeGen.Types (ArrayIntrinsic(..), ArrayMonadKind(..), EqElemKind(..), SortOrdKind(..))
import Purust.ListIntrinsics (classifyBoolFoldMapMonoid)

classifyOrderingTag :: NeutralExpr -> Maybe String
classifyOrderingTag expr = case stripCodegenWrappers expr of
  NeutralExpr (CtorSaturated _ _ (ProperName "Ordering") (Ident tag) []) -> Just tag
  NeutralExpr (Var (Qualified (Just (ModuleName "Data.Ordering")) (Ident tag)))
    | tag == "LT" || tag == "EQ" || tag == "GT" -> Just tag
  _ -> Nothing

classifySortOrdDict :: String -> NeutralExpr -> Maybe SortOrdKind
classifySortOrdDict currentMod dict = case directCallName currentMod dict of
  Just "Data_Ord_ordInt" -> Just SortIntAsc
  Just "Data_Ord_ordString" -> Just SortStrAsc
  Just "Data_Ord_ordNumber" -> Just SortNumAsc
  _ -> Nothing

classifySortCompareFn :: String -> NeutralExpr -> Maybe SortOrdKind
classifySortCompareFn currentMod fn = case stripCodegenWrappers fn of
  NeutralExpr (Accessor dict (GetProp "compare")) -> classifySortOrdDict currentMod dict
  NeutralExpr (App f args) -> case directCallName currentMod f, NonEmptyArray.toArray args of
    Just "Data_Ord_ordIntImpl", [ lt, eq, gt ] -> case classifyOrderingTag lt, classifyOrderingTag eq, classifyOrderingTag gt of
      Just "LT", Just "EQ", Just "GT" -> Just SortIntAsc
      Just "GT", Just "EQ", Just "LT" -> Just SortIntDesc
      _, _, _ -> Nothing
    Just "Data_Ord_ordStringImpl", [ lt, eq, gt ] -> case classifyOrderingTag lt, classifyOrderingTag eq, classifyOrderingTag gt of
      Just "LT", Just "EQ", Just "GT" -> Just SortStrAsc
      _, _, _ -> Nothing
    Just "Data_Ord_ordNumberImpl", [ lt, eq, gt ] -> case classifyOrderingTag lt, classifyOrderingTag eq, classifyOrderingTag gt of
      Just "LT", Just "EQ", Just "GT" -> Just SortNumAsc
      _, _, _ -> Nothing
    _, _ -> Nothing
  _ -> Nothing

extractSortByKeyFn
  :: String
  -> NeutralExpr
  -> Maybe { ordKind :: SortOrdKind, keyFn :: Maybe NeutralExpr }
extractSortByKeyFn currentMod cmp =
  let
    binderName (Tuple mbId lvl) = case mbId of
      Just (Ident s) -> sanitizeIdentPure s
      Nothing -> "lvl_" <> show (unwrap lvl)
    extractAbs2 e = case stripCodegenWrappers e of
      NeutralExpr (Abs bs body) -> case NonEmptyArray.toArray bs of
        [ b0, b1 ] -> Just { b0, b1, body }
        [ b0 ] -> case stripCodegenWrappers body of
          NeutralExpr (Abs bs2 body2) -> case NonEmptyArray.toArray bs2 of
            [ b1 ] -> Just { b0, b1, body: body2 }
            _ -> Nothing
          _ -> Nothing
        _ -> Nothing
      NeutralExpr (UncurriedAbs bs body) -> case bs of
        [ b0, b1 ] -> Just { b0, b1, body }
        _ -> Nothing
      _ -> Nothing
    extractCmpArgTy (NeutralExpr (Typed t inner)) = case unwrapType t of
      Func ts _ | Just t0 <- Array.index ts 0, unwrapType t0 /= Any -> Just t0
      _ -> extractCmpArgTy inner
    extractCmpArgTy (NeutralExpr (Syn.TypeApp inner _)) = extractCmpArgTy inner
    extractCmpArgTy _ = Nothing
    matchOrdApp body = case stripCodegenWrappers body of
      NeutralExpr (App f args) -> case NonEmptyArray.toArray args of
        [ a, b ] | Just ok <- classifySortCompareFn currentMod f -> Just { ok, a, b }
        [ ordDict, a, b ]
          | directCallName currentMod f == Just "Data_Ord_compare"
          , Just ok <- classifySortOrdDict currentMod ordDict -> Just { ok, a, b }
        [ lt, eq, gt, a, b ]
          | Just ok <- classifySortCompareFn currentMod (NeutralExpr (App f (NonEmptyArray.cons' lt [ eq, gt ]))) ->
              Just { ok, a, b }
        _ -> Nothing
      NeutralExpr (UncurriedApp f args) -> case args of
        [ a, b ] | Just ok <- classifySortCompareFn currentMod f -> Just { ok, a, b }
        [ ordDict, a, b ]
          | directCallName currentMod f == Just "Data_Ord_compare"
          , Just ok <- classifySortOrdDict currentMod ordDict -> Just { ok, a, b }
        [ lt, eq, gt, a, b ]
          | Just ok <- classifySortCompareFn currentMod (NeutralExpr (App f (NonEmptyArray.cons' lt [ eq, gt ]))) ->
              Just { ok, a, b }
        _ -> Nothing
      _ -> Nothing
    isPureKeyProj e = case stripCodegenWrappers e of
      NeutralExpr (Local _ _) -> true
      NeutralExpr (Lit (LitInt _)) -> true
      NeutralExpr (Lit (LitNumber _)) -> true
      NeutralExpr (Lit (LitBoolean _)) -> true
      NeutralExpr (Lit (LitChar _)) -> true
      NeutralExpr (Lit (LitString _)) -> true
      NeutralExpr (Accessor base (GetProp _)) -> isPureKeyProj base
      NeutralExpr (Accessor base (GetCtorField _ _ _ _ _ _)) -> isPureKeyProj base
      NeutralExpr (PrimOp (Op1 _ a)) -> isPureKeyProj a
      NeutralExpr (PrimOp (Op2 _ a b)) -> isPureKeyProj a && isPureKeyProj b
      NeutralExpr (App f as) ->
        case directCallName currentMod f of
          Just "Data_Array_length" -> Array.all isPureKeyProj (NonEmptyArray.toArray as)
          Just "Data_String_CodeUnits_length" -> Array.all isPureKeyProj (NonEmptyArray.toArray as)
          Just "Data_Int_toNumber" -> Array.all isPureKeyProj (NonEmptyArray.toArray as)
          Just "Data_Char_toCharCode" -> Array.all isPureKeyProj (NonEmptyArray.toArray as)
          _ -> false
      _ -> false
    alphaEqSwap pA pB eA eB = case stripCodegenWrappers eA, stripCodegenWrappers eB of
      NeutralExpr (Local idA lvlA), NeutralExpr (Local idB lvlB) ->
        let nA = binderName (Tuple idA lvlA)
            nB = binderName (Tuple idB lvlB)
        in if nA == pA then nB == pB else nA /= pB && nA == nB
      NeutralExpr (Lit (LitInt x)), NeutralExpr (Lit (LitInt y)) -> x == y
      NeutralExpr (Lit (LitNumber x)), NeutralExpr (Lit (LitNumber y)) -> x == y
      NeutralExpr (Lit (LitBoolean x)), NeutralExpr (Lit (LitBoolean y)) -> x == y
      NeutralExpr (Lit (LitChar x)), NeutralExpr (Lit (LitChar y)) -> x == y
      NeutralExpr (Lit (LitString x)), NeutralExpr (Lit (LitString y)) -> x == y
      NeutralExpr (Accessor bA (GetProp kA)), NeutralExpr (Accessor bB (GetProp kB)) ->
        kA == kB && alphaEqSwap pA pB bA bB
      NeutralExpr (Accessor bA (GetCtorField _ _ (ProperName tA) (Ident cA) _ iA)), NeutralExpr (Accessor bB (GetCtorField _ _ (ProperName tB) (Ident cB) _ iB)) ->
        tA == tB && cA == cB && iA == iB && alphaEqSwap pA pB bA bB
      NeutralExpr (PrimOp (Op1 opA xA)), NeutralExpr (PrimOp (Op1 opB xB)) ->
        opA == opB && alphaEqSwap pA pB xA xB
      NeutralExpr (PrimOp (Op2 opA xA yA)), NeutralExpr (PrimOp (Op2 opB xB yB)) ->
        opA == opB && alphaEqSwap pA pB xA xB && alphaEqSwap pA pB yA yB
      NeutralExpr (App fA asA), NeutralExpr (App fB asB) ->
        directCallName currentMod fA == directCallName currentMod fB
          && NonEmptyArray.length asA == NonEmptyArray.length asB
          && Array.all (\(Tuple x y) -> alphaEqSwap pA pB x y) (Array.zip (NonEmptyArray.toArray asA) (NonEmptyArray.toArray asB))
      _, _ -> false
    mkTypedKeyFn binder expr =
      let rawFn = NeutralExpr (Abs (NonEmptyArray.singleton binder) expr)
      in case extractCmpArgTy cmp of
        Just t0 -> NeutralExpr (Typed (Func [ t0 ] Any) rawFn)
        Nothing -> rawFn
  in do
    { b0, b1, body } <- extractAbs2 cmp
    let p0 = binderName b0
        p1 = binderName b1
    guard (p0 /= "_" && p1 /= "_" && p0 /= p1)
    { ok, a, b } <- matchOrdApp body
    if not (Set.member p1 (freeVariables a)) && isPureKeyProj a && alphaEqSwap p0 p1 a b then
      if localVarName a == Just p0 then Just { ordKind: ok, keyFn: Nothing }
      else Just { ordKind: ok, keyFn: Just (mkTypedKeyFn b0 a) }
    else if not (Set.member p0 (freeVariables a)) && isPureKeyProj a && alphaEqSwap p1 p0 a b then
      case ok of
        SortIntAsc ->
          if localVarName a == Just p1 then Just { ordKind: SortIntDesc, keyFn: Nothing }
          else Just { ordKind: SortIntDesc, keyFn: Just (mkTypedKeyFn b1 a) }
        SortIntDesc ->
          if localVarName a == Just p1 then Just { ordKind: SortIntAsc, keyFn: Nothing }
          else Just { ordKind: SortIntAsc, keyFn: Just (mkTypedKeyFn b1 a) }
        _ -> Nothing
    else Nothing

classifyEqElemDict :: String -> NeutralExpr -> Maybe EqElemKind
classifyEqElemDict currentMod dict = case directCallName currentMod dict of
  Just "Data_Eq_eqInt" -> Just EqInt
  Just "Data_Eq_eqString" -> Just EqString
  Just "Data_Eq_eqNumber" -> Just EqNumber
  Just "Data_Eq_eqBoolean" -> Just EqBool
  Just "Data_Eq_eqChar" -> Just EqChar
  _ -> Nothing

classifyEqElemFn :: String -> NeutralExpr -> Maybe EqElemKind
classifyEqElemFn currentMod fn = case stripCodegenWrappers fn of
  NeutralExpr (Accessor dict (GetProp "eq")) -> classifyEqElemDict currentMod dict
  _ -> case directCallName currentMod fn of
    Just "Data_Eq_eqIntImpl" -> Just EqInt
    Just "Data_Eq_eqStringImpl" -> Just EqString
    Just "Data_Eq_eqNumberImpl" -> Just EqNumber
    Just "Data_Eq_eqBooleanImpl" -> Just EqBool
    Just "Data_Eq_eqCharImpl" -> Just EqChar
    _ -> Nothing

isMapValuesFoldrExpr :: String -> NeutralExpr -> Boolean
isMapValuesFoldrExpr currentMod foldrFn = case stripCodegenWrappers foldrFn of
  NeutralExpr (Accessor foldDict (GetProp "foldr"))
    | directCallName currentMod foldDict == Just "Data_Map_Internal_foldableMap" -> true
  _ | directCallName currentMod foldrFn == Just "Data_Map_Internal_foldr" -> true
  _ ->
    let
      isLvl :: Level -> NeutralExpr -> Boolean
      isLvl target e = case stripCodegenWrappers e of
        NeutralExpr (Local _ l) -> l == target
        _ -> false
      isMapCtorTag :: String -> Level -> NeutralExpr -> Boolean
      isMapCtorTag ctorNm mLvl e = case stripCodegenWrappers e of
        NeutralExpr (PrimOp (Op1 (OpIsTag (Qualified mbM (Ident cn))) scr)) ->
          cn == ctorNm && isLvl mLvl scr && case mbM of
            Just (ModuleName mn) -> mn == "Data.Map.Internal"
            Nothing -> currentMod == "Data_Map_Internal"
        _ -> false
      isNodeField :: Level -> Int -> NeutralExpr -> Boolean
      isNodeField mLvl idx e = case stripCodegenWrappers e of
        NeutralExpr (Accessor scr (GetCtorField (Qualified mbM (Ident "Node")) _ _ _ _ i)) ->
          i == idx && isLvl mLvl scr && case mbM of
            Just (ModuleName mn) -> mn == "Data.Map.Internal"
            Nothing -> currentMod == "Data_Map_Internal"
        _ -> false
      matchCall2 :: Level -> NeutralExpr -> Maybe (Tuple NeutralExpr NeutralExpr)
      matchCall2 fnLvl e = case stripCodegenWrappers e of
        NeutralExpr (UncurriedApp fn [ a, b ]) | isLvl fnLvl fn -> Just (Tuple a b)
        NeutralExpr (App fn args) | isLvl fnLvl fn -> case NonEmptyArray.toArray args of
          [ a, b ] -> Just (Tuple a b)
          _ -> Nothing
        NeutralExpr (App inner args) | [ b ] <- NonEmptyArray.toArray args -> case stripCodegenWrappers inner of
          NeutralExpr (App fn args0) | isLvl fnLvl fn, [ a ] <- NonEmptyArray.toArray args0 -> Just (Tuple a b)
          _ -> Nothing
        _ -> Nothing
      checkGoBody :: Level -> Level -> NeutralExpr -> Boolean
      checkGoBody fLvl goLvl goRhs =
        let
          unwrapped = case stripCodegenWrappers goRhs of
            NeutralExpr (UncurriedAbs [ Tuple _ mLvl, Tuple _ zLvl ] br) -> Just { mLvl, zLvl, br }
            NeutralExpr (Abs ps br) -> case NonEmptyArray.toArray ps of
              [ Tuple _ mLvl, Tuple _ zLvl ] -> Just { mLvl, zLvl, br }
              [ Tuple _ mLvl ] -> case stripCodegenWrappers br of
                NeutralExpr (Abs ps2 br2) | [ Tuple _ zLvl ] <- NonEmptyArray.toArray ps2 -> Just { mLvl, zLvl, br: br2 }
                _ -> Nothing
              _ -> Nothing
            _ -> Nothing
          checkNodeArm mLvl zLvl arm = case matchCall2 goLvl arm of
            Just (Tuple leftArg accArg) | isNodeField mLvl 4 leftArg ->
              case matchCall2 fLvl accArg of
                Just (Tuple valArg rightCall) | isNodeField mLvl 3 valArg ->
                  case matchCall2 goLvl rightCall of
                    Just (Tuple rightArg zArg) -> isNodeField mLvl 5 rightArg && isLvl zLvl zArg
                    Nothing -> false
                _ -> false
            _ -> false
        in case unwrapped of
          Just { mLvl, zLvl, br } -> case stripCodegenWrappers br of
            NeutralExpr (Branch pairs _) -> case NonEmptyArray.toArray pairs of
              [ Pair c0 a0, Pair c1 a1 ] ->
                (isMapCtorTag "Leaf" mLvl c0 && isLvl zLvl a0 && isMapCtorTag "Node" mLvl c1 && checkNodeArm mLvl zLvl a1)
                  || (isMapCtorTag "Node" mLvl c0 && checkNodeArm mLvl zLvl a0 && isMapCtorTag "Leaf" mLvl c1 && isLvl zLvl a1)
              _ -> false
            _ -> false
          Nothing -> false
      checkInlined = case stripCodegenWrappers foldrFn of
        NeutralExpr (Abs ps1 b1) -> case NonEmptyArray.toArray ps1 of
          [ Tuple _ fLvl ] -> case stripCodegenWrappers b1 of
            NeutralExpr (Abs ps2 b2) | [ Tuple _ zLvl ] <- NonEmptyArray.toArray ps2 -> case stripCodegenWrappers b2 of
              NeutralExpr (LetRec goLvl binds b3) | [ Tuple _ goRhs ] <- NonEmptyArray.toArray binds -> case stripCodegenWrappers b3 of
                NeutralExpr (Abs ps3 body) | [ Tuple _ mLvl ] <- NonEmptyArray.toArray ps3 ->
                  Just { fLvl, zLvl, goLvl, goRhs, mLvl, body }
                _ -> Nothing
              _ -> Nothing
            _ -> Nothing
          [ Tuple _ fLvl, Tuple _ zLvl ] -> case stripCodegenWrappers b1 of
            NeutralExpr (LetRec goLvl binds b3) | [ Tuple _ goRhs ] <- NonEmptyArray.toArray binds -> case stripCodegenWrappers b3 of
              NeutralExpr (Abs ps3 body) | [ Tuple _ mLvl ] <- NonEmptyArray.toArray ps3 ->
                Just { fLvl, zLvl, goLvl, goRhs, mLvl, body }
              _ -> Nothing
            _ -> Nothing
          [ Tuple _ fLvl, Tuple _ zLvl, Tuple _ mLvl ] -> case stripCodegenWrappers b1 of
            NeutralExpr (LetRec goLvl binds body) | [ Tuple _ goRhs ] <- NonEmptyArray.toArray binds ->
              Just { fLvl, zLvl, goLvl, goRhs, mLvl, body }
            _ -> Nothing
          _ -> Nothing
        _ -> Nothing
    in case checkInlined of
      Just r -> case matchCall2 r.goLvl r.body of
        Just (Tuple mArg zArg) -> isLvl r.mLvl mArg && isLvl r.zLvl zArg && checkGoBody r.fLvl r.goLvl r.goRhs
        Nothing -> false
      Nothing -> false

arrayIntrinsicCall :: String -> Boolean -> NeutralExpr -> Array NeutralExpr -> Maybe ArrayIntrinsic
arrayIntrinsicCall = arrayIntrinsicCallWithArities Map.empty

arrayIntrinsicCallWithArities :: Map String ExprType -> String -> Boolean -> NeutralExpr -> Array NeutralExpr -> Maybe ArrayIntrinsic
arrayIntrinsicCallWithArities aritiesMap currentMod inEffectBlock fn args =
  let
    appKind dict = case directCallName currentMod dict of
      Just "Data_Maybe_applicativeMaybe" -> Just ArrayMonadMaybe
      Just "Data_Either_applicativeEither" -> Just ArrayMonadEither
      Just "Effect_applicativeEffect" | inEffectBlock -> Just ArrayMonadEffect
      _ -> Nothing
    monadKind dict = case directCallName currentMod dict of
      Just "Data_Maybe_monadMaybe" -> Just ArrayMonadMaybe
      Just "Data_Either_monadEither" -> Just ArrayMonadEither
      Just "Effect_monadEffect" | inEffectBlock -> Just ArrayMonadEffect
      Just "Control_Monad_ST_Internal_monadST" | inEffectBlock -> Just ArrayMonadEffect
      _ -> Nothing
    isAtomicPureArg e = case stripCodegenWrappers e of
      NeutralExpr (Local _ _) -> true
      NeutralExpr (Lit (LitInt _)) -> true
      NeutralExpr (Lit (LitNumber _)) -> true
      NeutralExpr (Lit (LitBoolean _)) -> true
      NeutralExpr (Lit (LitChar _)) -> true
      NeutralExpr (Lit (LitString _)) -> true
      NeutralExpr (Var _) -> true
      _ -> false
    directPartialApp extra f = case stripCodegenWrappers f of
      NeutralExpr (App g partialArgs)
        | Just fnName <- directCallName currentMod g
        , Just fnTy <- Map.lookup fnName aritiesMap
        , Array.length (extractAllArgTypes fnTy) >= NonEmptyArray.length partialArgs + extra
        , Array.all isAtomicPureArg (NonEmptyArray.toArray partialArgs) ->
            Just { g, partialArgs }
      _ -> Nothing
    asDirectCallback1 f
      | isJust (extractDirectAbsParams 1 f) = Just f
      | Just nm <- localVarName f, nm /= "__purust_arr_el" =
          let pIdent = Just (Ident "__purust_arr_el")
              pLvl = Level (-1)
              eta = NeutralExpr (Abs (NonEmptyArray.singleton (Tuple pIdent pLvl)) (NeutralExpr (App f (NonEmptyArray.singleton (NeutralExpr (Local pIdent pLvl))))))
          in Just case f of
            NeutralExpr (Typed ty _) -> NeutralExpr (Typed ty eta)
            _ -> eta
      | Just _ <- directCallName currentMod f =
          let pIdent = Just (Ident "__purust_arr_el")
              pLvl = Level (-1)
              eta = NeutralExpr (Abs (NonEmptyArray.singleton (Tuple pIdent pLvl)) (NeutralExpr (App f (NonEmptyArray.singleton (NeutralExpr (Local pIdent pLvl))))))
          in Just case f of
            NeutralExpr (Typed ty _) -> NeutralExpr (Typed ty eta)
            _ -> eta
      | Just { g, partialArgs } <- directPartialApp 1 f =
          let pIdent = Just (Ident "__purust_arr_el")
              pLvl = Level (-1)
              fullArgs = NonEmptyArray.snoc partialArgs (NeutralExpr (Local pIdent pLvl))
              eta = NeutralExpr (Abs (NonEmptyArray.singleton (Tuple pIdent pLvl)) (NeutralExpr (App g fullArgs)))
          in Just case f of
            NeutralExpr (Typed ty _) -> NeutralExpr (Typed ty eta)
            _ -> eta
      | otherwise = Nothing
    asDirectCallback2 f
      | isJust (extractDirectAbsParams 2 f) = Just f
      | Just _ <- directCallName currentMod f =
          let p0Ident = Just (Ident "__purust_arr_el0")
              p1Ident = Just (Ident "__purust_arr_el1")
              p0Lvl = Level (-1)
              p1Lvl = Level (-2)
              eta = NeutralExpr (Abs (NonEmptyArray.cons' (Tuple p0Ident p0Lvl) [ Tuple p1Ident p1Lvl ])
                (NeutralExpr (App f (NonEmptyArray.cons' (NeutralExpr (Local p0Ident p0Lvl)) [ NeutralExpr (Local p1Ident p1Lvl) ]))))
          in Just case f of
            NeutralExpr (Typed ty _) -> NeutralExpr (Typed ty eta)
            _ -> eta
      | Just { g, partialArgs } <- directPartialApp 2 f =
          let p0Ident = Just (Ident "__purust_arr_el0")
              p1Ident = Just (Ident "__purust_arr_el1")
              p0Lvl = Level (-1)
              p1Lvl = Level (-2)
              fullArgs = NonEmptyArray.snoc (NonEmptyArray.snoc partialArgs (NeutralExpr (Local p0Ident p0Lvl))) (NeutralExpr (Local p1Ident p1Lvl))
              eta = NeutralExpr (Abs (NonEmptyArray.cons' (Tuple p0Ident p0Lvl) [ Tuple p1Ident p1Lvl ])
                (NeutralExpr (App g fullArgs)))
          in Just case f of
            NeutralExpr (Typed ty _) -> NeutralExpr (Typed ty eta)
            _ -> eta
      | otherwise = Nothing
    isRangeArr e = case stripCodegenWrappers e of
      NeutralExpr (App rFn _) -> case directCallName currentMod rFn of
        Just "Data_Array_range" -> true
        Just "Data_Array_rangeImpl" -> true
        Just "Data_Enum_enumFromTo" -> true
        _ -> false
      NeutralExpr (UncurriedApp rFn _) -> case directCallName currentMod rFn of
        Just "Data_Array_range" -> true
        Just "Data_Array_rangeImpl" -> true
        _ -> false
      _ -> false
  in case stripCodegenWrappers fn, args of
    NeutralExpr (Accessor innerEq (GetProp "eq")), [ xs, ys ]
      | NeutralExpr (App eqArrFn eqArrArgs) <- stripCodegenWrappers innerEq
      , directCallName currentMod eqArrFn == Just "Data_Eq_eqArray"
      , [ elemDict ] <- NonEmptyArray.toArray eqArrArgs
      , Just elemKind <- classifyEqElemDict currentMod elemDict ->
          Just (EqArray { elemKind, xs, ys })
    _, [ eqFn, xs, ys ]
      | directCallName currentMod fn == Just "Data_Eq_eqArrayImpl"
      , Just elemKind <- classifyEqElemFn currentMod eqFn ->
          Just (EqArray { elemKind, xs, ys })
    _, [ f, arr ]
      | directCallName currentMod fn == Just "Data_Functor_arrayMap"
      , Just f' <- asDirectCallback1 f ->
          Just (MapArray { withIndex: false, fn: f', arr })
    _, [ f, arr ]
      | directCallName currentMod fn == Just "Data_FunctorWithIndex_mapWithIndexArray"
      , Just f' <- asDirectCallback2 f ->
          Just (MapArray { withIndex: true, fn: f', arr })
    _, [ pred, arr ]
      | (directCallName currentMod fn == Just "Data_Array_filterImpl" || directCallName currentMod fn == Just "Data_Array_filter")
      , Just pred' <- asDirectCallback1 pred ->
          Just (FilterArray { pred: pred', arr })
    _, [ pred, arr ]
      | (directCallName currentMod fn == Just "Data_Array_anyImpl" || directCallName currentMod fn == Just "Data_Array_any")
      , not (isRangeArr arr) ->
          Just (AnyAllArray { isAll: false, pred: fromMaybe pred (asDirectCallback1 pred), arr })
    _, [ pred, arr ]
      | (directCallName currentMod fn == Just "Data_Array_allImpl" || directCallName currentMod fn == Just "Data_Array_all")
      , not (isRangeArr arr) ->
          Just (AnyAllArray { isAll: true, pred: fromMaybe pred (asDirectCallback1 pred), arr })
    _, [ f, arr ]
      | directCallName currentMod fn == Just "Data_Array_mapMaybe"
      , isJust (extractDirectAbsParams 1 f) ->
          Just (MapMaybeArray { fn: f, arr })
    _, [ arr, f ]
      | directCallName currentMod fn == Just "Control_Bind_arrayBind"
      , isJust (extractDirectAbsParams 1 f) ->
          Just (ArrayBindArray { fn: f, arr })
    _, [ f, arr ]
      | directCallName currentMod fn == Just "Data_Array_concatMap"
      , isJust (extractDirectAbsParams 1 f) ->
          Just (ArrayBindArray { fn: f, arr })
    _, [ bindDict, arr, f ]
      | directCallName currentMod fn == Just "Control_Bind_bind"
      , directCallName currentMod bindDict == Just "Control_Bind_bindArray"
      , isJust (extractDirectAbsParams 1 f) ->
          Just (ArrayBindArray { fn: f, arr })
    NeutralExpr (Accessor bindDict (GetProp "bind")), [ arr, f ]
      | directCallName currentMod bindDict == Just "Control_Bind_bindArray"
      , isJust (extractDirectAbsParams 1 f) ->
          Just (ArrayBindArray { fn: f, arr })
    _, [ pred, arr ]
      | (directCallName currentMod fn == Just "Data_Array_partitionImpl" || directCallName currentMod fn == Just "Data_Array_partition")
      , isJust (extractDirectAbsParams 1 pred) ->
          Just (PartitionArray { pred, arr })
    _, [ pred, arr ]
      | directCallName currentMod fn == Just "Data_Array_span"
      , isJust (extractDirectAbsParams 1 pred) ->
          Just (SpanArray { pred, arr })
    _, [ f, xs, ys ]
      | (directCallName currentMod fn == Just "Data_Array_zipWithImpl" || directCallName currentMod fn == Just "Data_Array_zipWith")
      , Just f' <- asDirectCallback2 f ->
          Just (ZipWithArray { fn: f', xs, ys })
    _, [ travDict, f, init, arr ]
      | directCallName currentMod fn == Just "Data_Traversable_scanl"
      , directCallName currentMod travDict == Just "Data_Traversable_traversableArray"
      , Just f' <- asDirectCallback2 f ->
          Just (ScanlArray { fn: f', init, arr })
    _, [ f, init, arr ]
      | (directCallName currentMod fn == Just "Data_Array_scanlImpl" || directCallName currentMod fn == Just "Data_Array_scanl")
      , Just f' <- asDirectCallback2 f ->
          Just (ScanlArray { fn: f', init, arr })
    _, [ arr, item ]
      | directCallName currentMod fn == Just "Data_Array_snoc" ->
          Just (SnocArray { arr, item })
    _, [ ordDict, arr ]
      | directCallName currentMod fn == Just "Data_Array_nub"
      , Just ordKind <- classifySortOrdDict currentMod ordDict ->
          Just (NubArray { ordKind, arr })
    _, [ cmp, arr ]
      | directCallName currentMod fn == Just "Data_Array_nubBy"
      , Just ordKind <- classifySortCompareFn currentMod cmp ->
          Just (NubArray { ordKind, arr })
    _, [ foldDict, arr ]
      | directCallName currentMod fn == Just "Data_Array_fromFoldable"
      , directCallName currentMod foldDict == Just "Data_Foldable_foldableArray" ->
          Just (FromFoldableIdentityArray arr)
    _, [ foldDict, mp ]
      | directCallName currentMod fn == Just "Data_Array_fromFoldable"
      , directCallName currentMod foldDict == Just "Data_Map_Internal_foldableMap" ->
          Just (FromFoldableMapValuesArray mp)
    _, [ foldrFn, arr ]
      | directCallName currentMod fn == Just "Data_Array_fromFoldableImpl"
      , directCallName currentMod foldrFn == Just "Data_Foldable_foldrArray" ->
          Just (FromFoldableIdentityArray arr)
    _, [ foldrFn, mp ]
      | directCallName currentMod fn == Just "Data_Array_fromFoldableImpl"
      , isMapValuesFoldrExpr currentMod foldrFn ->
          Just (FromFoldableMapValuesArray mp)
    _, [ isNothingFn, _, _, _, step, init ]
      | directCallName currentMod fn == Just "Data_Unfoldable_unfoldrArrayImpl"
      , directCallName currentMod isNothingFn == Just "Data_Maybe_isNothing"
      , isJust (extractDirectAbsParams 1 step) ->
          Just (UnfoldrArray { step, init })
    NeutralExpr (Accessor dict (GetProp "unfoldr")), [ step, init ]
      | directCallName currentMod dict == Just "Data_Unfoldable_unfoldableArray"
      , isJust (extractDirectAbsParams 1 step) ->
          Just (UnfoldrArray { step, init })
    _, [ dict, step, init ]
      | directCallName currentMod fn == Just "Data_Unfoldable_unfoldr"
      , directCallName currentMod dict == Just "Data_Unfoldable_unfoldableArray"
      , isJust (extractDirectAbsParams 1 step) ->
          Just (UnfoldrArray { step, init })
    NeutralExpr (Accessor dict (GetProp "traverse")), [ appDict, f, arr ]
      | directCallName currentMod dict == Just "Data_Traversable_traversableArray"
      , directCallName currentMod appDict == Just "Data_Identity_applicativeIdentity"
      , isJust (extractDirectAbsParams 1 f) ->
          Just (MapArray { withIndex: false, fn: f, arr })
    NeutralExpr (Accessor dict (GetProp "traverse")), [ appDict, f, arr ]
      | directCallName currentMod dict == Just "Data_Traversable_traversableArray"
      , Just kind <- appKind appDict ->
          Just (TraverseArray { kind, withIndex: false, fn: f, arr })
    NeutralExpr (Accessor dict (GetProp "traverseWithIndex")), [ appDict, f, arr ]
      | directCallName currentMod dict == Just "Data_TraversableWithIndex_traversableWithIndexArray"
      , directCallName currentMod appDict == Just "Data_Identity_applicativeIdentity"
      , isJust (extractDirectAbsParams 2 f) ->
          Just (MapArray { withIndex: true, fn: f, arr })
    NeutralExpr (Accessor dict (GetProp "traverseWithIndex")), [ appDict, f, arr ]
      | directCallName currentMod dict == Just "Data_TraversableWithIndex_traversableWithIndexArray"
      , Just kind <- appKind appDict ->
          Just (TraverseArray { kind, withIndex: true, fn: f, arr })
    _, [ enumDict, unfoldDict, lo, hi ]
      | directCallName currentMod fn == Just "Data_Enum_enumFromTo"
      , directCallName currentMod enumDict == Just "Data_Enum_enumInt"
      , directCallName currentMod unfoldDict == Just "Data_Unfoldable1_unfoldable1Array" ->
          Just (EnumFromToIntArray lo hi)
    _, [ xs ]
      | directCallName currentMod fn == Just "Data_Array_unzip" ->
          Just (UnzipArray xs)
    _, [ travDict, appDict, f, arr ]
      | directCallName currentMod fn == Just "Data_Traversable_traverse"
      , directCallName currentMod travDict == Just "Data_Traversable_traversableArray"
      , directCallName currentMod appDict == Just "Data_Identity_applicativeIdentity"
      , isJust (extractDirectAbsParams 1 f) ->
          Just (MapArray { withIndex: false, fn: f, arr })
    _, [ travDict, appDict, f, arr ]
      | directCallName currentMod fn == Just "Data_Traversable_traverse"
      , directCallName currentMod travDict == Just "Data_Traversable_traversableArray"
      , Just kind <- appKind appDict ->
          Just (TraverseArray { kind, withIndex: false, fn: f, arr })
    _, [ travDict, appDict, f, arr ]
      | (directCallName currentMod fn == Just "Data_TraversableWithIndex_traverseWithIndex"
          || directCallName currentMod fn == Just "Data_TraversableWithIndex_traverseWithIndexDefault")
      , directCallName currentMod travDict == Just "Data_TraversableWithIndex_traversableWithIndexArray"
      , directCallName currentMod appDict == Just "Data_Identity_applicativeIdentity"
      , isJust (extractDirectAbsParams 2 f) ->
          Just (MapArray { withIndex: true, fn: f, arr })
    _, [ travDict, appDict, f, arr ]
      | (directCallName currentMod fn == Just "Data_TraversableWithIndex_traverseWithIndex"
          || directCallName currentMod fn == Just "Data_TraversableWithIndex_traverseWithIndexDefault")
      , directCallName currentMod travDict == Just "Data_TraversableWithIndex_traversableWithIndexArray"
      , Just kind <- appKind appDict ->
          Just (TraverseArray { kind, withIndex: true, fn: f, arr })
    NeutralExpr (Accessor dict (GetProp "foldlWithIndex")), [ f, init, arr ]
      | directCallName currentMod dict == Just "Data_FoldableWithIndex_foldableWithIndexArray" ->
          Just (FoldWithIndexArray { isRight: false, fn: f, init, arr })
    NeutralExpr (Accessor dict (GetProp "foldrWithIndex")), [ f, init, arr ]
      | directCallName currentMod dict == Just "Data_FoldableWithIndex_foldableWithIndexArray" ->
          Just (FoldWithIndexArray { isRight: true, fn: f, init, arr })
    _, [ foldDict, f, init, arr ]
      | directCallName currentMod fn == Just "Data_FoldableWithIndex_foldlWithIndex"
      , directCallName currentMod foldDict == Just "Data_FoldableWithIndex_foldableWithIndexArray" ->
          Just (FoldWithIndexArray { isRight: false, fn: f, init, arr })
    _, [ foldDict, f, init, arr ]
      | directCallName currentMod fn == Just "Data_FoldableWithIndex_foldrWithIndex"
      , directCallName currentMod foldDict == Just "Data_FoldableWithIndex_foldableWithIndexArray" ->
          Just (FoldWithIndexArray { isRight: true, fn: f, init, arr })
    NeutralExpr (Accessor dict (GetProp "foldlWithIndex")), [ f, init ]
      | directCallName currentMod dict == Just "Data_FoldableWithIndex_foldableWithIndexArray" ->
          Just (FoldWithIndexArrayPartial { isRight: false, fn: f, init })
    NeutralExpr (Accessor dict (GetProp "foldrWithIndex")), [ f, init ]
      | directCallName currentMod dict == Just "Data_FoldableWithIndex_foldableWithIndexArray" ->
          Just (FoldWithIndexArrayPartial { isRight: true, fn: f, init })
    _, [ foldDict, f, init ]
      | directCallName currentMod fn == Just "Data_FoldableWithIndex_foldlWithIndex"
      , directCallName currentMod foldDict == Just "Data_FoldableWithIndex_foldableWithIndexArray" ->
          Just (FoldWithIndexArrayPartial { isRight: false, fn: f, init })
    _, [ foldDict, f, init ]
      | directCallName currentMod fn == Just "Data_FoldableWithIndex_foldrWithIndex"
      , directCallName currentMod foldDict == Just "Data_FoldableWithIndex_foldableWithIndexArray" ->
          Just (FoldWithIndexArrayPartial { isRight: true, fn: f, init })
    _, [ f, init, arr ]
      | directCallName currentMod fn == Just "Data_Foldable_foldlArray"
      , isJust (extractFoldStep2 f) ->
          Just (FoldArray { isRight: false, fn: f, init, arr })
    _, [ f, init, arr ]
      | directCallName currentMod fn == Just "Data_Foldable_foldrArray"
      , isJust (extractFoldStep2 f) ->
          Just (FoldArray { isRight: true, fn: f, init, arr })
    NeutralExpr (Accessor foldDict (GetProp "foldMap")), [ monDict, f, arr ]
      | directCallName currentMod foldDict == Just "Data_Foldable_foldableArray"
      , directCallName currentMod monDict == Just "Data_Monoid_monoidString" ->
          Just (FoldMapStringArray { fn: f, arr })
    _, [ foldDict, monDict, f, arr ]
      | (directCallName currentMod fn == Just "Data_Foldable_foldMap"
          || directCallName currentMod fn == Just "Data_Foldable_foldMapDefaultR"
          || directCallName currentMod fn == Just "Data_Foldable_foldMapDefaultL")
      , directCallName currentMod foldDict == Just "Data_Foldable_foldableArray"
      , directCallName currentMod monDict == Just "Data_Monoid_monoidString" ->
          Just (FoldMapStringArray { fn: f, arr })
    NeutralExpr (Accessor foldDict (GetProp "foldMap")), [ monDict, f, arr ]
      | directCallName currentMod foldDict == Just "Data_Foldable_foldableArray"
      , Just isAll <- classifyBoolFoldMapMonoid currentMod monDict ->
          Just (AnyAllArray { isAll, pred: fromMaybe f (asDirectCallback1 f), arr })
    _, [ foldDict, monDict, f, arr ]
      | (directCallName currentMod fn == Just "Data_Foldable_foldMap"
          || directCallName currentMod fn == Just "Data_Foldable_foldMapDefaultR"
          || directCallName currentMod fn == Just "Data_Foldable_foldMapDefaultL")
      , directCallName currentMod foldDict == Just "Data_Foldable_foldableArray"
      , Just isAll <- classifyBoolFoldMapMonoid currentMod monDict ->
          Just (AnyAllArray { isAll, pred: fromMaybe f (asDirectCallback1 f), arr })
    _, [ foldDict, haDict, f, arr ]
      | directCallName currentMod fn == Just "Data_Foldable_any"
      , directCallName currentMod foldDict == Just "Data_Foldable_foldableArray"
      , directCallName currentMod haDict == Just "Data_HeytingAlgebra_heytingAlgebraBoolean" ->
          Just (AnyAllArray { isAll: false, pred: fromMaybe f (asDirectCallback1 f), arr })
    _, [ foldDict, haDict, f, arr ]
      | directCallName currentMod fn == Just "Data_Foldable_all"
      , directCallName currentMod foldDict == Just "Data_Foldable_foldableArray"
      , directCallName currentMod haDict == Just "Data_HeytingAlgebra_heytingAlgebraBoolean" ->
          Just (AnyAllArray { isAll: true, pred: fromMaybe f (asDirectCallback1 f), arr })
    _, [ sep, mapped ]
      | directCallName currentMod fn == Just "Data_String_Common_joinWith" ->
          case stripCodegenWrappers mapped of
            NeutralExpr (App mFn mArgs) -> case directCallName currentMod mFn, NonEmptyArray.toArray mArgs of
              Just "Data_Functor_arrayMap", [ f, arr ] -> Just (JoinWithMapArray { sep, fn: f, arr })
              Just "Data_Functor_map", [ dict, f, arr ]
                | directCallName currentMod dict == Just "Data_Functor_functorArray" ->
                    Just (JoinWithMapArray { sep, fn: f, arr })
              _, [ f, arr ]
                | NeutralExpr (Accessor d (GetProp "map")) <- stripCodegenWrappers mFn
                , directCallName currentMod d == Just "Data_Functor_functorArray" ->
                    Just (JoinWithMapArray { sep, fn: f, arr })
              _, _ -> Nothing
            NeutralExpr (UncurriedApp mFn mArgs) -> case directCallName currentMod mFn, mArgs of
              Just "Data_Functor_arrayMap", [ f, arr ] -> Just (JoinWithMapArray { sep, fn: f, arr })
              _, _ -> Nothing
            _ -> Nothing
    _, [ foldDict, monDict, f, init, arr ]
      | directCallName currentMod fn == Just "Data_Foldable_foldM"
      , directCallName currentMod foldDict == Just "Data_Foldable_foldableArray"
      , Just kind <- monadKind monDict ->
          Just (FoldMArray { kind, fn: f, init, arr })
    _, [ cmp, arr ]
      | directCallName currentMod fn == Just "Data_Array_sortBy" ->
          case classifySortCompareFn currentMod cmp of
            Just ok -> Just (SortArray { isST: false, ordKind: Just ok, cmp: Just cmp, ordDict: Nothing, arr })
            Nothing -> case extractSortByKeyFn currentMod cmp of
              Just { ordKind: ok, keyFn: Just kf } ->
                Just (SortWithArray { isST: false, ordKind: Just ok, ordDict: cmp, keyFn: kf, arr })
              Just { ordKind: ok, keyFn: Nothing } ->
                Just (SortArray { isST: false, ordKind: Just ok, cmp: Just cmp, ordDict: Nothing, arr })
              Nothing ->
                Just (SortArray { isST: false, ordKind: Nothing, cmp: Just cmp, ordDict: Nothing, arr })
    _, [ ordDict, arr ]
      | directCallName currentMod fn == Just "Data_Array_sort" ->
          Just (SortArray { isST: false, ordKind: classifySortOrdDict currentMod ordDict, cmp: Nothing, ordDict: Just ordDict, arr })
    _, [ ordDict, keyFn, arr ]
      | directCallName currentMod fn == Just "Data_Array_sortWith" ->
          Just (SortWithArray { isST: false, ordKind: classifySortOrdDict currentMod ordDict, ordDict, keyFn, arr })
    _, [ cmp, arr ]
      | inEffectBlock
      , directCallName currentMod fn == Just "Data_Array_ST_sortBy" ->
          case classifySortCompareFn currentMod cmp of
            Just ok -> Just (SortArray { isST: true, ordKind: Just ok, cmp: Just cmp, ordDict: Nothing, arr })
            Nothing -> case extractSortByKeyFn currentMod cmp of
              Just { ordKind: ok, keyFn: Just kf } ->
                Just (SortWithArray { isST: true, ordKind: Just ok, ordDict: cmp, keyFn: kf, arr })
              Just { ordKind: ok, keyFn: Nothing } ->
                Just (SortArray { isST: true, ordKind: Just ok, cmp: Just cmp, ordDict: Nothing, arr })
              Nothing ->
                Just (SortArray { isST: true, ordKind: Nothing, cmp: Just cmp, ordDict: Nothing, arr })
    _, [ ordDict, arr ]
      | inEffectBlock
      , directCallName currentMod fn == Just "Data_Array_ST_sort" ->
          Just (SortArray { isST: true, ordKind: classifySortOrdDict currentMod ordDict, cmp: Nothing, ordDict: Just ordDict, arr })
    _, [ ordDict, keyFn, arr ]
      | inEffectBlock
      , directCallName currentMod fn == Just "Data_Array_ST_sortWith" ->
          Just (SortWithArray { isST: true, ordKind: classifySortOrdDict currentMod ordDict, ordDict, keyFn, arr })
    _, [ inner ]
      | directCallName currentMod fn == Just "Effect_Aff__sequential" ->
          matchParAffPureTrav currentMod inner
    _, _ -> Nothing
  where
  stripCoerce e = case stripCodegenWrappers e of
    NeutralExpr (App f as)
      | directCallName currentMod f == Just "Unsafe_Coerce_unsafeCoerce"
      , [ x ] <- NonEmptyArray.toArray as -> stripCoerce x
    NeutralExpr (UncurriedApp f [ x ])
      | directCallName currentMod f == Just "Unsafe_Coerce_unsafeCoerce" -> stripCoerce x
    other -> other
  unwrapAffPureVal e = case stripCoerce e of
    NeutralExpr (App f as)
      | directCallName currentMod f == Just "Effect_Aff__parallel", [ v ] <- NonEmptyArray.toArray as -> unwrapAffPureVal v
      | directCallName currentMod f == Just "Effect_Aff__pure", [ v ] <- NonEmptyArray.toArray as -> Just v
      | directCallName currentMod f == Just "Control_Applicative_pure", [ d, v ] <- NonEmptyArray.toArray as
      , directCallName currentMod d == Just "Effect_Aff_applicativeAff" || directCallName currentMod d == Just "Effect_Aff_applicativeParAff" -> Just v
    NeutralExpr (UncurriedApp f [ v ])
      | directCallName currentMod f == Just "Effect_Aff__parallel" -> unwrapAffPureVal v
      | directCallName currentMod f == Just "Effect_Aff__pure" -> Just v
    _ -> Nothing
  unwrapPureAffCb arity cb =
    let
      cbArgTys = case cb of
        NeutralExpr (Typed ty _) -> extractAllArgTypes ty
        _ -> []
      valTyOf v = case v of
        NeutralExpr (Typed t _) -> t
        _ -> Any
      buildFn binders val = do
        bsNe <- NonEmptyArray.fromArray binders
        let argTys = Array.mapWithIndex (\i _ -> fromMaybe Any (Array.index cbArgTys i)) binders
            fnTy = Func argTys (valTyOf val)
        Just (NeutralExpr (Typed fnTy (NeutralExpr (Abs bsNe val))))
    in
      case stripCodegenWrappers cb of
        NeutralExpr (Abs bs body)
          | Array.length (NonEmptyArray.toArray bs) == arity ->
              unwrapAffPureVal body >>= buildFn (NonEmptyArray.toArray bs)
        NeutralExpr (UncurriedAbs bs body)
          | Array.length bs == arity ->
              unwrapAffPureVal body >>= buildFn bs
        _ | arity == 1 && directCallName currentMod cb == Just "Effect_Aff__pure" ->
            let
              inTy = fromMaybe Any (Array.head cbArgTys)
              p0 = Tuple (Just (Ident "paff_x")) (Level (-96))
              ref0 = NeutralExpr (Typed inTy (NeutralExpr (Local (Just (Ident "paff_x")) (Level (-96)))))
            in
              buildFn [ p0 ] ref0
        _ -> Nothing
  matchParAffPureTrav mod rawTrav =
    let
      isArrOrNeaTrav d = case directCallName mod d of
        Just "Data_Traversable_traversableArray" -> true
        Just "Data_Array_NonEmpty_Internal_traversableNonEmptyArray" -> true
        Just "Data_Array_NonEmpty_traversableNonEmptyArray" -> true
        _ -> false
      isArrOrNeaTravIdx d = case directCallName mod d of
        Just "Data_TraversableWithIndex_traversableWithIndexArray" -> true
        Just "Data_Array_NonEmpty_Internal_traversableWithIndexNonEmptyArray" -> true
        Just "Data_Array_NonEmpty_traversableWithIndexNonEmptyArray" -> true
        _ -> false
      matchMappedArr e = case stripCodegenWrappers e of
        NeutralExpr (App mf margs) -> case directCallName mod mf, NonEmptyArray.toArray margs of
          Just "Data_Functor_arrayMap", [ cb, arr ] -> unwrapPureAffCb 1 cb <#> \pureFn -> { withIndex: false, pureFn, arr }
          Just "Data_Functor_map", [ fd, cb, arr ]
            | directCallName mod fd == Just "Data_Functor_functorArray"
                || directCallName mod fd == Just "Data_Array_NonEmpty_Internal_functorNonEmptyArray" ->
                unwrapPureAffCb 1 cb <#> \pureFn -> { withIndex: false, pureFn, arr }
          Just "Data_FunctorWithIndex_mapWithIndexArray", [ cb, arr ] -> unwrapPureAffCb 2 cb <#> \pureFn -> { withIndex: true, pureFn, arr }
          _, _ -> Nothing
        _ -> Nothing
      matchApp tFn tArgs = case stripCodegenWrappers tFn, tArgs of
        NeutralExpr (Accessor dict (GetProp "traverse")), [ appDict, cb, arr ]
          | isArrOrNeaTrav dict
          , directCallName mod appDict == Just "Effect_Aff_applicativeParAff" ->
              unwrapPureAffCb 1 cb <#> \pureFn -> ParAffPureMap { withIndex: false, fn: pureFn, arr, rawTrav }
        _, [ travDict, appDict, cb, arr ]
          | directCallName mod tFn == Just "Data_Traversable_traverse"
          , isArrOrNeaTrav travDict
          , directCallName mod appDict == Just "Effect_Aff_applicativeParAff" ->
              unwrapPureAffCb 1 cb <#> \pureFn -> ParAffPureMap { withIndex: false, fn: pureFn, arr, rawTrav }
        _, [ apFn, mpFn, puFn, cb, arr ]
          | directCallName mod tFn == Just "Data_Traversable_traverseArrayImpl"
          , directCallName mod apFn == Just "Effect_Aff__parAffApply"
          , directCallName mod mpFn == Just "Effect_Aff__parAffMap"
          , directCallName mod puFn == Just "Effect_Aff__pure" ->
              unwrapPureAffCb 1 cb <#> \pureFn -> ParAffPureMap { withIndex: false, fn: pureFn, arr, rawTrav }
        NeutralExpr (Accessor dict (GetProp "traverseWithIndex")), [ appDict, cb, arr ]
          | isArrOrNeaTravIdx dict
          , directCallName mod appDict == Just "Effect_Aff_applicativeParAff" ->
              unwrapPureAffCb 2 cb <#> \pureFn -> ParAffPureMap { withIndex: true, fn: pureFn, arr, rawTrav }
        _, [ travDict, appDict, cb, arr ]
          | (directCallName mod tFn == Just "Data_TraversableWithIndex_traverseWithIndex"
              || directCallName mod tFn == Just "Data_TraversableWithIndex_traverseWithIndexDefault")
          , isArrOrNeaTravIdx travDict
          , directCallName mod appDict == Just "Effect_Aff_applicativeParAff" ->
              unwrapPureAffCb 2 cb <#> \pureFn -> ParAffPureMap { withIndex: true, fn: pureFn, arr, rawTrav }
        NeutralExpr (Accessor dict (GetProp "sequence")), [ appDict, mapped ]
          | isArrOrNeaTrav dict
          , directCallName mod appDict == Just "Effect_Aff_applicativeParAff" ->
              matchMappedArr mapped <#> \{ withIndex, pureFn, arr } -> ParAffPureMap { withIndex, fn: pureFn, arr, rawTrav }
        _, [ travDict, appDict, mapped ]
          | directCallName mod tFn == Just "Data_Traversable_sequence"
          , isArrOrNeaTrav travDict
          , directCallName mod appDict == Just "Effect_Aff_applicativeParAff" ->
              matchMappedArr mapped <#> \{ withIndex, pureFn, arr } -> ParAffPureMap { withIndex, fn: pureFn, arr, rawTrav }
        _, _ -> Nothing
    in
      case stripCodegenWrappers rawTrav of
        NeutralExpr (App tFn tArgs) -> matchApp tFn (NonEmptyArray.toArray tArgs)
        NeutralExpr (UncurriedApp tFn tArgs) -> matchApp tFn tArgs
        _ -> Nothing
