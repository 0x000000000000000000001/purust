-- | Data.List intrinsic types, standard-list guards, call matchers, and map/filter transform peeling.
module Purust.ListIntrinsics.Match
  ( ListOrdKind(..)
  , ListEqKind(..)
  , ListCall(..)
  , ListTransform(..)
  , TcoListProducer
  , TcoListConsumer
  , MatchedListProducer
  , stripWrappers
  , hasStandardListAdt
  , classifyBoolFoldMapMonoid
  , matchListIntrinsicCall
  , peelListTransforms
  , resolveModUnder
  , matchAnyListCons
  , matchAnyListNil
  , peelConsSeedFor
  ) where

import Prelude

import Data.Array as Array
import Data.Array.NonEmpty as NEA
import Data.Map as Map
import Data.Maybe (Maybe(..))
import Data.Newtype (unwrap)
import Data.Set (Set)
import Data.Set as Set
import Data.String as String
import Data.String.Pattern (Pattern(..), Replacement(..))
import Data.Tuple (Tuple(..))
import PureScript.Backend.Optimizer.CoreFn (DataDecl, Ident(..), Literal(..), ModuleName(..), Prop(..), ProperName(..), Qualified(..))
import PureScript.Backend.Optimizer.Semantics (NeutralExpr(..))
import PureScript.Backend.Optimizer.Syntax (BackendAccessor(..), BackendOperator(..), BackendOperator2(..), BackendSyntax(..))
import Purust.Opt.IrHelpers (stripExpr)

data ListOrdKind = ListOrdInt | ListOrdString
data ListEqKind = ListEqInt | ListEqString

data ListTransform
  = ListTransformMap NeutralExpr
  | ListTransformFilter NeutralExpr

data ListCall
  = ListLength { list :: NeutralExpr }
  | ListSortBy { cmpKind :: Maybe ListOrdKind, cmp :: NeutralExpr, list :: NeutralExpr }
  | ListGroupBy { eqKind :: Maybe ListEqKind, eq :: NeutralExpr, list :: NeutralExpr }
  | ListSortGroupBy { cmpKind :: Maybe ListOrdKind, cmp :: NeutralExpr, eqKind :: Maybe ListEqKind, eq :: NeutralExpr, list :: NeutralExpr }
  | ListFoldlZipReverseSelf { foldFn :: NeutralExpr, init :: NeutralExpr, zipFn :: NeutralExpr, list :: NeutralExpr }
  | ListFoldlZip { foldFn :: NeutralExpr, init :: NeutralExpr, zipFn :: NeutralExpr, left :: NeutralExpr, right :: NeutralExpr }
  | ListFoldl { foldFn :: NeutralExpr, init :: NeutralExpr, list :: NeutralExpr }
  | ListAnyAll { isAll :: Boolean, pred :: NeutralExpr, list :: NeutralExpr }
  | ListToArray { list :: NeutralExpr, reversed :: Boolean }

-- Top-level TCO `Cons`-accumulator producer:
--   `f s0 .. s_{k-1} acc = if cond then acc else f s0' .. s_{k-1}' (Cons elem acc)`
type TcoListProducer =
  { fullName :: String
  , adtMod :: String
  , adtType :: String
  , consCtor :: String
  , stateParams :: Array String
  , stateIndices :: Array Int
  , accIndex :: Int
  , accParam :: String
  , cond :: NeutralExpr
  , stopWhenTrue :: Boolean
  , elemExpr :: NeutralExpr
  , nextStates :: Array NeutralExpr
  }

-- Top-level TCO `List`-destructuring consumer:
--   `g a0 .. a_{m-1} Nil = nilExpr`
--   `g a0 .. a_{m-1} (Cons h t) = g a0' .. a_{m-1}' t`
type TcoListConsumer =
  { fullName :: String
  , adtMod :: String
  , adtType :: String
  , nilCtor :: String
  , consCtor :: String
  , accParams :: Array String
  , accIndices :: Array Int
  , listIndex :: Int
  , listParam :: String
  , nilExpr :: NeutralExpr
  , headVar :: String
  , nextAccs :: Array NeutralExpr
  }

type MatchedListProducer =
  { producer :: TcoListProducer
  , nilCtor :: String
  , initStates :: Array NeutralExpr
  , seedElems :: Array NeutralExpr
  , skipCond :: Maybe { cond :: NeutralExpr, skipWhenTrue :: Boolean }
  }

stripWrappers :: NeutralExpr -> NeutralExpr
stripWrappers = stripExpr

hasStandardListAdt :: Array DataDecl -> Boolean
hasStandardListAdt decls =
  Array.any (\decl ->
    decl.name == "List"
      && Array.any (\c -> c.name == "Nil" && Array.null c.fields) decl.constructors
      && Array.any (\c -> c.name == "Cons" && Array.length c.fields == 2) decl.constructors
  ) decls

isVarIn :: String -> String -> String -> NeutralExpr -> Boolean
isVarIn currentMod modDotted targetName expr = case stripWrappers expr of
  NeutralExpr (Var (Qualified mbMod (Ident nm))) ->
    let modUnder = String.replaceAll (Pattern ".") (Replacement "_") modDotted
    in nm == targetName && case mbMod of
      Just (ModuleName mn) -> mn == modDotted
      Nothing -> currentMod == modUnder
  _ -> false

isOrderingCtor :: String -> NeutralExpr -> Boolean
isOrderingCtor ctorName expr = case stripWrappers expr of
  NeutralExpr (CtorSaturated (Qualified (Just (ModuleName "Data.Ordering")) _) _ _ (Ident nm) []) -> nm == ctorName
  NeutralExpr (Var (Qualified (Just (ModuleName "Data.Ordering")) (Ident nm))) -> nm == ctorName
  _ -> false

classifyListCmp :: String -> NeutralExpr -> Maybe ListOrdKind
classifyListCmp currentMod expr = case stripWrappers expr of
  NeutralExpr (Accessor dict (GetProp "compare"))
    | isVarIn currentMod "Data.Ord" "ordInt" dict -> Just ListOrdInt
    | isVarIn currentMod "Data.Ord" "ordString" dict -> Just ListOrdString
  NeutralExpr (App fn args) -> case NEA.toArray args of
    [ ltArg, eqArg, gtArg ]
      | isOrderingCtor "LT" ltArg && isOrderingCtor "EQ" eqArg && isOrderingCtor "GT" gtArg ->
          if isVarIn currentMod "Data.Ord" "ordIntImpl" fn then Just ListOrdInt
          else if isVarIn currentMod "Data.Ord" "ordStringImpl" fn then Just ListOrdString
          else Nothing
    _ -> Nothing
  _ -> Nothing

classifyListEq :: String -> NeutralExpr -> Maybe ListEqKind
classifyListEq currentMod expr
  | isVarIn currentMod "Data.Eq" "eqIntImpl" expr = Just ListEqInt
  | isVarIn currentMod "Data.Eq" "eqStringImpl" expr = Just ListEqString
  | otherwise = case stripWrappers expr of
      NeutralExpr (Accessor dict (GetProp "eq"))
        | isVarIn currentMod "Data.Eq" "eqInt" dict -> Just ListEqInt
        | isVarIn currentMod "Data.Eq" "eqString" dict -> Just ListEqString
      _ -> Nothing

localIdentName :: NeutralExpr -> Maybe String
localIdentName expr = case stripWrappers expr of
  NeutralExpr (Local (Just (Ident n)) _) -> Just n
  _ -> Nothing

-- | Recognize a Boolean Disj (`any` -> `Just false`) or Conj (`all` -> `Just true`)
-- | Monoid dictionary passed to `Data.Foldable.foldMap` (either un-inlined
-- | `monoidDisj`/`monoidConj` applied to `heytingAlgebraBoolean`, or PBO-inlined
-- | `{ mempty, Semigroup0 }` records whose `append` is `OpBooleanOr`/`OpBooleanAnd`).
classifyBoolFoldMapMonoid :: String -> NeutralExpr -> Maybe Boolean
classifyBoolFoldMapMonoid currentMod = go Map.empty
  where
  go env expr = case stripWrappers expr of
    NeutralExpr (Let _ lvl v b) ->
      go (Map.insert (unwrap lvl) v env) b
    NeutralExpr (App fn args)
      | [ ha ] <- NEA.toArray args
      , isVarIn currentMod "Data.HeytingAlgebra" "heytingAlgebraBoolean" ha ->
          if isVarIn currentMod "Data.Monoid.Disj" "monoidDisj" fn then Just false
          else if isVarIn currentMod "Data.Monoid.Conj" "monoidConj" fn then Just true
          else Nothing
    NeutralExpr (Lit (LitRecord props)) ->
      let findProp k = Array.findMap (\(Prop p v) -> if p == k then Just v else Nothing) props
      in case findProp "mempty", findProp "Semigroup0" of
        Just memptyExpr, Just sgThunk ->
          let sgExpr = case stripWrappers sgThunk of
                NeutralExpr (Abs _ body) -> deref env body
                NeutralExpr (UncurriedAbs _ body) -> deref env body
                other -> deref env other
              appendExprMb = case stripWrappers sgExpr of
                NeutralExpr (Lit (LitRecord sgProps)) ->
                  Array.findMap (\(Prop p v) -> if p == "append" then Just v else Nothing) sgProps
                _ -> Nothing
              memptyIsAll = case stripWrappers memptyExpr of
                NeutralExpr (Lit (LitBoolean b)) -> Just b
                NeutralExpr (Accessor _ (GetProp "ff")) -> Just false
                NeutralExpr (Accessor _ (GetProp "tt")) -> Just true
                _ -> Nothing
          in case memptyIsAll, appendExprMb >>= classifyAppend of
            Just false, Just false -> Just false
            Just true, Just true -> Just true
            _, _ -> Nothing
        _, _ -> Nothing
    _ -> Nothing

  deref env e = case stripWrappers e of
    NeutralExpr (Local _ lvl) -> case Map.lookup (unwrap lvl) env of
      Just v -> v
      Nothing -> e
    other -> other

  peelLocalRef localEnv e = case stripWrappers e of
    NeutralExpr (Let _ lvl v b) -> peelLocalRef (Map.insert (unwrap lvl) v localEnv) b
    NeutralExpr (Local _ lvl) -> case Map.lookup (unwrap lvl) localEnv of
      Just v -> peelLocalRef localEnv v
      Nothing -> Just (unwrap lvl)
    _ -> Nothing

  extractTwoParams e = case stripWrappers e of
    NeutralExpr (Abs ps body) -> case NEA.toArray ps of
      [ Tuple _ l1, Tuple _ l2 ] -> Just { l1: unwrap l1, l2: unwrap l2, body }
      [ Tuple _ l1 ] -> case stripWrappers body of
        NeutralExpr (Abs ps2 body2) -> case NEA.toArray ps2 of
          [ Tuple _ l2 ] -> Just { l1: unwrap l1, l2: unwrap l2, body: body2 }
          _ -> Nothing
        _ -> Nothing
      _ -> Nothing
    NeutralExpr (UncurriedAbs ps body) -> case ps of
      [ Tuple _ l1, Tuple _ l2 ] -> Just { l1: unwrap l1, l2: unwrap l2, body }
      _ -> Nothing
    _ -> Nothing

  classifyAppend fnExpr = case extractTwoParams fnExpr of
    Nothing -> Nothing
    Just { l1, l2, body } ->
      let checkBody localEnv b = case stripWrappers b of
            NeutralExpr (Let _ lvl v inner) -> checkBody (Map.insert (unwrap lvl) v localEnv) inner
            NeutralExpr (PrimOp (Op2 OpBooleanOr a c))
              | peelLocalRef localEnv a == Just l1 && peelLocalRef localEnv c == Just l2 -> Just false
            NeutralExpr (PrimOp (Op2 OpBooleanAnd a c))
              | peelLocalRef localEnv a == Just l1 && peelLocalRef localEnv c == Just l2 -> Just true
            NeutralExpr (App opFn opArgs)
              | [ a, c ] <- NEA.toArray opArgs
              , peelLocalRef localEnv a == Just l1 && peelLocalRef localEnv c == Just l2 ->
                  if isVarIn currentMod "Data.HeytingAlgebra" "boolDisj" opFn then Just false
                  else if isVarIn currentMod "Data.HeytingAlgebra" "boolConj" opFn then Just true
                  else Nothing
            _ -> Nothing
      in checkBody Map.empty body

matchAnyAllList :: String -> NeutralExpr -> Array NeutralExpr -> Maybe { isAll :: Boolean, pred :: NeutralExpr, list :: NeutralExpr }
matchAnyAllList currentMod fn args = case stripWrappers fn, args of
  NeutralExpr (Accessor dict (GetProp "foldMap")), [ monDict, pred, list ]
    | isVarIn currentMod "Data.List.Types" "foldableList" dict
    , Just isAll <- classifyBoolFoldMapMonoid currentMod monDict ->
        Just { isAll, pred, list }
  _, [ foldDict, monDict, pred, list ]
    | (isVarIn currentMod "Data.Foldable" "foldMap" fn
        || isVarIn currentMod "Data.Foldable" "foldMapDefaultR" fn
        || isVarIn currentMod "Data.Foldable" "foldMapDefaultL" fn)
    , isVarIn currentMod "Data.List.Types" "foldableList" foldDict
    , Just isAll <- classifyBoolFoldMapMonoid currentMod monDict ->
        Just { isAll, pred, list }
  _, [ foldDict, haDict, pred, list ]
    | isVarIn currentMod "Data.Foldable" "any" fn
    , isVarIn currentMod "Data.List.Types" "foldableList" foldDict
    , isVarIn currentMod "Data.HeytingAlgebra" "heytingAlgebraBoolean" haDict ->
        Just { isAll: false, pred, list }
  _, [ foldDict, haDict, pred, list ]
    | isVarIn currentMod "Data.Foldable" "all" fn
    , isVarIn currentMod "Data.List.Types" "foldableList" foldDict
    , isVarIn currentMod "Data.HeytingAlgebra" "heytingAlgebraBoolean" haDict ->
        Just { isAll: true, pred, list }
  _, _ -> Nothing

matchFoldlList :: String -> NeutralExpr -> Array NeutralExpr -> Maybe { foldFn :: NeutralExpr, init :: NeutralExpr, list :: NeutralExpr }
matchFoldlList currentMod fn args = case stripWrappers fn, args of
  NeutralExpr (Accessor dict (GetProp "foldl")), [ foldFn, init, list ]
    | isVarIn currentMod "Data.List.Types" "foldableList" dict ->
        Just { foldFn, init, list }
  _, [ dict, foldFn, init, list ]
    | isVarIn currentMod "Data.Foldable" "foldl" fn
    , isVarIn currentMod "Data.List.Types" "foldableList" dict ->
        Just { foldFn, init, list }
  _, _ -> Nothing

matchListIntrinsicCall :: String -> Boolean -> Boolean -> NeutralExpr -> Array NeutralExpr -> Maybe ListCall
matchListIntrinsicCall currentMod hasListTypes hasListMod fn args
  | not hasListTypes = Nothing
  | Just { isAll, pred, list } <- matchAnyAllList currentMod fn args =
      Just (ListAnyAll { isAll, pred, list })
  | isVarIn currentMod "Data.Array" "fromFoldable" fn
  , [ foldDict, list ] <- args
  , isVarIn currentMod "Data.List.Types" "foldableList" foldDict =
      case stripWrappers list of
        NeutralExpr (App rfn rargs)
          | isVarIn currentMod "Data.List" "reverse" rfn
          , [ inner ] <- NEA.toArray rargs ->
              Just (ListToArray { list: inner, reversed: true })
        _ -> Just (ListToArray { list, reversed: false })
  | Just { foldFn, init, list } <- matchFoldlList currentMod fn args =
      case stripWrappers list of
        NeutralExpr (App zfn zargs)
          | isVarIn currentMod "Data.List" "zipWith" zfn
          , [ zipFn, left, right ] <- NEA.toArray zargs ->
              case stripWrappers right of
                NeutralExpr (App rfn rargs)
                  | isVarIn currentMod "Data.List" "reverse" rfn
                  , [ revArg ] <- NEA.toArray rargs
                  , Just lName <- localIdentName left
                  , Just rName <- localIdentName revArg
                  , lName == rName ->
                      Just (ListFoldlZipReverseSelf { foldFn, init, zipFn, list: left })
                _ -> Just (ListFoldlZip { foldFn, init, zipFn, left, right })
        _ -> Just (ListFoldl { foldFn, init, list })
  | not hasListMod = Nothing
  | otherwise = case stripWrappers fn of
      NeutralExpr (Var (Qualified mbMod (Ident nm))) ->
        let modUnder = case mbMod of
              Just (ModuleName mn) -> String.replaceAll (Pattern ".") (Replacement "_") mn
              Nothing -> currentMod
        in case modUnder, nm, args of
          "Data_List", "length", [ list ] ->
            Just (ListLength { list })
          "Data_List", "sortBy", [ cmp, list ] ->
            Just (ListSortBy { cmpKind: classifyListCmp currentMod cmp, cmp, list })
          "Data_List", "groupBy", [ eq, list ] ->
            case stripWrappers list of
              NeutralExpr (App sfn sargs)
                | isVarIn currentMod "Data.List" "sortBy" sfn
                , [ cmp, innerList ] <- NEA.toArray sargs ->
                    Just (ListSortGroupBy { cmpKind: classifyListCmp currentMod cmp, cmp, eqKind: classifyListEq currentMod eq, eq, list: innerList })
              _ ->
                Just (ListGroupBy { eqKind: classifyListEq currentMod eq, eq, list })
          _, _, _ -> Nothing
      _ -> Nothing

isListMapFn :: String -> Set String -> NeutralExpr -> Boolean
isListMapFn currentMod localMapAliases expr = case stripWrappers expr of
  NeutralExpr (Var (Qualified mbMod (Ident nm))) -> case mbMod of
    Just (ModuleName "Data.List.Types") -> nm == "listMap"
    Just (ModuleName mn) ->
      String.replaceAll (Pattern ".") (Replacement "_") mn == currentMod && Set.member nm localMapAliases
    Nothing ->
      (currentMod == "Data_List_Types" && nm == "listMap") || Set.member nm localMapAliases
  NeutralExpr (Accessor dict (GetProp "map")) ->
    isVarIn currentMod "Data.List.Types" "functorList" dict
  _ -> false

isListFilterFn :: String -> Set String -> NeutralExpr -> Boolean
isListFilterFn currentMod localFilterAliases expr = case stripWrappers expr of
  NeutralExpr (Var (Qualified mbMod (Ident nm))) -> case mbMod of
    Just (ModuleName "Data.List") -> nm == "filter"
    Just (ModuleName mn) ->
      String.replaceAll (Pattern ".") (Replacement "_") mn == currentMod && Set.member nm localFilterAliases
    Nothing ->
      (currentMod == "Data_List" && nm == "filter") || Set.member nm localFilterAliases
  _ -> false

-- Peel nested `map f (filter p ... xs)` into innermost-first transforms so
-- list folds/zips can stream them in a single pass with zero intermediate Cons.
peelListTransforms :: String -> Set String -> Set String -> NeutralExpr -> { source :: NeutralExpr, transforms :: Array ListTransform }
peelListTransforms currentMod localMapAliases localFilterAliases = go
  where
  go expr = case stripWrappers expr of
    NeutralExpr (App fn args) -> case NEA.toArray args of
      [ f, xs ]
        | isListMapFn currentMod localMapAliases fn ->
            let inner = go xs
            in { source: inner.source, transforms: Array.snoc inner.transforms (ListTransformMap f) }
        | isListFilterFn currentMod localFilterAliases fn ->
            let inner = go xs
            in { source: inner.source, transforms: Array.snoc inner.transforms (ListTransformFilter f) }
      [ dict, f, xs ]
        | isVarIn currentMod "Data.Functor" "map" fn
        , isVarIn currentMod "Data.List.Types" "functorList" dict ->
            let inner = go xs
            in { source: inner.source, transforms: Array.snoc inner.transforms (ListTransformMap f) }
      _ -> { source: expr, transforms: [] }

    _ -> { source: expr, transforms: [] }

resolveModUnder :: String -> Maybe ModuleName -> String
resolveModUnder currentMod = case _ of
  Just (ModuleName mn) -> String.replaceAll (Pattern ".") (Replacement "_") mn
  Nothing -> currentMod

matchAnyListCons :: String -> NeutralExpr -> Maybe { adtMod :: String, adtType :: String, consCtor :: String, head :: NeutralExpr, tail :: NeutralExpr }
matchAnyListCons currentMod expr = case stripWrappers expr of
  NeutralExpr (CtorSaturated (Qualified mbMod _) _ (ProperName tyNm) (Ident consNm) [ Tuple _ head, Tuple _ tail ]) ->
    Just { adtMod: resolveModUnder currentMod mbMod, adtType: tyNm, consCtor: consNm, head, tail }
  _ -> Nothing

matchAnyListNil :: String -> String -> String -> NeutralExpr -> Maybe String
matchAnyListNil currentMod adtMod adtType expr = case stripWrappers expr of
  NeutralExpr (CtorSaturated (Qualified mbMod _) _ (ProperName tyNm) (Ident nilNm) [])
    | resolveModUnder currentMod mbMod == adtMod && tyNm == adtType -> Just nilNm
  NeutralExpr (Var (Qualified mbMod (Ident nilNm)))
    | resolveModUnder currentMod mbMod == adtMod && adtMod == "Data_List_Types" && adtType == "List" && nilNm == "Nil" -> Just nilNm
  _ -> Nothing

peelConsSeedFor :: String -> String -> String -> String -> NeutralExpr -> Maybe { nilCtor :: String, elems :: Array NeutralExpr }
peelConsSeedFor currentMod adtMod adtType consCtor = go []
  where
  go acc expr = case matchAnyListNil currentMod adtMod adtType expr of
    Just nilCtor -> Just { nilCtor, elems: Array.reverse acc }
    Nothing -> case matchAnyListCons currentMod expr of
      Just c | c.adtMod == adtMod && c.adtType == adtType && c.consCtor == consCtor && Array.length acc < 8 ->
        go (Array.snoc acc c.head) c.tail
      _ -> Nothing
