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
import Data.Maybe (Maybe(..))
import Data.Set (Set)
import Data.Set as Set
import Data.String as String
import Data.String.Pattern (Pattern(..), Replacement(..))
import Data.Tuple (Tuple(..))
import PureScript.Backend.Optimizer.CoreFn (DataDecl, Ident(..), ModuleName(..), ProperName(..), Qualified(..))
import PureScript.Backend.Optimizer.Semantics (NeutralExpr(..))
import PureScript.Backend.Optimizer.Syntax (BackendAccessor(..), BackendSyntax(..))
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
