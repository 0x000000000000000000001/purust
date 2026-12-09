module Purust.ListIntrinsics
  ( ListOrdKind(..)
  , ListEqKind(..)
  , ListCall(..)
  , ListTransform(..)
  , TcoListProducer
  , TcoListConsumer
  , MatchedListProducer
  , hasStandardListAdt
  , emitListTypesRuntimeHelpers
  , emitListRuntimeHelpers
  , overrideListTypesBinding
  , overrideListBinding
  , matchListIntrinsicCall
  , peelListTransforms
  , analyzeTcoListProducer
  , analyzeTcoListConsumer
  , matchListProducerExpr
  ) where

import Prelude

import Data.Array as Array
import Data.Array.NonEmpty as NEA
import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe)
import Data.Newtype (unwrap)
import Data.Set (Set)
import Data.Set as Set
import Data.String as String
import Data.String.Pattern (Pattern(..), Replacement(..))
import Data.Tuple (Tuple(..))
import PureScript.Backend.Optimizer.CoreFn (DataDecl, Ident(..), Literal(..), ModuleName(..), Prop(..), ProperName(..), Qualified(..))
import PureScript.Backend.Optimizer.Semantics (NeutralExpr(..))
import PureScript.Backend.Optimizer.Syntax (BackendAccessor(..), BackendOperator(..), BackendOperator1(..), BackendSyntax(..), Level(..), Pair(..))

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
stripWrappers (NeutralExpr (Typed _ inner)) = stripWrappers inner
stripWrappers (NeutralExpr (TypeApp inner _)) = stripWrappers inner
stripWrappers expr = expr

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

extractAllLeadingParams :: NeutralExpr -> Tuple (Array String) NeutralExpr
extractAllLeadingParams = go []
  where
  paramName (Tuple mbId lvl) = case mbId of
    Just (Ident n) -> n
    Nothing -> "lvl_" <> show (unwrap lvl)
  go acc expr = case stripWrappers expr of
    NeutralExpr (Abs ps body) ->
      go (acc <> map paramName (NEA.toArray ps)) body
    NeutralExpr (UncurriedAbs ps body) | not (Array.null ps) ->
      go (acc <> map paramName ps) body
    _ -> Tuple acc expr

exprMentionsLocal :: String -> NeutralExpr -> Boolean
exprMentionsLocal target = go
  where
  go (NeutralExpr syn) = case syn of
    Local (Just (Ident n)) _ -> n == target
    Local Nothing lvl -> ("lvl_" <> show (unwrap lvl)) == target
    Typed _ inner -> go inner
    TypeApp inner _ -> go inner
    App f args -> go f || Array.any go (NEA.toArray args)
    UncurriedApp f args -> go f || Array.any go args
    PrimOp (Op1 _ a) -> go a
    PrimOp (Op2 _ a b) -> go a || go b
    Branch brs def -> Array.any (\(Pair c b) -> go c || go b) (NEA.toArray brs) || go def
    Let mbId _ v b ->
      let nm = fromMaybe "" (map unwrap mbId)
      in go v || (nm /= target && go b)
    LetRec _ bs b ->
      let shadowed = Array.any (\(Tuple (Ident n) _) -> n == target) (NEA.toArray bs)
      in not shadowed && (Array.any (\(Tuple _ v) -> go v) (NEA.toArray bs) || go b)
    Abs ps b ->
      let shadowed = Array.any (\(Tuple mbId _) -> map unwrap mbId == Just target) (NEA.toArray ps)
      in not shadowed && go b
    UncurriedAbs ps b ->
      let shadowed = Array.any (\(Tuple mbId _) -> map unwrap mbId == Just target) ps
      in not shadowed && go b
    CtorSaturated _ _ _ _ fs -> Array.any (\(Tuple _ v) -> go v) fs
    Lit (LitArray xs) -> Array.any go xs
    Lit (LitRecord fs) -> Array.any (\(Prop _ v) -> go v) fs
    Accessor base _ -> go base
    Update base fs -> go base || Array.any (\(Prop _ v) -> go v) fs
    EffectPure a -> go a
    EffectBind mbId _ v b ->
      let nm = fromMaybe "" (map unwrap mbId)
      in go v || (nm /= target && go b)
    EffectDefer a -> go a
    _ -> false

localRawName :: NeutralExpr -> Maybe String
localRawName expr = case stripWrappers expr of
  NeutralExpr (Local (Just (Ident n)) _) -> Just n
  NeutralExpr (Local Nothing lvl) -> Just ("lvl_" <> show (unwrap lvl))
  _ -> Nothing

matchDirectSelfCall :: String -> String -> Int -> NeutralExpr -> Maybe (Array NeutralExpr)
matchDirectSelfCall currentMod rawName arity expr = case stripWrappers expr of
  NeutralExpr (App fn args) | NEA.length args == arity ->
    let argsArr = NEA.toArray args
    in case stripWrappers fn of
      NeutralExpr (Var (Qualified mbMod (Ident nm)))
        | nm == rawName -> case mbMod of
            Nothing -> Just argsArr
            Just (ModuleName mn) | String.replaceAll (Pattern ".") (Replacement "_") mn == currentMod -> Just argsArr
            _ -> Nothing
      _ -> Nothing
  _ -> Nothing

analyzeTcoListProducer :: String -> String -> NeutralExpr -> Maybe TcoListProducer
analyzeTcoListProducer currentMod rawName expr =
  let
    Tuple params body = extractAllLeadingParams expr
    arity = Array.length params
    fullName = currentMod <> "_" <> rawName
  in if arity < 2 || Array.length (Array.nub params) /= arity then Nothing
     else case stripWrappers body of
       NeutralExpr (Branch brs def) -> case NEA.toArray brs of
         [ Pair cond arm1 ] ->
           let
             tryArm stopWhenTrue baseArm recArm = do
               accParam <- localRawName baseArm
               accIndex <- Array.findIndex (_ == accParam) params
               recArgs <- matchDirectSelfCall currentMod rawName arity recArm
               accNext <- Array.index recArgs accIndex
               cInfo <- matchAnyListCons currentMod accNext
               if localRawName cInfo.tail /= Just accParam then Nothing
               else
                 let
                   statePairs = Array.mapMaybe (\(Tuple idx p) -> if idx == accIndex then Nothing else Just (Tuple idx p)) (Array.mapWithIndex Tuple params)
                   stateIndices = map (\(Tuple idx _) -> idx) statePairs
                   stateParams = map (\(Tuple _ p) -> p) statePairs
                   nextStates = Array.mapMaybe (\idx -> Array.index recArgs idx) stateIndices
                 in if Array.length nextStates /= Array.length stateParams
                     || exprMentionsLocal accParam cond
                     || exprMentionsLocal accParam cInfo.head
                     || Array.any (exprMentionsLocal accParam) nextStates
                    then Nothing
                    else Just { fullName, adtMod: cInfo.adtMod, adtType: cInfo.adtType, consCtor: cInfo.consCtor, stateParams, stateIndices, accIndex, accParam, cond, stopWhenTrue, elemExpr: cInfo.head, nextStates }
           in case tryArm true arm1 def of
             Just p -> Just p
             Nothing -> tryArm false def arm1
         _ -> Nothing
       _ -> Nothing

analyzeTcoListConsumer :: String -> String -> NeutralExpr -> Maybe TcoListConsumer
analyzeTcoListConsumer currentMod rawName expr =
  let
    Tuple params body = extractAllLeadingParams expr
    arity = Array.length params
    fullName = currentMod <> "_" <> rawName
    extractTag expr' = case stripWrappers expr' of
      NeutralExpr (PrimOp (Op1 (OpIsTag (Qualified mbMod (Ident c))) t)) ->
        localRawName t <#> \target -> { adtMod: resolveModUnder currentMod mbMod, ctor: c, target }
      _ -> Nothing
    extractListField fi target expr' = case stripWrappers expr' of
      NeutralExpr (Accessor base (GetCtorField (Qualified mbMod _) _ (ProperName tyNm) (Ident cNm) _ idx))
        | idx == fi && localRawName base == Just target ->
            Just { adtMod: resolveModUnder currentMod mbMod, adtType: tyNm, consCtor: cNm }
      _ -> Nothing
    isListField adtMod adtType consCtor fi target expr' = case extractListField fi target expr' of
      Just f -> f.adtMod == adtMod && f.adtType == adtType && f.consCtor == consCtor
      Nothing -> false
    headVar = "__defor_hd"
    rewriteHead adtMod adtType consCtor target = go
      where
      go e@(NeutralExpr syn) = case syn of
        Typed ty inner
          | isListField adtMod adtType consCtor 0 target inner -> NeutralExpr (Typed ty (NeutralExpr (Local (Just (Ident headVar)) (Level (-1)))))
          | otherwise -> NeutralExpr (Typed ty (go inner))
        TypeApp inner ty -> NeutralExpr (TypeApp (go inner) ty)
        Accessor _ (GetCtorField _ _ _ _ _ _)
          | isListField adtMod adtType consCtor 0 target e -> NeutralExpr (Local (Just (Ident headVar)) (Level (-1)))
        App f args -> NeutralExpr (App (go f) (map go args))
        UncurriedApp f args -> NeutralExpr (UncurriedApp (go f) (map go args))
        PrimOp (Op1 op a) -> NeutralExpr (PrimOp (Op1 op (go a)))
        PrimOp (Op2 op a b) -> NeutralExpr (PrimOp (Op2 op (go a) (go b)))
        Branch brs def -> NeutralExpr (Branch (map (\(Pair c b) -> Pair (go c) (go b)) brs) (go def))
        Let mbId lvl v b ->
          let nm = fromMaybe "" (map unwrap mbId)
          in if nm == target then NeutralExpr (Let mbId lvl (go v) b)
             else NeutralExpr (Let mbId lvl (go v) (go b))
        CtorSaturated q t p c fs -> NeutralExpr (CtorSaturated q t p c (map (\(Tuple k v) -> Tuple k (go v)) fs))
        Lit (LitArray xs) -> NeutralExpr (Lit (LitArray (map go xs)))
        Lit (LitRecord fs) -> NeutralExpr (Lit (LitRecord (map (\(Prop k v) -> Prop k (go v)) fs)))
        Accessor base acc -> NeutralExpr (Accessor (go base) acc)
        _ -> e
  in if arity < 1 || Array.length (Array.nub params) /= arity then Nothing
     else case stripWrappers body of
       NeutralExpr (Branch brs _) -> case NEA.toArray brs of
         [ Pair c1 b1, Pair c2 b2 ] ->
           let
             tryOrder nilCond nilArm consCond consArm = do
               nilTag <- extractTag nilCond
               consTag <- extractTag consCond
               if nilTag.target /= consTag.target || nilTag.adtMod /= consTag.adtMod || nilTag.ctor == consTag.ctor then Nothing else do
                 let listParam = nilTag.target
                 listIndex <- Array.findIndex (_ == listParam) params
                 if exprMentionsLocal listParam nilArm then Nothing else do
                   recArgs <- matchDirectSelfCall currentMod rawName arity consArm
                   tailArg <- Array.index recArgs listIndex
                   tailField <- extractListField 1 listParam tailArg
                   if tailField.adtMod /= consTag.adtMod || tailField.consCtor /= consTag.ctor then Nothing else
                     let
                       accPairs = Array.mapMaybe (\(Tuple idx p) -> if idx == listIndex then Nothing else Just (Tuple idx p)) (Array.mapWithIndex Tuple params)
                       accIndices = map (\(Tuple idx _) -> idx) accPairs
                       accParams = map (\(Tuple _ p) -> p) accPairs
                       rawNextAccs = Array.mapMaybe (\idx -> Array.index recArgs idx) accIndices
                       nextAccs = map (rewriteHead tailField.adtMod tailField.adtType tailField.consCtor listParam) rawNextAccs
                     in if Array.length nextAccs /= Array.length accParams
                         || Array.any (exprMentionsLocal listParam) nextAccs
                        then Nothing
                        else Just { fullName, adtMod: tailField.adtMod, adtType: tailField.adtType, nilCtor: nilTag.ctor, consCtor: tailField.consCtor, accParams, accIndices, listIndex, listParam, nilExpr: nilArm, headVar, nextAccs }
           in case tryOrder c1 b1 c2 b2 of
             Just c -> Just c
             Nothing -> tryOrder c2 b2 c1 b1
         _ -> Nothing
       _ -> Nothing

matchListProducerExpr :: String -> Map String TcoListProducer -> NeutralExpr -> Maybe MatchedListProducer
matchListProducerExpr currentMod producers = go
  where
  matchCall expr = case stripWrappers expr of
    NeutralExpr (App fn args) -> case stripWrappers fn of
      NeutralExpr (Var (Qualified mbMod (Ident nm))) ->
        let
          modUnder = resolveModUnder currentMod mbMod
          fullName = modUnder <> "_" <> nm
          argsArr = NEA.toArray args
        in do
          prod <- Map.lookup fullName producers
          if Array.length argsArr /= Array.length prod.stateParams + 1 then Nothing else do
            accArg <- Array.index argsArr prod.accIndex
            seed <- peelConsSeedFor currentMod prod.adtMod prod.adtType prod.consCtor accArg
            let initStates = Array.mapMaybe (\idx -> Array.index argsArr idx) prod.stateIndices
            if Array.length initStates /= Array.length prod.stateParams then Nothing
            else Just { producer: prod, nilCtor: seed.nilCtor, initStates, seedElems: seed.elems, skipCond: Nothing }
      _ -> Nothing
    _ -> Nothing
  go expr = case matchCall expr of
    Just m -> Just m
    Nothing -> case stripWrappers expr of
      NeutralExpr (Branch brs def) -> case NEA.toArray brs of
        [ Pair cond arm1 ]
          | Just m <- matchCall def
          , matchAnyListNil currentMod m.producer.adtMod m.producer.adtType arm1 == Just m.nilCtor ->
              Just (m { skipCond = Just { cond, skipWhenTrue: true } })
          | Just m <- matchCall arm1
          , matchAnyListNil currentMod m.producer.adtMod m.producer.adtType def == Just m.nilCtor ->
              Just (m { skipCond = Just { cond, skipWhenTrue: false } })
        _ -> Nothing
      _ -> Nothing

overrideListTypesBinding :: String -> Array String -> Maybe String
overrideListTypesBinding rawName params = case rawName, params of
  "listMap", [ pF, pXs ] -> Just $
    "{ let __lf = " <> pF <> "; crate::__purust_list_map_by(&|__x| __lf(__x), " <> pXs <> ") }"
  _, _ -> Nothing

overrideListBinding :: String -> Array String -> Maybe String
overrideListBinding rawName params = case rawName, params of
  "length", [ pXs ] -> Just $
    "crate::__purust_list_length(" <> pXs <> ".as_ref())"
  "reverse", [ pXs ] -> Just $
    "crate::__purust_list_reverse(" <> pXs <> ")"
  "filter", [ pPred, pXs ] -> Just $
    "{ let __lp = " <> pPred <> "; crate::__purust_list_filter_by(&|__x: &crate::UnknownType| __lp(__x.clone()), " <> pXs <> ") }"
  "sortBy", [ pCmp, pXs ] -> Just $
    "{ let __lc = " <> pCmp <> "; crate::__purust_list_sort_by(|__a: &crate::UnknownType, __b: &crate::UnknownType| match __lc(__a.clone(), __b.clone()) { Purs_Data_Ordering::Ordering::LT => std::cmp::Ordering::Less, Purs_Data_Ordering::Ordering::EQ => std::cmp::Ordering::Equal, Purs_Data_Ordering::Ordering::GT => std::cmp::Ordering::Greater }, " <> pXs <> ") }"
  "groupBy", [ pEq, pXs ] -> Just $
    "{ let __le = " <> pEq <> "; crate::__purust_list_group_by(|__a: &crate::UnknownType, __b: &crate::UnknownType| __le(__a.clone(), __b.clone()), " <> pXs <> ".as_ref()) }"
  "zipWith", [ pF, pA, pB ] -> Just $
    "{ let __lf = " <> pF <> "; crate::__purust_list_zip_with_by(|__a: &crate::UnknownType, __b: &crate::UnknownType| __lf(__a.clone(), __b.clone()), " <> pA <> ".as_ref(), " <> pB <> ".as_ref()) }"
  _, _ -> Nothing

emitListTypesRuntimeHelpers :: String
emitListTypesRuntimeHelpers =
  String.joinWith "\n"
    [ "// Native runtime helpers for Data.List.Types (ABI-compatible with List enum)."
    , "#[inline(always)]"
    , "pub fn __purust_list_nil() -> std::rc::Rc<crate::List> {"
    , "    std::thread_local! { static NIL: std::rc::Rc<crate::List> = std::rc::Rc::new(crate::List::Nil); }"
    , "    NIL.with(std::rc::Rc::clone)"
    , "}"
    , ""
    , "#[inline]"
    , "pub fn __purust_list_map_by<F: Fn(crate::UnknownType) -> crate::UnknownType>("
    , "    f: &F,"
    , "    mut xs: std::rc::Rc<crate::List>,"
    , ") -> std::rc::Rc<crate::List> {"
    , "    if std::rc::Rc::strong_count(&xs) == 1 {"
    , "        let mut cur: &mut std::rc::Rc<crate::List> = &mut xs;"
    , "        loop {"
    , "            if std::rc::Rc::strong_count(cur) == 1 {"
    , "                match std::rc::Rc::get_mut(cur).unwrap() {"
    , "                    crate::List::Nil => return xs,"
    , "                    crate::List::Cons(h, t) => {"
    , "                        let old_h = std::mem::replace(h, purust_core::Value::Unit);"
    , "                        *h = f(old_h);"
    , "                        cur = t;"
    , "                    }"
    , "                }"
    , "            } else {"
    , "                let mut tail_vals: Vec<crate::UnknownType> = Vec::new();"
    , "                let mut r: &crate::List = cur.as_ref();"
    , "                while let crate::List::Cons(ref h, ref t) = *r {"
    , "                    tail_vals.push(f(h.clone()));"
    , "                    r = t.as_ref();"
    , "                }"
    , "                let mut acc = __purust_list_nil();"
    , "                for v in tail_vals.into_iter().rev() {"
    , "                    acc = std::rc::Rc::new(crate::List::Cons(v, acc));"
    , "                }"
    , "                *cur = acc;"
    , "                return xs;"
    , "            }"
    , "        }"
    , "    }"
    , "    let mut vals: Vec<crate::UnknownType> = Vec::new();"
    , "    let mut cur: &crate::List = xs.as_ref();"
    , "    while let crate::List::Cons(ref h, ref t) = *cur {"
    , "        vals.push(f(h.clone()));"
    , "        cur = t.as_ref();"
    , "    }"
    , "    let mut acc = __purust_list_nil();"
    , "    for v in vals.into_iter().rev() {"
    , "        acc = std::rc::Rc::new(crate::List::Cons(v, acc));"
    , "    }"
    , "    acc"
    , "}"
    , ""
    ]

emitListRuntimeHelpers :: String
emitListRuntimeHelpers =
  String.joinWith "\n"
    [ "// Native runtime helpers for Data.List (ABI-compatible with Purs_Data_List_Types::List)."
    , "#[inline(always)]"
    , "fn __purust_list_nil_local() -> std::rc::Rc<Purs_Data_List_Types::List> {"
    , "    std::thread_local! { static NIL: std::rc::Rc<Purs_Data_List_Types::List> = std::rc::Rc::new(Purs_Data_List_Types::List::Nil); }"
    , "    NIL.with(std::rc::Rc::clone)"
    , "}"
    , ""
    , "#[inline]"
    , "pub fn __purust_list_length(mut cur: &Purs_Data_List_Types::List) -> i64 {"
    , "    let mut n: i64 = 0;"
    , "    while let Purs_Data_List_Types::List::Cons(_, ref t) = *cur {"
    , "        n = (n as i32).wrapping_add(1) as i64;"
    , "        cur = t.as_ref();"
    , "    }"
    , "    n"
    , "}"
    , ""
    , "#[inline]"
    , "pub fn __purust_list_reverse(mut xs: std::rc::Rc<Purs_Data_List_Types::List>) -> std::rc::Rc<Purs_Data_List_Types::List> {"
    , "    let mut acc = __purust_list_nil_local();"
    , "    while let std::option::Option::Some(slot) = std::rc::Rc::get_mut(&mut xs) {"
    , "        match slot {"
    , "            Purs_Data_List_Types::List::Nil => return acc,"
    , "            Purs_Data_List_Types::List::Cons(_, t) => {"
    , "                let next = std::mem::replace(t, acc);"
    , "                acc = xs;"
    , "                xs = next;"
    , "            }"
    , "        }"
    , "    }"
    , "    let mut cur: &Purs_Data_List_Types::List = xs.as_ref();"
    , "    while let Purs_Data_List_Types::List::Cons(ref h, ref t) = *cur {"
    , "        acc = std::rc::Rc::new(Purs_Data_List_Types::List::Cons(h.clone(), acc));"
    , "        cur = t.as_ref();"
    , "    }"
    , "    acc"
    , "}"
    , ""
    , "#[inline]"
    , "pub fn __purust_list_filter_by<P: Fn(&crate::UnknownType) -> bool>("
    , "    pred: &P,"
    , "    mut xs: std::rc::Rc<Purs_Data_List_Types::List>,"
    , ") -> std::rc::Rc<Purs_Data_List_Types::List> {"
    , "    let mut kept: Vec<crate::UnknownType> = Vec::new();"
    , "    while let std::option::Option::Some(slot) = std::rc::Rc::get_mut(&mut xs) {"
    , "        match std::mem::replace(slot, Purs_Data_List_Types::List::Nil) {"
    , "            Purs_Data_List_Types::List::Nil => {"
    , "                let mut acc = __purust_list_nil_local();"
    , "                for v in kept.into_iter().rev() {"
    , "                    acc = std::rc::Rc::new(Purs_Data_List_Types::List::Cons(v, acc));"
    , "                }"
    , "                return acc;"
    , "            }"
    , "            Purs_Data_List_Types::List::Cons(h, t) => {"
    , "                if pred(&h) { kept.push(h); }"
    , "                xs = t;"
    , "            }"
    , "        }"
    , "    }"
    , "    let mut cur: &Purs_Data_List_Types::List = xs.as_ref();"
    , "    while let Purs_Data_List_Types::List::Cons(ref h, ref t) = *cur {"
    , "        if pred(h) { kept.push(h.clone()); }"
    , "        cur = t.as_ref();"
    , "    }"
    , "    let mut acc = __purust_list_nil_local();"
    , "    for v in kept.into_iter().rev() {"
    , "        acc = std::rc::Rc::new(Purs_Data_List_Types::List::Cons(v, acc));"
    , "    }"
    , "    acc"
    , "}"
    , ""
    , "#[inline]"
    , "pub fn __purust_list_sort_by<C: Fn(&crate::UnknownType, &crate::UnknownType) -> std::cmp::Ordering>("
    , "    cmp: C,"
    , "    mut xs: std::rc::Rc<Purs_Data_List_Types::List>,"
    , ") -> std::rc::Rc<Purs_Data_List_Types::List> {"
    , "    let mut items: Vec<crate::UnknownType> = Vec::new();"
    , "    while let std::option::Option::Some(slot) = std::rc::Rc::get_mut(&mut xs) {"
    , "        match std::mem::replace(slot, Purs_Data_List_Types::List::Nil) {"
    , "            Purs_Data_List_Types::List::Nil => {"
    , "                items.sort_by(|a, b| cmp(a, b));"
    , "                let mut acc = __purust_list_nil_local();"
    , "                for v in items.into_iter().rev() {"
    , "                    acc = std::rc::Rc::new(Purs_Data_List_Types::List::Cons(v, acc));"
    , "                }"
    , "                return acc;"
    , "            }"
    , "            Purs_Data_List_Types::List::Cons(h, t) => {"
    , "                items.push(h);"
    , "                xs = t;"
    , "            }"
    , "        }"
    , "    }"
    , "    let mut cur: &Purs_Data_List_Types::List = xs.as_ref();"
    , "    while let Purs_Data_List_Types::List::Cons(ref h, ref t) = *cur {"
    , "        items.push(h.clone());"
    , "        cur = t.as_ref();"
    , "    }"
    , "    items.sort_by(|a, b| cmp(a, b));"
    , "    let mut acc = __purust_list_nil_local();"
    , "    for v in items.into_iter().rev() {"
    , "        acc = std::rc::Rc::new(Purs_Data_List_Types::List::Cons(v, acc));"
    , "    }"
    , "    acc"
    , "}"
    , ""
    , "#[inline]"
    , "pub fn __purust_list_sort_int(mut xs: std::rc::Rc<Purs_Data_List_Types::List>) -> std::rc::Rc<Purs_Data_List_Types::List> {"
    , "    let mut items: Vec<i64> = Vec::new();"
    , "    let mut cur: &Purs_Data_List_Types::List = xs.as_ref();"
    , "    while let Purs_Data_List_Types::List::Cons(ref h, ref t) = *cur {"
    , "        items.push(h.unwrap_int());"
    , "        cur = t.as_ref();"
    , "    }"
    , "    drop(xs);"
    , "    items.sort_unstable();"
    , "    let mut acc = __purust_list_nil_local();"
    , "    for v in items.into_iter().rev() {"
    , "        acc = std::rc::Rc::new(Purs_Data_List_Types::List::Cons(purust_core::mk_int(v), acc));"
    , "    }"
    , "    acc"
    , "}"
    , ""
    , "#[inline]"
    , "pub fn __purust_list_drain_ints(xs: &Purs_Data_List_Types::List) -> Vec<i64> {"
    , "    let mut items: Vec<i64> = Vec::new();"
    , "    let mut cur: &Purs_Data_List_Types::List = xs;"
    , "    while let Purs_Data_List_Types::List::Cons(ref h, ref t) = *cur {"
    , "        items.push(h.unwrap_int());"
    , "        cur = t.as_ref();"
    , "    }"
    , "    items"
    , "}"
    , ""
    , "#[inline]"
    , "pub fn __purust_list_drain_vals(mut xs: std::rc::Rc<Purs_Data_List_Types::List>) -> Vec<crate::UnknownType> {"
    , "    let mut items: Vec<crate::UnknownType> = Vec::new();"
    , "    while let std::option::Option::Some(slot) = std::rc::Rc::get_mut(&mut xs) {"
    , "        match std::mem::replace(slot, Purs_Data_List_Types::List::Nil) {"
    , "            Purs_Data_List_Types::List::Nil => return items,"
    , "            Purs_Data_List_Types::List::Cons(h, t) => {"
    , "                items.push(h);"
    , "                xs = t;"
    , "            }"
    , "        }"
    , "    }"
    , "    let mut cur: &Purs_Data_List_Types::List = xs.as_ref();"
    , "    while let Purs_Data_List_Types::List::Cons(ref h, ref t) = *cur {"
    , "        items.push(h.clone());"
    , "        cur = t.as_ref();"
    , "    }"
    , "    items"
    , "}"
    , ""
    , "#[inline]"
    , "pub fn __purust_list_sort_group_int(xs: &Purs_Data_List_Types::List) -> std::rc::Rc<Purs_Data_List_Types::List> {"
    , "    let mut items = __purust_list_drain_ints(xs);"
    , "    items.sort_unstable();"
    , "    let mut groups: Vec<crate::UnknownType> = Vec::new();"
    , "    let mut i = 0usize;"
    , "    let n = items.len();"
    , "    while i < n {"
    , "        let head = items[i];"
    , "        let mut j = i + 1;"
    , "        while j < n && items[j] == head { j += 1; }"
    , "        let mut tail_list = __purust_list_nil_local();"
    , "        for k in (i + 1..j).rev() {"
    , "            tail_list = std::rc::Rc::new(Purs_Data_List_Types::List::Cons(purust_core::mk_int(items[k]), tail_list));"
    , "        }"
    , "        groups.push(purust_core::Value::ClassShared(std::rc::Rc::new(Purs_Data_NonEmpty::NonEmpty::NonEmpty(purust_core::mk_int(head), purust_core::Value::ClassShared(tail_list)))));"
    , "        i = j;"
    , "    }"
    , "    let mut acc = __purust_list_nil_local();"
    , "    for g in groups.into_iter().rev() {"
    , "        acc = std::rc::Rc::new(Purs_Data_List_Types::List::Cons(g, acc));"
    , "    }"
    , "    acc"
    , "}"
    , ""
    , "#[inline]"
    , "pub fn __purust_list_sort_group_by<C: Fn(&crate::UnknownType, &crate::UnknownType) -> std::cmp::Ordering, E: Fn(&crate::UnknownType, &crate::UnknownType) -> bool>("
    , "    cmp: C,"
    , "    eq: E,"
    , "    xs: std::rc::Rc<Purs_Data_List_Types::List>,"
    , ") -> std::rc::Rc<Purs_Data_List_Types::List> {"
    , "    let mut items = __purust_list_drain_vals(xs);"
    , "    items.sort_by(|a, b| cmp(a, b));"
    , "    let mut groups: Vec<crate::UnknownType> = Vec::new();"
    , "    let mut i = 0usize;"
    , "    let n = items.len();"
    , "    while i < n {"
    , "        let mut j = i + 1;"
    , "        while j < n && eq(&items[i], &items[j]) { j += 1; }"
    , "        let mut tail_list = __purust_list_nil_local();"
    , "        for k in (i + 1..j).rev() {"
    , "            tail_list = std::rc::Rc::new(Purs_Data_List_Types::List::Cons(items[k].clone(), tail_list));"
    , "        }"
    , "        groups.push(purust_core::Value::ClassShared(std::rc::Rc::new(Purs_Data_NonEmpty::NonEmpty::NonEmpty(items[i].clone(), purust_core::Value::ClassShared(tail_list)))));"
    , "        i = j;"
    , "    }"
    , "    let mut acc = __purust_list_nil_local();"
    , "    for g in groups.into_iter().rev() {"
    , "        acc = std::rc::Rc::new(Purs_Data_List_Types::List::Cons(g, acc));"
    , "    }"
    , "    acc"
    , "}"
    , ""
    , "#[inline]"
    , "pub fn __purust_list_group_by<E: Fn(&crate::UnknownType, &crate::UnknownType) -> bool>("
    , "    eq: E,"
    , "    mut cur: &Purs_Data_List_Types::List,"
    , ") -> std::rc::Rc<Purs_Data_List_Types::List> {"
    , "    let mut groups: Vec<crate::UnknownType> = Vec::new();"
    , "    let mut run: Vec<crate::UnknownType> = Vec::new();"
    , "    while let Purs_Data_List_Types::List::Cons(ref head, ref tail) = *cur {"
    , "        run.clear();"
    , "        let mut next: &Purs_Data_List_Types::List = tail.as_ref();"
    , "        while let Purs_Data_List_Types::List::Cons(ref x, ref t) = *next {"
    , "            if eq(head, x) {"
    , "                run.push(x.clone());"
    , "                next = t.as_ref();"
    , "            } else {"
    , "                break;"
    , "            }"
    , "        }"
    , "        let mut tail_list = __purust_list_nil_local();"
    , "        for v in run.drain(..).rev() {"
    , "            tail_list = std::rc::Rc::new(Purs_Data_List_Types::List::Cons(v, tail_list));"
    , "        }"
    , "        groups.push(purust_core::Value::ClassShared(std::rc::Rc::new(Purs_Data_NonEmpty::NonEmpty::NonEmpty(head.clone(), purust_core::Value::ClassShared(tail_list)))));"
    , "        cur = next;"
    , "    }"
    , "    let mut acc = __purust_list_nil_local();"
    , "    for g in groups.into_iter().rev() {"
    , "        acc = std::rc::Rc::new(Purs_Data_List_Types::List::Cons(g, acc));"
    , "    }"
    , "    acc"
    , "}"
    , ""
    , "#[inline]"
    , "pub fn __purust_list_zip_with_by<F: Fn(&crate::UnknownType, &crate::UnknownType) -> crate::UnknownType>("
    , "    f: F,"
    , "    mut a: &Purs_Data_List_Types::List,"
    , "    mut b: &Purs_Data_List_Types::List,"
    , ") -> std::rc::Rc<Purs_Data_List_Types::List> {"
    , "    let mut items: Vec<crate::UnknownType> = Vec::new();"
    , "    while let (Purs_Data_List_Types::List::Cons(ref ha, ref ta), Purs_Data_List_Types::List::Cons(ref hb, ref tb)) = (a, b) {"
    , "        items.push(f(ha, hb));"
    , "        a = ta.as_ref();"
    , "        b = tb.as_ref();"
    , "    }"
    , "    let mut acc = __purust_list_nil_local();"
    , "    for v in items.into_iter().rev() {"
    , "        acc = std::rc::Rc::new(Purs_Data_List_Types::List::Cons(v, acc));"
    , "    }"
    , "    acc"
    , "}"
    , ""
    ]
