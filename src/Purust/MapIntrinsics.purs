-- | Ordered Map/Set intrinsic recognition, comparator extraction, and Rust runtime assembly.
module Purust.MapIntrinsics
  ( KeyOrd(..)
  , MapCall(..)
  , MapStream(..)
  , analyzeLocalOrdKinds
  , hasStandardMapAdt
  , emitMapRuntimeHelpers
  , overrideMapBinding
  , overrideMapUncurriedBinding
  , matchMapIntrinsicCall
  , matchMapStream
  , mapStreamDepth
  , extractOrdKind
  ) where

import Prelude

import Data.Array as Array
import Data.Array.NonEmpty as NEA
import Data.Foldable as Foldable
import Data.Map as Map
import Data.Maybe (Maybe(..))
import Data.String as String
import Data.String.Pattern (Pattern(..), Replacement(..))
import Data.Tuple (Tuple(..))
import PureScript.Backend.Optimizer.CoreFn (DataDecl, Ident(..), ModuleName(..), Qualified(..))
import PureScript.Backend.Optimizer.Semantics (NeutralExpr(..))
import PureScript.Backend.Optimizer.Syntax (BackendAccessor(..), BackendSyntax(..))
import Purust.Opt.IrHelpers (stripExpr)
import Purust.MapIntrinsics.AvlCore (avlCoreLines)
import Purust.MapIntrinsics.AvlMutate (avlMutateLines)
import Purust.MapIntrinsics.AvlAlter (avlAlterLines)
import Purust.MapIntrinsics.DenseIntWin (denseIntWinLines)
import Purust.MapIntrinsics.CowMaps (cowMapLines)
import Purust.MapIntrinsics.PairIntFlat (pairIntFlatLines)
import Purust.MapIntrinsics.CowMapOps (cowMapOpsLines)
import Purust.MapIntrinsics.CowMapMinMax (cowMapMinMaxLines)
import Purust.MapIntrinsics.CowMapStrOps (cowMapStrOpsLines)
import Purust.MapIntrinsics.LinearMaps (linearMapLines)
import Purust.MapIntrinsics.LinearStringMaps (linearStringMapLines)
import Purust.MapIntrinsics.AvlOps (avlOpsLines)
import Purust.MapIntrinsics.AvlVecOps (avlVecOpsLines)
import Purust.MapIntrinsics.FlatMaps (flatMapLines)
import Purust.MapIntrinsics.ScopedMaps (scopedMapLines)

data KeyOrd
  = OrdInt
  | OrdString
  | OrdNumber
  | OrdTupleIntStr
  | OrdTuple KeyOrd KeyOrd

derive instance eqKeyOrd :: Eq KeyOrd

data MapCall
  = MapLookup { ord :: NeutralExpr, keyKind :: Maybe KeyOrd, key :: NeutralExpr, map :: NeutralExpr }
  | MapMember { ord :: NeutralExpr, keyKind :: Maybe KeyOrd, key :: NeutralExpr, map :: NeutralExpr }
  | MapInsert { ord :: NeutralExpr, keyKind :: Maybe KeyOrd, key :: NeutralExpr, val :: NeutralExpr, map :: NeutralExpr }
  | MapInsertWith { ord :: NeutralExpr, keyKind :: Maybe KeyOrd, combine :: NeutralExpr, key :: NeutralExpr, val :: NeutralExpr, map :: NeutralExpr }
  | MapDelete { ord :: NeutralExpr, keyKind :: Maybe KeyOrd, key :: NeutralExpr, map :: NeutralExpr }
  | MapAlter { ord :: NeutralExpr, keyKind :: Maybe KeyOrd, alterFn :: NeutralExpr, key :: NeutralExpr, map :: NeutralExpr }
  | MapUnion { ord :: NeutralExpr, keyKind :: Maybe KeyOrd, left :: NeutralExpr, right :: NeutralExpr }
  | MapUnionWith { ord :: NeutralExpr, keyKind :: Maybe KeyOrd, combine :: NeutralExpr, left :: NeutralExpr, right :: NeutralExpr }
  | MapUnsafeUnionWith { cmpFn :: NeutralExpr, keyKind :: Maybe KeyOrd, combine :: NeutralExpr, left :: NeutralExpr, right :: NeutralExpr }
  | MapIntersection { ord :: NeutralExpr, keyKind :: Maybe KeyOrd, left :: NeutralExpr, right :: NeutralExpr }
  | MapIntersectionWith { ord :: NeutralExpr, keyKind :: Maybe KeyOrd, combine :: NeutralExpr, left :: NeutralExpr, right :: NeutralExpr }
  | MapUnsafeIntersectionWith { cmpFn :: NeutralExpr, keyKind :: Maybe KeyOrd, combine :: NeutralExpr, left :: NeutralExpr, right :: NeutralExpr }
  | MapDifference { ord :: NeutralExpr, keyKind :: Maybe KeyOrd, left :: NeutralExpr, right :: NeutralExpr }
  | MapUnsafeDifference { cmpFn :: NeutralExpr, keyKind :: Maybe KeyOrd, left :: NeutralExpr, right :: NeutralExpr }
  | MapFilterWithKey { pred :: NeutralExpr, map :: NeutralExpr }
  | MapFromFoldableArray { ord :: NeutralExpr, keyKind :: Maybe KeyOrd, arr :: NeutralExpr }
  | MapFromFoldableWithArray { ord :: NeutralExpr, keyKind :: Maybe KeyOrd, combine :: NeutralExpr, arr :: NeutralExpr }
  | SetFromFoldableArray { ord :: NeutralExpr, keyKind :: Maybe KeyOrd, arr :: NeutralExpr }
  | MapToArray { map :: NeutralExpr }
  | MapEq { eqK :: NeutralExpr, eqV :: NeutralExpr, left :: NeutralExpr, right :: NeutralExpr }
  | MapFindMin { map :: NeutralExpr }
  | MapFindMax { map :: NeutralExpr }

data MapStream
  = StreamLeaf NeutralExpr
  | StreamFromArray { ord :: NeutralExpr, keyKind :: Maybe KeyOrd, arr :: NeutralExpr }
  | StreamFromArrayWith { ord :: NeutralExpr, keyKind :: Maybe KeyOrd, combine :: NeutralExpr, arr :: NeutralExpr }
  | StreamSetFromArray { ord :: NeutralExpr, keyKind :: Maybe KeyOrd, arr :: NeutralExpr }
  | StreamUnion { ord :: NeutralExpr, keyKind :: Maybe KeyOrd, left :: MapStream, right :: MapStream }
  | StreamUnionWith { ord :: NeutralExpr, keyKind :: Maybe KeyOrd, combine :: NeutralExpr, left :: MapStream, right :: MapStream }
  | StreamUnsafeUnionWith { cmpFn :: NeutralExpr, keyKind :: Maybe KeyOrd, combine :: NeutralExpr, left :: MapStream, right :: MapStream }
  | StreamIntersection { ord :: NeutralExpr, keyKind :: Maybe KeyOrd, left :: MapStream, right :: MapStream }
  | StreamIntersectionWith { ord :: NeutralExpr, keyKind :: Maybe KeyOrd, combine :: NeutralExpr, left :: MapStream, right :: MapStream }
  | StreamUnsafeIntersectionWith { cmpFn :: NeutralExpr, keyKind :: Maybe KeyOrd, combine :: NeutralExpr, left :: MapStream, right :: MapStream }
  | StreamDifference { ord :: NeutralExpr, keyKind :: Maybe KeyOrd, left :: MapStream, right :: MapStream }
  | StreamUnsafeDifference { cmpFn :: NeutralExpr, keyKind :: Maybe KeyOrd, left :: MapStream, right :: MapStream }
  | StreamFilterWithKey { pred :: NeutralExpr, source :: MapStream }

matchMapStream :: String -> Map.Map String KeyOrd -> Boolean -> Boolean -> NeutralExpr -> MapStream
matchMapStream currentMod localOrdKinds hasMapAdt hasTupleAdt expr =
  let recurse = matchMapStream currentMod localOrdKinds hasMapAdt hasTupleAdt
      fromCall fn args = case matchMapIntrinsicCall currentMod localOrdKinds hasMapAdt hasTupleAdt fn args of
        Just (MapFromFoldableArray r) -> StreamFromArray r
        Just (MapFromFoldableWithArray r) -> StreamFromArrayWith r
        Just (SetFromFoldableArray r) -> StreamSetFromArray r
        Just (MapUnion r) -> StreamUnion { ord: r.ord, keyKind: r.keyKind, left: recurse r.left, right: recurse r.right }
        Just (MapUnionWith r) -> StreamUnionWith { ord: r.ord, keyKind: r.keyKind, combine: r.combine, left: recurse r.left, right: recurse r.right }
        Just (MapUnsafeUnionWith r) -> StreamUnsafeUnionWith { cmpFn: r.cmpFn, keyKind: r.keyKind, combine: r.combine, left: recurse r.left, right: recurse r.right }
        Just (MapIntersection r) -> StreamIntersection { ord: r.ord, keyKind: r.keyKind, left: recurse r.left, right: recurse r.right }
        Just (MapIntersectionWith r) -> StreamIntersectionWith { ord: r.ord, keyKind: r.keyKind, combine: r.combine, left: recurse r.left, right: recurse r.right }
        Just (MapUnsafeIntersectionWith r) -> StreamUnsafeIntersectionWith { cmpFn: r.cmpFn, keyKind: r.keyKind, combine: r.combine, left: recurse r.left, right: recurse r.right }
        Just (MapDifference r) -> StreamDifference { ord: r.ord, keyKind: r.keyKind, left: recurse r.left, right: recurse r.right }
        Just (MapUnsafeDifference r) -> StreamUnsafeDifference { cmpFn: r.cmpFn, keyKind: r.keyKind, left: recurse r.left, right: recurse r.right }
        Just (MapFilterWithKey r) -> StreamFilterWithKey { pred: r.pred, source: recurse r.map }
        _ -> StreamLeaf expr
  in case stripWrappers expr of
    NeutralExpr (App fn args) -> fromCall fn (NEA.toArray args)
    NeutralExpr (UncurriedApp fn args) -> fromCall fn args
    _ -> StreamLeaf expr

mapStreamDepth :: MapStream -> Int
mapStreamDepth = case _ of
  StreamLeaf _ -> 0
  StreamFromArray _ -> 1
  StreamFromArrayWith _ -> 1
  StreamSetFromArray _ -> 1
  StreamUnion r -> 1 + mapStreamDepth r.left + mapStreamDepth r.right
  StreamUnionWith r -> 1 + mapStreamDepth r.left + mapStreamDepth r.right
  StreamUnsafeUnionWith r -> 1 + mapStreamDepth r.left + mapStreamDepth r.right
  StreamIntersection r -> 1 + mapStreamDepth r.left + mapStreamDepth r.right
  StreamIntersectionWith r -> 1 + mapStreamDepth r.left + mapStreamDepth r.right
  StreamUnsafeIntersectionWith r -> 1 + mapStreamDepth r.left + mapStreamDepth r.right
  StreamDifference r -> 1 + mapStreamDepth r.left + mapStreamDepth r.right
  StreamUnsafeDifference r -> 1 + mapStreamDepth r.left + mapStreamDepth r.right
  StreamFilterWithKey r -> 1 + mapStreamDepth r.source

stripWrappers :: NeutralExpr -> NeutralExpr
stripWrappers = stripExpr

hasStandardMapAdt :: Array DataDecl -> Boolean
hasStandardMapAdt decls =
  Array.any (\decl ->
    decl.name == "Map"
      && Array.any (\c -> c.name == "Leaf" && Array.null c.fields) decl.constructors
      && Array.any (\c -> c.name == "Node" && Array.length c.fields == 6) decl.constructors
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

extractOrdKind :: String -> Map.Map String KeyOrd -> NeutralExpr -> Maybe KeyOrd
extractOrdKind currentMod localOrdKinds expr
  | isVarIn currentMod "Data.Ord" "ordInt" expr = Just OrdInt
  | isVarIn currentMod "Data.Ord" "ordString" expr = Just OrdString
  | isVarIn currentMod "Data.Ord" "ordNumber" expr = Just OrdNumber
  | otherwise = case stripWrappers expr of
      NeutralExpr (Var (Qualified mbMod (Ident nm)))
        | case mbMod of
            Nothing -> true
            Just (ModuleName mn) -> String.replaceAll (Pattern ".") (Replacement "_") mn == currentMod
        , Just k <- Map.lookup nm localOrdKinds -> Just k
      NeutralExpr (App fn args) ->
        let argsArr = NEA.toArray args
        in case argsArr of
          [ ordA, ordB ]
            | isVarIn currentMod "Data.Tuple" "ordTuple" fn ->
                case extractOrdKind currentMod localOrdKinds ordA, extractOrdKind currentMod localOrdKinds ordB of
                  Just OrdInt, Just OrdString -> Just OrdTupleIntStr
                  Just ka, Just kb -> Just (OrdTuple ka kb)
                  _, _ -> Nothing
          _ -> Nothing
      _ -> Nothing

extractCompareFnKind :: String -> Map.Map String KeyOrd -> NeutralExpr -> Maybe KeyOrd
extractCompareFnKind currentMod localOrdKinds expr = case stripWrappers expr of
  NeutralExpr (Accessor dict (GetProp "compare")) -> extractOrdKind currentMod localOrdKinds dict
  NeutralExpr (App fn args) -> case NEA.toArray args of
    [ ltArg, eqArg, gtArg ]
      | isOrderingCtor "LT" ltArg && isOrderingCtor "EQ" eqArg && isOrderingCtor "GT" gtArg ->
          if isVarIn currentMod "Data.Ord" "ordIntImpl" fn then Just OrdInt
          else if isVarIn currentMod "Data.Ord" "ordStringImpl" fn then Just OrdString
          else if isVarIn currentMod "Data.Ord" "ordNumberImpl" fn then Just OrdNumber
          else Nothing
    _ -> Nothing
  _ -> Nothing

analyzeLocalOrdKinds
  :: forall r
   . String
  -> Array { recursive :: Boolean, bindings :: Array (Tuple Ident NeutralExpr) | r }
  -> Map.Map String KeyOrd
analyzeLocalOrdKinds currentMod = Foldable.foldl
  (\acc group ->
    if group.recursive then acc
    else Foldable.foldl
      (\m (Tuple (Ident rawName) expr) -> case extractOrdKind currentMod m expr of
        Just kind -> Map.insert rawName kind m
        Nothing -> m)
      acc
      group.bindings)
  Map.empty

matchMapIntrinsicCall
  :: String
  -> Map.Map String KeyOrd
  -> Boolean
  -> Boolean
  -> NeutralExpr
  -> Array NeutralExpr
  -> Maybe MapCall
matchMapIntrinsicCall currentMod localOrdKinds hasMapAdt hasTupleAdt fn args
  | not hasMapAdt = Nothing
  | otherwise =
      let
        refineKind k = case k of
          Just OrdTupleIntStr | not hasTupleAdt -> Nothing
          Just (OrdTuple _ _) | not hasTupleAdt -> Nothing
          other -> other
        ordK e = refineKind (extractOrdKind currentMod localOrdKinds e)
        cmpK e = refineKind (extractCompareFnKind currentMod localOrdKinds e)
        isFoldableArray e = isVarIn currentMod "Data.Foldable" "foldableArray" e
        isUnfoldableArray e = isVarIn currentMod "Data.Unfoldable" "unfoldableArray" e
        isStepUnfoldr e = isVarIn currentMod "Data.Map.Internal" "stepUnfoldr" e
          || isVarIn currentMod "Data.Map.Internal" "stepUnfoldrUnordered" e
        extractToMapIter e = case stripWrappers e of
          NeutralExpr (App f as) | isVarIn currentMod "Data.Map.Internal" "toMapIter" f ->
            case NEA.toArray as of
              [ mp ] -> Just mp
              _ -> Nothing
          NeutralExpr (UncurriedApp f [ mp ]) | isVarIn currentMod "Data.Map.Internal" "toMapIter" f -> Just mp
          _ -> Nothing
        extractEqMapDict e = case stripWrappers e of
          NeutralExpr (App f as) | isVarIn currentMod "Data.Map.Internal" "eqMap" f ->
            case NEA.toArray as of
              [ eqK, eqV ] -> Just { eqK, eqV }
              _ -> Nothing
          _ -> Nothing
      in case stripWrappers fn, args of
        NeutralExpr (Accessor dict (GetProp "unfoldr")), [ step, iterExpr ]
          | hasTupleAdt && isUnfoldableArray dict && isStepUnfoldr step
          , Just mp <- extractToMapIter iterExpr ->
              Just (MapToArray { map: mp })
        NeutralExpr (Accessor dict (GetProp "eq")), [ left, right ]
          | Just { eqK, eqV } <- extractEqMapDict dict ->
              Just (MapEq { eqK, eqV, left, right })
        NeutralExpr (Var (Qualified mbMod (Ident nm))), _ ->
          let modUnder = case mbMod of
                Just (ModuleName mn) -> String.replaceAll (Pattern ".") (Replacement "_") mn
                Nothing -> currentMod
          in case modUnder, nm, args of
            "Data_Map_Internal", "lookup", [ ord, key, mp ] ->
              Just (MapLookup { ord, keyKind: ordK ord, key, map: mp })
            "Data_Map_Internal", "member", [ ord, key, mp ] ->
              Just (MapMember { ord, keyKind: ordK ord, key, map: mp })
            "Data_Map_Internal", "insert", [ ord, key, val, mp ] ->
              Just (MapInsert { ord, keyKind: ordK ord, key, val, map: mp })
            "Data_Map_Internal", "insertWith", [ ord, combine, key, val, mp ] ->
              Just (MapInsertWith { ord, keyKind: ordK ord, combine, key, val, map: mp })
            "Data_Map_Internal", "delete", [ ord, key, mp ] ->
              Just (MapDelete { ord, keyKind: ordK ord, key, map: mp })
            "Data_Map_Internal", "alter", [ ord, alterFn, key, mp ] ->
              Just (MapAlter { ord, keyKind: ordK ord, alterFn, key, map: mp })
            "Data_Map_Internal", "union", [ ord, left, right ] ->
              Just (MapUnion { ord, keyKind: ordK ord, left, right })
            "Data_Map_Internal", "unionWith", [ ord, combine, left, right ] ->
              Just (MapUnionWith { ord, keyKind: ordK ord, combine, left, right })
            "Data_Map_Internal", "unsafeUnionWith", [ cmpFn, combine, left, right ] ->
              Just (MapUnsafeUnionWith { cmpFn, keyKind: cmpK cmpFn, combine, left, right })
            "Data_Map_Internal", "intersection", [ ord, left, right ] ->
              Just (MapIntersection { ord, keyKind: ordK ord, left, right })
            "Data_Map_Internal", "intersectionWith", [ ord, combine, left, right ] ->
              Just (MapIntersectionWith { ord, keyKind: ordK ord, combine, left, right })
            "Data_Map_Internal", "unsafeIntersectionWith", [ cmpFn, combine, left, right ] ->
              Just (MapUnsafeIntersectionWith { cmpFn, keyKind: cmpK cmpFn, combine, left, right })
            "Data_Map_Internal", "difference", [ ord, left, right ] ->
              Just (MapDifference { ord, keyKind: ordK ord, left, right })
            "Data_Map_Internal", "unsafeDifference", [ cmpFn, left, right ] ->
              Just (MapUnsafeDifference { cmpFn, keyKind: cmpK cmpFn, left, right })
            "Data_Map_Internal", "filterWithKey", [ _ord, pred, mp ] ->
              Just (MapFilterWithKey { pred, map: mp })
            "Data_Map_Internal", "fromFoldable", [ ord, foldDict, arr ] | isFoldableArray foldDict && hasTupleAdt ->
              Just (MapFromFoldableArray { ord, keyKind: ordK ord, arr })
            "Data_Map_Internal", "fromFoldableWith", [ ord, foldDict, combine, arr ] | isFoldableArray foldDict && hasTupleAdt ->
              Just (MapFromFoldableWithArray { ord, keyKind: ordK ord, combine, arr })
            "Data_Set", "fromFoldable", [ foldDict, ord, arr ] | isFoldableArray foldDict ->
              Just (SetFromFoldableArray { ord, keyKind: ordK ord, arr })
            "Data_Map_Internal", "toUnfoldable", [ unfoldDict, mp ] | isUnfoldableArray unfoldDict && hasTupleAdt ->
              Just (MapToArray { map: mp })
            "Data_Map_Internal", "toUnfoldableUnordered", [ unfoldDict, mp ] | isUnfoldableArray unfoldDict && hasTupleAdt ->
              Just (MapToArray { map: mp })
            "Data_Map_Internal", "findMin", [ mp ] ->
              Just (MapFindMin { map: mp })
            "Data_Map_Internal", "findMax", [ mp ] ->
              Just (MapFindMax { map: mp })
            "Data_Unfoldable", "unfoldr", [ unfoldDict, step, iterExpr ]
              | hasTupleAdt && isUnfoldableArray unfoldDict && isStepUnfoldr step
              , Just mp <- extractToMapIter iterExpr ->
                  Just (MapToArray { map: mp })
            "Data_Unfoldable", "unfoldrArrayImpl", [ _, _, _, _, step, iterExpr ]
              | hasTupleAdt && isStepUnfoldr step
              , Just mp <- extractToMapIter iterExpr ->
                  Just (MapToArray { map: mp })
            "Data_Eq", "eq", [ dict, left, right ]
              | Just { eqK, eqV } <- extractEqMapDict dict ->
                  Just (MapEq { eqK, eqV, left, right })
            _, _, _ -> Nothing
        _, _ -> Nothing

overrideMapBinding :: String -> Array String -> Maybe String
overrideMapBinding rawName params = case rawName, params of
  "lookup", [ pOrd, pK, pM ] -> Just $
    "{ let __cmp = crate::__purust_map_ord_cmp(&" <> pOrd <> "); crate::__purust_map_lookup_by(__cmp, &" <> pK <> ", " <> pM <> ".as_ref()) }"
  "member", [ pOrd, pK, pM ] -> Just $
    "{ let __cmp = crate::__purust_map_ord_cmp(&" <> pOrd <> "); crate::__purust_map_member_by(__cmp, &" <> pK <> ", " <> pM <> ".as_ref()) }"
  "insert", [ pOrd, pK, pV, pM ] -> Just $
    "{ let __cmp = crate::__purust_map_ord_cmp(&" <> pOrd <> "); crate::__purust_map_insert_by(&__cmp, " <> pK <> ", " <> pV <> ", " <> pM <> ") }"
  "insertWith", [ pOrd, pF, pK, pV, pM ] -> Just $
    "{ let __cmp = crate::__purust_map_ord_cmp(&" <> pOrd <> "); let __f = " <> pF <> "; crate::__purust_map_insert_with_by(&__cmp, &|__a, __b| __f(__a, __b), " <> pK <> ", " <> pV <> ", " <> pM <> ") }"
  "delete", [ pOrd, pK, pM ] -> Just $
    "{ let __cmp = crate::__purust_map_ord_cmp(&" <> pOrd <> "); crate::__purust_map_delete_by(&__cmp, &" <> pK <> ", " <> pM <> ") }"
  "alter", [ pOrd, pF, pK, pM ] -> Just $
    "{ let __cmp = crate::__purust_map_ord_cmp(&" <> pOrd <> "); let __f = " <> pF <> "; crate::__purust_map_alter_by(&__cmp, &|__a| __f(__a), " <> pK <> ", " <> pM <> ") }"
  "union", [ pOrd, pL, pR ] -> Just $
    "{ let __cmp = crate::__purust_map_ord_cmp(&" <> pOrd <> "); crate::__purust_map_union_by(&__cmp, false, " <> pL <> ", " <> pR <> ") }"
  "unionWith", [ pOrd, pF, pL, pR ] -> Just $
    "{ let __cmp = crate::__purust_map_ord_cmp(&" <> pOrd <> "); let __f = " <> pF <> "; crate::__purust_map_union_with_by(&__cmp, &|__a, __b| __f(__a, __b), false, " <> pL <> ", " <> pR <> ") }"
  "intersection", [ pOrd, pL, pR ] -> Just $
    "{ let __cmp = crate::__purust_map_ord_cmp(&" <> pOrd <> "); crate::__purust_map_intersection_by(&__cmp, " <> pL <> ", " <> pR <> ") }"
  "intersectionWith", [ pOrd, pF, pL, pR ] -> Just $
    "{ let __cmp = crate::__purust_map_ord_cmp(&" <> pOrd <> "); let __f = " <> pF <> "; crate::__purust_map_intersection_with_by(&__cmp, &|__a, __b| __f(__a, __b), " <> pL <> ", " <> pR <> ") }"
  "difference", [ pOrd, pL, pR ] -> Just $
    "{ let __cmp = crate::__purust_map_ord_cmp(&" <> pOrd <> "); crate::__purust_map_difference_by(&__cmp, " <> pL <> ", " <> pR <> ") }"
  "filterWithKey", [ _pOrd, pPred, pM ] -> Just $
    "{ let __pred = " <> pPred <> "; crate::__purust_map_filter_with_key_owned_by(&|__k: &crate::UnknownType, __v: &crate::UnknownType| __pred(__k.clone(), __v.clone()), " <> pM <> ") }"
  "eqMap", [ pEqK, pEqV ] -> Just $
    "{ let __eqk = (" <> pEqK <> ").eq.clone(); let __eqv = (" <> pEqV <> ").eq.clone(); std::rc::Rc::new(Purs_Data_Eq::Eq { eq: purust_core::Func2::Shared(std::rc::Rc::new(move |__a: crate::UnknownType, __b: crate::UnknownType| -> bool { let __la = __a.unwrap_class::<crate::Map>(); let __rb = __b.unwrap_class::<crate::Map>(); crate::__purust_map_eq_by(&|__k1, __k2| __eqk(__k1.clone(), __k2.clone()), &|__v1, __v2| __eqv(__v1.clone(), __v2.clone()), __la, __rb) })) }) }"
  _, _ -> Nothing

overrideMapUncurriedBinding :: String -> Array String -> Maybe String
overrideMapUncurriedBinding rawName params = case rawName, params of
  "unsafeUnionWith", [ pCmp, pF, pL, pR ] -> Just $
    "{ let __cmp = crate::__purust_map_fn_cmp(" <> pCmp <> "); let __f = " <> pF <> "; crate::__purust_map_union_with_by(&__cmp, &|__a, __b| __f(__a, __b), false, " <> pL <> ", " <> pR <> ") }"
  "unsafeIntersectionWith", [ pCmp, pF, pL, pR ] -> Just $
    "{ let __cmp = crate::__purust_map_fn_cmp(" <> pCmp <> "); let __f = " <> pF <> "; crate::__purust_map_intersection_with_by(&__cmp, &|__a, __b| __f(__a, __b), " <> pL <> ", " <> pR <> ") }"
  "unsafeDifference", [ pCmp, pL, pR ] -> Just $
    "{ let __cmp = crate::__purust_map_fn_cmp(" <> pCmp <> "); crate::__purust_map_difference_by(&__cmp, " <> pL <> ", " <> pR <> ") }"
  _, _ -> Nothing

emitMapRuntimeHelpers :: String
emitMapRuntimeHelpers = String.joinWith "\n" (denseIntWinLines <> cowMapLines <> pairIntFlatLines <> cowMapOpsLines <> cowMapMinMaxLines <> cowMapStrOpsLines <> avlCoreLines <> avlMutateLines <> avlAlterLines <> linearMapLines <> avlOpsLines <> avlVecOpsLines <> flatMapLines <> linearStringMapLines <> scopedMapLines)
