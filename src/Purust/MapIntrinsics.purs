-- | Ordered Map/Set intrinsic recognition, comparator extraction, and Rust runtime assembly.
module Purust.MapIntrinsics
  ( KeyOrd(..)
  , MapCall(..)
  , MapStream(..)
  , analyzeLocalOrdKinds
  , hasStandardMapAdt
  , emitMapRuntimeHelpers
  , overrideMapBinding
  , overrideDataMapBinding
  , overrideMapValueBinding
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
import Data.Maybe (Maybe(..), isNothing)
import Data.String as String
import Data.String.Pattern (Pattern(..), Replacement(..))
import Data.Tuple (Tuple(..))
import PureScript.Backend.Optimizer.CoreFn (DataDecl, ExprType, Ident(..), Literal(..), ModuleName(..), Prop(..), ProperName(..), Qualified(..))
import PureScript.Backend.Optimizer.Semantics (NeutralExpr(..))
import PureScript.Backend.Optimizer.Syntax (BackendAccessor(..), BackendOperator(..), BackendOperator1(..), BackendSyntax(..), Level, Pair(..))
import Purust.Opt.IrHelpers (stripExpr)
import Purust.MapIntrinsics.AvlCore (avlCoreLines)
import Purust.MapIntrinsics.AvlMutate (avlMutateLines)
import Purust.MapIntrinsics.AvlAlter (avlAlterLines)
import Purust.MapIntrinsics.DenseIntWin (denseIntWinLines)
import Purust.MapIntrinsics.CowMaps (cowMapLines, mapFreezeLines)
import Purust.MapIntrinsics.StrBTree (strBTreeLines)
import Purust.MapIntrinsics.PairIntFlat (pairIntFlatLines)
import Purust.MapIntrinsics.CowMapOps (cowMapOpsLines)
import Purust.MapIntrinsics.CowMapMinMax (cowMapMinMaxLines)
import Purust.MapIntrinsics.CowMapStrOps (cowMapStrOpsLines)
import Purust.MapIntrinsics.LinearMaps (linearMapLines)
import Purust.MapIntrinsics.LinearStringMaps (linearStringMapLines)
import Purust.MapIntrinsics.RoStrHashMap (roStrHashMapLines)
import Purust.MapIntrinsics.AvlOps (avlOpsLines)
import Purust.MapIntrinsics.AvlVecOps (avlVecOpsLines)
import Purust.MapIntrinsics.FlatMaps (flatMapLines)
import Purust.MapIntrinsics.ScopedMaps (scopedMapLines)

data KeyOrd
  = OrdInt
  | OrdString
  | OrdNumber
  | OrdTuple KeyOrd KeyOrd

derive instance eqKeyOrd :: Eq KeyOrd

data MapCall
  = MapLookup { ord :: NeutralExpr, keyKind :: Maybe KeyOrd, key :: NeutralExpr, map :: NeutralExpr }
  | MapMember { ord :: NeutralExpr, keyKind :: Maybe KeyOrd, key :: NeutralExpr, map :: NeutralExpr }
  | MapInsert { ord :: NeutralExpr, keyKind :: Maybe KeyOrd, key :: NeutralExpr, val :: NeutralExpr, map :: NeutralExpr }
  | MapInsertWith { ord :: NeutralExpr, keyKind :: Maybe KeyOrd, combine :: NeutralExpr, key :: NeutralExpr, val :: NeutralExpr, map :: NeutralExpr }
  | MapDelete { ord :: NeutralExpr, keyKind :: Maybe KeyOrd, key :: NeutralExpr, map :: NeutralExpr }
  | MapPop { ord :: NeutralExpr, keyKind :: Maybe KeyOrd, key :: NeutralExpr, map :: NeutralExpr }
  | MapAlter { ord :: NeutralExpr, keyKind :: Maybe KeyOrd, alterFn :: NeutralExpr, key :: NeutralExpr, map :: NeutralExpr }
  | MapUpdate { ord :: NeutralExpr, keyKind :: Maybe KeyOrd, updateFn :: NeutralExpr, key :: NeutralExpr, map :: NeutralExpr }
  | MapLookupOrd { dir :: Int, ord :: NeutralExpr, keyKind :: Maybe KeyOrd, key :: NeutralExpr, map :: NeutralExpr }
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
  | MapFromFoldableList { ord :: NeutralExpr, keyKind :: Maybe KeyOrd, list :: NeutralExpr }
  | MapFromFoldableWithArray { ord :: NeutralExpr, keyKind :: Maybe KeyOrd, combine :: NeutralExpr, arr :: NeutralExpr }
  | SetFromFoldableArray { ord :: NeutralExpr, keyKind :: Maybe KeyOrd, arr :: NeutralExpr }
  | SetFromFoldableList { ord :: NeutralExpr, keyKind :: Maybe KeyOrd, list :: NeutralExpr }
  | MapToArray { map :: NeutralExpr }
  | SetToArray { map :: NeutralExpr }
  | MapValuesToArray { map :: NeutralExpr }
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
                  Just ka, Just kb -> Just (OrdTuple ka kb)
                  _, _ -> Nothing
          _ -> Nothing
      NeutralExpr (Let _ _ _ body) -> extractInlinedOrdDict currentMod localOrdKinds body
      NeutralExpr (Lit (LitRecord props)) -> extractOrdDictProps currentMod localOrdKinds props
      _ -> Nothing

extractInlinedOrdDict :: String -> Map.Map String KeyOrd -> NeutralExpr -> Maybe KeyOrd
extractInlinedOrdDict currentMod localOrdKinds e = case stripWrappers e of
  NeutralExpr (Let _ _ _ body) -> extractInlinedOrdDict currentMod localOrdKinds body
  NeutralExpr (Lit (LitRecord props)) -> extractOrdDictProps currentMod localOrdKinds props
  _ -> Nothing

extractOrdDictProps :: String -> Map.Map String KeyOrd -> Array (Prop NeutralExpr) -> Maybe KeyOrd
extractOrdDictProps currentMod localOrdKinds props =
  case Array.find (\(Prop k _) -> k == "compare") props of
    Just (Prop _ cmpFn) -> extractCompareFnKind currentMod localOrdKinds cmpFn
    Nothing -> Nothing

extractCompareFnKind :: String -> Map.Map String KeyOrd -> NeutralExpr -> Maybe KeyOrd
extractCompareFnKind currentMod localOrdKinds expr = case stripWrappers expr of
  NeutralExpr (Accessor dict (GetProp "compare")) -> extractOrdKind currentMod localOrdKinds dict
  NeutralExpr (App fn args) -> case NEA.toArray args of
    [ dict ]
      | isVarIn currentMod "Data.Ord" "compare" fn ->
          extractOrdKind currentMod localOrdKinds dict
    [ ltArg, eqArg, gtArg ]
      | isOrderingCtor "LT" ltArg && isOrderingCtor "EQ" eqArg && isOrderingCtor "GT" gtArg ->
          if isVarIn currentMod "Data.Ord" "ordIntImpl" fn then Just OrdInt
          else if isVarIn currentMod "Data.Ord" "ordStringImpl" fn then Just OrdString
          else if isVarIn currentMod "Data.Ord" "ordNumberImpl" fn then Just OrdNumber
          else Nothing
    _ -> Nothing
  NeutralExpr (Abs ps body) -> case NEA.toArray ps of
    [ Tuple _ l0, Tuple _ l1 ] ->
      extractInlineCmpBody currentMod localOrdKinds (CmpVar l0) (CmpVar l1) body
    [ Tuple _ l0 ] -> case stripWrappers body of
      NeutralExpr (Abs ps2 body2) | [ Tuple _ l1 ] <- NEA.toArray ps2 ->
        extractInlineCmpBody currentMod localOrdKinds (CmpVar l0) (CmpVar l1) body2
      _ -> Nothing
    _ -> Nothing
  NeutralExpr (UncurriedAbs [ Tuple _ l0, Tuple _ l1 ] body) ->
    extractInlineCmpBody currentMod localOrdKinds (CmpVar l0) (CmpVar l1) body
  _ -> Nothing

data CmpPath
  = CmpVar Level
  | CmpTupleIdx Int CmpPath

derive instance eqCmpPath :: Eq CmpPath

matchCmpPath :: String -> Map.Map Level CmpPath -> NeutralExpr -> Maybe CmpPath
matchCmpPath currentMod aliases e = case stripWrappers e of
  NeutralExpr (Local _ lvl) ->
    case Map.lookup lvl aliases of
      Just p -> Just p
      Nothing -> Just (CmpVar lvl)
  NeutralExpr (Accessor base (GetCtorField (Qualified mbM _) _ (ProperName tNm) (Ident cNm) _ idx))
    | (mbM == Just (ModuleName "Data.Tuple") || (isNothing mbM && currentMod == "Data_Tuple"))
    , tNm == "Tuple" && cNm == "Tuple" && (idx == 0 || idx == 1) ->
        map (CmpTupleIdx idx) (matchCmpPath currentMod aliases base)
  _ -> Nothing

extractInlineCmpBody :: String -> Map.Map String KeyOrd -> CmpPath -> CmpPath -> NeutralExpr -> Maybe KeyOrd
extractInlineCmpBody currentMod localOrdKinds = go Map.empty
  where
  localLvlOf e = case stripWrappers e of
    NeutralExpr (Local _ lvl) -> Just lvl
    _ -> Nothing
  ordTagOf rLvl cond = case stripWrappers cond of
    NeutralExpr (PrimOp (Op1 (OpIsTag (Qualified (Just (ModuleName "Data.Ordering")) (Ident nm))) subj))
      | localLvlOf subj == Just rLvl && (nm == "LT" || nm == "EQ" || nm == "GT") -> Just nm
    NeutralExpr (PrimOp (Op1 (OpIsTag (Qualified Nothing (Ident nm))) subj))
      | currentMod == "Data_Ordering" && localLvlOf subj == Just rLvl && (nm == "LT" || nm == "EQ" || nm == "GT") -> Just nm
    _ -> Nothing
  isPassThrough rLvl tag e = isOrderingCtor tag e || localLvlOf e == Just rLvl
  extractEqArm rLvl body = case stripWrappers body of
    NeutralExpr (Branch pairs def) ->
      let
        step acc (Pair cond arm) = case acc, ordTagOf rLvl cond of
          Just st, Just "LT" | not st.hasLt && isPassThrough rLvl "LT" arm -> Just (st { hasLt = true })
          Just st, Just "GT" | not st.hasGt && isPassThrough rLvl "GT" arm -> Just (st { hasGt = true })
          Just st, Just "EQ" | isNothing st.eqArm -> Just (st { eqArm = Just arm })
          _, _ -> Nothing
      in case Foldable.foldl step (Just { hasLt: false, hasGt: false, eqArm: Nothing }) (NEA.toArray pairs) of
        Just { hasLt: false, hasGt: false, eqArm: Just eqArm } | localLvlOf def == Just rLvl -> Just eqArm
        Just { hasLt: true, hasGt: true, eqArm: Nothing } -> Just def
        Just { hasLt: true, hasGt: false, eqArm: Just eqArm } | isPassThrough rLvl "GT" def -> Just eqArm
        Just { hasLt: false, hasGt: true, eqArm: Just eqArm } | isPassThrough rLvl "LT" def -> Just eqArm
        Just { hasLt: true, hasGt: true, eqArm: Just eqArm } -> Just eqArm
        _ -> Nothing
    _ -> Nothing
  matchOrdImpl5 fn args = case args of
    [ ltArg, eqArg, gtArg, eA, eB ]
      | isOrderingCtor "LT" ltArg && isOrderingCtor "EQ" eqArg && isOrderingCtor "GT" gtArg ->
          if isVarIn currentMod "Data.Ord" "ordIntImpl" fn then Just { kind: OrdInt, eA, eB }
          else if isVarIn currentMod "Data.Ord" "ordStringImpl" fn then Just { kind: OrdString, eA, eB }
          else if isVarIn currentMod "Data.Ord" "ordNumberImpl" fn then Just { kind: OrdNumber, eA, eB }
          else Nothing
    _ -> Nothing
  matchCallArgs aliases pA pB fn argsArr = case matchOrdImpl5 fn argsArr of
    Just r | matchCmpPath currentMod aliases r.eA == Just pA && matchCmpPath currentMod aliases r.eB == Just pB -> Just r.kind
    _ -> case argsArr of
      [ dict, eA, eB ]
        | isVarIn currentMod "Data.Ord" "compare" fn
        , matchCmpPath currentMod aliases eA == Just pA && matchCmpPath currentMod aliases eB == Just pB ->
            extractOrdKind currentMod localOrdKinds dict
      [ eA, eB ] | matchCmpPath currentMod aliases eA == Just pA && matchCmpPath currentMod aliases eB == Just pB ->
        extractCompareFnKind currentMod localOrdKinds fn
      _ -> Nothing
  matchCall2 aliases pA pB e = case stripWrappers e of
    NeutralExpr (App fn args) ->
      let argsArr = NEA.toArray args
      in case matchCallArgs aliases pA pB fn argsArr of
        Just k -> Just k
        Nothing -> case argsArr, stripWrappers fn of
          [ eB ], NeutralExpr (App fnInner innerArgs) ->
            matchCallArgs aliases pA pB fnInner (NEA.toArray innerArgs <> [ eB ])
          _, _ -> Nothing
    NeutralExpr (UncurriedApp fn argsArr) -> matchCallArgs aliases pA pB fn argsArr
    _ -> Nothing
  go aliases pA pB e = case matchCall2 aliases pA pB e of
    Just k -> Just k
    Nothing -> case stripWrappers e of
      NeutralExpr (Let _ rLvl rhs body) ->
        case extractEqArm rLvl body of
          Just eqArm ->
            if isOrderingCtor "EQ" eqArm then
              go aliases pA pB rhs
            else do
              ka <- go aliases (CmpTupleIdx 0 pA) (CmpTupleIdx 0 pB) rhs
              kb <- go aliases (CmpTupleIdx 1 pA) (CmpTupleIdx 1 pB) eqArm
              pure (OrdTuple ka kb)
          Nothing -> case matchCmpPath currentMod aliases rhs of
            Just rp -> go (Map.insert rLvl rp aliases) pA pB body
            Nothing -> Nothing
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
          Just (OrdTuple _ _) | not hasTupleAdt -> Nothing
          other -> other
        ordK e = refineKind (extractOrdKind currentMod localOrdKinds e)
        cmpK e = refineKind (extractCompareFnKind currentMod localOrdKinds e)
        isFoldableArray e = isVarIn currentMod "Data.Foldable" "foldableArray" e
        isFoldableList e = isVarIn currentMod "Data.List.Types" "foldableList" e
        isFoldableSet e = isVarIn currentMod "Data.Set" "foldableSet" e
        isFoldableMap e = isVarIn currentMod "Data.Map.Internal" "foldableMap" e
        isUnfoldableArray e = isVarIn currentMod "Data.Unfoldable" "unfoldableArray" e
        isStepUnfoldr e = isVarIn currentMod "Data.Map.Internal" "stepUnfoldr" e
          || isVarIn currentMod "Data.Map.Internal" "stepUnfoldrUnordered" e
        extractMapUnary name e = case stripWrappers e of
          NeutralExpr (App f as) | isVarIn currentMod "Data.Map.Internal" name f ->
            case NEA.toArray as of
              [ mp ] -> Just mp
              _ -> Nothing
          NeutralExpr (UncurriedApp f [ mp ]) | isVarIn currentMod "Data.Map.Internal" name f -> Just mp
          _ -> Nothing
        extractToMapIter e = extractMapUnary "toMapIter" e
        extractEqMapDict e = case stripWrappers e of
          NeutralExpr (App f as) | isVarIn currentMod "Data.Map.Internal" "eqMap" f ->
            case NEA.toArray as of
              [ eqK, eqV ] -> Just { eqK, eqV }
              _ -> Nothing
          _ -> Nothing
        isFunctorArray e = isVarIn currentMod "Data.Functor" "functorArray" e
        tupleProjIdx f =
          if isVarIn currentMod "Data.Tuple" "fst" f then Just 0
          else if isVarIn currentMod "Data.Tuple" "snd" f then Just 1
          else
            let matchLam pMb pLvl body = case stripWrappers body of
                  NeutralExpr (Accessor base (GetCtorField (Qualified mbM _) _ (ProperName "Tuple") (Ident "Tuple") _ idx))
                    | (mbM == Just (ModuleName "Data.Tuple") || (isNothing mbM && currentMod == "Data_Tuple"))
                    , idx == 0 || idx == 1 ->
                        case stripWrappers base of
                          NeutralExpr (Local bMb bLvl) | bLvl == pLvl && (isNothing pMb || bMb == pMb) -> Just idx
                          _ -> Nothing
                  _ -> Nothing
            in case stripWrappers f of
              NeutralExpr (Abs ps body) -> case NEA.toArray ps of
                [ Tuple pMb pLvl ] -> matchLam pMb pLvl body
                _ -> Nothing
              NeutralExpr (UncurriedAbs [ Tuple pMb pLvl ] body) -> matchLam pMb pLvl body
              _ -> Nothing
        extractMapToArraySource arrE = case stripWrappers arrE of
          NeutralExpr (App aFn aAs) -> case matchMapIntrinsicCall currentMod localOrdKinds hasMapAdt hasTupleAdt aFn (NEA.toArray aAs) of
            Just (MapToArray { map: mp }) -> Just mp
            _ -> Nothing
          NeutralExpr (UncurriedApp aFn aAs) -> case matchMapIntrinsicCall currentMod localOrdKinds hasMapAdt hasTupleAdt aFn aAs of
            Just (MapToArray { map: mp }) -> Just mp
            _ -> Nothing
          _ -> Nothing
        matchMapProj f arrE = do
          idx <- tupleProjIdx f
          mp <- extractMapToArraySource arrE
          pure (if idx == 1 then MapValuesToArray { map: mp } else SetToArray { map: mp })
      in case stripWrappers fn, args of
        NeutralExpr (Accessor dict (GetProp "map")), [ f, arrE ]
          | hasTupleAdt && isFunctorArray dict ->
              matchMapProj f arrE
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
            "Data_Map_Internal", "pop", [ ord, key, mp ] | hasTupleAdt ->
              Just (MapPop { ord, keyKind: ordK ord, key, map: mp })
            "Data_Map_Internal", "alter", [ ord, alterFn, key, mp ] ->
              Just (MapAlter { ord, keyKind: ordK ord, alterFn, key, map: mp })
            "Data_Map_Internal", "update", [ ord, updateFn, key, mp ] ->
              Just (MapUpdate { ord, keyKind: ordK ord, updateFn, key, map: mp })
            "Data_Map_Internal", "lookupGE", [ ord, key, mp ] ->
              Just (MapLookupOrd { dir: 0, ord, keyKind: ordK ord, key, map: mp })
            "Data_Map_Internal", "lookupGT", [ ord, key, mp ] ->
              Just (MapLookupOrd { dir: 1, ord, keyKind: ordK ord, key, map: mp })
            "Data_Map_Internal", "lookupLE", [ ord, key, mp ] ->
              Just (MapLookupOrd { dir: 2, ord, keyKind: ordK ord, key, map: mp })
            "Data_Map_Internal", "lookupLT", [ ord, key, mp ] ->
              Just (MapLookupOrd { dir: 3, ord, keyKind: ordK ord, key, map: mp })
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
            "Data_Map_Internal", "fromFoldable", [ ord, foldDict, lst ] | isFoldableList foldDict && hasTupleAdt ->
              Just (MapFromFoldableList { ord, keyKind: ordK ord, list: lst })
            "Data_Map_Internal", "fromFoldableWith", [ ord, foldDict, combine, arr ] | isFoldableArray foldDict && hasTupleAdt ->
              Just (MapFromFoldableWithArray { ord, keyKind: ordK ord, combine, arr })
            "Data_Set", "fromFoldable", [ foldDict, ord, arr ] | isFoldableArray foldDict ->
              Just (SetFromFoldableArray { ord, keyKind: ordK ord, arr })
            "Data_Set", "fromFoldable", [ foldDict, ord, lst ] | isFoldableList foldDict ->
              Just (SetFromFoldableList { ord, keyKind: ordK ord, list: lst })
            "Data_Set", "toUnfoldable", [ unfoldDict, mp ] | isUnfoldableArray unfoldDict ->
              Just (SetToArray { map: mp })
            "Data_Array", "fromFoldable", [ foldDict, mp ] | isFoldableSet foldDict ->
              Just (SetToArray { map: mp })
            "Data_Array", "fromFoldable", [ foldDict, mp ] | isFoldableMap foldDict ->
              Just (MapValuesToArray { map: mp })
            "Data_Array", "fromFoldable", [ foldDict, lst ]
              | isFoldableList foldDict
              , Just mp <- extractMapUnary "values" lst ->
                  Just (MapValuesToArray { map: mp })
            "Data_Array", "fromFoldable", [ foldDict, lst ]
              | isFoldableList foldDict
              , Just mp <- extractMapUnary "keys" lst ->
                  Just (SetToArray { map: mp })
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
            "Data_Functor", "arrayMap", [ f, arrE ] | hasTupleAdt ->
              matchMapProj f arrE
            "Data_Functor", "map", [ dict, f, arrE ] | hasTupleAdt && isFunctorArray dict ->
              matchMapProj f arrE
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
  "pop", [ pOrd, pK, pM ] -> Just $
    "{ let __cmp = crate::__purust_map_ord_cmp(&" <> pOrd <> "); crate::__purust_map_pop_by(&__cmp, &" <> pK <> ", " <> pM <> ") }"
  "alter", [ pOrd, pF, pK, pM ] -> Just $
    "{ let __cmp = crate::__purust_map_ord_cmp(&" <> pOrd <> "); let __f = " <> pF <> "; crate::__purust_map_alter_by(&__cmp, &|__a| __f(__a), " <> pK <> ", " <> pM <> ") }"
  "update", [ pOrd, pF, pK, pM ] -> Just $
    "{ let __cmp = crate::__purust_map_ord_cmp(&" <> pOrd <> "); let __f = " <> pF <> "; crate::__purust_map_update_by(&__cmp, &|__v| __f(__v), &" <> pK <> ", " <> pM <> ") }"
  "lookupGE", [ pOrd, pK, pM ] -> Just $
    "{ let __cmp = crate::__purust_map_ord_cmp(&" <> pOrd <> "); match crate::__purust_map_lookup_ord_by(0, &__cmp, &" <> pK <> ", " <> pM <> ".as_ref()) { std::option::Option::Some((__k, __v)) => std::rc::Rc::new(Purs_Data_Maybe::Maybe::Just(purust_core::Record_key_value::into_value(purust_core::Record_key_value { key: std::option::Option::Some(__k), value: std::option::Option::Some(__v.into_owned()), ..Default::default() }))), std::option::Option::None => crate::__purust_maybe_nothing() } }"
  "lookupGT", [ pOrd, pK, pM ] -> Just $
    "{ let __cmp = crate::__purust_map_ord_cmp(&" <> pOrd <> "); match crate::__purust_map_lookup_ord_by(1, &__cmp, &" <> pK <> ", " <> pM <> ".as_ref()) { std::option::Option::Some((__k, __v)) => std::rc::Rc::new(Purs_Data_Maybe::Maybe::Just(purust_core::Record_key_value::into_value(purust_core::Record_key_value { key: std::option::Option::Some(__k), value: std::option::Option::Some(__v.into_owned()), ..Default::default() }))), std::option::Option::None => crate::__purust_maybe_nothing() } }"
  "lookupLE", [ pOrd, pK, pM ] -> Just $
    "{ let __cmp = crate::__purust_map_ord_cmp(&" <> pOrd <> "); match crate::__purust_map_lookup_ord_by(2, &__cmp, &" <> pK <> ", " <> pM <> ".as_ref()) { std::option::Option::Some((__k, __v)) => std::rc::Rc::new(Purs_Data_Maybe::Maybe::Just(purust_core::Record_key_value::into_value(purust_core::Record_key_value { key: std::option::Option::Some(__k), value: std::option::Option::Some(__v.into_owned()), ..Default::default() }))), std::option::Option::None => crate::__purust_maybe_nothing() } }"
  "lookupLT", [ pOrd, pK, pM ] -> Just $
    "{ let __cmp = crate::__purust_map_ord_cmp(&" <> pOrd <> "); match crate::__purust_map_lookup_ord_by(3, &__cmp, &" <> pK <> ", " <> pM <> ".as_ref()) { std::option::Option::Some((__k, __v)) => std::rc::Rc::new(Purs_Data_Maybe::Maybe::Just(purust_core::Record_key_value::into_value(purust_core::Record_key_value { key: std::option::Option::Some(__k), value: std::option::Option::Some(__v.into_owned()), ..Default::default() }))), std::option::Option::None => crate::__purust_maybe_nothing() } }"
  "findMin", [ pM ] -> Just $
    "match crate::__purust_map_find_min_kv(" <> pM <> ".as_ref()) { std::option::Option::Some((__k, __v)) => std::rc::Rc::new(Purs_Data_Maybe::Maybe::Just(purust_core::Record_key_value::into_value(purust_core::Record_key_value { key: std::option::Option::Some(__k), value: std::option::Option::Some(__v.into_owned()), ..Default::default() }))), std::option::Option::None => crate::__purust_maybe_nothing() }"
  "findMax", [ pM ] -> Just $
    "match crate::__purust_map_find_max_kv(" <> pM <> ".as_ref()) { std::option::Option::Some((__k, __v)) => std::rc::Rc::new(Purs_Data_Maybe::Maybe::Just(purust_core::Record_key_value::into_value(purust_core::Record_key_value { key: std::option::Option::Some(__k), value: std::option::Option::Some(__v.into_owned()), ..Default::default() }))), std::option::Option::None => crate::__purust_maybe_nothing() }"
  "mapMaybeWithKey", [ _pOrd, pF ] -> Just $
    "{ let __f = " <> pF <> "; purust_core::Func1::Shared(std::rc::Rc::new(move |__m: std::rc::Rc<crate::Map>| -> std::rc::Rc<crate::Map> { crate::__purust_map_map_maybe_with_key_by(&|__k: &crate::UnknownType, __v: &crate::UnknownType| __f(__k.clone(), __v.clone()), __m.as_ref()) })) }"
  "mapMaybeWithKey", [ _pOrd, pF, pM ] -> Just $
    "{ let __f = " <> pF <> "; crate::__purust_map_map_maybe_with_key_by(&|__k: &crate::UnknownType, __v: &crate::UnknownType| __f(__k.clone(), __v.clone()), " <> pM <> ".as_ref()) }"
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
  "filterKeys", [ _pOrd, pPred ] -> Just $
    "{ let __pred = " <> pPred <> "; purust_core::Func1::Shared(std::rc::Rc::new(move |__m: std::rc::Rc<crate::Map>| -> std::rc::Rc<crate::Map> { crate::__purust_map_filter_with_key_owned_by(&|__k: &crate::UnknownType, _: &crate::UnknownType| __pred(__k.clone()), __m) })) }"
  "filterKeys", [ _pOrd, pPred, pM ] -> Just $
    "{ let __pred = " <> pPred <> "; crate::__purust_map_filter_with_key_owned_by(&|__k: &crate::UnknownType, _: &crate::UnknownType| __pred(__k.clone()), " <> pM <> ") }"
  "values", [ pM ] -> Just $
    "crate::__purust_map_foldr_entries(" <> pM <> ".as_ref(), Purs_Data_List_Types::List::__purust_ctor_Nil(), |_, __v, __acc| std::rc::Rc::new(Purs_Data_List_Types::List::Cons(__v.clone(), __acc)))"
  "keys", [ pM ] -> Just $
    "crate::__purust_map_foldr_entries(" <> pM <> ".as_ref(), Purs_Data_List_Types::List::__purust_ctor_Nil(), |__k, _, __acc| std::rc::Rc::new(Purs_Data_List_Types::List::Cons(__k.clone(), __acc)))"
  "any", [ pPred, pM ] -> Just $
    "{ let __pred = " <> pPred <> "; crate::__purust_map_any_by(&|__v: &crate::UnknownType| __pred(__v.clone()), " <> pM <> ".as_ref()) }"
  "anyWithKey", [ pPred, pM ] -> Just $
    "{ let __pred = " <> pPred <> "; crate::__purust_map_any_with_key_by(&|__k: &crate::UnknownType, __v: &crate::UnknownType| __pred(__k.clone(), __v.clone()), " <> pM <> ".as_ref()) }"
  "eqMap", [ pEqK, pEqV ] -> Just $
    "{ let __eqk = (" <> pEqK <> ").eq.clone(); let __eqv = (" <> pEqV <> ").eq.clone(); std::rc::Rc::new(Purs_Data_Eq::Eq { eq: purust_core::Func2::Shared(std::rc::Rc::new(move |__a: crate::UnknownType, __b: crate::UnknownType| -> bool { let __la = __a.unwrap_class::<crate::Map>(); let __rb = __b.unwrap_class::<crate::Map>(); crate::__purust_map_eq_by(&|__k1, __k2| __eqk(__k1.clone(), __k2.clone()), &|__v1, __v2| __eqv(__v1.clone(), __v2.clone()), __la, __rb) })) }) }"
  _, _ -> Nothing

overrideDataMapBinding :: String -> Array String -> Maybe String
overrideDataMapBinding rawName params = case rawName, params of
  "keys", [ pM ] -> Just $
    "Purs_Data_Map_Internal::__purust_map_keys_to_set(" <> pM <> ")"
  _, _ -> Nothing

overrideMapValueBinding :: Map.Map String (Array (Tuple String ExprType)) -> String -> Maybe String
overrideMapValueBinding globalClassFields rawName = case rawName of
  "functorMap" | Map.member "Data_Functor_Functor" globalClassFields -> Just $
    "std::rc::Rc::new(Purs_Data_Functor::Functor { map: purust_core::Func2::Static(|mut _a0: purust_core::Func1<crate::UnknownType, crate::UnknownType>, mut _a1: crate::UnknownType| -> crate::UnknownType { purust_core::Value::box_shared(crate::__purust_map_map_values((_a1).into_class_shared::<crate::Map>(), |__v| (_a0).invoke(__v))) } as fn(purust_core::Func1<crate::UnknownType, crate::UnknownType>, crate::UnknownType) -> crate::UnknownType) })"
  "functorWithIndexMap" | Map.member "Data_FunctorWithIndex_FunctorWithIndex" globalClassFields && Map.member "Data_Functor_Functor" globalClassFields -> Just $
    "std::rc::Rc::new(Purs_Data_FunctorWithIndex::FunctorWithIndex { Functor0: purust_core::Func1::Static(|_a0: crate::UnknownType| -> std::rc::Rc<Purs_Data_Functor::Functor> { crate::Data_Map_Internal_functorMap() } as fn(crate::UnknownType) -> std::rc::Rc<Purs_Data_Functor::Functor>), mapWithIndex: purust_core::Func2::Static(|mut _a0: purust_core::Func2<crate::UnknownType, crate::UnknownType, crate::UnknownType>, mut _a1: crate::UnknownType| -> crate::UnknownType { purust_core::Value::box_shared(crate::__purust_map_map_with_key((_a1).into_class_shared::<crate::Map>(), |__k, __v| (_a0).invoke(__k, __v))) } as fn(purust_core::Func2<crate::UnknownType, crate::UnknownType, crate::UnknownType>, crate::UnknownType) -> crate::UnknownType) })"
  "foldableMap" | Map.member "Data_Foldable_Foldable" globalClassFields && Map.member "Data_Monoid_Monoid" globalClassFields -> Just $
    "std::rc::Rc::new(Purs_Data_Foldable::Foldable { foldr: purust_core::Func3::Static(|mut _a0: purust_core::Func2<crate::UnknownType, crate::UnknownType, crate::UnknownType>, mut _a1: crate::UnknownType, mut _a2: crate::UnknownType| -> crate::UnknownType { crate::__purust_map_foldr_entries((_a2).unwrap_class::<crate::Map>(), _a1, |_, __v, __acc| (_a0).invoke(__v.clone(), __acc)) } as fn(purust_core::Func2<crate::UnknownType, crate::UnknownType, crate::UnknownType>, crate::UnknownType, crate::UnknownType) -> crate::UnknownType), foldl: purust_core::Func3::Static(|mut _a0: purust_core::Func2<crate::UnknownType, crate::UnknownType, crate::UnknownType>, mut _a1: crate::UnknownType, mut _a2: crate::UnknownType| -> crate::UnknownType { crate::__purust_map_fold_entries((_a2).unwrap_class::<crate::Map>(), _a1, |__acc, _, __v| (_a0).invoke(__acc, __v.clone())) } as fn(purust_core::Func2<crate::UnknownType, crate::UnknownType, crate::UnknownType>, crate::UnknownType, crate::UnknownType) -> crate::UnknownType), foldMap: purust_core::Func3::Static(|mut _a0: std::rc::Rc<Purs_Data_Monoid::Monoid>, mut _a1: purust_core::Func1<crate::UnknownType, crate::UnknownType>, mut _a2: crate::UnknownType| -> crate::UnknownType { let __sg = ((_a0).Semigroup0).invoke(purust_core::Value::Unit); crate::__purust_map_foldr_entries((_a2).unwrap_class::<crate::Map>(), (_a0).mempty.clone(), |_, __v, __acc| (__sg.append).invoke((_a1).invoke(__v.clone()), __acc)) } as fn(std::rc::Rc<Purs_Data_Monoid::Monoid>, purust_core::Func1<crate::UnknownType, crate::UnknownType>, crate::UnknownType) -> crate::UnknownType) })"
  "foldableWithIndexMap" | Map.member "Data_FoldableWithIndex_FoldableWithIndex" globalClassFields && Map.member "Data_Foldable_Foldable" globalClassFields && Map.member "Data_Monoid_Monoid" globalClassFields -> Just $
    "std::rc::Rc::new(Purs_Data_FoldableWithIndex::FoldableWithIndex { Foldable0: purust_core::Func1::Static(|_a0: crate::UnknownType| -> std::rc::Rc<Purs_Data_Foldable::Foldable> { crate::Data_Map_Internal_foldableMap() } as fn(crate::UnknownType) -> std::rc::Rc<Purs_Data_Foldable::Foldable>), foldrWithIndex: purust_core::Func3::Static(|mut _a0: purust_core::Func3<crate::UnknownType, crate::UnknownType, crate::UnknownType, crate::UnknownType>, mut _a1: crate::UnknownType, mut _a2: crate::UnknownType| -> crate::UnknownType { crate::__purust_map_foldr_entries((_a2).unwrap_class::<crate::Map>(), _a1, |__k, __v, __acc| (_a0).invoke(__k.clone(), __v.clone(), __acc)) } as fn(purust_core::Func3<crate::UnknownType, crate::UnknownType, crate::UnknownType, crate::UnknownType>, crate::UnknownType, crate::UnknownType) -> crate::UnknownType), foldlWithIndex: purust_core::Func3::Static(|mut _a0: purust_core::Func3<crate::UnknownType, crate::UnknownType, crate::UnknownType, crate::UnknownType>, mut _a1: crate::UnknownType, mut _a2: crate::UnknownType| -> crate::UnknownType { crate::__purust_map_fold_entries((_a2).unwrap_class::<crate::Map>(), _a1, |__acc, __k, __v| (_a0).invoke(__k.clone(), __acc, __v.clone())) } as fn(purust_core::Func3<crate::UnknownType, crate::UnknownType, crate::UnknownType, crate::UnknownType>, crate::UnknownType, crate::UnknownType) -> crate::UnknownType), foldMapWithIndex: purust_core::Func3::Static(|mut _a0: std::rc::Rc<Purs_Data_Monoid::Monoid>, mut _a1: purust_core::Func2<crate::UnknownType, crate::UnknownType, crate::UnknownType>, mut _a2: crate::UnknownType| -> crate::UnknownType { let __sg = ((_a0).Semigroup0).invoke(purust_core::Value::Unit); crate::__purust_map_foldr_entries((_a2).unwrap_class::<crate::Map>(), (_a0).mempty.clone(), |__k, __v, __acc| (__sg.append).invoke((_a1).invoke(__k.clone(), __v.clone()), __acc)) } as fn(std::rc::Rc<Purs_Data_Monoid::Monoid>, purust_core::Func2<crate::UnknownType, crate::UnknownType, crate::UnknownType>, crate::UnknownType) -> crate::UnknownType) })"
  _ -> Nothing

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
emitMapRuntimeHelpers = String.joinWith "\n" (denseIntWinLines <> cowMapLines <> strBTreeLines <> pairIntFlatLines <> cowMapOpsLines <> cowMapMinMaxLines <> cowMapStrOpsLines <> avlCoreLines <> avlMutateLines <> avlAlterLines <> linearMapLines <> avlOpsLines <> avlVecOpsLines <> flatMapLines <> linearStringMapLines <> roStrHashMapLines <> scopedMapLines <> mapFreezeLines)
