-- | Dispatches specialized Data.Map and Data.Set intrinsic calls across CoW, flat, and linear map representations.
module Purust.CodeGen.Map.EmitCalls
  ( emitMapIntrinsicCall
  , emitMapIntrinsicCallMode
  , emitMapIntrinsicUnboxed
  ) where

import Prelude
import PureScript.Backend.Optimizer.Syntax (BackendAccessor(..), BackendSyntax(..))
import PureScript.Backend.Optimizer.Semantics (NeutralExpr(..))
import Purust.DataLayout (ValueEnums, isValueEnum)
import Purust.Analysis.RecordLayouts (RecordRefFieldKind(..), fieldKindExprType, fieldKindStoreExpr, lookupRecordFieldKind, lookupRecordRefFieldKind, refFieldStoreFromValue)
import Purust.MapIntrinsics (KeyOrd(..), MapCall(..), MapStream(..))
import Purust.MapIntrinsics as MapIntrinsics
import Purust.ListIntrinsics (ListCall(..), peelListTransforms)
import Purust.CodeGen.List.Emit (emitListCallWithTransforms)
import PureScript.Backend.Optimizer.CoreFn (ExprType(..), Ident(..), Literal(..), ModuleName(..), Prop(..), ProperName(..), Qualified(..))
import Data.Array as Array
import Data.Array.NonEmpty as NonEmptyArray
import Data.Newtype (unwrap)
import Data.String as String
import Data.String.Pattern (Pattern(..), Replacement(..))
import Data.Tuple (Tuple(..))
import Data.Set as Set
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe, isNothing, maybe)
import Purust.CodeGen.Types (EmitExprFn, FlatMapKind(..), LinearLoopMapKind(..), LoopContext, ReuseContext, ScopedEnvKeyKind(..), ScopedEnvValKind(..), UnboxedRetKind(..))
import Purust.Opt.ScopedEnvMap (scopedEnvBoxVal, scopedEnvMatchesKeyOrd)
import Purust.CodeGen.TypeRepr (boxUnbox, codegenExprTypeWithValueEnums, directCallName, emitRecordFieldMutWithRef, extractAllArgTypes, freeVariables, localVarName, recordFieldIdent, recordStructName, sanitizeIdent, stripCodegenWrappers, unwrapType)
import Purust.CodeGen.Ir.Core (eqPureKeyExpr, inferTypeExpr)
import Purust.CodeGen.Ir.Analysis (extractFusedPeekBranch)
import Purust.CodeGen.Map.Analysis (extractMapAlterOpt)
import Purust.CodeGen.Map.EmitStreams (mkMapEmitHelpers)

emitMapIntrinsicCall
  :: EmitExprFn -> Map.Map String String
  -> ValueEnums
  -> String
  -> Set.Set String
  -> ReuseContext
  -> Maybe LoopContext
  -> Map.Map String ExprType
  -> Map.Map String (Array (Tuple String ExprType))
  -> Map.Map String ExprType
  -> Set.Set String
  -> ExprType
  -> NeutralExpr
  -> Array NeutralExpr
  -> Maybe String
emitMapIntrinsicCall emitExpr renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound alive appTy fn argsArr =
  emitMapIntrinsicCallMode emitExpr Nothing renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound alive appTy fn argsArr

emitMapIntrinsicUnboxed
  :: EmitExprFn -> UnboxedRetKind
  -> Map.Map String String
  -> ValueEnums
  -> String
  -> Set.Set String
  -> ReuseContext
  -> Maybe LoopContext
  -> Map.Map String ExprType
  -> Map.Map String (Array (Tuple String ExprType))
  -> Map.Map String ExprType
  -> Set.Set String
  -> ExprType
  -> NeutralExpr
  -> Array NeutralExpr
  -> Maybe String
emitMapIntrinsicUnboxed emitExpr uk renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound alive appTy fn argsArr =
  case uk of
    UnboxedMaybe fTy ->
      let
        hasMapAdt = Map.member "Data_Map_Internal_Node" aritiesMap
          && Map.member "Data_Tuple_Tuple" aritiesMap
          && Map.member "Data_Maybe_Just" aritiesMap
          && Map.member "Data_Ord_ordInt" aritiesMap
        hasTupleAdt = Map.member "Data_Tuple_Tuple" aritiesMap
      in case MapIntrinsics.matchMapIntrinsicCall currentMod reuseContext.localOrdKinds hasMapAdt hasTupleAdt fn argsArr of
        Just (MapLookup { ord, keyKind, key, map: mp }) ->
          let
            cleanReuse = reuseContext { targetArrayPush = Nothing, targetUnboxedRet = Nothing }
            { mapPrefix
            , emitBoxed
            , emitBorrowedMap
            , emitBorrowedStr
            , emitBorrowedKeyAndCmp
            , emitPairIntKey
            , emitIntStrKey
            , emitFoldHashMapKey
            } = mkMapEmitHelpers emitExpr renames valueEnums currentMod allZeroArity cleanReuse mbLoop aritiesMap globalClassFields bound alive appTy fn argsArr
            optVal v = boxUnbox renames valueEnums globalClassFields currentMod fTy Any v
            optInt v = boxUnbox renames valueEnums globalClassFields currentMod fTy Int v
          in case keyKind, reuseContext.activeScopedEnv of
            Just kOrd, Just ase | scopedEnvMatchesKeyOrd ase.keyKind kOrd && localVarName mp == Just ase.envParam ->
              let Tuple kBind getExpr = case ase.keyKind, ase.valKind of
                    ScopedKeyString, ScopedValBoxed -> let Tuple b r = emitBorrowedStr alive key in Tuple b (ase.seVar <> ".get_str_cow(" <> r <> ").map(|__mv| " <> optVal "__mv.into_owned()" <> ")")
                    ScopedKeyString, _ -> let Tuple b r = emitBorrowedStr alive key in Tuple b (ase.seVar <> ".get_str(" <> r <> ").map(|__mv| " <> optVal (scopedEnvBoxVal ase.valKind "__mv") <> ")")
                    ScopedKeyInt, ScopedValBoxed -> Tuple "" (ase.seVar <> ".get_int_ref(" <> emitBoxed Int alive key <> ").map(|__mv| " <> optVal "__mv.clone()" <> ")")
                    ScopedKeyInt, _ -> Tuple "" (ase.seVar <> ".get_int(" <> emitBoxed Int alive key <> ").map(|__mv| " <> optVal (scopedEnvBoxVal ase.valKind "__mv") <> ")")
              in Just ("{ " <> kBind <> getExpr <> " }")
            _, _ -> case keyKind, localVarName mp >>= \nm -> Map.lookup nm reuseContext.linearLoopMaps of
              Just OrdInt, Just lm | lm.kind == LinearIntMap || lm.kind == LinearRoDenseIntMap ->
                Just ("{ " <> lm.varName <> ".get(&(" <> emitBoxed Int alive key <> ")).map(|__mv| " <> optVal "__mv.clone()" <> ") }")
              Just OrdInt, Just lm | lm.kind == LinearIntBoolPairMap ->
                Just ("{ " <> lm.varName <> ".get_tuple(&(" <> emitBoxed Int alive key <> ")).map(|__mv| " <> optVal "__mv" <> ") }")
              Just OrdString, Just lm | lm.kind == LinearStringMap ->
                let kc = emitBorrowedKeyAndCmp keyKind ord key alive
                in Just ("{ " <> kc.bind <> lm.varName <> ".get(" <> kc.keyRef <> ").map(|__mv| " <> optVal "__mv.clone()" <> ") }")
              Just OrdString, Just lm | lm.kind == LinearStringIntMap ->
                let kc = emitBorrowedKeyAndCmp keyKind ord key alive
                in Just ("{ " <> kc.bind <> lm.varName <> ".get(" <> kc.keyRef <> ").copied().map(|__mv| " <> optInt "__mv" <> ") }")
              Just OrdString, Just lm | lm.kind == LinearRoStrHashMap ->
                let kc = emitBorrowedKeyAndCmp keyKind ord key alive
                in Just ("{ " <> kc.bind <> lm.varName <> ".get_cow(" <> kc.keyRef <> ").map(|__mv| " <> optVal "__mv.into_owned()" <> ") }")
              Just (OrdTuple OrdInt OrdString), Just lm | lm.kind == LinearTupleIntStrMap || lm.kind == LinearTupleIntStrMapFlat ->
                let isk = emitIntStrKey alive key
                    valExtract = if lm.kind == LinearTupleIntStrMapFlat then "__e.clone()" else "__e.1.clone()"
                in Just ("{ " <> isk.bind <> lm.varName <> ".get(&(" <> isk.k0 <> ", " <> mapPrefix <> "__PurustFlatStrKey::from_str(" <> isk.k1 <> "))).map(|__e| " <> optVal valExtract <> ") }")
              Just (OrdTuple OrdInt OrdString), Just lm | lm.kind == LinearTupleIntStrMapBorrowedInt ->
                let isk = emitIntStrKey alive key
                in Just ("{ " <> isk.bind <> lm.varName <> ".get(&(" <> isk.k0 <> ", " <> isk.k1 <> ")).copied().map(|__e| " <> optInt "__e" <> ") }")
              Just kKind, Just lm | lm.kind == LinearFoldHashMap kKind ->
                let fk = emitFoldHashMapKey kKind alive key
                    valExpr = case localVarName mp >>= \nm -> Map.lookup nm reuseContext.linearMapScalarRec of
                      Just sRec -> "purust_core::" <> sRec.structName <> "::into_value(*__e)"
                      Nothing -> "__e.clone()"
                in Just ("{ " <> fk.bind <> lm.varName <> ".get(" <> fk.refExpr <> ").map(|__e| " <> optVal valExpr <> ") }")
              _, _ ->
                if maybe false (\nm -> Map.member nm reuseContext.flatMapVars) (localVarName mp) then Nothing
                else
                  let Tuple mBind mRef = emitBorrowedMap (Set.union alive (freeVariables key)) mp
                  in case keyKind of
                    Just OrdInt ->
                      let kCode = emitBoxed Int (Set.union alive (freeVariables mp)) key
                      in Just ("{ let __mk_k: i64 = " <> kCode <> "; " <> mBind <> mapPrefix <> "__purust_map_lookup_int_ref(__mk_k, " <> mRef <> ").map(|__mv| " <> optVal "__mv.clone()" <> ") }")
                    Just (OrdTuple OrdInt OrdInt) ->
                      let pk = emitPairIntKey (Set.union alive (freeVariables mp)) key
                      in Just ("{ " <> pk.bind <> "let __mk_p: (i64, i64) = " <> pk.pairExpr <> "; " <> mBind <> mapPrefix <> "__purust_map_lookup_pair_ref(__mk_p, " <> mRef <> ").map(|__mv| " <> optVal "__mv.into_owned()" <> ") }")
                    Just OrdString ->
                      let Tuple kBind kRef = emitBorrowedStr (Set.union alive (freeVariables mp)) key
                      in Just ("{ " <> kBind <> mBind <> mapPrefix <> "__purust_map_lookup_str_cow(" <> kRef <> ", " <> mRef <> ").map(|__mv| " <> optVal "__mv.into_owned()" <> ") }")
                    _ -> Nothing
        _ -> Nothing
    _ -> Nothing

emitMapIntrinsicCallMode
  :: EmitExprFn -> Maybe FlatMapKind
  -> Map.Map String String
  -> ValueEnums
  -> String
  -> Set.Set String
  -> ReuseContext
  -> Maybe LoopContext
  -> Map.Map String ExprType
  -> Map.Map String (Array (Tuple String ExprType))
  -> Map.Map String ExprType
  -> Set.Set String
  -> ExprType
  -> NeutralExpr
  -> Array NeutralExpr
  -> Maybe String
emitMapIntrinsicCallMode emitExpr flatMode renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound alive appTy fn argsArr =
  let
    hasMapAdt = Map.member "Data_Map_Internal_Node" aritiesMap
      && Map.member "Data_Tuple_Tuple" aritiesMap
      && Map.member "Data_Maybe_Just" aritiesMap
      && Map.member "Data_Ord_ordInt" aritiesMap
    hasTupleAdt = Map.member "Data_Tuple_Tuple" aritiesMap
    isSizeOrEmptyCandidate = case directCallName currentMod fn, argsArr of
      Just fnNm, [ _ ] ->
        fnNm == "Data_Map_Internal_size" || fnNm == "Data_Set_size" || fnNm == "Data_Map_Internal_isEmpty" || fnNm == "Data_Set_isEmpty"
      _, _ -> false
    isFoldCandidate = hasMapAdt && case stripCodegenWrappers fn, argsArr of
      NeutralExpr (Accessor _ (GetProp propName)), [ _, _, _ ] ->
        propName == "foldl" || propName == "foldlWithIndex"
      _, [ _, _, _, _ ] ->
        directCallName currentMod fn == Just "Data_Foldable_foldl" || directCallName currentMod fn == Just "Data_FoldableWithIndex_foldlWithIndex"
      _, _ -> false
    matchedCall =
      if isSizeOrEmptyCandidate || isFoldCandidate then Nothing
      else MapIntrinsics.matchMapIntrinsicCall currentMod reuseContext.localOrdKinds hasMapAdt hasTupleAdt fn argsArr
  in if not isSizeOrEmptyCandidate && not isFoldCandidate && isNothing matchedCall then Nothing
     else emitMapIntrinsicCallResolved emitExpr flatMode renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound alive appTy fn argsArr

emitMapIntrinsicCallResolved
  :: EmitExprFn -> Maybe FlatMapKind
  -> Map.Map String String
  -> ValueEnums
  -> String
  -> Set.Set String
  -> ReuseContext
  -> Maybe LoopContext
  -> Map.Map String ExprType
  -> Map.Map String (Array (Tuple String ExprType))
  -> Map.Map String ExprType
  -> Set.Set String
  -> ExprType
  -> NeutralExpr
  -> Array NeutralExpr
  -> Maybe String
emitMapIntrinsicCallResolved emitExpr flatMode renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound alive appTy fn argsArr =
  let
    { hasMapAdt
    , hasTupleAdt
    , mapPrefix
    , mapTy
    , alterFnTy
    , emitBoxed
    , emitBorrowedMapTag
    , emitBorrowedMap
    , emitBorrowedStr
    , emitOrdValueCmp
    , emitFnValueCmp
    , emitBorrowedKeyAndCmp
    , emitStackTupleInsertKey
    , emitPairIntKey
    , emitIntStrKey
    , emitFoldHashMapKey
    , retMap
    , retMaybe
    , retBool
    , emitCombine
    , emitPredClosure
    , emitMapStreamToVec
    , emitMapStreamToStrHm
    , emitMapFoldCall
    , callToStream
    } = mkMapEmitHelpers emitExpr renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound alive appTy fn argsArr
    flatSizeCall = case directCallName currentMod fn, argsArr of
      Just fnNm, [ mp ]
        | fnNm == "Data_Map_Internal_size" || fnNm == "Data_Set_size" ->
            case localVarName mp >>= \nm -> Map.lookup nm reuseContext.linearLoopMaps of
              Just lm -> Just (boxUnbox renames valueEnums globalClassFields currentMod appTy Int ("(" <> lm.varName <> ".len() as i64)"))
              Nothing -> case localVarName mp of
                Just nm | Map.member nm reuseContext.flatMapVars ->
                  Just (boxUnbox renames valueEnums globalClassFields currentMod appTy Int ("(" <> nm <> ".len() as i64)"))
                _ | hasMapAdt ->
                  let Tuple mBind mRef = emitBorrowedMap alive mp
                  in Just (boxUnbox renames valueEnums globalClassFields currentMod appTy Int ("{ " <> mBind <> mapPrefix <> "__purust_map_sz(" <> mRef <> ") }"))
                _ -> Nothing
      Just fnNm, [ mp ]
        | fnNm == "Data_Map_Internal_isEmpty" || fnNm == "Data_Set_isEmpty" ->
            case localVarName mp >>= \nm -> Map.lookup nm reuseContext.linearLoopMaps of
              Just lm -> Just (boxUnbox renames valueEnums globalClassFields currentMod appTy Boolean (lm.varName <> ".is_empty()"))
              Nothing -> case localVarName mp of
                Just nm | Map.member nm reuseContext.flatMapVars ->
                  Just (boxUnbox renames valueEnums globalClassFields currentMod appTy Boolean (nm <> ".is_empty()"))
                _ | hasMapAdt ->
                  let Tuple mBind mRef = emitBorrowedMap alive mp
                  in Just (boxUnbox renames valueEnums globalClassFields currentMod appTy Boolean ("{ " <> mBind <> "(" <> mapPrefix <> "__purust_map_sz(" <> mRef <> ") == 0) }"))
                _ -> Nothing
      _, _ -> Nothing
  in case flatSizeCall, emitMapFoldCall of
    Just szCode, _ -> Just szCode
    Nothing, Just foldCode -> Just foldCode
    Nothing, Nothing -> case MapIntrinsics.matchMapIntrinsicCall currentMod reuseContext.localOrdKinds hasMapAdt hasTupleAdt fn argsArr of
      Nothing -> Nothing
      Just call -> case flatMode of
        Just FlatStrHashMap ->
          case call of
            MapFromFoldableArray r -> Just (emitMapStreamToStrHm alive (StreamFromArray r))
            MapFromFoldableWithArray r -> Just (emitMapStreamToStrHm alive (StreamFromArrayWith r))
            _ -> case callToStream call of
              Just st -> Just (emitMapStreamToStrHm alive st)
              Nothing -> Nothing
        Just _ ->
          case call of
            SetFromFoldableArray { keyKind: Just OrdInt, arr } ->
              let aCode = emitBoxed Any alive arr
              in Just ("{ let __mk_arr = " <> aCode <> "; " <> mapPrefix <> "__purust_intset_from_array(&__mk_arr) }")
            MapUnion { keyKind: Just OrdInt, left, right }
              | Just lNm <- localVarName left, Map.lookup lNm reuseContext.flatMapVars == Just FlatIntSet
              , Just rNm <- localVarName right, Map.lookup rNm reuseContext.flatMapVars == Just FlatIntSet ->
                  Just (mapPrefix <> "__purust_intset_union(&" <> lNm <> ", &" <> rNm <> ")")
            MapIntersection { keyKind: Just OrdInt, left, right }
              | Just lNm <- localVarName left, Map.lookup lNm reuseContext.flatMapVars == Just FlatIntSet
              , Just rNm <- localVarName right, Map.lookup rNm reuseContext.flatMapVars == Just FlatIntSet ->
                  Just (mapPrefix <> "__purust_intset_intersection(&" <> lNm <> ", &" <> rNm <> ")")
            MapDifference { keyKind: Just OrdInt, left, right }
              | Just lNm <- localVarName left, Map.lookup lNm reuseContext.flatMapVars == Just FlatIntSet
              , Just rNm <- localVarName right, Map.lookup rNm reuseContext.flatMapVars == Just FlatIntSet ->
                  Just (mapPrefix <> "__purust_intset_difference(&" <> lNm <> ", &" <> rNm <> ")")
            MapFromFoldableArray r ->
              Just (emitMapStreamToVec alive (StreamFromArray r))
            MapFromFoldableWithArray r ->
              Just (emitMapStreamToVec alive (StreamFromArrayWith r))
            _ -> case callToStream call of
              Just st | MapIntrinsics.mapStreamDepth st >= 2 -> Just (emitMapStreamToVec alive st)
              _ -> Nothing
        Nothing -> case callToStream call of
          Just st | MapIntrinsics.mapStreamDepth st >= 2 ->
            retMap ("{ let mut __ms_out = " <> emitMapStreamToVec alive st <> "; " <> mapPrefix <> "__purust_map_from_sorted_slice(&mut __ms_out) }")
          _ -> case call of
            MapLookup { keyKind: Just kOrd, key, map: mp }
              | Just ase <- reuseContext.activeScopedEnv
              , scopedEnvMatchesKeyOrd ase.keyKind kOrd && localVarName mp == Just ase.envParam ->
                  let maybePfx = if currentMod == "Data_Maybe" then "crate::" else "Purs_Data_Maybe::"
                      Tuple kBind getExpr = case ase.keyKind, ase.valKind of
                        ScopedKeyString, ScopedValBoxed -> let Tuple b r = emitBorrowedStr alive key in Tuple b (ase.seVar <> ".get_str_cow(" <> r <> ").map(|__mv| __mv.into_owned())")
                        ScopedKeyString, _ -> let Tuple b r = emitBorrowedStr alive key in Tuple b (ase.seVar <> ".get_str(" <> r <> ").map(|__mv| " <> scopedEnvBoxVal ase.valKind "__mv" <> ")")
                        ScopedKeyInt, ScopedValBoxed -> Tuple "" (ase.seVar <> ".get_int_ref(" <> emitBoxed Int alive key <> ").cloned()")
                        ScopedKeyInt, _ -> Tuple "" (ase.seVar <> ".get_int(" <> emitBoxed Int alive key <> ").map(|__mv| " <> scopedEnvBoxVal ase.valKind "__mv" <> ")")
                  in retMaybe ("{ " <> kBind <> "match " <> getExpr <> " { std::option::Option::Some(__mv) => std::rc::Rc::new(" <> maybePfx <> "Maybe::Just(__mv)), std::option::Option::None => " <> maybePfx <> "Maybe::__purust_ctor_Nothing() } }")
            MapLookup { ord, keyKind, key, map: mp } ->
              case keyKind, localVarName mp >>= \nm -> Map.lookup nm reuseContext.linearLoopMaps of
                Just OrdInt, Just lm | lm.kind == LinearIntMap || lm.kind == LinearRoDenseIntMap || lm.kind == LinearIntBoolPairMap ->
                  let mCall = if lm.kind == LinearIntBoolPairMap then ".get_tuple(&(" <> emitBoxed Int alive key <> "))" else ".get(&(" <> emitBoxed Int alive key <> ")).cloned()"
                      maybePfx = if currentMod == "Data_Maybe" then "crate::" else "Purs_Data_Maybe::"
                  in retMaybe ("{ match " <> lm.varName <> mCall <> " { std::option::Option::Some(__mv) => std::rc::Rc::new(" <> maybePfx <> "Maybe::Just(__mv)), std::option::Option::None => " <> maybePfx <> "Maybe::__purust_ctor_Nothing() } }")
                Just OrdString, Just lm | lm.kind == LinearStringMap ->
                  let kc = emitBorrowedKeyAndCmp keyKind ord key alive
                      maybePfx = if currentMod == "Data_Maybe" then "crate::" else "Purs_Data_Maybe::"
                  in retMaybe ("{ " <> kc.bind <> "match " <> lm.varName <> ".get(" <> kc.keyRef <> ") { std::option::Option::Some(__mv) => std::rc::Rc::new(" <> maybePfx <> "Maybe::Just(__mv.clone())), std::option::Option::None => " <> maybePfx <> "Maybe::__purust_ctor_Nothing() } }")
                Just OrdString, Just lm | lm.kind == LinearStringIntMap ->
                  let kc = emitBorrowedKeyAndCmp keyKind ord key alive
                      maybePfx = if currentMod == "Data_Maybe" then "crate::" else "Purs_Data_Maybe::"
                  in retMaybe ("{ " <> kc.bind <> "match " <> lm.varName <> ".get(" <> kc.keyRef <> ") { std::option::Option::Some(&__mv) => std::rc::Rc::new(" <> maybePfx <> "Maybe::Just(crate::mk_int(__mv))), std::option::Option::None => " <> maybePfx <> "Maybe::__purust_ctor_Nothing() } }")
                Just OrdString, Just lm | lm.kind == LinearRoStrHashMap ->
                  let kc = emitBorrowedKeyAndCmp keyKind ord key alive
                      maybePfx = if currentMod == "Data_Maybe" then "crate::" else "Purs_Data_Maybe::"
                  in retMaybe ("{ " <> kc.bind <> "match " <> lm.varName <> ".get_cow(" <> kc.keyRef <> ") { std::option::Option::Some(__mv) => std::rc::Rc::new(" <> maybePfx <> "Maybe::Just(__mv.into_owned())), std::option::Option::None => " <> maybePfx <> "Maybe::__purust_ctor_Nothing() } }")
                Just (OrdTuple OrdInt OrdString), Just lm | lm.kind == LinearTupleIntStrMap || lm.kind == LinearTupleIntStrMapFlat ->
                  let isk = emitIntStrKey alive key
                      maybePfx = if currentMod == "Data_Maybe" then "crate::" else "Purs_Data_Maybe::"
                      valExtract = if lm.kind == LinearTupleIntStrMapFlat then "__e.clone()" else "__e.1.clone()"
                  in retMaybe ("{ " <> isk.bind <> "match " <> lm.varName <> ".get(&(" <> isk.k0 <> ", " <> mapPrefix <> "__PurustFlatStrKey::from_str(" <> isk.k1 <> "))) { std::option::Option::Some(__e) => std::rc::Rc::new(" <> maybePfx <> "Maybe::Just(" <> valExtract <> ")), std::option::Option::None => " <> maybePfx <> "Maybe::__purust_ctor_Nothing() } }")
                Just (OrdTuple OrdInt OrdString), Just lm | lm.kind == LinearTupleIntStrMapBorrowedInt ->
                  let isk = emitIntStrKey alive key
                      maybePfx = if currentMod == "Data_Maybe" then "crate::" else "Purs_Data_Maybe::"
                  in retMaybe ("{ " <> isk.bind <> "match " <> lm.varName <> ".get(&(" <> isk.k0 <> ", " <> isk.k1 <> ")) { std::option::Option::Some(&__e) => std::rc::Rc::new(" <> maybePfx <> "Maybe::Just(crate::mk_int(__e))), std::option::Option::None => " <> maybePfx <> "Maybe::__purust_ctor_Nothing() } }")
                Just kKind, Just lm | lm.kind == LinearFoldHashMap kKind ->
                  let fk = emitFoldHashMapKey kKind alive key
                      maybePfx = if currentMod == "Data_Maybe" then "crate::" else "Purs_Data_Maybe::"
                      valExpr = case localVarName mp >>= \nm -> Map.lookup nm reuseContext.linearMapScalarRec of
                        Just sRec -> "purust_core::" <> sRec.structName <> "::into_value(*__e)"
                        Nothing -> "__e.clone()"
                  in retMaybe ("{ " <> fk.bind <> "match " <> lm.varName <> ".get(" <> fk.refExpr <> ") { std::option::Option::Some(__e) => std::rc::Rc::new(" <> maybePfx <> "Maybe::Just(" <> valExpr <> ")), std::option::Option::None => " <> maybePfx <> "Maybe::__purust_ctor_Nothing() } }")
                _, _ ->
                  let kc = emitBorrowedKeyAndCmp keyKind ord key (Set.union alive (freeVariables mp))
                  in case keyKind, localVarName mp >>= \nm -> map (Tuple nm) (Map.lookup nm reuseContext.flatMapVars) of
                    Just OrdInt, Just (Tuple fmNm FlatIntHashMap) ->
                      retMaybe ("{ " <> kc.bind <> mapPrefix <> "__purust_inthm_lookup_by(__mk_k, &" <> fmNm <> ") }")
                    Just OrdString, Just (Tuple fmNm FlatStrHashMap) ->
                      retMaybe ("{ " <> kc.bind <> mapPrefix <> "__purust_strhm_lookup_by(" <> kc.keyRef <> ", &" <> fmNm <> ") }")
                    Just OrdString, Just (Tuple fmNm FlatStrBorrowedHashMap) ->
                      retMaybe ("{ " <> kc.bind <> mapPrefix <> "__purust_strref_hm_lookup_by(" <> kc.keyRef <> ", &" <> fmNm <> ") }")
                    Just OrdString, Just (Tuple fmNm FlatStrIntBorrowedHashMap) ->
                      retMaybe ("{ " <> kc.bind <> mapPrefix <> "__purust_strref_i64hm_lookup_by(" <> kc.keyRef <> ", &" <> fmNm <> ") }")
                    Just (OrdTuple OrdInt OrdString), Just (Tuple fmNm FlatTupleHashMap) ->
                      let isk = emitIntStrKey (Set.union alive (freeVariables mp)) key
                      in retMaybe ("{ " <> isk.bind <> mapPrefix <> "__purust_tuplehm_lookup_by(" <> isk.k0 <> ", " <> isk.k1 <> ", &" <> fmNm <> ") }")
                    Just (OrdTuple OrdInt OrdString), Just (Tuple fmNm FlatTupleBorrowedIntHashMap) ->
                      let isk = emitIntStrKey (Set.union alive (freeVariables mp)) key
                      in retMaybe ("{ " <> isk.bind <> mapPrefix <> "__purust_tupleref_i64hm_lookup_by(" <> isk.k0 <> ", " <> isk.k1 <> ", &" <> fmNm <> ") }")
                    _, Just (Tuple fmNm FlatSortedMap) ->
                      retMaybe ("{ " <> kc.bind <> mapPrefix <> "__purust_mapvec_lookup_by(" <> kc.cmpExpr <> ", " <> kc.keyRef <> ", " <> fmNm <> ".as_slice()) }")
                    _, _ ->
                      let Tuple mBind mRef = emitBorrowedMap (Set.union alive (freeVariables key)) mp
                          maybePfx = if currentMod == "Data_Maybe" then "crate::" else "Purs_Data_Maybe::"
                      in case keyKind of
                        Just OrdInt ->
                          let kCode = emitBoxed Int (Set.union alive (freeVariables mp)) key
                          in retMaybe ("{ let __mk_k: i64 = " <> kCode <> "; " <> mBind <> "match " <> mapPrefix <> "__purust_map_lookup_int_ref(__mk_k, " <> mRef <> ") { std::option::Option::Some(__mv) => std::rc::Rc::new(" <> maybePfx <> "Maybe::Just(__mv.clone())), std::option::Option::None => " <> maybePfx <> "Maybe::__purust_ctor_Nothing() } }")
                        Just (OrdTuple OrdInt OrdInt) ->
                          let pk = emitPairIntKey (Set.union alive (freeVariables mp)) key
                          in retMaybe ("{ " <> pk.bind <> "let __mk_p: (i64, i64) = " <> pk.pairExpr <> "; " <> mBind <> "match " <> mapPrefix <> "__purust_map_lookup_pair_ref(__mk_p, " <> mRef <> ") { std::option::Option::Some(__mv) => std::rc::Rc::new(" <> maybePfx <> "Maybe::Just(__mv.into_owned())), std::option::Option::None => " <> maybePfx <> "Maybe::__purust_ctor_Nothing() } }")
                        Just OrdString ->
                          let Tuple kBind kRef = emitBorrowedStr (Set.union alive (freeVariables mp)) key
                          in retMaybe ("{ " <> kBind <> mBind <> "match " <> mapPrefix <> "__purust_map_lookup_str_cow(" <> kRef <> ", " <> mRef <> ") { std::option::Option::Some(__mv) => std::rc::Rc::new(" <> maybePfx <> "Maybe::Just(__mv.into_owned())), std::option::Option::None => " <> maybePfx <> "Maybe::__purust_ctor_Nothing() } }")
                        _ -> retMaybe ("{ " <> kc.bind <> mBind <> mapPrefix <> "__purust_map_lookup_by(" <> kc.cmpExpr <> ", " <> kc.keyRef <> ", " <> mRef <> ") }")
            MapMember { keyKind: Just kOrd, key, map: mp }
              | Just ase <- reuseContext.activeScopedEnv
              , scopedEnvMatchesKeyOrd ase.keyKind kOrd && localVarName mp == Just ase.envParam ->
                  case ase.keyKind of
                    ScopedKeyString -> let Tuple kBind kRef = emitBorrowedStr alive key in retBool ("{ " <> kBind <> ase.seVar <> ".contains_str(" <> kRef <> ") }")
                    ScopedKeyInt -> retBool ("(" <> ase.seVar <> ".contains_int(" <> emitBoxed Int alive key <> "))")
            MapMember { ord, keyKind, key, map: mp } ->
              case keyKind, localVarName mp >>= \nm -> Map.lookup nm reuseContext.linearLoopMaps of
                Just OrdInt, Just lm ->
                  let kCode = emitBoxed Int alive key
                      mth = if lm.kind == LinearIntSet then ".contains" else ".contains_key"
                  in retBool ("(" <> lm.varName <> mth <> "(&(" <> kCode <> ")))")
                Just OrdString, Just lm | lm.kind == LinearStringMap || lm.kind == LinearStringIntMap || lm.kind == LinearRoStrHashMap ->
                  case lm.kind, localVarName key >>= \nm -> map (Tuple nm) (Map.lookup nm reuseContext.packedStr7Vars) of
                    LinearRoStrHashMap, Just (Tuple nm pkVar) ->
                      if Set.member nm reuseContext.borrowedStrVars then
                        retBool ("(if " <> pkVar <> " != 0 { " <> lm.varName <> ".contains_key_packed(" <> pkVar <> ") } else { " <> lm.varName <> ".contains_key(" <> nm <> ") })")
                      else
                        retBool ("(" <> lm.varName <> ".contains_key_packed(" <> pkVar <> "))")
                    _, _ ->
                      let kc = emitBorrowedKeyAndCmp keyKind ord key alive
                      in retBool ("{ " <> kc.bind <> lm.varName <> ".contains_key(" <> kc.keyRef <> ") }")
                Just (OrdTuple OrdInt OrdString), Just lm | lm.kind == LinearTupleIntStrMap || lm.kind == LinearTupleIntStrMapFlat ->
                  let isk = emitIntStrKey alive key
                  in retBool ("{ " <> isk.bind <> lm.varName <> ".contains_key(&(" <> isk.k0 <> ", " <> mapPrefix <> "__PurustFlatStrKey::from_str(" <> isk.k1 <> "))) }")
                Just (OrdTuple OrdInt OrdString), Just lm | lm.kind == LinearTupleIntStrMapBorrowedInt ->
                  let isk = emitIntStrKey alive key
                  in retBool ("{ " <> isk.bind <> lm.varName <> ".contains_key(&(" <> isk.k0 <> ", " <> isk.k1 <> ")) }")
                Just kKind, Just lm | lm.kind == LinearFoldHashMap kKind ->
                  let fk = emitFoldHashMapKey kKind alive key
                  in retBool ("{ " <> fk.bind <> lm.varName <> ".contains_key(" <> fk.refExpr <> ") }")
                _, _ -> case keyKind, localVarName mp >>= \nm -> map (Tuple nm) (Map.lookup nm reuseContext.flatMapVars) of
                  Just OrdInt, Just (Tuple fmNm FlatIntSet) ->
                    let kCode = emitBoxed Int alive key
                    in retBool ("(" <> fmNm <> ".contains(&(" <> kCode <> ")))")
                  Just OrdInt, Just (Tuple fmNm FlatIntHashMap) ->
                    let kCode = emitBoxed Int alive key
                    in retBool ("(" <> fmNm <> ".contains_key(&(" <> kCode <> ")))")
                  Just OrdString, Just (Tuple fmNm FlatStrHashMap) ->
                    let kc = emitBorrowedKeyAndCmp keyKind ord key alive
                    in retBool ("{ " <> kc.bind <> fmNm <> ".contains_key(" <> kc.keyRef <> ") }")
                  Just OrdString, Just (Tuple fmNm FlatStrBorrowedHashMap) ->
                    let kc = emitBorrowedKeyAndCmp keyKind ord key alive
                    in retBool ("{ " <> kc.bind <> fmNm <> ".contains_key(" <> kc.keyRef <> ") }")
                  Just OrdString, Just (Tuple fmNm FlatStrIntBorrowedHashMap) ->
                    let kc = emitBorrowedKeyAndCmp keyKind ord key alive
                    in retBool ("{ " <> kc.bind <> fmNm <> ".contains_key(" <> kc.keyRef <> ") }")
                  Just (OrdTuple OrdInt OrdString), Just (Tuple fmNm FlatTupleHashMap) ->
                    let isk = emitIntStrKey alive key
                    in retBool ("{ " <> isk.bind <> fmNm <> ".contains_key(&(" <> isk.k0 <> ", " <> mapPrefix <> "__PurustFlatStrKey::from_str(" <> isk.k1 <> "))) }")
                  Just (OrdTuple OrdInt OrdString), Just (Tuple fmNm FlatTupleBorrowedIntHashMap) ->
                    let isk = emitIntStrKey alive key
                    in retBool ("{ " <> isk.bind <> fmNm <> ".contains_key(&(" <> isk.k0 <> ", " <> isk.k1 <> ")) }")
                  _, Just (Tuple fmNm FlatSortedMap) ->
                    let kc = emitBorrowedKeyAndCmp keyKind ord key alive
                    in retBool ("{ " <> kc.bind <> mapPrefix <> "__purust_mapvec_member_by(" <> kc.cmpExpr <> ", " <> kc.keyRef <> ", " <> fmNm <> ".as_slice()) }")
                  _, _ ->
                    let Tuple mBind mRef = emitBorrowedMap (Set.union alive (freeVariables key)) mp
                    in case keyKind of
                      Just OrdInt ->
                        let kCode = emitBoxed Int (Set.union alive (freeVariables mp)) key
                        in retBool ("{ let __mk_k: i64 = " <> kCode <> "; " <> mBind <> mapPrefix <> "__purust_map_member_int(__mk_k, " <> mRef <> ") }")
                      Just (OrdTuple OrdInt OrdInt) ->
                        let pk = emitPairIntKey (Set.union alive (freeVariables mp)) key
                        in retBool ("{ " <> pk.bind <> "let __mk_p: (i64, i64) = " <> pk.pairExpr <> "; " <> mBind <> mapPrefix <> "__purust_map_member_pair(__mk_p, " <> mRef <> ") }")
                      Just OrdString ->
                        let kc = emitBorrowedKeyAndCmp keyKind ord key (Set.union alive (freeVariables mp))
                        in retBool ("{ " <> kc.bind <> mBind <> mapPrefix <> "__purust_map_member_str(" <> kc.keyRef <> ", " <> mRef <> ") }")
                      _ ->
                        let kc = emitBorrowedKeyAndCmp keyKind ord key (Set.union alive (freeVariables mp))
                        in retBool ("{ " <> kc.bind <> mBind <> mapPrefix <> "__purust_map_member_by(" <> kc.cmpExpr <> ", " <> kc.keyRef <> ", " <> mRef <> ") }")
            MapDelete { ord, keyKind, key, map: mp } ->
              case keyKind, localVarName mp >>= \nm -> Map.lookup nm reuseContext.linearLoopMaps of
                Just kKind, Just lm | lm.kind == LinearFoldHashMap kKind ->
                  let fk = emitFoldHashMapKey kKind alive key
                  in case localVarName mp >>= \nm -> Map.lookup nm reuseContext.linearMapScalarRec of
                    Just _ -> Just ("{ " <> fk.bind <> "let _ = " <> lm.varName <> ".remove(" <> fk.refExpr <> "); }")
                    Nothing -> Just ("{ " <> fk.bind <> "if let std::option::Option::Some(__old) = " <> lm.varName <> ".remove(" <> fk.refExpr <> ") { __old.drop_fast(); } }")
                _, _ ->
                  let mCode = emitBoxed mapTy (if keyKind == Just OrdString then Set.union alive (freeVariables key) else alive) mp
                  in case keyKind of
                    Just OrdInt ->
                      let kCode = emitBoxed Int (Set.union alive (freeVariables mp)) key
                      in retMap ("{ let __mk_k: i64 = " <> kCode <> "; " <> mapPrefix <> "__purust_map_delete_int(__mk_k, " <> mCode <> ") }")
                    Just (OrdTuple OrdInt OrdInt) ->
                      let pk = emitPairIntKey (Set.union alive (freeVariables mp)) key
                      in retMap ("{ " <> pk.bind <> "let __mk_p: (i64, i64) = " <> pk.pairExpr <> "; " <> mapPrefix <> "__purust_map_delete_pair(__mk_p, " <> mCode <> ") }")
                    Just OrdString ->
                      let Tuple kBind kRef = emitBorrowedStr (Set.union alive (freeVariables mp)) key
                      in retMap ("{ " <> kBind <> "let __mk_k: &str = " <> kRef <> "; " <> mapPrefix <> "__purust_map_delete_str(__mk_k, " <> mCode <> ") }")
                    _ ->
                      let kc = emitBorrowedKeyAndCmp keyKind ord key (Set.union alive (freeVariables mp))
                      in retMap ("{ " <> kc.bind <> "let __mk_cmp_del = " <> kc.cmpExpr <> "; " <> mapPrefix <> "__purust_map_delete_by(&__mk_cmp_del, " <> kc.keyRef <> ", " <> mCode <> ") }")
            MapInsert { keyKind: Just kKind, key, val, map: mp }
              | Just lm <- localVarName mp >>= \nm -> Map.lookup nm reuseContext.linearLoopMaps
              , lm.kind == LinearFoldHashMap kKind ->
                  let fk = emitFoldHashMapKey kKind (Set.union alive (freeVariables val)) key
                  in case localVarName mp >>= \nm -> Map.lookup nm reuseContext.linearMapScalarRec of
                    Just sRec ->
                      let vRec = emitExpr renames valueEnums currentMod allZeroArity (reuseContext { targetUnboxedRet = Just (UnboxedClosedRecord sRec.structName) }) Nothing aritiesMap globalClassFields bound (Set.unions [ alive, freeVariables mp, freeVariables key ]) false val
                      in Just ("{ " <> fk.bind <> "let _ = " <> lm.varName <> ".insert(" <> fk.ownedExpr <> ", " <> vRec <> "); }")
                    Nothing ->
                      let vCode = emitBoxed Any (Set.unions [ alive, freeVariables mp, freeVariables key ]) val
                      in Just ("{ " <> fk.bind <> "if let std::option::Option::Some(__old) = " <> lm.varName <> ".insert(" <> fk.ownedExpr <> ", " <> vCode <> ") { __old.drop_fast(); } }")
            MapInsert { ord, keyKind, key, val, map: mp } ->
              let restAfterKey = Set.unions [ alive, freeVariables val, freeVariables mp ]
                  -- Fuse `Map.insert k (case Map.lookup k m of { Just v -> j; Nothing -> n }) m`
                  -- into a single-traversal `__purust_map_alter_opt_key_by` call!
                  embeddedLookupAlter = case keyKind of
                    Just kKind | kKind == OrdString || kKind == OrdInt || kKind == OrdNumber ->
                      case stripCodegenWrappers val of
                        NeutralExpr (Let lkMbId lkLvl lkVal lkBody) ->
                          let lkNm = case lkMbId of
                                Just (Ident s) -> sanitizeIdent s
                                Nothing -> "lvl_" <> show (unwrap lkLvl)
                              hasMapAdt' = Map.member "Data_Map_Internal_Node" aritiesMap
                                && Map.member "Data_Tuple_Tuple" aritiesMap
                                && Map.member "Data_Maybe_Just" aritiesMap
                                && Map.member "Data_Ord_ordInt" aritiesMap
                              lkCall = case stripCodegenWrappers lkVal of
                                NeutralExpr (App lFn lAs) -> MapIntrinsics.matchMapIntrinsicCall currentMod reuseContext.localOrdKinds hasMapAdt' true lFn (NonEmptyArray.toArray lAs)
                                NeutralExpr (UncurriedApp lFn lAs) -> MapIntrinsics.matchMapIntrinsicCall currentMod reuseContext.localOrdKinds hasMapAdt' true lFn lAs
                                _ -> Nothing
                          in case lkCall of
                            Just (MapLookup lr)
                              | lr.keyKind == keyKind
                              , eqPureKeyExpr lr.key key
                              , eqPureKeyExpr lr.map mp ->
                                  let fVar = "__purust_emb_mlk_" <> lkNm
                                      mpFvs = freeVariables mp
                                  in case extractFusedPeekBranch lkNm fVar lkBody of
                                    Just br
                                      | Set.isEmpty (Set.intersection mpFvs (freeVariables br.justArm))
                                      , Set.isEmpty (Set.intersection mpFvs (freeVariables br.nothingArm)) ->
                                          let jBound = Map.insert fVar Any bound
                                              armFvs = Set.union (Set.delete fVar (freeVariables br.justArm)) (freeVariables br.nothingArm)
                                              keyFvsE = if kKind == OrdString then freeVariables key else Set.empty
                                              jAlive = Set.delete fVar (Set.unions [ alive, armFvs, keyFvsE ])
                                              nAlive = Set.unions [ alive, armFvs, keyFvsE ]
                                              jRaw = emitExpr renames valueEnums currentMod allZeroArity reuseContext Nothing aritiesMap globalClassFields jBound jAlive false br.justArm
                                              jBox = boxUnbox renames valueEnums globalClassFields currentMod Any (inferTypeExpr currentMod aritiesMap globalClassFields jBound br.justArm) jRaw
                                              nRaw = emitExpr renames valueEnums currentMod allZeroArity reuseContext Nothing aritiesMap globalClassFields bound nAlive false br.nothingArm
                                              nBox = boxUnbox renames valueEnums globalClassFields currentMod Any (inferTypeExpr currentMod aritiesMap globalClassFields bound br.nothingArm) nRaw
                                              optFn = "&|__ma_opt: std::option::Option<crate::UnknownType>| -> std::option::Option<crate::UnknownType> { match __ma_opt { std::option::Option::Some(mut " <> fVar <> ") => std::option::Option::Some(" <> jBox <> "), std::option::Option::None => std::option::Option::Some(" <> nBox <> ") } }"
                                              mCode' = emitBoxed mapTy (Set.unions [ alive, armFvs, keyFvsE ]) mp
                                          in case kKind of
                                            OrdString ->
                                              let Tuple kBind kRef = emitBorrowedStr restAfterKey key
                                              in Just (retMap ("{ " <> kBind <> "let __mk_k: &str = " <> kRef <> "; " <> mapPrefix <> "__purust_map_alter_opt_key_by(&" <> mapPrefix <> "__purust_cmp_key_str, " <> optFn <> ", true, __mk_k, &|| purust_core::Value::String(__mk_k.to_owned()), " <> mCode' <> ") }"))
                                            OrdInt ->
                                              let kInt = emitBoxed Int restAfterKey key
                                                  altFn = "|__ma_opt: std::option::Option<crate::UnknownType>| -> (std::option::Option<crate::UnknownType>, ()) { (match __ma_opt { std::option::Option::Some(mut " <> fVar <> ") => std::option::Option::Some(" <> jBox <> "), std::option::Option::None => std::option::Option::Some(" <> nBox <> ") }, ()) }"
                                              in Just (retMap ("{ let __mk_k: i64 = " <> kInt <> "; " <> mapPrefix <> "__purust_map_alter_in_place_int(__mk_k, " <> altFn <> ", " <> mCode' <> ").0 }"))
                                            OrdNumber ->
                                              let kNum = emitBoxed Number restAfterKey key
                                              in Just (retMap ("{ let __mk_k: f64 = " <> kNum <> "; " <> mapPrefix <> "__purust_map_alter_opt_key_by(&" <> mapPrefix <> "__purust_cmp_key_num, " <> optFn <> ", true, &__mk_k, &|| purust_core::Value::Number(__mk_k), " <> mCode' <> ") }"))
                                            _ -> Nothing
                                    _ -> Nothing
                            _ -> Nothing
                        _ -> Nothing
                    _ -> Nothing
              in case embeddedLookupAlter of
                Just fusedRes -> fusedRes
                Nothing ->
                  let vCode = emitBoxed Any (Set.unions [ alive, freeVariables mp, if keyKind == Just OrdString then freeVariables key else Set.empty ]) val
                      mCode = emitBoxed mapTy (if keyKind == Just OrdString then Set.union alive (freeVariables key) else alive) mp
                  in case keyKind of
                    Just OrdString ->
                      case stripCodegenWrappers key of
                        NeutralExpr (Lit (LitString _)) ->
                          let Tuple kBind kRef = emitBorrowedStr restAfterKey key
                          in retMap ("{ " <> kBind <> "let __mk_k: &str = " <> kRef <> "; " <> mapPrefix <> "__purust_map_insert_str(__mk_k, " <> vCode <> ", " <> mCode <> ") }")
                        NeutralExpr (Local (Just (Ident n)) _) ->
                          let nSan = sanitizeIdent n
                              localTy = fromMaybe Any (Map.lookup nSan bound)
                          in if Set.member nSan reuseContext.borrowedStrVars || Set.member nSan reuseContext.stackStrVars then
                               let Tuple kBind kRef = emitBorrowedStr restAfterKey key
                               in retMap ("{ " <> kBind <> "let __mk_k: &str = " <> kRef <> "; " <> mapPrefix <> "__purust_map_insert_str(__mk_k, " <> vCode <> ", " <> mCode <> ") }")
                             else if unwrapType localTy == String then
                               retMap (mapPrefix <> "__purust_map_insert_purs_str(&" <> nSan <> ", " <> vCode <> ", " <> mCode <> ")")
                             else
                               let Tuple kBind kRef = emitBorrowedStr restAfterKey key
                               in retMap ("{ " <> kBind <> "let __mk_k: &str = " <> kRef <> "; " <> mapPrefix <> "__purust_map_insert_str(__mk_k, " <> vCode <> ", " <> mCode <> ") }")
                        _ ->
                          if unwrapType (inferTypeExpr currentMod aritiesMap globalClassFields bound key) == String then
                            retMap ("{ let __mk_kp: purust_core::PursString = " <> emitBoxed String restAfterKey key <> "; " <> mapPrefix <> "__purust_map_insert_purs_str(&__mk_kp, " <> vCode <> ", " <> mCode <> ") }")
                          else
                            let Tuple kBind kRef = emitBorrowedStr restAfterKey key
                            in retMap ("{ " <> kBind <> "let __mk_k: &str = " <> kRef <> "; " <> mapPrefix <> "__purust_map_insert_str(__mk_k, " <> vCode <> ", " <> mCode <> ") }")
                    Just OrdInt ->
                      let intRekeyDel = case stripCodegenWrappers mp of
                            NeutralExpr (App dFn dAs) -> case MapIntrinsics.matchMapIntrinsicCall currentMod reuseContext.localOrdKinds true true dFn (NonEmptyArray.toArray dAs) of
                              Just (MapDelete dr) | dr.keyKind == Just OrdInt, isNothing (localVarName dr.map >>= \nm -> Map.lookup nm reuseContext.linearLoopMaps), Set.isEmpty (Set.intersection (freeVariables dr.map) (freeVariables val)) ->
                                Just { oldKey: dr.key, baseMap: dr.map }
                              _ -> Nothing
                            NeutralExpr (UncurriedApp dFn dAs) -> case MapIntrinsics.matchMapIntrinsicCall currentMod reuseContext.localOrdKinds true true dFn dAs of
                              Just (MapDelete dr) | dr.keyKind == Just OrdInt, isNothing (localVarName dr.map >>= \nm -> Map.lookup nm reuseContext.linearLoopMaps), Set.isEmpty (Set.intersection (freeVariables dr.map) (freeVariables val)) ->
                                Just { oldKey: dr.key, baseMap: dr.map }
                              _ -> Nothing
                            _ -> Nothing
                      in case intRekeyDel of
                        Just rk ->
                          let aliveAfterOld = Set.unions [ alive, freeVariables key, freeVariables val, freeVariables rk.baseMap ]
                              aliveAfterNew = Set.unions [ alive, freeVariables val, freeVariables rk.baseMap ]
                              oldKCode = emitBoxed Int aliveAfterOld rk.oldKey
                              newKCode = emitBoxed Int aliveAfterNew key
                              rkMCode = emitBoxed mapTy alive rk.baseMap
                              reuseMakerMb = case stripCodegenWrappers val of
                                NeutralExpr (Lit (LitRecord props))
                                  | not (Array.null props)
                                  , ks <- map (\(Prop k _) -> k) props
                                  , labels <- Array.nub (Array.sortBy compare ks)
                                  , Array.length labels == Array.length props
                                  , shapeKey <- String.joinWith "," labels
                                  , sn <- recordStructName renames ks
                                  , sn /= "Record_a" && Set.member shapeKey reuseContext.knownRecordShapes ->
                                      let valAlive = Set.union alive (freeVariables rk.baseMap)
                                          staged = Array.mapWithIndex (\i (Prop k ve) ->
                                            let restF = Array.foldl (\acc (Prop _ v2) -> Set.union acc (freeVariables v2)) valAlive (Array.drop (i + 1) props)
                                                mbFk = lookupRecordFieldKind reuseContext.typedRecordLayouts sn k
                                                mbRk = lookupRecordRefFieldKind reuseContext.typedRecordLayouts sn k
                                                vTy = inferTypeExpr currentMod aritiesMap globalClassFields bound ve
                                                tTy = case mbFk of
                                                  Just fk -> fieldKindExprType fk
                                                  Nothing -> case mbRk of
                                                    Just FieldString -> String
                                                    _ -> Any
                                                vRaw = emitExpr renames valueEnums currentMod allZeroArity reuseContext Nothing aritiesMap globalClassFields bound restF false ve
                                                vConv = boxUnbox renames valueEnums globalClassFields currentMod tTy vTy vRaw
                                                tmp = "__rk_rf_" <> show i
                                                fIdent = recordFieldIdent renames k
                                                initRhs = case mbFk of
                                                  Just fk -> fieldKindStoreExpr fk tmp
                                                  Nothing -> case mbRk of
                                                    Just FieldString -> tmp
                                                    Just refK -> refFieldStoreFromValue refK tmp
                                                    Nothing -> "std::option::Option::Some(" <> tmp <> ")"
                                            in { decl: "let " <> tmp <> " = " <> vConv <> "; "
                                               , mutStmt: emitRecordFieldMutWithRef mbFk mbRk "__rm" fIdent tTy tmp
                                               , initPair: fIdent <> ": " <> initRhs
                                               }
                                          ) props
                                      in Just ("|__rk_old| { " <> String.joinWith "" (map _.decl staged) <> "if let std::option::Option::Some(mut __rv) = __rk_old { if let std::option::Option::Some(__rm) = purust_core::" <> sn <> "::make_mut_in_value(&mut __rv) { " <> String.joinWith " " (map _.mutStmt staged) <> " __rv } else { purust_core::" <> sn <> "::into_value(" <> sn <> " { " <> String.joinWith ", " (map _.initPair staged) <> ", ..Default::default() }) } } else { purust_core::" <> sn <> "::into_value(" <> sn <> " { " <> String.joinWith ", " (map _.initPair staged) <> ", ..Default::default() }) } }")
                                NeutralExpr (CtorSaturated (Qualified mbMod _) _ (ProperName tyNameStr) (Ident ctorName) fields)
                                  | not (Array.null fields)
                                  , isNothing reuseContext.activeArena
                                  , ctorModStr <- case mbMod of
                                      Just (ModuleName mn) -> String.replaceAll (Pattern ".") (Replacement "_") mn
                                      Nothing -> currentMod
                                  , not (isValueEnum valueEnums ctorModStr tyNameStr)
                                  , ctorFqn <- ctorModStr <> "_" <> sanitizeIdent ctorName
                                  , Just ctorTy <- Map.lookup ctorFqn aritiesMap ->
                                      let ctorArgTys = extractAllArgTypes ctorTy
                                          ctorEnum = if ctorModStr == currentMod then "crate::" <> sanitizeIdent tyNameStr else "Purs_" <> ctorModStr <> "::" <> sanitizeIdent tyNameStr
                                          cClean = sanitizeIdent ctorName
                                          valAlive = Set.union alive (freeVariables rk.baseMap)
                                          staged = Array.mapWithIndex (\i (Tuple _ fe) ->
                                            let restF = Array.foldl (\acc (Tuple _ v2) -> Set.union acc (freeVariables v2)) valAlive (Array.drop (i + 1) fields)
                                                eTy = fromMaybe Any (Array.index ctorArgTys i)
                                                eRepr = codegenExprTypeWithValueEnums valueEnums currentMod false eTy
                                                feTy = unwrapType (inferTypeExpr currentMod aritiesMap globalClassFields bound fe)
                                                isValField = eRepr == "crate::UnknownType" || eRepr == "purust_core::Value"
                                                scalarTag = if isValField then case feTy of
                                                  Int -> Just { ty: Int, pat: "purust_core::Value::Int", mk: "crate::mk_int" }
                                                  Number -> Just { ty: Number, pat: "purust_core::Value::Number", mk: "crate::mk_number" }
                                                  Boolean -> Just { ty: Boolean, pat: "purust_core::Value::Bool", mk: "crate::mk_bool" }
                                                  Char -> Just { ty: Char, pat: "purust_core::Value::Char", mk: "crate::mk_char" }
                                                  _ -> Nothing
                                                  else Nothing
                                                stageTy = case scalarTag of
                                                  Just st -> st.ty
                                                  Nothing -> eTy
                                                fCode = emitBoxed stageTy restF fe
                                                tmp = "__rk_cf_" <> show i
                                                ctorArg = case scalarTag of
                                                  Just st -> st.mk <> "(" <> tmp <> ")"
                                                  Nothing -> tmp
                                                slotVar = "__rk_sf_" <> show i
                                                assignStmt = case scalarTag of
                                                  Just st -> "if let " <> st.pat <> "(ref mut __sn) = *" <> slotVar <> " { *__sn = " <> tmp <> "; } else { std::mem::replace(" <> slotVar <> ", " <> st.mk <> "(" <> tmp <> ")).drop_fast(); } "
                                                  Nothing ->
                                                    if isValField then "std::mem::replace(" <> slotVar <> ", " <> tmp <> ").drop_fast(); "
                                                    else "*" <> slotVar <> " = " <> tmp <> "; "
                                            in { decl: "let " <> tmp <> " = " <> fCode <> "; ", ctorArg, slotVar, assignStmt, isValField }
                                          ) fields
                                          ctorExpr = ctorEnum <> "::" <> cClean <> "(" <> String.joinWith ", " (map _.ctorArg staged) <> ")"
                                          inPlaceBody =
                                            if Array.any _.isValField staged then
                                              "if let " <> ctorEnum <> "::" <> cClean <> "(" <> String.joinWith ", " (map _.slotVar staged) <> ") = __slot { " <> String.joinWith "" (map _.assignStmt staged) <> "} else { *__slot = " <> ctorExpr <> "; }"
                                            else
                                              "*__slot = " <> ctorExpr <> ";"
                                      in Just ("|__rk_old| { " <> String.joinWith "" (map _.decl staged) <> "if let std::option::Option::Some(std::result::Result::Ok(mut __rc)) = __rk_old.map(purust_core::adt_try_from_value::<" <> ctorEnum <> ">) { if let std::option::Option::Some(__slot) = std::rc::Rc::get_mut(&mut __rc) { " <> inPlaceBody <> " return purust_core::Value::box_shared(__rc); } } purust_core::Value::box_shared(std::rc::Rc::new(" <> ctorExpr <> ")) }")
                                _ -> Nothing
                          in case reuseMakerMb of
                            Just maker ->
                              retMap ("{ let __mk_ok: i64 = " <> oldKCode <> "; let __mk_nk: i64 = " <> newKCode <> "; " <> mapPrefix <> "__purust_map_rekey_reuse_int(__mk_ok, __mk_nk, " <> maker <> ", " <> rkMCode <> ") }")
                            Nothing ->
                              let rkVCode = emitBoxed Any (Set.union alive (freeVariables rk.baseMap)) val
                              in retMap ("{ let __mk_ok: i64 = " <> oldKCode <> "; let __mk_nk: i64 = " <> newKCode <> "; " <> mapPrefix <> "__purust_map_rekey_int(__mk_ok, __mk_nk, " <> rkVCode <> ", " <> rkMCode <> ") }")
                        Nothing ->
                          let kInt = emitBoxed Int restAfterKey key
                          in retMap ("{ let __mk_k: i64 = " <> kInt <> "; " <> mapPrefix <> "__purust_map_insert_int(__mk_k, " <> vCode <> ", " <> mCode <> ") }")
                    Just (OrdTuple OrdInt OrdInt) ->
                      let rekeyDel = case stripCodegenWrappers mp of
                            NeutralExpr (App dFn dAs) -> case MapIntrinsics.matchMapIntrinsicCall currentMod reuseContext.localOrdKinds true true dFn (NonEmptyArray.toArray dAs) of
                              Just (MapDelete dr) | dr.keyKind == Just (OrdTuple OrdInt OrdInt), isNothing (localVarName dr.map >>= \nm -> Map.lookup nm reuseContext.linearLoopMaps) ->
                                Just { oldKey: dr.key, baseMap: dr.map }
                              _ -> Nothing
                            NeutralExpr (UncurriedApp dFn dAs) -> case MapIntrinsics.matchMapIntrinsicCall currentMod reuseContext.localOrdKinds true true dFn dAs of
                              Just (MapDelete dr) | dr.keyKind == Just (OrdTuple OrdInt OrdInt), isNothing (localVarName dr.map >>= \nm -> Map.lookup nm reuseContext.linearLoopMaps) ->
                                Just { oldKey: dr.key, baseMap: dr.map }
                              _ -> Nothing
                            _ -> Nothing
                      in case rekeyDel of
                        Just rk ->
                          let aliveAfterOld = Set.unions [ alive, freeVariables key, freeVariables val, freeVariables rk.baseMap ]
                              aliveAfterNew = Set.unions [ alive, freeVariables val, freeVariables rk.baseMap ]
                              oldPk = emitPairIntKey aliveAfterOld rk.oldKey
                              newPk = emitPairIntKey aliveAfterNew key
                              rkVCode = emitBoxed Any (Set.union alive (freeVariables rk.baseMap)) val
                              rkMCode = emitBoxed mapTy alive rk.baseMap
                          in retMap ("{ " <> oldPk.bind <> "let __mk_op: (i64, i64) = " <> oldPk.pairExpr <> "; " <> newPk.bind <> "let __mk_np: (i64, i64) = " <> newPk.pairExpr <> "; " <> mapPrefix <> "__purust_map_rekey_pair(__mk_op, __mk_np, " <> rkVCode <> ", " <> rkMCode <> ") }")
                        Nothing ->
                          let pk = emitPairIntKey restAfterKey key
                          in retMap ("{ " <> pk.bind <> "let __mk_p: (i64, i64) = " <> pk.pairExpr <> "; " <> mapPrefix <> "__purust_map_insert_pair(__mk_p, " <> vCode <> ", " <> mCode <> ") }")
                    Just OrdNumber ->
                      let kNum = emitBoxed Number restAfterKey key
                      in retMap ("{ let __mk_k: f64 = " <> kNum <> "; " <> mapPrefix <> "__purust_map_insert_key_by(&" <> mapPrefix <> "__purust_cmp_key_num, &__mk_k, &|| purust_core::Value::Number(__mk_k), true, " <> vCode <> ", " <> mCode <> ") }")
                    Just (OrdTuple ka kb) | Just tk <- emitStackTupleInsertKey ka kb restAfterKey key ->
                      retMap ("{ " <> tk.bind <> "let __mk_cmp = " <> tk.cmpExpr <> "; " <> mapPrefix <> "__purust_map_insert_key_by(&__mk_cmp, " <> tk.keyRef <> ", " <> tk.mkKeyExpr <> ", true, " <> vCode <> ", " <> mCode <> ") }")
                    _ ->
                      let restAfterOrd = Set.unions [ alive, freeVariables key, freeVariables val, freeVariables mp ]
                          cmp = emitOrdValueCmp keyKind ord restAfterOrd
                          kCode = emitBoxed Any restAfterKey key
                      in retMap ("{ " <> cmp.bind <> mapPrefix <> "__purust_map_insert_by(" <> cmp.ref <> ", " <> kCode <> ", " <> vCode <> ", " <> mCode <> ") }")
            MapInsertWith { ord, keyKind, combine, key, val, map: mp } ->
              let combFree = freeVariables combine
                  restAfterKey = Set.unions [ alive, combFree, freeVariables val, freeVariables mp ]
                  comb = emitCombine combine (Set.unions [ alive, freeVariables key, freeVariables val, freeVariables mp ])
                  vCode = emitBoxed Any (Set.unions [ alive, combFree, freeVariables mp, if keyKind == Just OrdString then freeVariables key else Set.empty ]) val
                  mCode = emitBoxed mapTy (Set.unions [ alive, combFree, if keyKind == Just OrdString then freeVariables key else Set.empty ]) mp
              in case keyKind of
                Just OrdString ->
                  let Tuple kBind kRef = emitBorrowedStr restAfterKey key
                  in retMap ("{ " <> comb.bind <> kBind <> "let __mk_k: &str = " <> kRef <> "; " <> mapPrefix <> "__purust_map_insert_with_key_by(&" <> mapPrefix <> "__purust_cmp_key_str, " <> comb.ref <> ", __mk_k, &|| purust_core::Value::String(__mk_k.to_owned()), true, " <> vCode <> ", " <> mCode <> ") }")
                Just OrdInt ->
                  let kInt = emitBoxed Int restAfterKey key
                  in retMap ("{ " <> comb.bind <> "let __mk_k: i64 = " <> kInt <> "; " <> mapPrefix <> "__purust_map_insert_with_int(" <> comb.ref <> ", __mk_k, " <> vCode <> ", " <> mCode <> ") }")
                Just (OrdTuple OrdInt OrdInt) ->
                  let pk = emitPairIntKey restAfterKey key
                  in retMap ("{ " <> comb.bind <> pk.bind <> "let __mk_p: (i64, i64) = " <> pk.pairExpr <> "; " <> mapPrefix <> "__purust_map_insert_with_pair(" <> comb.ref <> ", __mk_p, " <> vCode <> ", " <> mCode <> ") }")
                Just OrdNumber ->
                  let kNum = emitBoxed Number restAfterKey key
                  in retMap ("{ " <> comb.bind <> "let __mk_k: f64 = " <> kNum <> "; " <> mapPrefix <> "__purust_map_insert_with_key_by(&" <> mapPrefix <> "__purust_cmp_key_num, " <> comb.ref <> ", &__mk_k, &|| purust_core::Value::Number(__mk_k), true, " <> vCode <> ", " <> mCode <> ") }")
                Just (OrdTuple ka kb) | Just tk <- emitStackTupleInsertKey ka kb restAfterKey key ->
                  retMap ("{ " <> comb.bind <> tk.bind <> "let __mk_cmp = " <> tk.cmpExpr <> "; " <> mapPrefix <> "__purust_map_insert_with_key_by(&__mk_cmp, " <> comb.ref <> ", " <> tk.keyRef <> ", " <> tk.mkKeyExpr <> ", true, " <> vCode <> ", " <> mCode <> ") }")
                _ ->
                  let restAfterOrd = Set.unions [ alive, freeVariables combine, freeVariables key, freeVariables val, freeVariables mp ]
                      cmp = emitOrdValueCmp keyKind ord restAfterOrd
                      kCode = emitBoxed Any restAfterKey key
                  in retMap ("{ " <> cmp.bind <> comb.bind <> mapPrefix <> "__purust_map_insert_with_by(" <> cmp.ref <> ", " <> comb.ref <> ", " <> kCode <> ", " <> vCode <> ", " <> mCode <> ") }")
            MapAlter { ord, keyKind, alterFn, key, map: mp } ->
              let alterFree = freeVariables alterFn
                  restAfterKey = Set.unions [ alive, freeVariables mp, alterFree ]
                  mCode = emitBoxed mapTy (Set.unions [ alive, alterFree, if keyKind == Just OrdString then freeVariables key else Set.empty ]) mp
              in case extractMapAlterOpt alterFn of
                Just optInfo ->
                  let someBound = Map.insert optInfo.fieldVar Any bound
                      emitOptArm armBound mbExpr = case mbExpr of
                        Nothing -> "std::option::Option::None"
                        Just e ->
                          let outerFree = Set.delete optInfo.fieldVar (freeVariables e)
                              armAlive = Set.delete optInfo.fieldVar (Set.unions [ alive, outerFree, if keyKind == Just OrdString then freeVariables key else Set.empty ])
                              raw = emitExpr renames valueEnums currentMod allZeroArity reuseContext Nothing aritiesMap globalClassFields armBound armAlive false e
                              ty = inferTypeExpr currentMod aritiesMap globalClassFields armBound e
                          in "std::option::Option::Some(" <> boxUnbox renames valueEnums globalClassFields currentMod Any ty raw <> ")"
                      someCode = emitOptArm someBound optInfo.someArm
                      noneCode = emitOptArm bound optInfo.noneArm
                      optFn = "&|__ma_opt: std::option::Option<crate::UnknownType>| -> std::option::Option<crate::UnknownType> { match __ma_opt { std::option::Option::Some(mut " <> optInfo.fieldVar <> ") => " <> someCode <> ", std::option::Option::None => " <> noneCode <> " } }"
                  in case keyKind of
                    Just OrdString ->
                      let Tuple kBind kRef = emitBorrowedStr restAfterKey key
                      in retMap ("{ " <> kBind <> "let __mk_k: &str = " <> kRef <> "; " <> mapPrefix <> "__purust_map_alter_opt_key_by(&" <> mapPrefix <> "__purust_cmp_key_str, " <> optFn <> ", true, __mk_k, &|| purust_core::Value::String(__mk_k.to_owned()), " <> mCode <> ") }")
                    Just OrdInt ->
                      let kInt = emitBoxed Int restAfterKey key
                          altFn = "|__ma_opt: std::option::Option<crate::UnknownType>| -> (std::option::Option<crate::UnknownType>, ()) { (match __ma_opt { std::option::Option::Some(mut " <> optInfo.fieldVar <> ") => " <> someCode <> ", std::option::Option::None => " <> noneCode <> " }, ()) }"
                      in retMap ("{ let __mk_k: i64 = " <> kInt <> "; " <> mapPrefix <> "__purust_map_alter_in_place_int(__mk_k, " <> altFn <> ", " <> mCode <> ").0 }")
                    Just (OrdTuple OrdInt OrdInt) ->
                      let pk = emitPairIntKey restAfterKey key
                          altFn = "|__ma_opt: std::option::Option<crate::UnknownType>| -> (std::option::Option<crate::UnknownType>, ()) { (match __ma_opt { std::option::Option::Some(mut " <> optInfo.fieldVar <> ") => " <> someCode <> ", std::option::Option::None => " <> noneCode <> " }, ()) }"
                      in retMap ("{ " <> pk.bind <> "let __mk_p: (i64, i64) = " <> pk.pairExpr <> "; " <> mapPrefix <> "__purust_map_alter_in_place_pair(__mk_p, " <> altFn <> ", " <> mCode <> ").0 }")
                    Just OrdNumber ->
                      let kNum = emitBoxed Number restAfterKey key
                      in retMap ("{ let __mk_k: f64 = " <> kNum <> "; " <> mapPrefix <> "__purust_map_alter_opt_key_by(&" <> mapPrefix <> "__purust_cmp_key_num, " <> optFn <> ", true, &__mk_k, &|| purust_core::Value::Number(__mk_k), " <> mCode <> ") }")
                    Just (OrdTuple ka kb) | Just tk <- emitStackTupleInsertKey ka kb restAfterKey key ->
                      retMap ("{ " <> tk.bind <> "let __mk_cmp = " <> tk.cmpExpr <> "; " <> mapPrefix <> "__purust_map_alter_opt_key_by(&__mk_cmp, " <> optFn <> ", true, " <> tk.keyRef <> ", " <> tk.mkKeyExpr <> ", " <> mCode <> ") }")
                    _ ->
                      let restAfterOrd = Set.unions [ alive, freeVariables alterFn, freeVariables key, freeVariables mp ]
                          cmp = emitOrdValueCmp keyKind ord restAfterOrd
                          kCode = emitBoxed Any restAfterKey key
                      in retMap ("{ " <> cmp.bind <> mapPrefix <> "__purust_map_alter_opt_by(" <> cmp.ref <> ", " <> optFn <> ", " <> cmp.keepExisting <> ", " <> kCode <> ", " <> mCode <> ") }")
                Nothing ->
                  let restAfterOrd = Set.unions [ alive, freeVariables alterFn, freeVariables key, freeVariables mp ]
                      cmp = emitOrdValueCmp keyKind ord restAfterOrd
                      kCode = emitBoxed Any restAfterKey key
                      fCode = emitBoxed alterFnTy (Set.unions [ alive, freeVariables key, freeVariables mp ]) alterFn
                  in retMap ("{ " <> cmp.bind <> "let __mk_f = " <> fCode <> "; " <> mapPrefix <> "__purust_map_alter_by(" <> cmp.ref <> ", &|__a| __mk_f(__a), " <> kCode <> ", " <> mCode <> ") }")
            MapUnion { ord, keyKind, left, right } ->
              let cmp = emitOrdValueCmp keyKind ord (Set.unions [ alive, freeVariables left, freeVariables right ])
                  lCode = emitBoxed mapTy (Set.union alive (freeVariables right)) left
                  rCode = emitBoxed mapTy alive right
              in retMap ("{ " <> cmp.bind <> mapPrefix <> "__purust_map_union_by(" <> cmp.ref <> ", " <> cmp.keepExisting <> ", " <> lCode <> ", " <> rCode <> ") }")
            MapUnionWith { ord, keyKind, combine, left, right } ->
              let combFree = freeVariables combine
                  cmp = emitOrdValueCmp keyKind ord (Set.unions [ alive, combFree, freeVariables left, freeVariables right ])
                  comb = emitCombine combine (Set.unions [ alive, freeVariables left, freeVariables right ])
                  lCode = emitBoxed mapTy (Set.unions [ alive, combFree, freeVariables right ]) left
                  rCode = emitBoxed mapTy (Set.union alive combFree) right
              in retMap ("{ " <> cmp.bind <> comb.bind <> mapPrefix <> "__purust_map_union_with_by(" <> cmp.ref <> ", " <> comb.ref <> ", " <> cmp.keepExisting <> ", " <> lCode <> ", " <> rCode <> ") }")
            MapUnsafeUnionWith { cmpFn, keyKind, combine, left, right } ->
              let combFree = freeVariables combine
                  cmp = emitFnValueCmp keyKind cmpFn (Set.unions [ alive, combFree, freeVariables left, freeVariables right ])
                  comb = emitCombine combine (Set.unions [ alive, freeVariables left, freeVariables right ])
                  lCode = emitBoxed mapTy (Set.unions [ alive, combFree, freeVariables right ]) left
                  rCode = emitBoxed mapTy (Set.union alive combFree) right
              in retMap ("{ " <> cmp.bind <> comb.bind <> mapPrefix <> "__purust_map_union_with_by(" <> cmp.ref <> ", " <> comb.ref <> ", " <> cmp.keepExisting <> ", " <> lCode <> ", " <> rCode <> ") }")
            MapIntersection { ord, keyKind, left, right } ->
              let cmp = emitOrdValueCmp keyKind ord (Set.unions [ alive, freeVariables left, freeVariables right ])
                  lCode = emitBoxed mapTy (Set.union alive (freeVariables right)) left
                  rCode = emitBoxed mapTy alive right
              in retMap ("{ " <> cmp.bind <> mapPrefix <> "__purust_map_intersection_by(" <> cmp.ref <> ", " <> lCode <> ", " <> rCode <> ") }")
            MapIntersectionWith { ord, keyKind, combine, left, right } ->
              let combFree = freeVariables combine
                  cmp = emitOrdValueCmp keyKind ord (Set.unions [ alive, combFree, freeVariables left, freeVariables right ])
                  comb = emitCombine combine (Set.unions [ alive, freeVariables left, freeVariables right ])
                  lCode = emitBoxed mapTy (Set.unions [ alive, combFree, freeVariables right ]) left
                  rCode = emitBoxed mapTy (Set.union alive combFree) right
              in retMap ("{ " <> cmp.bind <> comb.bind <> mapPrefix <> "__purust_map_intersection_with_by(" <> cmp.ref <> ", " <> comb.ref <> ", " <> lCode <> ", " <> rCode <> ") }")
            MapUnsafeIntersectionWith { cmpFn, keyKind, combine, left, right } ->
              let combFree = freeVariables combine
                  cmp = emitFnValueCmp keyKind cmpFn (Set.unions [ alive, combFree, freeVariables left, freeVariables right ])
                  comb = emitCombine combine (Set.unions [ alive, freeVariables left, freeVariables right ])
                  lCode = emitBoxed mapTy (Set.unions [ alive, combFree, freeVariables right ]) left
                  rCode = emitBoxed mapTy (Set.union alive combFree) right
              in retMap ("{ " <> cmp.bind <> comb.bind <> mapPrefix <> "__purust_map_intersection_with_by(" <> cmp.ref <> ", " <> comb.ref <> ", " <> lCode <> ", " <> rCode <> ") }")
            MapDifference { ord, keyKind, left, right } ->
              let cmp = emitOrdValueCmp keyKind ord (Set.unions [ alive, freeVariables left, freeVariables right ])
                  lCode = emitBoxed mapTy (Set.union alive (freeVariables right)) left
                  rCode = emitBoxed mapTy alive right
              in retMap ("{ " <> cmp.bind <> mapPrefix <> "__purust_map_difference_by(" <> cmp.ref <> ", " <> lCode <> ", " <> rCode <> ") }")
            MapUnsafeDifference { cmpFn, keyKind, left, right } ->
              let cmp = emitFnValueCmp keyKind cmpFn (Set.unions [ alive, freeVariables left, freeVariables right ])
                  lCode = emitBoxed mapTy (Set.union alive (freeVariables right)) left
                  rCode = emitBoxed mapTy alive right
              in retMap ("{ " <> cmp.bind <> mapPrefix <> "__purust_map_difference_by(" <> cmp.ref <> ", " <> lCode <> ", " <> rCode <> ") }")
            MapFilterWithKey { pred, map: mp } ->
              let mCode = emitBoxed mapTy (Set.union alive (freeVariables pred)) mp
                  p = emitPredClosure pred alive
              in retMap ("{ let __mk_m = " <> mCode <> "; " <> p.bind <> mapPrefix <> "__purust_map_filter_with_key_owned_by(&" <> p.fn <> ", __mk_m) }")
            MapFromFoldableArray { ord, keyKind, arr } ->
              let aCode = emitBoxed Any alive arr
              in case keyKind of
                Just OrdInt -> retMap ("{ let __mk_arr = " <> aCode <> "; " <> mapPrefix <> "__purust_map_from_array_int(&__mk_arr) }")
                Just OrdString -> retMap ("{ let __mk_arr = " <> aCode <> "; " <> mapPrefix <> "__purust_map_from_array_str(&__mk_arr) }")
                _ -> let cmp = emitOrdValueCmp keyKind ord (Set.union alive (freeVariables arr)) in retMap ("{ " <> cmp.bind <> "let __mk_arr = " <> aCode <> "; " <> mapPrefix <> "__purust_map_from_array_by(" <> cmp.ref <> ", &__mk_arr) }")
            MapFromFoldableList { ord, keyKind, list } ->
              if not (Map.member "Data_List_Types_Cons" aritiesMap) then Nothing
              else let peeled = peelListTransforms currentMod reuseContext.localListMapAliases reuseContext.localListFilterAliases list
                   in emitListCallWithTransforms emitExpr renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound alive Any peeled.transforms (ListToArray { list: peeled.source, reversed: false }) >>= \aCode -> case keyKind of
                     Just OrdInt -> retMap ("{ let __mk_arr = " <> aCode <> "; " <> mapPrefix <> "__purust_map_from_array_int(&__mk_arr) }")
                     Just OrdString -> retMap ("{ let __mk_arr = " <> aCode <> "; " <> mapPrefix <> "__purust_map_from_array_str(&__mk_arr) }")
                     _ -> let cmp = emitOrdValueCmp keyKind ord (Set.union alive (freeVariables list)) in retMap ("{ " <> cmp.bind <> "let __mk_arr = " <> aCode <> "; " <> mapPrefix <> "__purust_map_from_array_by(" <> cmp.ref <> ", &__mk_arr) }")
            MapFromFoldableWithArray { ord, keyKind, combine, arr } -> case keyKind of
              Just OrdString ->
                let combFree = freeVariables combine
                    comb = emitCombine combine (Set.union alive (freeVariables arr))
                    aCode = emitBoxed Any (Set.union alive combFree) arr
                in retMap ("{ " <> comb.bind <> "let __mk_arr = " <> aCode <> "; let mut __mk_v = " <> mapPrefix <> "__purust_map_vec_from_array_with_str(" <> comb.ref <> ", &__mk_arr); " <> mapPrefix <> "__purust_map_from_sorted_slice(&mut __mk_v) }")
              _ ->
                let combFree = freeVariables combine
                    cmp = emitOrdValueCmp keyKind ord (Set.unions [ alive, combFree, freeVariables arr ])
                    comb = emitCombine combine (Set.union alive (freeVariables arr))
                    aCode = emitBoxed Any (Set.union alive combFree) arr
                in retMap ("{ " <> cmp.bind <> comb.bind <> "let __mk_arr = " <> aCode <> "; " <> mapPrefix <> "__purust_map_from_array_with_by(" <> cmp.ref <> ", " <> comb.ref <> ", &__mk_arr) }")
            SetFromFoldableArray { ord, keyKind, arr } ->
              let aCode = emitBoxed Any alive arr
              in case keyKind of
                Just OrdInt -> retMap ("{ let __mk_arr = " <> aCode <> "; " <> mapPrefix <> "__purust_set_from_array_int(&__mk_arr) }")
                Just OrdString -> retMap ("{ let __mk_arr = " <> aCode <> "; " <> mapPrefix <> "__purust_set_from_array_str(&__mk_arr) }")
                _ -> let cmp = emitOrdValueCmp keyKind ord (Set.union alive (freeVariables arr)) in retMap ("{ " <> cmp.bind <> "let __mk_arr = " <> aCode <> "; " <> mapPrefix <> "__purust_set_from_array_by(" <> cmp.ref <> ", &__mk_arr) }")
            SetFromFoldableList { ord, keyKind, list } ->
              if not (Map.member "Data_List_Types_Cons" aritiesMap) then Nothing
              else let peeled = peelListTransforms currentMod reuseContext.localListMapAliases reuseContext.localListFilterAliases list
                   in emitListCallWithTransforms emitExpr renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound alive Any peeled.transforms (ListToArray { list: peeled.source, reversed: false }) >>= \aCode -> case keyKind of
                     Just OrdInt -> retMap ("{ let __mk_arr = " <> aCode <> "; " <> mapPrefix <> "__purust_set_from_array_int(&__mk_arr) }")
                     Just OrdString -> retMap ("{ let __mk_arr = " <> aCode <> "; " <> mapPrefix <> "__purust_set_from_array_str(&__mk_arr) }")
                     _ -> let cmp = emitOrdValueCmp keyKind ord (Set.union alive (freeVariables list)) in retMap ("{ " <> cmp.bind <> "let __mk_arr = " <> aCode <> "; " <> mapPrefix <> "__purust_set_from_array_by(" <> cmp.ref <> ", &__mk_arr) }")
            MapToArray { map: mp } -> let Tuple mBind mRef = emitBorrowedMap alive mp in Just (boxUnbox renames valueEnums globalClassFields currentMod appTy Any ("{ " <> mBind <> mapPrefix <> "__purust_map_to_array(" <> mRef <> ") }"))
            SetToArray { map: mp } -> let Tuple mBind mRef = emitBorrowedMap alive mp in Just (boxUnbox renames valueEnums globalClassFields currentMod appTy Any ("{ " <> mBind <> mapPrefix <> "__purust_map_keys_to_array(" <> mRef <> ") }"))
            MapValuesToArray { map: mp } -> let Tuple mBind mRef = emitBorrowedMap alive mp in Just (boxUnbox renames valueEnums globalClassFields currentMod appTy Any ("{ " <> mBind <> mapPrefix <> "__purust_map_values_to_array(" <> mRef <> ") }"))
            MapPop { ord, keyKind, key, map: mp } -> let mCode = emitBoxed mapTy (if keyKind == Just OrdString then Set.union alive (freeVariables key) else alive) mp in case keyKind of
              Just OrdInt -> retMaybe ("{ let __mk_k: i64 = " <> emitBoxed Int (Set.union alive (freeVariables mp)) key <> "; " <> mapPrefix <> "__purust_map_pop_int(__mk_k, " <> mCode <> ") }")
              Just OrdString -> let Tuple kBind kRef = emitBorrowedStr (Set.union alive (freeVariables mp)) key in retMaybe ("{ " <> kBind <> "let __mk_k: &str = " <> kRef <> "; " <> mapPrefix <> "__purust_map_pop_str(__mk_k, " <> mCode <> ") }")
              _ -> let kc = emitBorrowedKeyAndCmp keyKind ord key (Set.union alive (freeVariables mp)) in retMaybe ("{ " <> kc.bind <> "let __mk_cmp_pop = " <> kc.cmpExpr <> "; " <> mapPrefix <> "__purust_map_pop_by(&__mk_cmp_pop, " <> kc.keyRef <> ", " <> mCode <> ") }")
            MapFindMin _ -> Nothing
            MapFindMax _ -> Nothing
            MapEq { eqK, eqV, left, right } ->
              let eqTy = ADT "Eq" [ "Data", "Eq", "Eq" ] []
                  emitEqClosure tag dictExpr restAlive = case directCallName currentMod dictExpr of
                    Just "Data_Eq_eqString" -> { bind: "", ref: "&|__a: &crate::UnknownType, __b: &crate::UnknownType| __a.unwrap_string_ref() == __b.unwrap_string_ref()" }
                    Just "Data_Eq_eqInt" -> { bind: "", ref: "&|__a: &crate::UnknownType, __b: &crate::UnknownType| __a.unwrap_int() == __b.unwrap_int()" }
                    Just "Data_Eq_eqNumber" -> { bind: "", ref: "&|__a: &crate::UnknownType, __b: &crate::UnknownType| __a.unwrap_number() == __b.unwrap_number()" }
                    Just "Data_Eq_eqBoolean" -> { bind: "", ref: "&|__a: &crate::UnknownType, __b: &crate::UnknownType| __a.unwrap_bool() == __b.unwrap_bool()" }
                    Just "Data_Eq_eqChar" -> { bind: "", ref: "&|__a: &crate::UnknownType, __b: &crate::UnknownType| __a.unwrap_char() == __b.unwrap_char()" }
                    Just dictFqn | Just eqW <- Map.lookup dictFqn reuseContext.localEqWorkers ->
                      let eqFn = if eqW.reflexive then eqW.workerName <> "__fast" else eqW.workerName
                      in { bind: "", ref: "&|__a: &crate::UnknownType, __b: &crate::UnknownType| " <> eqFn <> "(__a.unwrap_class::<" <> eqW.enumName <> ">(), __b.unwrap_class::<" <> eqW.enumName <> ">())" }
                    _ ->
                      let dCode = emitBoxed eqTy restAlive dictExpr
                      in { bind: "let " <> tag <> " = (" <> dCode <> ").eq.clone(); ", ref: "&|__a: &crate::UnknownType, __b: &crate::UnknownType| " <> tag <> "(__a.clone(), __b.clone())" }
                  ek = emitEqClosure "__meq_k" eqK (Set.unions [ alive, freeVariables eqV, freeVariables left, freeVariables right ])
                  ev = emitEqClosure "__meq_v" eqV (Set.unions [ alive, freeVariables left, freeVariables right ])
                  Tuple lBind lRef = emitBorrowedMapTag "__meq_l" (Set.union alive (freeVariables right)) left
                  Tuple rBind rRef = emitBorrowedMapTag "__meq_r" alive right
              in retBool ("{ " <> ek.bind <> ev.bind <> lBind <> rBind <> mapPrefix <> "__purust_map_eq_by(" <> ek.ref <> ", " <> ev.ref <> ", " <> lRef <> ", " <> rRef <> ") }")
