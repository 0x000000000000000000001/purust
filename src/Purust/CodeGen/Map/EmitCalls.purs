-- | Dispatches specialized Data.Map and Data.Set intrinsic calls across CoW, flat, and linear map representations.
module Purust.CodeGen.Map.EmitCalls
  ( emitMapIntrinsicCall
  , emitMapIntrinsicCallMode
  ) where

import Prelude
import PureScript.Backend.Optimizer.Syntax (BackendAccessor(..), BackendSyntax(..))
import PureScript.Backend.Optimizer.Semantics (NeutralExpr(..))
import Purust.DataLayout (ValueEnums, isValueEnum)
import Purust.Analysis.RecordLayouts (fieldKindExprType, fieldKindStoreExpr, lookupRecordFieldKind)
import Purust.MapIntrinsics (KeyOrd(..), MapCall(..), MapStream(..))
import Purust.MapIntrinsics as MapIntrinsics
import PureScript.Backend.Optimizer.CoreFn (ExprType(..), Ident(..), Literal(..), ModuleName(..), Prop(..), ProperName(..), Qualified(..))
import Data.Array as Array
import Data.Array.NonEmpty as NonEmptyArray
import Data.Newtype (unwrap)
import Data.String as String
import Data.String.Pattern (Pattern(..), Replacement(..))
import Data.Tuple (Tuple(..))
import Data.Set as Set
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe, isNothing)
import Purust.CodeGen.Types (EmitExprFn, FlatMapKind(..), LinearLoopMapKind(..), LoopContext, ReuseContext, UnboxedRetKind(..))
import Purust.CodeGen.TypeRepr (boxUnbox, codegenExprTypeWithValueEnums, directCallName, emitRecordFieldMut, extractAllArgTypes, freeVariables, localVarName, recordFieldIdent, recordStructName, sanitizeIdent, stripCodegenWrappers, unwrapType)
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
        fnNm == "Data_Map_Internal_size"
          || fnNm == "Data_Set_size"
          || fnNm == "Data_Map_Internal_isEmpty"
          || fnNm == "Data_Set_isEmpty"
      _, _ -> false
    isFoldCandidate = hasMapAdt && case stripCodegenWrappers fn, argsArr of
      NeutralExpr (Accessor _ (GetProp propName)), [ _, _, _ ] ->
        propName == "foldl" || propName == "foldlWithIndex"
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
    , tupleRust
    , mapTy
    , tupleTy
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
            MapLookup { keyKind: Just OrdString, key, map: mp }
              | Just ase <- reuseContext.activeScopedEnv
              , localVarName mp == Just ase.envParam ->
                  let Tuple kBind kRef = emitBorrowedStr alive key
                      maybePfx = if currentMod == "Data_Maybe" then "crate::" else "Purs_Data_Maybe::"
                  in if ase.valIsInt then
                       retMaybe ("{ " <> kBind <> "match " <> ase.seVar <> ".get_str(" <> kRef <> ") { std::option::Option::Some(__mv) => std::rc::Rc::new(" <> maybePfx <> "Maybe::Just(crate::mk_int(__mv))), std::option::Option::None => std::rc::Rc::new(" <> maybePfx <> "Maybe::Nothing) } }")
                     else
                       retMaybe ("{ " <> kBind <> "match " <> ase.seVar <> ".get_str_cow(" <> kRef <> ") { std::option::Option::Some(__mv) => std::rc::Rc::new(" <> maybePfx <> "Maybe::Just(__mv.into_owned())), std::option::Option::None => std::rc::Rc::new(" <> maybePfx <> "Maybe::Nothing) } }")
            MapLookup { ord, keyKind, key, map: mp } ->
              case keyKind, localVarName mp >>= \nm -> Map.lookup nm reuseContext.linearLoopMaps of
                Just OrdInt, Just lm | lm.kind == LinearIntMap || lm.kind == LinearRoDenseIntMap ->
                  let kCode = emitBoxed Int alive key
                      maybePfx = if currentMod == "Data_Maybe" then "crate::" else "Purs_Data_Maybe::"
                  in retMaybe ("{ match " <> lm.varName <> ".get(&(" <> kCode <> ")) { std::option::Option::Some(__mv) => std::rc::Rc::new(" <> maybePfx <> "Maybe::Just(__mv.clone())), std::option::Option::None => std::rc::Rc::new(" <> maybePfx <> "Maybe::Nothing) } }")
                Just OrdInt, Just lm | lm.kind == LinearIntFlagMap ->
                  let kCode = emitBoxed Int alive key
                      maybePfx = if currentMod == "Data_Maybe" then "crate::" else "Purs_Data_Maybe::"
                      tuplePfx = if currentMod == "Data_Tuple" then "crate::" else "Purs_Data_Tuple::"
                  in retMaybe ("{ match " <> lm.varName <> ".get(&(" <> kCode <> ")) { std::option::Option::Some((__mf, __ms)) => std::rc::Rc::new(" <> maybePfx <> "Maybe::Just(purust_core::Value::box_shared(std::rc::Rc::new(" <> tuplePfx <> "Tuple::Tuple(crate::mk_bool(__mf), __ms.clone()))))), std::option::Option::None => std::rc::Rc::new(" <> maybePfx <> "Maybe::Nothing) } }")
                Just OrdString, Just lm | lm.kind == LinearStringMap ->
                  let kc = emitBorrowedKeyAndCmp keyKind ord key alive
                      maybePfx = if currentMod == "Data_Maybe" then "crate::" else "Purs_Data_Maybe::"
                  in retMaybe ("{ " <> kc.bind <> "match " <> lm.varName <> ".get(" <> kc.keyRef <> ") { std::option::Option::Some(__mv) => std::rc::Rc::new(" <> maybePfx <> "Maybe::Just(__mv.clone())), std::option::Option::None => std::rc::Rc::new(" <> maybePfx <> "Maybe::Nothing) } }")
                Just OrdString, Just lm | lm.kind == LinearStringIntMap ->
                  let kc = emitBorrowedKeyAndCmp keyKind ord key alive
                      maybePfx = if currentMod == "Data_Maybe" then "crate::" else "Purs_Data_Maybe::"
                  in retMaybe ("{ " <> kc.bind <> "match " <> lm.varName <> ".get(" <> kc.keyRef <> ") { std::option::Option::Some(&__mv) => std::rc::Rc::new(" <> maybePfx <> "Maybe::Just(crate::mk_int(__mv))), std::option::Option::None => std::rc::Rc::new(" <> maybePfx <> "Maybe::Nothing) } }")
                Just OrdString, Just lm | lm.kind == LinearRoStrHashMap ->
                  let kc = emitBorrowedKeyAndCmp keyKind ord key alive
                      maybePfx = if currentMod == "Data_Maybe" then "crate::" else "Purs_Data_Maybe::"
                  in retMaybe ("{ " <> kc.bind <> "match " <> lm.varName <> ".get_cow(" <> kc.keyRef <> ") { std::option::Option::Some(__mv) => std::rc::Rc::new(" <> maybePfx <> "Maybe::Just(__mv.into_owned())), std::option::Option::None => std::rc::Rc::new(" <> maybePfx <> "Maybe::Nothing) } }")
                Just OrdTupleIntStr, Just lm | lm.kind == LinearTupleIntStrMap || lm.kind == LinearTupleIntStrMapFlat ->
                  let Tuple kBind kDeref = case localVarName key of
                        Just nm | Set.member nm reuseContext.borrowedAdtVars -> Tuple "" ("*" <> nm)
                        _ -> Tuple ("let __mk_kt = " <> emitBoxed tupleTy alive key <> "; ") "*__mk_kt.as_ref()"
                      maybePfx = if currentMod == "Data_Maybe" then "crate::" else "Purs_Data_Maybe::"
                      valExtract = if lm.kind == LinearTupleIntStrMapFlat then "__e.clone()" else "__e.1.clone()"
                  in retMaybe ("{ " <> kBind <> "let " <> tupleRust <> "::Tuple(ref __lk0, ref __lk1) = " <> kDeref <> "; match " <> lm.varName <> ".get(&(__lk0.unwrap_int(), " <> mapPrefix <> "__PurustFlatStrKey::from_str(__lk1.unwrap_string_ref()))) { std::option::Option::Some(__e) => std::rc::Rc::new(" <> maybePfx <> "Maybe::Just(" <> valExtract <> ")), std::option::Option::None => std::rc::Rc::new(" <> maybePfx <> "Maybe::Nothing) } }")
                Just OrdTupleIntStr, Just lm | lm.kind == LinearTupleIntStrMapBorrowedInt ->
                  let Tuple kBind kDeref = case localVarName key of
                        Just nm | Set.member nm reuseContext.borrowedAdtVars -> Tuple "" ("*" <> nm)
                        _ -> Tuple ("let __mk_kt = " <> emitBoxed tupleTy alive key <> "; ") "*__mk_kt.as_ref()"
                      maybePfx = if currentMod == "Data_Maybe" then "crate::" else "Purs_Data_Maybe::"
                  in retMaybe ("{ " <> kBind <> "let " <> tupleRust <> "::Tuple(ref __lk0, ref __lk1) = " <> kDeref <> "; match " <> lm.varName <> ".get(&(__lk0.unwrap_int(), __lk1.unwrap_string_ref())) { std::option::Option::Some(&__e) => std::rc::Rc::new(" <> maybePfx <> "Maybe::Just(crate::mk_int(__e))), std::option::Option::None => std::rc::Rc::new(" <> maybePfx <> "Maybe::Nothing) } }")
                Just (OrdTuple OrdInt OrdInt), Just lm | lm.kind == LinearPairIntHashMap ->
                  let pk = emitPairIntKey alive key
                      maybePfx = if currentMod == "Data_Maybe" then "crate::" else "Purs_Data_Maybe::"
                      valExpr = case localVarName mp >>= \nm -> Map.lookup nm reuseContext.linearMapScalarRec of
                        Just sRec -> "purust_core::" <> sRec.structName <> "::into_value(*__e)"
                        Nothing -> "__e.clone()"
                  in retMaybe ("{ " <> pk.bind <> "let __mk_p: (i64, i64) = " <> pk.pairExpr <> "; match " <> lm.varName <> ".get(&__mk_p) { std::option::Option::Some(__e) => std::rc::Rc::new(" <> maybePfx <> "Maybe::Just(" <> valExpr <> ")), std::option::Option::None => std::rc::Rc::new(" <> maybePfx <> "Maybe::Nothing) } }")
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
                    Just OrdTupleIntStr, Just (Tuple fmNm FlatTupleHashMap) ->
                      retMaybe ("{ " <> kc.bind <> mapPrefix <> "__purust_tuplehm_lookup_by(" <> kc.keyRef <> ", &" <> fmNm <> ") }")
                    Just OrdTupleIntStr, Just (Tuple fmNm FlatTupleBorrowedIntHashMap) ->
                      retMaybe ("{ " <> kc.bind <> mapPrefix <> "__purust_tupleref_i64hm_lookup_by(" <> kc.keyRef <> ", &" <> fmNm <> ") }")
                    _, Just (Tuple fmNm FlatSortedMap) ->
                      retMaybe ("{ " <> kc.bind <> mapPrefix <> "__purust_mapvec_lookup_by(" <> kc.cmpExpr <> ", " <> kc.keyRef <> ", " <> fmNm <> ".as_slice()) }")
                    _, _ ->
                      let Tuple mBind mRef = emitBorrowedMap alive mp
                          maybePfx = if currentMod == "Data_Maybe" then "crate::" else "Purs_Data_Maybe::"
                      in case keyKind of
                        Just OrdInt ->
                          let kCode = emitBoxed Int (Set.union alive (freeVariables mp)) key
                          in retMaybe ("{ let __mk_k: i64 = " <> kCode <> "; " <> mBind <> "match " <> mapPrefix <> "__purust_map_lookup_int_ref(__mk_k, " <> mRef <> ") { std::option::Option::Some(__mv) => std::rc::Rc::new(" <> maybePfx <> "Maybe::Just(__mv.clone())), std::option::Option::None => std::rc::Rc::new(" <> maybePfx <> "Maybe::Nothing) } }")
                        Just (OrdTuple OrdInt OrdInt) ->
                          let pk = emitPairIntKey (Set.union alive (freeVariables mp)) key
                          in retMaybe ("{ " <> pk.bind <> "let __mk_p: (i64, i64) = " <> pk.pairExpr <> "; " <> mBind <> "match " <> mapPrefix <> "__purust_map_lookup_pair_ref(__mk_p, " <> mRef <> ") { std::option::Option::Some(__mv) => std::rc::Rc::new(" <> maybePfx <> "Maybe::Just(__mv.into_owned())), std::option::Option::None => std::rc::Rc::new(" <> maybePfx <> "Maybe::Nothing) } }")
                        Just OrdString ->
                          let Tuple kBind kRef = emitBorrowedStr (Set.union alive (freeVariables mp)) key
                          in retMaybe ("{ " <> kBind <> mBind <> "match " <> mapPrefix <> "__purust_map_lookup_str_cow(" <> kRef <> ", " <> mRef <> ") { std::option::Option::Some(__mv) => std::rc::Rc::new(" <> maybePfx <> "Maybe::Just(__mv.into_owned())), std::option::Option::None => std::rc::Rc::new(" <> maybePfx <> "Maybe::Nothing) } }")
                        _ -> retMaybe ("{ " <> kc.bind <> mBind <> mapPrefix <> "__purust_map_lookup_by(" <> kc.cmpExpr <> ", " <> kc.keyRef <> ", " <> mRef <> ") }")
            MapMember { keyKind: Just OrdString, key, map: mp }
              | Just ase <- reuseContext.activeScopedEnv
              , localVarName mp == Just ase.envParam ->
                  let Tuple kBind kRef = emitBorrowedStr alive key
                  in retBool ("{ " <> kBind <> ase.seVar <> ".contains_str(" <> kRef <> ") }")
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
                Just OrdTupleIntStr, Just lm | lm.kind == LinearTupleIntStrMap || lm.kind == LinearTupleIntStrMapFlat ->
                  let Tuple kBind kDeref = case localVarName key of
                        Just nm | Set.member nm reuseContext.borrowedAdtVars -> Tuple "" ("*" <> nm)
                        _ -> Tuple ("let __mk_kt = " <> emitBoxed tupleTy alive key <> "; ") "*__mk_kt.as_ref()"
                  in retBool ("{ " <> kBind <> "let " <> tupleRust <> "::Tuple(ref __lk0, ref __lk1) = " <> kDeref <> "; " <> lm.varName <> ".contains_key(&(__lk0.unwrap_int(), " <> mapPrefix <> "__PurustFlatStrKey::from_str(__lk1.unwrap_string_ref()))) }")
                Just OrdTupleIntStr, Just lm | lm.kind == LinearTupleIntStrMapBorrowedInt ->
                  let Tuple kBind kDeref = case localVarName key of
                        Just nm | Set.member nm reuseContext.borrowedAdtVars -> Tuple "" ("*" <> nm)
                        _ -> Tuple ("let __mk_kt = " <> emitBoxed tupleTy alive key <> "; ") "*__mk_kt.as_ref()"
                  in retBool ("{ " <> kBind <> "let " <> tupleRust <> "::Tuple(ref __lk0, ref __lk1) = " <> kDeref <> "; " <> lm.varName <> ".contains_key(&(__lk0.unwrap_int(), __lk1.unwrap_string_ref())) }")
                Just (OrdTuple OrdInt OrdInt), Just lm | lm.kind == LinearPairIntHashMap ->
                  let pk = emitPairIntKey alive key
                  in retBool ("{ " <> pk.bind <> "let __mk_p: (i64, i64) = " <> pk.pairExpr <> "; " <> lm.varName <> ".contains_key(&__mk_p) }")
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
                  Just OrdTupleIntStr, Just (Tuple fmNm FlatTupleHashMap) ->
                    let kc = emitBorrowedKeyAndCmp keyKind ord key alive
                    in retBool ("{ " <> kc.bind <> "let " <> tupleRust <> "::Tuple(ref __lk0, ref __lk1) = *" <> kc.keyRef <> "; " <> fmNm <> ".contains_key(&(__lk0.unwrap_int(), " <> mapPrefix <> "__PurustFlatStrKey::from_str(__lk1.unwrap_string_ref()))) }")
                  Just OrdTupleIntStr, Just (Tuple fmNm FlatTupleBorrowedIntHashMap) ->
                    let kc = emitBorrowedKeyAndCmp keyKind ord key alive
                    in retBool ("{ " <> kc.bind <> "let " <> tupleRust <> "::Tuple(ref __lk0, ref __lk1) = *" <> kc.keyRef <> "; " <> fmNm <> ".contains_key(&(__lk0.unwrap_int(), __lk1.unwrap_string_ref())) }")
                  _, Just (Tuple fmNm FlatSortedMap) ->
                    let kc = emitBorrowedKeyAndCmp keyKind ord key alive
                    in retBool ("{ " <> kc.bind <> mapPrefix <> "__purust_mapvec_member_by(" <> kc.cmpExpr <> ", " <> kc.keyRef <> ", " <> fmNm <> ".as_slice()) }")
                  _, _ ->
                    let Tuple mBind mRef = emitBorrowedMap alive mp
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
              let mCode = emitBoxed mapTy alive mp
              in case keyKind of
                Just OrdInt ->
                  let kCode = emitBoxed Int (Set.union alive (freeVariables mp)) key
                  in retMap ("{ let __mk_k: i64 = " <> kCode <> "; " <> mapPrefix <> "__purust_map_delete_int(__mk_k, " <> mCode <> ") }")
                Just (OrdTuple OrdInt OrdInt) ->
                  case localVarName mp >>= \nm -> Map.lookup nm reuseContext.linearLoopMaps of
                    Just lm | lm.kind == LinearPairIntHashMap ->
                      let pk = emitPairIntKey alive key
                      in case localVarName mp >>= \nm -> Map.lookup nm reuseContext.linearMapScalarRec of
                        Just _ -> Just ("{ " <> pk.bind <> "let __mk_p: (i64, i64) = " <> pk.pairExpr <> "; let _ = " <> lm.varName <> ".remove(&__mk_p); }")
                        Nothing -> Just ("{ " <> pk.bind <> "let __mk_p: (i64, i64) = " <> pk.pairExpr <> "; if let std::option::Option::Some(__old) = " <> lm.varName <> ".remove(&__mk_p) { __old.drop_fast(); } }")
                    _ ->
                      let pk = emitPairIntKey (Set.union alive (freeVariables mp)) key
                      in retMap ("{ " <> pk.bind <> "let __mk_p: (i64, i64) = " <> pk.pairExpr <> "; " <> mapPrefix <> "__purust_map_delete_pair(__mk_p, " <> mCode <> ") }")
                Just OrdString ->
                  let Tuple kBind kRef = emitBorrowedStr (Set.union alive (freeVariables mp)) key
                  in retMap ("{ " <> kBind <> "let __mk_k: &str = " <> kRef <> "; " <> mapPrefix <> "__purust_map_delete_str(__mk_k, " <> mCode <> ") }")
                _ ->
                  let kc = emitBorrowedKeyAndCmp keyKind ord key (Set.union alive (freeVariables mp))
                  in retMap ("{ " <> kc.bind <> "let __mk_cmp_del = " <> kc.cmpExpr <> "; " <> mapPrefix <> "__purust_map_delete_by(&__mk_cmp_del, " <> kc.keyRef <> ", " <> mCode <> ") }")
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
                                              jAlive = Set.delete fVar (Set.union alive armFvs)
                                              nAlive = Set.union alive armFvs
                                              jRaw = emitExpr renames valueEnums currentMod allZeroArity reuseContext Nothing aritiesMap globalClassFields jBound jAlive false br.justArm
                                              jBox = boxUnbox renames valueEnums globalClassFields currentMod Any (inferTypeExpr currentMod aritiesMap globalClassFields jBound br.justArm) jRaw
                                              nRaw = emitExpr renames valueEnums currentMod allZeroArity reuseContext Nothing aritiesMap globalClassFields bound nAlive false br.nothingArm
                                              nBox = boxUnbox renames valueEnums globalClassFields currentMod Any (inferTypeExpr currentMod aritiesMap globalClassFields bound br.nothingArm) nRaw
                                              optFn = "&|__ma_opt: std::option::Option<crate::UnknownType>| -> std::option::Option<crate::UnknownType> { match __ma_opt { std::option::Option::Some(mut " <> fVar <> ") => std::option::Option::Some(" <> jBox <> "), std::option::Option::None => std::option::Option::Some(" <> nBox <> ") } }"
                                              mCode' = emitBoxed mapTy (Set.union alive armFvs) mp
                                          in case kKind of
                                            OrdString ->
                                              let Tuple kBind kRef = emitBorrowedStr restAfterKey key
                                              in Just (retMap ("{ " <> kBind <> "let __mk_k: &str = " <> kRef <> "; let __mk_cmp = |__k: &str, __mk: &crate::UnknownType| __k.cmp(__mk.unwrap_string_ref()); " <> mapPrefix <> "__purust_map_alter_opt_key_by(&__mk_cmp, " <> optFn <> ", true, __mk_k, &|| purust_core::Value::String(__mk_k.to_owned()), " <> mCode' <> ") }"))
                                            OrdInt ->
                                              let kInt = emitBoxed Int restAfterKey key
                                                  altFn = "|__ma_opt: std::option::Option<crate::UnknownType>| -> (std::option::Option<crate::UnknownType>, ()) { (match __ma_opt { std::option::Option::Some(mut " <> fVar <> ") => std::option::Option::Some(" <> jBox <> "), std::option::Option::None => std::option::Option::Some(" <> nBox <> ") }, ()) }"
                                              in Just (retMap ("{ let __mk_k: i64 = " <> kInt <> "; " <> mapPrefix <> "__purust_map_alter_in_place_int(__mk_k, " <> altFn <> ", " <> mCode' <> ").0 }"))
                                            OrdNumber ->
                                              let kNum = emitBoxed Number restAfterKey key
                                              in Just (retMap ("{ let __mk_k: f64 = " <> kNum <> "; let __mk_cmp = |__k: &f64, __mk: &crate::UnknownType| { let __y = __mk.unwrap_number(); if *__k < __y { std::cmp::Ordering::Less } else if *__k == __y { std::cmp::Ordering::Equal } else { std::cmp::Ordering::Greater } }; " <> mapPrefix <> "__purust_map_alter_opt_key_by(&__mk_cmp, " <> optFn <> ", true, &__mk_k, &|| purust_core::Value::Number(__mk_k), " <> mCode' <> ") }"))
                                            _ -> Nothing
                                    _ -> Nothing
                            _ -> Nothing
                        _ -> Nothing
                    _ -> Nothing
              in case embeddedLookupAlter of
                Just fusedRes -> fusedRes
                Nothing ->
                  let vCode = emitBoxed Any (Set.union alive (freeVariables mp)) val
                      mCode = emitBoxed mapTy alive mp
                  in case keyKind of
                    Just OrdString ->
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
                                                vTy = inferTypeExpr currentMod aritiesMap globalClassFields bound ve
                                                tTy = case mbFk of
                                                  Just fk -> fieldKindExprType fk
                                                  Nothing -> Any
                                                vRaw = emitExpr renames valueEnums currentMod allZeroArity reuseContext Nothing aritiesMap globalClassFields bound restF false ve
                                                vConv = boxUnbox renames valueEnums globalClassFields currentMod tTy vTy vRaw
                                                tmp = "__rk_rf_" <> show i
                                                fIdent = recordFieldIdent renames k
                                                initRhs = case mbFk of
                                                  Just fk -> fieldKindStoreExpr fk tmp
                                                  Nothing -> "std::option::Option::Some(" <> tmp <> ")"
                                            in { decl: "let " <> tmp <> " = " <> vConv <> "; "
                                               , mutStmt: emitRecordFieldMut mbFk "__rm" fIdent tTy tmp
                                               , initPair: fIdent <> ": " <> initRhs
                                               }
                                          ) props
                                      in Just ("|__rk_old| { " <> String.joinWith "" (map _.decl staged) <> "if let std::option::Option::Some(purust_core::Value::" <> sn <> "(mut __rr)) = __rk_old { let __rm = purust_core::RecordSlot::rec_make_mut(&mut __rr); " <> String.joinWith " " (map _.mutStmt staged) <> " purust_core::Value::" <> sn <> "(__rr) } else { purust_core::" <> sn <> "::into_value(" <> sn <> " { " <> String.joinWith ", " (map _.initPair staged) <> ", ..Default::default() }) } }")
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
                                      in Just ("|__rk_old| { " <> String.joinWith "" (map _.decl staged) <> "if let std::option::Option::Some(purust_core::Value::FastClass(__ps)) = __rk_old { if let std::result::Result::Ok(mut __rc) = __ps.into_rc::<" <> ctorEnum <> ">() { if let std::option::Option::Some(__slot) = std::rc::Rc::get_mut(&mut __rc) { " <> inPlaceBody <> " return purust_core::Value::box_shared(__rc); } } } purust_core::Value::box_shared(std::rc::Rc::new(" <> ctorExpr <> ")) }")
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
                      case localVarName mp >>= \nm -> Map.lookup nm reuseContext.linearLoopMaps of
                        Just lm | lm.kind == LinearPairIntHashMap ->
                          let pk = emitPairIntKey (Set.union alive (freeVariables val)) key
                          in case localVarName mp >>= \nm -> Map.lookup nm reuseContext.linearMapScalarRec of
                            Just sRec ->
                              let vRec = emitExpr renames valueEnums currentMod allZeroArity (reuseContext { targetUnboxedRet = Just (UnboxedClosedRecord sRec.structName) }) Nothing aritiesMap globalClassFields bound (Set.union alive (freeVariables mp)) false val
                              in Just ("{ " <> pk.bind <> "let __mk_p: (i64, i64) = " <> pk.pairExpr <> "; let _ = " <> lm.varName <> ".insert(__mk_p, " <> vRec <> "); }")
                            Nothing ->
                              Just ("{ " <> pk.bind <> "let __mk_p: (i64, i64) = " <> pk.pairExpr <> "; if let std::option::Option::Some(__old) = " <> lm.varName <> ".insert(__mk_p, " <> vCode <> ") { __old.drop_fast(); } }")
                        _ ->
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
                      in retMap ("{ let __mk_k: f64 = " <> kNum <> "; let __mk_cmp = |__k: &f64, __mk: &crate::UnknownType| { let __y = __mk.unwrap_number(); if *__k < __y { std::cmp::Ordering::Less } else if *__k == __y { std::cmp::Ordering::Equal } else { std::cmp::Ordering::Greater } }; " <> mapPrefix <> "__purust_map_insert_key_by(&__mk_cmp, &__mk_k, &|| purust_core::Value::Number(__mk_k), true, " <> vCode <> ", " <> mCode <> ") }")
                    Just OrdTupleIntStr | Just tk <- emitStackTupleInsertKey OrdInt OrdString restAfterKey key ->
                      retMap ("{ " <> tk.bind <> "let __mk_cmp = " <> tk.cmpExpr <> "; " <> mapPrefix <> "__purust_map_insert_key_by(&__mk_cmp, " <> tk.keyRef <> ", " <> tk.mkKeyExpr <> ", true, " <> vCode <> ", " <> mCode <> ") }")
                    Just (OrdTuple ka kb) | Just tk <- emitStackTupleInsertKey ka kb restAfterKey key ->
                      retMap ("{ " <> tk.bind <> "let __mk_cmp = " <> tk.cmpExpr <> "; " <> mapPrefix <> "__purust_map_insert_key_by(&__mk_cmp, " <> tk.keyRef <> ", " <> tk.mkKeyExpr <> ", true, " <> vCode <> ", " <> mCode <> ") }")
                    _ ->
                      let restAfterOrd = Set.unions [ alive, freeVariables key, freeVariables val, freeVariables mp ]
                          cmp = emitOrdValueCmp keyKind ord restAfterOrd
                          kCode = emitBoxed Any restAfterKey key
                      in retMap ("{ " <> cmp.bind <> mapPrefix <> "__purust_map_insert_by(" <> cmp.ref <> ", " <> kCode <> ", " <> vCode <> ", " <> mCode <> ") }")
            MapInsertWith { ord, keyKind, combine, key, val, map: mp } ->
              let restAfterKey = Set.unions [ alive, freeVariables val, freeVariables mp ]
                  comb = emitCombine combine (Set.unions [ alive, freeVariables key, freeVariables val, freeVariables mp ])
                  vCode = emitBoxed Any (Set.union alive (freeVariables mp)) val
                  mCode = emitBoxed mapTy alive mp
              in case keyKind of
                Just OrdString ->
                  let Tuple kBind kRef = emitBorrowedStr restAfterKey key
                  in retMap ("{ " <> comb.bind <> kBind <> "let __mk_k: &str = " <> kRef <> "; let __mk_cmp = |__k: &str, __mk: &crate::UnknownType| __k.cmp(__mk.unwrap_string_ref()); " <> mapPrefix <> "__purust_map_insert_with_key_by(&__mk_cmp, " <> comb.ref <> ", __mk_k, &|| purust_core::Value::String(__mk_k.to_owned()), true, " <> vCode <> ", " <> mCode <> ") }")
                Just OrdInt ->
                  let kInt = emitBoxed Int restAfterKey key
                  in retMap ("{ " <> comb.bind <> "let __mk_k: i64 = " <> kInt <> "; " <> mapPrefix <> "__purust_map_insert_with_int(" <> comb.ref <> ", __mk_k, " <> vCode <> ", " <> mCode <> ") }")
                Just (OrdTuple OrdInt OrdInt) ->
                  let pk = emitPairIntKey restAfterKey key
                  in retMap ("{ " <> comb.bind <> pk.bind <> "let __mk_p: (i64, i64) = " <> pk.pairExpr <> "; " <> mapPrefix <> "__purust_map_insert_with_pair(" <> comb.ref <> ", __mk_p, " <> vCode <> ", " <> mCode <> ") }")
                Just OrdNumber ->
                  let kNum = emitBoxed Number restAfterKey key
                  in retMap ("{ " <> comb.bind <> "let __mk_k: f64 = " <> kNum <> "; let __mk_cmp = |__k: &f64, __mk: &crate::UnknownType| { let __y = __mk.unwrap_number(); if *__k < __y { std::cmp::Ordering::Less } else if *__k == __y { std::cmp::Ordering::Equal } else { std::cmp::Ordering::Greater } }; " <> mapPrefix <> "__purust_map_insert_with_key_by(&__mk_cmp, " <> comb.ref <> ", &__mk_k, &|| purust_core::Value::Number(__mk_k), true, " <> vCode <> ", " <> mCode <> ") }")
                Just OrdTupleIntStr | Just tk <- emitStackTupleInsertKey OrdInt OrdString restAfterKey key ->
                  retMap ("{ " <> comb.bind <> tk.bind <> "let __mk_cmp = " <> tk.cmpExpr <> "; " <> mapPrefix <> "__purust_map_insert_with_key_by(&__mk_cmp, " <> comb.ref <> ", " <> tk.keyRef <> ", " <> tk.mkKeyExpr <> ", true, " <> vCode <> ", " <> mCode <> ") }")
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
                  mCode = emitBoxed mapTy (Set.union alive alterFree) mp
              in case extractMapAlterOpt alterFn of
                Just optInfo ->
                  let someBound = Map.insert optInfo.fieldVar Any bound
                      emitOptArm armBound mbExpr = case mbExpr of
                        Nothing -> "std::option::Option::None"
                        Just e ->
                          let outerFree = Set.delete optInfo.fieldVar (freeVariables e)
                              armAlive = Set.delete optInfo.fieldVar (Set.union alive outerFree)
                              raw = emitExpr renames valueEnums currentMod allZeroArity reuseContext Nothing aritiesMap globalClassFields armBound armAlive false e
                              ty = inferTypeExpr currentMod aritiesMap globalClassFields armBound e
                          in "std::option::Option::Some(" <> boxUnbox renames valueEnums globalClassFields currentMod Any ty raw <> ")"
                      someCode = emitOptArm someBound optInfo.someArm
                      noneCode = emitOptArm bound optInfo.noneArm
                      optFn = "&|__ma_opt: std::option::Option<crate::UnknownType>| -> std::option::Option<crate::UnknownType> { match __ma_opt { std::option::Option::Some(mut " <> optInfo.fieldVar <> ") => " <> someCode <> ", std::option::Option::None => " <> noneCode <> " } }"
                  in case keyKind of
                    Just OrdString ->
                      let Tuple kBind kRef = emitBorrowedStr restAfterKey key
                      in retMap ("{ " <> kBind <> "let __mk_k: &str = " <> kRef <> "; let __mk_cmp = |__k: &str, __mk: &crate::UnknownType| __k.cmp(__mk.unwrap_string_ref()); " <> mapPrefix <> "__purust_map_alter_opt_key_by(&__mk_cmp, " <> optFn <> ", true, __mk_k, &|| purust_core::Value::String(__mk_k.to_owned()), " <> mCode <> ") }")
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
                      in retMap ("{ let __mk_k: f64 = " <> kNum <> "; let __mk_cmp = |__k: &f64, __mk: &crate::UnknownType| { let __y = __mk.unwrap_number(); if *__k < __y { std::cmp::Ordering::Less } else if *__k == __y { std::cmp::Ordering::Equal } else { std::cmp::Ordering::Greater } }; " <> mapPrefix <> "__purust_map_alter_opt_key_by(&__mk_cmp, " <> optFn <> ", true, &__mk_k, &|| purust_core::Value::Number(__mk_k), " <> mCode <> ") }")
                    Just OrdTupleIntStr | Just tk <- emitStackTupleInsertKey OrdInt OrdString restAfterKey key ->
                      retMap ("{ " <> tk.bind <> "let __mk_cmp = " <> tk.cmpExpr <> "; " <> mapPrefix <> "__purust_map_alter_opt_key_by(&__mk_cmp, " <> optFn <> ", true, " <> tk.keyRef <> ", " <> tk.mkKeyExpr <> ", " <> mCode <> ") }")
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
              let cmp = emitOrdValueCmp keyKind ord (Set.unions [ alive, freeVariables combine, freeVariables left, freeVariables right ])
                  comb = emitCombine combine (Set.unions [ alive, freeVariables left, freeVariables right ])
                  lCode = emitBoxed mapTy (Set.union alive (freeVariables right)) left
                  rCode = emitBoxed mapTy alive right
              in retMap ("{ " <> cmp.bind <> comb.bind <> mapPrefix <> "__purust_map_union_with_by(" <> cmp.ref <> ", " <> comb.ref <> ", " <> cmp.keepExisting <> ", " <> lCode <> ", " <> rCode <> ") }")
            MapUnsafeUnionWith { cmpFn, keyKind, combine, left, right } ->
              let cmp = emitFnValueCmp keyKind cmpFn (Set.unions [ alive, freeVariables combine, freeVariables left, freeVariables right ])
                  comb = emitCombine combine (Set.unions [ alive, freeVariables left, freeVariables right ])
                  lCode = emitBoxed mapTy (Set.union alive (freeVariables right)) left
                  rCode = emitBoxed mapTy alive right
              in retMap ("{ " <> cmp.bind <> comb.bind <> mapPrefix <> "__purust_map_union_with_by(" <> cmp.ref <> ", " <> comb.ref <> ", " <> cmp.keepExisting <> ", " <> lCode <> ", " <> rCode <> ") }")
            MapIntersection { ord, keyKind, left, right } ->
              let cmp = emitOrdValueCmp keyKind ord (Set.unions [ alive, freeVariables left, freeVariables right ])
                  lCode = emitBoxed mapTy (Set.union alive (freeVariables right)) left
                  rCode = emitBoxed mapTy alive right
              in retMap ("{ " <> cmp.bind <> mapPrefix <> "__purust_map_intersection_by(" <> cmp.ref <> ", " <> lCode <> ", " <> rCode <> ") }")
            MapIntersectionWith { ord, keyKind, combine, left, right } ->
              let cmp = emitOrdValueCmp keyKind ord (Set.unions [ alive, freeVariables combine, freeVariables left, freeVariables right ])
                  comb = emitCombine combine (Set.unions [ alive, freeVariables left, freeVariables right ])
                  lCode = emitBoxed mapTy (Set.union alive (freeVariables right)) left
                  rCode = emitBoxed mapTy alive right
              in retMap ("{ " <> cmp.bind <> comb.bind <> mapPrefix <> "__purust_map_intersection_with_by(" <> cmp.ref <> ", " <> comb.ref <> ", " <> lCode <> ", " <> rCode <> ") }")
            MapUnsafeIntersectionWith { cmpFn, keyKind, combine, left, right } ->
              let cmp = emitFnValueCmp keyKind cmpFn (Set.unions [ alive, freeVariables combine, freeVariables left, freeVariables right ])
                  comb = emitCombine combine (Set.unions [ alive, freeVariables left, freeVariables right ])
                  lCode = emitBoxed mapTy (Set.union alive (freeVariables right)) left
                  rCode = emitBoxed mapTy alive right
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
            MapFromFoldableArray { ord, keyKind, arr } -> case keyKind of
              Just OrdInt ->
                let aCode = emitBoxed Any alive arr
                in retMap ("{ let __mk_arr = " <> aCode <> "; " <> mapPrefix <> "__purust_map_from_array_int(&__mk_arr) }")
              Just OrdString ->
                let aCode = emitBoxed Any alive arr
                in retMap ("{ let __mk_arr = " <> aCode <> "; " <> mapPrefix <> "__purust_map_from_array_str(&__mk_arr) }")
              _ ->
                let cmp = emitOrdValueCmp keyKind ord (Set.union alive (freeVariables arr))
                    aCode = emitBoxed Any alive arr
                in retMap ("{ " <> cmp.bind <> "let __mk_arr = " <> aCode <> "; " <> mapPrefix <> "__purust_map_from_array_by(" <> cmp.ref <> ", &__mk_arr) }")
            MapFromFoldableWithArray { ord, keyKind, combine, arr } -> case keyKind of
              Just OrdString ->
                let comb = emitCombine combine (Set.union alive (freeVariables arr))
                    aCode = emitBoxed Any alive arr
                in retMap ("{ " <> comb.bind <> "let __mk_arr = " <> aCode <> "; let mut __mk_v = " <> mapPrefix <> "__purust_map_vec_from_array_with_str(" <> comb.ref <> ", &__mk_arr); " <> mapPrefix <> "__purust_map_from_sorted_slice(&mut __mk_v) }")
              _ ->
                let cmp = emitOrdValueCmp keyKind ord (Set.unions [ alive, freeVariables combine, freeVariables arr ])
                    comb = emitCombine combine (Set.union alive (freeVariables arr))
                    aCode = emitBoxed Any alive arr
                in retMap ("{ " <> cmp.bind <> comb.bind <> "let __mk_arr = " <> aCode <> "; " <> mapPrefix <> "__purust_map_from_array_with_by(" <> cmp.ref <> ", " <> comb.ref <> ", &__mk_arr) }")
            SetFromFoldableArray { ord, keyKind, arr } -> case keyKind of
              Just OrdInt ->
                let aCode = emitBoxed Any alive arr
                in retMap ("{ let __mk_arr = " <> aCode <> "; " <> mapPrefix <> "__purust_set_from_array_int(&__mk_arr) }")
              Just OrdString ->
                let aCode = emitBoxed Any alive arr
                in retMap ("{ let __mk_arr = " <> aCode <> "; " <> mapPrefix <> "__purust_set_from_array_str(&__mk_arr) }")
              _ ->
                let cmp = emitOrdValueCmp keyKind ord (Set.union alive (freeVariables arr))
                    aCode = emitBoxed Any alive arr
                in retMap ("{ " <> cmp.bind <> "let __mk_arr = " <> aCode <> "; " <> mapPrefix <> "__purust_set_from_array_by(" <> cmp.ref <> ", &__mk_arr) }")
            MapToArray { map: mp } ->
              let Tuple mBind mRef = emitBorrowedMap alive mp
              in Just (boxUnbox renames valueEnums globalClassFields currentMod appTy Any ("{ " <> mBind <> mapPrefix <> "__purust_map_to_array(" <> mRef <> ") }"))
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
