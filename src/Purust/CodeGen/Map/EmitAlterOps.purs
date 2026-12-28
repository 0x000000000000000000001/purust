-- | Map alter, set/map bulk operations, conversions, pop, and equality intrinsic emitters.
module Purust.CodeGen.Map.EmitAlterOps
  ( emitMapAlterAndBulkCall
  ) where

import Prelude
import Data.Map as Map
import Data.Maybe (Maybe(..))
import Data.Set as Set
import Data.Tuple (Tuple(..))
import PureScript.Backend.Optimizer.CoreFn (ExprType(..), Ident(..), ModuleName(..), ProperName(..), Qualified(..))
import PureScript.Backend.Optimizer.Semantics (NeutralExpr(..))
import PureScript.Backend.Optimizer.Syntax (BackendSyntax(..))
import Purust.CodeGen.Ir.Core (inferTypeExpr, shadowReuseVars, unboxRet)
import Purust.CodeGen.List.Emit (emitListCallWithTransforms)
import Purust.CodeGen.Map.Analysis (extractMapAlterOpt)
import Purust.CodeGen.Map.EmitStreams (MapEmitHelpers)
import Purust.CodeGen.TypeRepr (boxUnbox, directCallName, extractDirectAbsParams, freeVariables, localVarName, stripCodegenWrappers)
import Purust.CodeGen.Types (EmitExprFn, LoopContext, ReuseContext, UnboxedRetKind(..))
import Purust.DataLayout (ValueEnums)
import Purust.ListIntrinsics (ListCall(..), peelListTransforms)
import Purust.MapIntrinsics (KeyOrd(..), MapCall(..))

emitMapAlterAndBulkCall
  :: EmitExprFn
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
  -> MapEmitHelpers
  -> MapCall
  -> Maybe String
emitMapAlterAndBulkCall emitExpr renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound alive h =
  let
    { mapPrefix, mapTy, alterFnTy, emitBoxed, emitBorrowedMapTag, emitBorrowedMap, emitBorrowedStr, emitOrdValueCmp, emitFnValueCmp, emitBorrowedKeyAndCmp, emitStackTupleInsertKey, emitPairIntKey, retMap, retMaybe, retBool, emitCombine, emitPredClosure } = h
  in case _ of
    MapAlter { ord, keyKind, alterFn, key, map: mp } ->
      let alterFree = freeVariables alterFn
          restAfterKey = Set.unions [ alive, freeVariables mp, alterFree ]
          mCode = emitBoxed mapTy (Set.unions [ alive, alterFree, if keyKind == Just OrdString then freeVariables key else Set.empty ]) mp
          emitDispatchedAlter optParam optBody =
            let optFn = "&|mut " <> optParam <> ": std::option::Option<crate::UnknownType>| -> std::option::Option<crate::UnknownType> { " <> optBody <> " }"
                altFn = "|mut " <> optParam <> ": std::option::Option<crate::UnknownType>| -> (std::option::Option<crate::UnknownType>, ()) { (" <> optBody <> ", ()) }"
            in case keyKind of
              Just OrdString ->
                let Tuple kBind kRef = emitBorrowedStr restAfterKey key
                in retMap ("{ " <> kBind <> "let __mk_k: &str = " <> kRef <> "; " <> mapPrefix <> "__purust_map_alter_opt_str(" <> optFn <> ", __mk_k, " <> mCode <> ") }")
              Just OrdInt ->
                let kInt = emitBoxed Int restAfterKey key
                in retMap ("{ let __mk_k: i64 = " <> kInt <> "; " <> mapPrefix <> "__purust_map_alter_in_place_int(__mk_k, " <> altFn <> ", " <> mCode <> ").0 }")
              Just (OrdTuple OrdInt OrdInt) ->
                let pk = emitPairIntKey restAfterKey key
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
          in emitDispatchedAlter "__ma_opt" ("match __ma_opt { std::option::Option::Some(mut " <> optInfo.fieldVar <> ") => " <> someCode <> ", std::option::Option::None => " <> noneCode <> " }")
        Nothing -> case extractDirectAbsParams 1 alterFn of
          Just (Tuple [ curP ] aBody) ->
            let maybeTy = ADT "Maybe" [ "Data", "Maybe", "Maybe" ] [ Any ]
                cleanReuse = reuseContext { targetArrayPush = Nothing, targetUnboxedRet = Nothing, targetUnboxedEffScalar = Nothing }
                optParam = if curP == "_" then "__ma_unused" else curP
                innerDelete = if curP == "_" then Set.empty else Set.singleton curP
                altBound = if curP == "_" then bound else Map.insert curP maybeTy bound
                altReuse =
                  if curP == "_" then cleanReuse
                  else
                    let sh = shadowReuseVars [ curP ] cleanReuse
                    in sh { unboxedVars = Map.insert curP (UnboxedMaybe Any) sh.unboxedVars }
                emitInnerBody e =
                  let outerFree = Set.difference (freeVariables e) innerDelete
                      armAlive = Set.difference (Set.unions [ alive, outerFree, if keyKind == Just OrdString then freeVariables key else Set.empty ]) innerDelete
                      raw = emitExpr renames valueEnums currentMod allZeroArity altReuse Nothing aritiesMap globalClassFields altBound armAlive false e
                      ty = inferTypeExpr currentMod aritiesMap globalClassFields altBound e
                  in Tuple raw ty
                optBody = case stripCodegenWrappers aBody of
                  NeutralExpr (CtorSaturated (Qualified (Just (ModuleName "Data.Maybe")) _) _ (ProperName "Maybe") (Ident "Just") [ Tuple _ inner ]) ->
                    let Tuple raw ty = emitInnerBody inner
                    in "std::option::Option::Some(" <> boxUnbox renames valueEnums globalClassFields currentMod Any ty raw <> ")"
                  NeutralExpr (CtorSaturated (Qualified (Just (ModuleName "Data.Maybe")) _) _ (ProperName "Maybe") (Ident "Nothing") []) ->
                    "std::option::Option::None"
                  NeutralExpr (Var (Qualified (Just (ModuleName "Data.Maybe")) (Ident "Nothing"))) ->
                    "std::option::Option::None"
                  _ | curP /= "_" && localVarName (stripCodegenWrappers aBody) == Just curP ->
                    curP
                  _ ->
                    let Tuple raw ty = emitInnerBody aBody
                        boxed = boxUnbox renames valueEnums globalClassFields currentMod maybeTy ty raw
                    in unboxRet renames valueEnums globalClassFields currentMod (UnboxedMaybe Any) boxed
            in emitDispatchedAlter optParam optBody
          _ ->
            let restAfterOrd = Set.unions [ alive, freeVariables alterFn, freeVariables key, freeVariables mp ]
                cmp = emitOrdValueCmp keyKind ord restAfterOrd
                kCode = emitBoxed Any restAfterKey key
                fCode = emitBoxed alterFnTy (Set.unions [ alive, freeVariables key, freeVariables mp ]) alterFn
            in retMap ("{ " <> cmp.bind <> "let __mk_f = " <> fCode <> "; " <> mapPrefix <> "__purust_map_alter_by(" <> cmp.ref <> ", &|__a| __mk_f(__a), " <> kCode <> ", " <> mCode <> ") }")
    MapUpdate { ord, keyKind, updateFn, key, map: mp } -> case keyKind of
      Just OrdString ->
        let updFree = freeVariables updateFn
            restAfterKey = Set.unions [ alive, freeVariables mp, updFree ]
            Tuple kBind kRef = emitBorrowedStr restAfterKey key
            mCode = emitBoxed mapTy (Set.unions [ alive, updFree, freeVariables key ]) mp
            updTy = Func [ Any ] (ADT "Maybe" [ "Data", "Maybe", "Maybe" ] [ Any ])
            fCode = emitBoxed updTy (Set.unions [ alive, freeVariables key, freeVariables mp ]) updateFn
        in retMap ("{ " <> kBind <> "let __mk_k: &str = " <> kRef <> "; let __mk_u = " <> fCode <> "; " <> mapPrefix <> "__purust_map_alter_opt_str(&|__cur| match __cur { std::option::Option::None => std::option::Option::None, std::option::Option::Some(__v) => match __mk_u(__v).as_ref() { Purs_Data_Maybe::Maybe::Just(__nv) => std::option::Option::Some(__nv.clone()), Purs_Data_Maybe::Maybe::Nothing => std::option::Option::None } }, __mk_k, " <> mCode <> ") }")
      _ ->
        let updFree = freeVariables updateFn
            restAfterOrd = Set.unions [ alive, updFree, freeVariables key, freeVariables mp ]
            cmp = emitOrdValueCmp keyKind ord restAfterOrd
            kCode = emitBoxed Any (Set.unions [ alive, freeVariables mp, updFree ]) key
            updTy = Func [ Any ] (ADT "Maybe" [ "Data", "Maybe", "Maybe" ] [ Any ])
            fCode = emitBoxed updTy (Set.unions [ alive, freeVariables key, freeVariables mp ]) updateFn
            mCode = emitBoxed mapTy (Set.union alive updFree) mp
        in retMap ("{ " <> cmp.bind <> "let __mk_u = " <> fCode <> "; " <> mapPrefix <> "__purust_map_update_by(" <> cmp.ref <> ", &|__v| __mk_u(__v), &" <> kCode <> ", " <> mCode <> ") }")
    MapLookupOrd { dir, ord, keyKind, key, map: mp } ->
      let wrapOrd call =
            "match " <> call <> " { std::option::Option::Some((__k, __v)) => std::rc::Rc::new(Purs_Data_Maybe::Maybe::Just(purust_core::Record_key_value::into_value(purust_core::Record_key_value { key: std::option::Option::Some(__k), value: std::option::Option::Some(__v.into_owned()), ..Default::default() }))), std::option::Option::None => Purs_Data_Maybe::Maybe::__purust_ctor_Nothing() }"
      in case keyKind of
        Just OrdString ->
          let Tuple kBind kRef = emitBorrowedStr (Set.union alive (freeVariables mp)) key
              Tuple mBind mRef = emitBorrowedMap (Set.union alive (freeVariables key)) mp
          in retMaybe ("{ " <> kBind <> mBind <> wrapOrd (mapPrefix <> "__purust_map_lookup_ord_str_kv(" <> show dir <> ", " <> kRef <> ", " <> mRef <> ")") <> " }")
        _ ->
          let cmp = emitOrdValueCmp keyKind ord (Set.unions [ alive, freeVariables key, freeVariables mp ])
              kCode = emitBoxed Any (Set.union alive (freeVariables mp)) key
              Tuple mBind mRef = emitBorrowedMap alive mp
          in retMaybe ("{ " <> cmp.bind <> mBind <> wrapOrd (mapPrefix <> "__purust_map_lookup_ord_by(" <> show dir <> ", " <> cmp.ref <> ", &" <> kCode <> ", " <> mRef <> ")") <> " }")
    MapUnion { ord, keyKind, left, right } ->
      let lCode = emitBoxed mapTy (Set.union alive (freeVariables right)) left
          rCode = emitBoxed mapTy alive right
      in case keyKind of
        Just OrdString -> retMap ("{ " <> mapPrefix <> "__purust_map_union_str(" <> lCode <> ", " <> rCode <> ") }")
        _ ->
          let cmp = emitOrdValueCmp keyKind ord (Set.unions [ alive, freeVariables left, freeVariables right ])
          in retMap ("{ " <> cmp.bind <> mapPrefix <> "__purust_map_union_by(" <> cmp.ref <> ", " <> cmp.keepExisting <> ", " <> lCode <> ", " <> rCode <> ") }")
    MapUnionWith { ord, keyKind, combine, left, right } ->
      let combFree = freeVariables combine
          comb = emitCombine combine (Set.unions [ alive, freeVariables left, freeVariables right ])
          lCode = emitBoxed mapTy (Set.unions [ alive, combFree, freeVariables right ]) left
          rCode = emitBoxed mapTy (Set.union alive combFree) right
      in case keyKind of
        Just OrdString ->
          retMap ("{ " <> comb.bind <> mapPrefix <> "__purust_map_union_with_str(" <> comb.ref <> ", " <> lCode <> ", " <> rCode <> ") }")
        _ ->
          let cmp = emitOrdValueCmp keyKind ord (Set.unions [ alive, combFree, freeVariables left, freeVariables right ])
          in retMap ("{ " <> cmp.bind <> comb.bind <> mapPrefix <> "__purust_map_union_with_by(" <> cmp.ref <> ", " <> comb.ref <> ", " <> cmp.keepExisting <> ", " <> lCode <> ", " <> rCode <> ") }")
    MapUnsafeUnionWith { cmpFn, keyKind, combine, left, right } ->
      let combFree = freeVariables combine
          cmp = emitFnValueCmp keyKind cmpFn (Set.unions [ alive, combFree, freeVariables left, freeVariables right ])
          comb = emitCombine combine (Set.unions [ alive, freeVariables left, freeVariables right ])
          lCode = emitBoxed mapTy (Set.unions [ alive, combFree, freeVariables right ]) left
          rCode = emitBoxed mapTy (Set.union alive combFree) right
      in retMap ("{ " <> cmp.bind <> comb.bind <> mapPrefix <> "__purust_map_union_with_by(" <> cmp.ref <> ", " <> comb.ref <> ", " <> cmp.keepExisting <> ", " <> lCode <> ", " <> rCode <> ") }")
    MapIntersection { ord, keyKind, left, right } ->
      let lCode = emitBoxed mapTy (Set.union alive (freeVariables right)) left
          rCode = emitBoxed mapTy alive right
      in case keyKind of
        Just OrdString -> retMap ("{ " <> mapPrefix <> "__purust_map_intersection_str(" <> lCode <> ", " <> rCode <> ") }")
        _ ->
          let cmp = emitOrdValueCmp keyKind ord (Set.unions [ alive, freeVariables left, freeVariables right ])
          in retMap ("{ " <> cmp.bind <> mapPrefix <> "__purust_map_intersection_by(" <> cmp.ref <> ", " <> lCode <> ", " <> rCode <> ") }")
    MapIntersectionWith { ord, keyKind, combine, left, right } ->
      let combFree = freeVariables combine
          comb = emitCombine combine (Set.unions [ alive, freeVariables left, freeVariables right ])
          lCode = emitBoxed mapTy (Set.unions [ alive, combFree, freeVariables right ]) left
          rCode = emitBoxed mapTy (Set.union alive combFree) right
      in case keyKind of
        Just OrdString ->
          retMap ("{ " <> comb.bind <> mapPrefix <> "__purust_map_intersection_with_str(" <> comb.ref <> ", " <> lCode <> ", " <> rCode <> ") }")
        _ ->
          let cmp = emitOrdValueCmp keyKind ord (Set.unions [ alive, combFree, freeVariables left, freeVariables right ])
          in retMap ("{ " <> cmp.bind <> comb.bind <> mapPrefix <> "__purust_map_intersection_with_by(" <> cmp.ref <> ", " <> comb.ref <> ", " <> lCode <> ", " <> rCode <> ") }")
    MapUnsafeIntersectionWith { cmpFn, keyKind, combine, left, right } ->
      let combFree = freeVariables combine
          cmp = emitFnValueCmp keyKind cmpFn (Set.unions [ alive, combFree, freeVariables left, freeVariables right ])
          comb = emitCombine combine (Set.unions [ alive, freeVariables left, freeVariables right ])
          lCode = emitBoxed mapTy (Set.unions [ alive, combFree, freeVariables right ]) left
          rCode = emitBoxed mapTy (Set.union alive combFree) right
      in retMap ("{ " <> cmp.bind <> comb.bind <> mapPrefix <> "__purust_map_intersection_with_by(" <> cmp.ref <> ", " <> comb.ref <> ", " <> lCode <> ", " <> rCode <> ") }")
    MapDifference { ord, keyKind, left, right } ->
      let lCode = emitBoxed mapTy (Set.union alive (freeVariables right)) left
          rCode = emitBoxed mapTy alive right
      in case keyKind of
        Just OrdString -> retMap ("{ " <> mapPrefix <> "__purust_map_difference_str(" <> lCode <> ", " <> rCode <> ") }")
        _ ->
          let cmp = emitOrdValueCmp keyKind ord (Set.unions [ alive, freeVariables left, freeVariables right ])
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
    MapToArray { map: mp } -> let Tuple mBind mRef = emitBorrowedMap alive mp in Just (boxUnbox renames valueEnums globalClassFields currentMod Any Any ("{ " <> mBind <> mapPrefix <> "__purust_map_to_array(" <> mRef <> ") }"))
    SetToArray { map: mp } -> let Tuple mBind mRef = emitBorrowedMap alive mp in Just (boxUnbox renames valueEnums globalClassFields currentMod Any Any ("{ " <> mBind <> mapPrefix <> "__purust_map_keys_to_array(" <> mRef <> ") }"))
    MapValuesToArray { map: mp } -> let Tuple mBind mRef = emitBorrowedMap alive mp in Just (boxUnbox renames valueEnums globalClassFields currentMod Any Any ("{ " <> mBind <> mapPrefix <> "__purust_map_values_to_array(" <> mRef <> ") }"))
    MapPop { ord, keyKind, key, map: mp } -> let mCode = emitBoxed mapTy (if keyKind == Just OrdString then Set.union alive (freeVariables key) else alive) mp in case keyKind of
      Just OrdInt -> retMaybe ("{ let __mk_k: i64 = " <> emitBoxed Int (Set.union alive (freeVariables mp)) key <> "; " <> mapPrefix <> "__purust_map_pop_int(__mk_k, " <> mCode <> ") }")
      Just OrdString -> let Tuple kBind kRef = emitBorrowedStr (Set.union alive (freeVariables mp)) key in retMaybe ("{ " <> kBind <> "let __mk_k: &str = " <> kRef <> "; " <> mapPrefix <> "__purust_map_pop_str(__mk_k, " <> mCode <> ") }")
      _ -> let kc = emitBorrowedKeyAndCmp keyKind ord key (Set.union alive (freeVariables mp)) in retMaybe ("{ " <> kc.bind <> "let __mk_cmp_pop = " <> kc.cmpExpr <> "; " <> mapPrefix <> "__purust_map_pop_by(&__mk_cmp_pop, " <> kc.keyRef <> ", " <> mCode <> ") }")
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
    _ -> Nothing
