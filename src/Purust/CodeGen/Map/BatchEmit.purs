-- | Tuple-map batch pipelines, linear loop-map updates, and borrowed-Int map batch emission.
module Purust.CodeGen.Map.BatchEmit
  ( emitTupleMapBatchPipeline
  , emitLinearMapUpdate
  , emitTupleMapBatchBorrowedInt
  ) where

import Prelude
import PureScript.Backend.Optimizer.Syntax (BackendAccessor(..), BackendOperator(..), BackendOperator1(..), BackendSyntax(..))
import PureScript.Backend.Optimizer.Semantics (NeutralExpr(..))
import Purust.DataLayout (ValueEnums)
import Purust.MapIntrinsics (KeyOrd(..), MapCall(..))
import Purust.MapIntrinsics as MapIntrinsics
import PureScript.Backend.Optimizer.CoreFn (ExprType(..), Ident(..), ModuleName(..), Qualified(..))
import Data.String as String
import Data.Array as Array
import Data.Array.NonEmpty as NonEmptyArray
import Data.Newtype (unwrap)
import Data.Tuple (Tuple(..))
import Data.Set (Set)
import Data.Set as Set
import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe)
import Purust.CodeGen.Types (EmitExprFn, LinearLoopMapInfo, LinearLoopMapKind(..), LinearMapUpdate(..), LoopContext, ReuseContext, TupleMapBatchPipeline, TupleMapBatchStep(..))
import Purust.CodeGen.TypeRepr (boxUnbox, directCallName, exprChildren, freeVariables, localVarName, sanitizeIdent, stripCodegenWrappers)
import Purust.CodeGen.Ir.Core (inferTypeExpr)
import Purust.CodeGen.Ir.Analysis (extractFusedPeekBranch)
import Purust.CodeGen.Map.Analysis (matchLinearLoopMapUpdate)

emitTupleMapBatchPipeline
  :: EmitExprFn -> Boolean
  -> Map.Map String String
  -> ValueEnums
  -> String
  -> Set.Set String
  -> ReuseContext
  -> Map.Map String ExprType
  -> Map.Map String (Array (Tuple String ExprType))
  -> Map.Map String ExprType
  -> Set.Set String
  -> TupleMapBatchPipeline
  -> String
emitTupleMapBatchPipeline emitExpr asFlatVec renames valueEnums currentMod allZeroArity reuseContext aritiesMap globalClassFields bound alive pipe =
  let
    mapPrefix = if currentMod == "Data_Map_Internal" then "crate::" else "Purs_Data_Map_Internal::"
    tupleRust = if currentMod == "Data_Tuple" then "crate::Tuple" else "Purs_Data_Tuple::Tuple"
    mapTy = ADT "Map" [ "Data", "Map", "Internal", "Map" ] []
    tupleTy = ADT "Tuple" [ "Data", "Tuple", "Tuple" ] []
    mapRustRepr = "std::rc::Rc<" <> mapPrefix <> "Map>"
    boxTo ty curB curA e =
      let raw = emitExpr renames valueEnums currentMod allZeroArity reuseContext Nothing aritiesMap globalClassFields curB curA false e
          act = inferTypeExpr currentMod aritiesMap globalClassFields curB e
      in boxUnbox renames valueEnums globalClassFields currentMod ty act raw
    stepFreeVars = case _ of
      BatchAlterTuple s ->
        Set.unions
          [ freeVariables s.arr
          , fromMaybe Set.empty (map (\e -> Set.delete s.fieldVar (freeVariables e)) s.someArm)
          , fromMaybe Set.empty (map freeVariables s.noneArm)
          ]
      BatchCondDeleteTuple s ->
        Set.union (freeVariables s.arr) (Set.delete s.accParam (Set.delete s.elParam (freeVariables s.cond)))
    isEmptyInit e = case stripCodegenWrappers e of
      NeutralExpr (Var (Qualified (Just (ModuleName "Data.Map.Internal")) (Ident "empty"))) -> true
      NeutralExpr (Var (Qualified Nothing (Ident "empty"))) | currentMod == "Data_Map_Internal" -> true
      NeutralExpr (CtorSaturated (Qualified (Just (ModuleName "Data.Map.Internal")) _) _ _ (Ident "Leaf") []) -> true
      _ -> false
    emptyInit = isEmptyInit pipe.init
    matchArraySliceCall e = case stripCodegenWrappers e of
      NeutralExpr (UncurriedApp f [ s, en, b ]) | directCallName currentMod f == Just "Data_Array_sliceImpl" ->
        Just { start: s, end: en, base: b }
      NeutralExpr (App f as)
        | directCallName currentMod f == Just "Data_Array_sliceImpl"
        , [ s, en, b ] <- NonEmptyArray.toArray as ->
            Just { start: s, end: en, base: b }
      _ -> Nothing
    stepArrExpr = case _ of
      BatchAlterTuple r -> r.arr
      BatchCondDeleteTuple r -> r.arr
    stepSlices = map (\s -> matchArraySliceCall (stepArrExpr s)) pipe.steps
    allStepFvs = Array.foldl (\acc s -> Set.union acc (stepFreeVars s)) Set.empty pipe.steps
    initCode = boxTo mapTy bound (Set.union alive allStepFvs) pipe.init
    arrFrees = map stepFreeVars pipe.steps
    arrDecls = String.joinWith "" (Array.mapWithIndex (\i s ->
      let subF = Array.drop (i + 1) arrFrees
          aAlive = Set.union alive (Array.foldl Set.union Set.empty subF)
      in case Array.index stepSlices i of
        Just (Just sl) ->
          let sAlive = Set.unions [ aAlive, freeVariables sl.end, freeVariables sl.base ]
              eAlive = Set.union aAlive (freeVariables sl.base)
              sCode = boxTo Int bound sAlive sl.start
              eCode = boxTo Int bound eAlive sl.end
              bCode = boxTo Any bound aAlive sl.base
          in "    let __mb_s_" <> show i <> ": i64 = " <> sCode <> ";\n" <>
             "    let __mb_e_" <> show i <> ": i64 = " <> eCode <> ";\n" <>
             "    let __mb_base_" <> show i <> " = " <> bCode <> ";\n"
        _ ->
          let aCode = boxTo Any bound aAlive (stepArrExpr s)
          in "    let __mb_arr_" <> show i <> " = " <> aCode <> ";\n"
    ) pipe.steps)
    sliceCond =
      let pats = Array.mapWithIndex (\i mbSl ->
            case mbSl of
              Just _ -> "std::option::Option::Some(__mb_bslice_" <> show i <> ")"
              Nothing -> "std::option::Option::Some(__mb_slice_" <> show i <> ")"
          ) stepSlices
          exprs = Array.mapWithIndex (\i mbSl ->
            case mbSl of
              Just _ -> "__mb_base_" <> show i <> ".boxed_array_slice_now()"
              Nothing -> "__mb_arr_" <> show i <> ".boxed_array_slice_now()"
          ) stepSlices
      in "if let (" <> String.joinWith ", " pats <> ") = (" <> String.joinWith ", " exprs <> ")"
    fastSliceDecls = String.joinWith "" (Array.mapWithIndex (\i mbSl ->
      case mbSl of
        Just _ ->
          "        let __mb_slice_" <> show i <> " = { let __len = __mb_bslice_" <> show i <> ".len() as i64; let __lo = if __mb_s_" <> show i <> " < 0 { (__len + __mb_s_" <> show i <> ").max(0) } else { __mb_s_" <> show i <> ".min(__len) } as usize; let __hi = (if __mb_e_" <> show i <> " < 0 { (__len + __mb_e_" <> show i <> ").max(0) } else { __mb_e_" <> show i <> ".min(__len) } as usize).max(__lo); &__mb_bslice_" <> show i <> "[__lo..__hi] };\n"
        Nothing -> ""
    ) stepSlices)
    capExpr = case pipe.steps of
      [] -> "0"
      _ -> "__mb_slice_0.len()"
    tblValTy = if asFlatVec then "crate::UnknownType" else "(crate::UnknownType, crate::UnknownType)"
    initTblCode =
      if emptyInit then
        "        let mut __mb_tbl: std::collections::HashMap<(i64, " <> mapPrefix <> "__PurustFlatStrKey), " <> tblValTy <> ", purust_core::PurustFxBuildHasher> = std::collections::HashMap::with_capacity_and_hasher(" <> capExpr <> ", Default::default());\n"
      else
        "        let mut __mb_tbl: std::collections::HashMap<(i64, " <> mapPrefix <> "__PurustFlatStrKey), " <> tblValTy <> ", purust_core::PurustFxBuildHasher> = std::collections::HashMap::with_capacity_and_hasher(" <> capExpr <> ", Default::default());\n" <>
        "        " <> mapPrefix <> "__purust_map_visit_entries(__mb_init.as_ref(), &mut |__k, __v| {\n" <>
        "            let " <> tupleRust <> "::Tuple(ref __k0, ref __k1) = *__k.unwrap_class::<" <> tupleRust <> ">();\n" <>
        "            __mb_tbl.insert((__k0.unwrap_int(), " <> mapPrefix <> "__PurustFlatStrKey::from_str(__k1.unwrap_string_ref())), " <> (if asFlatVec then "__v.clone()" else "(__k.clone(), __v.clone())") <> ");\n" <>
        "        });\n"
    onlyAdtBorrowCond targetVar = go
      where
      go e = case stripCodegenWrappers e of
        NeutralExpr (PrimOp (Op1 (OpIsTag _) a)) | localVarName a == Just targetVar -> true
        NeutralExpr (Accessor base (GetCtorField _ _ _ _ _ _)) | localVarName base == Just targetVar -> true
        NeutralExpr (App f as)
          | Just (MapIntrinsics.MapLookup info) <- MapIntrinsics.matchMapIntrinsicCall currentMod reuseContext.localOrdKinds true true f (NonEmptyArray.toArray as)
          , info.keyKind == Just MapIntrinsics.OrdTupleIntStr
          , localVarName info.key == Just targetVar -> go info.map
        NeutralExpr (App f as)
          | Just (MapIntrinsics.MapMember info) <- MapIntrinsics.matchMapIntrinsicCall currentMod reuseContext.localOrdKinds true true f (NonEmptyArray.toArray as)
          , info.keyKind == Just MapIntrinsics.OrdTupleIntStr
          , localVarName info.key == Just targetVar -> go info.map
        NeutralExpr (Local mbId lvl) ->
          let nm = case mbId of
                Just (Ident n) -> sanitizeIdent n
                Nothing -> "lvl_" <> show (unwrap lvl)
          in nm /= targetVar
        _ -> Array.all go (exprChildren e)
    emitFastStep i = case _ of
      BatchAlterTuple s ->
        let someBound = Map.insert s.fieldVar Any bound
            emitArm armBound mbExpr = case mbExpr of
              Nothing -> "std::option::Option::None"
              Just e ->
                let aFree = Set.delete s.fieldVar (freeVariables e)
                    aAlive = Set.delete s.fieldVar (Set.union alive aFree)
                    raw = emitExpr renames valueEnums currentMod allZeroArity reuseContext Nothing aritiesMap globalClassFields armBound aAlive false e
                    ty = inferTypeExpr currentMod aritiesMap globalClassFields armBound e
                in "std::option::Option::Some(" <> boxUnbox renames valueEnums globalClassFields currentMod Any ty raw <> ")"
            someCode = emitArm someBound s.someArm
            noneCode = emitArm bound s.noneArm
            occTake = if asFlatVec then "std::mem::replace(__e.get_mut(), purust_core::Value::Unit)" else "std::mem::replace(&mut __e.get_mut().1, purust_core::Value::Unit)"
            occSet = if asFlatVec then "*__e.get_mut() = __nv;" else "__e.get_mut().1 = __nv;"
            vacIns = if asFlatVec then "__e.insert(__nv);" else "__e.insert((__fl_el.clone(), __nv));"
        in "        for __fl_el in __mb_slice_" <> show i <> ".iter() {\n" <>
           "            let " <> tupleRust <> "::Tuple(ref __k0, ref __k1) = *__fl_el.unwrap_class::<" <> tupleRust <> ">();\n" <>
           "            match __mb_tbl.entry((__k0.unwrap_int(), " <> mapPrefix <> "__PurustFlatStrKey::from_str(__k1.unwrap_string_ref()))) {\n" <>
           "                std::collections::hash_map::Entry::Occupied(mut __e) => {\n" <>
           "                    let mut " <> s.fieldVar <> " = " <> occTake <> ";\n" <>
           "                    match " <> someCode <> " {\n" <>
           "                        std::option::Option::Some(__nv) => { " <> occSet <> " }\n" <>
           "                        std::option::Option::None => { __e.remove(); }\n" <>
           "                    }\n" <>
           "                }\n" <>
           "                std::collections::hash_map::Entry::Vacant(__e) => {\n" <>
           "                    if let std::option::Option::Some(__nv) = " <> noneCode <> " {\n" <>
           "                        " <> vacIns <> "\n" <>
           "                    }\n" <>
           "                }\n" <>
           "            }\n" <>
           "        }\n"
      BatchCondDeleteTuple s ->
        let borrowEl = onlyAdtBorrowCond s.elParam s.cond
            lmKind = if asFlatVec then LinearTupleIntStrMapFlat else LinearTupleIntStrMap
            condReuse = reuseContext
              { linearLoopMaps = Map.insert s.accParam { kind: lmKind, varName: "__mb_tbl" } reuseContext.linearLoopMaps
              , borrowedAdtVars = if borrowEl then Set.insert s.elParam reuseContext.borrowedAdtVars else Set.delete s.elParam reuseContext.borrowedAdtVars
              }
            condBound = Map.insert s.elParam tupleTy (Map.insert s.accParam mapTy bound)
            condFree = Set.delete s.accParam (Set.delete s.elParam (freeVariables s.cond))
            condAlive = Set.delete s.accParam (Set.delete s.elParam (Set.union alive condFree))
            condRaw = emitExpr renames valueEnums currentMod allZeroArity condReuse Nothing aritiesMap globalClassFields condBound condAlive false s.cond
            condTy = inferTypeExpr currentMod aritiesMap globalClassFields condBound s.cond
            condCode = boxUnbox renames valueEnums globalClassFields currentMod Boolean condTy condRaw
            condTest = if s.deleteOnTrue then condCode else "!(" <> condCode <> ")"
            elBind = if borrowEl
              then "            let " <> s.elParam <> ": &" <> tupleRust <> " = (__fl_el).unwrap_class::<" <> tupleRust <> ">();\n"
              else "            let mut " <> s.elParam <> " = (__fl_el).unwrap_class_shared::<" <> tupleRust <> ">();\n"
        in "        for __fl_el in __mb_slice_" <> show i <> ".iter() {\n" <>
           elBind <>
           "            if " <> condTest <> " {\n" <>
           "                let " <> tupleRust <> "::Tuple(ref __dk0, ref __dk1) = *__fl_el.unwrap_class::<" <> tupleRust <> ">();\n" <>
           "                __mb_tbl.remove(&(__dk0.unwrap_int(), " <> mapPrefix <> "__PurustFlatStrKey::from_str(__dk1.unwrap_string_ref())));\n" <>
           "            }\n" <>
           "        }\n"
    emitSlowStep i s =
      let accParam = case s of
            BatchAlterTuple r -> r.accParam
            BatchCondDeleteTuple r -> r.accParam
          elParam = case s of
            BatchAlterTuple r -> r.elParam
            BatchCondDeleteTuple r -> r.elParam
          stepBody = case s of
            BatchAlterTuple r -> r.stepBody
            BatchCondDeleteTuple r -> r.stepBody
          sBound = Map.insert elParam tupleTy (Map.insert accParam mapTy bound)
          sFree = Set.delete elParam (Set.delete accParam (freeVariables stepBody))
          sAlive = Set.delete elParam (Set.delete accParam (Set.union alive sFree))
          sRaw = emitExpr renames valueEnums currentMod allZeroArity reuseContext Nothing aritiesMap globalClassFields sBound sAlive false stepBody
          sTy = inferTypeExpr currentMod aritiesMap globalClassFields sBound stepBody
          sFinal = boxUnbox renames valueEnums globalClassFields currentMod mapTy sTy sRaw
          slowArrPrep = case Array.index stepSlices i of
            Just (Just _) ->
              let arrPfx = if currentMod == "Data_Array" then "" else "Purs_Data_Array::"
              in "        let __mb_arr_" <> show i <> " = (" <> arrPfx <> "Data_Array_sliceImpl()).call_func3(crate::mk_int(__mb_s_" <> show i <> "), crate::mk_int(__mb_e_" <> show i <> "), __mb_base_" <> show i <> ");\n"
            _ -> ""
      in slowArrPrep <>
         "        for __fl_el in __mb_arr_" <> show i <> ".array_iter() {\n" <>
         "            let mut " <> accParam <> ": " <> mapRustRepr <> " = __fl_acc;\n" <>
         "            let mut " <> elParam <> " = (__fl_el).unwrap_class_shared::<" <> tupleRust <> ">();\n" <>
         "            __fl_acc = " <> sFinal <> ";\n" <>
         "        }\n"
    slowStepsCode = String.joinWith "" (Array.mapWithIndex emitSlowStep pipe.steps)
    fastReturn =
      if asFlatVec then
        "        __mb_tbl\n"
      else
        "        let mut __mb_pairs: Vec<(i64, u64, " <> mapPrefix <> "__PurustFlatStrKey, (crate::UnknownType, crate::UnknownType))> = __mb_tbl.into_iter().map(|((__k0, __k1), __kv)| { let __p8 = " <> mapPrefix <> "__purust_str_prefix8_be(__k1.as_str()); (__k0, __p8, __k1, __kv) }).collect();\n" <>
        "        __mb_pairs.sort_unstable_by(|__a, __b| __a.0.cmp(&__b.0).then_with(|| __a.1.cmp(&__b.1)).then_with(|| __a.2.as_str().cmp(__b.2.as_str())));\n" <>
        "        let mut __mb_out: Vec<(crate::UnknownType, crate::UnknownType)> = __mb_pairs.into_iter().map(|(_, _, _, __kv)| __kv).collect();\n" <>
        "        " <> mapPrefix <> "__purust_map_from_sorted_slice(&mut __mb_out)\n"
    slowReturn =
      if asFlatVec then
        "        let mut __mb_fb: std::collections::HashMap<(i64, " <> mapPrefix <> "__PurustFlatStrKey), crate::UnknownType, purust_core::PurustFxBuildHasher> = std::collections::HashMap::with_capacity_and_hasher(" <> mapPrefix <> "__purust_map_sz(__fl_acc.as_ref()) as usize, Default::default());\n" <>
        "        " <> mapPrefix <> "__purust_map_visit_entries(__fl_acc.as_ref(), &mut |__k, __v| {\n" <>
        "            let " <> tupleRust <> "::Tuple(ref __k0, ref __k1) = *__k.unwrap_class::<" <> tupleRust <> ">();\n" <>
        "            __mb_fb.insert((__k0.unwrap_int(), " <> mapPrefix <> "__PurustFlatStrKey::from_str(__k1.unwrap_string_ref())), __v.clone());\n" <>
        "        });\n" <>
        "        __mb_fb\n"
      else "        __fl_acc\n"
    initDecl = if emptyInit then "" else "    let __mb_init: " <> mapRustRepr <> " = " <> initCode <> ";\n"
    slowInit = if emptyInit then mapPrefix <> "Data_Map_Internal_empty()" else "__mb_init"
  in "{\n" <> initDecl <> arrDecls <>
     "    " <> sliceCond <> " {\n" <>
     fastSliceDecls <>
     initTblCode <>
     String.joinWith "" (Array.mapWithIndex emitFastStep pipe.steps) <>
     fastReturn <>
     "    } else {\n" <>
     "        let mut __fl_acc: " <> mapRustRepr <> " = " <> slowInit <> ";\n" <>
     slowStepsCode <>
     slowReturn <>
     "    }\n}"


emitLinearMapUpdate
  :: EmitExprFn -> Map String String
  -> ValueEnums
  -> String
  -> Set String
  -> ReuseContext
  -> Maybe LoopContext
  -> Map String ExprType
  -> Map String (Array (Tuple String ExprType))
  -> Map String ExprType
  -> Set String
  -> LinearLoopMapInfo
  -> String
  -> NeutralExpr
  -> Maybe { prep :: String, apply :: String }
emitLinearMapUpdate emitExpr renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound alive lm tag expr =
  case matchLinearLoopMapUpdate currentMod reuseContext.localOrdKinds reuseContext.linearLoopMaps lm expr of
    Nothing -> Nothing
    Just LinearUpdSame -> Just { prep: "", apply: "" }
    Just (LinearUpdInsert key val) ->
      let kAlive = Set.union alive (freeVariables val)
          kRaw = emitExpr renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound kAlive false key
          kTy = inferTypeExpr currentMod aritiesMap globalClassFields bound key
          kCode = boxUnbox renames valueEnums globalClassFields currentMod Int kTy kRaw
      in case lm.kind of
        LinearIntSet ->
          Just
            { prep: "let __lm_k_" <> tag <> ": i64 = " <> kCode <> "; "
            , apply: lm.varName <> ".insert(__lm_k_" <> tag <> "); "
            }
        LinearIntMap ->
          let vRaw = emitExpr renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound alive false val
              vTy = inferTypeExpr currentMod aritiesMap globalClassFields bound val
              vCode = boxUnbox renames valueEnums globalClassFields currentMod Any vTy vRaw
          in Just
            { prep: "let __lm_k_" <> tag <> ": i64 = " <> kCode <> "; let __lm_v_" <> tag <> " = " <> vCode <> "; "
            , apply: lm.varName <> ".insert(__lm_k_" <> tag <> ", __lm_v_" <> tag <> "); "
            }
        LinearIntFlagMap ->
          let mbFlagExpr = case stripCodegenWrappers val of
                NeutralExpr (CtorSaturated _ _ _ (Ident "Tuple") [ Tuple _ bExpr, _ ]) -> Just bExpr
                NeutralExpr (App fn args) | directCallName currentMod fn == Just "Data_Tuple_Tuple", [ bExpr, _ ] <- NonEmptyArray.toArray args -> Just bExpr
                NeutralExpr (UncurriedApp fn [ bExpr, _ ]) | directCallName currentMod fn == Just "Data_Tuple_Tuple" -> Just bExpr
                _ -> Nothing
          in case mbFlagExpr of
            Just bExpr ->
              let fRaw = emitExpr renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound alive false bExpr
                  fTy = inferTypeExpr currentMod aritiesMap globalClassFields bound bExpr
                  fCode = boxUnbox renames valueEnums globalClassFields currentMod Boolean fTy fRaw
              in Just
                { prep: "let __lm_k_" <> tag <> ": i64 = " <> kCode <> "; let __lm_f_" <> tag <> ": bool = " <> fCode <> "; "
                , apply: lm.varName <> ".set_flag(__lm_k_" <> tag <> ", __lm_f_" <> tag <> "); "
                }
            Nothing -> Nothing
        LinearStringMap ->
          let vRaw = emitExpr renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound alive false val
              vTy = inferTypeExpr currentMod aritiesMap globalClassFields bound val
              vCode = boxUnbox renames valueEnums globalClassFields currentMod Any vTy vRaw
          in case localVarName key of
            Just kn | Set.member kn reuseContext.borrowedStrVars ->
              Just
                { prep: "let __lm_v_" <> tag <> " = " <> vCode <> "; "
                , apply: lm.varName <> ".insert_str(" <> kn <> ", __lm_v_" <> tag <> "); "
                }
            _ ->
              let ksCode = boxUnbox renames valueEnums globalClassFields currentMod String kTy kRaw
              in Just
                { prep: "let __lm_k_" <> tag <> ": String = " <> ksCode <> "; let __lm_v_" <> tag <> " = " <> vCode <> "; "
                , apply: lm.varName <> ".insert_owned(__lm_k_" <> tag <> ", __lm_v_" <> tag <> "); "
                }
        LinearStringIntMap ->
          let vRaw = emitExpr renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound alive false val
              vTy = inferTypeExpr currentMod aritiesMap globalClassFields bound val
              vCode = boxUnbox renames valueEnums globalClassFields currentMod Int vTy vRaw
          in case localVarName key of
            Just kn | Set.member kn reuseContext.borrowedStrVars ->
              Just
                { prep: "let __lm_v_" <> tag <> ": i64 = " <> vCode <> "; "
                , apply: lm.varName <> ".insert_str(" <> kn <> ", __lm_v_" <> tag <> "); "
                }
            _ ->
              let ksCode = boxUnbox renames valueEnums globalClassFields currentMod String kTy kRaw
              in Just
                { prep: "let __lm_k_" <> tag <> ": String = " <> ksCode <> "; let __lm_v_" <> tag <> ": i64 = " <> vCode <> "; "
                , apply: lm.varName <> ".insert_owned(__lm_k_" <> tag <> ", __lm_v_" <> tag <> "); "
                }
        LinearTupleIntStrMap -> Nothing
        LinearTupleIntStrMapFlat -> Nothing
        LinearTupleIntStrMapBorrowedInt -> Nothing
        LinearRoDenseIntMap -> Nothing
        LinearRoStrHashMap -> Nothing
        LinearPairIntHashMap -> Nothing
    Just (LinearUpdDelete key) ->
      if lm.kind == LinearRoDenseIntMap || lm.kind == LinearRoStrHashMap || lm.kind == LinearPairIntHashMap || lm.kind == LinearTupleIntStrMap || lm.kind == LinearTupleIntStrMapFlat || lm.kind == LinearTupleIntStrMapBorrowedInt then Nothing
      else if lm.kind == LinearStringMap || lm.kind == LinearStringIntMap then
        case localVarName key of
          Just kn | Set.member kn reuseContext.borrowedStrVars ->
            Just { prep: "", apply: lm.varName <> ".remove(" <> kn <> "); " }
          _ ->
            let kRaw = emitExpr renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound alive false key
                kTy = inferTypeExpr currentMod aritiesMap globalClassFields bound key
                ksCode = boxUnbox renames valueEnums globalClassFields currentMod String kTy kRaw
            in Just
              { prep: "let __lm_k_" <> tag <> ": String = " <> ksCode <> "; "
              , apply: lm.varName <> ".remove(__lm_k_" <> tag <> ".as_str()); "
              }
      else
        let kRaw = emitExpr renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound alive false key
            kTy = inferTypeExpr currentMod aritiesMap globalClassFields bound key
            kCode = boxUnbox renames valueEnums globalClassFields currentMod Int kTy kRaw
        in Just
          { prep: "let __lm_k_" <> tag <> ": i64 = " <> kCode <> "; "
          , apply: lm.varName <> ".remove(&__lm_k_" <> tag <> "); "
          }

-- | Emit a borrowed-key (`(i64, &str)`) unboxed-`i64`-value `HashMap` for a
-- | non-escaping `Map (Tuple Int String) Int` batch pipeline. Pinned slice
-- | keepers live outside the `let` binding so `&str` keys borrow directly from
-- | the source arrays with zero string copies, zero `Value` drops, and
-- | single-hash `entry()` conditional deletes.
emitTupleMapBatchBorrowedInt
  :: EmitExprFn -> String
  -> Map.Map String String
  -> ValueEnums
  -> String
  -> Set.Set String
  -> ReuseContext
  -> Map.Map String ExprType
  -> Map.Map String (Array (Tuple String ExprType))
  -> Map.Map String ExprType
  -> Set.Set String
  -> TupleMapBatchPipeline
  -> { decls :: String, expr :: String }
emitTupleMapBatchBorrowedInt emitExpr bindName renames valueEnums currentMod allZeroArity reuseContext aritiesMap globalClassFields bound alive pipe =
  let
    tupleRust = if currentMod == "Data_Tuple" then "crate::Tuple" else "Purs_Data_Tuple::Tuple"
    mapTy = ADT "Map" [ "Data", "Map", "Internal", "Map" ] []
    tupleTy = ADT "Tuple" [ "Data", "Tuple", "Tuple" ] []
    boxTo ty curB curA e =
      let raw = emitExpr renames valueEnums currentMod allZeroArity reuseContext Nothing aritiesMap globalClassFields curB curA false e
          act = inferTypeExpr currentMod aritiesMap globalClassFields curB e
      in boxUnbox renames valueEnums globalClassFields currentMod ty act raw
    stepFreeVars = case _ of
      BatchAlterTuple s ->
        Set.unions
          [ freeVariables s.arr
          , fromMaybe Set.empty (map (\e -> Set.delete s.fieldVar (freeVariables e)) s.someArm)
          , fromMaybe Set.empty (map freeVariables s.noneArm)
          ]
      BatchCondDeleteTuple s ->
        Set.union (freeVariables s.arr) (Set.delete s.accParam (Set.delete s.elParam (freeVariables s.cond)))
    matchArraySliceCall e = case stripCodegenWrappers e of
      NeutralExpr (UncurriedApp f [ s, en, b ]) | directCallName currentMod f == Just "Data_Array_sliceImpl" ->
        Just { start: s, end: en, base: b }
      NeutralExpr (App f as)
        | directCallName currentMod f == Just "Data_Array_sliceImpl"
        , [ s, en, b ] <- NonEmptyArray.toArray as ->
            Just { start: s, end: en, base: b }
      _ -> Nothing
    stepArrExpr = case _ of
      BatchAlterTuple r -> r.arr
      BatchCondDeleteTuple r -> r.arr
    stepSlices = map (\s -> matchArraySliceCall (stepArrExpr s)) pipe.steps
    arrFrees = map stepFreeVars pipe.steps
    kArr i = "__fmk_" <> bindName <> "_arr_" <> show i
    kSlow i = "__fmk_" <> bindName <> "_slow_" <> show i
    kStart i = "__fmk_" <> bindName <> "_s_" <> show i
    kEnd i = "__fmk_" <> bindName <> "_e_" <> show i
    decls = String.joinWith "" (Array.mapWithIndex (\i s ->
      let subF = Array.drop (i + 1) arrFrees
          aAlive = Set.union alive (Array.foldl Set.union Set.empty subF)
      in case Array.index stepSlices i of
        Just (Just sl) ->
          let sAlive = Set.unions [ aAlive, freeVariables sl.end, freeVariables sl.base ]
              eAlive = Set.union aAlive (freeVariables sl.base)
              sCode = boxTo Int bound sAlive sl.start
              eCode = boxTo Int bound eAlive sl.end
              bCode = boxTo Any bound aAlive sl.base
          in "    let " <> kStart i <> ": i64 = " <> sCode <> ";\n" <>
             "    let " <> kEnd i <> ": i64 = " <> eCode <> ";\n" <>
             "    let " <> kArr i <> " = " <> bCode <> ";\n" <>
             "    let mut " <> kSlow i <> ": std::vec::Vec<crate::UnknownType> = std::vec::Vec::new();\n"
        _ ->
          let aCode = boxTo Any bound aAlive (stepArrExpr s)
          in "    let " <> kArr i <> " = " <> aCode <> ";\n" <>
             "    let mut " <> kSlow i <> ": std::vec::Vec<crate::UnknownType> = std::vec::Vec::new();\n"
    ) pipe.steps)
    sliceBind i = case Array.index stepSlices i of
      Just (Just _) ->
        "        let __mb_bslice_" <> show i <> ": &[crate::UnknownType] = if let std::option::Option::Some(__s) = " <> kArr i <> ".boxed_array_slice_now() { __s } else { " <> kSlow i <> " = " <> kArr i <> ".array_iter().collect(); &" <> kSlow i <> " };\n" <>
        "        let __mb_slice_" <> show i <> ": &[crate::UnknownType] = { let __len = __mb_bslice_" <> show i <> ".len() as i64; let __lo = if " <> kStart i <> " < 0 { (__len + " <> kStart i <> ").max(0) } else { " <> kStart i <> ".min(__len) } as usize; let __hi = (if " <> kEnd i <> " < 0 { (__len + " <> kEnd i <> ").max(0) } else { " <> kEnd i <> ".min(__len) } as usize).max(__lo); &__mb_bslice_" <> show i <> "[__lo..__hi] };\n"
      _ ->
        "        let __mb_slice_" <> show i <> ": &[crate::UnknownType] = if let std::option::Option::Some(__s) = " <> kArr i <> ".boxed_array_slice_now() { __s } else { " <> kSlow i <> " = " <> kArr i <> ".array_iter().collect(); &" <> kSlow i <> " };\n"
    sliceBinds = String.joinWith "" (Array.mapWithIndex (\i _ -> sliceBind i) pipe.steps)
    capExpr = case pipe.steps of
      [] -> "0"
      _ -> "__mb_slice_0.len()"
    matchSingleLookupCond s = case stripCodegenWrappers s.cond of
      NeutralExpr (Let mbId lvl lVal lBody) ->
        let lNm = case mbId of
              Just (Ident n) -> sanitizeIdent n
              Nothing -> "lvl_" <> show (unwrap lvl)
            lCall = case stripCodegenWrappers lVal of
              NeutralExpr (App lFn lArgs) -> MapIntrinsics.matchMapIntrinsicCall currentMod reuseContext.localOrdKinds true true lFn (NonEmptyArray.toArray lArgs)
              NeutralExpr (UncurriedApp lFn lArgs) -> MapIntrinsics.matchMapIntrinsicCall currentMod reuseContext.localOrdKinds true true lFn lArgs
              _ -> Nothing
        in case lCall of
          Just (MapLookup { keyKind: Just OrdTupleIntStr, key, map: mp })
            | localVarName key == Just s.elParam && localVarName mp == Just s.accParam ->
                let fv = "__purust_mlookup_" <> lNm
                in case extractFusedPeekBranch lNm fv lBody of
                  Just br | not (Set.member s.accParam (freeVariables br.justArm)) ->
                    Just { fieldVar: fv, justArm: br.justArm }
                  _ -> Nothing
          _ -> Nothing
      _ -> Nothing
    onlyAdtBorrowCond targetVar = go
      where
      go e = case stripCodegenWrappers e of
        NeutralExpr (PrimOp (Op1 (OpIsTag _) a)) | localVarName a == Just targetVar -> true
        NeutralExpr (Accessor base (GetCtorField _ _ _ _ _ _)) | localVarName base == Just targetVar -> true
        NeutralExpr (App f as)
          | Just (MapIntrinsics.MapLookup info) <- MapIntrinsics.matchMapIntrinsicCall currentMod reuseContext.localOrdKinds true true f (NonEmptyArray.toArray as)
          , info.keyKind == Just MapIntrinsics.OrdTupleIntStr
          , localVarName info.key == Just targetVar -> go info.map
        NeutralExpr (App f as)
          | Just (MapIntrinsics.MapMember info) <- MapIntrinsics.matchMapIntrinsicCall currentMod reuseContext.localOrdKinds true true f (NonEmptyArray.toArray as)
          , info.keyKind == Just MapIntrinsics.OrdTupleIntStr
          , localVarName info.key == Just targetVar -> go info.map
        NeutralExpr (Local mbId lvl) ->
          let nm = case mbId of
                Just (Ident n) -> sanitizeIdent n
                Nothing -> "lvl_" <> show (unwrap lvl)
          in nm /= targetVar
        _ -> Array.all go (exprChildren e)
    emitStep i = case _ of
      BatchAlterTuple s ->
        let someBound = Map.insert s.fieldVar Int bound
            emitArm armBound mbExpr = case mbExpr of
              Nothing -> "std::option::Option::None"
              Just e ->
                let aFree = Set.delete s.fieldVar (freeVariables e)
                    aAlive = Set.delete s.fieldVar (Set.union alive aFree)
                    raw = emitExpr renames valueEnums currentMod allZeroArity reuseContext Nothing aritiesMap globalClassFields armBound aAlive false e
                    ty = inferTypeExpr currentMod aritiesMap globalClassFields armBound e
                in "std::option::Option::Some(" <> boxUnbox renames valueEnums globalClassFields currentMod Int ty raw <> ")"
            someCode = emitArm someBound s.someArm
            noneCode = emitArm bound s.noneArm
        in "        for __fl_el in __mb_slice_" <> show i <> ".iter() {\n" <>
           "            let " <> tupleRust <> "::Tuple(ref __k0, ref __k1) = *__fl_el.unwrap_class::<" <> tupleRust <> ">();\n" <>
           "            match __mb_tbl.entry((__k0.unwrap_int(), __k1.unwrap_string_ref())) {\n" <>
           "                std::collections::hash_map::Entry::Occupied(mut __e) => {\n" <>
           "                    let mut " <> s.fieldVar <> ": i64 = *__e.get();\n" <>
           "                    match " <> someCode <> " {\n" <>
           "                        std::option::Option::Some(__nv) => { *__e.get_mut() = __nv; }\n" <>
           "                        std::option::Option::None => { __e.remove(); }\n" <>
           "                    }\n" <>
           "                }\n" <>
           "                std::collections::hash_map::Entry::Vacant(__e) => {\n" <>
           "                    if let std::option::Option::Some(__nv) = " <> noneCode <> " {\n" <>
           "                        __e.insert(__nv);\n" <>
           "                    }\n" <>
           "                }\n" <>
           "            }\n" <>
           "        }\n"
      BatchCondDeleteTuple s -> case matchSingleLookupCond s of
        Just sl | not (Set.member s.elParam (freeVariables sl.justArm)) ->
          let jBound = Map.insert sl.fieldVar Int bound
              jFree = Set.delete sl.fieldVar (freeVariables sl.justArm)
              jAlive = Set.delete sl.fieldVar (Set.union alive jFree)
              jRaw = emitExpr renames valueEnums currentMod allZeroArity reuseContext Nothing aritiesMap globalClassFields jBound jAlive false sl.justArm
              jTy = inferTypeExpr currentMod aritiesMap globalClassFields jBound sl.justArm
              jCode = boxUnbox renames valueEnums globalClassFields currentMod Boolean jTy jRaw
              jTest = if s.deleteOnTrue then jCode else "!(" <> jCode <> ")"
          in "        for __fl_el in __mb_slice_" <> show i <> ".iter() {\n" <>
             "            let " <> tupleRust <> "::Tuple(ref __dk0, ref __dk1) = *__fl_el.unwrap_class::<" <> tupleRust <> ">();\n" <>
             "            if let std::collections::hash_map::Entry::Occupied(__e) = __mb_tbl.entry((__dk0.unwrap_int(), __dk1.unwrap_string_ref())) {\n" <>
             "                let mut " <> sl.fieldVar <> ": i64 = *__e.get();\n" <>
             "                if " <> jTest <> " { __e.remove(); }\n" <>
             "            }\n" <>
             "        }\n"
        _ ->
          let borrowEl = onlyAdtBorrowCond s.elParam s.cond
              condReuse = reuseContext
                { linearLoopMaps = Map.insert s.accParam { kind: LinearTupleIntStrMapBorrowedInt, varName: "__mb_tbl" } reuseContext.linearLoopMaps
                , borrowedAdtVars = if borrowEl then Set.insert s.elParam reuseContext.borrowedAdtVars else Set.delete s.elParam reuseContext.borrowedAdtVars
                }
              condBound = Map.insert s.elParam tupleTy (Map.insert s.accParam mapTy bound)
              condFree = Set.delete s.accParam (Set.delete s.elParam (freeVariables s.cond))
              condAlive = Set.delete s.accParam (Set.delete s.elParam (Set.union alive condFree))
              condRaw = emitExpr renames valueEnums currentMod allZeroArity condReuse Nothing aritiesMap globalClassFields condBound condAlive false s.cond
              condTy = inferTypeExpr currentMod aritiesMap globalClassFields condBound s.cond
              condCode = boxUnbox renames valueEnums globalClassFields currentMod Boolean condTy condRaw
              condTest = if s.deleteOnTrue then condCode else "!(" <> condCode <> ")"
              elBind = if borrowEl
                then "            let " <> s.elParam <> ": &" <> tupleRust <> " = (__fl_el).unwrap_class::<" <> tupleRust <> ">();\n"
                else "            let mut " <> s.elParam <> " = (__fl_el).unwrap_class_shared::<" <> tupleRust <> ">();\n"
          in "        for __fl_el in __mb_slice_" <> show i <> ".iter() {\n" <>
             elBind <>
             "            if " <> condTest <> " {\n" <>
             "                let " <> tupleRust <> "::Tuple(ref __dk0, ref __dk1) = *__fl_el.unwrap_class::<" <> tupleRust <> ">();\n" <>
             "                __mb_tbl.remove(&(__dk0.unwrap_int(), __dk1.unwrap_string_ref()));\n" <>
             "            }\n" <>
             "        }\n"
  in { decls
     , expr:
         "{\n" <>
         sliceBinds <>
         "        let mut __mb_tbl: std::collections::HashMap<(i64, &str), i64, purust_core::PurustFxBuildHasher> = std::collections::HashMap::with_capacity_and_hasher(" <> capExpr <> ", Default::default());\n" <>
         String.joinWith "" (Array.mapWithIndex emitStep pipe.steps) <>
         "        __mb_tbl\n" <>
         "    }"
     }
