-- | Emits fromFoldable, unfoldr, and partial foldWithIndex array intrinsics.
module Purust.CodeGen.Array.EmitUnfold
  ( MapValuesFoldSpec
  , matchMapValuesFold
  , emitMapValuesBuild
  , emitArrayUnfold
  ) where

import Prelude
import PureScript.Backend.Optimizer.Syntax (BackendOperator(..), BackendOperator2(..), BackendOperatorNum(..), BackendOperatorOrd(..), BackendSyntax(..), Level(..), Pair(..))
import PureScript.Backend.Optimizer.Syntax as Syn
import PureScript.Backend.Optimizer.Semantics (NeutralExpr(..))
import Purust.DataLayout (ValueEnums)
import Purust.MapIntrinsics (KeyOrd, MapCall(..))
import Purust.MapIntrinsics as MapIntrinsics
import PureScript.Backend.Optimizer.CoreFn (ExprType(..), Ident(..), Literal(..), ModuleName(..), Prop(..), ProperName(..), Qualified(..))
import Data.String as String
import Data.Array as Array
import Data.Array.NonEmpty as NonEmptyArray
import Data.Newtype (unwrap)
import Data.Tuple (Tuple(..))
import Data.Set as Set
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe, isNothing)
import Purust.Analysis.RecordLayouts (copyLayoutsOf, resolveSpecializedRecordStruct)
import Purust.CodeGen.Types (ArrayIntrinsic(..), EmitExprFn, LinearLoopMapKind(..), LoopContext, PayloadGuess(..), ReuseContext)
import Purust.CodeGen.TypeRepr (arrayIntrinsicCall, boxUnbox, codegenExprTypeWithValueEnums, exprChildren, extractAllArgTypes, extractDirectAbsParams, extractFoldStep2, freeVariables, localVarName, recordStructName, sanitizeIdent, stripCodegenWrappers, unwrapType)
import Purust.CodeGen.Ir.Core (inferTypeExpr)
import Purust.CodeGen.Ir.KeyOrd (foldHashMapKeyRustType)
import Purust.CodeGen.Ir.Analysis (argLoopContext, mergePayload)
import Purust.CodeGen.Map.Analysis (inlineFoldStepFn)
import Purust.CodeGen.Array.TraverseEmit (emitArrayTraverseOrFoldM)

type MapValuesFoldSpec =
  { arr :: NeutralExpr
  , fn :: NeutralExpr
  , accParam :: String
  , elParam :: String
  , stepBody :: NeutralExpr
  , keyKind :: KeyOrd
  , keyRustTy :: String
  , mbScalarRec :: Maybe { structName :: String, fieldSet :: Set.Set String }
  }

matchMapValuesFold
  :: Map.Map String String
  -> String
  -> ReuseContext
  -> Map.Map String ExprType
  -> NeutralExpr
  -> Maybe MapValuesFoldSpec
matchMapValuesFold renames currentMod reuseContext aritiesMap mp =
  let
    foldSpecMb = case stripCodegenWrappers mp of
      NeutralExpr (App fFn fArgs) -> case arrayIntrinsicCall currentMod false fFn (NonEmptyArray.toArray fArgs) of
        Just (FoldArray r) | not r.isRight -> Just r
        _ -> Nothing
      NeutralExpr (UncurriedApp fFn fArgs) -> case arrayIntrinsicCall currentMod false fFn fArgs of
        Just (FoldArray r) | not r.isRight -> Just r
        _ -> Nothing
      _ -> Nothing
    isMapEmptyE e = case stripCodegenWrappers e of
      NeutralExpr (Var (Qualified mbM (Ident "empty"))) ->
        mbM == Just (ModuleName "Data.Map.Internal") || (isNothing mbM && currentMod == "Data_Map_Internal")
      NeutralExpr (CtorSaturated (Qualified mbM _) _ (ProperName "Map") (Ident "Leaf") []) ->
        mbM == Just (ModuleName "Data.Map.Internal") || (isNothing mbM && currentMod == "Data_Map_Internal")
      _ -> false
    hasMapAdt = Map.member "Data_Map_Internal_Node" aritiesMap
      && Map.member "Data_Tuple_Tuple" aritiesMap
      && Map.member "Data_Maybe_Just" aritiesMap
      && Map.member "Data_Ord_ordInt" aritiesMap
    matchMapCall e = case stripCodegenWrappers e of
      NeutralExpr (App cFn cAs) -> MapIntrinsics.matchMapIntrinsicCall currentMod reuseContext.localOrdKinds hasMapAdt true cFn (NonEmptyArray.toArray cAs)
      NeutralExpr (UncurriedApp cFn cAs) -> MapIntrinsics.matchMapIntrinsicCall currentMod reuseContext.localOrdKinds hasMapAdt true cFn cAs
      _ -> Nothing
    identOf mbId lvl = case mbId of
      Just (Ident s) -> sanitizeIdent s
      Nothing -> "lvl_" <> show (unwrap lvl)
    collectMutKinds accNm e = case matchMapCall e of
      Just (MapInsert ir) | localVarName ir.map == Just accNm -> Array.fromFoldable ir.keyKind
      Just (MapDelete dr) | localVarName dr.map == Just accNm -> Array.fromFoldable dr.keyKind
      _ -> Array.concatMap (collectMutKinds accNm) (exprChildren e)
    detectUniformKeyKind accNm body = case Array.nubEq (collectMutKinds accNm body) of
      [ k ] | Just rustTy <- foldHashMapKeyRustType k -> Just { keyKind: k, keyRustTy: rustTy }
      _ -> Nothing
    checkNonTail kKind accNm e@(NeutralExpr syn) =
      if not (Set.member accNm (freeVariables e)) then true
      else case matchMapCall e of
        Just (MapLookup lr) | lr.keyKind == Just kKind, localVarName lr.map == Just accNm ->
          not (Set.member accNm (freeVariables lr.key))
        Just (MapMember lr) | lr.keyKind == Just kKind, localVarName lr.map == Just accNm ->
          not (Set.member accNm (freeVariables lr.key))
        _ -> case syn of
          Typed _ inner -> checkNonTail kKind accNm inner
          Syn.TypeApp inner _ -> checkNonTail kKind accNm inner
          Abs _ _ -> false
          UncurriedAbs _ _ -> false
          UncurriedEffectAbs _ _ -> false
          LetRec _ _ _ -> false
          Local _ _ -> false
          Let mbId lvl v b ->
            checkNonTail kKind accNm v && (identOf mbId lvl == accNm || checkNonTail kKind accNm b)
          _ -> Array.all (checkNonTail kKind accNm) (exprChildren e)
    checkTail kKind accNm e@(NeutralExpr syn) = case stripCodegenWrappers e of
      NeutralExpr (Fail _) -> true
      NeutralExpr (Local _ _) -> localVarName e == Just accNm
      NeutralExpr (Branch pairs def) ->
        Array.all (\(Pair c b) -> checkNonTail kKind accNm c && checkTail kKind accNm b) (NonEmptyArray.toArray pairs)
          && checkTail kKind accNm def
      NeutralExpr (Let mbId lvl v b) ->
        checkNonTail kKind accNm v && (identOf mbId lvl /= accNm && checkTail kKind accNm b)
      stripped -> case matchMapCall stripped of
        Just (MapInsert ir) | ir.keyKind == Just kKind, localVarName ir.map == Just accNm ->
          checkNonTail kKind accNm ir.key && checkNonTail kKind accNm ir.val
        Just (MapDelete dr) | dr.keyKind == Just kKind, localVarName dr.map == Just accNm ->
          checkNonTail kKind accNm dr.key
        _ -> case syn of
          Typed _ inner -> checkTail kKind accNm inner
          Syn.TypeApp inner _ -> checkTail kKind accNm inner
          _ -> false
    collectInsertVals kKind accNm e = case matchMapCall e of
      Just (MapInsert ir) | ir.keyKind == Just kKind, localVarName ir.map == Just accNm ->
        [ ir.val ]
      _ -> Array.concatMap (collectInsertVals kKind accNm) (exprChildren e)
    inferScalarRec kKind accNm stepBody =
      let insVals = collectInsertVals kKind accNm stepBody
          recOf v = case stripCodegenWrappers v of
            NeutralExpr (Lit (LitRecord props)) | not (Array.null props) ->
              let ks = map (\(Prop k _) -> k) props
                  labels = Array.nub (Array.sortBy compare ks)
                  shapeKey = String.joinWith "," labels
                  baseSn = recordStructName renames ks
                  propTys = map (\(Prop k pv) -> Tuple k (unwrapType (inferTypeExpr currentMod aritiesMap Map.empty Map.empty pv))) props
                  sn = resolveSpecializedRecordStruct reuseContext.typedRecordLayouts baseSn propTys
              in if baseSn /= "Record_a" && Set.member shapeKey reuseContext.knownRecordShapes then
                   case Map.lookup sn (copyLayoutsOf reuseContext.typedRecordLayouts) of
                     Just fldMap | Array.all (\k -> Map.member k fldMap) ks ->
                       Just { structName: sn, fieldSet: Set.fromFoldable ks }
                     _ -> Nothing
                 else Nothing
            _ -> Nothing
      in case Array.head insVals >>= recOf of
        Just firstRec | Array.all (\v -> map _.structName (recOf v) == Just firstRec.structName) insVals ->
          Just firstRec
        _ -> Nothing
  in case foldSpecMb of
    Just r | hasMapAdt && isMapEmptyE r.init ->
      let stepMb = case inlineFoldStepFn currentMod reuseContext.localFoldStepFns r.fn of
            Just s -> Just s
            Nothing -> extractFoldStep2 r.fn
      in case stepMb of
        Just (Tuple params stepBody)
          | Just accP <- Array.index params 0
          , Just elP <- Array.index params 1
          , accSan <- sanitizeIdent accP
          , elSan <- sanitizeIdent elP
          , accSan /= "_" && accSan /= elSan
          , Just { keyKind, keyRustTy } <- detectUniformKeyKind accSan stepBody
          , checkTail keyKind accSan stepBody ->
              Just { arr: r.arr, fn: r.fn, accParam: accSan, elParam: elSan, stepBody, keyKind, keyRustTy, mbScalarRec: inferScalarRec keyKind accSan stepBody }
        _ -> Nothing
    _ -> Nothing

emitMapValuesBuild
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
  -> MapValuesFoldSpec
  -> String
emitMapValuesBuild emitExpr renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound alive pf =
  let
    argLoop = argLoopContext mbLoop
    baseCtx = reuseContext { targetArrayPush = Nothing, targetUnboxedRet = Nothing }
    boxToWithAlive targetTy curBound curAlive expr =
      let raw = emitExpr renames valueEnums currentMod allZeroArity baseCtx argLoop aritiesMap globalClassFields curBound curAlive false expr
      in boxUnbox renames valueEnums globalClassFields currentMod targetTy (inferTypeExpr currentMod aritiesMap globalClassFields curBound expr) raw
    fnArgTys = extractAllArgTypes (inferTypeExpr currentMod aritiesMap globalClassFields bound pf.fn)
    elTy = fromMaybe Any (Array.index fnArgTys 1)
    elRepr = codegenExprTypeWithValueEnums valueEnums currentMod false elTy
    stepBound = Map.insert pf.accParam Unit (if pf.elParam == "_" then bound else Map.insert pf.elParam elTy bound)
    outerFree = Set.delete pf.accParam (Set.delete pf.elParam (freeVariables pf.stepBody))
    arrCode = boxToWithAlive Any bound (Set.union alive outerFree) pf.arr
    stepAlive = Set.delete pf.accParam (Set.delete pf.elParam (Set.union alive outerFree))
    elCaptured ce =
      if not (Set.member pf.elParam (freeVariables ce)) then false
      else case stripCodegenWrappers ce of
        NeutralExpr (Abs _ _) -> true
        NeutralExpr (UncurriedAbs _ _) -> true
        NeutralExpr (UncurriedEffectAbs _ _) -> true
        NeutralExpr (LetRec _ _ _) -> true
        _ -> Array.any elCaptured (exprChildren ce)
    canBorrowEl = pf.elParam /= "_" && elRepr == "crate::UnknownType" && not (elCaptured pf.stepBody)
    scalarRecMap = case pf.mbScalarRec of
      Just sr -> Map.insert pf.accParam sr reuseContext.linearMapScalarRec
      Nothing -> Map.delete pf.accParam reuseContext.linearMapScalarRec
    stepReuse0 = reuseContext
      { linearLoopMaps = Map.insert pf.accParam { kind: LinearFoldHashMap pf.keyKind, varName: "__mv_hm" } reuseContext.linearLoopMaps
      , linearMapScalarRec = scalarRecMap
      , borrowedStrVars = Set.delete pf.accParam (Set.delete pf.elParam reuseContext.borrowedStrVars)
      , borrowedAdtVars = Set.delete pf.accParam (Set.delete pf.elParam reuseContext.borrowedAdtVars)
      , borrowedRcAdtVars = Set.delete pf.accParam (Set.delete pf.elParam reuseContext.borrowedRcAdtVars)
      , borrowedRefValVars = Set.delete pf.accParam (Set.delete pf.elParam reuseContext.borrowedRefValVars)
      , unboxedVars = Map.delete pf.accParam (Map.delete pf.elParam reuseContext.unboxedVars)
      , directRecPtrVars = Map.delete pf.accParam (Map.delete pf.elParam reuseContext.directRecPtrVars)
      , ownedDirectRecVars = Map.delete pf.accParam (Map.delete pf.elParam reuseContext.ownedDirectRecVars)
      }
    emitStep isBorrowed =
      let sr = if isBorrowed then stepReuse0 { borrowedRefValVars = Set.insert pf.elParam stepReuse0.borrowedRefValVars } else stepReuse0
      in emitExpr renames valueEnums currentMod allZeroArity sr Nothing aritiesMap globalClassFields stepBound stepAlive false pf.stepBody
    loopCode =
      if canBorrowEl then
        "    if let std::option::Option::Some(__fl_slice) = __fl_arr.boxed_array_slice_now() {\n" <>
        "        for __fl_el in __fl_slice.iter() {\n" <>
        "            let mut " <> pf.accParam <> ": () = ();\n" <>
        "            let " <> pf.elParam <> " = __fl_el;\n" <>
        "            let _ = " <> emitStep true <> ";\n" <>
        "        }\n" <>
        "    } else {\n" <>
        "        for __fl_el in __fl_arr.array_iter() {\n" <>
        "            let mut " <> pf.accParam <> ": () = ();\n" <>
        "            let mut " <> pf.elParam <> " = " <> boxUnbox renames valueEnums globalClassFields currentMod elTy Any "__fl_el" <> ";\n" <>
        "            let _ = " <> emitStep false <> ";\n" <>
        "        }\n" <>
        "    }\n"
      else
        "    for __fl_el in __fl_arr.array_iter() {\n" <>
        "        let mut " <> pf.accParam <> ": () = ();\n" <>
        (if pf.elParam == "_" then "" else "        let mut " <> pf.elParam <> " = " <> boxUnbox renames valueEnums globalClassFields currentMod elTy Any "__fl_el" <> ";\n") <>
        "        let _ = " <> emitStep false <> ";\n" <>
        "    }\n"
    valRustTy = case pf.mbScalarRec of
      Just sr -> sr.structName
      Nothing -> "crate::UnknownType"
  in "    let mut __mv_hm: std::collections::HashMap<" <> pf.keyRustTy <> ", " <> valRustTy <> ", purust_core::PurustFxBuildHasher> = std::collections::HashMap::with_capacity_and_hasher(64, Default::default());\n" <>
     "    let __fl_arr = " <> arrCode <> ";\n" <>
     loopCode

emitArrayUnfold ::
  EmitExprFn ->
  Map.Map String String ->
  ValueEnums ->
  String ->
  Set.Set String ->
  ReuseContext ->
  Maybe LoopContext ->
  Map.Map String ExprType ->
  Map.Map String (Array (Tuple String ExprType)) ->
  Map.Map String ExprType ->
  Set.Set String ->
  ExprType ->
  ArrayIntrinsic ->
  String
emitArrayUnfold emitExpr renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound alive appTy spec =
  let
    maybePrefix = if currentMod == "Data_Maybe" then "crate::" else "Purs_Data_Maybe::"
    tuplePrefix = if currentMod == "Data_Tuple" then "crate::" else "Purs_Data_Tuple::"
    maybeAdt = ADT "Maybe" [ "Data", "Maybe", "Maybe" ] []
    tupleAdt = ADT "Tuple" [ "Data", "Tuple", "Tuple" ] []
    argLoop = argLoopContext mbLoop
    baseCtx = reuseContext { targetArrayPush = Nothing, targetUnboxedRet = Nothing }
    boxToWithAlive targetTy curBound curAlive expr =
      let raw = emitExpr renames valueEnums currentMod allZeroArity baseCtx argLoop aritiesMap globalClassFields curBound curAlive false expr
      in boxUnbox renames valueEnums globalClassFields currentMod targetTy (inferTypeExpr currentMod aritiesMap globalClassFields curBound expr) raw
  in case spec of
    FromFoldableIdentityArray arr ->
      boxToWithAlive appTy bound alive arr

    FromFoldableMapValuesArray mp ->
      let mapPfx = if currentMod == "Data_Map_Internal" then "crate::" else "Purs_Data_Map_Internal::"
          mapTy = ADT "Map" [ "Data", "Map", "Internal", "Map" ] []
      in case matchMapValuesFold renames currentMod reuseContext aritiesMap mp of
        Just pf ->
          let buildCode = emitMapValuesBuild emitExpr renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound alive pf
              valRustTy = case pf.mbScalarRec of
                Just sr -> sr.structName
                Nothing -> "crate::UnknownType"
              wrapVal = case pf.mbScalarRec of
                Just sr -> "purust_core::" <> sr.structName <> "::into_value(__v)"
                Nothing -> "__v"
              fusedCode =
                "{\n" <>
                buildCode <>
                "    let mut __mv_es: std::vec::Vec<(" <> pf.keyRustTy <> ", " <> valRustTy <> ")> = __mv_hm.into_iter().collect();\n" <>
                "    __mv_es.sort_unstable_by(|__a, __b| __a.0.cmp(&__b.0));\n" <>
                "    let __mv_out: std::vec::Vec<crate::UnknownType> = __mv_es.into_iter().map(|(_, __v)| " <> wrapVal <> ").collect();\n" <>
                "    crate::mk_array(__mv_out)\n" <>
                "}"
          in boxUnbox renames valueEnums globalClassFields currentMod appTy Any fusedCode
        Nothing ->
          case localVarName mp of
            Just mNm | Set.member mNm reuseContext.borrowedAdtVars ->
              boxUnbox renames valueEnums globalClassFields currentMod appTy Any (mapPfx <> "__purust_map_values_to_array(" <> mNm <> ")")
            Just mNm | Set.member mNm reuseContext.borrowedRcAdtVars ->
              boxUnbox renames valueEnums globalClassFields currentMod appTy Any (mapPfx <> "__purust_map_values_to_array(" <> mNm <> ".as_ref())")
            _ ->
              let mCode = boxToWithAlive mapTy bound alive mp
              in boxUnbox renames valueEnums globalClassFields currentMod appTy Any ("{ let __mv_m = " <> mCode <> "; " <> mapPfx <> "__purust_map_values_to_array(__mv_m.as_ref()) }")

    UnfoldrArray { step, init } ->
      case extractDirectAbsParams 1 step of
        Just (Tuple params body) ->
          let argTys = extractAllArgTypes (inferTypeExpr currentMod aritiesMap globalClassFields bound step)
              sParam = fromMaybe "_" (Array.index params 0)
              sTy = fromMaybe Any (Array.index argTys 0)
              sTyStr = codegenExprTypeWithValueEnums valueEnums currentMod true sTy
              loopBound = if sParam /= "_" then Map.insert sParam sTy bound else bound
              outerFree = Set.delete sParam (freeVariables body)
              loopAlive = Set.delete sParam (Set.union alive outerFree)
              initCode = boxToWithAlive sTy bound (Set.union alive outerFree) init
              inferUnfoldEl curB expr = case stripCodegenWrappers expr of
                NeutralExpr (CtorSaturated _ _ (ProperName "Maybe") (Ident "Nothing") []) -> PayloadEmpty
                NeutralExpr (CtorSaturated _ _ (ProperName "Maybe") (Ident "Just") [ Tuple _ tup ]) ->
                  case stripCodegenWrappers tup of
                    NeutralExpr (CtorSaturated _ _ (ProperName "Tuple") (Ident "Tuple") [ Tuple _ el, Tuple _ _ ]) ->
                      PayloadType (unwrapType (inferTypeExpr currentMod aritiesMap globalClassFields curB el))
                    _ -> PayloadOpaque
                NeutralExpr (Branch bs def) ->
                  Array.foldl (\acc (Pair _ b) -> mergePayload acc (inferUnfoldEl curB b)) (inferUnfoldEl curB def) (NonEmptyArray.toArray bs)
                NeutralExpr (Let mbId lvl v b) ->
                  let nm = case mbId of
                        Just (Ident n) -> sanitizeIdent n
                        Nothing -> "lvl_" <> show (unwrap lvl)
                      vTy = inferTypeExpr currentMod aritiesMap globalClassFields curB v
                  in inferUnfoldEl (Map.insert nm vTy curB) b
                NeutralExpr (Fail _) -> PayloadEmpty
                _ -> PayloadOpaque
              outUnfoldPayload = inferUnfoldEl loopBound body
              outIsInt = case outUnfoldPayload of
                PayloadType Int -> true
                _ -> false
              outIsNum = case outUnfoldPayload of
                PayloadType Number -> true
                _ -> false
              outElemTy = if outIsInt then Int else if outIsNum then Number else Any
              outDecl = if outIsInt then "std::vec::Vec<i32>" else if outIsNum then "std::vec::Vec<f64>" else "std::vec::Vec<crate::UnknownType>"
              outWrap = if outIsInt then "crate::mk_int32_array(__uf_out)" else if outIsNum then "crate::mk_number_array(__uf_out)" else "crate::mk_array(__uf_out)"
              genStep curBound curAlive stepExpr = case stripCodegenWrappers stepExpr of
                NeutralExpr (CtorSaturated _ _ (ProperName "Maybe") (Ident "Nothing") []) -> "break;"
                NeutralExpr (CtorSaturated _ _ (ProperName "Maybe") (Ident "Just") [ Tuple _ tup ]) ->
                  case stripCodegenWrappers tup of
                    NeutralExpr (CtorSaturated _ _ (ProperName "Tuple") (Ident "Tuple") [ Tuple _ el, Tuple _ next ]) ->
                      let elCode = boxToWithAlive outElemTy curBound (Set.union curAlive (freeVariables next)) el
                          nextCode = boxToWithAlive sTy curBound curAlive next
                          pushVal = if outIsInt then "__uf_el as i32" else "__uf_el"
                      in "{ let __uf_el = " <> elCode <> "; __uf_out.push(" <> pushVal <> "); __uf_state = " <> nextCode <> "; continue; }"
                    _ ->
                      let tCode = boxToWithAlive tupleAdt curBound curAlive tup
                          aUnboxed = boxUnbox renames valueEnums globalClassFields currentMod outElemTy Any "__uf_a.clone()"
                          pushVal = if outIsInt then "(" <> aUnboxed <> ") as i32" else aUnboxed
                      in "{ let __uf_t: std::rc::Rc<" <> tuplePrefix <> "Tuple> = " <> tCode <> "; let " <> tuplePrefix <> "Tuple::Tuple(__uf_a, __uf_b) = __uf_t.as_ref(); __uf_out.push(" <> pushVal <> "); __uf_state = " <> boxUnbox renames valueEnums globalClassFields currentMod sTy Any "__uf_b.clone()" <> "; continue; }"
                NeutralExpr (Branch bs def) ->
                  let bsArr = NonEmptyArray.toArray bs
                      parts = Array.mapWithIndex (\i (Pair c b) ->
                        let rest = Array.drop (i + 1) bsArr
                            vRest = Array.foldl (\acc (Pair rc rb) -> Set.union acc (Set.union (freeVariables rc) (freeVariables rb))) (freeVariables def) rest
                            cCode = boxToWithAlive Boolean curBound (Set.union curAlive (Set.union (freeVariables b) vRest)) c
                        in "if " <> cCode <> " { " <> genStep curBound curAlive b <> " }"
                      ) bsArr
                  in String.joinWith " else " parts <> " else { " <> genStep curBound curAlive def <> " }"
                NeutralExpr (Let mbId lvl v b) ->
                  let nm = case mbId of
                        Just (Ident n) -> sanitizeIdent n
                        Nothing -> "lvl_" <> show (unwrap lvl)
                      bVars = freeVariables b
                      vCode = emitExpr renames valueEnums currentMod allZeroArity reuseContext Nothing aritiesMap globalClassFields curBound (Set.union curAlive bVars) false v
                      vTy = inferTypeExpr currentMod aritiesMap globalClassFields curBound v
                      dead = if Set.member nm bVars then "" else "drop(" <> nm <> "); "
                  in "{ let mut " <> nm <> " = " <> vCode <> "; " <> dead <> genStep (Map.insert nm vTy curBound) curAlive b <> " }"
                NeutralExpr (Fail _) -> "unimplemented!()"
                _ ->
                  let mCode = boxToWithAlive maybeAdt curBound curAlive stepExpr
                      aUnboxed = boxUnbox renames valueEnums globalClassFields currentMod outElemTy Any "__uf_a.clone()"
                      pushVal = if outIsInt then "(" <> aUnboxed <> ") as i32" else aUnboxed
                  in "{ let __uf_m: std::rc::Rc<" <> maybePrefix <> "Maybe> = " <> mCode <> "; match __uf_m.as_ref() { " <> maybePrefix <> "Maybe::Nothing => break, " <> maybePrefix <> "Maybe::Just(__uf_j) => { let __uf_t = __uf_j.unwrap_class_shared::<" <> tuplePrefix <> "Tuple>(); let " <> tuplePrefix <> "Tuple::Tuple(__uf_a, __uf_b) = __uf_t.as_ref(); __uf_out.push(" <> pushVal <> "); __uf_state = " <> boxUnbox renames valueEnums globalClassFields currentMod sTy Any "__uf_b.clone()" <> "; continue; } } }"
              bindState = if sParam /= "_" then "        let mut " <> sParam <> ": " <> sTyStr <> " = __uf_state;\n" else "        drop(__uf_state);\n"
              stepCode = genStep loopBound loopAlive body
              fallbackLoop initExpr =
                "{\n    let mut __uf_state: " <> sTyStr <> " = " <> initExpr <> ";\n    let mut __uf_out: " <> outDecl <> " = std::vec::Vec::new();\n    loop {\n" <> bindState <> "        " <> stepCode <> "\n    }\n    " <> outWrap <> "\n}"
              countedRangeCode =
                if unwrapType sTy /= Int || sParam == "_" then Nothing
                else
                  let isNothingE e = case stripCodegenWrappers e of
                        NeutralExpr (CtorSaturated _ _ (ProperName "Maybe") (Ident "Nothing") []) -> true
                        _ -> false
                      matchJustTup e = case stripCodegenWrappers e of
                        NeutralExpr (CtorSaturated _ _ (ProperName "Maybe") (Ident "Just") [ Tuple _ t ]) ->
                          case stripCodegenWrappers t of
                            NeutralExpr (CtorSaturated _ _ (ProperName "Tuple") (Ident "Tuple") [ Tuple _ el, Tuple _ nxt ]) ->
                              Just { el, nxt }
                            _ -> Nothing
                        _ -> Nothing
                      extractPosStep nxt = case stripCodegenWrappers nxt of
                        NeutralExpr (PrimOp (Op2 (OpIntNum OpAdd) a b)) -> case stripCodegenWrappers a, stripCodegenWrappers b of
                          _, NeutralExpr (Lit (LitInt k)) | localVarName a == Just sParam && k > 0 && k <= 1000000 -> Just k
                          NeutralExpr (Lit (LitInt k)), _ | localVarName b == Just sParam && k > 0 && k <= 1000000 -> Just k
                          _, _ -> Nothing
                        _ -> Nothing
                      extractUpper stopOnTrue cond = case stripCodegenWrappers cond of
                        NeutralExpr (PrimOp (Op2 (OpIntOrd op) a b))
                          | localVarName a == Just sParam && not (Set.member sParam (freeVariables b)) ->
                              case stopOnTrue, op of
                                true, OpGt -> Just { hi: b, inclusive: true }
                                true, OpGte -> Just { hi: b, inclusive: false }
                                false, OpLte -> Just { hi: b, inclusive: true }
                                false, OpLt -> Just { hi: b, inclusive: false }
                                _, _ -> Nothing
                          | localVarName b == Just sParam && not (Set.member sParam (freeVariables a)) ->
                              case stopOnTrue, op of
                                true, OpLt -> Just { hi: a, inclusive: true }
                                true, OpLte -> Just { hi: a, inclusive: false }
                                false, OpGte -> Just { hi: a, inclusive: true }
                                false, OpGt -> Just { hi: a, inclusive: false }
                                _, _ -> Nothing
                        _ -> Nothing
                  in case stripCodegenWrappers body of
                    NeutralExpr (Branch bs def)
                      | [ Pair cond arm ] <- NonEmptyArray.toArray bs ->
                          let matched =
                                if isNothingE arm then do
                                  jt <- matchJustTup def
                                  st <- extractPosStep jt.nxt
                                  ub <- extractUpper true cond
                                  pure { el: jt.el, step: st, hi: ub.hi, inclusive: ub.inclusive }
                                else if isNothingE def then do
                                  jt <- matchJustTup arm
                                  st <- extractPosStep jt.nxt
                                  ub <- extractUpper false cond
                                  pure { el: jt.el, step: st, hi: ub.hi, inclusive: ub.inclusive }
                                else Nothing
                          in case matched of
                            Just r ->
                              let hiCode = boxToWithAlive Int bound (Set.union alive outerFree) r.hi
                                  elCode = boxToWithAlive outElemTy loopBound loopAlive r.el
                                  cmpStr = if r.inclusive then "__uf_lo <= __uf_hi" else "__uf_lo < __uf_hi"
                                  diffStr = if r.inclusive then "(__uf_hi as i128) - (__uf_lo as i128)" else "(__uf_hi as i128) - 1 - (__uf_lo as i128)"
                                  stepStr = show r.step
                                  valExpr = if r.step == 1 then "__uf_lo + (__uf_k as i64)" else "__uf_lo + (__uf_k as i64) * " <> stepStr <> "_i64"
                              in Just $
                                "{\n    let __uf_lo: i64 = " <> initCode <> ";\n" <>
                                "    let __uf_hi: i64 = " <> hiCode <> ";\n" <>
                                "    if __uf_lo >= (i32::MIN as i64) && __uf_hi <= (i32::MAX as i64) - " <> stepStr <> "_i64 {\n" <>
                                "        let __uf_n: usize = if " <> cmpStr <> " { ((" <> diffStr <> ") / " <> stepStr <> "_i128 + 1) as usize } else { 0 };\n" <>
                                "        let __uf_out: " <> outDecl <> " = (0..__uf_n).map(|__uf_k| {\n" <>
                                "            let mut " <> sParam <> ": i64 = " <> valExpr <> ";\n" <>
                                "            " <> (if outIsInt then "(" <> elCode <> ") as i32" else elCode) <> "\n" <>
                                "        }).collect();\n" <>
                                "        " <> outWrap <> "\n" <>
                                "    } else " <> fallbackLoop "__uf_lo" <> "\n}"
                            Nothing -> Nothing
                    _ -> Nothing
              code = fromMaybe (fallbackLoop initCode) countedRangeCode
          in boxUnbox renames valueEnums globalClassFields currentMod appTy Any code
        Nothing -> "unimplemented!()"

    FoldWithIndexArrayPartial { isRight, fn: fExpr, init } ->
      let
        fnArgTys = extractAllArgTypes (inferTypeExpr currentMod aritiesMap globalClassFields bound fExpr)
        accIdx = if isRight then 2 else 1
        accTy = fromMaybe Any (Array.index fnArgTys accIdx)
        accTyStr = codegenExprTypeWithValueEnums valueEnums currentMod true accTy
        arrLocal = NeutralExpr (Local (Just (Ident "__purust_pf_arr")) (Level (-1)))
        freeSet = Set.union (freeVariables fExpr) (freeVariables init)
        capVars = Array.filter (\v -> not (Map.member v aritiesMap) && not (Set.member v allZeroArity)) (Array.fromFoldable freeSet)
        innerBound = Map.insert "__purust_pf_arr" Any bound
        innerAlive = Set.fromFoldable capVars
        innerReuse = reuseContext
          { hoistedCtorFields = Map.empty
          , borrowedRefValVars = Set.empty
          , borrowedRcAdtVars = Set.empty
          , borrowedFuncVars = Set.empty
          , borrowedPursStrVars = Set.empty
          , borrowedStrVars = Set.empty
          , directRecPtrVars = Map.empty
          , ownedDirectRecVars = Map.empty
          , lazySelfVars = Map.empty
          }
        innerCode = emitArrayTraverseOrFoldM emitExpr renames valueEnums currentMod allZeroArity innerReuse argLoop aritiesMap globalClassFields innerBound innerAlive accTy
          (FoldWithIndexArray { isRight, fn: fExpr, init, arr: arrLocal })
        fnCode =
          if Array.null capVars then
            "purust_core::Func1::Static(|mut __purust_pf_arr: crate::UnknownType| -> " <> accTyStr <> " {\n    " <> innerCode <> "\n} as fn(crate::UnknownType) -> " <> accTyStr <> ")"
          else
            let mustOwn v =
                  Set.member v alive
                    || Set.member v reuseContext.borrowedRefValVars
                    || Set.member v reuseContext.borrowedRcAdtVars
                    || Set.member v reuseContext.borrowedFuncVars
                    || Set.member v reuseContext.borrowedPursStrVars
                    || Set.member v reuseContext.borrowedStrVars
                    || Map.member v reuseContext.directRecPtrVars
                toCloneOutside = Array.filter mustOwn capVars
                ownExpr v =
                  let sv = sanitizeIdent v
                  in case Map.lookup v reuseContext.directRecPtrVars of
                       Just dr -> "purust_core::" <> dr.structName <> "::into_value((*(" <> dr.ptrVar <> ")).clone())"
                       Nothing ->
                         if Set.member v reuseContext.borrowedRefValVars || Set.member v reuseContext.borrowedFuncVars || Set.member v reuseContext.borrowedPursStrVars then "(*" <> sv <> ").clone()"
                         else if Set.member v reuseContext.borrowedRcAdtVars then "std::rc::Rc::clone(" <> sv <> ")"
                         else if Set.member v reuseContext.borrowedStrVars then "purust_core::PursString::from_str_slice(" <> sv <> ")"
                         else sv <> ".clone()"
                outClones = String.joinWith "" (map (\v -> "    let mut " <> sanitizeIdent v <> " = " <> ownExpr v <> ";\n") toCloneOutside)
                inClones = String.joinWith "" (map (\v -> "    let mut " <> sanitizeIdent v <> " = " <> sanitizeIdent v <> ".clone();\n") capVars)
            in "{\n" <> outClones <> "    purust_core::Func1::Shared(std::rc::Rc::new(move |mut __purust_pf_arr: crate::UnknownType| -> " <> accTyStr <> " {\n" <> inClones <> "    " <> innerCode <> "\n}))\n}"
      in boxUnbox renames valueEnums globalClassFields currentMod appTy (Func [ Any ] accTy) fnCode

    _ -> "unimplemented!()"
