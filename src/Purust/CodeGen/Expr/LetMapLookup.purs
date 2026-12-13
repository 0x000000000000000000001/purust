-- | Fused Map.lookup let-branch recognition and emission (borrowed/linear/flat/alter paths).
module Purust.CodeGen.Expr.LetMapLookup
  ( isMapLookupExpr
  , isMapFindMinMaxExpr
  , matchFusedMapLookup
  , tryEmitFusedMapLookup
  ) where

import Prelude
import Control.Alternative (guard)
import Data.Array as Array
import Data.Array.NonEmpty as NonEmptyArray
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe, isJust, isNothing, maybe)
import Data.Set as Set
import Data.String as String
import Data.String.Pattern (Pattern(..), Replacement(..))
import Data.Tuple (Tuple(..))
import PureScript.Backend.Optimizer.CoreFn (ExprType(..), Ident(..), Literal(..), ModuleName(..), ProperName(..), Qualified(..))
import PureScript.Backend.Optimizer.CoreFn as CoreFn
import PureScript.Backend.Optimizer.Semantics (NeutralExpr(..))
import PureScript.Backend.Optimizer.Syntax (BackendAccessor(..), BackendOperator(..), BackendOperator1(..), BackendSyntax(..), Pair(..))
import PureScript.Backend.Optimizer.Syntax as Syn
import Purust.Analysis.RecordLayouts (lookupRecordFieldKind)
import Purust.CodeGen.Array.Analysis (executesInEffectBlockWith)
import Purust.CodeGen.Expr.LetMapAlter (MapLookupInfo, tryEmitFusedInPlaceMapUpdate)
import Purust.CodeGen.Ir.Analysis (argLoopContext, continuesLoop, evalEffectCode, extractFusedPeekBranch, extractFusedPeekLet, extractTupleCtorArgs)
import Purust.CodeGen.Ir.Core (alwaysDiverges, emitStackTupleKeyPart, inferTypeExpr, keyOrdTupleRefCmpBody, shadowReuseVars)
import Purust.CodeGen.Loop.Analysis (onlyBorrowedRefPropUses)
import Purust.CodeGen.ReuseContextOps (arenaEnumForVar, firstLazy, firstLazyOr, isArenaLocalVar, isArenaRcInVar)
import Purust.CodeGen.TypeRepr (boxUnbox, closedRecordStruct, codegenExprTypeWithValueEnums, exprChildren, exprMentionsVar, extractAllArgTypes, fieldBase, freeVariables, isEffectNode, localIdentOf, localVarName, recordFieldIdent, sanitizeIdent, stripCodegenWrappers, unwrapType)
import Purust.CodeGen.Types (ExprCtx, FlatMapKind(..), LinearLoopMapKind(..), LoopContext, UnboxedRetKind(..))
import Purust.MapIntrinsics (KeyOrd(..), MapCall(..))
import Purust.MapIntrinsics as MapIntrinsics
import Purust.Utf16 (rustStrLiteral)

isMapLookupExpr :: ExprCtx -> NeutralExpr -> Boolean
isMapLookupExpr { currentMod, reuseContext, aritiesMap } v =
  let hasMapAdt = Map.member "Data_Map_Internal_Node" aritiesMap
        && Map.member "Data_Tuple_Tuple" aritiesMap
        && Map.member "Data_Maybe_Just" aritiesMap
        && Map.member "Data_Ord_ordInt" aritiesMap
  in case stripCodegenWrappers v of
    NeutralExpr (App lFn lArgs) ->
      case MapIntrinsics.matchMapIntrinsicCall currentMod reuseContext.localOrdKinds hasMapAdt true lFn (NonEmptyArray.toArray lArgs) of
        Just (MapLookup _) -> true
        _ -> false
    NeutralExpr (UncurriedApp lFn lArgs) ->
      case MapIntrinsics.matchMapIntrinsicCall currentMod reuseContext.localOrdKinds hasMapAdt true lFn lArgs of
        Just (MapLookup _) -> true
        _ -> false
    _ -> false

isMapFindMinMaxExpr :: ExprCtx -> NeutralExpr -> Boolean
isMapFindMinMaxExpr { currentMod, reuseContext, aritiesMap } v =
  let hasMapAdt = Map.member "Data_Map_Internal_Node" aritiesMap
        && Map.member "Data_Maybe_Just" aritiesMap
  in case stripCodegenWrappers v of
    NeutralExpr (App lFn lArgs) ->
      case MapIntrinsics.matchMapIntrinsicCall currentMod reuseContext.localOrdKinds hasMapAdt true lFn (NonEmptyArray.toArray lArgs) of
        Just (MapFindMin _) -> true
        Just (MapFindMax _) -> true
        _ -> false
    NeutralExpr (UncurriedApp lFn lArgs) ->
      case MapIntrinsics.matchMapIntrinsicCall currentMod reuseContext.localOrdKinds hasMapAdt true lFn lArgs of
        Just (MapFindMin _) -> true
        Just (MapFindMax _) -> true
        _ -> false
    _ -> false

matchFusedMapLookup :: ExprCtx -> String -> NeutralExpr -> NeutralExpr -> Maybe MapLookupInfo
matchFusedMapLookup { currentMod, reuseContext, aritiesMap } name val body =
  let hasMapAdt = Map.member "Data_Map_Internal_Node" aritiesMap
        && Map.member "Data_Tuple_Tuple" aritiesMap
        && Map.member "Data_Maybe_Just" aritiesMap
        && Map.member "Data_Ord_ordInt" aritiesMap
      lookupCall = case stripCodegenWrappers val of
        NeutralExpr (App lFn lArgs) ->
          MapIntrinsics.matchMapIntrinsicCall currentMod reuseContext.localOrdKinds hasMapAdt true lFn (NonEmptyArray.toArray lArgs)
        NeutralExpr (UncurriedApp lFn lArgs) ->
          MapIntrinsics.matchMapIntrinsicCall currentMod reuseContext.localOrdKinds hasMapAdt true lFn lArgs
        _ -> Nothing
  in case lookupCall of
    Just (MapLookup { ord, keyKind, key, map: mp }) ->
      let fieldVar = "__purust_mlookup_" <> name
      in case extractFusedPeekBranch name fieldVar body of
        Just br -> Just { ord, keyKind, key, mp, fieldVar, justArm: br.justArm, nothingArm: br.nothingArm, continuation: Nothing }
        Nothing -> case extractFusedPeekLet name fieldVar body of
          Just pl | not (isEffectNode pl.justVal) && not (isEffectNode pl.nothingVal) ->
            Just { ord, keyKind, key, mp, fieldVar, justArm: pl.justVal, nothingArm: pl.nothingVal, continuation: Just { letName: pl.letName, rest: pl.rest } }
          _ -> Nothing
    _ -> Nothing

tryEmitFusedMapLookup
  :: ExprCtx -> String -> Map.Map String ExprType -> Maybe LoopContext -> NeutralExpr -> NeutralExpr -> Maybe String
tryEmitFusedMapLookup ctx name newBound newMbLoop val body =
  if isJust ctx.reuseContext.targetArrayPush then Nothing
  else map (emitFusedMapLookup ctx newBound newMbLoop val body) (matchFusedMapLookup ctx name val body)

emitFusedMapLookup
  :: ExprCtx -> Map.Map String ExprType -> Maybe LoopContext -> NeutralExpr -> NeutralExpr -> MapLookupInfo -> String
emitFusedMapLookup ctx@{ emitExpr, renames, valueEnums, currentMod, allZeroArity, reuseContext, boxCtx, mbLoop, aritiesMap, globalClassFields, bound, alive, inEffectBlock } newBound newMbLoop val body info =
  let
    mapPrefix = if currentMod == "Data_Map_Internal" then "crate::" else "Purs_Data_Map_Internal::"
    tupleRust = if currentMod == "Data_Tuple" then "crate::Tuple" else "Purs_Data_Tuple::Tuple"
    mapTy = ADT "Map" [ "Data", "Map", "Internal", "Map" ] []
    ordTy = ADT "Ord" [ "Data", "Ord", "Ord" ] []
    tupleTy = ADT "Tuple" [ "Data", "Tuple", "Tuple" ] []
    mapRustRepr = codegenExprTypeWithValueEnums valueEnums currentMod false mapTy
    contVars = maybe Set.empty (freeVariables <<< _.rest) info.continuation
    branchVars = Set.union contVars (Set.union (freeVariables info.justArm) (freeVariables info.nothingArm))
    aliveAfterLookup = Set.union alive branchVars
    branchAlive = Set.union alive contVars
    emitBoxed expectedTy argAlive e =
      let actualTy = inferTypeExpr currentMod aritiesMap globalClassFields bound e
          isScalarExpected = expectedTy == Int || expectedTy == Number || expectedTy == Boolean || expectedTy == Char
          useTyped = isScalarExpected && unwrapType actualTy == Any
          effExpr = if useTyped then NeutralExpr (Typed expectedTy e) else e
          raw = emitExpr renames valueEnums currentMod allZeroArity boxCtx (argLoopContext mbLoop) aritiesMap globalClassFields bound argAlive false effExpr
      in boxUnbox renames valueEnums globalClassFields currentMod expectedTy (if useTyped then expectedTy else actualTy) raw
    emitBorrowedMap argAlive e = case stripCodegenWrappers e of
      NeutralExpr (Local (Just (Ident n)) _) ->
        let nSan = sanitizeIdent n
            localRepr = codegenExprTypeWithValueEnums valueEnums currentMod false (fromMaybe Any (Map.lookup nSan bound))
        in if Set.member nSan reuseContext.borrowedAdtVars then Tuple "" nSan
           else if localRepr == mapRustRepr then Tuple "" (nSan <> ".as_ref()")
           else if localRepr == "crate::UnknownType" then Tuple "" (nSan <> ".unwrap_class::<" <> mapPrefix <> "Map>()")
           else Tuple ("let __mk_m = " <> emitBoxed mapTy argAlive e <> "; ") "__mk_m.as_ref()"
      NeutralExpr (Accessor recBase (GetProp k))
        | Just bNm <- localVarName recBase
        , Just rs <- Map.lookup bNm reuseContext.unboxedRecStateVars
        , Just f <- Array.find (\x -> x.prop == k) rs.fields
        , fRepr <- codegenExprTypeWithValueEnums valueEnums currentMod true f.ty
        , fRepr == mapRustRepr || fRepr == "crate::UnknownType" ->
            if fRepr == mapRustRepr then Tuple "" (f.varName <> ".as_ref()")
            else Tuple "" (f.varName <> ".unwrap_class::<" <> mapPrefix <> "Map>()")
      NeutralExpr (Accessor recBase (GetProp k))
        | Just bNm <- localVarName recBase
        , Just dr <- Map.lookup bNm reuseContext.directRecPtrVars
        , Set.member k dr.fieldSet
        , isNothing (lookupRecordFieldKind reuseContext.typedRecordLayouts dr.structName k) ->
            Tuple "" (dr.ptrVar <> "." <> recordFieldIdent renames k <> ".as_ref().unwrap().unwrap_class::<" <> mapPrefix <> "Map>()")
      NeutralExpr (Accessor recBase (GetProp k))
        | Just bNm <- localVarName recBase
        , not (Map.member bNm reuseContext.unboxedVars)
        , not (Map.member bNm reuseContext.unboxedRecStateVars)
        , not (Map.member bNm reuseContext.directRecPtrVars)
        , Just bTy <- Map.lookup bNm bound
        , codegenExprTypeWithValueEnums valueEnums currentMod false bTy == "crate::UnknownType"
        , Just rec <- closedRecordStruct reuseContext.typedRecordLayouts renames reuseContext.knownRecordShapes bTy
        , Set.member k rec.fieldSet ->
            let refE = if Set.member bNm reuseContext.borrowedRefValVars then bNm else "&(" <> bNm <> ")"
            in Tuple ("let __mk_m_cow: std::borrow::Cow<'_, crate::UnknownType> = match " <> refE <> " { purust_core::Value::" <> rec.structName <> "(ref __rr) => std::borrow::Cow::Borrowed(__rr." <> recordFieldIdent renames k <> ".as_ref().unwrap()), __rb => std::borrow::Cow::Owned(__rb.get_" <> fieldBase renames k <> "()) }; ") ("__mk_m_cow.unwrap_class::<" <> mapPrefix <> "Map>()")
      _ -> Tuple ("let __mk_m = " <> emitBoxed mapTy argAlive e <> "; ") "__mk_m.as_ref()"
    emitBorrowedStr argAlive e =
      let actualTy = inferTypeExpr currentMod aritiesMap globalClassFields bound e
          fallbackStr =
            if unwrapType actualTy == String then Tuple ("let __mk_ks = " <> emitBoxed String argAlive e <> "; ") "__mk_ks.as_str()"
            else Tuple ("let __mk_ks = " <> emitBoxed Any argAlive e <> "; ") "__mk_ks.unwrap_string_ref()"
      in case stripCodegenWrappers e of
        NeutralExpr (Lit (LitString s)) -> Tuple "" (rustStrLiteral s)
        NeutralExpr (Local (Just (Ident n)) _) ->
          let nSan = sanitizeIdent n
              localTy = fromMaybe Any (Map.lookup nSan bound)
          in if Set.member nSan reuseContext.borrowedStrVars then Tuple "" nSan
             else if unwrapType localTy == String then Tuple "" (nSan <> ".as_str()")
             else if codegenExprTypeWithValueEnums valueEnums currentMod false localTy == "crate::UnknownType" then Tuple "" (nSan <> ".unwrap_string_ref()")
             else Tuple ("let __mk_ks = " <> emitBoxed String argAlive e <> "; ") "__mk_ks.as_str()"
        NeutralExpr (Accessor base (GetCtorField (Qualified mbMod _) _ (ProperName _) (Ident ctorName) _ fieldIdx))
          | Just bNm <- localVarName base
          , Just tv <- Map.lookup bNm reuseContext.borrowedTupleVars
          , modName <- case mbMod of
              Just (ModuleName mn) -> String.replaceAll (Pattern ".") (Replacement "_") mn
              Nothing -> currentMod
          , modName == "Data_Tuple" && sanitizeIdent ctorName == "Tuple" && (fieldIdx == 0 || fieldIdx == 1) ->
              Tuple "" (if fieldIdx == 0 && tv.kIsStr then tv.kVar else "(" <> (if fieldIdx == 0 then tv.kVar else tv.vVar) <> ").unwrap_string_ref()")
        NeutralExpr (Accessor base (GetCtorField (Qualified mbMod _) _ (ProperName tyNameStr) (Ident ctorName) _ fieldIdx))
          | Just bNm <- localVarName base
          , not (Map.member bNm reuseContext.unboxedVars)
          , Just bTy <- Map.lookup bNm bound ->
              let modName = case mbMod of
                    Just (ModuleName mn) -> String.replaceAll (Pattern ".") (Replacement "_") mn
                    Nothing -> currentMod
                  baseEnumName = if modName == currentMod then "crate::" <> sanitizeIdent tyNameStr else "Purs_" <> modName <> "::" <> sanitizeIdent tyNameStr
                  enumName = arenaEnumForVar reuseContext.activeArena bNm baseEnumName
                  cName = sanitizeIdent ctorName
                  fieldTy = case Map.lookup (modName <> "_" <> cName) aritiesMap of
                    Just cTy -> fromMaybe Any (Array.index (extractAllArgTypes cTy) fieldIdx)
                    Nothing -> Any
                  fieldRepr = codegenExprTypeWithValueEnums valueEnums currentMod false fieldTy
                  bRepr = codegenExprTypeWithValueEnums valueEnums currentMod false bTy
                  isRc = bRepr == ("std::rc::Rc<" <> baseEnumName <> ">")
                  isBorrowed = Set.member bNm reuseContext.borrowedAdtVars || isArenaLocalVar reuseContext.activeArena bNm || isArenaRcInVar reuseContext.activeArena bNm
                  isBorrowedRc = Set.member bNm reuseContext.borrowedRcAdtVars
                  fExpr = if fieldRepr == "String" then "&**__f"
                          else if fieldRepr == "crate::UnknownType" || fieldRepr == "purust_core::Value" then "__f.unwrap_string_ref()"
                          else ""
              in if fExpr /= "" && (isRc || isBorrowed || isBorrowedRc) then
                   let matchArgs = String.joinWith ", " (map (\idx -> if idx == fieldIdx then "ref __f" else "_") (Array.range 0 fieldIdx)) <> ", .."
                       baseRef = if isBorrowed then bNm else "(" <> bNm <> ").as_ref()"
                   in Tuple "" ("{ match " <> baseRef <> " { " <> enumName <> "::" <> cName <> "(" <> matchArgs <> ") => " <> fExpr <> ", _ => unreachable!() } }")
                 else fallbackStr
        _ -> fallbackStr
    afterKeyAlive = Set.union aliveAfterLookup (freeVariables info.mp)
    kc = case info.keyKind of
      Just OrdInt ->
        { bind: "let __mk_k: i64 = " <> emitBoxed Int afterKeyAlive info.key <> "; ", cmpExpr: "|__k: &i64, __mk: &crate::UnknownType| __k.cmp(&__mk.unwrap_int())", keyRef: "&__mk_k" }
      Just OrdString ->
        let Tuple kBind kRef = emitBorrowedStr afterKeyAlive info.key
        in { bind: kBind, cmpExpr: "|__k: &str, __mk: &crate::UnknownType| __k.cmp(__mk.unwrap_string_ref())", keyRef: kRef }
      Just OrdNumber ->
        { bind: "let __mk_k: f64 = " <> emitBoxed Number afterKeyAlive info.key <> "; ", cmpExpr: "|__k: &f64, __mk: &crate::UnknownType| { let __y = __mk.unwrap_number(); if *__k < __y { std::cmp::Ordering::Less } else if *__k == __y { std::cmp::Ordering::Equal } else { std::cmp::Ordering::Greater } }", keyRef: "&__mk_k" }
      Just OrdTupleIntStr ->
        let cmpS = "|__k: &" <> tupleRust <> ", __mk: &crate::UnknownType| { let " <> tupleRust <> "::Tuple(ref __a0, ref __a1) = *__k; let " <> tupleRust <> "::Tuple(ref __b0, ref __b1) = *__mk.unwrap_class::<" <> tupleRust <> ">(); __a0.unwrap_int().cmp(&__b0.unwrap_int()).then_with(|| __a1.unwrap_string_ref().cmp(__b1.unwrap_string_ref())) }"
        in case localVarName info.key of
          Just nm | Set.member nm reuseContext.borrowedAdtVars -> { bind: "", cmpExpr: cmpS, keyRef: nm }
          _ -> { bind: "let __mk_kt = " <> emitBoxed tupleTy afterKeyAlive info.key <> "; ", cmpExpr: cmpS, keyRef: "__mk_kt.as_ref()" }
      Just (OrdTuple ka kb) -> case extractTupleCtorArgs currentMod info.key of
        Just (Tuple e0 e1) ->
          let part0 = emitStackTupleKeyPart tupleRust emitBoxed ka "__mk_k0" "__k.0" "__b0" (Set.union afterKeyAlive (freeVariables e1)) e0
              part1 = emitStackTupleKeyPart tupleRust emitBoxed kb "__mk_k1" "__k.1" "__b1" afterKeyAlive e1
              cmpS = "|__k: &(" <> part0.tyStr <> ", " <> part1.tyStr <> "), __mk: &crate::UnknownType| { let " <> tupleRust <> "::Tuple(ref __b0, ref __b1) = *__mk.unwrap_class::<" <> tupleRust <> ">(); (" <> part0.cmpExpr <> ").then_with(|| " <> part1.cmpExpr <> ") }"
          in { bind: part0.bind <> part1.bind <> "let __mk_kt = (__mk_k0, __mk_k1); ", cmpExpr: cmpS, keyRef: "&__mk_kt" }
        Nothing -> case ka, kb, localVarName info.key >>= \nm -> map (Tuple nm) (Map.lookup nm reuseContext.unboxedVars) of
          OrdInt, OrdInt, Just (Tuple nm (UnboxedTuple Int Int)) ->
            { bind: "", cmpExpr: "|__k: &(i64, i64), __mk: &crate::UnknownType| { let " <> tupleRust <> "::Tuple(ref __b0, ref __b1) = *__mk.unwrap_class::<" <> tupleRust <> ">(); __k.0.cmp(&__b0.unwrap_int()).then_with(|| __k.1.cmp(&__b1.unwrap_int())) }", keyRef: "&" <> nm }
          _, _, _ ->
            let cmpS = "|__k: &" <> tupleRust <> ", __mk: &crate::UnknownType| " <> keyOrdTupleRefCmpBody tupleRust ka kb "__k" "__mk"
            in case localVarName info.key of
              Just nm | Set.member nm reuseContext.borrowedAdtVars -> { bind: "", cmpExpr: cmpS, keyRef: nm }
              _ -> { bind: "let __mk_kt = " <> emitBoxed tupleTy afterKeyAlive info.key <> "; ", cmpExpr: cmpS, keyRef: "__mk_kt.as_ref()" }
      Nothing ->
        let ordCode = emitBoxed ordTy (Set.union afterKeyAlive (freeVariables info.key)) info.ord
            kCode = emitBoxed Any afterKeyAlive info.key
        in { bind: "let __mk_ord = " <> ordCode <> "; let __mk_cmp = " <> mapPrefix <> "__purust_map_ord_cmp(&__mk_ord); let __mk_k = " <> kCode <> "; ", cmpExpr: "__mk_cmp", keyRef: "&__mk_k" }
    scopedLookupHit = case info.keyKind, reuseContext.activeScopedEnv of
      Just OrdString, Just ase | localVarName info.mp == Just ase.envParam -> Just ase
      _, _ -> Nothing
    linearLookupVar = case info.keyKind, localVarName info.mp >>= \nm -> Map.lookup nm reuseContext.linearLoopMaps of
      Just OrdInt, Just lm | lm.kind == LinearIntMap || lm.kind == LinearIntFlagMap || lm.kind == LinearRoDenseIntMap ->
        Just { varName: lm.varName, isFlagMap: lm.kind == LinearIntFlagMap }
      _, _ -> Nothing
    pairKeyExpr = case extractTupleCtorArgs currentMod info.key of
      Just _ -> "__mk_kt"
      Nothing -> case localVarName info.key >>= \nm -> Map.lookup nm reuseContext.unboxedVars of
        Just (UnboxedTuple Int Int) -> fromMaybe "__mk_kt" (localVarName info.key)
        _ -> "{ let " <> tupleRust <> "::Tuple(ref __p0, ref __p1) = *" <> kc.keyRef <> "; (__p0.unwrap_int(), __p1.unwrap_int()) }"
    lookupExprCode = case scopedLookupHit, linearLookupVar of
      Just ase, _ ->
        if ase.valIsInt then "let __purust_mlookup_opt = " <> ase.seVar <> ".get_str(" <> kc.keyRef <> ");\n"
        else "let __purust_mlookup_opt = " <> ase.seVar <> ".get_str_cow(" <> kc.keyRef <> ").map(|__v| __v.into_owned());\n"
      Nothing, Just lv | not lv.isFlagMap -> "let __purust_mlookup_opt = " <> lv.varName <> ".get(&__mk_k).cloned();\n"
      _, _ -> case info.keyKind, localVarName info.mp >>= \nm -> Map.lookup nm reuseContext.linearLoopMaps of
        Just OrdString, Just lm | lm.kind == LinearStringMap ->
          "let __purust_mlookup_opt = " <> lm.varName <> ".get(" <> kc.keyRef <> ").cloned();\n"
        Just OrdString, Just lm | lm.kind == LinearStringIntMap ->
          "let __purust_mlookup_opt = " <> lm.varName <> ".get(" <> kc.keyRef <> ").copied();\n"
        Just OrdString, Just lm | lm.kind == LinearRoStrHashMap ->
          "let __purust_mlookup_opt = " <> lm.varName <> ".get_cow(" <> kc.keyRef <> ").map(|__v| __v.into_owned());\n"
        Just OrdTupleIntStr, Just lm | lm.kind == LinearTupleIntStrMap ->
          "let " <> tupleRust <> "::Tuple(ref __lk0, ref __lk1) = *" <> kc.keyRef <> "; let __purust_mlookup_opt = " <> lm.varName <> ".get(&(__lk0.unwrap_int(), " <> mapPrefix <> "__PurustFlatStrKey::from_str(__lk1.unwrap_string_ref()))).map(|__e| __e.1.clone());\n"
        Just OrdTupleIntStr, Just lm | lm.kind == LinearTupleIntStrMapFlat ->
          "let " <> tupleRust <> "::Tuple(ref __lk0, ref __lk1) = *" <> kc.keyRef <> "; let __purust_mlookup_opt = " <> lm.varName <> ".get(&(__lk0.unwrap_int(), " <> mapPrefix <> "__PurustFlatStrKey::from_str(__lk1.unwrap_string_ref()))).cloned();\n"
        Just OrdTupleIntStr, Just lm | lm.kind == LinearTupleIntStrMapBorrowedInt ->
          "let " <> tupleRust <> "::Tuple(ref __lk0, ref __lk1) = *" <> kc.keyRef <> "; let __purust_mlookup_opt = " <> lm.varName <> ".get(&(__lk0.unwrap_int(), __lk1.unwrap_string_ref())).copied();\n"
        Just (OrdTuple OrdInt OrdInt), Just lm | lm.kind == LinearPairIntHashMap ->
          case localVarName info.mp >>= \nm -> Map.lookup nm reuseContext.linearMapScalarRec of
            Just sRec -> "let __purust_mlookup_opt = " <> lm.varName <> ".get(&" <> pairKeyExpr <> ").map(|__e| purust_core::" <> sRec.structName <> "::into_value(*__e));\n"
            Nothing -> "let __purust_mlookup_opt = " <> lm.varName <> ".get(&" <> pairKeyExpr <> ").cloned();\n"
        _, _ -> case info.keyKind, localVarName info.mp >>= \nm -> map (Tuple nm) (Map.lookup nm reuseContext.flatMapVars) of
          Just OrdInt, Just (Tuple fmNm FlatIntHashMap) -> "let __purust_mlookup_opt = " <> fmNm <> ".get(&__mk_k).cloned();\n"
          Just OrdString, Just (Tuple fmNm FlatStrHashMap) -> "let __purust_mlookup_opt = " <> fmNm <> ".get(" <> kc.keyRef <> ").cloned();\n"
          Just OrdString, Just (Tuple fmNm FlatStrBorrowedHashMap) -> "let __purust_mlookup_opt = " <> fmNm <> ".get(" <> kc.keyRef <> ").cloned();\n"
          Just OrdString, Just (Tuple fmNm FlatStrIntBorrowedHashMap) -> "let __purust_mlookup_opt = " <> fmNm <> ".get(" <> kc.keyRef <> ").copied();\n"
          Just OrdTupleIntStr, Just (Tuple fmNm FlatTupleHashMap) ->
            "let " <> tupleRust <> "::Tuple(ref __lk0, ref __lk1) = *" <> kc.keyRef <> "; let __purust_mlookup_opt = " <> fmNm <> ".get(&(__lk0.unwrap_int(), " <> mapPrefix <> "__PurustFlatStrKey::from_str(__lk1.unwrap_string_ref()))).cloned();\n"
          Just OrdTupleIntStr, Just (Tuple fmNm FlatTupleBorrowedIntHashMap) ->
            "let " <> tupleRust <> "::Tuple(ref __lk0, ref __lk1) = *" <> kc.keyRef <> "; let __purust_mlookup_opt = " <> fmNm <> ".get(&(__lk0.unwrap_int(), __lk1.unwrap_string_ref())).copied();\n"
          _, Just (Tuple fmNm FlatSortedMap) ->
            "let __purust_mlookup_opt = " <> mapPrefix <> "__purust_mapvec_lookup_ref_by(" <> kc.cmpExpr <> ", " <> kc.keyRef <> ", " <> fmNm <> ".as_slice()).cloned();\n"
          _, _ ->
            let Tuple mBind mRef = emitBorrowedMap aliveAfterLookup info.mp
            in case info.keyKind of
              Just OrdInt -> mBind <> "let __purust_mlookup_opt = " <> mapPrefix <> "__purust_map_lookup_int_ref(__mk_k, " <> mRef <> ").cloned();\n"
              Just (OrdTuple OrdInt OrdInt) -> mBind <> "let __purust_mlookup_opt = " <> mapPrefix <> "__purust_map_lookup_pair_ref(" <> pairKeyExpr <> ", " <> mRef <> ").map(|__v| __v.into_owned());\n"
              Just OrdString -> mBind <> "let __purust_mlookup_opt = " <> mapPrefix <> "__purust_map_lookup_str_cow(" <> kc.keyRef <> ", " <> mRef <> ").map(|__v| __v.into_owned());\n"
              _ -> mBind <> "let __purust_mlookup_opt = " <> mapPrefix <> "__purust_map_lookup_cow_by(" <> kc.cmpExpr <> ", " <> kc.keyRef <> ", " <> mRef <> ").map(|__v| __v.into_owned());\n"
    lookupValIsInt = maybe false _.valIsInt scopedLookupHit || case info.keyKind, localVarName info.mp >>= \nm -> Map.lookup nm reuseContext.linearLoopMaps of
      Just OrdTupleIntStr, Just lm | lm.kind == LinearTupleIntStrMapBorrowedInt -> true
      Just OrdString, Just lm | lm.kind == LinearStringIntMap -> true
      _, _ -> case info.keyKind, localVarName info.mp >>= \nm -> Map.lookup nm reuseContext.flatMapVars of
        Just OrdString, Just FlatStrIntBorrowedHashMap -> true
        Just OrdTupleIntStr, Just FlatTupleBorrowedIntHashMap -> true
        _, _ -> false
    stripForAll (ForAll _ inner) = stripForAll inner
    stripForAll t = t
    extractMaybePayloadTy ty = case stripForAll ty of
      ADT "Maybe" _ [ el ] -> Just el
      CoreFn.TypeApp f [ el ] -> case unwrapType f of
        ADT "Maybe" _ _ -> Just el
        _ -> Nothing
      _ -> Nothing
    extractMapValPayloadTy ty = case stripForAll ty of
      ADT "Map" _ [ _, el ] -> Just el
      CoreFn.TypeApp f [ _, el ] -> case unwrapType f of
        ADT "Map" _ _ -> Just el
        _ -> Nothing
      CoreFn.TypeApp f [ el ] -> case stripForAll f of
        CoreFn.TypeApp g _ -> case unwrapType g of
          ADT "Map" _ _ -> Just el
          _ -> Nothing
        ADT "Map" _ _ -> Just el
        _ -> Nothing
      _ -> Nothing
    extractLookupValTypeApp e = case e of
      NeutralExpr (Typed _ inner) -> extractLookupValTypeApp inner
      NeutralExpr (Syn.TypeApp inner _) -> extractLookupValTypeApp inner
      NeutralExpr (App fn _) -> peelTypeApps fn
      NeutralExpr (UncurriedApp fn _) -> peelTypeApps fn
      _ -> Nothing
      where
      peelTypeApps x = case collect [] x of
        [ _, vTy ] -> Just vTy
        _ -> Nothing
      collect acc (NeutralExpr (Typed _ inner)) = collect acc inner
      collect acc (NeutralExpr (Syn.TypeApp inner tyArg)) = collect (Array.cons tyArg acc) inner
      collect acc _ = acc
    extractRecordPropTy mp = case stripCodegenWrappers mp of
      NeutralExpr (Accessor b (GetProp f)) -> case unwrapType (inferTypeExpr currentMod aritiesMap globalClassFields bound b) of
        Record (Row fs _) -> map (\(Tuple _ t) -> t) (Array.find (\(Tuple k _) -> k == f) fs)
        _ -> Nothing
      _ -> Nothing
    nonAny t = if unwrapType t /= Any then Just t else Nothing
    lookupPayloadTy = firstLazy
      [ \_ -> extractMaybePayloadTy (inferTypeExpr currentMod aritiesMap globalClassFields bound val) >>= nonAny
      , \_ -> extractLookupValTypeApp val >>= nonAny
      , \_ -> extractMapValPayloadTy (inferTypeExpr currentMod aritiesMap globalClassFields bound info.mp) >>= nonAny
      , \_ -> extractRecordPropTy info.mp >>= extractMapValPayloadTy >>= nonAny
      ]
    lookupClosedRecTy = lookupPayloadTy >>= \t -> if isJust (closedRecordStruct reuseContext.typedRecordLayouts renames reuseContext.knownRecordShapes t) then Just t else Nothing
    justBound = Map.insert info.fieldVar (if lookupValIsInt then Int else fromMaybe Any lookupClosedRecTy) bound
    justReuse = case lookupPayloadTy of
      Just pTy | not lookupValIsInt && isNothing lookupClosedRecTy ->
        reuseContext { knownValPayloadTys = Map.insert info.fieldVar pTy reuseContext.knownValPayloadTys }
      _ -> reuseContext
    isSimpleValTy t = case unwrapType t of
      Int -> true
      Number -> true
      Boolean -> true
      Char -> true
      String -> true
      _ -> false
    bodyTy = case info.continuation of
      Nothing -> inferTypeExpr currentMod aritiesMap globalClassFields newBound body
      Just _ ->
        let jTy = inferTypeExpr currentMod aritiesMap globalClassFields justBound info.justArm
            nTy = inferTypeExpr currentMod aritiesMap globalClassFields bound info.nothingArm
        in if codegenExprTypeWithValueEnums valueEnums currentMod true jTy == codegenExprTypeWithValueEnums valueEnums currentMod true nTy then jTy
           else if unwrapType jTy == Any && isSimpleValTy nTy then nTy
           else if unwrapType nTy == Any && isSimpleValTy jTy then jTy
           else Any
    armMbLoop = case info.continuation of
      Just _ -> argLoopContext newMbLoop
      Nothing -> newMbLoop
    armInEff = case info.continuation of
      Just _ -> false
      Nothing -> inEffectBlock
    genArmWith armReuse armBound armExpr =
      if continuesLoop currentMod armMbLoop armExpr || alwaysDiverges armExpr || (isNothing info.continuation && isJust armReuse.targetUnboxedRet) then
        emitExpr renames valueEnums currentMod allZeroArity armReuse armMbLoop aritiesMap globalClassFields armBound branchAlive armInEff armExpr
      else if armInEff then
        if executesInEffectBlockWith armReuse currentMod armExpr then
          emitExpr renames valueEnums currentMod allZeroArity armReuse armMbLoop aritiesMap globalClassFields armBound branchAlive true armExpr
        else
          let raw = emitExpr renames valueEnums currentMod allZeroArity armReuse armMbLoop aritiesMap globalClassFields armBound branchAlive false armExpr
          in evalEffectCode (boxUnbox renames valueEnums globalClassFields currentMod Any (inferTypeExpr currentMod aritiesMap globalClassFields armBound armExpr) raw)
      else
        let curReuse = if isJust info.continuation then boxCtx else armReuse
            actualTy = inferTypeExpr currentMod aritiesMap globalClassFields armBound armExpr
            actStr = codegenExprTypeWithValueEnums valueEnums currentMod false actualTy
            directBorrowedScalar = case localVarName armExpr of
              Just vNm | Set.member vNm curReuse.borrowedRefValVars && (actStr == "crate::UnknownType" || actStr == "purust_core::Value") ->
                case unwrapType bodyTy of
                  Int -> Just ("(" <> vNm <> ").unwrap_int()")
                  Number -> Just ("(" <> vNm <> ").unwrap_number()")
                  Boolean -> Just ("(" <> vNm <> ").unwrap_bool()")
                  Char -> Just ("(" <> vNm <> ").unwrap_char()")
                  _ -> Nothing
              _ -> Nothing
        in case directBorrowedScalar of
          Just c -> c
          Nothing ->
            let raw = emitExpr renames valueEnums currentMod allZeroArity curReuse armMbLoop aritiesMap globalClassFields armBound branchAlive false armExpr
            in boxUnbox renames valueEnums globalClassFields currentMod bodyTy actualTy raw
    genArm = genArmWith reuseContext
    nothingCode = genArm bound info.nothingArm
    tryBorrowedGuard _ = do
      guard (isNothing info.continuation)
      lv <- linearLookupVar
      case stripCodegenWrappers info.justArm of
        NeutralExpr (Branch bs elseArm) | [ Pair guardCond thenArm ] <- NonEmptyArray.toArray bs ->
          let isBorrowedOnly vName = go
                where
                go e@(NeutralExpr syn') = case syn' of
                  Typed _ inner -> go inner
                  Syn.TypeApp inner _ -> go inner
                  PrimOp (Op1 (OpIsTag _) a) | localVarName a == Just vName -> true
                  Accessor a (GetCtorField _ _ _ _ _ _) | localVarName a == Just vName -> true
                  Accessor a (GetProp _) | localVarName a == Just vName -> true
                  Local mbId' lvl' -> localIdentOf mbId' lvl' /= vName
                  Abs _ _ -> not (exprMentionsVar vName e)
                  UncurriedAbs _ _ -> not (exprMentionsVar vName e)
                  UncurriedEffectAbs _ _ -> not (exprMentionsVar vName e)
                  LetRec _ _ _ -> not (exprMentionsVar vName e)
                  _ -> Array.all go (exprChildren e)
              mpFree = freeVariables info.mp
          in if not (Set.member info.fieldVar (freeVariables elseArm)) && Set.isEmpty (Set.intersection mpFree (freeVariables guardCond)) && isBorrowedOnly info.fieldVar guardCond
             then Just (emitBorrowedGuard lv guardCond thenArm elseArm)
             else Nothing
        _ -> Nothing
    emitBorrowedGuard lv guardCond thenArm elseArm =
      if lv.isFlagMap then
        let flagVar = "__fl_b_" <> info.fieldVar
            sndVar = "__fl_s_" <> info.fieldVar
            flagReuse = justReuse { borrowedFlagTupleVars = Map.insert info.fieldVar { flagVar, sndVar } justReuse.borrowedFlagTupleVars }
            isFstOfField e = case stripCodegenWrappers e of
              NeutralExpr (Accessor base (GetCtorField (Qualified mbM _) _ _ (Ident cn) _ 0))
                | localVarName base == Just info.fieldVar
                , (mbM == Just (ModuleName "Data.Tuple") || (isNothing mbM && currentMod == "Data_Tuple"))
                , sanitizeIdent cn == "Tuple" -> true
              _ -> false
            mbExpectedFlag = case stripCodegenWrappers guardCond of
              NeutralExpr (PrimOp (Op1 OpBooleanNot inner)) | isFstOfField inner -> Just false
              other | isFstOfField other -> Just true
              _ -> Nothing
        in case mbExpectedFlag of
          Just expected ->
            let expLit = if expected then "true" else "false"
            in "{\n    " <> kc.bind <>
               "    match " <> lv.varName <> ".get_snd_if_flag(&__mk_k, " <> expLit <> ") {\n" <>
               "        std::option::Option::Some(std::result::Result::Ok(" <> sndVar <> ")) => {\n" <>
               "            let " <> flagVar <> ": bool = " <> expLit <> ";\n" <>
               "            " <> genArmWith flagReuse justBound thenArm <> "\n        }\n" <>
               "        std::option::Option::Some(std::result::Result::Err(())) => {\n            " <> genArm bound elseArm <> "\n        }\n" <>
               "        std::option::Option::None => {\n            " <> nothingCode <> "\n        }\n    }\n}"
          Nothing ->
            let guardAlive = Set.insert info.fieldVar (Set.union alive (Set.union (freeVariables thenArm) (freeVariables elseArm)))
                guardRaw = emitExpr renames valueEnums currentMod allZeroArity (flagReuse { targetUnboxedRet = Nothing, targetUnboxedEffScalar = Nothing, deadCellCandidates = Map.empty, targetArrayPush = Nothing }) (argLoopContext newMbLoop) aritiesMap globalClassFields justBound guardAlive false guardCond
                guardCode = boxUnbox renames valueEnums globalClassFields currentMod Boolean (inferTypeExpr currentMod aritiesMap globalClassFields justBound guardCond) guardRaw
            in "{\n    " <> kc.bind <>
               "    if let std::option::Option::Some((" <> flagVar <> ", " <> sndVar <> ")) = " <> lv.varName <> ".get(&__mk_k) {\n" <>
               "        if " <> guardCode <> " {\n            " <> genArmWith flagReuse justBound thenArm <> "\n        } else {\n            " <> genArm bound elseArm <> "\n        }\n" <>
               "    } else {\n        " <> nothingCode <> "\n    }\n}"
      else
        let guardAlive = Set.insert info.fieldVar (Set.union alive (Set.union (freeVariables thenArm) (freeVariables elseArm)))
            guardRaw = emitExpr renames valueEnums currentMod allZeroArity (justReuse { targetUnboxedRet = Nothing, targetUnboxedEffScalar = Nothing, deadCellCandidates = Map.empty, targetArrayPush = Nothing }) (argLoopContext newMbLoop) aritiesMap globalClassFields justBound guardAlive false guardCond
            guardCode = boxUnbox renames valueEnums globalClassFields currentMod Boolean (inferTypeExpr currentMod aritiesMap globalClassFields justBound guardCond) guardRaw
            cloneNeeded = Set.member info.fieldVar (freeVariables thenArm)
            thenDowncastMb = do
              guard cloneNeeded
              let findEnumTag e = case stripCodegenWrappers e of
                    NeutralExpr (Accessor b (GetCtorField (Qualified mbM _) _ (ProperName tStr) _ _ _))
                      | localVarName b == Just info.fieldVar ->
                          let mN = maybe currentMod (\(ModuleName mn) -> String.replaceAll (Pattern ".") (Replacement "_") mn) mbM
                          in Just (if mN == currentMod then "crate::" <> sanitizeIdent tStr else "Purs_" <> mN <> "::" <> sanitizeIdent tStr)
                    _ -> Array.findMap findEnumTag (exprChildren e)
              enumNm <- findEnumTag thenArm
              let refVar = "__dc_" <> info.fieldVar
              pure { innerAdt: enumNm, refVar, ownedVar: "__dc_own_" <> info.fieldVar }
            cloneStmt = if cloneNeeded then "let mut " <> info.fieldVar <> " = " <> info.fieldVar <> ".clone();\n            " else ""
            thenDowncastStmt = case thenDowncastMb of
              Just dc -> "let " <> dc.refVar <> ": &" <> dc.innerAdt <> " = (" <> info.fieldVar <> ").unwrap_class::<" <> dc.innerAdt <> ">();\n            "
              Nothing -> ""
            thenReuse = case thenDowncastMb of
              Just dc -> justReuse { downcastAdtVars = Map.insert info.fieldVar { innerAdt: dc.innerAdt, refVar: dc.refVar } justReuse.downcastAdtVars }
              Nothing -> justReuse
        in "{\n    " <> kc.bind <>
           "    let __purust_mlookup_ref = " <> lv.varName <> ".get(&__mk_k);\n" <>
           "    if let std::option::Option::Some(" <> info.fieldVar <> ") = __purust_mlookup_ref {\n" <>
           "        if " <> guardCode <> " {\n            " <> cloneStmt <> thenDowncastStmt <> genArmWith thenReuse justBound thenArm <> "\n        } else {\n            " <> genArm bound elseArm <> "\n        }\n" <>
           "    } else {\n        " <> nothingCode <> "\n    }\n}"
    tryFlagOrBorrowedLookup _ = case linearLookupVar, info.continuation of
      Just lv, Nothing | lv.isFlagMap ->
        let flagVar = "__fl_b_" <> info.fieldVar
            sndVar = "__fl_s_" <> info.fieldVar
            flagReuse = justReuse { borrowedFlagTupleVars = Map.insert info.fieldVar { flagVar, sndVar } justReuse.borrowedFlagTupleVars }
        in Just ("{\n    " <> kc.bind <>
           "    if let std::option::Option::Some((" <> flagVar <> ", " <> sndVar <> ")) = " <> lv.varName <> ".get(&__mk_k) {\n" <>
           "        " <> genArmWith flagReuse justBound info.justArm <> "\n    } else {\n        " <> nothingCode <> "\n    }\n}")
      _, _ ->
        let noClosureCapture targetVar = go
              where
              go e@(NeutralExpr syn') = case syn' of
                Abs _ _ -> not (Set.member targetVar (freeVariables e))
                UncurriedAbs _ _ -> not (Set.member targetVar (freeVariables e))
                UncurriedEffectAbs _ _ -> not (Set.member targetVar (freeVariables e))
                EffectDefer _ -> not (Set.member targetVar (freeVariables e))
                LetRec _ _ _ -> not (Set.member targetVar (freeVariables e))
                Let lId lLvl lVal lBody -> go lVal && (localIdentOf lId lLvl == targetVar || go lBody)
                _ -> Array.all go (exprChildren e)
            roBorrowLookup =
              if isJust info.continuation || lookupValIsInt || not (onlyBorrowedRefPropUses info.fieldVar info.justArm) then Nothing
              else if isJust scopedLookupHit then
                case scopedLookupHit of
                  Just ase | not (Set.member ase.envParam (freeVariables info.justArm)) ->
                    Just (Tuple true (ase.seVar <> ".get_str_cow(" <> kc.keyRef <> ")"))
                  _ -> Nothing
              else case info.keyKind, localVarName info.mp >>= \nm -> Map.lookup nm reuseContext.linearLoopMaps of
                Just OrdInt, Just lm | lm.kind == LinearRoDenseIntMap -> Just (Tuple false (lm.varName <> ".get(&__mk_k)"))
                Just OrdString, Just lm | lm.kind == LinearRoStrHashMap -> Just (Tuple true (lm.varName <> ".get_cow(" <> kc.keyRef <> ")"))
                _, _ -> case info.keyKind, localVarName info.mp >>= \nm -> map (Tuple nm) (Map.lookup nm reuseContext.flatMapVars) of
                  Just OrdInt, Just (Tuple fmNm FlatIntHashMap) -> Just (Tuple false (fmNm <> ".get(&__mk_k)"))
                  Just OrdString, Just (Tuple fmNm FlatStrHashMap) -> Just (Tuple false (fmNm <> ".get(" <> kc.keyRef <> ")"))
                  Just OrdString, Just (Tuple fmNm FlatStrBorrowedHashMap) -> Just (Tuple false (fmNm <> ".get(" <> kc.keyRef <> ")"))
                  _, _ -> Nothing
            rcMapBorrowLookup =
              if isJust roBorrowLookup || isJust scopedLookupHit || isJust info.continuation || lookupValIsInt || isJust linearLookupVar then Nothing
              else case localVarName info.mp of
                Just mpNm
                  | isNothing (Map.lookup mpNm reuseContext.linearLoopMaps)
                  , isNothing (Map.lookup mpNm reuseContext.flatMapVars)
                  , not (Set.member mpNm (freeVariables info.justArm))
                  , not (continuesLoop currentMod armMbLoop info.justArm && maybe false (\l -> Array.elem mpNm (map sanitizeIdent l.params)) armMbLoop)
                  , noClosureCapture info.fieldVar info.justArm ->
                      let Tuple mBind mRef = emitBorrowedMap aliveAfterLookup info.mp
                      in if mBind /= "" then Nothing
                         else case info.keyKind of
                           Just OrdString -> Just (Tuple true (mapPrefix <> "__purust_map_lookup_str_cow(" <> kc.keyRef <> ", " <> mRef <> ")"))
                           Just OrdInt -> Just (Tuple false (mapPrefix <> "__purust_map_lookup_int_ref(__mk_k, " <> mRef <> ")"))
                           _ -> Nothing
                _ -> Nothing
        in map (\(Tuple isCow getExpr) ->
          let bReuse = justReuse { borrowedRefValVars = Set.insert info.fieldVar justReuse.borrowedRefValVars }
              bindHead = if isCow then "if let std::option::Option::Some(__purust_b_cow) = " <> getExpr <> " {\n        let " <> info.fieldVar <> ": &crate::UnknownType = __purust_b_cow.as_ref();\n        " else "if let std::option::Option::Some(" <> info.fieldVar <> ") = " <> getExpr <> " {\n        "
          in "{\n    " <> kc.bind <>
             "    " <> bindHead <> genArmWith bReuse justBound info.justArm <> "\n    } else {\n        " <> nothingCode <> "\n    }\n}"
        ) (firstLazy [ \_ -> roBorrowLookup, \_ -> rcMapBorrowLookup ])
    emitStandardLookup _ =
      let justCode = genArmWith justReuse justBound info.justArm
          ifExpr = "if let std::option::Option::Some(mut " <> info.fieldVar <> ") = __purust_mlookup_opt {\n        " <> justCode <> "\n    } else {\n        " <> nothingCode <> "\n    }"
      in case info.continuation of
        Nothing -> "{\n    let __purust_mlookup_opt = { " <> kc.bind <> lookupExprCode <> "    __purust_mlookup_opt };\n    " <> ifExpr <> "\n}"
        Just c ->
          let contBound = Map.insert c.letName bodyTy bound
              contDead = if Set.member c.letName contVars then "" else "    drop(" <> c.letName <> ");\n"
              contMbLoop = case newMbLoop of
                Just l | l.name == c.letName -> Nothing
                _ -> newMbLoop
              contReuse = shadowReuseVars [ c.letName ] reuseContext
              contTyStr = codegenExprTypeWithValueEnums valueEnums currentMod true bodyTy
              contCode = emitExpr renames valueEnums currentMod allZeroArity contReuse contMbLoop aritiesMap globalClassFields contBound alive inEffectBlock c.rest
          in "{\n    let __purust_mlookup_opt = { " <> kc.bind <> lookupExprCode <> "    __purust_mlookup_opt };\n    let mut " <> c.letName <> ": " <> contTyStr <> " = " <> ifExpr <> ";\n" <> contDead <> "    " <> contCode <> "\n}"
    alterEnv = { ctx, info, mapPrefix, tupleRust, mapTy, tupleTy, bodyTy, justBound, hasLinearLookup: isJust linearLookupVar, lookupValIsInt, lookupClosedRecTy, lookupPayloadTy, nothingCode, emitBoxed, emitBorrowedStr }
  in firstLazyOr
    [ \_ -> tryEmitFusedInPlaceMapUpdate alterEnv
    , tryBorrowedGuard
    , tryFlagOrBorrowedLookup
    ] emitStandardLookup
