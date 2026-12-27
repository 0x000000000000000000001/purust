-- | Single-traversal in-place Map update fusion (Pattern A, B-Urec, B, B2) for fused Map.lookup lets.
module Purust.CodeGen.Expr.LetMapAlter
  ( MapLookupInfo
  , MapAlterEnv
  , tryEmitFusedInPlaceMapUpdate
  ) where

import Prelude
import Control.Alternative (guard)
import Data.Array as Array
import Data.Array.NonEmpty as NonEmptyArray
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe, isJust, isNothing)
import Data.Set as Set
import Data.String as String
import Data.String.Pattern (Pattern(..))
import Data.Tuple (Tuple(..))
import PureScript.Backend.Optimizer.CoreFn (ExprType(..), Prop(..))
import PureScript.Backend.Optimizer.Semantics (NeutralExpr(..))
import PureScript.Backend.Optimizer.Syntax (BackendAccessor(..), BackendSyntax(..), Pair(..))
import PureScript.Backend.Optimizer.Syntax as Syn
import Purust.Analysis.RecordLayouts (RecordRefFieldKind(..), fieldKindBoxExpr, fieldKindExprType, fieldKindStoreExpr, lookupRecordFieldKind, lookupRecordRefFieldKind, refFieldStoreFromValue)
import Purust.CodeGen.Ir.Analysis (extractTupleCtorArgs)
import Purust.CodeGen.Ir.Core (allDirectRecPropsValid, eqPureKeyExpr, inferTypeExpr, keyOrdTupleRefCmpBody)
import Purust.CodeGen.Ir.KeyOrd (foldHashMapKeyExprs)
import Purust.CodeGen.Loop.Analysis (onlyBorrowedRefPropUses)
import Purust.CodeGen.Ir.Simplify (rewriteDeadRecordBaseAccesses)
import Purust.CodeGen.ReuseContextOps (firstLazy)
import Purust.CodeGen.TypeRepr (boxUnbox, closedRecordStruct, codegenExprTypeWithValueEnums, exprChildren, exprMentionsVar, fieldBase, freeVariables, localIdentOf, localVarName, onlyReadsOtherRecordFields, recordFieldIdent, sharedAdtUnboxInner, stripCodegenWrappers)
import Purust.CodeGen.Types (ExprCtx, LinearLoopMapKind(..), UnboxedRetKind(..))
import Purust.MapIntrinsics (KeyOrd(..), MapCall(..))
import Purust.MapIntrinsics as MapIntrinsics
import Purust.Opt.UnboxedRecState (tryEmitUrecMapAlterInPlace)

type MapLookupInfo =
  { ord :: NeutralExpr
  , keyKind :: Maybe KeyOrd
  , key :: NeutralExpr
  , mp :: NeutralExpr
  , fieldVar :: String
  , justArm :: NeutralExpr
  , nothingArm :: NeutralExpr
  , continuation :: Maybe { letName :: String, rest :: NeutralExpr }
  }

type MapAlterEnv =
  { ctx :: ExprCtx
  , info :: MapLookupInfo
  , mapPrefix :: String
  , tupleRust :: String
  , mapTy :: ExprType
  , tupleTy :: ExprType
  , bodyTy :: ExprType
  , justBound :: Map.Map String ExprType
  , hasLinearLookup :: Boolean
  , lookupValIsInt :: Boolean
  , lookupClosedRecTy :: Maybe ExprType
  , lookupPayloadTy :: Maybe ExprType
  , nothingCode :: String
  , emitBoxed :: ExprType -> Set.Set String -> NeutralExpr -> String
  , emitBorrowedStr :: Set.Set String -> NeutralExpr -> Tuple String String
  }

tryEmitFusedInPlaceMapUpdate :: MapAlterEnv -> Maybe String
tryEmitFusedInPlaceMapUpdate env@{ ctx: { emitExpr, renames, valueEnums, currentMod, allZeroArity, reuseContext, boxCtx, aritiesMap, globalClassFields, bound, alive, inEffectBlock, expr }, info, mapPrefix, tupleRust, mapTy, tupleTy, bodyTy, justBound, hasLinearLookup, lookupValIsInt, lookupClosedRecTy, lookupPayloadTy, nothingCode, emitBoxed, emitBorrowedStr } =
  let
    hasMapAdt = Map.member "Data_Map_Internal_Node" aritiesMap
      && Map.member "Data_Tuple_Tuple" aritiesMap
      && Map.member "Data_Maybe_Just" aritiesMap
      && Map.member "Data_Ord_ordInt" aritiesMap
    matchInsExpr e = case stripCodegenWrappers e of
      NeutralExpr (App f as) -> case MapIntrinsics.matchMapIntrinsicCall currentMod reuseContext.localOrdKinds hasMapAdt true f (NonEmptyArray.toArray as) of
        Just (MapInsert r) -> Just r
        _ -> Nothing
      NeutralExpr (UncurriedApp f as) -> case MapIntrinsics.matchMapIntrinsicCall currentMod reuseContext.localOrdKinds hasMapAdt true f as of
        Just (MapInsert r) -> Just r
        _ -> Nothing
      _ -> Nothing
    canBorrowKey = case info.keyKind of
      Just OrdInt -> true
      Just OrdString -> true
      Just OrdNumber -> true
      Just (OrdTuple _ _) -> true
      Nothing -> false
    emitKeySetup argAlive = case info.keyKind of
      Just OrdInt ->
        let kCode = emitBoxed Int argAlive info.key
        in { bind: "let __mk_k: i64 = " <> kCode <> "; ", cmpExpr: mapPrefix <> "__purust_cmp_key_int", keyRef: "&__mk_k", mkKey: "&|| crate::mk_int(__mk_k)", keepExisting: "true" }
      Just OrdString ->
        let Tuple kBind kRef = emitBorrowedStr argAlive info.key
        in { bind: kBind <> "let __mk_k: &str = " <> kRef <> "; ", cmpExpr: mapPrefix <> "__purust_cmp_key_str", keyRef: "__mk_k", mkKey: "&|| purust_core::Value::String(__mk_k.to_owned())", keepExisting: "true" }
      Just OrdNumber ->
        let kCode = emitBoxed Number argAlive info.key
        in { bind: "let __mk_k: f64 = " <> kCode <> "; ", cmpExpr: mapPrefix <> "__purust_cmp_key_num", keyRef: "&__mk_k", mkKey: "&|| purust_core::Value::Number(__mk_k)", keepExisting: "true" }
      Just (OrdTuple ka kb) ->
        case ka, kb, localVarName info.key >>= \nm -> map (Tuple nm) (Map.lookup nm reuseContext.unboxedVars) of
          OrdInt, OrdInt, Just (Tuple nm (UnboxedTuple Int Int)) ->
            let mkKey = "&|| purust_core::Value::box_shared(std::rc::Rc::new(" <> tupleRust <> "::Tuple(crate::mk_int(__mk_kt.0), crate::mk_int(__mk_kt.1))))"
            in { bind: "let __mk_kt: (i64, i64) = " <> nm <> "; ", cmpExpr: mapPrefix <> "__purust_cmp_key_pair_int", keyRef: "&__mk_kt", mkKey, keepExisting: "true" }
          _, _, _ -> case ka, kb, extractTupleCtorArgs currentMod info.key of
            OrdInt, OrdInt, Just (Tuple e0 e1) ->
              let k0Code = emitBoxed Int (Set.union argAlive (freeVariables e1)) e0
                  k1Code = emitBoxed Int argAlive e1
                  mkKey = "&|| purust_core::Value::box_shared(std::rc::Rc::new(" <> tupleRust <> "::Tuple(crate::mk_int(__mk_kt.0), crate::mk_int(__mk_kt.1))))"
              in { bind: "let __mk_kt: (i64, i64) = (" <> k0Code <> ", " <> k1Code <> "); ", cmpExpr: mapPrefix <> "__purust_cmp_key_pair_int", keyRef: "&__mk_kt", mkKey, keepExisting: "true" }
            _, _, _ ->
              let cmpS = "|__k: &" <> tupleRust <> ", __mk: &crate::UnknownType| " <> keyOrdTupleRefCmpBody tupleRust ka kb "__k" "__mk"
                  kCode = emitBoxed tupleTy argAlive info.key
              in { bind: "let __mk_kt = " <> kCode <> "; ", cmpExpr: cmpS, keyRef: "__mk_kt.as_ref()", mkKey: "&|| purust_core::Value::box_shared(__mk_kt.clone())", keepExisting: "true" }
      Nothing ->
        let kCode = emitBoxed Any argAlive info.key
        in { bind: "let __mk_k = " <> kCode <> "; ", cmpExpr: "", keyRef: "&__mk_k", mkKey: "&|| __mk_k.clone()", keepExisting: "false" }
    peelLets acc e = case stripCodegenWrappers e of
      NeutralExpr (Let lMbId lLvl lVal lBody) ->
        peelLets (Array.snoc acc { nm: localIdentOf lMbId lLvl, val: lVal }) lBody
      _ -> Tuple acc e
    pairExprFor ks = case localVarName info.key >>= \nm -> Map.lookup nm reuseContext.unboxedVars of
      Just (UnboxedTuple Int Int) -> "__mk_kt"
      _ -> case extractTupleCtorArgs currentMod info.key of
        Just _ -> "__mk_kt"
        Nothing -> "{ let " <> tupleRust <> "::Tuple(ref __p0, ref __p1) = *" <> ks.keyRef <> "; (__p0.unwrap_int(), __p1.unwrap_int()) }"
    -- Pattern A: direct `case Map.lookup k m of { Just v -> Map.insert k v' m; Nothing -> m | Map.insert k v0 m }`
    tryPatternA _ = do
      guard (isNothing info.continuation && not hasLinearLookup && canBorrowKey && not inEffectBlock && isNothing reuseContext.targetUnboxedRet && isNothing reuseContext.targetUnboxedEffScalar)
      mpNm <- localVarName info.mp
      guard (not (Map.member mpNm reuseContext.flatMapVars))
      let mbLinFold = case Map.lookup mpNm reuseContext.linearLoopMaps, info.keyKind of
            Just lm, Just kKind | lm.kind == LinearFoldHashMap kKind -> Just { lm, kKind }
            _, _ -> Nothing
      guard (isJust mbLinFold || not (Map.member mpNm reuseContext.linearLoopMaps))
      jIns <- matchInsExpr info.justArm
      guard (jIns.keyKind == info.keyKind && eqPureKeyExpr jIns.key info.key && localVarName jIns.map == Just mpNm && not (Set.member mpNm (freeVariables jIns.val)))
      nValMb <- if localVarName info.nothingArm == Just mpNm then Just Nothing
        else do
          nIns <- matchInsExpr info.nothingArm
          guard (nIns.keyKind == info.keyKind && eqPureKeyExpr nIns.key info.key && localVarName nIns.map == Just mpNm && not (Set.member mpNm (freeVariables nIns.val)))
          pure (Just nIns.val)
      let usedInClosure = Set.union (Set.delete info.fieldVar (freeVariables jIns.val)) (fromMaybe Set.empty (map freeVariables nValMb))
          keyFvs = if info.keyKind == Just OrdString then freeVariables info.key else Set.empty
          ks = emitKeySetup (Set.unions [ alive, usedInClosure, Set.singleton mpNm ])
          jAlive = Set.delete info.fieldVar (Set.union alive keyFvs)
          nAlive = Set.union alive keyFvs
          jRaw = emitExpr renames valueEnums currentMod allZeroArity boxCtx Nothing aritiesMap globalClassFields justBound jAlive false jIns.val
          jCode = boxUnbox renames valueEnums globalClassFields currentMod Any (inferTypeExpr currentMod aritiesMap globalClassFields justBound jIns.val) jRaw
          nBoxMb = map (\nv ->
            let nRaw = emitExpr renames valueEnums currentMod allZeroArity boxCtx Nothing aritiesMap globalClassFields bound nAlive false nv
            in boxUnbox renames valueEnums globalClassFields currentMod Any (inferTypeExpr currentMod aritiesMap globalClassFields bound nv) nRaw
          ) nValMb
      case mbLinFold of
        Just { lm, kKind } ->
          let mbUnboxPair = case localVarName info.key of
                Just nm | Map.lookup nm reuseContext.unboxedVars == Just (UnboxedTuple Int Int) -> Just nm
                _ -> Nothing
              hasStackPair = kKind == OrdTuple OrdInt OrdInt && isJust (extractTupleCtorArgs currentMod info.key)
              ownedKeyE = (foldHashMapKeyExprs tupleRust kKind hasStackPair ks.keyRef mbUnboxPair).ownedExpr
          in case Map.lookup mpNm reuseContext.linearMapScalarRec of
            Just sRec ->
              let unboxCtx = boxCtx { targetUnboxedRet = Just (UnboxedClosedRecord sRec.structName) }
                  canDirectJ = onlyBorrowedRefPropUses info.fieldVar jIns.val && allDirectRecPropsValid info.fieldVar sRec.fieldSet jIns.val
                  jRecReuse =
                    if canDirectJ then
                      unboxCtx { directRecPtrVars = Map.insert info.fieldVar { structName: sRec.structName, fieldSet: sRec.fieldSet, ptrVar: "__e_v", isMut: false, stSlot: Nothing } unboxCtx.directRecPtrVars }
                    else unboxCtx
                  jRecCode = emitExpr renames valueEnums currentMod allZeroArity jRecReuse Nothing aritiesMap globalClassFields justBound jAlive false jIns.val
                  occArm =
                    if canDirectJ then
                      "{ let __e_v = __e.get(); *__e.get_mut() = " <> jRecCode <> "; }"
                    else
                      "{ let mut " <> info.fieldVar <> " = purust_core::" <> sRec.structName <> "::into_value(*__e.get()); *__e.get_mut() = " <> jRecCode <> "; }"
                  vacArm = case nValMb of
                    Nothing -> "{}"
                    Just nv ->
                      let nRecCode = emitExpr renames valueEnums currentMod allZeroArity unboxCtx Nothing aritiesMap globalClassFields bound alive false nv
                      in "{ __e.insert(" <> nRecCode <> "); }"
              in pure ("{ " <> ks.bind <> "match " <> lm.varName <> ".entry(" <> ownedKeyE <> ") { std::collections::hash_map::Entry::Occupied(mut __e) => " <> occArm <> " std::collections::hash_map::Entry::Vacant(__e) => " <> vacArm <> " } }")
            Nothing ->
              let vacArm = case nBoxMb of
                    Nothing -> "{}"
                    Just nBox -> "{ __e.insert(" <> nBox <> "); }"
              in pure ("{ " <> ks.bind <> "match " <> lm.varName <> ".entry(" <> ownedKeyE <> ") { std::collections::hash_map::Entry::Occupied(mut __e) => { let mut " <> info.fieldVar <> " = std::mem::replace(__e.get_mut(), purust_core::Value::Unit); std::mem::forget(std::mem::replace(__e.get_mut(), " <> jCode <> ")); } std::collections::hash_map::Entry::Vacant(__e) => " <> vacArm <> " } }")
        Nothing ->
          let nCode = case nBoxMb of
                Nothing -> "(std::option::Option::None, ())"
                Just nBox -> "(std::option::Option::Some(" <> nBox <> "), ())"
              mCode = emitBoxed mapTy (Set.unions [ alive, usedInClosure, keyFvs ]) info.mp
              altClos = "|__purust_hit| match __purust_hit { std::option::Option::Some(mut " <> info.fieldVar <> ") => (std::option::Option::Some(" <> jCode <> "), ()), std::option::Option::None => " <> nCode <> " }"
              altCall = case info.keyKind of
                Just OrdInt -> mapPrefix <> "__purust_map_alter_in_place_int(__mk_k, " <> altClos <> ", " <> mCode <> ").0"
                Just (OrdTuple OrdInt OrdInt) -> mapPrefix <> "__purust_map_alter_in_place_pair(" <> pairExprFor ks <> ", " <> altClos <> ", " <> mCode <> ").0"
                _ -> "let __mk_cmp = " <> ks.cmpExpr <> "; " <> mapPrefix <> "__purust_map_alter_in_place_key_by(&__mk_cmp, " <> ks.keyRef <> ", " <> ks.mkKey <> ", " <> ks.keepExisting <> ", " <> altClos <> ", " <> mCode <> ").0"
          in pure (boxUnbox renames valueEnums globalClassFields currentMod bodyTy mapTy ("{ " <> ks.bind <> altCall <> " }"))
    tryPatternBUrec _ = tryEmitUrecMapAlterInPlace
      { emitExpr, renames, valueEnums, currentMod, allZeroArity, reuseContext, boxCtx, aritiesMap, globalClassFields, bound, alive, inEffectBlock, mapPrefix, tupleRust
      , mp: info.mp, key: info.key, keyKind: info.keyKind, fieldVar: info.fieldVar, justArm: info.justArm, nothingArm: info.nothingArm
      , hasContinuation: isJust info.continuation, hasLinearLookup, canBorrowKey, lookupValIsInt, lookupClosedRecTy, lookupPayloadTy
      , justBound, nothingCode, emitKeySetup, matchInsExpr: \e -> map (\r -> { keyKind: r.keyKind, key: r.key, val: r.val, map: r.map }) (matchInsExpr e), eqPureKeyExpr, onlyReadsOtherRecordFields, peelLets
      }
    -- Pattern B: record-field `case Map.lookup k base.f of { Just v -> <lets+guard> base { f = Map.insert k v' base.f, ... }; Nothing -> <any> }`
    tryPatternB _ = do
      guard (isNothing info.continuation && not hasLinearLookup && canBorrowKey && not inEffectBlock && isNothing reuseContext.targetUnboxedRet && isNothing reuseContext.targetUnboxedEffScalar)
      Tuple baseNm mapField <- case stripCodegenWrappers info.mp of
        NeutralExpr (Accessor b (GetProp f)) -> map (\bn -> Tuple bn f) (localVarName b)
        _ -> Nothing
      let nothingIsBase = localVarName info.nothingArm == Just baseNm
      guard (not (Map.member baseNm reuseContext.directRecPtrVars))
      baseTy <- Map.lookup baseNm bound
      guard (codegenExprTypeWithValueEnums valueEnums currentMod false baseTy == "crate::UnknownType")
      rec <- closedRecordStruct reuseContext.typedRecordLayouts renames reuseContext.knownRecordShapes baseTy
      guard (Set.member mapField rec.fieldSet)
      guard (isNothing (lookupRecordFieldKind reuseContext.typedRecordLayouts rec.structName mapField))
      let mapFieldRefK = lookupRecordRefFieldKind reuseContext.typedRecordLayouts rec.structName mapField
      guard (isNothing mapFieldRefK || mapFieldRefK == Just FieldPerceus)
      let Tuple lets afterLets = peelLets [] info.justArm
      guard (not (Array.any (\l -> l.nm == baseNm || l.nm == info.fieldVar) lets))
      let Tuple mbGuard updExpr = case stripCodegenWrappers afterLets of
            NeutralExpr (Branch bs elseA)
              | [ Pair gCond thenA ] <- NonEmptyArray.toArray bs ->
                  if localVarName thenA == Just baseNm then Tuple (Just { cond: gCond, noopWhenTrue: true }) elseA
                  else if localVarName elseA == Just baseNm then Tuple (Just { cond: gCond, noopWhenTrue: false }) thenA
                  else Tuple Nothing afterLets
            _ -> Tuple Nothing afterLets
      guard (nothingIsBase || isNothing mbGuard)
      props <- case stripCodegenWrappers updExpr of
        NeutralExpr (Update uBase ps) | localVarName uBase == Just baseNm -> Just ps
        _ -> Nothing
      mapProp <- Array.find (\(Prop pk _) -> pk == mapField) props
      let Prop _ mapInsExpr = mapProp
      jIns <- matchInsExpr mapInsExpr
      guard (jIns.keyKind == info.keyKind && eqPureKeyExpr jIns.key info.key && eqPureKeyExpr jIns.map info.mp && not (exprMentionsVar baseNm jIns.val))
      let otherProps = Array.filter (\(Prop pk _) -> pk /= mapField) props
      guard (Array.all (\(Prop pk _) -> Set.member pk rec.fieldSet) otherProps)
      let okOther e = onlyReadsOtherRecordFields baseNm mapField e
      guard (Array.all (\l -> okOther l.val) lets)
      guard (fromMaybe true (map (\g -> okOther g.cond) mbGuard))
      guard (Array.all (\(Prop _ pv) -> okOther pv) otherProps)
      let mentionsProp f e = case stripCodegenWrappers e of
            NeutralExpr (Accessor b (GetProp k)) | localVarName b == Just baseNm -> k == f
            _ -> Array.any (mentionsProp f) (exprChildren e)
          canDetachSib pk oi =
            isNothing (lookupRecordFieldKind reuseContext.typedRecordLayouts rec.structName pk)
              && isNothing (lookupRecordRefFieldKind reuseContext.typedRecordLayouts rec.structName pk)
              && not (Array.any (\l -> mentionsProp pk l.val) lets)
              && not (fromMaybe false (map (\g -> mentionsProp pk g.cond) mbGuard))
              && not (Array.any (\(Tuple oj (Prop _ pv2)) -> oj /= oi && mentionsProp pk pv2) (Array.mapWithIndex Tuple otherProps))
          rwOtherRes = Array.mapWithIndex (\oi (Prop pk pv) ->
            if canDetachSib pk oi then
              case rewriteDeadRecordBaseAccesses renames baseNm (Set.singleton pk) pv of
                Just r | Set.member pk r.detached -> { prop: Prop pk r.expr, detached: Just pk }
                _ -> { prop: Prop pk pv, detached: Nothing }
            else { prop: Prop pk pv, detached: Nothing }) otherProps
          rwOtherProps = map _.prop rwOtherRes
          sibDetached = Array.mapMaybe _.detached rwOtherRes
          sibDetachedSet = Set.fromFoldable sibDetached
          sibVarName pk = "__purust_upd_" <> fieldBase renames pk
          unboxedAdtMb = do
            guard (not lookupValIsInt && isNothing lookupClosedRecTy)
            pTy <- lookupPayloadTy
            innerAdt <- sharedAdtUnboxInner valueEnums currentMod globalClassFields pTy
            guard (not (String.contains (Pattern "Data_Map_Internal::Map") innerAdt) && not (currentMod == "Data_Map_Internal" && innerAdt == "crate::Map"))
            pure { pTy, innerAdt }
          justBoundB = case unboxedAdtMb of
            Just ua -> Map.insert info.fieldVar ua.pTy bound
            Nothing -> justBound
          closureFvs = Set.delete info.fieldVar (freeVariables info.justArm)
          nothingFvs = if nothingIsBase then Set.empty else freeVariables info.nothingArm
          ks = emitKeySetup (Set.unions [ alive, closureFvs, nothingFvs, Set.singleton baseNm ])
          baseMove = if Set.member baseNm alive then baseNm <> ".clone()" else baseNm
          mapFldId = recordFieldIdent renames mapField
          allDetachLhs = if Array.null sibDetached then "let mut __purust_upd_map"
            else "let (mut __purust_upd_map, " <> String.joinWith ", " (map (\pk -> "mut " <> sibVarName pk) sibDetached) <> ")"
          mapDetachOne = case mapFieldRefK of
            Just FieldPerceus -> "purust_core::Value::FastPerceus(__rm." <> mapFldId <> ".take().unwrap())"
            _ -> "__rm." <> mapFldId <> ".take().unwrap()"
          allDetachFast = if Array.null sibDetached then mapDetachOne
            else "(" <> mapDetachOne <> ", " <> String.joinWith ", " (map (\pk -> "__rm." <> recordFieldIdent renames pk <> ".take().unwrap()") sibDetached) <> ")"
          allDetachSlow = if Array.null sibDetached then "let __d0 = _base.__purust_dyn_get_slow(" <> show mapField <> "); _base.__purust_dyn_set_slow(" <> show mapField <> ", purust_core::Value::Unit); __d0"
            else
              let s0 = "let __d0 = _base.__purust_dyn_get_slow(" <> show mapField <> "); _base.__purust_dyn_set_slow(" <> show mapField <> ", purust_core::Value::Unit);"
                  sRest = String.joinWith " " (Array.mapWithIndex (\si pk -> "let __ds" <> show si <> " = _base.__purust_dyn_get_slow(" <> show pk <> "); _base.__purust_dyn_set_slow(" <> show pk <> ", purust_core::Value::Unit);") sibDetached)
                  sRet = "(__d0, " <> String.joinWith ", " (Array.mapWithIndex (\si _ -> "__ds" <> show si) sibDetached) <> ")"
              in s0 <> " " <> sRest <> " " <> sRet
          detachCode = "let mut _base = " <> baseMove <> "; " <> allDetachLhs <> " = if let std::option::Option::Some(__rm) = purust_core::" <> rec.structName <> "::make_mut_in_value(&mut _base) { " <> allDetachFast <> " } else { " <> allDetachSlow <> " }; "
          closReuse = boxCtx { borrowedRefValVars = Set.insert baseNm boxCtx.borrowedRefValVars }
          keyFvsB = if info.keyKind == Just OrdString then freeVariables info.key else Set.empty
          letNames = Set.fromFoldable (map _.nm lets)
          jBaseAlive = Set.unions
            [ Set.delete baseNm (Set.delete info.fieldVar (Set.difference alive letNames))
            , Set.delete baseNm (Set.delete info.fieldVar closureFvs)
            , Set.delete baseNm nothingFvs
            , Set.delete baseNm (Set.delete info.fieldVar keyFvsB)
            ]
          baseClosureAlive = Set.insert "_base" jBaseAlive
          sibBound = Map.insert "_base" baseTy (Array.foldl (\b pk -> Map.insert (sibVarName pk) Any b) justBoundB sibDetached)
          emitLetStep st (Tuple idx l) =
            let remLets = Array.drop (idx + 1) lets
                remFvs = Array.foldl (\s rl -> Set.union s (freeVariables rl.val)) (Set.union (fromMaybe Set.empty (map (freeVariables <<< _.cond) mbGuard)) (freeVariables updExpr)) remLets
                lRaw = emitExpr renames valueEnums currentMod allZeroArity closReuse Nothing aritiesMap globalClassFields st.b (Set.union baseClosureAlive remFvs) false l.val
                lTy = inferTypeExpr currentMod aritiesMap globalClassFields st.b l.val
            in { code: st.code <> "let mut " <> l.nm <> " = " <> lRaw <> "; ", b: Map.insert l.nm lTy st.b }
          letsRes = Array.foldl emitLetStep { code: "", b: sibBound } (Array.mapWithIndex Tuple lets)
          valFvs = freeVariables jIns.val
          otherCodes = Array.mapWithIndex (\oi (Prop pk pv) ->
            let remFvs = Array.foldl (\s (Prop _ rv) -> Set.union s (freeVariables rv)) valFvs (Array.drop (oi + 1) rwOtherProps)
                oRaw = emitExpr renames valueEnums currentMod allZeroArity closReuse Nothing aritiesMap globalClassFields letsRes.b (Set.union baseClosureAlive remFvs) false pv
                oTy = inferTypeExpr currentMod aritiesMap globalClassFields letsRes.b pv
                targetTy = fromMaybe Any (map fieldKindExprType (lookupRecordFieldKind reuseContext.typedRecordLayouts rec.structName pk))
            in boxUnbox renames valueEnums globalClassFields currentMod targetTy oTy oRaw
          ) rwOtherProps
          jAlive = Set.delete info.fieldVar jBaseAlive
          onlyPropReadsOf targetV = go
            where
            go e@(NeutralExpr syn') = case syn' of
              Typed _ inn -> go inn
              Syn.TypeApp inn _ -> go inn
              Accessor b (GetProp _) | localVarName b == Just targetV -> true
              Local _ _ -> localVarName e /= Just targetV
              Abs _ _ -> not (exprMentionsVar targetV e)
              UncurriedAbs _ _ -> not (exprMentionsVar targetV e)
              UncurriedEffectAbs _ _ -> not (exprMentionsVar targetV e)
              LetRec _ _ _ -> not (exprMentionsVar targetV e)
              _ -> Array.all go (exprChildren e)
          entryDeadRecStructMb = do
            recTy <- lookupClosedRecTy
            entryRec <- closedRecordStruct reuseContext.typedRecordLayouts renames reuseContext.knownRecordShapes recTy
            guard (not (Set.member info.fieldVar (freeVariables jIns.val)))
            guard (Array.all (\l -> onlyPropReadsOf info.fieldVar l.val) lets)
            guard (fromMaybe true (map (\g -> onlyPropReadsOf info.fieldVar g.cond) mbGuard))
            guard (Array.all (\(Prop _ pv) -> onlyPropReadsOf info.fieldVar pv) rwOtherProps)
            pure entryRec.structName
          jReuse = case unboxedAdtMb of
            Just ua | not (Set.member info.fieldVar (freeVariables jIns.val)) ->
              closReuse { deadCellCandidates = Map.insert ("std::rc::Rc<" <> ua.innerAdt <> ">") info.fieldVar closReuse.deadCellCandidates }
            _ -> case entryDeadRecStructMb of
              Just stNm -> closReuse { deadCellCandidates = Map.insert ("Record:" <> stNm) info.fieldVar closReuse.deadCellCandidates }
              Nothing -> closReuse
          jRaw = emitExpr renames valueEnums currentMod allZeroArity jReuse Nothing aritiesMap globalClassFields letsRes.b jAlive false jIns.val
          jCode = boxUnbox renames valueEnums globalClassFields currentMod Any (inferTypeExpr currentMod aritiesMap globalClassFields letsRes.b jIns.val) jRaw
          otherBinds = String.joinWith " " (Array.mapWithIndex (\oi oc -> "let __purust_ex_" <> show oi <> " = " <> oc <> ";") otherCodes)
          extraTuple = if Array.null rwOtherProps then "()" else "(" <> String.joinWith ", " (Array.mapWithIndex (\oi _ -> "__purust_ex_" <> show oi) rwOtherProps) <> ",)"
          sibRestoreTuple = if Array.null sibDetached then "()" else "(" <> String.joinWith ", " (map sibVarName sibDetached) <> ",)"
          sibRestorePat = if Array.null sibDetached then "()" else "(" <> String.joinWith ", " (Array.mapWithIndex (\si _ -> "__purust_sr_" <> show si) sibDetached) <> ",)"
          guaranteedHit = info.keyKind == Just OrdInt && isNothing mbGuard
          doUpdateBody =
            if guaranteedHit then "{ " <> otherBinds <> " let __purust_nv = " <> jCode <> "; (std::option::Option::Some(__purust_nv), " <> extraTuple <> ") }"
            else "{ " <> otherBinds <> " let __purust_nv = " <> jCode <> "; (std::option::Option::Some(__purust_nv), std::result::Result::Ok(" <> extraTuple <> ")) }"
          unpackHit = case unboxedAdtMb of
            Just ua -> "let mut " <> info.fieldVar <> " = (__purust_hit_raw).into_class_shared::<" <> ua.innerAdt <> ">(); "
            Nothing -> ""
          hitBinder = if isJust unboxedAdtMb then "__purust_hit_raw" else "mut " <> info.fieldVar
          noopVal = case unboxedAdtMb of
            Just _ -> "purust_core::Value::box_shared(" <> info.fieldVar <> ")"
            Nothing -> info.fieldVar
          someBody = case mbGuard of
            Nothing -> "{ " <> unpackHit <> "let " <> baseNm <> " = &_base; " <> letsRes.code <> doUpdateBody <> " }"
            Just g ->
              let gAlive = Set.unions [ baseClosureAlive, freeVariables updExpr, Set.singleton info.fieldVar ]
                  gRaw = emitExpr renames valueEnums currentMod allZeroArity closReuse Nothing aritiesMap globalClassFields letsRes.b gAlive false g.cond
                  gCode = boxUnbox renames valueEnums globalClassFields currentMod Boolean (inferTypeExpr currentMod aritiesMap globalClassFields letsRes.b g.cond) gRaw
                  noopRes = "(std::option::Option::Some(" <> noopVal <> "), std::result::Result::Err(" <> sibRestoreTuple <> "))"
              in if g.noopWhenTrue
                 then "{ " <> unpackHit <> "let " <> baseNm <> " = &_base; " <> letsRes.code <> "if " <> gCode <> " { " <> noopRes <> " } else " <> doUpdateBody <> " }"
                 else "{ " <> unpackHit <> "let " <> baseNm <> " = &_base; " <> letsRes.code <> "if " <> gCode <> " " <> doUpdateBody <> " else { " <> noopRes <> " } }"
          okPat = if Array.null rwOtherProps then "()" else "(" <> String.joinWith ", " (Array.mapWithIndex (\oi _ -> "__purust_ex_" <> show oi) rwOtherProps) <> ",)"
          okAssignsFast = String.joinWith " " (Array.mapWithIndex (\oi (Prop pk _) -> case lookupRecordFieldKind reuseContext.typedRecordLayouts rec.structName pk of
            Just fk -> "__rm." <> recordFieldIdent renames pk <> " = " <> fieldKindStoreExpr fk ("__purust_ex_" <> show oi) <> ";"
            Nothing -> case lookupRecordRefFieldKind reuseContext.typedRecordLayouts rec.structName pk of
              Just rk -> "__rm." <> recordFieldIdent renames pk <> " = " <> refFieldStoreFromValue rk ("__purust_ex_" <> show oi) <> ";"
              Nothing ->
                if Set.member pk sibDetachedSet then
                  "std::mem::forget(std::mem::replace(&mut __rm." <> recordFieldIdent renames pk <> ", std::option::Option::Some(__purust_ex_" <> show oi <> ")));"
                else
                  "__rm." <> recordFieldIdent renames pk <> " = std::option::Option::Some(__purust_ex_" <> show oi <> ");") rwOtherProps)
          okAssignsSlow = String.joinWith " " (Array.mapWithIndex (\oi (Prop pk _) -> case lookupRecordFieldKind reuseContext.typedRecordLayouts rec.structName pk of
            Just fk -> "_base.__purust_dyn_set_slow(" <> show pk <> ", " <> fieldKindBoxExpr fk ("__purust_ex_" <> show oi) <> ");"
            Nothing -> "_base.__purust_dyn_set_slow(" <> show pk <> ", __purust_ex_" <> show oi <> ");") rwOtherProps)
          errRestoreFast = String.joinWith " " (Array.mapWithIndex (\si pk ->
            "std::mem::forget(std::mem::replace(&mut __rm." <> recordFieldIdent renames pk <> ", std::option::Option::Some(__purust_sr_" <> show si <> ")));") sibDetached)
          errRestoreSlow = String.joinWith " " (Array.mapWithIndex (\si pk ->
            "_base.__purust_dyn_set_slow(" <> show pk <> ", __purust_sr_" <> show si <> ");") sibDetached)
          mapWbFast = case mapFieldRefK of
            Just FieldPerceus -> "std::mem::forget(std::mem::replace(&mut __rm." <> mapFldId <> ", std::option::Option::Some(purust_core::PurustPerceus::from_perceus(__purust_new_map))));"
            _ -> "std::mem::forget(std::mem::replace(&mut __rm." <> mapFldId <> ", std::option::Option::Some(purust_core::Value::box_shared(__purust_new_map))));"
          mapWbSlow = "_base.__purust_dyn_set_slow(" <> show mapField <> ", purust_core::Value::box_shared(__purust_new_map));"
          altClosB =
            if guaranteedHit then "|__purust_hit| match __purust_hit { std::option::Option::Some(" <> hitBinder <> ") => " <> someBody <> ", std::option::Option::None => unreachable!() }"
            else "|__purust_hit| match __purust_hit { std::option::Option::Some(" <> hitBinder <> ") => " <> someBody <> ", std::option::Option::None => (std::option::Option::None, std::result::Result::Err(" <> sibRestoreTuple <> ")) }"
          altCallB = case info.keyKind of
            Just OrdInt -> mapPrefix <> "__purust_map_alter_in_place_int(__mk_k, " <> altClosB <> ", (__purust_upd_map).into_class_shared::<" <> mapPrefix <> "Map>())"
            Just (OrdTuple OrdInt OrdInt) -> mapPrefix <> "__purust_map_alter_in_place_pair(" <> pairExprFor ks <> ", " <> altClosB <> ", (__purust_upd_map).into_class_shared::<" <> mapPrefix <> "Map>())"
            _ -> "{ let __mk_cmp = " <> ks.cmpExpr <> "; " <> mapPrefix <> "__purust_map_alter_in_place_key_by(&__mk_cmp, " <> ks.keyRef <> ", " <> ks.mkKey <> ", " <> ks.keepExisting <> ", " <> altClosB <> ", (__purust_upd_map).into_class_shared::<" <> mapPrefix <> "Map>()) }"
          finishCode =
            if guaranteedHit then
              "let " <> okPat <> " = __purust_extra; if let std::option::Option::Some(__rm) = purust_core::" <> rec.structName <> "::make_mut_in_value(&mut _base) { " <> mapWbFast <> " " <> okAssignsFast <> " } else { " <> mapWbSlow <> " " <> okAssignsSlow <> " } " <> boxUnbox renames valueEnums globalClassFields currentMod bodyTy baseTy "_base"
            else if nothingIsBase then
              "if let std::option::Option::Some(__rm) = purust_core::" <> rec.structName <> "::make_mut_in_value(&mut _base) { " <> mapWbFast <> " match __purust_extra { std::result::Result::Ok(" <> okPat <> ") => { " <> okAssignsFast <> " }, std::result::Result::Err(" <> sibRestorePat <> ") => { " <> errRestoreFast <> " } } } else { " <> mapWbSlow <> " match __purust_extra { std::result::Result::Ok(" <> okPat <> ") => { " <> okAssignsSlow <> " }, std::result::Result::Err(" <> sibRestorePat <> ") => { " <> errRestoreSlow <> " } } } " <> boxUnbox renames valueEnums globalClassFields currentMod bodyTy baseTy "_base"
            else
              "match __purust_extra { std::result::Result::Ok(" <> okPat <> ") => { if let std::option::Option::Some(__rm) = purust_core::" <> rec.structName <> "::make_mut_in_value(&mut _base) { " <> mapWbFast <> " " <> okAssignsFast <> " } else { " <> mapWbSlow <> " " <> okAssignsSlow <> " } " <> boxUnbox renames valueEnums globalClassFields currentMod bodyTy baseTy "_base" <> " }, std::result::Result::Err(" <> sibRestorePat <> ") => { if let std::option::Option::Some(__rm) = purust_core::" <> rec.structName <> "::make_mut_in_value(&mut _base) { " <> mapWbFast <> " " <> errRestoreFast <> " } else { " <> mapWbSlow <> " " <> errRestoreSlow <> " } let mut " <> baseNm <> " = _base; " <> nothingCode <> " } }"
          alterBranchCode = detachCode <> "let (__purust_new_map, __purust_extra) = " <> altCallB <> "; " <> finishCode
          resRaw = case info.keyKind of
            Just OrdInt ->
              let fastMapRef = case mapFieldRefK of
                    Just FieldPerceus -> "__rr." <> mapFldId <> ".as_ref().unwrap().downcast_ref::<" <> mapPrefix <> "Map>().unwrap()"
                    _ -> "__rr." <> mapFldId <> ".as_ref().unwrap().unwrap_class::<" <> mapPrefix <> "Map>()"
                  hasCheck = "if let std::option::Option::Some(__rr) = purust_core::" <> rec.structName <> "::borrow_from_value(&" <> baseNm <> ") { " <> mapPrefix <> "__purust_map_member_int(__mk_k, " <> fastMapRef <> ") } else { " <> mapPrefix <> "__purust_map_member_int(__mk_k, " <> baseNm <> ".__purust_dyn_borrow_slow(" <> show mapField <> ").unwrap_class::<" <> mapPrefix <> "Map>()) }"
                  missBranch = if nothingIsBase then boxUnbox renames valueEnums globalClassFields currentMod bodyTy baseTy baseMove else nothingCode
              in "{ " <> ks.bind <> "let __purust_has_k = " <> hasCheck <> "; if __purust_has_k { " <> alterBranchCode <> " } else { " <> missBranch <> " } }"
            _ -> "{ " <> ks.bind <> alterBranchCode <> " }"
      pure resRaw
    -- Pattern B2: continuation `let x = fromMaybe d (Map.lookup k base.f) in if c then base { other... } else base { f = Map.insert k v' base.f, ... }`
    tryPatternB2 _ = do
      c <- info.continuation
      guard (not hasLinearLookup && canBorrowKey && not inEffectBlock && isNothing reuseContext.targetUnboxedRet && isNothing reuseContext.targetUnboxedEffScalar)
      Tuple baseNm mapField <- case stripCodegenWrappers info.mp of
        NeutralExpr (Accessor b (GetProp f)) -> map (\bn -> Tuple bn f) (localVarName b)
        _ -> Nothing
      guard (not (exprMentionsVar baseNm info.justArm) && not (exprMentionsVar baseNm info.nothingArm))
      guard (not (Map.member baseNm reuseContext.directRecPtrVars))
      baseTy <- Map.lookup baseNm bound
      guard (codegenExprTypeWithValueEnums valueEnums currentMod false baseTy == "crate::UnknownType")
      rec <- closedRecordStruct reuseContext.typedRecordLayouts renames reuseContext.knownRecordShapes baseTy
      guard (Set.member mapField rec.fieldSet)
      guard (isNothing (lookupRecordFieldKind reuseContext.typedRecordLayouts rec.structName mapField))
      let mapFieldRefK = lookupRecordRefFieldKind reuseContext.typedRecordLayouts rec.structName mapField
      guard (isNothing mapFieldRefK || mapFieldRefK == Just FieldPerceus)
      { gCond, rejArm, accArm } <- case stripCodegenWrappers c.rest of
        NeutralExpr (Branch bs elseA) | [ Pair gc ta ] <- NonEmptyArray.toArray bs -> Just { gCond: gc, rejArm: ta, accArm: elseA }
        _ -> Nothing
      guard (not (exprMentionsVar baseNm gCond))
      rejProps <- case stripCodegenWrappers rejArm of
        NeutralExpr (Update uBase ps) | localVarName uBase == Just baseNm -> Just ps
        _ -> Nothing
      guard (Array.all (\(Prop pk pv) -> pk /= mapField && Set.member pk rec.fieldSet && onlyReadsOtherRecordFields baseNm mapField pv) rejProps)
      accProps <- case stripCodegenWrappers accArm of
        NeutralExpr (Update uBase ps) | localVarName uBase == Just baseNm -> Just ps
        _ -> Nothing
      mapProp <- Array.find (\(Prop pk _) -> pk == mapField) accProps
      let Prop _ mapInsExpr = mapProp
      aIns <- matchInsExpr mapInsExpr
      guard (aIns.keyKind == info.keyKind && eqPureKeyExpr aIns.key info.key && eqPureKeyExpr aIns.map info.mp && not (exprMentionsVar baseNm aIns.val))
      let accOtherProps = Array.filter (\(Prop pk _) -> pk /= mapField) accProps
      guard (Array.all (\(Prop pk pv) -> Set.member pk rec.fieldSet && onlyReadsOtherRecordFields baseNm mapField pv) accOtherProps)
      let closureFvs = Set.unions [ Set.delete info.fieldVar (freeVariables info.justArm), freeVariables info.nothingArm, Set.delete c.letName (freeVariables c.rest) ]
          ks = emitKeySetup (Set.unions [ alive, closureFvs, Set.singleton baseNm ])
          baseMove = if Set.member baseNm alive then baseNm <> ".clone()" else baseNm
          mapFldId = recordFieldIdent renames mapField
          mapDetachB2 = case mapFieldRefK of
            Just FieldPerceus -> "purust_core::Value::FastPerceus(__rm." <> mapFldId <> ".take().unwrap())"
            _ -> "__rm." <> mapFldId <> ".take().unwrap()"
          detachCode = "let mut _base = " <> baseMove <> "; let mut __purust_upd_map = if let std::option::Option::Some(__rm) = purust_core::" <> rec.structName <> "::make_mut_in_value(&mut _base) { " <> mapDetachB2 <> " } else { let __d0 = _base.__purust_dyn_get_slow(" <> show mapField <> "); _base.__purust_dyn_set_slow(" <> show mapField <> ", purust_core::Value::Unit); __d0 }; "
          closReuse = boxCtx { borrowedRefValVars = Set.insert baseNm boxCtx.borrowedRefValVars }
          keyFvsB2 = if info.keyKind == Just OrdString then freeVariables info.key else Set.empty
          baseClosureAlive = Set.unions [ Set.delete baseNm (Set.delete c.letName alive), Set.delete baseNm closureFvs, Set.delete baseNm (Set.delete c.letName keyFvsB2) ]
          valAlive = Set.union baseClosureAlive (Set.delete c.letName (freeVariables c.rest))
          jRaw = emitExpr renames valueEnums currentMod allZeroArity boxCtx Nothing aritiesMap globalClassFields justBound (Set.insert info.fieldVar valAlive) false info.justArm
          jCode = boxUnbox renames valueEnums globalClassFields currentMod bodyTy (inferTypeExpr currentMod aritiesMap globalClassFields justBound info.justArm) jRaw
          nRaw = emitExpr renames valueEnums currentMod allZeroArity boxCtx Nothing aritiesMap globalClassFields bound valAlive false info.nothingArm
          nCode = boxUnbox renames valueEnums globalClassFields currentMod bodyTy (inferTypeExpr currentMod aritiesMap globalClassFields bound info.nothingArm) nRaw
          contBound = Map.insert c.letName bodyTy bound
          contTyStr = codegenExprTypeWithValueEnums valueEnums currentMod true bodyTy
          gRaw = emitExpr renames valueEnums currentMod allZeroArity closReuse Nothing aritiesMap globalClassFields contBound (Set.union baseClosureAlive (Set.union (freeVariables rejArm) (freeVariables accArm))) false gCond
          gCode = boxUnbox renames valueEnums globalClassFields currentMod Boolean (inferTypeExpr currentMod aritiesMap globalClassFields contBound gCond) gRaw
          emitProps pList extraAlive = Array.mapWithIndex (\pi (Prop pk pv) ->
            let remFvs = Array.foldl (\s (Prop _ rv) -> Set.union s (freeVariables rv)) extraAlive (Array.drop (pi + 1) pList)
                pRaw = emitExpr renames valueEnums currentMod allZeroArity closReuse Nothing aritiesMap globalClassFields contBound (Set.union baseClosureAlive remFvs) false pv
                pTy = inferTypeExpr currentMod aritiesMap globalClassFields contBound pv
                targetTy = fromMaybe Any (map fieldKindExprType (lookupRecordFieldKind reuseContext.typedRecordLayouts rec.structName pk))
            in boxUnbox renames valueEnums globalClassFields currentMod targetTy pTy pRaw
          ) pList
          rejCodes = emitProps rejProps Set.empty
          rejBinds = String.joinWith " " (Array.mapWithIndex (\pi pc -> "let __purust_rj_" <> show pi <> " = " <> pc <> ";") rejCodes)
          rejTuple = if Array.null rejProps then "()" else "(" <> String.joinWith ", " (Array.mapWithIndex (\pi _ -> "__purust_rj_" <> show pi) rejProps) <> ",)"
          accCodes = emitProps accOtherProps (freeVariables aIns.val)
          accBinds = String.joinWith " " (Array.mapWithIndex (\pi pc -> "let __purust_ac_" <> show pi <> " = " <> pc <> ";") accCodes)
          accTuple = if Array.null accOtherProps then "()" else "(" <> String.joinWith ", " (Array.mapWithIndex (\pi _ -> "__purust_ac_" <> show pi) accOtherProps) <> ",)"
          nvRaw = emitExpr renames valueEnums currentMod allZeroArity closReuse Nothing aritiesMap globalClassFields contBound baseClosureAlive false aIns.val
          nvCode = boxUnbox renames valueEnums globalClassFields currentMod Any (inferTypeExpr currentMod aritiesMap globalClassFields contBound aIns.val) nvRaw
          wbFast pfx pList = String.joinWith " " (Array.mapWithIndex (\pi (Prop pk _) -> case lookupRecordFieldKind reuseContext.typedRecordLayouts rec.structName pk of
            Just fk -> "__rm." <> recordFieldIdent renames pk <> " = " <> fieldKindStoreExpr fk (pfx <> show pi) <> ";"
            Nothing -> case lookupRecordRefFieldKind reuseContext.typedRecordLayouts rec.structName pk of
              Just rk -> "__rm." <> recordFieldIdent renames pk <> " = " <> refFieldStoreFromValue rk (pfx <> show pi) <> ";"
              Nothing -> "__rm." <> recordFieldIdent renames pk <> " = std::option::Option::Some(" <> pfx <> show pi <> ");") pList)
          wbSlow pfx pList = String.joinWith " " (Array.mapWithIndex (\pi (Prop pk _) -> case lookupRecordFieldKind reuseContext.typedRecordLayouts rec.structName pk of
            Just fk -> "_base.__purust_dyn_set_slow(" <> show pk <> ", " <> fieldKindBoxExpr fk (pfx <> show pi) <> ");"
            Nothing -> "_base.__purust_dyn_set_slow(" <> show pk <> ", " <> pfx <> show pi <> ");") pList)
          altClosB2 = "|__purust_hit| { let " <> baseNm <> " = &_base; let (mut " <> c.letName <> ", __purust_hit_keep): (" <> contTyStr <> ", std::option::Option<crate::UnknownType>) = match __purust_hit { std::option::Option::Some(mut " <> info.fieldVar <> ") => { let __v_out = " <> jCode <> "; (__v_out, std::option::Option::Some(" <> info.fieldVar <> ")) }, std::option::Option::None => (" <> nCode <> ", std::option::Option::None) }; if " <> gCode <> " { " <> rejBinds <> " (__purust_hit_keep, std::result::Result::Err(" <> rejTuple <> ")) } else { drop(__purust_hit_keep); " <> accBinds <> " let __purust_nv = " <> nvCode <> "; (std::option::Option::Some(__purust_nv), std::result::Result::Ok(" <> accTuple <> ")) } }"
          altCallB2 = case info.keyKind of
            Just OrdInt -> mapPrefix <> "__purust_map_alter_in_place_int(__mk_k, " <> altClosB2 <> ", (__purust_upd_map).into_class_shared::<" <> mapPrefix <> "Map>())"
            Just (OrdTuple OrdInt OrdInt) -> mapPrefix <> "__purust_map_alter_in_place_pair(" <> pairExprFor ks <> ", " <> altClosB2 <> ", (__purust_upd_map).into_class_shared::<" <> mapPrefix <> "Map>())"
            _ -> "{ let __mk_cmp = " <> ks.cmpExpr <> "; " <> mapPrefix <> "__purust_map_alter_in_place_key_by(&__mk_cmp, " <> ks.keyRef <> ", " <> ks.mkKey <> ", " <> ks.keepExisting <> ", " <> altClosB2 <> ", (__purust_upd_map).into_class_shared::<" <> mapPrefix <> "Map>()) }"
          mapWbB2Fast = case mapFieldRefK of
            Just FieldPerceus -> "std::mem::forget(std::mem::replace(&mut __rm." <> mapFldId <> ", std::option::Option::Some(purust_core::PurustPerceus::from_perceus(__purust_new_map))));"
            _ -> "std::mem::forget(std::mem::replace(&mut __rm." <> mapFldId <> ", std::option::Option::Some(purust_core::Value::box_shared(__purust_new_map))));"
          resRaw = "{ " <> ks.bind <> detachCode <> "let (__purust_new_map, __purust_extra) = " <> altCallB2 <> "; if let std::option::Option::Some(__rm) = purust_core::" <> rec.structName <> "::make_mut_in_value(&mut _base) { " <> mapWbB2Fast <> " match __purust_extra { std::result::Result::Err(" <> rejTuple <> ") => { " <> wbFast "__purust_rj_" rejProps <> " }, std::result::Result::Ok(" <> accTuple <> ") => { " <> wbFast "__purust_ac_" accOtherProps <> " } } } else { _base.__purust_dyn_set_slow(" <> show mapField <> ", purust_core::Value::box_shared(__purust_new_map)); match __purust_extra { std::result::Result::Err(" <> rejTuple <> ") => { " <> wbSlow "__purust_rj_" rejProps <> " }, std::result::Result::Ok(" <> accTuple <> ") => { " <> wbSlow "__purust_ac_" accOtherProps <> " } } } _base }"
          outerResTy = inferTypeExpr currentMod aritiesMap globalClassFields bound expr
      pure (boxUnbox renames valueEnums globalClassFields currentMod outerResTy baseTy resRaw)
    _ = env
  in firstLazy [ tryPatternA, tryPatternBUrec, tryPatternB, tryPatternB2 ]
