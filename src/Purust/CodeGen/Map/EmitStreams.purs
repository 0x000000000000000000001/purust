-- | Map key/comparator lowering, stream-to-Vec/HashMap emission, and map fold-call fusion helpers.
module Purust.CodeGen.Map.EmitStreams
  ( MapEmitHelpers
  , mkMapEmitHelpers
  ) where

import Prelude
import PureScript.Backend.Optimizer.Syntax (BackendAccessor(..), BackendOperator(..), BackendOperator2(..), BackendOperatorNum(..), BackendSyntax(..))
import PureScript.Backend.Optimizer.Semantics (NeutralExpr(..))
import Purust.DataLayout (ValueEnums)
import Purust.MapIntrinsics (KeyOrd(..), MapCall(..), MapStream(..))
import Purust.MapIntrinsics as MapIntrinsics
import Purust.Utf16 (rustStrLiteral)
import PureScript.Backend.Optimizer.CoreFn (ExprType(..), Ident(..), Literal(..), ModuleName(..), ProperName(..), Qualified(..))
import Data.String as String
import Data.Array as Array
import Data.Array.NonEmpty as NonEmptyArray
import Data.Newtype (unwrap)
import Data.Tuple (Tuple(..))
import Data.Set as Set
import Data.Map as Map
import Data.String.Pattern (Pattern(..), Replacement(..))
import Data.Maybe (Maybe(..), fromMaybe, isNothing)
import Purust.Analysis.RecordLayouts (RecordFieldKind(..), RecordRefFieldKind(..), lookupRecordFieldKind, lookupRecordRefFieldKind)
import Purust.CodeGen.Types (EmitExprFn, FlatMapKind(..), LoopContext, ReuseContext, UnboxedRetKind(..))
import Purust.CodeGen.ReuseContextOps (arenaEnumForVar, isArenaLocalVar, isArenaRcInVar)
import Purust.CodeGen.TypeRepr (boxUnbox, closedRecordStruct, codegenExprTypeWithValueEnums, directCallName, exprChildren, extractAllArgTypes, extractDirectAbsParams, extractFinalRetType, fieldBase, freeVariables, localVarName, recordFieldIdent, sanitizeIdent, strVarIsBorrowSafe, stripCodegenWrappers, unwrapType)
import Purust.CodeGen.Ir.Core (emitStackTupleKeyPart, inferTypeExpr, keyOrdTupleRefCmpBody, keyOrdValueCmpBody)
import Purust.CodeGen.Ir.Analysis (argLoopContext, extractTupleCtorArgs)

type MapEmitHelpers =
  { hasMapAdt :: Boolean
  , hasTupleAdt :: Boolean
  , mapPrefix :: String
  , tupleRust :: String
  , mapTy :: ExprType
  , tupleTy :: ExprType
  , alterFnTy :: ExprType
  , emitBoxed :: ExprType -> Set.Set String -> NeutralExpr -> String
  , emitBorrowedMapTag :: String -> Set.Set String -> NeutralExpr -> Tuple String String
  , emitBorrowedMap :: Set.Set String -> NeutralExpr -> Tuple String String
  , emitBorrowedStr :: Set.Set String -> NeutralExpr -> Tuple String String
  , emitOrdValueCmp :: Maybe KeyOrd -> NeutralExpr -> Set.Set String -> { bind :: String, ref :: String, keepExisting :: String }
  , emitFnValueCmp :: Maybe KeyOrd -> NeutralExpr -> Set.Set String -> { bind :: String, ref :: String, keepExisting :: String }
  , emitBorrowedKeyAndCmp :: Maybe KeyOrd -> NeutralExpr -> NeutralExpr -> Set.Set String -> { bind :: String, cmpExpr :: String, keyRef :: String }
  , emitStackTupleInsertKey :: KeyOrd -> KeyOrd -> Set.Set String -> NeutralExpr -> Maybe { bind :: String, cmpExpr :: String, keyRef :: String, mkKeyExpr :: String }
  , emitPairIntKey :: Set.Set String -> NeutralExpr -> { bind :: String, pairExpr :: String }
  , emitIntStrKey :: Set.Set String -> NeutralExpr -> { bind :: String, k0 :: String, k1 :: String }
  , emitFoldHashMapKey :: KeyOrd -> Set.Set String -> NeutralExpr -> { bind :: String, refExpr :: String, ownedExpr :: String }
  , retMap :: String -> Maybe String
  , retMaybe :: String -> Maybe String
  , retBool :: String -> Maybe String
  , emitCombine :: NeutralExpr -> Set.Set String -> { bind :: String, ref :: String }
  , emitPredClosure :: NeutralExpr -> Set.Set String -> { bind :: String, fn :: String }
  , emitMapStreamToVec :: Set.Set String -> MapStream -> String
  , emitMapStreamToStrHm :: Set.Set String -> MapStream -> String
  , emitMapFoldCall :: Maybe String
  , callToStream :: MapCall -> Maybe MapStream
  }

mkMapEmitHelpers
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
  -> ExprType
  -> NeutralExpr
  -> Array NeutralExpr
  -> MapEmitHelpers
mkMapEmitHelpers emitExpr renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound alive appTy fn argsArr =
  let
    hasMapAdt = Map.member "Data_Map_Internal_Node" aritiesMap
      && Map.member "Data_Tuple_Tuple" aritiesMap
      && Map.member "Data_Maybe_Just" aritiesMap
      && Map.member "Data_Ord_ordInt" aritiesMap
    hasTupleAdt = Map.member "Data_Tuple_Tuple" aritiesMap
    mapPrefix = if currentMod == "Data_Map_Internal" then "crate::" else "Purs_Data_Map_Internal::"
    tupleRust = if currentMod == "Data_Tuple" then "crate::Tuple" else "Purs_Data_Tuple::Tuple"
    mapTy = ADT "Map" [ "Data", "Map", "Internal", "Map" ] []
    maybeTy = ADT "Maybe" [ "Data", "Maybe", "Maybe" ] []
    ordTy = ADT "Ord" [ "Data", "Ord", "Ord" ] []
    tupleTy = ADT "Tuple" [ "Data", "Tuple", "Tuple" ] []
    orderingTy = ADT "Ordering" [ "Data", "Ordering", "Ordering" ] []
    combineTy = Func [ Any, Any ] Any
    alterFnTy = Func [ maybeTy ] maybeTy
    predTy = Func [ Any, Any ] Boolean
    cmpFnTy = Func [ Any, Any ] orderingTy
    mapRustRepr = codegenExprTypeWithValueEnums valueEnums currentMod false mapTy
    emitBoxed expectedTy argAlive expr =
      let actualTy = inferTypeExpr currentMod aritiesMap globalClassFields bound expr
          isScalarExpected = expectedTy == Int || expectedTy == Number || expectedTy == Boolean || expectedTy == Char
          useTyped = isScalarExpected && unwrapType actualTy == Any
          effExpr = if useTyped then NeutralExpr (Typed expectedTy expr) else expr
          raw = emitExpr renames valueEnums currentMod allZeroArity reuseContext (argLoopContext mbLoop) aritiesMap globalClassFields bound argAlive false effExpr
          effActualTy = if useTyped then expectedTy else actualTy
      in boxUnbox renames valueEnums globalClassFields currentMod expectedTy effActualTy raw
    emitBorrowedMapTag tag argAlive expr = case stripCodegenWrappers expr of
      NeutralExpr (Local (Just (Ident n)) _) ->
        let nSan = sanitizeIdent n
            localTy = fromMaybe Any (Map.lookup nSan bound)
            localRepr = codegenExprTypeWithValueEnums valueEnums currentMod false localTy
        in if Set.member nSan reuseContext.borrowedAdtVars then
             Tuple "" nSan
           else if localRepr == mapRustRepr then
             Tuple "" (nSan <> ".as_ref()")
           else if localRepr == "crate::UnknownType" then
             Tuple "" (nSan <> ".unwrap_class::<" <> mapPrefix <> "Map>()")
           else
             Tuple ("let " <> tag <> " = " <> emitBoxed mapTy argAlive expr <> "; ") (tag <> ".as_ref()")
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
        , isNothing (lookupRecordFieldKind reuseContext.typedRecordLayouts dr.structName k)
        , lookupRecordRefFieldKind reuseContext.typedRecordLayouts dr.structName k == Just FieldPerceus ->
            Tuple "" (dr.ptrVar <> "." <> recordFieldIdent renames k <> ".as_ref().unwrap().downcast_ref::<" <> mapPrefix <> "Map>().unwrap()")
      NeutralExpr (Accessor recBase (GetProp k))
        | Just bNm <- localVarName recBase
        , Just dr <- Map.lookup bNm reuseContext.directRecPtrVars
        , Set.member k dr.fieldSet
        , isNothing (lookupRecordFieldKind reuseContext.typedRecordLayouts dr.structName k)
        , isNothing (lookupRecordRefFieldKind reuseContext.typedRecordLayouts dr.structName k) ->
            Tuple "" (dr.ptrVar <> "." <> recordFieldIdent renames k <> ".as_ref().unwrap().unwrap_class::<" <> mapPrefix <> "Map>()")
      NeutralExpr (Accessor recBase (GetProp k))
        | Just bNm <- localVarName recBase
        , not (Map.member bNm reuseContext.unboxedVars)
        , not (Map.member bNm reuseContext.unboxedRecStateVars)
        , not (Map.member bNm reuseContext.directRecPtrVars)
        , Just bTy <- Map.lookup bNm bound
        , codegenExprTypeWithValueEnums valueEnums currentMod false bTy == "crate::UnknownType"
        , Just rec <- closedRecordStruct reuseContext.typedRecordLayouts renames reuseContext.knownRecordShapes bTy
        , Set.member k rec.fieldSet
        , isNothing (lookupRecordFieldKind reuseContext.typedRecordLayouts rec.structName k)
        , lookupRecordRefFieldKind reuseContext.typedRecordLayouts rec.structName k == Just FieldPerceus ->
            let refE = if Set.member bNm reuseContext.borrowedRefValVars then bNm else "&(" <> bNm <> ")"
            in Tuple ("let " <> tag <> "_fb_cow: std::borrow::Cow<'_, crate::UnknownType>; let " <> tag <> "_mref: &" <> mapPrefix <> "Map = { let __rb = " <> refE <> "; if let std::option::Option::Some(__rr) = purust_core::" <> rec.structName <> "::borrow_from_value(__rb) { __rr." <> recordFieldIdent renames k <> ".as_ref().unwrap().downcast_ref::<" <> mapPrefix <> "Map>().unwrap() } else { " <> tag <> "_fb_cow = __rb.__purust_dyn_borrow_slow(" <> show k <> "); " <> tag <> "_fb_cow.unwrap_class::<" <> mapPrefix <> "Map>() } }; ") (tag <> "_mref")
      NeutralExpr (Accessor recBase (GetProp k))
        | Just bNm <- localVarName recBase
        , not (Map.member bNm reuseContext.unboxedVars)
        , not (Map.member bNm reuseContext.unboxedRecStateVars)
        , not (Map.member bNm reuseContext.directRecPtrVars)
        , Just bTy <- Map.lookup bNm bound
        , codegenExprTypeWithValueEnums valueEnums currentMod false bTy == "crate::UnknownType"
        , Just rec <- closedRecordStruct reuseContext.typedRecordLayouts renames reuseContext.knownRecordShapes bTy
        , Set.member k rec.fieldSet
        , isNothing (lookupRecordFieldKind reuseContext.typedRecordLayouts rec.structName k)
        , isNothing (lookupRecordRefFieldKind reuseContext.typedRecordLayouts rec.structName k) ->
            let refE = if Set.member bNm reuseContext.borrowedRefValVars then bNm else "&(" <> bNm <> ")"
            in Tuple ("let " <> tag <> "_cow: std::borrow::Cow<'_, crate::UnknownType> = { let __rb = " <> refE <> "; if let std::option::Option::Some(__rr) = purust_core::" <> rec.structName <> "::borrow_from_value(__rb) { std::borrow::Cow::Borrowed(__rr." <> recordFieldIdent renames k <> ".as_ref().unwrap()) } else { __rb.__purust_dyn_borrow_slow(" <> show k <> ") } }; ") (tag <> "_cow.unwrap_class::<" <> mapPrefix <> "Map>()")
      NeutralExpr (Accessor recBase (GetProp kInner))
        | NeutralExpr (Accessor outerBase (GetProp kOuter)) <- stripCodegenWrappers recBase
        , Just bNm <- localVarName outerBase
        , not (Map.member bNm reuseContext.unboxedVars)
        , not (Map.member bNm reuseContext.unboxedRecStateVars)
        , not (Map.member bNm reuseContext.directRecPtrVars)
        , not (Map.member bNm reuseContext.borrowedTupleVars)
        , outerTy <- inferTypeExpr currentMod aritiesMap globalClassFields bound outerBase
        , codegenExprTypeWithValueEnums valueEnums currentMod false outerTy == "crate::UnknownType"
        , Just outerRec <- closedRecordStruct reuseContext.typedRecordLayouts renames reuseContext.knownRecordShapes outerTy
        , Set.member kOuter outerRec.fieldSet
        , innerTy <- inferTypeExpr currentMod aritiesMap globalClassFields bound recBase
        , codegenExprTypeWithValueEnums valueEnums currentMod false innerTy == "crate::UnknownType"
        , Just innerRec <- closedRecordStruct reuseContext.typedRecordLayouts renames reuseContext.knownRecordShapes innerTy
        , Set.member kInner innerRec.fieldSet
        , isNothing (lookupRecordFieldKind reuseContext.typedRecordLayouts innerRec.structName kInner) ->
            let refE = if Set.member bNm reuseContext.borrowedRefValVars then bNm else "&(" <> bNm <> ")"
                fOuter = recordFieldIdent renames kOuter
                fInner = recordFieldIdent renames kInner
                innerRefK = lookupRecordRefFieldKind reuseContext.typedRecordLayouts innerRec.structName kInner
                innerReadExpr baseExpr = case innerRefK of
                  Just FieldPerceus -> Just (baseExpr <> "." <> fInner <> ".as_ref().unwrap().downcast_ref::<" <> mapPrefix <> "Map>().unwrap()")
                  Nothing -> Just (baseExpr <> "." <> fInner <> ".as_ref().unwrap().unwrap_class::<" <> mapPrefix <> "Map>()")
                  _ -> Nothing
            in case lookupRecordFieldKind reuseContext.typedRecordLayouts outerRec.structName kOuter, lookupRecordRefFieldKind reuseContext.typedRecordLayouts outerRec.structName kOuter of
              Nothing, Nothing -> case innerRefK of
                Nothing ->
                  Tuple
                    ( "let " <> tag <> "_cow0: std::borrow::Cow<'_, crate::UnknownType> = { let __rb = " <> refE <> "; if let std::option::Option::Some(__rr) = purust_core::" <> outerRec.structName <> "::borrow_from_value(__rb) { std::borrow::Cow::Borrowed(__rr." <> fOuter <> ".as_ref().unwrap()) } else { __rb.__purust_dyn_borrow_slow(" <> show kOuter <> ") } }; "
                    <> "let " <> tag <> "_cow: std::borrow::Cow<'_, crate::UnknownType> = { let __rb = " <> tag <> "_cow0.as_ref(); if let std::option::Option::Some(__rr) = purust_core::" <> innerRec.structName <> "::borrow_from_value(__rb) { std::borrow::Cow::Borrowed(__rr." <> fInner <> ".as_ref().unwrap()) } else { __rb.__purust_dyn_borrow_slow(" <> show kInner <> ") } }; "
                    )
                    (tag <> "_cow.unwrap_class::<" <> mapPrefix <> "Map>()")
                Just FieldPerceus ->
                  Tuple
                    ( "let " <> tag <> "_cow0: std::borrow::Cow<'_, crate::UnknownType> = { let __rb = " <> refE <> "; if let std::option::Option::Some(__rr) = purust_core::" <> outerRec.structName <> "::borrow_from_value(__rb) { std::borrow::Cow::Borrowed(__rr." <> fOuter <> ".as_ref().unwrap()) } else { __rb.__purust_dyn_borrow_slow(" <> show kOuter <> ") } }; "
                    <> "let " <> tag <> "_fb_cow: std::borrow::Cow<'_, crate::UnknownType>; let " <> tag <> "_mref: &" <> mapPrefix <> "Map = { let __rb = " <> tag <> "_cow0.as_ref(); if let std::option::Option::Some(__rr) = purust_core::" <> innerRec.structName <> "::borrow_from_value(__rb) { __rr." <> fInner <> ".as_ref().unwrap().downcast_ref::<" <> mapPrefix <> "Map>().unwrap() } else { " <> tag <> "_fb_cow = __rb.__purust_dyn_borrow_slow(" <> show kInner <> "); " <> tag <> "_fb_cow.unwrap_class::<" <> mapPrefix <> "Map>() } }; "
                    )
                    (tag <> "_mref")
                _ -> Tuple ("let " <> tag <> " = " <> emitBoxed mapTy argAlive expr <> "; ") (tag <> ".as_ref()")
              Nothing, Just (FieldBoxedRecord childSn) | childSn == innerRec.structName, Just rd <- innerReadExpr ("__rr." <> fOuter <> ".as_deref().unwrap()") ->
                Tuple
                  ("let " <> tag <> "_fb_cow: std::borrow::Cow<'_, crate::UnknownType>; let " <> tag <> "_mref: &" <> mapPrefix <> "Map = { let __rb = " <> refE <> "; if let std::option::Option::Some(__rr) = purust_core::" <> outerRec.structName <> "::borrow_from_value(__rb) { " <> rd <> " } else { " <> tag <> "_fb_cow = std::borrow::Cow::Owned(__rb.__purust_dyn_borrow_slow(" <> show kOuter <> ").__purust_dyn_get_slow(" <> show kInner <> ")); " <> tag <> "_fb_cow.unwrap_class::<" <> mapPrefix <> "Map>() } }; ")
                  (tag <> "_mref")
              Just (FieldRecord childSn _ _), _ | childSn == innerRec.structName, Just rd <- innerReadExpr ("__rr." <> fOuter) ->
                Tuple
                  ("let " <> tag <> "_fb_cow: std::borrow::Cow<'_, crate::UnknownType>; let " <> tag <> "_mref: &" <> mapPrefix <> "Map = { let __rb = " <> refE <> "; if let std::option::Option::Some(__rr) = purust_core::" <> outerRec.structName <> "::borrow_from_value(__rb) { " <> rd <> " } else { " <> tag <> "_fb_cow = std::borrow::Cow::Owned(__rb.__purust_dyn_borrow_slow(" <> show kOuter <> ").__purust_dyn_get_slow(" <> show kInner <> ")); " <> tag <> "_fb_cow.unwrap_class::<" <> mapPrefix <> "Map>() } }; ")
                  (tag <> "_mref")
              _, _ -> Tuple ("let " <> tag <> " = " <> emitBoxed mapTy argAlive expr <> "; ") (tag <> ".as_ref()")
      _ -> Tuple ("let " <> tag <> " = " <> emitBoxed mapTy argAlive expr <> "; ") (tag <> ".as_ref()")
    emitBorrowedMap argAlive expr = emitBorrowedMapTag "__mk_m" argAlive expr
    emitBorrowedStr argAlive expr =
      let actualTy = inferTypeExpr currentMod aritiesMap globalClassFields bound expr
      in case stripCodegenWrappers expr of
        NeutralExpr (Lit (LitString s)) -> Tuple "" (rustStrLiteral s)
        NeutralExpr (Local (Just (Ident n)) _) ->
          let nSan = sanitizeIdent n
              localTy = fromMaybe Any (Map.lookup nSan bound)
          in if Set.member nSan reuseContext.borrowedStrVars then Tuple "" nSan
             else if unwrapType localTy == String then Tuple "" (nSan <> ".as_str()")
             else if codegenExprTypeWithValueEnums valueEnums currentMod false localTy == "crate::UnknownType" then Tuple "" (nSan <> ".unwrap_string_ref()")
             else Tuple ("let __mk_ks = " <> emitBoxed String argAlive expr <> "; ") "__mk_ks.as_str()"
        NeutralExpr (Accessor recBase (GetProp k))
          | not reuseContext.devMode
          , Just bNm <- localVarName recBase
          , Just dr <- Map.lookup bNm reuseContext.directRecPtrVars
          , Set.member k dr.fieldSet
          , isNothing (lookupRecordFieldKind reuseContext.typedRecordLayouts dr.structName k)
          , lookupRecordRefFieldKind reuseContext.typedRecordLayouts dr.structName k == Just FieldString ->
              Tuple "" (dr.ptrVar <> "." <> recordFieldIdent renames k <> ".as_str()")
        NeutralExpr (Accessor recBase (GetProp k))
          | not reuseContext.devMode
          , Just bNm <- localVarName recBase
          , Just dr <- Map.lookup bNm reuseContext.directRecPtrVars
          , Set.member k dr.fieldSet
          , isNothing (lookupRecordFieldKind reuseContext.typedRecordLayouts dr.structName k)
          , isNothing (lookupRecordRefFieldKind reuseContext.typedRecordLayouts dr.structName k) ->
              Tuple "" (dr.ptrVar <> "." <> recordFieldIdent renames k <> ".as_ref().unwrap().unwrap_string_ref()")
        NeutralExpr (Accessor recBase (GetProp k))
          | not reuseContext.devMode
          , Just bNm <- localVarName recBase
          , not (Map.member bNm reuseContext.unboxedVars)
          , not (Map.member bNm reuseContext.unboxedRecStateVars)
          , not (Map.member bNm reuseContext.directRecPtrVars)
          , not (Map.member bNm reuseContext.borrowedTupleVars)
          , not (Set.member bNm reuseContext.borrowedAdtVars)
          , not (Set.member bNm reuseContext.borrowedRcAdtVars)
          , not (Set.member bNm reuseContext.borrowedStrVars)
          , not (Set.member bNm reuseContext.stackStrVars)
          , not (Array.elem k [ "", "unwrap", "clone", "as_ref", "vals", "call" ])
          , recTy <- inferTypeExpr currentMod aritiesMap globalClassFields bound recBase
          , codegenExprTypeWithValueEnums valueEnums currentMod false recTy == "crate::UnknownType" ->
              let refE = if Set.member bNm reuseContext.borrowedRefValVars then bNm else "&(" <> bNm <> ")"
              in case closedRecordStruct reuseContext.typedRecordLayouts renames reuseContext.knownRecordShapes recTy of
                Just rec
                  | Set.member k rec.fieldSet
                  , isNothing (lookupRecordFieldKind reuseContext.typedRecordLayouts rec.structName k) ->
                      case lookupRecordRefFieldKind reuseContext.typedRecordLayouts rec.structName k of
                        Just FieldString ->
                          Tuple ("let __mk_ks_fb_cow: std::borrow::Cow<'_, crate::UnknownType>; let __mk_ks_ref: &str = { let __rb = " <> refE <> "; if let std::option::Option::Some(__rr) = purust_core::" <> rec.structName <> "::borrow_from_value(__rb) { __rr." <> recordFieldIdent renames k <> ".as_str() } else { __mk_ks_fb_cow = __rb.__purust_borrow_" <> fieldBase renames k <> "_slow(); __mk_ks_fb_cow.unwrap_string_ref() } }; ") "__mk_ks_ref"
                        Nothing ->
                          Tuple ("let __mk_kcow: std::borrow::Cow<'_, crate::UnknownType> = { let __rb = " <> refE <> "; if let std::option::Option::Some(__rr) = purust_core::" <> rec.structName <> "::borrow_from_value(__rb) { std::borrow::Cow::Borrowed(__rr." <> recordFieldIdent renames k <> ".as_ref().unwrap()) } else { __rb.__purust_borrow_" <> fieldBase renames k <> "_slow() } }; ") "__mk_kcow.unwrap_string_ref()"
                        _ ->
                          Tuple ("let __mk_kcow: std::borrow::Cow<'_, crate::UnknownType> = (" <> refE <> ").__purust_borrow_" <> fieldBase renames k <> "(); ") "__mk_kcow.unwrap_string_ref()"
                _ ->
                      Tuple ("let __mk_kcow: std::borrow::Cow<'_, crate::UnknownType> = (" <> refE <> ").__purust_borrow_" <> fieldBase renames k <> "(); ") "__mk_kcow.unwrap_string_ref()"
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
          , not (Map.member bNm reuseContext.stackListParams)
          , not (Map.member bNm reuseContext.unboxedVars)
          , Just bTy <- Map.lookup bNm bound ->
              let modName = case mbMod of
                    Just (ModuleName mn) -> String.replaceAll (Pattern ".") (Replacement "_") mn
                    Nothing -> currentMod
                  baseEnumName = if modName == currentMod then "crate::" <> sanitizeIdent tyNameStr else "Purs_" <> modName <> "::" <> sanitizeIdent tyNameStr
                  enumName = arenaEnumForVar reuseContext.activeArena bNm baseEnumName
                  cName = sanitizeIdent ctorName
                  ctorFqn = modName <> "_" <> cName
                  fieldTy = case Map.lookup ctorFqn aritiesMap of
                    Just cTy -> fromMaybe Any (Array.index (extractAllArgTypes cTy) fieldIdx)
                    Nothing -> Any
                  fieldRepr = codegenExprTypeWithValueEnums valueEnums currentMod false fieldTy
                  bRepr = codegenExprTypeWithValueEnums valueEnums currentMod false bTy
                  isRc = bRepr == ("std::rc::Rc<" <> baseEnumName <> ">")
                  isBorrowed = Set.member bNm reuseContext.borrowedAdtVars || isArenaLocalVar reuseContext.activeArena bNm || isArenaRcInVar reuseContext.activeArena bNm
                  isBorrowedRc = Set.member bNm reuseContext.borrowedRcAdtVars
                  fExpr = if fieldRepr == "purust_core::PursString" || fieldRepr == "String" then "(&**__f)"
                          else if fieldRepr == "crate::UnknownType" || fieldRepr == "purust_core::Value" then "__f.unwrap_string_ref()"
                          else ""
              in if fExpr /= "" && not (modName == "Data_Map_Internal" && tyNameStr == "Map") && (isRc || isBorrowed || isBorrowedRc) then
                   let matchArgs = String.joinWith ", " (map (\idx -> if idx == fieldIdx then "ref __f" else "_") (Array.range 0 fieldIdx)) <> ", .."
                       baseRef = if isBorrowed then bNm else "(" <> bNm <> ").as_ref()"
                   in Tuple "" ("{ match " <> baseRef <> " { " <> enumName <> "::" <> cName <> "(" <> matchArgs <> ") => " <> fExpr <> ", _ => unreachable!() } }")
                 else if unwrapType actualTy == String then
                   Tuple ("let __mk_ks = " <> emitBoxed String argAlive expr <> "; ") "__mk_ks.as_str()"
                 else
                   Tuple ("let __mk_ks = " <> emitBoxed Any argAlive expr <> "; ") "__mk_ks.unwrap_string_ref()"
        _ ->
          if unwrapType actualTy == String then
            Tuple ("let __mk_ks = " <> emitBoxed String argAlive expr <> "; ") "__mk_ks.as_str()"
          else
            Tuple ("let __mk_ks = " <> emitBoxed Any argAlive expr <> "; ") "__mk_ks.unwrap_string_ref()"
    valueCmpFor :: KeyOrd -> String
    valueCmpFor OrdInt = mapPrefix <> "__purust_cmp_val_int"
    valueCmpFor OrdString = mapPrefix <> "__purust_cmp_val_str"
    valueCmpFor OrdNumber = mapPrefix <> "__purust_cmp_val_num"
    valueCmpFor (OrdTuple ka kb) = "|__a: &crate::UnknownType, __b: &crate::UnknownType| " <> keyOrdValueCmpBody tupleRust 0 (OrdTuple ka kb) "__a" "__b"
    emitOrdValueCmp :: Maybe KeyOrd -> NeutralExpr -> Set.Set String -> { bind :: String, ref :: String, keepExisting :: String }
    emitOrdValueCmp mbKind ordExpr restAlive = case mbKind of
      Just kind -> { bind: "let __mk_cmp = " <> valueCmpFor kind <> "; ", ref: "&__mk_cmp", keepExisting: "true" }
      Nothing ->
        let ordCode = emitBoxed ordTy restAlive ordExpr
        in { bind: "let __mk_ord = " <> ordCode <> "; let __mk_cmp = " <> mapPrefix <> "__purust_map_ord_cmp(&__mk_ord); ", ref: "&__mk_cmp", keepExisting: "false" }
    emitFnValueCmp :: Maybe KeyOrd -> NeutralExpr -> Set.Set String -> { bind :: String, ref :: String, keepExisting :: String }
    emitFnValueCmp mbKind cmpExpr restAlive = case mbKind of
      Just kind -> { bind: "let __mk_cmp = " <> valueCmpFor kind <> "; ", ref: "&__mk_cmp", keepExisting: "true" }
      Nothing ->
        let cmpCode = emitBoxed cmpFnTy restAlive cmpExpr
        in { bind: "let __mk_cmp = " <> mapPrefix <> "__purust_map_fn_cmp(" <> cmpCode <> "); ", ref: "&__mk_cmp", keepExisting: "false" }
    emitBorrowedKeyAndCmp :: Maybe KeyOrd -> NeutralExpr -> NeutralExpr -> Set.Set String -> { bind :: String, cmpExpr :: String, keyRef :: String }
    emitBorrowedKeyAndCmp mbKind ordExpr keyExpr afterKeyAlive = case mbKind of
      Just OrdInt ->
        let kCode = emitBoxed Int afterKeyAlive keyExpr
        in { bind: "let __mk_k: i64 = " <> kCode <> "; ", cmpExpr: mapPrefix <> "__purust_cmp_key_int", keyRef: "&__mk_k" }
      Just OrdString ->
        let Tuple kBind kRef = emitBorrowedStr afterKeyAlive keyExpr
        in { bind: kBind, cmpExpr: mapPrefix <> "__purust_cmp_key_str", keyRef: kRef }
      Just OrdNumber ->
        let kCode = emitBoxed Number afterKeyAlive keyExpr
        in { bind: "let __mk_k: f64 = " <> kCode <> "; ", cmpExpr: mapPrefix <> "__purust_cmp_key_num", keyRef: "&__mk_k" }
      Just (OrdTuple ka kb) ->
        case extractTupleCtorArgs currentMod keyExpr of
          Just (Tuple e0 e1) ->
            let part0 = emitStackTupleKeyPart tupleRust emitBoxed ka "__mk_k0" "__k.0" "__b0" (Set.union afterKeyAlive (freeVariables e1)) e0
                part1 = emitStackTupleKeyPart tupleRust emitBoxed kb "__mk_k1" "__k.1" "__b1" afterKeyAlive e1
                cmpS = if ka == OrdInt && kb == OrdInt then mapPrefix <> "__purust_cmp_key_pair_int" else "|__k: &(" <> part0.tyStr <> ", " <> part1.tyStr <> "), __mk: &crate::UnknownType| { let " <> tupleRust <> "::Tuple(ref __b0, ref __b1) = *__mk.unwrap_class::<" <> tupleRust <> ">(); (" <> part0.cmpExpr <> ").then_with(|| " <> part1.cmpExpr <> ") }"
            in { bind: part0.bind <> part1.bind <> "let __mk_kt = (__mk_k0, __mk_k1); ", cmpExpr: cmpS, keyRef: "&__mk_kt" }
          Nothing ->
            case ka, kb, localVarName keyExpr >>= \nm -> map (Tuple nm) (Map.lookup nm reuseContext.unboxedVars) of
              OrdInt, OrdInt, Just (Tuple nm (UnboxedTuple Int Int)) ->
                { bind: "", cmpExpr: mapPrefix <> "__purust_cmp_key_pair_int", keyRef: "&" <> nm }
              _, _, _ ->
                let cmpS = "|__k: &" <> tupleRust <> ", __mk: &crate::UnknownType| " <> keyOrdTupleRefCmpBody tupleRust ka kb "__k" "__mk"
                in case localVarName keyExpr of
                  Just nm | Set.member nm reuseContext.borrowedAdtVars ->
                    { bind: "", cmpExpr: cmpS, keyRef: nm }
                  _ ->
                    let kCode = emitBoxed tupleTy afterKeyAlive keyExpr
                    in { bind: "let __mk_kt = " <> kCode <> "; ", cmpExpr: cmpS, keyRef: "__mk_kt.as_ref()" }
      Nothing ->
        let ordCode = emitBoxed ordTy (Set.union afterKeyAlive (freeVariables keyExpr)) ordExpr
            kCode = emitBoxed Any afterKeyAlive keyExpr
        in { bind: "let __mk_ord = " <> ordCode <> "; let __mk_cmp = " <> mapPrefix <> "__purust_map_ord_cmp(&__mk_ord); let __mk_k = " <> kCode <> "; ", cmpExpr: "__mk_cmp", keyRef: "&__mk_k" }
    emitStackTupleInsertKey :: KeyOrd -> KeyOrd -> Set.Set String -> NeutralExpr -> Maybe { bind :: String, cmpExpr :: String, keyRef :: String, mkKeyExpr :: String }
    emitStackTupleInsertKey ka kb afterKeyAlive keyExpr =
      let boxPart kind fieldExpr = case kind of
            OrdInt -> "crate::mk_int(" <> fieldExpr <> ")"
            OrdNumber -> "purust_core::Value::Number(" <> fieldExpr <> ")"
            OrdString -> "purust_core::Value::SharedString(" <> fieldExpr <> ".clone())"
            _ -> fieldExpr <> ".clone()"
      in case extractTupleCtorArgs currentMod keyExpr of
        Just (Tuple e0 e1) ->
          let part0 = emitStackTupleKeyPart tupleRust emitBoxed ka "__mk_k0" "__k.0" "__b0" (Set.union afterKeyAlive (freeVariables e1)) e0
              part1 = emitStackTupleKeyPart tupleRust emitBoxed kb "__mk_k1" "__k.1" "__b1" afterKeyAlive e1
              cmpS = if ka == OrdInt && kb == OrdInt then mapPrefix <> "__purust_cmp_key_pair_int" else "|__k: &(" <> part0.tyStr <> ", " <> part1.tyStr <> "), __mk: &crate::UnknownType| { let " <> tupleRust <> "::Tuple(ref __b0, ref __b1) = *__mk.unwrap_class::<" <> tupleRust <> ">(); (" <> part0.cmpExpr <> ").then_with(|| " <> part1.cmpExpr <> ") }"
              mkKey = "&|| purust_core::Value::box_shared(std::rc::Rc::new(" <> tupleRust <> "::Tuple(" <> boxPart ka "__mk_kt.0" <> ", " <> boxPart kb "__mk_kt.1" <> ")))"
          in Just { bind: part0.bind <> part1.bind <> "let __mk_kt = (__mk_k0, __mk_k1); ", cmpExpr: cmpS, keyRef: "&__mk_kt", mkKeyExpr: mkKey }
        Nothing -> case ka, kb, localVarName keyExpr >>= \nm -> map (Tuple nm) (Map.lookup nm reuseContext.unboxedVars) of
          OrdInt, OrdInt, Just (Tuple nm (UnboxedTuple Int Int)) ->
            let mkKey = "&|| purust_core::Value::box_shared(std::rc::Rc::new(" <> tupleRust <> "::Tuple(crate::mk_int(__mk_kt.0), crate::mk_int(__mk_kt.1))))"
            in Just { bind: "let __mk_kt: (i64, i64) = " <> nm <> "; ", cmpExpr: mapPrefix <> "__purust_cmp_key_pair_int", keyRef: "&__mk_kt", mkKeyExpr: mkKey }
          _, _, _ -> Nothing
    emitPairIntKey :: Set.Set String -> NeutralExpr -> { bind :: String, pairExpr :: String }
    emitPairIntKey afterKeyAlive keyExpr = case extractTupleCtorArgs currentMod keyExpr of
      Just (Tuple e0 e1) ->
        let k0 = emitBoxed Int (Set.union afterKeyAlive (freeVariables e1)) e0
            k1 = emitBoxed Int afterKeyAlive e1
        in { bind: "let __mk_p0: i64 = " <> k0 <> "; let __mk_p1: i64 = " <> k1 <> "; ", pairExpr: "(__mk_p0, __mk_p1)" }
      Nothing -> case localVarName keyExpr of
        Just nm | Map.lookup nm reuseContext.unboxedVars == Just (UnboxedTuple Int Int) ->
          { bind: "", pairExpr: nm }
        Just nm | Set.member nm reuseContext.borrowedAdtVars ->
          { bind: "", pairExpr: "{ let " <> tupleRust <> "::Tuple(ref __p0, ref __p1) = *" <> nm <> "; (__p0.unwrap_int(), __p1.unwrap_int()) }" }
        Just nm | Just ty <- Map.lookup nm bound
                , codegenExprTypeWithValueEnums valueEnums currentMod false ty == "crate::UnknownType" ->
          { bind: "", pairExpr: "{ let " <> tupleRust <> "::Tuple(ref __p0, ref __p1) = *" <> nm <> ".unwrap_class::<" <> tupleRust <> ">(); (__p0.unwrap_int(), __p1.unwrap_int()) }" }
        _ ->
          let kCode = emitBoxed tupleTy afterKeyAlive keyExpr
          in { bind: "let __mk_pt = " <> kCode <> "; ", pairExpr: "{ let " <> tupleRust <> "::Tuple(ref __p0, ref __p1) = *__mk_pt.as_ref(); (__p0.unwrap_int(), __p1.unwrap_int()) }" }
    retMap code = Just (boxUnbox renames valueEnums globalClassFields currentMod appTy mapTy code)
    retMaybe code = Just (boxUnbox renames valueEnums globalClassFields currentMod appTy maybeTy code)
    retBool code = Just (boxUnbox renames valueEnums globalClassFields currentMod appTy Boolean code)
    emitCombine combineExpr restAlive = case directCallName currentMod combineExpr of
      Just "Data_Semiring_intAdd" ->
        { bind: "", ref: "&|__a: crate::UnknownType, __b: crate::UnknownType| crate::mk_int(((__a.unwrap_int() as i32).wrapping_add(__b.unwrap_int() as i32)) as i64)" }
      _ -> case extractDirectAbsParams 2 combineExpr of
        Just (Tuple [ p0, p1 ] cBody) ->
          let cArgTys = extractAllArgTypes (inferTypeExpr currentMod aritiesMap globalClassFields bound combineExpr)
              p0Ty = fromMaybe Any (Array.index cArgTys 0)
              p1Ty = fromMaybe Any (Array.index cArgTys 1)
              b0 = if p0 /= "_" then Map.insert p0 p0Ty bound else bound
              cBound = if p1 /= "_" then Map.insert p1 p1Ty b0 else b0
              outerFree = Set.delete p1 (Set.delete p0 (freeVariables cBody))
              cAlive = Set.delete p1 (Set.delete p0 (Set.union restAlive outerFree))
              bind0 = if p0 /= "_" then "let mut " <> p0 <> " = " <> boxUnbox renames valueEnums globalClassFields currentMod p0Ty Any "__a" <> "; " else "drop(__a); "
              bind1 = if p1 /= "_" then "let mut " <> p1 <> " = " <> boxUnbox renames valueEnums globalClassFields currentMod p1Ty Any "__b" <> "; " else "drop(__b); "
              bodyRaw = emitExpr renames valueEnums currentMod allZeroArity reuseContext Nothing aritiesMap globalClassFields cBound cAlive false cBody
              bodyTy = inferTypeExpr currentMod aritiesMap globalClassFields cBound cBody
              bodyCode = boxUnbox renames valueEnums globalClassFields currentMod Any bodyTy bodyRaw
          in { bind: "", ref: "&|__a: crate::UnknownType, __b: crate::UnknownType| -> crate::UnknownType { " <> bind0 <> bind1 <> bodyCode <> " }" }
        _ ->
          let fCode = emitBoxed combineTy restAlive combineExpr
          in { bind: "let __mk_f = " <> fCode <> "; ", ref: "&|__a, __b| __mk_f(__a, __b)" }
    onlyStrBorrowUses targetVar = go
      where
      go e = case stripCodegenWrappers e of
        NeutralExpr (App f as)
          | directCallName currentMod f == Just "Data_String_CodeUnits_length"
          , [ a0 ] <- NonEmptyArray.toArray as
          , localVarName a0 == Just targetVar -> true
        NeutralExpr (PrimOp (Op2 (OpStringOrd _) a b)) ->
          (localVarName a == Just targetVar || go a) && (localVarName b == Just targetVar || go b)
        NeutralExpr (Local mbId lvl) ->
          let nm = case mbId of
                Just (Ident n) -> sanitizeIdent n
                Nothing -> "lvl_" <> show (unwrap lvl)
          in nm /= targetVar
        _ -> Array.all go (exprChildren e)
    unboxValRef ty refExpr = case unwrapType ty of
      Int -> "(" <> refExpr <> ").unwrap_int()"
      Number -> "(" <> refExpr <> ").unwrap_number()"
      Boolean -> "(" <> refExpr <> ").unwrap_bool()"
      Char -> "(" <> refExpr <> ").unwrap_char()"
      _ -> boxUnbox renames valueEnums globalClassFields currentMod ty Any ("(" <> refExpr <> ").clone()")
    emitPredClosure predExpr predAlive = case extractDirectAbsParams 2 predExpr of
      Just (Tuple [ kP, vP ] pBody) ->
        let pArgTys = extractAllArgTypes (inferTypeExpr currentMod aritiesMap globalClassFields bound predExpr)
            kTy = fromMaybe Any (Array.index pArgTys 0)
            vTy = fromMaybe Any (Array.index pArgTys 1)
            borrowKey = kP /= "_" && unwrapType kTy == String && onlyStrBorrowUses kP pBody
            kBoundTy = if borrowKey then Any else kTy
            b0 = if kP /= "_" then Map.insert kP kBoundTy bound else bound
            pBound = if vP /= "_" then Map.insert vP vTy b0 else b0
            outerFree = Set.delete vP (Set.delete kP (freeVariables pBody))
            pAlive = Set.delete vP (Set.delete kP (Set.union predAlive outerFree))
            bindK = if kP == "_" then ""
                    else if borrowKey then "let " <> kP <> " = __k; "
                    else "let mut " <> kP <> " = " <> unboxValRef kTy "__k" <> "; "
            bindV = if vP == "_" then "" else "let mut " <> vP <> " = " <> unboxValRef vTy "__v" <> "; "
            pReuse = if borrowKey then reuseContext { borrowedRefValVars = Set.insert kP reuseContext.borrowedRefValVars } else reuseContext
            bodyRaw = emitExpr renames valueEnums currentMod allZeroArity pReuse Nothing aritiesMap globalClassFields pBound pAlive false pBody
            bodyTy = inferTypeExpr currentMod aritiesMap globalClassFields pBound pBody
            bodyCode = boxUnbox renames valueEnums globalClassFields currentMod Boolean bodyTy bodyRaw
        in { bind: "", fn: "|__k: &crate::UnknownType, __v: &crate::UnknownType| -> bool { " <> bindK <> bindV <> bodyCode <> " }" }
      _ ->
        let pCode = emitBoxed predTy predAlive predExpr
        in { bind: "let __mk_p = " <> pCode <> "; ", fn: "|__k: &crate::UnknownType, __v: &crate::UnknownType| __mk_p(__k.clone(), __v.clone())" }
    streamFreeVars :: MapStream -> Set.Set String
    streamFreeVars = case _ of
      StreamLeaf e -> freeVariables e
      StreamFromArray r -> Set.union (freeVariables r.ord) (freeVariables r.arr)
      StreamFromArrayWith r -> Set.unions [ freeVariables r.ord, freeVariables r.combine, freeVariables r.arr ]
      StreamSetFromArray r -> Set.union (freeVariables r.ord) (freeVariables r.arr)
      StreamUnion r -> Set.unions [ freeVariables r.ord, streamFreeVars r.left, streamFreeVars r.right ]
      StreamUnionWith r -> Set.unions [ freeVariables r.ord, freeVariables r.combine, streamFreeVars r.left, streamFreeVars r.right ]
      StreamUnsafeUnionWith r -> Set.unions [ freeVariables r.cmpFn, freeVariables r.combine, streamFreeVars r.left, streamFreeVars r.right ]
      StreamIntersection r -> Set.unions [ freeVariables r.ord, streamFreeVars r.left, streamFreeVars r.right ]
      StreamIntersectionWith r -> Set.unions [ freeVariables r.ord, freeVariables r.combine, streamFreeVars r.left, streamFreeVars r.right ]
      StreamUnsafeIntersectionWith r -> Set.unions [ freeVariables r.cmpFn, freeVariables r.combine, streamFreeVars r.left, streamFreeVars r.right ]
      StreamDifference r -> Set.unions [ freeVariables r.ord, streamFreeVars r.left, streamFreeVars r.right ]
      StreamUnsafeDifference r -> Set.unions [ freeVariables r.cmpFn, streamFreeVars r.left, streamFreeVars r.right ]
      StreamFilterWithKey r -> Set.union (freeVariables r.pred) (streamFreeVars r.source)
    emitMapStreamToVec :: Set.Set String -> MapStream -> String
    emitMapStreamToVec stAlive = case _ of
      StreamLeaf mp ->
        let Tuple mBind mRef = emitBorrowedMapTag "__ms_m" stAlive mp
        in "{ " <> mBind <> mapPrefix <> "__purust_map_flatten_to_vec(" <> mRef <> ") }"
      StreamFromArray { ord, keyKind, arr } -> case keyKind of
        Just OrdInt ->
          let aCode = emitBoxed Any stAlive arr
          in "{ let __ms_arr = " <> aCode <> "; " <> mapPrefix <> "__purust_map_vec_from_array_int(&__ms_arr) }"
        _ ->
          let cmp = emitOrdValueCmp keyKind ord (Set.union stAlive (freeVariables arr))
              aCode = emitBoxed Any stAlive arr
          in "{ " <> cmp.bind <> "let __ms_arr = " <> aCode <> "; " <> mapPrefix <> "__purust_map_vec_from_array_by(" <> cmp.ref <> ", &__ms_arr) }"
      StreamFromArrayWith { ord, keyKind, combine, arr } -> case keyKind of
        Just OrdString ->
          let combFree = freeVariables combine
              comb = emitCombine combine (Set.union stAlive (freeVariables arr))
              aCode = emitBoxed Any (Set.union stAlive combFree) arr
          in "{ " <> comb.bind <> "let __ms_arr = " <> aCode <> "; " <> mapPrefix <> "__purust_map_vec_from_array_with_str(" <> comb.ref <> ", &__ms_arr) }"
        _ ->
          let combFree = freeVariables combine
              cmp = emitOrdValueCmp keyKind ord (Set.unions [ stAlive, combFree, freeVariables arr ])
              comb = emitCombine combine (Set.union stAlive (freeVariables arr))
              aCode = emitBoxed Any (Set.union stAlive combFree) arr
          in "{ " <> cmp.bind <> comb.bind <> "let __ms_arr = " <> aCode <> "; " <> mapPrefix <> "__purust_map_vec_from_array_with_by(" <> cmp.ref <> ", " <> comb.ref <> ", &__ms_arr) }"
      StreamSetFromArray { ord, keyKind, arr } -> case keyKind of
        Just OrdInt ->
          let aCode = emitBoxed Any stAlive arr
          in "{ let __ms_arr = " <> aCode <> "; " <> mapPrefix <> "__purust_set_vec_from_array_int(&__ms_arr) }"
        _ ->
          let cmp = emitOrdValueCmp keyKind ord (Set.union stAlive (freeVariables arr))
              aCode = emitBoxed Any stAlive arr
          in "{ " <> cmp.bind <> "let __ms_arr = " <> aCode <> "; " <> mapPrefix <> "__purust_set_vec_from_array_by(" <> cmp.ref <> ", &__ms_arr) }"
      StreamUnion { ord, keyKind, left, right } ->
        let cmp = emitOrdValueCmp keyKind ord (Set.unions [ stAlive, streamFreeVars left, streamFreeVars right ])
            lVec = emitMapStreamToVec (Set.union stAlive (streamFreeVars right)) left
            rVec = emitMapStreamToVec stAlive right
        in "{ " <> cmp.bind <> "let __ms_l = " <> lVec <> "; let __ms_r = " <> rVec <> "; " <> mapPrefix <> "__purust_map_vec_union(" <> cmp.ref <> ", " <> cmp.keepExisting <> ", __ms_l, __ms_r) }"
      StreamUnionWith { ord, keyKind, combine, left, right } ->
        let combFree = freeVariables combine
            cmp = emitOrdValueCmp keyKind ord (Set.unions [ stAlive, combFree, streamFreeVars left, streamFreeVars right ])
            comb = emitCombine combine (Set.unions [ stAlive, streamFreeVars left, streamFreeVars right ])
            lVec = emitMapStreamToVec (Set.unions [ stAlive, combFree, streamFreeVars right ]) left
            rVec = emitMapStreamToVec (Set.union stAlive combFree) right
        in "{ " <> cmp.bind <> comb.bind <> "let __ms_l = " <> lVec <> "; let __ms_r = " <> rVec <> "; " <> mapPrefix <> "__purust_map_vec_union_with(" <> cmp.ref <> ", " <> comb.ref <> ", " <> cmp.keepExisting <> ", __ms_l, __ms_r) }"
      StreamUnsafeUnionWith { cmpFn, keyKind, combine, left, right } ->
        let combFree = freeVariables combine
            cmp = emitFnValueCmp keyKind cmpFn (Set.unions [ stAlive, combFree, streamFreeVars left, streamFreeVars right ])
            comb = emitCombine combine (Set.unions [ stAlive, streamFreeVars left, streamFreeVars right ])
            lVec = emitMapStreamToVec (Set.unions [ stAlive, combFree, streamFreeVars right ]) left
            rVec = emitMapStreamToVec (Set.union stAlive combFree) right
        in "{ " <> cmp.bind <> comb.bind <> "let __ms_l = " <> lVec <> "; let __ms_r = " <> rVec <> "; " <> mapPrefix <> "__purust_map_vec_union_with(" <> cmp.ref <> ", " <> comb.ref <> ", " <> cmp.keepExisting <> ", __ms_l, __ms_r) }"
      StreamIntersection { ord, keyKind, left, right } ->
        let cmp = emitOrdValueCmp keyKind ord (Set.unions [ stAlive, streamFreeVars left, streamFreeVars right ])
            lVec = emitMapStreamToVec (Set.union stAlive (streamFreeVars right)) left
            rVec = emitMapStreamToVec stAlive right
        in "{ " <> cmp.bind <> "let __ms_l = " <> lVec <> "; let __ms_r = " <> rVec <> "; " <> mapPrefix <> "__purust_map_vec_intersection(" <> cmp.ref <> ", __ms_l, __ms_r) }"
      StreamIntersectionWith { ord, keyKind, combine, left, right } ->
        let combFree = freeVariables combine
            cmp = emitOrdValueCmp keyKind ord (Set.unions [ stAlive, combFree, streamFreeVars left, streamFreeVars right ])
            comb = emitCombine combine (Set.unions [ stAlive, streamFreeVars left, streamFreeVars right ])
            lVec = emitMapStreamToVec (Set.unions [ stAlive, combFree, streamFreeVars right ]) left
            rVec = emitMapStreamToVec (Set.union stAlive combFree) right
        in "{ " <> cmp.bind <> comb.bind <> "let __ms_l = " <> lVec <> "; let __ms_r = " <> rVec <> "; " <> mapPrefix <> "__purust_map_vec_intersection_with(" <> cmp.ref <> ", " <> comb.ref <> ", __ms_l, __ms_r) }"
      StreamUnsafeIntersectionWith { cmpFn, keyKind, combine, left, right } ->
        let combFree = freeVariables combine
            cmp = emitFnValueCmp keyKind cmpFn (Set.unions [ stAlive, combFree, streamFreeVars left, streamFreeVars right ])
            comb = emitCombine combine (Set.unions [ stAlive, streamFreeVars left, streamFreeVars right ])
            lVec = emitMapStreamToVec (Set.unions [ stAlive, combFree, streamFreeVars right ]) left
            rVec = emitMapStreamToVec (Set.union stAlive combFree) right
        in "{ " <> cmp.bind <> comb.bind <> "let __ms_l = " <> lVec <> "; let __ms_r = " <> rVec <> "; " <> mapPrefix <> "__purust_map_vec_intersection_with(" <> cmp.ref <> ", " <> comb.ref <> ", __ms_l, __ms_r) }"
      StreamDifference { ord, keyKind, left, right } ->
        let cmp = emitOrdValueCmp keyKind ord (Set.unions [ stAlive, streamFreeVars left, streamFreeVars right ])
            lVec = emitMapStreamToVec (Set.union stAlive (streamFreeVars right)) left
            rVec = emitMapStreamToVec stAlive right
        in "{ " <> cmp.bind <> "let __ms_l = " <> lVec <> "; let __ms_r = " <> rVec <> "; " <> mapPrefix <> "__purust_map_vec_difference(" <> cmp.ref <> ", __ms_l, __ms_r) }"
      StreamUnsafeDifference { cmpFn, keyKind, left, right } ->
        let cmp = emitFnValueCmp keyKind cmpFn (Set.unions [ stAlive, streamFreeVars left, streamFreeVars right ])
            lVec = emitMapStreamToVec (Set.union stAlive (streamFreeVars right)) left
            rVec = emitMapStreamToVec stAlive right
        in "{ " <> cmp.bind <> "let __ms_l = " <> lVec <> "; let __ms_r = " <> rVec <> "; " <> mapPrefix <> "__purust_map_vec_difference(" <> cmp.ref <> ", __ms_l, __ms_r) }"
      StreamFilterWithKey { pred, source } ->
        let srcVec = emitMapStreamToVec (Set.union stAlive (freeVariables pred)) source
            p = emitPredClosure pred stAlive
        in "{ let mut __ms_v = " <> srcVec <> "; " <> p.bind <> "let __ms_pred = " <> p.fn <> "; __ms_v.retain(|(__k, __v)| __ms_pred(__k, __v)); __ms_v }"
    emitPredStrClosure predExpr predAlive = case extractDirectAbsParams 2 predExpr of
      Just (Tuple [ kP, vP ] pBody) ->
        let pArgTys = extractAllArgTypes (inferTypeExpr currentMod aritiesMap globalClassFields bound predExpr)
            kTy = fromMaybe Any (Array.index pArgTys 0)
            vTy = fromMaybe Any (Array.index pArgTys 1)
            borrowKey = kP /= "_" && (unwrapType kTy == String || unwrapType kTy == Any)
              && (onlyStrBorrowUses kP pBody || strVarIsBorrowSafe currentMod aritiesMap reuseContext.strBorrowFns Nothing kP pBody)
            b0 = if kP /= "_" then Map.insert kP (if borrowKey then String else kTy) bound else bound
            pBound = if vP /= "_" then Map.insert vP vTy b0 else b0
            pReuse = if borrowKey then reuseContext { borrowedStrVars = Set.insert kP reuseContext.borrowedStrVars } else reuseContext
            outerFree = Set.delete vP (Set.delete kP (freeVariables pBody))
            pAlive = Set.delete vP (Set.delete kP (Set.union predAlive outerFree))
            bindK = if kP == "_" then ""
                    else if borrowKey then "let " <> kP <> ": &str = __k; "
                    else if unwrapType kTy == String then "let mut " <> kP <> ": purust_core::PursString = purust_core::PursString::from_str_slice(__k); "
                    else "let mut " <> kP <> " = " <> boxUnbox renames valueEnums globalClassFields currentMod kTy Any "purust_core::Value::String(__k.to_owned())" <> "; "
            bindV = if vP == "_" then "" else "let mut " <> vP <> " = " <> unboxValRef vTy "__v" <> "; "
            bodyRaw = emitExpr renames valueEnums currentMod allZeroArity pReuse Nothing aritiesMap globalClassFields pBound pAlive false pBody
            bodyTy = inferTypeExpr currentMod aritiesMap globalClassFields pBound pBody
            bodyCode = boxUnbox renames valueEnums globalClassFields currentMod Boolean bodyTy bodyRaw
        in { bind: "", fn: "|__k: &str, __v: &crate::UnknownType| -> bool { " <> bindK <> bindV <> bodyCode <> " }" }
      _ ->
        let pCode = emitBoxed predTy predAlive predExpr
        in { bind: "let __mk_p = " <> pCode <> "; ", fn: "|__k: &str, __v: &crate::UnknownType| __mk_p(purust_core::Value::String(__k.to_owned()), __v.clone())" }
    emitMapStreamToStrHm :: Set.Set String -> MapStream -> String
    emitMapStreamToStrHm stAlive = case _ of
      StreamFromArray { arr } ->
        let aCode = emitBoxed Any stAlive arr
        in "{ let __ms_arr = " <> aCode <> "; " <> mapPrefix <> "__purust_strhm_from_array(&__ms_arr) }"
      StreamFromArrayWith { combine, arr } ->
        let combFree = freeVariables combine
            comb = emitCombine combine (Set.union stAlive (freeVariables arr))
            aCode = emitBoxed Any (Set.union stAlive combFree) arr
        in "{ " <> comb.bind <> "let __ms_arr = " <> aCode <> "; " <> mapPrefix <> "__purust_strhm_from_array_with(" <> comb.ref <> ", &__ms_arr) }"
      StreamUnion { left, right } ->
        let lHm = emitMapStreamToStrHm (Set.union stAlive (streamFreeVars right)) left
            rHm = emitMapStreamToStrHm stAlive right
        in "{ let __ms_l = " <> lHm <> "; let __ms_r = " <> rHm <> "; " <> mapPrefix <> "__purust_strhm_union(__ms_l, __ms_r) }"
      StreamUnionWith { combine, left, right } ->
        let assocCommOp e = case directCallName currentMod e of
              Just "Data_Semiring_intAdd" -> Just "add"
              Just "Data_Int_Bits_xor" -> Just "xor"
              Just "Data_Int_Bits_or" -> Just "or"
              Just "Data_Int_Bits_and" -> Just "and"
              _ -> case extractDirectAbsParams 2 e of
                Just (Tuple [ p0, p1 ] cBody) -> case stripCodegenWrappers cBody of
                  NeutralExpr (PrimOp (Op2 op a b))
                    | (localVarName a == Just p0 && localVarName b == Just p1)
                      || (localVarName a == Just p1 && localVarName b == Just p0) ->
                        case op of
                          OpIntNum OpAdd -> Just "add"
                          OpIntBitXor -> Just "xor"
                          OpIntBitOr -> Just "or"
                          OpIntBitAnd -> Just "and"
                          _ -> Nothing
                  _ -> Nothing
                _ -> Nothing
        in case right, assocCommOp combine of
          StreamFromArrayWith { combine: rComb, arr }, Just op | assocCommOp rComb == Just op ->
            let combFree = freeVariables combine
                comb = emitCombine combine (Set.unions [ stAlive, streamFreeVars left, freeVariables arr ])
                lHm = emitMapStreamToStrHm (Set.unions [ stAlive, combFree, freeVariables arr ]) left
                aCode = emitBoxed Any (Set.union stAlive combFree) arr
            in "{ " <> comb.bind <> "let __ms_l = " <> lHm <> "; let __ms_arr = " <> aCode <> "; " <> mapPrefix <> "__purust_strhm_extend_array_with(" <> comb.ref <> ", __ms_l, &__ms_arr) }"
          _, _ ->
            let combFree = freeVariables combine
                comb = emitCombine combine (Set.unions [ stAlive, streamFreeVars left, streamFreeVars right ])
                lHm = emitMapStreamToStrHm (Set.unions [ stAlive, combFree, streamFreeVars right ]) left
                rHm = emitMapStreamToStrHm (Set.union stAlive combFree) right
            in "{ " <> comb.bind <> "let __ms_l = " <> lHm <> "; let __ms_r = " <> rHm <> "; " <> mapPrefix <> "__purust_strhm_union_with(" <> comb.ref <> ", __ms_l, __ms_r) }"
      StreamFilterWithKey { pred, source } ->
        let srcHm = emitMapStreamToStrHm (Set.union stAlive (freeVariables pred)) source
            p = emitPredStrClosure pred stAlive
        in "{ let mut __ms_m = " <> srcHm <> "; " <> p.bind <> "let __ms_pred = " <> p.fn <> "; __ms_m.retain(|__k, __v| __ms_pred(__k.as_str(), __v)); __ms_m }"
      _ -> "unreachable!()"
    emitMapFoldCall = if not hasMapAdt then Nothing else
      let matchFoldMethod = case stripCodegenWrappers fn, argsArr of
            NeutralExpr (Accessor foldDict (GetProp propName)), [ stepFn, initExpr, srcExpr ]
              | (propName == "foldl" && (directCallName currentMod foldDict == Just "Data_Set_foldableSet" || directCallName currentMod foldDict == Just "Data_Map_Internal_foldableMap"))
                || (propName == "foldlWithIndex" && directCallName currentMod foldDict == Just "Data_Map_Internal_foldableWithIndexMap") ->
                  Just { foldDict, isWithIdx: propName == "foldlWithIndex", stepFn, initExpr, srcExpr }
            _, [ foldDict, stepFn, initExpr, srcExpr ]
              | (directCallName currentMod fn == Just "Data_Foldable_foldl" && (directCallName currentMod foldDict == Just "Data_Set_foldableSet" || directCallName currentMod foldDict == Just "Data_Map_Internal_foldableMap"))
                || (directCallName currentMod fn == Just "Data_FoldableWithIndex_foldlWithIndex" && directCallName currentMod foldDict == Just "Data_Map_Internal_foldableWithIndexMap") ->
                  Just { foldDict, isWithIdx: directCallName currentMod fn == Just "Data_FoldableWithIndex_foldlWithIndex", stepFn, initExpr, srcExpr }
            _, _ -> Nothing
      in case matchFoldMethod of
        Just { foldDict, isWithIdx, stepFn, initExpr, srcExpr } ->
              let isSetKey = directCallName currentMod foldDict == Just "Data_Set_foldableSet"
                  extractedStep = if isWithIdx then
                    case extractDirectAbsParams 3 stepFn of
                      Just (Tuple [ kP, accP, vP ] sBody) ->
                        let tys = extractAllArgTypes (inferTypeExpr currentMod aritiesMap globalClassFields bound stepFn)
                        in Just { accP, accTy: fromMaybe Any (Array.index tys 1), kP, kTy: fromMaybe Any (Array.index tys 0), vP, vTy: fromMaybe Any (Array.index tys 2), sBody }
                      _ -> Nothing
                  else
                    case extractDirectAbsParams 2 stepFn of
                      Just (Tuple [ accP, elP ] sBody) ->
                        let tys = extractAllArgTypes (inferTypeExpr currentMod aritiesMap globalClassFields bound stepFn)
                            elTy = fromMaybe Any (Array.index tys 1)
                        in Just { accP, accTy: fromMaybe Any (Array.index tys 0), kP: if isSetKey then elP else "_", kTy: if isSetKey then elTy else Any, vP: if isSetKey then "_" else elP, vTy: if isSetKey then Any else elTy, sBody }
                      _ -> Nothing
              in case extractedStep of
                Nothing ->
                  let fTy = inferTypeExpr currentMod aritiesMap globalClassFields bound stepFn
                      argTys = extractAllArgTypes fTy
                      rawRet = extractFinalRetType fTy
                      srcAlive = Set.union alive (freeVariables stepFn)
                      Tuple mBind mRef = emitBorrowedMapTag "__mf_m" srcAlive srcExpr
                  in if isWithIdx then
                       let kT = fromMaybe Any (Array.index argTys 0)
                           aT0 = fromMaybe Any (Array.index argTys 1)
                           vT = fromMaybe Any (Array.index argTys 2)
                           ok = Array.length argTys >= 3 && codegenExprTypeWithValueEnums valueEnums currentMod true aT0 == codegenExprTypeWithValueEnums valueEnums currentMod true rawRet
                           accTy = if ok then aT0 else Any
                           kTy = if ok then kT else Any
                           vTy = if ok then vT else Any
                           accTyStr = codegenExprTypeWithValueEnums valueEnums currentMod true accTy
                           fnCode = emitBoxed (Func [ kTy, accTy, vTy ] accTy) (Set.unions [ alive, freeVariables initExpr, freeVariables srcExpr ]) stepFn
                           initCode = emitBoxed accTy (Set.union alive (freeVariables srcExpr)) initExpr
                       in Just (boxUnbox renames valueEnums globalClassFields currentMod appTy accTy
                            ("{ let __mf_fn = " <> fnCode <> "; let __mf_init: " <> accTyStr <> " = " <> initCode <> "; " <> mBind <> mapPrefix <> "__purust_map_fold_entries(" <> mRef <> ", __mf_init, |__mf_acc: " <> accTyStr <> ", __k: &crate::UnknownType, __v: &crate::UnknownType| -> " <> accTyStr <> " { (__mf_fn).invoke(" <> unboxValRef kTy "__k" <> ", __mf_acc, " <> unboxValRef vTy "__v" <> ") }) }"))
                     else
                       let aT0 = fromMaybe Any (Array.index argTys 0)
                           eT = fromMaybe Any (Array.index argTys 1)
                           ok = Array.length argTys >= 2 && codegenExprTypeWithValueEnums valueEnums currentMod true aT0 == codegenExprTypeWithValueEnums valueEnums currentMod true rawRet
                           accTy = if ok then aT0 else Any
                           elTy = if ok then eT else Any
                           accTyStr = codegenExprTypeWithValueEnums valueEnums currentMod true accTy
                           fnCode = emitBoxed (Func [ accTy, elTy ] accTy) (Set.unions [ alive, freeVariables initExpr, freeVariables srcExpr ]) stepFn
                           initCode = emitBoxed accTy (Set.union alive (freeVariables srcExpr)) initExpr
                           elArg = unboxValRef elTy (if isSetKey then "__k" else "__v")
                       in Just (boxUnbox renames valueEnums globalClassFields currentMod appTy accTy
                            ("{ let __mf_fn = " <> fnCode <> "; let __mf_init: " <> accTyStr <> " = " <> initCode <> "; " <> mBind <> mapPrefix <> "__purust_map_fold_entries(" <> mRef <> ", __mf_init, |__mf_acc: " <> accTyStr <> ", __k: &crate::UnknownType, __v: &crate::UnknownType| -> " <> accTyStr <> " { (__mf_fn).invoke(__mf_acc, " <> elArg <> ") }) }"))
                Just st ->
                  let accTyStr = codegenExprTypeWithValueEnums valueEnums currentMod true st.accTy
                      initCode = emitBoxed st.accTy (Set.union alive (Set.union (freeVariables stepFn) (freeVariables srcExpr))) initExpr
                      b0 = if st.accP /= "_" then Map.insert st.accP st.accTy bound else bound
                      b1 = if st.kP /= "_" then Map.insert st.kP st.kTy b0 else b0
                      sBound = if st.vP /= "_" then Map.insert st.vP st.vTy b1 else b1
                      sFree = Set.delete st.vP (Set.delete st.kP (Set.delete st.accP (freeVariables st.sBody)))
                      sAlive = Set.delete st.vP (Set.delete st.kP (Set.delete st.accP (Set.union alive sFree)))
                      accPat = if st.accP == "_" then "_mf_acc" else "mut " <> st.accP
                      bindK = if st.kP == "_" then "" else "let mut " <> st.kP <> " = " <> unboxValRef st.kTy "__k" <> "; "
                      bindV = if st.vP == "_" then "" else "let mut " <> st.vP <> " = " <> unboxValRef st.vTy "__v" <> "; "
                      bodyRaw = emitExpr renames valueEnums currentMod allZeroArity reuseContext Nothing aritiesMap globalClassFields sBound sAlive false st.sBody
                      bodyTy = inferTypeExpr currentMod aritiesMap globalClassFields sBound st.sBody
                      bodyCode = boxUnbox renames valueEnums globalClassFields currentMod st.accTy bodyTy bodyRaw
                      stepClosure = "|" <> accPat <> ": " <> accTyStr <> ", __k: &crate::UnknownType, __v: &crate::UnknownType| -> " <> accTyStr <> " { " <> bindK <> bindV <> bodyCode <> " }"
                      stream = MapIntrinsics.matchMapStream currentMod reuseContext.localOrdKinds hasMapAdt hasTupleAdt srcExpr
                      srcAlive = Set.union alive (freeVariables stepFn)
                      flatIntSetVar e = case localVarName e of
                        Just nm | Map.lookup nm reuseContext.flatMapVars == Just FlatIntSet -> Just nm
                        _ -> Nothing
                      flatSortedMapVar e = case localVarName e of
                        Just nm | Map.lookup nm reuseContext.flatMapVars == Just FlatSortedMap -> Just nm
                        _ -> Nothing
                      intSetStepClosure =
                        let bindKInt = if st.kP == "_" then "" else if unwrapType st.kTy == Int then "let mut " <> st.kP <> ": i64 = __k_i; " else "let mut " <> st.kP <> " = " <> boxUnbox renames valueEnums globalClassFields currentMod st.kTy Any "crate::mk_int(__k_i)" <> "; "
                            bindVUnit = if st.vP == "_" then "" else "let mut " <> st.vP <> " = " <> boxUnbox renames valueEnums globalClassFields currentMod st.vTy Any "purust_core::Value::Unit" <> "; "
                        in "|" <> accPat <> ": " <> accTyStr <> ", __k_i: i64| -> " <> accTyStr <> " { " <> bindKInt <> bindVUnit <> bodyCode <> " }"
                      foldExpr = case stream of
                        StreamIntersection { ord, keyKind, left: StreamLeaf lExpr, right: StreamLeaf rExpr } ->
                          case keyKind, flatIntSetVar lExpr, flatIntSetVar rExpr of
                            Just OrdInt, Just lNm, Just rNm ->
                              "{ let __mf_init: " <> accTyStr <> " = " <> initCode <> "; " <> mapPrefix <> "__purust_intset_fold_intersection(&" <> lNm <> ", &" <> rNm <> ", __mf_init, " <> intSetStepClosure <> ") }"
                            _, _, _ -> case flatSortedMapVar lExpr, flatSortedMapVar rExpr of
                              Just lNm, Just rNm ->
                                let cmp = emitOrdValueCmp keyKind ord srcAlive
                                in "{ let __mf_init: " <> accTyStr <> " = " <> initCode <> "; " <> cmp.bind <> mapPrefix <> "__purust_mapvec_fold_intersection_by(" <> cmp.ref <> ", " <> lNm <> ".as_slice(), " <> rNm <> ".as_slice(), __mf_init, " <> stepClosure <> ") }"
                              _, _ ->
                                let cmp = emitOrdValueCmp keyKind ord (Set.unions [ srcAlive, freeVariables lExpr, freeVariables rExpr ])
                                    Tuple lBind lRef = emitBorrowedMapTag "__mf_l" (Set.union srcAlive (freeVariables rExpr)) lExpr
                                    Tuple rBind rRef = emitBorrowedMapTag "__mf_r" srcAlive rExpr
                                in "{ let __mf_init: " <> accTyStr <> " = " <> initCode <> "; " <> cmp.bind <> lBind <> rBind <> mapPrefix <> "__purust_map_fold_intersection_by(" <> cmp.ref <> ", " <> lRef <> ", " <> rRef <> ", __mf_init, " <> stepClosure <> ") }"
                        StreamDifference { ord, keyKind, left: StreamLeaf lExpr, right: StreamLeaf rExpr } ->
                          case keyKind, flatIntSetVar lExpr, flatIntSetVar rExpr of
                            Just OrdInt, Just lNm, Just rNm ->
                              "{ let __mf_init: " <> accTyStr <> " = " <> initCode <> "; " <> mapPrefix <> "__purust_intset_fold_difference(&" <> lNm <> ", &" <> rNm <> ", __mf_init, " <> intSetStepClosure <> ") }"
                            _, _, _ -> case flatSortedMapVar lExpr, flatSortedMapVar rExpr of
                              Just lNm, Just rNm ->
                                let cmp = emitOrdValueCmp keyKind ord srcAlive
                                in "{ let __mf_init: " <> accTyStr <> " = " <> initCode <> "; " <> cmp.bind <> mapPrefix <> "__purust_mapvec_fold_difference_by(" <> cmp.ref <> ", " <> lNm <> ".as_slice(), " <> rNm <> ".as_slice(), __mf_init, " <> stepClosure <> ") }"
                              _, _ ->
                                let cmp = emitOrdValueCmp keyKind ord (Set.unions [ srcAlive, freeVariables lExpr, freeVariables rExpr ])
                                    Tuple lBind lRef = emitBorrowedMapTag "__mf_l" (Set.union srcAlive (freeVariables rExpr)) lExpr
                                    Tuple rBind rRef = emitBorrowedMapTag "__mf_r" srcAlive rExpr
                                in "{ let __mf_init: " <> accTyStr <> " = " <> initCode <> "; " <> cmp.bind <> lBind <> rBind <> mapPrefix <> "__purust_map_fold_difference_by(" <> cmp.ref <> ", " <> lRef <> ", " <> rRef <> ", __mf_init, " <> stepClosure <> ") }"
                        StreamUnsafeDifference { cmpFn, keyKind, left: StreamLeaf lExpr, right: StreamLeaf rExpr } ->
                          case keyKind, flatIntSetVar lExpr, flatIntSetVar rExpr of
                            Just OrdInt, Just lNm, Just rNm ->
                              "{ let __mf_init: " <> accTyStr <> " = " <> initCode <> "; " <> mapPrefix <> "__purust_intset_fold_difference(&" <> lNm <> ", &" <> rNm <> ", __mf_init, " <> intSetStepClosure <> ") }"
                            _, _, _ -> case flatSortedMapVar lExpr, flatSortedMapVar rExpr of
                              Just lNm, Just rNm ->
                                let cmp = emitFnValueCmp keyKind cmpFn srcAlive
                                in "{ let __mf_init: " <> accTyStr <> " = " <> initCode <> "; " <> cmp.bind <> mapPrefix <> "__purust_mapvec_fold_difference_by(" <> cmp.ref <> ", " <> lNm <> ".as_slice(), " <> rNm <> ".as_slice(), __mf_init, " <> stepClosure <> ") }"
                              _, _ ->
                                let cmp = emitFnValueCmp keyKind cmpFn (Set.unions [ srcAlive, freeVariables lExpr, freeVariables rExpr ])
                                    Tuple lBind lRef = emitBorrowedMapTag "__mf_l" (Set.union srcAlive (freeVariables rExpr)) lExpr
                                    Tuple rBind rRef = emitBorrowedMapTag "__mf_r" srcAlive rExpr
                                in "{ let __mf_init: " <> accTyStr <> " = " <> initCode <> "; " <> cmp.bind <> lBind <> rBind <> mapPrefix <> "__purust_map_fold_difference_by(" <> cmp.ref <> ", " <> lRef <> ", " <> rRef <> ", __mf_init, " <> stepClosure <> ") }"
                        StreamLeaf mExpr -> case flatIntSetVar mExpr, flatSortedMapVar mExpr of
                          Just mNm, _ ->
                            "{ let __mf_init: " <> accTyStr <> " = " <> initCode <> "; " <> mNm <> ".fold(__mf_init, " <> intSetStepClosure <> ") }"
                          Nothing, Just mNm ->
                            "{ let mut __mf_acc: " <> accTyStr <> " = " <> initCode <> "; let mut __mf_step = " <> stepClosure <> "; for (__k, __v) in " <> mNm <> ".iter() { __mf_acc = __mf_step(__mf_acc, __k, __v); } __mf_acc }"
                          Nothing, Nothing ->
                            let Tuple mBind mRef = emitBorrowedMapTag "__mf_m" srcAlive mExpr
                            in "{ let __mf_init: " <> accTyStr <> " = " <> initCode <> "; " <> mBind <> mapPrefix <> "__purust_map_fold_entries(" <> mRef <> ", __mf_init, " <> stepClosure <> ") }"
                        _ ->
                          let vecCode = emitMapStreamToVec srcAlive stream
                          in "{ let mut __mf_acc: " <> accTyStr <> " = " <> initCode <> "; let __mf_vec = " <> vecCode <> "; let mut __mf_step = " <> stepClosure <> "; for (__k, __v) in &__mf_vec { __mf_acc = __mf_step(__mf_acc, __k, __v); } __mf_acc }"
                  in Just (boxUnbox renames valueEnums globalClassFields currentMod appTy st.accTy foldExpr)
        Nothing -> Nothing
    mkStream e = MapIntrinsics.matchMapStream currentMod reuseContext.localOrdKinds hasMapAdt hasTupleAdt e
    callToStream = case _ of
      MapUnion r -> Just (StreamUnion { ord: r.ord, keyKind: r.keyKind, left: mkStream r.left, right: mkStream r.right })
      MapUnionWith r -> Just (StreamUnionWith { ord: r.ord, keyKind: r.keyKind, combine: r.combine, left: mkStream r.left, right: mkStream r.right })
      MapUnsafeUnionWith r -> Just (StreamUnsafeUnionWith { cmpFn: r.cmpFn, keyKind: r.keyKind, combine: r.combine, left: mkStream r.left, right: mkStream r.right })
      MapIntersection r -> Just (StreamIntersection { ord: r.ord, keyKind: r.keyKind, left: mkStream r.left, right: mkStream r.right })
      MapIntersectionWith r -> Just (StreamIntersectionWith { ord: r.ord, keyKind: r.keyKind, combine: r.combine, left: mkStream r.left, right: mkStream r.right })
      MapUnsafeIntersectionWith r -> Just (StreamUnsafeIntersectionWith { cmpFn: r.cmpFn, keyKind: r.keyKind, combine: r.combine, left: mkStream r.left, right: mkStream r.right })
      MapDifference r -> Just (StreamDifference { ord: r.ord, keyKind: r.keyKind, left: mkStream r.left, right: mkStream r.right })
      MapUnsafeDifference r -> Just (StreamUnsafeDifference { cmpFn: r.cmpFn, keyKind: r.keyKind, left: mkStream r.left, right: mkStream r.right })
      MapFilterWithKey r -> Just (StreamFilterWithKey { pred: r.pred, source: mkStream r.map })
      _ -> Nothing
    emitIntStrKey :: Set.Set String -> NeutralExpr -> { bind :: String, k0 :: String, k1 :: String }
    emitIntStrKey afterKeyAlive keyExpr = case extractTupleCtorArgs currentMod keyExpr of
      Just (Tuple e0 e1) ->
        let k0 = emitBoxed Int (Set.union afterKeyAlive (freeVariables e1)) e0
            Tuple b1 s1 = emitBorrowedStr afterKeyAlive e1
        in { bind: "let __mk_k0: i64 = " <> k0 <> "; " <> b1, k0: "__mk_k0", k1: s1 }
      Nothing ->
        let Tuple kb kd = case localVarName keyExpr of
              Just nm | Set.member nm reuseContext.borrowedAdtVars -> Tuple "" ("*" <> nm)
              _ -> Tuple ("let __mk_kt = " <> emitBoxed tupleTy afterKeyAlive keyExpr <> "; ") "*__mk_kt.as_ref()"
        in { bind: kb <> "let " <> tupleRust <> "::Tuple(ref __lk0, ref __lk1) = " <> kd <> "; ", k0: "__lk0.unwrap_int()", k1: "__lk1.unwrap_string_ref()" }
    emitFoldHashMapKey :: KeyOrd -> Set.Set String -> NeutralExpr -> { bind :: String, refExpr :: String, ownedExpr :: String }
    emitFoldHashMapKey kKind afterKeyAlive keyExpr = case kKind of
      OrdInt ->
        let kCode = emitBoxed Int afterKeyAlive keyExpr
        in { bind: "let __mk_k: i64 = " <> kCode <> "; ", refExpr: "&__mk_k", ownedExpr: "__mk_k" }
      OrdString ->
        let Tuple kBind kRef = emitBorrowedStr afterKeyAlive keyExpr
        in { bind: kBind, refExpr: kRef, ownedExpr: "(" <> kRef <> ").to_owned()" }
      OrdTuple OrdInt OrdInt ->
        let pk = emitPairIntKey afterKeyAlive keyExpr
        in { bind: pk.bind <> "let __mk_p: (i64, i64) = " <> pk.pairExpr <> "; ", refExpr: "&__mk_p", ownedExpr: "__mk_p" }
      OrdTuple ka kb -> case extractTupleCtorArgs currentMod keyExpr of
        Just (Tuple e0 e1) ->
          let emitPart k alv ex var = case k of
                OrdInt -> "let " <> var <> ": i64 = " <> emitBoxed Int alv ex <> "; "
                _ ->
                  let Tuple sb sr = emitBorrowedStr alv ex
                  in sb <> "let " <> var <> ": String = (" <> sr <> ").to_owned(); "
              b0 = emitPart ka (Set.union afterKeyAlive (freeVariables e1)) e0 "__mk_p0"
              b1 = emitPart kb afterKeyAlive e1 "__mk_p1"
          in { bind: b0 <> b1 <> "let __mk_p = (__mk_p0, __mk_p1); ", refExpr: "&__mk_p", ownedExpr: "__mk_p" }
        Nothing ->
          let Tuple kBind kDeref = case localVarName keyExpr of
                Just nm | Set.member nm reuseContext.borrowedAdtVars -> Tuple "" ("*" <> nm)
                _ -> Tuple ("let __mk_kt = " <> emitBoxed tupleTy afterKeyAlive keyExpr <> "; ") "*__mk_kt.as_ref()"
              u0 = if ka == OrdInt then "__lk0.unwrap_int()" else "__lk0.unwrap_string_ref().to_owned()"
              u1 = if kb == OrdInt then "__lk1.unwrap_int()" else "__lk1.unwrap_string_ref().to_owned()"
          in { bind: kBind <> "let " <> tupleRust <> "::Tuple(ref __lk0, ref __lk1) = " <> kDeref <> "; let __mk_p = (" <> u0 <> ", " <> u1 <> "); ", refExpr: "&__mk_p", ownedExpr: "__mk_p" }
      _ -> { bind: "", refExpr: "()", ownedExpr: "()" }
  in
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
    }
