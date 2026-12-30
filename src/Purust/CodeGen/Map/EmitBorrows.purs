-- | Borrowed Map and borrowed `&str` projection helpers for Map intrinsic emission.
module Purust.CodeGen.Map.EmitBorrows
  ( emitBorrowedMapTagWith
  , emitBorrowedStrWith
  ) where

import Prelude
import Data.Array as Array
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe, isNothing)
import Data.Set as Set
import Data.String as String
import Data.String.Pattern (Pattern(..), Replacement(..))
import Data.Tuple (Tuple(..))
import PureScript.Backend.Optimizer.CoreFn (ExprType(..), Ident(..), Literal(..), ModuleName(..), ProperName(..), Qualified(..))
import PureScript.Backend.Optimizer.Semantics (NeutralExpr(..))
import PureScript.Backend.Optimizer.Syntax (BackendAccessor(..), BackendSyntax(..))
import Purust.Analysis.RecordLayouts (RecordFieldKind(..), RecordRefFieldKind(..), lookupRecordFieldKind, lookupRecordRefFieldKind)
import Purust.CodeGen.Ir.Core (inferTypeExpr)
import Purust.CodeGen.ReuseContextOps (arenaEnumForVar, isArenaLocalVar, isArenaRcInVar)
import Purust.CodeGen.TypeRepr (closedRecordStruct, codegenExprTypeWithValueEnums, extractAllArgTypes, fieldBase, localVarName, recordFieldIdent, sanitizeIdent, stripCodegenWrappers, unwrapType)
import Purust.CodeGen.Types (ReuseContext)
import Purust.DataLayout (ValueEnums)
import Purust.Utf16 (rustStrLiteral)
import Purust.CodeGen.EnumFields (EnumFieldKind(..), lookupEnumFieldKindCtx)

type MapBorrowEnv =
  { renames :: Map.Map String String
  , valueEnums :: ValueEnums
  , currentMod :: String
  , reuseContext :: ReuseContext
  , aritiesMap :: Map.Map String ExprType
  , globalClassFields :: Map.Map String (Array (Tuple String ExprType))
  , bound :: Map.Map String ExprType
  , mapPrefix :: String
  , mapTy :: ExprType
  , mapRustRepr :: String
  , emitBoxed :: ExprType -> Set.Set String -> NeutralExpr -> String
  }

emitBorrowedMapTagWith :: MapBorrowEnv -> String -> Set.Set String -> NeutralExpr -> Tuple String String
emitBorrowedMapTagWith { renames, valueEnums, currentMod, reuseContext, aritiesMap, globalClassFields, bound, mapPrefix, mapTy, mapRustRepr, emitBoxed } tag argAlive expr =
  case stripCodegenWrappers expr of
    NeutralExpr (Local (Just (Ident n)) _) ->
      let nSan = sanitizeIdent n
          localTy = fromMaybe Any (Map.lookup nSan bound)
          localRepr = codegenExprTypeWithValueEnums valueEnums currentMod false localTy
      in if Set.member nSan reuseContext.borrowedAdtVars then
           Tuple "" nSan
         else if Set.member nSan reuseContext.borrowedRcAdtVars then
           Tuple "" ("(&**" <> nSan <> ")")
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
      , Just dr <- Map.lookup bNm reuseContext.directRecPtrVars
      , Set.member kOuter dr.fieldSet
      , innerTy <- inferTypeExpr currentMod aritiesMap globalClassFields bound recBase
      , Just innerRec <- closedRecordStruct reuseContext.typedRecordLayouts renames reuseContext.knownRecordShapes innerTy
      , Set.member kInner innerRec.fieldSet
      , isNothing (lookupRecordFieldKind reuseContext.typedRecordLayouts innerRec.structName kInner) ->
          let fOuter = recordFieldIdent renames kOuter
              fInner = recordFieldIdent renames kInner
              innerRefK = lookupRecordRefFieldKind reuseContext.typedRecordLayouts innerRec.structName kInner
              innerReadExpr baseExpr = case innerRefK of
                Just FieldPerceus -> Just (baseExpr <> "." <> fInner <> ".as_ref().unwrap().downcast_ref::<" <> mapPrefix <> "Map>().unwrap()")
                Nothing -> Just (baseExpr <> "." <> fInner <> ".as_ref().unwrap().unwrap_class::<" <> mapPrefix <> "Map>()")
                _ -> Nothing
          in case lookupRecordFieldKind reuseContext.typedRecordLayouts dr.structName kOuter, lookupRecordRefFieldKind reuseContext.typedRecordLayouts dr.structName kOuter of
            Nothing, Just (FieldBoxedRecord childSn) | childSn == innerRec.structName, Just rd <- innerReadExpr (dr.ptrVar <> "." <> fOuter <> ".as_deref().unwrap()") ->
              Tuple "" rd
            Just (FieldRecord childSn _ _), _ | childSn == innerRec.structName, Just rd <- innerReadExpr ("(" <> dr.ptrVar <> "." <> fOuter <> ")") ->
              Tuple "" rd
            _, _ -> Tuple ("let " <> tag <> " = " <> emitBoxed mapTy argAlive expr <> "; ") (tag <> ".as_ref()")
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

emitBorrowedStrWith :: MapBorrowEnv -> Set.Set String -> NeutralExpr -> Tuple String String
emitBorrowedStrWith { renames, valueEnums, currentMod, reuseContext, aritiesMap, globalClassFields, bound, emitBoxed } argAlive expr =
  let actualTy = inferTypeExpr currentMod aritiesMap globalClassFields bound expr
  in case stripCodegenWrappers expr of
    NeutralExpr (Lit (LitString s)) -> Tuple "" (rustStrLiteral s)
    NeutralExpr (Local (Just (Ident n)) _) ->
      let nSan = sanitizeIdent n
          localTy = fromMaybe Any (Map.lookup nSan bound)
      in if Set.member nSan reuseContext.borrowedStrVars then Tuple "" nSan
         else if Set.member nSan reuseContext.borrowedPursStrVars then Tuple "" (nSan <> ".as_str()")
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
          in if fExpr /= "" && not (modName == "Data_Map_Internal" && tyNameStr == "Map") && (isRc || isBorrowed || isBorrowedRc) && lookupEnumFieldKindCtx reuseContext renames valueEnums aritiesMap globalClassFields modName tyNameStr ctorName fieldIdx == EnumFieldDefault then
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
