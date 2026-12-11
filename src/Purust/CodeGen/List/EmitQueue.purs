-- | In-place stack-list and two-list queue update statement emission.
module Purust.CodeGen.List.EmitQueue
  ( emitStackListUpdate
  , emitTwoListQueueUpdate
  ) where

import Prelude
import PureScript.Backend.Optimizer.Syntax (BackendAccessor(..), BackendSyntax(..))
import PureScript.Backend.Optimizer.Semantics (NeutralExpr(..))
import Purust.Analysis.RecordLayouts (fieldKindBoxExpr, lookupRecordFieldKind)
import Purust.DataLayout (ValueEnums)
import PureScript.Backend.Optimizer.CoreFn (ExprType(..), Ident(..), ModuleName(..), ProperName(..), Qualified(..))
import Data.String as String
import Data.Array as Array
import Data.Array.NonEmpty as NonEmptyArray
import Data.Tuple (Tuple(..))
import Data.Set (Set)
import Data.Set as Set
import Data.Map (Map)
import Data.Map as Map
import Data.String.Pattern (Pattern(..), Replacement(..))
import Data.Maybe (Maybe(..), fromMaybe, isJust)
import Purust.CodeGen.Types (EmitExprFn, LoopContext, QueueElemKind(..), ReuseContext, StackListInfo, StackListUpdate(..), TwoListQueueInfo, TwoListQueueUpdate(..))
import Purust.CodeGen.TypeRepr (boxUnbox, codegenExprTypeWithValueEnums, directCallName, extractAllArgTypes, fieldBase, freeVariables, localVarName, recordFieldIdent, sanitizeIdent, stripCodegenWrappers, unwrapType)
import Purust.CodeGen.Ir.Core (inferTypeExpr, stackUpdateFreeVars)
import Purust.CodeGen.Ir.Analysis (matchUnboxedAdtCtorExpr, uniqueRecordShapeForField)
import Purust.CodeGen.List.Analysis (matchStackListUpdate, queueAliasesFor, matchTwoListQueueUpdate)

emitStackListUpdate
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
  -> StackListInfo
  -> String
  -> NeutralExpr
  -> Maybe { prep :: String, apply :: String }
emitStackListUpdate emitExpr renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound alive sl tag expr =
  let
    emitBorrowedRecProp refExpr prop =
      case uniqueRecordShapeForField renames reuseContext.knownRecordShapes prop of
        Just rec -> case lookupRecordFieldKind reuseContext.typedRecordLayouts rec.structName prop of
          Just fk ->
            "match " <> refExpr <> " { purust_core::Value::" <> rec.structName <> "(ref __rr) => std::borrow::Cow::Owned(" <> fieldKindBoxExpr fk ("__rr." <> recordFieldIdent renames prop) <> "), __rb => __rb.__purust_borrow_" <> fieldBase renames prop <> "() }"
          Nothing ->
            "match " <> refExpr <> " { purust_core::Value::" <> rec.structName <> "(ref __rr) => std::borrow::Cow::Borrowed(__rr." <> recordFieldIdent renames prop <> ".as_ref().unwrap()), __rb => __rb.__purust_borrow_" <> fieldBase renames prop <> "() }"
        Nothing ->
          "(" <> refExpr <> ").__purust_borrow_" <> fieldBase renames prop <> "()"
    emitPushVal curBound curAlive elemExpr = case sl.unboxedAdt of
      Nothing ->
        let raw = emitExpr renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields curBound curAlive false elemExpr
            ty = inferTypeExpr currentMod aritiesMap globalClassFields curBound elemExpr
            targetTy = if sl.spec.payloadIsValue then Any else sl.spec.payloadTy
            valCode = boxUnbox renames valueEnums globalClassFields currentMod targetTy ty raw
        in sl.ovVar <> ".push(" <> valCode <> "); "
      Just ua -> case matchUnboxedAdtCtorExpr currentMod ua elemExpr of
        Just { ctor, arg: Nothing } ->
          let unitVal = if ua.valIsRef then "&__PURUST_STK_UNIT" else "purust_core::Value::Unit"
          in if ua.hasIntPayload then
               sl.ovVar <> ".push(" <> sl.elEnumName <> "::Val(" <> show ctor.tag <> "u8, " <> unitVal <> ")); "
             else
               sl.ovVar <> ".push((" <> show ctor.tag <> "u8, " <> unitVal <> ")); "
        Just { ctor, arg: Just aExpr } ->
          if ua.hasIntPayload && ctor.isInt then
            let raw = emitExpr renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields curBound curAlive false aExpr
                ty = inferTypeExpr currentMod aritiesMap globalClassFields curBound aExpr
                iCode = boxUnbox renames valueEnums globalClassFields currentMod Int ty raw
            in sl.ovVar <> ".push(" <> sl.elEnumName <> "::Int(" <> show ctor.tag <> "u8, " <> iCode <> ")); "
          else if ua.valIsRef then
            let refExpr = case stripCodegenWrappers aExpr of
                  NeutralExpr (Accessor base (GetCtorField _ _ _ (Ident "Tuple") _ 1))
                    | Just fv <- localVarName base >>= \nm -> Map.lookup nm reuseContext.borrowedFlagTupleVars -> fv.sndVar
                  _ -> "&__PURUST_STK_UNIT"
            in if ua.hasIntPayload then
                 sl.ovVar <> ".push(" <> sl.elEnumName <> "::Val(" <> show ctor.tag <> "u8, " <> refExpr <> ")); "
               else
                 sl.ovVar <> ".push((" <> show ctor.tag <> "u8, " <> refExpr <> ")); "
          else
            let raw = emitExpr renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields curBound curAlive false aExpr
                ty = inferTypeExpr currentMod aritiesMap globalClassFields curBound aExpr
                boxed = boxUnbox renames valueEnums globalClassFields currentMod Any ty raw
            in if ua.hasIntPayload then
                 sl.ovVar <> ".push(" <> sl.elEnumName <> "::Val(" <> show ctor.tag <> "u8, " <> boxed <> ")); "
               else
                 sl.ovVar <> ".push((" <> show ctor.tag <> "u8, " <> boxed <> ")); "
        Nothing -> ""
    emitUpd depth curAlive = case _ of
      StackTail -> ""
      StackSame ->
        if sl.lazyUnpopped then ""
        else if not sl.spec.payloadIsValue then
          if Set.member sl.paramName curAlive then
            "if let std::option::Option::Some(ref __ssv) = " <> sl.valVar <> " { " <> sl.ovVar <> ".push(__ssv.clone()); } "
          else
            "if let std::option::Option::Some(__ssv) = " <> sl.valVar <> ".take() { " <> sl.ovVar <> ".push(__ssv); } "
        else
          let isRefVal = fromMaybe false (map _.valIsRef sl.unboxedAdt)
              valExpr = if isRefVal then sl.valVar else if Set.member sl.paramName curAlive then sl.valVar <> ".clone()" else sl.valVar
          in case sl.unboxedAdt of
            Just ua | ua.hasIntPayload ->
              let intCond = String.joinWith " || " (map (\c -> sl.tagVar <> " == " <> show c.tag <> "u8") (Array.filter _.isInt ua.ctors))
              in "if " <> sl.neVar <> " { if " <> intCond <> " { " <> sl.ovVar <> ".push(" <> sl.elEnumName <> "::Int(" <> sl.tagVar <> ", " <> sl.intValVar <> ")); } else { " <> sl.ovVar <> ".push(" <> sl.elEnumName <> "::Val(" <> sl.tagVar <> ", " <> valExpr <> ")); } } "
            Just _ -> "if " <> sl.neVar <> " { " <> sl.ovVar <> ".push((" <> sl.tagVar <> ", " <> valExpr <> ")); } "
            Nothing -> "if " <> sl.neVar <> " { " <> sl.ovVar <> ".push(" <> valExpr <> "); } "
      StackCons h rest ->
        let restFvs = stackUpdateFreeVars rest
            hAlive = Set.union curAlive restFvs
            hVar = "__stk_h_" <> tag <> "_" <> show depth
            restCode = emitUpd (depth + 1) curAlive rest
        in case sl.unboxedAdt of
          Nothing ->
            let raw = emitExpr renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound hAlive false h
                ty = inferTypeExpr currentMod aritiesMap globalClassFields bound h
                targetTy = if sl.spec.payloadIsValue then Any else sl.spec.payloadTy
                valCode = boxUnbox renames valueEnums globalClassFields currentMod targetTy ty raw
            in "let " <> hVar <> " = " <> valCode <> "; " <> restCode <> sl.ovVar <> ".push(" <> hVar <> "); "
          Just ua -> case matchUnboxedAdtCtorExpr currentMod ua h of
            Just { ctor, arg: Nothing } ->
              let unitVal = if ua.valIsRef then "&__PURUST_STK_UNIT" else "purust_core::Value::Unit"
              in if ua.hasIntPayload then
                   restCode <> sl.ovVar <> ".push(" <> sl.elEnumName <> "::Val(" <> show ctor.tag <> "u8, " <> unitVal <> ")); "
                 else
                   restCode <> sl.ovVar <> ".push((" <> show ctor.tag <> "u8, " <> unitVal <> ")); "
            Just { ctor, arg: Just aExpr } ->
              if ua.hasIntPayload && ctor.isInt then
                let raw = emitExpr renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound hAlive false aExpr
                    ty = inferTypeExpr currentMod aritiesMap globalClassFields bound aExpr
                    iCode = boxUnbox renames valueEnums globalClassFields currentMod Int ty raw
                in "let " <> hVar <> ": i64 = " <> iCode <> "; " <> restCode <> sl.ovVar <> ".push(" <> sl.elEnumName <> "::Int(" <> show ctor.tag <> "u8, " <> hVar <> ")); "
              else if ua.valIsRef then
                let refExpr = case stripCodegenWrappers aExpr of
                      NeutralExpr (Accessor base (GetCtorField _ _ _ (Ident "Tuple") _ 1))
                        | Just fv <- localVarName base >>= \nm -> Map.lookup nm reuseContext.borrowedFlagTupleVars -> fv.sndVar
                      _ -> "&__PURUST_STK_UNIT"
                in if ua.hasIntPayload then
                     "let " <> hVar <> ": &crate::UnknownType = " <> refExpr <> "; " <> restCode <> sl.ovVar <> ".push(" <> sl.elEnumName <> "::Val(" <> show ctor.tag <> "u8, " <> hVar <> ")); "
                   else
                     "let " <> hVar <> ": &crate::UnknownType = " <> refExpr <> "; " <> restCode <> sl.ovVar <> ".push((" <> show ctor.tag <> "u8, " <> hVar <> ")); "
              else
                let raw = emitExpr renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound hAlive false aExpr
                    ty = inferTypeExpr currentMod aritiesMap globalClassFields bound aExpr
                    boxed = boxUnbox renames valueEnums globalClassFields currentMod Any ty raw
                in if ua.hasIntPayload then
                     "let " <> hVar <> " = " <> boxed <> "; " <> restCode <> sl.ovVar <> ".push(" <> sl.elEnumName <> "::Val(" <> show ctor.tag <> "u8, " <> hVar <> ")); "
                   else
                     "let " <> hVar <> " = " <> boxed <> "; " <> restCode <> sl.ovVar <> ".push((" <> show ctor.tag <> "u8, " <> hVar <> ")); "
            Nothing -> ""
      StackFoldrCons arr fnExpr elParam elemExpr initUpd ->
        let arrVar = "__stk_arr_" <> tag <> "_" <> show depth
            elemFvs = Set.delete elParam (freeVariables elemExpr)
            initFvs = stackUpdateFreeVars initUpd
            arrAlive = Set.unions [ curAlive, elemFvs, initFvs ]
            arrTy = inferTypeExpr currentMod aritiesMap globalClassFields bound arr
            borrowedPropArr = case stripCodegenWrappers arr of
              NeutralExpr (Accessor arrBase (GetProp arrProp))
                | not (Array.elem arrProp [ "", "unwrap", "clone", "as_ref", "vals", "call" ]) ->
                    case localVarName arrBase of
                      Just baseNm
                        | not (Set.member baseNm reuseContext.borrowedAdtVars)
                        , not (Set.member baseNm reuseContext.borrowedRcAdtVars)
                        , not (Map.member baseNm reuseContext.unboxedVars)
                        , not (Map.member baseNm reuseContext.scalarizedRecExitVars)
                        , codegenExprTypeWithValueEnums valueEnums currentMod false (inferTypeExpr currentMod aritiesMap globalClassFields bound arrBase) == "crate::UnknownType" ->
                            Just { baseNm, expr: emitBorrowedRecProp ("&" <> baseNm) arrProp }
                      _ -> case stripCodegenWrappers arrBase of
                        NeutralExpr (Accessor innerBase (GetCtorField (Qualified mbM _) _ (ProperName tNm) (Ident cNm) _ fIdx))
                          | Just bNm <- localVarName innerBase ->
                              let iMod = case mbM of
                                    Just (ModuleName mn) -> String.replaceAll (Pattern ".") (Replacement "_") mn
                                    Nothing -> currentMod
                              in case Map.lookup bNm reuseContext.borrowedFlagTupleVars of
                                Just ft | iMod == "Data_Tuple" && sanitizeIdent cNm == "Tuple" && fIdx == 1 ->
                                  Just { baseNm: bNm, expr: emitBorrowedRecProp ft.sndVar arrProp }
                                _ -> case Map.lookup bNm reuseContext.downcastAdtVars of
                                  Just d ->
                                    let iEnum = if iMod == currentMod then "crate::" <> sanitizeIdent tNm else "Purs_" <> iMod <> "::" <> sanitizeIdent tNm
                                        iFqn = iMod <> "_" <> sanitizeIdent cNm
                                        iFTy = case Map.lookup iFqn aritiesMap of
                                          Just cTy -> fromMaybe Any (Array.index (extractAllArgTypes cTy) fIdx)
                                          Nothing -> Any
                                        iFRepr = codegenExprTypeWithValueEnums valueEnums currentMod false iFTy
                                    in if d.innerAdt == iEnum && (iFRepr == "crate::UnknownType" || iFRepr == "purust_core::Value") then
                                         let mPats = String.joinWith ", " (map (\i -> if i == fIdx then "ref __rf" else "_") (Array.range 0 fIdx)) <> ", .."
                                         in Just { baseNm: bNm, expr: "{ match " <> d.refVar <> " { " <> iEnum <> "::" <> sanitizeIdent cNm <> "(" <> mPats <> ") => " <> emitBorrowedRecProp "__rf" arrProp <> ", _ => unreachable!() } }" }
                                       else Nothing
                                  Nothing -> Nothing
                        _ -> Nothing
              _ -> Nothing
            arrBindCode = case borrowedPropArr of
              Just bp -> "let " <> arrVar <> " = " <> bp.expr <> "; "
              Nothing ->
                let arrRaw = emitExpr renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound arrAlive false arr
                    arrCode = boxUnbox renames valueEnums globalClassFields currentMod Any arrTy arrRaw
                in "let " <> arrVar <> " = " <> arrCode <> "; "
            arrRefExpr = case borrowedPropArr of
              Just _ -> "&*" <> arrVar
              Nothing -> "&" <> arrVar
            fnTy = inferTypeExpr currentMod aritiesMap globalClassFields bound fnExpr
            elTyFromFn = fromMaybe Any (Array.index (extractAllArgTypes fnTy) 0)
            elTy = if unwrapType elTyFromFn == Any then case unwrapType arrTy of
                ADT "Array" _ [ t ] -> t
                _ -> Any
              else elTyFromFn
            elBound = if elParam == "_" then bound else Map.insert elParam elTy bound
            loopAlive = Set.union curAlive elemFvs
            pushStmt = emitPushVal elBound loopAlive elemExpr
            initBaseAlive = case borrowedPropArr of
              Just bp | not (Set.member bp.baseNm reuseContext.borrowedRefValVars) ->
                Set.insert bp.baseNm (Set.union curAlive elemFvs)
              _ -> Set.union curAlive elemFvs
            initCode = emitUpd (depth + 1) initBaseAlive initUpd
            intBind = if elParam == "_" then "" else "let mut " <> elParam <> ": i64 = __fl_el; "
            boxedBind = if elParam == "_" then "" else "let mut " <> elParam <> " = " <> boxUnbox renames valueEnums globalClassFields currentMod elTy Any "__fl_el" <> "; "
            loopCode =
              if unwrapType elTy == Int then
                "match purust_core::IntItemsRef::from(" <> arrRefExpr <> ") { "
                  <> "purust_core::IntItemsRef::Ints32(__fl_ints) => { for &__fl_el32 in __fl_ints.iter().rev() { let __fl_el: i64 = __fl_el32 as i64; " <> intBind <> pushStmt <> "} } "
                  <> "purust_core::IntItemsRef::Ints(__fl_ints) => { for &__fl_el in __fl_ints.iter().rev() { " <> intBind <> pushStmt <> "} } "
                  <> "_ => { let __fl_len = " <> arrVar <> ".array_len(); for __fl_i in (0..__fl_len).rev() { let __fl_el = " <> arrVar <> ".array_get(__fl_i); " <> boxedBind <> pushStmt <> "} } "
                  <> "} "
              else
                "let __fl_len = " <> arrVar <> ".array_len(); for __fl_i in (0..__fl_len).rev() { let __fl_el = " <> arrVar <> ".array_get(__fl_i); " <> boxedBind <> pushStmt <> "} "
            dropArrCode = if isJust borrowedPropArr then "drop(" <> arrVar <> "); " else ""
        in arrBindCode <> initCode <> loopCode <> dropArrCode
  in case matchStackListUpdate currentMod sl.spec sl.paramName expr of
    Nothing -> Nothing
    Just upd -> Just { prep: emitUpd 0 alive upd, apply: "" }

emitTwoListQueueUpdate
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
  -> TwoListQueueInfo
  -> String
  -> NeutralExpr
  -> Maybe { prep :: String, apply :: String }
emitTwoListQueueUpdate emitExpr renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound alive ql tag expr =
  let aliases = queueAliasesFor ql reuseContext.twoListQueues
  in case matchTwoListQueueUpdate currentMod aliases ql.frontField ql.backField expr of
    Nothing -> Nothing
    Just QueueUpdSame -> Just { prep: "", apply: "" }
    Just (QueueUpdPush elemExpr) ->
      let elVar = "__vd_el_" <> tag
      in case ql.elemKind of
        QueueTupleIntInt ->
          let tupParts = case stripCodegenWrappers elemExpr of
                NeutralExpr (CtorSaturated _ _ _ (Ident "Tuple") [ Tuple _ e0, Tuple _ e1 ]) -> Just (Tuple e0 e1)
                NeutralExpr (App fn args) | directCallName currentMod fn == Just "Data_Tuple_Tuple", [ e0, e1 ] <- NonEmptyArray.toArray args -> Just (Tuple e0 e1)
                NeutralExpr (UncurriedApp fn [ e0, e1 ]) | directCallName currentMod fn == Just "Data_Tuple_Tuple" -> Just (Tuple e0 e1)
                _ -> Nothing
          in case tupParts of
            Just (Tuple e0 e1) ->
              let e0Alive = Set.union alive (freeVariables e1)
                  e0Raw = emitExpr renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound e0Alive false e0
                  e0Code = boxUnbox renames valueEnums globalClassFields currentMod Int (inferTypeExpr currentMod aritiesMap globalClassFields bound e0) e0Raw
                  e1Raw = emitExpr renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound alive false e1
                  e1Code = boxUnbox renames valueEnums globalClassFields currentMod Int (inferTypeExpr currentMod aritiesMap globalClassFields bound e1) e1Raw
              in Just
                { prep: "let " <> elVar <> ": (i64, i64) = (" <> e0Code <> ", " <> e1Code <> "); "
                , apply: ql.varName <> ".push_back(" <> elVar <> "); "
                }
            Nothing -> Nothing
        QueueInt ->
          let eRaw = emitExpr renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound alive false elemExpr
              eCode = boxUnbox renames valueEnums globalClassFields currentMod Int (inferTypeExpr currentMod aritiesMap globalClassFields bound elemExpr) eRaw
          in Just
            { prep: "let " <> elVar <> ": i64 = " <> eCode <> "; "
            , apply: ql.varName <> ".push_back(" <> elVar <> "); "
            }
        QueueValue ->
          let eRaw = emitExpr renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound alive false elemExpr
              eCode = boxUnbox renames valueEnums globalClassFields currentMod Any (inferTypeExpr currentMod aritiesMap globalClassFields bound elemExpr) eRaw
          in Just
            { prep: "let " <> elVar <> ": crate::UnknownType = " <> eCode <> "; "
            , apply: ql.varName <> ".push_back(" <> elVar <> "); "
            }

-- | Deforest `Data.List.foldl step init (builder args... Nil)` directly into a
-- | local recursive fold over the builder's input structure with zero `List`
-- | heap allocations and borrowed `&T` ADT recursion when available.
