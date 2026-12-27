-- | Fused Option-returning intrinsic branch emission (`Array.index`, `Foreign.Object.lookup`, `Int.fromString`, etc.).
module Purust.CodeGen.Expr.LetOptBranch
  ( tryEmitFusedOptBranch
  ) where

import Prelude
import Control.Alternative (guard)
import PureScript.Backend.Optimizer.Syntax (BackendSyntax(..))
import PureScript.Backend.Optimizer.Semantics (NeutralExpr(..))
import Purust.Utf16 (rustStrLiteral)
import PureScript.Backend.Optimizer.CoreFn (ExprType(..), Ident(..), Literal(..))
import PureScript.Backend.Optimizer.CoreFn as CoreFn
import Data.String as String
import Data.Array as Array
import Data.Newtype (unwrap)
import Data.Tuple (Tuple(..))
import Data.Set as Set
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe, isJust, isNothing, maybe)
import Data.Either (Either(..))
import Purust.CodeGen.Types (UnboxedRetKind(..), FusedOptCall(..), LoopContext, ExprCtx)
import Purust.CodeGen.TypeRepr (boxUnbox, closedRecordStruct, codegenExprTypeWithValueEnums, exprChildren, freeVariables, isEffectNode, localVarName, sanitizeIdent, strVarIsBorrowSafe, stripCodegenWrappers, unboxedRetRustType, unwrapType)
import Purust.CodeGen.TypeRepr.Render (float32ExprType)
import Purust.CodeGen.Ir.Core (allDirectRecPropsValid, alwaysDiverges, hasLitRecordMentioning, inferTypeExpr, shadowReuseVars)
import Purust.CodeGen.Ir.Analysis (activeInt32Vars, argLoopContext, continuesLoop, countedUsizeExpr, evalEffectCode, extractFusedPeekBranchGuarded, matchFusedOptCall, resolveCountedOffset, stripEffectWrappers, varUsesTagOrField)
import Purust.CodeGen.Array.Analysis (executesInEffectBlockWith, inferEffectScalarLeafTyWith, maySetFastExnWith, onlyBorrowedRefValUses)
import Purust.CodeGen.Array.FlatRecFns (isPureDirectRecElem, producesDirectClosedRec)
import Purust.CodeGen.Array.FlatRecords (resolveFlatRec)
import Purust.CodeGen.Loop.Analysis (onlyBorrowedRefPropUses, detectUnboxedLetKind)
import Purust.CodeGen.Loop.SliceBceAnalysis (emitBceUsizeIndex)
import Purust.CodeGen.ReuseContextOps (borrowValueLocalExpr, isNarrowIntSlice)
import Purust.CodeGen.Expr.PrimEmit (emitFusedOptExpr)
import Purust.Opt.LoopVecOpt (onlyBorrowingArrayReads)
import Purust.Opt.LoopInPlaceCompact (matchSuffixCopyArm)

tryEmitFusedOptBranch :: ExprCtx -> String -> Map.Map String ExprType -> Maybe LoopContext -> NeutralExpr -> NeutralExpr -> Maybe String
tryEmitFusedOptBranch { emitExpr, renames, valueEnums, currentMod, allZeroArity, reuseContext, boxCtx, mbLoop, aritiesMap, globalClassFields, bound, alive, inEffectBlock } name newBound newMbLoop val body =
  let
      fusedOptBranch = case matchFusedOptCall currentMod val of
        Just optCall ->
          let fieldVar = "__purust_opt_" <> name
          in case extractFusedPeekBranchGuarded name fieldVar body of
            Just br | isNothing reuseContext.targetArrayPush -> Just { optCall, fieldVar, guard: br.guard, justArm: br.justArm, nothingArm: br.nothingArm, continuation: Nothing }
            _ -> case stripCodegenWrappers body of
              NeutralExpr (Let nextMbId nextLvl nextVal nextBody)
                | not (Set.member name (freeVariables nextBody))
                , Just br <- extractFusedPeekBranchGuarded name fieldVar nextVal ->
                    let nextName = case nextMbId of
                          Just (Ident nn) -> sanitizeIdent nn
                          Nothing -> "lvl_" <> show (unwrap nextLvl)
                    in Just { optCall, fieldVar, guard: br.guard, justArm: br.justArm, nothingArm: br.nothingArm, continuation: Just { nextName, nextVal, nextBody } }
              _ -> Nothing
        Nothing -> case stripCodegenWrappers val of
          NeutralExpr (Let innerMbId innerLvl innerVal innerBody)
            | Just optCall <- matchFusedOptCall currentMod innerVal ->
                let innerName = case innerMbId of
                      Just (Ident nn) -> sanitizeIdent nn
                      Nothing -> "lvl_" <> show (unwrap innerLvl)
                    fieldVar = "__purust_opt_" <> innerName
                in case extractFusedPeekBranchGuarded innerName fieldVar innerBody of
                  Just br -> Just { optCall, fieldVar, guard: br.guard, justArm: br.justArm, nothingArm: br.nothingArm, continuation: Just { nextName: name, nextVal: val, nextBody: body } }
                  Nothing -> Nothing
          _ -> Nothing
      emitFusedOptBranch info =
        let guardVars = case info.guard of
              Just g -> freeVariables g
              Nothing -> Set.empty
            branchVars = Set.union guardVars (Set.union (freeVariables info.justArm) (freeVariables info.nothingArm))
            contVars = case info.continuation of
              Just c -> freeVariables c.nextBody
              Nothing -> Set.empty
            ajOpt = if isNothing info.continuation then reuseContext.altFailJoin else Nothing
            ajOptAlive = case ajOpt of
              Just aj -> aj.fbAlive
              Nothing -> Set.empty
            aliveAfterOpt = Set.unions [ alive, branchVars, contVars, ajOptAlive ]
            noClosureCaptureOpt targetVar = go
              where
              go e@(NeutralExpr syn') = case syn' of
                Abs _ _ -> not (Set.member targetVar (freeVariables e))
                UncurriedAbs _ _ -> not (Set.member targetVar (freeVariables e))
                UncurriedEffectAbs _ _ -> not (Set.member targetVar (freeVariables e))
                EffectDefer _ -> not (Set.member targetVar (freeVariables e))
                LetRec _ _ _ -> not (Set.member targetVar (freeVariables e))
                Let lId lLvl lVal lBody ->
                  let lNm = case lId of
                        Just (Ident s) -> sanitizeIdent s
                        Nothing -> "lvl_" <> show (unwrap lLvl)
                  in go lVal && (lNm == targetVar || go lBody)
                _ -> Array.all go (exprChildren e)
            arrSliceOptMode = case info.optCall of
              OptArrayIndex arrExpr idxExpr -> case localVarName arrExpr of
                Just arrNm | Just ip <- reuseContext.inPlaceCompact, ip.arrVar == arrNm ->
                  Just { kind: "inplace", sv: ip.vecVar, idxExpr, adtElTy: Nothing, flatRec: Nothing }
                Just arrNm | Just sv <- Map.lookup arrNm reuseContext.intArraySliceVars ->
                  Just { kind: if Set.member arrNm reuseContext.polyIntSliceVars then "int_poly" else if isNarrowIntSlice reuseContext arrNm then "int32" else "int", sv, idxExpr, adtElTy: Nothing, flatRec: Nothing }
                Just arrNm | Just sv <- Map.lookup arrNm reuseContext.numArraySliceVars ->
                  Just { kind: "num", sv, idxExpr, adtElTy: Nothing, flatRec: Nothing }
                Just arrNm | Just sv <- Map.lookup arrNm reuseContext.f32ArraySliceVars ->
                  Just { kind: "f32", sv, idxExpr, adtElTy: Nothing, flatRec: Nothing }
                Just arrNm | Just ai <- Map.lookup arrNm reuseContext.adtArraySliceVars ->
                  let elTy = case Map.lookup arrNm bound of
                        Just t -> case unwrapType t of
                          Array et -> Just et
                          _ -> Nothing
                        Nothing -> Nothing
                  in Just { kind: if ai.isScalarAdt then "adt_scalar" else "adt_ref", sv: ai.sliceVar, idxExpr, adtElTy: elTy, flatRec: Nothing }
                Just arrNm | Just fr <- Map.lookup arrNm reuseContext.flatRecSliceVars ->
                  Just { kind: "flat_rec", sv: fr.sliceVar, idxExpr, adtElTy: Nothing, flatRec: Just { structName: fr.structName, fieldSet: fr.fieldSet } }
                Just arrNm | Just sv <- Map.lookup arrNm reuseContext.boxedArraySliceVars ->
                  Just { kind: "boxed", sv, idxExpr, adtElTy: Nothing, flatRec: Nothing }
                Just arrNm
                  | isNothing info.continuation
                  , isNothing info.guard
                  , noClosureCaptureOpt info.fieldVar info.justArm
                  , onlyBorrowedRefValUses currentMod reuseContext.stWorkerSpecs info.fieldVar info.justArm
                  , Set.member arrNm reuseContext.borrowedRefValVars
                      || (not (Set.member arrNm (freeVariables info.justArm))
                          && not (case newMbLoop of
                               Just l -> l.tco && Array.elem arrNm l.params
                               Nothing -> false))
                  , codegenExprTypeWithValueEnums valueEnums currentMod false (fromMaybe Any (Map.lookup arrNm bound)) == "crate::UnknownType"
                  , not (Map.member arrNm reuseContext.unboxedVars)
                  , not (Map.member arrNm reuseContext.snocVecParams)
                  , not (Map.member arrNm reuseContext.snocStrParams)
                  , not (Map.member arrNm reuseContext.stackListParams)
                  , not (Map.member arrNm reuseContext.twoListQueues)
                  , not (Map.member arrNm reuseContext.worklistTupleParams)
                  , not (Map.member arrNm reuseContext.intSTArrVars)
                  , not (Map.member arrNm reuseContext.borrowedFrozenSTArrs) ->
                    Just { kind: "arr_cow", sv: arrNm, idxExpr, adtElTy: Nothing, flatRec: Nothing }
                _ -> Nothing
              OptCharAt idxExpr strExpr -> case localVarName strExpr of
                Just strNm | Just sv <- Map.lookup strNm reuseContext.asciiStrByteSliceVars ->
                  Just { kind: "ascii_str_byte", sv, idxExpr, adtElTy: Nothing, flatRec: Nothing }
                _ -> Nothing
              OptForeignObjectLookup keyExpr objExpr -> case localVarName objExpr of
                Just objNm
                  | Just guardRef <- Map.lookup objNm reuseContext.hoistedForeignObjVars
                  , isNothing info.continuation
                  , noClosureCaptureOpt info.fieldVar info.justArm
                  , maybe true (noClosureCaptureOpt info.fieldVar) info.guard ->
                    Just { kind: "fo_ref", sv: guardRef, idxExpr: keyExpr, adtElTy: Nothing, flatRec: Nothing }
                _ -> Nothing
              _ -> Nothing
            updateOrSelfTarget = case info.guard, info.optCall of
              Nothing, OptArrayUpdateAt idxExpr valExpr arrExpr
                | Just arrNm <- localVarName arrExpr
                , not (Set.member arrNm (case info.continuation of
                    Just _ -> Set.union alive contVars
                    Nothing -> alive))
                , not (Set.member arrNm ajOptAlive)
                , not (Set.member arrNm (freeVariables info.justArm))
                , Set.member arrNm (freeVariables info.nothingArm)
                , not (Set.member arrNm boxCtx.borrowedRefValVars)
                , not (Map.member arrNm boxCtx.unboxedVars)
                , not (Map.member arrNm boxCtx.intArraySliceVars)
                , not (Map.member arrNm boxCtx.numArraySliceVars)
                , not (Map.member arrNm boxCtx.f32ArraySliceVars)
                , not (Map.member arrNm boxCtx.boxedArraySliceVars)
                , not (Map.member arrNm boxCtx.flatRecSliceVars)
                , codegenExprTypeWithValueEnums valueEnums currentMod false (fromMaybe Any (Map.lookup arrNm bound)) == "crate::UnknownType" ->
                    Just { arrNm, idxExpr, valExpr }
              _, _ -> Nothing
            Tuple optBind optExpr = case arrSliceOptMode of
              Just { kind: "fo_ref", sv, idxExpr: keyExpr } ->
                let Tuple kBind kRef = case stripCodegenWrappers keyExpr of
                      NeutralExpr (Lit (LitString s)) -> Tuple "" (rustStrLiteral s)
                      _ -> case localVarName keyExpr of
                        Just knm | Set.member knm boxCtx.borrowedStrVars -> Tuple "" knm
                        Just knm | Set.member knm boxCtx.stackStrVars -> Tuple "" (knm <> ".as_str()")
                        Just knm | let kr = codegenExprTypeWithValueEnums valueEnums currentMod false (fromMaybe Any (Map.lookup knm bound)) in kr == "purust_core::PursString" || kr == "String" ->
                          Tuple "" (knm <> ".as_str()")
                        _ ->
                          let kRaw = emitExpr renames valueEnums currentMod allZeroArity boxCtx (argLoopContext mbLoop) aritiesMap globalClassFields bound aliveAfterOpt false keyExpr
                              kCode = boxUnbox renames valueEnums globalClassFields currentMod String (inferTypeExpr currentMod aritiesMap globalClassFields bound keyExpr) kRaw
                          in Tuple ("let __purust_fo_k: purust_core::PursString = " <> kCode <> "; ") "__purust_fo_k.as_str()"
                in Tuple kBind (sv <> ".get_indexed(" <> kRef <> ")")
              Just { kind: "inplace", sv, idxExpr } ->
                let idxRaw = emitExpr renames valueEnums currentMod allZeroArity boxCtx (argLoopContext mbLoop) aritiesMap globalClassFields bound aliveAfterOpt false idxExpr
                    idxCode = boxUnbox renames valueEnums globalClassFields currentMod Int (inferTypeExpr currentMod aritiesMap globalClassFields bound idxExpr) idxRaw
                in Tuple "" ("{ let __ip_i: i64 = " <> idxCode <> "; if __ip_i >= 0 && (__ip_i as usize) < " <> sv <> ".len() { std::option::Option::Some(std::mem::replace(&mut " <> sv <> "[__ip_i as usize], purust_core::Value::Unit)) } else { std::option::Option::None } }")
              Just { kind: "ascii_str_byte", sv, idxExpr } ->
                let idxRaw = emitExpr renames valueEnums currentMod allZeroArity boxCtx (argLoopContext mbLoop) aritiesMap globalClassFields bound aliveAfterOpt false idxExpr
                    idxCode = boxUnbox renames valueEnums globalClassFields currentMod Int (inferTypeExpr currentMod aritiesMap globalClassFields bound idxExpr) idxRaw
                in Tuple "" ("{ let __cu_i: i64 = " <> idxCode <> "; if __cu_i >= 0 { " <> sv <> ".get(__cu_i as usize).map(|&__b| (__b & 0x7F) as char) } else { std::option::Option::None } }")
              Just { kind: "int_poly", sv, idxExpr } ->
                let idxRaw = emitExpr renames valueEnums currentMod allZeroArity boxCtx (argLoopContext mbLoop) aritiesMap globalClassFields bound aliveAfterOpt false idxExpr
                    idxCode = boxUnbox renames valueEnums globalClassFields currentMod Int (inferTypeExpr currentMod aritiesMap globalClassFields bound idxExpr) idxRaw
                in Tuple "" ("{ let __ia_i: i64 = " <> idxCode <> "; if __ia_i >= 0 { " <> sv <> ".get_opt_i64(__ia_i as usize) } else { std::option::Option::None } }")
              Just { kind: "int32", sv, idxExpr } ->
                let idxRaw = emitExpr renames valueEnums currentMod allZeroArity boxCtx (argLoopContext mbLoop) aritiesMap globalClassFields bound aliveAfterOpt false idxExpr
                    idxCode = boxUnbox renames valueEnums globalClassFields currentMod Int (inferTypeExpr currentMod aritiesMap globalClassFields bound idxExpr) idxRaw
                in Tuple "" ("{ let __ia_i: i64 = " <> idxCode <> "; if __ia_i >= 0 { " <> sv <> ".get(__ia_i as usize).copied().map(|__x| __x as i64) } else { std::option::Option::None } }")
              Just { kind: "int", sv, idxExpr } ->
                let idxRaw = emitExpr renames valueEnums currentMod allZeroArity boxCtx (argLoopContext mbLoop) aritiesMap globalClassFields bound aliveAfterOpt false idxExpr
                    idxCode = boxUnbox renames valueEnums globalClassFields currentMod Int (inferTypeExpr currentMod aritiesMap globalClassFields bound idxExpr) idxRaw
                in Tuple "" ("{ let __ia_i: i64 = " <> idxCode <> "; if __ia_i >= 0 { " <> sv <> ".get(__ia_i as usize).copied() } else { std::option::Option::None } }")
              Just { kind: "num", sv, idxExpr } ->
                let idxRaw = emitExpr renames valueEnums currentMod allZeroArity boxCtx (argLoopContext mbLoop) aritiesMap globalClassFields bound aliveAfterOpt false idxExpr
                    idxCode = boxUnbox renames valueEnums globalClassFields currentMod Int (inferTypeExpr currentMod aritiesMap globalClassFields bound idxExpr) idxRaw
                in Tuple "" ("{ let __na_i: i64 = " <> idxCode <> "; if __na_i >= 0 { " <> sv <> ".get(__na_i as usize).copied() } else { std::option::Option::None } }")
              Just { kind: "f32", sv, idxExpr } ->
                let idxRaw = emitExpr renames valueEnums currentMod allZeroArity boxCtx (argLoopContext mbLoop) aritiesMap globalClassFields bound aliveAfterOpt false idxExpr
                    idxCode = boxUnbox renames valueEnums globalClassFields currentMod Int (inferTypeExpr currentMod aritiesMap globalClassFields bound idxExpr) idxRaw
                in Tuple "" ("{ let __fa_i: i64 = " <> idxCode <> "; if __fa_i >= 0 { " <> sv <> ".get(__fa_i as usize).copied() } else { std::option::Option::None } }")
              Just { kind: "adt_ref", sv, idxExpr } ->
                let idxRaw = emitExpr renames valueEnums currentMod allZeroArity boxCtx (argLoopContext mbLoop) aritiesMap globalClassFields bound aliveAfterOpt false idxExpr
                    idxCode = boxUnbox renames valueEnums globalClassFields currentMod Int (inferTypeExpr currentMod aritiesMap globalClassFields bound idxExpr) idxRaw
                in Tuple "" ("{ let __ba_i: i64 = " <> idxCode <> "; if __ba_i >= 0 { " <> sv <> ".get(__ba_i as usize).copied() } else { std::option::Option::None } }")
              Just { kind: "arr_cow", sv: arrNm, idxExpr } ->
                let idxRaw = emitExpr renames valueEnums currentMod allZeroArity boxCtx (argLoopContext mbLoop) aritiesMap globalClassFields bound aliveAfterOpt false idxExpr
                    idxCode = boxUnbox renames valueEnums globalClassFields currentMod Int (inferTypeExpr currentMod aritiesMap globalClassFields bound idxExpr) idxRaw
                    recv = if Set.member arrNm boxCtx.borrowedRefValVars then arrNm else "(&" <> arrNm <> ")"
                in Tuple "" (recv <> ".array_get_cow(" <> idxCode <> ")")
              Just { sv, idxExpr } ->
                let idxRaw = emitExpr renames valueEnums currentMod allZeroArity boxCtx (argLoopContext mbLoop) aritiesMap globalClassFields bound aliveAfterOpt false idxExpr
                    idxCode = boxUnbox renames valueEnums globalClassFields currentMod Int (inferTypeExpr currentMod aritiesMap globalClassFields bound idxExpr) idxRaw
                in Tuple "" ("{ let __ba_i: i64 = " <> idxCode <> "; if __ba_i >= 0 { " <> sv <> ".get(__ba_i as usize) } else { std::option::Option::None } }")
              Nothing ->
                if isJust updateOrSelfTarget then Tuple "" ""
                else emitFusedOptExpr emitExpr renames valueEnums currentMod allZeroArity boxCtx mbLoop aritiesMap globalClassFields bound aliveAfterOpt info.optCall
            optArrayClosedRecTy = case info.optCall of
              OptArrayIndex arrExpr _ ->
                let stripFA (ForAll _ inner) = stripFA inner
                    stripFA t = t
                    fromArr = case stripFA (inferTypeExpr currentMod aritiesMap globalClassFields bound arrExpr) of
                      Array el | isJust (closedRecordStruct reuseContext.typedRecordLayouts renames reuseContext.knownRecordShapes el) -> Just el
                      _ -> Nothing
                in case fromArr of
                  Just rTy -> Just rTy
                  Nothing ->
                    let valTy = stripFA (inferTypeExpr currentMod aritiesMap globalClassFields bound val)
                    in case valTy of
                      ADT "Maybe" _ [ el ] | isJust (closedRecordStruct reuseContext.typedRecordLayouts renames reuseContext.knownRecordShapes el) -> Just el
                      CoreFn.TypeApp f [ el ] | isJust (closedRecordStruct reuseContext.typedRecordLayouts renames reuseContext.knownRecordShapes el) -> case unwrapType f of
                        ADT "Maybe" _ _ -> Just el
                        _ -> Nothing
                      _ | isJust (closedRecordStruct reuseContext.typedRecordLayouts renames reuseContext.knownRecordShapes valTy) -> Just valTy
                      _ -> Nothing
              _ -> Nothing
            justBound = case arrSliceOptMode of
              Just { kind: "ascii_str_byte" } -> Map.insert info.fieldVar Char bound
              Just { kind: "int_poly" } -> Map.insert info.fieldVar Int bound
              Just { kind: "int32" } -> Map.insert info.fieldVar Int bound
              Just { kind: "int" } -> Map.insert info.fieldVar Int bound
              Just { kind: "num" } -> Map.insert info.fieldVar Number bound
              Just { kind: "f32" } -> Map.insert info.fieldVar float32ExprType bound
              Just { kind: "adt_scalar", adtElTy: Just et } -> Map.insert info.fieldVar et bound
              Just { kind: "adt_ref", adtElTy: Just et } -> Map.insert info.fieldVar et bound
              Just _ -> Map.insert info.fieldVar (fromMaybe Any optArrayClosedRecTy) bound
              Nothing -> case info.optCall of
                OptIntFromString _ _ -> Map.insert info.fieldVar Int bound
                OptStrIndexOf _ _ -> Map.insert info.fieldVar Int bound
                OptStrIndexOfStartingAt _ _ _ -> Map.insert info.fieldVar Int bound
                OptStrLastIndexOf _ _ -> Map.insert info.fieldVar Int bound
                OptStrLastIndexOfStartingAt _ _ _ -> Map.insert info.fieldVar Int bound
                OptArrayFindIndex _ _ -> Map.insert info.fieldVar Int bound
                OptCharToEnum _ -> Map.insert info.fieldVar Char bound
                OptCharAt _ _ -> Map.insert info.fieldVar Char bound
                OptArrayIndex _ _ -> Map.insert info.fieldVar (fromMaybe Any optArrayClosedRecTy) bound
                _ -> Map.insert info.fieldVar Any bound
            valBindCode = case arrSliceOptMode of
              Just { kind: "ascii_str_byte" } -> "let mut " <> info.fieldVar <> ": char = __purust_opt_raw;\n        "
              Just { kind: "int_poly" } -> "let mut " <> info.fieldVar <> ": i64 = __purust_opt_raw;\n        "
              Just { kind: "int32" } -> "let mut " <> info.fieldVar <> ": i64 = __purust_opt_raw;\n        "
              Just { kind: "int" } -> "let mut " <> info.fieldVar <> ": i64 = __purust_opt_raw;\n        "
              Just { kind: "num" } -> "let mut " <> info.fieldVar <> ": f64 = __purust_opt_raw;\n        "
              Just { kind: "f32" } -> "let mut " <> info.fieldVar <> ": f32 = __purust_opt_raw;\n        "
              Just { kind: "arr_cow" } -> "let " <> info.fieldVar <> ": &crate::UnknownType = &*__purust_opt_cow;\n        "
              Just _ -> ""
              Nothing -> case info.optCall of
                OptFromString _ -> "let mut " <> info.fieldVar <> " = crate::mk_number(__purust_opt_raw);\n        "
                OptIntFromString _ _ -> "let mut " <> info.fieldVar <> ": i64 = __purust_opt_raw;\n        "
                OptStrIndexOf _ _ -> "let mut " <> info.fieldVar <> ": i64 = __purust_opt_raw;\n        "
                OptStrIndexOfStartingAt _ _ _ -> "let mut " <> info.fieldVar <> ": i64 = __purust_opt_raw;\n        "
                OptStrLastIndexOf _ _ -> "let mut " <> info.fieldVar <> ": i64 = __purust_opt_raw;\n        "
                OptStrLastIndexOfStartingAt _ _ _ -> "let mut " <> info.fieldVar <> ": i64 = __purust_opt_raw;\n        "
                OptArrayFindIndex _ _ -> "let mut " <> info.fieldVar <> ": i64 = __purust_opt_raw;\n        "
                OptCharToEnum _ -> "let mut " <> info.fieldVar <> ": char = __purust_opt_raw;\n        "
                OptCharAt _ _ -> "let mut " <> info.fieldVar <> ": char = __purust_opt_raw;\n        "
                OptArrayIndex _ _ -> ""
                OptArrayUpdateAt _ _ _ -> ""
                OptForeignObjectLookup _ _ -> ""
            somePat = case arrSliceOptMode of
              Just { kind: "inplace" } -> "mut " <> info.fieldVar
              Just { kind: "ascii_str_byte" } -> "__purust_opt_raw"
              Just { kind: "int_poly" } -> "__purust_opt_raw"
              Just { kind: "int32" } -> "__purust_opt_raw"
              Just { kind: "int" } -> "__purust_opt_raw"
              Just { kind: "num" } -> "__purust_opt_raw"
              Just { kind: "f32" } -> "__purust_opt_raw"
              Just { kind: "arr_cow" } -> "__purust_opt_cow"
              Just _ -> info.fieldVar
              Nothing -> case info.optCall of
                OptArrayIndex _ _ -> "mut " <> info.fieldVar
                OptArrayUpdateAt _ _ _ -> "mut " <> info.fieldVar
                OptForeignObjectLookup _ _ -> "mut " <> info.fieldVar
                _ -> "__purust_opt_raw"
            matchedVal = case arrSliceOptMode of
              Just { kind: "ascii_str_byte" } -> "__purust_opt_raw"
              Just { kind: "int_poly" } -> "__purust_opt_raw"
              Just { kind: "int32" } -> "__purust_opt_raw"
              Just { kind: "int" } -> "__purust_opt_raw"
              Just { kind: "num" } -> "__purust_opt_raw"
              Just { kind: "f32" } -> "__purust_opt_raw"
              Just { kind: "arr_cow" } -> "__purust_opt_cow"
              Just _ -> info.fieldVar
              Nothing -> case info.optCall of
                OptArrayIndex _ _ -> info.fieldVar
                OptArrayUpdateAt _ _ _ -> info.fieldVar
                OptForeignObjectLookup _ _ -> info.fieldVar
                _ -> "__purust_opt_raw"
            branchExprTy = case info.continuation of
              Just c -> inferTypeExpr currentMod aritiesMap globalClassFields newBound c.nextVal
              Nothing -> inferTypeExpr currentMod aritiesMap globalClassFields newBound body
            branchAlive = case info.continuation of
              Just _ -> Set.union alive contVars
              Nothing -> alive
            effContPlan = case inEffectBlock, info.continuation of
              true, Just c ->
                if localVarName c.nextBody == Just c.nextName then Just (Left unit)
                else case stripEffectWrappers c.nextBody of
                  NeutralExpr (EffectBind ebMbId ebLvl ebVal ebCont)
                    | localVarName (stripEffectWrappers ebVal) == Just c.nextName
                    , not (Set.member c.nextName (freeVariables ebCont)) ->
                        Just (Right { ebMbId, ebLvl, ebCont })
                  _ -> Nothing
              _, _ -> Nothing
            branchMbLoop = case effContPlan, info.continuation of
              Just (Left _), _ -> newMbLoop
              _, Just _ -> argLoopContext newMbLoop
              _, Nothing -> newMbLoop
            branchInEff = case effContPlan, info.continuation of
              Just _, _ -> true
              Nothing, Just _ -> false
              Nothing, Nothing -> inEffectBlock
            contUnboxedKind = case effContPlan, info.continuation of
              Nothing, Just c | varUsesTagOrField c.nextName c.nextBody ->
                detectUnboxedLetKind valueEnums currentMod reuseContext aritiesMap globalClassFields newBound c.nextVal
              _, _ -> Nothing
            branchUnboxedRet = case effContPlan, info.continuation of
              Just (Left _), _ -> reuseContext.targetUnboxedRet
              _, Just _ -> contUnboxedKind
              _, Nothing -> reuseContext.targetUnboxedRet
            mbDiscardedOptEffScalar = case effContPlan of
              Just (Right { ebMbId, ebLvl, ebCont }) ->
                let ebName = case ebMbId of
                      Just (Ident en) -> sanitizeIdent en
                      Nothing -> "lvl_" <> show (unwrap ebLvl)
                in if Set.member ebName (freeVariables ebCont) then Nothing
                   else case inferEffectScalarLeafTyWith valueEnums currentMod boxCtx aritiesMap globalClassFields justBound info.justArm
                           , inferEffectScalarLeafTyWith valueEnums currentMod boxCtx aritiesMap globalClassFields bound info.nothingArm of
                     Just t1, Just t2 | t1 == t2 -> Just t1
                     _, _ -> Nothing
              _ -> Nothing
            armReuse = boxCtx
              { targetUnboxedRet = branchUnboxedRet
              , targetCowStr = if isJust branchUnboxedRet then reuseContext.targetCowStr else false
              , targetUnboxedEffScalar = case effContPlan, info.continuation of
                  _, Nothing -> reuseContext.targetUnboxedEffScalar
                  Just (Left _), _ -> reuseContext.targetUnboxedEffScalar
                  Just (Right _), _ -> mbDiscardedOptEffScalar
                  _, _ -> Nothing
              , altFailJoin = ajOpt
              }
            justArmReuse0 = case arrSliceOptMode of
              Just { kind: "flat_rec", flatRec: Just fr } -> armReuse { directRecPtrVars = Map.insert info.fieldVar { structName: fr.structName, fieldSet: fr.fieldSet, ptrVar: info.fieldVar, isMut: false, stSlot: Nothing } armReuse.directRecPtrVars }
              Just { kind: "boxed" } -> armReuse { borrowedRefValVars = Set.insert info.fieldVar armReuse.borrowedRefValVars }
              Just { kind: "arr_cow" } -> armReuse { borrowedRefValVars = Set.insert info.fieldVar armReuse.borrowedRefValVars }
              Just { kind: "fo_ref" } -> armReuse { borrowedRefValVars = Set.insert info.fieldVar armReuse.borrowedRefValVars }
              Just { kind: "adt_scalar", adtElTy: Just _ } -> armReuse { borrowedAdtVars = Set.insert info.fieldVar armReuse.borrowedAdtVars }
              Just { kind: "adt_ref", adtElTy: Just _ } -> armReuse { borrowedAdtVars = Set.insert info.fieldVar armReuse.borrowedAdtVars }
              _ -> armReuse
            justArmReuse = case info.optCall of
              OptCharAt _ sExpr
                | (localVarName sExpr >>= \nm -> Map.lookup nm armReuse.knownAsciiStrVars) == Just "true"
                  || (case arrSliceOptMode of
                        Just { kind: "ascii_str_byte" } -> true
                        _ -> false) ->
                    justArmReuse0 { knownAsciiCharVars = Set.insert info.fieldVar justArmReuse0.knownAsciiCharVars }
              _ -> justArmReuse0
            guardReuse = case arrSliceOptMode of
              Just { kind: "flat_rec", flatRec: Just fr } -> boxCtx { directRecPtrVars = Map.insert info.fieldVar { structName: fr.structName, fieldSet: fr.fieldSet, ptrVar: info.fieldVar, isMut: false, stSlot: Nothing } boxCtx.directRecPtrVars }
              Just { kind: "boxed" } -> boxCtx { borrowedRefValVars = Set.insert info.fieldVar boxCtx.borrowedRefValVars }
              Just { kind: "fo_ref" } -> boxCtx { borrowedRefValVars = Set.insert info.fieldVar boxCtx.borrowedRefValVars }
              Just { kind: "adt_scalar", adtElTy: Just _ } -> boxCtx { borrowedAdtVars = Set.insert info.fieldVar boxCtx.borrowedAdtVars }
              Just { kind: "adt_ref", adtElTy: Just _ } -> boxCtx { borrowedAdtVars = Set.insert info.fieldVar boxCtx.borrowedAdtVars }
              _ -> boxCtx
            genArmWith curArmReuse armBound armExpr =
              if continuesLoop currentMod branchMbLoop armExpr || alwaysDiverges armExpr || isJust branchUnboxedRet || isJust curArmReuse.targetUnboxedEffScalar || isJust curArmReuse.altFailJoin then
                emitExpr renames valueEnums currentMod allZeroArity curArmReuse branchMbLoop aritiesMap globalClassFields armBound branchAlive branchInEff armExpr
              else if branchInEff then
                if executesInEffectBlockWith curArmReuse currentMod armExpr then
                  emitExpr renames valueEnums currentMod allZeroArity curArmReuse branchMbLoop aritiesMap globalClassFields armBound branchAlive true armExpr
                else
                  let raw = emitExpr renames valueEnums currentMod allZeroArity curArmReuse branchMbLoop aritiesMap globalClassFields armBound branchAlive false armExpr
                      boxed = boxUnbox renames valueEnums globalClassFields currentMod Any (inferTypeExpr currentMod aritiesMap globalClassFields armBound armExpr) raw
                  in evalEffectCode boxed
              else
                let actualTy = inferTypeExpr currentMod aritiesMap globalClassFields armBound armExpr
                    actStr = codegenExprTypeWithValueEnums valueEnums currentMod false actualTy
                    directBorrowedScalar = case localVarName armExpr of
                      Just vNm | Set.member vNm curArmReuse.borrowedRefValVars && (actStr == "crate::UnknownType" || actStr == "purust_core::Value") ->
                        case unwrapType branchExprTy of
                          Int -> Just ("(" <> vNm <> ").unwrap_int()")
                          Number -> Just ("(" <> vNm <> ").unwrap_number()")
                          Boolean -> Just ("(" <> vNm <> ").unwrap_bool()")
                          Char -> Just ("(" <> vNm <> ").unwrap_char()")
                          Func argTys _
                            | arity <- Array.length argTys
                            , arity >= 1 && arity <= 12
                            , codegenExprTypeWithValueEnums valueEnums currentMod false branchExprTy
                                == ("purust_core::Func" <> show arity <> "<" <> String.joinWith ", " (Array.replicate (arity + 1) "crate::UnknownType") <> ">") ->
                                Just ("(" <> vNm <> ").unwrap_func" <> show arity <> "()")
                          _ -> Nothing
                      _ -> Nothing
                in case directBorrowedScalar of
                  Just c -> c
                  Nothing ->
                    let raw = emitExpr renames valueEnums currentMod allZeroArity curArmReuse branchMbLoop aritiesMap globalClassFields armBound branchAlive false armExpr
                    in boxUnbox renames valueEnums globalClassFields currentMod branchExprTy actualTy raw
            justCode =
              let suffixCopyCodeMb = do
                    guard (isNothing info.guard && isNothing info.continuation && not branchInEff)
                    l <- branchMbLoop
                    guard l.tco
                    scSpec <- reuseContext.suffixCopySpec
                    Tuple arrExpr idxExpr <- case info.optCall of
                      OptArrayIndex aE iE -> Just (Tuple aE iE)
                      _ -> Nothing
                    guard (localVarName arrExpr == Just scSpec.arrVar && localVarName idxExpr == Just scSpec.idxParam)
                    sc <- matchSuffixCopyArm currentMod l.name l.params scSpec info.fieldVar info.justArm
                    let gAlive = Set.unions [ branchAlive, freeVariables sc.exitExpr, freeVariables sc.restArm, Set.singleton info.fieldVar ]
                        gRaw = emitExpr renames valueEnums currentMod allZeroArity (justArmReuse { targetUnboxedRet = Nothing, targetUnboxedEffScalar = Nothing, deadCellCandidates = Map.empty, targetArrayPush = Nothing }) (argLoopContext branchMbLoop) aritiesMap globalClassFields justBound gAlive false sc.gCond
                        gCode = boxUnbox renames valueEnums globalClassFields currentMod Boolean (inferTypeExpr currentMod aritiesMap globalClassFields justBound sc.gCond) gRaw
                        i32s = activeInt32Vars justArmReuse branchMbLoop
                        assignsCode = String.joinWith " " (map (\(Tuple pNm lit) -> case lit of
                          LitInt k -> pNm <> " = " <> show k <> (if Set.member pNm i32s then "_i32;" else ";")
                          LitBoolean b -> pNm <> " = " <> (if b then "true;" else "false;")
                          _ -> "") sc.constUpdates)
                        exitCode = genArmWith justArmReuse justBound sc.exitExpr
                        restCode = genArmWith justArmReuse justBound sc.restArm
                    case arrSliceOptMode of
                      Just { kind: "inplace" } -> Just $
                        "if " <> gCode <> " {\n" <>
                        "            if " <> scSpec.writeVar <> " < " <> scSpec.vecVar <> ".len() { std::mem::forget(std::mem::replace(&mut " <> scSpec.vecVar <> "[" <> scSpec.writeVar <> "], " <> info.fieldVar <> ")); } else { " <> scSpec.vecVar <> ".push(" <> info.fieldVar <> "); }\n" <>
                        "            " <> scSpec.writeVar <> " += 1;\n" <>
                        "            let __ip_next: usize = (" <> scSpec.idxParam <> " as usize) + 1;\n" <>
                        "            if " <> scSpec.writeVar <> " < __ip_next {\n" <>
                        "                let __ip_tail = " <> scSpec.vecVar <> ".len() - __ip_next;\n" <>
                        "                unsafe { std::ptr::copy(" <> scSpec.vecVar <> ".as_ptr().add(__ip_next), " <> scSpec.vecVar <> ".as_mut_ptr().add(" <> scSpec.writeVar <> "), __ip_tail); " <> scSpec.vecVar <> ".set_len(" <> scSpec.writeVar <> " + __ip_tail); }\n" <>
                        "            }\n" <>
                        "            " <> scSpec.writeVar <> " = " <> scSpec.vecVar <> ".len();\n" <>
                        "            " <> assignsCode <> "\n" <>
                        "            " <> exitCode <> "\n" <>
                        "        } else {\n" <>
                        "            " <> restCode <> "\n" <>
                        "        }"
                      Just { kind: "boxed", sv: slVar } -> do
                        svVecVar <- Map.lookup scSpec.svParam reuseContext.snocVecParams
                        Just $
                          "if " <> gCode <> " {\n" <>
                          "            " <> svVecVar <> ".push((*" <> info.fieldVar <> ").clone());\n" <>
                          "            let __ip_next: usize = (" <> scSpec.idxParam <> " as usize) + 1;\n" <>
                          "            if __ip_next < " <> slVar <> ".len() { " <> svVecVar <> ".extend_from_slice(&" <> slVar <> "[__ip_next..]); }\n" <>
                          "            " <> assignsCode <> "\n" <>
                          "            " <> exitCode <> "\n" <>
                          "        } else {\n" <>
                          "            " <> restCode <> "\n" <>
                          "        }"
                      _ -> Nothing
              in fromMaybe (genArmWith justArmReuse justBound info.justArm) suffixCopyCodeMb
            nothingCode = genArmWith armReuse bound info.nothingArm
            provenOptInt = case info.guard, info.optCall, reuseContext.countedLoopBounds of
              Nothing, OptArrayIndex arrExpr idxExpr, Just clb -> do
                arrNm <- localVarName arrExpr
                co <- resolveCountedOffset clb idxExpr
                case Map.lookup arrNm clb.provenIntSlices of
                  Just ps | co.base == ps.base && co.off >= ps.minOff && co.off <= ps.maxOff ->
                    let elem = ps.sliceVar <> "[" <> countedUsizeExpr clb co.off <> "]"
                        casted = if isNarrowIntSlice reuseContext arrNm then "(" <> elem <> " as i64)" else elem
                    in Just ("{\n        let mut " <> info.fieldVar <> ": i64 = " <> casted <> ";\n        " <> justCode <> "\n    }")
                  _ -> case Map.lookup arrNm clb.provenNumSlices of
                    Just ps | co.base == ps.base && co.off >= ps.minOff && co.off <= ps.maxOff ->
                      Just ("{\n        let mut " <> info.fieldVar <> ": f64 = " <> ps.sliceVar <> "[" <> countedUsizeExpr clb co.off <> "];\n        " <> justCode <> "\n    }")
                    _ -> Nothing
              _, _, _ -> Nothing
            provenBceOpt = case info.guard, arrSliceOptMode, reuseContext.sliceBce of
              Nothing, Just m, Just bce -> do
                srcNm <- case info.optCall of
                  OptArrayIndex arrExpr _ -> localVarName arrExpr
                  OptCharAt _ strExpr -> localVarName strExpr
                  _ -> Nothing
                uRaw <- emitBceUsizeIndex (activeInt32Vars reuseContext branchMbLoop) bce srcNm m.idxExpr
                let uExpr =
                      if uRaw == "__BCE_STATIC__" then
                        let idxRaw = emitExpr renames valueEnums currentMod allZeroArity boxCtx (argLoopContext mbLoop) aritiesMap globalClassFields bound aliveAfterOpt false m.idxExpr
                            idxCode = boxUnbox renames valueEnums globalClassFields currentMod Int (inferTypeExpr currentMod aritiesMap globalClassFields bound m.idxExpr) idxRaw
                        in "(" <> idxCode <> " as usize)"
                      else uRaw
                case m.kind of
                  "ascii_str_byte" -> Just ("{\n        let mut " <> info.fieldVar <> ": char = ((unsafe { *" <> m.sv <> ".get_unchecked(" <> uExpr <> ") }) & 0x7F) as char;\n        " <> justCode <> "\n    }")
                  "int32" -> Just ("{\n        let mut " <> info.fieldVar <> ": i64 = (unsafe { *" <> m.sv <> ".get_unchecked(" <> uExpr <> ") } as i64);\n        " <> justCode <> "\n    }")
                  "int" -> Just ("{\n        let mut " <> info.fieldVar <> ": i64 = unsafe { *" <> m.sv <> ".get_unchecked(" <> uExpr <> ") };\n        " <> justCode <> "\n    }")
                  "int_poly" -> Just ("{\n        let mut " <> info.fieldVar <> ": i64 = unsafe { " <> m.sv <> ".get_unchecked_i64(" <> uExpr <> ") };\n        " <> justCode <> "\n    }")
                  "num" -> Just ("{\n        let mut " <> info.fieldVar <> ": f64 = unsafe { *" <> m.sv <> ".get_unchecked(" <> uExpr <> ") };\n        " <> justCode <> "\n    }")
                  "f32" -> Just ("{\n        let mut " <> info.fieldVar <> ": f32 = unsafe { *" <> m.sv <> ".get_unchecked(" <> uExpr <> ") };\n        " <> justCode <> "\n    }")
                  "boxed" -> Just ("{\n        let " <> info.fieldVar <> " = unsafe { " <> m.sv <> ".get_unchecked(" <> uExpr <> ") };\n        " <> justCode <> "\n    }")
                  "flat_rec" -> Just ("{\n        let " <> info.fieldVar <> " = unsafe { " <> m.sv <> ".get_unchecked(" <> uExpr <> ") };\n        " <> justCode <> "\n    }")
                  _ -> Nothing
              _, _, _ -> Nothing
            ifExpr = case updateOrSelfTarget of
              Just u ->
                let aliveForIdx = Set.unions [ Set.delete u.arrNm aliveAfterOpt, Set.singleton u.arrNm, freeVariables u.valExpr ]
                    aliveForVal = Set.union (Set.delete u.arrNm aliveAfterOpt) (Set.singleton u.arrNm)
                    idxRaw = emitExpr renames valueEnums currentMod allZeroArity boxCtx (argLoopContext mbLoop) aritiesMap globalClassFields bound aliveForIdx false u.idxExpr
                    idxCode = boxUnbox renames valueEnums globalClassFields currentMod Int (inferTypeExpr currentMod aritiesMap globalClassFields bound u.idxExpr) idxRaw
                    valRaw = emitExpr renames valueEnums currentMod allZeroArity boxCtx (argLoopContext mbLoop) aritiesMap globalClassFields bound aliveForVal false u.valExpr
                    valCode = boxUnbox renames valueEnums globalClassFields currentMod Any (inferTypeExpr currentMod aritiesMap globalClassFields bound u.valExpr) valRaw
                    okPat = if info.fieldVar == "_" then "_" else "mut " <> info.fieldVar
                    isTcoArr = case branchMbLoop of
                      Just l -> l.tco && Array.elem u.arrNm l.params
                      Nothing -> false
                    restoreErr = if isTcoArr then u.arrNm <> " = __ua_orig;\n        " else "let mut " <> u.arrNm <> " = __ua_orig;\n        "
                in "match { let __ua_i: i64 = " <> idxCode <> "; let __ua_v = " <> valCode <> "; (" <> u.arrNm <> ").array_update_at_or_self(__ua_i, __ua_v) } {\n" <>
                   "        std::result::Result::Ok(" <> okPat <> ") => {\n            " <> justCode <> "\n        }\n" <>
                   "        std::result::Result::Err(__ua_orig) => {\n            " <> restoreErr <> nothingCode <> "\n        }\n" <>
                   "    }"
              Nothing -> case provenOptInt of
                Just directCode -> directCode
                Nothing -> case provenBceOpt of
                  Just directCode -> directCode
                  Nothing -> case info.guard of
                    Nothing ->
                      "if let std::option::Option::Some(" <> somePat <> ") = " <> optExpr <> " {\n        " <> valBindCode <> justCode <> "\n    } else {\n        " <> nothingCode <> "\n    }"
                    Just guardExpr ->
                      let guardAlive = Set.unions [ branchAlive, freeVariables info.justArm, freeVariables info.nothingArm, ajOptAlive, Set.singleton info.fieldVar ]
                          guardRaw = emitExpr renames valueEnums currentMod allZeroArity guardReuse (argLoopContext branchMbLoop) aritiesMap globalClassFields justBound guardAlive false guardExpr
                          guardCode = boxUnbox renames valueEnums globalClassFields currentMod Boolean (inferTypeExpr currentMod aritiesMap globalClassFields justBound guardExpr) guardRaw
                      in "{\n        let mut __purust_opt_match = std::option::Option::None;\n        if let std::option::Option::Some(" <> somePat <> ") = " <> optExpr <> " {\n            " <> valBindCode <> "if " <> guardCode <> " {\n                __purust_opt_match = std::option::Option::Some(" <> matchedVal <> ");\n            }\n        }\n        if let std::option::Option::Some(" <> somePat <> ") = __purust_opt_match {\n            " <> valBindCode <> justCode <> "\n        } else {\n            " <> nothingCode <> "\n        }\n    }"
        in case effContPlan, info.continuation of
          _, Nothing -> "{\n    " <> optBind <> ifExpr <> "\n}"
          Just (Left _), _ -> "{\n    " <> optBind <> ifExpr <> "\n}"
          Just (Right { ebMbId, ebLvl, ebCont }), _ ->
            let ebName = case ebMbId of
                  Just (Ident en) -> sanitizeIdent en
                  Nothing -> "lvl_" <> show (unwrap ebLvl)
                ebContVars = freeVariables ebCont
                ebMbLoop = case newMbLoop of
                  Just l | l.name == ebName -> Nothing
                  _ -> newMbLoop
                ebBound = Map.insert ebName Any bound
                ebReuse = shadowReuseVars [ ebName ] reuseContext
                ebContinues = continuesLoop currentMod ebMbLoop ebCont
                ebInline = ebContinues || executesInEffectBlockWith ebReuse currentMod ebCont
                ebRaw = emitExpr renames valueEnums currentMod allZeroArity ebReuse ebMbLoop aritiesMap globalClassFields ebBound alive true ebCont
                ebBodyCode = if ebInline || isEffectNode ebCont || isJust reuseContext.targetUnboxedEffScalar || isJust reuseContext.targetUnboxedRet then ebRaw else evalEffectCode ebRaw
                armsMayThrow = maySetFastExnWith reuseContext currentMod info.justArm || maySetFastExnWith reuseContext currentMod info.nothingArm
                fastExnDummy = case reuseContext.targetUnboxedEffScalar of
                  Just Unit -> "()"
                  Just Int -> "0_i64"
                  Just Number -> "0.0_f64"
                  Just Boolean -> "false"
                  Just Char -> "'\\0'"
                  _ -> "purust_core::Value::Unit"
                discardStmt = if isJust mbDiscardedOptEffScalar then "let _ = " <> ifExpr <> ";" else "drop(" <> ifExpr <> ");"
            in if armsMayThrow then
                 if Set.member ebName ebContVars then
                   "{\n    " <> optBind <> "let __purust_eff_val = " <> ifExpr <> ";\n    if purust_core::fast_exn::has_pending() {\n        " <> fastExnDummy <> "\n    } else {\n        let mut " <> ebName <> " = __purust_eff_val;\n        " <> ebBodyCode <> "\n    }\n}"
                 else
                   "{\n    " <> optBind <> discardStmt <> "\n    if purust_core::fast_exn::has_pending() {\n        " <> fastExnDummy <> "\n    } else {\n        " <> ebBodyCode <> "\n    }\n}"
               else
                 if Set.member ebName ebContVars then
                   "{\n    " <> optBind <> "let mut " <> ebName <> " = " <> ifExpr <> ";\n    " <> ebBodyCode <> "\n}"
                 else
                   "{\n    " <> optBind <> discardStmt <> "\n    " <> ebBodyCode <> "\n}"
          Nothing, Just c ->
            let contMbLoop = case newMbLoop of
                  Just l | l.name == c.nextName -> Nothing
                  _ -> newMbLoop
                mbBorrowedStrArrIdx = case info.guard, info.optCall, stripCodegenWrappers info.nothingArm of
                  Nothing, OptArrayIndex arrExpr idxExpr, NeutralExpr (Lit (LitString litStr))
                    | localVarName info.justArm == Just info.fieldVar
                    , Set.member c.nextName contVars
                    , isNothing contUnboxedKind
                    , Just arrNm <- localVarName arrExpr
                    , arrNm /= c.nextName
                    , isUnboxedStrArr <- Map.lookup arrNm reuseContext.unboxedVars == Just UnboxedStrArray
                    , isUnboxedStrArr || (codegenExprTypeWithValueEnums valueEnums currentMod false (fromMaybe Any (Map.lookup arrNm bound)) == "crate::UnknownType"
                        && not (Set.member arrNm reuseContext.borrowedRefValVars)
                        && not (Map.member arrNm reuseContext.unboxedVars)
                        && not (Map.member arrNm reuseContext.intArraySliceVars)
                        && not (Map.member arrNm reuseContext.numArraySliceVars)
                        && not (Map.member arrNm reuseContext.f32ArraySliceVars)
                        && not (Map.member arrNm reuseContext.boxedArraySliceVars))
                    , not (case contMbLoop of
                        Just l -> l.tco && Array.elem arrNm l.params && continuesLoop currentMod contMbLoop c.nextBody
                        Nothing -> false)
                    , strVarIsBorrowSafe currentMod aritiesMap reuseContext.strBorrowFns Nothing c.nextName c.nextBody
                    , onlyBorrowingArrayReads currentMod arrNm c.nextBody ->
                        Just { arrNm, idxExpr, litStr, isUnboxedStrArr }
                  _, _, _ -> Nothing
                mbBorrowedFlatRecIdx = case info.guard, info.optCall, arrSliceOptMode of
                  Nothing, OptArrayIndex _ idxExpr, Just { kind: "flat_rec", sv, flatRec: Just fr }
                    | isNothing mbBorrowedStrArrIdx
                    , localVarName info.justArm == Just info.fieldVar
                    , Set.member c.nextName contVars
                    , isNothing contUnboxedKind
                    , not (alwaysDiverges info.nothingArm)
                    , not (case contMbLoop of
                        Just l -> l.tco && Array.elem c.nextName l.params
                        Nothing -> false)
                    , noClosureCaptureOpt c.nextName c.nextBody ->
                        Just { sv, idxExpr, fr }
                  _, _, _ -> Nothing
                mbFlatRecLitIdx = case info.guard, info.optCall, arrSliceOptMode of
                  Nothing, OptArrayIndex arrExpr idxExpr, Nothing
                    | isNothing mbBorrowedStrArrIdx
                    , isNothing mbBorrowedFlatRecIdx
                    , localVarName info.justArm == Just info.fieldVar
                    , Set.member c.nextName contVars
                    , isNothing contUnboxedKind
                    , not (alwaysDiverges info.nothingArm)
                    , not (case contMbLoop of
                        Just l -> l.tco && Array.elem c.nextName l.params
                        Nothing -> false)
                    , noClosureCaptureOpt c.nextName c.nextBody
                    , NeutralExpr (Lit (LitArray elems)) <- stripCodegenWrappers arrExpr
                    , not (Array.null elems) && Array.length elems <= 32
                    , Just fr <- optArrayClosedRecTy >>= resolveFlatRec boxCtx renames
                    , Array.all (\el -> isPureDirectRecElem el && producesDirectClosedRec currentMod boxCtx fr.structName el) elems ->
                        Just { elems, idxExpr, fr }
                  _, _, _ -> Nothing
                mbBorrowedBoxedArrIdx = case info.guard, info.optCall, arrSliceOptMode of
                  Nothing, OptArrayIndex _ idxExpr, Just { kind: "boxed", sv }
                    | isNothing mbBorrowedStrArrIdx
                    , localVarName info.justArm == Just info.fieldVar
                    , Set.member c.nextName contVars
                    , isNothing contUnboxedKind
                    , codegenExprTypeWithValueEnums valueEnums currentMod false branchExprTy == "crate::UnknownType"
                    , not (alwaysDiverges info.nothingArm)
                    , not (case contMbLoop of
                        Just l -> l.tco && Array.elem c.nextName l.params
                        Nothing -> false)
                    , onlyBorrowedRefValUses currentMod reuseContext.stWorkerSpecs c.nextName c.nextBody ->
                        let mbRec = do
                              guard (onlyBorrowedRefPropUses c.nextName c.nextBody)
                              rec <- closedRecordStruct reuseContext.typedRecordLayouts renames reuseContext.knownRecordShapes branchExprTy
                              guard (rec.structName /= "Record_a")
                              guard (allDirectRecPropsValid c.nextName rec.fieldSet c.nextBody)
                              guard (not (hasLitRecordMentioning c.nextName c.nextBody))
                              pure rec
                        in Just { sv, idxExpr, mbRec }
                  _, _, _ -> Nothing
            in case mbBorrowedFlatRecIdx, mbFlatRecLitIdx, mbBorrowedStrArrIdx, mbBorrowedBoxedArrIdx of
              Just bfi, _, _, _ ->
                let contBound = Map.insert c.nextName branchExprTy bound
                    idxRaw = emitExpr renames valueEnums currentMod allZeroArity boxCtx (argLoopContext mbLoop) aritiesMap globalClassFields bound aliveAfterOpt false bfi.idxExpr
                    idxCode = boxUnbox renames valueEnums globalClassFields currentMod Int (inferTypeExpr currentMod aritiesMap globalClassFields bound bfi.idxExpr) idxRaw
                    idxVar = "__dr_idx_" <> c.nextName
                    fbVar = "__dr_fb_" <> c.nextName
                    ptrVar = "__dr_rr_" <> c.nextName
                    nothingRecCtx = boxCtx { targetUnboxedRet = Just (UnboxedClosedRecord bfi.fr.structName) }
                    nothingRecCode = emitExpr renames valueEnums currentMod allZeroArity nothingRecCtx branchMbLoop aritiesMap globalClassFields bound branchAlive false info.nothingArm
                    drReuse = reuseContext
                      { unboxedVars = Map.delete c.nextName reuseContext.unboxedVars
                      , directRecPtrVars = Map.insert c.nextName { structName: bfi.fr.structName, fieldSet: bfi.fr.fieldSet, ptrVar, isMut: false, stSlot: Nothing } reuseContext.directRecPtrVars
                      , borrowedRefValVars = Set.delete c.nextName reuseContext.borrowedRefValVars
                      }
                    contCode = emitExpr renames valueEnums currentMod allZeroArity drReuse contMbLoop aritiesMap globalClassFields contBound alive inEffectBlock c.nextBody
                in "{\n    let " <> idxVar <> ": i64 = " <> idxCode <> ";\n    let " <> fbVar <> ": purust_core::" <> bfi.fr.structName <> ";\n    let " <> ptrVar <> ": &purust_core::" <> bfi.fr.structName <> " = if let std::option::Option::Some(__el) = (if " <> idxVar <> " >= 0 { " <> bfi.sv <> ".get(" <> idxVar <> " as usize) } else { std::option::Option::None }) {\n        __el\n    } else {\n        " <> fbVar <> " = " <> nothingRecCode <> ";\n        &" <> fbVar <> "\n    };\n    " <> contCode <> "\n}"
              Nothing, Just fli, _, _ ->
                let contBound = Map.insert c.nextName branchExprTy bound
                    idxRaw = emitExpr renames valueEnums currentMod allZeroArity boxCtx (argLoopContext mbLoop) aritiesMap globalClassFields bound aliveAfterOpt false fli.idxExpr
                    idxCode = boxUnbox renames valueEnums globalClassFields currentMod Int (inferTypeExpr currentMod aritiesMap globalClassFields bound fli.idxExpr) idxRaw
                    valVar = "__dr_val_" <> c.nextName
                    elemRecCtx = boxCtx { targetUnboxedRet = Just (UnboxedClosedRecord fli.fr.structName) }
                    armsCode = String.joinWith ", " (Array.mapWithIndex (\i el ->
                      show i <> " => " <> emitExpr renames valueEnums currentMod allZeroArity elemRecCtx branchMbLoop aritiesMap globalClassFields bound aliveAfterOpt false el
                    ) fli.elems)
                    nothingRecCode = emitExpr renames valueEnums currentMod allZeroArity elemRecCtx branchMbLoop aritiesMap globalClassFields bound branchAlive false info.nothingArm
                    drReuse = reuseContext
                      { unboxedVars = Map.delete c.nextName reuseContext.unboxedVars
                      , directRecPtrVars = Map.insert c.nextName { structName: fli.fr.structName, fieldSet: fli.fr.fieldSet, ptrVar: "(&" <> valVar <> ")", isMut: false, stSlot: Nothing } reuseContext.directRecPtrVars
                      , borrowedRefValVars = Set.delete c.nextName reuseContext.borrowedRefValVars
                      }
                    contCode = emitExpr renames valueEnums currentMod allZeroArity drReuse contMbLoop aritiesMap globalClassFields contBound alive inEffectBlock c.nextBody
                in "{\n    let " <> valVar <> ": purust_core::" <> fli.fr.structName <> " = match (" <> idxCode <> ") { " <> armsCode <> ", _ => " <> nothingRecCode <> " };\n    " <> contCode <> "\n}"
              Nothing, Nothing, Just bsi, _ ->
                let idxRaw = emitExpr renames valueEnums currentMod allZeroArity boxCtx (argLoopContext mbLoop) aritiesMap globalClassFields bound (Set.insert bsi.arrNm (Set.union alive contVars)) false bsi.idxExpr
                    idxCode = boxUnbox renames valueEnums globalClassFields currentMod Int (inferTypeExpr currentMod aritiesMap globalClassFields bound bsi.idxExpr) idxRaw
                    cowVar = "__purust_cow_" <> c.nextName
                    contBound = Map.insert c.nextName String bound
                    nextAscii =
                      if bsi.isUnboxedStrArr then
                        Map.insert c.nextName ("(" <> bsi.arrNm <> ".is_ascii() && " <> rustStrLiteral bsi.litStr <> ".is_ascii())") reuseContext.knownAsciiStrVars
                      else Map.delete c.nextName reuseContext.knownAsciiStrVars
                    contReuse = reuseContext
                      { unboxedVars = Map.delete c.nextName reuseContext.unboxedVars
                      , borrowedStrVars = Set.insert c.nextName reuseContext.borrowedStrVars
                      , stackStrVars = Set.delete c.nextName reuseContext.stackStrVars
                      , knownAsciiStrVars = nextAscii
                      }
                    contCode = emitExpr renames valueEnums currentMod allZeroArity contReuse contMbLoop aritiesMap globalClassFields contBound (Set.insert bsi.arrNm alive) inEffectBlock c.nextBody
                in if bsi.isUnboxedStrArr then
                     "{\n    let mut " <> c.nextName <> ": &str = " <> bsi.arrNm <> ".get_str(" <> idxCode <> ").unwrap_or(" <> rustStrLiteral bsi.litStr <> ");\n    " <> contCode <> "\n}"
                   else
                     "{\n    let " <> cowVar <> " = (" <> borrowValueLocalExpr reuseContext bsi.arrNm <> ").array_get_str_cow(" <> idxCode <> ");\n    let mut " <> c.nextName <> ": &str = " <> cowVar <> ".as_deref().unwrap_or(" <> rustStrLiteral bsi.litStr <> ");\n    " <> contCode <> "\n}"
              Nothing, Nothing, Nothing, Just bbi ->
                let contBound = Map.insert c.nextName branchExprTy bound
                in case bbi.mbRec of
                  Just rec ->
                    let idxRaw = emitExpr renames valueEnums currentMod allZeroArity boxCtx (argLoopContext mbLoop) aritiesMap globalClassFields bound aliveAfterOpt false bbi.idxExpr
                        idxCode = boxUnbox renames valueEnums globalClassFields currentMod Int (inferTypeExpr currentMod aritiesMap globalClassFields bound bbi.idxExpr) idxRaw
                        idxVar = "__dr_idx_" <> c.nextName
                        ptrVar = "__dr_rr_" <> c.nextName
                        getOpt = "if " <> idxVar <> " >= 0 { " <> bbi.sv <> ".get(" <> idxVar <> " as usize) } else { std::option::Option::None }"
                        drReuse = reuseContext
                          { unboxedVars = Map.delete c.nextName reuseContext.unboxedVars
                          , directRecPtrVars = Map.insert c.nextName { structName: rec.structName, fieldSet: rec.fieldSet, ptrVar, isMut: false, stSlot: Nothing } reuseContext.directRecPtrVars
                          , borrowedRefValVars = Set.delete c.nextName reuseContext.borrowedRefValVars
                          }
                        fastContCode = emitExpr renames valueEnums currentMod allZeroArity drReuse contMbLoop aritiesMap globalClassFields contBound alive inEffectBlock c.nextBody
                        fbReuse = reuseContext
                          { unboxedVars = Map.delete c.nextName reuseContext.unboxedVars
                          , directRecPtrVars = Map.delete c.nextName reuseContext.directRecPtrVars
                          }
                        fbContCode = emitExpr renames valueEnums currentMod allZeroArity fbReuse contMbLoop aritiesMap globalClassFields contBound alive inEffectBlock c.nextBody
                    in "{\n    let " <> idxVar <> ": i64 = " <> idxCode <> ";\n    if let std::option::Option::Some(" <> ptrVar <> ") = " <> getOpt <> ".and_then(purust_core::" <> rec.structName <> "::borrow_from_value) {\n        " <> fastContCode <> "\n    } else {\n        let mut " <> c.nextName <> " = if let std::option::Option::Some(" <> somePat <> ") = " <> getOpt <> " {\n            " <> valBindCode <> justCode <> "\n        } else {\n            " <> nothingCode <> "\n        };\n        " <> fbContCode <> "\n    }\n}"
                  Nothing ->
                    let fbVar = "__br_fb_" <> c.nextName
                        brReuse = reuseContext
                          { unboxedVars = Map.delete c.nextName reuseContext.unboxedVars
                          , directRecPtrVars = Map.delete c.nextName reuseContext.directRecPtrVars
                          , borrowedRefValVars = Set.insert c.nextName reuseContext.borrowedRefValVars
                          }
                        brContCode = emitExpr renames valueEnums currentMod allZeroArity brReuse contMbLoop aritiesMap globalClassFields contBound alive inEffectBlock c.nextBody
                    in "{\n    " <> optBind <> "let " <> fbVar <> ": crate::UnknownType;\n    let " <> c.nextName <> ": &crate::UnknownType = if let std::option::Option::Some(__br_el) = " <> optExpr <> " {\n        __br_el\n    } else {\n        " <> fbVar <> " = " <> nothingCode <> ";\n        &" <> fbVar <> "\n    };\n    " <> brContCode <> "\n}"
              Nothing, Nothing, Nothing, Nothing ->
                let contBound = Map.insert c.nextName branchExprTy bound
                    contDead = if Set.member c.nextName contVars then "" else "    drop(" <> c.nextName <> ");\n"
                    contReuse = case contUnboxedKind of
                      Just uk -> reuseContext { unboxedVars = Map.insert c.nextName uk reuseContext.unboxedVars }
                      Nothing -> reuseContext { unboxedVars = Map.delete c.nextName reuseContext.unboxedVars }
                    contTyAnnot = case contUnboxedKind of
                      Just uk -> ": " <> unboxedRetRustType valueEnums currentMod uk
                      Nothing -> ""
                    contCode = emitExpr renames valueEnums currentMod allZeroArity contReuse contMbLoop aritiesMap globalClassFields contBound alive inEffectBlock c.nextBody
                in "{\n    " <> optBind <> "let mut " <> c.nextName <> contTyAnnot <> " = " <> ifExpr <> ";\n" <> contDead <> "    " <> contCode <> "\n}"
  in map emitFusedOptBranch fusedOptBranch
