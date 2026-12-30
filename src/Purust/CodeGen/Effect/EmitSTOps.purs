-- | Emits STArray poke expressions, specialized STArray worker calls, and discarded int-cell effects.
module Purust.CodeGen.Effect.EmitSTOps
  ( emitSTArrPokeExpr
  , emitSTArrPartialPeekExpr
  , emitSTArrPartialPokeExpr
  , emitLocalValRefRead
  , emitLocalValRefWrite
  , tryEmitSTWorkerCall
  , emitDiscardedIntCellEffect
  , emitValRefApp
  ) where

import Prelude
import Control.Alternative (guard)
import PureScript.Backend.Optimizer.Syntax (BackendAccessor(..), BackendEffect(..), BackendSyntax(..))
import PureScript.Backend.Optimizer.Semantics (NeutralExpr(..))
import Purust.Analysis.RecordLayouts (RecordRefFieldKind(..), fieldKindExprType, lookupRecordFieldKind, lookupRecordRefFieldKind)
import Purust.DataLayout (ValueEnums)
import PureScript.Backend.Optimizer.CoreFn (ExprType(..), Ident(..), ModuleName(..), Prop(..), ProperName(..), Qualified(..))
import Data.String as String
import Data.Array as Array
import Data.Array.NonEmpty as NonEmptyArray
import Data.Traversable (traverse)
import Data.Newtype (unwrap)
import Data.Tuple (Tuple(..))
import Data.Set as Set
import Data.Map as Map
import Data.String.Pattern (Pattern(..), Replacement(..))
import Data.Maybe (Maybe(..), fromMaybe, maybe)
import Purust.CodeGen.Types (EmitExprFn, LoopContext, ReuseContext, STArrElemKind(..), STWorkerRetKind(..), STWorkerSpec, UnboxedRetKind(..))
import Purust.CodeGen.TypeRepr (boxSTWorkerRet, boxUnbox, closedRecordStruct, codegenExprTypeWithValueEnums, directCallName, emitRecordFieldMutWithRef, extractAllArgTypes, fieldBase, freeVariables, isUnboxedRecordScalarTy, localVarName, recordFieldIdent, sanitizeIdent, stArrElemRustType, stArrElemType, stArrIsCopy, stArrLoadVal, stArrStoreVal, stripCodegenWrappers, unwrapType)
import Purust.CodeGen.Ir.Core (eqPureKeyExpr, extractStateValueBody, inferTypeExpr, isNativeInt32ExprWith, matchScalarRefRead)
import Purust.CodeGen.Ir.Analysis (activeInt32Vars, argLoopContext, countedUsizeExpr, resolveCountedOffset, stripEffectLambda)
import Purust.CodeGen.Loop.SliceBceAnalysis (emitBceUsizeIndex)
import Purust.CodeGen.Expr.AbsEmit (emitInt32Expr)
import Purust.CodeGen.Effect.RefBorrowEmit (emitDiscardedScalarRefWriteExpr)
import Purust.CodeGen.Ir.Simplify (inlineRefModifyCall)
import Purust.Opt.STStringBuilder (emitDiscardedSTStringBuilderEffect)
import Purust.CodeGen.EnumFields (EnumFieldKind(..), lookupEnumFieldKindCtx)

emitSTArrPokeExpr
  :: EmitExprFn -> Map.Map String String
  -> ValueEnums
  -> String
  -> Set.Set String
  -> ReuseContext
  -> Map.Map String ExprType
  -> Map.Map String (Array (Tuple String ExprType))
  -> Map.Map String ExprType
  -> Set.Set String
  -> Boolean
  -> { vecVar :: String, elemKind :: STArrElemKind, readOnly :: Boolean }
  -> String
  -> NeutralExpr
  -> NeutralExpr
  -> String
emitSTArrPokeExpr emitExpr renames valueEnums currentMod allZeroArity boxCtx aritiesMap globalClassFields bound alive returnBool stInfo arrNm idxE valE =
  let retTrue = if returnBool then "purust_core::Value::Bool(true)" else ""
      directSlotPoke = case stInfo.elemKind, stripCodegenWrappers valE of
        STArrBoxed, NeutralExpr (Update baseE props)
          | Just baseNm <- localVarName baseE
          , Just dr <- Map.lookup baseNm boxCtx.directRecPtrVars
          , dr.isMut
          , Just slot <- dr.stSlot
          , slot.arrNm == arrNm
          , eqPureKeyExpr slot.idxExpr idxE
          , Array.all (\(Prop k _) -> Set.member k dr.fieldSet) props ->
              let stagedMeta = Array.mapWithIndex (\i (Prop k v) ->
                    let laterVars = Array.foldl (\acc (Prop _ sv) -> Set.union acc (freeVariables sv)) alive (Array.drop (i + 1) props)
                        vRaw = emitExpr renames valueEnums currentMod allZeroArity boxCtx Nothing aritiesMap globalClassFields bound laterVars false v
                        vTy = inferTypeExpr currentMod aritiesMap globalClassFields bound v
                        sTy = case lookupRecordFieldKind boxCtx.typedRecordLayouts dr.structName k of
                          Just fk -> fieldKindExprType fk
                          Nothing -> case lookupRecordRefFieldKind boxCtx.typedRecordLayouts dr.structName k of
                            Just FieldString -> String
                            Just _ -> Any
                            Nothing -> if isUnboxedRecordScalarTy vTy then unwrapType vTy else Any
                    in { idx: i, key: k, sTy, decl: "let __st_u_" <> show i <> " = " <> boxUnbox renames valueEnums globalClassFields currentMod sTy vTy vRaw <> ";" }
                  ) props
                  directAssigns = map (\m ->
                    emitRecordFieldMutWithRef (lookupRecordFieldKind boxCtx.typedRecordLayouts dr.structName m.key) (lookupRecordRefFieldKind boxCtx.typedRecordLayouts dr.structName m.key) dr.ptrVar (recordFieldIdent renames m.key) m.sTy ("__st_u_" <> show m.idx)
                  ) stagedMeta
              in Just ("{ " <> String.joinWith " " (map _.decl stagedMeta) <> " " <> String.joinWith " " directAssigns <> " " <> retTrue <> " }")
        _, _ -> Nothing
      provenPoke = do
        clb <- boxCtx.countedLoopBounds
        ps <- Map.lookup arrNm clb.provenSTArrs
        if ps.readOnly then Nothing else do
          co <- resolveCountedOffset clb idxE
          if co.base == ps.base && co.off >= ps.minOff && co.off <= ps.maxOff then
            let int32s = activeInt32Vars boxCtx Nothing
                valStoreCode =
                  if ps.elemKind == STArrInt && not (Set.isEmpty int32s) && isNativeInt32ExprWith boxCtx.smallMulIntVars boxCtx.smallMulMaybeIntVars int32s valE then
                    emitInt32Expr emitExpr renames valueEnums currentMod allZeroArity boxCtx Nothing aritiesMap globalClassFields bound alive valE
                  else
                    let valRaw = emitExpr renames valueEnums currentMod allZeroArity boxCtx Nothing aritiesMap globalClassFields bound alive false valE
                        valConv = boxUnbox renames valueEnums globalClassFields currentMod (stArrElemType ps.elemKind) (inferTypeExpr currentMod aritiesMap globalClassFields bound valE) valRaw
                    in stArrStoreVal ps.elemKind valConv
            in Just ("{ let __st_v: " <> stArrElemRustType ps.elemKind <> " = " <> valStoreCode <> "; " <> ps.sliceVar <> "[" <> countedUsizeExpr clb co.off <> "] = __st_v; " <> retTrue <> " }")
          else Nothing
      bcePoke =
        if stInfo.elemKind == STArrByteGuard then Nothing
        else do
          bce <- boxCtx.sliceBce
          uIdx <- emitBceUsizeIndex (activeInt32Vars boxCtx Nothing) bce arrNm idxE
          let valRaw = emitExpr renames valueEnums currentMod allZeroArity boxCtx Nothing aritiesMap globalClassFields bound alive false valE
              valConv = boxUnbox renames valueEnums globalClassFields currentMod (stArrElemType stInfo.elemKind) (inferTypeExpr currentMod aritiesMap globalClassFields bound valE) valRaw
              valStore = stArrStoreVal stInfo.elemKind valConv
          if uIdx == "__BCE_STATIC__" then
            let idxRaw = emitExpr renames valueEnums currentMod allZeroArity boxCtx Nothing aritiesMap globalClassFields bound (Set.union alive (freeVariables valE)) false idxE
                idxInt = boxUnbox renames valueEnums globalClassFields currentMod Int (inferTypeExpr currentMod aritiesMap globalClassFields bound idxE) idxRaw
            in Just ("{ let __st_u: usize = (" <> idxInt <> ") as usize; let __st_v: " <> stArrElemRustType stInfo.elemKind <> " = " <> valStore <> "; unsafe { *" <> stInfo.vecVar <> ".get_unchecked_mut(__st_u) = __st_v; } " <> retTrue <> " }")
          else
            Just ("{ let __st_v: " <> stArrElemRustType stInfo.elemKind <> " = " <> valStore <> "; unsafe { *" <> stInfo.vecVar <> ".get_unchecked_mut(" <> uIdx <> ") = __st_v; } " <> retTrue <> " }")
  in case directSlotPoke, provenPoke, bcePoke of
    Just directMut, _, _ -> directMut
    Nothing, Just directCode, _ -> directCode
    Nothing, Nothing, Just directCode -> directCode
    Nothing, Nothing, Nothing ->
        let idxRaw = emitExpr renames valueEnums currentMod allZeroArity boxCtx Nothing aritiesMap globalClassFields bound (Set.union alive (freeVariables valE)) false idxE
            idxInt = boxUnbox renames valueEnums globalClassFields currentMod Int (inferTypeExpr currentMod aritiesMap globalClassFields bound idxE) idxRaw
            elseArm = if returnBool then " else { purust_core::Value::Bool(false) }" else ""
            normalPoke =
              let valRaw = emitExpr renames valueEnums currentMod allZeroArity boxCtx Nothing aritiesMap globalClassFields bound alive false valE
                  valConv = boxUnbox renames valueEnums globalClassFields currentMod (stArrElemType stInfo.elemKind) (inferTypeExpr currentMod aritiesMap globalClassFields bound valE) valRaw
              in case stInfo.elemKind of
                STArrByteGuard ->
                  if returnBool then "purust_core::Value::Bool(" <> stInfo.vecVar <> ".poke(" <> idxInt <> ", " <> valConv <> "))"
                  else "{ let _ = " <> stInfo.vecVar <> ".poke(" <> idxInt <> ", " <> valConv <> "); }"
                _ ->
                  "{ let __st_i: i64 = " <> idxInt <> "; let __st_v: " <> stArrElemRustType stInfo.elemKind <> " = " <> stArrStoreVal stInfo.elemKind valConv <> "; if let std::result::Result::Ok(__u) = usize::try_from(__st_i) { if let std::option::Option::Some(__slot) = " <> stInfo.vecVar <> ".get_mut(__u) { *__slot = __st_v; " <> retTrue <> " }" <> elseArm <> " }" <> elseArm <> " }"
        in case stInfo.elemKind, stripCodegenWrappers valE of
          STArrBoxed, NeutralExpr (Update baseE props)
            | Just baseNm <- localVarName baseE
            , baseNm /= arrNm
            , not (Set.member baseNm alive)
            , not (Set.member baseNm (freeVariables idxE))
            , not (Set.member arrNm (freeVariables valE))
            , not (Set.member baseNm boxCtx.borrowedRefValVars)
            , not (Set.member baseNm boxCtx.borrowedAdtVars)
            , not (Set.member baseNm boxCtx.borrowedRcAdtVars)
            , codegenExprTypeWithValueEnums valueEnums currentMod false (inferTypeExpr currentMod aritiesMap globalClassFields bound baseE) == "crate::UnknownType" ->
                let propsArr = props
                    baseTy = inferTypeExpr currentMod aritiesMap globalClassFields bound baseE
                    mbClosedRec = closedRecordStruct boxCtx.typedRecordLayouts renames boxCtx.knownRecordShapes baseTy
                    stagedMeta = Array.mapWithIndex (\i (Prop k v) ->
                      let laterVars = Array.foldl (\acc (Prop _ sv) -> Set.union acc (freeVariables sv)) (Set.insert baseNm alive) (Array.drop (i + 1) propsArr)
                          vRaw = emitExpr renames valueEnums currentMod allZeroArity boxCtx Nothing aritiesMap globalClassFields bound laterVars false v
                          vTy = inferTypeExpr currentMod aritiesMap globalClassFields bound v
                          sTy = case mbClosedRec >>= \rec -> lookupRecordFieldKind boxCtx.typedRecordLayouts rec.structName k of
                            Just fk -> fieldKindExprType fk
                            Nothing -> case mbClosedRec >>= \rec -> lookupRecordRefFieldKind boxCtx.typedRecordLayouts rec.structName k of
                              Just FieldString -> String
                              Just _ -> Any
                              Nothing -> if isUnboxedRecordScalarTy vTy then unwrapType vTy else Any
                      in { idx: i, key: k, sTy, decl: "let __st_u_" <> show i <> " = " <> boxUnbox renames valueEnums globalClassFields currentMod sTy vTy vRaw <> ";" }
                    ) propsArr
                    stagedVals = map _.decl stagedMeta
                    fallbackSetters = map (\m ->
                      "_base.set_" <> fieldBase renames m.key <> "(" <> boxUnbox renames valueEnums globalClassFields currentMod Any m.sTy ("__st_u_" <> show m.idx) <> ");"
                    ) stagedMeta
                    coldFallbackSetters = map (\m ->
                      "_base.__purust_dyn_set_slow(" <> show m.key <> ", " <> boxUnbox renames valueEnums globalClassFields currentMod Any m.sTy ("__st_u_" <> show m.idx) <> ");"
                    ) stagedMeta
                    slotBody = case mbClosedRec of
                      Just rec | Array.all (\m -> Set.member m.key rec.fieldSet) stagedMeta ->
                        let directAssigns = map (\m ->
                              emitRecordFieldMutWithRef (lookupRecordFieldKind boxCtx.typedRecordLayouts rec.structName m.key) (lookupRecordRefFieldKind boxCtx.typedRecordLayouts rec.structName m.key) "__rm" (recordFieldIdent renames m.key) m.sTy ("__st_u_" <> show m.idx)
                            ) stagedMeta
                            directStr = String.joinWith " " directAssigns
                        in "{ let mut _base = " <> baseNm <> "; if purust_core::" <> rec.structName <> "::ptr_eq_values(&*__slot, &_base) { drop(_base); let __rm = purust_core::" <> rec.structName <> "::make_mut_in_value(&mut *__slot).unwrap(); " <> directStr <> " } else { *__slot = purust_core::Value::Unit; if let std::option::Option::Some(__rm) = purust_core::" <> rec.structName <> "::make_mut_in_value(&mut _base) { " <> directStr <> " } else { " <> String.joinWith " " coldFallbackSetters <> " } std::mem::forget(std::mem::replace(&mut *__slot, _base)); } }"
                      _ ->
                        "*__slot = purust_core::Value::Unit; let mut _base = " <> baseNm <> "; " <> String.joinWith " " fallbackSetters <> " std::mem::forget(std::mem::replace(__slot, _base));"
                in "{ let __st_i: i64 = " <> idxInt <> "; " <> String.joinWith " " stagedVals <> " if let std::result::Result::Ok(__u) = usize::try_from(__st_i) { if let std::option::Option::Some(__slot) = " <> stInfo.vecVar <> ".get_mut(__u) { " <> slotBody <> " " <> retTrue <> " }" <> elseArm <> " }" <> elseArm <> " }"
          _, _ -> normalPoke

emitSTArrPartialPeekExpr
  :: EmitExprFn -> Map.Map String String
  -> ValueEnums
  -> String
  -> Set.Set String
  -> ReuseContext
  -> Map.Map String ExprType
  -> Map.Map String (Array (Tuple String ExprType))
  -> Map.Map String ExprType
  -> Set.Set String
  -> ExprType
  -> { vecVar :: String, elemKind :: STArrElemKind, readOnly :: Boolean }
  -> String
  -> NeutralExpr
  -> String
emitSTArrPartialPeekExpr emitExpr renames valueEnums currentMod allZeroArity boxCtx aritiesMap globalClassFields bound alive targetTy stInfo arrNm idxE =
  let
    provenPeek = do
      clb <- boxCtx.countedLoopBounds
      ps <- Map.lookup arrNm clb.provenSTArrs
      co <- resolveCountedOffset clb idxE
      if co.base == ps.base && co.off >= ps.minOff && co.off <= ps.maxOff then
        let slot = ps.sliceVar <> "[" <> countedUsizeExpr clb co.off <> "]"
            raw = if stArrIsCopy ps.elemKind then stArrLoadVal ps.elemKind slot else slot <> ".clone()"
        in Just raw
      else Nothing
    bcePeek =
      if stInfo.elemKind == STArrByteGuard then Nothing
      else do
        bce <- boxCtx.sliceBce
        uIdx <- emitBceUsizeIndex (activeInt32Vars boxCtx Nothing) bce arrNm idxE
        let loadFrom u =
              if stArrIsCopy stInfo.elemKind
              then stArrLoadVal stInfo.elemKind ("unsafe { *" <> stInfo.vecVar <> ".get_unchecked(" <> u <> ") }")
              else "unsafe { " <> stInfo.vecVar <> ".get_unchecked(" <> u <> ") }.clone()"
        if uIdx == "__BCE_STATIC__" then
          let idxRaw = emitExpr renames valueEnums currentMod allZeroArity boxCtx Nothing aritiesMap globalClassFields bound alive false idxE
              idxInt = boxUnbox renames valueEnums globalClassFields currentMod Int (inferTypeExpr currentMod aritiesMap globalClassFields bound idxE) idxRaw
          in Just ("{ let __st_u: usize = (" <> idxInt <> ") as usize; " <> loadFrom "__st_u" <> " }")
        else Just (loadFrom uIdx)
    rawElem = case provenPeek, bcePeek of
      Just directCode, _ -> directCode
      Nothing, Just directCode -> directCode
      Nothing, Nothing ->
        let idxRaw = emitExpr renames valueEnums currentMod allZeroArity boxCtx Nothing aritiesMap globalClassFields bound alive false idxE
            idxInt = boxUnbox renames valueEnums globalClassFields currentMod Int (inferTypeExpr currentMod aritiesMap globalClassFields bound idxE) idxRaw
            loadExpr =
              if stArrIsCopy stInfo.elemKind
              then stArrLoadVal stInfo.elemKind ("*" <> stInfo.vecVar <> ".get(__st_u).expect(\"Partial STArray.peek: index out of bounds\")")
              else stInfo.vecVar <> ".get(__st_u).expect(\"Partial STArray.peek: index out of bounds\").clone()"
        in case stInfo.elemKind of
          STArrByteGuard -> stInfo.vecVar <> ".peek_partial(" <> idxInt <> ")"
          _ -> "{ let __st_i: i64 = " <> idxInt <> "; let __st_u = usize::try_from(__st_i).expect(\"Partial STArray.peek: negative index\"); " <> loadExpr <> " }"
  in boxUnbox renames valueEnums globalClassFields currentMod targetTy (stArrElemType stInfo.elemKind) rawElem

emitSTArrPartialPokeExpr
  :: EmitExprFn -> Map.Map String String
  -> ValueEnums
  -> String
  -> Set.Set String
  -> ReuseContext
  -> Map.Map String ExprType
  -> Map.Map String (Array (Tuple String ExprType))
  -> Map.Map String ExprType
  -> Set.Set String
  -> Boolean
  -> { vecVar :: String, elemKind :: STArrElemKind, readOnly :: Boolean }
  -> String
  -> NeutralExpr
  -> NeutralExpr
  -> String
emitSTArrPartialPokeExpr emitExpr renames valueEnums currentMod allZeroArity boxCtx aritiesMap globalClassFields bound alive returnUnit stInfo arrNm idxE valE =
  let retUnit = if returnUnit then "crate::Value::Unit" else ""
      provenPoke = do
        clb <- boxCtx.countedLoopBounds
        ps <- Map.lookup arrNm clb.provenSTArrs
        if ps.readOnly then Nothing else do
          co <- resolveCountedOffset clb idxE
          if co.base == ps.base && co.off >= ps.minOff && co.off <= ps.maxOff then
            let int32s = activeInt32Vars boxCtx Nothing
                valStoreCode =
                  if ps.elemKind == STArrInt && not (Set.isEmpty int32s) && isNativeInt32ExprWith boxCtx.smallMulIntVars boxCtx.smallMulMaybeIntVars int32s valE then
                    emitInt32Expr emitExpr renames valueEnums currentMod allZeroArity boxCtx Nothing aritiesMap globalClassFields bound alive valE
                  else
                    let valRaw = emitExpr renames valueEnums currentMod allZeroArity boxCtx Nothing aritiesMap globalClassFields bound alive false valE
                        valConv = boxUnbox renames valueEnums globalClassFields currentMod (stArrElemType ps.elemKind) (inferTypeExpr currentMod aritiesMap globalClassFields bound valE) valRaw
                    in stArrStoreVal ps.elemKind valConv
            in Just ("{ let __st_v: " <> stArrElemRustType ps.elemKind <> " = " <> valStoreCode <> "; " <> ps.sliceVar <> "[" <> countedUsizeExpr clb co.off <> "] = __st_v; " <> retUnit <> " }")
          else Nothing
      bcePoke =
        if stInfo.elemKind == STArrByteGuard then Nothing
        else do
          bce <- boxCtx.sliceBce
          uIdx <- emitBceUsizeIndex (activeInt32Vars boxCtx Nothing) bce arrNm idxE
          let valRaw = emitExpr renames valueEnums currentMod allZeroArity boxCtx Nothing aritiesMap globalClassFields bound alive false valE
              valConv = boxUnbox renames valueEnums globalClassFields currentMod (stArrElemType stInfo.elemKind) (inferTypeExpr currentMod aritiesMap globalClassFields bound valE) valRaw
              valStore = stArrStoreVal stInfo.elemKind valConv
          if uIdx == "__BCE_STATIC__" then
            let idxRaw = emitExpr renames valueEnums currentMod allZeroArity boxCtx Nothing aritiesMap globalClassFields bound (Set.union alive (freeVariables valE)) false idxE
                idxInt = boxUnbox renames valueEnums globalClassFields currentMod Int (inferTypeExpr currentMod aritiesMap globalClassFields bound idxE) idxRaw
            in Just ("{ let __st_u: usize = (" <> idxInt <> ") as usize; let __st_v: " <> stArrElemRustType stInfo.elemKind <> " = " <> valStore <> "; unsafe { *" <> stInfo.vecVar <> ".get_unchecked_mut(__st_u) = __st_v; } " <> retUnit <> " }")
          else
            Just ("{ let __st_v: " <> stArrElemRustType stInfo.elemKind <> " = " <> valStore <> "; unsafe { *" <> stInfo.vecVar <> ".get_unchecked_mut(" <> uIdx <> ") = __st_v; } " <> retUnit <> " }")
  in case provenPoke, bcePoke of
    Just directCode, _ -> directCode
    Nothing, Just directCode -> directCode
    Nothing, Nothing ->
      let idxRaw = emitExpr renames valueEnums currentMod allZeroArity boxCtx Nothing aritiesMap globalClassFields bound (Set.union alive (freeVariables valE)) false idxE
          idxInt = boxUnbox renames valueEnums globalClassFields currentMod Int (inferTypeExpr currentMod aritiesMap globalClassFields bound idxE) idxRaw
          valRaw = emitExpr renames valueEnums currentMod allZeroArity boxCtx Nothing aritiesMap globalClassFields bound alive false valE
          valConv = boxUnbox renames valueEnums globalClassFields currentMod (stArrElemType stInfo.elemKind) (inferTypeExpr currentMod aritiesMap globalClassFields bound valE) valRaw
      in case stInfo.elemKind of
        STArrByteGuard -> "{ " <> stInfo.vecVar <> ".poke_partial(" <> idxInt <> ", " <> valConv <> "); " <> retUnit <> " }"
        _ -> "{ let __st_i: i64 = " <> idxInt <> "; let __st_v: " <> stArrElemRustType stInfo.elemKind <> " = " <> stArrStoreVal stInfo.elemKind valConv <> "; let __st_u = usize::try_from(__st_i).expect(\"Partial STArray.poke: negative index\"); *" <> stInfo.vecVar <> ".get_mut(__st_u).expect(\"Partial STArray.poke: index out of bounds\") = __st_v; " <> retUnit <> " }"

emitLocalValRefRead :: Maybe ExprType -> { valVar :: String, isST :: Boolean, scalarTy :: Maybe ExprType } -> String
emitLocalValRefRead targetScalar h = case targetScalar, h.scalarTy of
  Just sTy, Just hTy | sTy == hTy -> h.valVar
  _, Just Boolean -> "crate::mk_bool(" <> h.valVar <> ")"
  _, Just Number -> "crate::mk_number(" <> h.valVar <> ")"
  _, Just Char -> "crate::mk_char(" <> h.valVar <> ")"
  _, _ -> h.valVar <> ".clone()"

emitLocalValRefWrite
  :: EmitExprFn -> Map.Map String String
  -> ValueEnums
  -> String
  -> Set.Set String
  -> ReuseContext
  -> Map.Map String ExprType
  -> Map.Map String (Array (Tuple String ExprType))
  -> Map.Map String ExprType
  -> Set.Set String
  -> { valVar :: String, isST :: Boolean, scalarTy :: Maybe ExprType }
  -> NeutralExpr
  -> String
emitLocalValRefWrite emitExpr renames valueEnums currentMod allZeroArity boxCtx aritiesMap globalClassFields bound alive h valE =
  let valRaw = emitExpr renames valueEnums currentMod allZeroArity boxCtx Nothing aritiesMap globalClassFields bound alive false valE
      valTy = inferTypeExpr currentMod aritiesMap globalClassFields bound valE
  in case h.scalarTy of
    Just Boolean ->
      let v = boxUnbox renames valueEnums globalClassFields currentMod Boolean valTy valRaw
      in "{ let __rw_v: bool = " <> v <> "; " <> h.valVar <> " = __rw_v; crate::mk_bool(__rw_v) }"
    Just Number ->
      let v = boxUnbox renames valueEnums globalClassFields currentMod Number valTy valRaw
      in "{ let __rw_v: f64 = " <> v <> "; " <> h.valVar <> " = __rw_v; crate::mk_number(__rw_v) }"
    Just Char ->
      let v = boxUnbox renames valueEnums globalClassFields currentMod Char valTy valRaw
      in "{ let __rw_v: char = " <> v <> "; " <> h.valVar <> " = __rw_v; crate::mk_char(__rw_v) }"
    _ ->
      let v = boxUnbox renames valueEnums globalClassFields currentMod Any valTy valRaw
      in "{ let __rw_v: crate::UnknownType = " <> v <> "; " <> h.valVar <> " = __rw_v.clone(); __rw_v }"

tryEmitSTWorkerCall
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
  -> STWorkerSpec
  -> Array String
  -> Array ExprType
  -> Array NeutralExpr
  -> Maybe { code :: String, alreadyUnboxed :: Boolean }
tryEmitSTWorkerCall emitExpr renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound alive stSpec capCodes paramTypes argsArr =
  let boxCtx = reuseContext { targetUnboxedRet = Nothing, targetUnboxedEffScalar = Nothing }
  in if Array.length argsArr /= stSpec.arity || Map.isEmpty boxCtx.intSTArrVars then Nothing
  else
    let resolvedSt = traverse (\sp -> do
          arg <- Array.index argsArr sp.paramIdx
          aNm <- localVarName arg
          stInfo <- Map.lookup aNm boxCtx.intSTArrVars
          let kindOk = stInfo.elemKind == sp.elemKind || (stSpec.hasByteWorker && sp.elemKind == STArrInt && stInfo.elemKind == STArrByte)
          guard (kindOk && (not stInfo.readOnly || sp.readOnly))
          pure { paramIdx: sp.paramIdx, nm: aNm, ro: sp.readOnly, vecVar: stInfo.vecVar, isByte: stInfo.elemKind == STArrByte && sp.elemKind == STArrInt }
        ) stSpec.stParams
    in case resolvedSt of
      Nothing -> Nothing
      Just stArgs ->
        let useByteWorker = Array.any _.isByte stArgs
            intArgsMatch = not useByteWorker || Array.all (\r -> r.isByte || maybe true (\sp -> sp.elemKind /= STArrInt) (Array.find (\sp -> sp.paramIdx == r.paramIdx) stSpec.stParams)) stArgs
            noAliasConflict = intArgsMatch && Array.all (\i -> case Array.index stArgs i of
              Nothing -> true
              Just a -> Array.all (\b -> a.nm /= b.nm || (a.ro && b.ro)) (Array.drop (i + 1) stArgs)
            ) (Array.range 0 (Array.length stArgs - 1))
        in if not noAliasConflict then Nothing
           else
             let resolvedMap = Map.fromFoldable (map (\r -> Tuple r.paramIdx r) stArgs)
                 argsFree = map freeVariables argsArr
                 borrowedArgVars = Array.mapWithIndex (\j a ->
                   if not (Map.member j resolvedMap) && (Set.member j stSpec.borrowedRefParams || map _.paramIdx stSpec.borrowedAdtParam == Just j) then freeVariables a else Set.empty
                 ) argsArr
                 argCodes = Array.mapWithIndex (\i arg ->
                   case Map.lookup i resolvedMap of
                     Just r -> if r.ro then "&" <> r.vecVar <> "[..]" else "&mut *" <> r.vecVar
                     Nothing ->
                       let subsequent = Array.drop (i + 1) argsFree
                           aliveForArg = Set.union alive (Array.foldl Set.union Set.empty (subsequent <> Array.take i borrowedArgVars))
                           emitOwnedArg =
                             let argCode = emitExpr renames valueEnums currentMod allZeroArity boxCtx (argLoopContext mbLoop) aritiesMap globalClassFields bound aliveForArg false arg
                                 argTy = inferTypeExpr currentMod aritiesMap globalClassFields bound arg
                                 expectedArgTy = fromMaybe Any (Array.index paramTypes i)
                             in boxUnbox renames valueEnums globalClassFields currentMod expectedArgTy argTy argCode
                       in case stSpec.borrowedAdtParam of
                         Just ab | i == ab.paramIdx ->
                           case localVarName arg of
                             Just nm | Set.member nm boxCtx.borrowedAdtVars -> nm
                             Just nm | not (Map.member nm boxCtx.unboxedVars) && not (Map.member nm boxCtx.stackListParams) ->
                               let bRepr = codegenExprTypeWithValueEnums valueEnums currentMod false (fromMaybe Any (Map.lookup nm bound))
                               in if bRepr == ab.adtRepr then "(" <> nm <> ").as_ref()"
                                  else if bRepr == "crate::UnknownType" || bRepr == "purust_core::Value" then
                                    (if Set.member nm boxCtx.borrowedRefValVars then nm else "(&" <> nm <> ")") <> ".unwrap_class::<" <> ab.innerAdt <> ">()"
                                  else "(" <> emitOwnedArg <> ").as_ref()"
                             _ -> case stripCodegenWrappers arg of
                               NeutralExpr (Accessor base (GetCtorField (Qualified mbMod _) _ (ProperName bTy) (Ident bCn) _ fIdx))
                                 | Just bNm <- localVarName base
                                 , not (Map.member bNm boxCtx.unboxedVars)
                                 , not (Map.member bNm boxCtx.stackListParams) ->
                                     let bMod = case mbMod of
                                           Just (ModuleName mn) -> String.replaceAll (Pattern ".") (Replacement "_") mn
                                           Nothing -> currentMod
                                         bCtor = sanitizeIdent bCn
                                         bEnum = if bMod == currentMod then "crate::" <> sanitizeIdent bTy else "Purs_" <> bMod <> "::" <> sanitizeIdent bTy
                                         bFqn = bMod <> "_" <> bCtor
                                         bRepr = codegenExprTypeWithValueEnums valueEnums currentMod false (inferTypeExpr currentMod aritiesMap globalClassFields bound base)
                                         bRef = if Set.member bNm boxCtx.borrowedAdtVars then bNm
                                                else if bRepr == "crate::UnknownType" || bRepr == "purust_core::Value" then
                                                  (if Set.member bNm boxCtx.borrowedRefValVars then bNm else "(&" <> bNm <> ")") <> ".unwrap_class::<" <> bEnum <> ">()"
                                                else "(" <> bNm <> ").as_ref()"
                                         matchPats = String.joinWith ", " (map (\idx -> if idx == fIdx then "ref __bf" else "_") (Array.range 0 fIdx)) <> ", .."
                                         fTy = case Map.lookup bFqn aritiesMap of
                                           Just cTy -> fromMaybe Any (Array.index (extractAllArgTypes cTy) fIdx)
                                           Nothing -> Any
                                         fRepr = codegenExprTypeWithValueEnums valueEnums currentMod false fTy
                                     in if not (bMod == "Data_Map_Internal" && sanitizeIdent bTy == "Map") && fRepr == ab.adtRepr && lookupEnumFieldKindCtx boxCtx renames valueEnums aritiesMap globalClassFields bMod bTy bCn fIdx == EnumFieldDefault then
                                          "{ match " <> bRef <> " { " <> bEnum <> "::" <> bCtor <> "(" <> matchPats <> ") => __bf.as_ref(), _ => unreachable!() } }"
                                        else "(" <> emitOwnedArg <> ").as_ref()"
                               _ -> "(" <> emitOwnedArg <> ").as_ref()"
                         _ ->
                           if Set.member i stSpec.borrowedRefParams then
                             case localVarName arg of
                               Just nm | Set.member nm boxCtx.borrowedRefValVars -> nm
                               Just nm
                                 | not (Map.member nm boxCtx.unboxedVars)
                                 , not (Map.member nm boxCtx.stackListParams)
                                 , not (Map.member nm boxCtx.unboxedRecStateVars)
                                 , not (Map.member nm boxCtx.scalarizedRecExitVars)
                                 , not (Map.member nm boxCtx.directRecPtrVars)
                                 , not (Map.member nm boxCtx.snocVecParams)
                                 , not (Map.member nm boxCtx.snocStrParams)
                                 , not (Map.member nm boxCtx.twoListQueues)
                                 , not (Map.member nm boxCtx.worklistTupleParams)
                                 , not (Map.member nm boxCtx.intSTArrVars)
                                 , codegenExprTypeWithValueEnums valueEnums currentMod false (fromMaybe Any (Map.lookup nm bound)) == "crate::UnknownType" ->
                                   "&" <> nm
                               _ -> "&(" <> emitOwnedArg <> ")"
                           else emitOwnedArg
                 ) argsArr
                 calledWorkerNm = if useByteWorker then stSpec.workerName <> "b" else stSpec.workerName
                 rawCall = calledWorkerNm <> "(" <> String.joinWith ", " (capCodes <> argCodes) <> ")"
                 wantsUnboxed = case stSpec.retKind, reuseContext.targetUnboxedEffScalar, reuseContext.targetUnboxedRet of
                   STRetScalar sTy, Just tTy, _ | sTy == tTy -> true
                   STRetRecord fs, _, Just (UnboxedRecord tfs) | fs == tfs -> true
                   _, _, _ -> false
             in if wantsUnboxed then
                  Just { code: rawCall, alreadyUnboxed: true }
                else
                  Just { code: boxSTWorkerRet reuseContext.typedRecordLayouts renames valueEnums globalClassFields currentMod stSpec.retKind rawCall, alreadyUnboxed: false }

-- | Emit a statement of Rust type `()` (avoiding temporary `Value` boxing and
-- | out-of-line `drop_in_place<Value>` calls) for discarded effects acting on
-- | an unboxed closed-loop `Ref`/`STRef` or `STArray`.
emitDiscardedIntCellEffect
  :: EmitExprFn -> Map.Map String String
  -> ValueEnums
  -> String
  -> Set.Set String
  -> ReuseContext
  -> Map.Map String ExprType
  -> Map.Map String (Array (Tuple String ExprType))
  -> Map.Map String ExprType
  -> Set.Set String
  -> NeutralExpr
  -> Maybe String
emitDiscardedIntCellEffect emitExpr renames valueEnums currentMod allZeroArity reuseContext aritiesMap globalClassFields bound alive = \expr0 ->
  case emitDiscardedSTStringBuilderEffect emitExpr renames valueEnums currentMod allZeroArity reuseContext aritiesMap globalClassFields bound alive expr0 of
    Just sbStmt -> Just sbStmt
    Nothing -> go bound expr0
  where
  emitInt curB curAlive e =
    let raw = emitExpr renames valueEnums currentMod allZeroArity reuseContext Nothing aritiesMap globalClassFields curB curAlive false e
    in boxUnbox renames valueEnums globalClassFields currentMod Int (inferTypeExpr currentMod aritiesMap globalClassFields curB e) raw

  emitRefWrite curB h valE =
    let valInt = emitInt curB alive valE
        markWr = case h.trackWritten of
          Just wv -> " " <> wv <> " = true;"
          Nothing -> ""
    in "{ " <> h.valVar <> " = " <> valInt <> ";" <> markWr <> " }"

  emitValWrite curB h valE =
    let raw = emitExpr renames valueEnums currentMod allZeroArity reuseContext Nothing aritiesMap globalClassFields curB alive false valE
        valTy = inferTypeExpr currentMod aritiesMap globalClassFields curB valE
        targetTy = case h.scalarTy of
          Just sTy -> sTy
          Nothing -> Any
        valConv = boxUnbox renames valueEnums globalClassFields currentMod targetTy valTy raw
    in "{ " <> h.valVar <> " = " <> valConv <> "; }"

  emitSTArrPoke curB stInfo arrNm idxE valE =
    emitSTArrPokeExpr emitExpr renames valueEnums currentMod allZeroArity reuseContext aritiesMap globalClassFields curB alive false stInfo arrNm idxE valE

  emitSTArrPartialPoke curB stInfo arrNm idxE valE =
    emitSTArrPartialPokeExpr emitExpr renames valueEnums currentMod allZeroArity reuseContext aritiesMap globalClassFields curB alive false stInfo arrNm idxE valE

  emitSTArrPush curB stInfo valE =
    let valRaw = emitExpr renames valueEnums currentMod allZeroArity reuseContext Nothing aritiesMap globalClassFields curB alive false valE
        valConv = boxUnbox renames valueEnums globalClassFields currentMod (stArrElemType stInfo.elemKind) (inferTypeExpr currentMod aritiesMap globalClassFields curB valE) valRaw
    in case stInfo.elemKind of
      STArrByteGuard -> "{ let _ = " <> stInfo.vecVar <> ".push(" <> valConv <> "); }"
      _ -> "{ let __st_v: " <> stArrElemRustType stInfo.elemKind <> " = " <> stArrStoreVal stInfo.elemKind valConv <> "; " <> stInfo.vecVar <> ".push(__st_v); }"

  go curB expr = case stripCodegenWrappers expr of
    NeutralExpr (EffectDefer inner) -> go curB inner
    NeutralExpr (PrimEffect (EffectRefWrite refE valE))
      | Just nm <- localVarName refE
      , Just h <- Map.lookup nm reuseContext.intRefVars
      , h.isST -> Just (emitRefWrite curB h valE)
    NeutralExpr (PrimEffect (EffectRefWrite refE valE))
      | Just nm <- localVarName refE
      , Just h <- Map.lookup nm reuseContext.valRefVars
      , h.isST -> Just (emitValWrite curB h valE)
    NeutralExpr (PrimEffect (EffectRefWrite refE valE)) ->
      emitDiscardedScalarRefWriteExpr emitExpr renames valueEnums currentMod allZeroArity reuseContext aritiesMap globalClassFields curB alive true valE refE
    NeutralExpr (App fn args) ->
      let argsArr = NonEmptyArray.toArray args
      in case directCallName currentMod fn, argsArr of
        Just "Control_Monad_ST_Internal_write", [ valE, refE ]
          | Just nm <- localVarName refE
          , Just h <- Map.lookup nm reuseContext.intRefVars
          , h.isST -> Just (emitRefWrite curB h valE)
        Just "Control_Monad_ST_Internal_write", [ valE, refE ]
          | Just nm <- localVarName refE
          , Just h <- Map.lookup nm reuseContext.valRefVars
          , h.isST -> Just (emitValWrite curB h valE)
        Just "Effect_Ref_write", [ valE, refE ]
          | Just nm <- localVarName refE
          , Just h <- Map.lookup nm reuseContext.intRefVars
          , not h.isST -> Just (emitRefWrite curB h valE)
        Just "Effect_Ref_write", [ valE, refE ]
          | Just nm <- localVarName refE
          , Just h <- Map.lookup nm reuseContext.valRefVars
          , not h.isST -> Just (emitValWrite curB h valE)
        Just "Control_Monad_ST_Internal_write", [ valE, refE ] ->
          emitDiscardedScalarRefWriteExpr emitExpr renames valueEnums currentMod allZeroArity reuseContext aritiesMap globalClassFields curB alive true valE refE
        Just "Effect_Ref_write", [ valE, refE ] ->
          emitDiscardedScalarRefWriteExpr emitExpr renames valueEnums currentMod allZeroArity reuseContext aritiesMap globalClassFields curB alive false valE refE
        Just "Data_Array_ST_poke", [ idxE, valE, arrE ]
          | Just nm <- localVarName arrE
          , Just stInfo <- Map.lookup nm reuseContext.intSTArrVars
          , not stInfo.readOnly ->
              Just (emitSTArrPoke curB stInfo nm idxE valE)
        Just "Data_Array_ST_Partial_poke", [ _, idxE, valE, arrE ]
          | Just nm <- localVarName arrE
          , Just stInfo <- Map.lookup nm reuseContext.intSTArrVars
          , not stInfo.readOnly ->
              Just (emitSTArrPartialPoke curB stInfo nm idxE valE)
        Just "Data_Array_ST_Partial_poke", [ idxE, valE, arrE ]
          | Just nm <- localVarName arrE
          , Just stInfo <- Map.lookup nm reuseContext.intSTArrVars
          , not stInfo.readOnly ->
              Just (emitSTArrPartialPoke curB stInfo nm idxE valE)
        Just "Data_Array_ST_push", [ valE, arrE ]
          | Just nm <- localVarName arrE
          , Just stInfo <- Map.lookup nm reuseContext.intSTArrVars
          , not stInfo.readOnly ->
              Just (emitSTArrPush curB stInfo valE)
        _, _ -> case inlineRefModifyCall currentMod fn argsArr of
          Just spec
            | isST <- String.contains (Pattern "ST_Internal") spec.fnPrefix
            , Just nm <- localVarName spec.ref
            , Just h <- Map.lookup nm reuseContext.intRefVars
            , h.isST == isST
            , NeutralExpr (Abs params cbBody) <- stripCodegenWrappers spec.cb
            , [ Tuple mbId lvl ] <- NonEmptyArray.toArray params ->
                let pName = case mbId of
                      Just (Ident n) -> sanitizeIdent n
                      Nothing -> "lvl_" <> show (unwrap lvl)
                    markWr = case h.trackWritten of
                      Just wv -> " " <> wv <> " = true;"
                      Nothing -> ""
                    cbBound = if pName == "_" then curB else Map.insert pName Int curB
                    paramBind = if pName == "_" then "" else "let mut " <> pName <> ": i64 = " <> h.valVar <> "; "
                in case spec.kind, extractStateValueBody cbBody of
                  "modifyImpl", Just sv ->
                    let renderLets st idx = case Array.index sv.lets idx of
                          Nothing ->
                            let stateInt = emitInt st.bound alive sv.stateExpr
                            in st.code <> h.valVar <> " = " <> stateInt <> ";" <> markWr
                          Just entry ->
                            let restVars = Array.foldl (\acc l -> Set.union acc (freeVariables l.val)) (freeVariables sv.stateExpr) (Array.drop (idx + 1) sv.lets)
                                entryAlive = Set.union alive restVars
                                entryCode = emitExpr renames valueEnums currentMod allZeroArity reuseContext Nothing aritiesMap globalClassFields st.bound entryAlive false entry.val
                                entryTy = inferTypeExpr currentMod aritiesMap globalClassFields st.bound entry.val
                                deadStmt = if Set.member entry.name restVars then "" else "drop(" <> entry.name <> "); "
                            in renderLets { code: st.code <> "let mut " <> entry.name <> " = " <> entryCode <> "; " <> deadStmt, bound: Map.insert entry.name entryTy st.bound } (idx + 1)
                    in Just ("{ " <> renderLets { code: paramBind, bound: cbBound } 0 <> " }")
                  _, _ ->
                    let nextInt = emitInt cbBound alive cbBody
                    in Just ("{ " <> paramBind <> h.valVar <> " = " <> nextInt <> ";" <> markWr <> " }")
          _ -> Nothing
    NeutralExpr (UncurriedEffectApp fn args) -> case directCallName currentMod fn, args of
      Just "Data_Array_ST_pokeImpl", [ idxE, valE, arrE ]
        | Just nm <- localVarName arrE
        , Just stInfo <- Map.lookup nm reuseContext.intSTArrVars
        , not stInfo.readOnly ->
            Just (emitSTArrPoke curB stInfo nm idxE valE)
      Just "Data_Array_ST_Partial_pokeImpl", [ idxE, valE, arrE ]
        | Just nm <- localVarName arrE
        , Just stInfo <- Map.lookup nm reuseContext.intSTArrVars
        , not stInfo.readOnly ->
            Just (emitSTArrPartialPoke curB stInfo nm idxE valE)
      Just "Data_Array_ST_pushImpl", [ valE, arrE ]
        | Just nm <- localVarName arrE
        , Just stInfo <- Map.lookup nm reuseContext.intSTArrVars
        , not stInfo.readOnly ->
            Just (emitSTArrPush curB stInfo valE)
      _, _ -> Nothing
    NeutralExpr (EffectBind mbId lvl v cont) ->
      let bn = case mbId of
            Just (Ident n) -> sanitizeIdent n
            Nothing -> "lvl_" <> show (unwrap lvl)
          rv = stripEffectLambda v
      in case matchScalarRefRead currentMod reuseContext rv of
        Just sr ->
          let nextB = if bn == "_" then curB else Map.insert bn sr.scalarTy curB
              tyStr = codegenExprTypeWithValueEnums valueEnums currentMod true sr.scalarTy
              bindPrefix = if bn == "_" then "" else "let mut " <> bn <> ": " <> tyStr <> " = " <> sr.valVar <> "; "
          in map (\rest -> "{ " <> bindPrefix <> rest <> "; }") (go nextB cont)
        Nothing -> Nothing
    _ -> Nothing

emitValRefApp
  :: EmitExprFn -> Map.Map String String
  -> ValueEnums
  -> String
  -> Set.Set String
  -> ReuseContext
  -> Map.Map String ExprType
  -> Map.Map String (Array (Tuple String ExprType))
  -> Map.Map String ExprType
  -> Set.Set String
  -> Maybe String
  -> Array NeutralExpr
  -> Maybe String
emitValRefApp emitExpr renames valueEnums currentMod allZeroArity reuseCtx aritiesMap globalClassFields bound alive mbDirectFn argsArr =
  let boxCtx = reuseCtx { targetUnboxedRet = Nothing, targetUnboxedEffScalar = Nothing }
      partialPeek idxE arrE = do
        nm <- localVarName arrE
        stInfo <- Map.lookup nm boxCtx.intSTArrVars
        let targetTy = fromMaybe Any reuseCtx.targetUnboxedEffScalar
        pure (emitSTArrPartialPeekExpr emitExpr renames valueEnums currentMod allZeroArity boxCtx aritiesMap globalClassFields bound alive targetTy stInfo nm idxE)
      partialPoke idxE valE arrE = do
        nm <- localVarName arrE
        stInfo <- Map.lookup nm boxCtx.intSTArrVars
        guard (not stInfo.readOnly)
        pure (emitSTArrPartialPokeExpr emitExpr renames valueEnums currentMod allZeroArity boxCtx aritiesMap globalClassFields bound alive true stInfo nm idxE valE)
  in case mbDirectFn, argsArr of
    Just "Control_Monad_ST_Internal_read", [ refE ]
      | Just nm <- localVarName refE, Just h <- Map.lookup nm boxCtx.valRefVars, h.isST ->
          Just (emitLocalValRefRead reuseCtx.targetUnboxedEffScalar h)
    Just "Effect_Ref_read", [ refE ]
      | Just nm <- localVarName refE, Just h <- Map.lookup nm boxCtx.valRefVars, not h.isST ->
          Just (emitLocalValRefRead reuseCtx.targetUnboxedEffScalar h)
    Just "Control_Monad_ST_Internal_write", [ valE, refE ]
      | Just nm <- localVarName refE, Just h <- Map.lookup nm boxCtx.valRefVars, h.isST ->
          Just (emitLocalValRefWrite emitExpr renames valueEnums currentMod allZeroArity boxCtx aritiesMap globalClassFields bound alive h valE)
    Just "Effect_Ref_write", [ valE, refE ]
      | Just nm <- localVarName refE, Just h <- Map.lookup nm boxCtx.valRefVars, not h.isST ->
          Just (emitLocalValRefWrite emitExpr renames valueEnums currentMod allZeroArity boxCtx aritiesMap globalClassFields bound alive h valE)
    Just "Data_Array_ST_Partial_peek", [ _, idxE, arrE ] -> partialPeek idxE arrE
    Just "Data_Array_ST_Partial_peek", [ idxE, arrE ] -> partialPeek idxE arrE
    Just "Data_Array_ST_Partial_poke", [ _, idxE, valE, arrE ] -> partialPoke idxE valE arrE
    Just "Data_Array_ST_Partial_poke", [ idxE, valE, arrE ] -> partialPoke idxE valE arrE
    _, _ -> Nothing
