-- | PrimEffect and EffectBind arms for expression emission.
module Purust.CodeGen.Expr.Effects
  ( emitPrimEffectArm
  , emitEffectBindArm
  ) where

import Prelude
import Control.Alternative (guard)
import PureScript.Backend.Optimizer.Syntax (BackendSyntax(..), BackendEffect(..), Pair(..), Level(..))
import PureScript.Backend.Optimizer.Semantics (NeutralExpr(..))
import PureScript.Backend.Optimizer.CoreFn (ExprType(..), Ident(..))
import Data.Array as Array
import Data.Array.NonEmpty as NonEmptyArray
import Data.Newtype (unwrap)
import Data.Tuple (Tuple(..))
import Data.Set as Set
import Data.Map as Map
import Data.Maybe (Maybe(..), isJust, isNothing)
import Purust.CodeGen.Types (UnboxedRetKind(..), STArrElemKind(..), STWorkerRetKind(..), ExprCtx)
import Purust.CodeGen.TypeRepr (stArrElemType, stArrLogicalRustType, stArrLoadVal, stArrGetOpt, stArrGetOptTyped, closedRecordStruct, unwrapType, codegenExprTypeWithValueEnums, boxUnbox, stripCodegenWrappers, isEffectNode, localVarName, freeVariables, sanitizeIdent, unboxedRetRustType)
import Purust.CodeGen.IrCore (alwaysDiverges, isMaybeNothing, extractPeekImplCall, extractPopImplCall, extractTryImplCall, inferTypeExpr, allDirectRecPropsValid, matchIntRefRead, shadowReuseVars)
import Purust.CodeGen.IrAnalysis (continuesLoop, stripEffectLambda, resolveCountedOffset, countedUsizeExpr, extractFusedPeekBranch, extractFusedTryBranch, extractFusedPeekLet, evalEffectCode, varUsesTagOrField)
import Purust.CodeGen.IrSimplify (simplifyEffectBindCtorProj)
import Purust.CodeGen.ArrayAnalysis (maySetFastExnWith, mayThrowInTryWith, executesInEffectBlockWith, hoistUntouchedPropsForBoxedPoke, matchActiveSTWorkerCall, inferEffectScalarLeafTyWith)
import Purust.CodeGen.LoopAnalysis (canDirectSlotMutate, onlyBorrowedRefPropUses)
import Purust.CodeGen.EffectEmit (emitDiscardedIntCellEffect)

emitPrimEffectArm :: ExprCtx -> BackendEffect NeutralExpr -> String
emitPrimEffectArm { emitExpr, renames, valueEnums, currentMod, allZeroArity, reuseContext, aritiesMap, globalClassFields, bound, alive } operation =
    let prefix = if currentMod == "Control_Monad_ST_Internal" then "crate::" else "Purs_Control_Monad_ST_Internal::"
        operand otherAlive value = boxUnbox renames valueEnums globalClassFields currentMod Any
          (inferTypeExpr currentMod aritiesMap globalClassFields bound value)
          (emitExpr renames valueEnums currentMod allZeroArity reuseContext Nothing aritiesMap globalClassFields bound otherAlive false value)
        intSTRef refExpr = case localVarName refExpr of
          Just nm -> case Map.lookup nm reuseContext.intRefVars of
            Just h | h.isST -> Just h
            _ -> Nothing
          Nothing -> Nothing
        hoistedSTRef refExpr = case localVarName refExpr of
          Just nm -> case Map.lookup nm reuseContext.hoistedRefs of
            Just h | h.isST -> Just h.cellVar
            _ -> Nothing
          Nothing -> Nothing
        borrowedSTRef refExpr = case localVarName refExpr of
          Just nm | codegenExprTypeWithValueEnums valueEnums currentMod false (inferTypeExpr currentMod aritiesMap globalClassFields bound refExpr) == "crate::UnknownType" ->
            Just nm
          _ -> Nothing
    in case operation of
      EffectRefRead reference | Just h <- intSTRef reference ->
        "crate::mk_int(" <> h.valVar <> ")"
      EffectRefWrite reference value | Just h <- intSTRef reference ->
        let valRaw = emitExpr renames valueEnums currentMod allZeroArity reuseContext Nothing aritiesMap globalClassFields bound alive false value
            valInt = boxUnbox renames valueEnums globalClassFields currentMod Int (inferTypeExpr currentMod aritiesMap globalClassFields bound value) valRaw
            markWr = case h.trackWritten of
              Just wv -> wv <> " = true; "
              Nothing -> ""
        in "{ let __rw_v: i64 = " <> valInt <> "; " <> h.valVar <> " = __rw_v; " <> markWr <> "crate::mk_int(__rw_v) }"
      _ ->
        let call = case operation of
              EffectRefNew value -> "Control_Monad_ST_Internal_new_now(" <> operand alive value <> ")"
              EffectRefRead reference -> case hoistedSTRef reference of
                Just cellVar -> "Control_Monad_ST_Internal_read_cell_now(&" <> cellVar <> ")"
                Nothing -> case borrowedSTRef reference of
                  Just nm -> "Control_Monad_ST_Internal_read_ref_now(&" <> nm <> ")"
                  Nothing -> "Control_Monad_ST_Internal_read_now(" <> operand alive reference <> ")"
              EffectRefWrite reference value ->
                let valCode = operand (Set.union alive (freeVariables reference)) value
                in case hoistedSTRef reference of
                  Just cellVar -> "Control_Monad_ST_Internal_write_cell_now(" <> valCode <> ", &" <> cellVar <> ")"
                  Nothing -> case borrowedSTRef reference of
                    Just nm -> "Control_Monad_ST_Internal_write_ref_now(" <> valCode <> ", &" <> nm <> ")"
                    Nothing -> "Control_Monad_ST_Internal_write_now(" <> valCode <> ", " <> operand alive reference <> ")"
        in prefix <> call

emitEffectBindArm :: ExprCtx -> Maybe Ident -> Level -> NeutralExpr -> NeutralExpr -> String
emitEffectBindArm { emitExpr, renames, valueEnums, currentMod, allZeroArity, reuseContext, boxCtx, mbLoop, aritiesMap, globalClassFields, bound, alive, inEffectBlock } mbIdent lvl val body =
    let name = case mbIdent of
          Just (Ident n) -> sanitizeIdent n
          Nothing -> "lvl_" <> show (unwrap lvl)
        
        stripEffectDefer :: NeutralExpr -> NeutralExpr
        stripEffectDefer e@(NeutralExpr effectSyntax) = case effectSyntax of
          EffectDefer inner -> stripEffectDefer inner
          Abs _ inner -> stripEffectDefer inner
          UncurriedEffectAbs _ inner -> stripEffectDefer inner
          Let ident l v innerBody -> NeutralExpr (Let ident l v (stripEffectDefer innerBody))
          LetRec l bindings innerBody -> NeutralExpr (LetRec l bindings (stripEffectDefer innerBody))
          Typed ty inner -> NeutralExpr (Typed ty (stripEffectDefer inner))
          _ -> e
          
        realVal = stripEffectDefer val
        fusedEffProj = simplifyEffectBindCtorProj name realVal body
        fusedTry = do
          actionRaw <- extractTryImplCall currentMod realVal
          let rightVar = "__purust_try_r_" <> name
              leftVar = "__purust_try_l_" <> name
          branches <- extractFusedTryBranch name rightVar leftVar body
          pure { action: stripEffectLambda actionRaw, rightVar, leftVar, branches }
        fusedPeek = do
          peekCall <- extractPeekImplCall currentMod realVal
          let fieldVar = "__purust_peek_" <> name
          branches <- extractFusedPeekBranch name fieldVar body
          pure { peekCall, fieldVar, branches }
        fusedPeekLet = do
          peekCall <- extractPeekImplCall currentMod realVal
          let fieldVar = "__purust_peek_" <> name
          pl <- extractFusedPeekLet name fieldVar body
          guard (not (isEffectNode pl.justVal) && not (isEffectNode pl.nothingVal))
          pure { peekCall, fieldVar, pl }
    in case fusedEffProj, fusedTry, fusedPeek, fusedPeekLet of
      Just ep, _, _, _ ->
        emitExpr renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound alive inEffectBlock
          (NeutralExpr (EffectBind (Just (Ident ep.newName)) (Level (-955)) ep.newVal ep.newBody))
      Nothing, Just { action, rightVar, leftVar, branches }, _, _ ->
        let
          exnPrefix = if currentMod == "Effect_Exception" then "crate::" else "Purs_Effect_Exception::"
          rightVars = freeVariables branches.rightArm
          leftVars = freeVariables branches.leftArm
          genTryArm armVar armTy armExpr =
            let armReuse = shadowReuseVars [ armVar ] reuseContext
                armBound = Map.insert armVar armTy bound
                armExecutesInline = inEffectBlock && executesInEffectBlockWith armReuse currentMod armExpr
                rawArm = emitExpr renames valueEnums currentMod allZeroArity armReuse mbLoop aritiesMap globalClassFields armBound alive inEffectBlock armExpr
            in if armExecutesInline || isEffectNode armExpr || isJust reuseContext.targetUnboxedEffScalar || isJust reuseContext.targetUnboxedRet then rawArm else evalEffectCode rawArm
        in if not (mayThrowInTryWith boxCtx currentMod action) then
          let
            aliveForAct = Set.union alive rightVars
            mbActScalar =
              if Set.member rightVar rightVars then
                inferEffectScalarLeafTyWith valueEnums currentMod boxCtx aritiesMap globalClassFields bound action
              else Nothing
          in case mbActScalar of
            Just sTy ->
              let actCode = emitExpr renames valueEnums currentMod allZeroArity (boxCtx { targetUnboxedEffScalar = Just sTy }) Nothing aritiesMap globalClassFields bound aliveForAct true action
                  sTyStr = codegenExprTypeWithValueEnums valueEnums currentMod true sTy
              in "{\n    let mut " <> rightVar <> ": " <> sTyStr <> " = " <> actCode <> ";\n    " <> genTryArm rightVar sTy branches.rightArm <> "\n}"
            Nothing ->
              let actExecInline = executesInEffectBlockWith boxCtx currentMod action
                  rawAct =
                    if actExecInline then
                      emitExpr renames valueEnums currentMod allZeroArity boxCtx Nothing aritiesMap globalClassFields bound aliveForAct true action
                    else
                      boxUnbox renames valueEnums globalClassFields currentMod Any (inferTypeExpr currentMod aritiesMap globalClassFields bound action)
                        (emitExpr renames valueEnums currentMod allZeroArity boxCtx Nothing aritiesMap globalClassFields bound aliveForAct false action)
                  actCode = if actExecInline then rawAct else evalEffectCode rawAct
                  bindAct = if Set.member rightVar rightVars then "    let mut " <> rightVar <> ": crate::UnknownType = " <> actCode <> ";\n" else "    drop(" <> actCode <> ");\n"
              in "{\n" <> bindAct <> "    " <> genTryArm rightVar Any branches.rightArm <> "\n}"
        else
          let
            aliveForAct = Set.union alive (Set.union rightVars leftVars)
            actExecInline = executesInEffectBlockWith boxCtx currentMod action
            rawAct =
              if actExecInline then
                emitExpr renames valueEnums currentMod allZeroArity boxCtx Nothing aritiesMap globalClassFields bound aliveForAct true action
              else
                boxUnbox renames valueEnums globalClassFields currentMod Any (inferTypeExpr currentMod aritiesMap globalClassFields bound action)
                  (emitExpr renames valueEnums currentMod allZeroArity boxCtx Nothing aritiesMap globalClassFields bound aliveForAct false action)
            actCode = if actExecInline then rawAct else evalEffectCode rawAct
            rPat = if Set.member rightVar rightVars then "mut " <> rightVar else "_"
            lPat = if Set.member leftVar leftVars then "mut " <> leftVar else "_"
          in "match " <> exnPrefix <> "purust_exception_try_fast(|| { " <> actCode <> " }) {\n    std::result::Result::Ok(" <> rPat <> ") => {\n        " <> genTryArm rightVar Any branches.rightArm <> "\n    }\n    std::result::Result::Err(" <> lPat <> ") => {\n        " <> genTryArm leftVar Any branches.leftArm <> "\n    }\n}"
      Nothing, Nothing, Just { peekCall, fieldVar, branches }, _ ->
        let
          arrPrefix = if currentMod == "Data_Array_ST" then "crate::" else "Purs_Data_Array_ST::"
          branchVars = Set.union (freeVariables branches.justArm) (freeVariables branches.nothingArm)
          aliveForIdx = Set.union alive (Set.union (freeVariables peekCall.arr) branchVars)
          idxRaw = emitExpr renames valueEnums currentMod allZeroArity boxCtx Nothing aritiesMap globalClassFields bound aliveForIdx false peekCall.idx
          idxCode = boxUnbox renames valueEnums globalClassFields currentMod Int (inferTypeExpr currentMod aritiesMap globalClassFields bound peekCall.idx) idxRaw
          arrRefCode = case localVarName peekCall.arr of
            Just arrVar -> "&" <> arrVar
            Nothing ->
              let arrRaw = emitExpr renames valueEnums currentMod allZeroArity boxCtx Nothing aritiesMap globalClassFields bound (Set.union alive branchVars) false peekCall.arr
              in "&(" <> boxUnbox renames valueEnums globalClassFields currentMod Any (inferTypeExpr currentMod aritiesMap globalClassFields bound peekCall.arr) arrRaw <> ")"
          justBound = Map.insert fieldVar Any bound
          genArm armBound armExpr =
            let armExecutesInline = inEffectBlock && executesInEffectBlockWith reuseContext currentMod armExpr
                rawArm = emitExpr renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields armBound alive inEffectBlock armExpr
            in if armExecutesInline || isEffectNode armExpr || isJust reuseContext.targetUnboxedEffScalar then rawArm else evalEffectCode rawArm
        in case localVarName peekCall.arr >>= \nm -> map (Tuple nm) (Map.lookup nm reuseContext.intSTArrVars) of
          Just (Tuple arrNm stInfo) ->
            let provenRead = do
                  clb <- reuseContext.countedLoopBounds
                  ps <- Map.lookup arrNm clb.provenSTArrs
                  co <- resolveCountedOffset clb peekCall.idx
                  if co.base == ps.base && co.off >= ps.minOff && co.off <= ps.maxOff then
                    let elemVal = ps.sliceVar <> "[" <> countedUsizeExpr clb co.off <> "]" <> (if ps.elemKind == STArrBoxed then ".clone()" else "")
                    in Just ("{\n    let mut " <> fieldVar <> ": " <> stArrLogicalRustType ps.elemKind <> " = " <> stArrLoadVal ps.elemKind elemVal <> ";\n    " <> genArm (Map.insert fieldVar (stArrElemType ps.elemKind) bound) branches.justArm <> "\n}")
                  else Nothing
            in case provenRead of
              Just directCode -> directCode
              Nothing ->
                "if let std::option::Option::Some(mut " <> fieldVar <> ") = " <> stArrGetOpt stInfo idxCode <> " {\n    " <>
                genArm (Map.insert fieldVar (stArrElemType stInfo.elemKind) bound) branches.justArm <> "\n} else {\n    " <>
                genArm bound branches.nothingArm <> "\n}"
          Nothing ->
            "if let std::option::Option::Some(mut " <> fieldVar <> ") = " <> arrPrefix <> "Data_Array_ST_peek_now(" <> idxCode <> ", " <> arrRefCode <> ") {\n    " <>
            genArm justBound branches.justArm <> "\n} else {\n    " <>
            genArm bound branches.nothingArm <> "\n}"
      Nothing, Nothing, Nothing, Just { peekCall, fieldVar, pl } ->
        let
          arrPrefix = if currentMod == "Data_Array_ST" then "crate::" else "Purs_Data_Array_ST::"
          restVars = freeVariables pl.rest
          branchVars = Set.union (freeVariables pl.justVal) (Set.union (freeVariables pl.nothingVal) restVars)
          aliveForIdx = Set.union alive (Set.union (freeVariables peekCall.arr) branchVars)
          idxRaw = emitExpr renames valueEnums currentMod allZeroArity boxCtx Nothing aritiesMap globalClassFields bound aliveForIdx false peekCall.idx
          idxCode = boxUnbox renames valueEnums globalClassFields currentMod Int (inferTypeExpr currentMod aritiesMap globalClassFields bound peekCall.idx) idxRaw
          arrRefCode = case localVarName peekCall.arr of
            Just arrVar -> "&" <> arrVar
            Nothing ->
              let arrRaw = emitExpr renames valueEnums currentMod allZeroArity boxCtx Nothing aritiesMap globalClassFields bound (Set.union alive branchVars) false peekCall.arr
              in "&(" <> boxUnbox renames valueEnums globalClassFields currentMod Any (inferTypeExpr currentMod aritiesMap globalClassFields bound peekCall.arr) arrRaw <> ")"
          mbStInfo = localVarName peekCall.arr >>= \nm -> Map.lookup nm reuseContext.intSTArrVars
          fieldTy = case mbStInfo of
            Just stInfo -> stArrElemType stInfo.elemKind
            Nothing -> Any
          justBound = Map.insert fieldVar fieldTy bound
          jTy = inferTypeExpr currentMod aritiesMap globalClassFields justBound pl.justVal
          nTy = inferTypeExpr currentMod aritiesMap globalClassFields bound pl.nothingVal
          isSimpleValTy t = case unwrapType t of
            Int -> true
            Number -> true
            Boolean -> true
            Char -> true
            String -> true
            _ -> isJust (closedRecordStruct renames reuseContext.knownRecordShapes t)
          letTy =
            if unwrapType jTy == Any && isSimpleValTy nTy then nTy
            else if unwrapType nTy == Any && isSimpleValTy jTy then jTy
            else if codegenExprTypeWithValueEnums valueEnums currentMod true jTy == codegenExprTypeWithValueEnums valueEnums currentMod true nTy then jTy
            else Any
          letTyStr = codegenExprTypeWithValueEnums valueEnums currentMod true letTy
          armAlive = Set.union alive restVars
          justRaw = emitExpr renames valueEnums currentMod allZeroArity boxCtx Nothing aritiesMap globalClassFields justBound armAlive false pl.justVal
          justCode = boxUnbox renames valueEnums globalClassFields currentMod letTy jTy justRaw
          nothingRaw = emitExpr renames valueEnums currentMod allZeroArity boxCtx Nothing aritiesMap globalClassFields bound armAlive false pl.nothingVal
          nothingCode = boxUnbox renames valueEnums globalClassFields currentMod letTy nTy nothingRaw
          mbPeekRecStruct =
            if localVarName pl.justVal == Just fieldVar then map _.structName (closedRecordStruct renames reuseContext.knownRecordShapes letTy)
            else Nothing
          peekOptExpr = case mbStInfo of
            Just stInfo -> stArrGetOptTyped mbPeekRecStruct stInfo idxCode
            Nothing -> arrPrefix <> "Data_Array_ST_peek_now(" <> idxCode <> ", " <> arrRefCode <> ")"
          restBound = Map.insert pl.letName letTy bound
          restMbLoop = case mbLoop of
            Just l | l.name == pl.letName -> Nothing
            _ -> mbLoop
          restReuse = shadowReuseVars [ pl.letName ] reuseContext
          restContinues = continuesLoop currentMod restMbLoop pl.rest
          restExecutesInline = inEffectBlock && executesInEffectBlockWith restReuse currentMod pl.rest
          restRaw = emitExpr renames valueEnums currentMod allZeroArity restReuse restMbLoop aritiesMap globalClassFields restBound alive inEffectBlock pl.rest
          restCode = if restContinues || restExecutesInline || isEffectNode pl.rest || isJust reuseContext.targetUnboxedEffScalar then restRaw else evalEffectCode restRaw
          deadCode = if Set.member pl.letName restVars then "" else "    drop(" <> pl.letName <> ");\n"
          provenPeekLet = do
            clb <- reuseContext.countedLoopBounds
            arrNm <- localVarName peekCall.arr
            ps <- Map.lookup arrNm clb.provenSTArrs
            co <- resolveCountedOffset clb peekCall.idx
            if co.base == ps.base && co.off >= ps.minOff && co.off <= ps.maxOff then
              let slotExpr = ps.sliceVar <> "[" <> countedUsizeExpr clb co.off <> "]"
                  roDirectRec = do
                    guard (ps.elemKind == STArrBoxed && localVarName pl.justVal == Just fieldVar && (ps.readOnly || not (Set.member arrNm restVars)))
                    rec <- closedRecordStruct renames reuseContext.knownRecordShapes letTy
                    guard (onlyBorrowedRefPropUses pl.letName pl.rest && allDirectRecPropsValid pl.letName rec.fieldSet pl.rest)
                    let ptrVar = "__dr_rr_" <> pl.letName
                        drReuse = restReuse { directRecPtrVars = Map.insert pl.letName { structName: rec.structName, fieldSet: rec.fieldSet, ptrVar, isMut: false, stSlot: Nothing } restReuse.directRecPtrVars }
                        fastRestRaw = emitExpr renames valueEnums currentMod allZeroArity drReuse restMbLoop aritiesMap globalClassFields restBound alive inEffectBlock pl.rest
                        fastRestCode = if restContinues || restExecutesInline || isEffectNode pl.rest || isJust reuseContext.targetUnboxedEffScalar then fastRestRaw else evalEffectCode fastRestRaw
                        fallbackArm = "{\n    let mut " <> pl.letName <> ": " <> letTyStr <> " = { let mut " <> fieldVar <> ": " <> stArrLogicalRustType ps.elemKind <> " = " <> stArrLoadVal ps.elemKind (slotExpr <> ".clone()") <> "; " <> justCode <> " };\n" <> deadCode <> "    " <> restCode <> "\n}"
                    pure ("if let purust_core::Value::" <> rec.structName <> "(ref " <> ptrVar <> ") = " <> slotExpr <> " {\n    " <> fastRestCode <> "\n} else " <> fallbackArm)
              in case roDirectRec of
                Just fast -> Just fast
                Nothing ->
                  let elemVal = slotExpr <> (if ps.elemKind == STArrBoxed then ".clone()" else "")
                  in Just ("{\n    let mut " <> pl.letName <> ": " <> letTyStr <> " = { let mut " <> fieldVar <> ": " <> stArrLogicalRustType ps.elemKind <> " = " <> stArrLoadVal ps.elemKind elemVal <> "; " <> justCode <> " };\n" <> deadCode <> "    " <> restCode <> "\n}")
            else Nothing
          directSlotMutPeekLet = do
            arrNm <- localVarName peekCall.arr
            stInfo <- mbStInfo
            guard (stInfo.elemKind == STArrBoxed && localVarName pl.justVal == Just fieldVar)
            rec <- closedRecordStruct renames reuseContext.knownRecordShapes letTy
            if stInfo.readOnly && onlyBorrowedRefPropUses pl.letName pl.rest && allDirectRecPropsValid pl.letName rec.fieldSet pl.rest then
              let idxVar = "__dr_idx_" <> pl.letName
                  ptrVar = "__dr_rr_" <> pl.letName
                  drReuse = restReuse { directRecPtrVars = Map.insert pl.letName { structName: rec.structName, fieldSet: rec.fieldSet, ptrVar, isMut: false, stSlot: Nothing } restReuse.directRecPtrVars }
                  fastRestRaw = emitExpr renames valueEnums currentMod allZeroArity drReuse restMbLoop aritiesMap globalClassFields restBound alive inEffectBlock pl.rest
                  fastRestCode = if restContinues || restExecutesInline || isEffectNode pl.rest || isJust reuseContext.targetUnboxedEffScalar then fastRestRaw else evalEffectCode fastRestRaw
                  fallbackPeekOpt = stArrGetOptTyped mbPeekRecStruct stInfo idxVar
                  fallbackBlock = "{\n    let mut " <> pl.letName <> ": " <> letTyStr <> " = if let std::option::Option::Some(mut " <> fieldVar <> ") = " <> fallbackPeekOpt <> " {\n        " <> justCode <> "\n    } else {\n        " <> nothingCode <> "\n    };\n" <> deadCode <> "    " <> restCode <> "\n}"
              in Just ("{\n    let " <> idxVar <> ": i64 = " <> idxCode <> ";\n    if let std::option::Option::Some(purust_core::Value::" <> rec.structName <> "(ref " <> ptrVar <> ")) = usize::try_from(" <> idxVar <> ").ok().and_then(|__i| " <> stInfo.vecVar <> ".get(__i)) {\n        " <> fastRestCode <> "\n    } else " <> fallbackBlock <> "\n}")
            else if not stInfo.readOnly && canDirectSlotMutate currentMod restMbLoop arrNm peekCall.idx pl.letName rec.fieldSet pl.rest then
              let idxVar = "__dr_idx_" <> pl.letName
                  rrVar = "__dr_rr_" <> pl.letName
                  ptrVar = "__dr_rm_" <> pl.letName
                  drReuse = restReuse { directRecPtrVars = Map.insert pl.letName { structName: rec.structName, fieldSet: rec.fieldSet, ptrVar, isMut: true, stSlot: Just { arrNm, idxExpr: peekCall.idx } } restReuse.directRecPtrVars }
                  fastRestRaw = emitExpr renames valueEnums currentMod allZeroArity drReuse restMbLoop aritiesMap globalClassFields restBound alive inEffectBlock pl.rest
                  fastRestCode = if restContinues || restExecutesInline || isEffectNode pl.rest || isJust reuseContext.targetUnboxedEffScalar then fastRestRaw else evalEffectCode fastRestRaw
                  fallbackPeekOpt = stArrGetOptTyped mbPeekRecStruct stInfo idxVar
                  fallbackBlock = "{\n    let mut " <> pl.letName <> ": " <> letTyStr <> " = if let std::option::Option::Some(mut " <> fieldVar <> ") = " <> fallbackPeekOpt <> " {\n        " <> justCode <> "\n    } else {\n        " <> nothingCode <> "\n    };\n" <> deadCode <> "    " <> restCode <> "\n}"
              in Just ("{\n    let " <> idxVar <> ": i64 = " <> idxCode <> ";\n    if let std::option::Option::Some(purust_core::Value::" <> rec.structName <> "(ref mut " <> rrVar <> ")) = usize::try_from(" <> idxVar <> ").ok().and_then(|__i| " <> stInfo.vecVar <> ".get_mut(__i)) {\n        let " <> ptrVar <> " = perceus_ptr::PerceusPtr::make_mut(" <> rrVar <> ");\n        " <> fastRestCode <> "\n    } else " <> fallbackBlock <> "\n}")
            else Nothing
        in case provenPeekLet of
          Just directCode -> directCode
          Nothing -> case directSlotMutPeekLet of
            Just directMut -> directMut
            Nothing -> "{\n    let mut " <> pl.letName <> ": " <> letTyStr <> " = if let std::option::Option::Some(mut " <> fieldVar <> ") = " <> peekOptExpr <> " {\n        " <> justCode <> "\n    } else {\n        " <> nothingCode <> "\n    };\n" <> deadCode <> "    " <> restCode <> "\n}"
      Nothing, Nothing, Nothing, Nothing ->
        let
          hoistedPoke =
            if Map.isEmpty reuseContext.directRecPtrVars then
              hoistUntouchedPropsForBoxedPoke reuseContext.typedRecordLayouts renames valueEnums currentMod reuseContext.knownRecordShapes reuseContext.intSTArrVars bound alive name realVal body
            else { decls: "", body, bound }
          effBody = hoistedPoke.body
          effBound = hoistedPoke.bound
          wrapHoist code = if hoistedPoke.decls == "" then code else "{\n" <> hoistedPoke.decls <> code <> "\n}"
          valExecutesInline = executesInEffectBlockWith boxCtx currentMod realVal
          aliveForVal = Set.union alive (freeVariables effBody)
          rawValCode =
            if valExecutesInline then
              emitExpr renames valueEnums currentMod allZeroArity boxCtx Nothing aritiesMap globalClassFields effBound aliveForVal true realVal
            else
              boxUnbox renames valueEnums globalClassFields currentMod Any (inferTypeExpr currentMod aritiesMap globalClassFields effBound realVal)
                (emitExpr renames valueEnums currentMod allZeroArity boxCtx Nothing aritiesMap globalClassFields effBound aliveForVal true realVal)
          
          valCode = if valExecutesInline then rawValCode else evalEffectCode rawValCode
          
          bodyVars = freeVariables effBody
          mbIntReadVar = matchIntRefRead currentMod reuseContext realVal
          isUnboxedMaybeEff e = case stripCodegenWrappers e of
            NeutralExpr (EffectDefer inner) -> isUnboxedMaybeEff inner
            NeutralExpr (Branch bs def) ->
              let arms = Array.snoc (map (\(Pair _ b) -> b) (NonEmptyArray.toArray bs)) def
              in Array.all (\a -> isUnboxedMaybeEff a || alwaysDiverges a || case stripCodegenWrappers a of
                   NeutralExpr (EffectPure p) -> isMaybeNothing currentMod p
                   _ -> false) arms
                && Array.any isUnboxedMaybeEff arms
            _ -> isJust (extractPeekImplCall currentMod e) || isJust (extractPopImplCall currentMod e)
          mbUnboxedMaybeEff =
            if Set.member name bodyVars
              && varUsesTagOrField name effBody
              && not (maySetFastExnWith boxCtx currentMod realVal)
              && Map.member "Data_Maybe_Just" aritiesMap
              && Map.member "Data_Maybe_Nothing" aritiesMap
              && isUnboxedMaybeEff realVal
            then Just (UnboxedMaybe Any)
            else Nothing
          valTy = inferTypeExpr currentMod aritiesMap globalClassFields effBound val
          boundTy = case mbIntReadVar of
            Just _ -> Int
            Nothing -> case unwrapType valTy of
              ADT _ _ [t] -> t
              _ -> Any
          mbUnboxedSTRecEff =
            if Set.member name bodyVars
              && isNothing mbIntReadVar
              && isNothing mbUnboxedMaybeEff
              && not (maySetFastExnWith boxCtx currentMod realVal)
            then case matchActiveSTWorkerCall currentMod boxCtx realVal of
              Just (STRetRecord fs) -> Just (UnboxedRecord fs)
              _ -> Nothing
            else Nothing
          mbUnboxedScalarEff =
            if Set.member name bodyVars
              && isNothing mbIntReadVar
              && isNothing mbUnboxedMaybeEff
              && isNothing mbUnboxedSTRecEff
              && not (maySetFastExnWith boxCtx currentMod realVal)
            then case inferEffectScalarLeafTyWith valueEnums currentMod boxCtx aritiesMap globalClassFields effBound realVal of
              Just sTy | unwrapType boundTy == Any || unwrapType boundTy == sTy -> Just sTy
              _ -> Nothing
            else Nothing
          newBound = Map.insert name boundTy effBound
          newMbLoop = case mbLoop of
            Just l | l.name == name -> Nothing
            _ -> mbLoop
          bodyContinues = continuesLoop currentMod newMbLoop effBody
          bodyExecutesInline = inEffectBlock && (bodyContinues || executesInEffectBlockWith reuseContext currentMod effBody)
          bodyReuse = shadowReuseVars [ name ] reuseContext
          rawBodyCode = emitExpr renames valueEnums currentMod allZeroArity bodyReuse newMbLoop aritiesMap globalClassFields newBound alive inEffectBlock effBody
          bodyCode = if bodyExecutesInline || isEffectNode effBody || isJust reuseContext.targetUnboxedEffScalar || isJust reuseContext.targetUnboxedRet then rawBodyCode else evalEffectCode rawBodyCode
        in
        wrapHoist $
        case mbUnboxedMaybeEff, mbUnboxedSTRecEff, mbUnboxedScalarEff of
          Just uk, _, _ ->
            let uValCode = emitExpr renames valueEnums currentMod allZeroArity (boxCtx { targetUnboxedRet = Just uk }) Nothing aritiesMap globalClassFields effBound aliveForVal true realVal
                uBodyReuse = bodyReuse { unboxedVars = Map.insert name uk bodyReuse.unboxedVars }
                uRawBody = emitExpr renames valueEnums currentMod allZeroArity uBodyReuse newMbLoop aritiesMap globalClassFields newBound alive inEffectBlock effBody
                uBodyCode = if bodyExecutesInline || isEffectNode effBody || isJust reuseContext.targetUnboxedEffScalar || isJust reuseContext.targetUnboxedRet then uRawBody else evalEffectCode uRawBody
            in "{\n    let mut " <> name <> ": " <> unboxedRetRustType valueEnums currentMod uk <> " = " <> uValCode <> ";\n    " <> uBodyCode <> "\n}"
          Nothing, Just uk, _ ->
            let uValCode = emitExpr renames valueEnums currentMod allZeroArity (boxCtx { targetUnboxedRet = Just uk }) Nothing aritiesMap globalClassFields effBound aliveForVal true realVal
                uBodyReuse = bodyReuse { unboxedVars = Map.insert name uk bodyReuse.unboxedVars }
                uRawBody = emitExpr renames valueEnums currentMod allZeroArity uBodyReuse newMbLoop aritiesMap globalClassFields newBound alive inEffectBlock effBody
                uBodyCode = if bodyExecutesInline || isEffectNode effBody || isJust reuseContext.targetUnboxedEffScalar || isJust reuseContext.targetUnboxedRet then uRawBody else evalEffectCode uRawBody
            in "{\n    let mut " <> name <> ": " <> unboxedRetRustType valueEnums currentMod uk <> " = " <> uValCode <> ";\n    " <> uBodyCode <> "\n}"
          Nothing, Nothing, Just sTy ->
            let sValCode = emitExpr renames valueEnums currentMod allZeroArity (boxCtx { targetUnboxedEffScalar = Just sTy }) Nothing aritiesMap globalClassFields effBound aliveForVal true realVal
                sBound = Map.insert name sTy effBound
                sRawBody = emitExpr renames valueEnums currentMod allZeroArity bodyReuse newMbLoop aritiesMap globalClassFields sBound alive inEffectBlock effBody
                sBodyCode = if bodyExecutesInline || isEffectNode effBody || isJust reuseContext.targetUnboxedEffScalar || isJust reuseContext.targetUnboxedRet then sRawBody else evalEffectCode sRawBody
                sTyStr = codegenExprTypeWithValueEnums valueEnums currentMod true sTy
            in "{\n    let mut " <> name <> ": " <> sTyStr <> " = " <> sValCode <> ";\n    " <> sBodyCode <> "\n}"
          Nothing, Nothing, Nothing ->
            let fastExnDummy = case reuseContext.targetUnboxedEffScalar of
                  Just Unit -> "()"
                  Just Int -> "0_i64"
                  Just Number -> "0.0_f64"
                  Just Boolean -> "false"
                  Just Char -> "'\\0'"
                  _ -> "purust_core::Value::Unit"
            in if maySetFastExnWith reuseContext currentMod realVal then
              if Set.member name bodyVars then
                "{\n" <>
                "    let __purust_eff_val = " <> valCode <> ";\n" <>
                "    if purust_core::fast_exn::has_pending() {\n" <>
                "        " <> fastExnDummy <> "\n" <>
                "    } else {\n" <>
                "        let mut " <> name <> " = " <> boxUnbox renames valueEnums globalClassFields currentMod boundTy Any "__purust_eff_val" <> ";\n" <>
                "        " <> bodyCode <> "\n" <>
                "    }\n" <>
                "}"
              else
                "{\n" <>
                "    drop(" <> valCode <> ");\n" <>
                "    if purust_core::fast_exn::has_pending() {\n" <>
                "        " <> fastExnDummy <> "\n" <>
                "    } else {\n" <>
                "        " <> bodyCode <> "\n" <>
                "    }\n" <>
                "}"
            else
              "{\n" <>
              -- A binder the continuation discards must not be converted to its declared
              -- type: the annotation can be an effect-shape approximation (a `Unit` where
              -- the run yields a `Step`), and `unwrap_unit` would panic inside the fiber
              -- (silently swallowed, stalling the runtime). Drop the raw value instead.
              (if Set.member name bodyVars then
                 case mbIntReadVar of
                   Just rv -> "    let mut " <> name <> ": i64 = " <> rv <> ";\n"
                   Nothing -> "    let mut " <> name <> " = " <> boxUnbox renames valueEnums globalClassFields currentMod boundTy Any valCode <> ";\n"
               else
                 case emitDiscardedIntCellEffect emitExpr renames valueEnums currentMod allZeroArity reuseContext aritiesMap globalClassFields effBound aliveForVal realVal of
                   Just stmt -> "    " <> stmt <> ";\n"
                   Nothing ->
                     case inferEffectScalarLeafTyWith valueEnums currentMod boxCtx aritiesMap globalClassFields effBound realVal of
                       Just sTy ->
                         let sValCode = emitExpr renames valueEnums currentMod allZeroArity (boxCtx { targetUnboxedEffScalar = Just sTy }) Nothing aritiesMap globalClassFields effBound aliveForVal true realVal
                         in "    let _ = " <> sValCode <> ";\n"
                       Nothing -> "    drop(" <> valCode <> ");\n") <>
              "    " <> bodyCode <> "\n" <>
              "}"
