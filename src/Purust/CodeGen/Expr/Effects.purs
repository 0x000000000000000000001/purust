-- | PrimEffect and EffectBind arms for expression emission.
module Purust.CodeGen.Expr.Effects
  ( emitPrimEffectArm
  , emitEffectBindArm
  ) where

import Prelude
import Control.Alternative (guard)
import PureScript.Backend.Optimizer.Syntax (BackendEffect(..), BackendSyntax(..), Level(..), Pair(..))
import PureScript.Backend.Optimizer.Semantics (NeutralExpr(..))
import PureScript.Backend.Optimizer.CoreFn (ExprType(..), Ident(..))
import Data.Array as Array
import Data.Array.NonEmpty as NonEmptyArray
import Data.Newtype (unwrap)
import Data.Tuple (Tuple(..))
import Data.Set as Set
import Data.String as String
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe, isJust, isNothing, maybe)
import Purust.CodeGen.Types (UnboxedRetKind(..), STArrElemKind(..), STWorkerRetKind(..), ExprCtx)
import Purust.CodeGen.TypeRepr (boundNames, exprChildren, stArrElemType, stArrElemRustType, stArrLogicalRustType, stArrLoadVal, stArrStoreVal, stArrGetOpt, stArrGetOptTyped, stArrIsCopy, stArrIsTlsScratch, closedRecordStruct, unwrapType, codegenExprTypeWithValueEnums, boxUnbox, stripCodegenWrappers, directCallName, isEffectNode, localVarName, freeVariables, sanitizeIdent, unboxedRetRustType)
import Purust.CodeGen.Ir.Core (allDirectRecPropsValid, countDirectPropReads, effectResultType, hasLitRecordMentioning, extractPeekImplCall, extractTryImplCall, inferTypeExpr, matchScalarRefRead, shadowReuseVars)
import Purust.CodeGen.Ir.Analysis (activeInt32Vars, continuesLoop, stripEffectLambda, resolveCountedOffset, resolveAffineOffset, resolveBoundedRoIdx, countedUsizeExpr, extractFusedPeekBranch, extractFusedTryBranch, extractFusedPeekLet, evalEffectCode, varUsesTagOrField)
import Purust.CodeGen.Ir.Simplify (simplifyEffectBindCtorProj)
import Purust.CodeGen.Array.Analysis (maySetFastExnWith, mayThrowInTryWith, pureExprMayThrowWith, executesInEffectBlockWith, hoistUntouchedPropsForBoxedPoke, matchActiveSTWorkerCall, inferEffectScalarLeafTyWith)
import Purust.CodeGen.Loop.Analysis (canDirectSlotMutate, onlyBorrowedRefPropUsesInEff, canScalarizeLocalIntRef, canScalarizeLocalScalarRef, canScalarizeLocalValRef)
import Purust.CodeGen.Loop.SliceBceAnalysis (updateSliceBceForEffectBind)
import Purust.CodeGen.Effect.Emit (emitDiscardedIntCellEffect, emitLocalValRefRead, emitLocalValRefWrite)
import Purust.CodeGen.Effect.RefBorrowEmit (emitBorrowedFieldCall, emitSTArrayPeekCall, emitScalarRefReadExpr, stArrayElemType, stArrayPeekTypedSuffix)
import Purust.Opt.LocalSTArrayOpt (LocalSTArrayInit(..), extractLocalSTArrayInit, analyzeLocalSTArrayGroup, matchBorrowedFrozenSTArr)
import Purust.Opt.STArrayOpt (matchSTArrSwapBind, matchSameIdxScalarPokeGroup, resolveUnboxedMaybeEff)
import Purust.Opt.STStringBuilder (tryEmitSTStringBuilderBind)

emitPrimEffectArm :: ExprCtx -> BackendEffect NeutralExpr -> String
emitPrimEffectArm { emitExpr, renames, valueEnums, currentMod, allZeroArity, reuseContext, boxCtx, aritiesMap, globalClassFields, bound, alive } operation =
    let prefix = if currentMod == "Control_Monad_ST_Internal" then "crate::" else "Purs_Control_Monad_ST_Internal::"
        operand otherAlive value = boxUnbox renames valueEnums globalClassFields currentMod Any
          (inferTypeExpr currentMod aritiesMap globalClassFields bound value)
          (emitExpr renames valueEnums currentMod allZeroArity boxCtx Nothing aritiesMap globalClassFields bound otherAlive false value)
        intSTRef refExpr = localVarName refExpr >>= \nm -> case Map.lookup nm reuseContext.intRefVars of
          Just h | h.isST -> Just h
          _ -> Nothing
        valSTRef refExpr = localVarName refExpr >>= \nm -> case Map.lookup nm reuseContext.valRefVars of
          Just h | h.isST -> Just h
          _ -> Nothing
        hoistedSTRef refExpr = localVarName refExpr >>= \nm -> case Map.lookup nm reuseContext.hoistedRefs of
          Just h | h.isST -> Just h.cellVar
          _ -> Nothing
    in case operation of
      EffectRefRead reference | Just h <- intSTRef reference ->
        if reuseContext.targetUnboxedEffScalar == Just Int then h.valVar
        else "crate::mk_int(" <> h.valVar <> ")"
      EffectRefRead reference | Just h <- valSTRef reference ->
        emitLocalValRefRead reuseContext.targetUnboxedEffScalar h
      EffectRefWrite reference value | Just h <- intSTRef reference ->
        let valRaw = emitExpr renames valueEnums currentMod allZeroArity boxCtx Nothing aritiesMap globalClassFields bound alive false value
            valInt = boxUnbox renames valueEnums globalClassFields currentMod Int (inferTypeExpr currentMod aritiesMap globalClassFields bound value) valRaw
            markWr = case h.trackWritten of
              Just wv -> wv <> " = true; "
              Nothing -> ""
        in "{ let __rw_v: i64 = " <> valInt <> "; " <> h.valVar <> " = __rw_v; " <> markWr <> "crate::mk_int(__rw_v) }"
      EffectRefWrite reference value | Just h <- valSTRef reference ->
        emitLocalValRefWrite emitExpr renames valueEnums currentMod allZeroArity boxCtx aritiesMap globalClassFields bound alive h value
      EffectRefNew value -> prefix <> "Control_Monad_ST_Internal_new_now(" <> operand alive value <> ")"
      EffectRefRead reference ->
        emitScalarRefReadExpr emitExpr renames valueEnums currentMod allZeroArity reuseContext boxCtx aritiesMap globalClassFields bound alive true reference
      EffectRefWrite reference value ->
        let valCode = operand (Set.union alive (freeVariables reference)) value
        in case hoistedSTRef reference of
          Just cellVar -> prefix <> "Control_Monad_ST_Internal_write_cell_now(" <> valCode <> ", &" <> cellVar <> ")"
          Nothing -> case emitBorrowedFieldCall renames valueEnums currentMod reuseContext aritiesMap globalClassFields bound reference (\rArg -> prefix <> "Control_Monad_ST_Internal_write_ref_now(__rw_v, " <> rArg <> ")") of
            Just blk -> "{ let __rw_v = " <> valCode <> "; " <> blk <> " }"
            Nothing -> prefix <> "Control_Monad_ST_Internal_write_now(" <> valCode <> ", " <> operand alive reference <> ")"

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
        fusedSTArrSwap =
          if inEffectBlock then matchSTArrSwapBind currentMod reuseContext.intSTArrVars name realVal body
          else Nothing
    in case fusedEffProj, fusedTry, fusedPeek, fusedPeekLet, fusedSTArrSwap of
      Just ep, _, _, _, _ ->
        emitExpr renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound alive inEffectBlock
          (NeutralExpr (EffectBind (Just (Ident ep.newName)) (Level (-955)) ep.newVal ep.newBody))
      Nothing, _, _, _, Just sw ->
        let
          bodyFvs = case sw.mbCond of
            Just c -> Set.unions [ freeVariables c.cond, freeVariables c.elseArm, freeVariables sw.rest ]
            Nothing -> freeVariables sw.rest
          aliveForA = Set.unions [ alive, freeVariables sw.idxB, bodyFvs ]
          aliveForB = Set.union alive bodyFvs
          iaRaw = emitExpr renames valueEnums currentMod allZeroArity boxCtx Nothing aritiesMap globalClassFields bound aliveForA false sw.idxA
          iaCode = boxUnbox renames valueEnums globalClassFields currentMod Int (inferTypeExpr currentMod aritiesMap globalClassFields bound sw.idxA) iaRaw
          ibRaw = emitExpr renames valueEnums currentMod allZeroArity boxCtx Nothing aritiesMap globalClassFields bound aliveForB false sw.idxB
          ibCode = boxUnbox renames valueEnums globalClassFields currentMod Int (inferTypeExpr currentMod aritiesMap globalClassFields bound sw.idxB) ibRaw
          swapStmt = "if let (std::option::Option::Some(__ua), std::option::Option::Some(__ub)) = (__sw_ua, __sw_ub) { unsafe { std::ptr::swap(" <> sw.stInfo.vecVar <> ".as_mut_ptr().add(__ua), " <> sw.stInfo.vecVar <> ".as_mut_ptr().add(__ub)); } }"
          uaInit = "let __sw_ua = usize::try_from(__sw_ia).ok().filter(|&__i| __i < " <> sw.stInfo.vecVar <> ".len());"
          ubInit = "let __sw_ub = usize::try_from(__sw_ib).ok().filter(|&__i| __i < " <> sw.stInfo.vecVar <> ".len());"
          restMbLoop = case mbLoop of
            Just l | l.name == sw.va || l.name == sw.vb -> Nothing
            _ -> mbLoop
          restReuse = shadowReuseVars [ sw.va, sw.vb ] reuseContext
          emitTail e =
            let rContinues = continuesLoop currentMod restMbLoop e
                rExec = inEffectBlock && (rContinues || executesInEffectBlockWith restReuse currentMod e)
                raw = emitExpr renames valueEnums currentMod allZeroArity restReuse restMbLoop aritiesMap globalClassFields bound alive inEffectBlock e
            in if rExec || isEffectNode e || isJust reuseContext.targetUnboxedEffScalar || isJust reuseContext.targetUnboxedRet then raw else evalEffectCode raw
          restCode = emitTail sw.rest
        in case sw.mbCond of
          Nothing ->
            "{\n    let __sw_ia: i64 = " <> iaCode <> ";\n    let __sw_ib: i64 = " <> ibCode <> ";\n    " <> uaInit <> "\n    " <> ubInit <> "\n    " <> swapStmt <> "\n    " <> restCode <> "\n}"
          Just c ->
            let
              uk = case sw.stInfo.elemKind of
                STArrBoxed -> UnboxedMaybeRef
                STArrAdt _ _ inner -> UnboxedMaybeAdtRef inner
                ek -> UnboxedMaybe (stArrElemType ek)
              ukTy = unboxedRetRustType valueEnums currentMod uk
              peekExpr uVar = case sw.stInfo.elemKind of
                STArrBoxed ->
                  uVar <> ".map(|__i| unsafe { " <> sw.stInfo.vecVar <> ".get_unchecked(__i) })"
                STArrAdt _ _ _ ->
                  uVar <> ".map(|__i| unsafe { " <> sw.stInfo.vecVar <> ".get_unchecked(__i).as_ref() })"
                STArrInt -> uVar <> ".map(|__i| (unsafe { *" <> sw.stInfo.vecVar <> ".get_unchecked(__i) }) as i64)"
                STArrByte -> uVar <> ".map(|__i| (unsafe { *" <> sw.stInfo.vecVar <> ".get_unchecked(__i) }) as i64)"
                STArrByteGuard -> uVar <> ".and_then(|__i| " <> sw.stInfo.vecVar <> ".peek(__i as i64))"
                STArrBool -> uVar <> ".map(|__i| unsafe { *" <> sw.stInfo.vecVar <> ".get_unchecked(__i) })"
                STArrNumber -> uVar <> ".map(|__i| unsafe { *" <> sw.stInfo.vecVar <> ".get_unchecked(__i) })"
              condReuse = boxCtx { unboxedVars = Map.insert sw.vb uk (Map.insert sw.va uk boxCtx.unboxedVars) }
              condBound = Map.insert sw.vb Any (Map.insert sw.va Any bound)
              condAlive = Set.unions [ alive, freeVariables sw.rest, freeVariables c.elseArm ]
              condRaw = emitExpr renames valueEnums currentMod allZeroArity condReuse Nothing aritiesMap globalClassFields condBound condAlive false c.cond
              condCode = boxUnbox renames valueEnums globalClassFields currentMod Boolean (inferTypeExpr currentMod aritiesMap globalClassFields condBound c.cond) condRaw
              elseCode = emitTail c.elseArm
            in "{\n    let __sw_ia: i64 = " <> iaCode <> ";\n    let __sw_ib: i64 = " <> ibCode <> ";\n    " <> uaInit <> "\n    " <> ubInit <> "\n    let __sw_go: bool = {\n        let mut " <> sw.va <> ": " <> ukTy <> " = " <> peekExpr "__sw_ua" <> ";\n        let mut " <> sw.vb <> ": " <> ukTy <> " = " <> peekExpr "__sw_ub" <> ";\n        " <> condCode <> "\n    };\n    if __sw_go {\n        " <> swapStmt <> "\n        " <> restCode <> "\n    } else {\n        " <> elseCode <> "\n    }\n}"
      Nothing, Just { action, rightVar, leftVar, branches }, _, _, _ ->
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
      Nothing, Nothing, Just { peekCall, fieldVar, branches }, _, _ ->
        let
          arrPrefix = if currentMod == "Data_Array_ST" then "crate::" else "Purs_Data_Array_ST::"
          branchVars = Set.union (freeVariables branches.justArm) (freeVariables branches.nothingArm)
          aliveForIdx = Set.union alive (Set.union (freeVariables peekCall.arr) branchVars)
          idxRaw = emitExpr renames valueEnums currentMod allZeroArity boxCtx Nothing aritiesMap globalClassFields bound aliveForIdx false peekCall.idx
          idxCode = boxUnbox renames valueEnums globalClassFields currentMod Int (inferTypeExpr currentMod aritiesMap globalClassFields bound peekCall.idx) idxRaw
          mkFallbackArrRef _ =
            let arrRaw = emitExpr renames valueEnums currentMod allZeroArity boxCtx Nothing aritiesMap globalClassFields bound (Set.union alive branchVars) false peekCall.arr
            in "&(" <> boxUnbox renames valueEnums globalClassFields currentMod Any (inferTypeExpr currentMod aritiesMap globalClassFields bound peekCall.arr) arrRaw <> ")"
          mbTypedPeek = stArrayElemType currentMod aritiesMap globalClassFields bound peekCall.arr >>= stArrayPeekTypedSuffix
          justBound = Map.insert fieldVar (maybe Any _.elemTy mbTypedPeek) bound
          genArm armBound armExpr =
            let armExecutesInline = inEffectBlock && executesInEffectBlockWith reuseContext currentMod armExpr
                rawArm = emitExpr renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields armBound alive inEffectBlock armExpr
            in if armExecutesInline || isEffectNode armExpr || isJust reuseContext.targetUnboxedEffScalar then rawArm else evalEffectCode rawArm
        in case localVarName peekCall.arr >>= \nm -> map (Tuple nm) (Map.lookup nm reuseContext.intSTArrVars) of
          Just (Tuple arrNm stInfo) ->
            let provenRead = case reuseContext.countedLoopBounds of
                  Nothing -> Nothing
                  Just clb ->
                    let direct1d = do
                          ps <- Map.lookup arrNm clb.provenSTArrs
                          co <- resolveCountedOffset clb peekCall.idx
                          guard (co.base == ps.base && co.off >= ps.minOff && co.off <= ps.maxOff)
                          let elemVal = ps.sliceVar <> "[" <> countedUsizeExpr clb co.off <> "]" <> (if not (stArrIsCopy ps.elemKind) then ".clone()" else "")
                          pure ("{\n    let mut " <> fieldVar <> ": " <> stArrLogicalRustType ps.elemKind <> " = " <> stArrLoadVal ps.elemKind elemVal <> ";\n    " <> genArm (Map.insert fieldVar (stArrElemType ps.elemKind) bound) branches.justArm <> "\n}")
                        directRo = do
                          co <- resolveCountedOffset clb peekCall.idx
                          ps <- Map.lookup (Tuple arrNm co.base) clb.provenSTRoSlices
                          guard (co.off >= ps.minOff && co.off <= ps.maxOff)
                          let delta = co.off - ps.minOff
                              idxExpr = if delta == 0 then "(" <> clb.usizeVar <> " - __rng_start)" else "((" <> clb.usizeVar <> " - __rng_start) + " <> show delta <> "_usize)"
                              elemVal = ps.sliceVar <> "[" <> idxExpr <> "]" <> (if not (stArrIsCopy ps.elemKind) then ".clone()" else "")
                          pure ("{\n    let mut " <> fieldVar <> ": " <> stArrLogicalRustType ps.elemKind <> " = " <> stArrLoadVal ps.elemKind elemVal <> ";\n    " <> genArm (Map.insert fieldVar (stArrElemType ps.elemKind) bound) branches.justArm <> "\n}")
                        directBoundedRo = do
                          br <- resolveBoundedRoIdx clb peekCall.idx
                          case Map.lookup (Tuple arrNm br.base) clb.provenSTRoSlices of
                            Just ps | ps.minOff <= 0 && ps.maxOff >= 0 ->
                              let idxExpr = if ps.minOff == 0 then "(" <> br.local <> " as usize)" else "((" <> br.local <> " as usize) + " <> show (-ps.minOff) <> "_usize)"
                                  elemVal = ps.sliceVar <> "[" <> idxExpr <> "]" <> (if not (stArrIsCopy ps.elemKind) then ".clone()" else "")
                              in Just ("{\n    let mut " <> fieldVar <> ": " <> stArrLogicalRustType ps.elemKind <> " = " <> stArrLoadVal ps.elemKind elemVal <> ";\n    " <> genArm (Map.insert fieldVar (stArrElemType ps.elemKind) bound) branches.justArm <> "\n}")
                            _ -> case Map.lookup arrNm clb.provenSTArrs of
                              Just ps | ps.readOnly && ps.base == br.base && ps.minOff <= 0 && ps.maxOff >= 0 ->
                                let elemVal = ps.sliceVar <> "[(" <> br.local <> " as usize)]" <> (if not (stArrIsCopy ps.elemKind) then ".clone()" else "")
                                in Just ("{\n    let mut " <> fieldVar <> ": " <> stArrLogicalRustType ps.elemKind <> " = " <> stArrLoadVal ps.elemKind elemVal <> ";\n    " <> genArm (Map.insert fieldVar (stArrElemType ps.elemKind) bound) branches.justArm <> "\n}")
                              _ -> Nothing
                        directAff = do
                          aff <- resolveAffineOffset currentMod clb peekCall.idx
                          pa <- Map.lookup (Tuple arrNm aff) clb.provenSTAffine
                          let elemVal =
                                if not (stArrIsCopy pa.elemKind) then "unsafe { " <> pa.sliceVar <> ".get_unchecked(" <> pa.indexExpr <> ") }.clone()"
                                else "unsafe { *" <> pa.sliceVar <> ".get_unchecked(" <> pa.indexExpr <> ") }"
                          pure ("{\n    let mut " <> fieldVar <> ": " <> stArrLogicalRustType pa.elemKind <> " = " <> stArrLoadVal pa.elemKind elemVal <> ";\n    " <> genArm (Map.insert fieldVar (stArrElemType pa.elemKind) bound) branches.justArm <> "\n}")
                    in case direct1d of
                      Just d -> Just d
                      Nothing -> case directRo of
                        Just d -> Just d
                        Nothing -> case directBoundedRo of
                          Just d -> Just d
                          Nothing -> directAff
            in case provenRead of
              Just directCode -> directCode
              Nothing ->
                "if let std::option::Option::Some(mut " <> fieldVar <> ") = " <> stArrGetOpt stInfo idxCode <> " {\n    " <>
                genArm (Map.insert fieldVar (stArrElemType stInfo.elemKind) bound) branches.justArm <> "\n} else {\n    " <>
                genArm bound branches.nothingArm <> "\n}"
          Nothing ->
            let peekCallCode = emitSTArrayPeekCall renames valueEnums currentMod reuseContext aritiesMap globalClassFields bound (map _.suffix mbTypedPeek) arrPrefix idxCode peekCall.arr mkFallbackArrRef
            in "if let std::option::Option::Some(mut " <> fieldVar <> ") = " <> peekCallCode <> " {\n    " <>
               genArm justBound branches.justArm <> "\n} else {\n    " <>
               genArm bound branches.nothingArm <> "\n}"
      Nothing, Nothing, Nothing, Just { peekCall, fieldVar, pl }, _ ->
        let
          arrPrefix = if currentMod == "Data_Array_ST" then "crate::" else "Purs_Data_Array_ST::"
          restVars = freeVariables pl.rest
          branchVars = Set.union (freeVariables pl.justVal) (Set.union (freeVariables pl.nothingVal) restVars)
          aliveForIdx = Set.union alive (Set.union (freeVariables peekCall.arr) branchVars)
          idxRaw = emitExpr renames valueEnums currentMod allZeroArity boxCtx Nothing aritiesMap globalClassFields bound aliveForIdx false peekCall.idx
          idxCode = boxUnbox renames valueEnums globalClassFields currentMod Int (inferTypeExpr currentMod aritiesMap globalClassFields bound peekCall.idx) idxRaw
          mkFallbackArrRef _ =
            let arrRaw = emitExpr renames valueEnums currentMod allZeroArity boxCtx Nothing aritiesMap globalClassFields bound (Set.union alive branchVars) false peekCall.arr
            in "&(" <> boxUnbox renames valueEnums globalClassFields currentMod Any (inferTypeExpr currentMod aritiesMap globalClassFields bound peekCall.arr) arrRaw <> ")"
          mbStInfo = localVarName peekCall.arr >>= \nm -> Map.lookup nm reuseContext.intSTArrVars
          nTy = inferTypeExpr currentMod aritiesMap globalClassFields bound pl.nothingVal
          mbTypedPeek = case mbStInfo of
            Just _ -> Nothing
            Nothing -> case stArrayElemType currentMod aritiesMap globalClassFields bound peekCall.arr >>= stArrayPeekTypedSuffix of
              Just tp -> Just tp
              Nothing -> if localVarName pl.justVal == Just fieldVar then stArrayPeekTypedSuffix nTy else Nothing
          fieldTy = case mbStInfo, mbTypedPeek of
            Just stInfo, _ -> stArrElemType stInfo.elemKind
            Nothing, Just tp -> tp.elemTy
            Nothing, Nothing -> Any
          justBound = Map.insert fieldVar fieldTy bound
          jTy = inferTypeExpr currentMod aritiesMap globalClassFields justBound pl.justVal
          isSimpleValTy t = case unwrapType t of
            Int -> true
            Number -> true
            Boolean -> true
            Char -> true
            String -> true
            _ -> isJust (closedRecordStruct reuseContext.typedRecordLayouts renames reuseContext.knownRecordShapes t)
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
            if localVarName pl.justVal == Just fieldVar then map _.structName (closedRecordStruct reuseContext.typedRecordLayouts renames reuseContext.knownRecordShapes letTy)
            else Nothing
          peekOptExpr = case mbStInfo of
            Just stInfo -> stArrGetOptTyped mbPeekRecStruct stInfo idxCode
            Nothing -> emitSTArrayPeekCall renames valueEnums currentMod reuseContext aritiesMap globalClassFields bound (map _.suffix mbTypedPeek) arrPrefix idxCode peekCall.arr mkFallbackArrRef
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
          canNarrowPeekI32 elemKind =
            elemKind == STArrInt
              && not (Set.isEmpty (activeInt32Vars reuseContext mbLoop))
              && localVarName pl.justVal == Just fieldVar
              && unwrapType letTy == Int
              && Set.member pl.letName restVars
              && pl.letName /= "_"
              && not (Set.member pl.letName (boundNames pl.rest))
              && not (goPeekCap pl.rest)
            where
            goPeekCap e =
              if not (Set.member pl.letName (freeVariables e)) then false
              else case stripCodegenWrappers e of
                NeutralExpr (EffectBind _ _ v b) -> goPeekCap (stripEffectDefer v) || goPeekCap b
                NeutralExpr (Branch bs fb) -> goPeekCap fb || Array.any (\(Pair c arm) -> goPeekCap c || goPeekCap arm) (NonEmptyArray.toArray bs)
                NeutralExpr (Abs _ _) -> true
                NeutralExpr (UncurriedAbs _ _) -> true
                NeutralExpr (UncurriedEffectAbs _ _) -> true
                NeutralExpr (EffectDefer _) -> true
                NeutralExpr (LetRec _ _ _) -> true
                _ -> Array.any goPeekCap (exprChildren e)
          emitProvenPeekBind elemKind slotValExpr =
            if canNarrowPeekI32 elemKind then
              let i32RestReuse = restReuse { localInt32Vars = Set.insert pl.letName restReuse.localInt32Vars }
                  i32RestRaw = emitExpr renames valueEnums currentMod allZeroArity i32RestReuse restMbLoop aritiesMap globalClassFields restBound alive inEffectBlock pl.rest
                  i32RestCode = if restContinues || restExecutesInline || isEffectNode pl.rest || isJust reuseContext.targetUnboxedEffScalar then i32RestRaw else evalEffectCode i32RestRaw
              in "{\n    let mut " <> pl.letName <> ": i32 = " <> slotValExpr <> ";\n    " <> i32RestCode <> "\n}"
            else
              "{\n    let mut " <> pl.letName <> ": " <> letTyStr <> " = { let mut " <> fieldVar <> ": " <> stArrLogicalRustType elemKind <> " = " <> stArrLoadVal elemKind slotValExpr <> "; " <> justCode <> " };\n" <> deadCode <> "    " <> restCode <> "\n}"
          provenPeekLet = do
            clb <- reuseContext.countedLoopBounds
            arrNm <- localVarName peekCall.arr
            let direct1d = do
                  ps <- Map.lookup arrNm clb.provenSTArrs
                  co <- resolveCountedOffset clb peekCall.idx
                  guard (co.base == ps.base && co.off >= ps.minOff && co.off <= ps.maxOff)
                  let slotExpr = ps.sliceVar <> "[" <> countedUsizeExpr clb co.off <> "]"
                      roDirectRec = do
                        guard (ps.elemKind == STArrBoxed && localVarName pl.justVal == Just fieldVar && (ps.readOnly || not (Set.member arrNm restVars)))
                        rec <- closedRecordStruct reuseContext.typedRecordLayouts renames reuseContext.knownRecordShapes letTy
                        guard (onlyBorrowedRefPropUsesInEff inEffectBlock pl.letName pl.rest && allDirectRecPropsValid pl.letName rec.fieldSet pl.rest)
                        let ptrVar = "__dr_rr_" <> pl.letName
                            drReuse = restReuse { directRecPtrVars = Map.insert pl.letName { structName: rec.structName, fieldSet: rec.fieldSet, ptrVar, isMut: false, stSlot: Nothing } restReuse.directRecPtrVars }
                            fastRestRaw = emitExpr renames valueEnums currentMod allZeroArity drReuse restMbLoop aritiesMap globalClassFields restBound alive inEffectBlock pl.rest
                            fastRestCode = if restContinues || restExecutesInline || isEffectNode pl.rest || isJust reuseContext.targetUnboxedEffScalar then fastRestRaw else evalEffectCode fastRestRaw
                            fallbackArm = "{\n    let mut " <> pl.letName <> ": " <> letTyStr <> " = { let mut " <> fieldVar <> ": " <> stArrLogicalRustType ps.elemKind <> " = " <> stArrLoadVal ps.elemKind (slotExpr <> ".clone()") <> "; " <> justCode <> " };\n" <> deadCode <> "    " <> restCode <> "\n}"
                        pure ("if let std::option::Option::Some(" <> ptrVar <> ") = purust_core::" <> rec.structName <> "::borrow_from_value(&" <> slotExpr <> ") {\n    " <> fastRestCode <> "\n} else " <> fallbackArm)
                  case roDirectRec of
                    Just fast -> Just fast
                    Nothing ->
                      let elemVal = slotExpr <> (if not (stArrIsCopy ps.elemKind) then ".clone()" else "")
                      in Just (emitProvenPeekBind ps.elemKind elemVal)
                directRo = do
                  co <- resolveCountedOffset clb peekCall.idx
                  ps <- Map.lookup (Tuple arrNm co.base) clb.provenSTRoSlices
                  guard (co.off >= ps.minOff && co.off <= ps.maxOff)
                  let delta = co.off - ps.minOff
                      idxExpr = if delta == 0 then "(" <> clb.usizeVar <> " - __rng_start)" else "((" <> clb.usizeVar <> " - __rng_start) + " <> show delta <> "_usize)"
                      elemVal = ps.sliceVar <> "[" <> idxExpr <> "]" <> (if not (stArrIsCopy ps.elemKind) then ".clone()" else "")
                  pure (emitProvenPeekBind ps.elemKind elemVal)
                directBoundedRo = do
                  br <- resolveBoundedRoIdx clb peekCall.idx
                  case Map.lookup (Tuple arrNm br.base) clb.provenSTRoSlices of
                    Just ps | ps.minOff <= 0 && ps.maxOff >= 0 ->
                      let idxExpr = if ps.minOff == 0 then "(" <> br.local <> " as usize)" else "((" <> br.local <> " as usize) + " <> show (-ps.minOff) <> "_usize)"
                          elemVal = ps.sliceVar <> "[" <> idxExpr <> "]" <> (if not (stArrIsCopy ps.elemKind) then ".clone()" else "")
                      in Just (emitProvenPeekBind ps.elemKind elemVal)
                    _ -> case Map.lookup arrNm clb.provenSTArrs of
                      Just ps | ps.readOnly && ps.base == br.base && ps.minOff <= 0 && ps.maxOff >= 0 ->
                        let elemVal = ps.sliceVar <> "[(" <> br.local <> " as usize)]" <> (if not (stArrIsCopy ps.elemKind) then ".clone()" else "")
                        in Just (emitProvenPeekBind ps.elemKind elemVal)
                      _ -> Nothing
                directAff = do
                  aff <- resolveAffineOffset currentMod clb peekCall.idx
                  pa <- Map.lookup (Tuple arrNm aff) clb.provenSTAffine
                  let elemVal =
                        if not (stArrIsCopy pa.elemKind) then "unsafe { " <> pa.sliceVar <> ".get_unchecked(" <> pa.indexExpr <> ") }.clone()"
                        else "unsafe { *" <> pa.sliceVar <> ".get_unchecked(" <> pa.indexExpr <> ") }"
                  pure (emitProvenPeekBind pa.elemKind elemVal)
            case direct1d of
              Just d -> Just d
              Nothing -> case directRo of
                Just d -> Just d
                Nothing -> case directBoundedRo of
                  Just d -> Just d
                  Nothing -> directAff
          directSlotMutPeekLet = do
            arrNm <- localVarName peekCall.arr
            stInfo <- mbStInfo
            guard (stInfo.elemKind == STArrBoxed && localVarName pl.justVal == Just fieldVar)
            rec <- closedRecordStruct reuseContext.typedRecordLayouts renames reuseContext.knownRecordShapes letTy
            if stInfo.readOnly && onlyBorrowedRefPropUsesInEff inEffectBlock pl.letName pl.rest && allDirectRecPropsValid pl.letName rec.fieldSet pl.rest then
              let idxVar = "__dr_idx_" <> pl.letName
                  ptrVar = "__dr_rr_" <> pl.letName
                  drReuse = restReuse { directRecPtrVars = Map.insert pl.letName { structName: rec.structName, fieldSet: rec.fieldSet, ptrVar, isMut: false, stSlot: Nothing } restReuse.directRecPtrVars }
                  fastRestRaw = emitExpr renames valueEnums currentMod allZeroArity drReuse restMbLoop aritiesMap globalClassFields restBound alive inEffectBlock pl.rest
                  fastRestCode = if restContinues || restExecutesInline || isEffectNode pl.rest || isJust reuseContext.targetUnboxedEffScalar then fastRestRaw else evalEffectCode fastRestRaw
                  fallbackPeekOpt = stArrGetOptTyped mbPeekRecStruct stInfo idxVar
                  fallbackBlock = "{\n    let mut " <> pl.letName <> ": " <> letTyStr <> " = if let std::option::Option::Some(mut " <> fieldVar <> ") = " <> fallbackPeekOpt <> " {\n        " <> justCode <> "\n    } else {\n        " <> nothingCode <> "\n    };\n" <> deadCode <> "    " <> restCode <> "\n}"
              in Just ("{\n    let " <> idxVar <> ": i64 = " <> idxCode <> ";\n    if let std::option::Option::Some(" <> ptrVar <> ") = usize::try_from(" <> idxVar <> ").ok().and_then(|__i| " <> stInfo.vecVar <> ".get(__i)).and_then(purust_core::" <> rec.structName <> "::borrow_from_value) {\n        " <> fastRestCode <> "\n    } else " <> fallbackBlock <> "\n}")
            else if not stInfo.readOnly && canDirectSlotMutate currentMod restMbLoop arrNm peekCall.idx pl.letName rec.fieldSet pl.rest then
              let idxVar = "__dr_idx_" <> pl.letName
                  ptrVar = "__dr_rm_" <> pl.letName
                  drReuse = restReuse { directRecPtrVars = Map.insert pl.letName { structName: rec.structName, fieldSet: rec.fieldSet, ptrVar, isMut: true, stSlot: Just { arrNm, idxExpr: peekCall.idx } } restReuse.directRecPtrVars }
                  fastRestRaw = emitExpr renames valueEnums currentMod allZeroArity drReuse restMbLoop aritiesMap globalClassFields restBound alive inEffectBlock pl.rest
                  fastRestCode = if restContinues || restExecutesInline || isEffectNode pl.rest || isJust reuseContext.targetUnboxedEffScalar then fastRestRaw else evalEffectCode fastRestRaw
                  fallbackPeekOpt = stArrGetOptTyped mbPeekRecStruct stInfo idxVar
                  fallbackBlock = "{\n    let mut " <> pl.letName <> ": " <> letTyStr <> " = if let std::option::Option::Some(mut " <> fieldVar <> ") = " <> fallbackPeekOpt <> " {\n        " <> justCode <> "\n    } else {\n        " <> nothingCode <> "\n    };\n" <> deadCode <> "    " <> restCode <> "\n}"
              in Just ("{\n    let " <> idxVar <> ": i64 = " <> idxCode <> ";\n    if let std::option::Option::Some(" <> ptrVar <> ") = usize::try_from(" <> idxVar <> ").ok().and_then(|__i| " <> stInfo.vecVar <> ".get_mut(__i)).and_then(purust_core::" <> rec.structName <> "::make_mut_in_value) {\n        " <> fastRestCode <> "\n    } else " <> fallbackBlock <> "\n}")
            else Nothing
          sameIdxScalarPokeLet = do
            guard inEffectBlock
            grp <- matchSameIdxScalarPokeGroup currentMod (pureExprMayThrowWith currentMod) reuseContext.intSTArrVars peekCall fieldVar pl
            let allLetNames = map _.letName grp.items
                grpReuse = shadowReuseVars allLetNames reuseContext
                grpMbLoop = case mbLoop of
                  Just l | Array.elem l.name allLetNames -> Nothing
                  _ -> mbLoop
                tailFvs = freeVariables grp.tailRest
                emitItem idx item =
                  let elemTy = stArrElemType item.stInfo.elemKind
                      laterFvs = Array.foldl (\acc it -> Set.union acc (freeVariables it.valExpr)) tailFvs (Array.drop (idx + 1) grp.items)
                      itemBound = Map.insert item.letName elemTy bound
                      vRaw = emitExpr renames valueEnums currentMod allZeroArity boxCtx Nothing aritiesMap globalClassFields itemBound (Set.union alive laterFvs) false item.valExpr
                      vConv = boxUnbox renames valueEnums globalClassFields currentMod elemTy (inferTypeExpr currentMod aritiesMap globalClassFields itemBound item.valExpr) vRaw
                  in "        if let std::option::Option::Some(__pm_slot) = " <> item.stInfo.vecVar <> ".get_mut(__pm_u) {\n" <>
                     "            let mut " <> item.letName <> ": " <> stArrLogicalRustType item.stInfo.elemKind <> " = " <> stArrLoadVal item.stInfo.elemKind "*__pm_slot" <> ";\n" <>
                     "            *__pm_slot = " <> stArrStoreVal item.stInfo.elemKind vConv <> ";\n" <>
                     "        }\n"
                itemStmts = String.joinWith "" (Array.mapWithIndex emitItem grp.items)
                tailContinues = continuesLoop currentMod grpMbLoop grp.tailRest
                tailExec = inEffectBlock && (tailContinues || executesInEffectBlockWith grpReuse currentMod grp.tailRest)
                tailRaw = emitExpr renames valueEnums currentMod allZeroArity grpReuse grpMbLoop aritiesMap globalClassFields bound alive inEffectBlock grp.tailRest
                tailCode = if tailContinues || tailExec || isEffectNode grp.tailRest || isJust reuseContext.targetUnboxedEffScalar then tailRaw else evalEffectCode tailRaw
            pure $
              "{\n    if let std::result::Result::Ok(__pm_u) = usize::try_from(" <> idxCode <> ") {\n" <>
              itemStmts <>
              "    }\n    " <> tailCode <> "\n}"
        in case provenPeekLet of
          Just directCode -> directCode
          Nothing -> case directSlotMutPeekLet of
            Just directMut -> directMut
            Nothing -> case sameIdxScalarPokeLet of
              Just fusedPoke -> fusedPoke
              Nothing -> "{\n    let mut " <> pl.letName <> ": " <> letTyStr <> " = if let std::option::Option::Some(mut " <> fieldVar <> ") = " <> peekOptExpr <> " {\n        " <> justCode <> "\n    } else {\n        " <> nothingCode <> "\n    };\n" <> deadCode <> "    " <> restCode <> "\n}"
      Nothing, Nothing, Nothing, Nothing, Nothing ->
        let
          pickLocalRef initE isST =
            let initTy = unwrapType (inferTypeExpr currentMod aritiesMap globalClassFields bound initE)
            in if initTy == Int && canScalarizeLocalIntRef currentMod reuseContext aritiesMap globalClassFields bound name isST body
            then Just { initE, isST, scalarTy: Just Int }
            else if (initTy == Boolean || initTy == Number || initTy == Char) && canScalarizeLocalScalarRef currentMod reuseContext aritiesMap globalClassFields bound name isST initTy body
            then Just { initE, isST, scalarTy: Just initTy }
            else if canScalarizeLocalValRef currentMod reuseContext aritiesMap globalClassFields bound name isST body
            then Just { initE, isST, scalarTy: Nothing }
            else Nothing
          mbLocalRef =
            if not inEffectBlock then Nothing
            else case stripCodegenWrappers realVal of
            NeutralExpr (PrimEffect (EffectRefNew initE)) -> pickLocalRef initE true
            NeutralExpr (App fn args)
              | [ initE ] <- NonEmptyArray.toArray args
              , Just fnNm <- directCallName currentMod fn
              , fnNm == "Effect_Ref__new" || fnNm == "Effect_Ref_new" || fnNm == "Control_Monad_ST_Internal_new" ->
                  pickLocalRef initE (fnNm == "Control_Monad_ST_Internal_new")
            _ -> Nothing
          mbLocalSTArr =
            if isJust mbLocalRef || not inEffectBlock then Nothing
            else do
              initKind <- extractLocalSTArrayInit currentMod realVal
              let newValTy = inferTypeExpr currentMod aritiesMap globalClassFields bound val
              elemKind <- analyzeLocalSTArrayGroup valueEnums currentMod reuseContext aritiesMap globalClassFields bound name newValTy initKind body
              pure { elemKind, initKind }
          mbBorrowedFrozenSTArr = if isJust mbLocalRef || isJust mbLocalSTArr || not inEffectBlock then Nothing else matchBorrowedFrozenSTArr currentMod stripEffectDefer reuseContext name realVal body
        in case tryEmitSTStringBuilderBind emitExpr renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound alive inEffectBlock name realVal body of
         Just sbCode -> sbCode
         Nothing -> case mbLocalRef, mbLocalSTArr, mbBorrowedFrozenSTArr of
          Just lref, _, _ ->
            let lrefVar = "__purust_lref_" <> name
                initRaw = emitExpr renames valueEnums currentMod allZeroArity boxCtx Nothing aritiesMap globalClassFields bound (Set.union alive (freeVariables body)) false lref.initE
                initTy = inferTypeExpr currentMod aritiesMap globalClassFields bound lref.initE
                targetTy = fromMaybe Any lref.scalarTy
                initCode = boxUnbox renames valueEnums globalClassFields currentMod targetTy initTy initRaw
                rustTy = case lref.scalarTy of
                  Just Int -> "i64"
                  Just Boolean -> "bool"
                  Just Number -> "f64"
                  Just Char -> "char"
                  _ -> "crate::UnknownType"
                newMbLoop = case mbLoop of
                  Just l | l.name == name -> Nothing
                  _ -> mbLoop
                baseSh = shadowReuseVars [ name ] reuseContext
                lrefReuse =
                  if lref.scalarTy == Just Int then baseSh { intRefVars = Map.insert name { valVar: lrefVar, isST: lref.isST, trackWritten: Nothing } baseSh.intRefVars }
                  else baseSh { valRefVars = Map.insert name { valVar: lrefVar, isST: lref.isST, scalarTy: lref.scalarTy } baseSh.valRefVars }
                bodyContinues = continuesLoop currentMod newMbLoop body
                bodyExecutesInline = inEffectBlock && (bodyContinues || executesInEffectBlockWith lrefReuse currentMod body)
                rawBody = emitExpr renames valueEnums currentMod allZeroArity lrefReuse newMbLoop aritiesMap globalClassFields (Map.insert name Any bound) alive inEffectBlock body
                bodyCode = if bodyExecutesInline || isEffectNode body || isJust reuseContext.targetUnboxedEffScalar || isJust reuseContext.targetUnboxedRet then rawBody else evalEffectCode rawBody
            in "{\n    let mut " <> lrefVar <> ": " <> rustTy <> " = " <> initCode <> ";\n    " <> bodyCode <> "\n}"
          Nothing, Just { elemKind, initKind }, _ ->
            let ownVar = "__purust_starr_own_" <> name
                vecVar = "__purust_starr_vec_" <> name
                elemRustTy = stArrElemRustType elemKind
                newMbLoop = case mbLoop of
                  Just l | l.name == name -> Nothing
                  _ -> mbLoop
                baseShadow = shadowReuseVars [ name ] reuseContext
                stReuse = baseShadow
                  { intSTArrVars = Map.insert name { vecVar, elemKind, readOnly: false } baseShadow.intSTArrVars }
                bodyContinues = continuesLoop currentMod newMbLoop body
                bodyExecutesInline = inEffectBlock && (bodyContinues || executesInEffectBlockWith stReuse currentMod body)
                rawBody = emitExpr renames valueEnums currentMod allZeroArity stReuse newMbLoop aritiesMap globalClassFields (Map.insert name Any bound) alive inEffectBlock body
                bodyCode = if bodyExecutesInline || isEffectNode body || isJust reuseContext.targetUnboxedEffScalar || isJust reuseContext.targetUnboxedRet then rawBody else evalEffectCode rawBody
                isTlsScratchScalar = stArrIsTlsScratch elemKind
                initDecl = case initKind of
                  LocalSTEmpty ->
                    if isTlsScratchScalar then
                      "    let mut " <> ownVar <> ": purust_core::TlsScratchVec<" <> elemRustTy <> "> = purust_core::TlsScratchVec::new();\n"
                    else
                      "    let mut " <> ownVar <> ": std::vec::Vec<" <> elemRustTy <> "> = std::vec::Vec::new();\n"
                  LocalSTReplicate countE initValE ->
                    let bodyFvs = freeVariables body
                        nAlive = Set.unions [ alive, freeVariables initValE, bodyFvs ]
                        vAlive = Set.union alive bodyFvs
                        nRaw = emitExpr renames valueEnums currentMod allZeroArity boxCtx Nothing aritiesMap globalClassFields bound nAlive false countE
                        nCode = boxUnbox renames valueEnums globalClassFields currentMod Int (inferTypeExpr currentMod aritiesMap globalClassFields bound countE) nRaw
                        vRaw = emitExpr renames valueEnums currentMod allZeroArity boxCtx Nothing aritiesMap globalClassFields bound vAlive false initValE
                        vConv = boxUnbox renames valueEnums globalClassFields currentMod (stArrElemType elemKind) (inferTypeExpr currentMod aritiesMap globalClassFields bound initValE) vRaw
                        vStore = stArrStoreVal elemKind vConv
                    in "    let __purust_starr_len_" <> name <> ": usize = (" <> nCode <> ").max(0) as usize;\n"
                       <> "    let __purust_starr_iv_" <> name <> ": " <> elemRustTy <> " = " <> vStore <> ";\n"
                       <> if isTlsScratchScalar then
                            "    let mut " <> ownVar <> ": purust_core::TlsScratchVec<" <> elemRustTy <> "> = purust_core::TlsScratchVec::replicate(__purust_starr_len_" <> name <> ", __purust_starr_iv_" <> name <> ");\n"
                          else
                            "    let mut " <> ownVar <> ": std::vec::Vec<" <> elemRustTy <> "> = std::vec![__purust_starr_iv_" <> name <> "; __purust_starr_len_" <> name <> "];\n"
                  LocalSTThaw arrE ->
                    let arrAlive = Set.union alive (freeVariables body)
                        arrRaw = emitExpr renames valueEnums currentMod allZeroArity boxCtx Nothing aritiesMap globalClassFields bound arrAlive false arrE
                        arrCode = boxUnbox renames valueEnums globalClassFields currentMod Any (inferTypeExpr currentMod aritiesMap globalClassFields bound arrE) arrRaw
                        convExpr = case elemKind of
                          STArrInt -> "purust_core::purust_array_into_int32_vec(" <> arrCode <> ")"
                          STArrByte -> "purust_core::purust_array_into_int32_vec(" <> arrCode <> ").into_iter().map(|__x| __x as u8).collect()"
                          STArrByteGuard -> "unreachable!()"
                          STArrNumber -> "purust_core::purust_array_into_number_vec(" <> arrCode <> ")"
                          STArrBool -> "purust_core::purust_array_into_bool_vec(" <> arrCode <> ")"
                          STArrAdt _ _ inner -> "{ let __st_src = " <> arrCode <> "; __st_src.array_iter().map(|__x| __x.into_class_shared::<" <> inner <> ">()).collect() }"
                          STArrBoxed -> "purust_core::purust_array_into_boxed_vec(" <> arrCode <> ")"
                    in "    let mut " <> ownVar <> ": std::vec::Vec<" <> elemRustTy <> "> = " <> convExpr <> ";\n"
                vecBorrowExpr = case initKind of
                  LocalSTThaw _ -> "&mut " <> ownVar
                  _ -> if isTlsScratchScalar then "&mut *" <> ownVar else "&mut " <> ownVar
            in "{\n" <> initDecl <> "    let " <> vecVar <> ": &mut std::vec::Vec<" <> elemRustTy <> "> = " <> vecBorrowExpr <> ";\n    " <> bodyCode <> "\n}"
          Nothing, Nothing, Just stInfo ->
            let newMbLoop = mbLoop >>= \l -> if l.name == name then Nothing else Just l
                baseSh = shadowReuseVars [ name ] reuseContext
                fzReuse = baseSh { borrowedFrozenSTArrs = Map.insert name stInfo baseSh.borrowedFrozenSTArrs }
                rawBody = emitExpr renames valueEnums currentMod allZeroArity fzReuse newMbLoop aritiesMap globalClassFields (Map.insert name Any bound) alive inEffectBlock body
            in if continuesLoop currentMod newMbLoop body || (inEffectBlock && executesInEffectBlockWith fzReuse currentMod body) || isEffectNode body || isJust reuseContext.targetUnboxedEffScalar || isJust reuseContext.targetUnboxedRet then rawBody else evalEffectCode rawBody
          Nothing, Nothing, Nothing ->
            let
              hoistedPoke = if Map.isEmpty reuseContext.directRecPtrVars then hoistUntouchedPropsForBoxedPoke reuseContext.typedRecordLayouts renames valueEnums currentMod reuseContext.knownRecordShapes reuseContext.intSTArrVars bound alive name realVal body else { decls: "", body, bound }
              effBody = hoistedPoke.body
              effBound = hoistedPoke.bound
              wrapHoist code = if hoistedPoke.decls == "" then code else "{\n" <> hoistedPoke.decls <> code <> "\n}"
              valExecutesInline = executesInEffectBlockWith boxCtx currentMod realVal
              aliveForVal = Set.union alive (freeVariables effBody)
              rawValCode = if valExecutesInline then emitExpr renames valueEnums currentMod allZeroArity boxCtx Nothing aritiesMap globalClassFields effBound aliveForVal true realVal else boxUnbox renames valueEnums globalClassFields currentMod Any (inferTypeExpr currentMod aritiesMap globalClassFields effBound realVal) (emitExpr renames valueEnums currentMod allZeroArity boxCtx Nothing aritiesMap globalClassFields effBound aliveForVal true realVal)
              valCode = if valExecutesInline then rawValCode else evalEffectCode rawValCode
              bodyVars = freeVariables effBody
              mbScalarReadVar = matchScalarRefRead currentMod reuseContext realVal
              mbUnboxedMaybeEff =
                if Set.member name bodyVars
                  && not (maySetFastExnWith boxCtx currentMod realVal)
                  && Map.member "Data_Maybe_Just" aritiesMap
                  && Map.member "Data_Maybe_Nothing" aritiesMap
                then resolveUnboxedMaybeEff currentMod reuseContext.intSTArrVars reuseContext.unboxedVars reuseContext.targetUnboxedRet varUsesTagOrField name realVal effBody
                else Nothing
              valTy = inferTypeExpr currentMod aritiesMap globalClassFields effBound val
              rawBoundTy = case mbScalarReadVar of
                Just sr -> sr.scalarTy
                Nothing -> effectResultType valTy
              tailEffVal = goTail
                where
                goTail e = case stripCodegenWrappers e of
                  NeutralExpr (EffectBind _ _ _ b) -> goTail b
                  NeutralExpr (Let _ _ _ b) -> goTail b
                  other -> other
              polyEffPayloadTy = case tailEffVal realVal of
                NeutralExpr (App fn args)
                  | [ arg ] <- NonEmptyArray.toArray args
                  , Just fnName <- directCallName currentMod fn
                  , Just (ForAll tvs (Func [ TypeVar tv ] (ADT _ [ "Effect", "Effect" ] [ TypeVar tvRet ]))) <- Map.lookup fnName aritiesMap
                  , tv == tvRet && Array.elem tv tvs ->
                      let argTy = inferTypeExpr currentMod aritiesMap globalClassFields effBound arg
                      in case unwrapType argTy of
                        Any -> localVarName arg >>= flip Map.lookup reuseContext.knownValPayloadTys
                        TypeVar _ -> localVarName arg >>= flip Map.lookup reuseContext.knownValPayloadTys
                        _ -> Just argTy
                _ -> Nothing
              boundTy = case unwrapType rawBoundTy, polyEffPayloadTy of
                Any, Just pTy -> case unwrapType pTy of
                  Int -> pTy
                  Number -> pTy
                  Boolean -> pTy
                  Char -> pTy
                  Record (Row _ Nothing) -> pTy
                  _ -> rawBoundTy
                TypeVar _, Just pTy -> case unwrapType pTy of
                  Int -> pTy
                  Number -> pTy
                  Boolean -> pTy
                  Char -> pTy
                  Record (Row _ Nothing) -> pTy
                  _ -> rawBoundTy
                _, _ -> rawBoundTy
              mbUnboxedSTRecEff =
                if Set.member name bodyVars
                  && isNothing mbScalarReadVar
                  && isNothing mbUnboxedMaybeEff
                  && not (maySetFastExnWith boxCtx currentMod realVal)
                then case matchActiveSTWorkerCall currentMod boxCtx realVal of
                  Just (STRetRecord fs) -> Just (UnboxedRecord fs)
                  _ -> Nothing
                else Nothing
              mbUnboxedScalarEff =
                if Set.member name bodyVars
                  && isNothing mbScalarReadVar
                  && isNothing mbUnboxedMaybeEff
                  && isNothing mbUnboxedSTRecEff
                  && not (maySetFastExnWith boxCtx currentMod realVal)
                then case inferEffectScalarLeafTyWith valueEnums currentMod boxCtx aritiesMap globalClassFields effBound realVal of
                  Just sTy -> case unwrapType boundTy of
                    Any -> Just sTy
                    TypeVar _ -> Just sTy
                    t | t == sTy -> Just sTy
                    _ -> Nothing
                  _ -> Nothing
                else Nothing
              newBound = Map.insert name boundTy effBound
              newMbLoop = case mbLoop of
                Just l | l.name == name -> Nothing
                _ -> mbLoop
              bodyContinues = continuesLoop currentMod newMbLoop effBody
              bodyExecutesInline = inEffectBlock && (bodyContinues || executesInEffectBlockWith reuseContext currentMod effBody)
              bodyReuse0 = shadowReuseVars [ name ] reuseContext
              bodyReuse1 = bodyReuse0 { sliceBce = reuseContext.sliceBce >>= updateSliceBceForEffectBind currentMod name realVal }
              bodyReuse = case polyEffPayloadTy of
                Just pTy -> bodyReuse1 { knownValPayloadTys = Map.insert name pTy bodyReuse1.knownValPayloadTys }
                Nothing -> bodyReuse1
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
                    "    (" <> valCode <> ").drop_fast();\n" <>
                    "    if purust_core::fast_exn::has_pending() {\n" <>
                    "        " <> fastExnDummy <> "\n" <>
                    "    } else {\n" <>
                    "        " <> bodyCode <> "\n" <>
                    "    }\n" <>
                    "}"
                else
                  let mbDirectRecEff = do
                        guard (Set.member name bodyVars && isNothing mbScalarReadVar)
                        rec <- closedRecordStruct reuseContext.typedRecordLayouts renames reuseContext.knownRecordShapes boundTy
                        guard (rec.structName /= "Record_a")
                        guard (codegenExprTypeWithValueEnums valueEnums currentMod false boundTy == "crate::UnknownType")
                        guard (onlyBorrowedRefPropUsesInEff inEffectBlock name effBody && allDirectRecPropsValid name rec.fieldSet effBody)
                        guard (not (hasLitRecordMentioning name effBody))
                        guard (countDirectPropReads name effBody >= 2)
                        pure rec
                  in case mbDirectRecEff of
                    Just rec ->
                      let ptrVar = "__purust_dr_" <> name
                          valVar = "__purust_dr_val_" <> name
                          slowVar = "__purust_dr_slow_" <> name
                          drReuse = bodyReuse { directRecPtrVars = Map.insert name { structName: rec.structName, fieldSet: rec.fieldSet, ptrVar, isMut: false, stSlot: Nothing } bodyReuse.directRecPtrVars }
                          drRawBody = emitExpr renames valueEnums currentMod allZeroArity drReuse newMbLoop aritiesMap globalClassFields newBound alive inEffectBlock effBody
                          drBodyCode = if bodyExecutesInline || isEffectNode effBody || isJust reuseContext.targetUnboxedEffScalar || isJust reuseContext.targetUnboxedRet then drRawBody else evalEffectCode drRawBody
                          valExpr = boxUnbox renames valueEnums globalClassFields currentMod boundTy Any valCode
                      in "{\n" <>
                         "    let " <> valVar <> " = " <> valExpr <> ";\n" <>
                         "    let mut " <> slowVar <> ": std::option::Option<Box<" <> rec.structName <> ">> = std::option::Option::None;\n" <>
                         "    let " <> ptrVar <> ": &" <> rec.structName <> " = if let std::option::Option::Some(__r) = purust_core::" <> rec.structName <> "::borrow_from_value(&" <> valVar <> ") {\n" <>
                         "        __r\n" <>
                         "    } else {\n" <>
                         "        " <> slowVar <> " = std::option::Option::Some(" <> valVar <> ".clone().__purust_materialize_" <> rec.structName <> "()); " <> slowVar <> ".as_deref().unwrap()\n" <>
                         "    };\n" <>
                         "    " <> drBodyCode <> "\n" <>
                         "}"
                    Nothing ->
                      "{\n" <>
                      -- A binder the continuation discards must not be converted to its declared
                      -- type: the annotation can be an effect-shape approximation (a `Unit` where
                      -- the run yields a `Step`), and `unwrap_unit` would panic inside the fiber
                      -- (silently swallowed, stalling the runtime). Drop the raw value instead.
                      (if Set.member name bodyVars then
                         case mbScalarReadVar of
                           Just sr -> "    let mut " <> name <> ": " <> codegenExprTypeWithValueEnums valueEnums currentMod true sr.scalarTy <> " = " <> sr.valVar <> ";\n"
                           Nothing -> "    let mut " <> name <> " = " <> boxUnbox renames valueEnums globalClassFields currentMod boundTy Any valCode <> ";\n"
                       else
                         case emitDiscardedIntCellEffect emitExpr renames valueEnums currentMod allZeroArity reuseContext aritiesMap globalClassFields effBound aliveForVal realVal of
                           Just stmt -> "    " <> stmt <> ";\n"
                           Nothing ->
                             case inferEffectScalarLeafTyWith valueEnums currentMod boxCtx aritiesMap globalClassFields effBound realVal of
                               Just sTy ->
                                 let sValCode = emitExpr renames valueEnums currentMod allZeroArity (boxCtx { targetUnboxedEffScalar = Just sTy }) Nothing aritiesMap globalClassFields effBound aliveForVal true realVal
                                 in "    let _ = " <> sValCode <> ";\n"
                               Nothing -> "    (" <> valCode <> ").drop_fast();\n") <>
                      "    " <> bodyCode <> "\n" <>
                      "}"
