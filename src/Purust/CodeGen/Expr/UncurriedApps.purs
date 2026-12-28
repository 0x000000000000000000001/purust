-- | Uncurried and uncurried-effect application arms for expression emission.
module Purust.CodeGen.Expr.UncurriedApps
  ( emitUncurriedAppArm
  , emitUncurriedEffectAppArm
  ) where

import Prelude
import PureScript.Backend.Optimizer.Syntax (BackendSyntax(..))
import PureScript.Backend.Optimizer.Syntax as Syn
import PureScript.Backend.Optimizer.Semantics (NeutralExpr(..))
import PureScript.Backend.Optimizer.CoreFn (ExprType(..), Literal(..))
import Data.String as String
import Data.String.CodeUnits as SCU
import Data.Array as Array
import Data.Tuple (Tuple(..))
import Data.Set as Set
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe, isJust)
import Purust.CodeGen.Types (ArrayIntrinsic(..), ArrayMonadKind(..), ExprCtx, STArrElemKind(..), UnboxedRetKind(..))
import Purust.CodeGen.ReuseContextOps (borrowValueLocalExpr, isDirectValueLocal)
import Purust.CodeGen.TypeRepr (arrayIntrinsicCallWithArities, boxUnbox, boxUnboxedRet, codegenExprTypeWithValueEnums, directCallName, freeVariables, localVarName, stArrBoxElem, stArrElemRustType, stArrElemType, stArrGetOpt, stArrStoreVal, stripCodegenWrappers)
import Purust.CodeGen.Ir.Core (boxedTyForUnboxed, extractPeekImplCall, extractPopImplCall, inferTypeExpr, unboxRet)
import Purust.CodeGen.Ir.Analysis (activeInt32Vars, argLoopContext, directUncurriedEffectCall, matchFusedOptCall)
import Purust.CodeGen.Loop.Analysis (convertUnboxedRet)
import Purust.CodeGen.Expr.PrimEmit (emitBoxedFusedOptCall, emitForeignObjectIntrinsicCall, emitRecordIntrinsicCall, emitStringIntrinsicCall, emitUnboxedFusedOptCall)
import Purust.CodeGen.Map.Emit (emitMapIntrinsicCall, emitMapIntrinsicUnboxed)
import Purust.CodeGen.Array.AutoGpuFusion (emitNativeStructArrayCall)
import Purust.CodeGen.Array.Emit (emitArrayIntrinsic)
import Purust.CodeGen.Effect.Emit (emitSTArrPartialPeekExpr, emitSTArrPartialPokeExpr, emitSTArrPokeExpr, tryEmitSTWorkerCall)
import Purust.CodeGen.Effect.RefBorrowEmit (emitBorrowLastDirectCall, emitSTArrayPeekCall, stArrayPeekTypedSuffix)
import Purust.CodeGen.Expr.AppBorrowArgs (emitBorrowedAdtArgWith, emitBorrowedRefValArg, emitDirectRecArg)
import Purust.CodeGen.Expr.AppEmit (genApp)
import Purust.Opt.STStringBuilder (tryEmitSTStringBuilderPushExpr)

emitUncurriedAppArm :: ExprCtx -> NeutralExpr -> Array NeutralExpr -> String
emitUncurriedAppArm { emitExpr, renames, valueEnums, currentMod, allZeroArity, reuseContext, boxCtx, mbLoop, aritiesMap, globalClassFields, bound, alive, inEffectBlock } fn args =
    let isSpecialTypedInner (NeutralExpr e) = case e of
          Abs _ _ -> true
          UncurriedAbs _ _ -> true
          UncurriedEffectAbs _ _ -> true
          Lit (LitRecord _) -> true
          Let _ _ _ _ -> true
          LetRec _ _ _ -> true
          PrimUndefined -> true
          Typed _ inner -> isSpecialTypedInner inner
          Syn.TypeApp inner _ -> isSpecialTypedInner inner
          _ -> false
        stripRedundantAnyTyped expectedTy expr =
          if codegenExprTypeWithValueEnums valueEnums currentMod false expectedTy /= "crate::UnknownType" then expr
          else case expr of
            NeutralExpr (Typed _ _) ->
              let inner = stripCodegenWrappers expr
                  innerRustTy = codegenExprTypeWithValueEnums valueEnums currentMod false (inferTypeExpr currentMod aritiesMap globalClassFields bound inner)
              in if not (isSpecialTypedInner inner) && innerRustTy == "crate::UnknownType" then inner else expr
            _ -> expr
        appTy = inferTypeExpr currentMod aritiesMap globalClassFields bound (NeutralExpr (UncurriedApp fn args))
        wrapUa code = case reuseContext.targetUnboxedRet of
          Just uk -> unboxRet renames valueEnums globalClassFields currentMod uk (boxUnbox renames valueEnums globalClassFields currentMod (boxedTyForUnboxed uk) appTy code)
          Nothing -> code
        uaArrSpecMb = arrayIntrinsicCallWithArities aritiesMap currentMod inEffectBlock fn args
        uaArrDirectUnboxed = case uaArrSpecMb, reuseContext.targetUnboxedRet of
          Just (TraverseArray { kind: ArrayMonadMaybe }), Just (UnboxedMaybe Any) -> true
          Just (TraverseArray { kind: ArrayMonadEither }), Just (UnboxedEither Any Any) -> true
          Just (SnocArray { arr }), Just UnboxedStrArray
            | isJust (localVarName arr >>= \nm -> Map.lookup nm reuseContext.snocStrParams) -> true
          _, _ -> false
        uaArrReuse =
          if uaArrDirectUnboxed then boxCtx { targetArrayPush = reuseContext.targetArrayPush, targetUnboxedRet = reuseContext.targetUnboxedRet }
          else boxCtx { targetArrayPush = reuseContext.targetArrayPush }
        mbArrCode = case map (\arrSpec -> emitArrayIntrinsic emitExpr renames valueEnums currentMod allZeroArity uaArrReuse mbLoop aritiesMap globalClassFields bound alive appTy arrSpec) uaArrSpecMb of
          Just c -> Just c
          Nothing -> if reuseContext.devMode then Nothing else emitNativeStructArrayCall emitExpr renames valueEnums currentMod allZeroArity boxCtx mbLoop aritiesMap globalClassFields bound alive appTy fn args
        mbRecCode = emitRecordIntrinsicCall emitExpr renames valueEnums currentMod allZeroArity boxCtx mbLoop aritiesMap globalClassFields bound alive appTy fn args
        mbFoCode = emitForeignObjectIntrinsicCall emitExpr renames valueEnums currentMod allZeroArity boxCtx mbLoop aritiesMap globalClassFields bound alive appTy fn args
        mbStrCode = if reuseContext.devMode then Nothing else emitStringIntrinsicCall emitExpr renames valueEnums currentMod allZeroArity (if reuseContext.targetCowStr then boxCtx { targetCowStr = true } else boxCtx) mbLoop aritiesMap globalClassFields bound alive appTy fn args
        mbOptCode = case matchFusedOptCall currentMod (NeutralExpr (UncurriedApp fn args)) of
          Just optCall | Map.member "Data_Maybe_Just" aritiesMap ->
            case reuseContext.targetUnboxedRet >>= \uk -> emitUnboxedFusedOptCall emitExpr renames valueEnums currentMod allZeroArity boxCtx mbLoop aritiesMap globalClassFields bound alive uk optCall of
              Just unboxedOpt -> Just { code: unboxedOpt, alreadyUnboxed: true }
              Nothing -> Just { code: emitBoxedFusedOptCall emitExpr renames valueEnums currentMod allZeroArity boxCtx mbLoop aritiesMap globalClassFields bound alive appTy optCall, alreadyUnboxed: false }
          _ -> Nothing
        isUaSelfTco = case mbLoop of
          Just { name: ln, params: lp, tco: true } ->
            Array.length args == Array.length lp && localVarName fn == Just ln
          _ -> false
        mbLocalDirectUa =
          if isUaSelfTco then Nothing
          else do
            lNm <- localVarName fn
            lInfo <- Map.lookup lNm reuseContext.localDirectFns
            if Array.length args /= Array.length lInfo.paramTypes then Nothing
            else
              let argsFree = map freeVariables args
                  capCodes = map (\c ->
                    if Set.member c lInfo.intSliceCaps then fromMaybe c (Map.lookup c reuseContext.intArraySliceVars)
                    else if Set.member c lInfo.numSliceCaps then fromMaybe c (Map.lookup c reuseContext.numArraySliceVars)
                    else if Set.member c lInfo.f32SliceCaps then fromMaybe c (Map.lookup c reuseContext.f32ArraySliceVars)
                    else if Set.member c lInfo.boxedSliceCaps then fromMaybe c (Map.lookup c reuseContext.boxedArraySliceVars)
                    else if Set.member c lInfo.borrowedRefCaps then
                      if Set.member c reuseContext.borrowedRefValVars then c else "&" <> c
                    else if Set.member c lInfo.borrowedRcCaps then
                      if Set.member c reuseContext.borrowedRcAdtVars then c else "&" <> c
                    else if Set.member c lInfo.borrowedFuncCaps then
                      if Set.member c reuseContext.borrowedFuncVars then c else "&" <> c
                    else if Set.member c (activeInt32Vars reuseContext mbLoop) then "(" <> c <> " as i64)"
                    else if Set.member c lInfo.borrowedStrCaps then
                      if Set.member c reuseContext.borrowedStrVars then c else c <> ".as_str()"
                    else if Set.member c reuseContext.borrowedStrVars then c
                    else if Set.member c reuseContext.borrowedRefValVars || Set.member c reuseContext.borrowedFuncVars || Set.member c reuseContext.borrowedPursStrVars then "(*" <> c <> ").clone()"
                    else if Set.member c reuseContext.borrowedRcAdtVars then "std::rc::Rc::clone(" <> c <> ")"
                    else c <> ".clone()"
                  ) lInfo.captures
                  mbStCall =
                    if lInfo.isEffect && inEffectBlock then
                      Map.lookup lNm reuseContext.stWorkerSpecs >>= \stSpec ->
                        let stCapCodes = map (\c ->
                              if Set.member c lInfo.intSliceCaps then fromMaybe c (Map.lookup c reuseContext.intArraySliceVars)
                              else if Set.member c lInfo.numSliceCaps then fromMaybe c (Map.lookup c reuseContext.numArraySliceVars)
                              else if Set.member c lInfo.f32SliceCaps then fromMaybe c (Map.lookup c reuseContext.f32ArraySliceVars)
                              else if Set.member c lInfo.boxedSliceCaps then fromMaybe c (Map.lookup c reuseContext.boxedArraySliceVars)
                              else if Set.member c stSpec.borrowedRefCaps then
                                if Set.member c reuseContext.borrowedRefValVars then c else "&" <> c
                              else if Set.member c (activeInt32Vars reuseContext mbLoop) then "(" <> c <> " as i64)"
                              else if Set.member c lInfo.borrowedStrCaps then
                                if Set.member c reuseContext.borrowedStrVars then c else c <> ".as_str()"
                              else if Set.member c reuseContext.borrowedStrVars then c
                              else if Set.member c reuseContext.borrowedRefValVars || Set.member c reuseContext.borrowedFuncVars || Set.member c reuseContext.borrowedPursStrVars then "(*" <> c <> ").clone()"
                              else if Set.member c reuseContext.borrowedRcAdtVars then "std::rc::Rc::clone(" <> c <> ")"
                              else c <> ".clone()"
                            ) lInfo.captures
                        in tryEmitSTWorkerCall emitExpr renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound alive stSpec stCapCodes lInfo.paramTypes args
                    else Nothing
              in case mbStCall of
                Just stRes -> Just stRes
                Nothing ->
                  let lInfoCaps = Set.fromFoldable lInfo.captures
                      lBorrowEnv = { emitExpr, renames, valueEnums, modNameStr: currentMod, allZeroArity, reuseContext, argBaseCtx: boxCtx, mbLoop, aritiesMap, globalClassFields, bound, alive: Set.union alive lInfoCaps, calleeDefArgs: lInfo.paramTypes, argsArray: args, argsFree, isTco: false }
                      argParts = Array.mapWithIndex (\i rawArg ->
                        let subsequent = Array.drop (i + 1) argsFree
                            aliveForArg = Set.union (Set.union alive lInfoCaps) (Array.foldl Set.union Set.empty subsequent)
                        in case Map.lookup i lInfo.directRecParams of
                          Just rp -> emitDirectRecArg lBorrowEnv i rp.structName rawArg aliveForArg
                          Nothing -> case Map.lookup i lInfo.borrowedRcParams of
                            Just rcRepr ->
                              { preamble: "", expr: emitBorrowedAdtArgWith lBorrowEnv true { paramIdx: i, adtRepr: rcRepr, innerAdt: SCU.dropRight 1 (SCU.drop 12 rcRepr), rcBorrow: true } rawArg aliveForArg }
                            Nothing ->
                              if Set.member i lInfo.borrowedRefParams then
                                { preamble: "", expr: emitBorrowedRefValArg lBorrowEnv rawArg aliveForArg }
                              else
                                let expectedArgTy = fromMaybe Any (Array.index lInfo.paramTypes i)
                                    arg = stripRedundantAnyTyped expectedArgTy rawArg
                                    argCode = emitExpr renames valueEnums currentMod allZeroArity boxCtx (argLoopContext mbLoop) aritiesMap globalClassFields bound aliveForArg false arg
                                    argTy = inferTypeExpr currentMod aritiesMap globalClassFields bound arg
                                in { preamble: "", expr: boxUnbox renames valueEnums globalClassFields currentMod expectedArgTy argTy argCode }
                      ) args
                      argPreambles = String.joinWith "" (map _.preamble argParts)
                      argCodes = map _.expr argParts
                      directCallRaw = lInfo.fnName <> "(" <> String.joinWith ", " (capCodes <> argCodes) <> ")"
                      directCall = if argPreambles == "" then directCallRaw else "{ " <> argPreambles <> directCallRaw <> " }"
                  in if not lInfo.isEffect then
                       case lInfo.unboxedRet, reuseContext.targetUnboxedRet of
                         Just lk, Just tk ->
                           Just { code: convertUnboxedRet reuseContext.typedRecordLayouts renames valueEnums globalClassFields currentMod lk tk directCall, alreadyUnboxed: true }
                         Just lk, Nothing ->
                           Just { code: boxUnbox renames valueEnums globalClassFields currentMod appTy lInfo.retType (boxUnboxedRet reuseContext.typedRecordLayouts renames valueEnums globalClassFields currentMod lk directCall), alreadyUnboxed: false }
                         Nothing, _ ->
                           Just { code: boxUnbox renames valueEnums globalClassFields currentMod appTy lInfo.retType directCall, alreadyUnboxed: false }
                     else if inEffectBlock then
                       Just { code: directCall, alreadyUnboxed: false }
                     else
                       let capBinds = Array.mapWithIndex (\i c ->
                             "let mut __ldf_c_" <> show i <> " = " <>
                             (if Set.member c (activeInt32Vars reuseContext mbLoop) then "(" <> c <> " as i64)"
                              else if Set.member c reuseContext.borrowedStrVars then "purust_core::PursString::from_str_slice(" <> c <> ")"
                              else if Set.member c reuseContext.borrowedRefValVars || Set.member c reuseContext.borrowedFuncVars || Set.member c reuseContext.borrowedPursStrVars then "(*" <> c <> ").clone()"
                              else if Set.member c reuseContext.borrowedRcAdtVars then "std::rc::Rc::clone(" <> c <> ")"
                              else c <> ".clone()") <> ";") lInfo.captures
                           argBinds = Array.mapWithIndex (\i a -> "let mut __ldf_a_" <> show i <> " = " <> a <> ";") argCodes
                           thunkCallArgs =
                             Array.mapWithIndex (\i c ->
                               if Set.member c lInfo.borrowedStrCaps then "__ldf_c_" <> show i <> ".as_str()"
                               else if Set.member c lInfo.borrowedRefCaps || Set.member c lInfo.borrowedRcCaps || Set.member c lInfo.borrowedFuncCaps then "&__ldf_c_" <> show i
                               else "__ldf_c_" <> show i <> ".clone()"
                             ) lInfo.captures
                               <> Array.mapWithIndex (\i _ -> "__ldf_a_" <> show i <> ".clone()") argCodes
                       in Just { code: "{\n    " <> String.joinWith "\n    " (capBinds <> argBinds) <>
                                "\n    purust_core::Value::Func1(purust_core::Func1::Shared(std::rc::Rc::new(move |mut _u: crate::UnknownType| -> crate::UnknownType {\n        _u.drop_fast();\n        " <>
                                lInfo.fnName <> "(" <> String.joinWith ", " thunkCallArgs <> ")\n    })))\n}", alreadyUnboxed: false }
        mbMapUnboxed =
          if reuseContext.devMode || isJust reuseContext.targetArrayPush then Nothing
          else reuseContext.targetUnboxedRet >>= \uk ->
            emitMapIntrinsicUnboxed emitExpr uk renames valueEnums currentMod allZeroArity boxCtx mbLoop aritiesMap globalClassFields bound alive appTy fn args
    in case mbLocalDirectUa, mbMapUnboxed, (if isJust reuseContext.targetArrayPush then Nothing else emitMapIntrinsicCall emitExpr renames valueEnums currentMod allZeroArity boxCtx mbLoop aritiesMap globalClassFields bound alive appTy fn args), mbArrCode, mbFoCode, mbRecCode, mbStrCode, mbOptCode, directCallName currentMod fn of
      Just ldRes, _, _, _, _, _, _, _, _ -> if ldRes.alreadyUnboxed then ldRes.code else wrapUa ldRes.code
      Nothing, Just mapUCode, _, _, _, _, _, _, _ -> mapUCode
      Nothing, Nothing, Just mapCode, _, _, _, _, _, _ -> wrapUa mapCode
      Nothing, Nothing, Nothing, Just arrCode, _, _, _, _, _ -> if uaArrDirectUnboxed then arrCode else wrapUa arrCode
      Nothing, Nothing, Nothing, Nothing, Just foCode, _, _, _, _ -> wrapUa foCode
      Nothing, Nothing, Nothing, Nothing, Nothing, Just recCode, _, _, _ -> wrapUa recCode
      Nothing, Nothing, Nothing, Nothing, Nothing, Nothing, Just strCode, _, _ -> wrapUa strCode
      Nothing, Nothing, Nothing, Nothing, Nothing, Nothing, Nothing, Just optRes, _ -> if optRes.alreadyUnboxed then optRes.code else wrapUa optRes.code
      Nothing, Nothing, Nothing, Nothing, Nothing, Nothing, Nothing, Nothing, Just fullName
        | Just sig <- Map.lookup fullName reuseContext.uncurriedFns
        , Array.length args == Array.length sig.argTypes ->
            let argsFree = map freeVariables args
                argCodes = Array.mapWithIndex (\i rawArg ->
                  let subsequent = Array.drop (i + 1) argsFree
                      aliveForArg = Set.union alive (Array.foldl Set.union Set.empty subsequent)
                      expectedArgTy = fromMaybe Any (Array.index sig.argTypes i)
                      arg = stripRedundantAnyTyped expectedArgTy rawArg
                      argCode = emitExpr renames valueEnums currentMod allZeroArity boxCtx (argLoopContext mbLoop) aritiesMap globalClassFields bound aliveForArg false arg
                      argTy = inferTypeExpr currentMod aritiesMap globalClassFields bound arg
                  in boxUnbox renames valueEnums globalClassFields currentMod expectedArgTy argTy argCode
                ) args
                callCode = fullName <> "__purust_fn(" <> String.joinWith ", " argCodes <> ")"
            in wrapUa (boxUnbox renames valueEnums globalClassFields currentMod appTy sig.retType callCode)
      Nothing, Nothing, Nothing, Nothing, Nothing, Nothing, Nothing, Nothing, _ ->
        case localVarName fn >>= \nm -> map (Tuple nm) (Map.lookup nm reuseContext.unwrappedUncurriedVars) of
          Just (Tuple fnNm ufn) | Array.length args == Array.length ufn.argTypes ->
            let n = Array.length args
                argsFree = map freeVariables args
                argInfos = Array.mapWithIndex (\i rawArg ->
                  let subsequent = Array.drop (i + 1) argsFree
                      aliveForArg = Set.union alive (Array.foldl Set.union Set.empty subsequent)
                      expectedArgTy = fromMaybe Any (Array.index ufn.argTypes i)
                      arg = stripRedundantAnyTyped expectedArgTy rawArg
                      argCode = emitExpr renames valueEnums currentMod allZeroArity boxCtx (argLoopContext mbLoop) aritiesMap globalClassFields bound aliveForArg false arg
                      argTy = inferTypeExpr currentMod aritiesMap globalClassFields bound arg
                  in { idx: i, argCode, argTy, expectedArgTy }
                ) args
                argBinds = map (\a -> "let __ua_raw_" <> show a.idx <> " = " <> a.argCode <> "; ") argInfos
                fastArgs = String.joinWith ", " (map (\a -> boxUnbox renames valueEnums globalClassFields currentMod a.expectedArgTy a.argTy ("__ua_raw_" <> show a.idx)) argInfos)
                slowArgs = String.joinWith ", " (map (\a -> boxUnbox renames valueEnums globalClassFields currentMod Any a.argTy ("__ua_raw_" <> show a.idx)) argInfos)
                slowCall = boxUnbox renames valueEnums globalClassFields currentMod ufn.retType Any ("(" <> fnNm <> ").call_func" <> show n <> "(" <> slowArgs <> ")")
                callCode = "{ " <> String.joinWith "" argBinds <> "if let std::option::Option::Some(ref __ufn) = " <> ufn.varName <> " { __ufn.invoke(" <> fastArgs <> ") } else { " <> slowCall <> " } }"
            in wrapUa (boxUnbox renames valueEnums globalClassFields currentMod appTy ufn.retType callCode)
          _ -> genApp emitExpr true renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound alive appTy fn args

emitUncurriedEffectAppArm :: ExprCtx -> NeutralExpr -> Array NeutralExpr -> String
emitUncurriedEffectAppArm { emitExpr, renames, valueEnums, currentMod, allZeroArity, reuseContext, boxCtx, mbLoop, aritiesMap, globalClassFields, bound, alive } fn args =
        let appTy = inferTypeExpr currentMod aritiesMap globalClassFields bound (NeutralExpr (UncurriedEffectApp fn args))
            partialPeekCode = case directCallName currentMod fn, args of
              Just "Data_Array_ST_Partial_peekImpl", [ idxE, arrE ]
                | Just nm <- localVarName arrE
                , Just stInfo <- Map.lookup nm reuseContext.intSTArrVars ->
                    let targetTy = fromMaybe Any reuseContext.targetUnboxedEffScalar
                        raw = emitSTArrPartialPeekExpr emitExpr renames valueEnums currentMod allZeroArity boxCtx aritiesMap globalClassFields bound alive targetTy stInfo nm idxE
                    in Just $ case reuseContext.targetUnboxedEffScalar, reuseContext.targetUnboxedRet of
                      Just _, _ -> raw
                      Nothing, Just uk -> unboxRet renames valueEnums globalClassFields currentMod uk (boxUnbox renames valueEnums globalClassFields currentMod (boxedTyForUnboxed uk) Any raw)
                      Nothing, Nothing -> boxUnbox renames valueEnums globalClassFields currentMod appTy Any raw
              _, _ -> Nothing
            intSTArrCode = case directCallName currentMod fn, args of
              Just "Data_Array_ST_pokeImpl", [ idxE, valE, arrE ]
                | Just nm <- localVarName arrE
                , Just stInfo <- Map.lookup nm reuseContext.intSTArrVars
                , not stInfo.readOnly ->
                    Just (emitSTArrPokeExpr emitExpr renames valueEnums currentMod allZeroArity boxCtx aritiesMap globalClassFields bound alive true stInfo nm idxE valE)
              Just "Data_Array_ST_Partial_pokeImpl", [ idxE, valE, arrE ]
                | Just nm <- localVarName arrE
                , Just stInfo <- Map.lookup nm reuseContext.intSTArrVars
                , not stInfo.readOnly ->
                    Just (emitSTArrPartialPokeExpr emitExpr renames valueEnums currentMod allZeroArity boxCtx aritiesMap globalClassFields bound alive true stInfo nm idxE valE)
              Just "Data_Array_ST_pushImpl", [ valE, arrE ]
                | Just sbPush <- tryEmitSTStringBuilderPushExpr emitExpr renames valueEnums currentMod allZeroArity reuseContext aritiesMap globalClassFields bound alive true valE arrE ->
                    Just sbPush
              Just "Data_Array_ST_pushImpl", [ valE, arrE ]
                | Just nm <- localVarName arrE
                , Just stInfo <- Map.lookup nm reuseContext.intSTArrVars
                , not stInfo.readOnly ->
                    let valRaw = emitExpr renames valueEnums currentMod allZeroArity boxCtx Nothing aritiesMap globalClassFields bound alive false valE
                        valConv = boxUnbox renames valueEnums globalClassFields currentMod (stArrElemType stInfo.elemKind) (inferTypeExpr currentMod aritiesMap globalClassFields bound valE) valRaw
                    in Just $ case stInfo.elemKind of
                      STArrByteGuard -> "crate::mk_int(" <> stInfo.vecVar <> ".push(" <> valConv <> ") as i64)"
                      _ -> "{ let __st_v: " <> stArrElemRustType stInfo.elemKind <> " = " <> stArrStoreVal stInfo.elemKind valConv <> "; " <> stInfo.vecVar <> ".push(__st_v); crate::mk_int(" <> stInfo.vecVar <> ".len() as i64) }"
              Just "Data_Array_ST_lengthImpl", [ arrE ]
                | Just nm <- localVarName arrE
                , Just stInfo <- Map.lookup nm reuseContext.intSTArrVars ->
                    Just ("crate::mk_int(" <> stInfo.vecVar <> ".len() as i64)")
              Just fnNm, [ arrE ]
                | (fnNm == "Data_Array_ST_unsafeFreezeImpl" || fnNm == "Data_Array_ST_freezeImpl")
                , Just nm <- localVarName arrE
                , Just stInfo <- Map.lookup nm reuseContext.intSTArrVars ->
                    let hasLiveBorrow = Array.any (\(Tuple fzNm fzInfo) -> fzInfo.vecVar == stInfo.vecVar && Set.member fzNm alive) (Map.toUnfoldable reuseContext.borrowedFrozenSTArrs :: Array _)
                        canMove = not stInfo.readOnly && not (Set.member nm alive) && not hasLiveBorrow
                        vecExpr = if canMove then "std::mem::take(&mut *" <> stInfo.vecVar <> ")" else stInfo.vecVar <> ".clone()"
                    in Just $ case stInfo.elemKind of
                      STArrInt -> if canMove then "purust_core::st_freeze_int32_vec(&mut *" <> stInfo.vecVar <> ")" else "purust_core::st_freeze_int32_slice(" <> stInfo.vecVar <> ".as_slice())"
                      STArrByte -> "purust_core::mk_byte_array(" <> vecExpr <> ")"
                      STArrByteGuard -> "unreachable!()"
                      STArrNumber -> "crate::mk_number_array(" <> vecExpr <> ")"
                      STArrBool -> "crate::mk_array(" <> stInfo.vecVar <> ".iter().map(|&__b| crate::mk_bool(__b)).collect())"
                      STArrAdt _ _ _ ->
                        if canMove then "crate::mk_array(std::mem::take(&mut *" <> stInfo.vecVar <> ").into_iter().map(purust_core::Value::box_shared).collect())"
                        else "crate::mk_array(" <> stInfo.vecVar <> ".iter().map(|__x| purust_core::Value::box_shared(__x.clone())).collect())"
                      STArrBoxed -> "crate::mk_array(" <> vecExpr <> ")"
              _, _ -> Nothing
            directOptSTCode =
              let arrStPrefix = if currentMod == "Data_Array_ST" then "crate::" else "Purs_Data_Array_ST::"
                  maybePrefix = if currentMod == "Data_Maybe" then "crate::" else "Purs_Data_Maybe::"
                  hasMaybe = Map.member "Data_Maybe_Just" aritiesMap && Map.member "Data_Maybe_Nothing" aritiesMap
                  emitArrRef arrE arrAlive = case localVarName arrE of
                    Just arrVar | isDirectValueLocal reuseContext arrVar -> borrowValueLocalExpr reuseContext arrVar
                    _ ->
                      let raw = emitExpr renames valueEnums currentMod allZeroArity boxCtx Nothing aritiesMap globalClassFields bound arrAlive false arrE
                          ty = inferTypeExpr currentMod aritiesMap globalClassFields bound arrE
                      in "&(" <> boxUnbox renames valueEnums globalClassFields currentMod Any ty raw <> ")"
                  wrapOptResult optExpr elemKind = case reuseContext.targetUnboxedRet of
                    Just uk ->
                      convertUnboxedRet reuseContext.typedRecordLayouts renames valueEnums globalClassFields currentMod (UnboxedMaybe (stArrElemType elemKind)) uk optExpr
                    Nothing ->
                      let valArm = stArrBoxElem elemKind "__v"
                          mbBoxed = "{ match " <> optExpr <> " { std::option::Option::Some(__v) => purust_core::Value::box_shared(std::rc::Rc::new(" <> maybePrefix <> "Maybe::Just(" <> valArm <> "))), std::option::Option::None => purust_core::Value::box_shared(" <> maybePrefix <> "Maybe::__purust_ctor_Nothing()) } }"
                      in boxUnbox renames valueEnums globalClassFields currentMod appTy Any mbBoxed
              in if not hasMaybe then Nothing
                 else case extractPeekImplCall currentMod (NeutralExpr (UncurriedEffectApp fn args)) of
                   Just pc ->
                     let idxAlive = Set.union alive (freeVariables pc.arr)
                         idxRaw = emitExpr renames valueEnums currentMod allZeroArity boxCtx Nothing aritiesMap globalClassFields bound idxAlive false pc.idx
                         idxInt = boxUnbox renames valueEnums globalClassFields currentMod Int (inferTypeExpr currentMod aritiesMap globalClassFields bound pc.idx) idxRaw
                     in case localVarName pc.arr >>= \nm -> Map.lookup nm reuseContext.intSTArrVars of
                       Just stInfo | stInfo.elemKind == STArrBoxed && reuseContext.targetUnboxedRet == Just UnboxedMaybeRef ->
                         Just ("usize::try_from(" <> idxInt <> ").ok().and_then(|__i| " <> stInfo.vecVar <> ".get(__i))")
                       Just stInfo | STArrAdt _ _ inner <- stInfo.elemKind, reuseContext.targetUnboxedRet == Just (UnboxedMaybeAdtRef inner) ->
                         Just ("usize::try_from(" <> idxInt <> ").ok().and_then(|__i| " <> stInfo.vecVar <> ".get(__i).map(|__r| __r.as_ref()))")
                       Just stInfo ->
                         Just (wrapOptResult (stArrGetOpt stInfo idxInt) stInfo.elemKind)
                       Nothing -> case reuseContext.targetUnboxedRet of
                         Just uk@(UnboxedMaybe targetT) | Just tp <- stArrayPeekTypedSuffix targetT ->
                           let peekCode = emitSTArrayPeekCall renames valueEnums currentMod reuseContext aritiesMap globalClassFields bound (Just tp.suffix) arrStPrefix idxInt pc.arr (\_ -> emitArrRef pc.arr alive)
                           in Just (convertUnboxedRet reuseContext.typedRecordLayouts renames valueEnums globalClassFields currentMod (UnboxedMaybe tp.elemTy) uk peekCode)
                         _ ->
                           let peekCode = emitSTArrayPeekCall renames valueEnums currentMod reuseContext aritiesMap globalClassFields bound Nothing arrStPrefix idxInt pc.arr (\_ -> emitArrRef pc.arr alive)
                           in Just (wrapOptResult peekCode STArrBoxed)
                   Nothing -> case extractPopImplCall currentMod (NeutralExpr (UncurriedEffectApp fn args)) of
                     Just popc ->
                       case localVarName popc.arr >>= \nm -> Map.lookup nm reuseContext.intSTArrVars of
                         Just stInfo | not stInfo.readOnly ->
                           Just (wrapOptResult (stInfo.vecVar <> ".pop()" <> (if stInfo.elemKind == STArrInt || stInfo.elemKind == STArrByte then ".map(|__x| __x as i64)" else "")) stInfo.elemKind)
                         _ ->
                           Just (wrapOptResult (arrStPrefix <> "Data_Array_ST_pop_now(" <> emitArrRef popc.arr alive <> ")") STArrBoxed)
                     Nothing -> Nothing
        in case partialPeekCode, intSTArrCode, directOptSTCode of
          Just pCode, _, _ -> pCode
          Nothing, Just code, _ -> boxUnbox renames valueEnums globalClassFields currentMod appTy Any code
          Nothing, Nothing, Just optCode -> optCode
          Nothing, Nothing, Nothing -> case directUncurriedEffectCall currentMod fn args of
            Just nowFn ->
              let callCode = emitBorrowLastDirectCall emitExpr renames valueEnums currentMod allZeroArity reuseContext boxCtx aritiesMap globalClassFields bound alive { target: nowFn.target, paramTypes: nowFn.paramTypes, borrowLast: nowFn.borrowLast, hoistedCell: Nothing } args
              in boxUnbox renames valueEnums globalClassFields currentMod appTy Any callCode
            Nothing -> genApp emitExpr true renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound alive appTy fn args
