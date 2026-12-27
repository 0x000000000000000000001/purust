-- | Core BackendSyntax expression emission dispatcher.
module Purust.CodeGen.Expr
  ( codegenExpr_
  ) where

import Prelude
import Data.Array as Array
import Data.Array.NonEmpty as NonEmptyArray
import Data.Map as Map
import Data.Maybe (Maybe(..), isJust, isNothing, maybe)
import Data.Set as Set
import Data.Tuple (Tuple(..))
import PureScript.Backend.Optimizer.CoreFn (ExprType(..), Ident(..), Literal(..), ProperName(..), Qualified(..))
import PureScript.Backend.Optimizer.Semantics (NeutralExpr(..))
import PureScript.Backend.Optimizer.Syntax (BackendAccessor(..), BackendOperator(..), BackendOperator2(..), BackendSyntax(..))
import PureScript.Backend.Optimizer.Syntax as Syn
import Purust.Analysis.RecordLayouts (RecordFieldKind(..), lookupRecordFieldKind)
import Purust.CodeGen.Array.Analysis (maySetFastExnWith)
import Purust.CodeGen.Expr.AbsEmit (genAbs, genEffectAbs)
import Purust.CodeGen.Expr.Accessors (emitAccessorCtorFieldArm, emitAccessorPropArm)
import Purust.CodeGen.Expr.Apps (emitAppArm)
import Purust.CodeGen.Expr.Ctors (emitCtorDefArm, emitCtorSaturatedArm)
import Purust.CodeGen.Expr.Effects (emitEffectBindArm, emitPrimEffectArm)
import Purust.CodeGen.Expr.Let (emitLetArm)
import Purust.CodeGen.Expr.LetRec (emitLetRecArm)
import Purust.CodeGen.Expr.LocalLitEmit (emitAccessorIndexArm, emitEffectClosure, emitLitArm, emitLocalArm, emitVarArm)
import Purust.CodeGen.Expr.Ops (emitBranchArm, emitPrimOp1Arm, emitPrimOp2Arm, emitUpdateArm)
import Purust.CodeGen.Expr.PrimEmit (emitStringAppendChain)
import Purust.CodeGen.Expr.TypedArm (emitTypedArm)
import Purust.CodeGen.Expr.UncurriedApps (emitUncurriedAppArm, emitUncurriedEffectAppArm)
import Purust.CodeGen.Ir.Analysis (argLoopContext, continuesLoop)
import Purust.CodeGen.Ir.Core (alwaysDiverges, boxedTyForUnboxed, extractPeekImplCall, extractPopImplCall, inferTypeExpr, unboxRet)
import Purust.CodeGen.Loop.TcoRecordParam (matchTcoRecValCall)
import Purust.CodeGen.TypeRepr (arrayIntrinsicCall, boxUnbox, directCallName, extractAllArgTypes, isEffectNode, localIdentOf, localVarName, stripCodegenWrappers)
import Purust.CodeGen.Types (ArrayIntrinsic(..), ArrayPushTarget(..), ExprCtx, LinearLoopMapKind(..), LoopContext, ReuseContext, UnboxedRetKind(..))
import Purust.DataLayout (ValueEnums)
import Purust.Opt.ArenaRegion.Emit (tryEmitArenaRegion)

codegenExpr_
  :: Map.Map String String
  -> ValueEnums
  -> String
  -> Set.Set String
  -> ReuseContext
  -> Maybe LoopContext
  -> Map.Map String ExprType
  -> Map.Map String (Array (Tuple String ExprType))
  -> Map.Map String ExprType
  -> Set.Set String
  -> Boolean
  -> NeutralExpr
  -> String
codegenExpr_ renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound alive inEffectBlock expr@(NeutralExpr syn) =
  let
    boxCtx =
      if isNothing reuseContext.targetUnboxedRet && not reuseContext.targetCowStr && isNothing reuseContext.targetUnboxedEffScalar && Map.isEmpty reuseContext.deadCellCandidates && isNothing reuseContext.targetArrayPush && isNothing reuseContext.targetStrOut && isNothing reuseContext.altFailJoin && Map.isEmpty reuseContext.tailLocalFnCaps
        then reuseContext
        else reuseContext { targetUnboxedRet = Nothing, targetCowStr = false, targetUnboxedEffScalar = Nothing, deadCellCandidates = Map.empty, targetArrayPush = Nothing, targetStrOut = Nothing, altFailJoin = Nothing, tailLocalFnCaps = Map.empty }
    exprCtx = { emitExpr: codegenExpr_, renames, valueEnums, currentMod, allZeroArity, reuseContext, boxCtx, mbLoop, aritiesMap, globalClassFields, bound, alive, inEffectBlock, expr }
  in
    if isJust reuseContext.targetUnboxedRet && not (isTailUnboxedNode currentMod reuseContext boxCtx mbLoop aritiesMap expr) then
      case reuseContext.targetUnboxedRet of
        Just uk ->
          let raw = codegenExpr_ renames valueEnums currentMod allZeroArity boxCtx mbLoop aritiesMap globalClassFields bound alive inEffectBlock expr
              actualTy = inferTypeExpr currentMod aritiesMap globalClassFields bound expr
          in unboxRet renames valueEnums globalClassFields currentMod uk (boxUnbox renames valueEnums globalClassFields currentMod (boxedTyForUnboxed uk) actualTy raw)
        Nothing -> ""
    else if isJust reuseContext.targetArrayPush && not (isTailArrayPushNode currentMod reuseContext aritiesMap inEffectBlock expr) then
      emitFallbackArrayPush exprCtx
    else if not (Map.isEmpty reuseContext.deadCellCandidates) && not (isTailDeadCellNode expr) then
      codegenExpr_ renames valueEnums currentMod allZeroArity (reuseContext { deadCellCandidates = Map.empty }) mbLoop aritiesMap globalClassFields bound alive inEffectBlock expr
    else if not (Map.isEmpty reuseContext.tailLocalFnCaps) && not (isTailLocalFnNode expr) then
      codegenExpr_ renames valueEnums currentMod allZeroArity (reuseContext { tailLocalFnCaps = Map.empty }) mbLoop aritiesMap globalClassFields bound alive inEffectBlock expr
    else if isEffectNode expr && not inEffectBlock then
      emitEffectClosure exprCtx
    else case syn of
      Syn.TypeApp a _ ->
        codegenExpr_ renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound alive inEffectBlock a
      Typed ty innerRaw -> emitTypedArm exprCtx ty innerRaw
      App fn args -> emitAppArm exprCtx fn args
      UncurriedApp fn args -> emitUncurriedAppArm exprCtx fn args
      UncurriedEffectApp fn args -> emitUncurriedEffectAppArm exprCtx fn args
      Update base props -> emitUpdateArm exprCtx base props
      Branch branches def -> emitBranchArm exprCtx branches def
      PrimOp (Op1 op a) -> emitPrimOp1Arm exprCtx op a
      PrimOp (Op2 OpStringAppend a b) ->
        emitStringAppendChain codegenExpr_ renames valueEnums currentMod allZeroArity reuseContext (argLoopContext mbLoop) aritiesMap globalClassFields bound alive a b
      PrimOp (Op2 op a b) -> emitPrimOp2Arm exprCtx op a b
      Accessor base (GetIndex index) -> emitAccessorIndexArm exprCtx base index
      Accessor base (GetProp k) -> emitAccessorPropArm exprCtx base k
      Accessor base (GetCtorField (Qualified mbMod _) _ tyName ctorName _ fieldIdx) -> emitAccessorCtorFieldArm exprCtx base mbMod tyName ctorName fieldIdx
      Var q -> emitVarArm exprCtx q
      Let mbId lvl val body -> emitLetArm exprCtx mbId lvl val body
      PrimEffect operation -> emitPrimEffectArm exprCtx operation
      EffectBind mbIdent lvl val body -> emitEffectBindArm exprCtx mbIdent lvl val body
      EffectPure val ->
        let emitPureVal curCtx = case tryEmitArenaRegion codegenExpr_ renames valueEnums currentMod allZeroArity curCtx Nothing aritiesMap globalClassFields bound alive val of
              Just arenaCode -> arenaCode
              Nothing -> codegenExpr_ renames valueEnums currentMod allZeroArity curCtx Nothing aritiesMap globalClassFields bound alive false val
        in case reuseContext.targetUnboxedEffScalar, reuseContext.targetUnboxedRet of
          Just sTy, _ ->
            let raw = emitPureVal boxCtx
                vTy = inferTypeExpr currentMod aritiesMap globalClassFields bound val
            in boxUnbox renames valueEnums globalClassFields currentMod sTy vTy raw
          Nothing, Just _ ->
            codegenExpr_ renames valueEnums currentMod allZeroArity reuseContext Nothing aritiesMap globalClassFields bound alive false val
          Nothing, Nothing ->
            -- An effect returns a boxed value, even when that value is itself a function.
            boxUnbox renames valueEnums globalClassFields currentMod Any (inferTypeExpr currentMod aritiesMap globalClassFields bound val)
              (emitPureVal reuseContext)
      Local mbId lvl -> emitLocalArm exprCtx mbId lvl
      Lit lit -> emitLitArm exprCtx lit
      Abs params body ->
        let paramsArr = map (\(Tuple mbId lvl) -> localIdentOf mbId lvl) (NonEmptyArray.toArray params)
        in genAbs codegenExpr_ renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound alive paramsArr (Func (map (const Any) paramsArr) Any) body
      UncurriedAbs params body ->
        let paramsArr = map (\(Tuple mbId lvl) -> localIdentOf mbId lvl) params
        in genAbs codegenExpr_ renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound alive paramsArr (Func (map (const Any) paramsArr) Any) body
      UncurriedEffectAbs params body ->
        let paramsArr = map (\(Tuple mbId lvl) -> localIdentOf mbId lvl) params
        in genEffectAbs codegenExpr_ renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound alive paramsArr (Func (map (const Any) paramsArr) Any) body
      PrimUndefined -> "purust_core::Value::Record_a(perceus_ptr::PerceusPtr::new(crate::Record_a { ..Default::default() }))"
      CtorSaturated (Qualified mbMod _) _ (ProperName tyNameStr) (Ident ctorName) fields -> emitCtorSaturatedArm exprCtx mbMod tyNameStr ctorName fields
      CtorDef _ (ProperName tyNameStr) (Ident ctorName) fields -> emitCtorDefArm exprCtx tyNameStr ctorName fields
      LetRec lvl binds body -> emitLetRecArm exprCtx lvl binds body
      EffectDefer inner ->
        let raw = codegenExpr_ renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound alive inEffectBlock inner
        in if inEffectBlock || isJust reuseContext.targetUnboxedRet || isJust reuseContext.targetUnboxedEffScalar || isJust reuseContext.targetArrayPush || continuesLoop currentMod mbLoop inner || alwaysDiverges inner
           then raw
           else boxUnbox renames valueEnums globalClassFields currentMod Any (inferTypeExpr currentMod aritiesMap globalClassFields bound inner) raw
      Fail _ -> "unimplemented!() /* Unsupported Expr: Fail */"

isTailUnboxedNode :: String -> ReuseContext -> ReuseContext -> Maybe LoopContext -> Map.Map String ExprType -> NeutralExpr -> Boolean
isTailUnboxedNode currentMod reuseContext boxCtx mbLoop aritiesMap expr@(NeutralExpr syn) =
  case reuseContext.targetUnboxedRet of
    Just (UnboxedClosedRecord targetSn) ->
      let isFlatRecApp fn args = case directCallName currentMod fn >>= flip Map.lookup reuseContext.flatRecFns of
            Just spec ->
              spec.retStruct == Just targetSn
                && Array.length args == spec.arity
                && Array.all (\p ->
                     if p.kind /= "slice" then true
                     else case Array.index args p.idx >>= localVarName >>= flip Map.lookup reuseContext.flatRecSliceVars of
                       Just fr -> fr.structName == p.structName
                       Nothing -> false
                   ) spec.params
            Nothing -> false
          isUnboxedRecApp fn args =
            case directCallName currentMod fn >>= flip Map.lookup reuseContext.unboxedRetFns of
              Just (UnboxedRecord _) ->
                case directCallName currentMod fn >>= flip Map.lookup aritiesMap of
                  Just fnTy -> Array.length args == Array.length (extractAllArgTypes fnTy)
                  Nothing -> false
              _ -> case localVarName fn >>= flip Map.lookup reuseContext.unboxedLocalRecs of
                Just (UnboxedClosedRecord sn) -> sn == targetSn
                _ -> case localVarName fn >>= flip Map.lookup reuseContext.localDirectFns of
                  Just lf -> lf.unboxedRet == Just (UnboxedClosedRecord targetSn) && Array.length args == Array.length lf.paramTypes
                  Nothing -> false
          isDirectEmbeddedField base k =
            case localVarName base >>= flip Map.lookup reuseContext.directRecPtrVars of
              Just dr | Set.member k dr.fieldSet ->
                case lookupRecordFieldKind reuseContext.typedRecordLayouts dr.structName k of
                  Just (FieldRecord childSn _ _) -> childSn == targetSn
                  _ -> false
              _ -> false
      in case syn of
      Syn.TypeApp _ _ -> true
      Typed _ _ -> true
      Branch _ _ -> true
      Let _ _ _ _ -> true
      LetRec _ _ _ -> true
      Local _ _ -> true
      Lit (LitRecord _) -> true
      Update _ _ -> true
      Accessor base (GetProp k) -> isDirectEmbeddedField base k
      Fail _ -> true
      App fn args ->
        continuesLoop currentMod mbLoop expr
          || isFlatRecApp fn (NonEmptyArray.toArray args)
          || isUnboxedRecApp fn (NonEmptyArray.toArray args)
          || maybe false (\m -> isNothing m.deltaFields && m.structName == Just targetSn) (matchTcoRecValCall currentMod reuseContext.tcoRecValFns expr)
      UncurriedApp fn args ->
        continuesLoop currentMod mbLoop expr
          || isFlatRecApp fn args
          || isUnboxedRecApp fn args
          || maybe false (\m -> isNothing m.deltaFields && m.structName == Just targetSn) (matchTcoRecValCall currentMod reuseContext.tcoRecValFns expr)
      _ -> false
    Just (UnboxedScalarDelta _) -> case syn of
      Syn.TypeApp _ _ -> true
      Typed _ _ -> true
      Branch _ _ -> true
      Let _ _ _ _ -> true
      Local _ _ -> true
      Fail _ -> true
      App _ _ -> continuesLoop currentMod mbLoop expr || maybe false (\m -> isJust m.deltaFields) (matchTcoRecValCall currentMod reuseContext.tcoRecValFns expr)
      UncurriedApp _ _ -> continuesLoop currentMod mbLoop expr || maybe false (\m -> isJust m.deltaFields) (matchTcoRecValCall currentMod reuseContext.tcoRecValFns expr)
      _ -> false
    _ -> case syn of
      Syn.TypeApp _ _ -> true
      Typed _ _ -> true
      Branch _ _ -> true
      App _ _ -> true
      UncurriedApp _ _ -> true
      UncurriedEffectApp _ _ ->
        Map.member "Data_Maybe_Just" aritiesMap
          && Map.member "Data_Maybe_Nothing" aritiesMap
          && (isJust (extractPeekImplCall currentMod expr) || isJust (extractPopImplCall currentMod expr))
      EffectPure _ -> true
      EffectDefer _ -> true
      EffectBind _ _ _ _ -> case reuseContext.targetUnboxedRet of
        Just (UnboxedRecord _) -> not (maySetFastExnWith boxCtx currentMod expr)
        Just (UnboxedMaybe _) -> not (maySetFastExnWith boxCtx currentMod expr)
        Just UnboxedMaybeRef -> not (maySetFastExnWith boxCtx currentMod expr)
        Just (UnboxedMaybeAdtRef _) -> not (maySetFastExnWith boxCtx currentMod expr)
        _ -> false
      Let _ _ _ _ -> true
      LetRec _ _ _ -> true
      Local _ _ -> true
      Var _ -> true
      CtorSaturated _ _ _ _ _ -> true
      Accessor _ (GetCtorField _ _ _ _ _ _) -> true
      Lit (LitRecord _) -> true
      Update _ _ -> true
      Fail _ -> true
      _ -> false

isTailDeadCellNode :: NeutralExpr -> Boolean
isTailDeadCellNode expr = case stripCodegenWrappers expr of
  NeutralExpr (Branch _ _) -> true
  NeutralExpr (Let _ _ _ _) -> true
  NeutralExpr (CtorSaturated _ _ _ _ _) -> true
  NeutralExpr (Lit (LitRecord _)) -> true
  _ -> false

isTailLocalFnNode :: NeutralExpr -> Boolean
isTailLocalFnNode expr = case stripCodegenWrappers expr of
  NeutralExpr (Branch _ _) -> true
  NeutralExpr (Let _ _ _ _) -> true
  NeutralExpr (LetRec _ _ _) -> true
  _ -> false

isTailArrayPushNode :: String -> ReuseContext -> Map.Map String ExprType -> Boolean -> NeutralExpr -> Boolean
isTailArrayPushNode currentMod reuseContext aritiesMap inEffectBlock expr = case stripCodegenWrappers expr of
  NeutralExpr (Branch _ _) -> true
  NeutralExpr (Let _ _ _ _) -> true
  NeutralExpr (Lit (LitArray _)) -> true
  NeutralExpr (Fail _) -> true
  NeutralExpr (App aFn aArgs) -> case reuseContext.targetArrayPush, arrayIntrinsicCall currentMod inEffectBlock aFn (NonEmptyArray.toArray aArgs) of
    Just (PushFlatRec _ _), Just (ArrayBindArray _) -> true
    Just (PushFlatRec _ _), _ -> false
    Just (PushFlatRecStack _ _ _ _), Just (ArrayBindArray _) -> true
    Just (PushFlatRecStack _ _ _ _), _ -> false
    _, Just (MapArray _) -> true
    _, Just (FilterArray _) -> true
    _, Just (MapMaybeArray _) -> true
    _, Just (ArrayBindArray _) -> true
    _, _ -> case reuseContext.targetArrayPush, directCallName currentMod aFn of
      Just (YieldStr _), Just fnNm ->
        Set.member fnNm reuseContext.roStrMapForeachStrFns
          && case Map.lookup fnNm reuseContext.roStrMapFns, Map.lookup fnNm aritiesMap of
            Just ro, Just fnTy ->
              let argArr = NonEmptyArray.toArray aArgs
              in Array.length argArr == Array.length (extractAllArgTypes fnTy)
                && case Array.index argArr ro.paramIdx >>= localVarName >>= \mNm -> Map.lookup mNm reuseContext.linearLoopMaps of
                  Just lm -> lm.kind == LinearRoStrHashMap
                  Nothing -> false
            _, _ -> false
      _, _ -> false
  NeutralExpr (UncurriedApp aFn aArgs) -> case reuseContext.targetArrayPush, arrayIntrinsicCall currentMod inEffectBlock aFn aArgs of
    Just (PushFlatRec _ _), Just (ArrayBindArray _) -> true
    Just (PushFlatRec _ _), _ -> false
    Just (PushFlatRecStack _ _ _ _), Just (ArrayBindArray _) -> true
    Just (PushFlatRecStack _ _ _ _), _ -> false
    _, Just (MapArray _) -> true
    _, Just (FilterArray _) -> true
    _, Just (MapMaybeArray _) -> true
    _, Just (ArrayBindArray _) -> true
    _, _ -> false
  _ -> false

emitFallbackArrayPush :: ExprCtx -> String
emitFallbackArrayPush { emitExpr, renames, valueEnums, currentMod, allZeroArity, reuseContext, boxCtx, mbLoop, aritiesMap, globalClassFields, bound, alive, inEffectBlock, expr } =
  case reuseContext.targetArrayPush of
    Just (PushVec pushVec) ->
      let raw = emitExpr renames valueEnums currentMod allZeroArity boxCtx mbLoop aritiesMap globalClassFields bound alive inEffectBlock expr
          actualTy = inferTypeExpr currentMod aritiesMap globalClassFields bound expr
          arrVal = boxUnbox renames valueEnums globalClassFields currentMod Any actualTy raw
      in "{ let __ab_sub = " <> arrVal <> "; match purust_core::IntItemsRef::from(&__ab_sub) { purust_core::IntItemsRef::Bytes(__v) => { " <> pushVec <> ".extend(__v.iter().map(|&__x| crate::mk_int(__x as i64))); } purust_core::IntItemsRef::Ints32(__v) => { " <> pushVec <> ".extend(__v.iter().map(|&__x| crate::mk_int(__x as i64))); } purust_core::IntItemsRef::Ints(__v) => { " <> pushVec <> ".extend(__v.iter().map(|&__x| crate::mk_int(__x))); } purust_core::IntItemsRef::Numbers(__v) => { " <> pushVec <> ".extend(__v.iter().map(|&__x| crate::mk_number(__x))); } purust_core::IntItemsRef::Float32s(__v) => { " <> pushVec <> ".extend(__v.iter().map(|&__x| crate::mk_float32(__x))); } purust_core::IntItemsRef::Boxed(__v) => { " <> pushVec <> ".extend(__v.iter().cloned()); } purust_core::IntItemsRef::Native(_) => { " <> pushVec <> ".extend(__ab_sub.array_iter()); } } }"
    Just (YieldStr cbName) ->
      let raw = emitExpr renames valueEnums currentMod allZeroArity boxCtx mbLoop aritiesMap globalClassFields bound alive inEffectBlock expr
          actualTy = inferTypeExpr currentMod aritiesMap globalClassFields bound expr
          arrVal = boxUnbox renames valueEnums globalClassFields currentMod Any actualTy raw
      in "{ let __ab_sub = " <> arrVal <> "; if let std::option::Option::Some(__sl) = __ab_sub.boxed_array_slice_now() { for __x in __sl.iter() { " <> cbName <> "(0u64, __x.unwrap_string_ref()); } } else { for __x in __ab_sub.array_iter() { let __s = __x.into_string(); " <> cbName <> "(0u64, __s.as_str()); } } }"
    Just (PushFlatRec pushVec sn) ->
      let raw = emitExpr renames valueEnums currentMod allZeroArity boxCtx mbLoop aritiesMap globalClassFields bound alive inEffectBlock expr
          actualTy = inferTypeExpr currentMod aritiesMap globalClassFields bound expr
          arrVal = boxUnbox renames valueEnums globalClassFields currentMod Any actualTy raw
      in "{ let __ab_sub = " <> arrVal <> "; if let std::option::Option::Some(__sl) = __ab_sub.borrow_flat_records::<purust_core::" <> sn <> ">() { " <> pushVec <> ".extend_from_slice(__sl); } else { for __x in __ab_sub.array_iter() { " <> pushVec <> ".push(if let std::option::Option::Some(__rr) = purust_core::" <> sn <> "::borrow_from_value(__x.resolve()) { (*__rr).clone() } else { *__x.__purust_materialize_" <> sn <> "() }); } } }"
    Just (PushFlatRecStack bufVar idxVar sn cap) ->
      let raw = emitExpr renames valueEnums currentMod allZeroArity boxCtx mbLoop aritiesMap globalClassFields bound alive inEffectBlock expr
          actualTy = inferTypeExpr currentMod aritiesMap globalClassFields bound expr
          arrVal = boxUnbox renames valueEnums globalClassFields currentMod Any actualTy raw
      in "{ let __ab_sub = " <> arrVal <> "; if let std::option::Option::Some(__sl) = __ab_sub.borrow_flat_records::<purust_core::" <> sn <> ">() { for __el in __sl.iter() { if " <> idxVar <> " < " <> show cap <> " { " <> bufVar <> "[" <> idxVar <> "] = (*__el).clone(); " <> idxVar <> " += 1; } } } else { for __x in __ab_sub.array_iter() { if " <> idxVar <> " < " <> show cap <> " { " <> bufVar <> "[" <> idxVar <> "] = if let std::option::Option::Some(__rr) = purust_core::" <> sn <> "::borrow_from_value(__x.resolve()) { (*__rr).clone() } else { *__x.__purust_materialize_" <> sn <> "() }; " <> idxVar <> " += 1; } } } }"
    Nothing -> ""
