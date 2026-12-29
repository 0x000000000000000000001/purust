-- | Function application emission (genApp) orchestrating direct, borrowed, TCO, and curried calls.
module Purust.CodeGen.Expr.AppEmit
  ( genApp
  ) where

import Prelude
import Control.Alternative (guard)
import Data.Array as Array
import Data.Array.NonEmpty as NonEmptyArray
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe, isJust, isNothing, maybe)
import Data.Newtype (unwrap)
import Data.Set as Set
import Data.String as String
import Data.String.Pattern (Pattern(..), Replacement(..))
import Data.Traversable (traverse)
import Data.Tuple (Tuple(..))
import PureScript.Backend.Optimizer.CoreFn (ExprType(..), Ident(..), Literal(..), ModuleName(..), Qualified(..))
import PureScript.Backend.Optimizer.Semantics (NeutralExpr(..))
import PureScript.Backend.Optimizer.Syntax (BackendAccessor(..), BackendSyntax(..))
import PureScript.Backend.Optimizer.Syntax as Syn
import Purust.Analysis.RecordLayouts (lookupRecordFieldKind, lookupRecordRefFieldKind)
import Purust.CodeGen.Array.FlatRecFns (tryEmitFlatRecCall)
import Purust.CodeGen.Effect.TraversalCallEmit (typedTraversalCall)
import Purust.CodeGen.Expr.AbsEmit (tryEmitAdaptedAbsWithLoop)
import Purust.CodeGen.Expr.AppBorrowArgs (emitBorrowedAdtArg, emitBorrowedStrArg, useAdtBorrowAtCall)
import Purust.CodeGen.Expr.AppBorrowDirect (directPborrowArg, directVborrowArg)
import Purust.CodeGen.Expr.AppPreludeEmit (tryEmitPreludeDictCall)
import Purust.CodeGen.Expr.AppSpecialCalls (tryEmitDirectHoTopCall, tryEmitDirectTcoRecValCall, tryEmitDirectUnboxedTopCall, tryEmitDirectUrecTopCall, tryEmitHoParamVarCall)
import Purust.CodeGen.Expr.AppTcoEmit (emitTcoAssigns, emitTcoTemps, tryEmitDirectLocalCall)
import Purust.CodeGen.Expr.ChurchDispatchEmit (tryEmitParametricChurchDispatch)
import Purust.CodeGen.Ir.Analysis (argLoopContext, disjointTupleMoveVars, extractFusedPeekBranch, matchFusedOptCall)
import Purust.CodeGen.Ir.Core (alignDiscardedCallbackArgs, applicationResultType, boxedTyForUnboxed, inferTypeExpr, isUnconvertedLocal, stackUpdateFreeVars, stackUpdateHasSame, unboxRet)
import Purust.CodeGen.List.Analysis (matchStackListUpdate)
import Purust.CodeGen.List.SpineFusion (tryEmitSpineFusedCall)
import Purust.CodeGen.Loop.Analysis (convertUnboxedRet, emitUnboxedVarAs, isBorrowableLocal)
import Purust.CodeGen.Prelude (maxNativeFunctionArity)
import Purust.CodeGen.ReuseContextOps (canBorrowLocalExpr, firstLazy, firstLazyOr)
import Purust.CodeGen.TypeRepr (boxUnbox, boxUnboxedRet, closedRecordStruct, codegenExprTypeWithValueEnums, directCallName, extractAllArgTypes, extractFinalRetType, freeVariables, getTyPrefix, localVarName, recordFieldIdent, sanitizeIdent, stripCodegenWrappers, unboxedVarRustIdent, uncurriedFnArity, unwrapType)
import Purust.CodeGen.Types (ArrayPushTarget(..), EmitExprFn, FusedOptCall(..), LinearLoopMapKind(..), LoopContext, ReuseContext, ScopedEnvKeyKind(..), UnboxedRetKind(..))
import Purust.DataLayout (ValueEnums)
import Purust.MapIntrinsics (KeyOrd(..), MapCall(..))
import Purust.MapIntrinsics as MapIntrinsics
import Purust.Opt.ArenaRegion.Emit (tryEmitArenaTopCall)
import Purust.Opt.ScopedEnvMap (extractScopedInsertChain, scopedEnvValExprType)
import Purust.Utf16 (rustStrLiteral)

genApp
  :: EmitExprFn -> Boolean -> Map.Map String String -> ValueEnums -> String -> Set.Set String
  -> ReuseContext -> Maybe LoopContext -> Map.Map String ExprType
  -> Map.Map String (Array (Tuple String ExprType)) -> Map.Map String ExprType
  -> Set.Set String -> ExprType -> NeutralExpr -> Array NeutralExpr -> String
genApp emitExpr _ renames valueEnums modNameStr allZeroArity callerReuseContext _ aritiesMap globalClassFields bound alive appTy fn [] =
  -- PBO's nullary case continuations and FFI Fn0 use the same boxed callback
  -- ABI: a dummy Unit argument, with the result boxed independently of it.
  let targetUnboxed = callerReuseContext.targetUnboxedRet
      reuseContext = if isNothing targetUnboxed then callerReuseContext else callerReuseContext { targetUnboxedRet = Nothing }
      fnTy = inferTypeExpr modNameStr aritiesMap globalClassFields bound fn
      fnCode = emitExpr renames valueEnums modNameStr allZeroArity reuseContext Nothing aritiesMap globalClassFields bound alive false fn
      boxedFn = boxUnbox renames valueEnums globalClassFields modNameStr Any fnTy fnCode
      res = boxUnbox renames valueEnums globalClassFields modNameStr appTy Any ("(" <> boxedFn <> ").call_func1(purust_core::Value::Unit)")
  in case targetUnboxed of
    Just uk -> unboxRet renames valueEnums globalClassFields modNameStr uk (boxUnbox renames valueEnums globalClassFields modNameStr (boxedTyForUnboxed uk) appTy res)
    Nothing -> res
genApp emitExpr isUncurried renames valueEnums modNameStr allZeroArity callerReuseContext mbLoop aritiesMap globalClassFields bound alive appTy fn originalArgs =
  let
    targetUnboxed = callerReuseContext.targetUnboxedRet
    reuseContext = if isNothing targetUnboxed then callerReuseContext else callerReuseContext { targetUnboxedRet = Nothing }
    wrapTargetBoxed code = case targetUnboxed of
      Just uk -> unboxRet renames valueEnums globalClassFields modNameStr uk (boxUnbox renames valueEnums globalClassFields modNameStr (boxedTyForUnboxed uk) appTy code)
      Nothing -> code
  in case tryEmitPreludeDictCall emitExpr renames valueEnums modNameStr allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound alive fn originalArgs of
    Just (Tuple actualTy c) ->
      wrapTargetBoxed (boxUnbox renames valueEnums globalClassFields modNameStr appTy actualTy c)
    Nothing -> emitNonPrelude targetUnboxed reuseContext wrapTargetBoxed
  where
  emitNonPrelude targetUnboxed reuseContext wrapTargetBoxed =
   let
    getInner = stripCodegenWrappers
    isSpecialTypedInner (NeutralExpr e) = case e of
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
    operandType operand = codegenExprTypeWithValueEnums valueEnums modNameStr false
      (inferTypeExpr modNameStr aritiesMap globalClassFields bound operand)
    mbFnName = case getInner fn of
      NeutralExpr (Var (Qualified mbMod (Ident name))) ->
        let prefix = case mbMod of
              Just (ModuleName mn) -> String.replaceAll (Pattern ".") (Replacement "_") mn
              Nothing -> modNameStr
        in Just (prefix <> "_" <> sanitizeIdent name)
      NeutralExpr (Local (Just (Ident name)) _) -> Just (sanitizeIdent name)
      _ -> Nothing
    directDictMethod = case stripCodegenWrappers fn of
      rawAcc@(NeutralExpr (Accessor base (GetProp k)))
        | isBorrowableLocal operandType base
        , not (maybe false (\nm -> Map.member nm reuseContext.unboxedVars || Map.member nm reuseContext.unboxedRecStateVars || Map.member nm reuseContext.directRecPtrVars) (localVarName base))
        , ADT _ _ _ <- unwrapType (inferTypeExpr modNameStr aritiesMap globalClassFields bound base)
        , accTy <- inferTypeExpr modNameStr aritiesMap globalClassFields bound rawAcc
        , Func argTys _ <- unwrapType accTy
        , arity <- Array.length argTys
        , arity > 0 && arity <= maxNativeFunctionArity
        , Array.length originalArgs >= arity
        , String.indexOf (Pattern ("purust_core::Func" <> show arity <> "<")) (operandType rawAcc) == Just 0 ->
            Just { base, field: k, accTy, argTys }
      _ -> Nothing
    directDynamicFn = case directDictMethod, fn of
      Nothing, NeutralExpr (Typed _ _) ->
        let unwrapped = getInner fn
            fnTy = unwrapType (inferTypeExpr modNameStr aritiesMap globalClassFields bound fn)
        in case unwrapped, fnTy of
          NeutralExpr (Var _), _ -> Nothing
          _, Func argTys _
            | arity <- Array.length argTys
            , arity > 0 && arity <= maxNativeFunctionArity
            , Array.length originalArgs >= arity
            , not (isSpecialTypedInner unwrapped)
            , operandType unwrapped == "crate::UnknownType" ->
                Just { inner: unwrapped, arity }
          _, _ -> Nothing
      _, _ -> Nothing
    directTypedFunc = case directDictMethod, directDynamicFn, fn of
      Nothing, Nothing, NeutralExpr (Typed _ _) ->
        let unwrapped = getInner fn
            unwrappedTy = inferTypeExpr modNameStr aritiesMap globalClassFields bound unwrapped
        in case unwrapped, unwrapType unwrappedTy of
          NeutralExpr (Var _), _ -> Nothing
          _, Func argTys _
            | arity <- Array.length argTys
            , arity > 0 && arity <= maxNativeFunctionArity
            , Array.length originalArgs >= arity
            , not (isSpecialTypedInner unwrapped)
            , operandType unwrapped /= operandType fn
            , String.indexOf (Pattern ("purust_core::Func" <> show arity <> "<")) (operandType unwrapped) == Just 0 ->
                Just { inner: unwrapped, innerTy: unwrappedTy, argTys }
          _, _ -> Nothing
      _, _, _ -> Nothing
    calleeDefArgs = case mbLoop, mbFnName of
      Just loop, Just n | n == loop.name && Array.length originalArgs == Array.length loop.params ->
        case loop.impl of
          Just implInfo -> implInfo.paramTypes
          Nothing -> map (\p -> fromMaybe Any (Map.lookup (sanitizeIdent p) bound)) loop.params
      _, _ -> firstLazyOr
        [ \_ -> map _.argTys directDictMethod
        , \_ -> map _.argTys directTypedFunc
        , \_ -> case getInner fn of
            NeutralExpr (Var (Qualified mbMod (Ident name))) ->
              let modPrefix = case mbMod of
                    Just (ModuleName mn) -> String.replaceAll (Pattern ".") (Replacement "_") mn <> "_"
                    Nothing -> String.replaceAll (Pattern ".") (Replacement "_") modNameStr <> "_"
                  fullName = modPrefix <> sanitizeIdent name
                  key = if fullName == "main" then "main" else fullName
              in Map.lookup key aritiesMap >>= \defTy ->
                let ts = extractAllArgTypes defTy
                in if Array.length ts > 0 then Just ts else Nothing
            _ -> Nothing
        , \_ -> map (\d -> Array.replicate d.arity Any) directDynamicFn
        ] (\_ -> extractAllArgTypes (inferTypeExpr modNameStr aritiesMap globalClassFields bound fn))
    stripRedundantAnyTyped expr = case expr of
      NeutralExpr (Typed _ _) ->
        let inner = getInner expr
        in if not (isSpecialTypedInner inner) && operandType inner == "crate::UnknownType" then inner else expr
      _ -> expr
    argsArray = Array.mapWithIndex (\i arg ->
      let expectedTy = fromMaybe Any (Array.index calleeDefArgs i)
          alignClassLiteral expr = case expr of
            NeutralExpr (Typed _ inner) -> alignClassLiteral inner
            NeutralExpr (Lit (LitRecord _)) -> case unwrapType expectedTy of
              ADT _ fqn _ | Map.member (String.joinWith "_" fqn) globalClassFields -> NeutralExpr (Typed expectedTy expr)
              _ -> arg
            _ -> arg
          aligned = alignClassLiteral arg
          unwrappedForAny =
            if codegenExprTypeWithValueEnums valueEnums modNameStr false expectedTy == "crate::UnknownType"
              then stripRedundantAnyTyped aligned
              else aligned
      in alignDiscardedCallbackArgs expectedTy
        (inferTypeExpr modNameStr aritiesMap globalClassFields bound unwrappedForAny) unwrappedForAny) originalArgs
    dictionaryResult =
      let result = applicationResultType 1 (inferTypeExpr modNameStr aritiesMap globalClassFields bound fn)
      in case getInner fn, unwrapType result of
        NeutralExpr (Var qualified@(Qualified _ (Ident name))), ADT _ fqn _
          | Just className <- Array.last fqn
          , name == className <> "$Dict"
          , getTyPrefix modNameStr qualified <> sanitizeIdent className == String.joinWith "_" fqn
          , Map.member (String.joinWith "_" fqn) globalClassFields
          , Array.length argsArray == 1 -> Just result
        _, _ -> Nothing
    argsFree = map freeVariables argsArray
    borrowFn = case directDictMethod of
      Just _ -> true
      Nothing -> case directTypedFunc of
        Just { inner } -> isUnconvertedLocal operandType inner && canBorrowLocalExpr reuseContext inner
        Nothing -> case directDynamicFn of
          Just { inner } -> isUnconvertedLocal operandType inner && canBorrowLocalExpr reuseContext inner
          Nothing -> case unwrapType (inferTypeExpr modNameStr aritiesMap globalClassFields bound fn) of
            Func argTys _ ->
              let arity = Array.length argTys
              in arity > 0 && arity <= maxNativeFunctionArity && Array.length argsArray >= arity
                && String.indexOf (Pattern ("purust_core::Func" <> show arity <> "<")) (operandType fn) == Just 0
                && isUnconvertedLocal operandType fn && canBorrowLocalExpr reuseContext fn
            ADT _ fqn typeArgs | Just fnArity <- uncurriedFnArity fqn typeArgs, Array.length argsArray >= fnArity -> isUnconvertedLocal operandType fn && canBorrowLocalExpr reuseContext fn
            _ | isUncurried && Array.length argsArray > 0 && Array.length argsArray <= maxNativeFunctionArity -> isUnconvertedLocal operandType fn && canBorrowLocalExpr reuseContext fn
            _ -> false
    borrowedFnVars = if borrowFn then case directDictMethod of
        Just { base } -> freeVariables base
        Nothing -> freeVariables fn
      else Set.empty
    aliveForFn = Set.difference (Set.union alive (Array.foldl Set.union Set.empty argsFree)) borrowedFnVars
    emitFnCode _ = case directDictMethod of
      Just { base, field } ->
        "(" <> emitExpr renames valueEnums modNameStr allZeroArity reuseContext Nothing aritiesMap globalClassFields bound aliveForFn false base <> ")." <> recordFieldIdent renames field
      Nothing ->
        let targetFn = fromMaybe fn (firstLazy [ \_ -> map _.inner directTypedFunc, \_ -> map _.inner directDynamicFn ])
        in case localVarName targetFn of
             Just v | borrowFn && Set.member v reuseContext.borrowedFuncVars -> v
             _ -> emitExpr renames valueEnums modNameStr allZeroArity reuseContext Nothing aritiesMap globalClassFields bound aliveForFn false targetFn
    lookupArity fname =
      case Map.lookup (if fname == "main" then "main" else fname) aritiesMap of
        Just ty -> Array.length (extractAllArgTypes ty)
        Nothing -> 0
    isNonMutBorrowParam ln i pName =
      let sp = sanitizeIdent pName
          isReassignableRc =
            Map.member ln reuseContext.adtBorrowFns
              || Map.member ln reuseContext.localAdtBorrowLoops
              || maybe false (\lf -> Map.member i lf.borrowedRcParams) (Map.lookup ln reuseContext.localDirectFns)
      in Set.member sp reuseContext.borrowedRefValVars
           || Set.member sp reuseContext.borrowedPursStrVars
           || Set.member sp reuseContext.borrowedFuncVars
           || (Set.member sp reuseContext.borrowedRcAdtVars && not isReassignableRc)
    isInvariantTcoArg lp i = case Array.index lp i, Array.index argsArray i of
      Just pName, Just argExpr ->
        let sp = sanitizeIdent pName
        in maybe false (\clb -> sp == clb.idxVar) reuseContext.countedLoopBounds
           || (sp /= "_" && not (Map.member sp reuseContext.stackListParams) && not (Map.member sp reuseContext.twoListQueues) && localVarName argExpr == Just sp)
      _, _ -> false
    tcoLoopParams = case mbLoop of
      Just { name: ln, params: lp, tco: true }
        | Array.length argsArray == Array.length lp
        , (mbFnName == Just ln) || (directCallName modNameStr fn == Just ln)
        , Array.all (\(Tuple i pName) -> isInvariantTcoArg lp i || not (isNonMutBorrowParam ln i pName)) (Array.mapWithIndex Tuple lp) -> Just lp
      _ -> Nothing
    effectiveArgsFree = case tcoLoopParams of
      Nothing -> argsFree
      Just lp -> Array.mapWithIndex (\i argExpr ->
        case Array.index lp i >>= \pn -> Map.lookup (sanitizeIdent pn) reuseContext.stackListParams of
          Just sl -> case matchStackListUpdate modNameStr sl.spec sl.paramName argExpr of
            Just upd -> if stackUpdateHasSame upd then Set.insert sl.paramName (stackUpdateFreeVars upd) else stackUpdateFreeVars upd
            Nothing -> fromMaybe Set.empty (Array.index argsFree i)
          Nothing -> fromMaybe Set.empty (Array.index argsFree i)
      ) argsArray
    invariantTcoVars = case tcoLoopParams of
      Just lp -> Set.fromFoldable $ Array.mapMaybe (\i -> if isInvariantTcoArg lp i then map sanitizeIdent (Array.index lp i) else Nothing) (Array.range 0 (Array.length lp - 1))
      Nothing -> Set.empty
    argBaseCtx = reuseContext { targetUnboxedRet = Nothing, targetCowStr = false, targetUnboxedEffScalar = Nothing, targetArrayPush = Nothing }
    borrowEnv = { emitExpr, renames, valueEnums, modNameStr, allZeroArity, reuseContext, argBaseCtx, mbLoop, aritiesMap, globalClassFields, bound, alive, calleeDefArgs, argsArray, argsFree, isTco: isJust tcoLoopParams }
    roStrMapMatch = case directCallName modNameStr fn of
      Just fullName ->
        let n = lookupArity fullName
        in if n > 0 && Array.length argsArray == n then
             case Map.lookup fullName reuseContext.roStrMapFns of
               Just ro -> case Array.index argsArray ro.paramIdx of
                 Just mArg ->
                   if maybe false (\lm -> lm.kind == LinearRoStrHashMap) (localVarName mArg >>= \mNm -> Map.lookup mNm reuseContext.linearLoopMaps)
                      || (case stripCodegenWrappers mArg of
                           NeutralExpr (App sFn sArgs) -> case MapIntrinsics.matchMapIntrinsicCall modNameStr reuseContext.localOrdKinds true true sFn (NonEmptyArray.toArray sArgs) of
                             Just (SetFromFoldableArray { keyKind: Just OrdString }) -> true
                             _ -> false
                           NeutralExpr (UncurriedApp sFn sArgs) -> case MapIntrinsics.matchMapIntrinsicCall modNameStr reuseContext.localOrdKinds true true sFn sArgs of
                             Just (SetFromFoldableArray { keyKind: Just OrdString }) -> true
                             _ -> false
                           _ -> false)
                   then Just ro
                   else Nothing
                 Nothing -> Nothing
               Nothing -> Nothing
           else Nothing
      Nothing -> Nothing
    skipOwnedArg i = case mbLoop, mbFnName of
      Just loop, Just n | n == loop.name && Array.length argsArray == Array.length loop.params ->
        let paramMapHit :: forall v. Map.Map String v -> Boolean
            paramMapHit mp = isJust (Array.index loop.params i >>= \pn -> Map.lookup (sanitizeIdent pn) mp)
        in if isJust tcoLoopParams && (isInvariantTcoArg loop.params i || maybe false (\ase -> ase.fnName == n && i == ase.envIdx) reuseContext.activeScopedEnv || paramMapHit reuseContext.unboxedRecStateVars || paramMapHit reuseContext.ownedDirectRecVars || paramMapHit reuseContext.linearLoopMaps || paramMapHit reuseContext.stackListParams || paramMapHit reuseContext.twoListQueues || paramMapHit reuseContext.snocVecParams || paramMapHit reuseContext.snocStrParams || paramMapHit reuseContext.worklistTupleParams || fromMaybe false (map (\pn -> Set.member (sanitizeIdent pn) reuseContext.stackStrAccParams) (Array.index loop.params i)) || fromMaybe false (map (\pn -> maybe false (\ar -> Set.member (sanitizeIdent pn) ar.rcInParams || Set.member (sanitizeIdent pn) ar.localArenaVars) reuseContext.activeArena) (Array.index loop.params i))) then true
           else case Map.lookup n reuseContext.localArenaRecLoops of
             Just lr | Set.member i lr.arenaParamIdxs -> true
             _ -> case Map.lookup n reuseContext.localStrBorrowLoops, Map.lookup n reuseContext.localAdtBorrowLoops, Map.lookup n reuseContext.flatMapFoldLoops of
               Just sIdxs, _, _ -> Set.member i sIdxs
               Nothing, Just ab, _ -> i == ab.paramIdx
               Nothing, Nothing, Just fm -> i == fm.mapIdx
               Nothing, Nothing, Nothing -> if isJust tcoLoopParams then false else case Map.lookup n reuseContext.valBorrowFns of
                 Just vIdxs -> Set.member i vIdxs && isJust (Array.index argsArray i >>= directVborrowArg borrowEnv n i)
                 Nothing -> case Map.lookup n reuseContext.ffiPborrowFns of
                   Just pIdxs -> Set.member i pIdxs && isJust (Array.index argsArray i >>= directPborrowArg borrowEnv n i)
                   Nothing -> false
      _, _ -> case directCallName modNameStr fn of
        Just fullName ->
          if maybe false (\loop -> isJust tcoLoopParams && fullName == loop.name && Array.length argsArray == Array.length loop.params && (isInvariantTcoArg loop.params i || maybe false (\ase -> ase.fnName == fullName && i == ase.envIdx) reuseContext.activeScopedEnv || isJust (Array.index loop.params i >>= \pn -> Map.lookup (sanitizeIdent pn) reuseContext.unboxedRecStateVars) || isJust (Array.index loop.params i >>= \pn -> Map.lookup (sanitizeIdent pn) reuseContext.ownedDirectRecVars) || fromMaybe false (map (\pn -> maybe false (\ar -> Set.member (sanitizeIdent pn) ar.rcInParams || Set.member (sanitizeIdent pn) ar.localArenaVars) reuseContext.activeArena) (Array.index loop.params i)))) mbLoop then true
          else if maybe false (\ase -> not ase.isArena && ase.fnName == fullName && Array.length argsArray == lookupArity fullName) reuseContext.activeScopedEnv then true
          else if (case reuseContext.activeArena of
                Just ar | Just sp <- Map.lookup ar.adt.rustEnumName reuseContext.arenaFns >>= Map.lookup fullName ->
                  sp.adtName == ar.adt.rustEnumName && Array.length argsArray == sp.arity
                _ -> false) then true
          else if (case targetUnboxed, Map.lookup fullName reuseContext.unboxedRecStateFns of
                Just (UnboxedRecord targetFs), Just sp
                  | Array.length argsArray == sp.arity && Array.length targetFs == Array.length sp.stateFields
                  , Array.all (\(Tuple (Tuple k _) f) -> k == f.prop) (Array.zip targetFs sp.stateFields)
                  , Just stNm <- Array.index argsArray sp.stateParamIdx >>= localVarName
                  , Just rs <- Map.lookup stNm reuseContext.unboxedRecStateVars
                  , rs.structName == sp.stateStructName -> i == sp.stateParamIdx || Set.member i sp.borrowedRefParamIdxs
                _, _ -> false) then true
          else
            let n = lookupArity fullName
            in if n > 0 && Array.length argsArray == n then
                 case roStrMapMatch of
                   Just ro -> i == ro.paramIdx || maybe false (Set.member i) (Map.lookup fullName reuseContext.strBorrowFns)
                   Nothing -> fullName == "Data_String_Common_split" || case Map.lookup fullName reuseContext.strBorrowFns, Map.lookup fullName reuseContext.adtBorrowFns of
                     Just sIdxs, _ -> Set.member i sIdxs
                     Nothing, Just ab ->
                       let isTreeRewriter = maybe false (\fTy -> codegenExprTypeWithValueEnums valueEnums modNameStr true (extractFinalRetType fTy) == ab.adtRepr) (Map.lookup fullName aritiesMap)
                       in i == ab.paramIdx && useAdtBorrowAtCall borrowEnv isTreeRewriter ab i
                     Nothing, Nothing -> case Map.lookup fullName reuseContext.valBorrowFns of
                       Just vIdxs -> Set.member i vIdxs && isJust (Array.index argsArray i >>= directVborrowArg borrowEnv fullName i)
                       Nothing -> case Map.lookup fullName reuseContext.ffiPborrowFns of
                         Just pIdxs -> Set.member i pIdxs && isJust (Array.index argsArray i >>= directPborrowArg borrowEnv fullName i)
                         Nothing -> false
               else false
        Nothing -> false
    directValLocal argExpr = do
      v <- localVarName argExpr
      guard (not (Map.member v reuseContext.scalarizedRecExitVars))
      if Set.member v reuseContext.borrowedRefValVars then pure v
      else do
        vTy <- Map.lookup v bound
        guard (codegenExprTypeWithValueEnums valueEnums modNameStr false vTy == "crate::UnknownType")
        guard (not (Set.member v reuseContext.borrowedStrVars))
        guard (not (Set.member v reuseContext.stackStrVars))
        guard (not (Set.member v reuseContext.borrowedAdtVars))
        guard (not (Set.member v reuseContext.borrowedRcAdtVars))
        guard (not (Map.member v reuseContext.unboxedVars))
        guard (not (Map.member v reuseContext.unboxedRecStateVars))
        guard (not (Map.member v reuseContext.directRecPtrVars))
        guard (not (Map.member v reuseContext.scalarizedRecExitVars))
        guard (not (Map.member v reuseContext.deferredDirectEffVars))
        guard (not (Map.member v reuseContext.hoParamVars))
        guard (not (Map.member v reuseContext.snocVecParams))
        guard (not (Map.member v reuseContext.snocStrParams))
        guard (not (Map.member v reuseContext.worklistTupleParams))
        guard (not (Map.member v reuseContext.linearLoopMaps))
        guard (not (Map.member v reuseContext.flatMapVars))
        guard (not (Map.member v reuseContext.stackListParams))
        guard (not (Map.member v reuseContext.twoListQueues))
        guard (not (Map.member v reuseContext.intSTArrVars))
        guard (not (Set.member v reuseContext.sliceOnlyIntVars))
        pure ("&" <> v)
    argIdxs = Array.range 0 (Array.length argsArray - 1)
    tcoEvalOrder = case tcoLoopParams of
      Just lp
        | Array.all (\i -> not (skipOwnedArg i) || isInvariantTcoArg lp i) argIdxs ->
            let
              isDeferrableMove i =
                not (isInvariantTcoArg lp i) && case Array.index argsArray i >>= localVarName of
                  Just v
                    | not (Set.member v invariantTcoVars)
                    , not (Set.member v alive) ->
                        Array.any (\j -> j > i && maybe false (Set.member v) (Array.index effectiveArgsFree j)) argIdxs
                  _ -> false
              nonDef = Array.filter (not <<< isDeferrableMove) argIdxs
              def = Array.filter isDeferrableMove argIdxs
            in nonDef <> def
      _ -> argIdxs
    laterIdxsAfter i = case Array.findIndex (_ == i) tcoEvalOrder of
      Just pos -> Array.drop (pos + 1) tcoEvalOrder
      Nothing -> Array.drop (i + 1) argIdxs
    argsCodeAndTyArray = Array.mapWithIndex (\i arg ->
      if skipOwnedArg i then Tuple Any ""
      else
        let laterIdxs = laterIdxsAfter i
            earlierBorrowedFree = Array.mapMaybe (\j -> if j < i && skipOwnedArg j then Array.index effectiveArgsFree j else Nothing) argIdxs
            subsequentArgsFree = Array.mapMaybe (\j -> Array.index effectiveArgsFree j) laterIdxs <> earlierBorrowedFree
            laterArgsArr = Array.mapMaybe (\j -> Array.index argsArray j) laterIdxs
            aliveForArg0 = Set.union invariantTcoVars (Set.union borrowedFnVars (Set.union alive (Array.foldl Set.union Set.empty subsequentArgsFree)))
            disjointTup = disjointTupleMoveVars valueEnums modNameStr reuseContext.unboxedVars (Set.union invariantTcoVars (Set.union borrowedFnVars alive)) arg laterArgsArr
            aliveForArg = Set.difference aliveForArg0 disjointTup
            expectedArgTy =
              let baseExp = fromMaybe Any (Array.index calleeDefArgs i)
              in if unwrapType baseExp /= Any then baseExp
                 else case tcoLoopParams >>= \lp -> Array.index lp i of
                   Just pNm -> fromMaybe Any (Map.lookup (sanitizeIdent pNm) bound)
                   Nothing -> Any
        in case stripCodegenWrappers arg, stripCodegenWrappers fn of
          NeutralExpr PrimUndefined, NeutralExpr (Accessor _ (GetProp _)) -> Tuple Any "purust_core::Value::Unit"
          _, _ -> case tcoLoopParams >>= \lp -> Array.index lp i >>= \pn -> Map.lookup (sanitizeIdent pn) reuseContext.unboxedVars of
            Just targetUk ->
              case localVarName arg >>= \aNm -> Map.lookup aNm reuseContext.unboxedVars <#> Tuple aNm of
                Just (Tuple aNm srcUk) ->
                  let vIdent = unboxedVarRustIdent aNm srcUk
                      rawA = if Set.member aNm aliveForArg then vIdent <> ".clone()" else vIdent
                  in Tuple expectedArgTy (if srcUk == targetUk then rawA else convertUnboxedRet reuseContext.typedRecordLayouts renames valueEnums globalClassFields modNameStr srcUk targetUk rawA)
                Nothing ->
                  let uCode = emitExpr renames valueEnums modNameStr allZeroArity (argBaseCtx { targetUnboxedRet = Just targetUk }) (argLoopContext mbLoop) aritiesMap globalClassFields bound aliveForArg false arg
                  in Tuple expectedArgTy uCode
            Nothing -> case tryEmitAdaptedAbsWithLoop emitExpr renames valueEnums modNameStr allZeroArity reuseContext (argLoopContext mbLoop) aritiesMap globalClassFields bound aliveForArg expectedArgTy arg of
              Just adaptedCode -> Tuple expectedArgTy adaptedCode
              Nothing -> case emitUnboxedVarAs renames valueEnums modNameStr globalClassFields reuseContext.unboxedVars aliveForArg expectedArgTy arg of
                Just uArgCode -> Tuple expectedArgTy uArgCode
                Nothing ->
                  let argTy = inferTypeExpr modNameStr aritiesMap globalClassFields bound arg
                      argCode = emitExpr renames valueEnums modNameStr allZeroArity argBaseCtx (argLoopContext mbLoop) aritiesMap globalClassFields bound aliveForArg false arg
                  in Tuple argTy argCode
    ) argsArray
    argsCodeArray = map (\(Tuple _ c) -> c) argsCodeAndTyArray
    argTypeAt idx = maybe Any (\(Tuple ty _) -> ty) (Array.index argsCodeAndTyArray idx)
    buildCall :: ExprType -> String -> Int -> Tuple ExprType String
    buildCall accTy accCode idx = if idx >= Array.length argsCodeArray then Tuple accTy accCode else
      case unwrapType accTy of
        Func argTys retTy ->
          let arity = Array.length argTys
          in if arity > 0 && arity <= maxNativeFunctionArity then
               let availableArgsCount = Array.length argsCodeArray - idx
               in if availableArgsCount >= arity then
                    let boxedArgs = Array.mapWithIndex (\i argCode -> boxUnbox renames valueEnums globalClassFields modNameStr (fromMaybe Any (Array.index argTys i)) (argTypeAt (idx + i)) argCode) (Array.slice idx (idx + arity) argsCodeArray)
                    in buildCall retTy ("(" <> accCode <> ").invoke(" <> String.joinWith ", " boxedArgs <> ")") (idx + arity)
                  else
                    let missingCount = arity - availableArgsCount
                        passedArgs = Array.slice idx (Array.length argsCodeArray) argsCodeArray
                        boxedPassedArgs = Array.mapWithIndex (\i argCode -> boxUnbox renames valueEnums globalClassFields modNameStr (fromMaybe Any (Array.index argTys i)) (argTypeAt (idx + i)) argCode) passedArgs
                        etaArgs = Array.mapWithIndex (\i _ -> "eta_" <> show i) (Array.replicate missingCount unit)
                        evalArgs = Array.mapWithIndex (\i _ -> "eval_arg_" <> show i) passedArgs
                        letArgsCode = Array.mapWithIndex (\i boxedArg -> "        let mut eval_arg_" <> show i <> " = " <> boxedArg <> ";\n") boxedPassedArgs
                        missingEtasTypes = Array.drop availableArgsCount argTys
                        innerCall = "(_fn_eval).invoke(" <> String.joinWith ", " (evalArgs <> etaArgs) <> ")"
                        etaArgsDecl = String.joinWith ", " (Array.mapWithIndex (\i eta -> "mut " <> eta <> ": " <> codegenExprTypeWithValueEnums valueEnums modNameStr false (fromMaybe Any (Array.index missingEtasTypes i))) etaArgs)
                        retTyStr = codegenExprTypeWithValueEnums valueEnums modNameStr true retTy
                        clonesCode = String.joinWith "" (map (\arg -> "    let mut " <> arg <> " = " <> arg <> ".clone();\n") evalArgs)
                        closureCode = "purust_core::Func" <> show missingCount <> "::Shared(std::rc::Rc::new(move |" <> etaArgsDecl <> "| -> " <> retTyStr <> " {\n" <> clonesCode <> "    " <> innerCall <> "\n}))"
                    in Tuple (Func missingEtasTypes retTy) ("{\n        let _fn_eval = (" <> accCode <> ");\n" <> String.joinWith "" letArgsCode <> "    " <> closureCode <> "\n}")
             else
               buildCall Any ("(" <> accCode <> ").call_func1(" <> boxUnbox renames valueEnums globalClassFields modNameStr Any (argTypeAt idx) (fromMaybe "" (Array.index argsCodeArray idx)) <> ")") (idx + 1)
        ADT _ fqn typeArgs | Just fnArity <- uncurriedFnArity fqn typeArgs, Array.length argsCodeArray - idx >= fnArity ->
          let boxedArgs = Array.mapWithIndex (\i argCode -> boxUnbox renames valueEnums globalClassFields modNameStr Any (argTypeAt (idx + i)) argCode) (Array.slice idx (idx + fnArity) argsCodeArray)
          in buildCall Any ("(" <> accCode <> ").call_func" <> show fnArity <> "(" <> String.joinWith ", " boxedArgs <> ")") (idx + fnArity)
        _ | isUncurried && idx == 0 && Array.length argsCodeArray > 0 && Array.length argsCodeArray <= maxNativeFunctionArity ->
          let fnArity = Array.length argsCodeArray
              boxedArgs = Array.mapWithIndex (\i argCode -> boxUnbox renames valueEnums globalClassFields modNameStr Any (argTypeAt i) argCode) argsCodeArray
          in buildCall Any ("(" <> accCode <> ").call_func" <> show fnArity <> "(" <> String.joinWith ", " boxedArgs <> ")") fnArity
        _ ->
          let rem = min maxNativeFunctionArity (Array.length argsCodeArray - idx)
              boxedArgs = Array.mapWithIndex (\i argCode -> boxUnbox renames valueEnums globalClassFields modNameStr Any (argTypeAt (idx + i)) argCode) (Array.slice idx (idx + rem) argsCodeArray)
          in buildCall Any ("(" <> accCode <> ").call_func" <> show rem <> "(" <> String.joinWith ", " boxedArgs <> ")") (idx + rem)
    m = Array.length argsArray
    tcoEnv = { emitExpr, renames, valueEnums, modNameStr, allZeroArity, reuseContext, argBaseCtx, mbLoop, aritiesMap, globalClassFields, bound, alive, borrowEnv, argsArray, argsCodeArray, argTypeAt, effectiveArgsFree, invariantTcoVars, borrowedFnVars, isInvariantTcoArg }
    isAnyTcoCall = isJust tcoLoopParams
    specialEnv = { emitExpr, renames, valueEnums, modNameStr, allZeroArity, reuseContext, argBaseCtx, targetUnboxed, mbLoop, aritiesMap, globalClassFields, bound, alive, invariantTcoVars, appTy, fn, argsArray, argsCodeArray, argsFree: effectiveArgsFree, argTypeAt, borrowEnv, directValLocal, lookupArity, isAnyTcoCall, isRoStrMapCall: isJust roStrMapMatch }
    emitTcoJump lp =
      let tempsArr = emitTcoTemps tcoEnv lp
          tempsStr = String.joinWith "" (Array.mapMaybe (\i -> Array.index tempsArr i) tcoEvalOrder)
          assignsStr = String.joinWith "" (emitTcoAssigns tcoEnv lp)
          contStmt = case reuseContext.countedLoopBounds of
            Just _ -> "continue;"
            Nothing -> case reuseContext.altFailJoin of
              Just aj -> "continue " <> aj.loopLabel <> ";"
              Nothing -> maybe "continue;" (\lbl -> "continue " <> lbl <> ";") reuseContext.tcoLoopLabel
      in if tempsStr == "" && assignsStr == "" then contStmt else "{\n" <> tempsStr <> assignsStr <> "        " <> contStmt <> "\n    }"
    emitPlainResult _ =
      let isTco = isJust tcoLoopParams && maybe false (\l -> mbFnName == Just l.name) mbLoop
      in case dictionaryResult, Array.head argsArray, Array.head argsCodeArray of
        Just result, Just _, Just code -> boxUnbox renames valueEnums globalClassFields modNameStr result (argTypeAt 0) code
        _, _, _ ->
          if isTco then case tcoLoopParams of
            Just lp -> emitTcoJump lp
            _ -> ""
          else case getInner fn of
            NeutralExpr (Var (Qualified mbMod (Ident name))) ->
              let modPrefix = case mbMod of
                    Just (ModuleName mn) -> String.replaceAll (Pattern ".") (Replacement "_") mn <> "_"
                    Nothing -> String.replaceAll (Pattern ".") (Replacement "_") modNameStr <> "_"
                  fullName = modPrefix <> sanitizeIdent name
              in if fullName == "Data_Eq_eqInt" && m == 2 then "purust_core::mk_bool((" <> fromMaybe "" (Array.index argsCodeArray 0) <> ").init_int.unwrap() == (" <> fromMaybe "" (Array.index argsCodeArray 1) <> ").init_int.unwrap())"
                 else if fullName == "Data_Semiring_addInt" && m == 2 then "purust_core::mk_int((" <> fromMaybe "" (Array.index argsCodeArray 0) <> ").init_int.unwrap() + (" <> fromMaybe "" (Array.index argsCodeArray 1) <> ").init_int.unwrap())"
                 else if fullName == "Data_Ring_subInt" && m == 2 then "purust_core::mk_int((" <> fromMaybe "" (Array.index argsCodeArray 0) <> ").init_int.unwrap() - (" <> fromMaybe "" (Array.index argsCodeArray 1) <> ").init_int.unwrap())"
                 else if fullName == "Data_Semiring_mulInt" && m == 2 then "purust_core::mk_int((" <> fromMaybe "" (Array.index argsCodeArray 0) <> ").init_int.unwrap() * (" <> fromMaybe "" (Array.index argsCodeArray 1) <> ").init_int.unwrap())"
                 else if fullName == "Data_Ord_lessThanInt" && m == 2 then "purust_core::mk_bool((" <> fromMaybe "" (Array.index argsCodeArray 0) <> ").init_int.unwrap() < (" <> fromMaybe "" (Array.index argsCodeArray 1) <> ").init_int.unwrap())"
                 else if fullName == "Data_Ord_greaterThanInt" && m == 2 then "purust_core::mk_bool((" <> fromMaybe "" (Array.index argsCodeArray 0) <> ").init_int.unwrap() > (" <> fromMaybe "" (Array.index argsCodeArray 1) <> ").init_int.unwrap())"
                 else if isJust tcoLoopParams && maybe false (\l -> fullName == l.name) mbLoop then
                   case tcoLoopParams of
                     Just lp -> emitTcoJump lp
                     _ -> ""
                 else if Map.member (if fullName == "main" then "main" else fullName) aritiesMap then
                   emitTopLevelCall fullName
                 else
                   case buildCall (inferTypeExpr modNameStr aritiesMap globalClassFields bound fn) (emitFnCode unit) 0 of Tuple actualTy callCode -> boxUnbox renames valueEnums globalClassFields modNameStr appTy actualTy callCode
            _ -> case directDictMethod of
              Just { accTy } -> case buildCall accTy (emitFnCode unit) 0 of Tuple actualTy callCode -> boxUnbox renames valueEnums globalClassFields modNameStr appTy actualTy callCode
              Nothing -> case directTypedFunc of
                Just { innerTy } -> case buildCall innerTy (emitFnCode unit) 0 of Tuple actualTy callCode -> boxUnbox renames valueEnums globalClassFields modNameStr appTy actualTy callCode
                Nothing -> case directDynamicFn of
                  Just { arity } ->
                    let boxedAnyArgs = Array.mapWithIndex (\i argCode -> boxUnbox renames valueEnums globalClassFields modNameStr Any (argTypeAt i) argCode) (Array.slice 0 arity argsCodeArray)
                        directCall = "(" <> emitFnCode unit <> ").call_func" <> show arity <> "(" <> String.joinWith ", " boxedAnyArgs <> ")"
                    in case buildCall Any directCall arity of Tuple actualTy callCode -> boxUnbox renames valueEnums globalClassFields modNameStr appTy actualTy callCode
                  Nothing -> case buildCall (inferTypeExpr modNameStr aritiesMap globalClassFields bound fn) (emitFnCode unit) 0 of Tuple actualTy callCode -> boxUnbox renames valueEnums globalClassFields modNameStr appTy actualTy callCode
    emitTopLevelCall fullName =
      let n = lookupArity fullName
          fnTy = fromMaybe Any (Map.lookup (if fullName == "main" then "main" else fullName) aritiesMap)
          expectedArgTys = extractAllArgTypes fnTy
          boxedArgs = Array.mapWithIndex (\i argCode -> boxUnbox renames valueEnums globalClassFields modNameStr (fromMaybe Any (Array.index expectedArgTys i)) (argTypeAt i) argCode) argsCodeArray
      in if n == 0 then
           case buildCall (inferTypeExpr modNameStr aritiesMap globalClassFields bound fn) (emitFnCode unit) 0 of Tuple actualTy callCode -> boxUnbox renames valueEnums globalClassFields modNameStr appTy actualTy callCode
         else if m == n then
           emitSaturatedTopCall fullName fnTy boxedArgs
         else if m < n then
           let missingCount = n - m
               etaArgs = Array.mapWithIndex (\i _ -> "eta_" <> show i) (Array.replicate missingCount unit)
               evalArgs = Array.mapWithIndex (\i _ -> "eval_arg_" <> show i) argsCodeArray
               letArgsCode = Array.mapWithIndex (\i boxedArg -> "        let mut eval_arg_" <> show i <> " = " <> boxedArg <> ";\n") boxedArgs
               missingEtasTypes = Array.drop m expectedArgTys
               retTy = extractFinalRetType fnTy
               etaTypeStrs = map (codegenExprTypeWithValueEnums valueEnums modNameStr false) missingEtasTypes
               etaArgsDecl = String.joinWith ", " (Array.zipWith (\eta tyStr -> "mut " <> eta <> ": " <> tyStr) etaArgs etaTypeStrs)
               retTyStr = codegenExprTypeWithValueEnums valueEnums modNameStr true retTy
               allPassedUnit = Array.all (\t -> unwrapType t == Unit) (Array.take m expectedArgTys)
                 && Array.all (\a -> case stripCodegenWrappers a of
                   NeutralExpr (Var (Qualified _ (Ident "unit"))) -> true
                   NeutralExpr PrimUndefined -> true
                   _ -> false) argsArray
               blockCode =
                 if allPassedUnit && missingCount > 0 && missingCount <= maxNativeFunctionArity then
                   "purust_core::Func" <> show missingCount <> "::Static(|" <> etaArgsDecl <> "| -> " <> retTyStr <> " {\n    " <> fullName <> "(" <> String.joinWith ", " (Array.replicate m "()" <> etaArgs) <> ")\n} as fn(" <> String.joinWith ", " etaTypeStrs <> ") -> " <> retTyStr <> ")"
                 else
                   let clonesCode = String.joinWith "" (map (\arg -> "    let mut " <> arg <> " = " <> arg <> ".clone();\n") evalArgs)
                       closureCode = "purust_core::Func" <> show missingCount <> "::Shared(std::rc::Rc::new(move |" <> etaArgsDecl <> "| -> " <> retTyStr <> " {\n" <> clonesCode <> "    " <> fullName <> "(" <> String.joinWith ", " (evalArgs <> etaArgs) <> ")\n}))"
                   in "{\n" <> String.joinWith "" letArgsCode <> "    " <> closureCode <> "\n}"
           in boxUnbox renames valueEnums globalClassFields modNameStr appTy (Func missingEtasTypes retTy) blockCode
         else
           let baseCall = fullName <> "(" <> String.joinWith ", " (Array.take n boxedArgs) <> ")"
           in case buildCall (extractFinalRetType fnTy) baseCall n of Tuple actualTy callCode -> boxUnbox renames valueEnums globalClassFields modNameStr appTy actualTy callCode
    emitSaturatedTopCall fullName fnTy boxedArgs =
      let buildRoArgs ro mapRefExpr =
            let sIdxs = fromMaybe Set.empty (Map.lookup fullName reuseContext.strBorrowFns)
            in Array.mapWithIndex (\i bArg ->
              if i == ro.paramIdx then mapRefExpr
              else if Set.member i sIdxs then
                maybe bArg (\argExpr -> emitBorrowedStrArg borrowEnv true argExpr (Set.union alive (Array.foldl Set.union Set.empty (Array.drop (i + 1) argsFree)))) (Array.index argsArray i)
              else bArg) boxedArgs
          mbRoStrArgs = do
            ro <- Map.lookup fullName reuseContext.roStrMapFns
            mapArg <- Array.index argsArray ro.paramIdx
            mNm <- localVarName mapArg
            lm <- Map.lookup mNm reuseContext.linearLoopMaps
            guard (lm.kind == LinearRoStrHashMap)
            pure (buildRoArgs ro ("&" <> lm.varName))
          mbRoStrSetArrCall = do
            ro <- Map.lookup fullName reuseContext.roStrMapFns
            mapArg <- Array.index argsArray ro.paramIdx
            arrE <- case stripCodegenWrappers mapArg of
              NeutralExpr (App sFn sArgs) -> case MapIntrinsics.matchMapIntrinsicCall modNameStr reuseContext.localOrdKinds true true sFn (NonEmptyArray.toArray sArgs) of
                Just (SetFromFoldableArray { keyKind: Just OrdString, arr }) -> Just arr
                _ -> Nothing
              NeutralExpr (UncurriedApp sFn sArgs) -> case MapIntrinsics.matchMapIntrinsicCall modNameStr reuseContext.localOrdKinds true true sFn sArgs of
                Just (SetFromFoldableArray { keyKind: Just OrdString, arr }) -> Just arr
                _ -> Nothing
              _ -> Nothing
            let aAlive = Set.union alive (Array.foldl Set.union Set.empty (Array.drop (ro.paramIdx + 1) argsFree))
                arrRaw = emitExpr renames valueEnums modNameStr allZeroArity argBaseCtx (argLoopContext mbLoop) aritiesMap globalClassFields bound aAlive false arrE
                arrCode = boxUnbox renames valueEnums globalClassFields modNameStr Any (inferTypeExpr modNameStr aritiesMap globalClassFields bound arrE) arrRaw
                mapPfx = if modNameStr == "Data_Map_Internal" then "crate::" else "Purs_Data_Map_Internal::"
                callWithHm = fullName <> "__ro_strmap(" <> String.joinWith ", " (buildRoArgs ro "&__ro_hm") <> ")"
            pure ("{ let __ro_arr = " <> arrCode <> "; if let std::option::Option::Some(__ro_sl) = __ro_arr.boxed_array_slice_now() { let __ro_hm = " <> mapPfx <> "__PurustRoStrHashMap::from_str_slice(__ro_sl); " <> callWithHm <> " } else { let __ro_fb = " <> mapPfx <> "__purust_set_from_array_str(&__ro_arr); let __ro_hm = " <> mapPfx <> "__PurustRoStrHashMap::from_map(__ro_fb.as_ref()); " <> callWithHm <> " } }")
          knownAsciiForIdx i = Array.index argsArray i >>= \argE -> case localVarName argE of
            Just nm | Just av <- Map.lookup nm reuseContext.knownAsciiStrVars -> Just av
            Just nm | not (Set.member nm reuseContext.borrowedStrVars) && not (Set.member nm reuseContext.stackStrVars) && not (Map.member nm reuseContext.packedStr7Vars) && not (Set.member nm reuseContext.stackStrAccParams) && not (Map.member nm reuseContext.unboxedVars) && map unwrapType (Map.lookup nm bound) == Just String ->
              Just ("(" <> nm <> ").is_ascii_fast()")
            Just nm | not (Set.member nm reuseContext.borrowedStrVars) && not (Set.member nm reuseContext.stackStrVars) && not (Map.member nm reuseContext.unboxedVars) && map (codegenExprTypeWithValueEnums valueEnums modNameStr false) (Map.lookup nm bound) == Just "crate::UnknownType" ->
              Just ("(" <> nm <> ").str_is_ascii_fast()")
            _ -> case stripCodegenWrappers argE of
              NeutralExpr (Let mbId lvl lVal lBody)
                | Just (OptArrayIndex arrE _) <- matchFusedOptCall modNameStr lVal
                , Just arrNm <- localVarName arrE
                , Map.lookup arrNm reuseContext.unboxedVars == Just UnboxedStrArray
                , Just br <- extractFusedPeekBranch (fromMaybe ("lvl_" <> show (unwrap lvl)) (map (\(Ident n') -> sanitizeIdent n') mbId)) "__purust_opt_sb" lBody
                , localVarName br.justArm == Just "__purust_opt_sb"
                , NeutralExpr (Lit (LitString defStr)) <- stripCodegenWrappers br.nothingArm ->
                    Just ("(" <> arrNm <> ".is_ascii() && " <> rustStrLiteral defStr <> ".is_ascii())")
              _ -> Nothing
      in firstLazyOr
        [ \_ -> tryEmitSpineFusedCall emitExpr renames valueEnums modNameStr allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound alive appTy fullName fnTy argsArray boxedArgs argsFree
        , \_ -> case reuseContext.targetArrayPush of
            Just (YieldStr cbExpr) | Set.member fullName reuseContext.roStrMapForeachStrFns ->
              map (\roArgs -> fullName <> "__ro_strmap_foreach_str(" <> String.joinWith ", " roArgs <> ", " <> cbExpr <> ")") mbRoStrArgs
            _ -> Nothing
        , \_ -> map (\roCall -> boxUnbox renames valueEnums globalClassFields modNameStr appTy (extractFinalRetType fnTy) roCall)
            (case mbRoStrArgs of
              Just roArgs -> Just (fullName <> "__ro_strmap(" <> String.joinWith ", " roArgs <> ")")
              Nothing -> mbRoStrSetArrCall)
        , \_ -> case Map.lookup fullName reuseContext.strBorrowFns of
            Just sIdxs ->
              let sArgs = Array.mapWithIndex (\i bArg -> if Set.member i sIdxs then maybe bArg (\argExpr -> emitBorrowedStrArg borrowEnv true argExpr (Set.union alive (Array.foldl Set.union Set.empty (Array.drop (i + 1) argsFree)))) (Array.index argsArray i) else bArg) boxedArgs
                  isConstAsciiExpr s = s == "true" || s == "false" || String.indexOf (Pattern "__PURUST_ASCII_") s == Just 0
                  sborrowCall = case Map.lookup fullName reuseContext.sborrowAsciiFns of
                    Just [ i0 ] | Just av <- knownAsciiForIdx i0 ->
                      if isConstAsciiExpr av then
                        fullName <> "__sborrow_ascii::<" <> av <> ">(" <> String.joinWith ", " sArgs <> ")"
                      else
                        let pList = String.joinWith ", " (Array.mapWithIndex (\i _ -> "__purust_cg_a_" <> show i <> (if i == i0 then ": &str" else "")) sArgs)
                            aList = String.joinWith ", " (Array.mapWithIndex (\i _ -> "__purust_cg_a_" <> show i) sArgs)
                        in "((|__purust_cg_asc: bool, " <> pList <> "| if __purust_cg_asc { " <> fullName <> "__sborrow_ascii::<true>(" <> aList <> ") } else { " <> fullName <> "__sborrow_ascii::<false>(" <> aList <> ") })(" <> av <> ", " <> String.joinWith ", " sArgs <> "))"
                    Just aIdxs | not (Array.null aIdxs), Just knownAsciis <- traverse knownAsciiForIdx aIdxs ->
                      fullName <> "__sborrow_ascii(" <> String.joinWith ", " (sArgs <> knownAsciis) <> ")"
                    _ -> fullName <> "__sborrow(" <> String.joinWith ", " sArgs <> ")"
              in Just (boxUnbox renames valueEnums globalClassFields modNameStr appTy (extractFinalRetType fnTy) sborrowCall)
            Nothing -> Nothing
        , \_ -> case Map.lookup fullName reuseContext.adtBorrowFns of
            Just ab | useAdtBorrowAtCall borrowEnv (codegenExprTypeWithValueEnums valueEnums modNameStr true (extractFinalRetType fnTy) == ab.adtRepr) ab ab.paramIdx ->
              let aArgs = Array.mapWithIndex (\i bArg -> if i == ab.paramIdx then maybe bArg (\argExpr -> emitBorrowedAdtArg borrowEnv ab argExpr (Set.union alive (Array.foldl Set.union Set.empty (Array.drop (i + 1) argsFree)))) (Array.index argsArray i) else bArg) boxedArgs
                  abSuffix = if Set.member fullName reuseContext.exportedPborrowFns then "__pborrow" else "__aborrow"
              in Just (boxUnbox renames valueEnums globalClassFields modNameStr appTy (extractFinalRetType fnTy) (fullName <> abSuffix <> "(" <> String.joinWith ", " aArgs <> ")"))
            _ -> Nothing
        , \_ -> case Map.lookup fullName reuseContext.valBorrowFns of
            Just vIdxs ->
              let vArgs = Array.mapWithIndex (\i bArg ->
                    if Set.member i vIdxs then
                      case Array.index argsArray i >>= directVborrowArg borrowEnv fullName i of
                        Just refE -> refE
                        Nothing -> "&(" <> bArg <> ")"
                    else bArg) boxedArgs
                  mbSlArgs = Map.lookup fullName reuseContext.sliceForwardFns >>= \slParams ->
                    traverse (\sp ->
                      Array.index argsArray sp.paramIdx >>= localVarName >>= \nm ->
                        Map.lookup nm (if sp.isNum then reuseContext.numArraySliceVars else reuseContext.intArraySliceVars)
                    ) slParams
                  vCall = case mbSlArgs of
                    Just slArgs ->
                      let slRaw = fullName <> "__sl(" <> String.joinWith ", " (vArgs <> slArgs) <> ")"
                      in case Map.lookup fullName reuseContext.unboxedRetFns of
                        Just urk -> boxUnboxedRet reuseContext.typedRecordLayouts renames valueEnums globalClassFields modNameStr urk slRaw
                        Nothing -> slRaw
                    Nothing -> fullName <> "__vborrow(" <> String.joinWith ", " vArgs <> ")"
              in Just (boxUnbox renames valueEnums globalClassFields modNameStr appTy (extractFinalRetType fnTy) vCall)
            Nothing -> Nothing
        , \_ -> case Map.lookup fullName reuseContext.ffiPborrowFns of
            Just pIdxs ->
              let pArgs = Array.mapWithIndex (\i bArg ->
                    if Set.member i pIdxs then
                      case Array.index argsArray i >>= directPborrowArg borrowEnv fullName i of
                        Just refExpr -> refExpr
                        Nothing -> "&(" <> bArg <> ")"
                    else bArg) boxedArgs
              in Just (boxUnbox renames valueEnums globalClassFields modNameStr appTy (extractFinalRetType fnTy) (fullName <> "__pborrow(" <> String.joinWith ", " pArgs <> ")"))
            Nothing -> Nothing
        , \_ -> if fullName == "Data_String_Common_split" && m == 2 then case argsArray of
            [ patE, sE ] ->
              Just (boxUnbox renames valueEnums globalClassFields modNameStr appTy Any ("purust_core::str_split_ref(" <> emitBorrowedStrArg borrowEnv true patE (Set.union alive (freeVariables sE)) <> ", " <> emitBorrowedStrArg borrowEnv true sE alive <> ")"))
            _ -> Nothing
          else Nothing
        ] (\_ -> boxUnbox renames valueEnums globalClassFields modNameStr appTy (extractFinalRetType fnTy) (fullName <> "(" <> String.joinWith ", " boxedArgs <> ")"))
    tryEmitScopedTopCall _ =
      if isAnyTcoCall then Nothing
      else case reuseContext.activeScopedEnv, directCallName modNameStr fn of
        Just ase, Just fullName | not ase.isArena && fullName == ase.fnName && m == lookupArity fullName ->
          case Array.index argsArray ase.envIdx >>= extractScopedInsertChain modNameStr reuseContext.localOrdKinds ase.keyKind ase.envParam of
            Nothing -> Nothing
            Just inserts ->
              let fnTy = fromMaybe Any (Map.lookup fullName aritiesMap)
                  expectedArgTys = extractAllArgTypes fnTy
                  retTy = extractFinalRetType fnTy
                  mbAb = Map.lookup fullName reuseContext.adtBorrowFns
                  mapPrefix = if modNameStr == "Data_Map_Internal" then "crate::" else "Purs_Data_Map_Internal::"
                  nonEnvRendered = Array.catMaybes $ Array.mapWithIndex (\i argExpr ->
                    if i == ase.envIdx then Nothing
                    else
                      let aAlive = Set.union alive (Array.foldl Set.union Set.empty (Array.drop (i + 1) argsFree))
                          expTy = fromMaybe Any (Array.index expectedArgTys i)
                          code = case mbAb of
                            Just ab | i == ab.paramIdx && not ab.rcBorrow -> emitBorrowedAdtArg borrowEnv ab argExpr aAlive
                            _ ->
                              let raw = emitExpr renames valueEnums modNameStr allZeroArity argBaseCtx (argLoopContext mbLoop) aritiesMap globalClassFields bound aAlive false argExpr
                                  actTy = inferTypeExpr modNameStr aritiesMap globalClassFields bound argExpr
                              in boxUnbox renames valueEnums globalClassFields modNameStr expTy actTy raw
                      in Just (Tuple i code)
                  ) argsArray
                  rawCall =
                    if Array.null inserts then
                      fullName <> "__scoped(" <> String.joinWith ", " (Array.snoc (map (\(Tuple _ c) -> c) nonEnvRendered) ase.seVar) <> ")"
                    else
                      let envRestFree = Array.foldl Set.union Set.empty (Array.drop (ase.envIdx + 1) argsFree)
                          insDecls = String.joinWith "" $ Array.mapWithIndex (\j ins ->
                            let afterIns = Array.foldl (\s x -> Set.union s (Set.union (freeVariables x.key) (freeVariables x.val))) Set.empty (Array.drop (j + 1) inserts)
                                vAlive = Set.union alive (Set.union envRestFree afterIns)
                                kAlive = Set.union vAlive (freeVariables ins.val)
                                kBind = case ase.keyKind of
                                  ScopedKeyString -> "let __se_k_" <> show j <> " = " <> mapPrefix <> "__PurustScopedKey::from_str(" <> emitBorrowedStrArg borrowEnv true ins.key kAlive <> "); "
                                  ScopedKeyInt ->
                                    let kRaw = emitExpr renames valueEnums modNameStr allZeroArity argBaseCtx (argLoopContext mbLoop) aritiesMap globalClassFields bound kAlive false ins.key
                                        kConv = boxUnbox renames valueEnums globalClassFields modNameStr Int (inferTypeExpr modNameStr aritiesMap globalClassFields bound ins.key) kRaw
                                    in "let __se_k_" <> show j <> ": i64 = " <> kConv <> "; "
                                vRaw = emitExpr renames valueEnums modNameStr allZeroArity argBaseCtx (argLoopContext mbLoop) aritiesMap globalClassFields bound vAlive false ins.val
                                vTy = inferTypeExpr modNameStr aritiesMap globalClassFields bound ins.val
                                vConv = boxUnbox renames valueEnums globalClassFields modNameStr (scopedEnvValExprType ase.valKind) vTy vRaw
                            in kBind <> "let __se_v_" <> show j <> " = " <> vConv <> "; "
                          ) inserts
                          argBinds = String.joinWith "" (map (\(Tuple i c) -> "let __se_a_" <> show i <> " = " <> c <> "; ") nonEnvRendered)
                          argVars = map (\(Tuple i _) -> "__se_a_" <> show i) nonEnvRendered
                          pushStmts = String.joinWith "" (Array.mapWithIndex (\j _ -> ase.seVar <> ".push_key(__se_k_" <> show j <> ", __se_v_" <> show j <> "); ") inserts)
                      in "{ " <> insDecls <> argBinds <> "let __se_cm = " <> ase.seVar <> ".mark(); " <> pushStmts <> "let __se_r = " <> fullName <> "__scoped(" <> String.joinWith ", " (Array.snoc argVars ase.seVar) <> "); " <> ase.seVar <> ".truncate(__se_cm); __se_r }"
              in Just (boxUnbox renames valueEnums globalClassFields modNameStr appTy retTy rawCall)
        _, _ -> Nothing
   in firstLazyOr
    [ \_ -> map (\(Tuple actualTy c) -> wrapTargetBoxed (boxUnbox renames valueEnums globalClassFields modNameStr appTy actualTy c))
        (typedTraversalCall emitExpr renames valueEnums modNameStr allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound alive argsArray argsCodeArray fn)
    , \_ -> map (\(Tuple actualTy c) -> wrapTargetBoxed (boxUnbox renames valueEnums globalClassFields modNameStr appTy actualTy c))
        (tryEmitHoParamVarCall specialEnv)
    , \_ -> map (\(Tuple actualTy directCode) ->
        case mbFnName >>= \n -> Map.lookup n reuseContext.unboxedLocalRecs of
          Just lk -> case targetUnboxed of
            Just uk -> convertUnboxedRet reuseContext.typedRecordLayouts renames valueEnums globalClassFields modNameStr lk uk directCode
            Nothing -> boxUnbox renames valueEnums globalClassFields modNameStr appTy actualTy (boxUnboxedRet reuseContext.typedRecordLayouts renames valueEnums globalClassFields modNameStr lk directCode)
          Nothing -> wrapTargetBoxed (boxUnbox renames valueEnums globalClassFields modNameStr appTy actualTy directCode)
      ) (tryEmitDirectLocalCall tcoEnv mbFnName)
    , \_ -> tryEmitDirectUrecTopCall specialEnv
    , \_ -> tryEmitDirectTcoRecValCall specialEnv
    , \_ -> if isAnyTcoCall || reuseContext.devMode then Nothing else
        map (\res -> case res.retStruct of
          Just sn ->
            if targetUnboxed == Just (UnboxedClosedRecord sn) then res.callCode
            else wrapTargetBoxed (boxUnbox renames valueEnums globalClassFields modNameStr appTy Any ("purust_core::" <> sn <> "::into_value(" <> res.callCode <> ")"))
          Nothing ->
            wrapTargetBoxed (boxUnbox renames valueEnums globalClassFields modNameStr appTy res.retType res.callCode)
        ) (tryEmitFlatRecCall { emitExpr, renames, valueEnums, currentMod: modNameStr, allZeroArity, reuseContext, boxCtx: argBaseCtx, mbLoop, aritiesMap, globalClassFields, bound, alive, targetUnboxed, forDirectLet: false } fn argsArray)
    , \_ -> tryEmitArenaTopCall { emitExpr, renames, valueEnums, modNameStr, allZeroArity, reuseContext, argBaseCtx, targetUnboxed, mbLoop, aritiesMap, globalClassFields, bound, alive, appTy, fn, argsArray, argsFree, borrowEnv, isAnyTcoCall }
    , tryEmitScopedTopCall
    , \_ -> tryEmitDirectUnboxedTopCall specialEnv
    , \_ -> tryEmitDirectHoTopCall specialEnv
    , \_ -> if isAnyTcoCall then Nothing else tryEmitParametricChurchDispatch emitExpr isUncurried renames valueEnums modNameStr allZeroArity callerReuseContext mbLoop aritiesMap globalClassFields bound alive appTy fn argsArray
    , \_ -> if isAnyTcoCall || isUncurried || reuseContext.devMode || isJust directDictMethod || m < 1 || m > maxNativeFunctionArity then Nothing else case stripCodegenWrappers fn of
        NeutralExpr (Accessor base (GetProp k))
          | Just baseNm <- localVarName base
          , isUnconvertedLocal operandType base
          , operandType base == "crate::UnknownType"
          , not (Set.member baseNm (Set.unions argsFree))
          , not (Map.member baseNm reuseContext.unboxedVars)
          , not (Map.member baseNm reuseContext.unboxedRecStateVars)
          , not (Map.member baseNm reuseContext.directRecPtrVars)
          , Just rec <- closedRecordStruct reuseContext.typedRecordLayouts renames reuseContext.knownRecordShapes (inferTypeExpr modNameStr aritiesMap globalClassFields bound base)
          , Set.member k rec.fieldSet
          , isNothing (lookupRecordFieldKind reuseContext.typedRecordLayouts rec.structName k)
          , isNothing (lookupRecordRefFieldKind reuseContext.typedRecordLayouts rec.structName k)
          , Array.length argsCodeArray == m ->
              let baseRef = if Set.member baseNm reuseContext.borrowedRefValVars then baseNm else "&" <> baseNm
                  argBinds = Array.mapWithIndex (\i aCode -> "let __rc_a" <> show i <> " = " <> boxUnbox renames valueEnums globalClassFields modNameStr Any (argTypeAt i) aCode <> "; ") argsCodeArray
                  argNames = String.joinWith ", " (Array.mapWithIndex (\i _ -> "__rc_a" <> show i) argsCodeArray)
                  fIdent = recordFieldIdent renames k
                  callExpr = "{ " <> String.joinWith "" argBinds <> "let __rb = " <> baseRef <> "; if let std::option::Option::Some(__rr) = purust_core::" <> rec.structName <> "::borrow_from_value(__rb) { __rr." <> fIdent <> ".as_ref().unwrap().call_func" <> show m <> "(" <> argNames <> ") } else { __rb.__purust_dyn_call_func" <> show m <> "(" <> show k <> ", " <> argNames <> ") } }"
              in Just (wrapTargetBoxed (boxUnbox renames valueEnums globalClassFields modNameStr appTy Any callExpr))
        _ -> Nothing
    ] (\_ -> let pr = emitPlainResult unit in if isAnyTcoCall then pr else wrapTargetBoxed pr)
