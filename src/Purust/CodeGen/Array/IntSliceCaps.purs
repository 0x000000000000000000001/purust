-- | General analysis for propagating hoisted `&[i32]`/`&[i64]` array slices across
-- | nested local `LetRec` groups and auto-unboxing private `LetRec` scalar record returns.
module Purust.CodeGen.Array.IntSliceCaps
  ( onlyUsedAsIntArraySlice
  , collectTopLevelIntSliceParams
  , collectTopLevelNumSliceParams
  , collectTopLevelBoxedSliceParams
  , allGroupEffCallsDirect
  , groupUsesSliceInClosure
  , analyzeDirectGroupUnboxedRecRet
  ) where

import Prelude
import Control.Alternative (guard)
import Data.Array as Array
import Data.Array.NonEmpty as NonEmptyArray
import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (Maybe(..), isNothing, maybe)
import Data.Set (Set)
import Data.Set as Set
import Data.Traversable (traverse)
import Data.Tuple (Tuple(..))
import PureScript.Backend.Optimizer.CoreFn (ExprType(..), Ident(..), Literal(..), Prop(..))
import PureScript.Backend.Optimizer.Semantics (NeutralExpr(..))
import PureScript.Backend.Optimizer.Syntax (BackendAccessor(..), BackendOperator(..), BackendOperator1(..), BackendOperator2(..), BackendSyntax(..), Pair(..))
import PureScript.Backend.Optimizer.Syntax as Syn
import Purust.Analysis.RecordLayouts (TypedRecordLayouts)
import Purust.CodeGen.Ir.Analysis (isEffectOrSTType, matchFusedOptCall)
import Purust.CodeGen.Ir.Core (dedupArgs, exprSizeWithin, inferTypeExpr)
import Purust.CodeGen.Loop.Analysis (extractLetRecAbs)
import Purust.CodeGen.Prelude (maxNativeFunctionArity)
import Purust.CodeGen.TypeRepr (boundNames, localIdentOf, closedRecordStruct, codegenExprTypeWithValueEnums, directCallName, exprChildren, freeVariables, inlineJoinThunk, inlineLeadingJoins, isEffectNode, isUnboxedRecordScalarTy, localVarName, sanitizeIdent, stripCodegenWrappers, unwrapType)
import Purust.CodeGen.TypeRepr.Render (isFloat32Type)
import Purust.CodeGen.Types (FusedOptCall(..), UnboxedRetKind(..))
import Purust.DataLayout (ValueEnums)
import Purust.Opt.MapCowHelpers (matchInlinedMapMapValuesLetRec)


peelAbsForCheck :: NeutralExpr -> Tuple (Set String) NeutralExpr
peelAbsForCheck = go Set.empty
  where
  go acc e = case stripCodegenWrappers e of
    NeutralExpr (Abs ps b) ->
      go (Set.union acc (Set.fromFoldable (map (\(Tuple m l) -> localIdentOf m l) (NonEmptyArray.toArray ps)))) b
    NeutralExpr (UncurriedAbs ps b) ->
      go (Set.union acc (Set.fromFoldable (map (\(Tuple m l) -> localIdentOf m l) ps))) b
    NeutralExpr (UncurriedEffectAbs ps b) ->
      go (Set.union acc (Set.fromFoldable (map (\(Tuple m l) -> localIdentOf m l) ps))) b
    other -> Tuple acc other

-- | True iff every occurrence of `target` in `expr` (including inside `LetRec`
-- | worker bodies) is strictly an array index or length read, never escaping
-- | into a boxed value, function argument, constructor, or standalone closure.
onlyUsedAsIntArraySlice :: String -> String -> NeutralExpr -> Boolean
onlyUsedAsIntArraySlice currentMod target = go
  where
  go e@(NeutralExpr syn) =
    if not (Set.member target (freeVariables e)) then true
    else case matchFusedOptCall currentMod e of
      Just (OptArrayIndex arrE idxE) ->
        (localVarName arrE == Just target || go arrE) && go idxE
      _ -> case syn of
        Typed _ inner -> go inner
        Syn.TypeApp inner _ -> go inner
        PrimOp (Op2 OpArrayIndex arrE idxE) ->
          (localVarName arrE == Just target || go arrE) && go idxE
        Accessor arrE (GetIndex idx) | idx >= 0 ->
          localVarName arrE == Just target || go arrE
        PrimOp (Op1 OpArrayLength arrE) ->
          localVarName arrE == Just target || go arrE
        App fn args
          | directCallName currentMod fn == Just "Data_Array_length"
          , [ arrE ] <- NonEmptyArray.toArray args ->
              localVarName arrE == Just target || go arrE
          | directCallName currentMod fn == Just "Data_Array_unsafeIndexImpl"
          , [ arrE, idxE ] <- NonEmptyArray.toArray args ->
              (localVarName arrE == Just target || go arrE) && go idxE
          | directCallName currentMod fn == Just "Control_Bind_arrayBind"
          , [ arrE, cbE ] <- NonEmptyArray.toArray args ->
              go arrE && case stripCodegenWrappers cbE of
                NeutralExpr (Abs ps b) | NonEmptyArray.length ps == 1 ->
                  let Tuple mbId lvl = NonEmptyArray.head ps
                  in localIdentOf mbId lvl == target || go b
                NeutralExpr (UncurriedAbs ps b) | Array.length ps == 1 ->
                  case Array.head ps of
                    Just (Tuple mbId lvl) -> localIdentOf mbId lvl == target || go b
                    Nothing -> false
                _ -> false
        UncurriedApp fn [ arrE, idxE ]
          | directCallName currentMod fn == Just "Data_Array_unsafeIndexImpl" ->
              (localVarName arrE == Just target || go arrE) && go idxE
        UncurriedApp fn [ arrE, cbE ]
          | directCallName currentMod fn == Just "Control_Bind_arrayBind" ->
              go arrE && case stripCodegenWrappers cbE of
                NeutralExpr (Abs ps b) | NonEmptyArray.length ps == 1 ->
                  let Tuple mbId lvl = NonEmptyArray.head ps
                  in localIdentOf mbId lvl == target || go b
                NeutralExpr (UncurriedAbs ps b) | Array.length ps == 1 ->
                  case Array.head ps of
                    Just (Tuple mbId lvl) -> localIdentOf mbId lvl == target || go b
                    Nothing -> false
                _ -> false
        Local mbId lvl -> localIdentOf mbId lvl /= target
        Let mbId lvl v b ->
          let nm = localIdentOf mbId lvl
          in case inlineJoinThunk nm v b of
            Just inlined -> go inlined
            Nothing ->
              let isDeadPureAbs = not (Set.member nm (freeVariables b)) && case stripCodegenWrappers v of
                    NeutralExpr (Abs _ _) -> true
                    NeutralExpr (UncurriedAbs _ _) -> true
                    _ -> false
              in (isDeadPureAbs || go v) && (nm == target || go b)
        EffectBind mbId lvl v b ->
          go v && (localIdentOf mbId lvl == target || go b)
        LetRec _ bs b ->
          let bsArr = NonEmptyArray.toArray bs
              boundHere = Array.any (\(Tuple (Ident nm) _) -> sanitizeIdent nm == target) bsArr
          in if boundHere then true
             else Array.all (\(Tuple _ rhs) ->
                    let Tuple ps rBody = peelAbsForCheck rhs
                    in Set.member target ps || go rBody
                  ) bsArr && go b
        Abs _ _ -> false
        UncurriedAbs _ _ -> false
        UncurriedEffectAbs _ _ -> false
        _ -> Array.all go (exprChildren e)

hasAnyLetRec :: NeutralExpr -> Boolean
hasAnyLetRec e@(NeutralExpr syn) = case syn of
  LetRec _ _ _ -> true
  _ -> Array.any hasAnyLetRec (exprChildren e)

hasArrayBindLoop :: String -> NeutralExpr -> Boolean
hasArrayBindLoop currentMod e@(NeutralExpr syn) = case syn of
  UncurriedApp fn [ _, _ ] | directCallName currentMod fn == Just "Control_Bind_arrayBind" -> true
  App fn args | directCallName currentMod fn == Just "Control_Bind_arrayBind" && NonEmptyArray.length args == 2 -> true
  _ -> Array.any (hasArrayBindLoop currentMod) (exprChildren e)

-- | For a non-recursive top-level function whose body contains a `LetRec`,
-- | collect up to 2 `Array Int` parameters that are strictly indexed/measured
-- | as read-only slices, so a single entry dispatch feeds `&[i32]`/`&[i64]`
-- | straight into all nested `LetRec` workers with zero `Rc::clone` churn.
collectTopLevelIntSliceParams
  :: ValueEnums
  -> String
  -> Array (Tuple String ExprType)
  -> NeutralExpr
  -> Array { varName :: String, sliceVar :: String }
collectTopLevelIntSliceParams valueEnums currentMod paramPairs body =
  if not (exprSizeWithin 1200 body) || not (hasAnyLetRec body || hasArrayBindLoop currentMod body) then []
  else Array.take 2 $ Array.mapMaybe (\(Tuple pRaw pTy) ->
    let pSan = sanitizeIdent pRaw
    in if pSan /= "_"
          && codegenExprTypeWithValueEnums valueEnums currentMod false pTy == "crate::UnknownType"
          && unwrapType pTy == Array Int
          && Set.member pSan (freeVariables body)
          && onlyUsedAsIntArraySlice currentMod pSan body
       then Just { varName: pSan, sliceVar: "__purust_isl_" <> pSan }
       else Nothing
  ) paramPairs

-- | For a non-recursive top-level function, collect up to 2 `Array Number`
-- | parameters indexed at least twice (or inside a `LetRec`/`arrayBind`) so a
-- | single `number_array_slice_now()` hoist eliminates repeated `array_get_number` calls.
collectTopLevelNumSliceParams
  :: ValueEnums
  -> String
  -> Array (Tuple String ExprType)
  -> NeutralExpr
  -> Array { varName :: String, sliceVar :: String }
collectTopLevelNumSliceParams valueEnums currentMod paramPairs body =
  let
    hasLoop = hasAnyLetRec body || hasArrayBindLoop currentMod body
    countReads target = go
      where
      go e@(NeutralExpr syn) =
        let self = case matchFusedOptCall currentMod e of
              Just (OptArrayIndex arrE _) | localVarName arrE == Just target -> 1
              _ -> case syn of
                PrimOp (Op2 OpArrayIndex arrE _) | localVarName arrE == Just target -> 1
                Accessor arrE (GetIndex idx) | idx >= 0 && localVarName arrE == Just target -> 1
                App fn args
                  | directCallName currentMod fn == Just "Data_Array_unsafeIndexImpl" || directCallName currentMod fn == Just "Data_Array_indexImpl"
                  , [ arrE, _ ] <- NonEmptyArray.toArray args
                  , localVarName arrE == Just target -> 1
                UncurriedApp fn [ arrE, _ ]
                  | directCallName currentMod fn == Just "Data_Array_unsafeIndexImpl" || directCallName currentMod fn == Just "Data_Array_indexImpl"
                  , localVarName arrE == Just target -> 1
                _ -> 0
        in Array.foldl (\acc ch -> acc + go ch) self (exprChildren e)
    shadowed = boundNames body
  in Array.take 2 $ Array.mapMaybe (\(Tuple pRaw pTy) ->
    let pSan = sanitizeIdent pRaw
    in if pSan /= "_"
          && not (Set.member pSan shadowed)
          && codegenExprTypeWithValueEnums valueEnums currentMod false pTy == "crate::UnknownType"
          && unwrapType pTy == Array Number
          && Set.member pSan (freeVariables body)
          && (if hasLoop then onlyUsedAsIntArraySlice currentMod pSan body else countReads pSan body >= 2)
       then Just { varName: pSan, sliceVar: "__purust_nsl_" <> pSan }
       else Nothing
  ) paramPairs

-- | For a non-recursive top-level function whose body contains a `LetRec`,
-- | collect up to 1 boxed `Array T` parameter (`T /= Int, Number, String`) that
-- | is strictly indexed/measured as a read-only slice, so a single entry
-- | dispatch feeds `&[Value]` directly into all nested `LetRecGroup` workers.
collectTopLevelBoxedSliceParams
  :: ValueEnums
  -> String
  -> Array (Tuple String ExprType)
  -> NeutralExpr
  -> Array { varName :: String, sliceVar :: String }
collectTopLevelBoxedSliceParams valueEnums currentMod paramPairs body =
  if not (exprSizeWithin 1200 body) || not (hasAnyLetRec body || hasArrayBindLoop currentMod body) then []
  else Array.take 1 $ Array.mapMaybe (\(Tuple pRaw pTy) ->
    let pSan = sanitizeIdent pRaw
        isBoxedArr = case unwrapType pTy of
          Array elTy ->
            let et = unwrapType elTy
            in et /= Int && et /= Number && et /= String && et /= Any && not (isFloat32Type et)
          _ -> false
    in if pSan /= "_"
          && isBoxedArr
          && codegenExprTypeWithValueEnums valueEnums currentMod false pTy == "crate::UnknownType"
          && Set.member pSan (freeVariables body)
          && onlyUsedAsIntArraySlice currentMod pSan body
       then Just { varName: pSan, sliceVar: "__purust_bsl_" <> pSan }
       else Nothing
  ) paramPairs

-- | Verify every call to an effectful function in `effNames` occurs directly
-- | in an effectful position (never wrapped into a `'static` deferred thunk).
allGroupEffCallsDirect :: String -> Set String -> Boolean -> NeutralExpr -> Boolean
allGroupEffCallsDirect currentMod effNames = go
  where
  isStRun fn = directCallName currentMod fn == Just "Control_Monad_ST_Internal_run"
  stripEff e = case stripCodegenWrappers e of
    NeutralExpr (EffectDefer inner) -> stripEff inner
    NeutralExpr (UncurriedEffectAbs [] inner) -> stripEff inner
    other -> other
  go inEff e@(NeutralExpr syn) = case syn of
    Typed _ inner -> go inEff inner
    Syn.TypeApp inner _ -> go inEff inner
    EffectDefer inner -> go inEff inner
    EffectPure inner -> go false inner
    EffectBind mbId lvl v b ->
      go true (stripEff v) && (Set.member (localIdentOf mbId lvl) effNames || go inEff b)
    Branch pairs def ->
      Array.all (\(Pair c b) -> go false c && go inEff b) (NonEmptyArray.toArray pairs)
        && go inEff def
    Local mbId lvl ->
      not (Set.member (localIdentOf mbId lvl) effNames)
    Let mbId lvl v b ->
      let nm = localIdentOf mbId lvl
      in case inlineJoinThunk nm v b of
        Just inlined -> go inEff inlined
        Nothing -> case stripCodegenWrappers b of
          NeutralExpr (EffectBind ebMbId ebLvl ebVal ebCont)
            | inEff
            , localVarName (stripEff ebVal) == Just nm
            , not (Set.member nm (freeVariables ebCont)) ->
                go true (stripEff v) && (Set.member (localIdentOf ebMbId ebLvl) effNames || go inEff ebCont)
          _ | inEff && localVarName (stripEff b) == Just nm ->
                go true (stripEff v)
          _ ->
            go false v && (Set.member nm effNames || go inEff b)
    LetRec _ bs b ->
      let bsArr = NonEmptyArray.toArray bs
          shadowed = Set.fromFoldable (map (\(Tuple (Ident nm) _) -> sanitizeIdent nm) bsArr)
          effNames' = Set.difference effNames shadowed
          taintedInner = Set.fromFoldable (Array.mapMaybe (\(Tuple (Ident nm) rhs) ->
            let Tuple ps rBody = peelAbsForCheck rhs
                effInRhs = Set.difference effNames' ps
            in if Set.isEmpty (Set.intersection effInRhs (freeVariables rBody)) then Nothing
               else Just (sanitizeIdent nm)
          ) bsArr)
          effForInner = Set.union effNames' taintedInner
      in Array.all (\(Tuple (Ident nm) rhs) ->
           let Tuple ps rBody = peelAbsForCheck rhs
               effInRhs = Set.difference effForInner ps
               nmSan = sanitizeIdent nm
           in if Set.member nmSan taintedInner then
                allGroupEffCallsDirect currentMod effInRhs true rBody
              else
                Set.isEmpty (Set.intersection effInRhs (freeVariables rBody))
         ) bsArr && allGroupEffCallsDirect currentMod effForInner inEff b
    App fn args ->
      let argsArr = NonEmptyArray.toArray args
      in if isStRun fn && Array.length argsArr == 1 then
           Array.all (\a -> go true (stripEff a)) argsArr
         else case localVarName fn of
           Just nm | Set.member nm effNames -> inEff && Array.all (go false) argsArr
           _ -> go false fn && Array.all (go false) argsArr
    UncurriedApp fn args ->
      if isStRun fn && Array.length args == 1 then
        Array.all (\a -> go true (stripEff a)) args
      else case localVarName fn of
        Just nm | Set.member nm effNames -> inEff && Array.all (go false) args
        _ -> go false fn && Array.all (go false) args
    Abs _ b -> go false b
    UncurriedAbs _ b -> go false b
    UncurriedEffectAbs _ b -> go false b
    _ -> Array.all (go false) (exprChildren e)

-- | True iff any function in `groupNamesSet` (or any nested direct `LetRec`
-- | that calls one) escapes into a `'static` closure or into a `LetRec` that
-- | cannot forward non-`'static` slice captures (`&'__sl [T]`). Synchronous
-- | `ST.run` / `Foreign.Object.runST` blocks and nested direct slice-forwarding
-- | `LetRec` workers do not create `'static` closures.
groupUsesSliceInClosure
  :: String
  -> Boolean
  -> (NeutralExpr -> Boolean)
  -> Map String ExprType
  -> Map String (Array (Tuple String ExprType))
  -> Set String
  -> Set String
  -> Set String
  -> Map String ExprType
  -> Set String
  -> Set String
  -> Boolean
  -> Array { nSan :: String, isEff :: Boolean, innerExpr :: NeutralExpr }
  -> NeutralExpr
  -> Boolean
groupUsesSliceInClosure currentMod devMode executesInEff aritiesMap globalClassFields allZeroArity initLocalDirect blockedVars initBound groupNamesSet sliceCands inEffectBlock items body =
  let
    initSafeVars = Set.difference (Map.keys initBound) blockedVars
    isSyncRun fn argsArr =
      not devMode
        && (directCallName currentMod fn == Just "Control_Monad_ST_Internal_run" || directCallName currentMod fn == Just "Foreign_Object_runST")
        && Array.length argsArr == 1
        && Array.all executesInEff argsArr
    onlyDirectIn innerMap capsSet shadowed node@(NeutralExpr syn') = case syn' of
      Typed _ inner -> onlyDirectIn innerMap capsSet shadowed inner
      Syn.TypeApp inner _ -> onlyDirectIn innerMap capsSet shadowed inner
      EffectDefer inner -> onlyDirectIn innerMap capsSet shadowed inner
      Local mbId l ->
        let nm = localIdentOf mbId l
        in not (Map.member nm innerMap) || Set.member nm shadowed
      App fn args ->
        let argsArr = NonEmptyArray.toArray args
        in case localVarName fn of
          Just nm | not (Set.member nm shadowed), Just ar <- Map.lookup nm innerMap ->
            Array.length argsArr == ar
              && Set.isEmpty (Set.intersection capsSet shadowed)
              && Array.all (onlyDirectIn innerMap capsSet shadowed) argsArr
          _ -> onlyDirectIn innerMap capsSet shadowed fn && Array.all (onlyDirectIn innerMap capsSet shadowed) argsArr
      UncurriedApp fn args -> case localVarName fn of
        Just nm | not (Set.member nm shadowed), Just ar <- Map.lookup nm innerMap ->
          Array.length args == ar
            && Set.isEmpty (Set.intersection capsSet shadowed)
            && Array.all (onlyDirectIn innerMap capsSet shadowed) args
        _ -> onlyDirectIn innerMap capsSet shadowed fn && Array.all (onlyDirectIn innerMap capsSet shadowed) args
      Let mbId l v b ->
        onlyDirectIn innerMap capsSet shadowed v && onlyDirectIn innerMap capsSet (Set.insert (localIdentOf mbId l) shadowed) b
      EffectBind mbId l v b ->
        onlyDirectIn innerMap capsSet shadowed v && onlyDirectIn innerMap capsSet (Set.insert (localIdentOf mbId l) shadowed) b
      LetRec _ ibs ibBody ->
        let ibArr = NonEmptyArray.toArray ibs
            sh' = Set.union shadowed (Set.fromFoldable (map (\(Tuple (Ident bn) _) -> sanitizeIdent bn) ibArr))
        in Array.all (\(Tuple _ bv) ->
             let Tuple ps rB = peelAbsForCheck bv
             in onlyDirectIn innerMap capsSet (Set.union sh' ps) rB) ibArr
           && onlyDirectIn innerMap capsSet sh' ibBody
      Abs ps b ->
        onlyDirectIn innerMap capsSet (Set.union shadowed (Set.fromFoldable (map (\(Tuple m l) -> localIdentOf m l) (NonEmptyArray.toArray ps)))) b
      UncurriedAbs ps b ->
        onlyDirectIn innerMap capsSet (Set.union shadowed (Set.fromFoldable (map (\(Tuple m l) -> localIdentOf m l) ps))) b
      UncurriedEffectAbs ps b ->
        onlyDirectIn innerMap capsSet (Set.union shadowed (Set.fromFoldable (map (\(Tuple m l) -> localIdentOf m l) ps))) b
      _ -> Array.all (onlyDirectIn innerMap capsSet shadowed) (exprChildren node)

    go inEff watched localDirect safeVars curBound node@(NeutralExpr syn') =
      let touches = not (Set.isEmpty (Set.intersection watched (freeVariables node)))
      in if not touches then false
         else case syn' of
           Typed _ inner -> go inEff watched localDirect safeVars curBound inner
           Syn.TypeApp inner _ -> go inEff watched localDirect safeVars curBound inner
           EffectDefer inner -> if inEff then go true watched localDirect safeVars curBound inner else true
           UncurriedEffectAbs ps inner -> if inEff && Array.null ps then go true watched localDirect safeVars curBound inner else true
           Abs _ _ -> true
           UncurriedAbs _ _ -> true
           EffectPure inner -> go false watched localDirect safeVars curBound inner
           EffectBind mbId lvl v b ->
             let nm = localIdentOf mbId lvl
             in go true watched localDirect safeVars curBound v
                || go inEff (Set.delete nm watched) localDirect (Set.delete nm safeVars) curBound b
           Let mbId lvl v b ->
             let nm = localIdentOf mbId lvl
                 vTy = inferTypeExpr currentMod aritiesMap globalClassFields curBound v
                 nmSafe = case unwrapType vTy of
                   Int -> true
                   Number -> true
                   Boolean -> true
                   Char -> true
                   _ -> false
                 safeVars' = if nmSafe then Set.insert nm safeVars else Set.delete nm safeVars
             in go false watched localDirect safeVars curBound v
                || go inEff (Set.delete nm watched) localDirect safeVars' (Map.insert nm vTy curBound) b
           Branch pairs def ->
             Array.any (\(Pair c b) -> go false watched localDirect safeVars curBound c || go inEff watched localDirect safeVars curBound b) (NonEmptyArray.toArray pairs)
               || go inEff watched localDirect safeVars curBound def
           App fn args ->
             let argsArr = NonEmptyArray.toArray args
             in if isSyncRun fn argsArr then
                  Array.any (go true watched localDirect safeVars curBound) argsArr
                else
                  go false watched localDirect safeVars curBound fn
                    || Array.any (go false watched localDirect safeVars curBound) argsArr
           UncurriedApp fn args ->
             if isSyncRun fn args then
               Array.any (go true watched localDirect safeVars curBound) args
             else
               go false watched localDirect safeVars curBound fn
                 || Array.any (go false watched localDirect safeVars curBound) args
           LetRec _ innerBinds innerBody ->
             let ibArr = NonEmptyArray.toArray innerBinds
                 ibNames = Set.fromFoldable (map (\(Tuple (Ident nm) _) -> sanitizeIdent nm) ibArr)
                 watched' = Set.difference watched ibNames
             in if Array.all (\(Tuple _ rhs) -> Set.isEmpty (Set.intersection watched' (freeVariables rhs))) ibArr then
                  go inEff watched' localDirect (Set.difference safeVars ibNames) curBound innerBody
                else
                  let isSelfOrMulti = Array.length ibArr > 1 || maybe false (\(Tuple (Ident nm) rhs) -> Set.member (sanitizeIdent nm) (freeVariables rhs)) (Array.head ibArr)
                      namesOk = Array.all (\(Tuple (Ident nm) _) ->
                        let s = sanitizeIdent nm
                        in not (Set.member s localDirect) && not (Set.member s watched) && not (Set.member s sliceCands)
                      ) ibArr
                      parsedMb =
                        if not isSelfOrMulti || not namesOk || not (isNothing (matchInlinedMapMapValuesLetRec currentMod ibArr innerBody)) then Nothing
                        else traverse (\(Tuple (Ident nm) rhs) ->
                          let nSan = sanitizeIdent nm
                              rTy = inferTypeExpr currentMod aritiesMap globalClassFields curBound rhs
                          in case extractLetRecAbs rTy rhs of
                            Just lr | Array.length lr.argTypes > 0 && Array.length lr.argTypes <= maxNativeFunctionArity ->
                              let deduped = dedupArgs lr.params
                                  innerE = inlineLeadingJoins lr.body
                                  isEff = isEffectOrSTType lr.retType || isEffectNode innerE
                              in Just { nSan, val: rhs, lr, deduped, innerE, isEff }
                            _ -> Nothing
                        ) ibArr
                  in case parsedMb of
                    Nothing -> true
                    Just pItems ->
                      let innerRawFvs = Array.foldl (\acc it ->
                            Set.union acc (Set.difference (freeVariables it.val) (Set.union ibNames (Set.fromFoldable it.deduped)))
                          ) Set.empty pItems
                          innerExtraCaps = Set.difference innerRawFvs (Set.unions [ ibNames, watched', localDirect, Map.keys aritiesMap, allZeroArity ])
                          capsSafe = Array.all (\c -> Set.member c safeVars) (Array.fromFoldable innerExtraCaps)
                          noSliceShadow = not (Array.any (\it -> Array.any (\p -> Set.member (sanitizeIdent p) sliceCands) it.deduped) pItems)
                          innerMap = Map.fromFoldable (map (\it -> Tuple it.nSan (Array.length it.lr.argTypes)) pItems)
                          capsAll = Set.union innerExtraCaps sliceCands
                          innerDirectOk =
                            Array.all (\it -> onlyDirectIn innerMap capsAll (Set.fromFoldable it.deduped) it.innerE) pItems
                              && onlyDirectIn innerMap capsAll Set.empty innerBody
                          innerEffNames = Set.fromFoldable (Array.mapMaybe (\it -> if it.isEff then Just it.nSan else Nothing) pItems)
                          innerEffOk = Set.isEmpty innerEffNames
                            || (allGroupEffCallsDirect currentMod innerEffNames inEff innerBody
                                && Array.all (\it -> allGroupEffCallsDirect currentMod innerEffNames it.isEff it.innerE) pItems)
                          sliceUsesOk = Array.all (\sc -> Array.all (\it -> onlyUsedAsIntArraySlice currentMod sc it.innerE) pItems) (Array.fromFoldable sliceCands)
                          nextWatched = Set.union watched' ibNames
                          nextLocal = Set.union localDirect ibNames
                      in if not (capsSafe && noSliceShadow && innerDirectOk && innerEffOk && sliceUsesOk) then true
                         else
                           Array.any (\it ->
                             let itParams = Set.fromFoldable (map sanitizeIdent it.deduped)
                                 itBound = Array.foldl (\b (Tuple p ty) -> if p == "_" then b else Map.insert (sanitizeIdent p) ty b) curBound (Array.zip it.deduped it.lr.argTypes)
                             in go it.isEff nextWatched nextLocal (Set.difference safeVars itParams) itBound it.innerE
                           ) pItems
                           || go inEff nextWatched nextLocal (Set.difference safeVars ibNames) curBound innerBody
           _ -> Array.any (go false watched localDirect safeVars curBound) (exprChildren node)
  in Array.any (\it -> go it.isEff groupNamesSet initLocalDirect initSafeVars initBound it.innerExpr) items
       || go inEffectBlock groupNamesSet initLocalDirect initSafeVars initBound body

-- | Check if a private pure self-recursive `LetRec` returns a small closed
-- | 2-or-3-field all-scalar record constructed directly on every non-recursive
-- | return leaf, enabling stack tuple unboxing `(i64, i64)` with zero heap alloc.
analyzeDirectGroupUnboxedRecRet
  :: TypedRecordLayouts
  -> Map String String
  -> Set String
  -> String
  -> Int
  -> ExprType
  -> NeutralExpr
  -> Maybe UnboxedRetKind
analyzeDirectGroupUnboxedRecRet typedLayouts renames knownRecordShapes fnName arity retType innerExpr = do
  rec <- closedRecordStruct typedLayouts renames knownRecordShapes retType
  case unwrapType retType of
    Record (Row fs Nothing) -> do
      let sorted = Array.sortWith (\(Tuple k _) -> k) fs
          nFields = Array.length sorted
      guard (nFields >= 2 && nFields <= 3 && nFields == Set.size rec.fieldSet)
      guard (Array.all (\(Tuple _ fTy) -> isUnboxedRecordScalarTy fTy) sorted)
      let normFields = map (\(Tuple k fTy) -> Tuple k (unwrapType fTy)) sorted
          expectedKeys = Set.fromFoldable (map (\(Tuple k _) -> k) normFields)
          checkLeaves e = case stripCodegenWrappers e of
            NeutralExpr (Branch pairs def) ->
              Array.all (\(Pair _ b) -> checkLeaves b) (NonEmptyArray.toArray pairs) && checkLeaves def
            NeutralExpr (Let _ _ _ b) -> checkLeaves b
            NeutralExpr (Fail _) -> true
            NeutralExpr (App fn args)
              | localVarName fn == Just fnName && NonEmptyArray.length args == arity -> true
            NeutralExpr (UncurriedApp fn args)
              | localVarName fn == Just fnName && Array.length args == arity -> true
            NeutralExpr (Lit (LitRecord props)) ->
              Array.length props == nFields
                && Set.fromFoldable (map (\(Prop k _) -> k) props) == expectedKeys
            _ -> false
      guard (checkLeaves innerExpr)
      pure (UnboxedRecord normFields)
    _ -> Nothing
