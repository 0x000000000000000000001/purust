-- | General analysis for propagating hoisted `&[i32]`/`&[i64]` array slices across
-- | nested local `LetRec` groups and auto-unboxing private `LetRec` scalar record returns.
module Purust.CodeGen.Array.IntSliceCaps
  ( onlyUsedAsIntArraySlice
  , collectTopLevelIntSliceParams
  , collectTopLevelBoxedSliceParams
  , allGroupEffCallsDirect
  , analyzeDirectGroupUnboxedRecRet
  ) where

import Prelude
import Control.Alternative (guard)
import Data.Array as Array
import Data.Array.NonEmpty as NonEmptyArray
import Data.Map (Map)
import Data.Maybe (Maybe(..))
import Data.Set (Set)
import Data.Set as Set
import Data.Tuple (Tuple(..))
import PureScript.Backend.Optimizer.CoreFn (ExprType(..), Ident(..), Literal(..), Prop(..))
import PureScript.Backend.Optimizer.Semantics (NeutralExpr(..))
import PureScript.Backend.Optimizer.Syntax (BackendOperator(..), BackendOperator1(..), BackendOperator2(..), BackendSyntax(..), Pair(..))
import PureScript.Backend.Optimizer.Syntax as Syn
import Purust.Analysis.RecordLayouts (TypedRecordLayouts)
import Purust.CodeGen.Ir.Analysis (matchFusedOptCall)
import Purust.CodeGen.TypeRepr (localIdentOf, closedRecordStruct, codegenExprTypeWithValueEnums, directCallName, exprChildren, freeVariables, inlineJoinThunk, isUnboxedRecordScalarTy, localVarName, sanitizeIdent, stripCodegenWrappers, unwrapType)
import Purust.CodeGen.Types (FusedOptCall(..), UnboxedRetKind(..))
import Purust.DataLayout (ValueEnums)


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
        PrimOp (Op1 OpArrayLength arrE) ->
          localVarName arrE == Just target || go arrE
        App fn args
          | directCallName currentMod fn == Just "Data_Array_length"
          , [ arrE ] <- NonEmptyArray.toArray args ->
              localVarName arrE == Just target || go arrE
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
  if not (hasAnyLetRec body) then []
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
  if not (hasAnyLetRec body) then []
  else Array.take 1 $ Array.mapMaybe (\(Tuple pRaw pTy) ->
    let pSan = sanitizeIdent pRaw
        isBoxedArr = case unwrapType pTy of
          Array elTy ->
            let et = unwrapType elTy
            in et /= Int && et /= Number && et /= String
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
