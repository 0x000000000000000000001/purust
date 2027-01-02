-- | Whole-module `&Value` (`__vborrow`) specialization analysis.
module Purust.CodeGen.Loop.ValBorrowFns
  ( computeValBorrowFns
  , computeValBorrowFnsWithExports
  , computeModuleExportedValBorrowFns
  , computeSyncedLocalValBorrowFns
  ) where

import Prelude
import PureScript.Backend.Optimizer.Syntax (BackendAccessor(..), BackendOperator(..), BackendOperator1(..), BackendOperator2(..), BackendSyntax(..), Pair(..))
import PureScript.Backend.Optimizer.Syntax as Syn
import PureScript.Backend.Optimizer.Convert (BackendBindingGroup, BackendModule)
import PureScript.Backend.Optimizer.Semantics (NeutralExpr(..))
import Purust.DataLayout (ValueEnums)
import PureScript.Backend.Optimizer.CoreFn (Ann, ExprType(..), Ident(..), Literal(..), Module(..), ModuleName(..), ProperName(..), Qualified(..))
import Data.Array as Array
import Data.Array.NonEmpty as NonEmptyArray
import Data.Newtype (unwrap)
import Data.Tuple (Tuple(..))
import Data.Set as Set
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe, maybe)
import Data.String as String
import Data.String.CodeUnits as SCU
import Data.String.Pattern (Pattern(..), Replacement(..))
import Purust.CodeGen.TypeRepr (arrayIntrinsicCall, codegenExprTypeWithValueEnums, directCallName, exprChildren, exprMentionsVar, extractAbsParams, extractAllArgTypes, extractDirectAbsParams, extractFinalRetType, freeVariables, isEffectNode, localVarName, sanitizeIdent, stripCodegenWrappers, unwrapType)
import Purust.CodeGen.Types (ArrayIntrinsic(..), InlineEffectLoop(..))
import Purust.CodeGen.Array.ExnEffectAnalysis (executesInEffectBlock)
import Purust.CodeGen.Ir.Core (dedupArgs, directSelfCallsOnly, exprSizeWithin, hasTailSelfCall)
import Purust.CodeGen.Ir.Simplify (inlineEffectLoopCall)
import Purust.CodeGen.Ir.TailJoin (matchTailUnitJoin)
import Purust.CodeGen.Ir.Analysis (stripEffectLambda, varyingLoopParams)

-- | Pure top-level helpers (including recursive and mutually-recursive groups)
-- | whose `Value` (`crate::UnknownType`) parameters are read-only (record/array/
-- | tag reads or branch-conditional uses), never captured by nested closures,
-- | never consumed for Perceus in-place reuse (updates, fold accumulators,
-- | owning container mutators, or calls to consumed same-module parameters),
-- | and invariant across any TCO self-tail calls. Emitting a `__vborrow`
-- | companion lets intra-module callers pass `&val` without `Arc`/`Rc` refcount
-- | traffic.
computeValBorrowFns
  :: ValueEnums
  -> String
  -> Map.Map String ExprType
  -> Map.Map String (Set.Set Int)
  -> Set.Set String
  -> Array (BackendBindingGroup Ident NeutralExpr)
  -> Map.Map String (Set.Set Int)
computeValBorrowFns valueEnums modNameStr aritiesMap knownBorrowsSeed excluded groups =
  computeValBorrowFnsWithExports valueEnums modNameStr aritiesMap knownBorrowsSeed Set.empty excluded groups

computeValBorrowFnsWithExports
  :: ValueEnums
  -> String
  -> Map.Map String ExprType
  -> Map.Map String (Set.Set Int)
  -> Set.Set String
  -> Set.Set String
  -> Array (BackendBindingGroup Ident NeutralExpr)
  -> Map.Map String (Set.Set Int)
computeValBorrowFnsWithExports valueEnums modNameStr aritiesMap knownBorrowsSeed exportedNames excluded groups =
  let
    isRcRepr r = String.indexOf (Pattern "std::rc::Rc<") r == Just 0 && SCU.takeRight 1 r == ">"
    isFuncRepr r = String.indexOf (Pattern "purust_core::Func") r == Just 0
    isBorrowableRepr r = r == "crate::UnknownType" || isRcRepr r || isFuncRepr r
    constructsRepr targetRepr = goC
      where
      goC e@(NeutralExpr syn) = case syn of
        CtorSaturated (Qualified mbM _) _ (ProperName tNm) _ _ ->
          let m = case mbM of
                Just (ModuleName mn) -> String.replaceAll (Pattern ".") (Replacement "_") mn
                Nothing -> modNameStr
              r = "std::rc::Rc<" <> (if m == modNameStr then "crate::" else "Purs_" <> m <> "::") <> sanitizeIdent tNm <> ">"
          in r == targetRepr || Array.any goC (exprChildren e)
        _ -> Array.any goC (exprChildren e)
    identOf mbId lvl = case mbId of
      Just (Ident n) -> sanitizeIdent n
      Nothing -> "lvl_" <> show (unwrap lvl)
    collectDirectCalls e@(NeutralExpr syn) = case syn of
      App fn args ->
        let s0 = maybe Set.empty Set.singleton (directCallName modNameStr fn)
        in Array.foldl (\a x -> Set.union a (collectDirectCalls x)) (Set.union s0 (collectDirectCalls fn)) (NonEmptyArray.toArray args)
      UncurriedApp fn args ->
        let s0 = maybe Set.empty Set.singleton (directCallName modNameStr fn)
        in Array.foldl (\a x -> Set.union a (collectDirectCalls x)) (Set.union s0 (collectDirectCalls fn)) args
      _ -> Array.foldl (\a x -> Set.union a (collectDirectCalls x)) Set.empty (exprChildren e)
    calledFns = Array.foldl (\acc g -> Array.foldl (\s (Tuple _ e) -> Set.union s (collectDirectCalls e)) acc g.bindings) Set.empty groups
    stripLeadingAbs = goA []
      where
      goA acc e = case stripCodegenWrappers e of
        NeutralExpr (Abs ps body) ->
          let pNames = map (\(Tuple mbId lvl) -> identOf mbId lvl) (NonEmptyArray.toArray ps)
          in goA (acc <> pNames) body
        NeutralExpr (UncurriedAbs ps body) ->
          let pNames = map (\(Tuple mbId lvl) -> identOf mbId lvl) ps
          in goA (acc <> pNames) body
        other -> Tuple acc other
    matchDirectLetRec bs b = case NonEmptyArray.toArray bs of
      [ Tuple (Ident n) val ] ->
        let nSan = sanitizeIdent n
        in if not (Set.member nSan (freeVariables val)) then Just { nSan, params: [], lrBody: val }
           else
             let Tuple params lrBody = stripLeadingAbs val
                 ar = Array.length params
             in if ar > 0 && directSelfCallsOnly nSan ar lrBody && directSelfCallsOnly nSan ar b
                  then Just { nSan, params, lrBody }
                  else Nothing
      _ -> Nothing
    inlineArrayIntrinsicParts fn args = case arrayIntrinsicCall modNameStr false fn args of
      Just (MapArray { withIndex, fn: cb, arr }) ->
        map (\(Tuple ps cbBody) -> { extras: [ arr ], params: ps, cbBody }) (extractDirectAbsParams (if withIndex then 2 else 1) cb)
      Just (FilterArray { pred, arr }) ->
        map (\(Tuple ps cbBody) -> { extras: [ arr ], params: ps, cbBody }) (extractDirectAbsParams 1 pred)
      Just (AnyAllArray { pred, arr }) ->
        map (\(Tuple ps cbBody) -> { extras: [ arr ], params: ps, cbBody }) (extractDirectAbsParams 1 pred)
      Just (MapMaybeArray { fn: cb, arr }) ->
        map (\(Tuple ps cbBody) -> { extras: [ arr ], params: ps, cbBody }) (extractDirectAbsParams 1 cb)
      Just (ArrayBindArray { fn: cb, arr }) ->
        map (\(Tuple ps cbBody) -> { extras: [ arr ], params: ps, cbBody }) (extractDirectAbsParams 1 cb)
      Just (PartitionArray { pred, arr }) ->
        map (\(Tuple ps cbBody) -> { extras: [ arr ], params: ps, cbBody }) (extractDirectAbsParams 1 pred)
      Just (SpanArray { pred, arr }) ->
        map (\(Tuple ps cbBody) -> { extras: [ arr ], params: ps, cbBody }) (extractDirectAbsParams 1 pred)
      Just (ZipWithArray { fn: cb, xs, ys }) ->
        map (\(Tuple ps cbBody) -> { extras: [ xs, ys ], params: ps, cbBody }) (extractDirectAbsParams 2 cb)
      Just (FoldArray { fn: cb, init, arr }) ->
        map (\(Tuple ps cbBody) -> { extras: [ init, arr ], params: ps, cbBody }) (extractDirectAbsParams 2 cb)
      Just (FoldWithIndexArray { fn: cb, init, arr }) ->
        map (\(Tuple ps cbBody) -> { extras: [ init, arr ], params: ps, cbBody }) (extractDirectAbsParams 3 cb)
      Just (FoldMapStringArray { fn: cb, arr }) ->
        map (\(Tuple ps cbBody) -> { extras: [ arr ], params: ps, cbBody }) (extractDirectAbsParams 1 cb)
      Just (JoinWithMapArray { sep, fn: cb, arr }) ->
        map (\(Tuple ps cbBody) -> { extras: [ sep, arr ], params: ps, cbBody }) (extractDirectAbsParams 1 cb)
      _ -> Nothing
    matchInlineSTRun fn argsArr =
      case directCallName modNameStr fn, argsArr of
        Just "Control_Monad_ST_Internal_run", [ action ] | executesInEffectBlock modNameStr action -> Just action
        _, _ -> Nothing
    containsInlineSTRun = goS
      where
      goS e@(NeutralExpr syn) = case syn of
        App fn as | Just _ <- matchInlineSTRun fn (NonEmptyArray.toArray as) -> true
        _ -> Array.any goS (exprChildren e)
    varCapturedInClosure target = goC false
      where
      goC inSt e@(NeutralExpr syn) = case syn of
        Typed _ inner -> goC inSt inner
        Syn.TypeApp inner _ -> goC inSt inner
        EffectDefer inner -> if inSt then goC true inner else exprMentionsVar target e
        UncurriedEffectAbs [] inner -> if inSt then goC true inner else exprMentionsVar target e
        EffectPure inner -> goC false inner
        EffectBind mbId lvl v b ->
          if not inSt then exprMentionsVar target e
          else goC true v || (identOf mbId lvl /= target && goC true b)
        Abs _ _ -> exprMentionsVar target e
        UncurriedAbs _ _ -> exprMentionsVar target e
        UncurriedEffectAbs _ _ -> exprMentionsVar target e
        LetRec _ bs b -> case matchDirectLetRec bs b of
          Just lr ->
            let shadowedLr = lr.nSan == target || Array.elem target lr.params
            in (not shadowedLr && goC false lr.lrBody) || (lr.nSan /= target && goC inSt b)
          Nothing -> exprMentionsVar target e
        App fn as ->
          let argsArr = NonEmptyArray.toArray as
          in case matchInlineSTRun fn argsArr of
            Just action -> goC true action
            Nothing -> case (if inSt then inlineEffectLoopCall modNameStr fn argsArr else Nothing) of
              Just (InlineForLoop false lo hi lpBody) ->
                goC false lo || goC false hi || case stripCodegenWrappers lpBody of
                  NeutralExpr (Abs ps inner) ->
                    not (Array.any (\(Tuple m l) -> identOf m l == target) (NonEmptyArray.toArray ps)) && goC true (stripEffectLambda inner)
                  _ -> exprMentionsVar target lpBody
              Just (InlineWhileLoop false cond lpBody) ->
                goC true (stripEffectLambda cond) || goC true (stripEffectLambda lpBody)
              Just (InlineUntilLoop false cond) ->
                goC true (stripEffectLambda cond)
              Just (InlineForeachLoop false arr lpBody) ->
                goC false arr || case stripCodegenWrappers lpBody of
                  NeutralExpr (Abs ps inner) ->
                    not (Array.any (\(Tuple m l) -> identOf m l == target) (NonEmptyArray.toArray ps)) && goC true (stripEffectLambda inner)
                  _ -> exprMentionsVar target lpBody
              _ -> case inlineArrayIntrinsicParts fn argsArr of
                Just ai -> Array.any (goC false) ai.extras || (not (Array.elem target ai.params) && goC false ai.cbBody)
                Nothing -> Array.any (goC false) (exprChildren e)
        UncurriedApp fn as -> case inlineArrayIntrinsicParts fn as of
          Just ai -> Array.any (goC false) ai.extras || (not (Array.elem target ai.params) && goC false ai.cbBody)
          Nothing -> Array.any (goC false) (exprChildren e)
        Branch pairs def ->
          Array.any (\(Pair c a) -> goC false c || goC inSt a) (NonEmptyArray.toArray pairs) || goC inSt def
        Let mbId lvl v b ->
          let nm = identOf mbId lvl
          in case matchTailUnitJoin nm v b of
            Just joinBody -> goC inSt joinBody || (nm /= target && goC inSt b)
            Nothing -> goC false v || (nm /= target && goC inSt b)
        _ -> Array.any (goC false) (exprChildren e)
    varMayFlow cMap target = goF
      where
      goF e = case stripCodegenWrappers e of
        NeutralExpr (Local mbId lvl) -> identOf mbId lvl == target
        NeutralExpr (Branch pairs def) ->
          Array.any (\(Pair _ b) -> goF b) (NonEmptyArray.toArray pairs) || goF def
        NeutralExpr (Let mbId lvl v b) ->
          let nm = identOf mbId lvl
          in (nm /= target && goF b) || (goF v && varMayFlow cMap nm b)
        NeutralExpr (App fn as) ->
          let arrArgs = NonEmptyArray.toArray as
          in case arrayIntrinsicCall modNameStr false fn arrArgs of
            Just (FoldArray { init }) -> goF init
            Just (FoldWithIndexArray { init }) -> goF init
            _ -> case directCallName modNameStr fn >>= \fnNm -> Map.lookup fnNm cMap of
              Just cIdxs ->
                Array.any (\(Tuple i a) -> Set.member i cIdxs && goF a) (Array.mapWithIndex Tuple arrArgs)
              Nothing -> false
        NeutralExpr (UncurriedApp fn as) ->
          case arrayIntrinsicCall modNameStr false fn as of
            Just (FoldArray { init }) -> goF init
            Just (FoldWithIndexArray { init }) -> goF init
            _ -> case directCallName modNameStr fn >>= \fnNm -> Map.lookup fnNm cMap of
              Just cIdxs ->
                Array.any (\(Tuple i a) -> Set.member i cIdxs && goF a) (Array.mapWithIndex Tuple as)
              Nothing -> false
        _ -> false
    varConsumedForReuse cMap allowSmallBindReuse target = goR false false
      where
      isClosedRecArrBind arr cb = case stripCodegenWrappers arr of
        NeutralExpr (UncurriedApp rFn [ loE, hiE ]) | directCallName modNameStr rFn == Just "Data_Array_rangeImpl" ->
          isSmallLitRange loE hiE && cbMentionsTarget cb
        NeutralExpr (App rFn rArgs)
          | directCallName modNameStr rFn == Just "Data_Array_range"
          , [ loE, hiE ] <- NonEmptyArray.toArray rArgs ->
              isSmallLitRange loE hiE && cbMentionsTarget cb
        NeutralExpr (Lit (LitArray xs)) ->
          let d = Array.length xs
          in d >= 1 && d <= 32 && cbMentionsTarget cb
        _ -> false
      isSmallLitRange loE hiE = case stripCodegenWrappers loE, stripCodegenWrappers hiE of
        NeutralExpr (Lit (LitInt a)), NeutralExpr (Lit (LitInt b)) ->
          let d = if a <= b then b - a + 1 else a - b + 1
          in d >= 1 && d <= 32
        _, _ -> false
      cbMentionsTarget cb = case extractDirectAbsParams 1 cb of
        Just (Tuple [ elP ] cbBody) -> elP /= target && exprMentionsVar target cbBody
        _ -> false
      rootOf e = case stripCodegenWrappers e of
        NeutralExpr (Accessor b (GetProp _)) -> rootOf b
        _ -> localVarName e
      isOwningCall inLoop fn args =
        case arrayIntrinsicCall modNameStr false fn args of
          Just (TraverseArray { arr }) | localVarName arr == Just target -> true
          Just (MapArray { arr }) | not inLoop && localVarName arr == Just target -> true
          Just (ArrayBindArray { arr, fn: cb }) | allowSmallBindReuse && not inLoop && isClosedRecArrBind arr cb -> true
          Just (FoldArray { init }) | varMayFlow cMap target init -> true
          Just (FoldWithIndexArray { init }) | varMayFlow cMap target init -> true
          _ -> case directCallName modNameStr fn of
            Just fnNm ->
              let isStdMutator =
                    fnNm == "Data_Traversable_traverse" || fnNm == "Data_Traversable_traverseArrayImpl"
                      || fnNm == "Data_Array_updateAt" || fnNm == "Data_Array__updateAt" || fnNm == "Data_Array_modifyAt"
                      || fnNm == "Data_Array_snoc" || fnNm == "Data_Array_snocImpl" || fnNm == "Data_Array_cons"
                      || fnNm == "Data_Array_deleteAt" || fnNm == "Data_Array__deleteAt"
                      || fnNm == "Data_Array_insertAt" || fnNm == "Data_Array__insertAt"
                      || fnNm == "Data_Array_reverse" || fnNm == "Data_Array_sortBy"
                      || fnNm == "Data_Array_ST_unsafeThaw" || fnNm == "Data_Array_ST_unsafeThawImpl"
                      || fnNm == "Data_Array_ST_thaw" || fnNm == "Data_Array_ST_thawImpl"
                      || fnNm == "Data_Map_Internal_insert" || fnNm == "Data_Map_Internal_insertWith"
                      || fnNm == "Data_Map_Internal_delete" || fnNm == "Data_Map_Internal_alter"
                      || fnNm == "Data_Map_Internal_update" || fnNm == "Data_Map_Internal_union"
                      || fnNm == "Data_Map_Internal_unionWith" || fnNm == "Data_Set_insert"
                      || fnNm == "Data_Set_delete" || fnNm == "Data_Set_union"
                      || fnNm == "Data_Lazy_force"
              in if isStdMutator && Array.any (\a -> rootOf a == Just target) args then true
                 else case Map.lookup fnNm cMap of
                   Just cIdxs ->
                     Array.any (\(Tuple i a) -> Set.member i cIdxs && (rootOf a == Just target || varMayFlow cMap target a))
                       (Array.mapWithIndex Tuple args)
                   Nothing -> false
            Nothing -> false
      goR inLoop inSt e@(NeutralExpr syn) = case syn of
        Typed _ inner -> goR inLoop inSt inner
        Syn.TypeApp inner _ -> goR inLoop inSt inner
        EffectDefer inner -> if inSt then goR inLoop true inner else false
        UncurriedEffectAbs [] inner -> if inSt then goR inLoop true inner else false
        EffectPure inner -> goR inLoop false inner
        EffectBind mbId lvl v b ->
          if not inSt then false
          else goR inLoop true v || (identOf mbId lvl /= target && goR inLoop true b)
        Update base _ | rootOf base == Just target -> true
        App fn as ->
          let argsArr = NonEmptyArray.toArray as
          in if isOwningCall inLoop fn argsArr then true
             else case matchInlineSTRun fn argsArr of
               Just action -> goR inLoop true action
               Nothing -> case (if inSt then inlineEffectLoopCall modNameStr fn argsArr else Nothing) of
                 Just (InlineForLoop false lo hi lpBody) ->
                   goR inLoop false lo || goR inLoop false hi || case stripCodegenWrappers lpBody of
                     NeutralExpr (Abs ps inner) ->
                       not (Array.any (\(Tuple m l) -> identOf m l == target) (NonEmptyArray.toArray ps)) && goR true true (stripEffectLambda inner)
                     _ -> false
                 Just (InlineWhileLoop false cond lpBody) ->
                   goR true true (stripEffectLambda cond) || goR true true (stripEffectLambda lpBody)
                 Just (InlineUntilLoop false cond) ->
                   goR true true (stripEffectLambda cond)
                 Just (InlineForeachLoop false arr lpBody) ->
                   goR inLoop false arr || case stripCodegenWrappers lpBody of
                     NeutralExpr (Abs ps inner) ->
                       not (Array.any (\(Tuple m l) -> identOf m l == target) (NonEmptyArray.toArray ps)) && goR true true (stripEffectLambda inner)
                     _ -> false
                 _ -> case inlineArrayIntrinsicParts fn argsArr of
                   Just ai -> Array.any (goR inLoop false) ai.extras || (not (Array.elem target ai.params) && goR inLoop false ai.cbBody)
                   Nothing -> Array.any (goR inLoop false) (exprChildren e)
        UncurriedApp fn as
          | isOwningCall inLoop fn as -> true
          | Just ai <- inlineArrayIntrinsicParts fn as ->
              Array.any (goR inLoop false) ai.extras || (not (Array.elem target ai.params) && goR inLoop false ai.cbBody)
        UncurriedEffectApp fn as
          | isOwningCall inLoop fn as -> true
          | otherwise -> Array.any (goR inLoop false) (exprChildren e)
        Branch pairs def ->
          Array.any (\(Pair c a) -> goR inLoop false c || goR inLoop inSt a) (NonEmptyArray.toArray pairs) || goR inLoop inSt def
        Let mbId lvl v b ->
          let nm = identOf mbId lvl
          in case matchTailUnitJoin nm v b of
            Just joinBody -> goR inLoop inSt joinBody || (nm /= target && goR inLoop inSt b)
            Nothing -> goR inLoop false v || (nm /= target && goR inLoop inSt b) || (nm /= target && varMayFlow cMap target v && varConsumedForReuse cMap false nm b)
        LetRec _ bs b -> case matchDirectLetRec bs b of
          Just lr ->
            let shadowedLr = lr.nSan == target || Array.elem target lr.params
            in (not shadowedLr && goR true false lr.lrBody) || (lr.nSan /= target && goR inLoop inSt b)
          Nothing -> false
        Abs _ _ -> false
        UncurriedAbs _ _ -> false
        UncurriedEffectAbs _ _ -> false
        _ -> Array.any (goR inLoop false) (exprChildren e)
    walkValBorrowUse callsOnly selfName knownBorrows target = goU false
      where
      isReadArrayCall fn args = case directCallName modNameStr fn of
        Just fnNm ->
          (fnNm == "Data_Array_indexImpl" || fnNm == "Data_Array_unsafeIndexImpl" || fnNm == "Data_Array_length" || fnNm == "Data_Array_slice")
            && Array.any (\a -> localVarName a == Just target) args
        Nothing -> false
      isReadMapCall fn args = case directCallName modNameStr fn of
        Just fnNm ->
          (fnNm == "Data_Map_Internal_lookup" || fnNm == "Data_Map_Internal_member"
            || fnNm == "Data_Map_Internal_size" || fnNm == "Data_Map_Internal_isEmpty"
            || fnNm == "Data_Map_Internal_keys" || fnNm == "Data_Map_Internal_values"
            || fnNm == "Data_Map_Internal_toUnfoldable" || fnNm == "Data_Map_Internal_foldl"
            || fnNm == "Data_Map_Internal_foldr" || fnNm == "Data_Map_Internal_findMin"
            || fnNm == "Data_Map_Internal_findMax" || fnNm == "Data_Map_Internal_lookupLE"
            || fnNm == "Data_Map_Internal_lookupGE" || fnNm == "Data_Map_Internal_lookupLT"
            || fnNm == "Data_Map_Internal_lookupGT" || fnNm == "Data_Set_member"
            || fnNm == "Data_Set_size" || fnNm == "Data_Set_isEmpty")
            && maybe false (\a -> localVarName a == Just target) (Array.last args)
        Nothing -> false
      isBorrowedCallArg fn args = case directCallName modNameStr fn of
        Just fnNm | not callsOnly || fnNm /= selfName -> case Map.lookup fnNm knownBorrows of
          Just bIdxs ->
            Array.any (\(Tuple i a) -> Set.member i bIdxs && localVarName a == Just target)
              (Array.mapWithIndex Tuple args)
          Nothing -> false
        _ -> false
      goU inSt e@(NeutralExpr syn) = if not inSt && isEffectNode e then false else case syn of
        Typed _ inner -> goU inSt inner
        Syn.TypeApp inner _ -> goU inSt inner
        EffectDefer inner -> if inSt then goU true inner else false
        UncurriedEffectAbs [] inner -> if inSt then goU true inner else false
        EffectPure inner -> goU false inner
        EffectBind mbId lvl v b ->
          if not inSt then false
          else goU true v || (identOf mbId lvl /= target && goU true b)
        Accessor base (GetProp _) | not callsOnly && localVarName base == Just target -> true
        Accessor base (GetIndex _) | not callsOnly && localVarName base == Just target -> true
        Accessor base (GetCtorField _ _ _ _ _ _) | not callsOnly && localVarName base == Just target -> true
        PrimOp (Op1 (OpIsTag _) a) | not callsOnly && localVarName a == Just target -> true
        PrimOp (Op1 OpArrayLength a) | not callsOnly && localVarName a == Just target -> true
        PrimOp (Op2 OpArrayIndex a _) | not callsOnly && localVarName a == Just target -> true
        App fn as ->
          let argsArr = NonEmptyArray.toArray as
          in if (not callsOnly && (localVarName fn == Just target || isReadArrayCall fn argsArr || isReadMapCall fn argsArr)) || isBorrowedCallArg fn argsArr then true
             else case matchInlineSTRun fn argsArr of
               Just action -> goU true action
               Nothing -> case (if inSt then inlineEffectLoopCall modNameStr fn argsArr else Nothing) of
                 Just (InlineForLoop false lo hi lpBody) ->
                   goU false lo || goU false hi || case stripCodegenWrappers lpBody of
                     NeutralExpr (Abs ps inner) ->
                       not (Array.any (\(Tuple m l) -> identOf m l == target) (NonEmptyArray.toArray ps)) && goU true (stripEffectLambda inner)
                     _ -> false
                 Just (InlineWhileLoop false cond lpBody) ->
                   goU true (stripEffectLambda cond) || goU true (stripEffectLambda lpBody)
                 Just (InlineUntilLoop false cond) ->
                   goU true (stripEffectLambda cond)
                 Just (InlineForeachLoop false arr lpBody) ->
                   goU false arr || case stripCodegenWrappers lpBody of
                     NeutralExpr (Abs ps inner) ->
                       not (Array.any (\(Tuple m l) -> identOf m l == target) (NonEmptyArray.toArray ps)) && goU true (stripEffectLambda inner)
                     _ -> false
                 _ -> case inlineArrayIntrinsicParts fn argsArr of
                   Just ai -> Array.any (goU false) ai.extras || (not (Array.elem target ai.params) && goU false ai.cbBody)
                   Nothing -> Array.any (goU false) (exprChildren e)
        UncurriedApp fn as
          | (not callsOnly && (localVarName fn == Just target || isReadArrayCall fn as || isReadMapCall fn as)) || isBorrowedCallArg fn as -> true
          | Just ai <- inlineArrayIntrinsicParts fn as ->
              Array.any (goU false) ai.extras || (not (Array.elem target ai.params) && goU false ai.cbBody)
        Branch pairs def ->
          let arms = Array.snoc (map (\(Pair _ b) -> b) (NonEmptyArray.toArray pairs)) def
          in (not callsOnly && Array.any (\a -> not (exprMentionsVar target a)) arms)
            || Array.any (\(Pair c a) -> goU false c || goU inSt a) (NonEmptyArray.toArray pairs)
            || goU inSt def
        Let mbId lvl v b ->
          let nm = identOf mbId lvl
          in case matchTailUnitJoin nm v b of
            Just joinBody -> goU inSt joinBody || (nm /= target && goU inSt b)
            Nothing -> goU false v || (nm /= target && goU inSt b)
        LetRec _ bs b -> case matchDirectLetRec bs b of
          Just lr ->
            let shadowedLr = lr.nSan == target || Array.elem target lr.params
            in (not shadowedLr && goU false lr.lrBody) || (lr.nSan /= target && goU inSt b)
          Nothing -> false
        Abs _ _ -> false
        UncurriedAbs _ _ -> false
        UncurriedEffectAbs _ _ -> false
        _ -> Array.any (goU false) (exprChildren e)
    hasValBorrowUse = walkValBorrowUse false ""
    hasBorrowedCallArg = walkValBorrowUse true
    extractConsumedSpec (Tuple (Ident rawNm) expr) =
      let identName = modNameStr <> "_" <> sanitizeIdent rawNm
          fnTy = fromMaybe Any (Map.lookup identName aritiesMap)
          argTypes = extractAllArgTypes fnTy
          innerExpr = case expr of
            NeutralExpr (Typed _ inner) -> inner
            _ -> expr
      in if rawNm == "main" || (not (Set.member identName calledFns) && not (Set.member identName exportedNames)) || Array.null argTypes || isEffectNode innerExpr then Nothing
         else case extractAbsParams (Array.length argTypes) innerExpr of
           Just (Tuple params body) | not (isEffectNode body) && exprSizeWithin (if containsInlineSTRun body then 900 else 120000) body ->
             let deduped = dedupArgs params
                 retIsClosedRecArr = case unwrapType (extractFinalRetType fnTy) of
                   Array elTy -> case unwrapType elTy of
                     Record (Row _ Nothing) -> true
                     _ -> false
                   _ -> false
                 valParams = Array.mapMaybe (\(Tuple i (Tuple pNm ty)) ->
                   let pSan = sanitizeIdent pNm
                       repr = codegenExprTypeWithValueEnums valueEnums modNameStr false ty
                       pIsClosedRecArr = case unwrapType ty of
                         Array elTy -> case unwrapType elTy of
                           Record (Row _ Nothing) -> true
                           _ -> false
                         _ -> false
                   in if pSan /= "_" && isBorrowableRepr repr && exprMentionsVar pSan body
                        then Just { idx: i, pSan, allowSmallBindReuse: retIsClosedRecArr && pIsClosedRecArr }
                        else Nothing
                 ) (Array.mapWithIndex Tuple (Array.zip deduped argTypes))
             in if Array.null valParams then Nothing else Just { identName, body, valParams }
           _ -> Nothing
    consumedSpecs = Array.concatMap (\g -> Array.mapMaybe extractConsumedSpec g.bindings) groups
    stepConsumed curMap = Map.fromFoldable $ Array.mapMaybe (\s ->
      let curSet = fromMaybe Set.empty (Map.lookup s.identName curMap)
          nextSet = Set.fromFoldable $ Array.mapMaybe (\p ->
            if Set.member p.idx curSet || varConsumedForReuse curMap p.allowSmallBindReuse p.pSan s.body
              then Just p.idx
              else Nothing) s.valParams
      in if Set.isEmpty nextSet then Nothing else Just (Tuple s.identName nextSet)
    ) consumedSpecs
    fixpointConsumed n curMap
      | n <= 0 = curMap
      | otherwise =
          let nextMap = stepConsumed curMap
          in if nextMap == curMap then curMap else fixpointConsumed (n - 1) nextMap
    consumedMap = fixpointConsumed 5 Map.empty
    analyzeCandidate isSelfRec (Tuple (Ident rawNm) expr) =
      let identName = modNameStr <> "_" <> sanitizeIdent rawNm
          fnTy = fromMaybe Any (Map.lookup identName aritiesMap)
          argTypes = extractAllArgTypes fnTy
          innerExpr = case expr of
            NeutralExpr (Typed _ inner) -> inner
            _ -> expr
          fnConsumed = fromMaybe Set.empty (Map.lookup identName consumedMap)
      in if rawNm == "main" || Set.member identName excluded || (not (Set.member identName calledFns) && not (Set.member identName exportedNames)) || Array.null argTypes || isEffectNode innerExpr then Nothing
         else case extractAbsParams (Array.length argTypes) innerExpr of
           Just (Tuple params body) | not (isEffectNode body) ->
             let isSTRun = containsInlineSTRun body
             in if not (exprSizeWithin (if isSTRun then 900 else 120000) body) then Nothing
                else
                  let deduped = dedupArgs params
                      retRepr = codegenExprTypeWithValueEnums valueEnums modNameStr true (extractFinalRetType fnTy)
                      mbLoop = if isSelfRec then Just { name: identName, params: deduped, view: Nothing, tco: true, impl: Nothing, captures: [], int32Vars: Set.empty } else Nothing
                      tailVarying =
                        if isSelfRec && hasTailSelfCall modNameStr mbLoop body then
                          varyingLoopParams modNameStr identName deduped body
                        else Set.empty
                      elig = Array.mapMaybe (\(Tuple i (Tuple pNm ty)) ->
                        let pSan = sanitizeIdent pNm
                            repr = codegenExprTypeWithValueEnums valueEnums modNameStr false ty
                        in if pSan /= "_"
                              && isBorrowableRepr repr
                              && not (Set.member pSan tailVarying)
                              && exprMentionsVar pSan body
                              && localVarName (stripCodegenWrappers body) /= Just pSan
                              && not (varCapturedInClosure pSan body)
                              && not (Set.member i fnConsumed)
                              && not (isRcRepr repr && retRepr == repr && constructsRepr repr body)
                           then Just { idx: i, pSan }
                           else Nothing
                      ) (Array.mapWithIndex Tuple (Array.zip deduped argTypes))
                  in if Array.null elig then Nothing else Just { identName, body, elig, isSTRun, isSmallST: isSTRun && exprSizeWithin 150 body }
           _ -> Nothing
    candidates = Array.concatMap (\g ->
      let isSelfRec = g.recursive && Array.length g.bindings == 1
      in Array.mapMaybe (analyzeCandidate isSelfRec) g.bindings) groups
    stepMap curMap =
      let known = Map.union knownBorrowsSeed curMap
      in Map.fromFoldable $ Array.mapMaybe (\c ->
        let curSet = fromMaybe Set.empty (Map.lookup c.identName curMap)
            stEligible =
              not c.isSTRun
                || c.isSmallST
                || Array.any (\e -> hasBorrowedCallArg c.identName known e.pSan c.body) c.elig
            nextSet =
              if not stEligible then curSet
              else Set.fromFoldable $ Array.mapMaybe (\e ->
                if Set.member e.idx curSet || hasValBorrowUse known e.pSan c.body
                  then Just e.idx
                  else Nothing) c.elig
        in if Set.isEmpty nextSet then Nothing else Just (Tuple c.identName nextSet)
      ) candidates
    fixpoint n curMap
      | n <= 0 = curMap
      | otherwise =
          let nextMap = stepMap curMap
          in if nextMap == curMap then curMap else fixpoint (n - 1) nextMap
  in fixpoint 6 Map.empty

-- | Exported cross-module `&Value` (`pub fn ...__vborrow`) companions whose
-- | signatures are crate-independent and guaranteed not to conflict with
-- | intra-module companions (`adtBorrow`, `arena`, `scopedEnv`, `stringInto`,
-- | `linearList`, `unboxedRet`).
computeModuleExportedValBorrowFns
  :: ValueEnums
  -> Map.Map String ExprType
  -> Map.Map String (Set.Set Int)
  -> Set.Set String
  -> Module Ann
  -> BackendModule
  -> Map.Map String (Set.Set Int)
computeModuleExportedValBorrowFns valueEnums globalArities knownBorrowsSeed blockedExported (Module coreFnMod) backendMod =
  computeModuleExportedValBorrowFnsWithExports valueEnums globalArities knownBorrowsSeed blockedExported (Set.fromFoldable coreFnMod.exports) backendMod

computeModuleExportedValBorrowFnsWithExports
  :: ValueEnums
  -> Map.Map String ExprType
  -> Map.Map String (Set.Set Int)
  -> Set.Set String
  -> Set.Set Ident
  -> BackendModule
  -> Map.Map String (Set.Set Int)
computeModuleExportedValBorrowFnsWithExports valueEnums globalArities knownBorrowsSeed blockedExported exportedIdents backendMod =
  let modNameStr = String.replaceAll (Pattern ".") (Replacement "_") (unwrap backendMod.name)
      isStdMod =
        modNameStr == "Data_Map_Internal" || modNameStr == "Data_Map"
          || modNameStr == "Data_List_Types" || modNameStr == "Data_List"
          || modNameStr == "Data_Array" || modNameStr == "Data_String_CodeUnits"
          || modNameStr == "Data_String_CodePoints" || modNameStr == "Data_String_Common"
      exportedNames = Set.map (\(Ident n) -> modNameStr <> "_" <> sanitizeIdent n) exportedIdents
      adtModOf path = case Array.init path of
        Just segs | not (Array.null segs) -> Just (String.joinWith "_" segs)
        _ -> Nothing
      isNonRecCrossAdtArg ty = case unwrapType ty of
        ADT _ path _ -> case adtModOf path of
          Just m -> m /= modNameStr && m /= "Data_List_Types"
          Nothing -> false
        _ -> false
      isNonRecCrossAdtRet ty = case unwrapType ty of
        ADT _ path _ -> case adtModOf path of
          Just m ->
            m /= modNameStr
              && m /= "Data_List_Types"
              && m /= "Data_Maybe"
              && m /= "Data_Tuple"
              && m /= "Data_Either"
          Nothing -> false
        _ -> false
      isSimpleCrossArg isRec ty = case unwrapType ty of
        Int -> true
        Number -> true
        Boolean -> true
        Char -> true
        String -> true
        Unit -> true
        Any -> true
        TypeVar _ -> true
        Record _ -> true
        Array _ -> true
        ADT "Map" [ "Data", "Map", "Internal", "Map" ] _ -> true
        _ -> not isRec && isNonRecCrossAdtArg ty
      isSimpleCrossRet isRec ty = case unwrapType ty of
        Int -> true
        Number -> true
        Boolean -> true
        Char -> true
        String -> true
        Unit -> true
        Any -> true
        TypeVar _ -> true
        Array _ -> true
        _ -> not isRec && isNonRecCrossAdtRet ty
      isMapArg ty = case unwrapType ty of
        ADT "Map" [ "Data", "Map", "Internal", "Map" ] _ -> true
        _ -> false
      eligExported = Set.fromFoldable $ Array.concatMap (\g ->
        Array.mapMaybe (\(Tuple (Ident rawNm) expr) ->
          let identName = modNameStr <> "_" <> sanitizeIdent rawNm
              fnTy = fromMaybe Any (Map.lookup identName globalArities)
              argTypes = extractAllArgTypes fnTy
              retType = extractFinalRetType fnTy
              innerExpr = case expr of
                NeutralExpr (Typed _ inner) -> inner
                _ -> expr
          in if rawNm == "main"
                || not (Set.member identName exportedNames)
                || Set.member identName blockedExported
                || Array.null argTypes
                || isEffectNode innerExpr
                || not (Array.all (isSimpleCrossArg g.recursive) argTypes)
                || not (isSimpleCrossRet g.recursive retType)
                || (g.recursive && Array.any isMapArg argTypes)
             then Nothing
             else Just identName
        ) g.bindings
      ) backendMod.bindings
      nonEligExported = Set.fromFoldable $ Array.concatMap (\g ->
        Array.mapMaybe (\(Tuple (Ident rawNm) _) ->
          let identName = modNameStr <> "_" <> sanitizeIdent rawNm
          in if Set.member identName eligExported then Nothing else Just identName
        ) g.bindings
      ) backendMod.bindings
  in if isStdMod || Set.isEmpty eligExported then Map.empty
     else
       let computed = computeValBorrowFnsWithExports valueEnums modNameStr globalArities knownBorrowsSeed eligExported (Set.union blockedExported nonEligExported) backendMod.bindings
       in Map.filterWithKey (\k _ -> Set.member k eligExported) computed

-- | Compute local `valBorrowFns` for a module, ensuring every exported entry
-- | matches `computeModuleExportedValBorrowFns` identically for cross-module ABI.
computeSyncedLocalValBorrowFns
  :: ValueEnums
  -> String
  -> Map.Map String ExprType
  -> Map.Map String (Set.Set Int)
  -> Map.Map String (Set.Set Int)
  -> Set.Set Ident
  -> Set.Set String
  -> Set.Set String
  -> BackendModule
  -> Array (BackendBindingGroup Ident NeutralExpr)
  -> Map.Map String (Set.Set Int)
computeSyncedLocalValBorrowFns valueEnums modNameStr aritiesMap exportKnownBorrowsSeed knownBorrowsSeed exportedIdents localExcluded exportBlocked backendMod namedGroups =
  let exportedMap = computeModuleExportedValBorrowFnsWithExports valueEnums aritiesMap exportKnownBorrowsSeed exportBlocked exportedIdents backendMod
      rawLocal = computeValBorrowFnsWithExports valueEnums modNameStr aritiesMap knownBorrowsSeed Set.empty localExcluded namedGroups
      privateLocal = Map.filterWithKey (\k _ -> not (Map.member k exportedMap)) rawLocal
      safeExported = Map.filterWithKey (\k _ -> not (Set.member k localExcluded)) exportedMap
  in Map.union safeExported privateLocal
