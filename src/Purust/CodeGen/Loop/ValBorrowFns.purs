-- | Whole-module `&Value` (`__vborrow`) specialization analysis.
module Purust.CodeGen.Loop.ValBorrowFns
  ( computeValBorrowFns
  ) where

import Prelude
import PureScript.Backend.Optimizer.Syntax (BackendAccessor(..), BackendOperator(..), BackendOperator1(..), BackendSyntax(..), Pair(..))
import PureScript.Backend.Optimizer.Syntax as Syn
import PureScript.Backend.Optimizer.Convert (BackendBindingGroup)
import PureScript.Backend.Optimizer.Semantics (NeutralExpr(..))
import Purust.DataLayout (ValueEnums)
import PureScript.Backend.Optimizer.CoreFn (ExprType(..), Ident(..), Literal(..), ModuleName(..), ProperName(..), Qualified(..))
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
import Purust.CodeGen.Types (ArrayIntrinsic(..))
import Purust.CodeGen.Ir.Core (dedupArgs, directSelfCallsOnly, exprSizeWithin, hasTailSelfCall)
import Purust.CodeGen.Ir.TailJoin (matchTailUnitJoin)
import Purust.CodeGen.Ir.Analysis (varyingLoopParams)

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
    varCapturedInClosure target = goC
      where
      goC e@(NeutralExpr syn) = case syn of
        Abs _ _ -> exprMentionsVar target e
        UncurriedAbs _ _ -> exprMentionsVar target e
        UncurriedEffectAbs _ _ -> exprMentionsVar target e
        LetRec _ bs b -> case matchDirectLetRec bs b of
          Just lr ->
            let shadowedLr = lr.nSan == target || Array.elem target lr.params
            in (not shadowedLr && goC lr.lrBody) || (lr.nSan /= target && goC b)
          Nothing -> exprMentionsVar target e
        App fn as -> case inlineArrayIntrinsicParts fn (NonEmptyArray.toArray as) of
          Just ai -> Array.any goC ai.extras || (not (Array.elem target ai.params) && goC ai.cbBody)
          Nothing -> Array.any goC (exprChildren e)
        UncurriedApp fn as -> case inlineArrayIntrinsicParts fn as of
          Just ai -> Array.any goC ai.extras || (not (Array.elem target ai.params) && goC ai.cbBody)
          Nothing -> Array.any goC (exprChildren e)
        Let mbId lvl v b ->
          let nm = identOf mbId lvl
          in case matchTailUnitJoin nm v b of
            Just joinBody -> goC joinBody || (nm /= target && goC b)
            Nothing -> goC v || (nm /= target && goC b)
        _ -> Array.any goC (exprChildren e)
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
    varConsumedForReuse cMap allowSmallBindReuse target = goR false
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
      goR inLoop e@(NeutralExpr syn) = case syn of
        Typed _ inner -> goR inLoop inner
        Syn.TypeApp inner _ -> goR inLoop inner
        Update base _ | rootOf base == Just target -> true
        App fn as
          | isOwningCall inLoop fn (NonEmptyArray.toArray as) -> true
          | Just ai <- inlineArrayIntrinsicParts fn (NonEmptyArray.toArray as) ->
              Array.any (goR inLoop) ai.extras || (not (Array.elem target ai.params) && goR inLoop ai.cbBody)
        UncurriedApp fn as
          | isOwningCall inLoop fn as -> true
          | Just ai <- inlineArrayIntrinsicParts fn as ->
              Array.any (goR inLoop) ai.extras || (not (Array.elem target ai.params) && goR inLoop ai.cbBody)
        Let mbId lvl v b ->
          let nm = identOf mbId lvl
          in case matchTailUnitJoin nm v b of
            Just joinBody -> goR inLoop joinBody || (nm /= target && goR inLoop b)
            Nothing -> goR inLoop v || (nm /= target && goR inLoop b) || (nm /= target && varMayFlow cMap target v && varConsumedForReuse cMap false nm b)
        LetRec _ bs b -> case matchDirectLetRec bs b of
          Just lr ->
            let shadowedLr = lr.nSan == target || Array.elem target lr.params
            in (not shadowedLr && goR true lr.lrBody) || (lr.nSan /= target && goR inLoop b)
          Nothing -> false
        Abs _ _ -> false
        UncurriedAbs _ _ -> false
        UncurriedEffectAbs _ _ -> false
        _ -> Array.any (goR inLoop) (exprChildren e)
    hasValBorrowUse knownBorrows target = goU
      where
      isReadArrayCall fn args = case directCallName modNameStr fn of
        Just fnNm ->
          (fnNm == "Data_Array_indexImpl" || fnNm == "Data_Array_length" || fnNm == "Data_Array_slice")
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
      isBorrowedCallArg fn args = case directCallName modNameStr fn >>= \fnNm -> Map.lookup fnNm knownBorrows of
        Just bIdxs ->
          Array.any (\(Tuple i a) -> Set.member i bIdxs && localVarName a == Just target)
            (Array.mapWithIndex Tuple args)
        Nothing -> false
      goU e@(NeutralExpr syn) = if isEffectNode e then false else case syn of
        Typed _ inner -> goU inner
        Syn.TypeApp inner _ -> goU inner
        Accessor base (GetProp _) | localVarName base == Just target -> true
        Accessor base (GetCtorField _ _ _ _ _ _) | localVarName base == Just target -> true
        PrimOp (Op1 (OpIsTag _) a) | localVarName a == Just target -> true
        App fn as
          | localVarName fn == Just target || isReadArrayCall fn (NonEmptyArray.toArray as) || isReadMapCall fn (NonEmptyArray.toArray as) || isBorrowedCallArg fn (NonEmptyArray.toArray as) -> true
          | Just ai <- inlineArrayIntrinsicParts fn (NonEmptyArray.toArray as) ->
              Array.any goU ai.extras || (not (Array.elem target ai.params) && goU ai.cbBody)
        UncurriedApp fn as
          | localVarName fn == Just target || isReadArrayCall fn as || isReadMapCall fn as || isBorrowedCallArg fn as -> true
          | Just ai <- inlineArrayIntrinsicParts fn as ->
              Array.any goU ai.extras || (not (Array.elem target ai.params) && goU ai.cbBody)
        Branch pairs def ->
          let arms = Array.snoc (map (\(Pair _ b) -> b) (NonEmptyArray.toArray pairs)) def
          in Array.any (\a -> not (exprMentionsVar target a)) arms || Array.any goU (exprChildren e)
        Let mbId lvl v b ->
          let nm = identOf mbId lvl
          in case matchTailUnitJoin nm v b of
            Just joinBody -> goU joinBody || (nm /= target && goU b)
            Nothing -> goU v || (nm /= target && goU b)
        LetRec _ bs b -> case matchDirectLetRec bs b of
          Just lr ->
            let shadowedLr = lr.nSan == target || Array.elem target lr.params
            in (not shadowedLr && goU lr.lrBody) || (lr.nSan /= target && goU b)
          Nothing -> false
        Abs _ _ -> false
        UncurriedAbs _ _ -> false
        UncurriedEffectAbs _ _ -> false
        _ -> Array.any goU (exprChildren e)
    extractConsumedSpec (Tuple (Ident rawNm) expr) =
      let identName = modNameStr <> "_" <> sanitizeIdent rawNm
          fnTy = fromMaybe Any (Map.lookup identName aritiesMap)
          argTypes = extractAllArgTypes fnTy
          innerExpr = case expr of
            NeutralExpr (Typed _ inner) -> inner
            _ -> expr
      in if rawNm == "main" || not (Set.member identName calledFns) || Array.null argTypes || isEffectNode innerExpr then Nothing
         else case extractAbsParams (Array.length argTypes) innerExpr of
           Just (Tuple params body) | not (isEffectNode body) && exprSizeWithin 120000 body ->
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
      in if rawNm == "main" || Set.member identName excluded || not (Set.member identName calledFns) || Array.null argTypes || isEffectNode innerExpr then Nothing
         else case extractAbsParams (Array.length argTypes) innerExpr of
           Just (Tuple params body) | not (isEffectNode body) && exprSizeWithin 120000 body ->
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
             in if Array.null elig then Nothing else Just { identName, body, elig }
           _ -> Nothing
    candidates = Array.concatMap (\g ->
      let isSelfRec = g.recursive && Array.length g.bindings == 1
      in Array.mapMaybe (analyzeCandidate isSelfRec) g.bindings) groups
    stepMap curMap =
      let known = Map.union knownBorrowsSeed curMap
      in Map.fromFoldable $ Array.mapMaybe (\c ->
        let curSet = fromMaybe Set.empty (Map.lookup c.identName curMap)
            nextSet = Set.fromFoldable $ Array.mapMaybe (\e ->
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
  in fixpoint 5 Map.empty
