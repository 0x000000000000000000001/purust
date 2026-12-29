-- | Phase 10.2: Generic `Control.Parallel` pure fork-join lowering on `purust_par`.
-- | 1. Binary & N-ary Applicative pure fork-join:
-- |    `sequential (f <$> parallel (pure e1) <*> parallel (pure e2) ... <*> parallel (pure eK))`
-- |    executes `e1..eK` in parallel via balanced `purust_par::par_join` inside a single
-- |    `purust_aff_from_blocking` (zero per-branch Tokio fibers).
-- | 2. Pure `parTraverse` / `parSequence` on `Data.List.Types.List` and `Data.Map.Internal.Map`
-- |    (preserving exact deterministic order / balanced tree topology via `par_map_slice`).
-- | Effectful branches fall back untouched to `Effect_Aff__sequential`.
module Purust.CodeGen.Array.ParParallel
  ( tryEmitControlParallel
  , tryEmitControlParallelLetRec
  ) where

import Prelude

import Data.Array as Array
import Data.Array.NonEmpty as NonEmptyArray
import Data.Foldable (foldMap)
import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe, isJust)
import Data.Set (Set)
import Data.Set as Set
import Data.Tuple (Tuple(..))
import PureScript.Backend.Optimizer.CoreFn (ExprType(..), Ident(..))
import PureScript.Backend.Optimizer.Semantics (NeutralExpr(..))
import PureScript.Backend.Optimizer.Syntax (BackendAccessor(..), BackendOperator(..), BackendSyntax(..), Level(..), Pair(..))
import Purust.CodeGen.Array.AutoPar (ParOpKind(..), analyzeParBody, estimateExprCost, isPureExprWith, isValueSendSync)
import Purust.CodeGen.Ir.Analysis (argLoopContext)
import Purust.CodeGen.Ir.Core (closureCloneOutsideExpr, enterClosureScope, inferTypeExpr)
import Purust.CodeGen.Ir.Simplify (expandLocalFnCaptures)
import Purust.CodeGen.TypeRepr (boxUnbox, directCallName, extractDirectAbsParams, freeVariables, localIdentOf, localVarName, stripCodegenWrappers)
import Purust.CodeGen.Types (EmitExprFn, LoopContext, ReuseContext)
import Purust.DataLayout (ValueEnums)

data ParCollection
  = ParCollList
  | ParCollMap

derive instance Eq ParCollection

stripCoerce :: String -> NeutralExpr -> NeutralExpr
stripCoerce currentMod e = case stripCodegenWrappers e of
  NeutralExpr (App f as)
    | directCallName currentMod f == Just "Unsafe_Coerce_unsafeCoerce"
    , [ x ] <- NonEmptyArray.toArray as -> stripCoerce currentMod x
  NeutralExpr (UncurriedApp f [ x ])
    | directCallName currentMod f == Just "Unsafe_Coerce_unsafeCoerce" -> stripCoerce currentMod x
  other -> other

unwrapAffPure :: String -> NeutralExpr -> Maybe NeutralExpr
unwrapAffPure currentMod e = case stripCoerce currentMod e of
  NeutralExpr (App f as)
    | directCallName currentMod f == Just "Effect_Aff__pure"
    , [ v ] <- NonEmptyArray.toArray as -> Just v
    | directCallName currentMod f == Just "Control_Applicative_pure"
    , [ d, v ] <- NonEmptyArray.toArray as
    , directCallName currentMod d == Just "Effect_Aff_applicativeAff"
        || directCallName currentMod d == Just "Effect_Aff_applicativeParAff" -> Just v
  NeutralExpr (UncurriedApp f [ v ])
    | directCallName currentMod f == Just "Effect_Aff__pure" -> Just v
  _ -> Nothing

unwrapParBranch :: String -> NeutralExpr -> Maybe NeutralExpr
unwrapParBranch currentMod e = case stripCoerce currentMod e of
  NeutralExpr (App f as)
    | directCallName currentMod f == Just "Effect_Aff__parallel"
    , [ inner ] <- NonEmptyArray.toArray as -> unwrapAffPure currentMod inner
    | directCallName currentMod f == Just "Control_Parallel_Class_parallel"
    , [ d, inner ] <- NonEmptyArray.toArray as
    , directCallName currentMod d == Just "Effect_Aff_parallelAff" -> unwrapAffPure currentMod inner
  NeutralExpr (UncurriedApp f [ inner ])
    | directCallName currentMod f == Just "Effect_Aff__parallel" -> unwrapAffPure currentMod inner
  other -> unwrapAffPure currentMod other

-- | Unwind `apply (apply (... (map f a0) a1) ...) aK` (2 <= args <= 8) on `ParAff`.
matchParApplyChain :: String -> NeutralExpr -> Maybe { combineFn :: NeutralExpr, pureArgs :: Array NeutralExpr }
matchParApplyChain currentMod expr = do
  { fn, args } <- peel [] expr
  if Array.length args < 2 || Array.length args > 8 then Nothing
  else Just { combineFn: fn, pureArgs: args }
  where
  matchApply e = case stripCodegenWrappers e of
    NeutralExpr (App f as) -> case directCallName currentMod f, NonEmptyArray.toArray as of
      Just "Effect_Aff__parAffApply", [ lhs, rhs ] -> Just (Tuple lhs rhs)
      Just "Control_Apply_apply", [ dict, lhs, rhs ]
        | directCallName currentMod dict == Just "Effect_Aff_applyParAff" -> Just (Tuple lhs rhs)
      _, _ -> Nothing
    NeutralExpr (UncurriedApp f [ lhs, rhs ])
      | directCallName currentMod f == Just "Effect_Aff__parAffApply" -> Just (Tuple lhs rhs)
    _ -> Nothing

  matchMap e = case stripCodegenWrappers e of
    NeutralExpr (App f as) -> case directCallName currentMod f, NonEmptyArray.toArray as of
      Just "Effect_Aff__parAffMap", [ fn, arg0 ] -> Just (Tuple fn arg0)
      Just "Data_Functor_map", [ dict, fn, arg0 ]
        | directCallName currentMod dict == Just "Effect_Aff_functorParAff" -> Just (Tuple fn arg0)
      _, _ -> Nothing
    NeutralExpr (UncurriedApp f [ fn, arg0 ])
      | directCallName currentMod f == Just "Effect_Aff__parAffMap" -> Just (Tuple fn arg0)
    _ -> Nothing

  peel acc e = case matchApply e of
    Just (Tuple lhs rhs) -> do
      pureRhs <- unwrapParBranch currentMod rhs
      peel (Array.cons pureRhs acc) lhs
    Nothing -> case matchMap e of
      Just (Tuple fn arg0) -> do
        pureArg0 <- unwrapParBranch currentMod arg0
        Just { fn, args: Array.cons pureArg0 acc }
      Nothing -> case unwrapParBranch currentMod e of
        Just pureFn | not (Array.null acc) -> Just { fn: pureFn, args: acc }
        _ -> Nothing

-- | Match `traverse` / `traverseWithIndex` / `sequence (map ...)` on `List` or `Map` with `ParAff`.
matchParCollectionTrav
  :: String
  -> NeutralExpr
  -> Maybe { coll :: ParCollection, withIndex :: Boolean, fn :: NeutralExpr, collExpr :: NeutralExpr }
matchParCollectionTrav currentMod rawTrav = case stripCodegenWrappers rawTrav of
  NeutralExpr (App fn args) -> matchApp fn (NonEmptyArray.toArray args)
  NeutralExpr (UncurriedApp fn args) -> matchApp fn args
  _ -> Nothing
  where
  collOfDict d = case directCallName currentMod d of
    Just "Data_List_Types_traversableList" -> Just { coll: ParCollList, withIndex: false }
    Just "Data_List_Types_traversableWithIndexList" -> Just { coll: ParCollList, withIndex: true }
    Just "Data_Map_Internal_traversableMap" -> Just { coll: ParCollMap, withIndex: false }
    Just "Data_Map_Internal_traversableWithIndexMap" -> Just { coll: ParCollMap, withIndex: true }
    _ -> Nothing

  unwrapCb arity cb = case stripCodegenWrappers cb of
    NeutralExpr (Abs bs body) | Array.length (NonEmptyArray.toArray bs) == arity ->
      unwrapParBranch currentMod body <#> \v ->
        NeutralExpr (Typed (Func (Array.replicate arity Any) Any) (NeutralExpr (Abs bs v)))
    NeutralExpr (UncurriedAbs bs body) | Array.length bs == arity ->
      NonEmptyArray.fromArray bs >>= \bsNe ->
        unwrapParBranch currentMod body <#> \v ->
          NeutralExpr (Typed (Func (Array.replicate arity Any) Any) (NeutralExpr (Abs bsNe v)))
    _ -> Nothing

  matchMapOf coll e = case stripCodegenWrappers e of
    NeutralExpr (App mf margs) -> case directCallName currentMod mf, NonEmptyArray.toArray margs of
      Just "Data_Functor_map", [ fd, cb, xs ]
        | (coll == ParCollList && directCallName currentMod fd == Just "Data_List_Types_functorList")
            || (coll == ParCollMap && directCallName currentMod fd == Just "Data_Map_Internal_functorMap") ->
            unwrapCb 1 cb <#> \pureFn -> Tuple pureFn xs
      _, _ -> Nothing
    _ -> Nothing

  matchApp tFn tArgs = case stripCodegenWrappers tFn, tArgs of
    NeutralExpr (Accessor dict (GetProp "traverse")), [ appDict, cb, collExpr ]
      | Just { coll } <- collOfDict dict
      , directCallName currentMod appDict == Just "Effect_Aff_applicativeParAff" ->
          unwrapCb 1 cb <#> \fn -> { coll, withIndex: false, fn, collExpr }
    _, [ travDict, appDict, cb, collExpr ]
      | directCallName currentMod tFn == Just "Data_Traversable_traverse"
      , Just { coll } <- collOfDict travDict
      , directCallName currentMod appDict == Just "Effect_Aff_applicativeParAff" ->
          unwrapCb 1 cb <#> \fn -> { coll, withIndex: false, fn, collExpr }
    NeutralExpr (Accessor dict (GetProp "traverseWithIndex")), [ appDict, cb, collExpr ]
      | Just { coll } <- collOfDict dict
      , directCallName currentMod appDict == Just "Effect_Aff_applicativeParAff" ->
          unwrapCb 2 cb <#> \fn -> { coll, withIndex: true, fn, collExpr }
    _, [ travDict, appDict, cb, collExpr ]
      | (directCallName currentMod tFn == Just "Data_TraversableWithIndex_traverseWithIndex"
          || directCallName currentMod tFn == Just "Data_TraversableWithIndex_traverseWithIndexDefault")
      , Just { coll } <- collOfDict travDict
      , directCallName currentMod appDict == Just "Effect_Aff_applicativeParAff" ->
          unwrapCb 2 cb <#> \fn -> { coll, withIndex: true, fn, collExpr }
    NeutralExpr (Accessor dict (GetProp "sequence")), [ appDict, mappedExpr ]
      | Just { coll } <- collOfDict dict
      , directCallName currentMod appDict == Just "Effect_Aff_applicativeParAff" ->
          matchMapOf coll mappedExpr <#> \(Tuple fn collExpr) -> { coll, withIndex: false, fn, collExpr }
    _, [ travDict, appDict, mappedExpr ]
      | directCallName currentMod tFn == Just "Data_Traversable_sequence"
      , Just { coll } <- collOfDict travDict
      , directCallName currentMod appDict == Just "Effect_Aff_applicativeParAff" ->
          matchMapOf coll mappedExpr <#> \(Tuple fn collExpr) -> { coll, withIndex: false, fn, collExpr }
    -- PBO-inlined `Data.List.Types.traversableList.traverse`:
    -- `Effect_Aff__parAffMap reverseList (foldlList (\acc x -> parAffApply (parAffMap flipCons acc) (pure (body x))) (pure Nil) xsList)`
    _, [ _revFn, foldExpr ]
      | directCallName currentMod tFn == Just "Effect_Aff__parAffMap" ->
          matchInlinedListParTrav foldExpr
    _, _ -> Nothing

  matchInlinedListParTrav foldExpr = do
    { stepFn, initExpr, listExpr } <- case stripCodegenWrappers foldExpr of
      NeutralExpr (App f as) -> case stripCodegenWrappers f, NonEmptyArray.toArray as of
        NeutralExpr (Accessor dict (GetProp "foldl")), [ s, i, xs ]
          | directCallName currentMod dict == Just "Data_List_Types_foldableList" -> Just { stepFn: s, initExpr: i, listExpr: xs }
        _, [ dict, s, i, xs ]
          | directCallName currentMod f == Just "Data_Foldable_foldl"
          , directCallName currentMod dict == Just "Data_List_Types_foldableList" -> Just { stepFn: s, initExpr: i, listExpr: xs }
        _, _ -> Nothing
      _ -> Nothing
    -- Init must be `pure Nil`
    initVal <- unwrapAffPure currentMod initExpr
    let isNil = case stripCodegenWrappers initVal of
          NeutralExpr (CtorSaturated _ _ _ (Ident "Nil") []) -> true
          _ -> directCallName currentMod initVal == Just "Data_List_Types_Nil"
    if not isNil then Nothing
    else do
      Tuple ps stepBody <- extractDirectAbsParams 2 stepFn
      accNm <- Array.index ps 0
      elNm <- Array.index ps 1
      -- stepBody = `parAffApply (parAffMap _ acc) (pure valExpr)`
      Tuple lhs rhs <- case stripCodegenWrappers stepBody of
        NeutralExpr (App af aas)
          | directCallName currentMod af == Just "Effect_Aff__parAffApply"
          , [ l, r ] <- NonEmptyArray.toArray aas -> Just (Tuple l r)
        NeutralExpr (UncurriedApp af [ l, r ])
          | directCallName currentMod af == Just "Effect_Aff__parAffApply" -> Just (Tuple l r)
        _ -> Nothing
      lhsAccOk <- case stripCodegenWrappers lhs of
        NeutralExpr (App mf mas)
          | directCallName currentMod mf == Just "Effect_Aff__parAffMap"
          , [ _, aArg ] <- NonEmptyArray.toArray mas
          , localVarName aArg == Just accNm -> Just true
        NeutralExpr (UncurriedApp mf [ _, aArg ])
          | directCallName currentMod mf == Just "Effect_Aff__parAffMap"
          , localVarName aArg == Just accNm -> Just true
        _ -> Nothing
      if not lhsAccOk then Nothing
      else do
        pureVal <- unwrapAffPure currentMod rhs
        let elLvl = case stripCodegenWrappers stepFn of
              NeutralExpr (Abs bs _) -> case Array.index (NonEmptyArray.toArray bs) 1 of
                Just (Tuple mbId lvl) -> Tuple mbId lvl
                Nothing -> Tuple (Just (Ident elNm)) (Level (-94))
              _ -> Tuple (Just (Ident elNm)) (Level (-94))
            fn = NeutralExpr (Typed (Func [ Any ] Any) (NeutralExpr (Abs (NonEmptyArray.singleton elLvl) pureVal)))
        Just { coll: ParCollList, withIndex: false, fn, collExpr: listExpr }

-- | Build a balanced binary tree of `purust_core::purust_par::par_join(...)` calls for 2..8 expressions.
emitBalancedParJoin :: Array String -> { pat :: String, expr :: String }
emitBalancedParJoin exprs = go 0 (Array.length exprs)
  where
  go lo hi
    | hi - lo <= 1 =
        { pat: "__pj_r" <> show lo
        , expr: "(move || { " <> fromMaybe "purust_core::Value::Unit" (Array.index exprs lo) <> " })()"
        }
    | hi - lo == 2 =
        let e0 = fromMaybe "purust_core::Value::Unit" (Array.index exprs lo)
            e1 = fromMaybe "purust_core::Value::Unit" (Array.index exprs (lo + 1))
        in { pat: "(__pj_r" <> show lo <> ", __pj_r" <> show (lo + 1) <> ")"
           , expr: "purust_core::purust_par::par_join(move || { " <> e0 <> " }, move || { " <> e1 <> " })"
           }
    | otherwise =
        let mid = lo + ((hi - lo) / 2)
            l = go lo mid
            r = go mid hi
        in { pat: "(" <> l.pat <> ", " <> r.pat <> ")"
           , expr: "purust_core::purust_par::par_join(move || { " <> l.expr <> " }, move || { " <> r.expr <> " })"
           }

tryEmitControlParallel
  :: EmitExprFn
  -> Map String String
  -> ValueEnums
  -> String
  -> Set String
  -> ReuseContext
  -> Maybe LoopContext
  -> Map String ExprType
  -> Map String (Array (Tuple String ExprType))
  -> Map String ExprType
  -> Set String
  -> NeutralExpr
  -> Maybe String
tryEmitControlParallel emitExpr renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound alive inner
  | not reuseContext.threadedMode || not reuseContext.autoPar = Nothing
  | isJust reuseContext.activeArena || isJust reuseContext.activeScopedEnv = Nothing
  | otherwise = case tryEmitParApply of
      Just code -> Just code
      Nothing -> tryEmitParCollection
  where
  affPrefix = if currentMod == "Effect_Aff" then "crate::" else "Purs_Effect_Aff::"
  baseCtx = reuseContext { targetArrayPush = Nothing, targetUnboxedRet = Nothing }

  -- 10.2A: N-ary Applicative fork-join
  tryEmitParApply = do
    { combineFn, pureArgs } <- matchParApplyChain currentMod inner
    let allExprs = Array.cons combineFn pureArgs
        allPure = Array.all (isPureExprWith currentMod baseCtx.localPureFns Set.empty) pureArgs
        innerCtx = enterClosureScope [] baseCtx
        allFvs = expandLocalFnCaptures innerCtx.localDirectFns (Array.foldl (\s e -> Set.union s (freeVariables e)) Set.empty allExprs)
        capturesOk = Array.all (\v -> case Map.lookup v bound of
          Just ty -> isValueSendSync true valueEnums currentMod ty
          Nothing -> false
        ) (Array.fromFoldable allFvs)
        totalCost = Array.foldl (\acc e ->
          let c = estimateExprCost currentMod baseCtx.localPureFns Set.empty e
          in acc + (if c.hasLoop then max 64 c.ops else c.ops)
        ) 0 pureArgs
    if not allPure || not capturesOk || totalCost < 16 then Nothing
    else
      let
        capVars = Array.filter (\v -> Map.member v bound) (Array.sort (Array.fromFoldable allFvs))
        capSaves = foldMap (\v -> "    let __pj_cap_" <> v <> " = " <> closureCloneOutsideExpr baseCtx v <> ";\n") capVars
        emitBoxedBranch e =
          let branchCaps = Array.filter (\v -> Map.member v bound) (Array.sort (Array.fromFoldable (expandLocalFnCaptures innerCtx.localDirectFns (freeVariables e))))
              bindLines = foldMap (\v -> "let mut " <> v <> " = __pj_cap_" <> v <> ".clone(); ") branchCaps
              raw = emitExpr renames valueEnums currentMod allZeroArity innerCtx Nothing aritiesMap globalClassFields bound (Set.fromFoldable branchCaps) false e
              boxed = boxUnbox renames valueEnums globalClassFields currentMod Any (inferTypeExpr currentMod aritiesMap globalClassFields bound e) raw
          in bindLines <> boxed
        branchCodes = Array.mapWithIndex (\i e ->
          let branchCaps = Array.filter (\v -> Map.member v bound) (Array.sort (Array.fromFoldable (expandLocalFnCaptures innerCtx.localDirectFns (freeVariables e))))
              preClones = foldMap (\v -> "let __pj_b" <> show i <> "_" <> v <> " = __pj_cap_" <> v <> ".clone();\n") branchCaps
              bindInside = foldMap (\v -> "let mut " <> v <> " = __pj_b" <> show i <> "_" <> v <> "; ") branchCaps
              raw = emitExpr renames valueEnums currentMod allZeroArity innerCtx Nothing aritiesMap globalClassFields bound (Set.fromFoldable branchCaps) false e
              boxed = boxUnbox renames valueEnums globalClassFields currentMod Any (inferTypeExpr currentMod aritiesMap globalClassFields bound e) raw
          in { preClones, body: bindInside <> boxed }
        ) pureArgs
        allPreClones = foldMap _.preClones branchCodes
        tree = emitBalancedParJoin (map _.body branchCodes)
        fnCode = emitBoxedBranch combineFn
        applyChain = Array.foldl (\acc i -> "(" <> acc <> ").call_func1(__pj_r" <> show i <> ")") fnCode (Array.range 0 (Array.length pureArgs - 1))
      in Just $
        "{\n"
          <> capSaves
          <> "    " <> affPrefix <> "purust_aff_from_blocking(purust_core::Value::Func1(purust_core::Func1::Shared(std::rc::Rc::new(move |_| {\n"
          <> allPreClones
          <> "        let " <> tree.pat <> " = " <> tree.expr <> ";\n"
          <> "        " <> applyChain <> "\n"
          <> "    }))))\n}"

  -- 10.2B: Pure parTraverse / parSequence on List & Map
  tryEmitParCollection = do
    { coll, withIndex, fn, collExpr } <- matchParCollectionTrav currentMod inner
    let arity = if withIndex then 2 else 1
    Tuple params body <- extractDirectAbsParams arity fn
    plan <- analyzeParBody valueEnums currentMod baseCtx bound params ParMap body
    let
      collRaw = emitExpr renames valueEnums currentMod allZeroArity baseCtx (argLoopContext mbLoop) aritiesMap globalClassFields bound (Set.union alive (freeVariables fn)) false collExpr
      collTy = inferTypeExpr currentMod aritiesMap globalClassFields bound collExpr
      collCode = boxUnbox renames valueEnums globalClassFields currentMod Any collTy collRaw
      paramSet = Set.fromFoldable (Array.filter (_ /= "_") params)
      innerCtx = enterClosureScope params baseCtx
      capVars = Array.filter (\v -> Map.member v bound) (Array.sort (Array.fromFoldable (expandLocalFnCaptures innerCtx.localDirectFns (Set.difference (freeVariables fn) paramSet))))
      capSaves = foldMap (\v -> "    let __pc_cap_" <> v <> " = " <> closureCloneOutsideExpr baseCtx v <> ";\n") capVars
      capBinds = foldMap (\v -> "            let mut " <> v <> " = __pc_cap_" <> v <> ".clone();\n") capVars
      bodyBound = case params of
        [ p0 ] -> if p0 == "_" then bound else Map.insert p0 Any bound
        [ p0, p1 ] ->
          let b0 = if p0 == "_" then bound else Map.insert p0 (if coll == ParCollList then Int else Any) bound
          in if p1 == "_" then b0 else Map.insert p1 Any b0
        _ -> bound
      bodyRaw = emitExpr renames valueEnums currentMod allZeroArity innerCtx Nothing aritiesMap globalClassFields bodyBound (Set.fromFoldable capVars) false body
      bodyBoxed = boxUnbox renames valueEnums globalClassFields currentMod Any (inferTypeExpr currentMod aritiesMap globalClassFields bodyBound body) bodyRaw
      minChunk = max 1 plan.minChunk
    case coll of
      ParCollList ->
        let listPrefix = if currentMod == "Data_List_Types" then "crate::" else "Purs_Data_List_Types::"
            p0 = fromMaybe "_" (Array.index params 0)
            p1 = fromMaybe "_" (Array.index params 1)
            callPar =
              if withIndex then
                "purust_core::purust_par::par_map_indexed_slice(&__pc_items, " <> show minChunk <> "usize, |__pc_idx, __pc_el| {\n"
                  <> capBinds
                  <> (if p0 == "_" then "" else "            let mut " <> p0 <> ": i64 = __pc_idx as i64;\n")
                  <> (if p1 == "_" then "" else "            let mut " <> p1 <> ": crate::UnknownType = __pc_el.clone();\n")
                  <> "            " <> bodyBoxed <> "\n        })"
              else
                "purust_core::purust_par::par_map_slice(&__pc_items, " <> show minChunk <> "usize, |__pc_el| {\n"
                  <> capBinds
                  <> (if p0 == "_" then "" else "            let mut " <> p0 <> ": crate::UnknownType = __pc_el.clone();\n")
                  <> "            " <> bodyBoxed <> "\n        })"
        in Just $
          "{\n    let __pc_coll = " <> collCode <> ";\n"
            <> capSaves
            <> "    " <> affPrefix <> "purust_aff_from_blocking(purust_core::Value::Func1(purust_core::Func1::Shared(std::rc::Rc::new(move |_| {\n"
            <> "        let __pc_list = __pc_coll.clone().into_class_shared::<" <> listPrefix <> "List>();\n"
            <> "        let mut __pc_items: std::vec::Vec<crate::UnknownType> = std::vec::Vec::new();\n"
            <> "        let mut __pc_cur = __pc_list.as_ref();\n"
            <> "        while let " <> listPrefix <> "List::Cons(ref __h, ref __t) = *__pc_cur {\n"
            <> "            __pc_items.push(__h.clone());\n"
            <> "            __pc_cur = __t.as_ref();\n"
            <> "        }\n"
            <> "        let __pc_out = " <> callPar <> ";\n"
            <> "        let mut __pc_acc = std::rc::Rc::new(" <> listPrefix <> "List::Nil);\n"
            <> "        for __pc_v in __pc_out.into_iter().rev() {\n"
            <> "            __pc_acc = std::rc::Rc::new(" <> listPrefix <> "List::Cons(__pc_v, __pc_acc));\n"
            <> "        }\n"
            <> "        purust_core::Value::box_shared(__pc_acc)\n"
            <> "    }))))\n}"
      ParCollMap ->
        let mapPrefix = if currentMod == "Data_Map_Internal" then "crate::" else "Purs_Data_Map_Internal::"
            p0 = fromMaybe "_" (Array.index params 0)
            p1 = fromMaybe "_" (Array.index params 1)
            elBinds =
              if withIndex then
                (if p0 == "_" then "" else "            let mut " <> p0 <> ": crate::UnknownType = __pc_kv.0.clone();\n")
                  <> (if p1 == "_" then "" else "            let mut " <> p1 <> ": crate::UnknownType = __pc_kv.1.clone();\n")
              else
                if p0 == "_" then "" else "            let mut " <> p0 <> ": crate::UnknownType = __pc_kv.1.clone();\n"
        in Just $
          "{\n    let __pc_coll = " <> collCode <> ";\n"
            <> capSaves
            <> "    " <> affPrefix <> "purust_aff_from_blocking(purust_core::Value::Func1(purust_core::Func1::Shared(std::rc::Rc::new(move |_| {\n"
            <> "        let __pc_map_raw = __pc_coll.clone().into_class_shared::<" <> mapPrefix <> "Map>();\n"
            <> "        let __pc_map = " <> mapPrefix <> "__purust_map_as_avl_cow(__pc_map_raw.as_ref());\n"
            <> "        fn __pc_collect(n: &" <> mapPrefix <> "Map, out: &mut std::vec::Vec<(crate::UnknownType, crate::UnknownType)>) {\n"
            <> "            if let " <> mapPrefix <> "Map::Node(_, _, ref k, ref v, ref l, ref r) = *n {\n"
            <> "                __pc_collect(l.as_ref(), out);\n"
            <> "                out.push((k.clone(), v.clone()));\n"
            <> "                __pc_collect(r.as_ref(), out);\n"
            <> "            }\n"
            <> "        }\n"
            <> "        fn __pc_rebuild(n: &" <> mapPrefix <> "Map, iter: &mut std::vec::IntoIter<crate::UnknownType>) -> std::rc::Rc<" <> mapPrefix <> "Map> {\n"
            <> "            match *n {\n"
            <> "                " <> mapPrefix <> "Map::Leaf => std::rc::Rc::new(" <> mapPrefix <> "Map::Leaf),\n"
            <> "                " <> mapPrefix <> "Map::Node(h, sz, ref k, _, ref l, ref r) => {\n"
            <> "                    let nl = __pc_rebuild(l.as_ref(), iter);\n"
            <> "                    let nv = iter.next().unwrap();\n"
            <> "                    let nr = __pc_rebuild(r.as_ref(), iter);\n"
            <> "                    std::rc::Rc::new(" <> mapPrefix <> "Map::Node(h, sz, k.clone(), nv, nl, nr))\n"
            <> "                },\n"
            <> "                _ => unreachable!()\n"
            <> "            }\n"
            <> "        }\n"
            <> "        let mut __pc_entries: std::vec::Vec<(crate::UnknownType, crate::UnknownType)> = std::vec::Vec::new();\n"
            <> "        __pc_collect(__pc_map.as_ref(), &mut __pc_entries);\n"
            <> "        let __pc_out = purust_core::purust_par::par_map_slice(&__pc_entries, " <> show minChunk <> "usize, |__pc_kv| {\n"
            <> capBinds
            <> elBinds
            <> "            " <> bodyBoxed <> "\n        });\n"
            <> "        let mut __pc_iter = __pc_out.into_iter();\n"
            <> "        let __pc_rebuilt = __pc_rebuild(__pc_map.as_ref(), &mut __pc_iter);\n"
            <> "        purust_core::Value::box_shared(__pc_rebuilt)\n"
            <> "    }))))\n}"

-- | Match PBO-inlined `Data.Map.Internal.traversableMap.traverse` wrapped in a local `LetRec`:
-- | `let rec go m = case m of { Leaf -> pure Leaf; Node h sz k v l r -> parAffApply (parAffApply (parAffMap _ (go l)) (pure (body v))) (go r) } in Effect_Aff__sequential (go mapExpr)`
tryEmitControlParallelLetRec
  :: EmitExprFn
  -> Map String String
  -> ValueEnums
  -> String
  -> Set String
  -> ReuseContext
  -> Maybe LoopContext
  -> Map String ExprType
  -> Map String (Array (Tuple String ExprType))
  -> Map String ExprType
  -> Set String
  -> Level
  -> Array (Tuple Ident NeutralExpr)
  -> NeutralExpr
  -> Maybe String
tryEmitControlParallelLetRec emitExpr renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound alive lvl binds body
  | not reuseContext.threadedMode || not reuseContext.autoPar = Nothing
  | isJust reuseContext.activeArena || isJust reuseContext.activeScopedEnv = Nothing
  | otherwise = do
      Tuple (Ident rNm) goFn <- case binds of
        [ b ] -> Just b
        _ -> Nothing
      let goName = localIdentOf (Just (Ident rNm)) lvl
      -- body must be `Effect_Aff__sequential (go mapExpr)`
      innerSeq <- case stripCodegenWrappers body of
        NeutralExpr (App sf sas)
          | directCallName currentMod sf == Just "Effect_Aff__sequential"
          , [ x ] <- NonEmptyArray.toArray sas -> Just x
        _ -> Nothing
      mapExpr <- case stripCodegenWrappers innerSeq of
        NeutralExpr (App gf gas)
          | localVarName gf == Just goName
          , [ m ] <- NonEmptyArray.toArray gas -> Just m
        NeutralExpr (UncurriedApp gf [ m ]) | localVarName gf == Just goName -> Just m
        _ -> Nothing
      -- goFn = `\m -> Branch [Leaf -> pure Leaf, Node -> parAffApply (parAffApply (parAffMap _ (go l)) (pure valBody)) (go r)]`
      Tuple mBinder goBody <- case stripCodegenWrappers goFn of
        NeutralExpr (Abs bs b) | [ b0 ] <- NonEmptyArray.toArray bs -> Just (Tuple b0 b)
        NeutralExpr (UncurriedAbs [ b0 ] b) -> Just (Tuple b0 b)
        _ -> Nothing
      let mParam = case mBinder of Tuple mbId mLvl -> localIdentOf mbId mLvl
      arms <- case stripCodegenWrappers goBody of
        NeutralExpr (Branch bs def) -> Just (map (\(Pair _ rhs) -> rhs) (NonEmptyArray.toArray bs) <> [ def ])
        _ -> Nothing
      valExpr <- Array.findMap (extractMapNodePureVal goName mParam) arms
      let hasLeaf = Array.any isPureMapLeaf arms
      if not hasLeaf then Nothing
      else do
        -- Emit direct ParMap traversal reusing `emitParMapDirect`!
        let vParam = "__pc_map_v"
            kParam = "__pc_map_k"
            valRewritten = rewriteMapFieldAccess mParam kParam vParam valExpr
            usesKey = Set.member kParam (freeVariables valRewritten)
            params = if usesKey then [ kParam, vParam ] else [ vParam ]
            baseCtx = reuseContext { targetArrayPush = Nothing, targetUnboxedRet = Nothing }
        plan <- analyzeParBody valueEnums currentMod baseCtx bound params ParMap valRewritten
        let affPrefix = if currentMod == "Effect_Aff" then "crate::" else "Purs_Effect_Aff::"
            mapPrefix = if currentMod == "Data_Map_Internal" then "crate::" else "Purs_Data_Map_Internal::"
            collRaw = emitExpr renames valueEnums currentMod allZeroArity baseCtx (argLoopContext mbLoop) aritiesMap globalClassFields bound (Set.union alive (freeVariables valRewritten)) false mapExpr
            collTy = inferTypeExpr currentMod aritiesMap globalClassFields bound mapExpr
            collCode = boxUnbox renames valueEnums globalClassFields currentMod Any collTy collRaw
            paramSet = Set.fromFoldable params
            innerCtx = enterClosureScope params baseCtx
            capVars = Array.filter (\v -> Map.member v bound) (Array.sort (Array.fromFoldable (expandLocalFnCaptures innerCtx.localDirectFns (Set.difference (freeVariables valRewritten) paramSet))))
            capSaves = foldMap (\v -> "    let __pc_cap_" <> v <> " = " <> closureCloneOutsideExpr baseCtx v <> ";\n") capVars
            capBinds = foldMap (\v -> "            let mut " <> v <> " = __pc_cap_" <> v <> ".clone();\n") capVars
            bodyBound = Map.insert kParam Any (Map.insert vParam Any bound)
            bodyRaw = emitExpr renames valueEnums currentMod allZeroArity innerCtx Nothing aritiesMap globalClassFields bodyBound (Set.fromFoldable capVars) false valRewritten
            bodyBoxed = boxUnbox renames valueEnums globalClassFields currentMod Any (inferTypeExpr currentMod aritiesMap globalClassFields bodyBound valRewritten) bodyRaw
            minChunk = max 1 plan.minChunk
            elBinds =
              (if usesKey then "            let mut " <> kParam <> ": crate::UnknownType = __pc_kv.0.clone();\n" else "")
                <> "            let mut " <> vParam <> ": crate::UnknownType = __pc_kv.1.clone();\n"
        Just $
          "{\n    let __pc_coll = " <> collCode <> ";\n"
            <> capSaves
            <> "    " <> affPrefix <> "purust_aff_from_blocking(purust_core::Value::Func1(purust_core::Func1::Shared(std::rc::Rc::new(move |_| {\n"
            <> "        let __pc_map_raw = __pc_coll.clone().into_class_shared::<" <> mapPrefix <> "Map>();\n"
            <> "        let __pc_map = " <> mapPrefix <> "__purust_map_as_avl_cow(__pc_map_raw.as_ref());\n"
            <> "        fn __pc_collect(n: &" <> mapPrefix <> "Map, out: &mut std::vec::Vec<(crate::UnknownType, crate::UnknownType)>) {\n"
            <> "            if let " <> mapPrefix <> "Map::Node(_, _, ref k, ref v, ref l, ref r) = *n {\n"
            <> "                __pc_collect(l.as_ref(), out);\n"
            <> "                out.push((k.clone(), v.clone()));\n"
            <> "                __pc_collect(r.as_ref(), out);\n"
            <> "            }\n"
            <> "        }\n"
            <> "        fn __pc_rebuild(n: &" <> mapPrefix <> "Map, iter: &mut std::vec::IntoIter<crate::UnknownType>) -> std::rc::Rc<" <> mapPrefix <> "Map> {\n"
            <> "            match *n {\n"
            <> "                " <> mapPrefix <> "Map::Leaf => std::rc::Rc::new(" <> mapPrefix <> "Map::Leaf),\n"
            <> "                " <> mapPrefix <> "Map::Node(h, sz, ref k, _, ref l, ref r) => {\n"
            <> "                    let nl = __pc_rebuild(l.as_ref(), iter);\n"
            <> "                    let nv = iter.next().unwrap();\n"
            <> "                    let nr = __pc_rebuild(r.as_ref(), iter);\n"
            <> "                    std::rc::Rc::new(" <> mapPrefix <> "Map::Node(h, sz, k.clone(), nv, nl, nr))\n"
            <> "                },\n"
            <> "                _ => unreachable!()\n"
            <> "            }\n"
            <> "        }\n"
            <> "        let mut __pc_entries: std::vec::Vec<(crate::UnknownType, crate::UnknownType)> = std::vec::Vec::new();\n"
            <> "        __pc_collect(__pc_map.as_ref(), &mut __pc_entries);\n"
            <> "        let __pc_out = purust_core::purust_par::par_map_slice(&__pc_entries, " <> show minChunk <> "usize, |__pc_kv| {\n"
            <> capBinds
            <> elBinds
            <> "            " <> bodyBoxed <> "\n        });\n"
            <> "        let mut __pc_iter = __pc_out.into_iter();\n"
            <> "        let __pc_rebuilt = __pc_rebuild(__pc_map.as_ref(), &mut __pc_iter);\n"
            <> "        purust_core::Value::box_shared(__pc_rebuilt)\n"
            <> "    }))))\n}"
  where
  isPureMapLeaf e = case unwrapAffPure currentMod e of
    Just v -> case stripCodegenWrappers v of
      NeutralExpr (CtorSaturated _ _ _ (Ident "Leaf") []) -> true
      _ -> directCallName currentMod v == Just "Data_Map_Internal_Leaf"
    Nothing -> false

  isGoCallOnField goName mParam fIdx e = case stripCodegenWrappers e of
    NeutralExpr (App f as)
      | localVarName f == Just goName
      , [ arg ] <- NonEmptyArray.toArray as -> isField fIdx mParam arg
    NeutralExpr (UncurriedApp f [ arg ])
      | localVarName f == Just goName -> isField fIdx mParam arg
    _ -> false

  isField fIdx mParam e = case stripCodegenWrappers e of
    NeutralExpr (Accessor base (GetCtorField _ _ _ _ _ idx)) -> idx == fIdx && localVarName base == Just mParam
    _ -> false

  -- Match `parAffApply (parAffApply (parAffMap _ (go l)) (pure valBody)) (go r)` (peeling leading pure Lets)
  extractMapNodePureVal goName mParam = peel []
    where
    peel lets e = case stripCodegenWrappers e of
      NeutralExpr (Let mbId lLvl lVal inner) -> peel (Array.snoc lets { mbId, lLvl, lVal }) inner
      NeutralExpr (App f1 as1)
        | directCallName currentMod f1 == Just "Effect_Aff__parAffApply"
        , [ mid, rCall ] <- NonEmptyArray.toArray as1
        , isGoCallOnField goName mParam 5 rCall ->
            case stripCodegenWrappers mid of
              NeutralExpr (App f2 as2)
                | directCallName currentMod f2 == Just "Effect_Aff__parAffApply"
                , [ lMap, pureV ] <- NonEmptyArray.toArray as2 ->
                    case stripCodegenWrappers lMap of
                      NeutralExpr (App f3 as3)
                        | directCallName currentMod f3 == Just "Effect_Aff__parAffMap"
                        , [ _, lCall ] <- NonEmptyArray.toArray as3
                        , isGoCallOnField goName mParam 4 lCall ->
                            unwrapAffPure currentMod pureV <#> \v ->
                              let step l acc =
                                    let nm = localIdentOf l.mbId l.lLvl
                                    in if Set.member nm acc.used then
                                         { expr: NeutralExpr (Let l.mbId l.lLvl l.lVal acc.expr)
                                         , used: Set.union (Set.delete nm acc.used) (freeVariables l.lVal)
                                         }
                                       else acc
                              in (Array.foldr step { expr: v, used: freeVariables v } lets).expr
                      _ -> Nothing
              _ -> Nothing
      _ -> Nothing

  -- Replace `Accessor mParam (GetCtorField ... 2)` -> `kParam` and `... 3` -> `vParam`
  rewriteMapFieldAccess mParam kParam vParam = go
    where
    go e@(NeutralExpr syn) = case syn of
      Accessor base (GetCtorField _ _ _ _ _ 2) | localVarName base == Just mParam ->
        NeutralExpr (Typed Any (NeutralExpr (Local (Just (Ident kParam)) (Level (-93)))))
      Accessor base (GetCtorField _ _ _ _ _ 3) | localVarName base == Just mParam ->
        NeutralExpr (Typed Any (NeutralExpr (Local (Just (Ident vParam)) (Level (-92)))))
      Typed ty inner -> NeutralExpr (Typed ty (go inner))
      App f as -> NeutralExpr (App (go f) (map go as))
      UncurriedApp f as -> NeutralExpr (UncurriedApp (go f) (map go as))
      PrimOp (Op1 op a) -> NeutralExpr (PrimOp (Op1 op (go a)))
      PrimOp (Op2 op a b) -> NeutralExpr (PrimOp (Op2 op (go a) (go b)))
      Let mbId lLvl v b -> NeutralExpr (Let mbId lLvl (go v) (go b))
      LetRec lLvl bs b -> NeutralExpr (LetRec lLvl (map (\(Tuple i r) -> Tuple i (go r)) bs) (go b))
      Abs ps b -> NeutralExpr (Abs ps (go b))
      UncurriedAbs ps b -> NeutralExpr (UncurriedAbs ps (go b))
      Branch bs d -> NeutralExpr (Branch (map (\(Pair c a) -> Pair (go c) (go a)) bs) (go d))
      CtorSaturated q ct pn cn fs -> NeutralExpr (CtorSaturated q ct pn cn (map (\(Tuple fn fe) -> Tuple fn (go fe)) fs))
      Accessor b acc -> NeutralExpr (Accessor (go b) acc)
      _ -> e
