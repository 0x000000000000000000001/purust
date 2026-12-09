-- | Array intrinsic classification, ST worker group analysis, and sort/view loop detection.
module Purust.CodeGen.ArrayAnalysis
  ( indexReadArrays
  , intViewCandidate
  , analyzeCyclicViewLoop
  , maySetFastExnWith
  , maySetFastExn
  , mayThrowInTryWith
  , inlineEffectLetWith
  , inlineEffectLet
  , inlineSingleCurriedEffectLet
  , collectHoistableLoopArrays
  , wrapHoistedLoopArraySlices
  , isGuaranteedEffectBody
  , executesInEffectBlockWith
  , executesInEffectBlock
  , isEffectArrayIntrinsic
  , wrapSTWorkerLockBlock
  , hoistUntouchedPropsForBoxedPoke
  , matchActiveSTWorkerCall
  , inferEffectScalarLeafTyWith
  , analyzeSTWorkerGroup
  , computeModuleSTWorkers
  , expandLocalCtorHelpers
  , analyzeInvariantIntArrayParam
  ) where

import Prelude
import Control.Alternative (guard)
import PureScript.Backend.Optimizer.Syntax (BackendSyntax(..), BackendAccessor(..), BackendOperator(..), BackendOperator2(..), BackendOperatorNum(..), BackendOperatorOrd(..), BackendEffect(..), Pair(..), Level(..))
import PureScript.Backend.Optimizer.Syntax as Syn
import PureScript.Backend.Optimizer.Convert (BackendBindingGroup)
import PureScript.Backend.Optimizer.Semantics (NeutralExpr(..))
import Purust.RecordLayouts (TypedRecordLayouts, fieldKindBoxExpr, fieldKindExprType, lookupRecordFieldKind)
import Purust.DataLayout (ValueEnums)
import PureScript.Backend.Optimizer.CoreFn (ExprType(..), Ident(..), Literal(..), ModuleName(..), Prop(..), Qualified(..))
import Data.String as String
import Data.String.CodeUnits as SCU
import Data.Array as Array
import Data.Array.NonEmpty as NonEmptyArray
import Data.Foldable (foldMap)
import Data.Traversable (traverse)
import Data.Newtype (unwrap)
import Data.Tuple (Tuple(..))
import Data.Set as Set
import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe, isJust)
import Purust.CodeGen.Types (STArrElemKind(..), STWorkerRetKind(..), STWorkerParam, STWorkerSpec, DirectEffFnInfo, ReuseContext, CyclicViewLoopSpec, ArrayMonadKind(..), ArrayIntrinsic(..), FusedOptCall(..))
import Purust.CodeGen.TypeRepr (stArrElemType, stArrBufVariant, isUnboxedRecordScalarTy, boxSTWorkerRet, closedRecordStruct, unwrapType, codegenExprTypeWithValueEnums, extractAllArgTypes, extractAbsParams, exprChildren, boundNames, stripCodegenWrappers, directCallName, isEffectNode, arrayIntrinsicCall, localVarName, freeVariables, fieldBase, recordFieldIdent, sanitizeIdent, sharedAdtUnboxInner, paramIsInvariantWithAliases)
import Purust.CodeGen.IrCore (alwaysDiverges, extractPeekImplCall, extractPopImplCall, inferTypeExpr, dedupArgs, substLocalVar)
import Purust.CodeGen.IrAnalysis (directNowEffectCall, stripEffectWrappers, extractFusedPeekBranch, extractFusedPeekLet, expandSmallDirectEffCalls, tailRecEffectCall, extractTailRecCallback, matchFusedOptCall)
import Purust.CodeGen.IrSimplify (inlineEffectLoopCall, inlineRefModifyCall, inlineVirtualRecordLet, inlineLocalCtorHelperLet, inlineLocalRecordHelperProp)

-- Array operands of direct index reads, in no particular order.
indexReadArrays :: String -> NeutralExpr -> Array NeutralExpr
indexReadArrays currentMod = go
  where
  go expr@(NeutralExpr syn) = own syn <> foldMap go (exprChildren expr)
  own syn = case syn of
    UncurriedApp producer args -> case directCallName currentMod producer, args of
      Just "Data_Array_unsafeIndexImpl", [ xs, _ ] -> [ xs ]
      _, _ -> []
    PrimOp (Op2 OpArrayIndex xs _) -> [ xs ]
    Accessor xs (GetIndex _) -> [ xs ]
    _ -> []

-- A captured array read by index inside a loop. When every index read expects
-- `Array Int`, we emit both `&[i64]` (`_view`) and `&[Value]` (`_bview`) fast
-- paths; for polymorphic or opaque boxed arrays we emit `&[Value]` (`_bview`).
intViewCandidate
  :: ValueEnums
  -> String
  -> Map.Map String ExprType
  -> Map.Map String (Array (Tuple String ExprType))
  -> Map.Map String ExprType
  -> Array String
  -> NeutralExpr
  -> Maybe { source :: String, emitIntView :: Boolean }
intViewCandidate valueEnums currentMod aritiesMap globalClassFields bound capturedArr body =
  Array.findMap tryVar capturedArr
  where
  reads = indexReadArrays currentMod body
  shadowed = boundNames body
  isLocal name e = case stripCodegenWrappers e of
    NeutralExpr (Local (Just (Ident n)) _) -> sanitizeIdent n == name
    _ -> false
  tryVar name =
    if Set.member name shadowed then Nothing
    else
      let matching = Array.filter (isLocal name) reads
      in if Array.null matching then Nothing
      else case Map.lookup name bound of
        Just ty | codegenExprTypeWithValueEnums valueEnums currentMod false ty == "crate::UnknownType" ->
          let allIntReads = Array.all (\r -> unwrapType (inferTypeExpr currentMod aritiesMap globalClassFields bound r) == Array Int) matching
          in Just { source: name, emitIntView: allIntReads }
        _ -> Nothing

-- | Detect a general cyclic-index slice-view TCO loop:
-- |   go rem idx accs...
-- |     | rem == 0 = exitExpr    (or rem <= 0)
-- |     | otherwise = ... go (rem - 1) (if idx + 1 == bound then 0 else idx + 1) nextAccs...
-- | where `idx` only indexes the borrowed slice `viewSource` inside `nextAccs`.
-- | Splitting the loop into contiguous slice chunks `for __cyc_el in &__purust_view[idx..idx+chunk]`
-- | eliminates per-iteration bounds checks, wrap branches, and multiply-by-stride addressing
-- | while preserving exact evaluation order and panicking behavior via a guarded fallback.
analyzeCyclicViewLoop
  :: String
  -> String
  -> Array (Tuple String ExprType)
  -> Array (Tuple String ExprType)
  -> Set.Set String
  -> String
  -> NeutralExpr
  -> Maybe CyclicViewLoopSpec
analyzeCyclicViewLoop currentMod fnName paramPairs capPairs i32Set viewSource body =
  let
    isLitInt n e = case stripCodegenWrappers e of
      NeutralExpr (Lit (LitInt k)) -> k == n
      _ -> false
    isVar v e = localVarName e == Just v
    matchExitCond e = case stripCodegenWrappers e of
      NeutralExpr (PrimOp (Op2 (OpIntOrd OpEq) a b))
        | isLitInt 0 b -> localVarName a
        | isLitInt 0 a -> localVarName b
      NeutralExpr (PrimOp (Op2 (OpIntOrd OpLte) a b))
        | isLitInt 0 b -> localVarName a
      NeutralExpr (PrimOp (Op2 (OpIntOrd OpGte) a b))
        | isLitInt 0 a -> localVarName b
      _ -> Nothing
    matchSubOne v e = case stripCodegenWrappers e of
      NeutralExpr (PrimOp (Op2 (OpIntNum OpSubtract) a b)) -> isVar v a && isLitInt 1 b
      _ -> false
    matchAddOne v e = case stripCodegenWrappers e of
      NeutralExpr (PrimOp (Op2 (OpIntNum OpAdd) a b)) ->
        (isVar v a && isLitInt 1 b) || (isLitInt 1 a && isVar v b)
      _ -> false
    matchCyclicNext idxVar invI32s e = case stripCodegenWrappers e of
      NeutralExpr (Branch brs elseE) | [ Pair cond thenE ] <- NonEmptyArray.toArray brs ->
        if isLitInt 0 thenE && matchAddOne idxVar elseE then
          case stripCodegenWrappers cond of
            NeutralExpr (PrimOp (Op2 (OpIntOrd OpEq) a b))
              | matchAddOne idxVar a, Just bv <- localVarName b, Set.member bv invI32s -> Just bv
              | matchAddOne idxVar b, Just bv <- localVarName a, Set.member bv invI32s -> Just bv
            NeutralExpr (PrimOp (Op2 (OpIntOrd OpGte) a b))
              | matchAddOne idxVar a, Just bv <- localVarName b, Set.member bv invI32s -> Just bv
            NeutralExpr (PrimOp (Op2 (OpIntOrd OpLte) a b))
              | matchAddOne idxVar b, Just bv <- localVarName a, Set.member bv invI32s -> Just bv
            _ -> Nothing
        else if isLitInt 0 elseE && matchAddOne idxVar thenE then
          case stripCodegenWrappers cond of
            NeutralExpr (PrimOp (Op2 (OpIntOrd OpLt) a b))
              | matchAddOne idxVar a, Just bv <- localVarName b, Set.member bv invI32s -> Just bv
            NeutralExpr (PrimOp (Op2 (OpIntOrd OpGt) a b))
              | matchAddOne idxVar b, Just bv <- localVarName a, Set.member bv invI32s -> Just bv
            NeutralExpr (PrimOp (Op2 (OpIntOrd OpNotEq) a b))
              | matchAddOne idxVar a, Just bv <- localVarName b, Set.member bv invI32s -> Just bv
              | matchAddOne idxVar b, Just bv <- localVarName a, Set.member bv invI32s -> Just bv
            _ -> Nothing
        else Nothing
      NeutralExpr (PrimOp (Op2 (OpIntNum OpMod) a b))
        | matchAddOne idxVar a, Just bv <- localVarName b, Set.member bv invI32s -> Just bv
      _ -> Nothing
    unwrapLets acc e = case stripCodegenWrappers e of
      NeutralExpr (Let mbId lvl val rest) ->
        let nm = case mbId of
              Just (Ident s) -> sanitizeIdent s
              Nothing -> "lvl_" <> show (unwrap lvl)
        in unwrapLets (Array.snoc acc { name: nm, val }) rest
      other -> { lets: acc, tail: other }
    resolveLet letMap e = case localVarName e >>= \nm -> Map.lookup nm letMap of
      Just v -> v
      Nothing -> e
    onlyViewReads idxVar e = case stripCodegenWrappers e of
      NeutralExpr (UncurriedApp fn [ xsA, ixA ])
        | directCallName currentMod fn == Just "Data_Array_unsafeIndexImpl"
        , localVarName xsA == Just viewSource
        , localVarName ixA == Just idxVar -> Tuple true true
      NeutralExpr (App fn args)
        | directCallName currentMod fn == Just "Data_Array_unsafeIndexImpl"
        , [ xsA, ixA ] <- NonEmptyArray.toArray args
        , localVarName xsA == Just viewSource
        , localVarName ixA == Just idxVar -> Tuple true true
      NeutralExpr (PrimOp (Op2 OpArrayIndex xsA ixA))
        | localVarName xsA == Just viewSource
        , localVarName ixA == Just idxVar -> Tuple true true
      NeutralExpr (Local _ _) ->
        if localVarName e == Just idxVar then Tuple false false else Tuple true false
      NeutralExpr (Typed _ inner) -> onlyViewReads idxVar inner
      NeutralExpr (Syn.TypeApp inner _) -> onlyViewReads idxVar inner
      _ ->
        Array.foldl (\(Tuple ok hr) ch ->
          let Tuple ok2 hr2 = onlyViewReads idxVar ch
          in Tuple (ok && ok2) (hr || hr2)
        ) (Tuple true false) (exprChildren e)
  in case stripCodegenWrappers body of
    NeutralExpr (Branch brs stepExpr) | [ Pair exitCond exitExpr ] <- NonEmptyArray.toArray brs -> do
      remVar <- matchExitCond exitCond
      if not (Set.member remVar i32Set) then Nothing else pure unit
      remIdx <- Array.findIndex (\(Tuple p _) -> sanitizeIdent p == remVar) paramPairs
      let unwrapped = unwrapLets [] stepExpr
          letMap = Map.fromFoldable (map (\l -> Tuple l.name l.val) unwrapped.lets)
      callArgs <- case stripCodegenWrappers unwrapped.tail of
        NeutralExpr (App fn args)
          | (localVarName fn == Just fnName || directCallName currentMod fn == Just fnName)
          , Array.length (NonEmptyArray.toArray args) == Array.length paramPairs -> Just (NonEmptyArray.toArray args)
        _ -> Nothing
      remArg <- Array.index callArgs remIdx
      if not (matchSubOne remVar (resolveLet letMap remArg)) then Nothing else pure unit
      let capInvI32s = Set.fromFoldable (Array.mapMaybe (\(Tuple c _) -> let cs = sanitizeIdent c in if Set.member cs i32Set then Just cs else Nothing) capPairs)
          paramInvI32s = Set.fromFoldable (Array.mapMaybe (\(Tuple i (Tuple p _)) ->
            let ps = sanitizeIdent p
            in if i /= remIdx && Set.member ps i32Set && (Array.index callArgs i >>= localVarName) == Just ps then Just ps else Nothing
          ) (Array.mapWithIndex Tuple paramPairs))
          invI32s = Set.union capInvI32s paramInvI32s
      foundIdx <- Array.findMap (\(Tuple i (Tuple p _)) ->
        let ps = sanitizeIdent p
        in if i == remIdx || not (Set.member ps i32Set) then Nothing
           else do
             argE <- Array.index callArgs i
             bv <- matchCyclicNext ps invI32s (resolveLet letMap argE)
             pure { idxIdx: i, idxVar: ps, boundVar: bv }
      ) (Array.mapWithIndex Tuple paramPairs)
      let accUpdates = Array.mapMaybe (\(Tuple i (Tuple p ty)) ->
            let ps = sanitizeIdent p
            in if i == remIdx || i == foundIdx.idxIdx then Nothing
               else case Array.index callArgs i of
                 Just argE | localVarName argE /= Just ps ->
                   Just { paramName: ps, paramTy: ty, argExpr: argE }
                 _ -> Nothing
          ) (Array.mapWithIndex Tuple paramPairs)
      if Array.null accUpdates then Nothing else pure unit
      let neededFromAccs = Array.foldl (\s u -> Set.union s (freeVariables u.argExpr)) Set.empty accUpdates
          keptLetsRev = Array.foldr (\l st ->
            if Set.member l.name st.needed
            then { needed: Set.union (Set.delete l.name st.needed) (freeVariables l.val), kept: Array.cons l st.kept }
            else st
          ) { needed: neededFromAccs, kept: [] } unwrapped.lets
          keptLets = keptLetsRev.kept
          allAccExprs = map _.val keptLets <> map _.argExpr accUpdates
          usesRem = Array.any (\e -> Set.member remVar (freeVariables e)) allAccExprs
          Tuple allIdxSafe hasViewRead = Array.foldl (\(Tuple ok hr) e ->
            let Tuple ok2 hr2 = onlyViewReads foundIdx.idxVar e
            in Tuple (ok && ok2) (hr || hr2)
          ) (Tuple true false) allAccExprs
      if usesRem || not allIdxSafe || not hasViewRead then Nothing
      else Just
        { remIdx
        , remVar
        , idxIdx: foundIdx.idxIdx
        , idxVar: foundIdx.idxVar
        , boundVar: foundIdx.boundVar
        , exitExpr
        , keptLets
        , accUpdates
        }
    _ -> Nothing

maySetFastExnWith :: ReuseContext -> String -> NeutralExpr -> Boolean
maySetFastExnWith reuseContext currentMod expr = case stripCodegenWrappers expr of
  NeutralExpr (EffectPure _) -> false
  NeutralExpr (PrimEffect _) -> false
  NeutralExpr (EffectDefer inner) -> maySetFastExnWith reuseContext currentMod inner
  NeutralExpr (EffectBind _ _ v b) -> maySetFastExnWith reuseContext currentMod v || maySetFastExnWith reuseContext currentMod b
  NeutralExpr (Let mbId lvl v b) ->
    let nm = case mbId of
          Just (Ident n) -> sanitizeIdent n
          Nothing -> "lvl_" <> show (unwrap lvl)
    in case inlineEffectLetWith reuseContext currentMod nm v b of
      Just inlined -> maySetFastExnWith reuseContext currentMod inlined
      Nothing -> maySetFastExnWith reuseContext currentMod b
  NeutralExpr (LetRec _ _ b) -> maySetFastExnWith reuseContext currentMod b
  NeutralExpr (Branch branches def) ->
    Array.any (\(Pair _ arm) -> maySetFastExnWith reuseContext currentMod arm) (NonEmptyArray.toArray branches)
      || maySetFastExnWith reuseContext currentMod def
  NeutralExpr (App fn args) ->
    case directCallName currentMod fn of
      Just name ->
        if isNonThrowingEffectName name || name == "Effect_Exception_try" then false
        else case Map.lookup name reuseContext.stWorkerSpecs of
          Just stSpec | NonEmptyArray.length args == stSpec.arity -> false
          _ -> case Map.lookup name reuseContext.directEffFns of
            Just info | info.isST && NonEmptyArray.length args == Array.length info.argTypes -> false
            _ -> true
      Nothing -> case localVarName fn >>= \nm -> Map.lookup nm reuseContext.stWorkerSpecs of
        Just stSpec | NonEmptyArray.length args == stSpec.arity -> false
        _ -> case localVarName fn >>= \nm -> Map.lookup nm reuseContext.localDirectFns of
          Just info | info.isST && NonEmptyArray.length args == Array.length info.paramTypes -> false
          _ -> true
  NeutralExpr (UncurriedApp fn args) ->
    case localVarName fn >>= \nm -> Map.lookup nm reuseContext.stWorkerSpecs of
      Just stSpec | Array.length args == stSpec.arity -> false
      _ -> case localVarName fn >>= \nm -> Map.lookup nm reuseContext.localDirectFns of
        Just info | info.isST && Array.length args == Array.length info.paramTypes -> false
        _ -> true
  NeutralExpr (UncurriedEffectApp fn _) -> case directCallName currentMod fn of
    Just name -> not (isNonThrowingEffectName name)
    Nothing -> true
  NeutralExpr (Var _) -> case directCallName currentMod expr of
    Just name -> not (isNonThrowingEffectName name)
    Nothing -> true
  _ -> true
  where
  isNonThrowingEffectName name =
    SCU.take 26 name == "Control_Monad_ST_Internal_"
      || SCU.take 11 name == "Effect_Ref_"
      || SCU.take 14 name == "Data_Array_ST_"
      || SCU.take 18 name == "Foreign_Object_ST_"
      || name == "Foreign_Object__copyST"
      || name == "Foreign_Object_thawST"
      || name == "Foreign_Object_freezeST"

maySetFastExn :: String -> NeutralExpr -> Boolean
maySetFastExn currentMod expr = case stripCodegenWrappers expr of
  NeutralExpr (EffectPure _) -> false
  NeutralExpr (PrimEffect _) -> false
  NeutralExpr (EffectDefer inner) -> maySetFastExn currentMod inner
  NeutralExpr (EffectBind _ _ v b) -> maySetFastExn currentMod v || maySetFastExn currentMod b
  NeutralExpr (Let mbId lvl v b) ->
    let nm = case mbId of
          Just (Ident n) -> sanitizeIdent n
          Nothing -> "lvl_" <> show (unwrap lvl)
    in case inlineEffectLet currentMod nm v b of
      Just inlined -> maySetFastExn currentMod inlined
      Nothing -> maySetFastExn currentMod b
  NeutralExpr (Branch branches def) ->
    Array.any (\(Pair _ arm) -> maySetFastExn currentMod arm) (NonEmptyArray.toArray branches)
      || maySetFastExn currentMod def
  NeutralExpr (App fn _) -> case directCallName currentMod fn of
    Just name -> not (isNonThrowingEffectName name)
    Nothing -> true
  NeutralExpr (UncurriedEffectApp fn _) -> case directCallName currentMod fn of
    Just name -> not (isNonThrowingEffectName name)
    Nothing -> true
  NeutralExpr (Var _) -> case directCallName currentMod expr of
    Just name -> not (isNonThrowingEffectName name)
    Nothing -> true
  _ -> true
  where
  isNonThrowingEffectName name =
    SCU.take 26 name == "Control_Monad_ST_Internal_"
      || SCU.take 11 name == "Effect_Ref_"
      || SCU.take 14 name == "Data_Array_ST_"
      || SCU.take 18 name == "Foreign_Object_ST_"
      || name == "Foreign_Object__copyST"
      || name == "Foreign_Object_thawST"
      || name == "Foreign_Object_freezeST"

mayThrowInTryWith :: ReuseContext -> String -> NeutralExpr -> Boolean
mayThrowInTryWith reuseContext currentMod expr =
  maySetFastExnWith reuseContext currentMod expr || pureExprMayThrow expr
  where
  -- Pure subexpressions inside `Exception.try` can still unwind via
  -- `unsafeThrowException` / `unsafePerformEffect` (or any function calling them).
  -- Only elide the catch boundary when every evaluated subexpression is provably pure.
  pureExprMayThrow (NeutralExpr syn) = case syn of
    Typed _ inner -> pureExprMayThrow inner
    Syn.TypeApp inner _ -> pureExprMayThrow inner
    Local _ _ -> false
    Lit (LitArray xs) -> Array.any pureExprMayThrow xs
    Lit (LitRecord ps) -> Array.any (\(Prop _ v) -> pureExprMayThrow v) ps
    Lit _ -> false
    Abs _ _ -> false
    UncurriedAbs _ _ -> false
    UncurriedEffectAbs _ _ -> false
    CtorDef _ _ _ _ -> false
    PrimUndefined -> false
    PrimOp (Op1 _ a) -> pureExprMayThrow a
    PrimOp (Op2 _ a b) -> pureExprMayThrow a || pureExprMayThrow b
    Accessor base _ -> pureExprMayThrow base
    Update base props ->
      pureExprMayThrow base || Array.any (\(Prop _ v) -> pureExprMayThrow v) props
    CtorSaturated _ _ _ _ fields ->
      Array.any (\(Tuple _ v) -> pureExprMayThrow v) fields
    EffectPure inner -> pureExprMayThrow inner
    EffectDefer inner -> pureExprMayThrow inner
    EffectBind _ _ v b -> pureExprMayThrow v || pureExprMayThrow b
    PrimEffect pe -> case pe of
      EffectRefNew v -> pureExprMayThrow v
      EffectRefRead r -> pureExprMayThrow r
      EffectRefWrite r v -> pureExprMayThrow r || pureExprMayThrow v
    Let _ _ v b -> pureExprMayThrow v || pureExprMayThrow b
    LetRec _ bs b ->
      Array.any (\(Tuple _ v) -> pureExprMayThrow v) (NonEmptyArray.toArray bs) || pureExprMayThrow b
    Branch branches def ->
      Array.any (\(Pair cond arm) ->
        pureExprMayThrow cond || pureExprMayThrow arm
      ) (NonEmptyArray.toArray branches)
        || pureExprMayThrow def
    App fn args -> case directCallName currentMod fn of
      Just name
        | isFirstOrderNonThrowing name ->
            Array.any pureExprMayThrow (NonEmptyArray.toArray args)
        | isRefModifyName name
        , [ cb, refE ] <- NonEmptyArray.toArray args ->
            pureExprMayThrow refE || case stripCodegenWrappers cb of
              NeutralExpr (Abs _ cbBody) -> pureExprMayThrow cbBody
              _ -> true
      _ -> true
    UncurriedEffectApp fn args -> case directCallName currentMod fn of
      Just name
        | isFirstOrderNonThrowing name ->
            Array.any pureExprMayThrow args
      _ -> true
    Var _ -> case directCallName currentMod (NeutralExpr syn) of
      Just name -> not (isFirstOrderNonThrowing name)
      Nothing -> true
    _ -> true
  isRefModifyName name =
    name == "Effect_Ref_modify"
      || name == "Effect_Ref_modify_"
      || name == "Effect_Ref_modifyImpl"
      || name == "Control_Monad_ST_Internal_modify"
      || name == "Control_Monad_ST_Internal_modify_"
      || name == "Control_Monad_ST_Internal_modifyImpl"
  isFirstOrderNonThrowing name =
    name == "Effect_Ref_new"
      || name == "Effect_Ref_read"
      || name == "Effect_Ref_write"
      || name == "Control_Monad_ST_Internal_new"
      || name == "Control_Monad_ST_Internal_read"
      || name == "Control_Monad_ST_Internal_write"
      || name == "Data_Array_ST_new"
      || name == "Data_Array_ST_length"
      || name == "Data_Array_ST_lengthImpl"
      || name == "Data_Array_ST_peek"
      || name == "Data_Array_ST_peekImpl"
      || name == "Data_Array_ST_poke"
      || name == "Data_Array_ST_pokeImpl"
      || name == "Data_Array_ST_push"
      || name == "Data_Array_ST_pushImpl"
      || name == "Data_Array_ST_pushAll"
      || name == "Data_Array_ST_pushAllImpl"
      || name == "Data_Array_ST_pop"
      || name == "Data_Array_ST_popImpl"
      || name == "Data_Array_ST_freeze"
      || name == "Data_Array_ST_freezeImpl"
      || name == "Data_Array_ST_thaw"
      || name == "Data_Array_ST_thawImpl"
      || name == "Data_Array_ST_unsafeFreeze"
      || name == "Data_Array_ST_unsafeFreezeImpl"
      || name == "Data_Array_ST_unsafeThaw"
      || name == "Data_Array_ST_unsafeThawImpl"
      || name == "Data_Array_ST_clone"
      || name == "Data_Array_ST_cloneImpl"
      || name == "Data_Array_ST_splice"
      || name == "Data_Array_ST_spliceImpl"
      || name == "Foreign_Object_ST_new"
      || name == "Foreign_Object_ST_peek"
      || name == "Foreign_Object_ST_peekImpl"
      || name == "Foreign_Object_ST_poke"
      || name == "Foreign_Object_ST_delete"
      || name == "Foreign_Object__copyST"
      || name == "Foreign_Object_thawST"
      || name == "Foreign_Object_freezeST"

inlineEffectLetWith :: ReuseContext -> String -> String -> NeutralExpr -> NeutralExpr -> Maybe NeutralExpr
inlineEffectLetWith reuseContext currentMod letName letVal letBody
  | executesInEffectBlockWith reuseContext currentMod letVal =
      if localVarName letBody == Just letName then
        Just letVal
      else case stripEffectWrappers letBody of
        NeutralExpr (EffectBind ebMbId ebLvl ebVal ebCont)
          | localVarName (stripEffectWrappers ebVal) == Just letName
          , not (Set.member letName (freeVariables ebCont)) ->
              Just (NeutralExpr (EffectBind ebMbId ebLvl letVal ebCont))
        _ -> Nothing
  | otherwise = inlineSingleCurriedEffectLet currentMod letName letVal letBody

inlineEffectLet :: String -> String -> NeutralExpr -> NeutralExpr -> Maybe NeutralExpr
inlineEffectLet currentMod letName letVal letBody
  | executesInEffectBlock currentMod letVal =
      if localVarName letBody == Just letName then
        Just letVal
      else case stripEffectWrappers letBody of
        NeutralExpr (EffectBind ebMbId ebLvl ebVal ebCont)
          | localVarName ebVal == Just letName
          , not (Set.member letName (freeVariables ebCont)) ->
              Just (NeutralExpr (EffectBind ebMbId ebLvl letVal ebCont))
        _ -> Nothing
  | otherwise = inlineSingleCurriedEffectLet currentMod letName letVal letBody

-- Inline `let f = (let ... in \p0 .. pk -> Effect ...)` when `f` is only
-- called saturated once inside `letBody` (e.g. a lifted `Effect` action inside
-- a `ReaderT`/`StateT` transformer branch).
inlineSingleCurriedEffectLet :: String -> String -> NeutralExpr -> NeutralExpr -> Maybe NeutralExpr
inlineSingleCurriedEffectLet currentMod letName letVal letBody =
  let
    nameOf mbId lvl = case mbId of
      Just (Ident n) -> sanitizeIdent n
      Nothing -> "lvl_" <> show (unwrap lvl)
    peelLets acc e = case stripCodegenWrappers e of
      NeutralExpr (Let mbId lvl v inner) ->
        peelLets (Array.snoc acc { mbId, lvl, name: nameOf mbId lvl, val: v }) inner
      other -> { lets: acc, leaf: other }
    peelCurriedAbs acc e = case stripCodegenWrappers e of
      NeutralExpr (Abs params inner) ->
        let ps = map (\(Tuple mbId lvl) -> nameOf mbId lvl) (NonEmptyArray.toArray params)
        in peelCurriedAbs (acc <> ps) inner
      other -> { params: acc, body: other }
    peeled = peelLets [] letVal
    absInfo = peelCurriedAbs [] peeled.leaf
    arity = Array.length absInfo.params
    valFvs = Set.delete letName (freeVariables letVal)
    letNames = Set.fromFoldable (map _.name peeled.lets)
    innerLetsFvs = Array.foldl (\acc l -> Set.union acc (freeVariables l.val)) Set.empty peeled.lets
    paramSet = Set.fromFoldable (Array.filter (_ /= "_") absInfo.params)
    peelCurriedApp e = case stripCodegenWrappers e of
      NeutralExpr (App f as) ->
        let inner = peelCurriedApp f
        in { head: inner.head, args: inner.args <> NonEmptyArray.toArray as }
      other -> { head: other, args: [] }
    buildReplacement args =
      let argFvs = Array.foldl (\acc a -> Set.union acc (freeVariables a)) Set.empty args
          safeOrder = Set.isEmpty (Set.intersection paramSet innerLetsFvs)
          withLets = Array.foldr (\l acc -> NeutralExpr (Let l.mbId l.lvl l.val acc)) absInfo.body peeled.lets
          withParams = Array.foldr (\(Tuple p a) acc ->
            if p == "_" then acc
            else NeutralExpr (Let (Just (Ident p)) (Level (-1)) a acc)
          ) withLets (Array.zip absInfo.params args)
      in if safeOrder && Set.isEmpty (Set.intersection letNames argFvs) then Just withParams else Nothing
    combineArr f xs = Array.foldl (\mbAcc x -> do
        acc <- mbAcc
        r <- f x
        guard (acc.count + r.count <= 1)
        pure { count: acc.count + r.count, expr: Array.snoc acc.expr r.expr }
      ) (Just { count: 0, expr: [] }) xs
    subst e@(NeutralExpr syn) =
      if not (Set.member letName (freeVariables e)) then Just { count: 0, expr: e }
      else case peelCurriedApp e of
        pa | localVarName pa.head == Just letName && Array.length pa.args == arity ->
          if Array.any (\a -> Set.member letName (freeVariables a)) pa.args then Nothing
          else map (\rep -> { count: 1, expr: rep }) (buildReplacement pa.args)
        _ -> case syn of
          Typed ty inner -> map (\r -> { count: r.count, expr: NeutralExpr (Typed ty r.expr) }) (subst inner)
          Syn.TypeApp inner t -> map (\r -> { count: r.count, expr: NeutralExpr (Syn.TypeApp r.expr t) }) (subst inner)
          EffectDefer inner -> map (\r -> { count: r.count, expr: NeutralExpr (EffectDefer r.expr) }) (subst inner)
          EffectPure inner -> map (\r -> { count: r.count, expr: NeutralExpr (EffectPure r.expr) }) (subst inner)
          EffectBind mbId lvl v b -> do
            let bName = nameOf mbId lvl
            rv <- subst v
            if bName == letName then pure { count: rv.count, expr: NeutralExpr (EffectBind mbId lvl rv.expr b) }
            else do
              guard (not (Set.member bName valFvs && Set.member letName (freeVariables b)))
              rb <- subst b
              guard (rv.count + rb.count <= 1)
              pure { count: rv.count + rb.count, expr: NeutralExpr (EffectBind mbId lvl rv.expr rb.expr) }
          Let mbId lvl v b -> do
            let bName = nameOf mbId lvl
            rv <- subst v
            if bName == letName then pure { count: rv.count, expr: NeutralExpr (Let mbId lvl rv.expr b) }
            else do
              guard (not (Set.member bName valFvs && Set.member letName (freeVariables b)))
              rb <- subst b
              guard (rv.count + rb.count <= 1)
              pure { count: rv.count + rb.count, expr: NeutralExpr (Let mbId lvl rv.expr rb.expr) }
          Branch bs def -> do
            rbs <- combineArr (\(Pair c b) -> do
              guard (not (Set.member letName (freeVariables c)))
              rb <- subst b
              pure { count: rb.count, expr: Pair c rb.expr }
            ) (NonEmptyArray.toArray bs)
            rd <- subst def
            guard (rbs.count + rd.count <= 1)
            bsNe <- NonEmptyArray.fromArray rbs.expr
            pure { count: rbs.count + rd.count, expr: NeutralExpr (Branch bsNe rd.expr) }
          _ -> Nothing
  in if arity > 0 && arity <= 4 && (isEffectNode absInfo.body || executesInEffectBlock currentMod absInfo.body) then
       case subst letBody of
         Just { count: 1, expr: rewritten } -> Just rewritten
         _ -> Nothing
     else Nothing

collectHoistableLoopArrays
  :: ValueEnums
  -> String
  -> Map.Map String (Array (Tuple String ExprType))
  -> ReuseContext
  -> Map.Map String ExprType
  -> Set.Set String
  -> NeutralExpr
  -> Array { varName :: String, kind :: String, adtInner :: Maybe { innerAdt :: String, isScalarAdt :: Boolean } }
collectHoistableLoopArrays valueEnums currentMod globalClassFields reuseContext loopBound varyingVars rootBody =
  let
    identOf mbId lvl = case mbId of
      Just (Ident n) -> sanitizeIdent n
      Nothing -> "lvl_" <> show (unwrap lvl)
    collect e@(NeutralExpr syn) =
      let fromSelf = case matchFusedOptCall currentMod e of
            Just (OptArrayIndex arrExpr _) -> case localVarName arrExpr of
              Just nm -> { arrs: Set.singleton nm, optArrs: Set.singleton nm, rawIdxArrs: Set.empty, shadowed: Set.empty }
              Nothing -> { arrs: Set.empty, optArrs: Set.empty, rawIdxArrs: Set.empty, shadowed: Set.empty }
            _ -> case syn of
              PrimOp (Op2 OpArrayIndex arrExpr _) -> case localVarName arrExpr of
                Just nm -> { arrs: Set.singleton nm, optArrs: Set.empty, rawIdxArrs: Set.singleton nm, shadowed: Set.empty }
                Nothing -> { arrs: Set.empty, optArrs: Set.empty, rawIdxArrs: Set.empty, shadowed: Set.empty }
              _ -> { arrs: Set.empty, optArrs: Set.empty, rawIdxArrs: Set.empty, shadowed: Set.empty }
          merge a b = { arrs: Set.union a.arrs b.arrs, optArrs: Set.union a.optArrs b.optArrs, rawIdxArrs: Set.union a.rawIdxArrs b.rawIdxArrs, shadowed: Set.union a.shadowed b.shadowed }
          childRes = case syn of
            Let mbId lvl v b ->
              let r = merge (collect v) (collect b)
              in r { shadowed = Set.insert (identOf mbId lvl) r.shadowed }
            EffectBind mbId lvl v b ->
              let r = merge (collect v) (collect b)
              in r { shadowed = Set.insert (identOf mbId lvl) r.shadowed }
            LetRec _ bs b ->
              Array.foldl (\acc (Tuple (Ident n) v) ->
                let r = merge acc (collect v)
                in r { shadowed = Set.insert (sanitizeIdent n) r.shadowed }) (collect b) (NonEmptyArray.toArray bs)
            Abs ps b ->
              let r = collect b
                  psSet = Set.fromFoldable (map (\(Tuple m l) -> identOf m l) (NonEmptyArray.toArray ps))
              in r { shadowed = Set.union psSet r.shadowed }
            UncurriedAbs ps b ->
              let r = collect b
                  psSet = Set.fromFoldable (map (\(Tuple m l) -> identOf m l) ps)
              in r { shadowed = Set.union psSet r.shadowed }
            UncurriedEffectAbs ps b ->
              let r = collect b
                  psSet = Set.fromFoldable (map (\(Tuple m l) -> identOf m l) ps)
              in r { shadowed = Set.union psSet r.shadowed }
            _ -> Array.foldl (\acc ch -> merge acc (collect ch)) { arrs: Set.empty, optArrs: Set.empty, rawIdxArrs: Set.empty, shadowed: Set.empty } (exprChildren e)
      in merge fromSelf childRes
    info = collect rootBody
    eligible = Array.mapMaybe (\nm ->
      if Set.member nm varyingVars
        || Set.member nm info.shadowed
        || Map.member nm reuseContext.intArraySliceVars
        || Map.member nm reuseContext.numArraySliceVars
        || Map.member nm reuseContext.boxedArraySliceVars
        || Map.member nm reuseContext.adtArraySliceVars
        || Map.member nm reuseContext.unboxedVars
        || Map.member nm reuseContext.intSTArrVars
        || Map.member nm reuseContext.intRefVars then Nothing
      else case Map.lookup nm loopBound of
        Just ty | codegenExprTypeWithValueEnums valueEnums currentMod false ty == "crate::UnknownType" ->
          let kind = case unwrapType ty of
                Array Int -> "int"
                Array Number -> "num"
                _ -> "boxed"
              adtInner = case unwrapType ty of
                Array elTy
                  | kind == "boxed"
                  , Set.member nm info.optArrs
                  , not (Set.member nm info.rawIdxArrs) ->
                      sharedAdtUnboxInner valueEnums currentMod globalClassFields elTy >>= \innerAdt ->
                        if Set.member innerAdt reuseContext.plainScalarAdts then
                          Just { innerAdt, isScalarAdt: true }
                        else Nothing
                _ -> Nothing
          in Just { varName: nm, kind, adtInner }
        _ -> Nothing
    ) (Array.fromFoldable info.arrs)
  in Array.take 2 eligible

wrapHoistedLoopArraySlices
  :: ValueEnums
  -> String
  -> Map.Map String (Array (Tuple String ExprType))
  -> ReuseContext
  -> Map.Map String ExprType
  -> Set.Set String
  -> NeutralExpr
  -> (ReuseContext -> String)
  -> String
wrapHoistedLoopArraySlices valueEnums currentMod globalClassFields reuseContext loopBound varyingVars rootBody emitLoop =
  let specs = collectHoistableLoopArrays valueEnums currentMod globalClassFields reuseContext loopBound varyingVars rootBody
      sliceVarFor s = (if s.kind == "int" then "__purust_isl_" else if s.kind == "num" then "__purust_nsl_" else "__purust_bsl_") <> s.varName
      sliceMethodFor isI32 s = if s.kind == "int" then (if isI32 then "int32_array_slice_now" else "int_array_slice_now") else if s.kind == "num" then "number_array_slice_now" else "boxed_array_slice_now"
      adtSliceVarFor s = "__purust_tsl_" <> s.varName
      addSlice isI32 r s sv =
        if s.kind == "int" then r { intArraySliceVars = Map.insert s.varName sv r.intArraySliceVars, int32SliceVars = if isI32 then Set.insert s.varName r.int32SliceVars else Set.delete s.varName r.int32SliceVars }
        else if s.kind == "num" then r { numArraySliceVars = Map.insert s.varName sv r.numArraySliceVars }
        else r { boxedArraySliceVars = Map.insert s.varName sv r.boxedArraySliceVars }
      wrapAdtVec s sv innerEmit r = case s.adtInner of
        Nothing -> innerEmit r
        Just ai ->
          let tsv = adtSliceVarFor s
              rAdt = r { adtArraySliceVars = Map.insert s.varName { sliceVar: tsv, innerAdt: ai.innerAdt, isScalarAdt: ai.isScalarAdt } r.adtArraySliceVars }
              vecBind =
                if ai.isScalarAdt then
                  "let " <> tsv <> ": std::vec::Vec<" <> ai.innerAdt <> "> = " <> sv <> ".iter().map(|__v| __v.unwrap_class::<" <> ai.innerAdt <> ">().clone()).collect();"
                else
                  "let " <> tsv <> ": std::vec::Vec<&" <> ai.innerAdt <> "> = " <> sv <> ".iter().map(|__v| __v.unwrap_class::<" <> ai.innerAdt <> ">()).collect();"
          in "if " <> sv <> ".len() <= 4096 {\n            " <> vecBind <> "\n            " <> innerEmit rAdt <> "\n        } else {\n            " <> innerEmit r <> "\n        }"
  in case specs of
    [] -> emitLoop reuseContext
    [ s0 ] ->
      let sv0 = sliceVarFor s0
      in if s0.kind == "int" then
           let r32 = addSlice true reuseContext s0 sv0
               r64 = addSlice false reuseContext s0 sv0
           in "if let std::option::Option::Some(" <> sv0 <> ") = (" <> s0.varName <> ").int32_array_slice_now() {\n        " <> wrapAdtVec s0 sv0 emitLoop r32 <> "\n    } else if let std::option::Option::Some(" <> sv0 <> ") = (" <> s0.varName <> ").int_array_slice_now() {\n        " <> wrapAdtVec s0 sv0 emitLoop r64 <> "\n    } else {\n        " <> emitLoop reuseContext <> "\n    }"
         else
           let m0 = sliceMethodFor false s0
               fastReuse = addSlice false reuseContext s0 sv0
           in "if let std::option::Option::Some(" <> sv0 <> ") = (" <> s0.varName <> ")." <> m0 <> "() {\n        " <> wrapAdtVec s0 sv0 emitLoop fastReuse <> "\n    } else {\n        " <> emitLoop reuseContext <> "\n    }"
    [ s0, s1 ] ->
      let sv0 = sliceVarFor s0
          sv1 = sliceVarFor s1
      in if s0.kind == "int" || s1.kind == "int" then
           let m0_32 = sliceMethodFor true s0
               m1_32 = sliceMethodFor true s1
               m0_64 = sliceMethodFor false s0
               m1_64 = sliceMethodFor false s1
               r32 = addSlice true (addSlice true reuseContext s0 sv0) s1 sv1
               r64 = addSlice false (addSlice false reuseContext s0 sv0) s1 sv1
           in "if let (std::option::Option::Some(" <> sv0 <> "), std::option::Option::Some(" <> sv1 <> ")) = ((" <> s0.varName <> ")." <> m0_32 <> "(), (" <> s1.varName <> ")." <> m1_32 <> "()) {\n        " <> wrapAdtVec s0 sv0 (\r0 -> wrapAdtVec s1 sv1 emitLoop r0) r32 <> "\n    } else if let (std::option::Option::Some(" <> sv0 <> "), std::option::Option::Some(" <> sv1 <> ")) = ((" <> s0.varName <> ")." <> m0_64 <> "(), (" <> s1.varName <> ")." <> m1_64 <> "()) {\n        " <> wrapAdtVec s0 sv0 (\r0 -> wrapAdtVec s1 sv1 emitLoop r0) r64 <> "\n    } else {\n        " <> emitLoop reuseContext <> "\n    }"
         else
           let m0 = sliceMethodFor false s0
               m1 = sliceMethodFor false s1
               fastReuse = addSlice false (addSlice false reuseContext s0 sv0) s1 sv1
           in "if let (std::option::Option::Some(" <> sv0 <> "), std::option::Option::Some(" <> sv1 <> ")) = ((" <> s0.varName <> ")." <> m0 <> "(), (" <> s1.varName <> ")." <> m1 <> "()) {\n        " <> wrapAdtVec s0 sv0 (\r0 -> wrapAdtVec s1 sv1 emitLoop r0) fastReuse <> "\n    } else {\n        " <> emitLoop reuseContext <> "\n    }"
    _ -> emitLoop reuseContext

isGuaranteedEffectBody :: String -> Map String Int -> NeutralExpr -> Boolean
isGuaranteedEffectBody currentMod effArities = go
  where
  go (NeutralExpr syn) = case syn of
    EffectBind _ _ _ _ -> true
    EffectPure _ -> true
    PrimEffect _ -> true
    UncurriedEffectApp _ _ -> true
    Typed _ inner -> go inner
    Syn.TypeApp inner _ -> go inner
    EffectDefer inner -> go inner
    Let _ _ _ b -> go b
    LetRec _ _ b -> go b
    Branch bs def ->
      let arms = Array.snoc (map (\(Pair _ b) -> b) (NonEmptyArray.toArray bs)) def
          nonFail = Array.filter (\a -> case stripCodegenWrappers a of
            NeutralExpr (Fail _) -> false
            _ -> true) arms
      in not (Array.null nonFail) && Array.all go nonFail
    App fn args ->
      let argsArr = NonEmptyArray.toArray args
      in isJust (directNowEffectCall Map.empty currentMod fn argsArr)
        || isJust (inlineEffectLoopCall currentMod fn argsArr)
        || isJust (inlineRefModifyCall currentMod fn argsArr)
        || isJust (tailRecEffectCall currentMod fn argsArr)
        || isEffectArrayIntrinsic currentMod fn argsArr
        || (case directCallName currentMod fn >>= \nm -> Map.lookup nm effArities of
             Just ar -> Array.length argsArr == ar
             Nothing -> false)
        || (case localVarName fn >>= \nm -> Map.lookup nm effArities of
             Just ar -> Array.length argsArr == ar
             Nothing -> false)
    UncurriedApp fn args ->
      case localVarName fn >>= \nm -> Map.lookup nm effArities of
        Just ar -> Array.length args == ar
        Nothing -> false
    _ -> false

executesInEffectBlockWith :: ReuseContext -> String -> NeutralExpr -> Boolean
executesInEffectBlockWith reuseContext currentMod (NeutralExpr e) = case e of
  EffectBind _ _ _ _ -> true
  EffectPure _ -> true
  PrimEffect _ -> true
  UncurriedEffectApp _ _ -> true
  Branch _ _ -> true
  Fail _ -> true
  App fn args ->
    let argsArr = NonEmptyArray.toArray args
        isImmediateEffAbs cur rem = case stripCodegenWrappers cur of
          NeutralExpr (Abs ps b) ->
            let n = NonEmptyArray.length ps
            in if rem == n then executesInEffectBlockWith reuseContext currentMod b
               else if rem > n then isImmediateEffAbs b (rem - n)
               else false
          _ -> false
    in isJust (directNowEffectCall Map.empty currentMod fn argsArr)
      || isJust (inlineEffectLoopCall currentMod fn argsArr)
      || isJust (inlineRefModifyCall currentMod fn argsArr)
      || isJust (tailRecEffectCall currentMod fn argsArr)
      || isEffectArrayIntrinsic currentMod fn argsArr
      || (directCallName currentMod fn == Just "Effect_Exception_try" && Array.length argsArr == 1)
      || (directCallName currentMod fn == Just "Effect_Exception_catchException" && Array.length argsArr == 2)
      || isImmediateEffAbs fn (Array.length argsArr)
      || (case directCallName currentMod fn >>= \nm -> Map.lookup nm reuseContext.directEffFns of
           Just info -> Array.length argsArr == Array.length info.argTypes
           Nothing -> false)
      || (case localVarName fn >>= \nm -> Map.lookup nm reuseContext.localDirectFns of
           Just info -> info.isEffect && Array.length argsArr == Array.length info.paramTypes
           Nothing -> false)
  UncurriedApp fn args ->
    case localVarName fn >>= \nm -> Map.lookup nm reuseContext.localDirectFns of
      Just info -> info.isEffect && Array.length args == Array.length info.paramTypes
      Nothing -> false
  Let mbId lvl val body ->
    executesInEffectBlockWith reuseContext currentMod body
      || (let bName = case mbId of
                Just (Ident n) -> sanitizeIdent n
                Nothing -> "lvl_" <> show (unwrap lvl)
          in localVarName body == Just bName && executesInEffectBlockWith reuseContext currentMod val)
  LetRec _ _ body -> executesInEffectBlockWith reuseContext currentMod body
  Var _ -> directCallName currentMod (NeutralExpr e) == Just "Data_Array_ST_new"
  Typed _ inner -> executesInEffectBlockWith reuseContext currentMod inner
  Syn.TypeApp inner _ -> executesInEffectBlockWith reuseContext currentMod inner
  EffectDefer inner -> executesInEffectBlockWith reuseContext currentMod inner
  _ -> false

executesInEffectBlock :: String -> NeutralExpr -> Boolean
executesInEffectBlock currentMod (NeutralExpr e) = case e of
  EffectBind _ _ _ _ -> true
  EffectPure _ -> true
  PrimEffect _ -> true
  UncurriedEffectApp _ _ -> true
  Branch _ _ -> true
  Fail _ -> true
  App fn args ->
    let argsArr = NonEmptyArray.toArray args
        isImmediateEffAbs e' rem = case stripCodegenWrappers e' of
          NeutralExpr (Abs ps b) ->
            let n = NonEmptyArray.length ps
            in if rem == n then executesInEffectBlock currentMod b
               else if rem > n then isImmediateEffAbs b (rem - n)
               else false
          _ -> false
    in isJust (directNowEffectCall Map.empty currentMod fn argsArr)
      || isJust (inlineEffectLoopCall currentMod fn argsArr)
      || isJust (inlineRefModifyCall currentMod fn argsArr)
      || isJust (tailRecEffectCall currentMod fn argsArr)
      || isEffectArrayIntrinsic currentMod fn argsArr
      || (directCallName currentMod fn == Just "Effect_Exception_try" && Array.length argsArr == 1)
      || (directCallName currentMod fn == Just "Effect_Exception_catchException" && Array.length argsArr == 2)
      || isImmediateEffAbs fn (Array.length argsArr)
  Let mbId lvl val body ->
    executesInEffectBlock currentMod body
      || (let bName = case mbId of
                Just (Ident n) -> sanitizeIdent n
                Nothing -> "lvl_" <> show (unwrap lvl)
          in localVarName body == Just bName && executesInEffectBlock currentMod val)
  LetRec _ _ body -> executesInEffectBlock currentMod body
  Typed _ inner -> executesInEffectBlock currentMod inner
  Syn.TypeApp inner _ -> executesInEffectBlock currentMod inner
  EffectDefer inner -> executesInEffectBlock currentMod inner
  _ -> false

isEffectArrayIntrinsic :: String -> NeutralExpr -> Array NeutralExpr -> Boolean
isEffectArrayIntrinsic currentMod fn args = case arrayIntrinsicCall currentMod true fn args of
  Just (TraverseArray { kind: ArrayMonadEffect }) -> true
  Just (FoldMArray { kind: ArrayMonadEffect }) -> true
  Just (SortArray { isST: true }) -> true
  Just (SortWithArray { isST: true }) -> true
  _ -> false

wrapSTWorkerLockBlock
  :: TypedRecordLayouts
  -> Map.Map String String
  -> ValueEnums
  -> Map.Map String (Array (Tuple String ExprType))
  -> String
  -> String
  -> STWorkerRetKind
  -> Array String
  -> Array String
  -> Array STWorkerParam
  -> String
  -> String
wrapSTWorkerLockBlock typedLayouts renames valueEnums globalClassFields currentMod workerName retKind capNames paramNames stParams fallbackBody =
  let arrStPrefix = if currentMod == "Data_Array_ST" then "crate::" else "Purs_Data_Array_ST::"
      stMap = Map.fromFoldable (map (\sp -> Tuple sp.paramIdx sp) stParams)
      arrSpecs = Array.mapMaybe (\sp ->
        map (\pNm -> { varName: pNm, elemKind: sp.elemKind, readOnly: sp.readOnly }) (Array.index paramNames sp.paramIdx)
      ) stParams
      n = Array.length arrSpecs
      blkLabel = "'__purust_st_blk_" <> (fromMaybe "0" (map _.varName (Array.head arrSpecs)))
      cellDecls = String.joinWith "" (Array.mapWithIndex (\i a ->
        "    let __st_c_" <> show i <> " = " <> arrStPrefix <> "purust_st_array(&" <> a.varName <> ");\n"
      ) arrSpecs)
      disjointChecks =
        if n <= 1 then []
        else Array.concatMap (\i ->
          map (\j -> "!std::ptr::eq(__st_c_" <> show i <> ", __st_c_" <> show j <> ")") (Array.range (i + 1) (n - 1))
        ) (Array.range 0 (n - 2))
      guardDecls = String.joinWith "" (Array.mapWithIndex (\i a ->
        let mutKw = if a.readOnly then "" else "mut "
            initEmpty = if a.readOnly then "" else
              "        if matches!(*__st_g_" <> show i <> ", " <> arrStPrefix <> "PurustSTBuf::Empty) {\n" <>
              "            *__st_g_" <> show i <> " = " <> arrStPrefix <> "PurustSTBuf::" <> stArrBufVariant a.elemKind <> "(std::rc::Rc::new(std::vec::Vec::new()));\n" <>
              "        }\n"
        in "        let " <> mutKw <> "__st_g_" <> show i <> " = __st_c_" <> show i <> ".lock();\n" <> initEmpty
      ) arrSpecs)
      optExprs = Array.mapWithIndex (\i a ->
        let variant = arrStPrefix <> "PurustSTBuf::" <> stArrBufVariant a.elemKind
        in if a.readOnly then
             "match &*__st_g_" <> show i <> " { " <> arrStPrefix <> "PurustSTBuf::Empty => std::option::Option::Some(&[][..]), " <> variant <> "(ref __rc) => std::option::Option::Some(__rc.as_slice()), _ => std::option::Option::None }"
           else
             "match *__st_g_" <> show i <> " { " <> variant <> "(ref mut __rc) => std::option::Option::Some(std::rc::Rc::make_mut(__rc)), _ => std::option::Option::None }"
      ) arrSpecs
      patBinds = map (\a -> "std::option::Option::Some(__purust_starr_vec_" <> a.varName <> ")") arrSpecs
      patStr = if n == 1 then fromMaybe "_" (Array.head patBinds) else "(" <> String.joinWith ", " patBinds <> ")"
      valStr = if n == 1 then fromMaybe "std::option::Option::None" (Array.head optExprs) else "(" <> String.joinWith ", " optExprs <> ")"
      callArgs = capNames <> Array.mapWithIndex (\i pNm ->
        if Map.member i stMap then "__purust_starr_vec_" <> pNm else pNm
      ) paramNames
      workerCallExpr = boxSTWorkerRet typedLayouts renames valueEnums globalClassFields currentMod retKind (workerName <> "(" <> String.joinWith ", " callArgs <> ")")
      lockedInner =
        guardDecls <>
        "        if let " <> patStr <> " = " <> valStr <> " {\n" <>
        "            break " <> blkLabel <> " " <> workerCallExpr <> ";\n" <>
        "        }\n"
      disjointWrapped =
        if Array.null disjointChecks then
          "    {\n" <> lockedInner <> "    }\n"
        else
          "    if " <> String.joinWith " && " disjointChecks <> " {\n" <> lockedInner <> "    }\n"
  in blkLabel <> ": {\n" <> cellDecls <> disjointWrapped <> "    " <> fallbackBody <> "\n}"

hoistUntouchedPropsForBoxedPoke
  :: TypedRecordLayouts
  -> Map.Map String String
  -> ValueEnums
  -> String
  -> Set.Set String
  -> Map.Map String { vecVar :: String, elemKind :: STArrElemKind, readOnly :: Boolean }
  -> Map.Map String ExprType
  -> Set.Set String
  -> String
  -> NeutralExpr
  -> NeutralExpr
  -> { decls :: String, body :: NeutralExpr, bound :: Map.Map String ExprType }
hoistUntouchedPropsForBoxedPoke typedLayouts renames valueEnums currentMod knownRecordShapes stArrVars bound alive bindName realVal body =
  let noChange = { decls: "", body, bound }
      extractPoke e = case stripCodegenWrappers e of
        NeutralExpr (EffectDefer inner) -> extractPoke inner
        NeutralExpr (EffectBind _ _ inner (NeutralExpr (EffectPure _))) -> extractPoke inner
        NeutralExpr (EffectBind _ _ inner (NeutralExpr (Typed _ (NeutralExpr (EffectPure _))))) -> extractPoke inner
        NeutralExpr (App fn args) -> case directCallName currentMod fn, NonEmptyArray.toArray args of
          Just "Data_Array_ST_poke", [ idxE, valE, arrE ] -> Just { idxE, valE, arrE }
          _, _ -> Nothing
        NeutralExpr (UncurriedEffectApp fn args) -> case directCallName currentMod fn, args of
          Just "Data_Array_ST_pokeImpl", [ idxE, valE, arrE ] -> Just { idxE, valE, arrE }
          _, _ -> Nothing
        _ -> Nothing
      identOf mbId lvl = case mbId of
        Just (Ident n) -> sanitizeIdent n
        Nothing -> "lvl_" <> show (unwrap lvl)
      rewriteOnlyUntouched baseNm updatedKeys root = go root
        where
        varFor k = "__purust_up_" <> baseNm <> "_" <> fieldBase renames k
        combineList :: forall a b. (a -> Maybe { props :: Set.Set String, expr :: b }) -> Array a -> Maybe { props :: Set.Set String, exprs :: Array b }
        combineList f xs = Array.foldl (\mbAcc x -> do
            acc <- mbAcc
            r <- f x
            pure { props: Set.union acc.props r.props, exprs: Array.snoc acc.exprs r.expr }
          ) (Just { props: Set.empty, exprs: [] }) xs
        go e@(NeutralExpr syn) = case syn of
          Typed ty inner -> map (\r -> r { expr = NeutralExpr (Typed ty r.expr) }) (go inner)
          Syn.TypeApp inner tys -> map (\r -> r { expr = NeutralExpr (Syn.TypeApp r.expr tys) }) (go inner)
          Accessor base (GetProp k)
            | localVarName base == Just baseNm ->
                if Set.member k updatedKeys then Nothing
                else Just { props: Set.singleton k, expr: NeutralExpr (Local (Just (Ident (varFor k))) (Level (-1))) }
          Local mbId lvl ->
            if identOf mbId lvl == baseNm then Nothing
            else Just { props: Set.empty, expr: e }
          Var _ -> Just { props: Set.empty, expr: e }
          CtorDef _ _ _ _ -> Just { props: Set.empty, expr: e }
          PrimUndefined -> Just { props: Set.empty, expr: e }
          Fail _ -> Just { props: Set.empty, expr: e }
          Lit (LitArray xs) -> map (\r -> { props: r.props, expr: NeutralExpr (Lit (LitArray r.exprs)) }) (combineList go xs)
          Lit (LitRecord ps) -> map (\r -> { props: r.props, expr: NeutralExpr (Lit (LitRecord r.exprs)) }) (combineList (\(Prop pk pv) -> map (\rv -> { props: rv.props, expr: Prop pk rv.expr }) (go pv)) ps)
          Lit _ -> Just { props: Set.empty, expr: e }
          App fn args -> do
            rf <- go fn
            ra <- combineList go (NonEmptyArray.toArray args)
            ne <- NonEmptyArray.fromArray ra.exprs
            pure { props: Set.union rf.props ra.props, expr: NeutralExpr (App rf.expr ne) }
          UncurriedApp fn args -> do
            rf <- go fn
            ra <- combineList go args
            pure { props: Set.union rf.props ra.props, expr: NeutralExpr (UncurriedApp rf.expr ra.exprs) }
          UncurriedEffectApp fn args -> do
            rf <- go fn
            ra <- combineList go args
            pure { props: Set.union rf.props ra.props, expr: NeutralExpr (UncurriedEffectApp rf.expr ra.exprs) }
          Accessor base acc -> map (\r -> r { expr = NeutralExpr (Accessor r.expr acc) }) (go base)
          Update base ps -> do
            rb <- go base
            rp <- combineList (\(Prop pk pv) -> map (\rv -> { props: rv.props, expr: Prop pk rv.expr }) (go pv)) ps
            pure { props: Set.union rb.props rp.props, expr: NeutralExpr (Update rb.expr rp.exprs) }
          CtorSaturated q ct tn cn fs ->
            map (\r -> { props: r.props, expr: NeutralExpr (CtorSaturated q ct tn cn r.exprs) })
              (combineList (\(Tuple fk fv) -> map (\rv -> { props: rv.props, expr: Tuple fk rv.expr }) (go fv)) fs)
          PrimOp (Op1 op1 a) -> map (\r -> r { expr = NeutralExpr (PrimOp (Op1 op1 r.expr)) }) (go a)
          PrimOp (Op2 op2 a b) -> do
            ra <- go a
            rb <- go b
            pure { props: Set.union ra.props rb.props, expr: NeutralExpr (PrimOp (Op2 op2 ra.expr rb.expr)) }
          Branch bs def -> do
            rbs <- combineList (\(Pair c b) -> do
              rc <- go c
              rb <- go b
              pure { props: Set.union rc.props rb.props, expr: Pair rc.expr rb.expr }
            ) (NonEmptyArray.toArray bs)
            rd <- go def
            ne <- NonEmptyArray.fromArray rbs.exprs
            pure { props: Set.union rbs.props rd.props, expr: NeutralExpr (Branch ne rd.expr) }
          Let mbId lvl v b -> do
            rv <- go v
            if identOf mbId lvl == baseNm then pure { props: rv.props, expr: NeutralExpr (Let mbId lvl rv.expr b) }
            else do
              rb <- go b
              pure { props: Set.union rv.props rb.props, expr: NeutralExpr (Let mbId lvl rv.expr rb.expr) }
          EffectBind mbId lvl v b -> do
            rv <- go v
            if identOf mbId lvl == baseNm then pure { props: rv.props, expr: NeutralExpr (EffectBind mbId lvl rv.expr b) }
            else do
              rb <- go b
              pure { props: Set.union rv.props rb.props, expr: NeutralExpr (EffectBind mbId lvl rv.expr rb.expr) }
          EffectPure inner -> map (\r -> r { expr = NeutralExpr (EffectPure r.expr) }) (go inner)
          EffectDefer inner -> map (\r -> r { expr = NeutralExpr (EffectDefer r.expr) }) (go inner)
          _ -> if Set.member baseNm (freeVariables e) then Nothing else Just { props: Set.empty, expr: e }
  in case extractPoke realVal of
    Just pk
      | Just arrNm <- localVarName pk.arrE
      , Just stInfo <- Map.lookup arrNm stArrVars
      , stInfo.elemKind == STArrBoxed && not stInfo.readOnly
      , NeutralExpr (Update baseE props) <- stripCodegenWrappers pk.valE
      , Just baseNm <- localVarName baseE
      , baseNm /= arrNm && baseNm /= bindName
      , not (Set.member baseNm alive)
      , Set.member baseNm (freeVariables body)
      , not (Set.member baseNm (freeVariables pk.idxE))
      , not (Set.member arrNm (freeVariables pk.valE))
      , Just baseTy <- Map.lookup baseNm bound
      , codegenExprTypeWithValueEnums valueEnums currentMod false baseTy == "crate::UnknownType" ->
          let updatedKeys = Set.fromFoldable (map (\(Prop k _) -> k) props)
          in case rewriteOnlyUntouched baseNm updatedKeys body of
            Just rw | not (Set.isEmpty rw.props) ->
              let propList = Array.fromFoldable rw.props
                  varNames = map (\k -> "__purust_up_" <> baseNm <> "_" <> fieldBase renames k) propList
                  bodyBoundSet = boundNames body
                  bodyFreeSet = freeVariables body
                  hygienic = Array.all (\vn -> not (Map.member vn bound) && not (Set.member vn alive) && not (Set.member vn bodyFreeSet) && not (Set.member vn bodyBoundSet)) varNames
              in if hygienic then
                   let mbBaseRec = closedRecordStruct renames knownRecordShapes baseTy
                       rowFields = case unwrapType baseTy of
                         Record (Row fs _) -> fs
                         _ -> []
                       propMeta = map (\k ->
                         let fk = fieldBase renames k
                             vn = "__purust_up_" <> baseNm <> "_" <> fk
                             fieldTy = case Array.find (\(Tuple rk _) -> rk == k) rowFields of
                               Just (Tuple _ ft) | isUnboxedRecordScalarTy ft -> unwrapType ft
                               _ -> Any
                             mbUnwrapMethod = case fieldTy of
                               Int -> Just ".unwrap_int()"
                               Number -> Just ".unwrap_number()"
                               Boolean -> Just ".unwrap_bool()"
                               Char -> Just ".unwrap_char()"
                               _ -> Nothing
                             readExpr = case mbUnwrapMethod, mbBaseRec of
                               Just um, Just rec | Set.member k rec.fieldSet ->
                                 let directVal = case lookupRecordFieldKind typedLayouts rec.structName k of
                                       Just fldKind ->
                                         if fieldKindExprType fldKind == fieldTy then "__rr." <> recordFieldIdent renames k
                                         else fieldKindBoxExpr fldKind ("__rr." <> recordFieldIdent renames k) <> um
                                       Nothing -> "__rr." <> recordFieldIdent renames k <> ".as_ref().unwrap()" <> um
                                 in "match &(" <> baseNm <> ") { purust_core::Value::" <> rec.structName <> "(ref __rr) => " <> directVal <> ", __rb => (__rb.__purust_borrow_" <> fk <> "())" <> um <> " }"
                               Just um, _ -> "(&(" <> baseNm <> ")).__purust_borrow_" <> fk <> "()" <> um
                               Nothing, Just rec | Set.member k rec.fieldSet ->
                                 let directVal = case lookupRecordFieldKind typedLayouts rec.structName k of
                                       Just fldKind -> fieldKindBoxExpr fldKind ("__rr." <> recordFieldIdent renames k)
                                       Nothing -> "__rr." <> recordFieldIdent renames k <> ".as_ref().unwrap().clone()"
                                 in "match &(" <> baseNm <> ") { purust_core::Value::" <> rec.structName <> "(ref __rr) => " <> directVal <> ", __rb => __rb.get_" <> fk <> "() }"
                               Nothing, _ -> "(" <> baseNm <> ").get_" <> fk <> "()"
                         in { vn, fieldTy, decl: "    let mut " <> vn <> " = " <> readExpr <> ";\n" }
                       ) propList
                       decls = String.joinWith "" (map _.decl propMeta)
                       newBound = Array.foldl (\b m -> Map.insert m.vn m.fieldTy b) bound propMeta
                   in { decls, body: rw.expr, bound: newBound }
                 else noChange
            _ -> noChange
    _ -> noChange

matchActiveSTWorkerCall :: String -> ReuseContext -> NeutralExpr -> Maybe STWorkerRetKind
matchActiveSTWorkerCall currentMod reuseContext expr =
  if Map.isEmpty reuseContext.intSTArrVars then Nothing
  else
    let checkCall fn argsArr = do
          calleeNm <- case localVarName fn of
            Just lNm -> case Map.lookup lNm reuseContext.localDirectFns of
              Just lInfo | lInfo.isEffect -> Just lNm
              _ -> Nothing
            Nothing -> directCallName currentMod fn
          stSpec <- Map.lookup calleeNm reuseContext.stWorkerSpecs
          guard (stSpec.retKind /= STRetBoxed && Array.length argsArr == stSpec.arity)
          resolved <- traverse (\sp -> do
            arg <- Array.index argsArr sp.paramIdx
            aNm <- localVarName arg
            stInfo <- Map.lookup aNm reuseContext.intSTArrVars
            guard (stInfo.elemKind == sp.elemKind && (not stInfo.readOnly || sp.readOnly))
            pure { nm: aNm, ro: sp.readOnly }
          ) stSpec.stParams
          let noAliasConflict = Array.all (\i -> case Array.index resolved i of
                Nothing -> true
                Just a -> Array.all (\b -> a.nm /= b.nm || (a.ro && b.ro)) (Array.drop (i + 1) resolved)
              ) (Array.range 0 (Array.length resolved - 1))
          guard noAliasConflict
          pure stSpec.retKind
    in case stripCodegenWrappers expr of
      NeutralExpr (EffectDefer inner) -> matchActiveSTWorkerCall currentMod reuseContext inner
      NeutralExpr (App fn args) -> checkCall fn (NonEmptyArray.toArray args)
      NeutralExpr (UncurriedApp fn args) -> checkCall fn args
      _ -> Nothing

inferEffectScalarLeafTyWith
  :: ValueEnums
  -> String
  -> ReuseContext
  -> Map.Map String ExprType
  -> Map.Map String (Array (Tuple String ExprType))
  -> Map.Map String ExprType
  -> NeutralExpr
  -> Maybe ExprType
inferEffectScalarLeafTyWith valueEnums currentMod reuseContext aritiesMap globalClassFields = go
  where
  stripEff e = case stripCodegenWrappers e of
    NeutralExpr (EffectDefer inner) -> stripEff inner
    NeutralExpr (Abs _ inner) -> stripEff inner
    NeutralExpr (UncurriedEffectAbs _ inner) -> stripEff inner
    NeutralExpr (Let ident l v innerBody) -> NeutralExpr (Let ident l v (stripEff innerBody))
    NeutralExpr (LetRec l bindings innerBody) -> NeutralExpr (LetRec l bindings (stripEff innerBody))
    NeutralExpr (Typed ty inner) -> NeutralExpr (Typed ty (stripEff inner))
    other -> other
  go curBound e = case stripCodegenWrappers e of
    NeutralExpr (EffectDefer inner) -> go curBound inner
    NeutralExpr (EffectPure p) ->
      let pt = unwrapType (inferTypeExpr currentMod aritiesMap globalClassFields curBound p)
      in if pt == Boolean || pt == Int || pt == Number || pt == Char || pt == Unit then Just pt else Nothing
    NeutralExpr (Branch bs def) ->
      let arms = Array.filter (not <<< alwaysDiverges) (Array.snoc (map (\(Pair _ b) -> b) (NonEmptyArray.toArray bs)) def)
      in case traverse (go curBound) arms of
        Just tys | Just firstT <- Array.head tys, Array.all (_ == firstT) tys -> Just firstT
        _ -> Nothing
    NeutralExpr (Let lId lLvl lVal lBody) ->
      let lNm = case lId of
            Just (Ident ln) -> sanitizeIdent ln
            Nothing -> "lvl_" <> show (unwrap lLvl)
          lTy = inferTypeExpr currentMod aritiesMap globalClassFields curBound lVal
      in go (Map.insert lNm lTy curBound) lBody
    NeutralExpr (EffectBind eId eLvl eVal eBody) ->
      let eNm = case eId of
            Just (Ident en) -> sanitizeIdent en
            Nothing -> "lvl_" <> show (unwrap eLvl)
          eReal = stripEff eVal
      in case extractPeekImplCall currentMod eReal of
        Just pk ->
          let fVar = "__purust_peek_" <> eNm
              fTy = case localVarName pk.arr >>= \nm -> Map.lookup nm reuseContext.intSTArrVars of
                Just stI -> stArrElemType stI.elemKind
                Nothing -> Any
          in case extractFusedPeekBranch eNm fVar eBody of
            Just br ->
              let jT = go (Map.insert fVar fTy curBound) br.justArm
                  nT = go curBound br.nothingArm
              in case jT, nT of
                Just t1, Just t2 | t1 == t2 -> Just t1
                _, _ -> Nothing
            Nothing -> case extractFusedPeekLet eNm fVar eBody of
              Just pl | not (isEffectNode pl.justVal) && not (isEffectNode pl.nothingVal) ->
                let jTy = inferTypeExpr currentMod aritiesMap globalClassFields (Map.insert fVar fTy curBound) pl.justVal
                    nTy = inferTypeExpr currentMod aritiesMap globalClassFields curBound pl.nothingVal
                    lTy = if codegenExprTypeWithValueEnums valueEnums currentMod true jTy == codegenExprTypeWithValueEnums valueEnums currentMod true nTy then jTy else Any
                in go (Map.insert pl.letName lTy curBound) pl.rest
              _ -> Nothing
        Nothing ->
          let ebTy = case matchActiveSTWorkerCall currentMod reuseContext eReal of
                Just (STRetScalar stTy) -> stTy
                _ -> case unwrapType (inferTypeExpr currentMod aritiesMap globalClassFields curBound eVal) of
                  ADT _ _ [t] -> t
                  _ -> Any
          in go (Map.insert eNm ebTy curBound) eBody
    _ -> case matchActiveSTWorkerCall currentMod reuseContext e of
      Just (STRetScalar stTy) -> Just stTy
      _ -> Nothing

analyzeSTWorkerGroup
  :: ValueEnums
  -> String
  -> Map.Map String ExprType
  -> Map.Map String (Array (Tuple String ExprType))
  -> Map.Map String DirectEffFnInfo
  -> Map.Map String STWorkerSpec
  -> Array { name :: String, workerName :: String, captures :: Array String, params :: Array String, argTypes :: Array ExprType, outerBound :: Map.Map String ExprType, body :: NeutralExpr }
  -> Map.Map String STWorkerSpec
analyzeSTWorkerGroup valueEnums currentMod aritiesMap globalClassFields directEffFns existingSpecs groupItems =
  let
    identOf mbId lvl = case mbId of
      Just (Ident n) -> sanitizeIdent n
      Nothing -> "lvl_" <> show (unwrap lvl)
    stripEff e = case stripCodegenWrappers e of
      NeutralExpr (EffectDefer inner) -> stripEff inner
      other -> other
    calleeNameOf fn = case localVarName fn of
      Just nm -> Just nm
      Nothing -> directCallName currentMod fn
    groupMap = Map.fromFoldable (map (\it -> Tuple it.name it) groupItems)
    hasMaybe = Map.member "Data_Maybe_Just" aritiesMap && Map.member "Data_Maybe_Nothing" aritiesMap

    declaredHint innerBound nm = case Map.lookup nm innerBound of
      Just ty -> case unwrapType ty of
        ADT _ _ args -> case Array.last args of
          Just et -> case unwrapType et of
            Int -> Just STArrInt
            Number -> Just STArrNumber
            Boolean -> Just STArrBool
            Any -> Nothing
            _ -> Just STArrBoxed
          Nothing -> Nothing
        _ -> Nothing
      Nothing -> Nothing

    hintFromTy ty = case unwrapType ty of
      Int -> Just STArrInt
      Number -> Just STArrNumber
      Boolean -> Just STArrBool
      Any -> Nothing
      _ -> Just STArrBoxed

    isClosedPureExprSet targetSet = goP
      where
      goP (NeutralExpr syn) = case syn of
        Typed _ inner -> goP inner
        Syn.TypeApp inner _ -> goP inner
        Local mbId lvl -> not (Set.member (identOf mbId lvl) targetSet)
        Var _ -> true
        Fail _ -> true
        PrimUndefined -> true
        Lit (LitArray xs) -> Array.all goP xs
        Lit (LitRecord ps) -> Array.all (\(Prop _ pv) -> goP pv) ps
        Lit _ -> true
        CtorSaturated _ _ _ _ fs -> Array.all (\(Tuple _ fv) -> goP fv) fs
        Accessor base _ -> goP base
        Update base ps -> goP base && Array.all (\(Prop _ pv) -> goP pv) ps
        PrimOp (Op1 _ a) -> goP a
        PrimOp (Op2 _ a b) -> goP a && goP b
        Branch pairs def -> Array.all (\(Pair c b) -> goP c && goP b) (NonEmptyArray.toArray pairs) && goP def
        Let mbId lvl v b -> goP v && (Set.member (identOf mbId lvl) targetSet || goP b)
        App fn args ->
          let argsArr = NonEmptyArray.toArray args
              pureFn = isJust (matchFusedOptCall currentMod (NeutralExpr syn)) || case directCallName currentMod fn of
                Just nm -> nm == "Data_Array_length" || nm == "Data_Int_toNumber"
                  || nm == "Data_Int_floor" || nm == "Data_Int_ceil" || nm == "Data_Int_round"
                  || nm == "Data_Number_sqrt" || nm == "Data_Number_abs" || nm == "Data_Number_sin" || nm == "Data_Number_cos"
                  || nm == "Data_String_CodeUnits_length" || nm == "Data_Char_toCharCode" || nm == "Data_Enum_fromEnum"
                Nothing -> false
          in pureFn && Array.all goP argsArr
        UncurriedApp fn args ->
          let pureFn = isJust (matchFusedOptCall currentMod (NeutralExpr syn)) || case directCallName currentMod fn of
                Just nm -> nm == "Data_Array_unsafeIndexImpl" || nm == "Data_Array_indexImpl"
                Nothing -> false
          in pureFn && Array.all goP args
        _ -> false

    collectDirectST e@(NeutralExpr syn) =
      let emptyC = { stArr: Set.empty, shadowed: Set.empty }
          mergeC a b = { stArr: Set.union a.stArr b.stArr, shadowed: Set.union a.shadowed b.shadowed }
          addWorker fn argsArr base =
            case calleeNameOf fn >>= \nm -> Map.lookup nm existingSpecs of
              Just spec | Array.length argsArr == spec.arity ->
                Array.foldl (\acc sp -> case Array.index argsArr sp.paramIdx >>= localVarName of
                  Just rVar -> acc { stArr = Set.insert rVar acc.stArr }
                  Nothing -> acc
                ) base spec.stParams
              _ -> base
      in case syn of
        App fn args ->
          let argsArr = NonEmptyArray.toArray args
              base = addWorker fn argsArr (Array.foldl (\acc a -> mergeC acc (collectDirectST a)) (collectDirectST fn) argsArr)
          in case directCallName currentMod fn, Array.last argsArr >>= localVarName of
            Just nm, Just rVar
              | nm == "Data_Array_ST_poke" || nm == "Data_Array_ST_peek" || nm == "Data_Array_ST_push" || nm == "Data_Array_ST_pop" || nm == "Data_Array_ST_length" ->
                  base { stArr = Set.insert rVar base.stArr }
            _, _ -> base
        UncurriedApp fn args ->
          addWorker fn args (Array.foldl (\acc a -> mergeC acc (collectDirectST a)) (collectDirectST fn) args)
        UncurriedEffectApp fn args ->
          let base = Array.foldl (\acc a -> mergeC acc (collectDirectST a)) (collectDirectST fn) args
          in case directCallName currentMod fn, Array.last args >>= localVarName of
            Just nm, Just rVar
              | nm == "Data_Array_ST_peekImpl" || nm == "Data_Array_ST_pokeImpl"
                || nm == "Data_Array_ST_pushImpl" || nm == "Data_Array_ST_popImpl" || nm == "Data_Array_ST_lengthImpl" ->
                  base { stArr = Set.insert rVar base.stArr }
            _, _ -> base
        Let mbId lvl v b ->
          let m = mergeC (collectDirectST v) (collectDirectST b)
          in m { shadowed = Set.insert (identOf mbId lvl) m.shadowed }
        EffectBind mbId lvl v b ->
          let m = mergeC (collectDirectST v) (collectDirectST b)
          in m { shadowed = Set.insert (identOf mbId lvl) m.shadowed }
        LetRec _ bs b ->
          Array.foldl (\acc (Tuple (Ident n) v) -> let r = mergeC acc (collectDirectST v) in r { shadowed = Set.insert (sanitizeIdent n) r.shadowed }) (collectDirectST b) (NonEmptyArray.toArray bs)
        _ -> Array.foldl (\acc ch -> mergeC acc (collectDirectST ch)) emptyC (exprChildren e)

    eligibleParamsOf it =
      let info = collectDirectST it.body
          innerBound = Array.foldl (\b (Tuple p ty) -> if p == "_" then b else Map.insert p ty b) it.outerBound (Array.zip it.params it.argTypes)
          elig = Set.fromFoldable $ Array.mapMaybe (\(Tuple p ty) ->
            if p /= "_" && not (Set.member p info.shadowed) && codegenExprTypeWithValueEnums valueEnums currentMod false ty == "crate::UnknownType"
              then Just p else Nothing
          ) (Array.zip it.params it.argTypes)
      in { innerBound, elig, direct: Set.intersection info.stArr elig }

    itemMeta = Map.fromFoldable (map (\it -> Tuple it.name (eligibleParamsOf it)) groupItems)

    collectGroupCalls fnNm = goC
      where
      goC e@(NeutralExpr syn) = case syn of
        App fn args ->
          let argsArr = NonEmptyArray.toArray args
              sub = Array.concatMap goC argsArr
          in case calleeNameOf fn >>= \nm -> Map.lookup nm groupMap of
            Just sib | Array.length argsArr == Array.length sib.params ->
              Array.cons { caller: fnNm, callee: sib.name, args: argsArr } sub
            _ -> goC fn <> sub
        UncurriedApp fn args ->
          let sub = Array.concatMap goC args
          in case calleeNameOf fn >>= \nm -> Map.lookup nm groupMap of
            Just sib | Array.length args == Array.length sib.params ->
              Array.cons { caller: fnNm, callee: sib.name, args } sub
            _ -> goC fn <> sub
        _ -> Array.concatMap goC (exprChildren e)

    allGroupCalls = Array.concatMap (\it -> collectGroupCalls it.name it.body) groupItems

    initCands = Map.fromFoldable (map (\it ->
      Tuple it.name (fromMaybe Set.empty (map _.direct (Map.lookup it.name itemMeta)))
    ) groupItems)

    propagateCands depth cands =
      if depth <= 0 then cands
      else
        let next = Array.foldl (\acc call ->
              case Map.lookup call.caller itemMeta, Map.lookup call.callee groupMap, Map.lookup call.callee itemMeta of
                Just cMeta, Just sib, Just sMeta ->
                  let cSet = fromMaybe Set.empty (Map.lookup call.caller acc)
                      sSet = fromMaybe Set.empty (Map.lookup call.callee acc)
                      upd = Array.foldl (\st (Tuple j arg) ->
                        case localVarName arg, Array.index sib.params j of
                          Just aNm, Just bNm ->
                            let cSet' = if Set.member bNm st.s && Set.member aNm cMeta.elig then Set.insert aNm st.c else st.c
                                sSet' = if Set.member aNm cSet' && Set.member bNm sMeta.elig then Set.insert bNm st.s else st.s
                            in { c: cSet', s: sSet' }
                          _, _ -> st
                      ) { c: cSet, s: sSet } (Array.mapWithIndex Tuple call.args)
                  in Map.insert call.callee upd.s (Map.insert call.caller upd.c acc)
                _, _, _ -> acc
            ) cands allGroupCalls
        in if next == cands then cands else propagateCands (depth - 1) next

    finalCands = propagateCands 5 initCands
    candLists = Map.fromFoldable (map (\it ->
      let cSet = fromMaybe Set.empty (Map.lookup it.name finalCands)
      in Tuple it.name (Array.mapMaybe (\(Tuple i p) -> if Set.member p cSet then Just { paramIdx: i, name: p } else Nothing) (Array.mapWithIndex Tuple it.params))
    ) groupItems)
    nonEmptyItems = Array.filter (\it -> not (Array.null (fromMaybe [] (Map.lookup it.name candLists)))) groupItems
    tooMany = Array.any (\it -> Array.length (fromMaybe [] (Map.lookup it.name candLists)) > 6) nonEmptyItems

    checkItem it =
      let cList = fromMaybe [] (Map.lookup it.name candLists)
          targetSet = Set.fromFoldable (map _.name cList)
          innerBound = fromMaybe it.outerBound (map _.innerBound (Map.lookup it.name itemMeta))
          emptyRes = { info: Map.empty, edges: [] }
          mergeEntry a b = { writes: a.writes || b.writes, hints: Set.union a.hints b.hints }
          mergeInfo = Map.unionWith mergeEntry
          mergeRes a b = { info: mergeInfo a.info b.info, edges: a.edges <> b.edges }
          recOp nm writes mbHint =
            { info: Map.singleton nm { writes, hints: fromMaybe Set.empty (map Set.singleton mbHint) }, edges: [] }
          resolveST stAliases nm =
            if Set.member nm targetSet then Just nm else Map.lookup nm stAliases
          activeST stAliases = Set.union targetSet (Map.keys stAliases)
          checkExternalWorker stAliases fn argsArr = do
            calleeNm <- calleeNameOf fn
            guard (not (Map.member calleeNm groupMap))
            spec <- Map.lookup calleeNm existingSpecs
            guard (Array.length argsArr == spec.arity)
            let stMap = Map.fromFoldable (map (\sp -> Tuple sp.paramIdx sp) spec.stParams)
                actSet = activeST stAliases
                step mbAcc (Tuple i arg) = do
                  acc <- mbAcc
                  case Map.lookup i stMap of
                    Just sp -> do
                      aNm <- localVarName arg
                      origNm <- resolveST stAliases aNm
                      pure { info: mergeInfo acc.info (Map.singleton origNm { writes: not sp.readOnly, hints: Set.singleton sp.elemKind })
                           , seen: Array.snoc acc.seen { nm: origNm, ro: sp.readOnly } }
                    Nothing ->
                      if isClosedPureExprSet actSet arg then Just acc else Nothing
            res <- Array.foldl step (Just { info: Map.empty, seen: [] }) (Array.mapWithIndex Tuple argsArr)
            let noAlias = Array.all (\i -> case Array.index res.seen i of
                  Nothing -> true
                  Just a -> Array.all (\b -> a.nm /= b.nm || (a.ro && b.ro)) (Array.drop (i + 1) res.seen)
                ) (Array.range 0 (Array.length res.seen - 1))
            guard noAlias
            pure { info: res.info, edges: [] }
          checkGroupCall stAliases inTail fn argsArr = do
            calleeNm <- calleeNameOf fn
            sib <- Map.lookup calleeNm groupMap
            guard (Array.length argsArr == Array.length sib.params)
            let sibCands = fromMaybe [] (Map.lookup calleeNm candLists)
                sibMap = Map.fromFoldable (map (\c -> Tuple c.paramIdx c.name) sibCands)
                actSet = activeST stAliases
                isSelfTailSwap = inTail && calleeNm == it.name
                step mbAcc (Tuple i arg) = do
                  acc <- mbAcc
                  case Map.lookup i sibMap of
                    Just bNm -> do
                      aNm <- localVarName arg
                      origNm <- resolveST stAliases aNm
                      guard (not (Set.member origNm acc.used))
                      let fwd = { fromFn: it.name, fromVar: origNm, toFn: calleeNm, toVar: bNm }
                          extra = if isSelfTailSwap && origNm /= bNm
                                    then [ fwd, { fromFn: calleeNm, fromVar: bNm, toFn: it.name, toVar: origNm } ]
                                    else [ fwd ]
                      pure { used: Set.insert origNm acc.used, edges: acc.edges <> extra }
                    Nothing ->
                      if isClosedPureExprSet actSet arg then Just acc else Nothing
            res <- Array.foldl step (Just { used: Set.empty, edges: [] }) (Array.mapWithIndex Tuple argsArr)
            pure { info: Map.empty, edges: res.edges }
          peelBetaA curBound stAliases curFn argsArr =
            let actSet = activeST stAliases
                argsFree = Array.foldl (\s a -> Set.union s (freeVariables a)) Set.empty argsArr
                isBlocked nm = nm /= "_" && (Set.member nm argsFree || Set.member nm actSet)
                goP bnd f = case stripCodegenWrappers f of
                  NeutralExpr (Let mbId lvl v inner) ->
                    let lName = identOf mbId lvl
                    in if isBlocked lName then Nothing
                       else
                         let vTy = inferTypeExpr currentMod aritiesMap globalClassFields bnd v
                         in map (\r -> NeutralExpr (Let mbId lvl v r)) (goP (Map.insert lName vTy bnd) inner)
                  NeutralExpr (Abs params absBody) ->
                    let paramArr = NonEmptyArray.toArray params
                        pLen = Array.length paramArr
                        paramNames = map (\(Tuple mbId lvl) -> identOf mbId lvl) paramArr
                        nonWild = Array.filter (_ /= "_") paramNames
                    in if pLen > 0 && Array.length argsArr >= pLen
                          && Array.length (Array.nub nonWild) == Array.length nonWild
                          && not (Array.any isBlocked nonWild)
                       then
                         let fnTy = inferTypeExpr currentMod aritiesMap globalClassFields bnd f
                             paramTys = extractAllArgTypes fnTy
                             usedArgs = Array.take pLen argsArr
                             restArgs = Array.drop pLen argsArr
                             applied = case NonEmptyArray.fromArray restArgs of
                               Just nea -> NeutralExpr (App absBody nea)
                               Nothing -> absBody
                             boundBody = Array.foldr (\(Tuple idx (Tuple (Tuple mbId lvl) arg)) acc ->
                               let expTy = fromMaybe Any (Array.index paramTys idx)
                                   typedArg = case expTy of
                                     Any -> arg
                                     _ -> NeutralExpr (Typed expTy arg)
                               in case mbId of
                                    Just (Ident "_") -> NeutralExpr (Let (Just (Ident "__purust_beta_discard")) (Level (-1)) typedArg acc)
                                    _ -> NeutralExpr (Let mbId lvl typedArg acc)
                             ) applied (Array.mapWithIndex Tuple (Array.zip paramArr usedArgs))
                         in Just boundBody
                       else Nothing
                  _ -> Nothing
            in goP curBound curFn
          goA inTail curBound stAliases rawE =
            let actSet = activeST stAliases
            in case stripCodegenWrappers rawE of
            NeutralExpr (EffectDefer inner) -> goA inTail curBound stAliases inner
            NeutralExpr (EffectPure e) ->
              if isClosedPureExprSet actSet e then Just emptyRes else Nothing
            NeutralExpr (Fail _) -> Just emptyRes
            NeutralExpr (UncurriedApp fn args) ->
              case checkGroupCall stAliases inTail fn args of
                Just r -> Just r
                Nothing -> checkExternalWorker stAliases fn args
            NeutralExpr (App fn args) ->
              let argsArr = NonEmptyArray.toArray args
              in case checkGroupCall stAliases inTail fn argsArr of
                Just r -> Just r
                Nothing -> case checkExternalWorker stAliases fn argsArr of
                  Just r -> Just r
                  Nothing -> case tailRecEffectCall currentMod fn argsArr of
                    Just tr | isClosedPureExprSet actSet tr.seed ->
                      case extractTailRecCallback currentMod directEffFns aritiesMap globalClassFields curBound tr.callback of
                        Just cb
                          | not (Set.member cb.trParamName actSet)
                          , Array.all (\pl -> not (Set.member pl.name actSet) && isClosedPureExprSet actSet pl.val) cb.preludeLets ->
                              let cbBound = Map.insert cb.trParamName cb.paramTy cb.innerBound
                                  cbExp = expandSmallDirectEffCalls currentMod directEffFns cb.stepBody
                              in goA false cbBound stAliases cbExp
                        _ -> Nothing
                    _ -> case directCallName currentMod fn, argsArr of
                      Just "Data_Array_ST_poke", [ idxE, valE, arrE ]
                        | Just nm <- localVarName arrE, Just origNm <- resolveST stAliases nm
                        , isClosedPureExprSet actSet idxE && isClosedPureExprSet actSet valE ->
                            Just (recOp origNm true (hintFromTy (inferTypeExpr currentMod aritiesMap globalClassFields curBound valE)))
                      Just "Data_Array_ST_push", [ valE, arrE ]
                        | Just nm <- localVarName arrE, Just origNm <- resolveST stAliases nm
                        , isClosedPureExprSet actSet valE ->
                            Just (recOp origNm true (hintFromTy (inferTypeExpr currentMod aritiesMap globalClassFields curBound valE)))
                      Just "Data_Array_ST_length", [ arrE ]
                        | Just nm <- localVarName arrE, Just origNm <- resolveST stAliases nm ->
                            Just (recOp origNm false Nothing)
                      Just "Data_Array_ST_peek", [ idxE, arrE ]
                        | not inTail, Just nm <- localVarName arrE, Just origNm <- resolveST stAliases nm
                        , isClosedPureExprSet actSet idxE ->
                            Just (recOp origNm false Nothing)
                      Just "Data_Array_ST_pop", [ arrE ]
                        | not inTail, Just nm <- localVarName arrE, Just origNm <- resolveST stAliases nm ->
                            Just (recOp origNm true Nothing)
                      _, _ -> case peelBetaA curBound stAliases fn argsArr of
                        Just reduced -> goA inTail curBound stAliases reduced
                        Nothing -> Nothing
            NeutralExpr (UncurriedEffectApp fn args) ->
              case directCallName currentMod fn, args of
                Just "Data_Array_ST_pokeImpl", [ idxE, valE, arrE ]
                  | Just nm <- localVarName arrE, Just origNm <- resolveST stAliases nm
                  , isClosedPureExprSet actSet idxE && isClosedPureExprSet actSet valE ->
                      Just (recOp origNm true (hintFromTy (inferTypeExpr currentMod aritiesMap globalClassFields curBound valE)))
                Just "Data_Array_ST_pushImpl", [ valE, arrE ]
                  | Just nm <- localVarName arrE, Just origNm <- resolveST stAliases nm
                  , isClosedPureExprSet actSet valE ->
                      Just (recOp origNm true (hintFromTy (inferTypeExpr currentMod aritiesMap globalClassFields curBound valE)))
                Just "Data_Array_ST_lengthImpl", [ arrE ]
                  | Just nm <- localVarName arrE, Just origNm <- resolveST stAliases nm ->
                      Just (recOp origNm false Nothing)
                _, _ -> case extractPeekImplCall currentMod (NeutralExpr (UncurriedEffectApp fn args)) of
                  Just pc
                    | not inTail, hasMaybe
                    , Just nm <- localVarName pc.arr, Just origNm <- resolveST stAliases nm
                    , isClosedPureExprSet actSet pc.idx ->
                        Just (recOp origNm false Nothing)
                  _ -> case extractPopImplCall currentMod (NeutralExpr (UncurriedEffectApp fn args)) of
                    Just popc
                      | not inTail, hasMaybe
                      , Just nm <- localVarName popc.arr, Just origNm <- resolveST stAliases nm ->
                          Just (recOp origNm true Nothing)
                    _ -> Nothing
            NeutralExpr (EffectBind mbId lvl val cont) -> do
              let bName = identOf mbId lvl
                  realVal = stripEff val
                  nextAliases = Map.delete bName stAliases
              guard (not (Set.member bName targetSet))
              case extractPeekImplCall currentMod realVal of
                Just pc -> do
                  arrNm0 <- localVarName pc.arr
                  arrNm <- resolveST stAliases arrNm0
                  guard (isClosedPureExprSet actSet pc.idx)
                  let fv = "__purust_peek_" <> bName
                      declTy = fromMaybe Any (map stArrElemType (declaredHint innerBound arrNm))
                  case extractFusedPeekBranch bName fv cont of
                    Just br -> do
                      let justReturnsFv = case stripCodegenWrappers br.justArm of
                            NeutralExpr (EffectPure je) -> localVarName je == Just fv
                            _ -> false
                          nHint = if justReturnsFv then
                            case stripCodegenWrappers br.nothingArm of
                              NeutralExpr (EffectPure ne) -> hintFromTy (inferTypeExpr currentMod aritiesMap globalClassFields curBound ne)
                              _ -> Nothing
                          else Nothing
                          fvTy = case nHint of
                            Just h -> stArrElemType h
                            Nothing -> declTy
                      rJ <- goA inTail (Map.insert fv fvTy curBound) nextAliases br.justArm
                      rN <- goA inTail curBound nextAliases br.nothingArm
                      pure (mergeRes (recOp arrNm false nHint) (mergeRes rJ rN))
                    Nothing -> case extractFusedPeekLet bName fv cont of
                      Just pl
                        | not (Set.member pl.letName targetSet)
                        , not (isEffectNode pl.justVal) && not (isEffectNode pl.nothingVal)
                        , isClosedPureExprSet actSet pl.justVal && isClosedPureExprSet actSet pl.nothingVal -> do
                            let nTy = inferTypeExpr currentMod aritiesMap globalClassFields curBound pl.nothingVal
                                nHint = if localVarName pl.justVal == Just fv then hintFromTy nTy else Nothing
                                fvTy = case nHint of
                                  Just h -> stArrElemType h
                                  Nothing -> declTy
                                jTy = inferTypeExpr currentMod aritiesMap globalClassFields (Map.insert fv fvTy curBound) pl.justVal
                                letTy = if unwrapType jTy == unwrapType nTy then jTy
                                        else if unwrapType jTy == Any then nTy
                                        else if unwrapType nTy == Any then jTy
                                        else Any
                            rRest <- goA inTail (Map.insert pl.letName letTy curBound) (Map.delete pl.letName nextAliases) pl.rest
                            pure (mergeRes (recOp arrNm false nHint) rRest)
                      _ -> do
                        guard hasMaybe
                        let valTy = inferTypeExpr currentMod aritiesMap globalClassFields curBound val
                            boundTy = case unwrapType valTy of
                              ADT _ _ [t] -> t
                              _ -> Any
                            nextBound = if bName == "_" then curBound else Map.insert bName boundTy curBound
                        rCont <- goA inTail nextBound nextAliases cont
                        pure (mergeRes (recOp arrNm false Nothing) rCont)
                Nothing -> do
                  r1 <- goA false curBound stAliases realVal
                  let valTy = inferTypeExpr currentMod aritiesMap globalClassFields curBound val
                      boundTy = case unwrapType valTy of
                        ADT _ _ [t] -> t
                        _ -> Any
                      nextBound = if bName == "_" then curBound else Map.insert bName boundTy curBound
                  r2 <- goA inTail nextBound nextAliases cont
                  pure (mergeRes r1 r2)
            NeutralExpr (Branch pairs def) -> do
              guard (Array.all (\(Pair c _) -> isClosedPureExprSet actSet c) (NonEmptyArray.toArray pairs))
              rDef <- goA inTail curBound stAliases def
              Array.foldl (\mbAcc (Pair _ arm) -> do
                acc <- mbAcc
                rArm <- goA inTail curBound stAliases arm
                pure (mergeRes acc rArm)
              ) (Just rDef) (NonEmptyArray.toArray pairs)
            NeutralExpr (Let mbId lvl val b) ->
              let bName = identOf mbId lvl
                  isKnownEffCall e = case stripEff e of
                    NeutralExpr (App fn args) ->
                      let n = NonEmptyArray.length args
                      in case calleeNameOf fn of
                        Just nm ->
                          (case Map.lookup nm directEffFns of
                            Just ef -> Array.length ef.argTypes == n
                            Nothing -> false)
                            || (case Map.lookup nm existingSpecs of
                              Just sp -> sp.arity == n
                              Nothing -> false)
                            || (case Map.lookup nm groupMap of
                              Just sib -> Array.length sib.params == n
                              Nothing -> false)
                        Nothing -> false
                    NeutralExpr (UncurriedApp fn args) ->
                      let n = Array.length args
                      in case calleeNameOf fn of
                        Just nm ->
                          (case Map.lookup nm directEffFns of
                            Just ef -> Array.length ef.argTypes == n
                            Nothing -> false)
                            || (case Map.lookup nm existingSpecs of
                              Just sp -> sp.arity == n
                              Nothing -> false)
                            || (case Map.lookup nm groupMap of
                              Just sib -> Array.length sib.params == n
                              Nothing -> false)
                        Nothing -> false
                    _ -> false
                  inlinedDirect =
                    if isKnownEffCall val then
                      if localVarName b == Just bName then Just val
                      else case stripEff b of
                        NeutralExpr (EffectBind ebMbId ebLvl ebVal ebCont)
                          | localVarName (stripEff ebVal) == Just bName
                          , not (Set.member bName (freeVariables ebCont)) ->
                              Just (NeutralExpr (EffectBind ebMbId ebLvl val ebCont))
                        _ -> Nothing
                    else Nothing
              in case localVarName val >>= resolveST stAliases of
                Just origNm | bName /= "_" && not (Set.member bName targetSet) ->
                  let origTy = fromMaybe Any (Map.lookup origNm curBound)
                  in goA inTail (Map.insert bName origTy curBound) (Map.insert bName origNm stAliases) b
                _ -> case inlinedDirect of
                  Just inlined -> goA inTail curBound stAliases inlined
                  Nothing -> case inlineEffectLet currentMod bName val b of
                    Just inlined -> goA inTail curBound stAliases inlined
                    Nothing ->
                      if not (Set.member bName targetSet) && isClosedPureExprSet actSet val then
                        let vTy = inferTypeExpr currentMod aritiesMap globalClassFields curBound val
                        in goA inTail (Map.insert bName vTy curBound) (Map.delete bName stAliases) b
                      else Nothing
            _ -> Nothing
      in map (\r -> { name: it.name, innerBound, cList, info: r.info, edges: r.edges }) (goA true innerBound Map.empty it.body)

  in if Array.null nonEmptyItems || tooMany then Map.empty
     else case traverse checkItem nonEmptyItems of
       Nothing -> Map.empty
       Just checked ->
         let initState = Array.foldl (\acc ch ->
               Array.foldl (\m c ->
                 let base = fromMaybe { writes: false, hints: Set.empty } (Map.lookup c.name ch.info)
                     declH = declaredHint ch.innerBound c.name
                     hints' = case declH of
                       Just h -> Set.insert h base.hints
                       Nothing -> base.hints
                 in Map.insert (Tuple ch.name c.name) { writes: base.writes, hints: hints' } m
               ) acc ch.cList
             ) Map.empty checked
             allEdges = Array.concatMap _.edges checked
             propagateState depth st =
               if depth <= 0 then st
               else
                 let next = Array.foldl (\acc e ->
                       let kFrom = Tuple e.fromFn e.fromVar
                           kTo = Tuple e.toFn e.toVar
                           eFrom = fromMaybe { writes: false, hints: Set.empty } (Map.lookup kFrom acc)
                           eTo = fromMaybe { writes: false, hints: Set.empty } (Map.lookup kTo acc)
                           allH = Set.union eFrom.hints eTo.hints
                           eFrom' = { writes: eFrom.writes || eTo.writes, hints: allH }
                           eTo' = { writes: eTo.writes, hints: allH }
                       in Map.insert kTo eTo' (Map.insert kFrom eFrom' acc)
                     ) st allEdges
                 in if next == st then st else propagateState (depth - 1) next
             finalState = propagateState 10 initState
             resolveKind hints =
               if Set.member STArrBoxed hints then STArrBoxed
               else case Array.fromFoldable hints of
                 [ single ] -> single
                 _ -> STArrBoxed
         in Map.fromFoldable $ Array.mapMaybe (\ch ->
              case Map.lookup ch.name groupMap of
                Nothing -> Nothing
                Just it ->
                 let stParams = map (\c ->
                       let entry = fromMaybe { writes: true, hints: Set.empty } (Map.lookup (Tuple ch.name c.name) finalState)
                       in { paramIdx: c.paramIdx, elemKind: resolveKind entry.hints, readOnly: not entry.writes }
                     ) ch.cList
                     inferWorkerRetKind =
                         let stParamKindByName = Map.fromFoldable (Array.mapMaybe (\sp ->
                               map (\pNm -> Tuple pNm sp.elemKind) (Array.index it.params sp.paramIdx)
                             ) stParams)
                             isRecordScalarTy t = t == Int || t == Number || t == Boolean || t == Char
                             isScalarTy t = isRecordScalarTy t || t == Unit
                             isSelfCall e = case stripEff e of
                               NeutralExpr (App fn args) -> calleeNameOf fn == Just it.name && NonEmptyArray.length args == Array.length it.params
                               NeutralExpr (UncurriedApp fn args) -> calleeNameOf fn == Just it.name && Array.length args == Array.length it.params
                               _ -> false
                             leafKind curB e = case stripEff e of
                               NeutralExpr (EffectPure p) -> case stripCodegenWrappers p of
                                 NeutralExpr (Lit (LitRecord ps))
                                   | Array.length ps >= 2 && Array.length ps <= 4 ->
                                       let sorted = Array.sortBy (\(Prop k1 _) (Prop k2 _) -> compare k1 k2) ps
                                           fieldsMb = traverse (\(Prop k v) ->
                                             let vt = unwrapType (inferTypeExpr currentMod aritiesMap globalClassFields curB v)
                                             in if isRecordScalarTy vt then Just (Tuple k vt) else Nothing
                                           ) sorted
                                       in map STRetRecord fieldsMb
                                 _ ->
                                   let pt = unwrapType (inferTypeExpr currentMod aritiesMap globalClassFields curB p)
                                   in if isScalarTy pt then Just (STRetScalar pt) else Nothing
                               _ -> Nothing
                             collectLeaves selfRetMb curB e = case stripEff e of
                               NeutralExpr (EffectPure _) -> case leafKind curB e of
                                 Just k -> Just [ k ]
                                 Nothing -> Nothing
                               NeutralExpr (Branch pairs def) ->
                                 let arms = Array.filter (not <<< alwaysDiverges) (Array.snoc (map (\(Pair _ b) -> b) (NonEmptyArray.toArray pairs)) def)
                                 in map Array.concat (traverse (collectLeaves selfRetMb curB) arms)
                               NeutralExpr (Let mbId lvl val b) ->
                                 let bNm = identOf mbId lvl
                                     vTy = inferTypeExpr currentMod aritiesMap globalClassFields curB val
                                 in collectLeaves selfRetMb (Map.insert bNm vTy curB) b
                               NeutralExpr (EffectBind mbId lvl val cont) ->
                                 let bNm = identOf mbId lvl
                                     rVal = stripEff val
                                 in case extractPeekImplCall currentMod rVal of
                                   Just pk ->
                                     let fVar = "__purust_peek_" <> bNm
                                         fTy = case localVarName pk.arr >>= \nm -> Map.lookup nm stParamKindByName of
                                           Just ek -> stArrElemType ek
                                           Nothing -> Any
                                     in case extractFusedPeekBranch bNm fVar cont of
                                       Just br -> do
                                         jLs <- collectLeaves selfRetMb (Map.insert fVar fTy curB) br.justArm
                                         nLs <- collectLeaves selfRetMb curB br.nothingArm
                                         pure (jLs <> nLs)
                                       Nothing -> case extractFusedPeekLet bNm fVar cont of
                                         Just pl | not (isEffectNode pl.justVal) && not (isEffectNode pl.nothingVal) ->
                                           let jTy = inferTypeExpr currentMod aritiesMap globalClassFields (Map.insert fVar fTy curB) pl.justVal
                                               nTy = inferTypeExpr currentMod aritiesMap globalClassFields curB pl.nothingVal
                                               lTy = if codegenExprTypeWithValueEnums valueEnums currentMod true jTy == codegenExprTypeWithValueEnums valueEnums currentMod true nTy then jTy else Any
                                           in collectLeaves selfRetMb (Map.insert pl.letName lTy curB) pl.rest
                                         _ -> Nothing
                                   Nothing ->
                                     let ebTy =
                                           if isSelfCall rVal then case selfRetMb of
                                             Just (STRetScalar st) -> st
                                             _ -> Any
                                           else case unwrapType (inferTypeExpr currentMod aritiesMap globalClassFields curB val) of
                                             ADT _ _ [t] -> t
                                             _ -> Any
                                     in collectLeaves selfRetMb (Map.insert bNm ebTy curB) cont
                               other | isSelfCall other -> Just []
                               _ -> Nothing
                             unifyLeaves mbKs = case mbKs of
                               Just ks | Just firstK <- Array.head ks, Array.all (_ == firstK) ks -> Just firstK
                               _ -> Nothing
                             pass1 = unifyLeaves (collectLeaves Nothing ch.innerBound it.body)
                             seedScalar =
                               let findDirect curB e = case stripEff e of
                                     NeutralExpr (EffectPure _) -> leafKind curB e
                                     NeutralExpr (Branch pairs def) ->
                                       let arms = Array.filter (not <<< alwaysDiverges) (Array.snoc (map (\(Pair _ b) -> b) (NonEmptyArray.toArray pairs)) def)
                                       in Array.findMap (findDirect curB) arms
                                     NeutralExpr (Let mbId lvl val b) ->
                                       let bNm = identOf mbId lvl
                                       in findDirect (Map.insert bNm (inferTypeExpr currentMod aritiesMap globalClassFields curB val) curB) b
                                     NeutralExpr (EffectBind mbId lvl val cont) ->
                                       let bNm = identOf mbId lvl
                                           rVal = stripEff val
                                       in case extractPeekImplCall currentMod rVal of
                                         Just pk ->
                                           let fVar = "__purust_peek_" <> bNm
                                               fTy = case localVarName pk.arr >>= \nm -> Map.lookup nm stParamKindByName of
                                                 Just ek -> stArrElemType ek
                                                 Nothing -> Any
                                           in case extractFusedPeekBranch bNm fVar cont of
                                             Just br -> case findDirect (Map.insert fVar fTy curB) br.justArm of
                                               Just k -> Just k
                                               Nothing -> findDirect curB br.nothingArm
                                             Nothing -> case extractFusedPeekLet bNm fVar cont of
                                               Just pl ->
                                                 let jTy = inferTypeExpr currentMod aritiesMap globalClassFields (Map.insert fVar fTy curB) pl.justVal
                                                     nTy = inferTypeExpr currentMod aritiesMap globalClassFields curB pl.nothingVal
                                                     lTy = if codegenExprTypeWithValueEnums valueEnums currentMod true jTy == codegenExprTypeWithValueEnums valueEnums currentMod true nTy then jTy else Any
                                                 in findDirect (Map.insert pl.letName lTy curB) pl.rest
                                               Nothing -> Nothing
                                         Nothing -> findDirect (Map.insert bNm Any curB) cont
                                     _ -> Nothing
                               in case findDirect ch.innerBound it.body of
                                 Just k@(STRetScalar _) -> Just k
                                 _ -> Nothing
                             hasNonTailSelf =
                               let goNT inTail e = case stripEff e of
                                     NeutralExpr (EffectBind _ _ val cont) ->
                                       isSelfCall (stripEff val) || goNT false val || goNT inTail cont
                                     NeutralExpr (Branch pairs def) ->
                                       Array.any (\(Pair _ b) -> goNT inTail b) (NonEmptyArray.toArray pairs) || goNT inTail def
                                     NeutralExpr (Let _ _ _ b) -> goNT inTail b
                                     _ -> false
                               in goNT true it.body
                         in case pass1 of
                           Just rk | not hasNonTailSelf -> rk
                           _ -> case seedScalar of
                             Just sk -> case unifyLeaves (collectLeaves (Just sk) ch.innerBound it.body) of
                               Just rk | rk == sk -> rk
                               _ -> STRetBoxed
                             Nothing -> STRetBoxed
                 in Just (Tuple ch.name { workerName: it.workerName, arity: Array.length it.params, captures: it.captures, borrowedRefCaps: Set.empty, stParams, retKind: inferWorkerRetKind })
            ) checked

computeModuleSTWorkers
  :: ValueEnums
  -> String
  -> Map.Map String ExprType
  -> Map.Map String (Array (Tuple String ExprType))
  -> Map.Map String DirectEffFnInfo
  -> Array (BackendBindingGroup Ident NeutralExpr)
  -> Map.Map String STWorkerSpec
computeModuleSTWorkers valueEnums modNameStr globalAritiesMap globalClassFields directEffFns namedGroups =
  let
    effDecls = Array.concatMap (\g ->
      Array.mapMaybe (\(Tuple (Ident rawNm) expr) ->
        let rawIdent = sanitizeIdent rawNm
            identName = modNameStr <> "_" <> rawIdent
        in case Map.lookup identName directEffFns of
          Nothing -> Nothing
          Just effInfo ->
            let arity = Array.length effInfo.argTypes
                innerExpr = case expr of
                  NeutralExpr (Typed _ inner) -> inner
                  _ -> expr
            in case extractAbsParams arity innerExpr of
              Just (Tuple rawParams body) ->
                let deduped = map sanitizeIdent (dedupArgs rawParams)
                    expanded = expandSmallDirectEffCalls modNameStr directEffFns body
                in Just
                     { name: identName
                     , workerName: identName <> "__st"
                     , captures: []
                     , params: deduped
                     , argTypes: effInfo.argTypes
                     , outerBound: Map.empty
                     , body: expanded
                     }
              Nothing -> Nothing
      ) g.bindings
    ) namedGroups
    goPass depth acc =
      if depth <= 0 || Array.null effDecls then acc
      else
        let next = Array.foldl (\cur d ->
              if Map.member d.name cur then cur
              else Map.union (analyzeSTWorkerGroup valueEnums modNameStr globalAritiesMap globalClassFields directEffFns cur [ d ]) cur
            ) acc effDecls
        in if Map.size next == Map.size acc then acc else goPass (depth - 1) next
  in goPass 3 Map.empty

-- | Expand non-recursive local constructor-helper `Let` calls (matching
-- | `inlineLocalCtorHelperLet`) ahead of TCO loop analysis so loop-invariant
-- | record fields, scalarized record parameters, and `i32` loop variables see
-- | the flattened loop body.
expandLocalCtorHelpers
  :: String
  -> Map String { params :: Array String, argTypes :: Array ExprType, body :: NeutralExpr }
  -> Map String { params :: Array String, argTypes :: Array ExprType, props :: Map String NeutralExpr }
  -> NeutralExpr
  -> NeutralExpr
expandLocalCtorHelpers currentMod helpers recHelpers root = go 12 root
  where
  identOf mbId lvl = case mbId of
    Just (Ident n) -> sanitizeIdent n
    Nothing -> "lvl_" <> show (unwrap lvl)
  isTrivialArg e = case stripCodegenWrappers e of
    NeutralExpr (Local _ _) -> true
    NeutralExpr (Lit (LitInt _)) -> true
    NeutralExpr (Lit (LitNumber _)) -> true
    NeutralExpr (Lit (LitBoolean _)) -> true
    NeutralExpr (Lit (LitChar _)) -> true
    NeutralExpr (Lit (LitString _)) -> true
    _ -> false
  isCheapPureExpr e = case stripCodegenWrappers e of
    NeutralExpr (Local _ _) -> true
    NeutralExpr (Var _) -> true
    NeutralExpr (Lit (LitInt _)) -> true
    NeutralExpr (Lit (LitNumber _)) -> true
    NeutralExpr (Lit (LitBoolean _)) -> true
    NeutralExpr (Lit (LitChar _)) -> true
    NeutralExpr (Lit (LitString _)) -> true
    NeutralExpr (Accessor b (GetCtorField _ _ _ _ _ _)) -> isJust (localVarName b)
    _ -> false
  hasAbsLeaf depth e = case stripCodegenWrappers e of
    NeutralExpr (Abs _ _) -> true
    NeutralExpr (Branch bs def) | depth > 0 ->
      Array.any (\(Pair _ b) -> hasAbsLeaf (depth - 1) b) (NonEmptyArray.toArray bs) || hasAbsLeaf (depth - 1) def
    NeutralExpr (Let _ _ _ b) | depth > 0 -> hasAbsLeaf (depth - 1) b
    _ -> false
  containsBranch depth e = case stripCodegenWrappers e of
    NeutralExpr (Branch _ _) -> true
    NeutralExpr (Let _ _ _ b) | depth > 0 -> containsBranch (depth - 1) b
    _ -> false
  inlineSingleAppliedBranchLet nm val cont =
    let valFvs = freeVariables val
        needsTrivial = containsBranch 6 val
        combineList :: forall a. (a -> Maybe { count :: Int, expr :: a }) -> Array a -> Maybe { count :: Int, expr :: Array a }
        combineList f xs = Array.foldl (\mbAcc x -> do
            acc <- mbAcc
            r <- f x
            guard (acc.count + r.count <= 1)
            pure { count: acc.count + r.count, expr: Array.snoc acc.expr r.expr }
          ) (Just { count: 0, expr: [] }) xs
        rw e@(NeutralExpr syn) =
          if not (Set.member nm (freeVariables e)) then Just { count: 0, expr: e }
          else case syn of
            Typed ty inner -> map (\r -> r { expr = NeutralExpr (Typed ty r.expr) }) (rw inner)
            Syn.TypeApp inner t -> map (\r -> r { expr = NeutralExpr (Syn.TypeApp r.expr t) }) (rw inner)
            App head args
              | localVarName head == Just nm
              , argsArr <- NonEmptyArray.toArray args
              , not needsTrivial || Array.all isTrivialArg argsArr
              , not (Array.any (\a -> Set.member nm (freeVariables a)) argsArr) ->
                  Just { count: 1, expr: NeutralExpr (App val args) }
            App head args -> do
              rh <- rw head
              ra <- combineList rw (NonEmptyArray.toArray args)
              guard (rh.count + ra.count <= 1)
              ne <- NonEmptyArray.fromArray ra.expr
              pure { count: rh.count + ra.count, expr: NeutralExpr (App rh.expr ne) }
            UncurriedApp head args -> do
              rh <- rw head
              ra <- combineList rw args
              guard (rh.count + ra.count <= 1)
              pure { count: rh.count + ra.count, expr: NeutralExpr (UncurriedApp rh.expr ra.expr) }
            Accessor b acc -> map (\r -> r { expr = NeutralExpr (Accessor r.expr acc) }) (rw b)
            CtorSaturated q ct tn cn fs -> do
              rf <- combineList (\(Tuple k v) -> map (\r -> { count: r.count, expr: Tuple k r.expr }) (rw v)) fs
              pure { count: rf.count, expr: NeutralExpr (CtorSaturated q ct tn cn rf.expr) }
            PrimOp (Op1 op1 a) -> map (\r -> r { expr = NeutralExpr (PrimOp (Op1 op1 r.expr)) }) (rw a)
            PrimOp (Op2 op2 a b) -> do
              ra <- rw a
              rb <- rw b
              guard (ra.count + rb.count <= 1)
              pure { count: ra.count + rb.count, expr: NeutralExpr (PrimOp (Op2 op2 ra.expr rb.expr)) }
            Let lId lLvl lVal lBody -> do
              let lNm = identOf lId lLvl
              rv <- rw lVal
              if lNm == nm then pure { count: rv.count, expr: NeutralExpr (Let lId lLvl rv.expr lBody) }
              else if Set.member lNm valFvs && Set.member nm (freeVariables lBody) then Nothing
              else do
                rb <- rw lBody
                guard (rv.count + rb.count <= 1)
                pure { count: rv.count + rb.count, expr: NeutralExpr (Let lId lLvl rv.expr rb.expr) }
            Branch bs def -> do
              rp <- combineList (\(Pair c b) -> do
                rc <- rw c
                rb <- rw b
                guard (rc.count + rb.count <= 1)
                pure { count: rc.count + rb.count, expr: Pair rc.expr rb.expr }
              ) (NonEmptyArray.toArray bs)
              rd <- rw def
              guard (rp.count + rd.count <= 1)
              ne <- NonEmptyArray.fromArray rp.expr
              pure { count: rp.count + rd.count, expr: NeutralExpr (Branch ne rd.expr) }
            _ -> Nothing
    in if nm == "_" || not (hasAbsLeaf 6 val) || Set.member nm valFvs then Nothing
       else case rw cont of
         Just { count: 1, expr: rewritten } -> Just rewritten
         _ -> Nothing
  flattenApp e = case stripCodegenWrappers e of
    NeutralExpr (App fn args) ->
      let inner = flattenApp fn
      in { fn: inner.fn, args: inner.args <> NonEmptyArray.toArray args }
    _ -> { fn: e, args: [] }
  isTupleFieldAccess target idx e = case stripCodegenWrappers e of
    NeutralExpr (Accessor base (GetCtorField (Qualified mbMod _) _ _ (Ident cn) _ fIdx))
      | fIdx == idx
      , sanitizeIdent cn == "Tuple"
      , localVarName base == Just target ->
          case mbMod of
            Just (ModuleName "Data.Tuple") -> true
            Nothing -> currentMod == "Data_Tuple"
            _ -> false
    _ -> false
  inlineSingleTuplePartialLet nm val cont =
    let peelLets acc cur = case stripCodegenWrappers cur of
          NeutralExpr (Let lId lLvl lVal lBody) -> peelLets (Array.snoc acc { mbId: lId, lvl: lLvl, val: lVal }) lBody
          NeutralExpr (CtorSaturated (Qualified mbMod _) _ _ (Ident cn) [ Tuple _ e0, Tuple _ e1 ])
            | sanitizeIdent cn == "Tuple"
            , (case mbMod of
                 Just (ModuleName "Data.Tuple") -> true
                 Nothing -> currentMod == "Data_Tuple"
                 _ -> false) ->
                Just { lets: acc, e0, e1 }
          _ -> Nothing
    in if nm == "_" then Nothing
       else case peelLets [] val of
         Nothing -> Nothing
         Just { lets, e0, e1 } ->
           let flat0 = flattenApp e0
               e0Valid = not (Array.null flat0.args)
                 && isJust (directCallName currentMod flat0.fn)
                 && Array.all isCheapPureExpr flat0.args
               e1Valid = isCheapPureExpr e1
           in if not (e0Valid && e1Valid) then Nothing
              else
                let avoid = Set.insert nm (Set.union (freeVariables cont) (boundNames cont))
                    -- Rename any lifted inner Let binder colliding with `nm` or `cont` variables.
                    renamed = Array.foldl (\st l ->
                      let origNm = identOf l.mbId l.lvl
                          newVal = Array.foldl (\e (Tuple o n) -> substLocalVar o n e) l.val st.substs
                      in if Set.member origNm st.avoid then
                           let freshNm = "__stf_" <> origNm <> "_" <> show st.idx
                               freshId = Just (Ident freshNm)
                               freshLvl = Level (-980 - st.idx)
                               freshExpr = NeutralExpr (Local freshId freshLvl)
                           in { idx: st.idx + 1
                              , avoid: Set.insert freshNm st.avoid
                              , lets: Array.snoc st.lets { mbId: freshId, lvl: freshLvl, val: newVal }
                              , substs: Array.snoc st.substs (Tuple origNm freshExpr)
                              }
                         else
                           { idx: st.idx + 1
                           , avoid: Set.insert origNm st.avoid
                           , lets: Array.snoc st.lets { mbId: l.mbId, lvl: l.lvl, val: newVal }
                           , substs: st.substs
                           }
                    ) { idx: 0, avoid, lets: [], substs: [] } lets
                    applySubsts e = Array.foldl (\cur (Tuple o n) -> substLocalVar o n cur) e renamed.substs
                    pFn' = applySubsts flat0.fn
                    pArgs' = map applySubsts flat0.args
                    e1' = applySubsts e1
                    replFvs = Set.union (freeVariables pFn') (Set.union (Array.foldl (\s a -> Set.union s (freeVariables a)) Set.empty pArgs') (freeVariables e1'))
                    combineList :: forall a. (a -> Maybe { calls :: Int, expr :: a }) -> Array a -> Maybe { calls :: Int, expr :: Array a }
                    combineList f xs = Array.foldl (\mbAcc x -> do
                        acc <- mbAcc
                        r <- f x
                        guard (acc.calls + r.calls <= 1)
                        pure { calls: acc.calls + r.calls, expr: Array.snoc acc.expr r.expr }
                      ) (Just { calls: 0, expr: [] }) xs
                    rw e@(NeutralExpr syn) =
                      if not (Set.member nm (freeVariables e)) then Just { calls: 0, expr: e }
                      else if isTupleFieldAccess nm 1 e then Just { calls: 0, expr: e1' }
                      else case syn of
                        Typed ty inner -> map (\r -> r { expr = NeutralExpr (Typed ty r.expr) }) (rw inner)
                        Syn.TypeApp inner t -> map (\r -> r { expr = NeutralExpr (Syn.TypeApp r.expr t) }) (rw inner)
                        App head args
                          | isTupleFieldAccess nm 0 head -> do
                              ra <- combineList rw (NonEmptyArray.toArray args)
                              guard (ra.calls == 0)
                              allNe <- NonEmptyArray.fromArray (pArgs' <> ra.expr)
                              pure { calls: 1, expr: NeutralExpr (App pFn' allNe) }
                        App head args -> do
                          rh <- rw head
                          ra <- combineList rw (NonEmptyArray.toArray args)
                          guard (rh.calls + ra.calls <= 1)
                          ne <- NonEmptyArray.fromArray ra.expr
                          pure { calls: rh.calls + ra.calls, expr: NeutralExpr (App rh.expr ne) }
                        UncurriedApp head args -> do
                          rh <- rw head
                          ra <- combineList rw args
                          guard (rh.calls + ra.calls <= 1)
                          pure { calls: rh.calls + ra.calls, expr: NeutralExpr (UncurriedApp rh.expr ra.expr) }
                        Accessor b acc -> map (\r -> r { expr = NeutralExpr (Accessor r.expr acc) }) (rw b)
                        CtorSaturated q ct tn cn fs -> do
                          rf <- combineList (\(Tuple k v) -> map (\r -> { calls: r.calls, expr: Tuple k r.expr }) (rw v)) fs
                          pure { calls: rf.calls, expr: NeutralExpr (CtorSaturated q ct tn cn rf.expr) }
                        PrimOp (Op1 op1 a) -> map (\r -> r { expr = NeutralExpr (PrimOp (Op1 op1 r.expr)) }) (rw a)
                        PrimOp (Op2 op2 a b) -> do
                          ra <- rw a
                          rb <- rw b
                          guard (ra.calls + rb.calls <= 1)
                          pure { calls: ra.calls + rb.calls, expr: NeutralExpr (PrimOp (Op2 op2 ra.expr rb.expr)) }
                        Let lId lLvl lVal lBody -> do
                          let lNm = identOf lId lLvl
                          rv <- rw lVal
                          if lNm == nm then pure { calls: rv.calls, expr: NeutralExpr (Let lId lLvl rv.expr lBody) }
                          else if Set.member lNm replFvs && Set.member nm (freeVariables lBody) then Nothing
                          else do
                            rb <- rw lBody
                            guard (rv.calls + rb.calls <= 1)
                            pure { calls: rv.calls + rb.calls, expr: NeutralExpr (Let lId lLvl rv.expr rb.expr) }
                        Branch bs def -> do
                          rp <- combineList (\(Pair c b) -> do
                            rc <- rw c
                            rb <- rw b
                            guard (rc.calls + rb.calls <= 1)
                            pure { calls: rc.calls + rb.calls, expr: Pair rc.expr rb.expr }
                          ) (NonEmptyArray.toArray bs)
                          rd <- rw def
                          guard (rp.calls + rd.calls <= 1)
                          ne <- NonEmptyArray.fromArray rp.expr
                          pure { calls: rp.calls + rd.calls, expr: NeutralExpr (Branch ne rd.expr) }
                        _ -> Nothing
                in if Set.member nm replFvs then Nothing
                   else case rw cont of
                     Just { calls: 1, expr: rwCont } ->
                       Just (Array.foldr (\l acc -> NeutralExpr (Let l.mbId l.lvl l.val acc)) rwCont renamed.lets)
                     _ -> Nothing
  go fuel e@(NeutralExpr syn) =
    if fuel <= 0 then e
    else case syn of
      Typed ty inner | unwrapType ty == Any && not (Map.isEmpty recHelpers) ->
        case stripCodegenWrappers inner of
          NeutralExpr (Accessor base (GetProp k)) ->
            case inlineLocalRecordHelperProp currentMod recHelpers base k of
              Just inlined -> go (fuel - 1) inlined
              Nothing -> NeutralExpr (Typed ty (go fuel inner))
          _ -> NeutralExpr (Typed ty (go fuel inner))
      Accessor base (GetProp k) | not (Map.isEmpty recHelpers) ->
        case inlineLocalRecordHelperProp currentMod recHelpers base k of
          Just inlined -> go (fuel - 1) inlined
          Nothing -> NeutralExpr (Accessor (go fuel base) (GetProp k))
      Let mbId lvl val cont ->
        let nm = identOf mbId lvl
            peelAnyTyped x = case x of
              NeutralExpr (Typed ty inner) | unwrapType ty == Any -> peelAnyTyped inner
              NeutralExpr (Syn.TypeApp inner _) -> peelAnyTyped inner
              _ -> x
            trivialAliasSrc = case peelAnyTyped val of
              NeutralExpr (Local sId sLvl) -> Just (Tuple sId sLvl)
              _ -> Nothing
        in case inlineVirtualRecordLet currentMod nm val cont of
          Just fused -> go (fuel - 1) fused
          Nothing -> case inlineEffectLet currentMod nm val cont of
            Just effInlined -> go (fuel - 1) effInlined
            Nothing -> case if Map.isEmpty helpers then Nothing else inlineLocalCtorHelperLet currentMod helpers nm mbId lvl val cont of
              Just inlined -> go (fuel - 1) inlined
              Nothing -> case inlineSingleAppliedBranchLet nm val cont of
                Just pushedLet -> go (fuel - 1) pushedLet
                Nothing -> case inlineSingleTuplePartialLet nm val cont of
                  Just fusedTup -> go (fuel - 1) fusedTup
                  Nothing -> case trivialAliasSrc of
                    Just (Tuple sId sLvl)
                      | srcNm <- identOf sId sLvl
                      , nm /= "_" && srcNm /= nm && not (Set.member srcNm (boundNames cont)) ->
                          go (fuel - 1) (substLocalVar nm (NeutralExpr (Local sId sLvl)) cont)
                    _ -> NeutralExpr (Let mbId lvl (go fuel val) (go fuel cont))
      App fn args ->
        let argsArr = NonEmptyArray.toArray args
            allTrivial = Array.all isTrivialArg argsArr
            argsFvs = Array.foldl (\s a -> Set.union s (freeVariables a)) Set.empty argsArr
        in case stripCodegenWrappers fn of
          NeutralExpr (Abs ps body)
            | NonEmptyArray.length ps == Array.length argsArr ->
                let psArr = NonEmptyArray.toArray ps
                    -- Safe sequential Let beta-reduction when no parameter captures a later argument's free variable.
                    safeOrder = Array.all (\(Tuple idx (Tuple mbId lvl)) ->
                      let nm = identOf mbId lvl
                      in nm == "_" || Array.all (\laterA -> not (Set.member nm (freeVariables laterA))) (Array.drop (idx + 1) argsArr)
                    ) (Array.mapWithIndex Tuple psArr)
                in if safeOrder then
                     let reduced = Array.foldr (\(Tuple (Tuple mbId lvl) arg) acc ->
                           NeutralExpr (Let mbId lvl arg acc)
                         ) body (Array.zip psArr argsArr)
                     in go (fuel - 1) reduced
                   else NeutralExpr (App (go fuel fn) (map (go fuel) args))
          NeutralExpr (Branch bs def) | allTrivial ->
            let applyArm b = case stripCodegenWrappers b of
                  NeutralExpr (Fail _) -> b
                  _ -> NeutralExpr (App b args)
                pushed = NeutralExpr (Branch (map (\(Pair c b) -> Pair c (applyArm b)) bs) (applyArm def))
            in go (fuel - 1) pushed
          NeutralExpr (Let mbId lvl v b) | allTrivial && not (Set.member (identOf mbId lvl) argsFvs) ->
            go (fuel - 1) (NeutralExpr (Let mbId lvl v (NeutralExpr (App b args))))
          _ -> NeutralExpr (App (go fuel fn) (map (go fuel) args))
      Typed ty inner -> NeutralExpr (Typed ty (go fuel inner))
      Syn.TypeApp inner t -> NeutralExpr (Syn.TypeApp (go fuel inner) t)
      EffectDefer inner -> NeutralExpr (EffectDefer (go fuel inner))
      EffectBind mbId lvl val cont -> NeutralExpr (EffectBind mbId lvl (go fuel val) (go fuel cont))
      Branch bs def -> NeutralExpr (Branch (map (\(Pair c b) -> Pair c (go fuel b)) bs) (go fuel def))
      _ -> e

-- | Detect a loop-invariant `Array` parameter of a top-level TCO loop whose
-- | only uses inside the loop are `OptArrayIndex` (`Data.Array.index`), so
-- | `int_array_slice_now()` can be hoisted once outside the loop.
analyzeInvariantIntArrayParam
  :: String
  -> String
  -> Array (Tuple String ExprType)
  -> NeutralExpr
  -> Maybe { param :: String, sliceVar :: String }
analyzeInvariantIntArrayParam currentMod fnName paramPairs body =
  let
    identOf mbId lvl = case mbId of
      Just (Ident n) -> sanitizeIdent n
      Nothing -> "lvl_" <> show (unwrap lvl)
    tryParam (Tuple pIdx (Tuple pNm pTy)) =
      let p = sanitizeIdent pNm
          isArrLike = case unwrapType pTy of
            Any -> true
            Array Int -> true
            _ -> false
      in if p == "_" || not isArrLike || Set.member p (boundNames body) || not (paramIsInvariantWithAliases currentMod fnName pIdx p body) then Nothing
         else
           let checkOnlyOptIdx e@(NeutralExpr syn) = case matchFusedOptCall currentMod e of
                 Just (OptArrayIndex arrE idxE) | localVarName arrE == Just p ->
                   if not (Set.member p (freeVariables idxE)) then Just true else Nothing
                 _ -> case syn of
                   Typed _ inner -> checkOnlyOptIdx inner
                   Syn.TypeApp inner _ -> checkOnlyOptIdx inner
                   Local mbId lvl -> if identOf mbId lvl == p then Nothing else Just false
                   App fn args | directCallName currentMod fn == Just fnName ->
                     let argsArr = NonEmptyArray.toArray args
                     in Array.foldl (\mbAcc (Tuple i a) -> do
                          acc <- mbAcc
                          if i == pIdx && localVarName a == Just p then pure acc
                          else do
                            r <- checkOnlyOptIdx a
                            pure (acc || r)
                        ) (Just false) (Array.mapWithIndex Tuple argsArr)
                   _ ->
                     Array.foldl (\mbAcc ch -> do
                       acc <- mbAcc
                       r <- checkOnlyOptIdx ch
                       pure (acc || r)
                     ) (Just false) (exprChildren e)
               sliceVar = "__purust_inv_ia_" <> p
           in case checkOnlyOptIdx body of
             Just true | not (Set.member sliceVar (boundNames body)) -> Just { param: p, sliceVar }
             _ -> Nothing
  in Array.findMap tryParam (Array.mapWithIndex Tuple paramPairs)
