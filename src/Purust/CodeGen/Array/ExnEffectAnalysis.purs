-- | Fast-exception reachability, effect-block execution predicates, and effect-let inlining.
module Purust.CodeGen.Array.ExnEffectAnalysis
  ( maySetFastExnWith
  , maySetFastExn
  , mayThrowInTryWith
  , pureExprMayThrowWith
  , inlineEffectLetWith
  , inlineEffectLet
  , inlineSingleCurriedEffectLet
  , isGuaranteedEffectBody
  , executesInEffectBlockWith
  , executesInEffectBlock
  , isEffectArrayIntrinsic
  ) where

import Prelude
import Control.Alternative (guard)
import PureScript.Backend.Optimizer.Syntax (BackendEffect(..), BackendOperator(..), BackendSyntax(..), Level(..), Pair(..))
import PureScript.Backend.Optimizer.Syntax as Syn
import PureScript.Backend.Optimizer.Semantics (NeutralExpr(..))
import PureScript.Backend.Optimizer.CoreFn (ExprType(..), Ident(..), Literal(..), Prop(..))
import Data.String.CodeUnits as SCU
import Data.Array as Array
import Data.Array.NonEmpty as NonEmptyArray
import Data.Newtype (unwrap)
import Data.Tuple (Tuple(..))
import Data.Set as Set
import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (Maybe(..), isJust)
import Purust.CodeGen.Types (ArrayIntrinsic(..), ArrayMonadKind(..), ReuseContext)
import Purust.CodeGen.TypeRepr (arrayIntrinsicCall, directCallName, freeVariables, isEffectNode, localVarName, sanitizeIdent, stripCodegenWrappers)
import Purust.Opt.STArrayOpt (peelImmediateAbs)
import Purust.CodeGen.Ir.Analysis (directNowEffectCall, matchInlineEffectLetRec, stripEffectWrappers, tailRecEffectCall)
import Purust.CodeGen.Ir.Simplify (inlineEffectLoopCall, inlineRefModifyCall)

maySetFastExnWith :: ReuseContext -> String -> NeutralExpr -> Boolean
maySetFastExnWith reuseContext currentMod expr = case stripCodegenWrappers expr of
  NeutralExpr (EffectPure _) -> false
  NeutralExpr (PrimEffect _) -> false
  NeutralExpr (Fail _) -> false
  NeutralExpr (EffectDefer inner) -> maySetFastExnWith reuseContext currentMod inner
  NeutralExpr (UncurriedEffectAbs [] inner) -> maySetFastExnWith reuseContext currentMod inner
  NeutralExpr (EffectBind _ _ v b) -> maySetFastExnWith reuseContext currentMod v || maySetFastExnWith reuseContext currentMod b
  NeutralExpr (Let mbId lvl v b) ->
    let nm = case mbId of
          Just (Ident n) -> sanitizeIdent n
          Nothing -> "lvl_" <> show (unwrap lvl)
    in case inlineEffectLetWith reuseContext currentMod nm v b of
      Just inlined -> maySetFastExnWith reuseContext currentMod inlined
      Nothing -> maySetFastExnWith reuseContext currentMod b
  NeutralExpr (LetRec _ binds b) ->
    case matchInlineEffectLetRec currentMod Any (NonEmptyArray.toArray binds) b of
      Just info ->
        let checkNoSelf e = case stripCodegenWrappers e of
              NeutralExpr (EffectDefer inner) -> checkNoSelf inner
              NeutralExpr (EffectPure _) -> false
              NeutralExpr (PrimEffect _) -> false
              NeutralExpr (Fail _) -> false
              NeutralExpr (EffectBind _ _ v cont) -> checkNoSelf v || checkNoSelf cont
              NeutralExpr (Let _ _ _ cont) -> checkNoSelf cont
              NeutralExpr (Branch bs fb) -> Array.any (\(Pair _ arm) -> checkNoSelf arm) (NonEmptyArray.toArray bs) || checkNoSelf fb
              NeutralExpr (App fn args)
                | localVarName fn == Just info.name && NonEmptyArray.length args == Array.length info.params -> false
              NeutralExpr (UncurriedApp fn args)
                | localVarName fn == Just info.name && Array.length args == Array.length info.params -> false
              _ -> maySetFastExnWith reuseContext currentMod e
        in checkNoSelf info.rhsBody || checkNoSelf b
      Nothing -> maySetFastExnWith reuseContext currentMod b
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
      Nothing -> case peelImmediateAbs (NonEmptyArray.length args) fn of
        Just absBody -> maySetFastExnWith reuseContext currentMod absBody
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
  NeutralExpr (Local _ _) -> case localVarName expr >>= \nm -> Map.lookup nm reuseContext.deferredDirectEffVars of
    Just d -> not d.isST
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
  NeutralExpr (Fail _) -> false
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
  maySetFastExnWith reuseContext currentMod expr || pureExprMayThrowWith currentMod expr

pureExprMayThrowWith :: String -> NeutralExpr -> Boolean
pureExprMayThrowWith currentMod = pureExprMayThrow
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
    UncurriedApp fn args -> case directCallName currentMod fn of
      Just name
        | isFirstOrderNonThrowing name ->
            Array.any pureExprMayThrow args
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
    name == "Data_Unit_unit"
      || name == "Data_Maybe_Just"
      || name == "Data_Maybe_Nothing"
      || name == "Data_Either_Left"
      || name == "Data_Either_Right"
      || name == "Data_Tuple_Tuple"
      || name == "Data_Array_length"
      || name == "Data_Array_null"
      || name == "Data_Array_index"
      || name == "Data_Array_indexImpl"
      || name == "Data_String_CodeUnits_length"
      || name == "Data_String_CodeUnits_null"
      || name == "Data_String_CodeUnits_charAt"
      || name == "Data_String_CodeUnits__charAt"
      || name == "Data_String_CodeUnits_indexOf"
      || name == "Data_String_CodeUnits__indexOf"
      || name == "Data_String_CodeUnits_indexOf_prime"
      || name == "Data_String_CodeUnits__indexOfStartingAt"
      || name == "Data_String_CodeUnits_lastIndexOf"
      || name == "Data_String_CodeUnits__lastIndexOf"
      || name == "Data_String_CodeUnits_lastIndexOf_prime"
      || name == "Data_String_CodeUnits__lastIndexOfStartingAt"
      || name == "Data_Number_isFinite"
      || name == "Data_Number_fromStringImpl"
      || name == "Data_Int_fromString"
      || name == "Data_Int_fromStringAsImpl"
      || name == "Foreign_Object_lookup"
      || name == "Foreign_Object__lookup"
      || name == "Data_Maybe_isJust"
      || name == "Data_Maybe_isNothing"
      || name == "Data_Tuple_fst"
      || name == "Data_Tuple_snd"
      || name == "Data_Int_Bits_and"
      || name == "Data_Int_Bits_or"
      || name == "Data_Int_Bits_xor"
      || name == "Data_Int_Bits_shl"
      || name == "Data_Int_Bits_shr"
      || name == "Data_Int_Bits_zshr"
      || name == "Data_Int_Bits_complement"
      || name == "Effect_Ref_new"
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
        _ ->
          let effArs = Map.union
                (map (Array.length <<< _.argTypes) reuseContext.directEffFns)
                (Map.mapMaybe (\info -> if info.isEffect then Just (Array.length info.paramTypes) else Nothing) reuseContext.localDirectFns)
          in sinkSingleEffectLet currentMod effArs letName letVal letBody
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
        _ -> sinkSingleEffectLet currentMod Map.empty letName letVal letBody
  | otherwise = inlineSingleCurriedEffectLet currentMod letName letVal letBody

-- | Sink a pure non-throwing `Effect` thunk `let act = e in body` into its
-- | single direct effect-execution site inside `body` (e.g. a `when`/`unless`
-- | branch arm) without duplicating code or crossing variable shadowing.
sinkSingleEffectLet :: String -> Map String Int -> String -> NeutralExpr -> NeutralExpr -> Maybe NeutralExpr
sinkSingleEffectLet currentMod effArities letName letVal letBody =
  let thunkBuildMayThrow = goThunk letVal
      isKnownEffCall fn argsLen =
        (case directCallName currentMod fn >>= \nm -> Map.lookup nm effArities of
          Just ar -> ar == argsLen
          Nothing -> false)
        || (case localVarName fn >>= \nm -> Map.lookup nm effArities of
          Just ar -> ar == argsLen
          Nothing -> false)
      goThunk e@(NeutralExpr syn) = case syn of
        Typed _ inner -> goThunk inner
        Syn.TypeApp inner _ -> goThunk inner
        Local _ _ -> false
        Lit (LitArray xs) -> Array.any goThunk xs
        Lit (LitRecord ps) -> Array.any (\(Prop _ v) -> goThunk v) ps
        Lit _ -> false
        Abs _ _ -> false
        UncurriedAbs _ _ -> false
        UncurriedEffectAbs _ _ -> false
        CtorDef _ _ _ _ -> false
        PrimUndefined -> false
        -- Deferred effect nodes allocate a closure without executing their body.
        EffectDefer _ -> false
        EffectBind _ _ _ _ -> false
        PrimEffect _ -> false
        UncurriedEffectApp _ _ -> false
        EffectPure inner -> goThunk inner
        PrimOp (Op1 _ a) -> goThunk a
        PrimOp (Op2 _ a b) -> goThunk a || goThunk b
        Accessor base _ -> goThunk base
        Update base props ->
          goThunk base || Array.any (\(Prop _ v) -> goThunk v) props
        CtorSaturated _ _ _ _ fields ->
          Array.any (\(Tuple _ v) -> goThunk v) fields
        Let _ _ v b -> goThunk v || goThunk b
        LetRec _ bs b ->
          Array.any (\(Tuple _ v) -> goThunk v) (NonEmptyArray.toArray bs) || goThunk b
        Branch branches def ->
          let bsArr = NonEmptyArray.toArray branches
              defMayThrow = case stripCodegenWrappers def of
                NeutralExpr (Fail _) | Array.length bsArr >= 2 -> false
                _ -> goThunk def
          in Array.any (\(Pair cond arm) -> goThunk cond || goThunk arm) bsArr || defMayThrow
        App fn args ->
          let argsArr = NonEmptyArray.toArray args
              nArgs = Array.length argsArr
          in if isKnownEffCall fn nArgs
                || isJust (inlineEffectLoopCall currentMod fn argsArr)
                || isJust (inlineRefModifyCall currentMod fn argsArr)
                || isJust (tailRecEffectCall currentMod fn argsArr)
                || isJust (directNowEffectCall Map.empty currentMod fn argsArr)
                || isEffectArrayIntrinsic currentMod fn argsArr
               then Array.any goThunk argsArr
               else pureExprMayThrowWith currentMod e
        UncurriedApp fn args ->
          if isKnownEffCall fn (Array.length args)
            then Array.any goThunk args
            else pureExprMayThrowWith currentMod e
        _ -> pureExprMayThrowWith currentMod e
  in if thunkBuildMayThrow || not (Set.member letName (freeVariables letBody)) then Nothing
  else case subst letBody of
    Just { count: 1, expr: rewritten } -> Just rewritten
    _ -> Nothing
  where
  valFvs = Set.delete letName (freeVariables letVal)
  nameOf mbId lvl = case mbId of
    Just (Ident n) -> sanitizeIdent n
    Nothing -> "lvl_" <> show (unwrap lvl)
  combineArr f xs = Array.foldl (\mbAcc x -> do
    acc <- mbAcc
    r <- f x
    guard (acc.count + r.count <= 1)
    pure { count: acc.count + r.count, expr: Array.snoc acc.expr r.expr }
  ) (Just { count: 0, expr: [] }) xs
  subst e@(NeutralExpr syn) =
    if not (Set.member letName (freeVariables e)) then Just { count: 0, expr: e }
    else if localVarName e == Just letName then Just { count: 1, expr: letVal }
    else case syn of
      Typed ty inner -> map (\r -> { count: r.count, expr: NeutralExpr (Typed ty r.expr) }) (subst inner)
      Syn.TypeApp inner t -> map (\r -> { count: r.count, expr: NeutralExpr (Syn.TypeApp r.expr t) }) (subst inner)
      EffectDefer inner -> map (\r -> { count: r.count, expr: NeutralExpr (EffectDefer r.expr) }) (subst inner)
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
      LetRec l bs b -> do
        let bsArr = NonEmptyArray.toArray bs
            bNames = Set.fromFoldable (map (\(Tuple (Ident n) _) -> sanitizeIdent n) bsArr)
        guard (not (Array.any (\(Tuple _ v) -> Set.member letName (freeVariables v)) bsArr))
        if Set.member letName bNames then pure { count: 0, expr: e }
        else do
          guard (Set.isEmpty (Set.intersection bNames valFvs))
          rb <- subst b
          pure { count: rb.count, expr: NeutralExpr (LetRec l bs rb.expr) }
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

isGuaranteedEffectBody :: String -> Map String Int -> NeutralExpr -> Boolean
isGuaranteedEffectBody currentMod initEffArities = go initEffArities
  where
  nameOf mbId lvl = case mbId of
    Just (Ident n) -> sanitizeIdent n
    Nothing -> "lvl_" <> show (unwrap lvl)
  peelAbs e = goAbs 0 e
    where
    goAbs n cur = case stripCodegenWrappers cur of
      NeutralExpr (Abs ps b) -> goAbs (n + NonEmptyArray.length ps) b
      NeutralExpr (UncurriedAbs ps b) | n == 0 && Array.length ps > 0 -> { arity: Array.length ps, body: b }
      other -> { arity: n, body: other }
  inlineLetWith arities letName letVal letBody
    | go arities letVal =
        if localVarName letBody == Just letName then Just letVal
        else case stripEffectWrappers letBody of
          NeutralExpr (EffectBind ebMbId ebLvl ebVal ebCont)
            | localVarName (stripEffectWrappers ebVal) == Just letName
            , not (Set.member letName (freeVariables ebCont)) ->
                Just (NeutralExpr (EffectBind ebMbId ebLvl letVal ebCont))
          _ -> sinkSingleEffectLet currentMod arities letName letVal letBody
    | otherwise = inlineSingleCurriedEffectLet currentMod letName letVal letBody
  refineLetRec depth baseArities cands =
    if depth > 4 || Array.null cands then baseArities
    else
      let arMap = Map.union (Map.fromFoldable (map (\c -> Tuple c.name c.arity) cands)) baseArities
          kept = Array.filter (\c -> go arMap c.body) cands
      in if Array.length kept == Array.length cands then arMap
         else refineLetRec (depth + 1) baseArities kept
  go effArities (NeutralExpr syn) = case syn of
    EffectBind _ _ _ _ -> true
    EffectPure _ -> true
    PrimEffect _ -> true
    UncurriedEffectApp _ _ -> true
    Typed _ inner -> go effArities inner
    Syn.TypeApp inner _ -> go effArities inner
    EffectDefer inner -> go effArities inner
    Let mbId lvl v b ->
      let nm = nameOf mbId lvl
      in case inlineLetWith effArities nm v b of
        Just inlined -> go effArities inlined
        Nothing ->
          let inner = peelAbs v
              shadowed = Map.delete nm effArities
          in if inner.arity >= 1 && inner.arity <= 12 && go shadowed inner.body then
               go (Map.insert nm inner.arity effArities) b
             else go shadowed b
    LetRec _ binds b ->
      let bindsArr = NonEmptyArray.toArray binds
          bindNames = map (\(Tuple (Ident n) _) -> sanitizeIdent n) bindsArr
          baseArities = Array.foldl (flip Map.delete) effArities bindNames
          cands = Array.mapMaybe (\(Tuple (Ident n) v) ->
            let inner = peelAbs v
            in if inner.arity >= 1 && inner.arity <= 12
               then Just { name: sanitizeIdent n, arity: inner.arity, body: inner.body }
               else Nothing
          ) bindsArr
          nextArities = refineLetRec 0 baseArities cands
      in go nextArities b
    Branch bs def ->
      let arms = Array.snoc (map (\(Pair _ b) -> b) (NonEmptyArray.toArray bs)) def
          nonFail = Array.filter (\a -> case stripCodegenWrappers a of
            NeutralExpr (Fail _) -> false
            _ -> true) arms
      in not (Array.null nonFail) && Array.all (go effArities) nonFail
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
              effArs = Map.union
                (map (Array.length <<< _.argTypes) reuseContext.directEffFns)
                (Map.mapMaybe (\info -> if info.isEffect then Just (Array.length info.paramTypes) else Nothing) reuseContext.localDirectFns)
          in (localVarName body == Just bName && executesInEffectBlockWith reuseContext currentMod val)
             || isGuaranteedEffectBody currentMod effArs (NeutralExpr e))
  LetRec _ binds body ->
    executesInEffectBlockWith reuseContext currentMod body
      || isJust (matchInlineEffectLetRec currentMod Any (NonEmptyArray.toArray binds) body)
      || (let effArs = Map.union
                (map (Array.length <<< _.argTypes) reuseContext.directEffFns)
                (Map.mapMaybe (\info -> if info.isEffect then Just (Array.length info.paramTypes) else Nothing) reuseContext.localDirectFns)
          in isGuaranteedEffectBody currentMod effArs (NeutralExpr e))
  Local _ _ -> case localVarName (NeutralExpr e) >>= \nm -> Map.lookup nm reuseContext.deferredDirectEffVars of
    Just _ -> true
    Nothing -> false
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
