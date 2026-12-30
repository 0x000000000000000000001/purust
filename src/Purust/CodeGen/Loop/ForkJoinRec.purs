-- | Phase 10.3: General automatic pure divide-and-conquer fork-join recursion detector & emitter.
-- | Recognizes pure self-recursive functions with 2 (or 4) independent recursive self-calls
-- | (e.g., `treeFold`, `treeMap`, `mergeSort`, `nqueens`, `treeMatMul`, AST traversals)
-- | and emits a dual `__fj_seq` (zero-overhead below cutoff) + `__fj_par` (`par_join_rec`
-- | with automatic `fj_depth_cutoff()` and lazy spine-depth wakeup) worker pair.
module Purust.CodeGen.Loop.ForkJoinRec
  ( tryEmitForkJoinRec
  , hasAnyForkJoinSite
  ) where

import Prelude

import Data.Array as Array
import Data.Array.NonEmpty as NonEmptyArray
import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe, isJust)
import Data.Set (Set)
import Data.Set as Set
import Data.String as String
import Data.Tuple (Tuple(..))
import PureScript.Backend.Optimizer.CoreFn (ExprType(..), Ident(..), Literal(..), ModuleName(..), Prop(..), ProperName(..), Qualified(..))
import PureScript.Backend.Optimizer.Semantics (NeutralExpr(..))
import PureScript.Backend.Optimizer.Syntax (BackendAccessor(..), BackendOperator(..), BackendOperator2(..), BackendSyntax(..), Level(..), Pair(..))
import Data.String.Pattern (Pattern(..), Replacement(..))
import Purust.CodeGen.Array.AutoPar (estimateExprCost, isPureExprWith, isValueSendSync)
import Purust.CodeGen.EnumFields (EnumFieldKind(..), lookupEnumFieldKindCtx)
import Purust.CodeGen.Ir.Core (inferTypeExpr)
import Purust.CodeGen.Loop.ForkJoinRecGuard (buildRootDepthGuard)
import Purust.CodeGen.TypeRepr (boxUnbox, codegenExprTypeWithValueEnums, directCallName, exprChildren, extractAllArgTypes, extractFinalRetType, freeVariables, localIdentOf, localVarName, sanitizeIdent, stripCodegenWrappers, unboxedRetRustType, unwrapType)
import Purust.CodeGen.Types (EmitExprFn, LoopContext, ReuseContext, UnboxedRetKind(..))
import Purust.DataLayout (ValueEnums)

type ForkJoinInput =
  { emitExpr :: EmitExprFn
  , renames :: Map String String
  , valueEnums :: ValueEnums
  , modNameStr :: String
  , allZeroArity :: Set String
  , fnReuseContext :: ReuseContext
  , mergedArities :: Map String ExprType
  , globalClassFields :: Map String (Array (Tuple String ExprType))
  , bound :: Map String ExprType
  , identName :: String
  , isSelfRecursive :: Boolean
  , threaded :: Boolean
  , mbLoop :: Maybe LoopContext
  , deduped :: Array String
  , argTypes :: Array ExprType
  , paramPairs :: Array (Tuple String ExprType)
  , retType :: ExprType
  , mbStrBorrow :: Maybe (Set Int)
  , mbAdtBorrow :: Maybe { paramIdx :: Int, adtRepr :: String, innerAdt :: String, rcBorrow :: Boolean }
  , mbValBorrow :: Maybe (Set Int)
  , mbUnboxedRet :: Maybe UnboxedRetKind
  }

type SelfCallSite =
  { args :: Array NeutralExpr
  , tmpName :: String
  , tmpLvl :: Level
  }

-- | Match a saturated direct self-call `identName(arg0, ..., argK-1)` (curried or uncurried).
matchSelfCall :: String -> String -> Int -> NeutralExpr -> Maybe (Array NeutralExpr)
matchSelfCall currentMod identName arity expr = case peelApp expr of
  Just { fn, args }
    | directCallName currentMod fn == Just identName
    , Array.length args == arity -> Just args
  _ -> Nothing
  where
  peelApp e = case stripCodegenWrappers e of
    NeutralExpr (App f as) ->
      case peelApp f of
        Just r -> Just { fn: r.fn, args: r.args <> NonEmptyArray.toArray as }
        Nothing -> Just { fn: f, args: NonEmptyArray.toArray as }
    NeutralExpr (UncurriedApp f as) -> Just { fn: f, args: as }
    _ -> Nothing

-- | Check if a subtree mentions `identName` at all.
containsSelfCall :: String -> String -> NeutralExpr -> Boolean
containsSelfCall currentMod identName = go
  where
  go e = case stripCodegenWrappers e of
    NeutralExpr (Var _) -> directCallName currentMod e == Just identName
    _ -> Array.any go (exprChildren e)

-- | Conservative static check for Rc-mode read-only scalar `&Adt` traversal:
-- | proves no `Rc::clone` / `Rc::drop` ever runs inside the parallel region.
isReadOnlyScalarAdtBody :: String -> String -> ValueEnums -> Map String ExprType -> Map String (Array (Tuple String ExprType)) -> Map String ExprType -> String -> NeutralExpr -> Boolean
isReadOnlyScalarAdtBody currentMod identName valueEnums aritiesMap globalClassFields bound adtParam = go bound
  where
  isScalarTy t = case unwrapType t of
    Int -> true
    Number -> true
    Boolean -> true
    Char -> true
    Unit -> true
    _ -> isValueSendSync false valueEnums currentMod t

  isScalarOrRecTy t = isScalarTy t || case unwrapType t of
    Record (Row ps Nothing) -> Array.all (\(Tuple _ ft) -> isScalarTy ft) ps
    _ -> false

  go curB e = case stripCodegenWrappers e of
    NeutralExpr (Local _ _) ->
      localVarName e == Just adtParam
        || isScalarOrRecTy (inferTypeExpr currentMod aritiesMap globalClassFields curB e)
    NeutralExpr (Lit (LitRecord rps)) ->
      Array.all (\(Prop _ fe) -> go curB fe) rps
    NeutralExpr (Lit _) ->
      isScalarTy (inferTypeExpr currentMod aritiesMap globalClassFields curB e)
    NeutralExpr (PrimOp _) ->
      Array.all (go curB) (exprChildren e)
    NeutralExpr (Accessor base acc) -> case acc of
      GetCtorField _ _ _ _ _ _ ->
        localVarName base == Just adtParam
          || go curB base
      GetProp _ ->
        isScalarOrRecTy (inferTypeExpr currentMod aritiesMap globalClassFields curB base)
          && go curB base
      _ -> false
    NeutralExpr (Let mbId lvl val inner) ->
      let nm = localIdentOf mbId lvl
          vTy = inferTypeExpr currentMod aritiesMap globalClassFields curB val
          valIsChildAdt = case stripCodegenWrappers val of
            NeutralExpr (Accessor base (GetCtorField _ _ _ _ _ _)) ->
              localVarName base == Just adtParam
            _ -> false
      in (valIsChildAdt || (isScalarOrRecTy vTy && go curB val))
           && go (if nm == "_" then curB else Map.insert nm vTy curB) inner
    NeutralExpr (Branch bs def) ->
      Array.all (\(Pair c b) -> go curB c && go curB b) (NonEmptyArray.toArray bs)
        && go curB def
    NeutralExpr (Fail _) -> true
    NeutralExpr (App _ _) ->
      let peeled = peelNestedApp e
          fnNm = directCallName currentMod peeled.fn
          argsArr = peeled.args
      in if fnNm == Just identName then
           Array.all (\a ->
             isScalarOrRecTy (inferTypeExpr currentMod aritiesMap globalClassFields curB a)
               || isChildAdtExpr curB a
           ) argsArr
         else
           isScalarOrRecTy (inferTypeExpr currentMod aritiesMap globalClassFields curB e)
             && Array.all (\a -> isScalarOrRecTy (inferTypeExpr currentMod aritiesMap globalClassFields curB a) && go curB a) argsArr
    NeutralExpr (UncurriedApp _ args) ->
      isScalarOrRecTy (inferTypeExpr currentMod aritiesMap globalClassFields curB e)
        && Array.all (\a -> isScalarOrRecTy (inferTypeExpr currentMod aritiesMap globalClassFields curB a) && go curB a) args
    NeutralExpr (LetRec lvl bs inner) ->
      let
        findCallArgTys bNm e0 = case stripCodegenWrappers e0 of
          NeutralExpr (App _ _) ->
            let p = peelNestedApp e0
            in if localVarName p.fn == Just bNm
               then Just (map (inferTypeExpr currentMod aritiesMap globalClassFields curB) p.args)
               else Array.findMap (findCallArgTys bNm) (exprChildren e0)
          NeutralExpr (UncurriedApp fn args) | localVarName fn == Just bNm ->
            Just (map (inferTypeExpr currentMod aritiesMap globalClassFields curB) args)
          _ -> Array.findMap (findCallArgTys bNm) (exprChildren e0)
        peelAbsParams e0 = case stripCodegenWrappers e0 of
          NeutralExpr (Abs ps b) ->
            let rest = peelAbsParams b
            in { ps: NonEmptyArray.toArray ps <> rest.ps, b: rest.b }
          NeutralExpr (UncurriedAbs ps b) ->
            let rest = peelAbsParams b
            in { ps: ps <> rest.ps, b: rest.b }
          other -> { ps: [], b: other }
        resolveRhs (Tuple (Ident bRaw) rhs) =
          let bNm = localIdentOf (Just (Ident bRaw)) lvl
              rTy = inferTypeExpr currentMod aritiesMap globalClassFields curB rhs
              rawArgs = extractAllArgTypes rTy
              callArgs = fromMaybe [] (findCallArgTys bNm inner)
              peeled = peelAbsParams rhs
          in if not (Array.null peeled.ps) then
              let ps = peeled.ps
                  b = peeled.b
                  argTys = Array.mapWithIndex (\i _ ->
                    let t0 = fromMaybe Any (Array.index rawArgs i)
                    in if unwrapType t0 /= Any then t0 else fromMaybe Any (Array.index callArgs i)
                  ) ps
                  allScalarParams = Array.all isScalarTy argTys
                  curB2 = Array.foldl (\acc (Tuple (Tuple mbP pLvl) pTy) ->
                    let pNm = localIdentOf mbP pLvl
                    in if pNm == "_" then acc else Map.insert pNm pTy acc
                  ) curB (Array.zip ps argTys)
                  retTy0 = inferTypeExpr currentMod aritiesMap globalClassFields curB2 b
                  retTy = if unwrapType retTy0 /= Any then retTy0 else extractFinalRetType rTy
              in { bNm, fnTy: Func argTys retTy, ok: allScalarParams && isScalarTy retTy, ps, argTys, mbB: Just b }
             else
              { bNm, fnTy: rTy, ok: isScalarTy rTy, ps: [], argTys: [], mbB: Nothing }
        resolved = map resolveRhs (NonEmptyArray.toArray bs)
        curB1 = Array.foldl (\acc r -> Map.insert r.bNm r.fnTy acc) curB resolved
        checkOne r = r.ok && case r.mbB of
          Just b ->
            let curB2 = Array.foldl (\acc (Tuple (Tuple mbP pLvl) pTy) ->
                  let pNm = localIdentOf mbP pLvl
                  in if pNm == "_" then acc else Map.insert pNm pTy acc
                ) curB1 (Array.zip r.ps r.argTys)
            in go curB2 b
          Nothing -> true
      in Array.all checkOne resolved && go curB1 inner
    _ -> false

  peelNestedApp e0 = case stripCodegenWrappers e0 of
    NeutralExpr (App f as) ->
      let r = peelNestedApp f
      in { fn: r.fn, args: r.args <> NonEmptyArray.toArray as }
    other -> { fn: other, args: [] }

  isChildAdtExpr curB a = case stripCodegenWrappers a of
    NeutralExpr (Accessor base (GetCtorField _ _ _ _ _ _)) -> localVarName base == Just adtParam
    NeutralExpr (Local _ _) -> case localVarName a of
      Just nm -> nm == adtParam || case Map.lookup nm curB of
        Just ty -> case Map.lookup adtParam curB of
          Just adtTy -> unwrapType ty == unwrapType adtTy
          Nothing -> false
        Nothing -> false
      Nothing -> false
    _ -> false

-- | Find 2 (or 4) independent direct self-calls inside a single expression node
-- | (`Let` chain, `PrimOp`, `CtorSaturated`, `App`, `UncurriedApp`) and replace them
-- | with fresh local placeholders `(__fj_r0, __fj_r1, ...)` for `par_join_rec`.
extractForkJoinSites
  :: String
  -> String
  -> Int
  -> ExprType
  -> NeutralExpr
  -> Maybe { calls :: Array SelfCallSite, rewritten :: NeutralExpr, preLets :: Array { mbId :: Maybe Ident, lvl :: Level, val :: NeutralExpr } }
extractForkJoinSites currentMod identName arity retTy expr =
  case tryLetChain [] expr of
    Just r -> Just r
    Nothing -> tryInlineExpr expr
  where
  mkTmp i =
    let nm = "__fj_r" <> show i
        lvl = Level (-920 - i)
    in { nm, lvl, ref: NeutralExpr (Typed retTy (NeutralExpr (Local (Just (Ident nm)) lvl))) }

  -- Form A: `let a = f argsA in [optional pure lets not using a] let b = f argsB in rest`
  tryLetChain pre e = case stripCodegenWrappers e of
    NeutralExpr (Let mbId lvl val inner) ->
      let nm = localIdentOf mbId lvl
      in case matchSelfCall currentMod identName arity val of
        Just args0 | not (Array.any (containsSelfCall currentMod identName) args0) ->
          collectMoreLets [ { args: args0, tmpName: nm, tmpLvl: lvl } ] [] inner
        _ | not (containsSelfCall currentMod identName val) ->
          tryLetChain (Array.snoc pre { mbId, lvl, val }) inner
        _ -> Nothing
    _ -> Nothing
    where
    collectMoreLets calls midLets cur =
      let boundCalls = Set.fromFoldable (map _.tmpName calls)
      in case stripCodegenWrappers cur of
        NeutralExpr (Let mbId2 lvl2 val2 inner2) ->
          let nm2 = localIdentOf mbId2 lvl2
              valFvs = freeVariables val2
              indep = Set.isEmpty (Set.intersection boundCalls valFvs)
          in case matchSelfCall currentMod identName arity val2 of
            Just args2 | indep && not (Array.any (containsSelfCall currentMod identName) args2) && Array.length calls < 4 ->
              let calls' = Array.snoc calls { args: args2, tmpName: nm2, tmpLvl: lvl2 }
              in if Array.length calls' == 4 then
                   Just { calls: calls', rewritten: inner2, preLets: pre <> midLets }
                 else case collectMoreLets calls' midLets inner2 of
                   Just r4 -> Just r4
                   Nothing -> Just { calls: calls', rewritten: inner2, preLets: pre <> midLets }
            _ | indep && not (containsSelfCall currentMod identName val2) && Array.length midLets < 4 ->
              collectMoreLets calls (Array.snoc midLets { mbId: mbId2, lvl: lvl2, val: val2 }) inner2
            _ -> Nothing
        _ -> Nothing

  -- Form B: 2 (or 4) direct self-calls inside pure spine expressions
  -- (`PrimOp`, `CtorSaturated`, `App`, `UncurriedApp`), descending up to depth 3
  -- without crossing `Branch`/`Let`/`LetRec`/`Abs`.
  tryInlineExpr e =
    let
      stepDepth :: Int -> { calls :: Array SelfCallSite, expr :: NeutralExpr } -> NeutralExpr -> { calls :: Array SelfCallSite, expr :: NeutralExpr }
      stepDepth d st sub =
        if Array.length st.calls >= 4 then { calls: st.calls, expr: sub }
        else case matchSelfCall currentMod identName arity sub of
          Just args | not (Array.any (containsSelfCall currentMod identName) args) ->
            let idx = Array.length st.calls
                t = mkTmp idx
            in { calls: Array.snoc st.calls { args, tmpName: t.nm, tmpLvl: t.lvl }, expr: t.ref }
          _ | d <= 0 -> { calls: st.calls, expr: sub }
          _ -> case stripCodegenWrappers sub of
            NeutralExpr (PrimOp (Op2 op a b)) | op /= OpBooleanAnd && op /= OpBooleanOr ->
              let rA = stepDepth (d - 1) st a
                  rB = stepDepth (d - 1) { calls: rA.calls, expr: b } b
              in { calls: rB.calls, expr: NeutralExpr (PrimOp (Op2 op rA.expr rB.expr)) }
            NeutralExpr (CtorSaturated q ct pn cn fields) ->
              let res = Array.foldl (\acc (Tuple fnm fe) ->
                    let r = stepDepth (d - 1) { calls: acc.calls, expr: fe } fe
                    in { calls: r.calls, fs: Array.snoc acc.fs (Tuple fnm r.expr) }
                  ) { calls: st.calls, fs: [] } fields
              in { calls: res.calls, expr: NeutralExpr (CtorSaturated q ct pn cn res.fs) }
            NeutralExpr (App fn args) ->
              let res = Array.foldl (\acc ae ->
                    let r = stepDepth (d - 1) { calls: acc.calls, expr: ae } ae
                    in { calls: r.calls, as: Array.snoc acc.as r.expr }
                  ) { calls: st.calls, as: [] } (NonEmptyArray.toArray args)
              in case NonEmptyArray.fromArray res.as of
                Just asNe -> { calls: res.calls, expr: NeutralExpr (App fn asNe) }
                Nothing -> { calls: st.calls, expr: sub }
            NeutralExpr (UncurriedApp fn args) ->
              let res = Array.foldl (\acc ae ->
                    let r = stepDepth (d - 1) { calls: acc.calls, expr: ae } ae
                    in { calls: r.calls, as: Array.snoc acc.as r.expr }
                  ) { calls: st.calls, as: [] } args
              in { calls: res.calls, expr: NeutralExpr (UncurriedApp fn res.as) }
            _ -> { calls: st.calls, expr: sub }
      finish calls rewritten =
        if Array.length calls == 2 || Array.length calls == 4 then
          Just { calls, rewritten, preLets: [] }
        else Nothing
    in case stripCodegenWrappers e of
      NeutralExpr (PrimOp (Op2 op _ _)) | op /= OpBooleanAnd && op /= OpBooleanOr ->
        let r = stepDepth 3 { calls: [], expr: e } e
        in finish r.calls r.expr
      NeutralExpr (CtorSaturated _ _ _ _ _) ->
        let r = stepDepth 3 { calls: [], expr: e } e
        in finish r.calls r.expr
      NeutralExpr (App _ _) ->
        let r = stepDepth 3 { calls: [], expr: e } e
        in finish r.calls r.expr
      NeutralExpr (UncurriedApp _ _) ->
        let r = stepDepth 3 { calls: [], expr: e } e
        in finish r.calls r.expr
      _ -> Nothing

-- | Check whether `body` has at least one reachable fork-join site (without descending into closures).
hasAnyForkJoinSite :: String -> String -> Int -> ExprType -> NeutralExpr -> Boolean
hasAnyForkJoinSite currentMod identName arity retTy = go
  where
  go e =
    if isJust (extractForkJoinSites currentMod identName arity retTy e) then true
    else case stripCodegenWrappers e of
      NeutralExpr (Branch bs def) ->
        Array.any (\(Pair _ arm) -> go arm) (NonEmptyArray.toArray bs) || go def
      NeutralExpr (Let _ _ _ inner) -> go inner
      NeutralExpr (LetRec _ _ inner) -> go inner
      _ -> false

isPrivateArcAdtTy :: String -> Set String -> ExprType -> Boolean
isPrivateArcAdtTy modNameStr arcAdts ty =
  not (Set.isEmpty arcAdts) && case unwrapType ty of
    ADT className fqn [] ->
      let m = String.replaceAll (Pattern ".") (Replacement "_") (String.joinWith "_" (Array.dropEnd 1 fqn))
          nm = sanitizeIdent (fromMaybe className (Array.last fqn))
      in m == modNameStr && Set.member nm arcAdts
    _ -> false

isFjValSendSync :: Boolean -> ValueEnums -> String -> Set String -> ExprType -> Boolean
isFjValSendSync threaded valueEnums modNameStr arcAdts ty =
  isValueSendSync threaded valueEnums modNameStr ty
    || isPrivateArcAdtTy modNameStr arcAdts ty

-- | Check whether an unboxed return representation is `Send + Sync` across worker threads.
unboxedRetIsSendSync :: Boolean -> ValueEnums -> String -> Set String -> UnboxedRetKind -> Boolean
unboxedRetIsSendSync threaded valueEnums modNameStr arcAdts = case _ of
  UnboxedTuple t0 t1 ->
    chk t0 && chk t1
  UnboxedEither tl tr ->
    chk tl && chk tr
  UnboxedEitherTuple tl t0 t1 ->
    chk tl && chk t0 && chk t1
  UnboxedMaybe t ->
    chk t
  UnboxedRecord fs ->
    Array.all (\(Tuple _ ft) -> chk ft) fs
  UnboxedScalarDelta fs ->
    Array.all (\(Tuple _ ft) -> chk ft) fs
  UnboxedAdt info ->
    Array.all (Array.all chk) (Array.fromFoldable (Map.values info.ctors))
  _ -> false
  where
  chk = isFjValSendSync threaded valueEnums modNameStr arcAdts

tryEmitForkJoinRec :: ForkJoinInput -> NeutralExpr -> Maybe String
tryEmitForkJoinRec inp body
  | not inp.fnReuseContext.autoPar || inp.fnReuseContext.devMode = Nothing
  | isJust inp.fnReuseContext.activeArena || isJust inp.fnReuseContext.activeScopedEnv = Nothing
  | not inp.isSelfRecursive || isJust inp.mbStrBorrow || isJust inp.mbValBorrow = Nothing
  | otherwise = do
      let
        arcAdts = inp.fnReuseContext.privateArcAdts
        valSend = isFjValSendSync inp.threaded inp.valueEnums inp.modNameStr arcAdts
        arity = Array.length inp.argTypes
        retCode = case inp.mbUnboxedRet of
          Just uk -> unboxedRetRustType inp.valueEnums inp.modNameStr uk
          Nothing -> codegenExprTypeWithValueEnums inp.valueEnums inp.modNameStr true inp.retType
        retSend = case inp.mbUnboxedRet of
          Just uk -> unboxedRetIsSendSync inp.threaded inp.valueEnums inp.modNameStr arcAdts uk
          Nothing -> valSend inp.retType
      if arity == 0 || retCode == "" || not retSend then Nothing
      else do
        -- Check Send + Sync safety:
        --   1. Direct Send (scalar in Rc, module-private Arc ADT, or any value in Arc)
        --   2. Borrowed &Adt (Rc read-only proven scalar body, private Arc ADT, or Arc any &Adt)
        roBorrowIdx <- case inp.mbAdtBorrow of
          Nothing ->
            let allSend = Array.all valSend inp.argTypes
            in if allSend then Just Nothing else Nothing
          Just ab ->
            let otherArgsSend = Array.all (\(Tuple i ty) ->
                  i == ab.paramIdx || valSend ty
                ) (Array.mapWithIndex Tuple inp.argTypes)
                adtParamNm = fromMaybe "_" (map sanitizeIdent (Array.index inp.deduped ab.paramIdx))
                borrowTargetTy = if ab.rcBorrow then ab.adtRepr else ab.innerAdt
                adtIsArc = case Array.index inp.argTypes ab.paramIdx of
                  Just pt -> isPrivateArcAdtTy inp.modNameStr arcAdts pt
                  Nothing -> false
                safeAdt = inp.threaded
                  || adtIsArc
                  || isReadOnlyScalarAdtBody inp.modNameStr inp.identName inp.valueEnums inp.mergedArities inp.globalClassFields inp.bound adtParamNm body
            in if otherArgsSend && safeAdt then Just (Just { idx: ab.paramIdx, adtRepr: ab.adtRepr, innerAdt: borrowTargetTy, rcBorrow: ab.rcBorrow, paramNm: adtParamNm })
               else Nothing
        let
          pureOk = isPureExprWith inp.modNameStr inp.fnReuseContext.localPureFns (Set.singleton inp.identName) body
          hasSite = hasAnyForkJoinSite inp.modNameStr inp.identName arity inp.retType body
          est = estimateExprCost inp.modNameStr (Map.delete inp.identName inp.fnReuseContext.localPureFns) Set.empty body
          usesPrivateArc = not (Set.isEmpty arcAdts)
            && (isPrivateArcAdtTy inp.modNameStr arcAdts inp.retType
                || Array.any (isPrivateArcAdtTy inp.modNameStr arcAdts) inp.argTypes)
          heavyEnough = est.hasLoop || est.ops >= 16 || (usesPrivateArc && est.ops >= 2)
          isHeavyLeaf = est.hasLoop || est.ops >= 64
        if not pureOk || not hasSite || not heavyEnough then Nothing
        else Just (emitDualWorkers isHeavyLeaf roBorrowIdx arity retCode)
  where
  emitDualWorkers isHeavyLeaf roBorrowIdx arity retCode =
    let
      abSuffix = if Set.member inp.identName inp.fnReuseContext.exportedPborrowFns then "__pborrow" else "__aborrow"
      seqFnName = case inp.mbUnboxedRet, roBorrowIdx of
        Just _, _ -> inp.identName <> "__unboxed"
        Nothing, Just _ -> inp.identName <> abSuffix
        Nothing, Nothing -> inp.identName
      argReuse = inp.fnReuseContext { targetUnboxedRet = Nothing, targetArrayPush = Nothing }
      -- Parameter declarations for sequential worker and parallel worker
      seqParamDecls = String.joinWith ", " $ Array.mapWithIndex (\i (Tuple pName ty) ->
        let p = sanitizeIdent pName
            tyStr = case roBorrowIdx of
              Just rb | i == rb.idx -> "&" <> rb.innerAdt
              _ -> codegenExprTypeWithValueEnums inp.valueEnums inp.modNameStr true ty
        in (if p == "_" then "" else "mut ") <> p <> ": " <> tyStr
      ) inp.paramPairs
      parParamDecls = String.joinWith ", " $ Array.mapWithIndex (\i (Tuple pName ty) ->
        let p = sanitizeIdent pName
            tyStr = case roBorrowIdx of
              Just rb | i == rb.idx -> "purust_core::purust_par::RoSendPtr<" <> rb.innerAdt <> ">"
              _ -> codegenExprTypeWithValueEnums inp.valueEnums inp.modNameStr true ty
        in case roBorrowIdx of
          Just rb | i == rb.idx -> "__fj_ro_" <> p <> ": " <> tyStr
          _ -> (if p == "_" then "" else "mut ") <> p <> ": " <> tyStr
      ) inp.paramPairs
      parUnwrapRo = case roBorrowIdx of
        Just rb -> "        let mut " <> rb.paramNm <> ": &" <> rb.innerAdt <> " = unsafe { __fj_ro_" <> rb.paramNm <> ".as_ref() };\n"
        Nothing -> ""
      rootSeqArgs = String.joinWith ", " (map sanitizeIdent inp.deduped)
      rootParArgs = String.joinWith ", " $ Array.mapWithIndex (\i pName ->
        let p = sanitizeIdent pName
        in case roBorrowIdx of
          Just rb | i == rb.idx -> "purust_core::purust_par::RoSendPtr(" <> p <> " as *const " <> rb.innerAdt <> ")"
          _ -> p
      ) inp.deduped
      -- Optional fast size cutoff for Array divide-and-conquer (e.g. mergeSort)
      arrCutoffGuard =
        let arrParamMb = Array.findMap (\(Tuple pName ty) -> case unwrapType ty of
              Array _ -> Just (sanitizeIdent pName)
              _ -> Nothing
            ) inp.paramPairs
        in case arrParamMb of
          Just ap | ap /= "_" -> "        if " <> ap <> ".array_len() < 256usize { return __fj_seq(" <> rootSeqArgs <> "); }\n"
          _ -> ""
      -- Standard sequential body (nested inside fn __fj_seq shadowing `seqFnName`)
      seqBodyRaw = inp.emitExpr inp.renames inp.valueEnums inp.modNameStr inp.allZeroArity inp.fnReuseContext Nothing inp.mergedArities inp.globalClassFields inp.bound Set.empty false body
      seqBodyBoxed = case inp.mbUnboxedRet of
        Just _ -> seqBodyRaw
        Nothing -> boxUnbox inp.renames inp.valueEnums inp.globalClassFields inp.modNameStr inp.retType (inferTypeExpr inp.modNameStr inp.mergedArities inp.globalClassFields inp.bound body) seqBodyRaw

      -- Zero-clone `&Adt` (or `&PerceusPtr<Adt>` when rcBorrow=true) extraction.
      -- Must verify the constructor field's actual Rust representation matches `rb.adtRepr`
      -- (polymorphic ADT fields have Rust type `Value` and must go through `boxUnbox`).
      ctorFieldRepr mbMod bCn fIdx =
        let bMod = case mbMod of
              Just (ModuleName mn) -> String.replaceAll (Pattern ".") (Replacement "_") mn
              Nothing -> inp.modNameStr
            bFqn = bMod <> "_" <> sanitizeIdent bCn
            declaredFieldTy = case Map.lookup bFqn inp.mergedArities of
              Just cTy -> fromMaybe Any (Array.index (extractAllArgTypes cTy) fIdx)
              Nothing -> Any
        in codegenExprTypeWithValueEnums inp.valueEnums inp.modNameStr false declaredFieldTy

      extractChildBorrowExpr :: Set String -> NeutralExpr -> Maybe String
      extractChildBorrowExpr borrowedSet argExpr = case localVarName argExpr of
        Just nm | Set.member nm borrowedSet -> Just nm
        _ -> case roBorrowIdx, stripCodegenWrappers argExpr of
          Just rb, NeutralExpr (Accessor base (GetCtorField (Qualified mbMod _) _ (ProperName bTy) (Ident bCn) _ fIdx))
            | Just baseNm <- localVarName base
            , Set.member baseNm borrowedSet
            , bMod <- case mbMod of
                Just (ModuleName mn) -> String.replaceAll (Pattern ".") (Replacement "_") mn
                Nothing -> inp.modNameStr
            , lookupEnumFieldKindCtx inp.fnReuseContext inp.renames inp.valueEnums inp.mergedArities inp.globalClassFields bMod bTy bCn fIdx == EnumFieldDefault
            , ctorFieldRepr mbMod bCn fIdx == rb.adtRepr ->
                let bCtor = sanitizeIdent bCn
                    bEnum = if bMod == inp.modNameStr then "crate::" <> sanitizeIdent bTy else "Purs_" <> bMod <> "::" <> sanitizeIdent bTy
                    matchPats = String.joinWith ", " (map (\i -> if i == fIdx then "ref __fj_bf" else "_") (Array.range 0 fIdx)) <> ", .."
                    scrut = if rb.rcBorrow then "(" <> baseNm <> ").as_ref()" else "*" <> baseNm
                    leaf = if rb.rcBorrow then "__fj_bf" else "__fj_bf.as_ref()"
                in Just ("{ match " <> scrut <> " { " <> bEnum <> "::" <> bCtor <> "(" <> matchPats <> ") => " <> leaf <> ", _ => unreachable!() } }")
          _, _ -> Nothing

      initBorrowedSet = case roBorrowIdx of
        Just rb -> Set.singleton rb.paramNm
        Nothing -> Set.empty

      -- Emit a single expression in parallel mode (rewriting fork-join sites into `par_join_rec`)
      emitParExpr curBound curAlive bSet e = case extractForkJoinSites inp.modNameStr inp.identName arity inp.retType e of
        Just site ->
          let
            -- Emit any pre-lets in order (preserving zero-clone child borrows in `bSet`!)
            emitPreLets idx bnd bs lets = case Array.index lets idx of
              Nothing -> emitJoinSite bnd bs
              Just l ->
                let nm = localIdentOf l.mbId l.lvl
                    lTy = inferTypeExpr inp.modNameStr inp.mergedArities inp.globalClassFields bnd l.val
                    bnd' = if nm == "_" then bnd else Map.insert nm lTy bnd
                in case roBorrowIdx, extractChildBorrowExpr bs l.val of
                  Just rb, Just borrowCode | nm /= "_" ->
                    "{\n            let " <> nm <> ": &" <> rb.innerAdt <> " = " <> borrowCode <> ";\n            " <> emitPreLets (idx + 1) bnd' (Set.insert nm bs) lets <> "\n        }"
                  _, _ ->
                    let lTyStr = codegenExprTypeWithValueEnums inp.valueEnums inp.modNameStr true lTy
                        lRaw = inp.emitExpr inp.renames inp.valueEnums inp.modNameStr inp.allZeroArity argReuse Nothing inp.mergedArities inp.globalClassFields bnd (Set.union curAlive (freeVariables site.rewritten)) false l.val
                        lBox = boxUnbox inp.renames inp.valueEnums inp.globalClassFields inp.modNameStr lTy lTy lRaw
                    in "{\n            let mut " <> nm <> ": " <> lTyStr <> " = " <> lBox <> ";\n            " <> emitPreLets (idx + 1) bnd' bs lets <> "\n        }"
            emitJoinSite bnd bs =
              let
                -- Evaluate all call arguments BEFORE entering `move ||` closures (clean lifetimes + exact order!).
                -- Pass strictly subsequent free variables so the last use of a unique parent node
                -- can `try_unwrap` and drop the parent BEFORE `par_join_rec`, preserving Perceus uniqueness!
                postJoinFvs = Set.union curAlive (freeVariables site.rewritten)
                laterCallsFvs cIdx =
                  Array.foldl (\s sc -> Array.foldl (\s2 a -> Set.union s2 (freeVariables a)) s sc.args) postJoinFvs (Array.drop (cIdx + 1) site.calls)
                evalCallArg cIdx callArgs aIdx argExpr =
                  let expTy = fromMaybe Any (Array.index inp.argTypes aIdx)
                      vNm = "__fj_c" <> show cIdx <> "_a" <> show aIdx
                      argAlive = Array.foldl (\s a -> Set.union s (freeVariables a)) (laterCallsFvs cIdx) (Array.drop (aIdx + 1) callArgs)
                  in case roBorrowIdx of
                    Just rb | aIdx == rb.idx ->
                      case extractChildBorrowExpr bs argExpr of
                        Just borrowRef ->
                          { bind: "let " <> vNm <> " = purust_core::purust_par::RoSendPtr((" <> borrowRef <> ") as *const " <> rb.innerAdt <> ");"
                          , pass: vNm
                          }
                        Nothing ->
                            let argRaw = inp.emitExpr inp.renames inp.valueEnums inp.modNameStr inp.allZeroArity argReuse Nothing inp.mergedArities inp.globalClassFields bnd argAlive false argExpr
                                argTy = inferTypeExpr inp.modNameStr inp.mergedArities inp.globalClassFields bnd argExpr
                                argBox = boxUnbox inp.renames inp.valueEnums inp.globalClassFields inp.modNameStr expTy argTy argRaw
                                ownNm = "__fj_own_" <> vNm
                                ptrRef = if rb.rcBorrow then "&" <> ownNm else "&*" <> ownNm
                            in { bind: "let " <> ownNm <> " = " <> argBox <> ";\n            let " <> vNm <> " = purust_core::purust_par::RoSendPtr((" <> ptrRef <> ") as *const " <> rb.innerAdt <> ");"
                               , pass: vNm
                               }
                    _ ->
                      let
                        peelDirectCall e0 = case stripCodegenWrappers e0 of
                          NeutralExpr (App f as) ->
                            case peelDirectCall f of
                              Just r -> Just { fn: r.fn, args: r.args <> NonEmptyArray.toArray as, uncurried: false }
                              Nothing -> Just { fn: f, args: NonEmptyArray.toArray as, uncurried: false }
                          NeutralExpr (UncurriedApp f as) -> Just { fn: f, args: as, uncurried: true }
                          _ -> Nothing
                        mbDeferred = do
                          dc <- peelDirectCall argExpr
                          if isJust (directCallName inp.modNameStr dc.fn)
                            && not (Array.null dc.args)
                            && not (Array.any (containsSelfCall inp.modNameStr inp.identName) dc.args)
                          then do
                            let subTys = map (inferTypeExpr inp.modNameStr inp.mergedArities inp.globalClassFields bnd) dc.args
                                arcAdts = inp.fnReuseContext.privateArcAdts
                            if Array.all (isFjValSendSync inp.threaded inp.valueEnums inp.modNameStr arcAdts) subTys then do
                              let
                                subItems = Array.mapWithIndex (\sIdx subArg ->
                                  let sNm = vNm <> "_s" <> show sIdx
                                      sLvl = Level (-980 - cIdx * 32 - aIdx * 8 - sIdx)
                                      sTy = fromMaybe Any (Array.index subTys sIdx)
                                      subAlive = Array.foldl (\s a -> Set.union s (freeVariables a)) argAlive (Array.drop (sIdx + 1) dc.args)
                                      sRaw = inp.emitExpr inp.renames inp.valueEnums inp.modNameStr inp.allZeroArity argReuse Nothing inp.mergedArities inp.globalClassFields bnd subAlive false subArg
                                      sBox = boxUnbox inp.renames inp.valueEnums inp.globalClassFields inp.modNameStr sTy sTy sRaw
                                  in { bind: "let mut " <> sNm <> " = " <> sBox <> ";"
                                     , nm: sNm
                                     , ty: sTy
                                     , ref: NeutralExpr (Typed sTy (NeutralExpr (Local (Just (Ident sNm)) sLvl)))
                                     }
                                ) dc.args
                                bndSub = Array.foldl (\b it -> Map.insert it.nm it.ty b) bnd subItems
                              deferredExpr <-
                                if dc.uncurried then Just (NeutralExpr (UncurriedApp dc.fn (map _.ref subItems)))
                                else map (\ne -> NeutralExpr (App dc.fn ne)) (NonEmptyArray.fromArray (map _.ref subItems))
                              let argTy = inferTypeExpr inp.modNameStr inp.mergedArities inp.globalClassFields bnd argExpr
                                  passRaw = inp.emitExpr inp.renames inp.valueEnums inp.modNameStr inp.allZeroArity argReuse Nothing inp.mergedArities inp.globalClassFields bndSub Set.empty false deferredExpr
                                  passBox = boxUnbox inp.renames inp.valueEnums inp.globalClassFields inp.modNameStr expTy argTy passRaw
                              Just { bind: String.joinWith "\n            " (map _.bind subItems), pass: passBox }
                            else Nothing
                          else Nothing
                      in case mbDeferred of
                        Just res -> res
                        Nothing ->
                          let argRaw = inp.emitExpr inp.renames inp.valueEnums inp.modNameStr inp.allZeroArity argReuse Nothing inp.mergedArities inp.globalClassFields bnd argAlive false argExpr
                              argTy = inferTypeExpr inp.modNameStr inp.mergedArities inp.globalClassFields bnd argExpr
                              argBox = boxUnbox inp.renames inp.valueEnums inp.globalClassFields inp.modNameStr expTy argTy argRaw
                          in { bind: "let " <> vNm <> " = " <> argBox <> ";"
                             , pass: vNm
                             }
                callPlans = Array.mapWithIndex (\cIdx sc ->
                  let argPlans = Array.mapWithIndex (evalCallArg cIdx sc.args) sc.args
                      callExpr = "__fj_par(__fj_depth + 1, __fj_cutoff, " <> String.joinWith ", " (map _.pass argPlans) <> ")"
                  in { binds: map _.bind argPlans, callExpr, tmpName: sc.tmpName }
                ) site.calls
                allBinds = String.joinWith "\n            " (Array.concatMap _.binds callPlans)
                joinStmt = case callPlans of
                  [ c0, c1 ] ->
                    "let (mut " <> c0.tmpName <> ", mut " <> c1.tmpName <> ") = purust_core::purust_par::par_join_rec(__fj_depth, move || " <> c0.callExpr <> ", move || " <> c1.callExpr <> ");"
                  [ c0, c1, c2, c3 ] ->
                    "let ((mut " <> c0.tmpName <> ", mut " <> c1.tmpName <> "), (mut " <> c2.tmpName <> ", mut " <> c3.tmpName <> ")) = purust_core::purust_par::par_join_rec(__fj_depth, move || purust_core::purust_par::par_join_rec(__fj_depth + 1, move || " <> c0.callExpr <> ", move || " <> c1.callExpr <> "), move || purust_core::purust_par::par_join_rec(__fj_depth + 1, move || " <> c2.callExpr <> ", move || " <> c3.callExpr <> "));"
                  _ -> ""
                bndAfter = Array.foldl (\b sc -> Map.insert sc.tmpName inp.retType b) bnd site.calls
                rewrittenReuse = case inp.mbUnboxedRet of
                  Just uk -> inp.fnReuseContext { unboxedVars = Array.foldl (\uv sc -> Map.insert sc.tmpName uk uv) inp.fnReuseContext.unboxedVars site.calls }
                  Nothing -> inp.fnReuseContext
                rewrittenRaw = inp.emitExpr inp.renames inp.valueEnums inp.modNameStr inp.allZeroArity rewrittenReuse Nothing inp.mergedArities inp.globalClassFields bndAfter curAlive false site.rewritten
                rewrittenBox = case inp.mbUnboxedRet of
                  Just _ -> rewrittenRaw
                  Nothing -> boxUnbox inp.renames inp.valueEnums inp.globalClassFields inp.modNameStr inp.retType (inferTypeExpr inp.modNameStr inp.mergedArities inp.globalClassFields bndAfter site.rewritten) rewrittenRaw
              in "{\n            " <> allBinds <> "\n            " <> joinStmt <> "\n            " <> rewrittenBox <> "\n        }"
          in emitPreLets 0 curBound bSet site.preLets
        Nothing -> case stripCodegenWrappers e of
          NeutralExpr (Branch bs def) ->
            let
              arms = NonEmptyArray.toArray bs
              emitCond c =
                let raw = inp.emitExpr inp.renames inp.valueEnums inp.modNameStr inp.allZeroArity argReuse Nothing inp.mergedArities inp.globalClassFields curBound (Set.union curAlive (freeVariables e)) false c
                in boxUnbox inp.renames inp.valueEnums inp.globalClassFields inp.modNameStr Boolean (inferTypeExpr inp.modNameStr inp.mergedArities inp.globalClassFields curBound c) raw
              goArms idx = case Array.index arms idx of
                Nothing -> emitParExpr curBound curAlive bSet def
                Just (Pair c arm) ->
                  "if " <> emitCond c <> " {\n            " <> emitParExpr curBound curAlive bSet arm <> "\n        } else {\n            " <> goArms (idx + 1) <> "\n        }"
            in goArms 0
          NeutralExpr (Let mbId lvl val inner) | hasAnyForkJoinSite inp.modNameStr inp.identName arity inp.retType inner || containsSelfCall inp.modNameStr inp.identName inner ->
            let nm = localIdentOf mbId lvl
                vTy = inferTypeExpr inp.modNameStr inp.mergedArities inp.globalClassFields curBound val
                bnd' = if nm == "_" then curBound else Map.insert nm vTy curBound
            in case roBorrowIdx, extractChildBorrowExpr bSet val of
              Just rb, Just borrowCode | nm /= "_" ->
                "{\n            let " <> nm <> ": &" <> rb.innerAdt <> " = " <> borrowCode <> ";\n            " <> emitParExpr bnd' curAlive (Set.insert nm bSet) inner <> "\n        }"
              _, _ ->
                let vTyStr = codegenExprTypeWithValueEnums inp.valueEnums inp.modNameStr true vTy
                    vRaw = inp.emitExpr inp.renames inp.valueEnums inp.modNameStr inp.allZeroArity argReuse Nothing inp.mergedArities inp.globalClassFields curBound (Set.union curAlive (freeVariables inner)) false val
                    vBox = boxUnbox inp.renames inp.valueEnums inp.globalClassFields inp.modNameStr vTy vTy vRaw
                in "{\n            let mut " <> nm <> ": " <> vTyStr <> " = " <> vBox <> ";\n            " <> emitParExpr bnd' curAlive bSet inner <> "\n        }"
          _ -> case matchSelfCall inp.modNameStr inp.identName arity e of
            -- Non-join recursive call inside `__fj_par` (e.g., `queensRange` `lo == hi` descending a row):
            -- recurse directly into `__fj_par(__fj_depth, __fj_cutoff, ...)` without resetting depth!
            Just singleArgs | not (Array.any (containsSelfCall inp.modNameStr inp.identName) singleArgs) ->
              let evalSingle aIdx argExpr =
                    let expTy = fromMaybe Any (Array.index inp.argTypes aIdx)
                        vNm = "__fj_s_a" <> show aIdx
                        argAlive = Array.foldl (\s a -> Set.union s (freeVariables a)) curAlive (Array.drop (aIdx + 1) singleArgs)
                    in case roBorrowIdx of
                      Just rb | aIdx == rb.idx ->
                        case extractChildBorrowExpr bSet argExpr of
                          Just borrowRef ->
                            { bind: "let " <> vNm <> " = purust_core::purust_par::RoSendPtr((" <> borrowRef <> ") as *const " <> rb.innerAdt <> ");"
                            , pass: vNm
                            }
                          Nothing ->
                            let argRaw = inp.emitExpr inp.renames inp.valueEnums inp.modNameStr inp.allZeroArity argReuse Nothing inp.mergedArities inp.globalClassFields curBound argAlive false argExpr
                                argTy = inferTypeExpr inp.modNameStr inp.mergedArities inp.globalClassFields curBound argExpr
                                argBox = boxUnbox inp.renames inp.valueEnums inp.globalClassFields inp.modNameStr expTy argTy argRaw
                                ownNm = "__fj_own_" <> vNm
                                ptrRef = if rb.rcBorrow then "&" <> ownNm else "&*" <> ownNm
                            in { bind: "let " <> ownNm <> " = " <> argBox <> ";\n            let " <> vNm <> " = purust_core::purust_par::RoSendPtr((" <> ptrRef <> ") as *const " <> rb.innerAdt <> ");"
                               , pass: vNm
                               }
                      _ ->
                        let argRaw = inp.emitExpr inp.renames inp.valueEnums inp.modNameStr inp.allZeroArity argReuse Nothing inp.mergedArities inp.globalClassFields curBound argAlive false argExpr
                            argTy = inferTypeExpr inp.modNameStr inp.mergedArities inp.globalClassFields curBound argExpr
                            argBox = boxUnbox inp.renames inp.valueEnums inp.globalClassFields inp.modNameStr expTy argTy argRaw
                        in { bind: "let " <> vNm <> " = " <> argBox <> ";"
                           , pass: vNm
                           }
                  plans = Array.mapWithIndex evalSingle singleArgs
              in "{\n            " <> String.joinWith "\n            " (map _.bind plans) <> "\n            __fj_par(__fj_depth + 1, __fj_cutoff, " <> String.joinWith ", " (map _.pass plans) <> ")\n        }"
            _ ->
              let raw = inp.emitExpr inp.renames inp.valueEnums inp.modNameStr inp.allZeroArity inp.fnReuseContext Nothing inp.mergedArities inp.globalClassFields curBound curAlive false e
              in case inp.mbUnboxedRet of
                Just _ -> raw
                Nothing -> boxUnbox inp.renames inp.valueEnums inp.globalClassFields inp.modNameStr inp.retType (inferTypeExpr inp.modNameStr inp.mergedArities inp.globalClassFields curBound e) raw

      parBodyCode = emitParExpr inp.bound Set.empty initBorrowedSet body
      rootGuard = buildRootDepthGuard
        { modNameStr: inp.modNameStr
        , valueEnums: inp.valueEnums
        , isHeavyLeaf
        , paramPairs: inp.paramPairs
        , mbAdtBorrow: inp.mbAdtBorrow
        , roBorrowParamNm: map _.paramNm roBorrowIdx
        , ctorFieldRepr
        , extractSite: \e -> map (\s -> { calls: map _.args s.calls, preLets: s.preLets }) (extractForkJoinSites inp.modNameStr inp.identName arity inp.retType e)
        } body
    in
      "{\n"
        <> "    #[inline(always)]\n"
        <> "    fn __fj_seq(" <> seqParamDecls <> ") -> " <> retCode <> " {\n"
        <> "        fn " <> seqFnName <> "(" <> seqParamDecls <> ") -> " <> retCode <> " {\n"
        <> "            " <> seqBodyBoxed <> "\n"
        <> "        }\n"
        <> "        " <> seqFnName <> "(" <> rootSeqArgs <> ")\n"
        <> "    }\n"
        <> rootGuard.helper
        <> "    fn __fj_par(__fj_depth: u32, __fj_cutoff: u32, " <> parParamDecls <> ") -> " <> retCode <> " {\n"
        <> parUnwrapRo
        <> "        if __fj_depth >= __fj_cutoff {\n"
        <> "            return __fj_seq(" <> rootSeqArgs <> ");\n"
        <> "        }\n"
        <> arrCutoffGuard
        <> "        " <> parBodyCode <> "\n"
        <> "    }\n"
        <> "    let __fj_cutoff: u32 = purust_core::purust_par::fj_depth_cutoff();\n"
        <> "    if __fj_cutoff == 0u32" <> rootGuard.cond <> " {\n"
        <> "        __fj_seq(" <> rootSeqArgs <> ")\n"
        <> "    } else {\n"
        <> "        __fj_par(0u32, __fj_cutoff, " <> rootParArgs <> ")\n"
        <> "    }\n}"
