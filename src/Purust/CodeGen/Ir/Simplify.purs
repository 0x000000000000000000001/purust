-- | Pre-emission IR simplification helpers (effect loops, ASCII hoisting, throw checks) and re-export hub.
module Purust.CodeGen.Ir.Simplify
  ( inlineEffectLoopCall
  , inlineRefModifyCall
  , hoistLoopAsciiStrs
  , expandLocalFnCaptures
  , bodyMayThrowWith
  , alphaRenameLocal
  , betaReduceApp
  , module SimplifyBranchesReExport
  , module SimplifyWorkersReExport
  , module SimplifyRecordsReExport
  , module SimplifyLazyReExport
  ) where

import Prelude
import Data.Array as Array
import Data.Array.NonEmpty as NonEmptyArray
import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe)
import Data.Newtype (unwrap)
import Data.Set (Set)
import Data.Set as Set
import Data.String as String
import Data.String.CodeUnits as SCU
import Data.Traversable (traverse)
import Data.Tuple (Tuple(..), fst, snd)
import PureScript.Backend.Optimizer.CoreFn (ExprType(..), Ident(..), Literal(..))
import PureScript.Backend.Optimizer.Semantics (NeutralExpr(..))
import PureScript.Backend.Optimizer.Syntax (BackendSyntax(..), Level(..), Pair(..))
import Purust.CodeGen.Ir.Analysis (matchFusedOptCall, stripEffectWrappers, tailRecEffectCall)
import Purust.CodeGen.Ir.SimplifyBranches (DeadRecPlan, DeadRecSetup, collectPropBases, detectBoxedAdtSwitch, hoistBranchCtorFields, mkDeadRecPlan, rewriteDeadRecordBaseAccesses, rewriteDeadRecordBaseAccessesWith, setupDeadRec) as SimplifyBranchesReExport
import Purust.CodeGen.Ir.SimplifyLazy (extractInlineLazyDeferBody, inlineLocalCtorHelperLet, inlineSingleUseLazyLet, rewriteLazyDictApp, rewriteLazyForceApp, simplifyEffectBindCtorProj) as SimplifyLazyReExport
import Purust.CodeGen.Ir.SimplifyRecords (inlineSingleStateTraverseLet, inlineVirtualRecordLet, simplifyCtorLets, simplifySingleTagSelfLet) as SimplifyRecordsReExport
import Purust.CodeGen.Ir.SimplifyWorkers (tryBranchEtaLift, tryCurriedEffectWorker) as SimplifyWorkersReExport
import Purust.CodeGen.Ir.TypeInfer (inferTypeExpr)
import Purust.CodeGen.TypeRepr (directCallName, exprChildren, extractAllArgTypes, freeVariables, localVarName, sanitizeIdent, stripCodegenWrappers, unwrapType)
import Purust.CodeGen.Types (FusedOptCall(..), InlineEffectLoop(..), LoopContext, ReuseContext)

inlineEffectLoopCall :: String -> NeutralExpr -> Array NeutralExpr -> Maybe InlineEffectLoop
inlineEffectLoopCall currentMod fn args = do
  name <- directCallName currentMod fn
  case name, args of
    "Control_Monad_ST_Internal_for", [ lo, hi, body ] -> Just (InlineForLoop false lo hi body)
    "Effect_forE", [ lo, hi, body ] -> Just (InlineForLoop true lo hi body)
    "Control_Monad_ST_Internal_while", [ cond, body ] -> Just (InlineWhileLoop false cond body)
    "Effect_whileE", [ cond, body ] -> Just (InlineWhileLoop true cond body)
    "Effect_untilE", [ cond ] -> Just (InlineUntilLoop true cond)
    "Control_Monad_ST_Internal_foreach", [ arr, body ] -> Just (InlineForeachLoop false arr body)
    "Effect_foreachE", [ arr, body ] -> Just (InlineForeachLoop true arr body)
    _, _ -> Nothing

inlineRefModifyCall :: String -> NeutralExpr -> Array NeutralExpr -> Maybe { kind :: String, fnPrefix :: String, cb :: NeutralExpr, ref :: NeutralExpr }
inlineRefModifyCall currentMod fn args = do
  name <- directCallName currentMod fn
  let stPrefix = if currentMod == "Control_Monad_ST_Internal" then "crate::Control_Monad_ST_Internal_" else "Purs_Control_Monad_ST_Internal::Control_Monad_ST_Internal_"
      refPrefix = if currentMod == "Effect_Ref" then "crate::Effect_Ref_" else "Purs_Effect_Ref::Effect_Ref_"
  case name, args of
    "Effect_Ref_modify_", [ cb, ref ] -> Just { kind: "modify_", fnPrefix: refPrefix, cb, ref }
    "Effect_Ref_modify", [ cb, ref ] -> Just { kind: "modify", fnPrefix: refPrefix, cb, ref }
    "Effect_Ref_modifyImpl", [ cb, ref ] -> Just { kind: "modifyImpl", fnPrefix: refPrefix, cb, ref }
    "Control_Monad_ST_Internal_modifyImpl", [ cb, ref ] -> Just { kind: "modifyImpl", fnPrefix: stPrefix, cb, ref }
    _, _ -> Nothing

hoistLoopAsciiStrs
  :: String
  -> ReuseContext
  -> Map.Map String ExprType
  -> Set.Set String
  -> NeutralExpr
  -> { decls :: String, reuse :: ReuseContext }
hoistLoopAsciiStrs currentMod reuseContext loopBound varyingVars rootBody =
  let
    identOf mbId lvl = case mbId of
      Just (Ident n) -> sanitizeIdent n
      Nothing -> "lvl_" <> show (unwrap lvl)
    collect e@(NeutralExpr syn) =
      let fromOpt = case matchFusedOptCall currentMod e of
            Just (OptCharAt _ sExpr) -> case localVarName sExpr of
              Just nm -> { strs: Set.singleton nm, shadowed: Set.empty }
              Nothing -> { strs: Set.empty, shadowed: Set.empty }
            _ -> { strs: Set.empty, shadowed: Set.empty }
          merge a b = { strs: Set.union a.strs b.strs, shadowed: Set.union a.shadowed b.shadowed }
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
            _ -> Array.foldl (\acc ch -> merge acc (collect ch)) { strs: Set.empty, shadowed: Set.empty } (exprChildren e)
      in merge fromOpt childRes
    info = collect rootBody
    isDirectPursStr nm =
      not (Set.member nm reuseContext.borrowedStrVars)
        && not (Set.member nm reuseContext.stackStrVars)
        && not (Map.member nm reuseContext.packedStr7Vars)
        && not (Set.member nm reuseContext.stackStrAccParams)
        && not (Map.member nm reuseContext.unboxedVars)
        && map unwrapType (Map.lookup nm loopBound) == Just String
    eligible = Array.filter (\nm ->
      not (Set.member nm varyingVars)
        && not (Set.member nm info.shadowed)
        && not (Map.member nm reuseContext.knownAsciiStrVars)
        && (Set.member nm reuseContext.borrowedStrVars || Set.member nm reuseContext.stackStrVars || isDirectPursStr nm)
    ) (Array.fromFoldable info.strs)
  in if Array.null eligible then { decls: "", reuse: reuseContext }
     else
       let entries = map (\nm -> Tuple nm ("__purust_ascii_" <> nm)) eligible
           asciiCall nm = if isDirectPursStr nm then ".is_ascii_fast()" else ".is_ascii()"
           decls = String.joinWith "" (map (\(Tuple nm av) -> "let " <> av <> ": bool = (" <> nm <> ")" <> asciiCall nm <> ";\n        ") entries)
       in { decls, reuse: reuseContext { knownAsciiStrVars = Map.union (Map.fromFoldable entries) reuseContext.knownAsciiStrVars } }

expandLocalFnCaptures
  :: forall r
   . Map String { captures :: Array String | r }
  -> Set String
  -> Set String
expandLocalFnCaptures localFns = go 0
  where
  go depth s
    | depth > 16 = s
    | otherwise =
        let expanded = Array.foldl (\acc v -> case Map.lookup v localFns of
              Just info -> Set.union acc (Set.fromFoldable info.captures)
              Nothing -> Set.insert v acc) Set.empty (Array.fromFoldable s)
        in if expanded == s then s else go (depth + 1) expanded

bodyMayThrowWith :: String -> Set String -> NeutralExpr -> Boolean
bodyMayThrowWith currentMod safeNames = go
  where
  isSafeName nm =
    Set.member nm safeNames
      || SCU.take 26 nm == "Control_Monad_ST_Internal_"
      || SCU.take 11 nm == "Effect_Ref_"
      || SCU.take 14 nm == "Data_Array_ST_"
      || SCU.take 18 nm == "Foreign_Object_ST_"
      || nm == "Foreign_Object__copyST"
      || nm == "Foreign_Object_thawST"
      || nm == "Foreign_Object_freezeST"
  go expr = case stripCodegenWrappers expr of
    NeutralExpr (EffectPure _) -> false
    NeutralExpr (PrimEffect _) -> false
    NeutralExpr (EffectDefer inner) -> go inner
    NeutralExpr (EffectBind _ _ v b) -> go v || go b
    NeutralExpr (Let mbId lvl v b) ->
      let nm = case mbId of
            Just (Ident n) -> sanitizeIdent n
            Nothing -> "lvl_" <> show (unwrap lvl)
      in case stripEffectWrappers b of
        NeutralExpr (EffectBind _ _ ebVal ebCont)
          | localVarName (stripEffectWrappers ebVal) == Just nm
          , not (Set.member nm (freeVariables ebCont)) -> go v || go ebCont
        _ | localVarName b == Just nm -> go v
        _ -> go b
    NeutralExpr (LetRec _ _ b) -> go b
    NeutralExpr (Branch bs def) ->
      Array.any (\(Pair _ arm) -> go arm) (NonEmptyArray.toArray bs) || go def
    NeutralExpr (App fn args) ->
      let argsArr = NonEmptyArray.toArray args
          peelCbBody e = case stripCodegenWrappers e of
            NeutralExpr (Abs _ b) -> Just b
            NeutralExpr (Let _ _ _ b) -> peelCbBody b
            _ -> Nothing
      in case tailRecEffectCall currentMod fn argsArr of
        Just tr -> case peelCbBody tr.callback of
          Just cbBody -> go cbBody
          Nothing -> true
        Nothing -> case inlineEffectLoopCall currentMod fn argsArr of
          Just (InlineForLoop false _ _ b) -> case peelCbBody b of
            Just cbBody -> go cbBody
            Nothing -> true
          Just (InlineForeachLoop false _ b) -> case peelCbBody b of
            Just cbBody -> go cbBody
            Nothing -> true
          Just (InlineWhileLoop false c b) -> go c || go b
          _ -> case directCallName currentMod fn of
            Just nm -> not (isSafeName nm)
            Nothing -> case localVarName fn of
              Just nm -> not (Set.member nm safeNames)
              Nothing -> true
    NeutralExpr (UncurriedApp fn _) ->
      case localVarName fn of
        Just nm -> not (Set.member nm safeNames)
        Nothing -> true
    NeutralExpr (UncurriedEffectApp fn _) ->
      case directCallName currentMod fn of
        Just nm -> not (isSafeName nm)
        Nothing -> true
    NeutralExpr (Fail _) -> false
    _ -> true

-- | Capture-avoiding alpha-renaming of a binder `(mbId, lvl)` inside `body` to
-- | `newName`. Returns `Nothing` if `body` references an outer binding with the
-- | same sanitized name at a different de Bruijn level (or if `lvl == -1` with
-- | an anonymous binder), keeping substitution strictly sound.
alphaRenameLocal :: Maybe Ident -> Level -> String -> NeutralExpr -> Maybe NeutralExpr
alphaRenameLocal mbId lvl newName body =
  let
    oldName = case mbId of
      Just (Ident n) -> sanitizeIdent n
      Nothing -> "lvl_" <> show (unwrap lvl)
    bName mb l = case mb of
      Just (Ident n) -> sanitizeIdent n
      Nothing -> "lvl_" <> show (unwrap l)
    isSynth = lvl == Level (-1)
    hasNameClash (NeutralExpr syn) = case syn of
      Local mb l ->
        if isSynth then false
        else bName mb l == oldName && l /= lvl && l /= Level (-1)
      Let mb2 l2 v b ->
        hasNameClash v || (l2 /= lvl && bName mb2 l2 /= oldName && hasNameClash b)
      EffectBind mb2 l2 v b ->
        hasNameClash v || (l2 /= lvl && bName mb2 l2 /= oldName && hasNameClash b)
      Abs ps b ->
        not (Array.any (\p -> snd p == lvl || bName (fst p) (snd p) == oldName) (NonEmptyArray.toArray ps)) && hasNameClash b
      UncurriedAbs ps b ->
        not (Array.any (\p -> snd p == lvl || bName (fst p) (snd p) == oldName) ps) && hasNameClash b
      UncurriedEffectAbs ps b ->
        not (Array.any (\p -> snd p == lvl || bName (fst p) (snd p) == oldName) ps) && hasNameClash b
      LetRec l2 bs b ->
        l2 /= lvl
          && not (Array.any (\(Tuple (Ident n) _) -> sanitizeIdent n == oldName) (NonEmptyArray.toArray bs))
          && (Array.any (hasNameClash <<< snd) (NonEmptyArray.toArray bs) || hasNameClash b)
      _ -> Array.any hasNameClash (exprChildren (NeutralExpr syn))
    go (NeutralExpr syn) = NeutralExpr $ case syn of
      Local mb l ->
        if isSynth then
          if bName mb l == oldName then Local (Just (Ident newName)) l else syn
        else if l == lvl || (l == Level (-1) && bName mb l == oldName) then
          Local (Just (Ident newName)) lvl
        else syn
      Let mb2 l2 v b ->
        if l2 == lvl || bName mb2 l2 == oldName then Let mb2 l2 (go v) b
        else Let mb2 l2 (go v) (go b)
      EffectBind mb2 l2 v b ->
        if l2 == lvl || bName mb2 l2 == oldName then EffectBind mb2 l2 (go v) b
        else EffectBind mb2 l2 (go v) (go b)
      Abs ps b ->
        if Array.any (\p -> snd p == lvl || bName (fst p) (snd p) == oldName) (NonEmptyArray.toArray ps) then Abs ps b
        else Abs ps (go b)
      UncurriedAbs ps b ->
        if Array.any (\p -> snd p == lvl || bName (fst p) (snd p) == oldName) ps then UncurriedAbs ps b
        else UncurriedAbs ps (go b)
      UncurriedEffectAbs ps b ->
        if Array.any (\p -> snd p == lvl || bName (fst p) (snd p) == oldName) ps then UncurriedEffectAbs ps b
        else UncurriedEffectAbs ps (go b)
      LetRec l2 bs b ->
        if l2 == lvl || Array.any (\(Tuple (Ident n) _) -> sanitizeIdent n == oldName) (NonEmptyArray.toArray bs) then
          LetRec l2 bs b
        else LetRec l2 (map (\(Tuple n v) -> Tuple n (go v)) bs) (go b)
      _ -> map go syn
  in
    if (isSynth && mbId == Nothing) || hasNameClash body then Nothing
    else Just (go body)

-- | Capture-avoiding beta reduction for `App fn args` where `fn` is a `Let`,
-- | `Abs`, or `Branch` returning `Abs` (such as CPS-inlined `Either.bind` or
-- | `Maybe.bind` when PBO skips `DistApp` on non-trivial continuation lambdas).
-- | Pushing into `Branch` is allowed only when at most one arm consumes `args`
-- | (zero code duplication), or at most two arms consume trivial variable/scalar
-- | args. Pure unused args (such as discarded continuations in `Left e -> \_ -> Left e`)
-- | are dropped directly without allocating throwaway closures.
betaReduceApp
  :: String
  -> ReuseContext
  -> Maybe LoopContext
  -> Map.Map String ExprType
  -> Map.Map String (Array (Tuple String ExprType))
  -> Map.Map String ExprType
  -> NeutralExpr
  -> Array NeutralExpr
  -> Maybe NeutralExpr
betaReduceApp currentMod reuseContext mbLoop aritiesMap globalClassFields initBound fn argsArr =
  let
    canBeta = case stripCodegenWrappers fn of
      NeutralExpr (Let _ _ _ _) -> true
      NeutralExpr (Abs _ _) -> true
      NeutralExpr (Branch _ _) -> true
      _ -> false
    argsFree = Array.foldl (\s a -> Set.union s (freeVariables a)) Set.empty argsArr
    isBlockedName nm =
      nm /= "_"
        && (Set.member nm argsFree
          || Set.member nm reuseContext.borrowedStrVars
          || Set.member nm reuseContext.borrowedAdtVars
          || Set.member nm reuseContext.borrowedRcAdtVars
          || Map.member nm reuseContext.intSTArrVars
          || Map.member nm reuseContext.intRefVars
          || Map.member nm reuseContext.valRefVars
          || case mbLoop of
               Just l -> nm == l.name || Array.elem nm l.params
               Nothing -> false)
    freshBetaName baseNm usedSet =
      let go k =
            let cand = "__purust_b" <> show k <> "_" <> baseNm
            in if isBlockedName cand || Set.member cand usedSet then go (k + 1) else cand
      in go 0
    isTrivialBetaArg e = case stripCodegenWrappers e of
      NeutralExpr (Local _ _) -> true
      NeutralExpr (Var _) -> true
      NeutralExpr (Lit (LitInt _)) -> true
      NeutralExpr (Lit (LitNumber _)) -> true
      NeutralExpr (Lit (LitString _)) -> true
      NeutralExpr (Lit (LitChar _)) -> true
      NeutralExpr (Lit (LitBoolean _)) -> true
      NeutralExpr PrimUndefined -> true
      _ -> false
    isPureDiscardable e = isTrivialBetaArg e || case stripCodegenWrappers e of
      NeutralExpr (Abs _ _) -> true
      NeutralExpr (UncurriedAbs _ _) -> true
      NeutralExpr (UncurriedEffectAbs _ _) -> true
      NeutralExpr (CtorDef _ _ _ _) -> true
      _ -> false
    identOf mbId lvl = case mbId of
      Just (Ident n) -> sanitizeIdent n
      Nothing -> "lvl_" <> show (unwrap lvl)
    peelBeta curBound outerFnTy curFn =
      let nextOuterTy = case curFn of
            NeutralExpr (Typed t _) | unwrapType t /= Any -> t
            _ -> outerFnTy
      in case stripCodegenWrappers curFn of
        NeutralExpr (Let mbId lvl val inner) ->
          let lName = identOf mbId lvl
              vTy = inferTypeExpr currentMod aritiesMap globalClassFields curBound val
          in if not (isBlockedName lName) then
               map (\r -> r { expr = NeutralExpr (Let mbId lvl val r.expr) }) (peelBeta (Map.insert lName vTy curBound) nextOuterTy inner)
             else
               let used = Set.union (Map.keys curBound) (freeVariables inner)
                   fNm = freshBetaName lName used
               in do
                    inner' <- alphaRenameLocal mbId lvl fNm inner
                    r <- peelBeta (Map.insert fNm vTy curBound) nextOuterTy inner'
                    pure (r { expr = NeutralExpr (Let (Just (Ident fNm)) lvl val r.expr) })
        NeutralExpr (Abs params body) ->
          let paramArr = NonEmptyArray.toArray params
              pLen = Array.length paramArr
              paramNames = map (\(Tuple mbId lvl) -> identOf mbId lvl) paramArr
              nonWild = Array.filter (_ /= "_") paramNames
              okParams = pLen > 0
                && Array.length argsArr >= pLen
                && Array.length (Array.nub nonWild) == Array.length nonWild
          in if not okParams then Nothing
             else do
               ren <- Array.foldl (\mbAcc (Tuple (Tuple mbId lvl) pNm) -> do
                 acc <- mbAcc
                 if not (isBlockedName pNm) then
                   pure (acc { params = Array.snoc acc.params (Tuple mbId lvl) })
                 else do
                   let fNm = freshBetaName pNm acc.used
                   b' <- alphaRenameLocal mbId lvl fNm acc.body
                   pure { params: Array.snoc acc.params (Tuple (Just (Ident fNm)) lvl), body: b', used: Set.insert fNm acc.used }
               ) (Just { params: [], body, used: Set.union (Map.keys curBound) (freeVariables body) }) (Array.zip paramArr paramNames)
               let fnTy = inferTypeExpr currentMod aritiesMap globalClassFields curBound curFn
                   rawParamTys = extractAllArgTypes fnTy
                   paramTys = if Array.null rawParamTys then extractAllArgTypes nextOuterTy else rawParamTys
                   usedArgs = Array.take pLen argsArr
                   restArgs = Array.drop pLen argsArr
                   Tuple applied initKept = case NonEmptyArray.fromArray restArgs of
                     Just nea -> Tuple (NeutralExpr (App ren.body nea)) true
                     Nothing -> Tuple ren.body false
                   folded = Array.foldr (\(Tuple idx (Tuple (Tuple mbId lvl) arg)) acc ->
                     let pNm = identOf mbId lvl
                         isUnused = mbId == Just (Ident "_") || not (Set.member pNm (freeVariables acc.expr))
                     in if isUnused && isPureDiscardable arg then acc
                        else
                          let expTy = fromMaybe Any (Array.index paramTys idx)
                              argTy = inferTypeExpr currentMod aritiesMap globalClassFields curBound arg
                              needsHint = case stripCodegenWrappers arg of
                                NeutralExpr (Abs _ _) -> true
                                NeutralExpr (UncurriedAbs _ _) -> true
                                NeutralExpr (UncurriedEffectAbs _ _) -> true
                                NeutralExpr (Lit (LitRecord _)) -> true
                                _ -> case unwrapType argTy of
                                  Any -> true
                                  TypeVar _ -> true
                                  Record (Row _ (Just _)) -> true
                                  _ -> false
                              typedArg = case unwrapType expTy of
                                Any -> arg
                                TypeVar _ -> arg
                                _ | needsHint -> NeutralExpr (Typed expTy arg)
                                _ -> arg
                              boundExpr = case mbId of
                                Just (Ident "_") -> NeutralExpr (Let (Just (Ident "__purust_beta_discard")) (Level (-1)) typedArg acc.expr)
                                _ -> NeutralExpr (Let mbId lvl typedArg acc.expr)
                          in { expr: boundExpr, kept: true }
                   ) { expr: applied, kept: initKept } (Array.mapWithIndex Tuple (Array.zip ren.params usedArgs))
               pure { expr: folded.expr, usedArgs: if folded.kept then 1 else 0 }
        NeutralExpr (Branch branches def) ->
          let peelArm arm = case stripCodegenWrappers arm of
                NeutralExpr (Fail _) -> Just { expr: arm, usedArgs: 0 }
                _ -> peelBeta curBound nextOuterTy arm
          in do
            rBranches <- traverse (\(Pair c b) -> map (\rb -> { pair: Pair c rb.expr, usedArgs: rb.usedArgs }) (peelArm b)) branches
            rDef <- peelArm def
            let totalUses = Array.foldl (\acc r -> acc + r.usedArgs) rDef.usedArgs (NonEmptyArray.toArray rBranches)
                allowed = totalUses <= 1 || (totalUses <= 2 && Array.all isTrivialBetaArg argsArr)
            if allowed then
              Just { expr: NeutralExpr (Branch (map _.pair rBranches) rDef.expr), usedArgs: totalUses }
            else Nothing
        _ -> Nothing
  in if not canBeta then Nothing else map _.expr (peelBeta initBound Any fn)

-- Beta-apply top-level synthetic eta arguments directly into a singleton
-- `LetRec` helper (e.g. `let go = ... in go`, `let go = ... in go Nil`, or
-- `let go = ... in \x y -> ... go ...`) so `directSingletonLetRec` emits a
-- direct typed `fn` without allocating a `Thunk` or throwaway closure.
-- Branch-Eta Lifting for self-recursive top-level functions with
-- `prefixArity < totalArity` (e.g. `StateT`/`ExceptT` interpreters whose
-- branches each return a lambda `\s -> ...`). Pushes the trailing formal
-- parameters down to the branch leaves and flattens curried self-calls so
-- tail calls compile as a flat TCO `loop` with zero closure allocation.
