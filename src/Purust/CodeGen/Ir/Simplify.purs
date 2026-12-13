-- | Pre-emission IR simplification helpers (effect loops, ASCII hoisting, throw checks) and re-export hub.
module Purust.CodeGen.Ir.Simplify
  ( inlineEffectLoopCall
  , inlineRefModifyCall
  , hoistLoopAsciiStrs
  , expandLocalFnCaptures
  , bodyMayThrowWith
  , alphaRenameLocal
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
import Data.Maybe (Maybe(..))
import Data.Newtype (unwrap)
import Data.Set (Set)
import Data.Set as Set
import Data.String as String
import Data.String.CodeUnits as SCU
import Data.Tuple (Tuple(..), fst, snd)
import PureScript.Backend.Optimizer.CoreFn (ExprType(..), Ident(..))
import PureScript.Backend.Optimizer.Semantics (NeutralExpr(..))
import PureScript.Backend.Optimizer.Syntax (BackendSyntax(..), Level(..), Pair(..))
import Purust.CodeGen.Ir.Analysis (matchFusedOptCall, stripEffectWrappers, tailRecEffectCall)
import Purust.CodeGen.Ir.SimplifyBranches (detectBoxedAdtSwitch, hoistBranchCtorFields, rewriteDeadRecordBaseAccesses) as SimplifyBranchesReExport
import Purust.CodeGen.Ir.SimplifyLazy (extractInlineLazyDeferBody, inlineLocalCtorHelperLet, inlineSingleUseLazyLet, rewriteLazyDictApp, rewriteLazyForceApp, simplifyEffectBindCtorProj) as SimplifyLazyReExport
import Purust.CodeGen.Ir.SimplifyRecords (inlineSingleStateTraverseLet, inlineVirtualRecordLet, simplifyCtorLets, simplifySingleTagSelfLet) as SimplifyRecordsReExport
import Purust.CodeGen.Ir.SimplifyWorkers (tryBranchEtaLift, tryCurriedEffectWorker) as SimplifyWorkersReExport
import Purust.CodeGen.TypeRepr (directCallName, exprChildren, freeVariables, localVarName, sanitizeIdent, stripCodegenWrappers, unwrapType)
import Purust.CodeGen.Types (FusedOptCall(..), InlineEffectLoop(..), ReuseContext)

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
    eligible = Array.filter (\nm ->
      not (Set.member nm varyingVars)
        && not (Set.member nm info.shadowed)
        && not (Map.member nm reuseContext.knownAsciiStrVars)
        && (Set.member nm reuseContext.borrowedStrVars || map unwrapType (Map.lookup nm loopBound) == Just String)
    ) (Array.fromFoldable info.strs)
  in if Array.null eligible then { decls: "", reuse: reuseContext }
     else
       let entries = map (\nm -> Tuple nm ("__purust_ascii_" <> nm)) eligible
           decls = String.joinWith "" (map (\(Tuple nm av) -> "let " <> av <> ": bool = (" <> nm <> ").is_ascii();\n        ") entries)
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

-- Beta-apply top-level synthetic eta arguments directly into a singleton
-- `LetRec` helper (e.g. `let go = ... in go`, `let go = ... in go Nil`, or
-- `let go = ... in \x y -> ... go ...`) so `directSingletonLetRec` emits a
-- direct typed `fn` without allocating a `Thunk` or throwaway closure.
-- Branch-Eta Lifting for self-recursive top-level functions with
-- `prefixArity < totalArity` (e.g. `StateT`/`ExceptT` interpreters whose
-- branches each return a lambda `\s -> ...`). Pushes the trailing formal
-- parameters down to the branch leaves and flattens curried self-calls so
-- tail calls compile as a flat TCO `loop` with zero closure allocation.
