-- | Local non-escaping ST/Effect helper inlining and alpha-renaming utilities.
module Purust.CodeGen.Ir.EffInlineLets
  ( stripEffectWrappers
  , tailRecEffectCall
  , freshenAllBinders
  , isKnownEffActionName
  , isGuaranteedEffValBody
  , inlineLocalNonEscapingEffectLets
  ) where

import Prelude

import Control.Alternative (guard)
import Data.Array as Array
import Data.Array.NonEmpty as NonEmptyArray
import Data.Map as Map
import Data.Maybe (Maybe(..), isJust, maybe)
import Data.Newtype (unwrap)
import Data.Set as Set
import Data.Traversable (traverse)
import Data.Tuple (Tuple(..))
import PureScript.Backend.Optimizer.CoreFn (Ident(..), Literal(..))
import PureScript.Backend.Optimizer.Semantics (NeutralExpr(..))
import PureScript.Backend.Optimizer.Syntax (BackendAccessor(..), BackendSyntax(..), Level(..), Pair(..))
import PureScript.Backend.Optimizer.Syntax as Syn
import Purust.CodeGen.Ir.Core (exprSizeWithin, isKnownMonadRec, substLocalVar)
import Purust.CodeGen.TypeRepr (directCallName, freeVariables, localVarName, sanitizeIdent, stripCodegenWrappers)

stripEffectWrappers :: NeutralExpr -> NeutralExpr
stripEffectWrappers e@(NeutralExpr syntax) = case syntax of
  EffectDefer inner -> stripEffectWrappers inner
  Typed _ inner -> stripEffectWrappers inner
  Syn.TypeApp inner _ -> stripEffectWrappers inner
  _ -> e

tailRecEffectCall :: String -> NeutralExpr -> Array NeutralExpr -> Maybe { callback :: NeutralExpr, seed :: NeutralExpr }
tailRecEffectCall currentMod fn args = case stripCodegenWrappers fn, args of
  NeutralExpr (Accessor dict (GetProp "tailRecM")), [ callback, seed ]
    | isKnownMonadRec currentMod dict -> Just { callback, seed }
  _, [ dict, callback, seed ]
    | directCallName currentMod fn == Just "Control_Monad_Rec_Class_tailRecM"
    , isKnownMonadRec currentMod dict -> Just { callback, seed }
  _, _ -> Nothing

-- | Alpha-rename all local binders inside an expression with `prefix` while
-- | applying an initial `renameMap` (e.g. for parameter substitution).
freshenAllBinders :: String -> Map.Map String String -> NeutralExpr -> NeutralExpr
freshenAllBinders prefix = go
  where
  identOf mbId lvl = case mbId of
    Just (Ident n) -> sanitizeIdent n
    Nothing -> "lvl_" <> show (unwrap lvl)
  go renameMap e@(NeutralExpr syn) = case syn of
    Local mbId lvl ->
      let nm = identOf mbId lvl
      in case Map.lookup nm renameMap of
        Just fresh -> NeutralExpr (Local (Just (Ident fresh)) (Level (-971)))
        Nothing -> e
    Let mbId lvl v b ->
      let nm = identOf mbId lvl
      in if nm == "_" then NeutralExpr (Let mbId lvl (go renameMap v) (go renameMap b))
         else
           let fresh = prefix <> nm
           in NeutralExpr (Let (Just (Ident fresh)) (Level (-971)) (go renameMap v) (go (Map.insert nm fresh renameMap) b))
    EffectBind mbId lvl v b ->
      let nm = identOf mbId lvl
      in if nm == "_" then NeutralExpr (EffectBind mbId lvl (go renameMap v) (go renameMap b))
         else
           let fresh = prefix <> nm
           in NeutralExpr (EffectBind (Just (Ident fresh)) (Level (-971)) (go renameMap v) (go (Map.insert nm fresh renameMap) b))
    LetRec _ bs b ->
      let names = map (\(Tuple (Ident n) _) -> sanitizeIdent n) (NonEmptyArray.toArray bs)
          r' = Array.foldl (\m n -> Map.insert n (prefix <> n) m) renameMap names
          bs' = map (\(Tuple (Ident n) v) -> Tuple (Ident (prefix <> sanitizeIdent n)) (go r' v)) bs
      in NeutralExpr (LetRec (Level (-971)) bs' (go r' b))
    Abs ps b ->
      let psArr = NonEmptyArray.toArray ps
          r' = Array.foldl (\m (Tuple mId l) -> let n = identOf mId l in if n == "_" then m else Map.insert n (prefix <> n) m) renameMap psArr
          ps' = map (\(Tuple mId l) -> let n = identOf mId l in if n == "_" then Tuple mId l else Tuple (Just (Ident (prefix <> n))) (Level (-971))) ps
      in NeutralExpr (Abs ps' (go r' b))
    UncurriedAbs ps b ->
      let r' = Array.foldl (\m (Tuple mId l) -> let n = identOf mId l in if n == "_" then m else Map.insert n (prefix <> n) m) renameMap ps
          ps' = map (\(Tuple mId l) -> let n = identOf mId l in if n == "_" then Tuple mId l else Tuple (Just (Ident (prefix <> n))) (Level (-971))) ps
      in NeutralExpr (UncurriedAbs ps' (go r' b))
    UncurriedEffectAbs ps b ->
      let r' = Array.foldl (\m (Tuple mId l) -> let n = identOf mId l in if n == "_" then m else Map.insert n (prefix <> n) m) renameMap ps
          ps' = map (\(Tuple mId l) -> let n = identOf mId l in if n == "_" then Tuple mId l else Tuple (Just (Ident (prefix <> n))) (Level (-971))) ps
      in NeutralExpr (UncurriedEffectAbs ps' (go r' b))
    _ -> NeutralExpr (map (go renameMap) syn)

isKnownEffActionName :: String -> Boolean
isKnownEffActionName name =
  name == "Control_Monad_ST_Internal_for"
    || name == "Control_Monad_ST_Internal_while"
    || name == "Control_Monad_ST_Internal_until"
    || name == "Control_Monad_ST_Internal_foreach"
    || name == "Control_Monad_ST_Internal_new"
    || name == "Control_Monad_ST_Internal_read"
    || name == "Control_Monad_ST_Internal_write"
    || name == "Control_Monad_ST_Internal_modify"
    || name == "Control_Monad_ST_Internal_modify_"
    || name == "Control_Monad_ST_Internal_modifyImpl"
    || name == "Effect_forE"
    || name == "Effect_whileE"
    || name == "Effect_untilE"
    || name == "Effect_foreachE"
    || name == "Effect_Ref_new"
    || name == "Effect_Ref_read"
    || name == "Effect_Ref_write"
    || name == "Effect_Ref_modify"
    || name == "Effect_Ref_modify_"
    || name == "Effect_Ref_modifyImpl"
    || name == "Data_Array_ST_new"
    || name == "Data_Array_ST_poke"
    || name == "Data_Array_ST_peek"
    || name == "Data_Array_ST_Partial_poke"
    || name == "Data_Array_ST_Partial_peek"
    || name == "Data_Array_ST_push"
    || name == "Data_Array_ST_pop"
    || name == "Data_Array_ST_length"
    || name == "Data_Array_ST_thaw"
    || name == "Data_Array_ST_freeze"
    || name == "Data_Array_ST_unsafeFreeze"
    || name == "Data_Array_ST_unsafeThaw"

isGuaranteedEffValBody :: String -> Maybe { name :: String, arity :: Int } -> NeutralExpr -> Boolean
isGuaranteedEffValBody currentMod mbSelf = go
  where
  go (NeutralExpr syn) = case syn of
    EffectDefer _ -> true
    EffectBind _ _ _ _ -> true
    EffectPure _ -> true
    PrimEffect _ -> true
    UncurriedEffectApp _ _ -> true
    Typed _ inner -> go inner
    Syn.TypeApp inner _ -> go inner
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
      in maybe false isKnownEffActionName (directCallName currentMod fn)
        || isJust (tailRecEffectCall currentMod fn argsArr)
        || case mbSelf of
             Just s -> localVarName fn == Just s.name && Array.length argsArr == s.arity
             Nothing -> false
    UncurriedApp fn args -> case mbSelf of
      Just s -> localVarName fn == Just s.name && Array.length args == s.arity
      Nothing -> false
    Var _ -> directCallName currentMod (NeutralExpr syn) == Just "Data_Array_ST_new"
    _ -> false

-- | Inline small non-escaping local `Let` helpers returning `ST`/`Effect` inside
-- | an `ST.run` block before local `STArray`/`STRef` unboxing analyses run.
-- | Preserves call-by-value semantics via fresh alpha-renaming and `Let` bindings
-- | for non-trivial arguments.
inlineLocalNonEscapingEffectLets :: String -> NeutralExpr -> NeutralExpr
inlineLocalNonEscapingEffectLets currentMod = go 0 "0"
  where
  identOf mbId lvl = case mbId of
    Just (Ident n) -> sanitizeIdent n
    Nothing -> "lvl_" <> show (unwrap lvl)

  peelLambda acc e = case stripCodegenWrappers e of
    NeutralExpr (Abs ps inner) ->
      peelLambda (acc <> map (\(Tuple m l) -> identOf m l) (NonEmptyArray.toArray ps)) inner
    NeutralExpr (UncurriedAbs ps inner) ->
      peelLambda (acc <> map (\(Tuple m l) -> identOf m l) ps) inner
    other -> { params: acc, body: other }

  peelApp e = case stripCodegenWrappers e of
    NeutralExpr (App f as) ->
      let inner = peelApp f
      in { head: inner.head, args: inner.args <> NonEmptyArray.toArray as }
    NeutralExpr (UncurriedApp f as) ->
      { head: f, args: as }
    other -> { head: other, args: [] }

  bindEffFlat mbId lvl val cont = case stripCodegenWrappers val of
    NeutralExpr (EffectDefer inner) -> bindEffFlat mbId lvl inner cont
    NeutralExpr (UncurriedEffectAbs [] inner) -> bindEffFlat mbId lvl inner cont
    NeutralExpr (EffectPure pureVal) -> NeutralExpr (Let mbId lvl pureVal cont)
    NeutralExpr (EffectBind iMbId iLvl iVal iCont) ->
      NeutralExpr (EffectBind iMbId iLvl iVal (bindEffFlat mbId lvl iCont cont))
    NeutralExpr (Let lMbId lLvl lVal lBody) ->
      NeutralExpr (Let lMbId lLvl lVal (bindEffFlat mbId lvl lBody cont))
    _ -> NeutralExpr (EffectBind mbId lvl val cont)

  isLoopFnName nm =
    nm == "Control_Monad_ST_Internal_for"
      || nm == "Control_Monad_ST_Internal_while"
      || nm == "Control_Monad_ST_Internal_until"
      || nm == "Control_Monad_ST_Internal_foreach"
      || nm == "Effect_forE"
      || nm == "Effect_whileE"
      || nm == "Effect_untilE"
      || nm == "Effect_foreachE"

  descendEffBody f e@(NeutralExpr syn) = case syn of
    Typed ty inner -> map (\r -> r { expr = NeutralExpr (Typed ty r.expr) }) (descendEffBody f inner)
    Syn.TypeApp inner t -> map (\r -> r { expr = NeutralExpr (Syn.TypeApp r.expr t) }) (descendEffBody f inner)
    EffectDefer inner -> map (\r -> r { expr = NeutralExpr (EffectDefer r.expr) }) (descendEffBody f inner)
    UncurriedEffectAbs [] inner -> map (\r -> r { expr = NeutralExpr (UncurriedEffectAbs [] r.expr) }) (descendEffBody f inner)
    _ -> f e

  tryInlineLet tag fName val body =
    let
      lam = peelLambda [] val
      arity = Array.length lam.params
      valFvs = Set.delete fName (freeVariables val)
    in
      if fName == "_" || arity < 1 || arity > 6 || Set.member fName (freeVariables val)
        || not (isGuaranteedEffValBody currentMod Nothing lam.body)
        || not (exprSizeWithin 520 lam.body)
        || not (Set.member fName (freeVariables body))
      then Nothing
      else
        let
          maxCalls = if exprSizeWithin 260 lam.body then 8 else 2
          instantiate siteTag callArgs =
            let
              freshParams = Array.mapWithIndex (\i p ->
                Tuple p (if p == "_" then "_" else "__eff_ip_" <> siteTag <> "_" <> show i)
              ) lam.params
              initRename = Map.fromFoldable (Array.filter (\(Tuple p _) -> p /= "_") freshParams)
              freshBody = freshenAllBinders ("__eff_in_" <> siteTag <> "_") initRename lam.body
              applyParam (Tuple i (Tuple (Tuple p fp) argE)) acc =
                if p == "_" then
                  case stripCodegenWrappers argE of
                    NeutralExpr (Local _ _) -> acc
                    NeutralExpr (Lit (LitInt _)) -> acc
                    NeutralExpr (Lit (LitNumber _)) -> acc
                    NeutralExpr (Lit (LitBoolean _)) -> acc
                    NeutralExpr (Lit (LitChar _)) -> acc
                    _ -> NeutralExpr (Let (Just (Ident ("__eff_ig_" <> siteTag <> "_" <> show i))) (Level (-976)) argE acc)
                else
                  case stripCodegenWrappers argE of
                    NeutralExpr (Local _ _) -> substLocalVar fp argE acc
                    NeutralExpr (Lit (LitInt _)) -> substLocalVar fp argE acc
                    NeutralExpr (Lit (LitNumber _)) -> substLocalVar fp argE acc
                    NeutralExpr (Lit (LitBoolean _)) -> substLocalVar fp argE acc
                    NeutralExpr (Lit (LitChar _)) -> substLocalVar fp argE acc
                    _ ->
                      let argNm = "__eff_ia_" <> siteTag <> "_" <> show i
                          argLocal = NeutralExpr (Local (Just (Ident argNm)) (Level (-976)))
                      in NeutralExpr (Let (Just (Ident argNm)) (Level (-976)) argE (substLocalVar fp argLocal acc))
            in Array.foldr applyParam freshBody (Array.mapWithIndex Tuple (Array.zip freshParams callArgs))

          inlineEffBindTarget bName repl = goT
            where
            replFvs = freeVariables repl
            goT e@(NeutralExpr syn) =
              if not (Set.member bName (freeVariables e)) then Just { count: 0, expr: e }
              else case syn of
                Typed ty inner -> map (\r -> r { expr = NeutralExpr (Typed ty r.expr) }) (goT inner)
                Syn.TypeApp inner t -> map (\r -> r { expr = NeutralExpr (Syn.TypeApp r.expr t) }) (goT inner)
                EffectDefer inner -> map (\r -> r { expr = NeutralExpr (EffectDefer r.expr) }) (goT inner)
                UncurriedEffectAbs [] inner -> map (\r -> r { expr = NeutralExpr (UncurriedEffectAbs [] r.expr) }) (goT inner)
                EffectBind ebMbId ebLvl ebVal ebCont ->
                  let ebNm = identOf ebMbId ebLvl
                  in if localVarName (stripEffectWrappers ebVal) == Just bName && not (Set.member bName (freeVariables ebCont)) then
                       Just { count: 1, expr: bindEffFlat ebMbId ebLvl repl ebCont }
                     else do
                       rv <- goT ebVal
                       if ebNm == bName then Just { count: rv.count, expr: NeutralExpr (EffectBind ebMbId ebLvl rv.expr ebCont) }
                       else do
                         guard (not (Set.member ebNm replFvs && Set.member bName (freeVariables ebCont)))
                         rc <- goT ebCont
                         guard (rv.count + rc.count <= 1)
                         Just { count: rv.count + rc.count, expr: NeutralExpr (EffectBind ebMbId ebLvl rv.expr rc.expr) }
                Let lMbId lLvl lVal lBody ->
                  let lNm = identOf lMbId lLvl
                  in if Set.member bName (freeVariables lVal) then Nothing
                     else if lNm == bName then Just { count: 0, expr: e }
                     else do
                       guard (not (Set.member lNm replFvs))
                       rb <- goT lBody
                       Just { count: rb.count, expr: NeutralExpr (Let lMbId lLvl lVal rb.expr) }
                Branch bs def -> do
                  guard (not (Array.any (\(Pair c _) -> Set.member bName (freeVariables c)) (NonEmptyArray.toArray bs)))
                  rbs <- traverse (\(Pair c b) -> map (\r -> { c, r }) (goT b)) bs
                  rd <- goT def
                  let total = rd.count + Array.foldl (\s x -> s + x.r.count) 0 (NonEmptyArray.toArray rbs)
                  guard (total <= 1)
                  Just { count: total, expr: NeutralExpr (Branch (map (\x -> Pair x.c x.r.expr) rbs) rd.expr) }
                _ -> Nothing

          inlineIn siteTag e@(NeutralExpr syn) =
            if not (Set.member fName (freeVariables e)) then Just { count: 0, expr: e }
            else case peelApp e of
              pa | localVarName pa.head == Just fName && Array.length pa.args == arity -> do
                guard (not (Array.any (\a -> Set.member fName (freeVariables a)) pa.args))
                Just { count: 1, expr: instantiate siteTag pa.args }
              _ -> case syn of
                Typed ty inner -> map (\r -> r { expr = NeutralExpr (Typed ty r.expr) }) (inlineIn siteTag inner)
                Syn.TypeApp inner t -> map (\r -> r { expr = NeutralExpr (Syn.TypeApp r.expr t) }) (inlineIn siteTag inner)
                EffectDefer inner -> map (\r -> r { expr = NeutralExpr (EffectDefer r.expr) }) (inlineIn siteTag inner)
                UncurriedEffectAbs [] inner -> map (\r -> r { expr = NeutralExpr (UncurriedEffectAbs [] r.expr) }) (inlineIn siteTag inner)
                Let lMbId lLvl lVal lBody ->
                  let lNm = identOf lMbId lLvl
                  in case peelApp lVal of
                    pa | localVarName pa.head == Just fName && Array.length pa.args == arity -> do
                      guard (not (Array.any (\a -> Set.member fName (freeVariables a)) pa.args))
                      guard (lNm /= fName)
                      let inl = instantiate (siteTag <> "l") pa.args
                      case stripEffectWrappers lBody of
                        NeutralExpr (EffectBind ebMbId ebLvl ebVal ebCont)
                          | localVarName (stripEffectWrappers ebVal) == Just lNm
                          , not (Set.member lNm (freeVariables ebCont)) -> do
                              let ebNm = identOf ebMbId ebLvl
                              if ebNm == fName then
                                Just { count: 1, expr: bindEffFlat ebMbId ebLvl inl ebCont }
                              else do
                                guard (not (Set.member ebNm valFvs && Set.member fName (freeVariables ebCont)))
                                rc <- inlineIn (siteTag <> "c") ebCont
                                guard (1 + rc.count <= 8)
                                Just { count: 1 + rc.count, expr: bindEffFlat ebMbId ebLvl inl rc.expr }
                        _ | localVarName (stripEffectWrappers lBody) == Just lNm ->
                            Just { count: 1, expr: inl }
                        _ -> do
                          rt <- inlineEffBindTarget lNm inl lBody
                          guard (rt.count == 1)
                          rc <- inlineIn (siteTag <> "b") rt.expr
                          guard (1 + rc.count <= 8)
                          Just { count: 1 + rc.count, expr: rc.expr }
                    _ -> do
                      guard (not (Set.member fName (freeVariables lVal)))
                      if lNm == fName then Just { count: 0, expr: e }
                      else do
                        guard (not (Set.member lNm valFvs))
                        rb <- inlineIn (siteTag <> "b") lBody
                        Just { count: rb.count, expr: NeutralExpr (Let lMbId lLvl lVal rb.expr) }
                EffectBind ebMbId ebLvl ebVal ebCont ->
                  let ebNm = identOf ebMbId ebLvl
                  in case peelApp (stripEffectWrappers ebVal) of
                    pa | localVarName pa.head == Just fName && Array.length pa.args == arity -> do
                      guard (not (Array.any (\a -> Set.member fName (freeVariables a)) pa.args))
                      let inl = instantiate (siteTag <> "e") pa.args
                      if ebNm == fName then Just { count: 1, expr: bindEffFlat ebMbId ebLvl inl ebCont }
                      else do
                        guard (not (Set.member ebNm valFvs && Set.member fName (freeVariables ebCont)))
                        rc <- inlineIn (siteTag <> "c") ebCont
                        guard (1 + rc.count <= 8)
                        Just { count: 1 + rc.count, expr: bindEffFlat ebMbId ebLvl inl rc.expr }
                    _ -> do
                      rv <- inlineIn (siteTag <> "v") ebVal
                      if ebNm == fName then Just { count: rv.count, expr: NeutralExpr (EffectBind ebMbId ebLvl rv.expr ebCont) }
                      else do
                        guard (not (Set.member ebNm valFvs && Set.member fName (freeVariables ebCont)))
                        rc <- inlineIn (siteTag <> "c") ebCont
                        guard (rv.count + rc.count <= 8)
                        Just { count: rv.count + rc.count, expr: NeutralExpr (EffectBind ebMbId ebLvl rv.expr rc.expr) }
                Branch bs def -> do
                  guard (not (Array.any (\(Pair c _) -> Set.member fName (freeVariables c)) (NonEmptyArray.toArray bs)))
                  rbs <- traverse (\(Tuple i (Pair c b)) -> map (\r -> { c, r }) (inlineIn (siteTag <> "r" <> show i) b)) (NonEmptyArray.mapWithIndex Tuple bs)
                  rd <- inlineIn (siteTag <> "d") def
                  let total = rd.count + Array.foldl (\s x -> s + x.r.count) 0 (NonEmptyArray.toArray rbs)
                  guard (total <= 8)
                  Just { count: total, expr: NeutralExpr (Branch (map (\x -> Pair x.c x.r.expr) rbs) rd.expr) }
                LetRec lvl bs b -> do
                  let bsArr = NonEmptyArray.toArray bs
                  guard (not (Array.any (\(Tuple _ v) -> Set.member fName (freeVariables v)) bsArr))
                  if Array.any (\(Tuple (Ident n) _) -> sanitizeIdent n == fName) bsArr then
                    Just { count: 0, expr: e }
                  else do
                    guard (not (Array.any (\(Tuple (Ident n) _) -> Set.member (sanitizeIdent n) valFvs) bsArr))
                    rb <- inlineIn (siteTag <> "k") b
                    Just { count: rb.count, expr: NeutralExpr (LetRec lvl bs rb.expr) }
                App fn args ->
                  case directCallName currentMod fn, NonEmptyArray.toArray args of
                    Just nm, [ lo, hi, loopBody ]
                      | nm == "Control_Monad_ST_Internal_for" || nm == "Effect_forE" -> do
                          guard (not (Set.member fName (freeVariables lo)) && not (Set.member fName (freeVariables hi)))
                          rlb <- inlineLoopCb (siteTag <> "f") loopBody
                          newArgs <- NonEmptyArray.fromArray [ lo, hi, rlb.expr ]
                          Just { count: rlb.count, expr: NeutralExpr (App fn newArgs) }
                    Just nm, [ arrE, loopBody ]
                      | nm == "Control_Monad_ST_Internal_foreach" || nm == "Effect_foreachE" -> do
                          guard (not (Set.member fName (freeVariables arrE)))
                          rlb <- inlineLoopCb (siteTag <> "f") loopBody
                          newArgs <- NonEmptyArray.fromArray [ arrE, rlb.expr ]
                          Just { count: rlb.count, expr: NeutralExpr (App fn newArgs) }
                    Just nm, [ cond, loopBody ]
                      | nm == "Control_Monad_ST_Internal_while" || nm == "Effect_whileE" -> do
                          rc <- descendEffBody (inlineIn (siteTag <> "wc")) cond
                          rb <- descendEffBody (inlineIn (siteTag <> "wb")) loopBody
                          guard (rc.count + rb.count <= 8)
                          newArgs <- NonEmptyArray.fromArray [ rc.expr, rb.expr ]
                          Just { count: rc.count + rb.count, expr: NeutralExpr (App fn newArgs) }
                    Just nm, [ cond ]
                      | nm == "Control_Monad_ST_Internal_until" || nm == "Effect_untilE" -> do
                          rc <- descendEffBody (inlineIn (siteTag <> "u")) cond
                          Just { count: rc.count, expr: NeutralExpr (App fn (NonEmptyArray.singleton rc.expr)) }
                    _, _ -> Nothing
                _ -> Nothing

          inlineLoopCb siteTag cb = case cb of
            NeutralExpr (Typed ty inner) -> map (\r -> r { expr = NeutralExpr (Typed ty r.expr) }) (inlineLoopCb siteTag inner)
            NeutralExpr (Syn.TypeApp inner t) -> map (\r -> r { expr = NeutralExpr (Syn.TypeApp r.expr t) }) (inlineLoopCb siteTag inner)
            NeutralExpr (Abs ps inner) | [ Tuple pMbId pLvl ] <- NonEmptyArray.toArray ps ->
              let pNm = identOf pMbId pLvl
              in if pNm == fName then Just { count: 0, expr: cb }
                 else do
                   guard (not (Set.member pNm valFvs))
                   ri <- descendEffBody (inlineIn siteTag) inner
                   Just { count: ri.count, expr: NeutralExpr (Abs ps ri.expr) }
            _ -> Nothing
        in case inlineIn tag body of
          Just r | r.count >= 1 && r.count <= maxCalls -> Just r.expr
          _ -> Nothing

  go inlineDepth tag e@(NeutralExpr syn)
    | inlineDepth >= 8 = e
    | otherwise = case syn of
        Typed ty inner -> NeutralExpr (Typed ty (go inlineDepth tag inner))
        Syn.TypeApp inner t -> NeutralExpr (Syn.TypeApp (go inlineDepth tag inner) t)
        EffectDefer inner -> NeutralExpr (EffectDefer (go inlineDepth tag inner))
        UncurriedEffectAbs [] inner -> NeutralExpr (UncurriedEffectAbs [] (go inlineDepth tag inner))
        Let mbId lvl val body ->
          let fName = identOf mbId lvl
          in case tryInlineLet (tag <> "i") fName val body of
            Just rewritten -> go (inlineDepth + 1) (tag <> "n") rewritten
            Nothing -> NeutralExpr (Let mbId lvl val (go inlineDepth (tag <> "b") body))
        EffectBind mbId lvl val cont ->
          NeutralExpr (EffectBind mbId lvl (go inlineDepth (tag <> "v") val) (go inlineDepth (tag <> "c") cont))
        Branch bs def ->
          NeutralExpr (Branch (NonEmptyArray.mapWithIndex (\i (Pair c b) -> Pair c (go inlineDepth (tag <> "r" <> show i) b)) bs) (go inlineDepth (tag <> "d") def))
        LetRec lvl bs body ->
          NeutralExpr (LetRec lvl bs (go inlineDepth (tag <> "k") body))
        App fn args ->
          case directCallName currentMod fn, NonEmptyArray.toArray args of
            Just nm, [ lo, hi, loopBody ] | isLoopFnName nm && (nm == "Control_Monad_ST_Internal_for" || nm == "Effect_forE") ->
              let lb' = goLoopCb inlineDepth (tag <> "f") loopBody
              in case NonEmptyArray.fromArray [ lo, hi, lb' ] of
                Just ne -> NeutralExpr (App fn ne)
                Nothing -> e
            Just nm, [ arrE, loopBody ] | isLoopFnName nm && (nm == "Control_Monad_ST_Internal_foreach" || nm == "Effect_foreachE") ->
              let lb' = goLoopCb inlineDepth (tag <> "f") loopBody
              in case NonEmptyArray.fromArray [ arrE, lb' ] of
                Just ne -> NeutralExpr (App fn ne)
                Nothing -> e
            Just nm, [ cond, loopBody ] | isLoopFnName nm && (nm == "Control_Monad_ST_Internal_while" || nm == "Effect_whileE") ->
              let c' = go inlineDepth (tag <> "wc") cond
                  b' = go inlineDepth (tag <> "wb") loopBody
              in case NonEmptyArray.fromArray [ c', b' ] of
                Just ne -> NeutralExpr (App fn ne)
                Nothing -> e
            Just nm, [ cond ] | isLoopFnName nm && (nm == "Control_Monad_ST_Internal_until" || nm == "Effect_untilE") ->
              NeutralExpr (App fn (NonEmptyArray.singleton (go inlineDepth (tag <> "u") cond)))
            _, _ -> e
        _ -> e

  goLoopCb inlineDepth tag cb = case cb of
    NeutralExpr (Typed ty inner) -> NeutralExpr (Typed ty (goLoopCb inlineDepth tag inner))
    NeutralExpr (Syn.TypeApp inner t) -> NeutralExpr (Syn.TypeApp (goLoopCb inlineDepth tag inner) t)
    NeutralExpr (Abs ps inner) -> NeutralExpr (Abs ps (go inlineDepth tag inner))
    _ -> cb
