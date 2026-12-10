-- | Virtual-record SRA inlining, state-traverse inlining, and constructor-let simplification.
module Purust.CodeGen.Ir.SimplifyRecords
  ( inlineVirtualRecordLet
  , inlineSingleStateTraverseLet
  , simplifyCtorLets
  , simplifySingleTagSelfLet
  ) where

import Prelude
import Data.Array as Array
import Data.Array.NonEmpty as NonEmptyArray
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe)
import Data.Newtype (unwrap)
import Data.Set as Set
import Data.Traversable (traverse)
import Data.Tuple (Tuple(..))
import PureScript.Backend.Optimizer.CoreFn (Ident(..), Literal(..), Prop(..), Qualified(..))
import PureScript.Backend.Optimizer.Semantics (NeutralExpr(..))
import PureScript.Backend.Optimizer.Syntax (BackendAccessor(..), BackendOperator(..), BackendOperator1(..), BackendSyntax(..), Level(..), Pair(..))
import PureScript.Backend.Optimizer.Syntax as Syn
import Purust.CodeGen.Ir.Core (isStateIdAppExpr)
import Purust.CodeGen.TypeRepr (directCallName, freeVariables, inlineCtorBranchLet, localVarName, rewritePartialCalls, sanitizeIdent, stripCodegenWrappers)
import Purust.CodeGen.Types (ReuseContext, VirtualField(..), VirtualRecOp(..))

inlineVirtualRecordLet :: String -> String -> NeutralExpr -> NeutralExpr -> Maybe NeutralExpr
inlineVirtualRecordLet currentMod letName letVal body =
  let
    litStr e = case stripCodegenWrappers e of
      NeutralExpr (Lit (LitString s)) -> Just s
      _ -> Nothing
    peel e = case stripCodegenWrappers e of
      NeutralExpr (App fn args) -> case directCallName currentMod fn, NonEmptyArray.toArray args of
        Just "Record_Builder_copyRecord", [ base ] ->
          Just { base: Just base, ops: [] }
        Just "Record_Builder_unsafeInsert", [ kE, vE, inner ] | Just k <- litStr kE -> do
          p <- peel inner
          pure (p { ops = Array.snoc p.ops (VOpInsert k vE) })
        Just "Record_Builder_unsafeDelete", [ kE, inner ] | Just k <- litStr kE -> do
          p <- peel inner
          pure (p { ops = Array.snoc p.ops (VOpDelete k) })
        Just "Record_Builder_unsafeRename", [ fromE, toE, inner ] | Just fk <- litStr fromE, Just tk <- litStr toE -> do
          p <- peel inner
          pure (p { ops = Array.snoc p.ops (VOpRename fk tk) })
        Just "Record_Builder_unsafeModify", [ kE, fnE, inner ]
          | Just k <- litStr kE
          , NeutralExpr (Abs ps fBody) <- stripCodegenWrappers fnE
          , [ Tuple mbId lvl ] <- NonEmptyArray.toArray ps -> do
              p <- peel inner
              pure (p { ops = Array.snoc p.ops (VOpModify k mbId lvl fBody) })
        _, _ -> Nothing
      NeutralExpr (UncurriedApp fn args) -> case directCallName currentMod fn, args of
        Just "Record_Unsafe_Union_unsafeUnionFn", [ firstE, secondE ]
          | NeutralExpr (Lit (LitRecord props)) <- stripCodegenWrappers firstE -> do
              p <- peel secondE
              let insOps = map (\(Prop k v) -> VOpInsert k v) props
              pure (p { ops = p.ops <> insOps })
        _, _ -> Nothing
      NeutralExpr (Update inner props) ->
        let innerP = fromMaybe { base: Just inner, ops: [] } (peel inner)
            insOps = map (\(Prop k v) -> VOpInsert k v) props
        in Just (innerP { ops = innerP.ops <> insOps })
      _ -> Nothing
  in case peel letVal of
    Just { base: Just baseExpr, ops }
      | not (Array.null ops)
      , Just baseVar <- localVarName baseExpr
      , baseVar /= letName ->
          let
            step st op = case op of
              VOpInsert k v -> Just (st { fields = Map.insert k (VFExpr v) st.fields, deleted = Set.delete k st.deleted })
              VOpDelete k -> Just (st { fields = Map.delete k st.fields, deleted = Set.insert k st.deleted })
              VOpRename fk tk ->
                case Map.lookup fk st.fields of
                  Just vf -> Just (st { fields = Map.insert tk vf (Map.delete fk st.fields), deleted = Set.insert fk (Set.delete tk st.deleted) })
                  Nothing ->
                    if Set.member fk st.deleted then Nothing
                    else Just (st { fields = Map.insert tk (VFBaseProp fk) st.fields, deleted = Set.insert fk (Set.delete tk st.deleted) })
              VOpModify k mbId lvl fBody ->
                let prevExpr = case Map.lookup k st.fields of
                      Just (VFExpr e) -> Just e
                      Just (VFBaseProp origK) -> Just (NeutralExpr (Accessor baseExpr (GetProp origK)))
                      Nothing -> if Set.member k st.deleted then Nothing else Just (NeutralExpr (Accessor baseExpr (GetProp k)))
                in map (\pe -> st { fields = Map.insert k (VFExpr (NeutralExpr (Let mbId lvl pe fBody))) st.fields }) prevExpr
          in case Array.foldl (\mbSt op -> mbSt >>= flip step op) (Just { fields: Map.empty, deleted: Set.empty }) ops of
            Nothing -> Nothing
            Just resolved ->
              let
                -- Collect all VFExpr fields into Let bindings (skipping pure literals which inline cleanly)
                exprFields = Array.mapMaybe (\(Tuple k vf) -> case vf of
                  VFExpr e -> Just { key: k, expr: e, var: "__vr_" <> sanitizeIdent letName <> "_" <> sanitizeIdent k }
                  VFBaseProp _ -> Nothing
                ) (Map.toUnfoldable resolved.fields :: Array (Tuple String VirtualField))
                isPureLit e = case stripCodegenWrappers e of
                  NeutralExpr (Lit (LitInt _)) -> true
                  NeutralExpr (Lit (LitNumber _)) -> true
                  NeutralExpr (Lit (LitBoolean _)) -> true
                  NeutralExpr (Lit (LitChar _)) -> true
                  NeutralExpr (Lit (LitString _)) -> true
                  _ -> false
                letBindings = Array.mapWithIndex (\idx ef ->
                  { key: ef.key, expr: ef.expr, var: ef.var, lvl: Level (-850 - idx), isLit: isPureLit ef.expr }
                ) exprFields
                letMap = Map.fromFoldable (map (\b -> Tuple b.key b) letBindings)
                -- Rewrite all `Accessor (Local letName) (GetProp k)` in `body`; fail if `letName` escapes or `baseVar` is shadowed
                rewriteBody e@(NeutralExpr syn) = case syn of
                  Typed ty inner -> case stripCodegenWrappers inner of
                    NeutralExpr (Accessor b (GetProp k)) | localVarName b == Just letName ->
                      map (\rep -> NeutralExpr (Typed ty rep)) (lookupField k)
                    _ -> map (\i' -> NeutralExpr (Typed ty i')) (rewriteBody inner)
                  Syn.TypeApp inner t -> map (\i' -> NeutralExpr (Syn.TypeApp i' t)) (rewriteBody inner)
                  Accessor b (GetProp k) | localVarName b == Just letName -> lookupField k
                  Local mbId lvl ->
                    let nm = case mbId of
                          Just (Ident n) -> sanitizeIdent n
                          Nothing -> "lvl_" <> show (unwrap lvl)
                    in if nm == letName then Nothing else Just e
                  Var _ -> Just e
                  CtorDef _ _ _ _ -> Just e
                  PrimUndefined -> Just e
                  Fail _ -> Just e
                  Lit (LitArray xs) -> map (\xs' -> NeutralExpr (Lit (LitArray xs'))) (traverse rewriteBody xs)
                  Lit (LitRecord ps) -> map (\ps' -> NeutralExpr (Lit (LitRecord ps'))) (traverse (\(Prop k v) -> map (Prop k) (rewriteBody v)) ps)
                  Lit _ -> Just e
                  Accessor b acc -> map (\b' -> NeutralExpr (Accessor b' acc)) (rewriteBody b)
                  Update b ps -> (\b' ps' -> NeutralExpr (Update b' ps')) <$> rewriteBody b <*> traverse (\(Prop k v) -> map (Prop k) (rewriteBody v)) ps
                  App fn args -> (\f' as' -> NeutralExpr (App f' as')) <$> rewriteBody fn <*> traverse rewriteBody args
                  UncurriedApp fn args -> (\f' as' -> NeutralExpr (UncurriedApp f' as')) <$> rewriteBody fn <*> traverse rewriteBody args
                  UncurriedEffectApp fn args -> (\f' as' -> NeutralExpr (UncurriedEffectApp f' as')) <$> rewriteBody fn <*> traverse rewriteBody args
                  PrimOp (Op1 op1 a) -> map (\a' -> NeutralExpr (PrimOp (Op1 op1 a'))) (rewriteBody a)
                  PrimOp (Op2 op2 a b) -> (\a' b' -> NeutralExpr (PrimOp (Op2 op2 a' b'))) <$> rewriteBody a <*> rewriteBody b
                  CtorSaturated q ct tn cn fields -> map (\fs' -> NeutralExpr (CtorSaturated q ct tn cn fs')) (traverse (\(Tuple k v) -> map (Tuple k) (rewriteBody v)) fields)
                  Branch pairs def -> (\ps' d' -> NeutralExpr (Branch ps' d')) <$> traverse (\(Pair c b) -> Pair <$> rewriteBody c <*> rewriteBody b) pairs <*> rewriteBody def
                  Let lId lLvl lVal lBody ->
                    let nm = case lId of
                          Just (Ident n) -> sanitizeIdent n
                          Nothing -> "lvl_" <> show (unwrap lLvl)
                    in if nm == letName then map (\v' -> NeutralExpr (Let lId lLvl v' lBody)) (rewriteBody lVal)
                       else if nm == baseVar then
                         if Set.member letName (freeVariables lBody) then Nothing
                         else map (\v' -> NeutralExpr (Let lId lLvl v' lBody)) (rewriteBody lVal)
                       else (\v' b' -> NeutralExpr (Let lId lLvl v' b')) <$> rewriteBody lVal <*> rewriteBody lBody
                  _ -> if not (Set.member letName (freeVariables e)) then Just e else Nothing
                lookupField k = case Map.lookup k letMap of
                  Just b ->
                    if b.isLit then Just b.expr
                    else Just (NeutralExpr (Local (Just (Ident b.var)) b.lvl))
                  Nothing -> case Map.lookup k resolved.fields of
                    Just (VFBaseProp origK) -> Just (NeutralExpr (Accessor baseExpr (GetProp origK)))
                    Just (VFExpr e) -> Just e
                    Nothing ->
                      if Set.member k resolved.deleted then Nothing
                      else Just (NeutralExpr (Accessor baseExpr (GetProp k)))
              in case rewriteBody body of
                Nothing -> Nothing
                Just rwBody ->
                  let nonLitBinds = Array.filter (not <<< _.isLit) letBindings
                      wrapped = Array.foldr (\b acc -> NeutralExpr (Let (Just (Ident b.var)) b.lvl b.expr acc)) rwBody nonLitBinds
                  in Just wrapped
    _ -> Nothing

inlineSingleStateTraverseLet :: String -> ReuseContext -> String -> NeutralExpr -> NeutralExpr -> Maybe NeutralExpr
inlineSingleStateTraverseLet currentMod reuseContext letName letVal cont =
  case stripCodegenWrappers letVal of
    NeutralExpr (App head args)
      | NeutralExpr (Accessor dictBase (GetProp "traverse")) <- stripCodegenWrappers head
      , Just dictName <- directCallName currentMod dictBase
      , Map.member dictName reuseContext.localTraversables || dictName == "Data_Traversable_traversableArray"
      , [ appDict, fArg, xArg ] <- NonEmptyArray.toArray args
      , isStateIdAppExpr currentMod reuseContext appDict ->
          let pFvs = Set.unions [ freeVariables appDict, freeVariables fArg, freeVariables xArg ]
          in if Set.member letName pFvs then Nothing
             else case rewritePartialCalls 1 true letName pFvs head [ appDict, fArg, xArg ] cont of
               Just { count: 1, expr: rewritten } -> Just rewritten
               _ -> Nothing
    _ -> Nothing

-- | Bottom-up simplification of `Let` + tag-dispatch `Branch` trees before
-- | tail-call and borrow analyses on local recursive workers.
simplifyCtorLets :: Int -> NeutralExpr -> NeutralExpr
simplifyCtorLets depth e | depth <= 0 = e
simplifyCtorLets depth e@(NeutralExpr syn) = case syn of
  Typed ty inner -> NeutralExpr (Typed ty (simplifyCtorLets depth inner))
  Syn.TypeApp inner tys -> NeutralExpr (Syn.TypeApp (simplifyCtorLets depth inner) tys)
  Branch pairs def ->
    NeutralExpr (Branch (map (\(Pair c b) -> Pair c (simplifyCtorLets (depth - 1) b)) pairs) (simplifyCtorLets (depth - 1) def))
  Let mbId lvl v b ->
    let nm = case mbId of
          Just (Ident n) -> sanitizeIdent n
          Nothing -> "lvl_" <> show (unwrap lvl)
        v' = simplifyCtorLets (depth - 1) v
        b' = simplifyCtorLets (depth - 1) b
    in case inlineCtorBranchLet nm mbId lvl v' b' of
      Just fused -> simplifyCtorLets (depth - 1) fused
      Nothing -> NeutralExpr (Let mbId lvl v' b')
  _ -> e

-- | Single-constructor return-tag induction for a self-recursive worker:
-- | If every non-recursive return path of `f` constructs the same tag `T`,
-- | and every recursive call returns either directly or through an identity
-- | tag-check `let r = f(...) in if isTag T r then r else <returns T>`, then
-- | by induction `f` can never return any tag other than `T`. Rewriting the
-- | redundant check to direct `f(...)` unlocks tail-call loop optimization.
simplifySingleTagSelfLet :: String -> Int -> NeutralExpr -> NeutralExpr
simplifySingleTagSelfLet selfName arity root =
  let
    isSelfCall e = case stripCodegenWrappers e of
      NeutralExpr (App fn as) -> localVarName fn == Just selfName && NonEmptyArray.length as == arity
      NeutralExpr (UncurriedApp fn as) -> localVarName fn == Just selfName && Array.length as == arity
      _ -> false

    isIdentityCtorOf rName ctorNm e = case stripCodegenWrappers e of
      inner | localVarName inner == Just rName -> true
      NeutralExpr (CtorSaturated _ _ _ (Ident cn) fs)
        | cn == ctorNm && not (Array.null fs) ->
            Array.all (\(Tuple i (Tuple _ fVal)) -> case stripCodegenWrappers fVal of
              NeutralExpr (Accessor base (GetCtorField _ _ _ (Ident fCn) _ fIdx)) ->
                fCn == ctorNm && fIdx == i && localVarName base == Just rName
              _ -> false
            ) (Array.mapWithIndex Tuple fs)
      _ -> false

    -- Collect all non-recursive return tags; return Nothing if any leaf has an
    -- unknown/non-constructor tag or incompatible self-call wrapper.
    collectTags :: NeutralExpr -> Maybe (Set.Set String)
    collectTags e = case stripCodegenWrappers e of
      NeutralExpr (Fail _) -> Just Set.empty
      NeutralExpr (CtorSaturated _ _ _ (Ident cn) _) -> Just (Set.singleton cn)
      inner | isSelfCall inner -> Just Set.empty
      NeutralExpr (Branch pairs def) -> do
        pTags <- Array.foldl (\mbAcc (Pair _ arm) -> do
          acc <- mbAcc
          t <- collectTags arm
          pure (Set.union acc t)
        ) (Just Set.empty) (NonEmptyArray.toArray pairs)
        dTags <- collectTags def
        pure (Set.union pTags dTags)
      NeutralExpr (Let mbId lvl v b) ->
        let rName = case mbId of
              Just (Ident n) -> sanitizeIdent n
              Nothing -> "lvl_" <> show (unwrap lvl)
        in case stripCodegenWrappers b of
          NeutralExpr (Branch pairs def) -> do
            dTags <- collectTags def
            Array.foldl (\mbAcc (Pair cond arm) -> do
              acc <- mbAcc
              case stripCodegenWrappers cond of
                NeutralExpr (PrimOp (Op1 (OpIsTag (Qualified _ (Ident cn))) scrut))
                  | localVarName scrut == Just rName && isIdentityCtorOf rName cn arm ->
                      pure (Set.insert cn acc)
                _ -> do
                  t <- collectTags arm
                  pure (Set.union acc t)
            ) (Just dTags) (NonEmptyArray.toArray pairs)
          _ -> if isSelfCall v then Nothing else collectTags b
      _ -> Nothing

    rewriteTag tag e@(NeutralExpr syn) = case syn of
      Typed ty inner -> NeutralExpr (Typed ty (rewriteTag tag inner))
      Syn.TypeApp inner tys -> NeutralExpr (Syn.TypeApp (rewriteTag tag inner) tys)
      Branch pairs def ->
        NeutralExpr (Branch (map (\(Pair c b) -> Pair c (rewriteTag tag b)) pairs) (rewriteTag tag def))
      Let mbId lvl v b ->
        let rName = case mbId of
              Just (Ident n) -> sanitizeIdent n
              Nothing -> "lvl_" <> show (unwrap lvl)
        in if isSelfCall v then
             case stripCodegenWrappers b of
               NeutralExpr (Branch pairs _)
                 | Array.any (\(Pair cond arm) -> case stripCodegenWrappers cond of
                     NeutralExpr (PrimOp (Op1 (OpIsTag (Qualified _ (Ident cn))) scrut)) ->
                       cn == tag && localVarName scrut == Just rName && isIdentityCtorOf rName tag arm
                     _ -> false
                   ) (NonEmptyArray.toArray pairs) -> v
               _ -> NeutralExpr (Let mbId lvl v (rewriteTag tag b))
           else NeutralExpr (Let mbId lvl v (rewriteTag tag b))
      _ -> e
  in case collectTags root of
    Just tags -> case Array.fromFoldable tags of
      [ singleTag ] -> rewriteTag singleTag root
      _ -> root
    Nothing -> root

-- | Extract the body of `Data.Lazy.defer (\_ -> body)` when the Unit parameter
-- | is unused (also peeling outer `Let`s that do not capture `extraArgs`).
