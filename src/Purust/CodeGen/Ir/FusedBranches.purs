-- | Branch-fusion extractors for `Maybe` peeks, `Either` try blocks, and failure-constructor checks.
module Purust.CodeGen.Ir.FusedBranches
  ( replaceJustField
  , extractFusedPeekBranch
  , replaceEitherField
  , extractFusedTryBranch
  , allNonRecLeavesHaveCtor
  , canHitFailCtor
  , extractFusedPeekLet
  , extractFusedPeekBranchGuarded
  ) where

import Prelude
import Data.Array as Array
import Data.Array.NonEmpty as NonEmptyArray
import Data.Maybe (Maybe(..), fromMaybe)
import Data.Newtype (unwrap)
import Data.Set as Set
import Data.String as String
import Data.String.Pattern (Pattern(..), Replacement(..))
import Data.Traversable (traverse)
import Data.Tuple (Tuple(..))
import PureScript.Backend.Optimizer.CoreFn (Ident(..), Literal(..), ModuleName(..), ProperName(..), Prop(..), Qualified(..))
import PureScript.Backend.Optimizer.CoreFn as CoreFn
import PureScript.Backend.Optimizer.Semantics (NeutralExpr(..))
import PureScript.Backend.Optimizer.Syntax (BackendAccessor(..), BackendEffect(..), BackendOperator(..), BackendOperator1(..), BackendOperator2(..), BackendSyntax(..), Level(..), Pair(..))
import PureScript.Backend.Optimizer.Syntax as Syn
import Purust.CodeGen.Ir.Core (exprSizeWithin, isEitherTagTest, isMaybeTagTest)
import Purust.CodeGen.TypeRepr (exprMentionsVar, getTyPrefix, localVarName, sanitizeIdent, stripCodegenWrappers)

replaceJustField :: String -> String -> NeutralExpr -> Maybe NeutralExpr
replaceJustField targetVar replacementVar = go
  where
  identNameOf mbId lvl = case mbId of
    Just (Ident n) -> sanitizeIdent n
    Nothing -> "lvl_" <> show (unwrap lvl)

  go (NeutralExpr syntax) = case syntax of
    Accessor base (GetCtorField _ _ (ProperName "Maybe") (Ident "Just") _ 0)
      | localVarName base == Just targetVar ->
          Just (NeutralExpr (Local (Just (Ident replacementVar)) (Level (-1))))
    Local mbId lvl ->
      if identNameOf mbId lvl == targetVar then Nothing
      else Just (NeutralExpr (Local mbId lvl))
    Var q -> Just (NeutralExpr (Var q))
    Lit lit -> case lit of
      LitArray xs -> NeutralExpr <<< Lit <<< LitArray <$> traverse go xs
      LitRecord ps -> NeutralExpr <<< Lit <<< LitRecord <$> traverse (\(Prop k v) -> Prop k <$> go v) ps
      _ -> Just (NeutralExpr (Lit lit))
    App fn args -> (\f as -> NeutralExpr (App f as)) <$> go fn <*> traverse go args
    UncurriedApp fn args -> (\f as -> NeutralExpr (UncurriedApp f as)) <$> go fn <*> traverse go args
    UncurriedEffectApp fn args -> (\f as -> NeutralExpr (UncurriedEffectApp f as)) <$> go fn <*> traverse go args
    Accessor base acc -> (\b -> NeutralExpr (Accessor b acc)) <$> go base
    Update base props -> (\b ps -> NeutralExpr (Update b ps)) <$> go base <*> traverse (\(Prop k v) -> Prop k <$> go v) props
    CtorSaturated q ct tn cn fields ->
      (\fs -> NeutralExpr (CtorSaturated q ct tn cn fs)) <$> traverse (\(Tuple k v) -> Tuple k <$> go v) fields
    CtorDef ct tn cn fields -> Just (NeutralExpr (CtorDef ct tn cn fields))
    PrimOp op -> case op of
      Op1 op1 a -> (\a' -> NeutralExpr (PrimOp (Op1 op1 a'))) <$> go a
      Op2 op2 a b -> (\a' b' -> NeutralExpr (PrimOp (Op2 op2 a' b'))) <$> go a <*> go b
    PrimEffect eff -> case eff of
      EffectRefNew a -> (\a' -> NeutralExpr (PrimEffect (EffectRefNew a'))) <$> go a
      EffectRefRead a -> (\a' -> NeutralExpr (PrimEffect (EffectRefRead a'))) <$> go a
      EffectRefWrite a b -> (\a' b' -> NeutralExpr (PrimEffect (EffectRefWrite a' b'))) <$> go a <*> go b
    PrimUndefined -> Just (NeutralExpr PrimUndefined)
    Branch branches def ->
      (\bs d -> NeutralExpr (Branch bs d)) <$> traverse (\(Pair c b) -> Pair <$> go c <*> go b) branches <*> go def
    Fail msg -> Just (NeutralExpr (Fail msg))
    Typed ty inner -> NeutralExpr <<< Typed ty <$> go inner
    Syn.TypeApp inner tys -> (\i -> NeutralExpr (Syn.TypeApp i tys)) <$> go inner
    EffectDefer inner -> NeutralExpr <<< EffectDefer <$> go inner
    EffectPure inner -> NeutralExpr <<< EffectPure <$> go inner
    EffectBind mbId lvl v b -> do
      v' <- go v
      let bName = identNameOf mbId lvl
      b' <- if bName == targetVar then Just b else go b
      pure (NeutralExpr (EffectBind mbId lvl v' b'))
    Let mbId lvl v b -> do
      v' <- go v
      let bName = identNameOf mbId lvl
      b' <- if bName == targetVar then Just b else go b
      pure (NeutralExpr (Let mbId lvl v' b'))
    LetRec lvl binds b ->
      if Array.any (\(Tuple (Ident n) _) -> sanitizeIdent n == targetVar) (NonEmptyArray.toArray binds) then
        Just (NeutralExpr (LetRec lvl binds b))
      else
        (\bs b' -> NeutralExpr (LetRec lvl bs b')) <$> traverse (\(Tuple i v) -> Tuple i <$> go v) binds <*> go b
    Abs params b ->
      if Array.any (\(Tuple mbId lvl) -> identNameOf mbId lvl == targetVar) (NonEmptyArray.toArray params) then
        Just (NeutralExpr (Abs params b))
      else NeutralExpr <<< Abs params <$> go b
    UncurriedAbs params b ->
      if Array.any (\(Tuple mbId lvl) -> identNameOf mbId lvl == targetVar) params then
        Just (NeutralExpr (UncurriedAbs params b))
      else NeutralExpr <<< UncurriedAbs params <$> go b
    UncurriedEffectAbs params b ->
      if Array.any (\(Tuple mbId lvl) -> identNameOf mbId lvl == targetVar) params then
        Just (NeutralExpr (UncurriedEffectAbs params b))
      else NeutralExpr <<< UncurriedEffectAbs params <$> go b

extractFusedPeekBranch :: String -> String -> NeutralExpr -> Maybe { justArm :: NeutralExpr, nothingArm :: NeutralExpr }
extractFusedPeekBranch bName fieldVar cont =
  let
    nothingCtor = NeutralExpr (CtorSaturated (Qualified (Just (ModuleName "Data.Maybe")) (Ident "Nothing")) CoreFn.SumType (ProperName "Maybe") (Ident "Nothing") [])
    resolveNothingArm arm =
      if not (exprMentionsVar bName arm) then Just arm
      else if localVarName arm == Just bName then Just nothingCtor
      else Nothing
  in case stripCodegenWrappers cont of
  NeutralExpr (EffectPure inner) ->
    map (\r -> { justArm: NeutralExpr (EffectPure r.justArm), nothingArm: NeutralExpr (EffectPure r.nothingArm) })
      (extractFusedPeekBranch bName fieldVar inner)
  NeutralExpr (Branch branches def) -> case NonEmptyArray.toArray branches of
    [ Pair c1 a1, Pair c2 a2 ]
      | isMaybeTagTest "Just" bName c1 && isMaybeTagTest "Nothing" bName c2 -> do
          justArm <- replaceJustField bName fieldVar a1
          nothingArm <- resolveNothingArm a2
          pure { justArm, nothingArm }
      | isMaybeTagTest "Nothing" bName c1 && isMaybeTagTest "Just" bName c2 -> do
          justArm <- replaceJustField bName fieldVar a2
          nothingArm <- resolveNothingArm a1
          pure { justArm, nothingArm }
    [ Pair c1 a1 ]
      | isMaybeTagTest "Just" bName c1 -> do
          justArm <- replaceJustField bName fieldVar a1
          nothingArm <- resolveNothingArm def
          pure { justArm, nothingArm }
      | isMaybeTagTest "Nothing" bName c1 -> do
          justArm <- replaceJustField bName fieldVar def
          nothingArm <- resolveNothingArm a1
          pure { justArm, nothingArm }
      | NeutralExpr (PrimOp (Op2 OpBooleanAnd tagTest guardCond)) <- stripCodegenWrappers c1
      , isMaybeTagTest "Just" bName tagTest
      , exprSizeWithin 32 def -> do
          guardRewritten <- replaceJustField bName fieldVar guardCond
          a1Rewritten <- replaceJustField bName fieldVar a1
          nothingArm <- resolveNothingArm def
          pure { justArm: NeutralExpr (Branch (NonEmptyArray.singleton (Pair guardRewritten a1Rewritten)) nothingArm), nothingArm }
    _ -> Nothing
  _ -> Nothing

replaceEitherField :: String -> String -> String -> NeutralExpr -> Maybe NeutralExpr
replaceEitherField ctorNm bName fieldVar = go
  where
  identOf mbId lvl = case mbId of
    Just (Ident n) -> sanitizeIdent n
    Nothing -> "lvl_" <> show (unwrap lvl)
  go e@(NeutralExpr syn)
    | not (exprMentionsVar bName e) = Just e
    | otherwise = case syn of
        Accessor subj (GetCtorField _ _ (ProperName "Either") (Ident cn) _ 0)
          | sanitizeIdent cn == ctorNm && localVarName subj == Just bName ->
              Just (NeutralExpr (Local (Just (Ident fieldVar)) (Level (-952))))
        Local mbId lvl
          | identOf mbId lvl == bName -> Nothing
          | otherwise -> Just e
        Typed ty inner -> map (NeutralExpr <<< Typed ty) (go inner)
        Syn.TypeApp inner t -> map (\i -> NeutralExpr (Syn.TypeApp i t)) (go inner)
        Accessor base acc -> map (\b -> NeutralExpr (Accessor b acc)) (go base)
        Update base props -> do
          b' <- go base
          ps' <- traverse (\(Prop k v) -> map (Prop k) (go v)) props
          pure (NeutralExpr (Update b' ps'))
        App fn args -> NeutralExpr <$> (App <$> go fn <*> traverse go args)
        UncurriedApp fn args -> NeutralExpr <$> (UncurriedApp <$> go fn <*> traverse go args)
        UncurriedEffectApp fn args -> NeutralExpr <$> (UncurriedEffectApp <$> go fn <*> traverse go args)
        CtorSaturated q ct tn cn fs ->
          map (NeutralExpr <<< CtorSaturated q ct tn cn) (traverse (\(Tuple k v) -> map (Tuple k) (go v)) fs)
        PrimOp (Op1 op a) -> map (\a' -> NeutralExpr (PrimOp (Op1 op a'))) (go a)
        PrimOp (Op2 op a b) -> (\a' b' -> NeutralExpr (PrimOp (Op2 op a' b'))) <$> go a <*> go b
        PrimEffect pe -> map (NeutralExpr <<< PrimEffect) (traverse go pe)
        Lit (LitArray xs) -> map (NeutralExpr <<< Lit <<< LitArray) (traverse go xs)
        Lit (LitRecord ps) -> map (NeutralExpr <<< Lit <<< LitRecord) (traverse (\(Prop k v) -> map (Prop k) (go v)) ps)
        Branch bs def -> do
          bs' <- traverse (\(Pair c b) -> Pair <$> go c <*> go b) bs
          def' <- go def
          pure (NeutralExpr (Branch bs' def'))
        Let mbId lvl v b -> do
          v' <- go v
          b' <- if identOf mbId lvl == bName then Just b else go b
          pure (NeutralExpr (Let mbId lvl v' b'))
        EffectBind mbId lvl v b -> do
          v' <- go v
          b' <- if identOf mbId lvl == bName then Just b else go b
          pure (NeutralExpr (EffectBind mbId lvl v' b'))
        EffectPure v -> map (NeutralExpr <<< EffectPure) (go v)
        EffectDefer v -> map (NeutralExpr <<< EffectDefer) (go v)
        Abs ps b ->
          if Array.any (\(Tuple m l) -> identOf m l == bName) (NonEmptyArray.toArray ps) then Just e
          else map (NeutralExpr <<< Abs ps) (go b)
        UncurriedAbs ps b ->
          if Array.any (\(Tuple m l) -> identOf m l == bName) ps then Just e
          else map (NeutralExpr <<< UncurriedAbs ps) (go b)
        UncurriedEffectAbs ps b ->
          if Array.any (\(Tuple m l) -> identOf m l == bName) ps then Just e
          else map (NeutralExpr <<< UncurriedEffectAbs ps) (go b)
        _ -> Nothing

extractFusedTryBranch :: String -> String -> String -> NeutralExpr -> Maybe { rightArm :: NeutralExpr, leftArm :: NeutralExpr }
extractFusedTryBranch bName rightVar leftVar cont = case stripCodegenWrappers cont of
  NeutralExpr (EffectPure inner) ->
    map (\r -> { rightArm: NeutralExpr (EffectPure r.rightArm), leftArm: NeutralExpr (EffectPure r.leftArm) })
      (extractFusedTryBranch bName rightVar leftVar inner)
  NeutralExpr (Branch branches def) -> case NonEmptyArray.toArray branches of
    [ Pair c1 a1, Pair c2 a2 ]
      | isEitherTagTest "Right" bName c1 && isEitherTagTest "Left" bName c2 -> do
          rightArm <- replaceEitherField "Right" bName rightVar a1
          leftArm <- replaceEitherField "Left" bName leftVar a2
          pure { rightArm, leftArm }
      | isEitherTagTest "Left" bName c1 && isEitherTagTest "Right" bName c2 -> do
          rightArm <- replaceEitherField "Right" bName rightVar a2
          leftArm <- replaceEitherField "Left" bName leftVar a1
          pure { rightArm, leftArm }
    [ Pair c1 a1 ]
      | isEitherTagTest "Right" bName c1 -> do
          rightArm <- replaceEitherField "Right" bName rightVar a1
          leftArm <- replaceEitherField "Left" bName leftVar def
          pure { rightArm, leftArm }
      | isEitherTagTest "Left" bName c1 -> do
          rightArm <- replaceEitherField "Right" bName rightVar def
          leftArm <- replaceEitherField "Left" bName leftVar a1
          pure { rightArm, leftArm }
    _ -> Nothing
  _ -> Nothing

allNonRecLeavesHaveCtor :: String -> String -> Int -> String -> NeutralExpr -> Boolean
allNonRecLeavesHaveCtor currentMod loopName loopArity okCtor = go Set.empty
  where
  okMod = if okCtor == "Right" then "Data_Either" else "Data_Maybe"
  modOf mbM = case mbM of
    Just (ModuleName mn) -> String.replaceAll (Pattern ".") (Replacement "_") mn
    Nothing -> currentMod
  isOkTagCond cond = case stripCodegenWrappers cond of
    NeutralExpr (PrimOp (Op1 (OpIsTag (Qualified mbM (Ident cn))) subj))
      | modOf mbM == okMod && sanitizeIdent cn == okCtor -> localVarName subj
    _ -> Nothing
  callee e = case stripCodegenWrappers e of
    NeutralExpr (Var q@(Qualified _ (Ident n))) -> Just (getTyPrefix currentMod q <> sanitizeIdent n)
    NeutralExpr (Local (Just (Ident n)) _) -> Just (sanitizeIdent n)
    _ -> Nothing
  go knownOk e = case stripCodegenWrappers e of
    NeutralExpr (CtorSaturated (Qualified mbM _) _ _ (Ident cn) _) ->
      modOf mbM == okMod && sanitizeIdent cn == okCtor
    NeutralExpr (Local _ _) -> case localVarName e of
      Just nm -> Set.member nm knownOk
      Nothing -> false
    NeutralExpr (App fn args) ->
      callee fn == Just loopName && NonEmptyArray.length args == loopArity
    NeutralExpr (UncurriedApp fn args) ->
      callee fn == Just loopName && Array.length args == loopArity
    NeutralExpr (Let mbId lvl _ b) ->
      let nm = fromMaybe ("lvl_" <> show (unwrap lvl)) (map (\(Ident n) -> sanitizeIdent n) mbId)
      in nm /= loopName && go (Set.delete nm knownOk) b
    NeutralExpr (Branch bs def) ->
      Array.all (\(Pair c b) ->
        let nextKnown = case isOkTagCond c of
              Just v -> Set.insert v knownOk
              Nothing -> knownOk
        in go nextKnown b
      ) (NonEmptyArray.toArray bs) && go knownOk def
    NeutralExpr (Fail _) -> true
    _ -> false

canHitFailCtor :: String -> NeutralExpr -> Boolean
canHitFailCtor failCtor = go
  where
  expectedMod = if failCtor == "Left" then "Data_Either" else "Data_Maybe"
  go e = case stripCodegenWrappers e of
    NeutralExpr (CtorSaturated (Qualified mbM _) _ _ (Ident cn) _) ->
      let m = case mbM of
            Just (ModuleName mn) -> String.replaceAll (Pattern ".") (Replacement "_") mn
            Nothing -> ""
      in (m == "" || m == expectedMod) && sanitizeIdent cn == failCtor
    NeutralExpr (App _ _) -> false
    NeutralExpr (UncurriedApp _ _) -> false
    NeutralExpr (Let _ _ _ b) -> go b
    NeutralExpr (Branch bs def) ->
      Array.any (\(Pair _ b) -> go b) (NonEmptyArray.toArray bs) || go def
    NeutralExpr (Fail _) -> false
    _ -> true

extractFusedPeekLet :: String -> String -> NeutralExpr -> Maybe { letName :: String, justVal :: NeutralExpr, nothingVal :: NeutralExpr, rest :: NeutralExpr }
extractFusedPeekLet bName fieldVar cont = case stripCodegenWrappers cont of
  NeutralExpr (Let lMbId lLvl lVal lBody) ->
    let letName = case lMbId of
          Just (Ident n) -> sanitizeIdent n
          Nothing -> "lvl_" <> show (unwrap lLvl)
    in if letName == bName || exprMentionsVar bName lBody then Nothing
       else map (\br -> { letName, justVal: br.justArm, nothingVal: br.nothingArm, rest: lBody })
              (extractFusedPeekBranch bName fieldVar lVal)
  _ -> Nothing

extractFusedPeekBranchGuarded :: String -> String -> NeutralExpr -> Maybe { guard :: Maybe NeutralExpr, justArm :: NeutralExpr, nothingArm :: NeutralExpr }
extractFusedPeekBranchGuarded bName fieldVar cont =
  case extractFusedPeekBranch bName fieldVar cont of
    Just r -> Just { guard: Nothing, justArm: r.justArm, nothingArm: r.nothingArm }
    Nothing ->
      let nothingCtor = NeutralExpr (CtorSaturated (Qualified (Just (ModuleName "Data.Maybe")) (Ident "Nothing")) CoreFn.SumType (ProperName "Maybe") (Ident "Nothing") [])
          resolveNothingArm arm =
            if not (exprMentionsVar bName arm) then Just arm
            else if localVarName arm == Just bName then Just nothingCtor
            else Nothing
      in case stripCodegenWrappers cont of
        NeutralExpr (Branch branches def) -> case NonEmptyArray.toArray branches of
          [ Pair c1 a1 ]
            | NeutralExpr (PrimOp (Op2 OpBooleanAnd tagTest guardCond)) <- stripCodegenWrappers c1
            , isMaybeTagTest "Just" bName tagTest -> do
                guardRewritten <- replaceJustField bName fieldVar guardCond
                a1Rewritten <- replaceJustField bName fieldVar a1
                nothingArm <- resolveNothingArm def
                pure { guard: Just guardRewritten, justArm: a1Rewritten, nothingArm }
          [ Pair c1 a1 ]
            | isMaybeTagTest "Nothing" bName c1
            , NeutralExpr (PrimOp (Op2 OpBooleanAnd tagTest guardCond)) <- stripCodegenWrappers def
            , isMaybeTagTest "Just" bName tagTest -> do
                guardRewritten <- replaceJustField bName fieldVar guardCond
                nothingArm <- resolveNothingArm a1
                pure { guard: Nothing, justArm: guardRewritten, nothingArm }
          _ -> Nothing
        _ -> Nothing
