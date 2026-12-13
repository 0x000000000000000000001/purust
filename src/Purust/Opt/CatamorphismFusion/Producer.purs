-- | Producer family discovery, pre-pass normalization, and fixpoint verification for catamorphism fusion.
module Purust.Opt.CatamorphismFusion.Producer
  ( buildFusionPlan
  ) where

import Prelude
import Control.Alternative (guard)
import Control.Monad.State (evalStateT, get)
import Data.Array as Array
import Data.Array.NonEmpty as NEA
import Data.Foldable (all, any, foldl)
import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (Maybe(..))
import Data.Newtype (unwrap)
import Data.Set (Set)
import Data.Set as Set
import Data.String as String
import Data.String.Pattern (Pattern(..), Replacement(..))
import Data.Traversable (traverse)
import Data.Tuple (Tuple(..), snd)
import PureScript.Backend.Optimizer.Convert (BackendModule)
import PureScript.Backend.Optimizer.CoreFn (ExprType(..), Ident(..), ModuleName, Qualified(..))
import PureScript.Backend.Optimizer.Semantics (NeutralExpr(..))
import PureScript.Backend.Optimizer.Syntax (BackendSyntax(Abs, App, EffectBind, EffectDefer, EffectPure, Let, LetRec, Local, PrimEffect, UncurriedAbs, UncurriedApp, UncurriedEffectAbs, UncurriedEffectApp, Var, Typed))
import PureScript.Backend.Optimizer.Syntax as Syn
import Purust.Analysis.LocalNames (renameLocals)
import Purust.CodeGen.Expr.CtorHelperExpand (expandLocalCtorHelpers)
import Purust.Opt.CatamorphismFusion.Analysis (CandidateInfo, Consumer, FusionPlan, ParamMode(..), Ref, Shape, VerifiedProducer, abstractions, annotation, application, arrow, buildWorkerFnType, hasTargetInspect, isLocal, isShapeProducerFnTypeWithUsage, isTrivialPureArg, maximumLevel, mentionsLevel, mentionsRef, mentionsShape, strip, typed)
import Purust.Opt.CatamorphismFusion.Rewrite (rewriteProducerTop)

freshWorkerIdent :: (String -> String) -> Set String -> Ident -> { worker :: Ident, reserved :: Set String }
freshWorkerIdent sanitize reserved orig =
  let
    base = "__purust_cata_" <> unwrap orig
    go n =
      let
        cand = if n == 0 then base else base <> "_" <> show n
        key = sanitize cand
      in
        if Set.member key reserved then go (n + 1)
        else { worker: Ident cand, reserved: Set.insert key reserved }
  in go 0

buildFusionPlan
  :: (String -> String)
  -> BackendModule
  -> Set String
  -> Array (Tuple Ident NeutralExpr)
  -> Consumer
  -> Maybe { plan :: FusionPlan, reserved :: Set String }
buildFusionPlan sanitize mod reserved0 allBindings consumer =
  let
    shape = consumer.shape
    modNameStr = String.replaceAll (Pattern ".") (Replacement "_") (unwrap mod.name)
    stripForAll (ForAll _ inner) = stripForAll inner
    stripForAll ty = ty
    localArities = Map.fromFoldable $ Array.mapMaybe
      (\(Tuple name e) -> map (\ty -> Tuple name (Array.length (arrow (stripForAll ty)).args)) (annotation e))
      allBindings
    rawCandidates0 = Array.mapMaybe
      (\(Tuple name expr0) -> do
        guard (name /= consumer.name && not (Map.member name mod.foreign))
        let expanded = expandLocalCtorHelpers modNameStr Map.empty Map.empty (renameLocals expr0)
        let expr = floatAbsOverLetRec (inlinePartialAppLets mod.name localArities expanded)
        ty <- annotation expr
        let lam = abstractions expr
        let sig = arrow ty
        let prefixLen = Array.length lam.args
        let arity = Array.length sig.args
        guard (prefixLen >= 1 && prefixLen <= arity)
        let
          usedPrefix = map (\ref -> mentionsRef ref lam.body) lam.args
          usedParams = usedPrefix <> Array.replicate (arity - prefixLen) true
        guard (isShapeProducerFnTypeWithUsage shape usedParams ty)
        guard (not (hasEffectSyntax expr))
        let
          usedArgTypes = Array.mapMaybe (\(Tuple t u) -> if u then Just t else Nothing) (Array.zip sig.args usedParams)
          directTransform = hasTargetInspect shape lam.body && any (mentionsShape shape) usedArgTypes && mentionsShape shape sig.result
          keptCandidate = Array.mapWithIndex
            (\i isUsed -> i >= prefixLen || isUsed || not (canStripParam mod.name allBindings name arity i))
            usedParams
          keptParams = if any identity keptCandidate then keptCandidate else Array.replicate arity true
        Just { name, origType: ty, argTypes: sig.args, usedParams, keptParams, retType: sig.result, directTransform, origExpr: expr })
      allBindings
    transformNames = propagateTransforms mod.name shape rawCandidates0
    rawCandidates = map
      (\c ->
        let
          isTransform = Set.member c.name transformNames
          paramModes = Array.zipWith
            (\ty isUsed ->
              if not isUsed || not (mentionsShape shape ty) then ParamKeep
              else if isTransform then ParamInput
              else ParamOutput)
            c.argTypes
            c.usedParams
          usedArgTypes = Array.mapMaybe (\(Tuple t u) -> if u then Just t else Nothing) (Array.zip c.argTypes c.usedParams)
          isEntry = mentionsShape shape c.retType && (isTransform || not (any (mentionsShape shape) usedArgTypes))
          workerType = buildWorkerFnType shape Int paramModes c.keptParams c.origType
        in
          { name: c.name
          , origType: c.origType
          , argTypes: c.argTypes
          , usedParams: c.usedParams
          , keptParams: c.keptParams
          , paramModes
          , isTransform
          , workerType
          , retType: c.retType
          , isEntry
          , origExpr: c.origExpr
          })
      rawCandidates0
  in
    if Array.null rawCandidates then
      Nothing
    else
      let
        named = foldl
          (\acc c ->
            let
              fresh = freshWorkerIdent sanitize acc.reserved c.name
              info =
                { name: c.name
                , worker: fresh.worker
                , origType: c.origType
                , argTypes: c.argTypes
                , usedParams: c.usedParams
                , keptParams: c.keptParams
                , paramModes: c.paramModes
                , isTransform: c.isTransform
                , workerType: c.workerType
                , retType: c.retType
                , isEntry: c.isEntry
                , origExpr: c.origExpr
                }
            in
              { reserved: fresh.reserved
              , cands: Map.insert c.name info acc.cands
              })
          { reserved: reserved0, cands: Map.empty }
          rawCandidates

        verified = pruneFixpoint mod.name consumer named.cands
        productive = filterProductive verified
        entries = Map.filter (\p -> p.info.isEntry) productive
      in
        if Map.isEmpty entries then
          Nothing
        else
          Just
            { plan: { consumer, entries, allProducers: productive }
            , reserved: named.reserved
            }

propagateTransforms
  :: forall r
   . ModuleName
  -> Shape
  -> Array { name :: Ident, argTypes :: Array ExprType, usedParams :: Array Boolean, retType :: ExprType, directTransform :: Boolean, origExpr :: NeutralExpr | r }
  -> Set Ident
propagateTransforms modName shape cands =
  let
    init = Set.fromFoldable (Array.mapMaybe (\c -> if c.directTransform then Just c.name else Nothing) cands)
    callsAny active (NeutralExpr syn) = case syn of
      Var (Qualified mbOwner n) | (mbOwner == Just modName || mbOwner == Nothing) && Set.member n active -> true
      other -> any (callsAny active) other
    go active =
      let
        added = Array.mapMaybe
          (\c ->
            if Set.member c.name active then Nothing
            else
              let usedArgTys = Array.mapMaybe (\(Tuple t u) -> if u then Just t else Nothing) (Array.zip c.argTypes c.usedParams)
              in if mentionsShape shape c.retType && any (mentionsShape shape) usedArgTys && callsAny active c.origExpr
                   then Just c.name
                   else Nothing)
          cands
      in if Array.null added then active
         else go (foldl (\s x -> Set.insert x s) active added)
  in go init

filterProductive :: Map Ident VerifiedProducer -> Map Ident VerifiedProducer
filterProductive verified =
  let
    direct = Set.fromFoldable $
      Array.mapMaybe (\p -> if p.ctorCount > 0 then Just p.info.name else Nothing) (Array.fromFoldable (Map.values verified))
    go active =
      let
        added = Array.mapMaybe
          (\p ->
            if Set.member p.info.name active then Nothing
            else if any (\c -> Set.member c active) (Array.fromFoldable p.callees) then Just p.info.name
            else Nothing)
          (Array.fromFoldable (Map.values verified))
      in
        if Array.null added then active
        else go (foldl (\s x -> Set.insert x s) active added)
    keep = go direct
  in
    Map.filter (\p -> Set.member p.info.name keep) verified

pruneFixpoint :: ModuleName -> Consumer -> Map Ident CandidateInfo -> Map Ident VerifiedProducer
pruneFixpoint modName consumer cands =
  let
    results = Map.mapMaybe (verifyCandidate modName consumer cands) cands
  in
    if Map.size results == Map.size cands then
      results
    else if Map.isEmpty results then
      Map.empty
    else
      pruneFixpoint modName consumer (Map.filterWithKey (\k _ -> Map.member k results) cands)

verifyCandidate :: ModuleName -> Consumer -> Map Ident CandidateInfo -> CandidateInfo -> Maybe VerifiedProducer
verifyCandidate modName consumer cands info =
  let
    initSt = { nextLevel: maximumLevel info.origExpr + 1, ctorCount: 0, callees: Set.empty }
  in
    case evalStateT (do
      rewritten <- rewriteProducerTop modName consumer cands info Map.empty info.origExpr
      st <- get
      pure { binding: rewritten, ctorCount: st.ctorCount, callees: st.callees }) initSt of
      Nothing -> Nothing
      Just res ->
        Just
          { info
          , binding: res.binding
          , ctorCount: res.ctorCount
          , callees: res.callees
          }

hasEffectSyntax :: NeutralExpr -> Boolean
hasEffectSyntax (NeutralExpr syntax) = case syntax of
  EffectBind _ _ _ _ -> true
  EffectPure _ -> true
  EffectDefer _ -> true
  UncurriedEffectAbs _ _ -> true
  UncurriedEffectApp _ _ -> true
  PrimEffect _ -> true
  other -> any hasEffectSyntax other

canStripParam :: ModuleName -> Array (Tuple Ident NeutralExpr) -> Ident -> Int -> Int -> Boolean
canStripParam modName allBindings fnName arity paramIdx =
  all (\b -> go (snd b)) allBindings
  where
  isTargetVar e = case strip e of
    Var (Qualified mbOwner n) -> (mbOwner == Just modName || mbOwner == Nothing) && n == fnName
    _ -> false

  go expr@(NeutralExpr syntax) = case syntax of
    App _ _ -> checkCall expr
    UncurriedApp _ _ -> checkCall expr
    Var _ -> not (isTargetVar expr)
    _ -> all go syntax

  checkCall expr =
    let call = application expr
    in if isTargetVar call.head then
      Array.length call.args == arity
        && (case Array.index call.args paramIdx of
              Just arg -> isTrivialPureArg arg
              Nothing -> false)
        && all go call.args
    else
      go call.head && all go call.args

-- | Float inner lambdas past pure local LetRec groups when the LetRec bindings
-- | do not capture the inner parameters.
floatAbsOverLetRec :: NeutralExpr -> NeutralExpr
floatAbsOverLetRec expr@(NeutralExpr syntax) = case syntax of
  Typed ty inner -> typed ty (floatAbsOverLetRec inner)
  Syn.TypeApp inner ty -> NeutralExpr (Syn.TypeApp (floatAbsOverLetRec inner) ty)
  Abs params body ->
    let body' = floatAbsOverLetRec body
    in case peelLetRecAbs body' of
         Just { wrapLetRec, innerParams, innerBody } ->
           case NEA.fromArray (NEA.toArray params <> innerParams) of
             Just allParams -> NeutralExpr (Abs allParams (wrapLetRec innerBody))
             Nothing -> NeutralExpr (Abs params body')
         Nothing -> NeutralExpr (Abs params body')
  _ -> expr
  where
  peelLetRecAbs :: NeutralExpr -> Maybe { wrapLetRec :: NeutralExpr -> NeutralExpr, innerParams :: Array Ref, innerBody :: NeutralExpr }
  peelLetRecAbs (NeutralExpr s) = case s of
    Typed _ inner -> peelLetRecAbs inner
    Syn.TypeApp inner _ -> peelLetRecAbs inner
    LetRec lvl binds inner ->
      let lam = abstractions inner
      in if Array.null lam.args then Nothing
         else if any (\p -> any (mentionsLevel (snd p) <<< snd) (NEA.toArray binds)) lam.args then Nothing
         else Just
           { wrapLetRec: \b -> NeutralExpr (LetRec lvl binds b)
           , innerParams: lam.args
           , innerBody: lam.body
           }
    _ -> Nothing

-- | Inline `let v = f a1..ak in body` when `f` is a known module binding with
-- | arity > k, every `ai` is trivially pure, and every occurrence of `v` in
-- | `body` is in call-head position.
inlinePartialAppLets :: ModuleName -> Map Ident Int -> NeutralExpr -> NeutralExpr
inlinePartialAppLets modName arities = go
  where
  go (NeutralExpr syntax) = case syntax of
    Let mb lvl rhs body ->
      let
        rhs' = go rhs
        body' = go body
        call = application rhs'
      in case strip call.head of
        Var (Qualified mbOwner fnName)
          | (mbOwner == Just modName || mbOwner == Nothing)
          , Just arity <- Map.lookup fnName arities
          , not (Array.null call.args)
          , Array.length call.args < arity
          , all isTrivialPureArg call.args
          , not (any (mentionsLevel lvl) call.args)
          , Just rewritten <- substPartialCalls (Tuple mb lvl) call.head call.args body' ->
              rewritten
        _ -> NeutralExpr (Let mb lvl rhs' body')
    _ -> NeutralExpr (map go syntax)

  substPartialCalls :: Ref -> NeutralExpr -> Array NeutralExpr -> NeutralExpr -> Maybe NeutralExpr
  substPartialCalls ref@(Tuple _ targetLvl) fnHead pArgs = sub
    where
    sub e@(NeutralExpr s) = case s of
      Local mb l ->
        if Tuple mb l == ref then Nothing else Just e
      App f args ->
        if isLocal ref f then do
          args' <- traverse sub args
          ne <- NEA.fromArray (pArgs <> NEA.toArray args')
          Just (NeutralExpr (App fnHead ne))
        else do
          f' <- sub f
          args' <- traverse sub args
          Just (NeutralExpr (App f' args'))
      UncurriedApp f args ->
        if isLocal ref f then do
          args' <- traverse sub args
          Just (NeutralExpr (UncurriedApp fnHead (pArgs <> args')))
        else do
          f' <- sub f
          args' <- traverse sub args
          Just (NeutralExpr (UncurriedApp f' args'))
      Abs params body ->
        if any (\p -> snd p == targetLvl) (NEA.toArray params) then Just e
        else map (NeutralExpr <<< Abs params) (sub body)
      UncurriedAbs params body ->
        if any (\p -> snd p == targetLvl) params then Just e
        else map (NeutralExpr <<< UncurriedAbs params) (sub body)
      UncurriedEffectAbs params body ->
        if any (\p -> snd p == targetLvl) params then Just e
        else map (NeutralExpr <<< UncurriedEffectAbs params) (sub body)
      Let mb l r b -> do
        r' <- sub r
        if l == targetLvl then Just (NeutralExpr (Let mb l r' b))
        else map (NeutralExpr <<< Let mb l r') (sub b)
      EffectBind mb l r b -> do
        r' <- sub r
        if l == targetLvl then Just (NeutralExpr (EffectBind mb l r' b))
        else map (NeutralExpr <<< EffectBind mb l r') (sub b)
      LetRec l binds b ->
        if l == targetLvl then Just e
        else do
          binds' <- traverse (\(Tuple n r) -> Tuple n <$> sub r) binds
          b' <- sub b
          Just (NeutralExpr (LetRec l binds' b'))
      _ -> map NeutralExpr (traverse sub s)
