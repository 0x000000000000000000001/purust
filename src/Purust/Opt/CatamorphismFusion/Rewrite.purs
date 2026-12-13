-- | Producer expression verifier and algebra-substituting rewriter for catamorphism fusion.
module Purust.Opt.CatamorphismFusion.Rewrite
  ( RewriteSt
  , RewriteM
  , rewriteProducerTop
  ) where

import Prelude
import Control.Alternative (guard)
import Control.Monad.State (StateT, get, modify_, put)
import Control.Monad.Trans.Class (lift)
import Data.Array as Array
import Data.Array.NonEmpty as NEA
import Data.Foldable (all, any, foldl, foldr)
import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe)
import Data.Set (Set)
import Data.Set as Set
import Data.Traversable (traverse)
import Data.Tuple (Tuple(..), fst, snd)
import PureScript.Backend.Optimizer.CoreFn (ExprType(..), Ident(..), Literal(..), ModuleName(..), ProperName(..), Qualified(..))
import PureScript.Backend.Optimizer.Semantics (NeutralExpr(..))
import PureScript.Backend.Optimizer.Syntax (BackendAccessor(..), BackendOperator(..), BackendOperator1(..), BackendSyntax(Typed, Branch, EffectBind, UncurriedAbs, Abs, LetRec, Let, Local, Accessor, PrimOp, UncurriedApp, App, Var, PrimEffect, UncurriedEffectApp, UncurriedEffectAbs, EffectDefer, EffectPure, CtorSaturated, CtorDef, Update, Fail, Lit), Level(..), Pair(..))
import PureScript.Backend.Optimizer.Syntax as Syn
import Purust.Opt.CatamorphismFusion.Analysis (Algebra(..), CandidateInfo, Consumer, ParamMode(..), Ref, abstractions, annotation, application, deleteLevel, instantiateAlgebra, isLocal, isShapeCarrierType, isShapeProducerFnType, isShapeTarget, isTrivialPureArg, isWrapperCtor, mentionsLevel, mentionsShape, normalizeShapeTy, peelArrow, projectExpectedField, projectWrapperField, refineWithExpected, strip, substShape, typed)
import Purust.Opt.CatamorphismFusion.RewriteEnv (EnvEntry, ExprMode(..), bindParamsOut, bindParamsWithModes, collapseIdentityLet, exprTouchesTarget, inferModeAndType, isInputMode, isTailCalledIn, matchArrayMapCall, matchTravArrayCall, matchTravArrayPartial, mkInEntry, mkOutEntry, mkWrapperCtorSaturated, refineEnvForTagCond, refineFnType)

type RewriteSt =
  { nextLevel :: Int
  , ctorCount :: Int
  , callees :: Set Ident
  }

type RewriteM = StateT RewriteSt Maybe

freshLevel :: RewriteM Level
freshLevel = do
  st <- get
  put (st { nextLevel = st.nextLevel + 1 })
  pure (Level st.nextLevel)

rewriteProducerTop
  :: ModuleName
  -> Consumer
  -> Map Ident CandidateInfo
  -> CandidateInfo
  -> Map Ref EnvEntry
  -> NeutralExpr
  -> RewriteM NeutralExpr
rewriteProducerTop modName consumer cands info env origExpr =
  let
    lam = abstractions origExpr
    prefixLen = Array.length lam.args
    prefixModes = Array.take prefixLen info.paramModes
    prefixTypes = Array.take prefixLen info.argTypes
    trailingTypes = Array.drop prefixLen info.argTypes
    keptRefs = Array.mapMaybe
      (\(Tuple i r) -> if fromMaybe true (Array.index info.keptParams i) then Just r else Nothing)
      (Array.mapWithIndex Tuple lam.args)
    env' = bindParamsWithModes env lam.args prefixTypes prefixModes
    bodyExpected =
      if Array.null trailingTypes then info.retType
      else Func trailingTypes info.retType
  in do
    keptNE <- lift (NEA.fromArray keptRefs)
    body' <- rewriteProducerWithType modName consumer cands env' (Just bodyExpected) lam.body
    pure (typed info.workerType (NeutralExpr (Abs keptNE body')))

rewriteProducerWithType
  :: ModuleName
  -> Consumer
  -> Map Ident CandidateInfo
  -> Map Ref EnvEntry
  -> Maybe ExprType
  -> NeutralExpr
  -> RewriteM NeutralExpr
rewriteProducerWithType modName consumer cands env mbTy expr@(NeutralExpr syntax) =
  let shape = consumer.shape
  in case syntax of
    Typed ty inner -> do
      let refinedTy = refineFnType shape mbTy ty
      inner' <- rewriteProducerWithType modName consumer cands env (Just refinedTy) inner
      pure (typed (substShape shape Int refinedTy) inner')
    Syn.TypeApp inner ty -> do
      inner' <- rewriteProducerWithType modName consumer cands env mbTy inner
      pure (NeutralExpr (Syn.TypeApp inner' (substShape shape Int ty)))
    Abs params body -> do
      let
        pArr = NEA.toArray params
        peeled = case mbTy of
          Just ty -> peelArrow (Array.length pArr) ty
          Nothing -> { args: Array.replicate (Array.length pArr) Any, result: Any }
      lift (guard (all (isShapeCarrierType shape) peeled.args))
      let env' = bindParamsOut env pArr peeled.args
      body' <- rewriteProducerWithType modName consumer cands env' (Just peeled.result) body
      pure (NeutralExpr (Abs params body'))
    UncurriedAbs params body -> do
      let
        peeled = case mbTy of
          Just ty -> peelArrow (Array.length params) ty
          Nothing -> { args: Array.replicate (Array.length params) Any, result: Any }
      lift (guard (all (isShapeCarrierType shape) peeled.args))
      let env' = bindParamsOut env params peeled.args
      body' <- rewriteProducerWithType modName consumer cands env' (Just peeled.result) body
      pure (NeutralExpr (UncurriedAbs params body'))
    _ -> rewriteProducerExpr modName consumer cands ModeOutput env mbTy expr

consumeInputTarget :: ModuleName -> Consumer -> Maybe (Qualified Ident) -> NeutralExpr -> RewriteM NeutralExpr
consumeInputTarget modName consumer mbCtor inputExpr = do
  let shape = consumer.shape
  case mbCtor >>= \ctor -> Tuple ctor <$> (Tuple <$> Map.lookup ctor consumer.cases <*> Map.lookup ctor shape.constructors) of
    Just (Tuple ctor@(Qualified _ ctorIdent) (Tuple alg fTys)) | all (_ == Int) fTys -> do
      boundFields <- traverse
        (\(Tuple idx fTy) -> do
          lvl <- freshLevel
          let acc = typed fTy (NeutralExpr (Accessor inputExpr (GetCtorField ctor shape.constructorType (ProperName shape.name) ctorIdent ("value" <> show idx) idx)))
          pure (Tuple (Tuple Nothing lvl) acc))
        (Array.mapWithIndex Tuple fTys)
      st <- get
      Tuple nextL algExpr <- lift (instantiateAlgebra st.nextLevel (map fst boundFields) alg)
      put (st { nextLevel = nextL, ctorCount = st.ctorCount + 1 })
      pure (foldr (\(Tuple (Tuple mb l) rhs) acc -> typed Int (NeutralExpr (Let mb l rhs acc))) algExpr boundFields)
    _ -> do
      modify_ (\st -> st { ctorCount = st.ctorCount + 1 })
      let cVar = typed (Func [ shape.ty ] Int) (NeutralExpr (Var (Qualified (Just modName) consumer.name)))
      pure (typed Int (NeutralExpr (App cVar (NEA.singleton inputExpr))))

emitCtorAlgebra
  :: ModuleName
  -> Consumer
  -> Map Ident CandidateInfo
  -> Map Ref EnvEntry
  -> Qualified Ident
  -> Array NeutralExpr
  -> RewriteM NeutralExpr
emitCtorAlgebra modName consumer cands env ctor fieldExprs = do
  let shape = consumer.shape
  algebra <- lift (Map.lookup ctor consumer.cases)
  fieldTypes <- lift (Map.lookup ctor shape.constructors)
  lift (guard (Array.length fieldExprs == Array.length fieldTypes))
  case algebra, fieldExprs of
    Field 0, [ fExpr ] -> do
      f' <- rewriteProducerExpr modName consumer cands ModeOutput env (Array.index fieldTypes 0) fExpr
      modify_ (\st -> st { ctorCount = st.ctorCount + 1 })
      pure f'
    _, _ -> do
      boundFields <- traverse
        (\(Tuple fTy fExpr) -> do
          f' <- rewriteProducerExpr modName consumer cands ModeOutput env (Just fTy) fExpr
          lvl <- freshLevel
          pure (Tuple (Tuple Nothing lvl) f'))
        (Array.zip fieldTypes fieldExprs)
      st <- get
      Tuple nextL algExpr <- lift (instantiateAlgebra st.nextLevel (map fst boundFields) algebra)
      put (st { nextLevel = nextL, ctorCount = st.ctorCount + 1 })
      pure (foldr (\(Tuple (Tuple mb l) rhs) acc -> typed Int (NeutralExpr (Let mb l rhs acc))) algExpr boundFields)

rewriteProducerExpr
  :: ModuleName
  -> Consumer
  -> Map Ident CandidateInfo
  -> ExprMode
  -> Map Ref EnvEntry
  -> Maybe ExprType
  -> NeutralExpr
  -> RewriteM NeutralExpr
rewriteProducerExpr modName consumer cands mode env mbExp expr@(NeutralExpr syntax) =
  let
    shape = consumer.shape
    recurOut = rewriteProducerExpr modName consumer cands ModeOutput env Nothing
    recurOutExp e = rewriteProducerExpr modName consumer cands ModeOutput env e
    recurIn = rewriteProducerExpr modName consumer cands ModeInput env Nothing
    touches = exprTouchesTarget modName consumer cands env
  in if isInputMode mode then case syntax of
    Typed ty inner -> do
      inner' <- rewriteProducerExpr modName consumer cands ModeInput env (Just ty) inner
      pure (typed ty inner')
    Syn.TypeApp inner ty -> do
      inner' <- rewriteProducerExpr modName consumer cands ModeInput env mbExp inner
      pure (NeutralExpr (Syn.TypeApp inner' ty))
    Local mb lvl -> do
      case Map.lookup (Tuple mb lvl) env of
        Just entry -> lift (guard (isInputMode entry.mode || not (mentionsShape shape entry.ty)))
        Nothing -> pure unit
      pure (NeutralExpr (Local mb lvl))
    Accessor src acc@(GetCtorField ctor _ _ _ _ _)
      | Map.member ctor shape.constructors || isWrapperCtor ctor -> do
          let sr = inferModeAndType modName consumer cands env src
          lift (guard (isInputMode sr.mode))
          src' <- recurIn src
          pure (NeutralExpr (Accessor src' acc))
    _ -> do
      lift (guard (not (touches expr)))
      pure expr
  else case syntax of
    Typed ty inner -> do
      let refinedTy = refineWithExpected shape.ty mbExp ty
      lift (guard (not (mentionsShape shape refinedTy) || isShapeCarrierType shape refinedTy || isShapeProducerFnType shape refinedTy))
      inner' <- case strip inner of
        Abs _ _ -> rewriteProducerWithType modName consumer cands env (Just refinedTy) inner
        UncurriedAbs _ _ -> rewriteProducerWithType modName consumer cands env (Just refinedTy) inner
        Branch _ _ | Func _ _ <- refinedTy -> rewriteProducerWithType modName consumer cands env (Just refinedTy) inner
        _ -> recurOutExp (Just refinedTy) inner
      pure (typed (substShape shape Int refinedTy) inner')

    Syn.TypeApp inner ty -> do
      lift (guard (not (mentionsShape shape ty) || isShapeCarrierType shape ty))
      inner' <- recurOutExp mbExp inner
      pure (NeutralExpr (Syn.TypeApp inner' (substShape shape Int ty)))

    Lit (LitArray elems) -> do
      let
        mbElemExp = case mbExp of
          Just exp -> case normalizeShapeTy shape exp of
            Array el -> Just el
            _ -> Nothing
          Nothing -> Nothing
      elems' <- traverse (recurOutExp mbElemExp) elems
      pure (NeutralExpr (Lit (LitArray elems')))

    Lit _ -> do
      lift (guard (not (touches expr)))
      pure expr

    Local mb lvl ->
      case Map.lookup (Tuple mb lvl) env of
        Nothing -> pure (NeutralExpr (Local mb lvl))
        Just entry ->
          if not (mentionsShape shape entry.ty) then
            pure (NeutralExpr (Local mb lvl))
          else if not (isInputMode entry.mode) then do
            lift (guard (isShapeCarrierType shape entry.ty || isShapeProducerFnType shape entry.ty))
            pure (NeutralExpr (Local mb lvl))
          else if isShapeTarget shape entry.ty then
            consumeInputTarget modName consumer entry.knownCtor (NeutralExpr (Local mb lvl))
          else
            lift Nothing

    Var (Qualified mbOwner name) ->
      if (mbOwner == Just modName || mbOwner == Nothing) && Map.member name cands then
        case Map.lookup name cands of
          Just info -> do
            lift (guard (all identity info.keptParams))
            modify_ (\st -> st { callees = Set.insert name st.callees })
            pure (NeutralExpr (Var (Qualified (Just modName) info.worker)))
          Nothing -> lift Nothing
      else do
        lift (guard (not ((mbOwner == Just modName || mbOwner == Nothing) && name == consumer.name)))
        pure expr

    CtorSaturated ctor kind typeName ctorName fields ->
      case Map.lookup ctor consumer.cases, Map.lookup ctor shape.constructors of
        Just _, Just fieldTypes -> do
          lift (guard (kind == shape.constructorType
            && typeName == ProperName shape.name
            && Qualified (Just modName) ctorName == ctor
            && Array.length fields == Array.length fieldTypes
            && map fst fields == Array.mapWithIndex (\i _ -> "value" <> show i) fieldTypes))
          emitCtorAlgebra modName consumer cands env ctor (map snd fields)
        _, _ ->
          if isWrapperCtor ctor then do
            fields' <- traverse
              (\(Tuple idx (Tuple lbl fExpr)) ->
                Tuple lbl <$> recurOutExp (projectExpectedField ctor idx mbExp) fExpr)
              (Array.mapWithIndex Tuple fields)
            let ctorNode = NeutralExpr (CtorSaturated ctor kind typeName ctorName fields')
            pure (case mbExp of
              Just exp | mentionsShape shape exp -> typed (substShape shape Int exp) ctorNode
              _ -> ctorNode)
          else do
            lift (guard (not (touches expr)))
            pure expr

    Accessor src acc -> case acc of
      GetCtorField ctor _ _ _ _ idx ->
        let sr = inferModeAndType modName consumer cands env src
        in if isInputMode sr.mode then
          case Map.lookup ctor shape.constructors of
            Just fTys -> do
              fTy <- lift (Array.index fTys idx)
              src' <- recurIn src
              let accNode = NeutralExpr (Accessor src' acc)
              if not (mentionsShape shape fTy) then pure accNode
              else if isShapeTarget shape fTy then consumeInputTarget modName consumer Nothing accNode
              else lift Nothing
            Nothing ->
              if isWrapperCtor ctor then do
                let fTy = fromMaybe Any (projectWrapperField ctor idx (normalizeShapeTy shape sr.ty))
                src' <- recurIn src
                let accNode = NeutralExpr (Accessor src' acc)
                if not (mentionsShape shape fTy) then pure accNode
                else if isShapeTarget shape fTy then consumeInputTarget modName consumer Nothing accNode
                else lift Nothing
              else lift Nothing
        else if Map.member ctor consumer.cases then
          lift Nothing
        else if isWrapperCtor ctor then do
          src' <- recurOut src
          pure (NeutralExpr (Accessor src' acc))
        else do
          lift (guard (not (touches expr)))
          pure expr
      _ -> do
        lift (guard (not (touches expr)))
        pure expr

    PrimOp (Op1 (OpIsTag ctor) src) ->
      let sr = inferModeAndType modName consumer cands env src
      in if Map.member ctor consumer.cases then do
        lift (guard (isInputMode sr.mode))
        src' <- recurIn src
        pure (NeutralExpr (PrimOp (Op1 (OpIsTag ctor) src')))
      else if isWrapperCtor ctor then do
        src' <- if isInputMode sr.mode then recurIn src else recurOut src
        pure (NeutralExpr (PrimOp (Op1 (OpIsTag ctor) src')))
      else do
        lift (guard (not (touches expr)))
        pure expr

    PrimOp (Op1 op a) -> do
      let ai = inferModeAndType modName consumer cands env a
      lift (guard (not (isInputMode ai.mode) && not (mentionsShape shape ai.ty)))
      a' <- recurOut a
      pure (NeutralExpr (PrimOp (Op1 op a')))

    PrimOp (Op2 op a b) -> do
      let ai = inferModeAndType modName consumer cands env a
      let bi = inferModeAndType modName consumer cands env b
      lift (guard (not (isInputMode ai.mode) && not (mentionsShape shape ai.ty)))
      lift (guard (not (isInputMode bi.mode) && not (mentionsShape shape bi.ty)))
      a' <- recurOut a
      b' <- recurOut b
      pure (NeutralExpr (PrimOp (Op2 op a' b')))

    App fn args ->
      rewriteCallApp modName consumer cands env mbExp false expr fn (NEA.toArray args)

    UncurriedApp fn args ->
      rewriteCallApp modName consumer cands env mbExp true expr fn args

    Let mb lvl rhs body ->
      case strip body of
        CtorSaturated ctor kind typeName ctorName [ Tuple lbl arg ]
          | isWrapperCtor ctor && isLocal (Tuple mb lvl) arg ->
              case strip rhs of
                CtorSaturated innerCtor _ _ _ _ | isWrapperCtor innerCtor ->
                  recurOutExp mbExp (NeutralExpr (CtorSaturated ctor kind typeName ctorName [ Tuple lbl rhs ]))
                _ -> rewriteLetDefault mb lvl rhs body
        _ -> rewriteLetDefault mb lvl rhs body
      where
      rewriteLetDefault mb' lvl' rhs' body' =
        case matchTravArrayPartial rhs' of
          Just appDict | not (touches appDict) -> do
            let env' = Map.insert (Tuple mb' lvl') { ty: Any, mode: ModeOutput, knownCtor: Nothing, travDict: Just appDict } (deleteLevel lvl' env)
            bodyNew <- rewriteProducerExpr modName consumer cands ModeOutput env' mbExp body'
            pure (NeutralExpr (Let mb' lvl' rhs' bodyNew))
          _ -> do
            let rhsInfo = inferModeAndType modName consumer cands env rhs'
            if isInputMode rhsInfo.mode then do
              rhsNew <- recurIn rhs'
              let env' = Map.insert (Tuple mb' lvl') rhsInfo (deleteLevel lvl' env)
              bodyNew <- rewriteProducerExpr modName consumer cands ModeOutput env' mbExp body'
              pure (NeutralExpr (Let mb' lvl' rhsNew bodyNew))
            else do
              lift (guard (isShapeCarrierType shape rhsInfo.ty || isShapeProducerFnType shape rhsInfo.ty))
              rhsNew <- recurOutExp (if mentionsShape shape rhsInfo.ty then Just rhsInfo.ty else Nothing) rhs'
              let env' = Map.insert (Tuple mb' lvl') (mkOutEntry rhsInfo.ty) (deleteLevel lvl' env)
              bodyNew <- rewriteProducerExpr modName consumer cands ModeOutput env' mbExp body'
              pure (collapseIdentityLet (Tuple mb' lvl') rhsNew bodyNew)

    LetRec lvl binds body -> do
      let bindArr = NEA.toArray binds
      typedBinds <- lift $ traverse
        (\(Tuple name rhs) -> do
          ty <- annotation rhs
          let expRet = if isTailCalledIn name lvl body then mbExp else Nothing
          let refined = refineFnType shape expRet ty
          guard (isShapeProducerFnType shape refined || not (mentionsShape shape refined))
          pure (Tuple name { ty: refined, rhs }))
        bindArr
      let
        env' = foldl
          (\m (Tuple name info) -> Map.insert (Tuple (Just name) lvl) (mkOutEntry info.ty) m)
          (deleteLevel lvl env)
          typedBinds
      binds' <- traverse
        (\(Tuple name info) -> do
          rhs' <- rewriteProducerWithType modName consumer cands env' (Just info.ty) info.rhs
          pure (Tuple name rhs'))
        typedBinds
      bindsNE <- lift (NEA.fromArray binds')
      body' <- rewriteProducerExpr modName consumer cands ModeOutput env' mbExp body
      pure (NeutralExpr (LetRec lvl bindsNE body'))

    Branch pairs fallback -> do
      pairs' <- traverse
        (\(Pair cond arm) -> do
          cond' <- recurOut cond
          let armEnv = refineEnvForTagCond shape cond env
          arm' <- rewriteProducerWithType modName consumer cands armEnv mbExp arm
          pure (Pair cond' arm'))
        pairs
      fallback' <- rewriteProducerWithType modName consumer cands env mbExp fallback
      let brNode = NeutralExpr (Branch pairs' fallback')
      pure (case mbExp of
        Just exp | mentionsShape shape exp -> typed (substShape shape Int exp) brNode
        _ -> brNode)

    Fail msg ->
      pure (NeutralExpr (Fail msg))

    Abs _ _ -> case mbExp of
      Just exp | Func _ _ <- exp -> rewriteProducerWithType modName consumer cands env mbExp expr
      _ -> do
        lift (guard (not (touches expr)))
        pure expr

    UncurriedAbs _ _ -> case mbExp of
      Just exp | Func _ _ <- exp -> rewriteProducerWithType modName consumer cands env mbExp expr
      _ -> do
        lift (guard (not (touches expr)))
        pure expr

    Update _ _ -> do
      lift (guard (not (touches expr)))
      pure expr

    CtorDef _ _ _ _ -> do
      lift (guard (not (touches expr)))
      pure expr

    EffectBind _ _ _ _ -> lift Nothing
    EffectPure _ -> lift Nothing
    EffectDefer _ -> lift Nothing
    UncurriedEffectAbs _ _ -> lift Nothing
    UncurriedEffectApp _ _ -> lift Nothing
    PrimEffect _ -> lift Nothing
    Syn.PrimUndefined -> pure expr

rewriteStepFn
  :: ModuleName
  -> Consumer
  -> Map Ident CandidateInfo
  -> Map Ref EnvEntry
  -> ExprType
  -> Maybe ExprType
  -> NeutralExpr
  -> RewriteM NeutralExpr
rewriteStepFn modName consumer cands env elemInTy mbStepTy stepExpr =
  let shape = consumer.shape
  in case strip stepExpr of
    Var (Qualified mbOwner fnName)
      | (mbOwner == Just modName || mbOwner == Nothing)
      , Just info <- Map.lookup fnName cands -> do
          lift (guard (all identity info.keptParams))
          lift (guard (case Array.index info.paramModes 0 of
            Just ParamInput -> true
            _ -> false))
          modify_ (\st -> st { callees = Set.insert fnName st.callees })
          pure (typed info.workerType (NeutralExpr (Var (Qualified (Just modName) info.worker))))
    _ -> case stepExpr of
      NeutralExpr (Typed ty inner) -> do
        inner' <- rewriteStepFn modName consumer cands env elemInTy (Just ty) inner
        let peeled = peelArrow 1 ty
        let newTy = Func [ elemInTy ] (substShape shape Int peeled.result)
        pure (typed newTy inner')
      NeutralExpr (Syn.TypeApp inner ty) -> do
        inner' <- rewriteStepFn modName consumer cands env elemInTy mbStepTy inner
        pure (NeutralExpr (Syn.TypeApp inner' (substShape shape Int ty)))
      NeutralExpr (Abs params body) -> do
        let pArr = NEA.toArray params
        { head: elRef@(Tuple _ elLvl), tail: restRefs } <- lift (Array.uncons pArr)
        let
          origTy = fromMaybe Any mbStepTy
          sig = peelArrow (Array.length pArr) origTy
          env1 = Map.insert elRef (mkInEntry elemInTy) (deleteLevel elLvl env)
          env2 = bindParamsOut env1 restRefs (Array.drop 1 sig.args)
          mbBodyExp = if sig.result == Any then Nothing else Just sig.result
        body' <- rewriteProducerWithType modName consumer cands env2 mbBodyExp body
        pure (NeutralExpr (Abs params body'))
      NeutralExpr (UncurriedAbs params body) -> do
        { head: elRef@(Tuple _ elLvl), tail: restRefs } <- lift (Array.uncons params)
        let
          origTy = fromMaybe Any mbStepTy
          sig = peelArrow (Array.length params) origTy
          env1 = Map.insert elRef (mkInEntry elemInTy) (deleteLevel elLvl env)
          env2 = bindParamsOut env1 restRefs (Array.drop 1 sig.args)
          mbBodyExp = if sig.result == Any then Nothing else Just sig.result
        body' <- rewriteProducerWithType modName consumer cands env2 mbBodyExp body
        pure (NeutralExpr (UncurriedAbs params body'))
      _ -> lift Nothing

rewriteCallApp
  :: ModuleName
  -> Consumer
  -> Map Ident CandidateInfo
  -> Map Ref EnvEntry
  -> Maybe ExprType
  -> Boolean
  -> NeutralExpr
  -> NeutralExpr
  -> Array NeutralExpr
  -> RewriteM NeutralExpr
rewriteCallApp modName consumer cands env mbExp isUncurried wholeExpr fn args =
  let
    shape = consumer.shape
    recurOut = rewriteProducerExpr modName consumer cands ModeOutput env Nothing
    recurOutExp e = rewriteProducerExpr modName consumer cands ModeOutput env e
    recurIn = rewriteProducerExpr modName consumer cands ModeInput env Nothing
    touches = exprTouchesTarget modName consumer cands env
    fullCall = application wholeExpr
    mbDirectCand = case strip fullCall.head of
      Var (Qualified mbOwner name)
        | (mbOwner == Just modName || mbOwner == Nothing) -> Map.lookup name cands
      _ -> Nothing
    mbKnownLocalTy = case strip fullCall.head of
      Local mb lvl -> case Map.lookup (Tuple mb lvl) env of
        Just entry | not (isInputMode entry.mode) && isShapeProducerFnType shape entry.ty -> Just entry.ty
        _ -> Nothing
      _ -> Nothing
    buildApp fn' args' =
      if isUncurried then
        pure (NeutralExpr (UncurriedApp fn' args'))
      else do
        ne <- lift (NEA.fromArray args')
        pure (NeutralExpr (App fn' ne))
    rebuildApp innerFn remArgs =
      if Array.null remArgs then innerFn
      else if isUncurried then NeutralExpr (UncurriedApp innerFn remArgs)
      else case NEA.fromArray remArgs of
        Just ne -> NeutralExpr (App innerFn ne)
        Nothing -> innerFn
  in
    case strip fn of
      Let mb lvl rhs innerFn | not (any (mentionsLevel lvl) args) ->
        rewriteProducerExpr modName consumer cands ModeOutput env mbExp
          (NeutralExpr (Let mb lvl rhs (rebuildApp innerFn args)))
      Abs params body | Array.length args >= NEA.length params ->
        let
          pArr = NEA.toArray params
          k = Array.length pArr
          bound = Array.zip pArr (Array.take k args)
          restArgs = Array.drop k args
          inner = rebuildApp body restArgs
          reduced = foldr (\(Tuple (Tuple mb l) a) acc -> NeutralExpr (Let mb l a acc)) inner bound
        in rewriteProducerExpr modName consumer cands ModeOutput env mbExp reduced
      UncurriedAbs params body | Array.length args == Array.length params ->
        let
          bound = Array.zip params args
          reduced = foldr (\(Tuple (Tuple mb l) a) acc -> NeutralExpr (Let mb l a acc)) body bound
        in rewriteProducerExpr modName consumer cands ModeOutput env mbExp reduced
      _ -> case matchTravArrayCall env fullCall of
        Just tc -> do
          let arrInfo = inferModeAndType modName consumer cands env tc.arrArg
          lift (guard (isInputMode arrInfo.mode))
          elemInTy <- lift $ case normalizeShapeTy shape arrInfo.ty of
            Array el | mentionsShape shape el -> Just el
            _ -> Nothing
          lift (guard (not (touches tc.appDict)))
          arr' <- recurIn tc.arrArg
          step' <- rewriteStepFn modName consumer cands env elemInTy (annotation tc.stepArg) tc.stepArg
          extra' <- traverse recurOut tc.extraArgs
          let
            travHead = NeutralExpr (Accessor (NeutralExpr (Var (Qualified (Just (ModuleName "Data.Traversable")) (Ident "traversableArray")))) (GetProp "traverse"))
            callNode = NeutralExpr (App travHead (NEA.cons' tc.appDict ([ step', arr' ] <> extra')))
            origRes = (inferModeAndType modName consumer cands env wholeExpr).ty
            outTy = case mbExp of
              Just exp | mentionsShape shape exp -> substShape shape Int exp
              _ -> substShape shape Int origRes
          pure (if outTy /= Any then typed outTy callNode else callNode)
        Nothing -> case matchArrayMapCall fullCall of
          Just mc -> do
            let arrInfo = inferModeAndType modName consumer cands env mc.arrArg
            lift (guard (isInputMode arrInfo.mode))
            elemInTy <- lift $ case normalizeShapeTy shape arrInfo.ty of
              Array el | mentionsShape shape el -> Just el
              _ -> Nothing
            arr' <- recurIn mc.arrArg
            step' <- rewriteStepFn modName consumer cands env elemInTy (annotation mc.stepArg) mc.stepArg
            let
              mapHead = NeutralExpr (Var (Qualified (Just (ModuleName "Data.Functor")) (Ident "arrayMap")))
              callNode = NeutralExpr (App mapHead (NEA.cons' step' [ arr' ]))
              origRes = (inferModeAndType modName consumer cands env wholeExpr).ty
              outTy = case mbExp of
                Just exp | mentionsShape shape exp -> substShape shape Int exp
                _ -> substShape shape Int origRes
            pure (if outTy /= Any then typed outTy callNode else callNode)
          Nothing -> case strip fullCall.head of
            Var ctor | Map.member ctor consumer.cases ->
              emitCtorAlgebra modName consumer cands env ctor fullCall.args
            Var ctor | isWrapperCtor ctor -> do
              args' <- traverse
                (\(Tuple idx a) -> recurOutExp (projectExpectedField ctor idx mbExp) a)
                (Array.mapWithIndex Tuple fullCall.args)
              ctorNode <- lift (mkWrapperCtorSaturated ctor args')
              pure (case mbExp of
                Just exp | mentionsShape shape exp -> typed (substShape shape Int exp) ctorNode
                _ -> ctorNode)
            _ -> case mbDirectCand of
              Just info | Array.length fullCall.args <= Array.length info.argTypes -> do
                let
                  nArgs = Array.length fullCall.args
                  paired = Array.mapWithIndex Tuple fullCall.args
                  droppedOk = all
                    (\(Tuple i a) -> fromMaybe true (Array.index info.keptParams i) || isTrivialPureArg a)
                    paired
                  tailAllKept = all identity (Array.drop nArgs info.keptParams)
                lift (guard (droppedOk && tailAllKept))
                let keptIndexed = Array.mapMaybe (\(Tuple i a) -> if fromMaybe true (Array.index info.keptParams i) then Just (Tuple i a) else Nothing) paired
                args' <- traverse
                  (\(Tuple i a) -> case Array.index info.paramModes i of
                    Just ParamInput -> recurIn a
                    _ -> recurOut a)
                  keptIndexed
                modify_ (\st -> st { callees = Set.insert info.name st.callees })
                let workerFn = typed info.workerType (NeutralExpr (Var (Qualified (Just modName) info.worker)))
                buildApp workerFn args'
              _ -> case mbKnownLocalTy of
                Just localTy -> do
                  fn' <- rewriteProducerExpr modName consumer cands ModeOutput env (Just localTy) fn
                  args' <- traverse recurOut args
                  buildApp fn' args'
                Nothing -> do
                  lift (guard (not (touches fn)))
                  lift (guard (not (any touches args)))
                  fn' <- recurOut fn
                  args' <- traverse recurOut args
                  buildApp fn' args'
