-- | General bounded case-of-known-constructor tail-step reduction and unboxed
-- | scalar-constructor fast-entry specialization for tail-recursive `LetRec`
-- | interpreter / state-machine loops.
module Purust.Opt.TailStepOpt
  ( optimizeTailStepLoops
  ) where

import Prelude
import Control.Monad.State (runState)
import Data.Array as Array
import Data.Array.NonEmpty as NEA
import Data.Foldable (all, any, foldl)
import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe)
import Data.Newtype (unwrap)
import Data.String as String
import Data.String.Pattern (Pattern(..))
import Data.Tuple (Tuple(..), fst, snd)
import PureScript.Backend.Optimizer.Convert (BackendBindingGroup)
import PureScript.Backend.Optimizer.CoreFn (ConstructorType(..), DataConstructor, DataDecl, ExprType(..), Ident(..), Literal(..), ModuleName(..), ProperName(..), Qualified(..))
import PureScript.Backend.Optimizer.Semantics (NeutralExpr(..))
import PureScript.Backend.Optimizer.Syntax (BackendAccessor(..), BackendOperator(..), BackendOperator1(..), BackendSyntax(..), Level(..), Pair(..))
import PureScript.Backend.Optimizer.Syntax as Syn
import Purust.Opt.TailStepOpt.Subst (FreshM, Ref, abstractions, annotation, application, arrow, betaReduceFn, exprSize, foldFresh, freshLvl, hasEffectOrLetRec, inlineSingleUseFieldLets, isTrivialAtom, maxLevel, sameQualCtor, strip, traverseSyntax, typed, wrapLets)

type HelperDef =
  { params :: Array Ref
  , paramTys :: Array ExprType
  , body :: NeutralExpr
  , retTy :: ExprType
  }

type LoopCtx =
  { modName :: ModuleName
  , loopName :: Ident
  , loopLvl :: Level
  , params :: Array Ref
  , paramTys :: Array ExprType
  , dispatchIdx :: Int
  , targetTy :: ExprType
  , targetCtors :: Map String DataConstructor
  , loopBody :: NeutralExpr
  , helpers :: Map Ident HelperDef
  }

isCopyPrimTy :: ExprType -> Boolean
isCopyPrimTy = case _ of
  Int -> true
  Number -> true
  Boolean -> true
  Char -> true
  Unit -> true
  _ -> false

adtFullName :: ExprType -> Maybe String
adtFullName = case _ of
  ADT full fqn [] ->
    Just (if Array.length fqn >= 2 then String.joinWith "." fqn else full)
  _ -> Nothing

sameTargetTy :: ExprType -> ExprType -> Boolean
sameTargetTy a b = case adtFullName a, adtFullName b of
  Just fa, Just fb -> fa == fb
  _, _ -> a == b

dummyForCopyPrim :: ExprType -> NeutralExpr
dummyForCopyPrim = case _ of
  Int -> typed Int (NeutralExpr (Lit (LitInt 0)))
  Number -> typed Number (NeutralExpr (Lit (LitNumber 0.0)))
  Boolean -> typed Boolean (NeutralExpr (Lit (LitBoolean false)))
  Char -> typed Char (NeutralExpr (Lit (LitChar '\x00')))
  Unit -> typed Unit (NeutralExpr (Var (Qualified (Just (ModuleName "Data.Unit")) (Ident "unit"))))
  ty -> typed ty (NeutralExpr Syn.PrimUndefined)

optimizeTailStepLoops
  :: ModuleName
  -> Array DataDecl
  -> Array (BackendBindingGroup Ident NeutralExpr)
  -> Array (BackendBindingGroup Ident NeutralExpr)
optimizeTailStepLoops modName dataDecls groups =
  let
    modDotted = unwrap modName
    declsByFull :: Map String DataDecl
    declsByFull = Map.fromFoldable $ map (\d -> Tuple (modDotted <> "." <> d.name) d) dataDecls

    helpers :: Map Ident HelperDef
    helpers = Map.fromFoldable $ Array.concatMap (\g ->
      if g.recursive then []
      else Array.mapMaybe (extractHelper modName) g.bindings) groups
  in
    if Map.isEmpty declsByFull then groups
    else map (\g -> g { bindings = map (\(Tuple n e) -> Tuple n (rewriteInExpr modName declsByFull helpers e)) g.bindings }) groups

extractHelper :: ModuleName -> Tuple Ident NeutralExpr -> Maybe (Tuple Ident HelperDef)
extractHelper modName (Tuple name expr) = do
  ty <- annotation expr
  let sig = arrow ty
  case strip expr of
    CtorDef kind tn cn fieldNames | not (Array.null fieldNames) && Array.length sig.args == Array.length fieldNames ->
      let
        params = Array.mapWithIndex (\i _ -> Tuple (Just (Ident ("__ts_a" <> show i))) (Level i)) fieldNames
        fields = Array.zipWith (\lbl (Tuple ref fTy) -> Tuple lbl (typed fTy (NeutralExpr (Local (fst ref) (snd ref))))) fieldNames (Array.zip params sig.args)
        body = typed sig.result (NeutralExpr (CtorSaturated (Qualified (Just modName) cn) kind tn cn fields))
      in Just (Tuple name { params, paramTys: sig.args, body, retTy: sig.result })
    _ ->
      let lam = abstractions expr
      in if not (Array.null lam.args)
            && Array.length lam.args == Array.length sig.args
            && exprSize lam.body <= 250
            && not (hasEffectOrLetRec lam.body)
         then Just (Tuple name { params: lam.args, paramTys: sig.args, body: lam.body, retTy: sig.result })
         else Nothing

rewriteInExpr :: ModuleName -> Map String DataDecl -> Map Ident HelperDef -> NeutralExpr -> NeutralExpr
rewriteInExpr modName declsByFull helpers = go
  where
  go (NeutralExpr s) = case s of
    LetRec lvl binds body ->
      let
        binds' = map (\(Tuple n r) -> Tuple n (go r)) binds
        body' = go body
      in case NEA.toArray binds' of
        [ Tuple loopName loopRhs ] ->
          case optimizeSingleLetRec modName declsByFull helpers lvl loopName loopRhs body' of
            Just { newRhs, newBody } ->
              NeutralExpr (LetRec lvl (NEA.singleton (Tuple loopName newRhs)) newBody)
            Nothing ->
              NeutralExpr (LetRec lvl binds' body')
        _ -> NeutralExpr (LetRec lvl binds' body')
    other -> NeutralExpr (map go other)

optimizeSingleLetRec
  :: ModuleName
  -> Map String DataDecl
  -> Map Ident HelperDef
  -> Level
  -> Ident
  -> NeutralExpr
  -> NeutralExpr
  -> Maybe { newRhs :: NeutralExpr, newBody :: NeutralExpr }
optimizeSingleLetRec modName declsByFull helpers lvl loopName loopRhs letRecBody = do
  loopTy <- annotation loopRhs
  let
    lam = abstractions loopRhs
    sig = arrow loopTy
  if Array.null lam.args || Array.length lam.args /= Array.length sig.args then Nothing
  else do
    { dispatchIdx, targetTy, targetDecl, pairs, fallback } <- findDispatchParam modName declsByFull lam.args sig.args lam.body
    let
      targetCtors = Map.fromFoldable $ map (\c -> Tuple c.name c) targetDecl.constructors
      ctx :: LoopCtx
      ctx =
        { modName
        , loopName
        , loopLvl: lvl
        , params: lam.args
        , paramTys: sig.args
        , dispatchIdx
        , targetTy
        , targetCtors
        , loopBody: lam.body
        , helpers
        }
    if not (hasReducibleTailCall ctx lam.body) then Nothing
    else
      let
        initNext = max (maxLevel loopRhs) (maxLevel letRecBody) + 1
        Tuple { reducedPairs, reducedFb, steps } nextAfterRed =
          runState (reduceTopArms ctx pairs fallback) initNext
        cleanPairs = map (\(Pair c b) -> Pair c (inlineSingleUseFieldLets b)) reducedPairs
        cleanFb = inlineSingleUseFieldLets reducedFb
        reducedBody = typed sig.result (NeutralExpr (Branch cleanPairs cleanFb))
      in
        if steps == 0 || exprSize reducedBody > 1200 then Nothing
        else
          case tryFastCtorEntry ctx nextAfterRed sig.result cleanPairs cleanFb letRecBody of
            Just res -> Just res
            Nothing ->
              case NEA.fromArray lam.args of
                Just pNE -> Just { newRhs: typed loopTy (NeutralExpr (Abs pNE reducedBody)), newBody: letRecBody }
                Nothing -> Nothing

findDispatchParam
  :: ModuleName
  -> Map String DataDecl
  -> Array Ref
  -> Array ExprType
  -> NeutralExpr
  -> Maybe
       { dispatchIdx :: Int
       , targetTy :: ExprType
       , targetDecl :: DataDecl
       , pairs :: NEA.NonEmptyArray (Pair NeutralExpr)
       , fallback :: NeutralExpr
       }
findDispatchParam modName declsByFull params paramTys body = case strip body of
  Branch pairs fallback ->
    let
      arr = NEA.toArray pairs
      matchParam idx = do
        pRef <- Array.index params idx
        pTy <- Array.index paramTys idx
        fullName <- adtFullName pTy
        decl <- Map.lookup fullName declsByFull
        if Array.length decl.constructors < 2 then Nothing
        else if all (\(Pair cond _) -> isTagCheckOn modName pRef decl cond) arr then
          Just { dispatchIdx: idx, targetTy: pTy, targetDecl: decl, pairs, fallback }
        else Nothing
    in Array.findMap matchParam (Array.range 0 (Array.length params - 1))
  _ -> Nothing

isTagCheckOn :: ModuleName -> Ref -> DataDecl -> NeutralExpr -> Boolean
isTagCheckOn modName pRef decl cond = case strip cond of
  PrimOp (Op1 (OpIsTag (Qualified mbMod (Ident cn))) src)
    | (mbMod == Just modName || mbMod == Nothing)
    , any (\c -> c.name == cn) decl.constructors ->
        case strip src of
          Local mb l -> Tuple mb l == pRef
          _ -> false
  _ -> false

hasReducibleTailCall :: LoopCtx -> NeutralExpr -> Boolean
hasReducibleTailCall ctx = go
  where
  go e@(NeutralExpr s) = case s of
    App _ _ -> checkCall e
    UncurriedApp _ _ -> checkCall e
    Let _ l _ b -> (l /= ctx.loopLvl) && go b
    Branch pairs fb -> any (\(Pair _ b) -> go b) (NEA.toArray pairs) || go fb
    Typed _ inner -> go inner
    Syn.TypeApp inner _ -> go inner
    _ -> false
  checkCall e =
    let call = application e
    in case strip call.head of
      Local (Just n) l | n == ctx.loopName && l == ctx.loopLvl && Array.length call.args == Array.length ctx.params ->
        case Array.index call.args ctx.dispatchIdx of
          Just argJ -> isReducibleArg ctx argJ
          Nothing -> false
      _ -> false

isReducibleArg :: LoopCtx -> NeutralExpr -> Boolean
isReducibleArg ctx e = case strip e of
  CtorSaturated _ _ _ _ _ -> true
  App _ _ ->
    let call = application e
    in case strip call.head of
      Var (Qualified mbMod nm) | mbMod == Just ctx.modName || mbMod == Nothing ->
        case Map.lookup nm ctx.helpers of
          Just h -> sameTargetTy h.retTy ctx.targetTy && Array.length call.args == Array.length h.params
          Nothing -> false
      _ -> false
  _ -> false

reduceTopArms
  :: LoopCtx
  -> NEA.NonEmptyArray (Pair NeutralExpr)
  -> NeutralExpr
  -> FreshM { reducedPairs :: NEA.NonEmptyArray (Pair NeutralExpr), reducedFb :: NeutralExpr, steps :: Int }
reduceTopArms ctx pairs fallback = do
  rPairs <- foldFresh (\acc (Pair cond arm) -> do
    let encCtor = case strip cond of
          PrimOp (Op1 (OpIsTag q) _) -> Just q
          _ -> Nothing
    Tuple arm' st <- reduceInTailPos ctx 14 1 encCtor arm
    pure { out: Array.snoc acc.out (Pair cond arm'), steps: acc.steps + st })
    { out: [], steps: 0 }
    (NEA.toArray pairs)
  Tuple fb' stFb <- reduceInTailPos ctx 14 1 Nothing fallback
  let pairsNE = fromMaybe pairs (NEA.fromArray rPairs.out)
  pure { reducedPairs: pairsNE, reducedFb: fb', steps: rPairs.steps + stFb }

reduceInTailPos :: LoopCtx -> Int -> Int -> Maybe (Qualified Ident) -> NeutralExpr -> FreshM (Tuple NeutralExpr Int)
reduceInTailPos ctx fuel branchBudget encCtor expr@(NeutralExpr s) = case s of
  Typed ty inner -> do
    Tuple inner' st <- reduceInTailPos ctx fuel branchBudget encCtor inner
    pure (Tuple (typed ty inner') st)
  Syn.TypeApp inner ty -> do
    Tuple inner' st <- reduceInTailPos ctx fuel branchBudget encCtor inner
    pure (Tuple (NeutralExpr (Syn.TypeApp inner' ty)) st)
  Let mb l rhs body ->
    if l == ctx.loopLvl then pure (Tuple expr 0)
    else do
      Tuple body' st <- reduceInTailPos ctx fuel branchBudget encCtor body
      pure (Tuple (NeutralExpr (Let mb l rhs body')) st)
  Branch pairs fb -> do
    rPairs <- foldFresh (\acc (Pair c b) -> do
      Tuple b' st <- reduceInTailPos ctx fuel branchBudget encCtor b
      pure { out: Array.snoc acc.out (Pair c b'), steps: acc.steps + st })
      { out: [], steps: 0 }
      (NEA.toArray pairs)
    Tuple fb' stFb <- reduceInTailPos ctx fuel branchBudget encCtor fb
    let pairsNE = fromMaybe pairs (NEA.fromArray rPairs.out)
    pure (Tuple (NeutralExpr (Branch pairsNE fb')) (rPairs.steps + stFb))
  App _ _ -> tryReduceCall ctx fuel branchBudget encCtor expr
  UncurriedApp _ _ -> tryReduceCall ctx fuel branchBudget encCtor expr
  _ -> pure (Tuple expr 0)

tryReduceCall :: LoopCtx -> Int -> Int -> Maybe (Qualified Ident) -> NeutralExpr -> FreshM (Tuple NeutralExpr Int)
tryReduceCall ctx fuel branchBudget encCtor expr =
  let call = application expr
  in case strip call.head of
    Local (Just n) l | n == ctx.loopName && l == ctx.loopLvl && Array.length call.args == Array.length ctx.params ->
      if fuel <= 0 then pure (Tuple expr 0)
      else reduceTailArgs ctx fuel branchBudget encCtor call.args
    _ -> pure (Tuple expr 0)

rebuildTailCall :: LoopCtx -> Array NeutralExpr -> NeutralExpr
rebuildTailCall ctx args =
  let
    loopTy = Func ctx.paramTys (fromMaybe Any (annotation ctx.loopBody))
    head = typed loopTy (NeutralExpr (Local (Just ctx.loopName) ctx.loopLvl))
  in case NEA.fromArray args of
    Just ne -> NeutralExpr (App head ne)
    Nothing -> head

isBranchThroughLets :: NeutralExpr -> Boolean
isBranchThroughLets e = case strip e of
  Branch _ _ -> true
  Let _ _ _ b -> isBranchThroughLets b
  _ -> false

reduceTailArgs :: LoopCtx -> Int -> Int -> Maybe (Qualified Ident) -> Array NeutralExpr -> FreshM (Tuple NeutralExpr Int)
reduceTailArgs ctx fuel branchBudget encCtor args = case Array.index args ctx.dispatchIdx of
  Nothing -> pure (Tuple (rebuildTailCall ctx args) 0)
  Just argJ -> case strip argJ of
    Let mb l rhs inner -> do
      hoisted <- hoistOtherArgs ctx args
      let args' = fromMaybe hoisted.args (Array.updateAt ctx.dispatchIdx inner hoisted.args)
      Tuple innerRed st <- reduceTailArgs ctx fuel branchBudget encCtor args'
      pure (Tuple (wrapLets hoisted.lets (NeutralExpr (Let mb l rhs innerRed))) st)

    Branch pairs fb -> do
      hoisted <- hoistOtherArgs ctx args
      rPairs <- foldFresh (\acc (Pair c b) -> do
        let armArgs = fromMaybe hoisted.args (Array.updateAt ctx.dispatchIdx b hoisted.args)
        Tuple b' st <- reduceTailArgs ctx fuel branchBudget encCtor armArgs
        pure { out: Array.snoc acc.out (Pair c b'), steps: acc.steps + st })
        { out: [], steps: 0 }
        (NEA.toArray pairs)
      let fbArgs = fromMaybe hoisted.args (Array.updateAt ctx.dispatchIdx fb hoisted.args)
      Tuple fb' stFb <- reduceTailArgs ctx fuel branchBudget encCtor fbArgs
      let pairsNE = fromMaybe pairs (NEA.fromArray rPairs.out)
      pure (Tuple (wrapLets hoisted.lets (NeutralExpr (Branch pairsNE fb'))) (rPairs.steps + stFb))

    App _ _ | fuel > 0 ->
      let hCall = application argJ
      in case strip hCall.head of
        Var (Qualified mbMod hName) | mbMod == Just ctx.modName || mbMod == Nothing ->
          case Map.lookup hName ctx.helpers of
            Just h | sameTargetTy h.retTy ctx.targetTy && Array.length hCall.args == Array.length h.params -> do
              inlined <- betaReduceFn ctx.modName h.params h.paramTys h.body hCall.args
              let
                -- If the helper reduced to a `Branch` on a non-known-ctor value, consume
                -- `branchBudget`; if a known-ctor arg collapsed the branch, keep budget!
                isCtorArg a = case strip a of
                  CtorSaturated _ _ _ _ _ -> true
                  _ -> false
                anyArgIsCtor = Array.any isCtorArg hCall.args
                needsBranch = isBranchThroughLets inlined && not anyArgIsCtor
              if needsBranch && branchBudget <= 0 then
                pure (Tuple (rebuildTailCall ctx args) 0)
              else do
                let nextBudget = if needsBranch then branchBudget - 1 else branchBudget
                    args' = fromMaybe args (Array.updateAt ctx.dispatchIdx inlined args)
                Tuple res st <- reduceTailArgs ctx (fuel - 1) nextBudget encCtor args'
                pure (Tuple res (st + 1))
            _ -> pure (Tuple (rebuildTailCall ctx args) 0)
        _ -> pure (Tuple (rebuildTailCall ctx args) 0)

    CtorSaturated ctor _ _ _ fields | fuel > 0 ->
      let
        isClosing = case encCtor of
          Just ec -> sameQualCtor ctx.modName ctor ec
          Nothing -> false
        otherHasCtor = Array.any identity $ Array.mapWithIndex (\i a ->
          i /= ctx.dispatchIdx && case strip a of
            CtorSaturated _ _ _ _ _ -> true
            _ -> false) args
        hasNestedCtor = Array.any (\(Tuple _ f) -> case strip f of
          CtorSaturated _ _ _ _ _ -> true
          _ -> false) fields
      in if isClosing && not otherHasCtor && not hasNestedCtor then
           pure (Tuple (rebuildTailCall ctx args) 0)
         else do
           stepped <- betaReduceFn ctx.modName ctx.params ctx.paramTys ctx.loopBody args
           -- If stepping `loopBody` still branches on an unknown parameter (like an
           -- unknown stack tail `stk`), stop here rather than expanding into a new switch.
           if isBranchThroughLets stepped then
             pure (Tuple (rebuildTailCall ctx args) 0)
           else do
             Tuple res st <- reduceInTailPos ctx (fuel - 1) branchBudget encCtor stepped
             pure (Tuple res (st + 1))

    _ -> pure (Tuple (rebuildTailCall ctx args) 0)

hoistOtherArgs :: LoopCtx -> Array NeutralExpr -> FreshM { lets :: Array (Tuple Ref NeutralExpr), args :: Array NeutralExpr }
hoistOtherArgs ctx args =
  foldFresh (\acc (Tuple i a) ->
    if i == ctx.dispatchIdx || isTrivialAtom a || isLocalFieldProj a then
      pure { lets: acc.lets, args: Array.snoc acc.args a }
    else do
      l <- freshLvl
      let ty = fromMaybe (fromMaybe Any (Array.index ctx.paramTys i)) (annotation a)
          ref = Tuple Nothing l
      pure { lets: Array.snoc acc.lets (Tuple ref a), args: Array.snoc acc.args (typed ty (NeutralExpr (Local Nothing l))) })
    { lets: [], args: [] }
    (Array.mapWithIndex Tuple args)
  where
  isLocalFieldProj e = case strip e of
    Accessor src (GetCtorField _ _ _ _ _ _) -> case strip src of
      Local _ _ -> true
      _ -> false
    _ -> false

tryFastCtorEntry
  :: LoopCtx
  -> Int
  -> ExprType
  -> NEA.NonEmptyArray (Pair NeutralExpr)
  -> NeutralExpr
  -> NeutralExpr
  -> Maybe { newRhs :: NeutralExpr, newBody :: NeutralExpr }
tryFastCtorEntry ctx nextLvl retTy pairs fallback letRecBody = do
  let
    pJRef = fromMaybe (Tuple Nothing (Level 0)) (Array.index ctx.params ctx.dispatchIdx)
    pJExpr = typed ctx.targetTy (NeutralExpr (Local (fst pJRef) (snd pJRef)))

    countCtorTailCalls ctorName = goC
      where
      goC e@(NeutralExpr s) = case s of
        App _ _ -> checkC e
        UncurriedApp _ _ -> checkC e
        _ -> foldl (\acc c -> acc + goC c) 0 s
      checkC e =
        let call = application e
        in case strip call.head of
          Local (Just n) l | n == ctx.loopName && l == ctx.loopLvl && Array.length call.args == Array.length ctx.params ->
            case Array.index call.args ctx.dispatchIdx of
              Just argJ -> case strip argJ of
                CtorSaturated (Qualified mbM (Ident cn)) _ _ _ _
                  | (mbM == Just ctx.modName || mbM == Nothing) && cn == ctorName -> 1
                _ -> 0
              Nothing -> 0
          _ -> foldl (\acc c -> acc + goC c) 0 call.args

    candArms = Array.mapMaybe (\(Pair cond arm) ->
      case strip cond of
        PrimOp (Op1 (OpIsTag q@(Qualified mbM (Ident cn))) _) | mbM == Just ctx.modName || mbM == Nothing -> do
          ctorDecl <- Map.lookup cn ctx.targetCtors
          if not (Array.null ctorDecl.fields)
             && Array.length ctorDecl.fields <= 2
             && all isCopyPrimTy ctorDecl.fields then
            let totalCalls = foldl (\acc (Pair _ a) -> acc + countCtorTailCalls cn a) (countCtorTailCalls cn fallback) (NEA.toArray pairs)
            in if totalCalls > 0 then Just { qualCtor: q, ctorDecl, arm, calls: totalCalls }
               else Nothing
          else Nothing
        _ -> Nothing) (NEA.toArray pairs)

  chosen <- Array.head (Array.sortWith (\c -> negate c.calls) candArms)

  let
    flagRef = Tuple (Just (Ident "__ts_fast")) (Level nextLvl)
    flagExpr = typed Boolean (NeutralExpr (Local (Just (Ident "__ts_fast")) (Level nextLvl)))
    fieldRefs = Array.mapWithIndex (\i _ -> Tuple (Just (Ident ("__ts_f" <> show i))) (Level (nextLvl + 1 + i))) chosen.ctorDecl.fields
    fieldExprs = Array.zipWith (\ref ty -> typed ty (NeutralExpr (Local (fst ref) (snd ref)))) fieldRefs chosen.ctorDecl.fields
    dummyExprs = map dummyForCopyPrim chosen.ctorDecl.fields
    newParams = ctx.params <> [ flagRef ] <> fieldRefs
    newParamTys = ctx.paramTys <> [ Boolean ] <> chosen.ctorDecl.fields
    newLoopTy = Func newParamTys retTy
    newLoopHead = typed newLoopTy (NeutralExpr (Local (Just ctx.loopName) ctx.loopLvl))
    ctorName = chosen.ctorDecl.name
    targetFull = fromMaybe "" (adtFullName ctx.targetTy)
    targetShort = fromMaybe "" (Array.last (String.split (Pattern ".") targetFull))

    rewriteCallsIn :: Boolean -> NeutralExpr -> Maybe NeutralExpr
    rewriteCallsIn allowFast e@(NeutralExpr s) = case s of
      Local (Just n) l | n == ctx.loopName && l == ctx.loopLvl -> Nothing
      App _ _ -> rewriteCall allowFast e
      UncurriedApp _ _ -> rewriteCall allowFast e
      Typed ty inner -> typed ty <$> rewriteCallsIn allowFast inner
      Syn.TypeApp inner ty -> (\i -> NeutralExpr (Syn.TypeApp i ty)) <$> rewriteCallsIn allowFast inner
      Let mb l r b -> do
        r' <- rewriteCallsIn false r
        if l == ctx.loopLvl then Just (NeutralExpr (Let mb l r' b))
        else NeutralExpr <<< Let mb l r' <$> rewriteCallsIn allowFast b
      EffectBind mb l r b -> do
        r' <- rewriteCallsIn false r
        if l == ctx.loopLvl then Just (NeutralExpr (EffectBind mb l r' b))
        else NeutralExpr <<< EffectBind mb l r' <$> rewriteCallsIn allowFast b
      LetRec l bs b ->
        if l == ctx.loopLvl then Just e
        else do
          bs' <- NEA.fromArray =<< Array.foldM (\acc (Tuple nm r) -> (\r' -> Array.snoc acc (Tuple nm r')) <$> rewriteCallsIn false r) [] (NEA.toArray bs)
          b' <- rewriteCallsIn allowFast b
          Just (NeutralExpr (LetRec l bs' b'))
      Branch ps fb -> do
        ps' <- NEA.fromArray =<< Array.foldM (\acc (Pair c b) -> do
          c' <- rewriteCallsIn false c
          b' <- rewriteCallsIn allowFast b
          pure (Array.snoc acc (Pair c' b'))) [] (NEA.toArray ps)
        fb' <- rewriteCallsIn allowFast fb
        Just (NeutralExpr (Branch ps' fb'))
      Abs ps b ->
        if any (\p -> snd p == ctx.loopLvl) (NEA.toArray ps) then Just e
        else NeutralExpr <<< Abs ps <$> rewriteCallsIn false b
      UncurriedAbs ps b ->
        if any (\p -> snd p == ctx.loopLvl) ps then Just e
        else NeutralExpr <<< UncurriedAbs ps <$> rewriteCallsIn false b
      _ -> map NeutralExpr (traverseSyntax (rewriteCallsIn false) s)

    rewriteCall allowFast e =
      let call = application e
      in case strip call.head of
        Local (Just n) l | n == ctx.loopName && l == ctx.loopLvl ->
          if Array.length call.args /= Array.length ctx.params then Nothing
          else do
            args' <- Array.foldM (\acc a -> Array.snoc acc <$> rewriteCallsIn false a) [] call.args
            let extra =
                  if allowFast then
                    case Array.index args' ctx.dispatchIdx of
                      Just argJ -> case strip argJ of
                        CtorSaturated (Qualified mbM (Ident cn)) _ _ _ fields
                          | (mbM == Just ctx.modName || mbM == Nothing)
                          , cn == ctorName
                          , Array.length fields == Array.length chosen.ctorDecl.fields ->
                              let keptArgs = fromMaybe args' (Array.updateAt ctx.dispatchIdx pJExpr args')
                              in { args: keptArgs, flag: typed Boolean (NeutralExpr (Lit (LitBoolean true))), fvals: map snd fields }
                        _ -> { args: args', flag: typed Boolean (NeutralExpr (Lit (LitBoolean false))), fvals: dummyExprs }
                      Nothing -> { args: args', flag: typed Boolean (NeutralExpr (Lit (LitBoolean false))), fvals: dummyExprs }
                  else
                    { args: args', flag: typed Boolean (NeutralExpr (Lit (LitBoolean false))), fvals: dummyExprs }
            ne <- NEA.fromArray (extra.args <> [ extra.flag ] <> extra.fvals)
            Just (typed retTy (NeutralExpr (App newLoopHead ne)))
        _ -> case e of
          NeutralExpr (UncurriedApp fn as) -> do
            fn' <- rewriteCallsIn false fn
            as' <- Array.foldM (\acc a -> Array.snoc acc <$> rewriteCallsIn false a) [] as
            Just (NeutralExpr (UncurriedApp fn' as'))
          NeutralExpr (App fn as) -> do
            fn' <- rewriteCallsIn false fn
            as' <- Array.foldM (\acc a -> Array.snoc acc <$> rewriteCallsIn false a) [] (NEA.toArray as)
            ne <- NEA.fromArray as'
            Just (NeutralExpr (App fn' ne))
          _ -> map NeutralExpr (traverseSyntax (rewriteCallsIn false) (case e of NeutralExpr sy -> sy))

    replaceFastFieldReads :: NeutralExpr -> Maybe NeutralExpr
    replaceFastFieldReads (NeutralExpr s) = case s of
      Typed ty inner -> typed ty <$> replaceFastFieldReads inner
      Syn.TypeApp inner ty -> (\i -> NeutralExpr (Syn.TypeApp i ty)) <$> replaceFastFieldReads inner
      Accessor src acc@(GetCtorField (Qualified mbM (Ident cn)) _ _ _ _ idx)
        | (mbM == Just ctx.modName || mbM == Nothing) && cn == ctorName ->
            case strip src of
              Local mb l | Tuple mb l == pJRef -> Array.index fieldExprs idx
              _ -> (\s' -> NeutralExpr (Accessor s' acc)) <$> replaceFastFieldReads src
      Local mb l | Tuple mb l == pJRef -> Nothing
      _ -> map NeutralExpr (traverseSyntax replaceFastFieldReads s)

  newLetRecBody <- rewriteCallsIn false letRecBody
  fastArmSubst <- replaceFastFieldReads chosen.arm
  fastArm <- rewriteCallsIn true fastArmSubst

  slowPairsRewritten <- NEA.fromArray =<< Array.foldM (\acc (Pair cond arm) ->
    case strip cond of
      PrimOp (Op1 (OpIsTag (Qualified mbM (Ident cn))) _)
        | (mbM == Just ctx.modName || mbM == Nothing) && cn == ctorName ->
            let
              ctorKind = if Map.size ctx.targetCtors == 1 then ProductType else SumType
              projFields = Array.mapWithIndex (\i ty ->
                typed ty (NeutralExpr (Accessor pJExpr (GetCtorField chosen.qualCtor ctorKind (ProperName targetShort) (Ident ctorName) ("value" <> show i) i)))) chosen.ctorDecl.fields
              paramLocals = Array.zipWith (\ref ty -> typed ty (NeutralExpr (Local (fst ref) (snd ref)))) ctx.params ctx.paramTys
              jumpArgs = paramLocals <> [ typed Boolean (NeutralExpr (Lit (LitBoolean true))) ] <> projFields
            in do
              ne <- NEA.fromArray jumpArgs
              pure (Array.snoc acc (Pair cond (typed retTy (NeutralExpr (App newLoopHead ne)))))
      _ -> do
        arm' <- rewriteCallsIn true arm
        pure (Array.snoc acc (Pair cond arm'))) [] (NEA.toArray pairs)
  slowFbRewritten <- rewriteCallsIn true fallback

  let
    slowBranch = typed retTy (NeutralExpr (Branch slowPairsRewritten slowFbRewritten))
    combinedBody = typed retTy (NeutralExpr (Branch (NEA.singleton (Pair flagExpr fastArm)) slowBranch))
  newParamsNE <- NEA.fromArray newParams
  Just
    { newRhs: typed newLoopTy (NeutralExpr (Abs newParamsNE combinedBody))
    , newBody: newLetRecBody
    }
