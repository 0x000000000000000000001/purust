-- | Scalarizes nested Tuple and closed Record product trees carried across tail-recursive loops.
module Purust.Opt.ProductLoopScalarization
  ( optimizeProductLoops
  ) where

import Prelude

import Control.Alternative (guard)
import Control.Monad.State (State, evalState)
import Data.Array as Array
import Data.Array.NonEmpty as NEA
import Data.Foldable (all, any, foldl)
import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe)
import Data.Newtype (unwrap)
import Data.Set (Set)
import Data.Set as Set
import Data.String as String
import Data.String.Pattern (Pattern(..))
import Data.Traversable (traverse)
import Data.Tuple (Tuple(..), fst, snd)
import PureScript.Backend.Optimizer.Convert (BackendBindingGroup)
import PureScript.Backend.Optimizer.CoreFn (ExprType(..), Ident(..), Literal(..), ModuleName, Prop(..), Qualified(..))
import PureScript.Backend.Optimizer.Semantics (NeutralExpr(..))
import PureScript.Backend.Optimizer.Syntax (BackendOperator(..), BackendSyntax(..), Level(..), Pair(..))
import PureScript.Backend.Optimizer.Syntax as Syn
import Purust.Opt.IrHelpers (abstractions, annotation, application, arrow, strip, typed)
import Purust.Opt.ProductLoopScalarization.Compound (tryDecomposeCompoundLet)
import Purust.Opt.ProductLoopScalarization.Shape (LoopRewriteRes, PathStep(..), PrefixLet, ProdBinding, ProductPath, ProductShape(..), SelfTarget, boundLevelsIn, countStateLeaves, flattenShape, freshLevel, hasEffectOrRec, hasLetOrEffectOrRec, inferSimpleScalarTy, intersectShape, isFlatRecordShape, isScalarLeafTy, isTrivialExpr, isTupleQual, isValidTopShape, maximumLevel, mentionsHead, normalizeLeafTy, preserveConcreteOuterType, projectFromBase, projectedRootPath, reconstructShape, sameStructure, shapeFromExpr, subShapeAt, topShapeFromType, topShapeFromTypeIn, traverseMaybe, unwrapTy, widenShapeLeaves, wrapPrefixLets)

type Groups = Array (BackendBindingGroup Ident NeutralExpr)

-- | Scalarizes nested product-tree (`Data.Tuple.Tuple` and closed `Record`)
-- | state parameters in both local `LetRec` tail loops and top-level
-- | self-recursive tail loops into flat scalar/value parameters.
optimizeProductLoops
  :: (String -> String)
  -> Set String
  -> ModuleName
  -> Groups
  -> { bindings :: Groups, workers :: Set Ident }
optimizeProductLoops sanitize reserved moduleName groups =
  let
    groupsAfterLocal = map (\g -> g { bindings = map (\(Tuple nm e) -> Tuple nm (rewriteLocalLetRecs e)) g.bindings }) groups
    existingNames = Set.fromFoldable (Array.concatMap (map fst <<< _.bindings) groupsAfterLocal)
      <> Set.map Ident reserved
    step acc group = case group.bindings of
      [ Tuple original expr ] | group.recursive ->
        case tryScalarizeTopLevel sanitize acc.names moduleName original expr of
          Just res ->
            { names: Set.insert res.workerName acc.names
            , bindings: acc.bindings <>
                [ { recursive: true, bindings: [ Tuple res.workerName res.workerExpr ] }
                , { recursive: false, bindings: [ Tuple original res.wrapperExpr ] }
                ]
            , workers: Set.insert res.workerName acc.workers
            }
          Nothing -> acc { bindings = Array.snoc acc.bindings group }
      _ -> acc { bindings = Array.snoc acc.bindings group }
    finalRes = foldl step { names: existingNames, bindings: [], workers: Set.empty } groupsAfterLocal
  in
    { bindings: finalRes.bindings, workers: finalRes.workers }

freshWorkerName :: (String -> String) -> Set Ident -> Ident -> Int -> Ident
freshWorkerName sanitize names (Ident original) idx =
  let
    cand = original <> "__purust_prod_loop_" <> show idx
    emitted = Set.map (\(Ident n) -> sanitize n) names
  in
    if Set.member (Ident cand) names || Set.member (sanitize cand) emitted
      then freshWorkerName sanitize names (Ident original) (idx + 1)
      else Ident cand

-- | Rewrite a non-tail expression: replace leaf projections of tracked products,
-- | reject self-calls, and either reconstruct `stateLvl` (in base-case exit mode)
-- | or reject any bare escape of a tracked product variable.
rewriteExpr
  :: SelfTarget
  -> Boolean
  -> Map Level ProdBinding
  -> NeutralExpr
  -> State Int (Maybe NeutralExpr)
rewriteExpr target allowExitReconstruct prodEnv = go
  where
  go e@(NeutralExpr syn) =
    if target.isSelfHead e then pure Nothing
    else case projectedRootPath e of
      Just pr | Just pb <- Map.lookup pr.rootLvl prodEnv ->
        case Map.lookup pr.steps pb.leaves of
          Just leafExpr -> pure (Just (preserveConcreteOuterType e leafExpr))
          Nothing ->
            if pr.steps == [] && allowExitReconstruct && pr.rootLvl == target.stateLvl then
              pure (reconstructShape pb.shape pb.leaves)
            else pure Nothing
      _ -> case syn of
        Typed ty inner -> map (map (NeutralExpr <<< Typed ty)) (go inner)
        Syn.TypeApp inner ty -> map (map (\i -> NeutralExpr (Syn.TypeApp i ty))) (go inner)
        Local _ lvl ->
          if Map.member lvl prodEnv then
            if allowExitReconstruct && lvl == target.stateLvl then
              pure (Map.lookup lvl prodEnv >>= \pb -> reconstructShape pb.shape pb.leaves)
            else pure Nothing
          else pure (Just e)
        Var _ -> pure (Just e)
        CtorDef _ _ _ _ -> pure (Just e)
        PrimUndefined -> pure (Just e)
        Fail _ -> pure (Just e)
        Lit lit -> case lit of
          LitArray xs -> map (map (NeutralExpr <<< Lit <<< LitArray)) (traverseMaybe go xs)
          LitRecord ps -> map (map (NeutralExpr <<< Lit <<< LitRecord)) (traverseMaybe (\(Prop k v) -> map (map (Prop k)) (go v)) ps)
          _ -> pure (Just e)
        App fn args -> do
          mbF <- go fn
          mbAs <- traverseMaybe go (NEA.toArray args)
          pure (App <$> mbF <*> (mbAs >>= NEA.fromArray) <#> NeutralExpr)
        UncurriedApp fn args -> do
          mbF <- go fn
          mbAs <- traverseMaybe go args
          pure (UncurriedApp <$> mbF <*> mbAs <#> NeutralExpr)
        UncurriedEffectApp fn args -> do
          mbF <- go fn
          mbAs <- traverseMaybe go args
          pure (UncurriedEffectApp <$> mbF <*> mbAs <#> NeutralExpr)
        Accessor base acc -> map (map (\b -> NeutralExpr (Accessor b acc))) (go base)
        Update base props -> do
          mbB <- go base
          mbPs <- traverseMaybe (\(Prop k v) -> map (map (Prop k)) (go v)) props
          pure (Update <$> mbB <*> mbPs <#> NeutralExpr)
        CtorSaturated q ct tn cn fields ->
          map (map (NeutralExpr <<< CtorSaturated q ct tn cn)) (traverseMaybe (\(Tuple k v) -> map (map (Tuple k)) (go v)) fields)
        PrimOp (Op1 op a) -> map (map (\a' -> NeutralExpr (PrimOp (Op1 op a')))) (go a)
        PrimOp (Op2 op a b) -> do
          mbA <- go a
          mbB <- go b
          pure ((\a' b' -> NeutralExpr (PrimOp (Op2 op a' b'))) <$> mbA <*> mbB)
        Branch arms fb -> do
          mbArms <- traverseMaybe (\(Pair c b) -> Pair <$> go c <*> go b # map (\m -> case m of
            Pair (Just c') (Just b') -> Just (Pair c' b')
            _ -> Nothing)) (NEA.toArray arms)
          mbFb <- go fb
          pure (Branch <$> (mbArms >>= NEA.fromArray) <*> mbFb <#> NeutralExpr)
        Let mbId lvl rhs body -> do
          mbR <- go rhs
          mbB <- rewriteExpr target allowExitReconstruct (Map.delete lvl prodEnv) body
          pure (Let mbId lvl <$> mbR <*> mbB <#> NeutralExpr)
        Abs params body ->
          let paramLvls = Set.fromFoldable (map snd (NEA.toArray params))
              env' = Map.filterKeys (\k -> not (Set.member k paramLvls)) prodEnv
          in map (map (NeutralExpr <<< Abs params)) (rewriteExpr target allowExitReconstruct env' body)
        UncurriedAbs params body ->
          let paramLvls = Set.fromFoldable (map snd params)
              env' = Map.filterKeys (\k -> not (Set.member k paramLvls)) prodEnv
          in map (map (NeutralExpr <<< UncurriedAbs params)) (rewriteExpr target allowExitReconstruct env' body)
        _ -> pure Nothing

-- | Extract the leaf expressions for a subtree of `shape` from `expr`.
extractSubtree
  :: SelfTarget
  -> ProductPath
  -> ProductShape
  -> Map Level ProdBinding
  -> NeutralExpr
  -> State Int (Maybe { prefixLets :: Array PrefixLet, leaves :: Map ProductPath NeutralExpr })
extractSubtree target path shape prodEnv expr =
  case projectedRootPath expr of
    Just pr | Just pb <- Map.lookup pr.rootLvl prodEnv ->
      case subShapeAt pr.steps pb.shape of
        Just subS | sameStructure subS shape ->
          let
            subSpecs = flattenShape shape
            mapped = Array.mapMaybe (\ls ->
              map (\le -> Tuple (path <> ls.path) le) (Map.lookup (pr.steps <> ls.path) pb.leaves)
            ) subSpecs
          in if Array.length mapped == Array.length subSpecs
               then pure (Just { prefixLets: [], leaves: Map.fromFoldable mapped })
               else pure Nothing
        _ -> pure Nothing
    _ -> case strip expr, shape of
      Fail _, _ ->
        pure (Just { prefixLets: [], leaves: Map.fromFoldable (map (\ls -> Tuple (path <> ls.path) expr) (flattenShape shape)) })
      _, PSLeaf leafTy -> do
        mbE <- rewriteExpr target false prodEnv expr
        pure (map (\e' ->
          let finalE = if isScalarLeafTy leafTy then typed leafTy e' else e'
          in { prefixLets: [], leaves: Map.singleton path finalE }
        ) mbE)
      _, PSTuple sa sb -> case strip expr of
        CtorSaturated q _ _ _ [ Tuple _ a, Tuple _ b ] | isTupleQual q -> do
          mbA <- extractSubtree target (Array.snoc path StepFst) sa prodEnv a
          mbB <- extractSubtree target (Array.snoc path StepSnd) sb prodEnv b
          pure ((\ra rb -> { prefixLets: ra.prefixLets <> rb.prefixLets, leaves: Map.union ra.leaves rb.leaves }) <$> mbA <*> mbB)
        App fn args | Var q <- strip fn, isTupleQual q, [ a, b ] <- NEA.toArray args -> do
          mbA <- extractSubtree target (Array.snoc path StepFst) sa prodEnv a
          mbB <- extractSubtree target (Array.snoc path StepSnd) sb prodEnv b
          pure ((\ra rb -> { prefixLets: ra.prefixLets <> rb.prefixLets, leaves: Map.union ra.leaves rb.leaves }) <$> mbA <*> mbB)
        Branch arms fb | not (hasLetOrEffectOrRec expr) && NEA.length arms <= 4 ->
          extractBranchSubtree target path shape prodEnv arms fb
        _ -> pure Nothing
      _, PSRecord fs -> case strip expr of
        Lit (LitRecord props)
          | Array.length props == Array.length fs
          , Array.length (Array.nub (map (\(Prop k _) -> k) props)) == Array.length props ->
              let propMap = Map.fromFoldable (map (\(Prop k v) -> Tuple k v) props)
              in do
                mbItems <- traverseMaybe (\(Tuple k subS) -> case Map.lookup k propMap of
                  Nothing -> pure Nothing
                  Just v -> extractSubtree target (Array.snoc path (StepProp k)) subS prodEnv v
                ) fs
                pure (map (\items ->
                  { prefixLets: Array.concatMap _.prefixLets items
                  , leaves: foldl (\m it -> Map.union m it.leaves) Map.empty items
                  }) mbItems)
        Update base props
          | not (Array.null props)
          , Array.length (Array.nub (map (\(Prop k _) -> k) props)) == Array.length props -> do
              mbBase <- extractSubtree target path shape prodEnv base
              case mbBase of
                Nothing -> pure Nothing
                Just rb -> do
                  mbOvers <- traverseMaybe (\(Prop k v) -> case Array.find (\(Tuple fk _) -> fk == k) fs of
                    Nothing -> pure Nothing
                    Just (Tuple _ subS) -> extractSubtree target (Array.snoc path (StepProp k)) subS prodEnv v
                  ) props
                  pure (map (\overs ->
                    { prefixLets: rb.prefixLets <> Array.concatMap _.prefixLets overs
                    , leaves: foldl (\m it -> Map.union it.leaves m) rb.leaves overs
                    }) mbOvers)
        Branch arms fb | not (hasLetOrEffectOrRec expr) && NEA.length arms <= 4 ->
          extractBranchSubtree target path shape prodEnv arms fb
        _ -> pure Nothing

extractBranchSubtree
  :: SelfTarget
  -> ProductPath
  -> ProductShape
  -> Map Level ProdBinding
  -> NEA.NonEmptyArray (Pair NeutralExpr)
  -> NeutralExpr
  -> State Int (Maybe { prefixLets :: Array PrefixLet, leaves :: Map ProductPath NeutralExpr })
extractBranchSubtree target path shape prodEnv arms fb = do
  mbFb <- extractSubtree target path shape prodEnv fb
  case mbFb of
    Nothing -> pure Nothing
    Just rFb -> do
      mbArmRes <- traverseMaybe (\(Pair c b) -> do
        mbC <- rewriteExpr target false prodEnv c
        mbB <- extractSubtree target path shape prodEnv b
        case mbC, mbB of
          Just c', Just rb ->
            if isTrivialExpr c' then
              pure (Just { condLet: [], condExpr: c', res: rb })
            else do
              lvl <- freshLevel
              let cRef = typed Boolean (NeutralExpr (Local Nothing lvl))
              pure (Just { condLet: [ { mbId: Nothing, lvl, rhs: typed Boolean c' } ], condExpr: cRef, res: rb })
          _, _ -> pure Nothing
      ) (NEA.toArray arms)
      case mbArmRes of
        Nothing -> pure Nothing
        Just armItems ->
          let
            allPrefix = Array.concatMap (\it -> it.condLet <> it.res.prefixLets) armItems <> rFb.prefixLets
            specs = flattenShape shape
            buildLeaf ls =
              let fullPath = path <> ls.path
              in do
                fbLeaf <- Map.lookup fullPath rFb.leaves
                armPairs <- traverse (\it -> map (\e -> Pair it.condExpr e) (Map.lookup fullPath it.res.leaves)) armItems
                nePairs <- NEA.fromArray armPairs
                let
                  sameSimple a b = case strip a, strip b of
                    Lit (LitInt x), Lit (LitInt y) -> x == y
                    Lit (LitBoolean x), Lit (LitBoolean y) -> x == y
                    Lit (LitNumber x), Lit (LitNumber y) -> x == y
                    Lit (LitChar x), Lit (LitChar y) -> x == y
                    Local _ l1, Local _ l2 -> l1 == l2
                    _, _ -> false
                let allSame = all (\(Pair _ e) -> sameSimple e fbLeaf) armPairs
                let combined = if allSame then fbLeaf else
                      let br = NeutralExpr (Branch nePairs fbLeaf)
                      in if isScalarLeafTy ls.ty then typed ls.ty br else br
                pure (Tuple fullPath combined)
          in case traverse buildLeaf specs of
            Nothing -> pure Nothing
            Just leafPairs ->
              pure (Just { prefixLets: allPrefix, leaves: Map.fromFoldable leafPairs })

-- | Rewrite the tail-position body of a loop whose state parameter is scalarized.
rewriteLoopTail
  :: SelfTarget
  -> Map Level ProdBinding
  -> NeutralExpr
  -> State Int (Maybe LoopRewriteRes)
rewriteLoopTail target prodEnv expr = case expr of
  NeutralExpr (Typed ty inner) -> do
    mb <- rewriteLoopTail target prodEnv inner
    pure (map (\r -> r { expr = NeutralExpr (Typed ty r.expr) }) mb)
  NeutralExpr (Syn.TypeApp inner ty) -> do
    mb <- rewriteLoopTail target prodEnv inner
    pure (map (\r -> r { expr = NeutralExpr (Syn.TypeApp r.expr ty) }) mb)
  NeutralExpr (Branch arms fb) -> do
    mbArms <- traverseMaybe (\(Pair c b) -> do
      mbC <- rewriteExpr target false prodEnv c
      mbB <- rewriteLoopTail target prodEnv b
      pure ((\c' rb -> { pair: Pair c' rb.expr, sawSelfCall: rb.sawSelfCall, sawUpdate: rb.sawUpdate }) <$> mbC <*> mbB)) (NEA.toArray arms)
    mbFb <- rewriteLoopTail target prodEnv fb
    pure ((\as' rFb ->
      { expr: NeutralExpr (Branch (map _.pair as') rFb.expr)
      , sawSelfCall: rFb.sawSelfCall || any _.sawSelfCall (NEA.toArray as')
      , sawUpdate: rFb.sawUpdate || any _.sawUpdate (NEA.toArray as')
      }) <$> (mbArms >>= NEA.fromArray) <*> mbFb)
  NeutralExpr (Let mbId lvl rhs body) ->
    let
      tryDecompose =
        let
          mbProjSubShape = do
            pr <- projectedRootPath rhs
            pb <- Map.lookup pr.rootLvl prodEnv
            subS <- subShapeAt pr.steps pb.shape
            guard (isValidTopShape subS)
            pure subS
          isProdCtor = case mbProjSubShape of
            Just _ -> true
            Nothing -> case strip rhs of
              Lit (LitRecord _) -> true
              CtorSaturated q _ _ _ [ _, _ ] -> isTupleQual q
              Update base _ -> case projectedRootPath base of
                Just pr -> Map.member pr.rootLvl prodEnv
                Nothing -> false
              _ -> false
        in if not isProdCtor || hasEffectOrRec rhs || mentionsHead target.isSelfHead rhs then pure Nothing
           else do
             let mbRhsShape = case mbProjSubShape of
                   Just s -> Just s
                   Nothing -> case strip rhs of
                     Update base _ -> case projectedRootPath base of
                       Just pr -> Map.lookup pr.rootLvl prodEnv >>= \pb -> subShapeAt pr.steps pb.shape
                       Nothing -> Nothing
                     _ ->
                       let s = case annotation rhs >>= topShapeFromType of
                             Just ts -> ts
                             Nothing -> shapeFromExpr 0 Map.empty rhs
                       in if isValidTopShape s then Just s else Nothing
             case mbRhsShape of
               Nothing -> pure Nothing
               Just rhsShape -> do
                 mbExt <- extractSubtree target [] rhsShape prodEnv rhs
                 case mbExt of
                   Nothing -> pure Nothing
                   Just ext -> do
                     let specs = flattenShape rhsShape
                     boundInfo <- foldl (\mAcc ls -> do
                       acc <- mAcc
                       case Map.lookup ls.path ext.leaves of
                         Nothing -> pure acc
                         Just leafVal ->
                           if isTrivialExpr leafVal then
                             pure (acc { leafMap = Map.insert ls.path leafVal acc.leafMap })
                           else do
                             lLvl <- freshLevel
                             let lExpr = if isScalarLeafTy ls.ty
                                   then typed ls.ty (NeutralExpr (Local Nothing lLvl))
                                   else NeutralExpr (Local Nothing lLvl)
                             pure
                               { lets: Array.snoc acc.lets { mbId: Nothing, lvl: lLvl, rhs: leafVal }
                               , leafMap: Map.insert ls.path lExpr acc.leafMap
                               }
                     ) (pure { lets: ext.prefixLets, leafMap: Map.empty }) specs
                     let env' = Map.insert lvl { shape: rhsShape, leaves: boundInfo.leafMap } prodEnv
                     mbBody <- rewriteLoopTail target env' body
                     pure (map (\rb -> rb { expr = wrapPrefixLets target.workerRetTy boundInfo.lets rb.expr }) mbBody)
    in do
      mbDecomp <- tryDecompose
      case mbDecomp of
        Just res -> pure (Just res)
        Nothing -> do
          mbCompound <- tryDecomposeCompoundLet { rewriteExpr, extractSubtree, rewriteLoopTail } target prodEnv lvl rhs body
          case mbCompound of
            Just res -> pure (Just res)
            Nothing -> do
              mbRhs <- rewriteExpr target false prodEnv rhs
              case mbRhs of
                Nothing -> pure Nothing
                Just rhs' -> do
                  mbBody <- rewriteLoopTail target (Map.delete lvl prodEnv) body
                  pure (map (\rb -> rb { expr = NeutralExpr (Let mbId lvl rhs' rb.expr) }) mbBody)
  _ ->
    let call = application expr
    in if target.isSelfHead call.head then
      if Array.length call.args /= target.arity then pure Nothing
      else case Array.index call.args target.paramIdx of
        Nothing -> pure Nothing
        Just stateArg ->
          let
            isLetOrBranch = case strip stateArg of
              Let _ _ _ _ -> true
              Branch _ _ -> true
              _ -> false
          in if isLetOrBranch && not (hasEffectOrRec stateArg) && not (mentionsHead target.isSelfHead stateArg) && countStateLeaves stateArg <= 16 then
            pushSelfCallIntoArg target prodEnv call stateArg
          else
            let
              isUnchanged = case strip stateArg of
                Local _ l -> l == target.stateLvl
                _ -> false
            in do
              mbOtherArgs <- traverseMaybe (\(Tuple i a) ->
                if i == target.paramIdx then pure (Just a)
                else rewriteExpr target false prodEnv a
              ) (Array.mapWithIndex Tuple call.args)
              mbExt <- extractSubtree target [] target.targetShape prodEnv stateArg
              case mbOtherArgs, mbExt of
                Just otherArgs, Just ext ->
                  case traverse (\ls -> Map.lookup ls.path ext.leaves) target.targetLeaves of
                    Nothing -> pure Nothing
                    Just leafArgs ->
                      let allArgs = Array.take target.paramIdx otherArgs <> leafArgs <> Array.drop (target.paramIdx + 1) otherArgs
                      in pure (map (\neArgs ->
                        let appNode = typed target.workerRetTy (NeutralExpr (App target.emitSelfHead neArgs))
                        in { expr: wrapPrefixLets target.workerRetTy ext.prefixLets appNode, sawSelfCall: true, sawUpdate: not isUnchanged }
                      ) (NEA.fromArray allArgs))
                _, _ -> pure Nothing
    else do
      mbExit <- rewriteExpr target true prodEnv expr
      pure (map (\e' -> { expr: e', sawSelfCall: false, sawUpdate: false }) mbExit)

pushSelfCallIntoArg
  :: SelfTarget
  -> Map Level ProdBinding
  -> { head :: NeutralExpr, args :: Array NeutralExpr }
  -> NeutralExpr
  -> State Int (Maybe LoopRewriteRes)
pushSelfCallIntoArg target prodEnv call stateArg = do
  let shadowedInState = boundLevelsIn stateArg
  mbOtherArgs <- traverseMaybe (\(Tuple i a) ->
    if i == target.paramIdx then pure (Just { lets: [], expr: a })
    else do
      mbA <- rewriteExpr target false prodEnv a
      case mbA of
        Nothing -> pure Nothing
        Just a' ->
          let canReuseDirectly = case strip a' of
                Lit (LitInt _) -> true
                Lit (LitNumber _) -> true
                Lit (LitBoolean _) -> true
                Lit (LitChar _) -> true
                Local _ l -> not (Map.member l prodEnv) && not (Set.member l shadowedInState)
                _ -> false
          in if canReuseDirectly then
            pure (Just { lets: [], expr: a' })
          else do
            argLvl <- freshLevel
            let ref0 = NeutralExpr (Local Nothing argLvl)
                refE = case annotation a' of
                  Just t | isScalarLeafTy (unwrapTy t) -> typed (unwrapTy t) ref0
                  _ -> ref0
            pure (Just { lets: [ { mbId: Nothing, lvl: argLvl, rhs: a' } ], expr: refE })
  ) (Array.mapWithIndex Tuple call.args)
  case mbOtherArgs of
    Nothing -> pure Nothing
    Just items ->
      let
        prefixLets = Array.concatMap _.lets items
        fixedArgs = map _.expr items
        mkSelf leaf = case Array.updateAt target.paramIdx leaf fixedArgs >>= NEA.fromArray of
          Just ne -> NeutralExpr (App call.head ne)
          Nothing -> leaf
        pushInto e = case e of
          NeutralExpr (Typed _ inner) -> pushInto inner
          NeutralExpr (Syn.TypeApp inner _) -> pushInto inner
          NeutralExpr (Fail _) -> e
          NeutralExpr (Let mbId lvl rhs b) -> NeutralExpr (Let mbId lvl rhs (pushInto b))
          NeutralExpr (Branch arms fb) ->
            NeutralExpr (Branch (map (\(Pair c b) -> Pair c (pushInto b)) arms) (pushInto fb))
          _ -> mkSelf e
      in do
        mbRes <- rewriteLoopTail target prodEnv (pushInto stateArg)
        pure (map (\r -> r { expr = wrapPrefixLets target.workerRetTy prefixLets r.expr }) mbRes)

collectNonMatchingScalarLeaves :: Map Level ExprType -> SelfTarget -> NeutralExpr -> Set ProductPath
collectNonMatchingScalarLeaves initLocals target = go initLocals
  where
  leafCount = Array.length target.targetLeaves
  go lTys expr = case expr of
    NeutralExpr (Let _ lvl rhs b) ->
      let t = inferWithLocals lTys rhs
      in Set.union (go lTys rhs) (go (Map.insert lvl t lTys) b)
    NeutralExpr (Branch arms fb) ->
      let fromArms = foldl (\acc (Pair c b) -> Set.union acc (Set.union (go lTys c) (go lTys b))) Set.empty (NEA.toArray arms)
      in Set.union fromArms (go lTys fb)
    NeutralExpr (Typed _ inner) -> go lTys inner
    NeutralExpr (Syn.TypeApp inner _) -> go lTys inner
    _ ->
      let call = application expr
      in if target.isSelfHead call.head then
        let leafArgs = Array.slice target.paramIdx (target.paramIdx + leafCount) call.args
        in foldl (\acc (Tuple ls arg) ->
          if isScalarLeafTy ls.ty && inferWithLocals lTys arg /= ls.ty
            then Set.insert ls.path acc
            else acc
        ) Set.empty (Array.zip target.targetLeaves leafArgs)
      else Set.empty

  inferWithLocals lTys e = case e of
    NeutralExpr (Typed ty inner) ->
      let u = unwrapTy ty
      in if isScalarLeafTy u then u else inferWithLocals lTys inner
    NeutralExpr (Syn.TypeApp inner _) -> inferWithLocals lTys inner
    NeutralExpr (Local _ lvl) -> fromMaybe Any (Map.lookup lvl lTys)
    NeutralExpr (Branch arms fb) ->
      let fbT = inferWithLocals lTys fb
      in if isScalarLeafTy fbT && all (\(Pair _ b) -> inferWithLocals lTys b == fbT) (NEA.toArray arms)
           then fbT else Any
    NeutralExpr (Let _ lvl rhs b) ->
      inferWithLocals (Map.insert lvl (inferWithLocals lTys rhs) lTys) b
    _ -> inferSimpleScalarTy e

-- | Pass B: Top-level self-recursive tail loop product-tree scalarization.
tryScalarizeTopLevel
  :: (String -> String)
  -> Set Ident
  -> ModuleName
  -> Ident
  -> NeutralExpr
  -> Maybe { workerName :: Ident, workerExpr :: NeutralExpr, wrapperExpr :: NeutralExpr }
tryScalarizeTopLevel sanitize existingNames moduleName original expr = do
  guard (not (String.contains (Pattern "__purust_") (unwrap original)))
  origType <- annotation expr
  let sig = arrow origType
      lam = abstractions expr
      arity = Array.length lam.args
  guard (arity >= 1 && arity == Array.length sig.args)
  guard (Array.length (Array.nub (map snd lam.args)) == arity)
  origParamsNE <- NEA.fromArray lam.args
  let
    isSelf (NeutralExpr syn) = case syn of
      Var (Qualified owner nm) -> nm == original && (owner == Nothing || owner == Just moduleName)
      Typed _ inner -> isSelf inner
      Syn.TypeApp inner _ -> isSelf inner
      _ -> false
    workerName = freshWorkerName sanitize existingNames original 0
    tryParam idx = do
      pTy <- Array.index sig.args idx
      shape <- topShapeFromTypeIn lam.body pTy
      let returnsClosedRec = case unwrapTy sig.result of
            Record (Row _ Nothing) -> true
            _ -> false
      guard (not (isFlatRecordShape shape && returnsClosedRec))
      let leafSpecs = flattenShape shape
          leafCount = Array.length leafSpecs
      guard (arity - 1 + leafCount <= 12)
      pRef@(Tuple _ stateLvl) <- Array.index lam.args idx
      let
        nextLvl0 = maximumLevel expr + 1
        leafRefs = Array.mapWithIndex (\i ls ->
          { path: ls.path, ty: ls.ty, ref: Tuple Nothing (Level (nextLvl0 + i)) }
        ) leafSpecs
        workerArgTys = Array.take idx sig.args <> map _.ty leafSpecs <> Array.drop (idx + 1) sig.args
        workerType = Func workerArgTys sig.result
        workerParamsArr = Array.take idx lam.args <> map _.ref leafRefs <> Array.drop (idx + 1) lam.args
      workerParamsNE <- NEA.fromArray workerParamsArr
      let
        emitSelfHead = typed workerType (NeutralExpr (Var (Qualified (Just moduleName) workerName)))
        target =
          { isSelfHead: isSelf
          , emitSelfHead
          , arity
          , paramIdx: idx
          , stateLvl
          , targetShape: shape
          , targetLeaves: leafSpecs
          , workerRetTy: sig.result
          }
        initLeafMap = Map.fromFoldable (map (\lr ->
          let le = if isScalarLeafTy lr.ty then typed lr.ty (NeutralExpr (Local (fst lr.ref) (snd lr.ref)))
                   else NeutralExpr (Local (fst lr.ref) (snd lr.ref))
          in Tuple lr.path le
        ) leafRefs)
        initEnv = Map.singleton stateLvl { shape, leaves: initLeafMap }
      res <- evalState (rewriteLoopTail target initEnv lam.body) (nextLvl0 + leafCount)
      guard (res.sawSelfCall && res.sawUpdate)
      let
        pLocal = typed pTy (NeutralExpr (Local (fst pRef) (snd pRef)))
        wrapLeafLets = Array.mapWithIndex (\i ls ->
          let lvl = Level (nextLvl0 + i)
              proj = projectFromBase pLocal shape ls.path
              refE = if isScalarLeafTy ls.ty then typed ls.ty (NeutralExpr (Local Nothing lvl))
                     else NeutralExpr (Local Nothing lvl)
          in { pl: { mbId: Nothing, lvl, rhs: proj }, arg: refE }
        ) leafSpecs
        origArgExprs = Array.zipWith (\t (Tuple mb l) -> typed t (NeutralExpr (Local mb l))) sig.args lam.args
        callArgs = Array.take idx origArgExprs <> map _.arg wrapLeafLets <> Array.drop (idx + 1) origArgExprs
      callArgsNE <- NEA.fromArray callArgs
      let
        workerCall = typed sig.result (NeutralExpr (App emitSelfHead callArgsNE))
        wrapperBody = wrapPrefixLets sig.result (map _.pl wrapLeafLets) workerCall
      pure
        { workerName
        , workerExpr: typed workerType (NeutralExpr (Abs workerParamsNE res.expr))
        , wrapperExpr: typed origType (NeutralExpr (Abs origParamsNE wrapperBody))
        }
  Array.findMap tryParam (Array.range 0 (arity - 1))

-- | Pass A: Local `LetRec` singleton tail-loop product-tree scalarization.
rewriteLocalLetRecs :: NeutralExpr -> NeutralExpr
rewriteLocalLetRecs (NeutralExpr syn) = case syn of
  LetRec recLvl binds letBody ->
    let
      binds' = map (\(Tuple id rhs) -> Tuple id (rewriteLocalLetRecs rhs)) binds
      letBody' = rewriteLocalLetRecs letBody
    in case NEA.toArray binds' of
      [ Tuple fnIdent fnExpr ] ->
        case tryScalarizeLocalLetRec recLvl fnIdent fnExpr letBody' of
          Just rewritten -> rewritten
          Nothing -> NeutralExpr (LetRec recLvl binds' letBody')
      _ -> NeutralExpr (LetRec recLvl binds' letBody')
  _ -> NeutralExpr (map rewriteLocalLetRecs syn)

tryScalarizeLocalLetRec :: Level -> Ident -> NeutralExpr -> NeutralExpr -> Maybe NeutralExpr
tryScalarizeLocalLetRec recLvl fnIdent fnExpr letBody = do
  let
    lam = abstractions fnExpr
    arity = Array.length lam.args
  guard (arity >= 1 && Array.length (Array.nub (map snd lam.args)) == arity)
  let
    isSelf (NeutralExpr s) = case s of
      Local _ l -> l == recLvl
      Typed _ inner -> isSelf inner
      Syn.TypeApp inner _ -> isSelf inner
      _ -> false
  entryCalls <- collectSaturatedCalls isSelf arity letBody
  guard (not (Array.null entryCalls))
  let
    fnRetTy = fromMaybe Any (map (\t -> (arrow t).result) (annotation fnExpr))
    fnArgTys = case annotation fnExpr of
      Just t ->
        let as = (arrow t).args
        in if Array.length as == arity then as else Array.replicate arity Any
      Nothing -> Array.replicate arity Any
    tryParam idx = do
      Tuple _ stateLvl <- Array.index lam.args idx
      entryArgs <- traverse (\args -> Array.index args idx) entryCalls
      let inferredShapes = map (shapeFromExpr 0 Map.empty) entryArgs
      shape0 <- case Array.uncons inferredShapes of
        Nothing -> Nothing
        Just { head, tail } -> foldl (\mAcc s -> mAcc >>= intersectShape s) (Just head) tail
      shape <- if isValidTopShape shape0 then Just shape0
               else Array.index fnArgTys idx >>= topShapeFromType
      let
        runWithShape curShape = do
          let leafSpecs = flattenShape curShape
              leafCount = Array.length leafSpecs
          guard (arity - 1 + leafCount <= 12)
          let
            nextLvl0 = max (maximumLevel fnExpr) (maximumLevel letBody) + 1
            leafRefs = Array.mapWithIndex (\i ls ->
              { path: ls.path, ty: ls.ty, ref: Tuple Nothing (Level (nextLvl0 + i)) }
            ) leafSpecs
            newFnArgTys = Array.take idx fnArgTys <> map _.ty leafSpecs <> Array.drop (idx + 1) fnArgTys
            newFnTy = Func newFnArgTys fnRetTy
            newParamsArr = Array.take idx lam.args <> map _.ref leafRefs <> Array.drop (idx + 1) lam.args
          newParamsNE <- NEA.fromArray newParamsArr
          let
            emitSelfHead = typed newFnTy (NeutralExpr (Local (Just fnIdent) recLvl))
            target =
              { isSelfHead: isSelf
              , emitSelfHead
              , arity
              , paramIdx: idx
              , stateLvl
              , targetShape: curShape
              , targetLeaves: leafSpecs
              , workerRetTy: fnRetTy
              }
            initLeafMap = Map.fromFoldable (map (\lr ->
              let le = if isScalarLeafTy lr.ty then typed lr.ty (NeutralExpr (Local (fst lr.ref) (snd lr.ref)))
                       else NeutralExpr (Local (fst lr.ref) (snd lr.ref))
              in Tuple lr.path le
            ) leafRefs)
            initEnv = Map.singleton stateLvl { shape: curShape, leaves: initLeafMap }
            runSt = do
              mbBodyRes <- rewriteLoopTail target initEnv lam.body
              case mbBodyRes of
                Nothing -> pure Nothing
                Just bodyRes ->
                  if not (bodyRes.sawSelfCall && bodyRes.sawUpdate) then pure Nothing
                  else do
                    mbLetBody <- rewriteEntryCalls target letBody
                    let seedTys = Map.fromFoldable
                          (Array.zipWith (\(Tuple _ l) t -> Tuple l (normalizeLeafTy t)) lam.args fnArgTys
                            <> map (\lr -> Tuple (snd lr.ref) lr.ty) leafRefs)
                    pure (map (\lb' -> { bodyRes, lb', newFnTy, newParamsNE, target, seedTys }) mbLetBody)
          evalState runSt (nextLvl0 + leafCount)
      r1 <- runWithShape shape
      let badLeaves = collectNonMatchingScalarLeaves r1.seedTys r1.target r1.bodyRes.expr
      finalR <- if Set.isEmpty badLeaves then Just r1
                else runWithShape (widenShapeLeaves badLeaves shape)
      let newFnExpr = typed finalR.newFnTy (NeutralExpr (Abs finalR.newParamsNE finalR.bodyRes.expr))
      pure (NeutralExpr (LetRec recLvl (NEA.singleton (Tuple fnIdent newFnExpr)) finalR.lb'))
  Array.findMap tryParam (Array.range 0 (arity - 1))

collectSaturatedCalls :: (NeutralExpr -> Boolean) -> Int -> NeutralExpr -> Maybe (Array (Array NeutralExpr))
collectSaturatedCalls isSelf arity = go
  where
  go e@(NeutralExpr syn) =
    if isSelf e then Nothing
    else case syn of
      App _ _ ->
        let call = application e
        in if isSelf call.head then
          if Array.length call.args == arity then do
            nested <- traverse go call.args
            pure (Array.cons call.args (Array.concat nested))
          else Nothing
        else do
          fromHead <- go call.head
          fromArgs <- traverse go call.args
          pure (fromHead <> Array.concat fromArgs)
      UncurriedApp _ _ ->
        let call = application e
        in if isSelf call.head then Nothing
        else do
          fromHead <- go call.head
          fromArgs <- traverse go call.args
          pure (fromHead <> Array.concat fromArgs)
      _ -> map Array.concat (traverse go (Array.fromFoldable syn))

rewriteEntryCalls :: SelfTarget -> NeutralExpr -> State Int (Maybe NeutralExpr)
rewriteEntryCalls target = go
  where
  go e@(NeutralExpr syn) =
    if target.isSelfHead e then pure Nothing
    else case syn of
      Typed ty inner -> map (map (NeutralExpr <<< Typed ty)) (go inner)
      Syn.TypeApp inner ty -> map (map (\i -> NeutralExpr (Syn.TypeApp i ty))) (go inner)
      App _ _ ->
        let call = application e
        in if target.isSelfHead call.head then
          if Array.length call.args /= target.arity then pure Nothing
          else do
            mbArgs <- traverseMaybe go call.args
            case mbArgs >>= \as -> Tuple as <$> Array.index as target.paramIdx of
              Nothing -> pure Nothing
              Just (Tuple args' entryArg) -> do
                mbExt <- extractSubtree target [] target.targetShape Map.empty entryArg
                case mbExt of
                  Just ext -> case traverse (\ls -> Map.lookup ls.path ext.leaves) target.targetLeaves of
                    Nothing -> pure Nothing
                    Just leafArgs ->
                      let allArgs = Array.take target.paramIdx args' <> leafArgs <> Array.drop (target.paramIdx + 1) args'
                      in pure (map (\ne -> wrapPrefixLets target.workerRetTy ext.prefixLets (typed target.workerRetTy (NeutralExpr (App target.emitSelfHead ne)))) (NEA.fromArray allArgs))
                  Nothing -> do
                    baseLvl <- freshLevel
                    let
                      baseLocal = NeutralExpr (Local Nothing baseLvl)
                      baseLet = { mbId: Nothing, lvl: baseLvl, rhs: entryArg }
                      leafArgs = map (\ls -> projectFromBase baseLocal target.targetShape ls.path) target.targetLeaves
                      allArgs = Array.take target.paramIdx args' <> leafArgs <> Array.drop (target.paramIdx + 1) args'
                    pure (map (\ne -> wrapPrefixLets target.workerRetTy [ baseLet ] (typed target.workerRetTy (NeutralExpr (App target.emitSelfHead ne)))) (NEA.fromArray allArgs))
        else do
          mbH <- go call.head
          mbAs <- traverseMaybe go call.args
          pure (App <$> mbH <*> (mbAs >>= NEA.fromArray) <#> NeutralExpr)
      Let mbId lvl rhs body -> do
        mbR <- go rhs
        mbB <- go body
        pure (Let mbId lvl <$> mbR <*> mbB <#> NeutralExpr)
      Branch arms fb -> do
        mbAs <- traverseMaybe (\(Pair c b) -> do
          mbC <- go c
          mbB <- go b
          pure (Pair <$> mbC <*> mbB)) (NEA.toArray arms)
        mbFb <- go fb
        pure (Branch <$> (mbAs >>= NEA.fromArray) <*> mbFb <#> NeutralExpr)
      Accessor b acc -> map (map (\b' -> NeutralExpr (Accessor b' acc))) (go b)
      PrimOp (Op1 op a) -> map (map (\a' -> NeutralExpr (PrimOp (Op1 op a')))) (go a)
      PrimOp (Op2 op a b) -> do
        mbA <- go a
        mbB <- go b
        pure ((\a' b' -> NeutralExpr (PrimOp (Op2 op a' b'))) <$> mbA <*> mbB)
      CtorSaturated q ct tn cn fields ->
        map (map (NeutralExpr <<< CtorSaturated q ct tn cn)) (traverseMaybe (\(Tuple k v) -> map (map (Tuple k)) (go v)) fields)
      Lit (LitArray xs) -> map (map (NeutralExpr <<< Lit <<< LitArray)) (traverseMaybe go xs)
      Lit (LitRecord ps) -> map (map (NeutralExpr <<< Lit <<< LitRecord)) (traverseMaybe (\(Prop k v) -> map (map (Prop k)) (go v)) ps)
      Update b ps -> do
        mbB <- go b
        mbPs <- traverseMaybe (\(Prop k v) -> map (map (Prop k)) (go v)) ps
        pure (Update <$> mbB <*> mbPs <#> NeutralExpr)
      _ ->
        if mentionsHead target.isSelfHead e then pure Nothing
        else pure (Just e)
