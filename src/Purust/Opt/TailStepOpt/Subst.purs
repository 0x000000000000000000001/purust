-- | Capture-avoiding beta-reduction, known-constructor simplification, and
-- | syntax traversal helpers for `Purust.TailStepOpt`.
module Purust.Opt.TailStepOpt.Subst
  ( FreshM
  , Ref
  , abstractions
  , betaReduceFn
  , exprSize
  , foldFresh
  , freshLvl
  , hasEffectOrLetRec
  , hoistCtorLeaves
  , inlineSingleUseFieldLets
  , isTrivialAtom
  , maxLevel
  , sameQualCtor
  , substSimplify
  , traverseSyntax
  , wrapLets
  , module IrReExport
  ) where

import Prelude
import Control.Monad.State (State, get, put)
import Data.Array as Array
import Data.Array.NonEmpty as NEA
import Data.Foldable (any, foldl, foldr)
import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe)
import Data.Tuple (Tuple(..), snd)
import PureScript.Backend.Optimizer.CoreFn (ExprType(..), Ident, Literal(..), ModuleName, Qualified(..))
import PureScript.Backend.Optimizer.CoreFn as CoreFn
import PureScript.Backend.Optimizer.Semantics (NeutralExpr(..))
import PureScript.Backend.Optimizer.Syntax (BackendAccessor(..), BackendOperator(..), BackendOperator1(..), BackendSyntax(..), Level(..), Pair(..))
import PureScript.Backend.Optimizer.Syntax as Syn
import Purust.Opt.IrHelpers (abstractionsAll, annotation, deleteLevel, strip, typed)
import Purust.Opt.IrHelpers (annotation, application, arrow, deleteLevel, strip, typed) as IrReExport

type Ref = Tuple (Maybe Ident) Level
type FreshM = State Int

freshLvl :: FreshM Level
freshLvl = do
  n <- get
  put (n + 1)
  pure (Level n)

foldFresh :: forall a b. (b -> a -> FreshM b) -> b -> Array a -> FreshM b
foldFresh f init xs = go 0 init
  where
  len = Array.length xs
  go i acc =
    if i >= len then pure acc
    else case Array.index xs i of
      Nothing -> pure acc
      Just x -> do
        acc' <- f acc x
        go (i + 1) acc'

abstractions :: NeutralExpr -> { args :: Array Ref, body :: NeutralExpr }
abstractions = abstractionsAll

exprSize :: NeutralExpr -> Int
exprSize (NeutralExpr s) = case s of
  Typed _ inner -> exprSize inner
  Syn.TypeApp inner _ -> exprSize inner
  other -> 1 + foldl (\acc c -> acc + exprSize c) 0 other

maxLevel :: NeutralExpr -> Int
maxLevel (NeutralExpr s) =
  let lvlN (Level n) = n
      maxArr = foldl max 0
  in case s of
    Local _ l -> lvlN l
    Abs ps b -> max (maxArr (map (lvlN <<< snd) (NEA.toArray ps))) (maxLevel b)
    UncurriedAbs ps b -> max (maxArr (map (lvlN <<< snd) ps)) (maxLevel b)
    UncurriedEffectAbs ps b -> max (maxArr (map (lvlN <<< snd) ps)) (maxLevel b)
    Let _ l r b -> max (lvlN l) (max (maxLevel r) (maxLevel b))
    EffectBind _ l r b -> max (lvlN l) (max (maxLevel r) (maxLevel b))
    LetRec l bs b -> max (lvlN l) (max (maxArr (map (maxLevel <<< snd) (NEA.toArray bs))) (maxLevel b))
    other -> foldl (\acc c -> max acc (maxLevel c)) 0 other

hasEffectOrLetRec :: NeutralExpr -> Boolean
hasEffectOrLetRec (NeutralExpr s) = case s of
  EffectBind _ _ _ _ -> true
  EffectPure _ -> true
  EffectDefer _ -> true
  UncurriedEffectAbs _ _ -> true
  UncurriedEffectApp _ _ -> true
  PrimEffect _ -> true
  LetRec _ _ _ -> true
  other -> any hasEffectOrLetRec other

sameQualCtor :: ModuleName -> Qualified Ident -> Qualified Ident -> Boolean
sameQualCtor modName (Qualified m1 n1) (Qualified m2 n2) =
  n1 == n2 && normMod m1 == normMod m2
  where
  normMod = case _ of
    Nothing -> modName
    Just m -> m

isTrivialAtom :: NeutralExpr -> Boolean
isTrivialAtom e = case strip e of
  Local _ _ -> true
  Lit (LitInt _) -> true
  Lit (LitNumber _) -> true
  Lit (LitBoolean _) -> true
  Lit (LitChar _) -> true
  Lit (LitString _) -> true
  Var _ -> true
  _ -> false

litBoolTag :: BackendSyntax NeutralExpr -> Int
litBoolTag = case _ of
  Lit (LitBoolean true) -> 1
  Lit (LitBoolean false) -> 0
  _ -> -1

wrapLets :: Array (Tuple Ref NeutralExpr) -> NeutralExpr -> NeutralExpr
wrapLets lets body =
  foldr (\(Tuple (Tuple mb l) rhs) acc -> NeutralExpr (Let mb l rhs acc)) body lets

hoistCtorLeaves :: ExprType -> NeutralExpr -> FreshM { lets :: Array (Tuple Ref NeutralExpr), skel :: NeutralExpr }
hoistCtorLeaves expectedTy expr = case expr of
  NeutralExpr (Typed ty inner) -> do
    r <- hoistCtorLeaves ty inner
    pure { lets: r.lets, skel: typed ty r.skel }
  NeutralExpr (Syn.TypeApp inner ty) -> do
    r <- hoistCtorLeaves expectedTy inner
    pure { lets: r.lets, skel: NeutralExpr (Syn.TypeApp r.skel ty) }
  NeutralExpr (CtorSaturated q k tn cn fields) -> do
    rf <- foldFresh (\acc (Tuple lbl fExpr) -> do
      r <- hoistCtorLeaves (fromMaybe Any (annotation fExpr)) fExpr
      pure { lets: acc.lets <> r.lets, fields: Array.snoc acc.fields (Tuple lbl r.skel) })
      { lets: [], fields: [] }
      fields
    pure { lets: rf.lets, skel: NeutralExpr (CtorSaturated q k tn cn rf.fields) }
  _ | isTrivialAtom expr ->
    pure { lets: [], skel: expr }
  _ -> do
    l <- freshLvl
    let ty = fromMaybe expectedTy (annotation expr)
        ref = Tuple Nothing l
    pure { lets: [ Tuple ref expr ], skel: typed ty (NeutralExpr (Local Nothing l)) }

isLocalFieldProj :: NeutralExpr -> Boolean
isLocalFieldProj e = case strip e of
  Accessor src (GetCtorField _ _ _ _ _ _) -> case strip src of
    Local _ _ -> true
    _ -> false
  _ -> false

countRefUses :: Ref -> NeutralExpr -> Int
countRefUses targetRef@(Tuple _ targetLvl) = go
  where
  go (NeutralExpr s) = case s of
    Local mb lvl -> if Tuple mb lvl == targetRef then 1 else 0
    Abs ps b -> if any (\p -> snd p == targetLvl) (NEA.toArray ps) then 0 else go b
    UncurriedAbs ps b -> if any (\p -> snd p == targetLvl) ps then 0 else go b
    UncurriedEffectAbs ps b -> if any (\p -> snd p == targetLvl) ps then 0 else go b
    Let _ l r b -> go r + (if l == targetLvl then 0 else go b)
    EffectBind _ l r b -> go r + (if l == targetLvl then 0 else go b)
    LetRec l bs b -> if l == targetLvl then 0 else foldl (\a (Tuple _ r) -> a + go r) (go b) (NEA.toArray bs)
    Branch ps fb ->
      let condUses = foldl (\a (Pair c _) -> a + go c) 0 (NEA.toArray ps)
          armMax = foldl (\m (Pair _ b) -> max m (go b)) (go fb) (NEA.toArray ps)
      in condUses + armMax
    other -> foldl (\a c -> a + go c) 0 other

-- | Inline `let x = y.field in body` when `x` is used at most once in `body`
-- | (and `y` is not shadowed), exposing direct `GetCtorField` tail projections
-- | to downstream analyses such as `analyzeStackListParam`.
inlineSingleUseFieldLets :: NeutralExpr -> NeutralExpr
inlineSingleUseFieldLets = go
  where
  baseLvlOf e = case strip e of
    Accessor src (GetCtorField _ _ _ _ _ _) -> case strip src of
      Local _ l -> Just l
      _ -> Nothing
    _ -> Nothing

  replaceOnce :: Ref -> Level -> NeutralExpr -> NeutralExpr -> Maybe NeutralExpr
  replaceOnce targetRef@(Tuple _ targetLvl) srcLvl repl = sub
    where
    sub e@(NeutralExpr s) = case s of
      Local mb l ->
        if Tuple mb l == targetRef then Just repl else Just e
      Abs ps b ->
        if any (\p -> snd p == targetLvl) (NEA.toArray ps) then Just e
        else if any (\p -> snd p == srcLvl) (NEA.toArray ps) then
          if countRefUses targetRef b == 0 then Just e else Nothing
        else NeutralExpr <<< Abs ps <$> sub b
      UncurriedAbs ps b ->
        if any (\p -> snd p == targetLvl) ps then Just e
        else if any (\p -> snd p == srcLvl) ps then
          if countRefUses targetRef b == 0 then Just e else Nothing
        else NeutralExpr <<< UncurriedAbs ps <$> sub b
      UncurriedEffectAbs ps b ->
        if any (\p -> snd p == targetLvl) ps then Just e
        else if any (\p -> snd p == srcLvl) ps then
          if countRefUses targetRef b == 0 then Just e else Nothing
        else NeutralExpr <<< UncurriedEffectAbs ps <$> sub b
      Let mb l r b -> do
        r' <- sub r
        if l == targetLvl then Just (NeutralExpr (Let mb l r' b))
        else if l == srcLvl then
          if countRefUses targetRef b == 0 then Just (NeutralExpr (Let mb l r' b)) else Nothing
        else NeutralExpr <<< Let mb l r' <$> sub b
      EffectBind mb l r b -> do
        r' <- sub r
        if l == targetLvl then Just (NeutralExpr (EffectBind mb l r' b))
        else if l == srcLvl then
          if countRefUses targetRef b == 0 then Just (NeutralExpr (EffectBind mb l r' b)) else Nothing
        else NeutralExpr <<< EffectBind mb l r' <$> sub b
      LetRec l bs b ->
        if l == targetLvl then Just e
        else if l == srcLvl then
          if countRefUses targetRef e == 0 then Just e else Nothing
        else do
          bs' <- NEA.fromArray =<< Array.foldM (\acc (Tuple nm r) -> (\r' -> Array.snoc acc (Tuple nm r')) <$> sub r) [] (NEA.toArray bs)
          b' <- sub b
          Just (NeutralExpr (LetRec l bs' b'))
      _ -> map NeutralExpr (traverseSyntax sub s)

  go (NeutralExpr s) = case s of
    Let mb l rhs body ->
      let
        rhs' = go rhs
        body' = go body
        ref = Tuple mb l
      in case baseLvlOf rhs' of
        Just srcLvl | srcLvl /= l && countRefUses ref body' == 1 ->
          fromMaybe (NeutralExpr (Let mb l rhs' body')) (replaceOnce ref srcLvl rhs' body')
        _ -> NeutralExpr (Let mb l rhs' body')
    other -> NeutralExpr (map go other)

betaReduceFn :: ModuleName -> Array Ref -> Array ExprType -> NeutralExpr -> Array NeutralExpr -> FreshM NeutralExpr
betaReduceFn modName params paramTys body args = do
  hoisted <- foldFresh (\acc (Tuple (Tuple pRef pTy) a) ->
    if isLocalFieldProj a && countRefUses pRef body <= 1 then
      pure { lets: acc.lets, skels: Array.snoc acc.skels a }
    else do
      r <- hoistCtorLeaves pTy a
      pure { lets: acc.lets <> r.lets, skels: Array.snoc acc.skels r.skel })
    { lets: [], skels: [] }
    (Array.zip (Array.zip params paramTys) args)
  let initSubst = Map.fromFoldable (Array.zip params hoisted.skels)
  body' <- substSimplify modName initSubst body
  pure (wrapLets hoisted.lets body')

substSimplify :: ModuleName -> Map Ref NeutralExpr -> NeutralExpr -> FreshM NeutralExpr
substSimplify modName = go
  where
  go subst (NeutralExpr s) = case s of
    Local mb lvl ->
      pure (fromMaybe (NeutralExpr (Local mb lvl)) (Map.lookup (Tuple mb lvl) subst))

    Typed ty inner -> typed ty <$> go subst inner

    Syn.TypeApp inner ty -> (\i -> NeutralExpr (Syn.TypeApp i ty)) <$> go subst inner

    PrimOp (Op1 (OpIsTag ctor) src) -> do
      src' <- go subst src
      case strip src' of
        CtorSaturated actualCtor _ _ _ _ ->
          pure (typed Boolean (NeutralExpr (Lit (LitBoolean (sameQualCtor modName ctor actualCtor)))))
        _ -> pure (NeutralExpr (PrimOp (Op1 (OpIsTag ctor) src')))

    PrimOp (Op1 op a) -> NeutralExpr <<< PrimOp <<< Op1 op <$> go subst a
    PrimOp (Op2 op a b) -> (\a' b' -> NeutralExpr (PrimOp (Op2 op a' b'))) <$> go subst a <*> go subst b

    Accessor src acc@(GetCtorField ctor _ _ _ _ idx) -> do
      src' <- go subst src
      case strip src' of
        CtorSaturated actualCtor _ _ _ fields | sameQualCtor modName ctor actualCtor ->
          case Array.index fields idx of
            Just (Tuple _ val) -> pure val
            Nothing -> pure (NeutralExpr (Accessor src' acc))
        _ -> pure (NeutralExpr (Accessor src' acc))

    Accessor src acc -> (\src' -> NeutralExpr (Accessor src' acc)) <$> go subst src

    Branch pairs fb ->
      let
        pairArr = NEA.toArray pairs
        len = Array.length pairArr
        goPairs idx kept =
          if idx >= len then do
            fb' <- go subst fb
            case NEA.fromArray kept of
              Just ne -> pure (NeutralExpr (Branch ne fb'))
              Nothing -> pure fb'
          else case Array.index pairArr idx of
            Nothing -> do
              fb' <- go subst fb
              case NEA.fromArray kept of
                Just ne -> pure (NeutralExpr (Branch ne fb'))
                Nothing -> pure fb'
            Just (Pair cond arm) -> do
              cond' <- go subst cond
              let bTag = litBoolTag (strip cond')
              if bTag == 1 then
                go subst arm
              else if bTag == 0 then
                goPairs (idx + 1) kept
              else do
                arm' <- go subst arm
                goPairs (idx + 1) (Array.snoc kept (Pair cond' arm'))
      in goPairs 0 []

    Let mb oldLvl rhs body -> do
      rhs' <- go subst rhs
      case strip rhs' of
        CtorSaturated _ _ _ _ _ -> do
          hoisted <- hoistCtorLeaves (fromMaybe Any (annotation rhs')) rhs'
          let subst' = Map.insert (Tuple mb oldLvl) hoisted.skel (deleteLevel oldLvl subst)
          body' <- go subst' body
          pure (wrapLets hoisted.lets body')
        _ -> do
          newLvl <- freshLvl
          let subst' = Map.insert (Tuple mb oldLvl) (NeutralExpr (Local mb newLvl)) (deleteLevel oldLvl subst)
          body' <- go subst' body
          pure (NeutralExpr (Let mb newLvl rhs' body'))

    EffectBind mb oldLvl rhs body -> do
      rhs' <- go subst rhs
      newLvl <- freshLvl
      let subst' = Map.insert (Tuple mb oldLvl) (NeutralExpr (Local mb newLvl)) (deleteLevel oldLvl subst)
      body' <- go subst' body
      pure (NeutralExpr (EffectBind mb newLvl rhs' body'))

    Abs params body -> do
      r <- foldFresh (\acc (Tuple mb oldLvl) -> do
        newLvl <- freshLvl
        pure { ps: Array.snoc acc.ps (Tuple mb newLvl)
             , sub: Map.insert (Tuple mb oldLvl) (NeutralExpr (Local mb newLvl)) (deleteLevel oldLvl acc.sub) })
        { ps: [], sub: subst }
        (NEA.toArray params)
      body' <- go r.sub body
      pure (case NEA.fromArray r.ps of
        Just ne -> NeutralExpr (Abs ne body')
        Nothing -> body')

    UncurriedAbs params body -> do
      r <- foldFresh (\acc (Tuple mb oldLvl) -> do
        newLvl <- freshLvl
        pure { ps: Array.snoc acc.ps (Tuple mb newLvl)
             , sub: Map.insert (Tuple mb oldLvl) (NeutralExpr (Local mb newLvl)) (deleteLevel oldLvl acc.sub) })
        { ps: [], sub: subst }
        params
      body' <- go r.sub body
      pure (NeutralExpr (UncurriedAbs r.ps body'))

    UncurriedEffectAbs params body -> do
      r <- foldFresh (\acc (Tuple mb oldLvl) -> do
        newLvl <- freshLvl
        pure { ps: Array.snoc acc.ps (Tuple mb newLvl)
             , sub: Map.insert (Tuple mb oldLvl) (NeutralExpr (Local mb newLvl)) (deleteLevel oldLvl acc.sub) })
        { ps: [], sub: subst }
        params
      body' <- go r.sub body
      pure (NeutralExpr (UncurriedEffectAbs r.ps body'))

    LetRec oldLvl binds body -> do
      newLvl <- freshLvl
      let subst' = foldl (\m (Tuple n _) ->
            Map.insert (Tuple (Just n) oldLvl) (NeutralExpr (Local (Just n) newLvl)) m)
            (deleteLevel oldLvl subst)
            (NEA.toArray binds)
      binds' <- foldFresh (\acc (Tuple n r) -> do
        r' <- go subst' r
        pure (Array.snoc acc (Tuple n r'))) [] (NEA.toArray binds)
      body' <- go subst' body
      pure (case NEA.fromArray binds' of
        Just ne -> NeutralExpr (LetRec newLvl ne body')
        Nothing -> body')

    App fn args -> do
      fn' <- go subst fn
      args' <- foldFresh (\acc a -> Array.snoc acc <$> go subst a) [] (NEA.toArray args)
      pure (case NEA.fromArray args' of
        Just ne -> NeutralExpr (App fn' ne)
        Nothing -> fn')

    UncurriedApp fn args -> do
      fn' <- go subst fn
      args' <- foldFresh (\acc a -> Array.snoc acc <$> go subst a) [] args
      pure (NeutralExpr (UncurriedApp fn' args'))

    CtorSaturated q k tn cn fields -> do
      fields' <- foldFresh (\acc (Tuple l f) -> (\f' -> Array.snoc acc (Tuple l f')) <$> go subst f) [] fields
      pure (NeutralExpr (CtorSaturated q k tn cn fields'))

    EffectPure inner -> NeutralExpr <<< EffectPure <$> go subst inner
    EffectDefer inner -> NeutralExpr <<< EffectDefer <$> go subst inner
    UncurriedEffectApp fn args -> do
      fn' <- go subst fn
      args' <- foldFresh (\acc a -> Array.snoc acc <$> go subst a) [] args
      pure (NeutralExpr (UncurriedEffectApp fn' args'))

    Lit (LitArray xs) -> do
      xs' <- foldFresh (\acc x -> Array.snoc acc <$> go subst x) [] xs
      pure (NeutralExpr (Lit (LitArray xs')))

    Lit (LitRecord ps) -> do
      ps' <- foldFresh (\acc (CoreFn.Prop k v) -> (\v' -> Array.snoc acc (CoreFn.Prop k v')) <$> go subst v) [] ps
      pure (NeutralExpr (Lit (LitRecord ps')))

    Update src ps -> do
      src' <- go subst src
      ps' <- foldFresh (\acc (CoreFn.Prop k v) -> (\v' -> Array.snoc acc (CoreFn.Prop k v')) <$> go subst v) [] ps
      pure (NeutralExpr (Update src' ps'))

    other -> pure (NeutralExpr other)

traverseSyntax :: (NeutralExpr -> Maybe NeutralExpr) -> BackendSyntax NeutralExpr -> Maybe (BackendSyntax NeutralExpr)
traverseSyntax f = case _ of
  Typed ty e -> Typed ty <$> f e
  Syn.TypeApp e ty -> (\e' -> Syn.TypeApp e' ty) <$> f e
  App fn as -> App <$> f fn <*> (NEA.fromArray =<< Array.foldM (\acc a -> Array.snoc acc <$> f a) [] (NEA.toArray as))
  UncurriedApp fn as -> UncurriedApp <$> f fn <*> Array.foldM (\acc a -> Array.snoc acc <$> f a) [] as
  Accessor e acc -> (\e' -> Accessor e' acc) <$> f e
  PrimOp (Op1 op a) -> PrimOp <<< Op1 op <$> f a
  PrimOp (Op2 op a b) -> (\a' b' -> PrimOp (Op2 op a' b')) <$> f a <*> f b
  CtorSaturated q k tn cn fs -> CtorSaturated q k tn cn <$> Array.foldM (\acc (Tuple l e) -> (\e' -> Array.snoc acc (Tuple l e')) <$> f e) [] fs
  Let mb l r b -> Let mb l <$> f r <*> f b
  EffectBind mb l r b -> EffectBind mb l <$> f r <*> f b
  Branch ps fb -> do
    ps' <- NEA.fromArray =<< Array.foldM (\acc (Pair c b) -> (\c' b' -> Array.snoc acc (Pair c' b')) <$> f c <*> f b) [] (NEA.toArray ps)
    Branch ps' <$> f fb
  EffectPure e -> EffectPure <$> f e
  EffectDefer e -> EffectDefer <$> f e
  UncurriedEffectApp fn as -> UncurriedEffectApp <$> f fn <*> Array.foldM (\acc a -> Array.snoc acc <$> f a) [] as
  Lit (LitArray xs) -> Lit <<< LitArray <$> Array.foldM (\acc x -> Array.snoc acc <$> f x) [] xs
  Lit (LitRecord ps) -> Lit <<< LitRecord <$> Array.foldM (\acc (CoreFn.Prop k v) -> (\v' -> Array.snoc acc (CoreFn.Prop k v')) <$> f v) [] ps
  Update src ps -> Update <$> f src <*> Array.foldM (\acc (CoreFn.Prop k v) -> (\v' -> Array.snoc acc (CoreFn.Prop k v')) <$> f v) [] ps
  Abs ps b -> Abs ps <$> f b
  UncurriedAbs ps b -> UncurriedAbs ps <$> f b
  UncurriedEffectAbs ps b -> UncurriedEffectAbs ps <$> f b
  LetRec l bs b -> do
    bs' <- NEA.fromArray =<< Array.foldM (\acc (Tuple n r) -> (\r' -> Array.snoc acc (Tuple n r')) <$> f r) [] (NEA.toArray bs)
    LetRec l bs' <$> f b
  other -> Just other
