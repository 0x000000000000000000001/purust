-- | Specializes endomorphism / difference-list accumulator workers.
module Purust.Opt.EndoWorkers
  ( optimizeEndoWorkers
  ) where

import Prelude

import Data.Array as Array
import Data.Array.NonEmpty as NonEmptyArray
import Data.Foldable (foldl)
import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe)
import Data.Newtype (unwrap)
import Data.Set (Set)
import Data.Set as Set
import Data.String as String
import Data.String.Pattern (Pattern(..), Replacement(..))
import Data.Traversable (traverse)
import Data.Tuple (Tuple(..), snd)
import PureScript.Backend.Optimizer.Convert (BackendBindingGroup)
import PureScript.Backend.Optimizer.CoreFn (ExprType(..), Ident(..), Literal(..), ModuleName(..), Prop(..), Qualified(..))
import PureScript.Backend.Optimizer.Semantics (NeutralExpr(..))
import PureScript.Backend.Optimizer.Syntax (BackendAccessor(..), BackendOperator(..), BackendSyntax(..), Level(..), Pair(..))
import PureScript.Backend.Optimizer.Syntax as Syn
import Purust.Opt.IrHelpers (stripExpr)

type EndoInfo =
  { origIdent :: Ident
  , workerIdent :: Ident
  , arity :: Int
  , ctorName :: String
  , fieldIdx :: Int
  , accTy :: ExprType
  , retTy :: ExprType
  , workerTy :: ExprType
  }

data EnvEntry
  = EnvRecCall (Array NeutralExpr)
  | EnvInlineEndo { env :: Map String EnvEntry, expr :: NeutralExpr }

-- | General Endo / Writer difference-list accumulator worker synthesis.
-- |
-- | Recognizes singleton self-recursive functions `f p1..pk` returning a
-- | single-constructor product (e.g. `Tuple _ (Endo a)`) whose `fieldIdx` is a
-- | unary function `acc -> ret` and where every recursive call `r = f ...` is
-- | consumed linearly via `proj(r, fieldIdx) arg` (including through linear
-- | `Let`-bound intermediate products). Synthesizes a direct `(k + 1)`-argument
-- | recursive worker `f__purust_endo p1..pk acc -> ret` threading `acc` directly
-- | without intermediate closures or products, keeps `f` intact, and rewrites
-- | matching call sites `(coerce? (proj (f args) fieldIdx)) init` in the module.
optimizeEndoWorkers
  :: (String -> String)
  -> Set String
  -> ModuleName
  -> Map String ExprType
  -> Array (BackendBindingGroup Ident NeutralExpr)
  -> { bindings :: Array (BackendBindingGroup Ident NeutralExpr)
     , arities :: Map String ExprType
     , workers :: Set Ident
     }
optimizeEndoWorkers sanitize reserved modName aritiesMap groups =
  let
    modPrefix = String.replaceAll (Pattern ".") (Replacement "_") (unwrap modName) <> "_"

    stepGroup acc group = case group.recursive, group.bindings of
      true, [ Tuple origIdent origExpr ] ->
        case synthesizeEndoWorker sanitize reserved modName modPrefix aritiesMap origIdent origExpr of
          Just { info, workerExpr } ->
            let workerFull = modPrefix <> sanitize (unwrap info.workerIdent)
            in { groups: acc.groups <> [ group, { recursive: true, bindings: [ Tuple info.workerIdent workerExpr ] } ]
               , infos: Map.insert origIdent info acc.infos
               , arities: Map.insert workerFull info.workerTy acc.arities
               , workers: Set.insert info.workerIdent acc.workers
               }
          Nothing -> acc { groups = Array.snoc acc.groups group }
      _, _ -> acc { groups = Array.snoc acc.groups group }

    built = foldl stepGroup { groups: [], infos: Map.empty, arities: Map.empty, workers: Set.empty } groups
  in
    if Map.isEmpty built.infos then
      { bindings: groups, arities: Map.empty, workers: Set.empty }
    else
      let
        origSet = Map.keys built.infos
        rewriteGroup g = g
          { bindings = map (\(Tuple bIdent bExpr) ->
              if Set.member bIdent built.workers || Set.member bIdent origSet then
                Tuple bIdent bExpr
              else
                Tuple bIdent (rewriteCallSites modName built.infos bExpr)
            ) g.bindings
          }
      in { bindings: map rewriteGroup built.groups
         , arities: built.arities
         , workers: built.workers
         }

stripWrappers :: NeutralExpr -> NeutralExpr
stripWrappers = stripExpr

unwrapExprType :: ExprType -> ExprType
unwrapExprType (ForAll _ inner) = unwrapExprType inner
unwrapExprType (ConstrainedType _ inner) = unwrapExprType inner
unwrapExprType (TypeVar _) = Any
unwrapExprType t = t

extractArgTypes :: ExprType -> Array ExprType
extractArgTypes ty = case unwrapExprType ty of
  Func args ret -> args <> extractArgTypes ret
  _ -> []

extractRetType :: ExprType -> ExprType
extractRetType ty = case unwrapExprType ty of
  Func _ ret -> extractRetType ret
  other -> other

peelAbs :: NeutralExpr -> { params :: Array (Tuple (Maybe Ident) Level), body :: NeutralExpr }
peelAbs = go []
  where
  go acc e = case stripWrappers e of
    NeutralExpr (Abs ps inner) -> go (acc <> NonEmptyArray.toArray ps) inner
    _ -> { params: acc, body: e }

identKey :: Maybe Ident -> Level -> String
identKey (Just (Ident n)) lvl = n <> "#" <> show (unwrap lvl)
identKey Nothing lvl = "#" <> show (unwrap lvl)

localKey :: NeutralExpr -> Maybe String
localKey e = case stripWrappers e of
  NeutralExpr (Local mbId lvl) -> Just (identKey mbId lvl)
  _ -> Nothing

freeKeys :: NeutralExpr -> Set String
freeKeys (NeutralExpr syn) = case syn of
  Typed _ inner -> freeKeys inner
  Syn.TypeApp inner _ -> freeKeys inner
  Local mbId lvl -> Set.singleton (identKey mbId lvl)
  Let mbId lvl v b -> Set.union (freeKeys v) (Set.delete (identKey mbId lvl) (freeKeys b))
  EffectBind mbId lvl v b -> Set.union (freeKeys v) (Set.delete (identKey mbId lvl) (freeKeys b))
  Abs ps b ->
    let bound = Set.fromFoldable (map (\(Tuple m l) -> identKey m l) (NonEmptyArray.toArray ps))
    in Set.difference (freeKeys b) bound
  UncurriedAbs ps b ->
    let bound = Set.fromFoldable (map (\(Tuple m l) -> identKey m l) ps)
    in Set.difference (freeKeys b) bound
  UncurriedEffectAbs ps b ->
    let bound = Set.fromFoldable (map (\(Tuple m l) -> identKey m l) ps)
    in Set.difference (freeKeys b) bound
  LetRec l bs b ->
    let bound = Set.fromFoldable (map (\(Tuple n _) -> identKey (Just n) l) (NonEmptyArray.toArray bs))
        allF = foldl (\s (Tuple _ v) -> Set.union s (freeKeys v)) (freeKeys b) (NonEmptyArray.toArray bs)
    in Set.difference allF bound
  _ -> foldl (\s ch -> Set.union s (freeKeys ch)) Set.empty syn

hasImpure :: NeutralExpr -> Boolean
hasImpure (NeutralExpr syn) = case syn of
  PrimEffect _ -> true
  EffectBind _ _ _ _ -> true
  EffectPure _ -> true
  EffectDefer _ -> true
  UncurriedEffectAbs _ _ -> true
  UncurriedEffectApp _ _ -> true
  _ -> Array.any hasImpure (Array.fromFoldable syn)

isSameModVar :: ModuleName -> Ident -> NeutralExpr -> Boolean
isSameModVar modName target e = case stripWrappers e of
  NeutralExpr (Var (Qualified mbMod ident)) ->
    ident == target && (mbMod == Nothing || mbMod == Just modName)
  _ -> false

mentionsSameModVar :: ModuleName -> Ident -> NeutralExpr -> Boolean
mentionsSameModVar modName target e@(NeutralExpr syn) =
  isSameModVar modName target e || Array.any (mentionsSameModVar modName target) (Array.fromFoldable syn)

collectProductLeaves :: NeutralExpr -> Maybe { ctorName :: String, arity :: Int, leaves :: Array (Array (Tuple String NeutralExpr)) }
collectProductLeaves = go
  where
  combine mbA mbB = do
    a <- mbA
    b <- mbB
    if a.ctorName == "" then pure b
    else if b.ctorName == "" then pure a
    else if a.ctorName == b.ctorName && a.arity == b.arity then
      pure { ctorName: a.ctorName, arity: a.arity, leaves: a.leaves <> b.leaves }
    else Nothing
  go e = case stripWrappers e of
    NeutralExpr (Fail _) -> Just { ctorName: "", arity: 0, leaves: [] }
    NeutralExpr (CtorSaturated _ _ _ (Ident cn) fs) | Array.length fs >= 2 ->
      Just { ctorName: cn, arity: Array.length fs, leaves: [ fs ] }
    NeutralExpr (Branch pairs def) ->
      let arms = foldl (\acc (Pair _ b) -> combine acc (go b)) (Just { ctorName: "", arity: 0, leaves: [] }) (NonEmptyArray.toArray pairs)
      in combine arms (go def)
    NeutralExpr (Let _ _ _ b) -> go b
    _ -> Nothing

inferEndoFnTypes :: (String -> String) -> String -> Map String ExprType -> Array NeutralExpr -> Maybe { accTy :: ExprType, retTy :: ExprType }
inferEndoFnTypes sanitize modPrefix aritiesMap exprs =
  let
    inferOne e = case e of
      NeutralExpr (Typed ty inner) ->
        let args = extractArgTypes ty
        in case args of
          [ a ] -> Just { accTy: a, retTy: extractRetType ty }
          _ -> inferOne inner
      NeutralExpr (Syn.TypeApp inner _) -> inferOne inner
      NeutralExpr (App fn args) -> case stripWrappers fn of
        NeutralExpr (Var (Qualified mbMod (Ident nm))) ->
          let pfx = case mbMod of
                Just (ModuleName mn) -> String.replaceAll (Pattern ".") (Replacement "_") mn <> "_"
                Nothing -> modPrefix
          in case Map.lookup (pfx <> sanitize nm) aritiesMap of
            Just fnTy ->
              let allArgs = extractArgTypes fnTy
                  remArgs = Array.drop (NonEmptyArray.length args) allArgs
              in case remArgs of
                [ a ] -> Just { accTy: a, retTy: extractRetType fnTy }
                _ -> Nothing
            Nothing -> Nothing
        _ -> Nothing
      NeutralExpr (Abs ps _) | NonEmptyArray.length ps == 1 -> Just { accTy: Any, retTy: Any }
      _ -> Nothing
    isConcrete Any = false
    isConcrete _ = true
    pickBest Nothing b = b
    pickBest a Nothing = a
    pickBest (Just a) (Just b) = Just
      { accTy: if isConcrete a.accTy then a.accTy else b.accTy
      , retTy: if isConcrete a.retTy then a.retTy else b.retTy
      }
  in foldl (\acc ex -> pickBest acc (inferOne ex)) Nothing exprs

-- | Substitute a single bound variable key with a replacement expression.
substKey :: String -> NeutralExpr -> NeutralExpr -> NeutralExpr
substKey target rep = go
  where
  go e@(NeutralExpr syn) = case syn of
    Local mbId lvl | identKey mbId lvl == target -> rep
    Typed t inner -> NeutralExpr (Typed t (go inner))
    Syn.TypeApp inner ts -> NeutralExpr (Syn.TypeApp (go inner) ts)
    Let mbId lvl v b ->
      let v' = go v
          b' = if identKey mbId lvl == target then b else go b
      in NeutralExpr (Let mbId lvl v' b')
    EffectBind mbId lvl v b ->
      let v' = go v
          b' = if identKey mbId lvl == target then b else go b
      in NeutralExpr (EffectBind mbId lvl v' b')
    Abs ps b ->
      if Array.any (\(Tuple m l) -> identKey m l == target) (NonEmptyArray.toArray ps) then e
      else NeutralExpr (Abs ps (go b))
    UncurriedAbs ps b ->
      if Array.any (\(Tuple m l) -> identKey m l == target) ps then e
      else NeutralExpr (UncurriedAbs ps (go b))
    UncurriedEffectAbs ps b ->
      if Array.any (\(Tuple m l) -> identKey m l == target) ps then e
      else NeutralExpr (UncurriedEffectAbs ps (go b))
    LetRec l bs b ->
      if Array.any (\(Tuple n _) -> identKey (Just n) l == target) (NonEmptyArray.toArray bs) then e
      else NeutralExpr (LetRec l (map (\(Tuple n v) -> Tuple n (go v)) bs) (go b))
    _ -> NeutralExpr (map go syn)

-- | Count how many times `targetKey` appears as `proj(target, fieldIdx)` vs elsewhere
-- | (ignoring projections of OTHER fields of the product, which become dead when
-- | the product is eliminated).
countFieldUses :: String -> String -> Int -> NeutralExpr -> { fieldUses :: Int, escapes :: Boolean }
countFieldUses targetKey ctorNm fieldIdx = go
  where
  comb a b = { fieldUses: a.fieldUses + b.fieldUses, escapes: a.escapes || b.escapes }
  zero = { fieldUses: 0, escapes: false }
  go e@(NeutralExpr syn)
    | not (Set.member targetKey (freeKeys e)) = zero
    | otherwise = case syn of
        Typed _ inner -> go inner
        Syn.TypeApp inner _ -> go inner
        Accessor base (GetCtorField _ _ _ (Ident cn) _ idx)
          | localKey base == Just targetKey && cn == ctorNm ->
              if idx == fieldIdx then { fieldUses: 1, escapes: false } else zero
        Local mbId lvl ->
          if identKey mbId lvl == targetKey then { fieldUses: 0, escapes: true } else zero
        Let mbId lvl v b ->
          let rv = go v
              rb = if identKey mbId lvl == targetKey then zero else go b
          in comb rv rb
        Abs ps b ->
          if Array.any (\(Tuple m l) -> identKey m l == targetKey) (NonEmptyArray.toArray ps) then zero
          else go b
        _ -> foldl (\acc ch -> comb acc (go ch)) zero syn

synthesizeEndoWorker
  :: (String -> String)
  -> Set String
  -> ModuleName
  -> String
  -> Map String ExprType
  -> Ident
  -> NeutralExpr
  -> Maybe { info :: EndoInfo, workerExpr :: NeutralExpr }
synthesizeEndoWorker sanitize reserved modName modPrefix aritiesMap origIdent origExpr =
  let
    origRaw = unwrap origIdent
    workerRaw = sanitize origRaw <> "__purust_endo"
    workerIdent = Ident workerRaw
    origFull = modPrefix <> sanitize origRaw
    peeled = peelAbs origExpr
    k = Array.length peeled.params
  in
    if Set.member workerRaw reserved || k < 1 || k > 6 || hasImpure peeled.body || not (mentionsSameModVar modName origIdent peeled.body) then
      Nothing
    else do
      origTy <- Map.lookup origFull aritiesMap
      let origArgTypes = extractArgTypes origTy
      if Array.length origArgTypes /= k then Nothing
      else do
        leavesInfo <- collectProductLeaves peeled.body
        if leavesInfo.ctorName == "" || Array.null leavesInfo.leaves then Nothing
        else
          let
            ctorNm = leavesInfo.ctorName
            tryField idx = do
              let fieldExprs = Array.mapMaybe (\fs -> map snd (Array.index fs idx)) leavesInfo.leaves
              if Array.length fieldExprs /= Array.length leavesInfo.leaves then Nothing
              else do
                { accTy, retTy } <- inferEndoFnTypes sanitize modPrefix aritiesMap fieldExprs
                let accParamIdent = Just (Ident "__purust_endo_acc")
                    accParamLvl = Level (-950)
                    accVar = NeutralExpr (Typed accTy (NeutralExpr (Local accParamIdent accParamLvl)))
                    workerVar = NeutralExpr (Var (Qualified (Just modName) workerIdent))
                    workerTy = Func (Array.snoc origArgTypes accTy) retTy
                    workerParams = peeled.params <> [ Tuple accParamIdent accParamLvl ]
                workerBody <- rewriteEndoTree modName origIdent workerVar k ctorNm idx Map.empty accVar peeled.body
                if mentionsSameModVar modName origIdent workerBody then Nothing
                else do
                  wParamsNe <- NonEmptyArray.fromArray workerParams
                  let workerExpr = NeutralExpr (Typed workerTy (NeutralExpr (Abs wParamsNe workerBody)))
                      info = { origIdent, workerIdent, arity: k, ctorName: ctorNm, fieldIdx: idx, accTy, retTy, workerTy }
                  pure { info, workerExpr }
          in Array.findMap tryField (Array.range 0 (leavesInfo.arity - 1))

rewriteEndoTree
  :: ModuleName
  -> Ident
  -> NeutralExpr
  -> Int
  -> String
  -> Int
  -> Map String EnvEntry
  -> NeutralExpr
  -> NeutralExpr
  -> Maybe NeutralExpr
rewriteEndoTree modName origIdent workerVar arity ctorNm fieldIdx = goTree
  where
  mentionsEnv env e = not (Set.isEmpty (Set.intersection (Map.keys env) (freeKeys e)))

  goTree env tailExpr expr = case stripWrappers expr of
    NeutralExpr (Fail msg) -> Just (NeutralExpr (Fail msg))
    NeutralExpr (Branch pairs def) -> do
      pairs' <- traverse (\(Pair c b) ->
        if mentionsEnv env c then Nothing
        else map (Pair c) (goTree env tailExpr b)
      ) pairs
      def' <- goTree env tailExpr def
      pure (NeutralExpr (Branch pairs' def'))
    NeutralExpr (Let mbId lvl v b) ->
      let key = identKey mbId lvl
      in case stripWrappers v of
        NeutralExpr (App fn args)
          | isSameModVar modName origIdent fn
          , argsArr <- NonEmptyArray.toArray args
          , Array.length argsArr == arity
          , not (Array.any (mentionsEnv env) argsArr) ->
              let u = countFieldUses key ctorNm fieldIdx b
              in if u.escapes || u.fieldUses > 1 then Nothing
                 else goTree (Map.insert key (EnvRecCall argsArr) env) tailExpr b
        _ -> case collectProductLeaves v of
          Just pInfo | pInfo.ctorName == ctorNm && not (Array.null pInfo.leaves) ->
            let u = countFieldUses key ctorNm fieldIdx b
            in if u.escapes || u.fieldUses > 1 then Nothing
               else goTree (Map.insert key (EnvInlineEndo { env, expr: v }) env) tailExpr b
          _ ->
            if mentionsEnv env v then Nothing
            else map (\b' -> NeutralExpr (Let mbId lvl v b')) (goTree (Map.delete key env) tailExpr b)
    NeutralExpr (CtorSaturated _ _ _ (Ident cn) fs) | cn == ctorNm -> do
      Tuple _ endoFn <- Array.index fs fieldIdx
      applyEndo env endoFn tailExpr
    _ -> Nothing

  applyEndo env endoFn tailExpr = case stripWrappers endoFn of
    NeutralExpr (Abs ps fBody) | [ Tuple mbP pLvl ] <- NonEmptyArray.toArray ps ->
      let pKey = identKey mbP pLvl
          applied = substKey pKey tailExpr fBody
      in rewriteBody env applied
    NeutralExpr (App fn partialArgs) -> do
      fn' <- rewriteBody env fn
      args' <- traverse (rewriteBody env) (NonEmptyArray.toArray partialArgs)
      allArgs <- NonEmptyArray.fromArray (Array.snoc args' tailExpr)
      pure (NeutralExpr (App fn' allArgs))
    other -> do
      fn' <- rewriteBody env other
      pure (NeutralExpr (App fn' (NonEmptyArray.singleton tailExpr)))

  rewriteBody env e@(NeutralExpr syn)
    | not (mentionsEnv env e) = Just e
    | otherwise = case syn of
        Typed ty inner -> map (\i' -> NeutralExpr (Typed ty i')) (rewriteBody env inner)
        Syn.TypeApp inner ts -> map (\i' -> NeutralExpr (Syn.TypeApp i' ts)) (rewriteBody env inner)
        App fn args ->
          let argsArr = NonEmptyArray.toArray args
          in case stripWrappers fn, argsArr of
            NeutralExpr (Accessor base (GetCtorField _ _ _ (Ident cn) _ idx)), [ argExpr ]
              | cn == ctorNm && idx == fieldIdx
              , Just key <- localKey base
              , Just entry <- Map.lookup key env -> do
                  arg' <- rewriteBody env argExpr
                  case entry of
                    EnvRecCall callArgs -> do
                      allNe <- NonEmptyArray.fromArray (Array.snoc callArgs arg')
                      pure (NeutralExpr (App workerVar allNe))
                    EnvInlineEndo { env: defEnv, expr: defExpr } ->
                      goTree defEnv arg' defExpr
            NeutralExpr (Accessor base (GetCtorField _ _ _ (Ident cn) _ idx)), [ argExpr ]
              | cn == ctorNm && idx == fieldIdx
              , NeutralExpr (App rFn rArgs) <- stripWrappers base
              , isSameModVar modName origIdent rFn
              , callArgs <- NonEmptyArray.toArray rArgs
              , Array.length callArgs == arity
              , not (Array.any (mentionsEnv env) callArgs) -> do
                  arg' <- rewriteBody env argExpr
                  allNe <- NonEmptyArray.fromArray (Array.snoc callArgs arg')
                  pure (NeutralExpr (App workerVar allNe))
            _, _ -> do
              fn' <- rewriteBody env fn
              args' <- traverse (rewriteBody env) args
              pure (NeutralExpr (App fn' args'))
        UncurriedApp fn args -> do
          fn' <- rewriteBody env fn
          args' <- traverse (rewriteBody env) args
          pure (NeutralExpr (UncurriedApp fn' args'))
        CtorSaturated q ct tn cn fs ->
          map (\fs' -> NeutralExpr (CtorSaturated q ct tn cn fs')) (traverse (\(Tuple k v) -> map (Tuple k) (rewriteBody env v)) fs)
        PrimOp (Op1 op1 a) -> map (\a' -> NeutralExpr (PrimOp (Op1 op1 a'))) (rewriteBody env a)
        PrimOp (Op2 op2 a b) -> (\a' b' -> NeutralExpr (PrimOp (Op2 op2 a' b'))) <$> rewriteBody env a <*> rewriteBody env b
        Accessor base acc -> map (\b' -> NeutralExpr (Accessor b' acc)) (rewriteBody env base)
        Update base ps -> (\b' ps' -> NeutralExpr (Update b' ps')) <$> rewriteBody env base <*> traverse (\(Prop k v) -> map (Prop k) (rewriteBody env v)) ps
        Lit (LitArray xs) -> map (\xs' -> NeutralExpr (Lit (LitArray xs'))) (traverse (rewriteBody env) xs)
        Lit (LitRecord ps) -> map (\ps' -> NeutralExpr (Lit (LitRecord ps'))) (traverse (\(Prop k v) -> map (Prop k) (rewriteBody env v)) ps)
        Branch pairs def ->
          (\ps' d' -> NeutralExpr (Branch ps' d'))
            <$> traverse (\(Pair c b) -> Pair <$> rewriteBody env c <*> rewriteBody env b) pairs
            <*> rewriteBody env def
        Let mbId lvl v b ->
          let key = identKey mbId lvl
          in (\v' b' -> NeutralExpr (Let mbId lvl v' b')) <$> rewriteBody env v <*> rewriteBody (Map.delete key env) b
        _ -> Nothing

rewriteCallSites :: ModuleName -> Map Ident EndoInfo -> NeutralExpr -> NeutralExpr
rewriteCallSites modName infos = go
  where
  unwrapCoerce e = case stripWrappers e of
    NeutralExpr (App fn args) -> case stripWrappers fn, NonEmptyArray.toArray args of
      NeutralExpr (Var (Qualified (Just (ModuleName "Safe.Coerce")) (Ident "coerce"))), [ _, x ] -> unwrapCoerce x
      NeutralExpr (Var (Qualified (Just (ModuleName "Data.Newtype")) (Ident "unwrap"))), [ _, x ] -> unwrapCoerce x
      _, _ -> e
    _ -> e

  matchProjCall e = case stripWrappers (unwrapCoerce e) of
    NeutralExpr (Accessor base (GetCtorField _ _ _ (Ident cn) _ idx)) ->
      matchOrigCall cn idx base
    NeutralExpr (App pFn pArgs) -> case stripWrappers pFn, NonEmptyArray.toArray pArgs of
      NeutralExpr (Var (Qualified (Just (ModuleName "Data.Tuple")) (Ident "snd"))), [ base ] ->
        matchOrigCall "Tuple" 1 base
      NeutralExpr (Var (Qualified (Just (ModuleName "Data.Tuple")) (Ident "fst"))), [ base ] ->
        matchOrigCall "Tuple" 0 base
      _, _ -> Nothing
    _ -> Nothing

  matchOrigCall cn idx base = case stripWrappers base of
    NeutralExpr (App fn args) -> case stripWrappers fn of
      NeutralExpr (Var (Qualified mbMod ident))
        | mbMod == Nothing || mbMod == Just modName
        , Just info <- Map.lookup ident infos
        , info.ctorName == cn && info.fieldIdx == idx && NonEmptyArray.length args == info.arity ->
            Just { info, args: NonEmptyArray.toArray args }
      _ -> Nothing
    _ -> Nothing

  go (NeutralExpr syn) = case syn of
    App fn args ->
      let argsArr = NonEmptyArray.toArray args
          isCoerceHead e = case stripWrappers e of
            NeutralExpr (Var (Qualified (Just (ModuleName "Safe.Coerce")) (Ident "coerce"))) -> true
            NeutralExpr (Var (Qualified (Just (ModuleName "Data.Newtype")) (Ident "unwrap"))) -> true
            _ -> false
          unwrapped =
            if isCoerceHead fn && Array.length argsArr >= 3 then
              case Array.index argsArr 1 of
                Just innerFn -> Tuple innerFn (Array.drop 2 argsArr)
                Nothing -> Tuple fn argsArr
            else Tuple fn argsArr
          Tuple effFn effArgs = unwrapped
      in case matchProjCall effFn, Array.uncons effArgs of
        Just { info, args: origArgs }, Just { head: initArg, tail: restArgs } ->
          let origArgs' = map go origArgs
              initArg' = go initArg
              restArgs' = map go restArgs
              workerVar = NeutralExpr (Var (Qualified (Just modName) info.workerIdent))
              callArgs = fromMaybe (NonEmptyArray.singleton initArg') (NonEmptyArray.fromArray (Array.snoc origArgs' initArg'))
              workerCall = NeutralExpr (Typed info.retTy (NeutralExpr (App workerVar callArgs)))
          in case NonEmptyArray.fromArray restArgs' of
               Just restNe -> NeutralExpr (App workerCall restNe)
               Nothing -> workerCall
        _, _ -> NeutralExpr (App (go fn) (map go args))
    _ -> NeutralExpr (map go syn)
