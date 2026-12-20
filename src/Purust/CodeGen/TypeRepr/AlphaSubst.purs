-- | Capture-avoiding alpha-renaming, local variable substitution, and immediate beta-reduction.
module Purust.CodeGen.TypeRepr.AlphaSubst
  ( isTrivialPureArg
  , inlineableDupJoinBody
  , inlineableSmallPureLambda
  , inlineableSmallEffLambda
  , substLocalVars
  , alphaRenameInternalBinders
  , betaReduceWithCaptureAvoid
  , betaReduceImmediateApps
  ) where

import Prelude
import Data.Array as Array
import Data.Array.NonEmpty as NonEmptyArray
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe, isJust, isNothing)
import Data.Newtype (unwrap)
import Data.Set as Set
import Data.Tuple (Tuple(..))
import PureScript.Backend.Optimizer.CoreFn (ExprType(..), Ident(..), Literal(..), Prop(..), Qualified(..))
import PureScript.Backend.Optimizer.Semantics (NeutralExpr(..))
import PureScript.Backend.Optimizer.Syntax (BackendEffect(..), BackendOperator(..), BackendSyntax(..), Level(..), Pair(..))
import PureScript.Backend.Optimizer.Syntax as Syn
import Purust.CodeGen.TypeRepr.ExprUtils (boundNames, freeVariables, stripCodegenWrappers)
import Purust.CodeGen.TypeRepr.Names (localIdentOfPure, sanitizeIdentPure)
import Purust.CodeGen.TypeRepr.Render (extractAllArgTypes)

isTrivialPureArg :: NeutralExpr -> Boolean
isTrivialPureArg e = case stripCodegenWrappers e of
  NeutralExpr PrimUndefined -> true
  NeutralExpr (Lit (LitInt _)) -> true
  NeutralExpr (Lit (LitBoolean _)) -> true
  NeutralExpr (Lit (LitNumber _)) -> true
  NeutralExpr (Lit (LitChar _)) -> true
  NeutralExpr (Lit (LitString _)) -> true
  NeutralExpr (CtorSaturated _ _ _ _ []) -> true
  NeutralExpr (Var (Qualified _ (Ident "unit"))) -> true
  _ -> false

inlineableDupJoinBody :: Int -> NeutralExpr -> Boolean
inlineableDupJoinBody limit root = isJust (go limit root)
  where
  go :: Int -> NeutralExpr -> Maybe Int
  go rem (NeutralExpr syn)
    | rem <= 0 = Nothing
    | otherwise = case syn of
        Typed _ inner -> go rem inner
        Syn.TypeApp inner _ -> go rem inner
        Let _ _ _ _ -> Nothing
        LetRec _ _ _ -> Nothing
        Abs _ _ -> Nothing
        UncurriedAbs _ _ -> Nothing
        UncurriedEffectAbs _ _ -> Nothing
        _ -> Array.foldl (\mbR child -> mbR >>= \r -> go r child) (Just (rem - 1)) (Array.fromFoldable syn)

inlineableSmallPureLambda :: Int -> NeutralExpr -> Boolean
inlineableSmallPureLambda limit root = isJust (go limit root)
  where
  go :: Int -> NeutralExpr -> Maybe Int
  go rem (NeutralExpr syn)
    | rem <= 0 = Nothing
    | otherwise = case syn of
        Typed _ inner -> go rem inner
        Syn.TypeApp inner _ -> go rem inner
        LetRec _ _ _ -> Nothing
        Abs _ _ -> Nothing
        UncurriedAbs _ _ -> Nothing
        UncurriedEffectAbs _ _ -> Nothing
        EffectBind _ _ _ _ -> Nothing
        EffectPure _ -> Nothing
        EffectDefer _ -> Nothing
        PrimEffect _ -> Nothing
        _ -> Array.foldl (\mbR child -> mbR >>= \r -> go r child) (Just (rem - 1)) (Array.fromFoldable syn)

inlineableSmallEffLambda :: Int -> NeutralExpr -> Boolean
inlineableSmallEffLambda limit root = isJust (go limit root)
  where
  go :: Int -> NeutralExpr -> Maybe Int
  go rem (NeutralExpr syn)
    | rem <= 0 = Nothing
    | otherwise = case syn of
        Typed _ inner -> go rem inner
        Syn.TypeApp inner _ -> go rem inner
        LetRec _ _ _ -> Nothing
        App fn args ->
          let argsArr = NonEmptyArray.toArray args
              peelN n cur = case stripCodegenWrappers cur of
                NeutralExpr (Abs ps b) ->
                  let pLen = NonEmptyArray.length ps
                  in if pLen == n then Just b
                     else if pLen < n then peelN (n - pLen) b
                     else Nothing
                _ -> Nothing
          in case peelN (Array.length argsArr) fn of
            Just body ->
              Array.foldl (\mbR a -> mbR >>= \r -> go r a) (go (rem - 1) body) argsArr
            Nothing -> Array.foldl (\mbR child -> mbR >>= \r -> go r child) (Just (rem - 1)) (Array.fromFoldable syn)
        Abs _ _ -> Nothing
        UncurriedAbs _ _ -> Nothing
        UncurriedEffectAbs _ _ -> Nothing
        _ -> Array.foldl (\mbR child -> mbR >>= \r -> go r child) (Just (rem - 1)) (Array.fromFoldable syn)

substLocalVars :: Map.Map String (Tuple (Maybe Ident) Level) -> NeutralExpr -> NeutralExpr
substLocalVars initMap = go initMap
  where
  go mp e@(NeutralExpr syn)
    | Map.isEmpty mp = e
    | otherwise = case syn of
        Typed ty inner -> NeutralExpr (Typed ty (go mp inner))
        Syn.TypeApp inner tys -> NeutralExpr (Syn.TypeApp (go mp inner) tys)
        Local mbId lvl -> case Map.lookup (localIdentOfPure mbId lvl) mp of
          Just (Tuple tId tLvl) -> NeutralExpr (Local tId tLvl)
          Nothing -> e
        Var _ -> e
        CtorDef _ _ _ _ -> e
        PrimUndefined -> e
        Fail _ -> e
        Lit lit -> case lit of
          LitArray xs -> NeutralExpr (Lit (LitArray (map (go mp) xs)))
          LitRecord ps -> NeutralExpr (Lit (LitRecord (map (\(Prop k v) -> Prop k (go mp v)) ps)))
          _ -> e
        App fn args -> NeutralExpr (App (go mp fn) (map (go mp) args))
        UncurriedApp fn args -> NeutralExpr (UncurriedApp (go mp fn) (map (go mp) args))
        UncurriedEffectApp fn args -> NeutralExpr (UncurriedEffectApp (go mp fn) (map (go mp) args))
        Accessor base acc -> NeutralExpr (Accessor (go mp base) acc)
        Update base ps -> NeutralExpr (Update (go mp base) (map (\(Prop k v) -> Prop k (go mp v)) ps))
        CtorSaturated q ct tn cn fs -> NeutralExpr (CtorSaturated q ct tn cn (map (\(Tuple k v) -> Tuple k (go mp v)) fs))
        PrimOp op -> case op of
          Op1 op1 a -> NeutralExpr (PrimOp (Op1 op1 (go mp a)))
          Op2 op2 a b -> NeutralExpr (PrimOp (Op2 op2 (go mp a) (go mp b)))
        PrimEffect eff -> case eff of
          EffectRefNew a -> NeutralExpr (PrimEffect (EffectRefNew (go mp a)))
          EffectRefRead a -> NeutralExpr (PrimEffect (EffectRefRead (go mp a)))
          EffectRefWrite a b -> NeutralExpr (PrimEffect (EffectRefWrite (go mp a) (go mp b)))
        Branch bs def -> NeutralExpr (Branch (map (\(Pair c b) -> Pair (go mp c) (go mp b)) bs) (go mp def))
        EffectDefer inner -> NeutralExpr (EffectDefer (go mp inner))
        EffectPure inner -> NeutralExpr (EffectPure (go mp inner))
        EffectBind mbId lvl v b ->
          let bNm = localIdentOfPure mbId lvl
          in NeutralExpr (EffectBind mbId lvl (go mp v) (go (Map.delete bNm mp) b))
        Let mbId lvl v b ->
          let bNm = localIdentOfPure mbId lvl
          in NeutralExpr (Let mbId lvl (go mp v) (go (Map.delete bNm mp) b))
        LetRec lvl bs b ->
          let bsArr = NonEmptyArray.toArray bs
              mp' = Array.foldl (\m (Tuple (Ident n) _) -> Map.delete (sanitizeIdentPure n) m) mp bsArr
          in NeutralExpr (LetRec lvl (map (\(Tuple i v) -> Tuple i (go mp' v)) bs) (go mp' b))
        Abs ps b ->
          let mp' = Array.foldl (\m (Tuple mId l) -> Map.delete (localIdentOfPure mId l) m) mp (NonEmptyArray.toArray ps)
          in NeutralExpr (Abs ps (go mp' b))
        UncurriedAbs ps b ->
          let mp' = Array.foldl (\m (Tuple mId l) -> Map.delete (localIdentOfPure mId l) m) mp ps
          in NeutralExpr (UncurriedAbs ps (go mp' b))
        UncurriedEffectAbs ps b ->
          let mp' = Array.foldl (\m (Tuple mId l) -> Map.delete (localIdentOfPure mId l) m) mp ps
          in NeutralExpr (UncurriedEffectAbs ps (go mp' b))

alphaRenameInternalBinders :: String -> NeutralExpr -> NeutralExpr
alphaRenameInternalBinders tag root = (go 0 Map.empty root).expr
  where
  freshNm idx orig = "__purust_" <> tag <> "_b_" <> show idx <> "_" <> orig
  goList idx mp xs = Array.foldl (\acc x ->
    let r = go acc.idx mp x
    in { idx: r.idx, exprs: Array.snoc acc.exprs r.expr }
  ) { idx, exprs: [] } xs
  go idx mp e@(NeutralExpr syn) = case syn of
    Typed ty inner -> let r = go idx mp inner in r { expr = NeutralExpr (Typed ty r.expr) }
    Syn.TypeApp inner tys -> let r = go idx mp inner in r { expr = NeutralExpr (Syn.TypeApp r.expr tys) }
    Local mbId lvl -> case Map.lookup (localIdentOfPure mbId lvl) mp of
      Just (Tuple tId tLvl) -> { idx, expr: NeutralExpr (Local tId tLvl) }
      Nothing -> { idx, expr: e }
    Var _ -> { idx, expr: e }
    CtorDef _ _ _ _ -> { idx, expr: e }
    PrimUndefined -> { idx, expr: e }
    Fail _ -> { idx, expr: e }
    Lit lit -> case lit of
      LitArray xs -> let r = goList idx mp xs in { idx: r.idx, expr: NeutralExpr (Lit (LitArray r.exprs)) }
      LitRecord ps ->
        let r = Array.foldl (\acc (Prop k v) ->
              let rv = go acc.idx mp v
              in { idx: rv.idx, ps: Array.snoc acc.ps (Prop k rv.expr) }
            ) { idx, ps: [] } ps
        in { idx: r.idx, expr: NeutralExpr (Lit (LitRecord r.ps)) }
      _ -> { idx, expr: e }
    App fn args ->
      let rf = go idx mp fn
          ra = goList rf.idx mp (NonEmptyArray.toArray args)
      in case NonEmptyArray.fromArray ra.exprs of
        Just nea -> { idx: ra.idx, expr: NeutralExpr (App rf.expr nea) }
        Nothing -> { idx: ra.idx, expr: e }
    UncurriedApp fn args ->
      let rf = go idx mp fn
          ra = goList rf.idx mp args
      in { idx: ra.idx, expr: NeutralExpr (UncurriedApp rf.expr ra.exprs) }
    UncurriedEffectApp fn args ->
      let rf = go idx mp fn
          ra = goList rf.idx mp args
      in { idx: ra.idx, expr: NeutralExpr (UncurriedEffectApp rf.expr ra.exprs) }
    Accessor base acc -> let r = go idx mp base in { idx: r.idx, expr: NeutralExpr (Accessor r.expr acc) }
    Update base ps ->
      let rb = go idx mp base
          rp = Array.foldl (\acc (Prop k v) ->
            let rv = go acc.idx mp v
            in { idx: rv.idx, ps: Array.snoc acc.ps (Prop k rv.expr) }
          ) { idx: rb.idx, ps: [] } ps
      in { idx: rp.idx, expr: NeutralExpr (Update rb.expr rp.ps) }
    CtorSaturated q ct tn cn fs ->
      let rf = Array.foldl (\acc (Tuple k v) ->
            let rv = go acc.idx mp v
            in { idx: rv.idx, fs: Array.snoc acc.fs (Tuple k rv.expr) }
          ) { idx, fs: [] } fs
      in { idx: rf.idx, expr: NeutralExpr (CtorSaturated q ct tn cn rf.fs) }
    PrimOp op -> case op of
      Op1 op1 a -> let ra = go idx mp a in { idx: ra.idx, expr: NeutralExpr (PrimOp (Op1 op1 ra.expr)) }
      Op2 op2 a b ->
        let ra = go idx mp a
            rb = go ra.idx mp b
        in { idx: rb.idx, expr: NeutralExpr (PrimOp (Op2 op2 ra.expr rb.expr)) }
    PrimEffect eff -> case eff of
      EffectRefNew a -> let ra = go idx mp a in { idx: ra.idx, expr: NeutralExpr (PrimEffect (EffectRefNew ra.expr)) }
      EffectRefRead a -> let ra = go idx mp a in { idx: ra.idx, expr: NeutralExpr (PrimEffect (EffectRefRead ra.expr)) }
      EffectRefWrite a b ->
        let ra = go idx mp a
            rb = go ra.idx mp b
        in { idx: rb.idx, expr: NeutralExpr (PrimEffect (EffectRefWrite ra.expr rb.expr)) }
    Branch bs def ->
      let rbs = Array.foldl (\acc (Pair c b) ->
            let rc = go acc.idx mp c
                rb = go rc.idx mp b
            in { idx: rb.idx, bs: Array.snoc acc.bs (Pair rc.expr rb.expr) }
          ) { idx, bs: [] } (NonEmptyArray.toArray bs)
          rd = go rbs.idx mp def
      in case NonEmptyArray.fromArray rbs.bs of
        Just nea -> { idx: rd.idx, expr: NeutralExpr (Branch nea rd.expr) }
        Nothing -> { idx: rd.idx, expr: e }
    EffectDefer inner -> let r = go idx mp inner in { idx: r.idx, expr: NeutralExpr (EffectDefer r.expr) }
    EffectPure inner -> let r = go idx mp inner in { idx: r.idx, expr: NeutralExpr (EffectPure r.expr) }
    EffectBind mbId lvl v b ->
      let rv = go idx mp v
          bNm = localIdentOfPure mbId lvl
      in if bNm == "_" then
           let rb = go rv.idx mp b
           in { idx: rb.idx, expr: NeutralExpr (EffectBind mbId lvl rv.expr rb.expr) }
         else
           let nNm = freshNm rv.idx bNm
               nId = Just (Ident nNm)
               nLvl = Level (-980 - rv.idx)
               rb = go (rv.idx + 1) (Map.insert bNm (Tuple nId nLvl) mp) b
           in { idx: rb.idx, expr: NeutralExpr (EffectBind nId nLvl rv.expr rb.expr) }
    Let mbId lvl v b ->
      let rv = go idx mp v
          bNm = localIdentOfPure mbId lvl
      in if bNm == "_" then
           let rb = go rv.idx mp b
           in { idx: rb.idx, expr: NeutralExpr (Let mbId lvl rv.expr rb.expr) }
         else
           let nNm = freshNm rv.idx bNm
               nId = Just (Ident nNm)
               nLvl = Level (-980 - rv.idx)
               rb = go (rv.idx + 1) (Map.insert bNm (Tuple nId nLvl) mp) b
           in { idx: rb.idx, expr: NeutralExpr (Let nId nLvl rv.expr rb.expr) }
    LetRec _ bs b ->
      let bsArr = NonEmptyArray.toArray bs
          newLvl = Level (-980 - idx)
          renamed = Array.foldl (\acc (Tuple (Ident n) v) ->
            let bNm = sanitizeIdentPure n
                nNm = freshNm acc.idx bNm
                nId = Ident nNm
            in { idx: acc.idx + 1
               , mp: Map.insert bNm (Tuple (Just nId) newLvl) acc.mp
               , items: Array.snoc acc.items (Tuple nId v)
               }
          ) { idx: idx + 1, mp, items: [] } bsArr
          rbs = Array.foldl (\acc (Tuple i v) ->
            let rv = go acc.idx renamed.mp v
            in { idx: rv.idx, bs: Array.snoc acc.bs (Tuple i rv.expr) }
          ) { idx: renamed.idx, bs: [] } renamed.items
          rb = go rbs.idx renamed.mp b
      in case NonEmptyArray.fromArray rbs.bs of
        Just nea -> { idx: rb.idx, expr: NeutralExpr (LetRec newLvl nea rb.expr) }
        Nothing -> { idx: rb.idx, expr: e }
    Abs ps b ->
      let rp = Array.foldl (\acc (Tuple mId l) ->
            let bNm = localIdentOfPure mId l
            in if bNm == "_" then { idx: acc.idx, mp: acc.mp, ps: Array.snoc acc.ps (Tuple mId l) }
               else
                 let nNm = freshNm acc.idx bNm
                     nId = Just (Ident nNm)
                     nLvl = Level (-980 - acc.idx)
                 in { idx: acc.idx + 1, mp: Map.insert bNm (Tuple nId nLvl) acc.mp, ps: Array.snoc acc.ps (Tuple nId nLvl) }
          ) { idx, mp, ps: [] } (NonEmptyArray.toArray ps)
          rb = go rp.idx rp.mp b
      in case NonEmptyArray.fromArray rp.ps of
        Just nea -> { idx: rb.idx, expr: NeutralExpr (Abs nea rb.expr) }
        Nothing -> { idx: rb.idx, expr: NeutralExpr (Abs ps rb.expr) }
    UncurriedAbs ps b ->
      let rp = Array.foldl (\acc (Tuple mId l) ->
            let bNm = localIdentOfPure mId l
            in if bNm == "_" then { idx: acc.idx, mp: acc.mp, ps: Array.snoc acc.ps (Tuple mId l) }
               else
                 let nNm = freshNm acc.idx bNm
                     nId = Just (Ident nNm)
                     nLvl = Level (-980 - acc.idx)
                 in { idx: acc.idx + 1, mp: Map.insert bNm (Tuple nId nLvl) acc.mp, ps: Array.snoc acc.ps (Tuple nId nLvl) }
          ) { idx, mp, ps: [] } ps
          rb = go rp.idx rp.mp b
      in { idx: rb.idx, expr: NeutralExpr (UncurriedAbs rp.ps rb.expr) }
    UncurriedEffectAbs ps b ->
      let mp' = Array.foldl (\m (Tuple mId l) -> Map.delete (localIdentOfPure mId l) m) mp ps
          rb = go idx mp' b
      in { idx: rb.idx, expr: NeutralExpr (UncurriedEffectAbs ps rb.expr) }

betaReduceWithCaptureAvoid
  :: String
  -> Array (Tuple (Maybe Ident) Level)
  -> Array ExprType
  -> NeutralExpr
  -> Array NeutralExpr
  -> Maybe NeutralExpr
betaReduceWithCaptureAvoid tag paramArr paramTys rawBody args =
  let body = alphaRenameInternalBinders tag rawBody
      localIdentOfPure mbId lvl = case mbId of
        Just (Ident n) -> sanitizeIdentPure n
        Nothing -> "lvl_" <> show (unwrap lvl)
      bodyBound = boundNames body
      bodyFvs = freeVariables body
      argsFvs = Array.foldl (\s a -> Set.union s (freeVariables a)) Set.empty args
      pairs = Array.mapWithIndex (\i (Tuple (Tuple mbId lvl) arg) ->
        { idx: i, mbId, lvl, name: localIdentOfPure mbId lvl, arg, ty: fromMaybe Any (Array.index paramTys i) }
      ) (Array.zip paramArr args)
      nonWildParams = Array.filter (\p -> p.name /= "_") pairs
      dupParam = Array.length (Array.nub (map _.name nonWildParams)) /= Array.length nonWildParams
      extractLocal e = case stripCodegenWrappers e of
        NeutralExpr (Local mId l) -> Just (Tuple (localIdentOfPure mId l) (Tuple mId l))
        _ -> Nothing
      isTrivialPure e = case stripCodegenWrappers e of
        NeutralExpr (Local _ _) -> true
        NeutralExpr (Lit (LitInt _)) -> true
        NeutralExpr (Lit (LitNumber _)) -> true
        NeutralExpr (Lit (LitBoolean _)) -> true
        NeutralExpr (Lit (LitChar _)) -> true
        NeutralExpr (Lit (LitString _)) -> true
        NeutralExpr (Var _) -> true
        _ -> false
      planStep p =
        if p.name == "_" || not (Set.member p.name bodyFvs) then
          if isTrivialPure p.arg then { subst: Nothing, bind: Nothing }
          else
            let fNm = "__purust_" <> tag <> "_ign_" <> show p.idx
            in { subst: Nothing, bind: Just { mbId: Just (Ident fNm), lvl: Level (-950 - p.idx), arg: p.arg, ty: p.ty } }
        else case extractLocal p.arg of
          Just (Tuple argNm argLoc) | not (Set.member argNm bodyBound) ->
            { subst: Just (Tuple p.name argLoc), bind: Nothing }
          _ ->
            let collides = Set.member p.name argsFvs
                  || Array.any (\later -> Set.member p.name (freeVariables later.arg)) (Array.drop (p.idx + 1) pairs)
            in if not collides then
                 { subst: Nothing, bind: Just { mbId: p.mbId, lvl: p.lvl, arg: p.arg, ty: p.ty } }
               else
                 let fNm = "__purust_" <> tag <> "_a_" <> show p.idx
                     fLvl = Level (-960 - p.idx)
                     fId = Just (Ident fNm)
                 in if Set.member fNm bodyBound || Set.member fNm bodyFvs || Set.member fNm argsFvs then
                      { subst: Nothing, bind: Nothing }
                    else
                      { subst: Just (Tuple p.name (Tuple fId fLvl)), bind: Just { mbId: fId, lvl: fLvl, arg: p.arg, ty: p.ty } }
      plans = map planStep pairs
      hadFreshCollision = Array.any (\(Tuple p pl) -> p.name /= "_" && Set.member p.name bodyFvs && isNothing pl.subst && isNothing pl.bind) (Array.zip pairs plans)
  in if dupParam || hadFreshCollision then Nothing
     else
       let substMap = Map.fromFoldable (Array.mapMaybe _.subst plans)
           rewrittenBody = substLocalVars substMap body
           wrapBind pl acc = case pl.bind of
             Nothing -> acc
             Just b ->
               let typedArg = case b.ty of
                     Any -> b.arg
                     t -> NeutralExpr (Typed t b.arg)
               in NeutralExpr (Let b.mbId b.lvl typedArg acc)
       in Just (Array.foldr wrapBind rewrittenBody plans)

betaReduceImmediateApps :: Int -> NeutralExpr -> NeutralExpr
betaReduceImmediateApps = go
  where
  peelExactAbs n cur = case stripCodegenWrappers cur of
    NeutralExpr (Abs ps b) ->
      let psArr = NonEmptyArray.toArray ps
          pLen = Array.length psArr
      in if pLen == n then Just (Tuple psArr b)
         else if pLen < n then map (\(Tuple more finalB) -> Tuple (psArr <> more) finalB) (peelExactAbs (n - pLen) b)
         else Nothing
    _ -> Nothing
  go idx e@(NeutralExpr syn) = case syn of
    Typed ty inner -> NeutralExpr (Typed ty (go idx inner))
    Syn.TypeApp inner tys -> NeutralExpr (Syn.TypeApp (go idx inner) tys)
    App fn args ->
      let argsArr = map (go (idx + 1)) (NonEmptyArray.toArray args)
          fn' = go (idx + 1) fn
          fnTys = case fn' of
            NeutralExpr (Typed ty _) -> extractAllArgTypes ty
            _ -> []
      in case peelExactAbs (Array.length argsArr) fn' of
        Just (Tuple ps body) ->
          case betaReduceWithCaptureAvoid ("im" <> show idx) ps fnTys (go (idx + 2) body) argsArr of
            Just reduced -> reduced
            Nothing -> case NonEmptyArray.fromArray argsArr of
              Just nea -> NeutralExpr (App fn' nea)
              Nothing -> e
        Nothing -> case NonEmptyArray.fromArray argsArr of
          Just nea -> NeutralExpr (App fn' nea)
          Nothing -> e
    Let mbId lvl v b -> NeutralExpr (Let mbId lvl (go (idx + 1) v) (go (idx + 2) b))
    EffectBind mbId lvl v b -> NeutralExpr (EffectBind mbId lvl (go (idx + 1) v) (go (idx + 2) b))
    EffectDefer inner -> NeutralExpr (EffectDefer (go idx inner))
    EffectPure inner -> NeutralExpr (EffectPure (go idx inner))
    Branch bs def -> NeutralExpr (Branch (map (\(Pair c b) -> Pair (go (idx + 1) c) (go (idx + 2) b)) bs) (go (idx + 3) def))
    _ -> e
