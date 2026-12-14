-- | General Church/Boehm-Berarducci branch-of-Abs consumer fusion:
-- | eliminates closures and payload boxes when a branch of tagged handler-record
-- | injections is only consumed by module-local record eliminators.
module Purust.Opt.ChurchElimOpt
  ( optimizeChurchElims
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
import Data.Set (Set)
import Data.Set as Set
import Data.Traversable (traverse)
import Data.Tuple (Tuple(..), fst, snd)
import PureScript.Backend.Optimizer.Convert (BackendBindingGroup)
import PureScript.Backend.Optimizer.CoreFn (ConstructorType(..), ExprType(..), Ident(..), Literal(..), ModuleName, Prop(..), ProperName(..), Qualified(..))
import PureScript.Backend.Optimizer.Semantics (NeutralExpr(..))
import PureScript.Backend.Optimizer.Syntax (BackendAccessor(..), BackendOperator(..), BackendSyntax(..), Level, Pair(..))
import PureScript.Backend.Optimizer.Syntax as Syn
import Purust.Opt.IrHelpers (abstractions, annotation, application, arrow, extractRank2RecordElimFields, strip, typed)
import Purust.Opt.ProductLoopScalarization.Shape (PrefixLet, freshLevel, hasEffectOrRec, isTrivialExpr, isTupleQual, maximumLevel, traverseMaybe, tupleQual, unwrapTy, wrapPrefixLets)

type Groups = Array (BackendBindingGroup Ident NeutralExpr)

type ElimSpec =
  { params :: Array (Tuple (Maybe Ident) Level)
  , elimParamIdx :: Int
  , elimParamTy :: ExprType
  , handlers :: Map String { param :: Tuple (Maybe Ident) Level, body :: NeutralExpr }
  , retTy :: ExprType
  }

type InjArm =
  { lets :: Array PrefixLet
  , tag :: String
  , payload :: NeutralExpr
  }

type ChurchUse =
  { elim :: ElimSpec
  , otherArgs :: Array (Tuple Int NeutralExpr)
  , resLvl :: Level
  , resTy :: ExprType
  }

optimizeChurchElims :: ModuleName -> Groups -> Groups
optimizeChurchElims moduleName groups =
  let elimMap = collectRecordEliminators groups
  in if Map.isEmpty elimMap then groups
     else map (\g -> g { bindings = map (\(Tuple nm e) -> Tuple nm (fuseExpr moduleName elimMap e)) g.bindings }) groups

-- | Collect non-recursive module-local functions whose body directly applies one
-- | function parameter to a literal record of single-argument pure lambdas.
collectRecordEliminators :: Groups -> Map Ident ElimSpec
collectRecordEliminators = foldl addGroup Map.empty
  where
  addGroup acc g =
    if g.recursive then acc
    else foldl addBind acc g.bindings
  addBind acc (Tuple nm expr) = case parseElimSpec expr of
    Just spec -> Map.insert nm spec acc
    Nothing -> acc

parseElimSpec :: NeutralExpr -> Maybe ElimSpec
parseElimSpec expr = do
  let lam = abstractions expr
      arity = Array.length lam.args
  guard (arity >= 1 && arity <= 4 && Array.length (Array.nub (map snd lam.args)) == arity)
  let call = application lam.body
  guard (Array.length call.args == 1)
  elimLvl <- case strip call.head of
    Local _ l -> Just l
    _ -> Nothing
  elimParamIdx <- Array.findIndex (\p -> snd p == elimLvl) lam.args
  arg0 <- Array.head call.args
  props <- case strip arg0 of
    Lit (LitRecord ps) | Array.length ps >= 2 -> Just ps
    _ -> Nothing
  entries <- traverse (\(Prop k v) -> case strip v of
    Abs ps hBody | [ p ] <- NEA.toArray ps, not (hasEffectOrRec hBody) ->
      Just (Tuple k { param: p, body: hBody })
    _ -> Nothing
  ) props
  let handlers = Map.fromFoldable entries
  guard (Map.size handlers == Array.length props)
  let sig = map (arrow <<< unwrapTy) (annotation expr)
      retTy = fromMaybe Any (map _.result sig)
      elimParamTy = fromMaybe Any (sig >>= \s -> Array.index s.args elimParamIdx)
  pure { params: lam.args, elimParamIdx, elimParamTy, handlers, retTy }

-- | Pass 1: Fuse `let ev = Branch [ ... \h -> h.<tag> payload ] in ... elim ... ev ...`.
fuseExpr :: ModuleName -> Map Ident ElimSpec -> NeutralExpr -> NeutralExpr
fuseExpr moduleName elimMap rootExpr =
  evalState (go rootExpr) (maximumLevel rootExpr + 1)
  where
  go :: NeutralExpr -> State Int NeutralExpr
  go e@(NeutralExpr syn) = case syn of
    Let evId evLvl evRhs evBody -> do
      evRhs' <- go evRhs
      evBody' <- go evBody
      mbFused <- tryFuseChurchLet moduleName elimMap evLvl evRhs' evBody'
      case mbFused of
        Just fused -> go fused
        Nothing -> do
          mbOpaque <- tryFuseOpaqueRank2 moduleName elimMap evId evLvl evBody'
          case mbOpaque of
            Just evBody'' -> do
              evBody''' <- go evBody''
              pure (NeutralExpr (Let evId evLvl evRhs' evBody'''))
            Nothing -> pure (NeutralExpr (Let evId evLvl evRhs' evBody'))
    Typed ty inner -> map (NeutralExpr <<< Typed ty) (go inner)
    Syn.TypeApp inner ty -> map (\i -> NeutralExpr (Syn.TypeApp i ty)) (go inner)
    Abs ps b -> map (NeutralExpr <<< Abs ps) (go b)
    UncurriedAbs ps b -> map (NeutralExpr <<< UncurriedAbs ps) (go b)
    UncurriedEffectAbs ps b -> map (NeutralExpr <<< UncurriedEffectAbs ps) (go b)
    App fn args -> (\f' as' -> NeutralExpr (App f' as')) <$> go fn <*> traverse go args
    UncurriedApp fn args -> (\f' as' -> NeutralExpr (UncurriedApp f' as')) <$> go fn <*> traverse go args
    UncurriedEffectApp fn args -> (\f' as' -> NeutralExpr (UncurriedEffectApp f' as')) <$> go fn <*> traverse go args
    Branch arms fb ->
      (\as' f' -> NeutralExpr (Branch as' f'))
        <$> traverse (\(Pair c b) -> Pair <$> go c <*> go b) arms
        <*> go fb
    LetRec lvl bs b ->
      (\bs' b' -> NeutralExpr (LetRec lvl bs' b'))
        <$> traverse (\(Tuple id v) -> Tuple id <$> go v) bs
        <*> go b
    EffectBind mbId lvl v b -> (\v' b' -> NeutralExpr (EffectBind mbId lvl v' b')) <$> go v <*> go b
    EffectPure inner -> map (NeutralExpr <<< EffectPure) (go inner)
    EffectDefer inner -> map (NeutralExpr <<< EffectDefer) (go inner)
    Accessor b acc -> map (\b' -> NeutralExpr (Accessor b' acc)) (go b)
    Update b ps -> (\b' ps' -> NeutralExpr (Update b' ps')) <$> go b <*> traverse (\(Prop k v) -> Prop k <$> go v) ps
    PrimOp (Op1 op a) -> map (\a' -> NeutralExpr (PrimOp (Op1 op a'))) (go a)
    PrimOp (Op2 op a b) -> (\a' b' -> NeutralExpr (PrimOp (Op2 op a' b'))) <$> go a <*> go b
    CtorSaturated q ct tn cn fs -> map (NeutralExpr <<< CtorSaturated q ct tn cn) (traverse (\(Tuple k v) -> Tuple k <$> go v) fs)
    Lit (LitArray xs) -> map (NeutralExpr <<< Lit <<< LitArray) (traverse go xs)
    Lit (LitRecord ps) -> map (NeutralExpr <<< Lit <<< LitRecord) (traverse (\(Prop k v) -> Prop k <$> go v) ps)
    _ -> pure e

parseInjArm :: NeutralExpr -> Maybe InjArm
parseInjArm = peel []
  where
  peel lets e = case strip e of
    Let mbId lvl rhs body -> peel (Array.snoc lets { mbId, lvl, rhs }) body
    Abs ps body | [ Tuple _ hLvl ] <- NEA.toArray ps ->
      let call = application body
      in case call.args of
        [ payload ] -> case strip call.head of
          Accessor hBase (GetProp tag)
            | Local _ l <- strip hBase
            , l == hLvl
            , not (Set.member hLvl (freeLocalLevels payload)) ->
                Just { lets, tag, payload }
          _ -> Nothing
        _ -> Nothing
    _ -> Nothing

tryFuseChurchLet
  :: ModuleName
  -> Map Ident ElimSpec
  -> Level
  -> NeutralExpr
  -> NeutralExpr
  -> State Int (Maybe NeutralExpr)
tryFuseChurchLet moduleName elimMap evLvl evRhs evBody = case strip evRhs of
  Branch arms fb | not (hasEffectOrRec evRhs) && NEA.length arms <= 12 ->
    let
      mbParsedArms = traverse (\(Pair c b) -> map (Tuple c) (parseInjArm b)) (NEA.toArray arms)
      mbParsedFb = parseInjArm fb
    in case mbParsedArms, mbParsedFb of
      Just parsedArms, Just parsedFb ->
        let allTags = Array.snoc (map (_.tag <<< snd) parsedArms) parsedFb.tag
        in do
          mbCollected <- collectAndReplaceUses moduleName elimMap allTags evLvl Set.empty evBody
          case mbCollected of
            Nothing -> pure Nothing
            Just { uses, body: evBody' } ->
              if Array.length uses < 1 || Array.length uses > 2 then pure Nothing
              else do
                -- Hoist any non-trivial shared consumer arguments before the branch
                hoisted <- traverse (\u -> do
                  argsInfo <- traverse (\(Tuple idx a) ->
                    if isTrivialExpr a then pure { lets: [], item: Tuple idx a }
                    else do
                      aLvl <- freshLevel
                      let aRef = case annotation a of
                            Just t -> typed t (NeutralExpr (Local Nothing aLvl))
                            Nothing -> NeutralExpr (Local Nothing aLvl)
                      pure { lets: [ { mbId: Nothing, lvl: aLvl, rhs: a } ], item: Tuple idx aRef }
                  ) u.otherArgs
                  pure { lets: Array.concatMap _.lets argsInfo, use: u { otherArgs = map _.item argsInfo } }
                ) uses
                let outerLets = Array.concatMap _.lets hoisted
                    fixedUses = map _.use hoisted
                    branchTy = case fixedUses of
                      [ u0 ] -> u0.resTy
                      [ u0, u1 ] -> ADT "Tuple" [ "Data", "Tuple", "Tuple" ] [ u0.resTy, u1.resTy ]
                      _ -> Any
                fusedArms <- traverse (\(Tuple c arm) -> Pair c <$> fuseArm fixedUses arm) parsedArms
                fusedFb <- fuseArm fixedUses parsedFb
                case NEA.fromArray fusedArms of
                  Nothing -> pure Nothing
                  Just neArms ->
                    let brNode = typed branchTy (NeutralExpr (Branch neArms fusedFb))
                    in case fixedUses of
                      [ u0 ] ->
                        let inner = NeutralExpr (Let Nothing u0.resLvl brNode evBody')
                        in pure (Just (wrapPrefixLets Any outerLets inner))
                      [ u0, u1 ] -> do
                        tupLvl <- freshLevel
                        let tupRef = typed branchTy (NeutralExpr (Local Nothing tupLvl))
                            fstExpr = typed u0.resTy (NeutralExpr (Accessor tupRef (GetCtorField tupleQual ProductType (ProperName "Tuple") (Ident "Tuple") "value0" 0)))
                            sndExpr = typed u1.resTy (NeutralExpr (Accessor tupRef (GetCtorField tupleQual ProductType (ProperName "Tuple") (Ident "Tuple") "value1" 1)))
                            inner = NeutralExpr (Let Nothing tupLvl brNode
                              (NeutralExpr (Let Nothing u0.resLvl fstExpr
                                (NeutralExpr (Let Nothing u1.resLvl sndExpr evBody')))))
                        pure (Just (wrapPrefixLets Any outerLets inner))
                      _ -> pure Nothing
      _, _ -> pure Nothing
  _ -> pure Nothing

-- | Pass 2: Fuse multiple unconditional record-eliminator consumers (or inline a
-- | single stateful consumer capturing outer arguments) on an opaque rank-2
-- | parametric Church/Boehm-Berarducci value `ev :: forall res. { k_i :: A_i -> res } -> res`.
-- | By parametricity (free theorem for rank-2 sums), evaluating `ev h1` and `ev h2`
-- | unconditionally is equivalent to a single dispatch `ev { k_i: \p -> Tuple (h1_i p) (h2_i p) }`.
tryFuseOpaqueRank2
  :: ModuleName
  -> Map Ident ElimSpec
  -> Maybe Ident
  -> Level
  -> NeutralExpr
  -> State Int (Maybe NeutralExpr)
tryFuseOpaqueRank2 moduleName elimMap evId evLvl evBody =
  if not (Set.member evLvl (freeLocalLevels evBody)) then pure Nothing
  else do
    mbCollected <- collectUncondUses moduleName elimMap evLvl Set.empty evBody
    case mbCollected of
      Nothing -> pure Nothing
      Just { uses, body: evBody' } ->
        let okCount = case uses of
              [ u0 ] -> not (Array.null u0.otherArgs)
              [ _, _ ] -> true
              _ -> false
        in if not okCount then pure Nothing
           else case Array.head uses of
             Nothing -> pure Nothing
             Just u0 ->
               let rank2Ty = u0.elim.elimParamTy
               in case extractRank2RecordElimFields rank2Ty of
                 Nothing -> pure Nothing
                 Just fieldTys
                   | Array.length fieldTys < 2 || Array.length fieldTys > 12 -> pure Nothing
                   | otherwise ->
                       let keySet = Set.fromFoldable (map fst fieldTys)
                           allMatch = all (\u ->
                             case extractRank2RecordElimFields u.elim.elimParamTy of
                               Just uFields ->
                                 Set.fromFoldable (map fst uFields) == keySet
                                   && Map.keys u.elim.handlers == keySet
                               Nothing -> false
                           ) uses
                       in if not allMatch then pure Nothing
                          else do
                            hoisted <- traverse (\u -> do
                              argsInfo <- traverse (\(Tuple idx a) ->
                                if isTrivialExpr a then pure { lets: [], item: Tuple idx a }
                                else do
                                  aLvl <- freshLevel
                                  let aRef = case annotation a of
                                        Just t -> typed t (NeutralExpr (Local Nothing aLvl))
                                        Nothing -> NeutralExpr (Local Nothing aLvl)
                                  pure { lets: [ { mbId: Nothing, lvl: aLvl, rhs: a } ], item: Tuple idx aRef }
                              ) u.otherArgs
                              pure { lets: Array.concatMap _.lets argsInfo, use: u { otherArgs = map _.item argsInfo } }
                            ) uses
                            let outerLets = Array.concatMap _.lets hoisted
                                fixedUses = map _.use hoisted
                                fusedRetTy = case fixedUses of
                                  [ fu0 ] -> fu0.resTy
                                  [ fu0, fu1 ] -> ADT "Tuple" [ "Data", "Tuple", "Tuple" ] [ fu0.resTy, fu1.resTy ]
                                  _ -> Any
                            handlerProps <- traverse (\(Tuple k argTy) -> do
                              pLvl <- freshLevel
                              let pRef = if argTy /= Any
                                    then typed argTy (NeutralExpr (Local Nothing pLvl))
                                    else NeutralExpr (Local Nothing pLvl)
                              results <- traverse (\u -> case Map.lookup k u.elim.handlers of
                                Nothing -> pure (NeutralExpr PrimUndefined)
                                Just h -> do
                                  let otherMap = Map.fromFoldable (Array.mapMaybe (\(Tuple idx arg) ->
                                        map (\p -> Tuple (snd p) arg) (Array.index u.elim.params idx)) u.otherArgs)
                                  body1 <- freshenAllBinders h.body
                                  let body2 = substPayloadAndParams (snd h.param) (SubstDirect pRef) otherMap body1
                                  pure (if u.resTy /= Any then typed u.resTy body2 else body2)
                              ) fixedUses
                              let combined = case results, fixedUses of
                                    [ r0 ], [ _ ] -> r0
                                    [ r0, r1 ], [ fu0, fu1 ] ->
                                      typed (ADT "Tuple" [ "Data", "Tuple", "Tuple" ] [ fu0.resTy, fu1.resTy ])
                                        (NeutralExpr (CtorSaturated tupleQual ProductType (ProperName "Tuple") (Ident "Tuple")
                                          [ Tuple "value0" r0, Tuple "value1" r1 ]))
                                    _, _ -> NeutralExpr PrimUndefined
                                  handlerExpr = typed (Func [ argTy ] fusedRetTy)
                                    (NeutralExpr (Abs (NEA.singleton (Tuple Nothing pLvl)) combined))
                              pure (Prop k handlerExpr)
                            ) fieldTys
                            let handlerRecTy = Record (Row (map (\(Tuple k argTy) -> Tuple k (Func [ argTy ] fusedRetTy)) fieldTys) Nothing)
                                handlerRec = typed handlerRecTy (NeutralExpr (Lit (LitRecord handlerProps)))
                                evRef = typed rank2Ty (NeutralExpr (Local evId evLvl))
                                fusedCall = typed fusedRetTy (NeutralExpr (App evRef (NEA.singleton handlerRec)))
                            case fixedUses of
                              [ fu0 ] ->
                                let inner = NeutralExpr (Let Nothing fu0.resLvl fusedCall evBody')
                                in pure (Just (wrapPrefixLets Any outerLets inner))
                              [ fu0, fu1 ] -> do
                                tupLvl <- freshLevel
                                let tupRef = typed fusedRetTy (NeutralExpr (Local Nothing tupLvl))
                                    fstExpr = typed fu0.resTy (NeutralExpr (Accessor tupRef (GetCtorField tupleQual ProductType (ProperName "Tuple") (Ident "Tuple") "value0" 0)))
                                    sndExpr = typed fu1.resTy (NeutralExpr (Accessor tupRef (GetCtorField tupleQual ProductType (ProperName "Tuple") (Ident "Tuple") "value1" 1)))
                                    inner = NeutralExpr (Let Nothing tupLvl fusedCall
                                      (NeutralExpr (Let Nothing fu0.resLvl fstExpr
                                        (NeutralExpr (Let Nothing fu1.resLvl sndExpr evBody')))))
                                pure (Just (wrapPrefixLets Any outerLets inner))
                              _ -> pure Nothing

-- | Collect strictly unconditional eliminator calls on `evLvl` along the evaluation spine.
collectUncondUses
  :: ModuleName
  -> Map Ident ElimSpec
  -> Level
  -> Set Level
  -> NeutralExpr
  -> State Int (Maybe { uses :: Array ChurchUse, body :: NeutralExpr })
collectUncondUses moduleName elimMap evLvl = go
  where
  isLocalElim (NeutralExpr syn) = case syn of
    Var (Qualified mbMod fnId) | mbMod == Nothing || mbMod == Just moduleName ->
      Map.lookup fnId elimMap
    Typed _ inner -> isLocalElim inner
    Syn.TypeApp inner _ -> isLocalElim inner
    _ -> Nothing

  go innerBound e@(NeutralExpr syn) =
    if not (Set.member evLvl (freeLocalLevels e)) then pure (Just { uses: [], body: e })
    else case syn of
      Local _ l | l == evLvl -> pure Nothing
      Typed ty inner -> map (map (\r -> r { body = NeutralExpr (Typed ty r.body) })) (go innerBound inner)
      Syn.TypeApp inner ty -> map (map (\r -> r { body = NeutralExpr (Syn.TypeApp r.body ty) })) (go innerBound inner)
      App _ _ ->
        let call = application e
        in case isLocalElim call.head of
          Just elim
            | Array.length call.args == Array.length elim.params
            , Just evArg <- Array.index call.args elim.elimParamIdx
            , Local _ l <- strip evArg
            , l == evLvl ->
                let otherArgs = Array.mapMaybe (\(Tuple i a) -> if i == elim.elimParamIdx then Nothing else Just (Tuple i a)) (Array.mapWithIndex Tuple call.args)
                    otherFvs = foldl (\s (Tuple _ a) -> Set.union s (freeLocalLevels a)) Set.empty otherArgs
                in if Set.member evLvl otherFvs || not (Set.isEmpty (Set.intersection innerBound otherFvs)) || any (\p -> hasEffectOrRec (snd p)) otherArgs
                  then pure Nothing
                  else do
                    resLvl <- freshLevel
                    let resTy = fromMaybe elim.retTy (annotation e)
                        use = { elim, otherArgs, resLvl, resTy }
                        rep = if resTy /= Any then typed resTy (NeutralExpr (Local Nothing resLvl)) else NeutralExpr (Local Nothing resLvl)
                    pure (Just { uses: [ use ], body: rep })
          _ -> do
            mbH <- go innerBound call.head
            mbAs <- traverseMaybe (go innerBound) call.args
            pure (case mbH, mbAs of
              Just rh, Just ras ->
                map (\ne -> { uses: rh.uses <> Array.concatMap _.uses ras, body: NeutralExpr (App rh.body ne) }) (NEA.fromArray (map _.body ras))
              _, _ -> Nothing)
      Let mbId lvl rhs b -> do
        mbR <- go innerBound rhs
        let innerBound' = Set.insert lvl innerBound
        mbB <- if lvl == evLvl then pure (Just { uses: [], body: b }) else go innerBound' b
        pure ((\rr rb -> { uses: rr.uses <> rb.uses, body: NeutralExpr (Let mbId lvl rr.body rb.body) }) <$> mbR <*> mbB)
      Branch arms fb ->
        let armsArr = NEA.toArray arms
        in case Array.uncons armsArr of
          Just { head: Pair c0 b0, tail }
            | not (Set.member evLvl (freeLocalLevels b0))
            , not (Set.member evLvl (freeLocalLevels fb))
            , all (\(Pair ci bi) -> not (Set.member evLvl (freeLocalLevels ci)) && not (Set.member evLvl (freeLocalLevels bi))) tail -> do
                mbC0 <- go innerBound c0
                pure (map (\rc -> { uses: rc.uses, body: NeutralExpr (Branch (NEA.cons' (Pair rc.body b0) tail) fb) }) mbC0)
          _ -> pure Nothing
      PrimOp (Op1 op a) -> map (map (\r -> r { body = NeutralExpr (PrimOp (Op1 op r.body)) })) (go innerBound a)
      PrimOp (Op2 op a b) -> do
        mbA <- go innerBound a
        mbB <- go innerBound b
        pure ((\ra rb -> { uses: ra.uses <> rb.uses, body: NeutralExpr (PrimOp (Op2 op ra.body rb.body)) }) <$> mbA <*> mbB)
      Accessor base acc -> map (map (\r -> r { body = NeutralExpr (Accessor r.body acc) })) (go innerBound base)
      Update base ps -> do
        mbB <- go innerBound base
        mbPs <- traverseMaybe (\(Prop k v) -> map (map (\r -> { uses: r.uses, prop: Prop k r.body })) (go innerBound v)) ps
        pure ((\rb rps -> { uses: rb.uses <> Array.concatMap _.uses rps, body: NeutralExpr (Update rb.body (map _.prop rps)) }) <$> mbB <*> mbPs)
      CtorSaturated q ct tn cn fs -> do
        mbFs <- traverseMaybe (\(Tuple k v) -> map (map (\r -> { uses: r.uses, item: Tuple k r.body })) (go innerBound v)) fs
        pure (map (\rfs -> { uses: Array.concatMap _.uses rfs, body: NeutralExpr (CtorSaturated q ct tn cn (map _.item rfs)) }) mbFs)
      Lit (LitArray xs) -> do
        mbXs <- traverseMaybe (go innerBound) xs
        pure (map (\rxs -> { uses: Array.concatMap _.uses rxs, body: NeutralExpr (Lit (LitArray (map _.body rxs))) }) mbXs)
      Lit (LitRecord ps) -> do
        mbPs <- traverseMaybe (\(Prop k v) -> map (map (\r -> { uses: r.uses, prop: Prop k r.body })) (go innerBound v)) ps
        pure (map (\rps -> { uses: Array.concatMap _.uses rps, body: NeutralExpr (Lit (LitRecord (map _.prop rps))) }) mbPs)
      _ -> pure Nothing

collectAndReplaceUses
  :: ModuleName
  -> Map Ident ElimSpec
  -> Array String
  -> Level
  -> Set Level
  -> NeutralExpr
  -> State Int (Maybe { uses :: Array ChurchUse, body :: NeutralExpr })
collectAndReplaceUses moduleName elimMap allTags evLvl = go
  where
  isLocalElim (NeutralExpr syn) = case syn of
    Var (Qualified mbMod fnId) | mbMod == Nothing || mbMod == Just moduleName ->
      Map.lookup fnId elimMap
    Typed _ inner -> isLocalElim inner
    Syn.TypeApp inner _ -> isLocalElim inner
    _ -> Nothing

  go innerBound e@(NeutralExpr syn) =
    if not (Set.member evLvl (freeLocalLevels e)) then pure (Just { uses: [], body: e })
    else case syn of
      Local _ l | l == evLvl -> pure Nothing
      Typed ty inner -> map (map (\r -> r { body = NeutralExpr (Typed ty r.body) })) (go innerBound inner)
      Syn.TypeApp inner ty -> map (map (\r -> r { body = NeutralExpr (Syn.TypeApp r.body ty) })) (go innerBound inner)
      App _ _ ->
        let call = application e
        in case isLocalElim call.head of
          Just elim
            | Array.length call.args == Array.length elim.params
            , Just evArg <- Array.index call.args elim.elimParamIdx
            , Local _ l <- strip evArg
            , l == evLvl
            , all (\t -> Map.member t elim.handlers) allTags ->
                let otherArgs = Array.mapMaybe (\(Tuple i a) -> if i == elim.elimParamIdx then Nothing else Just (Tuple i a)) (Array.mapWithIndex Tuple call.args)
                    otherFvs = foldl (\s (Tuple _ a) -> Set.union s (freeLocalLevels a)) Set.empty otherArgs
                in if Set.member evLvl otherFvs || not (Set.isEmpty (Set.intersection innerBound otherFvs)) || any (\p -> hasEffectOrRec (snd p)) otherArgs
                  then pure Nothing
                  else do
                    resLvl <- freshLevel
                    let resTy = fromMaybe elim.retTy (annotation e)
                        use = { elim, otherArgs, resLvl, resTy }
                        rep = if resTy /= Any then typed resTy (NeutralExpr (Local Nothing resLvl)) else NeutralExpr (Local Nothing resLvl)
                    pure (Just { uses: [ use ], body: rep })
          _ -> do
            mbH <- go innerBound call.head
            mbAs <- traverseMaybe (go innerBound) call.args
            pure (case mbH, mbAs of
              Just rh, Just ras ->
                map (\ne -> { uses: rh.uses <> Array.concatMap _.uses ras, body: NeutralExpr (App rh.body ne) }) (NEA.fromArray (map _.body ras))
              _, _ -> Nothing)
      Let mbId lvl rhs b -> do
        mbR <- go innerBound rhs
        let innerBound' = Set.insert lvl innerBound
        mbB <- if lvl == evLvl then pure (Just { uses: [], body: b }) else go innerBound' b
        pure ((\rr rb -> { uses: rr.uses <> rb.uses, body: NeutralExpr (Let mbId lvl rr.body rb.body) }) <$> mbR <*> mbB)
      Branch arms fb -> do
        mbAs <- traverseMaybe (\(Pair c b) -> do
          mbC <- go innerBound c
          mbB <- go innerBound b
          pure ((\rc rb -> { uses: rc.uses <> rb.uses, pair: Pair rc.body rb.body }) <$> mbC <*> mbB)) (NEA.toArray arms)
        mbFb <- go innerBound fb
        pure (case mbAs, mbFb of
          Just ras, Just rfb ->
            map (\ne -> { uses: Array.concatMap _.uses ras <> rfb.uses, body: NeutralExpr (Branch ne rfb.body) }) (NEA.fromArray (map _.pair ras))
          _, _ -> Nothing)
      PrimOp (Op1 op a) -> map (map (\r -> r { body = NeutralExpr (PrimOp (Op1 op r.body)) })) (go innerBound a)
      PrimOp (Op2 op a b) -> do
        mbA <- go innerBound a
        mbB <- go innerBound b
        pure ((\ra rb -> { uses: ra.uses <> rb.uses, body: NeutralExpr (PrimOp (Op2 op ra.body rb.body)) }) <$> mbA <*> mbB)
      Accessor base acc -> map (map (\r -> r { body = NeutralExpr (Accessor r.body acc) })) (go innerBound base)
      Update base ps -> do
        mbB <- go innerBound base
        mbPs <- traverseMaybe (\(Prop k v) -> map (map (\r -> { uses: r.uses, prop: Prop k r.body })) (go innerBound v)) ps
        pure ((\rb rps -> { uses: rb.uses <> Array.concatMap _.uses rps, body: NeutralExpr (Update rb.body (map _.prop rps)) }) <$> mbB <*> mbPs)
      CtorSaturated q ct tn cn fs -> do
        mbFs <- traverseMaybe (\(Tuple k v) -> map (map (\r -> { uses: r.uses, item: Tuple k r.body })) (go innerBound v)) fs
        pure (map (\rfs -> { uses: Array.concatMap _.uses rfs, body: NeutralExpr (CtorSaturated q ct tn cn (map _.item rfs)) }) mbFs)
      Lit (LitArray xs) -> do
        mbXs <- traverseMaybe (go innerBound) xs
        pure (map (\rxs -> { uses: Array.concatMap _.uses rxs, body: NeutralExpr (Lit (LitArray (map _.body rxs))) }) mbXs)
      Lit (LitRecord ps) -> do
        mbPs <- traverseMaybe (\(Prop k v) -> map (map (\r -> { uses: r.uses, prop: Prop k r.body })) (go innerBound v)) ps
        pure (map (\rps -> { uses: Array.concatMap _.uses rps, body: NeutralExpr (Lit (LitRecord (map _.prop rps))) }) mbPs)
      _ -> pure Nothing

-- | Beta-reduce all fused consumers for one arm, scalarizing direct record/tuple payloads.
fuseArm :: Array ChurchUse -> InjArm -> State Int NeutralExpr
fuseArm uses arm = do
  let
    -- Check whether payload comes from the last `let` in `arm.lets` and is unused elsewhere.
    Tuple baseLets payloadSrc = case Array.unsnoc arm.lets of
      Just { init, last }
        | Local _ l <- strip arm.payload
        , l == last.lvl
        , not (any (\pl -> Set.member l (freeLocalLevels pl.rhs)) init) ->
            Tuple init last.rhs
      _ -> Tuple arm.lets arm.payload
    handlersForTag = Array.mapMaybe (\u -> Map.lookup arm.tag u.elim.handlers) uses
  Tuple extraLets payloadSubst <- case strip payloadSrc of
    Lit (LitRecord pProps)
      | all (\h -> onlyPropReads (snd h.param) h.body) handlersForTag -> do
          propInfo <- traverse (\(Prop k v) ->
            if isTrivialExpr v then pure { lets: [], entry: Tuple k v }
            else do
              lvl <- freshLevel
              let refE = case annotation v of
                    Just t -> typed t (NeutralExpr (Local Nothing lvl))
                    Nothing -> NeutralExpr (Local Nothing lvl)
              pure { lets: [ { mbId: Nothing, lvl, rhs: v } ], entry: Tuple k refE }
          ) pProps
          pure (Tuple (Array.concatMap _.lets propInfo) (SubstRecord (Map.fromFoldable (map _.entry propInfo))))
    CtorSaturated q _ _ _ [ Tuple _ a, Tuple _ b ]
      | isTupleQual q
      , all (\h -> onlyTupleFieldReads (snd h.param) h.body) handlersForTag -> do
          let mkBind v = if isTrivialExpr v then pure { lets: [], ref: v } else do
                lvl <- freshLevel
                let refE = case annotation v of
                      Just t -> typed t (NeutralExpr (Local Nothing lvl))
                      Nothing -> NeutralExpr (Local Nothing lvl)
                pure { lets: [ { mbId: Nothing, lvl, rhs: v } ], ref: refE }
          ra <- mkBind a
          rb <- mkBind b
          pure (Tuple (ra.lets <> rb.lets) (SubstTuple ra.ref rb.ref))
    _ ->
      if isTrivialExpr payloadSrc then pure (Tuple [] (SubstDirect payloadSrc))
      else do
        pLvl <- freshLevel
        let pRef = case annotation payloadSrc of
              Just t -> typed t (NeutralExpr (Local Nothing pLvl))
              Nothing -> NeutralExpr (Local Nothing pLvl)
        pure (Tuple [ { mbId: Nothing, lvl: pLvl, rhs: payloadSrc } ] (SubstDirect pRef))
  results <- traverse (\u -> case Map.lookup arm.tag u.elim.handlers of
    Nothing -> pure (NeutralExpr PrimUndefined)
    Just h -> do
      let otherMap = Map.fromFoldable (Array.mapMaybe (\(Tuple idx arg) ->
            map (\p -> Tuple (snd p) arg) (Array.index u.elim.params idx)) u.otherArgs)
      body1 <- freshenAllBinders h.body
      let body2 = substPayloadAndParams (snd h.param) payloadSubst otherMap body1
      pure (if u.resTy /= Any then typed u.resTy body2 else body2)
  ) uses
  let combined = case results, uses of
        [ r0 ], [ _ ] -> r0
        [ r0, r1 ], [ u0, u1 ] ->
          typed (ADT "Tuple" [ "Data", "Tuple", "Tuple" ] [ u0.resTy, u1.resTy ])
            (NeutralExpr (CtorSaturated tupleQual ProductType (ProperName "Tuple") (Ident "Tuple")
              [ Tuple "value0" r0, Tuple "value1" r1 ]))
        _, _ -> NeutralExpr PrimUndefined
  pure (wrapPrefixLets Any (baseLets <> extraLets) combined)

data PayloadSubst
  = SubstDirect NeutralExpr
  | SubstRecord (Map String NeutralExpr)
  | SubstTuple NeutralExpr NeutralExpr

onlyPropReads :: Level -> NeutralExpr -> Boolean
onlyPropReads target = go
  where
  go e@(NeutralExpr syn) =
    if not (Set.member target (freeLocalLevels e)) then true
    else case syn of
      Typed _ inner -> go inner
      Syn.TypeApp inner _ -> go inner
      Accessor base (GetProp _) | Local _ l <- strip base, l == target -> true
      Local _ l -> l /= target
      Let _ l rhs b -> go rhs && (l == target || go b)
      _ -> all go syn

onlyTupleFieldReads :: Level -> NeutralExpr -> Boolean
onlyTupleFieldReads target = go
  where
  go e@(NeutralExpr syn) =
    if not (Set.member target (freeLocalLevels e)) then true
    else case syn of
      Typed _ inner -> go inner
      Syn.TypeApp inner _ -> go inner
      Accessor base (GetCtorField q _ _ _ _ idx) | isTupleQual q, idx == 0 || idx == 1, Local _ l <- strip base, l == target -> true
      Local _ l -> l /= target
      Let _ l rhs b -> go rhs && (l == target || go b)
      _ -> all go syn

substPayloadAndParams :: Level -> PayloadSubst -> Map Level NeutralExpr -> NeutralExpr -> NeutralExpr
substPayloadAndParams paramLvl pSubst otherMap = go
  where
  go e@(NeutralExpr syn) = case syn of
    Accessor base (GetProp k)
      | SubstRecord m <- pSubst
      , Local _ l <- strip base
      , l == paramLvl
      , Just rep <- Map.lookup k m -> rep
    Accessor base (GetCtorField q _ _ _ _ idx)
      | SubstTuple a b <- pSubst
      , isTupleQual q
      , Local _ l <- strip base
      , l == paramLvl ->
          if idx == 0 then a else if idx == 1 then b else NeutralExpr (map go syn)
    Local _ l ->
      if l == paramLvl then case pSubst of
        SubstDirect rep -> rep
        _ -> e
      else fromMaybe e (Map.lookup l otherMap)
    _ -> NeutralExpr (map go syn)

freshenAllBinders :: NeutralExpr -> State Int NeutralExpr
freshenAllBinders = go Map.empty
  where
  go env (NeutralExpr syn) = case syn of
    Local mbId l -> pure (NeutralExpr (Local mbId (fromMaybe l (Map.lookup l env))))
    Let mbId l rhs b -> do
      rhs' <- go env rhs
      l' <- freshLevel
      b' <- go (Map.insert l l' env) b
      pure (NeutralExpr (Let mbId l' rhs' b'))
    EffectBind mbId l v b -> do
      v' <- go env v
      l' <- freshLevel
      b' <- go (Map.insert l l' env) b
      pure (NeutralExpr (EffectBind mbId l' v' b'))
    Abs ps b -> do
      psInfo <- traverse (\(Tuple m l) -> map (\l' -> { orig: l, fresh: l', param: Tuple m l' }) freshLevel) ps
      let env' = foldl (\acc r -> Map.insert r.orig r.fresh acc) env psInfo
      b' <- go env' b
      pure (NeutralExpr (Abs (map _.param psInfo) b'))
    UncurriedAbs ps b -> do
      psInfo <- traverse (\(Tuple m l) -> map (\l' -> { orig: l, fresh: l', param: Tuple m l' }) freshLevel) ps
      let env' = foldl (\acc r -> Map.insert r.orig r.fresh acc) env psInfo
      b' <- go env' b
      pure (NeutralExpr (UncurriedAbs (map _.param psInfo) b'))
    UncurriedEffectAbs ps b -> do
      psInfo <- traverse (\(Tuple m l) -> map (\l' -> { orig: l, fresh: l', param: Tuple m l' }) freshLevel) ps
      let env' = foldl (\acc r -> Map.insert r.orig r.fresh acc) env psInfo
      b' <- go env' b
      pure (NeutralExpr (UncurriedEffectAbs (map _.param psInfo) b'))
    LetRec l bs b -> do
      l' <- freshLevel
      let env' = Map.insert l l' env
      bs' <- traverse (\(Tuple id v) -> Tuple id <$> go env' v) bs
      b' <- go env' b
      pure (NeutralExpr (LetRec l' bs' b'))
    _ -> map NeutralExpr (traverse (go env) syn)

freeLocalLevels :: NeutralExpr -> Set Level
freeLocalLevels = Map.keys <<< freeLocalsWithId

freeLocalsWithId :: NeutralExpr -> Map Level (Maybe Ident)
freeLocalsWithId (NeutralExpr syn) = case syn of
  Local mbId l -> Map.singleton l mbId
  Let _ l rhs b -> Map.union (freeLocalsWithId rhs) (Map.delete l (freeLocalsWithId b))
  EffectBind _ l v b -> Map.union (freeLocalsWithId v) (Map.delete l (freeLocalsWithId b))
  Abs ps b -> foldl (\m (Tuple _ l) -> Map.delete l m) (freeLocalsWithId b) ps
  UncurriedAbs ps b -> foldl (\m (Tuple _ l) -> Map.delete l m) (freeLocalsWithId b) ps
  UncurriedEffectAbs ps b -> foldl (\m (Tuple _ l) -> Map.delete l m) (freeLocalsWithId b) ps
  LetRec l bs b ->
    Map.delete l (foldl (\m (Tuple _ v) -> Map.union m (freeLocalsWithId v)) (freeLocalsWithId b) bs)
  _ -> foldl (\m child -> Map.union m (freeLocalsWithId child)) Map.empty syn
