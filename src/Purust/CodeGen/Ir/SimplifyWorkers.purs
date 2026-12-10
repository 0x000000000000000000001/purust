-- | Branch eta-lifting and curried effect-worker normalization for recursive bindings.
module Purust.CodeGen.Ir.SimplifyWorkers
  ( tryBranchEtaLift
  , tryCurriedEffectWorker
  ) where

import Prelude
import Control.Alternative (guard)
import Data.Array as Array
import Data.Array.NonEmpty as NonEmptyArray
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe)
import Data.Newtype (unwrap)
import Data.Set as Set
import Data.Traversable (traverse)
import Data.Tuple (Tuple(..))
import PureScript.Backend.Optimizer.CoreFn (ExprType(..), Ident(..), Literal(..), Prop(..), Qualified(..))
import PureScript.Backend.Optimizer.CoreFn as CoreFn
import PureScript.Backend.Optimizer.Semantics (NeutralExpr(..))
import PureScript.Backend.Optimizer.Syntax (BackendOperator(..), BackendOperator1(..), BackendOperator2(..), BackendSyntax(..), Level(..), Pair(..))
import PureScript.Backend.Optimizer.Syntax as Syn
import Purust.CodeGen.Ir.Core (inferTypeExpr)
import Purust.CodeGen.Prelude (maxNativeFunctionArity)
import Purust.CodeGen.TypeRepr (directCallName, exprChildren, extractAbsParams, extractAllArgTypes, freeVariables, isEffectNode, leadingAbsArity, localVarName, sanitizeIdent, stripCodegenWrappers, unwrapType)

tryBranchEtaLift
  :: String
  -> String
  -> String
  -> Map.Map String ExprType
  -> Map.Map String (Array (Tuple String ExprType))
  -> Array ExprType
  -> NeutralExpr
  -> Maybe (Tuple (Array String) NeutralExpr)
tryBranchEtaLift currentMod identName rawIdentName aritiesMap globalClassFields argTypes expr =
  let
    totalN = Array.length argTypes
    prefixArity = leadingAbsArity expr
    remCount = totalN - prefixArity
  in if prefixArity <= 0 || remCount <= 0 || remCount > maxNativeFunctionArity then Nothing
     else case extractAbsParams prefixArity expr of
       Nothing -> Nothing
       Just (Tuple prefixParams body) ->
         let
           prefixTypes = Array.take prefixArity argTypes
           remTypes = Array.drop prefixArity argTypes
           remNames = Array.mapWithIndex (\i _ -> "__purust_eta_" <> show i) remTypes
           remNameSet = Set.fromFoldable remNames
           prefixBound = Map.fromFoldable (Array.filter (\(Tuple nm _) -> nm /= "_") (Array.zip prefixParams prefixTypes))
           selfVar = NeutralExpr (Var (Qualified Nothing (Ident rawIdentName)))
           nameOf mbId lvl = case mbId of
             Just (Ident n) -> sanitizeIdent n
             Nothing -> "lvl_" <> show (unwrap lvl)

           peelCurried e = case stripCodegenWrappers e of
             NeutralExpr (App f as) ->
               let inner = peelCurried f
               in { head: inner.head, args: inner.args <> NonEmptyArray.toArray as }
             other -> { head: other, args: [] }

           countSaturatedLocalUses targetName targetArity = go
             where
             combine xs = Array.foldl (\mbA x -> do
               a <- mbA
               b <- go x
               pure (a + b)
             ) (Just 0) xs
             go e@(NeutralExpr syn)
               | not (Set.member targetName (freeVariables e)) = Just 0
               | otherwise = case peelCurried e of
                   pa | localVarName pa.head == Just targetName && Array.length pa.args == targetArity ->
                     if Array.any (\a -> Set.member targetName (freeVariables a)) pa.args then Nothing
                     else Just 1
                   _ -> case syn of
                     Local mbId lvl | nameOf mbId lvl == targetName -> Nothing
                     Typed _ inner -> go inner
                     Syn.TypeApp inner _ -> go inner
                     App f as -> do
                       cf <- go f
                       ca <- combine (NonEmptyArray.toArray as)
                       pure (cf + ca)
                     UncurriedApp f as -> do
                       cf <- go f
                       ca <- combine as
                       pure (cf + ca)
                     UncurriedEffectApp f as -> do
                       cf <- go f
                       ca <- combine as
                       pure (cf + ca)
                     Branch bs def -> do
                       cb <- combine (Array.concatMap (\(Pair c b) -> [ c, b ]) (NonEmptyArray.toArray bs))
                       cd <- go def
                       pure (cb + cd)
                     Let mbId lvl v b -> do
                       cv <- go v
                       cb <- if nameOf mbId lvl == targetName then Just 0 else go b
                       pure (cv + cb)
                     EffectBind mbId lvl v b -> do
                       cv <- go v
                       cb <- if nameOf mbId lvl == targetName then Just 0 else go b
                       pure (cv + cb)
                     EffectPure inner -> go inner
                     EffectDefer inner -> go inner
                     Abs params b ->
                       let pNames = map (\(Tuple mbId lvl) -> nameOf mbId lvl) (NonEmptyArray.toArray params)
                       in if Array.elem targetName pNames then Just 0 else go b
                     CtorSaturated _ _ _ _ fs -> combine (map (\(Tuple _ v) -> v) fs)
                     Accessor base _ -> go base
                     Update base ps -> do
                       cb <- go base
                       cp <- combine (map (\(Prop _ v) -> v) ps)
                       pure (cb + cp)
                     PrimOp (Op1 _ a) -> go a
                     PrimOp (Op2 _ a b) -> (+) <$> go a <*> go b
                     Lit (LitArray xs) -> combine xs
                     Lit (LitRecord ps) -> combine (map (\(Prop _ v) -> v) ps)
                     _ -> Nothing

           flattenSelf :: Map.Map String (Array NeutralExpr) -> NeutralExpr -> NeutralExpr
           flattenSelf partialMap e@(NeutralExpr syn) = case peelCurried e of
             pa | directCallName currentMod pa.head == Just identName && Array.length pa.args == totalN ->
               let flatArgs = map (flattenSelf partialMap) pa.args
               in case NonEmptyArray.fromArray flatArgs of
                    Just nea -> NeutralExpr (App pa.head nea)
                    Nothing -> e
             pa | Just vName <- localVarName pa.head
                , Just pArgs <- Map.lookup vName partialMap
                , Array.length pa.args == remCount ->
               let flatArgs = map (flattenSelf partialMap) (pArgs <> pa.args)
               in case NonEmptyArray.fromArray flatArgs of
                    Just nea -> NeutralExpr (App selfVar nea)
                    Nothing -> e
             _ -> case syn of
               Typed ty inner -> NeutralExpr (Typed ty (flattenSelf partialMap inner))
               Syn.TypeApp inner t -> NeutralExpr (Syn.TypeApp (flattenSelf partialMap inner) t)
               App f as -> NeutralExpr (App (flattenSelf partialMap f) (map (flattenSelf partialMap) as))
               UncurriedApp f as -> NeutralExpr (UncurriedApp (flattenSelf partialMap f) (map (flattenSelf partialMap) as))
               UncurriedEffectApp f as -> NeutralExpr (UncurriedEffectApp (flattenSelf partialMap f) (map (flattenSelf partialMap) as))
               Branch bs def -> NeutralExpr (Branch (map (\(Pair c b) -> Pair (flattenSelf partialMap c) (flattenSelf partialMap b)) bs) (flattenSelf partialMap def))
               Let mbId lvl v b ->
                 let nm = nameOf mbId lvl
                 in NeutralExpr (Let mbId lvl (flattenSelf partialMap v) (flattenSelf (Map.delete nm partialMap) b))
               EffectBind mbId lvl v b ->
                 let nm = nameOf mbId lvl
                 in NeutralExpr (EffectBind mbId lvl (flattenSelf partialMap v) (flattenSelf (Map.delete nm partialMap) b))
               EffectPure inner -> NeutralExpr (EffectPure (flattenSelf partialMap inner))
               EffectDefer inner -> NeutralExpr (EffectDefer (flattenSelf partialMap inner))
               Abs params b ->
                 let nextMap = Array.foldl (\m (Tuple mbId lvl) -> Map.delete (nameOf mbId lvl) m) partialMap (NonEmptyArray.toArray params)
                 in NeutralExpr (Abs params (flattenSelf nextMap b))
               UncurriedAbs params b ->
                 let nextMap = Array.foldl (\m (Tuple mbId lvl) -> Map.delete (nameOf mbId lvl) m) partialMap params
                 in NeutralExpr (UncurriedAbs params (flattenSelf nextMap b))
               UncurriedEffectAbs params b ->
                 let nextMap = Array.foldl (\m (Tuple mbId lvl) -> Map.delete (nameOf mbId lvl) m) partialMap params
                 in NeutralExpr (UncurriedEffectAbs params (flattenSelf nextMap b))
               LetRec lvl bs b ->
                 let nextMap = Array.foldl (\m (Tuple (Ident n) _) -> Map.delete (sanitizeIdent n) m) partialMap (NonEmptyArray.toArray bs)
                 in NeutralExpr (LetRec lvl (map (\(Tuple i v) -> Tuple i (flattenSelf nextMap v)) bs) (flattenSelf nextMap b))
               CtorSaturated q t tn cn fs -> NeutralExpr (CtorSaturated q t tn cn (map (\(Tuple k v) -> Tuple k (flattenSelf partialMap v)) fs))
               Accessor base acc -> NeutralExpr (Accessor (flattenSelf partialMap base) acc)
               Update base ps -> NeutralExpr (Update (flattenSelf partialMap base) (map (\(Prop k v) -> Prop k (flattenSelf partialMap v)) ps))
               PrimOp (Op1 op a) -> NeutralExpr (PrimOp (Op1 op (flattenSelf partialMap a)))
               PrimOp (Op2 op a b) -> NeutralExpr (PrimOp (Op2 op (flattenSelf partialMap a) (flattenSelf partialMap b)))
               PrimEffect pe -> NeutralExpr (PrimEffect (map (flattenSelf partialMap) pe))
               Lit (LitArray xs) -> NeutralExpr (Lit (LitArray (map (flattenSelf partialMap) xs)))
               Lit (LitRecord ps) -> NeutralExpr (Lit (LitRecord (map (\(Prop k v) -> Prop k (flattenSelf partialMap v)) ps)))
               _ -> e

           pushLeaves :: Map.Map String ExprType -> Map.Map String (Array NeutralExpr) -> NeutralExpr -> Maybe NeutralExpr
           pushLeaves curBound partialMap node = case stripCodegenWrappers node of
             NeutralExpr (Branch bs def) -> do
               bs' <- traverse (\(Pair c b) -> Pair (flattenSelf partialMap c) <$> pushLeaves curBound partialMap b) bs
               def' <- pushLeaves curBound partialMap def
               pure (NeutralExpr (Branch bs' def'))
             NeutralExpr (Let mbId lvl val inner) ->
               let lName = nameOf mbId lvl
               in if Set.member lName remNameSet then Nothing
                  else case peelCurried val of
                    pa | directCallName currentMod pa.head == Just identName
                       , Array.length pa.args == prefixArity
                       , countSaturatedLocalUses lName remCount inner == Just 1 ->
                         pushLeaves curBound (Map.insert lName pa.args partialMap) inner
                    _ ->
                      let valTy = inferTypeExpr currentMod aritiesMap globalClassFields curBound val
                      in map (NeutralExpr <<< Let mbId lvl (flattenSelf partialMap val))
                           (pushLeaves (Map.insert lName valTy curBound) (Map.delete lName partialMap) inner)
             NeutralExpr (Fail msg) -> Just (NeutralExpr (Fail msg))
             leaf -> case extractAbsParams remCount leaf of
               Just (Tuple leafParams leafBody)
                 | not (Array.any (\p -> Set.member p remNameSet) leafParams) ->
                     let leafTy = inferTypeExpr currentMod aritiesMap globalClassFields curBound leaf
                         leafArgTys = extractAllArgTypes leafTy
                         innerPartial = Array.foldl (\m p -> Map.delete p m) partialMap leafParams
                         flatBody = flattenSelf innerPartial leafBody
                         typedArgs = Array.mapWithIndex (\i nm ->
                           let targetTy = fromMaybe (fromMaybe Any (Array.index remTypes i)) (Array.index leafArgTys i)
                           in NeutralExpr (Typed targetTy (NeutralExpr (Local (Just (Ident nm)) (Level (-1)))))
                         ) remNames
                         boundBody = Array.foldr (\(Tuple p argE) acc ->
                           if p == "_" then acc
                           else NeutralExpr (Let (Just (Ident p)) (Level (-1)) argE acc)
                         ) flatBody (Array.zip leafParams typedArgs)
                     in Just boundBody
               _ -> Nothing
         in map (\lifted -> Tuple (prefixParams <> remNames) lifted) (pushLeaves prefixBound Map.empty body)

-- Lift a self-recursive top-level function whose branches all return `k`
-- curried lambdas wrapping an `Effect` (e.g. `ReaderT r (StateT s Effect)`)
-- into a flat internal TCO `Effect` worker so recursive steps run in a loop
-- without allocating closures per iteration.
tryCurriedEffectWorker
  :: String
  -> String
  -> String
  -> Map.Map String ExprType
  -> Map.Map String (Array (Tuple String ExprType))
  -> Map.Map String ExprType
  -> Array String
  -> Array ExprType
  -> ExprType
  -> NeutralExpr
  -> Maybe { extraCount :: Int, extraParams :: Array String, extraTypes :: Array ExprType, workerBody :: NeutralExpr }
tryCurriedEffectWorker currentMod identName _rawIdentName _aritiesMap _globalClassFields _bound prefixParams argTypes _retType body =
  let
    prefixArity = Array.length prefixParams
    nameOf mbId lvl = case mbId of
      Just (Ident n) -> sanitizeIdent n
      Nothing -> "lvl_" <> show (unwrap lvl)
    peelCurriedAbs acc e = case stripCodegenWrappers e of
      NeutralExpr (Abs params inner) ->
        let ps = map (\(Tuple mbId lvl) -> nameOf mbId lvl) (NonEmptyArray.toArray params)
        in peelCurriedAbs (acc <> ps) inner
      other -> { params: acc, body: other }
    peelCurriedAbsTyped acc e = case e of
      NeutralExpr (Typed ty inner) -> case stripCodegenWrappers inner of
        NeutralExpr (Abs params body') ->
          let argTys = extractAllArgTypes ty
              ps = Array.mapWithIndex (\i (Tuple mbId lvl) ->
                Tuple (nameOf mbId lvl) (fromMaybe Any (Array.index argTys i))
              ) (NonEmptyArray.toArray params)
          in peelCurriedAbsTyped (acc <> ps) body'
        _ -> peelCurriedAbsTyped acc inner
      NeutralExpr (Syn.TypeApp inner _) -> peelCurriedAbsTyped acc inner
      NeutralExpr (Abs params body') ->
        let ps = map (\(Tuple mbId lvl) -> Tuple (nameOf mbId lvl) Any) (NonEmptyArray.toArray params)
        in peelCurriedAbsTyped (acc <> ps) body'
      other -> { params: acc, body: other }
    peelCurriedApp e = case stripCodegenWrappers e of
      NeutralExpr (App f as) ->
        let inner = peelCurriedApp f
        in { head: inner.head, args: inner.args <> NonEmptyArray.toArray as }
      other -> { head: other, args: [] }
    isEffectRet = case unwrapType _retType of
      Any -> true
      ADT _ [ "Effect", "Effect" ] _ -> true
      CoreFn.TypeApp (ADT _ [ "Effect", "Effect" ] _) _ -> true
      ADT _ [ "Control", "Monad", "ST", "Internal", "ST" ] _ -> true
      CoreFn.TypeApp (ADT _ [ "Control", "Monad", "ST", "Internal", "ST" ] _) _ -> true
      CoreFn.TypeApp (CoreFn.TypeApp (ADT _ [ "Control", "Monad", "ST", "Internal", "ST" ] _) _) _ -> true
      _ -> false
    leafDepth e = case stripCodegenWrappers e of
      NeutralExpr (Branch bs def) -> do
        ds <- traverse (\(Pair _ b) -> leafDepth b) (NonEmptyArray.toArray bs)
        dd <- leafDepth def
        let allDs = Array.snoc ds dd
        d0 <- Array.head allDs
        guard (Array.all (_ == d0) allDs)
        pure d0
      NeutralExpr (Let _ _ _ inner) -> leafDepth inner
      NeutralExpr (Fail _) -> Nothing
      leaf ->
        let info = peelCurriedAbs [] leaf
            k = Array.length info.params
        in if ((k >= 1 && k <= 4) || (k == 0 && isEffectRet)) && prefixArity + k <= maxNativeFunctionArity && isEffectNode info.body then Just k else Nothing
    isUnboxableScalarTy ty = case unwrapType ty of
      Int -> true
      Number -> true
      Boolean -> true
      Char -> true
      _ -> false
    mergeScalarTy a b =
      if isUnboxableScalarTy a && unwrapType a == unwrapType b then unwrapType a else Any
    collectLeafExtraTypes e = case stripCodegenWrappers e of
      NeutralExpr (Branch bs def) ->
        Array.concatMap (\(Pair _ b) -> collectLeafExtraTypes b) (NonEmptyArray.toArray bs) <> collectLeafExtraTypes def
      NeutralExpr (Let _ _ _ inner) -> collectLeafExtraTypes inner
      leaf -> [ map (\(Tuple _ ty) -> ty) (peelCurriedAbsTyped [] leaf).params ]
  in case leafDepth body of
    Nothing -> Nothing
    Just extraCount ->
      let
        totalArity = prefixArity + extraCount
        extraParams = Array.mapWithIndex (\i _ -> "__purust_ew_" <> show i) (Array.replicate extraCount unit)
        extraSet = Set.fromFoldable extraParams
        allSaturated e@(NeutralExpr syn) = case peelCurriedApp e of
          pa | directCallName currentMod pa.head == Just identName ->
            Array.length pa.args == totalArity && Array.all allSaturated pa.args
          _ -> case syn of
            Var _ | directCallName currentMod e == Just identName -> false
            Abs _ _ -> not (mentionsSelf e)
            UncurriedAbs _ _ -> not (mentionsSelf e)
            UncurriedEffectAbs _ _ -> not (mentionsSelf e)
            _ -> Array.all allSaturated (exprChildren e)
        mentionsSelf e = case stripCodegenWrappers e of
          NeutralExpr (Var _) -> directCallName currentMod e == Just identName
          _ -> Array.any mentionsSelf (exprChildren e)
        flattenSelfCalls e@(NeutralExpr syn) = case peelCurriedApp e of
          pa | directCallName currentMod pa.head == Just identName && Array.length pa.args == totalArity ->
            case NonEmptyArray.fromArray (map flattenSelfCalls pa.args) of
              Just nea -> NeutralExpr (App pa.head nea)
              Nothing -> e
          _ -> case syn of
            Typed ty inner -> NeutralExpr (Typed ty (flattenSelfCalls inner))
            Syn.TypeApp inner t -> NeutralExpr (Syn.TypeApp (flattenSelfCalls inner) t)
            App f as -> NeutralExpr (App (flattenSelfCalls f) (map flattenSelfCalls as))
            UncurriedApp f as -> NeutralExpr (UncurriedApp (flattenSelfCalls f) (map flattenSelfCalls as))
            UncurriedEffectApp f as -> NeutralExpr (UncurriedEffectApp (flattenSelfCalls f) (map flattenSelfCalls as))
            Branch bs def -> NeutralExpr (Branch (map (\(Pair c b) -> Pair (flattenSelfCalls c) (flattenSelfCalls b)) bs) (flattenSelfCalls def))
            Let mbId lvl v b -> NeutralExpr (Let mbId lvl (flattenSelfCalls v) (flattenSelfCalls b))
            EffectBind mbId lvl v b -> NeutralExpr (EffectBind mbId lvl (flattenSelfCalls v) (flattenSelfCalls b))
            EffectPure inner -> NeutralExpr (EffectPure (flattenSelfCalls inner))
            EffectDefer inner -> NeutralExpr (EffectDefer (flattenSelfCalls inner))
            CtorSaturated q t tn cn fs -> NeutralExpr (CtorSaturated q t tn cn (map (\(Tuple k v) -> Tuple k (flattenSelfCalls v)) fs))
            Accessor base acc -> NeutralExpr (Accessor (flattenSelfCalls base) acc)
            Update base ps -> NeutralExpr (Update (flattenSelfCalls base) (map (\(Prop k v) -> Prop k (flattenSelfCalls v)) ps))
            PrimOp (Op1 op a) -> NeutralExpr (PrimOp (Op1 op (flattenSelfCalls a)))
            PrimOp (Op2 op a b) -> NeutralExpr (PrimOp (Op2 op (flattenSelfCalls a) (flattenSelfCalls b)))
            PrimEffect pe -> NeutralExpr (PrimEffect (map flattenSelfCalls pe))
            Lit (LitArray xs) -> NeutralExpr (Lit (LitArray (map flattenSelfCalls xs)))
            Lit (LitRecord ps) -> NeutralExpr (Lit (LitRecord (map (\(Prop k v) -> Prop k (flattenSelfCalls v)) ps)))
            _ -> e
        computedExtraTypes0 =
          let allLeafTys = collectLeafExtraTypes body
          in Array.mapWithIndex (\i _ ->
               let tysAtI = Array.mapMaybe (\row -> Array.index row i) allLeafTys
               in case Array.uncons tysAtI of
                 Just { head, tail } ->
                   let merged = Array.foldl mergeScalarTy (if isUnboxableScalarTy head then unwrapType head else Any) tail
                   in merged
                 Nothing -> Any
             ) extraParams
        -- Refine `Any`-typed extra parameters to `Int` when every use of the
        -- parameter (via `Let`-aliases) is consistent with `Int` and at least
        -- one direct `Int` primop demands it (e.g. `StateT Int Effect`).
        inferIntExtraParam ep wb =
          let isIntOp1 op = case op of
                OpIntNegate -> true
                OpIntBitNot -> true
                _ -> false
              isIntOp2 op = case op of
                OpIntNum _ -> true
                OpIntOrd _ -> true
                OpIntBitAnd -> true
                OpIntBitOr -> true
                OpIntBitXor -> true
                OpIntBitShiftLeft -> true
                OpIntBitShiftRight -> true
                OpIntBitZeroFillShiftRight -> true
                _ -> false
              isIntOperand aliases e = case localVarName e of
                Just v -> Set.member v aliases
                Nothing -> false
              scan aliases e@(NeutralExpr syn) = case syn of
                Typed _ inner -> scan aliases inner
                Syn.TypeApp inner _ -> scan aliases inner
                PrimOp (Op1 op a) ->
                  let r = scan aliases a
                  in if isIntOp1 op && isIntOperand aliases a then r { sawInt = true }
                     else if not (isIntOp1 op) && isIntOperand aliases a then r { bad = true }
                     else r
                PrimOp (Op2 op a b) ->
                  let ra = scan aliases a
                      rb = scan aliases b
                      hit = isIntOperand aliases a || isIntOperand aliases b
                      base = { sawInt: ra.sawInt || rb.sawInt, bad: ra.bad || rb.bad }
                  in if isIntOp2 op && hit then base { sawInt = true }
                     else if not (isIntOp2 op) && hit then base { bad = true }
                     else base
                Accessor base _ ->
                  let r = scan aliases base
                  in if isIntOperand aliases base then r { bad = true } else r
                Update base ps ->
                  let rb = scan aliases base
                      rps = Array.foldl (\acc (Prop _ v) -> let rv = scan aliases v in { sawInt: acc.sawInt || rv.sawInt, bad: acc.bad || rv.bad }) rb ps
                  in if isIntOperand aliases base then rps { bad = true } else rps
                App fn args ->
                  let rf = scan aliases fn
                      ras = Array.foldl (\acc a -> let ra = scan aliases a in { sawInt: acc.sawInt || ra.sawInt, bad: acc.bad || ra.bad }) rf (NonEmptyArray.toArray args)
                  in if isIntOperand aliases fn then ras { bad = true } else ras
                Let mbId lvl v b ->
                  let nm = nameOf mbId lvl
                  in case localVarName v of
                    Just src | Set.member src aliases -> scan (Set.insert nm aliases) b
                    _ ->
                      let rv = scan aliases v
                          rb = scan (Set.delete nm aliases) b
                      in { sawInt: rv.sawInt || rb.sawInt, bad: rv.bad || rb.bad }
                EffectBind mbId lvl v b ->
                  let nm = nameOf mbId lvl
                      rv = scan aliases v
                      rb = scan (Set.delete nm aliases) b
                  in { sawInt: rv.sawInt || rb.sawInt, bad: rv.bad || rb.bad }
                Abs ps b ->
                  let sh = Set.fromFoldable (map (\(Tuple m l) -> nameOf m l) (NonEmptyArray.toArray ps))
                  in scan (Set.difference aliases sh) b
                UncurriedAbs ps b ->
                  let sh = Set.fromFoldable (map (\(Tuple m l) -> nameOf m l) ps)
                  in scan (Set.difference aliases sh) b
                UncurriedEffectAbs ps b ->
                  let sh = Set.fromFoldable (map (\(Tuple m l) -> nameOf m l) ps)
                  in scan (Set.difference aliases sh) b
                _ -> Array.foldl (\acc ch -> let rc = scan aliases ch in { sawInt: acc.sawInt || rc.sawInt, bad: acc.bad || rc.bad }) { sawInt: false, bad: false } (exprChildren e)
              res = scan (Set.singleton ep) wb
          in res.sawInt && not res.bad
        pushEffWith tys node = case stripCodegenWrappers node of
          NeutralExpr (Branch bs def) -> do
            bs' <- traverse (\(Pair c b) -> Pair (flattenSelfCalls c) <$> pushEffWith tys b) bs
            def' <- pushEffWith tys def
            pure (NeutralExpr (Branch bs' def'))
          NeutralExpr (Let mbId lvl v inner) ->
            let nm = nameOf mbId lvl
            in if Set.member nm extraSet then Nothing
               else map (NeutralExpr <<< Let mbId lvl (flattenSelfCalls v)) (pushEffWith tys inner)
          leaf ->
            let info = peelCurriedAbs [] leaf
            in if Array.length info.params /= extraCount || Array.any (\p -> Set.member p extraSet) info.params || not (isEffectNode info.body) then Nothing
               else
                 let flatBody = flattenSelfCalls info.body
                     argExprs = Array.zipWith (\ep ty -> NeutralExpr (Typed ty (NeutralExpr (Local (Just (Ident ep)) (Level (-1)))))) extraParams tys
                     boundBody = Array.foldr (\(Tuple p a) acc ->
                       if p == "_" then acc
                       else NeutralExpr (Let (Just (Ident p)) (Level (-1)) a acc)
                     ) flatBody (Array.zip info.params argExprs)
                 in Just boundBody
        computedExtraTypes = case pushEffWith computedExtraTypes0 body of
          Nothing -> computedExtraTypes0
          Just probeBody ->
            Array.zipWith (\ep ty ->
              if unwrapType ty == Any && inferIntExtraParam ep probeBody then Int else ty
            ) extraParams computedExtraTypes0
        pushEff = pushEffWith computedExtraTypes
        allTailSaturated hasSelf e = case stripCodegenWrappers e of
          NeutralExpr (Branch bs def) ->
            let condsOk = Array.all (\(Pair c _) -> not (mentionsSelf c)) (NonEmptyArray.toArray bs)
                arms = Array.snoc (map (\(Pair _ b) -> b) (NonEmptyArray.toArray bs)) def
                armRes = map (allTailSaturated false) arms
            in if not condsOk || Array.any (\r -> not r.ok) armRes then { ok: false, found: false }
               else { ok: true, found: hasSelf || Array.any _.found armRes }
          NeutralExpr (Let _ _ v b) ->
            if mentionsSelf v then { ok: false, found: false } else allTailSaturated hasSelf b
          NeutralExpr (EffectBind _ _ v b) ->
            if mentionsSelf v then { ok: false, found: false } else allTailSaturated hasSelf b
          NeutralExpr (EffectDefer inner) -> allTailSaturated hasSelf inner
          _ -> case peelCurriedApp e of
            pa | directCallName currentMod pa.head == Just identName ->
              { ok: Array.length pa.args == totalArity && Array.all (not <<< mentionsSelf) pa.args, found: true }
            _ -> { ok: not (mentionsSelf e), found: hasSelf }
      in if Array.length argTypes == prefixArity then
           case pushEff body of
             Just workerBody
               | extraCount >= 1 && allSaturated workerBody ->
                   Just { extraCount, extraParams, extraTypes: computedExtraTypes, workerBody }
               | extraCount == 0
               , ts <- allTailSaturated false workerBody
               , ts.ok && ts.found ->
                   Just { extraCount, extraParams, extraTypes: computedExtraTypes, workerBody }
             _ -> Nothing
         else Nothing
