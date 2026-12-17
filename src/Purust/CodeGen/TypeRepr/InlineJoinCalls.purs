-- | Multi-call join substitution and branch-application let pushing on neutral IR.
module Purust.CodeGen.TypeRepr.InlineJoinCalls
  ( inlineJoinCalls
  , inlineBranchAppLet
  ) where

import Prelude
import Control.Alternative (guard)
import Control.Monad.ST as ST
import Data.Array as Array
import Data.Array.NonEmpty as NonEmptyArray
import Data.Array.ST as STArray
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe, isJust)
import Data.Set as Set
import Data.Tuple (Tuple(..))
import PureScript.Backend.Optimizer.CoreFn (ExprType(..), Ident(..), Literal(..), Prop(..))
import PureScript.Backend.Optimizer.Semantics (NeutralExpr(..))
import PureScript.Backend.Optimizer.Syntax (BackendEffect(..), BackendOperator(..), BackendSyntax(..), Level(..), Pair(..))
import PureScript.Backend.Optimizer.Syntax as Syn
import Purust.CodeGen.TypeRepr.AlphaSubst (isTrivialPureArg, substLocalVars)
import Purust.CodeGen.TypeRepr.ExprUtils (boundNames, exprMentionsVar, freeVariables, localVarName, stripCodegenWrappers)
import Purust.CodeGen.TypeRepr.Names (localIdentOfPure, sanitizeIdentPure)

inlineJoinCalls :: Int -> String -> Set.Set String -> NeutralExpr -> NeutralExpr -> Maybe { count :: Int, expr :: NeutralExpr }
inlineJoinCalls maxDup joinName joinFvs joinBody root = go false root
  where
  identNameOf mbId lvl = localIdentOfPure mbId lvl

  applyUpdates :: forall a. Array a -> Array (Tuple Int a) -> Array a
  applyUpdates xs updates = case updates of
    [] -> xs
    [ Tuple idx val ] -> fromMaybe xs (Array.updateAt idx val xs)
    _ -> ST.run do
      mut <- STArray.thaw xs
      let len = Array.length updates
          writeLoop i =
            if i >= len then pure unit
            else case Array.index updates i of
              Just (Tuple idx val) -> do
                _ <- STArray.poke idx val mut
                writeLoop (i + 1)
              Nothing -> pure unit
      writeLoop 0
      STArray.unsafeFreeze mut

  combineList :: forall a. (a -> Maybe { count :: Int, expr :: a }) -> Array a -> Maybe { count :: Int, expr :: Array a }
  combineList f xs = scan 0
    where
    len = Array.length xs
    scan i =
      if i >= len then Just { count: 0, expr: xs }
      else case Array.index xs i of
        Nothing -> Just { count: 0, expr: xs }
        Just x -> case f x of
          Nothing -> Nothing
          Just r ->
            if r.count == 0 then scan (i + 1)
            else if r.count > maxDup then Nothing
            else collect (i + 1) r.count [ Tuple i r.expr ]
    collect i cnt updates =
      if i >= len then Just { count: cnt, expr: applyUpdates xs updates }
      else case Array.index xs i of
        Nothing -> Just { count: cnt, expr: applyUpdates xs updates }
        Just x -> case f x of
          Nothing -> Nothing
          Just r ->
            if r.count == 0 then collect (i + 1) cnt updates
            else
              let total = cnt + r.count
              in if total > maxDup then Nothing
                 else collect (i + 1) total (Array.snoc updates (Tuple i r.expr))

  go captured e@(NeutralExpr syntax) = case syntax of
    App fn args
      | localVarName fn == Just joinName
      , [ arg ] <- NonEmptyArray.toArray args
      , isTrivialPureArg arg ->
          if captured then Nothing else Just { count: 1, expr: joinBody }
    Local mbId lvl ->
      if identNameOf mbId lvl == joinName then Nothing
      else Just { count: 0, expr: e }
    Var _ -> Just { count: 0, expr: e }
    CtorDef _ _ _ _ -> Just { count: 0, expr: e }
    PrimUndefined -> Just { count: 0, expr: e }
    Fail _ -> Just { count: 0, expr: e }
    Lit lit -> case lit of
      LitArray xs -> case combineList (go captured) xs of
        Nothing -> Nothing
        Just r -> if r.count == 0 then Just { count: 0, expr: e } else Just { count: r.count, expr: NeutralExpr (Lit (LitArray r.expr)) }
      LitRecord ps -> case combineList (\p@(Prop k v) -> case go captured v of
          Nothing -> Nothing
          Just rv -> if rv.count == 0 then Just { count: 0, expr: p } else Just { count: rv.count, expr: Prop k rv.expr }
        ) ps of
        Nothing -> Nothing
        Just r -> if r.count == 0 then Just { count: 0, expr: e } else Just { count: r.count, expr: NeutralExpr (Lit (LitRecord r.expr)) }
      _ -> Just { count: 0, expr: e }
    App fn args -> case go captured fn of
      Nothing -> Nothing
      Just rf -> case combineList (go captured) (NonEmptyArray.toArray args) of
        Nothing -> Nothing
        Just ra ->
          let total = rf.count + ra.count
          in if total > maxDup then Nothing
             else if total == 0 then Just { count: 0, expr: e }
             else case NonEmptyArray.fromArray ra.expr of
               Nothing -> Nothing
               Just argsNe -> Just { count: total, expr: NeutralExpr (App rf.expr argsNe) }
    UncurriedApp fn args -> case go captured fn of
      Nothing -> Nothing
      Just rf -> case combineList (go captured) args of
        Nothing -> Nothing
        Just ra ->
          let total = rf.count + ra.count
          in if total > maxDup then Nothing
             else if total == 0 then Just { count: 0, expr: e }
             else Just { count: total, expr: NeutralExpr (UncurriedApp rf.expr ra.expr) }
    UncurriedEffectApp fn args -> case go captured fn of
      Nothing -> Nothing
      Just rf -> case combineList (go captured) args of
        Nothing -> Nothing
        Just ra ->
          let total = rf.count + ra.count
          in if total > maxDup then Nothing
             else if total == 0 then Just { count: 0, expr: e }
             else Just { count: total, expr: NeutralExpr (UncurriedEffectApp rf.expr ra.expr) }
    Accessor base acc -> case go captured base of
      Nothing -> Nothing
      Just rb -> if rb.count == 0 then Just { count: 0, expr: e } else Just { count: rb.count, expr: NeutralExpr (Accessor rb.expr acc) }
    Update base props -> case go captured base of
      Nothing -> Nothing
      Just rb -> case combineList (\p@(Prop k v) -> case go captured v of
          Nothing -> Nothing
          Just rv -> if rv.count == 0 then Just { count: 0, expr: p } else Just { count: rv.count, expr: Prop k rv.expr }
        ) props of
        Nothing -> Nothing
        Just rp ->
          let total = rb.count + rp.count
          in if total > maxDup then Nothing
             else if total == 0 then Just { count: 0, expr: e }
             else Just { count: total, expr: NeutralExpr (Update rb.expr rp.expr) }
    CtorSaturated q ct tn cn fields -> case combineList (\f@(Tuple k v) -> case go captured v of
        Nothing -> Nothing
        Just rv -> if rv.count == 0 then Just { count: 0, expr: f } else Just { count: rv.count, expr: Tuple k rv.expr }
      ) fields of
      Nothing -> Nothing
      Just rf -> if rf.count == 0 then Just { count: 0, expr: e } else Just { count: rf.count, expr: NeutralExpr (CtorSaturated q ct tn cn rf.expr) }
    PrimOp op -> case op of
      Op1 op1 a -> case go captured a of
        Nothing -> Nothing
        Just ra -> if ra.count == 0 then Just { count: 0, expr: e } else Just { count: ra.count, expr: NeutralExpr (PrimOp (Op1 op1 ra.expr)) }
      Op2 op2 a b -> case go captured a of
        Nothing -> Nothing
        Just ra -> case go captured b of
          Nothing -> Nothing
          Just rb ->
            let total = ra.count + rb.count
            in if total > maxDup then Nothing
               else if total == 0 then Just { count: 0, expr: e }
               else Just { count: total, expr: NeutralExpr (PrimOp (Op2 op2 ra.expr rb.expr)) }
    PrimEffect eff -> case eff of
      EffectRefNew a -> case go captured a of
        Nothing -> Nothing
        Just r -> if r.count == 0 then Just { count: 0, expr: e } else Just { count: r.count, expr: NeutralExpr (PrimEffect (EffectRefNew r.expr)) }
      EffectRefRead a -> case go captured a of
        Nothing -> Nothing
        Just r -> if r.count == 0 then Just { count: 0, expr: e } else Just { count: r.count, expr: NeutralExpr (PrimEffect (EffectRefRead r.expr)) }
      EffectRefWrite a b -> case go captured a of
        Nothing -> Nothing
        Just ra -> case go captured b of
          Nothing -> Nothing
          Just rb ->
            let total = ra.count + rb.count
            in if total > maxDup then Nothing
               else if total == 0 then Just { count: 0, expr: e }
               else Just { count: total, expr: NeutralExpr (PrimEffect (EffectRefWrite ra.expr rb.expr)) }
    Branch branches def -> case combineList (\p@(Pair c b) -> case go captured c of
        Nothing -> Nothing
        Just rc -> case go captured b of
          Nothing -> Nothing
          Just rb ->
            let t = rc.count + rb.count
            in if t > maxDup then Nothing
               else if t == 0 then Just { count: 0, expr: p }
               else Just { count: t, expr: Pair rc.expr rb.expr }
      ) (NonEmptyArray.toArray branches) of
      Nothing -> Nothing
      Just rbs -> case go captured def of
        Nothing -> Nothing
        Just rd ->
          let total = rbs.count + rd.count
          in if total > maxDup then Nothing
             else if total == 0 then Just { count: 0, expr: e }
             else case NonEmptyArray.fromArray rbs.expr of
               Nothing -> Nothing
               Just bsNe -> Just { count: total, expr: NeutralExpr (Branch bsNe rd.expr) }
    Typed ty inner -> case go captured inner of
      Nothing -> Nothing
      Just r -> if r.count == 0 then Just { count: 0, expr: e } else Just { count: r.count, expr: NeutralExpr (Typed ty r.expr) }
    Syn.TypeApp inner tys -> case go captured inner of
      Nothing -> Nothing
      Just r -> if r.count == 0 then Just { count: 0, expr: e } else Just { count: r.count, expr: NeutralExpr (Syn.TypeApp r.expr tys) }
    EffectDefer inner -> case go captured inner of
      Nothing -> Nothing
      Just r -> if r.count == 0 then Just { count: 0, expr: e } else Just { count: r.count, expr: NeutralExpr (EffectDefer r.expr) }
    EffectPure inner -> case go captured inner of
      Nothing -> Nothing
      Just r -> if r.count == 0 then Just { count: 0, expr: e } else Just { count: r.count, expr: NeutralExpr (EffectPure r.expr) }
    EffectBind mbId lvl v b -> case go captured v of
      Nothing -> Nothing
      Just rv ->
        let bName = identNameOf mbId lvl
        in if bName == joinName then
             if rv.count == 0 then Just { count: 0, expr: e }
             else Just { count: rv.count, expr: NeutralExpr (EffectBind mbId lvl rv.expr b) }
           else
             let captured' = captured || Set.member bName joinFvs
             in case go captured' b of
               Nothing -> Nothing
               Just rb ->
                 let total = rv.count + rb.count
                 in if total > maxDup then Nothing
                    else if total == 0 then Just { count: 0, expr: e }
                    else Just { count: total, expr: NeutralExpr (EffectBind mbId lvl rv.expr rb.expr) }
    Let mbId lvl v b -> case go captured v of
      Nothing -> Nothing
      Just rv ->
        let bName = identNameOf mbId lvl
        in if bName == joinName then
             if rv.count == 0 then Just { count: 0, expr: e }
             else Just { count: rv.count, expr: NeutralExpr (Let mbId lvl rv.expr b) }
           else
             let captured' = captured || Set.member bName joinFvs
             in case go captured' b of
               Nothing -> Nothing
               Just rb ->
                 let total = rv.count + rb.count
                 in if total > maxDup then Nothing
                    else if total == 0 then Just { count: 0, expr: e }
                    else Just { count: total, expr: NeutralExpr (Let mbId lvl rv.expr rb.expr) }
    LetRec lvl binds b ->
      let names = map (\(Tuple (Ident n) _) -> sanitizeIdentPure n) (NonEmptyArray.toArray binds)
      in if Array.elem joinName names then Just { count: 0, expr: e }
         else
           let captured' = captured || Array.any (\n -> Set.member n joinFvs) names
           in case combineList (\pair@(Tuple i v) -> case go captured' v of
               Nothing -> Nothing
               Just rv -> if rv.count == 0 then Just { count: 0, expr: pair } else Just { count: rv.count, expr: Tuple i rv.expr }
             ) (NonEmptyArray.toArray binds) of
             Nothing -> Nothing
             Just rbs -> case go captured' b of
               Nothing -> Nothing
               Just rb ->
                 let total = rbs.count + rb.count
                 in if total > maxDup then Nothing
                    else if total == 0 then Just { count: 0, expr: e }
                    else case NonEmptyArray.fromArray rbs.expr of
                      Nothing -> Nothing
                      Just bsNe -> Just { count: total, expr: NeutralExpr (LetRec lvl bsNe rb.expr) }
    Abs params b ->
      let names = map (\(Tuple mbId lvl) -> identNameOf mbId lvl) (NonEmptyArray.toArray params)
      in if Array.elem joinName names then Just { count: 0, expr: e }
         else
           let captured' = captured || Array.any (\n -> Set.member n joinFvs) names
           in case go captured' b of
             Nothing -> Nothing
             Just r -> if r.count == 0 then Just { count: 0, expr: e } else Just { count: r.count, expr: NeutralExpr (Abs params r.expr) }
    UncurriedAbs params b ->
      let names = map (\(Tuple mbId lvl) -> identNameOf mbId lvl) params
      in if Array.elem joinName names then Just { count: 0, expr: e }
         else
           let captured' = captured || Array.any (\n -> Set.member n joinFvs) names
           in case go captured' b of
             Nothing -> Nothing
             Just r -> if r.count == 0 then Just { count: 0, expr: e } else Just { count: r.count, expr: NeutralExpr (UncurriedAbs params r.expr) }
    UncurriedEffectAbs params b ->
      let names = map (\(Tuple mbId lvl) -> identNameOf mbId lvl) params
      in if Array.elem joinName names then Just { count: 0, expr: e }
         else
           let captured' = captured || Array.any (\n -> Set.member n joinFvs) names
           in case go captured' b of
             Nothing -> Nothing
             Just r -> if r.count == 0 then Just { count: 0, expr: e } else Just { count: r.count, expr: NeutralExpr (UncurriedEffectAbs params r.expr) }

-- | Push an immediate application `let f = (Branch ...) in f args` into each
-- | non-diverging branch arm when at least one arm returns a lambda and all
-- | arguments are pure/non-diverging. Eliminates transient continuation
-- | closures (e.g. `Either`/`Maybe` `bind` chains).
inlineBranchAppLet :: String -> NeutralExpr -> NeutralExpr -> Maybe NeutralExpr
inlineBranchAppLet letName letVal cont =
  let
    isBranchVal = case stripCodegenWrappers letVal of
      NeutralExpr (Branch _ _) -> true
      _ -> false
    mbCall = case stripCodegenWrappers cont of
      NeutralExpr (App fn args)
        | localVarName fn == Just letName -> Just { args: NonEmptyArray.toArray args, isUncurried: false }
      NeutralExpr (UncurriedApp fn args)
        | localVarName fn == Just letName -> Just { args, isUncurried: true }
      _ -> Nothing
    isPureHoistableArg e = case stripCodegenWrappers e of
      NeutralExpr (Abs _ _) -> true
      NeutralExpr (UncurriedAbs _ _) -> true
      NeutralExpr (UncurriedEffectAbs _ _) -> true
      NeutralExpr (Local _ _) -> true
      NeutralExpr (Var _) -> true
      NeutralExpr (CtorDef _ _ _ _) -> true
      NeutralExpr PrimUndefined -> true
      NeutralExpr (Lit (LitInt _)) -> true
      NeutralExpr (Lit (LitNumber _)) -> true
      NeutralExpr (Lit (LitString _)) -> true
      NeutralExpr (Lit (LitChar _)) -> true
      NeutralExpr (Lit (LitBoolean _)) -> true
      _ -> false
    hasAbsLeaf isUncurried e = case stripCodegenWrappers e of
      NeutralExpr (Abs _ _) -> not isUncurried
      NeutralExpr (UncurriedAbs _ _) -> isUncurried
      NeutralExpr (Let _ _ _ b) -> hasAbsLeaf isUncurried b
      NeutralExpr (Branch ps d) ->
        Array.any (\(Pair _ b) -> hasAbsLeaf isUncurried b) (NonEmptyArray.toArray ps)
          || hasAbsLeaf isUncurried d
      _ -> false
    peelFuncRet n ty
      | n <= 0 = Just ty
      | otherwise = case ty of
          ForAll _ inner -> peelFuncRet n inner
          ConstrainedType _ inner -> peelFuncRet n inner
          Func ps ret ->
            let k = Array.length ps
            in if n < k then Just (Func (Array.drop n ps) ret)
               else peelFuncRet (n - k) ret
          _ -> Nothing
    localPairOf e = case stripCodegenWrappers e of
      NeutralExpr (Local mId l) -> Just (Tuple mId l)
      _ -> Nothing
    bindOrSubst pairs body =
      let substMap = Map.fromFoldable (Array.mapMaybe (\(Tuple (Tuple pm pl) arg) ->
            let pNm = localIdentOfPure pm pl
            in if pNm == "_" then Nothing else map (Tuple pNm) (localPairOf arg)
          ) pairs)
          afterSubst = substLocalVars substMap body
      in Array.foldr (\(Tuple (Tuple pm pl) arg) acc ->
           let pNm = localIdentOfPure pm pl
           in if pNm == "_" || Map.member pNm substMap || not (exprMentionsVar pNm acc) then acc
              else NeutralExpr (Let pm pl arg acc)
         ) afterSubst pairs
    pushArgs isUncurried args e
      | Array.null args = e
      | otherwise = case e of
          NeutralExpr (Fail msg) -> NeutralExpr (Fail msg)
          NeutralExpr (Typed ty inner) -> case peelFuncRet (Array.length args) ty of
            Just rt -> NeutralExpr (Typed rt (pushArgs isUncurried args inner))
            Nothing -> pushArgs isUncurried args inner
          NeutralExpr (Syn.TypeApp inner _) -> pushArgs isUncurried args inner
          NeutralExpr (Let mId l v b) -> NeutralExpr (Let mId l v (pushArgs isUncurried args b))
          NeutralExpr (Branch ps d) ->
            NeutralExpr (Branch (map (\(Pair c b) -> Pair c (pushArgs isUncurried args b)) ps) (pushArgs isUncurried args d))
          NeutralExpr (Abs ps body) | not isUncurried ->
            let psArr = NonEmptyArray.toArray ps
                k = min (Array.length psArr) (Array.length args)
                boundPairs = Array.zip (Array.take k psArr) (Array.take k args)
                remParams = Array.drop k psArr
                remArgs = Array.drop k args
                innerAfterRem = case NonEmptyArray.fromArray remParams of
                  Just rp -> NeutralExpr (Abs rp body)
                  Nothing -> pushArgs false remArgs body
            in bindOrSubst boundPairs innerAfterRem
          NeutralExpr (UncurriedAbs ps body) | isUncurried && Array.length ps == Array.length args ->
            bindOrSubst (Array.zip ps args) body
          other ->
            if isUncurried then NeutralExpr (UncurriedApp other args)
            else case NonEmptyArray.fromArray args of
              Just ne -> NeutralExpr (App other ne)
              Nothing -> other
  in do
    guard isBranchVal
    { args, isUncurried } <- mbCall
    guard (not (Array.null args))
    guard (not (Array.any (exprMentionsVar letName) args))
    guard (Array.all isPureHoistableArg args)
    guard (hasAbsLeaf isUncurried letVal)
    let valBound = boundNames letVal
        allAvoid = Set.unions [ valBound, freeVariables letVal, freeVariables cont ]
        prepared = Array.mapWithIndex (\i arg ->
          case localVarName arg of
            Just nm | not (Set.member nm valBound) -> Just { hoist: Nothing, ref: arg }
            _ ->
              let baName = letName <> "__ba" <> show i
              in if Set.member baName allAvoid then Nothing
                 else
                   let baIdent = Just (Ident baName)
                       baLvl = Level (-100 - i)
                       rawRef = NeutralExpr (Local baIdent baLvl)
                       typedRef = case arg of
                         NeutralExpr (Typed t _) -> NeutralExpr (Typed t rawRef)
                         _ -> rawRef
                   in Just { hoist: Just { mbId: baIdent, lvl: baLvl, val: arg }, ref: typedRef }
        ) args
    guard (Array.all isJust prepared)
    let entries = Array.catMaybes prepared
        argRefs = map _.ref entries
        pushed = pushArgs isUncurried argRefs letVal
        withContTy = case cont of
          NeutralExpr (Typed ct _) -> NeutralExpr (Typed ct pushed)
          _ -> pushed
    pure $ Array.foldr (\ent acc -> case ent.hoist of
      Just h -> NeutralExpr (Let h.mbId h.lvl h.val acc)
      Nothing -> acc
    ) withContTy entries
