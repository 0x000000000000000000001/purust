-- | Join-point thunk and single-use local lambda inlining on neutral IR.
module Purust.CodeGen.TypeRepr.InlineJoin
  ( inlineLeadingJoins
  , inlineJoinThunk
  , inlineSingleLambdaCall
  , inlineJoinCalls
  ) where

import Prelude
import Control.Alternative (guard)
import Data.Array as Array
import Data.Array.NonEmpty as NonEmptyArray
import Data.Foldable (foldl)
import Data.Maybe (Maybe(..), fromMaybe)
import Data.Newtype (unwrap)
import Data.Set as Set
import Data.Tuple (Tuple(..))
import PureScript.Backend.Optimizer.CoreFn (ExprType(..), Ident(..), Literal(..), Prop(..))
import PureScript.Backend.Optimizer.Semantics (NeutralExpr(..))
import PureScript.Backend.Optimizer.Syntax (BackendEffect(..), BackendOperator(..), BackendSyntax(..), Level, Pair(..))
import PureScript.Backend.Optimizer.Syntax as Syn
import Purust.CodeGen.TypeRepr.AlphaSubst (betaReduceImmediateApps, betaReduceWithCaptureAvoid, inlineableDupJoinBody, inlineableSmallEffLambda, inlineableSmallPureLambda, isTrivialPureArg)
import Purust.CodeGen.TypeRepr.ExprUtils (exprMentionsVar, freeVariables, isEffectNode, localVarName, stripCodegenWrappers)
import Purust.CodeGen.TypeRepr.Names (localIdentOfPure, sanitizeIdentPure)
import Purust.CodeGen.TypeRepr.Render (extractAllArgTypes)

inlineLeadingJoins :: NeutralExpr -> NeutralExpr
inlineLeadingJoins = go 8
  where
  go rem e | rem <= 0 = e
  go rem (NeutralExpr (Typed ty inner)) = NeutralExpr (Typed ty (go rem inner))
  go rem (NeutralExpr (Syn.TypeApp inner tys)) = NeutralExpr (Syn.TypeApp (go rem inner) tys)
  go rem (NeutralExpr (Let jmId jmLvl jmVal jmBody)) =
    let jmName = case jmId of
          Just (Ident jn) -> sanitizeIdentPure jn
          Nothing -> "lvl_" <> show (unwrap jmLvl)
    in case inlineJoinThunk jmName jmVal jmBody of
      Just inlined -> go (rem - 1) inlined
      Nothing -> NeutralExpr (Let jmId jmLvl jmVal (go (rem - 1) jmBody))
  go _ e = e

inlineJoinThunk :: String -> NeutralExpr -> NeutralExpr -> Maybe NeutralExpr
inlineJoinThunk joinName joinVal cont =
  let hasLeadingAbs e = case stripCodegenWrappers e of
        NeutralExpr (Abs _ _) -> true
        NeutralExpr (UncurriedAbs _ _) -> true
        NeutralExpr (Let _ _ _ b) -> hasLeadingAbs b
        _ -> false
      peelAbs acc lets e = case stripCodegenWrappers e of
        NeutralExpr (Abs ps inner) -> peelAbs (acc <> NonEmptyArray.toArray ps) lets inner
        NeutralExpr (UncurriedAbs ps inner) | Array.null acc && not (Array.null ps) ->
          let paramSet = Set.fromFoldable (map (\(Tuple pm pl) -> localIdentOfPure pm pl) ps)
              okLets = Array.all (\lt -> not (Set.member lt.name paramSet) && Set.isEmpty (Set.intersection paramSet (freeVariables lt.val))) lets
          in if okLets then { params: ps, body: Array.foldr (\lt a -> NeutralExpr (Let lt.mbId lt.lvl lt.val a)) inner lets, isUncurried: true }
             else { params: [], body: e, isUncurried: false }
        NeutralExpr (Let mId l v b) | hasLeadingAbs b ->
          let lNm = localIdentOfPure mId l
          in if Array.any (\(Tuple pm pl) -> localIdentOfPure pm pl == lNm) acc then { params: acc, body: Array.foldr (\lt a -> NeutralExpr (Let lt.mbId lt.lvl lt.val a)) e lets, isUncurried: false }
             else peelAbs acc (Array.snoc lets { name: lNm, mbId: mId, lvl: l, val: v }) b
        other ->
          let paramSet = Set.fromFoldable (map (\(Tuple pm pl) -> localIdentOfPure pm pl) acc)
              okLets = Array.all (\lt -> not (Set.member lt.name paramSet) && Set.isEmpty (Set.intersection paramSet (freeVariables lt.val))) lets
          in if okLets then { params: acc, body: Array.foldr (\lt a -> NeutralExpr (Let lt.mbId lt.lvl lt.val a)) other lets, isUncurried: false }
             else { params: [], body: e, isUncurried: false }
      -- Fast short-circuiting check: does `joinName` appear at most `limit` times
      -- free in `cont` (and at least once)? Stops immediately once count > limit.
      usesInRange limit root =
        let go rem (NeutralExpr syn)
              | rem < 0 = -1
              | otherwise = case syn of
                  Local mbId lvl -> if localIdentOfPure mbId lvl == joinName then rem - 1 else rem
                  Var _ -> rem
                  CtorDef _ _ _ _ -> rem
                  PrimUndefined -> rem
                  Fail _ -> rem
                  Typed _ inner -> go rem inner
                  Syn.TypeApp inner _ -> go rem inner
                  Accessor base _ -> go rem base
                  EffectPure value -> go rem value
                  EffectDefer inner -> go rem inner
                  PrimOp (Op1 _ a) -> go rem a
                  PrimOp (Op2 _ a b) ->
                    let r1 = go rem a
                    in if r1 < 0 then -1 else go r1 b
                  PrimEffect operation -> foldl (\r ch -> if r < 0 then -1 else go r ch) rem operation
                  App fn args ->
                    let r1 = go rem fn
                    in if r1 < 0 then -1 else goArr r1 (NonEmptyArray.toArray args)
                  UncurriedApp fn args ->
                    let r1 = go rem fn
                    in if r1 < 0 then -1 else goArr r1 args
                  UncurriedEffectApp fn args ->
                    let r1 = go rem fn
                    in if r1 < 0 then -1 else goArr r1 args
                  Let mbId lvl v b ->
                    let r1 = go rem v
                    in if r1 < 0 || localIdentOfPure mbId lvl == joinName then r1 else go r1 b
                  EffectBind mbId lvl v b ->
                    let r1 = go rem v
                    in if r1 < 0 || localIdentOfPure mbId lvl == joinName then r1 else go r1 b
                  Abs ps b ->
                    if Array.any (\(Tuple m l) -> localIdentOfPure m l == joinName) (NonEmptyArray.toArray ps) then rem else go rem b
                  UncurriedAbs ps b ->
                    if Array.any (\(Tuple m l) -> localIdentOfPure m l == joinName) ps then rem else go rem b
                  UncurriedEffectAbs ps b ->
                    if Array.any (\(Tuple m l) -> localIdentOfPure m l == joinName) ps then rem else go rem b
                  LetRec _ bs b ->
                    let bsArr = NonEmptyArray.toArray bs
                    in if Array.any (\(Tuple (Ident n) _) -> sanitizeIdentPure n == joinName) bsArr then rem
                       else
                         let r1 = Array.foldl (\r (Tuple _ v) -> if r < 0 then -1 else go r v) rem bsArr
                         in if r1 < 0 then -1 else go r1 b
                  Branch branches def ->
                    let r1 = Array.foldl (\r (Pair c b) -> if r < 0 then -1 else let r' = go r c in if r' < 0 then -1 else go r' b) rem (NonEmptyArray.toArray branches)
                    in if r1 < 0 then -1 else go r1 def
                  Update base props ->
                    let r1 = go rem base
                    in if r1 < 0 then -1 else Array.foldl (\r (Prop _ v) -> if r < 0 then -1 else go r v) r1 props
                  CtorSaturated _ _ _ _ fields ->
                    Array.foldl (\r (Tuple _ v) -> if r < 0 then -1 else go r v) rem fields
                  Lit (LitArray values) -> goArr rem values
                  Lit (LitRecord props) -> Array.foldl (\r (Prop _ v) -> if r < 0 then -1 else go r v) rem props
                  Lit _ -> rem
            goArr rem arr = Array.foldl (\r ch -> if r < 0 then -1 else go r ch) rem arr
            remLeft = go limit root
        in remLeft >= 0 && remLeft < limit
      { params: paramArr, body: rawJoinBody, isUncurried } = peelAbs [] [] joinVal
  in if Array.null paramArr then Nothing
     else
       let unusedSingle = case stripCodegenWrappers joinVal of
             NeutralExpr (Abs ps jb)
               | [ Tuple pMbId pLvl ] <- NonEmptyArray.toArray ps ->
                   let pName = localIdentOfPure pMbId pLvl
                       maxDup = if inlineableDupJoinBody 64 jb then 4 else 1
                   in if not (usesInRange maxDup cont) then Nothing
                      else
                        let jbFvs = freeVariables jb
                        in if (pName == "_" || not (Set.member pName jbFvs)) && not (Set.member joinName jbFvs) then
                             case inlineJoinCalls maxDup joinName jbFvs jb cont of
                               Just { count, expr: rewritten } | count >= 1 && count <= maxDup -> Just rewritten
                               _ -> Nothing
                           else Nothing
             _ -> Nothing
       in case unusedSingle of
         Just r -> Just r
         Nothing ->
           let isDirectPureLambda = case stripCodegenWrappers joinVal of
                 NeutralExpr (Abs _ _) -> not (isEffectNode rawJoinBody) && inlineableSmallPureLambda 64 rawJoinBody
                 NeutralExpr (UncurriedAbs _ _) -> not (isEffectNode rawJoinBody) && inlineableSmallPureLambda 64 rawJoinBody
                 _ -> false
               isDirectEffLambda = not isDirectPureLambda && isEffectNode rawJoinBody && case stripCodegenWrappers joinVal of
                 NeutralExpr (Abs _ _) -> inlineableSmallEffLambda 140 rawJoinBody
                 NeutralExpr (UncurriedAbs _ _) -> inlineableSmallEffLambda 140 rawJoinBody
                 _ -> false
               joinBody = if isDirectEffLambda then betaReduceImmediateApps 0 rawJoinBody else rawJoinBody
               allowInLoop = isDirectPureLambda || isDirectEffLambda
               maxUses =
                 if isDirectPureLambda then (if Array.length paramArr <= 4 then 6 else 4)
                 else if isDirectEffLambda then 4
                 else 1
           in if Array.length paramArr >= 1 && Array.length paramArr <= 8 && usesInRange maxUses cont then
                let joinFvs = freeVariables joinBody
                    paramNames = map (\(Tuple mbId lvl) -> localIdentOfPure mbId lvl) paramArr
                    paramSet = Set.fromFoldable paramNames
                    bodyOuterFvs = Set.difference joinFvs paramSet
                in if not (Set.member joinName bodyOuterFvs) then
                     let paramTys = case joinVal of
                           NeutralExpr (Typed ty _) -> extractAllArgTypes ty
                           _ -> []
                     in case inlineSingleLambdaCall maxUses allowInLoop isDirectEffLambda isUncurried joinName paramArr paramTys bodyOuterFvs joinBody cont of
                       Just { count, expr: rewritten } | count >= 1 && count <= maxUses -> Just rewritten
                       _ -> Nothing
                   else Nothing
              else Nothing

inlineSingleLambdaCall
  :: Int
  -> Boolean
  -> Boolean
  -> Boolean
  -> String
  -> Array (Tuple (Maybe Ident) Level)
  -> Array ExprType
  -> Set.Set String
  -> NeutralExpr
  -> NeutralExpr
  -> Maybe { count :: Int, expr :: NeutralExpr }
inlineSingleLambdaCall maxUses allowInsideLoop onlyEffPos isUncurried joinName paramArr paramTys bodyOuterFvs joinBody root = go false 0 root
  where
  arity = Array.length paramArr
  identNameOf mbId lvl = case mbId of
    Just (Ident n) -> sanitizeIdentPure n
    Nothing -> "lvl_" <> show (unwrap lvl)

  combineList :: forall a. (Int -> a -> Maybe { count :: Int, expr :: a }) -> Int -> Array a -> Maybe { count :: Int, expr :: Array a }
  combineList f startIdx xs = Array.foldl (\mbAcc x -> do
      acc <- mbAcc
      r <- f (startIdx + acc.count) x
      let total = acc.count + r.count
      guard (total <= maxUses)
      pure { count: total, expr: Array.snoc acc.expr r.expr }
    ) (Just { count: 0, expr: [] }) xs

  betaReduce siteIdx args =
    if onlyEffPos then
      betaReduceWithCaptureAvoid ("ej" <> show siteIdx) paramArr paramTys joinBody args
    else
      let pairs = Array.mapWithIndex (\i (Tuple (Tuple mbId lvl) arg) ->
            { mbId, lvl, name: identNameOf mbId lvl, arg, ty: fromMaybe Any (Array.index paramTys i) }
          ) (Array.zip paramArr args)
          safeOrder = Array.all (\i -> case Array.index pairs i of
            Nothing -> true
            Just p ->
              if p.name == "_" || localVarName p.arg == Just p.name then true
              else not (Array.any (\later -> exprMentionsVar p.name later.arg) (Array.drop (i + 1) pairs))
          ) (Array.range 0 (Array.length pairs - 1))
      in if not safeOrder then Nothing
         else Just (Array.foldr (\p acc ->
           if p.name == "_" || localVarName p.arg == Just p.name then acc
           else
             let typedArg = case p.ty of
                   Any -> p.arg
                   t -> NeutralExpr (Typed t p.arg)
             in NeutralExpr (Let p.mbId p.lvl typedArg acc)
         ) joinBody pairs)

  peelAppChain e = case stripCodegenWrappers e of
    NeutralExpr (UncurriedApp f as) | isUncurried ->
      { head: stripCodegenWrappers f, args: as }
    NeutralExpr (App f as) | not isUncurried ->
      let inner = peelAppChain f
      in { head: inner.head, args: inner.args <> NonEmptyArray.toArray as }
    other -> { head: other, args: [] }

  go inEff siteIdx (NeutralExpr (Typed ty inner)) = map (\r -> { count: r.count, expr: NeutralExpr (Typed ty r.expr) }) (go inEff siteIdx inner)
  go inEff siteIdx (NeutralExpr (Syn.TypeApp inner tys)) = map (\r -> { count: r.count, expr: NeutralExpr (Syn.TypeApp r.expr tys) }) (go inEff siteIdx inner)
  go inEff siteIdx e@(NeutralExpr syntax) = case peelAppChain e of
    pa | localVarName pa.head == Just joinName
       , Array.length pa.args == arity
       , not onlyEffPos || inEff
       , not (Array.any (\a -> exprMentionsVar joinName a) pa.args) -> do
           reduced <- betaReduce siteIdx pa.args
           pure { count: 1, expr: reduced }
    _ -> case syntax of
      Local mbId lvl ->
        if identNameOf mbId lvl == joinName then Nothing
        else Just { count: 0, expr: e }
      Var _ -> Just { count: 0, expr: e }
      CtorDef _ _ _ _ -> Just { count: 0, expr: e }
      PrimUndefined -> Just { count: 0, expr: e }
      Fail _ -> Just { count: 0, expr: e }
      Lit lit -> case lit of
        LitArray xs -> map (\r -> { count: r.count, expr: NeutralExpr (Lit (LitArray r.expr)) }) (combineList (go false) siteIdx xs)
        LitRecord ps -> map (\r -> { count: r.count, expr: NeutralExpr (Lit (LitRecord r.expr)) }) (combineList (\si (Prop k v) -> map (\rv -> { count: rv.count, expr: Prop k rv.expr }) (go false si v)) siteIdx ps)
        _ -> Just { count: 0, expr: e }
      App fn args -> do
        rf <- go false siteIdx fn
        ra <- combineList (go false) (siteIdx + rf.count) (NonEmptyArray.toArray args)
        let total = rf.count + ra.count
        guard (total <= maxUses)
        argsNe <- NonEmptyArray.fromArray ra.expr
        pure { count: total, expr: NeutralExpr (App rf.expr argsNe) }
      UncurriedApp fn args -> do
        rf <- go false siteIdx fn
        ra <- combineList (go false) (siteIdx + rf.count) args
        let total = rf.count + ra.count
        guard (total <= maxUses)
        pure { count: total, expr: NeutralExpr (UncurriedApp rf.expr ra.expr) }
      UncurriedEffectApp fn args -> do
        rf <- go false siteIdx fn
        ra <- combineList (go false) (siteIdx + rf.count) args
        let total = rf.count + ra.count
        guard (total <= maxUses)
        pure { count: total, expr: NeutralExpr (UncurriedEffectApp rf.expr ra.expr) }
      Accessor base acc -> map (\r -> { count: r.count, expr: NeutralExpr (Accessor r.expr acc) }) (go false siteIdx base)
      Update base props -> do
        rb <- go false siteIdx base
        rp <- combineList (\si (Prop k v) -> map (\rv -> { count: rv.count, expr: Prop k rv.expr }) (go false si v)) (siteIdx + rb.count) props
        let total = rb.count + rp.count
        guard (total <= maxUses)
        pure { count: total, expr: NeutralExpr (Update rb.expr rp.expr) }
      CtorSaturated q ct tn cn fields ->
        map (\rf -> { count: rf.count, expr: NeutralExpr (CtorSaturated q ct tn cn rf.expr) })
          (combineList (\si (Tuple k v) -> map (\rv -> { count: rv.count, expr: Tuple k rv.expr }) (go false si v)) siteIdx fields)
      PrimOp op -> case op of
        Op1 op1 a -> map (\ra -> { count: ra.count, expr: NeutralExpr (PrimOp (Op1 op1 ra.expr)) }) (go false siteIdx a)
        Op2 op2 a b -> do
          ra <- go false siteIdx a
          rb <- go false (siteIdx + ra.count) b
          let total = ra.count + rb.count
          guard (total <= maxUses)
          pure { count: total, expr: NeutralExpr (PrimOp (Op2 op2 ra.expr rb.expr)) }
      PrimEffect eff -> case eff of
        EffectRefNew a -> map (\r -> { count: r.count, expr: NeutralExpr (PrimEffect (EffectRefNew r.expr)) }) (go false siteIdx a)
        EffectRefRead a -> map (\r -> { count: r.count, expr: NeutralExpr (PrimEffect (EffectRefRead r.expr)) }) (go false siteIdx a)
        EffectRefWrite a b -> do
          ra <- go false siteIdx a
          rb <- go false (siteIdx + ra.count) b
          let total = ra.count + rb.count
          guard (total <= maxUses)
          pure { count: total, expr: NeutralExpr (PrimEffect (EffectRefWrite ra.expr rb.expr)) }
      Branch branches def -> do
        rbs <- combineList (\si (Pair c b) -> do
          rc <- go false si c
          rb <- go inEff (si + rc.count) b
          let t = rc.count + rb.count
          guard (t <= maxUses)
          pure { count: t, expr: Pair rc.expr rb.expr }
        ) siteIdx (NonEmptyArray.toArray branches)
        rd <- go inEff (siteIdx + rbs.count) def
        let total = rbs.count + rd.count
        guard (total <= maxUses)
        bsNe <- NonEmptyArray.fromArray rbs.expr
        pure { count: total, expr: NeutralExpr (Branch bsNe rd.expr) }
      EffectDefer inner -> map (\r -> { count: r.count, expr: NeutralExpr (EffectDefer r.expr) }) (go true siteIdx inner)
      EffectPure inner -> map (\r -> { count: r.count, expr: NeutralExpr (EffectPure r.expr) }) (go false siteIdx inner)
      EffectBind mbId lvl v b -> do
        rv <- go true siteIdx v
        let bName = identNameOf mbId lvl
        if bName == joinName then pure { count: rv.count, expr: NeutralExpr (EffectBind mbId lvl rv.expr b) }
        else do
          guard (not (Set.member bName bodyOuterFvs && exprMentionsVar joinName b))
          rb <- go true (siteIdx + rv.count) b
          let total = rv.count + rb.count
          guard (total <= maxUses)
          pure { count: total, expr: NeutralExpr (EffectBind mbId lvl rv.expr rb.expr) }
      Let mbId lvl v b -> do
        rv <- go false siteIdx v
        let bName = identNameOf mbId lvl
        if bName == joinName then pure { count: rv.count, expr: NeutralExpr (Let mbId lvl rv.expr b) }
        else do
          guard (not (Set.member bName bodyOuterFvs && exprMentionsVar joinName b))
          rb <- go inEff (siteIdx + rv.count) b
          let total = rv.count + rb.count
          guard (total <= maxUses)
          pure { count: total, expr: NeutralExpr (Let mbId lvl rv.expr rb.expr) }
      LetRec lvl binds b | allowInsideLoop ->
        let bindsArr = NonEmptyArray.toArray binds
            bindNames = map (\(Tuple (Ident n) _) -> sanitizeIdentPure n) bindsArr
        in if Array.elem joinName bindNames then Just { count: 0, expr: e }
           else if Array.any (\bn -> Set.member bn bodyOuterFvs) bindNames && exprMentionsVar joinName e then Nothing
           else do
             rbs <- combineList (\si (Tuple i v) -> map (\rv -> { count: rv.count, expr: Tuple i rv.expr }) (go false si v)) siteIdx bindsArr
             rb <- go inEff (siteIdx + rbs.count) b
             let total = rbs.count + rb.count
             guard (total <= maxUses)
             bsNe <- NonEmptyArray.fromArray rbs.expr
             pure { count: total, expr: NeutralExpr (LetRec lvl bsNe rb.expr) }
      Abs ps b | allowInsideLoop ->
        let pNames = map (\(Tuple m l) -> identNameOf m l) (NonEmptyArray.toArray ps)
        in if Array.elem joinName pNames then Just { count: 0, expr: e }
           else if Array.any (\pn -> Set.member pn bodyOuterFvs) pNames && exprMentionsVar joinName b then Nothing
           else map (\rb -> { count: rb.count, expr: NeutralExpr (Abs ps rb.expr) }) (go (isEffectNode b) siteIdx b)
      UncurriedAbs ps b | allowInsideLoop ->
        let pNames = map (\(Tuple m l) -> identNameOf m l) ps
        in if Array.elem joinName pNames then Just { count: 0, expr: e }
           else if Array.any (\pn -> Set.member pn bodyOuterFvs) pNames && exprMentionsVar joinName b then Nothing
           else map (\rb -> { count: rb.count, expr: NeutralExpr (UncurriedAbs ps rb.expr) }) (go (isEffectNode b) siteIdx b)
      UncurriedEffectAbs ps b | allowInsideLoop ->
        let pNames = map (\(Tuple m l) -> identNameOf m l) ps
        in if Array.elem joinName pNames then Just { count: 0, expr: e }
           else if Array.any (\pn -> Set.member pn bodyOuterFvs) pNames && exprMentionsVar joinName b then Nothing
           else map (\rb -> { count: rb.count, expr: NeutralExpr (UncurriedEffectAbs ps rb.expr) }) (go true siteIdx b)
      -- Never inline a non-pure or lifted-let lambda inside a closure or recursive loop.
      _ -> if exprMentionsVar joinName e then Nothing else Just { count: 0, expr: e }

inlineJoinCalls :: Int -> String -> Set.Set String -> NeutralExpr -> NeutralExpr -> Maybe { count :: Int, expr :: NeutralExpr }
inlineJoinCalls maxDup joinName joinFvs joinBody = go
  where
  identNameOf mbId lvl = case mbId of
    Just (Ident n) -> sanitizeIdentPure n
    Nothing -> "lvl_" <> show (unwrap lvl)

  combineList :: forall a. (a -> Maybe { count :: Int, expr :: a }) -> Array a -> Maybe { count :: Int, expr :: Array a }
  combineList f xs = Array.foldl (\mbAcc x -> do
      acc <- mbAcc
      r <- f x
      let total = acc.count + r.count
      guard (total <= maxDup)
      pure { count: total, expr: Array.snoc acc.expr r.expr }
    ) (Just { count: 0, expr: [] }) xs

  go e@(NeutralExpr syntax) = case syntax of
    App fn args
      | localVarName fn == Just joinName
      , [ arg ] <- NonEmptyArray.toArray args
      , isTrivialPureArg arg ->
          Just { count: 1, expr: joinBody }
    Local mbId lvl ->
      if identNameOf mbId lvl == joinName then Nothing
      else Just { count: 0, expr: e }
    Var _ -> Just { count: 0, expr: e }
    CtorDef _ _ _ _ -> Just { count: 0, expr: e }
    PrimUndefined -> Just { count: 0, expr: e }
    Fail _ -> Just { count: 0, expr: e }
    Lit lit -> case lit of
      LitArray xs -> do
        r <- combineList go xs
        pure { count: r.count, expr: NeutralExpr (Lit (LitArray r.expr)) }
      LitRecord ps -> do
        r <- combineList (\(Prop k v) -> map (\rv -> { count: rv.count, expr: Prop k rv.expr }) (go v)) ps
        pure { count: r.count, expr: NeutralExpr (Lit (LitRecord r.expr)) }
      _ -> Just { count: 0, expr: e }
    App fn args -> do
      rf <- go fn
      ra <- combineList go (NonEmptyArray.toArray args)
      let total = rf.count + ra.count
      guard (total <= maxDup)
      argsNe <- NonEmptyArray.fromArray ra.expr
      pure { count: total, expr: NeutralExpr (App rf.expr argsNe) }
    UncurriedApp fn args -> do
      rf <- go fn
      ra <- combineList go args
      let total = rf.count + ra.count
      guard (total <= maxDup)
      pure { count: total, expr: NeutralExpr (UncurriedApp rf.expr ra.expr) }
    UncurriedEffectApp fn args -> do
      rf <- go fn
      ra <- combineList go args
      let total = rf.count + ra.count
      guard (total <= maxDup)
      pure { count: total, expr: NeutralExpr (UncurriedEffectApp rf.expr ra.expr) }
    Accessor base acc -> do
      rb <- go base
      pure { count: rb.count, expr: NeutralExpr (Accessor rb.expr acc) }
    Update base props -> do
      rb <- go base
      rp <- combineList (\(Prop k v) -> map (\rv -> { count: rv.count, expr: Prop k rv.expr }) (go v)) props
      let total = rb.count + rp.count
      guard (total <= maxDup)
      pure { count: total, expr: NeutralExpr (Update rb.expr rp.expr) }
    CtorSaturated q ct tn cn fields -> do
      rf <- combineList (\(Tuple k v) -> map (\rv -> { count: rv.count, expr: Tuple k rv.expr }) (go v)) fields
      pure { count: rf.count, expr: NeutralExpr (CtorSaturated q ct tn cn rf.expr) }
    PrimOp op -> case op of
      Op1 op1 a -> do
        ra <- go a
        pure { count: ra.count, expr: NeutralExpr (PrimOp (Op1 op1 ra.expr)) }
      Op2 op2 a b -> do
        ra <- go a
        rb <- go b
        let total = ra.count + rb.count
        guard (total <= maxDup)
        pure { count: total, expr: NeutralExpr (PrimOp (Op2 op2 ra.expr rb.expr)) }
    PrimEffect eff -> case eff of
      EffectRefNew a -> map (\r -> { count: r.count, expr: NeutralExpr (PrimEffect (EffectRefNew r.expr)) }) (go a)
      EffectRefRead a -> map (\r -> { count: r.count, expr: NeutralExpr (PrimEffect (EffectRefRead r.expr)) }) (go a)
      EffectRefWrite a b -> do
        ra <- go a
        rb <- go b
        let total = ra.count + rb.count
        guard (total <= maxDup)
        pure { count: total, expr: NeutralExpr (PrimEffect (EffectRefWrite ra.expr rb.expr)) }
    Branch branches def -> do
      rbs <- combineList (\(Pair c b) -> do
        rc <- go c
        rb <- go b
        let t = rc.count + rb.count
        guard (t <= maxDup)
        pure { count: t, expr: Pair rc.expr rb.expr }
      ) (NonEmptyArray.toArray branches)
      rd <- go def
      let total = rbs.count + rd.count
      guard (total <= maxDup)
      bsNe <- NonEmptyArray.fromArray rbs.expr
      pure { count: total, expr: NeutralExpr (Branch bsNe rd.expr) }
    Typed ty inner -> map (\r -> { count: r.count, expr: NeutralExpr (Typed ty r.expr) }) (go inner)
    Syn.TypeApp inner tys -> map (\r -> { count: r.count, expr: NeutralExpr (Syn.TypeApp r.expr tys) }) (go inner)
    EffectDefer inner -> map (\r -> { count: r.count, expr: NeutralExpr (EffectDefer r.expr) }) (go inner)
    EffectPure inner -> map (\r -> { count: r.count, expr: NeutralExpr (EffectPure r.expr) }) (go inner)
    EffectBind mbId lvl v b -> do
      rv <- go v
      let bName = identNameOf mbId lvl
      if bName == joinName then pure { count: rv.count, expr: NeutralExpr (EffectBind mbId lvl rv.expr b) }
      else do
        guard (not (Set.member bName joinFvs && exprMentionsVar joinName b))
        rb <- go b
        let total = rv.count + rb.count
        guard (total <= maxDup)
        pure { count: total, expr: NeutralExpr (EffectBind mbId lvl rv.expr rb.expr) }
    Let mbId lvl v b -> do
      rv <- go v
      let bName = identNameOf mbId lvl
      if bName == joinName then pure { count: rv.count, expr: NeutralExpr (Let mbId lvl rv.expr b) }
      else do
        guard (not (Set.member bName joinFvs && exprMentionsVar joinName b))
        rb <- go b
        let total = rv.count + rb.count
        guard (total <= maxDup)
        pure { count: total, expr: NeutralExpr (Let mbId lvl rv.expr rb.expr) }
    LetRec lvl binds b ->
      let names = map (\(Tuple (Ident n) _) -> sanitizeIdentPure n) (NonEmptyArray.toArray binds)
      in if Array.elem joinName names then Just { count: 0, expr: e }
         else if Array.any (\n -> Set.member n joinFvs) names && exprMentionsVar joinName e then Nothing
         else do
           rbs <- combineList (\(Tuple i v) -> map (\rv -> { count: rv.count, expr: Tuple i rv.expr }) (go v)) (NonEmptyArray.toArray binds)
           rb <- go b
           let total = rbs.count + rb.count
           guard (total <= maxDup)
           bsNe <- NonEmptyArray.fromArray rbs.expr
           pure { count: total, expr: NeutralExpr (LetRec lvl bsNe rb.expr) }
    Abs params b ->
      let names = map (\(Tuple mbId lvl) -> identNameOf mbId lvl) (NonEmptyArray.toArray params)
      in if Array.elem joinName names then Just { count: 0, expr: e }
         else if Array.any (\n -> Set.member n joinFvs) names && exprMentionsVar joinName b then Nothing
         else map (\r -> { count: r.count, expr: NeutralExpr (Abs params r.expr) }) (go b)
    UncurriedAbs params b ->
      let names = map (\(Tuple mbId lvl) -> identNameOf mbId lvl) params
      in if Array.elem joinName names then Just { count: 0, expr: e }
         else if Array.any (\n -> Set.member n joinFvs) names && exprMentionsVar joinName b then Nothing
         else map (\r -> { count: r.count, expr: NeutralExpr (UncurriedAbs params r.expr) }) (go b)
    UncurriedEffectAbs params b ->
      let names = map (\(Tuple mbId lvl) -> identNameOf mbId lvl) params
      in if Array.elem joinName names then Just { count: 0, expr: e }
         else if Array.any (\n -> Set.member n joinFvs) names && exprMentionsVar joinName b then Nothing
         else map (\r -> { count: r.count, expr: NeutralExpr (UncurriedEffectAbs params r.expr) }) (go b)
