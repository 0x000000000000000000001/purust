-- | Join-point thunk and single-use local lambda inlining on neutral IR.
module Purust.CodeGen.TypeRepr.InlineJoin
  ( inlineLeadingJoins
  , inlineJoinThunk
  , inlineSingleLambdaCall
  , module Purust.CodeGen.TypeRepr.InlineJoinCalls
  ) where

import Prelude
import Control.Monad.ST as ST
import Data.Array as Array
import Data.Array.NonEmpty as NonEmptyArray
import Data.Array.ST as STArray
import Data.Foldable (foldl)
import Data.Maybe (Maybe(..), fromMaybe)
import Data.Newtype (unwrap)
import Data.Set as Set
import Data.Tuple (Tuple(..))
import PureScript.Backend.Optimizer.CoreFn (ExprType(..), Ident(..), Literal(..), Prop(..))
import PureScript.Backend.Optimizer.Semantics (NeutralExpr(..))
import PureScript.Backend.Optimizer.Syntax (BackendEffect(..), BackendOperator(..), BackendSyntax(..), Level, Pair(..))
import PureScript.Backend.Optimizer.Syntax as Syn
import Purust.CodeGen.TypeRepr.AlphaSubst (betaReduceImmediateApps, betaReduceWithCaptureAvoid, inlineableDupJoinBody, inlineableSmallEffLambda, inlineableSmallPureLambda)
import Purust.CodeGen.TypeRepr.ExprUtils (exprMentionsVar, freeVariables, isEffectNode, localVarName, stripCodegenWrappers)
import Purust.CodeGen.TypeRepr.InlineJoinCalls (inlineBranchAppLet, inlineJoinCalls)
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
       let unusedCheck = case stripCodegenWrappers joinVal of
             NeutralExpr (Abs ps jb)
               | [ Tuple pMbId pLvl ] <- NonEmptyArray.toArray ps ->
                   let pName = localIdentOfPure pMbId pLvl
                       maxDup = if inlineableDupJoinBody 64 jb then 4 else 1
                   in if not (usesInRange maxDup cont) then { res: Nothing, failedRange: maxDup }
                      else if (pName /= "_" && exprMentionsVar pName jb) || exprMentionsVar joinName jb then { res: Nothing, failedRange: 0 }
                      else
                        let jbFvs = freeVariables jb
                        in case inlineJoinCalls maxDup joinName jbFvs jb cont of
                          Just { count, expr: rewritten } | count >= 1 && count <= maxDup -> { res: Just rewritten, failedRange: 0 }
                          _ -> { res: Nothing, failedRange: 0 }
             _ -> { res: Nothing, failedRange: 0 }
       in case unusedCheck.res of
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
               -- Small lambdas (<= 140 nodes) compute freeVariables in microseconds, so go
               -- straight into inlineSingleLambdaCall (which already short-circuits on count > maxUses)
               -- instead of scanning a potentially huge continuation twice.
               rangeOk =
                 if maxUses <= unusedCheck.failedRange then false
                 else if isDirectPureLambda || isDirectEffLambda then true
                 else usesInRange maxUses cont
           in if Array.length paramArr >= 1 && Array.length paramArr <= 8 && rangeOk then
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
inlineSingleLambdaCall maxUses allowInsideLoop onlyEffPos isUncurried joinName paramArr paramTys bodyOuterFvs joinBody root = go false false 0 root
  where
  arity = Array.length paramArr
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

  combineList :: forall a. (Int -> a -> Maybe { count :: Int, expr :: a }) -> Int -> Array a -> Maybe { count :: Int, expr :: Array a }
  combineList f startIdx xs = scan 0
    where
    len = Array.length xs
    scan i =
      if i >= len then Just { count: 0, expr: xs }
      else case Array.index xs i of
        Nothing -> Just { count: 0, expr: xs }
        Just x -> case f startIdx x of
          Nothing -> Nothing
          Just r ->
            if r.count == 0 then scan (i + 1)
            else if r.count > maxUses then Nothing
            else collect (i + 1) r.count [ Tuple i r.expr ]
    collect i cnt updates =
      if i >= len then Just { count: cnt, expr: applyUpdates xs updates }
      else case Array.index xs i of
        Nothing -> Just { count: cnt, expr: applyUpdates xs updates }
        Just x -> case f (startIdx + cnt) x of
          Nothing -> Nothing
          Just r ->
            if r.count == 0 then collect (i + 1) cnt updates
            else
              let total = cnt + r.count
              in if total > maxUses then Nothing
                 else collect (i + 1) total (Array.snoc updates (Tuple i r.expr))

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

  go captured inEff siteIdx e@(NeutralExpr (Typed ty inner)) = case go captured inEff siteIdx inner of
    Nothing -> Nothing
    Just r -> if r.count == 0 then Just { count: 0, expr: e } else Just { count: r.count, expr: NeutralExpr (Typed ty r.expr) }
  go captured inEff siteIdx e@(NeutralExpr (Syn.TypeApp inner tys)) = case go captured inEff siteIdx inner of
    Nothing -> Nothing
    Just r -> if r.count == 0 then Just { count: 0, expr: e } else Just { count: r.count, expr: NeutralExpr (Syn.TypeApp r.expr tys) }
  go captured inEff siteIdx e@(NeutralExpr syntax) = case peelAppChain e of
    pa | localVarName pa.head == Just joinName
       , Array.length pa.args == arity
       , not onlyEffPos || inEff
       , not (Array.any (\a -> exprMentionsVar joinName a) pa.args) ->
           if captured then Nothing
           else case betaReduce siteIdx pa.args of
             Nothing -> Nothing
             Just reduced -> Just { count: 1, expr: reduced }
    _ -> case syntax of
      Local mbId lvl ->
        if identNameOf mbId lvl == joinName then Nothing
        else Just { count: 0, expr: e }
      Var _ -> Just { count: 0, expr: e }
      CtorDef _ _ _ _ -> Just { count: 0, expr: e }
      PrimUndefined -> Just { count: 0, expr: e }
      Fail _ -> Just { count: 0, expr: e }
      Lit lit -> case lit of
        LitArray xs -> case combineList (go captured false) siteIdx xs of
          Nothing -> Nothing
          Just r -> if r.count == 0 then Just { count: 0, expr: e } else Just { count: r.count, expr: NeutralExpr (Lit (LitArray r.expr)) }
        LitRecord ps -> case combineList (\si p@(Prop k v) -> case go captured false si v of
            Nothing -> Nothing
            Just rv -> if rv.count == 0 then Just { count: 0, expr: p } else Just { count: rv.count, expr: Prop k rv.expr }
          ) siteIdx ps of
          Nothing -> Nothing
          Just r -> if r.count == 0 then Just { count: 0, expr: e } else Just { count: r.count, expr: NeutralExpr (Lit (LitRecord r.expr)) }
        _ -> Just { count: 0, expr: e }
      App fn args -> case go captured false siteIdx fn of
        Nothing -> Nothing
        Just rf -> case combineList (go captured false) (siteIdx + rf.count) (NonEmptyArray.toArray args) of
          Nothing -> Nothing
          Just ra ->
            let total = rf.count + ra.count
            in if total > maxUses then Nothing
               else if total == 0 then Just { count: 0, expr: e }
               else case NonEmptyArray.fromArray ra.expr of
                 Nothing -> Nothing
                 Just argsNe -> Just { count: total, expr: NeutralExpr (App rf.expr argsNe) }
      UncurriedApp fn args -> case go captured false siteIdx fn of
        Nothing -> Nothing
        Just rf -> case combineList (go captured false) (siteIdx + rf.count) args of
          Nothing -> Nothing
          Just ra ->
            let total = rf.count + ra.count
            in if total > maxUses then Nothing
               else if total == 0 then Just { count: 0, expr: e }
               else Just { count: total, expr: NeutralExpr (UncurriedApp rf.expr ra.expr) }
      UncurriedEffectApp fn args -> case go captured false siteIdx fn of
        Nothing -> Nothing
        Just rf -> case combineList (go captured false) (siteIdx + rf.count) args of
          Nothing -> Nothing
          Just ra ->
            let total = rf.count + ra.count
            in if total > maxUses then Nothing
               else if total == 0 then Just { count: 0, expr: e }
               else Just { count: total, expr: NeutralExpr (UncurriedEffectApp rf.expr ra.expr) }
      Accessor base acc -> case go captured false siteIdx base of
        Nothing -> Nothing
        Just r -> if r.count == 0 then Just { count: 0, expr: e } else Just { count: r.count, expr: NeutralExpr (Accessor r.expr acc) }
      Update base props -> case go captured false siteIdx base of
        Nothing -> Nothing
        Just rb -> case combineList (\si p@(Prop k v) -> case go captured false si v of
            Nothing -> Nothing
            Just rv -> if rv.count == 0 then Just { count: 0, expr: p } else Just { count: rv.count, expr: Prop k rv.expr }
          ) (siteIdx + rb.count) props of
          Nothing -> Nothing
          Just rp ->
            let total = rb.count + rp.count
            in if total > maxUses then Nothing
               else if total == 0 then Just { count: 0, expr: e }
               else Just { count: total, expr: NeutralExpr (Update rb.expr rp.expr) }
      CtorSaturated q ct tn cn fields -> case combineList (\si f@(Tuple k v) -> case go captured false si v of
          Nothing -> Nothing
          Just rv -> if rv.count == 0 then Just { count: 0, expr: f } else Just { count: rv.count, expr: Tuple k rv.expr }
        ) siteIdx fields of
        Nothing -> Nothing
        Just rf -> if rf.count == 0 then Just { count: 0, expr: e } else Just { count: rf.count, expr: NeutralExpr (CtorSaturated q ct tn cn rf.expr) }
      PrimOp op -> case op of
        Op1 op1 a -> case go captured false siteIdx a of
          Nothing -> Nothing
          Just ra -> if ra.count == 0 then Just { count: 0, expr: e } else Just { count: ra.count, expr: NeutralExpr (PrimOp (Op1 op1 ra.expr)) }
        Op2 op2 a b -> case go captured false siteIdx a of
          Nothing -> Nothing
          Just ra -> case go captured false (siteIdx + ra.count) b of
            Nothing -> Nothing
            Just rb ->
              let total = ra.count + rb.count
              in if total > maxUses then Nothing
                 else if total == 0 then Just { count: 0, expr: e }
                 else Just { count: total, expr: NeutralExpr (PrimOp (Op2 op2 ra.expr rb.expr)) }
      PrimEffect eff -> case eff of
        EffectRefNew a -> case go captured false siteIdx a of
          Nothing -> Nothing
          Just r -> if r.count == 0 then Just { count: 0, expr: e } else Just { count: r.count, expr: NeutralExpr (PrimEffect (EffectRefNew r.expr)) }
        EffectRefRead a -> case go captured false siteIdx a of
          Nothing -> Nothing
          Just r -> if r.count == 0 then Just { count: 0, expr: e } else Just { count: r.count, expr: NeutralExpr (PrimEffect (EffectRefRead r.expr)) }
        EffectRefWrite a b -> case go captured false siteIdx a of
          Nothing -> Nothing
          Just ra -> case go captured false (siteIdx + ra.count) b of
            Nothing -> Nothing
            Just rb ->
              let total = ra.count + rb.count
              in if total > maxUses then Nothing
                 else if total == 0 then Just { count: 0, expr: e }
                 else Just { count: total, expr: NeutralExpr (PrimEffect (EffectRefWrite ra.expr rb.expr)) }
      Branch branches def -> case combineList (\si p@(Pair c b) -> case go captured false si c of
          Nothing -> Nothing
          Just rc -> case go captured inEff (si + rc.count) b of
            Nothing -> Nothing
            Just rb ->
              let t = rc.count + rb.count
              in if t > maxUses then Nothing
                 else if t == 0 then Just { count: 0, expr: p }
                 else Just { count: t, expr: Pair rc.expr rb.expr }
        ) siteIdx (NonEmptyArray.toArray branches) of
        Nothing -> Nothing
        Just rbs -> case go captured inEff (siteIdx + rbs.count) def of
          Nothing -> Nothing
          Just rd ->
            let total = rbs.count + rd.count
            in if total > maxUses then Nothing
               else if total == 0 then Just { count: 0, expr: e }
               else case NonEmptyArray.fromArray rbs.expr of
                 Nothing -> Nothing
                 Just bsNe -> Just { count: total, expr: NeutralExpr (Branch bsNe rd.expr) }
      EffectDefer inner -> case go captured true siteIdx inner of
        Nothing -> Nothing
        Just r -> if r.count == 0 then Just { count: 0, expr: e } else Just { count: r.count, expr: NeutralExpr (EffectDefer r.expr) }
      EffectPure inner -> case go captured false siteIdx inner of
        Nothing -> Nothing
        Just r -> if r.count == 0 then Just { count: 0, expr: e } else Just { count: r.count, expr: NeutralExpr (EffectPure r.expr) }
      EffectBind mbId lvl v b -> case go captured true siteIdx v of
        Nothing -> Nothing
        Just rv ->
          let bName = identNameOf mbId lvl
          in if bName == joinName then
               if rv.count == 0 then Just { count: 0, expr: e }
               else Just { count: rv.count, expr: NeutralExpr (EffectBind mbId lvl rv.expr b) }
             else
               let captured' = captured || Set.member bName bodyOuterFvs
               in case go captured' true (siteIdx + rv.count) b of
                 Nothing -> Nothing
                 Just rb ->
                   let total = rv.count + rb.count
                   in if total > maxUses then Nothing
                      else if total == 0 then Just { count: 0, expr: e }
                      else Just { count: total, expr: NeutralExpr (EffectBind mbId lvl rv.expr rb.expr) }
      Let mbId lvl v b -> case go captured false siteIdx v of
        Nothing -> Nothing
        Just rv ->
          let bName = identNameOf mbId lvl
          in if bName == joinName then
               if rv.count == 0 then Just { count: 0, expr: e }
               else Just { count: rv.count, expr: NeutralExpr (Let mbId lvl rv.expr b) }
             else
               let captured' = captured || Set.member bName bodyOuterFvs
               in case go captured' inEff (siteIdx + rv.count) b of
                 Nothing -> Nothing
                 Just rb ->
                   let total = rv.count + rb.count
                   in if total > maxUses then Nothing
                      else if total == 0 then Just { count: 0, expr: e }
                      else Just { count: total, expr: NeutralExpr (Let mbId lvl rv.expr rb.expr) }
      LetRec lvl binds b | allowInsideLoop ->
        let bindsArr = NonEmptyArray.toArray binds
            bindNames = map (\(Tuple (Ident n) _) -> sanitizeIdentPure n) bindsArr
        in if Array.elem joinName bindNames then Just { count: 0, expr: e }
           else
             let captured' = captured || Array.any (\bn -> Set.member bn bodyOuterFvs) bindNames
             in case combineList (\si pair@(Tuple i v) -> case go captured' false si v of
                 Nothing -> Nothing
                 Just rv -> if rv.count == 0 then Just { count: 0, expr: pair } else Just { count: rv.count, expr: Tuple i rv.expr }
               ) siteIdx bindsArr of
               Nothing -> Nothing
               Just rbs -> case go captured' inEff (siteIdx + rbs.count) b of
                 Nothing -> Nothing
                 Just rb ->
                   let total = rbs.count + rb.count
                   in if total > maxUses then Nothing
                      else if total == 0 then Just { count: 0, expr: e }
                      else case NonEmptyArray.fromArray rbs.expr of
                        Nothing -> Nothing
                        Just bsNe -> Just { count: total, expr: NeutralExpr (LetRec lvl bsNe rb.expr) }
      Abs ps b | allowInsideLoop ->
        let pNames = map (\(Tuple m l) -> identNameOf m l) (NonEmptyArray.toArray ps)
        in if Array.elem joinName pNames then Just { count: 0, expr: e }
           else
             let captured' = captured || Array.any (\pn -> Set.member pn bodyOuterFvs) pNames
             in case go captured' (isEffectNode b) siteIdx b of
               Nothing -> Nothing
               Just rb -> if rb.count == 0 then Just { count: 0, expr: e } else Just { count: rb.count, expr: NeutralExpr (Abs ps rb.expr) }
      UncurriedAbs ps b | allowInsideLoop ->
        let pNames = map (\(Tuple m l) -> identNameOf m l) ps
        in if Array.elem joinName pNames then Just { count: 0, expr: e }
           else
             let captured' = captured || Array.any (\pn -> Set.member pn bodyOuterFvs) pNames
             in case go captured' (isEffectNode b) siteIdx b of
               Nothing -> Nothing
               Just rb -> if rb.count == 0 then Just { count: 0, expr: e } else Just { count: rb.count, expr: NeutralExpr (UncurriedAbs ps rb.expr) }
      UncurriedEffectAbs ps b | allowInsideLoop ->
        let pNames = map (\(Tuple m l) -> identNameOf m l) ps
        in if Array.elem joinName pNames then Just { count: 0, expr: e }
           else
             let captured' = captured || Array.any (\pn -> Set.member pn bodyOuterFvs) pNames
             in case go captured' true siteIdx b of
               Nothing -> Nothing
               Just rb -> if rb.count == 0 then Just { count: 0, expr: e } else Just { count: rb.count, expr: NeutralExpr (UncurriedEffectAbs ps rb.expr) }
      -- Never inline a non-pure or lifted-let lambda inside a closure or recursive loop.
      _ -> if exprMentionsVar joinName e then Nothing else Just { count: 0, expr: e }

