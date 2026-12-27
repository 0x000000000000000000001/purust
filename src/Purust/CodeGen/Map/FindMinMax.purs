-- | Fused `Map.findMin`/`Map.findMax` guarded alter and pop-min/max codegen helpers.
module Purust.CodeGen.Map.FindMinMax
  ( tryEmitFusedFindMinMaxAlter
  , tryEmitFusedFindMinMaxPop
  ) where

import Prelude
import Control.Alternative (guard)
import Data.Array as Array
import Data.Array.NonEmpty as NonEmptyArray
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe, isNothing)
import Data.Set as Set
import Data.String as String
import Data.Traversable (traverse)
import Data.Tuple (Tuple(..))
import PureScript.Backend.Optimizer.CoreFn (ExprType(..), Ident(..), Literal(..), Prop(..))
import PureScript.Backend.Optimizer.Semantics (NeutralExpr(..))
import PureScript.Backend.Optimizer.Syntax (BackendAccessor(..), BackendSyntax(..), Level(..), Pair(..))
import PureScript.Backend.Optimizer.Syntax as Syn
import Purust.CodeGen.Ir.Analysis (argLoopContext, copyScalarType)
import Purust.CodeGen.Ir.Core (clearBranchTargets, inferTypeExpr)
import Purust.CodeGen.Loop.Analysis (detectUnboxedLetKind)
import Purust.CodeGen.TypeRepr (localIdentOf, boxUnbox, closedRecordStruct, codegenExprTypeWithValueEnums, exprChildren, freeVariables, localVarName, recordFieldIdent, sanitizeIdent, stripCodegenWrappers, unboxedRetRustType)
import Purust.CodeGen.Types (ExprCtx, LoopContext, ReuseContext, UnboxedRetKind(..))
import Purust.MapIntrinsics (KeyOrd(..), MapCall(..))
import Purust.MapIntrinsics as MapIntrinsics
import Purust.Analysis.RecordLayouts (lookupRecordFieldKind, lookupRecordRefFieldKind)

data MapUpdLeaf
  = LeafDelete
  | LeafInsert NeutralExpr

data MapUpdTree
  = UpdLeaf MapUpdLeaf
  | UpdBranch (Array (Tuple NeutralExpr MapUpdTree)) MapUpdTree
  | UpdLet (Maybe Ident) Level NeutralExpr MapUpdTree

isRecFieldAccess :: String -> String -> NeutralExpr -> Boolean
isRecFieldAccess recNm fieldName e = case stripCodegenWrappers e of
  NeutralExpr (Accessor b (GetProp k)) -> k == fieldName && localVarName b == Just recNm
  _ -> false


-- | Verify an expression never accesses `recNm.fieldName` or uses `recNm` as a whole value
-- | (allowing reads of other scalar/ref fields of `recNm` only when `allowOtherFields` is true).
noFieldOrEscape :: Boolean -> String -> String -> NeutralExpr -> Boolean
noFieldOrEscape allowOtherFields recNm fieldName = go
  where
  go e@(NeutralExpr syn) = case syn of
    Typed _ inner -> go inner
    Syn.TypeApp inner _ -> go inner
    Accessor b (GetProp k) | localVarName b == Just recNm -> allowOtherFields && k /= fieldName
    Local mbId lvl -> localIdentOf mbId lvl /= recNm
    Let mbId lvl v b -> go v && (localIdentOf mbId lvl == recNm || go b)
    EffectBind mbId lvl v b -> go v && (localIdentOf mbId lvl == recNm || go b)
    Abs _ _ -> not (Set.member recNm (freeVariables e))
    UncurriedAbs _ _ -> not (Set.member recNm (freeVariables e))
    UncurriedEffectAbs _ _ -> not (Set.member recNm (freeVariables e))
    LetRec _ bs b ->
      let bsArr = NonEmptyArray.toArray bs
      in not (Array.any (\(Tuple _ v) -> Set.member recNm (freeVariables v)) bsArr)
         && (Array.any (\(Tuple (Ident n) _) -> sanitizeIdent n == recNm) bsArr || go b)
    _ -> Array.all go (exprChildren e)

parseIntMapUpdTree
  :: String
  -> Map.Map String KeyOrd
  -> Boolean
  -> Boolean
  -> String
  -> String
  -> String
  -> NeutralExpr
  -> Maybe MapUpdTree
parseIntMapUpdTree currentMod localOrdKinds hasMapAdt hasTupleAdt recNm fieldName kVar = go
  where
  matchLeafCall fn args = case MapIntrinsics.matchMapIntrinsicCall currentMod localOrdKinds hasMapAdt hasTupleAdt fn args of
    Just (MapDelete d)
      | d.keyKind == Just OrdInt
      , localVarName d.key == Just kVar
      , isRecFieldAccess recNm fieldName d.map -> Just LeafDelete
    Just (MapInsert ins)
      | ins.keyKind == Just OrdInt
      , localVarName ins.key == Just kVar
      , isRecFieldAccess recNm fieldName ins.map
      , noFieldOrEscape false recNm fieldName ins.val -> Just (LeafInsert ins.val)
    _ -> Nothing
  go e = case stripCodegenWrappers e of
    NeutralExpr (App fn args) | Just lf <- matchLeafCall fn (NonEmptyArray.toArray args) -> Just (UpdLeaf lf)
    NeutralExpr (UncurriedApp fn args) | Just lf <- matchLeafCall fn args -> Just (UpdLeaf lf)
    NeutralExpr (Branch bs def) -> do
      let bsArr = NonEmptyArray.toArray bs
      guard (Array.all (\(Pair c _) -> noFieldOrEscape false recNm fieldName c) bsArr)
      bs' <- traverse (\(Pair c b) -> Tuple c <$> go b) bsArr
      def' <- go def
      pure (UpdBranch bs' def')
    NeutralExpr (Let mbId lvl v b) -> do
      guard (noFieldOrEscape false recNm fieldName v)
      guard (localIdentOf mbId lvl /= recNm && localIdentOf mbId lvl /= kVar)
      b' <- go b
      pure (UpdLet mbId lvl v b')
    _ -> Nothing

freeVarsUpdTree :: MapUpdTree -> Set.Set String
freeVarsUpdTree = case _ of
  UpdLeaf LeafDelete -> Set.empty
  UpdLeaf (LeafInsert v) -> freeVariables v
  UpdBranch bs def ->
    Array.foldl (\acc (Tuple c b) -> Set.union acc (Set.union (freeVariables c) (freeVarsUpdTree b))) (freeVarsUpdTree def) bs
  UpdLet mbId lvl v b ->
    Set.union (freeVariables v) (Set.delete (localIdentOf mbId lvl) (freeVarsUpdTree b))

-- | Peel a chain of leading `Let` bindings, returning them in order plus the core expression.
peelLeadingLets :: NeutralExpr -> Tuple (Array { mbId :: Maybe Ident, lvl :: Level, name :: String, val :: NeutralExpr }) NeutralExpr
peelLeadingLets = go []
  where
  go acc e = case stripCodegenWrappers e of
    NeutralExpr (Let mbId lvl v b) ->
      go (Array.snoc acc { mbId, lvl, name: localIdentOf mbId lvl, val: v }) b
    _ -> Tuple acc e

-- | Locate a record `Update recNm props` containing `Prop fieldName mapUpd` either directly
-- | or as a single argument of a call expression (such as a TCO self-call).
extractRecFieldUpdate
  :: String
  -> String
  -> NeutralExpr
  -> Maybe { mapUpdExpr :: NeutralExpr, outerCont :: NeutralExpr }
extractRecFieldUpdate recNm fieldName core = case stripCodegenWrappers core of
  NeutralExpr (Update base props)
    | localVarName base == Just recNm
    , Just (Prop _ mapUpdExpr) <- Array.find (\(Prop k _) -> k == fieldName) props ->
        let restProps = Array.filter (\(Prop k _) -> k /= fieldName) props
        in if Array.all (\(Prop _ v) -> noFieldOrEscape true recNm fieldName v) restProps
           then
             let outerCont = if Array.null restProps then base else NeutralExpr (Update base restProps)
             in Just { mapUpdExpr, outerCont }
           else Nothing
  NeutralExpr (App fn argsNe) ->
    let args = NonEmptyArray.toArray argsNe
    in extractFromCallArgs fn args (\newArgs ->
         case NonEmptyArray.fromArray newArgs of
           Just ne -> NeutralExpr (App fn ne)
           Nothing -> core)
  NeutralExpr (UncurriedApp fn args) ->
    extractFromCallArgs fn args (\newArgs -> NeutralExpr (UncurriedApp fn newArgs))
  _ -> Nothing
  where
  extractFromCallArgs fn args rebuild =
    if not (noFieldOrEscape false recNm fieldName fn) then Nothing
    else
      let matches = Array.mapMaybe (\(Tuple idx arg) -> case stripCodegenWrappers arg of
            NeutralExpr (Update base props)
              | localVarName base == Just recNm
              , Just (Prop _ mapUpdExpr) <- Array.find (\(Prop k _) -> k == fieldName) props ->
                  let restProps = Array.filter (\(Prop k _) -> k /= fieldName) props
                  in if Array.all (\(Prop _ v) -> noFieldOrEscape true recNm fieldName v) restProps
                     then
                       let newArg = if Array.null restProps then base else NeutralExpr (Update base restProps)
                       in Just { idx, mapUpdExpr, newArg }
                     else Nothing
            _ -> Nothing) (Array.mapWithIndex Tuple args)
      in case matches of
        [ m ] ->
          let othersOk = Array.all (\(Tuple idx arg) -> idx == m.idx || noFieldOrEscape false recNm fieldName arg) (Array.mapWithIndex Tuple args)
          in if othersOk then
               let newArgs = fromMaybe args (Array.updateAt m.idx m.newArg args)
               in Just { mapUpdExpr: m.mapUpdExpr, outerCont: rebuild newArgs }
             else Nothing
        _ -> Nothing

-- | Rewrite all accesses of an unboxed record/tuple variable `targetVar` in `expr` to
-- | fresh scalar/extracted local variables, failing if `targetVar` escapes as a whole value.
rewriteUnboxedFieldUses
  :: String
  -> Array (Tuple String ExprType)
  -> Int
  -> NeutralExpr
  -> Maybe { expr :: NeutralExpr, extracted :: Array { idx :: Int, fieldName :: String, fieldTy :: ExprType, freshVar :: String } }
rewriteUnboxedFieldUses targetVar recFields startIdx root =
  case collectFields root of
    Nothing -> Nothing
    Just usedIdxSet ->
      let usedIdxs = Array.sort (Array.fromFoldable usedIdxSet)
          extracted = Array.mapWithIndex (\n idx ->
            let Tuple fNm fTy = fromMaybe (Tuple "" Any) (Array.index recFields idx)
            in { idx, fieldName: fNm, fieldTy: fTy, freshVar: "__fmm_ex_" <> show (startIdx + n) }) usedIdxs
          byField = Map.fromFoldable (map (\x -> Tuple x.fieldName x) extracted)
      in Just { expr: subst byField root, extracted }
  where
  collectFields e@(NeutralExpr syn) = case syn of
    Typed _ inner -> collectFields inner
    Syn.TypeApp inner _ -> collectFields inner
    Accessor base (GetProp k) | localVarName base == Just targetVar ->
      map Set.singleton (Array.findIndex (\(Tuple fk _) -> fk == k) recFields)
    Local mbId lvl -> if localIdentOf mbId lvl == targetVar then Nothing else Just Set.empty
    Abs _ _ -> if Set.member targetVar (freeVariables e) then Nothing else Just Set.empty
    UncurriedAbs _ _ -> if Set.member targetVar (freeVariables e) then Nothing else Just Set.empty
    UncurriedEffectAbs _ _ -> if Set.member targetVar (freeVariables e) then Nothing else Just Set.empty
    LetRec _ bs b ->
      let bsArr = NonEmptyArray.toArray bs
      in if Array.any (\(Tuple _ v) -> Set.member targetVar (freeVariables v)) bsArr then Nothing
         else if Array.any (\(Tuple (Ident n) _) -> sanitizeIdent n == targetVar) bsArr then Just Set.empty
         else collectFields b
    Let mbId lvl v b -> do
      uv <- collectFields v
      if localIdentOf mbId lvl == targetVar then Just uv
      else Set.union uv <$> collectFields b
    EffectBind mbId lvl v b -> do
      uv <- collectFields v
      if localIdentOf mbId lvl == targetVar then Just uv
      else Set.union uv <$> collectFields b
    _ -> Array.foldl (\mbAcc ch -> Set.union <$> mbAcc <*> collectFields ch) (Just Set.empty) (exprChildren e)

  subst byField e@(NeutralExpr syn) = case syn of
    Typed t inner -> NeutralExpr (Typed t (subst byField inner))
    Syn.TypeApp inner t -> NeutralExpr (Syn.TypeApp (subst byField inner) t)
    Accessor base (GetProp k)
      | localVarName base == Just targetVar
      , Just ex <- Map.lookup k byField ->
          NeutralExpr (Typed ex.fieldTy (NeutralExpr (Local (Just (Ident ex.freshVar)) (Level (-940 - ex.idx)))))
    Let mbId lvl v b ->
      let v' = subst byField v
      in if localIdentOf mbId lvl == targetVar then NeutralExpr (Let mbId lvl v' b)
         else NeutralExpr (Let mbId lvl v' (subst byField b))
    EffectBind mbId lvl v b ->
      let v' = subst byField v
      in if localIdentOf mbId lvl == targetVar then NeutralExpr (EffectBind mbId lvl v' b)
         else NeutralExpr (EffectBind mbId lvl v' (subst byField b))
    App fn args -> NeutralExpr (App (subst byField fn) (map (subst byField) args))
    UncurriedApp fn args -> NeutralExpr (UncurriedApp (subst byField fn) (map (subst byField) args))
    Update base props -> NeutralExpr (Update (subst byField base) (map (\(Prop k v) -> Prop k (subst byField v)) props))
    Branch bs def -> NeutralExpr (Branch (map (\(Pair c b) -> Pair (subst byField c) (subst byField b)) bs) (subst byField def))
    PrimOp (Syn.Op1 op1 a) -> NeutralExpr (PrimOp (Syn.Op1 op1 (subst byField a)))
    PrimOp (Syn.Op2 op2 a b) -> NeutralExpr (PrimOp (Syn.Op2 op2 (subst byField a) (subst byField b)))
    CtorSaturated q t p c fs -> NeutralExpr (CtorSaturated q t p c (map (\(Tuple n v) -> Tuple n (subst byField v)) fs))
    Lit (LitRecord ps) -> NeutralExpr (Lit (LitRecord (map (\(Prop k v) -> Prop k (subst byField v)) ps)))
    Lit (LitArray xs) -> NeutralExpr (Lit (LitArray (map (subst byField) xs)))
    _ -> e

-- | Try to emit a fused `__purust_map_alter_min_int` / `__purust_map_alter_max_int`
-- | when `Map.findMin`/`Map.findMax` on a dead closed-record Int map is guarded and
-- | updates/deletes that min/max key in place.
tryEmitFusedFindMinMaxAlter
  :: ExprCtx
  -> ReuseContext
  -> Map.Map String ExprType
  -> Maybe LoopContext
  -> { isMax :: Boolean
     , mp :: NeutralExpr
     , kVar :: String
     , vVar :: String
     , gCond :: NeutralExpr
     , thenArm :: NeutralExpr
     , elseArm :: NeutralExpr
     , nothingArm :: NeutralExpr
     , elseUsesKey :: Boolean
     , kIsInt :: Boolean
     , vIsInt :: Boolean
     , mapPrefix :: String
     , genArmWith :: ReuseContext -> Map.Map String ExprType -> NeutralExpr -> String
     }
  -> Maybe String
tryEmitFusedFindMinMaxAlter ctx justReuse justBound newMbLoop spec = do
  guard (spec.kIsInt && not spec.vIsInt && not ctx.inEffectBlock)
  guard (isNothing ctx.reuseContext.altFailJoin)
  Tuple recNm fieldName <- case stripCodegenWrappers spec.mp of
    NeutralExpr (Accessor recBase (GetProp fk)) -> map (\rn -> Tuple rn fk) (localVarName recBase)
    _ -> Nothing
  guard (not (Set.member recNm ctx.alive))
  guard (not (Set.member recNm ctx.reuseContext.borrowedRefValVars))
  guard (not (Map.member recNm ctx.reuseContext.directRecPtrVars))
  recTy <- Map.lookup recNm ctx.bound
  guard (codegenExprTypeWithValueEnums ctx.valueEnums ctx.currentMod false recTy == "crate::UnknownType")
  rec <- closedRecordStruct ctx.reuseContext.typedRecordLayouts ctx.renames ctx.reuseContext.knownRecordShapes recTy
  guard (Set.member fieldName rec.fieldSet)
  guard (isNothing (lookupRecordFieldKind ctx.reuseContext.typedRecordLayouts rec.structName fieldName))
  guard (isNothing (lookupRecordRefFieldKind ctx.reuseContext.typedRecordLayouts rec.structName fieldName))
  let Tuple lets core = peelLeadingLets spec.thenArm
  guard (Array.all (\lt -> noFieldOrEscape false recNm fieldName lt.val && lt.name /= recNm && lt.name /= spec.kVar && lt.name /= spec.vVar) lets)
  upd <- extractRecFieldUpdate recNm fieldName core
  let hasMapAdt = Map.member "Data_Map_Internal_Node" ctx.aritiesMap
      hasTupleAdt = Map.member "Data_Tuple_Tuple" ctx.aritiesMap
  updTree <- parseIntMapUpdTree ctx.currentMod ctx.reuseContext.localOrdKinds hasMapAdt hasTupleAdt recNm fieldName spec.kVar upd.mapUpdExpr
  let outerFvs0 = freeVariables upd.outerCont
  guard (not (Set.member spec.vVar outerFvs0))
  -- Build alter-body context and classify leading Let bindings.
  let alterBaseReuse = clearBranchTargets justReuse
      stepLet acc lt = do
        let valTy = inferTypeExpr ctx.currentMod ctx.aritiesMap ctx.globalClassFields acc.b lt.val
            mbUk = detectUnboxedLetKind ctx.valueEnums ctx.currentMod acc.r ctx.aritiesMap ctx.globalClassFields acc.b lt.val
            nextB = Map.insert lt.name valTy acc.b
            nextR = case mbUk of
              Just uk -> acc.r { unboxedVars = Map.insert lt.name uk acc.r.unboxedVars }
              Nothing -> acc.r
        pure { b: nextB, r: nextR, items: Array.snoc acc.items { lt, valTy, mbUk } }
  letPlan <- Array.foldl (\m lt -> m >>= \acc -> stepLet acc lt) (Just { b: justBound, r: alterBaseReuse, items: [] }) lets
  -- Determine which values computed inside `alter` must be returned to `outerCont`.
  let initExtras = if Set.member spec.kVar outerFvs0
        then [ { bindName: spec.kVar, bindTy: Int, extractCode: spec.kVar } ]
        else []
      collectTransfers acc item =
        if not (Set.member item.lt.name (freeVariables acc.curOuter)) then Just acc
        else case item.mbUk of
          Just (UnboxedRecord fs) -> do
            rw <- rewriteUnboxedFieldUses item.lt.name fs acc.nextExIdx acc.curOuter
            let newEx = map (\ex -> { bindName: ex.freshVar, bindTy: ex.fieldTy, extractCode: item.lt.name <> "." <> show ex.idx }) rw.extracted
                needsKeepAlive = Array.any (\ex -> not (copyScalarType ctx.valueEnums ctx.currentMod ex.fieldTy)) rw.extracted
                nextKeep = if needsKeepAlive then Set.insert item.lt.name acc.keepAliveForMapUpd else acc.keepAliveForMapUpd
            pure { curOuter: rw.expr, extras: acc.extras <> newEx, nextExIdx: acc.nextExIdx + Array.length rw.extracted, keepAliveForMapUpd: nextKeep }
          _ -> do
            let isCopy = copyScalarType ctx.valueEnums ctx.currentMod item.valTy
                inMapUpd = Set.member item.lt.name (freeVarsUpdTree updTree)
            guard (isCopy || not inMapUpd)
            guard (isNothing item.mbUk)
            let ex = { bindName: item.lt.name, bindTy: item.valTy, extractCode: item.lt.name }
                nextKeep = if isCopy then acc.keepAliveForMapUpd else Set.insert item.lt.name acc.keepAliveForMapUpd
            pure { curOuter: acc.curOuter, extras: Array.snoc acc.extras ex, nextExIdx: acc.nextExIdx, keepAliveForMapUpd: nextKeep }
  transfers <- Array.foldl (\m it -> m >>= \acc -> collectTransfers acc it)
    (Just { curOuter: upd.outerCont, extras: initExtras, nextExIdx: 0, keepAliveForMapUpd: Set.empty }) letPlan.items
  let gAlive = Set.unions [ ctx.alive, freeVariables spec.thenArm, freeVariables spec.elseArm, Set.singleton spec.kVar ]
      gRaw = ctx.emitExpr ctx.renames ctx.valueEnums ctx.currentMod ctx.allZeroArity alterBaseReuse (argLoopContext newMbLoop) ctx.aritiesMap ctx.globalClassFields justBound gAlive false spec.gCond
      gCode = boxUnbox ctx.renames ctx.valueEnums ctx.globalClassFields ctx.currentMod Boolean (inferTypeExpr ctx.currentMod ctx.aritiesMap ctx.globalClassFields justBound spec.gCond) gRaw
      alterBoundNames = Set.fromFoldable ([ spec.kVar, spec.vVar ] <> map _.lt.name letPlan.items)
      outerAfterAlterAlive = Set.difference (Set.unions [ ctx.alive, freeVariables spec.elseArm, freeVariables spec.nothingArm, freeVariables transfers.curOuter ]) alterBoundNames
      -- Emit leading lets inside alter closure.
      emitAlterLets idx curB curR = case Array.index letPlan.items idx of
        Nothing -> Tuple "" (Tuple curB curR)
        Just it ->
          let restLetFvs = Array.foldl (\s x -> Set.union s (freeVariables x.lt.val)) Set.empty (Array.drop (idx + 1) letPlan.items)
              laterFvs = Set.unions [ outerAfterAlterAlive, restLetFvs, freeVarsUpdTree updTree, transfers.keepAliveForMapUpd ]
              nextB = Map.insert it.lt.name it.valTy curB
              decl = case it.mbUk of
                Just uk ->
                  let code = ctx.emitExpr ctx.renames ctx.valueEnums ctx.currentMod ctx.allZeroArity (curR { targetUnboxedRet = Just uk }) (argLoopContext newMbLoop) ctx.aritiesMap ctx.globalClassFields curB laterFvs false it.lt.val
                  in "let mut " <> it.lt.name <> ": " <> unboxedRetRustType ctx.valueEnums ctx.currentMod uk <> " = " <> code <> "; "
                Nothing ->
                  let code = ctx.emitExpr ctx.renames ctx.valueEnums ctx.currentMod ctx.allZeroArity curR (argLoopContext newMbLoop) ctx.aritiesMap ctx.globalClassFields curB laterFvs false it.lt.val
                  in "let mut " <> it.lt.name <> " = " <> code <> "; "
              nextR = case it.mbUk of
                Just uk -> curR { unboxedVars = Map.insert it.lt.name uk curR.unboxedVars }
                Nothing -> curR
              Tuple more finalState = emitAlterLets (idx + 1) nextB nextR
          in Tuple (decl <> more) finalState
      Tuple letsCode (Tuple updB updR) = emitAlterLets 0 justBound alterBaseReuse
      updAliveBase = Set.union outerAfterAlterAlive transfers.keepAliveForMapUpd
      emitUpdTree curB curR tree = case tree of
        UpdLeaf LeafDelete -> "std::option::Option::None"
        UpdLeaf (LeafInsert vExpr) ->
          let vRaw = ctx.emitExpr ctx.renames ctx.valueEnums ctx.currentMod ctx.allZeroArity curR (argLoopContext newMbLoop) ctx.aritiesMap ctx.globalClassFields curB updAliveBase false vExpr
              vTy = inferTypeExpr ctx.currentMod ctx.aritiesMap ctx.globalClassFields curB vExpr
          in "std::option::Option::Some(" <> boxUnbox ctx.renames ctx.valueEnums ctx.globalClassFields ctx.currentMod Any vTy vRaw <> ")"
        UpdBranch bs def ->
          let armsCode = Array.mapWithIndex (\bi (Tuple c b) ->
                let cAlive = Set.unions [ updAliveBase, freeVarsUpdTree b, freeVarsUpdTree def ]
                    cRaw = ctx.emitExpr ctx.renames ctx.valueEnums ctx.currentMod ctx.allZeroArity curR (argLoopContext newMbLoop) ctx.aritiesMap ctx.globalClassFields curB cAlive false c
                    cCode = boxUnbox ctx.renames ctx.valueEnums ctx.globalClassFields ctx.currentMod Boolean (inferTypeExpr ctx.currentMod ctx.aritiesMap ctx.globalClassFields curB c) cRaw
                    bCode = emitUpdTree curB curR b
                    kw = if bi == 0 then "if " else " else if "
                in kw <> cCode <> " { " <> bCode <> " }") bs
              defCode = emitUpdTree curB curR def
          in String.joinWith "" armsCode <> " else { " <> defCode <> " }"
        UpdLet mbId lvl v b ->
          let ln = localIdentOf mbId lvl
              vAlive = Set.union updAliveBase (freeVarsUpdTree b)
              vRaw = ctx.emitExpr ctx.renames ctx.valueEnums ctx.currentMod ctx.allZeroArity curR (argLoopContext newMbLoop) ctx.aritiesMap ctx.globalClassFields curB vAlive false v
              vTy = inferTypeExpr ctx.currentMod ctx.aritiesMap ctx.globalClassFields curB v
              bCode = emitUpdTree (Map.insert ln vTy curB) curR b
          in "{ let mut " <> ln <> " = " <> vRaw <> "; " <> bCode <> " }"
      nvCode = emitUpdTree updB updR updTree
      extraTupleExpr = case transfers.extras of
        [] -> "()"
        xs -> "(" <> String.joinWith ", " (map _.extractCode xs) <> ",)"
      extraTuplePat = case transfers.extras of
        [] -> "()"
        xs -> "(" <> String.joinWith ", " (map (\x -> "mut " <> x.bindName) xs) <> ",)"
      outerBound = Array.foldl (\b x -> Map.insert x.bindName x.bindTy b) ctx.bound transfers.extras
      outerCode = spec.genArmWith ctx.reuseContext outerBound transfers.curOuter
      elseCode = spec.genArmWith justReuse justBound spec.elseArm
      nothingCode = spec.genArmWith ctx.reuseContext ctx.bound spec.nothingArm
      errPat = if spec.elseUsesKey then "mut " <> spec.kVar else "_"
      alterFn = if spec.isMax then "__purust_map_alter_max_int" else "__purust_map_alter_min_int"
      rField = recordFieldIdent ctx.renames fieldName
      missArms =
        if not spec.elseUsesKey && elseCode == nothingCode then
          "        std::option::Option::Some(std::result::Result::Err(_)) | std::option::Option::None => { " <> nothingCode <> " }\n"
        else
          "        std::option::Option::Some(std::result::Result::Err(" <> errPat <> ")) => { " <> elseCode <> " }\n" <>
          "        std::option::Option::None => { " <> nothingCode <> " }\n"
      urecMapFieldMb = do
        rs <- Map.lookup recNm ctx.reuseContext.unboxedRecStateVars
        mf <- Array.find (\f -> f.prop == fieldName) rs.fields
        guard (codegenExprTypeWithValueEnums ctx.valueEnums ctx.currentMod true mf.ty == "std::rc::Rc<" <> spec.mapPrefix <> "Map>")
        pure mf.varName
  pure $ case urecMapFieldMb of
    Just mfVar ->
      "{\n" <>
      "    let __fmm_guard = |mut " <> spec.kVar <> ": i64| " <> gCode <> ";\n" <>
      "    let __fmm_alter = |mut " <> spec.kVar <> ": i64, mut " <> spec.vVar <> ": crate::UnknownType| { " <> letsCode <> "let __fmm_nv: std::option::Option<crate::UnknownType> = " <> nvCode <> "; (__fmm_nv, " <> extraTupleExpr <> ") };\n" <>
      "    let (__fmm_new_m, __fmm_res) = " <> spec.mapPrefix <> alterFn <> "(__fmm_guard, __fmm_alter, " <> mfVar <> ");\n" <>
      "    " <> mfVar <> " = __fmm_new_m;\n" <>
      "    match __fmm_res {\n" <>
      "        std::option::Option::Some(std::result::Result::Ok(" <> extraTuplePat <> ")) => { " <> outerCode <> " }\n" <>
      missArms <>
      "    }\n" <>
      "}"
    Nothing ->
      "{\n" <>
      "    let mut __fmm_base = " <> recNm <> ";\n" <>
      "    let __fmm_guard = |mut " <> spec.kVar <> ": i64| " <> gCode <> ";\n" <>
      "    let __fmm_alter = |mut " <> spec.kVar <> ": i64, mut " <> spec.vVar <> ": crate::UnknownType| { " <> letsCode <> "let __fmm_nv: std::option::Option<crate::UnknownType> = " <> nvCode <> "; (__fmm_nv, " <> extraTupleExpr <> ") };\n" <>
      "    let __fmm_res = if let std::option::Option::Some(__rm) = purust_core::" <> rec.structName <> "::make_mut_in_value(&mut __fmm_base) {\n" <>
      "        let __fmm_m = __rm." <> rField <> ".take().unwrap();\n" <>
      "        let (__fmm_new_m, __fmm_r) = " <> spec.mapPrefix <> alterFn <> "(__fmm_guard, __fmm_alter, (__fmm_m).into_class_shared::<" <> spec.mapPrefix <> "Map>());\n" <>
      "        std::mem::forget(std::mem::replace(&mut __rm." <> rField <> ", std::option::Option::Some(purust_core::Value::box_shared(__fmm_new_m))));\n" <>
      "        __fmm_r\n" <>
      "    } else {\n" <>
      "        let __fmm_m = __fmm_base.__purust_dyn_get_slow(" <> show fieldName <> ");\n" <>
      "        __fmm_base.__purust_dyn_set_slow(" <> show fieldName <> ", purust_core::Value::Unit);\n" <>
      "        let (__fmm_new_m, __fmm_r) = " <> spec.mapPrefix <> alterFn <> "(__fmm_guard, __fmm_alter, (__fmm_m).into_class_shared::<" <> spec.mapPrefix <> "Map>());\n" <>
      "        __fmm_base.__purust_dyn_set_slow(" <> show fieldName <> ", purust_core::Value::box_shared(__fmm_new_m));\n" <>
      "        __fmm_r\n" <>
      "    };\n" <>
      "    " <> recNm <> " = __fmm_base;\n" <>
      "    match __fmm_res {\n" <>
      "        std::option::Option::Some(std::result::Result::Ok(" <> extraTuplePat <> ")) => { " <> outerCode <> " }\n" <>
      missArms <>
      "    }\n" <>
      "}"

-- | Try to emit a fused `__purust_map_pop_min_*` / `__purust_map_pop_max_*` when
-- | `Map.findMin`/`Map.findMax` on a dead closed-record Int or (Int, Int) map is
-- | immediately followed in `justArm` by deleting that exact key from the same field.
tryEmitFusedFindMinMaxPop
  :: ExprCtx
  -> ReuseContext
  -> Map.Map String ExprType
  -> { isMax :: Boolean
     , mp :: NeutralExpr
     , kVar :: String
     , vVar :: String
     , justArm :: NeutralExpr
     , nothingArm :: NeutralExpr
     , kIsInt :: Boolean
     , kIsPairInt :: Boolean
     , vIsInt :: Boolean
     , mapPrefix :: String
     , genArmWith :: ReuseContext -> Map.Map String ExprType -> NeutralExpr -> String
     }
  -> Maybe String
tryEmitFusedFindMinMaxPop ctx justReuse justBound spec = do
  guard ((spec.kIsInt || spec.kIsPairInt) && not ctx.inEffectBlock)
  guard (isNothing ctx.reuseContext.altFailJoin)
  Tuple recNm fieldName <- case stripCodegenWrappers spec.mp of
    NeutralExpr (Accessor recBase (GetProp fk)) -> map (\rn -> Tuple rn fk) (localVarName recBase)
    _ -> Nothing
  guard (not (Set.member recNm ctx.alive))
  guard (not (Set.member recNm ctx.reuseContext.borrowedRefValVars))
  guard (not (Map.member recNm ctx.reuseContext.directRecPtrVars))
  recTy <- Map.lookup recNm ctx.bound
  guard (codegenExprTypeWithValueEnums ctx.valueEnums ctx.currentMod false recTy == "crate::UnknownType")
  rec <- closedRecordStruct ctx.reuseContext.typedRecordLayouts ctx.renames ctx.reuseContext.knownRecordShapes recTy
  guard (Set.member fieldName rec.fieldSet)
  guard (isNothing (lookupRecordFieldKind ctx.reuseContext.typedRecordLayouts rec.structName fieldName))
  guard (isNothing (lookupRecordRefFieldKind ctx.reuseContext.typedRecordLayouts rec.structName fieldName))
  let targetKeyOrd = if spec.kIsInt then OrdInt else OrdTuple OrdInt OrdInt
      hasMapAdt = Map.member "Data_Map_Internal_Node" ctx.aritiesMap
      hasTupleAdt = Map.member "Data_Tuple_Tuple" ctx.aritiesMap
      isTargetDelete fn args = case MapIntrinsics.matchMapIntrinsicCall ctx.currentMod ctx.reuseContext.localOrdKinds hasMapAdt hasTupleAdt fn args of
        Just (MapDelete d)
          | d.keyKind == Just targetKeyOrd
          , localVarName d.key == Just spec.kVar
          , isRecFieldAccess recNm fieldName d.map -> Just d.map
        _ -> Nothing
      -- Rewrite the single `Map.delete kVar (rec.field)` inside `justArm` to `rec.field`,
      -- failing if `rec.field` is referenced anywhere else or `Map.delete` occurs != 1 time.
      rewriteSingleDel e@(NeutralExpr syn) = case stripCodegenWrappers e of
        NeutralExpr (App fn args) | Just mExpr <- isTargetDelete fn (NonEmptyArray.toArray args) ->
          Just { count: 1, expr: mExpr }
        NeutralExpr (UncurriedApp fn args) | Just mExpr <- isTargetDelete fn args ->
          Just { count: 1, expr: mExpr }
        _ -> case syn of
          Typed t inner -> map (\r -> r { expr = NeutralExpr (Typed t r.expr) }) (rewriteSingleDel inner)
          Syn.TypeApp inner t -> map (\r -> r { expr = NeutralExpr (Syn.TypeApp r.expr t) }) (rewriteSingleDel inner)
          Accessor base (GetProp k) | localVarName base == Just recNm ->
            if k == fieldName then Nothing else Just { count: 0, expr: e }
          Local mbId lvl ->
            if localIdentOf mbId lvl == recNm then Nothing else Just { count: 0, expr: e }
          Update base props | localVarName base == Just recNm -> do
            guard (Array.any (\(Prop k _) -> k == fieldName) props)
            rProps <- traverse (\(Prop k v) -> map (\r -> { count: r.count, prop: Prop k r.expr }) (rewriteSingleDel v)) props
            let total = Array.foldl (\a r -> a + r.count) 0 rProps
            pure { count: total, expr: NeutralExpr (Update base (map _.prop rProps)) }
          App fn args -> do
            rf <- rewriteSingleDel fn
            ras <- traverse rewriteSingleDel args
            let total = rf.count + Array.foldl (\a r -> a + r.count) 0 (NonEmptyArray.toArray ras)
            pure { count: total, expr: NeutralExpr (App rf.expr (map _.expr ras)) }
          UncurriedApp fn args -> do
            rf <- rewriteSingleDel fn
            ras <- traverse rewriteSingleDel args
            let total = rf.count + Array.foldl (\a r -> a + r.count) 0 ras
            pure { count: total, expr: NeutralExpr (UncurriedApp rf.expr (map _.expr ras)) }
          Let mbId lvl v b -> do
            rv <- rewriteSingleDel v
            if localIdentOf mbId lvl == recNm then Just { count: rv.count, expr: NeutralExpr (Let mbId lvl rv.expr b) }
            else do
              rb <- rewriteSingleDel b
              pure { count: rv.count + rb.count, expr: NeutralExpr (Let mbId lvl rv.expr rb.expr) }
          PrimOp (Syn.Op1 op1 a) -> do
            ra <- rewriteSingleDel a
            pure { count: ra.count, expr: NeutralExpr (PrimOp (Syn.Op1 op1 ra.expr)) }
          PrimOp (Syn.Op2 op2 a b) -> do
            ra <- rewriteSingleDel a
            rb <- rewriteSingleDel b
            pure { count: ra.count + rb.count, expr: NeutralExpr (PrimOp (Syn.Op2 op2 ra.expr rb.expr)) }
          CtorSaturated q t p c fs -> do
            rfs <- traverse (\(Tuple n v) -> map (\r -> { count: r.count, f: Tuple n r.expr }) (rewriteSingleDel v)) fs
            pure { count: Array.foldl (\a r -> a + r.count) 0 rfs, expr: NeutralExpr (CtorSaturated q t p c (map _.f rfs)) }
          Lit (LitRecord ps) -> do
            rps <- traverse (\(Prop k v) -> map (\r -> { count: r.count, p: Prop k r.expr }) (rewriteSingleDel v)) ps
            pure { count: Array.foldl (\a r -> a + r.count) 0 rps, expr: NeutralExpr (Lit (LitRecord (map _.p rps))) }
          _ ->
            if not (Set.member recNm (freeVariables e)) then Just { count: 0, expr: e }
            else Nothing
  rw <- rewriteSingleDel spec.justArm
  guard (rw.count == 1)
  let popFn =
        if spec.kIsInt then (if spec.isMax then "__purust_map_pop_max_int" else "__purust_map_pop_min_int")
        else (if spec.isMax then "__purust_map_pop_max_pair" else "__purust_map_pop_min_pair")
      rField = recordFieldIdent ctx.renames fieldName
      justCode = spec.genArmWith justReuse justBound rw.expr
      nothingCode = spec.genArmWith ctx.reuseContext ctx.bound spec.nothingArm
      vBind = if spec.vIsInt then "let mut " <> spec.vVar <> ": i64 = (__fmm_v_raw).into_int(); " else "let mut " <> spec.vVar <> " = __fmm_v_raw; "
      urecMapFieldMb = do
        rs <- Map.lookup recNm ctx.reuseContext.unboxedRecStateVars
        mf <- Array.find (\f -> f.prop == fieldName) rs.fields
        guard (codegenExprTypeWithValueEnums ctx.valueEnums ctx.currentMod true mf.ty == "std::rc::Rc<" <> spec.mapPrefix <> "Map>")
        pure mf.varName
  pure $ case urecMapFieldMb of
    Just mfVar ->
      "{\n" <>
      "    let (__fmm_new_m, __fmm_opt) = " <> spec.mapPrefix <> popFn <> "(" <> mfVar <> ");\n" <>
      "    " <> mfVar <> " = __fmm_new_m;\n" <>
      "    if let std::option::Option::Some((mut " <> spec.kVar <> ", __fmm_v_raw)) = __fmm_opt {\n" <>
      "        " <> vBind <> justCode <> "\n" <>
      "    } else {\n" <>
      "        " <> nothingCode <> "\n" <>
      "    }\n" <>
      "}"
    Nothing ->
      "{\n" <>
      "    let mut __fmm_base = " <> recNm <> ";\n" <>
      "    let __fmm_opt = if let std::option::Option::Some(__rm) = purust_core::" <> rec.structName <> "::make_mut_in_value(&mut __fmm_base) {\n" <>
      "        let __fmm_m = __rm." <> rField <> ".take().unwrap();\n" <>
      "        let (__fmm_new_m, __fmm_o) = " <> spec.mapPrefix <> popFn <> "((__fmm_m).into_class_shared::<" <> spec.mapPrefix <> "Map>());\n" <>
      "        std::mem::forget(std::mem::replace(&mut __rm." <> rField <> ", std::option::Option::Some(purust_core::Value::box_shared(__fmm_new_m))));\n" <>
      "        __fmm_o\n" <>
      "    } else {\n" <>
      "        let __fmm_m = __fmm_base.__purust_dyn_get_slow(" <> show fieldName <> ");\n" <>
      "        __fmm_base.__purust_dyn_set_slow(" <> show fieldName <> ", purust_core::Value::Unit);\n" <>
      "        let (__fmm_new_m, __fmm_o) = " <> spec.mapPrefix <> popFn <> "((__fmm_m).into_class_shared::<" <> spec.mapPrefix <> "Map>());\n" <>
      "        __fmm_base.__purust_dyn_set_slow(" <> show fieldName <> ", purust_core::Value::box_shared(__fmm_new_m));\n" <>
      "        __fmm_o\n" <>
      "    };\n" <>
      "    " <> recNm <> " = __fmm_base;\n" <>
      "    if let std::option::Option::Some((mut " <> spec.kVar <> ", __fmm_v_raw)) = __fmm_opt {\n" <>
      "        " <> vBind <> justCode <> "\n" <>
      "    } else {\n" <>
      "        " <> nothingCode <> "\n" <>
      "    }\n" <>
      "}"
