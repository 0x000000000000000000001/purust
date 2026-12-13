-- | Fused `Map.lookup` + `Map.insert` and `Map.findMin`/`Map.findMax` + `Map.delete`
-- | codegen for scalarized `foldl` record accumulators with local `Rc<Map>` fields.
module Purust.CodeGen.Map.ScalarRecLeaf
  ( ScalarRecField
  , tryEmitScalarRecMapLeaf
  ) where

import Prelude
import Control.Alternative (guard)
import Data.Array as Array
import Data.Array.NonEmpty as NonEmptyArray
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe, isJust, isNothing)
import Data.Set as Set
import Data.String as String
import Data.String.Pattern (Pattern(..))
import Data.Traversable (traverse)
import Data.Tuple (Tuple(..))
import PureScript.Backend.Optimizer.CoreFn (ExprType(..), Ident(..), Literal(..), Prop(..))
import PureScript.Backend.Optimizer.CoreFn as CoreFn
import PureScript.Backend.Optimizer.Semantics (NeutralExpr(..))
import PureScript.Backend.Optimizer.Syntax (BackendAccessor(..), BackendSyntax(..), Level(..), Pair(..))
import PureScript.Backend.Optimizer.Syntax as Syn
import Purust.CodeGen.Ir.Analysis (copyScalarType, extractFusedPeekBranch)
import Purust.CodeGen.Ir.Core (eqPureKeyExpr, inferTypeExpr)
import Purust.CodeGen.TypeRepr (boxUnbox, closedRecordStruct, codegenExprTypeWithValueEnums, exprChildren, exprMentionsVar, freeVariables, localIdentOf, localVarName, sharedAdtUnboxInner, stripCodegenWrappers, unwrapType)
import Purust.CodeGen.Types (EmitExprFn, ReuseContext, UnboxedRetKind(..))
import Purust.DataLayout (ValueEnums)
import Purust.MapIntrinsics (KeyOrd(..), MapCall(..))
import Purust.MapIntrinsics as MapIntrinsics

type ScalarRecField =
  { key :: String
  , expr :: NeutralExpr
  , ty :: ExprType
  , varName :: String
  , lvl :: Level
  }


stripForAll :: ExprType -> ExprType
stripForAll (ForAll _ inner) = stripForAll inner
stripForAll t = t

extractMaybePayloadTy :: ExprType -> Maybe ExprType
extractMaybePayloadTy ty = case stripForAll ty of
  ADT "Maybe" _ [ el ] -> Just el
  CoreFn.TypeApp f [ el ] -> case unwrapType f of
    ADT "Maybe" _ _ -> Just el
    _ -> Nothing
  _ -> Nothing

extractMapValPayloadTy :: ExprType -> Maybe ExprType
extractMapValPayloadTy ty = case stripForAll ty of
  ADT "Map" _ [ _, el ] -> Just el
  CoreFn.TypeApp f [ _, el ] -> case unwrapType f of
    ADT "Map" _ _ -> Just el
    _ -> Nothing
  CoreFn.TypeApp f [ el ] -> case stripForAll f of
    CoreFn.TypeApp g _ -> case unwrapType g of
      ADT "Map" _ _ -> Just el
      _ -> Nothing
    ADT "Map" _ _ -> Just el
    _ -> Nothing
  _ -> Nothing

findTypedLocal :: String -> NeutralExpr -> Maybe ExprType
findTypedLocal targetVar = go
  where
  go e@(NeutralExpr syn) = case syn of
    Typed ty inner | localVarName inner == Just targetVar, unwrapType ty /= Any -> Just ty
    _ -> Array.findMap go (exprChildren e)

peelLets :: Array { nm :: String, val :: NeutralExpr } -> NeutralExpr -> Tuple (Array { nm :: String, val :: NeutralExpr }) NeutralExpr
peelLets acc e = case stripCodegenWrappers e of
  NeutralExpr (Let lMbId lLvl lVal lBody) ->
    peelLets (Array.snoc acc { nm: localIdentOf lMbId lLvl, val: lVal }) lBody
  _ -> Tuple acc e

onlyPropReadsOf :: String -> NeutralExpr -> Boolean
onlyPropReadsOf targetV = go
  where
  go e@(NeutralExpr syn) = case syn of
    Typed _ inn -> go inn
    Syn.TypeApp inn _ -> go inn
    Accessor b (GetProp _) | localVarName b == Just targetV -> true
    Local _ _ -> localVarName e /= Just targetV
    Abs _ _ -> not (exprMentionsVar targetV e)
    UncurriedAbs _ _ -> not (exprMentionsVar targetV e)
    UncurriedEffectAbs _ _ -> not (exprMentionsVar targetV e)
    LetRec _ _ _ -> not (exprMentionsVar targetV e)
    _ -> Array.all go (exprChildren e)

rewriteKeyValProps :: String -> String -> String -> NeutralExpr -> Maybe NeutralExpr
rewriteKeyValProps fieldVar kVar vVar = go
  where
  go e@(NeutralExpr syn) = case syn of
    Typed ty inner -> case stripCodegenWrappers inner of
      NeutralExpr (Accessor b (GetProp "key")) | localVarName b == Just fieldVar ->
        Just (NeutralExpr (Typed ty (NeutralExpr (Local (Just (Ident kVar)) (Level (-1))))))
      NeutralExpr (Accessor b (GetProp "value")) | localVarName b == Just fieldVar ->
        Just (NeutralExpr (Typed ty (NeutralExpr (Local (Just (Ident vVar)) (Level (-1))))))
      _ -> map (\i' -> NeutralExpr (Typed ty i')) (go inner)
    Syn.TypeApp inner t -> map (\i' -> NeutralExpr (Syn.TypeApp i' t)) (go inner)
    Accessor b (GetProp "key") | localVarName b == Just fieldVar ->
      Just (NeutralExpr (Local (Just (Ident kVar)) (Level (-1))))
    Accessor b (GetProp "value") | localVarName b == Just fieldVar ->
      Just (NeutralExpr (Local (Just (Ident vVar)) (Level (-1))))
    Accessor b acc -> map (\b' -> NeutralExpr (Accessor b' acc)) (go b)
    Local mbId' lvl' -> if localIdentOf mbId' lvl' == fieldVar then Nothing else Just e
    Var _ -> Just e
    CtorDef _ _ _ _ -> Just e
    PrimUndefined -> Just e
    Fail _ -> Just e
    Lit (LitArray xs) -> map (\xs' -> NeutralExpr (Lit (LitArray xs'))) (traverse go xs)
    Lit (LitRecord ps) -> map (\ps' -> NeutralExpr (Lit (LitRecord ps'))) (traverse (\(Prop k v) -> map (Prop k) (go v)) ps)
    Lit _ -> Just e
    Update b ps -> (\b' ps' -> NeutralExpr (Update b' ps')) <$> go b <*> traverse (\(Prop k v) -> map (Prop k) (go v)) ps
    App fn as -> (\f' as' -> NeutralExpr (App f' as')) <$> go fn <*> traverse go as
    UncurriedApp fn as -> (\f' as' -> NeutralExpr (UncurriedApp f' as')) <$> go fn <*> traverse go as
    PrimOp (Syn.Op1 op1 a) -> map (\a' -> NeutralExpr (PrimOp (Syn.Op1 op1 a'))) (go a)
    PrimOp (Syn.Op2 op2 a b) -> (\a' b' -> NeutralExpr (PrimOp (Syn.Op2 op2 a' b'))) <$> go a <*> go b
    CtorSaturated q ct tn cn fs -> map (\fs' -> NeutralExpr (CtorSaturated q ct tn cn fs')) (traverse (\(Tuple k v) -> map (Tuple k) (go v)) fs)
    Branch pairs def -> (\ps' d' -> NeutralExpr (Branch ps' d')) <$> traverse (\(Pair c b) -> Pair <$> go c <*> go b) pairs <*> go def
    Let lId lLvl lVal lBody ->
      if localIdentOf lId lLvl == fieldVar then map (\v' -> NeutralExpr (Let lId lLvl v' lBody)) (go lVal)
      else (\v' b' -> NeutralExpr (Let lId lLvl v' b')) <$> go lVal <*> go lBody
    _ -> if not (Set.member fieldVar (freeVariables e)) then Just e else Nothing

-- | Try to emit a fused in-place update or pop-min/max for a `Let` inside a
-- | scalarized `foldl` record accumulator body whose map fields live in local
-- | `Rc<Map>` variables.
tryEmitScalarRecMapLeaf
  :: EmitExprFn
  -> Map.Map String String
  -> ValueEnums
  -> String
  -> Set.Set String
  -> ReuseContext
  -> Map.Map String ExprType
  -> Map.Map String (Array (Tuple String ExprType))
  -> Map.Map String ExprType
  -> Set.Set String
  -> String
  -> Array ScalarRecField
  -> Set.Set String
  -> String
  -> NeutralExpr
  -> NeutralExpr
  -> (ReuseContext -> Map.Map String ExprType -> NeutralExpr -> String)
  -> Maybe String
tryEmitScalarRecMapLeaf emitExpr renames valueEnums currentMod allZeroArity reuseContext aritiesMap globalClassFields curBound curAlive accParam fieldEntries specialFieldVars lName lVal lBody emitRest =
  let
    mapPrefix = if currentMod == "Data_Map_Internal" then "crate::" else "Purs_Data_Map_Internal::"
    mapRustRepr = "std::rc::Rc<" <> mapPrefix <> "Map>"
    hasMapAdt = Map.member "Data_Map_Internal_Node" aritiesMap
      && Map.member "Data_Tuple_Tuple" aritiesMap
      && Map.member "Data_Maybe_Just" aritiesMap
      && Map.member "Data_Ord_ordInt" aritiesMap
    mapFieldsByVar = Map.fromFoldable $ Array.mapMaybe (\f ->
      if not (Set.member f.varName specialFieldVars)
         && not (Map.member f.varName reuseContext.linearLoopMaps)
         && codegenExprTypeWithValueEnums valueEnums currentMod false f.ty == mapRustRepr
      then Just (Tuple f.varName f)
      else Nothing) fieldEntries
    fieldsByKey = Map.fromFoldable (map (\f -> Tuple f.key f) fieldEntries)
    matchMapCall e = case stripCodegenWrappers e of
      NeutralExpr (App f as) -> MapIntrinsics.matchMapIntrinsicCall currentMod reuseContext.localOrdKinds hasMapAdt true f (NonEmptyArray.toArray as)
      NeutralExpr (UncurriedApp f as) -> MapIntrinsics.matchMapIntrinsicCall currentMod reuseContext.localOrdKinds hasMapAdt true f as
      _ -> Nothing

    lookupUpdateCase = do
      guard hasMapAdt
      lr <- case matchMapCall lVal of
        Just (MapLookup r) | r.keyKind == Just OrdInt -> Just r
        _ -> Nothing
      mapVar <- localVarName lr.map
      mapField <- Map.lookup mapVar mapFieldsByVar
      let fieldVar = "__purust_mlookup_" <> lName
      br <- extractFusedPeekBranch lName fieldVar lBody
      let Tuple lets afterLets = peelLets [] br.justArm
      guard (not (Array.any (\l -> l.nm == mapVar || l.nm == fieldVar || l.nm == accParam) lets))
      let Tuple mbGuard leafCore = case stripCodegenWrappers afterLets of
            NeutralExpr (Branch bs elseA)
              | [ Pair gCond thenA ] <- NonEmptyArray.toArray bs ->
                  if localVarName thenA == Just accParam then Tuple (Just { cond: gCond, noopWhenTrue: true }) elseA
                  else if localVarName elseA == Just accParam then Tuple (Just { cond: gCond, noopWhenTrue: false }) thenA
                  else Tuple Nothing afterLets
            _ -> Tuple Nothing afterLets
      outProps <- case stripCodegenWrappers leafCore of
        NeutralExpr (Lit (LitRecord ps)) -> Just ps
        _ -> Nothing
      Prop _ mapInsExpr <- Array.find (\(Prop pk _) -> pk == mapField.key) outProps
      jIns <- case matchMapCall mapInsExpr of
        Just (MapInsert r) -> Just r
        _ -> Nothing
      guard (jIns.keyKind == Just OrdInt && eqPureKeyExpr jIns.key lr.key && localVarName jIns.map == Just mapVar)
      let noMapRef e = not (Set.member mapVar (freeVariables e))
      guard (noMapRef jIns.val)
      guard (Array.all (\l -> noMapRef l.val) lets)
      guard (fromMaybe true (map (\g -> noMapRef g.cond) mbGuard))
      let changedOthers = Array.mapMaybe (\(Prop pk pv) ->
            if pk == mapField.key then Nothing
            else do
              f <- Map.lookup pk fieldsByKey
              if localVarName pv == Just f.varName then Nothing
              else Just { field: f, expr: pv }
          ) outProps
      guard (Array.all (\o -> noMapRef o.expr && not (Set.member o.field.varName specialFieldVars) && not (Map.member o.field.varName reuseContext.linearLoopMaps)) changedOthers)
      let nonCopyOthers = Array.filter (\o -> not (copyScalarType valueEnums currentMod o.field.ty)) changedOthers
      let nonCopyOk = Array.all (\nc ->
            let v = nc.field.varName
            in not (Array.any (\l -> Set.member v (freeVariables l.val)) lets)
               && not (fromMaybe false (map (\g -> Set.member v (freeVariables g.cond)) mbGuard))
               && not (Set.member v (freeVariables jIns.val))
               && not (Array.any (\o -> o.field.varName /= v && Set.member v (freeVariables o.expr)) changedOthers)
          ) nonCopyOthers
      guard nonCopyOk
      let letsPlaceholderBound = Array.foldl (\b l -> Map.insert l.nm Any b) curBound lets
          jValTy = inferTypeExpr currentMod aritiesMap globalClassFields letsPlaceholderBound jIns.val
          lookupPayloadTy = case extractMaybePayloadTy (inferTypeExpr currentMod aritiesMap globalClassFields curBound lVal) of
            Just t | unwrapType t /= Any -> Just t
            _ -> case extractMapValPayloadTy mapField.ty of
              Just t | unwrapType t /= Any -> Just t
              _ -> case findTypedLocal fieldVar br.justArm of
                Just t -> Just t
                Nothing -> if unwrapType jValTy /= Any then Just jValTy else Nothing
          lookupClosedRecTy = lookupPayloadTy >>= \t ->
            case closedRecordStruct reuseContext.typedRecordLayouts renames reuseContext.knownRecordShapes t of
              Just rec | rec.structName /= "Record_a" -> Just t
              _ -> Nothing
          unboxedAdtMb = do
            guard (isNothing lookupClosedRecTy)
            pTy <- lookupPayloadTy
            innerAdt <- sharedAdtUnboxInner valueEnums currentMod globalClassFields pTy
            guard (not (String.contains (Pattern "Data_Map_Internal::Map") innerAdt) && not (currentMod == "Data_Map_Internal" && innerAdt == "crate::Map"))
            pure { pTy, innerAdt }
          hitBound = case unboxedAdtMb of
            Just ua -> Map.insert fieldVar ua.pTy curBound
            Nothing -> Map.insert fieldVar (fromMaybe Any lookupClosedRecTy) curBound
          entryDeadRecStructMb = do
            recTy <- lookupClosedRecTy
            entryRec <- closedRecordStruct reuseContext.typedRecordLayouts renames reuseContext.knownRecordShapes recTy
            guard (not (Set.member fieldVar (freeVariables jIns.val)))
            guard (Array.all (\l -> onlyPropReadsOf fieldVar l.val) lets)
            guard (fromMaybe true (map (\g -> onlyPropReadsOf fieldVar g.cond) mbGuard))
            guard (Array.all (\o -> onlyPropReadsOf fieldVar o.expr) changedOthers)
            pure entryRec.structName
          nothingIsNoop = localVarName br.nothingArm == Just accParam
          nothingFvs = if nothingIsNoop then Set.empty else freeVariables br.nothingArm
          closureFvs = Set.delete fieldVar (freeVariables br.justArm)
          aliveForKey = Set.unions [ curAlive, closureFvs, nothingFvs ]
          kRaw = emitExpr renames valueEnums currentMod allZeroArity reuseContext Nothing aritiesMap globalClassFields curBound aliveForKey false lr.key
          kCode = boxUnbox renames valueEnums globalClassFields currentMod Int (inferTypeExpr currentMod aritiesMap globalClassFields curBound lr.key) kRaw
          letNames = Set.fromFoldable (map _.nm lets)
          baseClosAlive = Set.union (Set.difference (Set.union curAlive nothingFvs) letNames) (Set.singleton fieldVar)
          emitLetStep st (Tuple idx l) =
            let remLets = Array.drop (idx + 1) lets
                remFvs = Array.foldl (\s rl -> Set.union s (freeVariables rl.val)) (Set.union (fromMaybe Set.empty (map (freeVariables <<< _.cond) mbGuard)) (freeVariables leafCore)) remLets
                lAlive = Set.union baseClosAlive remFvs
                lRaw = emitExpr renames valueEnums currentMod allZeroArity reuseContext Nothing aritiesMap globalClassFields st.b lAlive false l.val
                lTy = inferTypeExpr currentMod aritiesMap globalClassFields st.b l.val
            in { code: st.code <> "let mut " <> l.nm <> " = " <> lRaw <> "; ", b: Map.insert l.nm lTy st.b }
          letsRes = Array.foldl emitLetStep { code: "", b: hitBound } (Array.mapWithIndex Tuple lets)
          nonCopyIdxMap = Map.fromFoldable (Array.mapWithIndex (\i nc -> Tuple nc.field.varName ("__sr_sib_" <> show i)) nonCopyOthers)
          valFvs = freeVariables jIns.val
          otherSteps = Array.mapWithIndex (\oi o ->
            let remFvs = Array.foldl (\s ro -> Set.union s (freeVariables ro.expr)) valFvs (Array.drop (oi + 1) changedOthers)
                oAlive = Set.delete o.field.varName (Set.union baseClosAlive remFvs)
                tyStr = codegenExprTypeWithValueEnums valueEnums currentMod true o.field.ty
                raw = emitExpr renames valueEnums currentMod allZeroArity reuseContext Nothing aritiesMap globalClassFields letsRes.b oAlive false o.expr
                oTy = inferTypeExpr currentMod aritiesMap globalClassFields letsRes.b o.expr
                code = boxUnbox renames valueEnums globalClassFields currentMod o.field.ty oTy raw
            in case Map.lookup o.field.varName nonCopyIdxMap of
              Just sibVar ->
                let takeBind = if Set.member o.field.varName (freeVariables o.expr)
                      then "let mut " <> o.field.varName <> ": " <> tyStr <> " = " <> sibVar <> ".take().unwrap(); "
                      else ""
                    wb = "std::mem::forget(std::mem::replace(&mut " <> sibVar <> ", std::option::Option::Some(__sr_nx_" <> show oi <> "))); "
                in { prep: takeBind <> "let __sr_nx_" <> show oi <> ": " <> tyStr <> " = " <> code <> "; ", apply: wb }
              Nothing ->
                { prep: "let __sr_nx_" <> show oi <> ": " <> tyStr <> " = " <> code <> "; "
                , apply: o.field.varName <> " = __sr_nx_" <> show oi <> "; "
                }
          ) changedOthers
          jAlive = Set.delete fieldVar (Set.union curAlive nothingFvs)
          jReuse = case unboxedAdtMb of
            Just ua | not (Set.member fieldVar (freeVariables jIns.val)) ->
              reuseContext { deadCellCandidates = Map.insert ("std::rc::Rc<" <> ua.innerAdt <> ">") fieldVar reuseContext.deadCellCandidates }
            _ -> case entryDeadRecStructMb of
              Just stNm -> reuseContext { deadCellCandidates = Map.insert ("Record:" <> stNm) fieldVar reuseContext.deadCellCandidates }
              Nothing -> reuseContext
          jRaw = emitExpr renames valueEnums currentMod allZeroArity jReuse Nothing aritiesMap globalClassFields letsRes.b jAlive false jIns.val
          jCode = boxUnbox renames valueEnums globalClassFields currentMod Any (inferTypeExpr currentMod aritiesMap globalClassFields letsRes.b jIns.val) jRaw
          unpackHit = case unboxedAdtMb of
            Just ua -> "let mut " <> fieldVar <> " = (__purust_hit_raw).into_class_shared::<" <> ua.innerAdt <> ">(); "
            Nothing -> ""
          hitBinder = if isJust unboxedAdtMb then "__purust_hit_raw" else "mut " <> fieldVar
          noopVal = case unboxedAdtMb of
            Just _ -> "purust_core::Value::box_shared(" <> fieldVar <> ")"
            Nothing -> fieldVar
          updateBlock = "{ " <> String.joinWith "" (map _.prep otherSteps) <> "let __sr_nv = " <> jCode <> "; " <> String.joinWith "" (map _.apply otherSteps) <> "__sr_nv }"
          closBody = case mbGuard of
            Nothing -> "{ " <> unpackHit <> letsRes.code <> updateBlock <> " }"
            Just g ->
              let gAlive = Set.union baseClosAlive (freeVariables leafCore)
                  gRaw = emitExpr renames valueEnums currentMod allZeroArity reuseContext Nothing aritiesMap globalClassFields letsRes.b gAlive false g.cond
                  gCode = boxUnbox renames valueEnums globalClassFields currentMod Boolean (inferTypeExpr currentMod aritiesMap globalClassFields letsRes.b g.cond) gRaw
              in if g.noopWhenTrue
                 then "{ " <> unpackHit <> letsRes.code <> "if " <> gCode <> " { " <> noopVal <> " } else " <> updateBlock <> " }"
                 else "{ " <> unpackHit <> letsRes.code <> "if " <> gCode <> " " <> updateBlock <> " else { " <> noopVal <> " } }"
          sibPre = String.joinWith "" (Array.mapWithIndex (\i nc ->
            "let mut __sr_sib_" <> show i <> " = std::option::Option::Some(" <> nc.field.varName <> "); ") nonCopyOthers)
          sibPost = String.joinWith "" (Array.mapWithIndex (\i nc ->
            nc.field.varName <> " = __sr_sib_" <> show i <> ".unwrap(); ") nonCopyOthers)
          callCode = mapPrefix <> "__purust_map_update_existing_int(__mk_k, &mut " <> mapVar <> ", |" <> hitBinder <> "| " <> closBody <> ")"
          missPart =
            if nothingIsNoop then "let _ = " <> callCode <> "; " <> sibPost
            else "let __sr_hit = " <> callCode <> "; " <> sibPost <> "if !__sr_hit { " <> emitRest reuseContext curBound br.nothingArm <> " } "
      pure ("{ let __mk_k: i64 = " <> kCode <> "; " <> sibPre <> missPart <> "}")

    findMinMaxPopCase = do
      guard hasMapAdt
      Tuple isMax mp <- case matchMapCall lVal of
        Just (MapFindMin r) -> Just (Tuple false r.map)
        Just (MapFindMax r) -> Just (Tuple true r.map)
        _ -> Nothing
      mapVar <- localVarName mp
      _ <- Map.lookup mapVar mapFieldsByVar
      let fieldVar = "__purust_fmm_" <> lName
          kVar = "__purust_fmm_k_" <> lName
          vVar = "__purust_fmm_v_" <> lName
      br <- extractFusedPeekBranch lName fieldVar lBody
      rwJust <- rewriteKeyValProps fieldVar kVar vVar br.justArm
      let matchDel fn args = case MapIntrinsics.matchMapIntrinsicCall currentMod reuseContext.localOrdKinds hasMapAdt true fn args of
            Just (MapDelete d)
              | (d.keyKind == Just OrdInt || d.keyKind == Just (OrdTuple OrdInt OrdInt))
              , localVarName d.key == Just kVar
              , localVarName d.map == Just mapVar -> Just { kind: d.keyKind, mExpr: d.map }
            _ -> Nothing
          rewriteSingleDel e@(NeutralExpr syn) = case stripCodegenWrappers e of
            NeutralExpr (App fn args) | Just d <- matchDel fn (NonEmptyArray.toArray args) ->
              Just { count: 1, kind: d.kind, expr: d.mExpr }
            NeutralExpr (UncurriedApp fn args) | Just d <- matchDel fn args ->
              Just { count: 1, kind: d.kind, expr: d.mExpr }
            _ -> case syn of
              Typed t inn -> map (\r -> r { expr = NeutralExpr (Typed t r.expr) }) (rewriteSingleDel inn)
              Syn.TypeApp inn t -> map (\r -> r { expr = NeutralExpr (Syn.TypeApp r.expr t) }) (rewriteSingleDel inn)
              Local mbId lvl -> if localIdentOf mbId lvl == mapVar then Nothing else Just { count: 0, kind: Nothing, expr: e }
              App fn args -> do
                rf <- rewriteSingleDel fn
                ras <- traverse rewriteSingleDel args
                let arr = NonEmptyArray.toArray ras
                    cnt = rf.count + Array.foldl (\a r -> a + r.count) 0 arr
                    knd = case rf.kind of
                      Just k -> Just k
                      Nothing -> Array.findMap _.kind arr
                pure { count: cnt, kind: knd, expr: NeutralExpr (App rf.expr (map _.expr ras)) }
              UncurriedApp fn args -> do
                rf <- rewriteSingleDel fn
                ras <- traverse rewriteSingleDel args
                let cnt = rf.count + Array.foldl (\a r -> a + r.count) 0 ras
                    knd = case rf.kind of
                      Just k -> Just k
                      Nothing -> Array.findMap _.kind ras
                pure { count: cnt, kind: knd, expr: NeutralExpr (UncurriedApp rf.expr (map _.expr ras)) }
              Lit (LitRecord ps) -> do
                rps <- traverse (\(Prop k v) -> map (\r -> { count: r.count, kind: r.kind, p: Prop k r.expr }) (rewriteSingleDel v)) ps
                let cnt = Array.foldl (\a r -> a + r.count) 0 rps
                    knd = Array.findMap _.kind rps
                pure { count: cnt, kind: knd, expr: NeutralExpr (Lit (LitRecord (map _.p rps))) }
              Let mbId lvl v b -> do
                rv <- rewriteSingleDel v
                if localIdentOf mbId lvl == mapVar then Just { count: rv.count, kind: rv.kind, expr: NeutralExpr (Let mbId lvl rv.expr b) }
                else do
                  rb <- rewriteSingleDel b
                  let knd = case rv.kind of
                        Just k -> Just k
                        Nothing -> rb.kind
                  pure { count: rv.count + rb.count, kind: knd, expr: NeutralExpr (Let mbId lvl rv.expr rb.expr) }
              PrimOp (Syn.Op1 op1 a) -> do
                ra <- rewriteSingleDel a
                pure { count: ra.count, kind: ra.kind, expr: NeutralExpr (PrimOp (Syn.Op1 op1 ra.expr)) }
              PrimOp (Syn.Op2 op2 a b) -> do
                ra <- rewriteSingleDel a
                rb <- rewriteSingleDel b
                let knd = case ra.kind of
                      Just k -> Just k
                      Nothing -> rb.kind
                pure { count: ra.count + rb.count, kind: knd, expr: NeutralExpr (PrimOp (Syn.Op2 op2 ra.expr rb.expr)) }
              CtorSaturated q t p c fs -> do
                rfs <- traverse (\(Tuple n v) -> map (\r -> { count: r.count, kind: r.kind, f: Tuple n r.expr }) (rewriteSingleDel v)) fs
                let cnt = Array.foldl (\a r -> a + r.count) 0 rfs
                    knd = Array.findMap _.kind rfs
                pure { count: cnt, kind: knd, expr: NeutralExpr (CtorSaturated q t p c (map _.f rfs)) }
              _ -> if not (Set.member mapVar (freeVariables e)) then Just { count: 0, kind: Nothing, expr: e } else Nothing
      rw <- rewriteSingleDel rwJust
      guard (rw.count == 1)
      kOrd <- rw.kind
      let kIsInt = kOrd == OrdInt
          popFn = if kIsInt
            then (if isMax then "__purust_map_pop_max_int" else "__purust_map_pop_min_int")
            else (if isMax then "__purust_map_pop_max_pair" else "__purust_map_pop_min_pair")
          vIsInt = case findTypedLocal vVar rw.expr of
            Just vt -> unwrapType vt == Int
            Nothing -> false
          kTy = if kIsInt then Int else ADT "Tuple" [ "Data", "Tuple", "Tuple" ] [ Int, Int ]
          vTy = if vIsInt then Int else Any
          jBound = Map.insert vVar vTy (Map.insert kVar kTy curBound)
          jReuse =
            if kIsInt then reuseContext
            else reuseContext { unboxedVars = Map.insert kVar (UnboxedTuple Int Int) reuseContext.unboxedVars }
          vBind = if vIsInt then "let mut " <> vVar <> ": i64 = (__fmm_v_raw).into_int(); " else "let mut " <> vVar <> " = __fmm_v_raw; "
          justCode = emitRest jReuse jBound rw.expr
          nothingCode = emitRest reuseContext curBound br.nothingArm
      pure $
        "{ let (__fmm_new_m, __fmm_opt) = " <> mapPrefix <> popFn <> "(" <> mapVar <> "); " <>
        mapVar <> " = __fmm_new_m; " <>
        "if let std::option::Option::Some((mut " <> kVar <> ", __fmm_v_raw)) = __fmm_opt { " <>
        vBind <> justCode <> " } else { " <> nothingCode <> " } }"
  in case lookupUpdateCase of
    Just r -> Just r
    Nothing -> findMinMaxPopCase
