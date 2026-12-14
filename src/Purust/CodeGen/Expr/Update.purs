-- | Record update arm for expression emission (unboxed record state and in-place reuse).
module Purust.CodeGen.Expr.Update
  ( emitUpdateArm
  , tryEmitInPlaceSlotUpdate
  ) where

import Prelude
import PureScript.Backend.Optimizer.Semantics (NeutralExpr(..))
import PureScript.Backend.Optimizer.Syntax (BackendAccessor(..), BackendSyntax(..))
import Purust.Analysis.RecordUpdates (RecordUpdate(..), RecordReplacement(..), recordUpdate)
import Purust.Analysis.RecordLayouts (fieldKindBoxExpr, fieldKindExprType, lookupRecordFieldKind)
import PureScript.Backend.Optimizer.CoreFn (ExprType(..), Prop(..))
import Data.String as String
import Data.Array as Array
import Data.Traversable (traverse)
import Data.Tuple (Tuple(..), snd)
import Data.Set as Set
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe, isJust, isNothing, maybe)
import Purust.CodeGen.Types (UnboxedRetKind(..), ExprCtx)
import Purust.CodeGen.TypeRepr (boundNames, boxUnbox, closedRecordStruct, codegenExprTypeWithValueEnums, emitRecordFieldMut, exprChildren, fieldBase, freeVariables, isUnboxedRecordScalarTy, localIdentOf, localVarName, recordFieldIdent, stripCodegenWrappers, unwrapType)
import Purust.CodeGen.Ir.Core (inferTypeExpr, isUnconvertedLocal, shadowReuseVars, unboxRet)
import Purust.CodeGen.Ir.Analysis (argLoopContext, copyScalarType, disjointTupleMoveVars)
import Purust.CodeGen.Ir.Simplify (rewriteDeadRecordBaseAccesses)
import Purust.Opt.UnboxedRecState (computeMovableRecFields)

-- | Try to mutate a `&mut Value` array slot directly in place (zero 24-byte
-- | `mem::replace` / store-to-load stall on the fast path) when an element
-- | transform body is a closed-record update on `elParam` (depth 1 or nested).
tryEmitInPlaceSlotUpdate :: ExprCtx -> String -> String -> NeutralExpr -> String -> Maybe String
tryEmitInPlaceSlotUpdate { emitExpr, renames, valueEnums, currentMod, allZeroArity, reuseContext, mbLoop, aritiesMap, globalClassFields, bound, alive } slotExpr elParam body fallbackExpr =
  if reuseContext.devMode then Nothing
  else case stripCodegenWrappers body of
    NeutralExpr (Update base propsArr)
      | localVarName base == Just elParam
      , not (Array.null propsArr)
      , baseTy <- inferTypeExpr currentMod aritiesMap globalClassFields bound base
      , Just rec0 <- closedRecordStruct reuseContext.typedRecordLayouts renames reuseContext.knownRecordShapes baseTy
      , codegenExprTypeWithValueEnums valueEnums currentMod false baseTy == "crate::UnknownType" ->
          let
            onlyDirectRecPropReads :: String -> Set.Set String -> NeutralExpr -> Boolean
            onlyDirectRecPropReads targetVar fSet = go
              where
              go e =
                if not (Set.member targetVar (freeVariables e)) then true
                else case stripCodegenWrappers e of
                  NeutralExpr (Accessor b (GetProp k)) | localVarName b == Just targetVar -> Set.member k fSet
                  NeutralExpr (Local _ _) | localVarName e == Just targetVar -> false
                  NeutralExpr (Abs _ _) -> false
                  NeutralExpr (UncurriedAbs _ _) -> false
                  NeutralExpr (UncurriedEffectAbs _ _) -> false
                  NeutralExpr (LetRec _ _ _) -> false
                  NeutralExpr (Let mbId lvl rhs b) ->
                    go rhs && (localIdentOf mbId lvl == targetVar || go b)
                  _ -> Array.all go (exprChildren e)
            peelChain steps seenVars curVar curTy curRec curProps =
              case curProps of
                [ Prop k v ]
                  | Set.member k curRec.fieldSet
                  , isNothing (lookupRecordFieldKind reuseContext.typedRecordLayouts curRec.structName k)
                  , Just childTy <- (case unwrapType curTy of
                      Record (Row fs _) -> map snd (Array.find (\(Tuple fk _) -> fk == k) fs)
                      _ -> Nothing)
                  , Just childRec <- closedRecordStruct reuseContext.typedRecordLayouts renames reuseContext.knownRecordShapes childTy
                  , childVar <- "__purust_upd_" <> fieldBase renames k
                  , not (Set.member childVar seenVars)
                  , not (Set.member childVar (boundNames v))
                  , not (Set.member childVar (freeVariables v))
                  , Just rw <- rewriteDeadRecordBaseAccesses renames curVar (Set.singleton k) v
                  , Set.member k rw.detached
                  , not (Set.member curVar (freeVariables rw.expr))
                  , NeutralExpr (Update innerBase innerProps) <- stripCodegenWrappers rw.expr
                  , localVarName innerBase == Just childVar
                  , not (Array.null innerProps) ->
                      peelChain (Array.snoc steps { rec: curRec, key: k }) (Set.insert childVar seenVars) childVar childTy childRec innerProps
                _ ->
                  let allInRec = Array.all (\(Prop k _) -> Set.member k curRec.fieldSet) curProps
                      allUnique = Array.length (Array.nub (map (\(Prop k _) -> k) curProps)) == Array.length curProps
                      allSafeFields = Array.all (\(Prop k v) ->
                        isJust (lookupRecordFieldKind reuseContext.typedRecordLayouts curRec.structName k)
                          || isUnboxedRecordScalarTy (inferTypeExpr currentMod aritiesMap globalClassFields (Map.insert curVar curTy bound) v)
                          || not (Set.member curVar (freeVariables v))
                      ) curProps
                      allDirectReads = Array.all (\(Prop _ v) -> onlyDirectRecPropReads curVar curRec.fieldSet v) curProps
                  in if allInRec && allUnique && allSafeFields && allDirectReads then
                       Just { steps, leafVar: curVar, leafTy: curTy, leafRec: curRec, leafProps: curProps }
                     else Nothing
          in case peelChain [] (Set.fromFoldable [ "_base", elParam ]) elParam baseTy rec0 propsArr of
            Nothing -> Nothing
            Just np ->
              let
                depth = Array.length np.steps
                leafRm = "__rm" <> show depth
                leafBound = Map.insert np.leafVar np.leafTy bound
                propVars = Array.foldl (\acc (Prop _ v) -> Set.union acc (freeVariables v)) Set.empty propsArr
                leafFree = Array.foldl (\acc (Prop _ v) -> Set.union acc (freeVariables v)) Set.empty np.leafProps
                outerKeepAlive = Set.delete np.leafVar (Set.union alive (Set.union propVars leafFree))
                leafReuse = (shadowReuseVars [ "_base", np.leafVar ] reuseContext)
                  { directRecPtrVars = Map.insert np.leafVar { structName: np.leafRec.structName, ptrVar: leafRm, fieldSet: np.leafRec.fieldSet, isMut: true, stSlot: Nothing } reuseContext.directRecPtrVars }
                stagedVal targetTy v =
                  let valCode = emitExpr renames valueEnums currentMod allZeroArity leafReuse (argLoopContext mbLoop) aritiesMap globalClassFields leafBound outerKeepAlive false v
                      valTy = inferTypeExpr currentMod aritiesMap globalClassFields leafBound v
                  in boxUnbox renames valueEnums globalClassFields currentMod targetTy valTy valCode
                leafStaged = Array.mapWithIndex (\i (Prop k v) ->
                  let mbFk = lookupRecordFieldKind reuseContext.typedRecordLayouts np.leafRec.structName k
                      tTy = case mbFk of
                        Just fk -> fieldKindExprType fk
                        Nothing ->
                          let vt = inferTypeExpr currentMod aritiesMap globalClassFields leafBound v
                          in if isUnboxedRecordScalarTy vt then unwrapType vt else Any
                      tmp = "_nu_" <> show i
                  in { bind: "let " <> tmp <> " = " <> stagedVal tTy v <> ";"
                     , assign: emitRecordFieldMut mbFk leafRm (recordFieldIdent renames k) tTy tmp
                     }
                ) np.leafProps
                leafBody =
                  String.joinWith "\n" (map _.bind leafStaged) <> "\n" <>
                  String.joinWith "\n" (map _.assign leafStaged) <> "\ncontinue;"
                wrapLevel idx =
                  let rr = "__rr" <> show idx
                      rm = "__rm" <> show idx
                      matExpr = if idx == 0 then "*" <> slotExpr else "__rm" <> show (idx - 1) <> "." <> recordFieldIdent renames (fromMaybe "" (map _.key (Array.index np.steps (idx - 1))))
                  in if idx == depth then
                       let pat = if idx == 0 then "purust_core::Value::" <> np.leafRec.structName <> "(ref mut " <> rr <> ")"
                                 else "std::option::Option::Some(purust_core::Value::" <> np.leafRec.structName <> "(ref mut " <> rr <> "))"
                       in "if let " <> pat <> " = " <> matExpr <> " {\n    let " <> rm <> " = purust_core::RecordSlot::rec_make_mut(" <> rr <> ");\n" <> leafBody <> "\n}"
                     else case Array.index np.steps idx of
                       Just st ->
                         let pat = if idx == 0 then "purust_core::Value::" <> st.rec.structName <> "(ref mut " <> rr <> ")"
                                   else "std::option::Option::Some(purust_core::Value::" <> st.rec.structName <> "(ref mut " <> rr <> "))"
                         in "if let " <> pat <> " = " <> matExpr <> " {\n    let " <> rm <> " = purust_core::RecordSlot::rec_make_mut(" <> rr <> ");\n" <> wrapLevel (idx + 1) <> "\n}"
                       Nothing -> ""
              in Just (
                wrapLevel 0 <> "\n" <>
                "let mut " <> elParam <> " = std::mem::replace(" <> slotExpr <> ", purust_core::Value::Unit);\n" <>
                "std::mem::forget(std::mem::replace(" <> slotExpr <> ", purust_core::cold_call(|| { " <> fallbackExpr <> " })));"
              )
    _ -> Nothing

emitUpdateArm :: ExprCtx -> NeutralExpr -> Array (Prop NeutralExpr) -> String
emitUpdateArm ctx base props =
  if ctx.reuseContext.devMode then
    emitDevUpdateArm ctx base props
  else case tryEmitUrecUpdateArm ctx base props of
    Just code -> code
    Nothing ->
      let normalCode = emitNormalUpdateArm ctx base props
      in case ctx.reuseContext.targetUnboxedRet of
        Just uk -> unboxRet ctx.renames ctx.valueEnums ctx.globalClassFields ctx.currentMod uk normalCode
        Nothing -> normalCode

freshBaseVar :: Set.Set String -> String
freshBaseVar used =
  if not (Set.member "_base" used) then "_base"
  else go 1
  where
  go n =
    let cand = "_base_" <> show n
    in if Set.member cand used then go (n + 1) else cand

emitDevUpdateArm :: ExprCtx -> NeutralExpr -> Array (Prop NeutralExpr) -> String
emitDevUpdateArm { emitExpr, renames, valueEnums, currentMod, allZeroArity, reuseContext, mbLoop, aritiesMap, globalClassFields, bound, alive } base props =
  let
    baseVars = freeVariables base
    propVars = Array.foldl (\acc (Prop _ v) -> Set.union acc (freeVariables v)) Set.empty props
    usedInUpdate = Set.union baseVars (Set.union propVars (Array.foldl (\acc (Prop _ v) -> Set.union acc (boundNames v)) Set.empty props))
    baseVarName = freshBaseVar usedInUpdate
    baseStr = emitExpr renames valueEnums currentMod allZeroArity reuseContext (argLoopContext mbLoop) aritiesMap globalClassFields bound (Set.union alive propVars) false base
    staged = Array.mapWithIndex (\i (Prop k v) ->
      let laterVars = Array.foldl (\acc (Prop _ sv) -> Set.union acc (freeVariables sv)) (Set.insert baseVarName alive) (Array.drop (i + 1) props)
          vCode = emitExpr renames valueEnums currentMod allZeroArity reuseContext (argLoopContext mbLoop) aritiesMap globalClassFields bound laterVars false v
          vTy = inferTypeExpr currentMod aritiesMap globalClassFields bound v
          boxed = boxUnbox renames valueEnums globalClassFields currentMod Any vTy vCode
      in { bind: "let __du_" <> show i <> " = " <> boxed <> ";", set: baseVarName <> " = " <> baseVarName <> ".__purust_set_field(" <> show k <> ", __du_" <> show i <> ");" }
    ) props
  in "{\n    let mut " <> baseVarName <> " = " <> baseStr <> ";\n    " <> String.joinWith "\n    " (map _.bind staged <> map _.set staged) <> "\n    " <> baseVarName <> "\n}"

tryEmitUrecUpdateArm :: ExprCtx -> NeutralExpr -> Array (Prop NeutralExpr) -> Maybe String
tryEmitUrecUpdateArm { emitExpr, renames, valueEnums, currentMod, allZeroArity, reuseContext, boxCtx, mbLoop, aritiesMap, globalClassFields, bound, alive } base props =
  case reuseContext.targetUnboxedRet, localVarName base >>= \nm -> map (Tuple nm) (Map.lookup nm reuseContext.unboxedRecStateVars) of
    Just (UnboxedRecord targetFs), Just (Tuple baseNm rs)
      | Array.length targetFs == Array.length rs.fields
      , Array.all (\(Tuple (Tuple k _) f) -> k == f.prop) (Array.zip targetFs rs.fields)
      , Array.all (\(Prop k _) -> Array.any (\f -> f.prop == k) rs.fields) props ->
          let baseAlive = Set.member baseNm alive
              stagedProps = Array.mapWithIndex (\i (Prop k v) ->
                let fTy = fromMaybe Any (map _.ty (Array.find (\x -> x.prop == k) rs.fields))
                    movable = computeMovableRecFields baseNm baseAlive props i
                    propReuse = boxCtx { unboxedRecStateVars = Map.insert baseNm (rs { movableFields = movable }) boxCtx.unboxedRecStateVars }
                    laterVars = Array.foldl (\acc (Prop _ sv) -> Set.union acc (freeVariables sv)) alive (Array.drop (i + 1) props)
                    raw = emitExpr renames valueEnums currentMod allZeroArity propReuse (argLoopContext mbLoop) aritiesMap globalClassFields bound laterVars false v
                    vTy = inferTypeExpr currentMod aritiesMap globalClassFields bound v
                    conv = boxUnbox renames valueEnums globalClassFields currentMod fTy vTy raw
                    tmp = "__urec_upd_" <> show i
                in Tuple k { decl: "let " <> tmp <> " = " <> conv <> ";", var: tmp }
              ) props
              updMap = Map.fromFoldable stagedProps
              decls = String.joinWith " " (map (\(Tuple _ s) -> s.decl) stagedProps)
              outItems = map (\f -> case Map.lookup f.prop updMap of
                Just s -> s.var
                Nothing -> if baseAlive && not (copyScalarType valueEnums currentMod f.ty) then f.varName <> ".clone()" else f.varName
              ) rs.fields
          in Just ("{ " <> decls <> " (" <> String.joinWith ", " outItems <> ") }")
    _, _ -> case reuseContext.targetUnboxedRet, localVarName base >>= \nm -> Map.lookup nm reuseContext.directRecPtrVars of
      Just (UnboxedClosedRecord sn), Just dr
        | dr.structName == sn
        , Array.all (\(Prop k _) -> Set.member k dr.fieldSet) props ->
            let staged = Array.mapWithIndex (\i (Prop k v) ->
                  let mbFk = lookupRecordFieldKind reuseContext.typedRecordLayouts sn k
                      tTy = case mbFk of
                        Just fk -> fieldKindExprType fk
                        Nothing -> Any
                      laterVars = Array.foldl (\acc (Prop _ sv) -> Set.union acc (freeVariables sv)) alive (Array.drop (i + 1) props)
                      raw = emitExpr renames valueEnums currentMod allZeroArity boxCtx (argLoopContext mbLoop) aritiesMap globalClassFields bound laterVars false v
                      vTy = inferTypeExpr currentMod aritiesMap globalClassFields bound v
                      conv = boxUnbox renames valueEnums globalClassFields currentMod tTy vTy raw
                      tmp = "__cr_upd_" <> show i
                      fIdent = recordFieldIdent renames k
                  in { decl: "let " <> tmp <> " = " <> conv <> ";", stmt: emitRecordFieldMut mbFk "__cr_out" fIdent tTy tmp }
                ) props
            in Just ("{ " <> String.joinWith " " (map _.decl staged) <> " let mut __cr_out = *" <> dr.ptrVar <> "; " <> String.joinWith " " (map _.stmt staged) <> " __cr_out }")
      _, _ -> Nothing

emitNormalUpdateArm :: ExprCtx -> NeutralExpr -> Array (Prop NeutralExpr) -> String
emitNormalUpdateArm { emitExpr, renames, valueEnums, currentMod, allZeroArity, reuseContext, mbLoop, aritiesMap, globalClassFields, bound, alive } base props =
    let
      propsArr = props
      baseVars = freeVariables base
      propVars = Array.foldl (\acc (Prop _ v) -> Set.union acc (freeVariables v)) Set.empty propsArr
      usedInUpdate = Set.union baseVars (Set.union propVars (Array.foldl (\acc (Prop _ v) -> Set.union acc (boundNames v)) Set.empty propsArr))
      baseVarName = freshBaseVar usedInUpdate
      operandType operand = codegenExprTypeWithValueEnums valueEnums currentMod false
        (inferTypeExpr currentMod aritiesMap globalClassFields bound operand)
      baseTy = inferTypeExpr currentMod aritiesMap globalClassFields bound base
      -- A local read has no evaluation to defer. Keep it alive while evaluating
      -- every RHS in order, then move it at last use. Retained aliases in those
      -- RHS values still make the ordinary setters take their copying path.
      moveAfterProps = case unwrapType baseTy of
        Record (Row _ (Just _)) -> false
        _ ->
          isUnconvertedLocal operandType base && operandType base == "crate::UnknownType"
            && fromMaybe true (map (\nm -> not (Set.member nm reuseContext.borrowedRefValVars)) (localVarName base))
            && Set.isEmpty (Set.intersection baseVars alive)
            && not (Set.isEmpty (Set.intersection baseVars propVars))
      mbClosedRec = closedRecordStruct reuseContext.typedRecordLayouts renames reuseContext.knownRecordShapes baseTy
      -- Flatten replacements in source order before detaching any level. The
      -- source root remains alive throughout, including inside opaque callbacks.
      plan = recordUpdate baseTy operandType
        (\root -> isUnconvertedLocal operandType root && freeVariables root == baseVars) propsArr
      isFlatDirectClosed = case mbClosedRec, plan of
        Just rec, RecordUpdate reps ->
          Array.all (\(Prop k rep) -> case rep of
            RecordValue _ -> Set.member k rec.fieldSet
            RecordChild _ -> false) reps
        _, _ -> false
      childName depth = "_record_child" <> if depth == 0 then "" else "_" <> show depth
      valueName depth i = (if depth == 0 then "_record" else childName (depth - 1)) <> "_update_" <> show i
      stagedValues depth (RecordUpdate replacements) = Array.concat (Array.mapWithIndex (\i (Prop _ replacement) ->
        case replacement of
          RecordValue value -> [Tuple (valueName depth i) value]
          RecordChild child -> stagedValues (depth + 1) child) replacements)
      staged = stagedValues 0 plan
      -- When the dead record root is moved and an overwritten non-scalar field
      -- (e.g. a Map/Set/Array/Record) is only read via field projections in the
      -- RHS values, detach that field from `_base` first so its last RHS use
      -- observes strong_count == 1 and reuses/mutates in place (Perceus).
      detachPlan = case moveAfterProps, baseTy, localVarName base, plan of
        true, Record (Row rowFields Nothing), Just baseNm, RecordUpdate topReps ->
          let isScalarFieldTy t = case unwrapType t of
                Int -> true
                Number -> true
                Boolean -> true
                Char -> true
                Unit -> true
                _ -> false
              detachCandidates = Set.fromFoldable $ Array.mapMaybe (\(Prop k rep) -> case rep of
                RecordValue _ ->
                  case Array.find (\(Tuple fk _) -> fk == k) rowFields of
                    Just (Tuple _ ft) | isScalarFieldTy ft -> Nothing
                    _ -> Just k
                RecordChild _ -> Nothing) topReps
          in if Set.isEmpty detachCandidates then Nothing
             else case traverse (\(Tuple n v) -> map (\r -> { name: n, expr: r.expr, detached: r.detached }) (rewriteDeadRecordBaseAccesses renames baseNm detachCandidates v)) staged of
               Just rwItems ->
                 let detachedKeys = Array.foldl (\acc r -> Set.union acc r.detached) Set.empty rwItems
                     detachedList = Array.fromFoldable detachedKeys
                     detachedVarNames = map (\k -> "__purust_upd_" <> fieldBase renames k) detachedList
                     allBoundInStaged = Array.foldl (\acc (Tuple _ v) -> Set.union acc (boundNames v)) Set.empty staged
                     hygienic = not (Array.null detachedList)
                       && not (Set.member "_base" baseVars)
                       && not (Set.member "_base" propVars)
                       && not (Set.member "_base" allBoundInStaged)
                       && Array.all (\vn -> not (Set.member vn baseVars) && not (Set.member vn propVars) && not (Set.member vn allBoundInStaged)) detachedVarNames
                 in if hygienic then
                      Just { detachedList, detachedVarNames, rewrittenStaged: map (\r -> Tuple r.name r.expr) rwItems }
                    else Nothing
               Nothing -> Nothing
        _, _, _, _ -> Nothing
      boxedValueWith ctx curBound aliveForValue v =
        let valCode = emitExpr renames valueEnums currentMod allZeroArity ctx (argLoopContext mbLoop) aritiesMap globalClassFields curBound aliveForValue false v
            valTy = inferTypeExpr currentMod aritiesMap globalClassFields curBound v
        in boxUnbox renames valueEnums globalClassFields currentMod Any valTy valCode
      stagedValueWith ctx curBound aliveForValue targetTy v =
        let valCode = emitExpr renames valueEnums currentMod allZeroArity ctx (argLoopContext mbLoop) aritiesMap globalClassFields curBound aliveForValue false v
            valTy = inferTypeExpr currentMod aritiesMap globalClassFields curBound v
        in boxUnbox renames valueEnums globalClassFields currentMod targetTy valTy valCode
      boxedValue = boxedValueWith reuseContext bound
      stageValues = moveAfterProps || isFlatDirectClosed
      detachedBoundFor dp =
        let
          lookupDetachedTy k = case unwrapType baseTy of
            Record (Row fs _) -> case Array.find (\(Tuple fk _) -> fk == k) fs of
              Just (Tuple _ ft) -> case unwrapType ft of
                Record (Row _ Nothing) -> ft
                Array el | Record (Row _ Nothing) <- unwrapType el -> ft
                _ -> Any
              Nothing -> Any
            _ -> Any
        in Array.foldl (\b k -> Map.insert ("__purust_upd_" <> fieldBase renames k) (lookupDetachedTy k) b)
             (Map.insert "_base" baseTy bound) dp.detachedList
      stagedTargetTys =
        if not isFlatDirectClosed then []
        else
          let propKeys = case plan of
                RecordUpdate reps -> map (\(Prop k _) -> k) reps
              resolveTarget i curB v = case mbClosedRec, Array.index propKeys i of
                Just rec, Just k -> case lookupRecordFieldKind reuseContext.typedRecordLayouts rec.structName k of
                  Just fk -> fieldKindExprType fk
                  Nothing ->
                    let vt = inferTypeExpr currentMod aritiesMap globalClassFields curB v
                    in if isUnboxedRecordScalarTy vt then unwrapType vt else Any
                _, _ ->
                  let vt = inferTypeExpr currentMod aritiesMap globalClassFields curB v
                  in if isUnboxedRecordScalarTy vt then unwrapType vt else Any
          in case detachPlan of
            Just dp ->
              let stagedBound = detachedBoundFor dp
              in Array.mapWithIndex (\i (Tuple _ v) -> resolveTarget i stagedBound v) dp.rewrittenStaged
            Nothing ->
              Array.mapWithIndex (\i (Tuple _ v) -> resolveTarget i bound v) staged
      propsCode = case detachPlan of
        Just dp ->
          let stagedBound = detachedBoundFor dp
              detachedPayloadTys = case unwrapType baseTy of
                Record (Row fs _) ->
                  Array.foldl (\m k -> case Array.find (\(Tuple fk _) -> fk == k) fs of
                    Just (Tuple _ ft) -> Map.insert ("__purust_upd_" <> fieldBase renames k) ft m
                    Nothing -> m) reuseContext.knownValPayloadTys dp.detachedList
                _ -> reuseContext.knownValPayloadTys
              stagedReuse = (shadowReuseVars (Array.cons "_base" dp.detachedVarNames) reuseContext) { knownValPayloadTys = detachedPayloadTys }
              detachedSet = Set.fromFoldable dp.detachedVarNames
              isDirectDetachedUpdate v = case stripCodegenWrappers v of
                NeutralExpr (Update uBase _) -> case localVarName uBase of
                  Just uNm -> Set.member uNm detachedSet
                  Nothing -> false
                _ -> false
              indexed = Array.mapWithIndex (\i pair -> { idx: i, pair }) dp.rewrittenStaged
              -- Evaluate pure readers of a detached field before direct in-place
              -- updates of that detached field so the updater is the last use.
              evalItems =
                let readers = Array.filter (\x -> not (isDirectDetachedUpdate (snd x.pair))) indexed
                    updaters = Array.filter (\x -> isDirectDetachedUpdate (snd x.pair)) indexed
                in if Array.null readers || Array.null updaters then indexed else readers <> updaters
          in Array.mapWithIndex (\pos item ->
            let Tuple name v = item.pair
                restExprs = map (\x -> snd x.pair) (Array.drop (pos + 1) evalItems)
                laterVars = Array.foldl (\acc sv -> Set.union acc (freeVariables sv))
                  (Set.insert "_base" alive) restExprs
                disjointTup = disjointTupleMoveVars valueEnums currentMod stagedReuse.unboxedVars (Set.insert "_base" alive) v restExprs
                tTy = fromMaybe Any (Array.index stagedTargetTys item.idx)
            in "let " <> name <> " = " <> stagedValueWith stagedReuse stagedBound (Set.difference laterVars disjointTup) tTy v <> ";") evalItems
        Nothing -> if stageValues then Array.mapWithIndex (\i (Tuple name v) ->
          let laterBase = if moveAfterProps then Set.union baseVars alive else alive
              restExprs = map snd (Array.drop (i + 1) staged)
              laterVars = Array.foldl (\acc sv -> Set.union acc (freeVariables sv))
                laterBase restExprs
              disjointTup = disjointTupleMoveVars valueEnums currentMod reuseContext.unboxedVars laterBase v restExprs
              tTy = fromMaybe Any (Array.index stagedTargetTys i)
          in "let " <> name <> " = " <> stagedValueWith reuseContext bound (Set.difference laterVars disjointTup) tTy v <> ";") staged
          else Array.mapWithIndex (\i (Prop k v) ->
            let restExprs = map (\(Prop _ sv) -> sv) (Array.drop (i + 1) propsArr)
                laterVars = Array.foldl (\acc sv -> Set.union acc (freeVariables sv)) alive restExprs
                disjointTup = disjointTupleMoveVars valueEnums currentMod reuseContext.unboxedVars alive v restExprs
            in baseVarName <> ".set_" <> fieldBase renames k <> "(" <> boxedValue (Set.difference laterVars disjointTup) v <> ");") propsArr
      aliveForBase = if moveAfterProps then alive else Set.union alive propVars
      baseRaw = emitExpr renames valueEnums currentMod allZeroArity reuseContext (argLoopContext mbLoop) aritiesMap globalClassFields bound aliveForBase false base
      baseCode = "    let mut " <> baseVarName <> " = " <> (if maybe false (\nm -> Set.member nm reuseContext.borrowedRefValVars) (localVarName base) then "(" <> baseRaw <> ").clone()" else baseRaw) <> ";\n"
      detachCode = case detachPlan of
        Just dp ->
          let directDetach = case mbClosedRec of
                Just rec | Array.all (\k -> Set.member k rec.fieldSet) dp.detachedList ->
                  let lhs = case dp.detachedList of
                        [ k ] -> "let mut __purust_upd_" <> fieldBase renames k
                        ks -> "let (" <> String.joinWith ", " (map (\k -> "mut __purust_upd_" <> fieldBase renames k) ks) <> ")"
                      fastExprs = map (\k -> case lookupRecordFieldKind reuseContext.typedRecordLayouts rec.structName k of
                        Just fk -> fieldKindBoxExpr fk ("__rm." <> recordFieldIdent renames k)
                        Nothing -> "__rm." <> recordFieldIdent renames k <> ".take().unwrap()") dp.detachedList
                      fastBody = case fastExprs of
                        [ e0 ] -> e0
                        es -> "(" <> String.joinWith ", " es <> ")"
                      slowBinds = Array.mapWithIndex (\i k ->
                        let fk = fieldBase renames k
                        in "let __d" <> show i <> " = _base.get_" <> fk <> "(); _base.set_" <> fk <> "(purust_core::Value::Unit);") dp.detachedList
                      slowRet = case dp.detachedList of
                        [ _ ] -> "__d0"
                        ks -> "(" <> String.joinWith ", " (Array.mapWithIndex (\i _ -> "__d" <> show i) ks) <> ")"
                  in Just ("    " <> lhs <> " = if let purust_core::Value::" <> rec.structName <> "(ref mut __rr) = _base { let __rm = purust_core::RecordSlot::rec_make_mut(__rr); " <> fastBody <> " } else { " <> String.joinWith " " slowBinds <> " " <> slowRet <> " };\n")
                _ -> Nothing
          in case directDetach of
            Just dd -> dd
            Nothing ->
              let stmts = Array.concatMap (\k ->
                    let fk = fieldBase renames k
                        vn = "__purust_upd_" <> fk
                    in [ "let mut " <> vn <> " = _base.get_" <> fk <> "();", "_base.set_" <> fk <> "(purust_core::Value::Unit);" ]) dp.detachedList
              in "    " <> String.joinWith "\n    " stmts <> "\n"
        Nothing -> ""
      valuesCode = "    " <> String.joinWith "\n    " propsCode <> "\n"
      -- One child per level makes depth-based temporary names unambiguous.
      -- Detach outside-in, restore inside-out; make_mut copies shared versions.
      setters depth parent (RecordUpdate replacements) = String.joinWith "\n    "
        (Array.mapWithIndex (\i (Prop k replacement) ->
          let setter = parent <> ".set_" <> fieldBase renames k
          in case replacement of
            RecordValue _ -> setter <> "(" <> valueName depth i <> ");"
            RecordChild child ->
              "let mut " <> childName depth <> " = " <> parent <> ".get_" <> fieldBase renames k <> "();\n    " <>
              setter <> "(purust_core::Value::Unit);\n    " <>
              setters (depth + 1) (childName depth) child <>
              "\n    " <> setter <> "(" <> childName depth <> ");") replacements)
      topSettersCode = case mbClosedRec, plan of
        Just rec, RecordUpdate reps | isFlatDirectClosed ->
          let detachedSet = case detachPlan of
                Just dp -> Set.fromFoldable dp.detachedList
                Nothing -> Set.empty
              fastAssigns = Array.mapWithIndex (\i (Prop k _) ->
                let tTy = fromMaybe Any (Array.index stagedTargetTys i)
                    mFk = lookupRecordFieldKind reuseContext.typedRecordLayouts rec.structName k
                in if isNothing mFk && Set.member k detachedSet then
                     "std::mem::forget(std::mem::replace(&mut __rm." <> recordFieldIdent renames k <> ", std::option::Option::Some(" <> boxUnbox renames valueEnums globalClassFields currentMod Any tTy (valueName 0 i) <> ")));"
                   else
                     emitRecordFieldMut mFk "__rm" (recordFieldIdent renames k) tTy (valueName 0 i)) reps
              slowAssigns = Array.mapWithIndex (\i (Prop k _) ->
                let tTy = fromMaybe Any (Array.index stagedTargetTys i)
                in baseVarName <> ".set_" <> fieldBase renames k <> "(" <> boxUnbox renames valueEnums globalClassFields currentMod Any tTy (valueName 0 i) <> ");") reps
          in "if let purust_core::Value::" <> rec.structName <> "(ref mut __rr) = " <> baseVarName <> " {\n        let __rm = purust_core::RecordSlot::rec_make_mut(__rr);\n        " <>
             String.joinWith "\n        " fastAssigns <>
             "\n    } else {\n        " <>
             String.joinWith "\n        " slowAssigns <>
             "\n    }"
        _, _ -> setters 0 baseVarName plan
      normalResult =
        "{\n" <>
        (case detachPlan of
          Just _ -> baseCode <> detachCode <> valuesCode <> "    " <> topSettersCode <> "\n"
          Nothing ->
            if moveAfterProps then valuesCode <> baseCode <> "    " <> topSettersCode <> "\n"
            else if isFlatDirectClosed then baseCode <> valuesCode <> "    " <> topSettersCode <> "\n"
            else baseCode <> valuesCode) <>
        "    " <> baseVarName <> "\n" <>
        "}"
      -- Direct in-place single-pass mutation for dead closed-record updates
      -- (depth 1 or nested single-field chains like `r { a = r.a { b = ... } }`)
      -- when all leaf updates target unboxed scalar fields or do not read the
      -- overwritten non-scalar field for Perceus reuse.
      onlyDirectRecPropReads :: String -> Set.Set String -> NeutralExpr -> Boolean
      onlyDirectRecPropReads targetVar fSet = go
        where
        go e =
          if not (Set.member targetVar (freeVariables e)) then true
          else case stripCodegenWrappers e of
            NeutralExpr (Accessor b (GetProp k)) | localVarName b == Just targetVar -> Set.member k fSet
            NeutralExpr (Local _ _) | localVarName e == Just targetVar -> false
            NeutralExpr (Abs _ _) -> false
            NeutralExpr (UncurriedAbs _ _) -> false
            NeutralExpr (UncurriedEffectAbs _ _) -> false
            NeutralExpr (LetRec _ _ _) -> false
            NeutralExpr (Let mbId lvl rhs body) ->
              go rhs && (localIdentOf mbId lvl == targetVar || go body)
            _ -> Array.all go (exprChildren e)
      nestedInPlaceMb = case moveAfterProps, localVarName base, mbClosedRec of
        true, Just baseNm, Just rec0 ->
          let
            peelChain steps seenVars curVar curTy curRec curProps =
              case curProps of
                [ Prop k v ]
                  | Set.member k curRec.fieldSet
                  , isNothing (lookupRecordFieldKind reuseContext.typedRecordLayouts curRec.structName k)
                  , Just childTy <- (case unwrapType curTy of
                      Record (Row fs _) -> map snd (Array.find (\(Tuple fk _) -> fk == k) fs)
                      _ -> Nothing)
                  , Just childRec <- closedRecordStruct reuseContext.typedRecordLayouts renames reuseContext.knownRecordShapes childTy
                  , childVar <- "__purust_upd_" <> fieldBase renames k
                  , not (Set.member childVar seenVars)
                  , not (Set.member childVar (boundNames v))
                  , not (Set.member childVar (freeVariables v))
                  , Just rw <- rewriteDeadRecordBaseAccesses renames curVar (Set.singleton k) v
                  , Set.member k rw.detached
                  , not (Set.member curVar (freeVariables rw.expr))
                  , NeutralExpr (Update innerBase innerProps) <- stripCodegenWrappers rw.expr
                  , localVarName innerBase == Just childVar
                  , not (Array.null innerProps) ->
                      peelChain (Array.snoc steps { rec: curRec, key: k }) (Set.insert childVar seenVars) childVar childTy childRec innerProps
                _ ->
                  let allInRec = Array.all (\(Prop k _) -> Set.member k curRec.fieldSet) curProps
                      allUnique = Array.length (Array.nub (map (\(Prop k _) -> k) curProps)) == Array.length curProps
                      allSafeFields = Array.all (\(Prop k v) ->
                        isJust (lookupRecordFieldKind reuseContext.typedRecordLayouts curRec.structName k)
                          || isUnboxedRecordScalarTy (inferTypeExpr currentMod aritiesMap globalClassFields (Map.insert curVar curTy bound) v)
                          || not (Set.member curVar (freeVariables v))
                      ) curProps
                      allDirectReads = Array.all (\(Prop _ v) -> onlyDirectRecPropReads curVar curRec.fieldSet v) curProps
                      noOuterCapture = not (Array.null steps) || Array.all (\(Prop _ v) -> Set.member curVar (freeVariables v)) curProps
                  in if allInRec && allUnique && allSafeFields && allDirectReads && noOuterCapture then
                       Just { steps, leafVar: curVar, leafTy: curTy, leafRec: curRec, leafProps: curProps }
                     else Nothing
          in peelChain [] (Set.fromFoldable [ baseVarName, baseNm ]) baseNm baseTy rec0 propsArr
        _, _, _ -> Nothing
    in case nestedInPlaceMb of
      Just np ->
        let
          depth = Array.length np.steps
          leafRm = "__rm" <> show depth
          leafBound = Map.insert np.leafVar np.leafTy bound
          leafFree = Array.foldl (\acc (Prop _ v) -> Set.union acc (freeVariables v)) Set.empty np.leafProps
          -- Keep all outer free variables alive in the fast path so the cold
          -- fallback closure can also reference them without move conflicts.
          outerKeepAlive = Set.delete np.leafVar (Set.union alive (Set.union propVars leafFree))
          leafReuse = (shadowReuseVars [ baseVarName, np.leafVar ] reuseContext)
            { directRecPtrVars = Map.insert np.leafVar { structName: np.leafRec.structName, ptrVar: leafRm, fieldSet: np.leafRec.fieldSet, isMut: true, stSlot: Nothing } reuseContext.directRecPtrVars }
          leafStaged = Array.mapWithIndex (\i (Prop k v) ->
            let mbFk = lookupRecordFieldKind reuseContext.typedRecordLayouts np.leafRec.structName k
                tTy = case mbFk of
                  Just fk -> fieldKindExprType fk
                  Nothing ->
                    let vt = inferTypeExpr currentMod aritiesMap globalClassFields leafBound v
                    in if isUnboxedRecordScalarTy vt then unwrapType vt else Any
                tmp = "_nu_" <> show i
                vCode = stagedValueWith leafReuse leafBound outerKeepAlive tTy v
            in { bind: "let " <> tmp <> " = " <> vCode <> ";"
               , assign: emitRecordFieldMut mbFk leafRm (recordFieldIdent renames k) tTy tmp
               }
          ) np.leafProps
          leafBody =
            String.joinWith "\n" (map _.bind leafStaged) <> "\n" <>
            String.joinWith "\n" (map _.assign leafStaged) <> "\n__nu_ok = true;"
          wrapLevel idx =
            let rr = "__rr" <> show idx
                rm = "__rm" <> show idx
            in if idx == depth then
                 let matExpr = if idx == 0 then baseVarName else "__rm" <> show (idx - 1) <> "." <> recordFieldIdent renames (fromMaybe "" (map _.key (Array.index np.steps (idx - 1))))
                     pat = if idx == 0 then "purust_core::Value::" <> np.leafRec.structName <> "(ref mut " <> rr <> ")"
                           else "std::option::Option::Some(purust_core::Value::" <> np.leafRec.structName <> "(ref mut " <> rr <> "))"
                 in "if let " <> pat <> " = " <> matExpr <> " {\n    let " <> rm <> " = purust_core::RecordSlot::rec_make_mut(" <> rr <> ");\n" <> leafBody <> "\n}"
               else case Array.index np.steps idx of
                 Just st ->
                   let matExpr = if idx == 0 then baseVarName else "__rm" <> show (idx - 1) <> "." <> recordFieldIdent renames (fromMaybe "" (map _.key (Array.index np.steps (idx - 1))))
                       pat = if idx == 0 then "purust_core::Value::" <> st.rec.structName <> "(ref mut " <> rr <> ")"
                             else "std::option::Option::Some(purust_core::Value::" <> st.rec.structName <> "(ref mut " <> rr <> "))"
                   in "if let " <> pat <> " = " <> matExpr <> " {\n    let " <> rm <> " = purust_core::RecordSlot::rec_make_mut(" <> rr <> ");\n" <> wrapLevel (idx + 1) <> "\n}"
                 Nothing -> ""
          -- Re-bind `baseNm` to `baseVarName` inside the cold fallback so it is
          -- moved into `cold_call` only when the dynamic tag fails to match.
          fallbackExpr = case localVarName base of
            Just baseNm -> "let mut " <> baseNm <> " = " <> baseVarName <> "; " <> normalResult
            Nothing -> normalResult
        in "{\n    let mut " <> baseVarName <> " = " <> emitExpr renames valueEnums currentMod allZeroArity reuseContext (argLoopContext mbLoop) aritiesMap globalClassFields bound alive false base <> ";\n    let mut __nu_ok = false;\n    " <> wrapLevel 0 <> "\n    if !__nu_ok {\n        " <> baseVarName <> " = purust_core::cold_call(|| { " <> fallbackExpr <> " });\n    }\n    " <> baseVarName <> "\n}"
      Nothing -> normalResult
