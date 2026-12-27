-- | Record update arm for expression emission (unboxed record state and in-place reuse).
module Purust.CodeGen.Expr.Update
  ( emitUpdateArm
  , tryEmitInPlaceSlotUpdate
  ) where

import Prelude
import PureScript.Backend.Optimizer.Semantics (NeutralExpr(..))
import PureScript.Backend.Optimizer.Syntax (BackendAccessor(..), BackendSyntax(..))
import Purust.Analysis.RecordUpdates (RecordUpdate(..), RecordReplacement(..), recordUpdate)
import Purust.Analysis.RecordLayouts (RecordFieldKind(..), RecordRefFieldKind(..), fieldKindBoxExpr, fieldKindExprType, fieldKindMatchesType, fieldKindStoreExpr, fieldKindStoreFromValue, isAllCopyRecord, isInlineCopyRecord, lookupRecordFieldKind, lookupRecordRefFieldKind, refFieldBoxExpr, refFieldClearStmt, refFieldStoreFromValue, refFieldTakeBoxExpr)
import PureScript.Backend.Optimizer.CoreFn (ExprType(..), Prop(..))
import Data.String as String
import Data.Array as Array
import Data.Traversable (traverse)
import Data.Tuple (Tuple(..), snd)
import Data.Set as Set
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe, isJust, isNothing, maybe)
import Purust.CodeGen.Types (UnboxedRetKind(..), ExprCtx)
import Purust.CodeGen.TypeRepr (boundNames, boxUnbox, boxUnboxedRet, closedRecordStruct, codegenExprTypeWithValueEnums, emitRecordFieldMutWithRef, exprChildren, fieldBase, freeVariables, isUnboxedRecordScalarTy, localIdentOf, localVarName, recordFieldIdent, stripCodegenWrappers, unwrapType)
import Purust.CodeGen.Ir.Core (inferTypeExpr, isUnconvertedLocal, shadowReuseVars, unboxRet)
import Purust.CodeGen.Ir.Analysis (argLoopContext, copyScalarType, disjointTupleMoveVars)
import Purust.CodeGen.Ir.Simplify (rewriteDeadRecordBaseAccesses, rewriteDeadRecordBaseAccessesWith)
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
                      mbRk = lookupRecordRefFieldKind reuseContext.typedRecordLayouts np.leafRec.structName k
                      tTy = case mbFk of
                        Just fk -> fieldKindExprType fk
                        Nothing -> case mbRk of
                          Just FieldString -> String
                          Just _ -> Any
                          Nothing ->
                            let vt = inferTypeExpr currentMod aritiesMap globalClassFields leafBound v
                            in if isUnboxedRecordScalarTy vt then unwrapType vt else Any
                      tmp = "_nu_" <> show i
                  in { bind: "let " <> tmp <> " = " <> stagedVal tTy v <> ";"
                     , assign: emitRecordFieldMutWithRef mbFk mbRk leafRm (recordFieldIdent renames k) tTy tmp
                     }
                ) np.leafProps
                leafBody =
                  String.joinWith "\n" (map _.bind leafStaged) <> "\n" <>
                  String.joinWith "\n" (map _.assign leafStaged) <> "\ncontinue;"
                wrapLevel idx =
                  let rm = "__rm" <> show idx
                      prevStep = if idx > 0 then Array.index np.steps (idx - 1) else Nothing
                      matExpr = if idx == 0 then slotExpr else "__rm" <> show (idx - 1) <> "." <> recordFieldIdent renames (fromMaybe "" (map _.key prevStep))
                      mkMutCheck sn = if idx == 0 then "purust_core::" <> sn <> "::make_mut_in_value(" <> matExpr <> ")"
                                      else case prevStep >>= \ps -> lookupRecordRefFieldKind reuseContext.typedRecordLayouts ps.rec.structName ps.key of
                                        Just (FieldBoxedRecord _) -> "(" <> matExpr <> ").as_mut().map(perceus_ptr::PerceusPtr::make_mut)"
                                        _ -> "(" <> matExpr <> ").as_mut().and_then(purust_core::" <> sn <> "::make_mut_in_value)"
                  in if idx == depth then
                       "if let std::option::Option::Some(" <> rm <> ") = " <> mkMutCheck np.leafRec.structName <> " {\n" <> leafBody <> "\n}"
                     else case Array.index np.steps idx of
                       Just st ->
                         "if let std::option::Option::Some(" <> rm <> ") = " <> mkMutCheck st.rec.structName <> " {\n" <> wrapLevel (idx + 1) <> "\n}"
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
      -- The fallback updates a boxed record. Only the completed update
      -- inherits the caller's return representation, never its operands.
      let normalCode = emitNormalUpdateArm (ctx { reuseContext = ctx.boxCtx }) base props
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

freshDetachVar :: Set.Set String -> String -> String
freshDetachVar used fk =
  if not (Set.member base0 used) then base0
  else go 1
  where
  base0 = "__purust_upd_" <> fk
  go n =
    let cand = base0 <> "_" <> show n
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
          in Just ("{ " <> decls <> " (" <> String.joinWith ", " outItems <> (if Array.length outItems == 1 then ",)" else ")") <> " }")
    _, _ -> case reuseContext.targetUnboxedRet, localVarName base >>= \nm -> map (Tuple nm) (Map.lookup nm reuseContext.unboxedVars) of
      Just (UnboxedRecord targetFs), Just (Tuple baseNm (UnboxedRecord srcFs))
        | Array.length targetFs == Array.length srcFs
        , Array.all (\(Tuple (Tuple tk _) (Tuple sk _)) -> tk == sk) (Array.zip targetFs srcFs)
        , Array.all (\(Prop k _) -> Array.any (\(Tuple sk _) -> sk == k) srcFs) props ->
            let baseAlive = Set.member baseNm alive
                updKeys = Set.fromFoldable (map (\(Prop k _) -> k) props)
                needsBaseAfterProps = Array.any (\(Tuple sk _) -> not (Set.member sk updKeys)) srcFs
                stagedProps = Array.mapWithIndex (\i (Prop k v) ->
                  let fTy = fromMaybe Any (map snd (Array.find (\(Tuple tk _) -> tk == k) targetFs))
                      later0 = Array.foldl (\acc (Prop _ sv) -> Set.union acc (freeVariables sv)) alive (Array.drop (i + 1) props)
                      laterVars = if needsBaseAfterProps then Set.insert baseNm later0 else later0
                      raw = emitExpr renames valueEnums currentMod allZeroArity boxCtx (argLoopContext mbLoop) aritiesMap globalClassFields bound laterVars false v
                      vTy = inferTypeExpr currentMod aritiesMap globalClassFields bound v
                      conv = boxUnbox renames valueEnums globalClassFields currentMod fTy vTy raw
                      tmp = "__urec_upd_" <> show i
                  in Tuple k { decl: "let " <> tmp <> " = " <> conv <> ";", var: tmp }
                ) props
                updMap = Map.fromFoldable stagedProps
                decls = String.joinWith " " (map (\(Tuple _ s) -> s.decl) stagedProps)
                outItems = Array.mapWithIndex (\i (Tuple sk sTy) -> case Map.lookup sk updMap of
                  Just s -> s.var
                  Nothing ->
                    let tTy = fromMaybe Any (map snd (Array.index targetFs i))
                        rawField = if baseAlive && not (copyScalarType valueEnums currentMod sTy) then baseNm <> "." <> show i <> ".clone()" else baseNm <> "." <> show i
                    in boxUnbox renames valueEnums globalClassFields currentMod tTy sTy rawField
                ) srcFs
            in Just ("{ " <> decls <> " (" <> String.joinWith ", " outItems <> (if Array.length outItems == 1 then ",)" else ")") <> " }")
      Nothing, Just (Tuple baseNm (UnboxedRecord srcFs))
        | Array.all (\(Prop k _) -> Array.any (\(Tuple sk _) -> sk == k) srcFs) props ->
            let baseAlive = Set.member baseNm alive
                updKeys = Set.fromFoldable (map (\(Prop k _) -> k) props)
                needsBaseAfterProps = Array.any (\(Tuple sk _) -> not (Set.member sk updKeys)) srcFs
                stagedProps = Array.mapWithIndex (\i (Prop k v) ->
                  let fTy = fromMaybe Any (map snd (Array.find (\(Tuple sk _) -> sk == k) srcFs))
                      later0 = Array.foldl (\acc (Prop _ sv) -> Set.union acc (freeVariables sv)) alive (Array.drop (i + 1) props)
                      laterVars = if needsBaseAfterProps then Set.insert baseNm later0 else later0
                      raw = emitExpr renames valueEnums currentMod allZeroArity boxCtx (argLoopContext mbLoop) aritiesMap globalClassFields bound laterVars false v
                      vTy = inferTypeExpr currentMod aritiesMap globalClassFields bound v
                      conv = boxUnbox renames valueEnums globalClassFields currentMod fTy vTy raw
                      tmp = "__urec_upd_" <> show i
                  in Tuple k { decl: "let " <> tmp <> " = " <> conv <> ";", var: tmp }
                ) props
                updMap = Map.fromFoldable stagedProps
                decls = String.joinWith " " (map (\(Tuple _ s) -> s.decl) stagedProps)
                outItems = Array.mapWithIndex (\i (Tuple sk sTy) -> case Map.lookup sk updMap of
                  Just s -> s.var
                  Nothing -> if baseAlive && not (copyScalarType valueEnums currentMod sTy) then baseNm <> "." <> show i <> ".clone()" else baseNm <> "." <> show i
                ) srcFs
                tupExpr = "(" <> String.joinWith ", " outItems <> (if Array.length outItems == 1 then ",)" else ")")
                boxedExpr = boxUnboxedRet reuseContext.typedRecordLayouts renames valueEnums globalClassFields currentMod (UnboxedRecord srcFs) tupExpr
            in Just ("{ " <> decls <> " " <> boxedExpr <> " }")
      _, _ -> case reuseContext.targetUnboxedRet, localVarName base >>= \nm -> map (Tuple nm) (Map.lookup nm reuseContext.directRecPtrVars) of
        mbRet, Just (Tuple baseNm dr)
          | (case mbRet of
              Just (UnboxedClosedRecord sn) -> dr.structName == sn
              Nothing -> true
              _ -> false)
          , Array.all (\(Prop k _) -> Set.member k dr.fieldSet) props ->
              let sn = dr.structName
                  ownedDeadMb = case Map.lookup baseNm reuseContext.ownedDirectRecVars of
                    Just ov | not (Set.member baseNm alive) -> Just ov
                    _ -> Nothing
                  outVar = fromMaybe "__cr_out" ownedDeadMb
                  staged = Array.mapWithIndex (\i (Prop k v) ->
                    let mbFk = lookupRecordFieldKind reuseContext.typedRecordLayouts sn k
                        laterBase = if isJust ownedDeadMb then Set.insert baseNm alive else alive
                        laterVars = Array.foldl (\acc (Prop _ sv) -> Set.union acc (freeVariables sv)) laterBase (Array.drop (i + 1) props)
                        tmp = "__cr_upd_" <> show i
                        fIdent = recordFieldIdent renames k
                    in case mbFk of
                      Just (FieldRecord childSn _ _) ->
                        let raw = emitExpr renames valueEnums currentMod allZeroArity (boxCtx { targetUnboxedRet = Just (UnboxedClosedRecord childSn) }) (argLoopContext mbLoop) aritiesMap globalClassFields bound laterVars false v
                        in { decl: "let " <> tmp <> " = " <> raw <> ";", stmt: outVar <> "." <> fIdent <> " = " <> tmp <> ";" }
                      _ ->
                        let mbRk = lookupRecordRefFieldKind reuseContext.typedRecordLayouts sn k
                            tTy = case mbFk of
                              Just fk -> fieldKindExprType fk
                              Nothing -> case mbRk of
                                Just FieldString -> String
                                _ -> Any
                            raw = emitExpr renames valueEnums currentMod allZeroArity boxCtx (argLoopContext mbLoop) aritiesMap globalClassFields bound laterVars false v
                            vTy = inferTypeExpr currentMod aritiesMap globalClassFields bound v
                            conv = boxUnbox renames valueEnums globalClassFields currentMod tTy vTy raw
                        in { decl: "let " <> tmp <> " = " <> conv <> ";", stmt: emitRecordFieldMutWithRef mbFk mbRk outVar fIdent tTy tmp }
                  ) props
                  initOut = case ownedDeadMb of
                    Just _ -> ""
                    Nothing -> " let mut __cr_out = (*(" <> dr.ptrVar <> ")).clone();"
                  retExpr = case mbRet of
                    Just (UnboxedClosedRecord _) -> outVar
                    _ -> "purust_core::" <> sn <> "::into_value(" <> outVar <> ")"
              in Just ("{ " <> String.joinWith " " (map _.decl staged) <> initOut <> " " <> String.joinWith " " (map _.stmt staged) <> " " <> retExpr <> " }")
        _, _ -> Nothing

emitNormalUpdateArm :: ExprCtx -> NeutralExpr -> Array (Prop NeutralExpr) -> String
emitNormalUpdateArm { emitExpr, renames, valueEnums, currentMod, allZeroArity, reuseContext, mbLoop, aritiesMap, globalClassFields, bound, alive } base props =
    let
      propsArr = props
      baseVars = freeVariables base
      propVars = Array.foldl (\acc (Prop _ v) -> Set.union acc (freeVariables v)) Set.empty propsArr
      usedInUpdate = Set.union baseVars (Set.union propVars (Array.foldl (\acc (Prop _ v) -> Set.union acc (boundNames v)) Set.empty propsArr))
      baseVarName = freshBaseVar (Set.union usedInUpdate alive)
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
            && fromMaybe true (map (\nm -> not (Set.member nm reuseContext.borrowedRefValVars) && not (Map.member nm reuseContext.unboxedVars) && not (Map.member nm reuseContext.directRecPtrVars)) (localVarName base))
            && Set.isEmpty (Set.intersection baseVars alive)
            && not (Set.isEmpty (Set.intersection baseVars propVars))
      mbClosedRec = closedRecordStruct reuseContext.typedRecordLayouts renames reuseContext.knownRecordShapes baseTy
      -- Flatten replacements in source order before detaching any level. The
      -- source root remains alive throughout, including inside opaque callbacks.
      nestedPlan = recordUpdate baseTy operandType
        (\root -> isUnconvertedLocal operandType root && freeVariables root == baseVars) propsArr
      flatPlan = RecordUpdate (map (\(Prop k v) -> Prop k (RecordValue v)) propsArr)
      childName depth = "_record_child" <> if depth == 0 then "" else "_" <> show depth
      valueName depth i = (if depth == 0 then "_record" else childName (depth - 1)) <> "_update_" <> show i
      stagedValues depth (RecordUpdate replacements) = Array.concat (Array.mapWithIndex (\i (Prop _ replacement) ->
        case replacement of
          RecordValue value -> [Tuple (valueName depth i) value]
          RecordChild child -> stagedValues (depth + 1) child) replacements)
      readsBaseInRhs baseNm = go
        where
        go e = case stripCodegenWrappers e of
          NeutralExpr (Update _ ps) -> Array.any (\(Prop _ pv) -> go pv) ps
          _ -> Set.member baseNm (freeVariables e)
      hasChildReadingBase = case localVarName base, nestedPlan of
        Just baseNm, RecordUpdate topReps ->
          Array.any (\(Prop _ rep) -> case rep of
            RecordChild child ->
              Array.any (\(Tuple _ v) -> readsBaseInRhs baseNm v) (stagedValues 1 child)
            RecordValue _ -> false) topReps
        _, _ -> false
      candidatePlan = if hasChildReadingBase then flatPlan else nestedPlan
      candidateStaged = stagedValues 0 candidatePlan
      -- When the dead record root is moved and an overwritten non-scalar field
      -- (e.g. a Map/Set/Array/Record/String) is read via field projections in
      -- the RHS values, detach that field from `baseVarName` first so its last
      -- RHS use observes strong_count == 1 and reuses/mutates in place (Perceus).
      -- When a nested `RecordChild` leaf reads from `baseNm`, evaluating on
      -- `flatPlan` allows every level (`st { inner { buf = f st.inner.buf } }`)
      -- to detach before the RHS runs instead of staging a clone.
      -- Overwritten non-scalar fields that are not read by any RHS are also
      -- cleared upfront so dead aliases (e.g. rollback snapshots) cannot pin
      -- refcounts of other detached fields during RHS evaluation.
      detachPlan = case moveAfterProps, baseTy, localVarName base, candidatePlan of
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
                  if maybe false (\rec -> isJust (lookupRecordFieldKind reuseContext.typedRecordLayouts rec.structName k)) mbClosedRec then Nothing
                  else case Array.find (\(Tuple fk _) -> fk == k) rowFields of
                    Just (Tuple _ ft) | isScalarFieldTy ft -> Nothing
                    _ -> Just k
                RecordChild _ -> Nothing) topReps
              allBoundInStaged = Array.foldl (\acc (Tuple _ v) -> Set.union acc (boundNames v)) Set.empty candidateStaged
              reservedNames = Set.insert baseVarName (Set.union usedInUpdate (Set.union alive allBoundInStaged))
              allocVars = Array.foldl (\st k ->
                let vn = freshDetachVar st.used (fieldBase renames k)
                in { used: Set.insert vn st.used, vars: Map.insert k vn st.vars }
              ) { used: reservedNames, vars: Map.empty } (Array.fromFoldable detachCandidates)
              detachVarMap = allocVars.vars
          in if Set.isEmpty detachCandidates then Nothing
             else case traverse (\(Tuple n v) -> map (\r -> { name: n, expr: r.expr, detached: r.detached }) (rewriteDeadRecordBaseAccessesWith baseNm baseVarName detachVarMap v)) candidateStaged of
               Just rwItems ->
                 let detachedKeys = Array.foldl (\acc r -> Set.union acc r.detached) Set.empty rwItems
                     detachedList = Array.fromFoldable detachedKeys
                     detachedVarNames = map (\k -> fromMaybe ("__purust_upd_" <> fieldBase renames k) (Map.lookup k detachVarMap)) detachedList
                     dropFields = Array.filter (\k ->
                       not (Set.member k detachedKeys)
                         && maybe true (\rec -> isNothing (lookupRecordFieldKind reuseContext.typedRecordLayouts rec.structName k)) mbClosedRec
                     ) (Array.fromFoldable detachCandidates)
                 in if not (Array.null detachedList) || not (Array.null dropFields) then
                      Just { detachedList, detachVarMap, detachedVarNames, dropFields, rewrittenStaged: map (\r -> Tuple r.name r.expr) rwItems }
                    else Nothing
               Nothing -> Nothing
        _, _, _, _ -> Nothing
      plan = if isJust detachPlan then candidatePlan else nestedPlan
      isFlatDirectClosed = case mbClosedRec, plan of
        Just rec, RecordUpdate reps ->
          Array.all (\(Prop k rep) -> case rep of
            RecordValue _ -> Set.member k rec.fieldSet
            RecordChild _ -> false) reps
        _, _ -> false
      staged = if isJust detachPlan then candidateStaged else stagedValues 0 nestedPlan
      detachVarOf dp k = fromMaybe ("__purust_upd_" <> fieldBase renames k) (Map.lookup k dp.detachVarMap)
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
        in Array.foldl (\b k -> Map.insert (detachVarOf dp k) (lookupDetachedTy k) b)
             (Map.insert baseVarName baseTy bound) dp.detachedList
      stagedTargetTys =
        if not isFlatDirectClosed then []
        else
          let propKeys = case plan of
                RecordUpdate reps -> map (\(Prop k _) -> k) reps
              resolveTarget i curB v = case mbClosedRec, Array.index propKeys i of
                Just rec, Just k -> case lookupRecordFieldKind reuseContext.typedRecordLayouts rec.structName k of
                  Just fk -> fieldKindExprType fk
                  Nothing -> case lookupRecordRefFieldKind reuseContext.typedRecordLayouts rec.structName k of
                    Just FieldString -> String
                    Just _ -> Any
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
                    Just (Tuple _ ft) -> Map.insert (detachVarOf dp k) ft m
                    Nothing -> m) reuseContext.knownValPayloadTys dp.detachedList
                _ -> reuseContext.knownValPayloadTys
              stagedReuse = (shadowReuseVars (Array.cons baseVarName dp.detachedVarNames) reuseContext) { knownValPayloadTys = detachedPayloadTys }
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
                  (Set.insert baseVarName alive) restExprs
                disjointTup = disjointTupleMoveVars valueEnums currentMod stagedReuse.unboxedVars (Set.insert baseVarName alive) v restExprs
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
      sharedRebuildRec = case mbClosedRec, plan of
        Just rec, RecordUpdate reps
          | isFlatDirectClosed
          , allFields <- Array.fromFoldable rec.fieldSet
          , Array.length allFields <= 12
          , not (isInlineCopyRecord reuseContext.typedRecordLayouts rec.structName allFields)
          , not (isAllCopyRecord reuseContext.typedRecordLayouts rec.structName allFields) ->
              let updatedIdxMap = Map.fromFoldable (Array.mapWithIndex (\i (Prop k _) -> Tuple k i) reps)
                  hasNonScalarUpdate = Array.any (\(Prop k _) -> isNothing (lookupRecordFieldKind reuseContext.typedRecordLayouts rec.structName k)) reps
                  mkFieldInit k =
                    let fIdent = recordFieldIdent renames k
                        mFk = lookupRecordFieldKind reuseContext.typedRecordLayouts rec.structName k
                        mRk = lookupRecordRefFieldKind reuseContext.typedRecordLayouts rec.structName k
                    in case Map.lookup k updatedIdxMap of
                      Just i ->
                        let tTy = fromMaybe Any (Array.index stagedTargetTys i)
                            vExpr = valueName 0 i
                        in case mFk of
                          Just fk ->
                            fIdent <> ": " <> (if fieldKindMatchesType fk tTy then fieldKindStoreExpr fk vExpr else fieldKindStoreFromValue fk vExpr)
                          Nothing -> case mRk of
                            Just FieldString ->
                              fIdent <> ": " <> (if unwrapType tTy == String then vExpr else "(" <> boxUnbox renames valueEnums globalClassFields currentMod Any tTy vExpr <> ").into_purs_string()")
                            Just rk ->
                              fIdent <> ": " <> refFieldStoreFromValue rk (boxUnbox renames valueEnums globalClassFields currentMod Any tTy vExpr)
                            Nothing ->
                              fIdent <> ": std::option::Option::Some(" <> boxUnbox renames valueEnums globalClassFields currentMod Any tTy vExpr <> ")"
                      Nothing -> case mFk of
                        Just _ -> fIdent <> ": __ro." <> fIdent
                        Nothing -> fIdent <> ": __ro." <> fIdent <> ".clone()"
                  rebuildExpr =
                    "purust_core::" <> rec.structName <> "::into_value(purust_core::" <> rec.structName <> " { " <>
                    String.joinWith ", " (map mkFieldInit allFields) <>
                    " })"
              in if hasNonScalarUpdate then Just { rec, rebuildExpr } else Nothing
        _, _ -> Nothing
      useSharedDetach = case detachPlan, sharedRebuildRec of
        Just dp, Just sr ->
          Array.all (\k -> Set.member k sr.rec.fieldSet) dp.detachedList
            && Array.all (\k -> Set.member k sr.rec.fieldSet) dp.dropFields
        _, _ -> false
      detachCode = case detachPlan of
        Just dp ->
          let directDetach = case mbClosedRec of
                Just rec
                  | Array.all (\k -> Set.member k rec.fieldSet) dp.detachedList
                  , Array.all (\k -> Set.member k rec.fieldSet) dp.dropFields ->
                      let fastDrops = map (\k -> case lookupRecordRefFieldKind reuseContext.typedRecordLayouts rec.structName k of
                            Just rk -> refFieldClearStmt rk ("__rm." <> recordFieldIdent renames k)
                            Nothing -> "__rm." <> recordFieldIdent renames k <> " = std::option::Option::None;") dp.dropFields
                          slowDrops = map (\k -> baseVarName <> ".__purust_dyn_set_slow(" <> show k <> ", purust_core::Value::Unit);") dp.dropFields
                          fastDropPrefix = if Array.null fastDrops then "" else String.joinWith " " fastDrops <> " "
                          slowDropPrefix = if Array.null slowDrops then "" else String.joinWith " " slowDrops <> " "
                      in if Array.null dp.detachedList then
                           if useSharedDetach then
                             Just ("    let mut __purust_rec_shared = false;\n    match purust_core::" <> rec.structName <> "::try_unique_mut_in_value(&mut " <> baseVarName <> ") { std::option::Option::Some(std::result::Result::Ok(__rm)) => { " <> String.joinWith " " fastDrops <> " }, std::option::Option::Some(std::result::Result::Err(_)) => { __purust_rec_shared = true; }, std::option::Option::None => { " <> String.joinWith " " slowDrops <> " } }\n")
                           else
                             Just ("    if let std::option::Option::Some(__rm) = purust_core::" <> rec.structName <> "::make_mut_in_value(&mut " <> baseVarName <> ") { " <> String.joinWith " " fastDrops <> " } else { " <> String.joinWith " " slowDrops <> " }\n")
                         else
                           let lhs = case dp.detachedList of
                                 [ k ] -> "let mut " <> detachVarOf dp k
                                 ks -> "let (" <> String.joinWith ", " (map (\k -> "mut " <> detachVarOf dp k) ks) <> ")"
                               fastExprs = map (\k -> case lookupRecordFieldKind reuseContext.typedRecordLayouts rec.structName k of
                                 Just fk -> fieldKindBoxExpr fk ("__rm." <> recordFieldIdent renames k)
                                 Nothing -> case lookupRecordRefFieldKind reuseContext.typedRecordLayouts rec.structName k of
                                   Just rk -> refFieldTakeBoxExpr rk ("__rm." <> recordFieldIdent renames k)
                                   Nothing -> "__rm." <> recordFieldIdent renames k <> ".take().unwrap()") dp.detachedList
                               fastBody = case fastExprs of
                                 [ e0 ] -> e0
                                 es -> "(" <> String.joinWith ", " es <> ")"
                               sharedExprs = map (\k -> case lookupRecordFieldKind reuseContext.typedRecordLayouts rec.structName k of
                                 Just fk -> fieldKindBoxExpr fk ("__ro." <> recordFieldIdent renames k)
                                 Nothing -> case lookupRecordRefFieldKind reuseContext.typedRecordLayouts rec.structName k of
                                   Just rk -> refFieldBoxExpr rk ("__ro." <> recordFieldIdent renames k)
                                   Nothing -> "__ro." <> recordFieldIdent renames k <> ".as_ref().unwrap().clone()") dp.detachedList
                               sharedBody = case sharedExprs of
                                 [ e0 ] -> e0
                                 es -> "(" <> String.joinWith ", " es <> ")"
                               slowBinds = Array.mapWithIndex (\i k ->
                                 "let __d" <> show i <> " = " <> baseVarName <> ".__purust_dyn_get_slow(" <> show k <> "); " <> baseVarName <> ".__purust_dyn_set_slow(" <> show k <> ", purust_core::Value::Unit);") dp.detachedList
                               slowRet = case dp.detachedList of
                                 [ _ ] -> "__d0"
                                 ks -> "(" <> String.joinWith ", " (Array.mapWithIndex (\i _ -> "__d" <> show i) ks) <> ")"
                           in if useSharedDetach then
                                Just ("    let mut __purust_rec_shared = false;\n    " <> lhs <> " = match purust_core::" <> rec.structName <> "::try_unique_mut_in_value(&mut " <> baseVarName <> ") { std::option::Option::Some(std::result::Result::Ok(__rm)) => { " <> fastDropPrefix <> fastBody <> " }, std::option::Option::Some(std::result::Result::Err(__ro)) => { __purust_rec_shared = true; " <> sharedBody <> " }, std::option::Option::None => { " <> slowDropPrefix <> String.joinWith " " slowBinds <> " " <> slowRet <> " } };\n")
                              else
                                Just ("    " <> lhs <> " = if let std::option::Option::Some(__rm) = purust_core::" <> rec.structName <> "::make_mut_in_value(&mut " <> baseVarName <> ") { " <> fastDropPrefix <> fastBody <> " } else { " <> slowDropPrefix <> String.joinWith " " slowBinds <> " " <> slowRet <> " };\n")
                _ -> Nothing
          in case directDetach of
            Just dd -> dd
            Nothing ->
              let dropStmts = map (\k -> baseVarName <> ".set_" <> fieldBase renames k <> "(purust_core::Value::Unit);") dp.dropFields
                  detachStmts = Array.concatMap (\k ->
                    let fk = fieldBase renames k
                        vn = detachVarOf dp k
                    in [ "let mut " <> vn <> " = " <> baseVarName <> ".get_" <> fk <> "();", baseVarName <> ".set_" <> fk <> "(purust_core::Value::Unit);" ]) dp.detachedList
              in "    " <> String.joinWith "\n    " (dropStmts <> detachStmts) <> "\n"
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
          let clearedSet = case detachPlan of
                Just dp -> Set.union (Set.fromFoldable dp.detachedList) (Set.fromFoldable dp.dropFields)
                Nothing -> Set.empty
              fastAssigns = Array.mapWithIndex (\i (Prop k _) ->
                let tTy = fromMaybe Any (Array.index stagedTargetTys i)
                    mFk = lookupRecordFieldKind reuseContext.typedRecordLayouts rec.structName k
                    mRk = lookupRecordRefFieldKind reuseContext.typedRecordLayouts rec.structName k
                in if isNothing mFk && Set.member k clearedSet then
                     let rhsVal = case mRk of
                           Just FieldString ->
                             if unwrapType tTy == String then valueName 0 i
                             else "(" <> boxUnbox renames valueEnums globalClassFields currentMod Any tTy (valueName 0 i) <> ").into_purs_string()"
                           Just rk ->
                             refFieldStoreFromValue rk (boxUnbox renames valueEnums globalClassFields currentMod Any tTy (valueName 0 i))
                           Nothing ->
                             "std::option::Option::Some(" <> boxUnbox renames valueEnums globalClassFields currentMod Any tTy (valueName 0 i) <> ")"
                     in "std::mem::forget(std::mem::replace(&mut __rm." <> recordFieldIdent renames k <> ", " <> rhsVal <> "));"
                   else
                     emitRecordFieldMutWithRef mFk mRk "__rm" (recordFieldIdent renames k) tTy (valueName 0 i)) reps
              slowAssigns = Array.mapWithIndex (\i (Prop k _) ->
                let tTy = fromMaybe Any (Array.index stagedTargetTys i)
                in baseVarName <> ".__purust_dyn_set_slow(" <> show k <> ", " <> boxUnbox renames valueEnums globalClassFields currentMod Any tTy (valueName 0 i) <> ");") reps
          in case sharedRebuildRec of
            Just sr | useSharedDetach ->
              "if __purust_rec_shared {\n        let __purust_rebuilt = purust_core::" <> rec.structName <> "::borrow_from_value(&" <> baseVarName <> ").map(|__ro| " <> sr.rebuildExpr <> ");\n        if let std::option::Option::Some(__rb) = __purust_rebuilt { " <> baseVarName <> " = __rb; }\n    } else if let std::option::Option::Some(__rm) = purust_core::" <> rec.structName <> "::make_mut_in_value(&mut " <> baseVarName <> ") {\n        " <>
              String.joinWith "\n        " fastAssigns <>
              "\n    } else {\n        " <>
              String.joinWith "\n        " slowAssigns <>
              "\n    }"
            Just sr | isNothing detachPlan ->
              "if purust_core::" <> rec.structName <> "::is_value(&" <> baseVarName <> ") {\n        if let std::option::Option::Some(__rb) = match purust_core::" <> rec.structName <> "::try_unique_mut_in_value(&mut " <> baseVarName <> ") {\n            std::option::Option::Some(std::result::Result::Ok(__rm)) => {\n                " <>
              String.joinWith "\n                " fastAssigns <>
              "\n                std::option::Option::None\n            }\n            std::option::Option::Some(std::result::Result::Err(__ro)) => std::option::Option::Some(" <> sr.rebuildExpr <> "),\n            std::option::Option::None => unreachable!(),\n        } {\n            " <> baseVarName <> " = __rb;\n        }\n    } else {\n        " <>
              String.joinWith "\n        " slowAssigns <>
              "\n    }"
            _ ->
              "if let std::option::Option::Some(__rm) = purust_core::" <> rec.structName <> "::make_mut_in_value(&mut " <> baseVarName <> ") {\n        " <>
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
                tmp = "_nu_" <> show i
                fIdent = recordFieldIdent renames k
            in case mbFk of
              Just (FieldRecord childSn _ _) ->
                let vCode = emitExpr renames valueEnums currentMod allZeroArity (leafReuse { targetUnboxedRet = Just (UnboxedClosedRecord childSn) }) (argLoopContext mbLoop) aritiesMap globalClassFields leafBound outerKeepAlive false v
                in { bind: "let " <> tmp <> " = " <> vCode <> ";", assign: leafRm <> "." <> fIdent <> " = " <> tmp <> ";" }
              _ ->
                let mbRk = lookupRecordRefFieldKind reuseContext.typedRecordLayouts np.leafRec.structName k
                    tTy = case mbFk of
                      Just fk -> fieldKindExprType fk
                      Nothing -> case mbRk of
                        Just FieldString -> String
                        Just _ -> Any
                        Nothing ->
                          let vt = inferTypeExpr currentMod aritiesMap globalClassFields leafBound v
                          in if isUnboxedRecordScalarTy vt then unwrapType vt else Any
                    vCode = stagedValueWith leafReuse leafBound outerKeepAlive tTy v
                in { bind: "let " <> tmp <> " = " <> vCode <> ";"
                   , assign: emitRecordFieldMutWithRef mbFk mbRk leafRm fIdent tTy tmp
                   }
          ) np.leafProps
          leafBody =
            String.joinWith "\n" (map _.bind leafStaged) <> "\n" <>
            String.joinWith "\n" (map _.assign leafStaged) <> "\n__nu_ok = true;"
          wrapLevel idx =
            let rm = "__rm" <> show idx
                prevStep = if idx > 0 then Array.index np.steps (idx - 1) else Nothing
                mkMutCheck sn matExpr =
                  if idx == 0 then "purust_core::" <> sn <> "::make_mut_in_value(&mut " <> matExpr <> ")"
                  else case prevStep >>= \ps -> lookupRecordRefFieldKind reuseContext.typedRecordLayouts ps.rec.structName ps.key of
                    Just (FieldBoxedRecord _) -> "(" <> matExpr <> ").as_mut().map(perceus_ptr::PerceusPtr::make_mut)"
                    _ -> "(" <> matExpr <> ").as_mut().and_then(purust_core::" <> sn <> "::make_mut_in_value)"
            in if idx == depth then
                 let matExpr = if idx == 0 then baseVarName else "__rm" <> show (idx - 1) <> "." <> recordFieldIdent renames (fromMaybe "" (map _.key (Array.index np.steps (idx - 1))))
                 in "if let std::option::Option::Some(" <> rm <> ") = " <> mkMutCheck np.leafRec.structName matExpr <> " {\n" <> leafBody <> "\n}"
               else case Array.index np.steps idx of
                 Just st ->
                   let matExpr = if idx == 0 then baseVarName else "__rm" <> show (idx - 1) <> "." <> recordFieldIdent renames (fromMaybe "" (map _.key (Array.index np.steps (idx - 1))))
                   in "if let std::option::Option::Some(" <> rm <> ") = " <> mkMutCheck st.rec.structName matExpr <> " {\n" <> wrapLevel (idx + 1) <> "\n}"
                 Nothing -> ""
          -- Re-bind `baseNm` to `baseVarName` inside the cold fallback so it is
          -- moved into `cold_call` only when the dynamic tag fails to match.
          fallbackExpr = case localVarName base of
            Just baseNm -> "let mut " <> baseNm <> " = " <> baseVarName <> "; " <> normalResult
            Nothing -> normalResult
        in "{\n    let mut " <> baseVarName <> " = " <> emitExpr renames valueEnums currentMod allZeroArity reuseContext (argLoopContext mbLoop) aritiesMap globalClassFields bound alive false base <> ";\n    let mut __nu_ok = false;\n    " <> wrapLevel 0 <> "\n    if !__nu_ok {\n        " <> baseVarName <> " = purust_core::cold_call(|| { " <> fallbackExpr <> " });\n    }\n    " <> baseVarName <> "\n}"
      Nothing -> normalResult
