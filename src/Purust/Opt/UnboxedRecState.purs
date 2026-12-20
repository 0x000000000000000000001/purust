-- | General unboxed closed-record state companions (`fn__urec`) and `foldl`
-- | state-record unboxing across pure function call boundaries.
module Purust.Opt.UnboxedRecState
  ( analyzeUnboxedRecStateFns
  , emitUnboxedRecStateCompanion
  , tryEmitFoldUnboxedRecState
  , tryEmitUrecMapAlterInPlace
  , computeMovableRecFields
  , withMovableRecStateVars
  , clearMovableRecStateVars
  ) where

import Prelude
import Control.Alternative (guard)
import Data.Array as Array
import Data.Array.NonEmpty as NonEmptyArray
import Data.FunctorWithIndex (mapWithIndex)
import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe, isJust, isNothing)
import Data.Set (Set)
import Data.Set as Set
import Data.String as String
import Data.String.Pattern (Pattern(..), Replacement(..))
import Data.Tuple (Tuple(..))
import PureScript.Backend.Optimizer.CoreFn (ExprType(..), Ident(..), Literal(..), Prop(..))
import PureScript.Backend.Optimizer.Semantics (NeutralExpr(..))
import PureScript.Backend.Optimizer.Syntax (BackendAccessor(..), BackendOperator(..), BackendOperator1(..), BackendSyntax(..), Pair(..))
import PureScript.Backend.Optimizer.Syntax as Syn
import Purust.CodeGen.Ir.Analysis (copyScalarType, extractTupleCtorArgs, paramIsInvariantInSelfCalls)
import Purust.CodeGen.Loop.TcoRecordParam (analyzeTcoScalarRecordParam)
import Purust.CodeGen.Ir.Core (dedupArgs, inferTypeExpr, tcoLoopHead)
import Purust.Analysis.RecordLayouts (TypedRecordLayouts)
import Purust.CodeGen.TypeRepr (localIdentOf, boundNames, boxUnbox, boxUnboxedRet, closedRecordStruct, codegenExprTypeWithValueEnums, directCallName, exprChildren, exprMentionsVar, extractAbsParams, extractAllArgTypes, extractFinalRetType, fieldBase, freeVariables, localVarName, normalizeUnboxedFieldTy, recordStructName, sanitizeIdent, sharedAdtUnboxInner, stripCodegenWrappers, unboxedRetRustType, unwrapType)
import Purust.CodeGen.Types (EmitExprFn, ReuseContext, UnboxedRecStateFnSpec, UnboxedRetKind(..))
import Purust.DataLayout (ValueEnums)
import Purust.MapIntrinsics (KeyOrd(..))


normalizeFieldTy :: ValueEnums -> String -> Map String (Array (Tuple String ExprType)) -> ExprType -> ExprType
normalizeFieldTy valueEnums currentMod globalClassFields t =
  case normalizeUnboxedFieldTy valueEnums currentMod globalClassFields t of
    ADT cn fqn _ ->
      let m = String.replaceAll (Pattern ".") (Replacement "_") (String.joinWith "_" (Array.dropEnd 1 fqn))
          r = fromMaybe cn (Array.last fqn)
      in ADT r [ m, r ] []
    other -> other

noClosureCapture :: String -> NeutralExpr -> Boolean
noClosureCapture targetVar = go
  where
  go e@(NeutralExpr syn) =
    if not (Set.member targetVar (freeVariables e)) then true
    else case syn of
      Abs _ _ -> false
      UncurriedAbs _ _ -> false
      UncurriedEffectAbs _ _ -> false
      EffectDefer _ -> false
      LetRec _ _ _ -> false
      Let mbId lvl v b ->
        go v && (localIdentOf mbId lvl == targetVar || go b)
      _ -> Array.all go (exprChildren e)

isUrecClosedBody
  :: String
  -> String
  -> Int
  -> Int
  -> String
  -> Set String
  -> NeutralExpr
  -> Boolean
isUrecClosedBody currentMod fnName arity stateParamIdx stateParam fieldSet = go true
  where
  isSelfHead fn = localVarName fn == Just fnName || directCallName currentMod fn == Just fnName
  go isTail e@(NeutralExpr syn) =
    if not (Set.member stateParam (freeVariables e)) then true
    else case syn of
      Typed _ inner -> go isTail inner
      Syn.TypeApp inner _ -> go isTail inner
      Local _ _ -> isTail
      Accessor b (GetProp k)
        | localVarName b == Just stateParam -> Set.member k fieldSet
        | otherwise -> go false b
      Accessor b _ -> go false b
      Update b props
        | localVarName b == Just stateParam ->
            isTail && Array.all (\(Prop k v) -> Set.member k fieldSet && go false v) props
        | otherwise -> go false b && Array.all (\(Prop _ v) -> go false v) props
      Lit (LitRecord props) -> Array.all (\(Prop _ v) -> go false v) props
      Lit (LitArray xs) -> Array.all (go false) xs
      Lit _ -> true
      Branch pairs def ->
        Array.all (\(Pair c a) -> go false c && go isTail a) (NonEmptyArray.toArray pairs) && go isTail def
      Let mbId lvl v b ->
        go false v && (localIdentOf mbId lvl == stateParam || go isTail b)
      App fn args ->
        let argsArr = NonEmptyArray.toArray args
        in if isTail && isSelfHead fn && Array.length argsArr == arity then
             Array.all (\(Tuple i arg) ->
               if i == stateParamIdx then
                 localVarName arg == Just stateParam
                   || case stripCodegenWrappers arg of
                        NeutralExpr (Update ub props)
                          | localVarName ub == Just stateParam ->
                              Array.all (\(Prop k v) -> Set.member k fieldSet && go false v) props
                        _ -> false
               else go false arg
             ) (Array.mapWithIndex Tuple argsArr)
           else go false fn && Array.all (go false) argsArr
      UncurriedApp fn args -> go false fn && Array.all (go false) args
      PrimOp (Op1 _ a) -> go false a
      PrimOp (Op2 _ a b) -> go false a && go false b
      CtorSaturated _ _ _ _ fs -> Array.all (\(Tuple _ v) -> go false v) fs
      Fail _ -> true
      _ -> false

maxPathPropReads :: String -> String -> NeutralExpr -> Int
maxPathPropReads baseNm prop = go
  where
  cap2 n = if n >= 2 then 2 else n
  go e@(NeutralExpr syn) =
    if not (Set.member baseNm (freeVariables e)) then 0
    else case syn of
      Typed _ inner -> go inner
      Syn.TypeApp inner _ -> go inner
      Accessor b (GetProp k) | localVarName b == Just baseNm ->
        if k == prop then 1 else 0
      Local _ _ | localVarName e == Just baseNm -> 1
      Update b props | localVarName b == Just baseNm ->
        let baseUse = if Array.any (\(Prop k _) -> k == prop) props then 0 else 1
        in cap2 (Array.foldl (\acc (Prop _ v) -> cap2 (acc + go v)) baseUse props)
      Branch pairs def ->
        let step acc (Pair c arm) =
              let condSum = cap2 (acc.condSum + go c)
                  armPath = cap2 (condSum + go arm)
              in { condSum, best: max acc.best armPath }
            st = Array.foldl step { condSum: 0, best: 0 } (NonEmptyArray.toArray pairs)
        in max st.best (cap2 (st.condSum + go def))
      Let mbId lvl v b ->
        cap2 (go v + (if localIdentOf mbId lvl == baseNm then 0 else go b))
      EffectBind mbId lvl v b ->
        cap2 (go v + (if localIdentOf mbId lvl == baseNm then 0 else go b))
      Abs _ _ -> 2
      UncurriedAbs _ _ -> 2
      UncurriedEffectAbs _ _ -> 2
      EffectDefer _ -> 2
      LetRec _ _ _ -> 2
      _ -> Array.foldl (\acc ch -> cap2 (acc + go ch)) 0 (exprChildren e)

-- | Fields of `baseNm` that are overwritten in `props` and read at most once
-- | along any path inside the current RHS `curIdx` (and never in any other prop RHS).
computeMovableRecFields :: String -> Boolean -> Array (Prop NeutralExpr) -> Int -> Set String
computeMovableRecFields baseNm baseAlive props curIdx =
  if baseAlive then Set.empty
  else
    let updatedKeys = Array.fromFoldable (Set.fromFoldable (map (\(Prop k _) -> k) props))
        curExpr = case Array.index props curIdx of
          Just (Prop _ v) -> v
          Nothing -> NeutralExpr PrimUndefined
        otherExprs = Array.mapMaybe (\(Tuple i (Prop _ v)) -> if i == curIdx then Nothing else Just v) (Array.mapWithIndex Tuple props)
        isMovable k =
          maxPathPropReads baseNm k curExpr == 1
            && Array.all (\oe -> maxPathPropReads baseNm k oe == 0) otherExprs
    in Set.fromFoldable (Array.filter isMovable updatedKeys)

-- | Refine `movableFields` on every active unboxed record state variable when
-- | emitting `curExpr` alongside sibling/continuation expressions `otherExprs`.
-- | A field already dead outside the enclosing construct (either because the
-- | record variable is not in `outerAlive` or because an enclosing construct
-- | already proved that field movable) can be moved inside `curExpr` whenever
-- | `curExpr` reads it at most once on any execution path and `otherExprs`
-- | never read it.
withMovableRecStateVars :: ReuseContext -> Set String -> NeutralExpr -> Array NeutralExpr -> ReuseContext
withMovableRecStateVars rc outerAlive curExpr otherExprs =
  if Map.isEmpty rc.unboxedRecStateVars then rc
  else
    let curFvs = freeVariables curExpr
        updateOne baseNm rs =
          if not (Set.member baseNm curFvs) then rs { movableFields = Set.empty }
          else
            let candKeys =
                  if not (Set.member baseNm outerAlive) then map _.prop rs.fields
                  else Array.fromFoldable rs.movableFields
                movable = Set.fromFoldable $ Array.filter (\k ->
                  maxPathPropReads baseNm k curExpr == 1
                    && Array.all (\oe -> maxPathPropReads baseNm k oe == 0) otherExprs
                ) candKeys
            in rs { movableFields = movable }
    in rc { unboxedRecStateVars = mapWithIndex updateOne rc.unboxedRecStateVars }

clearMovableRecStateVars :: ReuseContext -> ReuseContext
clearMovableRecStateVars rc =
  if Map.isEmpty rc.unboxedRecStateVars then rc
  else rc { unboxedRecStateVars = map (\rs -> rs { movableFields = Set.empty }) rc.unboxedRecStateVars }

analyzeUnboxedRecStateFns
  :: TypedRecordLayouts
  -> Map String String
  -> ValueEnums
  -> String
  -> Set String
  -> Map String ExprType
  -> Map String (Array (Tuple String ExprType))
  -> Set String
  -> Array { recursive :: Boolean, bindings :: Array (Tuple Ident NeutralExpr) }
  -> Map String UnboxedRecStateFnSpec
analyzeUnboxedRecStateFns typedLayouts renames valueEnums modNameStr knownRecordShapes aritiesMap globalClassFields excludedFns groups =
  Map.fromFoldable $ Array.concatMap (\g ->
    Array.mapMaybe (\(Tuple (Ident rawName) expr) -> do
      let identName = modNameStr <> "_" <> sanitizeIdent rawName
      guard (not (Set.member identName excludedFns))
      inferredType <- Map.lookup identName aritiesMap
      let argTypes = extractAllArgTypes inferredType
          retType = extractFinalRetType inferredType
          arity = Array.length argTypes
      guard (arity >= 1)
      Tuple rawParams body <- extractAbsParams arity expr
      let deduped = dedupArgs rawParams
          paramPairs = Array.zip deduped argTypes
      rec <- closedRecordStruct typedLayouts renames knownRecordShapes retType
      guard (rec.structName /= "Record_a")
      rowFields <- case unwrapType retType of
        Record (Row fs Nothing) | Array.length fs >= 2 && Array.length fs <= 6 -> Just fs
        _ -> Nothing
      let sortedFs = Array.sortBy (\(Tuple k1 _) (Tuple k2 _) -> compare k1 k2) rowFields
          stateFields = map (\(Tuple k fTy) ->
            { prop: k
            , varName: "__urec_" <> fieldBase renames k
            , ty: normalizeFieldTy valueEnums modNameStr globalClassFields fTy
            }) sortedFs
          hasNonAny = Array.any (\f -> unwrapType f.ty /= Any) stateFields
          hasAdtField = Array.any (\f -> case unwrapType f.ty of
            ADT _ _ _ -> true
            _ -> false) stateFields
      guard (hasNonAny && hasAdtField)
      let matchesStateTy ty = case closedRecordStruct typedLayouts renames knownRecordShapes ty, unwrapType ty of
            Just r2, Record (Row fs2 Nothing) | r2.structName == rec.structName ->
              let s2 = Array.sortBy (\(Tuple k1 _) (Tuple k2 _) -> compare k1 k2) fs2
              in Array.length s2 == Array.length stateFields
                   && Array.all (\(Tuple (Tuple k2 t2) sf) ->
                        k2 == sf.prop
                          && codegenExprTypeWithValueEnums valueEnums modNameStr true (normalizeFieldTy valueEnums modNameStr globalClassFields t2)
                             == codegenExprTypeWithValueEnums valueEnums modNameStr true sf.ty
                      ) (Array.zip s2 stateFields)
            _, _ -> false
          stateCands = Array.mapMaybe (\(Tuple i (Tuple pName pTy)) ->
            if pName /= "_" && matchesStateTy pTy then Just { idx: i, name: sanitizeIdent pName } else Nothing
          ) (Array.mapWithIndex Tuple paramPairs)
      stCand <- case stateCands of
        [ single ] -> Just single
        _ -> Nothing
      let bodyBound = boundNames body
      guard (not (Array.any (\f -> Set.member f.varName bodyBound || Array.elem f.varName (map sanitizeIdent deduped)) stateFields))
      guard (isUrecClosedBody modNameStr identName arity stCand.idx stCand.name rec.fieldSet body)
      let isSelfRec = g.recursive && Set.member identName (freeVariables body)
          fnBound = Map.fromFoldable (Array.filter (\(Tuple nm _) -> nm /= "_") (map (\(Tuple p t) -> Tuple (sanitizeIdent p) t) paramPairs))
          scalarRecParam =
            if isSelfRec then
              map _.param (analyzeTcoScalarRecordParam typedLayouts renames modNameStr knownRecordShapes aritiesMap globalClassFields fnBound identName paramPairs body)
            else Nothing
          borrowedRefParamIdxs = Set.fromFoldable $ Array.mapMaybe (\(Tuple i (Tuple pName pTy)) ->
            let pSan = sanitizeIdent pName
            in if i /= stCand.idx
                  && pSan /= "_"
                  && codegenExprTypeWithValueEnums valueEnums modNameStr false pTy == "crate::UnknownType"
                  && isJust (closedRecordStruct typedLayouts renames knownRecordShapes pTy)
                  && noClosureCapture pSan body
                  && (not isSelfRec
                      || paramIsInvariantInSelfCalls modNameStr identName i pSan body
                      || scalarRecParam == Just pSan)
               then Just i
               else Nothing
          ) (Array.mapWithIndex Tuple paramPairs)
      pure (Tuple identName
        { urecName: identName <> "__urec"
        , arity
        , stateParamIdx: stCand.idx
        , stateStructName: rec.structName
        , stateFields
        , borrowedRefParamIdxs
        })
    ) g.bindings
  ) groups

emitUnboxedRecStateCompanion
  :: EmitExprFn
  -> Map String String
  -> ValueEnums
  -> String
  -> Set String
  -> ReuseContext
  -> Map String ExprType
  -> Map String (Array (Tuple String ExprType))
  -> String
  -> Boolean
  -> Array (Tuple String ExprType)
  -> NeutralExpr
  -> UnboxedRecStateFnSpec
  -> String
emitUnboxedRecStateCompanion emitExpr renames valueEnums modNameStr allZeroArity reuseContext aritiesMap globalClassFields identName isSelfRecursive paramPairs rawBody spec =
  let
    tyStr t = codegenExprTypeWithValueEnums valueEnums modNameStr true t
    deduped = map (\(Tuple p _) -> p) paramPairs
    stateParamName = sanitizeIdent (fromMaybe "_" (Array.index deduped spec.stateParamIdx))
    borrowedRefNames = Set.fromFoldable $ Array.mapMaybe (\i ->
      if Set.member i spec.borrowedRefParamIdxs then map sanitizeIdent (Array.index deduped i) else Nothing
    ) (Array.range 0 (Array.length deduped - 1))
    baseBound = Map.fromFoldable (Array.filter (\(Tuple nm _) -> nm /= "_") (map (\(Tuple p t) -> Tuple (sanitizeIdent p) t) paramPairs))
    topScalarRecMb =
      if isSelfRecursive then
        case analyzeTcoScalarRecordParam reuseContext.typedRecordLayouts renames modNameStr reuseContext.knownRecordShapes aritiesMap globalClassFields baseBound identName paramPairs rawBody of
          Just sr | sr.param /= stateParamName -> Just sr
          _ -> Nothing
      else Nothing
    effBody = case topScalarRecMb of
      Just sr -> sr.body
      Nothing -> rawBody
    effDeduped = case topScalarRecMb of
      Just sr -> deduped <> sr.extraParams
      Nothing -> deduped
    effBound = case topScalarRecMb of
      Just sr -> Array.foldl (\b (Tuple nm ty) -> Map.insert nm ty b) baseBound (sr.readOnlyBound <> sr.extraParamPairs)
      Nothing -> baseBound
    effArities = case topScalarRecMb of
      Just sr ->
        let baseArgTys = map (\(Tuple _ t) -> t) paramPairs
            retTy = fromMaybe Any (map extractFinalRetType (Map.lookup identName aritiesMap))
        in Map.insert identName (Func (baseArgTys <> map (\(Tuple _ ty) -> ty) sr.extraParamPairs) retTy) aritiesMap
      Nothing -> aritiesMap
    fixBorrowedInit sr =
      if Set.member sr.param borrowedRefNames then
        String.replaceAll (Pattern ("(&" <> sr.param <> ")")) (Replacement ("(" <> sr.param <> ")"))
          (String.replaceAll (Pattern ("match &" <> sr.param <> " ")) (Replacement ("match " <> sr.param <> " ")) sr.initCode)
      else sr.initCode
    srInitCode = case topScalarRecMb of
      Just sr -> fixBorrowedInit sr
      Nothing -> ""
    stateFs = map (\f -> Tuple f.prop f.ty) spec.stateFields
    urecReuse0 = reuseContext
      { unboxedRecStateVars = Map.insert stateParamName { structName: spec.stateStructName, fields: spec.stateFields, movableFields: Set.empty } reuseContext.unboxedRecStateVars
      , borrowedRefValVars = Set.union borrowedRefNames reuseContext.borrowedRefValVars
      , targetUnboxedRet = Just (UnboxedRecord stateFs)
      , targetUnboxedEffScalar = Nothing
      , targetArrayPush = Nothing
      , deadCellCandidates = Map.empty
      }
    urecReuse = case topScalarRecMb of
      Just sr ->
        urecReuse0 { scalarizedRecExitVars = Map.insert sr.param { dirtyVar: sr.dirtyVar, structName: sr.structName, fields: sr.exitFields } urecReuse0.scalarizedRecExitVars }
      Nothing -> urecReuse0
    mbLoop =
      if isSelfRecursive then
        Just { name: identName, params: effDeduped, view: Nothing, tco: true, impl: Nothing, captures: [], int32Vars: Set.empty }
      else Nothing
    paramDecls = Array.concat $ Array.mapWithIndex (\i (Tuple pName ty) ->
      let pSan = sanitizeIdent pName
      in if i == spec.stateParamIdx then
           map (\f -> "mut " <> f.varName <> ": " <> tyStr f.ty) spec.stateFields
         else if Set.member i spec.borrowedRefParamIdxs then
           [ pSan <> ": &crate::UnknownType" ]
         else
           [ (if pSan == "_" then "" else "mut ") <> pSan <> ": " <> tyStr ty ]
    ) paramPairs
    retTyStr = unboxedRetRustType valueEnums modNameStr (UnboxedRecord stateFs)
    bodyCode = emitExpr renames valueEnums modNameStr allZeroArity urecReuse mbLoop effArities globalClassFields effBound Set.empty false effBody
    wrappedBody =
      if isSelfRecursive then srInitCode <> tcoLoopHead identName bodyCode <> "\n        break " <> bodyCode <> ";\n    }"
      else srInitCode <> bodyCode
  in "#[inline]\npub fn " <> spec.urecName <> "(" <> String.joinWith ", " paramDecls <> ") -> " <> retTyStr <> " {\n    " <> wrappedBody <> "\n}\n\n"

tryEmitFoldUnboxedRecState
  :: EmitExprFn
  -> Map String String
  -> ValueEnums
  -> String
  -> Set String
  -> ReuseContext
  -> Map String ExprType
  -> Map String (Array (Tuple String ExprType))
  -> Map String ExprType
  -> Set String
  -> String
  -> String
  -> ExprType
  -> NeutralExpr
  -> NeutralExpr
  -> NeutralExpr
  -> Maybe String
tryEmitFoldUnboxedRecState emitExpr renames valueEnums currentMod allZeroArity reuseContext aritiesMap globalClassFields bound alive accParam elParam elTy initExpr arrExpr body = do
  guard (accParam /= "_" && not (Map.isEmpty reuseContext.unboxedRecStateFns))
  initProps <- case stripCodegenWrappers initExpr of
    NeutralExpr (Lit (LitRecord ps)) | Array.length ps >= 2 && Array.length ps <= 6 -> Just ps
    _ -> Nothing
  let labels = Array.nub (Array.sortBy compare (map (\(Prop k _) -> k) initProps))
      shapeKey = String.joinWith "," labels
      structName = recordStructName renames labels
  guard (structName /= "Record_a" && Set.member shapeKey reuseContext.knownRecordShapes)
  let collectCalledSpecs e@(NeutralExpr syn) = case stripCodegenWrappers e of
        NeutralExpr (App fn args) ->
          let argsArr = NonEmptyArray.toArray args
              here = case directCallName currentMod fn >>= \nm -> Map.lookup nm reuseContext.unboxedRecStateFns of
                Just sp | sp.stateStructName == structName && Array.length argsArr == sp.arity -> [ sp ]
                _ -> []
          in here <> Array.concatMap collectCalledSpecs argsArr
        _ -> Array.concatMap collectCalledSpecs (exprChildren (NeutralExpr syn))
      calledSpecs = collectCalledSpecs body
  spec0 <- Array.head calledSpecs
  let fieldSet = Set.fromFoldable (map _.prop spec0.stateFields)
      initPropMap = Map.fromFoldable (map (\(Prop k v) -> Tuple k v) initProps)
  guard (Set.size fieldSet == Array.length initProps && Array.all (\f -> Map.member f.prop initPropMap) spec0.stateFields)
  let tyStr t = codegenExprTypeWithValueEnums valueEnums currentMod true t
      sameShape sp =
        sp.stateStructName == structName
          && Array.length sp.stateFields == Array.length spec0.stateFields
          && Array.all (\(Tuple a b) -> a.prop == b.prop && tyStr a.ty == tyStr b.ty) (Array.zip sp.stateFields spec0.stateFields)
  guard (Array.all sameShape calledSpecs)
  let
    isAccClosed isTail e@(NeutralExpr syn) =
      if not (Set.member accParam (freeVariables e)) then true
      else case syn of
        Typed _ inner -> isAccClosed isTail inner
        Syn.TypeApp inner _ -> isAccClosed isTail inner
        Local _ _ -> isTail
        Accessor b (GetProp k) | localVarName b == Just accParam -> Set.member k fieldSet
        Update b props | localVarName b == Just accParam ->
          isTail && Array.all (\(Prop k v) -> Set.member k fieldSet && isAccClosed false v) props
        Lit (LitRecord props) -> Array.all (\(Prop _ v) -> isAccClosed false v) props
        Branch pairs def ->
          Array.all (\(Pair c a) -> isAccClosed false c && isAccClosed isTail a) (NonEmptyArray.toArray pairs) && isAccClosed isTail def
        Let mbId lvl v b ->
          isAccClosed false v && (localIdentOf mbId lvl == accParam || isAccClosed isTail b)
        App fn args ->
          let argsArr = NonEmptyArray.toArray args
          in if isTail then
               case directCallName currentMod fn >>= \nm -> Map.lookup nm reuseContext.unboxedRecStateFns of
                 Just sp | sameShape sp && Array.length argsArr == sp.arity ->
                   Array.all (\(Tuple i a) ->
                     if i == sp.stateParamIdx then localVarName a == Just accParam
                     else isAccClosed false a
                   ) (Array.mapWithIndex Tuple argsArr)
                 _ -> isAccClosed false fn && Array.all (isAccClosed false) argsArr
             else isAccClosed false fn && Array.all (isAccClosed false) argsArr
        UncurriedApp fn args -> isAccClosed false fn && Array.all (isAccClosed false) args
        PrimOp (Op1 _ a) -> isAccClosed false a
        PrimOp (Op2 _ a b) -> isAccClosed false a && isAccClosed false b
        Fail _ -> true
        _ -> false
  guard (isAccClosed true body)
  let
    elRepr = codegenExprTypeWithValueEnums valueEnums currentMod false elTy
    canBorrowEl =
      elParam /= "_"
        && elRepr == "crate::UnknownType"
        && noClosureCapture elParam body
        && onlyBorrowableElUses false body
    borrowAdtInner =
      if elParam /= "_" && noClosureCapture elParam body && onlyBorrowableElUses true body then
        String.stripPrefix (Pattern "std::rc::Rc<") elRepr >>= String.stripSuffix (Pattern ">")
      else Nothing
    onlyBorrowableElUses isAdt e@(NeutralExpr syn) =
      if not (Set.member elParam (freeVariables e)) then true
      else case syn of
        Typed _ inner -> onlyBorrowableElUses isAdt inner
        Syn.TypeApp inner _ -> onlyBorrowableElUses isAdt inner
        Accessor b (GetProp _) | not isAdt && localVarName b == Just elParam -> true
        Accessor b (GetCtorField _ _ _ _ _ _) | localVarName b == Just elParam -> true
        PrimOp (Op1 (OpIsTag _) a) | localVarName a == Just elParam -> true
        App fn args ->
          let argsArr = NonEmptyArray.toArray args
          in case directCallName currentMod fn >>= \nm -> Map.lookup nm reuseContext.unboxedRecStateFns of
               Just sp | not isAdt && sameShape sp && Array.length argsArr == sp.arity ->
                 Array.all (\(Tuple i a) ->
                   if localVarName a == Just elParam then Set.member i sp.borrowedRefParamIdxs
                   else onlyBorrowableElUses isAdt a
                 ) (Array.mapWithIndex Tuple argsArr)
               _ -> Array.all (onlyBorrowableElUses isAdt) (exprChildren e)
        Let mbId lvl v b ->
          onlyBorrowableElUses isAdt v && (localIdentOf mbId lvl == elParam || onlyBorrowableElUses isAdt b)
        Local _ _ -> false
        _ -> Array.all (onlyBorrowableElUses isAdt) (exprChildren e)
    boxCtx = reuseContext { targetUnboxedRet = Nothing, targetUnboxedEffScalar = Nothing, targetArrayPush = Nothing, deadCellCandidates = Map.empty }
    fields = spec0.stateFields
    stateFs = map (\f -> Tuple f.prop f.ty) fields
    initAliveBase = Set.unions [ alive, freeVariables arrExpr, Set.delete accParam (Set.delete elParam (freeVariables body)) ]
    initDecls = String.joinWith "" $ Array.mapWithIndex (\i f ->
      let vExpr = fromMaybe (NeutralExpr PrimUndefined) (Map.lookup f.prop initPropMap)
          laterInitVars = Array.foldl (\s nf ->
            case Map.lookup nf.prop initPropMap of
              Just ne -> Set.union s (freeVariables ne)
              Nothing -> s
          ) initAliveBase (Array.drop (i + 1) fields)
          raw = emitExpr renames valueEnums currentMod allZeroArity boxCtx Nothing aritiesMap globalClassFields bound laterInitVars false vExpr
          vTy = inferTypeExpr currentMod aritiesMap globalClassFields bound vExpr
          conv = boxUnbox renames valueEnums globalClassFields currentMod f.ty vTy raw
      in "    let mut " <> f.varName <> ": " <> tyStr f.ty <> " = " <> conv <> ";\n"
    ) fields
    arrAlive = Set.union alive (Set.delete accParam (Set.delete elParam (freeVariables body)))
    arrRaw = emitExpr renames valueEnums currentMod allZeroArity boxCtx Nothing aritiesMap globalClassFields bound arrAlive false arrExpr
    arrCode = boxUnbox renames valueEnums globalClassFields currentMod Any (inferTypeExpr currentMod aritiesMap globalClassFields bound arrExpr) arrRaw
    stepBound0 = Map.insert accParam (inferTypeExpr currentMod aritiesMap globalClassFields bound initExpr) bound
    stepBound = if elParam == "_" then stepBound0 else Map.insert elParam elTy stepBound0
    stepAlive = Set.delete accParam (Set.delete elParam (Set.union alive (freeVariables body)))
    stepReuse0 = boxCtx
      { unboxedRecStateVars = Map.insert accParam { structName, fields, movableFields: Set.empty } boxCtx.unboxedRecStateVars
      , targetUnboxedRet = Just (UnboxedRecord stateFs)
      }
    stepReuse = case canBorrowEl, borrowAdtInner of
      true, _ -> stepReuse0 { borrowedRefValVars = Set.insert elParam stepReuse0.borrowedRefValVars }
      false, Just _ -> stepReuse0 { borrowedAdtVars = Set.insert elParam stepReuse0.borrowedAdtVars }
      false, Nothing -> stepReuse0
    stepCode = emitExpr renames valueEnums currentMod allZeroArity stepReuse Nothing aritiesMap globalClassFields stepBound stepAlive false body
    nextPat = "(" <> String.joinWith ", " (Array.mapWithIndex (\i _ -> "__fl_u_" <> show i) fields) <> ")"
    assigns = String.joinWith " " (Array.mapWithIndex (\i f -> f.varName <> " = __fl_u_" <> show i <> ";") fields)
    stepStmt = "        let " <> nextPat <> " = " <> stepCode <> ";\n        " <> assigns <> "\n"
    tupleExpr = "(" <> String.joinWith ", " (map _.varName fields) <> ")"
    coldShadows = String.joinWith " " (map (\f -> "let mut " <> f.varName <> " = " <> f.varName <> ";") fields)
    loopCode = case canBorrowEl, borrowAdtInner of
      true, _ ->
        "    if let std::option::Option::Some(__fl_sl) = __fl_arr.boxed_array_slice_now() {\n" <>
        "        for " <> elParam <> " in __fl_sl.iter() {\n" <> stepStmt <> "        }\n" <>
        "    } else {\n" <>
        "        let " <> nextPat <> " = purust_core::cold_call(|| {\n" <>
        "            " <> coldShadows <> "\n" <>
        "            for __fl_el in __fl_arr.array_iter() {\n" <>
        "                let " <> elParam <> " = &__fl_el;\n" <> stepStmt <>
        "            }\n" <>
        "            " <> tupleExpr <> "\n" <>
        "        });\n" <>
        "        " <> assigns <> "\n" <>
        "    }\n"
      false, Just innerAdt ->
        "    if let std::option::Option::Some(__fl_sl) = __fl_arr.boxed_array_slice_now() {\n" <>
        "        for __fl_el_v in __fl_sl.iter() {\n" <>
        "            let " <> elParam <> ": &" <> innerAdt <> " = (__fl_el_v).unwrap_class::<" <> innerAdt <> ">();\n" <> stepStmt <>
        "        }\n" <>
        "    } else {\n" <>
        "        let " <> nextPat <> " = purust_core::cold_call(|| {\n" <>
        "            " <> coldShadows <> "\n" <>
        "            for __fl_el in __fl_arr.array_iter() {\n" <>
        "                let __fl_own = (__fl_el).into_class_shared::<" <> innerAdt <> ">();\n" <>
        "                let " <> elParam <> ": &" <> innerAdt <> " = __fl_own.as_ref();\n" <> stepStmt <>
        "            }\n" <>
        "            " <> tupleExpr <> "\n" <>
        "        });\n" <>
        "        " <> assigns <> "\n" <>
        "    }\n"
      false, Nothing ->
        let elBind = if elParam == "_" then "" else "        let mut " <> elParam <> " = " <> boxUnbox renames valueEnums globalClassFields currentMod elTy Any "__fl_el" <> ";\n"
        in "    for __fl_el in __fl_arr.array_iter() {\n" <> elBind <> stepStmt <> "    }\n"
    boxedOut = boxUnboxedRet reuseContext.typedRecordLayouts renames valueEnums globalClassFields currentMod (UnboxedRecord stateFs) tupleExpr
  pure ("{\n" <> initDecls <> "    let __fl_arr = " <> arrCode <> ";\n" <> loopCode <> "    " <> boxedOut <> "\n}")

tryEmitUrecMapAlterInPlace
  :: { emitExpr :: EmitExprFn
     , renames :: Map String String
     , valueEnums :: ValueEnums
     , currentMod :: String
     , allZeroArity :: Set String
     , reuseContext :: ReuseContext
     , boxCtx :: ReuseContext
     , aritiesMap :: Map String ExprType
     , globalClassFields :: Map String (Array (Tuple String ExprType))
     , bound :: Map String ExprType
     , alive :: Set String
     , inEffectBlock :: Boolean
     , mapPrefix :: String
     , tupleRust :: String
     , mp :: NeutralExpr
     , key :: NeutralExpr
     , keyKind :: Maybe KeyOrd
     , fieldVar :: String
     , justArm :: NeutralExpr
     , nothingArm :: NeutralExpr
     , hasContinuation :: Boolean
     , hasLinearLookup :: Boolean
     , canBorrowKey :: Boolean
     , lookupValIsInt :: Boolean
     , lookupClosedRecTy :: Maybe ExprType
     , lookupPayloadTy :: Maybe ExprType
     , justBound :: Map String ExprType
     , nothingCode :: String
     , emitKeySetup :: Set String -> { bind :: String, cmpExpr :: String, keyRef :: String, mkKey :: String, keepExisting :: String }
     , matchInsExpr :: NeutralExpr -> Maybe { keyKind :: Maybe KeyOrd, key :: NeutralExpr, val :: NeutralExpr, map :: NeutralExpr }
     , eqPureKeyExpr :: NeutralExpr -> NeutralExpr -> Boolean
     , onlyReadsOtherRecordFields :: String -> String -> NeutralExpr -> Boolean
     , peelLets :: Array { nm :: String, val :: NeutralExpr } -> NeutralExpr -> Tuple (Array { nm :: String, val :: NeutralExpr }) NeutralExpr
     }
  -> Maybe String
tryEmitUrecMapAlterInPlace c = do
  guard (not c.hasContinuation && not c.hasLinearLookup && c.canBorrowKey && not c.inEffectBlock && isNothing c.reuseContext.targetUnboxedEffScalar)
  case c.reuseContext.targetUnboxedRet of
    Just (UnboxedRecord _) -> pure unit
    _ -> Nothing
  Tuple baseNm mapField <- case stripCodegenWrappers c.mp of
    NeutralExpr (Accessor b (GetProp f)) -> map (\bn -> Tuple bn f) (localVarName b)
    _ -> Nothing
  guard (not (Set.member baseNm c.alive))
  rs <- Map.lookup baseNm c.reuseContext.unboxedRecStateVars
  mapF <- Array.find (\f -> f.prop == mapField) rs.fields
  let Tuple lets afterLets = c.peelLets [] c.justArm
  guard (not (Array.any (\l -> l.nm == baseNm || l.nm == c.fieldVar) lets))
  props <- case stripCodegenWrappers afterLets of
    NeutralExpr (Update uBase ps) | localVarName uBase == Just baseNm -> Just ps
    _ -> Nothing
  mapProp <- Array.find (\(Prop pk _) -> pk == mapField) props
  let Prop _ mapInsExpr = mapProp
  jIns <- c.matchInsExpr mapInsExpr
  guard (jIns.keyKind == c.keyKind && c.eqPureKeyExpr jIns.key c.key && c.eqPureKeyExpr jIns.map c.mp && not (exprMentionsVar baseNm jIns.val))
  let otherProps = Array.filter (\(Prop pk _) -> pk /= mapField) props
      fieldMap = Map.fromFoldable (map (\f -> Tuple f.prop f) rs.fields)
  guard (Array.all (\(Prop pk _) -> Map.member pk fieldMap) otherProps)
  let okOther e = c.onlyReadsOtherRecordFields baseNm mapField e
  guard (Array.all (\l -> okOther l.val) lets)
  guard (Array.all (\(Prop _ pv) -> okOther pv) otherProps)
  let mentionsProp f e = case stripCodegenWrappers e of
        NeutralExpr (Accessor b (GetProp k)) | localVarName b == Just baseNm -> k == f
        _ -> Array.any (mentionsProp f) (exprChildren e)
      candMov = Set.unions (Array.mapWithIndex (\oi _ -> computeMovableRecFields baseNm false otherProps oi) otherProps)
      sibMovable = Array.filter (\f ->
        f.prop /= mapField
          && not (copyScalarType c.valueEnums c.currentMod f.ty)
          && Set.member f.prop candMov
          && not (Array.any (\l -> mentionsProp f.prop l.val) lets)
          && not (mentionsProp f.prop jIns.val)
          && Array.any (\(Prop pk pv) -> pk == f.prop && mentionsProp f.prop pv) otherProps
      ) rs.fields
      sibMovableSet = Set.fromFoldable (map _.prop sibMovable)
      unboxedAdtMb = do
        guard (not c.lookupValIsInt && isNothing c.lookupClosedRecTy)
        pTy <- c.lookupPayloadTy
        innerAdt <- sharedAdtUnboxInner c.valueEnums c.currentMod c.globalClassFields pTy
        guard (not (String.contains (Pattern "Data_Map_Internal::Map") innerAdt) && not (c.currentMod == "Data_Map_Internal" && innerAdt == "crate::Map"))
        pure { pTy, innerAdt }
      justBoundB = case unboxedAdtMb of
        Just ua -> Map.insert c.fieldVar ua.pTy c.bound
        Nothing -> c.justBound
      closureFvs = Set.delete c.fieldVar (freeVariables c.justArm)
      nothingFvs = freeVariables c.nothingArm
      aliveForKey = Set.unions [ c.alive, closureFvs, nothingFvs, Set.singleton baseNm ]
      ks = c.emitKeySetup aliveForKey
      keyFvs = if c.keyKind == Just OrdString then freeVariables c.key else Set.empty
      letNames = Set.fromFoldable (map _.nm lets)
      jBaseAlive = Set.unions
        [ Set.delete baseNm (Set.delete c.fieldVar (Set.difference c.alive letNames))
        , Set.delete baseNm (Set.delete c.fieldVar closureFvs)
        , Set.delete baseNm nothingFvs
        , Set.delete baseNm (Set.delete c.fieldVar keyFvs)
        ]
      letsReuse = c.boxCtx { unboxedRecStateVars = Map.insert baseNm (rs { movableFields = Set.empty }) c.boxCtx.unboxedRecStateVars }
      otherReuse = c.boxCtx { unboxedRecStateVars = Map.insert baseNm (rs { movableFields = sibMovableSet }) c.boxCtx.unboxedRecStateVars }
      emitLetStep st (Tuple idx l) =
        let remLets = Array.drop (idx + 1) lets
            remFvs = Array.foldl (\s rl -> Set.union s (freeVariables rl.val)) (freeVariables afterLets) remLets
            lAlive = Set.union jBaseAlive remFvs
            lRaw = c.emitExpr c.renames c.valueEnums c.currentMod c.allZeroArity letsReuse Nothing c.aritiesMap c.globalClassFields st.b lAlive false l.val
            lTy = inferTypeExpr c.currentMod c.aritiesMap c.globalClassFields st.b l.val
        in { code: st.code <> "let mut " <> l.nm <> " = " <> lRaw <> "; ", b: Map.insert l.nm lTy st.b }
      letsRes = Array.foldl emitLetStep { code: "", b: justBoundB } (Array.mapWithIndex Tuple lets)
      valFvs = freeVariables jIns.val
      otherCodes = Array.mapWithIndex (\oi (Prop pk pv) ->
        let remOther = Array.drop (oi + 1) otherProps
            remFvs = Array.foldl (\s (Prop _ rv) -> Set.union s (freeVariables rv)) valFvs remOther
            oAlive = Set.union jBaseAlive remFvs
            oRaw = c.emitExpr c.renames c.valueEnums c.currentMod c.allZeroArity otherReuse Nothing c.aritiesMap c.globalClassFields letsRes.b oAlive false pv
            oTy = inferTypeExpr c.currentMod c.aritiesMap c.globalClassFields letsRes.b pv
            targetTy = fromMaybe Any (map _.ty (Map.lookup pk fieldMap))
        in boxUnbox c.renames c.valueEnums c.globalClassFields c.currentMod targetTy oTy oRaw
      ) otherProps
      jAlive = Set.delete c.fieldVar jBaseAlive
      onlyPropReadsOf targetV = go
        where
        go e@(NeutralExpr syn') = case syn' of
          Typed _ inn -> go inn
          Syn.TypeApp inn _ -> go inn
          Accessor b (GetProp _) | localVarName b == Just targetV -> true
          Local _ _ -> localVarName e /= Just targetV
          Abs _ _ -> not (exprMentionsVar targetV e)
          UncurriedAbs _ _ -> not (exprMentionsVar targetV e)
          UncurriedEffectAbs _ _ -> not (exprMentionsVar targetV e)
          LetRec _ _ _ -> not (exprMentionsVar targetV e)
          _ -> Array.all go (exprChildren e)
      entryDeadRecStructMb = do
        recTy <- c.lookupClosedRecTy
        entryRec <- closedRecordStruct c.reuseContext.typedRecordLayouts c.renames c.reuseContext.knownRecordShapes recTy
        guard (not (Set.member c.fieldVar (freeVariables jIns.val)))
        guard (Array.all (\l -> onlyPropReadsOf c.fieldVar l.val) lets)
        guard (Array.all (\(Prop _ pv) -> onlyPropReadsOf c.fieldVar pv) otherProps)
        pure entryRec.structName
      jReuse = case unboxedAdtMb of
        Just ua | not (Set.member c.fieldVar (freeVariables jIns.val)) ->
          letsReuse { deadCellCandidates = Map.insert ("std::rc::Rc<" <> ua.innerAdt <> ">") c.fieldVar letsReuse.deadCellCandidates }
        _ -> case entryDeadRecStructMb of
          Just stNm ->
            letsReuse { deadCellCandidates = Map.insert ("Record:" <> stNm) c.fieldVar letsReuse.deadCellCandidates }
          Nothing -> letsReuse
      jRaw = c.emitExpr c.renames c.valueEnums c.currentMod c.allZeroArity jReuse Nothing c.aritiesMap c.globalClassFields letsRes.b jAlive false jIns.val
      jCode = boxUnbox c.renames c.valueEnums c.globalClassFields c.currentMod Any (inferTypeExpr c.currentMod c.aritiesMap c.globalClassFields letsRes.b jIns.val) jRaw
      otherBinds = String.joinWith " " (Array.mapWithIndex (\oi oc -> "let __purust_ex_" <> show oi <> " = " <> oc <> ";") otherCodes)
      extraTuple = if Array.null otherProps then "()" else "(" <> String.joinWith ", " (Array.mapWithIndex (\oi _ -> "__purust_ex_" <> show oi) otherProps) <> ",)"
      okPat = extraTuple
      sibRestoreTuple = if Array.null sibMovable then "()" else "(" <> String.joinWith ", " (map _.varName sibMovable) <> ",)"
      sibRestorePat = if Array.null sibMovable then "()" else "(" <> String.joinWith ", " (Array.mapWithIndex (\si _ -> "__purust_sr_" <> show si) sibMovable) <> ",)"
      sibRestoreAssigns = String.joinWith " " (Array.mapWithIndex (\si sf -> sf.varName <> " = __purust_sr_" <> show si <> ";") sibMovable)
      unpackHit = case unboxedAdtMb of
        Just ua -> "let mut " <> c.fieldVar <> " = (__purust_hit_raw).into_class_shared::<" <> ua.innerAdt <> ">(); "
        Nothing -> ""
      hitBinder = if isJust unboxedAdtMb then "__purust_hit_raw" else "mut " <> c.fieldVar
      someBody = "{ " <> unpackHit <> letsRes.code <> otherBinds <> " let __purust_nv = " <> jCode <> "; (std::option::Option::Some(__purust_nv), std::result::Result::Ok(" <> extraTuple <> ")) }"
      altClos = "|__purust_hit| match __purust_hit { std::option::Option::Some(" <> hitBinder <> ") => " <> someBody <> ", std::option::Option::None => (std::option::Option::None, std::result::Result::Err(" <> sibRestoreTuple <> ")) }"
      altCall = case c.keyKind of
        Just OrdInt -> c.mapPrefix <> "__purust_map_alter_in_place_int(__mk_k, " <> altClos <> ", " <> mapF.varName <> ")"
        Just (OrdTuple OrdInt OrdInt) ->
          let pairE = case localVarName c.key >>= \nm -> Map.lookup nm c.reuseContext.unboxedVars of
                Just (UnboxedTuple Int Int) -> "__mk_kt"
                _ -> case extractTupleCtorArgs c.currentMod c.key of
                  Just _ -> "__mk_kt"
                  Nothing -> "{ let " <> c.tupleRust <> "::Tuple(ref __p0, ref __p1) = *" <> ks.keyRef <> "; (__p0.unwrap_int(), __p1.unwrap_int()) }"
          in c.mapPrefix <> "__purust_map_alter_in_place_pair(" <> pairE <> ", " <> altClos <> ", " <> mapF.varName <> ")"
        _ -> "{ let __mk_cmp = " <> ks.cmpExpr <> "; " <> c.mapPrefix <> "__purust_map_alter_in_place_key_by(&__mk_cmp, " <> ks.keyRef <> ", " <> ks.mkKey <> ", " <> ks.keepExisting <> ", " <> altClos <> ", " <> mapF.varName <> ") }"
      otherIdxMap = Map.fromFoldable (Array.mapWithIndex (\oi (Prop pk _) -> Tuple pk oi) otherProps)
      finalTuple = "(" <> String.joinWith ", " (map (\f ->
        if f.prop == mapField then mapF.varName
        else case Map.lookup f.prop otherIdxMap of
          Just oi -> "__purust_ex_" <> show oi
          Nothing -> f.varName
      ) rs.fields) <> ")"
  pure ("{ " <> ks.bind <> "let (__purust_new_map, __purust_extra) = " <> altCall <> "; " <> mapF.varName <> " = __purust_new_map; match __purust_extra { std::result::Result::Ok(" <> okPat <> ") => " <> finalTuple <> ", std::result::Result::Err(" <> sibRestorePat <> ") => { " <> sibRestoreAssigns <> " " <> c.nothingCode <> " } } }")
