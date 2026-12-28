-- | General closed-record function companions (`Fn__flatrec`):
-- | For top-level functions (non-recursive or self-recursive TCO) operating on
-- | stack-eligible closed records (<= 2048 B) or read-only `Array Record_A`
-- | slices, emit a direct companion taking `&[Record_A]`, `&Record_A`, or owned
-- | `mut Record_A` (for varying TCO params) and returning `Record_R` or a plain
-- | scalar/value with zero `Value` boxing or virtual dispatch.
module Purust.CodeGen.Array.FlatRecFns
  ( FlatRecFnParam
  , FlatRecFnSpec
  , extractFlatRecAbs
  , computeFlatRecFns
  , emitFlatRecCompanion
  , tryEmitFlatRecCall
  , onlyUsedAsFlatRecSlice
  , collectFlatRecSliceReads
  , collectTopLevelFlatRecSliceParams
  , producesDirectClosedRec
  , isPureDirectRecElem
  , shouldUnboxClosedRecLet
  , exactSmallFlatBindLen
  , findReusableFlatRecSrc
  ) where

import Prelude
import Control.Alternative (guard)
import Data.Array as Array
import Data.Array.NonEmpty as NonEmptyArray
import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe, isJust, isNothing)
import Data.Set (Set)
import Data.Set as Set
import Data.String as String
import Data.String.Pattern (Pattern(..))
import Data.Traversable (traverse)
import Data.Tuple (Tuple(..))
import PureScript.Backend.Optimizer.CoreFn (ExprType(..), Ident(..), Literal(..), Prop(..))
import PureScript.Backend.Optimizer.Semantics (NeutralExpr(..))
import PureScript.Backend.Optimizer.Syntax (BackendAccessor(..), BackendOperator(..), BackendOperator1(..), BackendOperator2(..), BackendSyntax(..), Pair(..))
import PureScript.Backend.Optimizer.Syntax as Syn
import Purust.Analysis.RecordLayouts (RecordFieldKind(..), TypedRecordLayouts, isAllCopyRecord, isFlatArrayRecord, isInlineCopyRecord, isStackEligibleRecord, lookupRecordFieldKind)
import Purust.CodeGen.Array.IntSliceCaps (onlyUsedAsIntArraySlice)
import Purust.CodeGen.Ir.Analysis (argLoopContext, continuesLoop, isEffectOrSTType, matchFusedOptCall, paramIsInvariantInSelfCalls)
import Purust.CodeGen.Ir.Core (dedupArgs, exprSizeWithin, hasTailSelfCall, inferTypeExpr, tcoLoopHead)
import Purust.CodeGen.Loop.ScalarRec (betaApplyTopLetRec)
import Purust.CodeGen.Prelude (maxNativeFunctionArity)
import Purust.CodeGen.ReuseContextOps (clearBranchTargets)
import Purust.CodeGen.TypeRepr (arrayIntrinsicCall, boxUnbox, closedRecordStruct, codegenExprTypeWithValueEnums, directCallName, exprChildren, exprMentionsVar, extractAbsParams, extractAllArgTypes, extractDirectAbsParams, extractFinalRetType, freeVariables, inlineJoinThunk, isEffectNode, leadingAbsArity, localIdentOf, localVarName, sanitizeIdent, stripCodegenWrappers, unwrapType)
import Purust.CodeGen.Types (ArrayIntrinsic(..), EmitExprFn, FusedOptCall(..), LoopContext, ReuseContext, UnboxedRetKind(..))
import Purust.DataLayout (ValueEnums)

type FlatRecFnParam =
  { idx :: Int
  , kind :: String
  , structName :: String
  , fieldSet :: Set String
  }

type FlatRecFnSpec =
  { params :: Array FlatRecFnParam
  , retStruct :: Maybe String
  , retFieldSet :: Set String
  , retType :: ExprType
  , isSelfRec :: Boolean
  , arity :: Int
  }

isCtorDefNode :: NeutralExpr -> Boolean
isCtorDefNode e = case stripCodegenWrappers e of
  NeutralExpr (CtorDef _ _ _ _) -> true
  _ -> false

-- | Extract `(params, body)` for a top-level function of `arity`, falling back
-- | to `betaApplyTopLetRec` for point-free wrappers like `keccakF1600 = go 0`.
extractFlatRecAbs
  :: String
  -> Map String ExprType
  -> Map String (Array (Tuple String ExprType))
  -> Boolean
  -> Array ExprType
  -> ExprType
  -> NeutralExpr
  -> Maybe (Tuple (Array String) NeutralExpr)
extractFlatRecAbs modNameStr aritiesMap globalClassFields isSelfRec argTypes retType expr =
  let
    arity = Array.length argTypes
    innerExpr = case expr of
      NeutralExpr (Typed _ inner) -> inner
      _ -> expr
  in case extractAbsParams arity innerExpr of
    Just res -> Just res
    Nothing
      | isSelfRec -> Nothing
      | otherwise ->
          let prefixArity = leadingAbsArity expr
          in if prefixArity > 0 && prefixArity < arity then do
               Tuple prefixParams body <- extractAbsParams prefixArity expr
               let prefixBound = Map.fromFoldable (Array.filter (\(Tuple nm _) -> nm /= "_") (Array.zip prefixParams (Array.take prefixArity argTypes)))
                   remTypes = Array.drop prefixArity argTypes
                   argNames = Array.mapWithIndex (\i _ -> "__purust_arg_" <> show i) remTypes
               applied <- betaApplyTopLetRec modNameStr aritiesMap globalClassFields prefixBound retType argNames remTypes body
               pure (Tuple (prefixParams <> argNames) applied)
             else do
               let argNames = Array.mapWithIndex (\i _ -> "__purust_arg_" <> show i) argTypes
               applied <- betaApplyTopLetRec modNameStr aritiesMap globalClassFields Map.empty retType argNames argTypes expr
               pure (Tuple argNames applied)

returnsDirectClosedRecLeaf :: NeutralExpr -> Boolean
returnsDirectClosedRecLeaf e = case stripCodegenWrappers e of
  NeutralExpr (Lit (LitRecord _)) -> true
  NeutralExpr (Update _ _) -> true
  NeutralExpr (Let _ _ _ b) -> returnsDirectClosedRecLeaf b
  NeutralExpr (Branch bs fb) ->
    returnsDirectClosedRecLeaf fb && Array.all (\(Pair _ arm) -> returnsDirectClosedRecLeaf arm) (NonEmptyArray.toArray bs)
  _ -> false

computeFlatRecFns
  :: forall r
   . TypedRecordLayouts
  -> Map String String
  -> ValueEnums
  -> String
  -> Set String
  -> Map String ExprType
  -> Map String (Array (Tuple String ExprType))
  -> Set String
  -> Set String
  -> Array { recursive :: Boolean, bindings :: Array (Tuple Ident NeutralExpr) | r }
  -> Map String FlatRecFnSpec
computeFlatRecFns typedLayouts renames valueEnums modNameStr knownShapes aritiesMap globalClassFields blockedNames unboxedRetNames groups =
  Map.fromFoldable $ Array.concatMap (\g ->
    if g.recursive && Array.length g.bindings /= 1 then []
    else Array.mapMaybe (\(Tuple (Ident rawNm) bExpr) -> do
      let rawSan = sanitizeIdent rawNm
          identName = modNameStr <> "_" <> rawSan
          isSelfRec = g.recursive && Array.length g.bindings == 1
      guard (rawSan /= "main" && not (Set.member identName blockedNames) && not (isCtorDefNode bExpr))
      inferredType <- Map.lookup identName aritiesMap
      let argTypes = extractAllArgTypes inferredType
          arity = Array.length argTypes
          retType = extractFinalRetType inferredType
      guard (arity >= 1 && arity <= maxNativeFunctionArity)
      guard (not (isEffectOrSTType retType))
      Tuple rawParams body <- extractFlatRecAbs modNameStr aritiesMap globalClassFields isSelfRec argTypes retType bExpr
      guard (not (isEffectNode body))
      let deduped = dedupArgs rawParams
          paramPairs = Array.zip deduped argTypes
          mbLoop = if isSelfRec then Just { name: identName, params: deduped, view: Nothing, tco: true, impl: Nothing, captures: [], int32Vars: Set.empty } else Nothing
          hasSelfTail = isSelfRec && hasTailSelfCall modNameStr mbLoop body
          returnsDirectOrSelfParam e = case stripCodegenWrappers e of
            NeutralExpr (Lit (LitRecord _)) -> true
            NeutralExpr (Update _ _) -> true
            NeutralExpr (Local _ _) -> isJust (Array.find (\p -> Just (sanitizeIdent p) == localVarName e) deduped)
            NeutralExpr (Let _ _ _ b) -> returnsDirectOrSelfParam b
            NeutralExpr (Branch bs fb) ->
              returnsDirectOrSelfParam fb && Array.all (\(Pair _ arm) -> returnsDirectOrSelfParam arm) (NonEmptyArray.toArray bs)
            NeutralExpr (App fn _) -> isSelfRec && directCallName modNameStr fn == Just identName
            _ -> false
          mbRetRec =
            if codegenExprTypeWithValueEnums valueEnums modNameStr true retType /= "crate::UnknownType" then Nothing
            else do
              r <- closedRecordStruct typedLayouts renames knownShapes retType
              let rFields = Array.fromFoldable r.fieldSet
              guard (r.structName /= "Record_a" && isStackEligibleRecord typedLayouts r.structName rFields)
              guard (isAllCopyRecord typedLayouts r.structName rFields || returnsDirectOrSelfParam body)
              pure r
      let hasLetRecUsing target = goL
            where
            goL e@(NeutralExpr syn) = case syn of
              LetRec _ binds lrBody ->
                Array.any (\(Tuple _ rhs) -> exprMentionsVar target rhs) (NonEmptyArray.toArray binds)
                  || goL lrBody
              Abs _ _ -> exprMentionsVar target e
              UncurriedAbs _ _ -> exprMentionsVar target e
              UncurriedEffectAbs _ _ -> exprMentionsVar target e
              EffectDefer _ -> exprMentionsVar target e
              _ -> Array.any goL (exprChildren e)
          nonCopyParamSafe pSan idx isInv rec =
            let recFields = Array.fromFoldable rec.fieldSet
            in if isAllCopyRecord typedLayouts rec.structName recFields then true
               else if isInv then
                 let escapes e = case stripCodegenWrappers e of
                       NeutralExpr (Accessor b (GetProp _)) | localVarName b == Just pSan -> false
                       NeutralExpr (Update b ps) | localVarName b == Just pSan ->
                         Array.any (\(Prop _ v) -> escapes v) ps
                       NeutralExpr (Local _ _) | localVarName e == Just pSan -> true
                       NeutralExpr (Let mbId lvl rhs b) ->
                         escapes rhs || (localIdentOf mbId lvl /= pSan && escapes b)
                       _ -> Array.any escapes (exprChildren e)
                 in not (escapes body)
               else
                 let directTailArg e = case stripCodegenWrappers e of
                       NeutralExpr (Lit (LitRecord _)) -> true
                       NeutralExpr (Update _ _) -> true
                       NeutralExpr (Local _ _) -> localVarName e == Just pSan
                       _ -> false
                     noBoxedEscape inTail e = case stripCodegenWrappers e of
                       NeutralExpr (Accessor b (GetProp _)) | localVarName b == Just pSan -> true
                       NeutralExpr (Update b ps) | localVarName b == Just pSan ->
                         inTail && Array.all (\(Prop _ v) -> noBoxedEscape false v) ps
                       NeutralExpr (Local _ _) | localVarName e == Just pSan ->
                         inTail && map _.structName mbRetRec == Just rec.structName
                       NeutralExpr (App fn args) | directCallName modNameStr fn == Just identName ->
                         inTail && Array.all (\(Tuple ai a) ->
                           if ai == idx then directTailArg a && noBoxedEscape true a
                           else noBoxedEscape false a
                         ) (Array.mapWithIndex Tuple (NonEmptyArray.toArray args))
                       NeutralExpr (Let mbId lvl rhs b) ->
                         noBoxedEscape false rhs && (localIdentOf mbId lvl == pSan || noBoxedEscape inTail b)
                       NeutralExpr (Branch bs fb) ->
                         noBoxedEscape inTail fb && Array.all (\(Pair cond arm) -> noBoxedEscape false cond && noBoxedEscape inTail arm) (NonEmptyArray.toArray bs)
                       _ -> not (Set.member pSan (freeVariables e)) || Array.all (noBoxedEscape false) (exprChildren e)
                 in noBoxedEscape true body
          specialParams = Array.catMaybes $ Array.mapWithIndex (\i (Tuple pRaw pTy) ->
            let pSan = sanitizeIdent pRaw
                isInv = not hasSelfTail || paramIsInvariantInSelfCalls modNameStr identName i pSan body
            in if pSan == "_" || codegenExprTypeWithValueEnums valueEnums modNameStr false pTy /= "crate::UnknownType" then Nothing
               else case unwrapType pTy of
                 Array elTy -> case closedRecordStruct typedLayouts renames knownShapes elTy of
                   Just rec | rec.structName /= "Record_a" && isFlatArrayRecord typedLayouts rec.structName (Array.fromFoldable rec.fieldSet) && isInv && not (hasLetRecUsing pSan body) && onlyUsedAsIntArraySlice modNameStr pSan body ->
                     Just { idx: i, kind: "slice", structName: rec.structName, fieldSet: rec.fieldSet }
                   _ -> Nothing
                 _ -> case closedRecordStruct typedLayouts renames knownShapes pTy of
                   Just rec | rec.structName /= "Record_a" && not (hasLetRecUsing pSan body) && isStackEligibleRecord typedLayouts rec.structName (Array.fromFoldable rec.fieldSet) && nonCopyParamSafe pSan i isInv rec ->
                     Just { idx: i, kind: if isInv then "rec" else "rec_own", structName: rec.structName, fieldSet: rec.fieldSet }
                   _ -> Nothing
          ) paramPairs
          hasSpecialParams = not (Array.null specialParams)
          retConflictsUnboxed = isNothing mbRetRec && Set.member identName unboxedRetNames
          isDirectClosedCtor =
            not isSelfRec
              && not hasSpecialParams
              && isJust mbRetRec
              && not (Set.member identName unboxedRetNames)
              && returnsDirectClosedRecLeaf body
      guard (not retConflictsUnboxed && (hasSpecialParams || isDirectClosedCtor))
      pure (Tuple identName
        { params: specialParams
        , retStruct: map _.structName mbRetRec
        , retFieldSet: fromMaybe Set.empty (map _.fieldSet mbRetRec)
        , retType
        , isSelfRec: hasSelfTail
        , arity
        })
    ) g.bindings
  ) groups

emitFlatRecCompanion
  :: { emitExpr :: EmitExprFn
     , renames :: Map String String
     , valueEnums :: ValueEnums
     , modNameStr :: String
     , allZeroArity :: Set String
     , reuseContext :: ReuseContext
     , mergedArities :: Map String ExprType
     , globalClassFields :: Map String (Array (Tuple String ExprType))
     , identName :: String
     , deduped :: Array String
     , argTypes :: Array ExprType
     , body :: NeutralExpr
     , spec :: FlatRecFnSpec
     }
  -> String
emitFlatRecCompanion { emitExpr, renames, valueEnums, modNameStr, allZeroArity, reuseContext, mergedArities, globalClassFields, identName, deduped, argTypes, body, spec } =
  let
    paramPairs = Array.zip deduped argTypes
    specByIdx = Map.fromFoldable (map (\p -> Tuple p.idx p) spec.params)
    pDecls = String.joinWith ", " $ Array.mapWithIndex (\i (Tuple pRaw pTy) ->
      let p = sanitizeIdent pRaw
      in case Map.lookup i specByIdx of
        Just sp
          | sp.kind == "slice" -> p <> ": &[purust_core::" <> sp.structName <> "]"
          | sp.kind == "rec_own" -> "mut " <> p <> ": purust_core::" <> sp.structName
          | otherwise -> p <> ": &purust_core::" <> sp.structName
        Nothing ->
          (if p == "_" then "" else "mut ") <> p <> ": " <> codegenExprTypeWithValueEnums valueEnums modNameStr true pTy
    ) paramPairs
    bound = Map.fromFoldable (map (\(Tuple k v) -> Tuple (if k == "_" then "_" else sanitizeIdent k) v) paramPairs)
    baseCtx = (clearBranchTargets reuseContext)
      { targetUnboxedRet = map UnboxedClosedRecord spec.retStruct }
    compCtx = Array.foldl (\ctx (Tuple i (Tuple pRaw _)) ->
      let p = sanitizeIdent pRaw
      in case Map.lookup i specByIdx of
        Just sp
          | sp.kind == "slice" ->
              ctx { flatRecSliceVars = Map.insert p { structName: sp.structName, fieldSet: sp.fieldSet, sliceVar: p } ctx.flatRecSliceVars }
          | sp.kind == "rec_own" ->
              ctx
                { directRecPtrVars = Map.insert p { structName: sp.structName, fieldSet: sp.fieldSet, ptrVar: "(&" <> p <> ")", isMut: false, stSlot: Nothing } ctx.directRecPtrVars
                , ownedDirectRecVars = Map.insert p p ctx.ownedDirectRecVars
                }
          | otherwise ->
              ctx { directRecPtrVars = Map.insert p { structName: sp.structName, fieldSet: sp.fieldSet, ptrVar: p, isMut: false, stSlot: Nothing } ctx.directRecPtrVars }
        Nothing -> ctx
    ) baseCtx (Array.mapWithIndex Tuple paramPairs)
    mbLoop =
      if spec.isSelfRec then
        Just { name: identName, params: deduped, view: Nothing, tco: true, impl: Nothing, captures: [], int32Vars: Set.empty }
      else Nothing
    rawBodyCode = emitExpr renames valueEnums modNameStr allZeroArity compCtx mbLoop mergedArities globalClassFields bound Set.empty false body
    typedBodyCode = case spec.retStruct of
      Just _ -> rawBodyCode
      Nothing ->
        if continuesLoop modNameStr mbLoop body then rawBodyCode
        else boxUnbox renames valueEnums globalClassFields modNameStr spec.retType (inferTypeExpr modNameStr mergedArities globalClassFields bound body) rawBodyCode
    finalBodyCode =
      if spec.isSelfRec then
        tcoLoopHead identName typedBodyCode <> "\n    break " <> typedBodyCode <> ";\n}"
      else typedBodyCode
    retRustTy = case spec.retStruct of
      Just sn -> "purust_core::" <> sn
      Nothing -> codegenExprTypeWithValueEnums valueEnums modNameStr true spec.retType
    inlineAttr = if exprSizeWithin 160 body then "#[inline]\n" else ""
  in
    inlineAttr <> "fn " <> identName <> "__flatrec(" <> pDecls <> ") -> " <> retRustTy <> " {\n" <>
    finalBodyCode <> "\n}\n\n"

-- | Attempt to lower a saturated call to a `flatRecFns` companion.
-- | Returns `{ callCode, retStruct, retFieldSet, retType }`.
tryEmitFlatRecCall
  :: { emitExpr :: EmitExprFn
     , renames :: Map String String
     , valueEnums :: ValueEnums
     , currentMod :: String
     , allZeroArity :: Set String
     , reuseContext :: ReuseContext
     , boxCtx :: ReuseContext
     , mbLoop :: Maybe LoopContext
     , aritiesMap :: Map String ExprType
     , globalClassFields :: Map String (Array (Tuple String ExprType))
     , bound :: Map String ExprType
     , alive :: Set String
     , targetUnboxed :: Maybe UnboxedRetKind
     , forDirectLet :: Boolean
     }
  -> NeutralExpr
  -> Array NeutralExpr
  -> Maybe { callCode :: String, retStruct :: Maybe String, retFieldSet :: Set String, retType :: ExprType }
tryEmitFlatRecCall { emitExpr, renames, valueEnums, currentMod, allZeroArity, reuseContext, boxCtx, mbLoop, aritiesMap, globalClassFields, bound, alive, targetUnboxed, forDirectLet } fn args = do
  fnNm <- directCallName currentMod fn
  spec <- Map.lookup fnNm reuseContext.flatRecFns
  guard (Array.length args == spec.arity)
  guard (not forDirectLet || isJust spec.retStruct)
  fnTy <- Map.lookup fnNm aritiesMap
  let argTys = extractAllArgTypes fnTy
  guard (Array.length argTys == spec.arity)
  let specByIdx = Map.fromFoldable (map (\p -> Tuple p.idx p) spec.params)
      argLoop = argLoopContext mbLoop
      isUnboxedProducer targetSn e = producesDirectClosedRec currentMod reuseContext targetSn e
      hasSliceParam = Array.any (\p -> p.kind == "slice") spec.params
      wantsUnboxed = case spec.retStruct of
        Just sn -> forDirectLet || targetUnboxed == Just (UnboxedClosedRecord sn)
        Nothing -> false
      hasUnboxedRecArg = Array.any (\p ->
        (p.kind == "rec" || p.kind == "rec_own") && case Array.index args p.idx of
          Just a -> isUnboxedProducer p.structName a
          Nothing -> false
      ) spec.params
  guard (hasSliceParam || wantsUnboxed || hasUnboxedRecArg)
  argCodes <- traverse (\i -> do
    arg <- Array.index args i
    paramTy <- Array.index argTys i
    let laterFvs = Array.foldl (\acc a -> Set.union acc (freeVariables a)) alive (Array.drop (i + 1) args)
    case Map.lookup i specByIdx of
      Just sp | sp.kind == "slice" -> do
        nm <- localVarName arg
        fr <- Map.lookup nm reuseContext.flatRecSliceVars
        guard (fr.structName == sp.structName)
        pure fr.sliceVar
      Just sp | sp.kind == "rec_own" ->
        case localVarName arg >>= \nm -> map (Tuple nm) (Map.lookup nm reuseContext.directRecPtrVars) of
          Just (Tuple nm dr) | dr.structName == sp.structName ->
            case Map.lookup nm reuseContext.ownedDirectRecVars of
              Just ov | not (Set.member nm laterFvs) -> pure ov
              _ -> pure ("(*(" <> dr.ptrVar <> ")).clone()")
          _ -> do
            guard (wantsUnboxed || isUnboxedProducer sp.structName arg || isInlineCopyRecord reuseContext.typedRecordLayouts sp.structName (Array.fromFoldable sp.fieldSet))
            let recCtx = boxCtx { targetUnboxedRet = Just (UnboxedClosedRecord sp.structName) }
            pure (emitExpr renames valueEnums currentMod allZeroArity recCtx argLoop aritiesMap globalClassFields bound laterFvs false arg)
      Just sp ->
        case localVarName arg >>= flip Map.lookup reuseContext.directRecPtrVars of
          Just dr | dr.structName == sp.structName -> pure dr.ptrVar
          _ -> do
            guard (wantsUnboxed || isUnboxedProducer sp.structName arg || isInlineCopyRecord reuseContext.typedRecordLayouts sp.structName (Array.fromFoldable sp.fieldSet))
            let recCtx = boxCtx { targetUnboxedRet = Just (UnboxedClosedRecord sp.structName) }
                raw = emitExpr renames valueEnums currentMod allZeroArity recCtx argLoop aritiesMap globalClassFields bound laterFvs false arg
            pure ("&(" <> raw <> ")")
      Nothing ->
        let raw = emitExpr renames valueEnums currentMod allZeroArity boxCtx argLoop aritiesMap globalClassFields bound laterFvs false arg
            argTy = inferTypeExpr currentMod aritiesMap globalClassFields bound arg
        in pure (boxUnbox renames valueEnums globalClassFields currentMod paramTy argTy raw)
  ) (Array.range 0 (spec.arity - 1))
  pure
    { callCode: fnNm <> "__flatrec(" <> String.joinWith ", " argCodes <> ")"
    , retStruct: spec.retStruct
    , retFieldSet: spec.retFieldSet
    , retType: spec.retType
    }

-- | True iff every occurrence of `target` (an `Array <structName>`) in `expr` is
-- | strictly an index/length read OR passed as a `&[structName]` slice argument
-- | to a `flatRecFns` companion.
onlyUsedAsFlatRecSlice :: String -> Map String FlatRecFnSpec -> String -> String -> NeutralExpr -> Boolean
onlyUsedAsFlatRecSlice currentMod flatRecFns targetStruct target = go
  where
  checkFlatRecCall fn args = case directCallName currentMod fn >>= flip Map.lookup flatRecFns of
    Just spec | Array.length args == spec.arity ->
      let sliceIdxSet = Set.fromFoldable (Array.mapMaybe (\p -> if p.kind == "slice" && p.structName == targetStruct then Just p.idx else Nothing) spec.params)
      in Array.all (\(Tuple i a) -> (Set.member i sliceIdxSet && localVarName a == Just target) || go a) (Array.mapWithIndex Tuple args)
    _ -> false
  go e@(NeutralExpr syn) =
    if not (Set.member target (freeVariables e)) then true
    else case matchFusedOptCall currentMod e of
      Just (OptArrayIndex arrE idxE) ->
        (localVarName arrE == Just target || go arrE) && go idxE
      _ -> case syn of
        Typed _ inner -> go inner
        Syn.TypeApp inner _ -> go inner
        PrimOp (Op2 OpArrayIndex arrE idxE) ->
          (localVarName arrE == Just target || go arrE) && go idxE
        PrimOp (Op1 OpArrayLength arrE) ->
          localVarName arrE == Just target || go arrE
        App fn args
          | directCallName currentMod fn == Just "Data_Array_length"
          , [ arrE ] <- NonEmptyArray.toArray args ->
              localVarName arrE == Just target || go arrE
          | directCallName currentMod fn == Just "Control_Bind_arrayBind"
          , [ arrE, cbE ] <- NonEmptyArray.toArray args ->
              go arrE && case stripCodegenWrappers cbE of
                NeutralExpr (Abs ps b) | NonEmptyArray.length ps == 1 ->
                  let Tuple mbId lvl = NonEmptyArray.head ps
                  in localIdentOf mbId lvl == target || go b
                NeutralExpr (UncurriedAbs ps b) | Array.length ps == 1 ->
                  case Array.head ps of
                    Just (Tuple mbId lvl) -> localIdentOf mbId lvl == target || go b
                    Nothing -> false
                _ -> false
          | checkFlatRecCall fn (NonEmptyArray.toArray args) -> true
        UncurriedApp fn args
          | directCallName currentMod fn == Just "Control_Bind_arrayBind"
          , [ arrE, cbE ] <- args ->
              go arrE && case stripCodegenWrappers cbE of
                NeutralExpr (Abs ps b) | NonEmptyArray.length ps == 1 ->
                  let Tuple mbId lvl = NonEmptyArray.head ps
                  in localIdentOf mbId lvl == target || go b
                NeutralExpr (UncurriedAbs ps b) | Array.length ps == 1 ->
                  case Array.head ps of
                    Just (Tuple mbId lvl) -> localIdentOf mbId lvl == target || go b
                    Nothing -> false
                _ -> false
          | checkFlatRecCall fn args -> true
        Local mbId lvl -> localIdentOf mbId lvl /= target
        Let mbId lvl v b ->
          let nm = localIdentOf mbId lvl
          in case inlineJoinThunk nm v b of
            Just inlined -> go inlined
            Nothing -> go v && (nm == target || go b)
        EffectBind mbId lvl v b ->
          go v && (localIdentOf mbId lvl == target || go b)
        LetRec _ _ _ -> false
        Abs _ _ -> false
        UncurriedAbs _ _ -> false
        UncurriedEffectAbs _ _ -> false
        _ -> Array.all go (exprChildren e)

-- | Collect up to 2 local or parameter `Array Record_R` variables referenced
-- | inside an `ArrayBindArray` body strictly as flat-record slices.
collectFlatRecSliceReads
  :: String
  -> ReuseContext
  -> Map String String
  -> ValueEnums
  -> Map String ExprType
  -> String
  -> NeutralExpr
  -> Array { varName :: String, structName :: String, fieldSet :: Set String, sliceVar :: String }
collectFlatRecSliceReads currentMod reuseContext renames valueEnums bound elParam body =
  if reuseContext.devMode then []
  else Array.take 2 $ Array.mapMaybe (\nm ->
    if nm == elParam || nm == "_"
      || Map.member nm reuseContext.flatRecSliceVars
      || Map.member nm reuseContext.boxedArraySliceVars
      || Map.member nm reuseContext.intArraySliceVars
      || Map.member nm reuseContext.numArraySliceVars
      || Map.member nm reuseContext.f32ArraySliceVars
      || Map.member nm reuseContext.unboxedVars
      || Map.member nm reuseContext.directRecPtrVars
    then Nothing
    else do
      ty <- Map.lookup nm bound
      guard (codegenExprTypeWithValueEnums valueEnums currentMod false ty == "crate::UnknownType")
      elTy <- case unwrapType ty of
        Array et -> Just et
        _ -> Nothing
      rec <- closedRecordStruct reuseContext.typedRecordLayouts renames reuseContext.knownRecordShapes elTy
      guard (rec.structName /= "Record_a")
      guard (isFlatArrayRecord reuseContext.typedRecordLayouts rec.structName (Array.fromFoldable rec.fieldSet))
      guard (onlyUsedAsFlatRecSlice currentMod reuseContext.flatRecFns rec.structName nm body)
      pure { varName: nm, structName: rec.structName, fieldSet: rec.fieldSet, sliceVar: "__ab_fsl_" <> nm }
  ) (Array.fromFoldable (freeVariables body))

-- | For a non-recursive top-level function, collect up to 1 `Array Record_R`
-- | parameter whose uses in `body` are strictly index/length reads or `&[Record_R]`
-- | slice args to `flatRecFns` companions.
collectTopLevelFlatRecSliceParams
  :: ValueEnums
  -> String
  -> ReuseContext
  -> Map String String
  -> Array (Tuple String ExprType)
  -> NeutralExpr
  -> Array { varName :: String, structName :: String, fieldSet :: Set String, sliceVar :: String }
collectTopLevelFlatRecSliceParams valueEnums currentMod reuseContext renames paramPairs body =
  if reuseContext.devMode || not (exprSizeWithin 220 body) then []
  else Array.take 1 $ Array.mapMaybe (\(Tuple pRaw pTy) -> do
    let pSan = sanitizeIdent pRaw
    guard (pSan /= "_")
    guard (codegenExprTypeWithValueEnums valueEnums currentMod false pTy == "crate::UnknownType")
    elTy <- case unwrapType pTy of
      Array et -> Just et
      _ -> Nothing
    rec <- closedRecordStruct reuseContext.typedRecordLayouts renames reuseContext.knownRecordShapes elTy
    guard (rec.structName /= "Record_a")
    guard (isFlatArrayRecord reuseContext.typedRecordLayouts rec.structName (Array.fromFoldable rec.fieldSet))
    guard (Set.member pSan (freeVariables body))
    guard (onlyUsedAsFlatRecSlice currentMod reuseContext.flatRecFns rec.structName pSan body)
    pure { varName: pSan, structName: rec.structName, fieldSet: rec.fieldSet, sliceVar: "__purust_fsl_" <> pSan }
  ) paramPairs

-- | True iff emitting `expr` with `targetUnboxedRet = Just (UnboxedClosedRecord targetSn)`
-- | constructs `purust_core::<targetSn>` natively on the stack without unboxing a `Value`.
producesDirectClosedRec :: String -> ReuseContext -> String -> NeutralExpr -> Boolean
producesDirectClosedRec currentMod reuseContext targetSn = go
  where
  go (NeutralExpr syn) = case syn of
    Typed _ inner -> go inner
    Syn.TypeApp inner _ -> go inner
    Lit (LitRecord _) -> true
    Local mbId lvl -> case Map.lookup (localIdentOf mbId lvl) reuseContext.directRecPtrVars of
      Just dr -> dr.structName == targetSn
      Nothing -> false
    Accessor base (GetProp k) -> case localVarName base >>= flip Map.lookup reuseContext.directRecPtrVars of
      Just dr | Set.member k dr.fieldSet -> case lookupRecordFieldKind reuseContext.typedRecordLayouts dr.structName k of
        Just (FieldRecord childSn _ _) -> childSn == targetSn
        _ -> false
      _ -> false
    Update base _ -> case localVarName base >>= flip Map.lookup reuseContext.directRecPtrVars of
      Just dr -> dr.structName == targetSn
      Nothing -> false
    Let _ _ _ b -> go b
    Branch bs fb -> go fb && Array.all (\(Pair _ arm) -> go arm) (NonEmptyArray.toArray bs)
    App fn args -> isDirectRecCall fn (NonEmptyArray.toArray args)
    UncurriedApp fn args -> isDirectRecCall fn args
    _ -> false
  isDirectRecCall fn args = case directCallName currentMod fn >>= flip Map.lookup reuseContext.flatRecFns of
    Just spec ->
      spec.retStruct == Just targetSn
        && Array.length args == spec.arity
        && Array.all (\p ->
             if p.kind /= "slice" then true
             else case Array.index args p.idx >>= localVarName >>= flip Map.lookup reuseContext.flatRecSliceVars of
               Just fr -> fr.structName == p.structName
               Nothing -> false
           ) spec.params
    Nothing -> case localVarName fn >>= flip Map.lookup reuseContext.localDirectFns of
      Just lf -> lf.unboxedRet == Just (UnboxedClosedRecord targetSn) && Array.length args == Array.length lf.paramTypes
      Nothing -> case localVarName fn >>= flip Map.lookup reuseContext.unboxedLocalRecs of
        Just (UnboxedClosedRecord sn) -> sn == targetSn
        _ -> false

-- | True iff evaluating an element of an inline record-literal array is pure
-- | and non-diverging (so unselected match arms may be skipped safely).
isPureDirectRecElem :: NeutralExpr -> Boolean
isPureDirectRecElem = go
  where
  go (NeutralExpr syn) = case syn of
    Typed _ inner -> go inner
    Syn.TypeApp inner _ -> go inner
    Local _ _ -> true
    Lit (LitRecord props) -> Array.all (\(Prop _ v) -> go v) props
    Lit (LitInt _) -> true
    Lit (LitNumber _) -> true
    Lit (LitBoolean _) -> true
    Lit (LitChar _) -> true
    Lit (LitString _) -> true
    Accessor base (GetProp _) -> go base
    PrimOp (Op1 _ a) -> go a
    PrimOp (Op2 _ a b) -> go a && go b
    _ -> false

-- | True iff `let target = val in body` should keep `target` unboxed on the
-- | stack as `purust_core::<structName>` in `directRecPtrVars`.
shouldUnboxClosedRecLet :: String -> ReuseContext -> String -> Set String -> String -> NeutralExpr -> Boolean
shouldUnboxClosedRecLet currentMod reuseContext structName fieldSet target body =
  isInlineCopyRecord reuseContext.typedRecordLayouts structName (Array.fromFoldable fieldSet)
    || onlyDirectUses body
  where
  checkFlatRecCall fn args = case directCallName currentMod fn >>= flip Map.lookup reuseContext.flatRecFns of
    Just spec | Array.length args == spec.arity ->
      let recIdxSet = Set.fromFoldable (Array.mapMaybe (\p -> if (p.kind == "rec" || p.kind == "rec_own") && p.structName == structName then Just p.idx else Nothing) spec.params)
      in Array.all (\(Tuple i a) -> (Set.member i recIdxSet && localVarName a == Just target) || onlyDirectUses a) (Array.mapWithIndex Tuple args)
    _ -> case localVarName fn >>= flip Map.lookup reuseContext.localDirectFns of
      Just lf | Array.length args == Array.length lf.paramTypes ->
        Array.all (\(Tuple i a) ->
          (case Map.lookup i lf.directRecParams of
            Just rp -> rp.structName == structName && localVarName a == Just target
            Nothing -> false) || onlyDirectUses a
        ) (Array.mapWithIndex Tuple args)
      _ -> false
  checkInlineArrayCb fn args = case arrayIntrinsicCall currentMod false fn args of
    Just (MapArray { fn: cb, arr }) -> onlyDirectUses arr && checkInlineCb cb
    Just (FilterArray { pred: cb, arr }) -> onlyDirectUses arr && checkInlineCb cb
    Just (AnyAllArray { pred: cb, arr }) -> onlyDirectUses arr && checkInlineCb cb
    Just (FoldArray { fn: cb, init, arr }) -> onlyDirectUses init && onlyDirectUses arr && checkInlineCb cb
    Just (FoldWithIndexArray { fn: cb, init, arr }) -> onlyDirectUses init && onlyDirectUses arr && checkInlineCb cb
    _ -> false
  checkInlineCb cb = case stripCodegenWrappers cb of
    NeutralExpr (Abs ps b) -> Array.any (\(Tuple m l) -> localIdentOf m l == target) (NonEmptyArray.toArray ps) || onlyDirectUses b
    NeutralExpr (UncurriedAbs ps b) -> Array.any (\(Tuple m l) -> localIdentOf m l == target) ps || onlyDirectUses b
    _ -> onlyDirectUses cb
  onlyDirectUses e@(NeutralExpr syn) =
    case syn of
      Typed _ inner -> onlyDirectUses inner
      Syn.TypeApp inner _ -> onlyDirectUses inner
      Accessor base (GetProp k) ->
        (localVarName base == Just target && Set.member k fieldSet) || onlyDirectUses base
      Update base props ->
        (localVarName base == Just target || onlyDirectUses base)
          && Array.all (\(Prop _ v) -> onlyDirectUses v) props
      App fn args | checkFlatRecCall fn (NonEmptyArray.toArray args) || checkInlineArrayCb fn (NonEmptyArray.toArray args) -> true
      UncurriedApp fn args | checkFlatRecCall fn args || checkInlineArrayCb fn args -> true
      Local mbId lvl -> localIdentOf mbId lvl /= target
      Let mbId lvl v b -> onlyDirectUses v && (localIdentOf mbId lvl == target || onlyDirectUses b)
      EffectBind mbId lvl v b -> onlyDirectUses v && (localIdentOf mbId lvl == target || onlyDirectUses b)
      Abs _ _ -> not (exprMentionsVar target e)
      UncurriedAbs _ _ -> not (exprMentionsVar target e)
      UncurriedEffectAbs _ _ -> not (exprMentionsVar target e)
      LetRec _ _ _ -> not (exprMentionsVar target e)
      _ -> Array.all onlyDirectUses (exprChildren e)

-- | Exact statically-proven output element count `K` (`1 <= K <= 32`) for an
-- | `ArrayBindArray` over a constant-length range or literal array.
exactSmallFlatBindLen :: String -> NeutralExpr -> NeutralExpr -> Maybe Int
exactSmallFlatBindLen currentMod arr body = do
  n <- constOuterLen arr
  m <- exactBodyPushCount body
  let total = n * m
  guard (total >= 1 && total <= 32)
  pure total
  where
  constOuterLen e = case stripCodegenWrappers e of
    NeutralExpr (UncurriedApp rFn [ loE, hiE ]) | directCallName currentMod rFn == Just "Data_Array_rangeImpl" ->
      rangeCount loE hiE
    NeutralExpr (App rFn rArgs)
      | directCallName currentMod rFn == Just "Data_Array_range"
      , [ loE, hiE ] <- NonEmptyArray.toArray rArgs ->
          rangeCount loE hiE
    NeutralExpr (Lit (LitArray xs)) ->
      let d = Array.length xs
      in if d >= 1 && d <= 32 then Just d else Nothing
    _ -> Nothing
  rangeCount loE hiE = case stripCodegenWrappers loE, stripCodegenWrappers hiE of
    NeutralExpr (Lit (LitInt a)), NeutralExpr (Lit (LitInt b)) ->
      let d = if a <= b then b - a + 1 else a - b + 1
      in if d >= 1 && d <= 32 then Just d else Nothing
    _, _ -> Nothing
  exactBodyPushCount e = case stripCodegenWrappers e of
    NeutralExpr (Lit (LitArray xs)) -> Just (Array.length xs)
    NeutralExpr (Let _ _ _ b) -> exactBodyPushCount b
    NeutralExpr (Branch bs fb) -> do
      m <- exactBodyPushCount fb
      guard (Array.all (\(Pair _ arm) -> exactBodyPushCount arm == Just m) (NonEmptyArray.toArray bs))
      pure m
    NeutralExpr (App bFn bArgs)
      | directCallName currentMod bFn == Just "Control_Bind_arrayBind"
      , [ innerArr, innerCb ] <- NonEmptyArray.toArray bArgs -> do
          n2 <- constOuterLen innerArr
          Tuple _ innerBody <- extractDirectAbsParams 1 innerCb
          m2 <- exactBodyPushCount innerBody
          let prod = n2 * m2
          guard (prod >= 1 && prod <= 32)
          pure prod
    NeutralExpr (UncurriedApp bFn [ innerArr, innerCb ])
      | directCallName currentMod bFn == Just "Control_Bind_arrayBind" -> do
          n2 <- constOuterLen innerArr
          Tuple _ innerBody <- extractDirectAbsParams 1 innerCb
          m2 <- exactBodyPushCount innerBody
          let prod = n2 * m2
          guard (prod >= 1 && prod <= 32)
          pure prod
    _ -> Nothing

-- | Find a dead, owned, non-borrowed `Array <targetStruct>` local/param referenced
-- | in `body` whose backing `FlatRecords` allocation can be safely overwritten in
-- | place (when unique `refcount == 1` and `len == K`) after computing into a
-- | stack buffer `[Record_R; K]`.
findReusableFlatRecSrc
  :: String
  -> ReuseContext
  -> Map String String
  -> ValueEnums
  -> Maybe LoopContext
  -> Map String ExprType
  -> Set String
  -> String
  -> String
  -> NeutralExpr
  -> NeutralExpr
  -> Maybe String
findReusableFlatRecSrc currentMod reuseContext renames valueEnums mbLoop bound alive elParam targetStruct arr body =
  if reuseContext.devMode then Nothing
  else Array.find isEligible (Array.fromFoldable (freeVariables body))
  where
  arrFvs = freeVariables arr
  isTcoParam nm = case mbLoop of
    Just l -> l.tco && Array.elem nm l.params
    Nothing -> false
  isEligible nm =
    nm /= elParam && nm /= "_"
      && not (Set.member nm alive)
      && not (Set.member nm arrFvs)
      && not (isTcoParam nm)
      && not (Set.member nm reuseContext.borrowedRefValVars)
      && not (Map.member nm reuseContext.unboxedVars)
      && not (Map.member nm reuseContext.intArraySliceVars)
      && not (Map.member nm reuseContext.numArraySliceVars)
      && not (Map.member nm reuseContext.f32ArraySliceVars)
      && not (Map.member nm reuseContext.boxedArraySliceVars)
      && not (Map.member nm reuseContext.adtArraySliceVars)
      && not (Map.member nm reuseContext.directRecPtrVars)
      && not (Map.member nm reuseContext.snocVecParams)
      && not (Map.member nm reuseContext.snocStrParams)
      && not (Map.member nm reuseContext.stackListParams)
      && not (Map.member nm reuseContext.twoListQueues)
      && not (Map.member nm reuseContext.worklistTupleParams)
      && not (Map.member nm reuseContext.intSTArrVars)
      && not (Map.member nm reuseContext.localDirectFns)
      && (case Map.lookup nm reuseContext.flatRecSliceVars of
            Just fr -> String.indexOf (Pattern "__sa_sl_") fr.sliceVar /= Just 0 && fr.sliceVar /= nm
            Nothing -> true)
      && case Map.lookup nm bound of
        Just ty ->
          codegenExprTypeWithValueEnums valueEnums currentMod false ty == "crate::UnknownType"
            && case unwrapType ty of
              Array elTy -> case closedRecordStruct reuseContext.typedRecordLayouts renames reuseContext.knownRecordShapes elTy of
                Just rec -> rec.structName == targetStruct
                Nothing -> false
              _ -> false
        Nothing -> false
