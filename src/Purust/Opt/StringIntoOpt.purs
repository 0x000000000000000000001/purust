-- | Cross-module `StringInto` export discovery and speculative `Maybe String` `__opt_into` companions.
module Purust.Opt.StringIntoOpt
  ( computeModuleExportedStringInto
  , computeModuleExportedStringIntoWithExports
  , computeSyncedLocalStringIntoFns
  , emitStringIntoWrapper
  , computeOptStringIntoFns
  , emitOptStringIntoCompanion
  , tryEmitSpeculativeOptPush
  ) where

import Prelude
import Control.Alternative (guard)
import Data.Array as Array
import Data.Array.NonEmpty as NonEmptyArray
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe, isNothing, maybe)
import Data.Newtype (unwrap)
import Data.Set as Set
import Data.String as String
import Data.String.Pattern (Pattern(..), Replacement(..))
import Data.Tuple (Tuple(..))
import PureScript.Backend.Optimizer.Convert (BackendBindingGroup, BackendModule)
import PureScript.Backend.Optimizer.CoreFn (Ann, ExprType(..), Ident(..), Module(..), ProperName(..), Qualified(..))
import PureScript.Backend.Optimizer.CoreFn as CoreFn
import PureScript.Backend.Optimizer.Semantics (NeutralExpr(..))
import PureScript.Backend.Optimizer.Syntax (BackendAccessor(..), BackendOperator(..), BackendOperator1(..), BackendOperator2(..), BackendSyntax(..), Pair(..))
import Purust.CodeGen.Ir.Core (dedupArgs, exprSizeWithin, inferTypeExpr)
import Purust.CodeGen.Loop.BorrowFns (computeModuleStrBorrowFnsWithExports)
import Purust.CodeGen.Loop.EffBorrow (inferPureValBorrowParams)
import Purust.CodeGen.ReuseContextOps (shadowReuseVars)
import Purust.CodeGen.TypeRepr (boxUnbox, codegenExprTypeWithValueEnums, directCallName, exprMentionsVar, extractAbsParams, extractAllArgTypes, extractFinalRetType, freeVariables, isEffectNode, localIdentOf, localVarName, sanitizeIdent, stripCodegenWrappers, unwrapType)
import Purust.CodeGen.Types (EmitExprFn, OptStringIntoSpec, ReuseContext, StringIntoSpec, UnboxedRetKind(..))
import Purust.DataLayout (ValueEnums)
import Purust.Opt.StringInto (computeStringIntoFns, emitExprIntoStringBuilder, hasStringBuildExpr, isSimpleCrossStringIntoRepr)

-- | Exported cross-module `__into` companions whose signatures are crate-independent.
computeModuleExportedStringInto
  :: ValueEnums
  -> Map.Map String ExprType
  -> Map.Map String (Set.Set Int)
  -> Map.Map String (Set.Set Int)
  -> Module Ann
  -> BackendModule
  -> Map.Map String StringIntoSpec
computeModuleExportedStringInto valueEnums globalArities modBor modRcPbor (Module coreFnMod) backendMod =
  computeModuleExportedStringIntoWithExports valueEnums globalArities (Set.union (Map.keys modBor) (Map.keys modRcPbor)) (Set.fromFoldable coreFnMod.exports) backendMod

computeModuleExportedStringIntoWithExports
  :: ValueEnums
  -> Map.Map String ExprType
  -> Set.Set String
  -> Set.Set Ident
  -> BackendModule
  -> Map.Map String StringIntoSpec
computeModuleExportedStringIntoWithExports valueEnums globalArities blockedBorNames exportedIdents backendMod =
  let modNameStr = String.replaceAll (Pattern ".") (Replacement "_") (unwrap backendMod.name)
      exportedNames = Set.map (\(Ident n) -> modNameStr <> "_" <> sanitizeIdent n) exportedIdents
  in if modNameStr == "Data_Map_Internal" || modNameStr == "Data_Map" || modNameStr == "Data_List_Types" || modNameStr == "Data_List" || modNameStr == "Data_String_CodePoints" then Map.empty
     else Map.fromFoldable $ Array.concatMap (\g ->
       Array.mapMaybe (\(Tuple (Ident rawNm) expr) ->
         let identName = modNameStr <> "_" <> sanitizeIdent rawNm
             fnTy = fromMaybe Any (Map.lookup identName globalArities)
             argTypes = extractAllArgTypes fnTy
             retType = extractFinalRetType fnTy
             innerExpr = case expr of
               NeutralExpr (Typed _ inner) -> inner
               _ -> expr
         in if rawNm == "main"
               || not (Set.member identName exportedNames)
               || Array.null argTypes
               || unwrapType retType /= String
               || Set.member identName blockedBorNames
               || isEffectNode innerExpr
               || not (Array.all (\ty -> isSimpleCrossStringIntoRepr (codegenExprTypeWithValueEnums valueEnums modNameStr true ty)) argTypes)
            then Nothing
            else case extractAbsParams (Array.length argTypes) innerExpr of
              Just (Tuple params body) | not (isEffectNode body) && hasStringBuildExpr modNameStr body ->
                let valBorrow = inferPureValBorrowParams valueEnums modNameStr identName (dedupArgs params) argTypes body
                in Just (Tuple identName { arity: Array.length argTypes, fnPath: "Purs_" <> modNameStr <> "::" <> identName <> "__into", isPublic: true, adtBorrow: Nothing, strBorrow: Nothing, valBorrow, asciiIdxs: [] })
              _ -> Nothing
       ) g.bindings
     ) backendMod.bindings

-- | Sync local `stringIntoFns` with `computeModuleExportedStringInto` so every
-- | cross-module advertised `pub fn <name>__into` is emitted with identical ABI.
computeSyncedLocalStringIntoFns
  :: ValueEnums
  -> Map.Map String ExprType
  -> Map.Map String (Array (Tuple String ExprType))
  -> Map.Map String (Set.Set Int)
  -> Set.Set String
  -> BackendModule
  -> ValueEnums
  -> String
  -> Map.Map String ExprType
  -> Map.Map String (Set.Set Int)
  -> Map.Map String { paramIdx :: Int, adtRepr :: String, innerAdt :: String, rcBorrow :: Boolean }
  -> Map.Map String (Array Int)
  -> Set.Set Ident
  -> Set.Set String
  -> Array (BackendBindingGroup Ident NeutralExpr)
  -> Map.Map String StringIntoSpec
computeSyncedLocalStringIntoFns inputValueEnums inputArities globalClassFields externalStrBorrowFns exportedPborrowFns inputMod valueEnums modNameStr aritiesMap strBorrowFns adtBorrowFns sborrowAsciiFns exportedIdents blockedNames namedGroups =
  let exportedStrBor = computeModuleStrBorrowFnsWithExports inputArities globalClassFields externalStrBorrowFns exportedIdents inputMod
      exportedRaw = computeModuleExportedStringIntoWithExports inputValueEnums inputArities (Set.union (Map.keys exportedStrBor) exportedPborrowFns) exportedIdents inputMod
      exportedLocal = Map.fromFoldable (map (\(Tuple identName s) -> Tuple identName (s { fnPath = identName <> "__into" })) (Map.toUnfoldable exportedRaw :: Array (Tuple String StringIntoSpec)))
      rawLocal = computeStringIntoFns valueEnums modNameStr aritiesMap strBorrowFns adtBorrowFns sborrowAsciiFns exportedIdents blockedNames namedGroups
      privateLocal = map (\s -> s { isPublic = false }) rawLocal
  in Map.union exportedLocal privateLocal

-- | Fallback public `__into` wrapper when an intra-module rewrite leaves no
-- | direct lambda body for an exported cross-module `StringIntoSpec`.
emitStringIntoWrapper
  :: ValueEnums
  -> String
  -> String
  -> StringIntoSpec
  -> Array (Tuple String ExprType)
  -> String
emitStringIntoWrapper valueEnums modNameStr identName spec paramPairs =
  let paramDecls = Array.mapWithIndex (\i (Tuple pName ty) ->
        let p = sanitizeIdent pName
            tyStr = if Set.member i spec.valBorrow then "&crate::UnknownType" else codegenExprTypeWithValueEnums valueEnums modNameStr true ty
        in p <> ": " <> tyStr
      ) paramPairs
      callArgs = Array.mapWithIndex (\i (Tuple pName _) ->
        let p = sanitizeIdent pName
        in if Set.member i spec.valBorrow then "(*" <> p <> ").clone()" else p
      ) paramPairs
  in "#[inline]\npub fn " <> identName <> "__into(" <> String.joinWith ", " (Array.snoc paramDecls "__purust_out: &mut String") <> ") {\n    __purust_out.push_str(" <> identName <> "(" <> String.joinWith ", " callArgs <> ").as_str());\n}\n\n"

stripForAll :: ExprType -> ExprType
stripForAll (ForAll _ t) = stripForAll t
stripForAll t = t

isMaybeStringType :: ExprType -> Boolean
isMaybeStringType ty = case stripForAll ty of
  ADT "Maybe" _ [ el ] -> unwrapType el == String
  CoreFn.TypeApp f [ el ] -> case unwrapType f of
    ADT "Maybe" _ _ -> unwrapType el == String
    _ -> false
  _ -> false

-- | Recognize pure `Maybe String` branches whose leaves are `Just strExpr`,
-- | `Nothing`, or `Fail` (e.g., `formatScalarOpt`).
isOptStringBody :: String -> NeutralExpr -> Boolean
isOptStringBody modNameStr = go
  where
  go e = case stripCodegenWrappers e of
    NeutralExpr (CtorSaturated _ _ (ProperName "Maybe") (Ident "Just") [ Tuple _ _ ]) -> true
    NeutralExpr (CtorSaturated _ _ (ProperName "Maybe") (Ident "Nothing") []) -> true
    NeutralExpr (App fn args) -> case directCallName modNameStr fn, NonEmptyArray.toArray args of
      Just "Data_Maybe_Just", [ _ ] -> true
      _, _ -> false
    NeutralExpr (Var _) -> directCallName modNameStr e == Just "Data_Maybe_Nothing"
    NeutralExpr (Fail _) -> true
    NeutralExpr (Branch pairs def) ->
      Array.all (\(Pair _ arm) -> go arm) (NonEmptyArray.toArray pairs) && go def
    NeutralExpr (Let _ _ _ b) -> go b
    _ -> false

-- | Discover local top-level `Maybe String` functions eligible for a speculative
-- | `fn <name>__opt_into(..., __purust_out: &mut String) -> bool` companion.
computeOptStringIntoFns
  :: String
  -> Map.Map String ExprType
  -> Map.Map String UnboxedRetKind
  -> Set.Set String
  -> Array (BackendBindingGroup Ident NeutralExpr)
  -> Map.Map String OptStringIntoSpec
computeOptStringIntoFns modNameStr aritiesMap unboxedRetFns blockedNames groups =
  Map.fromFoldable $ Array.concatMap (\g ->
    if g.recursive then []
    else Array.mapMaybe (\(Tuple (Ident rawNm) expr) ->
      let identName = modNameStr <> "_" <> sanitizeIdent rawNm
          fnTy = fromMaybe Any (Map.lookup identName aritiesMap)
          argTypes = extractAllArgTypes fnTy
          retType = extractFinalRetType fnTy
          isMbStr = isMaybeStringType retType || Map.lookup identName unboxedRetFns == Just (UnboxedMaybe String)
          innerExpr = case expr of
            NeutralExpr (Typed _ inner) -> inner
            _ -> expr
      in if rawNm == "main"
            || Array.null argTypes
            || not isMbStr
            || Set.member identName blockedNames
            || isEffectNode innerExpr
         then Nothing
         else case extractAbsParams (Array.length argTypes) innerExpr of
           Just (Tuple _ body) | not (isEffectNode body) && isOptStringBody modNameStr body ->
             Just (Tuple identName { arity: Array.length argTypes, fnName: identName <> "__opt_into", adtBorrow: Nothing, strBorrow: Nothing })
           _ -> Nothing
    ) g.bindings
  ) groups

emitOptStringIntoCompanion
  :: EmitExprFn
  -> Map.Map String String
  -> ValueEnums
  -> String
  -> Set.Set String
  -> ReuseContext
  -> Map.Map String ExprType
  -> Map.Map String (Array (Tuple String ExprType))
  -> Map.Map String ExprType
  -> String
  -> Array (Tuple String ExprType)
  -> NeutralExpr
  -> String
emitOptStringIntoCompanion emitExpr renames valueEnums modNameStr allZeroArity reuseContext aritiesMap globalClassFields bound identName paramPairs body =
  case Map.lookup identName reuseContext.optStringIntoFns of
    Nothing -> ""
    Just spec ->
      let
        paramDecls = map (\(Tuple pName ty) ->
          let p = sanitizeIdent pName
              tyStr = codegenExprTypeWithValueEnums valueEnums modNameStr true ty
          in (if p == "_" then "" else "mut ") <> p <> ": " <> tyStr
        ) paramPairs
        allParams = String.joinWith ", " (paramDecls <> [ "__purust_out: &mut String" ])
        fnReuse = reuseContext { targetStrOut = Nothing, targetArrayPush = Nothing, targetUnboxedRet = Nothing }
        boxTo targetTy curR curB curAlive e =
          let raw = emitExpr renames valueEnums modNameStr allZeroArity curR Nothing aritiesMap globalClassFields curB curAlive false e
          in boxUnbox renames valueEnums globalClassFields modNameStr targetTy (inferTypeExpr modNameStr aritiesMap globalClassFields curB e) raw
        goOpt curR curB curAlive e = case stripCodegenWrappers e of
          NeutralExpr (CtorSaturated _ _ (ProperName "Maybe") (Ident "Just") [ Tuple _ inner ]) ->
            "{\n" <> emitExprIntoStringBuilder emitExpr renames valueEnums modNameStr allZeroArity aritiesMap globalClassFields "__purust_out" curR curB curAlive inner <> "\ntrue\n}"
          NeutralExpr (App fn args)
            | directCallName modNameStr fn == Just "Data_Maybe_Just"
            , [ inner ] <- NonEmptyArray.toArray args ->
                "{\n" <> emitExprIntoStringBuilder emitExpr renames valueEnums modNameStr allZeroArity aritiesMap globalClassFields "__purust_out" curR curB curAlive inner <> "\ntrue\n}"
          NeutralExpr (CtorSaturated _ _ (ProperName "Maybe") (Ident "Nothing") []) -> "false"
          NeutralExpr (Var _) | directCallName modNameStr e == Just "Data_Maybe_Nothing" -> "false"
          NeutralExpr (Fail _) -> "unimplemented!()"
          NeutralExpr (Branch pairs def) ->
            let pArr = NonEmptyArray.toArray pairs
                emitArm i (Pair c arm) =
                  let restFvs = Set.union (freeVariables def) (Array.foldl (\acc (Pair c2 a2) -> Set.union acc (Set.union (freeVariables c2) (freeVariables a2))) Set.empty (Array.drop (i + 1) pArr))
                      cCode = boxTo Boolean curR curB (Set.unions [ curAlive, freeVariables arm, restFvs ]) c
                  in "if " <> cCode <> " {\n" <> goOpt curR curB curAlive arm <> "\n}"
            in String.joinWith " else " (Array.mapWithIndex emitArm pArr) <> " else {\n" <> goOpt curR curB curAlive def <> "\n}"
          NeutralExpr (Let mbId lvl val b) ->
            let lNm = localIdentOf mbId lvl
                valTy = inferTypeExpr modNameStr aritiesMap globalClassFields curB val
                valAlive = Set.union curAlive (Set.delete lNm (freeVariables b))
                valCode = boxTo valTy curR curB valAlive val
                bR = shadowReuseVars [ lNm ] curR
                bB = Map.insert lNm valTy curB
            in "{\n    let mut " <> lNm <> " = " <> valCode <> ";\n" <> goOpt bR bB curAlive b <> "\n}"
          _ -> "false"
        bodyCode = goOpt fnReuse bound Set.empty body
        inlineAttr = if exprSizeWithin 120 body then "#[inline]\n" else ""
      in inlineAttr <> "fn " <> spec.fnName <> "(" <> allParams <> ") -> bool {\n" <> bodyCode <> "\n}\n\n"

-- | Speculative `Maybe String` builder fusion:
-- | Matches 1 or 2 `let m_i = optIntoFn(...)` bindings followed by
-- | `if isJust m0 [&& isJust m1] then (let s = p0 <> fromJust m0 [<> p1 <> fromJust m1] <> p2 in STArray.push s sb) else fallback`
-- | where `sb` is a `strBuilderVars` with `sep == ""`. Streams directly into `sb`
-- | with `sb.truncate(mark)` rollback on `false` (ZERO heap allocations!).
tryEmitSpeculativeOptPush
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
  -> Boolean
  -> String
  -> NeutralExpr
  -> NeutralExpr
  -> Maybe String
tryEmitSpeculativeOptPush emitExpr renames valueEnums currentMod allZeroArity reuseContext aritiesMap globalClassFields bound alive inEffectBlock m0Name m0Val m0Body = do
  guard (inEffectBlock && not (Map.isEmpty reuseContext.strBuilderVars) && not (Map.isEmpty reuseContext.optStringIntoFns))
  call0 <- matchOptIntoCall m0Val
  -- Try 2-arg pattern first, then 1-arg pattern
  case matchTwoOptPattern call0 m0Body of
    Just plan2 -> Just (emitPlan2 plan2)
    Nothing -> map emitPlan1 (matchOneOptPattern call0 m0Body)
  where
  matchOptIntoCall e = case stripCodegenWrappers e of
    NeutralExpr (App fn args)
      | Just fNm <- directCallName currentMod fn
      , Just spec <- Map.lookup fNm reuseContext.optStringIntoFns
      , argsArr <- NonEmptyArray.toArray args
      , Array.length argsArr == spec.arity ->
          let argTys = maybe [] extractAllArgTypes (Map.lookup fNm aritiesMap)
          in Just { spec, args: argsArr, argTys }
    _ -> Nothing

  isJustTagOf v e = case stripCodegenWrappers e of
    NeutralExpr (PrimOp (Op1 (OpIsTag (Qualified _ (Ident "Just"))) subj)) ->
      localVarName subj == Just v
    _ -> false

  isNothingTagOf v e = case stripCodegenWrappers e of
    NeutralExpr (PrimOp (Op1 (OpIsTag (Qualified _ (Ident "Nothing"))) subj)) ->
      localVarName subj == Just v
    _ -> false

  isFromJustOf v e = case stripCodegenWrappers e of
    NeutralExpr (Accessor subj (GetCtorField _ _ (ProperName "Maybe") (Ident "Just") _ 0)) ->
      localVarName subj == Just v
    _ -> false

  matchPushStr e = case stripCodegenWrappers e of
    NeutralExpr (EffectDefer inner) -> matchPushStr inner
    NeutralExpr (UncurriedEffectAbs [] inner) -> matchPushStr inner
    NeutralExpr (Let mbId lvl lVal lBody) ->
      let lNm = localIdentOf mbId lvl
      in case matchPushStr lBody of
        Just p
          | localVarName p.valExpr == Just lNm
          , lNm /= p.sbName
          , maybe true (not <<< exprMentionsVar lNm) p.tailExpr ->
            Just (p { valExpr = lVal })
        _ -> Nothing
    NeutralExpr (EffectBind mbId lvl ebVal ebRest) ->
      let ebNm = localIdentOf mbId lvl
      in case matchPushStr ebVal of
        Just p
          | isNothing p.tailExpr
          , ebNm == "_" || not (exprMentionsVar ebNm ebRest)
          , not (exprMentionsVar m0Name ebRest) ->
            Just (p { tailExpr = Just ebRest })
        _ -> Nothing
    NeutralExpr (App fn args)
      | directCallName currentMod fn == Just "Data_Array_ST_push"
      , [ vE, arrE ] <- NonEmptyArray.toArray args
      , Just sbNm <- localVarName arrE
      , Just sb <- Map.lookup sbNm reuseContext.strBuilderVars
      , sb.sep == "" -> Just { sbName: sbNm, sbVar: sb.sbVar, valExpr: vE, tailExpr: Nothing }
    NeutralExpr (UncurriedEffectApp fn [ vE, arrE ])
      | directCallName currentMod fn == Just "Data_Array_ST_pushImpl"
      , Just sbNm <- localVarName arrE
      , Just sb <- Map.lookup sbNm reuseContext.strBuilderVars
      , sb.sep == "" -> Just { sbName: sbNm, sbVar: sb.sbVar, valExpr: vE, tailExpr: Nothing }
    _ -> Nothing

  flattenAppend e = case stripCodegenWrappers e of
    NeutralExpr (PrimOp (Op2 OpStringAppend l r)) -> flattenAppend l <> flattenAppend r
    NeutralExpr (App fn args)
      | directCallName currentMod fn == Just "Data_Semigroup_concatString"
      , [ l, r ] <- NonEmptyArray.toArray args -> flattenAppend l <> flattenAppend r
    other -> [ other ]

  isTotalPrePart blockedVars e =
    Set.isEmpty (Set.intersection blockedVars (freeVariables e)) && goT e
    where
    goT x = case stripCodegenWrappers x of
      NeutralExpr (Lit _) -> true
      NeutralExpr (Local _ _) -> true
      NeutralExpr (PrimOp (Op2 OpStringAppend l r)) -> goT l && goT r
      _ -> false

  isPurePart blockedVars e =
    not (isEffectNode e)
      && Set.isEmpty (Set.intersection blockedVars (freeVariables e))

  splitAroundOne v parts =
    let idxMb = Array.findIndex (isFromJustOf v) parts
    in do
      idx <- idxMb
      let pre = Array.take idx parts
          post = Array.drop (idx + 1) parts
          blk = Set.singleton v
      guard (Array.all (isTotalPrePart blk) pre && Array.all (isPurePart blk) post)
      pure { pre, post }

  splitAroundTwo v0 v1 parts = do
    i0 <- Array.findIndex (isFromJustOf v0) parts
    i1 <- Array.findIndex (isFromJustOf v1) parts
    guard (i0 < i1)
    let p0 = Array.take i0 parts
        p1 = Array.slice (i0 + 1) i1 parts
        p2 = Array.drop (i1 + 1) parts
        blk = Set.fromFoldable [ v0, v1 ]
    guard (Array.all (isTotalPrePart blk) p0 && Array.all (isTotalPrePart blk) p1 && Array.all (isPurePart blk) p2)
    pure { p0, p1, p2 }

  matchTwoOptPattern call0 e = case stripCodegenWrappers e of
    NeutralExpr (Let m1Id m1Lvl m1Val m1Body) -> do
      let m1Name = localIdentOf m1Id m1Lvl
      guard (m1Name /= m0Name && not (exprMentionsVar m0Name m1Val))
      call1 <- matchOptIntoCall m1Val
      case stripCodegenWrappers m1Body of
        NeutralExpr (Branch pairs def)
          | [ Pair cond thenArm ] <- NonEmptyArray.toArray pairs
          , NeutralExpr (PrimOp (Op2 OpBooleanAnd c0 c1)) <- stripCodegenWrappers cond
          , isJustTagOf m0Name c0 && isJustTagOf m1Name c1
          , not (exprMentionsVar m0Name def) && not (exprMentionsVar m1Name def) -> do
              pushed <- matchPushStr thenArm
              guard (maybe true (not <<< exprMentionsVar m1Name) pushed.tailExpr)
              sp <- splitAroundTwo m0Name m1Name (flattenAppend pushed.valExpr)
              pure { call0, call1, sbVar: pushed.sbVar, p0: sp.p0, p1: sp.p1, p2: sp.p2, tailExpr: pushed.tailExpr, fallback: def }
        _ -> Nothing
    _ -> Nothing

  matchOneOptPattern call0 e = case stripCodegenWrappers e of
    NeutralExpr (Branch pairs def) ->
      let mbArms = case NonEmptyArray.toArray pairs of
            [ Pair cond thenArm ] | isJustTagOf m0Name cond -> Just { thenArm, elseArm: def }
            [ Pair nCond elseArm ] | isNothingTagOf m0Name nCond -> Just { thenArm: def, elseArm }
            [ Pair cond thenArm, Pair nCond elseArm ]
              | isJustTagOf m0Name cond && isNothingTagOf m0Name nCond -> Just { thenArm, elseArm }
            [ Pair nCond elseArm, Pair cond thenArm ]
              | isNothingTagOf m0Name nCond && isJustTagOf m0Name cond -> Just { thenArm, elseArm }
            _ -> Nothing
      in do
        { thenArm, elseArm } <- mbArms
        guard (not (exprMentionsVar m0Name elseArm))
        pushed <- matchPushStr thenArm
        sp <- splitAroundOne m0Name (flattenAppend pushed.valExpr)
        pure { call0, sbVar: pushed.sbVar, pre: sp.pre, post: sp.post, tailExpr: pushed.tailExpr, fallback: elseArm }
    _ -> Nothing

  boxCtx = reuseContext { targetArrayPush = Nothing, targetUnboxedRet = Nothing, targetUnboxedEffScalar = Nothing, targetStrOut = Nothing }

  emitCallArgs call extraAlive =
    let argsFree = map freeVariables call.args
    in Array.mapWithIndex (\i arg ->
         let argAlive = Set.union extraAlive (Array.foldl Set.union Set.empty (Array.drop (i + 1) argsFree))
             pTy = fromMaybe Any (Array.index call.argTys i)
             raw = emitExpr renames valueEnums currentMod allZeroArity boxCtx Nothing aritiesMap globalClassFields bound argAlive false arg
         in boxUnbox renames valueEnums globalClassFields currentMod pTy (inferTypeExpr currentMod aritiesMap globalClassFields bound arg) raw
       ) call.args

  emitParts sbVar parts extraAlive =
    let partsFree = map freeVariables parts
    in String.joinWith "\n" $ Array.mapWithIndex (\i p ->
         let pAlive = Set.union extraAlive (Array.foldl Set.union Set.empty (Array.drop (i + 1) partsFree))
         in emitExprIntoStringBuilder emitExpr renames valueEnums currentMod allZeroArity aritiesMap globalClassFields sbVar boxCtx bound pAlive p
       ) parts

  emitTail mbTail = case mbTail of
    Just tE -> emitExpr renames valueEnums currentMod allZeroArity reuseContext Nothing aritiesMap globalClassFields bound alive inEffectBlock tE
    Nothing -> if reuseContext.strBuilderDiscardRet then "()" else "crate::Value::Unit"

  emitFallback fb =
    emitExpr renames valueEnums currentMod allZeroArity reuseContext Nothing aritiesMap globalClassFields bound alive inEffectBlock fb

  emitPlan1 p =
    let tailFree = maybe alive (\t -> Set.union alive (freeVariables t)) p.tailExpr
        fbFree = Set.union alive (freeVariables p.fallback)
        postFree = Set.unions [ tailFree, fbFree, Set.unions (map freeVariables p.post) ]
        call0Args = emitCallArgs p.call0 postFree
        preCode = emitParts p.sbVar p.pre (Set.union postFree (Set.unions (map freeVariables p.call0.args)))
        postCode = emitParts p.sbVar p.post tailFree
        tailCode = emitTail p.tailExpr
        fbCode = emitFallback p.fallback
    in "{\n    let __sb_mark: usize = " <> p.sbVar <> ".len();\n    " <> preCode <> "\n    if " <> p.call0.spec.fnName <> "(" <> String.joinWith ", " (Array.snoc call0Args ("&mut *" <> p.sbVar)) <> ") {\n        " <> postCode <> "\n        " <> tailCode <> "\n    } else {\n        " <> p.sbVar <> ".truncate(__sb_mark);\n        " <> fbCode <> "\n    }\n}"

  emitPlan2 p =
    let tailFree = maybe alive (\t -> Set.union alive (freeVariables t)) p.tailExpr
        fbFree = Set.union alive (freeVariables p.fallback)
        p2Free = Set.unions [ tailFree, fbFree, Set.unions (map freeVariables p.p2) ]
        c1Free = Set.union p2Free (Set.unions (map freeVariables p.call1.args))
        p1Free = Set.union c1Free (Set.unions (map freeVariables p.p1))
        c0Free = Set.union p1Free (Set.unions (map freeVariables p.call0.args))
        p0Code = emitParts p.sbVar p.p0 c0Free
        call0Args = emitCallArgs p.call0 p1Free
        p1Code = emitParts p.sbVar p.p1 c1Free
        call1Args = emitCallArgs p.call1 p2Free
        p2Code = emitParts p.sbVar p.p2 tailFree
        tailCode = emitTail p.tailExpr
        fbCode = emitFallback p.fallback
    in "{\n    let __sb_mark: usize = " <> p.sbVar <> ".len();\n    " <> p0Code <> "\n    if " <> p.call0.spec.fnName <> "(" <> String.joinWith ", " (Array.snoc call0Args ("&mut *" <> p.sbVar)) <> ") {\n        " <> p1Code <> "\n        if " <> p.call1.spec.fnName <> "(" <> String.joinWith ", " (Array.snoc call1Args ("&mut *" <> p.sbVar)) <> ") {\n            " <> p2Code <> "\n            " <> tailCode <> "\n        } else {\n            " <> p.sbVar <> ".truncate(__sb_mark);\n            " <> fbCode <> "\n        }\n    } else {\n        " <> p.sbVar <> ".truncate(__sb_mark);\n        " <> fbCode <> "\n    }\n}"
