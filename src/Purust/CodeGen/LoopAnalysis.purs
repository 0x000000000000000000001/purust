-- | Borrowing, direct-Effect, unboxed-return, higher-order specialization, and closed-loop cell analyzers.
module Purust.CodeGen.LoopAnalysis
  ( borrowedReadVars
  , isBorrowableLocal
  , consumedConstructorSource
  , ownedFieldSources
  , rewriteOwnedFields
  , reuseTestedNullaries
  , computeDirectEffFns
  , analyzeScalarTailRecRecord
  , tailRecPureCall
  , extractLetRecAbs
  , betaApplyTopLetRec
  , computeStrBorrowFns
  , computeModuleStrBorrowFns
  , computeAdtBorrowFns
  , analyzeClosedLoopCellWithSelf
  , wrapClosedLoopCell
  , wrapClosedLoopCellWithSelf
  , wrapClosedLoopCellWithSelfParams
  , canDirectSlotMutate
  , onlyBorrowedRefPropUses
  , extractFusedRegexMatchFirstLenBranch
  , convertUnboxedRet
  , computeUnboxedRetFns
  , detectUnboxedLetKind
  , matchUnboxedVarTagTest
  , emitUnboxedVarAs
  , matchUnboxedVarBorrowedAdt
  , matchUnboxedVarField
  , computeHoSpecFns
  , computeLocalEqWorkers
  , computeRevAccListBuilders
  ) where

import Prelude
import Control.Alternative (guard)
import PureScript.Backend.Optimizer.Syntax (BackendSyntax(..), BackendAccessor(..), BackendOperator(..), BackendOperator1(..), BackendOperator2(..), BackendOperatorOrd(..), BackendEffect(..), Pair(..), Level(..))
import PureScript.Backend.Optimizer.Syntax as Syn
import PureScript.Backend.Optimizer.Convert (BackendModule, BackendBindingGroup)
import PureScript.Backend.Optimizer.Semantics (NeutralExpr(..))
import Purust.CodeGen.Prelude (maxNativeFunctionArity)
import Purust.ShareNullaries (reuseNullaries)
import Purust.OwnedFields (OwnedFields, fieldSources, rewriteFields)
import Purust.RecordLayouts (TypedRecordLayouts)
import Purust.DataLayout (ValueEnums)
import Purust.ListIntrinsics as ListIntrinsics
import Purust.MapIntrinsics as MapIntrinsics
import PureScript.Backend.Optimizer.CoreFn (Ann, ExprType(..), Ident(..), Literal(..), Module(..), ModuleName(..), ProperName(..), Prop(..), Qualified(..))
import PureScript.Backend.Optimizer.CoreFn as CoreFn
import Data.String as String
import Data.String.CodeUnits as SCU
import Data.Array as Array
import Data.Array.NonEmpty as NonEmptyArray
import Data.Traversable (traverse)
import Data.Newtype (unwrap)
import Data.Tuple (Tuple(..))
import Data.Set (Set)
import Data.Set as Set
import Data.Map (Map)
import Data.Map as Map
import Data.String.Pattern (Pattern(..), Replacement(..))
import Data.Maybe (Maybe(..), fromMaybe, isJust, isNothing)
import Purust.CodeGen.Types (UnboxedRetKind(..), STArrElemKind(..), DirectEffFnInfo, ReuseContext, LoopContext, PureTailRecKind(..), ScalarFieldInfo, FusedOptCall(..), ClosedLoopCell(..), RevAccListBuilder)
import Purust.CodeGen.TypeRepr (stArrElemType, stArrBufVariant, recordStructName, unwrapType, codegenExprTypeWithValueEnums, exprMentionsVar, boxUnbox, extractAllArgTypes, extractFinalRetType, extractAbsParams, leadingAbsArity, exprChildren, boundNames, stripCodegenWrappers, directCallName, isEffectNode, inlineLeadingJoins, inlineJoinThunk, localVarName, freeVariables, sanitizeIdent, strVarIsBorrowSafe, sharedAdtUnboxInner, normalizeUnboxedFieldTy, unboxedRetRustType, boxUnboxedRet, classifyExprTypeUnboxed)
import Purust.CodeGen.IrCore (alwaysDiverges, hasTailSelfCall, exprSizeWithin, extractUncurriedAbs, isUnconvertedLocal, nullaryValue, extractPeekImplCall, extractPopImplCall, extractStateValueBody, isSTType, isClassDictType, directSelfCallsOnly, inferTypeExpr, dedupArgs, isStateIdAppExpr, allDirectRecPropsValid, eqPureKeyExpr, unboxRet)
import Purust.CodeGen.IrAnalysis (copyScalarType, extractFusedPeekBranch, extractFusedPeekLet, isEffectOrSTType, expandSmallDirectEffCalls, tailRecEffectCall, extractTailRecCallback, matchFusedOptCall, matchUnboxedVarAccess, unboxedAccessFieldTy)
import Purust.CodeGen.IrSimplify (inlineRefModifyCall, bodyMayThrowWith, tryBranchEtaLift, tryCurriedEffectWorker)
import Purust.CodeGen.ArrayAnalysis (inlineEffectLetWith, isGuaranteedEffectBody)

-- Variables only borrowed by an index read: the accessor takes `&self`, so
-- the receiver must not be cloned. Only a plain variable reference qualifies;
-- a computed receiver is a temporary with nothing to keep alive.
borrowedReadVars :: NeutralExpr -> Set.Set String
borrowedReadVars e = case stripCodegenWrappers e of
  NeutralExpr (Local _ _) -> freeVariables e
  _ -> Set.empty

-- Native ADT reads borrow their Rc receiver. Representation-changing wrappers
-- and non-locals still need the normal ownership path when evaluating the base.
isBorrowableLocal :: (NeutralExpr -> String) -> NeutralExpr -> Boolean
isBorrowableLocal operandType operand =
  String.indexOf (Pattern "std::rc::Rc<") (operandType operand) == Just 0 && isUnconvertedLocal operandType operand

-- Reuse only a native local projected by the constructor being rebuilt, after
-- its last use. Non-local bases and representation conversions keep allocating.
consumedConstructorSource :: (NeutralExpr -> String) -> String -> String -> Set String -> Array NeutralExpr -> Maybe String
consumedConstructorSource operandType resultType ctorName alive fields =
  Array.head (Array.mapMaybe source fields)
  where
  source (NeutralExpr (Typed _ inner)) = source inner
  source (NeutralExpr (Syn.TypeApp inner _)) = source inner
  source (NeutralExpr (PrimOp (Op1 _ a))) = source a
  source (NeutralExpr (PrimOp (Op2 _ a b))) = case source a of
    Just s -> Just s
    Nothing -> source b
  source (NeutralExpr (Accessor base (GetCtorField _ _ _ (Ident projectedCtor) _ _)))
    | projectedCtor == ctorName
    , operandType base == resultType
    , isBorrowableLocal operandType base =
        Array.head (Array.filter (\name -> not (Set.member name alive))
          (Array.fromFoldable (freeVariables base)))
  source _ = Nothing

ownedFieldSources :: ValueEnums -> String -> Map.Map String ExprType -> Map.Map String (Array (Tuple String ExprType)) -> Map.Map String ExprType -> Set String -> Array NeutralExpr -> Array OwnedFields
ownedFieldSources valueEnums currentMod aritiesMap globalClassFields bound alive =
  fieldSources operandType localName (\key -> map extractAllArgTypes (Map.lookup key aritiesMap)) sanitizeIdent currentMod alive
  where
  operandType operand = codegenExprTypeWithValueEnums valueEnums currentMod false
    (inferTypeExpr currentMod aritiesMap globalClassFields bound operand)
  localName operand = if isBorrowableLocal operandType operand
    then Array.head (Array.fromFoldable (freeVariables operand)) else Nothing

rewriteOwnedFields :: ValueEnums -> String -> Map.Map String ExprType -> Map.Map String (Array (Tuple String ExprType)) -> Map.Map String ExprType -> OwnedFields -> NeutralExpr -> Maybe NeutralExpr
rewriteOwnedFields valueEnums currentMod aritiesMap globalClassFields bound = rewriteFields operandType localName
  where
  operandType operand = codegenExprTypeWithValueEnums valueEnums currentMod false
    (inferTypeExpr currentMod aritiesMap globalClassFields bound operand)
  localName operand = if isBorrowableLocal operandType operand
    then Array.head (Array.fromFoldable (freeVariables operand)) else Nothing

-- Only a positive tag test on a borrowed native local establishes this fact.
-- Matching a nullary expression in the body also proves the payload is empty.
reuseTestedNullaries :: ValueEnums -> String -> Set.Set String -> Map String ExprType -> Map String (Array (Tuple String ExprType)) -> Map String ExprType -> NeutralExpr -> NeutralExpr -> NeutralExpr
reuseTestedNullaries valueEnums currentMod nonRcVars aritiesMap globalClassFields bound cond body =
  case tested cond of
    Just { key, value } -> reuseNullaries
      (nullaryValue valueEnums currentMod aritiesMap globalClassFields bound)
      representation key value body
    Nothing -> body
  where
  representation value = codegenExprTypeWithValueEnums valueEnums currentMod false
    (inferTypeExpr currentMod aritiesMap globalClassFields bound value)
  tested wrapped@(NeutralExpr (Typed _ inner))
    | representation wrapped == representation inner = tested inner
  tested (NeutralExpr (Syn.TypeApp inner _)) = tested inner
  tested (NeutralExpr (PrimOp (Op1 (OpIsTag (Qualified _ (Ident ctor))) value)))
    | isBorrowableLocal representation value
    , fromMaybe true (map (\nm -> not (Set.member nm nonRcVars)) (localVarName value)) = Just { key: representation value <> "::" <> ctor, value }
  tested _ = Nothing

computeDirectEffFns
  :: ValueEnums
  -> String
  -> Map.Map String ExprType
  -> Map.Map String (Array (Tuple String ExprType))
  -> Set.Set String
  -> Boolean
  -> Boolean
  -> Boolean
  -> Array (BackendBindingGroup Ident NeutralExpr)
  -> Map.Map String DirectEffFnInfo
computeDirectEffFns valueEnums modNameStr globalAritiesMap globalClassFields blockedNames hasStandardMap hasStandardListTypes hasStandardListMod namedGroups =
  let
    hasLambdaOrRec (NeutralExpr syn) = case syn of
      Abs _ _ -> true
      UncurriedAbs _ _ -> true
      UncurriedEffectAbs _ _ -> true
      LetRec _ _ _ -> true
      _ -> Array.any hasLambdaOrRec (exprChildren (NeutralExpr syn))
    initial = Array.concatMap (\g ->
      Array.mapMaybe (\(Tuple (Ident rawNm) expr) ->
        let rawIdent = sanitizeIdent rawNm
            identName = modNameStr <> "_" <> rawIdent
            inferredTy = inferTypeExpr modNameStr globalAritiesMap globalClassFields Map.empty expr
            argTypes = extractAllArgTypes inferredTy
            retType = extractFinalRetType inferredTy
            arity = Array.length argTypes
            innerExpr = case expr of
              NeutralExpr (Typed _ inner) -> inner
              _ -> expr
            hasOverride =
              (hasStandardMap && isJust (MapIntrinsics.overrideMapBinding rawIdent (Array.replicate arity "a")))
                || (hasStandardListTypes && isJust (ListIntrinsics.overrideListTypesBinding rawIdent (Array.replicate arity "a")))
                || (hasStandardListMod && isJust (ListIntrinsics.overrideListBinding rawIdent (Array.replicate arity "a")))
        in if rawIdent == "main"
              || arity < 1
              || arity > maxNativeFunctionArity
              || Set.member identName blockedNames
              || hasOverride
              || not (isEffectOrSTType retType)
              || codegenExprTypeWithValueEnums valueEnums modNameStr true retType /= "crate::UnknownType"
           then Nothing
           else case extractAbsParams arity innerExpr of
             Just (Tuple rawParams body) ->
               let deduped = map sanitizeIdent (dedupArgs rawParams)
                   canInline = not g.recursive
                     && exprSizeWithin 45 body
                     && not (hasLambdaOrRec body)
                     && Array.all (_ /= "_") deduped
                     && Array.length (Array.nub (map sanitizeIdent rawParams)) == Array.length rawParams
                     && Array.length (Array.nub deduped) == Array.length deduped
                   spec = if canInline then Just { params: deduped, body } else Nothing
                   canTailRecInline = not g.recursive
                     && exprSizeWithin 90 body
                     && Array.all (_ /= "_") deduped
                     && Array.length (Array.nub (map sanitizeIdent rawParams)) == Array.length rawParams
                     && Array.length (Array.nub deduped) == Array.length deduped
                   trSpec = if canTailRecInline then Just { params: deduped, body } else Nothing
               in Just { identName, argTypes, retType, body, inlineSpec: spec, tailRecSpec: trSpec }
             Nothing -> Nothing
      ) g.bindings
    ) namedGroups
    refineEff depth cands =
      if depth > 6 || Array.null cands then cands
      else
        let arMap = Map.fromFoldable (map (\c -> Tuple c.identName (Array.length c.argTypes)) cands)
            kept = Array.filter (\c -> isGuaranteedEffectBody modNameStr arMap c.body) cands
        in if Array.length kept == Array.length cands then kept else refineEff (depth + 1) kept
    valid = refineEff 0 initial
    refineST depth stSet =
      if depth > 6 || Set.isEmpty stSet then stSet
      else
        let kept = Set.fromFoldable (Array.mapMaybe (\c ->
              if Set.member c.identName stSet && not (bodyMayThrowWith modNameStr stSet c.body)
                then Just c.identName
                else Nothing) valid)
        in if kept == stSet then stSet else refineST (depth + 1) kept
    initST = Set.fromFoldable (Array.mapMaybe (\c -> if isSTType c.retType then Just c.identName else Nothing) valid)
    finalST = refineST 0 initST
  in Map.fromFoldable (map (\c ->
       Tuple c.identName
         { effName: c.identName <> "__eff"
         , argTypes: c.argTypes
         , isST: Set.member c.identName finalST
         , inlineSpec: c.inlineSpec
         , tailRecSpec: c.tailRecSpec
         }) valid)

-- Replace a non-escaping static record state in `tailRecM` with stack-local
-- scalar variables so iterations never allocate/drop a heap record.
analyzeScalarTailRecRecord
  :: String
  -> Map.Map String ExprType
  -> Map.Map String (Array (Tuple String ExprType))
  -> Map.Map String ExprType
  -> String
  -> NeutralExpr
  -> NeutralExpr
  -> Boolean
  -> Maybe { fields :: Array ScalarFieldInfo, fieldMap :: Map.Map String ScalarFieldInfo, rewrittenBody :: NeutralExpr }
analyzeScalarTailRecRecord currentMod aritiesMap globalClassFields bound trParamName seed stepBody isEffect =
  case stripCodegenWrappers seed of
    NeutralExpr (Lit (LitRecord seedProps))
      | not (Array.null seedProps) && Array.length seedProps <= 16 ->
          let
            keys = map (\(Prop k _) -> k) seedProps
            distinct = Array.length (Array.nub keys) == Array.length keys
          in if not distinct then Nothing
             else
               let
                 scalarTyOf v = case unwrapType (inferTypeExpr currentMod aritiesMap globalClassFields bound v) of
                   Int -> Int
                   Number -> Number
                   Boolean -> Boolean
                   Char -> Char
                   _ -> Any
                 fields = map (\(Prop k v) ->
                   { key: k
                   , varName: "__trf_" <> trParamName <> "_" <> sanitizeIdent k
                   , ty: scalarTyOf v
                   , initExpr: v
                   }) seedProps
                 fieldMap = Map.fromFoldable (map (\f -> Tuple f.key f) fields)
                 keySet = Set.fromFoldable keys
                 nameOf mbId lvl = case mbId of
                   Just (Ident n) -> sanitizeIdent n
                   Nothing -> "lvl_" <> show (unwrap lvl)

                 rewriteExpr :: NeutralExpr -> Maybe NeutralExpr
                 rewriteExpr e@(NeutralExpr syn)
                   | not (Set.member trParamName (freeVariables e)) = Just e
                   | otherwise = case syn of
                       Accessor base (GetProp k)
                         | localVarName base == Just trParamName ->
                             map (\f -> NeutralExpr (Local (Just (Ident f.varName)) (Level (-1)))) (Map.lookup k fieldMap)
                       Local mbId lvl
                         | nameOf mbId lvl == trParamName -> Nothing
                         | otherwise -> Just e
                       Typed ty inner -> case stripCodegenWrappers inner of
                         NeutralExpr (Accessor base (GetProp k))
                           | localVarName base == Just trParamName
                           , Just f <- Map.lookup k fieldMap
                           , unwrapType ty == Any && f.ty /= Any ->
                               Just (NeutralExpr (Typed f.ty (NeutralExpr (Local (Just (Ident f.varName)) (Level (-1))))))
                         _ -> map (NeutralExpr <<< Typed ty) (rewriteExpr inner)
                       Syn.TypeApp inner t -> map (\i -> NeutralExpr (Syn.TypeApp i t)) (rewriteExpr inner)
                       Accessor base acc -> map (\b -> NeutralExpr (Accessor b acc)) (rewriteExpr base)
                       Update base props -> do
                         b' <- rewriteExpr base
                         ps' <- traverse (\(Prop k v) -> map (Prop k) (rewriteExpr v)) props
                         pure (NeutralExpr (Update b' ps'))
                       App fn args -> do
                         fn' <- rewriteExpr fn
                         args' <- traverse rewriteExpr args
                         pure (NeutralExpr (App fn' args'))
                       UncurriedApp fn args -> do
                         fn' <- rewriteExpr fn
                         args' <- traverse rewriteExpr args
                         pure (NeutralExpr (UncurriedApp fn' args'))
                       UncurriedEffectApp fn args -> do
                         fn' <- rewriteExpr fn
                         args' <- traverse rewriteExpr args
                         pure (NeutralExpr (UncurriedEffectApp fn' args'))
                       Branch bs def -> do
                         bs' <- traverse (\(Pair c b) -> Pair <$> rewriteExpr c <*> rewriteExpr b) bs
                         def' <- rewriteExpr def
                         pure (NeutralExpr (Branch bs' def'))
                       Let mbId lvl v b
                         | nameOf mbId lvl == trParamName -> Nothing
                         | otherwise -> NeutralExpr <$> (Let mbId lvl <$> rewriteExpr v <*> rewriteExpr b)
                       EffectBind mbId lvl v b
                         | nameOf mbId lvl == trParamName -> Nothing
                         | otherwise -> NeutralExpr <$> (EffectBind mbId lvl <$> rewriteExpr v <*> rewriteExpr b)
                       EffectPure v -> map (NeutralExpr <<< EffectPure) (rewriteExpr v)
                       EffectDefer v -> map (NeutralExpr <<< EffectDefer) (rewriteExpr v)
                       Abs ps b ->
                         if Array.any (\(Tuple m l) -> nameOf m l == trParamName) (NonEmptyArray.toArray ps) then Just e
                         else map (NeutralExpr <<< Abs ps) (rewriteExpr b)
                       PrimOp (Op1 op a) -> map (\a' -> NeutralExpr (PrimOp (Op1 op a'))) (rewriteExpr a)
                       PrimOp (Op2 op a b) -> (\a' b' -> NeutralExpr (PrimOp (Op2 op a' b'))) <$> rewriteExpr a <*> rewriteExpr b
                       PrimEffect pe -> map (NeutralExpr <<< PrimEffect) (traverse rewriteExpr pe)
                       Lit (LitArray xs) -> map (NeutralExpr <<< Lit <<< LitArray) (traverse rewriteExpr xs)
                       Lit (LitRecord ps) -> map (NeutralExpr <<< Lit <<< LitRecord) (traverse (\(Prop k v) -> map (Prop k) (rewriteExpr v)) ps)
                       CtorSaturated q t tn cn fs ->
                         map (NeutralExpr <<< CtorSaturated q t tn cn) (traverse (\(Tuple nm v) -> map (Tuple nm) (rewriteExpr v)) fs)
                       _ -> Nothing

                 rewriteLoopNext :: NeutralExpr -> Maybe NeutralExpr
                 rewriteLoopNext nextExpr = case stripCodegenWrappers nextExpr of
                   NeutralExpr (Lit (LitRecord ps))
                     | Array.length ps == Array.length fields
                     , Array.all (\(Prop k _) -> Set.member k keySet) ps
                     , Array.length (Array.nub (map (\(Prop k _) -> k) ps)) == Array.length ps ->
                         map (NeutralExpr <<< Lit <<< LitRecord) (traverse (\(Prop k v) -> map (Prop k) (rewriteExpr v)) ps)
                   NeutralExpr (Update base ps)
                     | localVarName base == Just trParamName
                     , Array.all (\(Prop k _) -> Set.member k keySet) ps
                     , Array.length (Array.nub (map (\(Prop k _) -> k) ps)) == Array.length ps ->
                         map (NeutralExpr <<< Update base) (traverse (\(Prop k v) -> map (Prop k) (rewriteExpr v)) ps)
                   _ -> Nothing

                 rewriteStep :: NeutralExpr -> Maybe NeutralExpr
                 rewriteStep e = case stripCodegenWrappers e of
                   NeutralExpr (EffectDefer inner) | isEffect -> map (NeutralExpr <<< EffectDefer) (rewriteStep inner)
                   NeutralExpr (Branch bs def) -> do
                     bs' <- traverse (\(Pair c b) -> Pair <$> rewriteExpr c <*> rewriteStep b) bs
                     def' <- rewriteStep def
                     pure (NeutralExpr (Branch bs' def'))
                   NeutralExpr (Let mbId lvl v b)
                     | nameOf mbId lvl == trParamName -> Nothing
                     | isEffect
                     , NeutralExpr (EffectPure inner) <- stripCodegenWrappers b
                     , localVarName inner == Just (nameOf mbId lvl)
                     , not (Set.member (nameOf mbId lvl) (freeVariables v)) ->
                         rewriteStep (NeutralExpr (EffectPure v))
                     | not isEffect
                     , localVarName b == Just (nameOf mbId lvl)
                     , not (Set.member (nameOf mbId lvl) (freeVariables v)) ->
                         rewriteStep v
                     | otherwise -> NeutralExpr <$> (Let mbId lvl <$> rewriteExpr v <*> rewriteStep b)
                   NeutralExpr (EffectBind mbId lvl v b)
                     | isEffect
                     , nameOf mbId lvl /= trParamName ->
                         NeutralExpr <$> (EffectBind mbId lvl <$> rewriteExpr v <*> rewriteStep b)
                   NeutralExpr (Fail msg) -> Just (NeutralExpr (Fail msg))
                   NeutralExpr (EffectPure stepVal) | isEffect -> case stripCodegenWrappers stepVal of
                     NeutralExpr (CtorSaturated q t tn (Ident "Loop") [ Tuple fn nextExpr ]) -> do
                       next' <- rewriteLoopNext nextExpr
                       pure (NeutralExpr (EffectPure (NeutralExpr (CtorSaturated q t tn (Ident "Loop") [ Tuple fn next' ]))))
                     NeutralExpr (CtorSaturated q t tn (Ident "Done") [ Tuple fn doneExpr ]) -> do
                       done' <- rewriteExpr doneExpr
                       pure (NeutralExpr (EffectPure (NeutralExpr (CtorSaturated q t tn (Ident "Done") [ Tuple fn done' ]))))
                     _ -> Nothing
                   NeutralExpr (CtorSaturated q t (ProperName "Either") (Ident "Left") [ Tuple fn errExpr ]) | not isEffect ->
                     map (\err' -> NeutralExpr (CtorSaturated q t (ProperName "Either") (Ident "Left") [ Tuple fn err' ])) (rewriteExpr errExpr)
                   NeutralExpr (CtorSaturated q t (ProperName "Either") (Ident "Right") [ Tuple fn stepVal ]) | not isEffect ->
                     case stripCodegenWrappers stepVal of
                       NeutralExpr (CtorSaturated q2 t2 tn2 (Ident "Loop") [ Tuple fn2 nextExpr ]) ->
                         map (\next' -> NeutralExpr (CtorSaturated q t (ProperName "Either") (Ident "Right") [ Tuple fn (NeutralExpr (CtorSaturated q2 t2 tn2 (Ident "Loop") [ Tuple fn2 next' ])) ])) (rewriteLoopNext nextExpr)
                       NeutralExpr (CtorSaturated q2 t2 tn2 (Ident "Done") [ Tuple fn2 doneExpr ]) ->
                         map (\done' -> NeutralExpr (CtorSaturated q t (ProperName "Either") (Ident "Right") [ Tuple fn (NeutralExpr (CtorSaturated q2 t2 tn2 (Ident "Done") [ Tuple fn2 done' ])) ])) (rewriteExpr doneExpr)
                       _ -> Nothing
                   NeutralExpr (CtorSaturated q t (ProperName "Maybe") (Ident "Nothing") []) | not isEffect ->
                     Just (NeutralExpr (CtorSaturated q t (ProperName "Maybe") (Ident "Nothing") []))
                   NeutralExpr (CtorSaturated q t (ProperName "Maybe") (Ident "Just") [ Tuple fn stepVal ]) | not isEffect ->
                     case stripCodegenWrappers stepVal of
                       NeutralExpr (CtorSaturated q2 t2 tn2 (Ident "Loop") [ Tuple fn2 nextExpr ]) ->
                         map (\next' -> NeutralExpr (CtorSaturated q t (ProperName "Maybe") (Ident "Just") [ Tuple fn (NeutralExpr (CtorSaturated q2 t2 tn2 (Ident "Loop") [ Tuple fn2 next' ])) ])) (rewriteLoopNext nextExpr)
                       NeutralExpr (CtorSaturated q2 t2 tn2 (Ident "Done") [ Tuple fn2 doneExpr ]) ->
                         map (\done' -> NeutralExpr (CtorSaturated q t (ProperName "Maybe") (Ident "Just") [ Tuple fn (NeutralExpr (CtorSaturated q2 t2 tn2 (Ident "Done") [ Tuple fn2 done' ])) ])) (rewriteExpr doneExpr)
                       _ -> Nothing
                   _ -> Nothing
               in map (\rewrittenBody -> { fields, fieldMap, rewrittenBody }) (rewriteStep stepBody)
    _ -> Nothing

tailRecPureCall :: String -> NeutralExpr -> Array NeutralExpr -> Maybe { kind :: PureTailRecKind, callback :: NeutralExpr, seed :: NeutralExpr }
tailRecPureCall currentMod fn args =
  let kindOf dict = case directCallName currentMod dict of
        Just "Control_Monad_Rec_Class_monadRecEither" -> Just TailRecEither
        Just "Control_Monad_Rec_Class_monadRecMaybe" -> Just TailRecMaybe
        _ -> Nothing
  in case stripCodegenWrappers fn, args of
    NeutralExpr (Accessor dict (GetProp "tailRecM")), [ callback, seed ]
      | Just kind <- kindOf dict -> Just { kind, callback, seed }
    _, [ dict, callback, seed ]
      | directCallName currentMod fn == Just "Control_Monad_Rec_Class_tailRecM"
      , Just kind <- kindOf dict -> Just { kind, callback, seed }
    _, _ -> Nothing

extractLetRecAbs :: ExprType -> NeutralExpr -> Maybe { params :: Array String, argTypes :: Array ExprType, retType :: ExprType, body :: NeutralExpr, isUncurried :: Boolean }
extractLetRecAbs valTy val =
  let allArgTypes = extractAllArgTypes valTy
      retType = extractFinalRetType valTy
  in case stripCodegenWrappers val of
       NeutralExpr (UncurriedAbs params body) | not (Array.null params) ->
         let pNames = map (\(Tuple mbId lvl) -> case mbId of
               Just (Ident x) -> sanitizeIdent x
               Nothing -> "lvl_" <> show (unwrap lvl)) params
             uArgTys = if Array.length allArgTypes == Array.length pNames then allArgTypes else map (\_ -> Any) pNames
             uRetTy = if Array.length allArgTypes == Array.length pNames then retType else Any
         in Just { params: pNames, argTypes: uArgTys, retType: uRetTy, body, isUncurried: true }
       _ ->
         if Array.length allArgTypes > 0 then
           map (\(Tuple params body) -> { params, argTypes: allArgTypes, retType, body, isUncurried: false })
             (extractAbsParams (Array.length allArgTypes) val)
         else Nothing

betaApplyTopLetRec
  :: String
  -> Map.Map String ExprType
  -> Map.Map String (Array (Tuple String ExprType))
  -> Map.Map String ExprType
  -> ExprType
  -> Array String
  -> Array ExprType
  -> NeutralExpr
  -> Maybe NeutralExpr
betaApplyTopLetRec currentMod aritiesMap globalClassFields baseBound retType argNames remTypes body =
  case stripCodegenWrappers body of
    NeutralExpr (LetRec lrLvl lrBinds lrBody) -> case NonEmptyArray.toArray lrBinds of
      [ Tuple (Ident lrName) lrVal ] ->
        let lrSan = sanitizeIdent lrName
            lrValTy = inferTypeExpr currentMod aritiesMap globalClassFields baseBound lrVal
            remLen = Array.length remTypes
            argExprs = Array.zipWith (\nm ty -> NeutralExpr (Typed ty (NeutralExpr (Local (Just (Ident nm)) (Level (-1)))))) argNames remTypes
        in case extractLetRecAbs lrValTy lrVal of
          Just lrInfo
            | lrArity <- Array.length lrInfo.argTypes
            , Set.member lrSan (freeVariables lrVal)
            , directSelfCallsOnly lrSan lrArity (inlineLeadingJoins lrInfo.body) ->
                let applyToBody curBound e =
                      let e' = inlineLeadingJoins e
                      in case stripCodegenWrappers e' of
                        inner | localVarName inner == Just lrSan && lrArity == remLen ->
                          if lrInfo.isUncurried then Just (NeutralExpr (UncurriedApp inner argExprs))
                          else case NonEmptyArray.fromArray argExprs of
                            Just nea -> Just (NeutralExpr (App inner nea))
                            Nothing -> Just inner
                        NeutralExpr (App fn partialArgs)
                          | not lrInfo.isUncurried
                          , localVarName fn == Just lrSan
                          , partialArr <- NonEmptyArray.toArray partialArgs
                          , Array.length partialArr + remLen == lrArity
                          , not (Array.any (\a -> Set.member lrSan (freeVariables a)) partialArr) ->
                              map (\nea -> NeutralExpr (App fn nea)) (NonEmptyArray.fromArray (partialArr <> argExprs))
                        NeutralExpr (Let mbId lvl val inner)
                          | lName <- case mbId of
                              Just (Ident n) -> sanitizeIdent n
                              Nothing -> "lvl_" <> show (unwrap lvl)
                          , lName /= lrSan
                          , not (Array.elem lName argNames)
                          , not (Set.member lrSan (freeVariables val)) ->
                              let vTy = inferTypeExpr currentMod aritiesMap globalClassFields curBound val
                              in map (\b -> NeutralExpr (Let mbId lvl val b)) (applyToBody (Map.insert lName vTy curBound) inner)
                        _ -> case extractAbsParams remLen e' of
                          Just (Tuple leafParams leafInner)
                            | not (Array.any (\p -> p == lrSan || Array.elem p argNames) leafParams) ->
                                let eTy = inferTypeExpr currentMod aritiesMap globalClassFields curBound e'
                                    leafArgTys = extractAllArgTypes eTy
                                    typedArgs = Array.mapWithIndex (\i nm ->
                                      let targetTy = fromMaybe (fromMaybe Any (Array.index remTypes i)) (Array.index leafArgTys i)
                                      in NeutralExpr (Typed targetTy (NeutralExpr (Local (Just (Ident nm)) (Level (-1)))))
                                    ) argNames
                                    boundLeaf = Array.foldr (\(Tuple p argE) acc ->
                                      if p == "_" then acc
                                      else NeutralExpr (Let (Just (Ident p)) (Level (-1)) argE acc)
                                    ) leafInner (Array.zip leafParams typedArgs)
                                in if directSelfCallsOnly lrSan lrArity (inlineLeadingJoins boundLeaf) then Just boundLeaf else Nothing
                          _ -> Nothing
                in map (\newBody -> NeutralExpr (LetRec lrLvl lrBinds (NeutralExpr (Typed retType newBody))))
                     (applyToBody (Map.insert lrSan lrValTy baseBound) lrBody)
          _ -> Nothing
      _ -> Nothing
    NeutralExpr (App fn partialArgs)
      | Just fnNm <- directCallName currentMod fn
      , Just fnTy <- Map.lookup fnNm aritiesMap
      , partialArr <- NonEmptyArray.toArray partialArgs
      , Array.length partialArr + Array.length remTypes == Array.length (extractAllArgTypes fnTy) ->
          let argExprs = Array.zipWith (\nm ty -> NeutralExpr (Typed ty (NeutralExpr (Local (Just (Ident nm)) (Level (-1)))))) argNames remTypes
          in map (\nea -> NeutralExpr (App fn nea)) (NonEmptyArray.fromArray (partialArr <> argExprs))
    _ -> Nothing

-- | Greatest-fixed-point analysis finding same-module and exported functions
-- | with read-only `String` parameters that can be passed by `&str` via a
-- | `pub fn <fn>__sborrow` companion (eliminating heap `String::clone`s across
-- | parsers, scanners, and cross-module helpers).
computeStrBorrowFns
  :: String
  -> Map.Map String ExprType
  -> Map.Map String (Array (Tuple String ExprType))
  -> Map.Map String (Set.Set Int)
  -> Set.Set Ident
  -> Array (BackendBindingGroup Ident NeutralExpr)
  -> Map.Map String (Set.Set Int)
computeStrBorrowFns modNameStr aritiesMap globalClassFields externalStrBorrowFns exportedIdents groups =
  let
    allBindings = Array.concatMap (\g ->
      let selfRec = g.recursive && Array.length g.bindings == 1
      in map (\b -> { isSelfRecursive: selfRec, binding: b }) g.bindings) groups
    -- Collect all same-module functions referenced anywhere in the module.
    collectModCalls e@(NeutralExpr syn) = case syn of
      Var (Qualified mbMod (Ident nm)) ->
        let pfx = case mbMod of
              Just (ModuleName mn) -> String.replaceAll (Pattern ".") (Replacement "_") mn
              Nothing -> modNameStr
        in if pfx == modNameStr then Set.singleton (modNameStr <> "_" <> sanitizeIdent nm) else Set.empty
      _ -> Array.foldl (\s ch -> Set.union s (collectModCalls ch)) Set.empty (exprChildren e)
    calledInModule = Array.foldl (\s item -> let Tuple _ e = item.binding in Set.union s (collectModCalls e)) Set.empty allBindings

    -- Extract uniform (params, body) for each candidate function.
    extractFnSpec item =
      let Tuple (Ident rawNm) expr = item.binding
          identName = modNameStr <> "_" <> sanitizeIdent rawNm
          fnTy = fromMaybe Any (Map.lookup identName aritiesMap)
          argTypes = extractAllArgTypes fnTy
          retType = extractFinalRetType fnTy
          innerExpr = case expr of
            NeutralExpr (Typed _ inner) -> inner
            _ -> expr
      in if rawNm == "main" || Array.null argTypes || not (Set.member identName calledInModule || Set.member (Ident rawNm) exportedIdents) then Nothing
         else
           let strIdxs = Set.fromFoldable $ Array.mapMaybe (\(Tuple i ty) -> if unwrapType ty == String then Just i else Nothing) (Array.mapWithIndex Tuple argTypes)
           in if Set.isEmpty strIdxs then Nothing
              else case extractAbsParams (Array.length argTypes) innerExpr of
                Just (Tuple params body) ->
                  Just { identName, params: dedupArgs params, body, strIdxs }
                Nothing ->
                  let prefixArity = leadingAbsArity expr
                  in if not item.isSelfRecursive && prefixArity > 0 && prefixArity < Array.length argTypes then
                       case extractAbsParams prefixArity expr of
                         Just (Tuple prefixParams body) ->
                           let prefixTypes = Array.take prefixArity argTypes
                               remTypes = Array.drop prefixArity argTypes
                               argNames = Array.mapWithIndex (\i _ -> "__purust_arg_" <> show i) remTypes
                               prefixBound = Map.fromFoldable (Array.filter (\(Tuple nm _) -> nm /= "_") (Array.zip prefixParams prefixTypes))
                           in map (\applied -> { identName, params: prefixParams <> argNames, body: applied, strIdxs })
                                (betaApplyTopLetRec modNameStr aritiesMap globalClassFields prefixBound retType argNames remTypes body)
                         Nothing -> Nothing
                     else if not item.isSelfRecursive && prefixArity == 0 then
                       let argNames = Array.mapWithIndex (\i _ -> "__purust_arg_" <> show i) argTypes
                       in map (\applied -> { identName, params: argNames, body: applied, strIdxs })
                            (betaApplyTopLetRec modNameStr aritiesMap globalClassFields Map.empty retType argNames argTypes expr)
                     else Nothing

    specs = Array.mapMaybe extractFnSpec allBindings
    initMap = Map.fromFoldable (map (\s -> Tuple s.identName s.strIdxs) specs)
    step curMap =
      let combined = Map.union curMap externalStrBorrowFns
          nextEntries = Array.mapMaybe (\s ->
            case Map.lookup s.identName curMap of
              Nothing -> Nothing
              Just idxs ->
                let kept = Set.filter (\i -> case Array.index s.params i of
                      Just p | p /= "_" -> strVarIsBorrowSafe modNameStr aritiesMap combined Nothing (sanitizeIdent p) s.body
                      _ -> false) idxs
                in if Set.isEmpty kept then Nothing else Just (Tuple s.identName kept)
          ) specs
      in Map.fromFoldable nextEntries
    fixpoint n m
      | n <= 0 = m
      | otherwise =
          let m' = step m
          in if m' == m then m else fixpoint (n - 1) m'
  in fixpoint 6 initMap

-- | Compute cross-module exported `__sborrow` companions for a module in
-- | topological order. Restricts to exported non-recursive functions outside
-- | native-overridden stdlib modules so every published entry is guaranteed
-- | to have a matching `pub fn <fn>__sborrow` emitted by `codegenModuleWithOptions`.
computeModuleStrBorrowFns
  :: Map.Map String ExprType
  -> Map.Map String (Array (Tuple String ExprType))
  -> Map.Map String (Set.Set Int)
  -> Module Ann
  -> BackendModule
  -> Map.Map String (Set.Set Int)
computeModuleStrBorrowFns aritiesMap globalClassFields externalStrBorrowFns (Module coreFnMod) backendMod =
  let modNameStr = String.replaceAll (Pattern ".") (Replacement "_") (unwrap backendMod.name)
  in if modNameStr == "Data_Map_Internal" || modNameStr == "Data_List_Types" || modNameStr == "Data_List" then Map.empty
     else
       let exportedIdents = Set.fromFoldable coreFnMod.exports
           nonRecExportedGroups = Array.filter (\g -> not g.recursive) backendMod.bindings
           found = computeStrBorrowFns modNameStr aritiesMap globalClassFields externalStrBorrowFns exportedIdents nonRecExportedGroups
           exportedFullNames = Set.map (\(Ident n) -> modNameStr <> "_" <> sanitizeIdent n) exportedIdents
       in Map.filterKeys (\k -> Set.member k exportedFullNames) found

-- | Identify self-recursive scalar-returning top-level tree functions whose
-- | `Rc<T>` ADT parameter is only inspected (`OpIsTag`/`GetCtorField`) and
-- | passed recursively, allowing a private zero-`Rc::clone` `&T` companion.
computeAdtBorrowFns
  :: ValueEnums
  -> String
  -> Map.Map String ExprType
  -> Map.Map String (Array (Tuple String ExprType))
  -> Array (BackendBindingGroup Ident NeutralExpr)
  -> Map.Map String { paramIdx :: Int, adtRepr :: String, innerAdt :: String, rcBorrow :: Boolean }
computeAdtBorrowFns valueEnums modNameStr aritiesMap _globalClassFields groups =
  let
    isScalarRet ty = case unwrapType ty of
      Int -> true
      Number -> true
      Boolean -> true
      Char -> true
      String -> true
      _ -> false

    identOf mbId lvl = case mbId of
      Just (Ident n) -> sanitizeIdent n
      Nothing -> "lvl_" <> show (unwrap lvl)

    analyzeBinding g = case g.recursive, g.bindings of
      true, [ Tuple (Ident rawNm) expr ] ->
        let identName = modNameStr <> "_" <> sanitizeIdent rawNm
            fnTy = fromMaybe Any (Map.lookup identName aritiesMap)
            argTypes = extractAllArgTypes fnTy
            retType = extractFinalRetType fnTy
            innerExpr = case expr of
              NeutralExpr (Typed _ inner) -> inner
              _ -> expr
            retRepr = codegenExprTypeWithValueEnums valueEnums modNameStr true retType
        in if rawNm == "main" || Array.null argTypes || not (isScalarRet retType || String.indexOf (Pattern "std::rc::Rc<") retRepr == Just 0) then Nothing
           else case extractAbsParams (Array.length argTypes) innerExpr of
             Nothing -> Nothing
             Just (Tuple params body) ->
               let deduped = dedupArgs params
                   arity = Array.length argTypes
                   mbLoop = Just { name: identName, params: deduped, view: Nothing, tco: true, impl: Nothing, captures: [], int32Vars: Set.empty }
                   hasTailSelf = hasTailSelfCall modNameStr mbLoop body
                   -- Require at least one non-tail self-call (tree recursion).
                   hasNonTailSelf = goNT false body
                     where
                     goNT inNonTail e = case stripCodegenWrappers e of
                       NeutralExpr (App fn as)
                         | directCallName modNameStr fn == Just identName && NonEmptyArray.length as == arity ->
                             inNonTail || Array.any (goNT true) (NonEmptyArray.toArray as)
                       NeutralExpr (Branch pairs def) ->
                         Array.any (\(Pair c b) -> goNT true c || goNT inNonTail b) (NonEmptyArray.toArray pairs) || goNT inNonTail def
                       NeutralExpr (Let _ _ v b) -> goNT true v || goNT inNonTail b
                       other -> Array.any (goNT true) (exprChildren other)
                   -- Check that `pName` never escapes (only OpIsTag, GetCtorField, or self-call at paramIdx).
                   onlyBorrowedUse pName pIdx = goB
                     where
                     goB e@(NeutralExpr syn) = if isEffectNode e then not (exprMentionsVar pName e) else case syn of
                       Typed _ inner -> goB inner
                       Syn.TypeApp inner _ -> goB inner
                       PrimOp (Op1 (OpIsTag _) a) | localVarName a == Just pName -> true
                       Accessor base (GetCtorField _ _ _ _ _ _) | localVarName base == Just pName -> true
                       App fn as
                         | directCallName modNameStr fn == Just identName && NonEmptyArray.length as == arity ->
                             Array.all (\(Tuple i a) -> if i == pIdx && localVarName a == Just pName then true else goB a) (Array.mapWithIndex Tuple (NonEmptyArray.toArray as))
                       Local mbId lvl -> identOf mbId lvl /= pName
                       Let mbId lvl v b -> goB v && (identOf mbId lvl == pName || goB b)
                       Abs _ _ -> not (exprMentionsVar pName e)
                       UncurriedAbs _ _ -> not (exprMentionsVar pName e)
                       UncurriedEffectAbs _ _ -> not (exprMentionsVar pName e)
                       LetRec _ bs b ->
                         let bsArr = NonEmptyArray.toArray bs
                             shadowed = Array.any (\(Tuple (Ident n) _) -> sanitizeIdent n == pName) bsArr
                         in Array.all (\(Tuple _ v) -> not (exprMentionsVar pName v)) bsArr && (shadowed || goB b)
                       _ -> Array.all goB (exprChildren e)
                   -- For `&'__pa Rc<T>` tree rewriters: every `GetCtorField` of `pName` must be
                   -- either a copy-scalar field or passed directly to a recursive self-call at `pIdx`
                   -- (so Perceus in-place reuse on `pName`'s children is never suppressed).
                   fieldDeclaredTy mbM ctorIdent fIdx =
                     let m = case mbM of
                           Just (ModuleName mn) -> String.replaceAll (Pattern ".") (Replacement "_") mn
                           Nothing -> modNameStr
                         fqn = m <> "_" <> sanitizeIdent (unwrap ctorIdent)
                     in case Map.lookup fqn aritiesMap of
                       Just cTy -> fromMaybe Any (Array.index (extractAllArgTypes cTy) fIdx)
                       Nothing -> Any
                   allFieldsScalarOrSelfRec pName pIdx targetRepr = goR
                     where
                     isSelfBorrowArg a = case stripCodegenWrappers a of
                       NeutralExpr (Local _ _) -> localVarName a == Just pName
                       NeutralExpr (Accessor base (GetCtorField (Qualified mbM _) _ _ cId _ fIdx))
                         | localVarName base == Just pName ->
                             codegenExprTypeWithValueEnums valueEnums modNameStr false (fieldDeclaredTy mbM cId fIdx) == targetRepr
                       _ -> false
                     goR e@(NeutralExpr syn) = if isEffectNode e then not (exprMentionsVar pName e) else case syn of
                       Typed _ inner -> goR inner
                       Syn.TypeApp inner _ -> goR inner
                       PrimOp (Op1 (OpIsTag _) a) | localVarName a == Just pName -> true
                       Accessor base (GetCtorField (Qualified mbM _) _ _ cId _ fIdx)
                         | localVarName base == Just pName ->
                             copyScalarType valueEnums modNameStr (fieldDeclaredTy mbM cId fIdx)
                       App fn as
                         | directCallName modNameStr fn == Just identName && NonEmptyArray.length as == arity ->
                             Array.all (\(Tuple i a) -> if i == pIdx && isSelfBorrowArg a then true else goR a) (Array.mapWithIndex Tuple (NonEmptyArray.toArray as))
                       Local _ _ -> true
                       Let mbId lvl v b -> goR v && (identOf mbId lvl == pName || goR b)
                       Abs _ _ -> not (exprMentionsVar pName e)
                       UncurriedAbs _ _ -> not (exprMentionsVar pName e)
                       UncurriedEffectAbs _ _ -> not (exprMentionsVar pName e)
                       LetRec _ bs b ->
                         let bsArr = NonEmptyArray.toArray bs
                             shadowed = Array.any (\(Tuple (Ident n) _) -> sanitizeIdent n == pName) bsArr
                         in Array.all (\(Tuple _ v) -> not (exprMentionsVar pName v)) bsArr && (shadowed || goR b)
                       _ -> Array.all goR (exprChildren e)
                   noBorrowedCapture pName = goNC
                     where
                     goNC e@(NeutralExpr syn) = if isEffectNode e then not (exprMentionsVar pName e) else case syn of
                       Typed _ inner -> goNC inner
                       Syn.TypeApp inner _ -> goNC inner
                       Let mbId lvl v b -> goNC v && (identOf mbId lvl == pName || goNC b)
                       Abs _ _ -> not (exprMentionsVar pName e)
                       UncurriedAbs _ _ -> not (exprMentionsVar pName e)
                       UncurriedEffectAbs _ _ -> not (exprMentionsVar pName e)
                       LetRec _ bs b ->
                         let bsArr = NonEmptyArray.toArray bs
                             shadowed = Array.any (\(Tuple (Ident n) _) -> sanitizeIdent n == pName) bsArr
                         in Array.all (\(Tuple _ v) -> not (exprMentionsVar pName v)) bsArr && (shadowed || goNC b)
                       _ -> Array.all goNC (exprChildren e)
                   -- True when a recursive ADT-to-ADT function duplicates `pName` or any
                   -- non-scalar child field of `pName` across the same branch (e.g. DAG
                   -- builders, symbolic differentiation `Mul`/`Pow`, regex derivatives `Seq`/`Star`).
                   sharesSubtree pName = goSh
                     where
                     countUses e@(NeutralExpr syn) = case syn of
                       Typed _ inner -> countUses inner
                       Syn.TypeApp inner _ -> countUses inner
                       PrimOp (Op1 (OpIsTag _) a) | localVarName a == Just pName -> { self: 0, fields: Map.empty, dup: false }
                       Accessor base (GetCtorField (Qualified mbM _) _ _ cId _ fIdx)
                         | localVarName base == Just pName ->
                             if copyScalarType valueEnums modNameStr (fieldDeclaredTy mbM cId fIdx) then
                               { self: 0, fields: Map.empty, dup: false }
                             else
                               { self: 0, fields: Map.singleton (Tuple (unwrap cId) fIdx) 1, dup: false }
                       Local _ _ | localVarName e == Just pName -> { self: 1, fields: Map.empty, dup: false }
                       Branch pairs def ->
                         let mergeMax a b = { self: max a.self b.self, fields: Map.unionWith max a.fields b.fields, dup: a.dup || b.dup }
                             mergeAdd a b =
                               let fm = Map.unionWith (+) a.fields b.fields
                                   s = a.self + b.self
                                   d = a.dup || b.dup || s > 1 || Array.any (_ > 1) (Array.fromFoldable (Map.values fm))
                               in { self: s, fields: fm, dup: d }
                         in Array.foldl (\acc (Pair c arm) -> mergeMax acc (mergeAdd (countUses c) (countUses arm))) (countUses def) (NonEmptyArray.toArray pairs)
                       Let mbId lvl v b ->
                         let rv = countUses v
                         in if identOf mbId lvl == pName then rv
                            else
                              let rb = countUses b
                                  fm = Map.unionWith (+) rv.fields rb.fields
                                  s = rv.self + rb.self
                                  d = rv.dup || rb.dup || s > 1 || Array.any (_ > 1) (Array.fromFoldable (Map.values fm))
                              in { self: s, fields: fm, dup: d }
                       _ ->
                         Array.foldl (\a ch ->
                           let b = countUses ch
                               fm = Map.unionWith (+) a.fields b.fields
                               s = a.self + b.self
                               d = a.dup || b.dup || s > 1 || Array.any (_ > 1) (Array.fromFoldable (Map.values fm))
                           in { self: s, fields: fm, dup: d }
                         ) { self: 0, fields: Map.empty, dup: false } (exprChildren e)
                     goSh b = (countUses b).dup
                   tailSelfArgsBorrowable pName pIdx targetRepr = goT
                     where
                     isBorrowableTailArg a = case stripCodegenWrappers a of
                       NeutralExpr (Local _ _) -> localVarName a == Just pName
                       NeutralExpr (Accessor base (GetCtorField (Qualified mbM _) _ _ cId _ fIdx))
                         | localVarName base == Just pName ->
                             codegenExprTypeWithValueEnums valueEnums modNameStr false (fieldDeclaredTy mbM cId fIdx) == targetRepr
                       _ -> false
                     goT e = case stripCodegenWrappers e of
                       NeutralExpr (App fn as)
                         | directCallName modNameStr fn == Just identName && NonEmptyArray.length as == arity ->
                             case Array.index (NonEmptyArray.toArray as) pIdx of
                               Just a -> isBorrowableTailArg a
                               Nothing -> false
                       NeutralExpr (Branch pairs def) ->
                         Array.all (\(Pair _ b) -> goT b) (NonEmptyArray.toArray pairs) && goT def
                       NeutralExpr (Let mbId lvl _ b) -> identOf mbId lvl == pName || goT b
                       _ -> true
                   constructsRepr targetRepr = goC
                     where
                     goC e@(NeutralExpr syn) = case syn of
                       CtorSaturated (Qualified mbM _) _ (ProperName tNm) _ _ ->
                         let m = case mbM of
                               Just (ModuleName mn) -> String.replaceAll (Pattern ".") (Replacement "_") mn
                               Nothing -> modNameStr
                             r = "std::rc::Rc<" <> (if m == modNameStr then "crate::" else "Purs_" <> m <> "::") <> sanitizeIdent tNm <> ">"
                         in r == targetRepr || Array.any goC (exprChildren e)
                       _ -> Array.any goC (exprChildren e)
                   hasSelfFieldStep pName pIdx = goS
                     where
                     isFieldStepArg a = case stripCodegenWrappers a of
                       NeutralExpr (Accessor base (GetCtorField _ _ _ _ _ _)) -> localVarName base == Just pName
                       _ -> false
                     goS e@(NeutralExpr syn) = case syn of
                       Typed _ inner -> goS inner
                       Syn.TypeApp inner _ -> goS inner
                       App fn as
                         | directCallName modNameStr fn == Just identName && NonEmptyArray.length as == arity ->
                             (case Array.index (NonEmptyArray.toArray as) pIdx of
                                Just a -> isFieldStepArg a
                                Nothing -> false)
                             || Array.any goS (NonEmptyArray.toArray as)
                       Let mbId lvl v b -> goS v || (identOf mbId lvl /= pName && goS b)
                       Abs _ _ -> false
                       UncurriedAbs _ _ -> false
                       UncurriedEffectAbs _ _ -> false
                       LetRec _ _ _ -> false
                       _ -> Array.any goS (exprChildren e)
                   findParam = Array.findMap (\(Tuple i (Tuple pNm ty)) ->
                     let repr = codegenExprTypeWithValueEnums valueEnums modNameStr false ty
                         pSan = sanitizeIdent pNm
                     in if pSan /= "_"
                           && String.indexOf (Pattern "std::rc::Rc<") repr == Just 0
                           && SCU.takeRight 1 repr == ">"
                           && hasSelfFieldStep pSan i body
                        then
                          let innerAdt = SCU.dropRight 1 (SCU.drop 12 repr)
                          in if (not hasTailSelf || tailSelfArgsBorrowable pSan i repr body)
                                && (isScalarRet retType || (retRepr /= repr && not (constructsRepr repr body)))
                                && onlyBorrowedUse pSan i body
                             then Just { paramIdx: i, adtRepr: repr, innerAdt, rcBorrow: false }
                             else if hasNonTailSelf
                                && retRepr == repr
                                && (allFieldsScalarOrSelfRec pSan i repr body || (noBorrowedCapture pSan body && sharesSubtree pSan body))
                                && (not hasTailSelf || tailSelfArgsBorrowable pSan i repr body)
                             then Just { paramIdx: i, adtRepr: repr, innerAdt, rcBorrow: true }
                             else Nothing
                        else Nothing
                   ) (Array.mapWithIndex Tuple (Array.zip deduped argTypes))
               in if hasNonTailSelf || hasTailSelf then
                    map (\info -> Tuple identName info) findParam
                  else Nothing
      _, _ -> Nothing
    analyzeNonRecBinding (Tuple (Ident rawNm) expr) =
      let identName = modNameStr <> "_" <> sanitizeIdent rawNm
          fnTy = fromMaybe Any (Map.lookup identName aritiesMap)
          argTypes = extractAllArgTypes fnTy
          retType = extractFinalRetType fnTy
          innerExpr = case expr of
            NeutralExpr (Typed _ inner) -> inner
            _ -> expr
          retRepr = codegenExprTypeWithValueEnums valueEnums modNameStr true retType
          isUnboxedContainerRet = case unwrapType retType of
            ADT _ fqn _ -> case Array.last fqn of
              Just nm -> nm == "Maybe" || nm == "Either" || nm == "Tuple"
              Nothing -> false
            _ -> false
      in if rawNm == "main" || Array.null argTypes || isEffectNode innerExpr || isUnboxedContainerRet then Nothing
         else case extractAbsParams (Array.length argTypes) innerExpr of
           Nothing -> Nothing
           Just (Tuple params body) | not (isEffectNode body) ->
             let deduped = dedupArgs params
                 hasTagOrFieldUse pName = goU
                   where
                   goU e@(NeutralExpr syn) = if isEffectNode e then false else case syn of
                     Typed _ inner -> goU inner
                     Syn.TypeApp inner _ -> goU inner
                     PrimOp (Op1 (OpIsTag _) a) | localVarName a == Just pName -> true
                     Accessor base (GetCtorField _ _ _ _ _ _) | localVarName base == Just pName -> true
                     Let mbId lvl v b -> goU v || (identOf mbId lvl /= pName && goU b)
                     Abs _ _ -> false
                     UncurriedAbs _ _ -> false
                     UncurriedEffectAbs _ _ -> false
                     LetRec _ _ _ -> false
                     _ -> Array.any goU (exprChildren e)
                 onlyBorrowedUseNR pName = goB
                   where
                   goB e@(NeutralExpr syn) = if isEffectNode e then not (exprMentionsVar pName e) else case syn of
                     Typed _ inner -> goB inner
                     Syn.TypeApp inner _ -> goB inner
                     PrimOp (Op1 (OpIsTag _) a) | localVarName a == Just pName -> true
                     Accessor base (GetCtorField _ _ _ _ _ _) | localVarName base == Just pName -> true
                     Local mbId lvl -> identOf mbId lvl /= pName
                     Let mbId lvl v b -> goB v && (identOf mbId lvl == pName || goB b)
                     Abs _ _ -> not (exprMentionsVar pName e)
                     UncurriedAbs _ _ -> not (exprMentionsVar pName e)
                     UncurriedEffectAbs _ _ -> not (exprMentionsVar pName e)
                     LetRec _ _ _ -> not (exprMentionsVar pName e)
                     _ -> Array.all goB (exprChildren e)
                 findParam = Array.findMap (\(Tuple i (Tuple pNm ty)) ->
                   let repr = codegenExprTypeWithValueEnums valueEnums modNameStr false ty
                       pSan = sanitizeIdent pNm
                   in if pSan /= "_"
                         && String.indexOf (Pattern "std::rc::Rc<") repr == Just 0
                         && SCU.takeRight 1 repr == ">"
                         && repr /= retRepr
                         && hasTagOrFieldUse pSan body
                         && onlyBorrowedUseNR pSan body
                      then Just { paramIdx: i, adtRepr: repr, innerAdt: SCU.dropRight 1 (SCU.drop 12 repr), rcBorrow: false }
                      else Nothing
                 ) (Array.mapWithIndex Tuple (Array.zip deduped argTypes))
             in map (\info -> Tuple identName info) findParam
           _ -> Nothing

    analyzeGroup g =
      if not g.recursive then Array.mapMaybe analyzeNonRecBinding g.bindings
      else case analyzeBinding g of
        Just pair -> [ pair ]
        Nothing -> []
  in Map.fromFoldable (Array.concatMap analyzeGroup groups)

-- | Analyze a closed effectful loop body (`tailRecM`, `forE`/`ST.for`,
-- | `foreachE`/`ST.foreach`, `foldM Effect`) to determine whether it accesses
-- | a single non-escaping `STRef`/`Effect.Ref` or `STArray` exclusively with
-- | pure primitive operations and `Int` values, allowing lock-hoisting and
-- | unboxed `i64` / `&mut Vec<i64>` execution across the loop.
analyzeClosedLoopCellWithSelf
  :: Maybe { name :: String, params :: Array String }
  -> ValueEnums
  -> String
  -> ReuseContext
  -> Map.Map String ExprType
  -> Map.Map String (Array (Tuple String ExprType))
  -> Map.Map String ExprType
  -> Set.Set String
  -> NeutralExpr
  -> Maybe ClosedLoopCell
analyzeClosedLoopCellWithSelf mbSelfLoop valueEnums currentMod reuseContext aritiesMap globalClassFields loopBound loopParams rootBody =
  let
    identOf mbId lvl = case mbId of
      Just (Ident n) -> sanitizeIdent n
      Nothing -> "lvl_" <> show (unwrap lvl)

    stripEff e@(NeutralExpr syn) = case syn of
      Typed _ inner -> stripEff inner
      Syn.TypeApp inner _ -> stripEff inner
      EffectDefer inner -> stripEff inner
      Abs _ inner -> stripEff inner
      UncurriedEffectAbs _ inner -> stripEff inner
      _ -> e

    isSelfCallee fn = case mbSelfLoop of
      Just sl -> directCallName currentMod fn == Just sl.name || localVarName fn == Just sl.name
      Nothing -> false

    selfParamIdx targetVar = mbSelfLoop >>= \sl -> Array.elemIndex targetVar sl.params

    checkSelfCallArgs targetVar argsArr =
      case selfParamIdx targetVar of
        Just pIdx ->
          (Array.index argsArr pIdx >>= localVarName) == Just targetVar
            && Array.all (\(Tuple i a) -> i == pIdx || isClosedPureExpr targetVar a) (Array.mapWithIndex Tuple argsArr)
        Nothing ->
          Array.all (isClosedPureExpr targetVar) argsArr

    -- Collect all mutable cell variables touched by known Ref/STRef/STArray ops
    -- plus any shadowed variable names.
    emptyC = { st: Set.empty, eff: Set.empty, stArr: Set.empty, shadowed: Set.empty }
    mergeC a b =
      { st: Set.union a.st b.st
      , eff: Set.union a.eff b.eff
      , stArr: Set.union a.stArr b.stArr
      , shadowed: Set.union a.shadowed b.shadowed
      }
    calleeNameOf fn = case localVarName fn of
      Just nm -> Just nm
      Nothing -> directCallName currentMod fn
    collectCells e@(NeutralExpr syn) = case syn of
      PrimEffect (EffectRefRead ref) -> case localVarName ref of
        Just r -> emptyC { st = Set.singleton r }
        Nothing -> collectCells ref
      PrimEffect (EffectRefWrite ref v) ->
        let base = collectCells v
        in case localVarName ref of
          Just r -> base { st = Set.insert r base.st }
          Nothing -> mergeC base (collectCells ref)
      App fn args ->
        let argsArr = NonEmptyArray.toArray args
            base0 = Array.foldl (\acc a -> mergeC acc (collectCells a)) (collectCells fn) argsArr
            base = case calleeNameOf fn >>= \nm -> Map.lookup nm reuseContext.stWorkerSpecs of
              Just spec | Array.length argsArr == spec.arity ->
                Array.foldl (\acc sp -> case Array.index argsArr sp.paramIdx >>= localVarName of
                  Just rVar -> acc { stArr = Set.insert rVar acc.stArr }
                  Nothing -> acc
                ) base0 spec.stParams
              _ -> base0
        in case directCallName currentMod fn, Array.last argsArr >>= localVarName of
          Just nm, Just rVar
            | nm == "Control_Monad_ST_Internal_read" || nm == "Control_Monad_ST_Internal_write"
              || nm == "Control_Monad_ST_Internal_modifyImpl" || nm == "Control_Monad_ST_Internal_modify"
              || nm == "Control_Monad_ST_Internal_modify_" ->
                base { st = Set.insert rVar base.st }
            | nm == "Effect_Ref_read" || nm == "Effect_Ref_write"
              || nm == "Effect_Ref_modifyImpl" || nm == "Effect_Ref_modify"
              || nm == "Effect_Ref_modify_" ->
                base { eff = Set.insert rVar base.eff }
            | nm == "Data_Array_ST_poke" || nm == "Data_Array_ST_peek" || nm == "Data_Array_ST_push" || nm == "Data_Array_ST_pop" || nm == "Data_Array_ST_length" ->
                base { stArr = Set.insert rVar base.stArr }
          _, _ -> base
      UncurriedApp fn args ->
        let base0 = Array.foldl (\acc a -> mergeC acc (collectCells a)) (collectCells fn) args
        in case calleeNameOf fn >>= \nm -> Map.lookup nm reuseContext.stWorkerSpecs of
          Just spec | Array.length args == spec.arity ->
            Array.foldl (\acc sp -> case Array.index args sp.paramIdx >>= localVarName of
              Just rVar -> acc { stArr = Set.insert rVar acc.stArr }
              Nothing -> acc
            ) base0 spec.stParams
          _ -> base0
      UncurriedEffectApp fn args ->
        let base = Array.foldl (\acc a -> mergeC acc (collectCells a)) (collectCells fn) args
        in case directCallName currentMod fn, Array.last args >>= localVarName of
          Just nm, Just rVar
            | nm == "Data_Array_ST_peekImpl" || nm == "Data_Array_ST_pokeImpl"
              || nm == "Data_Array_ST_pushImpl" || nm == "Data_Array_ST_popImpl" || nm == "Data_Array_ST_lengthImpl" ->
                base { stArr = Set.insert rVar base.stArr }
          _, _ -> base
      Let mbId lvl v b ->
        let m = mergeC (collectCells v) (collectCells b)
        in m { shadowed = Set.insert (identOf mbId lvl) m.shadowed }
      EffectBind mbId lvl v b ->
        let m = mergeC (collectCells v) (collectCells b)
        in m { shadowed = Set.insert (identOf mbId lvl) m.shadowed }
      LetRec _ bs b ->
        Array.foldl (\acc (Tuple (Ident n) v) -> let r = mergeC acc (collectCells v) in r { shadowed = Set.insert (sanitizeIdent n) r.shadowed }) (collectCells b) (NonEmptyArray.toArray bs)
      _ -> Array.foldl (\acc ch -> mergeC acc (collectCells ch)) emptyC (exprChildren e)

    isClosedPureExprSet targetSet = goP
      where
      goP (NeutralExpr syn) = case syn of
        Typed _ inner -> goP inner
        Syn.TypeApp inner _ -> goP inner
        Local mbId lvl -> not (Set.member (identOf mbId lvl) targetSet)
        Var _ -> true
        Fail _ -> true
        PrimUndefined -> true
        Lit (LitArray xs) -> Array.all goP xs
        Lit (LitRecord ps) -> Array.all (\(Prop _ pv) -> goP pv) ps
        Lit _ -> true
        CtorSaturated _ _ _ _ fs -> Array.all (\(Tuple _ fv) -> goP fv) fs
        Accessor base _ -> goP base
        Update base ps -> goP base && Array.all (\(Prop _ pv) -> goP pv) ps
        PrimOp (Op1 _ a) -> goP a
        PrimOp (Op2 _ a b) -> goP a && goP b
        Branch pairs def -> Array.all (\(Pair c b) -> goP c && goP b) (NonEmptyArray.toArray pairs) && goP def
        Let mbId lvl v b -> goP v && (Set.member (identOf mbId lvl) targetSet || goP b)
        App fn args ->
          let argsArr = NonEmptyArray.toArray args
              pureFn = isJust (matchFusedOptCall currentMod (NeutralExpr syn)) || case directCallName currentMod fn of
                Just nm -> nm == "Data_Array_length" || nm == "Data_Int_toNumber"
                  || nm == "Data_Int_floor" || nm == "Data_Int_ceil" || nm == "Data_Int_round"
                  || nm == "Data_Number_sqrt" || nm == "Data_Number_abs" || nm == "Data_Number_sin" || nm == "Data_Number_cos"
                  || nm == "Data_String_CodeUnits_length" || nm == "Data_Char_toCharCode" || nm == "Data_Enum_fromEnum"
                Nothing -> false
          in pureFn && Array.all goP argsArr
        UncurriedApp fn args ->
          let pureFn = isJust (matchFusedOptCall currentMod (NeutralExpr syn)) || case directCallName currentMod fn of
                Just nm -> nm == "Data_Array_unsafeIndexImpl" || nm == "Data_Array_indexImpl"
                Nothing -> false
          in pureFn && Array.all goP args
        _ -> false

    isClosedPureExpr targetVar = isClosedPureExprSet (Set.singleton targetVar)

    isIntExpr curBound e = unwrapType (inferTypeExpr currentMod aritiesMap globalClassFields curBound e) == Int

    isRefRead isST targetVar e = case stripEff e of
      NeutralExpr (PrimEffect (EffectRefRead ref)) -> isST && localVarName ref == Just targetVar
      NeutralExpr (App fn args) -> case directCallName currentMod fn, NonEmptyArray.toArray args of
        Just "Control_Monad_ST_Internal_read", [ ref ] -> isST && localVarName ref == Just targetVar
        Just "Effect_Ref_read", [ ref ] -> not isST && localVarName ref == Just targetVar
        _, _ -> false
      _ -> false

    checkClosedIntRef targetVar isST = goR true
      where
      mergeRW a b = { reads: a.reads || b.reads, writes: a.writes || b.writes }
      goR inTail curBound rawE = case stripCodegenWrappers rawE of
        NeutralExpr (EffectDefer inner) -> goR inTail curBound inner
        NeutralExpr (EffectPure e) ->
          if isClosedPureExpr targetVar e then Just { reads: false, writes: false } else Nothing
        NeutralExpr (Fail _) -> Just { reads: false, writes: false }
        NeutralExpr (PrimEffect (EffectRefRead ref))
          | isST && localVarName ref == Just targetVar ->
              Just { reads: true, writes: false }
        NeutralExpr (PrimEffect (EffectRefWrite ref valE))
          | isST && localVarName ref == Just targetVar && isClosedPureExpr targetVar valE && isIntExpr curBound valE ->
              Just { reads: false, writes: true }
        NeutralExpr (App fn args) ->
          let argsArr = NonEmptyArray.toArray args
          in if inTail && isSelfCallee fn && checkSelfCallArgs targetVar argsArr then
               Just { reads: false, writes: false }
             else case directCallName currentMod fn, argsArr of
            Just "Control_Monad_ST_Internal_read", [ ref ] | isST && localVarName ref == Just targetVar ->
              Just { reads: true, writes: false }
            Just "Effect_Ref_read", [ ref ] | not isST && localVarName ref == Just targetVar ->
              Just { reads: true, writes: false }
            Just "Control_Monad_ST_Internal_write", [ valE, ref ]
              | isST && localVarName ref == Just targetVar && isClosedPureExpr targetVar valE && isIntExpr curBound valE ->
                  Just { reads: false, writes: true }
            Just "Effect_Ref_write", [ valE, ref ]
              | not isST && localVarName ref == Just targetVar && isClosedPureExpr targetVar valE && isIntExpr curBound valE ->
                  Just { reads: false, writes: true }
            _, _ -> case inlineRefModifyCall currentMod fn argsArr of
              Just spec
                | localVarName spec.ref == Just targetVar
                , String.contains (Pattern "ST_Internal") spec.fnPrefix == isST ->
                    case stripCodegenWrappers spec.cb of
                      NeutralExpr (Abs params cbBody)
                        | [ Tuple mbId lvl ] <- NonEmptyArray.toArray params ->
                            let pName = identOf mbId lvl
                                cbBound = if pName == "_" then curBound else Map.insert pName Int curBound
                            in if pName == targetVar then Nothing
                               else case spec.kind, extractStateValueBody cbBody of
                                 "modifyImpl", Just sv ->
                                   let checkSv st idx = case Array.index sv.lets idx of
                                         Nothing ->
                                           isClosedPureExpr targetVar sv.stateExpr
                                             && isClosedPureExpr targetVar sv.valueExpr
                                             && isIntExpr st sv.stateExpr
                                         Just entry ->
                                           entry.name /= targetVar
                                             && isClosedPureExpr targetVar entry.val
                                             && checkSv (Map.insert entry.name (inferTypeExpr currentMod aritiesMap globalClassFields st entry.val) st) (idx + 1)
                                   in if checkSv cbBound 0 then Just { reads: true, writes: true } else Nothing
                                 "modify_", _ ->
                                   if isClosedPureExpr targetVar cbBody && isIntExpr cbBound cbBody
                                     then Just { reads: true, writes: true } else Nothing
                                 "modify", _ ->
                                   if isClosedPureExpr targetVar cbBody && isIntExpr cbBound cbBody
                                     then Just { reads: true, writes: true } else Nothing
                                 _, _ -> Nothing
                      _ -> Nothing
              _ -> Nothing
        NeutralExpr (EffectBind mbId lvl val cont) -> do
          let bName = identOf mbId lvl
              realVal = stripEff val
          guard (bName /= targetVar)
          r1 <- goR false curBound realVal
          let valTy = inferTypeExpr currentMod aritiesMap globalClassFields curBound val
              boundTy =
                if isRefRead isST targetVar realVal then Int
                else case unwrapType valTy of
                  ADT _ _ [t] -> t
                  _ -> Any
              nextBound = if bName == "_" then curBound else Map.insert bName boundTy curBound
          r2 <- goR inTail nextBound cont
          pure (mergeRW r1 r2)
        NeutralExpr (Branch pairs def) -> do
          guard (Array.all (\(Pair c _) -> isClosedPureExpr targetVar c) (NonEmptyArray.toArray pairs))
          rDef <- goR inTail curBound def
          Array.foldl (\mbAcc (Pair _ arm) -> do
            acc <- mbAcc
            rArm <- goR inTail curBound arm
            pure (mergeRW acc rArm)
          ) (Just rDef) (NonEmptyArray.toArray pairs)
        NeutralExpr (Let mbId lvl val b) ->
          let bName = identOf mbId lvl
          in case inlineEffectLetWith reuseContext currentMod bName val b of
            Just inlined -> goR inTail curBound inlined
            Nothing ->
              if bName /= targetVar && isClosedPureExpr targetVar val then
                let vTy = inferTypeExpr currentMod aritiesMap globalClassFields curBound val
                in goR inTail (Map.insert bName vTy curBound) b
              else Nothing
        _ -> Nothing

    declaredSTArrHint nm = case Map.lookup nm loopBound of
      Just ty -> case unwrapType ty of
        ADT _ _ args -> case Array.last args of
          Just et -> case unwrapType et of
            Int -> Just STArrInt
            Number -> Just STArrNumber
            Boolean -> Just STArrBool
            Any -> Nothing
            _ -> Just STArrBoxed
          Nothing -> Nothing
        _ -> Nothing
      Nothing -> Nothing

    hintFromExprType ty = case unwrapType ty of
      Int -> Just STArrInt
      Number -> Just STArrNumber
      Boolean -> Just STArrBool
      Any -> Nothing
      _ -> Just STArrBoxed

    checkClosedSTArrs targetSet = goA true
      where
      emptyRes = { info: Map.empty, perms: [] }
      mergeEntry a b = { writes: a.writes || b.writes, hints: Set.union a.hints b.hints }
      mergeInfo = Map.unionWith mergeEntry
      mergeRes a b = { info: mergeInfo a.info b.info, perms: a.perms <> b.perms }
      recOp nm writes mbHint =
        { info: Map.singleton nm { writes, hints: fromMaybe Set.empty (map Set.singleton mbHint) }, perms: [] }
      checkSelfCallArgsSet argsArr =
        case mbSelfLoop of
          Just sl | Array.length argsArr == Array.length sl.params ->
            let paramTargetList = Array.mapMaybe (\(Tuple i p) ->
                  if Set.member p targetSet then Just (Tuple i p) else Nothing
                ) (Array.mapWithIndex Tuple sl.params)
                paramTargetMap = Map.fromFoldable paramTargetList
                targetParamSet = Set.fromFoldable (map (\(Tuple _ p) -> p) paramTargetList)
                step mbAcc (Tuple i a) = do
                  acc <- mbAcc
                  case Map.lookup i paramTargetMap of
                    Just pNm -> do
                      aNm <- localVarName a
                      guard (Set.member aNm targetParamSet && not (Set.member aNm acc.used))
                      pure { used: Set.insert aNm acc.used, perms: if aNm == pNm then acc.perms else Array.snoc acc.perms (Tuple pNm aNm) }
                    Nothing ->
                      if isClosedPureExprSet targetSet a then Just acc else Nothing
            in map _.perms (Array.foldl step (Just { used: Set.empty, perms: [] }) (Array.mapWithIndex Tuple argsArr))
          _ -> Nothing
      checkWorkerCall fn argsArr = do
        calleeNm <- calleeNameOf fn
        spec <- Map.lookup calleeNm reuseContext.stWorkerSpecs
        guard (Array.length argsArr == spec.arity)
        let stMap = Map.fromFoldable (map (\sp -> Tuple sp.paramIdx sp) spec.stParams)
            checkArgs = Array.foldl (\mbAcc (Tuple i arg) -> do
              acc <- mbAcc
              case Map.lookup i stMap of
                Just sp -> do
                  aNm <- localVarName arg
                  if Set.member aNm targetSet then
                    pure { info: mergeInfo acc.info (Map.singleton aNm { writes: not sp.readOnly, hints: Set.singleton sp.elemKind })
                         , seen: Array.snoc acc.seen { nm: aNm, ro: sp.readOnly } }
                  else case Map.lookup aNm reuseContext.intSTArrVars of
                    Just stInfo | stInfo.elemKind == sp.elemKind && (not stInfo.readOnly || sp.readOnly) ->
                      pure { info: acc.info, seen: Array.snoc acc.seen { nm: aNm, ro: sp.readOnly } }
                    _ -> Nothing
                Nothing ->
                  if isClosedPureExprSet targetSet arg then Just acc else Nothing
            ) (Just { info: Map.empty, seen: [] }) (Array.mapWithIndex Tuple argsArr)
        res <- checkArgs
        let noAliasConflict = Array.all (\i -> case Array.index res.seen i of
              Nothing -> true
              Just a -> Array.all (\b -> a.nm /= b.nm || (a.ro && b.ro)) (Array.drop (i + 1) res.seen)
            ) (Array.range 0 (Array.length res.seen - 1))
        guard noAliasConflict
        pure { info: res.info, perms: [] }
      hasMaybe = Map.member "Data_Maybe_Just" aritiesMap && Map.member "Data_Maybe_Nothing" aritiesMap
      goA inTail curBound rawE = case stripCodegenWrappers rawE of
        NeutralExpr (EffectDefer inner) -> goA inTail curBound inner
        NeutralExpr (EffectPure e) ->
          if isClosedPureExprSet targetSet e then Just emptyRes else Nothing
        NeutralExpr (Fail _) -> Just emptyRes
        NeutralExpr (UncurriedApp fn args) -> checkWorkerCall fn args
        NeutralExpr (App fn args) ->
          let argsArr = NonEmptyArray.toArray args
          in if inTail && isSelfCallee fn then
               map (\ps -> { info: Map.empty, perms: ps }) (checkSelfCallArgsSet argsArr)
             else case checkWorkerCall fn argsArr of
               Just wr -> Just wr
               Nothing -> case tailRecEffectCall currentMod fn argsArr of
                 Just tr | isClosedPureExprSet targetSet tr.seed ->
                   case extractTailRecCallback currentMod reuseContext.directEffFns aritiesMap globalClassFields curBound tr.callback of
                     Just cb
                       | not (Set.member cb.trParamName targetSet)
                       , Array.all (\pl -> not (Set.member pl.name targetSet) && isClosedPureExprSet targetSet pl.val) cb.preludeLets ->
                           let cbBound = Map.insert cb.trParamName cb.paramTy cb.innerBound
                               cbExp = expandSmallDirectEffCalls currentMod reuseContext.directEffFns cb.stepBody
                           in goA false cbBound cbExp
                     _ -> Nothing
                 _ -> case directCallName currentMod fn, argsArr of
                   Just "Data_Array_ST_poke", [ idxE, valE, arrE ]
                     | Just nm <- localVarName arrE, Set.member nm targetSet
                     , isClosedPureExprSet targetSet idxE && isClosedPureExprSet targetSet valE ->
                         Just (recOp nm true (hintFromExprType (inferTypeExpr currentMod aritiesMap globalClassFields curBound valE)))
                   Just "Data_Array_ST_push", [ valE, arrE ]
                     | Just nm <- localVarName arrE, Set.member nm targetSet
                     , isClosedPureExprSet targetSet valE ->
                         Just (recOp nm true (hintFromExprType (inferTypeExpr currentMod aritiesMap globalClassFields curBound valE)))
                   Just "Data_Array_ST_length", [ arrE ]
                     | Just nm <- localVarName arrE, Set.member nm targetSet ->
                         Just (recOp nm false Nothing)
                   Just "Data_Array_ST_peek", [ idxE, arrE ]
                     | not inTail, Just nm <- localVarName arrE, Set.member nm targetSet
                     , isClosedPureExprSet targetSet idxE ->
                         Just (recOp nm false Nothing)
                   Just "Data_Array_ST_pop", [ arrE ]
                     | not inTail, Just nm <- localVarName arrE, Set.member nm targetSet ->
                         Just (recOp nm true Nothing)
                   _, _ -> Nothing
        NeutralExpr (UncurriedEffectApp fn args) ->
          case directCallName currentMod fn, args of
            Just "Data_Array_ST_pokeImpl", [ idxE, valE, arrE ]
              | Just nm <- localVarName arrE, Set.member nm targetSet
              , isClosedPureExprSet targetSet idxE && isClosedPureExprSet targetSet valE ->
                  Just (recOp nm true (hintFromExprType (inferTypeExpr currentMod aritiesMap globalClassFields curBound valE)))
            Just "Data_Array_ST_pushImpl", [ valE, arrE ]
              | Just nm <- localVarName arrE, Set.member nm targetSet
              , isClosedPureExprSet targetSet valE ->
                  Just (recOp nm true (hintFromExprType (inferTypeExpr currentMod aritiesMap globalClassFields curBound valE)))
            Just "Data_Array_ST_lengthImpl", [ arrE ]
              | Just nm <- localVarName arrE, Set.member nm targetSet ->
                  Just (recOp nm false Nothing)
            _, _ -> case extractPeekImplCall currentMod (NeutralExpr (UncurriedEffectApp fn args)) of
              Just pc
                | not inTail, hasMaybe
                , Just nm <- localVarName pc.arr, Set.member nm targetSet
                , isClosedPureExprSet targetSet pc.idx ->
                    Just (recOp nm false Nothing)
              _ -> case extractPopImplCall currentMod (NeutralExpr (UncurriedEffectApp fn args)) of
                Just popc
                  | not inTail, hasMaybe
                  , Just nm <- localVarName popc.arr, Set.member nm targetSet ->
                      Just (recOp nm true Nothing)
                _ -> Nothing
        NeutralExpr (EffectBind mbId lvl val cont) -> do
          let bName = identOf mbId lvl
              realVal = stripEff val
          guard (not (Set.member bName targetSet))
          case extractPeekImplCall currentMod realVal of
            Just pc -> do
              arrNm <- localVarName pc.arr
              guard (Set.member arrNm targetSet && isClosedPureExprSet targetSet pc.idx)
              let fv = "__purust_peek_" <> bName
                  declTy = fromMaybe Any (map stArrElemType (declaredSTArrHint arrNm))
              case extractFusedPeekBranch bName fv cont of
                Just br -> do
                  let justReturnsFv = case stripCodegenWrappers br.justArm of
                        NeutralExpr (EffectPure je) -> localVarName je == Just fv
                        _ -> false
                      nHint = if justReturnsFv then
                        case stripCodegenWrappers br.nothingArm of
                          NeutralExpr (EffectPure ne) -> hintFromExprType (inferTypeExpr currentMod aritiesMap globalClassFields curBound ne)
                          _ -> Nothing
                      else Nothing
                      fvTy = case nHint of
                        Just h -> stArrElemType h
                        Nothing -> declTy
                  rJ <- goA inTail (Map.insert fv fvTy curBound) br.justArm
                  rN <- goA inTail curBound br.nothingArm
                  pure (mergeRes (recOp arrNm false nHint) (mergeRes rJ rN))
                Nothing -> case extractFusedPeekLet bName fv cont of
                  Just pl
                    | not (Set.member pl.letName targetSet)
                    , not (isEffectNode pl.justVal) && not (isEffectNode pl.nothingVal)
                    , isClosedPureExprSet targetSet pl.justVal && isClosedPureExprSet targetSet pl.nothingVal -> do
                        let nTy = inferTypeExpr currentMod aritiesMap globalClassFields curBound pl.nothingVal
                            nHint = if localVarName pl.justVal == Just fv then hintFromExprType nTy else Nothing
                            fvTy = case nHint of
                              Just h -> stArrElemType h
                              Nothing -> declTy
                            jTy = inferTypeExpr currentMod aritiesMap globalClassFields (Map.insert fv fvTy curBound) pl.justVal
                            letTy = if unwrapType jTy == unwrapType nTy then jTy
                                    else if unwrapType jTy == Any then nTy
                                    else if unwrapType nTy == Any then jTy
                                    else Any
                        rRest <- goA inTail (Map.insert pl.letName letTy curBound) pl.rest
                        pure (mergeRes (recOp arrNm false nHint) rRest)
                  _ -> do
                    guard hasMaybe
                    let valTy = inferTypeExpr currentMod aritiesMap globalClassFields curBound val
                        boundTy = case unwrapType valTy of
                          ADT _ _ [t] -> t
                          _ -> Any
                        nextBound = if bName == "_" then curBound else Map.insert bName boundTy curBound
                    rCont <- goA inTail nextBound cont
                    pure (mergeRes (recOp arrNm false Nothing) rCont)
            Nothing -> do
              r1 <- goA false curBound realVal
              let valTy = inferTypeExpr currentMod aritiesMap globalClassFields curBound val
                  boundTy = case unwrapType valTy of
                    ADT _ _ [t] -> t
                    _ -> Any
                  nextBound = if bName == "_" then curBound else Map.insert bName boundTy curBound
              r2 <- goA inTail nextBound cont
              pure (mergeRes r1 r2)
        NeutralExpr (Branch pairs def) -> do
          guard (Array.all (\(Pair c _) -> isClosedPureExprSet targetSet c) (NonEmptyArray.toArray pairs))
          rDef <- goA inTail curBound def
          Array.foldl (\mbAcc (Pair _ arm) -> do
            acc <- mbAcc
            rArm <- goA inTail curBound arm
            pure (mergeRes acc rArm)
          ) (Just rDef) (NonEmptyArray.toArray pairs)
        NeutralExpr (Let mbId lvl val b) ->
          let bName = identOf mbId lvl
          in case inlineEffectLetWith reuseContext currentMod bName val b of
            Just inlined -> goA inTail curBound inlined
            Nothing ->
              if not (Set.member bName targetSet) && isClosedPureExprSet targetSet val then
                let vTy = inferTypeExpr currentMod aritiesMap globalClassFields curBound val
                in goA inTail (Map.insert bName vTy curBound) b
              else Nothing
        _ -> Nothing

    closePerms perms m =
      let step cur = Array.foldl (\acc (Tuple a b) ->
            let ea = fromMaybe { writes: false, hints: Set.empty } (Map.lookup a acc)
                eb = fromMaybe { writes: false, hints: Set.empty } (Map.lookup b acc)
                merged = { writes: ea.writes || eb.writes, hints: Set.union ea.hints eb.hints }
            in Map.insert a merged (Map.insert b merged acc)) cur perms
      in if Array.null perms then m else step (step (step m))

    cells = collectCells rootBody
    allVars = Set.union cells.st (Set.union cells.eff cells.stArr)
    eligibleVar nm =
      (not (Set.member nm loopParams) || isJust (selfParamIdx nm))
        && not (Set.member nm cells.shadowed)
        && not (Map.member nm reuseContext.intRefVars)
        && not (Map.member nm reuseContext.intSTArrVars)
        && case Map.lookup nm loopBound of
             Just ty -> codegenExprTypeWithValueEnums valueEnums currentMod false ty == "crate::UnknownType"
             Nothing -> false
    arrVars = Array.fromFoldable cells.stArr
  in if Set.isEmpty cells.st && Set.isEmpty cells.eff && not (Array.null arrVars) && Array.length arrVars <= 6 && Array.all eligibleVar arrVars then
       case checkClosedSTArrs cells.stArr loopBound rootBody of
         Just stRes ->
           let seedMap = Array.foldl (\acc nm ->
                 case declaredSTArrHint nm of
                   Just h -> Map.insertWith (\a b -> { writes: a.writes || b.writes, hints: Set.union a.hints b.hints }) nm { writes: false, hints: Set.singleton h } acc
                   Nothing -> acc
               ) stRes.info arrVars
               infoMap = closePerms stRes.perms seedMap
               specs = map (\nm ->
                 let entry = fromMaybe { writes: true, hints: Set.empty } (Map.lookup nm infoMap)
                     declH = declaredSTArrHint nm
                     allHints = entry.hints
                     elemKind =
                       if Set.member STArrBoxed allHints then STArrBoxed
                       else case Array.fromFoldable allHints of
                         [ single ] -> single
                         _ -> fromMaybe STArrBoxed declH
                 in { varName: nm, elemKind, readOnly: not entry.writes }
               ) arrVars
           in Just (ClosedSTArrs specs)
         Nothing -> Nothing
     else case Array.fromFoldable allVars of
       [ targetVar ] | eligibleVar targetVar ->
         let inST = Set.member targetVar cells.st
             inEff = Set.member targetVar cells.eff
             inArr = Set.member targetVar cells.stArr
         in if inST && not inEff && not inArr then
              case checkClosedIntRef targetVar true loopBound rootBody of
                Just rw | rw.reads || rw.writes ->
                  Just (ClosedIntRef { varName: targetVar, isST: true, reads: rw.reads, writes: rw.writes })
                _ -> Nothing
            else if inEff && not inST && not inArr then
              case checkClosedIntRef targetVar false loopBound rootBody of
                Just rw | rw.reads || rw.writes ->
                  Just (ClosedIntRef { varName: targetVar, isST: false, reads: rw.reads, writes: rw.writes })
                _ -> Nothing
            else Nothing
       _ -> Nothing

wrapClosedLoopCell
  :: ValueEnums
  -> String
  -> ReuseContext
  -> Map.Map String ExprType
  -> Map.Map String (Array (Tuple String ExprType))
  -> Map.Map String ExprType
  -> Set.Set String
  -> NeutralExpr
  -> (ReuseContext -> Boolean -> String)
  -> String
wrapClosedLoopCell = wrapClosedLoopCellWithSelf Nothing

wrapClosedLoopCellWithSelf
  :: Maybe String
  -> ValueEnums
  -> String
  -> ReuseContext
  -> Map.Map String ExprType
  -> Map.Map String (Array (Tuple String ExprType))
  -> Map.Map String ExprType
  -> Set.Set String
  -> NeutralExpr
  -> (ReuseContext -> Boolean -> String)
  -> String
wrapClosedLoopCellWithSelf mbSelfLoop =
  wrapClosedLoopCellWithSelfParams (map (\nm -> { name: nm, params: [] }) mbSelfLoop)

wrapClosedLoopCellWithSelfParams
  :: Maybe { name :: String, params :: Array String }
  -> ValueEnums
  -> String
  -> ReuseContext
  -> Map.Map String ExprType
  -> Map.Map String (Array (Tuple String ExprType))
  -> Map.Map String ExprType
  -> Set.Set String
  -> NeutralExpr
  -> (ReuseContext -> Boolean -> String)
  -> String
wrapClosedLoopCellWithSelfParams mbSelfLoop valueEnums currentMod reuseContext aritiesMap globalClassFields loopBound loopParams rootBody emitLoop =
  case analyzeClosedLoopCellWithSelf mbSelfLoop valueEnums currentMod reuseContext aritiesMap globalClassFields loopBound loopParams rootBody of
    Nothing -> emitLoop reuseContext false
    Just (ClosedIntRef r) ->
      let stPrefix = if currentMod == "Control_Monad_ST_Internal" then "crate::" else "Purs_Control_Monad_ST_Internal::"
          refPrefix = if currentMod == "Effect_Ref" then "crate::" else "Purs_Effect_Ref::"
          Tuple cellDecl cellExpr = case Map.lookup r.varName reuseContext.hoistedRefs of
            Just h | h.isST == r.isST -> Tuple "" h.cellVar
            _ ->
              let unwrapFn = if r.isST then stPrefix <> "Control_Monad_ST_Internal_unwrap_cell" else refPrefix <> "Effect_Ref_unwrap_cell"
              in Tuple ("let __purust_cl_cell = " <> unwrapFn <> "(&" <> r.varName <> ");\n    ") "__purust_cl_cell"
          valVar = "__purust_rv_" <> r.varName
      in if not r.reads && r.writes then
           let wrVar = "__purust_rw_" <> r.varName
               fastCtx = reuseContext { intRefVars = Map.insert r.varName { valVar, isST: r.isST, trackWritten: Just wrVar } reuseContext.intRefVars }
           in "{\n    " <> cellDecl <> "let mut " <> valVar <> ": i64 = 0;\n    let mut " <> wrVar <> ": bool = false;\n    let __purust_cl_res = {\n        " <> emitLoop fastCtx true <> "\n    };\n    if " <> wrVar <> " {\n        *" <> cellExpr <> ".lock() = purust_core::Value::Int(" <> valVar <> ");\n    }\n    __purust_cl_res\n}"
         else if r.reads && not r.writes then
           let fastCtx = reuseContext { intRefVars = Map.insert r.varName { valVar, isST: r.isST, trackWritten: Nothing } reuseContext.intRefVars }
           in "{\n    " <> cellDecl <> "let __purust_cl_opt = if let purust_core::Value::Int(__v) = *" <> cellExpr <> ".lock() { std::option::Option::Some(__v) } else { std::option::Option::None };\n    if let std::option::Option::Some(mut " <> valVar <> ") = __purust_cl_opt {\n        " <> emitLoop fastCtx true <> "\n    } else {\n        " <> emitLoop reuseContext false <> "\n    }\n}"
         else
           let fastCtx = reuseContext { intRefVars = Map.insert r.varName { valVar, isST: r.isST, trackWritten: Nothing } reuseContext.intRefVars }
           in "{\n    " <> cellDecl <> "let mut __purust_cl_guard = " <> cellExpr <> ".lock();\n    if let purust_core::Value::Int(mut " <> valVar <> ") = *__purust_cl_guard {\n        let __purust_cl_res = {\n            " <> emitLoop fastCtx true <> "\n        };\n        *__purust_cl_guard = purust_core::Value::Int(" <> valVar <> ");\n        __purust_cl_res\n    } else {\n        drop(__purust_cl_guard);\n        " <> emitLoop reuseContext false <> "\n    }\n}"
    Just (ClosedSTArrs arrs) ->
      let arrStPrefix = if currentMod == "Data_Array_ST" then "crate::" else "Purs_Data_Array_ST::"
          blkLabel = "'__purust_st_blk_" <> (fromMaybe "0" (map _.varName (Array.head arrs)))
          fastEntries = map (\a ->
            Tuple a.varName { vecVar: "__purust_starr_vec_" <> a.varName, elemKind: a.elemKind, readOnly: a.readOnly }
          ) arrs
          fastCtx = reuseContext { intSTArrVars = Map.union (Map.fromFoldable fastEntries) reuseContext.intSTArrVars }
          n = Array.length arrs
          cellDecls = String.joinWith "" (Array.mapWithIndex (\i a ->
            "    let __st_c_" <> show i <> " = " <> arrStPrefix <> "purust_st_array(&" <> a.varName <> ");\n"
          ) arrs)
          disjointChecks =
            if n <= 1 then []
            else Array.concatMap (\i ->
              map (\j -> "!std::ptr::eq(__st_c_" <> show i <> ", __st_c_" <> show j <> ")") (Array.range (i + 1) (n - 1))
            ) (Array.range 0 (n - 2))
          guardDecls = String.joinWith "" (Array.mapWithIndex (\i a ->
            let mutKw = if a.readOnly then "" else "mut "
                initEmpty = if a.readOnly then "" else
                  "        if matches!(*__st_g_" <> show i <> ", " <> arrStPrefix <> "PurustSTBuf::Empty) {\n" <>
                  "            *__st_g_" <> show i <> " = " <> arrStPrefix <> "PurustSTBuf::" <> stArrBufVariant a.elemKind <> "(std::rc::Rc::new(std::vec::Vec::new()));\n" <>
                  "        }\n"
            in "        let " <> mutKw <> "__st_g_" <> show i <> " = __st_c_" <> show i <> ".lock();\n" <> initEmpty
          ) arrs)
          optExprs = Array.mapWithIndex (\i a ->
            let variant = arrStPrefix <> "PurustSTBuf::" <> stArrBufVariant a.elemKind
            in if a.readOnly then
                 "match &*__st_g_" <> show i <> " { " <> arrStPrefix <> "PurustSTBuf::Empty => std::option::Option::Some(&[][..]), " <> variant <> "(ref __rc) => std::option::Option::Some(__rc.as_slice()), _ => std::option::Option::None }"
               else
                 "match *__st_g_" <> show i <> " { " <> variant <> "(ref mut __rc) => std::option::Option::Some(std::rc::Rc::make_mut(__rc)), _ => std::option::Option::None }"
          ) arrs
          patBinds = map (\a -> "std::option::Option::Some(mut __purust_starr_vec_" <> a.varName <> ")") arrs
          patStr = if n == 1 then fromMaybe "_" (Array.head patBinds) else "(" <> String.joinWith ", " patBinds <> ")"
          valStr = if n == 1 then fromMaybe "std::option::Option::None" (Array.head optExprs) else "(" <> String.joinWith ", " optExprs <> ")"
          lockedInner =
            guardDecls <>
            "        if let " <> patStr <> " = " <> valStr <> " {\n" <>
            "            break " <> blkLabel <> " {\n                " <> emitLoop fastCtx true <> "\n            };\n" <>
            "        }\n"
          disjointWrapped =
            if Array.null disjointChecks then
              "    {\n" <> lockedInner <> "    }\n"
            else
              "    if " <> String.joinWith " && " disjointChecks <> " {\n" <> lockedInner <> "    }\n"
      in blkLabel <> ": {\n" <> cellDecls <> disjointWrapped <> "    " <> emitLoop reuseContext false <> "\n}"

canDirectSlotMutate :: String -> Maybe LoopContext -> String -> NeutralExpr -> String -> Set.Set String -> NeutralExpr -> Boolean
canDirectSlotMutate currentMod mbLoop arrNm idxExpr targetVar allowedFields = walk
  where
  identOf mbId lvl = case mbId of
    Just (Ident n) -> sanitizeIdent n
    Nothing -> "lvl_" <> show (unwrap lvl)
  extractPoke e = case stripCodegenWrappers e of
    NeutralExpr (EffectDefer inner) -> extractPoke inner
    NeutralExpr (EffectBind _ _ inner (NeutralExpr (EffectPure _))) -> extractPoke inner
    NeutralExpr (EffectBind _ _ inner (NeutralExpr (Typed _ (NeutralExpr (EffectPure _))))) -> extractPoke inner
    NeutralExpr (App fn args) -> case directCallName currentMod fn, NonEmptyArray.toArray args of
      Just "Data_Array_ST_poke", [ iE, vE, aE ] -> Just { idxE: iE, valE: vE, arrE: aE }
      _, _ -> Nothing
    NeutralExpr (UncurriedEffectApp fn args) -> case directCallName currentMod fn, args of
      Just "Data_Array_ST_pokeImpl", [ iE, vE, aE ] -> Just { idxE: iE, valE: vE, arrE: aE }
      _, _ -> Nothing
    _ -> Nothing
  okTailOnlyArr e =
    if not (Set.member arrNm (freeVariables e)) then true
    else case stripCodegenWrappers e of
      NeutralExpr (EffectPure inner) -> okTailOnlyArr inner
      NeutralExpr (App fn args) -> case mbLoop of
        Just l
          | l.tco
          , (directCallName currentMod fn == Just l.name || localVarName fn == Just l.name)
          , argsArr <- NonEmptyArray.toArray args
          , Array.length argsArr == Array.length l.params ->
              Array.all (\(Tuple pNm arg) ->
                if pNm == arrNm then localVarName arg == Just arrNm
                else not (Set.member arrNm (freeVariables arg))
              ) (Array.zip l.params argsArr)
        _ -> false
      NeutralExpr (Branch bs def) ->
        Array.all (\(Pair c b) -> not (Set.member arrNm (freeVariables c)) && okTailOnlyArr b) (NonEmptyArray.toArray bs)
          && okTailOnlyArr def
      NeutralExpr (Let mbId lvl v b) ->
        not (Set.member arrNm (freeVariables v))
          && identOf mbId lvl /= arrNm
          && okTailOnlyArr b
      _ -> false
  safeRead e =
    not (Set.member arrNm (freeVariables e))
      && onlyBorrowedRefPropUses targetVar e
      && allDirectRecPropsValid targetVar allowedFields e
  walk e = case stripCodegenWrappers e of
    NeutralExpr (Let mbId lvl v b) ->
      let nm = identOf mbId lvl
      in safeRead v && nm /= targetVar && nm /= arrNm && walk b
    NeutralExpr (EffectBind mbId lvl act cont) ->
      let nm = identOf mbId lvl
      in if nm == targetVar || nm == arrNm then false
         else case extractPoke act of
           Just pk
             | localVarName pk.arrE == Just arrNm
             , eqPureKeyExpr pk.idxE idxExpr
             , NeutralExpr (Update baseE props) <- stripCodegenWrappers pk.valE
             , localVarName baseE == Just targetVar ->
                 let updKeys = Set.fromFoldable (map (\(Prop k _) -> k) props)
                 in Array.all (\(Prop k v) -> Set.member k allowedFields && safeRead v) props
                      && onlyBorrowedRefPropUses targetVar cont
                      && allDirectRecPropsValid targetVar (Set.difference allowedFields updKeys) cont
                      && okTailOnlyArr cont
           _ -> safeRead act && walk cont
    _ -> false

onlyBorrowedRefPropUses :: String -> NeutralExpr -> Boolean
onlyBorrowedRefPropUses targetVar = go
  where
  identOf mbId lvl = case mbId of
    Just (Ident n) -> sanitizeIdent n
    Nothing -> "lvl_" <> show (unwrap lvl)
  go e@(NeutralExpr syn) = case syn of
    Typed _ inner -> go inner
    Syn.TypeApp inner _ -> go inner
    Accessor base (GetProp _) | localVarName base == Just targetVar -> true
    Local mbId lvl -> identOf mbId lvl /= targetVar
    Let mbId lvl v b -> go v && (identOf mbId lvl == targetVar || go b)
    EffectBind mbId lvl v b -> go v && (identOf mbId lvl == targetVar || go b)
    Abs ps _ ->
      if Array.any (\(Tuple m l) -> identOf m l == targetVar) (NonEmptyArray.toArray ps) then true
      else not (exprMentionsVar targetVar e)
    UncurriedAbs ps _ ->
      if Array.any (\(Tuple m l) -> identOf m l == targetVar) ps then true
      else not (exprMentionsVar targetVar e)
    UncurriedEffectAbs ps _ ->
      if Array.any (\(Tuple m l) -> identOf m l == targetVar) ps then true
      else not (exprMentionsVar targetVar e)
    LetRec _ _ _ -> not (exprMentionsVar targetVar e)
    _ -> Array.all go (exprChildren e)

-- | Match `case Regex.match re s of Just arr -> case fromJust (head arr) of Just tok -> ... length tok ...; Nothing -> n; Nothing -> n`
-- | and rewrite `length tok` directly to `lenVar :: i64` from `Data_String_Regex_match_first_len`.
extractFusedRegexMatchFirstLenBranch
  :: String
  -> String
  -> String
  -> NeutralExpr
  -> Maybe { justArm :: NeutralExpr, nothingArm :: NeutralExpr }
extractFusedRegexMatchFirstLenBranch currentMod targetName lenVar body =
  let
    identOf mbId lvl = case mbId of
      Just (Ident n) -> sanitizeIdent n
      Nothing -> "lvl_" <> show (unwrap lvl)
    matchIsTag varNm ctorNm cond = case stripCodegenWrappers cond of
      NeutralExpr (PrimOp (Op1 (OpIsTag (Qualified _ (Ident cn))) scrut))
        | cn == ctorNm && localVarName scrut == Just varNm -> true
      _ -> false
    isJustFieldOf varNm e = case stripCodegenWrappers e of
      NeutralExpr (Accessor base (GetCtorField _ _ (ProperName "Maybe") (Ident "Just") _ 0))
        | localVarName base == Just varNm -> true
      _ -> false
    isZeroInt e = case stripCodegenWrappers e of
      NeutralExpr (Lit (LitInt 0)) -> true
      _ -> false
    isIndex0Of varNm e = case matchFusedOptCall currentMod e of
      Just (OptArrayIndex arrArg idxArg) -> isJustFieldOf varNm arrArg && isZeroInt idxArg
      _ -> case stripCodegenWrappers e of
        NeutralExpr (App fn args) -> case directCallName currentMod fn, NonEmptyArray.toArray args of
          Just "Data_Array_head", [ arrArg ] -> isJustFieldOf varNm arrArg
          Just "Data_Array_index", [ arrArg, idxArg ] -> isJustFieldOf varNm arrArg && isZeroInt idxArg
          Just "Data_Array__index", [ jArg, nArg, arrArg, idxArg ] ->
            directCallName currentMod jArg == Just "Data_Maybe_Just"
              && directCallName currentMod nArg == Just "Data_Maybe_Nothing"
              && isJustFieldOf varNm arrArg && isZeroInt idxArg
          _, _ -> false
        _ -> false
    isFailExpr e = case stripCodegenWrappers e of
      NeutralExpr (Fail _) -> true
      _ -> false
    isUnwrapJustBranch ixNm e = case stripCodegenWrappers e of
      NeutralExpr (Branch pairs def) | isFailExpr def ->
        case NonEmptyArray.toArray pairs of
          [ Pair c1 a1 ] -> matchIsTag ixNm "Just" c1 && isJustFieldOf ixNm a1
          [ Pair c1 a1, Pair c2 a2 ] ->
            (matchIsTag ixNm "Just" c1 && isJustFieldOf ixNm a1 && matchIsTag ixNm "Nothing" c2 && isFailExpr a2)
              || (matchIsTag ixNm "Nothing" c1 && isFailExpr a1 && matchIsTag ixNm "Just" c2 && isJustFieldOf ixNm a2)
          _ -> false
      _ -> false
    isFromJustHeadOf varNm e = case stripCodegenWrappers e of
      NeutralExpr (App fjFn fjArgs)
        | directCallName currentMod fjFn == Just "Data_Maybe_fromJust"
        , [ _, hdCall ] <- NonEmptyArray.toArray fjArgs ->
            isIndex0Of varNm hdCall
      NeutralExpr (Let ixMbId ixLvl ixVal ixBody)
        | isIndex0Of varNm ixVal
        , isUnwrapJustBranch (identOf ixMbId ixLvl) ixBody -> true
      _ -> false
    lenLocal = NeutralExpr (Typed Int (NeutralExpr (Local (Just (Ident lenVar)) (Level (-942)))))
    rewriteTokLen tokVar = go
      where
      go e@(NeutralExpr syn) = case stripCodegenWrappers e of
        NeutralExpr (App lFn lArgs)
          | directCallName currentMod lFn == Just "Data_String_CodeUnits_length"
          , [ tokArg ] <- NonEmptyArray.toArray lArgs
          , isJustFieldOf tokVar tokArg -> Just lenLocal
        _ -> case syn of
          Typed ty inner -> map (\i' -> NeutralExpr (Typed ty i')) (go inner)
          Syn.TypeApp inner t -> map (\i' -> NeutralExpr (Syn.TypeApp i' t)) (go inner)
          Local mbId lvl -> if identOf mbId lvl == tokVar then Nothing else Just e
          Var _ -> Just e
          CtorDef _ _ _ _ -> Just e
          PrimUndefined -> Just e
          Fail _ -> Just e
          Lit (LitArray xs) -> map (\xs' -> NeutralExpr (Lit (LitArray xs'))) (traverse go xs)
          Lit (LitRecord ps) -> map (\ps' -> NeutralExpr (Lit (LitRecord ps'))) (traverse (\(Prop k v) -> map (Prop k) (go v)) ps)
          Lit _ -> Just e
          Accessor base acc -> map (\b' -> NeutralExpr (Accessor b' acc)) (go base)
          Update base ps -> (\b' ps' -> NeutralExpr (Update b' ps')) <$> go base <*> traverse (\(Prop k v) -> map (Prop k) (go v)) ps
          App fn args -> (\f' as' -> NeutralExpr (App f' as')) <$> go fn <*> traverse go args
          UncurriedApp fn args -> (\f' as' -> NeutralExpr (UncurriedApp f' as')) <$> go fn <*> traverse go args
          UncurriedEffectApp fn args -> (\f' as' -> NeutralExpr (UncurriedEffectApp f' as')) <$> go fn <*> traverse go args
          PrimOp (Op1 op1 a) -> map (\a' -> NeutralExpr (PrimOp (Op1 op1 a'))) (go a)
          PrimOp (Op2 op2 a b) -> (\a' b' -> NeutralExpr (PrimOp (Op2 op2 a' b'))) <$> go a <*> go b
          CtorSaturated q ct tn cn fs -> map (\fs' -> NeutralExpr (CtorSaturated q ct tn cn fs')) (traverse (\(Tuple k v) -> map (Tuple k) (go v)) fs)
          Branch pairs def -> (\ps' d' -> NeutralExpr (Branch ps' d')) <$> traverse (\(Pair c b) -> Pair <$> go c <*> go b) pairs <*> go def
          Let mbId lvl v b ->
            let nm = identOf mbId lvl
            in if nm == tokVar then map (\v' -> NeutralExpr (Let mbId lvl v' b)) (go v)
               else (\v' b' -> NeutralExpr (Let mbId lvl v' b')) <$> go v <*> go b
          _ -> if Set.member tokVar (freeVariables e) then Nothing else Just e
    matchTokBranch hNm hBody = case stripCodegenWrappers hBody of
      NeutralExpr (Branch pairs def) ->
        case NonEmptyArray.toArray pairs of
          [ Pair c1 a1, Pair c2 a2 ]
            | matchIsTag hNm "Just" c1 && matchIsTag hNm "Nothing" c2
            , not (Set.member hNm (freeVariables a2))
            , not (Set.member hNm (freeVariables def)) ->
                rewriteTokLen hNm a1
            | matchIsTag hNm "Nothing" c1 && matchIsTag hNm "Just" c2
            , not (Set.member hNm (freeVariables a1))
            , not (Set.member hNm (freeVariables def)) ->
                rewriteTokLen hNm a2
          _ -> Nothing
      _ -> Nothing
    matchInnerJustArm justArm = case stripCodegenWrappers justArm of
      NeutralExpr (Let hMbId hLvl hVal hBody)
        | isFromJustHeadOf targetName hVal
        , not (Set.member targetName (freeVariables hBody)) ->
            matchTokBranch (identOf hMbId hLvl) hBody
      NeutralExpr (Let ixMbId ixLvl ixVal ixBody)
        | isIndex0Of targetName ixVal
        , not (Set.member targetName (freeVariables ixBody)) ->
            let ixNm = identOf ixMbId ixLvl
            in case stripCodegenWrappers ixBody of
              NeutralExpr (Let hMbId hLvl hVal hBody)
                | isUnwrapJustBranch ixNm hVal
                , not (Set.member ixNm (freeVariables hBody)) ->
                    matchTokBranch (identOf hMbId hLvl) hBody
              _ -> Nothing
      _ -> Nothing
  in case stripCodegenWrappers body of
    NeutralExpr (Branch pairs def) ->
      case NonEmptyArray.toArray pairs of
        [ Pair c1 a1, Pair c2 a2 ]
          | matchIsTag targetName "Just" c1 && matchIsTag targetName "Nothing" c2
          , not (Set.member targetName (freeVariables a2))
          , not (Set.member targetName (freeVariables def)) ->
              map (\j' -> { justArm: j', nothingArm: a2 }) (matchInnerJustArm a1)
          | matchIsTag targetName "Nothing" c1 && matchIsTag targetName "Just" c2
          , not (Set.member targetName (freeVariables a1))
          , not (Set.member targetName (freeVariables def)) ->
              map (\j' -> { justArm: j', nothingArm: a1 }) (matchInnerJustArm a2)
        _ -> Nothing
    _ -> Nothing

convertUnboxedRet :: TypedRecordLayouts -> Map String String -> ValueEnums -> Map String (Array (Tuple String ExprType)) -> String -> UnboxedRetKind -> UnboxedRetKind -> String -> String
convertUnboxedRet typedLayouts renames valueEnums globalClassFields currentMod srcUk dstUk code =
  if unboxedRetRustType valueEnums currentMod srcUk == unboxedRetRustType valueEnums currentMod dstUk then code
  else
    let conv dst src v = boxUnbox renames valueEnums globalClassFields currentMod dst src v
    in case srcUk, dstUk of
      UnboxedTuple s0 s1, UnboxedTuple d0 d1 ->
        "{ let (__uc_0, __uc_1) = " <> code <> "; (" <> conv d0 s0 "__uc_0" <> ", " <> conv d1 s1 "__uc_1" <> ") }"
      UnboxedEither sl sr, UnboxedEither dl dr ->
        "{ match " <> code <> " { std::result::Result::Ok(__uc_r) => std::result::Result::Ok(" <> conv dr sr "__uc_r" <> "), std::result::Result::Err(__uc_l) => std::result::Result::Err(" <> conv dl sl "__uc_l" <> ") } }"
      UnboxedEitherTuple sl s0 s1, UnboxedEitherTuple dl d0 d1 ->
        "{ match " <> code <> " { std::result::Result::Ok((__uc_0, __uc_1)) => std::result::Result::Ok((" <> conv d0 s0 "__uc_0" <> ", " <> conv d1 s1 "__uc_1" <> ")), std::result::Result::Err(__uc_l) => std::result::Result::Err(" <> conv dl sl "__uc_l" <> ") } }"
      UnboxedMaybe s, UnboxedMaybe d ->
        "{ match " <> code <> " { std::option::Option::Some(__uc_v) => std::option::Option::Some(" <> conv d s "__uc_v" <> "), std::option::Option::None => std::option::Option::None } }"
      UnboxedMaybeRef, UnboxedMaybe d ->
        "{ match " <> code <> " { std::option::Option::Some(__uc_v) => std::option::Option::Some(" <> conv d Any "(*__uc_v).clone()" <> "), std::option::Option::None => std::option::Option::None } }"
      UnboxedMaybeAdtRef _, UnboxedMaybe d ->
        "{ match " <> code <> " { std::option::Option::Some(__uc_v) => std::option::Option::Some(" <> conv d Any "purust_core::Value::ClassShared(std::rc::Rc::new((*__uc_v).clone()))" <> "), std::option::Option::None => std::option::Option::None } }"
      UnboxedRecord sfs, UnboxedRecord dfs
        | Array.length sfs == Array.length dfs
        , Array.all (\(Tuple (Tuple sk _) (Tuple dk _)) -> sk == dk) (Array.zip sfs dfs) ->
            let binds = String.joinWith ", " (Array.mapWithIndex (\i _ -> "__uc_" <> show i) sfs)
                pat = if Array.length sfs == 1 then "(" <> binds <> ",)" else "(" <> binds <> ")"
                convs = Array.mapWithIndex (\i (Tuple (Tuple _ st) (Tuple _ dt)) -> conv dt st ("__uc_" <> show i)) (Array.zip sfs dfs)
            in "{ let " <> pat <> " = " <> code <> "; (" <> String.joinWith ", " convs <> (if Array.length convs == 1 then ",)" else ")") <> " }"
      _, _ -> unboxRet renames valueEnums globalClassFields currentMod dstUk (boxUnboxedRet typedLayouts renames valueEnums globalClassFields currentMod srcUk code)

computeUnboxedRetFns
  :: Map String String
  -> ValueEnums
  -> String
  -> Map String ExprType
  -> Map String (Array (Tuple String ExprType))
  -> Map String { paramIdx :: Int, adtRepr :: String, innerAdt :: String, rcBorrow :: Boolean }
  -> Set String
  -> Set String
  -> Array (BackendBindingGroup Ident NeutralExpr)
  -> Map String UnboxedRetKind
computeUnboxedRetFns renames valueEnums modNameStr aritiesMap globalClassFields adtBorrowFns privateWorkers functionIterators groups =
  if modNameStr == "Data_Tuple" || modNameStr == "Data_Either" then Map.empty
  else
    let
      calledFns = Array.foldl (\acc g -> Array.foldl (\s (Tuple _ e) -> Set.union s (collectDirectCalls e)) acc g.bindings) Set.empty groups
      collectDirectCalls e@(NeutralExpr syn) = case syn of
        App fn args ->
          let s0 = case directCallName modNameStr fn of
                Just nm -> Set.singleton nm
                Nothing -> Set.empty
          in Set.union s0 (Array.foldl (\a x -> Set.union a (collectDirectCalls x)) (collectDirectCalls fn) (NonEmptyArray.toArray args))
        UncurriedApp fn args ->
          let s0 = case directCallName modNameStr fn of
                Just nm -> Set.singleton nm
                Nothing -> Set.empty
          in Set.union s0 (Array.foldl (\a x -> Set.union a (collectDirectCalls x)) (collectDirectCalls fn) args)
        _ -> Array.foldl (\a x -> Set.union a (collectDirectCalls x)) Set.empty (exprChildren e)

      isCtorDefExpr e = case stripCodegenWrappers e of
        NeutralExpr (CtorDef _ _ _ _) -> true
        _ -> false

      analyzeGroup g = Array.mapMaybe (\(Tuple (Ident rawName) expr) ->
        let rawIdentName = sanitizeIdent rawName
            identName = modNameStr <> "_" <> rawIdentName
            inferredType = fromMaybe Any (Map.lookup identName aritiesMap)
            argTypes = extractAllArgTypes inferredType
            arity = Array.length argTypes
            retType = extractFinalRetType inferredType
            innerExpr = case expr of
              NeutralExpr (Typed _ i) -> i
              _ -> expr
            isSelfRec = g.recursive && Array.length g.bindings == 1
            extracted = case extractAbsParams arity innerExpr of
              Just res -> Just res
              Nothing | isSelfRec ->
                tryBranchEtaLift modNameStr identName rawIdentName aritiesMap globalClassFields argTypes innerExpr
              Nothing -> Nothing
            paramsArr = case extracted of
              Just (Tuple p _) -> p
              Nothing -> Array.mapWithIndex (\i _ -> "a" <> show i) argTypes
            deduped = dedupArgs paramsArr
            prefixArity = leadingAbsArity expr
            supportedShape = case extracted of
              Just (Tuple _ body) ->
                let bound = Map.fromFoldable (Array.zip deduped argTypes)
                in not (isSelfRec && isJust (tryCurriedEffectWorker modNameStr identName rawIdentName aritiesMap globalClassFields bound deduped argTypes retType body))
              Nothing ->
                if isSelfRec then false
                else if prefixArity > 0 && prefixArity < arity then
                  case extractAbsParams prefixArity expr of
                    Just (Tuple prefixParams body) ->
                      let prefixBound = Map.fromFoldable (Array.filter (\(Tuple nm _) -> nm /= "_") (Array.zip prefixParams (Array.take prefixArity argTypes)))
                          remTypes = Array.drop prefixArity argTypes
                          argNames = Array.mapWithIndex (\i _ -> "__purust_arg_" <> show i) remTypes
                      in isJust (betaApplyTopLetRec modNameStr aritiesMap globalClassFields prefixBound retType argNames remTypes body)
                    Nothing -> false
                else
                  let argNames = Array.mapWithIndex (\i _ -> "__purust_arg_" <> show i) argTypes
                  in isJust (betaApplyTopLetRec modNameStr aritiesMap globalClassFields Map.empty retType argNames argTypes expr)
        in if rawIdentName /= "main"
              && arity >= 1
              && not (isCtorDefExpr expr)
              && not (Set.member identName privateWorkers)
              && not (Set.member identName functionIterators)
              && not (Map.member identName adtBorrowFns)
              && Array.all (_ /= "_") deduped
              && supportedShape
              && (g.recursive || Set.member identName calledFns)
           then
             let mbDirect = classifyExprTypeUnboxed valueEnums modNameStr aritiesMap globalClassFields retType
                 mbRecRet = case mbDirect, extracted, unwrapType retType of
                   Nothing, Just (Tuple _ body), Record (Row ps Nothing)
                     | Array.length ps >= 1 && Array.length ps <= 4 ->
                         let sortedPs = Array.sortWith (\(Tuple k _) -> k) ps
                             keys = map (\(Tuple k _) -> k) sortedPs
                             keySet = Set.fromFoldable keys
                             norm = normalizeUnboxedFieldTy valueEnums modNameStr globalClassFields
                             allTailLitRec e = case stripCodegenWrappers e of
                               NeutralExpr (Lit (LitRecord rps)) ->
                                 if Array.length rps == Array.length keys && Set.fromFoldable (map (\(Prop k _) -> k) rps) == keySet
                                   then { ok: true, sawLit: true }
                                   else { ok: false, sawLit: false }
                               NeutralExpr (Branch bs def) ->
                                 let rs = map (\(Pair _ b) -> allTailLitRec b) (NonEmptyArray.toArray bs)
                                     rd = allTailLitRec def
                                     allR = Array.snoc rs rd
                                 in { ok: Array.all _.ok allR, sawLit: Array.any _.sawLit allR }
                               NeutralExpr (Let _ _ _ b) -> allTailLitRec b
                               NeutralExpr (App f as)
                                 | directCallName modNameStr f == Just identName && NonEmptyArray.length as == arity ->
                                     { ok: true, sawLit: false }
                               NeutralExpr (Fail _) -> { ok: true, sawLit: false }
                               _ -> { ok: false, sawLit: false }
                             res = allTailLitRec body
                         in if Set.size keySet == Array.length keys
                               && recordStructName renames keys /= "Record_a"
                               && res.ok && res.sawLit
                            then Just (UnboxedRecord (map (\(Tuple k t) -> Tuple k (norm t)) sortedPs))
                            else Nothing
                   _, _, _ -> mbDirect
             in map (\uk -> Tuple identName uk) mbRecRet
           else Nothing
      ) g.bindings
    in Map.fromFoldable (Array.concatMap analyzeGroup groups)

detectUnboxedLetKind
  :: ValueEnums
  -> String
  -> ReuseContext
  -> Map String ExprType
  -> Map String (Array (Tuple String ExprType))
  -> Map String ExprType
  -> NeutralExpr
  -> Maybe UnboxedRetKind
detectUnboxedLetKind valueEnums currentMod reuseContext aritiesMap globalClassFields bound expr =
  let
    norm = normalizeUnboxedFieldTy valueEnums currentMod globalClassFields
    mergeTy a b =
      if codegenExprTypeWithValueEnums valueEnums currentMod true a == codegenExprTypeWithValueEnums valueEnums currentMod true b
        then a
        else Any
    stateTraverseKind fn args =
      if not (Map.member "Data_Tuple_Tuple" aritiesMap) then Nothing
      else case stripCodegenWrappers fn, args of
        NeutralExpr (Accessor dictBase (GetProp "traverse")), [ appDict, _, _, stArg ]
          | Just dictName <- directCallName currentMod dictBase
          , isStateIdAppExpr currentMod reuseContext appDict ->
              let stTy = norm (inferTypeExpr currentMod aritiesMap globalClassFields bound stArg)
              in case Map.lookup dictName reuseContext.localTraversables of
                Just trav -> Just (UnboxedTuple (norm trav.xTy) stTy)
                Nothing -> if dictName == "Data_Traversable_traversableArray" then Just (UnboxedTuple Any stTy) else Nothing
        NeutralExpr (App innerFn innerArgs), [ stArg ]
          | NeutralExpr (Accessor dictBase (GetProp "traverse")) <- stripCodegenWrappers innerFn
          , Just dictName <- directCallName currentMod dictBase
          , [ appDict, _, _ ] <- NonEmptyArray.toArray innerArgs
          , isStateIdAppExpr currentMod reuseContext appDict ->
              let stTy = norm (inferTypeExpr currentMod aritiesMap globalClassFields bound stArg)
              in case Map.lookup dictName reuseContext.localTraversables of
                Just trav -> Just (UnboxedTuple (norm trav.xTy) stTy)
                Nothing -> if dictName == "Data_Traversable_traversableArray" then Just (UnboxedTuple Any stTy) else Nothing
        _, _ -> Nothing
    callKind fn args = case directCallName currentMod fn >>= \nm -> map (Tuple nm) (Map.lookup nm reuseContext.unboxedRetFns) of
      Just (Tuple fnNm uk) ->
        case Map.lookup fnNm aritiesMap of
          Just fnTy | Array.length args == Array.length (extractAllArgTypes fnTy) -> Just uk
          _ -> Nothing
      Nothing -> case localVarName fn >>= \nm -> Map.lookup nm reuseContext.unboxedLocalRecs of
        Just uk -> Just uk
        Nothing -> stateTraverseKind fn args
    ctorKind curBound curUnboxed e = case stripCodegenWrappers e of
      NeutralExpr (CtorSaturated (Qualified mbMod _) _ _ (Ident cn) fields) ->
        let m = case mbMod of
              Just (ModuleName mn) -> String.replaceAll (Pattern ".") (Replacement "_") mn
              Nothing -> currentMod
            c = sanitizeIdent cn
            tyOf ex =
              case matchUnboxedVarAccess currentMod curUnboxed ex >>= unboxedAccessFieldTy of
                Just uTy | unwrapType uTy /= Any -> norm uTy
                _ -> norm (inferTypeExpr currentMod aritiesMap globalClassFields curBound ex)
        in if m == "Data_Tuple" && c == "Tuple" && Array.length fields == 2 then
             case fields of
               [ Tuple _ f0, Tuple _ f1 ] -> Just { uk: UnboxedTuple (tyOf f0) (tyOf f1), isLeftOnly: false }
               _ -> Nothing
           else if m == "Data_Either" && c == "Left" && Array.length fields == 1 then
             case fields of
               [ Tuple _ f0 ] -> Just { uk: UnboxedEither (tyOf f0) Any, isLeftOnly: true }
               _ -> Nothing
           else if m == "Data_Either" && c == "Right" && Array.length fields == 1 then
             case Array.index fields 0 of
               Just (Tuple _ rExpr) -> case stripCodegenWrappers rExpr of
                 NeutralExpr (CtorSaturated (Qualified rMbMod _) _ _ (Ident rCn) rFields)
                   | (rMbMod == Just (ModuleName "Data.Tuple") || (isNothing rMbMod && currentMod == "Data_Tuple"))
                   , sanitizeIdent rCn == "Tuple"
                   , [ Tuple _ t0e, Tuple _ t1e ] <- rFields ->
                       Just { uk: UnboxedEitherTuple Any (tyOf t0e) (tyOf t1e), isLeftOnly: false }
                 _ -> Just { uk: UnboxedEither Any (tyOf rExpr), isLeftOnly: false }
               Nothing -> Nothing
           else Nothing
      _ -> Nothing

    mergeK a b = case a.isLeftOnly, b.isLeftOnly, a.uk, b.uk of
      true, true, UnboxedEither l1 _, UnboxedEither l2 _ ->
        Just { uk: UnboxedEither (mergeTy l1 l2) Any, isLeftOnly: true }
      true, false, UnboxedEither l1 _, UnboxedEither l2 r2 ->
        Just { uk: UnboxedEither (mergeTy l1 l2) r2, isLeftOnly: false }
      true, false, UnboxedEither l1 _, UnboxedEitherTuple l2 t0 t1 ->
        Just { uk: UnboxedEitherTuple (mergeTy l1 l2) t0 t1, isLeftOnly: false }
      false, true, UnboxedEither l1 r1, UnboxedEither l2 _ ->
        Just { uk: UnboxedEither (mergeTy l1 l2) r1, isLeftOnly: false }
      false, true, UnboxedEitherTuple l1 t0 t1, UnboxedEither l2 _ ->
        Just { uk: UnboxedEitherTuple (mergeTy l1 l2) t0 t1, isLeftOnly: false }
      false, false, UnboxedTuple a0 a1, UnboxedTuple b0 b1 ->
        Just { uk: UnboxedTuple (mergeTy a0 b0) (mergeTy a1 b1), isLeftOnly: false }
      false, false, UnboxedEither l1 r1, UnboxedEither l2 r2 ->
        Just { uk: UnboxedEither (mergeTy l1 l2) (mergeTy r1 r2), isLeftOnly: false }
      false, false, UnboxedEitherTuple l1 a0 a1, UnboxedEitherTuple l2 b0 b1 ->
        Just { uk: UnboxedEitherTuple (mergeTy l1 l2) (mergeTy a0 b0) (mergeTy a1 b1), isLeftOnly: false }
      _, _, _, _ -> Nothing
    inferTree depth curBound curUnboxed e
      | depth <= 0 = Nothing
      | otherwise = case stripCodegenWrappers e of
          NeutralExpr (App fn args) -> map (\uk -> { uk, isLeftOnly: false }) (callKind fn (NonEmptyArray.toArray args))
          NeutralExpr (UncurriedApp fn args) -> map (\uk -> { uk, isLeftOnly: false }) (callKind fn args)
          NeutralExpr (Local _ _) -> localVarName e >>= \nm -> Map.lookup nm curUnboxed <#> \uk -> { uk, isLeftOnly: false }
          NeutralExpr (CtorSaturated _ _ _ _ _) -> ctorKind curBound curUnboxed e
          NeutralExpr (Branch pairs def) -> do
            let arms = Array.snoc (map (\(Pair _ b) -> b) (NonEmptyArray.toArray pairs)) def
                nonDiv = Array.filter (\a -> not (alwaysDiverges a)) arms
            ks <- traverse (inferTree (depth - 1) curBound curUnboxed) nonDiv
            case Array.uncons ks of
              Nothing -> Nothing
              Just { head: h, tail: t } -> Array.foldl (\acc x -> acc >>= \a -> mergeK a x) (Just h) t
          NeutralExpr (Let mbId lvl v b) ->
            let nm = case mbId of
                  Just (Ident s) -> sanitizeIdent s
                  Nothing -> "lvl_" <> show (unwrap lvl)
                vTy = inferTypeExpr currentMod aritiesMap globalClassFields curBound v
                vUk = case stripCodegenWrappers v of
                  NeutralExpr (App fn args) -> callKind fn (NonEmptyArray.toArray args)
                  NeutralExpr (UncurriedApp fn args) -> callKind fn args
                  _ -> Nothing
                curUnboxed' = case vUk of
                  Just uk -> Map.insert nm uk curUnboxed
                  Nothing -> Map.delete nm curUnboxed
            in inferTree (depth - 1) (Map.insert nm vTy curBound) curUnboxed' b
          _ -> Nothing
  in case matchFusedOptCall currentMod expr of
    Just optCall | Map.member "Data_Maybe_Just" aritiesMap && Map.member "Data_Maybe_Nothing" aritiesMap ->
      case optCall of
        OptFromString _ -> Just (UnboxedMaybe Number)
        OptIntFromString _ _ -> Just (UnboxedMaybe Int)
        OptStrIndexOf _ _ -> Just (UnboxedMaybe Int)
        OptCharToEnum _ -> Just (UnboxedMaybe Char)
        OptCharAt _ _ -> Just (UnboxedMaybe Char)
        OptArrayIndex arrExpr _ -> case localVarName arrExpr of
          Just nm | Map.member nm reuseContext.intArraySliceVars -> Just (UnboxedMaybe Int)
          Just nm | Map.member nm reuseContext.numArraySliceVars -> Just (UnboxedMaybe Number)
          Just nm | Just ai <- Map.lookup nm reuseContext.adtArraySliceVars -> Just (UnboxedMaybeAdtRef ai.innerAdt)
          Just nm | Map.member nm reuseContext.boxedArraySliceVars -> Just UnboxedMaybeRef
          _ -> Just (UnboxedMaybe Any)
        OptForeignObjectLookup _ _ -> Just (UnboxedMaybe Any)
    _ -> case stripCodegenWrappers expr of
      NeutralExpr (App fn args) -> callKind fn (NonEmptyArray.toArray args)
      NeutralExpr (UncurriedApp fn args) -> callKind fn args
      NeutralExpr (Branch _ _) -> inferTree 8 bound reuseContext.unboxedVars expr >>= \r -> if r.isLeftOnly then classifyExprTypeUnboxed valueEnums currentMod aritiesMap globalClassFields (inferTypeExpr currentMod aritiesMap globalClassFields bound expr) else Just r.uk
      NeutralExpr (Let _ _ _ _) -> inferTree 8 bound reuseContext.unboxedVars expr >>= \r -> if r.isLeftOnly then classifyExprTypeUnboxed valueEnums currentMod aritiesMap globalClassFields (inferTypeExpr currentMod aritiesMap globalClassFields bound expr) else Just r.uk
      _ -> Nothing

matchUnboxedVarTagTest :: Map String UnboxedRetKind -> String -> String -> NeutralExpr -> Maybe String
matchUnboxedVarTagTest unboxedVars ctorModule ctorName target =
  case localVarName target >>= \nm -> map (Tuple nm) (Map.lookup nm unboxedVars) of
    Just (Tuple _ (UnboxedTuple _ _))
      | ctorModule == "Data_Tuple" && ctorName == "Tuple" -> Just "true"
    Just (Tuple nm (UnboxedMaybe _)) | ctorModule == "Data_Maybe" ->
      if ctorName == "Just" then Just ("(" <> nm <> ").is_some()")
      else if ctorName == "Nothing" then Just ("(" <> nm <> ").is_none()")
      else Nothing
    Just (Tuple nm UnboxedMaybeRef) | ctorModule == "Data_Maybe" ->
      if ctorName == "Just" then Just ("(" <> nm <> ").is_some()")
      else if ctorName == "Nothing" then Just ("(" <> nm <> ").is_none()")
      else Nothing
    Just (Tuple nm (UnboxedMaybeAdtRef _)) | ctorModule == "Data_Maybe" ->
      if ctorName == "Just" then Just ("(" <> nm <> ").is_some()")
      else if ctorName == "Nothing" then Just ("(" <> nm <> ").is_none()")
      else Nothing
    Just (Tuple nm uk)
      | (case uk of
          UnboxedEither _ _ -> true
          UnboxedEitherTuple _ _ _ -> true
          _ -> false) && ctorModule == "Data_Either" ->
          if ctorName == "Right" then Just ("matches!(" <> nm <> ", std::result::Result::Ok(..))")
          else if ctorName == "Left" then Just ("matches!(" <> nm <> ", std::result::Result::Err(..))")
          else Nothing
    _ -> Nothing

emitUnboxedVarAs
  :: Map String String
  -> ValueEnums
  -> String
  -> Map String (Array (Tuple String ExprType))
  -> Map String UnboxedRetKind
  -> Set String
  -> ExprType
  -> NeutralExpr
  -> Maybe String
emitUnboxedVarAs renames valueEnums currentMod globalClassFields unboxedVars alive expected expr = do
  acc <- matchUnboxedVarAccess currentMod unboxedVars expr
  fTy <- unboxedAccessFieldTy acc
  let isAlive = Set.member acc.varName alive
      isCopy = copyScalarType valueEnums currentMod fTy
      tupExpr = case acc.kind of
        UnboxedRightTupleUnpacked tv _ _ -> tv
        _ -> acc.varName
      canMoveAny = not isAlive && acc.kind /= UnboxedMaybeRef
      anyUnboxMethod = case unwrapType expected of
        Int -> Just "unwrap_int()"
        Number -> Just "unwrap_number()"
        Boolean -> Just "unwrap_bool()"
        Char -> Just "unwrap_char()"
        String -> Just (if canMoveAny then "into_string()" else "unwrap_string()")
        _ -> map (\innerTy -> (if canMoveAny then "into_class_shared" else "unwrap_class_shared") <> "::<" <> innerTy <> ">()") (sharedAdtUnboxInner valueEnums currentMod globalClassFields expected)
      conv = boxUnbox renames valueEnums globalClassFields currentMod expected fTy
  if unwrapType fTy == Any then do
    method <- anyUnboxMethod
    case acc.path of
      "t0" -> Just ("(" <> tupExpr <> ".0)." <> method)
      "t1" -> Just ("(" <> tupExpr <> ".1)." <> method)
      "some" ->
        if acc.kind == UnboxedMaybeRef || canMoveAny then
          Just ("{ match " <> acc.varName <> " { std::option::Option::Some(__uf) => __uf." <> method <> ", _ => unreachable!() } }")
        else
          Just ("{ match " <> acc.varName <> " { std::option::Option::Some(ref __uf) => __uf." <> method <> ", _ => unreachable!() } }")
      "left" ->
        if canMoveAny then
          Just ("{ match " <> acc.varName <> " { std::result::Result::Err(__uf) => __uf." <> method <> ", _ => unreachable!() } }")
        else
          Just ("{ match " <> acc.varName <> " { std::result::Result::Err(ref __uf) => __uf." <> method <> ", _ => unreachable!() } }")
      "right" ->
        if canMoveAny then
          Just ("{ match " <> acc.varName <> " { std::result::Result::Ok(__uf) => __uf." <> method <> ", _ => unreachable!() } }")
        else
          Just ("{ match " <> acc.varName <> " { std::result::Result::Ok(ref __uf) => __uf." <> method <> ", _ => unreachable!() } }")
      "rt0" ->
        if canMoveAny then
          Just ("{ match " <> acc.varName <> " { std::result::Result::Ok((__uf, _)) => __uf." <> method <> ", _ => unreachable!() } }")
        else
          Just ("{ match " <> acc.varName <> " { std::result::Result::Ok((ref __uf, _)) => __uf." <> method <> ", _ => unreachable!() } }")
      "rt1" ->
        if canMoveAny then
          Just ("{ match " <> acc.varName <> " { std::result::Result::Ok((_, __uf)) => __uf." <> method <> ", _ => unreachable!() } }")
        else
          Just ("{ match " <> acc.varName <> " { std::result::Result::Ok((_, ref __uf)) => __uf." <> method <> ", _ => unreachable!() } }")
      _ -> Nothing
  else
    let refExtract = if isCopy then "*__uf" else "__uf.clone()"
        raw = case acc.path of
          "t0" -> if isCopy || not isAlive then tupExpr <> ".0" else tupExpr <> ".0.clone()"
          "t1" -> if isCopy || not isAlive then tupExpr <> ".1" else tupExpr <> ".1.clone()"
          "some" ->
            if not isAlive then "{ match " <> acc.varName <> " { std::option::Option::Some(__uf) => __uf, _ => unreachable!() } }"
            else "{ match " <> acc.varName <> " { std::option::Option::Some(ref __uf) => " <> refExtract <> ", _ => unreachable!() } }"
          "left" ->
            if not isAlive then "{ match " <> acc.varName <> " { std::result::Result::Err(__uf) => __uf, _ => unreachable!() } }"
            else "{ match " <> acc.varName <> " { std::result::Result::Err(ref __uf) => " <> refExtract <> ", _ => unreachable!() } }"
          "right" ->
            if not isAlive then "{ match " <> acc.varName <> " { std::result::Result::Ok(__uf) => __uf, _ => unreachable!() } }"
            else "{ match " <> acc.varName <> " { std::result::Result::Ok(ref __uf) => " <> refExtract <> ", _ => unreachable!() } }"
          "rt0" ->
            if not isAlive then "{ match " <> acc.varName <> " { std::result::Result::Ok((__uf, _)) => __uf, _ => unreachable!() } }"
            else "{ match " <> acc.varName <> " { std::result::Result::Ok((ref __uf, _)) => " <> refExtract <> ", _ => unreachable!() } }"
          "rt1" ->
            if not isAlive then "{ match " <> acc.varName <> " { std::result::Result::Ok((_, __uf)) => __uf, _ => unreachable!() } }"
            else "{ match " <> acc.varName <> " { std::result::Result::Ok((_, ref __uf)) => " <> refExtract <> ", _ => unreachable!() } }"
          _ -> ""
    in if raw == "" then Nothing else Just (conv raw)

matchUnboxedVarBorrowedAdt :: ValueEnums -> String -> Map String UnboxedRetKind -> NeutralExpr -> String -> (String -> String) -> Maybe String
matchUnboxedVarBorrowedAdt valueEnums currentMod unboxedVars target enumName onRef = do
  acc <- matchUnboxedVarAccess currentMod unboxedVars target
  case acc.kind, acc.path of
    UnboxedMaybeAdtRef inner, "some" | inner == enumName ->
      Just ("{ match " <> acc.varName <> " { std::option::Option::Some(__uf) => " <> onRef "__uf" <> ", _ => unreachable!() } }")
    _, _ -> do
      fTy <- unboxedAccessFieldTy acc
      let fRepr = codegenExprTypeWithValueEnums valueEnums currentMod true fTy
          tupExpr = case acc.kind of
            UnboxedRightTupleUnpacked tv _ _ -> tv
            _ -> acc.varName
          borrowRef vExpr =
            if fRepr == "std::rc::Rc<" <> enumName <> ">" then Just (vExpr <> ".as_ref()")
            else if unwrapType fTy == Any then Just (vExpr <> ".unwrap_class::<" <> enumName <> ">()")
            else Nothing
      case acc.path of
        "t0" -> map onRef (borrowRef ("(" <> tupExpr <> ".0)"))
        "t1" -> map onRef (borrowRef ("(" <> tupExpr <> ".1)"))
        "some" ->
          if acc.kind == UnboxedMaybeRef then
            map (\b -> "{ match " <> acc.varName <> " { std::option::Option::Some(__uf) => " <> onRef b <> ", _ => unreachable!() } }") (borrowRef "(__uf)")
          else
            map (\b -> "{ match " <> acc.varName <> " { std::option::Option::Some(ref __uf) => " <> onRef b <> ", _ => unreachable!() } }") (borrowRef "(__uf)")
        "left" -> map (\b -> "{ match " <> acc.varName <> " { std::result::Result::Err(ref __uf) => " <> onRef b <> ", _ => unreachable!() } }") (borrowRef "(__uf)")
        "right" -> map (\b -> "{ match " <> acc.varName <> " { std::result::Result::Ok(ref __uf) => " <> onRef b <> ", _ => unreachable!() } }") (borrowRef "(__uf)")
        "rt0" -> map (\b -> "{ match " <> acc.varName <> " { std::result::Result::Ok((ref __uf, _)) => " <> onRef b <> ", _ => unreachable!() } }") (borrowRef "(__uf)")
        "rt1" -> map (\b -> "{ match " <> acc.varName <> " { std::result::Result::Ok((_, ref __uf)) => " <> onRef b <> ", _ => unreachable!() } }") (borrowRef "(__uf)")
        _ -> Nothing

matchUnboxedVarField :: Map String String -> ValueEnums -> String -> Map String (Array (Tuple String ExprType)) -> Map String UnboxedRetKind -> Set String -> NeutralExpr -> Maybe String
matchUnboxedVarField renames valueEnums currentMod globalClassFields unboxedVars alive expr = do
  acc <- matchUnboxedVarAccess currentMod unboxedVars expr
  let tuplePrefix = if currentMod == "Data_Tuple" then "crate::" else "Purs_Data_Tuple::"
      toAny t v = boxUnbox renames valueEnums globalClassFields currentMod Any t v
      isAlive = Set.member acc.varName alive
  case acc.kind, acc.path of
    UnboxedEitherTuple _ t0 t1, "right" ->
      if not isAlive then
        Just ("{ match " <> acc.varName <> " { std::result::Result::Ok((__u0, __u1)) => purust_core::Value::ClassShared(std::rc::Rc::new(" <> tuplePrefix <> "Tuple::Tuple(" <> toAny t0 "__u0" <> ", " <> toAny t1 "__u1" <> "))), _ => unreachable!() } }")
      else
        let v0 = if copyScalarType valueEnums currentMod t0 then "*__u0" else "__u0.clone()"
            v1 = if copyScalarType valueEnums currentMod t1 then "*__u1" else "__u1.clone()"
        in Just ("{ match " <> acc.varName <> " { std::result::Result::Ok((ref __u0, ref __u1)) => purust_core::Value::ClassShared(std::rc::Rc::new(" <> tuplePrefix <> "Tuple::Tuple(" <> toAny t0 v0 <> ", " <> toAny t1 v1 <> "))), _ => unreachable!() } }")
    UnboxedMaybeRef, "some" ->
      Just ("{ match " <> acc.varName <> " { std::option::Option::Some(__uf) => (*__uf).clone(), _ => unreachable!() } }")
    UnboxedMaybeAdtRef _, "some" ->
      Just ("{ match " <> acc.varName <> " { std::option::Option::Some(__uf) => purust_core::Value::ClassShared(std::rc::Rc::new((*__uf).clone())), _ => unreachable!() } }")
    _, _ -> do
      fTy <- unboxedAccessFieldTy acc
      let isCopy = copyScalarType valueEnums currentMod fTy
          tupExpr = case acc.kind of
            UnboxedRightTupleUnpacked tv _ _ -> tv
            _ -> acc.varName
          refExtract = if isCopy then "*__uf" else "__uf.clone()"
      case acc.path of
        "t0" -> Just (toAny fTy (if isCopy || not isAlive then tupExpr <> ".0" else tupExpr <> ".0.clone()"))
        "t1" -> Just (toAny fTy (if isCopy || not isAlive then tupExpr <> ".1" else tupExpr <> ".1.clone()"))
        "some" ->
          if not isAlive then Just ("{ match " <> acc.varName <> " { std::option::Option::Some(__uf) => " <> toAny fTy "__uf" <> ", _ => unreachable!() } }")
          else Just ("{ match " <> acc.varName <> " { std::option::Option::Some(ref __uf) => " <> toAny fTy refExtract <> ", _ => unreachable!() } }")
        "left" ->
          if not isAlive then Just ("{ match " <> acc.varName <> " { std::result::Result::Err(__uf) => " <> toAny fTy "__uf" <> ", _ => unreachable!() } }")
          else Just ("{ match " <> acc.varName <> " { std::result::Result::Err(ref __uf) => " <> toAny fTy refExtract <> ", _ => unreachable!() } }")
        "right" ->
          if not isAlive then Just ("{ match " <> acc.varName <> " { std::result::Result::Ok(__uf) => " <> toAny fTy "__uf" <> ", _ => unreachable!() } }")
          else Just ("{ match " <> acc.varName <> " { std::result::Result::Ok(ref __uf) => " <> toAny fTy refExtract <> ", _ => unreachable!() } }")
        "rt0" ->
          if not isAlive then Just ("{ match " <> acc.varName <> " { std::result::Result::Ok((__uf, _)) => " <> toAny fTy "__uf" <> ", _ => unreachable!() } }")
          else Just ("{ match " <> acc.varName <> " { std::result::Result::Ok((ref __uf, _)) => " <> toAny fTy refExtract <> ", _ => unreachable!() } }")
        "rt1" ->
          if not isAlive then Just ("{ match " <> acc.varName <> " { std::result::Result::Ok((_, __uf)) => " <> toAny fTy "__uf" <> ", _ => unreachable!() } }")
          else Just ("{ match " <> acc.varName <> " { std::result::Result::Ok((_, ref __uf)) => " <> toAny fTy refExtract <> ", _ => unreachable!() } }")
        _ -> Nothing

computeHoSpecFns
  :: ValueEnums
  -> String
  -> Map String ExprType
  -> Map String (Array (Tuple String ExprType))
  -> Map String (Set Int)
  -> Map String { paramIdx :: Int, adtRepr :: String, innerAdt :: String, rcBorrow :: Boolean }
  -> Map String UnboxedRetKind
  -> Set String
  -> Set String
  -> Array (BackendBindingGroup Ident NeutralExpr)
  -> Map String { hoParams :: Map Int { argTys :: Array ExprType, retTy :: ExprType }, isCountedIter :: Boolean }
computeHoSpecFns _valueEnums modNameStr aritiesMap globalClassFields strBorrowFns adtBorrowFns unboxedRetFns privateWorkers functionIterators groups =
  let
    calledFns = Array.foldl (\acc g -> Array.foldl (\s (Tuple _ e) -> Set.union s (collectDirectCalls e)) acc g.bindings) Set.empty groups
    collectDirectCalls e@(NeutralExpr syn) = case syn of
      App fn args ->
        let s0 = case directCallName modNameStr fn of
              Just nm -> Set.singleton nm
              Nothing -> Set.empty
        in Set.union s0 (Array.foldl (\a x -> Set.union a (collectDirectCalls x)) (collectDirectCalls fn) (NonEmptyArray.toArray args))
      UncurriedApp fn args ->
        let s0 = case directCallName modNameStr fn of
              Just nm -> Set.singleton nm
              Nothing -> Set.empty
        in Set.union s0 (Array.foldl (\a x -> Set.union a (collectDirectCalls x)) (collectDirectCalls fn) args)
      _ -> Array.foldl (\a x -> Set.union a (collectDirectCalls x)) Set.empty (exprChildren e)

    isCtorDefExpr e = case stripCodegenWrappers e of
      NeutralExpr (CtorDef _ _ _ _) -> true
      _ -> false

    containsLetRec e@(NeutralExpr syn) = case syn of
      LetRec _ _ _ -> true
      _ -> Array.any containsLetRec (exprChildren e)

    isHoLeafTy t = case unwrapType t of
      Int -> true
      Number -> true
      Boolean -> true
      Char -> true
      Unit -> true
      String -> true
      Any -> true
      ADT _ _ _ -> not (isClassDictType globalClassFields t)
      _ -> false

    hoSigOf ty = case unwrapType ty of
      Func fArgs fRet
        | Array.length fArgs >= 1 && Array.length fArgs <= 2
        , Array.all isHoLeafTy fArgs && isHoLeafTy fRet ->
            Just { argTys: fArgs, retTy: fRet }
      _ -> Nothing

    analyzeGroup g = Array.mapMaybe (\(Tuple (Ident rawName) expr) ->
      let rawIdentName = sanitizeIdent rawName
          identName = modNameStr <> "_" <> rawIdentName
          inferredType = fromMaybe Any (Map.lookup identName aritiesMap)
          argTypes = extractAllArgTypes inferredType
          arity = Array.length argTypes
          retType = extractFinalRetType inferredType
          innerExpr = case expr of
            NeutralExpr (Typed _ i) -> i
            _ -> expr
          isCounted = Set.member identName functionIterators
          hoParams = Map.fromFoldable (Array.mapMaybe (\(Tuple i ty) -> map (Tuple i) (hoSigOf ty)) (Array.mapWithIndex Tuple argTypes))
          supportedNonRec = case extractAbsParams arity innerExpr of
            Just (Tuple params _) -> Array.all (_ /= "_") (dedupArgs params)
            Nothing ->
              let prefixArity = leadingAbsArity expr
              in if prefixArity > 0 && prefixArity < arity then
                   case extractAbsParams prefixArity expr of
                     Just (Tuple prefixParams body) ->
                       let prefixBound = Map.fromFoldable (Array.filter (\(Tuple nm _) -> nm /= "_") (Array.zip prefixParams (Array.take prefixArity argTypes)))
                           remTypes = Array.drop prefixArity argTypes
                           argNames = Array.mapWithIndex (\i _ -> "__purust_arg_" <> show i) remTypes
                       in isJust (betaApplyTopLetRec modNameStr aritiesMap globalClassFields prefixBound retType argNames remTypes body)
                     Nothing -> false
                 else false
      in if rawIdentName /= "main"
            && arity >= 1
            && not (isCtorDefExpr expr)
            && not (Set.member identName privateWorkers)
            && not (Map.member identName strBorrowFns)
            && not (Map.member identName adtBorrowFns)
            && not (Map.member identName unboxedRetFns)
            && not (Map.isEmpty hoParams)
            && Set.member identName calledFns
         then
           if isCounted && argTypes == [ Int, Func [ Int ] Int, Int ] && retType == Int then
             Just (Tuple identName { hoParams: Map.singleton 1 { argTys: [ Int ], retTy: Int }, isCountedIter: true })
           else if not g.recursive && not (containsLetRec expr) && supportedNonRec && exprSizeWithin 200 expr then
             Just (Tuple identName { hoParams, isCountedIter: false })
           else Nothing
         else Nothing
    ) g.bindings
  in Map.fromFoldable (Array.concatMap analyzeGroup groups)

computeLocalEqWorkers
  :: forall r
   . ValueEnums
  -> String
  -> Map String ExprType
  -> Map String (Array (Tuple String ExprType))
  -> Array { recursive :: Boolean, bindings :: Array (Tuple Ident NeutralExpr) | r }
  -> Map String { workerName :: String, enumName :: String, adtTy :: ExprType, param0 :: String, param1 :: String, body :: NeutralExpr, reflexive :: Boolean }
computeLocalEqWorkers valueEnums modNameStr aritiesMap globalClassFields groups =
  let
    identOf mbId lvl = case mbId of
      Just (Ident n) -> sanitizeIdent n
      Nothing -> "lvl_" <> show (unwrap lvl)
    onlyBorrowedEqParam dictFqn p root = go root
      where
      go e@(NeutralExpr syn) =
        if not (Set.member p (freeVariables e)) then true
        else case syn of
          Typed _ inner -> go inner
          Syn.TypeApp inner _ -> go inner
          PrimOp (Op1 (OpIsTag _) a) | localVarName a == Just p -> true
          Accessor base (GetCtorField _ _ _ _ _ _) | localVarName base == Just p -> true
          App fn args
            | NeutralExpr (Accessor dBase (GetProp "eq")) <- stripCodegenWrappers fn
            , directCallName modNameStr dBase == Just dictFqn
            , [ a0, a1 ] <- NonEmptyArray.toArray args ->
                (localVarName a0 == Just p || go a0) && (localVarName a1 == Just p || go a1)
          Local mbId lvl -> identOf mbId lvl /= p
          Let mbId lvl v b -> go v && (identOf mbId lvl == p || go b)
          EffectBind mbId lvl v b -> go v && (identOf mbId lvl == p || go b)
          Abs ps b -> Array.any (\(Tuple m l) -> identOf m l == p) (NonEmptyArray.toArray ps) || go b
          UncurriedAbs ps b -> Array.any (\(Tuple m l) -> identOf m l == p) ps || go b
          UncurriedEffectAbs ps b -> Array.any (\(Tuple m l) -> identOf m l == p) ps || go b
          LetRec _ bs b ->
            Array.any (\(Tuple (Ident n) _) -> sanitizeIdent n == p) (NonEmptyArray.toArray bs)
              || (Array.all (\(Tuple _ v) -> go v) (NonEmptyArray.toArray bs) && go b)
          _ -> Array.all go (exprChildren e)
    isReflexiveEqBody dictFqn p0 p1 root =
      let
        extractTagTest p e = case stripCodegenWrappers e of
          NeutralExpr (PrimOp (Op1 (OpIsTag (Qualified _ (Ident c))) subj)) | localVarName subj == Just p -> Just (sanitizeIdent c)
          _ -> Nothing
        splitAnds e = case stripCodegenWrappers e of
          NeutralExpr (PrimOp (Op2 OpBooleanAnd l r)) -> splitAnds l <> splitAnds r
          other -> [ other ]
        isSameFieldEq ctor e = case stripCodegenWrappers e of
          NeutralExpr (PrimOp (Op2 op l r)) ->
            let okOp = case op of
                  OpIntOrd OpEq -> true
                  OpCharOrd OpEq -> true
                  OpBooleanOrd OpEq -> true
                  OpStringOrd OpEq -> true
                  _ -> false
            in okOp && case stripCodegenWrappers l, stripCodegenWrappers r of
              NeutralExpr (Accessor b0 (GetCtorField _ _ _ (Ident c0) _ i0)), NeutralExpr (Accessor b1 (GetCtorField _ _ _ (Ident c1) _ i1)) ->
                sanitizeIdent c0 == ctor && sanitizeIdent c1 == ctor && i0 == i1
                  && ((localVarName b0 == Just p0 && localVarName b1 == Just p1) || (localVarName b0 == Just p1 && localVarName b1 == Just p0))
              _, _ -> false
          NeutralExpr (App fn args) -> case stripCodegenWrappers fn, NonEmptyArray.toArray args of
            NeutralExpr (Accessor dBase (GetProp "eq")), [ l, r ] ->
              let okDict = case directCallName modNameStr dBase of
                    Just nm | nm == dictFqn -> true
                    Just "Data_Eq_eqInt" -> true
                    Just "Data_Eq_eqChar" -> true
                    Just "Data_Eq_eqBoolean" -> true
                    Just "Data_Eq_eqString" -> true
                    _ -> case stripCodegenWrappers dBase of
                      NeutralExpr (App df das) -> case directCallName modNameStr df, NonEmptyArray.toArray das of
                        Just "Data_Eq_eqArray", [ d0 ] -> directCallName modNameStr d0 == Just dictFqn
                        Just "Data_Map_Internal_eqMap", [ dk, dv ] ->
                          (directCallName modNameStr dk == Just "Data_Eq_eqString" || directCallName modNameStr dk == Just "Data_Eq_eqInt")
                            && directCallName modNameStr dv == Just dictFqn
                        _, _ -> false
                      _ -> false
              in okDict && case stripCodegenWrappers l, stripCodegenWrappers r of
                NeutralExpr (Accessor b0 (GetCtorField _ _ _ (Ident c0) _ i0)), NeutralExpr (Accessor b1 (GetCtorField _ _ _ (Ident c1) _ i1)) ->
                  sanitizeIdent c0 == ctor && sanitizeIdent c1 == ctor && i0 == i1
                    && ((localVarName b0 == Just p0 && localVarName b1 == Just p1) || (localVarName b0 == Just p1 && localVarName b1 == Just p0))
                _, _ -> false
            _, _ -> false
          _ -> false
        checkArm ctor bodyExpr =
          let cs = splitAnds bodyExpr
          in case Array.uncons cs of
            Just { head: h, tail: t } ->
              extractTagTest p1 h == Just ctor && Array.all (isSameFieldEq ctor) t
            Nothing -> false
        checkFallback defExpr =
          let cs = splitAnds defExpr
          in case Array.uncons cs of
            Just { head: h, tail: t } -> case extractTagTest p0 h of
              Just ctor -> case Array.uncons t of
                Just { head: h2, tail: t2 } -> extractTagTest p1 h2 == Just ctor && Array.all (isSameFieldEq ctor) t2
                Nothing -> false
              Nothing -> false
            Nothing -> false
      in case stripCodegenWrappers root of
        NeutralExpr (Branch brs def) ->
          Array.all (\(Pair c b) -> case extractTagTest p0 c of
            Just ctor -> checkArm ctor b
            Nothing -> false
          ) (NonEmptyArray.toArray brs)
            && (case stripCodegenWrappers def of
                  NeutralExpr (Lit (LitBoolean false)) -> true
                  _ -> checkFallback def)
        _ -> false
    checkBinding (Tuple (Ident rawNm) bExpr) =
      let dictFqn = modNameStr <> "_" <> sanitizeIdent rawNm
          inferredTy = inferTypeExpr modNameStr aritiesMap globalClassFields Map.empty bExpr
          isEqDict = case unwrapType inferredTy of
            ADT _ fqn _ ->
              let dMod = String.replaceAll (Pattern ".") (Replacement "_") (String.joinWith "_" (Array.dropEnd 1 fqn))
                  dNm = sanitizeIdent (fromMaybe "" (Array.last fqn))
              in dMod == "Data_Eq" && dNm == "Eq"
            _ -> false
      in if not isEqDict || modNameStr == "Data_Eq" then Nothing
         else case stripCodegenWrappers bExpr of
           NeutralExpr (Lit (LitRecord [ Prop "eq" eqVal ])) -> do
             let eqValTy = inferTypeExpr modNameStr aritiesMap globalClassFields Map.empty eqVal
                 argTys = extractAllArgTypes eqValTy
             t0 <- Array.index argTys 0
             t1 <- Array.index argTys 1
             guard (t0 == t1)
             let repr0 = codegenExprTypeWithValueEnums valueEnums modNameStr false t0
             guard (String.indexOf (Pattern "std::rc::Rc<") repr0 == Just 0 && String.drop (String.length repr0 - 1) repr0 == ">")
             let enumName = String.drop 12 (String.take (String.length repr0 - 1) repr0)
             Tuple params eqBody <- case extractAbsParams 2 eqVal of
               Just (Tuple [ a, b ] eb) -> Just (Tuple [ sanitizeIdent a, sanitizeIdent b ] eb)
               _ -> case extractUncurriedAbs eqVal of
                 Just (Tuple [ Tuple m0 l0, Tuple m1 l1 ] eb) -> Just (Tuple [ identOf m0 l0, identOf m1 l1 ] eb)
                 _ -> Nothing
             p0 <- Array.index params 0
             p1 <- Array.index params 1
             guard (p0 /= "_" && p1 /= "_" && p0 /= p1)
             guard (onlyBorrowedEqParam dictFqn p0 eqBody && onlyBorrowedEqParam dictFqn p1 eqBody)
             let reflexive = isReflexiveEqBody dictFqn p0 p1 eqBody
             pure (Tuple dictFqn { workerName: dictFqn <> "__eq", enumName, adtTy: t0, param0: p0, param1: p1, body: eqBody, reflexive })
           _ -> Nothing
  in Map.fromFoldable (Array.concatMap (Array.mapMaybe checkBinding <<< _.bindings) groups)

-- | Detect top-level tail-recursive `Cons`-accumulator + `Data.List.reverse`
-- | list producers (`go Nil ...` pushing elements via `Cons elem acc` and
-- | exiting via `Data.List.reverse acc`). Because elements are pushed in exact
-- | left-to-right order before `reverse`, `List.foldl step init (builder args)`
-- | can be deforested by replacing `acc` with the fold accumulator and fusing
-- | `step` directly into the `LetRec` loop (inheriting all `directSingletonLetRec`
-- | passes such as `LinearIntMap`, `StackListParam`, and `i32` vars).
computeRevAccListBuilders
  :: String
  -> Map.Map String ExprType
  -> Map.Map String (Array (Tuple String ExprType))
  -> Array { recursive :: Boolean, bindings :: Array (Tuple Ident NeutralExpr) }
  -> Map.Map String RevAccListBuilder
computeRevAccListBuilders modNameStr aritiesMap globalClassFields groups =
  let
    hasList = Map.member "Data_List_Types_Cons" aritiesMap
      && Map.member "Data_List_Types_Nil" aritiesMap
      && Map.member "Data_List_reverse" aritiesMap
    isListTy ty = case unwrapType ty of
      ADT _ [ "Data", "List", "Types", "List" ] _ -> true
      CoreFn.TypeApp (ADT _ [ "Data", "List", "Types", "List" ] _) _ -> true
      _ -> false
    isListMod mbM = case mbM of
      Just (ModuleName "Data.List.Types") -> true
      Nothing -> modNameStr == "Data_List_Types"
      _ -> false
    isNilExpr e = case stripCodegenWrappers e of
      NeutralExpr (CtorSaturated (Qualified mbM _) _ _ (Ident "Nil") fs) -> Array.null fs && isListMod mbM
      _ -> directCallName modNameStr e == Just "Data_List_Types_Nil"
    matchConsOf accParam e = case stripCodegenWrappers e of
      NeutralExpr (CtorSaturated (Qualified mbM _) _ _ (Ident "Cons") [ Tuple _ el, Tuple _ rest ])
        | isListMod mbM && localVarName rest == Just accParam -> Just el
      NeutralExpr (App cFn cArgs)
        | directCallName modNameStr cFn == Just "Data_List_Types_Cons"
        , [ el, rest ] <- NonEmptyArray.toArray cArgs
        , localVarName rest == Just accParam -> Just el
      _ -> Nothing
    isReverseOf accParam e = case stripCodegenWrappers e of
      NeutralExpr (App rFn rArgs)
        | directCallName modNameStr rFn == Just "Data_List_reverse"
        , [ a ] <- NonEmptyArray.toArray rArgs
        , localVarName a == Just accParam -> true
      NeutralExpr (UncurriedApp rFn [ a ])
        | directCallName modNameStr rFn == Just "Data_List_reverse"
        , localVarName a == Just accParam -> true
      _ -> false
    identOf mbId lvl = case mbId of
      Just (Ident n) -> sanitizeIdent n
      Nothing -> "lvl_" <> show (unwrap lvl)
    checkBody lrName arity accIdx accParam = go
      where
      noAccOrSelf e = not (Set.member accParam (freeVariables e)) && not (Set.member lrName (freeVariables e))
      go e@(NeutralExpr syn) = case syn of
        Typed _ inner -> go inner
        Syn.TypeApp inner _ -> go inner
        Fail _ -> Just false
        Branch bs def -> do
          rs <- traverse (\(Pair c b) -> if noAccOrSelf c then go b else Nothing) (NonEmptyArray.toArray bs)
          rd <- go def
          pure (rd || Array.any identity rs)
        Let mbId lvl v b ->
          let nm = identOf mbId lvl
          in case inlineJoinThunk nm v b of
            Just inlined -> go inlined
            Nothing ->
              if nm == lrName || nm == accParam || not (noAccOrSelf v) then Nothing
              else go b
        App fn args
          | localVarName fn == Just lrName && NonEmptyArray.length args == arity ->
              checkCallArgs (NonEmptyArray.toArray args)
        UncurriedApp fn args
          | localVarName fn == Just lrName && Array.length args == arity ->
              checkCallArgs args
        _ ->
          if isReverseOf accParam e then Just false
          else Nothing
      checkCallArgs argsArr =
        let checkArg (Tuple i a) =
              if i == accIdx then
                if localVarName a == Just accParam then Just false
                else case matchConsOf accParam a of
                  Just el | noAccOrSelf el -> Just true
                  _ -> Nothing
              else if noAccOrSelf a then Just false
              else Nothing
        in map (Array.any identity) (traverse checkArg (Array.mapWithIndex Tuple argsArr))
    extractOne g =
      if g.recursive || not hasList then []
      else Array.mapMaybe (\(Tuple (Ident rawName) expr) ->
        let fnName = modNameStr <> "_" <> sanitizeIdent rawName
        in case Map.lookup fnName aritiesMap of
          Just fnTy | isListTy (extractFinalRetType fnTy) ->
            let argTys = extractAllArgTypes fnTy
                nArgs = Array.length argTys
                retTy = extractFinalRetType fnTy
            in if nArgs == 0 then Nothing
               else
                 let outerMb = case extractAbsParams nArgs expr of
                       Just (Tuple pNames body) ->
                         let ded = dedupArgs pNames
                         in Just { outerParams: Array.zip ded argTys, body }
                       Nothing ->
                         let pArity = leadingAbsArity expr
                             remTys = Array.drop pArity argTys
                             remNames = Array.mapWithIndex (\i _ -> "__ra_eta_" <> show i) remTys
                         in if pArity == 0 then
                              map (\b -> { outerParams: Array.zip remNames argTys, body: b })
                                (betaApplyTopLetRec modNameStr aritiesMap globalClassFields Map.empty retTy remNames remTys expr)
                            else case extractAbsParams pArity expr of
                              Just (Tuple pNames subBody) ->
                                let dedP = dedupArgs pNames
                                    pBound = Map.fromFoldable (Array.zip dedP (Array.take pArity argTys))
                                in map (\b -> { outerParams: Array.zip (dedP <> remNames) argTys, body: b })
                                     (betaApplyTopLetRec modNameStr aritiesMap globalClassFields pBound retTy remNames remTys subBody)
                              Nothing -> Nothing
                 in case outerMb of
                   Nothing -> Nothing
                   Just { outerParams, body } ->
                     let outerSet = Set.fromFoldable (map (\(Tuple p _) -> sanitizeIdent p) outerParams)
                     in if not (Set.isEmpty (Set.difference (freeVariables body) outerSet)) then Nothing
                        else case stripCodegenWrappers body of
                          NeutralExpr (LetRec _ lrBinds lrEntry) -> case NonEmptyArray.toArray lrBinds of
                            [ Tuple (Ident lrRaw) lrVal ] ->
                              let lrSan = sanitizeIdent lrRaw
                                  outerBound = Map.fromFoldable (map (\(Tuple p t) -> Tuple (sanitizeIdent p) t) outerParams)
                                  lrValTy = inferTypeExpr modNameStr aritiesMap globalClassFields outerBound lrVal
                              in case extractLetRecAbs lrValTy lrVal of
                                Just lrInfo ->
                                  let lrArity = Array.length lrInfo.params
                                      lrParams = Array.zip (map sanitizeIdent lrInfo.params) lrInfo.argTypes
                                      entryMb = case stripCodegenWrappers lrEntry of
                                        NeutralExpr (App eFn eArgs)
                                          | localVarName eFn == Just lrSan && NonEmptyArray.length eArgs == lrArity ->
                                              Just (NonEmptyArray.toArray eArgs)
                                        NeutralExpr (UncurriedApp eFn eArgs)
                                          | localVarName eFn == Just lrSan && Array.length eArgs == lrArity ->
                                              Just eArgs
                                        _ -> Nothing
                                  in case entryMb of
                                    Nothing -> Nothing
                                    Just entryArgs ->
                                      if Array.any (\a -> Set.member lrSan (freeVariables a)) entryArgs then Nothing
                                      else Array.findMap (\(Tuple accIdx (Tuple accParam accTy)) ->
                                        case Array.index entryArgs accIdx of
                                          Just initArg
                                            | accParam /= "_"
                                            , isListTy accTy
                                            , isNilExpr initArg
                                            , not (Set.member accParam outerSet)
                                            , not (Set.member accParam (boundNames lrInfo.body))
                                            , not (Set.member lrSan (boundNames lrInfo.body))
                                            , checkBody lrSan lrArity accIdx accParam lrInfo.body == Just true ->
                                                Just (Tuple fnName
                                                  { outerParams: map (\(Tuple p t) -> Tuple (sanitizeIdent p) t) outerParams
                                                  , lrName: lrSan
                                                  , lrParams
                                                  , lrIsUncurried: lrInfo.isUncurried
                                                  , accIdx
                                                  , accParam
                                                  , lrBody: lrInfo.body
                                                  , entryArgs
                                                  })
                                          _ -> Nothing
                                      ) (Array.mapWithIndex Tuple lrParams)
                                Nothing -> Nothing
                            _ -> Nothing
                          _ -> Nothing
          _ -> Nothing
      ) g.bindings
  in Map.fromFoldable (Array.concatMap extractOne groups)
