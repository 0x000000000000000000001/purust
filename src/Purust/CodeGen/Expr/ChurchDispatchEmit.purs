-- | Zero-allocation tag defunctionalization for rank-2 parametric Church/Boehm-Berarducci record eliminators.
module Purust.CodeGen.Expr.ChurchDispatchEmit
  ( tryEmitParametricChurchDispatch
  ) where

import Prelude
import Control.Alternative (guard)
import Data.Array as Array
import Data.Array.NonEmpty as NonEmptyArray
import Data.Foldable (any)
import Data.Map as Map
import Data.Maybe (Maybe(..), isNothing)
import Data.Newtype (unwrap)
import Data.Set as Set
import Data.String as String
import Data.Traversable (traverse)
import Data.Tuple (Tuple(..), snd)
import PureScript.Backend.Optimizer.CoreFn (ExprType(..), Ident(..), Literal(..), Prop(..))
import PureScript.Backend.Optimizer.CoreFn as CoreFn
import PureScript.Backend.Optimizer.Semantics (NeutralExpr(..))
import PureScript.Backend.Optimizer.Syntax (BackendSyntax(..))
import PureScript.Backend.Optimizer.Syntax as Syn
import Purust.Analysis.RecordLayouts (lookupRecordFieldKind)
import Purust.CodeGen.Ir.Analysis (argLoopContext)
import Purust.CodeGen.Ir.Core (inferTypeExpr, shadowReuseVars)
import Purust.CodeGen.TypeRepr (boxUnbox, closedRecordStruct, directCallName, freeVariables, localVarName, recordFieldIdent, sanitizeIdent, stripCodegenWrappers)
import Purust.CodeGen.Types (EmitExprFn, LoopContext, ReuseContext)
import Purust.DataLayout (ValueEnums)

tryEmitParametricChurchDispatch
  :: EmitExprFn
  -> Boolean
  -> Map.Map String String
  -> ValueEnums
  -> String
  -> Set.Set String
  -> ReuseContext
  -> Maybe LoopContext
  -> Map.Map String ExprType
  -> Map.Map String (Array (Tuple String ExprType))
  -> Map.Map String ExprType
  -> Set.Set String
  -> ExprType
  -> NeutralExpr
  -> Array NeutralExpr
  -> Maybe String
tryEmitParametricChurchDispatch emitExpr isUncurried renames valueEnums modNameStr allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound alive appTy fn argsArray = do
  guard (not isUncurried)
  arg0 <- case argsArray of
    [ a ] -> Just a
    _ -> Nothing
  props <- case stripCodegenWrappers arg0 of
    NeutralExpr (Lit (LitRecord ps)) | Array.length ps >= 2 && Array.length ps <= 4096 -> Just ps
    _ -> Nothing
  rank2Ty <- findRank2FnType modNameStr aritiesMap bound fn
  fieldTys <- extractRank2RecordElimFields rank2Ty
  let fieldTyMap = Map.fromFoldable fieldTys
      propKeys = Set.fromFoldable (map (\(Prop k _) -> k) props)
  guard (propKeys == Map.keys fieldTyMap)
  rec <- closedRecordStruct reuseContext.typedRecordLayouts renames reuseContext.knownRecordShapes (Record (Row fieldTys Nothing))
  guard (Array.all (\(Prop k _) -> Set.member k rec.fieldSet && isNothing (lookupRecordFieldKind reuseContext.typedRecordLayouts rec.structName k)) props)
  handlers <- traverse (\(Prop k v) -> do
    argTy <- Map.lookup k fieldTyMap
    Tuple pNm body <- extractSingleArgAbs v
    let fvs = Set.delete pNm (freeVariables body)
    pure { key: k, pNm, argTy, body, fvs }
  ) props
  let capturingCount = Array.length (Array.filter (\h -> not (Set.isEmpty h.fvs)) handlers)
  guard (capturingCount >= 1)
  let allHandlerFvs = Array.foldl (\acc h -> Set.union acc h.fvs) Set.empty handlers
  guard (not (Set.member "__cd_payload" allHandlerFvs))
  guard (Array.all (\h -> h.pNm /= "__cd_payload") handlers)
  let
    argBaseCtx = reuseContext
      { targetUnboxedRet = Nothing
      , targetCowStr = false
      , targetUnboxedEffScalar = Nothing
      , deadCellCandidates = Map.empty
      , targetArrayPush = Nothing
      , altFailJoin = Nothing
      }
    fnAlive = Set.union alive allHandlerFvs
    fnRaw = emitExpr renames valueEnums modNameStr allZeroArity argBaseCtx (argLoopContext mbLoop) aritiesMap globalClassFields bound fnAlive false fn
    fnTy = inferTypeExpr modNameStr aritiesMap globalClassFields bound fn
    fnCode = boxUnbox renames valueEnums globalClassFields modNameStr (Func [ Any ] Any) fnTy fnRaw
    recFieldInits = Array.mapWithIndex (\i h ->
      recordFieldIdent renames h.key
        <> ": Some(purust_core::Value::Func1(purust_core::Func1::Static(|mut _p: crate::UnknownType| -> crate::UnknownType { purust_core::church_dispatch::push("
        <> show i <> "_i64, _p) } as fn(crate::UnknownType) -> crate::UnknownType)))"
    ) handlers
    onceCellRec =
      "{ std::thread_local! { static __PURUST_CD_REC: std::cell::OnceCell<purust_core::Value> = const { std::cell::OnceCell::new() }; } "
      <> "__PURUST_CD_REC.with(|__slot| __slot.get_or_init(|| { purust_core::" <> rec.structName <> "::into_value(crate::" <> rec.structName <> " { "
      <> String.joinWith ", " recFieldInits <> ", ..Default::default() }) }).clone()) }"
    arms = Array.mapWithIndex (\i h ->
      let armBound = if h.pNm == "_" then bound else Map.insert h.pNm h.argTy bound
          armReuse = if h.pNm == "_" then reuseContext else shadowReuseVars [ h.pNm ] reuseContext
          bindParam =
            if h.pNm == "_" then "drop(__cd_payload);\n            "
            else "let mut " <> h.pNm <> " = " <> boxUnbox renames valueEnums globalClassFields modNameStr h.argTy Any "__cd_payload" <> ";\n            "
          bodyRaw = emitExpr renames valueEnums modNameStr allZeroArity armReuse mbLoop aritiesMap globalClassFields armBound alive false h.body
          bodyTy = inferTypeExpr modNameStr aritiesMap globalClassFields armBound h.body
          bodyBoxed = boxUnbox renames valueEnums globalClassFields modNameStr appTy bodyTy bodyRaw
      in "        " <> show i <> "_i64 => {\n            " <> bindParam <> bodyBoxed <> "\n        }"
    ) handlers
  pure $
    "{\n" <>
    "    let __cd_guard = purust_core::church_dispatch::Guard::enter();\n" <>
    "    let __cd_tok = (" <> fnCode <> ").invoke(" <> onceCellRec <> ");\n" <>
    "    let (__cd_tag, mut __cd_payload) = purust_core::church_dispatch::take(__cd_guard, __cd_tok);\n" <>
    "    match __cd_tag {\n" <>
    String.joinWith "\n" arms <> "\n" <>
    "        _ => unreachable!(),\n" <>
    "    }\n" <>
    "}"

extractSingleArgAbs :: NeutralExpr -> Maybe (Tuple String NeutralExpr)
extractSingleArgAbs e = case stripCodegenWrappers e of
  NeutralExpr (Abs ps body) | [ Tuple mbId lvl ] <- NonEmptyArray.toArray ps ->
    Just (Tuple (identOf mbId lvl) body)
  NeutralExpr (UncurriedAbs [ Tuple mbId lvl ] body) ->
    Just (Tuple (identOf mbId lvl) body)
  _ -> Nothing
  where
  identOf mbId lvl = case mbId of
    Just (Ident n) -> sanitizeIdent n
    Nothing -> "lvl_" <> show (unwrap lvl)

findRank2FnType :: String -> Map.Map String ExprType -> Map.Map String ExprType -> NeutralExpr -> Maybe ExprType
findRank2FnType modNameStr aritiesMap bound fn =
  case findInExpr fn of
    Just t -> Just t
    Nothing -> case localVarName fn >>= flip Map.lookup bound of
      Just t | isRank2RecordElimType t -> Just t
      _ -> case directCallName modNameStr fn >>= flip Map.lookup aritiesMap of
        Just t | isRank2RecordElimType t -> Just t
        _ -> Nothing
  where
  findInExpr (NeutralExpr syn) = case syn of
    Typed ty inner -> if isRank2RecordElimType ty then Just ty else findInExpr inner
    Syn.TypeApp inner _ -> findInExpr inner
    _ -> Nothing

extractRank2RecordElimFields :: ExprType -> Maybe (Array (Tuple String ExprType))
extractRank2RecordElimFields = case _ of
  ForAll vars (Func [ Record (Row fields Nothing) ] (TypeVar resVar))
    | Array.elem resVar vars
    , Array.length fields >= 2 ->
        traverse (\(Tuple k fTy) -> case fTy of
          Func [ argTy ] (TypeVar rv)
            | rv == resVar && not (typeMentionsVar resVar argTy) ->
                Just (Tuple k argTy)
          _ -> Nothing) fields
  _ -> Nothing

isRank2RecordElimType :: ExprType -> Boolean
isRank2RecordElimType ty = case extractRank2RecordElimFields ty of
  Just _ -> true
  Nothing -> false

typeMentionsVar :: String -> ExprType -> Boolean
typeMentionsVar v = case _ of
  TypeVar nm -> nm == v
  ForAll vs inner -> if Array.elem v vs then false else typeMentionsVar v inner
  ConstrainedType cs inner ->
    any (\(Tuple _ as) -> any (typeMentionsVar v) as) cs || typeMentionsVar v inner
  Func args res -> any (typeMentionsVar v) args || typeMentionsVar v res
  Array inner -> typeMentionsVar v inner
  Record (Row fs tail) ->
    any (typeMentionsVar v <<< snd) fs || maybeFalse (typeMentionsVar v) tail
  Row fs tail ->
    any (typeMentionsVar v <<< snd) fs || maybeFalse (typeMentionsVar v) tail
  ADT _ _ args -> any (typeMentionsVar v) args
  CoreFn.TypeApp c args -> typeMentionsVar v c || any (typeMentionsVar v) args
  _ -> false
  where
  maybeFalse f = case _ of
    Nothing -> false
    Just x -> f x
