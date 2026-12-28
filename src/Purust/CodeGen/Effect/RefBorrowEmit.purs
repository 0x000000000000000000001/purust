-- | Zero-clone closed-record field borrow helpers and unboxed scalar STRef/Ref read/write emission.
module Purust.CodeGen.Effect.RefBorrowEmit
  ( scalarRefSuffix
  , refElemType
  , stArrayPeekTypedSuffix
  , stArrayElemType
  , emitSTArrayPeekCall
  , emitBorrowedFieldCall
  , emitScalarRefReadExpr
  , emitDiscardedScalarRefWriteExpr
  , emitBorrowLastDirectCall
  , borrowDirectEffArg
  ) where

import Prelude
import Data.Array as Array
import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe, isNothing)
import Data.Set (Set)
import Data.Set as Set
import Data.String as String
import Data.String.Pattern (Pattern(..))
import Data.Tuple (Tuple(..))
import PureScript.Backend.Optimizer.CoreFn (ExprType(..))
import PureScript.Backend.Optimizer.CoreFn as CoreFn
import PureScript.Backend.Optimizer.Semantics (NeutralExpr(..))
import PureScript.Backend.Optimizer.Syntax (BackendAccessor(..), BackendSyntax(..))
import Purust.Analysis.RecordLayouts (lookupRecordFieldKind, lookupRecordRefFieldKind)
import Purust.CodeGen.Ir.Core (inferTypeExpr)
import Purust.CodeGen.ReuseContextOps (borrowValueLocalExpr, isDirectValueLocal)
import Purust.CodeGen.TypeRepr (boxUnbox, closedRecordStruct, codegenExprTypeWithValueEnums, freeVariables, localVarName, recordFieldIdent, stripCodegenWrappers, unwrapType)
import Purust.CodeGen.Types (EmitExprFn, ReuseContext, UnboxedRetKind(..))
import Purust.DataLayout (ValueEnums)

scalarRefSuffix :: ExprType -> Maybe { suffix :: String, rustTy :: String }
scalarRefSuffix ty = case unwrapType ty of
  Int -> Just { suffix: "int", rustTy: "i64" }
  Number -> Just { suffix: "number", rustTy: "f64" }
  Boolean -> Just { suffix: "bool", rustTy: "bool" }
  Char -> Just { suffix: "char", rustTy: "char" }
  _ -> Nothing

extractRefPayload :: ExprType -> Maybe ExprType
extractRefPayload = go []
  where
  go acc = case _ of
    ForAll _ t -> go acc t
    ConstrainedType _ t -> go acc t
    CoreFn.TypeApp fn argList -> go (argList <> acc) fn
    ADT nm fqn args
      | nm == "STRef" || nm == "Ref"
        || nm == "Control.Monad.ST.Internal.STRef"
        || nm == "Control.Monad.ST.Ref.STRef"
        || nm == "Effect.Ref.Ref"
        || fqn == [ "Control", "Monad", "ST", "Internal", "STRef" ]
        || fqn == [ "Control", "Monad", "ST", "Ref", "STRef" ]
        || fqn == [ "Effect", "Ref", "Ref" ] ->
        case Array.last (args <> acc) of
          Just et ->
            let u = unwrapType et
            in if u == Int || u == Number || u == Boolean || u == Char then Just u else Nothing
          Nothing -> Nothing
    _ -> Nothing

-- | Recover the concrete scalar element type of an `STRef h a` or `Ref a`
-- | expression from its `Typed` wrapper, local binding, or closed-record field.
refElemType
  :: String
  -> Map String ExprType
  -> Map String (Array (Tuple String ExprType))
  -> Map String ExprType
  -> NeutralExpr
  -> Maybe ExprType
refElemType currentMod aritiesMap globalClassFields curBound = go
  where
  go e@(NeutralExpr syn) = case syn of
    Typed ty inner -> case extractRefPayload ty of
      Just et -> Just et
      Nothing -> go inner
    _ -> case stripCodegenWrappers e of
      NeutralExpr (Accessor recBase (GetProp k)) ->
        case unwrapType (inferTypeExpr currentMod aritiesMap globalClassFields curBound recBase) of
          Record (Row fields _) ->
            Array.find (\(Tuple fn _) -> fn == k) fields >>= \(Tuple _ ft) -> extractRefPayload ft
          _ -> Nothing
      _ -> case localVarName e >>= flip Map.lookup curBound of
        Just ty -> extractRefPayload ty
        Nothing -> Nothing

-- | Map a known STArray scalar/String element type to its typed peek helper suffix.
stArrayPeekTypedSuffix :: ExprType -> Maybe { suffix :: String, elemTy :: ExprType }
stArrayPeekTypedSuffix ty = case unwrapType ty of
  Int -> Just { suffix: "int", elemTy: Int }
  Number -> Just { suffix: "number", elemTy: Number }
  Boolean -> Just { suffix: "bool", elemTy: Boolean }
  String -> Just { suffix: "str", elemTy: String }
  _ -> Nothing

extractSTArrayPayload :: ExprType -> Maybe ExprType
extractSTArrayPayload = go []
  where
  go acc = case _ of
    ForAll _ t -> go acc t
    ConstrainedType _ t -> go acc t
    CoreFn.TypeApp fn argList -> go (argList <> acc) fn
    ADT nm fqn args
      | nm == "STArray"
        || nm == "Data.Array.ST.Internal.STArray"
        || nm == "Data.Array.ST.STArray"
        || fqn == [ "Data", "Array", "ST", "Internal", "STArray" ]
        || fqn == [ "Data", "Array", "ST", "STArray" ] ->
        case Array.last (args <> acc) of
          Just et ->
            let u = unwrapType et
            in if u == Int || u == Number || u == Boolean || u == String then Just u else Nothing
          Nothing -> Nothing
    _ -> Nothing

-- | Recover the concrete element type of an `STArray h a` expression from its
-- | `Typed` wrapper, local binding, or closed-record field.
stArrayElemType
  :: String
  -> Map String ExprType
  -> Map String (Array (Tuple String ExprType))
  -> Map String ExprType
  -> NeutralExpr
  -> Maybe ExprType
stArrayElemType currentMod aritiesMap globalClassFields curBound = go
  where
  go e@(NeutralExpr syn) = case syn of
    Typed ty inner -> case extractSTArrayPayload ty of
      Just et -> Just et
      Nothing -> go inner
    _ -> case stripCodegenWrappers e of
      NeutralExpr (Accessor recBase (GetProp k)) ->
        case unwrapType (inferTypeExpr currentMod aritiesMap globalClassFields curBound recBase) of
          Record (Row fields _) ->
            Array.find (\(Tuple fn _) -> fn == k) fields >>= \(Tuple _ ft) -> extractSTArrayPayload ft
          _ -> Nothing
      _ -> case localVarName e >>= flip Map.lookup curBound of
        Just ty -> extractSTArrayPayload ty
        Nothing -> Nothing

-- | Emit a non-lock-hoisted `STArray.peek` call, borrowing direct locals or
-- | closed-record fields without cloning and dispatching to typed peek helpers
-- | (`Data_Array_ST_peek_{int,number,bool,str}_now`) when element type is known.
emitSTArrayPeekCall
  :: Map String String
  -> ValueEnums
  -> String
  -> ReuseContext
  -> Map String ExprType
  -> Map String (Array (Tuple String ExprType))
  -> Map String ExprType
  -> Maybe String
  -> String
  -> String
  -> NeutralExpr
  -> (Unit -> String)
  -> String
emitSTArrayPeekCall renames valueEnums currentMod reuseContext aritiesMap globalClassFields bound mbSuffix arrPrefix idxCode arrExpr mkFallbackArrRef =
  let fnName = case mbSuffix of
        Just sfx -> arrPrefix <> "Data_Array_ST_peek_" <> sfx <> "_now"
        Nothing -> arrPrefix <> "Data_Array_ST_peek_now"
      directLocal = case localVarName arrExpr of
        Just nm | isDirectValueLocal reuseContext nm
          && codegenExprTypeWithValueEnums valueEnums currentMod false (inferTypeExpr currentMod aritiesMap globalClassFields bound arrExpr) == "crate::UnknownType" ->
            Just (fnName <> "(" <> idxCode <> ", " <> borrowValueLocalExpr reuseContext nm <> ")")
        _ -> Nothing
  in case directLocal of
    Just code -> code
    Nothing -> case emitBorrowedFieldCall renames valueEnums currentMod reuseContext aritiesMap globalClassFields bound arrExpr (\rArg -> fnName <> "(__pk_i, " <> rArg <> ")") of
      Just blk -> "{ let __pk_i: i64 = " <> idxCode <> "; " <> blk <> " }"
      Nothing -> fnName <> "(" <> idxCode <> ", " <> mkFallbackArrRef unit <> ")"

-- | Emit a Rust expression calling `mkCall` with a borrowed `&crate::UnknownType`
-- | for a direct Value local or a closed-record field without cloning.
emitBorrowedFieldCall
  :: Map String String
  -> ValueEnums
  -> String
  -> ReuseContext
  -> Map String ExprType
  -> Map String (Array (Tuple String ExprType))
  -> Map String ExprType
  -> NeutralExpr
  -> (String -> String)
  -> Maybe String
emitBorrowedFieldCall renames valueEnums currentMod reuseContext aritiesMap globalClassFields bound targetExpr mkCall =
  let rustTy e = codegenExprTypeWithValueEnums valueEnums currentMod false (inferTypeExpr currentMod aritiesMap globalClassFields bound e)
  in case localVarName targetExpr of
    Just nm | isDirectValueLocal reuseContext nm && rustTy targetExpr == "crate::UnknownType" ->
      Just (mkCall (borrowValueLocalExpr reuseContext nm))
    _ -> case stripCodegenWrappers targetExpr of
      NeutralExpr (Accessor recBase (GetProp k))
        | Just bNm <- localVarName recBase
        , Just (UnboxedRecord fs) <- Map.lookup bNm reuseContext.unboxedVars
        , Just fIdx <- Array.findIndex (\(Tuple fk _) -> fk == k) fs
        , Just (Tuple _ Any) <- Array.index fs fIdx ->
            Just (mkCall ("&(" <> bNm <> "." <> show fIdx <> ")"))
      NeutralExpr (Accessor recBase (GetProp k))
        | Just bNm <- localVarName recBase
        , Just dr <- Map.lookup bNm reuseContext.directRecPtrVars
        , Set.member k dr.fieldSet
        , isNothing (lookupRecordFieldKind reuseContext.typedRecordLayouts dr.structName k)
        , isNothing (lookupRecordRefFieldKind reuseContext.typedRecordLayouts dr.structName k) ->
            Just (mkCall (dr.ptrVar <> "." <> recordFieldIdent renames k <> ".as_ref().unwrap()"))
      NeutralExpr (Accessor recBase (GetProp k))
        | Just bNm <- localVarName recBase
        , isDirectValueLocal reuseContext bNm
        , recTy <- inferTypeExpr currentMod aritiesMap globalClassFields bound recBase
        , codegenExprTypeWithValueEnums valueEnums currentMod false recTy == "crate::UnknownType"
        , Just rec <- closedRecordStruct reuseContext.typedRecordLayouts renames reuseContext.knownRecordShapes recTy
        , Set.member k rec.fieldSet
        , isNothing (lookupRecordFieldKind reuseContext.typedRecordLayouts rec.structName k)
        , isNothing (lookupRecordRefFieldKind reuseContext.typedRecordLayouts rec.structName k) ->
            let refE = borrowValueLocalExpr reuseContext bNm
            in Just ("{ let __rb = " <> refE <> "; if let std::option::Option::Some(__rr) = purust_core::" <> rec.structName <> "::borrow_from_value(__rb) { " <> mkCall ("__rr." <> recordFieldIdent renames k <> ".as_ref().unwrap()") <> " } else { let __rf = __rb.__purust_dyn_borrow_slow(" <> show k <> "); " <> mkCall "&*__rf" <> " } }")
      _ -> Nothing

-- | Emit an `STRef.read` or `Effect.Ref.read` call, unboxed when
-- | `reuseContext.targetUnboxedEffScalar` requests a scalar and zero-clone
-- | when reading from a direct local, hoisted cell, or closed-record field.
emitScalarRefReadExpr
  :: EmitExprFn
  -> Map String String
  -> ValueEnums
  -> String
  -> Set String
  -> ReuseContext
  -> ReuseContext
  -> Map String ExprType
  -> Map String (Array (Tuple String ExprType))
  -> Map String ExprType
  -> Set String
  -> Boolean
  -> NeutralExpr
  -> String
emitScalarRefReadExpr emitExpr renames valueEnums currentMod allZeroArity reuseContext boxCtx aritiesMap globalClassFields bound alive isST refE =
  let prefix = if isST then (if currentMod == "Control_Monad_ST_Internal" then "crate::" else "Purs_Control_Monad_ST_Internal::")
               else (if currentMod == "Effect_Ref" then "crate::" else "Purs_Effect_Ref::")
      fnRoot = if isST then "Control_Monad_ST_Internal" else "Effect_Ref"
      hoistedCell = localVarName refE >>= \nm -> Map.lookup nm reuseContext.hoistedRefs >>= \h -> if h.isST == isST then Just h.cellVar else Nothing
      mbScalar = reuseContext.targetUnboxedEffScalar >>= scalarRefSuffix
      ownedRef = boxUnbox renames valueEnums globalClassFields currentMod Any
        (inferTypeExpr currentMod aritiesMap globalClassFields bound refE)
        (emitExpr renames valueEnums currentMod allZeroArity boxCtx Nothing aritiesMap globalClassFields bound alive false refE)
  in case hoistedCell, mbScalar of
    Just cellVar, Just sc -> prefix <> fnRoot <> "_read_" <> sc.suffix <> "_cell_now(&" <> cellVar <> ")"
    Just cellVar, Nothing -> prefix <> fnRoot <> "_read_cell_now(&" <> cellVar <> ")"
    Nothing, Just sc ->
      let readFn rArg = prefix <> fnRoot <> "_read_" <> sc.suffix <> "_ref_now(" <> rArg <> ")"
      in fromMaybe (readFn ("&(" <> ownedRef <> ")"))
           (emitBorrowedFieldCall renames valueEnums currentMod reuseContext aritiesMap globalClassFields bound refE readFn)
    Nothing, Nothing ->
      let readFn rArg = prefix <> fnRoot <> "_read_ref_now(" <> rArg <> ")"
      in fromMaybe (prefix <> fnRoot <> "_read_now(" <> ownedRef <> ")")
           (emitBorrowedFieldCall renames valueEnums currentMod reuseContext aritiesMap globalClassFields bound refE readFn)

-- | Emit a discarded `()` statement for writing a scalar (`Int`/`Number`/
-- | `Boolean`/`Char`) to a non-scalarized `STRef` or `Effect.Ref`, updating
-- | the cell in place without cloning the ref or boxing/dropping a `Value`.
emitDiscardedScalarRefWriteExpr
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
  -> Boolean
  -> NeutralExpr
  -> NeutralExpr
  -> Maybe String
emitDiscardedScalarRefWriteExpr emitExpr renames valueEnums currentMod allZeroArity reuseContext aritiesMap globalClassFields bound alive isST valE refE =
  let valTy = inferTypeExpr currentMod aritiesMap globalClassFields bound valE
      mbTargetTy = case scalarRefSuffix valTy of
        Just sc -> Just (Tuple (unwrapType valTy) sc)
        Nothing -> refElemType currentMod aritiesMap globalClassFields bound refE >>= \et -> map (Tuple et) (scalarRefSuffix et)
      boxCtx = reuseContext { targetUnboxedRet = Nothing, targetUnboxedEffScalar = Nothing }
  in case mbTargetTy of
    Nothing -> Nothing
    Just (Tuple targetTy sc) ->
      let prefix = if isST then (if currentMod == "Control_Monad_ST_Internal" then "crate::" else "Purs_Control_Monad_ST_Internal::")
                   else (if currentMod == "Effect_Ref" then "crate::" else "Purs_Effect_Ref::")
          fnRoot = if isST then "Control_Monad_ST_Internal" else "Effect_Ref"
          valRaw = emitExpr renames valueEnums currentMod allZeroArity boxCtx Nothing aritiesMap globalClassFields bound (Set.union alive (freeVariables refE)) false valE
          valCode = boxUnbox renames valueEnums globalClassFields currentMod targetTy valTy valRaw
          hoistedCell = localVarName refE >>= \nm -> Map.lookup nm reuseContext.hoistedRefs >>= \h -> if h.isST == isST then Just h.cellVar else Nothing
      in case hoistedCell of
        Just cellVar ->
          Just ("{ let __rw_v: " <> sc.rustTy <> " = " <> valCode <> "; " <> prefix <> fnRoot <> "_write_" <> sc.suffix <> "_cell_unit(__rw_v, &" <> cellVar <> "); }")
        Nothing ->
          let writeFn rArg = prefix <> fnRoot <> "_write_" <> sc.suffix <> "_ref_unit(__rw_v, " <> rArg <> ");"
          in case emitBorrowedFieldCall renames valueEnums currentMod reuseContext aritiesMap globalClassFields bound refE writeFn of
            Just blk -> Just ("{ let __rw_v: " <> sc.rustTy <> " = " <> valCode <> "; " <> blk <> " }")
            Nothing ->
              let refRaw = emitExpr renames valueEnums currentMod allZeroArity boxCtx Nothing aritiesMap globalClassFields bound alive false refE
                  refCode = boxUnbox renames valueEnums globalClassFields currentMod Any (inferTypeExpr currentMod aritiesMap globalClassFields bound refE) refRaw
              in Just ("{ let __rw_v: " <> sc.rustTy <> " = " <> valCode <> "; " <> prefix <> fnRoot <> "_write_" <> sc.suffix <> "_ref_unit(__rw_v, &(" <> refCode <> ")); }")

-- | Emit a direct-now effect call whose final argument is borrowed (`&Value`),
-- | borrowing direct locals or closed-record fields without cloning while
-- | preserving left-to-right argument evaluation order.
emitBorrowLastDirectCall
  :: EmitExprFn
  -> Map String String
  -> ValueEnums
  -> String
  -> Set String
  -> ReuseContext
  -> ReuseContext
  -> Map String ExprType
  -> Map String (Array (Tuple String ExprType))
  -> Map String ExprType
  -> Set String
  -> { target :: String, paramTypes :: Maybe (Array ExprType), borrowLast :: Boolean, hoistedCell :: Maybe String }
  -> Array NeutralExpr
  -> String
emitBorrowLastDirectCall emitExpr renames valueEnums currentMod allZeroArity reuseContext boxCtx aritiesMap globalClassFields bound alive rawNowFn argsArr =
  let nowFn = case String.stripSuffix (Pattern "Data_Array_ST_push_ref_now") rawNowFn.target, argsArr of
        Just pfx, [ valArg, _ ] | unwrapType (inferTypeExpr currentMod aritiesMap globalClassFields bound valArg) == Int ->
          rawNowFn { target = pfx <> "Data_Array_ST_push_int_ref_now", paramTypes = Just [ Int, Any ] }
        _, _ -> rawNowFn
      argsFree = map freeVariables argsArr
      lastIdx = Array.length argsArr - 1
      emitValArg i arg =
        let subsequent = Array.drop (i + 1) argsFree
            aliveForArg = Set.union alive (Array.foldl Set.union Set.empty subsequent)
            argCode = emitExpr renames valueEnums currentMod allZeroArity boxCtx Nothing aritiesMap globalClassFields bound aliveForArg false arg
            argTy = inferTypeExpr currentMod aritiesMap globalClassFields bound arg
            expectedArgTy = case nowFn.paramTypes of
              Just tys -> fromMaybe Any (Array.index tys i)
              Nothing -> Any
        in boxUnbox renames valueEnums globalClassFields currentMod expectedArgTy argTy argCode
      fallbackCall =
        let argCodes = Array.mapWithIndex (\i arg ->
              if nowFn.borrowLast && i == lastIdx then
                case nowFn.hoistedCell of
                  Just cellVar -> "&" <> cellVar
                  Nothing -> case localVarName arg of
                    Just arrVar | isDirectValueLocal reuseContext arrVar && codegenExprTypeWithValueEnums valueEnums currentMod false (inferTypeExpr currentMod aritiesMap globalClassFields bound arg) == "crate::UnknownType" ->
                      borrowValueLocalExpr reuseContext arrVar
                    _ -> "&(" <> emitValArg i arg <> ")"
              else emitValArg i arg
            ) argsArr
        in nowFn.target <> "(" <> String.joinWith ", " argCodes <> ")"
  in if not nowFn.borrowLast || isNothing (Array.index argsArr lastIdx) then fallbackCall
     else case nowFn.hoistedCell, Array.index argsArr lastIdx of
       Nothing, Just lastArg | isNothing (localVarName lastArg) ->
         let initArgs = Array.dropEnd 1 argsArr
             initBinds = Array.mapWithIndex (\i arg -> "let __ba_" <> show i <> " = " <> emitValArg i arg <> "; ") initArgs
             initRefs = Array.mapWithIndex (\i _ -> "__ba_" <> show i) initArgs
             mkCall rArg = nowFn.target <> "(" <> String.joinWith ", " (Array.snoc initRefs rArg) <> ")"
         in case emitBorrowedFieldCall renames valueEnums currentMod reuseContext aritiesMap globalClassFields bound lastArg mkCall of
           Just blk -> if Array.null initBinds then blk else "{ " <> String.joinWith "" initBinds <> blk <> " }"
           Nothing -> fallbackCall
       _, _ -> fallbackCall

-- | Format an argument passed to a `&crate::UnknownType` slot of a direct-effect
-- | `_rb` companion without cloning direct `Value` locals.
borrowDirectEffArg :: ValueEnums -> String -> ReuseContext -> Map String ExprType -> NeutralExpr -> (Unit -> String) -> String
borrowDirectEffArg valueEnums currentMod boxCtx bound arg emitOwned =
  case localVarName arg of
    Just nm | Set.member nm boxCtx.borrowedRefValVars -> nm
    Just nm
      | isDirectValueLocal boxCtx nm
      , codegenExprTypeWithValueEnums valueEnums currentMod false (fromMaybe Any (Map.lookup nm bound)) == "crate::UnknownType" ->
        "&" <> nm
    _ -> "&(" <> emitOwned unit <> ")"
