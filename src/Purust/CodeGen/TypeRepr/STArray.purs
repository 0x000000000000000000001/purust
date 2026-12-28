-- | Unboxed STArray element representations, worker return kinds, and scalar record setter helpers.
module Purust.CodeGen.TypeRepr.STArray
  ( stArrElemType
  , stArrElemRustType
  , stArrLogicalRustType
  , stArrStoreVal
  , stArrLoadVal
  , stArrBufVariant
  , stArrBufSliceMethod
  , stArrBufEnsureMutMethod
  , stArrBoxElem
  , stArrIsCopy
  , stArrIsTlsScratch
  , stArrElemKindFromType
  , stArrGetOpt
  , stArrGetOptTyped
  , isUnboxedRecordScalarTy
  , emitRecordFieldMut
  , emitRecordFieldMutWithRef
  , boxScalarForRecordSetter
  , stWorkerRetRustType
  , boxSTWorkerRet
  , stWorkerApplyTargetRet
  , stArrParamRustType
  ) where

import Prelude
import Data.Array as Array
import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe)
import Data.Set as Set
import Data.String as String
import Data.String.Pattern (Pattern(..), Replacement(..))
import Data.Tuple (Tuple)
import PureScript.Backend.Optimizer.CoreFn (ExprType(..))
import Purust.Analysis.RecordLayouts (RecordFieldKind, RecordRefFieldKind(..), TypedRecordLayouts, fieldKindMatchesType, fieldKindStoreExpr, fieldKindStoreFromValue, refFieldStoreFromValue)
import Purust.CodeGen.TypeRepr.Boxing (boxUnboxPure)
import Purust.CodeGen.TypeRepr.Render (codegenExprTypeWithValueEnumsPure, isFloat32Type, unwrapType)
import Purust.CodeGen.TypeRepr.UnboxedRet (boxUnboxedRet, sharedAdtUnboxInner, unboxedRetRustType)
import Purust.CodeGen.Types (ReuseContext, STArrElemKind(..), STWorkerRetKind(..), UnboxedRetKind(..))
import Purust.DataLayout (ValueEnums)

stArrElemType :: STArrElemKind -> ExprType
stArrElemType = case _ of
  STArrInt -> Int
  STArrByte -> Int
  STArrByteGuard -> Int
  STArrNumber -> Number
  STArrBool -> Boolean
  STArrAdt cn fqn _ -> ADT cn fqn []
  STArrBoxed -> Any

stArrElemRustType :: STArrElemKind -> String
stArrElemRustType = case _ of
  STArrInt -> "i32"
  STArrByte -> "u8"
  STArrByteGuard -> "i64"
  STArrNumber -> "f64"
  STArrBool -> "bool"
  STArrAdt _ _ inner -> "std::rc::Rc<" <> inner <> ">"
  STArrBoxed -> "crate::UnknownType"

stArrLogicalRustType :: STArrElemKind -> String
stArrLogicalRustType = case _ of
  STArrInt -> "i64"
  STArrByte -> "i64"
  STArrByteGuard -> "i64"
  STArrNumber -> "f64"
  STArrBool -> "bool"
  STArrAdt _ _ inner -> "std::rc::Rc<" <> inner <> ">"
  STArrBoxed -> "crate::UnknownType"

stArrStoreVal :: STArrElemKind -> String -> String
stArrStoreVal kind v = case kind of
  STArrInt -> "((" <> v <> ") as i32)"
  STArrByte -> "((" <> v <> ") as u8)"
  _ -> v

stArrLoadVal :: STArrElemKind -> String -> String
stArrLoadVal kind v = case kind of
  STArrInt -> "((" <> v <> ") as i64)"
  STArrByte -> "((" <> v <> ") as i64)"
  _ -> v

stArrBufVariant :: STArrElemKind -> String
stArrBufVariant = case _ of
  STArrInt -> "Int32s"
  STArrByte -> "Bytes"
  STArrByteGuard -> "Bytes"
  STArrNumber -> "Numbers"
  STArrBool -> "Bools"
  STArrAdt _ _ _ -> "Boxed"
  STArrBoxed -> "Boxed"

stArrBufSliceMethod :: STArrElemKind -> String
stArrBufSliceMethod = case _ of
  STArrInt -> "as_slice_int32s"
  STArrByte -> "as_slice_bytes"
  STArrByteGuard -> "as_slice_bytes"
  STArrNumber -> "as_slice_numbers"
  STArrBool -> "as_slice_bools"
  STArrAdt _ _ _ -> "as_slice_boxed"
  STArrBoxed -> "as_slice_boxed"

stArrBufEnsureMutMethod :: STArrElemKind -> String
stArrBufEnsureMutMethod = case _ of
  STArrInt -> "ensure_mut_int32s"
  STArrByte -> "try_mut_bytes"
  STArrByteGuard -> "try_mut_bytes"
  STArrNumber -> "ensure_mut_numbers"
  STArrBool -> "ensure_mut_bools"
  STArrAdt _ _ _ -> "ensure_mut_boxed"
  STArrBoxed -> "ensure_mut_boxed"

stArrBoxElem :: STArrElemKind -> String -> String
stArrBoxElem kind v = case kind of
  STArrInt -> "crate::mk_int(" <> v <> ")"
  STArrByte -> "crate::mk_int(" <> v <> ")"
  STArrByteGuard -> "crate::mk_int(" <> v <> ")"
  STArrNumber -> "crate::mk_number(" <> v <> ")"
  STArrBool -> "crate::mk_bool(" <> v <> ")"
  STArrAdt _ _ _ -> "purust_core::Value::box_shared(" <> v <> ")"
  STArrBoxed -> v

stArrIsCopy :: STArrElemKind -> Boolean
stArrIsCopy = case _ of
  STArrInt -> true
  STArrByte -> true
  STArrByteGuard -> true
  STArrNumber -> true
  STArrBool -> true
  _ -> false

stArrIsTlsScratch :: STArrElemKind -> Boolean
stArrIsTlsScratch = case _ of
  STArrInt -> true
  STArrByte -> true
  STArrNumber -> true
  STArrBool -> true
  _ -> false

stArrElemKindFromType :: ValueEnums -> String -> Map String (Array (Tuple String ExprType)) -> ExprType -> Maybe STArrElemKind
stArrElemKindFromType valueEnums currentMod globalClassFields ty = case unwrapType ty of
  Int -> Just STArrInt
  Number -> Just STArrNumber
  Boolean -> Just STArrBool
  Any -> Nothing
  TypeVar _ -> Nothing
  t@(ADT className fqn _) -> case sharedAdtUnboxInner valueEnums currentMod globalClassFields t of
    Just inner | not (String.contains (Pattern "::Map") inner || inner == "crate::Map") ->
      let modName = String.replaceAll (Pattern ".") (Replacement "_") (String.joinWith "_" (Array.dropEnd 1 fqn))
          rawName = fromMaybe className (Array.last fqn)
      in Just (STArrAdt rawName [ modName, rawName ] inner)
    _ -> Just STArrBoxed
  _ -> Just STArrBoxed

stArrGetOpt :: { vecVar :: String, elemKind :: STArrElemKind, readOnly :: Boolean } -> String -> String
stArrGetOpt info idxCode = case info.elemKind of
  STArrByteGuard -> info.vecVar <> ".peek(" <> idxCode <> ")"
  _ ->
    let getMethod = case info.elemKind of
          STArrInt -> ".copied().map(|__x| __x as i64)"
          STArrByte -> ".copied().map(|__x| __x as i64)"
          STArrBoxed -> ".cloned()"
          STArrAdt _ _ _ -> ".cloned()"
          _ -> ".copied()"
    in "usize::try_from(" <> idxCode <> ").ok().and_then(|__i| " <> info.vecVar <> ".get(__i)" <> getMethod <> ")"

stArrGetOptTyped :: Maybe String -> { vecVar :: String, elemKind :: STArrElemKind, readOnly :: Boolean } -> String -> String
stArrGetOptTyped mbRecStruct info idxCode = case info.elemKind, mbRecStruct of
  STArrBoxed, Just structName ->
    "usize::try_from(" <> idxCode <> ").ok().and_then(|__i| " <> info.vecVar <> ".get(__i).map(|__v| purust_core::" <> structName <> "::clone_if_value(__v).unwrap_or_else(|| __v.clone())))"
  _, _ -> stArrGetOpt info idxCode

isUnboxedRecordScalarTy :: ExprType -> Boolean
isUnboxedRecordScalarTy t = case unwrapType t of
  Int -> true
  Number -> true
  Boolean -> true
  Char -> true
  _ -> isFloat32Type t

emitRecordFieldMut :: Maybe RecordFieldKind -> String -> String -> ExprType -> String -> String
emitRecordFieldMut mbFk = emitRecordFieldMutWithRef mbFk Nothing

emitRecordFieldMutWithRef :: Maybe RecordFieldKind -> Maybe RecordRefFieldKind -> String -> String -> ExprType -> String -> String
emitRecordFieldMutWithRef mbFk mbRk rmVar fIdent valTy valExpr = case mbFk of
  Just fk ->
    if fieldKindMatchesType fk valTy then
      rmVar <> "." <> fIdent <> " = " <> fieldKindStoreExpr fk valExpr <> ";"
    else
      rmVar <> "." <> fIdent <> " = " <> fieldKindStoreFromValue fk valExpr <> ";"
  Nothing -> case mbRk of
    Just FieldString ->
      if unwrapType valTy == String then rmVar <> "." <> fIdent <> " = " <> valExpr <> ";"
      else rmVar <> "." <> fIdent <> " = (" <> valExpr <> ").into_purs_string();"
    Just rk ->
      rmVar <> "." <> fIdent <> " = " <> refFieldStoreFromValue rk valExpr <> ";"
    Nothing -> case unwrapType valTy of
      Int -> "if let std::option::Option::Some(purust_core::Value::Int(ref mut __sf)) = " <> rmVar <> "." <> fIdent <> " { *__sf = " <> valExpr <> "; } else { " <> rmVar <> "." <> fIdent <> " = std::option::Option::Some(crate::mk_int(" <> valExpr <> ")); }"
      Number -> "if let std::option::Option::Some(purust_core::Value::Number(ref mut __sf)) = " <> rmVar <> "." <> fIdent <> " { *__sf = " <> valExpr <> "; } else { " <> rmVar <> "." <> fIdent <> " = std::option::Option::Some(crate::mk_number(" <> valExpr <> ")); }"
      Boolean -> "if let std::option::Option::Some(purust_core::Value::Bool(ref mut __sf)) = " <> rmVar <> "." <> fIdent <> " { *__sf = " <> valExpr <> "; } else { " <> rmVar <> "." <> fIdent <> " = std::option::Option::Some(crate::mk_bool(" <> valExpr <> ")); }"
      Char -> "if let std::option::Option::Some(purust_core::Value::Char(ref mut __sf)) = " <> rmVar <> "." <> fIdent <> " { *__sf = " <> valExpr <> "; } else { " <> rmVar <> "." <> fIdent <> " = std::option::Option::Some(crate::mk_char(" <> valExpr <> ")); }"
      _ | isFloat32Type valTy -> "if let std::option::Option::Some(purust_core::Value::Float32(ref mut __sf)) = " <> rmVar <> "." <> fIdent <> " { *__sf = " <> valExpr <> "; } else { " <> rmVar <> "." <> fIdent <> " = std::option::Option::Some(crate::mk_float32(" <> valExpr <> ")); }"
      _ -> rmVar <> "." <> fIdent <> " = std::option::Option::Some(" <> valExpr <> ");"

boxScalarForRecordSetter :: ExprType -> String -> String
boxScalarForRecordSetter valTy valExpr = case unwrapType valTy of
  Int -> "crate::mk_int(" <> valExpr <> ")"
  Number -> "crate::mk_number(" <> valExpr <> ")"
  Boolean -> "crate::mk_bool(" <> valExpr <> ")"
  Char -> "crate::mk_char(" <> valExpr <> ")"
  _ | isFloat32Type valTy -> "crate::mk_float32(" <> valExpr <> ")"
  _ -> valExpr

stWorkerRetRustType :: ValueEnums -> String -> STWorkerRetKind -> String
stWorkerRetRustType valueEnums currentMod = case _ of
  STRetBoxed -> "crate::UnknownType"
  STRetScalar ty -> codegenExprTypeWithValueEnumsPure (Set.toMap valueEnums) currentMod true ty
  STRetRecord fs -> unboxedRetRustType valueEnums currentMod (UnboxedRecord fs)

boxSTWorkerRet :: TypedRecordLayouts -> Map.Map String String -> ValueEnums -> Map.Map String (Array (Tuple String ExprType)) -> String -> STWorkerRetKind -> String -> String
boxSTWorkerRet typedLayouts renames valueEnums globalClassFields currentMod rk code = case rk of
  STRetBoxed -> code
  STRetScalar ty -> boxUnboxPure renames valueEnums globalClassFields currentMod Any ty code
  STRetRecord fs -> boxUnboxedRet typedLayouts renames valueEnums globalClassFields currentMod (UnboxedRecord fs) code

stWorkerApplyTargetRet :: STWorkerRetKind -> ReuseContext -> ReuseContext
stWorkerApplyTargetRet rk ctx = case rk of
  STRetBoxed -> ctx
  STRetScalar sTy -> ctx { targetUnboxedEffScalar = Just sTy, targetUnboxedRet = Nothing }
  STRetRecord fs -> ctx { targetUnboxedRet = Just (UnboxedRecord fs), targetUnboxedEffScalar = Nothing }

stArrParamRustType :: String -> STArrElemKind -> Boolean -> String
stArrParamRustType lt kind readOnly =
  let elemTy = stArrElemRustType kind
  in if readOnly then "&" <> lt <> " [" <> elemTy <> "]"
     else "&" <> lt <> " mut std::vec::Vec<" <> elemTy <> ">"
