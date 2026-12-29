-- | PureScript-to-Rust type representation, host-accelerated naming/boxing FFI, and IR helper facade.
module Purust.CodeGen.TypeRepr
  ( recordStructName
  , recordStructNameImpl
  , codegenPrelude
  , codegenPreludeWithRenames
  , codegenPreludeWithRenamesAndLayouts
  , codegenPreludeWithRenamesLayoutsAndUsage
  , codegenPreludeWithRenamesTypedLayoutsAndUsage
  , codegenExprType
  , codegenExprTypeWithValueEnums
  , codegenExprTypeWithValueEnumsImpl
  , boxUnbox
  , boxUnboxImpl
  , boxUnboxReference
  , fieldBase
  , fieldBaseImpl
  , recordFieldIdent
  , recordFieldIdentImpl
  , localIdentOf
  , sanitizeIdent
  , sanitizeIdentImpl
  , module NamesReExport
  , module RenderReExport
  , module BoxingReExport
  , module UnboxedRetReExport
  , module STArrayReExport
  , module ExprUtilsReExport
  , module AlphaSubstReExport
  , module InlineJoinReExport
  , module InlinePartialAppReExport
  , module InlineCtorBranchReExport
  , module MatchersReExport
  , module StrBorrowReExport
  ) where

import Prelude
import Data.Array as Array
import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (Maybe(..))
import Data.Newtype (unwrap)
import Data.Set as Set
import Data.Tuple (Tuple)
import PureScript.Backend.Optimizer.CoreFn (ExprType, Ident(..))
import PureScript.Backend.Optimizer.Syntax (Level)
import Purust.Analysis.RecordLayouts (RecordFieldKind, TypedRecordLayouts, emptyTypedRecordLayouts, fromCopyLayouts)
import Purust.CodeGen.Prelude as RuntimePrelude
import Purust.CodeGen.TypeRepr.AlphaSubst (alphaRenameInternalBinders, betaReduceImmediateApps, betaReduceWithCaptureAvoid, inlineableDupJoinBody, inlineableSmallEffLambda, inlineableSmallPureLambda, isTrivialPureArg, substLocalVars) as AlphaSubstReExport
import Purust.CodeGen.TypeRepr.Boxing (balancedInside, boxUnboxPure, isClosedStaticFunc, stripBoxedScalarWrapper, stripIntoStringSuffix, stripLeadingComment, stripLeadingComments) as BoxingReExport
import Purust.CodeGen.TypeRepr.Boxing (boxUnboxPure)
import Purust.CodeGen.TypeRepr.ExprUtils (boundNames, directCallName, exprBindsName, exprChildren, exprMentionsVar, extractAbsParams, extractCheapAbsParams, extractDirectAbsParams, extractFoldStep2, extractFusedUnconsBranch, extractIsSymbolLabel, extractShowRecordFields, freeVariables, isCheapHoistableLetVal, isEffectNode, leadingAbsArity, localVarName, onlyReadsOtherRecordFields, stageNeutralFuncType, stripCodegenWrappers) as ExprUtilsReExport
import Purust.CodeGen.TypeRepr.InlineCtorBranch (inlineCtorBranchLet) as InlineCtorBranchReExport
import Purust.CodeGen.TypeRepr.InlineJoin (inlineBranchAppLet, inlineJoinCalls, inlineJoinThunk, inlineLeadingJoins, inlineSingleLambdaCall) as InlineJoinReExport
import Purust.CodeGen.TypeRepr.InlinePartialApp (inlinePartialAppLet, rewritePartialCalls) as InlinePartialAppReExport
import Purust.CodeGen.TypeRepr.Matchers (arrayIntrinsicCall, arrayIntrinsicCallWithArities, classifyEqElemDict, classifyEqElemFn, classifyOrderingTag, classifySortCompareFn, classifySortOrdDict, extractSortByKeyFn, isMapValuesFoldrExpr) as MatchersReExport
import Purust.CodeGen.TypeRepr.Names (fieldBasePure, fieldBaseReference, fieldRenames, rawFieldKeywords, recordFieldIdentReference, recordStructNameReference, sanitizeIdentPure, shapeLabels, unrawableFieldKeywords) as NamesReExport
import Purust.CodeGen.TypeRepr.Names (fieldBaseReference, fieldRenames, recordFieldIdentReference, recordStructNameReference, sanitizeIdentPure, shapeLabels)
import Purust.CodeGen.TypeRepr.Render (closedRecordStruct, codegenExprTypeWithValueEnumsPure, extractAllArgTypes, extractFinalRetType, getArity, getTyPrefix, uncurriedFnArity, uncurriedFnSignature, unwrapType) as RenderReExport
import Purust.CodeGen.TypeRepr.Render (codegenExprTypeWithValueEnumsPure)
import Purust.CodeGen.TypeRepr.STArray (boxSTWorkerRet, boxScalarForRecordSetter, emitRecordFieldMut, emitRecordFieldMutWithRef, isUnboxedRecordScalarTy, stArrBoxElem, stArrBufEnsureMutMethod, stArrBufSliceMethod, stArrBufVariant, stArrElemKindFromType, stArrElemRustType, stArrElemType, stArrGetOpt, stArrGetOptTyped, stArrIsCopy, stArrIsTlsScratch, stArrLoadVal, stArrLogicalRustType, stArrParamRustType, stArrStoreVal, stWorkerApplyTargetRet, stWorkerRetRustType) as STArrayReExport
import Purust.CodeGen.TypeRepr.StrBorrow (selfStrArgsOutliveLoop, strVarIsBorrowSafe) as StrBorrowReExport
import Purust.CodeGen.TypeRepr.UnboxedRet (boxUnboxedRet, classifyExprTypeUnboxed, normalizeUnboxedFieldTy, sharedAdtUnboxInner, unboxedRetRustType, unboxedVarRustIdent) as UnboxedRetReExport
import Purust.DataLayout (ValueEnums)
import Purust.Threading (CoreUsageFilter)

-- The generic carrier owns Record_a; keep a closed { a :: ... } disjoint.
-- Ordinary closed records always use Record_, so ClosedRecord_a cannot clash.
recordStructName :: Map.Map String String -> Array String -> String
recordStructName = recordStructNameImpl recordStructNameReference

foreign import recordStructNameImpl
  :: (Map.Map String String -> Array String -> String)
  -> Map.Map String String
  -> Array String
  -> String

codegenPrelude :: Set.Set String -> String
codegenPrelude fields = codegenPreludeWithRenames (fieldRenames (shapeLabels fields)) (Array.fromFoldable fields)

-- The CLI shares one compilation-wide map so the prelude, every module and the
-- class dictionaries agree on each label spelling. Shapes are ordered so the
-- native carrier enumerates its fields in the order the source wrote them;
-- `chooseRecordShapes` in Purust.Analysis.ModuleMetadata keeps one ordered representative per label set.
codegenPreludeWithRenames :: Map.Map String String -> Array String -> String
codegenPreludeWithRenames renames = codegenPreludeWithRenamesTypedLayoutsAndUsage Nothing renames emptyTypedRecordLayouts

codegenPreludeWithRenamesAndLayouts :: Map.Map String String -> Map.Map String (Map.Map String RecordFieldKind) -> Array String -> String
codegenPreludeWithRenamesAndLayouts = codegenPreludeWithRenamesLayoutsAndUsage Nothing

codegenPreludeWithRenamesLayoutsAndUsage :: Maybe CoreUsageFilter -> Map.Map String String -> Map.Map String (Map.Map String RecordFieldKind) -> Array String -> String
codegenPreludeWithRenamesLayoutsAndUsage mbUsage renames layouts =
  codegenPreludeWithRenamesTypedLayoutsAndUsage mbUsage renames (fromCopyLayouts layouts)

codegenPreludeWithRenamesTypedLayoutsAndUsage :: Maybe CoreUsageFilter -> Map.Map String String -> TypedRecordLayouts -> Array String -> String
codegenPreludeWithRenamesTypedLayoutsAndUsage mbUsage renames layouts = RuntimePrelude.codegenPreludeWithTypedLayoutsAndUsage mbUsage
  { struct: recordStructName renames
  , field: recordFieldIdent renames
  , method: fieldBase renames
  }
  layouts

codegenExprType :: String -> Boolean -> ExprType -> String
codegenExprType = codegenExprTypeWithValueEnums Set.empty

codegenExprTypeWithValueEnums :: ValueEnums -> String -> Boolean -> ExprType -> String
codegenExprTypeWithValueEnums enums =
  codegenExprTypeWithValueEnumsImpl codegenExprTypeWithValueEnumsPure (Set.toMap enums)

-- Keep the PureScript renderer as the JavaScript reference. The native fast
-- path borrows the layout map and the type tree; unsupported shapes delegate
-- here with the original arguments. Exposing the concrete Map at the FFI
-- boundary keeps the erased Set newtype from boxing the callback.
foreign import codegenExprTypeWithValueEnumsImpl
  :: (Map (Tuple String String) Unit -> String -> Boolean -> ExprType -> String)
  -> Map (Tuple String String) Unit
  -> String
  -> Boolean
  -> ExprType
  -> String

boxUnbox :: Map.Map String String -> ValueEnums -> Map.Map String (Array (Tuple String ExprType)) -> String -> ExprType -> ExprType -> String -> String
boxUnbox renames valueEnums globalClassFields currentMod expected actual code =
  boxUnboxImpl boxUnboxReference renames (Set.toMap valueEnums) globalClassFields currentMod expected actual code

foreign import boxUnboxImpl
  :: (Map.Map String String -> Map (Tuple String String) Unit -> Map.Map String (Array (Tuple String ExprType)) -> String -> ExprType -> ExprType -> String -> String)
  -> Map.Map String String
  -> Map (Tuple String String) Unit
  -> Map.Map String (Array (Tuple String ExprType))
  -> String
  -> ExprType
  -> ExprType
  -> String
  -> String

boxUnboxReference :: Map.Map String String -> Map (Tuple String String) Unit -> Map.Map String (Array (Tuple String ExprType)) -> String -> ExprType -> ExprType -> String -> String
boxUnboxReference renames enums fields currentMod expected actual code =
  boxUnboxPure renames (Set.fromMap enums) fields currentMod expected actual code

-- Composite names (Record_* structs and get_/set_/borrow methods) cannot use
-- raw identifiers, so they read the safe spelling from the rename map.
fieldBase :: Map.Map String String -> String -> String
fieldBase = fieldBaseImpl fieldBaseReference

foreign import fieldBaseImpl
  :: (Map.Map String String -> String -> String)
  -> Map.Map String String
  -> String
  -> String

recordFieldIdent :: Map.Map String String -> String -> String
recordFieldIdent = recordFieldIdentImpl recordFieldIdentReference

foreign import recordFieldIdentImpl
  :: (Map.Map String String -> String -> String)
  -> Map.Map String String
  -> String
  -> String

-- | Canonical sanitized local variable name for a `(Maybe Ident, Level)` binder.
localIdentOf :: Maybe Ident -> Level -> String
localIdentOf (Just (Ident nm)) _ = sanitizeIdent nm
localIdentOf Nothing lvl = "lvl_" <> show (unwrap lvl)

sanitizeIdent :: String -> String
sanitizeIdent s = sanitizeIdentImpl sanitizeIdentPure s

-- Keep the PureScript implementation as the JS reference. Native code can
-- reuse ordinary ASCII identifiers and write escaped names into one buffer.
foreign import sanitizeIdentImpl :: (String -> String) -> String -> String
