-- | PureScript-to-Rust type representation, identifier sanitization, and boxing/unboxing helpers.
module Purust.CodeGen.TypeRepr
  ( stArrElemType
  , stArrElemRustType
  , stArrLogicalRustType
  , stArrStoreVal
  , stArrLoadVal
  , stArrBufVariant
  , stArrBoxElem
  , stArrGetOpt
  , stArrGetOptTyped
  , isUnboxedRecordScalarTy
  , emitRecordFieldMut
  , boxScalarForRecordSetter
  , stWorkerRetRustType
  , boxSTWorkerRet
  , stWorkerApplyTargetRet
  , stArrParamRustType
  , recordStructName
  , recordStructNameImpl
  , recordStructNameReference
  , closedRecordStruct
  , codegenPrelude
  , codegenPreludeWithRenames
  , codegenPreludeWithRenamesAndLayouts
  , unwrapType
  , codegenExprType
  , codegenExprTypeWithValueEnums
  , codegenExprTypeWithValueEnumsImpl
  , codegenExprTypeWithValueEnumsPure
  , exprMentionsVar
  , boxUnbox
  , boxUnboxImpl
  , boxUnboxReference
  , stripLeadingComment
  , isClosedStaticFunc
  , boxUnboxPure
  , extractAllArgTypes
  , stripBoxedScalarWrapper
  , extractFinalRetType
  , extractAbsParams
  , leadingAbsArity
  , getTyPrefix
  , uncurriedFnArity
  , uncurriedFnSignature
  , exprChildren
  , boundNames
  , stripCodegenWrappers
  , directCallName
  , isEffectNode
  , extractIsSymbolLabel
  , extractShowRecordFields
  , isTrivialPureArg
  , inlineableDupJoinBody
  , inlineLeadingJoins
  , inlineableSmallPureLambda
  , inlineableSmallEffLambda
  , substLocalVars
  , alphaRenameInternalBinders
  , betaReduceWithCaptureAvoid
  , betaReduceImmediateApps
  , inlineJoinThunk
  , inlineSingleLambdaCall
  , inlineJoinCalls
  , extractDirectAbsParams
  , classifyOrderingTag
  , classifySortOrdDict
  , classifySortCompareFn
  , extractSortByKeyFn
  , classifyEqElemDict
  , classifyEqElemFn
  , arrayIntrinsicCall
  , localVarName
  , extractFoldStep2
  , freeVariables
  , getArity
  , rawFieldKeywords
  , unrawableFieldKeywords
  , shapeLabels
  , fieldRenames
  , fieldBase
  , fieldBaseImpl
  , fieldBaseReference
  , fieldBasePure
  , recordFieldIdent
  , recordFieldIdentImpl
  , recordFieldIdentReference
  , sanitizeIdent
  , sanitizeIdentImpl
  , sanitizeIdentPure
  , inlinePartialAppLet
  , rewritePartialCalls
  , inlineCtorBranchLet
  , strVarIsBorrowSafe
  , onlyReadsOtherRecordFields
  , extractFusedUnconsBranch
  , sharedAdtUnboxInner
  , normalizeUnboxedFieldTy
  , unboxedRetRustType
  , boxUnboxedRet
  , classifyExprTypeUnboxed
  , paramIsInvariantWithAliases
  , hoistInvariantRecordFields
  ) where

import Prelude
import Control.Alternative (guard)
import PureScript.Backend.Optimizer.Syntax (BackendSyntax(..), BackendAccessor(..), BackendOperator(..), BackendOperator1(..), BackendOperator2(..), BackendOperatorNum(..), BackendEffect(..), Pair(..), Level(..))
import PureScript.Backend.Optimizer.Syntax as Syn
import PureScript.Backend.Optimizer.Semantics (NeutralExpr(..))
import Purust.CodeGen.Prelude (maxNativeFunctionArity)
import Purust.CodeGen.Prelude as RuntimePrelude
import Purust.RecordLayouts (RecordFieldKind, TypedRecordLayouts, fieldKindExprType, fieldKindUnwrapMethod, lookupRecordFieldKind)
import Purust.DataLayout (ValueEnums, isValueEnum, isOpaqueForeignType, isForeignHandle)
import Purust.MapIntrinsics (KeyOrd(..), MapCall(..))
import Purust.MapIntrinsics as MapIntrinsics
import PureScript.Backend.Optimizer.CoreFn (ExprType(..), Ident(..), Literal(..), ModuleName(..), ProperName(..), Prop(..), Qualified(..))
import PureScript.Backend.Optimizer.CoreFn as CoreFn
import Data.String as String
import Data.Char (toCharCode)
import Data.String.CodeUnits as SCU
import Data.Array as Array
import Data.Array.NonEmpty as NonEmptyArray
import Data.Foldable (foldMap)
import Data.Traversable (traverse)
import Data.Newtype (unwrap)
import Data.Tuple (Tuple(..))
import Data.Set (Set)
import Data.Set as Set
import Data.Map (Map)
import Data.Map as Map
import Data.String.Pattern (Pattern(..), Replacement(..))
import Data.Maybe (Maybe(..), fromMaybe, isJust, isNothing)
import Purust.CodeGen.Types (UnboxedRetKind(..), STArrElemKind(..), STWorkerRetKind(..), ReuseContext, ArrayMonadKind(..), SortOrdKind(..), EqElemKind(..), ArrayIntrinsic(..))

stArrElemType :: STArrElemKind -> ExprType
stArrElemType = case _ of
  STArrInt -> Int
  STArrNumber -> Number
  STArrBool -> Boolean
  STArrBoxed -> Any

stArrElemRustType :: STArrElemKind -> String
stArrElemRustType = case _ of
  STArrInt -> "i32"
  STArrNumber -> "f64"
  STArrBool -> "bool"
  STArrBoxed -> "crate::UnknownType"

stArrLogicalRustType :: STArrElemKind -> String
stArrLogicalRustType = case _ of
  STArrInt -> "i64"
  STArrNumber -> "f64"
  STArrBool -> "bool"
  STArrBoxed -> "crate::UnknownType"

stArrStoreVal :: STArrElemKind -> String -> String
stArrStoreVal kind v = case kind of
  STArrInt -> "((" <> v <> ") as i32)"
  _ -> v

stArrLoadVal :: STArrElemKind -> String -> String
stArrLoadVal kind v = case kind of
  STArrInt -> "((" <> v <> ") as i64)"
  _ -> v

stArrBufVariant :: STArrElemKind -> String
stArrBufVariant = case _ of
  STArrInt -> "Int32s"
  STArrNumber -> "Numbers"
  STArrBool -> "Bools"
  STArrBoxed -> "Boxed"

stArrBoxElem :: STArrElemKind -> String -> String
stArrBoxElem kind v = case kind of
  STArrInt -> "crate::mk_int(" <> v <> ")"
  STArrNumber -> "crate::mk_number(" <> v <> ")"
  STArrBool -> "crate::mk_bool(" <> v <> ")"
  STArrBoxed -> v

stArrGetOpt :: { vecVar :: String, elemKind :: STArrElemKind, readOnly :: Boolean } -> String -> String
stArrGetOpt info idxCode =
  let getMethod = case info.elemKind of
        STArrInt -> ".copied().map(|__x| __x as i64)"
        STArrBoxed -> ".cloned()"
        _ -> ".copied()"
  in "usize::try_from(" <> idxCode <> ").ok().and_then(|__i| " <> info.vecVar <> ".get(__i)" <> getMethod <> ")"

stArrGetOptTyped :: Maybe String -> { vecVar :: String, elemKind :: STArrElemKind, readOnly :: Boolean } -> String -> String
stArrGetOptTyped mbRecStruct info idxCode = case info.elemKind, mbRecStruct of
  STArrBoxed, Just structName ->
    "usize::try_from(" <> idxCode <> ").ok().and_then(|__i| " <> info.vecVar <> ".get(__i).map(|__v| match __v { purust_core::Value::" <> structName <> "(ref __rc) => purust_core::Value::" <> structName <> "(__rc.clone()), __o => __o.clone() }))"
  _, _ -> stArrGetOpt info idxCode

isUnboxedRecordScalarTy :: ExprType -> Boolean
isUnboxedRecordScalarTy t = case unwrapType t of
  Int -> true
  Number -> true
  Boolean -> true
  Char -> true
  _ -> false

emitRecordFieldMut :: Maybe RecordFieldKind -> String -> String -> ExprType -> String -> String
emitRecordFieldMut mbFk rmVar fIdent valTy valExpr = case mbFk of
  Just fk ->
    let rhs =
          if unwrapType valTy == fieldKindExprType fk then valExpr
          else "(" <> valExpr <> ")." <> fieldKindUnwrapMethod fk <> "()"
    in rmVar <> "." <> fIdent <> " = " <> rhs <> ";"
  Nothing -> case unwrapType valTy of
    Int -> "if let std::option::Option::Some(purust_core::Value::Int(ref mut __sf)) = " <> rmVar <> "." <> fIdent <> " { *__sf = " <> valExpr <> "; } else { " <> rmVar <> "." <> fIdent <> " = std::option::Option::Some(crate::mk_int(" <> valExpr <> ")); }"
    Number -> "if let std::option::Option::Some(purust_core::Value::Number(ref mut __sf)) = " <> rmVar <> "." <> fIdent <> " { *__sf = " <> valExpr <> "; } else { " <> rmVar <> "." <> fIdent <> " = std::option::Option::Some(crate::mk_number(" <> valExpr <> ")); }"
    Boolean -> "if let std::option::Option::Some(purust_core::Value::Bool(ref mut __sf)) = " <> rmVar <> "." <> fIdent <> " { *__sf = " <> valExpr <> "; } else { " <> rmVar <> "." <> fIdent <> " = std::option::Option::Some(crate::mk_bool(" <> valExpr <> ")); }"
    Char -> "if let std::option::Option::Some(purust_core::Value::Char(ref mut __sf)) = " <> rmVar <> "." <> fIdent <> " { *__sf = " <> valExpr <> "; } else { " <> rmVar <> "." <> fIdent <> " = std::option::Option::Some(crate::mk_char(" <> valExpr <> ")); }"
    _ -> rmVar <> "." <> fIdent <> " = std::option::Option::Some(" <> valExpr <> ");"

boxScalarForRecordSetter :: ExprType -> String -> String
boxScalarForRecordSetter valTy valExpr = case unwrapType valTy of
  Int -> "crate::mk_int(" <> valExpr <> ")"
  Number -> "crate::mk_number(" <> valExpr <> ")"
  Boolean -> "crate::mk_bool(" <> valExpr <> ")"
  Char -> "crate::mk_char(" <> valExpr <> ")"
  _ -> valExpr

stWorkerRetRustType :: ValueEnums -> String -> STWorkerRetKind -> String
stWorkerRetRustType valueEnums currentMod = case _ of
  STRetBoxed -> "crate::UnknownType"
  STRetScalar ty -> codegenExprTypeWithValueEnums valueEnums currentMod true ty
  STRetRecord fs -> unboxedRetRustType valueEnums currentMod (UnboxedRecord fs)

boxSTWorkerRet :: TypedRecordLayouts -> Map.Map String String -> ValueEnums -> Map.Map String (Array (Tuple String ExprType)) -> String -> STWorkerRetKind -> String -> String
boxSTWorkerRet typedLayouts renames valueEnums globalClassFields currentMod rk code = case rk of
  STRetBoxed -> code
  STRetScalar ty -> boxUnbox renames valueEnums globalClassFields currentMod Any ty code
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

-- The generic carrier owns Record_a; keep a closed { a :: ... } disjoint.
-- Ordinary closed records always use Record_, so ClosedRecord_a cannot clash.
recordStructName :: Map.Map String String -> Array String -> String
recordStructName = recordStructNameImpl recordStructNameReference

foreign import recordStructNameImpl
  :: (Map.Map String String -> Array String -> String)
  -> Map.Map String String -> Array String -> String

recordStructNameReference :: Map.Map String String -> Array String -> String
recordStructNameReference renames fields = case String.joinWith "_" (map (fieldBaseReference renames) (Array.nub (Array.sortBy compare fields))) of
  "" -> "Record_a"
  "a" -> "ClosedRecord_a"
  shape -> "Record_" <> shape

closedRecordStruct :: Map.Map String String -> Set.Set String -> ExprType -> Maybe { structName :: String, fieldSet :: Set.Set String }
closedRecordStruct renames knownShapes ty = case unwrapType ty of
  Record (Row rowFields Nothing) ->
    let labels = Array.nub (Array.sortBy compare (map (\(Tuple k _) -> k) rowFields))
        shapeKey = String.joinWith "," labels
        structName = recordStructName renames labels
    in if not (Array.null labels) && structName /= "Record_a" && Set.member shapeKey knownShapes
         then Just { structName, fieldSet: Set.fromFoldable labels }
         else Nothing
  _ -> Nothing

codegenPrelude :: Set.Set String -> String
codegenPrelude fields = codegenPreludeWithRenames (fieldRenames (shapeLabels fields)) (Array.fromFoldable fields)

-- The CLI shares one compilation-wide map so the prelude, every module and the
-- class dictionaries agree on each label spelling. Shapes are ordered so the
-- native carrier enumerates its fields in the order the source wrote them;
-- `chooseRecordShapes` in Purust.ModuleMetadata keeps one ordered representative per label set.
codegenPreludeWithRenames :: Map.Map String String -> Array String -> String
codegenPreludeWithRenames renames = codegenPreludeWithRenamesAndLayouts renames Map.empty

codegenPreludeWithRenamesAndLayouts :: Map.Map String String -> TypedRecordLayouts -> Array String -> String
codegenPreludeWithRenamesAndLayouts renames layouts = RuntimePrelude.codegenPreludeWithLayouts
  { struct: recordStructName renames
  , field: recordFieldIdent renames
  , method: fieldBase renames
  }
  layouts

unwrapType :: ExprType -> ExprType
unwrapType (ForAll _ t) = unwrapType t
unwrapType (CoreFn.TypeApp t _) = unwrapType t
unwrapType (TypeVar _) = Any
unwrapType (ConstrainedType cs t) = 
  let csArgs = map (\(Tuple fqn args) -> 
        let className = fromMaybe "" (Array.last fqn)
        in ADT className fqn args) cs
  in case unwrapType t of
    Func args retTy -> Func (csArgs <> args) retTy
    other -> Func csArgs other
unwrapType t = t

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

codegenExprTypeWithValueEnumsPure :: Map (Tuple String String) Unit -> String -> Boolean -> ExprType -> String
codegenExprTypeWithValueEnumsPure enums currentMod _ ty = case unwrapType ty of
  Unit -> "()"
  Int -> "i64"
  Boolean -> "bool"
  Number -> "f64"
  String -> "String"
  Char -> "char"
  ADT className fqn _ -> 
    let modName = String.replaceAll (Pattern ".") (Replacement "_") (String.joinWith "_" (Array.dropEnd 1 fqn))
        actualClassName = fromMaybe className (Array.last fqn)
    -- Pipes' recursive newtype X = X X has no finite inhabitant and no
    -- dataDecl layout. Use the native empty type, not a missing Rc<X>.
    in if actualClassName == "Void" || (modName == "Pipes_Internal" && actualClassName == "X") then "purust_core::Void"
       else if modName == "Prim" || String.indexOf (Pattern "Prim_") modName == Just 0 || String.indexOf (Pattern "Prim") modName == Just 0 then "crate::UnknownType"
           else if modName == "Effect" || modName == "Effect_Exception" || modName == "Effect_Console" || modName == "Effect_Ref" || modName == "Effect_Uncurried" || modName == "Control_Monad_ST_Internal" || modName == "Data_Array_ST" then "crate::UnknownType"
           -- Only the opaque Foreign carrier uses Value. ForeignError has a
           -- recursive native ADT layout, including its constructor fields.
           else if modName == "Foreign" && actualClassName == "Foreign" then "crate::UnknownType"
           -- A rejection is the original arbitrary value, not an Error wrapper.
           -- Promise.Aff also reads string rejections through unsafeToForeign.
           else if modName == "Promise_Rejection" && actualClassName == "Rejection" then "crate::UnknownType"
           -- Preserve the Aff runtime ABI without erasing native dictionary
           -- layouts in sibling modules such as Effect.Aff.Class.
           else if modName == "Effect_Aff" || modName == "Effect_Aff_AVar" || modName == "Effect_Aff_Compat" then "crate::UnknownType"
           -- Exists hides its parameter but preserves the contained value; it
           -- has no constructor or native struct to allocate.
           else if modName == "Data_Exists" && actualClassName == "Exists" then "crate::UnknownType"
           -- VariantCase carries heterogeneous payloads and their comparators
           -- through unsafeCoerce. Preserve the contained Value, not Rc<opaque>;
           -- Both case carriers retain their payload; dictionaries stay native.
           else if modName == "Data_Variant_Internal" && (actualClassName == "VariantCase" || actualClassName == "VariantFCase") then "crate::UnknownType"
           -- The public row variant is the { type, value } record transported
           -- by VariantRep, not a native ADT or one of Variant's dictionaries.
           else if modName == "Data_Variant" && actualClassName == "Variant" then "crate::UnknownType"
           -- VariantFRep also transports its mapper alongside type and value.
           else if modName == "Data_Functor_Variant" && actualClassName == "VariantF" then "crate::UnknownType"
           -- Free's private, constructorless Val stores heterogeneous bind
           -- payloads via unsafeCoerce. Only this carrier uses Value; Free,
           -- FreeView and the Step constructors keep their native layouts.
           else if modName == "Control_Monad_Free" && actualClassName == "Val" then "crate::UnknownType"
           else if (modName == "Data_Function_Uncurried" || modName == "Control_Monad_ST_Uncurried") && (String.indexOf (Pattern "Fn") actualClassName == Just 0 || String.indexOf (Pattern "STFn") actualClassName == Just 0) then "crate::UnknownType"
           -- A foreign import data type with no Rust FFI binding has no native
           -- layout; values cross through unsafeCoerce as boxed runtime Values.
           else if isOpaqueForeignType (Set.fromMap enums) modName actualClassName then "crate::UnknownType"
           else if isValueEnum (Set.fromMap enums) modName actualClassName then
             (if modName == currentMod then "crate::" else "Purs_" <> modName <> "::") <> sanitizeIdent actualClassName
           else if modName == currentMod then "std::rc::Rc<crate::" <> sanitizeIdent actualClassName <> ">"
           else "std::rc::Rc<Purs_" <> modName <> "::" <> sanitizeIdent actualClassName <> ">"
  Func args ret -> 
    let arity = Array.length args
        argStrs = map (codegenExprTypeWithValueEnumsPure enums currentMod false) args
        retStr = codegenExprTypeWithValueEnumsPure enums currentMod true ret
        typeArgs = String.joinWith ", " (argStrs <> [retStr])
    in if arity > 0 && arity <= maxNativeFunctionArity then "purust_core::Func" <> show arity <> "<" <> typeArgs <> ">"
       else "crate::UnknownType"
  _ -> "crate::UnknownType"

-- A tail-call jump has no value to box. Detect it from the expression rather
-- than the emitted Rust suffix: moving constructor fields can add outer blocks.
exprMentionsVar :: String -> NeutralExpr -> Boolean
exprMentionsVar target = go
  where
  identOf mbId lvl = case mbId of
    Just (Ident n) -> sanitizeIdent n
    Nothing -> "lvl_" <> show (unwrap lvl)
  go e@(NeutralExpr syn) = case syn of
    Local mbId lvl -> identOf mbId lvl == target
    Let mbId lvl v b -> go v || (identOf mbId lvl /= target && go b)
    EffectBind mbId lvl v b -> go v || (identOf mbId lvl /= target && go b)
    Abs ps b -> not (Array.any (\(Tuple m l) -> identOf m l == target) (NonEmptyArray.toArray ps)) && go b
    UncurriedAbs ps b -> not (Array.any (\(Tuple m l) -> identOf m l == target) ps) && go b
    UncurriedEffectAbs ps b -> not (Array.any (\(Tuple m l) -> identOf m l == target) ps) && go b
    LetRec _ bs b ->
      not (Array.any (\(Tuple (Ident n) _) -> sanitizeIdent n == target) (NonEmptyArray.toArray bs))
        && (Array.any (\(Tuple _ v) -> go v) (NonEmptyArray.toArray bs) || go b)
    _ -> Array.any go (exprChildren e)

boxUnbox :: Map.Map String String -> ValueEnums -> Map.Map String (Array (Tuple String ExprType)) -> String -> ExprType -> ExprType -> String -> String
boxUnbox renames valueEnums globalClassFields currentMod expected actual code =
  boxUnboxImpl boxUnboxReference renames (Set.toMap valueEnums) globalClassFields currentMod expected actual code

foreign import boxUnboxImpl
  :: (Map.Map String String -> Map (Tuple String String) Unit -> Map.Map String (Array (Tuple String ExprType)) -> String -> ExprType -> ExprType -> String -> String)
  -> Map.Map String String -> Map (Tuple String String) Unit -> Map.Map String (Array (Tuple String ExprType))
  -> String -> ExprType -> ExprType -> String -> String

boxUnboxReference :: Map.Map String String -> Map (Tuple String String) Unit -> Map.Map String (Array (Tuple String ExprType)) -> String -> ExprType -> ExprType -> String -> String
boxUnboxReference renames enums fields currentMod expected actual code =
  boxUnboxPure renames (Set.fromMap enums) fields currentMod expected actual code

stripLeadingComment :: String -> String
stripLeadingComment s =
  let trimmed = String.trim s
  in if SCU.take 2 trimmed == "/*" then
    case String.indexOf (Pattern "*/") trimmed of
      Just idx -> stripLeadingComment (SCU.drop (idx + 2) trimmed)
      Nothing -> trimmed
  else trimmed

isClosedStaticFunc :: Int -> String -> Boolean
isClosedStaticFunc actArity s =
  let stripped = stripLeadingComment s
      prefix = "purust_core::Func" <> show actArity <> "::Static("
  in SCU.take (SCU.length prefix) stripped == prefix
    && SCU.drop (SCU.length stripped - 1) stripped == ")"

-- Keep every recursive step of the reference independent of the native path.
boxUnboxPure :: Map.Map String String -> ValueEnums -> Map.Map String (Array (Tuple String ExprType)) -> String -> ExprType -> ExprType -> String -> String
boxUnboxPure renames valueEnums globalClassFields currentMod expected actual code =
  let
    expStr = codegenExprTypeWithValueEnums valueEnums currentMod true expected
    actStr = codegenExprTypeWithValueEnums valueEnums currentMod true actual
  in
    -- Equal representations need no inspection of the (potentially large)
    -- generated body. Rust syntax checks use code units: counting code points
    -- allocates an array for every character in the native strings library.
    if expStr == actStr then code
    else if SCU.take (SCU.length "unimplemented!()") code == "unimplemented!()" || (SCU.take (SCU.length "/* Typed ") code == "/* Typed " && String.contains (Pattern "unimplemented!()") code && not (String.contains (Pattern "\n") code)) then code
    else if SCU.drop (SCU.length code - 15) code == "continue;\n    }" || (SCU.takeRight 7 code == ";\n    }" && String.contains (Pattern "continue '__purust_tco_") (SCU.takeRight 80 code)) then code
    else case unwrapType expected, unwrapType actual of
      Func expArgs expRet, Func actArgs actRet ->
        let expArity = Array.length expArgs
            actArity = Array.length actArgs
        in if expArity == actArity && expArity > 0 && expArity <= maxNativeFunctionArity then
             let
               expArgTypes = map (codegenExprTypeWithValueEnums valueEnums currentMod false) expArgs
               argsDecl = String.joinWith ", " (Array.mapWithIndex (\i ty -> "mut _a" <> show i <> ": " <> ty) expArgTypes)
               argsCall = String.joinWith ", " (Array.mapWithIndex (\i (Tuple expTy actTy) -> boxUnboxPure renames valueEnums globalClassFields currentMod actTy expTy ("_a" <> show i)) (Array.zip expArgs actArgs))
               retStr = codegenExprTypeWithValueEnums valueEnums currentMod true expRet
             in if expArity == 2 && expArgTypes == [ "crate::UnknownType", "crate::UnknownType" ]
                  && isClosedStaticFunc 2 code
                  && SCU.take 26 code == "purust_core::Func2::Static"
                  && String.contains (Pattern "_a0.as_str().cmp(_a1.as_str())") code
                  && codegenExprTypeWithValueEnums valueEnums currentMod true actRet == retStr then
                  String.replaceAll (Pattern "_a0.as_str().cmp(_a1.as_str())") (Replacement "_a0.unwrap_string_ref().cmp(_a1.unwrap_string_ref())")
                    (String.replaceAll (Pattern "String, String") (Replacement "crate::UnknownType, crate::UnknownType")
                      (String.replaceAll (Pattern "_a0: String, _a1: String") (Replacement "_a0: crate::UnknownType, _a1: crate::UnknownType") code))
                else if isClosedStaticFunc actArity code then
                  "purust_core::Func" <> show expArity <> "::Static(|" <> argsDecl <> "| -> " <> retStr <> " { " <> boxUnboxPure renames valueEnums globalClassFields currentMod expRet actRet ("(" <> code <> ")(" <> argsCall <> ")") <> " } as fn(" <> String.joinWith ", " expArgTypes <> ") -> " <> retStr <> ")"
                else
                  "purust_core::Func" <> show expArity <> "::Shared(std::rc::Rc::new({ let _f = (" <> code <> "); move |" <> argsDecl <> "| -> " <> retStr <> " { " <> boxUnboxPure renames valueEnums globalClassFields currentMod expRet actRet ("_f(" <> argsCall <> ")") <> " } }))"
           else if actArity > expArity && expArity > 0 && actArity <= maxNativeFunctionArity then
             let
               expArgTypes = map (codegenExprTypeWithValueEnums valueEnums currentMod false) expArgs
               argsDecl = String.joinWith ", " (Array.mapWithIndex (\i ty -> "mut _a" <> show i <> ": " <> ty) expArgTypes)
               retStr = codegenExprTypeWithValueEnums valueEnums currentMod true expRet
               
               remainingActArgs = Array.drop expArity actArgs
               remArity = Array.length remainingActArgs
               isStatic = isClosedStaticFunc actArity code
               directAnyInner = (retStr == "crate::UnknownType" || retStr == "purust_core::Value") && remArity >= 1 && remArity <= maxNativeFunctionArity
               innerParamTys = if directAnyInner then Array.replicate remArity Any else remainingActArgs
               innerRetTy = if directAnyInner then Any else actRet
               remArgTypes = map (codegenExprTypeWithValueEnums valueEnums currentMod false) innerParamTys
               remArgsDecl = String.joinWith ", " (Array.mapWithIndex (\i ty -> "mut _a" <> show (expArity + i) <> ": " <> ty) remArgTypes)
               remRetStr = codegenExprTypeWithValueEnums valueEnums currentMod true innerRetTy
               outerPreCode = String.joinWith "" (Array.mapWithIndex (\i expTy ->
                 let actTy = fromMaybe Any (Array.index actArgs i)
                 in "let _c" <> show i <> " = " <> boxUnboxPure renames valueEnums globalClassFields currentMod actTy expTy ("_a" <> show i) <> "; "
               ) expArgs)
               allArgsCall = String.joinWith ", " (Array.mapWithIndex (\i actTy -> 
                 if i < expArity then "_c" <> show i <> ".clone()"
                 else
                   let paramTy = fromMaybe Any (Array.index innerParamTys (i - expArity))
                   in boxUnboxPure renames valueEnums globalClassFields currentMod actTy paramTy ("_a" <> show i)
               ) actArgs)
               
               callExpr = (if isStatic then "(" <> code <> ")" else "_f2") <> "(" <> allArgsCall <> ")"
               callResult = if directAnyInner then boxUnboxPure renames valueEnums globalClassFields currentMod Any actRet callExpr else callExpr
               innerClosure = if isStatic then
                   "purust_core::Func" <> show remArity <> "::Shared(std::rc::Rc::new(move |" <> remArgsDecl <> "| -> " <> remRetStr <> " { " <> callResult <> " }))"
                 else
                   "purust_core::Func" <> show remArity <> "::Shared(std::rc::Rc::new({ let _f2 = _f.clone(); move |" <> remArgsDecl <> "| -> " <> remRetStr <> " { " <> callResult <> " } }))"
               bodyExpr = outerPreCode <> (if directAnyInner then
                   "purust_core::Value::Func" <> show remArity <> "(" <> innerClosure <> ")"
                 else
                   boxUnboxPure renames valueEnums globalClassFields currentMod expRet (Func remainingActArgs actRet) innerClosure)
               
             in if isStatic then
                  "purust_core::Func" <> show expArity <> "::Static(|" <> argsDecl <> "| -> " <> retStr <> " { " <> bodyExpr <> " } as fn(" <> String.joinWith ", " expArgTypes <> ") -> " <> retStr <> ")"
                else
                  "purust_core::Func" <> show expArity <> "::Shared(std::rc::Rc::new({ let _f = (" <> code <> "); move |" <> argsDecl <> "| -> " <> retStr <> " { " <> bodyExpr <> " } }))"
           else
             let
               expArgTypes = map (codegenExprTypeWithValueEnums valueEnums currentMod false) expArgs
               argsDecl = String.joinWith ", " (Array.mapWithIndex (\i ty -> "mut _a" <> show i <> ": " <> ty) expArgTypes)
               retStr = codegenExprTypeWithValueEnums valueEnums currentMod true expRet
               
               buildCall :: Int -> ExprType -> String -> Tuple ExprType String
               buildCall idx currentTy accCode = 
                 if idx >= expArity then Tuple currentTy accCode
                 else 
                   case unwrapType currentTy of
                     Func actArgTys actRetTy ->
                       let stepArity = Array.length actArgTys
                           -- consume 'stepArity' arguments from expArgs
                           argsToPass = Array.slice idx (idx + stepArity) expArgs
                           argsStrs = Array.mapWithIndex (\i paramTy -> 
                               let actArgTy = fromMaybe Any (Array.index actArgTys i)
                               in boxUnboxPure renames valueEnums globalClassFields currentMod actArgTy paramTy ("_a" <> show (idx + i))
                             ) argsToPass
                           nextCode = "(" <> accCode <> ").invoke(" <> String.joinWith ", " argsStrs <> ")"
                       in buildCall (idx + stepArity) actRetTy nextCode
                     _ -> 
                       -- currentTy is Any (Value), so it must be unwrapped
                       let paramTy = fromMaybe Any (Array.index expArgs idx)
                           boxedArg = boxUnboxPure renames valueEnums globalClassFields currentMod Any paramTy ("_a" <> show idx)
                           nextCode = "(" <> accCode <> ").call_func1(" <> boxedArg <> ")"
                       in buildCall (idx + 1) Any nextCode
                   
             in if isClosedStaticFunc actArity code && expArity > 0 && expArity <= maxNativeFunctionArity then
                  let Tuple finalActRet allArgsCall = buildCall 0 (Func actArgs actRet) ("(" <> code <> ")")
                  in "purust_core::Func" <> show expArity <> "::Static(|" <> argsDecl <> "| -> " <> retStr <> " { " <> boxUnboxPure renames valueEnums globalClassFields currentMod expRet finalActRet allArgsCall <> " } as fn(" <> String.joinWith ", " expArgTypes <> ") -> " <> retStr <> ")"
                else
                  let Tuple finalActRet allArgsCall = buildCall 0 (Func actArgs actRet) "_f"
                  in "purust_core::Func" <> show expArity <> "::Shared(std::rc::Rc::new({ let _f = (" <> code <> "); move |" <> argsDecl <> "| -> " <> retStr <> " { " <> boxUnboxPure renames valueEnums globalClassFields currentMod expRet finalActRet allArgsCall <> " } }))"
      
      Func expArgs expRet, _ ->
        let arity = Array.length expArgs
            -- When the boxed function already has the expected Value-level
            -- signature, unwrap it directly. The general path below would
            -- allocate an Rc closure whose body only forwards its arguments.
            alreadyBoxed = arity > 0
              && Array.all (\expTy -> codegenExprTypeWithValueEnums valueEnums currentMod false expTy == "crate::UnknownType") expArgs
              && codegenExprTypeWithValueEnums valueEnums currentMod true expRet == "crate::UnknownType"
        in if (actStr == "crate::UnknownType" || actStr == "purust_core::Value") && arity > 0 && arity <= maxNativeFunctionArity then
             if alreadyBoxed then "(" <> code <> ").unwrap_func" <> show arity <> "()"
             else
               let
                 expArgTypes = map (codegenExprTypeWithValueEnums valueEnums currentMod false) expArgs
                 argsDecl = String.joinWith ", " (Array.mapWithIndex (\i ty -> "mut _a" <> show i <> ": " <> ty) expArgTypes)
                 argsCall = String.joinWith ", " (Array.mapWithIndex (\i expTy -> boxUnboxPure renames valueEnums globalClassFields currentMod Any expTy ("_a" <> show i)) expArgs)
                 retStr = codegenExprTypeWithValueEnums valueEnums currentMod true expRet
                 fallbackFn = "purust_core::Func" <> show arity <> "::Shared(std::rc::Rc::new({ let _f = __tf_v.unwrap_func" <> show arity <> "(); move |" <> argsDecl <> "| -> " <> retStr <> " { " <> boxUnboxPure renames valueEnums globalClassFields currentMod expRet Any ("_f.invoke(" <> argsCall <> ")") <> " } }))"
               in "{ let __tf_v = (" <> code <> "); if let std::option::Option::Some(__tf_f) = __tf_v.try_unwrap_typed_func::<" <> expStr <> ">() { __tf_f } else { " <> fallbackFn <> " } }"
           else code

      _, Func actArgs actRet ->
        let arity = Array.length actArgs
            -- A function already typed at Value level keeps its Static/Shared
            -- variant instead of gaining an Rc forwarding closure, so the
            -- callee can still dispatch statically after unwrap_funcN.
            alreadyBoxed = arity > 0
              && Array.all (\actTy -> codegenExprTypeWithValueEnums valueEnums currentMod false actTy == "crate::UnknownType") actArgs
              && codegenExprTypeWithValueEnums valueEnums currentMod true actRet == "crate::UnknownType"
        in if (expStr == "crate::UnknownType" || expStr == "purust_core::Value") && arity > 0 && arity <= maxNativeFunctionArity then
             if alreadyBoxed then "purust_core::Value::Func" <> show arity <> "(" <> code <> ")"
             else
               let
                 argsDecl = String.joinWith ", " (Array.mapWithIndex (\i _ -> "mut _a" <> show i <> ": crate::UnknownType") actArgs)
                 argsCall = String.joinWith ", " (Array.mapWithIndex (\i actTy -> boxUnboxPure renames valueEnums globalClassFields currentMod actTy Any ("_a" <> show i)) actArgs)
                 argTysDecl = String.joinWith ", " (map (\_ -> "crate::UnknownType") actArgs)
               in if isClosedStaticFunc arity code && SCU.length code <= 240 then
                    "purust_core::Value::mk_typed_func::<" <> actStr <> ">(purust_core::Value::Func" <> show arity <> "(purust_core::Func" <> show arity <> "::Static(|" <> argsDecl <> "| -> crate::UnknownType { " <> boxUnboxPure renames valueEnums globalClassFields currentMod Any actRet ("(" <> code <> ")(" <> argsCall <> ")") <> " } as fn(" <> argTysDecl <> ") -> crate::UnknownType)), (" <> code <> "))"
                  else
                    "{ let _f: " <> actStr <> " = (" <> code <> "); let _f_dyn = _f.clone(); purust_core::Value::mk_typed_func::<" <> actStr <> ">(purust_core::Value::Func" <> show arity <> "(purust_core::Func" <> show arity <> "::Shared(std::rc::Rc::new(move |" <> argsDecl <> "| -> crate::UnknownType { " <> boxUnboxPure renames valueEnums globalClassFields currentMod Any actRet ("_f_dyn(" <> argsCall <> ")") <> " }))), _f) }"
           else code

      _, _ ->
        let isActADT = case unwrapType actual of 
              ADT _ _ _ -> true
              _ -> false
            isExpADT = case unwrapType expected of
              ADT _ _ _ -> true
              _ -> false
            -- A class dictionary is a native struct; box it as the record shape so
            -- the dynamic field accessors (get_/__purust_get_field) and the
            -- record-to-class unboxing can read it. Class-boxing it hides the
            -- fields (`Value::Class` has no projection arm).
            classDictShape = case unwrapType actual of
              ADT _ fqn _ ->
                let
                  modName = String.replaceAll (Pattern ".") (Replacement "_") (String.joinWith "_" (Array.dropEnd 1 fqn))
                  name = sanitizeIdent (fromMaybe "" (Array.last fqn))
                in case Map.lookup (modName <> "_" <> name) globalClassFields of
                     Just fields | not (Array.null fields) ->
                       Just (Tuple (recordStructName renames (map (\(Tuple field _) -> field) fields)) fields)
                     _ -> Nothing
              _ -> Nothing
        in if (expStr == "crate::UnknownType" || expStr == "purust_core::Value") && isActADT then
             case classDictShape of
               Just (Tuple shape fields) ->
                 let
                   fieldInits = String.joinWith ", " (map (\(Tuple field fieldType) ->
                         recordFieldIdent renames field <> ": Some(" <>
                           boxUnboxPure renames valueEnums globalClassFields currentMod Any fieldType
                             ("(__purust_boxed)." <> recordFieldIdent renames field <> ".clone()") <> ")") fields)
                   fieldPairs = String.joinWith ", " (map (\(Tuple field fieldType) ->
                         "(" <> show field <> ", " <>
                           boxUnboxPure renames valueEnums globalClassFields currentMod Any fieldType
                             ("(__purust_boxed)." <> recordFieldIdent renames field <> ".clone()") <> ")") fields)
                 in "{ let __purust_boxed = " <> code <> "; purust_core::Value::" <> shape <>
                    (if shape == "Record_a"
                       then "(perceus_ptr::PerceusPtr::new(purust_core::Record_a::from_fields(vec![" <> fieldPairs <> "])))"
                       else "(perceus_ptr::PerceusPtr::new(purust_core::" <> shape <> " { " <> fieldInits <> " }))") <> " }"
               Nothing ->
                 let
                    -- Foreign data handles keep the legacy carrier consumed by
                    -- their native FFI. Only generated ADTs use ClassShared.
                    -- Object also keeps this ABI for direct codegen callers.
                   nativeHandle = case unwrapType actual of
                     ADT className fqn _ ->
                       let
                         modName = String.replaceAll (Pattern ".") (Replacement "_")
                           (String.joinWith "_" (Array.dropEnd 1 fqn))
                         -- Layout facts retain the PureScript name, including
                         -- apostrophes; Rust identifier mangling is separate.
                         name = fromMaybe className (Array.last fqn)
                         in isForeignHandle valueEnums modName name || (modName == "Foreign_Object" && name == "Object")
                     _ -> false
                   valueEnumActual = case unwrapType actual of
                     ADT className fqn _ ->
                       let
                         modName = String.replaceAll (Pattern ".") (Replacement "_")
                           (String.joinWith "_" (Array.dropEnd 1 fqn))
                         name = fromMaybe className (Array.last fqn)
                       in isValueEnum valueEnums modName name
                     _ -> false
                   -- A shared ADT is already an owned Rc. Erase that owner
                   -- unsized instead of nesting a second Rc around it, which
                   -- would allocate and free an extra box per dynamic crossing.
                 in if valueEnumActual
                   then "(" <> code <> ").__purust_box()"
                   else if nativeHandle
                   then "purust_core::Value::Class(std::rc::Rc::new(" <> code <> "))"
                   else if String.take (String.length "std::rc::Rc<") actStr == "std::rc::Rc<"
                     then "purust_core::Value::ClassShared(" <> code <> ")"
                     else "purust_core::Value::Class(std::rc::Rc::new(" <> code <> "))"
        else if (actStr == "crate::UnknownType" || actStr == "purust_core::Value") && isExpADT then
          let
            -- `std::rc::Rc<X>` is the shared ADT representation before the
            -- threaded Rc -> Arc rewrite (see Purust.Threading). Its owner is
            -- stored unsized in the shared carrier: unboxing hands it back
            -- with one refcount bump instead of rebuilding a nested box.
            rcPrefix = "std::rc::Rc<"
            sharedExpected = String.take (String.length rcPrefix) expStr == rcPrefix
            sharedInner = String.take (String.length expStr - String.length rcPrefix - 1) (String.drop (String.length rcPrefix) expStr)
            downcast value = if sharedExpected
              then "(" <> value <> ").into_class_shared::<" <> sharedInner <> ">()"
              else "(" <> value <> ").unwrap_class::<" <> expStr <> ">().clone()"
          in case unwrapType expected of
            ADT className fqn _ ->
              let modName = String.replaceAll (Pattern ".") (Replacement "_")
                    (String.joinWith "_" (Array.dropEnd 1 fqn))
                  name = sanitizeIdent (fromMaybe className (Array.last fqn))
                  nativeName = (if modName == currentMod then "crate::" else "Purs_" <> modName <> "::") <> name
              in if modName == "Foreign_Object" && name == "Object" then
                "(" <> code <> ").__purust_foreign_object_into()"
              else case Map.lookup (modName <> "_" <> name) globalClassFields of
                Nothing -> downcast code
                Just fields ->
                  let fieldValues = map (\(Tuple field fieldType) ->
                        let projection = "__purust_class_value.__purust_get_field(" <> show field <> ")"
                            message = show ("Missing field " <> field <> " for class " <> name)
                            converted = case unwrapType fieldType of
                              Func arguments result | Array.length arguments > 0 && Array.length arguments <= maxNativeFunctionArity ->
                                -- TAST can omit an unused dictionary. Preserve that
                                -- laziness: a missing method fails only if called.
                                let parameters = Array.mapWithIndex (\index argument -> "_argument_" <> show index <> ": " <>
                                      codegenExprTypeWithValueEnums valueEnums currentMod false argument) arguments
                                in "match " <> projection <> " { Some(__purust_method) => " <>
                                  boxUnboxPure renames valueEnums globalClassFields currentMod fieldType Any "__purust_method" <>
                                  ", None => purust_core::Func" <> show (Array.length arguments) <>
                                  "::Static(|" <> String.joinWith ", " parameters <> "| -> " <>
                                  codegenExprTypeWithValueEnums valueEnums currentMod true result <> " { panic!(" <> message <> ") }) }"
                              _ -> boxUnboxPure renames valueEnums globalClassFields currentMod fieldType Any (projection <> ".expect(" <> message <> ")")
                        in recordFieldIdent renames field <> ": " <> converted
                      ) fields
                  in "{ let __purust_class_value = " <> code <> "; " <>
                     "if matches!(__purust_class_value.resolve(), purust_core::Value::Class(_) | purust_core::Value::ClassShared(_)) { " <>
                     downcast "__purust_class_value" <> " } else { std::rc::Rc::new(" <>
                     nativeName <> " { " <> String.joinWith ", " fieldValues <> " }) } }"
            _ -> downcast code
        else if expStr == "()" && actStr == "crate::UnknownType" then "(" <> code <> ").unwrap_unit()"
        else if expStr == "crate::UnknownType" && actStr == "()" then "crate::mk_unit(" <> code <> ")"
        else if expStr == "i64" && (actStr == "crate::UnknownType" || actStr == "purust_core::Value") then
          fromMaybe ("(" <> code <> ").unwrap_int()") (stripBoxedScalarWrapper "crate::mk_int(" code)
        else if (expStr == "crate::UnknownType" || expStr == "purust_core::Value") && actStr == "i64" then "crate::mk_int(" <> code <> ")"
        else if expStr == "bool" && (actStr == "crate::UnknownType" || actStr == "purust_core::Value") then
          fromMaybe ("(" <> code <> ").unwrap_bool()") (stripBoxedScalarWrapper "crate::mk_bool(" code)
        else if (expStr == "crate::UnknownType" || expStr == "purust_core::Value") && actStr == "bool" then "crate::mk_bool(" <> code <> ")"
        else if expStr == "f64" && (actStr == "crate::UnknownType" || actStr == "purust_core::Value") then
          fromMaybe ("(" <> code <> ").unwrap_number()") (stripBoxedScalarWrapper "crate::mk_number(" code)
        else if (expStr == "crate::UnknownType" || expStr == "purust_core::Value") && actStr == "f64" then "crate::mk_number(" <> code <> ")"
        else if expStr == "f64" && actStr == "i64" then "(" <> code <> " as f64)"
        else if expStr == "i64" && actStr == "f64" then "(" <> code <> " as i64)"
        else if expStr == "char" && (actStr == "crate::UnknownType" || actStr == "purust_core::Value") then
          fromMaybe ("(" <> code <> ").unwrap_char()") (stripBoxedScalarWrapper "crate::mk_char(" code)
        else if (expStr == "crate::UnknownType" || expStr == "purust_core::Value") && actStr == "char" then "crate::mk_char(" <> code <> ")"
        else if expStr == "String" && (actStr == "crate::UnknownType" || actStr == "purust_core::Value") then
          case stripBoxedScalarWrapper "purust_core::mk_shared_string(" code of
            Just inner -> inner
            Nothing -> fromMaybe ("(" <> code <> ").into_string()") (stripBoxedScalarWrapper "purust_core::Value::String(" code)
        -- An owned String gives a diverging expression a sized expected type.
        -- Borrowing it as &str first makes Rust infer an unsized `str` for !.
        else if (expStr == "crate::UnknownType" || expStr == "purust_core::Value") && actStr == "String" then "purust_core::mk_shared_string(" <> code <> ")"
        -- Function adapters and unsafeCoerce/Variant branches can bridge distinct
        -- concrete scalars or nominal ADTs. Route through Value so runtime tags
        -- are preserved and any incompatible branch compiles and fails cleanly
        -- only if dynamically reached.
        else if (isActADT && Array.elem expStr [ "()", "i64", "f64", "bool", "char", "String" ])
             || (Array.elem actStr [ "()", "i64", "f64", "bool", "char", "String" ] && Array.elem expStr [ "()", "i64", "f64", "bool", "char", "String" ])
             || (isActADT && isExpADT) then
          boxUnboxPure renames valueEnums globalClassFields currentMod expected Any
            (boxUnboxPure renames valueEnums globalClassFields currentMod Any actual code)
        else code

extractAllArgTypes :: ExprType -> Array ExprType
extractAllArgTypes ty = case unwrapType ty of
  Func args _ -> args
  _ -> []

stripBoxedScalarWrapper :: String -> String -> Maybe String
stripBoxedScalarWrapper prefix raw =
  let s = stripLeadingComments (String.trim raw)
      pLen = SCU.length prefix
  in if SCU.take pLen s == prefix && SCU.takeRight 1 s == ")" then
       let inner = SCU.drop pLen (SCU.dropRight 1 s)
       in if balancedInside inner then Just inner else Nothing
     else Nothing
  where
  stripLeadingComments str =
    if SCU.take 2 str == "/*" then
      case SCU.indexOf (Pattern "*/") str of
        Just idx -> stripLeadingComments (String.trim (SCU.drop (idx + 2) str))
        Nothing -> str
    else str
  balancedInside str = go 0 false false 0 (SCU.toCharArray str)
    where
    go idx inStr esc depth arr = case Array.index arr idx of
      Nothing -> depth == 0 && not inStr
      Just ch ->
        if inStr then
          if esc then go (idx + 1) true false depth arr
          else if ch == '\\' then go (idx + 1) true true depth arr
          else if ch == '"' then go (idx + 1) false false depth arr
          else go (idx + 1) true false depth arr
        else if ch == '\'' then
          case Array.index arr (idx + 1), Array.index arr (idx + 2), Array.index arr (idx + 3) of
            Just '\\', Just _, Just '\'' -> go (idx + 4) false false depth arr
            Just _, Just '\'', _ -> go (idx + 3) false false depth arr
            _, _, _ -> go (idx + 1) false false depth arr
        else if ch == '"' then go (idx + 1) true false depth arr
        else if ch == '(' then go (idx + 1) false false (depth + 1) arr
        else if ch == ')' then
          if depth == 0 then false
          else go (idx + 1) false false (depth - 1) arr
        else go (idx + 1) false false depth arr

extractFinalRetType :: ExprType -> ExprType
extractFinalRetType ty = case unwrapType ty of
  Func _ retTy -> retTy
  other -> other

extractAbsParams :: Int -> NeutralExpr -> Maybe (Tuple (Array String) NeutralExpr)
extractAbsParams 0 expr = Just (Tuple [] expr)
extractAbsParams n (NeutralExpr (Typed _ expr)) = extractAbsParams n expr
extractAbsParams n (NeutralExpr (Syn.TypeApp expr _)) = extractAbsParams n expr
extractAbsParams n (NeutralExpr (Abs params body)) = 
  let pNames = map (\(Tuple mbId lvl) -> case mbId of
                 Just (Ident x) -> sanitizeIdent x
                 Nothing -> "lvl_" <> show (unwrap lvl)) (NonEmptyArray.toArray params)
      len = Array.length pNames
  in if n >= len then
       case extractAbsParams (n - len) body of
         Just (Tuple rest inner) -> Just (Tuple (pNames <> rest) inner)
         Nothing -> Nothing
     else Nothing
extractAbsParams n (NeutralExpr (Let ident ty val body)) =
  case extractAbsParams n body of
    Just (Tuple rest inner) -> Just (Tuple rest (NeutralExpr (Let ident ty val inner)))
    Nothing -> Nothing
extractAbsParams _ _ = Nothing

-- Count consecutive lambda binders. Stop before a let or branch that
-- computes a function-valued result.
leadingAbsArity :: NeutralExpr -> Int
leadingAbsArity (NeutralExpr (Typed _ inner)) = leadingAbsArity inner
leadingAbsArity (NeutralExpr (Abs params body)) = NonEmptyArray.length params + leadingAbsArity body
leadingAbsArity _ = 0

getTyPrefix :: forall a. String -> Qualified a -> String
getTyPrefix modNameStr (Qualified mbMod _) = case mbMod of
  Just (ModuleName mn) -> String.replaceAll (Pattern ".") (Replacement "_") mn <> "_"
  Nothing -> String.replaceAll (Pattern ".") (Replacement "_") modNameStr <> "_"

-- A `Data.Function.Uncurried` FnN type is a boxed function value: one
-- `unwrap_funcN` reaches its native arity instead of one unwrap per argument.
uncurriedFnArity :: Array String -> Array ExprType -> Maybe Int
uncurriedFnArity fqn args = case fqn of
  [ "Data", "Function", "Uncurried", name ]
    | String.indexOf (Pattern "Fn") name == Just 0
    , Array.length args >= 2
    , Array.length args - 1 <= maxNativeFunctionArity -> Just (Array.length args - 1)
  _ -> Nothing

uncurriedFnSignature :: ExprType -> Maybe { argTypes :: Array ExprType, retType :: ExprType }
uncurriedFnSignature ty = case unwrapType ty of
  ADT _ fqn typeArgs
    | Just n <- uncurriedFnArity fqn typeArgs ->
        Just { argTypes: Array.take n typeArgs, retType: fromMaybe Any (Array.last typeArgs) }
  _ -> Nothing

-- Direct subexpressions, used by the conservative scans below. Unlisted
-- constructors have no expression children.
exprChildren :: NeutralExpr -> Array NeutralExpr
exprChildren (NeutralExpr expr) = case expr of
  Syn.TypeApp a _ -> [ a ]
  App fn args -> Array.cons fn (NonEmptyArray.toArray args)
  Abs _ body -> [ body ]
  UncurriedApp fn args -> Array.cons fn args
  UncurriedAbs _ body -> [ body ]
  UncurriedEffectApp fn args -> Array.cons fn args
  UncurriedEffectAbs _ body -> [ body ]
  Accessor base _ -> [ base ]
  Update base props -> Array.cons base (map (\(Prop _ v) -> v) props)
  CtorSaturated _ _ _ _ fields -> map (\(Tuple _ v) -> v) fields
  LetRec _ binds body -> Array.cons body (map (\(Tuple _ v) -> v) (NonEmptyArray.toArray binds))
  Let _ _ value body -> [ value, body ]
  EffectBind _ _ value body -> [ value, body ]
  EffectPure value -> [ value ]
  EffectDefer inner -> [ inner ]
  Branch branches def -> Array.snoc (Array.concatMap (\(Pair cond body) -> [ cond, body ]) (NonEmptyArray.toArray branches)) def
  PrimOp op -> case op of
    Op1 _ a -> [ a ]
    Op2 _ a b -> [ a, b ]
  PrimEffect operation -> Array.fromFoldable operation
  Typed _ inner -> [ inner ]
  Lit (LitArray values) -> values
  Lit (LitRecord props) -> map (\(Prop _ v) -> v) props
  _ -> []

-- Identifiers bound anywhere inside an expression. A view is rejected when the
-- loop body could shadow the captured array.
boundNames :: NeutralExpr -> Set.Set String
boundNames expr@(NeutralExpr syn) = ownBinders syn <> foldMap boundNames (exprChildren expr)
  where
  identName (Ident n) = sanitizeIdent n
  binderSet = Set.fromFoldable <<< Array.mapMaybe (\(Tuple mbId _) -> identName <$> mbId)
  ownBinders = case _ of
    Abs params _ -> binderSet (NonEmptyArray.toArray params)
    UncurriedAbs params _ -> binderSet params
    UncurriedEffectAbs params _ -> binderSet params
    Let mbId _ _ _ -> Set.fromFoldable (identName <$> mbId)
    LetRec _ binds _ -> Set.fromFoldable (map (\(Tuple ident _) -> identName ident) (NonEmptyArray.toArray binds))
    EffectBind mbId _ _ _ -> Set.fromFoldable (identName <$> mbId)
    _ -> Set.empty

-- Strip the erasure wrappers used to inspect a callee or producer expression.
stripCodegenWrappers :: NeutralExpr -> NeutralExpr
stripCodegenWrappers (NeutralExpr (Typed _ inner)) = stripCodegenWrappers inner
stripCodegenWrappers (NeutralExpr (Syn.TypeApp inner _)) = stripCodegenWrappers inner
stripCodegenWrappers e = e

-- Rust spelling of a direct global call target.
directCallName :: String -> NeutralExpr -> Maybe String
directCallName currentMod e = case stripCodegenWrappers e of
  NeutralExpr (Var q@(Qualified _ (Ident name))) -> Just (getTyPrefix currentMod q <> sanitizeIdent name)
  _ -> Nothing

isEffectNode :: NeutralExpr -> Boolean
isEffectNode (NeutralExpr e) = case e of
  EffectBind _ _ _ _ -> true
  EffectPure _ -> true
  PrimEffect _ -> true
  UncurriedEffectApp _ _ -> true
  Let _ _ _ body -> isEffectNode body
  LetRec _ _ body -> isEffectNode body
  Typed _ inner -> isEffectNode inner
  EffectDefer inner -> isEffectNode inner
  _ -> false

extractIsSymbolLabel :: NeutralExpr -> Maybe String
extractIsSymbolLabel expr = case stripCodegenWrappers expr of
  NeutralExpr (Lit (LitRecord [ Prop "reflectSymbol" fn ])) ->
    case extractDirectAbsParams 1 fn of
      Just (Tuple _ body) -> case stripCodegenWrappers body of
        NeutralExpr (Lit (LitString s)) -> Just s
        _ -> Nothing
      Nothing -> Nothing
  _ -> Nothing

extractShowRecordFields :: String -> NeutralExpr -> Maybe (Array { label :: String, showDict :: NeutralExpr })
extractShowRecordFields currentMod expr = case stripCodegenWrappers expr of
  NeutralExpr (Var _)
    | directCallName currentMod expr == Just "Data_Show_showRecordFieldsNil" -> Just []
  NeutralExpr (App fn args) -> case directCallName currentMod fn, NonEmptyArray.toArray args of
    Just "Data_Show_showRecordFieldsConsNil", [ isSym, showDict ]
      | not (isPrimUndefinedExpr showDict) -> do
          label <- extractIsSymbolLabel isSym
          pure [ { label, showDict } ]
    Just "Data_Show_showRecordFieldsCons", [ isSym, tailDict, showDict ]
      | not (isPrimUndefinedExpr showDict) -> do
          label <- extractIsSymbolLabel isSym
          rest <- extractShowRecordFields currentMod tailDict
          pure (Array.cons { label, showDict } rest)
    _, _ -> Nothing
  _ -> Nothing
  where
  isPrimUndefinedExpr e = case stripCodegenWrappers e of
    NeutralExpr PrimUndefined -> true
    _ -> false

isTrivialPureArg :: NeutralExpr -> Boolean
isTrivialPureArg e = case stripCodegenWrappers e of
  NeutralExpr PrimUndefined -> true
  NeutralExpr (Lit (LitInt _)) -> true
  NeutralExpr (Lit (LitBoolean _)) -> true
  NeutralExpr (Lit (LitNumber _)) -> true
  NeutralExpr (Lit (LitChar _)) -> true
  NeutralExpr (Lit (LitString _)) -> true
  NeutralExpr (CtorSaturated _ _ _ _ []) -> true
  NeutralExpr (Var (Qualified _ (Ident "unit"))) -> true
  _ -> false

inlineableDupJoinBody :: Int -> NeutralExpr -> Boolean
inlineableDupJoinBody limit root = isJust (go limit root)
  where
  go :: Int -> NeutralExpr -> Maybe Int
  go rem (NeutralExpr syn)
    | rem <= 0 = Nothing
    | otherwise = case syn of
        Typed _ inner -> go rem inner
        Syn.TypeApp inner _ -> go rem inner
        Let _ _ _ _ -> Nothing
        LetRec _ _ _ -> Nothing
        Abs _ _ -> Nothing
        UncurriedAbs _ _ -> Nothing
        UncurriedEffectAbs _ _ -> Nothing
        _ -> Array.foldl (\mbR child -> mbR >>= \r -> go r child) (Just (rem - 1)) (Array.fromFoldable syn)

inlineLeadingJoins :: NeutralExpr -> NeutralExpr
inlineLeadingJoins = go 8
  where
  go rem e | rem <= 0 = e
  go rem (NeutralExpr (Typed ty inner)) = NeutralExpr (Typed ty (go rem inner))
  go rem (NeutralExpr (Syn.TypeApp inner tys)) = NeutralExpr (Syn.TypeApp (go rem inner) tys)
  go rem (NeutralExpr (Let jmId jmLvl jmVal jmBody)) =
    let jmName = case jmId of
          Just (Ident jn) -> sanitizeIdent jn
          Nothing -> "lvl_" <> show (unwrap jmLvl)
    in case inlineJoinThunk jmName jmVal jmBody of
      Just inlined -> go (rem - 1) inlined
      Nothing -> NeutralExpr (Let jmId jmLvl jmVal (go (rem - 1) jmBody))
  go _ e = e

inlineableSmallPureLambda :: Int -> NeutralExpr -> Boolean
inlineableSmallPureLambda limit root = isJust (go limit root)
  where
  go :: Int -> NeutralExpr -> Maybe Int
  go rem (NeutralExpr syn)
    | rem <= 0 = Nothing
    | otherwise = case syn of
        Typed _ inner -> go rem inner
        Syn.TypeApp inner _ -> go rem inner
        LetRec _ _ _ -> Nothing
        Abs _ _ -> Nothing
        UncurriedAbs _ _ -> Nothing
        UncurriedEffectAbs _ _ -> Nothing
        EffectBind _ _ _ _ -> Nothing
        EffectPure _ -> Nothing
        EffectDefer _ -> Nothing
        PrimEffect _ -> Nothing
        _ -> Array.foldl (\mbR child -> mbR >>= \r -> go r child) (Just (rem - 1)) (Array.fromFoldable syn)

inlineableSmallEffLambda :: Int -> NeutralExpr -> Boolean
inlineableSmallEffLambda limit root = isJust (go limit root)
  where
  go :: Int -> NeutralExpr -> Maybe Int
  go rem (NeutralExpr syn)
    | rem <= 0 = Nothing
    | otherwise = case syn of
        Typed _ inner -> go rem inner
        Syn.TypeApp inner _ -> go rem inner
        LetRec _ _ _ -> Nothing
        App fn args ->
          let argsArr = NonEmptyArray.toArray args
              peelN n cur = case stripCodegenWrappers cur of
                NeutralExpr (Abs ps b) ->
                  let pLen = NonEmptyArray.length ps
                  in if pLen == n then Just b
                     else if pLen < n then peelN (n - pLen) b
                     else Nothing
                _ -> Nothing
          in case peelN (Array.length argsArr) fn of
            Just body ->
              Array.foldl (\mbR a -> mbR >>= \r -> go r a) (go (rem - 1) body) argsArr
            Nothing -> Array.foldl (\mbR child -> mbR >>= \r -> go r child) (Just (rem - 1)) (Array.fromFoldable syn)
        Abs _ _ -> Nothing
        UncurriedAbs _ _ -> Nothing
        UncurriedEffectAbs _ _ -> Nothing
        _ -> Array.foldl (\mbR child -> mbR >>= \r -> go r child) (Just (rem - 1)) (Array.fromFoldable syn)

substLocalVars :: Map.Map String (Tuple (Maybe Ident) Level) -> NeutralExpr -> NeutralExpr
substLocalVars initMap = go initMap
  where
  identOf mbId lvl = case mbId of
    Just (Ident n) -> sanitizeIdent n
    Nothing -> "lvl_" <> show (unwrap lvl)
  go mp e@(NeutralExpr syn)
    | Map.isEmpty mp = e
    | otherwise = case syn of
        Typed ty inner -> NeutralExpr (Typed ty (go mp inner))
        Syn.TypeApp inner tys -> NeutralExpr (Syn.TypeApp (go mp inner) tys)
        Local mbId lvl -> case Map.lookup (identOf mbId lvl) mp of
          Just (Tuple tId tLvl) -> NeutralExpr (Local tId tLvl)
          Nothing -> e
        Var _ -> e
        CtorDef _ _ _ _ -> e
        PrimUndefined -> e
        Fail _ -> e
        Lit lit -> case lit of
          LitArray xs -> NeutralExpr (Lit (LitArray (map (go mp) xs)))
          LitRecord ps -> NeutralExpr (Lit (LitRecord (map (\(Prop k v) -> Prop k (go mp v)) ps)))
          _ -> e
        App fn args -> NeutralExpr (App (go mp fn) (map (go mp) args))
        UncurriedApp fn args -> NeutralExpr (UncurriedApp (go mp fn) (map (go mp) args))
        UncurriedEffectApp fn args -> NeutralExpr (UncurriedEffectApp (go mp fn) (map (go mp) args))
        Accessor base acc -> NeutralExpr (Accessor (go mp base) acc)
        Update base ps -> NeutralExpr (Update (go mp base) (map (\(Prop k v) -> Prop k (go mp v)) ps))
        CtorSaturated q ct tn cn fs -> NeutralExpr (CtorSaturated q ct tn cn (map (\(Tuple k v) -> Tuple k (go mp v)) fs))
        PrimOp op -> case op of
          Op1 op1 a -> NeutralExpr (PrimOp (Op1 op1 (go mp a)))
          Op2 op2 a b -> NeutralExpr (PrimOp (Op2 op2 (go mp a) (go mp b)))
        PrimEffect eff -> case eff of
          EffectRefNew a -> NeutralExpr (PrimEffect (EffectRefNew (go mp a)))
          EffectRefRead a -> NeutralExpr (PrimEffect (EffectRefRead (go mp a)))
          EffectRefWrite a b -> NeutralExpr (PrimEffect (EffectRefWrite (go mp a) (go mp b)))
        Branch bs def -> NeutralExpr (Branch (map (\(Pair c b) -> Pair (go mp c) (go mp b)) bs) (go mp def))
        EffectDefer inner -> NeutralExpr (EffectDefer (go mp inner))
        EffectPure inner -> NeutralExpr (EffectPure (go mp inner))
        EffectBind mbId lvl v b ->
          let bNm = identOf mbId lvl
          in NeutralExpr (EffectBind mbId lvl (go mp v) (go (Map.delete bNm mp) b))
        Let mbId lvl v b ->
          let bNm = identOf mbId lvl
          in NeutralExpr (Let mbId lvl (go mp v) (go (Map.delete bNm mp) b))
        LetRec lvl bs b ->
          let bsArr = NonEmptyArray.toArray bs
              mp' = Array.foldl (\m (Tuple (Ident n) _) -> Map.delete (sanitizeIdent n) m) mp bsArr
          in NeutralExpr (LetRec lvl (map (\(Tuple i v) -> Tuple i (go mp' v)) bs) (go mp' b))
        Abs ps b ->
          let mp' = Array.foldl (\m (Tuple mId l) -> Map.delete (identOf mId l) m) mp (NonEmptyArray.toArray ps)
          in NeutralExpr (Abs ps (go mp' b))
        UncurriedAbs ps b ->
          let mp' = Array.foldl (\m (Tuple mId l) -> Map.delete (identOf mId l) m) mp ps
          in NeutralExpr (UncurriedAbs ps (go mp' b))
        UncurriedEffectAbs ps b ->
          let mp' = Array.foldl (\m (Tuple mId l) -> Map.delete (identOf mId l) m) mp ps
          in NeutralExpr (UncurriedEffectAbs ps (go mp' b))

alphaRenameInternalBinders :: String -> NeutralExpr -> NeutralExpr
alphaRenameInternalBinders tag root = (go 0 Map.empty root).expr
  where
  identOf mbId lvl = case mbId of
    Just (Ident n) -> sanitizeIdent n
    Nothing -> "lvl_" <> show (unwrap lvl)
  freshNm idx orig = "__purust_" <> tag <> "_b_" <> show idx <> "_" <> orig
  goList idx mp xs = Array.foldl (\acc x ->
    let r = go acc.idx mp x
    in { idx: r.idx, exprs: Array.snoc acc.exprs r.expr }
  ) { idx, exprs: [] } xs
  go idx mp e@(NeutralExpr syn) = case syn of
    Typed ty inner -> let r = go idx mp inner in r { expr = NeutralExpr (Typed ty r.expr) }
    Syn.TypeApp inner tys -> let r = go idx mp inner in r { expr = NeutralExpr (Syn.TypeApp r.expr tys) }
    Local mbId lvl -> case Map.lookup (identOf mbId lvl) mp of
      Just (Tuple tId tLvl) -> { idx, expr: NeutralExpr (Local tId tLvl) }
      Nothing -> { idx, expr: e }
    Var _ -> { idx, expr: e }
    CtorDef _ _ _ _ -> { idx, expr: e }
    PrimUndefined -> { idx, expr: e }
    Fail _ -> { idx, expr: e }
    Lit lit -> case lit of
      LitArray xs -> let r = goList idx mp xs in { idx: r.idx, expr: NeutralExpr (Lit (LitArray r.exprs)) }
      LitRecord ps ->
        let r = Array.foldl (\acc (Prop k v) ->
              let rv = go acc.idx mp v
              in { idx: rv.idx, ps: Array.snoc acc.ps (Prop k rv.expr) }
            ) { idx, ps: [] } ps
        in { idx: r.idx, expr: NeutralExpr (Lit (LitRecord r.ps)) }
      _ -> { idx, expr: e }
    App fn args ->
      let rf = go idx mp fn
          ra = goList rf.idx mp (NonEmptyArray.toArray args)
      in case NonEmptyArray.fromArray ra.exprs of
        Just nea -> { idx: ra.idx, expr: NeutralExpr (App rf.expr nea) }
        Nothing -> { idx: ra.idx, expr: e }
    UncurriedApp fn args ->
      let rf = go idx mp fn
          ra = goList rf.idx mp args
      in { idx: ra.idx, expr: NeutralExpr (UncurriedApp rf.expr ra.exprs) }
    UncurriedEffectApp fn args ->
      let rf = go idx mp fn
          ra = goList rf.idx mp args
      in { idx: ra.idx, expr: NeutralExpr (UncurriedEffectApp rf.expr ra.exprs) }
    Accessor base acc -> let r = go idx mp base in { idx: r.idx, expr: NeutralExpr (Accessor r.expr acc) }
    Update base ps ->
      let rb = go idx mp base
          rp = Array.foldl (\acc (Prop k v) ->
            let rv = go acc.idx mp v
            in { idx: rv.idx, ps: Array.snoc acc.ps (Prop k rv.expr) }
          ) { idx: rb.idx, ps: [] } ps
      in { idx: rp.idx, expr: NeutralExpr (Update rb.expr rp.ps) }
    CtorSaturated q ct tn cn fs ->
      let rf = Array.foldl (\acc (Tuple k v) ->
            let rv = go acc.idx mp v
            in { idx: rv.idx, fs: Array.snoc acc.fs (Tuple k rv.expr) }
          ) { idx, fs: [] } fs
      in { idx: rf.idx, expr: NeutralExpr (CtorSaturated q ct tn cn rf.fs) }
    PrimOp op -> case op of
      Op1 op1 a -> let ra = go idx mp a in { idx: ra.idx, expr: NeutralExpr (PrimOp (Op1 op1 ra.expr)) }
      Op2 op2 a b ->
        let ra = go idx mp a
            rb = go ra.idx mp b
        in { idx: rb.idx, expr: NeutralExpr (PrimOp (Op2 op2 ra.expr rb.expr)) }
    PrimEffect eff -> case eff of
      EffectRefNew a -> let ra = go idx mp a in { idx: ra.idx, expr: NeutralExpr (PrimEffect (EffectRefNew ra.expr)) }
      EffectRefRead a -> let ra = go idx mp a in { idx: ra.idx, expr: NeutralExpr (PrimEffect (EffectRefRead ra.expr)) }
      EffectRefWrite a b ->
        let ra = go idx mp a
            rb = go ra.idx mp b
        in { idx: rb.idx, expr: NeutralExpr (PrimEffect (EffectRefWrite ra.expr rb.expr)) }
    Branch bs def ->
      let rbs = Array.foldl (\acc (Pair c b) ->
            let rc = go acc.idx mp c
                rb = go rc.idx mp b
            in { idx: rb.idx, bs: Array.snoc acc.bs (Pair rc.expr rb.expr) }
          ) { idx, bs: [] } (NonEmptyArray.toArray bs)
          rd = go rbs.idx mp def
      in case NonEmptyArray.fromArray rbs.bs of
        Just nea -> { idx: rd.idx, expr: NeutralExpr (Branch nea rd.expr) }
        Nothing -> { idx: rd.idx, expr: e }
    EffectDefer inner -> let r = go idx mp inner in { idx: r.idx, expr: NeutralExpr (EffectDefer r.expr) }
    EffectPure inner -> let r = go idx mp inner in { idx: r.idx, expr: NeutralExpr (EffectPure r.expr) }
    EffectBind mbId lvl v b ->
      let rv = go idx mp v
          bNm = identOf mbId lvl
      in if bNm == "_" then
           let rb = go rv.idx mp b
           in { idx: rb.idx, expr: NeutralExpr (EffectBind mbId lvl rv.expr rb.expr) }
         else
           let nNm = freshNm rv.idx bNm
               nId = Just (Ident nNm)
               nLvl = Level (-980 - rv.idx)
               rb = go (rv.idx + 1) (Map.insert bNm (Tuple nId nLvl) mp) b
           in { idx: rb.idx, expr: NeutralExpr (EffectBind nId nLvl rv.expr rb.expr) }
    Let mbId lvl v b ->
      let rv = go idx mp v
          bNm = identOf mbId lvl
      in if bNm == "_" then
           let rb = go rv.idx mp b
           in { idx: rb.idx, expr: NeutralExpr (Let mbId lvl rv.expr rb.expr) }
         else
           let nNm = freshNm rv.idx bNm
               nId = Just (Ident nNm)
               nLvl = Level (-980 - rv.idx)
               rb = go (rv.idx + 1) (Map.insert bNm (Tuple nId nLvl) mp) b
           in { idx: rb.idx, expr: NeutralExpr (Let nId nLvl rv.expr rb.expr) }
    LetRec lvl bs b ->
      let bsArr = NonEmptyArray.toArray bs
          mp' = Array.foldl (\m (Tuple (Ident n) _) -> Map.delete (sanitizeIdent n) m) mp bsArr
          rbs = Array.foldl (\acc (Tuple i v) ->
            let rv = go acc.idx mp' v
            in { idx: rv.idx, bs: Array.snoc acc.bs (Tuple i rv.expr) }
          ) { idx, bs: [] } bsArr
          rb = go rbs.idx mp' b
      in case NonEmptyArray.fromArray rbs.bs of
        Just nea -> { idx: rb.idx, expr: NeutralExpr (LetRec lvl nea rb.expr) }
        Nothing -> { idx: rb.idx, expr: e }
    Abs ps b ->
      let mp' = Array.foldl (\m (Tuple mId l) -> Map.delete (identOf mId l) m) mp (NonEmptyArray.toArray ps)
          rb = go idx mp' b
      in { idx: rb.idx, expr: NeutralExpr (Abs ps rb.expr) }
    UncurriedAbs ps b ->
      let mp' = Array.foldl (\m (Tuple mId l) -> Map.delete (identOf mId l) m) mp ps
          rb = go idx mp' b
      in { idx: rb.idx, expr: NeutralExpr (UncurriedAbs ps rb.expr) }
    UncurriedEffectAbs ps b ->
      let mp' = Array.foldl (\m (Tuple mId l) -> Map.delete (identOf mId l) m) mp ps
          rb = go idx mp' b
      in { idx: rb.idx, expr: NeutralExpr (UncurriedEffectAbs ps rb.expr) }

betaReduceWithCaptureAvoid
  :: String
  -> Array (Tuple (Maybe Ident) Level)
  -> Array ExprType
  -> NeutralExpr
  -> Array NeutralExpr
  -> Maybe NeutralExpr
betaReduceWithCaptureAvoid tag paramArr paramTys rawBody args =
  let body = alphaRenameInternalBinders tag rawBody
      identOf mbId lvl = case mbId of
        Just (Ident n) -> sanitizeIdent n
        Nothing -> "lvl_" <> show (unwrap lvl)
      bodyBound = boundNames body
      bodyFvs = freeVariables body
      argsFvs = Array.foldl (\s a -> Set.union s (freeVariables a)) Set.empty args
      pairs = Array.mapWithIndex (\i (Tuple (Tuple mbId lvl) arg) ->
        { idx: i, mbId, lvl, name: identOf mbId lvl, arg, ty: fromMaybe Any (Array.index paramTys i) }
      ) (Array.zip paramArr args)
      nonWildParams = Array.filter (\p -> p.name /= "_") pairs
      dupParam = Array.length (Array.nub (map _.name nonWildParams)) /= Array.length nonWildParams
      extractLocal e = case stripCodegenWrappers e of
        NeutralExpr (Local mId l) -> Just (Tuple (identOf mId l) (Tuple mId l))
        _ -> Nothing
      isTrivialPure e = case stripCodegenWrappers e of
        NeutralExpr (Local _ _) -> true
        NeutralExpr (Lit (LitInt _)) -> true
        NeutralExpr (Lit (LitNumber _)) -> true
        NeutralExpr (Lit (LitBoolean _)) -> true
        NeutralExpr (Lit (LitChar _)) -> true
        NeutralExpr (Lit (LitString _)) -> true
        NeutralExpr (Var _) -> true
        _ -> false
      planStep p =
        if p.name == "_" || not (Set.member p.name bodyFvs) then
          if isTrivialPure p.arg then { subst: Nothing, bind: Nothing }
          else
            let fNm = "__purust_" <> tag <> "_ign_" <> show p.idx
            in { subst: Nothing, bind: Just { mbId: Just (Ident fNm), lvl: Level (-950 - p.idx), arg: p.arg, ty: p.ty } }
        else case extractLocal p.arg of
          Just (Tuple argNm argLoc) | not (Set.member argNm bodyBound) ->
            { subst: Just (Tuple p.name argLoc), bind: Nothing }
          _ ->
            let collides = Set.member p.name argsFvs
                  || Array.any (\later -> Set.member p.name (freeVariables later.arg)) (Array.drop (p.idx + 1) pairs)
            in if not collides then
                 { subst: Nothing, bind: Just { mbId: p.mbId, lvl: p.lvl, arg: p.arg, ty: p.ty } }
               else
                 let fNm = "__purust_" <> tag <> "_a_" <> show p.idx
                     fLvl = Level (-960 - p.idx)
                     fId = Just (Ident fNm)
                 in if Set.member fNm bodyBound || Set.member fNm bodyFvs || Set.member fNm argsFvs then
                      { subst: Nothing, bind: Nothing }
                    else
                      { subst: Just (Tuple p.name (Tuple fId fLvl)), bind: Just { mbId: fId, lvl: fLvl, arg: p.arg, ty: p.ty } }
      plans = map planStep pairs
      hadFreshCollision = Array.any (\(Tuple p pl) -> p.name /= "_" && Set.member p.name bodyFvs && isNothing pl.subst && isNothing pl.bind) (Array.zip pairs plans)
  in if dupParam || hadFreshCollision then Nothing
     else
       let substMap = Map.fromFoldable (Array.mapMaybe _.subst plans)
           rewrittenBody = substLocalVars substMap body
           wrapBind pl acc = case pl.bind of
             Nothing -> acc
             Just b ->
               let typedArg = case b.ty of
                     Any -> b.arg
                     t -> NeutralExpr (Typed t b.arg)
               in NeutralExpr (Let b.mbId b.lvl typedArg acc)
       in Just (Array.foldr wrapBind rewrittenBody plans)

betaReduceImmediateApps :: Int -> NeutralExpr -> NeutralExpr
betaReduceImmediateApps = go
  where
  peelExactAbs n cur = case stripCodegenWrappers cur of
    NeutralExpr (Abs ps b) ->
      let psArr = NonEmptyArray.toArray ps
          pLen = Array.length psArr
      in if pLen == n then Just (Tuple psArr b)
         else if pLen < n then map (\(Tuple more finalB) -> Tuple (psArr <> more) finalB) (peelExactAbs (n - pLen) b)
         else Nothing
    _ -> Nothing
  go idx e@(NeutralExpr syn) = case syn of
    Typed ty inner -> NeutralExpr (Typed ty (go idx inner))
    Syn.TypeApp inner tys -> NeutralExpr (Syn.TypeApp (go idx inner) tys)
    App fn args ->
      let argsArr = map (go (idx + 1)) (NonEmptyArray.toArray args)
          fn' = go (idx + 1) fn
          fnTys = case fn' of
            NeutralExpr (Typed ty _) -> extractAllArgTypes ty
            _ -> []
      in case peelExactAbs (Array.length argsArr) fn' of
        Just (Tuple ps body) ->
          case betaReduceWithCaptureAvoid ("im" <> show idx) ps fnTys (go (idx + 2) body) argsArr of
            Just reduced -> reduced
            Nothing -> case NonEmptyArray.fromArray argsArr of
              Just nea -> NeutralExpr (App fn' nea)
              Nothing -> e
        Nothing -> case NonEmptyArray.fromArray argsArr of
          Just nea -> NeutralExpr (App fn' nea)
          Nothing -> e
    Let mbId lvl v b -> NeutralExpr (Let mbId lvl (go (idx + 1) v) (go (idx + 2) b))
    EffectBind mbId lvl v b -> NeutralExpr (EffectBind mbId lvl (go (idx + 1) v) (go (idx + 2) b))
    EffectDefer inner -> NeutralExpr (EffectDefer (go idx inner))
    EffectPure inner -> NeutralExpr (EffectPure (go idx inner))
    Branch bs def -> NeutralExpr (Branch (map (\(Pair c b) -> Pair (go (idx + 1) c) (go (idx + 2) b)) bs) (go (idx + 3) def))
    _ -> e

inlineJoinThunk :: String -> NeutralExpr -> NeutralExpr -> Maybe NeutralExpr
inlineJoinThunk joinName joinVal cont =
  let identOf mbId lvl = case mbId of
        Just (Ident n) -> sanitizeIdent n
        Nothing -> "lvl_" <> show (unwrap lvl)
      hasLeadingAbs e = case stripCodegenWrappers e of
        NeutralExpr (Abs _ _) -> true
        NeutralExpr (UncurriedAbs _ _) -> true
        NeutralExpr (Let _ _ _ b) -> hasLeadingAbs b
        _ -> false
      peelAbs acc lets e = case stripCodegenWrappers e of
        NeutralExpr (Abs ps inner) -> peelAbs (acc <> NonEmptyArray.toArray ps) lets inner
        NeutralExpr (UncurriedAbs ps inner) | Array.null acc && not (Array.null ps) ->
          let paramSet = Set.fromFoldable (map (\(Tuple pm pl) -> identOf pm pl) ps)
              okLets = Array.all (\lt -> not (Set.member lt.name paramSet) && Set.isEmpty (Set.intersection paramSet (freeVariables lt.val))) lets
          in if okLets then { params: ps, body: Array.foldr (\lt a -> NeutralExpr (Let lt.mbId lt.lvl lt.val a)) inner lets, isUncurried: true }
             else { params: [], body: e, isUncurried: false }
        NeutralExpr (Let mId l v b) | hasLeadingAbs b ->
          let lNm = identOf mId l
          in if Array.any (\(Tuple pm pl) -> identOf pm pl == lNm) acc then { params: acc, body: Array.foldr (\lt a -> NeutralExpr (Let lt.mbId lt.lvl lt.val a)) e lets, isUncurried: false }
             else peelAbs acc (Array.snoc lets { name: lNm, mbId: mId, lvl: l, val: v }) b
        other ->
          let paramSet = Set.fromFoldable (map (\(Tuple pm pl) -> identOf pm pl) acc)
              okLets = Array.all (\lt -> not (Set.member lt.name paramSet) && Set.isEmpty (Set.intersection paramSet (freeVariables lt.val))) lets
          in if okLets then { params: acc, body: Array.foldr (\lt a -> NeutralExpr (Let lt.mbId lt.lvl lt.val a)) other lets, isUncurried: false }
             else { params: [], body: e, isUncurried: false }
      -- Fast short-circuiting check: does `joinName` appear at most `limit` times
      -- free in `cont` (and at least once)? Stops immediately once count > limit.
      usesInRange limit root =
        let go rem e@(NeutralExpr syn)
              | rem < 0 = -1
              | otherwise = case syn of
                  Local mbId lvl -> if identOf mbId lvl == joinName then rem - 1 else rem
                  Let mbId lvl v b ->
                    let r1 = go rem v
                    in if r1 < 0 || identOf mbId lvl == joinName then r1 else go r1 b
                  EffectBind mbId lvl v b ->
                    let r1 = go rem v
                    in if r1 < 0 || identOf mbId lvl == joinName then r1 else go r1 b
                  Abs ps b ->
                    if Array.any (\(Tuple m l) -> identOf m l == joinName) (NonEmptyArray.toArray ps) then rem else go rem b
                  UncurriedAbs ps b ->
                    if Array.any (\(Tuple m l) -> identOf m l == joinName) ps then rem else go rem b
                  UncurriedEffectAbs ps b ->
                    if Array.any (\(Tuple m l) -> identOf m l == joinName) ps then rem else go rem b
                  LetRec _ bs b ->
                    if Array.any (\(Tuple (Ident n) _) -> sanitizeIdent n == joinName) (NonEmptyArray.toArray bs) then rem
                    else
                      let r1 = Array.foldl (\r (Tuple _ v) -> if r < 0 then -1 else go r v) rem (NonEmptyArray.toArray bs)
                      in if r1 < 0 then -1 else go r1 b
                  _ -> Array.foldl (\r ch -> if r < 0 then -1 else go r ch) rem (exprChildren e)
            remLeft = go limit root
        in remLeft >= 0 && remLeft < limit
      { params: paramArr, body: rawJoinBody, isUncurried } = peelAbs [] [] joinVal
  in if Array.null paramArr then Nothing
     else
       let unusedSingle = case stripCodegenWrappers joinVal of
             NeutralExpr (Abs ps jb)
               | [ Tuple pMbId pLvl ] <- NonEmptyArray.toArray ps ->
                   let pName = identOf pMbId pLvl
                       maxDup = if inlineableDupJoinBody 64 jb then 4 else 1
                   in if not (usesInRange maxDup cont) then Nothing
                      else
                        let jbFvs = freeVariables jb
                        in if (pName == "_" || not (Set.member pName jbFvs)) && not (Set.member joinName jbFvs) then
                             case inlineJoinCalls maxDup joinName jbFvs jb cont of
                               Just { count, expr: rewritten } | count >= 1 && count <= maxDup -> Just rewritten
                               _ -> Nothing
                           else Nothing
             _ -> Nothing
       in case unusedSingle of
         Just r -> Just r
         Nothing ->
           let isDirectPureLambda = case stripCodegenWrappers joinVal of
                 NeutralExpr (Abs _ _) -> not (isEffectNode rawJoinBody) && inlineableSmallPureLambda 64 rawJoinBody
                 NeutralExpr (UncurriedAbs _ _) -> not (isEffectNode rawJoinBody) && inlineableSmallPureLambda 64 rawJoinBody
                 _ -> false
               isDirectEffLambda = not isDirectPureLambda && isEffectNode rawJoinBody && case stripCodegenWrappers joinVal of
                 NeutralExpr (Abs _ _) -> inlineableSmallEffLambda 140 rawJoinBody
                 NeutralExpr (UncurriedAbs _ _) -> inlineableSmallEffLambda 140 rawJoinBody
                 _ -> false
               joinBody = if isDirectEffLambda then betaReduceImmediateApps 0 rawJoinBody else rawJoinBody
               allowInLoop = isDirectPureLambda || isDirectEffLambda
               maxUses =
                 if isDirectPureLambda then (if Array.length paramArr <= 4 then 6 else 4)
                 else if isDirectEffLambda then 4
                 else 1
           in if Array.length paramArr >= 1 && Array.length paramArr <= 8 && usesInRange maxUses cont then
                let joinFvs = freeVariables joinBody
                    paramNames = map (\(Tuple mbId lvl) -> identOf mbId lvl) paramArr
                    paramSet = Set.fromFoldable paramNames
                    bodyOuterFvs = Set.difference joinFvs paramSet
                in if not (Set.member joinName bodyOuterFvs) then
                     let paramTys = case joinVal of
                           NeutralExpr (Typed ty _) -> extractAllArgTypes ty
                           _ -> []
                     in case inlineSingleLambdaCall maxUses allowInLoop isDirectEffLambda isUncurried joinName paramArr paramTys bodyOuterFvs joinBody cont of
                       Just { count, expr: rewritten } | count >= 1 && count <= maxUses -> Just rewritten
                       _ -> Nothing
                   else Nothing
              else Nothing

inlineSingleLambdaCall
  :: Int
  -> Boolean
  -> Boolean
  -> Boolean
  -> String
  -> Array (Tuple (Maybe Ident) Level)
  -> Array ExprType
  -> Set.Set String
  -> NeutralExpr
  -> NeutralExpr
  -> Maybe { count :: Int, expr :: NeutralExpr }
inlineSingleLambdaCall maxUses allowInsideLoop onlyEffPos isUncurried joinName paramArr paramTys bodyOuterFvs joinBody root = go false 0 root
  where
  arity = Array.length paramArr
  identNameOf mbId lvl = case mbId of
    Just (Ident n) -> sanitizeIdent n
    Nothing -> "lvl_" <> show (unwrap lvl)

  combineList :: forall a. (Int -> a -> Maybe { count :: Int, expr :: a }) -> Int -> Array a -> Maybe { count :: Int, expr :: Array a }
  combineList f startIdx xs = Array.foldl (\mbAcc x -> do
      acc <- mbAcc
      r <- f (startIdx + acc.count) x
      let total = acc.count + r.count
      guard (total <= maxUses)
      pure { count: total, expr: Array.snoc acc.expr r.expr }
    ) (Just { count: 0, expr: [] }) xs

  betaReduce siteIdx args =
    if onlyEffPos then
      betaReduceWithCaptureAvoid ("ej" <> show siteIdx) paramArr paramTys joinBody args
    else
      let pairs = Array.mapWithIndex (\i (Tuple (Tuple mbId lvl) arg) ->
            { mbId, lvl, name: identNameOf mbId lvl, arg, ty: fromMaybe Any (Array.index paramTys i) }
          ) (Array.zip paramArr args)
          safeOrder = Array.all (\i -> case Array.index pairs i of
            Nothing -> true
            Just p ->
              if p.name == "_" || localVarName p.arg == Just p.name then true
              else not (Array.any (\later -> Set.member p.name (freeVariables later.arg)) (Array.drop (i + 1) pairs))
          ) (Array.range 0 (Array.length pairs - 1))
      in if not safeOrder then Nothing
         else Just (Array.foldr (\p acc ->
           if p.name == "_" || localVarName p.arg == Just p.name then acc
           else
             let typedArg = case p.ty of
                   Any -> p.arg
                   t -> NeutralExpr (Typed t p.arg)
             in NeutralExpr (Let p.mbId p.lvl typedArg acc)
         ) joinBody pairs)

  peelAppChain e = case stripCodegenWrappers e of
    NeutralExpr (UncurriedApp f as) | isUncurried ->
      { head: stripCodegenWrappers f, args: as }
    NeutralExpr (App f as) | not isUncurried ->
      let inner = peelAppChain f
      in { head: inner.head, args: inner.args <> NonEmptyArray.toArray as }
    other -> { head: other, args: [] }

  go inEff siteIdx (NeutralExpr (Typed ty inner)) = map (\r -> { count: r.count, expr: NeutralExpr (Typed ty r.expr) }) (go inEff siteIdx inner)
  go inEff siteIdx (NeutralExpr (Syn.TypeApp inner tys)) = map (\r -> { count: r.count, expr: NeutralExpr (Syn.TypeApp r.expr tys) }) (go inEff siteIdx inner)
  go inEff siteIdx e@(NeutralExpr syntax) = case peelAppChain e of
    pa | localVarName pa.head == Just joinName
       , Array.length pa.args == arity
       , not onlyEffPos || inEff
       , not (Array.any (\a -> Set.member joinName (freeVariables a)) pa.args) -> do
           reduced <- betaReduce siteIdx pa.args
           pure { count: 1, expr: reduced }
    _ -> case syntax of
      Local mbId lvl ->
        if identNameOf mbId lvl == joinName then Nothing
        else Just { count: 0, expr: e }
      Var _ -> Just { count: 0, expr: e }
      CtorDef _ _ _ _ -> Just { count: 0, expr: e }
      PrimUndefined -> Just { count: 0, expr: e }
      Fail _ -> Just { count: 0, expr: e }
      Lit lit -> case lit of
        LitArray xs -> map (\r -> { count: r.count, expr: NeutralExpr (Lit (LitArray r.expr)) }) (combineList (go false) siteIdx xs)
        LitRecord ps -> map (\r -> { count: r.count, expr: NeutralExpr (Lit (LitRecord r.expr)) }) (combineList (\si (Prop k v) -> map (\rv -> { count: rv.count, expr: Prop k rv.expr }) (go false si v)) siteIdx ps)
        _ -> Just { count: 0, expr: e }
      App fn args -> do
        rf <- go false siteIdx fn
        ra <- combineList (go false) (siteIdx + rf.count) (NonEmptyArray.toArray args)
        let total = rf.count + ra.count
        guard (total <= maxUses)
        argsNe <- NonEmptyArray.fromArray ra.expr
        pure { count: total, expr: NeutralExpr (App rf.expr argsNe) }
      UncurriedApp fn args -> do
        rf <- go false siteIdx fn
        ra <- combineList (go false) (siteIdx + rf.count) args
        let total = rf.count + ra.count
        guard (total <= maxUses)
        pure { count: total, expr: NeutralExpr (UncurriedApp rf.expr ra.expr) }
      UncurriedEffectApp fn args -> do
        rf <- go false siteIdx fn
        ra <- combineList (go false) (siteIdx + rf.count) args
        let total = rf.count + ra.count
        guard (total <= maxUses)
        pure { count: total, expr: NeutralExpr (UncurriedEffectApp rf.expr ra.expr) }
      Accessor base acc -> map (\r -> { count: r.count, expr: NeutralExpr (Accessor r.expr acc) }) (go false siteIdx base)
      Update base props -> do
        rb <- go false siteIdx base
        rp <- combineList (\si (Prop k v) -> map (\rv -> { count: rv.count, expr: Prop k rv.expr }) (go false si v)) (siteIdx + rb.count) props
        let total = rb.count + rp.count
        guard (total <= maxUses)
        pure { count: total, expr: NeutralExpr (Update rb.expr rp.expr) }
      CtorSaturated q ct tn cn fields ->
        map (\rf -> { count: rf.count, expr: NeutralExpr (CtorSaturated q ct tn cn rf.expr) })
          (combineList (\si (Tuple k v) -> map (\rv -> { count: rv.count, expr: Tuple k rv.expr }) (go false si v)) siteIdx fields)
      PrimOp op -> case op of
        Op1 op1 a -> map (\ra -> { count: ra.count, expr: NeutralExpr (PrimOp (Op1 op1 ra.expr)) }) (go false siteIdx a)
        Op2 op2 a b -> do
          ra <- go false siteIdx a
          rb <- go false (siteIdx + ra.count) b
          let total = ra.count + rb.count
          guard (total <= maxUses)
          pure { count: total, expr: NeutralExpr (PrimOp (Op2 op2 ra.expr rb.expr)) }
      PrimEffect eff -> case eff of
        EffectRefNew a -> map (\r -> { count: r.count, expr: NeutralExpr (PrimEffect (EffectRefNew r.expr)) }) (go false siteIdx a)
        EffectRefRead a -> map (\r -> { count: r.count, expr: NeutralExpr (PrimEffect (EffectRefRead r.expr)) }) (go false siteIdx a)
        EffectRefWrite a b -> do
          ra <- go false siteIdx a
          rb <- go false (siteIdx + ra.count) b
          let total = ra.count + rb.count
          guard (total <= maxUses)
          pure { count: total, expr: NeutralExpr (PrimEffect (EffectRefWrite ra.expr rb.expr)) }
      Branch branches def -> do
        rbs <- combineList (\si (Pair c b) -> do
          rc <- go false si c
          rb <- go inEff (si + rc.count) b
          let t = rc.count + rb.count
          guard (t <= maxUses)
          pure { count: t, expr: Pair rc.expr rb.expr }
        ) siteIdx (NonEmptyArray.toArray branches)
        rd <- go inEff (siteIdx + rbs.count) def
        let total = rbs.count + rd.count
        guard (total <= maxUses)
        bsNe <- NonEmptyArray.fromArray rbs.expr
        pure { count: total, expr: NeutralExpr (Branch bsNe rd.expr) }
      EffectDefer inner -> map (\r -> { count: r.count, expr: NeutralExpr (EffectDefer r.expr) }) (go true siteIdx inner)
      EffectPure inner -> map (\r -> { count: r.count, expr: NeutralExpr (EffectPure r.expr) }) (go false siteIdx inner)
      EffectBind mbId lvl v b -> do
        rv <- go true siteIdx v
        let bName = identNameOf mbId lvl
        if bName == joinName then pure { count: rv.count, expr: NeutralExpr (EffectBind mbId lvl rv.expr b) }
        else do
          guard (not (Set.member bName bodyOuterFvs && Set.member joinName (freeVariables b)))
          rb <- go true (siteIdx + rv.count) b
          let total = rv.count + rb.count
          guard (total <= maxUses)
          pure { count: total, expr: NeutralExpr (EffectBind mbId lvl rv.expr rb.expr) }
      Let mbId lvl v b -> do
        rv <- go false siteIdx v
        let bName = identNameOf mbId lvl
        if bName == joinName then pure { count: rv.count, expr: NeutralExpr (Let mbId lvl rv.expr b) }
        else do
          guard (not (Set.member bName bodyOuterFvs && Set.member joinName (freeVariables b)))
          rb <- go inEff (siteIdx + rv.count) b
          let total = rv.count + rb.count
          guard (total <= maxUses)
          pure { count: total, expr: NeutralExpr (Let mbId lvl rv.expr rb.expr) }
      LetRec lvl binds b | allowInsideLoop ->
        let bindsArr = NonEmptyArray.toArray binds
            bindNames = map (\(Tuple (Ident n) _) -> sanitizeIdent n) bindsArr
        in if Array.elem joinName bindNames then Just { count: 0, expr: e }
           else if Array.any (\bn -> Set.member bn bodyOuterFvs) bindNames && Set.member joinName (freeVariables e) then Nothing
           else do
             rbs <- combineList (\si (Tuple i v) -> map (\rv -> { count: rv.count, expr: Tuple i rv.expr }) (go false si v)) siteIdx bindsArr
             rb <- go inEff (siteIdx + rbs.count) b
             let total = rbs.count + rb.count
             guard (total <= maxUses)
             bsNe <- NonEmptyArray.fromArray rbs.expr
             pure { count: total, expr: NeutralExpr (LetRec lvl bsNe rb.expr) }
      Abs ps b | allowInsideLoop ->
        let pNames = map (\(Tuple m l) -> identNameOf m l) (NonEmptyArray.toArray ps)
        in if Array.elem joinName pNames then Just { count: 0, expr: e }
           else if Array.any (\pn -> Set.member pn bodyOuterFvs) pNames && Set.member joinName (freeVariables b) then Nothing
           else map (\rb -> { count: rb.count, expr: NeutralExpr (Abs ps rb.expr) }) (go (isEffectNode b) siteIdx b)
      UncurriedAbs ps b | allowInsideLoop ->
        let pNames = map (\(Tuple m l) -> identNameOf m l) ps
        in if Array.elem joinName pNames then Just { count: 0, expr: e }
           else if Array.any (\pn -> Set.member pn bodyOuterFvs) pNames && Set.member joinName (freeVariables b) then Nothing
           else map (\rb -> { count: rb.count, expr: NeutralExpr (UncurriedAbs ps rb.expr) }) (go (isEffectNode b) siteIdx b)
      UncurriedEffectAbs ps b | allowInsideLoop ->
        let pNames = map (\(Tuple m l) -> identNameOf m l) ps
        in if Array.elem joinName pNames then Just { count: 0, expr: e }
           else if Array.any (\pn -> Set.member pn bodyOuterFvs) pNames && Set.member joinName (freeVariables b) then Nothing
           else map (\rb -> { count: rb.count, expr: NeutralExpr (UncurriedEffectAbs ps rb.expr) }) (go true siteIdx b)
      -- Never inline a non-pure or lifted-let lambda inside a closure or recursive loop.
      _ -> if Set.member joinName (freeVariables e) then Nothing else Just { count: 0, expr: e }

inlineJoinCalls :: Int -> String -> Set.Set String -> NeutralExpr -> NeutralExpr -> Maybe { count :: Int, expr :: NeutralExpr }
inlineJoinCalls maxDup joinName joinFvs joinBody = go
  where
  identNameOf mbId lvl = case mbId of
    Just (Ident n) -> sanitizeIdent n
    Nothing -> "lvl_" <> show (unwrap lvl)

  combineList :: forall a. (a -> Maybe { count :: Int, expr :: a }) -> Array a -> Maybe { count :: Int, expr :: Array a }
  combineList f xs = Array.foldl (\mbAcc x -> do
      acc <- mbAcc
      r <- f x
      let total = acc.count + r.count
      guard (total <= maxDup)
      pure { count: total, expr: Array.snoc acc.expr r.expr }
    ) (Just { count: 0, expr: [] }) xs

  go e@(NeutralExpr syntax) = case syntax of
    App fn args
      | localVarName fn == Just joinName
      , [ arg ] <- NonEmptyArray.toArray args
      , isTrivialPureArg arg ->
          Just { count: 1, expr: joinBody }
    Local mbId lvl ->
      if identNameOf mbId lvl == joinName then Nothing
      else Just { count: 0, expr: e }
    Var _ -> Just { count: 0, expr: e }
    CtorDef _ _ _ _ -> Just { count: 0, expr: e }
    PrimUndefined -> Just { count: 0, expr: e }
    Fail _ -> Just { count: 0, expr: e }
    Lit lit -> case lit of
      LitArray xs -> do
        r <- combineList go xs
        pure { count: r.count, expr: NeutralExpr (Lit (LitArray r.expr)) }
      LitRecord ps -> do
        r <- combineList (\(Prop k v) -> map (\rv -> { count: rv.count, expr: Prop k rv.expr }) (go v)) ps
        pure { count: r.count, expr: NeutralExpr (Lit (LitRecord r.expr)) }
      _ -> Just { count: 0, expr: e }
    App fn args -> do
      rf <- go fn
      ra <- combineList go (NonEmptyArray.toArray args)
      let total = rf.count + ra.count
      guard (total <= maxDup)
      argsNe <- NonEmptyArray.fromArray ra.expr
      pure { count: total, expr: NeutralExpr (App rf.expr argsNe) }
    UncurriedApp fn args -> do
      rf <- go fn
      ra <- combineList go args
      let total = rf.count + ra.count
      guard (total <= maxDup)
      pure { count: total, expr: NeutralExpr (UncurriedApp rf.expr ra.expr) }
    UncurriedEffectApp fn args -> do
      rf <- go fn
      ra <- combineList go args
      let total = rf.count + ra.count
      guard (total <= maxDup)
      pure { count: total, expr: NeutralExpr (UncurriedEffectApp rf.expr ra.expr) }
    Accessor base acc -> do
      rb <- go base
      pure { count: rb.count, expr: NeutralExpr (Accessor rb.expr acc) }
    Update base props -> do
      rb <- go base
      rp <- combineList (\(Prop k v) -> map (\rv -> { count: rv.count, expr: Prop k rv.expr }) (go v)) props
      let total = rb.count + rp.count
      guard (total <= maxDup)
      pure { count: total, expr: NeutralExpr (Update rb.expr rp.expr) }
    CtorSaturated q ct tn cn fields -> do
      rf <- combineList (\(Tuple k v) -> map (\rv -> { count: rv.count, expr: Tuple k rv.expr }) (go v)) fields
      pure { count: rf.count, expr: NeutralExpr (CtorSaturated q ct tn cn rf.expr) }
    PrimOp op -> case op of
      Op1 op1 a -> do
        ra <- go a
        pure { count: ra.count, expr: NeutralExpr (PrimOp (Op1 op1 ra.expr)) }
      Op2 op2 a b -> do
        ra <- go a
        rb <- go b
        let total = ra.count + rb.count
        guard (total <= maxDup)
        pure { count: total, expr: NeutralExpr (PrimOp (Op2 op2 ra.expr rb.expr)) }
    PrimEffect eff -> case eff of
      EffectRefNew a -> map (\r -> { count: r.count, expr: NeutralExpr (PrimEffect (EffectRefNew r.expr)) }) (go a)
      EffectRefRead a -> map (\r -> { count: r.count, expr: NeutralExpr (PrimEffect (EffectRefRead r.expr)) }) (go a)
      EffectRefWrite a b -> do
        ra <- go a
        rb <- go b
        let total = ra.count + rb.count
        guard (total <= maxDup)
        pure { count: total, expr: NeutralExpr (PrimEffect (EffectRefWrite ra.expr rb.expr)) }
    Branch branches def -> do
      rbs <- combineList (\(Pair c b) -> do
        rc <- go c
        rb <- go b
        let t = rc.count + rb.count
        guard (t <= maxDup)
        pure { count: t, expr: Pair rc.expr rb.expr }
      ) (NonEmptyArray.toArray branches)
      rd <- go def
      let total = rbs.count + rd.count
      guard (total <= maxDup)
      bsNe <- NonEmptyArray.fromArray rbs.expr
      pure { count: total, expr: NeutralExpr (Branch bsNe rd.expr) }
    Typed ty inner -> map (\r -> { count: r.count, expr: NeutralExpr (Typed ty r.expr) }) (go inner)
    Syn.TypeApp inner tys -> map (\r -> { count: r.count, expr: NeutralExpr (Syn.TypeApp r.expr tys) }) (go inner)
    EffectDefer inner -> map (\r -> { count: r.count, expr: NeutralExpr (EffectDefer r.expr) }) (go inner)
    EffectPure inner -> map (\r -> { count: r.count, expr: NeutralExpr (EffectPure r.expr) }) (go inner)
    EffectBind mbId lvl v b -> do
      rv <- go v
      let bName = identNameOf mbId lvl
      if bName == joinName then pure { count: rv.count, expr: NeutralExpr (EffectBind mbId lvl rv.expr b) }
      else do
        guard (not (Set.member bName joinFvs && Set.member joinName (freeVariables b)))
        rb <- go b
        let total = rv.count + rb.count
        guard (total <= maxDup)
        pure { count: total, expr: NeutralExpr (EffectBind mbId lvl rv.expr rb.expr) }
    Let mbId lvl v b -> do
      rv <- go v
      let bName = identNameOf mbId lvl
      if bName == joinName then pure { count: rv.count, expr: NeutralExpr (Let mbId lvl rv.expr b) }
      else do
        guard (not (Set.member bName joinFvs && Set.member joinName (freeVariables b)))
        rb <- go b
        let total = rv.count + rb.count
        guard (total <= maxDup)
        pure { count: total, expr: NeutralExpr (Let mbId lvl rv.expr rb.expr) }
    LetRec lvl binds b ->
      let names = map (\(Tuple (Ident n) _) -> sanitizeIdent n) (NonEmptyArray.toArray binds)
      in if Array.elem joinName names then Just { count: 0, expr: e }
         else if Array.any (\n -> Set.member n joinFvs) names && Set.member joinName (freeVariables e) then Nothing
         else do
           rbs <- combineList (\(Tuple i v) -> map (\rv -> { count: rv.count, expr: Tuple i rv.expr }) (go v)) (NonEmptyArray.toArray binds)
           rb <- go b
           let total = rbs.count + rb.count
           guard (total <= maxDup)
           bsNe <- NonEmptyArray.fromArray rbs.expr
           pure { count: total, expr: NeutralExpr (LetRec lvl bsNe rb.expr) }
    Abs params b ->
      let names = map (\(Tuple mbId lvl) -> identNameOf mbId lvl) (NonEmptyArray.toArray params)
      in if Array.elem joinName names then Just { count: 0, expr: e }
         else if Array.any (\n -> Set.member n joinFvs) names && Set.member joinName (freeVariables b) then Nothing
         else map (\r -> { count: r.count, expr: NeutralExpr (Abs params r.expr) }) (go b)
    UncurriedAbs params b ->
      let names = map (\(Tuple mbId lvl) -> identNameOf mbId lvl) params
      in if Array.elem joinName names then Just { count: 0, expr: e }
         else if Array.any (\n -> Set.member n joinFvs) names && Set.member joinName (freeVariables b) then Nothing
         else map (\r -> { count: r.count, expr: NeutralExpr (UncurriedAbs params r.expr) }) (go b)
    UncurriedEffectAbs params b ->
      let names = map (\(Tuple mbId lvl) -> identNameOf mbId lvl) params
      in if Array.elem joinName names then Just { count: 0, expr: e }
         else if Array.any (\n -> Set.member n joinFvs) names && Set.member joinName (freeVariables b) then Nothing
         else map (\r -> { count: r.count, expr: NeutralExpr (UncurriedEffectAbs params r.expr) }) (go b)

extractDirectAbsParams :: Int -> NeutralExpr -> Maybe (Tuple (Array String) NeutralExpr)
extractDirectAbsParams 0 expr = Just (Tuple [] expr)
extractDirectAbsParams n (NeutralExpr (Typed _ expr)) = extractDirectAbsParams n expr
extractDirectAbsParams n (NeutralExpr (Syn.TypeApp expr _)) = extractDirectAbsParams n expr
extractDirectAbsParams n (NeutralExpr (Abs params body)) =
  let pNames = map (\(Tuple mbId lvl) -> case mbId of
        Just (Ident x) -> sanitizeIdent x
        Nothing -> "lvl_" <> show (unwrap lvl)) (NonEmptyArray.toArray params)
      len = Array.length pNames
  in if n >= len then
       map (\(Tuple rest inner) -> Tuple (pNames <> rest) inner) (extractDirectAbsParams (n - len) body)
     else Nothing
extractDirectAbsParams n (NeutralExpr (UncurriedAbs params body)) =
  let pNames = map (\(Tuple mbId lvl) -> case mbId of
        Just (Ident x) -> sanitizeIdent x
        Nothing -> "lvl_" <> show (unwrap lvl)) params
      len = Array.length pNames
  in if n >= len then
       map (\(Tuple rest inner) -> Tuple (pNames <> rest) inner) (extractDirectAbsParams (n - len) body)
     else Nothing
extractDirectAbsParams _ _ = Nothing

classifyOrderingTag :: NeutralExpr -> Maybe String
classifyOrderingTag expr = case stripCodegenWrappers expr of
  NeutralExpr (CtorSaturated _ _ (ProperName "Ordering") (Ident tag) []) -> Just tag
  NeutralExpr (Var (Qualified (Just (ModuleName "Data.Ordering")) (Ident tag)))
    | tag == "LT" || tag == "EQ" || tag == "GT" -> Just tag
  _ -> Nothing

classifySortOrdDict :: String -> NeutralExpr -> Maybe SortOrdKind
classifySortOrdDict currentMod dict = case directCallName currentMod dict of
  Just "Data_Ord_ordInt" -> Just SortIntAsc
  Just "Data_Ord_ordString" -> Just SortStrAsc
  Just "Data_Ord_ordNumber" -> Just SortNumAsc
  _ -> Nothing

classifySortCompareFn :: String -> NeutralExpr -> Maybe SortOrdKind
classifySortCompareFn currentMod fn = case stripCodegenWrappers fn of
  NeutralExpr (Accessor dict (GetProp "compare")) -> classifySortOrdDict currentMod dict
  NeutralExpr (App f args) -> case directCallName currentMod f, NonEmptyArray.toArray args of
    Just "Data_Ord_ordIntImpl", [ lt, eq, gt ] -> case classifyOrderingTag lt, classifyOrderingTag eq, classifyOrderingTag gt of
      Just "LT", Just "EQ", Just "GT" -> Just SortIntAsc
      Just "GT", Just "EQ", Just "LT" -> Just SortIntDesc
      _, _, _ -> Nothing
    Just "Data_Ord_ordStringImpl", [ lt, eq, gt ] -> case classifyOrderingTag lt, classifyOrderingTag eq, classifyOrderingTag gt of
      Just "LT", Just "EQ", Just "GT" -> Just SortStrAsc
      _, _, _ -> Nothing
    Just "Data_Ord_ordNumberImpl", [ lt, eq, gt ] -> case classifyOrderingTag lt, classifyOrderingTag eq, classifyOrderingTag gt of
      Just "LT", Just "EQ", Just "GT" -> Just SortNumAsc
      _, _, _ -> Nothing
    _, _ -> Nothing
  _ -> Nothing

extractSortByKeyFn
  :: String
  -> NeutralExpr
  -> Maybe { ordKind :: SortOrdKind, keyFn :: Maybe NeutralExpr }
extractSortByKeyFn currentMod cmp =
  let
    binderName (Tuple mbId lvl) = case mbId of
      Just (Ident s) -> sanitizeIdent s
      Nothing -> "lvl_" <> show (unwrap lvl)
    extractAbs2 e = case stripCodegenWrappers e of
      NeutralExpr (Abs bs body) -> case NonEmptyArray.toArray bs of
        [ b0, b1 ] -> Just { b0, b1, body }
        [ b0 ] -> case stripCodegenWrappers body of
          NeutralExpr (Abs bs2 body2) -> case NonEmptyArray.toArray bs2 of
            [ b1 ] -> Just { b0, b1, body: body2 }
            _ -> Nothing
          _ -> Nothing
        _ -> Nothing
      NeutralExpr (UncurriedAbs bs body) -> case bs of
        [ b0, b1 ] -> Just { b0, b1, body }
        _ -> Nothing
      _ -> Nothing
    extractCmpArgTy (NeutralExpr (Typed t inner)) = case unwrapType t of
      Func ts _ | Just t0 <- Array.index ts 0, unwrapType t0 /= Any -> Just t0
      _ -> extractCmpArgTy inner
    extractCmpArgTy (NeutralExpr (Syn.TypeApp inner _)) = extractCmpArgTy inner
    extractCmpArgTy _ = Nothing
    matchOrdApp body = case stripCodegenWrappers body of
      NeutralExpr (App f args) -> case NonEmptyArray.toArray args of
        [ a, b ] | Just ok <- classifySortCompareFn currentMod f -> Just { ok, a, b }
        [ ordDict, a, b ]
          | directCallName currentMod f == Just "Data_Ord_compare"
          , Just ok <- classifySortOrdDict currentMod ordDict -> Just { ok, a, b }
        [ lt, eq, gt, a, b ]
          | Just ok <- classifySortCompareFn currentMod (NeutralExpr (App f (NonEmptyArray.cons' lt [ eq, gt ]))) ->
              Just { ok, a, b }
        _ -> Nothing
      NeutralExpr (UncurriedApp f args) -> case args of
        [ a, b ] | Just ok <- classifySortCompareFn currentMod f -> Just { ok, a, b }
        [ ordDict, a, b ]
          | directCallName currentMod f == Just "Data_Ord_compare"
          , Just ok <- classifySortOrdDict currentMod ordDict -> Just { ok, a, b }
        [ lt, eq, gt, a, b ]
          | Just ok <- classifySortCompareFn currentMod (NeutralExpr (App f (NonEmptyArray.cons' lt [ eq, gt ]))) ->
              Just { ok, a, b }
        _ -> Nothing
      _ -> Nothing
    isPureKeyProj e = case stripCodegenWrappers e of
      NeutralExpr (Local _ _) -> true
      NeutralExpr (Lit (LitInt _)) -> true
      NeutralExpr (Lit (LitNumber _)) -> true
      NeutralExpr (Lit (LitBoolean _)) -> true
      NeutralExpr (Lit (LitChar _)) -> true
      NeutralExpr (Lit (LitString _)) -> true
      NeutralExpr (Accessor base (GetProp _)) -> isPureKeyProj base
      NeutralExpr (Accessor base (GetCtorField _ _ _ _ _ _)) -> isPureKeyProj base
      NeutralExpr (PrimOp (Op1 _ a)) -> isPureKeyProj a
      NeutralExpr (PrimOp (Op2 _ a b)) -> isPureKeyProj a && isPureKeyProj b
      NeutralExpr (App f as) ->
        case directCallName currentMod f of
          Just "Data_Array_length" -> Array.all isPureKeyProj (NonEmptyArray.toArray as)
          Just "Data_String_CodeUnits_length" -> Array.all isPureKeyProj (NonEmptyArray.toArray as)
          Just "Data_Int_toNumber" -> Array.all isPureKeyProj (NonEmptyArray.toArray as)
          Just "Data_Char_toCharCode" -> Array.all isPureKeyProj (NonEmptyArray.toArray as)
          _ -> false
      _ -> false
    alphaEqSwap pA pB eA eB = case stripCodegenWrappers eA, stripCodegenWrappers eB of
      NeutralExpr (Local idA lvlA), NeutralExpr (Local idB lvlB) ->
        let nA = binderName (Tuple idA lvlA)
            nB = binderName (Tuple idB lvlB)
        in if nA == pA then nB == pB else nA /= pB && nA == nB
      NeutralExpr (Lit (LitInt x)), NeutralExpr (Lit (LitInt y)) -> x == y
      NeutralExpr (Lit (LitNumber x)), NeutralExpr (Lit (LitNumber y)) -> x == y
      NeutralExpr (Lit (LitBoolean x)), NeutralExpr (Lit (LitBoolean y)) -> x == y
      NeutralExpr (Lit (LitChar x)), NeutralExpr (Lit (LitChar y)) -> x == y
      NeutralExpr (Lit (LitString x)), NeutralExpr (Lit (LitString y)) -> x == y
      NeutralExpr (Accessor bA (GetProp kA)), NeutralExpr (Accessor bB (GetProp kB)) ->
        kA == kB && alphaEqSwap pA pB bA bB
      NeutralExpr (Accessor bA (GetCtorField _ _ (ProperName tA) (Ident cA) _ iA)), NeutralExpr (Accessor bB (GetCtorField _ _ (ProperName tB) (Ident cB) _ iB)) ->
        tA == tB && cA == cB && iA == iB && alphaEqSwap pA pB bA bB
      NeutralExpr (PrimOp (Op1 opA xA)), NeutralExpr (PrimOp (Op1 opB xB)) ->
        opA == opB && alphaEqSwap pA pB xA xB
      NeutralExpr (PrimOp (Op2 opA xA yA)), NeutralExpr (PrimOp (Op2 opB xB yB)) ->
        opA == opB && alphaEqSwap pA pB xA xB && alphaEqSwap pA pB yA yB
      NeutralExpr (App fA asA), NeutralExpr (App fB asB) ->
        directCallName currentMod fA == directCallName currentMod fB
          && NonEmptyArray.length asA == NonEmptyArray.length asB
          && Array.all (\(Tuple x y) -> alphaEqSwap pA pB x y) (Array.zip (NonEmptyArray.toArray asA) (NonEmptyArray.toArray asB))
      _, _ -> false
    mkTypedKeyFn binder expr =
      let rawFn = NeutralExpr (Abs (NonEmptyArray.singleton binder) expr)
      in case extractCmpArgTy cmp of
        Just t0 -> NeutralExpr (Typed (Func [ t0 ] Any) rawFn)
        Nothing -> rawFn
  in do
    { b0, b1, body } <- extractAbs2 cmp
    let p0 = binderName b0
        p1 = binderName b1
    guard (p0 /= "_" && p1 /= "_" && p0 /= p1)
    { ok, a, b } <- matchOrdApp body
    if not (Set.member p1 (freeVariables a)) && isPureKeyProj a && alphaEqSwap p0 p1 a b then
      if localVarName a == Just p0 then Just { ordKind: ok, keyFn: Nothing }
      else Just { ordKind: ok, keyFn: Just (mkTypedKeyFn b0 a) }
    else if not (Set.member p0 (freeVariables a)) && isPureKeyProj a && alphaEqSwap p1 p0 a b then
      case ok of
        SortIntAsc ->
          if localVarName a == Just p1 then Just { ordKind: SortIntDesc, keyFn: Nothing }
          else Just { ordKind: SortIntDesc, keyFn: Just (mkTypedKeyFn b1 a) }
        SortIntDesc ->
          if localVarName a == Just p1 then Just { ordKind: SortIntAsc, keyFn: Nothing }
          else Just { ordKind: SortIntAsc, keyFn: Just (mkTypedKeyFn b1 a) }
        _ -> Nothing
    else Nothing

classifyEqElemDict :: String -> NeutralExpr -> Maybe EqElemKind
classifyEqElemDict currentMod dict = case directCallName currentMod dict of
  Just "Data_Eq_eqInt" -> Just EqInt
  Just "Data_Eq_eqString" -> Just EqString
  Just "Data_Eq_eqNumber" -> Just EqNumber
  Just "Data_Eq_eqBoolean" -> Just EqBool
  Just "Data_Eq_eqChar" -> Just EqChar
  _ -> Nothing

classifyEqElemFn :: String -> NeutralExpr -> Maybe EqElemKind
classifyEqElemFn currentMod fn = case stripCodegenWrappers fn of
  NeutralExpr (Accessor dict (GetProp "eq")) -> classifyEqElemDict currentMod dict
  _ -> case directCallName currentMod fn of
    Just "Data_Eq_eqIntImpl" -> Just EqInt
    Just "Data_Eq_eqStringImpl" -> Just EqString
    Just "Data_Eq_eqNumberImpl" -> Just EqNumber
    Just "Data_Eq_eqBooleanImpl" -> Just EqBool
    Just "Data_Eq_eqCharImpl" -> Just EqChar
    _ -> Nothing

arrayIntrinsicCall :: String -> Boolean -> NeutralExpr -> Array NeutralExpr -> Maybe ArrayIntrinsic
arrayIntrinsicCall currentMod inEffectBlock fn args =
  let
    appKind dict = case directCallName currentMod dict of
      Just "Data_Maybe_applicativeMaybe" -> Just ArrayMonadMaybe
      Just "Data_Either_applicativeEither" -> Just ArrayMonadEither
      Just "Effect_applicativeEffect" | inEffectBlock -> Just ArrayMonadEffect
      _ -> Nothing
    monadKind dict = case directCallName currentMod dict of
      Just "Data_Maybe_monadMaybe" -> Just ArrayMonadMaybe
      Just "Data_Either_monadEither" -> Just ArrayMonadEither
      Just "Effect_monadEffect" | inEffectBlock -> Just ArrayMonadEffect
      Just "Control_Monad_ST_Internal_monadST" | inEffectBlock -> Just ArrayMonadEffect
      _ -> Nothing
  in case stripCodegenWrappers fn, args of
    NeutralExpr (Accessor innerEq (GetProp "eq")), [ xs, ys ]
      | NeutralExpr (App eqArrFn eqArrArgs) <- stripCodegenWrappers innerEq
      , directCallName currentMod eqArrFn == Just "Data_Eq_eqArray"
      , [ elemDict ] <- NonEmptyArray.toArray eqArrArgs
      , Just elemKind <- classifyEqElemDict currentMod elemDict ->
          Just (EqArray { elemKind, xs, ys })
    _, [ eqFn, xs, ys ]
      | directCallName currentMod fn == Just "Data_Eq_eqArrayImpl"
      , Just elemKind <- classifyEqElemFn currentMod eqFn ->
          Just (EqArray { elemKind, xs, ys })
    _, [ f, arr ]
      | directCallName currentMod fn == Just "Data_Functor_arrayMap"
      , isJust (extractDirectAbsParams 1 f) ->
          Just (MapArray { withIndex: false, fn: f, arr })
    _, [ f, arr ]
      | directCallName currentMod fn == Just "Data_FunctorWithIndex_mapWithIndexArray"
      , isJust (extractDirectAbsParams 2 f) ->
          Just (MapArray { withIndex: true, fn: f, arr })
    _, [ pred, arr ]
      | (directCallName currentMod fn == Just "Data_Array_filterImpl" || directCallName currentMod fn == Just "Data_Array_filter")
      , isJust (extractDirectAbsParams 1 pred) ->
          Just (FilterArray { pred, arr })
    _, [ f, arr ]
      | directCallName currentMod fn == Just "Data_Array_mapMaybe"
      , isJust (extractDirectAbsParams 1 f) ->
          Just (MapMaybeArray { fn: f, arr })
    _, [ arr, f ]
      | directCallName currentMod fn == Just "Control_Bind_arrayBind"
      , isJust (extractDirectAbsParams 1 f) ->
          Just (ArrayBindArray { fn: f, arr })
    _, [ f, arr ]
      | directCallName currentMod fn == Just "Data_Array_concatMap"
      , isJust (extractDirectAbsParams 1 f) ->
          Just (ArrayBindArray { fn: f, arr })
    _, [ bindDict, arr, f ]
      | directCallName currentMod fn == Just "Control_Bind_bind"
      , directCallName currentMod bindDict == Just "Control_Bind_bindArray"
      , isJust (extractDirectAbsParams 1 f) ->
          Just (ArrayBindArray { fn: f, arr })
    NeutralExpr (Accessor bindDict (GetProp "bind")), [ arr, f ]
      | directCallName currentMod bindDict == Just "Control_Bind_bindArray"
      , isJust (extractDirectAbsParams 1 f) ->
          Just (ArrayBindArray { fn: f, arr })
    _, [ pred, arr ]
      | (directCallName currentMod fn == Just "Data_Array_partitionImpl" || directCallName currentMod fn == Just "Data_Array_partition")
      , isJust (extractDirectAbsParams 1 pred) ->
          Just (PartitionArray { pred, arr })
    _, [ pred, arr ]
      | directCallName currentMod fn == Just "Data_Array_span"
      , isJust (extractDirectAbsParams 1 pred) ->
          Just (SpanArray { pred, arr })
    _, [ f, xs, ys ]
      | (directCallName currentMod fn == Just "Data_Array_zipWithImpl" || directCallName currentMod fn == Just "Data_Array_zipWith")
      , isJust (extractDirectAbsParams 2 f) ->
          Just (ZipWithArray { fn: f, xs, ys })
    _, [ arr, item ]
      | directCallName currentMod fn == Just "Data_Array_snoc" ->
          Just (SnocArray { arr, item })
    _, [ ordDict, arr ]
      | directCallName currentMod fn == Just "Data_Array_nub"
      , Just ordKind <- classifySortOrdDict currentMod ordDict ->
          Just (NubArray { ordKind, arr })
    _, [ cmp, arr ]
      | directCallName currentMod fn == Just "Data_Array_nubBy"
      , Just ordKind <- classifySortCompareFn currentMod cmp ->
          Just (NubArray { ordKind, arr })
    _, [ foldDict, arr ]
      | directCallName currentMod fn == Just "Data_Array_fromFoldable"
      , directCallName currentMod foldDict == Just "Data_Foldable_foldableArray" ->
          Just (FromFoldableIdentityArray arr)
    _, [ foldDict, mp ]
      | directCallName currentMod fn == Just "Data_Array_fromFoldable"
      , directCallName currentMod foldDict == Just "Data_Map_Internal_foldableMap" ->
          Just (FromFoldableMapValuesArray mp)
    _, [ foldrFn, mp ]
      | directCallName currentMod fn == Just "Data_Array_fromFoldableImpl"
      , NeutralExpr (Accessor foldDict (GetProp "foldr")) <- stripCodegenWrappers foldrFn
      , directCallName currentMod foldDict == Just "Data_Map_Internal_foldableMap" ->
          Just (FromFoldableMapValuesArray mp)
    _, [ isNothingFn, _, _, _, step, init ]
      | directCallName currentMod fn == Just "Data_Unfoldable_unfoldrArrayImpl"
      , directCallName currentMod isNothingFn == Just "Data_Maybe_isNothing"
      , isJust (extractDirectAbsParams 1 step) ->
          Just (UnfoldrArray { step, init })
    NeutralExpr (Accessor dict (GetProp "unfoldr")), [ step, init ]
      | directCallName currentMod dict == Just "Data_Unfoldable_unfoldableArray"
      , isJust (extractDirectAbsParams 1 step) ->
          Just (UnfoldrArray { step, init })
    _, [ dict, step, init ]
      | directCallName currentMod fn == Just "Data_Unfoldable_unfoldr"
      , directCallName currentMod dict == Just "Data_Unfoldable_unfoldableArray"
      , isJust (extractDirectAbsParams 1 step) ->
          Just (UnfoldrArray { step, init })
    NeutralExpr (Accessor dict (GetProp "traverse")), [ appDict, f, arr ]
      | directCallName currentMod dict == Just "Data_Traversable_traversableArray"
      , Just kind <- appKind appDict ->
          Just (TraverseArray { kind, withIndex: false, fn: f, arr })
    NeutralExpr (Accessor dict (GetProp "traverseWithIndex")), [ appDict, f, arr ]
      | directCallName currentMod dict == Just "Data_TraversableWithIndex_traversableWithIndexArray"
      , Just kind <- appKind appDict ->
          Just (TraverseArray { kind, withIndex: true, fn: f, arr })
    _, [ enumDict, unfoldDict, lo, hi ]
      | directCallName currentMod fn == Just "Data_Enum_enumFromTo"
      , directCallName currentMod enumDict == Just "Data_Enum_enumInt"
      , directCallName currentMod unfoldDict == Just "Data_Unfoldable1_unfoldable1Array" ->
          Just (EnumFromToIntArray lo hi)
    _, [ xs ]
      | directCallName currentMod fn == Just "Data_Array_unzip" ->
          Just (UnzipArray xs)
    _, [ travDict, appDict, f, arr ]
      | directCallName currentMod fn == Just "Data_Traversable_traverse"
      , directCallName currentMod travDict == Just "Data_Traversable_traversableArray"
      , Just kind <- appKind appDict ->
          Just (TraverseArray { kind, withIndex: false, fn: f, arr })
    _, [ travDict, appDict, f, arr ]
      | (directCallName currentMod fn == Just "Data_TraversableWithIndex_traverseWithIndex"
          || directCallName currentMod fn == Just "Data_TraversableWithIndex_traverseWithIndexDefault")
      , directCallName currentMod travDict == Just "Data_TraversableWithIndex_traversableWithIndexArray"
      , Just kind <- appKind appDict ->
          Just (TraverseArray { kind, withIndex: true, fn: f, arr })
    NeutralExpr (Accessor dict (GetProp "foldlWithIndex")), [ f, init, arr ]
      | directCallName currentMod dict == Just "Data_FoldableWithIndex_foldableWithIndexArray" ->
          Just (FoldWithIndexArray { isRight: false, fn: f, init, arr })
    NeutralExpr (Accessor dict (GetProp "foldrWithIndex")), [ f, init, arr ]
      | directCallName currentMod dict == Just "Data_FoldableWithIndex_foldableWithIndexArray" ->
          Just (FoldWithIndexArray { isRight: true, fn: f, init, arr })
    _, [ foldDict, f, init, arr ]
      | directCallName currentMod fn == Just "Data_FoldableWithIndex_foldlWithIndex"
      , directCallName currentMod foldDict == Just "Data_FoldableWithIndex_foldableWithIndexArray" ->
          Just (FoldWithIndexArray { isRight: false, fn: f, init, arr })
    _, [ foldDict, f, init, arr ]
      | directCallName currentMod fn == Just "Data_FoldableWithIndex_foldrWithIndex"
      , directCallName currentMod foldDict == Just "Data_FoldableWithIndex_foldableWithIndexArray" ->
          Just (FoldWithIndexArray { isRight: true, fn: f, init, arr })
    NeutralExpr (Accessor dict (GetProp "foldlWithIndex")), [ f, init ]
      | directCallName currentMod dict == Just "Data_FoldableWithIndex_foldableWithIndexArray" ->
          Just (FoldWithIndexArrayPartial { isRight: false, fn: f, init })
    NeutralExpr (Accessor dict (GetProp "foldrWithIndex")), [ f, init ]
      | directCallName currentMod dict == Just "Data_FoldableWithIndex_foldableWithIndexArray" ->
          Just (FoldWithIndexArrayPartial { isRight: true, fn: f, init })
    _, [ foldDict, f, init ]
      | directCallName currentMod fn == Just "Data_FoldableWithIndex_foldlWithIndex"
      , directCallName currentMod foldDict == Just "Data_FoldableWithIndex_foldableWithIndexArray" ->
          Just (FoldWithIndexArrayPartial { isRight: false, fn: f, init })
    _, [ foldDict, f, init ]
      | directCallName currentMod fn == Just "Data_FoldableWithIndex_foldrWithIndex"
      , directCallName currentMod foldDict == Just "Data_FoldableWithIndex_foldableWithIndexArray" ->
          Just (FoldWithIndexArrayPartial { isRight: true, fn: f, init })
    _, [ f, init, arr ]
      | directCallName currentMod fn == Just "Data_Foldable_foldlArray"
      , isJust (extractFoldStep2 f) ->
          Just (FoldArray { isRight: false, fn: f, init, arr })
    _, [ f, init, arr ]
      | directCallName currentMod fn == Just "Data_Foldable_foldrArray"
      , isJust (extractFoldStep2 f) ->
          Just (FoldArray { isRight: true, fn: f, init, arr })
    NeutralExpr (Accessor foldDict (GetProp "foldMap")), [ monDict, f, arr ]
      | directCallName currentMod foldDict == Just "Data_Foldable_foldableArray"
      , directCallName currentMod monDict == Just "Data_Monoid_monoidString" ->
          Just (FoldMapStringArray { fn: f, arr })
    _, [ foldDict, monDict, f, arr ]
      | (directCallName currentMod fn == Just "Data_Foldable_foldMap"
          || directCallName currentMod fn == Just "Data_Foldable_foldMapDefaultR"
          || directCallName currentMod fn == Just "Data_Foldable_foldMapDefaultL")
      , directCallName currentMod foldDict == Just "Data_Foldable_foldableArray"
      , directCallName currentMod monDict == Just "Data_Monoid_monoidString" ->
          Just (FoldMapStringArray { fn: f, arr })
    _, [ foldDict, monDict, f, init, arr ]
      | directCallName currentMod fn == Just "Data_Foldable_foldM"
      , directCallName currentMod foldDict == Just "Data_Foldable_foldableArray"
      , Just kind <- monadKind monDict ->
          Just (FoldMArray { kind, fn: f, init, arr })
    _, [ cmp, arr ]
      | directCallName currentMod fn == Just "Data_Array_sortBy" ->
          case classifySortCompareFn currentMod cmp of
            Just ok -> Just (SortArray { isST: false, ordKind: Just ok, cmp: Just cmp, ordDict: Nothing, arr })
            Nothing -> case extractSortByKeyFn currentMod cmp of
              Just { ordKind: ok, keyFn: Just kf } ->
                Just (SortWithArray { isST: false, ordKind: Just ok, ordDict: cmp, keyFn: kf, arr })
              Just { ordKind: ok, keyFn: Nothing } ->
                Just (SortArray { isST: false, ordKind: Just ok, cmp: Just cmp, ordDict: Nothing, arr })
              Nothing ->
                Just (SortArray { isST: false, ordKind: Nothing, cmp: Just cmp, ordDict: Nothing, arr })
    _, [ ordDict, arr ]
      | directCallName currentMod fn == Just "Data_Array_sort" ->
          Just (SortArray { isST: false, ordKind: classifySortOrdDict currentMod ordDict, cmp: Nothing, ordDict: Just ordDict, arr })
    _, [ ordDict, keyFn, arr ]
      | directCallName currentMod fn == Just "Data_Array_sortWith" ->
          Just (SortWithArray { isST: false, ordKind: classifySortOrdDict currentMod ordDict, ordDict, keyFn, arr })
    _, [ cmp, arr ]
      | inEffectBlock
      , directCallName currentMod fn == Just "Data_Array_ST_sortBy" ->
          case classifySortCompareFn currentMod cmp of
            Just ok -> Just (SortArray { isST: true, ordKind: Just ok, cmp: Just cmp, ordDict: Nothing, arr })
            Nothing -> case extractSortByKeyFn currentMod cmp of
              Just { ordKind: ok, keyFn: Just kf } ->
                Just (SortWithArray { isST: true, ordKind: Just ok, ordDict: cmp, keyFn: kf, arr })
              Just { ordKind: ok, keyFn: Nothing } ->
                Just (SortArray { isST: true, ordKind: Just ok, cmp: Just cmp, ordDict: Nothing, arr })
              Nothing ->
                Just (SortArray { isST: true, ordKind: Nothing, cmp: Just cmp, ordDict: Nothing, arr })
    _, [ ordDict, arr ]
      | inEffectBlock
      , directCallName currentMod fn == Just "Data_Array_ST_sort" ->
          Just (SortArray { isST: true, ordKind: classifySortOrdDict currentMod ordDict, cmp: Nothing, ordDict: Just ordDict, arr })
    _, [ ordDict, keyFn, arr ]
      | inEffectBlock
      , directCallName currentMod fn == Just "Data_Array_ST_sortWith" ->
          Just (SortWithArray { isST: true, ordKind: classifySortOrdDict currentMod ordDict, ordDict, keyFn, arr })
    _, _ -> Nothing

localVarName :: NeutralExpr -> Maybe String
localVarName expr = case stripCodegenWrappers expr of
  NeutralExpr (Local (Just (Ident nm)) _) -> Just (sanitizeIdent nm)
  NeutralExpr (Local Nothing lvl) -> Just ("lvl_" <> show (unwrap lvl))
  _ -> Nothing

extractFoldStep2 :: NeutralExpr -> Maybe (Tuple (Array String) NeutralExpr)
extractFoldStep2 fExpr = case extractAbsParams 2 fExpr of
  Just res -> Just res
  Nothing -> case extractAbsParams 1 fExpr of
    Just (Tuple [ p0 ] body) -> case stripCodegenWrappers body of
      NeutralExpr (App g args) ->
        let eta = NeutralExpr (Local (Just (Ident "__fl_eta_1")) (Level (-1)))
        in Just (Tuple [ p0, "__fl_eta_1" ] (NeutralExpr (App g (NonEmptyArray.snoc args eta))))
      _ -> Nothing
    _ -> case stripCodegenWrappers fExpr of
      NeutralExpr (Var (Qualified mbMod (Ident nm))) ->
        let eta0 = NeutralExpr (Local (Just (Ident "__fl_eta_0")) (Level (-1)))
            eta1 = NeutralExpr (Local (Just (Ident "__fl_eta_1")) (Level (-1)))
            primBody = case mbMod, nm of
              Just (ModuleName "Data.Semiring"), "intAdd" -> Just (NeutralExpr (PrimOp (Op2 (OpIntNum OpAdd) eta0 eta1)))
              Just (ModuleName "Data.Semiring"), "intMul" -> Just (NeutralExpr (PrimOp (Op2 (OpIntNum OpMultiply) eta0 eta1)))
              Just (ModuleName "Data.Ring"), "intSub" -> Just (NeutralExpr (PrimOp (Op2 (OpIntNum OpSubtract) eta0 eta1)))
              Just (ModuleName "Data.Semiring"), "numAdd" -> Just (NeutralExpr (PrimOp (Op2 (OpNumberNum OpAdd) eta0 eta1)))
              Just (ModuleName "Data.Semiring"), "numMul" -> Just (NeutralExpr (PrimOp (Op2 (OpNumberNum OpMultiply) eta0 eta1)))
              Just (ModuleName "Data.Ring"), "numSub" -> Just (NeutralExpr (PrimOp (Op2 (OpNumberNum OpSubtract) eta0 eta1)))
              Just (ModuleName "Data.Semigroup"), "concatString" -> Just (NeutralExpr (PrimOp (Op2 OpStringAppend eta0 eta1)))
              Just (ModuleName "Data.HeytingAlgebra"), "boolConj" -> Just (NeutralExpr (PrimOp (Op2 OpBooleanAnd eta0 eta1)))
              Just (ModuleName "Data.HeytingAlgebra"), "boolDisj" -> Just (NeutralExpr (PrimOp (Op2 OpBooleanOr eta0 eta1)))
              _, _ -> Nothing
        in Just (Tuple [ "__fl_eta_0", "__fl_eta_1" ] (fromMaybe (NeutralExpr (App fExpr (NonEmptyArray.cons' eta0 [ eta1 ]))) primBody))
      _ -> Nothing

freeVariables :: NeutralExpr -> Set String
freeVariables (NeutralExpr expr) = case expr of
  Syn.TypeApp a _ -> freeVariables a
  -- Globals do not participate in lexical liveness or closure captures.
  Var _ -> Set.empty
  Local mbId lvl -> Set.singleton (case mbId of
      Just (Ident nameRaw) -> sanitizeIdent nameRaw
      Nothing -> "lvl_" <> show (unwrap lvl))
  App fn args -> 
    Array.foldl (\acc a -> Set.union acc (freeVariables a)) (freeVariables fn) (NonEmptyArray.toArray args)
  Let mbId lvl val body ->
    let name = case mbId of
          Just (Ident i) -> sanitizeIdent i
          Nothing -> "lvl_" <> show (unwrap lvl)
    in Set.union (freeVariables val) (Set.delete name (freeVariables body))
  Typed _ inner -> freeVariables inner
  Update base props ->
    Array.foldl (\acc (Prop _ v) -> Set.union acc (freeVariables v)) (freeVariables base) props
  Branch branches def ->
    let branchVars = Array.foldl (\acc (Pair cond body) -> Set.union acc (Set.union (freeVariables cond) (freeVariables body))) Set.empty (NonEmptyArray.toArray branches)
    in Set.union branchVars (freeVariables def)
  PrimOp (Op1 _ a) -> freeVariables a
  PrimOp (Op2 _ a b) -> Set.union (freeVariables a) (freeVariables b)
  PrimEffect operation -> foldMap freeVariables operation
  Accessor base _ -> freeVariables base
  EffectBind mbIdent lvl val body ->
    let name = case mbIdent of
          Just (Ident i) -> sanitizeIdent i
          Nothing -> "lvl_" <> show (unwrap lvl)
        bodyVars = Set.delete name (freeVariables body)
    in Set.union (freeVariables val) bodyVars
  EffectPure val -> freeVariables val
  LetRec _ binds body ->
    let bindsVars = Array.foldl (\acc (Tuple (Ident n) _) -> Set.insert (sanitizeIdent n) acc) Set.empty (NonEmptyArray.toArray binds)
        allValsVars = Array.foldl (\acc (Tuple _ v) -> Set.union acc (freeVariables v)) Set.empty (NonEmptyArray.toArray binds)
    in Set.difference (Set.union allValsVars (freeVariables body)) bindsVars
  Abs params body ->
    let paramsVars = Array.foldl (\acc (Tuple mbId lvl) -> case mbId of
          Just (Ident n) -> Set.insert (sanitizeIdent n) acc
          Nothing -> Set.insert ("lvl_" <> show (unwrap lvl)) acc) Set.empty (NonEmptyArray.toArray params)
    in Set.difference (freeVariables body) paramsVars
  UncurriedAbs params body ->
    let paramsVars = Array.foldl (\acc (Tuple mbId lvl) -> case mbId of
          Just (Ident n) -> Set.insert (sanitizeIdent n) acc
          Nothing -> Set.insert ("lvl_" <> show (unwrap lvl)) acc) Set.empty params
    in Set.difference (freeVariables body) paramsVars
  UncurriedEffectAbs params body ->
    let paramsVars = Array.foldl (\acc (Tuple mbId lvl) -> case mbId of
          Just (Ident n) -> Set.insert (sanitizeIdent n) acc
          Nothing -> Set.insert ("lvl_" <> show (unwrap lvl)) acc) Set.empty params
    in Set.difference (freeVariables body) paramsVars
  UncurriedApp fn args ->
    Array.foldl (\acc a -> Set.union acc (freeVariables a)) (freeVariables fn) args
  UncurriedEffectApp fn args ->
    Array.foldl (\acc a -> Set.union acc (freeVariables a)) (freeVariables fn) args
  Fail _ -> Set.empty
  EffectDefer inner -> freeVariables inner
  Lit (LitArray arr) -> Array.foldl (\acc a -> Set.union acc (freeVariables a)) Set.empty arr
  Lit (LitRecord props) -> Array.foldl (\acc (Prop _ v) -> Set.union acc (freeVariables v)) Set.empty props
  CtorSaturated _ _ _ _ fields -> Array.foldl (\acc (Tuple _ v) -> Set.union acc (freeVariables v)) Set.empty fields
  _ -> Set.empty

getArity :: ExprType -> Int
getArity (ForAll _ t) = getArity t
getArity (ConstrainedType cs t) = Array.length cs + getArity t
getArity (Func args t) = Array.length args + getArity t
getArity _ = 0

-- A raw field identifier cannot be spliced into Record_* or get_/set_* names.
-- Preserve public/FFI spellings and distinct fields such as match_kw. Raw
-- identifiers are used only at the actual struct field declaration/access.
-- sanitizeIdent already rewrites type, fn, break, mod, as, gen, use, pub, ref,
-- mut, move, let, if and loop to their *_kw names.
rawFieldKeywords :: Set.Set String
rawFieldKeywords = Set.fromFoldable
  [ "abstract", "async", "await", "become", "box", "const", "continue", "do"
  , "dyn", "else", "enum", "extern", "false", "final", "for", "impl", "in"
  , "macro", "match", "override", "priv", "return", "static", "struct"
  , "trait", "true", "try", "typeof", "unsafe", "unsized", "virtual"
  , "where", "while", "yield"
  ]

-- rustc rejects r#self, r#Self, r#super and r#crate, so these labels take the
-- same *_kw suffix as the sanitizeIdent rewrites; fieldRenames disambiguates a
-- literal self_kw twin instead of letting the two share one Rust field.
unrawableFieldKeywords :: Set.Set String
unrawableFieldKeywords = Set.fromFoldable [ "crate", "self", "Self", "super" ]

-- Labels that participate in the Rust field namespace. The CLI unions the
-- record row labels with the class dictionary fields before resolving names.
shapeLabels :: Set.Set String -> Set.Set String
shapeLabels shapes = Set.fromFoldable (Array.filter (not <<< String.null)
  (Array.concatMap (\shape -> String.split (Pattern ",") shape) (Array.fromFoldable shapes)))

-- Compilation-wide label -> Rust spelling. Labels that collide after the
-- per-label rewriting (a keyword and its literal *_kw twin) keep the canonical
-- spelling for the first label in sorted order and take _1, _2, ... after it,
-- so the mapping stays injective and stable across modules.
fieldRenames :: Set.Set String -> Map.Map String String
fieldRenames labels = (Array.foldl assign { renames: Map.empty, used: Set.empty } entries).renames
  where
  entries = Array.sortBy compare (Array.fromFoldable labels)

  assign acc label =
    let candidate = fresh (fieldBasePure label) 0 acc.used
    in { renames: Map.insert label candidate acc.renames, used: Set.insert candidate acc.used }

  fresh candidate suffix used =
    let name = if suffix == 0 then candidate else candidate <> "_" <> show suffix
    in if Set.member name used then fresh candidate (suffix + 1) used else name

-- Composite names (Record_* structs and get_/set_/borrow methods) cannot use
-- raw identifiers, so they read the safe spelling from the rename map.
fieldBase :: Map.Map String String -> String -> String
fieldBase = fieldBaseImpl fieldBaseReference

foreign import fieldBaseImpl
  :: (Map.Map String String -> String -> String)
  -> Map.Map String String -> String -> String

fieldBaseReference :: Map.Map String String -> String -> String
fieldBaseReference renames field = fromMaybe (fieldBasePure field) (Map.lookup field renames)

fieldBasePure :: String -> String
fieldBasePure field
  | Set.member field unrawableFieldKeywords = field <> "_kw"
  | otherwise = case sanitizeIdent field of
      -- Rust identifiers cannot start with a digit, and a lone underscore is
      -- a wildcard, not a name.
      "_" -> "_underscore"
      name | startsWithDigit name -> "_" <> name
      name -> name
  where
  startsWithDigit name = case SCU.charAt 0 name of
    Just c -> c >= '0' && c <= '9'
    Nothing -> false

recordFieldIdent :: Map.Map String String -> String -> String
recordFieldIdent = recordFieldIdentImpl recordFieldIdentReference

foreign import recordFieldIdentImpl
  :: (Map.Map String String -> String -> String)
  -> Map.Map String String -> String -> String

recordFieldIdentReference :: Map.Map String String -> String -> String
recordFieldIdentReference renames field
  | Set.member field rawFieldKeywords = "r#" <> field
  | otherwise = fieldBaseReference renames field

sanitizeIdent :: String -> String
sanitizeIdent s = sanitizeIdentImpl sanitizeIdentPure s

-- Keep the PureScript implementation as the JS reference. Native code can
-- reuse ordinary ASCII identifiers and write escaped names into one buffer.
foreign import sanitizeIdentImpl :: (String -> String) -> String -> String

sanitizeIdentPure :: String -> String
sanitizeIdentPure s =
  let s1 = String.replaceAll (Pattern "'") (Replacement "_prime") s
      s2 = String.replaceAll (Pattern "$") (Replacement "_dollar_") s1
      s3 = String.replaceAll (Pattern "-") (Replacement "_minus_") s2
      -- Anonymous instance dictionaries can contain quoted Symbol literals.
      s4 = String.replaceAll (Pattern "\"") (Replacement "_quote_")
        (String.replaceAll (Pattern ".") (Replacement "_dot_") s3)
      isIdentChar c = (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z') || (c >= '0' && c <= '9') || c == '_'
      escapeChar c = if isIdentChar c then SCU.singleton c else "_u" <> show (toCharCode c) <> "_"
      -- Non-ASCII labels (a record field named with a Unicode symbol, for
      -- instance) are not Rust identifiers; escape every invalid character.
      s5 = String.joinWith "" (map escapeChar (SCU.toCharArray s4))
  in if s5 == "type" then "type_kw" 
     else if s5 == "fn" then "fn_kw" 
     else if s5 == "break" then "break_kw"
     else if s5 == "mod" then "mod_kw"
     else if s5 == "as" then "as_kw"
     else if s5 == "gen" then "gen_kw"
     else if s5 == "use" then "use_kw"
     else if s5 == "pub" then "pub_kw"
     else if s5 == "ref" then "ref_kw"
     else if s5 == "mut" then "mut_kw"
     else if s5 == "move" then "move_kw"
     else if s5 == "let" then "let_kw"
     else if s5 == "if" then "if_kw"
     else if s5 == "loop" then "loop_kw"
     else s5

-- | Beta-reduce `let f = g a0 ... in ... (f b0 ...) ...` when `a0 ...` are
-- | trivial pure expressions (literals/locals) and `f` is only used as the head
-- | of an application (<= 2 uses). Eliminates transient partial-application Rc
-- | closures (e.g. Church numeral composition, unused branch helpers).
inlinePartialAppLet :: String -> Map.Map String ExprType -> String -> NeutralExpr -> NeutralExpr -> Maybe NeutralExpr
inlinePartialAppLet currentMod aritiesMap letName letVal cont = case stripCodegenWrappers letVal of
  NeutralExpr (App fn partialArgs)
    | pArr <- NonEmptyArray.toArray partialArgs
    , allTrivial <- Array.all isTrivialPureArg pArr
    , allTrivialOrLocal <- Array.all (\a -> isTrivialPureArg a || isJust (localVarName a)) pArr
    , allPure <- allTrivialOrLocal || Array.all (\a -> isTrivialPureArg a || isJust (localVarName a) || isPureAbsArg a || isLocalCtorFieldAccess a) pArr
    , allPure
    , pFvs <- Array.foldl (\a e -> Set.union a (freeVariables e)) Set.empty pArr
    , not (Set.member letName pFvs)
    , isEligibleHead fn (Array.length pArr) ->
        let maxDup = if allTrivial then 2 else 1
        in case rewritePartialCalls maxDup allTrivialOrLocal letName pFvs fn pArr cont of
          Just { count, expr: rewritten } | count >= 1 && count <= maxDup -> Just rewritten
          _ -> Nothing
  _ -> Nothing
  where
  isPureAbsArg e = case stripCodegenWrappers e of
    NeutralExpr (Abs _ _) -> true
    NeutralExpr (UncurriedAbs _ _) -> true
    _ -> false
  isLocalCtorFieldAccess e = case stripCodegenWrappers e of
    NeutralExpr (Accessor b (GetCtorField _ _ _ _ _ _)) -> isJust (localVarName b)
    _ -> false
  isEligibleHead fn pLen = case directCallName currentMod fn of
    Just fullName -> case Map.lookup fullName aritiesMap of
      Just fnTy -> Array.length (extractAllArgTypes fnTy) > pLen
      Nothing -> false
    Nothing -> case stripCodegenWrappers fn of
      NeutralExpr (Accessor dictBase (GetProp _)) -> isJust (directCallName currentMod dictBase)
      _ -> false

rewritePartialCalls :: Int -> Boolean -> String -> Set.Set String -> NeutralExpr -> Array NeutralExpr -> NeutralExpr -> Maybe { count :: Int, expr :: NeutralExpr }
rewritePartialCalls maxDup allowInsideAbs letName pFvs fn pArr = go
  where
  identNameOf mbId lvl = case mbId of
    Just (Ident n) -> sanitizeIdent n
    Nothing -> "lvl_" <> show (unwrap lvl)

  combineList :: forall a. (a -> Maybe { count :: Int, expr :: a }) -> Array a -> Maybe { count :: Int, expr :: Array a }
  combineList f xs = Array.foldl (\mbAcc x -> do
      acc <- mbAcc
      r <- f x
      let total = acc.count + r.count
      guard (total <= maxDup)
      pure { count: total, expr: Array.snoc acc.expr r.expr }
    ) (Just { count: 0, expr: [] }) xs

  go e@(NeutralExpr syntax) = case syntax of
    App head args
      | localVarName head == Just letName -> do
          ra <- combineList go (NonEmptyArray.toArray args)
          let total = 1 + ra.count
          guard (total <= maxDup)
          allNe <- NonEmptyArray.fromArray (pArr <> ra.expr)
          pure { count: total, expr: NeutralExpr (App fn allNe) }
    Local mbId lvl ->
      if identNameOf mbId lvl == letName then Nothing
      else Just { count: 0, expr: e }
    Var _ -> Just { count: 0, expr: e }
    CtorDef _ _ _ _ -> Just { count: 0, expr: e }
    PrimUndefined -> Just { count: 0, expr: e }
    Fail _ -> Just { count: 0, expr: e }
    Lit lit -> case lit of
      LitArray xs -> do
        r <- combineList go xs
        pure { count: r.count, expr: NeutralExpr (Lit (LitArray r.expr)) }
      LitRecord ps -> do
        r <- combineList (\(Prop k v) -> map (\rv -> { count: rv.count, expr: Prop k rv.expr }) (go v)) ps
        pure { count: r.count, expr: NeutralExpr (Lit (LitRecord r.expr)) }
      _ -> Just { count: 0, expr: e }
    App head args -> do
      rf <- go head
      ra <- combineList go (NonEmptyArray.toArray args)
      let total = rf.count + ra.count
      guard (total <= maxDup)
      argsNe <- NonEmptyArray.fromArray ra.expr
      pure { count: total, expr: NeutralExpr (App rf.expr argsNe) }
    UncurriedApp head args -> do
      rf <- go head
      ra <- combineList go args
      let total = rf.count + ra.count
      guard (total <= maxDup)
      pure { count: total, expr: NeutralExpr (UncurriedApp rf.expr ra.expr) }
    UncurriedEffectApp head args -> do
      rf <- go head
      ra <- combineList go args
      let total = rf.count + ra.count
      guard (total <= maxDup)
      pure { count: total, expr: NeutralExpr (UncurriedEffectApp rf.expr ra.expr) }
    Accessor base acc -> do
      rb <- go base
      pure { count: rb.count, expr: NeutralExpr (Accessor rb.expr acc) }
    Update base props -> do
      rb <- go base
      rp <- combineList (\(Prop k v) -> map (\rv -> { count: rv.count, expr: Prop k rv.expr }) (go v)) props
      let total = rb.count + rp.count
      guard (total <= maxDup)
      pure { count: total, expr: NeutralExpr (Update rb.expr rp.expr) }
    CtorSaturated q ct tn cn fields -> do
      rf <- combineList (\(Tuple k v) -> map (\rv -> { count: rv.count, expr: Tuple k rv.expr }) (go v)) fields
      pure { count: rf.count, expr: NeutralExpr (CtorSaturated q ct tn cn rf.expr) }
    PrimOp op -> case op of
      Op1 op1 a -> do
        ra <- go a
        pure { count: ra.count, expr: NeutralExpr (PrimOp (Op1 op1 ra.expr)) }
      Op2 op2 a b -> do
        ra <- go a
        rb <- go b
        let total = ra.count + rb.count
        guard (total <= maxDup)
        pure { count: total, expr: NeutralExpr (PrimOp (Op2 op2 ra.expr rb.expr)) }
    PrimEffect eff -> case eff of
      EffectRefNew a -> map (\r -> { count: r.count, expr: NeutralExpr (PrimEffect (EffectRefNew r.expr)) }) (go a)
      EffectRefRead a -> map (\r -> { count: r.count, expr: NeutralExpr (PrimEffect (EffectRefRead r.expr)) }) (go a)
      EffectRefWrite a b -> do
        ra <- go a
        rb <- go b
        let total = ra.count + rb.count
        guard (total <= maxDup)
        pure { count: total, expr: NeutralExpr (PrimEffect (EffectRefWrite ra.expr rb.expr)) }
    Branch pairs def -> do
      rp <- combineList (\(Pair c b) -> do
        rc <- go c
        rb <- go b
        let total = rc.count + rb.count
        guard (total <= maxDup)
        pure { count: total, expr: Pair rc.expr rb.expr }
      ) (NonEmptyArray.toArray pairs)
      rd <- go def
      let total = rp.count + rd.count
      guard (total <= maxDup)
      pairsNe <- NonEmptyArray.fromArray rp.expr
      pure { count: total, expr: NeutralExpr (Branch pairsNe rd.expr) }
    Let mbId lvl v b -> do
      let nm = identNameOf mbId lvl
      rv <- go v
      if nm == letName then
        pure { count: rv.count, expr: NeutralExpr (Let mbId lvl rv.expr b) }
      else if Set.member nm pFvs then
        if Set.member letName (freeVariables b) then Nothing
        else pure { count: rv.count, expr: NeutralExpr (Let mbId lvl rv.expr b) }
      else do
        rb <- go b
        let total = rv.count + rb.count
        guard (total <= maxDup)
        pure { count: total, expr: NeutralExpr (Let mbId lvl rv.expr rb.expr) }
    Abs ps b ->
      let pNames = Set.fromFoldable (map (\(Tuple mbId lvl) -> identNameOf mbId lvl) (NonEmptyArray.toArray ps))
      in if Set.member letName pNames then Just { count: 0, expr: e }
         else if not allowInsideAbs then
           if Set.member letName (freeVariables b) then Nothing
           else Just { count: 0, expr: e }
         else if not (Set.isEmpty (Set.intersection pNames pFvs)) then
           if Set.member letName (freeVariables b) then Nothing
           else Just { count: 0, expr: e }
         else map (\rb -> { count: rb.count, expr: NeutralExpr (Abs ps rb.expr) }) (go b)
    Typed ty inner -> map (\r -> { count: r.count, expr: NeutralExpr (Typed ty r.expr) }) (go inner)
    Syn.TypeApp inner t -> map (\r -> { count: r.count, expr: NeutralExpr (Syn.TypeApp r.expr t) }) (go inner)
    EffectPure a -> map (\r -> { count: r.count, expr: NeutralExpr (EffectPure r.expr) }) (go a)
    EffectDefer a -> map (\r -> { count: r.count, expr: NeutralExpr (EffectDefer r.expr) }) (go a)
    EffectBind mbId lvl v b -> do
      let nm = identNameOf mbId lvl
      rv <- go v
      if nm == letName then
        pure { count: rv.count, expr: NeutralExpr (EffectBind mbId lvl rv.expr b) }
      else if Set.member nm pFvs then
        if Set.member letName (freeVariables b) then Nothing
        else pure { count: rv.count, expr: NeutralExpr (EffectBind mbId lvl rv.expr b) }
      else do
        rb <- go b
        let total = rv.count + rb.count
        guard (total <= maxDup)
        pure { count: total, expr: NeutralExpr (EffectBind mbId lvl rv.expr rb.expr) }
    _ ->
      if Set.member letName (freeVariables e) then Nothing
      else Just { count: 0, expr: e }

-- | Case-of-case / constructor-branch fusion in `Let`:
-- | When `let x = val in branchOnTag(x)` has a decision tree `val` whose leaves
-- | construct saturated ADTs (e.g., `Either`/`Maybe`/`Tuple` monadic chains),
-- | push the tag dispatch into the leaves, resolve `OpIsTag` and `GetCtorField`
-- | (including one level of nested constructors such as `Right (Tuple a b)`),
-- | and beta-reduce trivial identity lambdas. Guarded by strict leaf/size limits
-- | and capture-avoidance checks to guarantee semantics preservation and zero
-- | code blowup.
inlineCtorBranchLet :: String -> Maybe Ident -> Level -> NeutralExpr -> NeutralExpr -> Maybe NeutralExpr
inlineCtorBranchLet targetName targetMbId targetLvl rawVal rawCont =
  if not (hasKnownCtorLeaf 12 rawVal) then Nothing
  else case matchTagDispatchHeader rawCont of
    Nothing -> Nothing
    Just rawDispatch -> runInline rawDispatch
  where
    hasKnownCtorLeaf depth e
      | depth <= 0 = false
      | otherwise = case stripCodegenWrappers e of
          NeutralExpr (CtorSaturated _ _ _ _ _) -> true
          NeutralExpr (Branch pairs def) ->
            Array.any (\(Pair _ b) -> hasKnownCtorLeaf (depth - 1) b) (NonEmptyArray.toArray pairs)
              || hasKnownCtorLeaf (depth - 1) def
          NeutralExpr (Let _ _ _ b) -> hasKnownCtorLeaf (depth - 1) b
          _ -> false

    matchTagDispatchHeader cont = case stripCodegenWrappers cont of
      NeutralExpr (Branch pairs def) ->
        let pArr = NonEmptyArray.toArray pairs
            extractArm (Pair cond arm) = case stripCodegenWrappers cond of
              NeutralExpr (PrimOp (Op1 (OpIsTag (Qualified _ (Ident ctorNm))) scrut))
                | localVarName scrut == Just targetName -> Just { ctor: ctorNm, arm }
              _ -> Nothing
        in case traverse extractArm pArr of
          Just arms | not (Array.null arms) -> Just { arms, def }
          _ -> Nothing
      _ -> Nothing

    identOf mbId lvl = case mbId of
      Just (Ident n) -> sanitizeIdent n
      Nothing -> "lvl_" <> show (unwrap lvl)

    isSafePure e = case stripCodegenWrappers e of
      NeutralExpr (Lit (LitInt _)) -> true
      NeutralExpr (Lit (LitNumber _)) -> true
      NeutralExpr (Lit (LitString _)) -> true
      NeutralExpr (Lit (LitChar _)) -> true
      NeutralExpr (Lit (LitBoolean _)) -> true
      NeutralExpr (Local _ _) -> true
      NeutralExpr (Var _) -> true
      NeutralExpr (Abs _ _) -> true
      NeutralExpr (UncurriedAbs _ _) -> true
      NeutralExpr (CtorSaturated _ _ _ _ fs) -> Array.all (\(Tuple _ v) -> isSafePure v) fs
      NeutralExpr (PrimOp (Op1 _ a)) -> isSafePure a
      NeutralExpr (PrimOp (Op2 OpArrayIndex _ _)) -> false
      NeutralExpr (PrimOp (Op2 _ a b)) -> isSafePure a && isSafePure b
      NeutralExpr (Accessor base (GetCtorField _ _ _ _ _ _)) -> isSafePure base
      _ -> false

    exprSizeCap limit = go limit
      where
      go rem _ | rem <= 0 = Nothing
      go rem (NeutralExpr syn) = case syn of
        Typed _ inner -> go rem inner
        Syn.TypeApp inner _ -> go rem inner
        _ -> Array.foldl (\mbR ch -> mbR >>= \r -> go r ch) (Just (rem - 1)) (Array.fromFoldable syn)

    noEscapingUse allowedCtor = go
      where
      go (NeutralExpr syn) = case syn of
        Typed _ inner -> go inner
        Syn.TypeApp inner _ -> go inner
        Accessor base (GetCtorField _ _ _ (Ident cNm) _ _)
          | localVarName base == Just targetName -> cNm == allowedCtor
        Local mbId lvl -> identOf mbId lvl /= targetName
        Let mbId lvl v b ->
          go v && (if identOf mbId lvl == targetName then true else go b)
        EffectBind mbId lvl v b ->
          go v && (if identOf mbId lvl == targetName then true else go b)
        Abs ps b ->
          if Array.any (\(Tuple mbId lvl) -> identOf mbId lvl == targetName) (NonEmptyArray.toArray ps)
          then true
          else go b
        UncurriedAbs ps b ->
          if Array.any (\(Tuple mbId lvl) -> identOf mbId lvl == targetName) ps
          then true
          else go b
        UncurriedEffectAbs ps b ->
          if Array.any (\(Tuple mbId lvl) -> identOf mbId lvl == targetName) ps
          then true
          else go b
        LetRec _ bs b ->
          if Array.any (\(Tuple (Ident n) _) -> sanitizeIdent n == targetName) (NonEmptyArray.toArray bs)
          then true
          else Array.all (\(Tuple _ v) -> go v) (NonEmptyArray.toArray bs) && go b
        _ -> Array.all go (Array.fromFoldable syn)

    -- Simplify nested `Let` chains in `val` bottom-up before analyzing `val`.
    simplifyNested depth e | depth <= 0 = e
    simplifyNested depth e = case stripCodegenWrappers e of
      NeutralExpr (Let mId l v b) ->
        let nm = identOf mId l
            v' = simplifyNested (depth - 1) v
        in case inlineCtorBranchLet nm mId l v' b of
          Just fused -> fused
          Nothing -> NeutralExpr (Let mId l v' b)
      _ -> e

    -- Analyze `val` as a bounded decision tree of `Branch`/`Let` whose leaves
    -- are either `CtorSaturated` or at most 1 unknown expression.
    analyzeTree depth e
      | depth <= 0 = Just { known: Map.empty, unknown: 1, total: 1 }
      | otherwise = case stripCodegenWrappers e of
          NeutralExpr (CtorSaturated _ _ _ (Ident cn) _) ->
            Just { known: Map.singleton cn 1, unknown: 0, total: 1 }
          NeutralExpr (Branch pairs def) ->
            let addStats a b =
                  let tot = a.total + b.total
                      unk = a.unknown + b.unknown
                  in if tot > 10 || unk > 1 then Nothing
                     else Just { known: Map.unionWith (+) a.known b.known, unknown: unk, total: tot }
                goAll = Array.foldl (\mbAcc (Pair _ arm) -> do
                  acc <- mbAcc
                  st <- analyzeTree (depth - 1) arm
                  addStats acc st
                ) (Just { known: Map.empty, unknown: 0, total: 0 }) (NonEmptyArray.toArray pairs)
            in do
              acc <- goAll
              defSt <- case stripCodegenWrappers def of
                NeutralExpr (Fail _) -> Just { known: Map.empty, unknown: 0, total: 0 }
                _ -> analyzeTree (depth - 1) def
              addStats acc defSt
          NeutralExpr (Let mId l _ b) ->
            let lNm = identOf mId l
            in if lNm /= targetName && exprMentionsVar lNm rawCont then Nothing
               else analyzeTree (depth - 1) b
          _ -> Just { known: Map.empty, unknown: 1, total: 1 }

    -- Substitute a known `CtorSaturated ctorName fields` into `arm`.
    substCtorArm ctorName fieldExprs arm =
      let
        -- Collect field use counts & whether every use of field `i` is a nested
        -- `GetCtorField _ _ _ nestedCtor _ j` access.
        analyzeFieldUses fieldIdx expectedNested = go
          where
          combine xs = Array.foldl (\mbA x -> do
            a <- mbA
            b <- go x
            pure { count: a.count + b.count, nestedOnly: a.nestedOnly && b.nestedOnly, nestedCounts: Map.unionWith (+) a.nestedCounts b.nestedCounts }
          ) (Just { count: 0, nestedOnly: true, nestedCounts: Map.empty }) xs
          go (NeutralExpr syn) = case syn of
            Typed _ inner -> go inner
            Syn.TypeApp inner _ -> go inner
            Accessor outerBase (GetCtorField _ _ _ (Ident nc) _ j)
              | NeutralExpr (Accessor innerBase (GetCtorField _ _ _ (Ident oc) _ i)) <- stripCodegenWrappers outerBase
              , localVarName innerBase == Just targetName
              , oc == ctorName && i == fieldIdx ->
                  let okNested = expectedNested == Just nc
                  in Just { count: 1, nestedOnly: okNested, nestedCounts: Map.singleton j 1 }
            Accessor base (GetCtorField _ _ _ (Ident oc) _ i)
              | localVarName base == Just targetName
              , oc == ctorName ->
                  if i == fieldIdx then Just { count: 1, nestedOnly: false, nestedCounts: Map.empty }
                  else Just { count: 0, nestedOnly: true, nestedCounts: Map.empty }
            Local mbId lvl ->
              if identOf mbId lvl == targetName then Nothing
              else Just { count: 0, nestedOnly: true, nestedCounts: Map.empty }
            Let mbId lvl v b -> do
              rv <- go v
              if identOf mbId lvl == targetName then pure rv
              else do
                rb <- go b
                pure { count: rv.count + rb.count, nestedOnly: rv.nestedOnly && rb.nestedOnly, nestedCounts: Map.unionWith (+) rv.nestedCounts rb.nestedCounts }
            EffectBind mbId lvl v b -> do
              rv <- go v
              if identOf mbId lvl == targetName then pure rv
              else do
                rb <- go b
                pure { count: rv.count + rb.count, nestedOnly: rv.nestedOnly && rb.nestedOnly, nestedCounts: Map.unionWith (+) rv.nestedCounts rb.nestedCounts }
            Abs ps b ->
              if Array.any (\(Tuple mId l) -> identOf mId l == targetName) (NonEmptyArray.toArray ps)
              then Just { count: 0, nestedOnly: true, nestedCounts: Map.empty }
              else go b
            UncurriedAbs ps b ->
              if Array.any (\(Tuple mId l) -> identOf mId l == targetName) ps
              then Just { count: 0, nestedOnly: true, nestedCounts: Map.empty }
              else go b
            UncurriedEffectAbs ps b ->
              if Array.any (\(Tuple mId l) -> identOf mId l == targetName) ps
              then Just { count: 0, nestedOnly: true, nestedCounts: Map.empty }
              else go b
            LetRec _ bs b ->
              if Array.any (\(Tuple (Ident n) _) -> sanitizeIdent n == targetName) (NonEmptyArray.toArray bs)
              then Just { count: 0, nestedOnly: true, nestedCounts: Map.empty }
              else do
                rbs <- combine (map (\(Tuple _ v) -> v) (NonEmptyArray.toArray bs))
                rb <- go b
                pure { count: rbs.count + rb.count, nestedOnly: rbs.nestedOnly && rb.nestedOnly, nestedCounts: Map.unionWith (+) rbs.nestedCounts rb.nestedCounts }
            _ -> combine (Array.fromFoldable syn)

        armFvs = freeVariables arm
        -- Build replacement map & strict bindings for fields (and 1-level nested ctors).
        buildFieldPlan = Array.foldl (\mbAcc (Tuple i fExpr) -> do
          acc <- mbAcc
          let nestedMb = case stripCodegenWrappers fExpr of
                NeutralExpr (CtorSaturated _ _ _ (Ident nCtor) nFields) -> Just { ctor: nCtor, fields: map (\(Tuple _ v) -> v) nFields }
                _ -> Nothing
          stats <- analyzeFieldUses i (map _.ctor nestedMb) arm
          case nestedMb of
            Just nested | stats.count > 0 && stats.nestedOnly ->
              Array.foldl (\mbInner (Tuple j gExpr) -> do
                inner <- mbInner
                let u = fromMaybe 0 (Map.lookup j stats.nestedCounts)
                if u == 0 then
                  if isSafePure gExpr then pure inner
                  else
                    let tmp = "__cb_drop_" <> show i <> "_" <> show j
                    in if Set.member tmp armFvs || Set.member tmp inner.fvs then Nothing
                       else pure (inner { lets = Array.snoc inner.lets { name: tmp, val: gExpr } })
                else if u == 1 || isTrivialPureArg gExpr then
                  pure (inner { nestedRepl = Map.insert (Tuple i j) gExpr inner.nestedRepl, fvs = Set.union inner.fvs (freeVariables gExpr) })
                else
                  let tmp = "__cb_n_" <> show i <> "_" <> show j
                      tmpVar = NeutralExpr (Local (Just (Ident tmp)) (Level (-980 - i * 8 - j)))
                  in if Set.member tmp armFvs || Set.member tmp inner.fvs then Nothing
                     else pure (inner { lets = Array.snoc inner.lets { name: tmp, val: gExpr }, nestedRepl = Map.insert (Tuple i j) tmpVar inner.nestedRepl, fvs = Set.insert tmp inner.fvs })
              ) (Just acc) (Array.mapWithIndex Tuple nested.fields)
            _ ->
              if stats.count == 0 then
                if isSafePure fExpr then pure acc
                else
                  let tmp = "__cb_drop_" <> show i
                  in if Set.member tmp armFvs || Set.member tmp acc.fvs then Nothing
                     else pure (acc { lets = Array.snoc acc.lets { name: tmp, val: fExpr } })
              else if stats.count == 1 || isTrivialPureArg fExpr then
                pure (acc { directRepl = Map.insert i fExpr acc.directRepl, fvs = Set.union acc.fvs (freeVariables fExpr) })
              else
                let tmp = "__cb_f_" <> show i
                    tmpVar = NeutralExpr (Local (Just (Ident tmp)) (Level (-970 - i)))
                in if Set.member tmp armFvs || Set.member tmp acc.fvs then Nothing
                   else pure (acc { lets = Array.snoc acc.lets { name: tmp, val: fExpr }, directRepl = Map.insert i tmpVar acc.directRepl, fvs = Set.insert tmp acc.fvs })
        ) (Just { lets: [], directRepl: Map.empty, nestedRepl: Map.empty, fvs: Set.empty }) (Array.mapWithIndex Tuple fieldExprs)

        -- Substitute fields in `arm`, checking capture-avoidance against `plan.fvs`,
        -- and beta-reducing `(\x -> x) arg -> arg`.
        applyPlan plan = goSubst
          where
          isIdentityAbs fn = case stripCodegenWrappers fn of
            NeutralExpr (Abs ps b)
              | [ Tuple pId pLvl ] <- NonEmptyArray.toArray ps
              , localVarName b == Just (identOf pId pLvl) -> true
            _ -> false

          goSubst e@(NeutralExpr syn) = case syn of
            Accessor outerBase (GetCtorField _ _ _ _ _ j)
              | NeutralExpr (Accessor innerBase (GetCtorField _ _ _ (Ident oc) _ i)) <- stripCodegenWrappers outerBase
              , localVarName innerBase == Just targetName
              , oc == ctorName
              , Just repl <- Map.lookup (Tuple i j) plan.nestedRepl -> Just repl
            Accessor base (GetCtorField _ _ _ (Ident oc) _ i)
              | localVarName base == Just targetName
              , oc == ctorName
              , Just repl <- Map.lookup i plan.directRepl -> Just repl
            Local mbId lvl | identOf mbId lvl == targetName -> Nothing
            App fn args -> do
              fn' <- goSubst fn
              args' <- traverse goSubst args
              case NonEmptyArray.toArray args' of
                [ singleArg ] | isIdentityAbs fn' -> Just singleArg
                _ -> Just (NeutralExpr (App fn' args'))
            UncurriedApp fn args -> do
              fn' <- goSubst fn
              args' <- traverse goSubst args
              Just (NeutralExpr (UncurriedApp fn' args'))
            UncurriedEffectApp fn args -> do
              fn' <- goSubst fn
              args' <- traverse goSubst args
              Just (NeutralExpr (UncurriedEffectApp fn' args'))
            Accessor base acc -> map (\b -> NeutralExpr (Accessor b acc)) (goSubst base)
            Update base ps -> do
              b' <- goSubst base
              ps' <- traverse (\(Prop k v) -> map (Prop k) (goSubst v)) ps
              Just (NeutralExpr (Update b' ps'))
            CtorSaturated q ct tn cn fs -> do
              fs' <- traverse (\(Tuple k v) -> map (Tuple k) (goSubst v)) fs
              Just (NeutralExpr (CtorSaturated q ct tn cn fs'))
            Lit (LitArray xs) -> map (NeutralExpr <<< Lit <<< LitArray) (traverse goSubst xs)
            Lit (LitRecord ps) -> map (NeutralExpr <<< Lit <<< LitRecord) (traverse (\(Prop k v) -> map (Prop k) (goSubst v)) ps)
            PrimOp (Op1 op a) -> map (\a' -> NeutralExpr (PrimOp (Op1 op a'))) (goSubst a)
            PrimOp (Op2 op a b) -> do
              a' <- goSubst a
              b' <- goSubst b
              Just (NeutralExpr (PrimOp (Op2 op a' b')))
            PrimEffect pe -> map (NeutralExpr <<< PrimEffect) (traverse goSubst pe)
            Branch pairs def -> do
              pairs' <- traverse (\(Pair c b) -> Pair <$> goSubst c <*> goSubst b) pairs
              def' <- goSubst def
              Just (NeutralExpr (Branch pairs' def'))
            Typed ty inner -> map (NeutralExpr <<< Typed ty) (goSubst inner)
            Syn.TypeApp inner tys -> map (\i' -> NeutralExpr (Syn.TypeApp i' tys)) (goSubst inner)
            EffectPure inner -> map (NeutralExpr <<< EffectPure) (goSubst inner)
            EffectDefer inner -> map (NeutralExpr <<< EffectDefer) (goSubst inner)
            Let mbId lvl v b -> do
              v' <- goSubst v
              let bNm = identOf mbId lvl
              if bNm == targetName then Just (NeutralExpr (Let mbId lvl v' b))
              else do
                guard (not (Set.member bNm plan.fvs && exprMentionsVar targetName b))
                b' <- goSubst b
                Just (NeutralExpr (Let mbId lvl v' b'))
            EffectBind mbId lvl v b -> do
              v' <- goSubst v
              let bNm = identOf mbId lvl
              if bNm == targetName then Just (NeutralExpr (EffectBind mbId lvl v' b))
              else do
                guard (not (Set.member bNm plan.fvs && exprMentionsVar targetName b))
                b' <- goSubst b
                Just (NeutralExpr (EffectBind mbId lvl v' b'))
            Abs ps b ->
              let names = map (\(Tuple mId l) -> identOf mId l) (NonEmptyArray.toArray ps)
              in if Array.elem targetName names then Just e
                 else if Array.any (\n -> Set.member n plan.fvs) names && exprMentionsVar targetName b then Nothing
                 else map (NeutralExpr <<< Abs ps) (goSubst b)
            UncurriedAbs ps b ->
              let names = map (\(Tuple mId l) -> identOf mId l) ps
              in if Array.elem targetName names then Just e
                 else if Array.any (\n -> Set.member n plan.fvs) names && exprMentionsVar targetName b then Nothing
                 else map (NeutralExpr <<< UncurriedAbs ps) (goSubst b)
            UncurriedEffectAbs ps b ->
              let names = map (\(Tuple mId l) -> identOf mId l) ps
              in if Array.elem targetName names then Just e
                 else if Array.any (\n -> Set.member n plan.fvs) names && exprMentionsVar targetName b then Nothing
                 else map (NeutralExpr <<< UncurriedEffectAbs ps) (goSubst b)
            LetRec lvl bs b ->
              let names = map (\(Tuple (Ident n) _) -> sanitizeIdent n) (NonEmptyArray.toArray bs)
              in if Array.elem targetName names then Just e
                 else if Array.any (\n -> Set.member n plan.fvs) names && exprMentionsVar targetName e then Nothing
                 else do
                   bs' <- traverse (\(Tuple i v) -> map (Tuple i) (goSubst v)) bs
                   b' <- goSubst b
                   Just (NeutralExpr (LetRec lvl bs' b'))
            _ -> Just e
      in do
        plan <- buildFieldPlan
        rewritten <- applyPlan plan arm
        pure (Array.foldr (\l acc -> NeutralExpr (Let (Just (Ident l.name)) (Level (-990)) l.val acc)) rewritten plan.lets)

    rewriteTree dispatch depth e =
      if depth <= 0 then Just (NeutralExpr (Let targetMbId targetLvl e rawCont))
      else case stripCodegenWrappers e of
        NeutralExpr (CtorSaturated _ _ _ (Ident cn) fs) ->
          case Array.find (\a -> a.ctor == cn) dispatch.arms of
            Just armSpec ->
              if localVarName armSpec.arm == Just targetName then Just e
              else substCtorArm cn (map (\(Tuple _ v) -> v) fs) armSpec.arm
            Nothing ->
              let fExprs = map (\(Tuple _ v) -> v) fs
              in if Array.all isSafePure fExprs then Just dispatch.def
                 else Nothing
        NeutralExpr (Branch pairs def) -> do
          pairs' <- traverse (\(Pair c b) -> Pair c <$> rewriteTree dispatch (depth - 1) b) pairs
          def' <- case stripCodegenWrappers def of
            NeutralExpr (Fail _) -> Just def
            _ -> rewriteTree dispatch (depth - 1) def
          Just (NeutralExpr (Branch pairs' def'))
        NeutralExpr (Let mId l v b) -> do
          b' <- rewriteTree dispatch (depth - 1) b
          Just (NeutralExpr (Let mId l v b'))
        _ -> Just (NeutralExpr (Let targetMbId targetLvl e rawCont))
    runInline rawDispatch = do
      let val = simplifyNested 8 rawVal
      stats <- analyzeTree 12 val
      guard (not (Map.isEmpty stats.known))
      -- Prevent code blowup: compute true copy count of every arm and of `def`,
      -- accounting for both `unknown` leaves (which retain a full copy of `rawCont`)
      -- and multiple distinct constructors falling through to `def`.
      let armCtors = Set.fromFoldable (map _.ctor rawDispatch.arms)
          defKnownCopies = Array.foldl (\acc (Tuple cn cnt) ->
            if Set.member cn armCtors then acc else acc + cnt) 0 (Map.toUnfoldable stats.known :: Array (Tuple String Int))
          defCopies = defKnownCopies + stats.unknown
          capFor copies = if copies == 2 && stats.total <= 4 && stats.unknown == 0 then 140 else 28
          armsOk = Array.all (\a ->
            let copies = fromMaybe 0 (Map.lookup a.ctor stats.known) + stats.unknown
            in copies <= 1 || isJust (exprSizeCap (capFor copies) a.arm)) rawDispatch.arms
          defOk = defCopies <= 1 || isJust (exprSizeCap (capFor defCopies) rawDispatch.def)
          -- If an unknown leaf retains `rawCont`, cap `rawCont` itself so nested
          -- `Let` chains (e.g. Generic.Rep sums) cannot duplicate exponentially.
          unknownOk = stats.unknown == 0 || isJust (exprSizeCap 64 rawCont)
      guard (armsOk && defOk && unknownOk)
      let okArm a = localVarName a.arm == Just targetName || noEscapingUse a.ctor a.arm
          okDef = not (exprMentionsVar targetName rawDispatch.def)
      guard (Array.all okArm rawDispatch.arms && okDef)
      rewriteTree rawDispatch 12 val

-- | Check whether a `String` variable `targetVar` is used exclusively in
-- | read-only `&str` positions (string intrinsics, `OpStringOrd`, calls to
-- | `&str`-borrowing functions, or a local recursive worker's `&str` param).
strVarIsBorrowSafe
  :: String
  -> Map.Map String ExprType
  -> Map.Map String (Set.Set Int)
  -> Maybe { name :: String, arity :: Int, safeIdx :: Int }
  -> String
  -> NeutralExpr
  -> Boolean
strVarIsBorrowSafe currentMod aritiesMap strFns mbSelf targetVar = go targetVar
  where
  identOf mbId lvl = case mbId of
    Just (Ident n) -> sanitizeIdent n
    Nothing -> "lvl_" <> show (unwrap lvl)

  matchStrStreamArr e = case stripCodegenWrappers e of
    NeutralExpr (App pFn pArgs) -> case directCallName currentMod pFn, NonEmptyArray.toArray pArgs of
      Just "Data_String_CodePoints_toCodePointArray", [ s ] -> Just s
      Just "Data_String_CodePoints__toCodePointArray", [ _, _, s ] -> Just s
      Just "Data_String_CodeUnits_toCharArray", [ s ] -> Just s
      _, _ -> Nothing
    NeutralExpr (UncurriedApp pFn pArgs) -> case directCallName currentMod pFn, pArgs of
      Just "Data_String_CodePoints_toCodePointArray", [ s ] -> Just s
      Just "Data_String_CodePoints__toCodePointArray", [ _, _, s ] -> Just s
      Just "Data_String_CodeUnits_toCharArray", [ s ] -> Just s
      _, _ -> Nothing
    _ -> Nothing

  matchMapToCharArr e =
    let check mFn mArgs = case directCallName currentMod mFn, mArgs of
          Just "Data_Functor_arrayMap", [ fArg, toCharE ] ->
            case stripCodegenWrappers toCharE of
              NeutralExpr (App tFn tArgs) | directCallName currentMod tFn == Just "Data_String_CodeUnits_toCharArray", [ sArg ] <- NonEmptyArray.toArray tArgs -> Just { fArg, sArg }
              NeutralExpr (UncurriedApp tFn tArgs) | directCallName currentMod tFn == Just "Data_String_CodeUnits_toCharArray", [ sArg ] <- tArgs -> Just { fArg, sArg }
              _ -> Nothing
          _, _ -> Nothing
    in case stripCodegenWrappers e of
      NeutralExpr (App mFn mArgs) -> check mFn (NonEmptyArray.toArray mArgs)
      NeutralExpr (UncurriedApp mFn mArgs) -> check mFn mArgs
      _ -> Nothing

  isDropSubslice v e =
    localVarName e == Just v || case stripCodegenWrappers e of
      NeutralExpr (App dFn dArgs)
        | directCallName currentMod dFn == Just "Data_String_CodeUnits_drop"
        , [ nE, baseE ] <- NonEmptyArray.toArray dArgs ->
            go v nE && isDropSubslice v baseE
      _ -> false

  go v e = goMode false v e
  goMode isSubslice v e@(NeutralExpr syn) = if isEffectNode e then not (exprMentionsVar v e) else case syn of
        Typed _ inner -> goMode isSubslice v inner
        Syn.TypeApp inner _ -> goMode isSubslice v inner
        Local mbId lvl -> identOf mbId lvl /= v
        Var _ -> true
        Fail _ -> true
        PrimUndefined -> true
        Lit (LitArray xs) -> Array.all (goMode isSubslice v) xs
        Lit (LitRecord ps) -> Array.all (\(Prop _ pv) -> goMode isSubslice v pv) ps
        Lit _ -> true
        CtorSaturated _ _ _ _ fs -> Array.all (\(Tuple _ fv) -> goMode isSubslice v fv) fs
        Accessor base _ -> goMode isSubslice v base
        PrimOp (Op1 _ a) -> goMode isSubslice v a
        PrimOp (Op2 (OpStringOrd _) a b) ->
          (localVarName a == Just v || goMode isSubslice v a) && (localVarName b == Just v || goMode isSubslice v b)
        PrimOp (Op2 OpStringAppend a b) ->
          ((isSubslice && localVarName a == Just v) || goMode isSubslice v a) && (localVarName b == Just v || goMode isSubslice v b)
        PrimOp (Op2 _ a b) -> goMode isSubslice v a && goMode isSubslice v b
        App fn args ->
          let argsArr = NonEmptyArray.toArray args
              checkSelf = case mbSelf of
                Just s | localVarName fn == Just s.name && Array.length argsArr == s.arity ->
                  Array.all (\(Tuple i a) -> if i == s.safeIdx && isDropSubslice v a then true else goMode isSubslice v a) (Array.mapWithIndex Tuple argsArr)
                _ -> false
          in if checkSelf then true
             else case MapIntrinsics.matchMapIntrinsicCall currentMod Map.empty true true fn argsArr of
               Just (MapMember { keyKind: Just OrdString, key, map: mp }) ->
                 (localVarName key == Just v || goMode isSubslice v key) && goMode isSubslice v mp
               Just (MapLookup { keyKind: Just OrdString, key, map: mp }) ->
                 (localVarName key == Just v || goMode isSubslice v key) && goMode isSubslice v mp
               _ -> case arrayIntrinsicCall currentMod false fn argsArr of
                 Just (MapArray { fn: fE, arr: arE }) ->
                   goMode isSubslice v arE && fromMaybe false (map (\(Tuple ps b) -> Array.elem v ps || goMode isSubslice v b) (extractDirectAbsParams 1 fE))
                 Just (FilterArray { pred: fE, arr: arE }) ->
                   goMode isSubslice v arE && fromMaybe false (map (\(Tuple ps b) -> Array.elem v ps || goMode isSubslice v b) (extractDirectAbsParams 1 fE))
                 Just (MapMaybeArray { fn: fE, arr: arE }) ->
                   goMode isSubslice v arE && fromMaybe false (map (\(Tuple ps b) -> Array.elem v ps || goMode isSubslice v b) (extractDirectAbsParams 1 fE))
                 Just (ArrayBindArray { fn: fE, arr: arE }) ->
                   goMode isSubslice v arE && fromMaybe false (map (\(Tuple ps b) -> Array.elem v ps || goMode isSubslice v b) (extractDirectAbsParams 1 fE))
                 Just (FoldArray { isRight: false, fn: fE, init: iE, arr: arE }) ->
                   let arrOk = case matchStrStreamArr arE of
                         Just sE -> localVarName sE == Just v || goMode isSubslice v sE
                         Nothing -> goMode isSubslice v arE
                       fnOk = case extractFoldStep2 fE of
                         Just (Tuple ps b) -> Array.elem v ps || goMode isSubslice v b
                         Nothing -> goMode isSubslice v fE
                   in arrOk && goMode isSubslice v iE && fnOk
                 _ -> case directCallName currentMod fn, argsArr of
                   Just "Data_String_CodeUnits_charAt", [ idxE, sE ] ->
                     goMode isSubslice v idxE && (localVarName sE == Just v || goMode isSubslice v sE)
                   Just "Data_String_CodeUnits_length", [ sE ] ->
                     localVarName sE == Just v || goMode isSubslice v sE
                   Just "Data_String_CodeUnits_countPrefix", [ predE, sE ] ->
                     goMode isSubslice v predE && (localVarName sE == Just v || goMode isSubslice v sE)
                   Just "Data_String_CodeUnits_slice", [ bE, eE, sE ] ->
                     goMode isSubslice v bE && goMode isSubslice v eE && (localVarName sE == Just v || goMode isSubslice v sE)
                   Just "Data_Int_fromString", [ sE ] ->
                     localVarName sE == Just v || goMode isSubslice v sE
                   Just "Data_Int_fromStringAsImpl", [ jE, nE, rE, sE ] ->
                     goMode isSubslice v jE && goMode isSubslice v nE && goMode isSubslice v rE && (localVarName sE == Just v || goMode isSubslice v sE)
                   Just "Data_Number_fromStringImpl", [ sE, finE, jE, nE ] ->
                     (localVarName sE == Just v || goMode isSubslice v sE) && goMode isSubslice v finE && goMode isSubslice v jE && goMode isSubslice v nE
                   Just "Data_String_Regex_test", [ rE, sE ] ->
                     goMode isSubslice v rE && (localVarName sE == Just v || goMode isSubslice v sE)
                   Just "Data_String_Regex_match", [ rE, sE ] ->
                     goMode isSubslice v rE && (localVarName sE == Just v || goMode isSubslice v sE)
                   Just "Data_String_Regex_replace", [ rE, repE, sE ] ->
                     goMode isSubslice v rE && (localVarName repE == Just v || goMode isSubslice v repE) && (localVarName sE == Just v || goMode isSubslice v sE)
                   Just "Data_String_Regex_replace_prime", [ rE, cbE, sE ] ->
                     goMode isSubslice v rE && goMode isSubslice v cbE && (localVarName sE == Just v || goMode isSubslice v sE)
                   Just "Foreign_Object_lookup", [ kE, oE ] ->
                     (localVarName kE == Just v || goMode isSubslice v kE) && goMode isSubslice v oE
                   Just "Data_String_CodeUnits_fromCharArray", [ mapArg ]
                     | Just { fArg, sArg } <- matchMapToCharArr mapArg ->
                         goMode isSubslice v fArg && (localVarName sArg == Just v || goMode isSubslice v sArg)
                   Just fNm, _ | Just sIdxs <- Map.lookup fNm strFns ->
                     Array.all (\(Tuple i a) -> if Set.member i sIdxs && isDropSubslice v a then true else goMode isSubslice v a) (Array.mapWithIndex Tuple argsArr)
                   _, _ -> goMode isSubslice v fn && Array.all (goMode isSubslice v) argsArr
        UncurriedApp fn argsArr ->
          case MapIntrinsics.matchMapIntrinsicCall currentMod Map.empty true true fn argsArr of
            Just (MapMember { keyKind: Just OrdString, key, map: mp }) ->
              (localVarName key == Just v || goMode isSubslice v key) && goMode isSubslice v mp
            Just (MapLookup { keyKind: Just OrdString, key, map: mp }) ->
              (localVarName key == Just v || goMode isSubslice v key) && goMode isSubslice v mp
            _ -> case directCallName currentMod fn, argsArr of
              Just "Data_String_CodeUnits__charAt", [ _, _, idxE, sE ] ->
                goMode isSubslice v idxE && (localVarName sE == Just v || goMode isSubslice v sE)
              Just "Data_String_CodeUnits_length", [ sE ] ->
                localVarName sE == Just v || goMode isSubslice v sE
              Just "Data_String_CodeUnits_slice", [ bE, eE, sE ] ->
                goMode isSubslice v bE && goMode isSubslice v eE && (localVarName sE == Just v || goMode isSubslice v sE)
              Just "Data_Int_fromStringAsImpl", [ jE, nE, rE, sE ] ->
                goMode isSubslice v jE && goMode isSubslice v nE && goMode isSubslice v rE && (localVarName sE == Just v || goMode isSubslice v sE)
              Just "Data_Number_fromStringImpl", [ sE, finE, jE, nE ] ->
                (localVarName sE == Just v || goMode isSubslice v sE) && goMode isSubslice v finE && goMode isSubslice v jE && goMode isSubslice v nE
              Just "Foreign_Object__lookup", [ nE, jE, kE, oE ] ->
                goMode isSubslice v nE && goMode isSubslice v jE && (localVarName kE == Just v || goMode isSubslice v kE) && goMode isSubslice v oE
              _, _ -> goMode isSubslice v fn && Array.all (goMode isSubslice v) argsArr
        Let mbId lvl val b ->
          let lNm = identOf mbId lvl
              isUnconsOfV = case stripCodegenWrappers val of
                NeutralExpr (App uFn uArgs)
                  | directCallName currentMod uFn == Just "Data_String_CodeUnits_uncons"
                  , [ sE ] <- NonEmptyArray.toArray uArgs
                  , localVarName sE == Just v -> true
                _ -> false
              mbCuSliceOfV = case stripCodegenWrappers val of
                NeutralExpr (App cFn cArgs)
                  | (directCallName currentMod cFn == Just "Data_String_CodeUnits_take" || directCallName currentMod cFn == Just "Data_String_CodeUnits_drop")
                  , [ nE, sE ] <- NonEmptyArray.toArray cArgs
                  , localVarName sE == Just v -> Just nE
                NeutralExpr (UncurriedApp cFn cArgs)
                  | (directCallName currentMod cFn == Just "Data_String_CodeUnits_take" || directCallName currentMod cFn == Just "Data_String_CodeUnits_drop")
                  , [ nE, sE ] <- cArgs
                  , localVarName sE == Just v -> Just nE
                _ -> Nothing
          in case inlineJoinThunk lNm val b of
            Just inlined -> goMode isSubslice v inlined
            Nothing -> case inlinePartialAppLet currentMod aritiesMap lNm val b of
              Just inlined -> goMode isSubslice v inlined
              Nothing -> case inlineCtorBranchLet lNm mbId lvl val b of
                Just inlined -> goMode isSubslice v inlined
                Nothing ->
                  if isUnconsOfV then
                    let hv = "__purust_uc_h_" <> lNm
                        tv = "__purust_uc_t_" <> lNm
                    in case extractFusedUnconsBranch lNm hv tv b of
                      Just br ->
                        (lNm == v || (goMode isSubslice v br.nothingArm && goMode isSubslice v br.justArm)) && goMode isSubslice tv br.justArm
                      Nothing -> false
                  else case mbCuSliceOfV of
                    Just nE ->
                      goMode isSubslice v nE && (lNm == v || goMode isSubslice v b) && goMode true lNm b
                    Nothing ->
                      if localVarName val == Just v then
                        (lNm == v || goMode isSubslice v b) && goMode isSubslice lNm b
                      else
                        goMode isSubslice v val && (lNm == v || goMode isSubslice v b)
        Branch pairs def ->
          Array.all (\(Pair c b) -> goMode isSubslice v c && goMode isSubslice v b) (NonEmptyArray.toArray pairs) && goMode isSubslice v def
        LetRec _ bs bRaw ->
          let b = inlineLeadingJoins bRaw
          in case NonEmptyArray.toArray bs of
            [ Tuple (Ident wRaw) wVal ] ->
              let wSan = sanitizeIdent wRaw
              in if wSan == v then true
                 else
                   let hasLeadAbs x = case stripCodegenWrappers x of
                         NeutralExpr (Abs _ _) -> true
                         NeutralExpr (Let _ _ _ lb) -> hasLeadAbs lb
                         _ -> false
                       peelAll acc lets x = case stripCodegenWrappers x of
                         NeutralExpr (Abs ps inner) -> peelAll (acc <> map (\(Tuple m l) -> identOf m l) (NonEmptyArray.toArray ps)) lets inner
                         NeutralExpr (Let m l lv lb) | hasLeadAbs lb -> peelAll acc (Array.snoc lets { mbId: m, lvl: l, val: lv }) lb
                         other -> { params: acc, body: Array.foldr (\lt a -> NeutralExpr (Let lt.mbId lt.lvl lt.val a)) other lets }
                       { params: wParams, body: wBodyRaw } = peelAll [] [] wVal
                       wBody = inlineLeadingJoins wBodyRaw
                       wArity = Array.length wParams
                       recvIdxs = Array.nub (collectPassedIdx wSan wArity (Set.singleton v) b)
                   in if Array.null recvIdxs then
                        go v wBody && go v b
                      else case recvIdxs of
                        [ idx ] -> case Array.index wParams idx of
                          Just wp | wp /= "_" && wp /= v ->
                            strVarIsBorrowSafe currentMod aritiesMap strFns (Just { name: wSan, arity: wArity, safeIdx: idx }) wp wBody
                              && strVarIsBorrowSafe currentMod aritiesMap strFns (Just { name: wSan, arity: wArity, safeIdx: idx }) v wBody
                              && strVarIsBorrowSafe currentMod aritiesMap strFns (Just { name: wSan, arity: wArity, safeIdx: idx }) v b
                          _ -> false
                        _ -> false
            _ -> not (exprMentionsVar v e)
        _ -> not (exprMentionsVar v e)

  collectPassedIdx wName wArity = goFind
    where
    goFind aliases e@(NeutralExpr syn)
      | Set.isEmpty (Set.intersection aliases (freeVariables e)) = []
      | otherwise = case syn of
          Typed _ inner -> goFind aliases inner
          Syn.TypeApp inner _ -> goFind aliases inner
          App fn args
            | localVarName fn == Just wName && NonEmptyArray.length args == wArity ->
                Array.mapMaybe (\(Tuple i a) -> case localVarName a of
                  Just nm | Set.member nm aliases -> Just i
                  _ -> Nothing) (Array.mapWithIndex Tuple (NonEmptyArray.toArray args))
          Let mbId lvl val b ->
            let lNm = identOf mbId lvl
                nextAliases = case localVarName val of
                  Just nm | Set.member nm aliases -> Set.insert lNm aliases
                  _ -> Set.delete lNm aliases
            in goFind aliases val <> goFind nextAliases b
          Branch pairs def ->
            Array.concatMap (\(Pair c b) -> goFind aliases c <> goFind aliases b) (NonEmptyArray.toArray pairs) <> goFind aliases def
          _ -> Array.concatMap (goFind aliases) (exprChildren e)

onlyReadsOtherRecordFields :: String -> String -> NeutralExpr -> Boolean
onlyReadsOtherRecordFields targetVar excludedProp = go
  where
  identOf mbId lvl = case mbId of
    Just (Ident n) -> sanitizeIdent n
    Nothing -> "lvl_" <> show (unwrap lvl)
  go e@(NeutralExpr syn) = case syn of
    Typed _ inner -> go inner
    Syn.TypeApp inner _ -> go inner
    Accessor base (GetProp k) | localVarName base == Just targetVar -> k /= excludedProp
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

-- | Match `case (Data.String.CodeUnits.uncons s) of Nothing -> n; Just r -> j`
-- | where `r` is only projected via `.head` and `.tail`, rewriting projections
-- | to unboxed `headVar :: Char` and borrowed `tailVar :: &str`.
extractFusedUnconsBranch
  :: String
  -> String
  -> String
  -> NeutralExpr
  -> Maybe { justArm :: NeutralExpr, nothingArm :: NeutralExpr }
extractFusedUnconsBranch targetName headVar tailVar body =
  let
    identOf mbId lvl = case mbId of
      Just (Ident n) -> sanitizeIdent n
      Nothing -> "lvl_" <> show (unwrap lvl)
    isJustField e = case stripCodegenWrappers e of
      NeutralExpr (Accessor base (GetCtorField _ _ (ProperName "Maybe") (Ident "Just") _ 0))
        | localVarName base == Just targetName -> true
      _ -> false
    headLocal = NeutralExpr (Typed Char (NeutralExpr (Local (Just (Ident headVar)) (Level (-940)))))
    tailLocal = NeutralExpr (Typed String (NeutralExpr (Local (Just (Ident tailVar)) (Level (-941)))))
    rewriteJust e@(NeutralExpr syn) = case stripCodegenWrappers e of
      NeutralExpr (Accessor base (GetProp "head")) | isJustField base -> Just headLocal
      NeutralExpr (Accessor base (GetProp "tail")) | isJustField base -> Just tailLocal
      _ -> case syn of
        Typed ty inner -> map (\i' -> NeutralExpr (Typed ty i')) (rewriteJust inner)
        Syn.TypeApp inner t -> map (\i' -> NeutralExpr (Syn.TypeApp i' t)) (rewriteJust inner)
        Local mbId lvl -> if identOf mbId lvl == targetName then Nothing else Just e
        Var _ -> Just e
        CtorDef _ _ _ _ -> Just e
        PrimUndefined -> Just e
        Fail _ -> Just e
        Lit (LitArray xs) -> map (\xs' -> NeutralExpr (Lit (LitArray xs'))) (traverse rewriteJust xs)
        Lit (LitRecord ps) -> map (\ps' -> NeutralExpr (Lit (LitRecord ps'))) (traverse (\(Prop k v) -> map (Prop k) (rewriteJust v)) ps)
        Lit _ -> Just e
        Accessor base acc -> map (\b' -> NeutralExpr (Accessor b' acc)) (rewriteJust base)
        Update base ps -> (\b' ps' -> NeutralExpr (Update b' ps')) <$> rewriteJust base <*> traverse (\(Prop k v) -> map (Prop k) (rewriteJust v)) ps
        App fn args -> (\f' as' -> NeutralExpr (App f' as')) <$> rewriteJust fn <*> traverse rewriteJust args
        UncurriedApp fn args -> (\f' as' -> NeutralExpr (UncurriedApp f' as')) <$> rewriteJust fn <*> traverse rewriteJust args
        UncurriedEffectApp fn args -> (\f' as' -> NeutralExpr (UncurriedEffectApp f' as')) <$> rewriteJust fn <*> traverse rewriteJust args
        PrimOp (Op1 op1 a) -> map (\a' -> NeutralExpr (PrimOp (Op1 op1 a'))) (rewriteJust a)
        PrimOp (Op2 op2 a b) -> (\a' b' -> NeutralExpr (PrimOp (Op2 op2 a' b'))) <$> rewriteJust a <*> rewriteJust b
        CtorSaturated q ct tn cn fs -> map (\fs' -> NeutralExpr (CtorSaturated q ct tn cn fs')) (traverse (\(Tuple k v) -> map (Tuple k) (rewriteJust v)) fs)
        Branch pairs def -> (\ps' d' -> NeutralExpr (Branch ps' d')) <$> traverse (\(Pair c b) -> Pair <$> rewriteJust c <*> rewriteJust b) pairs <*> rewriteJust def
        Let mbId lvl v b ->
          let nm = identOf mbId lvl
          in if nm == targetName then map (\v' -> NeutralExpr (Let mbId lvl v' b)) (rewriteJust v)
             else (\v' b' -> NeutralExpr (Let mbId lvl v' b')) <$> rewriteJust v <*> rewriteJust b
        _ -> if Set.member targetName (freeVariables e) then Nothing else Just e
    matchIsTag ctorNm cond = case stripCodegenWrappers cond of
      NeutralExpr (PrimOp (Op1 (OpIsTag (Qualified _ (Ident cn))) scrut))
        | cn == ctorNm && localVarName scrut == Just targetName -> true
      _ -> false
  in case stripCodegenWrappers body of
    NeutralExpr (Branch pairs def) ->
      case NonEmptyArray.toArray pairs of
        [ Pair c1 a1, Pair c2 a2 ]
          | matchIsTag "Nothing" c1 && matchIsTag "Just" c2
          , not (Set.member targetName (freeVariables a1))
          , not (Set.member targetName (freeVariables def)) ->
              map (\j' -> { justArm: j', nothingArm: a1 }) (rewriteJust a2)
          | matchIsTag "Just" c1 && matchIsTag "Nothing" c2
          , not (Set.member targetName (freeVariables a2))
          , not (Set.member targetName (freeVariables def)) ->
              map (\j' -> { justArm: j', nothingArm: a2 }) (rewriteJust a1)
        _ -> Nothing
    _ -> Nothing

sharedAdtUnboxInner :: ValueEnums -> String -> Map String (Array (Tuple String ExprType)) -> ExprType -> Maybe String
sharedAdtUnboxInner valueEnums currentMod globalClassFields ty = case unwrapType ty of
  ADT className fqn _ ->
    let modName = String.replaceAll (Pattern ".") (Replacement "_") (String.joinWith "_" (Array.dropEnd 1 fqn))
        rawName = fromMaybe className (Array.last fqn)
        cleanName = sanitizeIdent rawName
        repr = codegenExprTypeWithValueEnums valueEnums currentMod true ty
        rcPrefix = "std::rc::Rc<"
    in if not (isForeignHandle valueEnums modName rawName)
          && not (modName == "Foreign_Object" && cleanName == "Object")
          && not (Map.member (modName <> "_" <> cleanName) globalClassFields)
          && String.take (String.length rcPrefix) repr == rcPrefix then
         Just (String.take (String.length repr - String.length rcPrefix - 1) (String.drop (String.length rcPrefix) repr))
       else Nothing
  _ -> Nothing

normalizeUnboxedFieldTy :: ValueEnums -> String -> Map String (Array (Tuple String ExprType)) -> ExprType -> ExprType
normalizeUnboxedFieldTy valueEnums currentMod globalClassFields ty = case unwrapType ty of
  Int -> Int
  Number -> Number
  Boolean -> Boolean
  Char -> Char
  Unit -> Unit
  String -> String
  t@(ADT className fqn _) ->
    let modName = String.replaceAll (Pattern ".") (Replacement "_") (String.joinWith "_" (Array.dropEnd 1 fqn))
        rawName = fromMaybe className (Array.last fqn)
        cleanName = sanitizeIdent rawName
    in if isValueEnum valueEnums modName rawName then t
       else if isJust (sharedAdtUnboxInner valueEnums currentMod globalClassFields t)
            && not (Map.member (modName <> "_" <> cleanName) globalClassFields) then t
       else Any
  _ -> Any

unboxedRetRustType :: ValueEnums -> String -> UnboxedRetKind -> String
unboxedRetRustType valueEnums currentMod =
  let tyStr t = codegenExprTypeWithValueEnums valueEnums currentMod true t
  in case _ of
    UnboxedTuple t0 t1 -> "(" <> tyStr t0 <> ", " <> tyStr t1 <> ")"
    UnboxedEither lTy rTy -> "std::result::Result<" <> tyStr rTy <> ", " <> tyStr lTy <> ">"
    UnboxedEitherTuple lTy t0 t1 -> "std::result::Result<(" <> tyStr t0 <> ", " <> tyStr t1 <> "), " <> tyStr lTy <> ">"
    UnboxedRightTupleUnpacked _ t0 t1 -> "(" <> tyStr t0 <> ", " <> tyStr t1 <> ")"
    UnboxedMaybe t -> "std::option::Option<" <> tyStr t <> ">"
    UnboxedMaybeRef -> "std::option::Option<&crate::UnknownType>"
    UnboxedMaybeAdtRef inner -> "std::option::Option<&" <> inner <> ">"
    UnboxedRecord fs -> "(" <> String.joinWith ", " (map (\(Tuple _ t) -> tyStr t) fs) <> (if Array.length fs == 1 then ",)" else ")")

boxUnboxedRet :: TypedRecordLayouts -> Map String String -> ValueEnums -> Map String (Array (Tuple String ExprType)) -> String -> UnboxedRetKind -> String -> String
boxUnboxedRet typedLayouts renames valueEnums globalClassFields currentMod uk code =
  let tuplePrefix = if currentMod == "Data_Tuple" then "crate::" else "Purs_Data_Tuple::"
      eitherPrefix = if currentMod == "Data_Either" then "crate::" else "Purs_Data_Either::"
      maybePrefix = if currentMod == "Data_Maybe" then "crate::" else "Purs_Data_Maybe::"
      toAny t v = boxUnbox renames valueEnums globalClassFields currentMod Any t v
  in case uk of
    UnboxedTuple t0 t1 ->
      "{ let (__ub_0, __ub_1) = " <> code <> "; std::rc::Rc::new(" <> tuplePrefix <> "Tuple::Tuple(" <> toAny t0 "__ub_0" <> ", " <> toAny t1 "__ub_1" <> ")) }"
    UnboxedEither lTy rTy ->
      "{ match " <> code <> " { std::result::Result::Ok(__ub_r) => std::rc::Rc::new(" <> eitherPrefix <> "Either::Right(" <> toAny rTy "__ub_r" <> ")), std::result::Result::Err(__ub_l) => std::rc::Rc::new(" <> eitherPrefix <> "Either::Left(" <> toAny lTy "__ub_l" <> ")) } }"
    UnboxedEitherTuple lTy t0 t1 ->
      "{ match " <> code <> " { std::result::Result::Ok((__ub_0, __ub_1)) => std::rc::Rc::new(" <> eitherPrefix <> "Either::Right(purust_core::Value::ClassShared(std::rc::Rc::new(" <> tuplePrefix <> "Tuple::Tuple(" <> toAny t0 "__ub_0" <> ", " <> toAny t1 "__ub_1" <> "))))), std::result::Result::Err(__ub_l) => std::rc::Rc::new(" <> eitherPrefix <> "Either::Left(" <> toAny lTy "__ub_l" <> ")) } }"
    UnboxedRightTupleUnpacked _ t0 t1 ->
      "{ let (__ub_0, __ub_1) = " <> code <> "; std::rc::Rc::new(" <> eitherPrefix <> "Either::Right(purust_core::Value::ClassShared(std::rc::Rc::new(" <> tuplePrefix <> "Tuple::Tuple(" <> toAny t0 "__ub_0" <> ", " <> toAny t1 "__ub_1" <> "))))) }"
    UnboxedMaybe t ->
      "{ match " <> code <> " { std::option::Option::Some(__ub_v) => std::rc::Rc::new(" <> maybePrefix <> "Maybe::Just(" <> toAny t "__ub_v" <> ")), std::option::Option::None => std::rc::Rc::new(" <> maybePrefix <> "Maybe::Nothing) } }"
    UnboxedMaybeRef ->
      "{ match " <> code <> " { std::option::Option::Some(__ub_v) => std::rc::Rc::new(" <> maybePrefix <> "Maybe::Just((*__ub_v).clone())), std::option::Option::None => std::rc::Rc::new(" <> maybePrefix <> "Maybe::Nothing) } }"
    UnboxedMaybeAdtRef _ ->
      "{ match " <> code <> " { std::option::Option::Some(__ub_v) => std::rc::Rc::new(" <> maybePrefix <> "Maybe::Just(purust_core::Value::ClassShared(std::rc::Rc::new((*__ub_v).clone())))), std::option::Option::None => std::rc::Rc::new(" <> maybePrefix <> "Maybe::Nothing) } }"
    UnboxedRecord fs ->
      let structName = recordStructName renames (map (\(Tuple k _) -> k) fs)
          binds = String.joinWith ", " (Array.mapWithIndex (\i _ -> "__ub_" <> show i) fs)
          pat = if Array.length fs == 1 then "(" <> binds <> ",)" else "(" <> binds <> ")"
          fieldInits = String.joinWith ", " (Array.mapWithIndex (\i (Tuple k t) ->
            case lookupRecordFieldKind typedLayouts structName k of
              Just fk -> recordFieldIdent renames k <> ": " <> boxUnbox renames valueEnums globalClassFields currentMod (fieldKindExprType fk) t ("__ub_" <> show i)
              Nothing -> recordFieldIdent renames k <> ": Some(" <> toAny t ("__ub_" <> show i) <> ")"
          ) fs)
      in "{ let " <> pat <> " = " <> code <> "; purust_core::Value::" <> structName <> "(perceus_ptr::PerceusPtr::new(" <> structName <> " { " <> fieldInits <> ", ..Default::default() })) }"

classifyExprTypeUnboxed :: ValueEnums -> String -> Map String ExprType -> Map String (Array (Tuple String ExprType)) -> ExprType -> Maybe UnboxedRetKind
classifyExprTypeUnboxed valueEnums currentMod aritiesMap globalClassFields ty =
  let tuplePrefix = if currentMod == "Data_Tuple" then "crate::" else "Purs_Data_Tuple::"
      eitherPrefix = if currentMod == "Data_Either" then "crate::" else "Purs_Data_Either::"
      repr = codegenExprTypeWithValueEnums valueEnums currentMod true ty
      isTupleTy t = codegenExprTypeWithValueEnums valueEnums currentMod true t == "std::rc::Rc<" <> tuplePrefix <> "Tuple>"
      norm = normalizeUnboxedFieldTy valueEnums currentMod globalClassFields
  in if repr == "std::rc::Rc<" <> tuplePrefix <> "Tuple>" && Map.member "Data_Tuple_Tuple" aritiesMap then
       case unwrapType ty of
         ADT _ _ [ t0, t1 ] -> Just (UnboxedTuple (norm t0) (norm t1))
         _ -> Just (UnboxedTuple Any Any)
     else if repr == "std::rc::Rc<" <> eitherPrefix <> "Either>" && Map.member "Data_Either_Left" aritiesMap && Map.member "Data_Either_Right" aritiesMap then
       case unwrapType ty of
         ADT _ _ [ lTy, rTy ] | isTupleTy rTy && Map.member "Data_Tuple_Tuple" aritiesMap ->
           case unwrapType rTy of
             ADT _ _ [ t0, t1 ] -> Just (UnboxedEitherTuple (norm lTy) (norm t0) (norm t1))
             _ -> Just (UnboxedEitherTuple (norm lTy) Any Any)
         ADT _ _ [ lTy, rTy ] -> Just (UnboxedEither (norm lTy) (norm rTy))
         _ -> Just (UnboxedEither Any Any)
     else Nothing

-- | Check whether loop parameter `pName` at index `pIdx` is invariant across
-- | every tail self-call in `body`, tracing direct `Let alias = pName` chains.
paramIsInvariantWithAliases :: String -> String -> Int -> String -> NeutralExpr -> Boolean
paramIsInvariantWithAliases currentMod fnName pIdx pName = go (Set.singleton pName)
  where
  identOf mbId lvl = case mbId of
    Just (Ident n) -> sanitizeIdent n
    Nothing -> "lvl_" <> show (unwrap lvl)
  effectPureVar e = case stripCodegenWrappers e of
    NeutralExpr (EffectPure inner) -> localVarName inner
    _ -> Nothing
  go aliases e@(NeutralExpr syn) = case syn of
    Typed _ inner -> go aliases inner
    Syn.TypeApp inner _ -> go aliases inner
    EffectDefer inner -> go aliases inner
    EffectPure inner -> go aliases inner
    Let mbId lvl v b ->
      let nm = identOf mbId lvl
          nextAliases = case localVarName v of
            Just src | Set.member src aliases -> Set.insert nm aliases
            _ -> Set.delete nm aliases
      in go aliases v && go nextAliases b
    EffectBind mbId lvl v b ->
      let nm = identOf mbId lvl
          nextAliases = case effectPureVar v of
            Just src | Set.member src aliases -> Set.insert nm aliases
            _ -> Set.delete nm aliases
      in go aliases v && go nextAliases b
    App fn args ->
      let argsArr = NonEmptyArray.toArray args
      in case directCallName currentMod fn of
        Just callNm | callNm == fnName ->
          case Array.index argsArr pIdx >>= localVarName of
            Just argNm -> Set.member argNm aliases && Array.all (go aliases) argsArr
            Nothing -> false
        _ -> go aliases fn && Array.all (go aliases) argsArr
    _ -> Array.all (go aliases) (exprChildren e)

-- | Hoist loop-invariant record field projections (`env.field`) out of a TCO
-- | loop body, peeling a zero-iteration exit guard when present so empty loops
-- | never touch record fields.
hoistInvariantRecordFields
  :: Map String String
  -> String
  -> Map String ExprType
  -> Map String (Array (Tuple String ExprType))
  -> Map String (Set Int)
  -> Map String ExprType
  -> String
  -> Array (Tuple String ExprType)
  -> NeutralExpr
  -> { decls :: Array { varName :: String, param :: String, prop :: String, ty :: ExprType, isBorrowStr :: Boolean }
     , declsCode :: String
     , body :: NeutralExpr
     , peelExit :: Maybe { exitCond :: NeutralExpr, exitArm :: NeutralExpr }
     }
hoistInvariantRecordFields renames currentMod aritiesMap _globalClassFields strBorrowFns _bound fnName paramPairs body =
  let
    identOf mbId lvl = case mbId of
      Just (Ident n) -> sanitizeIdent n
      Nothing -> "lvl_" <> show (unwrap lvl)
    effectPureVar e = case stripCodegenWrappers e of
      NeutralExpr (EffectPure inner) -> localVarName inner
      _ -> Nothing
    isRecTy ty = case unwrapType ty of
      Record _ -> true
      _ -> false
    invParams = Array.mapMaybe (\(Tuple idx (Tuple pNm pTy)) ->
      let p = sanitizeIdent pNm
      in if p /= "_" && (unwrapType pTy == Any || isRecTy pTy)
            && paramIsInvariantWithAliases currentMod fnName idx p body
         then Just { idx, p, ty: pTy }
         else Nothing
    ) (Array.mapWithIndex Tuple paramPairs)
    invParamMap = Map.fromFoldable (map (\ip -> Tuple ip.p ip.ty) invParams)
    invParamIdxMap = Map.fromFoldable (map (\ip -> Tuple ip.p ip.idx) invParams)
    -- Check whether every occurrence of invariant param `p` (and its `Let` /
    -- `EffectPure` / beta-redex aliases) in `body` is strictly a `GetProp`
    -- projection or the invariant argument `pIdx` of a direct self-call to
    -- `fnName`. When true, `p` is never moved, updated, or returned, so
    -- hoisting `Any` fields or `&str` borrows from `p` cannot interfere with
    -- Perceus uniqueness or borrowck.
    paramOnlyReadViaProps pIdx rootP = go (Set.singleton rootP)
      where
      bindBetaParams aliases ps argsArr =
        Array.foldl (\acc (Tuple (Tuple m l) a) ->
          let nm = identOf m l
          in case localVarName a of
            Just src | Set.member src aliases -> Set.insert nm acc
            _ -> Set.delete nm acc
        ) aliases (Array.zip ps argsArr)
      go aliases e@(NeutralExpr syn) = case syn of
        Typed _ inner -> go aliases inner
        Syn.TypeApp inner _ -> go aliases inner
        Accessor base (GetProp _) -> case localVarName base of
          Just v | Set.member v aliases -> true
          _ -> go aliases base
        Local mbId lvl -> not (Set.member (identOf mbId lvl) aliases)
        Let mbId lvl v b ->
          let nm = identOf mbId lvl
          in case localVarName v of
            Just src | Set.member src aliases -> go (Set.insert nm aliases) b
            _ -> go aliases v && go (Set.delete nm aliases) b
        EffectBind mbId lvl v b ->
          let nm = identOf mbId lvl
          in case effectPureVar v of
            Just src | Set.member src aliases -> go (Set.insert nm aliases) b
            _ -> go aliases v && go (Set.delete nm aliases) b
        Abs ps b ->
          let shadowed = Set.fromFoldable (map (\(Tuple m l) -> identOf m l) (NonEmptyArray.toArray ps))
          in go (Set.difference aliases shadowed) b
        UncurriedAbs ps b ->
          let shadowed = Set.fromFoldable (map (\(Tuple m l) -> identOf m l) ps)
          in go (Set.difference aliases shadowed) b
        UncurriedEffectAbs ps b ->
          let shadowed = Set.fromFoldable (map (\(Tuple m l) -> identOf m l) ps)
          in go (Set.difference aliases shadowed) b
        LetRec _ bs b ->
          let shadowed = Set.fromFoldable (map (\(Tuple (Ident r) _) -> sanitizeIdent r) (NonEmptyArray.toArray bs))
              nextAliases = Set.difference aliases shadowed
          in Array.all (\(Tuple _ rv) -> go nextAliases rv) (NonEmptyArray.toArray bs) && go nextAliases b
        App fn args ->
          let argsArr = NonEmptyArray.toArray args
          in case directCallName currentMod fn of
            Just callNm | callNm == fnName ->
              Array.all (\(Tuple i a) ->
                if i == pIdx then
                  case localVarName a of
                    Just argNm -> Set.member argNm aliases
                    Nothing -> false
                else go aliases a
              ) (Array.mapWithIndex Tuple argsArr)
            _ -> case stripCodegenWrappers fn of
              NeutralExpr (Abs ps b) | NonEmptyArray.length ps == Array.length argsArr ->
                let psArr = NonEmptyArray.toArray ps
                    nonAliasArgsOk = Array.all (\(Tuple _ a) -> case localVarName a of
                      Just src | Set.member src aliases -> true
                      _ -> go aliases a
                    ) (Array.zip psArr argsArr)
                in nonAliasArgsOk && go (bindBetaParams aliases psArr argsArr) b
              NeutralExpr (Branch bs def) ->
                let condsOk = Array.all (\(Pair c _) -> go aliases c) (NonEmptyArray.toArray bs)
                    armsOk = Array.all (\(Pair _ b) -> go aliases (NeutralExpr (App b args))) (NonEmptyArray.toArray bs)
                in condsOk && armsOk && go aliases (NeutralExpr (App def args))
              _ -> go aliases fn && Array.all (go aliases) argsArr
        _ -> Array.all (go aliases) (exprChildren e)
    readOnlyInvParams = Set.fromFoldable (Array.mapMaybe (\ip ->
      if paramOnlyReadViaProps ip.idx ip.p body then Just ip.p else Nothing
    ) invParams)
    -- Peel an immediate zero-iteration exit branch if present.
    peelCandidate = case stripCodegenWrappers body of
      NeutralExpr (Branch bs def) | [ Pair exitCond exitArm ] <- NonEmptyArray.toArray bs ->
        if not (exprMentionsCall fnName exitCond) && not (exprMentionsCall fnName exitArm) && exprMentionsCall fnName def
          then Just { exitCond, exitArm, stepArm: def }
          else Nothing
      _ -> Nothing
    exprMentionsCall target e = case stripCodegenWrappers e of
      NeutralExpr (Var _) -> directCallName currentMod e == Just target
      _ -> Array.any (exprMentionsCall target) (exprChildren e)
    primOp1ExpectedTy op = case op of
      OpIntNegate -> Int
      OpIntBitNot -> Int
      OpNumberNegate -> Number
      OpBooleanNot -> Boolean
      _ -> Any
    primOp2ExpectedTy op = case op of
      OpIntNum _ -> Int
      OpIntOrd _ -> Int
      OpIntBitAnd -> Int
      OpIntBitOr -> Int
      OpIntBitXor -> Int
      OpIntBitShiftLeft -> Int
      OpIntBitShiftRight -> Int
      OpIntBitZeroFillShiftRight -> Int
      OpNumberNum _ -> Number
      OpNumberOrd _ -> Number
      OpBooleanAnd -> Boolean
      OpBooleanOr -> Boolean
      OpBooleanOrd _ -> Boolean
      OpCharOrd _ -> Char
      OpStringAppend -> String
      OpStringOrd _ -> String
      _ -> Any
    -- Collect `(param, prop) -> fieldTy` across `targetExpr`, tracking `Let`,
    -- `EffectPure` (`ReaderT` `ask`), and immediate beta-redex aliases, plus
    -- primitive operand types from enclosing `PrimOp`s.
    collectProps :: Map String String -> NeutralExpr -> Map (Tuple String String) ExprType
    collectProps initAl = go initAl Any
      where
      mergeTy a b = case unwrapType a, unwrapType b of
        Any, _ -> b
        _, Any -> a
        ta, tb | ta == tb -> a
        _, _ -> Any
      mergeMap = Map.unionWith mergeTy
      fieldTyFor rootP k annTy expTy =
        let staticTy = case Map.lookup rootP invParamMap of
              Just (Record (Row ps _)) -> fromMaybe Any (Array.findMap (\(Tuple pk pt) -> if pk == k then Just pt else Nothing) ps)
              _ -> Any
        in mergeTy (mergeTy annTy staticTy) expTy
      bindBetaMap aliases ps argsArr =
        Array.foldl (\acc (Tuple (Tuple m l) a) ->
          let nm = identOf m l
          in case localVarName a >>= \src -> Map.lookup src aliases of
            Just rootP -> Map.insert nm rootP acc
            Nothing -> Map.delete nm acc
        ) aliases (Array.zip ps argsArr)
      go aliases expTy e@(NeutralExpr syn) = case syn of
        Typed ty inner -> case stripCodegenWrappers inner of
          NeutralExpr (Accessor base (GetProp k))
            | Just v <- localVarName base
            , Just rootP <- Map.lookup v aliases ->
                Map.singleton (Tuple rootP k) (fieldTyFor rootP k ty expTy)
          _ -> go aliases (mergeTy ty expTy) inner
        Syn.TypeApp inner _ -> go aliases expTy inner
        Accessor base (GetProp k)
          | Just v <- localVarName base
          , Just rootP <- Map.lookup v aliases ->
              Map.singleton (Tuple rootP k) (fieldTyFor rootP k Any expTy)
        PrimOp (Op1 op a) -> go aliases (primOp1ExpectedTy op) a
        PrimOp (Op2 op a b) ->
          let opTy = primOp2ExpectedTy op
          in mergeMap (go aliases opTy a) (go aliases opTy b)
        App fn args ->
          let argsArr = NonEmptyArray.toArray args
          in case stripCodegenWrappers fn of
            NeutralExpr (Abs ps b) | NonEmptyArray.length ps == Array.length argsArr ->
              let psArr = NonEmptyArray.toArray ps
                  argsMap = Array.foldl (\acc a -> mergeMap acc (go aliases Any a)) Map.empty argsArr
              in mergeMap argsMap (go (bindBetaMap aliases psArr argsArr) Any b)
            NeutralExpr (Branch bs def) ->
              let condsMap = Array.foldl (\acc (Pair c _) -> mergeMap acc (go aliases Boolean c)) Map.empty (NonEmptyArray.toArray bs)
                  armsMap = Array.foldl (\acc (Pair _ b) -> mergeMap acc (go aliases Any (NeutralExpr (App b args)))) Map.empty (NonEmptyArray.toArray bs)
              in mergeMap (mergeMap condsMap armsMap) (go aliases Any (NeutralExpr (App def args)))
            _ -> Array.foldl (\acc a -> mergeMap acc (go aliases Any a)) (go aliases Any fn) argsArr
        Let mbId lvl v b ->
          let nm = identOf mbId lvl
              nextAliases = case localVarName v >>= \src -> Map.lookup src aliases of
                Just rootP -> Map.insert nm rootP aliases
                Nothing -> Map.delete nm aliases
          in mergeMap (go aliases Any v) (go nextAliases Any b)
        EffectBind mbId lvl v b ->
          let nm = identOf mbId lvl
              nextAliases = case effectPureVar v >>= \src -> Map.lookup src aliases of
                Just rootP -> Map.insert nm rootP aliases
                Nothing -> Map.delete nm aliases
          in mergeMap (go aliases Any v) (go nextAliases Any b)
        Abs ps b ->
          let shadowed = Set.fromFoldable (map (\(Tuple m l) -> identOf m l) (NonEmptyArray.toArray ps))
              nextAliases = Array.foldl (flip Map.delete) aliases (Array.fromFoldable shadowed)
          in go nextAliases Any b
        UncurriedAbs ps b ->
          let shadowed = Set.fromFoldable (map (\(Tuple m l) -> identOf m l) ps)
              nextAliases = Array.foldl (flip Map.delete) aliases (Array.fromFoldable shadowed)
          in go nextAliases Any b
        UncurriedEffectAbs ps b ->
          let shadowed = Set.fromFoldable (map (\(Tuple m l) -> identOf m l) ps)
              nextAliases = Array.foldl (flip Map.delete) aliases (Array.fromFoldable shadowed)
          in go nextAliases Any b
        LetRec _ bs b ->
          let shadowed = Set.fromFoldable (map (\(Tuple (Ident r) _) -> sanitizeIdent r) (NonEmptyArray.toArray bs))
              nextAliases = Array.foldl (flip Map.delete) aliases (Array.fromFoldable shadowed)
          in Array.foldl (\acc (Tuple _ rv) -> mergeMap acc (go nextAliases Any rv)) (go nextAliases Any b) (NonEmptyArray.toArray bs)
        _ -> Array.foldl (\acc ch -> mergeMap acc (go aliases Any ch)) Map.empty (exprChildren e)
    initAliases = Map.fromFoldable (map (\ip -> Tuple ip.p ip.p) invParams)
    foundMap = collectProps initAliases body
    -- Filter to fields guaranteed safe to hoist: either peeled exit guard protects 0-iter
    -- calls, or static Record type contains the field.
    exitUsesAnyHoisted = case peelCandidate of
      Just pe ->
        let ecMap = collectProps initAliases pe.exitCond
            eaMap = collectProps initAliases pe.exitArm
        in not (Map.isEmpty ecMap) || not (Map.isEmpty eaMap)
      Nothing -> true
    canPeel = isJust peelCandidate && not exitUsesAnyHoisted
    staticHasField p k = case Map.lookup p invParamMap of
      Just (Record (Row ps _)) -> Array.any (\(Tuple pk _) -> pk == k) ps
      _ -> false
    isCopyScalarTy ty = case unwrapType ty of
      Int -> true
      Number -> true
      Boolean -> true
      Char -> true
      _ -> false
    eligibleEntries = Array.filter (\(Tuple (Tuple p k) rawTy) ->
      (canPeel || staticHasField p k)
      && (isCopyScalarTy rawTy || Set.member p readOnlyInvParams)
    ) (Map.toUnfoldable foundMap)
    usedNames = Set.union (boundNames body) (Set.fromFoldable (map (sanitizeIdent <<< (\(Tuple p _) -> p)) paramPairs))
    rawDecls = Array.mapWithIndex (\i (Tuple (Tuple p k) rawTy) ->
      let vName = "__inv_" <> p <> "_" <> fieldBase renames k
          normTy = case unwrapType rawTy of
            Int -> Int
            Number -> Number
            Boolean -> Boolean
            Char -> Char
            String -> String
            _ -> Any
      in { varName: vName, param: p, prop: k, ty: normTy, lvl: Level (-800 - i) }
    ) (Array.filter (\(Tuple (Tuple p k) _) -> not (Set.member ("__inv_" <> p <> "_" <> fieldBase renames k) usedNames)) eligibleEntries)
    declMap = Map.fromFoldable (map (\d -> Tuple (Tuple d.param d.prop) d) rawDecls)
    rewriteProps :: Map String String -> NeutralExpr -> NeutralExpr
    rewriteProps aliases = go
      where
      go (NeutralExpr syn) = case syn of
        Typed ty inner -> case stripCodegenWrappers inner of
          NeutralExpr (Accessor base (GetProp k))
            | Just v <- localVarName base
            , Just rootP <- Map.lookup v aliases
            , Just d <- Map.lookup (Tuple rootP k) declMap ->
                NeutralExpr (Typed ty (NeutralExpr (Typed d.ty (NeutralExpr (Local (Just (Ident d.varName)) d.lvl)))))
          _ -> NeutralExpr (Typed ty (go inner))
        Accessor base (GetProp k)
          | Just v <- localVarName base
          , Just rootP <- Map.lookup v aliases
          , Just d <- Map.lookup (Tuple rootP k) declMap ->
              NeutralExpr (Typed d.ty (NeutralExpr (Local (Just (Ident d.varName)) d.lvl)))
        App fn args ->
          let argsArr = NonEmptyArray.toArray args
          in if directCallName currentMod fn == Just fnName then
               let newArgs = NonEmptyArray.fromArray $ Array.mapWithIndex (\i a ->
                     case localVarName a >>= \v -> Map.lookup v aliases of
                       Just rootP | Map.lookup rootP invParamIdxMap == Just i ->
                         NeutralExpr (Local (Just (Ident rootP)) (Level 0))
                       _ -> go a
                   ) argsArr
               in NeutralExpr (App (go fn) (fromMaybe args newArgs))
             else case stripCodegenWrappers fn of
               NeutralExpr (Abs ps b) | NonEmptyArray.length ps == Array.length argsArr ->
                 let psArr = NonEmptyArray.toArray ps
                     nextAliases = Array.foldl (\acc (Tuple (Tuple m l) a) ->
                       let nm = identOf m l
                       in case localVarName a >>= \src -> Map.lookup src aliases of
                         Just rootP -> Map.insert nm rootP acc
                         Nothing -> Map.delete nm acc
                     ) aliases (Array.zip psArr argsArr)
                 in NeutralExpr (App (NeutralExpr (Abs ps (rewriteProps nextAliases b))) (map go args))
               _ -> NeutralExpr (App (go fn) (map go args))
        Let mbId lvl v b ->
          let nm = identOf mbId lvl
              isAlias = isJust (localVarName v >>= \src -> Map.lookup src aliases)
              nextAliases = case localVarName v >>= \src -> Map.lookup src aliases of
                Just rootP -> Map.insert nm rootP aliases
                Nothing -> Map.delete nm aliases
              b' = rewriteProps nextAliases b
          in if isAlias && not (Set.member nm (freeVariables b')) then b'
             else NeutralExpr (Let mbId lvl (go v) b')
        EffectBind mbId lvl v b ->
          let nm = identOf mbId lvl
              nextAliases = case effectPureVar v >>= \src -> Map.lookup src aliases of
                Just rootP -> Map.insert nm rootP aliases
                Nothing -> Map.delete nm aliases
          in NeutralExpr (EffectBind mbId lvl (go v) (rewriteProps nextAliases b))
        Abs ps b ->
          let shadowed = Set.fromFoldable (map (\(Tuple m l) -> identOf m l) (NonEmptyArray.toArray ps))
              nextAliases = Array.foldl (flip Map.delete) aliases (Array.fromFoldable shadowed)
          in NeutralExpr (Abs ps (rewriteProps nextAliases b))
        UncurriedAbs ps b ->
          let shadowed = Set.fromFoldable (map (\(Tuple m l) -> identOf m l) ps)
              nextAliases = Array.foldl (flip Map.delete) aliases (Array.fromFoldable shadowed)
          in NeutralExpr (UncurriedAbs ps (rewriteProps nextAliases b))
        UncurriedEffectAbs ps b ->
          let shadowed = Set.fromFoldable (map (\(Tuple m l) -> identOf m l) ps)
              nextAliases = Array.foldl (flip Map.delete) aliases (Array.fromFoldable shadowed)
          in NeutralExpr (UncurriedEffectAbs ps (rewriteProps nextAliases b))
        LetRec l bs b ->
          let shadowed = Set.fromFoldable (map (\(Tuple (Ident r) _) -> sanitizeIdent r) (NonEmptyArray.toArray bs))
              nextAliases = Array.foldl (flip Map.delete) aliases (Array.fromFoldable shadowed)
          in NeutralExpr (LetRec l (map (\(Tuple n rv) -> Tuple n (rewriteProps nextAliases rv)) bs) (rewriteProps nextAliases b))
        _ -> NeutralExpr (map go syn)
    rewrittenBody = if Array.null rawDecls then body else rewriteProps initAliases body
    finalDecls = map (\d ->
      let isBStr = d.ty == String && strVarIsBorrowSafe currentMod aritiesMap strBorrowFns Nothing d.varName rewrittenBody
          effTy = if d.ty == String && not isBStr then Any else d.ty
      in { varName: d.varName, param: d.param, prop: d.prop, ty: effTy, isBorrowStr: isBStr }
    ) rawDecls
    emitDecl d =
      let fb = fieldBase renames d.prop
      in case d.ty of
        Int -> "let " <> d.varName <> ": i64 = ((&" <> d.param <> ").__purust_borrow_" <> fb <> "()).unwrap_int();\n    "
        Number -> "let " <> d.varName <> ": f64 = ((&" <> d.param <> ").__purust_borrow_" <> fb <> "()).unwrap_number();\n    "
        Boolean -> "let " <> d.varName <> ": bool = ((&" <> d.param <> ").__purust_borrow_" <> fb <> "()).unwrap_bool();\n    "
        Char -> "let " <> d.varName <> ": char = ((&" <> d.param <> ").__purust_borrow_" <> fb <> "()).unwrap_char();\n    "
        String | d.isBorrowStr -> "let " <> d.varName <> "_guard = (&" <> d.param <> ").__purust_borrow_" <> fb <> "();\n    let " <> d.varName <> ": &str = (" <> d.varName <> "_guard).unwrap_string_ref();\n    "
        _ -> "let " <> d.varName <> ": crate::UnknownType = (" <> d.param <> ").get_" <> fb <> "();\n    "
    declsCode = String.joinWith "" (map emitDecl finalDecls)
    peelExit = if canPeel && not (Array.null finalDecls)
      then map (\pe -> { exitCond: pe.exitCond, exitArm: pe.exitArm }) peelCandidate
      else Nothing
  in if Array.null finalDecls
     then { decls: [], declsCode: "", body, peelExit: Nothing }
     else { decls: finalDecls, declsCode, body: rewrittenBody, peelExit }
