-- | PureScript ExprType unwrapping, Rust type rendering, arity, and closed-record shape lookup.
module Purust.CodeGen.TypeRepr.Render
  ( unwrapType
  , isFloat32Type
  , float32ExprType
  , codegenExprTypeWithValueEnumsPure
  , closedRecordStruct
  , extractAllArgTypes
  , extractFinalRetType
  , getTyPrefix
  , uncurriedFnArity
  , uncurriedFnSignature
  , getArity
  ) where

import Prelude
import Data.Array as Array
import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe)
import Data.Set as Set
import Data.String as String
import Data.String.Pattern (Pattern(..), Replacement(..))
import Data.Tuple (Tuple(..))
import PureScript.Backend.Optimizer.CoreFn (ExprType(..), ModuleName(..), Qualified(..))
import PureScript.Backend.Optimizer.CoreFn as CoreFn
import Purust.Analysis.RecordLayouts (TypedRecordLayouts, resolveSpecializedRecordStruct)
import Purust.CodeGen.Prelude (maxNativeFunctionArity)
import Purust.CodeGen.TypeRepr.Names (recordStructNameReference, sanitizeIdentPure)
import Purust.DataLayout (isNativeBytesType, isOpaqueForeignType, isValueEnum)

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

isFloat32Type :: ExprType -> Boolean
isFloat32Type ty = case unwrapType ty of
  ADT "Data.Float32.Float32" _ _ -> true
  ADT _ [ "Data", "Float32", "Float32" ] _ -> true
  _ -> false

float32ExprType :: ExprType
float32ExprType = ADT "Float32" [ "Data", "Float32", "Float32" ] []

codegenExprTypeWithValueEnumsPure :: Map (Tuple String String) Unit -> String -> Boolean -> ExprType -> String
codegenExprTypeWithValueEnumsPure enums currentMod _ ty =
  if isNativeBytesType ty then "std::rc::Rc<Vec<u8>>"
  else case unwrapType ty of
  Unit -> "()"
  Int -> "i64"
  Boolean -> "bool"
  Number -> "f64"
  String -> "purust_core::PursString"
  Char -> "char"
  ADT className fqn _ -> 
    let modName = String.replaceAll (Pattern ".") (Replacement "_") (String.joinWith "_" (Array.dropEnd 1 fqn))
        actualClassName = fromMaybe className (Array.last fqn)
    -- Pipes' recursive newtype X = X X has no finite inhabitant and no
    -- dataDecl layout. Use the native empty type, not a missing Rc<X>.
    in if actualClassName == "Void" || (modName == "Pipes_Internal" && actualClassName == "X") then "purust_core::Void"
       else if modName == "Data_Float32" && actualClassName == "Float32" then "f32"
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
             (if modName == currentMod then "crate::" else "Purs_" <> modName <> "::") <> sanitizeIdentPure actualClassName
           else if modName == currentMod then "std::rc::Rc<crate::" <> sanitizeIdentPure actualClassName <> ">"
           else "std::rc::Rc<Purs_" <> modName <> "::" <> sanitizeIdentPure actualClassName <> ">"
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

closedRecordStruct :: TypedRecordLayouts -> Map.Map String String -> Set.Set String -> ExprType -> Maybe { structName :: String, fieldSet :: Set.Set String }
closedRecordStruct typedLayouts renames knownShapes ty = case unwrapType ty of
  Record (Row rowFields Nothing) ->
    let sortedFields = Array.sortWith (\(Tuple k _) -> k) rowFields
        labels = Array.nub (map (\(Tuple k _) -> k) sortedFields)
        shapeKey = String.joinWith "," labels
        baseName = recordStructNameReference renames labels
        structName =
          if Array.length labels == Array.length sortedFields
          then resolveSpecializedRecordStruct typedLayouts baseName (map (\(Tuple k t) -> Tuple k (unwrapType t)) sortedFields)
          else baseName
    in if not (Array.null labels) && baseName /= "Record_a" && Set.member shapeKey knownShapes
         then Just { structName, fieldSet: Set.fromFoldable labels }
         else Nothing
  _ -> Nothing

extractAllArgTypes :: ExprType -> Array ExprType
extractAllArgTypes ty = case unwrapType ty of
  Func args _ -> args
  _ -> []

extractFinalRetType :: ExprType -> ExprType
extractFinalRetType ty = case unwrapType ty of
  Func _ retTy -> retTy
  other -> other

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

-- Higher-order function parameters (taking or returning another function)
-- should stay boxed as `Any` across uncurried `FnN` companions: unboxing
-- `Value -> Func1<Func1<...>>` and re-boxing back into `Value::TypedFunc`
-- allocates nested `Rc` adapter closures on every call.
normalizeUncurriedParamTy :: ExprType -> ExprType
normalizeUncurriedParamTy ty = case unwrapType ty of
  Func args ret | Array.any isFuncTy args || isFuncTy ret -> Any
  _ -> ty
  where
  isFuncTy t = case unwrapType t of
    Func _ _ -> true
    _ -> false

uncurriedFnSignature :: ExprType -> Maybe { argTypes :: Array ExprType, retType :: ExprType }
uncurriedFnSignature ty = case unwrapType ty of
  ADT _ fqn typeArgs
    | Just n <- uncurriedFnArity fqn typeArgs ->
        Just
          { argTypes: map normalizeUncurriedParamTy (Array.take n typeArgs)
          , retType: normalizeUncurriedParamTy (fromMaybe Any (Array.last typeArgs))
          }
  _ -> Nothing

-- Direct subexpressions, used by the conservative scans below. Unlisted
-- constructors have no expression children.

getArity :: ExprType -> Int
getArity (ForAll _ t) = getArity t
getArity (ConstrainedType cs t) = Array.length cs + getArity t
getArity (Func args t) = Array.length args + getArity t
getArity _ = 0
