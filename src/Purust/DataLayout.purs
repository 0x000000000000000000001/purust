-- | Identifies value enums, opaque foreign types, and native handle layouts.
module Purust.DataLayout (ValueEnums, isNullaryEnum, isSmallCopyEnum, valueEnumsForModule, valueEnumsForModules, opaqueEmptyTypesForModules, opaqueTypeSynonymsForSource, isValueEnum, isOpaqueForeignType, opaqueForeignTypeKey, foreignHandleKey, isForeignHandle, isArrayBufferType, isUint8ArrayType, isNativeBytesType) where

import Prelude

import Data.Array as Array
import Data.Foldable (class Foldable, all, foldl)
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe)
import Data.Newtype (unwrap)
import Data.Set (Set)
import Data.Set as Set
import Data.String as String
import Data.String.CodeUnits as SCU
import Data.String.Pattern (Pattern(..), Replacement(..))
import Data.Tuple (Tuple(..))
import PureScript.Backend.Optimizer.CoreFn (DataDecl, ExprType(..), Module(..))

-- Use qualified type names, in the same module namespace as Rust emission.
type ValueEnums = Set (Tuple String String)

moduleKey :: String -> String
moduleKey = String.replaceAll (Pattern ".") (Replacement "_")

valueEnumsForModule :: forall a. Module a -> ValueEnums
valueEnumsForModule (Module mod) =
  Set.fromFoldable $ map (\decl -> Tuple (moduleKey (unwrap mod.name)) decl.name)
    (Array.filter isNullaryEnum mod.dataDecls)

-- All modules, including FFI signatures, must share the same representation.
valueEnumsForModules :: forall f a. Foldable f => f (Module a) -> ValueEnums
valueEnumsForModules = foldl (\acc mod -> Set.union acc (valueEnumsForModule mod)) Set.empty

isValueEnum :: ValueEnums -> String -> String -> Boolean
isValueEnum enums modName typeName = memberLayoutImpl memberLayoutPure (Set.toMap enums) modName typeName

-- Expose the concrete Map at the FFI boundary: Set's erased newtype must not
-- turn this parameter (or its fallback callback) into an opaque runtime Value.
foreign import memberLayoutImpl
  :: (Map.Map (Tuple String String) Unit -> String -> String -> Boolean)
  -> Map.Map (Tuple String String) Unit -> String -> String -> Boolean

memberLayoutPure :: Map.Map (Tuple String String) Unit -> String -> String -> Boolean
memberLayoutPure enums modName typeName = Map.member (Tuple (moduleKey modName) typeName) enums

-- Foreign data types without a native Rust binding have no constructors and no
-- finite layout: values of the type are whatever unsafeCoerce moved in. They
-- share the layout-fact set under a marker that cannot collide with a type
-- name, so code generation maps them to the boxed runtime Value.
opaqueForeignTypeKey :: String -> String -> Tuple String String
opaqueForeignTypeKey modName typeName = Tuple (moduleKey modName) (opaqueForeignTypeMarker <> typeName)

isOpaqueForeignType :: ValueEnums -> String -> String -> Boolean
isOpaqueForeignType enums modName typeName = isValueEnum enums modName (opaqueForeignTypeMarker <> typeName)

-- Native FFI owns the dynamic ABI of foreign data handles. Preserve its nested
-- Class carrier even when generated algebraic data uses an unsized shared owner.
foreignHandleKey :: String -> String -> Tuple String String
foreignHandleKey modName typeName = Tuple (moduleKey modName) ("$foreign$" <> typeName)

isForeignHandle :: ValueEnums -> String -> String -> Boolean
isForeignHandle enums modName typeName = isValueEnum enums modName ("$foreign$" <> typeName)

-- Data types declared without constructors have no native layout: no value can
-- be built, so any value present must have crossed unsafeCoerce or FFI and is a
-- boxed runtime Value. Foreign imports never appear in dataDecls, so their own
-- scan keeps deciding whether a native FFI layout exists.
opaqueEmptyTypesForModule :: forall a. Module a -> ValueEnums
opaqueEmptyTypesForModule (Module mod) =
  Set.fromFoldable $ map (\decl -> opaqueForeignTypeKey (unwrap mod.name) decl.name)
    (Array.filter (Array.null <<< _.constructors) mod.dataDecls)

opaqueEmptyTypesForModules :: forall f a. Foldable f => f (Module a) -> ValueEnums
opaqueEmptyTypesForModules = foldl (\acc mod -> Set.union acc (opaqueEmptyTypesForModule mod)) Set.empty

-- Poly-kinded or unexpanded type synonyms (`type Foo a = ...`) never emit a
-- Rust enum or struct in their defining module. Mark them opaque so residual
-- TAST references fall back to `crate::UnknownType` instead of emitting a
-- missing Rust type path. Callers pass the real data/class names defined in
-- the module so comments mentioning `type X` can never shadow a real type.
opaqueTypeSynonymsForSource :: String -> Set String -> String -> ValueEnums
opaqueTypeSynonymsForSource modName definedTypes source =
  Set.fromFoldable $ Array.mapMaybe parseLine (String.split (Pattern "\n") source)
  where
  parseLine line = case String.stripPrefix (Pattern "type ") line of
    Nothing -> Nothing
    Just rest ->
      let
        name = SCU.takeWhile isIdentChar (String.trim rest)
      in
        case SCU.charAt 0 name of
          Just first | first >= 'A' && first <= 'Z' && not (Set.member name definedTypes) ->
            Just (opaqueForeignTypeKey modName name)
          _ -> Nothing
  isIdentChar c =
    (c >= 'A' && c <= 'Z')
      || (c >= 'a' && c <= 'z')
      || (c >= '0' && c <= '9')
      || c == '_'
      || c == '\''

opaqueForeignTypeMarker :: String
opaqueForeignTypeMarker = "$opaque$"

-- Eligibility comes from the TAST declaration, independently of constructor
-- names or uses. Empty declarations stay on the existing layout path.
isNullaryEnum :: DataDecl -> Boolean
isNullaryEnum decl =
  not (Array.null decl.constructors) && all (Array.null <<< _.fields) decl.constructors

-- | Non-recursive monomorphic ADT whose constructors carry at most 2 small
-- | primitive Copy fields (`Int`, `Number`, `Boolean`, `Char`, `Unit`).
isSmallCopyEnum :: DataDecl -> Boolean
isSmallCopyEnum decl =
  Array.null decl.vars
    && not (Array.null decl.constructors)
    && all (\ctor -> Array.length ctor.fields <= 2 && all isCopyPrimField ctor.fields) decl.constructors
  where
  isCopyPrimField = case _ of
    Int -> true
    Number -> true
    Boolean -> true
    Char -> true
    Unit -> true
    _ -> false

peelAdtWithArgs :: ExprType -> Maybe { name :: String, fqn :: Array String, args :: Array ExprType }
peelAdtWithArgs ty = go ty []
  where
  go t acc = case t of
    ForAll _ inner -> go inner acc
    TypeApp fn args -> go fn (args <> acc)
    ADT name fqn args -> Just { name, fqn, args: args <> acc }
    _ -> Nothing

adtQualifiedKey :: { name :: String, fqn :: Array String, args :: Array ExprType } -> Tuple String String
adtQualifiedKey adt =
  let
    modName = moduleKey (String.joinWith "_" (Array.dropEnd 1 adt.fqn))
    actualName = fromMaybe adt.name (Array.last adt.fqn)
  in Tuple modName actualName

-- | Standard PureScript `Data.ArrayBuffer.Types.ArrayBuffer`.
isArrayBufferType :: ExprType -> Boolean
isArrayBufferType ty = case peelAdtWithArgs ty of
  Just adt ->
    adtQualifiedKey adt == Tuple "Data_ArrayBuffer_Types" "ArrayBuffer"
      && Array.null adt.args
  Nothing -> false

-- | Standard PureScript `Data.ArrayBuffer.Types.Uint8Array` (`ArrayView Uint8`).
isUint8ArrayType :: ExprType -> Boolean
isUint8ArrayType ty = case peelAdtWithArgs ty of
  Just adt ->
    adtQualifiedKey adt == Tuple "Data_ArrayBuffer_Types" "ArrayView"
      && case adt.args of
           [ elemTy ] -> case peelAdtWithArgs elemTy of
             Just elemAdt ->
               adtQualifiedKey elemAdt == Tuple "Data_ArrayBuffer_Types" "Uint8"
                 && Array.null elemAdt.args
             Nothing -> false
           _ -> false
  Nothing -> false

-- | Canonical binary types backed natively by `std::rc::Rc<Vec<u8>>`
-- | (rewritten to `std::sync::Arc<Vec<u8>>` in `--threaded` mode).
isNativeBytesType :: ExprType -> Boolean
isNativeBytesType ty = isArrayBufferType ty || isUint8ArrayType ty
