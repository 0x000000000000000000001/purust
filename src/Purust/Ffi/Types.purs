-- | PureScript type classifiers, record-struct field matching, and Rust type/generic resolution for idiomatic FFI.
module Purust.Ffi.Types
  ( IdiomaticFfiConfig
  , peelForAll
  , asAdt
  , adtModAndName
  , asEffect
  , asEffectFnAff
  , asUncurriedEffectFn
  , asUncurriedPureFn
  , asMaybe
  , asNullable
  , asEither
  , asTuple
  , asArrayElem
  , asClosedRecord
  , isPsChar
  , isPsString
  , isPsUnit
  , isPsBytes
  , isPsArrayBuffer
  , isPsUint8Array
  , matchStructFields
  , resolveAlias
  , resolveAliasWith
  , resolveFnTypes
  , resolveRustTy
  , resolveRustTyWith
  , fnTurbofish
  , opaqueHandleSet
  ) where

import Prelude

import Data.Array as Array
import Data.Foldable (foldl)
import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe)
import Data.Set (Set)
import Data.Set as Set
import Data.String as String
import Data.String.CodeUnits as SCU
import Data.String.Pattern (Pattern(..), Replacement(..))
import Data.Tuple (Tuple(..))
import PureScript.Backend.Optimizer.CoreFn (ExprType(..))
import Purust.DataLayout (ValueEnums, isArrayBufferType, isNativeBytesType, isUint8ArrayType)
import Purust.Ffi.Parser (ParsedRustFile, RustFn, RustParam, RustTy(..))

type IdiomaticFfiConfig =
  { modName :: String
  , modPrefix :: String
  , threaded :: Boolean
  , valueEnums :: ValueEnums
  , fieldRenames :: Map String String
  , knownRecordShapes :: Set String
  , foreignDataNames :: Array String
  }

peelForAll :: ExprType -> ExprType
peelForAll = case _ of
  ForAll _ t -> peelForAll t
  t -> t

asAdt :: ExprType -> Maybe { name :: String, fqn :: Array String, args :: Array ExprType }
asAdt ty = go ty []
  where
  go t acc = case t of
    ForAll _ inner -> go inner acc
    TypeApp fn args -> go fn (args <> acc)
    ADT name fqn args -> Just { name, fqn, args: args <> acc }
    _ -> Nothing

adtModAndName :: { name :: String, fqn :: Array String, args :: Array ExprType } -> Tuple String String
adtModAndName adt =
  let
    modName = String.replaceAll (Pattern ".") (Replacement "_") (String.joinWith "_" (Array.dropEnd 1 adt.fqn))
    actualName = fromMaybe adt.name (Array.last adt.fqn)
  in Tuple modName actualName

asEffect :: IdiomaticFfiConfig -> ExprType -> Maybe ExprType
asEffect cfg ty = case asAdt ty of
  Just adt -> case adtModAndName adt of
    Tuple "Effect" "Effect" -> Array.head adt.args
    Tuple mod "Effect" | mod == cfg.modName && Array.elem "Effect" cfg.foreignDataNames ->
      Array.head adt.args
    _ -> Nothing
  Nothing -> Nothing

asEffectFnAff :: ExprType -> Maybe ExprType
asEffectFnAff ty = case asAdt ty of
  Just adt -> case adtModAndName adt of
    Tuple "Effect_Aff_Compat" "EffectFnAff" -> Array.head adt.args
    _ -> Nothing
  Nothing -> Nothing

asUncurriedEffectFn :: ExprType -> Maybe { arity :: Int, args :: Array ExprType, ret :: ExprType }
asUncurriedEffectFn ty = case asAdt ty of
  Just adt -> case adtModAndName adt of
    Tuple "Effect_Uncurried" name -> case parseSmallArity "EffectFn" name of
      Just arity | Array.length adt.args == arity + 1 ->
        Just { arity, args: Array.take arity adt.args, ret: fromMaybe Any (Array.last adt.args) }
      _ -> Nothing
    _ -> Nothing
  Nothing -> Nothing

asUncurriedPureFn :: ExprType -> Maybe { arity :: Int, args :: Array ExprType, ret :: ExprType }
asUncurriedPureFn ty = case asAdt ty of
  Just adt -> case adtModAndName adt of
    Tuple "Data_Function_Uncurried" name -> case parseSmallArity "Fn" name of
      Just arity | Array.length adt.args == arity + 1 ->
        Just { arity, args: Array.take arity adt.args, ret: fromMaybe Any (Array.last adt.args) }
      _ -> Nothing
    _ -> Nothing
  Nothing -> Nothing

parseSmallArity :: String -> String -> Maybe Int
parseSmallArity prefix name = case String.stripPrefix (Pattern prefix) name of
  Just "1" -> Just 1
  Just "2" -> Just 2
  Just "3" -> Just 3
  Just "4" -> Just 4
  Just "5" -> Just 5
  Just "6" -> Just 6
  Just "7" -> Just 7
  Just "8" -> Just 8
  Just "9" -> Just 9
  Just "10" -> Just 10
  _ -> Nothing

asMaybe :: ExprType -> Maybe ExprType
asMaybe ty = case asAdt ty of
  Just adt -> case adtModAndName adt of
    Tuple "Data_Maybe" "Maybe" -> Just (fromMaybe Any (Array.head adt.args))
    _ -> Nothing
  Nothing -> Nothing

asNullable :: ExprType -> Maybe ExprType
asNullable ty = case asAdt ty of
  Just adt -> case adtModAndName adt of
    Tuple "Data_Nullable" "Nullable" -> Just (fromMaybe Any (Array.head adt.args))
    _ -> Nothing
  Nothing -> Nothing

asEither :: ExprType -> Maybe { left :: ExprType, right :: ExprType }
asEither ty = case asAdt ty of
  Just adt -> case adtModAndName adt of
    Tuple "Data_Either" "Either" ->
      Just
        { left: fromMaybe Any (Array.index adt.args 0)
        , right: fromMaybe Any (Array.index adt.args 1)
        }
    _ -> Nothing
  Nothing -> Nothing

asTuple :: ExprType -> Maybe { fst :: ExprType, snd :: ExprType }
asTuple ty = case asAdt ty of
  Just adt -> case adtModAndName adt of
    Tuple "Data_Tuple" "Tuple" ->
      Just
        { fst: fromMaybe Any (Array.index adt.args 0)
        , snd: fromMaybe Any (Array.index adt.args 1)
        }
    _ -> Nothing
  Nothing -> Nothing

asArrayElem :: ExprType -> Maybe ExprType
asArrayElem ty = case peelForAll ty of
  Array elem -> Just elem
  other -> case asAdt other of
    Just adt -> case adtModAndName adt of
      Tuple "Prim" "Array" -> Array.head adt.args
      _ -> Nothing
    Nothing -> Nothing

asClosedRecord :: ExprType -> Maybe (Array (Tuple String ExprType))
asClosedRecord ty = case peelForAll ty of
  Record (Row fields Nothing) -> Just (dedupeRowFields fields)
  other -> case asAdt other of
    Just adt -> case adtModAndName adt of
      Tuple "Prim" "Record" -> case Array.head adt.args of
        Just (Row fields Nothing) -> Just (dedupeRowFields fields)
        _ -> Nothing
      _ -> Nothing
    Nothing -> Nothing
  where
  dedupeRowFields fs =
    let
      step acc (Tuple k v) =
        if Array.any (\(Tuple k' _) -> k' == k) acc then acc else Array.snoc acc (Tuple k v)
    in foldl step [] fs

isPsChar :: ExprType -> Boolean
isPsChar ty = case peelForAll ty of
  Char -> true
  other -> case asAdt other of
    Just adt -> adtModAndName adt == Tuple "Prim" "Char"
    Nothing -> false

isPsString :: ExprType -> Boolean
isPsString ty = case peelForAll ty of
  String -> true
  other -> case asAdt other of
    Just adt -> adtModAndName adt == Tuple "Prim" "String"
    Nothing -> false

isPsUnit :: ExprType -> Boolean
isPsUnit ty = case peelForAll ty of
  Unit -> true
  other -> case asAdt other of
    Just adt -> case adtModAndName adt of
      Tuple "Data_Unit" "Unit" -> true
      Tuple "Prim" "Unit" -> true
      _ -> false
    Nothing -> false

isPsBytes :: ExprType -> Boolean
isPsBytes = isNativeBytesType

isPsArrayBuffer :: ExprType -> Boolean
isPsArrayBuffer = isArrayBufferType

isPsUint8Array :: ExprType -> Boolean
isPsUint8Array = isUint8ArrayType

--------------------------------------------------------------------------------
-- Field Name Matching (exact camelCase OR unambiguous snake_case)
--------------------------------------------------------------------------------

toSnakeCase :: String -> String
toSnakeCase s = String.joinWith "" $ Array.mapWithIndex (\i c ->
  let lower = String.toLower (SCU.singleton c)
  in if c >= 'A' && c <= 'Z' && i > 0 then "_" <> lower else lower
) (SCU.toCharArray s)

stripRawPrefix :: String -> String
stripRawPrefix s = fromMaybe s (String.stripPrefix (Pattern "r#") s)

matchStructFields
  :: Array (Tuple String ExprType)
  -> Array RustParam
  -> Maybe (Array { psName :: String, psTy :: ExprType, rustField :: String, rustTy :: RustTy })
matchStructFields psFields rustFields
  | Array.length psFields /= Array.length rustFields = Nothing
  | otherwise =
      let
        matchOne (Tuple psName psTy) =
          let
            exact = Array.filter (\rf -> stripRawPrefix rf.name == psName) rustFields
            snake = toSnakeCase psName
            bySnake = Array.filter (\rf -> stripRawPrefix rf.name == snake) rustFields
          in case exact of
            [rf] -> Just { psName, psTy, rustField: rf.name, rustTy: rf.ty }
            _ -> case bySnake of
              [rf] -> Just { psName, psTy, rustField: rf.name, rustTy: rf.ty }
              _ -> Nothing
        matched = Array.mapMaybe matchOne psFields
        uniqueRust = Set.size (Set.fromFoldable (map _.rustField matched))
      in if Array.length matched == Array.length psFields && uniqueRust == Array.length psFields then
           Just matched
         else
           Nothing

--------------------------------------------------------------------------------

opaqueHandleSet :: IdiomaticFfiConfig -> Set String
opaqueHandleSet cfg =
  Set.fromFoldable $ map (String.replaceAll (Pattern "'") (Replacement "_prime")) cfg.foreignDataNames

resolveAlias :: ParsedRustFile -> RustTy -> RustTy
resolveAlias = resolveRustTyWith Set.empty Set.empty

resolveAliasWith :: Set String -> ParsedRustFile -> RustTy -> RustTy
resolveAliasWith opaqueHandles = resolveRustTyWith opaqueHandles Set.empty

resolveRustTy :: Set String -> ParsedRustFile -> RustTy -> RustTy
resolveRustTy = resolveRustTyWith Set.empty

resolveRustTyWith :: Set String -> Set String -> ParsedRustFile -> RustTy -> RustTy
resolveRustTyWith opaqueHandles tpSet parsed = go 6
  where
  go 0 ty = ty
  go n ty = case ty of
    RNamed name [] ->
      if Set.member name tpSet then RValue false
      else if Set.member name opaqueHandles then ty
      else case Map.lookup name parsed.typeAliases of
        Just target -> go (n - 1) target
        Nothing -> ty
    RNamed name args -> RNamed name (map (go (n - 1)) args)
    RFuture inner -> RFuture (go (n - 1) inner)
    ROption inner -> ROption (go (n - 1) inner)
    RResult okT errT -> RResult (go (n - 1) okT) (go (n - 1) errT)
    RVec inner -> RVec (go (n - 1) inner)
    RSlice inner -> RSlice (go (n - 1) inner)
    RUnsizedSlice inner -> RUnsizedSlice (go (n - 1) inner)
    RCow inner -> RCow (go (n - 1) inner)
    RImplAsRef inner -> RImplAsRef (go (n - 1) inner)
    RImplInto inner -> RImplInto (go (n - 1) inner)
    RImplIntoIter inner -> RImplIntoIter (go (n - 1) inner)
    RTuple a b -> RTuple (go (n - 1) a) (go (n - 1) b)
    RRef inner -> case go (n - 1) inner of
      RValue _ -> RValue true
      RJsonValue _ -> RJsonValue true
      RRawString _ -> RRawString true
      RCancelToken _ -> RCancelToken true
      RUnsizedSlice elem -> RSlice elem
      other -> RRef other
    RMutRef inner -> RMutRef (go (n - 1) inner)
    RImplFn f -> RImplFn { args: map (go (n - 1)) f.args, ret: go (n - 1) f.ret }
    RFuncN f -> RFuncN (f { args = map (go (n - 1)) f.args, ret = go (n - 1) f.ret })
    RSmartPtr s -> RSmartPtr (s { inner = go (n - 1) s.inner })
    _ -> ty

resolveFnTypes :: Set String -> ParsedRustFile -> RustFn -> RustFn
resolveFnTypes opaqueHandles parsed fn =
  let
    tpSet = Set.fromFoldable fn.typeParams
    allTys = Array.snoc (map _.ty fn.params) fn.retTy
    bareTpSet = Set.fromFoldable $ Array.filter (\tp ->
      Array.any (\p -> rustTyMentionsName tp p.ty) fn.params
        && not (Array.any (rustTyMentionsInContainer tp) allTys)
    ) fn.typeParams
    res = resolveRustTyWith opaqueHandles tpSet parsed
    resTop = case _ of
      RNamed name [] | Set.member name bareTpSet -> RGeneric false
      RRef (RNamed name []) | Set.member name bareTpSet -> RGeneric true
      RResult (RNamed name []) (RVec RU16) | Array.elem name fn.typeParams -> RResult (RGeneric false) (RVec RU16)
      RImplFn f -> RImplFn { args: map resTop f.args, ret: resTop f.ret }
      other -> res other
  in fn
    { params = map (\p -> p { ty = resTop p.ty }) fn.params
    , retTy = resTop fn.retTy
    }

rustTyMentionsInContainer :: String -> RustTy -> Boolean
rustTyMentionsInContainer target = go
  where
  go = case _ of
    RNamed _ args -> not (Array.null args) && Array.any (rustTyMentionsName target) args
    ROption a -> rustTyMentionsName target a
    RResult a b -> rustTyMentionsName target a || rustTyMentionsName target b
    RVec a -> rustTyMentionsName target a
    RSlice a -> rustTyMentionsName target a
    RUnsizedSlice a -> rustTyMentionsName target a
    RCow a -> rustTyMentionsName target a
    RImplAsRef a -> rustTyMentionsName target a
    RImplInto a -> rustTyMentionsName target a
    RImplIntoIter a -> rustTyMentionsName target a
    RTuple a b -> rustTyMentionsName target a || rustTyMentionsName target b
    RFuture a -> rustTyMentionsName target a
    RSmartPtr s -> rustTyMentionsName target s.inner
    RFuncN f -> Array.any (rustTyMentionsName target) f.args || rustTyMentionsName target f.ret
    RRef a -> go a
    RMutRef a -> go a
    RImplFn f -> Array.any go f.args || go f.ret
    _ -> false

rustTyMentionsName :: String -> RustTy -> Boolean
rustTyMentionsName target = go
  where
  go = case _ of
    RNamed name args -> name == target || Array.any go args
    ROption a -> go a
    RResult a b -> go a || go b
    RVec a -> go a
    RSlice a -> go a
    RUnsizedSlice a -> go a
    RCow a -> go a
    RImplAsRef a -> go a
    RImplInto a -> go a
    RImplIntoIter a -> go a
    RTuple a b -> go a || go b
    RFuture a -> go a
    RRef a -> go a
    RMutRef a -> go a
    RSmartPtr s -> go s.inner
    RImplFn f -> Array.any go f.args || go f.ret
    RFuncN f -> Array.any go f.args || go f.ret
    _ -> false

fnTurbofish :: ParsedRustFile -> RustFn -> String
fnTurbofish parsed fn
  | Array.null fn.typeParams || fn.hasLifetimeParams = ""
  | otherwise =
      let
        origParams = fromMaybe fn.params (map _.params (Array.find (\f -> f.rustName == fn.rustName) parsed.fns))
        inParams tp = Array.any (\p -> rustTyMentionsName tp p.ty) origParams
      in if Array.all inParams fn.typeParams then ""
         else "::<" <> String.joinWith ", " (map (\tp -> if inParams tp then "_" else "purust_core::Value") fn.typeParams) <> ">"

