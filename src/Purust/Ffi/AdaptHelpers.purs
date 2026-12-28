-- | Leaf parameter-adaptation helpers (strings, bytes, zero-copy slices, Cow, Vec, and ABI boxing) for idiomatic FFI.
module Purust.Ffi.AdaptHelpers
  ( ArgAdapt
  , isStrAbi
  , rawStrRef
  , utf8LossyExpr
  , adaptStrRef
  , wrapPureStrRefs
  , adaptBytesSlice
  , adaptBytesVecExpr
  , smartPtrFromStr
  , smartPtrFromVec
  , adaptZeroCopySlice
  , adaptCowSlice
  , adaptVecExpr
  , unboxHandleRc
  , wrapSmartPtr
  , asI64
  , asF64
  , boxAbiToValue
  , startsWith
  ) where

import Prelude

import Data.Array as Array
import Data.Foldable (foldl, foldr)
import Data.Maybe (Maybe(..), fromMaybe)
import Data.String as String
import Data.String.Pattern (Pattern(..), Replacement(..))
import Data.Tuple (Tuple(..))
import PureScript.Backend.Optimizer.CoreFn (ExprType(..))
import Purust.DataLayout (isForeignHandle, isValueEnum)
import Purust.Ffi.Parser (ParsedRustFile, RustTy(..))
import Purust.Ffi.Types (IdiomaticFfiConfig, adtModAndName, asAdt, asArrayElem)

type ArgAdapt = { pre :: Array String, expr :: String }

isStrAbi :: String -> Boolean
isStrAbi s = s == "purust_core::PursString" || s == "String"

rawStrRef :: String -> String -> String
rawStrRef abiTy varExpr = if isStrAbi abiTy then varExpr <> ".as_str()" else "&(" <> varExpr <> ").unwrap_string()"

utf8LossyExpr :: String -> String -> String
utf8LossyExpr abiTy varExpr =
  if abiTy == "purust_core::PursString" then varExpr <> ".to_utf8_lossy()"
  else "purust_core::purust_string_to_utf8_lossy(" <> rawStrRef abiTy varExpr <> ")"

adaptBytesSlice :: String -> String -> String -> ArgAdapt
adaptBytesSlice abiTy varExpr tmp =
  if abiTy == "std::rc::Rc<Vec<u8>>" then
    { pre: [], expr: "(" <> varExpr <> ").as_slice()" }
  else
    { pre: ["let " <> tmp <> "_bytes = (" <> varExpr <> ").unwrap_bytes();"]
    , expr: tmp <> "_bytes.as_slice()"
    }

adaptBytesVecExpr :: Boolean -> String -> String -> String
adaptBytesVecExpr isBorrowedParam abiTy varExpr =
  if abiTy == "std::rc::Rc<Vec<u8>>" then
    if isBorrowedParam then "(**" <> varExpr <> ").clone()"
    else "purust_core::bytes_to_vec(" <> varExpr <> ")"
  else
    "purust_core::bytes_to_vec((" <> varExpr <> ").into_bytes())"

adaptStrRef :: String -> String -> String -> ArgAdapt
adaptStrRef abiTy varExpr tmp =
  if abiTy == "purust_core::PursString" then
    { pre: ["let " <> tmp <> "_cow = " <> varExpr <> ".to_utf8_cow();"], expr: tmp <> "_cow.as_ref()" }
  else if abiTy == "String" then
    { pre: ["let " <> tmp <> "_cow = purust_core::purust_string_to_utf8_cow(" <> varExpr <> ".as_str());"], expr: tmp <> "_cow.as_ref()" }
  else
    { pre: ["let " <> tmp <> "_raw = (" <> varExpr <> ").unwrap_string();", "let " <> tmp <> "_cow = purust_core::purust_string_to_utf8_cow(&" <> tmp <> "_raw);"], expr: tmp <> "_cow.as_ref()" }

parseCowPre :: String -> Maybe (Tuple String String)
parseCowPre line = do
  rest <- String.stripPrefix (Pattern "let ") line
  let parts = String.split (Pattern " = ") rest
  case parts of
    [ cowVar, rhs ] | startsWith "__arg" cowVar && String.contains (Pattern "_cow") cowVar -> do
      srcVar <- String.stripSuffix (Pattern ".to_utf8_cow();") rhs
      if startsWith "a" srcVar && not (String.contains (Pattern " ") srcVar) then Just (Tuple cowVar srcVar)
      else Nothing
    _ -> Nothing

wrapPureStrRefs :: Array String -> String -> String -> String
wrapPureStrRefs pre rawCall retExpr =
  let
    splitLine acc l = case parseCowPre l of
      Just b -> { cows: Array.snoc acc.cows b, other: acc.other }
      Nothing -> { cows: acc.cows, other: Array.snoc acc.other l }
    part = foldl splitLine { cows: [], other: [] } pre
    otherUsesCow = Array.any (\(Tuple cv _) -> Array.any (String.contains (Pattern cv)) part.other) part.cows
    preLines ls = if Array.null ls then "" else String.joinWith "\n" (map (\l -> "    " <> l) ls) <> "\n"
  in if Array.length part.cows >= 1 && Array.length part.cows <= 2 && not otherUsesCow then
    let
      rawCall' = foldl (\s (Tuple cv _) -> String.replaceAll (Pattern (cv <> ".as_ref()")) (Replacement (cv <> "_s")) s) rawCall part.cows
      inner = "let __res = " <> rawCall' <> "; let __out = " <> retExpr <> "; __out"
      wrapped = foldr (\(Tuple cv sv) body -> sv <> ".with_utf8_ref(|" <> cv <> "_s| { " <> body <> " })") inner part.cows
    in preLines part.other <> "    " <> wrapped
  else
    preLines pre <>
    "    let __res = " <> rawCall <> ";\n" <>
    "    let __out = " <> retExpr <> ";\n" <>
    "    __out"

smartPtrFromStr :: String -> String -> String
smartPtrFromStr kind utf8Expr = case kind of
  "Box" -> "(" <> utf8Expr <> ").into_boxed_str()"
  "Rc" -> "std::rc::Rc::<str>::from(" <> utf8Expr <> ")"
  "Arc" -> "std::sync::Arc::<str>::from(" <> utf8Expr <> ")"
  _ -> utf8Expr

smartPtrFromVec :: String -> String -> String
smartPtrFromVec kind vecExpr = case kind of
  "Box" -> "(" <> vecExpr <> ").into_boxed_slice()"
  "Rc" -> "std::rc::Rc::<[_]>::from(" <> vecExpr <> ")"
  "Arc" -> "std::sync::Arc::<[_]>::from(" <> vecExpr <> ")"
  _ -> vecExpr

adaptZeroCopySlice
  :: (ExprType -> RustTy -> String -> String -> String)
  -> ParsedRustFile
  -> ExprType
  -> RustTy
  -> String
  -> String
  -> ArgAdapt
adaptZeroCopySlice adaptElem parsed psTy elemRust varExpr tmp = case elemRust of
  RI64 ->
    { pre:
        [ "let " <> tmp <> "_src = " <> varExpr <> ";"
        , "let " <> tmp <> "_vec;"
        , "let " <> tmp <> "_slice: &[i64] = match " <> tmp <> "_src.resolve() { purust_core::Value::IntArray(__ints) => __ints.as_slice(), _ => { " <> tmp <> "_vec = " <> tmp <> "_src.unwrap_array().iter().map(|__el| __el.unwrap_int()).collect::<Vec<i64>>(); " <> tmp <> "_vec.as_slice() } };"
        ]
    , expr: tmp <> "_slice"
    }
  RI32 ->
    { pre:
        [ "let " <> tmp <> "_src = " <> varExpr <> ";"
        , "let " <> tmp <> "_vec;"
        , "let " <> tmp <> "_slice: &[i32] = match " <> tmp <> "_src.resolve() { purust_core::Value::Int32Array(__ints) => __ints.as_slice(), purust_core::Value::ByteArray(__bytes) => { " <> tmp <> "_vec = __bytes.iter().map(|&__b| __b as i32).collect::<Vec<i32>>(); " <> tmp <> "_vec.as_slice() }, _ => { " <> tmp <> "_vec = " <> tmp <> "_src.unwrap_array().iter().map(|__el| __el.unwrap_int() as i32).collect::<Vec<i32>>(); " <> tmp <> "_vec.as_slice() } };"
        ]
    , expr: tmp <> "_slice"
    }
  RF64 ->
    { pre:
        [ "let " <> tmp <> "_src = " <> varExpr <> ";"
        , "let " <> tmp <> "_vec;"
        , "let " <> tmp <> "_slice: &[f64] = match " <> tmp <> "_src.resolve() { purust_core::Value::NumberArray(__nums) => __nums.as_slice(), _ => { " <> tmp <> "_vec = " <> tmp <> "_src.unwrap_array().iter().map(|__el| __el.unwrap_number()).collect::<Vec<f64>>(); " <> tmp <> "_vec.as_slice() } };"
        ]
    , expr: tmp <> "_slice"
    }
  RValue false ->
    let
      basePre =
        [ "let " <> tmp <> "_src = " <> varExpr <> ";"
        , "let " <> tmp <> "_rc;"
        , "let " <> tmp <> "_slice: &[purust_core::Value] = match " <> tmp <> "_src.resolve() { purust_core::Value::Array(__arr) => __arr.as_slice(), purust_core::Value::EmptyArray => &[], _ => { " <> tmp <> "_rc = " <> tmp <> "_src.unwrap_array(); " <> tmp <> "_rc.as_slice() } };"
        ]
    in if parsed.normalizeValueStrings then
      { pre: Array.snoc basePre ("let " <> tmp <> "_norm = purust_core::purust_normalize_ffi_slice(" <> tmp <> "_slice);"), expr: "&*" <> tmp <> "_norm" }
    else { pre: basePre, expr: tmp <> "_slice" }
  _ ->
    let vecExpr = adaptVecExpr adaptElem parsed psTy elemRust varExpr tmp
    in { pre: ["let " <> tmp <> "_vec = " <> vecExpr <> ";"], expr: tmp <> "_vec.as_slice()" }

adaptCowSlice
  :: (ExprType -> RustTy -> String -> String -> String)
  -> ParsedRustFile
  -> ExprType
  -> RustTy
  -> String
  -> String
  -> ArgAdapt
adaptCowSlice adaptElem parsed psTy elemRust varExpr tmp = case elemRust of
  RI64 ->
    { pre: ["let " <> tmp <> "_src = " <> varExpr <> ";"]
    , expr: "match " <> tmp <> "_src.resolve() { purust_core::Value::IntArray(__ints) => std::borrow::Cow::Borrowed(__ints.as_slice()), _ => std::borrow::Cow::Owned(" <> tmp <> "_src.unwrap_array().iter().map(|__el| __el.unwrap_int()).collect::<Vec<i64>>()) }"
    }
  RI32 ->
    { pre: ["let " <> tmp <> "_src = " <> varExpr <> ";"]
    , expr: "match " <> tmp <> "_src.resolve() { purust_core::Value::Int32Array(__ints) => std::borrow::Cow::Borrowed(__ints.as_slice()), purust_core::Value::ByteArray(__bytes) => std::borrow::Cow::Owned(__bytes.iter().map(|&__b| __b as i32).collect::<Vec<i32>>()), _ => std::borrow::Cow::Owned(" <> tmp <> "_src.unwrap_array().iter().map(|__el| __el.unwrap_int() as i32).collect::<Vec<i32>>()) }"
    }
  RF64 ->
    { pre: ["let " <> tmp <> "_src = " <> varExpr <> ";"]
    , expr: "match " <> tmp <> "_src.resolve() { purust_core::Value::NumberArray(__nums) => std::borrow::Cow::Borrowed(__nums.as_slice()), _ => std::borrow::Cow::Owned(" <> tmp <> "_src.unwrap_array().iter().map(|__el| __el.unwrap_number()).collect::<Vec<f64>>()) }"
    }
  RValue false ->
    { pre: ["let " <> tmp <> "_src = " <> varExpr <> ";"]
    , expr: "match " <> tmp <> "_src.resolve() { purust_core::Value::Array(__arr) => std::borrow::Cow::Borrowed(__arr.as_slice()), purust_core::Value::EmptyArray => std::borrow::Cow::Borrowed(&[]), _ => std::borrow::Cow::Owned(" <> tmp <> "_src.unwrap_array().as_ref().clone()) }"
    }
  _ ->
    { pre: [], expr: "std::borrow::Cow::Owned(" <> adaptVecExpr adaptElem parsed psTy elemRust varExpr tmp <> ")" }

adaptVecExpr
  :: (ExprType -> RustTy -> String -> String -> String)
  -> ParsedRustFile
  -> ExprType
  -> RustTy
  -> String
  -> String
  -> String
adaptVecExpr adaptElem parsed psTy elemRust varExpr tmp =
  let
    elemPs = fromMaybe Any (asArrayElem psTy)
  in case elemRust of
    RI64 ->
      "match (" <> varExpr <> ").int32_array() { std::option::Option::Some(__ints) => __ints.iter().map(|&__x| __x as i64).collect::<Vec<i64>>(), std::option::Option::None => match (" <> varExpr <> ").int_array() { std::option::Option::Some(__ints) => __ints.as_ref().clone(), std::option::Option::None => (" <> varExpr <> ").unwrap_array().iter().map(|__el| __el.unwrap_int()).collect::<Vec<i64>>() } }"
    RUsize ->
      "match (" <> varExpr <> ").int32_array() { std::option::Option::Some(__ints) => __ints.iter().map(|&__x| __x as usize).collect::<Vec<usize>>(), std::option::Option::None => match (" <> varExpr <> ").int_array() { std::option::Option::Some(__ints) => __ints.iter().map(|&__x| __x as usize).collect::<Vec<usize>>(), std::option::Option::None => (" <> varExpr <> ").unwrap_array().iter().map(|__el| __el.unwrap_int() as usize).collect::<Vec<usize>>() } }"
    RI32 ->
      "match (" <> varExpr <> ").int32_array() { std::option::Option::Some(__ints) => __ints.as_ref().clone(), std::option::Option::None => match (" <> varExpr <> ").int_array() { std::option::Option::Some(__ints) => __ints.iter().map(|&__x| __x as i32).collect::<Vec<i32>>(), std::option::Option::None => (" <> varExpr <> ").unwrap_array().iter().map(|__el| __el.unwrap_int() as i32).collect::<Vec<i32>>() } }"
    RF64 ->
      "match (" <> varExpr <> ").number_array() { std::option::Option::Some(__nums) => __nums.as_ref().clone(), std::option::Option::None => (" <> varExpr <> ").unwrap_array().iter().map(|__el| __el.unwrap_number()).collect::<Vec<f64>>() }"
    RValue false ->
      if parsed.normalizeValueStrings then "(" <> varExpr <> ").unwrap_array().iter().map(purust_core::purust_normalize_ffi_value_ref).collect::<Vec<purust_core::Value>>()"
      else "(" <> varExpr <> ").unwrap_array().as_ref().clone()"
    _ ->
      let elemExpr = adaptElem elemPs elemRust "__el.clone()" (tmp <> "_el")
      in "(" <> varExpr <> ").unwrap_array().iter().map(|__el| " <> elemExpr <> ").collect::<Vec<_>>()"

unboxHandleRc :: IdiomaticFfiConfig -> ParsedRustFile -> String -> String -> String -> String
unboxHandleRc _ _ handleName abiTy varExpr =
  if startsWith "std::rc::Rc<" abiTy then varExpr
  else "(" <> varExpr <> ").unwrap_class_shared::<crate::" <> handleName <> ">()"

wrapSmartPtr :: String -> String -> String
wrapSmartPtr kind expr = case kind of
  "Arc" -> "std::sync::Arc::new(" <> expr <> ")"
  "Rc" -> "std::rc::Rc::new(" <> expr <> ")"
  "Box" -> "Box::new(" <> expr <> ")"
  _ -> expr

asI64 :: String -> String -> String
asI64 abiTy varExpr = if abiTy == "i64" then varExpr else "(" <> varExpr <> ").unwrap_int()"

asF64 :: String -> String -> String
asF64 abiTy varExpr = if abiTy == "f64" then varExpr else "(" <> varExpr <> ").unwrap_number()"

boxAbiToValue :: IdiomaticFfiConfig -> ExprType -> String -> String -> String
boxAbiToValue cfg psTy abiTy expr = case abiTy of
  "crate::UnknownType" -> expr
  "purust_core::Value" -> expr
  "i64" -> "purust_core::Value::Int(" <> expr <> ")"
  "f64" -> "purust_core::Value::Number(" <> expr <> ")"
  "f32" -> "purust_core::Value::Float32(" <> expr <> ")"
  "bool" -> "purust_core::Value::Bool(" <> expr <> ")"
  "char" -> "purust_core::Value::Char(" <> expr <> ")"
  "String" -> "purust_core::Value::String(" <> expr <> ")"
  "purust_core::PursString" -> "purust_core::Value::SharedString(" <> expr <> ")"
  "std::rc::Rc<Vec<u8>>" -> "purust_core::Value::box_shared(" <> expr <> ")"
  "purust_core::Func1<crate::UnknownType, crate::UnknownType>" -> "purust_core::Value::Func1(" <> expr <> ")"
  "purust_core::Func2<crate::UnknownType, crate::UnknownType, crate::UnknownType>" -> "purust_core::Value::Func2(" <> expr <> ")"
  "purust_core::Func3<crate::UnknownType, crate::UnknownType, crate::UnknownType, crate::UnknownType>" -> "purust_core::Value::Func3(" <> expr <> ")"
  "()" -> "purust_core::Value::Unit"
  _ ->
    let
      isHandle = case asAdt psTy of
        Just adt ->
          let Tuple m n = adtModAndName adt
          in isForeignHandle cfg.valueEnums m n || (m == "Foreign_Object" && n == "Object")
        Nothing -> false
      isValEnum = case asAdt psTy of
        Just adt ->
          let Tuple m n = adtModAndName adt
          in isValueEnum cfg.valueEnums m n
        Nothing -> false
    in if isValEnum then "(" <> expr <> ").__purust_box()"
       else if isHandle then "purust_core::Value::Class(std::rc::Rc::new(" <> expr <> "))"
       else if startsWith "std::rc::Rc<" abiTy then "purust_core::Value::box_shared(" <> expr <> ")"
       else "purust_core::Value::Class(std::rc::Rc::new(" <> expr <> "))"

startsWith :: String -> String -> Boolean
startsWith prefix str = String.indexOf (Pattern prefix) str == Just 0
