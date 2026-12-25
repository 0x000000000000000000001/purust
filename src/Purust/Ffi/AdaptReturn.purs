-- | Return value adaptation from idiomatic Rust types to PureScript ABI or boxed `Value`.
module Purust.Ffi.AdaptReturn
  ( adaptReturn
  ) where

import Prelude

import Data.Array as Array
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe)
import Data.Set as Set
import Data.String as String
import Data.String.Pattern (Pattern(..))
import Data.Tuple (Tuple(..))
import PureScript.Backend.Optimizer.CoreFn (ExprType(..))
import Purust.CodeGen (recordFieldIdent, recordStructName)
import Purust.DataLayout (isValueEnum)
import Purust.Ffi.Handles (HandleModes, wrapHandleExpr)
import Purust.Ffi.Json (adaptJsonOptionReturn, adaptJsonReturn)
import Purust.Ffi.Parser (ParsedRustFile, RustTy(..))
import Purust.Ffi.Types
  ( IdiomaticFfiConfig
  , adtModAndName
  , asAdt
  , asArrayElem
  , asClosedRecord
  , asEither
  , asMaybe
  , asNullable
  , asTuple
  , isPsArrayBuffer
  , isPsBytes
  , isPsChar
  , isPsString
  , isPsUint8Array
  , matchStructFields
  , opaqueHandleSet
  , peelForAll
  , resolveAliasWith
  )

adaptReturn
  :: IdiomaticFfiConfig
  -> ParsedRustFile
  -> HandleModes
  -> ExprType
  -> Boolean -- targetIsBoxed (true -> purust_core::Value)
  -> String  -- targetAbiTy
  -> RustTy
  -> String  -- rustExpr
  -> String
adaptReturn cfg parsed handleModes psTy targetIsBoxed targetAbiTy rawRustTy expr =
  let opaqueHandles = opaqueHandleSet cfg
  in case resolveAliasWith opaqueHandles parsed rawRustTy of
    RUnit ->
      if targetIsBoxed || targetAbiTy /= "()" then "{ let _ = " <> expr <> "; purust_core::Value::Unit }"
      else expr

    RBool ->
      if targetIsBoxed then "purust_core::Value::Bool(" <> expr <> ")" else expr

    RChar ->
      if targetIsBoxed then "purust_core::Value::Char(" <> expr <> ")" else expr

    RI64 ->
      let i = if isPsIntReturn then "((" <> expr <> ") as i32) as i64" else expr
      in if targetIsBoxed then "purust_core::Value::Int(" <> i <> ")" else i

    RI32 -> intRet expr
    RIsize -> intWideRet expr
    RU64 -> intWideRet expr
    RU32 -> intWideRet expr
    RU16 | isPsChar psTy ->
      let ch = "purust_core::purust_char_from_code_unit(" <> expr <> ")"
      in if targetIsBoxed then "purust_core::Value::Char(" <> ch <> ")" else ch
    RU16 -> intRet expr
    RU8 -> intRet expr
    RUsize -> intWideRet expr

    RF64 ->
      if targetIsBoxed then "purust_core::Value::Number(" <> expr <> ")" else expr

    RF32 ->
      if targetAbiTy == "f32" then expr
      else if targetIsBoxed && case psTy of
        ADT _ [ "Data", "Float32", "Float32" ] _ -> true
        _ -> false then "purust_core::Value::Float32(" <> expr <> ")"
      else
        let f = "(" <> expr <> ") as f64"
        in if targetIsBoxed then "purust_core::Value::Number(" <> f <> ")" else f

    RString -> strOwnedRet expr
    RStr -> strRet expr

    RRawString _ ->
      let raw = "(" <> expr <> ").0"
      in if targetIsBoxed then "purust_core::Value::SharedString(purust_core::PursString::from_std_string(" <> raw <> "))"
         else "purust_core::PursString::from_std_string(" <> raw <> ")"

    RCow inner -> case resolveAliasWith opaqueHandles parsed inner of
      RNamed "str" [] ->
        let enc = "purust_core::PursString::from_utf8_cow(" <> expr <> ")"
        in if targetIsBoxed then "purust_core::Value::SharedString(" <> enc <> ")" else enc
      RUnsizedSlice elemRust ->
        adaptReturn cfg parsed handleModes psTy targetIsBoxed targetAbiTy (RVec elemRust) ("(" <> expr <> ").into_owned()")
      _ -> expr

    RImplAsRef inner -> case resolveAliasWith opaqueHandles parsed inner of
      RNamed "str" [] -> strRet ("(" <> expr <> ").as_ref()")
      RUnsizedSlice elemRust ->
        adaptReturn cfg parsed handleModes psTy targetIsBoxed targetAbiTy (RSlice elemRust) ("(" <> expr <> ").as_ref()")
      _ -> expr

    RImplInto inner -> case resolveAliasWith opaqueHandles parsed inner of
      RString -> strOwnedRet ("(" <> expr <> ").into()")
      _ -> expr

    RImplIntoIter RU8 | isPsBytes psTy ->
      bytesOwnedRet ("(" <> expr <> ").into_iter().collect::<Vec<u8>>()")

    RImplIntoIter elemRust ->
      let elemPs = fromMaybe Any (asArrayElem psTy)
      in case elemRust of
        RI64 -> "purust_core::mk_int_array((" <> expr <> ").into_iter().collect::<Vec<i64>>())"
        RF64 -> "purust_core::mk_number_array((" <> expr <> ").into_iter().collect::<Vec<f64>>())"
        RValue false -> "purust_core::mk_array((" <> expr <> ").into_iter().collect::<Vec<purust_core::Value>>())"
        _ ->
          let elExpr = adaptReturn cfg parsed handleModes elemPs true "crate::UnknownType" elemRust "__el"
          in "purust_core::mk_array((" <> expr <> ").into_iter().map(|__el| " <> elExpr <> ").collect())"

    RGeneric _ ->
      if not targetIsBoxed && String.indexOf (Pattern "std::rc::Rc<") targetAbiTy == Just 0 then
        expr
      else
        adaptReturn cfg parsed handleModes psTy targetIsBoxed targetAbiTy (RValue false) expr

    RValue _ ->
      if targetIsBoxed then expr
      else unboxValueToAbi cfg psTy targetAbiTy expr

    RJsonValue _ ->
      let valExpr = adaptJsonReturn expr
      in if targetIsBoxed then valExpr else unboxValueToAbi cfg psTy targetAbiTy valExpr

    ROption innerRust ->
      case asNullable psTy, asMaybe psTy, resolveAliasWith opaqueHandles parsed innerRust of
        Nothing, Nothing, RJsonValue _ ->
          let valExpr = adaptJsonOptionReturn expr
          in if targetIsBoxed then valExpr else unboxValueToAbi cfg psTy targetAbiTy valExpr
        Just innerPs, _, _ ->
          let
            nullPrefix = if cfg.modName == "Data_Nullable" then "crate::" else "Purs_Data_Nullable::"
            someExpr = adaptReturn cfg parsed handleModes innerPs true "crate::UnknownType" innerRust "__v"
            rcExpr = "match " <> expr <> " { std::option::Option::Some(__v) => " <> nullPrefix <> "Data_Nullable_notNull(" <> someExpr <> "), std::option::Option::None => " <> nullPrefix <> "Data_Nullable_null() }"
          in if targetIsBoxed then "purust_core::Value::Class(std::rc::Rc::new(" <> rcExpr <> "))" else rcExpr
        Nothing, _, _ ->
          let
            innerPs = fromMaybe Any (asMaybe psTy)
            maybePath = if cfg.modName == "Data_Maybe" then "crate::Maybe" else "Purs_Data_Maybe::Maybe"
            someExpr = adaptReturn cfg parsed handleModes innerPs true "crate::UnknownType" innerRust "__v"
            rcExpr = "match " <> expr <> " { std::option::Option::Some(__v) => purust_core::adt_new(" <> maybePath <> "::Just(" <> someExpr <> ")), std::option::Option::None => purust_core::adt_new(" <> maybePath <> "::Nothing) }"
          in if targetIsBoxed then "purust_core::Value::box_shared(" <> rcExpr <> ")" else rcExpr

    RResult (RTuple (RRef (RAny _)) (RNamed "Range" [RUsize])) (RSlice RU16) | isPsString psTy ->
      let ownedRet = "match " <> expr <> " { std::result::Result::Ok((__o, __r)) => __o.downcast_ref::<purust_core::PursString>().expect(\"string slice owner\").slice_bytes(__r.start, __r.end), std::result::Result::Err(__u) => purust_core::PursString::from_utf16(__u) }"
      in if targetIsBoxed then "purust_core::Value::SharedString(" <> ownedRet <> ")" else ownedRet

    RResult RStr (RSlice RU16) | isPsString psTy ->
      "match " <> expr <> " { std::result::Result::Ok(__s) => " <> strRet "__s" <> ", std::result::Result::Err(__u) => " <> utf16SliceRet "__u" <> " }"

    RResult RStr (RVec RU16) | isPsString psTy ->
      "match " <> expr <> " { std::result::Result::Ok(__s) => " <> strRet "__s" <> ", std::result::Result::Err(__u) => " <> utf16SliceRet "__u.as_slice()" <> " }"

    RResult okRust errRust ->
      let
        { left, right } = fromMaybe { left: Any, right: Any } (asEither psTy)
        eitherPath = if cfg.modName == "Data_Either" then "crate::Either" else "Purs_Data_Either::Either"
        okExpr = adaptReturn cfg parsed handleModes right true "crate::UnknownType" okRust "__v"
        errExpr = adaptReturn cfg parsed handleModes left true "crate::UnknownType" errRust "__e"
        rcExpr = "match " <> expr <> " { std::result::Result::Ok(__v) => purust_core::adt_new(" <> eitherPath <> "::Right(" <> okExpr <> ")), std::result::Result::Err(__e) => purust_core::adt_new(" <> eitherPath <> "::Left(" <> errExpr <> ")) }"
      in if targetIsBoxed then "purust_core::Value::box_shared(" <> rcExpr <> ")" else rcExpr

    RVec RU16 | isPsString psTy ->
      utf16SliceRet ("(" <> expr <> ").as_slice()")

    RVec RU8 | isPsBytes psTy ->
      bytesOwnedRet expr

    RVec elemRust ->
      let elemPs = fromMaybe Any (asArrayElem psTy)
      in case elemRust of
        RI64 -> "purust_core::mk_int_array(" <> expr <> ")"
        RF64 -> "purust_core::mk_number_array(" <> expr <> ")"
        RValue false -> "purust_core::mk_array(" <> expr <> ")"
        _ ->
          let elExpr = adaptReturn cfg parsed handleModes elemPs true "crate::UnknownType" elemRust "__el"
          in "purust_core::mk_array((" <> expr <> ").into_iter().map(|__el| " <> elExpr <> ").collect())"

    RSlice RU16 | isPsString psTy ->
      utf16SliceRet expr

    RSlice RU8 | isPsBytes psTy ->
      bytesOwnedRet ("(" <> expr <> ").to_vec()")

    RSlice elemRust ->
      let elemPs = fromMaybe Any (asArrayElem psTy)
      in case elemRust of
        RI64 -> "purust_core::mk_int_array((" <> expr <> ").to_vec())"
        RF64 -> "purust_core::mk_number_array((" <> expr <> ").to_vec())"
        RI32 -> intSliceRet expr
        RIsize -> intSliceRet expr
        RU64 -> intSliceRet expr
        RU32 -> intSliceRet expr
        RU16 -> intSliceRet expr
        RU8 -> intSliceRet expr
        RUsize -> intSliceRet expr
        RF32 -> "purust_core::mk_number_array((" <> expr <> ").iter().map(|__el| (*__el) as f64).collect())"
        RBool -> "purust_core::mk_array((" <> expr <> ").iter().map(|__el| purust_core::Value::Bool(*__el)).collect())"
        RChar -> "purust_core::mk_array((" <> expr <> ").iter().map(|__el| purust_core::Value::Char(*__el)).collect())"
        RString -> "purust_core::mk_array((" <> expr <> ").iter().map(|__el| purust_core::Value::String(purust_core::purust_string_from_utf8(__el))).collect())"
        RStr -> "purust_core::mk_array((" <> expr <> ").iter().map(|__el| purust_core::Value::String(purust_core::purust_string_from_utf8(*__el))).collect())"
        RValue false -> "purust_core::mk_array((" <> expr <> ").to_vec())"
        _ ->
          let elExpr = adaptReturn cfg parsed handleModes elemPs true "crate::UnknownType" elemRust "(*__el).clone()"
          in "purust_core::mk_array((" <> expr <> ").iter().map(|__el| " <> elExpr <> ").collect())"

    RTuple aRust bRust ->
      let
        { fst, snd } = fromMaybe { fst: Any, snd: Any } (asTuple psTy)
        tuplePath = if cfg.modName == "Data_Tuple" then "crate::Tuple" else "Purs_Data_Tuple::Tuple"
        aExpr = adaptReturn cfg parsed handleModes fst true "crate::UnknownType" aRust "__t0"
        bExpr = adaptReturn cfg parsed handleModes snd true "crate::UnknownType" bRust "__t1"
        rcExpr = "{ let (__t0, __t1) = " <> expr <> "; purust_core::adt_new(" <> tuplePath <> "::Tuple(" <> aExpr <> ", " <> bExpr <> ")) }"
      in if targetIsBoxed then "purust_core::Value::box_shared(" <> rcExpr <> ")" else rcExpr

    RSmartPtr { kind, inner } ->
      case resolveAliasWith opaqueHandles parsed inner of
        RAny _ ->
          let
            valExpr =
              if kind == "Box" then
                "*(" <> expr <> ").downcast::<purust_core::Value>().expect(\"purust FFI: expected bridged PureScript value in Box<dyn Any>\")"
              else
                "(" <> expr <> ").downcast_ref::<purust_core::Value>().expect(\"purust FFI: expected bridged PureScript value in smart pointer to dyn Any\").clone()"
          in if targetIsBoxed then valExpr else unboxValueToAbi cfg psTy targetAbiTy valExpr
        RNamed "str" [] -> strRet ("&*(" <> expr <> ")")
        RUnsizedSlice elemRust ->
          if kind == "Box" then
            adaptReturn cfg parsed handleModes psTy targetIsBoxed targetAbiTy (RVec elemRust) ("(" <> expr <> ").into_vec()")
          else
            adaptReturn cfg parsed handleModes psTy targetIsBoxed targetAbiTy (RSlice elemRust) ("&*(" <> expr <> ")")
        RNamed name _ | Set.member name parsed.pubTypes ->
          let rcVal = expr
          in if targetIsBoxed || targetAbiTy == "crate::UnknownType" then
               "purust_core::Value::Class(std::rc::Rc::new(" <> rcVal <> "))"
             else rcVal
        _ ->
          if targetIsBoxed then "purust_core::Value::box_shared(" <> expr <> ")" else expr

    RRef (RVec RU8) | isPsBytes psTy ->
      bytesOwnedRet ("(" <> expr <> ").clone()")

    RNamed "ArrayBuffer" [] | isPsArrayBuffer psTy && not (Set.member "ArrayBuffer" opaqueHandles) ->
      bytesOwnedRet ("(" <> expr <> ").0")

    RNamed "ArrayView" [] | isPsUint8Array psTy && not (Set.member "ArrayView" opaqueHandles) ->
      "{ let _ = " <> expr <> "; " <> bytesOwnedRet "Vec::new()" <> " }"

    RNamed name _ ->
      case Tuple (asClosedRecord psTy) (Map.lookup name parsed.structs) of
        Tuple (Just psFields) (Just st) | not (Set.member name opaqueHandles) ->
          case matchStructFields psFields st.fields of
            Just matched -> emitStructToRecord cfg parsed handleModes matched expr
            Nothing -> emitHandleReturn cfg handleModes name targetIsBoxed targetAbiTy expr
        _ ->
          emitHandleReturn cfg handleModes name targetIsBoxed targetAbiTy expr

    _ -> expr
  where
  isPsIntReturn = peelForAll psTy == Int || targetAbiTy == "i64"
  intRet e =
    let i = "(" <> e <> ") as i64"
    in if targetIsBoxed then "purust_core::Value::Int(" <> i <> ")" else i
  intWideRet e =
    let i = if isPsIntReturn then "((" <> e <> ") as i32) as i64" else "(" <> e <> ") as i64"
    in if targetIsBoxed then "purust_core::Value::Int(" <> i <> ")" else i
  strRet sRef =
    let enc = "purust_core::PursString::from_utf8_slice(" <> sRef <> ")"
    in if targetIsBoxed then "purust_core::Value::SharedString(" <> enc <> ")" else enc
  strOwnedRet sOwned =
    let enc = "purust_core::PursString::from_utf8_owned(" <> sOwned <> ")"
    in if targetIsBoxed then "purust_core::Value::SharedString(" <> enc <> ")" else enc
  utf16SliceRet sliceExpr =
    if targetIsBoxed then
      "purust_core::Value::SharedString(purust_core::PursString::from_utf16(" <> sliceExpr <> "))"
    else if targetAbiTy == "String" then
      "purust_core::purust_string_from_utf16(" <> sliceExpr <> ")"
    else
      "purust_core::PursString::from_utf16(" <> sliceExpr <> ")"
  intSliceRet e =
    "purust_core::mk_int_array((" <> e <> ").iter().map(|__el| (*__el) as i64).collect())"
  bytesOwnedRet e =
    if targetIsBoxed || targetAbiTy == "crate::UnknownType" then
      "purust_core::mk_bytes(" <> e <> ")"
    else
      "purust_core::mk_bytes_shared(" <> e <> ")"

unboxValueToAbi :: IdiomaticFfiConfig -> ExprType -> String -> String -> String
unboxValueToAbi cfg psTy targetAbiTy expr = case targetAbiTy of
  "crate::UnknownType" -> expr
  "purust_core::Value" -> expr
  "i64" -> "(" <> expr <> ").unwrap_int()"
  "f64" -> "(" <> expr <> ").unwrap_number()"
  "bool" -> "(" <> expr <> ").unwrap_bool()"
  "char" -> "(" <> expr <> ").unwrap_char()"
  "String" -> "(" <> expr <> ").unwrap_string()"
  "purust_core::PursString" -> "(" <> expr <> ").unwrap_purs_string()"
  "std::rc::Rc<Vec<u8>>" -> "(" <> expr <> ").into_bytes()"
  "()" -> "{ let _ = " <> expr <> "; () }"
  _ ->
    case asAdt psTy of
      Just adt ->
        let Tuple m n = adtModAndName adt
        in if m == "Foreign_Object" && n == "Object" then
          "(" <> expr <> ").__purust_foreign_object_into()"
        else if isValueEnum cfg.valueEnums m n then
          targetAbiTy <> "::__purust_unbox(&(" <> expr <> "))"
        else case stripRcWrapper targetAbiTy of
          Just innerTy -> "(" <> expr <> ").into_class_shared::<" <> innerTy <> ">()"
          Nothing -> expr
      Nothing -> case stripRcWrapper targetAbiTy of
        Just innerTy -> "(" <> expr <> ").into_class_shared::<" <> innerTy <> ">()"
        Nothing -> expr

stripRcWrapper :: String -> Maybe String
stripRcWrapper s = do
  rest <- String.stripPrefix (Pattern "std::rc::Rc<") s
  String.stripSuffix (Pattern ">") rest

emitStructToRecord
  :: IdiomaticFfiConfig
  -> ParsedRustFile
  -> HandleModes
  -> Array { psName :: String, psTy :: ExprType, rustField :: String, rustTy :: RustTy }
  -> String
  -> String
emitStructToRecord cfg parsed handleModes matched expr =
  let
    psFieldNames = map _.psName matched
    sortedKey = String.joinWith "," (Array.nub (Array.sortBy compare psFieldNames))
    isKnownShape = Set.member sortedKey cfg.knownRecordShapes
    shapeName = recordStructName cfg.fieldRenames psFieldNames
  in
    if isKnownShape && shapeName /= "Record_a" then
      let
        inits = map (\f ->
          let v = adaptReturn cfg parsed handleModes f.psTy true "crate::UnknownType" f.rustTy ("__rec." <> f.rustField)
          in recordFieldIdent cfg.fieldRenames f.psName <> ": std::option::Option::Some(" <> v <> ")"
        ) matched
      in "{ let __rec = " <> expr <> "; purust_core::" <> shapeName <> "::into_value(purust_core::" <> shapeName <> " { " <> String.joinWith ", " inits <> " }) }"
    else
      let
        pairs = map (\f ->
          let v = adaptReturn cfg parsed handleModes f.psTy true "crate::UnknownType" f.rustTy ("__rec." <> f.rustField)
          in "(" <> show f.psName <> ", " <> v <> ")"
        ) matched
      in "{ let __rec = " <> expr <> "; purust_core::Value::record_raw([" <> String.joinWith ", " pairs <> "]) }"

emitHandleReturn :: IdiomaticFfiConfig -> HandleModes -> String -> Boolean -> String -> String -> String
emitHandleReturn cfg handleModes name targetIsBoxed targetAbiTy expr =
  let
    isForeign = Set.member name (opaqueHandleSet cfg) || startsWith "std::rc::Rc<" targetAbiTy
  in if isForeign || targetAbiTy == "crate::UnknownType" then
    let rcVal = wrapHandleExpr handleModes name expr
    in if targetIsBoxed || targetAbiTy == "crate::UnknownType" then
         "purust_core::Value::Class(std::rc::Rc::new(" <> rcVal <> "))"
       else rcVal
  else expr

startsWith :: String -> String -> Boolean
startsWith prefix str = String.indexOf (Pattern prefix) str == Just 0
