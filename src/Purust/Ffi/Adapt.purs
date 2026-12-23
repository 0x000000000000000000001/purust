-- | Parameter, callback, struct, tuple, zero-copy slice, and handle adaptation from PureScript ABI to Rust.
module Purust.Ffi.Adapt
  ( ParamListResult
  , adaptParamList
  , module ReturnExport
  ) where

import Prelude

import Data.Array as Array
import Data.Foldable (foldl)
import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe, isJust, isNothing, maybe)
import Data.Set as Set
import Data.String as String
import Data.String.Pattern (Pattern(..))
import Data.Tuple (Tuple(..))
import PureScript.Backend.Optimizer.CoreFn (ExprType(..))
import Purust.DataLayout (isForeignHandle, isValueEnum)
import Purust.Ffi.AdaptReturn (adaptReturn) as ReturnExport
import Purust.Ffi.Callbacks (adaptCallback)
import Purust.Ffi.Handles
  ( CallCtx(..)
  , HandleMode(..)
  , HandleModes
  , ManagedParamRef
  , OptionHandleKind(..)
  , adaptManagedOption
  , adaptManagedRef
  , adaptManagedValue
  , compileErrorAdapt
  , emitAsyncAliasChecks
  , isManagedMode
  )
import Purust.Ffi.Json (adaptJsonOptionParam, adaptJsonParam)
import Purust.Ffi.LegacyString (adaptIdiomaticFuncN)
import Purust.Ffi.Parser (ParsedRustFile, RustParam, RustStruct, RustTy(..))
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
  , isPsChar
  , isPsString
  , matchStructFields
  , opaqueHandleSet
  , resolveAliasWith
  )

--------------------------------------------------------------------------------
-- Parameter Adaptation (PureScript ABI -> Rust)
--------------------------------------------------------------------------------

type ParamListResult = { pre :: Array String, exprs :: Array String }

type ArgAdapt = { pre :: Array String, expr :: String }

adaptParamList
  :: IdiomaticFfiConfig
  -> ParsedRustFile
  -> HandleModes
  -> CallCtx
  -> Set.Set Int
  -> Array ExprType
  -> Array String
  -> Array RustParam
  -> (Int -> String)
  -> String
  -> ParamListResult
adaptParamList cfg parsed handleModes ctx pborrowIdxs psTys abiTys rustParams mkVar tmpPrefix =
  let
    opaqueHandles = opaqueHandleSet cfg
    prePass =
      if ctx == CtxAsyncAff then
        collectAsyncManagedHandles cfg parsed opaqueHandles handleModes psTys abiTys rustParams mkVar tmpPrefix
      else
        { pre: [], refs: [], prebound: Map.empty }
    aliasPre = emitAsyncAliasChecks handleModes prePass.refs
    step acc (Tuple i rp) =
      let
        psTy = fromMaybe Any (Array.index psTys i)
        abiTy = fromMaybe "crate::UnknownType" (Array.index abiTys i)
        preboundVar = Map.lookup i prePass.prebound
        res = adaptArgWithPrebound cfg parsed opaqueHandles handleModes ctx (Set.member i pborrowIdxs) preboundVar psTy abiTy rp.ty (mkVar i) (tmpPrefix <> show i)
      in { pre: acc.pre <> res.pre, exprs: Array.snoc acc.exprs res.expr }
    adapted = foldl step { pre: [], exprs: [] } (Array.mapWithIndex Tuple rustParams)
  in
    { pre: prePass.pre <> aliasPre <> adapted.pre
    , exprs: adapted.exprs
    }

collectAsyncManagedHandles
  :: IdiomaticFfiConfig
  -> ParsedRustFile
  -> Set.Set String
  -> HandleModes
  -> Array ExprType
  -> Array String
  -> Array RustParam
  -> (Int -> String)
  -> String
  -> { pre :: Array String, refs :: Array ManagedParamRef, prebound :: Map Int String }
collectAsyncManagedHandles cfg parsed opaqueHandles handleModes psTys abiTys rustParams mkVar tmpPrefix =
  foldl step { pre: [], refs: [], prebound: Map.empty } (Array.mapWithIndex Tuple rustParams)
  where
  isManaged n = maybe false isManagedMode (Map.lookup n handleModes)
  step acc (Tuple i rp) =
    let
      psTy = fromMaybe Any (Array.index psTys i)
      abiTy = fromMaybe "crate::UnknownType" (Array.index abiTys i)
      varExpr = mkVar i
      tmp = tmpPrefix <> show i
      hVar = tmp <> "_h"
      resolved = resolveAliasWith opaqueHandles parsed rp.ty
    in case managedTarget resolved of
      Just { name, isOptional } ->
        let
          bindLine =
            if isOptional then
              "let " <> hVar <> " = " <> extractOptHandleRc cfg psTy abiTy name varExpr <> ";"
            else
              "let " <> hVar <> " = " <> unboxHandleRc cfg parsed name abiTy varExpr <> ";"
        in
          { pre: Array.snoc acc.pre bindLine
          , refs: Array.snoc acc.refs { var: hVar, handleName: name, isOptional }
          , prebound: Map.insert i hVar acc.prebound
          }
      Nothing -> acc
  managedTarget = case _ of
    RRef (RNamed n _) | isManaged n -> Just { name: n, isOptional: false }
    RMutRef (RNamed n _) | isManaged n -> Just { name: n, isOptional: false }
    RNamed n _ | isManaged n -> Just { name: n, isOptional: false }
    ROption inner -> case resolveAliasWith opaqueHandles parsed inner of
      RRef (RNamed n _) | isManaged n -> Just { name: n, isOptional: true }
      RMutRef (RNamed n _) | isManaged n -> Just { name: n, isOptional: true }
      RNamed n _ | isManaged n -> Just { name: n, isOptional: true }
      _ -> Nothing
    _ -> Nothing

adaptArg
  :: IdiomaticFfiConfig
  -> ParsedRustFile
  -> HandleModes
  -> CallCtx
  -> ExprType
  -> String
  -> RustTy
  -> String
  -> String
  -> ArgAdapt
adaptArg cfg parsed handleModes ctx =
  adaptArgWithPrebound cfg parsed (opaqueHandleSet cfg) handleModes ctx false Nothing

adaptArgWithPrebound
  :: IdiomaticFfiConfig
  -> ParsedRustFile
  -> Set.Set String
  -> HandleModes
  -> CallCtx
  -> Boolean
  -> Maybe String
  -> ExprType
  -> String
  -> RustTy
  -> String
  -> String
  -> ArgAdapt
adaptArgWithPrebound cfg parsed opaqueHandles handleModes ctx isBorrowedParam preboundVar psTy abiTy rawRustTy varExpr tmp =
  case resolveAliasWith opaqueHandles parsed rawRustTy of
    RUnit -> { pre: [], expr: "()" }
    RBool ->
      { pre: []
      , expr: if abiTy == "bool" then varExpr else "(" <> varExpr <> ").unwrap_bool()"
      }
    RChar ->
      { pre: []
      , expr: if abiTy == "char" then varExpr else "(" <> varExpr <> ").unwrap_char()"
      }
    RI64 -> { pre: [], expr: asI64 abiTy varExpr }
    RI32 -> { pre: [], expr: "(" <> asI64 abiTy varExpr <> ") as i32" }
    RIsize -> { pre: [], expr: "(" <> asI64 abiTy varExpr <> ") as isize" }
    RU64 -> { pre: [], expr: "(" <> asI64 abiTy varExpr <> ") as u64" }
    RU32 -> { pre: [], expr: "(" <> asI64 abiTy varExpr <> ") as u32" }
    RU16 | isPsChar psTy ->
      let ch = if abiTy == "char" then varExpr else "(" <> varExpr <> ").unwrap_char()"
      in { pre: [], expr: "purust_core::purust_char_to_code_unit(" <> ch <> ")" }
    RU16 -> { pre: [], expr: "(" <> asI64 abiTy varExpr <> ") as u16" }
    RU8 -> { pre: [], expr: "(" <> asI64 abiTy varExpr <> ") as u8" }
    RUsize -> { pre: [], expr: "(" <> asI64 abiTy varExpr <> ") as usize" }
    RF64 -> { pre: [], expr: asF64 abiTy varExpr }
    RF32 -> { pre: [], expr: if abiTy == "f32" then varExpr else "(" <> asF64 abiTy varExpr <> ") as f32" }

    RStr -> adaptStrRef abiTy varExpr tmp
    RString -> { pre: [], expr: utf8LossyExpr abiTy varExpr }

    RRawString isRef ->
      let rawS = if isStrAbi abiTy then "(" <> varExpr <> ").into_std_string()" else "(" <> varExpr <> ").unwrap_string()"
      in if isRef then
        { pre: ["let " <> tmp <> "_raw = purust_core::RawString(" <> rawS <> ");"]
        , expr: "&" <> tmp <> "_raw"
        }
      else
        { pre: [], expr: "purust_core::RawString(" <> rawS <> ")" }

    RGeneric isRef ->
      if String.indexOf (Pattern "std::rc::Rc<") abiTy == Just 0 then
        { pre: [], expr: if isRef then (if isBorrowedParam then varExpr else "&" <> varExpr) else varExpr }
      else
        adaptArgWithPrebound cfg parsed opaqueHandles handleModes ctx isBorrowedParam preboundVar psTy abiTy (RValue isRef) varExpr tmp

    RValue isRef ->
      let
        base =
          if abiTy == "crate::UnknownType" || abiTy == "purust_core::Value" then varExpr
          else boxAbiToValue cfg psTy abiTy varExpr
        val = if parsed.normalizeValueStrings then "purust_core::purust_normalize_ffi_value(" <> base <> ")" else base
      in if isRef then
        if val == varExpr then { pre: [], expr: "&" <> varExpr }
        else { pre: ["let " <> tmp <> "_val = " <> val <> ";"], expr: "&" <> tmp <> "_val" }
      else { pre: [], expr: val }

    RJsonValue isRef ->
      let valExpr = boxAbiToValue cfg psTy abiTy varExpr
      in adaptJsonParam isRef valExpr tmp

    RCow inner -> case resolveAliasWith opaqueHandles parsed inner of
      RNamed "str" [] ->
        if abiTy == "purust_core::PursString" then
          { pre: [], expr: varExpr <> ".to_utf8_cow()" }
        else if abiTy == "String" then
          { pre: [], expr: "purust_core::purust_string_to_utf8_cow(" <> varExpr <> ".as_str())" }
        else
          { pre: ["let " <> tmp <> "_raw = (" <> varExpr <> ").unwrap_string();"]
          , expr: "purust_core::purust_string_to_utf8_cow(&" <> tmp <> "_raw)"
          }
      RUnsizedSlice RU16 | isPsString psTy ->
        { pre: [], expr: "std::borrow::Cow::Owned(purust_core::purust_string_to_utf16(" <> rawStrRef abiTy varExpr <> "))" }
      RUnsizedSlice elemRust -> adaptCowSlice cfg parsed handleModes ctx psTy elemRust varExpr tmp
      _ -> { pre: [], expr: varExpr }

    RImplAsRef inner -> case resolveAliasWith opaqueHandles parsed inner of
      RNamed "str" [] -> adaptStrRef abiTy varExpr tmp
      RUnsizedSlice RU16 | isPsString psTy ->
        { pre: [], expr: "purust_core::purust_string_to_utf16(" <> rawStrRef abiTy varExpr <> ")" }
      RUnsizedSlice elemRust -> adaptZeroCopySlice cfg parsed handleModes ctx psTy elemRust varExpr tmp
      _ -> { pre: [], expr: varExpr }

    RImplInto inner -> case resolveAliasWith opaqueHandles parsed inner of
      RString -> { pre: [], expr: utf8LossyExpr abiTy varExpr }
      other -> adaptArgWithPrebound cfg parsed opaqueHandles handleModes ctx isBorrowedParam preboundVar psTy abiTy other varExpr tmp

    RImplIntoIter elemRust ->
      { pre: [], expr: adaptVecExpr cfg parsed handleModes ctx psTy elemRust varExpr tmp }

    ROption innerRust ->
      adaptOptionArg cfg parsed opaqueHandles handleModes ctx preboundVar psTy abiTy innerRust varExpr tmp

    RResult okTy (RVec RU16) | isPsString psTy, Just owned <- (case okTy of
      RStr -> Just false
      RGeneric false -> Just true
      _ -> Nothing) ->
      let
        mkOk sExpr ownedExpr = "std::result::Result::Ok(" <> (if owned then ownedExpr else sExpr) <> ")"
      in if abiTy == "purust_core::PursString" then
        { pre: []
        , expr: "if (" <> varExpr <> ").is_unshifted_utf8_fast() { " <> mkOk ("(" <> varExpr <> ").as_str()") varExpr <> " } else { std::result::Result::Err(purust_core::purust_string_to_utf16((" <> varExpr <> ").as_str())) }"
        }
      else if abiTy == "String" then
        { pre: if owned then [] else ["let " <> tmp <> "_s = (" <> varExpr <> ").as_str();"]
        , expr:
            let sRef = if owned then "(" <> varExpr <> ").as_str()" else tmp <> "_s"
            in "if " <> sRef <> ".is_ascii() || " <> sRef <> ".chars().all(|__c| (__c as u32) < 0xd800) { " <> mkOk sRef varExpr <> " } else { std::result::Result::Err(purust_core::purust_string_to_utf16(" <> sRef <> ")) }"
        }
      else
        { pre: ["let " <> tmp <> "_raw = (" <> varExpr <> ").unwrap_string();"] <> if owned then [] else ["let " <> tmp <> "_s = " <> tmp <> "_raw.as_str();"]
        , expr:
            let sRef = if owned then tmp <> "_raw.as_str()" else tmp <> "_s"
            in "if " <> sRef <> ".is_ascii() || " <> sRef <> ".chars().all(|__c| (__c as u32) < 0xd800) { " <> mkOk sRef (tmp <> "_raw") <> " } else { std::result::Result::Err(purust_core::purust_string_to_utf16(" <> sRef <> ")) }"
        }

    RResult okRust errRust ->
      let
        { left, right } = fromMaybe { left: Any, right: Any } (asEither psTy)
        eitherPath = if cfg.modName == "Data_Either" then "crate::Either" else "Purs_Data_Either::Either"
        rcEither =
          if abiTy == "std::rc::Rc<" <> eitherPath <> ">" then "(" <> varExpr <> ").as_ref()"
          else "(" <> varExpr <> ").unwrap_class_shared::<" <> eitherPath <> ">().as_ref()"
        okExpr = adaptInlineArg cfg parsed handleModes ctx right "crate::UnknownType" okRust "__v.clone()" (tmp <> "_ok")
        errExpr = adaptInlineArg cfg parsed handleModes ctx left "crate::UnknownType" errRust "__e.clone()" (tmp <> "_err")
      in
        { pre: []
        , expr: "match " <> rcEither <> " { " <> eitherPath <> "::Right(__v) => std::result::Result::Ok(" <> okExpr <> "), " <> eitherPath <> "::Left(__e) => std::result::Result::Err(" <> errExpr <> ") }"
        }

    RVec RU16 | isPsString psTy ->
      { pre: [], expr: "purust_core::purust_string_to_utf16(" <> rawStrRef abiTy varExpr <> ")" }

    RVec elemRust ->
      { pre: [], expr: adaptVecExpr cfg parsed handleModes ctx psTy elemRust varExpr tmp }

    RSlice RU16 | isPsString psTy ->
      { pre: [ "let " <> tmp <> "_u16 = purust_core::purust_string_to_utf16(" <> rawStrRef abiTy varExpr <> ");" ]
      , expr: tmp <> "_u16.as_slice()"
      }

    RSlice elemRust ->
      adaptZeroCopySlice cfg parsed handleModes ctx psTy elemRust varExpr tmp

    RTuple aRust bRust ->
      let
        { fst, snd } = fromMaybe { fst: Any, snd: Any } (asTuple psTy)
        tuplePath = if cfg.modName == "Data_Tuple" then "crate::Tuple" else "Purs_Data_Tuple::Tuple"
        rcTuple =
          if abiTy == "std::rc::Rc<" <> tuplePath <> ">" then "(" <> varExpr <> ").as_ref()"
          else "(" <> varExpr <> ").unwrap_class_shared::<" <> tuplePath <> ">().as_ref()"
        aRes = adaptArg cfg parsed handleModes ctx fst "crate::UnknownType" aRust (tmp <> "_a") (tmp <> "_fst")
        bRes = adaptArg cfg parsed handleModes ctx snd "crate::UnknownType" bRust (tmp <> "_b") (tmp <> "_snd")
      in
        { pre:
            [ "let (" <> tmp <> "_a, " <> tmp <> "_b) = match " <> rcTuple <> " { " <> tuplePath <> "::Tuple(__a, __b) => (__a.clone(), __b.clone()) };" ]
            <> aRes.pre <> bRes.pre
        , expr: "(" <> aRes.expr <> ", " <> bRes.expr <> ")"
        }

    RImplFn { args: cbRustArgs, ret: cbRustRet } ->
      { pre: []
      , expr: adaptCallback cfg parsed handleModes (adaptInlineArg cfg parsed handleModes) psTy abiTy cbRustArgs cbRustRet varExpr tmp
      }

    RFuncN f -> { pre: [], expr: adaptIdiomaticFuncN f.arity f.args f.ret abiTy varExpr }

    RSmartPtr { kind, inner } ->
      case resolveAliasWith opaqueHandles parsed inner of
        RImplFn { args: cbRustArgs, ret: cbRustRet } ->
          let cbExpr = adaptCallback cfg parsed handleModes (adaptInlineArg cfg parsed handleModes) psTy abiTy cbRustArgs cbRustRet varExpr tmp
          in { pre: [], expr: wrapSmartPtr kind cbExpr }
        RAny sendSync ->
          let
            base = boxAbiToValue cfg psTy abiTy varExpr
            traitTy = if sendSync then "dyn std::any::Any + Send + Sync" else "dyn std::any::Any"
            wrapped = case kind of
              "Arc" -> "std::sync::Arc::new(" <> base <> ") as std::sync::Arc<" <> traitTy <> ">"
              "Rc" -> "std::rc::Rc::new(" <> base <> ") as std::rc::Rc<" <> traitTy <> ">"
              _ -> "Box::new(" <> base <> ") as Box<" <> traitTy <> ">"
          in { pre: [], expr: wrapped }
        RNamed "str" [] ->
          let utf8 = "purust_core::purust_string_to_utf8_lossy(" <> rawStrRef abiTy varExpr <> ")"
          in { pre: [], expr: smartPtrFromStr kind utf8 }
        RUnsizedSlice RU16 | isPsString psTy ->
          { pre: [], expr: smartPtrFromVec kind ("purust_core::purust_string_to_utf16(" <> rawStrRef abiTy varExpr <> ")") }
        RUnsizedSlice elemRust ->
          let vecExpr = adaptVecExpr cfg parsed handleModes ctx psTy elemRust varExpr tmp
          in { pre: [], expr: smartPtrFromVec kind vecExpr }
        RNamed name _ ->
          if maybe false isManagedMode (Map.lookup name handleModes) then
            compileErrorAdapt ("purust FFI: `" <> kind <> "<" <> name <> ">` cannot be mixed with `&mut " <> name <> "` or `// purust:consume` on the same handle; take `&" <> name <> "`, `&mut " <> name <> "`, or `" <> name <> "` by value")
          else
            { pre: [], expr: unboxHandleRc cfg parsed name abiTy varExpr }
        RValue false | kind == "Rc" || kind == "Arc" ->
          if startsWith "std::rc::Rc<" abiTy then
            { pre: [], expr: varExpr }
          else
            { pre: [], expr: wrapSmartPtr kind (boxAbiToValue cfg psTy abiTy varExpr) }
        _ ->
          { pre: [], expr: varExpr }

    RMutRef inner ->
      if ctx == CtxPure then
        compileErrorAdapt "purust FFI: `&mut ...` is only allowed in `Effect`, `EffectFnN`, or `EffectFnAff` functions, not pure functions"
      else case resolveAliasWith opaqueHandles parsed inner of
        RSlice _ ->
          compileErrorAdapt "purust FFI: `&mut [T]` is not allowed on immutable PureScript `Array` values; take `&[T]` or `Vec<T>`, or wrap mutable state in an opaque `foreign import data` handle"
        RUnsizedSlice _ ->
          compileErrorAdapt "purust FFI: `&mut [T]` is not allowed on immutable PureScript `Array` values; take `&[T]` or `Vec<T>`, or wrap mutable state in an opaque `foreign import data` handle"
        RVec _ ->
          compileErrorAdapt "purust FFI: `&mut Vec<T>` is not allowed on immutable PureScript `Array` values; take `&[T]` or `Vec<T>`, or wrap mutable state in an opaque `foreign import data` handle"
        RNamed name _ -> case Map.lookup name handleModes of
          Just mode | isManagedMode mode ->
            let
              Tuple bindPre rcVar = resolveHandleRcVar cfg parsed preboundVar name abiTy varExpr tmp
              res = adaptManagedRef ctx name mode true rcVar tmp
            in { pre: bindPre <> res.pre, expr: res.expr }
          _ ->
            compileErrorAdapt ("purust FFI: `&mut " <> name <> "` is only supported for opaque `foreign import data` handles declared in this module")
        _ ->
          compileErrorAdapt "purust FFI: `&mut ...` is only supported for opaque `foreign import data` handles inside `Effect` or `EffectFnAff`"

    RRef inner ->
      case resolveAliasWith opaqueHandles parsed inner of
        RSmartPtr { kind, inner: RValue false } | kind == "Rc" || kind == "Arc" ->
          if startsWith "std::rc::Rc<" abiTy then
            { pre: [], expr: if isBorrowedParam then varExpr else "&" <> varExpr }
          else
            { pre: ["let " <> tmp <> "_rc = " <> wrapSmartPtr kind (boxAbiToValue cfg psTy abiTy varExpr) <> ";"]
            , expr: "&" <> tmp <> "_rc"
            }
        RNamed "PursString" [] ->
          if abiTy == "purust_core::PursString" then
            { pre: [], expr: "&" <> varExpr }
          else
            { pre: ["let " <> tmp <> "_ps = (" <> varExpr <> ").unwrap_purs_string();"]
            , expr: "&" <> tmp <> "_ps"
            }
        RNamed name _ ->
          case Map.lookup name parsed.structs of
            Just st | isJust (asClosedRecord psTy) && not (Set.member name opaqueHandles) ->
              let structExpr = adaptRecordToStruct cfg parsed handleModes ctx psTy st varExpr tmp
              in { pre: ["let " <> tmp <> "_rec = " <> structExpr <> ";"], expr: "&" <> tmp <> "_rec" }
            _ -> case Map.lookup name handleModes of
              Just mode | isManagedMode mode ->
                let
                  Tuple bindPre rcVar = resolveHandleRcVar cfg parsed preboundVar name abiTy varExpr tmp
                  res = adaptManagedRef ctx name mode false rcVar tmp
                in { pre: bindPre <> res.pre, expr: res.expr }
              _ ->
                if startsWith "std::rc::Rc<" abiTy then
                  { pre: [], expr: "&*" <> varExpr }
                else
                  { pre: ["let " <> tmp <> "_h = " <> unboxHandleRc cfg parsed name abiTy varExpr <> ";"]
                  , expr: "&*" <> tmp <> "_h"
                  }
        _ ->
          let innerAdapt = adaptArg cfg parsed handleModes ctx psTy abiTy inner varExpr tmp
          in
            { pre: innerAdapt.pre <> ["let " <> tmp <> "_ref = " <> innerAdapt.expr <> ";"]
            , expr: "&" <> tmp <> "_ref"
            }

    RNamed name _ ->
      case Map.lookup name parsed.structs of
        Just st | isJust (asClosedRecord psTy) && not (Set.member name opaqueHandles) ->
          { pre: [], expr: adaptRecordToStruct cfg parsed handleModes ctx psTy st varExpr tmp }
        _ -> case Map.lookup name handleModes of
          Just mode | isManagedMode mode ->
            let
              Tuple bindPre rcVar = resolveHandleRcVar cfg parsed preboundVar name abiTy varExpr tmp
              res = adaptManagedValue ctx name mode rcVar tmp
            in { pre: bindPre <> res.pre, expr: res.expr }
          _ ->
            if startsWith "std::rc::Rc<" abiTy then
              { pre: [], expr: "(*" <> varExpr <> ").clone()" }
            else if abiTy == "crate::UnknownType" then
              { pre: [], expr: "(*(" <> unboxHandleRc cfg parsed name abiTy varExpr <> ")).clone()" }
            else
              { pre: [], expr: varExpr }

    _ ->
      { pre: [], expr: varExpr }

resolveHandleRcVar
  :: IdiomaticFfiConfig
  -> ParsedRustFile
  -> Maybe String
  -> String
  -> String
  -> String
  -> String
  -> Tuple (Array String) String
resolveHandleRcVar cfg parsed preboundVar name abiTy varExpr tmp = case preboundVar of
  Just hVar -> Tuple [] hVar
  Nothing ->
    if startsWith "std::rc::Rc<" abiTy then Tuple [] varExpr
    else
      let hVar = tmp <> "_h"
      in Tuple ["let " <> hVar <> " = " <> unboxHandleRc cfg parsed name abiTy varExpr <> ";"] hVar

extractOptHandleRc :: IdiomaticFfiConfig -> ExprType -> String -> String -> String -> String
extractOptHandleRc cfg psTy abiTy handleName varExpr = case asNullable psTy of
  Just _ ->
    let
      nullablePath = if cfg.modName == "Data_Nullable" then "crate::Nullable" else "Purs_Data_Nullable::Nullable"
      rcNullable =
        if abiTy == "std::rc::Rc<" <> nullablePath <> ">" then "(" <> varExpr <> ")"
        else "(" <> varExpr <> ").unwrap_class_shared::<" <> nullablePath <> ">()"
    in "match (" <> rcNullable <> ").value() { std::option::Option::Some(__v) => std::option::Option::Some((__v).unwrap_class_shared::<crate::" <> handleName <> ">()), std::option::Option::None => std::option::Option::None }"
  Nothing ->
    let
      maybePath = if cfg.modName == "Data_Maybe" then "crate::Maybe" else "Purs_Data_Maybe::Maybe"
      rcMaybe =
        if abiTy == "std::rc::Rc<" <> maybePath <> ">" then "(" <> varExpr <> ").as_ref()"
        else "(" <> varExpr <> ").unwrap_class_shared::<" <> maybePath <> ">().as_ref()"
    in "match " <> rcMaybe <> " { " <> maybePath <> "::Just(__v) => std::option::Option::Some((__v).unwrap_class_shared::<crate::" <> handleName <> ">()), " <> maybePath <> "::Nothing => std::option::Option::None }"

adaptOptionArg
  :: IdiomaticFfiConfig
  -> ParsedRustFile
  -> Set.Set String
  -> HandleModes
  -> CallCtx
  -> Maybe String
  -> ExprType
  -> String
  -> RustTy
  -> String
  -> String
  -> ArgAdapt
adaptOptionArg cfg parsed opaqueHandles handleModes ctx preboundVar psTy abiTy rawInner varExpr tmp =
  case resolveAliasWith opaqueHandles parsed rawInner of
    RMutRef inner ->
      if ctx == CtxPure then
        compileErrorAdapt "purust FFI: `Option<&mut ...>` is only allowed in `Effect`, `EffectFnN`, or `EffectFnAff` functions, not pure functions"
      else case resolveAliasWith opaqueHandles parsed inner of
        RNamed name _ -> case Map.lookup name handleModes of
          Just mode | isManagedMode mode -> adaptOptHandle name mode OptHandleMutRef
          _ -> compileErrorAdapt ("purust FFI: `Option<&mut " <> name <> ">` is only supported for opaque `foreign import data` handles")
        _ -> compileErrorAdapt "purust FFI: `Option<&mut ...>` is only supported for opaque `foreign import data` handles"
    RRef (RNamed name _) | Set.member name opaqueHandles || Map.member name handleModes ->
      adaptOptHandle name (fromMaybe HandleRaw (Map.lookup name handleModes)) OptHandleRef
    RNamed name _ | maybe false isManagedMode (Map.lookup name handleModes) ->
      adaptOptHandle name (fromMaybe HandleRaw (Map.lookup name handleModes)) OptHandleOwned
    RJsonValue isRef | isNothing (asNullable psTy) && isNothing (asMaybe psTy) ->
      let valExpr = boxAbiToValue cfg psTy abiTy varExpr
      in adaptJsonOptionParam isRef valExpr tmp
    innerRust ->
      let
        Tuple ownedInner borrowMethod = case innerRust of
          RStr -> Tuple RString (Just ".as_deref()")
          RSlice elem -> Tuple (RVec elem) (Just ".as_deref()")
          RRawString true -> Tuple (RRawString false) (Just ".as_ref()")
          RValue true -> Tuple (RValue false) (Just ".as_ref()")
          RJsonValue true -> Tuple (RJsonValue false) (Just ".as_ref()")
          RRef inner -> Tuple inner (Just ".as_ref()")
          other -> Tuple other Nothing
        optExpr = case asNullable psTy of
          Just innerPs ->
            let
              nullablePath = if cfg.modName == "Data_Nullable" then "crate::Nullable" else "Purs_Data_Nullable::Nullable"
              rcNullable =
                if abiTy == "std::rc::Rc<" <> nullablePath <> ">" then "(" <> varExpr <> ")"
                else "(" <> varExpr <> ").unwrap_class_shared::<" <> nullablePath <> ">()"
              innerExpr = adaptInlineArg cfg parsed handleModes ctx innerPs "crate::UnknownType" ownedInner "__v" (tmp <> "_some")
            in "match (" <> rcNullable <> ").value() { std::option::Option::Some(__v) => std::option::Option::Some(" <> innerExpr <> "), std::option::Option::None => std::option::Option::None }"
          Nothing ->
            let
              innerPs = fromMaybe Any (asMaybe psTy)
              maybePath = if cfg.modName == "Data_Maybe" then "crate::Maybe" else "Purs_Data_Maybe::Maybe"
              rcMaybe =
                if abiTy == "std::rc::Rc<" <> maybePath <> ">" then "(" <> varExpr <> ").as_ref()"
                else "(" <> varExpr <> ").unwrap_class_shared::<" <> maybePath <> ">().as_ref()"
              innerExpr = adaptInlineArg cfg parsed handleModes ctx innerPs "crate::UnknownType" ownedInner "__v.clone()" (tmp <> "_some")
            in "match " <> rcMaybe <> " { " <> maybePath <> "::Just(__v) => std::option::Option::Some(" <> innerExpr <> "), " <> maybePath <> "::Nothing => std::option::Option::None }"
      in case borrowMethod of
        Just m -> { pre: ["let " <> tmp <> "_opt = " <> optExpr <> ";"], expr: tmp <> "_opt" <> m }
        Nothing -> { pre: [], expr: optExpr }
  where
  adaptOptHandle name mode kind =
    let
      Tuple bindPre optRcVar = case preboundVar of
        Just hVar -> Tuple [] hVar
        Nothing ->
          let hVar = tmp <> "_h"
          in Tuple ["let " <> hVar <> " = " <> extractOptHandleRc cfg psTy abiTy name varExpr <> ";"] hVar
      res = adaptManagedOption ctx name mode kind optRcVar tmp
    in { pre: bindPre <> res.pre, expr: res.expr }

isStrAbi :: String -> Boolean
isStrAbi s = s == "purust_core::PursString" || s == "String"

rawStrRef :: String -> String -> String
rawStrRef abiTy varExpr = if isStrAbi abiTy then varExpr <> ".as_str()" else "&(" <> varExpr <> ").unwrap_string()"

utf8LossyExpr :: String -> String -> String
utf8LossyExpr abiTy varExpr =
  if abiTy == "purust_core::PursString" then varExpr <> ".to_utf8_lossy()"
  else "purust_core::purust_string_to_utf8_lossy(" <> rawStrRef abiTy varExpr <> ")"

adaptStrRef :: String -> String -> String -> ArgAdapt
adaptStrRef abiTy varExpr tmp =
  if abiTy == "purust_core::PursString" then
    { pre: ["let " <> tmp <> "_cow = " <> varExpr <> ".to_utf8_cow();"], expr: tmp <> "_cow.as_ref()" }
  else if abiTy == "String" then
    { pre: ["let " <> tmp <> "_cow = purust_core::purust_string_to_utf8_cow(" <> varExpr <> ".as_str());"], expr: tmp <> "_cow.as_ref()" }
  else
    { pre: ["let " <> tmp <> "_raw = (" <> varExpr <> ").unwrap_string();", "let " <> tmp <> "_cow = purust_core::purust_string_to_utf8_cow(&" <> tmp <> "_raw);"], expr: tmp <> "_cow.as_ref()" }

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
  :: IdiomaticFfiConfig
  -> ParsedRustFile
  -> HandleModes
  -> CallCtx
  -> ExprType
  -> RustTy
  -> String
  -> String
  -> ArgAdapt
adaptZeroCopySlice cfg parsed handleModes ctx psTy elemRust varExpr tmp = case elemRust of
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
        , "let " <> tmp <> "_slice: &[i32] = match " <> tmp <> "_src.resolve() { purust_core::Value::Int32Array(__ints) => __ints.as_slice(), _ => { " <> tmp <> "_vec = " <> tmp <> "_src.unwrap_array().iter().map(|__el| __el.unwrap_int() as i32).collect::<Vec<i32>>(); " <> tmp <> "_vec.as_slice() } };"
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
    let vecExpr = adaptVecExpr cfg parsed handleModes ctx psTy elemRust varExpr tmp
    in { pre: ["let " <> tmp <> "_vec = " <> vecExpr <> ";"], expr: tmp <> "_vec.as_slice()" }

adaptCowSlice
  :: IdiomaticFfiConfig
  -> ParsedRustFile
  -> HandleModes
  -> CallCtx
  -> ExprType
  -> RustTy
  -> String
  -> String
  -> ArgAdapt
adaptCowSlice cfg parsed handleModes ctx psTy elemRust varExpr tmp = case elemRust of
  RI64 ->
    { pre: ["let " <> tmp <> "_src = " <> varExpr <> ";"]
    , expr: "match " <> tmp <> "_src.resolve() { purust_core::Value::IntArray(__ints) => std::borrow::Cow::Borrowed(__ints.as_slice()), _ => std::borrow::Cow::Owned(" <> tmp <> "_src.unwrap_array().iter().map(|__el| __el.unwrap_int()).collect::<Vec<i64>>()) }"
    }
  RI32 ->
    { pre: ["let " <> tmp <> "_src = " <> varExpr <> ";"]
    , expr: "match " <> tmp <> "_src.resolve() { purust_core::Value::Int32Array(__ints) => std::borrow::Cow::Borrowed(__ints.as_slice()), _ => std::borrow::Cow::Owned(" <> tmp <> "_src.unwrap_array().iter().map(|__el| __el.unwrap_int() as i32).collect::<Vec<i32>>()) }"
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
    { pre: [], expr: "std::borrow::Cow::Owned(" <> adaptVecExpr cfg parsed handleModes ctx psTy elemRust varExpr tmp <> ")" }

adaptInlineArg
  :: IdiomaticFfiConfig
  -> ParsedRustFile
  -> HandleModes
  -> CallCtx
  -> ExprType
  -> String
  -> RustTy
  -> String
  -> String
  -> String
adaptInlineArg cfg parsed handleModes ctx psTy abiTy rustTy varExpr tmp =
  let res = adaptArg cfg parsed handleModes ctx psTy abiTy rustTy varExpr tmp
  in if Array.null res.pre then res.expr
     else "{ " <> String.joinWith " " res.pre <> " " <> res.expr <> " }"

adaptVecExpr
  :: IdiomaticFfiConfig
  -> ParsedRustFile
  -> HandleModes
  -> CallCtx
  -> ExprType
  -> RustTy
  -> String
  -> String
  -> String
adaptVecExpr cfg parsed handleModes ctx psTy elemRust varExpr tmp =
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
      let elemExpr = adaptInlineArg cfg parsed handleModes ctx elemPs "crate::UnknownType" elemRust "__el.clone()" (tmp <> "_el")
      in "(" <> varExpr <> ").unwrap_array().iter().map(|__el| " <> elemExpr <> ").collect::<Vec<_>>()"

adaptRecordToStruct
  :: IdiomaticFfiConfig
  -> ParsedRustFile
  -> HandleModes
  -> CallCtx
  -> ExprType
  -> RustStruct
  -> String
  -> String
  -> String
adaptRecordToStruct cfg parsed handleModes ctx psTy st varExpr tmp =
  case asClosedRecord psTy of
    Nothing -> varExpr
    Just psFields -> case matchStructFields psFields st.fields of
      Nothing -> varExpr
      Just matched ->
        let
          fieldInits = Array.mapWithIndex (\i f ->
            let
              rawGet = "(" <> varExpr <> ").__purust_get_field(" <> show f.psName <> ").expect(\"missing record field " <> f.psName <> "\")"
              valExpr = adaptInlineArg cfg parsed handleModes ctx f.psTy "crate::UnknownType" f.rustTy rawGet (tmp <> "_f" <> show i)
            in f.rustField <> ": " <> valExpr
          ) matched
        in "__purust_ffi::" <> st.name <> " { " <> String.joinWith ", " fieldInits <> " }"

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
