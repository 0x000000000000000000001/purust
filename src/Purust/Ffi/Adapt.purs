-- | Parameter and return value adaptation between PureScript ABI values and idiomatic Rust types.
module Purust.Ffi.Adapt
  ( ParamListResult
  , adaptParamList
  , adaptReturn
  ) where

import Prelude

import Data.Array as Array
import Data.Foldable (foldl)
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe, isJust)
import Data.Set as Set
import Data.String as String
import Data.String.Pattern (Pattern(..))
import Data.Tuple (Tuple(..))
import PureScript.Backend.Optimizer.CoreFn (ExprType(..))
import Purust.CodeGen (codegenExprTypeWithValueEnums, extractAllArgTypes, extractFinalRetType, recordFieldIdent, recordStructName)
import Purust.DataLayout (isForeignHandle, isValueEnum)
import Purust.Ffi.Parser (ParsedRustFile, RustParam, RustStruct, RustTy(..))
import Purust.Ffi.Types
  ( IdiomaticFfiConfig
  , adtModAndName
  , asAdt
  , asArrayElem
  , asClosedRecord
  , asEffect
  , asEither
  , asMaybe
  , asNullable
  , asTuple
  , asUncurriedEffectFn
  , asUncurriedPureFn
  , matchStructFields
  , resolveAlias
  )

-- Parameter Adaptation (PureScript ABI -> Rust)
--------------------------------------------------------------------------------

type ParamListResult = { pre :: Array String, exprs :: Array String }

adaptParamList
  :: IdiomaticFfiConfig
  -> ParsedRustFile
  -> Array ExprType
  -> Array String
  -> Array RustParam
  -> (Int -> String)
  -> String
  -> ParamListResult
adaptParamList cfg parsed psTys abiTys rustParams mkVar tmpPrefix =
  foldl step { pre: [], exprs: [] } (Array.mapWithIndex Tuple rustParams)
  where
  step acc (Tuple i rp) =
    let
      psTy = fromMaybe Any (Array.index psTys i)
      abiTy = fromMaybe "crate::UnknownType" (Array.index abiTys i)
      res = adaptArg cfg parsed psTy abiTy rp.ty (mkVar i) (tmpPrefix <> show i)
    in { pre: acc.pre <> res.pre, exprs: Array.snoc acc.exprs res.expr }

type ArgAdapt = { pre :: Array String, expr :: String }

adaptArg
  :: IdiomaticFfiConfig
  -> ParsedRustFile
  -> ExprType
  -> String
  -> RustTy
  -> String
  -> String
  -> ArgAdapt
adaptArg cfg parsed psTy abiTy rawRustTy varExpr tmp = case resolveAlias parsed rawRustTy of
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
  RU16 -> { pre: [], expr: "(" <> asI64 abiTy varExpr <> ") as u16" }
  RU8 -> { pre: [], expr: "(" <> asI64 abiTy varExpr <> ") as u8" }
  RUsize -> { pre: [], expr: "(" <> asI64 abiTy varExpr <> ") as usize" }
  RF64 -> { pre: [], expr: asF64 abiTy varExpr }
  RF32 -> { pre: [], expr: "(" <> asF64 abiTy varExpr <> ") as f32" }

  RStr ->
    if abiTy == "String" then
      { pre: ["let " <> tmp <> "_cow = purust_core::purust_string_to_utf8_cow(&" <> varExpr <> ");"]
      , expr: tmp <> "_cow.as_ref()"
      }
    else
      { pre:
          [ "let " <> tmp <> "_raw = (" <> varExpr <> ").unwrap_string();"
          , "let " <> tmp <> "_cow = purust_core::purust_string_to_utf8_cow(&" <> tmp <> "_raw);"
          ]
      , expr: tmp <> "_cow.as_ref()"
      }

  RString ->
    let rawS = if abiTy == "String" then "&" <> varExpr else "&(" <> varExpr <> ").unwrap_string()"
    in { pre: [], expr: "purust_core::purust_string_to_utf8_lossy(" <> rawS <> ")" }

  RRawString isRef ->
    let rawS = if abiTy == "String" then varExpr else "(" <> varExpr <> ").unwrap_string()"
    in if isRef then
      { pre: ["let " <> tmp <> "_raw = purust_core::RawString(" <> rawS <> ");"]
      , expr: "&" <> tmp <> "_raw"
      }
    else
      { pre: [], expr: "purust_core::RawString(" <> rawS <> ")" }

  RValue isRef ->
    if abiTy == "crate::UnknownType" || abiTy == "purust_core::Value" then
      { pre: [], expr: if isRef then "&" <> varExpr else varExpr }
    else
      let boxed = boxAbiToValue cfg psTy abiTy varExpr
      in if isRef then
        { pre: ["let " <> tmp <> "_val = " <> boxed <> ";"], expr: "&" <> tmp <> "_val" }
      else
        { pre: [], expr: boxed }

  ROption innerRust ->
    let
      Tuple ownedInner borrowMethod = case innerRust of
        RStr -> Tuple RString (Just ".as_deref()")
        RSlice elem -> Tuple (RVec elem) (Just ".as_deref()")
        RRawString true -> Tuple (RRawString false) (Just ".as_ref()")
        RValue true -> Tuple (RValue false) (Just ".as_ref()")
        RRef inner -> Tuple inner (Just ".as_ref()")
        other -> Tuple other Nothing
      optExpr = case asNullable psTy of
        Just innerPs ->
          let
            nullablePath = if cfg.modName == "Data_Nullable" then "crate::Nullable" else "Purs_Data_Nullable::Nullable"
            rcNullable =
              if abiTy == "std::rc::Rc<" <> nullablePath <> ">" then "(" <> varExpr <> ")"
              else "(" <> varExpr <> ").unwrap_class_shared::<" <> nullablePath <> ">()"
            innerExpr = adaptInlineArg cfg parsed innerPs "crate::UnknownType" ownedInner "__v" (tmp <> "_some")
          in "match (" <> rcNullable <> ").value() { std::option::Option::Some(__v) => std::option::Option::Some(" <> innerExpr <> "), std::option::Option::None => std::option::Option::None }"
        Nothing ->
          let
            innerPs = fromMaybe Any (asMaybe psTy)
            maybePath = if cfg.modName == "Data_Maybe" then "crate::Maybe" else "Purs_Data_Maybe::Maybe"
            rcMaybe =
              if abiTy == "std::rc::Rc<" <> maybePath <> ">" then "(" <> varExpr <> ").as_ref()"
              else "(" <> varExpr <> ").unwrap_class_shared::<" <> maybePath <> ">().as_ref()"
            innerExpr = adaptInlineArg cfg parsed innerPs "crate::UnknownType" ownedInner "__v.clone()" (tmp <> "_some")
          in "match " <> rcMaybe <> " { " <> maybePath <> "::Just(__v) => std::option::Option::Some(" <> innerExpr <> "), " <> maybePath <> "::Nothing => std::option::Option::None }"
    in case borrowMethod of
      Just m ->
        { pre: ["let " <> tmp <> "_opt = " <> optExpr <> ";"]
        , expr: tmp <> "_opt" <> m
        }
      Nothing ->
        { pre: [], expr: optExpr }

  RResult okRust errRust ->
    let
      { left, right } = fromMaybe { left: Any, right: Any } (asEither psTy)
      eitherPath = if cfg.modName == "Data_Either" then "crate::Either" else "Purs_Data_Either::Either"
      rcEither =
        if abiTy == "std::rc::Rc<" <> eitherPath <> ">" then "(" <> varExpr <> ").as_ref()"
        else "(" <> varExpr <> ").unwrap_class_shared::<" <> eitherPath <> ">().as_ref()"
      okExpr = adaptInlineArg cfg parsed right "crate::UnknownType" okRust "__v.clone()" (tmp <> "_ok")
      errExpr = adaptInlineArg cfg parsed left "crate::UnknownType" errRust "__e.clone()" (tmp <> "_err")
    in
      { pre: []
      , expr: "match " <> rcEither <> " { " <> eitherPath <> "::Right(__v) => std::result::Result::Ok(" <> okExpr <> "), " <> eitherPath <> "::Left(__e) => std::result::Result::Err(" <> errExpr <> ") }"
      }

  RVec elemRust ->
    let vecExpr = adaptVecExpr cfg parsed psTy elemRust varExpr tmp
    in { pre: [], expr: vecExpr }

  RSlice elemRust ->
    let vecExpr = adaptVecExpr cfg parsed psTy elemRust varExpr tmp
    in
      { pre: ["let " <> tmp <> "_vec = " <> vecExpr <> ";"]
      , expr: tmp <> "_vec.as_slice()"
      }

  RTuple aRust bRust ->
    let
      { fst, snd } = fromMaybe { fst: Any, snd: Any } (asTuple psTy)
      tuplePath = if cfg.modName == "Data_Tuple" then "crate::Tuple" else "Purs_Data_Tuple::Tuple"
      rcTuple =
        if abiTy == "std::rc::Rc<" <> tuplePath <> ">" then "(" <> varExpr <> ").as_ref()"
        else "(" <> varExpr <> ").unwrap_class_shared::<" <> tuplePath <> ">().as_ref()"
      aRes = adaptArg cfg parsed fst "crate::UnknownType" aRust (tmp <> "_a") (tmp <> "_fst")
      bRes = adaptArg cfg parsed snd "crate::UnknownType" bRust (tmp <> "_b") (tmp <> "_snd")
    in
      { pre:
          [ "let (" <> tmp <> "_a, " <> tmp <> "_b) = match " <> rcTuple <> " { " <> tuplePath <> "::Tuple(__a, __b) => (__a.clone(), __b.clone()) };" ]
          <> aRes.pre <> bRes.pre
      , expr: "(" <> aRes.expr <> ", " <> bRes.expr <> ")"
      }

  RImplFn { args: cbRustArgs, ret: cbRustRet } ->
    { pre: []
    , expr: adaptCallback cfg parsed psTy abiTy cbRustArgs cbRustRet varExpr tmp
    }

  RFuncN _ ->
    { pre: [], expr: varExpr }

  RSmartPtr { kind, inner } ->
    case inner of
      RImplFn { args: cbRustArgs, ret: cbRustRet } ->
        let cbExpr = adaptCallback cfg parsed psTy abiTy cbRustArgs cbRustRet varExpr tmp
        in { pre: [], expr: wrapSmartPtr kind cbExpr }
      RNamed name _ ->
        { pre: [], expr: unboxHandleRc cfg parsed name abiTy varExpr }
      _ ->
        { pre: [], expr: varExpr }

  RRef inner ->
    case inner of
      RNamed name _ ->
        case Map.lookup name parsed.structs of
          Just st | isJust (asClosedRecord psTy) && not (Set.member name (Set.fromFoldable cfg.foreignDataNames)) ->
            let structExpr = adaptRecordToStruct cfg parsed psTy st varExpr tmp
            in { pre: ["let " <> tmp <> "_rec = " <> structExpr <> ";"], expr: "&" <> tmp <> "_rec" }
          _ ->
            if startsWith "std::rc::Rc<" abiTy then
              { pre: [], expr: "&*" <> varExpr }
            else
              { pre: ["let " <> tmp <> "_h = " <> unboxHandleRc cfg parsed name abiTy varExpr <> ";"]
              , expr: "&*" <> tmp <> "_h"
              }
      _ ->
        let innerAdapt = adaptArg cfg parsed psTy abiTy inner varExpr tmp
        in
          { pre: innerAdapt.pre <> ["let " <> tmp <> "_ref = " <> innerAdapt.expr <> ";"]
          , expr: "&" <> tmp <> "_ref"
          }

  RNamed name _ ->
    case Map.lookup name parsed.structs of
      Just st | isJust (asClosedRecord psTy) && not (Set.member name (Set.fromFoldable cfg.foreignDataNames)) ->
        { pre: [], expr: adaptRecordToStruct cfg parsed psTy st varExpr tmp }
      _ ->
        if startsWith "std::rc::Rc<" abiTy then
          { pre: [], expr: "(*" <> varExpr <> ").clone()" }
        else if abiTy == "crate::UnknownType" then
          { pre: [], expr: "(*(" <> unboxHandleRc cfg parsed name abiTy varExpr <> ")).clone()" }
        else
          { pre: [], expr: varExpr }

  _ ->
    { pre: [], expr: varExpr }

adaptInlineArg :: IdiomaticFfiConfig -> ParsedRustFile -> ExprType -> String -> RustTy -> String -> String -> String
adaptInlineArg cfg parsed psTy abiTy rustTy varExpr tmp =
  let res = adaptArg cfg parsed psTy abiTy rustTy varExpr tmp
  in if Array.null res.pre then res.expr
     else "{ " <> String.joinWith " " res.pre <> " " <> res.expr <> " }"

adaptVecExpr :: IdiomaticFfiConfig -> ParsedRustFile -> ExprType -> RustTy -> String -> String -> String
adaptVecExpr cfg parsed psTy elemRust varExpr tmp =
  let
    elemPs = fromMaybe Any (asArrayElem psTy)
  in case elemRust of
    RI64 ->
      "match (" <> varExpr <> ").int_array() { std::option::Option::Some(__ints) => __ints.as_ref().clone(), std::option::Option::None => (" <> varExpr <> ").unwrap_array().iter().map(|__el| __el.unwrap_int()).collect::<Vec<i64>>() }"
    RF64 ->
      "match (" <> varExpr <> ").number_array() { std::option::Option::Some(__nums) => __nums.as_ref().clone(), std::option::Option::None => (" <> varExpr <> ").unwrap_array().iter().map(|__el| __el.unwrap_number()).collect::<Vec<f64>>() }"
    RValue false ->
      "(" <> varExpr <> ").unwrap_array().as_ref().clone()"
    _ ->
      let elemExpr = adaptInlineArg cfg parsed elemPs "crate::UnknownType" elemRust "__el.clone()" (tmp <> "_el")
      in "(" <> varExpr <> ").unwrap_array().iter().map(|__el| " <> elemExpr <> ").collect::<Vec<_>>()"

adaptRecordToStruct :: IdiomaticFfiConfig -> ParsedRustFile -> ExprType -> RustStruct -> String -> String -> String
adaptRecordToStruct cfg parsed psTy st varExpr tmp =
  case asClosedRecord psTy of
    Nothing -> varExpr
    Just psFields -> case matchStructFields psFields st.fields of
      Nothing -> varExpr
      Just matched ->
        let
          fieldInits = Array.mapWithIndex (\i f ->
            let
              rawGet = "(" <> varExpr <> ").__purust_get_field(" <> show f.psName <> ").expect(\"missing record field " <> f.psName <> "\")"
              valExpr = adaptInlineArg cfg parsed f.psTy "crate::UnknownType" f.rustTy rawGet (tmp <> "_f" <> show i)
            in f.rustField <> ": " <> valExpr
          ) matched
        in "__purust_ffi::" <> st.name <> " { " <> String.joinWith ", " fieldInits <> " }"

adaptCallback
  :: IdiomaticFfiConfig
  -> ParsedRustFile
  -> ExprType
  -> String
  -> Array RustTy
  -> RustTy
  -> String
  -> String
  -> String
adaptCallback cfg parsed psTy abiTy cbRustArgs cbRustRet varExpr tmp =
  let
    -- Determine callback contract: EffectFnN, FnN, or curried Func (possibly returning Effect)
    info = case asUncurriedEffectFn psTy of
      Just u -> { isUncurried: true, isEffectRet: false, arity: u.arity, psArgs: u.args, psRet: u.ret }
      Nothing -> case asUncurriedPureFn psTy of
        Just u -> { isUncurried: true, isEffectRet: false, arity: u.arity, psArgs: u.args, psRet: u.ret }
        Nothing ->
          let
            psArgs = extractAllArgTypes psTy
            psRet0 = extractFinalRetType psTy
          in case asEffect cfg psRet0 of
            Just effInner ->
              { isUncurried: false, isEffectRet: true, arity: Array.length psArgs, psArgs, psRet: effInner }
            Nothing ->
              { isUncurried: false, isEffectRet: false, arity: Array.length psArgs, psArgs, psRet: psRet0 }
    cbParams = Array.mapWithIndex (\i rTy -> "__cb" <> show i <> ": " <> renderRustParamType rTy) cbRustArgs
    convertedArgs = Array.mapWithIndex (\i rTy ->
      let
        psArgTy = fromMaybe Any (Array.index info.psArgs i)
        targetAbi =
          if info.isUncurried || abiTy == "crate::UnknownType" then "crate::UnknownType"
          else codegenExprTypeWithValueEnums cfg.valueEnums cfg.modName false psArgTy
        boxed = info.isUncurried || targetAbi == "crate::UnknownType"
      in adaptReturn cfg parsed psArgTy boxed targetAbi rTy ("__cb" <> show i)
    ) cbRustArgs
    invokeExpr =
      if info.isUncurried || abiTy == "crate::UnknownType" then
        "(" <> varExpr <> ").unwrap_func" <> show info.arity <> "()(" <> String.joinWith ", " convertedArgs <> ")"
      else
        "(" <> varExpr <> ")(" <> String.joinWith ", " convertedArgs <> ")"
    afterInvoke =
      if info.isEffectRet then
        "let __cb_eff = " <> invokeExpr <> "; let __cb_raw = __cb_eff.unwrap_func1()(purust_core::Value::Unit);"
      else
        "let __cb_raw = " <> invokeExpr <> ";"
    retAbi =
      if info.isUncurried || info.isEffectRet || abiTy == "crate::UnknownType" then "crate::UnknownType"
      else codegenExprTypeWithValueEnums cfg.valueEnums cfg.modName true info.psRet
    retAdapt = case cbRustRet of
      RUnit -> "let _ = __cb_raw;"
      _ -> adaptInlineArg cfg parsed info.psRet retAbi cbRustRet "__cb_raw" (tmp <> "_ret")
  in
    "move |" <> String.joinWith ", " cbParams <> "| { " <> afterInvoke <> " " <> retAdapt <> " }"

renderRustParamType :: RustTy -> String
renderRustParamType = case _ of
  RUnit -> "()"
  RBool -> "bool"
  RChar -> "char"
  RI64 -> "i64"
  RI32 -> "i32"
  RIsize -> "isize"
  RU64 -> "u64"
  RU32 -> "u32"
  RU16 -> "u16"
  RU8 -> "u8"
  RUsize -> "usize"
  RF64 -> "f64"
  RF32 -> "f32"
  RStr -> "&str"
  RString -> "String"
  RRawString true -> "&purust_core::RawString"
  RRawString false -> "purust_core::RawString"
  RValue true -> "&purust_core::Value"
  RValue false -> "purust_core::Value"
  ROption inner -> "std::option::Option<" <> renderRustParamType inner <> ">"
  RVec inner -> "Vec<" <> renderRustParamType inner <> ">"
  RSlice inner -> "&[" <> renderRustParamType inner <> "]"
  RTuple a b -> "(" <> renderRustParamType a <> ", " <> renderRustParamType b <> ")"
  RRef inner -> "&" <> renderRustParamType inner
  RNamed n _ -> "__purust_ffi::" <> n
  _ -> "_"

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
  "bool" -> "purust_core::Value::Bool(" <> expr <> ")"
  "char" -> "purust_core::Value::Char(" <> expr <> ")"
  "String" -> "purust_core::Value::String(" <> expr <> ")"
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
       else if startsWith "std::rc::Rc<" abiTy then "purust_core::Value::ClassShared(" <> expr <> ")"
       else "purust_core::Value::Class(std::rc::Rc::new(" <> expr <> "))"

--------------------------------------------------------------------------------
-- Return Adaptation (Rust -> PureScript ABI or boxed Value)
--------------------------------------------------------------------------------

adaptReturn
  :: IdiomaticFfiConfig
  -> ParsedRustFile
  -> ExprType
  -> Boolean -- targetIsBoxed (true -> purust_core::Value)
  -> String  -- targetAbiTy
  -> RustTy
  -> String  -- rustExpr
  -> String
adaptReturn cfg parsed psTy targetIsBoxed targetAbiTy rawRustTy expr = case resolveAlias parsed rawRustTy of
  RUnit ->
    if targetIsBoxed || targetAbiTy /= "()" then "{ let _ = " <> expr <> "; purust_core::Value::Unit }"
    else expr

  RBool ->
    if targetIsBoxed then "purust_core::Value::Bool(" <> expr <> ")" else expr

  RChar ->
    if targetIsBoxed then "purust_core::Value::Char(" <> expr <> ")" else expr

  RI64 ->
    if targetIsBoxed then "purust_core::Value::Int(" <> expr <> ")" else expr

  RI32 -> intRet expr
  RIsize -> intRet expr
  RU64 -> intRet expr
  RU32 -> intRet expr
  RU16 -> intRet expr
  RU8 -> intRet expr
  RUsize -> intRet expr

  RF64 ->
    if targetIsBoxed then "purust_core::Value::Number(" <> expr <> ")" else expr

  RF32 ->
    let f = "(" <> expr <> ") as f64"
    in if targetIsBoxed then "purust_core::Value::Number(" <> f <> ")" else f

  RString ->
    let enc = "purust_core::purust_string_from_utf8(&(" <> expr <> "))"
    in if targetIsBoxed then "purust_core::Value::String(" <> enc <> ")" else enc

  RStr ->
    let enc = "purust_core::purust_string_from_utf8(" <> expr <> ")"
    in if targetIsBoxed then "purust_core::Value::String(" <> enc <> ")" else enc

  RRawString _ ->
    let raw = "(" <> expr <> ").0"
    in if targetIsBoxed then "purust_core::Value::String(" <> raw <> ")" else raw

  RValue _ ->
    if targetIsBoxed || targetAbiTy == "crate::UnknownType" || targetAbiTy == "purust_core::Value" then expr
    else case targetAbiTy of
      "i64" -> "(" <> expr <> ").unwrap_int()"
      "f64" -> "(" <> expr <> ").unwrap_number()"
      "bool" -> "(" <> expr <> ").unwrap_bool()"
      "char" -> "(" <> expr <> ").unwrap_char()"
      "String" -> "(" <> expr <> ").unwrap_string()"
      "()" -> "{ let _ = " <> expr <> "; () }"
      _ -> expr

  ROption innerRust ->
    case asNullable psTy of
      Just innerPs ->
        let
          nullPrefix = if cfg.modName == "Data_Nullable" then "crate::" else "Purs_Data_Nullable::"
          someExpr = adaptReturn cfg parsed innerPs true "crate::UnknownType" innerRust "__v"
          rcExpr = "match " <> expr <> " { std::option::Option::Some(__v) => " <> nullPrefix <> "Data_Nullable_notNull(" <> someExpr <> "), std::option::Option::None => " <> nullPrefix <> "Data_Nullable_null() }"
        in if targetIsBoxed then "purust_core::Value::Class(std::rc::Rc::new(" <> rcExpr <> "))" else rcExpr
      Nothing ->
        let
          innerPs = fromMaybe Any (asMaybe psTy)
          maybePath = if cfg.modName == "Data_Maybe" then "crate::Maybe" else "Purs_Data_Maybe::Maybe"
          someExpr = adaptReturn cfg parsed innerPs true "crate::UnknownType" innerRust "__v"
          rcExpr = "match " <> expr <> " { std::option::Option::Some(__v) => std::rc::Rc::new(" <> maybePath <> "::Just(" <> someExpr <> ")), std::option::Option::None => std::rc::Rc::new(" <> maybePath <> "::Nothing) }"
        in if targetIsBoxed then "purust_core::Value::ClassShared(" <> rcExpr <> ")" else rcExpr

  RResult okRust errRust ->
    let
      { left, right } = fromMaybe { left: Any, right: Any } (asEither psTy)
      eitherPath = if cfg.modName == "Data_Either" then "crate::Either" else "Purs_Data_Either::Either"
      okExpr = adaptReturn cfg parsed right true "crate::UnknownType" okRust "__v"
      errExpr = adaptReturn cfg parsed left true "crate::UnknownType" errRust "__e"
      rcExpr = "match " <> expr <> " { std::result::Result::Ok(__v) => std::rc::Rc::new(" <> eitherPath <> "::Right(" <> okExpr <> ")), std::result::Result::Err(__e) => std::rc::Rc::new(" <> eitherPath <> "::Left(" <> errExpr <> ")) }"
    in if targetIsBoxed then "purust_core::Value::ClassShared(" <> rcExpr <> ")" else rcExpr

  RVec elemRust ->
    let elemPs = fromMaybe Any (asArrayElem psTy)
    in case elemRust of
      RI64 -> "purust_core::Value::IntArray(std::rc::Rc::new(" <> expr <> "))"
      RF64 -> "purust_core::Value::NumberArray(std::rc::Rc::new(" <> expr <> "))"
      RValue false -> "purust_core::mk_array(" <> expr <> ")"
      _ ->
        let elExpr = adaptReturn cfg parsed elemPs true "crate::UnknownType" elemRust "__el"
        in "purust_core::mk_array((" <> expr <> ").into_iter().map(|__el| " <> elExpr <> ").collect())"

  RTuple aRust bRust ->
    let
      { fst, snd } = fromMaybe { fst: Any, snd: Any } (asTuple psTy)
      tuplePath = if cfg.modName == "Data_Tuple" then "crate::Tuple" else "Purs_Data_Tuple::Tuple"
      aExpr = adaptReturn cfg parsed fst true "crate::UnknownType" aRust "__t0"
      bExpr = adaptReturn cfg parsed snd true "crate::UnknownType" bRust "__t1"
      rcExpr = "{ let (__t0, __t1) = " <> expr <> "; std::rc::Rc::new(" <> tuplePath <> "::Tuple(" <> aExpr <> ", " <> bExpr <> ")) }"
    in if targetIsBoxed then "purust_core::Value::ClassShared(" <> rcExpr <> ")" else rcExpr

  RSmartPtr { kind, inner } ->
    case inner of
      RNamed name _ | Set.member name parsed.pubTypes ->
        let rcVal = expr
        in if targetIsBoxed || targetAbiTy == "crate::UnknownType" then
             "purust_core::Value::Class(std::rc::Rc::new(" <> rcVal <> "))"
           else rcVal
      _ ->
        let _ = kind
        in if targetIsBoxed then "purust_core::Value::ClassShared(" <> expr <> ")" else expr

  RNamed name _ ->
    -- First check closed Record <-> local pub struct
    case Tuple (asClosedRecord psTy) (Map.lookup name parsed.structs) of
      Tuple (Just psFields) (Just st) ->
        case matchStructFields psFields st.fields of
          Just matched -> emitStructToRecord cfg parsed matched expr
          Nothing -> emitHandleReturn cfg parsed name targetIsBoxed targetAbiTy expr
      _ ->
        emitHandleReturn cfg parsed name targetIsBoxed targetAbiTy expr

  _ -> expr
  where
  intRet e =
    let i = "(" <> e <> ") as i64"
    in if targetIsBoxed then "purust_core::Value::Int(" <> i <> ")" else i

emitStructToRecord
  :: IdiomaticFfiConfig
  -> ParsedRustFile
  -> Array { psName :: String, psTy :: ExprType, rustField :: String, rustTy :: RustTy }
  -> String
  -> String
emitStructToRecord cfg parsed matched expr =
  let
    psFieldNames = map _.psName matched
    sortedKey = String.joinWith "," (Array.nub (Array.sortBy compare psFieldNames))
    isKnownShape = Set.member sortedKey cfg.knownRecordShapes
    shapeName = recordStructName cfg.fieldRenames psFieldNames
  in
    if isKnownShape && shapeName /= "Record_a" then
      let
        inits = map (\f ->
          let v = adaptReturn cfg parsed f.psTy true "crate::UnknownType" f.rustTy ("__rec." <> f.rustField)
          in recordFieldIdent cfg.fieldRenames f.psName <> ": std::option::Option::Some(" <> v <> ")"
        ) matched
      in "{ let __rec = " <> expr <> "; purust_core::Value::" <> shapeName <> "(perceus_ptr::PerceusPtr::new(purust_core::" <> shapeName <> " { " <> String.joinWith ", " inits <> " })) }"
    else
      let
        pairs = map (\f ->
          let v = adaptReturn cfg parsed f.psTy true "crate::UnknownType" f.rustTy ("__rec." <> f.rustField)
          in "(" <> show f.psName <> ", " <> v <> ")"
        ) matched
      in "{ let __rec = " <> expr <> "; purust_core::Value::record_raw([" <> String.joinWith ", " pairs <> "]) }"

emitHandleReturn :: IdiomaticFfiConfig -> ParsedRustFile -> String -> Boolean -> String -> String -> String
emitHandleReturn cfg _ name targetIsBoxed targetAbiTy expr =
  let
    isForeign = Array.elem name cfg.foreignDataNames || startsWith "std::rc::Rc<crate::" targetAbiTy
  in if isForeign || targetAbiTy == "crate::UnknownType" then
    let rcVal = "std::rc::Rc::new(" <> expr <> ")"
    in if targetIsBoxed || targetAbiTy == "crate::UnknownType" then
         "purust_core::Value::Class(std::rc::Rc::new(" <> rcVal <> "))"
       else rcVal
  else expr

startsWith :: String -> String -> Boolean
startsWith prefix str = String.indexOf (Pattern prefix) str == Just 0
