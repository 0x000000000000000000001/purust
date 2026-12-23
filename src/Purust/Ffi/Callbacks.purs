-- | Callback and async microtask closure adaptation from PureScript functions to Rust `Fn` traits.
module Purust.Ffi.Callbacks
  ( InlineArgFn
  , adaptCallback
  , renderRustParamType
  ) where

import Prelude

import Data.Array as Array
import Data.Maybe (Maybe(..), fromMaybe, maybe)
import Data.String as String
import Data.String.Pattern (Pattern(..))
import PureScript.Backend.Optimizer.CoreFn (ExprType(..))
import Purust.CodeGen (codegenExprTypeWithValueEnums, extractAllArgTypes, extractFinalRetType)
import Purust.Ffi.AdaptReturn (adaptReturn)
import Purust.Ffi.Handles (CallCtx(..), HandleModes)
import Purust.Ffi.Parser (ParsedRustFile, RustTy(..))
import Purust.Ffi.Types
  ( IdiomaticFfiConfig
  , asEffect
  , asUncurriedEffectFn
  , asUncurriedPureFn
  , isPsUnit
  , opaqueHandleSet
  , resolveAliasWith
  )

type InlineArgFn = CallCtx -> ExprType -> String -> RustTy -> String -> String -> String

adaptCallback
  :: IdiomaticFfiConfig
  -> ParsedRustFile
  -> HandleModes
  -> InlineArgFn
  -> ExprType
  -> String
  -> Array RustTy
  -> RustTy
  -> String
  -> String
  -> String
adaptCallback cfg parsed handleModes adaptInline psTy abiTy cbRustArgs cbRustRet varExpr tmp =
  let
    opaqueHandles = opaqueHandleSet cfg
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
    cbParamTargetAbi i =
      let psArgTy = fromMaybe Any (Array.index info.psArgs i)
      in if info.isUncurried || abiTy == "crate::UnknownType" then "crate::UnknownType"
         else codegenExprTypeWithValueEnums cfg.valueEnums cfg.modName false psArgTy
    renderCbParam i rTy =
      let targetAbi = cbParamTargetAbi i
      in case resolveAliasWith opaqueHandles parsed rTy of
        RGeneric false | String.indexOf (Pattern "std::rc::Rc<") targetAbi == Just 0 ->
          "__cb" <> show i <> ": " <> targetAbi
        RGeneric true | String.indexOf (Pattern "std::rc::Rc<") targetAbi == Just 0 ->
          "__cb" <> show i <> ": &" <> targetAbi
        RSmartPtr { kind, inner: RValue false } | (kind == "Rc" || kind == "Arc") && String.indexOf (Pattern "std::rc::Rc<") targetAbi == Just 0 ->
          "__cb" <> show i <> ": " <> targetAbi
        RRef (RSmartPtr { kind, inner: RValue false }) | (kind == "Rc" || kind == "Arc") && String.indexOf (Pattern "std::rc::Rc<") targetAbi == Just 0 ->
          "__cb" <> show i <> ": &" <> targetAbi
        _ -> "__cb" <> show i <> ": " <> renderRustParamType rTy
    cbParams = Array.mapWithIndex renderCbParam cbRustArgs
    isUnitZeroArg =
      Array.null cbRustArgs
        && info.arity == 1
        && not info.isEffectRet
        && maybe false isPsUnit (Array.head info.psArgs)
    convertedArgs =
      if isUnitZeroArg then
        [ if info.isUncurried || abiTy == "crate::UnknownType" then "purust_core::Value::Unit" else "()" ]
      else
        Array.mapWithIndex (\i rTy ->
          let
            psArgTy = fromMaybe Any (Array.index info.psArgs i)
            targetAbi = cbParamTargetAbi i
            boxed = info.isUncurried || targetAbi == "crate::UnknownType"
          in case resolveAliasWith opaqueHandles parsed rTy of
            RGeneric true | String.indexOf (Pattern "std::rc::Rc<") targetAbi == Just 0 ->
              "(__cb" <> show i <> ").clone()"
            RGeneric false | String.indexOf (Pattern "std::rc::Rc<") targetAbi == Just 0 ->
              "__cb" <> show i
            RRef (RSmartPtr { kind, inner: RValue false }) | (kind == "Rc" || kind == "Arc") && String.indexOf (Pattern "std::rc::Rc<") targetAbi == Just 0 ->
              "(__cb" <> show i <> ").clone()"
            RSmartPtr { kind, inner: RValue false } | (kind == "Rc" || kind == "Arc") && String.indexOf (Pattern "std::rc::Rc<") targetAbi == Just 0 ->
              "__cb" <> show i
            _ -> adaptReturn cfg parsed handleModes psArgTy boxed targetAbi rTy ("__cb" <> show i)
        ) cbRustArgs
    retAbi =
      if info.isUncurried || info.isEffectRet || abiTy == "crate::UnknownType" then "crate::UnknownType"
      else codegenExprTypeWithValueEnums cfg.valueEnums cfg.modName true info.psRet
    mkInvoke fnExpr argExprs =
      if info.arity == 0 && info.isEffectRet then
        "let __cb_raw = (" <> fnExpr <> ").clone().unwrap_func1()(purust_core::Value::Unit);"
      else
        let
          invokeExpr =
            if info.isUncurried || abiTy == "crate::UnknownType" then
              "(" <> fnExpr <> ").clone().unwrap_func" <> show info.arity <> "()(" <> String.joinWith ", " argExprs <> ")"
            else
              "(" <> fnExpr <> ")(" <> String.joinWith ", " argExprs <> ")"
        in if info.isEffectRet then
          "let __cb_eff = " <> invokeExpr <> "; let __cb_raw = __cb_eff.unwrap_func1()(purust_core::Value::Unit);"
        else
          "let __cb_raw = " <> invokeExpr <> ";"
  in case resolveAliasWith opaqueHandles parsed cbRustRet of
    -- Async callback: dispatch invocation serially onto the Aff microtask context
    -- so background Tokio tasks can safely run PureScript Effects and propagate errors.
    RFuture futOut ->
      let
        argBinds = Array.mapWithIndex (\i expr -> "let __cb_arg" <> show i <> " = " <> expr <> ";") convertedArgs
        argRefs = Array.mapWithIndex (\i _ -> "__cb_arg" <> show i) convertedArgs
        invokeInside = mkInvoke "__cb_fn" argRefs
        resolvedOut = resolveAliasWith opaqueHandles parsed futOut
        adaptOk ty = case resolveAliasWith opaqueHandles parsed ty of
          RUnit -> "let _ = __cb_raw;"
          other -> adaptInline CtxPure info.psRet retAbi other "__cb_raw" (tmp <> "_ret")
        body = case resolvedOut of
          RResult okTy errTy ->
            let
              errMap = case resolveAliasWith opaqueHandles parsed errTy of
                RString -> "|__e| __e.to_string()"
                _ -> "|__e| __e.to_string().into()"
            in
              "let __cb_res = purust_core::aff::run_on_microtask(move || { "
                <> invokeInside <> " " <> adaptOk okTy
                <> " }).await; __cb_res.map_err(" <> errMap <> ")"
          other ->
            "purust_core::aff::run_on_microtask(move || { "
              <> invokeInside <> " " <> adaptOk other
              <> " }).await.unwrap_or_else(|__e| purust_core::PurustExceptionError::raise_arc(__e))"
        preStr =
          "let __cb_fn = (" <> varExpr <> ").clone(); "
            <> String.joinWith " " argBinds
      in
        "move |" <> String.joinWith ", " cbParams <> "| { " <> preStr
          <> " Box::pin(async move { " <> body <> " }) as std::pin::Pin<Box<dyn std::future::Future<Output = _> + Send>> }"
    otherRet ->
      let
        afterInvoke = mkInvoke varExpr convertedArgs
        retAdapt = case otherRet of
          RUnit -> "let _ = __cb_raw;"
          _ -> adaptInline CtxPure info.psRet retAbi otherRet "__cb_raw" (tmp <> "_ret")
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
  RGeneric true -> "&purust_core::Value"
  RGeneric false -> "purust_core::Value"
  RJsonValue true -> "&serde_json::Value"
  RJsonValue false -> "serde_json::Value"
  RAny true -> "dyn std::any::Any + Send + Sync"
  RAny false -> "dyn std::any::Any"
  ROption inner -> "std::option::Option<" <> renderRustParamType inner <> ">"
  RResult okT errT -> "std::result::Result<" <> renderRustParamType okT <> ", " <> renderRustParamType errT <> ">"
  RVec inner -> "Vec<" <> renderRustParamType inner <> ">"
  RSlice inner -> "&[" <> renderRustParamType inner <> "]"
  RTuple a b -> "(" <> renderRustParamType a <> ", " <> renderRustParamType b <> ")"
  RFuture outT -> "std::pin::Pin<Box<dyn std::future::Future<Output = " <> renderRustParamType outT <> "> + Send>>"
  RSmartPtr { kind, inner } ->
    let prefix = case kind of
          "Arc" -> "std::sync::Arc"
          "Rc" -> "std::rc::Rc"
          _ -> kind
    in prefix <> "<" <> renderRustParamType inner <> ">"
  RRef inner -> "&" <> renderRustParamType inner
  RMutRef inner -> "&mut " <> renderRustParamType inner
  RNamed n args ->
    if Array.null args then "__purust_ffi::" <> n
    else "__purust_ffi::" <> n <> "<" <> String.joinWith ", " (map renderRustParamType args) <> ">"
  _ -> "_"
