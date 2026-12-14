-- | PureScript-to-Rust FFI bridge generator for idiomatic `.rs` modules.
module Purust.Ffi.Bridge
  ( module FfiTypes
  , AdaptedFfi
  , FfiDirectEff
  , adaptFfi
  , collectFfiDirectEffs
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
import PureScript.Backend.Optimizer.CoreFn (ExprType(..), Ident(..))
import Purust.CodeGen (codegenExprTypeWithValueEnums, extractAllArgTypes, extractFinalRetType, sanitizeIdent)
import Purust.Ffi.Adapt (adaptParamList, adaptReturn)
import Purust.Ffi.Parser (ParsedRustFile, RustConst, RustFn, RustParam, RustTy(..), parseRustFile)
import Purust.Ffi.Types (IdiomaticFfiConfig) as FfiTypes
import Purust.Ffi.Types
  ( IdiomaticFfiConfig
  , asEffect
  , asEffectFnAff
  , asUncurriedEffectFn
  , asUncurriedPureFn
  , resolveAlias
  , resolveRustTy
  )

type FfiDirectEff =
  { name :: String
  , effName :: String
  , argTypes :: Array ExprType
  , noFastExn :: Boolean
  }

type AdaptedFfi =
  { isIdiomatic :: Boolean
  , code :: String
  , handledForeigns :: Set String
  , directEffs :: Array FfiDirectEff
  }

-- Source Span Stripping (for #[purust_export("...")])
--------------------------------------------------------------------------------

stripSourceSpans :: String -> Array { start :: Int, end :: Int } -> String
stripSourceSpans src spans
  | Array.null spans = src
  | otherwise =
      let
        sorted = Array.sortBy (\a b -> compare a.start b.start) spans
        step { pos, out } sp =
          if sp.start < pos then { pos, out }
          else { pos: sp.end, out: out <> SCU.slice pos sp.start src }
        final = foldl step { pos: 0, out: "" } sorted
      in final.out <> SCU.slice final.pos (SCU.length src) src

--------------------------------------------------------------------------------
-- Main Entry Point: adaptFfi
--------------------------------------------------------------------------------

adaptFfi :: IdiomaticFfiConfig -> Map Ident (Maybe ExprType) -> String -> AdaptedFfi
adaptFfi cfg foreignMap rustSource =
  let
    foreignList = Map.toUnfoldable foreignMap :: Array (Tuple Ident (Maybe ExprType))
    legacyNameList = map (\(Tuple (Ident rawName) _) -> cfg.modPrefix <> sanitizeIdent rawName) foreignList
    hasLegacyQuick = Array.any (\legacy -> String.contains (Pattern ("fn " <> legacy)) rustSource) legacyNameList
  in if Array.null foreignList || hasLegacyQuick then
    { isIdiomatic: false, code: rustSource, handledForeigns: Set.empty, directEffs: [] }
  else
    let
      parsed = parseRustFile rustSource
      legacyNames = Set.fromFoldable legacyNameList
      hasLegacyFn = Array.any (\fn -> Set.member fn.rustName legacyNames) parsed.fns
    in if hasLegacyFn then
      { isIdiomatic: false, code: rustSource, handledForeigns: Set.empty, directEffs: [] }
    else
      let
        pubFnMap = Map.fromFoldable $
          Array.mapMaybe (\fn -> if fn.isPub then Just (Tuple fn.psName fn) else Nothing) parsed.fns
        pubConstMap = Map.fromFoldable $
          Array.mapMaybe (\c -> if c.isPub then Just (Tuple c.psName c) else Nothing) parsed.consts
        matchedAny = Array.any (\(Tuple (Ident rawName) _) ->
          Map.member rawName pubFnMap
            || Map.member (sanitizeIdent rawName) pubFnMap
            || Map.member rawName pubConstMap
            || Map.member (sanitizeIdent rawName) pubConstMap
        ) foreignList
      in if not matchedAny then
        { isIdiomatic: false, code: rustSource, handledForeigns: Set.empty, directEffs: [] }
      else
        let
          cleanedSource = stripSourceSpans rustSource parsed.stripSpans
          reexports = Array.mapMaybe (\rawDataName ->
            let native = String.replaceAll (Pattern "'") (Replacement "_prime") rawDataName
            in if Set.member native parsed.pubTypes then
                 Just ("pub use __purust_ffi::" <> native <> ";")
               else Nothing
          ) (Array.nub cfg.foreignDataNames)
          srcMentionsFastExn =
            String.contains (Pattern "fast_exn") rustSource
              || String.contains (Pattern "throwException") rustSource
              || String.contains (Pattern ".raise()") rustSource
          bridgeResults = Array.mapMaybe (emitForeignBridge cfg parsed srcMentionsFastExn pubFnMap pubConstMap) foreignList
          handled = Set.fromFoldable (map _.rawName bridgeResults)
          directEffs = Array.mapMaybe _.directEff bridgeResults
          bridgesCode = String.joinWith "\n\n" (map _.code bridgeResults)
          reexportCode = if Array.null reexports then "" else String.joinWith "\n" reexports <> "\n\n"
          wrappedCode =
            "#[allow(non_snake_case, dead_code, unused_imports, unused_variables)]\n" <>
            "mod __purust_ffi {\n" <>
            cleanedSource <>
            "\n} // __purust_ffi_end\n\n" <>
            reexportCode <>
            bridgesCode <> "\n"
        in
          { isIdiomatic: true
          , code: wrappedCode
          , handledForeigns: handled
          , directEffs
          }

collectFfiDirectEffs
  :: IdiomaticFfiConfig
  -> Map Ident (Maybe ExprType)
  -> String
  -> Array FfiDirectEff
collectFfiDirectEffs cfg foreigns rustSource =
  if rustSource == "" then []
  else (adaptFfi cfg foreigns rustSource).directEffs

--------------------------------------------------------------------------------
-- Per-Foreign Bridge Emission
--------------------------------------------------------------------------------

type BridgeOutput = { rawName :: String, code :: String, directEff :: Maybe FfiDirectEff }

tyHasCallable :: ExprType -> Boolean
tyHasCallable = case _ of
  ForAll _ t -> tyHasCallable t
  Func _ _ -> true
  ADT _ fqn args ->
    fqn == [ "Effect", "Effect" ]
      || fqn == [ "Effect", "Uncurried", "EffectFn1" ]
      || Array.any tyHasCallable args
  Array t -> tyHasCallable t
  _ -> false

emitForeignBridge
  :: IdiomaticFfiConfig
  -> ParsedRustFile
  -> Boolean
  -> Map String RustFn
  -> Map String RustConst
  -> Tuple Ident (Maybe ExprType)
  -> Maybe BridgeOutput
emitForeignBridge cfg parsed srcMentionsFastExn pubFnMap pubConstMap (Tuple (Ident rawName) mbTy) = do
  ty <- mbTy
  let
    cleanName = sanitizeIdent rawName
    bridgeName = cfg.modPrefix <> cleanName
    argTypes = extractAllArgTypes ty
    retType = extractFinalRetType ty
    abiArgTys = map (codegenExprTypeWithValueEnums cfg.valueEnums cfg.modName true) argTypes
    abiRetTy = codegenExprTypeWithValueEnums cfg.valueEnums cfg.modName true retType
    sigParams = Array.mapWithIndex (\i abiTy -> "a" <> show i <> ": " <> abiTy) abiArgTys
    sig = "pub fn " <> bridgeName <> "(" <> String.joinWith ", " sigParams <> ") -> " <> abiRetTy

  case lookupEither rawName cleanName pubConstMap of
    Just cItem | Array.null argTypes ->
      let
        body = adaptReturn cfg parsed retType (abiRetTy == "crate::UnknownType") abiRetTy cItem.ty ("__purust_ffi::" <> cItem.rustName)
      in Just { rawName, code: sig <> " {\n    " <> body <> "\n}", directEff: Nothing }
    _ -> case lookupEither rawName cleanName pubFnMap of
      Nothing -> Nothing
      Just fn ->
        let
          resolvedFn = resolveFnTypes parsed fn
        in case asEffectFnAff retType, asEffect cfg retType of
          Nothing, Just effInner | Array.length argTypes == Array.length resolvedFn.params && abiRetTy == "crate::UnknownType" ->
            let
              effName = bridgeName <> "__eff"
              directBody = emitEffectDirectBody cfg parsed resolvedFn argTypes abiArgTys effInner
              effSig = "#[inline(always)]\npub fn " <> effName <> "(" <> String.joinWith ", " sigParams <> ") -> crate::UnknownType"
              callArgs = Array.mapWithIndex (\i _ -> "a" <> show i <> ".clone()") argTypes
              thunkBody =
                if Array.null argTypes then
                  "    purust_core::Value::Func1(purust_core::Func1::Static(|_u| { _u.drop_fast(); " <> effName <> "() }))"
                else
                  "    purust_core::Value::Func1(purust_core::Func1::Shared(std::rc::Rc::new(move |_u| { _u.drop_fast(); " <> effName <> "(" <> String.joinWith ", " callArgs <> ") })))"
              isResultRet = case resolveAlias parsed resolvedFn.retTy of
                RResult _ _ -> true
                _ -> false
              hasFnParam = Array.any (\p -> case resolveAlias parsed p.ty of
                RImplFn _ -> true
                RFuncN _ -> true
                _ -> false) resolvedFn.params
              noFastExn = not srcMentionsFastExn && not isResultRet && not hasFnParam && not (Array.any tyHasCallable argTypes)
              code = effSig <> " {\n" <> directBody <> "\n}\n\n" <> sig <> " {\n" <> thunkBody <> "\n}"
            in Just { rawName, code, directEff: Just { name: bridgeName, effName, argTypes, noFastExn } }
          _, _ ->
            let
              body = emitFnBridgeBody cfg parsed rawName resolvedFn argTypes abiArgTys retType abiRetTy
            in Just { rawName, code: sig <> " {\n" <> body <> "\n}", directEff: Nothing }

resolveFnTypes :: ParsedRustFile -> RustFn -> RustFn
resolveFnTypes parsed fn =
  let
    tpSet = Set.fromFoldable fn.typeParams
    res = resolveRustTy tpSet parsed
  in fn
    { params = map (\p -> p { ty = res p.ty }) fn.params
    , retTy = res fn.retTy
    }

rustTyMentionsName :: String -> RustTy -> Boolean
rustTyMentionsName target = go
  where
  go = case _ of
    RNamed name args -> name == target || Array.any go args
    ROption a -> go a
    RResult a b -> go a || go b
    RVec a -> go a
    RSlice a -> go a
    RTuple a b -> go a || go b
    RFuture a -> go a
    RRef a -> go a
    RSmartPtr s -> go s.inner
    RImplFn f -> Array.any go f.args || go f.ret
    RFuncN f -> Array.any go f.args || go f.ret
    _ -> false

fnTurbofish :: RustFn -> Array RustParam -> String
fnTurbofish fn origParams
  | Array.null fn.typeParams || fn.hasLifetimeParams = ""
  | otherwise =
      let
        allInParams = Array.all (\tp -> Array.any (\p -> rustTyMentionsName tp p.ty) origParams) fn.typeParams
      in if allInParams then ""
         else "::<" <> String.joinWith ", " (map (\_ -> "purust_core::Value") fn.typeParams) <> ">"

arityMismatchBody :: String -> String -> String -> Int -> Int -> String
arityMismatchBody modName rawName rustName expected actual =
  "    compile_error!(\"purust FFI arity mismatch for `" <> modName <> "." <> rawName <>
  "`: PureScript declares " <> show expected <> " argument(s), Rust `pub fn " <> rustName <>
  "` takes " <> show actual <> " parameter(s)\");\n    unreachable!()"

lookupEither :: forall v. String -> String -> Map String v -> Maybe v
lookupEither k1 k2 m = case Map.lookup k1 m of
  Just v -> Just v
  Nothing -> Map.lookup k2 m

emitFnBridgeBody
  :: IdiomaticFfiConfig
  -> ParsedRustFile
  -> String
  -> RustFn
  -> Array ExprType
  -> Array String
  -> ExprType
  -> String
  -> String
emitFnBridgeBody cfg parsed rawName fn argTypes abiArgTys retType abiRetTy =
  case asEffectFnAff retType of
    Just affInner ->
      emitEffectFnAffBody cfg parsed rawName fn argTypes abiArgTys affInner
    Nothing -> case asEffect cfg retType of
      Just effInner ->
        emitEffectBody cfg parsed rawName fn argTypes abiArgTys effInner
      Nothing -> case asUncurriedEffectFn retType of
        Just unc ->
          emitUncurriedBody cfg parsed rawName true fn argTypes abiArgTys unc.arity unc.args unc.ret
        Nothing -> case asUncurriedPureFn retType of
          Just unc ->
            emitUncurriedBody cfg parsed rawName false fn argTypes abiArgTys unc.arity unc.args unc.ret
          Nothing ->
            emitPureBody cfg parsed rawName fn argTypes abiArgTys retType abiRetTy

-- 1. EffectFnAff a

data CancelParam
  = CancelNone
  | CancelTokenVal Boolean
  | CancelOneshot
  | CancelAtomicBool Boolean

emitEffectFnAffBody
  :: IdiomaticFfiConfig
  -> ParsedRustFile
  -> String
  -> RustFn
  -> Array ExprType
  -> Array String
  -> ExprType
  -> String
emitEffectFnAffBody cfg parsed rawName fn argTypes abiArgTys affInner =
  let
    retTyResolved = resolveAlias parsed fn.retTy
    hasExtraParam = Array.length fn.params == Array.length argTypes + 1
    Tuple cancelParam userParams = case Array.head fn.params of
      Just { ty: RCancelToken isRef } ->
        Tuple (CancelTokenVal isRef) (Array.drop 1 fn.params)
      Just { ty: RNamed "Receiver" [RUnit] } | hasExtraParam ->
        Tuple CancelOneshot (Array.drop 1 fn.params)
      Just { ty: RSmartPtr { kind: "Arc", inner: RNamed "AtomicBool" [] } } | hasExtraParam ->
        Tuple (CancelAtomicBool false) (Array.drop 1 fn.params)
      Just { ty: RRef (RNamed "AtomicBool" []) } | hasExtraParam ->
        Tuple (CancelAtomicBool true) (Array.drop 1 fn.params)
      _ ->
        Tuple CancelNone fn.params
  in if Array.length argTypes /= Array.length userParams then
    arityMismatchBody cfg.modName rawName fn.rustName (Array.length argTypes) (Array.length userParams)
  else
  let
    abortOnCancel = case cancelParam of
      CancelNone -> "true"
      _ -> "false"
    cancelPre = case cancelParam of
      CancelOneshot ->
        [ "let (__cancel_tx, __cancel_rx) = tokio::sync::oneshot::channel::<()>();"
        , "let __cancel_guard = __cancel.on_cancel(move || { let _ = __cancel_tx.send(()); });"
        ]
      CancelAtomicBool true ->
        [ "let __cancel_flag = __cancel.flag();" ]
      _ -> []
    cancelArg = case cancelParam of
      CancelNone -> []
      CancelTokenVal true -> ["&__cancel"]
      CancelTokenVal false -> ["__cancel"]
      CancelOneshot -> ["__cancel_rx"]
      CancelAtomicBool true -> ["&*__cancel_flag"]
      CancelAtomicBool false -> ["__cancel.flag()"]
    clones = Array.mapWithIndex (\i _ -> "        let a" <> show i <> " = a" <> show i <> ".clone();") argTypes
    adapted = adaptParamList cfg parsed argTypes abiArgTys userParams (\i -> "a" <> show i) "__arg"
    callArgs = cancelArg <> adapted.exprs
    rawCall = "__purust_ffi::" <> fn.rustName <> "(" <> String.joinWith ", " callArgs <> ")"
  in
    if fn.isAsync then
      let
        Tuple okTy callWithAwait = case retTyResolved of
          RResult okT _ -> Tuple okT (rawCall <> ".await")
          other -> Tuple other ("std::result::Result::<_, purust_core::Error>::Ok(" <> rawCall <> ".await)")
        encodeBody = adaptReturn cfg parsed affInner true "crate::UnknownType" okTy "__res"
        preLines = map (\l -> "                " <> l) (cancelPre <> adapted.pre)
        guardKeep = case cancelParam of
          CancelOneshot -> "                let _ = &__cancel_guard;\n"
          _ -> ""
      in
        "    purust_core::aff::from_future_with(\n" <>
        "        " <> abortOnCancel <> ",\n" <>
        "        move |__cancel| {\n" <>
        joinLines clones <>
        "            async move {\n" <>
        joinLines preLines <>
        guardKeep <>
        "                " <> callWithAwait <> "\n" <>
        "            }\n" <>
        "        },\n" <>
        "        move |__res| " <> encodeBody <> ",\n" <>
        "    )"
    else case retTyResolved of
      RFuture futOut ->
        let
          preLines = map (\l -> "            " <> l) (cancelPre <> adapted.pre)
          keepGuardStmt = case cancelParam of
            CancelOneshot -> "let __keep_cancel = __cancel_guard; "
            _ -> ""
          Tuple okTy futExpr = case resolveAlias parsed futOut of
            RResult okT _ ->
              case cancelParam of
                CancelOneshot -> Tuple okT ("{ let __fut = " <> rawCall <> "; async move { " <> keepGuardStmt <> "__fut.await } }")
                _ -> Tuple okT rawCall
            other -> Tuple other ("{ let __fut = " <> rawCall <> "; async move { " <> keepGuardStmt <> "std::result::Result::<_, purust_core::Error>::Ok(__fut.await) } }")
          encodeBody = adaptReturn cfg parsed affInner true "crate::UnknownType" okTy "__res"
        in
          "    purust_core::aff::from_future_with(\n" <>
          "        " <> abortOnCancel <> ",\n" <>
          "        move |__cancel| {\n" <>
          joinLines clones <>
          joinLines preLines <>
          "            " <> futExpr <> "\n" <>
          "        },\n" <>
          "        move |__res| " <> encodeBody <> ",\n" <>
          "    )"
      otherRet ->
        -- Synchronous EffectFnAff (e.g. fast hashing without Tokio spawn)
        let
          preLines = map (\l -> "            " <> l) adapted.pre
          Tuple okTy syncCall = case otherRet of
            RResult okT _ -> Tuple okT rawCall
            other -> Tuple other ("std::result::Result::<_, purust_core::Error>::Ok(" <> rawCall <> ")")
          encodeBody = adaptReturn cfg parsed affInner true "crate::UnknownType" okTy "__res"
        in
          "    purust_core::aff::from_sync_with(\n" <>
          "        move || {\n" <>
          joinLines clones <>
          joinLines preLines <>
          "            " <> syncCall <> "\n" <>
          "        },\n" <>
          "        move |__res| " <> encodeBody <> ",\n" <>
          "    )"

-- 2. Sync Effect a
emitEffectDirectBody
  :: IdiomaticFfiConfig
  -> ParsedRustFile
  -> RustFn
  -> Array ExprType
  -> Array String
  -> ExprType
  -> String
emitEffectDirectBody cfg parsed fn argTypes abiArgTys effInner =
  let
    adapted = adaptParamList cfg parsed argTypes abiArgTys fn.params (\i -> "a" <> show i) "__arg"
    preLines = map (\l -> "    " <> l) adapted.pre
    rawCall = "__purust_ffi::" <> fn.rustName <> "(" <> String.joinWith ", " adapted.exprs <> ")"
    callLines = case resolveAlias parsed fn.retTy of
      RResult okTy _ ->
        "    let __res = match " <> rawCall <> " {\n" <>
        "        std::result::Result::Ok(__v) => __v,\n" <>
        "        std::result::Result::Err(__e) => purust_core::PurustExceptionError::new(__e).raise(),\n" <>
        "    };\n" <>
        "    " <> adaptReturn cfg parsed effInner true "crate::UnknownType" okTy "__res"
      otherTy ->
        "    let __res = " <> rawCall <> ";\n" <>
        "    " <> adaptReturn cfg parsed effInner true "crate::UnknownType" otherTy "__res"
  in
    joinLines preLines <> callLines

emitEffectBody
  :: IdiomaticFfiConfig
  -> ParsedRustFile
  -> String
  -> RustFn
  -> Array ExprType
  -> Array String
  -> ExprType
  -> String
emitEffectBody cfg parsed rawName fn argTypes abiArgTys effInner =
  if Array.length argTypes /= Array.length fn.params then
    arityMismatchBody cfg.modName rawName fn.rustName (Array.length argTypes) (Array.length fn.params)
  else
  let
    clones = Array.mapWithIndex (\i _ -> "        let a" <> show i <> " = a" <> show i <> ".clone();") argTypes
    adapted = adaptParamList cfg parsed argTypes abiArgTys fn.params (\i -> "a" <> show i) "__arg"
    preLines = map (\l -> "        " <> l) adapted.pre
    rawCall = "__purust_ffi::" <> fn.rustName <> "(" <> String.joinWith ", " adapted.exprs <> ")"
    callLines = case resolveAlias parsed fn.retTy of
      RResult okTy _ ->
        "        let __res = match " <> rawCall <> " {\n" <>
        "            std::result::Result::Ok(__v) => __v,\n" <>
        "            std::result::Result::Err(__e) => purust_core::PurustExceptionError::new(__e).raise(),\n" <>
        "        };\n" <>
        "        " <> adaptReturn cfg parsed effInner true "crate::UnknownType" okTy "__res"
      otherTy ->
        "        let __res = " <> rawCall <> ";\n" <>
        "        " <> adaptReturn cfg parsed effInner true "crate::UnknownType" otherTy "__res"
  in
    if Array.null argTypes then
      "    purust_core::Value::Func1(purust_core::Func1::Static(|_| {\n" <>
      joinLines preLines <>
      callLines <> "\n" <>
      "    }))"
    else
      "    purust_core::Value::Func1(purust_core::Func1::Shared(std::rc::Rc::new(move |_| {\n" <>
      joinLines clones <>
      joinLines preLines <>
      callLines <> "\n" <>
      "    })))"

-- 3. Uncurried EffectFnN / FnN
emitUncurriedBody
  :: IdiomaticFfiConfig
  -> ParsedRustFile
  -> String
  -> Boolean -- isEffect
  -> RustFn
  -> Array ExprType
  -> Array String
  -> Int
  -> Array ExprType
  -> ExprType
  -> String
emitUncurriedBody cfg parsed rawName isEffect fn outerArgTys outerAbiTys arity uncArgTys uncRet =
  let
    allPsTys = outerArgTys <> uncArgTys
  in if Array.length allPsTys /= Array.length fn.params then
    arityMismatchBody cfg.modName rawName fn.rustName (Array.length allPsTys) (Array.length fn.params)
  else
  let
    allAbiTys = outerAbiTys <> Array.replicate arity "crate::UnknownType"
    outerCount = Array.length outerArgTys
    varName i = if i < outerCount then "a" <> show i else "__u" <> show (i - outerCount)
    clones = Array.mapWithIndex (\i _ -> "        let a" <> show i <> " = a" <> show i <> ".clone();") outerArgTys
    uncParams = Array.mapWithIndex (\i _ -> "__u" <> show i <> ": crate::UnknownType") uncArgTys
    adapted = adaptParamList cfg parsed allPsTys allAbiTys fn.params varName "__arg"
    preLines = map (\l -> "        " <> l) adapted.pre
    rawCall = "__purust_ffi::" <> fn.rustName <> "(" <> String.joinWith ", " adapted.exprs <> ")"
    callLines = case resolveAlias parsed fn.retTy of
      RResult okTy _ | isEffect ->
        "        let __res = match " <> rawCall <> " {\n" <>
        "            std::result::Result::Ok(__v) => __v,\n" <>
        "            std::result::Result::Err(__e) => purust_core::PurustExceptionError::new(__e).raise(),\n" <>
        "        };\n" <>
        "        " <> adaptReturn cfg parsed uncRet true "crate::UnknownType" okTy "__res"
      otherTy ->
        "        let __res = " <> rawCall <> ";\n" <>
        "        " <> adaptReturn cfg parsed uncRet true "crate::UnknownType" otherTy "__res"
    funcN = "Func" <> show arity
    paramHeader = String.joinWith ", " uncParams
  in
    if Array.null outerArgTys then
      "    purust_core::Value::" <> funcN <> "(purust_core::" <> funcN <> "::Static(|" <> paramHeader <> "| {\n" <>
      joinLines preLines <>
      callLines <> "\n" <>
      "    }))"
    else
      "    purust_core::Value::" <> funcN <> "(purust_core::" <> funcN <> "::Shared(std::rc::Rc::new(move |" <> paramHeader <> "| {\n" <>
      joinLines clones <>
      joinLines preLines <>
      callLines <> "\n" <>
      "    })))"

-- 4. Pure functions & 0-arg memoized values
emitPureBody
  :: IdiomaticFfiConfig
  -> ParsedRustFile
  -> String
  -> RustFn
  -> Array ExprType
  -> Array String
  -> ExprType
  -> String
  -> String
emitPureBody cfg parsed rawName fn argTypes abiArgTys retType abiRetTy =
  if Array.length argTypes /= Array.length fn.params then
    arityMismatchBody cfg.modName rawName fn.rustName (Array.length argTypes) (Array.length fn.params)
  else
  let
    adapted = adaptParamList cfg parsed argTypes abiArgTys fn.params (\i -> "a" <> show i) "__arg"
    preLines = map (\l -> "    " <> l) adapted.pre
    origParams = fromMaybe fn.params (map _.params (Array.find (\f -> f.rustName == fn.rustName) parsed.fns))
    turbo = fnTurbofish fn origParams
    rawCall = "__purust_ffi::" <> fn.rustName <> turbo <> "(" <> String.joinWith ", " adapted.exprs <> ")"
    retExpr = adaptReturn cfg parsed retType (abiRetTy == "crate::UnknownType") abiRetTy fn.retTy "__res"
  in
    if Array.null argTypes && Array.null fn.params then
      -- 0-arg pure value: memoize once per thread (matching ModuleValues / Router.empty / Config)
      "    thread_local! {\n" <>
      "        static __PURUST_VAL: std::cell::OnceCell<" <> abiRetTy <> "> = const { std::cell::OnceCell::new() };\n" <>
      "    }\n" <>
      "    __PURUST_VAL.with(|__cell| {\n" <>
      "        __cell.get_or_init(|| {\n" <>
      "            let __res = " <> rawCall <> ";\n" <>
      "            " <> retExpr <> "\n" <>
      "        }).clone()\n" <>
      "    })"
    else
      joinLines preLines <>
      "    let __res = " <> rawCall <> ";\n" <>
      "    " <> retExpr

joinLines :: Array String -> String
joinLines ls = if Array.null ls then "" else String.joinWith "\n" ls <> "\n"

--------------------------------------------------------------------------------
