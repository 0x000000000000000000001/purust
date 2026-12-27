-- | PureScript-to-Rust FFI bridge generator for idiomatic `.rs` modules.
module Purust.Ffi.Bridge
  ( module FfiTypes
  , AdaptedFfi
  , FfiDirectEff
  , adaptFfi
  , collectFfiDirectEffs
  , collectFfiDirectInfo
  ) where

import Prelude

import Data.Array as Array
import Data.Foldable (foldl)
import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe, isNothing, maybe)
import Data.Set (Set)
import Data.Set as Set
import Data.String as String
import Data.String.CodeUnits as SCU
import Data.String.Pattern (Pattern(..), Replacement(..))
import Data.Tuple (Tuple(..))
import PureScript.Backend.Optimizer.CoreFn (ExprType(..), Ident(..))
import Purust.CodeGen (codegenExprTypeWithValueEnums, extractAllArgTypes, extractFinalRetType, sanitizeIdent)
import Purust.Ffi.Adapt (adaptParamList, adaptReturn)
import Purust.Ffi.Handles
  ( CallCtx(..)
  , HandleMode(..)
  , HandleModes
  , analyzeHandleModes
  , emitHandleWrapper
  , fnUsesManagedHandle
  , isManagedMode
  )
import Purust.Ffi.Json (jsonHelpersSource, moduleUsesJson)
import Purust.Ffi.LegacyString (adaptLegacyFfi, isFastExnSafeMod, rewriteIdiomaticPursFuncStrings)
import Purust.Ffi.Parser (ParsedRustFile, RustConst, RustFn, RustTy(..), parseRustFile)
import Purust.Ffi.Types (IdiomaticFfiConfig) as FfiTypes
import Purust.Ffi.Types
  ( IdiomaticFfiConfig
  , asEffect
  , asEffectFnAff
  , asUncurriedEffectFn
  , asUncurriedPureFn
  , isPsBytes
  , isPsString
  , isPsUnit
  , opaqueHandleSet
  , resolveAliasWith
  , resolveFnTypes
  , fnTurbofish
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
  , pborrowFns :: Map String (Set Int)
  }

--------------------------------------------------------------------------------
-- Source Span Stripping (for #[purust_export("...")])
--------------------------------------------------------------------------------

stripSourceSpans :: String -> Array { start :: Int, end :: Int } -> String
stripSourceSpans src spans
  | Array.null spans = src
  | otherwise =
      let
        chars = SCU.toCharArray src
        totalLen = Array.length chars
        sorted = Array.sortBy (\a b -> compare a.start b.start) spans
        step { pos, parts } sp =
          if sp.start < pos then { pos, parts }
          else { pos: sp.end, parts: Array.snoc parts (SCU.fromCharArray (Array.slice pos sp.start chars)) }
        final = foldl step { pos: 0, parts: [] } sorted
      in String.joinWith "" (Array.snoc final.parts (SCU.fromCharArray (Array.slice final.pos totalLen chars)))

--------------------------------------------------------------------------------
-- Main Entry Point: adaptFfi
--------------------------------------------------------------------------------

adaptFfi :: IdiomaticFfiConfig -> Map Ident (Maybe ExprType) -> String -> AdaptedFfi
adaptFfi cfg foreignMap rustSource =
  let
    foreignList = Map.toUnfoldable foreignMap :: Array (Tuple Ident (Maybe ExprType))
    legacyNameList = map (\(Tuple (Ident rawName) _) -> cfg.modPrefix <> sanitizeIdent rawName) foreignList
    legacyNames = Set.fromFoldable legacyNameList
    hasLegacyQuick = Array.any (\legacy -> String.contains (Pattern ("fn " <> legacy)) rustSource) legacyNameList
  in if Array.null foreignList || hasLegacyQuick then
    { isIdiomatic: false, code: adaptLegacyFfi cfg foreignMap legacyNames rustSource, handledForeigns: Set.empty, directEffs: [], pborrowFns: Map.empty }
  else
    let
      parsed = parseRustFile rustSource
      hasLegacyFn = Array.any (\fn -> Set.member fn.rustName legacyNames) parsed.fns
    in if hasLegacyFn then
      { isIdiomatic: false, code: adaptLegacyFfi cfg foreignMap legacyNames rustSource, handledForeigns: Set.empty, directEffs: [], pborrowFns: Map.empty }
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
        { isIdiomatic: false, code: rustSource, handledForeigns: Set.empty, directEffs: [], pborrowFns: Map.empty }
      else
        let
          cleanedSource0 = stripSourceSpans rustSource parsed.stripSpans
          pursFuncFix = rewriteIdiomaticPursFuncStrings cleanedSource0 parsed.fns
          cleanedSource = pursFuncFix.source
          parsed' = parsed { fns = pursFuncFix.fns }
          pubFnMap' = Map.fromFoldable $
            Array.mapMaybe (\fn -> if fn.isPub then Just (Tuple fn.psName fn) else Nothing) parsed'.fns
          handleModes = analyzeHandleModes cfg parsed' foreignMap
          reexports = Array.mapMaybe (\rawDataName ->
            let native = String.replaceAll (Pattern "'") (Replacement "_prime") rawDataName
            in if Set.member native parsed'.pubTypes then
                 let tps = fromMaybe [] (Map.lookup native parsed'.pubTypeParams)
                 in Just (emitHandleWrapper native tps (fromMaybe HandleRaw (Map.lookup native handleModes)))
               else Nothing
          ) (Array.nub cfg.foreignDataNames)
          srcMentionsFastExn =
            String.contains (Pattern "fast_exn") rustSource
              || String.contains (Pattern "throwException") rustSource
              || String.contains (Pattern ".raise()") rustSource
          bridgeResults = Array.mapMaybe (emitForeignBridge cfg rustSource parsed' handleModes srcMentionsFastExn pubFnMap' pubConstMap) foreignList
          handled = Set.fromFoldable (map _.rawName bridgeResults)
          directEffs = Array.mapMaybe _.directEff bridgeResults
          pborrowFns = Map.fromFoldable (Array.mapMaybe _.pborrow bridgeResults)
          usesJson = Array.any _.usesJson bridgeResults
          bridgesCode = String.joinWith "\n\n" (map _.code bridgeResults)
          reexportCode = if Array.null reexports then "" else String.joinWith "\n" reexports <> "\n\n"
          jsonHelpersCode = if usesJson then jsonHelpersSource <> "\n" else ""
          wrappedCode =
            "#[allow(non_snake_case, dead_code, unused_imports, unused_variables)]\n" <>
            "mod __purust_ffi {\n" <>
            cleanedSource <>
            "\n} // __purust_ffi_end\n\n" <>
            reexportCode <>
            jsonHelpersCode <>
            bridgesCode <> "\n"
        in
          { isIdiomatic: true
          , code: wrappedCode
          , handledForeigns: handled
          , directEffs
          , pborrowFns
          }

collectFfiDirectInfo
  :: IdiomaticFfiConfig
  -> Map Ident (Maybe ExprType)
  -> String
  -> { directEffs :: Array FfiDirectEff, pborrowFns :: Map String (Set Int) }
collectFfiDirectInfo cfg foreigns rustSource =
  if rustSource == "" then { directEffs: [], pborrowFns: Map.empty }
  else
    let res = adaptFfi cfg foreigns rustSource
    in { directEffs: res.directEffs, pborrowFns: res.pborrowFns }

collectFfiDirectEffs
  :: IdiomaticFfiConfig
  -> Map Ident (Maybe ExprType)
  -> String
  -> Array FfiDirectEff
collectFfiDirectEffs cfg foreigns rustSource =
  (collectFfiDirectInfo cfg foreigns rustSource).directEffs

--------------------------------------------------------------------------------
-- Per-Foreign Bridge Emission
--------------------------------------------------------------------------------

type BridgeOutput = { rawName :: String, code :: String, directEff :: Maybe FfiDirectEff, pborrow :: Maybe (Tuple String (Set Int)), usesJson :: Boolean }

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
  -> String
  -> ParsedRustFile
  -> HandleModes
  -> Boolean
  -> Map String RustFn
  -> Map String RustConst
  -> Tuple Ident (Maybe ExprType)
  -> Maybe BridgeOutput
emitForeignBridge cfg rustSource parsed handleModes srcMentionsFastExn pubFnMap pubConstMap (Tuple (Ident rawName) mbTy) = do
  ty <- mbTy
  let
    opaqueHandles = opaqueHandleSet cfg
    cleanName = sanitizeIdent rawName
    bridgeName = cfg.modPrefix <> cleanName
    argTypes = extractAllArgTypes ty
    retType = extractFinalRetType ty
    abiArgTys = map (codegenExprTypeWithValueEnums cfg.valueEnums cfg.modName true) argTypes
    abiRetTy = codegenExprTypeWithValueEnums cfg.valueEnums cfg.modName true retType
    sigParams = Array.mapWithIndex (\i abiTy -> "a" <> show i <> ": " <> abiTy) abiArgTys
    sig = "#[inline]\npub fn " <> bridgeName <> "(" <> String.joinWith ", " sigParams <> ") -> " <> abiRetTy

  case lookupEither rawName cleanName pubConstMap of
    Just cItem | Array.null argTypes ->
      let
        body = adaptReturn cfg parsed handleModes retType (abiRetTy == "crate::UnknownType") abiRetTy cItem.ty ("__purust_ffi::" <> cItem.rustName)
        usesJson = moduleUsesJson opaqueHandles parsed [ cItem.ty ]
      in Just { rawName, code: sig <> " {\n    " <> body <> "\n}", directEff: Nothing, pborrow: Nothing, usesJson }
    _ -> case lookupEither rawName cleanName pubFnMap of
      Nothing -> Nothing
      Just fn ->
        let
          resolvedFn = resolveFnTypes opaqueHandles parsed fn
          usesJson = moduleUsesJson opaqueHandles parsed (Array.snoc (map _.ty resolvedFn.params) resolvedFn.retTy)
        in case asEffectFnAff retType, asEffect cfg retType of
          Nothing, Just effInner | Array.length argTypes == Array.length resolvedFn.params && abiRetTy == "crate::UnknownType" ->
            let
              effName = bridgeName <> "__eff"
              guardFastExn = not srcMentionsFastExn && not (isFastExnSafeMod cfg.modName)
              directBody = emitEffectDirectBody cfg parsed handleModes guardFastExn resolvedFn argTypes abiArgTys effInner
              effSig = "#[inline(always)]\npub fn " <> effName <> "(" <> String.joinWith ", " sigParams <> ") -> crate::UnknownType"
              callArgs = Array.mapWithIndex (\i _ -> "a" <> show i <> ".clone()") argTypes
              thunkBody =
                if Array.null argTypes then
                  "    purust_core::Value::Func1(purust_core::Func1::Static(|_u| { _u.drop_fast(); " <> effName <> "() }))"
                else
                  "    purust_core::Value::Func1(purust_core::Func1::Shared(std::rc::Rc::new(move |_u| { _u.drop_fast(); " <> effName <> "(" <> String.joinWith ", " callArgs <> ") })))"
              isResultRet = case resolveAliasWith opaqueHandles parsed resolvedFn.retTy of
                RResult _ _ -> true
                _ -> false
              hasFnParam = Array.any (\p -> case resolveAliasWith opaqueHandles parsed p.ty of
                RImplFn _ -> true
                RFuncN _ -> true
                _ -> false) resolvedFn.params
              hasManaged = fnUsesManagedHandle handleModes resolvedFn
              noFastExn = not srcMentionsFastExn && not isResultRet && not hasFnParam && not hasManaged && not (Array.any tyHasCallable argTypes)
              code = effSig <> " {\n" <> directBody <> "\n}\n\n" <> sig <> " {\n" <> thunkBody <> "\n}"
            in Just { rawName, code, directEff: Just { name: bridgeName, effName, argTypes, noFastExn }, pborrow: Nothing, usesJson }
          _, _ ->
            let
              guardFastExn = not srcMentionsFastExn && not (isFastExnSafeMod cfg.modName)
              isPureSync =
                isNothing (asEffectFnAff retType)
                  && isNothing (asEffect cfg retType)
                  && isNothing (asUncurriedEffectFn retType)
                  && isNothing (asUncurriedPureFn retType)
                  && not resolvedFn.isAsync
                  && not (Array.null argTypes)
                  && Array.length argTypes == Array.length resolvedFn.params
              candPborrowIdxs =
                if not isPureSync then Set.empty
                else Set.fromFoldable $ Array.catMaybes $ Array.mapWithIndex (\i rp ->
                  let psArg = fromMaybe Any (Array.index argTypes i)
                  in case Array.index abiArgTys i, resolveAliasWith opaqueHandles parsed rp.ty of
                    Just "purust_core::PursString", RStr -> Just i
                    Just "purust_core::PursString", RImplAsRef (RNamed "str" []) -> Just i
                    Just "purust_core::PursString", RSlice RU16 | isPsString psArg -> Just i
                    Just "purust_core::PursString", RResult RStr (RVec RU16) | isPsString psArg -> Just i
                    Just "purust_core::PursString", RRef (RNamed "PursString" []) -> Just i
                    Just "std::rc::Rc<Vec<u8>>", RSlice RU8 | isPsBytes psArg -> Just i
                    Just "std::rc::Rc<Vec<u8>>", RRef (RVec RU8) | isPsBytes psArg -> Just i
                    Just "std::rc::Rc<Vec<u8>>", RImplAsRef (RUnsizedSlice RU8) | isPsBytes psArg -> Just i
                    Just "std::rc::Rc<Vec<u8>>", RCow (RUnsizedSlice RU8) | isPsBytes psArg -> Just i
                    Just abiTy, RRef (RNamed name _)
                      | String.indexOf (Pattern "std::rc::Rc<") abiTy == Just 0
                      , Set.member name opaqueHandles
                      , not (maybe false isManagedMode (Map.lookup name handleModes)) -> Just i
                    Just abiTy, RRef (RSmartPtr { kind, inner: RValue false })
                      | (kind == "Rc" || kind == "Arc")
                      , String.indexOf (Pattern "std::rc::Rc<") abiTy == Just 0 -> Just i
                    Just abiTy, RGeneric true
                      | String.indexOf (Pattern "std::rc::Rc<") abiTy == Just 0 -> Just i
                    _, _ -> Nothing
                ) resolvedFn.params
              body = emitFnBridgeBody cfg rustSource parsed handleModes guardFastExn candPborrowIdxs rawName resolvedFn argTypes abiArgTys retType abiRetTy
              pborrowIdxs =
                if String.contains (Pattern "compile_error!(") body then Set.empty else candPborrowIdxs
            in if Set.isEmpty pborrowIdxs then
              Just { rawName, code: sig <> " {\n" <> body <> "\n}", directEff: Nothing, pborrow: Nothing, usesJson }
            else
              let
                pborrowParams = Array.mapWithIndex (\i abiTy ->
                  "a" <> show i <> ": " <> (if Set.member i pborrowIdxs then "&" <> abiTy else abiTy)
                ) abiArgTys
                pborrowSig = "#[inline]\npub fn " <> bridgeName <> "__pborrow(" <> String.joinWith ", " pborrowParams <> ") -> " <> abiRetTy
                pborrowCallArgs = Array.mapWithIndex (\i _ ->
                  (if Set.member i pborrowIdxs then "&a" else "a") <> show i
                ) abiArgTys
                pborrowCode = pborrowSig <> " {\n" <> body <> "\n}\n\n" <> sig <> " {\n    " <> bridgeName <> "__pborrow(" <> String.joinWith ", " pborrowCallArgs <> ")\n}"
              in Just { rawName, code: pborrowCode, directEff: Nothing, pborrow: Just (Tuple bridgeName pborrowIdxs), usesJson }

arityMismatchBody :: String -> String -> String -> Int -> Int -> String
arityMismatchBody modName rawName rustName expected actual =
  "    compile_error!(\"purust FFI arity mismatch for `" <> modName <> "." <> rawName <>
  "`: PureScript declares " <> show expected <> " argument(s), Rust `pub fn " <> rustName <>
  "` takes " <> show actual <> " parameter(s)\");\n    unreachable!()"

compileErrorBody :: Array String -> Maybe String
compileErrorBody pre =
  let errs = Array.filter (String.contains (Pattern "compile_error!(")) pre
  in if Array.null errs then Nothing
     else Just (String.joinWith "\n" (map (\e -> "    " <> e) errs) <> "\n    unreachable!()")

lookupEither :: forall v. String -> String -> Map String v -> Maybe v
lookupEither k1 k2 m = case Map.lookup k1 m of
  Just v -> Just v
  Nothing -> Map.lookup k2 m

emitFnBridgeBody
  :: IdiomaticFfiConfig
  -> String
  -> ParsedRustFile
  -> HandleModes
  -> Boolean
  -> Set Int
  -> String
  -> RustFn
  -> Array ExprType
  -> Array String
  -> ExprType
  -> String
  -> String
emitFnBridgeBody cfg rustSource parsed handleModes guardFastExn pborrowIdxs rawName fn argTypes abiArgTys retType abiRetTy =
  case asEffectFnAff retType of
    Just affInner ->
      emitEffectFnAffBody cfg parsed handleModes guardFastExn rawName fn argTypes abiArgTys affInner
    Nothing -> case asEffect cfg retType of
      Just effInner ->
        emitEffectBody cfg parsed handleModes guardFastExn rawName fn argTypes abiArgTys effInner
      Nothing -> case asUncurriedEffectFn retType of
        Just unc ->
          emitUncurriedBody cfg parsed handleModes guardFastExn rawName true fn argTypes abiArgTys unc.arity unc.args unc.ret
        Nothing -> case asUncurriedPureFn retType of
          Just unc ->
            emitUncurriedBody cfg parsed handleModes guardFastExn rawName false fn argTypes abiArgTys unc.arity unc.args unc.ret
          Nothing ->
            emitPureBody cfg rustSource parsed handleModes pborrowIdxs rawName fn argTypes abiArgTys retType abiRetTy

-- 1. EffectFnAff a

data CancelParam
  = CancelNone
  | CancelTokenVal Boolean
  | CancelOneshot
  | CancelAtomicBool Boolean

emitEffectFnAffBody
  :: IdiomaticFfiConfig
  -> ParsedRustFile
  -> HandleModes
  -> Boolean
  -> String
  -> RustFn
  -> Array ExprType
  -> Array String
  -> ExprType
  -> String
emitEffectFnAffBody cfg parsed handleModes guardFastExn rawName fn argTypes abiArgTys affInner =
  let
    opaqueHandles = opaqueHandleSet cfg
    retTyResolved = resolveAliasWith opaqueHandles parsed fn.retTy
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
    callCtx = if fn.isAsync then CtxAsyncAff else CtxSyncAff
    adapted = adaptParamList cfg parsed handleModes callCtx Set.empty argTypes abiArgTys userParams (\i -> "a" <> show i) "__arg"
    callArgs = cancelArg <> adapted.exprs
    rawCall = "__purust_ffi::" <> fn.rustName <> fnTurbofish parsed fn <> "(" <> String.joinWith ", " callArgs <> ")"
  in case compileErrorBody adapted.pre of
    Just errBody -> errBody
    Nothing ->
      let
        encodeAffResult okTy = case isPsUnit affInner, resolveAliasWith opaqueHandles parsed okTy of
          true, RFuture bgOut -> case resolveAliasWith opaqueHandles parsed bgOut of
            RResult _ _ -> "{ purust_core::aff::spawn_background(__res); purust_core::Value::Unit }"
            _ -> "{ purust_core::aff::spawn_background(async move { let _ = __res.await; std::result::Result::<(), purust_core::Error>::Ok(()) }); purust_core::Value::Unit }"
          _, _ -> adaptReturn cfg parsed handleModes affInner true "crate::UnknownType" okTy "__res"
      in if fn.isAsync then
        let
          Tuple okTy callWithAwait = case retTyResolved of
            RResult okT _ ->
              Tuple okT (rawCall <> ".await.map_err(purust_core::PurustExceptionError::new)")
            other ->
              Tuple other ("std::result::Result::<_, purust_core::Error>::Ok(" <> rawCall <> ".await)")
          encodeBody = encodeAffResult okTy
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
            hasManaged = fnUsesManagedHandle handleModes (fn { params = userParams })
            Tuple okTy isResFut = case resolveAliasWith opaqueHandles parsed futOut of
              RResult okT _ -> Tuple okT true
              other -> Tuple other false
            encodeBody = encodeAffResult okTy
          in if hasManaged then
            let
              iifePre = map (\l -> "                " <> l) (cancelPre <> adapted.pre)
              awaitArm =
                if isResFut then "__fut.await.map_err(purust_core::PurustExceptionError::new)"
                else "std::result::Result::<_, purust_core::Error>::Ok(__fut.await)"
            in
              "    purust_core::aff::from_future_with(\n" <>
              "        " <> abortOnCancel <> ",\n" <>
              "        move |__cancel| {\n" <>
              joinLines clones <>
              "            let __res_fut: std::result::Result<_, purust_core::PurustExceptionError> = (|| {\n" <>
              joinLines iifePre <>
              "                std::result::Result::Ok(" <> rawCall <> ")\n" <>
              "            })();\n" <>
              "            async move {\n" <>
              "                match __res_fut {\n" <>
              "                    std::result::Result::Ok(__fut) => { " <> keepGuardStmt <> awaitArm <> " }\n" <>
              "                    std::result::Result::Err(__e) => std::result::Result::Err(__e),\n" <>
              "                }\n" <>
              "            }\n" <>
              "        },\n" <>
              "        move |__res| " <> encodeBody <> ",\n" <>
              "    )"
          else
            let
              futExpr =
                if isResFut then
                  case cancelParam of
                    CancelOneshot -> "{ let __fut = " <> rawCall <> "; async move { " <> keepGuardStmt <> "__fut.await } }"
                    _ -> rawCall
                else
                  "{ let __fut = " <> rawCall <> "; async move { " <> keepGuardStmt <> "std::result::Result::<_, purust_core::Error>::Ok(__fut.await) } }"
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
          -- Synchronous EffectFnAff (runs encodeBody before dropping handle guards so &str / &[T] work!)
          let
            preLines = map (\l -> "            " <> l) adapted.pre
            syncBody = case otherRet of
              RResult okT _ ->
                let enc = encodeAffResult okT
                in
                  "            match " <> rawCall <> " {\n" <>
                  "                std::result::Result::Ok(__res) => { let __out = " <> enc <> "; std::result::Result::Ok(__out) }\n" <>
                  "                std::result::Result::Err(__e) => std::result::Result::Err(purust_core::PurustExceptionError::new(__e)),\n" <>
                  "            }\n"
              other ->
                let enc = encodeAffResult other
                in
                  "            let __res = " <> rawCall <> ";\n" <>
                  "            let __out = " <> enc <> ";\n" <>
                  "            std::result::Result::<_, purust_core::Error>::Ok(__out)\n"
          in
            "    purust_core::aff::from_sync(\n" <>
            "        move || {\n" <>
            (if guardFastExn then "            let _pure = purust_core::fast_exn::PureBoundaryGuard::enter();\n" else "") <>
            joinLines clones <>
            joinLines preLines <>
            syncBody <>
            "        },\n" <>
            "    )"

-- 2. Sync Effect a
emitSyncEffectCore
  :: IdiomaticFfiConfig
  -> ParsedRustFile
  -> HandleModes
  -> Boolean
  -> String
  -> RustFn
  -> Array String
  -> String
  -> ExprType
  -> String
emitSyncEffectCore cfg parsed handleModes guardFastExn indent fn adaptedPre rawCall effInner =
  let
    opaqueHandles = opaqueHandleSet cfg
    hasManaged = fnUsesManagedHandle handleModes fn
  in if hasManaged then
    let
      innerInd = indent <> "    "
      preLines = map (\l -> innerInd <> l) adaptedPre
      pureGuard = if guardFastExn then innerInd <> "let _pure = purust_core::fast_exn::PureBoundaryGuard::enter();\n" else ""
      callLines = case resolveAliasWith opaqueHandles parsed fn.retTy of
        RResult okTy _ ->
          innerInd <> "let __res = match " <> rawCall <> " {\n" <>
          innerInd <> "    std::result::Result::Ok(__v) => __v,\n" <>
          innerInd <> "    std::result::Result::Err(__e) => return std::result::Result::Err(purust_core::PurustExceptionError::new(__e)),\n" <>
          innerInd <> "};\n" <>
          innerInd <> "let __out = " <> adaptReturn cfg parsed handleModes effInner true "crate::UnknownType" okTy "__res" <> ";\n" <>
          innerInd <> "std::result::Result::Ok(__out)\n"
        otherTy ->
          innerInd <> "let __res = " <> rawCall <> ";\n" <>
          innerInd <> "let __out = " <> adaptReturn cfg parsed handleModes effInner true "crate::UnknownType" otherTy "__res" <> ";\n" <>
          innerInd <> "std::result::Result::Ok(__out)\n"
    in
      indent <> "let __call_res: std::result::Result<crate::UnknownType, purust_core::PurustExceptionError> = (|| {\n" <>
      pureGuard <>
      joinLines preLines <>
      callLines <>
      indent <> "})();\n" <>
      indent <> "match __call_res {\n" <>
      indent <> "    std::result::Result::Ok(__v) => __v,\n" <>
      indent <> "    std::result::Result::Err(__e) => __e.raise(),\n" <>
      indent <> "}"
  else
    let
      preLines = map (\l -> indent <> l) adaptedPre
      pureGuard = if guardFastExn then indent <> "let _pure = purust_core::fast_exn::PureBoundaryGuard::enter();\n" else ""
      callLines = case resolveAliasWith opaqueHandles parsed fn.retTy of
        RResult okTy _ ->
          indent <> "let __res = match " <> rawCall <> " {\n" <>
          indent <> "    std::result::Result::Ok(__v) => __v,\n" <>
          indent <> "    std::result::Result::Err(__e) => purust_core::PurustExceptionError::new(__e).raise(),\n" <>
          indent <> "};\n" <>
          indent <> adaptReturn cfg parsed handleModes effInner true "crate::UnknownType" okTy "__res"
        otherTy ->
          indent <> "let __res = " <> rawCall <> ";\n" <>
          indent <> adaptReturn cfg parsed handleModes effInner true "crate::UnknownType" otherTy "__res"
    in
      pureGuard <> joinLines preLines <> callLines

emitEffectDirectBody
  :: IdiomaticFfiConfig
  -> ParsedRustFile
  -> HandleModes
  -> Boolean
  -> RustFn
  -> Array ExprType
  -> Array String
  -> ExprType
  -> String
emitEffectDirectBody cfg parsed handleModes guardFastExn fn argTypes abiArgTys effInner =
  let
    adapted = adaptParamList cfg parsed handleModes CtxSyncEff Set.empty argTypes abiArgTys fn.params (\i -> "a" <> show i) "__arg"
    rawCall = "__purust_ffi::" <> fn.rustName <> fnTurbofish parsed fn <> "(" <> String.joinWith ", " adapted.exprs <> ")"
  in case compileErrorBody adapted.pre of
    Just errBody -> errBody
    Nothing -> emitSyncEffectCore cfg parsed handleModes guardFastExn "    " fn adapted.pre rawCall effInner

emitEffectBody
  :: IdiomaticFfiConfig
  -> ParsedRustFile
  -> HandleModes
  -> Boolean
  -> String
  -> RustFn
  -> Array ExprType
  -> Array String
  -> ExprType
  -> String
emitEffectBody cfg parsed handleModes guardFastExn rawName fn argTypes abiArgTys effInner =
  if Array.length argTypes /= Array.length fn.params then
    arityMismatchBody cfg.modName rawName fn.rustName (Array.length argTypes) (Array.length fn.params)
  else
  let
    clones = Array.mapWithIndex (\i _ -> "        let a" <> show i <> " = a" <> show i <> ".clone();") argTypes
    adapted = adaptParamList cfg parsed handleModes CtxSyncEff Set.empty argTypes abiArgTys fn.params (\i -> "a" <> show i) "__arg"
    rawCall = "__purust_ffi::" <> fn.rustName <> fnTurbofish parsed fn <> "(" <> String.joinWith ", " adapted.exprs <> ")"
  in case compileErrorBody adapted.pre of
    Just errBody -> errBody
    Nothing ->
      let coreBody = emitSyncEffectCore cfg parsed handleModes guardFastExn "        " fn adapted.pre rawCall effInner
      in
        if Array.null argTypes then
          "    purust_core::Value::Func1(purust_core::Func1::Static(|_| {\n" <>
          coreBody <> "\n" <>
          "    }))"
        else
          "    purust_core::Value::Func1(purust_core::Func1::Shared(std::rc::Rc::new(move |_| {\n" <>
          joinLines clones <>
          coreBody <> "\n" <>
          "    })))"

-- 3. Uncurried EffectFnN / FnN
emitUncurriedBody
  :: IdiomaticFfiConfig
  -> ParsedRustFile
  -> HandleModes
  -> Boolean
  -> String
  -> Boolean -- isEffect
  -> RustFn
  -> Array ExprType
  -> Array String
  -> Int
  -> Array ExprType
  -> ExprType
  -> String
emitUncurriedBody cfg parsed handleModes guardFastExn rawName isEffect fn outerArgTys outerAbiTys arity uncArgTys uncRet =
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
    callCtx = if isEffect then CtxSyncEff else CtxPure
    adapted = adaptParamList cfg parsed handleModes callCtx Set.empty allPsTys allAbiTys fn.params varName "__arg"
    rawCall = "__purust_ffi::" <> fn.rustName <> fnTurbofish parsed fn <> "(" <> String.joinWith ", " adapted.exprs <> ")"
  in case compileErrorBody adapted.pre of
    Just errBody -> errBody
    Nothing ->
      let
        coreBody =
          if isEffect then
            emitSyncEffectCore cfg parsed handleModes guardFastExn "        " fn adapted.pre rawCall uncRet
          else
            let
              preLines = map (\l -> "        " <> l) adapted.pre
              retExpr = adaptReturn cfg parsed handleModes uncRet true "crate::UnknownType" fn.retTy "__res"
            in
              joinLines preLines <>
              "        let __res = " <> rawCall <> ";\n" <>
              "        let __out = " <> retExpr <> ";\n" <>
              "        __out"
        funcN = "Func" <> show arity
        paramHeader = String.joinWith ", " uncParams
      in
        if Array.null outerArgTys then
          "    purust_core::Value::" <> funcN <> "(purust_core::" <> funcN <> "::Static(|" <> paramHeader <> "| {\n" <>
          coreBody <> "\n" <>
          "    }))"
        else
          "    purust_core::Value::" <> funcN <> "(purust_core::" <> funcN <> "::Shared(std::rc::Rc::new(move |" <> paramHeader <> "| {\n" <>
          joinLines clones <>
          coreBody <> "\n" <>
          "    })))"

isTrivialEmptyUnitFn :: String -> String -> Boolean
isTrivialEmptyUnitFn rustSource rustName =
  let compact = String.replaceAll (Pattern "\t") (Replacement " ") (String.replaceAll (Pattern "\r") (Replacement " ") (String.replaceAll (Pattern "\n") (Replacement " ") rustSource))
      norm = collapseSpaces compact
  in String.contains (Pattern ("pub fn " <> rustName <> "() {}")) norm
    || String.contains (Pattern ("pub fn " <> rustName <> "() { }")) norm
    || String.contains (Pattern ("pub fn " <> rustName <> "() -> () {}")) norm
    || String.contains (Pattern ("pub fn " <> rustName <> "() -> () { }")) norm
  where
  collapseSpaces s =
    let s' = String.replaceAll (Pattern "  ") (Replacement " ") s
    in if s' == s then s else collapseSpaces s'

-- 4. Pure functions & 0-arg memoized values
emitPureBody
  :: IdiomaticFfiConfig
  -> String
  -> ParsedRustFile
  -> HandleModes
  -> Set Int
  -> String
  -> RustFn
  -> Array ExprType
  -> Array String
  -> ExprType
  -> String
  -> String
emitPureBody cfg rustSource parsed handleModes pborrowIdxs rawName fn argTypes abiArgTys retType abiRetTy =
  if Array.length argTypes /= Array.length fn.params then
    arityMismatchBody cfg.modName rawName fn.rustName (Array.length argTypes) (Array.length fn.params)
  else
  let
    adapted = adaptParamList cfg parsed handleModes CtxPure pborrowIdxs argTypes abiArgTys fn.params (\i -> "a" <> show i) "__arg"
    rawCall = "__purust_ffi::" <> fn.rustName <> fnTurbofish parsed fn <> "(" <> String.joinWith ", " adapted.exprs <> ")"
    retExpr = adaptReturn cfg parsed handleModes retType (abiRetTy == "crate::UnknownType") abiRetTy fn.retTy "__res"
  in case compileErrorBody adapted.pre of
    Just errBody -> errBody
    Nothing ->
      if Array.null argTypes && Array.null fn.params then
        let isRUnit = case fn.retTy of
              RUnit -> true
              _ -> false
        in if abiRetTy == "()" && isRUnit && isTrivialEmptyUnitFn rustSource fn.rustName then
          "    " <> rawCall
        else
          "    thread_local! {\n" <>
          "        static __PURUST_VAL: std::cell::OnceCell<" <> abiRetTy <> "> = const { std::cell::OnceCell::new() };\n" <>
          "    }\n" <>
          "    __PURUST_VAL.with(|__cell| {\n" <>
          "        __cell.get_or_init(|| purust_core::module_values::with_immortal_heap(|| {\n" <>
          "            let __res = " <> rawCall <> ";\n" <>
          "            " <> retExpr <> "\n" <>
          "        })).clone()\n" <>
          "    })"
      else
        let preLines = map (\l -> "    " <> l) adapted.pre
        in
          joinLines preLines <>
          "    let __res = " <> rawCall <> ";\n" <>
          "    let __out = " <> retExpr <> ";\n" <>
          "    __out"

joinLines :: Array String -> String
joinLines ls = if Array.null ls then "" else String.joinWith "\n" ls <> "\n"
