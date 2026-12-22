-- | Handle mutability, synchronization, and consumption analysis for idiomatic Rust FFI.
module Purust.Ffi.Handles
  ( LockKind(..)
  , HandleMode(..)
  , CallCtx(..)
  , OptionHandleKind(..)
  , HandleModes
  , ManagedParamRef
  , analyzeHandleModes
  , isManagedMode
  , fnUsesManagedHandle
  , rustTyUsesManagedHandle
  , emitHandleWrapper
  , wrapHandleExpr
  , adaptManagedRef
  , adaptManagedValue
  , adaptManagedOption
  , emitAsyncAliasChecks
  , compileErrorAdapt
  ) where

import Prelude

import Data.Array as Array
import Data.Foldable (foldl)
import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (Maybe(..), isJust)
import Data.Set as Set
import Data.String as String
import Data.Tuple (Tuple(..))
import PureScript.Backend.Optimizer.CoreFn (ExprType, Ident(..))
import Purust.CodeGen (extractFinalRetType, sanitizeIdent)
import Purust.Ffi.Parser (ParsedRustFile, RustFn, RustTy(..))
import Purust.Ffi.Types
  ( IdiomaticFfiConfig
  , asEffect
  , asEffectFnAff
  , asUncurriedEffectFn
  , opaqueHandleSet
  , resolveRustTyWith
  )

data LockKind
  = LockCell
  | LockStdMutex
  | LockTokioMutex

derive instance eqLockKind :: Eq LockKind

data HandleMode
  = HandleRaw
  | HandleMut LockKind
  | HandleOwned LockKind

derive instance eqHandleMode :: Eq HandleMode

data CallCtx
  = CtxPure
  | CtxSyncEff
  | CtxSyncAff
  | CtxAsyncAff

derive instance eqCallCtx :: Eq CallCtx

data OptionHandleKind
  = OptHandleRef
  | OptHandleMutRef
  | OptHandleOwned

type HandleModes = Map String HandleMode

type ManagedParamRef =
  { var :: String
  , handleName :: String
  , isOptional :: Boolean
  }

isManagedMode :: HandleMode -> Boolean
isManagedMode HandleRaw = false
isManagedMode _ = true

lookupEither :: forall v. String -> String -> Map String v -> Maybe v
lookupEither k1 k2 m = case Map.lookup k1 m of
  Just v -> Just v
  Nothing -> Map.lookup k2 m

analyzeHandleModes
  :: IdiomaticFfiConfig
  -> ParsedRustFile
  -> Map Ident (Maybe ExprType)
  -> HandleModes
analyzeHandleModes cfg parsed foreignMap =
  let
    opaqueHandles = opaqueHandleSet cfg
    pubFnMap = Map.fromFoldable $
      Array.mapMaybe (\fn -> if fn.isPub then Just (Tuple fn.psName fn) else Nothing) parsed.fns
    matchedFns = Array.mapMaybe (\(Tuple (Ident rawName) mbTy) -> do
      psTy <- mbTy
      fn <- lookupEither rawName (sanitizeIdent rawName) pubFnMap
      let
        tpSet = Set.fromFoldable fn.typeParams
        res = resolveRustTyWith opaqueHandles tpSet parsed
        resolvedFn = fn { params = map (\p -> p { ty = res p.ty }) fn.params, retTy = res fn.retTy }
        retType = extractFinalRetType psTy
        isEffectful =
          isJust (asEffectFnAff retType)
            || isJust (asEffect cfg retType)
            || isJust (asUncurriedEffectFn retType)
      pure { fn: resolvedFn, isEffectful }
    ) (Map.toUnfoldable foreignMap :: Array (Tuple Ident (Maybe ExprType)))
    candidates = Array.filter (\h -> Set.member h parsed.pubTypes) (Set.toUnfoldable opaqueHandles :: Array String)
  in
    Map.fromFoldable $ map (\h -> Tuple h (classifyHandle cfg parsed matchedFns h)) candidates

classifyHandle
  :: IdiomaticFfiConfig
  -> ParsedRustFile
  -> Array { fn :: RustFn, isEffectful :: Boolean }
  -> String
  -> HandleMode
classifyHandle cfg parsed matchedFns h =
  let
    isCloned = Set.member h parsed.clonedTypes
    step acc { fn, isEffectful } =
      let
        hasMut = Array.any (paramIsMutHandle h <<< _.ty) fn.params
        hasVal = Array.any (paramIsOwnedHandle h <<< _.ty) fn.params
        hasBor = Array.any (paramBorrowsHandle h <<< _.ty) fn.params
      in
        { hasMutBorrow: acc.hasMutBorrow || hasMut
        , hasEffectConsume: acc.hasEffectConsume || (hasVal && (isEffectful || fn.isConsume) && not isCloned)
        , hasExplicitConsume: acc.hasExplicitConsume || (fn.isConsume && hasVal)
        , hasAsyncBorrow: acc.hasAsyncBorrow || (fn.isAsync && hasBor)
        }
    initAcc =
      { hasMutBorrow: false
      , hasEffectConsume: false
      , hasExplicitConsume: Set.member h parsed.consumedTypes
      , hasAsyncBorrow: false
      }
    flags = foldl step initAcc matchedFns
    lockKind =
      if not cfg.threaded then LockCell
      else if flags.hasAsyncBorrow then LockTokioMutex
      else LockStdMutex
  in
    if flags.hasExplicitConsume || (flags.hasMutBorrow && flags.hasEffectConsume) then
      HandleOwned lockKind
    else if flags.hasMutBorrow then
      HandleMut lockKind
    else
      HandleRaw

paramIsMutHandle :: String -> RustTy -> Boolean
paramIsMutHandle h = case _ of
  RMutRef (RNamed n _) -> n == h
  ROption (RMutRef (RNamed n _)) -> n == h
  _ -> false

paramIsOwnedHandle :: String -> RustTy -> Boolean
paramIsOwnedHandle h = case _ of
  RNamed n _ -> n == h
  ROption (RNamed n _) -> n == h
  _ -> false

paramBorrowsHandle :: String -> RustTy -> Boolean
paramBorrowsHandle h = case _ of
  RRef (RNamed n _) -> n == h
  RMutRef (RNamed n _) -> n == h
  ROption (RRef (RNamed n _)) -> n == h
  ROption (RMutRef (RNamed n _)) -> n == h
  _ -> false

fnUsesManagedHandle :: HandleModes -> RustFn -> Boolean
fnUsesManagedHandle modes fn = Array.any (rustTyUsesManagedHandle modes <<< _.ty) fn.params

rustTyUsesManagedHandle :: HandleModes -> RustTy -> Boolean
rustTyUsesManagedHandle modes = go
  where
  isManaged n = case Map.lookup n modes of
    Just m -> isManagedMode m
    Nothing -> false
  go = case _ of
    RNamed n args -> isManaged n || Array.any go args
    RRef inner -> go inner
    RMutRef inner -> go inner
    ROption inner -> go inner
    RResult a b -> go a || go b
    RVec a -> go a
    RSlice a -> go a
    RUnsizedSlice a -> go a
    RCow a -> go a
    RImplAsRef a -> go a
    RImplInto a -> go a
    RImplIntoIter a -> go a
    RTuple a b -> go a || go b
    RSmartPtr s -> go s.inner
    _ -> false

emitHandleWrapper :: String -> Array String -> HandleMode -> String
emitHandleWrapper name typeParams mode =
  let
    ffiPath =
      if Array.null typeParams then "__purust_ffi::" <> name
      else "__purust_ffi::" <> name <> "<" <> String.joinWith ", " (map (\_ -> "purust_core::Value") typeParams) <> ">"
  in case mode of
    HandleRaw ->
      if Array.null typeParams then "pub use __purust_ffi::" <> name <> ";"
      else "pub type " <> name <> " = " <> ffiPath <> ";"
    HandleMut LockCell ->
      "pub struct " <> name <> "(pub(crate) std::cell::RefCell<" <> ffiPath <> ">);"
    HandleMut LockStdMutex ->
      "pub struct " <> name <> "(pub(crate) std::sync::Mutex<" <> ffiPath <> ">);"
    HandleMut LockTokioMutex ->
      "pub struct " <> name <> "(pub(crate) tokio::sync::Mutex<" <> ffiPath <> ">);"
    HandleOwned LockCell ->
      "pub struct " <> name <> "(pub(crate) std::cell::RefCell<std::option::Option<" <> ffiPath <> ">>);"
    HandleOwned LockStdMutex ->
      "pub struct " <> name <> "(pub(crate) std::sync::Mutex<std::option::Option<" <> ffiPath <> ">>);"
    HandleOwned LockTokioMutex ->
      "pub struct " <> name <> "(pub(crate) tokio::sync::Mutex<std::option::Option<" <> ffiPath <> ">>);"

wrapHandleExpr :: HandleModes -> String -> String -> String
wrapHandleExpr modes name expr = case Map.lookup name modes of
  Just (HandleMut LockCell) ->
    "std::rc::Rc::new(crate::" <> name <> "(std::cell::RefCell::new(" <> expr <> ")))"
  Just (HandleMut LockStdMutex) ->
    "std::rc::Rc::new(crate::" <> name <> "(std::sync::Mutex::new(" <> expr <> ")))"
  Just (HandleMut LockTokioMutex) ->
    "std::rc::Rc::new(crate::" <> name <> "(tokio::sync::Mutex::new(" <> expr <> ")))"
  Just (HandleOwned LockCell) ->
    "std::rc::Rc::new(crate::" <> name <> "(std::cell::RefCell::new(std::option::Option::Some(" <> expr <> "))))"
  Just (HandleOwned LockStdMutex) ->
    "std::rc::Rc::new(crate::" <> name <> "(std::sync::Mutex::new(std::option::Option::Some(" <> expr <> "))))"
  Just (HandleOwned LockTokioMutex) ->
    "std::rc::Rc::new(crate::" <> name <> "(tokio::sync::Mutex::new(std::option::Option::Some(" <> expr <> "))))"
  _ ->
    "std::rc::Rc::new(" <> expr <> ")"

compileErrorAdapt :: String -> { pre :: Array String, expr :: String }
compileErrorAdapt msg =
  { pre: ["compile_error!(" <> show msg <> ");"]
  , expr: "unreachable!()"
  }

failExpr :: CallCtx -> String -> String
failExpr CtxPure msg = "panic!(" <> show msg <> ")"
failExpr _ msg = "return std::result::Result::Err(purust_core::PurustExceptionError::new(" <> show msg <> "))"

acquireGuardExpr :: CallCtx -> String -> LockKind -> Boolean -> String -> String
acquireGuardExpr ctx name lockKind isMut rcExpr = case lockKind of
  LockCell ->
    let method = if isMut then "try_borrow_mut" else "try_borrow"
    in "match (" <> rcExpr <> ").0." <> method <> "() { std::result::Result::Ok(__g) => __g, std::result::Result::Err(_) => " <> failExpr ctx (name <> " is already borrowed") <> " }"
  LockStdMutex ->
    "match (" <> rcExpr <> ").0.try_lock() { std::result::Result::Ok(__g) => __g, std::result::Result::Err(std::sync::TryLockError::Poisoned(_)) => " <> failExpr ctx (name <> " lock poisoned") <> ", std::result::Result::Err(std::sync::TryLockError::WouldBlock) => " <> failExpr ctx (name <> " is already borrowed") <> " }"
  LockTokioMutex -> case ctx of
    CtxAsyncAff ->
      "(" <> rcExpr <> ").0.lock().await"
    _ ->
      "match (" <> rcExpr <> ").0.try_lock() { std::result::Result::Ok(__g) => __g, std::result::Result::Err(_) => " <> failExpr ctx (name <> " is already borrowed") <> " }"

adaptManagedRef
  :: CallCtx
  -> String
  -> HandleMode
  -> Boolean
  -> String
  -> String
  -> { pre :: Array String, expr :: String }
adaptManagedRef ctx name mode isMut rcVar tmp = case mode of
  HandleRaw ->
    { pre: [], expr: "&*" <> rcVar }
  HandleMut lockKind ->
    let
      mutKw = if isMut then "mut " else ""
      guardVar = tmp <> "_guard"
      acq = "let " <> mutKw <> guardVar <> " = " <> acquireGuardExpr ctx name lockKind isMut rcVar <> ";"
      refExpr = if isMut then "&mut *" <> guardVar else "&*" <> guardVar
    in { pre: [acq], expr: refExpr }
  HandleOwned lockKind ->
    let
      mutKw = if isMut then "mut " else ""
      guardVar = tmp <> "_guard"
      valVar = tmp <> "_val"
      acq = "let " <> mutKw <> guardVar <> " = " <> acquireGuardExpr ctx name lockKind isMut rcVar <> ";"
      optMethod = if isMut then "as_mut" else "as_ref"
      unwrapOpt =
        "let " <> valVar <> " = match " <> guardVar <> "." <> optMethod <> "() { std::option::Option::Some(__v) => __v, std::option::Option::None => "
          <> failExpr ctx (name <> " already consumed") <> " };"
    in { pre: [acq, unwrapOpt], expr: valVar }

adaptManagedValue
  :: CallCtx
  -> String
  -> HandleMode
  -> String
  -> String
  -> { pre :: Array String, expr :: String }
adaptManagedValue ctx name mode rcVar tmp = case mode of
  HandleRaw ->
    { pre: [], expr: "(*" <> rcVar <> ").clone()" }
  HandleMut lockKind ->
    let
      valVar = tmp <> "_val"
      acq = acquireGuardExpr ctx name lockKind false rcVar
    in
      { pre: ["let " <> valVar <> " = { let __g = " <> acq <> "; (*__g).clone() };"]
      , expr: valVar
      }
  HandleOwned lockKind ->
    let
      valVar = tmp <> "_val"
      acq = acquireGuardExpr ctx name lockKind true rcVar
      takeLine =
        "let " <> valVar <> " = { let mut __g = " <> acq <> "; match __g.take() { std::option::Option::Some(__v) => __v, std::option::Option::None => "
          <> failExpr ctx (name <> " already consumed") <> " } };"
    in { pre: [takeLine], expr: valVar }

adaptManagedOption
  :: CallCtx
  -> String
  -> HandleMode
  -> OptionHandleKind
  -> String
  -> String
  -> { pre :: Array String, expr :: String }
adaptManagedOption ctx name mode kind optRcVar tmp = case mode, kind of
  HandleRaw, OptHandleRef ->
    { pre: [], expr: optRcVar <> ".as_deref()" }
  HandleRaw, OptHandleOwned ->
    { pre: [], expr: optRcVar <> ".as_ref().map(|__h| (**__h).clone())" }
  HandleRaw, OptHandleMutRef ->
    compileErrorAdapt ("purust FFI: `&mut " <> name <> "` requires `Effect`, `EffectFnN`, or `EffectFnAff` on a mutable opaque handle")
  HandleMut lockKind, OptHandleRef ->
    let
      guardVar = tmp <> "_guard"
      acq = acquireGuardExpr ctx name lockKind false "__h"
    in
      { pre: ["let " <> guardVar <> " = match &" <> optRcVar <> " { std::option::Option::Some(__h) => std::option::Option::Some(" <> acq <> "), std::option::Option::None => std::option::Option::None };"]
      , expr: guardVar <> ".as_deref()"
      }
  HandleMut lockKind, OptHandleMutRef ->
    let
      guardVar = tmp <> "_guard"
      acq = acquireGuardExpr ctx name lockKind true "__h"
    in
      { pre: ["let mut " <> guardVar <> " = match &" <> optRcVar <> " { std::option::Option::Some(__h) => std::option::Option::Some(" <> acq <> "), std::option::Option::None => std::option::Option::None };"]
      , expr: guardVar <> ".as_deref_mut()"
      }
  HandleMut lockKind, OptHandleOwned ->
    let
      valVar = tmp <> "_val"
      acq = acquireGuardExpr ctx name lockKind false "__h"
    in
      { pre: ["let " <> valVar <> " = match &" <> optRcVar <> " { std::option::Option::Some(__h) => { let __g = " <> acq <> "; std::option::Option::Some((*__g).clone()) }, std::option::Option::None => std::option::Option::None };"]
      , expr: valVar
      }
  HandleOwned lockKind, OptHandleRef ->
    let
      guardVar = tmp <> "_guard"
      valVar = tmp <> "_val"
      acq = acquireGuardExpr ctx name lockKind false "__h"
    in
      { pre:
          [ "let " <> guardVar <> " = match &" <> optRcVar <> " { std::option::Option::Some(__h) => std::option::Option::Some(" <> acq <> "), std::option::Option::None => std::option::Option::None };"
          , "let " <> valVar <> " = match &" <> guardVar <> " { std::option::Option::Some(__g) => match __g.as_ref() { std::option::Option::Some(__v) => std::option::Option::Some(__v), std::option::Option::None => " <> failExpr ctx (name <> " already consumed") <> " }, std::option::Option::None => std::option::Option::None };"
          ]
      , expr: valVar
      }
  HandleOwned lockKind, OptHandleMutRef ->
    let
      guardVar = tmp <> "_guard"
      valVar = tmp <> "_val"
      acq = acquireGuardExpr ctx name lockKind true "__h"
    in
      { pre:
          [ "let mut " <> guardVar <> " = match &" <> optRcVar <> " { std::option::Option::Some(__h) => std::option::Option::Some(" <> acq <> "), std::option::Option::None => std::option::Option::None };"
          , "let " <> valVar <> " = match &mut " <> guardVar <> " { std::option::Option::Some(__g) => match __g.as_mut() { std::option::Option::Some(__v) => std::option::Option::Some(__v), std::option::Option::None => " <> failExpr ctx (name <> " already consumed") <> " }, std::option::Option::None => std::option::Option::None };"
          ]
      , expr: valVar
      }
  HandleOwned lockKind, OptHandleOwned ->
    let
      valVar = tmp <> "_val"
      acq = acquireGuardExpr ctx name lockKind true "__h"
    in
      { pre:
          [ "let " <> valVar <> " = match &" <> optRcVar <> " { std::option::Option::Some(__h) => { let mut __g = " <> acq <> "; match __g.take() { std::option::Option::Some(__v) => std::option::Option::Some(__v), std::option::Option::None => " <> failExpr ctx (name <> " already consumed") <> " } }, std::option::Option::None => std::option::Option::None };"
          ]
      , expr: valVar
      }

emitAsyncAliasChecks :: HandleModes -> Array ManagedParamRef -> Array String
emitAsyncAliasChecks modes refs
  | Array.length refs < 2 = []
  | otherwise =
  let
    n = Array.length refs
    usesTokio h = case Map.lookup h modes of
      Just (HandleMut LockTokioMutex) -> true
      Just (HandleOwned LockTokioMutex) -> true
      _ -> false
    indices = Array.range 0 (n - 1)
  in
    Array.concatMap (\i -> case Array.index refs i of
      Nothing -> []
      Just r1 | not (usesTokio r1.handleName) -> []
      Just r1 ->
        Array.mapMaybe (\j -> case Array.index refs j of
          Just r2 | j > i && r2.handleName == r1.handleName ->
            Just (emitPairCheck r1 r2)
          _ -> Nothing
        ) indices
    ) indices
  where
  emitPairCheck r1 r2 =
    let
      err = "return std::result::Result::Err(purust_core::PurustExceptionError::new(" <> show (r1.handleName <> " is already borrowed") <> "));"
    in case r1.isOptional, r2.isOptional of
      false, false ->
        "if std::rc::Rc::ptr_eq(&" <> r1.var <> ", &" <> r2.var <> ") { " <> err <> " }"
      true, false ->
        "if let std::option::Option::Some(__p0) = &" <> r1.var <> " { if std::rc::Rc::ptr_eq(__p0, &" <> r2.var <> ") { " <> err <> " } }"
      false, true ->
        "if let std::option::Option::Some(__p1) = &" <> r2.var <> " { if std::rc::Rc::ptr_eq(&" <> r1.var <> ", __p1) { " <> err <> " } }"
      true, true ->
        "if let (std::option::Option::Some(__p0), std::option::Option::Some(__p1)) = (&" <> r1.var <> ", &" <> r2.var <> ") { if std::rc::Rc::ptr_eq(__p0, __p1) { " <> err <> " } }"
