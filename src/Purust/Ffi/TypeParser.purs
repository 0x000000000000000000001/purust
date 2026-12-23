-- | Rust type-expression AST (`RustTy`) and token-level parser for idiomatic FFI signatures.
module Purust.Ffi.TypeParser
  ( RustTy(..)
  , parseRustType
  , parseRustTypeWith
  , tokensToRaw
  , tokAt
  , isPunct
  , isIdent
  , skipBalanced
  , stripLeadingAttrs
  , findTopLevelColon
  , splitTopLevelComma
  ) where

import Prelude

import Data.Array as Array
import Data.Maybe (Maybe(..), fromMaybe)
import Data.String as String
import Data.String.Pattern (Pattern(..))
import Data.Tuple (Tuple(..))
import Purust.Ffi.Lexer (TokKind(..), Token)

data RustTy
  = RUnit
  | RBool
  | RChar
  | RI64
  | RI32
  | RIsize
  | RU64
  | RU32
  | RU16
  | RU8
  | RUsize
  | RF64
  | RF32
  | RStr
  | RString
  | RRawString Boolean -- isRef
  | RValue Boolean     -- isRef
  | RGeneric Boolean   -- isRef (unboxed fn type param T or &T)
  | RJsonValue Boolean -- isRef (`serde_json::Value`)
  | RAny Boolean       -- sendSync (`dyn std::any::Any [+ Send + Sync]`)
  | RCancelToken Boolean -- isRef
  | ROption RustTy
  | RResult RustTy RustTy
  | RVec RustTy
  | RSlice RustTy
  | RUnsizedSlice RustTy
  | RCow RustTy
  | RImplAsRef RustTy
  | RImplInto RustTy
  | RImplIntoIter RustTy
  | RTuple RustTy RustTy
  | RFuture RustTy
  | RImplFn { args :: Array RustTy, ret :: RustTy }
  | RFuncN { arity :: Int, args :: Array RustTy, ret :: RustTy }
  | RSmartPtr { kind :: String, inner :: RustTy }
  | RRef RustTy
  | RMutRef RustTy
  | RNamed String (Array RustTy)
  | RRaw String

tokAt :: Int -> Array Token -> Maybe Token
tokAt = flip Array.index

isPunct :: String -> Maybe Token -> Boolean
isPunct s (Just t) = t.kind == TokPunct s
isPunct _ Nothing = false

isIdent :: String -> Maybe Token -> Boolean
isIdent s (Just t) = case t.kind of
  TokIdent _ clean -> clean == s
  _ -> false
isIdent _ Nothing = false

skipBalanced :: String -> String -> Int -> Array Token -> Int
skipBalanced open close idx toks = go (idx + 1) 1
  where
  n = Array.length toks
  go k depth
    | k >= n || depth <= 0 = k
    | isPunct open (tokAt k toks) = go (k + 1) (depth + 1)
    | isPunct close (tokAt k toks) = go (k + 1) (depth - 1)
    | otherwise = go (k + 1) depth

stripLeadingAttrs :: Array Token -> Array Token
stripLeadingAttrs ts
  | isPunct "#" (tokAt 0 ts) && isPunct "[" (tokAt 1 ts) =
      stripLeadingAttrs (Array.drop (skipBalanced "[" "]" 1 ts) ts)
  | otherwise = ts

findTopLevelColon :: Array Token -> Maybe Int
findTopLevelColon ts = go 0 0
  where
  n = Array.length ts
  go k depth
    | k >= n = Nothing
    | depth == 0 && isPunct ":" (tokAt k ts) = Just k
    | isPunct "<" (tokAt k ts) || isPunct "(" (tokAt k ts) || isPunct "[" (tokAt k ts) || isPunct "{" (tokAt k ts) = go (k + 1) (depth + 1)
    | isPunct ">" (tokAt k ts) || isPunct ")" (tokAt k ts) || isPunct "]" (tokAt k ts) || isPunct "}" (tokAt k ts) = go (k + 1) (max 0 (depth - 1))
    | otherwise = go (k + 1) depth

splitTopLevelComma :: Array Token -> Array (Array Token)
splitTopLevelComma ts = go 0 0 0 []
  where
  n = Array.length ts
  go k start depth acc
    | k >= n =
        let lastChunk = Array.slice start n ts
        in if Array.null lastChunk then acc else Array.snoc acc lastChunk
    | depth == 0 && isPunct "," (tokAt k ts) =
        let chunk = Array.slice start k ts
        in go (k + 1) (k + 1) 0 (if Array.null chunk then acc else Array.snoc acc chunk)
    | isPunct "<" (tokAt k ts) || isPunct "(" (tokAt k ts) || isPunct "[" (tokAt k ts) || isPunct "{" (tokAt k ts) =
        go (k + 1) start (depth + 1) acc
    | isPunct ">" (tokAt k ts) || isPunct ")" (tokAt k ts) || isPunct "]" (tokAt k ts) || isPunct "}" (tokAt k ts) =
        go (k + 1) start (max 0 (depth - 1)) acc
    | otherwise = go (k + 1) start depth acc

parseRustType :: Array Token -> RustTy
parseRustType = parseRustTypeWith false

parseRustTypeWith :: Boolean -> Array Token -> RustTy
parseRustTypeWith bareValueIsJson rawTs =
  let ts = rawTs
  in case Array.head ts of
    Nothing -> RUnit
    -- () unit or (A, B) tuple
    Just { kind: TokPunct "(" } ->
      if Array.length ts == 2 && isPunct ")" (tokAt 1 ts) then RUnit
      else
        let closeP = skipBalanced "(" ")" 0 ts
        in if closeP == Array.length ts then
             let parts = splitTopLevelComma (Array.slice 1 (closeP - 1) ts)
             in case Tuple (Array.index parts 0) (Array.index parts 1) of
               Tuple (Just aToks) (Just bToks) | Array.length parts == 2 ->
                 RTuple (recur aToks) (recur bToks)
               _ -> RRaw (tokensToRaw ts)
           else RRaw (tokensToRaw ts)
    -- Unsized slice target [T] (only valid inside Box<[T]>, Rc<[T]>, Arc<[T]>, Cow<'_, [T]>, AsRef<[T]>)
    Just { kind: TokPunct "[" } ->
      let
        closeBr = skipBalanced "[" "]" 0 ts
        innerToks = Array.slice 1 (closeBr - 1) ts
      in if closeBr == Array.length ts && not (hasTopLevelSemi innerToks) then
           RUnsizedSlice (recur innerToks)
         else RRaw (tokensToRaw ts)
    -- References: &str, &'a str, &mut T, &[T], &RawString, &CancelToken, &Value, &serde_json::Value, &T
    Just { kind: TokPunct "&" } ->
      let
        refInfo = scanRefPrefix false (Array.drop 1 ts)
        afterRef = refInfo.rest
        target = case Array.head afterRef of
          Just { kind: TokIdent _ "str" } -> RStr
          Just { kind: TokPunct "[" } ->
            let
              closeBr = skipBalanced "[" "]" 0 afterRef
              innerToks = Array.slice 1 (closeBr - 1) afterRef
            in if hasTopLevelSemi innerToks then RRaw (tokensToRaw afterRef)
               else RSlice (recur innerToks)
          _ -> recur afterRef
      in if refInfo.isMut then
        RMutRef target
      else case target of
        RStr -> RStr
        RSlice elem -> RSlice elem
        RRawString _ -> RRawString true
        RCancelToken _ -> RCancelToken true
        RValue _ -> RValue true
        RJsonValue _ -> RJsonValue true
        other -> RRef other
    -- impl Future<Output = T> / impl Fn(...) -> R / impl AsRef<T> / impl Into<T> / impl IntoIterator<Item = T>
    Just { kind: TokIdent _ "impl" } ->
      parseTraitObject (Array.drop 1 ts)
    -- dyn ...
    Just { kind: TokIdent _ "dyn" } ->
      parseTraitObject (Array.drop 1 ts)
    _ ->
      parsePathType ts
  where
  recur = parseRustTypeWith bareValueIsJson

  scanRefPrefix isM xs = case Array.head xs of
    Just { kind: TokLifetime _ } -> scanRefPrefix isM (Array.drop 1 xs)
    Just { kind: TokIdent _ "mut" } -> scanRefPrefix true (Array.drop 1 xs)
    _ -> { isMut: isM, rest: xs }

  hasTopLevelSemi ys = goS 0 0
    where
    n = Array.length ys
    goS k depth
      | k >= n = false
      | depth == 0 && isPunct ";" (tokAt k ys) = true
      | isPunct "<" (tokAt k ys) || isPunct "(" (tokAt k ys) || isPunct "[" (tokAt k ys) = goS (k + 1) (depth + 1)
      | isPunct ">" (tokAt k ys) || isPunct ")" (tokAt k ys) || isPunct "]" (tokAt k ys) = goS (k + 1) (max 0 (depth - 1))
      | otherwise = goS (k + 1) depth

  parseTraitObject xs =
    let
      Tuple segs rest = collectPath xs
      lastSeg = fromMaybe "" (Array.last segs)
    in
      if lastSeg == "Future" then
        case extractAssocType "Output" rest of
          Just outTy -> RFuture outTy
          Nothing -> RRaw (tokensToRaw xs)
      else if lastSeg == "IntoIterator" then
        case extractAssocType "Item" rest of
          Just itemTy -> RImplIntoIter itemTy
          Nothing -> RRaw (tokensToRaw xs)
      else if lastSeg == "AsRef" then
        case extractSingleAngleArg rest of
          Just innerTy -> RImplAsRef innerTy
          Nothing -> RRaw (tokensToRaw xs)
      else if lastSeg == "Into" then
        case extractSingleAngleArg rest of
          Just innerTy -> RImplInto innerTy
          Nothing -> RRaw (tokensToRaw xs)
      else if lastSeg == "Any" then
        let hasSendSync = Array.any (\t -> case t.kind of
              TokIdent _ n -> n == "Send" || n == "Sync"
              _ -> false) rest
        in RAny hasSendSync
      else if lastSeg == "Fn" || lastSeg == "FnMut" || lastSeg == "FnOnce" then
        parseFnTraitArgs rest
      else
        RRaw (tokensToRaw xs)

  extractSingleAngleArg xs =
    if isPunct "<" (tokAt 0 xs) then
      let
        closeA = skipBalanced "<" ">" 0 xs
        chunks = splitTopLevelComma (Array.slice 1 (closeA - 1) xs)
      in map recur (Array.head (Array.filter (not <<< isLifetimeChunk) chunks))
    else Nothing

  extractAssocType assocName xs =
    if isPunct "<" (tokAt 0 xs) then
      let
        closeA = skipBalanced "<" ">" 0 xs
        inner = Array.slice 1 (closeA - 1) xs
      in findAssocEq inner
    else Nothing
    where
    findAssocEq ys = case Array.findIndex (\t -> t.kind == TokIdent assocName assocName) ys of
      Just idx | isPunct "=" (tokAt (idx + 1) ys) ->
        let chunks = splitTopLevelComma (Array.drop (idx + 2) ys)
        in map recur (Array.head chunks)
      _ -> Nothing

  isLifetimeChunk chunk = case Array.head chunk of
    Just { kind: TokLifetime _ } -> Array.length chunk == 1
    _ -> false

  parseFnTraitArgs xs =
    if isPunct "(" (tokAt 0 xs) then
      let
        closeP = skipBalanced "(" ")" 0 xs
        argChunks = splitTopLevelComma (Array.slice 1 (closeP - 1) xs)
        args = map recur argChunks
        afterP = Array.drop closeP xs
        ret = if isPunct "->" (tokAt 0 afterP) then
                let retToks = takeUntilTopPlus (Array.drop 1 afterP)
                in recur retToks
              else RUnit
      in RImplFn { args, ret }
    else
      RRaw (tokensToRaw xs)

  takeUntilTopPlus ys = goP 0 0
    where
    n = Array.length ys
    goP k depth
      | k >= n = ys
      | depth == 0 && isPunct "+" (tokAt k ys) = Array.slice 0 k ys
      | isPunct "<" (tokAt k ys) || isPunct "(" (tokAt k ys) || isPunct "[" (tokAt k ys) = goP (k + 1) (depth + 1)
      | isPunct ">" (tokAt k ys) || isPunct ")" (tokAt k ys) || isPunct "]" (tokAt k ys) = goP (k + 1) (max 0 (depth - 1))
      | otherwise = goP (k + 1) depth

  parsePathType xs =
    let
      Tuple segs rest = collectPath xs
      lastSeg = fromMaybe "" (Array.last segs)
      typeArgs =
        if isPunct "<" (tokAt 0 rest) then
          let
            closeA = skipBalanced "<" ">" 0 rest
            chunks = splitTopLevelComma (Array.slice 1 (closeA - 1) rest)
          in map recur (Array.filter (not <<< isLifetimeChunk) chunks)
        else []
    in case lastSeg of
      "bool" -> RBool
      "char" -> RChar
      "i64" -> RI64
      "i32" -> RI32
      "isize" -> RIsize
      "u64" -> RU64
      "u32" -> RU32
      "u16" -> RU16
      "u8" -> RU8
      "usize" -> RUsize
      "f64" -> RF64
      "f32" -> RF32
      "String" -> RString
      "RawString" -> RRawString false
      "Value" ->
        if Array.elem "serde_json" segs || (Array.length segs == 1 && bareValueIsJson) then
          RJsonValue false
        else
          RValue false
      "UnknownType" -> RValue false
      "CancelToken" -> RCancelToken false
      "Option" -> case Array.head typeArgs of
        Just t -> ROption t
        Nothing -> RNamed lastSeg typeArgs
      "Result" -> case Tuple (Array.index typeArgs 0) (Array.index typeArgs 1) of
        Tuple (Just okT) (Just errT) -> RResult okT errT
        Tuple (Just okT) Nothing -> RResult okT (RRaw "Error")
        _ -> RNamed lastSeg typeArgs
      "Vec" -> case Array.head typeArgs of
        Just t -> RVec t
        Nothing -> RNamed lastSeg typeArgs
      "Cow" -> case Array.head typeArgs of
        Just t -> RCow t
        Nothing -> RNamed lastSeg typeArgs
      "Arc" -> case Array.head typeArgs of
        Just inner -> RSmartPtr { kind: "Arc", inner }
        Nothing -> RNamed lastSeg typeArgs
      "Rc" -> case Array.head typeArgs of
        Just inner -> RSmartPtr { kind: "Rc", inner }
        Nothing -> RNamed lastSeg typeArgs
      "Pin" -> case Array.head typeArgs of
        Just (RSmartPtr { kind: "Box", inner: RFuture outTy }) -> RFuture outTy
        Just (RNamed "Box" [RFuture outTy]) -> RFuture outTy
        _ -> RNamed lastSeg typeArgs
      "Box" -> case Array.head typeArgs of
        Just inner -> RSmartPtr { kind: "Box", inner }
        Nothing -> RNamed lastSeg typeArgs
      "BoxFuture" -> case Array.head typeArgs of
        Just outTy -> RFuture outTy
        Nothing -> RNamed lastSeg typeArgs
      _ -> case parseFuncNName lastSeg of
        Just arity | Array.length typeArgs == arity + 1 ->
          RFuncN
            { arity
            , args: Array.take arity typeArgs
            , ret: fromMaybe RUnit (Array.last typeArgs)
            }
        _ -> RNamed lastSeg typeArgs

  collectPath xs = goPath 0 []
    where
    goPath k acc = case tokAt k xs of
      Just { kind: TokPunct "::" } -> goPath (k + 1) acc
      Just { kind: TokIdent _ seg } ->
        if isPunct "::" (tokAt (k + 1) xs) then goPath (k + 2) (Array.snoc acc seg)
        else Tuple (Array.snoc acc seg) (Array.drop (k + 1) xs)
      _ -> Tuple acc (Array.drop k xs)

  parseFuncNName name = case String.stripPrefix (Pattern "Func") name of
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

tokensToRaw :: Array Token -> String
tokensToRaw ts = String.joinWith " " (map showTok ts)
  where
  showTok t = case t.kind of
    TokIdent raw _ -> raw
    TokLifetime lt -> lt
    TokPunct p -> p
    _ -> ""
