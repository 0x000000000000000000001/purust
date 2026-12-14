-- | Lightweight parser for top-level Rust items (`pub fn`, `pub const`, `pub struct`, type aliases) in idiomatic FFI files.
module Purust.Ffi.Parser
  ( RustTy(..)
  , RustParam
  , RustFn
  , RustConst
  , RustStruct
  , ParsedRustFile
  , parseRustFile
  , parseRustType
  , tokensToRaw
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
import Data.String.Pattern (Pattern(..))
import Data.Tuple (Tuple(..))
import Purust.Ffi.Lexer (TokKind(..), Token, tokenize)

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

type RustParam = { name :: String, ty :: RustTy }

type RustFn =
  { isPub :: Boolean
  , isAsync :: Boolean
  , isConsume :: Boolean
  , rustName :: String
  , psName :: String
  , typeParams :: Array String
  , hasLifetimeParams :: Boolean
  , params :: Array RustParam
  , retTy :: RustTy
  }

type RustConst =
  { isPub :: Boolean
  , rustName :: String
  , psName :: String
  , ty :: RustTy
  }

type RustStruct =
  { isPub :: Boolean
  , name :: String
  , fields :: Array RustParam
  }

type ParsedRustFile =
  { fns :: Array RustFn
  , consts :: Array RustConst
  , structs :: Map String RustStruct
  , pubTypes :: Set String
  , clonedTypes :: Set String
  , consumedTypes :: Set String
  , typeAliases :: Map String RustTy
  , stripSpans :: Array { start :: Int, end :: Int }
  , normalizeValueStrings :: Boolean
  }

type PendingItem =
  { exportName :: Maybe String
  , hasConsume :: Boolean
  , hasClone :: Boolean
  }

emptyPending :: PendingItem
emptyPending = { exportName: Nothing, hasConsume: false, hasClone: false }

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

skipAngles :: Int -> Array Token -> Int
skipAngles idx toks
  | isPunct "<" (tokAt idx toks) = skipBalanced "<" ">" idx toks
  | otherwise = idx

skipItemEnd :: Int -> Array Token -> Int
skipItemEnd idx toks = go idx
  where
  n = Array.length toks
  go k
    | k >= n = n
    | isPunct ";" (tokAt k toks) = k + 1
    | isPunct "{" (tokAt k toks) = skipBalanced "{" "}" k toks
    | isPunct "(" (tokAt k toks) = go (skipBalanced "(" ")" k toks)
    | isPunct "[" (tokAt k toks) = go (skipBalanced "[" "]" k toks)
    | otherwise = go (k + 1)

skipVis :: Int -> Array Token -> Tuple Boolean Int
skipVis idx toks
  | isIdent "pub" (tokAt idx toks) =
      if isPunct "(" (tokAt (idx + 1) toks) then
        Tuple false (skipBalanced "(" ")" (idx + 1) toks)
      else
        Tuple true (idx + 1)
  | otherwise = Tuple false idx

parseRustFile :: String -> ParsedRustFile
parseRustFile src =
  let
    toks = tokenize src
    normalizeValueStrings = String.contains (Pattern "::String(") src && not (String.contains (Pattern "::SharedString(") src)
  in go 0 emptyPending
       { fns: [], consts: [], structs: Map.empty, pubTypes: Set.empty
       , clonedTypes: Set.empty, consumedTypes: Set.empty, typeAliases: Map.empty, stripSpans: []
       , normalizeValueStrings
       }
       toks
  where
  go idx pending acc toks = case tokAt idx toks of
    Nothing -> acc
    Just tok -> case tok.kind of
      TokExportDirective name ->
        go (idx + 1) (pending { exportName = Just name }) acc toks
      TokConsumeDirective ->
        go (idx + 1) (pending { hasConsume = true }) acc toks
      -- Inner attribute #![...] or outer attribute #[...]
      TokPunct "#" ->
        if isPunct "!" (tokAt (idx + 1) toks) && isPunct "[" (tokAt (idx + 2) toks) then
          go (skipBalanced "[" "]" (idx + 2) toks) pending acc toks
        else if isPunct "[" (tokAt (idx + 1) toks) then
          let endIdx = skipBalanced "[" "]" (idx + 1) toks
          in case extractPurustExportAttr idx endIdx toks of
            Just { name, span } ->
              go endIdx (pending { exportName = Just name }) (acc { stripSpans = Array.snoc acc.stripSpans span }) toks
            Nothing ->
              let nextPending = if attrDerivesCloneOrCopy idx endIdx toks then pending { hasClone = true } else pending
              in go endIdx nextPending acc toks
        else
          go (idx + 1) emptyPending acc toks
      _ ->
        let Tuple isPub afterVis = skipVis idx toks
        in parseTopItem isPub afterVis pending acc toks

  attrDerivesCloneOrCopy startIdx endIdx toks =
    isIdent "derive" (tokAt (startIdx + 2) toks)
      && isPunct "(" (tokAt (startIdx + 3) toks)
      && Array.any (\t -> case t.kind of
        TokIdent _ n -> n == "Clone" || n == "Copy"
        _ -> false) (Array.slice (startIdx + 4) (endIdx - 1) toks)

  extractPurustExportAttr startIdx endIdx toks =
    case Tuple (tokAt (startIdx + 2) toks) (tokAt (startIdx + 3) toks) of
      Tuple (Just { kind: TokIdent _ "purust_export" }) (Just { kind: TokPunct "(" }) ->
        case tokAt (startIdx + 4) toks of
          Just { kind: TokStr name } ->
            let
              startPos = fromMaybe 0 (map _.start (tokAt startIdx toks))
              endPos = fromMaybe startPos (map _.end (tokAt (endIdx - 1) toks))
            in Just { name, span: { start: startPos, end: endPos } }
          _ -> Nothing
      Tuple (Just { kind: TokIdent _ "purust" }) (Just { kind: TokPunct "(" }) ->
        case Tuple (tokAt (startIdx + 4) toks) (Tuple (tokAt (startIdx + 5) toks) (tokAt (startIdx + 6) toks)) of
          Tuple (Just { kind: TokIdent _ "name" }) (Tuple (Just { kind: TokPunct "=" }) (Just { kind: TokStr name })) ->
            let
              startPos = fromMaybe 0 (map _.start (tokAt startIdx toks))
              endPos = fromMaybe startPos (map _.end (tokAt (endIdx - 1) toks))
            in Just { name, span: { start: startPos, end: endPos } }
          _ -> Nothing
      _ -> Nothing

  parseTopItem isPub idx pending acc toks =
    let
      -- Optional qualifiers before fn: const / async / unsafe / extern ["..."]
      Tuple isAsync afterQuals = scanFnQualifiers idx toks
    in
      if isIdent "fn" (tokAt afterQuals toks) then
        case parseFnItem isPub isAsync (afterQuals + 1) pending toks of
          Tuple mbFn nextIdx ->
            let nextAcc = case mbFn of
                  Just fn -> acc { fns = Array.snoc acc.fns fn }
                  Nothing -> acc
            in go nextIdx emptyPending nextAcc toks
      else if isIdent "const" (tokAt idx toks) || isIdent "static" (tokAt idx toks) then
        case parseConstItem isPub (idx + 1) pending.exportName toks of
          Tuple mbConst nextIdx ->
            let nextAcc = case mbConst of
                  Just c -> acc { consts = Array.snoc acc.consts c }
                  Nothing -> acc
            in go nextIdx emptyPending nextAcc toks
      else if isIdent "struct" (tokAt idx toks) then
        case parseStructItem isPub (idx + 1) toks of
          Tuple mbStruct nextIdx ->
            let nextAcc = case mbStruct of
                  Just st -> acc
                    { structs = Map.insert st.name st acc.structs
                    , pubTypes = if isPub then Set.insert st.name acc.pubTypes else acc.pubTypes
                    , clonedTypes = if pending.hasClone then Set.insert st.name acc.clonedTypes else acc.clonedTypes
                    , consumedTypes = if pending.hasConsume then Set.insert st.name acc.consumedTypes else acc.consumedTypes
                    }
                  Nothing -> acc
            in go nextIdx emptyPending nextAcc toks
      else if isIdent "type" (tokAt idx toks) then
        let
          endIdx = skipItemEnd (idx + 1) toks
          nextAcc = case tokAt (idx + 1) toks of
            Just { kind: TokIdent _ name } ->
              let
                acc1 = acc
                  { pubTypes = if isPub then Set.insert name acc.pubTypes else acc.pubTypes
                  , consumedTypes = if pending.hasConsume then Set.insert name acc.consumedTypes else acc.consumedTypes
                  }
              in if isPunct "=" (tokAt (idx + 2) toks) then
                   let targetToks = Array.slice (idx + 3) (endIdx - 1) toks
                   in acc1 { typeAliases = Map.insert name (parseRustType targetToks) acc1.typeAliases }
                 else acc1
            _ -> acc
        in go endIdx emptyPending nextAcc toks
      else if isIdent "enum" (tokAt idx toks) || isIdent "trait" (tokAt idx toks) then
        let
          nextAcc = case tokAt (idx + 1) toks of
            Just { kind: TokIdent _ name } -> acc
              { pubTypes = if isPub then Set.insert name acc.pubTypes else acc.pubTypes
              , clonedTypes = if pending.hasClone then Set.insert name acc.clonedTypes else acc.clonedTypes
              , consumedTypes = if pending.hasConsume then Set.insert name acc.consumedTypes else acc.consumedTypes
              }
            _ -> acc
        in go (skipItemEnd (idx + 1) toks) emptyPending nextAcc toks
      else if isIdent "use" (tokAt idx toks) then
        let
          endIdx = skipItemEnd (idx + 1) toks
          exported = if isPub then extractUseNames (idx + 1) (endIdx - 1) toks else []
          aliases = extractUseAliases (idx + 1) (endIdx - 1) toks
          nextAcc = acc
            { pubTypes = foldl (\s n -> Set.insert n s) acc.pubTypes exported
            , consumedTypes =
                if pending.hasConsume then foldl (\s n -> Set.insert n s) acc.consumedTypes exported
                else acc.consumedTypes
            , typeAliases = foldl (\m (Tuple k v) -> Map.insert k v m) acc.typeAliases aliases
            }
        in go endIdx emptyPending nextAcc toks
      else if isIdent "impl" (tokAt idx toks) then
        let
          nextAcc = case extractImplCloneTarget (idx + 1) toks of
            Just target -> acc { clonedTypes = Set.insert target acc.clonedTypes }
            Nothing -> acc
        in go (skipItemEnd idx toks) emptyPending nextAcc toks
      else
        go (skipItemEnd idx toks) emptyPending acc toks

  extractImplCloneTarget idx toks =
    let
      afterGen = skipAngles idx toks
      goI k lastId = case tokAt k toks of
        Nothing -> Nothing
        Just { kind: TokIdent _ "for" } | lastId == "Clone" || lastId == "Copy" ->
          case tokAt (k + 1) toks of
            Just { kind: TokIdent _ target } -> Just target
            _ -> Nothing
        Just { kind: TokIdent _ n } -> goI (k + 1) n
        Just { kind: TokPunct "::" } -> goI (k + 1) lastId
        _ -> Nothing
    in goI afterGen ""

  scanFnQualifiers idx toks = goQ idx false
    where
    goQ k isA
      | isIdent "async" (tokAt k toks) = goQ (k + 1) true
      | isIdent "unsafe" (tokAt k toks) = goQ (k + 1) isA
      | isIdent "const" (tokAt k toks) && isNextFnish (k + 1) = goQ (k + 1) isA
      | isIdent "extern" (tokAt k toks) =
          case tokAt (k + 1) toks of
            Just { kind: TokStr _ } -> goQ (k + 2) isA
            _ -> goQ (k + 1) isA
      | otherwise = Tuple isA k
    isNextFnish k =
      isIdent "fn" (tokAt k toks)
        || isIdent "unsafe" (tokAt k toks)
        || isIdent "extern" (tokAt k toks)

  parseFnItem isPub isAsync idx pending toks = case tokAt idx toks of
    Just { kind: TokIdent raw clean } ->
      let
        genInfo = parseGenerics (idx + 1) toks
        afterGen = genInfo.afterIdx
      in if isPunct "(" (tokAt afterGen toks) then
        let
          closeParen = skipBalanced "(" ")" afterGen toks
          params = parseParams (afterGen + 1) (closeParen - 1) toks
          Tuple retTy afterRet =
            if isPunct "->" (tokAt closeParen toks) then
              let retEnd = findRetEnd (closeParen + 1) toks
              in Tuple (parseRustType (Array.slice (closeParen + 1) retEnd toks)) retEnd
            else
              Tuple RUnit closeParen
          endIdx = skipItemEnd afterRet toks
          psName = fromMaybe clean pending.exportName
        in Tuple
             (Just
               { isPub
               , isAsync
               , isConsume: pending.hasConsume
               , rustName: raw
               , psName
               , typeParams: genInfo.typeParams
               , hasLifetimeParams: genInfo.hasLifetimeParams
               , params
               , retTy
               })
             endIdx
      else
        Tuple Nothing (skipItemEnd idx toks)
    _ -> Tuple Nothing (skipItemEnd idx toks)

  parseGenerics idx toks
    | isPunct "<" (tokAt idx toks) =
        let
          closeA = skipBalanced "<" ">" idx toks
          chunks = splitTopLevelComma (Array.slice (idx + 1) (closeA - 1) toks)
          classify acc chunk = case Array.head (stripLeadingAttrs chunk) of
            Just { kind: TokLifetime _ } -> acc { hasLifetimeParams = true }
            Just { kind: TokIdent _ "const" } -> acc
            Just { kind: TokIdent _ name } -> acc { typeParams = Array.snoc acc.typeParams name }
            _ -> acc
          res = foldl classify { typeParams: [], hasLifetimeParams: false } chunks
        in { afterIdx: closeA, typeParams: res.typeParams, hasLifetimeParams: res.hasLifetimeParams }
    | otherwise = { afterIdx: idx, typeParams: [], hasLifetimeParams: false }

  findRetEnd idx toks = goR idx 0
    where
    n = Array.length toks
    goR k depth
      | k >= n = n
      | depth == 0 && (isPunct "{" (tokAt k toks) || isPunct ";" (tokAt k toks) || isIdent "where" (tokAt k toks)) = k
      | isPunct "<" (tokAt k toks) || isPunct "(" (tokAt k toks) || isPunct "[" (tokAt k toks) = goR (k + 1) (depth + 1)
      | isPunct ">" (tokAt k toks) || isPunct ")" (tokAt k toks) || isPunct "]" (tokAt k toks) = goR (k + 1) (max 0 (depth - 1))
      | otherwise = goR (k + 1) depth

  parseParams startIdx endIdx toks =
    let chunks = splitTopLevelComma (Array.slice startIdx endIdx toks)
    in Array.mapMaybe parseOneParam chunks
    where
    parseOneParam ts =
      let
        ts0 = stripLeadingAttrs ts
        ts1 = case Array.head ts0 of
          Just { kind: TokIdent _ "mut" } -> Array.drop 1 ts0
          _ -> ts0
      in case findTopLevelColon ts1 of
        Nothing -> Nothing
        Just colonIdx ->
          let
            patToks = Array.slice 0 colonIdx ts1
            tyToks = Array.drop (colonIdx + 1) ts1
            pName = case Array.last patToks of
              Just { kind: TokIdent _ n } -> n
              _ -> "_"
          in Just { name: pName, ty: parseRustType tyToks }

  parseConstItem isPub idx pending toks =
    let
      idx0 = if isIdent "mut" (tokAt idx toks) then idx + 1 else idx
    in case tokAt idx0 toks of
      Just { kind: TokIdent raw clean } | isPunct ":" (tokAt (idx0 + 1) toks) ->
        let
          eqIdx = findTopLevelEq (idx0 + 2) toks
          ty = parseRustType (Array.slice (idx0 + 2) eqIdx toks)
          endIdx = skipItemEnd eqIdx toks
          psName = fromMaybe clean pending
        in Tuple (Just { isPub, rustName: raw, psName, ty }) endIdx
      _ -> Tuple Nothing (skipItemEnd idx toks)

  findTopLevelEq idx toks = goE idx 0
    where
    n = Array.length toks
    goE k depth
      | k >= n = n
      | depth == 0 && (isPunct "=" (tokAt k toks) || isPunct ";" (tokAt k toks)) = k
      | isPunct "<" (tokAt k toks) || isPunct "(" (tokAt k toks) || isPunct "[" (tokAt k toks) = goE (k + 1) (depth + 1)
      | isPunct ">" (tokAt k toks) || isPunct ")" (tokAt k toks) || isPunct "]" (tokAt k toks) = goE (k + 1) (max 0 (depth - 1))
      | otherwise = goE (k + 1) depth

  parseStructItem isPub idx toks = case tokAt idx toks of
    Just { kind: TokIdent _ name } ->
      let
        afterGen = skipAngles (idx + 1) toks
        afterWhere = skipWhereClause afterGen toks
      in if isPunct "{" (tokAt afterWhere toks) then
        let
          closeBrace = skipBalanced "{" "}" afterWhere toks
          fields = parseStructFields (afterWhere + 1) (closeBrace - 1) toks
        in Tuple (Just { isPub, name, fields }) closeBrace
      else
        Tuple (Just { isPub, name, fields: [] }) (skipItemEnd afterWhere toks)
    _ -> Tuple Nothing (skipItemEnd idx toks)

  skipWhereClause idx toks =
    let
      n = Array.length toks
      goW k depth
        | k >= n = n
        | depth == 0 && (isPunct "{" (tokAt k toks) || isPunct ";" (tokAt k toks)) = k
        | isPunct "<" (tokAt k toks) || isPunct "(" (tokAt k toks) || isPunct "[" (tokAt k toks) = goW (k + 1) (depth + 1)
        | isPunct ">" (tokAt k toks) || isPunct ")" (tokAt k toks) || isPunct "]" (tokAt k toks) = goW (k + 1) (max 0 (depth - 1))
        | otherwise = goW (k + 1) depth
    in if isIdent "where" (tokAt idx toks) then goW (idx + 1) 0 else idx

  parseStructFields startIdx endIdx toks =
    let chunks = splitTopLevelComma (Array.slice startIdx endIdx toks)
    in Array.mapMaybe parseOneField chunks
    where
    parseOneField ts =
      let
        ts0 = stripLeadingAttrs ts
        Tuple _ afterV = skipVis 0 ts0
        ts1 = Array.drop afterV ts0
      in case findTopLevelColon ts1 of
        Nothing -> Nothing
        Just colonIdx -> case Array.head ts1 of
          Just { kind: TokIdent raw _ } ->
            Just { name: raw, ty: parseRustType (Array.drop (colonIdx + 1) ts1) }
          _ -> Nothing

  extractUseNames startIdx endIdx toks =
    let
      ts = Array.slice startIdx endIdx toks
      goU k acc = case Array.index ts k of
        Nothing -> acc
        Just { kind: TokIdent _ "as" } -> case Array.index ts (k + 1) of
          Just { kind: TokIdent _ alias } -> goU (k + 2) (Array.snoc acc alias)
          _ -> goU (k + 1) acc
        Just { kind: TokIdent _ name } ->
          case Array.index ts (k + 1) of
            Just { kind: TokPunct "::" } -> goU (k + 2) acc
            Just { kind: TokIdent _ "as" } -> goU (k + 1) acc
            _ -> if name == "self" || name == "super" || name == "crate" then goU (k + 1) acc
                 else goU (k + 1) (Array.snoc acc name)
        _ -> goU (k + 1) acc
    in goU 0 []

  extractUseAliases startIdx endIdx toks =
    let
      ts = Array.slice startIdx endIdx toks
      goA k acc = case Array.index ts k of
        Nothing -> acc
        Just { kind: TokIdent _ orig } ->
          case Tuple (Array.index ts (k + 1)) (Array.index ts (k + 2)) of
            Tuple (Just { kind: TokIdent _ "as" }) (Just { kind: TokIdent _ alias }) ->
              let resolved = parseRustType [ { kind: TokIdent orig orig, start: 0, end: 0 } ]
              in goA (k + 3) (Array.snoc acc (Tuple alias resolved))
            _ -> goA (k + 1) acc
        _ -> goA (k + 1) acc
    in goA 0 []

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
parseRustType rawTs =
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
                 RTuple (parseRustType aToks) (parseRustType bToks)
               _ -> RRaw (tokensToRaw ts)
           else RRaw (tokensToRaw ts)
    -- Unsized slice target [T] (only valid inside Box<[T]>, Rc<[T]>, Arc<[T]>, Cow<'_, [T]>, AsRef<[T]>)
    Just { kind: TokPunct "[" } ->
      let
        closeBr = skipBalanced "[" "]" 0 ts
        innerToks = Array.slice 1 (closeBr - 1) ts
      in if closeBr == Array.length ts && not (hasTopLevelSemi innerToks) then
           RUnsizedSlice (parseRustType innerToks)
         else RRaw (tokensToRaw ts)
    -- References: &str, &'a str, &mut T, &'a mut T, &[T], &mut [T], &RawString, &CancelToken, &Value, &T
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
               else RSlice (parseRustType innerToks)
          _ -> parseRustType afterRef
      in if refInfo.isMut then
        RMutRef target
      else case target of
        RStr -> RStr
        RSlice elem -> RSlice elem
        RRawString _ -> RRawString true
        RCancelToken _ -> RCancelToken true
        RValue _ -> RValue true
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
      else if lastSeg == "Fn" || lastSeg == "FnMut" || lastSeg == "FnOnce" then
        parseFnTraitArgs rest
      else
        RRaw (tokensToRaw xs)

  extractSingleAngleArg xs =
    if isPunct "<" (tokAt 0 xs) then
      let
        closeA = skipBalanced "<" ">" 0 xs
        chunks = splitTopLevelComma (Array.slice 1 (closeA - 1) xs)
      in map parseRustType (Array.head (Array.filter (not <<< isLifetimeChunk) chunks))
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
        in map parseRustType (Array.head chunks)
      _ -> Nothing

  isLifetimeChunk chunk = case Array.head chunk of
    Just { kind: TokLifetime _ } -> Array.length chunk == 1
    _ -> false

  parseFnTraitArgs xs =
    if isPunct "(" (tokAt 0 xs) then
      let
        closeP = skipBalanced "(" ")" 0 xs
        argChunks = splitTopLevelComma (Array.slice 1 (closeP - 1) xs)
        args = map parseRustType argChunks
        afterP = Array.drop closeP xs
        ret = if isPunct "->" (tokAt 0 afterP) then
                let retToks = takeUntilTopPlus (Array.drop 1 afterP)
                in parseRustType retToks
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
          in map parseRustType (Array.filter (not <<< isLifetimeChunk) chunks)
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
      "Value" -> RValue false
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

--------------------------------------------------------------------------------
-- PureScript ExprType Helpers (preserving TypeApp arguments!)
--------------------------------------------------------------------------------
