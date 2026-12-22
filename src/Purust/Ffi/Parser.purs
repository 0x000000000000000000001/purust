-- | Lightweight parser for top-level Rust items (`pub fn`, `pub const`, `pub struct`, type aliases) in idiomatic FFI files.
module Purust.Ffi.Parser
  ( module TypeParserExport
  , RustParam
  , RustFn
  , RustConst
  , RustStruct
  , ParsedRustFile
  , parseRustFile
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
import Purust.Ffi.TypeParser (RustTy(..), parseRustType, tokensToRaw) as TypeParserExport
import Purust.Ffi.TypeParser
  ( RustTy(..)
  , findTopLevelColon
  , isIdent
  , isPunct
  , parseRustTypeWith
  , skipBalanced
  , splitTopLevelComma
  , stripLeadingAttrs
  , tokAt
  )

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
  , typeParams :: Array String
  , fields :: Array RustParam
  }

type ParsedRustFile =
  { fns :: Array RustFn
  , consts :: Array RustConst
  , structs :: Map String RustStruct
  , pubTypes :: Set String
  , pubTypeParams :: Map String (Array String)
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

useRootCrate :: Array Token -> Maybe String
useRootCrate ts = case Array.head ts of
  Just { kind: TokPunct "::" } -> case Array.index ts 1 of
    Just { kind: TokIdent _ name } -> Just name
    _ -> Nothing
  Just { kind: TokIdent _ name } -> Just name
  _ -> Nothing

extractUseNames :: Int -> Int -> Array Token -> Array String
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

detectBareJsonValueUse :: Array Token -> Boolean
detectBareJsonValueUse toks =
  let
    res = scan 0 { json: false, core: false }
  in res.json && not res.core
  where
  n = Array.length toks
  scan idx acc
    | idx >= n = acc
    | isPunct "#" (tokAt idx toks) =
        if isPunct "!" (tokAt (idx + 1) toks) && isPunct "[" (tokAt (idx + 2) toks) then
          scan (skipBalanced "[" "]" (idx + 2) toks) acc
        else if isPunct "[" (tokAt (idx + 1) toks) then
          scan (skipBalanced "[" "]" (idx + 1) toks) acc
        else scan (idx + 1) acc
    | otherwise =
        let Tuple _ afterVis = skipVis idx toks
        in if isIdent "use" (tokAt afterVis toks) then
          let
            endIdx = skipItemEnd (afterVis + 1) toks
            ts = Array.slice (afterVis + 1) (endIdx - 1) toks
            names = extractUseNames (afterVis + 1) (endIdx - 1) toks
            hasWildcard = Array.any (\t -> t.kind == TokPunct "*") ts
            nextAcc = case useRootCrate ts of
              Just "serde_json" ->
                if Array.elem "Value" names then acc { json = true } else acc
              Just "purust_core" ->
                if Array.elem "Value" names || hasWildcard then acc { core = true } else acc
              _ -> acc
          in scan endIdx nextAcc
        else
          scan (skipItemEnd afterVis toks) acc

parseRustFile :: String -> ParsedRustFile
parseRustFile src =
  let
    toks = tokenize src
    bareValueIsJson = detectBareJsonValueUse toks
    normalizeValueStrings = String.contains (Pattern "::String(") src && not (String.contains (Pattern "::SharedString(") src)
  in go bareValueIsJson 0 emptyPending
       { fns: [], consts: [], structs: Map.empty, pubTypes: Set.empty, pubTypeParams: Map.empty
       , clonedTypes: Set.empty, consumedTypes: Set.empty, typeAliases: Map.empty, stripSpans: []
       , normalizeValueStrings
       }
       toks
  where
  go bareValueIsJson idx pending acc toks = case tokAt idx toks of
    Nothing -> acc
    Just tok -> case tok.kind of
      TokExportDirective name ->
        go bareValueIsJson (idx + 1) (pending { exportName = Just name }) acc toks
      TokConsumeDirective ->
        go bareValueIsJson (idx + 1) (pending { hasConsume = true }) acc toks
      -- Inner attribute #![...] or outer attribute #[...]
      TokPunct "#" ->
        if isPunct "!" (tokAt (idx + 1) toks) && isPunct "[" (tokAt (idx + 2) toks) then
          go bareValueIsJson (skipBalanced "[" "]" (idx + 2) toks) pending acc toks
        else if isPunct "[" (tokAt (idx + 1) toks) then
          let endIdx = skipBalanced "[" "]" (idx + 1) toks
          in case extractPurustExportAttr idx endIdx toks of
            Just { name, span } ->
              go bareValueIsJson endIdx (pending { exportName = Just name }) (acc { stripSpans = Array.snoc acc.stripSpans span }) toks
            Nothing ->
              let nextPending = if attrDerivesCloneOrCopy idx endIdx toks then pending { hasClone = true } else pending
              in go bareValueIsJson endIdx nextPending acc toks
        else
          go bareValueIsJson (idx + 1) emptyPending acc toks
      _ ->
        let Tuple isPub afterVis = skipVis idx toks
        in parseTopItem bareValueIsJson isPub afterVis pending acc toks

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

  parseTopItem bareValueIsJson isPub idx pending acc toks =
    let
      Tuple isAsync afterQuals = scanFnQualifiers idx toks
      parseTy = parseRustTypeWith bareValueIsJson
    in
      if isIdent "fn" (tokAt afterQuals toks) then
        case parseFnItem parseTy isPub isAsync (afterQuals + 1) pending toks of
          Tuple mbFn nextIdx ->
            let nextAcc = case mbFn of
                  Just fn -> acc { fns = Array.snoc acc.fns fn }
                  Nothing -> acc
            in go bareValueIsJson nextIdx emptyPending nextAcc toks
      else if isIdent "const" (tokAt idx toks) || isIdent "static" (tokAt idx toks) then
        case parseConstItem parseTy isPub (idx + 1) pending.exportName toks of
          Tuple mbConst nextIdx ->
            let nextAcc = case mbConst of
                  Just c -> acc { consts = Array.snoc acc.consts c }
                  Nothing -> acc
            in go bareValueIsJson nextIdx emptyPending nextAcc toks
      else if isIdent "struct" (tokAt idx toks) then
        case parseStructItem parseTy isPub (idx + 1) toks of
          Tuple mbStruct nextIdx ->
            let nextAcc = case mbStruct of
                  Just st -> acc
                    { structs = Map.insert st.name st acc.structs
                    , pubTypes = if isPub then Set.insert st.name acc.pubTypes else acc.pubTypes
                    , pubTypeParams =
                        if isPub && not (Array.null st.typeParams) then
                          Map.insert st.name st.typeParams acc.pubTypeParams
                        else acc.pubTypeParams
                    , clonedTypes = if pending.hasClone then Set.insert st.name acc.clonedTypes else acc.clonedTypes
                    , consumedTypes = if pending.hasConsume then Set.insert st.name acc.consumedTypes else acc.consumedTypes
                    }
                  Nothing -> acc
            in go bareValueIsJson nextIdx emptyPending nextAcc toks
      else if isIdent "type" (tokAt idx toks) then
        let
          endIdx = skipItemEnd (idx + 1) toks
          nextAcc = case tokAt (idx + 1) toks of
            Just { kind: TokIdent _ name } ->
              let
                genInfo = parseGenerics (idx + 2) toks
                acc1 = acc
                  { pubTypes = if isPub then Set.insert name acc.pubTypes else acc.pubTypes
                  , pubTypeParams =
                      if isPub && not (Array.null genInfo.typeParams) then
                        Map.insert name genInfo.typeParams acc.pubTypeParams
                      else acc.pubTypeParams
                  , consumedTypes = if pending.hasConsume then Set.insert name acc.consumedTypes else acc.consumedTypes
                  }
              in if Array.null genInfo.typeParams && isPunct "=" (tokAt genInfo.afterIdx toks) then
                   let targetToks = Array.slice (genInfo.afterIdx + 1) (endIdx - 1) toks
                   in acc1 { typeAliases = Map.insert name (parseTy targetToks) acc1.typeAliases }
                 else acc1
            _ -> acc
        in go bareValueIsJson endIdx emptyPending nextAcc toks
      else if isIdent "enum" (tokAt idx toks) || isIdent "trait" (tokAt idx toks) then
        let
          nextAcc = case tokAt (idx + 1) toks of
            Just { kind: TokIdent _ name } ->
              let genInfo = parseGenerics (idx + 2) toks
              in acc
                { pubTypes = if isPub then Set.insert name acc.pubTypes else acc.pubTypes
                , pubTypeParams =
                    if isPub && not (Array.null genInfo.typeParams) then
                      Map.insert name genInfo.typeParams acc.pubTypeParams
                    else acc.pubTypeParams
                , clonedTypes = if pending.hasClone then Set.insert name acc.clonedTypes else acc.clonedTypes
                , consumedTypes = if pending.hasConsume then Set.insert name acc.consumedTypes else acc.consumedTypes
                }
            _ -> acc
        in go bareValueIsJson (skipItemEnd (idx + 1) toks) emptyPending nextAcc toks
      else if isIdent "use" (tokAt idx toks) then
        let
          endIdx = skipItemEnd (idx + 1) toks
          exported = if isPub then extractUseNames (idx + 1) (endIdx - 1) toks else []
          aliases = extractUseAliases parseTy (idx + 1) (endIdx - 1) toks
          nextAcc = acc
            { pubTypes = foldl (\s n -> Set.insert n s) acc.pubTypes exported
            , consumedTypes =
                if pending.hasConsume then foldl (\s n -> Set.insert n s) acc.consumedTypes exported
                else acc.consumedTypes
            , typeAliases = foldl (\m (Tuple k v) -> Map.insert k v m) acc.typeAliases aliases
            }
        in go bareValueIsJson endIdx emptyPending nextAcc toks
      else if isIdent "impl" (tokAt idx toks) then
        let
          nextAcc = case extractImplCloneTarget (idx + 1) toks of
            Just target -> acc { clonedTypes = Set.insert target acc.clonedTypes }
            Nothing -> acc
        in go bareValueIsJson (skipItemEnd idx toks) emptyPending nextAcc toks
      else
        go bareValueIsJson (skipItemEnd idx toks) emptyPending acc toks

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

  parseFnItem parseTy isPub isAsync idx pending toks = case tokAt idx toks of
    Just { kind: TokIdent raw clean } ->
      let
        genInfo = parseGenerics (idx + 1) toks
        afterGen = genInfo.afterIdx
      in if isPunct "(" (tokAt afterGen toks) then
        let
          closeParen = skipBalanced "(" ")" afterGen toks
          params = parseParams parseTy (afterGen + 1) (closeParen - 1) toks
          Tuple retTy afterRet =
            if isPunct "->" (tokAt closeParen toks) then
              let retEnd = findRetEnd (closeParen + 1) toks
              in Tuple (parseTy (Array.slice (closeParen + 1) retEnd toks)) retEnd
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

  parseParams parseTy startIdx endIdx toks =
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
          in Just { name: pName, ty: parseTy tyToks }

  parseConstItem parseTy isPub idx pending toks =
    let
      idx0 = if isIdent "mut" (tokAt idx toks) then idx + 1 else idx
    in case tokAt idx0 toks of
      Just { kind: TokIdent raw clean } | isPunct ":" (tokAt (idx0 + 1) toks) ->
        let
          eqIdx = findTopLevelEq (idx0 + 2) toks
          ty = parseTy (Array.slice (idx0 + 2) eqIdx toks)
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

  parseStructItem parseTy isPub idx toks = case tokAt idx toks of
    Just { kind: TokIdent _ name } ->
      let
        genInfo = parseGenerics (idx + 1) toks
        afterWhere = skipWhereClause genInfo.afterIdx toks
      in if isPunct "{" (tokAt afterWhere toks) then
        let
          closeBrace = skipBalanced "{" "}" afterWhere toks
          fields = parseStructFields parseTy (afterWhere + 1) (closeBrace - 1) toks
        in Tuple (Just { isPub, name, typeParams: genInfo.typeParams, fields }) closeBrace
      else
        Tuple (Just { isPub, name, typeParams: genInfo.typeParams, fields: [] }) (skipItemEnd afterWhere toks)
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

  parseStructFields parseTy startIdx endIdx toks =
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
            Just { name: raw, ty: parseTy (Array.drop (colonIdx + 1) ts1) }
          _ -> Nothing

  extractUseAliases parseTy startIdx endIdx toks =
    let
      ts = Array.slice startIdx endIdx toks
      rootCrate = useRootCrate ts
      goA k acc = case Array.index ts k of
        Nothing -> acc
        Just { kind: TokIdent _ orig } ->
          case Tuple (Array.index ts (k + 1)) (Array.index ts (k + 2)) of
            Tuple (Just { kind: TokIdent _ "as" }) (Just { kind: TokIdent _ alias }) ->
              let
                resolved =
                  if orig == "Value" && rootCrate == Just "serde_json" then RJsonValue false
                  else if orig == "Value" && rootCrate == Just "purust_core" then RValue false
                  else parseTy [ { kind: TokIdent orig orig, start: 0, end: 0 } ]
              in goA (k + 3) (Array.snoc acc (Tuple alias resolved))
            _ -> goA (k + 1) acc
        _ -> goA (k + 1) acc
    in goA 0 []
