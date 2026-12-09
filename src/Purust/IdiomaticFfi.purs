module Purust.IdiomaticFfi
  ( IdiomaticFfiConfig
  , AdaptedFfi
  , adaptFfi
  ) where

import Prelude

import Data.Array as Array
import Data.Foldable (foldl)
import Data.List (List(..))
import Data.List as List
import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe, isJust)
import Data.Set (Set)
import Data.Set as Set
import Data.String as String
import Data.String.CodeUnits as SCU
import Data.String.Pattern (Pattern(..), Replacement(..))
import Data.Tuple (Tuple(..))
import PureScript.Backend.Optimizer.CoreFn (ExprType(..), Ident(..))
import Purust.CodeGen (codegenExprTypeWithValueEnums, extractAllArgTypes, extractFinalRetType, recordFieldIdent, recordStructName, sanitizeIdent)
import Purust.DataLayout (ValueEnums, isForeignHandle, isValueEnum)

type IdiomaticFfiConfig =
  { modName :: String
  , modPrefix :: String
  , threaded :: Boolean
  , valueEnums :: ValueEnums
  , fieldRenames :: Map String String
  , knownRecordShapes :: Set String
  , foreignDataNames :: Array String
  }

type AdaptedFfi =
  { isIdiomatic :: Boolean
  , code :: String
  , handledForeigns :: Set String
  }

--------------------------------------------------------------------------------
-- Rust Lexer
--------------------------------------------------------------------------------

data TokKind
  = TokIdent String String -- raw (e.g. "r#match"), clean (e.g. "match")
  | TokStr String          -- decoded string contents (for #[purust_export("...")])
  | TokLifetime String     -- e.g. "'static"
  | TokChar
  | TokPunct String
  | TokExportDirective String
  | TokOther

derive instance eqTokKind :: Eq TokKind

type Token =
  { kind :: TokKind
  , start :: Int
  , end :: Int
  }

isIdentStart :: Char -> Boolean
isIdentStart c =
  (c >= 'a' && c <= 'z')
    || (c >= 'A' && c <= 'Z')
    || c == '_'

isIdentCont :: Char -> Boolean
isIdentCont c = isIdentStart c || (c >= '0' && c <= '9')

isWs :: Char -> Boolean
isWs c = c == ' ' || c == '\t' || c == '\n' || c == '\r'

sliceAt :: Int -> Int -> String -> String
sliceAt = SCU.slice

tokenize :: String -> Array Token
tokenize src = Array.fromFoldable (List.reverse (go 0 Nil))
  where
  chars = SCU.toCharArray src
  len = Array.length chars
  charAt idx = Array.index chars idx
  startsWithAt pat idx = sliceAt idx (idx + SCU.length pat) src == pat

  go i acc
    | i >= len = acc
    | otherwise = case charAt i of
        Nothing -> acc
        Just c
          | isWs c -> go (i + 1) acc
          -- Line comment (and // purust:export <name> directive)
          | c == '/' && charAt (i + 1) == Just '/' ->
              let
                end = skipToNewline (i + 2)
                body = String.trim (sliceAt (i + 2) end src)
              in case String.stripPrefix (Pattern "purust:export ") body of
                Just exported ->
                  let name = String.trim exported
                  in if String.null name then go end acc
                     else go end (Cons { kind: TokExportDirective name, start: i, end } acc)
                Nothing -> go end acc
          -- Nested block comment
          | c == '/' && charAt (i + 1) == Just '*' ->
              go (skipBlockComment (i + 2) 1) acc
          -- Raw string r"..." / r#"..."#
          | c == 'r' && isRawStringStart (i + 1) ->
              let end = skipRawString (i + 1)
              in go end (Cons { kind: TokStr "", start: i, end } acc)
          -- Raw byte / c string br#"..."# / cr#"..."#
          | (c == 'b' || c == 'c') && charAt (i + 1) == Just 'r' && isRawStringStart (i + 2) ->
              let end = skipRawString (i + 2)
              in go end (Cons { kind: TokStr "", start: i, end } acc)
          -- Byte / c string b"..." / c"..."
          | (c == 'b' || c == 'c') && charAt (i + 1) == Just '"' ->
              let Tuple end _ = skipQuoted (i + 2) '"'
              in go end (Cons { kind: TokStr "", start: i, end } acc)
          -- Byte char b'...'
          | c == 'b' && charAt (i + 1) == Just '\'' ->
              let Tuple end _ = skipQuoted (i + 2) '\''
              in go end (Cons { kind: TokChar, start: i, end } acc)
          -- Raw identifier r#ident
          | c == 'r' && charAt (i + 1) == Just '#' && maybeIdentStart (charAt (i + 2)) ->
              let
                end = skipIdent (i + 2)
                clean = sliceAt (i + 2) end src
              in go end (Cons { kind: TokIdent ("r#" <> clean) clean, start: i, end } acc)
          -- Normal string "..."
          | c == '"' ->
              let Tuple end content = skipQuoted (i + 1) '"'
              in go end (Cons { kind: TokStr content, start: i, end } acc)
          -- Char literal vs lifetime
          | c == '\'' ->
              case scanCharOrLifetime i of
                Tuple end kind -> go end (Cons { kind, start: i, end } acc)
          -- Identifier
          | isIdentStart c ->
              let
                end = skipIdent (i + 1)
                ident = sliceAt i end src
              in go end (Cons { kind: TokIdent ident ident, start: i, end } acc)
          -- Number literal
          | c >= '0' && c <= '9' ->
              let end = skipNumber (i + 1)
              in go end (Cons { kind: TokOther, start: i, end } acc)
          -- Two-char punctuation
          | startsWithAt "::" i -> go (i + 2) (Cons { kind: TokPunct "::", start: i, end: i + 2 } acc)
          | startsWithAt "->" i -> go (i + 2) (Cons { kind: TokPunct "->", start: i, end: i + 2 } acc)
          | startsWithAt "=>" i -> go (i + 2) (Cons { kind: TokPunct "=>", start: i, end: i + 2 } acc)
          | startsWithAt ".." i -> go (i + 2) (Cons { kind: TokPunct "..", start: i, end: i + 2 } acc)
          | otherwise ->
              go (i + 1) (Cons { kind: TokPunct (SCU.singleton c), start: i, end: i + 1 } acc)

  maybeIdentStart (Just ch) = isIdentStart ch
  maybeIdentStart Nothing = false

  skipToNewline idx
    | idx >= len = len
    | charAt idx == Just '\n' = idx + 1
    | otherwise = skipToNewline (idx + 1)

  skipBlockComment idx depth
    | idx >= len || depth <= 0 = idx
    | charAt idx == Just '/' && charAt (idx + 1) == Just '*' = skipBlockComment (idx + 2) (depth + 1)
    | charAt idx == Just '*' && charAt (idx + 1) == Just '/' = skipBlockComment (idx + 2) (depth - 1)
    | otherwise = skipBlockComment (idx + 1) depth

  isRawStringStart idx = goHash idx
    where
    goHash k = case charAt k of
      Just '#' -> goHash (k + 1)
      Just '"' -> true
      _ -> false

  skipRawString idx =
    let
      hashes = countHashes idx 0
      start = idx + hashes + 1
    in findRawEnd start hashes
    where
    countHashes k n = case charAt k of
      Just '#' -> countHashes (k + 1) (n + 1)
      _ -> n
    hasClosingHashes k remaining
      | remaining <= 0 = true
      | charAt k == Just '#' = hasClosingHashes (k + 1) (remaining - 1)
      | otherwise = false
    findRawEnd k hashes
      | k >= len = len
      | charAt k == Just '"' && hasClosingHashes (k + 1) hashes = k + 1 + hashes
      | otherwise = findRawEnd (k + 1) hashes

  skipQuoted idx quote = goQ idx Nil
    where
    finish k acc = Tuple k (SCU.fromCharArray (Array.fromFoldable (List.reverse acc)))
    goQ k acc
      | k >= len = finish len acc
      | otherwise = case charAt k of
          Nothing -> finish len acc
          Just '\\' -> case charAt (k + 1) of
            Just esc -> goQ (k + 2) (Cons esc acc)
            Nothing -> finish len acc
          Just ch | ch == quote -> finish (k + 1) acc
          Just ch -> goQ (k + 1) (Cons ch acc)

  scanCharOrLifetime idx =
    case charAt (idx + 1) of
      Just '\\' ->
        let Tuple end _ = skipQuoted (idx + 1) '\''
        in Tuple end TokChar
      Just ch | isIdentStart ch ->
        if charAt (idx + 2) == Just '\'' then
          Tuple (idx + 3) TokChar
        else
          let end = skipIdent (idx + 2)
          in Tuple end (TokLifetime (sliceAt idx end src))
      Just _ ->
        if charAt (idx + 2) == Just '\'' then Tuple (idx + 3) TokChar
        else Tuple (idx + 1) (TokPunct "'")
      Nothing -> Tuple (idx + 1) (TokPunct "'")

  skipIdent idx = case charAt idx of
    Just c | isIdentCont c -> skipIdent (idx + 1)
    _ -> idx

  skipNumber idx = case charAt idx of
    Just c | (c >= '0' && c <= '9') || (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z') || c == '_' ->
      skipNumber (idx + 1)
    _ -> idx

--------------------------------------------------------------------------------
-- Rust Type AST & Top-level Item Parser
--------------------------------------------------------------------------------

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
  | RFuture RustTy
  | RImplFn { args :: Array RustTy, ret :: RustTy }
  | RFuncN { arity :: Int, args :: Array RustTy, ret :: RustTy }
  | RSmartPtr { kind :: String, inner :: RustTy }
  | RRef RustTy
  | RNamed String (Array RustTy)
  | RRaw String

type RustParam = { name :: String, ty :: RustTy }

type RustFn =
  { isPub :: Boolean
  , isAsync :: Boolean
  , rustName :: String
  , psName :: String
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
  , typeAliases :: Map String RustTy
  , stripSpans :: Array { start :: Int, end :: Int }
  }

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
  let toks = tokenize src
  in go 0 Nothing { fns: [], consts: [], structs: Map.empty, pubTypes: Set.empty, typeAliases: Map.empty, stripSpans: [] } toks
  where
  go idx pending acc toks = case tokAt idx toks of
    Nothing -> acc
    Just tok -> case tok.kind of
      TokExportDirective name ->
        go (idx + 1) (Just name) acc toks
      -- Inner attribute #![...] or outer attribute #[...]
      TokPunct "#" ->
        if isPunct "!" (tokAt (idx + 1) toks) && isPunct "[" (tokAt (idx + 2) toks) then
          go (skipBalanced "[" "]" (idx + 2) toks) pending acc toks
        else if isPunct "[" (tokAt (idx + 1) toks) then
          let endIdx = skipBalanced "[" "]" (idx + 1) toks
          in case extractPurustExportAttr idx endIdx toks of
            Just { name, span } ->
              go endIdx (Just name) (acc { stripSpans = Array.snoc acc.stripSpans span }) toks
            Nothing ->
              go endIdx pending acc toks
        else
          go (idx + 1) Nothing acc toks
      _ ->
        let Tuple isPub afterVis = skipVis idx toks
        in parseTopItem isPub afterVis pending acc toks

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
            in go nextIdx Nothing nextAcc toks
      else if isIdent "const" (tokAt idx toks) || isIdent "static" (tokAt idx toks) then
        case parseConstItem isPub (idx + 1) pending toks of
          Tuple mbConst nextIdx ->
            let nextAcc = case mbConst of
                  Just c -> acc { consts = Array.snoc acc.consts c }
                  Nothing -> acc
            in go nextIdx Nothing nextAcc toks
      else if isIdent "struct" (tokAt idx toks) then
        case parseStructItem isPub (idx + 1) toks of
          Tuple mbStruct nextIdx ->
            let nextAcc = case mbStruct of
                  Just st -> acc
                    { structs = Map.insert st.name st acc.structs
                    , pubTypes = if isPub then Set.insert st.name acc.pubTypes else acc.pubTypes
                    }
                  Nothing -> acc
            in go nextIdx Nothing nextAcc toks
      else if isIdent "type" (tokAt idx toks) then
        let
          endIdx = skipItemEnd (idx + 1) toks
          nextAcc = case tokAt (idx + 1) toks of
            Just { kind: TokIdent _ name } ->
              let
                acc1 = if isPub then acc { pubTypes = Set.insert name acc.pubTypes } else acc
              in if isPunct "=" (tokAt (idx + 2) toks) then
                   let targetToks = Array.slice (idx + 3) (endIdx - 1) toks
                   in acc1 { typeAliases = Map.insert name (parseRustType targetToks) acc1.typeAliases }
                 else acc1
            _ -> acc
        in go endIdx Nothing nextAcc toks
      else if isIdent "enum" (tokAt idx toks) || isIdent "trait" (tokAt idx toks) then
        let
          nextAcc = case tokAt (idx + 1) toks of
            Just { kind: TokIdent _ name } | isPub -> acc { pubTypes = Set.insert name acc.pubTypes }
            _ -> acc
        in go (skipItemEnd (idx + 1) toks) Nothing nextAcc toks
      else if isIdent "use" (tokAt idx toks) then
        let
          endIdx = skipItemEnd (idx + 1) toks
          exported = if isPub then extractUseNames (idx + 1) (endIdx - 1) toks else []
          aliases = extractUseAliases (idx + 1) (endIdx - 1) toks
          nextAcc = acc
            { pubTypes = foldl (\s n -> Set.insert n s) acc.pubTypes exported
            , typeAliases = foldl (\m (Tuple k v) -> Map.insert k v m) acc.typeAliases aliases
            }
        in go endIdx Nothing nextAcc toks
      else
        go (skipItemEnd idx toks) Nothing acc toks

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
        afterGen = skipAngles (idx + 1) toks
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
          psName = fromMaybe clean pending
        in Tuple (Just { isPub, isAsync, rustName: raw, psName, params, retTy }) endIdx
      else
        Tuple Nothing (skipItemEnd idx toks)
    _ -> Tuple Nothing (skipItemEnd idx toks)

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
    -- () unit
    Just { kind: TokPunct "(" } ->
      if Array.length ts == 2 && isPunct ")" (tokAt 1 ts) then RUnit
      else RRaw (tokensToRaw ts)
    -- References: &str, &'a str, &[T], &RawString, &CancelToken, &Value, &T
    Just { kind: TokPunct "&" } ->
      let
        afterRef = dropRefPrefix (Array.drop 1 ts)
      in case Array.head afterRef of
        Just { kind: TokIdent _ "str" } -> RStr
        Just { kind: TokPunct "[" } ->
          let closeBr = skipBalanced "[" "]" 0 afterRef
          in RSlice (parseRustType (Array.slice 1 (closeBr - 1) afterRef))
        _ -> case parseRustType afterRef of
          RRawString _ -> RRawString true
          RCancelToken _ -> RCancelToken true
          RValue _ -> RValue true
          other -> RRef other
    -- impl Future<Output = T> / impl Fn(...) -> R
    Just { kind: TokIdent _ "impl" } ->
      parseTraitObject (Array.drop 1 ts)
    -- dyn ...
    Just { kind: TokIdent _ "dyn" } ->
      parseTraitObject (Array.drop 1 ts)
    _ ->
      parsePathType ts
  where
  dropRefPrefix xs = case Array.head xs of
    Just { kind: TokLifetime _ } -> dropRefPrefix (Array.drop 1 xs)
    Just { kind: TokIdent _ "mut" } -> dropRefPrefix (Array.drop 1 xs)
    _ -> xs

  parseTraitObject xs =
    let
      Tuple segs rest = collectPath xs
      lastSeg = fromMaybe "" (Array.last segs)
    in
      if lastSeg == "Future" then
        case extractFutureOutput rest of
          Just outTy -> RFuture outTy
          Nothing -> RRaw (tokensToRaw xs)
      else if lastSeg == "Fn" || lastSeg == "FnMut" || lastSeg == "FnOnce" then
        parseFnTraitArgs rest
      else
        RRaw (tokensToRaw xs)

  extractFutureOutput xs =
    if isPunct "<" (tokAt 0 xs) then
      let
        closeA = skipBalanced "<" ">" 0 xs
        inner = Array.slice 1 (closeA - 1) xs
      in findOutputEq inner
    else Nothing
    where
    findOutputEq ys = case Array.findIndex (\t -> t.kind == TokIdent "Output" "Output") ys of
      Just idx | isPunct "=" (tokAt (idx + 1) ys) ->
        let chunks = splitTopLevelComma (Array.drop (idx + 2) ys)
        in map parseRustType (Array.head chunks)
      _ -> Nothing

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
          let closeA = skipBalanced "<" ">" 0 rest
          in map parseRustType (splitTopLevelComma (Array.slice 1 (closeA - 1) rest))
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

peelForAll :: ExprType -> ExprType
peelForAll = case _ of
  ForAll _ t -> peelForAll t
  t -> t

asAdt :: ExprType -> Maybe { name :: String, fqn :: Array String, args :: Array ExprType }
asAdt ty = go ty []
  where
  go t acc = case t of
    ForAll _ inner -> go inner acc
    TypeApp fn args -> go fn (args <> acc)
    ADT name fqn args -> Just { name, fqn, args: args <> acc }
    _ -> Nothing

adtModAndName :: { name :: String, fqn :: Array String, args :: Array ExprType } -> Tuple String String
adtModAndName adt =
  let
    modName = String.replaceAll (Pattern ".") (Replacement "_") (String.joinWith "_" (Array.dropEnd 1 adt.fqn))
    actualName = fromMaybe adt.name (Array.last adt.fqn)
  in Tuple modName actualName

asEffect :: ExprType -> Maybe ExprType
asEffect ty = case asAdt ty of
  Just adt -> case adtModAndName adt of
    Tuple "Effect" "Effect" -> Array.head adt.args
    _ -> Nothing
  Nothing -> Nothing

asEffectFnAff :: ExprType -> Maybe ExprType
asEffectFnAff ty = case asAdt ty of
  Just adt -> case adtModAndName adt of
    Tuple "Effect_Aff_Compat" "EffectFnAff" -> Array.head adt.args
    _ -> Nothing
  Nothing -> Nothing

asUncurriedEffectFn :: ExprType -> Maybe { arity :: Int, args :: Array ExprType, ret :: ExprType }
asUncurriedEffectFn ty = case asAdt ty of
  Just adt -> case adtModAndName adt of
    Tuple "Effect_Uncurried" name -> case parseSmallArity "EffectFn" name of
      Just arity | Array.length adt.args == arity + 1 ->
        Just { arity, args: Array.take arity adt.args, ret: fromMaybe Any (Array.last adt.args) }
      _ -> Nothing
    _ -> Nothing
  Nothing -> Nothing

asUncurriedPureFn :: ExprType -> Maybe { arity :: Int, args :: Array ExprType, ret :: ExprType }
asUncurriedPureFn ty = case asAdt ty of
  Just adt -> case adtModAndName adt of
    Tuple "Data_Function_Uncurried" name -> case parseSmallArity "Fn" name of
      Just arity | Array.length adt.args == arity + 1 ->
        Just { arity, args: Array.take arity adt.args, ret: fromMaybe Any (Array.last adt.args) }
      _ -> Nothing
    _ -> Nothing
  Nothing -> Nothing

parseSmallArity :: String -> String -> Maybe Int
parseSmallArity prefix name = case String.stripPrefix (Pattern prefix) name of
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

asMaybe :: ExprType -> Maybe ExprType
asMaybe ty = case asAdt ty of
  Just adt -> case adtModAndName adt of
    Tuple "Data_Maybe" "Maybe" -> Just (fromMaybe Any (Array.head adt.args))
    _ -> Nothing
  Nothing -> Nothing

asNullable :: ExprType -> Maybe ExprType
asNullable ty = case asAdt ty of
  Just adt -> case adtModAndName adt of
    Tuple "Data_Nullable" "Nullable" -> Just (fromMaybe Any (Array.head adt.args))
    _ -> Nothing
  Nothing -> Nothing

asEither :: ExprType -> Maybe { left :: ExprType, right :: ExprType }
asEither ty = case asAdt ty of
  Just adt -> case adtModAndName adt of
    Tuple "Data_Either" "Either" ->
      Just
        { left: fromMaybe Any (Array.index adt.args 0)
        , right: fromMaybe Any (Array.index adt.args 1)
        }
    _ -> Nothing
  Nothing -> Nothing

asArrayElem :: ExprType -> Maybe ExprType
asArrayElem ty = case peelForAll ty of
  Array elem -> Just elem
  other -> case asAdt other of
    Just adt -> case adtModAndName adt of
      Tuple "Prim" "Array" -> Array.head adt.args
      _ -> Nothing
    Nothing -> Nothing

asClosedRecord :: ExprType -> Maybe (Array (Tuple String ExprType))
asClosedRecord ty = case peelForAll ty of
  Record (Row fields Nothing) -> Just (dedupeRowFields fields)
  other -> case asAdt other of
    Just adt -> case adtModAndName adt of
      Tuple "Prim" "Record" -> case Array.head adt.args of
        Just (Row fields Nothing) -> Just (dedupeRowFields fields)
        _ -> Nothing
      _ -> Nothing
    Nothing -> Nothing
  where
  dedupeRowFields fs =
    let
      step acc (Tuple k v) =
        if Array.any (\(Tuple k' _) -> k' == k) acc then acc else Array.snoc acc (Tuple k v)
    in foldl step [] fs

--------------------------------------------------------------------------------
-- Field Name Matching (exact camelCase OR unambiguous snake_case)
--------------------------------------------------------------------------------

toSnakeCase :: String -> String
toSnakeCase s = String.joinWith "" $ Array.mapWithIndex (\i c ->
  let lower = String.toLower (SCU.singleton c)
  in if c >= 'A' && c <= 'Z' && i > 0 then "_" <> lower else lower
) (SCU.toCharArray s)

stripRawPrefix :: String -> String
stripRawPrefix s = fromMaybe s (String.stripPrefix (Pattern "r#") s)

matchStructFields
  :: Array (Tuple String ExprType)
  -> Array RustParam
  -> Maybe (Array { psName :: String, psTy :: ExprType, rustField :: String, rustTy :: RustTy })
matchStructFields psFields rustFields
  | Array.length psFields /= Array.length rustFields = Nothing
  | otherwise =
      let
        matchOne (Tuple psName psTy) =
          let
            exact = Array.filter (\rf -> stripRawPrefix rf.name == psName) rustFields
            snake = toSnakeCase psName
            bySnake = Array.filter (\rf -> stripRawPrefix rf.name == snake) rustFields
          in case exact of
            [rf] -> Just { psName, psTy, rustField: rf.name, rustTy: rf.ty }
            _ -> case bySnake of
              [rf] -> Just { psName, psTy, rustField: rf.name, rustTy: rf.ty }
              _ -> Nothing
        matched = Array.mapMaybe matchOne psFields
        uniqueRust = Set.size (Set.fromFoldable (map _.rustField matched))
      in if Array.length matched == Array.length psFields && uniqueRust == Array.length psFields then
           Just matched
         else
           Nothing

--------------------------------------------------------------------------------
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
          else { pos: sp.end, out: out <> sliceAt pos sp.start src }
        final = foldl step { pos: 0, out: "" } sorted
      in final.out <> sliceAt final.pos (SCU.length src) src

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
    { isIdiomatic: false, code: rustSource, handledForeigns: Set.empty }
  else
    let
      parsed = parseRustFile rustSource
      legacyNames = Set.fromFoldable legacyNameList
      hasLegacyFn = Array.any (\fn -> Set.member fn.rustName legacyNames) parsed.fns
    in if hasLegacyFn then
      { isIdiomatic: false, code: rustSource, handledForeigns: Set.empty }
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
        { isIdiomatic: false, code: rustSource, handledForeigns: Set.empty }
      else
        let
          cleanedSource = stripSourceSpans rustSource parsed.stripSpans
          reexports = Array.mapMaybe (\rawDataName ->
            let native = String.replaceAll (Pattern "'") (Replacement "_prime") rawDataName
            in if Set.member native parsed.pubTypes then
                 Just ("pub use __purust_ffi::" <> native <> ";")
               else Nothing
          ) (Array.nub cfg.foreignDataNames)
          bridgeResults = Array.mapMaybe (emitForeignBridge cfg parsed pubFnMap pubConstMap) foreignList
          handled = Set.fromFoldable (map _.rawName bridgeResults)
          bridgesCode = String.joinWith "\n\n" (map _.code bridgeResults)
          reexportCode = if Array.null reexports then "" else String.joinWith "\n" reexports <> "\n\n"
          wrappedCode =
            "#[allow(non_snake_case, dead_code, unused_imports, unused_variables)]\n" <>
            "mod __purust_ffi {\n" <>
            cleanedSource <>
            "\n}\n\n" <>
            reexportCode <>
            bridgesCode <> "\n"
        in
          { isIdiomatic: true
          , code: wrappedCode
          , handledForeigns: handled
          }

--------------------------------------------------------------------------------
-- Per-Foreign Bridge Emission
--------------------------------------------------------------------------------

type BridgeOutput = { rawName :: String, code :: String }

emitForeignBridge
  :: IdiomaticFfiConfig
  -> ParsedRustFile
  -> Map String RustFn
  -> Map String RustConst
  -> Tuple Ident (Maybe ExprType)
  -> Maybe BridgeOutput
emitForeignBridge cfg parsed pubFnMap pubConstMap (Tuple (Ident rawName) mbTy) = do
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
      in Just { rawName, code: sig <> " {\n    " <> body <> "\n}" }
    _ -> case lookupEither rawName cleanName pubFnMap of
      Nothing -> Nothing
      Just fn ->
        let
          body = emitFnBridgeBody cfg parsed fn argTypes abiArgTys retType abiRetTy
        in Just { rawName, code: sig <> " {\n" <> body <> "\n}" }

lookupEither :: forall v. String -> String -> Map String v -> Maybe v
lookupEither k1 k2 m = case Map.lookup k1 m of
  Just v -> Just v
  Nothing -> Map.lookup k2 m

emitFnBridgeBody
  :: IdiomaticFfiConfig
  -> ParsedRustFile
  -> RustFn
  -> Array ExprType
  -> Array String
  -> ExprType
  -> String
  -> String
emitFnBridgeBody cfg parsed fn argTypes abiArgTys retType abiRetTy =
  case asEffectFnAff retType of
    Just affInner ->
      emitEffectFnAffBody cfg parsed fn argTypes abiArgTys affInner
    Nothing -> case asEffect retType of
      Just effInner ->
        emitEffectBody cfg parsed fn argTypes abiArgTys effInner
      Nothing -> case asUncurriedEffectFn retType of
        Just unc ->
          emitUncurriedBody cfg parsed true fn argTypes abiArgTys unc.arity unc.args unc.ret
        Nothing -> case asUncurriedPureFn retType of
          Just unc ->
            emitUncurriedBody cfg parsed false fn argTypes abiArgTys unc.arity unc.args unc.ret
          Nothing ->
            emitPureBody cfg parsed fn argTypes abiArgTys retType abiRetTy

-- 1. EffectFnAff a
resolveAlias :: ParsedRustFile -> RustTy -> RustTy
resolveAlias parsed = go 4
  where
  go 0 ty = ty
  go n ty = case ty of
    RNamed name [] -> case Map.lookup name parsed.typeAliases of
      Just target -> go (n - 1) target
      Nothing -> ty
    RFuture inner -> RFuture (go (n - 1) inner)
    ROption inner -> ROption (go (n - 1) inner)
    RResult okT errT -> RResult (go (n - 1) okT) (go (n - 1) errT)
    RVec inner -> RVec (go (n - 1) inner)
    RSlice inner -> RSlice (go (n - 1) inner)
    RRef inner -> RRef (go (n - 1) inner)
    RSmartPtr s -> RSmartPtr (s { inner = go (n - 1) s.inner })
    _ -> ty

emitEffectFnAffBody
  :: IdiomaticFfiConfig
  -> ParsedRustFile
  -> RustFn
  -> Array ExprType
  -> Array String
  -> ExprType
  -> String
emitEffectFnAffBody cfg parsed fn argTypes abiArgTys affInner =
  let
    retTyResolved = resolveAlias parsed fn.retTy
    Tuple mbCancelRef userParams = case Array.head fn.params of
      Just { ty: RCancelToken isRef } -> Tuple (Just isRef) (Array.drop 1 fn.params)
      _ -> Tuple Nothing fn.params
    abortOnCancel = case mbCancelRef of
      Just _ -> "false"
      Nothing -> "true"
    cancelArg = case mbCancelRef of
      Just true -> ["&__cancel"]
      Just false -> ["__cancel"]
      Nothing -> []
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
        preLines = map (\l -> "            " <> l) adapted.pre
      in
        "    purust_core::aff::from_future_with(\n" <>
        "        " <> abortOnCancel <> ",\n" <>
        "        move |__cancel| {\n" <>
        joinLines clones <>
        "            async move {\n" <>
        joinLines preLines <>
        "                " <> callWithAwait <> "\n" <>
        "            }\n" <>
        "        },\n" <>
        "        move |__res| " <> encodeBody <> ",\n" <>
        "    )"
    else case retTyResolved of
      RFuture futOut ->
        let
          preLines = map (\l -> "            " <> l) adapted.pre
          Tuple okTy futExpr = case resolveAlias parsed futOut of
            RResult okT _ -> Tuple okT rawCall
            other -> Tuple other ("{ let __fut = " <> rawCall <> "; async move { std::result::Result::<_, purust_core::Error>::Ok(__fut.await) } }")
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
emitEffectBody
  :: IdiomaticFfiConfig
  -> ParsedRustFile
  -> RustFn
  -> Array ExprType
  -> Array String
  -> ExprType
  -> String
emitEffectBody cfg parsed fn argTypes abiArgTys effInner =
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
  -> Boolean -- isEffect
  -> RustFn
  -> Array ExprType
  -> Array String
  -> Int
  -> Array ExprType
  -> ExprType
  -> String
emitUncurriedBody cfg parsed isEffect fn outerArgTys outerAbiTys arity uncArgTys uncRet =
  let
    allPsTys = outerArgTys <> uncArgTys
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
  -> RustFn
  -> Array ExprType
  -> Array String
  -> ExprType
  -> String
  -> String
emitPureBody cfg parsed fn argTypes abiArgTys retType abiRetTy =
  let
    adapted = adaptParamList cfg parsed argTypes abiArgTys fn.params (\i -> "a" <> show i) "__arg"
    preLines = map (\l -> "    " <> l) adapted.pre
    rawCall = "__purust_ffi::" <> fn.rustName <> "(" <> String.joinWith ", " adapted.exprs <> ")"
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
          in case asEffect psRet0 of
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
