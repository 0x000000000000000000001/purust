-- | Lexer for idiomatic Rust `.rs` FFI files (tokens, strings, lifetimes, export directives).
module Purust.Ffi.Lexer
  ( TokKind(..)
  , Token
  , tokenize
  ) where

import Prelude

import Data.Array as Array
import Data.List (List(..))
import Data.List as List
import Data.Maybe (Maybe(..))
import Data.String as String
import Data.String.CodeUnits as SCU
import Data.String.Pattern (Pattern(..))
import Data.Tuple (Tuple(..))

data TokKind
  = TokIdent String String -- raw (e.g. "r#match"), clean (e.g. "match")
  | TokStr String          -- decoded string contents (for #[purust_export("...")])
  | TokLifetime String     -- e.g. "'static"
  | TokChar
  | TokPunct String
  | TokExportDirective String
  | TokConsumeDirective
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

tokenize :: String -> Array Token
tokenize src = Array.fromFoldable (List.reverse (go 0 Nil))
  where
  chars = SCU.toCharArray src
  len = Array.length chars
  charAt idx = Array.index chars idx
  sliceRange start end = SCU.fromCharArray (Array.slice start end chars)

  go i acc
    | i >= len = acc
    | otherwise = case charAt i of
        Nothing -> acc
        Just c
          | isWs c -> go (i + 1) acc
          -- Line comment (and // purust:export <name> / // purust:consume directives)
          | c == '/' && charAt (i + 1) == Just '/' ->
              let
                end = skipToNewline (i + 2)
                body = String.trim (sliceRange (i + 2) end)
              in if body == "purust:consume" then
                go end (Cons { kind: TokConsumeDirective, start: i, end } acc)
              else case String.stripPrefix (Pattern "purust:export ") body of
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
                clean = sliceRange (i + 2) end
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
                ident = sliceRange i end
              in go end (Cons { kind: TokIdent ident ident, start: i, end } acc)
          -- Number literal
          | c >= '0' && c <= '9' ->
              let end = skipNumber (i + 1)
              in go end (Cons { kind: TokOther, start: i, end } acc)
          -- Two-char punctuation
          | c == ':' && charAt (i + 1) == Just ':' -> go (i + 2) (Cons { kind: TokPunct "::", start: i, end: i + 2 } acc)
          | c == '-' && charAt (i + 1) == Just '>' -> go (i + 2) (Cons { kind: TokPunct "->", start: i, end: i + 2 } acc)
          | c == '=' && charAt (i + 1) == Just '>' -> go (i + 2) (Cons { kind: TokPunct "=>", start: i, end: i + 2 } acc)
          | c == '.' && charAt (i + 1) == Just '.' -> go (i + 2) (Cons { kind: TokPunct "..", start: i, end: i + 2 } acc)
          | otherwise ->
              go (i + 1) (Cons { kind: TokPunct (SCU.singleton c), start: i, end: i + 1 } acc)

  maybeIdentStart (Just ch) = isIdentStart ch
  maybeIdentStart Nothing = false

  skipToNewline idx
    | idx >= len = len
    | otherwise = case charAt idx of
        Just '\n' -> idx + 1
        _ -> skipToNewline (idx + 1)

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
      | otherwise = case charAt k of
          Just '#' -> hasClosingHashes (k + 1) (remaining - 1)
          _ -> false
    findRawEnd k hashes
      | k >= len = len
      | otherwise = case charAt k of
          Just '"' | hasClosingHashes (k + 1) hashes -> k + 1 + hashes
          _ -> findRawEnd (k + 1) hashes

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
          in Tuple end (TokLifetime (sliceRange idx end))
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
