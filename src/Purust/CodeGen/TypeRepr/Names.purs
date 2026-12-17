-- | PureScript-to-Rust identifier sanitization, record field naming, and struct name resolution.
module Purust.CodeGen.TypeRepr.Names
  ( rawFieldKeywords
  , unrawableFieldKeywords
  , shapeLabels
  , fieldRenames
  , fieldBasePure
  , fieldBaseReference
  , recordFieldIdentReference
  , recordStructNameReference
  , sanitizeIdentPure
  , localIdentOfPure
  ) where

import Prelude
import Data.Array as Array
import Data.Char (toCharCode)
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe)
import Data.Newtype (unwrap)
import Data.Set as Set
import Data.String as String
import Data.String.CodeUnits as SCU
import Data.String.Pattern (Pattern(..), Replacement(..))
import PureScript.Backend.Optimizer.CoreFn (Ident(..))
import PureScript.Backend.Optimizer.Syntax (Level)

-- A raw field identifier cannot be spliced into Record_* or get_/set_* names.
-- Preserve public/FFI spellings and distinct fields such as match_kw. Raw
-- identifiers are used only at the actual struct field declaration/access.
-- sanitizeIdentPure already rewrites type, fn, break, mod, as, gen, use, pub, ref,
-- mut, move, let, if and loop to their *_kw names.
rawFieldKeywords :: Set.Set String
rawFieldKeywords = Set.fromFoldable
  [ "abstract", "async", "await", "become", "box", "const", "continue", "do"
  , "dyn", "else", "enum", "extern", "false", "final", "for", "impl", "in"
  , "macro", "match", "override", "priv", "return", "static", "struct"
  , "trait", "true", "try", "typeof", "unsafe", "unsized", "virtual"
  , "where", "while", "yield"
  ]

-- rustc rejects r#self, r#Self, r#super and r#crate, so these labels take the
-- same *_kw suffix as the sanitizeIdentPure rewrites; fieldRenames disambiguates a
-- literal self_kw twin instead of letting the two share one Rust field.
unrawableFieldKeywords :: Set.Set String
unrawableFieldKeywords = Set.fromFoldable [ "crate", "self", "Self", "super" ]

-- Labels that participate in the Rust field namespace. The CLI unions the
-- record row labels with the class dictionary fields before resolving names.
shapeLabels :: Set.Set String -> Set.Set String
shapeLabels shapes = Set.fromFoldable (Array.filter (not <<< String.null)
  (Array.concatMap (\shape -> String.split (Pattern ",") shape) (Array.fromFoldable shapes)))

-- Compilation-wide label -> Rust spelling. Labels that collide after the
-- per-label rewriting (a keyword and its literal *_kw twin) keep the canonical
-- spelling for the first label in sorted order and take _1, _2, ... after it,
-- so the mapping stays injective and stable across modules.
fieldRenames :: Set.Set String -> Map.Map String String
fieldRenames labels = (Array.foldl assign { renames: Map.empty, used: Set.empty } entries).renames
  where
  entries = Array.sortBy compare (Array.fromFoldable labels)

  assign acc label =
    let candidate = fresh (fieldBasePure label) 0 acc.used
    in { renames: Map.insert label candidate acc.renames, used: Set.insert candidate acc.used }

  fresh candidate suffix used =
    let name = if suffix == 0 then candidate else candidate <> "_" <> show suffix
    in if Set.member name used then fresh candidate (suffix + 1) used else name

fieldBaseReference :: Map.Map String String -> String -> String
fieldBaseReference renames field = fromMaybe (fieldBasePure field) (Map.lookup field renames)

fieldBasePure :: String -> String
fieldBasePure field
  | Set.member field unrawableFieldKeywords = field <> "_kw"
  | otherwise = case sanitizeIdentPure field of
      -- Rust identifiers cannot start with a digit, and a lone underscore is
      -- a wildcard, not a name.
      "_" -> "_underscore"
      name | startsWithDigit name -> "_" <> name
      name -> name
  where
  startsWithDigit name = case SCU.charAt 0 name of
    Just c -> c >= '0' && c <= '9'
    Nothing -> false

recordFieldIdentReference :: Map.Map String String -> String -> String
recordFieldIdentReference renames field
  | Set.member field rawFieldKeywords = "r#" <> field
  | otherwise = fieldBaseReference renames field

recordStructNameReference :: Map.Map String String -> Array String -> String
recordStructNameReference renames fields = case String.joinWith "_" (map (fieldBaseReference renames) (Array.nub (Array.sortBy compare fields))) of
  "" -> "Record_a"
  "a" -> "ClosedRecord_a"
  shape -> "Record_" <> shape

-- | Canonical sanitized local variable name for a `(Maybe Ident, Level)` binder.
localIdentOfPure :: Maybe Ident -> Level -> String
localIdentOfPure (Just (Ident nm)) _ = sanitizeIdentPure nm
localIdentOfPure Nothing lvl = "lvl_" <> show (unwrap lvl)

foreign import sanitizeIdentFastImpl :: (String -> String) -> String -> String

sanitizeIdentPure :: String -> String
sanitizeIdentPure s = sanitizeIdentFastImpl sanitizeIdentReference s

sanitizeIdentReference :: String -> String
sanitizeIdentReference s =
  let s1 = String.replaceAll (Pattern "'") (Replacement "_prime") s
      s2 = String.replaceAll (Pattern "$") (Replacement "_dollar_") s1
      s3 = String.replaceAll (Pattern "-") (Replacement "_minus_") s2
      -- Anonymous instance dictionaries can contain quoted Symbol literals.
      s4 = String.replaceAll (Pattern "\"") (Replacement "_quote_")
        (String.replaceAll (Pattern ".") (Replacement "_dot_") s3)
      isIdentChar c = (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z') || (c >= '0' && c <= '9') || c == '_'
      escapeChar c = if isIdentChar c then SCU.singleton c else "_u" <> show (toCharCode c) <> "_"
      -- Non-ASCII labels (a record field named with a Unicode symbol, for
      -- instance) are not Rust identifiers; escape every invalid character.
      s5 = String.joinWith "" (map escapeChar (SCU.toCharArray s4))
  in if s5 == "type" then "type_kw" 
     else if s5 == "fn" then "fn_kw" 
     else if s5 == "break" then "break_kw"
     else if s5 == "mod" then "mod_kw"
     else if s5 == "as" then "as_kw"
     else if s5 == "gen" then "gen_kw"
     else if s5 == "use" then "use_kw"
     else if s5 == "pub" then "pub_kw"
     else if s5 == "ref" then "ref_kw"
     else if s5 == "mut" then "mut_kw"
     else if s5 == "move" then "move_kw"
     else if s5 == "let" then "let_kw"
     else if s5 == "if" then "if_kw"
     else if s5 == "loop" then "loop_kw"
     else s5
