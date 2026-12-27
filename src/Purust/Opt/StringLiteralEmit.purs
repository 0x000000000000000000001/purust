-- | Fast ASCII literal push emission (`String::push('c')` and `purust_push_short_ascii`)
-- | avoiding `_platform_memmove` PLT calls for short constant ASCII literals.
module Purust.Opt.StringLiteralEmit
  ( splitOutMut
  , emitPushLitIntoString
  , emitPushLitIntoOutExpr
  , emitPushLitIntoStackStr
  ) where

import Prelude
import Data.Array as Array
import Data.Char as Char
import Data.Maybe (Maybe(..))
import Data.String as String
import Data.String.CodeUnits as SCU
import Data.String.Pattern (Pattern(..))
import Purust.Utf16 (rustCharLiteral, rustStrLiteral)

splitOutMut :: String -> { dot :: String, mutRef :: String }
splitOutMut outExpr = case String.stripPrefix (Pattern "&mut *") outExpr of
  Just nm -> { dot: nm, mutRef: outExpr }
  Nothing -> case String.stripPrefix (Pattern "&mut ") outExpr of
    Just nm -> { dot: nm, mutRef: outExpr }
    Nothing -> { dot: outExpr, mutRef: "&mut *" <> outExpr }

hex2 :: Int -> String
hex2 n =
  let digits = "0123456789abcdef"
      hi = n / 16
      lo = n `mod` 16
  in SCU.slice hi (hi + 1) digits <> SCU.slice lo (lo + 1) digits

escapeAsciiByte :: Char -> String
escapeAsciiByte c =
  let cc = Char.toCharCode c
  in if cc == 92 then "\\\\"
     else if cc == 34 then "\\\""
     else if cc == 10 then "\\n"
     else if cc == 13 then "\\r"
     else if cc == 9 then "\\t"
     else if cc == 0 then "\\0"
     else if cc >= 32 && cc <= 126 then SCU.singleton c
     else "\\x" <> hex2 cc

isPureAscii :: Array Char -> Boolean
isPureAscii = Array.all (\c -> let cc = Char.toCharCode c in cc >= 0 && cc < 128)

-- | Emit a statement pushing constant literal `s` into a `String` (`outDot` for
-- | method calls, `outMut` of type `&mut String` for `purust_push_short_ascii`).
emitPushLitIntoString :: String -> String -> String -> String
emitPushLitIntoString outDot outMut s =
  if s == "" then "{}"
  else
    let cs = SCU.toCharArray s
    in case cs of
      [ c ] | Char.toCharCode c >= 0 && Char.toCharCode c < 128 ->
        outDot <> ".push(" <> rustCharLiteral c <> ");"
      _ | Array.length cs >= 2 && Array.length cs <= 8 && isPureAscii cs ->
        "purust_core::purust_push_short_ascii(" <> outMut <> ", b\"" <> String.joinWith "" (map escapeAsciiByte cs) <> "\");"
      _ ->
        outDot <> ".push_str(" <> rustStrLiteral s <> ");"

emitPushLitIntoOutExpr :: String -> String -> String
emitPushLitIntoOutExpr outExpr s =
  let o = splitOutMut outExpr
  in emitPushLitIntoString o.dot o.mutRef s

-- | Emit a statement pushing constant literal `s` into a `StackStr<N>`.
emitPushLitIntoStackStr :: String -> String -> String
emitPushLitIntoStackStr outDot s =
  if s == "" then "{}"
  else case SCU.toCharArray s of
    [ c ] | Char.toCharCode c >= 0 && Char.toCharCode c < 128 ->
      outDot <> ".push(" <> rustCharLiteral c <> ");"
    _ ->
      outDot <> ".push_str(" <> rustStrLiteral s <> ");"
