-- | Fast ASCII literal push emission (`String::push('c')` and `purust_push_short_ascii`)
-- | avoiding `_platform_memmove` PLT calls for short constant ASCII literals.
module Purust.Opt.StringLiteralEmit
  ( splitOutMut
  , emitPushLitIntoString
  , emitPushLitIntoOutExpr
  , emitPushLitIntoStackStr
  , tryEmitBorrowedArrayStrPush
  ) where

import Prelude
import Data.Array as Array
import Data.Array.NonEmpty as NonEmptyArray
import Data.Char as Char
import Data.Map as Map
import Data.Maybe (Maybe(..))
import Data.Set as Set
import Data.String as String
import Data.String.CodeUnits as SCU
import Data.String.Pattern (Pattern(..))
import Data.Tuple (Tuple)
import PureScript.Backend.Optimizer.CoreFn (ExprType(..))
import PureScript.Backend.Optimizer.Semantics (NeutralExpr(..))
import PureScript.Backend.Optimizer.Syntax (BackendOperator(..), BackendOperator2(..), BackendSyntax(..))
import Purust.CodeGen.Ir.Core (inferTypeExpr)
import Purust.CodeGen.Loop.SliceBceAnalysis (emitBceUsizeIndex)
import Purust.CodeGen.ReuseContextOps (borrowValueLocalExpr, isDirectValueLocal)
import Purust.CodeGen.TypeRepr (codegenExprTypeWithValueEnums, directCallName, freeVariables, localVarName, stripCodegenWrappers)
import Purust.CodeGen.Types (ReuseContext)
import Purust.DataLayout (ValueEnums)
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

-- | Zero-clone push of an `Array String` index read into `&mut String`.
tryEmitBorrowedArrayStrPush
  :: (ReuseContext -> Map.Map String ExprType -> Set.Set String -> ExprType -> NeutralExpr -> String)
  -> ValueEnums
  -> String
  -> Map.Map String ExprType
  -> Map.Map String (Array (Tuple String ExprType))
  -> String
  -> ReuseContext
  -> Map.Map String ExprType
  -> Set.Set String
  -> NeutralExpr
  -> Maybe String
tryEmitBorrowedArrayStrPush boxToFn valueEnums currentMod aritiesMap globalClassFields outExpr curReuse curBound curAlive expr =
  let matchArrIdx e = case stripCodegenWrappers e of
        NeutralExpr (PrimOp (Op2 OpArrayIndex arrE idxE)) -> Just { arrE, idxE }
        NeutralExpr (App fn as)
          | directCallName currentMod fn == Just "Data_Array_unsafeIndexImpl"
          , [ arrE, idxE ] <- NonEmptyArray.toArray as -> Just { arrE, idxE }
        NeutralExpr (UncurriedApp fn [ arrE, idxE ])
          | directCallName currentMod fn == Just "Data_Array_unsafeIndexImpl" -> Just { arrE, idxE }
        _ -> Nothing
  in matchArrIdx expr <#> \{ arrE, idxE } ->
    case localVarName arrE of
      Just nm | Just slVar <- Map.lookup nm curReuse.boxedArraySliceVars ->
        let idxCode = boxToFn curReuse curBound curAlive Int idxE
        in case curReuse.sliceBce >>= \bce -> emitBceUsizeIndex Set.empty bce nm idxE of
          Just "__BCE_STATIC__" ->
            outExpr <> ".push_str((unsafe { " <> slVar <> ".get_unchecked((" <> idxCode <> ") as usize) }).unwrap_string_ref());"
          Just bceU ->
            outExpr <> ".push_str((unsafe { " <> slVar <> ".get_unchecked(" <> bceU <> ") }).unwrap_string_ref());"
          Nothing ->
            outExpr <> ".push_str((&" <> slVar <> "[(" <> idxCode <> ") as usize]).unwrap_string_ref());"
      Just nm | isDirectValueLocal curReuse nm && codegenExprTypeWithValueEnums valueEnums currentMod false (inferTypeExpr currentMod aritiesMap globalClassFields curBound arrE) == "crate::UnknownType" ->
        let idxCode = boxToFn curReuse curBound curAlive Int idxE
            arrRef = borrowValueLocalExpr curReuse nm
        in "{ let __si_i = (" <> idxCode <> ") as usize; if let std::option::Option::Some(__si_v) = (" <> arrRef <> ").array_get_ref(__si_i) { " <> outExpr <> ".push_str(__si_v.unwrap_string_ref()); } else { let __si_s = (" <> arrRef <> ").array_get(__si_i).into_purs_string(); " <> outExpr <> ".push_str(__si_s.as_str()); } }"
      _ ->
        let arrAlive = Set.union curAlive (freeVariables idxE)
            arrCode = boxToFn curReuse curBound arrAlive Any arrE
            idxCode = boxToFn curReuse curBound curAlive Int idxE
        in "{ let __si_a = " <> arrCode <> "; let __si_i = (" <> idxCode <> ") as usize; if let std::option::Option::Some(__si_v) = __si_a.array_get_ref(__si_i) { " <> outExpr <> ".push_str(__si_v.unwrap_string_ref()); } else { let __si_s = __si_a.array_get(__si_i).into_purs_string(); " <> outExpr <> ".push_str(__si_s.as_str()); } }"
