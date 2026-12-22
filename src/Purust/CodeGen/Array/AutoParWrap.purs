-- | Parallel slice/range Rust code wrappers and output array kind selection for 2-tier CPU auto-parallelism.
module Purust.CodeGen.Array.AutoParWrap
  ( ParOpKind(..)
  , ParPlan
  , parOutKind
  , wrapParMapSlice
  , wrapParFilterSlice
  , wrapParZipSlice
  , wrapParFoldSlice
  , wrapParFoldRange
  ) where

import Prelude

import Data.Maybe (Maybe(..))
import PureScript.Backend.Optimizer.CoreFn (ExprType(..))
import Purust.CodeGen.Array.AutoParFold (FoldAssocOp, foldAssocCombineRust)
import Purust.CodeGen.TypeRepr (unwrapType)
import Purust.CodeGen.TypeRepr.Render (float32ExprType, isFloat32Type)

data ParOpKind
  = ParMap
  | ParZipWith
  | ParFilter
  | ParFold

derive instance eqParOpKind :: Eq ParOpKind

type ParPlan =
  { minLen :: Int
  , minChunk :: Int
  , estimatedOps :: Int
  , hasLoop :: Boolean
  }

parOutKind
  :: (ExprType -> Boolean)
  -> (ExprType -> Boolean)
  -> Boolean
  -> ExprType
  -> Maybe { elemTy :: ExprType, isInt32 :: Boolean, elemWrap :: String -> String, wrap :: String -> String }
parOutKind isScalarCopy isSendSync threaded outTy = case unwrapType outTy of
  Int -> Just { elemTy: Int, isInt32: true, elemWrap: identity, wrap: \v -> "crate::mk_int32_array(" <> v <> ")" }
  Number -> Just { elemTy: Number, isInt32: false, elemWrap: identity, wrap: \v -> "crate::mk_number_array(" <> v <> ")" }
  _ | isFloat32Type outTy -> Just { elemTy: float32ExprType, isInt32: false, elemWrap: identity, wrap: \v -> "crate::mk_float32_array(" <> v <> ")" }
  Boolean | not threaded ->
    Just { elemTy: Boolean, isInt32: false, elemWrap: identity, wrap: \v -> "crate::mk_array(" <> v <> ".into_iter().map(purust_core::Value::Bool).collect())" }
  Char | not threaded ->
    Just { elemTy: Char, isInt32: false, elemWrap: identity, wrap: \v -> "crate::mk_array(" <> v <> ".into_iter().map(purust_core::Value::Char).collect())" }
  String | not threaded ->
    Just
      { elemTy: String
      , isInt32: false
      , elemWrap: \e -> "(" <> e <> ").as_str().to_owned()"
      , wrap: \v -> "crate::mk_array(" <> v <> ".into_iter().map(purust_core::Value::String).collect())"
      }
  Array el | not threaded -> case unwrapType el of
    Int -> Just
      { elemTy: Any
      , isInt32: false
      , elemWrap: \e -> "purust_core::purust_array_into_int32_vec(" <> e <> ")"
      , wrap: \v -> "crate::mk_array(" <> v <> ".into_iter().map(crate::mk_int32_array).collect())"
      }
    Number -> Just
      { elemTy: Any
      , isInt32: false
      , elemWrap: \e -> "purust_core::purust_array_into_number_vec(" <> e <> ")"
      , wrap: \v -> "crate::mk_array(" <> v <> ".into_iter().map(crate::mk_number_array).collect())"
      }
    _ | isFloat32Type el -> Just
      { elemTy: Any
      , isInt32: false
      , elemWrap: \e -> "purust_core::purust_array_into_float32_vec(" <> e <> ")"
      , wrap: \v -> "crate::mk_array(" <> v <> ".into_iter().map(crate::mk_float32_array).collect())"
      }
    _ -> Nothing
  _ | not threaded && isScalarCopy outTy ->
    case unwrapType outTy of
      Unit -> Just { elemTy: Unit, isInt32: false, elemWrap: identity, wrap: \v -> "crate::mk_array(" <> v <> ".into_iter().map(|_| purust_core::Value::Unit).collect())" }
      _ -> Just { elemTy: outTy, isInt32: false, elemWrap: identity, wrap: \v -> "crate::mk_array(" <> v <> ".into_iter().map(|__pe| __pe.__purust_box()).collect())" }
  _ | threaded && isSendSync outTy ->
    Just { elemTy: Any, isInt32: false, elemWrap: identity, wrap: \v -> "crate::mk_array(" <> v <> ")" }
  _ -> Nothing

wrapParMapSlice :: ParPlan -> Boolean -> String -> String -> String -> (String -> String) -> String -> String
wrapParMapSlice plan withIndex sliceVar elemPat closureBody wrapOut seqArm =
  let
    parFn = if withIndex then "par_map_indexed_slice" else "par_map_slice"
    parParams = if withIndex then "|__map_i, " <> elemPat <> "|" else "|" <> elemPat <> "|"
    parCall = "purust_core::purust_par::" <> parFn <> "(" <> sliceVar <> ", " <> show plan.minChunk <> "usize, " <> parParams <> " {\n" <> closureBody <> "\n            })"
  in
    "if " <> sliceVar <> ".len() >= " <> show plan.minLen <> "usize {\n"
      <> "            " <> wrapOut parCall <> "\n"
      <> "        } else {\n"
      <> seqArm <> "\n"
      <> "        }"

wrapParFilterSlice :: ParPlan -> Boolean -> String -> String -> String -> String -> String -> String
wrapParFilterSlice plan isCopy sliceVar elemPat predBody wrapFn seqArm =
  let
    parFn = if isCopy then "par_filter_copy_slice" else "par_filter_clone_slice"
    parCall = "purust_core::purust_par::" <> parFn <> "(" <> sliceVar <> ", " <> show plan.minChunk <> "usize, |" <> elemPat <> "| {\n" <> predBody <> "\n            })"
  in
    "if " <> sliceVar <> ".len() >= " <> show plan.minLen <> "usize {\n"
      <> "            " <> wrapFn <> "(" <> parCall <> ")\n"
      <> "        } else {\n"
      <> seqArm <> "\n"
      <> "        }"

wrapParZipSlice :: ParPlan -> String -> String -> String -> String -> String -> (String -> String) -> String -> String
wrapParZipSlice plan sliceA sliceB lenVar paramsPat closureBody wrapOut seqArm =
  let
    parCall = "purust_core::purust_par::par_zip_with_slice(&" <> sliceA <> "[.." <> lenVar <> "], &" <> sliceB <> "[.." <> lenVar <> "], " <> show plan.minChunk <> "usize, |" <> paramsPat <> "| {\n" <> closureBody <> "\n            })"
  in
    "if " <> lenVar <> " >= " <> show plan.minLen <> "usize {\n"
      <> "            " <> wrapOut parCall <> "\n"
      <> "        } else {\n"
      <> seqArm <> "\n"
      <> "        }"

wrapParFoldSlice :: ParPlan -> FoldAssocOp -> String -> String -> String -> String -> String
wrapParFoldSlice plan assocOp sliceVar paramsPat mapBody seqArm =
  "if " <> sliceVar <> ".len() >= " <> show plan.minLen <> "usize && ((__fl_acc as i32) as i64) == __fl_acc {\n"
    <> "            __fl_acc = purust_core::purust_par::par_foldl_i32_slice(" <> sliceVar <> ", __fl_acc as i32, " <> show plan.minChunk <> "usize, |" <> paramsPat <> "| {\n" <> mapBody <> "\n            }, " <> foldAssocCombineRust assocOp <> ") as i64;\n"
    <> "        } else {\n"
    <> seqArm <> "\n"
    <> "        }"

wrapParFoldRange :: ParPlan -> FoldAssocOp -> Boolean -> String -> String -> String -> String
wrapParFoldRange plan assocOp bidir paramName mapBody seqArm =
  let
    bidirStr = if bidir then "true" else "false"
    lenExpr =
      if bidir then
        "if __rf_lo <= __rf_hi { (__rf_hi as i128 - __rf_lo as i128 + 1) as u64 } else { (__rf_lo as i128 - __rf_hi as i128 + 1) as u64 }"
      else
        "if __rf_lo <= __rf_hi { (__rf_hi as i128 - __rf_lo as i128 + 1) as u64 } else { 0u64 }"
  in
    "    let __rf_par_len: u64 = " <> lenExpr <> ";\n"
      <> "    if __rf_par_len >= " <> show plan.minLen <> "u64 && ((__fl_acc as i32) as i64) == __fl_acc {\n"
      <> "        __fl_acc = purust_core::purust_par::par_foldl_i32_range(__rf_lo, __rf_hi, " <> bidirStr <> ", __fl_acc as i32, " <> show plan.minChunk <> "usize, |" <> paramName <> ": i64| {\n" <> mapBody <> "\n        }, " <> foldAssocCombineRust assocOp <> ") as i64;\n"
      <> "    } else {\n"
      <> seqArm
      <> "    }\n"
