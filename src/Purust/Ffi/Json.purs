-- | Bridge helpers and inline conversion emitters for idiomatic `serde_json::Value` FFI boundaries.
module Purust.Ffi.Json
  ( rustTyUsesJson
  , moduleUsesJson
  , jsonHelpersSource
  , adaptJsonParam
  , adaptJsonOptionParam
  , adaptJsonReturn
  , adaptJsonOptionReturn
  ) where

import Prelude

import Data.Array as Array
import Data.Map as Map
import Data.Maybe (Maybe(..))
import Data.Set (Set)
import Data.Set as Set
import Purust.Ffi.Parser (ParsedRustFile, RustTy(..))
import Purust.Ffi.Types (resolveAliasWith)

rustTyUsesJson :: RustTy -> Boolean
rustTyUsesJson = case _ of
  RJsonValue _ -> true
  ROption a -> rustTyUsesJson a
  RResult a b -> rustTyUsesJson a || rustTyUsesJson b
  RVec a -> rustTyUsesJson a
  RSlice a -> rustTyUsesJson a
  RUnsizedSlice a -> rustTyUsesJson a
  RCow a -> rustTyUsesJson a
  RImplAsRef a -> rustTyUsesJson a
  RImplInto a -> rustTyUsesJson a
  RImplIntoIter a -> rustTyUsesJson a
  RTuple a b -> rustTyUsesJson a || rustTyUsesJson b
  RFuture a -> rustTyUsesJson a
  RRef a -> rustTyUsesJson a
  RMutRef a -> rustTyUsesJson a
  RSmartPtr s -> rustTyUsesJson s.inner
  RImplFn f -> Array.any rustTyUsesJson f.args || rustTyUsesJson f.ret
  RFuncN f -> Array.any rustTyUsesJson f.args || rustTyUsesJson f.ret
  RNamed _ args -> Array.any rustTyUsesJson args
  _ -> false

moduleUsesJson :: Set String -> ParsedRustFile -> Array RustTy -> Boolean
moduleUsesJson opaqueHandles parsed rootTys =
  Array.any (go Set.empty) rootTys
  where
  go seen rawTy = case resolveAliasWith opaqueHandles parsed rawTy of
    RJsonValue _ -> true
    RNamed name args ->
      Array.any (go seen) args
        || (not (Set.member name seen) && case Map.lookup name parsed.structs of
              Just st -> Array.any (\f -> go (Set.insert name seen) f.ty) st.fields
              Nothing -> false)
    ROption a -> go seen a
    RResult a b -> go seen a || go seen b
    RVec a -> go seen a
    RSlice a -> go seen a
    RUnsizedSlice a -> go seen a
    RCow a -> go seen a
    RImplAsRef a -> go seen a
    RImplInto a -> go seen a
    RImplIntoIter a -> go seen a
    RTuple a b -> go seen a || go seen b
    RFuture a -> go seen a
    RRef a -> go seen a
    RMutRef a -> go seen a
    RSmartPtr s -> go seen s.inner
    RImplFn f -> Array.any (go seen) f.args || go seen f.ret
    RFuncN f -> Array.any (go seen) f.args || go seen f.ret
    _ -> false

adaptJsonParam :: Boolean -> String -> String -> { pre :: Array String, expr :: String }
adaptJsonParam isRef valExpr tmp =
  let jsonExpr = "__purust_to_json(&(" <> valExpr <> ")).unwrap_or(serde_json::Value::Null)"
  in if isRef then
       { pre: [ "let " <> tmp <> "_json = " <> jsonExpr <> ";" ], expr: "&" <> tmp <> "_json" }
     else
       { pre: [], expr: jsonExpr }

adaptJsonOptionParam :: Boolean -> String -> String -> { pre :: Array String, expr :: String }
adaptJsonOptionParam isRef valExpr tmp =
  let optExpr = "__purust_to_json(&(" <> valExpr <> "))"
  in if isRef then
       { pre: [ "let " <> tmp <> "_jopt = " <> optExpr <> ";" ], expr: tmp <> "_jopt.as_ref()" }
     else
       { pre: [], expr: optExpr }

adaptJsonReturn :: String -> String
adaptJsonReturn expr = "__purust_from_json(" <> expr <> ")"

adaptJsonOptionReturn :: String -> String
adaptJsonOptionReturn expr =
  "match " <> expr <> " { std::option::Option::Some(__j) => __purust_from_json(__j), std::option::Option::None => purust_core::Value::Unit }"

-- | Inline `serde_json::Value` <-> `purust_core::Value` helpers emitted only in
-- | module crates whose FFI signatures reference `serde_json::Value`, keeping
-- | `purust_core` completely free of any `serde_json` dependency.
jsonHelpersSource :: String
jsonHelpersSource =
  "#[allow(dead_code)]\n" <>
  "fn __purust_to_json(v: &purust_core::Value) -> std::option::Option<serde_json::Value> {\n" <>
  "    match v.resolve() {\n" <>
  "        purust_core::Value::Unit => std::option::Option::None,\n" <>
  "        purust_core::Value::Null => std::option::Option::Some(serde_json::Value::Null),\n" <>
  "        purust_core::Value::Bool(b) => std::option::Option::Some(serde_json::Value::Bool(*b)),\n" <>
  "        purust_core::Value::Int(i) => std::option::Option::Some(serde_json::Value::Number(serde_json::Number::from(*i))),\n" <>
  "        purust_core::Value::Number(f) => std::option::Option::Some(match serde_json::Number::from_f64(*f) {\n" <>
  "            std::option::Option::Some(n) => serde_json::Value::Number(n),\n" <>
  "            std::option::Option::None => serde_json::Value::Null,\n" <>
  "        }),\n" <>
  "        purust_core::Value::Float32(f) => std::option::Option::Some(match serde_json::Number::from_f64(*f as f64) {\n" <>
  "            std::option::Option::Some(n) => serde_json::Value::Number(n),\n" <>
  "            std::option::Option::None => serde_json::Value::Null,\n" <>
  "        }),\n" <>
  "        purust_core::Value::String(s) => std::option::Option::Some(serde_json::Value::String(purust_core::purust_string_to_utf8_lossy(s))),\n" <>
  "        purust_core::Value::SharedString(s) => std::option::Option::Some(serde_json::Value::String(s.to_utf8_lossy())),\n" <>
  "        purust_core::Value::Char(c) => std::option::Option::Some(serde_json::Value::String(purust_core::purust_string_to_utf8_lossy(&c.to_string()))),\n" <>
  "        purust_core::Value::EmptyArray => std::option::Option::Some(serde_json::Value::Array(std::vec::Vec::new())),\n" <>
  "        purust_core::Value::Array(items) => std::option::Option::Some(serde_json::Value::Array(\n" <>
  "            items.iter().map(|el| __purust_to_json(el).unwrap_or(serde_json::Value::Null)).collect(),\n" <>
  "        )),\n" <>
  "        purust_core::Value::ByteArray(items) => std::option::Option::Some(serde_json::Value::Array(\n" <>
  "            items.iter().map(|&n| serde_json::Value::Number(serde_json::Number::from(n as i64))).collect(),\n" <>
  "        )),\n" <>
  "        purust_core::Value::Int32Array(items) => std::option::Option::Some(serde_json::Value::Array(\n" <>
  "            items.iter().map(|&n| serde_json::Value::Number(serde_json::Number::from(n as i64))).collect(),\n" <>
  "        )),\n" <>
  "        purust_core::Value::IntArray(items) => std::option::Option::Some(serde_json::Value::Array(\n" <>
  "            items.iter().map(|&n| serde_json::Value::Number(serde_json::Number::from(n))).collect(),\n" <>
  "        )),\n" <>
  "        purust_core::Value::NumberArray(items) => std::option::Option::Some(serde_json::Value::Array(\n" <>
  "            items.iter().map(|&f| match serde_json::Number::from_f64(f) {\n" <>
  "                std::option::Option::Some(n) => serde_json::Value::Number(n),\n" <>
  "                std::option::Option::None => serde_json::Value::Null,\n" <>
  "            }).collect(),\n" <>
  "        )),\n" <>
  "        purust_core::Value::Float32Array(items) => std::option::Option::Some(serde_json::Value::Array(\n" <>
  "            items.iter().map(|&f| match serde_json::Number::from_f64(f as f64) {\n" <>
  "                std::option::Option::Some(n) => serde_json::Value::Number(n),\n" <>
  "                std::option::Option::None => serde_json::Value::Null,\n" <>
  "            }).collect(),\n" <>
  "        )),\n" <>
  "        purust_core::Value::NativeArray(_) => std::option::Option::Some(serde_json::Value::Array(\n" <>
  "            v.array_iter().map(|el| __purust_to_json(&el).unwrap_or(serde_json::Value::Null)).collect(),\n" <>
  "        )),\n" <>
  "        _ => match v.any_record_fields() {\n" <>
  "            std::option::Option::Some(fields) => {\n" <>
  "                let entries = fields.entries();\n" <>
  "                let mut map = serde_json::Map::with_capacity(entries.len());\n" <>
  "                for (k, fv) in entries {\n" <>
  "                    if let std::option::Option::Some(jv) = __purust_to_json(&fv) {\n" <>
  "                        map.insert(purust_core::purust_string_to_utf8_lossy(&k), jv);\n" <>
  "                    }\n" <>
  "                }\n" <>
  "                std::option::Option::Some(serde_json::Value::Object(map))\n" <>
  "            }\n" <>
  "            std::option::Option::None => std::option::Option::None,\n" <>
  "        },\n" <>
  "    }\n" <>
  "}\n\n" <>
  "#[allow(dead_code)]\n" <>
  "fn __purust_from_json(j: serde_json::Value) -> purust_core::Value {\n" <>
  "    match j {\n" <>
  "        serde_json::Value::Null => purust_core::Value::Null,\n" <>
  "        serde_json::Value::Bool(b) => purust_core::Value::Bool(b),\n" <>
  "        serde_json::Value::Number(n) => {\n" <>
  "            if let std::option::Option::Some(i) = n.as_i64().filter(|&i| (-9007199254740992..=9007199254740992).contains(&i)) {\n" <>
  "                purust_core::Value::Int(i)\n" <>
  "            } else if let std::option::Option::Some(f) = n.as_f64() {\n" <>
  "                purust_core::Value::Number(f)\n" <>
  "            } else {\n" <>
  "                purust_core::Value::Null\n" <>
  "            }\n" <>
  "        }\n" <>
  "        serde_json::Value::String(s) => purust_core::Value::SharedString(purust_core::PursString::from_utf8_owned(s)),\n" <>
  "        serde_json::Value::Array(xs) => purust_core::mk_array(xs.into_iter().map(__purust_from_json).collect()),\n" <>
  "        serde_json::Value::Object(map) => purust_core::Value::record(map.into_iter().map(|(k, v)| (k, __purust_from_json(v)))),\n" <>
  "    }\n" <>
  "}\n"
