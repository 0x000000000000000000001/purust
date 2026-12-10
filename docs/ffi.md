# Rust FFI guide

> **Recommended:** For new FFI modules, see the [Idiomatic Rust FFI guide](ffi-idiomatic.md): write plain `pub fn`, `pub async fn`, `pub const`, `Result<T, E>`, `Option<T>`, UTF-8 `&str`/`String`, and local structs with zero module prefixes or manual `Effect`/`EffectFnAff` boilerplate. This page documents the low-level prefixed ABI (still 100% supported) and `.rs.cargo.json` Cargo dependencies.

Place a `.rs` file next to your PureScript module (e.g. `src/Greet.purs` +
`src/Greet.rs`) to implement `foreign import` declarations directly in Rust.
`purust` injects the `.rs` file into the generated `Purs_<Module>` crate, so it
compiles alongside the generated PureScript code with full LLVM inlining and
thin LTO.

## Naming convention

A `foreign import foo` in module `My.App.Greet` maps to a public Rust function
named:

```rust
pub fn My_App_Greet_foo(...) -> ...
```

Dots in the module name become underscores (`My.App.Greet` -> `My_App_Greet`),
followed by `_` and the sanitized PureScript identifier.

## Type mapping

Because `purust` compiles from typed CoreFn (`tcorefn`), monomorphic foreign
imports receive and return **unboxed native Rust types** directly:

| PureScript type | Rust FFI type | Notes |
| --- | --- | --- |
| `Int` | `i64` | 32-bit PureScript `Int` stored in `i64` |
| `Number` | `f64` | IEEE-754 double |
| `Boolean` | `bool` | Native boolean |
| `String` | `String` | Internal UTF-16 code-unit encoding (see [String representation](string-representation.md)) |
| `Char` | `char` | Internal UTF-16 code-unit scalar |
| `Unit` | `()` | Native unit |
| `Effect a` | `crate::UnknownType` (thunk returning `Value`) | Return a `Value::Func1(Func1::Shared(...))` / `Func1::Static(...)` taking `Value::Unit` |
| Polymorphic `forall a. a` | `crate::UnknownType` (`purust_core::Value`) | Boxed runtime value |
| `a -> b` (callback) | `purust_core::Func1<A, B>` | Up to `Func10` for multi-arg functions |
| `foreign import data Handle :: Type` | `std::rc::Rc<Handle>` (automatically rewritten to `Arc<Handle>` in multi-threaded builds) | Wrap native Rust structs with `pub struct Handle(...)` |

## Minimal example

`src/Main.purs`:

```purescript
module Main where

import Prelude
import Effect (Effect)

foreign import greet :: String -> String
foreign import addInts :: Int -> Int -> Int
foreign import printLine :: String -> Effect Unit

main :: Effect Unit
main = do
  printLine (greet "purust")
  printLine ("2 + 2 = " <> show (addInts 2 2))
```

`src/Main.rs`:

```rust
use std::rc::Rc;

pub fn Main_greet(name: String) -> String {
    format!("Hello from {}", name)
}

pub fn Main_addInts(a: i64, b: i64) -> i64 {
    ((a as i32).wrapping_add(b as i32)) as i64
}

pub fn Main_printLine(message: String) -> crate::UnknownType {
    crate::Value::Func1(purust_core::Func1::Shared(Rc::new(move |_| {
        println!("{}", purust_core::purust_string_to_utf8_lossy(&message));
        crate::Value::Unit
    })))
}
```

See [examples/hello-ffi](../examples/hello-ffi/README.md) for a complete runnable
example, and [examples/ffi-session](../examples/ffi-session/README.md) for
encoding compile-time resource ownership protocols over non-`Clone` Rust handles.

## Strings at the FFI boundary

PureScript strings are sequences of UTF-16 code units (including unpaired
surrogates). ASCII strings need no conversion, while arbitrary Unicode text must
convert at the Rust boundary using the `purust_core` helpers documented in
[String representation](string-representation.md):

- `purust_core::purust_string_from_utf8(&str) -> String` (Rust UTF-8 -> PureScript `String`)
- `purust_core::purust_string_to_utf8_lossy(&str) -> String` (PureScript `String` -> Rust UTF-8)
- `purust_core::purust_string_from_utf16(&[u16]) -> String` / `purust_string_to_utf16(&str) -> Vec<u16>`

## Adding Cargo crate dependencies (`.rs.cargo.json`)

To depend on external crates from crates.io in a module's `.rs` FFI file, add a
companion `<Module>.rs.cargo.json` file next to `<Module>.rs`:

```json
{
  "schema": 1,
  "dependencies": {
    "serde_json": {
      "version": "=1.0.140"
    },
    "uuid": {
      "version": "=1.11.0",
      "default-features": false,
      "features": ["v4"]
    }
  }
}
```

Validation rules (enforced by `Purust.FfiCargo`):

- `schema` must be `1`.
- Every dependency `version` must be an exact pinned stable semver (`=major.minor.patch`).
- Optional fields: `default-features` (boolean) and `features` (array of distinct feature names).
- Reserved crate names (`purust-core`, `perceus-ptr`, `fancy-regex`, `mimalloc`, `tokio`, and `purs-*`) cannot be overridden.

## Single-threaded (`Rc`) vs multi-threaded (`Arc`)

Write FFI modules against `std::rc::Rc` by default. Whenever `Effect.Aff`,
`Effect.AVar`, async Node I/O, or async/threaded Rust FFI is reachable from
`--main` (or when `--threaded` is passed explicitly), `purust` automatically
rewrites `std::rc::Rc` to `std::sync::Arc` and closure bounds to
`Send + Sync + 'static` across generated crates (preserving string literals and
comments). Keep mutable state inside `std::sync::Mutex` so the same `.rs` file
compiles cleanly in both single-threaded and multi-threaded modes.
