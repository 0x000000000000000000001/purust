# Low-level Rust FFI & Cargo reference

> **Recommended:** For new FFI modules, start with the [Idiomatic Rust FFI guide](ffi-idiomatic.md): write plain `pub fn`, `pub async fn`, `pub const`, `&H` / `&mut H` / consuming `H`, `Result<T, E>`, `Option<T>`, `&[T]`, UTF-8 `&str`/`String`, and local structs with zero `purust_core` imports, zero module prefixes, and zero `Effect`/`EffectFnAff` boilerplate. This page documents the low-level legacy prefixed ABI (still 100% supported) and root `Cargo.toml` crate dependency resolution.

Place a `.rs` file next to your PureScript module (e.g. `src/Greet.purs` +
`src/Greet.rs`) to implement `foreign import` declarations directly in Rust.
`purust` compiles the `.rs` file inside the generated `Purs_<Module>` crate, so
it optimizes alongside generated PureScript code with full LLVM inlining and
thin LTO.

## Legacy prefixed ABI naming convention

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

## Adding Cargo crate dependencies

Pure PureScript projects using official `purust-*` libraries need **zero `Cargo.toml`**: `purust` ships built-in defaults for the crates used by the official `purust-*` stdlib (`libc`, `rustls`, `rustls-pki-types`, `webpki-roots`, `ryu-js`, `num-bigint-dig`, `num-traits`, `rand`, `uuid`, `fancy-regex`, `regex-automata`, and `tokio`).

To use third-party crates from crates.io, git, or local paths in your own `.rs` FFI modules, declare them in a single standard `Cargo.toml` at your project root (or pass `--cargo-toml <path>`):

```toml
[dependencies]
serde_json = "1.0"
tokio-postgres = "=0.7.18"
xxhash-rust = { version = "=0.8.15", default-features = false, features = ["xxh64"] }
my-local-helper = { path = "./crates/my-local-helper" }
```

How `purust` resolves dependencies (implemented in `Purust.Cargo.Toml` and `Purust.Cargo.Deps`):

- `purust` scans each `.rs` FFI file for external crate references (`use foo::...`, `extern crate foo`, `foo::...`), places every referenced crate into `[workspace.dependencies]` of `output/purust_output/Cargo.toml`, and attaches `foo = { workspace = true }` only to the generated crates that reference it.
- Your root `Cargo.toml` always takes precedence over the built-in stdlib defaults. If you declare `tokio` with custom version or features, `purust` preserves your entry and merges the features required by `Effect.Aff` (`rt-multi-thread`, `time`, `sync`, `macros`).
- Relative `path = "..."` dependencies and `[patch.*]` entries are rebased automatically so the generated workspace compiles cleanly.
- If a `Cargo.lock` sits at your project root (next to `Cargo.toml`, or at `./Cargo.lock` for zero-`Cargo.toml` projects), `purust` syncs it into `output/purust_output/Cargo.lock` whenever missing or updated. Pass `--locked` to enforce `cargo build --locked` against that lockfile.
- If an `.rs` file references a crate absent from both `Cargo.toml` and the built-in stdlib catalog, `purust` fails at compile time with an actionable error telling you which crate and `.rs` file are missing.
- Reserved internal workspace crate names (`purust-core`, `perceus-ptr`, and `purs-*`) cannot be overridden. Legacy `<Module>.rs.cargo.json` sidecars are no longer supported; move their entries into root `Cargo.toml` and delete the sidecars.

## Single-threaded (`Rc`) vs multi-threaded (`Arc`)

Write FFI modules against `std::rc::Rc` by default. Whenever `Effect.Aff`,
`Effect.AVar`, async Node I/O, or async/threaded Rust FFI is reachable from
`--main` (or when `--threaded` is passed explicitly), `purust` automatically
rewrites `std::rc::Rc` to `std::sync::Arc` and closure bounds to
`Send + Sync + 'static` across generated crates (preserving string literals and
comments). Keep mutable state inside `std::sync::Mutex` so the same `.rs` file
compiles cleanly in both single-threaded and multi-threaded modes.
