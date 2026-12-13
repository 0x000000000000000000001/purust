# Writing Idiomatic Rust FFI

Implement a PureScript `foreign import` with ordinary Rust (`pub fn`, `pub async fn`, `pub const`, `Result<T, E>`, `Option<T>`, `&str`/`String`, local structs, and standard Rust closures) in a `.rs` file next to its `.purs` module.

`purust` inspects the full PureScript type from `tcorefn` / `mu` and automatically generates the bridge between PureScript's ABI and your Rust functions. Existing legacy `.rs` files using `<Module>_<ident>` function names continue to work unchanged (100% backwards-compatible).

## Legacy vs. idiomatic detection

- If a `.rs` file defines any function with the legacy module prefix (`<Module>_<ident>`), `purust` injects the file verbatim at the crate root (exact legacy behavior).
- Otherwise, `purust` wraps your `.rs` code inside a private `mod __purust_ffi { ... }`, re-exports declared `foreign import data` types at the crate root, and generates typed crate-root bridge functions `pub fn <Module>_<ident>(...)`.
- Your `.rs` file remains standard standalone Rust (`rust-analyzer`, `clippy`, and `#[cfg(test)]` modules work naturally).

## PureScript contracts

Every idiomatic `foreign import` maps to one of **five contracts** based on its PureScript return type:

| Contract | PureScript import | Idiomatic Rust | Bridge behavior |
| --- | --- | --- | --- |
| **Constant** | `greeting :: String` | `pub const greeting: &str = "hi";` | Direct conversion on access |
| **Memoized value** | `config :: RawConfig` | `pub fn config() -> RawConfig` | Evaluated once per thread (`OnceCell`), preserving identity |
| **Pure function** | `add :: Int -> Int -> Int` | `pub fn add(a: i32, b: i32) -> i32` | Direct unboxed call |
| **Sync `Effect`** | `read :: Handle -> Effect String` | `pub fn read(h: &Handle) -> Result<String, io::Error>` | Automatically wrapped in a lazy, replayable `Effect` thunk; `Err(e)` raises a catchable PureScript `Error` |
| **Uncurried `FnN` / `EffectFnN`** | `run :: EffectFn2 Int String Int` | `pub fn run(n: i64, s: &str) -> Result<i64, Error>` | Wrapped in `Value::FuncN`; `EffectFnN` propagates `Err(e)` |
| **Async `EffectFnAff`** | `fetch :: String -> EffectFnAff String` | `pub async fn fetch(url: &str) -> Result<String, Error>` | Spawned on Tokio via `purust_core::aff`; `Err(e)` rejects `Aff` |
| **Async `EffectFnAff` (cooperative cancel)** | `wait :: EffectFnAff String` | `pub async fn wait(cancel: tokio::sync::oneshot::Receiver<()>) -> Result<String, Error>` or `Arc<AtomicBool>` | Standard Tokio `oneshot::Receiver<()>` (awaitable in `tokio::select!`) or `std::sync::Arc<AtomicBool>` injected as optional 1st param with zero `purust_core` import (`purust_core::CancelToken` also supported) |
| **Async `EffectFnAff` (sync pre-spawn)** | `query :: Handle -> String -> EffectFnAff Value` | `pub fn query(h: &Handle, sql: &str) -> impl Future<Output = Result<Value, Error>> + Send + 'static` | Runs pre-spawn setup synchronously in call order before spawning the returned future |
| **Sync `EffectFnAff`** | `hash :: String -> EffectFnAff String` | `pub fn hash(input: &str) -> String` | Runs synchronously via `purust_core::aff::from_sync_with` (zero Tokio spawn) |

### Minimal example

`src/Greet.purs`:

```purescript
module Greet where

import Prelude
import Effect (Effect)
import Effect.Aff.Compat (EffectFnAff)

foreign import greeting :: String
foreign import addInts :: Int -> Int -> Int
foreign import printLine :: String -> Effect Unit
foreign import fetchName :: String -> EffectFnAff String
```

`src/Greet.rs`:

```rust
pub const greeting: &str = "Hello 🦀";

pub fn addInts(a: i32, b: i32) -> i32 {
    a.wrapping_add(b)
}

pub fn printLine(message: &str) {
    println!("{message}");
}

pub async fn fetchName(id: &str) -> Result<String, String> {
    if id.is_empty() {
        Err("empty id".to_owned())
    } else {
        Ok(format!("user:{id}"))
    }
}
```

## Type mapping

| PureScript type | Idiomatic Rust parameter | Idiomatic Rust return | Notes |
| --- | --- | --- | --- |
| `String` | `&str`, `String` | `String`, `&str` | **UTF-8 by default** (zero-alloc `Cow` for ASCII/BMP). Use `purust_core::RawString` / `&RawString` to opt out for lossless UTF-16 code units. |
| `Int` | `i64`, `i32`, `isize`, `u64`, `u32`, `u16`, `u8`, `usize` | same | PureScript 32-bit `Int` carried in `i64` |
| `Number` | `f64`, `f32` | `f64`, `f32` | IEEE-754 floating point |
| `Boolean` | `bool` | `bool` | Native boolean |
| `Char` | `char` | `char` | Native Rust char (UTF-16 code unit) |
| `Unit` | `()` | `()` (or omitted) | Maps to `Value::Unit` inside `Effect` / `Aff` |
| `Maybe a` | `Option<T>` | `Option<T>` | Supports `Option<&str>`, `Option<&[T]>`, `Option<&T>` |
| `Nullable a` | `Option<T>` | `Option<T>` | Bridges `Data.Nullable.Nullable` automatically |
| `Either l r` | `Result<R, L>` | `Result<R, L>` | `Ok` ↔ `Right`, `Err` ↔ `Left` |
| `Tuple a b` | `(A, B)` | `(A, B)` | Bridges `Data.Tuple.Tuple` automatically (supports borrowed elements such as `(&str, i32)`) |
| `Array a` | `Vec<T>`, `&[T]` | `Vec<T>` | Fast `IntArray` path for `Vec<i64>` / `&[i64]` |
| Closed `{ ... }` record | `MyStruct`, `&MyStruct` | `MyStruct` | Local `pub struct`; matches exact `camelCase` or unambiguous `snake_case` fields, including nested structs |
| `foreign import data H` | `&H`, `Arc<H>`, `Rc<H>`, `H` | `H`, `Arc<H>`, `Rc<H>` | Works for monomorphic, parameterized (`Handle s t`), and type-synonym handles |
| `a -> Effect b`, `EffectFnN`, `a -> b` | `impl Fn(...) -> ...` | - | Automatically converts UTF-8 args and runs returned `Effect` thunks |
| Polymorphic `forall a. ...` | Generic `<T>` / `<T: Clone>`, `purust_core::Value`, `&Value` | `T`, `purust_core::Value` | Generic Rust type parameters (e.g. `pub fn firstOr<T: Clone>(fallback: T, xs: &[T]) -> T`, `swapPair<A, B>`) automatically instantiate to `purust_core::Value` |

## Compile-time diagnostics

When an idiomatic Rust function's parameter count disagrees with its PureScript
`foreign import` declaration (excluding an optional leading `CancelToken` on
`EffectFnAff`), `purust` emits an explicit Rust `compile_error!` naming both
sides (`Mod.ident` and `pub fn ...`) so mismatches fail cleanly at compile time.

## Reserved Rust keywords

PureScript identifiers that collide with Rust keywords can be exported in three ways:

1. **Raw identifiers** (standard Rust, recommended for most keywords):
   ```rust
   pub fn r#match(input: &str) -> String { ... }
   pub fn r#type(n: i64) -> i64 { ... }
   ```
2. **Comment directive** (works for `self`, `Self`, `super`, `crate`, primes like `foo'`, or custom Rust names):
   ```rust
   // purust:export self
   pub fn ps_self(n: i64) -> i64 { n }
   ```
3. **Export attribute** (stripped before compilation):
   ```rust
   #[purust(name = "crate")]
   pub fn ps_crate(n: i32) -> i32 { n + 100 }

   #[purust_export("super")]
   pub fn ps_super(s: &str) -> String { s.to_owned() }
   ```

## Cancellation and `Aff` runtime primitives

When an `EffectFnAff` fiber is killed:

- **Default (no extra parameter, recommended)**: `purust` calls Tokio's `abort()` on the task and guarantees one winner. Standard Rust `Drop` guards run on abort with zero `purust_core` imports.
- **Cooperative async cleanup (`tokio::sync::oneshot::Receiver<()>`)**: add a leading `cancel: tokio::sync::oneshot::Receiver<()>` parameter (does not count toward PureScript arity). `purust` signals the channel instead of hard-aborting, letting you run async cleanup (`rollback().await`, `nack().await`) inside `tokio::select!` with zero `purust_core` imports:
  ```rust
  use tokio::sync::oneshot;

  pub async fn waitJob(cancel: oneshot::Receiver<()>, id: &str) -> Result<String, String> {
      tokio::select! {
          _ = cancel => Err("cancelled".into()),
          res = run_job(id) => res,
      }
  }
  ```
- **Cooperative polling (`std::sync::Arc<std::sync::atomic::AtomicBool>` / `&AtomicBool`)**: pure Rust `std` opt-in for CPU or sync polling loops without importing `tokio` or `purust_core`.
- **`purust_core::CancelToken` / `&CancelToken`**: also supported as a leading parameter when using lower-level `purust_core` callbacks (`on_cancel`, `cancelled().await`).

For low-level event streams, message consumers, and custom callbacks, `purust_core` also provides reusable primitives (requiring no `Purs_Effect_Aff` boilerplate):

- `purust_core::Error` (`PurustExceptionError`): canonical exception type shared with `Effect.Exception`, with `Error::new(msg)`, `Error::with_name(name, msg)`, `From<&str>`, `From<String>`, `From<std::io::Error>`, `From<Box<dyn Error + Send + Sync>>`, and `purust_core::try_catch`.
- `purust_core::CancelToken` / `CancelGuard`: `Clone + Send + Sync` cancellation token with `cancelled().await`, `is_cancelled()`, and `on_cancel(...)`.
- `purust_core::aff::spawn_background(future)`: spawns a long-lived background task tracked by the `Aff` runtime (errors surface on the microtask queue).
- `purust_core::aff::run_on_microtask(action).await`: runs a PureScript `Effect` callback serially on the `Aff` microtask checkpoint and returns `Result<R, Arc<PurustExceptionError>>` so exceptions can abort before acknowledging a message (e.g. RabbitMQ `delivery.ack()`).
- `purust_core::aff::from_future_with`, `from_future`, `from_sync_with`, `from_sync`, `from_callback`: low-level `EffectFnAff` constructors.
- `purust_core::RawString`: lossless UTF-16 string opt-out wrapper.
- `Value` helpers: `Value::from_utf8(&str)`, `val.as_utf8()`, `val.is_null()`, `val.is_unit()`, `Value::record(...)`, `val.any_record_fields()`, `val.with_record_field(key, value)`.

See [Ownership, mutability, and linearity in Rust FFI](ffi-ownership.md) for wrapping `&mut self`, non-`Clone` consuming `self` APIs, rank-2 scoped handles, and `QualifiedDo` state machines, and [Rust FFI (legacy & Cargo sidecars)](ffi.md) for `.rs.cargo.json` dependency declarations and low-level ABI details.
