# Writing Idiomatic Rust FFI

Implement a PureScript `foreign import` with ordinary Rust (`pub fn`, `pub async fn`, `pub const`, `Result<T, E>`, `Option<T>`, `&str`/`String`, local structs, and standard Rust closures) in a `.rs` file next to its `.purs` module.

`purust` inspects the full PureScript type from `tcorefn` / `mu` and automatically generates the bridge between PureScript's ABI and your Rust functions. Existing legacy `.rs` files using `<Module>_<ident>` function names continue to work unchanged (100% backwards-compatible).

## Legacy vs. idiomatic detection

- If a `.rs` file defines any function with the legacy module prefix (`<Module>_<ident>`), `purust` injects the file verbatim at the crate root (exact legacy behavior).
- Otherwise, `purust` wraps your `.rs` code inside a private `mod __purust_ffi { ... }`, re-exports declared `foreign import data` types at the crate root, and generates typed crate-root bridge functions `pub fn <Module>_<ident>(...)`.
- Your `.rs` file remains standard standalone Rust (`rust-analyzer`, `clippy`, and `#[cfg(test)]` modules work naturally).

## PureScript contracts

Every idiomatic `foreign import` maps to the right Rust ABI contract based on its PureScript signature (with zero `purust_core` imports required):

| Contract | PureScript import | Idiomatic Rust | Bridge behavior |
| --- | --- | --- | --- |
| **Constant** | `greeting :: String` | `pub const greeting: &str = "hi";` | Direct conversion on access |
| **Memoized value** | `config :: RawConfig` | `pub fn config() -> RawConfig` | Evaluated once per thread (`OnceCell`), preserving identity |
| **Pure function** | `add :: Int -> Int -> Int` | `pub fn add(a: i32, b: i32) -> i32` | Direct unboxed call |
| **Sync `Effect`** | `read :: Handle -> Effect String` | `pub fn read(h: &mut Handle) -> Result<String, io::Error>` | Automatically wrapped in a lazy, replayable `Effect` thunk; any `Err(e)` (`E: Display`) raises a catchable PureScript `Error` |
| **Uncurried `FnN` / `EffectFnN`** | `run :: EffectFn2 Int String Int` | `pub fn run(n: i64, s: &str) -> Result<i64, io::Error>` | Wrapped in `Value::FuncN`; `EffectFnN` propagates any `Err(e)` (`E: Display`) |
| **Async `EffectFnAff`** | `fetch :: String -> EffectFnAff String` | `pub async fn fetch(url: &str) -> Result<String, reqwest::Error>` | Spawned on Tokio via `purust_core::aff`; any `Err(e)` (`E: Display + Send + 'static`) rejects `Aff` directly (no `.map_err(|e| e.to_string())` needed) |
| **Async `EffectFnAff` (cooperative cancel)** | `wait :: EffectFnAff String` | `pub async fn wait(cancel: tokio::sync::oneshot::Receiver<()>) -> Result<String, Error>` or `Arc<AtomicBool>` | Standard Tokio `oneshot::Receiver<()>` (awaitable in `tokio::select!`) or `std::sync::Arc<AtomicBool>` injected as optional 1st param with zero `purust_core` import (`purust_core::CancelToken` also supported) |
| **Async `EffectFnAff` (sync pre-spawn)** | `query :: Handle -> String -> EffectFnAff (Array Foreign)` | `pub fn query(h: &Handle, sql: &str) -> Pin<Box<dyn Future<Output = Result<Option<serde_json::Value>, String>> + Send>>` | Runs pre-spawn setup synchronously in call order before spawning the returned future |
| **Async `EffectFnAff` (background task)** | `consume :: Channel -> String -> EffectFn1 String Unit -> EffectFnAff Unit` | `pub async fn consume(ch: &Channel, q: &str, cb: impl Fn(String) -> BoxFuture<Result<(), String>> + Send + Sync + 'static) -> Result<BoxFuture<Result<(), BoxError>>, E>` | Spawns the returned background future onto the `Aff` runtime and dispatches async callbacks serially on the `Aff` microtask context |
| **Sync `EffectFnAff`** | `hash :: String -> EffectFnAff String` | `pub fn hash(input: &str) -> String` | Runs synchronously via `purust_core::aff::from_sync` (zero Tokio spawn; supports borrowed `&str` / `&[T]` returns under locks) |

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
| `String` | `&str`, `String`, `&String`, `Cow<'_, str>`, `Box<str>`, `Rc<str>`, `Arc<str>`, `impl AsRef<str>`, `impl Into<String>`, `&[u16]`, `Vec<u16>`, `Box<[u16]>`, `Cow<'_, [u16]>`, `impl AsRef<[u16]>` | `String`, `&str`, `Cow<'_, str>`, `Box<str>`, `Rc<str>`, `Arc<str>`, `impl AsRef<str>`, `impl Into<String>`, `Vec<u16>`, `&[u16]`, `Box<[u16]>`, `Cow<'_, [u16]>` | **UTF-8 by default** (zero-alloc `Cow` for ASCII/BMP). Use `&[u16]` / `Vec<u16>` for lossless UTF-16 code units with zero `purust_core` imports (lone surrogates preserved). |
| `Int` | `i64`, `i32`, `isize`, `u64`, `u32`, `u16`, `u8`, `usize` | same | PureScript 32-bit `Int` carried in `i64` |
| `Number` | `f64`, `f32` | `f64`, `f32` | IEEE-754 floating point |
| `Boolean` | `bool` | `bool` | Native boolean |
| `Char` | `char` | `char` | Native Rust char (UTF-16 code unit) |
| `Unit` | `()` | `()` (or omitted) | Maps to `Value::Unit` inside `Effect` / `Aff` |
| `Maybe a` | `Option<T>` | `Option<T>` | Supports `Option<&str>`, `Option<&[T]>`, `Option<&H>`, `Option<&mut H>` |
| `Nullable a` | `Option<T>` | `Option<T>` | Bridges `Data.Nullable.Nullable` automatically |
| `Either l r` | `Result<R, L>` | `Result<R, L>` | `Ok` ↔ `Right`, `Err` ↔ `Left` |
| `Tuple a b` | `(A, B)` | `(A, B)` | Bridges `Data.Tuple.Tuple` automatically (supports borrowed elements such as `(&str, i32)`) |
| `Array a` | `&[T]`, `Vec<T>`, `&Vec<T>`, `Box<[T]>`, `Rc<[T]>`, `Arc<[T]>`, `Cow<'_, [T]>`, `impl AsRef<[T]>`, `impl IntoIterator<Item = T>` | `Vec<T>`, `&[T]`, `Box<[T]>`, `Rc<[T]>`, `Arc<[T]>`, `Cow<'_, [T]>`, `impl IntoIterator<Item = T>` | Zero-copy slice borrow on `&[i64]`, `&[i32]`, `&[f64]`, `&[Value]`, and `Cow<'_, [T]>`; `&[T]` returns convert before lock guards drop |
| Closed `{ ... }` record | `MyStruct`, `&MyStruct` | `MyStruct` | Local `pub struct`; matches exact `camelCase` or unambiguous `snake_case` fields, including nested structs |
| `foreign import data H` | `&H`, `&mut H`, `H`, `Option<&H>`, `Option<&mut H>`, `Arc<H>`, `Rc<H>` | `H`, `Arc<H>`, `Rc<H>` | Read-only `&H` stays unwrapped (`Rc<H>` / `Arc<H>`). `&mut H` and consuming `H` in `Effect` / `EffectFnAff` get automatic `RefCell` / `Mutex` / `Option` wrappers (see below). |
| `Foreign` (JSON / JS values) | `serde_json::Value`, `&serde_json::Value`, `Option<serde_json::Value>`, `Option<&serde_json::Value>`, `&Option<serde_json::Value>` | `serde_json::Value`, `Option<serde_json::Value>` | Inline helpers emitted only in crates referencing `serde_json::Value`; `Option<serde_json::Value>` distinguishes JS `undefined` (`None`) from JSON `null` (`Some(Value::Null)`) |
| `a -> Effect b`, `EffectFnN`, `a -> b` | `impl Fn(...) -> ...`, `impl Fn(...) -> Pin<Box<dyn Future<Output = Result<R, E>> + Send>>` | - | Converts UTF-8/JSON/opaque args and runs returned `Effect` thunks; async callbacks returning `Pin<Box<dyn Future<...>>>` dispatch serially on the `Aff` microtask context |
| Polymorphic `forall a. ...` | Generic `<T>` / `<T: Clone>`, `Box<dyn std::any::Any [+ Send + Sync]>`, `Arc<dyn Any + Send + Sync>`, `purust_core::Value`, `&Value` | `T`, `Box<dyn std::any::Any [+ Send + Sync]>`, `purust_core::Value` | Generic `<T>` and `Box<dyn Any>` pass any PureScript value (including ADTs and closures) opaquely with zero `purust_core` imports and automatically unbox concrete return ABIs |

## Mutable handles (`&mut H`) and consuming functions (`H` by value)

Opaque handles (`foreign import data H`) can use ordinary Rust `&mut H` and by-value `H` inside `Effect`, `EffectFnN`, and `EffectFnAff` without manual `RefCell`, `Mutex`, or `Option` wrappers:

```rust
pub struct Counter { n: i64 }

pub fn newCounter() -> Counter { Counter { n: 0 } }
pub fn add(c: &mut Counter, delta: i64) { c.n += delta; }
pub fn finish(c: Counter) -> i64 { c.n } // consumes c at most once
```

How `purust` manages the wrapper automatically:

- **Read-only (`&H` only)**: zero wrapper (`Rc<H>` / `Arc<H>` directly, zero runtime overhead).
- **Mutable (`&mut H` in `Effect` / `EffectFnAff`)**: `purust` wraps `H` automatically in `std::cell::RefCell<H>` (sync `Rc` builds), `std::sync::Mutex<H>` (threaded `Arc` builds when no `async fn` borrows `&H`/`&mut H`), or `tokio::sync::Mutex<H>` (when an `async fn` borrows `&H`/`&mut H`). Borrowed returns (`-> &str`, `-> &[T]`) are copied into PureScript values before the guard drops.
- **Mutable + consuming (`&mut H` plus a by-value `H` parameter in `Effect` / `EffectFnAff`, when `H` does not derive/impl `Clone` or `Copy`)**: `purust` automatically wraps `H` in `Option<H>` inside the lock so consuming methods (`finalize(h: Hasher)`, `commit(tx: Tx)`) move `H` out at most once, releasing the lock before `.await`. Duplicate or post-consume calls raise a catchable `"H already consumed"` error.
- **One-shot consumption without `&mut H` (`// purust:consume`)**: place `// purust:consume` above a `pub struct` / `pub type` / `pub use` (or above the consuming `pub fn`) for non-`Clone` one-shot types such as `oneshot::Sender` that have no `&mut H` methods. Without `// purust:consume`, by-value handles stay cloned (`Clone` / `Copy`), preserving reuse for value handles like IDs.
- **Safety guards**: same-call aliasing (e.g. `merge s s` taking `(&mut H, &H)`) and callback reentrancy fail cleanly with `"H is already borrowed"` without deadlocking or poisoning a mutex.

## Compile-time diagnostics

`purust` emits explicit Rust `compile_error!` diagnostics for common FFI mismatches:

- **Arity mismatch**: when a Rust function's parameter count disagrees with its PureScript `foreign import` declaration (excluding an optional leading cancel parameter on `EffectFnAff`), naming both `Mod.ident` and `pub fn ...`.
- **Pure `&mut`**: taking `&mut H` or `Option<&mut H>` in a pure PureScript function (outside `Effect`, `EffectFnN`, or `EffectFnAff`).
- **Mutable slices/vectors on immutable `Array`**: taking `&mut [T]` or `&mut Vec<T>` for an immutable PureScript `Array` (use `&[T]` or `Vec<T>`, or wrap mutable state in an opaque `foreign import data` handle).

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

### Low-level `purust_core` escape hatches (optional)

Most `.rs` FFI files need zero `purust_core` imports. For low-level event streams, message consumers, and custom callbacks, `purust_core` also provides reusable primitives (requiring no `Purs_Effect_Aff` boilerplate):

- `purust_core::Error` (`PurustExceptionError`): canonical exception type shared with `Effect.Exception`, with `Error::new(msg)`, `Error::with_name(name, msg)`, `From<&str>`, `From<String>`, `From<std::io::Error>`, `From<Box<dyn Error + Send + Sync>>`, and `purust_core::try_catch`.
- `purust_core::CancelToken` / `CancelGuard`: `Clone + Send + Sync` cancellation token with `cancelled().await`, `is_cancelled()`, and `on_cancel(...)`.
- `purust_core::aff::spawn_background(future)`: spawns a long-lived background task tracked by the `Aff` runtime (errors surface on the microtask queue).
- `purust_core::aff::run_on_microtask(action).await`: runs a PureScript `Effect` callback serially on the `Aff` microtask checkpoint and returns `Result<R, Arc<PurustExceptionError>>` so exceptions can abort before acknowledging a message (e.g. RabbitMQ `delivery.ack()`).
- `purust_core::aff::from_future_with`, `from_future`, `from_sync_with`, `from_sync`, `from_callback`: low-level `EffectFnAff` constructors.
- `purust_core::RawString`: lossless UTF-16 string opt-out wrapper.
- `Value` helpers: `Value::from_utf8(&str)`, `val.as_utf8()`, `val.is_null()`, `val.is_unit()`, `Value::record(...)`, `val.any_record_fields()`, `val.with_record_field(key, value)`.

## External Cargo crates

Official `purust-*` libraries need **zero `Cargo.toml`** (`purust` includes built-in defaults for their crates, including `tokio`, `uuid`, `rand`, `ryu-js`, `libc`, `native-tls`, `num-bigint-dig`, `num-traits`, `fancy-regex`, and `regex-automata`).

To use third-party crates in your own `.rs` FFI files, declare them in a single standard root `Cargo.toml` (or pass `--cargo-toml <path>`):

```toml
[dependencies]
serde_json = "1.0"
tokio-postgres = "=0.7.18"
```

`purust` scans `.rs` FFI files for external crate references, wires `[workspace.dependencies]` and per-crate `{ workspace = true }` entries automatically, rebases relative `path` dependencies and `[patch.*]` entries, syncs any sibling `Cargo.lock`, respects your overrides (merging required `Aff` features for `tokio`), and reports missing crates at compile time.

See [Ownership, mutability, and linearity in Rust FFI](ffi-ownership.md) for wrapping `&mut self`, non-`Clone` consuming `self` APIs, rank-2 scoped handles, and `QualifiedDo` state machines, and [Rust FFI & Cargo reference](ffi.md) for full `Cargo.toml` resolution rules and low-level ABI details.
