# Known limitations and runtime model

The following platform, runtime, and feature boundaries apply to `purust`:

## Target platforms and toolchains

- Primary qualification platforms: **macOS arm64 (Apple Silicon)** and **Linux
  x86_64/arm64**.
- **Windows** and **32-bit targets** are not currently supported.
- Building executables requires a local Rust toolchain (`rustc` + `cargo` 1.85+).

## Memory management and reference cycles

- **Deterministic Perceus reference counting (no cycle collector):** `purust`
  manages heap memory with `Rc` (or `Arc` in threaded builds) and in-place reuse
  (`perceus_ptr`), with zero tracing garbage collector. Pure immutable PureScript
  data structures are acyclic by construction and are freed deterministically.
  However, reference cycles constructed through mutable cells (`Effect.Ref`,
  `STRef`, or self-referential closures captured in long-lived callbacks/emitters)
  are **not** collected automatically. In long-running services or daemons, break
  mutable reference cycles explicitly on teardown.
- **Internal runtime `unsafe` vs user/FFI code:** idiomatic Rust FFI and user
  handle ownership patterns require zero `unsafe` in user code (see
  [Ownership, mutability, and linearity](ffi-ownership.md)). The generated
  runtime (`purust_core` and `perceus_ptr`) encapsulates `unsafe` internally for
  compact 24-byte `Value` representation, Perceus pointer reuse, and `Send`/`Sync`
  implementations in threaded mode.

## Recursion and stack sizing (`PURUST_STACK_SIZE`)

- Strict evaluation means non-tail recursion uses the native OS thread stack
  (unlike GHC's heap-allocated growable stack).
- Compiled binaries spawn the entrypoint on a dedicated `purust-main` thread
  with a **1 GiB** default stack, configurable at runtime via
  `PURUST_STACK_SIZE=<bytes>` (for example `PURUST_STACK_SIZE=67108864` for 64 MiB).
- `Effect.Aff` worker threads use a **256 MiB** stack, while plain OS threads
  spawned from custom FFI inherit the platform default (typically 8 MiB).
- For arbitrarily deep graphs or lists, prefer tail recursion
  (`Control.Monad.Rec.Class`) or an explicit heap worklist.

## Language and frontend

- **Embedded `mu` vs external typed `purs` fork**: Standalone builds use the
  embedded `mu` PureScript frontend. A small number of upstream PureScript edge
  cases (for example unannotated `Partial` inference inside complex `do` blocks)
  may still differ from the Haskell `purs` fork; pass `--from-corefn` with
  pre-generated TAST output from the typed `purs` fork as a fallback when needed.
- **Standard upstream `purs` CoreFn is not compatible**: `purust --from-corefn`
  requires the typed CoreFn (`tcorefn`) emitted by `mu` or our typed `purs` fork
  (`ann.type`, `dataDecls`, `classDecls`, `TypeApp`). Standard upstream `corefn.json`
  files are ignored automatically when `mu` runs.

## Rust FFI, threading, and Cargo integration

- **Automatic `Rc` -> `Arc` detection**: whenever `Effect.Aff`, `Effect.AVar`,
  async Node I/O, or async/threaded Rust FFI (`pub async fn`, `tokio::`,
  `std::thread`, `thread::spawn`, `rayon::`) is reachable from `--main`, `purust`
  automatically switches the whole workspace from `Rc` to `Arc` + `Send + Sync`.
  Custom FFI code that relies on non-`Send`/`Sync` types (such as raw `RefCell`
  inside captured closures) must use `Mutex` or thread-safe wrappers. Pass
  `--single-threaded` (or `--threaded`) to override auto-detection explicitly.
- **Cargo manifest subset and `--locked`**: root `Cargo.toml` supports
  `[dependencies]`, `[workspace.dependencies]`, `[patch.*]` (including registry
  versions, `features`, `default-features`, `path`, `git`, `branch`/`tag`/`rev`,
  `package`, and `registry`), plus root `Cargo.lock` syncing (even for projects
  without a root `Cargo.toml`). Pass `--locked` to enforce `cargo build --locked`
  for reproducible, non-floating builds. Custom per-crate `build.rs` scripts or
  `[target.'cfg(...)'.dependencies]` tables are not parsed directly (wrap complex
  native builds in a local `path` crate).
- **Arity and type alignment**: idiomatic `.rs` bridges check PureScript vs.
  Rust parameter counts and emit a `compile_error!` when they disagree; exotic
  higher-rank or non-closed row types can always drop down to `purust_core::Value`
  or legacy `<Module>_<ident>` functions (see [Idiomatic Rust FFI](ffi-idiomatic.md)).

## Cross-compilation, static builds, and license notices

- **Cross-compilation and static `musl` binaries**: `purust --out <dir>` emits a
  standard Cargo workspace with no `purust`-specific linker magic. Cross-compile
  or produce static binaries directly with Cargo, for example:

  ```bash
  purust --main Main --out output/purust_output
  cargo build --release --locked \
    --manifest-path output/purust_output/Cargo.toml \
    --target aarch64-unknown-linux-musl
  ```

  Ensure the matching `rustup` target and C cross-compiler/linker (for `mimalloc`)
  are installed on the build host.
- **Third-party notices in compiled binaries**: compiled executables statically
  link `purust_core`, `perceus_ptr`, `mimalloc`, and any used `purust-*` library
  ports or Cargo crates. When distributing compiled binaries, include the
  applicable notices (see [`THIRD_PARTY_NOTICES.md`](../THIRD_PARTY_NOTICES.md)).

## Compilation speed and binary sizes

- `purust` emits a standalone Cargo workspace (`output/purust_output/`), grouping
  modules into balanced crates (`Purust.Workspace.Grouping`) while preserving
  modification timestamps on unchanged `.rs` and `Cargo.toml` files for fast
  incremental rebuilds. On large multi-hundred-module applications, a cold
  `--release` build with `lto = "thin"` spends most wall time in `rustc` / LLVM
  rather than `purust`. Use `--dev` during edit/compile loops.
- **Compiler binary size vs user executables**: typical stripped user binaries
  compiled by `purust` are ~0.8 MB (hello world) to ~3.5-7 MB (full CLI/app with
  stdlibs). By contrast, the prebuilt self-hosted `purust` compiler binary itself
  (`bin/purust-native`, ~300 MB stripped, down from ~440 MB in `v1.0.0`) embeds
  the full self-hosted toolchain (`mu` + `purescript-backend-optimizer` + `purust`
  + `purwgsl`, 653 modules emitting ~1.95M lines of specialized Rust, 1,678 record
  layouts, and unwind tables for `Effect.Exception.try`) compiled at `opt-level = 3`.
  When building `purust-native` from source, `PURUST_NATIVE_OPT_LEVEL` (`1`, `2`,
  `3`, `s`) trades compiler throughput against binary size.

## Ecosystem coverage

- Libraries with JavaScript FFI require a `purust-*` Rust port. Fifty-seven
  `purust-*` ports are currently maintained (pinned in
  [`bootstrap-sources.json`](../bootstrap-sources.json)). Pure PureScript
  packages from the PureScript Registry work directly without porting.
