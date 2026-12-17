# Known limitations

The following platform and feature boundaries apply to `purust 1.0.0`:

## Target platforms and toolchains

- Primary qualification platform: **macOS arm64 (Apple Silicon)** and **Linux
  x86_64/arm64**.
- **Windows** and **32-bit targets** are not currently supported.
- Building executables requires a local Rust toolchain (`rustc` + `cargo` 1.85+).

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

## Rust FFI and Cargo integration

- **Cargo manifest subset**: root `Cargo.toml` supports `[dependencies]`,
  `[workspace.dependencies]`, `[patch.*]` (including registry versions,
  `features`, `default-features`, `path`, `git`, `branch`/`tag`/`rev`,
  `package`, and `registry`), plus sibling `Cargo.lock` syncing; custom
  per-crate `build.rs` scripts or `[target.'cfg(...)'.dependencies]` tables
  are not parsed directly (wrap complex native builds in a local `path` crate).
- **Arity and type alignment**: idiomatic `.rs` bridges check PureScript vs.
  Rust parameter counts and emit a `compile_error!` when they disagree; exotic
  higher-rank or non-closed row types can always drop down to `purust_core::Value`
  or legacy `<Module>_<ident>` functions (see [Idiomatic Rust FFI](ffi-idiomatic.md)).
- **Multi-threaded (`Arc`) `Send + Sync` requirements**: when `Aff` or async
  FFI is reachable, `purust` rewrites `Rc` -> `Arc` across generated modules;
  custom FFI code that relies on non-`Send`/`Sync` types (such as raw `RefCell`
  inside captured closures) must use `Mutex` or thread-safe wrappers.

## Compilation speed and Cargo workspace layout

- `purust` emits a standalone Cargo workspace (`output/purust_output/`), grouping
  modules into balanced crates (`Purust.Workspace.Grouping`) while preserving
  modification timestamps on unchanged `.rs` and `Cargo.toml` files for fast
  incremental rebuilds. On large multi-hundred-module applications, a cold
  `--release` build with `lto = "thin"` spends most wall time in `rustc` / LLVM
  rather than `purust`. Use `--dev` during edit/compile loops.

## Ecosystem coverage

- Libraries with JavaScript FFI require a `purust-*` Rust port. Fifty-seven
  `purust-*` ports are currently maintained (pinned in
  [`bootstrap-sources.json`](../bootstrap-sources.json)). Pure PureScript
  packages from the PureScript Registry work directly without porting.
