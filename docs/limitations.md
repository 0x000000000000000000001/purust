# Known limitations

`purust` is under active development. The following limitations reflect the
current implementation:

## Target platforms and toolchains

- Primary qualification platform: **macOS arm64 (Apple Silicon)** and **Linux
  x86_64/arm64**.
- **Windows** and **32-bit targets** are not currently supported.
- Building executables requires a local Rust toolchain (`rustc` + `cargo` 1.80+).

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

- **Manual Rust FFI signatures**: Unlike `gopurs`'s automatic Go bridge
  generator, `purust` FFI modules currently implement the `Module_ident` functions
  directly in `.rs` files (see [Rust FFI guide](ffi.md)).
- **Pinned Cargo dependencies only**: `<Module>.rs.cargo.json` supports exact
  semver crates.io dependencies (`=major.minor.patch`) with `features` and
  `default-features`; git/path dependencies and custom Cargo build scripts are
  not declared through schema 1.
- **`--threaded` source rewriting**: `--threaded` rewrites `Rc` -> `Arc` across
  generated modules; FFI code that relies on non-`Send`/`Sync` types (such as
  raw `RefCell` inside captured closures) must use `Mutex` or thread-safe
  wrappers to compile under `--threaded`.

## Compilation speed and Cargo workspace layout

- `purust` emits one Cargo crate per PureScript module (`Purs_<Module>`). While
  unchanged `.rs` and `Cargo.toml` files preserve mtimes for fast incremental
  rebuilds, a cold `--release` build with `lto = "thin"` on large multi-hundred
  module applications spends most wall time in `rustc` / LLVM rather than
  `purust`. Use `--dev` during edit/compile loops.

## Ecosystem coverage

- Libraries with JavaScript FFI require a `purust-*` Rust port. Fifty-seven
  `purust-*` ports are currently maintained (pinned in
  [`bootstrap-sources.json`](../bootstrap-sources.json)). Pure PureScript
  packages from the PureScript Registry work directly without porting.
