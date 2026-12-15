# Troubleshooting and FAQ

## Common errors

### `No PureScript sources found`

`purust` did not find a `spago.yaml`, `--sources` glob, or pre-generated
`output/*/corefn.json` in the current directory.

- To start a new project: run `purust init hello && cd hello`.
- In an existing project without `spago.yaml`: pass `--sources "src/**/*.purs"`.
- In a Spago project: verify `spago.yaml` exists and run `spago fetch` if
  registry packages in `.spago/` have not been fetched yet.

### `purust-native` not found (launcher falls back to JS host)

`bin/purust` prefers `bin/purust-native`, and automatically falls back to
`bin/purust.js` with a warning on stderr if `bin/purust-native` is absent:

```text
[purust] note: bin/purust-native not found; falling back to Node.js host (bin/purust.js).
```

To build the native binary, run `npm run build:native` (see
[Bootstrap](bootstrap.md)). To silence the fallback notice when intentionally
running on Node.js, set `PURUST_JS=1`.

### `cargo build` fails with missing FFI symbol (`cannot find function ...`)

A PureScript module declares `foreign import foo`, and `purust` did not find a
matching idiomatic `pub fn foo` (or legacy `pub fn Module_Name_foo`) in a
companion `.rs` file.

1. Check that `<Module>.rs` sits directly beside `<Module>.purs`, or pass
   `--ffi-dir <dir>` pointing to the root containing the FFI files.
2. Verify the package (and its transitive FFI dependencies) is overridden with
   its `purust-*` Rust port in `spago.yaml` (standard upstream registry packages
   only ship `.js` FFI; see the [Libraries guide](libraries.md) for all 57
   pinned ports).
3. Verify the Rust item is `pub` and matches the PureScript `foreign import`
   name (or uses `r#<kw>` / `#[purust_export("...")]` for Rust keywords; see
   [Idiomatic Rust FFI](ffi-idiomatic.md) and [Rust FFI reference](ffi.md)).

### `Missing Cargo dependency ...` / `Cargo manifest not found` / legacy `.rs.cargo.json`

- **`Missing Cargo dependency '<crate>' referenced by <file>.rs`**: an `.rs`
  FFI file imports or references an external crate that is neither in the
  built-in `purust-*` stdlib catalog nor declared in your root `Cargo.toml`.
  Add the crate under `[dependencies]` in your root `Cargo.toml` (for example
  `cargo add <crate>`), or pass `--cargo-toml <path>` if your manifest lives
  outside the current directory.
- **`Cargo manifest not found: <path>`**: `--cargo-toml <path>` points to a
  file that does not exist. Check the path relative to the current working
  directory.
- **`Legacy FFI Cargo manifest is no longer supported: <file>.rs.cargo.json`**:
  per-module `.rs.cargo.json` sidecars were replaced by a single standard root
  `Cargo.toml` (and zero config for official `purust-*` stdlib crates). Move
  any third-party crate entries into your root `Cargo.toml` and delete the
  `.rs.cargo.json` file.

### `--dev` and `--release` cannot be combined

Pass either `--dev` or `--release` (default is `--release`). Similarly, `-q` /
`--quiet` and `--verbose` are mutually exclusive.

### Slow rebuilds during development

- Pass `--dev` so Cargo skips LLVM `-O3` + thin LTO.
- Use `--dev --watch` so incremental edits only recompile modified PureScript
  modules and modified Cargo crates.
- Keep `output/` across runs: `purust` preserves timestamps on unchanged `.rs`
  and `Cargo.toml` files so Cargo reuses compiled `.rlib` artifacts.

### Stale `.mu-cache` after upgrading `purust`

Pass `--force` once (or delete `output/.mu-cache`) to force full frontend
recompilation from `.purs` sources.

### `purs ide` / LSP complains about missing `.js` FFI files

Add `"purescript.codegenTargets": ["corefn"]` to your editor's PureScript LSP
settings (e.g. `.vscode/settings.json`). `purust` ignores standard non-TAST
`corefn.json` files automatically, or you can pass `--output build` to isolate
`purust`'s output directory from `purs ide`.

### Idiomatic Rust FFI diagnostics

- **`compile_error!: '&mut ...' is only allowed in Effect, EffectFnN, or EffectFnAff`**:
  PureScript pure functions must be referentially transparent and cannot mutate
  an opaque handle. Return `Effect a` or `EffectFnAff a` on the PureScript side,
  or take `&H` (read-only borrow) for pure reads.
- **`compile_error!: '&mut [T]' / '&mut Vec<T>' is not allowed on immutable PureScript Array`**:
  PureScript `Array` values are immutable and may be shared. Take `&[T]` (zero-copy
  borrow) or `Vec<T>`, or wrap mutable state in an opaque `foreign import data`
  handle inside `Effect`.
- **`rustc`: `the trait Clone is not implemented for MyHandle`**:
  A non-`Clone` handle was passed by value (`h: MyHandle`) in a module with no
  `&mut MyHandle` methods. Either change the parameter to `&MyHandle` if you only
  need to borrow it, or place `// purust:consume` above `pub struct MyHandle` (or
  above the consuming `pub fn`) for single-use consumption.
- **Runtime `"H is already borrowed"` or `"H already consumed"`**:
  `"H is already borrowed"` is raised cleanly (without deadlocking) when the same
  mutable handle is aliased twice in one call (e.g. `merge s s` with
  `(&mut H, &H)`) or re-entered from a callback while already borrowed.
  `"H already consumed"` is raised when a consumed handle is used again after a
  by-value move (e.g. calling `finalize` or `commit` twice). Both are normal
  catchable `Effect` / `Aff` errors.

## FAQ

**Does `purust` require Node.js or `purs` at runtime or compile time?**
No. The native `purust` binary embeds `mu` (PureScript frontend),
`purescript-backend-optimizer`, and Rust codegen. Only `cargo` / `rustc` is
required to compile the emitted workspace into a standalone executable, and the
resulting executable has zero runtime dependencies.

**Can I use stock PureScript libraries?**
Pure PureScript libraries (no `foreign import`, or only unused/compiler-intrinsic
foreign imports) work out of the box from the PureScript Registry. Libraries
with JavaScript FFI need their corresponding `purust-*` Rust port listed in
`workspace.extraPackages` (see the [Libraries guide](libraries.md) and
[`bootstrap-sources.json`](../bootstrap-sources.json)).

**How does `purust` handle single-threaded vs. multi-threaded concurrency?**
Automatically. Pure synchronous programs compile to non-atomic `Rc` reference
counting (zero atomic refcount overhead for CPU-bound workloads). As soon as
`Effect.Aff`, `Effect.AVar`, async Node I/O, or async/threaded Rust FFI
(`pub async fn`, `CancelToken`, `tokio::`, `thread::spawn`, `rayon::`) is
reachable from `--main`, `purust` automatically switches to `Arc` + Tokio.

**Can I inspect or customize the generated Cargo workspace?**
Yes. Run `purust --main Main` (without `-o` / `--build`) and inspect
`output/purust_output/` (or `--out <dir>`). It is a standard Cargo workspace you
can inspect, profile with `cargo flamegraph` / `samply`, or compile directly
with `cargo build --release`.
