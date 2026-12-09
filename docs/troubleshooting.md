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
matching `pub fn Module_Name_foo` in a companion `.rs` file.

1. Check that `<Module>.rs` sits directly beside `<Module>.purs`, or pass
   `--ffi-dir <dir>` pointing to the root containing the FFI files.
2. Verify the package is overridden with its `purust-*` Rust port in
   `spago.yaml` (standard upstream registry packages only ship `.js` FFI).
3. Check the Rust function name matches `Module_Name_ident` (dots replaced with
   `_`; see [Rust FFI guide](ffi.md)).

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

## FAQ

**Does `purust` require Node.js or `purs` at runtime or compile time?**
No. The native `purust` binary embeds `mu` (PureScript frontend),
`purescript-backend-optimizer`, and Rust codegen. Only `cargo` / `rustc` is
required to compile the emitted workspace into a standalone executable, and the
resulting executable has zero runtime dependencies.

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
