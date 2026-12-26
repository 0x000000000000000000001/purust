# Migration guide

## From a JavaScript project

Migrating a PureScript application from the JavaScript backend (`purs` /
`purs-backend-es`) to `purust` follows three steps:

### 1. Keep pure PureScript modules untouched

Pure PureScript modules without JavaScript FFI compile directly with `purust`.
No syntax changes, language pragmas, or runtime wrappers are required.

### 2. Map FFI libraries to `purust-*` Rust ports

Standard PureScript libraries that contain `.js` FFI (`prelude`, `effect`,
`console`, `arrays`, `strings`, `ordered-collections`, `foreign-object`, `st`,
`refs`, `aff`, `argonaut-core`, ...) need their matching `purust-*` Rust port
configured under `workspace.extraPackages` in `spago.yaml`. Pure PureScript
libraries (no JavaScript FFI) work directly from the PureScript Registry with no
override.

<!-- purust:libraries-migration:start -->
Pinned revisions for `v1.2.0` from [`bootstrap-sources.json`](https://github.com/0x000000000000000000001/purust/blob/v1.2.0/bootstrap-sources.json) (see the [Libraries guide](libraries.md) for all 57 ports):

```yaml
workspace:
  packageSet:
    registry: 77.10.1
  extraPackages:
    prelude:
      git: https://github.com/0x000000000000000000001/purust-prelude.git
      ref: 7371cbf07ad9df2f70a56df1c0d291185cc95d9e
    effect:
      git: https://github.com/0x000000000000000000001/purust-effect.git
      ref: 812e11f6d4e28477e6f1b9df220c549a9f5b1600
    console:
      git: https://github.com/0x000000000000000000001/purust-console.git
      ref: ae4f0510649d5ff41372a7ec8ff174338a274309
    arrays:
      git: https://github.com/0x000000000000000000001/purust-arrays.git
      ref: 11373102c5d5fc15be72b2ef5791b7cea83a387f
    strings:
      git: https://github.com/0x000000000000000000001/purust-strings.git
      ref: ce6002fbe4effd6754915ee3d1e597f2fea18392
```
<!-- purust:libraries-migration:end -->

Include transitive FFI dependencies in `workspace.extraPackages` (Spago only
fetches entries in your transitive `dependencies`, so you can safely paste the
full block from the [Libraries guide](libraries.md)). After updating
`spago.yaml`, run `spago fetch` once to populate `.spago/` and `spago.lock` (no
`spago build` needed), then compile with `purust --main Main -o app`. Official
`purust-*` libraries need zero `Cargo.toml` configuration.

### 3. Port application-specific `.js` FFI to `.rs`

For any application module with `foreign import` declarations:

1. Create `<Module>.rs` beside `<Module>.purs`.
2. Implement ordinary Rust `pub fn`, `pub async fn`, or `pub const` items matching
   the PureScript `foreign import` names; `purust` generates the typed bridge
   automatically (see the [Idiomatic Rust FFI guide](ffi-idiomatic.md); legacy
   `<Module>_<ident>` functions remain 100% supported as documented in
   [Rust FFI reference](ffi.md)).
3. If the FFI needs third-party Cargo crates beyond the built-in `purust-*`
   stdlib defaults, declare them in a single standard `Cargo.toml` at your
   project root (or pass `--cargo-toml <path>`).
4. Keep your existing `.js` files if you still build for JavaScript, or remove
   them and set `"purescript.codegenTargets": ["corefn"]` in your editor's LSP
   settings so `purs ide` does not demand `.js` companions.

### Semantic differences to check

- **Numbers and 32-bit `Int`**: PureScript `Int` arithmetic and bitwise ops
  preserve 32-bit signed semantics (wrapping `add`/`sub`/`negate`/bitwise and
  IEEE-754 `(a * b) | 0` multiply).
- **Strings**: UTF-16 code units including unpaired surrogates are preserved via
  `purust`'s internal encoding ([String representation](string-representation.md)).
- **`Foreign.Object`**: Implemented as an own-property map (`SharedRecord`), not
  a JS prototype chain.
- **Concurrency (`Aff`)**: Pure synchronous programs compile to fast single-threaded `Rc` code automatically; when `Effect.Aff`, `Effect.AVar`, async Node I/O, or async/threaded Rust FFI is reachable from `--main`, `purust` automatically emits multi-threaded `Arc` + Tokio code with no flags needed.

## From a `gopurs` project

`purust` shares the same embedded `mu` frontend, `spago.yaml` / `spago.lock`
discovery, and core CLI workflow as `gopurs`:

| `gopurs` | `purust` |
| --- | --- |
| `gopurs init hello` | `purust init hello` |
| `gopurs --main Main -o app` | `purust --main Main -o app` |
| `gopurs --dev --watch --main Main -o app` | `purust --dev --watch --main Main -o app` |
| `gopurs-*` library ports | `purust-*` library ports |
| `src/Foo.go` | `src/Foo.rs` (+ optional root `Cargo.toml` for third-party crates) |
| Goroutines (GC-managed) | Automatic: single-threaded `Rc` for sync code, multi-threaded `Arc` + Tokio when `Aff` or async FFI is reachable |
