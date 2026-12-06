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
`refs`, `aff`, `argonaut-core`, …) need their matching `purust-*` Rust port
configured under `workspace.extraPackages` in `spago.yaml`.

See [`bootstrap-sources.json`](../bootstrap-sources.json) for the full list of
57 pinned `purust-*` library ports.

```yaml
workspace:
  packageSet:
    registry: 77.10.1
  extraPackages:
    prelude:
      git: https://github.com/0x000000000000000000001/purust-prelude.git
      ref: <commit-from-bootstrap-sources.json>
    effect:
      git: https://github.com/0x000000000000000000001/purust-effect.git
      ref: <commit-from-bootstrap-sources.json>
    console:
      git: https://github.com/0x000000000000000000001/purust-console.git
      ref: <commit-from-bootstrap-sources.json>
```

After updating `spago.yaml`, run `spago fetch` once to populate `.spago/` and
`spago.lock`, then compile with `purust --main Main -o app`.

### 3. Port application-specific `.js` FFI to `.rs`

For any application module with `foreign import` declarations:

1. Create `<Module>.rs` beside `<Module>.purs`.
2. Implement `pub fn <Module_With_Underscores>_<ident>(...)` following the
   [Rust FFI guide](ffi.md).
3. If the FFI needs external Cargo crates, declare exact versions in
   `<Module>.rs.cargo.json`.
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
- **Concurrency (`Aff`)**: Single-threaded mode executes on a local microtask
  queue; pass `--threaded` when using multi-threaded `Arc` + Tokio `Aff`.

## From a `gopurs` project

`purust` shares the same embedded `mu` frontend, `spago.yaml` / `spago.lock`
discovery, and core CLI workflow as `gopurs`:

| `gopurs` | `purust` |
| --- | --- |
| `gopurs init hello` | `purust init hello` |
| `gopurs --main Main -o app` | `purust --main Main -o app` |
| `gopurs --dev --watch --main Main -o app` | `purust --dev --watch --main Main -o app` |
| `gopurs-*` library ports | `purust-*` library ports |
| `src/Foo.go` | `src/Foo.rs` (+ optional `src/Foo.rs.cargo.json`) |
| Goroutines (`--threaded` always on in Go) | Single-threaded `Rc` by default; add `--threaded` for `Arc` + Tokio |
