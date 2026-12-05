<p align="center">
  <img src="assets/purust-logo-badge.png" alt="purust logo" height="80" />
</p>

<h1 align="center">🦀<br>purust (WIP)</h1>

<p align="center">
  Compile PureScript to <strong>Rust</strong> and <strong>native executables</strong>.
</p>

<p align="center">
  <strong>Native Rust speed</strong> with <strong>zero GC</strong>, emitted as standalone <strong>Cargo workspaces</strong>.
</p>

<p align="center">
  <strong>Zero Node.js · Zero <a href="https://github.com/purescript/purescript"><code>purs</code></a> · Just Rust</strong>
</p>

---

> [!NOTE]
> **Experimental.** Under active development (currently tested on macOS arm64). Prebuilt releases are not published yet — build from source below.

`purust` is an **autonomous native binary** embedding the [mu](https://github.com/0x000000000000000000001/mu) micro-compiler,
[`purescript-backend-optimizer`](https://github.com/aristanetworks/purescript-backend-optimizer), and Rust codegen.
It emits a standalone Cargo workspace (with single-threaded `Rc` or multi-threaded `Arc` / Tokio ownership) so your **Rust / Cargo** toolchain builds zero-GC native executables.

## Quick start

Build `purust` from source (requires [`gopurs`](https://github.com/0x000000000000000000001/gopurs) and Go for the native binary, or Node.js for the JS host):

```bash
git clone https://github.com/0x000000000000000000001/purust.git && cd purust
bash tools/build-native.sh   # Builds bin/purust-native (add bin/ to your PATH)
```

In an existing [Spago](https://github.com/purescript/spago) project (using `purust-*` ports in `spago.lock` or local `path:` overrides):

```bash
purust --main Main
cargo run --release --manifest-path output/purust_output/Cargo.toml
```

Add `--threaded` for multi-threaded `Arc` ownership and Tokio `Aff`:

```bash
purust --main Main --threaded
```

Keep your existing PureScript IDE/LSP setup (see [Editor and LSP](#editor-and-lsp)).

<details>
<summary>Other build options, self-hosted Rust bootstrap, or Node.js host</summary>

```bash
# Isolate caches and generated Rust in custom directories (defaults: output and <output>/purust_output)
purust --output build --out build/crate --main Main

# Enable PBO monomorphization
purust --main Main --monomorphize

# Compile from pre-generated TAST CoreFn instead of embedded mu
purust --from-corefn --output output --main Main

# Experimental self-hosted Rust compiler binary (add -- --self-host for 2-stage byte-identity check)
npm run build:native:rust

# Optional Node.js host instead of the native binary
npm ci && PURUST_JS=1 ./bin/purust --help
```

- **All CLI flags:** run `purust --help`.

</details>

## Performance

Lower is better. Measured on Apple M4 Pro (macOS arm64, `rustc -O3` + thin LTO, Node 24 / V8). Full results in [altbak.pub](https://github.com/0x000000000000000000001/altbak.pub).

### Runtime

**13× faster than `purs` JS** and **3.3× faster than hand-written imperative Rust FFI** across the first 14 core benchmarks *(14 of 106 measured so far)*.

<picture>
  <source media="(prefers-color-scheme: dark)" srcset="docs/assets/bench-runtime-dark.svg">
  <source media="(prefers-color-scheme: light)" srcset="docs/assets/bench-runtime-light.svg">
  <img alt="Runtime comparison (14 core tests): purust vs C, Rust FFI, and JavaScript (lower is better)" src="docs/assets/bench-runtime-light.svg">
</picture>

<picture>
  <source media="(prefers-color-scheme: dark)" srcset="docs/assets/bench-runtime-ratio-c-dark.svg">
  <source media="(prefers-color-scheme: light)" srcset="docs/assets/bench-runtime-ratio-c-light.svg">
  <img alt="Runtime comparison ratio vs C (-O3): purust vs C, Rust FFI, and JavaScript (lower is better)" src="docs/assets/bench-runtime-ratio-c-light.svg">
</picture>

<picture>
  <source media="(prefers-color-scheme: dark)" srcset="docs/assets/bench-runtime-ratio-js-dark.svg">
  <source media="(prefers-color-scheme: light)" srcset="docs/assets/bench-runtime-ratio-js-light.svg">
  <img alt="Runtime comparison ratio vs purs JS: purust vs C, Rust FFI, and JavaScript (lower is better)" src="docs/assets/bench-runtime-ratio-js-light.svg">
</picture>

<sub>Source table: [Rust core benchmarks (14/106)](https://github.com/0x000000000000000000001/altbak.pub#rust) · [Extended & Parallelism](https://github.com/0x000000000000000000001/altbak.pub#extended-results)</sub>

### Compilation

**2.5× faster cold backend compilation** on the native Rust host vs the JS host across 58 projects.

<picture>
  <source media="(prefers-color-scheme: dark)" srcset="docs/assets/bench-compile-dark.svg">
  <source media="(prefers-color-scheme: light)" srcset="docs/assets/bench-compile-light.svg">
  <img alt="Cold backend compilation across 58 projects: purust Rust host vs JS host (lower is better)" src="docs/assets/bench-compile-light.svg">
</picture>

<picture>
  <source media="(prefers-color-scheme: dark)" srcset="docs/assets/bench-compile-ratio-js-dark.svg">
  <source media="(prefers-color-scheme: light)" srcset="docs/assets/bench-compile-ratio-js-light.svg">
  <img alt="Cold backend compilation ratio vs JS host across 58 projects (lower is better)" src="docs/assets/bench-compile-ratio-js-light.svg">
</picture>

<sub>Source table: [Rust cold compilation (58 projects)](https://github.com/0x000000000000000000001/altbak.pub#-to-rust)</sub>

## Guides

| I want to… | Read |
| --- | --- |
| Call Rust libraries & Cargo crates from PureScript | [FFI session example](examples/ffi-session/README.md) · [Ownership & FFI lab](examples/linearity-lab/FFI-LIBRARY.md) |
| Browse runnable examples | [FFI session protocol](examples/ffi-session/README.md) · [Linearity & ownership lab](examples/linearity-lab/README.md) |
| Understand UTF-16 strings & chars in Rust | [String representation](docs/string-representation.md) |
| Look up CLI flags (`--threaded`, `--monomorphize`, …) | Run `purust --help` |

## Editor and LSP

`purust` does not replace your editor's LSP. Keep using [`purescript-language-server`](https://github.com/nwolverson/purescript-language-server) (`purs ide`) or `purescript-analyzer` (`iris`) in VS Code, Cursor, Neovim, Emacs, Helix, or Zed.

- **Rust-only FFI projects (no `.js` files):** set `"purescript.codegenTargets": ["corefn"]` in your editor's LSP settings (for example `.vscode/settings.json`). This stops `purs ide` from requiring `.js` FFI modules; `purust` ignores upstream non-TAST `corefn.json` files automatically so both tools coexist cleanly in `output/` (or pass `--output <dir>` to isolate generated files and caches).
- **Build from your editor:** wire `purust` directly as your LSP build command (`purust` emits `purs`-compatible `--json-errors` diagnostics):

```json
{
  "purescript.codegenTargets": ["corefn"],
  "purescript.buildCommand": "purust --json-errors --main Main"
}
```

## Development

```bash
bash tools/build-native.sh   # Rebuild the native binary (mu + PBO + purust via gopurs)
npm run build:native:rust    # Experimental self-hosted Rust binary
npm ci                       # Or build the JS host (bin/purust.js)
```

Start with the [repository map and development guide](docs/development.md).
The [test guide](tests/README.md) lists each suite and its prerequisites;
`npm test` runs code generation checks after a build.

## Credits and license

Built on [mu](https://github.com/0x000000000000000000001/mu) and [Arista's purescript-backend-optimizer](https://github.com/aristanetworks/purescript-backend-optimizer), compiled natively with [gopurs](https://github.com/0x000000000000000000001/gopurs), inspired by [purescript-native](https://github.com/andyarvanitis/purescript-native) ([dev log](https://discourse.purescript.org/t/leveraging-modern-low-level-a-rust-backend-for-purescript/5932)).

[MIT license](LICENSE)
