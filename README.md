<p align="center">
  <img src="assets/purust-logo-badge.png" alt="purust logo" height="80" />
</p>

<h1 align="center">🦀<br>purust</h1>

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
> **Experimental (WIP).** The compiler and `purust-*` FFI library ecosystem are under active development.

`purust` is an **autonomous native binary** embedding the [mu](https://github.com/0x000000000000000000001/mu) micro-compiler,
[`purescript-backend-optimizer`](https://github.com/aristanetworks/purescript-backend-optimizer), and Rust codegen.
It emits a Cargo workspace (with reference-counted or multi-threaded `Arc` / Tokio ownership) so your **Rust / Cargo** toolchain builds standalone native executables.
Prebuilt multi-platform release binaries: **(WIP)** *(currently dev-tested on macOS arm64)*.

## Quick start

Prebuilt releases / one-line installer: **(WIP)**. Build from source under [Development](#development) first.

Project scaffolding (`purust init`), unified Cargo build CLI, and `--dev --watch` loop: **(WIP)**.

In an existing [Spago](https://github.com/purescript/spago) project (once dependencies are in `spago.lock` or local `path:` overrides using `purust-*` ports):

```bash
purust --main Main --out output/purust_output
cargo run --release --manifest-path output/purust_output/Cargo.toml
```

Add `--threaded` for multi-threaded `Arc` ownership and Tokio `Aff`:

```bash
purust --main Main --out output/purust_output --threaded
```

Keep your existing PureScript IDE/LSP setup (see [Editor and LSP](#editor-and-lsp)).

<details>
<summary>Other build modes, self-hosted Rust bootstrap, or JS host</summary>

- **Autonomous native binary (built with `gopurs`):** `bash tools/build-native.sh` (outputs `bin/purust-native`, zero Node.js at runtime).
- **Experimental self-hosted Rust binary:** `npm run build:native:rust` (pass `-- --self-host` for the 2-stage byte-identity check).
- **Pre-generated TAST CoreFn:** `purust --from-corefn --source output --out output/purust_output --main Main`.
- **Optional Node.js host:** `npm ci` then `PURUST_JS=1 ./bin/purust --help`.
- **Nix:** (WIP).
- **Full CLI flags:** run `purust --help`.

</details>

## Performance

Lower is better. Measured on Apple M4 Pro (macOS arm64, `rustc -O3` + thin LTO, Node 24 / V8). Full results in [altbak.pub](https://github.com/0x000000000000000000001/altbak.pub) · Quality record: **(WIP)**.

### Runtime (WIP)

**13× faster than `purs` JS. 3.3× faster than hand-written imperative Rust FFI** *(early WIP: 14 of 106 core benchmarks measured so far, full suite WIP)*.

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

<sub>Source table: [14/106 core benchmarks (WIP)](https://github.com/0x000000000000000000001/altbak.pub#rust)<br>Related tables: [Extended / Parallelism (WIP)](https://github.com/0x000000000000000000001/altbak.pub#extended-results) · Applications (WIP) · Rewrites (WIP)</sub>

### Compilation (WIP)

**2.5× faster cold backend compilation on the native Rust host vs the JS host across 58 projects (WIP).** End-to-end `mu` + Cargo and incremental / `--dev` compilation benchmarks: **(WIP)**.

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

<sub>Source table: [58 projects cold (JS host vs Rust host, WIP)](https://github.com/0x000000000000000000001/altbak.pub#-to-rust)</sub>

## Guides

| I want to… | Read |
| --- | --- |
| Build my first app (zero-dep and with libraries) | (WIP) |
| Migrate an existing JS PureScript project | (WIP) |
| Call Rust libraries & Cargo crates from PureScript | [FFI session example](examples/ffi-session/README.md) · [Ownership & FFI lab](examples/linearity-lab/FFI-LIBRARY.md) *(full guide WIP)* |
| Browse runnable examples | [FFI session protocol](examples/ffi-session/README.md) · [Linearity & ownership lab](examples/linearity-lab/README.md) |
| Understand UTF-16 strings & chars in Rust | [String representation](docs/string-representation.md) |
| Look up CLI flags (`--threaded`, `--monomorphize`, …) | Run `purust --help` *(CLI guide WIP)* |
| Check limitations or troubleshoot | (WIP) |
| Understand the compiler internals | (WIP) |

## Editor and LSP

`purust` does not replace your editor's LSP. Keep using [`purescript-language-server`](https://github.com/nwolverson/purescript-language-server) (`purs ide`) or `purescript-analyzer` (`iris`) in VS Code, Cursor, Neovim, Emacs, Helix, or Zed.

- **Rust-only FFI projects (no `.js` files):** set `"purescript.codegenTargets": ["corefn"]` in your editor's LSP settings (for example `.vscode/settings.json`). This stops `purs ide` from requiring `.js` FFI modules; `purust` ignores upstream non-TAST `corefn.json` files automatically so both tools coexist cleanly in `output/`.
- **Build from your editor:** wire `purust` directly as your LSP build command (`purust` emits `purs`-compatible `--json-errors` diagnostics):

```json
{
  "purescript.codegenTargets": ["corefn"],
  "purescript.buildCommand": "purust --json-errors --main Main --out output/purust_output"
}
```

## Development

```bash
git clone https://github.com/0x000000000000000000001/purust.git && cd purust
bash tools/build-native.sh        # Autonomous native binary (mu + PBO + purust via gopurs)
npm run build:native:rust         # Experimental self-hosted Rust binary
npm ci                            # Or build the JS host (bin/purust.js)
```

Run tests with `npm run test:codegen`, `npm run test:tast`, `npm run test:native`, or `./bin/test`. Contributor & bootstrap guides: **(WIP)**.

## Credits and license

Built on [mu](https://github.com/0x000000000000000000001/mu) and [Arista's purescript-backend-optimizer](https://github.com/aristanetworks/purescript-backend-optimizer), compiled natively with [gopurs](https://github.com/0x000000000000000000001/gopurs), inspired by [purescript-native](https://github.com/andyarvanitis/purescript-native) ([dev log](https://discourse.purescript.org/t/leveraging-modern-low-level-a-rust-backend-for-purescript/5932)).

[MIT license](LICENSE)
