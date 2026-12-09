<p align="center">
  <img src="assets/purust-logo-badge.png" alt="purust logo" height="80" />
</p>

<h1 align="center">🦀<br>purust</h1>

<p align="center">
  Compile PureScript to <strong>Rust</strong> and <strong>native executables</strong>.
</p>

<p align="center">
  <strong>Zero-GC native Rust speed</strong>, standalone <strong>Cargo workspaces</strong>, from a <strong>single binary</strong>.
</p>

<p align="center">
  <strong>Zero Node.js · Zero <a href="https://github.com/purescript/purescript"><code>purs</code></a> · Just Rust</strong>
</p>

---

`purust` is an **autonomous native binary** embedding the [mu](https://github.com/0x000000000000000000001/mu) micro-compiler, [`purescript-backend-optimizer`](https://github.com/aristanetworks/purescript-backend-optimizer), and a typed PureScript-to-Rust code generator. It emits a standalone Cargo workspace (automatically selecting zero-atomic `Rc` for synchronous code or multi-threaded `Arc` + Tokio for `Aff` and async FFI) and invokes your local **Rust / Cargo** toolchain (`cargo build`) to produce standalone zero-GC native executables.

## Quick start

Install `purust`:

```bash
curl -fsSL https://raw.githubusercontent.com/0x000000000000000000001/purust/main/install.sh | sh
```

Start a new zero-dependency project:

```bash
purust init hello && cd hello
purust --main Main -o hello && ./hello
```

Or in an existing [Spago](https://github.com/purescript/spago) project (using `purust-*` Rust ports in `spago.lock` or local `path:` overrides; see the [Migration guide](docs/migration.md)):

```bash
purust --main Main -o app && ./app       # Release build (opt-level = 3, thin LTO)
purust --dev --watch --main Main -o app  # Fast incremental dev loop
```

Keep your existing PureScript IDE/LSP setup (see [Editor and LSP](#editor-and-lsp)).

<details>
<summary>Build from source, pin a version, or use the Node.js host</summary>

```bash
# Build the native binary from source (requires gopurs + Go)
git clone https://github.com/0x000000000000000000001/purust.git && cd purust
npm run build:native         # Builds bin/purust-native (add bin/ to your PATH)

# Experimental self-hosted Rust compiler binary (add -- --self-host for 2-stage check)
npm run build:native:rust

# Optional Node.js host fallback (bin/purust automatically falls back if bin/purust-native is absent)
npm ci && npm run build && PURUST_JS=1 ./bin/purust --help

# Isolate caches and generated Cargo workspace in custom directories
purust --output build --out build/crate --main Main -o build/app

# Compile from pre-generated TAST CoreFn instead of embedded mu
purust --from-corefn --source output --out output/purust_output --main Main
```

<!-- purust:install:start -->
Pin a specific version (`1.0.0`; `install.sh` verifies SHA-256 automatically):

```bash
# Installer script
curl -fsSL https://raw.githubusercontent.com/0x000000000000000000001/purust/main/install.sh | PURUST_VERSION=1.0.0 sh

# Optional npm package (JS host on Node.js 22+, for Spago/npm workspaces)
npm install --save-dev --save-exact --ignore-scripts purust@1.0.0

# Source checkout
git clone https://github.com/0x000000000000000000001/purust.git && cd purust && git checkout v1.0.0
```

- **Manual binary:** download `purust-1.0.0-<target>` and `purust-1.0.0-<target>-SHA256SUMS` from [release `v1.0.0`](https://github.com/0x000000000000000000001/purust/releases/tag/v1.0.0) (or [all releases](https://github.com/0x000000000000000000001/purust/releases)), verify, `chmod +x`, and place on `PATH` as `purust`.
<!-- purust:install:end -->
- **All CLI flags:** run `purust --help` or read the [CLI reference](docs/cli.md).

</details>

## Performance

Lower is better. Measured on Apple M4 Pro (macOS arm64, `rustc 1.96.0 -O3` + thin LTO, Node 24 / V8, 3 independent validated processes per campaign). Full results in [altbak.pub](https://github.com/0x000000000000000000001/altbak.pub) · [Quality record](docs/quality.md) · [Benchmark protocol](docs/benchmark-protocol.md).

### Runtime

**19.6× faster than `purs` JS** (`16.34 ms` vs `320.80 ms`) across **all 146/146 Stable benchmarks** (14 core + 129 library & algorithmic macro benchmarks + 3 diagnostics), beating hand-written imperative Rust FFI (`50.78 ms`) by **3.11×**, beating `gopurs` (`23.61 ms`) by **1.44×**, and beating hand-written C11 `-O3` + `simdjson` (`24.69 ms`) at **`0.66×`** (`G/JS = 0.025×`, `Q₂/JS = 0.028×`, `G/C = 1.76×`, `Q₂/C = 1.58×`).

> **No benchmark overfitting:** every optimization in `purust` is a general, semantics-preserving pass (Perceus-inspired in-place ADT reuse, ADT monomorphization, tail-call & loop lowering, unboxed value enums and scalar records, native collection intrinsics, `StateT`/list/array deforestation) backed by generalized regression suites and a 3-layer CI guardrail ([`tools/ci-benchmark-guard.mjs`](tools/ci-benchmark-guard.mjs)).

<picture>
  <source media="(prefers-color-scheme: dark)" srcset="docs/assets/bench-runtime-dark.svg">
  <source media="(prefers-color-scheme: light)" srcset="docs/assets/bench-runtime-light.svg">
  <img alt="Runtime comparison (146 tests): purust vs gopurs, C (-O3), Rust FFI, and JavaScript (lower is better)" src="docs/assets/bench-runtime-light.svg">
</picture>

<picture>
  <source media="(prefers-color-scheme: dark)" srcset="docs/assets/bench-runtime-ratio-c-dark.svg">
  <source media="(prefers-color-scheme: light)" srcset="docs/assets/bench-runtime-ratio-c-light.svg">
  <img alt="Runtime comparison ratio vs C (-O3) across 146 tests (lower is better)" src="docs/assets/bench-runtime-ratio-c-light.svg">
</picture>

<picture>
  <source media="(prefers-color-scheme: dark)" srcset="docs/assets/bench-runtime-ratio-js-dark.svg">
  <source media="(prefers-color-scheme: light)" srcset="docs/assets/bench-runtime-ratio-js-light.svg">
  <img alt="Runtime comparison ratio vs purs JS across 146 tests (lower is better)" src="docs/assets/bench-runtime-ratio-js-light.svg">
</picture>

<sub>Source table: [Rust benchmarks (146/146)](https://github.com/0x000000000000000000001/altbak.pub#rust) · [Full-suite comparison](https://github.com/0x000000000000000000001/altbak.pub#c-reference) · [Extended & Parallelism](https://github.com/0x000000000000000000001/altbak.pub#extended-results)</sub>

### Compilation

**2.5× faster cold backend compilation** on the native host (`140.73 s`) vs the JS host (`348.34 s`) across 58 projects, with reachable `--main` pruning, `.mu-cache`, and incremental Cargo `mtime` preservation.

<picture>
  <source media="(prefers-color-scheme: dark)" srcset="docs/assets/bench-compile-dark.svg">
  <source media="(prefers-color-scheme: light)" srcset="docs/assets/bench-compile-light.svg">
  <img alt="Cold backend compilation across 58 projects: purust native host vs JS host (lower is better)" src="docs/assets/bench-compile-light.svg">
</picture>

<picture>
  <source media="(prefers-color-scheme: dark)" srcset="docs/assets/bench-compile-ratio-js-dark.svg">
  <source media="(prefers-color-scheme: light)" srcset="docs/assets/bench-compile-ratio-js-light.svg">
  <img alt="Cold backend compilation ratio vs JS host across 58 projects (lower is better)" src="docs/assets/bench-compile-ratio-js-light.svg">
</picture>

<sub>Source table: [Rust cold compilation (58 projects)](https://github.com/0x000000000000000000001/altbak.pub#-to-rust)</sub>

## Why purust?

PureScript's type system pairs naturally with Rust's ownership model and Cargo ecosystem. `purust` compiles PureScript directly from typed CoreFn (`tcorefn` / TAST) without erasing ADT layouts, typeclass dictionaries, or record shapes:

- **Zero-GC native execution**: deterministic reference counting (`Rc` for synchronous code, automatic `Arc` + Tokio when `Aff` or async FFI is reachable) with Perceus-inspired in-place ADT reuse, ADT monomorphization, unboxed value enums, direct native `FnN` companions, and uniform scalar record structs.
- **Full 146/146 Stable benchmark coverage**: all 146 benchmarks (**146 Stable**, **0 WIP**) run with validated exact oracles: `16.34 ms` total (`0.051×` vs `purs` JS, **`0.66×` vs C `-O3`**, `G/JS = 0.025×`, `Q₂/JS = 0.028×`).
- **Automatic concurrency selection**: pure synchronous programs run on zero-atomic single-threaded `Rc`; whenever `Effect.Aff`, `Effect.AVar`, async Node I/O, or async/threaded Rust FFI is reachable from `--main`, `purust` automatically emits `Send + Sync` `Arc` + Tokio with no flags to remember.
- **Idiomatic Rust & Cargo crate FFI**: write normal Rust (`pub fn`, `pub async fn`, generics `<T>`, `Option`, `Result`, `Tuple`, UTF-8 `&str`/`String`, local structs, `CancelToken`) with automatic bridge generation — and drop a `.rs.cargo.json` sidecar to pull in external crates.
- **Exact PureScript semantics**: 32-bit wrapping `Int` arithmetic and bitwise operators, UTF-16 `String` / `Char` semantics (including lone surrogates), and lazy, replayable `Effect` / `ST` evaluation.
- **Zero Node.js, zero npm, zero `purs`**: just `purust` and `cargo` / `rustc`.
- **Thoroughly tested & CI-guarded**: **356 / 356** upstream PureScript passing fixtures, **106 / 106** codegen tests (`Rc` + `Arc`), **312 / 312** byte-identical native-vs-JS files, **53 / 54** Rust-ported `purust-*` libraries, plus a 3-layer CI compile-time & runtime regression guard ([Quality record](docs/quality.md)).

## Idiomatic Rust FFI

Place a `.rs` file beside your `.purs` module and write ordinary Rust — no module prefixes, no manual `Effect` thunks, no `EffectFnAff` boilerplate, and no manual UTF-16 conversions. `purust` generates the typed bridge from the PureScript signature (and keeps legacy `<Module>_<ident>` `.rs` files 100% backwards-compatible).

```purescript
-- src/Greet.purs
module Greet where

import Prelude
import Data.Tuple (Tuple)
import Effect (Effect)
import Effect.Aff.Compat (EffectFnAff)

foreign import greet :: String -> String
foreign import firstOr :: forall a. a -> Array a -> a
foreign import swapPair :: forall a b. Tuple a b -> Tuple b a
foreign import printLine :: String -> Effect Unit
foreign import fetchName :: String -> EffectFnAff String
```

```rust
// src/Greet.rs — ordinary idiomatic Rust
use purust_core::CancelToken;

pub fn greet(name: &str) -> String {
    format!("Hello from {name}")
}

pub fn firstOr<T: Clone>(fallback: T, xs: &[T]) -> T {
    xs.first().cloned().unwrap_or(fallback)
}

pub fn swapPair<A, B>(pair: (A, B)) -> (B, A) {
    (pair.1, pair.0)
}

pub fn printLine(message: &str) {
    println!("{message}");
}

pub async fn fetchName(cancel: CancelToken, id: &str) -> Result<String, String> {
    if cancel.is_cancelled() { return Err("cancelled".into()); }
    Ok(format!("user:{id}"))
}
```

<details>
<summary>Compare with JavaScript FFI (built for multi-backend PureScript)</summary>

```javascript
// src/Greet.js — coexists cleanly beside src/Greet.rs
export const greet = (name) => `Hello from ${name}`;
export const firstOr = (fallback) => (xs) => xs.length > 0 ? xs[0] : fallback;
export const swapPair = (t) => ({ value0: t.value1, value1: t.value0 });
export const printLine = (message) => () => { console.log(message); };
export const fetchName = (id) => (onError, onSuccess) => { /* ... */ };
```

PureScript `.js`, `.go`, `.php`, and `.rs` FFI files live side by side next to the same `.purs` module without conflict.

</details>

Need external Cargo crates? Place a `Module.rs.cargo.json` sidecar next to `Module.rs` and `purust` wires the pinned dependencies into the generated `Cargo.toml` automatically. See the [Idiomatic Rust FFI guide](docs/ffi-idiomatic.md), [Low-level FFI & Cargo reference](docs/ffi.md), [Hello FFI](examples/hello-ffi/README.md), and [FFI session example](examples/ffi-session/README.md).

## Guides

| I want to… | Read |
| --- | --- |
| Build my first app (`purust init` and with libraries) | [Quickstart](docs/quickstart.md) |
| Migrate an existing JS or Go PureScript project | [Migration guide](docs/migration.md) |
| Call Rust functions & Cargo crates from PureScript | [Idiomatic Rust FFI](docs/ffi-idiomatic.md) · [Low-level FFI reference](docs/ffi.md) |
| Browse runnable examples | [Hello World](examples/hello-world/README.md) · [Hello FFI](examples/hello-ffi/README.md) · [FFI session](examples/ffi-session/README.md) · [Linearity lab](examples/linearity-lab/README.md) ([all](examples/README.md)) |
| Look up CLI flags (`-o`, `--dev`, `--watch`, `--profile-build`) | [CLI reference](docs/cli.md) |
| Check limitations or diagnose an error | [Limitations](docs/limitations.md) · [Troubleshooting & FAQ](docs/troubleshooting.md) |
| Understand UTF-16 strings & chars in Rust | [String representation](docs/string-representation.md) |
| Inspect quality, conventions, releases, or internals | [Quality record](docs/quality.md) · [Conventions](docs/conventions.md) · [Release process](docs/release.md) · [Architecture](docs/architecture-overview.md) · [All docs](docs/README.md) |

## Editor and LSP

`purust` does not replace your editor's LSP. Keep using [`purescript-language-server`](https://github.com/nwolverson/purescript-language-server) (`purs ide`) or `purescript-analyzer` (`iris`) in VS Code, Cursor, Neovim, Emacs, Helix, or Zed.

- **Rust-only FFI projects (no `.js` files):** set `"purescript.codegenTargets": ["corefn"]` in your editor's LSP settings (for example `.vscode/settings.json`). This stops `purs ide` from requiring `.js` FFI modules; `purust` ignores upstream non-TAST `corefn.json` files automatically so both tools coexist cleanly in `output/` (or pass `--output <dir>` to isolate generated files and caches).
- **Build loop while editing:** run `purust --dev --watch --main Main -o app` in a terminal, or wire `purust` directly as your LSP build command (`purust` emits `purs`-compatible `--json-errors` diagnostics):

```json
{
  "purescript.codegenTargets": ["corefn"],
  "purescript.buildCommand": "purust --json-errors --main Main"
}
```

## Development

```bash
npm run build:native         # Rebuild the native binary (mu + PBO + purust via gopurs)
npm run build:native:rust    # Experimental self-hosted Rust binary
npm run build                # Build the JS host (bin/purust.js)
npm run check                # Verify conventions, docs, links, and version sync
npm test                     # Run codegen tests (Rc + Arc)
npm run test:all             # Full verification suite (docs, runtime, codegen, CLI, TAST, native)
```

Start with the [repository map and development guide](docs/development.md), [maintainability conventions](docs/conventions.md), and the [testing guide](docs/testing.md) (or [tests/README.md](tests/README.md)). See [docs/bootstrap.md](docs/bootstrap.md) for pinned bootstrap sources and self-hosting checks.

## Community, credits, and license

- Contributions: [CONTRIBUTING.md](CONTRIBUTING.md) · [CODE_OF_CONDUCT.md](CODE_OF_CONDUCT.md)
- Security reports: [SECURITY.md](SECURITY.md)
- Release history & policy: [CHANGELOG.md](CHANGELOG.md) · [Publication scope](docs/publication-scope.md) · [Release process](docs/release.md)
- Built on [mu](https://github.com/0x000000000000000000001/mu) and [Arista's purescript-backend-optimizer](https://github.com/aristanetworks/purescript-backend-optimizer), compiled natively with [gopurs](https://github.com/0x000000000000000000001/gopurs), inspired by [purescript-native](https://github.com/andyarvanitis/purescript-native) ([dev log](https://discourse.purescript.org/t/leveraging-modern-low-level-a-rust-backend-for-purescript/5932)).
- Attribution and notices: [NOTICE](NOTICE) · [THIRD_PARTY_NOTICES.md](THIRD_PARTY_NOTICES.md) · [MIT license](LICENSE)
