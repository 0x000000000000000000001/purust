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

`purust` is an **autonomous native binary** embedding the [mu](https://github.com/0x000000000000000000001/mu) micro-compiler,
[`purescript-backend-optimizer`](https://github.com/aristanetworks/purescript-backend-optimizer), and Rust codegen.
It emits a standalone Cargo workspace (with single-threaded `Rc` or multi-threaded `--threaded` `Arc` / Tokio ownership) and invokes your **Rust / Cargo** toolchain (`cargo build`) to produce standalone zero-GC native executables.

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
purust --threaded --main Main -o app     # Multi-threaded Arc + Tokio Aff runtime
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

- **Pin a release version** with the installer (`install.sh` verifies SHA-256 automatically):
  `curl -fsSL https://raw.githubusercontent.com/0x000000000000000000001/purust/main/install.sh | PURUST_VERSION=0.1.0 sh`
- **All CLI flags:** run `purust --help` or read the [CLI reference](docs/cli.md).

</details>

## Performance

Lower is better. Measured on Apple M4 Pro (macOS arm64, `rustc 1.96.0 -O3` + thin LTO, Node 24 / V8, 3 independent validated processes per campaign). Full results in [altbak.pub](https://github.com/0x000000000000000000001/altbak.pub) · [Quality record](docs/quality.md) · [Benchmark protocol](docs/benchmark-protocol.md).

> **No benchmark overfitting:** Every performance improvement driven by [altbak.pub](https://github.com/0x000000000000000000001/altbak.pub) is grounded in empirical profiling and implemented as a general, semantics-preserving pass in `purust`, `purescript-backend-optimizer`, or `mu`—never a narrow pattern match tailored to a single test. Benchmarks serve as diagnostic probes to uncover structural bottlenecks so gains carry over to real-world programs.

### Runtime

**6.78× faster than `purs` JS** (`36.96 ms` vs `250.63 ms`) and **4.50× faster than `backend-es`** (`166.18 ms`) across **all 106/106 benchmarks** (14 core + 89 library + 3 diagnostics), beating hand-written imperative JS FFI (`62.86 ms`) by **1.70×**, matching hand-written Go (`36.51 ms`), and within **1.58×** of hand-written C `-O3` + `simdjson` (`23.33 ms`). On the 14 core benchmarks alone, `purust` runs in **`1.84 ms`** (**2.0× faster than C `-O3`** and **60.7× faster than `purs` JS**).

<picture>
  <source media="(prefers-color-scheme: dark)" srcset="docs/assets/bench-runtime-dark.svg">
  <source media="(prefers-color-scheme: light)" srcset="docs/assets/bench-runtime-light.svg">
  <img alt="Runtime comparison (106 tests): purust vs C, gopurs, and JavaScript (lower is better)" src="docs/assets/bench-runtime-light.svg">
</picture>

<picture>
  <source media="(prefers-color-scheme: dark)" srcset="docs/assets/bench-runtime-ratio-c-dark.svg">
  <source media="(prefers-color-scheme: light)" srcset="docs/assets/bench-runtime-ratio-c-light.svg">
  <img alt="Runtime comparison ratio vs C (-O3) across 106 tests (lower is better)" src="docs/assets/bench-runtime-ratio-c-light.svg">
</picture>

<picture>
  <source media="(prefers-color-scheme: dark)" srcset="docs/assets/bench-runtime-ratio-js-dark.svg">
  <source media="(prefers-color-scheme: light)" srcset="docs/assets/bench-runtime-ratio-js-light.svg">
  <img alt="Runtime comparison ratio vs purs JS across 106 tests (lower is better)" src="docs/assets/bench-runtime-ratio-js-light.svg">
</picture>

<sub>Source table: [Rust benchmarks (106/106)](https://github.com/0x000000000000000000001/altbak.pub#rust) · [Full-suite comparison](https://github.com/0x000000000000000000001/altbak.pub#c-reference) · [Extended & Parallelism](https://github.com/0x000000000000000000001/altbak.pub#extended-results)</sub>

### Compilation

**2.5× faster cold backend compilation** on the native host (`140.73 s`) vs the JS host (`348.34 s`) across 58 projects, with reachable `--main` pruning and incremental Cargo `mtime` preservation.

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

- **Zero-GC native execution**: deterministic reference counting (`Rc` by default, `Arc` with `--threaded`) with Perceus-inspired in-place ADT reuse, unboxed value enums, direct native `FnN` companions, and specialized JSON/array/record carriers.
- **Full 106/106 benchmark coverage**: all 14 core, 89 library, and 3 diagnostic benchmarks (`ArrayIndexing`, `JsonTypedAst`, `JsonDecoding`) run with validated exact oracles — `36.96 ms` total (`0.15×` vs `purs` JS, `0.38×` geometric mean vs JS, `0.56×` median vs JS).
- **Single-threaded speed or `--threaded` parallelism**: emit lightweight single-threaded `Rc` workspaces by default, or pass `--threaded` for `Send + Sync` `Arc` ownership and multi-threaded Tokio `Aff` fibers.
- **Native Rust & Cargo crate FFI**: place a `.rs` file next to your `.purs` module (and an optional `.rs.cargo.json` sidecar to pull in crates from crates.io or local paths) — PureScript `.js` and `.rs` FFI files coexist cleanly in the same repo.
- **Exact PureScript semantics**: 32-bit wrapping `Int` arithmetic and bitwise operators, UTF-16 `String` / `Char` semantics (including lone surrogates), and deferred `Effect` / `ST` evaluation.
- **Zero Node.js, zero npm, zero `purs`**: just `purust` and `cargo` / `rustc`.
- **Thoroughly tested**: **356 / 356** upstream PureScript passing compiler fixtures, **40 / 40** TAST fixtures, **94 / 94** codegen tests (normal & threaded), **312 / 312** byte-identical native-vs-JS generated files, and **53 / 54** Rust-ported `purust-*` libraries passing ([Quality record](docs/quality.md)).

## Rust FFI

Implement a PureScript `foreign import` in a `.rs` file beside your `.purs` module. Pure functions receive unboxed native Rust types (`i64`, `f64`, `bool`, `char`, `String`, native ADTs), and `Effect` functions return a lazy `Value::Func1` thunk:

```purescript
-- src/Main.purs
module Main where

import Prelude
import Effect (Effect)

foreign import greet :: String -> String
foreign import addInts :: Int -> Int -> Int
foreign import printLine :: String -> Effect Unit

main :: Effect Unit
main = do
  printLine (greet "purust")
  printLine ("2 + 2 = " <> show (addInts 2 2))
```

```rust
// src/Main.rs
use std::rc::Rc;

pub fn Main_greet(name: String) -> String {
    format!("Hello from {}", name)
}

pub fn Main_addInts(a: i64, b: i64) -> i64 {
    ((a as i32).wrapping_add(b as i32)) as i64
}

pub fn Main_printLine(message: String) -> crate::UnknownType {
    crate::Value::Func1(purust_core::Func1::Shared(Rc::new(move |_| {
        println!("{}", purust_core::purust_string_to_utf8_lossy(&message));
        crate::Value::Unit
    })))
}
```

Need external Cargo crates? Place a `Module.rs.cargo.json` sidecar next to `Module.rs` and `purust` wires the crate dependencies into the generated workspace `Cargo.toml` automatically. See the [Rust FFI guide](docs/ffi.md), [Hello FFI](examples/hello-ffi/README.md), and [FFI session example](examples/ffi-session/README.md).

## Guides

| I want to… | Read |
| --- | --- |
| Build my first app (`purust init` and with libraries) | [Quickstart](docs/quickstart.md) |
| Migrate an existing JS PureScript project | [Migration guide](docs/migration.md) |
| Call Rust functions & Cargo crates from PureScript | [Rust FFI guide](docs/ffi.md) |
| Browse runnable examples | [Hello World](examples/hello-world/README.md) · [Hello FFI](examples/hello-ffi/README.md) · [FFI session](examples/ffi-session/README.md) · [Linearity lab](examples/linearity-lab/README.md) ([all](examples/README.md)) |
| Look up CLI flags (`-o`, `--dev`, `--watch`, `--threaded`, …) | [CLI reference](docs/cli.md) |
| Check limitations or diagnose an error | [Limitations](docs/limitations.md) · [Troubleshooting & FAQ](docs/troubleshooting.md) |
| Understand UTF-16 strings & chars in Rust | [String representation](docs/string-representation.md) |
| Inspect test coverage, benchmarks, or compiler internals | [Quality record](docs/quality.md) · [Testing guide](docs/testing.md) · [Architecture overview](docs/architecture-overview.md) · [All docs](docs/README.md) |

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
npm test                     # Run runtime + codegen + cli + launcher + embed + docs + package checks
```

Start with the [repository map and development guide](docs/development.md) and the [testing guide](docs/testing.md) (or [tests/README.md](tests/README.md)). See [docs/bootstrap.md](docs/bootstrap.md) for pinned bootstrap sources and self-hosting checks.

## Community, credits, and license

- Contributions: [CONTRIBUTING.md](CONTRIBUTING.md) · [CODE_OF_CONDUCT.md](CODE_OF_CONDUCT.md)
- Security reports: [SECURITY.md](SECURITY.md)
- Release history: [CHANGELOG.md](CHANGELOG.md)
- Built on [mu](https://github.com/0x000000000000000000001/mu) and [Arista's purescript-backend-optimizer](https://github.com/aristanetworks/purescript-backend-optimizer), compiled natively with [gopurs](https://github.com/0x000000000000000000001/gopurs), inspired by [purescript-native](https://github.com/andyarvanitis/purescript-native) ([dev log](https://discourse.purescript.org/t/leveraging-modern-low-level-a-rust-backend-for-purescript/5932)).
- Attribution and notices: [NOTICE](NOTICE) · [THIRD_PARTY_NOTICES.md](THIRD_PARTY_NOTICES.md) · [MIT license](LICENSE)
