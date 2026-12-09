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
[`purescript-backend-optimizer`](https://github.com/aristanetworks/purescript-backend-optimizer), and typed Rust codegen.
It emits a standalone Cargo workspace (automatically selecting zero-atomic `Rc` for synchronous code or multi-threaded `Arc` + Tokio for `Aff` and async FFI) and invokes your **Rust / Cargo** toolchain (`cargo build`) to produce standalone zero-GC native executables.
Targets **Linux amd64**, **Linux arm64**, and **macOS arm64**.

## Quick start

Install `purust`:

```bash
curl -fsSL https://raw.githubusercontent.com/0x000000000000000000001/purust/main/install.sh | sh
```

Start a new project:

```bash
purust init hello && cd hello
purust --main Main -o hello && ./hello
```

Or in an existing [Spago](https://github.com/purescript/spago) project (after `spago fetch` populates `.spago/` and `spago.lock`, or using local `path:` overrides; note that libraries using JavaScript FFI such as `prelude`, `console`, or `arrays` need their `purust-*` Rust port in `workspace.extraPackages`; see the [Migration guide](docs/migration.md#from-a-javascript-project)):

```bash
purust --main Main -o app && ./app       # Release build (default)
purust --dev --watch --main Main -o app  # Fast incremental dev loop
```

Keep your existing PureScript IDE/LSP setup (see [Editor and LSP](#editor-and-lsp)).

<details>
<summary>Pin a version, download manually, or use npm / source</summary>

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

```bash
# Build the native binary from source (requires gopurs + Go)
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

- **Adding PureScript libraries (`prelude`, `effect`, `console`, …):** see the [Quickstart](docs/quickstart.md).
- **All CLI flags:** run `purust --help` or read the [CLI reference](docs/cli.md).

</details>

## Performance

Lower is better. Measured on Apple M4 Pro (macOS arm64, `rustc 1.96.0 -O3` + thin LTO, Node 24 / V8). Full results in [altbak.pub](https://github.com/0x000000000000000000001/altbak.pub) · [Quality record](docs/quality.md).

### Runtime

**19.6× faster than `purs` JS. Faster than hand-written C (`-O3`) and imperative Rust FFI.**

<picture>
  <source media="(prefers-color-scheme: dark)" srcset="docs/assets/bench-runtime-dark.svg">
  <source media="(prefers-color-scheme: light)" srcset="docs/assets/bench-runtime-light.svg">
  <img alt="Runtime comparison: purust vs gopurs, C, Rust FFI, F#→Fable, and JavaScript (lower is better)" src="docs/assets/bench-runtime-light.svg">
</picture>

<picture>
  <source media="(prefers-color-scheme: dark)" srcset="docs/assets/bench-runtime-ratio-c-dark.svg">
  <source media="(prefers-color-scheme: light)" srcset="docs/assets/bench-runtime-ratio-c-light.svg">
  <img alt="Runtime comparison ratio vs C (-O3): purust vs gopurs, C, Rust FFI, F#→Fable, and JavaScript (lower is better)" src="docs/assets/bench-runtime-ratio-c-light.svg">
</picture>

<picture>
  <source media="(prefers-color-scheme: dark)" srcset="docs/assets/bench-runtime-ratio-js-dark.svg">
  <source media="(prefers-color-scheme: light)" srcset="docs/assets/bench-runtime-ratio-js-light.svg">
  <img alt="Runtime comparison ratio vs purs JS: purust vs gopurs, C, Rust FFI, F#→Fable, and JavaScript (lower is better)" src="docs/assets/bench-runtime-ratio-js-light.svg">
</picture>

<sub>Source table: [N benchmarks](https://github.com/0x000000000000000000001/altbak.pub#rust)<br>Related tables: [Full-suite comparison](https://github.com/0x000000000000000000001/altbak.pub#c-reference) · [Extended (I/O, mutability, async)](https://github.com/0x000000000000000000001/altbak.pub#extended-results)</sub>

### Compilation

**2.5× faster cold builds on the native Rust binary vs the JS host.**

<picture>
  <source media="(prefers-color-scheme: dark)" srcset="docs/assets/bench-compile-dark.svg">
  <source media="(prefers-color-scheme: light)" srcset="docs/assets/bench-compile-light.svg">
  <img alt="Cold backend compilation: purust Rust native vs JS host (lower is better)" src="docs/assets/bench-compile-light.svg">
</picture>

<picture>
  <source media="(prefers-color-scheme: dark)" srcset="docs/assets/bench-compile-ratio-js-dark.svg">
  <source media="(prefers-color-scheme: light)" srcset="docs/assets/bench-compile-ratio-js-light.svg">
  <img alt="Cold backend compilation ratio vs JS host: purust Rust native vs JS host (lower is better)" src="docs/assets/bench-compile-ratio-js-light.svg">
</picture>

<sub>Source table: [N projects cold (vs JS host)](https://github.com/0x000000000000000000001/altbak.pub#-to-rust)</sub>

## Why purust?

PureScript's type system pairs naturally with Rust's ownership model and Cargo ecosystem. `purust` compiles PureScript directly from typed CoreFn (`tcorefn` / TAST) without erasing ADT layouts, typeclass dictionaries, or record shapes:

- **Faster than C (`-O3`)**: `19.6×` faster than `purs` JS (`0.66×` vs C `-O3`) with full `146 / 146` validated Stable benchmark coverage.
- **Zero-GC native execution**: deterministic reference counting (`Rc` for synchronous code, automatic `Arc` + Tokio when `Aff` or async FFI is reachable) with Perceus-inspired in-place ADT reuse, ADT monomorphization, unboxed value enums, direct native `FnN` companions, and uniform scalar record structs.
- **Automatic concurrency selection**: pure synchronous programs run on zero-atomic single-threaded `Rc`; whenever `Effect.Aff`, `Effect.AVar`, async Node I/O, or async/threaded Rust FFI is reachable from `--main`, `purust` automatically emits `Send + Sync` `Arc` + Tokio with no flags to remember.
- **Ergonomic, idiomatic Rust & Cargo crate FFI**: bind ordinary Rust (`pub fn`, `pub async fn`, generics `<T>`, `Option`, `Result`, `Tuple`, UTF-8 `&str`/`String`, local structs, `CancelToken`) directly with automatic bridge generation, and drop a `.rs.cargo.json` sidecar to pull in external crates.
- **Exact PureScript semantics**: 32-bit wrapping `Int` arithmetic and bitwise operators, UTF-16 `String` / `Char` semantics (including lone surrogates), and lazy, replayable `Effect` / `ST` evaluation.
- **Zero Node.js, zero npm, zero `purs`**: just `purust` and `cargo` / `rustc`.
- **Thoroughly tested (`v1.0.0`)**: 356/356 upstream PureScript passing fixtures, 106/106 codegen tests (`Rc` + `Arc`), 312/312 byte-identical native-vs-JS files, 53/54 Rust-ported `purust-*` libraries, plus a 3-layer CI compile-time & runtime regression guard ([Quality record](docs/quality.md)).

## Idiomatic Rust FFI

Implement a PureScript `foreign import` with ordinary Rust in a `.rs` file beside your `.purs` module, with **zero module prefixes, no manual `Effect` thunks, and no `EffectFnAff` boilerplate**:

```purescript
-- src/Greet.purs
import Data.Tuple (Tuple)
import Effect (Effect)
import Effect.Aff (Aff)
import Effect.Aff.Compat (EffectFnAff, fromEffectFnAff)

foreign import greet :: String -> String
foreign import firstOr :: forall a. a -> Array a -> a
foreign import swapPair :: forall a b. Tuple a b -> Tuple b a
foreign import printLine :: String -> Effect Unit
foreign import fetchNameImpl :: String -> EffectFnAff String

fetchName :: String -> Aff String
fetchName id = fromEffectFnAff (fetchNameImpl id)
```

```rust
// src/Greet.rs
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
    println!("{message}"); // purust wraps this as a lazy Effect automatically
}

pub async fn fetchNameImpl(cancel: CancelToken, id: &str) -> Result<String, String> {
    if cancel.is_cancelled() { return Err("cancelled".into()); }
    Ok(format!("user:{id}"))
}
```

Compare with the JavaScript FFI equivalent for the **exact same `src/Greet.purs`**:

```js
// src/Greet.js
export const greet = name => "Hello from " + name;

export const firstOr = fallback => xs => xs.length === 0 ? fallback : xs[0];

export const swapPair = t => ({ value0: t.value1, value1: t.value0 });

export const printLine = message => () => { console.log(message); };

export const fetchNameImpl = id => (onError, onSuccess) => {
    const ac = new AbortController();
    Promise.resolve(`user:${id}`).then(onSuccess, onError);
    return (_err, _onCancelErr, onCancelOk) => { ac.abort(); onCancelOk(); };
};
```

**How `purust` bridges the types automatically:**

- **Pure functions** stay unboxed and direct, with UTF-8 `&str` / `String` conversion handled automatically.
- **Polymorphic functions** (`forall a.`) map straight to **Rust generics** (`<T>`).
- **`Effect`** runs lazily with no manual thunk boilerplate, and `Result<T, E>` raises catchable PureScript errors.
- **`EffectFnAff`** (lifted into `Aff` via `fromEffectFnAff`) runs on **Tokio**, maps `Result<T, E>` to `Aff`, and wires an optional leading **`CancelToken`** directly into `Aff` cancellation.
- **External Cargo crates** can be declared in a `Module.rs.cargo.json` sidecar next to `Module.rs`, and legacy `<Module>_<ident>` `.rs` files remain 100% backwards-compatible.

**Built for multi-backend PureScript.** Because `Effect` and `EffectFnAff` are standard PureScript contracts, each backend maps them to its own native async and cancellation model: `() =>` thunks, callbacks, and a manual `AbortController` canceler in JS, versus `async fn` on Tokio and `CancelToken` in Rust.

Your `.rs` and `.js` files can live side by side next to the exact same `.purs` module, and your `.rs` file remains standard Rust you can check with `rust-analyzer`, `clippy`, and `cargo test`. See the [Idiomatic Rust FFI guide](docs/ffi-idiomatic.md), [Low-level FFI & Cargo reference](docs/ffi.md), [Hello FFI](examples/hello-ffi/README.md), and [FFI session example](examples/ffi-session/README.md).

## Guides

| I want to… | Read |
| --- | --- |
| Build my first app (`purust init` and with libraries) | [Quickstart](docs/quickstart.md) |
| Migrate an existing JS or Go PureScript project | [Migration guide](docs/migration.md#from-a-javascript-project) |
| Call Rust functions & Cargo crates from PureScript | [Idiomatic Rust FFI](docs/ffi-idiomatic.md) · [Low-level FFI reference](docs/ffi.md) |
| Browse runnable examples | [Hello World](examples/hello-world/README.md) · [Hello FFI](examples/hello-ffi/README.md) · [FFI session](examples/ffi-session/README.md) · [Linearity lab](examples/linearity-lab/README.md) ([all](examples/README.md)) |
| Look up CLI flags (`-o`, `--dev`, `--watch`, `--profile-build`) | [CLI reference](docs/cli.md) |
| Check limitations or diagnose an error | [Limitations](docs/limitations.md) · [Troubleshooting & FAQ](docs/troubleshooting.md) |
| Understand UTF-16 strings & chars in Rust | [String representation](docs/string-representation.md) |
| Inspect quality, conventions, releases, or internals | [Quality record](docs/quality.md) · [Benchmark protocol](docs/benchmark-protocol.md) · [Publication scope](docs/publication-scope.md) · [Conventions](docs/conventions.md) · [Release process](docs/release.md) · [Architecture](docs/architecture-overview.md) · [All docs](docs/README.md) |

## Editor and LSP

`purust` does not replace your editor's LSP. Keep using [`purescript-language-server`](https://github.com/nwolverson/purescript-language-server) (`purs ide`) or `purescript-analyzer` (`iris`) in VS Code, Cursor, Neovim, Emacs, Helix, or Zed.

- **Rust-only FFI projects (no `.js` files):** set `"purescript.codegenTargets": ["corefn"]` in your editor's LSP settings (for example `.vscode/settings.json`). This stops `purs ide` from requiring `.js` FFI modules; `purust` ignores upstream non-TAST `corefn.json` files automatically so both tools coexist cleanly in `output/` (or pass `--output <dir>` to isolate generated Rust and caches in a separate build directory).
- **Build loop while editing:** run `purust --dev --watch --main Main -o app` in a terminal, or wire `purust` directly as your LSP build command (`purust` emits `purs`-compatible `--json-errors` diagnostics):

```json
{
  "purescript.codegenTargets": ["corefn"],
  "purescript.buildCommand": "purust --dev --json-errors --main Main -o app"
}
```

## Development

```bash
git clone https://github.com/0x000000000000000000001/purust.git && cd purust
# git checkout <tag-or-commit>  # Optional: pin a specific version
npm run build:native            # Rebuild the native binary (mu + PBO + purust via gopurs)
npm run build:native:rust       # Experimental self-hosted Rust binary
npm run build                   # Or build the JS host (bin/purust.js)
npm run check                   # Verify conventions, docs, links, and version sync
npm test                        # Run codegen tests (Rc + Arc)
npm run test:all                # Full verification suite (docs, runtime, codegen, CLI, TAST, native)
```

Contributions are very welcome (**AI-assisted contributions accepted**). See [development](docs/development.md), [contributing](CONTRIBUTING.md), [conventions](docs/conventions.md), [testing](docs/testing.md), [bootstrap](docs/bootstrap.md), and [changelog](CHANGELOG.md).

## Credits and license

Built on [mu](https://github.com/0x000000000000000000001/mu) and [Arista's purescript-backend-optimizer](https://github.com/aristanetworks/purescript-backend-optimizer), compiled natively with [gopurs](https://github.com/0x000000000000000000001/gopurs), inspired by [purescript-native](https://github.com/andyarvanitis/purescript-native) ([dev log](https://discourse.purescript.org/t/leveraging-modern-low-level-a-rust-backend-for-purescript/5932)).

[MIT license](LICENSE) · [NOTICE](NOTICE) · [THIRD_PARTY_NOTICES.md](THIRD_PARTY_NOTICES.md) · [SECURITY.md](SECURITY.md) · [CODE_OF_CONDUCT.md](CODE_OF_CONDUCT.md)
