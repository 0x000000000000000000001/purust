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

`purust` is a **self-hosted native binary** embedding the [mu](https://github.com/0x000000000000000000001/mu) micro-compiler,
[`purescript-backend-optimizer`](https://github.com/aristanetworks/purescript-backend-optimizer), and typed Rust codegen.
It emits a standalone Cargo workspace and invokes your **Rust 1.85+ / Cargo** toolchain (`cargo build`) to produce standalone zero-GC native executables.
Targets **Linux amd64**, **Linux arm64**, and **macOS arm64**.

![purust single-binary pipeline: PureScript source through purust and cargo build into a standalone zero-GC native binary, with zero Node.js and zero purs](docs/assets/purust-funnel.png)

## Try it and delete it (no global install)

Install in a temporary folder without touching `~/.local/bin` or your `PATH`:

```bash
mkdir -p /tmp/purust-try && cd /tmp/purust-try
curl -fsSL https://raw.githubusercontent.com/0x000000000000000000001/purust/main/install.sh | PURUST_INSTALL_DIR="$PWD" sh
./purust init hello && cd hello
```

Compile:

```bash
../purust --main Main -o hello
```

Run:

```bash
./hello
```

Clean up everything afterwards:

```bash
cd ~ && rm -rf /tmp/purust-try
```

## Quick start

Install `purust` globally:

```bash
curl -fsSL https://raw.githubusercontent.com/0x000000000000000000001/purust/main/install.sh | sh
```

Start a new project:

```bash
purust init hello && cd hello
purust --main Main -o hello && ./hello
```

Or in an existing [Spago](https://github.com/purescript/spago) project:

```bash
spago fetch                              # Once, to populate .spago/ and spago.lock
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
# Isolate caches and generated Cargo workspace in custom directories
purust --output build --out build/crate --main Main -o build/app

# Optional: point to a custom Cargo.toml for third-party Rust FFI crates
purust --main Main --cargo-toml path/to/Cargo.toml -o app

# Compile from pre-generated TAST CoreFn instead of embedded mu
purust --from-corefn --source output --out output/purust_output --main Main

# Optional Node.js host fallback
PURUST_JS=1 ./bin/purust --help
```

- **Nix flake:** install or enter a reproducible Rust + Spago + PureScript LSP shell with `nix develop` (zero `purs-tast` / GHC build; see the [Nix guide](docs/nix.md)).
- **Adding PureScript libraries (`prelude`, `effect`, `console`, `aff`, ...):** see the [Libraries guide](docs/libraries.md) and [Quickstart](docs/quickstart.md#3-add-purescript-libraries).
- **All CLI flags:** run `purust --help` or read the [CLI reference](docs/cli.md).

<!-- purust:source-version:start -->
For installation, start with the [latest published release](https://github.com/0x000000000000000000001/purust/releases/latest)
and the guides at its tag. This guide targets the version in this checkout:
`purust@1.0.0`.
<!-- purust:source-version:end -->

</details>

## Performance

Lower is better. Measured on Apple M4 Pro (macOS arm64, `rustc 1.96.0 -O3` + thin LTO, Node 24 / V8). Full results in [altbak.pub](https://github.com/0x000000000000000000001/altbak.pub) · [Quality record](docs/quality.md).

### Runtime

**Faster** than `purs` JS, hand-written C (`-O3`), and imperative Rust FFI.

<picture>
  <source media="(prefers-color-scheme: dark)" srcset="docs/assets/bench-runtime-dark.svg?v=9cf700be">
  <source media="(prefers-color-scheme: light)" srcset="docs/assets/bench-runtime-light.svg?v=214b591b">
  <img alt="Runtime comparison: purust vs gopurs, C, Rust FFI, F#→Fable, and JavaScript (lower is better)" src="docs/assets/bench-runtime-light.svg?v=214b591b">
</picture>

<picture>
  <source media="(prefers-color-scheme: dark)" srcset="docs/assets/bench-runtime-ratio-c-dark.svg?v=71959d08">
  <source media="(prefers-color-scheme: light)" srcset="docs/assets/bench-runtime-ratio-c-light.svg?v=f872f2e8">
  <img alt="Runtime comparison ratio vs C (-O3): purust vs gopurs, C, Rust FFI, F#→Fable, and JavaScript (lower is better)" src="docs/assets/bench-runtime-ratio-c-light.svg?v=f872f2e8">
</picture>

<picture>
  <source media="(prefers-color-scheme: dark)" srcset="docs/assets/bench-runtime-ratio-js-dark.svg?v=285681e7">
  <source media="(prefers-color-scheme: light)" srcset="docs/assets/bench-runtime-ratio-js-light.svg?v=70e8e96f">
  <img alt="Runtime comparison ratio vs purs JS: purust vs gopurs, C, Rust FFI, F#→Fable, and JavaScript (lower is better)" src="docs/assets/bench-runtime-ratio-js-light.svg?v=70e8e96f">
</picture>

<sub>Source table: [151 benchmarks](https://github.com/0x000000000000000000001/altbak.pub#rust)<br>Related tables: [Full-suite comparison](https://github.com/0x000000000000000000001/altbak.pub#c-reference) · [Parallelism](https://github.com/0x000000000000000000001/altbak.pub#extended-results) · [Applications](https://github.com/0x000000000000000000001/altbak.pub#application-results) · [Rewrites](https://github.com/0x000000000000000000001/altbak.pub#rewrite-benchmark-results)</sub>

### Compilation

**Faster end-to-end than `purs → JS` in `--dev` (opt-in), including `cargo build` (even with its additional AOT compilation steps compared to JIT JS backends; cold + 3 incremental scenarios across 2,711 modules).**

<picture>
  <source media="(prefers-color-scheme: dark)" srcset="docs/assets/bench-b8x-dark.svg?v=8bba1fe2">
  <source media="(prefers-color-scheme: light)" srcset="docs/assets/bench-b8x-light.svg?v=c522f1a7">
  <img alt="End-to-end b8x compilation: PS to IR (mu), JS (iris, purs), and Rust (purust) (lower is better)" src="docs/assets/bench-b8x-light.svg?v=c522f1a7">
</picture>

<picture>
  <source media="(prefers-color-scheme: dark)" srcset="docs/assets/bench-b8x-ratio-js-dark.svg?v=1e1acb01">
  <source media="(prefers-color-scheme: light)" srcset="docs/assets/bench-b8x-ratio-js-light.svg?v=b608195f">
  <img alt="End-to-end b8x compilation ratio vs purs JS: PS to IR (mu), JS (iris, purs), and Rust (purust) (lower is better)" src="docs/assets/bench-b8x-ratio-js-light.svg?v=b608195f">
</picture>

**Incremental rebuilds (3 single-file edits across 2,711 modules: entry literal, entry structural export, and shared utility):** faster than [Iris](https://github.com/purefunctor/purescript-iris) and 3.7× faster than `purs → JS` in `--dev` (including `cargo build`), with ~1.8 s single-file entry rebuilds even in full LLVM `-O3` release mode.

<picture>
  <source media="(prefers-color-scheme: dark)" srcset="docs/assets/bench-b8x-inc-dark.svg?v=f1c7cd6a">
  <source media="(prefers-color-scheme: light)" srcset="docs/assets/bench-b8x-inc-light.svg?v=a7b5fff2">
  <img alt="Incremental b8x compilation (3 single-file edits across 2,711 modules): PS to IR (mu), JS (iris, purs), and Rust (purust) (lower is better)" src="docs/assets/bench-b8x-inc-light.svg?v=a7b5fff2">
</picture>

<picture>
  <source media="(prefers-color-scheme: dark)" srcset="docs/assets/bench-b8x-inc-ratio-js-dark.svg?v=c606af14">
  <source media="(prefers-color-scheme: light)" srcset="docs/assets/bench-b8x-inc-ratio-js-light.svg?v=084af5a8">
  <img alt="Incremental b8x compilation ratio vs purs JS (3 single-file edits across 2,711 modules): PS to IR (mu), JS (iris, purs), and Rust (purust) (lower is better)" src="docs/assets/bench-b8x-inc-ratio-js-light.svg?v=084af5a8">
</picture>

<sub>Source table: [`b8x` JS vs Go vs PHP vs Rust](https://github.com/0x000000000000000000001/altbak.pub#focus-on-b8x-js-vs-go-vs-php-vs-rust-end-to-end-compilation-2711-modules-testmain)<br>Related table: [58 projects cold (vs JS host)](https://github.com/0x000000000000000000001/altbak.pub#-to-rust)</sub>

## Using PureScript libraries (`purust-*`)

- **Pure PureScript libraries** (no JavaScript FFI) work directly from the PureScript Registry with no override.
- **Libraries with JavaScript FFI** (`prelude`, `effect`, `console`, `arrays`, `strings`, `aff`, `argonaut-core`, `node-*`, ...) use their official `purust-*` Rust port under `workspace.extraPackages` in `spago.yaml`, then `spago fetch` once (or local `path:` checkouts with zero Spago).
- Official `purust-*` ports need **zero `Cargo.toml`** configuration (built-in crate defaults + automatic `Rc`/`Arc` + Tokio switching for `Aff`). See the **[Libraries guide](docs/libraries.md)** for all 57 pinned ports and a copy-pasteable `extraPackages` snippet.

## Why purust?

PureScript's type system pairs naturally with Rust's ownership model and Cargo ecosystem, letting you write purely functional code that compiles to zero-GC native binaries without paying a runtime tax. `purust` brings PureScript to native Rust without giving up iteration speed:

- **Faster than C (`-O3`)**: faster than `purs` JS, hand-written C (`-O3`), and imperative Rust FFI across the full benchmark suite.
- **Zero-GC standalone binaries**: deterministic reference counting with in-place ADT reuse and unboxed data layouts, producing self-contained native executables with zero runtime dependencies.
- **True multicore parallelism behind `Aff`**: synchronous code runs on zero-atomic `Rc`; whenever `Aff` or async FFI is reachable, `purust` automatically switches to multi-threaded `Arc` + Tokio with native `Drop`/`abort` cancellation ([`Parallelism` benchmark](https://github.com/0x000000000000000000001/altbak.pub#extended-results)).
- **Ergonomic, idiomatic Rust and Cargo FFI**: bind ordinary Rust functions, `async fn`, generics, `Result`, `Option`, and tuples directly with zero `purust_core` imports, and pull in external crates from a standard root `Cargo.toml` (with official `purust-*` libraries requiring zero config).
- **Exact PureScript semantics**: wrapping 32-bit `Int`, UTF-16 `String`/`Char`, and lazy, replayable `Effect` and `ST` evaluation.
- **Zero Node.js, zero npm, zero `purs`**: just `purust` and Rust 1.85+ / Cargo.
- **Thoroughly tested (`v1.0.0`)**: verified through a fixed-point self-hosted Rust bootstrap, the upstream PureScript fixture suite in both Release and `--dev` profiles, `Rc` and `Arc` runtime and codegen suites, byte-identical native-vs-JS output parity, CI benchmark guardrails, 57 pinned `purust-*` library ports, and runnable example apps ([Quality record](docs/quality.md) · [Publication scope](docs/publication-scope.md)).

![purust automatic memory and concurrency mode: PureScript code routed to single-threaded Rc for sync code or multi-threaded Arc + Tokio when Aff or async FFI is reachable](docs/assets/purust-rc-arc.png)

![purust true multicore parallelism: same PureScript Aff running on single-threaded JS event loop vs multicore Tokio worker threads with zero GC](docs/assets/purust-parallel.png)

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

pub async fn fetchNameImpl(id: &str) -> Result<String, String> {
    if id.is_empty() { return Err("empty id".into()); }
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

**How `purust` bridges the types automatically (zero `purust_core` imports required):**

- **Pure functions & standard Rust types** stay unboxed and direct: UTF-8 `&str`/`String`, zero-copy `&[T]` slices (`Array`), `Option<T>` (`Maybe`/`Nullable`), `Result<T, E>` (`Either`), `(A, B)` (`Tuple`), and local `pub struct`s matching PureScript records.
- **Polymorphic functions** (`forall a.`) map straight to **Rust generics** (`<T>`).
- **`Effect`** runs lazily with no manual thunk boilerplate, and any `Result<T, E>` (`E: Display`) raises a catchable PureScript error without `.map_err(...)`.
- **`EffectFnAff`** (lifted into `Aff` via `fromEffectFnAff`) runs on **Tokio**, maps any `Result<T, E>` (`E: Display + Send + 'static`) to `Aff`, and cancels automatically via Tokio `abort()` / Rust `Drop` (or cooperatively via an optional leading `tokio::sync::oneshot::Receiver<()>` or `std::sync::Arc<AtomicBool>`).
- **Opaque handles (`foreign import data H`)**: read-only `&H` stays unwrapped with zero overhead, while `&mut H` and consuming `H` by value in `Effect`/`EffectFnAff` get safe `RefCell`/`Mutex`/`Option` guards automatically.
- **External Cargo crates:** pure PureScript apps (including official `purust-*` libraries) need **zero `Cargo.toml`**. To call third-party crates (`serde_json`, `tokio-postgres`, `lapin`, or path/git crates), declare them in a single standard root `Cargo.toml` (or `--cargo-toml <path>`, with optional `Cargo.lock`). `purust` scans your `.rs` files, wires `[workspace.dependencies]` automatically, respects version overrides, and fails fast if a referenced crate is missing ([Cargo Quickstart](docs/quickstart.md#4-use-cargo-crates) · [Cargo dependency reference](docs/ffi.md#adding-cargo-crate-dependencies)). Legacy `<Module>_<ident>` `.rs` files remain backwards-compatible.

**Built for multi-backend PureScript.** Because `Effect` and `EffectFnAff` are standard PureScript contracts, each backend maps them to its own native async and cancellation model: `() =>` thunks, callbacks, and a manual `AbortController` canceler in JS, versus `async fn` on Tokio and automatic `abort()` / `Drop` in Rust.

Your `.rs` and `.js` files can live side by side next to the exact same `.purs` module, and your `.rs` file remains standard Rust you can check with `rust-analyzer`, `clippy`, and `cargo test`. See the [Idiomatic Rust FFI guide](docs/ffi-idiomatic.md), [FFI ownership & linearity guide](docs/ffi-ownership.md), [Low-level FFI & Cargo reference](docs/ffi.md), [Hello FFI](examples/hello-ffi/README.md), and [FFI session example](examples/ffi-session/README.md).

## Ownership, mutability, and linearity

PureScript allows unrestricted aliasing and replayable effects, so `purust` wraps `foreign import data H` values in `Rc<H>` (or `Arc<H>` when `Aff` / async is reachable). Read-only `&H` handles have zero wrapper overhead, while `&mut H` and non-`Clone` by-value `H` moves in `Effect` / `EffectFnAff` are guarded automatically with **100% safe Rust (zero `unsafe`)** and **standard PureScript**, along four progressive patterns:

| Case | Pattern | Guarantees |
| --- | --- | --- |
| Shared handles, pure data, `async fn` (~90% of crates) | [Direct idiomatic FFI](docs/ffi-ownership.md#case-1-shared-handles-pure-data-and-async-functions) (`&H`, `Result`, Tokio) | Zero wrapper overhead + automatic `Aff` cancellation |
| Non-`Clone` resources (`&mut H`, `commit(tx: Tx)`) | [Automatic `&mut H` / `H` + `generalBracket`](docs/ffi-ownership.md#case-2-mutable-borrows-and-consuming-methods) (`RefCell` / `Mutex<Option<H>>`, `// purust:consume`) | Zero manual lock boilerplate; leak-free cleanup on success, exception, and cancel; clean error on aliasing or escaped use |
| Compile-time anti-escape with ordinary `do` | [`ST`-style rank-2 region (`TxM s`)](docs/ffi-ownership.md#case-3-compile-time-anti-escape-with-normal-do-notation) | Compile-time `EscapedSkolem` on handle escape + `generalBracket` cleanup |
| Strict intra-block state machines (`Open -> Closed`) | [Ad-hoc `QualifiedDo` indexed monad](docs/ffi-ownership.md#case-4-strict-intra-block-state-transitions) (~15 lines, 0 deps) | Compile-time state transitions + `generalBracket` fallback cleanup |

**Why no linear types or `purescript-substructural` core library?** Our executable [linearity lab](examples/linearity-lab/README.md) showed that substructural combinators (`a -* b`) work on `purust` without compiler changes, but investing in them as a general FFI layer is premature today: point-free routing hurts ergonomics, linear encodings only cover normal return paths (still needing `generalBracket` for exceptions and `Aff` cancellation), and extensible interpreters are not zero-cost. The four patterns above already cover practical Cargo crates cleanly; see the full `.purs` / `.rs` walkthrough in [Ownership, mutability, and linearity in Rust FFI](docs/ffi-ownership.md).

## Guides

| I want to… | Read |
| --- | --- |
| Build my first app (`purust init`, libraries, Cargo crates) | [Quickstart](docs/quickstart.md) |
| Install or develop reproducibly with Nix (zero `purs-tast`) | [Nix guide](docs/nix.md) |
| Use PureScript libraries (`purust-*` ports & `extraPackages`) | [Libraries guide](docs/libraries.md) |
| Migrate an existing JS or Go PureScript project | [Migration guide](docs/migration.md#from-a-javascript-project) |
| Call Rust functions & Cargo crates from PureScript | [Idiomatic Rust FFI](docs/ffi-idiomatic.md) · [FFI ownership & linearity](docs/ffi-ownership.md) · [Low-level FFI reference](docs/ffi.md) |
| Browse runnable examples | [Hello World](examples/hello-world/README.md) · [Hello FFI](examples/hello-ffi/README.md) · [FFI session](examples/ffi-session/README.md) · [Linearity lab](examples/linearity-lab/README.md) ([all](examples/README.md)) |
| Look up CLI flags (`-o`, `--dev`, `--watch`, `--cargo-toml`, `--profile-build`) | [CLI reference](docs/cli.md) |
| Check limitations, UTF-16 strings, or diagnose an error | [Limitations](docs/limitations.md) · [String representation](docs/string-representation.md) · [Troubleshooting & FAQ](docs/troubleshooting.md) |
| Understand quality, releases, or compiler internals | [Quality record](docs/quality.md) · [Architecture](docs/architecture-overview.md) · [All docs](docs/README.md) |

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
npm run build:native            # Self-hosted native Rust binary (mu + PBO + purust via purust)
npm run build:native:go         # Alternative native binary via gopurs + Go
npm run build                   # Or build the JS host (bin/purust.js)
npm run check && npm test       # Verify docs/conventions/charts and run codegen tests
npm run check:bench-guard       # Verify compile-time, code-size, oracle & runtime guardrails
```

Contributions are very welcome (**AI-assisted contributions accepted**). See [development](docs/development.md), [contributing](CONTRIBUTING.md), [conventions](docs/conventions.md), [testing](docs/testing.md), [bootstrap](docs/bootstrap.md), [release quickstart](docs/release-quickstart.md), [source manifest](bootstrap-sources.json), and [changelog](CHANGELOG.md).

## Credits and license

Built on [mu](https://github.com/0x000000000000000000001/mu) and [Arista's purescript-backend-optimizer](https://github.com/aristanetworks/purescript-backend-optimizer), self-hosted natively in Rust, inspired by [purescript-native](https://github.com/andyarvanitis/purescript-native) ([dev log](https://discourse.purescript.org/t/leveraging-modern-low-level-a-rust-backend-for-purescript/5932)).

[MIT license](LICENSE) · [NOTICE](NOTICE) · [THIRD_PARTY_NOTICES.md](THIRD_PARTY_NOTICES.md) · [SECURITY.md](SECURITY.md) · [CODE_OF_CONDUCT.md](CODE_OF_CONDUCT.md)
