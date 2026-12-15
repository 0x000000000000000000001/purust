# Quickstart

Go from zero to a standalone, zero-GC native Rust executable compiled from
PureScript, **without Node.js, without an external `purs` compiler, and without
Spago**.

## Prerequisites

- **Rust toolchain (`rustc` + `cargo` 1.80+)** on `PATH` ([rustup.rs](https://rustup.rs/)): compiles the generated Cargo workspace into a standalone native binary.
- **`purust`**: single native compiler binary embedding the [mu](https://github.com/0x000000000000000000001/mu) PureScript frontend, [`purescript-backend-optimizer`](https://github.com/aristanetworks/purescript-backend-optimizer), and Rust codegen.

## 1. Install or build purust

Install a release binary with `install.sh` (or build from source below):

```bash
curl -fsSL https://raw.githubusercontent.com/0x000000000000000000001/purust/main/install.sh | sh
purust --version
```

To build from a source checkout (see [Bootstrap](bootstrap.md) for all hosts):

```bash
git clone https://github.com/0x000000000000000000001/purust.git && cd purust
npm run build:native   # Builds bin/purust-native (add bin/ to your PATH)
```

Or run the Node.js host (`bin/purust.js`) without Go/`gopurs`:

```bash
npm ci                 # Builds bin/purust.js
PURUST_JS=1 ./bin/purust --version
```

## 2. Build and run your first executable

Scaffold a minimal, zero-dependency PureScript + Rust starter project and build
a native executable in one command:

```bash
purust init hello
cd hello
purust --main Main -o hello
./hello
```

Output:

```text
Hello from purust, PureScript! fib(10) = 55
```

Inspect what `purust init` created:

- `spago.yaml`: minimal workspace manifest so `purust` auto-discovers `src/**/*.purs`.
- `src/Main.purs`: a PureScript ADT (`data Greeting = Hello String`), a tail-recursive `fib` loop compiled to unboxed `i64` Rust, and three `foreign import` bindings (`addInt`, `subInt`, `printReport`).
- `src/Main.rs`: idiomatic Rust FFI functions (`pub fn addInt`, `pub fn subInt`, `pub fn printReport`) bridged automatically into the generated `Purs_Main` crate.
- `.gitignore`: ignores `output/`, `.spago/`, and the compiled executable.

### Fast development loop

Use `--dev --watch` during development for fast Cargo debug builds (`opt-level = 0`) and automatic incremental rebuilds on save:

```bash
purust --dev --watch --main Main -o hello
```

Unchanged `.rs` and `Cargo.toml` files preserve their modification timestamps so
Cargo skips recompiling untouched crates. Press `Ctrl+C` to stop. Omit `--dev`
for production release builds (`opt-level = 3`, `lto = "thin"`).

### Inspecting or building the Cargo workspace manually

If you omit `-o` / `--build`, `purust` emits the standalone Cargo workspace into
`output/purust_output/` (or `--out <dir>`) without invoking Cargo:

```bash
purust --main Main
cargo run --release --manifest-path output/purust_output/Cargo.toml
```

Projects that use `Effect.Aff` or `pub async fn` Rust FFI automatically switch
to multi-threaded `Arc` ownership and Tokio with no extra flags.

## 3. Add PureScript libraries

PureScript libraries that ship JavaScript FFI (`prelude`, `effect`, `console`,
`arrays`, `strings`, `aff`, ...) require their corresponding `purust-*` Rust
port (see the [Libraries guide](libraries.md) for all 57 ports and
copy-pasteable `extraPackages` snippets, or [`bootstrap-sources.json`](../bootstrap-sources.json)).
Pure PureScript packages (with no JavaScript FFI) work directly from the
PureScript Registry with no override.

### Option A: Local sibling checkouts (zero Node.js, zero Spago)

Clone the pinned ports next to your project directory:

<!-- purust:libraries-clone:start -->
```bash
cd ..
git clone https://github.com/0x000000000000000000001/purust-prelude.git
git -C purust-prelude checkout --detach 0fb47422b6f192d8aaf7e5fdc9f6095c74e02541
git clone https://github.com/0x000000000000000000001/purust-effect.git
git -C purust-effect checkout --detach 1fb2526e332e1400d3046f93cc9ddc8b9ae617a2
git clone https://github.com/0x000000000000000000001/purust-console.git
git -C purust-console checkout --detach ad20fdf9cb7721390b91fe1da94439a9e1e349a6
cd hello
```
<!-- purust:libraries-clone:end -->

Declare `path:` overrides in `hello/spago.yaml`:

```yaml
package:
  name: hello
  dependencies:
    - prelude
    - effect
    - console

workspace:
  extraPackages:
    prelude:
      path: ../purust-prelude
    effect:
      path: ../purust-effect
    console:
      path: ../purust-console
```

Replace `src/Main.purs` and remove `src/Main.rs`:

```purescript
module Main where

import Prelude
import Effect (Effect)
import Effect.Console (log)

main :: Effect Unit
main = log "Hello from purust"
```

Build and run:

```bash
rm -f src/Main.rs
purust --main Main -o hello && ./hello
```

> **Note on transitive dependencies without `spago.lock`:** `prelude`, `effect`,
> and `console` have no external PureScript dependencies, so cloning just those
> three works standalone. If you add a port that depends on pure PureScript
> packages (such as `maybe`, `either`, or `tuples`) without a `spago.lock`, you
> must also clone and list those pure dependencies under
> `workspace.extraPackages.*.path`. For larger dependency graphs, use Option B
> below so `spago fetch` resolves pure Registry packages automatically.

### Option B: Spago workspace (`spago.lock` + `purust-*` overrides)

In a standard Spago workspace, override FFI packages under
`workspace.extraPackages` using the pinned revisions from the
[Libraries guide](libraries.md):

<!-- purust:libraries-spago:start -->
```yaml
package:
  name: hello
  dependencies:
    - prelude
    - effect
    - console

workspace:
  packageSet:
    registry: 77.10.1
  extraPackages:
    prelude:
      git: https://github.com/0x000000000000000000001/purust-prelude.git
      ref: 0fb47422b6f192d8aaf7e5fdc9f6095c74e02541
    effect:
      git: https://github.com/0x000000000000000000001/purust-effect.git
      ref: 1fb2526e332e1400d3046f93cc9ddc8b9ae617a2
    console:
      git: https://github.com/0x000000000000000000001/purust-console.git
      ref: ad20fdf9cb7721390b91fe1da94439a9e1e349a6
```
<!-- purust:libraries-spago:end -->

Run `spago fetch` once to populate `.spago/` and `spago.lock` (you do **not**
need `spago build` or an external `purs`), then compile with:

```bash
spago fetch
purust --main Main -o hello && ./hello
```

## 4. Use Cargo crates

Pure PureScript projects using official `purust-*` libraries (including
`Effect.Aff`, `Data.UUID`, `Effect.Random`, `Yoga.JSON`, `JS.BigInt`,
`Data.String.Regex`, and `Node.*`) require **zero `Cargo.toml`**: `purust`
ships built-in defaults for every crate used by the official `purust-*` stdlib.

When your own `.rs` FFI modules call third-party crates from crates.io, git, or
local paths, declare them in a single standard `Cargo.toml` at your project
root (with an optional sibling `Cargo.lock` for exact lockfile pinning):

```toml
[dependencies]
serde_json = "1.0"
tokio-postgres = "=0.7.18"
xxhash-rust = { version = "=0.8.15", default-features = false, features = ["xxh64"] }
my-local-helper = { path = "./crates/my-local-helper" }
```

Then compile normally:

```bash
purust --main Main -o app
# Or point to a manifest outside the current directory:
purust --main Main --cargo-toml path/to/Cargo.toml -o app
```

How `purust` wires dependencies automatically:

- Scans each `.rs` FFI file for external crate references (`use foo::...`,
  `extern crate foo`, `foo::...`), emits every referenced crate under
  `[workspace.dependencies]` in `output/purust_output/Cargo.toml`, and attaches
  `foo = { workspace = true }` only to the crates that reference it.
- Your root `Cargo.toml` always takes precedence over the built-in stdlib
  defaults (and when you customize `tokio`, `purust` preserves your version and
  merges the features required by `Effect.Aff`).
- Rebases relative `path = "..."` dependencies and `[patch.*]` entries
  automatically, and syncs a sibling `Cargo.lock` into `output/purust_output/`
  whenever missing or changed.
- Fails fast at compile time with an actionable error if an `.rs` file
  references a crate absent from both `Cargo.toml` and the built-in stdlib
  catalog.

## Minimal check without FFI

You can also compile standalone `.purs` files without a `spago.yaml` using
`--sources`:

```bash
purust --sources "src/**/*.purs" --main Main -o hello && ./hello
```

## Next steps

- Browse all 57 `purust-*` Rust library ports and copy-pasteable `extraPackages` snippets: [Libraries guide](libraries.md)
- Write idiomatic Rust FFI functions and add external Cargo crates: [Idiomatic Rust FFI](ffi-idiomatic.md) · [Low-level FFI & Cargo](ffi.md)
- Migrate an existing PureScript JS project: [Migration guide](migration.md#from-a-javascript-project)
- Browse runnable examples: [Hello World](../examples/hello-world/README.md) · [Hello FFI](../examples/hello-ffi/README.md) · [FFI session](../examples/ffi-session/README.md)
- Look up every flag and environment variable: [CLI reference](cli.md)
