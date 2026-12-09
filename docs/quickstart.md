# Quickstart

Go from zero to a standalone, zero-GC native Rust executable compiled from
PureScript — **without Node.js, without an external `purs` compiler, and without
Spago**.

## Prerequisites

- **Rust toolchain (`rustc` + `cargo` 1.80+)** on `PATH` ([rustup.rs](https://rustup.rs/)) — compiles the generated Cargo workspace into a standalone native binary.
- **`purust`** — single native compiler binary embedding the [mu](https://github.com/0x000000000000000000001/mu) PureScript frontend, [`purescript-backend-optimizer`](https://github.com/aristanetworks/purescript-backend-optimizer), and Rust codegen.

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
`arrays`, `strings`, `aff`, …) require their corresponding `purust-*` Rust port
(pinned in [`bootstrap-sources.json`](../bootstrap-sources.json)).

### Option A — Local sibling checkouts (zero Node.js, zero Spago)

Place `purust-prelude`, `purust-effect`, and `purust-console` next to your
project directory and declare `path:` overrides in `spago.yaml`:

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

### Option B — Spago workspace (`spago.lock` + `purust-*` overrides)

In a standard Spago workspace, override FFI packages under
`workspace.extraPackages` with `git:` + `ref:` entries from
`bootstrap-sources.json`, run `spago fetch` once to populate `.spago/` and
`spago.lock`, and build with `purust --main Main -o hello`.

## Minimal check without FFI

You can also compile standalone `.purs` files without a `spago.yaml` using
`--sources`:

```bash
purust --sources "src/**/*.purs" --main Main -o hello && ./hello
```

## Next steps

- Write idiomatic Rust FFI functions and add external Cargo crates: [Idiomatic Rust FFI](ffi-idiomatic.md) · [Low-level FFI & Cargo](ffi.md)
- Migrate an existing PureScript JS project: [Migration guide](migration.md#from-a-javascript-project)
- Browse runnable examples: [Hello World](../examples/hello-world/README.md) · [Hello FFI](../examples/hello-ffi/README.md) · [FFI session](../examples/ffi-session/README.md)
- Look up every flag and environment variable: [CLI reference](cli.md)
