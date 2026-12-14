# CLI reference

`purust` compiles PureScript source files (or pre-generated typed CoreFn) into a
standalone Cargo workspace and optionally invokes `cargo build` to produce a
native executable.

## Commands

```bash
purust [options]              # Compile PureScript to Rust (and optionally build executable)
purust init [dir] [--force]   # Scaffold a runnable zero-dependency starter project
```

### `purust init [dir] [--force]`

Creates a minimal starter project in `[dir]` (default: current directory `.`):

- `spago.yaml`
- `src/Main.purs`
- `src/Main.rs`
- `.gitignore`

Refuses to overwrite existing files unless `--force` is passed.

## Options

### Common options

| Option | Default | Description |
| --- | --- | --- |
| `--main <Module>` | `Main` | Entry PureScript module. Prunes unreachable modules automatically (unless `Test.Spec.Discovery` is reachable or `PURUST_NO_PRUNE=1`). |
| `--output <dir>` | `output` | Build and cache directory (`.mu-cache`, optional `corefn.json`). |
| `--out <dir>` | `<output>/purust_output` | Generated Rust Cargo workspace directory. |
| `-o <path>`, `--bin <path>` | - | Run `cargo build` on the emitted workspace and atomically install the binary to `<path>`. |
| `--build` | - | Run `cargo build` and install the binary to `<output>/app`. |
| `--dev` | - | Fast development profile: Cargo debug build, monomorphization disabled. Mutually exclusive with `--release`. |
| `--release` | *(default)* | Optimized release profile: Cargo `--release` (`opt-level = 3`, `lto = "thin"`, `debug = false`). Mutually exclusive with `--dev`. |
| `--monomorphize` | off | Enable the PBO global monomorphization pass (disabled automatically under `--dev`). |
| `--watch` | off | Foreground watch loop: rebuild incrementally whenever `.purs`, `.rs`, `Cargo.toml`, `Cargo.lock`, `spago.yaml`, or `spago.lock` changes. |
| `--force` | off | Bypass `<output>/.mu-cache` and recompile every module from source. |
| `--ffi-dir <dir>`, `--ffi <dir>` | `..` | Additional root directory searched for companion `.rs` FFI files (repeatable). |
| `--cargo-toml <path>` | `./Cargo.toml` *(if present)* | Standard root `Cargo.toml` declaring third-party Rust FFI crate dependencies (and optional sibling `Cargo.lock`). |

### Frontend & input options

| Option | Default | Description |
| --- | --- | --- |
| `--spago` | auto | Discover sources from `spago.yaml` / `spago.lock` (enabled automatically when `spago.yaml` is present and `--sources` / `--from-corefn` are not given). |
| `--spago-test` | off | Include `test/**/*.purs` and test dependencies from `spago.yaml`. |
| `--spago-package <name>` | - | Select a specific package in a multi-package Spago workspace. |
| `--sources <glob>` | - | Compile explicit `.purs` file globs (repeatable, e.g. `--sources "src/**/*.purs"`). |
| `--source <dir>` | - | Alias for `--output` (TAST / cache directory). |
| `--from-corefn` | off | Read pre-generated `<output>/<Module>/corefn.json` produced by the typed `purs` fork instead of running embedded `mu`. |
| `--emit-tcorefn` | off | Also serialize `<output>/<Module>/corefn.json` alongside in-memory IR compilation. |
| `--json-errors` | off | Emit frontend diagnostics as `purs`-compatible JSON (for IDE / LSP integration). |
| `--censor-codes <codes>` | - | Suppress comma-separated warning codes (repeatable). |
| `--strict` | off | Promote compiler warnings to errors. |
| `--rewrite-limit <n>` | `10000` | Optimizer rewrite step budget per module. |

### Diagnostics & metadata

| Option | Description |
| --- | --- |
| `--profile-build` | Emit a single structured JSON build-profile summary line (`[purust] build-profile: {...}`) to stderr with phase timings, module count, and slowest modules. |
| `--trace-phases` | Print per-module optimize and codegen progress lines. |
| `--verbose` | Print detailed per-phase timing breakdown. Mutually exclusive with `-q` / `--quiet`. |
| `-q`, `--quiet` | Suppress progress and summary lines (errors and warnings still print). Mutually exclusive with `--verbose`. |
| `-v`, `-V`, `--version` | Print `purust <version>` and exit `0`. |
| `-h`, `--help` | Print usage help and exit `0`. |

### Advanced concurrency overrides

`purust` automatically compiles pure synchronous programs in single-threaded
`Rc` mode and switches to multi-threaded `Arc` + Tokio whenever `Effect.Aff`,
`Effect.AVar`, async Node I/O, or async/threaded Rust FFI (`pub async fn`,
`CancelToken`, `purust_core::aff`, `tokio::`, `thread::spawn`, `rayon::`) is
reachable from `--main`. Most projects never need manual concurrency flags.

For compiler testing or unusual custom FFI setups, two internal override flags
remain accepted:

| Option | Description |
| --- | --- |
| `--threaded` | Force multi-threaded `Arc` + Tokio code generation even on pure synchronous modules. Mutually exclusive with `--single-threaded`. |
| `--single-threaded` | Force single-threaded `Rc` code generation and disable auto-detection. Mutually exclusive with `--threaded`. |

## Environment variables

| Variable | Effect |
| --- | --- |
| `PURUST_JS=1` | Force the `bin/purust` launcher to execute the Node.js host (`bin/purust.js`) instead of `bin/purust-native`. |
| `PURUST_NATIVE=/path/to/bin` | Override the native binary executed by `bin/purust`. |
| `PURUST_QUIET=1` | Equivalent to `--quiet`. |
| `PURUST_VERBOSE=1` | Equivalent to `--verbose`. |
| `PURUST_NO_PRUNE=1` | Disable `--main` reachability pruning and emit all compiled modules. |
| `PURUST_JOBS=<n>` | Override parallel optimization/codegen worker count (default: CPU count). |
| `PURUST_MONOMORPHIZE=1` | Enable monomorphization (same as `--monomorphize`). |
| `PURUST_TRACE_PHASES=1` | Equivalent to `--trace-phases`. |
| `PURUST_REWRITE_LIMIT=<n>` | Override default optimizer rewrite budget. |

## Exit codes

- `0`: Compilation (and Cargo build, if requested) succeeded.
- `1`: CLI error, PureScript frontend error, codegen error, or Cargo build failure.
