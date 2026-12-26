# CLI reference

`purust` compiles PureScript source files (or pre-generated typed CoreFn) into a
standalone Cargo workspace and optionally invokes `cargo build` to produce a
native executable.

## Commands

```bash
purust [options]                      # Compile PureScript to Rust (and optionally build executable)
purust init [dir] [--force]           # Scaffold a runnable zero-dependency starter project
purust daemon <start|stop|status>     # Manage the opt-in persistent build daemon
```

### `purust init [dir] [--force]`

Creates a minimal starter project in `[dir]` (default: current directory `.`):

- `spago.yaml`
- `src/Main.purs`
- `src/Main.rs`
- `.gitignore`

Refuses to overwrite existing files unless `--force` is passed.

### `purust daemon <start|stop|status> [--socket <path>]`

Manages the opt-in persistent background build daemon (Unix native binary only; zero background process is started unless requested via `--daemon`, `PURUST_DAEMON=1`, or `purust daemon start`):

- `start`: starts the detached daemon bound to a private (`0600`) Unix socket keyed by `(executable, size, mtime)` (or `--socket` / `PURUST_DAEMON_SOCKET`).
- `status`: prints the running daemon's PID, uptime, build request count, cached workspaces (LRU cap of 4), and socket path (exits `1` if not running).
- `stop`: shuts down the daemon cleanly and removes its socket file.

The daemon automatically shuts down after 30 minutes of inactivity by default (`PURUST_DAEMON_IDLE_SECS`), cleans up its socket on `SIGINT`/`SIGTERM`, preserves unchanged `.rs` and `Cargo.toml` timestamps (so no-op `-o` checks skip `cargo build` completely, while single-file edits with `-o` remain mostly bound by `cargo build`), and falls back transparently to a normal in-process build on unsupported hosts (Windows or `PURUST_JS=1`).

## Options

### Common options

| Option | Default | Description |
| --- | --- | --- |
| `--main <Module>` | `Main` | Entry PureScript module. Prunes unreachable modules automatically (unless `Test.Spec.Discovery` is reachable or `PURUST_NO_PRUNE=1`). |
| `--output <dir>` | `output` | Build and cache directory (`.mu-cache`, optional `corefn.json`). |
| `--out <dir>` | `<output>/purust_output` | Generated Rust Cargo workspace directory. |
| `-o <path>`, `--bin <path>` | - | Run `cargo build` on the emitted workspace and atomically install the binary to `<path>`. Mutually exclusive with `--lib`. |
| `--build` | - | Run `cargo build` and install the binary to `<output>/app`. Mutually exclusive with `--lib`. |
| `--lib` | off | Emit an embeddable Rust library crate (`src/lib.rs`, no `main()`, no `#[global_allocator]` or `mimalloc` dependency, auto-enables thread-safe `--threaded` unless `--single-threaded` is passed) with `purust_init()`, `purust_run(...)`, and `purust_run_with_stack(...)`. |
| `--lib-name <name>` | `purust_output` | Cargo package name for the root library crate (implies `--lib`). |
| `--dev` | - | Fast development profile: Cargo debug build, monomorphization disabled. Mutually exclusive with `--release`. |
| `--release` | *(default)* | Optimized release profile: Cargo `--release` (`opt-level = 3`, `lto = "thin"`, `debug = false`). Mutually exclusive with `--dev`. |
| `--monomorphize` | off | Enable the PBO global monomorphization pass (disabled automatically under `--dev`). |
| `--watch` | off | Foreground watch loop: rebuild incrementally whenever `.purs`, `.rs`, `Cargo.toml`, `Cargo.lock`, `spago.yaml`, or `spago.lock` changes. |
| `--daemon` | off | Opt-in persistent build daemon: keeps Spago discovery, `mu` interfaces, PBO metadata, and workspace file snapshots warm in RAM (auto-starts on first use, falls back locally if unavailable). Mutually exclusive with `--no-daemon` and `--watch`. |
| `--no-daemon` | off | Disable persistent daemon mode for this invocation (overrides `PURUST_DAEMON=1` and suppresses interactive daemon tips). Mutually exclusive with `--daemon`. |
| `--socket <path>` | auto | Override the Unix socket path used by `--daemon` and `purust daemon <start\|stop\|status>`. |
| `--force` | off | Bypass `<output>/.mu-cache` and recompile every module from source. |
| `--ffi-dir <dir>`, `--ffi <dir>` | `..` | Additional root directory searched for companion `.rs` FFI files (repeatable). |
| `--cargo-toml <path>` | `./Cargo.toml` *(if present)* | Standard root `Cargo.toml` declaring third-party Rust FFI crate dependencies (and optional sibling `Cargo.lock`). |
| `--locked` | off | Pass `--locked` to `cargo build` so compilation fails if `Cargo.lock` is missing or out of date. |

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
`tokio::`, `std::thread`, `thread::spawn`, `rayon::`) is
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
| `PURUST_DAEMON=1` | Opt-in default daemon mode (ignored when `CI=true`, `--no-daemon`, `--watch`, `--from-corefn`, or `PURUST_NO_CACHE=1` is set). |
| `PURUST_DAEMON_SOCKET=<path>` | Override the default Unix socket path for `--daemon` and `purust daemon`. |
| `PURUST_DAEMON_IDLE_SECS=<n>` | Idle auto-shutdown timeout in seconds for the build daemon (default: `1800` = 30 min; `0` disables idle shutdown). |
| `PURUST_QUIET=1` | Equivalent to `--quiet`. |
| `PURUST_VERBOSE=1` | Equivalent to `--verbose`. |
| `PURUST_NO_PRUNE=1` | Disable `--main` reachability pruning and emit all compiled modules. |
| `PURUST_JOBS=<n>` | Override parallel optimization/codegen worker count (default: CPU count). |
| `PURUST_MONOMORPHIZE=1` | Enable monomorphization (same as `--monomorphize`). |
| `PURUST_TRACE_PHASES=1` | Equivalent to `--trace-phases`. |
| `PURUST_REWRITE_LIMIT=<n>` | Override default optimizer rewrite budget. |
| `PURUST_STACK_SIZE=<bytes>` | *(Runtime env var of compiled executables)* Stack size in bytes for the `purust-main` thread (default: `1073741824` = 1 GiB). `Aff` workers default to 256 MiB; plain OS threads keep the platform default (typically 8 MiB). |

## Exit codes

- `0`: Compilation (and Cargo build, if requested) succeeded.
- `1`: CLI error, PureScript frontend error, codegen error, or Cargo build failure.
